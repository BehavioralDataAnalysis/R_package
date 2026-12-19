# Speeding up CI without losing coverage

Research note, December 2026. Question: the CI checks on PR #27 (`develop` → `main`) were slow. Where does the time go, and how can the checks be made faster without giving up OS/R-version coverage in `R CMD check` or test-coverage reporting?

**Decision after this note (2026-12-19):** recommendations 1 (`Ncpus: 4`) and 3 (`concurrency` with `cancel-in-progress`) are applied. Recommendation 2, the nightly run, is rejected: the project is not worked on daily, so a slower first run on each new PR is acceptable. Recommendations 4 and 5 are not applied yet.

Conventions: every factual claim links to a primary source. Statements marked **[inference]** are my reasoning, not a sourced fact. Statements marked **[own observation]** come from this repository's own GitHub Actions logs and API (run IDs given), read on 2026-12-19. No workflow was changed for this note.

## TL;DR

- **Almost all of the extra time is one step in one job: installing dependencies on R-devel, from source.** On PR #27 the `ubuntu-latest (devel)` job took 8m37s, and 7m28s of that was `setup-r-dependencies`. The other four check jobs spent 23 to 50 s on the same step, because they install binaries and restore a warm cache. The `R CMD check` step itself takes 28 to 61 s on every OS, and the tests about 5 to 7 s. Test coverage (1m14s) runs in parallel and is never the slowest job. **[own observation]**
- **Why source builds:** Posit Package Manager (P3M) only builds binaries for released R versions (currently 4.2 to 4.6). pak checks the running R version (4.7.0 on R-devel) against that list, so it downloads sources and compiles all 71 packages. The `http-user-agent: 'release'` setting in the workflow does not change pak's decision. ([P3M docs](https://docs.posit.co/rspm/admin/serving-binaries.html), [P3M status API](https://packagemanager.posit.co/__api__/status), [pkgcache `ppm_has_binaries()`](https://github.com/r-lib/pkgcache/blob/main/R/ppm.R))
- **Why the cache did not help:** the R-devel cache key contains R's internals ID, which changes with every daily R-devel snapshot. Caches made in a PR are only visible to that PR. On PR #27 the three pushes came 3 to 6 minutes apart, and each run started before the previous one had saved its cache. So all three compiled everything from scratch (10.9, 7.6 and 7.5 min). ([setup-r-dependencies action.yaml](https://github.com/r-lib/actions/blob/v2/setup-r-dependencies/action.yaml), [GitHub cache access rules](https://docs.github.com/en/actions/reference/workflows-and-actions/dependency-caching)) **[own observation for the timings]**
- **The compile runs on one core.** `setup-r` sets the R option `Ncpus` to 1 by default, and pak uses `Ncpus` as its number of install workers. The logs show the 71 builds strictly one after another, 394 s in total, on a 4-CPU runner. ([setup-r action.yml](https://github.com/r-lib/actions/blob/v2/setup-r/action.yml), [setup-r installer.ts](https://github.com/r-lib/actions/blob/v2/setup-r/src/installer.ts), [pkgdepends `get_num_workers()`](https://github.com/r-lib/pkgdepends/blob/main/R/utils.R), [runner specs](https://docs.github.com/en/actions/reference/runners/github-hosted-runners))

**Ranked recommendation** (none of these drops an OS, an R version, a check option or coverage reporting):

| # | Change | Expected saving on the PR wall-clock | Coverage cost |
|---|---|---|---|
| 1 | Set `Ncpus: 4` on `r-lib/actions/setup-r@v2` (one line) | R-devel dependency step from ~7.5 min to roughly 2 to 2.5 min when the cache is cold, so the PR goes from ~8.6 min to ~4 min **[inference, untested]** | None |
| 2 | Add a nightly `schedule:` trigger to `check-standard.yaml`, after the daily R-devel snapshot, so that `main` holds a warm R-devel cache that PRs into `main` can restore | R-devel job to ~1.5 to 2 min on days the nightly run has warmed the cache. The PR wall-clock is then set by Windows/macOS (~2.5 min) **[inference]** | None. It adds a daily R-devel check of `main` |
| 3 | `concurrency:` with `cancel-in-progress` for PR runs | Saves runner time, not the wall-clock of the last push. Avoids three overlapping R-devel compiles like on PR #27 | None. One trade-off: cancelled runs save no cache (section 4.3) |
| 4 | `paths-ignore` for files excluded from the build (`docs/**`, `GLOSSARY.md`, `CLAUDE.md`, `.claude/**`) | The whole run is skipped on docs-only PRs | None **[inference]**: these files are in `.Rbuildignore`, so they cannot change `R CMD check` |
| 5 | Housekeeping: `actions/checkout@v3` → `@v6` and drop the redundant `use-public-rspm: true`, to match r-lib's current template | Seconds at most | None |

**Not recommended:** dropping R-devel from PRs, using release binaries on R-devel, dropping `--as-cran` or vignette building, or folding test coverage into a check job. Each one either costs coverage or saves only seconds (section 5).

## 1. Where the time goes

### 1.1 Step timings on PR #27, final push ([run 50521969366](https://github.com/BehavioralDataAnalysis/R_package/actions/runs/50521969366), [test-coverage run 50521969408](https://github.com/BehavioralDataAnalysis/R_package/actions/runs/50521969408)) **[own observation]**

From `gh api repos/BehavioralDataAnalysis/R_package/actions/runs/<id>/jobs`, in seconds:

| Job | checkout | setup-pandoc | setup-r | setup-r-dependencies | check-r-package | Job total |
|---|---|---|---|---|---|---|
| ubuntu devel | 0 | 1 | 32 | **448** | 28 | 8m37s |
| windows release | 7 | 1 | 34 | 45 | 57 | 2m31s |
| macos release | 1 | 4 | 55 | 34 | 43 | 2m25s |
| ubuntu release | 1 | 1 | 41 | 23 | 29 | 1m43s |
| ubuntu oldrel-1 | 1 | 2 | 24 | 27 | 29 | 1m27s |
| test-coverage (ubuntu release) | 1 | n/a | 26 | 31 | 7 (covr) | 1m14s |

### 1.2 The same step across runs **[own observation]**

| Run | Event | devel deps | release ubuntu deps | windows deps | macos deps | R-devel cache |
|---|---|---|---|---|---|---|
| [50520985539](https://github.com/BehavioralDataAnalysis/R_package/actions/runs/50520985539) (18:03) | PR #27 | 10m54s | 1m43s | 54s | 40s | miss |
| [50521362527](https://github.com/BehavioralDataAnalysis/R_package/actions/runs/50521362527) (18:06) | PR #27 | 7m36s | 29s | 48s | 36s | miss; this run saved the cache at 18:15:17 |
| [50521969366](https://github.com/BehavioralDataAnalysis/R_package/actions/runs/50521969366) (18:12) | PR #27 | 7m28s | 23s | 45s | 34s | miss (started before 18:15:17) |
| [50525526322](https://github.com/BehavioralDataAnalysis/R_package/actions/runs/50525526322) (18:45) | push to `main` | still installing after 7.5 min when I last looked | 1m27s | 50s | 51s | miss (a PR cache is not visible from `main`) |

All three PR runs computed the same R-devel cache key: `Ubuntu 26.04.1 LTS-R version 4.7.0 (ge:17; iid:2fdf6c18-…)-x86_64-1-962fc7e…`. Each logged `Cache not found for input keys`, then `Will install 74 packages`, and installed every one from source. The repository's cache list (`gh api repos/…/actions/caches`) shows one R-devel cache entry (69 MB), scoped to `refs/pull/27/merge`. The release, oldrel-1, Windows and macOS jobs had exact-key cache hits (`Cache hit occurred on the primary key …, not saving cache`).

### 1.3 Inside the R-devel dependency step **[own observation, run 50521969366]**

- `pak::repo_status()` lists the RSPM repo `https://packagemanager.posit.co/cran/__linux__/resolute/latest` as `platform: source`, `r_version: 4.7`. Every package in the lockfile has `"platform": "source"`, `"binary": false`.
- 71 packages were built from source. The `✔ Built …` lines add up to **394 s** of the step's 434 s. Slowest builds: sass 65.7 s, stringi 54.2 s, RcppEigen 34.7 s, RcppNumerical 19.6 s, testthat 18.6 s, vctrs 17.9 s, farver 17.1 s, Rcpp 16.8 s, jsonlite 13.9 s, fastLogisticRegressionWrap 12.5 s.
- **The builds are serial.** Each `Built` timestamp is the previous one plus the reported duration: backports 18:13:43.7 (1.3 s), base64enc 18:13:44.8 (1.1 s), brio 18:13:45.9 (1.0 s), cli 18:13:53.7 (7.8 s), and so on.
- Where the heavy packages come from **[from DESCRIPTION and pak's lockfile]**: sass and bslib come through `rmarkdown` (Suggests, needed for the vignette). stringi comes through `stringr` (Imports). Rcpp, RcppEigen and RcppNumerical come through `fastLogisticRegressionWrap` (Imports). farver comes through `scales` (Imports). testthat is in Suggests.

As a cross-check, a direct request to P3M for `stringi_1.8.9.tar.gz` with an R 4.7.0 user agent returned `X-Package-Type: source`. With an R 4.6.2 user agent it returned `X-Package-Type: binary`, `X-Package-Binary-Tag: 4.6-resolute`. **[own check with `curl -I`]**

### 1.4 What is *not* slow

- **`R CMD check` itself:** 28 to 61 s. On Windows: build and vignettes 8 s, install 8 s, examples ~20 s, tests 7 s, vignette re-build 4 s. **[own observation]** The tests (`tests/testthat/`, with a 1e6-row data frame built in `setup.R`) take 5 to 7 s.
- **setup-pandoc:** 1 to 4 s.
- **Test coverage:** 1m14s, of which covr is 7 s. It runs in parallel with the check matrix, so it never sets the wall-clock.
- **setup-r on macOS:** 55 to 69 s, the slowest `setup-r`, but macOS is not on the critical path.

## 2. Why R-devel gets no binaries and no cache

### 2.1 No binaries for R-devel anywhere

- P3M "provides binary packages for the current R version and the four previous minor versions". For `__linux__/<distro>` URLs it uses the R client's user agent to pick the R version, and it "falls back to serving the source version of the package" when no binary exists. Ubuntu 26.04 (resolute) is a supported distribution. The page says nothing about R-devel. ([P3M: Serving Package Binaries](https://docs.posit.co/rspm/admin/serving-binaries.html))
- P3M's status API lists `r_versions: 4.6, 4.5, 4.4, 4.3, 4.2, 3.6` today. ([P3M status API](https://packagemanager.posit.co/__api__/status))
- pak decides for itself whether to ask P3M for binaries. `pkgcache::ppm_has_binaries()` computes `current_rver <- get_minor_r_version(getRversion())` and requires `current_rver %in% rver`, where `rver` comes from that status API. ([pkgcache R/ppm.R](https://github.com/r-lib/pkgcache/blob/main/R/ppm.R)) So on R 4.7.0 (devel) pak always installs from source.
- The workflow's `http-user-agent: 'release'` makes `setup-r` write `options(HTTPUserAgent = "R/4.6.2 R (4.6.2 …)")` into `~/.Rprofile` ([installer.ts](https://github.com/r-lib/actions/blob/v2/setup-r/src/installer.ts)). **[inference]** pak's decision above is based on `getRversion()`, not that option, and the log confirms pak still resolved source packages. The setting comes from r-lib's template and is harmless, but it does not give R-devel binaries.
- r2u (Ubuntu apt binaries of CRAN) says it supports R 4.6.0, the current release, and does not mention R-devel. ([r2u](https://eddelbuettel.github.io/r2u/))
- **[inference]** Even if release binaries could be forced onto R-devel, that would defeat the point of the R-devel job, which is to catch breakage from R-devel changes. Binaries built against 4.6 are not guaranteed to work against R-devel internals. That is why the cache key carries the internals ID (next section).

### 2.2 The R-devel cache key changes every day

- `setup-r-dependencies` builds its cache key from the OS version, an R version string, the architecture, `cache-version` and a hash of the pak lockfile. For R-devel the R version string is `paste0("R version ", getRversion(), " (ge:", ge_ver, "; iid:", .Internal(internalsID()), ")")`. For releases it is `R.version.string`. The `restore-keys` fallback is the same string without the lockfile hash. ([setup-r-dependencies action.yaml](https://github.com/r-lib/actions/blob/v2/setup-r-dependencies/action.yaml), lines 175 to 183 and 221 to 222)
- `setup-r` documents `r-version: 'devel'` as "the last daily development snapshot available" ([setup-r action.yml](https://github.com/r-lib/actions/blob/v2/setup-r/action.yml)). On Ubuntu 26.04 it resolves to the rolling file `https://cdn.posit.co/r/ubuntu-2604/pkgs/r-devel_1_amd64.deb` ([rversions API](https://api.r-hub.io/rversions/resolve/devel/linux-ubuntu-26.04/x86_64)). That file reported `Last-Modified: Fri, 18 Dec 2026 04:55:31 GMT` when I checked. **[own check, a single observation, so the exact rebuild time is not established]**
- **[inference]** Each new R-devel build has a new internals ID, so the R-devel cache is valid for about one day. The `restore-keys` fallback does not help across days, because the ID is in the prefix.
- `cache-version` only lets you start a fresh cache ([setup-r-dependencies README](https://github.com/r-lib/actions/blob/v2/setup-r-dependencies/README.md)). It cannot make R-devel caches last longer.

### 2.3 Cache scope on GitHub

- "Workflow runs can restore caches created in either the current branch or the default branch (usually `main`)." A run triggered by a pull request can also restore caches from its base branch. A cache made by a pull request run "is created for the merge ref (`refs/pull/.../merge`)", so the base branch and other PRs cannot use it. Entries unused for 7 days are evicted, and the default limit is 10 GB per repository. "You cannot change the contents of an existing cache." ([GitHub: Dependency caching reference](https://docs.github.com/en/actions/reference/workflows-and-actions/dependency-caching))
- `GITHUB_REF` for `pull_request` is `refs/pull/PULL_REQUEST_NUMBER/merge` ([GitHub: events](https://docs.github.com/en/actions/reference/workflows-and-actions/events-that-trigger-workflows)).
- **[own observation]** Later pushes to the same PR do restore that PR's merge-ref caches. Release ubuntu took 1m43s for dependencies on the first push and 29 s and 23 s on the next two.
- Consequences for this repo **[inference]**:
  - `develop` gets no CI runs of its own: `check-standard` triggers only on PRs to `main` and pushes to `main`. So the only caches a new PR can inherit are those on `main`.
  - `main` only gets a fresh R-devel cache when a PR is merged. That cache is useful only until the next R-devel snapshot, so in practice the first run of every new PR compiles everything.

## 3. Options that keep full coverage

### 3.1 Parallel source builds: `Ncpus` (recommendation 1)

**Facts:**

- `setup-r` has an input `Ncpus` ("Value to set the R option `Ncpus` to.") with **default `'1'`**. It writes `options(Ncpus = …)` into `~/.Rprofile`. ([setup-r action.yml](https://github.com/r-lib/actions/blob/v2/setup-r/action.yml), [installer.ts](https://github.com/r-lib/actions/blob/v2/setup-r/src/installer.ts))
- pak installs with `install_package_plan(plan, …, num_workers = get_num_workers())` ([pkgdepends R/pkg-installation.R](https://github.com/r-lib/pkgdepends/blob/main/R/pkg-installation.R)). `get_num_workers()` reads `getOption("Ncpus")` and falls back to the logical CPU count only when the option is unset ([pkgdepends R/utils.R](https://github.com/r-lib/pkgdepends/blob/main/R/utils.R)). So the explicit `1` from setup-r makes pak build serially.
- pak's scheduler starts a source build whenever a worker is free and all of that package's dependencies are installed ([pkgdepends R/install-plan.R](https://github.com/r-lib/pkgdepends/blob/main/R/install-plan.R), `select_next_task()`). So independent packages can build at the same time.
- Standard runners for public repositories: Linux and Windows have 4 CPUs and 16 GB RAM; macOS arm64 has 3 CPUs and 7 GB. ([GitHub-hosted runners](https://docs.github.com/en/actions/reference/runners/github-hosted-runners)) The repository is public. **[own check]**

**Change (illustrative, not applied):**

```yaml
      - uses: r-lib/actions/setup-r@v2
        with:
          r-version: ${{ matrix.config.r }}
          http-user-agent: ${{ matrix.config.http-user-agent }}
          Ncpus: 4
```

**Expected saving [inference, untested]:** the R-devel builds total 394 s of CPU work. With 4 workers the floor is about 100 s. The longest dependency chains are roughly Rcpp → RcppEigen → RcppNumerical → fastLogisticRegressionWrap (~84 s) and digest → htmltools → sass → bslib → rmarkdown (~80 s), so the floor is about 90 to 100 s. Allowing for imperfect packing, the step should drop from ~7.5 min to roughly 2 to 2.5 min, and the R-devel job from ~8.6 min to ~4 min. On the release, oldrel and macOS/Windows jobs almost nothing is compiled, so the setting should make no difference there.

**Coverage cost:** none. The same packages are built the same way, just concurrently.

**Risks:** concurrent C++ builds (stringi, sass, RcppEigen) use more memory, but 16 GB on 4 CPUs is ample **[inference]**. I found no documented reason why setup-r defaults to 1. Verify with one trial run, ideally a `workflow_dispatch` or a throwaway PR.

A further, untested idea **[inference]**: setting `MAKEFLAGS: -j2` as an environment variable could also parallelise compilation *inside* the biggest single packages (sass, stringi). Combined with 4 workers it would oversubscribe the CPUs, so try it only if the critical path turns out to be one package.

### 3.2 Warm the R-devel cache on `main` every night (recommendation 2)

**Facts:**

- A PR into `main` can restore caches created on `main` ([dependency caching](https://docs.github.com/en/actions/reference/workflows-and-actions/dependency-caching)). The R-devel key changes once per R-devel snapshot (section 2.2).
- "Scheduled workflows run on the latest commit on the default branch." The `schedule` event "can be delayed during periods of high loads", and "High load times include the start of every hour". "In a public repository, scheduled workflows are automatically disabled when no repository activity has occurred in 60 days." ([GitHub: events that trigger workflows](https://docs.github.com/en/actions/reference/workflows-and-actions/events-that-trigger-workflows))
- Standard GitHub-hosted runners are free in public repositories ([GitHub Actions billing](https://docs.github.com/en/billing/concepts/product-billing/github-actions)).

**Change (illustrative, not applied):** add to the `on:` block of `check-standard.yaml`:

```yaml
  schedule:
    - cron: '23 7 * * *'   # daily, after the R-devel snapshot (seen at ~05:00 UTC), off the top of the hour
```

**Expected saving [inference]:** on days when the nightly run finished after that day's R-devel snapshot, the R-devel job of a PR restores the cache. Its dependency step then behaves like release ubuntu (~25 to 30 s), and the job takes ~1.5 to 2 min. If the PR changes DESCRIPTION, the lockfile hash changes. The `restore-keys` prefix still matches, though, so pak only builds the packages that changed. The PR wall-clock then falls to that of the Windows/macOS jobs, ~2.5 min.

**Coverage cost:** none. It *adds* a daily `R CMD check` of `main` on all five configurations, which also catches R-devel or dependency breakage between PRs. That is useful ahead of a CRAN submission.

**Limits:**

- The snapshot time is a single observation (section 2.2). If R-devel is rebuilt after the cron, that day's PRs miss the cache again. Recommendation 1 limits the damage.
- Every cron run stores five cache entries of 40 to 70 MB. With a 7-day idle eviction and a 10 GB limit, that is not a problem. **[inference]**
- To warm only R-devel, the scheduled run could use a smaller matrix. That would need a separate workflow file or an `if:` on the matrix. Running the full matrix nightly is simpler and costs nothing in a public repo. **[inference]**

### 3.3 `concurrency` with `cancel-in-progress` (recommendation 3)

**Facts:**

- "To also cancel any currently running job or workflow in the same concurrency group, specify `cancel-in-progress: true`." GitHub's documented example `group: ${{ github.head_ref || github.run_id }}` cancels only on `pull_request` events, because `head_ref` is undefined otherwise and the group falls back to the unique run ID. ([GitHub: control workflow concurrency](https://docs.github.com/en/actions/how-tos/write-workflows/choose-when-workflows-run/control-workflow-concurrency))
- r-lib's own examples use concurrency only for non-PR jobs such as pkgdown deploys ([examples README](https://github.com/r-lib/actions/blob/v2/examples/README.md)). The check template has none ([check-standard.yaml](https://github.com/r-lib/actions/blob/v2/examples/check-standard.yaml)).

**Change (illustrative, not applied):** at the top level of both workflows:

```yaml
concurrency:
  group: ${{ github.workflow }}-${{ github.head_ref || github.run_id }}
  cancel-in-progress: true
```

**Effect [inference]:** on PR #27, three pushes within 9 minutes ran three full matrices at once. Each one compiled R-devel from scratch (sections 1.2 and 2.3). With cancellation only the latest run survives. That saves runner time and makes it obvious which run counts, but it does not make the latest run itself faster.

**Coverage cost:** none for the final commit. Superseded commits are not checked, which is the intent.

**Trade-off:** the `actions/cache` version pinned in setup-r-dependencies saves the cache in a post step with `post-if: "success()"` ([actions/cache action.yml at the pinned SHA](https://github.com/actions/cache/blob/27d5ce7f107fe9357f9df03efb73ab90386fccae/action.yml)). So a cancelled R-devel job saves nothing. With rapid pushes, the R-devel job may never finish and never warm the PR's cache. Recommendations 1 and 2 cover that case.

### 3.4 Skip runs for changes that cannot affect the package (recommendation 4)

**Facts:**

- "When all the path names match patterns in `paths-ignore`, the workflow will not run." If a workflow is skipped because of path filtering, "checks associated with that workflow will remain in a 'Pending' state", and "A pull request that requires those checks to be successful will be blocked from merging." ([GitHub: workflow syntax, paths](https://docs.github.com/en/actions/reference/workflows-and-actions/workflow-syntax))
- `main` has no branch protection and no rulesets today (`gh api …/branches/main/protection` → 404; `…/rulesets` → `[]`). **[own check]**
- `.Rbuildignore` already excludes `^docs$`, `^CLAUDE\.md$`, `^\.claude$`, `^GLOSSARY\.md$`, `^\.github$` and others. **[from the repo]**

**Change (illustrative, not applied):**

```yaml
  pull_request:
    branches: [main, master]
    paths-ignore: ['docs/**', 'GLOSSARY.md', 'CLAUDE.md', '.claude/**']
```

Do **not** list `README.md`, `NEWS.md` or `vignettes/**`: they go into the tarball and are checked. `.github/**` is build-ignored but should still trigger a run, so that workflow edits get tested.

**Saving:** a docs-only PR (research notes, ADRs, glossary) skips every job.

**Coverage cost:** none **[inference]**, because the ignored files never reach `R CMD build`.

**Risk:** if required status checks are added to `main` later, docs-only PRs will sit at "Pending". At that point either remove the filter or add a no-op job with the same check names.

### 3.5 Housekeeping (recommendation 5, no real speed gain)

- r-lib's current `check-standard.yaml` uses `actions/checkout@v6`, triggers `pull_request` on all branches, sets `permissions: read-all`, does not pass `use-public-rspm`, and adds `build_args: 'c("--no-manual","--compact-vignettes=gs+qpdf")'` ([template](https://github.com/r-lib/actions/blob/v2/examples/check-standard.yaml)). This repo's file still has `actions/checkout@v3` and `use-public-rspm: true`.
- `use-public-rspm` already defaults to `"true"`, which "enables it on x86_64 Windows and Linux runners" ([setup-r action.yml](https://github.com/r-lib/actions/blob/v2/setup-r/action.yml); `shouldUsePublicRspm()` in [installer.ts](https://github.com/r-lib/actions/blob/v2/setup-r/src/installer.ts)), so the explicit line is redundant.
- **Speed effect:** checkout takes 0 to 7 s today **[own observation]**, so upgrading saves little. `--compact-vignettes=gs+qpdf` would add a few seconds while catching the CRAN NOTE about vignette size earlier **[inference]**, which slightly *increases* CRAN-relevant coverage.

## 4. Interactions worth knowing

1. **Recommendations 1 and 2 overlap but are not redundant.** Recommendation 2 removes the compile on days when the cache is warm. Recommendation 1 shortens it on the days it misses, and also for the nightly run itself. **[inference]**
2. **Test coverage is already fine.** Its dependency step is 31 s with a warm binary cache, and covr takes 7 s. It runs on every `pull_request` (any branch) and on pushes to `main`. Because it runs in parallel with the check matrix, merging it into a check job would save runner minutes but no wall-clock time, and would tie coverage reporting to one matrix job. **[inference]**
3. **Cancelled runs save no cache** (section 3.3).
4. **The runner image:** the job logs report `Ubuntu 26.04.1 LTS` for `ubuntu-latest` **[own observation]**, while the runner docs table links `ubuntu-latest` to the 24.04 image readme ([runners](https://docs.github.com/en/actions/reference/runners/github-hosted-runners)). This does not change any recommendation, because P3M and r2u both support 26.04 ([P3M](https://docs.posit.co/rspm/admin/serving-binaries.html), [r2u](https://eddelbuettel.github.io/r2u/)).
5. **Package design affects CI time.** About 84 s of the 394 s R-devel compile is the Rcpp/RcppEigen/RcppNumerical/fastLogisticRegressionWrap chain. If that dependency goes away (see [logistic-regression-backends.md](logistic-regression-backends.md) and ADR 0002), the R-devel compile shrinks accordingly. A Rust backend would add a `cargo` build of the package itself to every job. **[inference]**

## 5. Options considered and not recommended

| Option | Saving | Why not |
|---|---|---|
| Run R-devel only on push to `main` / nightly, not on PRs | ~6 to 7 min off the PR wall-clock | Loses pre-merge R-devel coverage, and CRAN checks on R-devel. Keep it as a fallback if recommendations 1 and 2 turn out not to be enough. **[inference]** |
| Make pak use P3M release binaries on R-devel | ~7 min | pak decides from `getRversion()`, so there is no supported switch ([pkgcache ppm.R](https://github.com/r-lib/pkgcache/blob/main/R/ppm.R)). It would also mix 4.6 binaries with R-devel, which weakens the very check the job exists for. **[inference]** |
| r2u on the R-devel job | ~7 min | r2u targets the current release, R 4.6 ([r2u](https://eddelbuettel.github.io/r2u/)). Same objection as above. |
| A custom `actions/cache` for R-devel with a key that leaves out the internals ID | ~7 min on most days | r-lib put the ID into the key on purpose (section 2.2). Packages compiled against an older R-devel snapshot can break or hide real failures. **[inference]** |
| Drop `--as-cran` or `--no-build-vignettes`, or skip examples | A few seconds (the whole check step is 28 to 61 s) | Costs exactly the CRAN-relevant coverage the matrix exists for. Defaults are `args: c("--no-manual", "--as-cran")`, `build_args: "--no-manual"`, `error-on: "warning"` ([check-r-package README](https://github.com/r-lib/actions/blob/v2/check-r-package/README.md)). |
| Drop `setup-pandoc` | 1 to 4 s | Negligible. Pandoc is needed for the rmarkdown vignette. |
| Shrink tests (for example the 1e6-row fixture in `tests/testthat/setup.R`) | ≤ 5 s | Tests are not a bottleneck. |
| Larger (paid) runners | Some, on the compile | Not free. Recommendation 1 already uses the 4 CPUs the free runner has. |

## 6. Open questions

1. **Does `Ncpus: 4` deliver the predicted 2 to 2.5 min?** One trial run will tell. Also check whether r-lib had a reason for the default of 1 (I found none in the action's docs or source).
2. **When and how often is the R-devel `.deb` rebuilt?** I have one `Last-Modified` reading (Fri 18 Dec 2026, 04:55 UTC). The cron time in recommendation 2 depends on it. Checking the cache keys of a few nightly runs would settle it.
3. **Will `main` get required status checks before the CRAN release?** If so, the `paths-ignore` filter in recommendation 4 needs the pending-check workaround.
4. **Is the R-devel job on PRs worth its cost to the author?** If the measured gains from 1 and 2 are not enough, the fallback (R-devel only nightly and on `main`) is a coverage-timing decision for the author, not a technical one.

## Sources

- This repo's runs: [50521969366](https://github.com/BehavioralDataAnalysis/R_package/actions/runs/50521969366), [50521969408](https://github.com/BehavioralDataAnalysis/R_package/actions/runs/50521969408), [50521362527](https://github.com/BehavioralDataAnalysis/R_package/actions/runs/50521362527), [50520985539](https://github.com/BehavioralDataAnalysis/R_package/actions/runs/50520985539), [50525526322](https://github.com/BehavioralDataAnalysis/R_package/actions/runs/50525526322)
- r-lib/actions (v2 = commit `1e03434`, 2026-12-14): [setup-r-dependencies action.yaml](https://github.com/r-lib/actions/blob/v2/setup-r-dependencies/action.yaml), [setup-r-dependencies README](https://github.com/r-lib/actions/blob/v2/setup-r-dependencies/README.md), [setup-r action.yml](https://github.com/r-lib/actions/blob/v2/setup-r/action.yml), [setup-r installer.ts](https://github.com/r-lib/actions/blob/v2/setup-r/src/installer.ts), [check-r-package README](https://github.com/r-lib/actions/blob/v2/check-r-package/README.md), [examples/check-standard.yaml](https://github.com/r-lib/actions/blob/v2/examples/check-standard.yaml), [examples README](https://github.com/r-lib/actions/blob/v2/examples/README.md)
- [actions/cache action.yml at the SHA pinned by setup-r-dependencies](https://github.com/actions/cache/blob/27d5ce7f107fe9357f9df03efb73ab90386fccae/action.yml)
- pak internals: [pkgcache R/ppm.R](https://github.com/r-lib/pkgcache/blob/main/R/ppm.R), [pkgdepends R/utils.R](https://github.com/r-lib/pkgdepends/blob/main/R/utils.R), [pkgdepends R/pkg-installation.R](https://github.com/r-lib/pkgdepends/blob/main/R/pkg-installation.R), [pkgdepends R/install-plan.R](https://github.com/r-lib/pkgdepends/blob/main/R/install-plan.R)
- Posit Package Manager: [Serving Package Binaries](https://docs.posit.co/rspm/admin/serving-binaries.html), [status API](https://packagemanager.posit.co/__api__/status); R builds: [rversions resolve API (devel, Ubuntu 26.04)](https://api.r-hub.io/rversions/resolve/devel/linux-ubuntu-26.04/x86_64)
- [r2u](https://eddelbuettel.github.io/r2u/)
- GitHub Docs: [dependency caching](https://docs.github.com/en/actions/reference/workflows-and-actions/dependency-caching), [GitHub-hosted runners](https://docs.github.com/en/actions/reference/runners/github-hosted-runners), [concurrency](https://docs.github.com/en/actions/how-tos/write-workflows/choose-when-workflows-run/control-workflow-concurrency), [workflow syntax (paths)](https://docs.github.com/en/actions/reference/workflows-and-actions/workflow-syntax), [events (schedule, pull_request)](https://docs.github.com/en/actions/reference/workflows-and-actions/events-that-trigger-workflows), [Actions billing](https://docs.github.com/en/billing/concepts/product-billing/github-actions)

## Note on `.Rbuildignore`

`.Rbuildignore` already contains `^docs$`, so this file is excluded from the CRAN build tarball. No change needed.
