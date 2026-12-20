# What CRAN requires of a first submission (December 2026), and where this package falls short

Research for issue #4 (map: #1). Researched 2026-12-18 against the sources below; package state is commit `31bd276` on `main`.

## Short answer

CRAN wants a tarball that passes `R CMD check --as-cran` on current R-devel with no ERRORs or WARNINGs. Any NOTEs left over must be explained. A first submission always gets one NOTE ("New submission") and a review by a person. That review is strict about four things: the DESCRIPTION wording, an `Authors@R` field that matches the generated Maintainer field, `\value` and examples for every exported function, and how much CPU and how many cores the examples, tests and vignettes use. The package is close on structure, and the license setup is already correct. It fails some of these checks, though, and it has a few risks that no one has measured: R CMD check has never run on CI, and Rtools is not installed locally.

## Sources (primary first)

| Short name | Source |
|---|---|
| Policy | CRAN Repository Policy, https://cran.r-project.org/web/packages/policies.html (page shows `$Revision: 6985 $`) |
| Checklist | CRAN submission checklist, https://cran.r-project.org/web/packages/submission_checklist.html |
| WRE | *Writing R Extensions*, R 4.6.1 (2026-06-24), local copy `doc/manual/R-exts.html`, section 1.1.1 "The DESCRIPTION file" and section 2.1.x on `\donttest` |
| R-ints | *R Internals*, R 4.6.1, section "Tools" (the `_R_CHECK_*` variables and the list that `--as-cran` turns on) |
| tools | Source of R 4.6.1's `tools` package (`.check_packages`, `.check_package_depends`, `.check_package_CRAN_incoming`), read and run locally against this repo |
| Cookbook | CRAN Cookbook by CRAN-team assistant B. Altmann and J. Daly, https://contributor.r-project.org/cran-cookbook/ (pages `description_issues`, `code_issues`, `docs_issues`) |
| r-pkgs | Wickham & Bryan, *R Packages* 2e, https://r-pkgs.org/release.html and https://r-pkgs.org/description.html |
| extrachecks | Community list of ad hoc reviewer requests, https://github.com/DavisVaughan/extrachecks (secondary; used only where it agrees with the primary sources) |
| testthat | https://testthat.r-lib.org/articles/parallel.html |

## What CRAN requires

### Process
- Upload through the web form, not by email. The upload is a tarball named `PACKAGE_VERSION.tar.gz`, built by `R CMD build` [Policy].
- Run `R CMD check --as-cran` "on the tarball to be uploaded", "with the current version of R-devel". "In principle, packages must pass `R CMD check` without warnings or significant notes" [Policy]. r-pkgs adds: fix all ERRORs and WARNINGs, explain leftover NOTEs in `cran-comments.md`, and run `devtools::check_win_devel()` [r-pkgs release].
- CRAN emails a confirmation link that must be clicked. Otherwise "your package is not actually submitted" [r-pkgs release; Policy].
- A first submission always produces the NOTE "New submission" and is reviewed by a person [r-pkgs release]. If it is rejected, fix the problems, bump the version and resubmit, with a "Resubmission" section in `cran-comments.md` [r-pkgs release].
- r-pkgs lists these extras for a first release: `NEWS.md` (`usethis::use_news_md()`), `cran-comments.md` (`usethis::use_cran_comments()`), and README install instructions that point at CRAN [r-pkgs release].
- The Policy does not mention generative AI or LLM-written code.

### DESCRIPTION
- **Title**: use title case. `tools::toTitleCase` can help. No markup, no trailing period, no package name. Put software in single quotes and book titles in double quotes. Listings may cut the title at 65 characters [WRE 1.1.1]. `R CMD check --as-cran` runs this check itself and reports a NOTE [tools: `.check_package_CRAN_incoming`].
- **Description**: one paragraph that is "comprehensive". It is "good practice not to start with the package name, 'This package' or similar". Put book titles in double quotes and software or package names in single quotes, and put URLs in `<...>` [WRE 1.1.1]. Make it "as informative as possible… if in doubt, make it longer rather than shorter". Write function names as `foo()` [Checklist]. Citations "should be in author-year style, followed by a DOI or ISBN for published materials" [Policy]. The form is `authors (year, ISBN:...)` with no space after the colon [Cookbook]. Explain acronyms [Cookbook].
- **Authors@R** is "required" for CRAN submissions, and ORCID is "strongly encouraged" [WRE 1.1.1]. If Authors@R is present, the Author and Maintainer fields are generated from it [WRE]. "Any manual modifications that differ from the auto-generated fields will result in automatic rejection by CRAN" [Cookbook]. R CMD check reports the NOTE "Maintainer field differs from that derived from Authors@R" [tools: `.check_packages`]. List copyright holders with the `cph` role [Policy; r-pkgs release]. Reviewers ask for `cph` even for a sole author [extrachecks].
- **Maintainer**: "a single designated maintainer (a person, not a mailing list)". The address "must be kept up to date, and be usable for information mailed by the CRAN team without any form of filtering, confirmation…" [Policy]. It must be a "valid (RFC 2822) email address … valid for the lifetime of the package" [WRE].

### License
- For `License: MIT + file LICENSE`, the `LICENSE` file holds only the `YEAR:` and `COPYRIGHT HOLDER:` lines [R's `share/licenses/MIT` template; Cookbook]. The full MIT text belongs only in an Rbuildignored `LICENSE.md`.

### Examples, tests, vignettes
- Every exported function needs `\value` [Cookbook docs_issues; extrachecks] and an example [r-pkgs release: "Ensure every exported function has `@returns` and `@examples`"].
- `\dontrun{}` is only for code that "really cannot be executed" [extrachecks; WRE]. `\donttest{}` does not help with CPU time: `--as-cran` runs `\donttest` code anyway (`_R_CHECK_DONTTEST_EXAMPLES_` defaults to true under `--as-cran`) [R-ints]. WRE says `\donttest` "should be needed only occasionally" [WRE].
- **Cores**: code "must never use more than two [threads/cores] simultaneously" [Policy]. Under CRAN checks, `_R_CHECK_LIMIT_CORES_` is TRUE, which makes it an error for package `parallel` to start more than 2 children [R-ints]. CRAN also reports examples, tests and vignettes whose CPU-to-elapsed time ratio is high [R-ints].
- **Time**: "Checking the package should take as little CPU time as possible". Examples should take "no more than a few seconds each". Long tests and vignettes can be made optional [Policy]. R CMD check flags examples over 5 s [R-ints]. CRAN reports "Overall checktime … > 10 min" [Cookbook].
- Do not change the user's `options()`, `par()` or working directory. In examples and vignettes, reset them afterwards [Cookbook code_issues].
- Use Suggests packages conditionally in examples, tests and vignettes [Policy; WRE].

### Compiled code
- Code must be portable across platforms and compilers, must not turn off compiler diagnostics, and must not call `abort`/`exit` [Policy]. The tarball may not contain binaries such as `.o` or `.dll` files [Policy].

### URLs
- `--as-cran` checks the URLs in DESCRIPTION, the Rd files, `README.md` and `NEWS.md`. It reports redirects (`_R_CHECK_URLS_SHOW_301_STATUS_`) and non-canonical CRAN links [R-ints; tools `url_db_from_package_sources`].

## Gaps in this package

Rated by how likely each is to block acceptance. "Confirmed" means R 4.6.1's own check code reproduced it on this repo, or I fetched the URL.

### Will cause a NOTE or a near-certain rejection

1. **Maintainer and Authors@R disagree (confirmed).** `DESCRIPTION` has both fields. Authors@R produces `Florent Buisson <masked alias A>`, but the explicit `Maintainer:` field is `Florent <masked alias B>`: a different address, and the name lacks the surname. R CMD check reports "Maintainer field differs from that derived from Authors@R", and the Cookbook calls this an automatic rejection. Fix: delete the `Maintainer:` line and keep one address in Authors@R. (The package doc in `R/BehavioralDataAnalysis-package.R` also hard-codes `@author` with an email address. The `@author` tag can simply go, because roxygen takes it from DESCRIPTION.)
2. **The Title is not in title case (confirmed).** `--as-cran` reports: "The Title field should be in title case… 'Bootstrap and Sampling Functions for Behavioral Data Analysis'". Fix: change "For" to "for".
3. **The Description field does not follow CRAN's form.** It has two short sentences. The book title is not in double quotes. There is no author-year-ISBN citation, which should look like `Buisson (2021, ISBN:978-1-492-06137-3)`. O'Reilly lists 9781492061373 (print) and 9781492061366 (ebook); the maintainer should pick one. The text does not say what the package does (`boot_ci()`, `boot_ci_regression()`, `pair()`, `paired_assign()`). "Traditional statistics" is vague, and reviewers often ask for exactly this kind of change.
4. **An exported function has no example.** `boot_ci_regression()` is exported but its Rd has no `\examples`. `argpartsort()` is a helper that is exported and documented. It could be unexported, or kept with its example.
5. **An example changes a global option.** The `boot_ci()` example calls `options(mc.cores = 2)` and never restores it. That is the Cookbook's standard "do not change the user's options" request. The option has no effect anyway, because the code uses `doParallel::registerDoParallel(cores = )`, not `mc.cores`.
6. **README URLs fail the URL check (confirmed with HEAD requests).** `https://smile.amazon.com/...` returns `301` (AmazonSmile was shut down). Amazon itself answers HEAD requests with `405`. `https://cran.r-project.org/web/packages/boot/index.html` is not the canonical form, which is `https://CRAN.R-project.org/package=boot`. All three produce URL NOTEs, because `README.md` is in the tarball. An O'Reilly link or the ISBN avoids the Amazon problem.

### Risks: likely to cause problems, but not yet measured

7. **Tests may use more than 2 cores.** `DESCRIPTION` sets `Config/testthat/parallel: true`. testthat then starts `getOption("Ncpus", 2)` worker processes [testthat], and inside them the large-data tests call `registerDoParallel(cores = 2)`. So up to 2 × (1 + 2) R processes can be busy at once, against the 2-core policy. On Linux, `_R_CHECK_TEST_TIMING_CPU_TO_ELAPSED_THRESHOLD_` would flag this. Fixes include dropping the parallel setting, or `skip_on_cran()` on the large-data tests.
8. **Tests are heavy.** `tests/testthat/setup.R` builds a 1,000,000-row data frame on every test run, once per parallel worker. Three tests bootstrap over it, which is the code path that runs only above 5e5 rows. No timings exist yet. Policy asks for "as little CPU time as possible". Those tests should be `skip_on_cran()`, or the row threshold should become an argument so tests can exercise the parallel path on small data.
9. **The default core count ignores the 2-core rule.** When `cores` is not supplied and data has more than 5e5 rows, `boot_ci()` and `boot_ci_regression()` use `parallel::detectCores() - 1` (`R/boot_ci.R:55`, `R/boot_ci_regression.R:101`). That is fine for users, because no current example or test reaches it. But it also overrides the documented default `cores = 2`, and `detectCores()` can return `NA`. The Cookbook recommends a cores argument that defaults to 2 or fewer.
10. **The compiled code is unused and may not compile everywhere.** No R code calls `src/cpp_argpartsort.cpp` or `src/n_smallest_indices.cpp`, because `argpartsort()` is pure R. `n_smallest_indices.cpp` uses `std::iota` without `#include <numeric>`, which can fail on strict toolchains such as clang/libc++ in CRAN's check farm. Removing `src/` would also remove Rcpp from Imports and LinkingTo, the `useDynLib`, and all the compiled-code checks. This is the simplest way to avoid portability failures. (The Policy does not forbid unused code. This is a recommendation.)
11. **R CMD check has never run.** The repository's `R-CMD-check` and `test-coverage` workflows exist, but GitHub reports 0 runs. Locally, R 4.6.1 is installed but Rtools/`make` is not, and `doParallel`, `foreach`, `fastLogisticRegressionWrap` and `testthat` are not installed. So nobody has seen a full check result. The workflows also pin `actions/checkout@v3` and `actions/upload-artifact@v3`. v3 of upload-artifact was retired by GitHub, so the coverage workflow's failure step will error.

### Housekeeping that r-pkgs expects for a first release

12. There is no `NEWS.md` and no `cran-comments.md`. Both should be created with usethis, and `cran-comments.md` should be Rbuildignored.
13. Authors@R has no `cph` role. Reviewers routinely ask for one, and `LICENSE` names the copyright holder as "BehavioralDataAnalysis authors". No ORCID is given, which is encouraged but not required.
14. README still says "WORK IN PROGRESS" and installs from GitHub. `man/figures/README-pressure-1.png` is a leftover from the usethis template and ships in the tarball.
15. The vignette's `VignetteIndexEntry` and title are the slug `bootstrap-confidence-intervals`. The link to the `boot` package has the URL in quotes, `('https://...')`, which renders as a broken link. A stale `vignettes/bootstrap-confidence-intervals.html` is committed even though `vignettes/.gitignore` ignores `*.html`. The vignette also uses `MASS`, a Suggests package, without checking that it is installed. `MASS` is a recommended package, so this is low risk.
16. `DESCRIPTION` indents `stringr` with a tab, unlike the other entries. This is cosmetic.

## Already meets the requirements

- **License**: `License: MIT + file LICENSE`. `LICENSE` holds exactly the `YEAR:` and `COPYRIGHT HOLDER:` lines from R's MIT template. The full text is in `LICENSE.md`, which `.Rbuildignore` excludes. Having both files is correct.
- `Authors@R` is present, with exactly one `cre`.
- The Description does not start with the package name or "This package". The Title is 61 characters, under the 65 at which listings cut it off.
- The package name is free on CRAN: the incoming check reports only "New submission", with no name conflict.
- All strong dependencies are on CRAN. `fastLogisticRegressionWrap` 1.2.0 is current and not archived.
- `NAMESPACE` imports `parallel` without listing it in Imports. That is allowed for base packages (`.check_package_depends` exempts them), so it is not an error.
- Approximate `codetools` usage checks on `R/` found no undefined globals.
- Every exported function and dataset has `\value` or `\format`. No examples use `\dontrun` or `\donttest`. The existing examples use 6-row data (timings not measured, but they should be trivial).
- `.Rbuildignore` excludes `.github`, `dev_utils`, `docs`, `codemeta.json`, `_pkgdown.yml`, `README.Rmd` and `.Rproj`.

## Suggested order before submitting (for planning tickets, not done here)

1. Clean up DESCRIPTION (gaps 1–3, 13).
2. Decide whether to drop `src/` (gap 10).
3. Make tests and examples CRAN-safe for cores and time (gaps 5, 7–9).
4. Add the missing example (gap 4).
5. Fix the README and vignette (gaps 6, 14, 15).
6. Get a green `R CMD check --as-cran` on R-devel through win-builder and CI (gap 11).
7. Add `NEWS.md` and `cran-comments.md` (gap 12), then submit.
