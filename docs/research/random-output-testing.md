# How do established R packages test functions whose output is random?

Research for the Wayfinder map (#1), ahead of the first CRAN release. Snapshot taken 2026-12-19.

Conventions: every factual claim links to a primary source (package source at a pinned commit, R manuals, CRAN policy). Statements marked **[inference]** are my reasoning, not a sourced fact. Statements marked **[own observation]** come from running code locally (R 4.6.1, Windows) or from this repository.

## Answer

| Question | What the surveyed packages do |
|---|---|
| 1. Exact values vs. tolerances vs. properties | All three are used, each for a different job. **Property checks** (sizes, counts, structure, monotonicity) are the default everywhere. **Seeded tolerance checks against an independent answer** (a t-test, a theoretical distribution) are common. **Exact values of random output** are used deliberately in two places only: randomizr pins assignment strings to guarantee seed reproducibility for users, and boot/simpleboot keep `.Rout.save` reference output, where a diff is reported but does not fail the check. testthat snapshots are **not run on CRAN by default**. Only rsample guards against the R 3.6.0 `sample()` change explicitly. |
| 2. Pure computation tested exactly, boot as reference | Yes. infer tests its percentile interval on a hand-written vector against `stats::quantile()` with no randomness at all. confintr tests its interval function on a fixed `boot` object, and compares to `boot::boot.ci()` with **exact equality** on the same seed. Note: `boot.ci(type = "perc")` interpolates order statistics on the normal scale, so it matches a plain order statistic only for some `B`. |
| 3. Coverage simulations | **None of the surveyed packages runs a coverage simulation in its test suite.** The closest are randomizr (4000 seeded draws, \|z\| < 4.5, runs on CRAN), rsample (bootstrap CI vs. `t.test()` at tolerance 1e-3, behind `skip_on_cran()`), and infer (simulation vs. theory at tolerances 0.05 to 0.2, runs on CRAN). |
| 4. Parallel paths and RNG | Nobody uses big data to reach a parallel path. They pick the backend through an argument or option (`boot.parallel`/`boot.ncpus`, `future::plan()`), run it on 5 or 6 tiny tasks with at most 2 workers, or mock the parallel call. For reproducibility: boot draws all indices in the main process; future.apply pre-generates one L'Ecuyer stream per element, so results do not depend on the number of workers or the backend; doRNG does the same for foreach. `clusterSetRNGStream()` alone gives one stream per *worker*, so results change when the worker count changes. |
| 5. CRAN constraints | Policy: never use more than **two cores at once**, and use "as little CPU time as possible". `--as-cran` sets `_R_CHECK_LIMIT_CORES_`, and `parallel` then **errors** when more than 2 processes are spawned. The policy gives no time limit for tests. CRAN logs elapsed times over 10 s, and the CRAN cookbook says examples over 5 s belong in `\donttest{}`. Long tests may be skipped, provided the remaining ones still exercise all features. |
| 6. Coverage targets | None of these packages states a numeric target. The tidyverse/r-lib template `codecov.yml` uses `target: auto` with `informational: true`. Codecov totals: infer 97.2%, confintr 99.3%, future.apply 92.7%, randomizr 88.9%, rsample 88.7%, testthat 86.1%, withr 86.0%, future 82.9%. This repo's last Codecov upload (2024-02) shows 76.1%. |

## 1. Exact values, seeded tolerances or properties?

**Property checks are the backbone.**
- rsample's bootstrap tests check that every resample has `nrow(data)` rows and that analysis and assessment indices do not overlap. They make no value assertions about which rows were drawn ([test-boot.R L1-34](https://github.com/tidymodels/rsample/blob/3f431877faf9e205f041aa45b7ce7a9e54578626/tests/testthat/test-boot.R#L1-L34)).
- confintr checks properties of an interval function: it is deterministic given the bootstrap object, monotone in `probs`, and consistent when one tail is changed ([test-utils_boot.R L25-78](https://github.com/mayer79/confintr/blob/c40611f66e75d2b35a5be5eb821af83b8d509a78/tests/testthat/test-utils_boot.R#L25-L78)).
- randomizr, alongside its stream test, asserts that `block_ra()` treats exactly 10 units in each block of 20 ([test_stream_compat.R L39-45](https://github.com/DeclareDesign/randomizr/blob/11567465a1e4304fb1af78266ca6a1ceeca80867/tests/testthat/test_stream_compat.R#L39-L45)). Most of randomizr's `block_ra` tests are pure smoke tests plus `expect_error()` on bad input ([test-block_ra.R L3-80](https://github.com/DeclareDesign/randomizr/blob/11567465a1e4304fb1af78266ca6a1ceeca80867/tests/testthat/test-block_ra.R#L3-L80)).
- blockTools uses a fixed seed and then asserts only a structural property: the lonely unit is assigned somewhere ([test-block.R L39-61](https://github.com/cran/blockTools/blob/3e6228e19dc4620f3886c092d9cd9a2073ef2bc4/tests/testthat/test-block.R#L39-L61)).

**Seeded tolerance checks against an independent answer.**
- rsample compares `int_pctl()`, `int_t()` and `int_bca()` on 1000 bootstrap resamples with the `t.test()` interval, at `tolerance = 0.001`, with two `set.seed()` calls, behind `skip_on_cran()` ([test-bootci.R L1-69](https://github.com/tidymodels/rsample/blob/3f431877faf9e205f041aa45b7ce7a9e54578626/tests/testthat/test-bootci.R#L1-L69)). The same comparison against `lm()` intervals uses `tolerance = .01` and is **not** skipped ([L73-108](https://github.com/tidymodels/rsample/blob/3f431877faf9e205f041aa45b7ce7a9e54578626/tests/testthat/test-bootci.R#L73-L108)).
- infer compares a simulation-based SE interval with the theoretical one at tolerances 0.2, 0.05, 0.15 and 0.001, each after `set.seed(1)` ([test-get_confidence_interval.R L277-412](https://github.com/tidymodels/infer/blob/0b9c910e658a5d4ed9f6b13e4978b9c23a225cad/tests/testthat/test-get_confidence_interval.R#L277-L412)).
- testthat's own guidance: use `withr::local_seed()` "when you want to test the actual random behavior", and use mocking when you want to test the logic that consumes the random results ([vignette "challenging-tests" L40-76](https://github.com/r-lib/testthat/blob/8c88dba2a89883c29509278c277057cdad2a50c8/vignettes/challenging-tests.Rmd#L40-L76)). Its example hard-codes the die rolls produced under a seed.

**Exact values of random output.**
- **randomizr** pins the exact assignment strings produced by version 1.0.1 under `set.seed(1)`. The file header says the strings guard pre-registration and replication scripts, and must be regenerated only from a real 1.0.1 install ([test_stream_compat.R L1-37](https://github.com/DeclareDesign/randomizr/blob/11567465a1e4304fb1af78266ca6a1ceeca80867/tests/testthat/test_stream_compat.R#L1-L37)). It also explains that one of these cases caught a floating-point FMA difference that changed assignments ([L47-60](https://github.com/DeclareDesign/randomizr/blob/11567465a1e4304fb1af78266ca6a1ceeca80867/tests/testthat/test_stream_compat.R#L47-L60)). This is the only surveyed package that treats seed-reproducibility as a user-facing contract. It is in the development version (2.0.1.9000).
- **boot** ships `tests/Examples/boot-Ex.Rout.save` ([file](https://github.com/cran/boot/blob/c93d4f5e3210d5ad8400cdab73b9468a2ea5ae23/tests/Examples/boot-Ex.Rout.save)), the full output of its seeded examples, including bootstrap bias and SE values. R CMD check resets the RNG kind and calls `set.seed(1)` before each example ([examples-header.R](https://github.com/wch/r-source/blob/780021752eb83a71e2198019acf069ba8741103b/share/R/examples-header.R)). Differences from `.Rout.save` files "are reported but not causing an error" ([R-exts, Package subdirectories](https://cran.r-project.org/doc/manuals/r-release/R-exts.html#Package-subdirectories)). simpleboot does the same for a smoke test whose saved output holds no numbers ([reg-tests.R](https://github.com/cran/simpleboot/blob/master/tests/reg-tests.R)). bootstrap's only test prints `bcanon()` results with no seed and no saved output, so it is a smoke test ([regressionTests.R](https://github.com/cran/bootstrap/blob/master/tests/regressionTests.R)).
- **Snapshots.** rsample snapshots printed interval tibbles ([_snaps/bootci.md](https://github.com/tidymodels/rsample/blob/3f431877faf9e205f041aa45b7ce7a9e54578626/tests/testthat/_snaps/bootci.md)). Most of its snapshots record error and warning text, not numbers ([test-bootci.R L112-292](https://github.com/tidymodels/rsample/blob/3f431877faf9e205f041aa45b7ce7a9e54578626/tests/testthat/test-bootci.R#L112-L292)). gratia snapshots a simulation-based interval under `withr::with_seed(24, ...)`, then adds `skip_on_ci()`, `skip_on_covr()` and `skip_on_os(c("linux", "windows"))` before the snapshot, so in practice it runs only on the maintainer's macOS ([test-confint-methods.R L224-235](https://github.com/gavinsimpson/gratia/blob/7b302cba993f941bc2a295688fe2296267be069c/tests/testthat/test-confint-methods.R#L224-L235)).
- testthat: `expect_snapshot(cran = FALSE)` is the default, "because snapshot tests tend to be fragile" ([snapshot.R L39-41](https://github.com/r-lib/testthat/blob/8c88dba2a89883c29509278c277057cdad2a50c8/R/snapshot.R#L39-L41)). Snapshots therefore protect nothing on CRAN.

**Guarding against RNG changes.**
- R 3.6.0 changed the default discrete-uniform method used by `sample()`. The old one can be requested with `RNGkind()` or `RNGversion()` ([R NEWS, 3.6.0](https://cran.r-project.org/doc/manuals/r-release/NEWS.3.html)).
- rsample defines `new_rng_snapshots` as "R older than 3.6.0" and calls `skip_if(new_rng_snapshots)` inside its seeded snapshot ([helpers-rsample.R L4-8](https://github.com/tidymodels/rsample/blob/3f431877faf9e205f041aa45b7ce7a9e54578626/tests/testthat/helpers-rsample.R#L4-L8), [test-reg_intervals.R L15-26](https://github.com/tidymodels/rsample/blob/3f431877faf9e205f041aa45b7ce7a9e54578626/tests/testthat/test-reg_intervals.R#L15-L26)).
- `withr::local_seed()` and `with_seed()` accept `.rng_kind`, `.rng_normal_kind` and `.rng_sample_kind`. These let a test pin the RNG kinds rather than rely on the defaults ([seed.R L1-60](https://github.com/r-lib/withr/blob/f8132fab003ead12c05a35ed2aca5fc204ad25b7/R/seed.R#L1-L60)).
- randomizr's exact-value tests do not pin the RNG kind and have no skip ([test_stream_compat.R L22-25](https://github.com/DeclareDesign/randomizr/blob/11567465a1e4304fb1af78266ca6a1ceeca80867/tests/testthat/test_stream_compat.R#L22-L25)). A future change to R's default RNG would fail them on CRAN, which is what the package wants: the test exists to make that visible.
- R-exts: tests run "without setting the random-number seed", so tests that use random numbers should set one ([R-exts, Package subdirectories](https://cran.r-project.org/doc/manuals/r-release/R-exts.html#Package-subdirectories)).

## 2. Testing the deterministic part exactly, and boot as a reference

- **infer** builds a 20-element vector by hand and asserts that `get_confidence_interval(type = "percentile")` equals `quantile(x, 0.025)` and `quantile(x, 0.975)`, exactly and with no RNG ([test-get_confidence_interval.R L1-44](https://github.com/tidymodels/infer/blob/0b9c910e658a5d4ed9f6b13e4978b9c23a225cad/tests/testthat/test-get_confidence_interval.R#L1-L44)). The bias-corrected and SE variants are checked against hand-computed numbers at `tolerance = 1e-3` ([L46-86](https://github.com/tidymodels/infer/blob/0b9c910e658a5d4ed9f6b13e4978b9c23a225cad/tests/testthat/test-get_confidence_interval.R#L46-L86)).
- **confintr** separates resampling (`boot::boot()`) from interval computation (`ci_boot()`). It tests `ci_boot()` on one `boot` object built once with `set.seed(1L)` at file level ([test-utils_boot.R L1-32](https://github.com/mayer79/confintr/blob/c40611f66e75d2b35a5be5eb821af83b8d509a78/tests/testthat/test-utils_boot.R#L1-L32)). Against boot:
  - It reproduces the `?boot::boot.ci` example and asserts `expect_equal()` with no tolerance argument for all five interval types ([test-ci_measures_of_location.R L53-76](https://github.com/mayer79/confintr/blob/c40611f66e75d2b35a5be5eb821af83b8d509a78/tests/testthat/test-ci_measures_of_location.R#L53-L76)). That works because confintr calls `boot::boot()` internally, so the same seed gives the same resamples.
  - Against DescTools it hard-codes values from a recorded reference run, with the reference version in a comment, at `tolerance = 1e-5` ([L78-93](https://github.com/mayer79/confintr/blob/c40611f66e75d2b35a5be5eb821af83b8d509a78/tests/testthat/test-ci_measures_of_location.R#L78-L93)).
- **rstatix** does not compare numbers with boot. It mocks `boot::boot()` with `local_mocked_bindings()` to check that its own arguments are forwarded ([test-bootstrap_ci.R L3-31](https://github.com/kassambara/rstatix/blob/50881cccbd052b828cdd09a676bc331dc23a744a/tests/testthat/test-bootstrap_ci.R#L3-L31)).
- **How boot computes the percentile interval.** `boot.ci(type = "perc")` calls `perc.ci()`, which calls `norm.inter()`. That function takes order statistic `(R+1)*alpha` and, when this is not an integer, interpolates between neighbours on the normal-quantile scale ([bootfuns.q L1119-1185](https://github.com/cran/boot/blob/c93d4f5e3210d5ad8400cdab73b9468a2ea5ae23/R/bootfuns.q#L1119-L1185)).
  - `boot_ci()` here takes `sort(v)[offset]` and `sort(v)[B+1-offset]`, with `offset = round(B*(1-conf.level)/2)` ([R/boot_ci.R L30, L73-76](../../R/boot_ci.R)).
  - Fed the same vector, the two agree exactly for B = 999 at conf 0.90 and 0.95, and for B = 99 at 0.90. They disagree for B = 1000, B = 100, and B = 99 at 0.95. **[own observation]**, via `boot:::perc.ci()`.
  - So the two match exactly only when `(B+1)*(1-conf)/2` is an integer. **[inference]**

## 3. Coverage simulations

- I found **no coverage-of-a-known-parameter simulation** in the test suites of boot, rsample, infer, simpleboot, bootstrap, randomizr, blockTools, confintr or rstatix. The closest relatives:
  - **randomizr**: 4000 seeded calls to `block_ra()`. It asserts every cell's empirical frequency is within \|z\| < 4.5 of the reported probability ([test-empirical-probabilities.R L11-29](https://github.com/DeclareDesign/randomizr/blob/11567465a1e4304fb1af78266ca6a1ceeca80867/tests/testthat/test-empirical-probabilities.R#L11-L29)). Flakiness is bounded twice: the seed is fixed, and the 4.5-sigma threshold would almost never fail even unseeded. It is **not** skipped on CRAN.
  - **rsample**: bootstrap intervals against `t.test()` at 1e-3, behind `skip_on_cran()` ([test-bootci.R L1-3](https://github.com/tidymodels/rsample/blob/3f431877faf9e205f041aa45b7ce7a9e54578626/tests/testthat/test-bootci.R#L1-L3)). `reg_intervals()` is also behind `skip_on_cran()` ([test-reg_intervals.R L1-3](https://github.com/tidymodels/rsample/blob/3f431877faf9e205f041aa45b7ce7a9e54578626/tests/testthat/test-reg_intervals.R#L1-L3)).
  - **infer**: simulation vs. theory, seeded, not skipped ([test-get_confidence_interval.R L277-412](https://github.com/tidymodels/infer/blob/0b9c910e658a5d4ed9f6b13e4978b9c23a225cad/tests/testthat/test-get_confidence_interval.R#L277-L412)).
- testthat lists `skip_on_cran()` for "slow tests and tests that occasionally fail for reasons outside of your control" ([vignette "skipping" L41-42](https://github.com/r-lib/testthat/blob/8c88dba2a89883c29509278c277057cdad2a50c8/vignettes/skipping.Rmd#L41-L42)). It decides via `NOT_CRAN`: unset and non-interactive counts as CRAN ([skip.R L180-182, L314-321](https://github.com/r-lib/testthat/blob/8c88dba2a89883c29509278c277057cdad2a50c8/R/skip.R#L180-L182)).

## 4. Testing parallel paths, and reproducible parallel RNG

**Reaching the parallel path without large data.**
- **boot** has no size threshold. Parallelism is chosen by argument, with defaults from options: `parallel = getOption("boot.parallel", "no")`, `ncpus = getOption("boot.ncpus", 1L)` ([bootfuns.q L91, L102](https://github.com/cran/boot/blob/c93d4f5e3210d5ad8400cdab73b9468a2ea5ae23/R/bootfuns.q#L91-L102), [boot.Rd L144-152](https://github.com/cran/boot/blob/c93d4f5e3210d5ad8400cdab73b9468a2ea5ae23/man/boot.Rd#L144-L152)). Its parallel regression test runs `censboot()` with `R = 5L` on the 23-row `aml` data, using `parallel = "multicore", ncpus = 2L` ([tests/parallel-censboot.R](https://github.com/cran/boot/blob/c93d4f5e3210d5ad8400cdab73b9468a2ea5ae23/tests/parallel-censboot.R)).
- **future.apply** iterates over `x <- 1:5` with cores 1 to `availCores`, where `availCores <- min(2L, future::availableCores())`. It forces every supported backend via `plan(strategy)` ([test-future_lapply,RNG.R L49-80, L123-147](https://github.com/futureverse/future.apply/blob/9f61661a0c9b967be8d81fd8e5216900a41edd5a/inst/testme/test-future_lapply%2CRNG.R#L49-L147), [_prologue/099.future-setup.R L24](https://github.com/futureverse/future.apply/blob/9f61661a0c9b967be8d81fd8e5216900a41edd5a/inst/testme/_prologue/099.future-setup.R#L24)).
- **doRNG** runs 6-iteration loops on `registerDoParallel(cores = 2)`, which it skips on Windows, and on `makeCluster(2)` (PSOCK, all platforms) ([test-dorng.r L190-208](https://github.com/renozao/doRNG/blob/3b51243a42b5081e7c504ab0b3f0f8701bfd5e26/tests/testthat/test-dorng.r#L190-L208)).
- **rstatix** tests the parallel *dispatch* by mocking `boot::boot()` and checking that `parallel`/`ncpus` and the `boot.parallel`/`boot.ncpus` options are forwarded. No process is spawned ([test-bootstrap_ci.R L20-80](https://github.com/kassambara/rstatix/blob/50881cccbd052b828cdd09a676bc331dc23a744a/tests/testthat/test-bootstrap_ci.R#L20-L80)).
- None of these packages switches on a data-size threshold, so I found no precedent for "make the threshold configurable". The common pattern is an explicit argument or option, plus tiny inputs. **[inference from the above]**

**Making parallel results reproducible under `set.seed()`.**
- **boot**:
  - Draws the resampling indices in the main process for most methods, then evaluates only the statistic in parallel ([bootfuns.q L160-192](https://github.com/cran/boot/blob/c93d4f5e3210d5ad8400cdab73b9468a2ea5ae23/R/bootfuns.q#L160-L192), [boot.Rd L268-276](https://github.com/cran/boot/blob/c93d4f5e3210d5ad8400cdab73b9468a2ea5ae23/man/boot.Rd#L268-L276)). The result then does not depend on the backend or the worker count. **[inference]**
  - Where workers do draw random numbers, it is non-reproducible by default. Under `RNGkind("L'Ecuyer-CMRG")` it is reproducible only "if `ncpus` is unchanged". On PSOCK it calls `clusterSetRNGStream()` only when L'Ecuyer is already selected ([boot.Rd L277-290](https://github.com/cran/boot/blob/c93d4f5e3210d5ad8400cdab73b9468a2ea5ae23/man/boot.Rd#L277-L290), [bootfuns.q L186-189](https://github.com/cran/boot/blob/c93d4f5e3210d5ad8400cdab73b9468a2ea5ae23/R/bootfuns.q#L186-L189)).
- **parallel**:
  - `clusterSetRNGStream(cl, iseed)` switches to L'Ecuyer-CMRG and gives each cluster *member* a stream ([RngStream.Rd L54-58](https://github.com/wch/r-source/blob/780021752eb83a71e2198019acf069ba8741103b/src/library/parallel/man/RngStream.Rd#L54-L58)).
  - The vignette warns that streams are allocated to nodes, so with load balancing the results are likely non-repeatable. It adds that allocating a stream to each task would take only slightly more work ([parallel.Rnw L429-432](https://github.com/wch/r-source/blob/780021752eb83a71e2198019acf069ba8741103b/src/library/parallel/vignettes/parallel.Rnw#L429-L432)).
  - `mclapply` documents the `set.seed(123, "L'Ecuyer")` recipe ([mclapply.Rd L193-199](https://github.com/wch/r-source/blob/780021752eb83a71e2198019acf069ba8741103b/src/library/parallel/man/unix/mclapply.Rd#L193-L199)). It is fork-based and unavailable on Windows unless `mc.cores = 1` ([mclapply.Rd L18-19](https://github.com/wch/r-source/blob/780021752eb83a71e2198019acf069ba8741103b/src/library/parallel/man/unix/mclapply.Rd#L18-L19), [parallel.Rnw L305-311](https://github.com/wch/r-source/blob/780021752eb83a71e2198019acf069ba8741103b/src/library/parallel/vignettes/parallel.Rnw#L305-L311)).
- **future.apply**:
  - With `future.seed` set, it guarantees the same random numbers "regardless of type of futures, scheduling ("chunking") strategy, and number of workers". It achieves this by pre-generating one parallel-RNG seed per element of `X` ([future_lapply.R L83-92](https://github.com/futureverse/future.apply/blob/9f61661a0c9b967be8d81fd8e5216900a41edd5a/R/future_lapply.R#L83-L92)).
  - Its test asserts `identical(y, y0)` across cores and backends ([test-future_lapply,RNG.R L134-147](https://github.com/futureverse/future.apply/blob/9f61661a0c9b967be8d81fd8e5216900a41edd5a/inst/testme/test-future_lapply%2CRNG.R#L134-L147)).
- **doRNG** tests that `set.seed(1234)` followed by `%dorng%` is reproducible, and that the result is identical to the sequential run on the multicore, PSOCK and sequential backends ([test-dorng.r L69-82, L163-170](https://github.com/renozao/doRNG/blob/3b51243a42b5081e7c504ab0b3f0f8701bfd5e26/tests/testthat/test-dorng.r#L69-L170)).
- **Windows.** The portable route is a PSOCK cluster (`makeCluster`/`parLapply`), with per-task L'Ecuyer streams that you allocate yourself, or indices drawn in the main process. Per-worker streams from `clusterSetRNGStream()` tie the result to the worker count. **[inference from the sources above]**

## 5. CRAN constraints

- **Cores**:
  - The CRAN Repository Policy says a package "must never use more than two" threads/cores simultaneously, and that checking "should take as little CPU time as possible" ([CRAN Repository Policy, Source packages](https://cran.r-project.org/web/packages/policies.html)).
  - `_R_CHECK_LIMIT_CORES_` is unset by default but "TRUE" for CRAN submission checks. Any value other than `false`/`warn` gives an error when more than 2 children are spawned ([R Internals, Tools](https://cran.r-project.org/doc/manuals/r-release/R-ints.html#Tools)).
  - The enforcement is `parallel:::.check_ncores()` ([detectCores.R L65-73](https://github.com/wch/r-source/blob/780021752eb83a71e2198019acf069ba8741103b/src/library/parallel/R/detectCores.R#L65-L73)). It is called from `mclapply`, `pvec`, `makeForkCluster` and `makePSOCKcluster` (GitHub code search of `wch/r-source` for `.check_ncores`).
  - `detectCores()` "is not suitable for use directly" for `mc.cores` or `makeCluster` ([detectCores.Rd L54-60](https://github.com/wch/r-source/blob/780021752eb83a71e2198019acf069ba8741103b/src/library/parallel/man/detectCores.Rd#L54-L60)).
  - parallelly's `availableCores()` respects `_R_CHECK_LIMIT_CORES_` and caps at 2 when it is set ([availableCores.R L128-136](https://github.com/futureverse/parallelly/blob/HEAD/R/availableCores.R#L128-L136)).
- **Time**:
  - The policy gives no number for tests. It says only that "Long-running tests and vignette code can be made optional for checking", provided the checks that remain still exercise all the features of the package. Examples should take "no more than a few seconds each" ([policy](https://cran.r-project.org/web/packages/policies.html)).
  - CRAN checks set `_R_CHECK_TIMINGS_=10`, so elapsed times of 10 s or more are reported in the log ([R Internals, Tools](https://cran.r-project.org/doc/manuals/r-release/R-ints.html#Tools)).
  - The CRAN cookbook puts examples longer than 5 seconds in `\donttest{}` ([CRAN cookbook, general issues](https://contributor.r-project.org/cran-cookbook/general_issues.html)).
  - Elapsed-time limits for tests exist (`_R_CHECK_TESTS_ELAPSED_TIMEOUT_`, `_R_CHECK_ONE_TEST_ELAPSED_TIMEOUT_`), but their default is 0, meaning no limit ([R Internals, Tools](https://cran.r-project.org/doc/manuals/r-release/R-ints.html#Tools)).
  - I did not find an official CRAN figure for total test time.

## 6. Coverage targets

- None of the surveyed packages states a numeric target in its README or `codecov.yml`.
- rsample, infer, randomizr, testthat and withr all use the usethis template: `target: auto`, `threshold: 1%`, `informational: true` ([usethis template codecov.yml](https://github.com/r-lib/usethis/blob/772fad9fb399ab887787b07063a5f72e7884436d/inst/templates/codecov.yml)). This flags drops relative to the base commit but never fails a PR.
- Current totals from the public Codecov API (`api.codecov.io/api/v2/github/<owner>/repos/<repo>/`, read 2026-12-19):

| Package | Coverage | Default branch updated |
|---|---|---|
| confintr | 99.3% | 2025-04 |
| infer | 97.2% | 2026-04 |
| future.apply | 92.7% | 2026-10 |
| randomizr | 88.9% | 2024-01 |
| rsample | 88.7% | 2026-09 |
| testthat | 86.1% | 2026-12 |
| withr | 86.0% | 2026-12 |
| future | 82.9% | 2026-12 |
| **BehavioralDataAnalysis** | **76.1%** (137/180 lines) | 2024-02 |

- This repo has a Codecov badge in `README.Rmd` but no `codecov.yml`. **[own observation]**

## Implications for BehavioralDataAnalysis

The seven open proposals, checked against the evidence:

- **Q1: no snapshots of random output. Supported.**
  - testthat does not run snapshots on CRAN, and calls them fragile.
  - The only packages that snapshot random numbers either skip on old R (rsample) or skip almost everywhere (gratia).
  - Caveat: randomizr deliberately pins exact assignment strings, because seed reproducibility is part of its contract. If `paired_assign()` makes the same promise to book readers ("run this with `set.seed(1)` and get the book's table"), a small exact-value test with `withr::local_seed(..., .rng_sample_kind = "Rejection")` is the precedent. That would be a pinned value, not a snapshot.
- **Q2: internal pure percentile function, tested exactly. Strongly supported.** infer and confintr both do this, on a hand-written vector or a fixed bootstrap object, with no RNG.
- **Q3: compare against `boot::boot`/`boot.ci`, with boot in Suggests. Supported, with a caveat.**
  - confintr compares with boot exactly. It can, because it calls boot internally.
  - `boot_ci()` resamples with `slice_sample()`, so the bootstrap draws will not match boot's under the same seed.
  - The workable comparison feeds one shared bootstrap vector to both `perc.ci()`/`boot.ci()` and the internal percentile function. Choose B so that `(B+1)*(1-conf)/2` is an integer (for example B = 999, conf = 0.9 or 0.95), because otherwise boot interpolates and the two legitimately differ. **[own observation]**
  - Alternatively, compare whole intervals at a tolerance, as rsample does against `t.test()`.
- **Q4: seeded coverage simulation behind `skip_on_cran()`. Partly supported.**
  - Nobody surveyed runs a coverage simulation in tests, so this would go beyond common practice.
  - The pattern for statistical checks is a seeded run, plus a generous bound (randomizr's \|z\| < 4.5), plus `skip_on_cran()` when it is slow (rsample). A seeded coverage check behind `skip_on_cran()` fits that pattern.
- **Q5: configurable parallel option instead of the 1e6-row fixture. Supported in spirit.**
  - No surveyed package uses large data to reach a parallel path. boot exposes `boot.parallel`/`boot.ncpus` options. future.apply and doRNG force the backend on 5 or 6 tiny tasks with at most 2 workers. rstatix mocks the dispatch.
  - I found no precedent for a *row threshold* option specifically. An argument or option that forces the branch, used on tiny data, is the established equivalent.
- **Q6: reproducible parallel RNG under `set.seed()`. Supported, and the current code does not achieve it.**
  - `boot_ci()` uses `foreach(..., .inorder = FALSE) %dopar%` with no doRNG, so its results are not reproducible ([R/boot_ci.R L62-70](../../R/boot_ci.R)). **[own observation]**
  - Two established designs make parallel results equal to serial results whatever the worker count, which also covers Windows/PSOCK. One draws all indices or per-replicate seeds in the main process (boot). The other pre-generates one L'Ecuyer stream per replicate (future.apply; per-task streams in the parallel vignette).
  - `clusterSetRNGStream()` alone is weaker: the result is reproducible only for a fixed worker count.
  - Drawing indices for 1e6 rows × B in the main process is memory-heavy. Per-replicate seeds avoid that. **[inference]**
- **Q7: at least 90% coverage, and a CRAN-side suite under ~10 s. Plausible, though neither number comes from a source.**
  - No surveyed package states a coverage target. The r-lib template is informational and relative. Established packages sit between 83% and 99%, so 90% is in the normal range but above several tidyverse/r-lib packages.
  - CRAN gives no test-time number. "As little CPU time as possible" and the 10 s timing report are the closest anchors, so ~10 s is a sensible self-imposed budget.
  - Separately: the default `cores <- parallel::detectCores() - 1` in `boot_ci()` and `boot_ci_regression()` would trip `_R_CHECK_LIMIT_CORES_` on any CRAN machine with more than 3 cores if a test or example reached the parallel branch without `cores`. Today's tests pass `cores = 2`. **[own observation]** The default should be capped at 2, or follow `getOption("mc.cores", 2L)` as `mclapply` does.
