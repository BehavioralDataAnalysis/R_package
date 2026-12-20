# Testing an R package with testthat: practices for this package

This is a condensed version of the testing chapters of *R Packages (2e)*, the testthat 3rd-edition articles, CRAN policy and the rOpenSci guide (sources at the end). Each practice is applied to this package, which uses testthat 3e (`Config/testthat/edition: 3`) and parallel tests (`Config/testthat/parallel: true`) and is heading for its first CRAN submission.

## Contents
- Where tests go
- Writing one test
- Choosing the expectation
- Errors and warnings
- Random output
- Leaving the session as you found it
- Speed and CRAN
- Documentation and package code
- Sources

## Where tests go

- `R/foo.R` is tested in `tests/testthat/test-foo.R`. This package has `test-boot_CI.R` for `R/boot_ci.R`: add to existing files and don't rename them as a side effect.
- Don't edit `tests/testthat.R`. Don't call `library()` or `source()` in test files: the package is loaded for you, and other packages are called with `pkg::fun()`. Any package a test uses must be in `Imports` or `Suggests` in DESCRIPTION. Otherwise R CMD check reports an undeclared dependency in tests. (withr comes with testthat, but it isn't declared here.)
- Use `helper-*.R` for code shared across test files (constructor functions, custom `skip_if_*()` helpers). `load_all()` runs helpers, so they work interactively too.
- `setup-*.R` runs before automated test runs, not under `load_all()`. This package's `tests/testthat/setup.R` builds `df_large_num` and `starwars_df`. Reuse them rather than building copies. Add to setup only for data that is genuinely shared and expensive.
- Static test data goes in `tests/testthat/fixtures/`, read with `test_path("fixtures", "name.rds")`, with the script that made it saved beside it. `df_num`, `df_na` and `df_char` in `data/` are fixtures shipped as package data. Whether they stay is still undecided (map fog), so don't add more data to `data/` for tests.

## Writing one test

- **One behaviour per `test_that()`.** The description is a statement of that behaviour, and it is what a failure prints: `"paired_assign() keeps leftover subjects in an incomplete matched set"`, not `"test 3"`. Use the glossary's terms.
- **Self-contained.** Everything the test needs is created inside the block or comes from a helper or setup file. No code at the top level of a test file: it runs in an order you don't control, and under parallel tests it can run in a different process.
- **Test the interface, not the internals.** Call the exported function and check what a user would see: the returned data frame, its columns, the interval, the error. A test that breaks when you restructure the code without changing behaviour is a cost, not a safeguard.
- **Regression tests for bugs.** Turn the issue's reproduction into the test, assert the expected behaviour, and see it fail before you fix the code.
- **Independent expected values.** Use literals you worked out, or a reference computation that doesn't share code with the function: `stats::quantile()` for a percentile interval, `stats::glm()` coefficients, `boot::boot()` if it is declared, or a balance count. Never assert `f(x) == <the same algorithm re-typed>`.
- **Don't test trivial code** for its own sake, but remember that bugs hide in "obvious" input handling. The correctness audit (#3) found most of this package's bugs there: integer columns, factors, leftover subjects, formula parsing.

## Choosing the expectation

| You want to check | Use |
|---|---|
| Numbers, allowing floating-point noise | `expect_equal(x, y)`, with `tolerance =` for statistical comparisons |
| Exact integers, characters, ids, row order | `expect_identical(x, y)`. Note that `2` and `2L` differ |
| Class or type | `expect_s3_class(x, "data.frame")`, `expect_type(x, "integer")` |
| Set equality, ignoring order | `expect_setequal(x, y)` |
| Length, names | `expect_length()`, `expect_named()` |
| Condition with no better expectation | `expect_true()`, `expect_false()` |
| "Runs without error" (rarely the whole point) | `expect_no_error()` |

`expect_equal()` uses waldo in the 3rd edition, so its failure output shows the difference: read it. Prefer `expect_equal()` for any computed double, because CRAN's platforms differ in the last digits.

Deprecated in 3e, so don't use: `context()`, `expect_is()`, `expect_equivalent()` (use `expect_equal(ignore_attr = TRUE)`), `expect_known_*()`, `with_mock()`. Use `local_mocked_bindings()` only if mocking is truly unavoidable, which is rare in a package with no I/O.

## Errors and warnings

- The package raises errors with `stop("lowercase message")`, and its tests match the message with a regexp: `expect_error(f(x), "the data provided is empty")`. Follow that style in files that use it. A regexp can pass for the wrong reason, so match a distinctive part of the message, not one word.
- **A new message copies its neighbours' wording first.** In `boot_ci()` the checks read `"the value provided for the number of Bootstrap simulations is negative"`, so an NA check reads `"the value provided for the number of Bootstrap simulations is NA"`. It doesn't read ``"`B`, the number of Bootstrap simulations, is NA: please provide …"``. One function speaking in two voices reads worse than a plain message in the house voice. The tidyverse advice below applies only where a function has no messages yet, or when the user asks for messages to be reworded.
- Don't add cli or rlang to write fancier errors: the dependency set was decided in #5. Where there is no house wording to copy, a good message says what is wrong and, if it can, what to do, and names the argument: ``"`id` must name a column of `df`"``.
- `expect_warning()` in 3e catches only one warning, and the others surface. If code warns twice, expect both, or ask whether it should warn twice.
- 3e no longer swallows messages. A function that prints a message inside a test produces noise: expect it with `expect_message()` or remove it.
- `expect_snapshot()` (stored in `tests/testthat/_snaps/`) suits long user-facing output, such as a printed object or a multi-line error. This package has none yet, so prefer plain expectations. If you add a snapshot, commit the `_snaps/` file and make sure no `.new` file is left behind. Snapshots don't run on CRAN.

## Random output

The package's functions use the RNG (Bootstrap resampling, random group assignment). How random output should be tested is an open grilling ticket, "How do we test functions whose output is random?" (#8). Check whether it has closed, and follow its decision if so. Until then:

- Seed inside the `test_that()` block that needs it, as the existing tests do (`set.seed(1)`). Never rely on a seed set at the top of a file or in another test. Under parallel tests, the order and process of files isn't fixed. (`withr::local_seed()` also restores the RNG afterwards, but withr would first have to be added to `Suggests`.)
- Prefer assertions that hold for any seed: group sizes differ by at most one, every subject gets a group, the interval contains the point estimate, the lower bound is at most the upper. A fixed-seed literal is fine for "the output didn't change", but it can't tell you the output is right.
- When comparing a Bootstrap result with a reference, use the same seed and B on both sides, or a tolerance that reflects Monte Carlo error.

## Leaving the session as you found it

Tests in one file share a process with other files. Anything a test changes leaks into later tests: options, environment variables, the working directory, loaded packages, files on disk.
- Restore what you change, with `on.exit()` inside a helper, or with `withr::local_options()` / `local_envvar()` / `local_tempfile()` once withr is declared.
- Never `setwd()`. Use `test_path()` for files under `tests/testthat/`.
- Write files only under `tempdir()`. CRAN forbids writing anywhere else, including the user's home folder and the package source.

## Speed and CRAN

- Keep the whole suite well under a minute; it takes about 6 s here today. CRAN allows at most 2 cores. `R CMD check --as-cran` enforces this with `_R_CHECK_LIMIT_CORES_`, and the parallel testthat runner uses `getOption("Ncpus", 2)`.
- A test that needs big data or many Bootstrap draws gets `skip_on_cran()` as the first line inside its `test_that()` block, not at the top of the file. It still runs locally and on CI, where devtools/rcmdcheck set `NOT_CRAN=true`. Use the smallest B and N that still exercise the behaviour.
- Code paths that only switch on above a size threshold (the `>5e5` parallel branches) are expensive to reach. Don't add another 1-million-row fixture: #8 decides what replaces the current one.
- Use `skip_if_not_installed("pkg")` for tests that need a package from `Suggests`.
- Watch the "SKIP" count in the summary: skipped tests are silent gaps.

## Documentation and package code

- Roxygen comments in `R/` are the source of `man/` and `NAMESPACE`. Edit the comments, then run `document`. An exported function needs `@export`, `@param` for every argument, `@returns`, and a runnable `@examples` that is fast (a few seconds at most; CRAN times examples).
- Style: tidyverse style is the target. That means `<-` for assignment, double quotes, `TRUE`/`FALSE` (never `T`/`F`), lines of about 80 characters, `&&`/`||` in `if()` conditions, and a space after `if`. Match the surrounding file where it differs. Existing argument names with dots (`n.groups`, `conf.level`, `matching.vars`) are public API: keep them, and give new arguments names in the same style as their neighbours.
- Call functions from imported packages with `pkg::fun()`, or declare them in `NAMESPACE` through roxygen `@importFrom`. A new dependency needs a reason: the dependency set was reviewed in #5, so ask before adding one.

## Sources

- Wickham & Bryan, *R Packages (2e)*: [Testing basics](https://r-pkgs.org/testing-basics.html), [Designing your test suite](https://r-pkgs.org/testing-design.html), [Advanced testing techniques](https://r-pkgs.org/testing-advanced.html), [Fundamental development workflows](https://r-pkgs.org/workflow101.html)
- testthat articles: [Third edition](https://testthat.r-lib.org/articles/third-edition.html), [Special files](https://testthat.r-lib.org/articles/special-files.html), [Skipping tests](https://testthat.r-lib.org/articles/skipping.html), [Running tests in parallel](https://testthat.r-lib.org/articles/parallel.html), [Snapshot tests](https://testthat.r-lib.org/articles/snapshotting.html)
- [CRAN Repository Policy](https://cran.r-project.org/web/packages/policies.html): cores, file writing, run time
- [rOpenSci Packages: Development, Maintenance, and Peer Review](https://devguide.ropensci.org/pkg_building.html), testing section
- [The tidyverse style guide](https://style.tidyverse.org/): syntax and error messages
