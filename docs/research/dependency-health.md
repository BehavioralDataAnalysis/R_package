# Are the package's dependencies healthy on CRAN?

Research for issue #5 (map: #1). Snapshot taken 2026-12-18.

## Answer

All 12 declared dependencies are on CRAN, none are archived, and none has a CRAN removal deadline. Nothing blocks a first release. The cleanup is about weight and dead code:

| Dependency | Field | Verdict | Why |
|---|---|---|---|
| fastLogisticRegressionWrap | Imports | **Keep** | It is on CRAN with no deadline. It carries a cosmetic Rd NOTE on all CRAN flavors and has had no release since 2023-08, but the maintainer's repo is active. It gives the same coefficients as `stats::glm.fit` about 2.7x faster. `glm.fit` is a drop-in fallback if it is ever archived. |
| dplyr | Imports | **Keep** | Healthy and actively released. It is the heaviest dependency (14 recursive deps), but the book's audience is on the tidyverse. Swap the superseded `select_if()` for `select(where())`. |
| methods, stats | Imports | **Keep** | Base R. |
| Rcpp | Imports + LinkingTo | **Drop** | Neither compiled function is called from R. `src/` forces a C++ toolchain for source installs. A copy of the package with Rcpp and `src/` removed passes `R CMD check` with Status OK. |
| stringr | Imports | **Replace (base R)** | Used only to parse the formula string in `boot_ci_regression()`. It pulls in `stringi`, which is compiled and links ICU. `all.vars(stats::as.formula(...))` does the job and is more robust. |
| scales | Imports | **Replace (base R)** | Used only for `scales::rescale()` in `pair.R`. An unused `min_max_norm()` helper is already there. Guard against constant columns. |
| foreach, doParallel | Imports | **Replace (`parallel`)** | Used only on the `nrow > 5e5` path. They are on CRAN but no release since 2022-02, and the upstream repos are dormant. The `parallel` package ships with R and the code already calls it. |
| magrittr | Imports | **Drop (maintainer's call)** | Used only to re-export `%>%` and for a few internal pipes. The code already uses `\|>`, which `R (>= 4.3.0)` guarantees. It costs nothing while dplyr stays, but dropping it removes a user-facing re-export. |
| parallel | *(undeclared)* | **Declare in Imports** | `NAMESPACE` has `import(parallel)` and the code calls `parallel::detectCores()`, but DESCRIPTION doesn't list it. `R CMD check` does not flag this, presumably because it is a base package. Declare it anyway, especially once it replaces foreach/doParallel. |
| knitr, rmarkdown | Suggests | **Keep** | Vignette builder. Healthy. |
| testthat | Suggests | **Keep** | Healthy. |
| MASS | Suggests | **Keep** | Used by the vignette for the `Boston` and `biopsy` datasets. It is a recommended package that ships with R. |

**Effect:** non-base recursive hard dependencies drop from **33 to 22**, and the package no longer needs compilation. The 22 are dplyr's 15 and fastLogisticRegressionWrap's 7, counting each package itself.

## Method

- **CRAN metadata:** read from CRAN's own package database with `tools::CRAN_package_db()`: version, publication date, maintainer, Imports/Depends/LinkingTo, and the removal `Deadline` column.
- **Archive history:** from `tools:::CRAN_archive_db()`.
- **Check results:** from `tools::CRAN_check_results()` and `tools::CRAN_check_details()`. These are the data behind `https://cran.r-project.org/web/checks/check_results_<pkg>.html`.
- **Recursive footprint:** from `tools::package_dependencies(recursive = TRUE)` against `available.packages()` from cloud.r-project.org, counting Depends/Imports/LinkingTo minus base-priority packages.
- **Upstream activity:** from the GitHub API for the URL/BugReports repos listed in each DESCRIPTION.
- **CRAN Repository Policy:** https://cran.r-project.org/web/packages/policies.html.
- **Local checks:** R 4.6.1 on Windows. Packages were installed only into a throwaway library in the session scratch directory, not the user library.

## Per-dependency detail

| Package | CRAN version | Published | Maintainer | Recursive non-base deps | CRAN checks (13 flavors) |
|---|---|---|---|---|---|
| fastLogisticRegressionWrap | 1.2.0 | 2023-08-08 | Adam Kapelner | 6: Rcpp, RcppEigen, RcppNumerical, checkmate, backports, MASS | 13 NOTE (Rd "Lost braces") |
| dplyr | 1.2.1 | 2026-04-03 | Hadley Wickham | 14: cli, generics, glue, lifecycle, magrittr, pillar, pkgconfig, R6, rlang, tibble, tidyselect, utf8, vctrs, withr | 6 OK, 4 NOTE, 3 ERROR (see below) |
| doParallel | 1.0.17 | 2022-02-07 | Folashade Daniel | 3: foreach, iterators, codetools | 9 OK, 4 NOTE (`attach()` call) |
| foreach | 1.5.2 | 2022-02-02 | Folashade Daniel | 2: iterators, codetools | 12 OK, 1 ERROR (vignette: missing `htmltools` on check machine) |
| magrittr | 2.0.5 | 2026-04-04 | Lionel Henry | 0 | 10 OK, 3 NOTE (non-API calls, oldrel only) |
| Rcpp | 1.1.2 | 2026-07-05 | Dirk Eddelbuettel | 0 | 9 OK, 4 NOTE |
| scales | 1.4.0 | 2025-04-24 | Thomas Lin Pedersen | 9: cli, farver, glue, labeling, lifecycle, R6, RColorBrewer, rlang, viridisLite | 11 OK, 2 NOTE |
| stringr | 1.6.0 | 2025-11-04 | Hadley Wickham | 7: cli, glue, lifecycle, magrittr, rlang, **stringi** (compiled, ICU), vctrs | 12 OK, 1 ERROR (vignette: missing `sass` on check machine) |
| knitr | 1.52 | 2026-09-06 | Yihui Xie | n/a (Suggests) | 13 OK |
| rmarkdown | 2.32 | 2026-09-01 | Yihui Xie | n/a (Suggests) | 13 OK |
| testthat | 3.3.2 | 2026-01-11 | Hadley Wickham | n/a (Suggests) | 13 OK |
| MASS | 7.3-66 | 2026-07-15 | Brian Ripley (Priority: recommended) | n/a (Suggests) | 13 OK |

None has a value in the `Deadline` column of `CRAN_package_db()`, so none is scheduled for archival.

### Non-OK check results that aren't the dependency's fault

- **dplyr ERROR on all three Windows flavors:** the install log for r-release-windows shows "cannot remove earlier installation, is it in use?" followed by a Permission denied on `dplyr.dll`. This is a locked file on CRAN's Windows build machine, not a compile error in dplyr. Source: https://www.r-project.org/nosvn/R.check/r-release-windows-x86_64/dplyr-00install.html (log timestamp 2026-12-17).
- **foreach and stringr ERRORs:** both are vignette rebuilds failing because a Suggests package (`htmltools`, `sass`) was missing on that one macOS check machine.

### fastLogisticRegressionWrap in depth

- **Status:** on CRAN, version 1.2.0 published 2023-08-08. Versions 1.0.0, 1.0.1 and 1.1 (all July 2023) are in the archive, which is the normal record of superseded releases. The current version is not archived and has no deadline.
- **Check NOTE:** every flavor reports the same Rd NOTE, "Lost braces" in `eigen_compute_single_entry_of_diagonal_matrix.Rd` line 17 (`m^{-1}_{j,j}`). It is cosmetic, but it has gone unfixed since R started flagging it. CRAN could eventually ask the maintainer to fix it, and an unanswered request is the usual route to archival.
- **Maintenance:** the GitHub repo (kapelner/fastLogisticRegressionWrap) is not archived, and the last push was 2026-09-03 (logo and metadata commits). There has been no CRAN release in over 3 years. Its one open issue (#1, 2023) is an install failure caused by the reporter's own malformed `~/.R/Makevars`, not by the package. Two other CRAN packages import it: bayespmtools and bclogit.
- **Footprint:** 6 extra packages (Rcpp, RcppEigen, RcppNumerical, checkmate, backports, MASS). Three of them are compiled, but CRAN ships binaries for Windows and macOS. The Windows binary installed cleanly here.
- **Value:** a bootstrap of 50 logistic fits with 10 predictors plus intercept:

  | n | fast_logistic_regression | stats::glm.fit | Speedup | Max abs coefficient diff |
  |---|---|---|---|---|
  | 1e3 | 0.17 s | 0.46 s | 2.7x | 7.6e-06 |
  | 1e4 | 1.45 s | 4.09 s | 2.8x | 3.8e-06 |
  | 1e5 | 15.9 s | 41.9 s | 2.6x | 1.7e-06 |

- **Risk assessment:** moderate. It has a single maintainer, an old release and a standing NOTE. The exposure is small, though: one call, `fastLogisticRegressionWrap::fast_logistic_regression(X, y)` in `R/boot_ci_regression.R`. `stats::glm.fit(X, y, family = binomial())$coefficients` gives the same numbers. If it is ever archived, the fix is a one-line swap, or a move to Suggests with `requireNamespace()` and a `glm.fit` fallback. The CRAN policy requires strong dependencies to be "available from CRAN", so an archival would force that change.

## How each dependency is actually used (R/ and src/)

- **Rcpp:** `src/cpp_argpartsort.cpp` and `src/n_smallest_indices.cpp` export `cpp_argpartsort()` and `n_smallest_indices()` through `R/RcppExports.R`.
  - Neither is called anywhere in R/, tests/ or vignettes/, and neither is exported. The exported `argpartsort()` in `R/pair.R` is pure R (`order(dat)[1:n]`).
  - `n_smallest_indices.cpp` uses `std::iota` without `#include <numeric>`, which is a portability risk on strict compilers.
  - `R CMD check` of the current tree fails on this machine at install ("'make' not found"). That is because Rtools isn't installed, which is exactly the burden `src/` imposes on anyone building from source.
  - A scratch copy with `src/`, `R/RcppExports.R`, `LinkingTo`, `import(Rcpp)`/`useDynLib` and Rcpp in Imports removed ran `R CMD check --no-manual --ignore-vignettes`, with examples and the testthat suite, and returned **Status: OK**.
- **stringr:** only in `boot_ci_regression()`, using `str_extract`, `str_trim`, `str_ends` and `str_extract_all` to parse the formula string.
  - Base R can do this with `all.vars(stats::as.formula(formula))`, special-casing `"."`. That is also more robust than the current regex.
  - `import(stringr)` appears in roxygen tags of `boot_ci.R`, which doesn't use it.
- **scales:** only `scales::rescale` inside `checks_and_preps_dmat()` in `R/pair.R`. The same file already defines an unused `min_max_norm()`.
  - Behavior differs on a constant column: `scales::rescale(c(3, 3, 3))` returns `0.5 0.5 0.5`, while `min_max_norm` would return `NaN`. The replacement needs a zero-range guard.
- **foreach, doParallel:** only in the `nrow(df) > 5e5` branches of `boot_ci()` and `boot_ci_regression()`, through `registerDoParallel(cores =)`, `foreach(...) %dopar%` and `stopImplicitCluster()`.
  - Replace with `parallel::makeCluster()`/`parLapply()` and `stopCluster()` (PSOCK, so it works on Windows), or `parallel::mclapply()` with a Windows fallback.
  - The `requireNamespace("doParallel")` guard inside the functions is redundant while doParallel is in Imports.
  - CRAN policy says a package "must never use more than two [cores] simultaneously" during checks. The tests pass `cores = 2` explicitly. The `detectCores() - 1` default applies only when `cores` is missing, and it can be `NA` or `0` on some systems.
- **dplyr:** `slice_sample`, `select(all_of())`, `n_distinct`, `mutate(across())`, `case_when` and `select_if`. The last is superseded; use `select(where(...))`.
  - Everything could be done in base R, but that is a larger refactor that isn't needed for CRAN.
  - The tests also rely on dplyr (`dplyr::starwars`, `mutate`, `%>%` in `tests/testthat/setup.R`). If dplyr ever leaves Imports, it must move to Suggests.
- **magrittr:** `R/utils-pipe.R` re-exports `%>%`, and `R/pair.R` uses `%>%` internally. Other files already use `|>`.
- **methods:** `is()` in `argpartsort()`. Keep it, or swap to `is.vector()`/`is.matrix()` and drop the import. Either is fine.
- **stats:** `model.matrix`, `na.omit`, `dist`, `runif`, `rnorm`. Keep.
- **parallel:** used (`parallel::detectCores()`, `import(parallel)` in NAMESPACE) but not declared in DESCRIPTION.
- **MASS:** used only in the vignette (`MASS::Boston`, `MASS::biopsy`, plus `library(MASS)`). Correctly in Suggests.

## Related observations (outside this question)

- `NAMESPACE` uses whole-package `import(dplyr)`, `import(stringr)`, `import(foreach)` and similar. r-pkgs.org recommends `importFrom()` or `pkg::fun`, which the code mostly already uses.
- `boot_ci()` passes `cores = cores` down to `boot_ci_regression()`, so `missing(cores)` there is always FALSE when called through `boot_ci()`. The two functions default differently.
