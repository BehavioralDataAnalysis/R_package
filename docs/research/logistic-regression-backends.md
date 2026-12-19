# Logistic regression backends for `boot_ci_regression()`

Research note, December 2026. Question: is `stats::glm` / `fastLogisticRegressionWrap` exact or gradient-based, what language are they written in, and is a Rust gradient-descent logistic regression with a patsy-like formula interface worth building?

**Decision after this note (2026-12-19):** the package will not use C++ for speed-ups. Any native-code speed-up is in Rust, as option (b) in section 5. See [ADR 0002](../adr/0002-native-speed-ups-are-written-in-rust.md).

Conventions: every factual claim links to a primary source. Statements marked **[inference]** are my reasoning, not a sourced fact. Timings marked **[own benchmark]** were run by me on the author's laptop and are noisy (see section 6).

## TL;DR

- **`stats::glm(family = binomial)` is exact, not gradient descent.** It is Newton's method in the form of Fisher scoring / iteratively reweighted least squares (IRLS). Each iteration solves a weighted least-squares problem with a pivoted QR decomposition. The loop is written in R; the QR solve is C (`Cdqrls`) calling the Fortran LINPACK-derived routines `dqrls` / `dqrdc2` / `dqrsl`. It stops when the relative change in deviance is below `epsilon = 1e-8`, with at most `maxit = 25` iterations. ([glm.R](https://github.com/wch/r-source/blob/trunk/src/library/stats/R/glm.R), [lm.c](https://github.com/wch/r-source/blob/trunk/src/library/stats/src/lm.c), [dqrls.f](https://github.com/wch/r-source/blob/trunk/src/appl/dqrls.f), [?glm.control](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/glm.control.html))
- **`fastLogisticRegressionWrap::fast_logistic_regression` is a thin R wrapper around `RcppNumerical::fastLR`, which is L-BFGS (a quasi-Newton method), not plain gradient descent.** The optimizer is the header-only C++ library LBFGS++ on Eigen, called through Rcpp/RcppEigen. Defaults: `eps_f = 1e-8`, `eps_g = 1e-5`, `maxit = 300`. `fastLR` returns no standard errors and no Hessian; the wrapper computes standard errors only if asked (`do_inference_on_var`), from X'WX at the solution. ([fastLR.cpp](https://github.com/yixuan/RcppNumerical/blob/master/src/fastLR.cpp), [?fastLR](https://rdrr.io/cran/RcppNumerical/man/fastLR.html), [wrapper source, v1.2.0](https://github.com/kapelner/fastLogisticRegressionWrap))
- **Both reach the same maximum-likelihood estimate** (to about 1e-7 to 1e-8 on my test data) when it exists. Neither is "approximate" in the way plain gradient descent with a fixed step would be.
- **A Rust gradient-descent version would most likely be slower, not faster, than what the package already uses.** Plain gradient descent converges linearly and needs step-size tuning. With few predictors and many rows, Newton/IRLS or L-BFGS is the right algorithm, and both are already available in compiled code. A Rust version gains speed only from using the right algorithm and a bootstrap-specific design (section 4.5), not from the language itself. **[inference]**
- **The formula interface is the real gap, and in R it is free.** `stats::model.frame` / `model.matrix` already parse R formulas (patsy is itself a Python copy of R's formula language). The package currently parses the formula with a regular expression, then calls `model.matrix(~., df)`. So `y ~ x1*x2` silently drops `x2` and the interaction, and `y ~ log(x2)` fails (section 4.3). Fixing that is about half a day of work in R, with no Rust.
- **Verdict.** (a) A new standalone CRAN package for fast logistic regression would mostly reinvent the wheel: fastglm, speedglm, parglm, RcppNumerical, biglm and glmnet already cover the space, and fastglm was updated in December 2026. (b) **Recommended speed-up:** an internal, unexported Rust helper for the bootstrap loop only: Newton/IRLS (not gradient descent) on bootstrap frequency weights, with a warm start and threads. About 4 to 8 days, and it brings CRAN's Rust rules. (c) A quick interim step: switch to an existing package (about 1 day). **First in every case:** fix the formula handling with `model.matrix(formula, df)`, about half a day of R.

## 1. `stats::glm(family = binomial)`

### Algorithm: exact IRLS (Fisher scoring)

- `?glm` states that the default `method = "glm.fit"` uses iteratively reweighted least squares (IWLS). ([?glm](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/glm.html))
- In `glm.fit`, each iteration builds a working response `z` and working weights `w` from the current linear predictor, then solves the weighted least-squares problem with
  `fit <- .Call(C_Cdqrls, x[good, , drop = FALSE] * w, z * w, tol, FALSE)`
  inside `for (iter in seq_len(control$maxit))`. ([glm.R](https://github.com/wch/r-source/blob/trunk/src/library/stats/R/glm.R))
- For the canonical logit link, IRLS is exactly Newton–Raphson on the log-likelihood (Fisher scoring equals Newton for canonical links). This is textbook GLM theory (McCullagh and Nelder, *Generalized Linear Models*, 2nd ed., 1989, ch. 2), not something R's source states. **[textbook fact, not checked against a primary source in this session]**
- Convergence: `if (abs(dev - devold)/(0.1 + abs(dev)) < control$epsilon)`, that is, relative change in deviance. ([glm.R](https://github.com/wch/r-source/blob/trunk/src/library/stats/R/glm.R), [?glm.control](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/glm.control.html))
- Defaults: `glm.control(epsilon = 1e-8, maxit = 25, trace = FALSE)`. The QR rank tolerance passed to `Cdqrls` is `min(1e-7, epsilon/1000)`. ([glm.R](https://github.com/wch/r-source/blob/trunk/src/library/stats/R/glm.R), [?glm.control](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/glm.control.html))
- Safeguards: step-halving towards the previous coefficients when the deviance is not finite or the fitted values leave the valid range ("step size truncated: out of bounds"). For binomial fits it warns `glm.fit: fitted probabilities numerically 0 or 1 occurred`, the usual sign of (quasi-)separation. ([glm.R](https://github.com/wch/r-source/blob/trunk/src/library/stats/R/glm.R))
- Starting values: `start` (coefficients), `etastart` or `mustart`; the first one supplied wins. This allows warm starts. ([?glm](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/glm.html))

### Languages

| Layer | Language | Source |
|---|---|---|
| `glm()` (formula, `model.frame`, `model.matrix`) and the IRLS loop in `glm.fit()` | R | [glm.R](https://github.com/wch/r-source/blob/trunk/src/library/stats/R/glm.R) |
| `Cdqrls` (least-squares wrapper; replaces an older `.Fortran("dqrls", ...)` call) | C | [lm.c](https://github.com/wch/r-source/blob/trunk/src/library/stats/src/lm.c) |
| `dqrls` → `dqrdc2` (QR with limited column pivoting) + `dqrsl` (solve) | Fortran 77 (LINPACK-derived) | [dqrls.f](https://github.com/wch/r-source/blob/trunk/src/appl/dqrls.f) |

### Why it feels slow on large data **[inference, backed by own benchmark]**

The numerical core is compiled, but each iteration does a full QR decomposition of the n × p weighted matrix in R's reference LINPACK code. It also allocates several n-length vectors in R (working response, weights, residuals, fitted values, deviance residuals). On top of that, `glm()` builds a model frame and returns a large object (`qr`, `residuals`, `fitted.values`, `weights`, `model`, ...). For a bootstrap, that overhead is paid B times. In my benchmark, `glm()` with a formula was 2 to 4 times slower than `fastLR` on the same data (section 6).

## 2. `fastLogisticRegressionWrap::fast_logistic_regression`

### What it is

- CRAN: version 1.2.0, published 2023-08-08, maintainer Adam Kapelner, GPL-3. Imports `RcppNumerical, Rcpp, checkmate, stats, MASS, methods`; LinkingTo `Rcpp, RcppEigen`. ([CRAN page](https://cran.r-project.org/package=fastLogisticRegressionWrap))
- Its DESCRIPTION says: "The coefficient estimation employs the fastLR() method in the 'RcppNumerical' package by Yixuan Qiu et al." ([CRAN page](https://cran.r-project.org/package=fastLogisticRegressionWrap), [GitHub](https://github.com/kapelner/fastLogisticRegressionWrap))
- The R function body (read from the installed v1.2.0) checks inputs with `checkmate`, optionally drops collinear columns by repeated `lm.fit`, and calls `RcppNumerical::fastLR(Xmm, ybin, ...)`. It then adds deviance and AIC, and **only if `do_inference_on_var` is not `"none"`** (the default is `"none"`) computes standard errors as `sqrt(diag((X'WX)^-1))` with `w = p(1-p)` at the estimate, plus Wald z and p-values, using Eigen helpers. The `...` is forwarded to `fastLR`, so `start`, `eps_f`, `eps_g` and `maxit` can be passed through. ([GitHub source](https://github.com/kapelner/fastLogisticRegressionWrap))

### The optimizer: L-BFGS (verified)

- `?fastLR`: it "uses the L-BFGS algorithm to efficiently fit logistic regression". Arguments `start = rep(0, ncol(x))`, `eps_f = 1e-08` (relative change in objective), `eps_g = 1e-05` (gradient norm relative to max(1, ‖β‖)), `maxit = 300`. Returns `coefficients`, `fitted.values`, `linear.predictors`, `loglikelihood`, `converged`. **No standard errors.** ([?fastLR](https://rdrr.io/cran/RcppNumerical/man/fastLR.html))
- `src/fastLR.cpp`: a `LogisticReg` functor computes the negative log-likelihood with `R::log1pexp` (overflow-safe) and the gradient `X'(p − y)`. Loops are serial, there is no Hessian, and **no observation weights** are accepted. It calls `optim_lbfgs(nll, beta, fopt, maxit, eps_f, eps_g)`. ([fastLR.cpp](https://github.com/yixuan/RcppNumerical/blob/master/src/fastLR.cpp))
- `optim_lbfgs` (in RcppNumerical's `inst/include/optimization/wrapper.h`, read from the installed 0.7-0) configures `LBFGSpp::LBFGSSolver` with a backtracking strong-Wolfe line search, `max_linesearch = 100`, and a delta-based test on the objective over the last iteration. ([RcppNumerical repo](https://github.com/yixuan/RcppNumerical))
- LBFGS++ is "a header-only C++ library" implementing L-BFGS and L-BFGS-B. Its only dependency is Eigen, and it is derived from Naoaki Okazaki's libLBFGS. ([LBFGS++ docs](https://lbfgspp.statr.me/))
- RcppNumerical's README benchmark (the author's own): n = 5,000, p = 100, `glm.fit` 0.234 s vs `fastLR` 0.008 s, maximum coefficient difference about 7e-6. The README itself notes that `glm.fit` computes more quantities, so the comparison is not like for like. ([RcppNumerical README](https://github.com/yixuan/RcppNumerical))
- RcppNumerical on CRAN: 0.7-0, published 2026-02-28, GPL (≥ 2). ([CRAN page](https://cran.r-project.org/package=RcppNumerical))

### Languages

R wrapper (fastLogisticRegressionWrap) → R wrapper `fastLR` → C++ `fastLR_` via Rcpp → LBFGS++ (C++ templates) on Eigen (via RcppEigen).

### Why it is "cumbersome" (from the source above)

- Matrix-only interface: `Xmm` must be a numeric model matrix (the caller adds the intercept column) and `ybin` a 0/1 vector. There is no formula, no data frame, no factor handling, no `NA` handling and no contrasts. The caller has to run `model.matrix` and line up names.
- No observation weights and no offset, because `fastLR` accepts neither. So bootstrap frequency weights cannot be used.
- Standard errors are opt-in and computed separately; the convergence status sits in `$converged`, but it stays `TRUE` on separated data, so it does not flag a non-existent MLE (section 4, item 5). **[own check]**
- **[inference]** The wrapper adds only input checks and optional inference on top of `fastLR`. `boot_ci_regression()` uses neither, so for this package the wrapper is just an extra dependency (plus `checkmate` and `MASS`). Calling `RcppNumerical::fastLR` directly gives the same coefficients at the same speed (section 6).

## 3. The landscape of fast logistic regression in R

| Package (CRAN version, date) | Algorithm | Core language | Formula interface | Weights / warm start | Notes |
|---|---|---|---|---|---|
| `stats::glm` (R 4.6.1, 2026-06) | IRLS / Fisher scoring, pivoted QR each iteration | R loop + C + Fortran (LINPACK) | Yes | Yes / Yes (`start`) | Reference implementation. [glm.R](https://github.com/wch/r-source/blob/trunk/src/library/stats/R/glm.R) |
| [RcppNumerical](https://cran.r-project.org/package=RcppNumerical) `fastLR` (0.7-0, 2026-02-28) | L-BFGS (LBFGS++) | C++ (Eigen) | No (matrix) | No / Yes (`start`) | No SEs. [fastLR.cpp](https://github.com/yixuan/RcppNumerical/blob/master/src/fastLR.cpp) |
| [fastLogisticRegressionWrap](https://cran.r-project.org/package=fastLogisticRegressionWrap) (1.2.0, 2023-08-08) | `fastLR` (L-BFGS) + optional Wald SEs | R + C++ | No (matrix) | No / via `...` | Currently used by this package. |
| [fastglm](https://cran.r-project.org/package=fastglm) (0.1.5, 2026-12-07) | IRLS with step-halving (Marschner 2011); pivoted QR by default, also LLT/LDLT Cholesky, full-pivot QR, SVD, `"auto"` | C++ (RcppEigen) | Yes, per [pkgdown site](https://jaredhuling.org/fastglm/) (matrix `x, y` interface also) | Yes / Yes (`start`, `etastart`, `mustart`) | Returns `se`. Defaults `tol = 1e-8`, `maxit = 100`. [reference](https://jaredhuling.org/fastglm/reference/fastglm.html) |
| [speedglm](https://cran.r-project.org/package=speedglm) (0.3-5, 2023-05-06) | IWLS on the cross product X'WX (methods `eigen`, `Cholesky`, `qr` applied to X'WX, not X) | R (NeedsCompilation: no); relies on BLAS | Yes | Yes / Yes | Best with an optimized BLAS. [docs](https://rdrr.io/cran/speedglm/man/speedglm.html) |
| [parglm](https://cran.r-project.org/package=parglm) (0.2.1, 2026-11-25) | IRLS; `LINPACK` (pivoted QR like `glm.fit`), `LAPACK` (DGEQP3), or `FAST` (normal equations, like speedglm); QR in parallel row chunks | C++ (RcppArmadillo) | Yes (`glm`-like) | Yes | Multithreaded without a multithreaded BLAS. [vignette](https://remlapmot.github.io/parglm/articles/parglm.html) |
| [biglm](https://cran.r-project.org/package=biglm) `bigglm` (0.9-3, 2024-06-12) | Fisher scoring with incremental QR (AS 274) over chunks, p² memory | R + compiled code (NeedsCompilation: yes) | Yes (no data-dependent terms) | Yes | For data that does not fit in memory; `maxit = 8`, `tolerance = 1e-7`, `chunksize = 5000`. [docs](https://rdrr.io/cran/biglm/man/bigglm.html) |
| [glmnet](https://cran.r-project.org/package=glmnet) (5.2, 2026-10-28) | Penalized; cyclical coordinate descent along a lambda path | Compiled, LinkingTo RcppEigen (older versions used Fortran **[from memory]**) | No (matrix) | Yes | The docs say "Avoid supplying a single value for `lambda`". It standardizes by default and its convergence is controlled by `thresh = 1e-7`. A poor fit for unpenalized MLE. [docs](https://glmnet.stanford.edu/reference/glmnet.html) |
| Rust-based R packages for GLMs | none found | n/a | n/a | n/a | Searches of CRAN, r-universe and the web found none. Absence not proven. **[search result]** |

Published benchmarks by the package authors themselves (not independent):

- **fastglm vignette (author's benchmark):** logistic, p = 30, reference BLAS, Apple silicon, R 4.5.1. Median ms at n = 100,000: `glm.fit` 372, `speedglm` 285, fastglm pivoted QR 123, fastglm Cholesky 48. ([benchmarks-fastglm](https://jaredhuling.org/fastglm/articles/benchmarks-fastglm.html))
- **parglm vignette (author's benchmark):** logistic, n = 1,000,000, p = 50. Median ms: `glm` 2537, `speedglm` 808, parglm FAST 503 (1 core) / 390 (10 cores). At n = 100,000, p = 5: `glm` 41, `speedglm` 30, parglm FAST 25 / 19. ([parglm vignette](https://remlapmot.github.io/parglm/articles/parglm.html))
- **RcppNumerical README (author's benchmark):** see section 2.

**[inference]** The space is crowded, and at least three packages (fastglm, parglm, glmnet) were updated within the last two months. All the fast options get their speed from the same few ideas: compiled loops, Cholesky on X'WX instead of QR on X, threads, and lighter return objects. None of those ideas depends on the language.

## 4. A Rust logistic regression with a patsy-like interface: effort and benefit

### 4.1 Shipping Rust in an R package

- **Tooling:** `rextendr` (CRAN 0.5.0, 2026-04-18) scaffolds an extendr package with `use_extendr()`. It creates `src/rust/Cargo.toml`, `src/rust/src/lib.rs`, generated R wrappers and `configure`/`cleanup` scripts. Before submission, `vendor_crates()` (formerly `vendor_pkgs()`) runs `cargo vendor` into a `vendor.tar.xz`. ([CRAN page](https://cran.r-project.org/package=rextendr), [reference manual](https://cloud.r-project.org/web/packages/rextendr/refman/rextendr.html))
- **CRAN policy, "Using Rust in CRAN packages":** ([CRAN doc](https://cran.r-project.org/web/packages/using_rust.html))
  - Declare Cargo and rustc in `SystemRequirements`.
  - `configure` must check that `cargo`/`rustc` exist (on PATH and in `~/.cargo/bin`) and report the rustc version in the install log.
  - The package must not install Rust itself.
  - Vendor crates with `cargo vendor` and compress them with xz. Avoid downloads; github.com is not considered reliable enough.
  - Set `cargo build -j` to 1 or 2.
  - List authorship and copyright of **all** Rust code, vendored dependencies included, in `DESCRIPTION`.
  - Test with an old cargo, at least two years old and preferably four or more.
- The rextendr docs warn that CRAN may reject a built package over 5 MB, which vendored crates can exceed. ([reference manual](https://cloud.r-project.org/web/packages/rextendr/refman/rextendr.html))
- Vendored crates can trigger extra `R CMD check` NOTEs, for example a `CITATION.bib` inside a vendored crate or source files without a final newline, which the maintainer cannot fix without breaking crate checksums. ([R-package-devel thread, 2024](https://stat.ethz.ch/pipermail/r-package-devel/2024q2/010899.html))
- **Windows:** Rust is not part of Rtools. Developers install it via rustup and add the `x86_64-pc-windows-gnu` target. ([rextendr "Setting up Rust" vignette](https://cran.r-project.org/web/packages/rextendr/vignettes/setting_up_rust.html), [r-devel proposal to bundle Rust in Rtools, April 2025](https://stat.ethz.ch/pipermail/r-devel/2025-April/083946.html)) **[inference]** CRAN builds Windows and macOS binaries, so end users installing from CRAN do not need Rust. Anyone installing from GitHub or source (contributors, r-universe users on Linux, the author on this laptop) does.

### 4.2 Rust crates

- [`linfa-logistic`](https://docs.rs/linfa-logistic/latest/linfa_logistic/) 0.9.0: pure-Rust binomial logistic regression using argmin's L-BFGS with a More–Thuente line search. It has no sample weights and returns no standard errors or Hessian ([lib.rs](https://github.com/rust-ml/linfa/blob/master/algorithms/linfa-logistic/src/lib.rs)). It is L2-regularised through `alpha`; I did not verify the default value.
- [`argmin`](https://docs.rs/argmin/latest/argmin/) 0.11.0: general optimization framework with steepest descent, Newton, Newton-CG, BFGS, L-BFGS, trust region methods, and others.
- [`faer`](https://docs.rs/faer/latest/faer/) 0.24.4: dense linear algebra with LLT (Cholesky), QR, column-pivoted QR, LU and SVD.
- **[inference]** All are pre-1.0. For p ≤ ~20 you would not need any of them: Newton/IRLS for logistic regression is about 50 lines (accumulate X'WX and X'(y − p), then solve a p × p Cholesky).

### 4.3 The formula interface: already free in R, and the package does not use it

- patsy describes itself as "closely inspired by and compatible with the formula mini-language used in R and S". It is "no longer under active development" and points to Formulaic as its successor. ([patsy overview](https://patsy.readthedocs.io/en/latest/overview.html), [patsy README](https://github.com/pydata/patsy))
- In R, `stats::model.frame` + `stats::model.matrix` already turn a formula and a data frame into a numeric X, with factor contrasts, interactions, `I()`, transformations, and `NA` handling. **[standard R; see `?model.matrix`]** A Rust backend only ever needs the numeric X and y. Reimplementing formula parsing in Rust would duplicate R's own, mature parser.
- **What the package does today [from reading `R/boot_ci_regression.R` and running its regex]:** it extracts the predictor names from the formula string with the regex `(?<=[:symbol:]|[:blank:])([:alnum:]|_|\.)+`, selects those columns, then calls `stats::model.matrix(~., data = df)`. So only additive main effects are honoured. Results of the regex:

  | formula | variables extracted | effect |
  |---|---|---|
  | `y ~ x1 + x2` | x1, x2 | correct |
  | `y ~ x1*x2` | x1 | `x2` and the interaction silently dropped |
  | `y ~ x1 + log(x2)` | x1, log | `select()` fails on `log` |
  | `y ~ x1 + x1:x2` | x1, x1 | interaction dropped |

  Building X with `model.matrix(as.formula(formula), df)` (and y from `model.frame`) would give the full R formula language with no new dependency. **[inference]** This is a bigger user-facing improvement than any backend change.

### 4.4 Algorithm choice for few predictors and many rows

- Convergence rates (textbook): steepest/gradient descent converges linearly, with a rate governed by the condition number of the Hessian. Quasi-Newton (BFGS/L-BFGS) converges superlinearly; Newton converges quadratically near the optimum. (Nocedal and Wright, [*Numerical Optimization*, 2nd ed., Springer 2006](https://link.springer.com/book/10.1007/978-0-387-40065-5), ch. 3 and 6–7.) **[textbook, cited from memory of the book, not re-read]**
- Minka's comparison of optimizers for logistic regression found conjugate-gradient and quasi-Newton methods "far outstrip" iterative scaling. The older version of the report also ranks Newton-type and line-search methods as the best performers in running time. ([Minka, "A comparison of numerical optimizers for logistic regression"](https://tminka.github.io/papers/logreg/))
- **[inference]** Cost per iteration: a gradient costs O(np). A Newton/IRLS step costs O(np²) to form X'WX plus O(p³) to solve. With p ≈ 5 to 10 a Newton step costs a few gradient evaluations, and Newton needs about 4 to 8 iterations against tens for L-BFGS and hundreds or more for plain gradient descent. It also yields X'WX, so standard errors come for free. For this package's shape (n large, p small), **Newton/IRLS via Cholesky on X'WX is the natural choice**, and plain gradient descent the worst.
- Exactness: Newton/IRLS and L-BFGS converge to the same MLE when it exists; the differences are within the tolerances (about 1e-8 in my runs). Gradient descent with a fixed iteration budget or step size stops short; tightening it costs many iterations.
- Separation: under complete or quasi-complete separation the logistic MLE does not exist (Albert and Anderson, 1984, [*Biometrika* 71(1):1–10](https://doi.org/10.1093/biomet/71.1.1)). `glm.fit` warns about fitted probabilities of 0 or 1. **[inference]** Any optimizer then reports large, tolerance-dependent coefficients. Bootstrap resamples with rare outcomes or sparse factor levels can hit this even if the full sample does not, so a homemade solver needs an explicit check (iteration cap plus a flag), whatever the language.

### 4.5 Bootstrap-specific opportunities (these matter more than the language)

1. **Frequency weights instead of materialising `X[indices, ]`.** A bootstrap resample is equivalent to multinomial frequency weights on the original rows. `boot` itself supports statistics written in terms of frequencies or weights (`stype = "f"` / `"w"`) ([?boot](https://stat.ethz.ch/R-manual/R-devel/library/boot/html/boot.html)). I checked that `glm.fit(X, y, weights = tabulate(idx, n))` matches the fit on `X[idx, ]` to about 2e-8. `fastLR` cannot do this (no weights); `glm.fit`, fastglm, speedglm and parglm can. **[own check]**
2. **Warm start** from the full-sample estimate. `glm.fit` took 2 IRLS iterations instead of 3 on a resample. The gain for `fastLR` was inconsistent in my runs (section 6). **[own benchmark]**
3. **Avoid per-resample copies and R overhead.** The resample copy `X[indices, , drop = FALSE]` costs 10 to 45 % of a `fastLR` fit in my runs. A Rust loop over B resamples with weights (option b) would not copy X at all. **[own benchmark / inference]**
4. **Parallelism on Windows.** On Windows, `registerDoParallel(cores = k)` creates a socket (PSOCK) cluster with `makeCluster(k)`, not forked workers (from the installed doParallel source and [?registerDoParallel](https://rdrr.io/cran/doParallel/man/registerDoParallel.html)). **[inference]** X, y and the closure environment of `boot_fun` (which includes `df`) must therefore be serialised to the worker processes. For n > 5e5 that overhead can eat much of the parallel gain. Threads inside compiled code (one X shared in memory) avoid it.
5. **Detect separated resamples.** `boot_fun` keeps every resample's coefficients unchecked, so a separated resample silently feeds an arbitrary, very large coefficient into the percentile interval. Checking `$converged` would not help: on completely separated data `fast_logistic_regression()` v1.2.0 still returns `converged = TRUE` (while `glm()` returns `FALSE` and warns). With n = 40 and a strong predictor, 433 of 1,000 resamples were separated and the 90 % interval for the slope went from 9.0–16.1 to 9.5–167. Detection has to look at the fit itself, for example fitted probabilities numerically at 0 or 1, as `glm.fit` does. Filed as [#25](https://github.com/BehavioralDataAnalysis/R_package/issues/25). **[own check, R 4.5.2]**

## 5. Verdict: helpful to the R ecosystem, or a second wheel?

**[inference throughout this section; the effort figures are rough estimates for one experienced R developer, including tests against `glm` and documentation]**

| Option | What | Effort | Benefit | Main risks |
|---|---|---|---|---|
| **(a)** New standalone CRAN package, Rust core + formula front end | General fast logistic regression | 3 to 6 weeks to a solid 1.0 (weights, offsets, factors via `model.matrix`, SEs, `predict`/`summary`/`broom` methods, separation handling, CRAN Rust compliance, CI on 3 OSes), then ongoing maintenance | Low for the ecosystem. fastglm (Dec 2026, IRLS + Cholesky/QR, formula, weights, SEs), parglm (threads), speedglm, RcppNumerical and biglm already cover it. Rust offers no algorithmic advantage over these packages. | Reinventing; CRAN Rust NOTEs/size; vendoring; Windows contributor friction; long-term upkeep |
| **(b)** Internal, unexported Rust helper for the bootstrap loop | Newton/IRLS with weights, warm start, threads, called from `boot_ci_regression()` | 4 to 8 days, of which 1 to 3 go on Rust/extendr/CRAN plumbing and vendoring | Real speed-up for the bootstrap (no X copies, threads, fewer iterations); separation can be detected inside the loop (#25) | Larger tarball, `SystemRequirements: Cargo, rustc`, contributors need Rust; must handle separation and non-convergence explicitly. Once `src/` is removed (#22), Rust is the package's only native toolchain |
| **(c)** Switch to an existing package | Call `RcppNumerical::fastLR` directly (drop the fastLogisticRegressionWrap dependency), or use `fastglm::fastglm(X, y, family = binomial(), weights = w, start = b0)` | 0.5 to 1 day | Fewer dependencies (with `fastLR`) or frequency weights + warm start + SEs (fastglm) | fastglm has heavier imports (`bigmemory`, `BH`, `Matrix`, `Formula`); verify agreement with `glm` |
| **Prerequisite for all** | Build X with `model.matrix(as.formula(formula), df)` instead of the regex | 0.5 to 1 day | Full R formula language (interactions, transforms, factors): the "patsy-like interface" the author wants, at no cost | Column naming of factor dummies changes the row names of the CI output; update tests |

**Bottom line [inference]:** a Rust gradient-descent logistic regression would be a second wheel, and a slower one. Gradient descent is the wrong algorithm for this problem shape, and the formula interface is already provided by R. The worthwhile work is (1) proper formula handling via `model.matrix`, and (2) if bootstrap speed still matters after that, option b: a Rust Newton/IRLS loop built for the bootstrap, with frequency weights, a warm start and threads. Option c (fastglm with weights and warm start) can serve as a quick interim test. Threads inside the Rust loop also replace PSOCK workers, which matters on Windows.

## 6. Own benchmark

**[own benchmark]** Run on the author's laptop: Intel Core i5-12450H (12 logical cores, hybrid P/E cores), 32 GB RAM, Windows 11, R 4.5.2 (ucrt) with the reference BLAS that ships with R for Windows, fastLogisticRegressionWrap 1.2.0, RcppNumerical 0.7-0. fastglm, speedglm and parglm were not installed and were not benchmarked. Simulated data: x ~ N(0, 1), p = 5 predictors plus an intercept, β = (−0.5, 0.8, −0.4, 0.3, 0, 0.2). Timing used `system.time` (10 ms resolution on Windows). **Timings varied by up to about 3× between runs** (CPU frequency scaling on a laptop), so read the ratios, not the absolute values. Scripts: `bench.R`, `bench3.R` and `bench4.R` in the session scratchpad (not kept in the repo).

**Main run (`bench4.R`): n = 1,000,000, one bootstrap resample per round, 9 rounds with the methods in random order each round. Elapsed ms.**

| Method | median | min | max | median vs `fastLR` |
|---|---|---|---|---|
| `glm(y ~ ., family = binomial)` on the full data (formula path) | 5230 | 4810 | 5330 | 2.7× |
| `glm.fit(Xb, yb)` on the resample, cold start | 4250 | 1510 | 4500 | 2.2× |
| `glm.fit(Xb, yb, start = b_full)`, warm start | 3240 | 3190 | 3550 | 1.7× |
| `glm.fit(X, y, weights = w, start = b_full)`, frequency weights, no copy | 3070 | 2880 | 4780 | 1.6× |
| `fast_logistic_regression(Xb, yb)` (current package code) | 2040 | 530 | 2180 | 1.05× |
| `RcppNumerical::fastLR(Xb, yb)`, cold start | 1940 | 1840 | 2180 | 1.0× |
| `fastLR(Xb, yb, start = b_full)`, warm start | 2010 | 1750 | 2300 | 1.04× |
| Resampling alone: `X[idx, ]`, `y[idx]` | 230 | 190 | 380 | 0.12× |

**Other runs (`bench.R`, `bench3.R` ×2), medians in ms, for a sense of the noise:**

| n | glm formula | glm.fit cold | glm.fit warm | fLRW | fastLR cold | fastLR warm | resample only |
|---|---|---|---|---|---|---|---|
| 1e5 (run 1, full data) | 170 | 140 | n/a | 60 | 40 | n/a | 10 |
| 1e5 (runs 2 and 3, resample) | 480 / 510 | 370 / 350 | 300 / 300 | 220 / 160 | 170 / 190 | 170 / 180 | 20 / 20 |
| 1e6 (run 1, full data) | 1880 | 1410 | n/a | 530 | 500 | n/a | 140 |
| 1e6 (runs 2 and 3, resample) | 5170 / 4800 | 3700 / 4220 | 3220 / 3010 | 1940 / 560 | 2090 / 520 | 1580 / 770 | 220 / 240 |

What this shows:

- `fastLR` (L-BFGS, C++) is consistently about **2 to 4 times faster than `glm()`** and about 2 to 3 times faster than `glm.fit()` on the same matrix, for p = 5. The wrapper adds no measurable overhead.
- IRLS converged in 3 iterations cold and 2 warm on a resample (1 when started at the exact optimum). Warm-starting `glm.fit` saved about 15 to 25 %. For `fastLR` the warm start gave no consistent gain. It also **loosened accuracy**: the maximum difference from `glm.fit` rose from about 6e-8 (cold) to 3.2e-5 (warm), presumably because the relative stopping tests trigger sooner. Starting `fastLR` *exactly* at the optimum was much slower (run 1: 710 vs 40 ms at n = 1e5, 1950 vs 500 ms at n = 1e6), and that run emitted warnings I did not capture. **[inference]** This is likely line-search trouble when the gradient is already near zero.
- Frequency weights give the same fit as the materialised resample (difference ≤ 2.1e-8) without copying X. In `glm.fit` they were about as fast as the copy-then-fit path, because R's IRLS overhead dominates. The saving would show up in a compiled loop.
- The resample copy is cheap in absolute terms (about 10 to 45 % of a `fastLR` fit), so **the per-fit algorithm and R overhead dominate, not the language**.

Accuracy: `fast_logistic_regression` vs `glm` coefficients differed by at most 2.5e-8 (n = 1e5) and 4.4e-8 (n = 1e6). The frequency-weights fit vs the materialised-resample fit differed by at most 2.1e-8.

## Sources

- R source: [stats/R/glm.R](https://github.com/wch/r-source/blob/trunk/src/library/stats/R/glm.R), [stats/src/lm.c](https://github.com/wch/r-source/blob/trunk/src/library/stats/src/lm.c), [appl/dqrls.f](https://github.com/wch/r-source/blob/trunk/src/appl/dqrls.f)
- R docs: [?glm](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/glm.html), [?glm.control](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/glm.control.html), [?boot](https://stat.ethz.ch/R-manual/R-devel/library/boot/html/boot.html)
- fastLogisticRegressionWrap: [CRAN](https://cran.r-project.org/package=fastLogisticRegressionWrap), [GitHub](https://github.com/kapelner/fastLogisticRegressionWrap)
- RcppNumerical: [CRAN](https://cran.r-project.org/package=RcppNumerical), [GitHub/README](https://github.com/yixuan/RcppNumerical), [src/fastLR.cpp](https://github.com/yixuan/RcppNumerical/blob/master/src/fastLR.cpp), [?fastLR](https://rdrr.io/cran/RcppNumerical/man/fastLR.html); [LBFGS++](https://lbfgspp.statr.me/)
- fastglm: [CRAN](https://cran.r-project.org/package=fastglm), [site](https://jaredhuling.org/fastglm/), [reference](https://jaredhuling.org/fastglm/reference/fastglm.html), [benchmark vignette](https://jaredhuling.org/fastglm/articles/benchmarks-fastglm.html)
- speedglm: [CRAN](https://cran.r-project.org/package=speedglm), [?speedglm](https://rdrr.io/cran/speedglm/man/speedglm.html)
- parglm: [CRAN](https://cran.r-project.org/package=parglm), [GitHub](https://github.com/remlapmot/parglm), [vignette](https://remlapmot.github.io/parglm/articles/parglm.html)
- biglm: [CRAN](https://cran.r-project.org/package=biglm), [?bigglm](https://rdrr.io/cran/biglm/man/bigglm.html)
- glmnet: [CRAN](https://cran.r-project.org/package=glmnet), [?glmnet](https://glmnet.stanford.edu/reference/glmnet.html)
- doParallel: [?registerDoParallel](https://rdrr.io/cran/doParallel/man/registerDoParallel.html)
- Rust in R: [CRAN "Using Rust in CRAN packages"](https://cran.r-project.org/web/packages/using_rust.html), [rextendr on CRAN](https://cran.r-project.org/package=rextendr), [rextendr reference manual](https://cloud.r-project.org/web/packages/rextendr/refman/rextendr.html), [rextendr "Setting up Rust"](https://cran.r-project.org/web/packages/rextendr/vignettes/setting_up_rust.html), [R-package-devel thread on Rust NOTEs](https://stat.ethz.ch/pipermail/r-package-devel/2024q2/010899.html), [r-devel: Rust in Rtools proposal](https://stat.ethz.ch/pipermail/r-devel/2025-April/083946.html)
- Rust crates: [linfa-logistic](https://docs.rs/linfa-logistic/latest/linfa_logistic/) ([lib.rs](https://github.com/rust-ml/linfa/blob/master/algorithms/linfa-logistic/src/lib.rs)), [argmin](https://docs.rs/argmin/latest/argmin/), [faer](https://docs.rs/faer/latest/faer/)
- Formula languages: [patsy overview](https://patsy.readthedocs.io/en/latest/overview.html), [patsy README](https://github.com/pydata/patsy)
- Optimization: [Minka, logistic regression optimizers](https://tminka.github.io/papers/logreg/); Nocedal and Wright, [*Numerical Optimization*](https://link.springer.com/book/10.1007/978-0-387-40065-5); Albert and Anderson (1984), [*Biometrika*](https://doi.org/10.1093/biomet/71.1.1)

## Note on `.Rbuildignore`

`.Rbuildignore` already contains `^docs$`, so this file (and all of `docs/`) is excluded from the CRAN build tarball. No change needed.
