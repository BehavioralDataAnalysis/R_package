# How do other R and Python packages handle completely separated logistic-regression resamples in a bootstrap?

Research for issue [#25](https://github.com/BehavioralDataAnalysis/R_package/issues/25) (Wayfinder map #1). Snapshot taken 2026-12-20.

Conventions: every factual claim links to a primary source (package source at a pinned commit or tag, R manuals, journal papers). Statements marked **[inference]** are my reasoning, not a sourced fact. Statements marked **[own observation]** come from running code locally (R 4.5.2, Windows, `fastLogisticRegressionWrap` 1.2.0) on the data-generating example from #25 (`set.seed(2)`, n = 40, `plogis(10 * x)`, 1000 resamples). Package versions read: boot 1.3-32, car 3.1-5, rms 8.3-0, brglm2 1.1.1, detectseparation 0.5.0, logistf 1.26.1, fastLogisticRegressionWrap 1.2.0 (CRAN source, mirrored at [github.com/cran](https://github.com/cran)); statsmodels 0.15.0; scikit-learn 1.10.0; firthlogist 0.5.0.

## Answer

| Question | Finding |
|---|---|
| 1. Does any surveyed bootstrap tool treat a *separated* resample specially? | **No.** The bootstrap tools only react to a refit that **errors** or returns NA (`car::Boot`, `rms::bootcov`), or to non-finite statistics (`boot::boot.ci`). A separated `glm` fit warns but returns finite numbers, so it passes straight into the interval. |
| 2. What do the tools that do react do? | **Drop and report.** `car::Boot` stores NA for a failed refit and prints "Number of bootstraps was d out of R attempted"; `rms::bootcov` skips failed refits and warns "fit failure in k resamples". Neither has a share threshold. |
| 3. Penalised fit | `brglm2` and `logistf` (and `firthlogist` in Python) return **finite** estimates under separation, backed by a proof for the Jeffreys-prior penalty. None of the bootstrap tools switches to it automatically. scikit-learn is penalised (L2) by default, so it never diverges. |
| 4. Detection | Three tiers: (a) `glm.fit`'s heuristic, fitted probabilities within `10 * .Machine$double.eps` of 0 or 1; (b) perfect classification by the fitted model, as statsmodels checks; (c) an exact linear program (`detectseparation`, Konis 2007). |
| 5. Literature | I found **no primary source** that says what to do with separated bootstrap resamples. Separation itself is classic (Albert and Anderson 1984), and Firth-type fixes are well documented. See section 8. |
| 6. Fit for `fast_logistic_regression()` | On the #25 example, "every fitted probability lies on the correct side of 0.5" flagged exactly the 433 separated resamples, with no false positives, whereas the `glm.fit` epsilon test also flagged 160 non-separated ones. **[own observation]** |

## Comparison of the four options

| Option | Who does it |
|---|---|
| **Warn with count, keep the resamples** | `glm.fit` warns per fit (not a count over resamples); `statsmodels` warns per fit. No surveyed bootstrap tool keeps *and* counts separated resamples. |
| **Drop and warn** | `car::Boot` (NA row, prints count), `rms::bootcov` (skip, warns count). `boot::boot.ci` silently drops non-finite values. Only applies to fits that error or return NA, not to separated ones. |
| **Error above a share** | **None found.** `boot::boot.ci` stops only when `t` is constant or the BCa adjustment is non-finite. |
| **Penalised fit (Firth)** | `brglm2` (`brglmFit`), `logistf`, `firthlogist` as fitting engines. scikit-learn's default L2 penalty also yields finite coefficients. No bootstrap wrapper switches to them automatically. |

## 1. R `boot`: what it does with failing or non-finite statistics

- `boot()` evaluates `statistic(data, indices, ...)` with no `try`/`tryCatch` ([bootfuns.q L145-177](https://github.com/cran/boot/blob/c93d4f5e3210d5ad8400cdab73b9468a2ea5ae23/R/bootfuns.q#L145-L177)). An error inside the statistic therefore aborts the whole bootstrap. **[inference]** from reading that code; I found no handler elsewhere in the file.
- `boot.ci()` keeps only finite values: `fins <- seq_along(t)[is.finite(t)]` ([L918-925](https://github.com/cran/boot/blob/c93d4f5e3210d5ad8400cdab73b9468a2ea5ae23/R/bootfuns.q#L918-L925)), and `norm.inter()` does `t <- t[is.finite(t)]` before computing order statistics ([L1125-1150](https://github.com/cran/boot/blob/c93d4f5e3210d5ad8400cdab73b9468a2ea5ae23/R/bootfuns.q#L1125-L1150)). So NA, NaN, +-Inf are dropped silently, and `R` is reduced accordingly.
- It warns "extreme order statistics used as endpoints" if the requested order statistic falls outside the kept sample (same lines). It also stops if the BCa adjustment `w` is infinite or `a` is NA ([L1204-1212](https://github.com/cran/boot/blob/c93d4f5e3210d5ad8400cdab73b9468a2ea5ae23/R/bootfuns.q#L1204-L1212)).
- **Consequence [inference]:** a statistic function that returns `NA` for a separated resample gets the "drop" behaviour for free in `boot.ci`, but silently; the caller has to count the NAs and warn.

## 2. `glm` / `glm.fit`: detection and the `converged` flag

- Convergence is a relative deviance test: `abs(dev - devold)/(0.1 + abs(dev)) < control$epsilon` with `epsilon = 1e-8` and `maxit = 25` ([glm.R L135-141, L308](https://github.com/wch/r-source/blob/b4322f3207e8d99d9dc6e6fa6b80ad23c4dc2f5f/src/library/stats/R/glm.R#L135-L141)).
- Separation warning, exactly: `eps <- 10*.Machine$double.eps`, then for binomial `if (any(mu > 1 - eps) || any(mu < eps)) warning("glm.fit: fitted probabilities numerically 0 or 1 occurred")` ([L322-325](https://github.com/wch/r-source/blob/b4322f3207e8d99d9dc6e6fa6b80ad23c4dc2f5f/src/library/stats/R/glm.R#L322-L325)). It does not set `converged = FALSE`.
- **[own observation]** on the #25 example: `glm.fit` returned `converged = FALSE` for all 433 separated resamples (deviance keeps shrinking and iterations hit 25), and warned on all of them.
- **[own observation]** The warning is a heuristic, not a separation test. It also fired in 302 of the 567 non-separated resamples, because with a true slope near 13, genuine fitted probabilities beyond `1 - 2.2e-15` occur (linear predictor above about 33).

## 3. Firth / bias-reduction: `brglm2` and `logistf`

- `brglm2` documents that its adjusted-score estimators for binomial, Poisson and multinomial GLMs "are also always finite, even in cases where the maximum likelihood estimates are infinite", and cites a proof for Jeffreys-prior penalised logistic regression: Kosmidis and Firth (2021), *Biometrika* 108:71-82, [doi:10.1093/biomet/asaa052](https://doi.org/10.1093/biomet/asaa052) ([brglmFit.R L70-85, L144-146](https://github.com/cran/brglm2/blob/ac158f24a98d265f03224ad99d6799f36f214f44/R/brglmFit.R#L70-L85)).
- `logistf` implements Firth's penalised likelihood ("a solution to the problem of separation", Heinze and Schemper 2002, [doi:10.1002/sim.1047](https://doi.org/10.1002/sim.1047)) with profile-likelihood intervals by default (`pl = TRUE`, `firth = TRUE`) ([logistf.Rd L38-51](https://github.com/cran/logistf/blob/3d365efd7f1be26a3fb0981beabb7104d74356ca/man/logistf.Rd#L38-L51), [DESCRIPTION](https://github.com/cran/logistf/blob/3d365efd7f1be26a3fb0981beabb7104d74356ca/DESCRIPTION)).
- Promise: finite estimates and intervals. **Not** promised: the estimates equal the MLE. Firth shrinks towards zero, so the bootstrap target changes from the MLE to the penalised estimate. **[inference]**
- Cost: iterative with hat-matrix diagonals each step (firthlogist's Newton step computes `_hat_diag`, [firthlogist.py L273-350](https://github.com/jzluo/firthlogist/blob/0a4df9cf78a08bcab9acfd0b98148d2642ddf82e/firthlogist/firthlogist.py#L273-L350)). So heavier than plain logistic regression per resample. **[inference]**

## 4. `detectseparation`

- `detect_separation()` is a pre-fit method for `glm()` using the **linear-programming** tests of Konis (2007), via `ROI`/`lpSolveAPI`. It separates complete from quasi-complete separation (Albert and Anderson 1984) and classifies each coefficient as finite, diverging, or indeterminate ([detect_separation.R](https://github.com/cran/detectseparation/blob/10ffb8639ddb23d7ffff2e783d7f39a7dc985530/R/detect_separation.R), [DESCRIPTION](https://github.com/cran/detectseparation/blob/10ffb8639ddb23d7ffff2e783d7f39a7dc985530/DESCRIPTION)).
- It also has a **post-fit** heuristic, `check_infinite_estimates()`: refit with `maxit = 1..nsteps` (default 20) and watch ratios of standard errors, following Lesaffre and Albert (1989) ([check_infinite_estimates.R](https://github.com/cran/detectseparation/blob/10ffb8639ddb23d7ffff2e783d7f39a7dc985530/R/check_infinite_estimates.R)).
- Cost: exact, but a linear program per resample plus a dependency chain (`ROI`, `ROI.plugin.lpsolve`, `lpSolveAPI`). The package does not publish timings. **[inference]** An LP per resample would dominate the cost of the fast logistic fit.

## 5. `car::Boot`

- Each refit is wrapped in `try(eval(newcall), silent = TRUE)`; on a `try-error` the row is `rep(NA, length(out))`, otherwise `.fn(mod)` ([Boot.R L229-232](https://github.com/cran/car/blob/6dd8b5e1e4bffb797d325df38d3f557cf0899a2f/R/Boot.R#L229-L232)). Warnings are **not** caught, so a separated `glm` fit counts as a success.
- Afterwards it prints "Number of bootstraps was d out of R attempted" when `na.omit(b$t)` has fewer than `R` rows ([L305-307](https://github.com/cran/car/blob/6dd8b5e1e4bffb797d325df38d3f557cf0899a2f/R/Boot.R#L305-L307)). `summary`/`confint` use `na.omit`/`na.rm`, and `vcov` warns that "n bootstrap samples returned NA and were omitted" ([L500-504](https://github.com/cran/car/blob/6dd8b5e1e4bffb797d325df38d3f557cf0899a2f/R/Boot.R#L500-L504)).
- So: drop and report a count, but only for hard failures.

## 6. `rms::bootcov` and `lrm`

- Each resample is fitted inside `tryCatch(..., error = function(...) list(fail = TRUE))`; if `fail` is set, or any coefficient is NA, the resample is skipped (`next`) ([bootcov.s L299-305](https://github.com/cran/rms/blob/6383799888305c94e8bbf42614b75b3b7f9d5eca/R/bootcov.s#L299-L305)). After the loop: `warning('fit failure in ', B-b, ' resamples. Consider specifying tol, maxit, opt_method, or other optimization criteria.')` ([L324-327](https://github.com/cran/rms/blob/6383799888305c94e8bbf42614b75b3b7f9d5eca/R/bootcov.s#L324-L327)). This is the clearest "drop and warn with a count" model in R.
- `lrm.fit` returns `fail = TRUE` (with a message) when optimisation does not converge ([lrm.fit.r L418-428](https://github.com/cran/rms/blob/6383799888305c94e8bbf42614b75b3b7f9d5eca/R/lrm.fit.r#L418-L428)). Its docs note that under complete separation `glm.fit` may not converge because -2LL approaches zero without reaching it, and that the default Newton-Raphson with `eps = 5e-4` "works well" ([lrm.fit.r L9](https://github.com/cran/rms/blob/6383799888305c94e8bbf42614b75b3b7f9d5eca/R/lrm.fit.r#L9)). I did not test what `lrm.fit` returns on a separated resample, so whether separation reaches the `fail` branch is **unconfirmed**.

## 7. `fastLogisticRegressionWrap` itself

- `fast_logistic_regression()` calls `RcppNumerical::fastLR(Xmm, ybin, ...)` (L-BFGS) and returns its fit plus extras ([code.R L114](https://github.com/cran/fastLogisticRegressionWrap/blob/081cb679c4d6baf028504558f0f9f8cfd75ca23b/R/code.R#L114)). The only convergence handling in the wrapper is `warning("fast LR did not converge")` inside `summary`/`predict` when `converged` is FALSE ([L199-200](https://github.com/cran/fastLogisticRegressionWrap/blob/081cb679c4d6baf028504558f0f9f8cfd75ca23b/R/code.R#L199-L200)). Grep of the package finds no other mention of separation.
- **[own observation]** The returned list holds `coefficients`, `fitted.values`, `linear.predictors`, `loglikelihood`, `converged`, `deviance`, `aic`, among others. On all 433 separated resamples `converged` was `TRUE`; the slope on those ranged 29 to 297 (median 111), against about 9 to 16 on the others.
- **[own observation]** Candidate detectors on that example, using only the returned fit:

| Test on the fit | Flags separated (433) | Flags non-separated (567) |
|---|---|---|
| `any(mu > 1 - 10*eps \| mu < 10*eps)` (the `glm.fit` rule) | 433 | 160 |
| all fitted probabilities on the correct side of 0.5 (perfect classification) | 433 | 0 |
| deviance (separated: 0.0007 to 0.106; others: 4.3 to 20.3) | clean split here, but the cut-off is data-dependent | |

## 8. Python

- **statsmodels.** Version 0.14.0 changed `PerfectSeparationError` to a `PerfectSeparationWarning` by default, for GLM and discrete models ([PR #8552 in the 0.14.0 release notes](https://github.com/statsmodels/statsmodels/blob/278ff9950636cdd4939b4055e339a8e681d79cab/docs/source/release/version0.14.0.rst); [GLM docstring note, "changed in version 0.14"](https://github.com/statsmodels/statsmodels/blob/278ff9950636cdd4939b4055e339a8e681d79cab/statsmodels/genmod/generalized_linear_model.py#L204-L206)). Trigger for discrete models (Logit): after an iteration, `np.allclose(fittedvalues - endog, 0)`, i.e. every fitted probability within 1e-8 of its observed 0/1; the error is only raised if the legacy attribute `raise_on_perfect_prediction` is set ([discrete_model.py L231-244](https://github.com/statsmodels/statsmodels/blob/278ff9950636cdd4939b4055e339a8e681d79cab/statsmodels/discrete/discrete_model.py#L231-L244)). GLM uses the same `np.allclose(mu - endog, 0)` test inside IRLS ([L1472-1477](https://github.com/statsmodels/statsmodels/blob/278ff9950636cdd4939b4055e339a8e681d79cab/statsmodels/genmod/generalized_linear_model.py#L1472-L1477)). Logit results also store a post-fit diagnostic: complete separation if all `|y - p| < 1e-4`, "possibly quasi-separation" if more than 10 % are ([L5796-5819](https://github.com/statsmodels/statsmodels/blob/278ff9950636cdd4939b4055e339a8e681d79cab/statsmodels/discrete/discrete_model.py#L5796-L5819)). It has no bootstrap helper that counts separated resamples.
- **scikit-learn.** `LogisticRegression` is penalised by default. In 1.10.0 the signature is `alpha=1.0, l1_ratio=0.0` (pure L2); `C` is deprecated, with `alpha = 1/C` ([_logistic.py L1462-1480](https://github.com/scikit-learn/scikit-learn/blob/6bc0bbcca5e0d30fec68ec4be8363e5a1a787516/sklearn/linear_model/_logistic.py#L1462-L1480)). In earlier releases the default was `penalty="l2", C=1.0`; I did not re-read those. Coefficients stay finite under separation. Non-convergence raises `ConvergenceWarning` through `_check_optimize_result` ([optimize.py L503](https://github.com/scikit-learn/scikit-learn/blob/6bc0bbcca5e0d30fec68ec4be8363e5a1a787516/sklearn/utils/optimize.py#L503)). No separation check exists (grep for "separat" in `_logistic.py` finds nothing).
- **firthlogist** (scikit-learn compatible, ported from `logistf`): `FirthLogisticRegression`, `max_iter=25`, warns with `ConvergenceWarning` when step-halving or iterations fail ([firthlogist.py L18-26, L303-314](https://github.com/jzluo/firthlogist/blob/0a4df9cf78a08bcab9acfd0b98148d2642ddf82e/firthlogist/firthlogist.py#L18-L26)). Last push 2025-12-05 per the GitHub API; release 0.5.0.

## 9. What the literature says

- Existence: the logistic MLE exists iff the data overlap; under complete or quasi-complete separation it does not (Albert and Anderson 1984, *Biometrika* 71:1-10, [doi:10.1093/biomet/71.1.1](https://doi.org/10.1093/biomet/71.1.1)).
- Remedy: Firth's penalty gives finite estimates (Heinze and Schemper 2002, [doi:10.1002/sim.1047](https://doi.org/10.1002/sim.1047); Kosmidis and Firth 2021, [doi:10.1093/biomet/asaa052](https://doi.org/10.1093/biomet/asaa052)). Detection by linear programming: Konis (2007), [Oxford thesis](https://ora.ox.ac.uk/objects/uuid:8f9ee0d0-d78e-4101-9ab4-f9cbceed2a2a).
- Bootstrap specifically: I searched for a primary source that prescribes how to treat separated bootstrap resamples (drop, penalise, or abort) and **did not find one**. A web search surfaced a genomics paper that discusses separation but, on reading its text, does not bootstrap (Park, Lipka and Eck 2021, [arXiv:2110.15189](https://arxiv.org/abs/2110.15189)); it is not a source for this question. Treat the question as open in the literature.

## 10. Recommendation for this package **[inference]**

1. **Detect** with the cheapest test that has no false positives on the fit already in hand: after `fast_logistic_regression()`, test whether every fitted probability is on the correct side of 0.5 (`all((f$fitted.values > 0.5) == (y == 1))`). That is perfect classification, a sufficient certificate of complete separation, O(n) per resample, with no new dependency. It misses quasi-complete separation, and could miss a separated fit that stopped early. Do not rely on `$converged` (always TRUE here), and do not copy the `glm.fit` epsilon rule alone: 160 of 567 non-separated resamples tripped it. Adding the epsilon rule as a second flag would be reasonable.
2. **Drop and warn with a count** is the convention nearest to existing tools (`rms::bootcov`, `car::Boot`): set the coefficients of flagged resamples to `NA`, let the interval step ignore them (as `boot.ci` already does for non-finite values), and warn "k of B resamples were completely separated and excluded". Dropping truncates the bootstrap distribution, so the interval is optimistic at the infinite end; the warning should say so. **[inference]**
3. **Error above a share** has no precedent in the surveyed tools, so any threshold (for example half of the resamples) is a design choice for this package. A hard stop when too few finite resamples remain for the requested `conf.level` is the minimum.
4. **Penalised fit (Firth)** is the only option that keeps all B resamples and a defined target, but it changes the estimand and is slower per resample, and `brglm2`/`logistf` would be new dependencies. Better suited as an opt-in method than as the default. This interacts with the rounding decision in #14 and the Rust backend plan in `docs/research/logistic-regression-backends.md`.

## Sources

CRAN sources are read from the [github.com/cran](https://github.com/cran) mirror at the commits linked above; Python packages from the GitHub repositories at the pinned commits linked above; R's `glm.R` from [wch/r-source](https://github.com/wch/r-source/blob/b4322f3207e8d99d9dc6e6fa6b80ad23c4dc2f5f/src/library/stats/R/glm.R) (R-4-5-branch head when read). Local scripts for the [own observation] numbers were run from the session scratchpad and are not committed.
