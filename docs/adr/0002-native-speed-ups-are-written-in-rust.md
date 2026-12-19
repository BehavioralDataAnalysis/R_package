# Native speed-ups are written in Rust, not C++

When the package needs compiled code for speed, it is written in Rust (via extendr), not C++ (via Rcpp). The first candidate is the logistic regression inside the Bootstrap loop of `boot_ci_regression()`: an internal, unexported Newton/IRLS solver working on bootstrap frequency weights, with a warm start and threads. It is not a gradient-descent solver and not a general-purpose replacement for `glm`. Whether and when to build it is still open: grilling ticket [#26](https://github.com/BehavioralDataAnalysis/R_package/issues/26). This ADR only settles the language. The package's existing C++ (`src/`, Rcpp) is unused and is being removed (#22), so after that Rust is the package's only native toolchain.

The research behind this is in [`docs/research/logistic-regression-backends.md`](../research/logistic-regression-backends.md). It found that Rust brings no raw speed advantage over C++ for this problem: the gain comes from the algorithm and the bootstrap-specific design, which either language could implement. We chose Rust anyway because it is the language the maintainer wants to work in going forward.

## Considered options

- **A C++ Newton/IRLS loop in `src/` with RcppEigen.** About half the effort of the Rust version (2 to 3 days against 4 to 8) and no new toolchain at the time of the research. Rejected: the maintainer does not want to maintain C++, and `src/` is being removed anyway.
- **Switch to an existing package** (`RcppNumerical::fastLR` directly, or fastglm with weights and a warm start). Still allowed as an interim step, since it adds no native code to this package.
- **A standalone CRAN package for fast logistic regression.** Rejected: fastglm, parglm, speedglm and RcppNumerical already cover that space.

## Consequences

- Building from source needs `cargo` and `rustc` (`SystemRequirements: Cargo (Rust's package manager), rustc`). CRAN's Rust policy applies: crates vendored in the tarball, offline builds, a rustc version check, at most 2 build jobs.
- The formula is still parsed in R with `model.matrix()`. The Rust code only ever sees a numeric matrix and a 0/1 vector.
- The Rust solver has to detect separated resamples itself (#25) and must agree with `glm` to within its tolerance in the tests.
