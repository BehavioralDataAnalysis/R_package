# Each Bootstrap replicate gets its own random-number stream

`boot_ci()` and `boot_ci_regression()` give every Bootstrap replicate its own L'Ecuyer-CMRG random-number stream, derived from the session seed, in both the serial and the parallel branch. So after `set.seed(1)` a call returns the same interval whether it runs serially or in parallel, and whatever the number of cores. Book readers set a seed and expect their numbers to reproduce. Today the parallel branch ignores the seed (`foreach(.inorder = FALSE)` with no `doRNG`).

This was decided in [How do we test functions whose output is random?](https://github.com/BehavioralDataAnalysis/R_package/issues/8). It is implemented in [set.seed() does not make Bootstrap results reproducible in parallel](https://github.com/BehavioralDataAnalysis/R_package/issues/30). The survey of how other packages do this is in [`docs/research/random-output-testing.md`](../research/random-output-testing.md).

## Considered options

- **`parallel::clusterSetRNGStream()` once per cluster.** This is the simplest option, but it is reproducible only for a fixed number of workers, and the serial branch would still give a different interval. Rejected.
- **Draw every Bootstrap sample's row indices in the main process, as `boot` does.** This is reproducible and the same across branches, but it holds B × n indices in memory. That is too much at the data sizes the parallel branch exists for. Rejected.
- **`doRNG` or `future.apply` with `future.seed = TRUE`.** These use the same idea of one stream per replicate, but they add a dependency. [Are the package's dependencies healthy on CRAN?](https://github.com/BehavioralDataAnalysis/R_package/issues/5) already decided to move to base `parallel`, which has `nextRNGStream()`. Rejected.

## Consequences

- A given seed gives different numbers than the current version of the package, and different numbers than drawing samples directly with the default Mersenne-Twister generator. The first release fixes this behaviour, and changing it later would change readers' results again.
- The functions switch `RNGkind` internally and must restore the user's `RNGkind()` on exit.
- The tests can compare serial and parallel results exactly (`expect_equal`), not just within a tolerance.
