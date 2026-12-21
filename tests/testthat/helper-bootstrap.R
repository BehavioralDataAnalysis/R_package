# Helpers shared by the Bootstrap tests (test-boot_CI.R, test-boot_ci_regression.R)

# A small linear-regression dataset for the input checks of boot_ci_regression()
make_direct_data <- function() {
  set.seed(5)
  d <- data.frame(x = rnorm(50))
  d$y <- d$x + rnorm(50)
  d
}

# A strong predictor in a small sample: many Bootstrap samples split the 0s
# from the 1s
make_separable_data <- function() {
  set.seed(2)
  x <- rnorm(40)
  data.frame(x = x, y = rbinom(40, 1, plogis(10 * x)))
}

# Evaluates expr, hiding only the warning about completely separated
# Bootstrap samples, so that any other warning still surfaces
suppress_separation_warning <- function(expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (grepl("Bootstrap samples were completely separated", conditionMessage(w))) {
      invokeRestart("muffleWarning")
    }
  })
}

# Runs the Bootstrap loop on a large dataset (parallel branch) and returns
# the number of distinct processes that evaluated the metric function on a
# Bootstrap sample. The main process counts too: with a single core on Linux
# and macOS, doParallel's mclapply() runs the loop there rather than in a
# worker. The calls boot_ci() makes on the original data to validate the
# function are not counted.
n_workers_used <- function(df) {
  pid_dir <- tempfile()
  dir.create(pid_dir)
  on.exit(unlink(pid_dir, recursive = TRUE), add = TRUE)
  boot_ci(df,
          function(d) {
            if (!identical(d, df)) file.create(file.path(pid_dir, Sys.getpid()))
            Sys.sleep(0.05)
            1
          },
          B = 40,
          conf.level = 0.5)
  length(list.files(pid_dir))
}

# Runs boot_ci_regression() on a large dataset (parallel branch) and returns
# the number of cores it registered. registerDoParallel() is replaced by a
# stand-in that records its cores and runs the loop serially, because the
# regression has no metric function to report which worker ran it.
n_cores_registered_by_regression <- function(df) {
  registered <- NULL
  testthat::local_mocked_bindings(
    registerDoParallel = function(cl, cores = NULL, ...) {
      registered <<- cores
      foreach::registerDoSEQ()
    },
    .package = "doParallel"
  )
  boot_ci_regression(df, "y ~ x", B = 4, conf.level = 0.5)
  registered
}

# A logistic-regression dataset with a weak predictor, whose Bootstrap
# samples are not separated
make_overlapping_data <- function() {
  set.seed(3)
  x <- rnorm(300)
  data.frame(x = x, y = rbinom(300, 1, plogis(0.5 * x)))
}

# Replaces fastLogisticRegressionWrap::fast_logistic_regression() for the
# calling test with a version whose real fit is then changed by alter_fit(fit, y)
local_altered_logistic_fit <- function(alter_fit, env = parent.frame()) {
  real_fit <- fastLogisticRegressionWrap::fast_logistic_regression
  testthat::local_mocked_bindings(
    fast_logistic_regression = function(Xmm, ybin, ...) {
      alter_fit(real_fit(Xmm, ybin, ...), ybin)
    },
    .package = "fastLogisticRegressionWrap",
    .env = env
  )
}
