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
# the number of distinct worker processes that evaluated the function
n_workers_used <- function(df) {
  pid_dir <- tempfile()
  dir.create(pid_dir)
  on.exit(unlink(pid_dir, recursive = TRUE), add = TRUE)
  boot_ci(df,
          function(d) {
            file.create(file.path(pid_dir, Sys.getpid()))
            Sys.sleep(0.05)
            1
          },
          B = 40,
          conf.level = 0.5)
  length(setdiff(list.files(pid_dir), as.character(Sys.getpid())))
}
