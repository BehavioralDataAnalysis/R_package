test_that("boot_ci_regression returns the right value when passed a logistic regression formula
          to apply to the starwars dataset", {
  set.seed(1)
  df <- starwars |> select(gender, mass, height) |>
    na.omit() |>
    mutate(gender = factor(gender, levels = c("masculine", "feminine"), labels = c(1, 0)))
  # a few Bootstrap samples of this small dataset are completely separated (see #25)
  CI <- suppress_separation_warning(boot_ci_regression(df,
                "gender~mass+height",
                conf.level = 0.1))
  expect_lt(abs(CI['mass','lower_bound'] - 0.145), 0.04)
  expect_lt(abs(CI['mass','upper_bound'] - 0.145), 0.04)
})

make_formula_data <- function() {
  set.seed(5)
  d <- data.frame(x = rnorm(300), z = rnorm(300))
  d$y <- 1 + 2 * d$x - d$z + 3 * d$x * d$z + rnorm(300)
  d
}

expect_brackets <- function(CI, est) {
  expect_true(all(CI[, "lower_bound"] <= est & est <= CI[, "upper_bound"]))
}

test_that("boot_ci_regression() fits the interaction in 'y ~ x * z'", {
  d <- make_formula_data()
  set.seed(1)
  CI <- boot_ci_regression(d, "y ~ x * z", B = 100)
  expect_identical(rownames(CI), c("(Intercept)", "x", "z", "x:z"))
  expect_brackets(CI, unname(coef(lm(y ~ x * z, d))))
})

test_that("boot_ci_regression() reads 'y~x*z' like 'y ~ x * z'", {
  d <- make_formula_data()
  set.seed(1)
  CI1 <- boot_ci_regression(d, "y~x*z", B = 100)
  set.seed(1)
  CI2 <- boot_ci_regression(d, "y ~ x * z", B = 100)
  expect_equal(CI1, CI2)
})

test_that("boot_ci_regression() fits only the interaction for 'y ~ x:z'", {
  d <- make_formula_data()
  set.seed(1)
  CI <- boot_ci_regression(d, "y ~ x:z", B = 100)
  expect_identical(rownames(CI), c("(Intercept)", "x:z"))
  expect_brackets(CI, unname(coef(lm(y ~ x:z, d))))
})

test_that("boot_ci_regression() accepts 'y ~ .' with spaces", {
  d <- make_formula_data()
  set.seed(1)
  CI <- boot_ci_regression(d, "y ~ .", B = 100)
  expect_identical(rownames(CI), c("(Intercept)", "x", "z"))
})

test_that("boot_ci_regression() honours a removed intercept", {
  d <- make_formula_data()
  for (f in c("y ~ x - 1", "y ~ 0 + x")) {
    set.seed(1)
    CI <- boot_ci_regression(d, f, B = 100)
    expect_identical(rownames(CI), "x")
    expect_brackets(CI, unname(coef(lm(y ~ x - 1, d))))
  }
})

test_that("boot_ci_regression() evaluates transformations in the formula", {
  d <- make_formula_data()
  set.seed(1)
  CI <- boot_ci_regression(d, "y ~ log(abs(x)) + I(x^2)", B = 100)
  expect_identical(rownames(CI), c("(Intercept)", "log(abs(x))", "I(x^2)"))
  expect_brackets(CI, unname(coef(lm(y ~ log(abs(x)) + I(x^2), d))))
})

test_that("boot_ci_regression() supports '.' combined with - and +", {
  d <- make_formula_data()
  d$g <- rep(c("a", "b", "c"), length.out = 300)
  set.seed(1)
  CI <- boot_ci_regression(d, "y ~ . - g", B = 100)
  expect_identical(rownames(CI), c("(Intercept)", "x", "z"))
  set.seed(1)
  CI <- boot_ci_regression(d[c("x", "z", "y")], "y ~ . + I(x^2)", B = 100)
  expect_identical(rownames(CI), c("(Intercept)", "x", "z", "I(x^2)"))
  set.seed(1)
  CI <- boot_ci_regression(d, "y ~ x + g", B = 100)
  expect_identical(rownames(CI), c("(Intercept)", "x", "gb", "gc"))
})

test_that("boot_ci() passes a formula string's structure through", {
  d <- make_formula_data()
  set.seed(1)
  CI <- boot_ci(d, "y ~ x * z", B = 100)
  expect_identical(rownames(CI), c("(Intercept)", "x", "z", "x:z"))
})

test_that("boot_ci_regression() errors on a predictor missing from the data", {
  d <- make_formula_data()
  expect_error(boot_ci_regression(d, "y ~ x + w", B = 100))
})

test_that("boot_ci_regression() fits a logistic regression with an interaction", {
  set.seed(2)
  d <- data.frame(x = rnorm(500), z = rnorm(500))
  d$y <- rbinom(500, 1, plogis(0.5 + d$x - d$z + 0.8 * d$x * d$z))
  CI <- boot_ci_regression(d, "y ~ x * z", B = 100)
  expect_identical(rownames(CI), c("(Intercept)", "x", "z", "x:z"))
  expect_brackets(CI, unname(coef(glm(y ~ x * z, binomial, d))))
})

test_that("boot_ci_regression() names a 2-level factor's row after the non-reference level", {
  set.seed(5)
  d <- data.frame(x = rnorm(300), g2 = sample(c("a", "b"), 300, TRUE))
  d$y <- 1 + 2 * d$x + (d$g2 == "b") * 0.5 + rnorm(300)
  set.seed(1)
  CI <- boot_ci_regression(d, "y ~ x + g2", B = 100)
  expect_identical(rownames(CI), c("(Intercept)", "x", "g2b"))
})

test_that("boot_ci_regression() names logistic rows for a 3-level factor like the linear ones", {
  set.seed(5)
  d <- data.frame(x = rnorm(300), g = sample(c("a", "b", "c"), 300, TRUE))
  d$z <- as.integer(d$x + (d$g == "b") + rnorm(300) > 0.5)
  set.seed(1)
  CI <- boot_ci_regression(d, "z ~ x + g", B = 100)
  expect_identical(rownames(CI), c("(Intercept)", "x", "gb", "gc"))
})

test_that("boot_ci_regression() names the accepted codings when a binary outcome is coded 1/2", {
  set.seed(1)
  d <- data.frame(y = sample(c(1, 2), 50, TRUE), x = rnorm(50))
  expect_error(boot_ci_regression(d, "y ~ x", B = 100), "not coded 1/0")
})

test_that("boot_ci_regression() names the accepted codings when a binary outcome is coded \"yes\"/\"no\"", {
  set.seed(1)
  d <- data.frame(y = sample(c("yes", "no"), 50, TRUE), x = rnorm(50))
  expect_error(boot_ci_regression(d, "y ~ x", B = 100), "not coded 1/0")
})

test_that("boot_ci_regression() names the accepted codings when a binary outcome is a factor with other labels", {
  set.seed(1)
  d <- data.frame(y = factor(sample(c("low", "high"), 50, TRUE)), x = rnorm(50))
  expect_error(boot_ci_regression(d, "y ~ x", B = 100), "not coded 1/0")
})

test_that("boot_ci_regression() names the accepted codings when a binary outcome mixes \"1\" and \"TRUE\"", {
  set.seed(1)
  d <- data.frame(y = sample(c("1", "TRUE"), 50, TRUE), x = rnorm(50))
  expect_error(boot_ci_regression(d, "y ~ x", B = 100), "not coded 1/0")
})

test_that("boot_ci_regression() names the accepted codings when a binary outcome mixes \"Y\" and \"0\"", {
  set.seed(1)
  d <- data.frame(y = sample(c("Y", "0"), 50, TRUE), x = rnorm(50))
  expect_error(boot_ci_regression(d, "y ~ x", B = 100), "not coded 1/0")
})

test_that("boot_ci_regression() accepts a binary outcome coded \"Y\"/\"N\"", {
  set.seed(1)
  d <- data.frame(y = sample(c("Y", "N"), 50, TRUE), x = rnorm(50))
  expect_no_error(boot_ci_regression(d, "y ~ x", B = 100))
})

# boot_ci_regression() is exported, so it validates B and conf.level itself,
# with the same messages as boot_ci()

test_that("boot_ci_regression() errors on data that is not a data frame", {
  expect_error(boot_ci_regression(list(y = 1:5, x = 1:5), "y ~ x"),
               "please provide data in  a data.frame or similar format")
})

test_that("boot_ci_regression() errors on an empty data frame", {
  d <- make_direct_data()
  expect_error(boot_ci_regression(d[0, ], "y ~ x"), "the data provided is empty")
})

test_that("boot_ci_regression() errors on a negative number of Bootstrap simulations", {
  expect_error(boot_ci_regression(make_direct_data(), "y ~ x", B = -10),
               "the value provided for the number of Bootstrap simulations is negative")
})

test_that("boot_ci_regression() errors on a negative confidence level", {
  expect_error(boot_ci_regression(make_direct_data(), "y ~ x", conf.level = -0.1),
               "the value provided for the confidence level is negative")
})

test_that("boot_ci_regression() errors on a confidence level above 1", {
  expect_error(boot_ci_regression(make_direct_data(), "y ~ x", conf.level = 2),
               "the value provided for the confidence level is above 1")
})

test_that("boot_ci_regression() errors when B is too small for the confidence level", {
  expect_error(boot_ci_regression(make_direct_data(), "y ~ x", B = 10, conf.level = 0.95),
               "the number of Bootstrap simulations is too small in relation to the confidence level")
})

test_that("boot_ci_regression() warns that all 200 Bootstrap samples are completely separated when the data are", {
  # x splits the 0s from the 1s, so every Bootstrap sample is separated too
  d <- data.frame(x = 1:20, y = as.numeric(1:20 > 10))
  set.seed(1)
  expect_warning(boot_ci_regression(d, "y ~ x", B = 200),
                 "^200 of 200 Bootstrap samples were completely separated")
})

test_that("boot_ci_regression() does not warn when no logistic Bootstrap sample is separated", {
  d <- make_overlapping_data()
  set.seed(1)
  expect_no_warning(boot_ci_regression(d, "y ~ x", B = 100))
})

test_that("boot_ci_regression() counts Bootstrap samples whose logistic fit did not converge", {
  # fast_logistic_regression() reports convergence even on separated data,
  # so a stand-in marks every fit as not converged
  local_altered_logistic_fit(function(fit, y) {
    fit$converged <- FALSE
    fit
  })
  d <- make_overlapping_data()
  set.seed(1)
  expect_warning(boot_ci_regression(d, "y ~ x", B = 100),
                 "^100 of 100 Bootstrap samples were completely separated or did not converge")
})

test_that("boot_ci_regression() does not count a subject with fitted probability exactly 0.5 as correctly classified", {
  # Every 1 is fitted at 0.9 and every 0 at exactly 0.5: the 0s sit on the
  # boundary, so no Bootstrap sample is classified perfectly
  local_altered_logistic_fit(function(fit, y) {
    fit$fitted.values <- ifelse(y == 1, 0.9, 0.5)
    fit
  })
  d <- make_overlapping_data()
  set.seed(1)
  expect_no_warning(boot_ci_regression(d, "y ~ x", B = 100))
})

test_that("boot_ci_regression() still returns an interval when some logistic Bootstrap samples are separated", {
  d <- make_separable_data()
  set.seed(1)
  CI <- suppress_separation_warning(boot_ci_regression(d, "y ~ x", B = 200))
  expect_identical(rownames(CI), c("(Intercept)", "x"))
  expect_true(all(is.finite(CI)))
})

test_that("boot_ci_regression() registers 2 cores in the parallel branch when mc.cores is unset", {
  skip_on_cran()
  old <- options(mc.cores = NULL)
  on.exit(options(old), add = TRUE)
  expect_equal(n_cores_registered_by_regression(df_large_num), 2)
})

test_that("boot_ci_regression() registers 1 core in the parallel branch when options(mc.cores = 1)", {
  skip_on_cran()
  old <- options(mc.cores = 1)
  on.exit(options(old), add = TRUE)
  expect_equal(n_cores_registered_by_regression(df_large_num), 1)
})
