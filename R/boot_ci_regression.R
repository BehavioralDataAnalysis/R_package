#' Creates a Bootstrap confidence interval for the output of a linear or logistic regression,
#' directly solving matrix cross-product or using fastLogisticRegressionWrap
#'
#' @param df data to use
#' @param formula regression formula to run on the data. If the dependent variable has exactly two distinct values, a logistic regression is run and the values must be coded 1/0, TRUE/FALSE, "1"/"0", "TRUE"/"FALSE" or "Y"/"N"; otherwise the function stops with an error
#' @param B number of Bootstrap sampling iterations to run
#' @param conf.level confidence interval percentage to use
#' @param cores the number of cores to use for parallel processing; defaults to \code{getOption("mc.cores", 2L)}, i.e. 2 unless the \code{mc.cores} option is set
#' @details For a logistic regression, a Bootstrap sample is completely separated when the fitted model classifies every subject correctly: the maximum likelihood estimate then does not exist and the coefficients are arbitrary. A Bootstrap sample whose fit did not converge is treated the same way. Such Bootstrap samples are kept in the interval, and the function warns with their number. Quasi-complete separation, where the predictors split the 0s from the 1s except for subjects that sit exactly on the boundary, is not detected, although its coefficients are just as arbitrary.
#' @return a matrix where each row contains the lower and upper bounds of the confidence interval for the corresponding regression coefficient
#' @import doParallel foreach dplyr parallel stringr fastLogisticRegressionWrap
#' @export

boot_ci_regression <- function(df, formula, B = 100, conf.level = 0.90, cores = getOption("mc.cores", 2L)){

  #Validating the inputs
  check_bootstrap_inputs(df, B, conf.level)
  if(!is.character(formula)) stop("boot_ci_regression was not passed a regression formula")
  offset = round(B * (1 - conf.level) / 2)

  # Parsing the formula and extracting the dependent variable name
  formula_obj <- stats::as.formula(formula)
  y_name <- all.vars(formula_obj)[1]
  if(!(y_name %in% colnames(df))) stop("the dependent variable in the formula doesn't appear in the data")

  # Evaluating the formula on the data, keeping only the variables it uses
  model_frame <- stats::model.frame(formula_obj, data = as.data.frame(df),
                                    na.action = stats::na.pass)

  # Controlling for NA values in the variables that will be used
  if(any(is.na(model_frame))) stop("the data provided contains NA values, please remove them first")

  y <- stats::model.response(model_frame)

  # Counting the number of distinct values of the dependent variable to determine the type of regression
  if(length(unique(y)) == 2) {regression_type <- "logistic"} else {regression_type <- "linear"}

 if(regression_type == "logistic"){
   # Converting y variable to account for its binary status and representation:
   # its two values must be one of the accepted pairs, not a mix of two codings
   y_values <- sort(unique(as.character(y)))
   accepted_pairs <- list(c("0", "1"), c("FALSE", "TRUE"), c("N", "Y"))
   if(!any(vapply(accepted_pairs, identical, logical(1), y_values))) stop("the dependent variable has two distinct values but they are not coded 1/0, TRUE/FALSE, \"1\"/\"0\", \"TRUE\"/\"FALSE\" or \"Y\"/\"N\"")
   y <- as.numeric(as.character(y) %in% c("1", "TRUE", "Y"))

   ## Creating the inner function to Bootstrap
   boot_fun <- function(X, y){
     # Bootstrapping the data
     indices <- sample(Nrow, replace = TRUE)
     y <- y[indices]
     X <- X[indices, , drop = FALSE]

     # Applying the logistic regression
     fast_model <- fastLogisticRegressionWrap::fast_logistic_regression(X, y)
     coeffs <- sapply(fast_model$coefficients, function(n) signif(n, 3))
     # A Bootstrap sample is completely separated when the fitted model classifies
     # every subject correctly (a fitted probability of exactly 0.5 classifies
     # no one): the coefficients are then arbitrary, as the maximum likelihood
     # estimate does not exist. A fit that did not converge is just as
     # unreliable. Either is reported as an extra last value.
     p <- fast_model$fitted.values
     separated <- all((p > 0.5 & y == 1) | (p < 0.5 & y == 0))
     unreliable <- separated || !fast_model$converged
     return(c(coeffs, unreliable))
   }
 } else if(regression_type == "linear"){

   ## Creating the inner function to Bootstrap
   boot_fun <- function(X, y){
     # Bootstrapping the data
     indices <- sample(Nrow, replace = TRUE)
     y <- y[indices]
     X <- X[indices, , drop = FALSE]
     coeffs <- as.vector(solve( crossprod(X), crossprod(X, y) ))
     return(coeffs)
   }
 }

  # Encoding the data according to the model matrix
  X <- stats::model.matrix(attr(model_frame, "terms"), data = model_frame)
  Nrow <- nrow(X)

  ## Branching the Bootstrap execution depending on the data size

  if(Nrow <= 5e5){ boot_mat <- replicate(B, boot_fun(X, y)) } # Using replicate() for small data size
  else {

    # Validating dependencies
    if (!requireNamespace("doParallel", quietly = TRUE)) {
      stop("Package \"doParallel\" must be installed to use this function.", call. = FALSE)}

    N_coeffs = ncol(X)

    # Initializing the cluster
    doParallel::registerDoParallel(cores = cores)
    boot_mat <- matrix(data = NA, nrow = N_coeffs, ncol = B)

    boot_mat <- foreach::foreach(i=1:B,
                                 .combine='cbind',
                                 .packages = c("dplyr"),
                                 .inorder = FALSE) %dopar% {
                                   boot_fun(X, y)
                                 }
    doParallel::stopImplicitCluster()
  }

  # Extracting the CI bounds from the Bootstrapped analyses
  boot_mat <- matrix(boot_mat, ncol = B) # replicate() drops the matrix shape for a single coefficient
  if(regression_type == "logistic"){
    n_unreliable <- sum(boot_mat[ncol(X) + 1, ])
    boot_mat <- boot_mat[seq_len(ncol(X)), , drop = FALSE]
    if(n_unreliable > 0) warning(n_unreliable, " of ", B, " Bootstrap samples were completely separated or did not converge, so the logistic regression coefficients in the interval are unreliable")
  }
  ordered_boot_mat <- apply(boot_mat, 1, sort, decreasing = FALSE)
  lower_bound <- ordered_boot_mat[offset,]
  upper_bound <- ordered_boot_mat[B+1-offset,]
  CI <- cbind(lower_bound, upper_bound)
  rownames(CI) <- colnames(X)

  ## TODO: calculate and return Achieved Significance Level here

  return(CI)
}
