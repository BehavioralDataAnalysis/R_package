# Validates the data, number of Bootstrap simulations and confidence level
# shared by boot_ci() and boot_ci_regression(), so both entry points give the
# same errors. Returns NULL invisibly.
check_bootstrap_inputs <- function(df, B, conf.level){
  if(length(intersect(class(df), c("tbl_df", "tbl", "data.frame")))==0) stop("please provide data in  a data.frame or similar format")
  if(nrow(df) == 0) stop("the data provided is empty")
  if(B <= 0) stop("the value provided for the number of Bootstrap simulations is negative")
  if(conf.level <= 0) stop("the value provided for the confidence level is negative")
  if(conf.level > 1) stop("the value provided for the confidence level is above 1")
  if(B * (1 - conf.level) / 2 < 1) stop("the number of Bootstrap simulations is too small in relation to the confidence level")
  invisible(NULL)
}
