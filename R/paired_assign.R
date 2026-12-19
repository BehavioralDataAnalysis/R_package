#' Create a stratified assignment, or pair matching
#'
#' @param df data to use
#' @param id column(s) used for identification
#' @param n.groups number of groups
#' @return the original data frame, with an added column for group assignment
#' @examples
#' df1 <- data.frame(
#' id = 1:6,
#' x = c(1, 1.5, 5, 5.5, 10, 10.5),
#' y = c(1, 1.5, 5, 5.5, 10, 10.5))
#' paired_assign(df1, 'id')
#' @export

paired_assign <- function(df, id, n.groups = 2, matching.vars = NULL){

  for(col in c("grp", "matched.set")){
    if(col %in% colnames(df)) stop("the data already has a column named ", col)
  }

  sets <- form_matched_sets(df = df, id = id, n.groups = n.groups,
                            matching.vars = matching.vars)
  complete <- sets$complete
  leftovers <- sets$leftovers
  groups <- 0:(n.groups - 1)

  grp <- integer(nrow(df))
  matched.set <- integer(nrow(df))

  # Each complete matched set gets every experimental group once, in random order
  for(s in seq_len(nrow(complete))){
    grp[complete[s, ]] <- sample(groups)
    matched.set[complete[s, ]] <- s
  }

  # The incomplete matched set gets distinct experimental groups, drawn at random
  if(length(leftovers) > 0){
    grp[leftovers] <- sample(groups, length(leftovers))
    matched.set[leftovers] <- nrow(complete) + 1L
  }

  df$grp <- grp
  df$matched.set <- matched.set
  df
}
