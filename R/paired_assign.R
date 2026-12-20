#' Stratified randomization
#'
#' Randomly assigns subjects to experimental groups after grouping similar
#' subjects into matched sets, so that the experimental groups are balanced on
#' the matching variables. Each matched set holds as many subjects as there
#' are experimental groups, and each of its subjects gets a different
#' experimental group, at random. With two experimental groups, the matched
#' sets are pairs.
#'
#' @param df a data frame (or tibble) with one row per subject.
#' @param id the name of a single column identifying each subject; its values
#'   must be unique and not `NA`.
#' @param n.groups the number of experimental groups, a whole number of at
#'   least 2 and no more than the number of subjects.
#' @param matching.vars the names of the columns to use as matching variables.
#'   `NULL`, the default, uses every column except `id`.
#'
#' @return `df`, with the same class, columns and row order, plus two integer
#'   columns:
#'   * `grp`: the experimental group, from 0 to `n.groups - 1`;
#'   * `matched.set`: the matched set, numbered 1, 2, ... in the order the
#'     sets are formed, so any incomplete matched set comes last.
#'
#' @details
#' **Matching variables.** Numeric (double or integer) matching variables are
#' scaled to lie between 0 and 1. Factor, character and logical matching
#' variables are categorical: each is turned into indicator (0/1) columns, one
#' per level.
#' Any other type, such as a date, is an error. Matching variables and `id`
#' can't hold `NA` values; other columns can, and are returned unchanged.
#'
#' **Matching.** Subjects are matched greedily on the Euclidean distance
#' between their matching variables, in the data's row order: the first
#' subject not yet in a matched set is grouped with its `n.groups - 1` nearest
#' subjects still available, and so on. Ties go to the earlier row. The
#' matched sets therefore depend on the row order, not on the random seed;
#' only the assignment of experimental groups within each set is random.
#'
#' **Incomplete matched set.** When the number of subjects isn't a multiple of
#' `n.groups`, the subjects left over (fewer than `n.groups`) form one
#' incomplete matched set. Each of them gets a different experimental group,
#' drawn at random, so the sizes of the experimental groups differ by at most
#' one. No subject is dropped.
#'
#' @examples
#' df1 <- data.frame(
#'   id = 1:7,
#'   x = c(1, 1.5, 5, 5.5, 10, 10.5, 20),
#'   y = c(1, 1.5, 5, 5.5, 10, 10.5, 20))
#' set.seed(1)
#' paired_assign(df1, 'id')
#'
#' # Three experimental groups, matching on x only
#' paired_assign(df1, 'id', n.groups = 3, matching.vars = 'x')
#' @md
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
