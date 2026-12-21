# Forms the complete matched sets of stratified randomization and returns them
# as a matrix of id values, one row per matched set and n.groups columns, in
# the order the sets are formed. The incomplete matched set isn't returned.
# Internal: users call paired_assign().
#' @import dplyr
#' @importFrom methods is
#' @noRd
pair <- function(df, id, n.groups = 2){

  sets <- form_matched_sets(df = df, id = id, n.groups = n.groups)$complete

  # Map the row indices to the values of the id column
  id_vec <- df[[id]]
  matrix(id_vec[sets], ncol = n.groups)
}

##### Auxiliary functions #####

# Greedy nearest-neighbour matching in row order. Returns the row indices of
# the complete matched sets (a matrix with one row per set, in the order the
# sets were formed) and of the leftover subjects (the incomplete matched set).
form_matched_sets <- function(df, id, n.groups, matching.vars = NULL){

  # Running checks and getting distance matrix from auxiliary function
  d_mat <- checks_and_preps_dmat(df = df, id = id, n.groups = n.groups,
                                 matching.vars = matching.vars)

  # Setting parameters for the matching
  N <- nrow(df)
  pairs_mat_lim <- floor(N/n.groups)
  nb_matches_needed <- n.groups - 1 # Number of matches we want to find for each row

  available <- 1:N
  pairs_mat <- matrix(integer(), nrow = pairs_mat_lim, ncol = n.groups)
  nb_pairs <- 0L

  # Apply argpartsort to each column of d_mat until enough matches have been found
  for(c in 1:N){ # Iterating through the columns
    if(!(c %in% available)) { next } # Going to next iteration of the loop if the subject c is not available anymore
    if(length(available) < n.groups) { break } # Exiting the loop if we have gone through enough of the data
    for(search_lim in nb_matches_needed:N){
      # argpartsort() uses order(), which is stable: each extra search_lim adds
      # exactly one candidate, so the number of available matches grows by at
      # most one per step and stops at nb_matches_needed. Ties go to the
      # earlier row.
      closest_candidates <- argpartsort(d_mat[,c], search_lim)
      matches <- intersect(available, closest_candidates)
      if(length(matches) == nb_matches_needed){
        pair <- append(matches, c) # Adding the subject c to its matches to form a pair
        nb_pairs <- nb_pairs + 1
        pairs_mat[nb_pairs,] <- pair
        available <- setdiff(available, pair)
        break
      }
      # Otherwise, redo the loop for search_lim += 1
    }
  }

  list(complete = pairs_mat, leftovers = available)
}

checks_and_preps_dmat <- function(df, id, n.groups, matching.vars = NULL){

  N <- nrow(df)

  # Early input validation
  if(N == 0 | ncol(df) == 0) stop("the data provided is empty")

  # The id: a single column with unique, non-missing values
  if(!is.character(id) || length(id) != 1) stop("id must be the name of a single column")
  if(!(id %in% colnames(df))) stop("the id string doesn't match any column name")
  if(anyNA(df[[id]])) stop("the id column has NA values")
  if(anyDuplicated(df[[id]]) > 0) stop("the id column has duplicated values")

  # The number of experimental groups
  if(!is.numeric(n.groups) || length(n.groups) != 1 || is.na(n.groups) ||
     n.groups < 2 || n.groups != round(n.groups)) {
    stop("n.groups must be a whole number of at least 2")
  }
  if(N < n.groups) stop("the data has fewer rows than n.groups")

  # The matching variables: every column but the id, unless named
  if(is.null(matching.vars)){
    matching.vars <- setdiff(colnames(df), id)
  } else {
    if(length(matching.vars) == 0) stop("matching.vars is empty")
    if(id %in% matching.vars) stop("matching.vars can't include the id column")
    missing_vars <- setdiff(matching.vars, colnames(df))
    if(length(missing_vars) > 0) stop("matching.vars names columns that don't exist: ", paste(missing_vars, collapse = ", "))
  }
  if(length(matching.vars) == 0) stop("the data has no matching variables besides the id")
  matching_vars <- df[, matching.vars, drop = FALSE]

  supported <- vapply(matching_vars, function(x) is.numeric(x) | is.factor(x) | is.character(x) | is.logical(x), logical(1))
  if(!all(supported)) stop("matching variables must be numeric, factor, character or logical: ", paste(matching.vars[!supported], collapse = ", "))

  if(anyNA(matching_vars)) stop("please address NA values in the matching variables before using this function")

  num_cols <- vapply(matching_vars, is.numeric, logical(1))
  cat_cols <- !num_cols

  # Numeric matching variables (double or integer) are scaled to [0, 1]
  features <- matrix(numeric(0), nrow = N, ncol = 0)
  if(any(num_cols)){
    num_vars <- lapply(as.list(matching_vars)[num_cols], scales::rescale)
    features <- cbind(features, do.call(cbind, num_vars))
  }

  # Categorical matching variables get one indicator column per level, each
  # variable in the same way, whatever its position or its number of levels
  if(any(cat_cols)){
    indicators <- lapply(as.list(matching_vars)[cat_cols], function(v){
      v <- as.factor(v)
      outer(as.integer(v), seq_along(levels(v)), "==") * 1
    })
    features <- cbind(features, do.call(cbind, indicators))
  }

  #Calculating distance matrix
  d_mat <- as.matrix(stats::dist(features, method = 'euclidean', diag = TRUE, upper = TRUE))
  # A subject can't be its own match, however large the other distances are
  diag(d_mat) <- Inf

  return(d_mat)
}




# Returns the indices of the n smallest values in a vector (a vector of
# integers), or in each column of a matrix (a matrix). Internal.
argpartsort <- function(dat, n){


  # Input validation
  if(!is.integer(n) & n != as.integer(n)) stop("the number of values to return is not an integer")
  if(n <= 0) stop("the number of values to return is not strictly positive")

  if(is(dat, 'vector')){
    # Returns the indices of the n smallest values
    return(order(dat)[1:n])
  } else if(is(dat, 'matrix')) {
    # Returns the indices of the n smallest values for each column
    ordered_mat <- apply(dat, 2, function(x) order(x)[1:n])
    return(ordered_mat)
  } else stop("the data passed must be in vector or matrix format")
}
