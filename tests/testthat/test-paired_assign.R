test_that("paired assignment works on numeric data", {
  strat_df <- paired_assign(df_num, id = 'id')
  expect_equal(sum(strat_df[1:2, 'grp']), 1)
  expect_equal(sum(strat_df[3:4, 'grp']), 1)
  expect_equal(sum(strat_df[5:6, 'grp']), 1)
})

test_that("paired assignment works when the number of rows isn't divisible by the number of groups", {
  df1 <- data.frame(id = 1:7,
                    x = c(1, 1.5, 5, 5.5, 10, 10.5, 20),
                    y = c(1, 1.5, 5, 5.5, 10, 10.5, 20))
  strat_df <- paired_assign(df1, id = 'id')
  expect_equal(sum(strat_df[1:2, 'grp']), 1)
  expect_equal(sum(strat_df[3:4, 'grp']), 1)
  expect_equal(sum(strat_df[5:6, 'grp']), 1)
})

##### Matched sets and leftover subjects #####

test_that("paired_assign keeps leftover subjects in an incomplete matched set that comes last", {
  df1 <- data.frame(id = 1:7,
                    x = c(1, 1.5, 5, 5.5, 10, 10.5, 20),
                    y = c(1, 1.5, 5, 5.5, 10, 10.5, 20))
  strat_df <- paired_assign(df1, id = 'id')
  expect_equal(strat_df$id, 1:7)
  expect_equal(strat_df$matched.set, c(1L, 1L, 2L, 2L, 3L, 3L, 4L))
  expect_true(strat_df$grp[7] %in% 0:1)
})

test_that("paired_assign returns the input's rows in their original order", {
  df1 <- data.frame(id = 6:1,
                    x = c(1, 1.5, 5, 5.5, 10, 10.5),
                    y = c(1, 1.5, 5, 5.5, 10, 10.5))
  strat_df <- paired_assign(df1, id = 'id')
  expect_equal(strat_df$id, 6:1)
  expect_equal(strat_df$x, df1$x)
  expect_equal(strat_df$matched.set, c(1L, 1L, 2L, 2L, 3L, 3L))
})

test_that("paired_assign returns the input's class and columns, plus grp and matched.set", {
  tbl <- dplyr::tibble(id = 1:6,
                        x = c(1, 1.5, 5, 5.5, 10, 10.5),
                        y = c(1, 1.5, 5, 5.5, 10, 10.5))
  strat_df <- paired_assign(tbl, id = 'id')
  expect_s3_class(strat_df, "tbl_df")
  expect_equal(colnames(strat_df), c("id", "x", "y", "grp", "matched.set"))
  expect_type(strat_df$grp, "integer")
  expect_type(strat_df$matched.set, "integer")
})

##### Matching variables #####

test_that("paired_assign works on a data.frame with a single matching variable", {
  df1 <- data.frame(id = 1:6, x = c(1, 1.5, 5, 5.5, 10, 10.5))
  strat_df <- paired_assign(df1, id = 'id')
  expect_equal(strat_df$matched.set, c(1L, 1L, 2L, 2L, 3L, 3L))
})

test_that("a subject is never matched with itself, however far apart subjects are", {
  # Distance between the two subjects is sqrt(10), more than N + 1 = 3
  df1 <- cbind(id = 1:2, as.data.frame(matrix(rep(c(0, 1), 10), nrow = 2)))
  strat_df <- paired_assign(df1, id = 'id')
  expect_equal(strat_df$id, 1:2)
  expect_equal(strat_df$matched.set, c(1L, 1L))
  expect_setequal(strat_df$grp, 0:1)
})

test_that("integer matching variables are used when no column is a double", {
  df1 <- data.frame(id = 1:6, x = c(1L, 2L, 50L, 51L, 100L, 101L))
  strat_df <- paired_assign(df1, id = 'id')
  expect_equal(strat_df$matched.set, c(1L, 1L, 2L, 2L, 3L, 3L))
})

test_that("integer matching variables are used alongside categorical ones", {
  # On z alone, 1 would match 2; on x and z, 1 matches 5, then 2 matches 4
  df1 <- data.frame(id = 1:6,
                    x = c(1L, 100L, 2L, 101L, 50L, 51L),
                    z = c("a", "a", "b", "b", "a", "b"))
  strat_df <- paired_assign(df1, id = 'id')
  expect_equal(strat_df$matched.set, c(1L, 2L, 3L, 2L, 1L, 3L))
})

test_that("matching.vars limits matching to the columns it names", {
  # On x and y, 1 would match 2; on x alone, 1 matches 3
  df1 <- data.frame(id = 1:4, x = c(1, 10, 1.1, 10.1), y = c(1, 1, 100, 100))
  strat_df <- paired_assign(df1, id = 'id', matching.vars = 'x')
  expect_equal(strat_df$matched.set, c(1L, 2L, 1L, 2L))
  expect_equal(colnames(strat_df), c("id", "x", "y", "grp", "matched.set"))
})

test_that("matching.vars must name existing columns other than id", {
  df1 <- data.frame(id = 1:4, x = c(1, 10, 1.1, 10.1), y = c(1, 1, 100, 100))
  expect_error(paired_assign(df1, 'id', matching.vars = c('x', 'id')),
               "matching.vars can't include the id column")
  expect_error(paired_assign(df1, 'id', matching.vars = c('x', 'w')),
               "matching.vars names columns that don't exist: w")
  expect_error(paired_assign(df1, 'id', matching.vars = character(0)),
               "matching.vars is empty")
})

test_that("every matched set gets distinct experimental groups, complete sets get all of them", {
  df1 <- data.frame(id = 1:8, x = c(1, 1.5, 1.7, 5, 5.5, 5.7, 10, 10.5))
  set.seed(42)
  strat_df <- paired_assign(df1, id = 'id', n.groups = 3)
  expect_equal(strat_df$matched.set, c(1L, 1L, 1L, 2L, 2L, 2L, 3L, 3L))
  for(s in 1:2){
    expect_setequal(strat_df$grp[strat_df$matched.set == s], 0:2)
  }
  incomplete <- strat_df$grp[strat_df$matched.set == 3]
  expect_equal(anyDuplicated(incomplete), 0L)
  expect_true(all(incomplete %in% 0:2))
})

test_that("paired assignment works with character data", {
  strat_df <- paired_assign(df_char, id = 'id')
  expect_equal(sum(strat_df[1:2, 'grp']), 1)
  expect_equal(sum(strat_df[3:4, 'grp']), 1)
  expect_equal(sum(strat_df[5:6, 'grp']), 1)
})

test_that("paired assignment works with character id", {
  df <- data.frame(id = c('a', 'b', 'c', 'd', 'e', 'f'),
                    x = c(1, 1.5, 5, 5.5, 10, 10.5),
                    y = c(1, 1.5, 5, 5.5, 10, 10.5))
  strat_df <- paired_assign(df, id = 'id')
  expect_equal(sum(strat_df[1:2, 'grp']), 1)
  expect_equal(sum(strat_df[3:4, 'grp']), 1)
  expect_equal(sum(strat_df[5:6, 'grp']), 1)
})

### Tests with character/factor id column

test_that("paired assignment works with character id", {
  df <- data.frame(id = c('a', 'b', 'c', 'd', 'e', 'f'),
                    x = c(1, 1.5, 5, 5.5, 10, 10.5),
                    y = c(1, 1.5, 5, 5.5, 10, 10.5))
  strat_df <- paired_assign(df, id = 'id')
  expect_equal(sum(strat_df[1:2, 'grp']), 1)
  expect_equal(sum(strat_df[3:4, 'grp']), 1)
  expect_equal(sum(strat_df[5:6, 'grp']), 1)
})

test_that("paired assignment works with starwars data and 2 groups", {
  N <- 2
  strat_df <- paired_assign(starwars_df, id = 'name')
  expect_equal(n_distinct(strat_df$grp), N)
  expect_equal(nrow(strat_df), nrow(starwars_df))
  group_sizes <- table(strat_df$grp)
  expect_lte(max(group_sizes) - min(group_sizes), 1)
})

test_that("paired assignment works with starwars data and 3 groups", {
  N <- 3
  strat_df <- paired_assign(starwars_df, id = 'name', n.groups = N)
  expect_equal(n_distinct(strat_df$grp), N)
  expect_equal(nrow(strat_df), nrow(starwars_df))
  group_sizes <- table(strat_df$grp)
  expect_lte(max(group_sizes) - min(group_sizes), 1)
})

##### Input validation #####

test_that("id must be a single column with unique, non-missing values", {
  df1 <- data.frame(id = 1:4, id2 = letters[1:4], x = c(1, 10, 1.1, 10.1))
  expect_error(paired_assign(df1, c('id', 'id2')), "id must be the name of a single column")
  expect_error(paired_assign(df1, 'not_an_id'), "the id string doesn't match any column name")
  df1$id <- c(1, 2, 2, 4)
  expect_error(paired_assign(df1, 'id'), "the id column has duplicated values")
  df1$id <- c(1, 2, NA, 4)
  expect_error(paired_assign(df1, 'id'), "the id column has NA values")
})

test_that("n.groups must be a whole number of at least 2, and no more than the number of subjects", {
  df1 <- data.frame(id = 1:4, x = c(1, 10, 1.1, 10.1))
  expect_error(paired_assign(df1, 'id', n.groups = 1), "n.groups must be a whole number of at least 2")
  expect_error(paired_assign(df1, 'id', n.groups = 2.5), "n.groups must be a whole number of at least 2")
  expect_error(paired_assign(df1, 'id', n.groups = 5), "the data has fewer rows than n.groups")
})

test_that("NA values are an error only in the matching variables", {
  df1 <- data.frame(id = 1:4, x = c(1, 10, 1.1, 10.1), note = c("a", NA, NA, "d"))
  strat_df <- paired_assign(df1, 'id', matching.vars = 'x')
  expect_equal(strat_df$note, c("a", NA, NA, "d"))
  expect_error(paired_assign(df1, 'id'), "please address NA values in the matching variables")
})

test_that("logical matching variables are categorical, and categorical-only matching doesn't warn", {
  df1 <- data.frame(id = 1:4, flag = c(TRUE, FALSE, TRUE, FALSE))
  expect_no_warning(strat_df <- paired_assign(df1, 'id'))
  expect_equal(strat_df$matched.set, c(1L, 2L, 1L, 2L))
})

test_that("matching variables of other types are an error naming the column", {
  df1 <- data.frame(id = 1:4, x = c(1, 10, 1.1, 10.1),
                    when = as.Date("2026-01-01") + 0:3)
  expect_error(paired_assign(df1, 'id'),
               "matching variables must be numeric, factor, character or logical: when")
  expect_no_error(paired_assign(df1, 'id', matching.vars = 'x'))
})

test_that("paired_assign won't overwrite existing grp or matched.set columns", {
  df1 <- data.frame(id = 1:4, x = c(1, 10, 1.1, 10.1), grp = 1)
  expect_error(paired_assign(df1, 'id', matching.vars = 'x'),
               "the data already has a column named grp")
  names(df1)[3] <- "matched.set"
  expect_error(paired_assign(df1, 'id', matching.vars = 'x'),
               "the data already has a column named matched.set")
})

test_that("paired_assign gives the same matched sets whatever the order of the categorical matching variables", {
  d <- data.frame(id = 1:4,
                  a = c("k", "k", "m", "k"),
                  b = c("u", "v", "u", "w"))
  expect_identical(paired_assign(d, "id")$matched.set, c(1L, 1L, 2L, 2L))
  expect_identical(paired_assign(d[, c("id", "b", "a")], "id")$matched.set, c(1L, 1L, 2L, 2L))
})

test_that("paired_assign works when a categorical matching variable has a single level", {
  d <- data.frame(id = 1:4, a = "k", b = c("u", "v", "u", "v"))
  with_single <- paired_assign(d, "id")
  without <- paired_assign(d[, c("id", "b")], "id")
  expect_identical(with_single$matched.set, c(1L, 2L, 1L, 2L))
  expect_identical(with_single$matched.set, without$matched.set)
})

test_that("paired_assign gives every level of a categorical matching variable the same weight", {
  # Subjects 2 and 3 both differ from subject 1 on b, and subject 3 is
  # closer on x, so subject 1 is matched with subject 3 (no ties: squared
  # distances 2.01 against 2.25). Weighting a change to b's first level
  # less, as treatment coding does, would match subjects 1 and 2 instead.
  d <- data.frame(id = 1:4,
                  a = c("k", "k", "k", "m"),
                  b = c("v", "u", "w", "u"),
                  x = c(0, 0.5, 0.1, 1))
  expect_identical(paired_assign(d, "id")$matched.set, c(1L, 2L, 1L, 2L))
})

