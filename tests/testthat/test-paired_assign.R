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
