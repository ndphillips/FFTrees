# 17: Utilities
# 2026 12 05
# ----------

context("Verify utility and helper functions")


# Goal: Verify pure helper functions (combinatorics, data helpers, and small
# exported utilities) against known inputs and outputs.


# - Create objects (for testing): ----------

x_train <- FFTrees(diagnosis ~ .,
                   data = heartdisease,
                   quiet = TRUE)


# - enable_wacc(): ----------


test_that("enable_wacc() is FALSE only near sens.w = .50", {

  testthat::expect_false(enable_wacc(0.50))
  testthat::expect_false(enable_wacc(0.50005))  # within epsilon of .50
  testthat::expect_true(enable_wacc(0.501))
  testthat::expect_true(enable_wacc(0.70))
  testthat::expect_true(enable_wacc(0.00))

})


# - Combinatorics: ----------


test_that("all_permutations() returns all orderings of a set", {

  p <- all_permutations(1:3)

  testthat::expect_true(is.matrix(p))
  testthat::expect_equal(nrow(p), 6)  # 3! = 6
  testthat::expect_equal(ncol(p), 3)
  testthat::expect_true(all(apply(p, 1, function(row) setequal(row, 1:3))))

  # Single element:
  testthat::expect_equal(all_permutations("a"), "a")

})


test_that("all_combinations() returns combinations of a given length", {

  testthat::expect_equal(all_combinations(1:4, length = 2), t(utils::combn(1:4, 2)))

  # Length exceeding length(x) is reduced (with a message):
  testthat::expect_message(all_combinations(1:3, length = 88), "must not exceed")
  testthat::expect_setequal(as.vector(suppressMessages(all_combinations(1:3, length = 88))), 1:3)

  # NA input:
  testthat::expect_true(is.na(all_combinations(NA, length = 1)))

})


test_that("all_subsets() returns all subsets of a set", {

  testthat::expect_type(all_subsets(c("a", "b", "c")), "list")
  testthat::expect_equal(length(all_subsets(c("a", "b", "c"))), 7)                   # 3 + 3 + 1
  testthat::expect_equal(length(all_subsets(c("a", "b", "c"), include_x = FALSE)), 6) # 3 + 3

  # Single element:
  testthat::expect_equal(all_subsets("a"), "a")

})


# - get_exit_word(): ----------


test_that("get_exit_word() distinguishes test vs. train data", {

  testthat::expect_equal(get_exit_word("test"),  "Predict")
  testthat::expect_equal(get_exit_word("train"), "Decide")

})


# - get_best_tree() and get_fft_df(): ----------


test_that("get_best_tree() returns a valid tree identifier", {

  bt_bacc <- get_best_tree(x_train, data = "train", goal = "bacc")
  bt_acc  <- get_best_tree(x_train, data = "train", goal = "acc")

  testthat::expect_true(bt_bacc %in% 1:x_train$trees$n)
  testthat::expect_true(bt_acc  %in% 1:x_train$trees$n)
  testthat::expect_equal(bt_bacc, x_train$trees$best$train)

})


test_that("get_fft_df() returns the tree definitions as a data frame", {

  defs <- get_fft_df(x_train)

  testthat::expect_s3_class(defs, "data.frame")
  testthat::expect_equal(nrow(defs), x_train$trees$n)
  testthat::expect_true(all(c("tree", "nodes", "cues", "directions", "thresholds", "exits") %in% names(defs)))

})


# - describe_data(): ----------


test_that("describe_data() summarizes a dataset correctly", {

  dd <- describe_data(heartdisease,
                      data_name = "heart",
                      criterion_name = "diagnosis",
                      baseline_value = TRUE)

  testthat::expect_s3_class(dd, "data.frame")
  testthat::expect_equal(dd$Name, "heart")
  testthat::expect_equal(dd$Criterion, "diagnosis")
  testthat::expect_equal(dd$Cases_n, nrow(heartdisease))
  testthat::expect_equal(dd$Predictors_n, ncol(heartdisease) - 1)
  testthat::expect_equal(dd$NAs_n, 0)
  testthat::expect_equal(dd$Baseline_pct, mean(heartdisease$diagnosis == TRUE) * 100)

})


# - replace_values() and replace_NA_*(): ----------


test_that("replace_values() replaces the requested amount of values", {

  df <- data.frame(y = letters[1:10], v = 1:10, stringsAsFactors = FALSE)

  # amount = 1 (i.e., 100%): all values replaced:
  testthat::expect_true(all(is.na(replace_values(df, cols = "v", amount = 1)$v)))

  # amount = 0: no values replaced:
  testthat::expect_equal(sum(is.na(replace_values(df, cols = "v", amount = 0)$v)), 0)

  # amount = 5 (a count > 1): exactly 5 values replaced:
  set.seed(1)
  testthat::expect_equal(sum(is.na(replace_values(df, cols = "v", amount = 5)$v)), 5)

})


test_that("replace_values() errors on invalid columns or mismatched lengths", {

  df <- data.frame(y = letters[1:10], v = 1:10, stringsAsFactors = FALSE)

  testthat::expect_error(replace_values(df, cols = "nope", amount = 1), "present in the data")
  testthat::expect_error(replace_values(df, cols = c("v", "y"), amount = 1), "match")

})


test_that("replace_NA_vec() / replace_NA_num() replace NAs in numeric data by the mean", {

  # Vector: NA replaced by mean of non-NA values (= 4.75):
  testthat::expect_equal(replace_NA_vec(c(4, 2, NA, 9, 4)), c(4, 2, 4.75, 9, 4))

  # Non-numeric vector errors:
  testthat::expect_error(replace_NA_vec(c("a", "b")), "Cannot handle")

  # Data frame: only numeric columns are filled, others are left unchanged:
  df  <- data.frame(a = letters[1:5], x = c(4, 2, NA, 9, 4), stringsAsFactors = FALSE)
  res <- replace_NA_num(df)

  testthat::expect_equal(res$x[3], 4.75)
  testthat::expect_equal(res$a, letters[1:5])

})


# ----------
# eof.
