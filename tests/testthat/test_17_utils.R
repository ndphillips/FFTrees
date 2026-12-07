# 17: Utilities
# 2026 12 05
# ----------

context("Verify utility and helper functions")


# Goal: Verify pure helper functions (combinatorics, data helpers, and small
# exported utilities) against known inputs and outputs.


# - Create objects (for testing): ----------

x_train <- fit_hd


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


# - replace_values(): levels_amount (per-level replacement): ----------


test_that("replace_values() replaces per-level amounts for factor and character columns", {

  df <- data.frame(f = factor(rep(c("a", "b", "c"), times = c(4, 4, 2))),
                   s = rep(c("x", "y"), times = c(6, 4)),
                   v = 1:10,
                   stringsAsFactors = FALSE)
  f0 <- df$f
  s0 <- df$s

  # Factor column: replace 50% of level "a" (2 of 4) and 100% of level "b" (4 of 4):
  r1 <- replace_values(df, cols = "f", amount = 0,
                       levels_amount = list(f = list(a = 0.5, b = 1)))

  testthat::expect_equal(sum(is.na(r1$f[f0 == "a"])), 2)  # 0.5 * 4
  testthat::expect_equal(sum(is.na(r1$f[f0 == "b"])), 4)  # 1.0 * 4
  testthat::expect_equal(sum(is.na(r1$f[f0 == "c"])), 0)  # untouched

  # Character column: replace 50% of level "x" (3 of 6); level "y" untouched:
  r2 <- replace_values(df, cols = "s", amount = 0,
                       levels_amount = list(s = list(x = 0.5)))

  testthat::expect_equal(sum(is.na(r2$s[s0 == "x"])), 3)  # 0.5 * 6
  testthat::expect_equal(sum(is.na(r2$s[s0 == "y"])), 0)  # untouched

})


test_that("replace_values() validates the levels_amount argument", {

  df <- data.frame(f = factor(rep(c("a", "b", "c"), times = c(4, 4, 2))),
                   v = 1:10,
                   stringsAsFactors = FALSE)

  # levels_amount must be a list:
  testthat::expect_error(replace_values(df, cols = "f", amount = 0, levels_amount = 5), "should be a list")

  # names(levels_amount) must correspond to columns:
  testthat::expect_error(replace_values(df, cols = "f", amount = 0, levels_amount = list(nope = list(a = 0.5))), "correspond to a column")

  # each named level must exist in the column:
  testthat::expect_error(replace_values(df, cols = "f", amount = 0, levels_amount = list(f = list(zzz = 0.5))), "present in the corresponding column")

})


# - get_exit_type(): ----------


test_that("get_exit_type() maps diverse inputs to exit types (0, 1, 0.5)", {

  # Case 1 (exit type 0): 0 / FALSE / "noise" / "left":
  testthat::expect_equal(get_exit_type(c(0, FALSE, " Left ", " NOISE ", "both")),   c(0, 0, 0, 0, 0.5))

  # Case 2 (exit type 1): 1 / TRUE / "signal" / "right"; "final" -> 0.5:
  testthat::expect_equal(get_exit_type(c(1, TRUE, " RigHT ", " SIGnal ", "final")), c(1, 1, 1, 1, 0.5))

})


# - get_lhs_formula() and get_object_name(): ----------


test_that("get_lhs_formula() extracts the criterion name from a formula", {

  testthat::expect_equal(get_lhs_formula(diagnosis ~ .),       "diagnosis")
  testthat::expect_equal(get_lhs_formula(y ~ x1 + x2),         "y")

})


test_that("get_object_name() returns the name of the object passed in", {

  my_var <- 1:3
  testthat::expect_equal(get_object_name(my_var), "my_var")

})


# - add_quotes(): ----------


test_that("add_quotes() quotes and comma-separates its input", {

  old <- options(useFancyQuotes = FALSE)  # use plain ASCII quotes
  on.exit(options(old))

  testthat::expect_equal(add_quotes(c("a", "b")), "'a', 'b'")
  testthat::expect_equal(add_quotes("x"),         "'x'")

})


# - apply_break(): ----------


test_that("apply_break() applies each direction (and coerces thresholds)", {

  v <- c(1, 2, 3, 4, 5)

  testthat::expect_equal(apply_break("<",  3, v, "numeric"), c(TRUE,  TRUE,  FALSE, FALSE, FALSE))
  testthat::expect_equal(apply_break("<=", 3, v, "numeric"), c(TRUE,  TRUE,  TRUE,  FALSE, FALSE))
  testthat::expect_equal(apply_break(">",  3, v, "numeric"), c(FALSE, FALSE, FALSE, TRUE,  TRUE))
  testthat::expect_equal(apply_break(">=", 3, v, "numeric"), c(FALSE, FALSE, TRUE,  TRUE,  TRUE))

  # A character threshold is coerced for numeric cues:
  testthat::expect_equal(apply_break("<=", "3", v, "numeric"), c(TRUE, TRUE, TRUE, FALSE, FALSE))

  # Categorical "=" and "!=" (with a comma-separated threshold set):
  cv <- c("a", "b", "c")
  testthat::expect_equal(apply_break("=",  "a,b", cv, "character"), c(TRUE,  TRUE,  FALSE))
  testthat::expect_equal(apply_break("!=", "b",   cv, "character"), c(TRUE,  FALSE, TRUE))

})


# - fact_clean(): ----------


test_that("fact_clean() drops only test cases with factor values unseen in training", {

  train    <- data.frame(a = c(1, 2, 3),    g = c("x", "y", "x"), stringsAsFactors = FALSE)
  test_ok  <- data.frame(a = c(10, 20, 30), g = c("x", "y", "x"), stringsAsFactors = FALSE)  # all seen
  test_mix <- data.frame(a = c(10, 20, 30), g = c("x", "z", "y"), stringsAsFactors = FALSE)  # "z" unseen (row 2)

  # All values seen in training: keep all rows, no warning:
  testthat::expect_silent(res_ok <- fact_clean(train, test_ok, show.warning = TRUE))
  testthat::expect_equal(nrow(res_ok), 3L)

  # One unseen value: drop only that row (not all rows) and warn:
  testthat::expect_warning(fact_clean(train, test_mix, show.warning = TRUE), "1 out of 3 cases")

  res_mix <- suppressWarnings(fact_clean(train, test_mix, show.warning = TRUE))
  testthat::expect_equal(nrow(res_mix), 2L)          # row 2 removed
  testthat::expect_equal(res_mix$g, c("x", "y"))     # kept rows 1 and 3

  # Numeric-only differences never cause removal:
  test_num <- data.frame(a = c(99, 98, 97), g = c("x", "y", "x"), stringsAsFactors = FALSE)
  testthat::expect_equal(nrow(fact_clean(train, test_num, show.warning = FALSE)), 3L)

})


# - get_best_tree(): missing test data and custom goals: ----------


test_that("get_best_tree() uses training data when there are no test data", {

  testthat::expect_message(res <- get_best_tree(x_train, data = "test", goal = "bacc"), "only contains training")
  testthat::expect_equal(res, x_train$trees$best$train)

})


test_that("get_best_tree() can maximize or minimize a custom goal", {

  x <- FFTrees(diagnosis ~ age + sex + thal, data = heartdisease,
               my.goal = "n_err", my.goal.fun = function(hi, fa, mi, cr){ fa + mi },
               quiet = TRUE)
  x$params$quiet <- list(set = FALSE)  # enable user feedback

  testthat::expect_output(t_max <- get_best_tree(x, data = "train", goal = "n_err"), "maximize")
  testthat::expect_output(t_min <- get_best_tree(x, data = "train", goal = "n_err", my.goal.max = FALSE), "minimize")

  n_err <- x$trees$stats$train$n_err

  testthat::expect_equal(n_err[x$trees$stats$train$tree == t_max], max(n_err))
  testthat::expect_equal(n_err[x$trees$stats$train$tree == t_min], min(n_err))

})


# ----------
# eof.
