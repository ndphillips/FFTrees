# 01: Input validation
# 2026 12 05
# ----------

context("Verify input validation and error/warning paths")


# Goal: Verify that invalid inputs raise appropriate errors/warnings
# (in FFTrees() and the verify_* helper functions).


# - Create objects (for testing): ----------

x_train <- fit_hd

# Small data frames (for verify_train_test_data):
df_a    <- data.frame(a = 1:3, b = 4:6)
df_b    <- data.frame(a = 7:9, b = 10:12)  # same names as df_a
df_diff <- data.frame(a = 1:3, c = 4:6)    # 'b' missing, 'c' extra
df_none <- df_a[0, ]                        # 0 rows


# - Hard-deprecated arguments (errors): ----------


test_that("FFTrees() errors on hard-deprecated arguments", {

  testthat::expect_error(FFTrees(diagnosis ~ ., data = heartdisease, comp    = TRUE, quiet = TRUE), "hard deprecated")
  testthat::expect_error(FFTrees(diagnosis ~ ., data = heartdisease, do.comp = TRUE, quiet = TRUE), "hard deprecated")
  testthat::expect_error(FFTrees(diagnosis ~ ., data = heartdisease, do.lr   = TRUE, quiet = TRUE), "hard deprecated")
  testthat::expect_error(FFTrees(diagnosis ~ ., data = heartdisease, do.cart = TRUE, quiet = TRUE), "hard deprecated")
  testthat::expect_error(FFTrees(diagnosis ~ ., data = heartdisease, do.rf   = TRUE, quiet = TRUE), "hard deprecated")
  testthat::expect_error(FFTrees(diagnosis ~ ., data = heartdisease, do.svm  = TRUE, quiet = TRUE), "hard deprecated")

})


# - Soft-deprecated arguments (warnings): ----------


test_that("FFTrees() warns on soft-deprecated arguments", {

  # Only the warnings matter here, so 1 cue suffices (for speed):
  testthat::expect_warning(suppressMessages(FFTrees(diagnosis ~ age, data = heartdisease, force       = TRUE,   quiet = TRUE)), "force")
  testthat::expect_warning(suppressMessages(FFTrees(diagnosis ~ age, data = heartdisease, rank.method = "ifan", quiet = TRUE)), "rank.method")
  testthat::expect_warning(suppressMessages(FFTrees(diagnosis ~ age, data = heartdisease, store.data  = TRUE,   quiet = TRUE)), "store.data")
  testthat::expect_warning(suppressMessages(FFTrees(diagnosis ~ age, data = heartdisease, verbose     = TRUE,   quiet = TRUE)), "verbose")
  testthat::expect_warning(suppressMessages(FFTrees(diagnosis ~ age, data = heartdisease, rounding    = 1,      quiet = TRUE)), "rounding")

})


# - Invalid FFTrees() inputs (errors): ----------


test_that("FFTrees() errors when the criterion is not in data", {

  testthat::expect_error(FFTrees(bogus ~ ., data = heartdisease, quiet = TRUE), "not found")

})


test_that("FFTrees() errors on unsupported algorithms", {

  testthat::expect_error(FFTrees(diagnosis ~ ., data = heartdisease, algorithm = "max",    quiet = TRUE), "no longer supported")
  testthat::expect_error(FFTrees(diagnosis ~ ., data = heartdisease, algorithm = "zigzag", quiet = TRUE), "no longer supported")

})


test_that("FFTrees() errors on out-of-range sens.w", {

  testthat::expect_error(FFTrees(diagnosis ~ ., data = heartdisease, sens.w =  2, quiet = TRUE), "sens.w")
  testthat::expect_error(FFTrees(diagnosis ~ ., data = heartdisease, sens.w = -1, quiet = TRUE), "sens.w")

})


test_that("FFTrees() errors on invalid max.levels", {

  testthat::expect_error(FFTrees(diagnosis ~ ., data = heartdisease, max.levels = 99, quiet = TRUE), "max.levels")

})


# - verify_* helper functions: ----------


test_that("verify_dir_sym() accepts valid and rejects invalid direction symbols", {

  testthat::expect_true(verify_dir_sym(c("=", ">", "<=", "!=")))
  testthat::expect_false(suppressMessages(verify_dir_sym(c("==", "=<"))))

})


test_that("verify_exit_type() accepts valid and rejects invalid exit structures", {

  testthat::expect_true(verify_exit_type(c(1, 0, 0.5)))

  testthat::expect_error(verify_exit_type(c(1, 0, 2, 0)),   "invalid")      # invalid exit value
  testthat::expect_error(verify_exit_type(c(1, 0, 1, 0)),   "final node")   # final exit not 0.5
  testthat::expect_error(verify_exit_type(c(1, 0, 0.5, 0.5)), "non-final")  # non-final exit is 0.5

})


test_that("verify_tree_arg() rejects invalid objects, data, and tree indices", {

  testthat::expect_error(verify_tree_arg(list(), data = "train", tree = 1),   "FFTrees")
  testthat::expect_error(verify_tree_arg(x_train, data = "bogus", tree = 1),  "'test' or 'train'")
  testthat::expect_error(verify_tree_arg(x_train, data = "train", tree = 999), "does not exist")

})


test_that("verify_all_cues_in_data() warns about cues missing from data", {

  testthat::expect_true(verify_all_cues_in_data(c("age", "sex"), heartdisease))
  testthat::expect_warning(verify_all_cues_in_data(c("age", "NOPE"), heartdisease), "do not appear")

})


test_that("verify_train_test_data() detects matching, mismatched, and empty data", {

  testthat::expect_true(verify_train_test_data(df_a, df_b))
  testthat::expect_warning(verify_train_test_data(df_a, df_diff), "not in 'test'")
  testthat::expect_warning(verify_train_test_data(df_none, df_b), "no cases")

})


test_that("verify_ffts_df() / verify_fft_as_df() validate tree-definition data frames", {

  fft_defs <- get_fft_df(x_train)
  fft_tidy <- read_fft_df(ffts_df = fft_defs, tree = 1)

  testthat::expect_true(verify_ffts_df(fft_defs))
  testthat::expect_true(verify_fft_as_df(fft_tidy))

  testthat::expect_false(suppressMessages(verify_ffts_df(data.frame(a = 1))))
  testthat::expect_false(suppressMessages(verify_fft_as_df(data.frame(a = 1))))

})


# - Custom goals (my.goal / my.goal.fun) and option feedback: ----------


test_that("FFTrees() rejects a my.goal.fun with invalid arguments", {

  testthat::expect_error(
    FFTrees(diagnosis ~ ., data = heartdisease,
            my.goal = "my_acc",
            my.goal.fun = function(hi, fa, mi, cr, zzz){ 1 },  # 'zzz' is invalid
            quiet = TRUE),
    "must contain 4 arguments"
  )

})


test_that("FFTrees() accepts a custom goal (my.goal / my.goal.fun)", {

  acc <- function(hi, fa, mi, cr){ (hi + cr) / (hi + fa + mi + cr) }

  x <- FFTrees(diagnosis ~ age + sex + thal, data = heartdisease,
               my.goal = "my_acc", my.goal.fun = acc,
               quiet = TRUE)

  testthat::expect_s3_class(x, "FFTrees")

})


test_that("FFTrees() runs with user feedback for unusual options (quiet = FALSE)", {

  # sens.w != .50 without a 'wacc' goal triggers a feedback branch (expect NO error):
  testthat::expect_error(suppressWarnings(suppressMessages(invisible(capture.output(
    FFTrees(diagnosis ~ age + sex + thal, data = heartdisease, sens.w = 0.7, quiet = FALSE))))), NA)

})


# ----------
# eof.
