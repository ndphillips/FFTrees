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


# - Verification helpers (further cases): ----------


test_that("assert_true() describes the failed condition when no 'info' is given", {

  testthat::expect_true(assert_true(1 < 2))
  testthat::expect_error(assert_true(2 < 1), "2 < 1 is not TRUE")
  testthat::expect_error(assert_true(logical(0), info = "my message"), "my message")

})


test_that("verify_train_test_data() warns about empty test data and extra test variables", {

  testthat::expect_warning(verify_train_test_data(df_a, df_none), "'test' data contains no cases")
  testthat::expect_warning(verify_train_test_data(df_a, cbind(df_a, z = 1)), "not in 'train'")

})


test_that("verify_ffts_df() / verify_fft_as_df() reject empty data frames", {

  testthat::expect_message(res_1 <- verify_ffts_df(df_none),  "empty")
  testthat::expect_message(res_2 <- verify_fft_as_df(df_none), "empty")

  testthat::expect_false(res_1)
  testthat::expect_false(res_2)

})


test_that("verify_tree_arg() handles requests for 'best' trees and missing test data", {

  testthat::expect_warning(res <- verify_tree_arg(x_train, data = "train", tree = "best.test"), "no 'test' data")
  testthat::expect_equal(res, "best.train")

  testthat::expect_error(verify_tree_arg(x_train, data = "test", tree = 1), "no 'test' data")

  x <- fit_tt
  x$params$quiet <- list(set = FALSE)  # enable user feedback

  testthat::expect_output(res_train <- verify_tree_arg(x, data = "train", tree = "best"), "best.train")
  testthat::expect_output(res_test  <- verify_tree_arg(x, data = "test",  tree = "best"), "best.test")

  testthat::expect_equal(c(res_train, res_test), c("best.train", "best.test"))

})


# - Feedback on goals and options: ----------


# Helper: Only create an FFTrees object (without growing any trees, for speed)
# and return the user feedback (as 1 string):
get_feedback <- function(...){

  args <- list(formula = diagnosis ~ age + sex, data = heartdisease,
               algorithm = "ifan", max.levels = 4,
               numthresh.method = "o", numthresh.n = 10, repeat.cues = TRUE,
               stopping.rule = "exemplars", stopping.par = .10,
               sens.w = .50, digits = 2, decision.labels = c("False", "True"), main = "",
               quiet = list(ini = TRUE, fin = TRUE, mis = TRUE, set = FALSE))
  args <- utils::modifyList(args, list(...))

  out <- utils::capture.output(
    msg <- testthat::capture_messages(do.call(fftrees_create, args))
  )

  paste(c(out, msg), collapse = " ")

}


test_that("fftrees_create() reports setting 'cost' goals when costs are provided", {

  txt <- get_feedback(cost.outcomes = list(hi = 0, fa = 2, mi = 1, cr = 0))

  testthat::expect_match(txt, "Setting 'goal = cost'")
  testthat::expect_match(txt, "Setting 'goal.chase = cost'")

})


test_that("fftrees_create() replaces 'wacc' goals by 'bacc' when sens.w = .50", {

  txt <- get_feedback(goal = "wacc", goal.chase = "wacc", goal.threshold = "wacc")

  testthat::expect_match(txt, "Setting 'goal = bacc'")
  testthat::expect_match(txt, "Setting 'goal.chase = bacc'")
  testthat::expect_match(txt, "Setting 'goal.threshold = bacc'")

})


test_that("fftrees_create() comments on unusual goal settings", {

  testthat::expect_match(get_feedback(goal.threshold = "cost"), "only uses 'cost.outcomes'")

  testthat::expect_match(get_feedback(sens.w = .70, goal = "bacc", goal.chase = "bacc", goal.threshold = "bacc"),
                         "Did you mean to set a goal to 'wacc'")

})


test_that("FFTrees() supports other stopping rules", {

  x_1 <- FFTrees(diagnosis ~ age + sex, data = heartdisease,
                 stopping.rule = "levels", stopping.par = 2, quiet = TRUE)
  x_2 <- FFTrees(diagnosis ~ age + sex, data = heartdisease,
                 stopping.rule = "statdelta", stopping.par = .01, quiet = TRUE)

  testthat::expect_s3_class(x_1, "FFTrees")
  testthat::expect_s3_class(x_2, "FFTrees")

})


# - Problematic cues: ----------


test_that("FFTrees() warns about mostly unique nominal cues and rejects ';' in cues", {

  df <- heartdisease
  df$id <- paste0("p", seq_len(nrow(df)))
  df$sc <- ifelse(df$sex == 1, "a;b", "c")

  testthat::expect_warning(FFTrees(diagnosis ~ age + id, data = df, quiet = TRUE), "mostly unique")
  testthat::expect_error(FFTrees(diagnosis ~ age + sc, data = df, quiet = TRUE), "not allowed")

})


test_that("fftrees_cuerank() warns on the deprecated 'rounding' argument", {

  testthat::expect_warning(
    fftrees_cuerank(x_train, newdata = x_train$data$train, data = "train", rounding = 1),
    "rounding"
  )

})


# - Further options: ----------


test_that("numthresh.method accepts short and long names", {

  f <- function(method){
    FFTrees(diagnosis ~ age + sex + chol, data = heartdisease,
            numthresh.method = method, quiet = TRUE)
  }

  x_m <- f("m")
  x_median <- f("median")

  testthat::expect_equal(x_median$params$numthresh.method, "m")
  testthat::expect_equal(x_median$trees$definitions, x_m$trees$definitions)

  # The median method uses the median as the threshold of a numeric cue:
  cues <- x_median$cues$stats$train
  testthat::expect_equal(as.numeric(cues$threshold[cues$cue == "age"]), stats::median(heartdisease$age))

  testthat::expect_equal(f("optimise")$params$numthresh.method, "o")

})


test_that("FFTrees() warns but works when my.goal.fun lacks some arguments", {

  testthat::expect_message(
    x <- FFTrees(diagnosis ~ age + sex, data = heartdisease,
                 my.goal = "n_hi_fa", my.goal.fun = function(hi, fa){ hi - fa },
                 quiet = TRUE),
    "\\(mi, cr\\) are missing"
  )

  stats <- x$trees$stats$train

  testthat::expect_equal(stats$n_hi_fa, stats$hi - stats$fa)

})


# ----------
# eof.
