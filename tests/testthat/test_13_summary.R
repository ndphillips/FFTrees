# 13: Summary
# 2026 12 05
# ----------

context("Summarize FFTs via summary.FFTrees()")


# Goal: Verify that summary.FFTrees() prints a summary and returns definitions and stats.


# - Create FFTrees objects (for testing): ----------

x_train <- FFTrees(diagnosis ~ .,
                   data = heartdisease,
                   quiet = TRUE)

x_tt <- FFTrees(diagnosis ~ .,
                data = heart.train,
                data.test = heart.test,
                quiet = TRUE)

x_cost <- FFTrees(diagnosis ~ .,
                  data = heartdisease,
                  cost.outcomes = list(hi = 0, fa = 2, mi = 4, cr = 0),
                  goal = "cost",
                  quiet = TRUE)

x_wacc <- FFTrees(diagnosis ~ .,
                  data = heartdisease,
                  sens.w = 0.7,  # enables 'wacc' goals
                  quiet = TRUE)


# - Summarizing FFTs: ----------


test_that("summary() returns an invisible list with definitions and stats", {

  out <- capture.output(res <- summary(x_train))

  testthat::expect_type(res, "list")
  testthat::expect_true(all(c("definitions", "stats") %in% names(res)))
  testthat::expect_s3_class(res$definitions, "data.frame")
  testthat::expect_false(is.null(res$stats$train))

})


test_that("summary() prints a header with trees and parameters", {

  out <- capture.output(summary(x_train))

  testthat::expect_true(any(grepl("FFTrees", out)))
  testthat::expect_true(any(grepl("Trees:", out)))
  testthat::expect_true(any(grepl("Parameters", out)))

})


test_that("summary() includes test statistics when test data are present", {

  out <- capture.output(res <- summary(x_tt))

  testthat::expect_false(is.null(res$stats$test))

})


test_that("summary() filters to a single tree and shows its definition", {

  out <- capture.output(res <- summary(x_train, tree = 1))

  testthat::expect_equal(nrow(res$definitions), 1L)
  testthat::expect_true(any(grepl("Definition", out)))

})


test_that("summary() warns when a requested tree is out of range", {

  testthat::expect_warning(
    capture.output(summary(x_train, tree = 999)),
    regexp = "only contains"
  )

})


test_that("summary() reports cost information for goal = 'cost'", {

  out <- capture.output(summary(x_cost))

  testthat::expect_true(any(grepl("Cost of outcomes", out)))

})


test_that("summary() works for a 'wacc' goal (sens.w != .50)", {

  # Regression: 'wacc' goals previously errored on an undefined 'params_num'.
  testthat::expect_s3_class(x_wacc, "FFTrees")
  testthat::expect_true("wacc" %in% c(x_wacc$params$goal, x_wacc$params$goal.chase, x_wacc$params$goal.threshold))

  out <- capture.output(res <- summary(x_wacc))

  testthat::expect_type(res, "list")
  testthat::expect_true(all(c("definitions", "stats") %in% names(res)))

})


# ----------
# eof.
