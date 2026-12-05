# 12: Print
# 2026 12 05
# ----------

context("Print FFTs via print.FFTrees()")


# Goal: Verify that print.FFTrees() prints FFT information and returns x invisibly.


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
                  cost.cues = list(ca = 10),
                  goal = "cost",
                  quiet = TRUE)


# - Printing FFTs: ----------


test_that("print() returns the FFTrees object invisibly", {

  out <- capture.output(res <- print(x_train))

  testthat::expect_s3_class(res, "FFTrees")

})


test_that("print() shows training accuracy and tree information", {

  out <- capture.output(print(x_train))

  testthat::expect_true(any(grepl("FFTrees", out)))
  testthat::expect_true(any(grepl("fast-and-frugal", out)))
  testthat::expect_true(any(grepl("Training", out)))
  testthat::expect_true(any(grepl("mcu", out)))

})


test_that("print() shows prediction performance for test data", {

  out <- capture.output(print(x_tt, data = "test"))

  testthat::expect_true(any(grepl("Prediction", out)))

})


test_that("print() supports 'best.train' and 'best.test' tree selection", {

  out_train <- capture.output(print(x_tt, tree = "best.train"))
  testthat::expect_true(any(grepl("FFT #", out_train)))

  out_test <- capture.output(print(x_tt, tree = "best.test", data = "test"))
  testthat::expect_true(any(grepl("FFT #", out_test)))

})


test_that("print() reports decision and cue costs", {

  out <- capture.output(print(x_cost))

  testthat::expect_true(any(grepl("Cost of outcomes", out)))
  testthat::expect_true(any(grepl("Cost of cues", out)))

})


test_that("print() warns when test data is requested but unavailable", {

  testthat::expect_warning(
    capture.output(print(x_train, data = "test")),
    regexp = "test data"
  )

})


test_that("print() errors for an invalid data string", {

  testthat::expect_error(
    print(x_train, data = "bogus"),
    regexp = "'test' or 'train'"
  )

})


test_that("print() applies a supplied data frame as test data", {

  testthat::expect_message(
    capture.output(print(x_train, data = heart.test)),
    regexp = "new test data"
  )

})


# ----------
# eof.
