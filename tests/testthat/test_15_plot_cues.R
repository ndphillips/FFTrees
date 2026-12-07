# 15: Plot cues
# 2026 12 05
# ----------

context("Verify graphics: Plot cues")


# Goal: Verify that plotting cues via showcues() works.


# - Plotting cues: ----------


test_that("Plotting cues by showcues() works", {

  set.seed(100)

  # Create an FFTrees object:
  x <- FFTrees(
    formula = diagnosis ~ .,
    data = heartdisease,
    train.p = .50,
    quiet = TRUE
  )

  # Main:
  expect_silent(showcues(x, quiet = TRUE))

})


# - showcues() variants: ----------


test_that("showcues() runs with top, main, and alt.goal options", {

  x <- fit_hd

  grDevices::pdf(tempfile(fileext = ".pdf"))  # plot into a null device

  testthat::expect_error(suppressWarnings(suppressMessages(showcues(x, top = 3,          quiet = TRUE))), NA)  # expect NO error
  testthat::expect_error(suppressWarnings(suppressMessages(showcues(x, main = "Cues",    quiet = TRUE))), NA)
  testthat::expect_error(suppressWarnings(suppressMessages(showcues(x, alt.goal = "cost", quiet = TRUE))), NA)

  grDevices::dev.off()

})


# - showcues(): wacc goals, provided cue accuracies, and errors: ----------


x_wacc <- FFTrees(diagnosis ~ age + sex + thal, data = heartdisease,
                  sens.w = .70, main = "Heart", quiet = TRUE)


test_that("showcues() ranks cues by 'wacc' when sens.w differs from .50", {

  testthat::expect_output(showcues(x_wacc, quiet = FALSE), "Plotting cue training statistics")

})


test_that("showcues() accepts a data frame of cue accuracies", {

  testthat::expect_output(
    showcues(x_wacc, cue.accuracies = x_wacc$cues$stats$train, quiet = FALSE),
    "cue.accuracies provided"
  )

})


test_that("showcues() errors without usable cue statistics", {

  testthat::expect_error(showcues(quiet = TRUE), "No data frame")

  x <- x_wacc
  x$cues$stats$train <- NULL

  testthat::expect_error(showcues(x, quiet = TRUE), "no cue training statistics")
  testthat::expect_error(showcues(x_wacc, alt.goal = "bogus", quiet = TRUE), "does not correspond")

})


test_that("showcues() works with cue accuracies but without an FFTrees object", {

  testthat::expect_output(
    showcues(cue.accuracies = x_wacc$cues$stats$train, quiet = list(set = FALSE)),
    "ranked by wacc"
  )

})


# ----------
# eof.
