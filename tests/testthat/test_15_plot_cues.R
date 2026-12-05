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

  x <- FFTrees(diagnosis ~ .,
               data = heartdisease,
               quiet = TRUE)

  grDevices::pdf(tempfile(fileext = ".pdf"))  # plot into a null device

  testthat::expect_error(suppressWarnings(suppressMessages(showcues(x, top = 3,          quiet = TRUE))), NA)  # expect NO error
  testthat::expect_error(suppressWarnings(suppressMessages(showcues(x, main = "Cues",    quiet = TRUE))), NA)
  testthat::expect_error(suppressWarnings(suppressMessages(showcues(x, alt.goal = "cost", quiet = TRUE))), NA)

  grDevices::dev.off()

})


# ----------
# eof.
