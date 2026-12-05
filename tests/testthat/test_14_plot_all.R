# 14: Plot all
# 2026 12 05
# ----------

context("Verify graphics: Plot all")


# Goal: Verify that plotting a tree does not alter graphics parameters.


# - Plotting trees: ----------


test_that("Graphics parameters are not changed by plotting", {

  par_0 <- par(no.readonly = TRUE)

  # Create FFTrees object:
  heart_fft <- FFTrees(
    formula = diagnosis ~ .,
    data = utils::head(heartdisease, 25),  # reduced set
    quiet = TRUE
  )

  # Main:
  plot(heart_fft,
       what = "all",
       main = "Heart disease diagnosis",
       decision.labels = c("absent", "present")
  )

  testthat::expect_equal(par_0, par(no.readonly = TRUE))

  par(par_0)

})


# - Plotting 'what' variants: ----------

x_tt <- FFTrees(diagnosis ~ .,
                data = heart.train,
                data.test = heart.test,
                quiet = TRUE)


test_that("plot() runs for each 'what' variant", {

  grDevices::pdf(tempfile(fileext = ".pdf"))  # plot into a null device

  for (w in c("all", "default", "cues", "tree", "icontree", "roc")) {
    testthat::expect_error(
      suppressWarnings(suppressMessages(invisible(capture.output(plot(x_tt, what = w))))),
      NA  # expect NO error
    )
  }

  grDevices::dev.off()

})


# - Plotting options (grayscale, truth.labels, test data, tree): ----------


test_that("plot() runs with grayscale, truth.labels, test data, and a chosen tree", {

  grDevices::pdf(tempfile(fileext = ".pdf"))  # plot into a null device

  testthat::expect_error(suppressWarnings(suppressMessages(invisible(capture.output(plot(x_tt, what = "all", grayscale = TRUE))))),    NA)
  testthat::expect_error(suppressWarnings(suppressMessages(invisible(capture.output(plot(x_tt, what = "all", data = "test"))))),       NA)
  testthat::expect_error(suppressWarnings(suppressMessages(invisible(capture.output(plot(x_tt, what = "all", truth.labels = TRUE))))), NA)
  testthat::expect_error(suppressWarnings(suppressMessages(invisible(capture.output(plot(x_tt, what = "tree", tree = 2))))),           NA)

  grDevices::dev.off()

})


# ----------
# eof.
