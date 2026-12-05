# 02: Create FFTs
# 2026 12 05
# ----------

context("Create basic FFTrees objects")


# Goal: Verify that we can create FFTrees objects from data.


# - Creating FFTrees object: ----------


test_that("Can create an FFTrees object", {

  object <- FFTrees(diagnosis ~ .,
                    data = heartdisease,
                    quiet = TRUE
  )

  expect_s3_class(object = object, class = "FFTrees")

})


test_that("Can create an FFTrees object with only one cue", {

  object <- FFTrees(diagnosis ~ age,
                    data = heartdisease,
                    quiet = TRUE)

  expect_s3_class(object = object, class = "FFTrees")

})

# - Creating FFTs with user feedback (quiet = FALSE): ----------


test_that("FFTrees() creates, predicts, and prints with user feedback (quiet = FALSE)", {

  # quiet = FALSE exercises the cli feedback branches in
  # fftrees_create()/define()/grow_fan()/apply()/ranktrees() and print.FFTrees()
  # (expect NO error); output is captured to keep test logs clean:

  testthat::expect_error(
    suppressWarnings(suppressMessages(invisible(capture.output({
      x <- FFTrees(diagnosis ~ .,
                   data = heart.train,
                   data.test = heart.test,
                   quiet = FALSE)
      predict(x, newdata = heartdisease)
      print(x)
    })))),
    NA  # expect NO error
  )

})


# ----------
# eof.
