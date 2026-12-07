# 05: NA data
# 2026 12 05
# ----------

context("Handle NA data")


# Goal: Verify that FFTs handle NA values in different types of predictors.


# - Handling NA values in data: ----------


test_that("FFTrees works with NA values in categorical predictors", {

  # Training data with NA values in 3 categorical predictors:
  data_NA_categorical <- data.frame(p_1 = factor(c(1, 1, 1, 2, 2, 2, 3, 3, 3, NA)),                         # factor
                                    p_2 = c("A", "A", "A", "B", "B", "B", "C", "C", "C", NA),               # character
                                    p_3 = c(NA, TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE),  # logical
                                    crit = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))

  # Main: Create an FFTrees object:
  fft_NA_1 <- FFTrees(crit ~ .,
                      data = data_NA_categorical,
                      quiet = TRUE)

  testthat::expect_is(fft_NA_1, "FFTrees")

})


test_that("FFTrees works with NA values in 2 numeric predictors", {

  # Training data with NA values in numeric predictors:
  # Putting two predictors here because of another bug (https://github.com/ndphillips/FFTrees/issues/170)
  data_NA_numeric <- data.frame(p_1 = c(1, 2, 3, 4, NA),
                                p_2 = c(NA, 6, 3, 5, 3),
                                crit = c(TRUE, TRUE, FALSE, TRUE, TRUE))

  # Create an FFTrees object:
  fft_NA_2 <- FFTrees(crit ~ .,
                      data = data_NA_numeric,
                      quiet = TRUE)

  testthat::expect_is(fft_NA_2, "FFTrees")

})


# - Data cleaning with user feedback: ----------


test_that("handle_NA_data() reports NA values by role and type", {

  df <- data.frame(s = c("a", NA, "b"),
                   f = factor(c("x", "y", NA)),
                   l = c(TRUE, NA, FALSE),
                   n = c(NA, 2, 3),
                   crit = c(TRUE, FALSE, TRUE))

  msg <- testthat::capture_messages(
    res <- handle_NA_data(df, criterion_name = "crit", mydata = "train", quiet = list(mis = FALSE))
  )
  msg <- paste(msg, collapse = " ")

  testthat::expect_match(msg, "type character")
  testthat::expect_match(msg, "type factor")
  testthat::expect_match(msg, "type logical")
  testthat::expect_match(msg, "type numeric")

  # NA values become a factor level in categorical predictors, but remain in numeric ones:
  testthat::expect_true(anyNA(levels(res$s)))
  testthat::expect_true(anyNA(levels(res$f)))
  testthat::expect_true(anyNA(levels(res$l)))
  testthat::expect_true(is.na(res$n[1]))

})


test_that("handle_NA_data() reports NA values in the criterion", {

  df <- data.frame(n = 1:3, crit = c(TRUE, NA, FALSE))

  out <- utils::capture.output(
    msg <- testthat::capture_messages(
      res <- handle_NA_data(df, criterion_name = "crit", mydata = "train", quiet = list(mis = FALSE))
    )
  )

  testthat::expect_length(out, 0)  # criterion values are not printed
  testthat::expect_match(paste(msg, collapse = " "), "criterion")
  testthat::expect_equal(nrow(res), 3L)  # cases are kept by default

})


test_that("clean_data() converts a character criterion to logical", {

  df <- data.frame(x = 1:4, crit = c("no", "yes", "no", "yes"))

  testthat::expect_message(
    res <- clean_data(df, criterion_name = "crit", formula = crit ~ .,
                      mydata = "train", quiet = list(mis = FALSE)),
    "Converted criterion to logical"
  )

  testthat::expect_equal(res$crit, c(FALSE, TRUE, FALSE, TRUE))  # 2nd value is TRUE

})


test_that("FFTrees() reports dropping NA values of numeric cues", {

  df <- heartdisease
  df$age[1:5] <- NA

  utils::capture.output(
    msg <- testthat::capture_messages(
      x <- FFTrees(diagnosis ~ age + sex, data = df,
                   quiet = list(ini = TRUE, fin = TRUE, mis = FALSE, set = TRUE)))
  )
  msg <- paste(msg, collapse = " ")

  testthat::expect_match(msg, "Dropping 5 NA values")
  testthat::expect_s3_class(x, "FFTrees")

})


# ----------
# eof.
