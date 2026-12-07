# 10: Stats
# 2026 12 05
# ----------

context("Verify classification statistics")


# Goal: Verify that classtable(), add_stats(), and get_bacc_wacc() compute
# the correct classification statistics from known inputs.


# - classtable(): In the caret branch (both vectors vary): ----------


test_that("classtable() computes correct statistics (caret branch)", {

  # Known 2x2 outcome: hi = 3, fa = 1, mi = 2, cr = 4 (N = 10):
  pred <- c(TRUE, TRUE, TRUE, TRUE,  FALSE, FALSE, FALSE, FALSE, FALSE, FALSE)
  crit <- c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE,  TRUE,  FALSE, FALSE)

  ct <- classtable(prediction_v = pred,
                   criterion_v  = crit,
                   sens.w = .50,
                   cost.outcomes = list(hi = 0, fa = 1, mi = 1, cr = 0))

  # Frequency counts:
  testthat::expect_equal(ct$n, 10)
  testthat::expect_equal(ct$hi, 3)
  testthat::expect_equal(ct$fa, 1)
  testthat::expect_equal(ct$mi, 2)
  testthat::expect_equal(ct$cr, 4)

  # Derived statistics:
  testthat::expect_equal(ct$sens, 3 / (3 + 2))  # .60
  testthat::expect_equal(ct$spec, 4 / (4 + 1))  # .80
  testthat::expect_equal(ct$far,  1 / (4 + 1))  # .20
  testthat::expect_equal(ct$ppv,  3 / (3 + 1))  # .75
  testthat::expect_equal(ct$npv,  4 / (4 + 2))  # .6667
  testthat::expect_equal(ct$acc,  (3 + 4) / 10) # .70
  testthat::expect_equal(ct$bacc, (.60 + .80) / 2)            # .70
  testthat::expect_equal(ct$wacc, (.60 * .50) + (.80 * .50))  # .70 (sens.w = .50)

  # dprime (with default correction = .25):
  expected_dprime <- qnorm((3 + .25) / (3 + .25 + 2 + .25)) - qnorm((1 + .25) / (1 + .25 + 4 + .25))
  testthat::expect_equal(ct$dprime, expected_dprime)

  # Decision cost: (3*0 + 1*1 + 2*1 + 4*0) / 10 = .30 (classtable uses POSITIVE costs):
  testthat::expect_equal(ct$cost_dec, .30)

})


# - classtable(): frequency-count branch (no variance): ----------


test_that("classtable() computes frequency counts when a vector has no variance", {

  # Criterion is constant (all TRUE) -> frequency-count branch:
  pred <- c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
  crit <- rep(TRUE, 10)

  ct <- classtable(prediction_v = pred,
                   criterion_v  = crit,
                   sens.w = .50)

  testthat::expect_s3_class(ct, "data.frame")
  testthat::expect_equal(nrow(ct), 1L)

  # hi = 6, fa = 0, mi = 4, cr = 0 (N = 10):
  testthat::expect_equal(ct$n,  10)
  testthat::expect_equal(ct$hi,  6)
  testthat::expect_equal(ct$fa,  0)
  testthat::expect_equal(ct$mi,  4)
  testthat::expect_equal(ct$cr,  0)

  testthat::expect_equal(ct$sens, 6 / (6 + 4))   # .60
  testthat::expect_equal(ct$acc,  (6 + 0) / 10)  # .60

})


# - add_stats(): ----------


test_that("add_stats() derives statistics from frequency counts", {

  freq <- data.frame(hi = 3, fa = 1, mi = 2, cr = 4, n = 10)

  res <- add_stats(freq,
                   sens.w = .50,
                   cost.outcomes = list(hi = 0, fa = 1, mi = 1, cr = 0))

  testthat::expect_equal(res$sens, .60)
  testthat::expect_equal(res$spec, .80)
  testthat::expect_equal(res$far,  .20)
  testthat::expect_equal(res$ppv,  .75)
  testthat::expect_equal(res$npv,  4/6)
  testthat::expect_equal(res$acc,  .70)
  testthat::expect_equal(res$bacc, .70)
  testthat::expect_equal(res$wacc, .70)

  # add_stats() reports cost as a POSITIVE magnitude (lower = better), consistent with classtable():
  testthat::expect_equal(res$cost_dec, .30)  # (3*0 + 1*1 + 2*1 + 4*0) / 10

})


test_that("add_stats() uses sens.w to weight wacc", {

  freq <- data.frame(hi = 3, fa = 1, mi = 2, cr = 4, n = 10)

  res <- add_stats(freq, sens.w = .75)  # weight sensitivity more heavily

  testthat::expect_equal(res$wacc, (.60 * .75) + (.80 * .25))  # .65

})


# - get_bacc_wacc(): ----------


test_that("get_bacc_wacc() returns bacc or wacc depending on sens.w", {

  # sens.w = .50 -> balanced accuracy (bacc):
  bacc <- get_bacc_wacc(sens = .60, spec = .80, sens.w = .50)
  testthat::expect_equal(unname(bacc), 0.7)
  testthat::expect_equal(names(bacc), "bacc")

  # sens.w != .50 -> weighted accuracy (wacc):
  wacc <- get_bacc_wacc(sens = .60, spec = .80, sens.w = .75)
  testthat::expect_equal(unname(wacc), (.60 * .75) + (.80 * .25))  # .65
  testthat::expect_equal(names(wacc), "wacc")

})


# - classtable() / add_stats(): input checks and custom goals: ----------


test_that("classtable() errors on non-logical input", {

  testthat::expect_error(classtable(prediction_v = 1:3, criterion_v = 1:3, sens.w = .50), "must be logical")

})


test_that("classtable() and add_stats() compute a custom goal (my.goal / my.goal.fun)", {

  acc <- function(hi, fa, mi, cr){ (hi + cr) / (hi + fa + mi + cr) }  # = accuracy

  pred <- c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE)
  crit <- c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE, FALSE, FALSE)

  ct <- classtable(prediction_v = pred, criterion_v = crit, sens.w = .50,
                   my.goal = "my_acc", my.goal.fun = acc)

  testthat::expect_true("my_acc" %in% names(ct))
  testthat::expect_equal(ct$my_acc, .70)  # (hi + cr) / n = (3 + 4) / 10

  res <- add_stats(data.frame(hi = 3, fa = 1, mi = 2, cr = 4, n = 10), sens.w = .50,
                   my.goal = "my_acc", my.goal.fun = acc)

  testthat::expect_equal(res$my_acc, .70)

})


# - classtable(): NA values and empty inputs: ----------


test_that("classtable() reports and ignores NA values", {

  pred <- c(TRUE, NA,   FALSE, TRUE)
  crit <- c(TRUE, TRUE, FALSE, NA)

  msg <- testthat::capture_messages(
    ct <- classtable(prediction_v = pred, criterion_v = crit, sens.w = .50, quiet_mis = FALSE)
  )
  msg <- paste(msg, collapse = " ")

  testthat::expect_match(msg, "NA value in prediction_v")
  testthat::expect_equal(ct$n, 2)  # only 2 complete cases

})


test_that("classtable() returns NA statistics for empty inputs", {

  ct <- classtable(prediction_v = logical(0), criterion_v = logical(0), sens.w = .50)

  testthat::expect_true(is.na(ct$acc))
  testthat::expect_true(is.na(ct$hi))

})


test_that("classtable() errors on vectors of different lengths", {

  testthat::expect_error(
    classtable(prediction_v = c(TRUE, FALSE, TRUE), criterion_v = c(TRUE, FALSE), sens.w = .50),
    "Different lengths"
  )

})


# ----------
# eof.
