# 03: ifan vs. dfan
# 2026 12 05
# ----------

context("Check tree algorithms: ifan vs dfan")


# Goal: Verify the 'ifan' and 'dfan' tree construction algorithms.


# - Algorithms (ifan vs. dfan): ----------


# Use a reduced set of data (for speed):
hd_100 <- utils::head(heartdisease, 100)

trees_ifan <- FFTrees(diagnosis ~ .,
                      data = hd_100,
                      algorithm = "ifan",
                      quiet = TRUE)

trees_dfan <- FFTrees(diagnosis ~ .,
                      data = hd_100,
                      algorithm = "dfan",
                      quiet = TRUE)


test_that("Can create an FFTrees object with 'dfan' algorithm", {

  expect_s3_class(object = trees_dfan, class = "FFTrees")

})


test_that("Different results by 'ifan' vs. 'dfan' algorithms", {

  expect_false(identical(
    trees_ifan$trees$definitions,
    trees_dfan$trees$definitions
  ))

})


# ----------
# eof.
