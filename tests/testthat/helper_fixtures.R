# Shared test fixtures
# 2026 12 07
# ----------

# Goal: Create frequently used FFTrees objects only ONCE per test run
#       (rather than repeatedly in many files or tests).

# delayedAssign() creates each object lazily (on first use), so that
# running a single test file only creates the objects that it needs.


# Default FFTs for the full heartdisease data: ----------

delayedAssign("fit_hd",
              FFTrees(diagnosis ~ .,
                      data = heartdisease,
                      quiet = TRUE))


# Default FFTs with training and test data: ----------

delayedAssign("fit_tt",
              FFTrees(diagnosis ~ .,
                      data = heart.train,
                      data.test = heart.test,
                      quiet = TRUE))


# FFTs with outcome costs, cue costs, and goal = 'cost': ----------

delayedAssign("fit_cost",
              FFTrees(diagnosis ~ .,
                      data = heartdisease,
                      cost.outcomes = list(hi = 0, fa = 2, mi = 4, cr = 0),
                      cost.cues = list(ca = 10),
                      goal = "cost",
                      quiet = TRUE))


# ----------
# eof.
