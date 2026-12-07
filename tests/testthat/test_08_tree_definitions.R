# 08: Tree definitions
# 2026 12 05
# ----------

context("Get, edit, and use 'tree.definitions'")


# Goal: Verify getting, editing, and using 'tree.definitions'.


# - Editing and re-using tree definitions: ----------


test_that("Can get, edit, collect, and create FFTs from tree.definitions", {

  # 1. Create an FFTrees object x (for iris data): ------

  x <- FFTrees(formula = virginica ~ .,
               data = iris.v,
               main = "Iris viginica",
               decision.labels = c("Not-Vir", "Vir"),
               quiet = TRUE)



  # 2. Extract/get tree definitions: ------

  # Get tree definitions of x (as 1 non-tidy df):

  tree_dfs <- get_fft_df(x)

  # tree_dfs  # 6 tree definitions



  # 3. Extract individual tree definitions: ------

  # Get/read specific trees (each tree as 1 tidy df):
  fft_1 <- read_fft_df(ffts_df = tree_dfs, tree = 1)
  fft_3 <- read_fft_df(ffts_df = tree_dfs, tree = 3)



  # 4. Edit individual tree definitions: ------

  # Reorder nodes:
  my_fft_1 <- reorder_nodes(fft = fft_1, order = c(2, 1),    quiet = TRUE)  # reverse cues
  my_fft_2 <- reorder_nodes(fft = fft_3, order = c(2, 1, 3), quiet = TRUE)  # no new exit node
  my_fft_3 <- reorder_nodes(fft = fft_3, order = c(1, 3, 2), quiet = TRUE)  # new exit node

  # Flip exits:
  my_fft_4 <- flip_exits(my_fft_1, nodes = 1, quiet = TRUE)           # flip exits of node 1
  my_fft_5 <- flip_exits(my_fft_2, nodes = c(1, 2, 3), quiet = TRUE)  # flip only exits of node 1 and 2

  # Drop nodes:
  my_fft_1 <- drop_nodes(my_fft_1, nodes = 2, quiet = TRUE)  # drop exit node
  my_fft_2 <- drop_nodes(my_fft_2, nodes = 2, quiet = TRUE)  # drop non-exit node

  # Edit nodes:
  my_fft_3 <- edit_nodes(my_fft_3,                           # edit 2 nodes:
                         nodes = c(1, 2),
                         direction = c("<", "<="),
                         threshold = c(4.5, 5.5),
                         exit = c(1, 0),
                         quiet = TRUE)

  # Add nodes:
  my_fft_4 <- add_nodes(my_fft_4, nodes = 2, class = "n", cue = "sep.len", direction = "<=", threshold = "5", exit = 0, quiet = TRUE)  # new 2nd node
  my_fft_5 <- add_nodes(my_fft_5, nodes = 4, class = "n", cue = "sep.len", direction = ">", threshold = "5", exit = .5, quiet = TRUE)  # new final node



  # 5. Convert and add/collect/gather tree definitions: ------

  # Write FFT definition (into 1 non-tidy df):
  my_tree_dfs <- write_fft_df(my_fft_1, tree = 1)

  # Add other trees (using pipes):
  my_tree_dfs <- my_fft_2 |> write_fft_df(tree = 2) |> add_fft_df(my_tree_dfs)
  my_tree_dfs <- my_fft_3 |> write_fft_df(tree = 3) |> add_fft_df(my_tree_dfs)
  my_tree_dfs <- my_fft_4 |> write_fft_df(tree = 4) |> add_fft_df(my_tree_dfs)
  my_tree_dfs <- my_fft_5 |> write_fft_df(tree = 5) |> add_fft_df(my_tree_dfs)

  # my_tree_dfs  # => 5 new tree definitions


  # Add the set of 5 new trees to 6 original ones (re-numbering new ones):
  all_fft_dfs <- add_fft_df(my_tree_dfs, tree_dfs)
  # all_fft_dfs  # => 6 old and 5 new trees = 11 trees



  # 6. Apply new tree.definitions to data: ------


  # a: Evaluate new tree.definitions for an existing FFTrees object x:

  y <- FFTrees(object = x,                      # existing FFTrees object x
               tree.definitions = all_fft_dfs,  # set of all FFT definitions
               main = "Iris 2",                 # new label
               quiet = TRUE
  )


  # b: Create a new FFTrees object z (using formula and original data):

  z <- FFTrees(formula = virginica ~ .,
               data = iris.v,                   # using original data
               tree.definitions = all_fft_dfs,  # set of all FFT definitions
               main = "Iris 2",                 # new label
               quiet = TRUE
  )



  # 7. Compare results: ------

  # summary(y)
  # summary(z)

  # all.equal(y, z)

  # # Note: Tree #11 is remarkably bad (bacc = 11%).
  # plot(z, tree = 11)



  # 8. Tests: ------

  testthat::expect_is(y, "FFTrees")
  testthat::expect_is(z, "FFTrees")


})



# - Objects for node-level tests: ----------

x_hd    <- fit_hd
defs_hd <- get_fft_df(x_hd)
fft_hd  <- read_fft_df(defs_hd, tree = 1)  # 1 tree (as tidy df, 1 row per node)



# - Selecting nodes (select_nodes): ----------


test_that("select_nodes() keeps selected nodes and resets the final exit", {

  sn <- select_nodes(fft_hd, nodes = c(1, 2), quiet = TRUE)  # drop final node 3

  testthat::expect_equal(nrow(sn), 2L)
  testthat::expect_equal(as.numeric(sn$exit[nrow(sn)]), 0.5)  # new final exit (exit_types[3])
  testthat::expect_true(verify_fft_as_df(sn))

  # Selecting all nodes leaves the FFT unchanged:
  testthat::expect_equal(nrow(select_nodes(fft_hd, nodes = 1:nrow(fft_hd), quiet = TRUE)), nrow(fft_hd))

})


test_that("select_nodes() errors when nothing remains", {

  testthat::expect_error(select_nodes(fft_hd, nodes = NA, quiet = TRUE), "Nothing left")

})



# - Tree-definition round-trips (write/read/add_fft_df): ----------


test_that("write_fft_df() and read_fft_df() round-trip a tree definition", {

  def1 <- write_fft_df(fft_hd, tree = 1)

  testthat::expect_s3_class(def1, "data.frame")
  testthat::expect_equal(nrow(def1), 1L)
  testthat::expect_equal(def1$nodes, nrow(fft_hd))

  rt <- read_fft_df(def1, tree = 1)

  testthat::expect_equal(nrow(rt), nrow(fft_hd))
  testthat::expect_equal(as.character(rt$cue), as.character(fft_hd$cue))

})


test_that("add_fft_df() combines definitions and renumbers trees", {

  combined <- add_fft_df(write_fft_df(fft_hd, tree = 1), defs_hd)

  testthat::expect_equal(nrow(combined), nrow(defs_hd) + 1L)
  testthat::expect_equal(combined$tree, 1:(nrow(defs_hd) + 1L))

})



# - Node-editing error paths: ----------


test_that("node-editing functions reject empty results and invalid reorderings", {

  # Dropping all nodes leaves nothing:
  testthat::expect_error(drop_nodes(fft_hd, nodes = 1:nrow(fft_hd), quiet = TRUE), "Nothing left")

  # reorder_nodes() requires a valid permutation of all nodes:
  testthat::expect_error(reorder_nodes(fft_hd, order = c(1, 2),     quiet = TRUE), "length")  # wrong length
  testthat::expect_error(reorder_nodes(fft_hd, order = c(1, 2, 99), quiet = TRUE), "order")   # not a permutation

})


# - Enumerating FFT variants (all_* functions): ----------


test_that("all_node_orders() returns all n! node orderings (and handles a single node)", {

  n <- nrow(fft_hd)

  ord <- all_node_orders(fft_hd, quiet = TRUE)

  testthat::expect_true(verify_ffts_df(ord))
  testthat::expect_equal(nrow(ord), factorial(n))  # n = 3 -> 6 orderings

  # Special case: a single-node FFT yields exactly 1 order:
  fft_1 <- select_nodes(fft_hd, nodes = 1, quiet = TRUE)
  testthat::expect_equal(nrow(all_node_orders(fft_1, quiet = TRUE)), 1L)

})


test_that("all_exit_structures() returns 2^(n-1) exit structures", {

  n <- nrow(fft_hd)

  es <- all_exit_structures(fft_hd, quiet = TRUE)

  testthat::expect_true(verify_ffts_df(es))
  testthat::expect_equal(nrow(es), 2^(n - 1))  # n = 3 -> 4 structures

})


test_that("all_node_subsets() returns all 2^n - 1 node subsets", {

  n <- nrow(fft_hd)

  ns <- all_node_subsets(fft_hd, quiet = TRUE)

  testthat::expect_true(verify_ffts_df(ns))
  testthat::expect_equal(nrow(ns), (2^n) - 1)  # n = 3 -> 7 subsets

})


test_that("all_fft_variants() combines subsets, orders, and exit structures", {

  # Use a small 2-node FFT to keep the combinatorics small:
  fft_2 <- select_nodes(fft_hd, nodes = c(1, 2), quiet = TRUE)

  v <- all_fft_variants(fft_2, quiet = TRUE)

  testthat::expect_true(verify_ffts_df(v))
  testthat::expect_true(nrow(v) >= nrow(all_node_subsets(fft_2, quiet = TRUE)))

})


# - Node-editing feedback paths (quiet = FALSE): ----------


test_that("node-editing and enumerating functions run with user feedback (quiet = FALSE)", {

  # quiet = FALSE exercises the cli feedback branches (expect NO error):
  testthat::expect_error(suppressWarnings(suppressMessages(invisible(capture.output(
    reorder_nodes(fft_hd, order = c(2, 1, 3), quiet = FALSE))))), NA)
  testthat::expect_error(suppressWarnings(suppressMessages(invisible(capture.output(
    flip_exits(fft_hd, nodes = 1, quiet = FALSE))))), NA)
  testthat::expect_error(suppressWarnings(suppressMessages(invisible(capture.output(
    drop_nodes(fft_hd, nodes = 2, quiet = FALSE))))), NA)
  testthat::expect_error(suppressWarnings(suppressMessages(invisible(capture.output(
    edit_nodes(fft_hd, nodes = 1, direction = "<", threshold = 100, exit = 1, quiet = FALSE))))), NA)
  testthat::expect_error(suppressWarnings(suppressMessages(invisible(capture.output(
    add_nodes(fft_hd, nodes = 4, class = "n", cue = "age", direction = ">", threshold = "50", exit = .5, quiet = FALSE))))), NA)
  testthat::expect_error(suppressWarnings(suppressMessages(invisible(capture.output(
    all_fft_variants(select_nodes(fft_hd, nodes = c(1, 2), quiet = TRUE), quiet = FALSE))))), NA)

})


# - Non-sequential tree IDs and categorical cues: ----------


test_that("FFTrees() sorts non-sequential tree IDs in tree.definitions", {

  x    <- x_hd
  defs <- defs_hd

  d2 <- defs[defs$tree %in% 1:2, ]
  d2$tree <- c(5, 9)  # non-sequential tree IDs (should be sorted to 1:2)

  y <- FFTrees(object = x, tree.definitions = d2, quiet = TRUE)

  testthat::expect_s3_class(y, "FFTrees")
  testthat::expect_equal(y$trees$n, 2L)
  testthat::expect_equal(y$trees$definitions$tree, 1:2)

})


test_that("add_nodes() can add a categorical (class 'c') node", {

  fft <- fft_hd

  a <- add_nodes(fft, nodes = nrow(fft) + 1L, class = "c", cue = "sex",
                 direction = "=", threshold = "1", exit = .5, quiet = TRUE)

  testthat::expect_true(verify_fft_as_df(a))
  testthat::expect_equal(nrow(a), nrow(fft) + 1L)

})


# - Defining trees from tree.definitions or an object: ----------


test_that("FFTrees() reports sorting tree IDs and using 'tree.definitions'", {

  d2 <- defs_hd[1:2, ]
  d2$tree <- c(5, 9)

  msg <- testthat::capture_messages(utils::capture.output(
    y <- FFTrees(object = x_hd, tree.definitions = d2, quiet = FALSE)
  ))
  msg <- paste(msg, collapse = " ")

  testthat::expect_match(msg, "Sorted tree IDs")
  testthat::expect_match(msg, "from 'tree.definitions'")
  testthat::expect_equal(y$trees$definitions$tree, 1:2)

})


test_that("FFTrees() can re-use the tree definitions of an 'object'", {

  msg <- testthat::capture_messages(utils::capture.output(
    y <- FFTrees(object = x_hd, quiet = FALSE)
  ))

  testthat::expect_match(paste(msg, collapse = " "), "from 'object'")
  testthat::expect_equal(y$trees$definitions, x_hd$trees$definitions)

})


test_that("fftrees_define() reports a single FFT and rejects unknown algorithms", {

  testthat::expect_message(
    utils::capture.output(
      FFTrees(object = x_hd, tree.definitions = defs_hd[1, ], quiet = FALSE)),
    "Defined 1 FFT"
  )

  x <- x_hd
  x$params$algorithm <- "bogus"

  testthat::expect_error(fftrees_define(x), "don't know how to define")

})


# - Reading and adding tree definitions (edge cases): ----------


test_that("read_fft_df() errors on missing trees and inconsistent definitions", {

  testthat::expect_error(read_fft_df(defs_hd, tree = 99), "No FFT #99")

  bad <- defs_hd[1, ]
  bad$nodes <- bad$nodes + 1L

  testthat::expect_error(read_fft_df(bad, tree = bad$tree), "differ from n_nodes")

})


test_that("add_fft_df() accepts a tidy FFT and rejects invalid input", {

  utils::capture.output(
    res <- suppressMessages(add_fft_df(fft_hd, defs_hd, quiet = FALSE))
  )

  testthat::expect_equal(nrow(res), nrow(defs_hd) + 1L)
  testthat::expect_error(suppressMessages(add_fft_df(data.frame(a = 1))), "valid FFT")

})


# - Node-editing edge cases: ----------


test_that("node functions leave an FFT unchanged when no nodes are given", {

  testthat::expect_output(res_add  <- add_nodes(fft_hd,  quiet = FALSE), "unchanged")
  testthat::expect_output(res_drop <- drop_nodes(fft_hd, quiet = FALSE), "unchanged")
  testthat::expect_output(res_edit <- edit_nodes(fft_hd, quiet = FALSE), "unchanged")
  testthat::expect_output(res_flip <- flip_exits(fft_hd, quiet = FALSE), "unchanged")

  testthat::expect_equal(res_add,  fft_hd)
  testthat::expect_equal(res_drop, fft_hd)
  testthat::expect_equal(res_edit, fft_hd)
  testthat::expect_equal(res_flip, fft_hd)

  testthat::expect_equal(reorder_nodes(fft_hd, order = NA_integer_, quiet = TRUE)$cue, fft_hd$cue)

})


test_that("add_nodes() handles duplicated and too large node positions", {

  # Duplicated node positions: only the last one is used:
  testthat::expect_output(
    res <- add_nodes(fft_hd, nodes = c(1, 1), class = c("n", "n"), cue = c("age", "chol"),
                     direction = c(">", ">"), threshold = c("50", "200"), exit = c(1, 0), quiet = FALSE),
    "duplicated nodes"
  )
  testthat::expect_equal(nrow(res), nrow(fft_hd) + 1L)
  testthat::expect_equal(res$cue[1], "chol")

  # A position beyond the end is moved to the end:
  testthat::expect_output(
    res <- add_nodes(fft_hd, nodes = 99, class = "n", cue = "age",
                     direction = ">", threshold = "50", exit = .5, quiet = FALSE),
    "Adjusted values"
  )
  testthat::expect_equal(res$cue[nrow(res)], "age")

  testthat::expect_error(
    add_nodes(fft_hd, nodes = c(1, 2), class = "n", cue = "age",
              direction = ">", threshold = "50", exit = 1, quiet = TRUE),
    "add_nodes: .* same length"
  )

})


test_that("drop_nodes() notifies about missing, duplicated, and new final nodes", {

  testthat::expect_output(drop_nodes(fft_hd, nodes = c(1, 99), quiet = FALSE), "do not occur")
  testthat::expect_output(drop_nodes(fft_hd, nodes = c(1, 1),  quiet = FALSE), "dropped only once: 1")
  testthat::expect_output(drop_nodes(fft_hd, nodes = 3,        quiet = FALSE), "New final node")

})


test_that("select_nodes() ignores missing and duplicated nodes", {

  testthat::expect_output(res <- select_nodes(fft_hd, nodes = c(1, 99), quiet = FALSE), "do not occur")
  testthat::expect_equal(res$cue, fft_hd$cue[1])

  testthat::expect_output(res <- select_nodes(fft_hd, nodes = c(1, 1), quiet = FALSE), "selected only once")
  testthat::expect_equal(res$cue, fft_hd$cue[1])

  testthat::expect_error(select_nodes(fft_hd, nodes = 99, quiet = TRUE), "Nothing left")

})


test_that("edit_nodes() changes classes and cues, and ignores missing nodes", {

  res <- edit_nodes(fft_hd, nodes = 1, class = "N", cue = "age", quiet = TRUE)

  testthat::expect_equal(res$class[1], "n")
  testthat::expect_equal(res$cue[1], "age")

  testthat::expect_output(edit_nodes(fft_hd, nodes = c(1, 99), exit = c(1, 1), quiet = FALSE), "do not occur")

  # The final node only accepts the final exit type:
  testthat::expect_equal(edit_nodes(fft_hd, nodes = nrow(fft_hd), exit = .5, quiet = TRUE)$exit, fft_hd$exit)

})


test_that("edit_nodes() rejects invalid values", {

  testthat::expect_error(edit_nodes(fft_hd, nodes = c(1, 2), exit = 1,      quiet = TRUE), "same length")
  testthat::expect_error(edit_nodes(fft_hd, nodes = 1, class = "zz",        quiet = TRUE), "class of node")
  testthat::expect_error(suppressMessages(edit_nodes(fft_hd, nodes = 1, direction = "zz", quiet = TRUE)), "direction")
  testthat::expect_error(edit_nodes(fft_hd, nodes = 1, exit = .5,           quiet = TRUE), "non-final node")
  testthat::expect_error(edit_nodes(fft_hd, nodes = nrow(fft_hd), exit = 1, quiet = TRUE), "final node")

})


test_that("flip_exits() ignores missing nodes and the final node", {

  testthat::expect_output(res <- flip_exits(fft_hd, nodes = c(1, 99), quiet = FALSE), "do not occur")
  testthat::expect_false(res$exit[1] == fft_hd$exit[1])

  testthat::expect_output(res <- flip_exits(fft_hd, nodes = nrow(fft_hd), quiet = FALSE), "Cannot flip")
  testthat::expect_equal(res$exit, fft_hd$exit)

})


test_that("edit_nodes() keeps values with their nodes when ignoring missing nodes", {

  # The missing node comes first, so its values must be dropped, too:
  res <- edit_nodes(fft_hd, nodes = c(99, 2), class = c("n", "c"), cue = c("age", "sex"),
                    direction = c(">", "!="), threshold = c("AAA", "BBB"), exit = c(0, 1), quiet = TRUE)

  testthat::expect_equal(res$class[2], "c")
  testthat::expect_equal(res$cue[2], "sex")
  testthat::expect_equal(res$direction[2], "!=")
  testthat::expect_equal(res$threshold[2], "BBB")
  testthat::expect_equal(as.numeric(res$exit[2]), 1)
  testthat::expect_equal(res[-2, ], fft_hd[-2, ])  # other nodes remain unchanged

  # No valid node leaves the FFT unchanged:
  testthat::expect_equal(edit_nodes(fft_hd, nodes = 99, threshold = "AAA", quiet = TRUE), fft_hd)

})


test_that("select_nodes() names the duplicated nodes", {

  testthat::expect_output(select_nodes(fft_hd, nodes = c(2, 2),     quiet = FALSE), "selected only once: 2")
  testthat::expect_output(select_nodes(fft_hd, nodes = c(99, 2, 2), quiet = FALSE), "selected only once: 2")

})


# ----------
# eof.
