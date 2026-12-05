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

x_hd    <- FFTrees(diagnosis ~ ., data = heartdisease, quiet = TRUE)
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


# ----------
# eof.
