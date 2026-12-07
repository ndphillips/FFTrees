# Changelog

## FFTrees 2.1.0.9006

This is the current development version of **FFTrees** at
<https://github.com/ndphillips/FFTrees>.

Changes since last release:

### Major changes

- Restore the rounding of numeric cue threshold values (from earlier
  versions) via a consistent `digits` parameter:
  - [`FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/FFTrees.md)
    gains a `digits` argument (Default: `digits = 2`) whose value is
    stored as `x$params$digits` and passed along with the `FFTrees`
    object `x`.
  - [`fftrees_cuerank()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/fftrees_cuerank.md)
    and
    [`fftrees_ffttowords()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/fftrees_ffttowords.md)
    now use `x$params$digits` (by default) to round numeric cue
    thresholds.

### Minor changes

- Deprecate the `rounding` argument (in
  [`FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/FFTrees.md)
  and
  [`fftrees_cuerank()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/fftrees_cuerank.md))
  in favor of the consistent `digits` argument. When `rounding` is still
  provided, its value is used as `digits` (with a deprecation warning).

- Unify the internal cost sign convention:
  [`add_stats()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/add_stats.md)
  now reports `cost`/`cost_dec` as positive magnitudes (consistent with
  [`classtable()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/classtable.md)),
  and cue/tree selection
  ([`fftrees_cuerank()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/fftrees_cuerank.md)
  and
  [`fftrees_grow_fan()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/fftrees_grow_fan.md))
  now explicitly minimizes `cost` (i.e., maximizes cost efficiency);
  FFTs selected are unchanged.

- Replace **testthat** expectations in package functions by faster base
  R checks, so that **testthat** is now only suggested (rather than
  imported). Some error messages have changed.

### Details

Fix minor bugs:

- Fix a bug in
  [`fact_clean()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/fact_clean.md),
  which compared a per-row vector to a scalar (via
  [`all.equal()`](https://rdrr.io/r/base/all.equal.html)) and thus
  removed *all* test cases whenever the test set had more than one row;
  it now drops only cases with factor values that were not seen in the
  training data;
- Fix
  [`edit_nodes()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/edit_nodes.md)
  assigning values to wrong nodes when some `nodes` are missing from the
  FFT;
- Fix feedback messages of
  [`select_nodes()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/select_nodes.md)
  and
  [`add_nodes()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/add_nodes.md);
- Fix errors for spelled-out `numthresh.method` values (e.g.,
  `"median"`) and for
  [`showcues()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/showcues.md)
  without an `FFTrees` object;
- A `my.goal.fun` lacking some of `hi, fa, mi, cr` now yields a warning
  (not an error);
- [`classtable()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/classtable.md)
  now stops on vectors of unequal length;
- Remove dead code in
  [`summary.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/summary.FFTrees.md)
  that referenced an undefined `params_num` variable and raised an error
  when summarizing a `FFTrees` object with a weighted-accuracy goal
  (e.g., `sens.w != .50`, or `goal = "wacc"`).

Maintenance:

- Improve test suite to boost speed and raise code coverage beyond 90%;
- Remove some debugging output when handling `NA` values in the
  criterion;
- Update documentation and examples.

------------------------------------------------------------------------

## FFTrees 2.1.0

CRAN release: 2025-09-02

**FFTrees** version 2.1.0 was released [on
CRAN](https://CRAN.R-project.org/package=FFTrees) \[on 2025-09-03\].
This version reduces non-essential functionality, increases robustness,
and fixes some bugs.

### Breaking changes

- Deprecate all applications of non-FFT competitive algorithms (i.e.,
  LR, SVM, RF) in FFT creation. From now on, consider using dedicated
  packages (such as **parsnip** or **tidymodels**) to create and
  evaluate these models.

### Major changes

- Add support for handling `NA` values.

### Minor changes

Plotting FFTs:

- [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md)
  now labels row of 2x2 confusion matrix as “Prediction” when using
  “test” data.
- [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md)
  now has a `truth.labels` argument which, if set, distinguishes labels
  of true (signal vs. noise) cases from decision outcomes.
- [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md)
  now has a `grayscale` argument which, if TRUE, creates a gray scale
  plot.

Decision costs:

- Increase value of `cost_cues_default` from 0 to 1, so that default cue
  costs correspond to `mcu`.

### Details

Maintenance:

- Fix a bug for missing plot title;  
- Add `@aliases FFTrees-package` to documentation of main
  [`FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/FFTrees.md)
  function;
- Remove redundant `data_old` folder.

The current development version of **FFTrees** is available at
<https://github.com/ndphillips/FFTrees>.

------------------------------------------------------------------------

## FFTrees 2.0.0

CRAN release: 2023-06-05

**FFTrees** version 2.0.0 was released [on
CRAN](https://CRAN.R-project.org/package=FFTrees) \[on 2023-06-06\].
This version adds functionality, improves consistency, and increases
robustness.

Changes since last release:

### Major changes

- Enable conversions between tree definition formats and manipulating
  FFT definitions:
  - tree definition and conversion functions: `get_fft_df`,
    `read_fft_df`, `write_fft_df`, `add_fft_df`
  - tree trimming functions: `add_nodes`, `drop_nodes`, `edit_nodes`,
    `flip_exits`, `reorder_nodes`, `select_nodes`

&nbsp;

- Growing FFTs:
  - enable `stopping.rule = "statdelta"`
  - fix a bug in
    [`fftrees_grow_fan()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/fftrees_grow_fan.md)
    that prevented `ifan` algorithm from stopping when finding a perfect
    FFT (given the current `goal.chase` parameter)

&nbsp;

- Handling missing inputs (`NA` values) in data:
  - `NA` values in categorical (i.e., character/factor/logical)
    predictors are treated as `<NA>` factor levels  
  - `NA` values in numeric predictors are either *ignored* (by default)
    or *imputed* (as the mean of the corresponding predictor) when
    creating and using FFTs to decide/predict (if possible)
  - `NA` values in the criterion variable are yet to be dealt with

### Minor changes

- Add utility functions (and corresponding verification functions):
  - [`get_best_tree()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/get_best_tree.md)
    retrieves the ID of the best tree in an `FFTrees` object (given
    `goal`)
  - [`get_exit_type()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/get_exit_type.md)
    converts a vector of exit descriptions into FFT exits (given
    `exit_types`)
  - [`get_fft_df()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/get_fft_df.md)
    retrieves the tree definitions of an `FFTrees` object
- Add cost information when printing FFTs (with
  [`print.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/print.FFTrees.md)).
- Improve user feedback (by making `quiet` a list with four options).
- Increase vocabulary for interpreting verbal FFT descriptions (using
  `my.tree`).
- Improve documentation of included data (e.g., in
  [`FFTrees.guide()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/FFTrees.guide.md)).

### Details

- Add global constants and utility functions.
- Add progress bar of **cli** package (removing dependency on
  **progress**).
- Add `exit_types` as global constant.
- Improve data cleaning (consistent for training and test data).
- Revise documentation, vignettes, and tests.

------------------------------------------------------------------------

## FFTrees 1.9

### 1.9.0

**FFTrees** version 1.9.0 was released [on
CRAN](https://CRAN.R-project.org/package=FFTrees) \[on 2023-02-08\].
Apart from adding functionality and fixing minor bugs, this version
improves consistency, robustness, and transparency.

Changes since last release:

#### Major changes

- Enable optimizing for a user-defined `my.goal` on cue and tree levels
  (as defined by `my.goal.fun`).
- Enable optimizing for `dprime` on cue and tree levels (by using
  `"dprime"` as `goal.threshold`, `goal.chase`, or `goal` values).
- Increase vocabulary for interpreting verbal FFT descriptions (using
  `my.tree`).
- Improve
  [`summary.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/summary.FFTrees.md)
  function:
  - Include current goal and cost values (if `"cost"` occurs in goals).
  - Include criterion base rates (in performance statistics on train and
    test data).

#### Minor changes

- Include `dprime` values in cue level statistics (`x$cues$thresholds`
  and `x$cues$stats`).
- Include `dprime` values in competition statistics
  (`x$competition$train` and `x$competition$test`).
- Improve user feedback on combinations of goal and cost values.
- Prepare for modular tree translation and editing functions
  (`util_gfft.R`).
- Prepare for global tree notation separator (`fft_node_sep`).
- Add decision outcome and cue costs to `asif_results` (in
  [`fftrees_grow_fan()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/fftrees_grow_fan.md)).

#### Details

- Add verification functions (for checking integrity of objects and
  validity of inputs).
- Deprecate the `rounding` argument of
  [`FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/FFTrees.md).
- Re-arrange arguments of key functions
  ([`FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/FFTrees.md)
  and
  [`fftrees_create()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/fftrees_create.md))
  by functionality.
- Re-arrange and cleaned code (in main and helper functions).
- Re-define local constants as global constants (in `util_const.R`).
- Revise status badges in `README`.
- Tweak plotting parameters.
- Fix minor bugs and revise vignettes.

------------------------------------------------------------------------

## FFTrees 1.8

### 1.8.0

**FFTrees** version 1.8.0 was released [on
CRAN](https://CRAN.R-project.org/package=FFTrees) \[on 2023-01-06\].
This version mostly extends and improves existing functionality.

Changes since last release:

#### Major changes

- Enable manually defining FFTs with `tree.definitions` or using FFTs of
  `object` in
  [`FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/FFTrees.md).
- Enable setting `goal = 'dprime'` to select FFTs in
  [`FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/FFTrees.md).
- Add and improve user feedback (when `quiet = FALSE`).

#### Minor changes

- Plotting FFTs with
  [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md):
  - Show `n.per.icon` legend when `what = 'icontree'`.
  - Bug fix: Removed clipping of titles and labels.
  - Tweak spacing parameters.

&nbsp;

- Trimm white space from elements in tree definitions (in
  `fftrees_apply.R`).

- Add check that cues occur in current data (in
  `verify_all_cues_in_data()`).

#### Details

- Remove `anova` from **stats** imports.  
- Replace `expect_is()` by more precise **testthat** inheritance
  functions.
- Replace **crayon** package by **cli** package.
- Revise documentation and vignettes.
- Fix minor bugs and revise code to increase robustness.

------------------------------------------------------------------------

## FFTrees 1.7

### 1.7.5

**FFTrees** version 1.7.5 was released [on
CRAN](https://CRAN.R-project.org/package=FFTrees) \[on 2022-09-15\].
This version contains mostly bug fixes, but also improves and revises
existing functionality.

Changes since last release:

#### Major changes

- Add distinctions between FFTs that “decide” vs. “predict” by using
  corresponding labels in plots and verbal descriptions.

- Improve plotting and printing FFTs (with
  [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md)
  and
  [`print.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/print.FFTrees.md)):

  - Add new plotting options (e.g., `what = 'all'` vs. `what = 'tree'`
    and `what = 'icontree'`).
  - Add distinction in header of icon guide between FFTs that “decide”
    (for training data) vs. “predict” (for test data).
  - Enable applying a tree to new test data when providing a data frame
    as `data`.
  - Enable passing some graphical parameters (e.g., `col`, `font`,
    `adj`) to text of panel titles.
  - Return an invisible `FFTrees` object `x` (to allow re-assigning to
    global `x` when using new test data).

#### Minor changes

- Add `wacc` to measures computed for competing algorithms.

- Plotting with
  [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md):

  - Adjust space for title to width of `main` argument.
  - Deprecate the `stats` argument.
  - Move utility functions to `helper_plot.R`.

#### Details

- Revise documentation and vignettes.
- Rename internal functions and variables.

### 1.7.0

**FFTrees** version 1.7.0 was released [on
CRAN](https://CRAN.R-project.org/package=FFTrees) \[on 2022-08-31\].
This version contains numerous bug fixes and improves or revises
existing functionality.

Changes since last release:

#### Major changes

- Improve functionality of
  [`print.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/print.FFTrees.md):
  - Add `data` argument to print an FFT’s training performance (by
    default) or prediction performance (when test data is available).
  - Enable setting `tree` to `"best.train"` or `"best.test"` (as when
    plotting FFTs).  
  - Reporting `bacc` or `wacc` in *Accuracy* section (and `sens.w`, if
    deviating from the default of 0.50).
  - Improve readability of 2x2 confusion table (by right-justifying
    digits).
  - Move cost information from *Accuracy* to *Speed, Frugality, and
    Cost* section.

&nbsp;

- Fix bugs and improve functionality of
  [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md):
  - Improve plot for `what = 'ROC'` analogous to `what = 'cues'`.
  - Reporting `bacc` or `wacc` in *Accuracy* section (and `sens.w`
    value, if deviating from the default of 0.50).
  - Fix bug to re-enable setting `tree` to `"best.train"` or
    `"best.test"`.
  - Fix bug to show correct point labels in ROC curve panel.

&nbsp;

- Fix bugs and improve functionality of
  [`showcues()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/showcues.md):
  - Using current goal of object `x` as cue ranking criterion (rather
    than always using `wacc`).
  - Subtitle now shows `sens.w` value when `goal == 'wacc'`.
  - Cue legend now accommodates 0 \< `top` \< 10.
  - Remove redundant `data` argument (as `FFTrees` objects only contain
    cue training data).
  - Add `alt.goal` argument (to allow ranking cue accuracies by
    alternative goals).
  - Add `quiet` argument (to hide feedback messages).
  - Add subtitle (to signal current cue accuracy ranking criterion).

&nbsp;

- Improve version of
  [`summary.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/summary.FFTrees.md):
  - Print tree performance summary and goal information (on the
    console).
  - Return tree `definitions` and `stats` (as a list).

&nbsp;

- Fix a bug that forced reversals of final exits in the final node when
  manually creating FFTs with `my.tree` or
  [`fftrees_wordstofftrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/fftrees_wordstofftrees.md).

#### Minor changes

- Change tree statistics for test data from data frames to tibbles.
- Improve feedback on missing decision labels when creating FFTs from
  descriptions with `my.tree` or
  [`fftrees_wordstofftrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/fftrees_wordstofftrees.md).
- Deprecate the `store.data` argument of
  [`FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/FFTrees.md).

#### Details

- Change primary package maintainer to Hansjoerg Neth, but Nathaniel
  Phillips is still on board.
- Revise text, examples, and links in vignettes.
- Reduce clutter by recycling code and combining files.
- Cleanup of code and documentation.

------------------------------------------------------------------------

## FFTrees 1.6

**FFTrees** version 1.6.6 was released [on
CRAN](https://CRAN.R-project.org/package=FFTrees) \[on 2022-07-18\].

Changes since last release:

### 1.6.6

- Fix a bug causing
  [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md)
  to not display plots properly.

### 1.6.5

- Cleanup to get package back on CRAN after failed submission on July
  17, 2022.

### 1.6.4

- Cleanup to get package back on CRAN after failed submission on July
  16, 2022.

### 1.6.3

- Additional cleanup to get package back on CRAN after failed submission
  on July 12, 2022.

### 1.6.2

- Internal cleanup to get package back on CRAN.

### 1.6.1

- [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md)
  no longer saves graphic params changed in
  [`par()`](https://rdrr.io/r/graphics/par.html).
- `plot.FFTRrees()`: When `test = 'best.test'` and no test data are
  provided, the information text is no returned with
  [`message()`](https://rdrr.io/r/base/message.html) rather than
  [`print()`](https://rdrr.io/r/base/print.html).
- Deprecation notes of
  [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md)
  are now returned as warnings, not messages.

------------------------------------------------------------------------

## FFTrees 1.5

### 1.5.7

- Officially deprecate the `"max"` and `"zigzag"` algorithms.
- Minor cleanup throughout.

### 1.5.0

- Fix warnings for CRAN submission.
- `FFTrees` objects now have a nicer internal structure.
- Add tests throughout (finally).
- Extensive code cleanup, which should speed things up.
- New print method includes an ASCII confusion matrix.

------------------------------------------------------------------------

## FFTrees 1.4

### 1.4.0

- Big under the hood changes to make code more efficient (and prepare
  for C++). Code should be ~50% faster.
- Many inputs such as `cost.cues` and `cost.outcomes` are now specified
  as named lists to avoid confusion.
- New cost outputs separate costs from cues, outcomes, and total costs.
- Changes to input defaults for `goal` and `goal.chase`.

------------------------------------------------------------------------

## FFTrees 1.3

### 1.3.6

- Bug fixes.

### 1.3.5

- Bug fixes.

### 1.3.4

- Add class probability predictions with
  `predict.FFTrees(type = "prob")`.

- Update
  [`print.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/print.FFTrees.md)
  to display FFT [\#1](https://github.com/ndphillips/FFTrees/issues/1)
  ‘in words’ (from the `inwords(x)` function).

### 1.3.3

- Add `show.X` arguments to
  [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md)
  that allow turning on or turning off elements when plotting an
  `FFTrees` object.

- Add `label.tree`, `label.performance` arguments to
  [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md)
  that allow specifying plot (sub) labels.

- Fix a bug in passing an existing `FFTrees` object to a new call to
  [`FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/FFTrees.md).

### 1.3.0

- Many additional vignettes (e.g.; *Accuracy Statistics and Heart
  Disease Tutorial*) and updates to existing vignettes.

- Add `cost.outcomes` and `cost.cues` to allow specifying the cost of
  outcomes and cues. Also add a `cost` statistic throughout outputs.

- Add
  [`inwords()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/inwords.md),
  a function that converts an `FFTrees` object to words.

- Add `my.tree` argument to
  [`FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/FFTrees.md)
  that allows specifying an FFT verbally.  
  E.g.,
  `my.tree = 'If age > 30, predict True. If sex = {m}, predict False. Otherwise, predict True'`.

- Add positive predictive value `ppv`, negative predictive value `npv`
  and balanced predictive value `bpv`, as primary accuracy statistics
  throughout.

- Add support for two FFT construction algorithms from Martignon et
  al. (2008): `"zigzag"` and `"max"`. The algorithms are contained in
  the file `heuristic_algorithm.R` and can be implemented in
  [`FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/FFTrees.md)
  as arguments to `algorithm`.

------------------------------------------------------------------------

## FFTrees 1.2

### 1.2.3

- Add `sens.w` argument to allow differential weighting of sensitivities
  and specificities when selecting and applying trees.

- Fix bug in calculating importance weightings from `FFForest()`
  outputs.

### 1.2.0

- Change wording of statistics throughout package: `hr` (*hit rate*) and
  `far` (*false alarm rate*) (based on the classification frequency
  values `hi` and `fa`), are now `sens` for *sensitivity* and `spec` for
  *specificity* (1 $`-`$`far`), respectively.

- Deprecate the `rank.method` argument: Use `algorithm` instead.

- Add a `stats` argument to
  [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md).
  When `stats = FALSE`, only the tree will be plotted without reference
  to any statistical output.

- Group all competitive algorithm results (regression, cart, random
  forests, support vector machines) to the new `x.fft$comp` slot rather
  than a separate first level list for each algorithm. Also replaced
  separate algorithm wrappers with one general `comp_pred()` wrapper
  function.

- Add `FFForest()`, a function for creating forests of FFTs, and
  `plot.FFForest()`, for visualizing forests of FFTs. (This function is
  experimental and still in development.)

- Add random forests and support vector machines for comparison in
  [`FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/FFTrees.md)
  using the **randomForest** and **e1071** packages.

- Change logistic regression algorithm from the default
  [`glm()`](https://rdrr.io/r/stats/glm.html) version to `glmnet()` for
  a regularized version.

- [`predict.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/predict.FFTrees.md)
  now returns a vector of predictions for a specific tree rather than
  creating an entirely new `FFTrees` object.

- Enable plotting cue accuracies within
  [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md)
  by a `what = 'cues'` argument. (This replaces the former
  [`showcues()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/showcues.md)
  function.)

- Many cosmetic changes to
  [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md)
  (e.g.; gray levels, more distinct classification balls). Enable
  displaying or hiding results from competing algorithms by a `comp`
  argument.

- Bug-fixes:

  - Fix a bug in plotting levels without classifications.

------------------------------------------------------------------------

## FFTrees 1.1

### 1.1.7

- Trees can now use the same cue multiple times within a tree. To do
  this, set `rank.method = "c"` and `repeat.cues = TRUE`.

- Bug-fixes:

  - We now can (and should!) have a column of `NA` values for the
    criterion in test datasets to represent data where the criterion is
    unknown.
  - [`FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/FFTrees.md)
    now supports a single predictor (e.g.; `formula = diagnosis ~ age`)
    which previously failed.

### 1.1.6

- Streamline code to improve cohesion between functions. This may cause
  issues with `FFTrees` objects created with earlier versions of the
  package. They will need to be re-created.

- Add a clearer
  [`print.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/print.FFTrees.md)
  method to see important info about an `FFTrees` object in matrix
  format.

- Training and testing statistics are now in separate objects (e.g.,
  `data$train` vs. `data$test`) to avoid confusion.

- Bug-fixes:

  - [`predict.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/predict.FFTrees.md)
    now works much better by passing a new dataset (`data.test`) as a
    test dataset for an existing `FFTrees` object.

### 1.1.5

- Bug-fixes:
  - Plotting parameters `mar` and `layout` are now reset after running
    [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md)

### 1.1.4

- Bug-fixes:
  - Plotting no longer fails when there is only one branch in the tree.
  - Change `which.tree` argument in
    [`plot.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/plot.FFTrees.md)
    to `tree` to conform to blog posts.
  - [`predict.FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/predict.FFTrees.md)
    now works better with `tibble` inputs.
- Change the `fft` label to `FFTrees` throughout the package to avoid
  confusion with fast fourier transform. Thus, the main tree building
  function is now
  [`FFTrees()`](https://www.nathanieldphillips.co/FFTrees/dev/reference/FFTrees.md)
  and the new tree object class is `FFTrees`.

------------------------------------------------------------------------

\[File `NEWS.md` last updated on 2026-12-07.\]
