
# FFTrees 2.1.0.9006

This is the current development version of **FFTrees** at <https://github.com/ndphillips/FFTrees>. 

Changes since last release: 


<!-- Major: --> 

## Major changes

- Restore the rounding of numeric cue threshold values (from earlier versions) via a consistent `digits` parameter: 
    - `FFTrees()` gains a `digits` argument (Default: `digits = 2`) whose value is stored as `x$params$digits` 
    and passed along with the `FFTrees` object `x`. 
    - `fftrees_cuerank()` and `fftrees_ffttowords()` now use `x$params$digits` (by default) to round numeric cue thresholds. 


<!-- Minor: --> 

## Minor changes

- Deprecate the `rounding` argument (in `FFTrees()` and `fftrees_cuerank()`) in favor of the consistent `digits` argument. 
When `rounding` is still provided, its value is used as `digits` (with a deprecation warning). 

- Unify the internal cost sign convention: `add_stats()` now reports `cost`/`cost_dec` as positive magnitudes (consistent with `classtable()`), and cue/tree selection (`fftrees_cuerank()` and `fftrees_grow_fan()`) now explicitly minimizes `cost` 
(i.e., maximizes cost efficiency); FFTs selected are unchanged. 

- Replace **testthat** expectations in package functions by faster base R checks, so that **testthat** is now only suggested (rather than imported). Some error messages have changed. 


<!-- Details: --> 

## Details

<!-- Bug fixes: --> 

Fix minor bugs:

- Fix a bug in `fact_clean()`, which compared a per-row vector to a scalar (via `all.equal()`) and thus removed _all_ test cases whenever the test set had more than one row; it now drops only cases with factor values that were not seen in the training data; 
- Fix `edit_nodes()` assigning values to wrong nodes when some `nodes` are missing from the FFT; 
- Fix feedback messages of `select_nodes()` and `add_nodes()`; 
- Fix errors for spelled-out `numthresh.method` values (e.g., `"median"`) and for `showcues()` without an `FFTrees` object; 
- A `my.goal.fun` lacking some of `hi, fa, mi, cr` now yields a warning (not an error); 
- `classtable()` now stops on vectors of unequal length; 
- Remove dead code in `summary.FFTrees()` that referenced an undefined `params_num` variable and raised an error when summarizing a `FFTrees` object with a weighted-accuracy goal (e.g., `sens.w != .50`, or `goal = "wacc"`). 


<!-- Package maintenance: --> 

Maintenance:  

- Improve test suite to boost speed and raise code coverage beyond 90%; 
- Remove some debugging output when handling `NA` values in the criterion; 
- Update documentation and examples. 



<!-- Previous versions: --> 

------ 

# FFTrees 2.1.0

**FFTrees** version 2.1.0 was released [on CRAN](https://CRAN.R-project.org/package=FFTrees) [on 2025-09-03]. 
This version reduces non-essential functionality, increases robustness, and fixes some bugs. 


## Breaking changes

- Deprecate all applications of non-FFT competitive algorithms (i.e., LR, SVM, RF) in FFT creation. 
From now on, consider using dedicated packages (such as **parsnip** or **tidymodels**) to create and evaluate these models.


## Major changes

- Add support for handling `NA` values. 


## Minor changes

Plotting FFTs: 

- `plot.FFTrees()` now labels row of 2x2 confusion matrix as "Prediction" when using "test" data. 
- `plot.FFTrees()` now has a `truth.labels` argument which, if set, distinguishes labels of true (signal vs. noise) cases from decision outcomes. 
- `plot.FFTrees()` now has a `grayscale` argument which, if TRUE, creates a gray scale plot. 

<!-- Costs: --> 

Decision costs:

- Increase value of `cost_cues_default` from 0 to 1, so that default cue costs correspond to `mcu`. 


## Details

<!-- Package maintenance: --> 

Maintenance: 

- Fix a bug for missing plot title;  
- Add `@aliases FFTrees-package` to documentation of main `FFTrees()` function; 
- Remove redundant `data_old` folder. 


<!-- Development version: --> 

The current development version of **FFTrees** is available at <https://github.com/ndphillips/FFTrees>. 


<!-- Previous versions: --> 

------ 

# FFTrees 2.0.0

**FFTrees** version 2.0.0 was released [on CRAN](https://CRAN.R-project.org/package=FFTrees) [on 2023-06-06]. 
This version adds functionality, improves consistency, and increases robustness.

<!-- Log of changes: --> 

Changes since last release: 

<!-- Major: --> 

## Major changes 

<!-- gfft: Converting and manipulating FFTs --> 

- Enable conversions between tree definition formats and manipulating FFT definitions:
    - tree definition and conversion functions: `get_fft_df`, `read_fft_df`, `write_fft_df`, `add_fft_df` 
    - tree trimming functions: `add_nodes`, `drop_nodes`, `edit_nodes`, `flip_exits`, `reorder_nodes`, `select_nodes`


<!-- Growing FFTs: Stopping rules: --> 

- Growing FFTs: 
   - enable `stopping.rule = "statdelta"` 
   - fix a bug in `fftrees_grow_fan()` that prevented `ifan` algorithm from stopping 
   when finding a perfect FFT (given the current `goal.chase` parameter)  


<!-- NA handling: --> 

- Handling missing inputs (`NA` values) in data:
    - `NA` values in categorical (i.e., character/factor/logical) predictors are treated as `<NA>` factor levels  
    - `NA` values in numeric predictors are either _ignored_ (by default) or 
    _imputed_ (as the mean of the corresponding predictor) when creating and using FFTs to decide/predict (if possible) 
    - `NA` values in the criterion variable are yet to be dealt with 
    

<!-- Minor: --> 

## Minor changes 

- Add utility functions (and corresponding verification functions): 
    - `get_best_tree()` retrieves the ID of the best tree in an `FFTrees` object (given `goal`) 
    - `get_exit_type()` converts a vector of exit descriptions into FFT exits (given `exit_types`) 
    - `get_fft_df()` retrieves the tree definitions of an `FFTrees` object 
    
- Add cost information when printing FFTs (with `print.FFTrees()`). 
- Improve user feedback (by making `quiet` a list with four options). 
- Increase vocabulary for interpreting verbal FFT descriptions (using `my.tree`). 
- Improve documentation of included data (e.g., in `FFTrees.guide()`). 


<!-- Details: --> 

## Details 

- Add global constants and utility functions. 
- Add progress bar of **cli** package (removing dependency on **progress**). 
- Add `exit_types` as global constant. 
- Improve data cleaning (consistent for training and test data). 
- Revise documentation, vignettes, and tests. 


<!-- Previous versions: --> 

------ 

# FFTrees 1.9


## 1.9.0

**FFTrees** version 1.9.0 was released [on CRAN](https://CRAN.R-project.org/package=FFTrees) [on 2023-02-08]. 
Apart from adding functionality and fixing minor bugs, this version improves consistency, robustness, and transparency. 

<!-- Log of changes: --> 

Changes since last release: 

<!-- Major: --> 

### Major changes 

- Enable optimizing for a user-defined `my.goal` on cue and tree levels (as defined by `my.goal.fun`). 
- Enable optimizing for `dprime` on cue and tree levels (by using `"dprime"` as `goal.threshold`, `goal.chase`, or `goal` values). 
- Increase vocabulary for interpreting verbal FFT descriptions (using `my.tree`). 
- Improve `summary.FFTrees()` function: 
    - Include current goal and cost values (if `"cost"` occurs in goals). 
    - Include criterion base rates (in performance statistics on train and test data). 

<!-- Minor: --> 

### Minor changes 

- Include `dprime` values in cue level statistics (`x$cues$thresholds` and `x$cues$stats`). 
- Include `dprime` values in competition statistics (`x$competition$train` and `x$competition$test`). 
- Improve user feedback on combinations of goal and cost values. 
- Prepare for modular tree translation and editing functions (`util_gfft.R`). 
- Prepare for global tree notation separator (`fft_node_sep`). 
- Add decision outcome and cue costs to `asif_results` (in `fftrees_grow_fan()`). 

<!-- Details: --> 

### Details 

- Add verification functions (for checking integrity of objects and validity of inputs). 
- Deprecate the `rounding` argument of `FFTrees()`. 
- Re-arrange arguments of key functions (`FFTrees()` and `fftrees_create()`) by functionality. 
- Re-arrange and cleaned code (in main and helper functions). 
- Re-define local constants as global constants (in `util_const.R`). 
- Revise status badges in `README`. 
- Tweak plotting parameters. 
- Fix minor bugs and revise vignettes. 


<!-- Previous versions: --> 

------ 

# FFTrees 1.8  


## 1.8.0

**FFTrees** version 1.8.0 was released [on CRAN](https://CRAN.R-project.org/package=FFTrees) [on 2023-01-06]. 
This version mostly extends and improves existing functionality. 

<!-- Log of changes: --> 

Changes since last release: 


### Major changes

- Enable manually defining FFTs with `tree.definitions` or using FFTs of `object` in `FFTrees()`. 
- Enable setting `goal = 'dprime'` to select FFTs in `FFTrees()`. 
- Add and improve user feedback (when `quiet = FALSE`). 


<!-- Minor: --> 

### Minor changes 

- Plotting FFTs with `plot.FFTrees()`:
    - Show `n.per.icon` legend when `what = 'icontree'`. 
    - Bug fix: Removed clipping of titles and labels.
    - Tweak spacing parameters.

<!-- Blank line. --> 

- Trimm white space from elements in tree definitions (in `fftrees_apply.R`). 

- Add check that cues occur in current data (in `verify_all_cues_in_data()`). 


<!-- Details: --> 

### Details 

- Remove `anova` from **stats** imports.  
- Replace `expect_is()` by more precise **testthat** inheritance functions. 
- Replace **crayon** package by **cli** package. 
- Revise documentation and vignettes. 
- Fix minor bugs and revise code to increase robustness. 


<!-- Previous versions: --> 

------ 

# FFTrees 1.7  

## 1.7.5

**FFTrees** version 1.7.5 was released [on CRAN](https://CRAN.R-project.org/package=FFTrees) [on 2022-09-15]. 
This version contains mostly bug fixes, but also improves and revises existing functionality. 

<!-- Log of changes: --> 

Changes since last release: 

### Major changes

- Add distinctions between FFTs that "decide" vs. "predict" by using corresponding labels in plots and verbal descriptions. 

- Improve plotting and printing FFTs (with `plot.FFTrees()` and `print.FFTrees()`): 

    - Add new plotting options (e.g., `what = 'all'` vs. `what = 'tree'` and `what = 'icontree'`). 
    - Add distinction in header of icon guide between FFTs that "decide" (for training data) vs. "predict" (for test data). 
    - Enable applying a tree to new test data when providing a data frame as `data`. 
    - Enable passing some graphical parameters (e.g., `col`, `font`, `adj`) to text of panel titles. 
    - Return an invisible `FFTrees` object `x` (to allow re-assigning to global `x` when using new test data). 
    
<!-- Minor: --> 

### Minor changes 

- Add `wacc` to measures computed for competing algorithms. 

- Plotting with `plot.FFTrees()`: 
    - Adjust space for title to width of `main` argument.
    - Deprecate the `stats` argument. 
    - Move utility functions to `helper_plot.R`. 

<!-- Details: --> 

### Details 

- Revise documentation and vignettes.
- Rename internal functions and variables.

<!-- Previous: --> 


## 1.7.0 

**FFTrees** version 1.7.0 was released [on CRAN](https://CRAN.R-project.org/package=FFTrees) [on 2022-08-31]. 
This version contains numerous bug fixes and improves or revises existing functionality. 

<!-- Log of changes: --> 

Changes since last release: 


### Major changes

<!-- print.FFTrees(): --> 

- Improve functionality of `print.FFTrees()`:
    - Add `data` argument to print an FFT's training performance (by default) or prediction performance (when test data is available). 
    - Enable setting `tree` to `"best.train"` or `"best.test"` (as when plotting FFTs).  
    - Reporting `bacc` or `wacc` in _Accuracy_ section (and `sens.w`, if deviating from the default of 0.50). 
    - Improve readability of 2x2 confusion table (by right-justifying digits). 
    - Move cost information from _Accuracy_ to _Speed, Frugality, and Cost_ section. 

<!-- plot.FFTrees(): --> 

- Fix bugs and improve functionality of `plot.FFTrees()`: 
    - Improve plot for `what = 'ROC'` analogous to `what = 'cues'`. 
    - Reporting `bacc` or `wacc` in _Accuracy_ section (and `sens.w` value, if deviating from the default of 0.50). 
    - Fix bug to re-enable setting `tree` to `"best.train"` or `"best.test"`.
    - Fix bug to show correct point labels in ROC curve panel. 
    
<!-- showcues(): --> 

- Fix bugs and improve functionality of `showcues()`: 
    - Using current goal of object `x` as cue ranking criterion (rather than always using `wacc`).
    - Subtitle now shows `sens.w` value when `goal == 'wacc'`.
    - Cue legend now accommodates 0 < `top` < 10.
    - Remove redundant `data` argument (as `FFTrees` objects only contain cue training data).
    - Add `alt.goal` argument (to allow ranking cue accuracies by alternative goals).
    - Add `quiet` argument (to hide feedback messages).
    - Add subtitle (to signal current cue accuracy ranking criterion).

<!-- summary.FFTrees(): --> 

- Improve version of `summary.FFTrees()`:
    - Print tree performance summary and goal information (on the console). 
    - Return tree `definitions` and `stats` (as a list). 

<!-- fftrees_wordstofftrees(): --> 

- Fix a bug that forced reversals of final exits in the final node when manually creating FFTs with `my.tree` or `fftrees_wordstofftrees()`.


<!-- Minor: --> 

### Minor changes 

- Change tree statistics for test data from data frames to tibbles.
- Improve feedback on missing decision labels when creating FFTs from descriptions with `my.tree` or `fftrees_wordstofftrees()`. 
- Deprecate the `store.data` argument of `FFTrees()`. 


<!-- Details: --> 

### Details 

- Change primary package maintainer to Hansjoerg Neth, but Nathaniel Phillips is still on board.
- Revise text, examples, and links in vignettes.
- Reduce clutter by recycling code and combining files.
- Cleanup of code and documentation.



<!-- Previous versions: --> 

------ 

# FFTrees 1.6

**FFTrees** version 1.6.6 was released [on CRAN](https://CRAN.R-project.org/package=FFTrees) [on 2022-07-18].

<!-- Log of changes: --> 

Changes since last release: 


## 1.6.6

- Fix a bug causing `plot.FFTrees()` to not display plots properly.


## 1.6.5

- Cleanup to get package back on CRAN after failed submission on July 17, 2022. 


## 1.6.4

- Cleanup to get package back on CRAN after failed submission on July 16, 2022. 


## 1.6.3

- Additional cleanup to get package back on CRAN after failed submission on July 12, 2022. 


## 1.6.2

- Internal cleanup to get package back on CRAN.


## 1.6.1

- `plot.FFTrees()` no longer saves graphic params changed in `par()`. 
- `plot.FFTRrees()`: When `test = 'best.test'` and no test data are provided, the information text is no returned with `message()` rather than `print()`. 
- Deprecation notes of `plot.FFTrees()` are now returned as warnings, not messages. 


------ 

# FFTrees 1.5


## 1.5.7

- Officially deprecate the `"max"` and `"zigzag"` algorithms. 
- Minor cleanup throughout. 


## 1.5.0

- Fix warnings for CRAN submission. 
- `FFTrees` objects now have a nicer internal structure.
- Add tests throughout (finally). 
- Extensive code cleanup, which should speed things up.
- New print method includes an ASCII confusion matrix. 


------ 

# FFTrees 1.4


## 1.4.0

- Big under the hood changes to make code more efficient (and prepare for C++). Code should be ~50% faster.
- Many inputs such as `cost.cues` and `cost.outcomes` are now specified as named lists to avoid confusion.
- New cost outputs separate costs from cues, outcomes, and total costs.
- Changes to input defaults for `goal` and `goal.chase`.


------ 

# FFTrees 1.3


## 1.3.6

- Bug fixes.


## 1.3.5

- Bug fixes.


## 1.3.4

- Add class probability predictions with `predict.FFTrees(type = "prob")`. 

- Update `print.FFTrees()` to display FFT #1 'in words' (from the `inwords(x)` function). 


## 1.3.3

- Add `show.X` arguments to `plot.FFTrees()` that allow turning on or turning off elements when plotting an `FFTrees` object.

- Add `label.tree`, `label.performance` arguments to `plot.FFTrees()` that allow specifying plot (sub) labels. 

- Fix a bug in passing an existing `FFTrees` object to a new call to `FFTrees()`.


## 1.3.0

- Many additional vignettes (e.g.; _Accuracy Statistics and Heart Disease Tutorial_) and updates to existing vignettes.

- Add `cost.outcomes` and `cost.cues` to allow specifying the cost of outcomes and cues. Also add a `cost` statistic throughout outputs.

- Add `inwords()`, a function that converts an `FFTrees` object to words.

- Add `my.tree` argument to `FFTrees()` that allows specifying an FFT verbally.  
E.g., `my.tree = 'If age > 30, predict True. If sex = {m}, predict False. Otherwise, predict True'`.

- Add positive predictive value `ppv`, negative predictive value `npv` and balanced predictive value `bpv`, as primary accuracy statistics throughout.

- Add support for two FFT construction algorithms from Martignon et al. (2008): `"zigzag"` and `"max"`. 
The algorithms are contained in the file `heuristic_algorithm.R` and can be implemented in `FFTrees()` as arguments to `algorithm`.


------ 

# FFTrees 1.2


## 1.2.3

- Add `sens.w` argument to allow differential weighting of sensitivities and specificities when selecting and applying trees.

- Fix bug in calculating importance weightings from `FFForest()` outputs.


## 1.2.0

- Change wording of statistics throughout package: 
`hr` (_hit rate_) and `far` (_false alarm rate_) (based on the classification frequency values\ `hi` and\ `fa`), are now `sens` for _sensitivity_ and `spec` for _specificity_ (1 $-$ `far`), respectively. 

- Deprecate the `rank.method` argument: Use `algorithm` instead.

- Add a `stats` argument to `plot.FFTrees()`. When `stats = FALSE`, only the tree will be plotted without reference to any statistical output.

- Group all competitive algorithm results (regression, cart, random forests, support vector machines) to the new `x.fft$comp` slot rather than a separate first level list for each algorithm. Also replaced separate algorithm wrappers with one general `comp_pred()` wrapper function.

- Add `FFForest()`, a function for creating forests of FFTs, and `plot.FFForest()`, for visualizing forests of FFTs. (This function is experimental and still in development.) 

- Add random forests and support vector machines for comparison in `FFTrees()` using the **randomForest** and **e1071** packages.

- Change logistic regression algorithm from the default `glm()` version to `glmnet()` for a regularized version.

- `predict.FFTrees()` now returns a vector of predictions for a specific tree rather than creating an entirely new `FFTrees` object.

- Enable plotting cue accuracies within `plot.FFTrees()` by a `what = 'cues'` argument. (This replaces the former `showcues()` function.) 

- Many cosmetic changes to `plot.FFTrees()` (e.g.; gray levels, more distinct classification balls). 
Enable displaying or hiding results from competing algorithms by a `comp` argument.

- Bug-fixes: 
    - Fix a bug in plotting levels without classifications.


------ 

# FFTrees 1.1


## 1.1.7

- Trees can now use the same cue multiple times within a tree. To do this, set `rank.method = "c"` and `repeat.cues = TRUE`.

- Bug-fixes: 
   - We now can (and should!) have a column of `NA` values for the criterion in test datasets to represent data where the criterion is unknown.
   - `FFTrees()` now supports a single predictor (e.g.; `formula = diagnosis ~ age`) which previously failed.


## 1.1.6

- Streamline code to improve cohesion between functions. This may cause issues with `FFTrees` objects created with earlier versions of the package. They will need to be re-created.
- Add a clearer `print.FFTrees()` method to see important info about an `FFTrees` object in matrix format.
- Training and testing statistics are now in separate objects (e.g., `data$train` vs. `data$test`) to avoid confusion.

- Bug-fixes:  
    - `predict.FFTrees()` now works much better by passing a new dataset (`data.test`) as a test dataset for an existing `FFTrees` object.


## 1.1.5

- Bug-fixes:  
    - Plotting parameters `mar` and `layout` are now reset after running `plot.FFTrees()`


## 1.1.4

- Bug-fixes:  
    - Plotting no longer fails when there is only one branch in the tree.
    - Change `which.tree` argument in `plot.FFTrees()` to `tree` to conform to blog posts.
    - `predict.FFTrees()` now works better with `tibble` inputs.
    
- Change the `fft` label to `FFTrees` throughout the package to avoid confusion with fast fourier transform. 
Thus, the main tree building function is now `FFTrees()` and the new tree object class is `FFTrees`. 


<!-- footer: --> 

------ 

[File `NEWS.md` last updated on 2026-12-07.]

<!-- eof. -->
