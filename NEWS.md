# biometryassist 1.5.2

## Major Changes

- New function `compare_transformations()` to compare response transformations for an `asreml` model. It refits the model under each transformation and compares their adjusted REML log-likelihoods, with an optional Box-Cox profile. (#211)
- New function `export_comparisons_to_excel()` to save the results of `multiple_comparisons()`, `pairwise_comparisons()` and `reference_comparisons()` to an Excel workbook, one sheet per call. The workbook is created if it doesn't exist and is otherwise updated in place, replacing any sheet of the same name. (#209)
- New vignette, "Model Fitting Using the Sample Variogram", describing variograms and how to interpret them, thanks to @William-Pincombe. (#11)

## Bug Fixes

- `resplot(call = TRUE)` no longer shows the starting values that `update()` adds to an `asreml` model's call (`G.param = <model>$G.param`, `R.param = ...`). Previously these appeared whenever the model was named anything other than `model.asr`. Starting-value tables you supply yourself are still shown, since they change the model. (#207)
- `autoplot()` for `reference_comparisons()` output no longer loses the significance asterisks when the y-axis labels are changed with `scale_y_discrete()`. The asterisks are now drawn as a plot layer and are slightly larger; on unfaceted plots they sit beside the level labels inside the plot area. (#204)
- Fixed test failures reported by CRAN after sommer 4.5 moved the `verbose` argument of `mmes()` into `mmes_control()`. The tests now work with sommer versions before and after this change; package code was not affected. (#210)

# biometryassist 1.5.1

## Minor Changes

- Added citation information: `citation("biometryassist")` now gives the package citation, including its CRAN DOI, and the repository includes a `CITATION.cff` generated from the package metadata. (#194, #196)
- `reference_comparisons()` now uses the exact Dunnett test whenever all comparisons share a common degrees of freedom (e.g. single-stratum `aovlist` and balanced `lmer()` models), instead of falling back to Holm for any model that reports degrees of freedom per comparison.
- The package startup message, licence and documentation now refer to Adelaide University.
- `multiple_comparisons()`, `pairwise_comparisons()` and `reference_comparisons()` now work with `asreml` models whose terms use ASReml-R special functions, such as `at()` in the fixed model or `diag()`, `fa()`, `us()` and `vm()` in the random model. (#198)
- The `predictions` returned by `multiple_comparisons()` no longer include a `df` column for `aov` and `lm` models, so the output is the same for every model type.

## Bug Fixes

- `use_template()` now copies the requested package template as expected. Previously it always copied `mixed_model_template.R`. (#188)
- Fixed the argument order in the `export_design_to_excel()` examples, which are now runnable. (#189, #197)
- `multiple_comparisons()`, `pairwise_comparisons()` and `reference_comparisons()` now use the correct pairwise contrast degrees of freedom for `nlme::lme()` models rather than those of the individual means. In `multiple_comparisons()` this gave too-large HSD values; results now match equivalent `aov()` and `lmer()` fits. (#190)
- Fixed the standard errors of difference (and degrees of freedom) being assigned to the wrong pairs for models with four or more treatment levels that use `emmeans` (`aovlist`, `lmer()`, `nlme::lme()`, `afex` and `glmmTMB`). This affected the p-values, HSD and letter groups from `multiple_comparisons()` for unbalanced data; balanced designs were not affected. (#193)
- `multiple_comparisons()` no longer errors when a treatment level is aliased in models that use `emmeans` (`aovlist`, `lmer()`, `nlme::lme()`, `afex` and `glmmTMB`). (#195)
- The warning given when the comparison functions fall back to the residual degrees of freedom for an `asreml` model now always names the `classify` term; previously the term name could be missing.
- `multiple_comparisons()` no longer errors with "subscript out of bounds" when ASReml-R's `levels` argument is used to predict a subset of levels for an `asreml` model.
- `multiple_comparisons()` confidence intervals (`int.type = "ci"`) now use the degrees of freedom of each predicted mean, rather than the largest pairwise-comparison degrees of freedom, and `int.type = "tukey"` now uses the smallest comparison degrees of freedom for each mean. Intervals were too narrow for multi-stratum models (`aovlist`, `afex`, `lmer()`, `nlme::lme()` and `asreml` `at()` terms); single-stratum models are not affected. (#199)

# biometryassist 1.5.0

## Major Changes

- `multiple_comparisons()`: the `plot`, `label_height`, `rotation`, `save`, and `savename` arguments are now **deprecated** and will be removed in a future version. Use `autoplot(<result>)` for plotting (pass `label_height` and `rotation` there), and `write.csv(result$predictions, "file.csv")` for saving. The `pred`, `order`, and `pred.obj` arguments were deprecated in 1.1.0 or earlier and have now been **removed**.
- `multiple_comparisons()` gains an `adjust` argument to choose the p-value adjustment method (any `stats::p.adjust()` method, in addition to the default Tukey's HSD), and a `by` argument to run comparisons independently within groups.
- Added support for `aovlist` and `nlme::lme()` models in `multiple_comparisons()`. (#107)
- Broadened model-engine support across both workflows to bring `resplot()` and the comparison functions (`multiple_comparisons()`, `pairwise_comparisons()`, `reference_comparisons()`) closer to parity:
    - The comparison functions now support `afex` (`afex_aov`), `glmmTMB`, and sommer's `mmes()` models. `glmmTMB` predictions are on the link scale with asymptotic degrees of freedom (supply `trans` to back-transform); sommer `mmes()` predictions and SEDs come from sommer's native `predict()`, also with asymptotic degrees of freedom.
    - `resplot()` now supports multi-stratum `aov` models fitted with `Error()` (`aovlist`, one panel per error stratum), `afex_aov` models, and Gaussian-family `glmmTMB` models.
    - `lme4breeding::lmebreed()` (relationship-based mixed) models are supported by both workflows: they carry class `lmerMod` and are handled by the existing `lmerMod` methods. Comparisons correctly reflect the relationship structure (validated against ASReml-R), using Kenward-Roger degrees of freedom.
    - Deliberate boundaries (with informative errors): ARTool (`art`) and sommer's legacy `mmer` models are not available for the comparison functions (ART uses aligned ranks — use `ARTool::art.con()`; refit `mmer` with `sommer::mmes()`), though both remain supported by `resplot()`. Non-Gaussian `glmmTMB` models are not valid for `resplot()`'s normal-Q-Q diagnostic and point to `DHARMa::simulateResiduals()` instead.
- New function `pairwise_comparisons()` to test selected pairwise differences (or general linear contrasts) between predicted means, returning a tidy table of estimates, predicted means and multiplicity-adjusted p-values, with a forest plot via `autoplot()`.
- New function `reference_comparisons()` to compare every level against a single reference (control) level, using an exact Dunnett test by default. It returns a means-centric table (each level's mean, the reference mean and the adjusted difference) and a means plot via `autoplot()`.

## Minor Changes

- Added the ability to add buffers or double buffers around blocks. (#169)
- `design()` gains a `plot_numbers` argument to add a `plot_number` column to the design, numbered either sequentially or in a serpentine pattern. Buffer plots are numbered alongside treatment plots. (#58)
- `autoplot()` for `multiple_comparisons()` output gains several new options (thanks to Michael Mumford, #161): `type = "line"` joins the means with a line; `include_errorbar` and `include_lettering` toggle the error bars and significance letters; `errorbar_type = "hsd"` draws a single Tukey's HSD reference bar instead of per-mean intervals; and `trans_scale = TRUE` plots back-transformed means on the model (transformed) scale with an exact back-transformed secondary axis.
- Added a vignette, "Choosing and interpreting multiple comparisons", introducing `pairwise_comparisons()` and `reference_comparisons()` alongside `multiple_comparisons()` and giving guidance on choosing a multiplicity adjustment.

## Bug Fixes

- Fixed `install_asreml()` failing to install ASReml-R on macOS because the download link was constructed incorrectly. (#163)
- Fixed the skeletal ANOVA table not showing two-way interactions for three-way factorial designs. (#171)
- Colours are now consistent between designs plotted with `autoplot()` and those exported with `export_design_to_excel()`. (#170)
- `export_design_to_excel()` is now less fragile. It accepts both design objects and data frames as input, and alternative names for the row and column columns. (#168, #172)
- Fixed `resplot()` reporting the wrong number of residual points for `asreml` models. (#167)

# biometryassist 1.4.0

## Major Changes

- Deprecated `des_info()`. This function has been superseded by `design()`, and will be removed in a future version.
- Implemented `arcsin` transformation handling in `multiple_comparisons()`. (#60)
- Added a vignette demonstrating how to add orientation information to design plots. (#126)
- Major refactoring of `design()` in preparation for moving to a new backend. No user-facing changes. (#102)
- Added strip-plot designs. (#134)
- `multiple_comparisons()` can now output the matrix of p-values. This required changing the output object to a list, but printing to the console and `autoplot()` still work as before. (#22)

## Minor Changes

- Added interval type `"none"` to `multiple_comparisons()`. (#125)
- Added a print method for `satab()` so its output is consistent. (#133)
- Switched from `cowplot` to `patchwork` to speed up `resplot()` and `variogram()`. (#29)
- Added and refactored tests throughout to reach 100% test coverage and speed up the test suite. (#104, #135, #143, #144, #148)
- Added ASReml-R downloads for more operating systems and versions. (#158)

## Bug Fixes

- Fixed hex colours not working with `export_design_to_excel()`. (#124)
- Fixed buffers not being plotted when they are added after the design is created. (#123)
- Fixed `install_asreml()` throwing an error when more than one new version is available. (#122)
- Fixed `calculate_differences()` clashing with the MuMIn package. (#131)

# biometryassist 1.3.3

## Bug Fixes

- Fixed test failures reported by CRAN after the ggplot2 4.0.0 release.

# biometryassist 1.3.2

## Bug Fixes

- Updated tests and histograms for compatibility with the upcoming ggplot2 release.
- Fixed very small standard errors producing plots with missing upper or lower confidence limits, because the SE was rounded to zero. (#119)
- Fixed rotated axis labels overlapping the plot area. (#113)

# biometryassist 1.3.1

## Bug Fixes

- Updated for compatibility with the upcoming ggplot2 release. (#111)

# biometryassist 1.3.0

## Major Changes

- Switched to using S3 methods for `resplot()` to enable easier expansion to different models in future. (#100)
- New function `export_design_to_excel()` to write a design data frame to an Excel file, rather than only a graphical plot. (#74)
- Added a new comparison interval type to `multiple_comparisons()`. `int.type = "tukey"` creates comparison intervals using Tukey's distribution rather than the _t_-distribution of a regular confidence interval. This addresses the confusion when intervals don't overlap but share letters. (#66)

## Minor Changes

- `multiple_comparisons()` now checks the model for transformations of the response that haven't been supplied. (#83)
- Added a `"verbose"` option to the `quiet` argument of `install_asreml()` to give more detailed output when required. (#81)
- Added the ability to group multiple residual plots and variograms into a single grid via a `onepage` argument. (#73)
- Buffer plots are now included in the design data frame, rather than only in the plotting logic. (#68)

## Bug Fixes

- Fixed a bug introduced in v1.2.2 where arguments weren't passed through properly to `asreml()`. (#98)
- Fixed a bug that broke the messages about deprecated arguments in `resplot()`. (#97)
- Fixed a long-standing bug where `logl_test()` would run even if random terms were given in `resid`. (#7)

# biometryassist 1.2.2

## Major Changes

- Switched to using S3 methods to get predictions in `multiple_comparisons()` to enable easier expansion to different models in future. (#92)

## Minor Changes

- Added the ability to produce column plots from `multiple_comparisons()`. (#90)
- Added an option to `multiple_comparisons()` to disable letter comparisons. (#85)
- Enabled custom colour palettes for design plots. (#84)

## Bug Fixes

- Fixed CRAN warnings caused by changes in the sommer package. (#89)
- Fixed errors from `shapiro.test()` within `resplot()` when there are too many data points. (#87)
- Fixed `heat_map()` not working properly with factor columns. (#86)
- Fixed the split-plot design data frame missing required columns. (#82)

# biometryassist 1.2.1

## Bug Fixes

- The new `summary_graph()` function was accidentally left out of the CRAN submission.

# biometryassist 1.2.0

## Major Changes

- New functions `summary_graph()` (#75) and `heat_map()` (#19).
- `autoplot.design()` now accepts arbitrary `row`, `column`, `block` and `treatment` columns, enabling more general plotting of designs. (#28)

## Minor Changes

- Added the ability to plot designs with buffer plots. (#68)
- `install_asreml()` now checks whether a later version is available before downloading.
- `autoplot.design()` now accepts column names via non-standard evaluation.

# biometryassist 1.1.3

## Bug Fixes

- Improved checking of column names in data provided to `multiple_comparisons()`, to prevent errors. (#53)
- Updated `install_asreml()` to work on ARM-based macOS devices. (#54)
- Added a vignette with instructions for installing ASReml-R. (#55)
- `variogram()` now works with `dsum()` models (i.e. MET models). (#61)

# biometryassist 1.1.2

## Bug Fixes

- Fixed a bug introduced by a change in names in `predictmeans()`. (#50)
- Added a check for a missing `ar1()` component in `variogram()`. (#49)
- Added an error check for terms provided to `multiple_comparisons()` in the wrong order via `classify`. (#48)
- `multiple_comparisons()` now checks whether the model needs the `present` argument passed to `predict.asreml()`. (#41)

# biometryassist 1.1.1

## Minor Changes

- `multiple_comparisons()` now accepts power transformations and automatically back-transforms them. Its new `power` argument gives the transformation power applied in the model, enabling more general Box-Cox transformations. (#36)
- `multiple_comparisons()` no longer errors when the `trans` argument is supplied without `offset`. It now gives a warning and sets `offset` to 0. (#37)
- Added an option to turn off the startup message and version check: add `options(biometryassist.check = FALSE)` to your `.Rprofile` file. Partially fixes #6.
- Added new colour-blind friendly palettes. (#39)

## Bug Fixes

- Updated the required version of rlang (>= 1.0.0).
- Fixed labels and the x-axis not being able to be rotated independently in `autoplot.mct()`. (#35)
- Fixed treatment columns not being determined correctly in `multiple_comparisons()`. (#33)
- Fixed variograms displaying grey values where `NA`s were produced. (#24, #25)
- Fixed warnings that would have been introduced by the forthcoming version of ggplot2. (#42)

# biometryassist 1.1.0

## Major Changes

- `multiple_comparisons()` no longer requires calls to `predict.asreml()` to be passed into the function, as the predicted values are now calculated internally. Additional arguments can be passed to `predict.asreml()` via the `...` argument. (#27)

## Minor Changes

- The `order` argument of `multiple_comparisons()` has been deprecated in favour of a new argument `descending`. This takes logical (`TRUE` or `FALSE`) values only, so `default` is no longer possible as it was producing incorrect results. (#8)
- `resplt()` has been deprecated in favour of `resplot()` and will be removed in a future version. (#20)
- `logl_test()` no longer outputs warnings about lack of convergence. (#17)

## Bug Fixes

- Aliased levels are now printed properly in `multiple_comparisons()`. (#14)
- `R.param` and `G.param` are removed from the `asreml()` call shown by `resplot()` if not explicitly provided. (#21)
- Fixed `install_asreml()` not working on macOS Monterey. (#16)

# biometryassist 1.0.0

## Minor Changes

- `mct.out()` has been renamed to `multiple_comparisons()`.
- `logl.test()` has been renamed to `logl_test()`.
- `des.info()` has been renamed to `des_info()`.

## Previous versions

For changes prior to biometryassist 1.0.0 see the BiometryTraining package at https://biometryhub.github.io/BiometryTraining/news/index.html.
