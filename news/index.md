# Changelog

## biometryassist 1.5.2

CRAN release: 2026-12-04

### Major Changes

- New function
  [`compare_transformations()`](https://biometryhub.github.io/biometryassist/reference/compare_transformations.md)
  to compare response transformations for an `asreml` model. It refits
  the model under each transformation and compares their adjusted REML
  log-likelihoods, with an optional Box-Cox profile.
  ([\#211](https://github.com/biometryhub/biometryassist/issues/211))
- New function
  [`export_comparisons_to_excel()`](https://biometryhub.github.io/biometryassist/reference/export_comparisons_to_excel.md)
  to save the results of
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md),
  [`pairwise_comparisons()`](https://biometryhub.github.io/biometryassist/reference/pairwise_comparisons.md)
  and
  [`reference_comparisons()`](https://biometryhub.github.io/biometryassist/reference/reference_comparisons.md)
  to an Excel workbook, one sheet per call. The workbook is created if
  it doesn’t exist and is otherwise updated in place, replacing any
  sheet of the same name.
  ([\#209](https://github.com/biometryhub/biometryassist/issues/209))
- New vignette, “Model Fitting Using the Sample Variogram”, describing
  variograms and how to interpret them, thanks to
  [@William-Pincombe](https://github.com/William-Pincombe).
  ([\#11](https://github.com/biometryhub/biometryassist/issues/11))

### Bug Fixes

- `resplot(call = TRUE)` no longer shows the starting values that
  [`update()`](https://rdrr.io/r/stats/update.html) adds to an `asreml`
  model’s call (`G.param = <model>$G.param`, `R.param = ...`).
  Previously these appeared whenever the model was named anything other
  than `model.asr`. Starting-value tables you supply yourself are still
  shown, since they change the model.
  ([\#207](https://github.com/biometryhub/biometryassist/issues/207))
- [`autoplot()`](https://biometryhub.github.io/biometryassist/reference/autoplot.md)
  for
  [`reference_comparisons()`](https://biometryhub.github.io/biometryassist/reference/reference_comparisons.md)
  output no longer loses the significance asterisks when the y-axis
  labels are changed with
  [`scale_y_discrete()`](https://ggplot2.tidyverse.org/reference/scale_discrete.html).
  The asterisks are now drawn as a plot layer and are slightly larger;
  on unfaceted plots they sit beside the level labels inside the plot
  area.
  ([\#204](https://github.com/biometryhub/biometryassist/issues/204))
- Fixed test failures reported by CRAN after sommer 4.5 moved the
  `verbose` argument of `mmes()` into `mmes_control()`. The tests now
  work with sommer versions before and after this change; package code
  was not affected.
  ([\#210](https://github.com/biometryhub/biometryassist/issues/210))

## biometryassist 1.5.1

CRAN release: 2026-10-07

### Minor Changes

- Added citation information: `citation("biometryassist")` now gives the
  package citation, including its CRAN DOI, and the repository includes
  a `CITATION.cff` generated from the package metadata.
  ([\#194](https://github.com/biometryhub/biometryassist/issues/194),
  [\#196](https://github.com/biometryhub/biometryassist/issues/196))
- [`reference_comparisons()`](https://biometryhub.github.io/biometryassist/reference/reference_comparisons.md)
  now uses the exact Dunnett test whenever all comparisons share a
  common degrees of freedom (e.g. single-stratum `aovlist` and balanced
  `lmer()` models), instead of falling back to Holm for any model that
  reports degrees of freedom per comparison.
- The package startup message, licence and documentation now refer to
  Adelaide University.
- [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md),
  [`pairwise_comparisons()`](https://biometryhub.github.io/biometryassist/reference/pairwise_comparisons.md)
  and
  [`reference_comparisons()`](https://biometryhub.github.io/biometryassist/reference/reference_comparisons.md)
  now work with `asreml` models whose terms use ASReml-R special
  functions, such as `at()` in the fixed model or
  [`diag()`](https://rdrr.io/r/base/diag.html), `fa()`, `us()` and
  `vm()` in the random model.
  ([\#198](https://github.com/biometryhub/biometryassist/issues/198))
- The `predictions` returned by
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  no longer include a `df` column for `aov` and `lm` models, so the
  output is the same for every model type.

### Bug Fixes

- [`use_template()`](https://biometryhub.github.io/biometryassist/reference/use_template.md)
  now copies the requested package template as expected. Previously it
  always copied `mixed_model_template.R`.
  ([\#188](https://github.com/biometryhub/biometryassist/issues/188))
- Fixed the argument order in the
  [`export_design_to_excel()`](https://biometryhub.github.io/biometryassist/reference/export_design_to_excel.md)
  examples, which are now runnable.
  ([\#189](https://github.com/biometryhub/biometryassist/issues/189),
  [\#197](https://github.com/biometryhub/biometryassist/issues/197))
- [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md),
  [`pairwise_comparisons()`](https://biometryhub.github.io/biometryassist/reference/pairwise_comparisons.md)
  and
  [`reference_comparisons()`](https://biometryhub.github.io/biometryassist/reference/reference_comparisons.md)
  now use the correct pairwise contrast degrees of freedom for
  [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) models rather
  than those of the individual means. In
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  this gave too-large HSD values; results now match equivalent
  [`aov()`](https://rdrr.io/r/stats/aov.html) and `lmer()` fits.
  ([\#190](https://github.com/biometryhub/biometryassist/issues/190))
- Fixed the standard errors of difference (and degrees of freedom) being
  assigned to the wrong pairs for models with four or more treatment
  levels that use `emmeans` (`aovlist`, `lmer()`,
  [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html), `afex` and
  `glmmTMB`). This affected the p-values, HSD and letter groups from
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  for unbalanced data; balanced designs were not affected.
  ([\#193](https://github.com/biometryhub/biometryassist/issues/193))
- [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  no longer errors when a treatment level is aliased in models that use
  `emmeans` (`aovlist`, `lmer()`,
  [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html), `afex` and
  `glmmTMB`).
  ([\#195](https://github.com/biometryhub/biometryassist/issues/195))
- The warning given when the comparison functions fall back to the
  residual degrees of freedom for an `asreml` model now always names the
  `classify` term; previously the term name could be missing.
- [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  no longer errors with “subscript out of bounds” when ASReml-R’s
  `levels` argument is used to predict a subset of levels for an
  `asreml` model.
- [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  confidence intervals (`int.type = "ci"`) now use the degrees of
  freedom of each predicted mean, rather than the largest
  pairwise-comparison degrees of freedom, and `int.type = "tukey"` now
  uses the smallest comparison degrees of freedom for each mean.
  Intervals were too narrow for multi-stratum models (`aovlist`, `afex`,
  `lmer()`, [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) and
  `asreml` `at()` terms); single-stratum models are not affected.
  ([\#199](https://github.com/biometryhub/biometryassist/issues/199))

## biometryassist 1.5.0

CRAN release: 2026-06-17

### Major Changes

- [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md):
  the `plot`, `label_height`, `rotation`, `save`, and `savename`
  arguments are now **deprecated** and will be removed in a future
  version. Use `autoplot(<result>)` for plotting (pass `label_height`
  and `rotation` there), and `write.csv(result$predictions, "file.csv")`
  for saving. The `pred`, `order`, and `pred.obj` arguments were
  deprecated in 1.1.0 or earlier and have now been **removed**.
- [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  gains an `adjust` argument to choose the p-value adjustment method
  (any [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html)
  method, in addition to the default Tukey’s HSD), and a `by` argument
  to run comparisons independently within groups.
- Added support for `aovlist` and
  [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) models in
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md).
  ([\#107](https://github.com/biometryhub/biometryassist/issues/107))
- Broadened model-engine support across both workflows to bring
  [`resplot()`](https://biometryhub.github.io/biometryassist/reference/resplot.md)
  and the comparison functions
  ([`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md),
  [`pairwise_comparisons()`](https://biometryhub.github.io/biometryassist/reference/pairwise_comparisons.md),
  [`reference_comparisons()`](https://biometryhub.github.io/biometryassist/reference/reference_comparisons.md))
  closer to parity:
  - The comparison functions now support `afex` (`afex_aov`), `glmmTMB`,
    and sommer’s `mmes()` models. `glmmTMB` predictions are on the link
    scale with asymptotic degrees of freedom (supply `trans` to
    back-transform); sommer `mmes()` predictions and SEDs come from
    sommer’s native [`predict()`](https://rdrr.io/r/stats/predict.html),
    also with asymptotic degrees of freedom.
  - [`resplot()`](https://biometryhub.github.io/biometryassist/reference/resplot.md)
    now supports multi-stratum `aov` models fitted with `Error()`
    (`aovlist`, one panel per error stratum), `afex_aov` models, and
    Gaussian-family `glmmTMB` models.
  - [`lme4breeding::lmebreed()`](https://rdrr.io/pkg/lme4breeding/man/lmeb.html)
    (relationship-based mixed) models are supported by both workflows:
    they carry class `lmerMod` and are handled by the existing `lmerMod`
    methods. Comparisons correctly reflect the relationship structure
    (validated against ASReml-R), using Kenward-Roger degrees of
    freedom.
  - Deliberate boundaries (with informative errors): ARTool (`art`) and
    sommer’s legacy `mmer` models are not available for the comparison
    functions (ART uses aligned ranks — use
    [`ARTool::art.con()`](https://rdrr.io/pkg/ARTool/man/art.con.html);
    refit `mmer` with
    [`sommer::mmes()`](https://rdrr.io/pkg/sommer/man/mmes.html)),
    though both remain supported by
    [`resplot()`](https://biometryhub.github.io/biometryassist/reference/resplot.md).
    Non-Gaussian `glmmTMB` models are not valid for
    [`resplot()`](https://biometryhub.github.io/biometryassist/reference/resplot.md)’s
    normal-Q-Q diagnostic and point to `DHARMa::simulateResiduals()`
    instead.
- New function
  [`pairwise_comparisons()`](https://biometryhub.github.io/biometryassist/reference/pairwise_comparisons.md)
  to test selected pairwise differences (or general linear contrasts)
  between predicted means, returning a tidy table of estimates,
  predicted means and multiplicity-adjusted p-values, with a forest plot
  via
  [`autoplot()`](https://biometryhub.github.io/biometryassist/reference/autoplot.md).
- New function
  [`reference_comparisons()`](https://biometryhub.github.io/biometryassist/reference/reference_comparisons.md)
  to compare every level against a single reference (control) level,
  using an exact Dunnett test by default. It returns a means-centric
  table (each level’s mean, the reference mean and the adjusted
  difference) and a means plot via
  [`autoplot()`](https://biometryhub.github.io/biometryassist/reference/autoplot.md).

### Minor Changes

- Added the ability to add buffers or double buffers around blocks.
  ([\#169](https://github.com/biometryhub/biometryassist/issues/169))
- [`design()`](https://biometryhub.github.io/biometryassist/reference/design.md)
  gains a `plot_numbers` argument to add a `plot_number` column to the
  design, numbered either sequentially or in a serpentine pattern.
  Buffer plots are numbered alongside treatment plots.
  ([\#58](https://github.com/biometryhub/biometryassist/issues/58))
- [`autoplot()`](https://biometryhub.github.io/biometryassist/reference/autoplot.md)
  for
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  output gains several new options (thanks to Michael Mumford,
  [\#161](https://github.com/biometryhub/biometryassist/issues/161)):
  `type = "line"` joins the means with a line; `include_errorbar` and
  `include_lettering` toggle the error bars and significance letters;
  `errorbar_type = "hsd"` draws a single Tukey’s HSD reference bar
  instead of per-mean intervals; and `trans_scale = TRUE` plots
  back-transformed means on the model (transformed) scale with an exact
  back-transformed secondary axis.
- Added a vignette, “Choosing and interpreting multiple comparisons”,
  introducing
  [`pairwise_comparisons()`](https://biometryhub.github.io/biometryassist/reference/pairwise_comparisons.md)
  and
  [`reference_comparisons()`](https://biometryhub.github.io/biometryassist/reference/reference_comparisons.md)
  alongside
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  and giving guidance on choosing a multiplicity adjustment.

### Bug Fixes

- Fixed
  [`install_asreml()`](https://biometryhub.github.io/biometryassist/reference/install_asreml.md)
  failing to install ASReml-R on macOS because the download link was
  constructed incorrectly.
  ([\#163](https://github.com/biometryhub/biometryassist/issues/163))
- Fixed the skeletal ANOVA table not showing two-way interactions for
  three-way factorial designs.
  ([\#171](https://github.com/biometryhub/biometryassist/issues/171))
- Colours are now consistent between designs plotted with
  [`autoplot()`](https://biometryhub.github.io/biometryassist/reference/autoplot.md)
  and those exported with
  [`export_design_to_excel()`](https://biometryhub.github.io/biometryassist/reference/export_design_to_excel.md).
  ([\#170](https://github.com/biometryhub/biometryassist/issues/170))
- [`export_design_to_excel()`](https://biometryhub.github.io/biometryassist/reference/export_design_to_excel.md)
  is now less fragile. It accepts both design objects and data frames as
  input, and alternative names for the row and column columns.
  ([\#168](https://github.com/biometryhub/biometryassist/issues/168),
  [\#172](https://github.com/biometryhub/biometryassist/issues/172))
- Fixed
  [`resplot()`](https://biometryhub.github.io/biometryassist/reference/resplot.md)
  reporting the wrong number of residual points for `asreml` models.
  ([\#167](https://github.com/biometryhub/biometryassist/issues/167))

## biometryassist 1.4.0

CRAN release: 2026-02-03

### Major Changes

- Deprecated
  [`des_info()`](https://biometryhub.github.io/biometryassist/reference/des_info.md).
  This function has been superseded by
  [`design()`](https://biometryhub.github.io/biometryassist/reference/design.md),
  and will be removed in a future version.
- Implemented `arcsin` transformation handling in
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md).
  ([\#60](https://github.com/biometryhub/biometryassist/issues/60))
- Added a vignette demonstrating how to add orientation information to
  design plots.
  ([\#126](https://github.com/biometryhub/biometryassist/issues/126))
- Major refactoring of
  [`design()`](https://biometryhub.github.io/biometryassist/reference/design.md)
  in preparation for moving to a new backend. No user-facing changes.
  ([\#102](https://github.com/biometryhub/biometryassist/issues/102))
- Added strip-plot designs.
  ([\#134](https://github.com/biometryhub/biometryassist/issues/134))
- [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  can now output the matrix of p-values. This required changing the
  output object to a list, but printing to the console and
  [`autoplot()`](https://biometryhub.github.io/biometryassist/reference/autoplot.md)
  still work as before.
  ([\#22](https://github.com/biometryhub/biometryassist/issues/22))

### Minor Changes

- Added interval type `"none"` to
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md).
  ([\#125](https://github.com/biometryhub/biometryassist/issues/125))
- Added a print method for
  [`satab()`](https://biometryhub.github.io/biometryassist/reference/satab.md)
  so its output is consistent.
  ([\#133](https://github.com/biometryhub/biometryassist/issues/133))
- Switched from `cowplot` to `patchwork` to speed up
  [`resplot()`](https://biometryhub.github.io/biometryassist/reference/resplot.md)
  and
  [`variogram()`](https://biometryhub.github.io/biometryassist/reference/variogram.md).
  ([\#29](https://github.com/biometryhub/biometryassist/issues/29))
- Added and refactored tests throughout to reach 100% test coverage and
  speed up the test suite.
  ([\#104](https://github.com/biometryhub/biometryassist/issues/104),
  [\#135](https://github.com/biometryhub/biometryassist/issues/135),
  [\#143](https://github.com/biometryhub/biometryassist/issues/143),
  [\#144](https://github.com/biometryhub/biometryassist/issues/144),
  [\#148](https://github.com/biometryhub/biometryassist/issues/148))
- Added ASReml-R downloads for more operating systems and versions.
  ([\#158](https://github.com/biometryhub/biometryassist/issues/158))

### Bug Fixes

- Fixed hex colours not working with
  [`export_design_to_excel()`](https://biometryhub.github.io/biometryassist/reference/export_design_to_excel.md).
  ([\#124](https://github.com/biometryhub/biometryassist/issues/124))
- Fixed buffers not being plotted when they are added after the design
  is created.
  ([\#123](https://github.com/biometryhub/biometryassist/issues/123))
- Fixed
  [`install_asreml()`](https://biometryhub.github.io/biometryassist/reference/install_asreml.md)
  throwing an error when more than one new version is available.
  ([\#122](https://github.com/biometryhub/biometryassist/issues/122))
- Fixed `calculate_differences()` clashing with the MuMIn package.
  ([\#131](https://github.com/biometryhub/biometryassist/issues/131))

## biometryassist 1.3.3

CRAN release: 2025-09-15

### Bug Fixes

- Fixed test failures reported by CRAN after the ggplot2 4.0.0 release.

## biometryassist 1.3.2

CRAN release: 2025-09-11

### Bug Fixes

- Updated tests and histograms for compatibility with the upcoming
  ggplot2 release.
- Fixed very small standard errors producing plots with missing upper or
  lower confidence limits, because the SE was rounded to zero.
  ([\#119](https://github.com/biometryhub/biometryassist/issues/119))
- Fixed rotated axis labels overlapping the plot area.
  ([\#113](https://github.com/biometryhub/biometryassist/issues/113))

## biometryassist 1.3.1

CRAN release: 2025-07-04

### Bug Fixes

- Updated for compatibility with the upcoming ggplot2 release.
  ([\#111](https://github.com/biometryhub/biometryassist/issues/111))

## biometryassist 1.3.0

CRAN release: 2025-06-11

### Major Changes

- Switched to using S3 methods for
  [`resplot()`](https://biometryhub.github.io/biometryassist/reference/resplot.md)
  to enable easier expansion to different models in future.
  ([\#100](https://github.com/biometryhub/biometryassist/issues/100))
- New function
  [`export_design_to_excel()`](https://biometryhub.github.io/biometryassist/reference/export_design_to_excel.md)
  to write a design data frame to an Excel file, rather than only a
  graphical plot.
  ([\#74](https://github.com/biometryhub/biometryassist/issues/74))
- Added a new comparison interval type to
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md).
  `int.type = "tukey"` creates comparison intervals using Tukey’s
  distribution rather than the *t*-distribution of a regular confidence
  interval. This addresses the confusion when intervals don’t overlap
  but share letters.
  ([\#66](https://github.com/biometryhub/biometryassist/issues/66))

### Minor Changes

- [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  now checks the model for transformations of the response that haven’t
  been supplied.
  ([\#83](https://github.com/biometryhub/biometryassist/issues/83))
- Added a `"verbose"` option to the `quiet` argument of
  [`install_asreml()`](https://biometryhub.github.io/biometryassist/reference/install_asreml.md)
  to give more detailed output when required.
  ([\#81](https://github.com/biometryhub/biometryassist/issues/81))
- Added the ability to group multiple residual plots and variograms into
  a single grid via a `onepage` argument.
  ([\#73](https://github.com/biometryhub/biometryassist/issues/73))
- Buffer plots are now included in the design data frame, rather than
  only in the plotting logic.
  ([\#68](https://github.com/biometryhub/biometryassist/issues/68))

### Bug Fixes

- Fixed a bug introduced in v1.2.2 where arguments weren’t passed
  through properly to `asreml()`.
  ([\#98](https://github.com/biometryhub/biometryassist/issues/98))
- Fixed a bug that broke the messages about deprecated arguments in
  [`resplot()`](https://biometryhub.github.io/biometryassist/reference/resplot.md).
  ([\#97](https://github.com/biometryhub/biometryassist/issues/97))
- Fixed a long-standing bug where
  [`logl_test()`](https://biometryhub.github.io/biometryassist/reference/logl_test.md)
  would run even if random terms were given in `resid`.
  ([\#7](https://github.com/biometryhub/biometryassist/issues/7))

## biometryassist 1.2.2

CRAN release: 2025-04-23

### Major Changes

- Switched to using S3 methods to get predictions in
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  to enable easier expansion to different models in future.
  ([\#92](https://github.com/biometryhub/biometryassist/issues/92))

### Minor Changes

- Added the ability to produce column plots from
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md).
  ([\#90](https://github.com/biometryhub/biometryassist/issues/90))
- Added an option to
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  to disable letter comparisons.
  ([\#85](https://github.com/biometryhub/biometryassist/issues/85))
- Enabled custom colour palettes for design plots.
  ([\#84](https://github.com/biometryhub/biometryassist/issues/84))

### Bug Fixes

- Fixed CRAN warnings caused by changes in the sommer package.
  ([\#89](https://github.com/biometryhub/biometryassist/issues/89))
- Fixed errors from
  [`shapiro.test()`](https://rdrr.io/r/stats/shapiro.test.html) within
  [`resplot()`](https://biometryhub.github.io/biometryassist/reference/resplot.md)
  when there are too many data points.
  ([\#87](https://github.com/biometryhub/biometryassist/issues/87))
- Fixed
  [`heat_map()`](https://biometryhub.github.io/biometryassist/reference/heat_map.md)
  not working properly with factor columns.
  ([\#86](https://github.com/biometryhub/biometryassist/issues/86))
- Fixed the split-plot design data frame missing required columns.
  ([\#82](https://github.com/biometryhub/biometryassist/issues/82))

## biometryassist 1.2.1

CRAN release: 2024-06-05

### Bug Fixes

- The new
  [`summary_graph()`](https://biometryhub.github.io/biometryassist/reference/summary_graph.md)
  function was accidentally left out of the CRAN submission.

## biometryassist 1.2.0

CRAN release: 2024-05-31

### Major Changes

- New functions
  [`summary_graph()`](https://biometryhub.github.io/biometryassist/reference/summary_graph.md)
  ([\#75](https://github.com/biometryhub/biometryassist/issues/75)) and
  [`heat_map()`](https://biometryhub.github.io/biometryassist/reference/heat_map.md)
  ([\#19](https://github.com/biometryhub/biometryassist/issues/19)).
- [`autoplot.design()`](https://biometryhub.github.io/biometryassist/reference/autoplot.design.md)
  now accepts arbitrary `row`, `column`, `block` and `treatment`
  columns, enabling more general plotting of designs.
  ([\#28](https://github.com/biometryhub/biometryassist/issues/28))

### Minor Changes

- Added the ability to plot designs with buffer plots.
  ([\#68](https://github.com/biometryhub/biometryassist/issues/68))
- [`install_asreml()`](https://biometryhub.github.io/biometryassist/reference/install_asreml.md)
  now checks whether a later version is available before downloading.
- [`autoplot.design()`](https://biometryhub.github.io/biometryassist/reference/autoplot.design.md)
  now accepts column names via non-standard evaluation.

## biometryassist 1.1.3

CRAN release: 2023-07-19

### Bug Fixes

- Improved checking of column names in data provided to
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md),
  to prevent errors.
  ([\#53](https://github.com/biometryhub/biometryassist/issues/53))
- Updated
  [`install_asreml()`](https://biometryhub.github.io/biometryassist/reference/install_asreml.md)
  to work on ARM-based macOS devices.
  ([\#54](https://github.com/biometryhub/biometryassist/issues/54))
- Added a vignette with instructions for installing ASReml-R.
  ([\#55](https://github.com/biometryhub/biometryassist/issues/55))
- [`variogram()`](https://biometryhub.github.io/biometryassist/reference/variogram.md)
  now works with `dsum()` models (i.e. MET models).
  ([\#61](https://github.com/biometryhub/biometryassist/issues/61))

## biometryassist 1.1.2

CRAN release: 2022-11-25

### Bug Fixes

- Fixed a bug introduced by a change in names in `predictmeans()`.
  ([\#50](https://github.com/biometryhub/biometryassist/issues/50))
- Added a check for a missing `ar1()` component in
  [`variogram()`](https://biometryhub.github.io/biometryassist/reference/variogram.md).
  ([\#49](https://github.com/biometryhub/biometryassist/issues/49))
- Added an error check for terms provided to
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  in the wrong order via `classify`.
  ([\#48](https://github.com/biometryhub/biometryassist/issues/48))
- [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  now checks whether the model needs the `present` argument passed to
  `predict.asreml()`.
  ([\#41](https://github.com/biometryhub/biometryassist/issues/41))

## biometryassist 1.1.1

CRAN release: 2022-10-27

### Minor Changes

- [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  now accepts power transformations and automatically back-transforms
  them. Its new `power` argument gives the transformation power applied
  in the model, enabling more general Box-Cox transformations.
  ([\#36](https://github.com/biometryhub/biometryassist/issues/36))
- [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  no longer errors when the `trans` argument is supplied without
  `offset`. It now gives a warning and sets `offset` to 0.
  ([\#37](https://github.com/biometryhub/biometryassist/issues/37))
- Added an option to turn off the startup message and version check: add
  `options(biometryassist.check = FALSE)` to your `.Rprofile` file.
  Partially fixes
  [\#6](https://github.com/biometryhub/biometryassist/issues/6).
- Added new colour-blind friendly palettes.
  ([\#39](https://github.com/biometryhub/biometryassist/issues/39))

### Bug Fixes

- Updated the required version of rlang (\>= 1.0.0).
- Fixed labels and the x-axis not being able to be rotated independently
  in
  [`autoplot.mct()`](https://biometryhub.github.io/biometryassist/reference/autoplot.mct.md).
  ([\#35](https://github.com/biometryhub/biometryassist/issues/35))
- Fixed treatment columns not being determined correctly in
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md).
  ([\#33](https://github.com/biometryhub/biometryassist/issues/33))
- Fixed variograms displaying grey values where `NA`s were produced.
  ([\#24](https://github.com/biometryhub/biometryassist/issues/24),
  [\#25](https://github.com/biometryhub/biometryassist/issues/25))
- Fixed warnings that would have been introduced by the forthcoming
  version of ggplot2.
  ([\#42](https://github.com/biometryhub/biometryassist/issues/42))

## biometryassist 1.1.0

CRAN release: 2022-04-14

### Major Changes

- [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  no longer requires calls to `predict.asreml()` to be passed into the
  function, as the predicted values are now calculated internally.
  Additional arguments can be passed to `predict.asreml()` via the `...`
  argument.
  ([\#27](https://github.com/biometryhub/biometryassist/issues/27))

### Minor Changes

- The `order` argument of
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  has been deprecated in favour of a new argument `descending`. This
  takes logical (`TRUE` or `FALSE`) values only, so `default` is no
  longer possible as it was producing incorrect results.
  ([\#8](https://github.com/biometryhub/biometryassist/issues/8))
- [`resplt()`](https://biometryhub.github.io/biometryassist/reference/biometryassist-deprecated.md)
  has been deprecated in favour of
  [`resplot()`](https://biometryhub.github.io/biometryassist/reference/resplot.md)
  and will be removed in a future version.
  ([\#20](https://github.com/biometryhub/biometryassist/issues/20))
- [`logl_test()`](https://biometryhub.github.io/biometryassist/reference/logl_test.md)
  no longer outputs warnings about lack of convergence.
  ([\#17](https://github.com/biometryhub/biometryassist/issues/17))

### Bug Fixes

- Aliased levels are now printed properly in
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md).
  ([\#14](https://github.com/biometryhub/biometryassist/issues/14))
- `R.param` and `G.param` are removed from the `asreml()` call shown by
  [`resplot()`](https://biometryhub.github.io/biometryassist/reference/resplot.md)
  if not explicitly provided.
  ([\#21](https://github.com/biometryhub/biometryassist/issues/21))
- Fixed
  [`install_asreml()`](https://biometryhub.github.io/biometryassist/reference/install_asreml.md)
  not working on macOS Monterey.
  ([\#16](https://github.com/biometryhub/biometryassist/issues/16))

## biometryassist 1.0.0

CRAN release: 2022-01-28

### Minor Changes

- `mct.out()` has been renamed to
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md).
- `logl.test()` has been renamed to
  [`logl_test()`](https://biometryhub.github.io/biometryassist/reference/logl_test.md).
- `des.info()` has been renamed to
  [`des_info()`](https://biometryhub.github.io/biometryassist/reference/des_info.md).

### Previous versions

For changes prior to biometryassist 1.0.0 see the BiometryTraining
package at
<https://biometryhub.github.io/BiometryTraining/news/index.html>.
