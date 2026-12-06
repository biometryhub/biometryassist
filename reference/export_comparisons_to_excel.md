# Export Comparison Results to an Excel Workbook

Writes the results of
[`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md),
[`pairwise_comparisons()`](https://biometryhub.github.io/biometryassist/reference/pairwise_comparisons.md)
and/or
[`reference_comparisons()`](https://biometryhub.github.io/biometryassist/reference/reference_comparisons.md)
to a worksheet of an Excel workbook, as a set of titled tables ready to
share with collaborators. Each call writes one sheet; call it repeatedly
with different `sheet` names to build up a workbook with one tab per
response variable (or per analysis).

## Usage

``` r
export_comparisons_to_excel(
  x,
  filename = "multiple_comparisons.xlsx",
  sheet = NULL,
  title = NULL,
  friendly_names = TRUE
)
```

## Arguments

- x:

  A comparison object: the output of
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  (class `mct`),
  [`pairwise_comparisons()`](https://biometryhub.github.io/biometryassist/reference/pairwise_comparisons.md)
  or
  [`reference_comparisons()`](https://biometryhub.github.io/biometryassist/reference/reference_comparisons.md).
  Or a list of such objects, which are written one below another on the
  same sheet. The list names are used as the section titles; unnamed
  elements are given a title describing their contents (e.g. "Means by
  treatment").

- filename:

  Path to the `.xlsx` workbook. If the file does not exist it is
  created; if it does, it is opened and edited in place, keeping all
  other sheets. Default `"multiple_comparisons.xlsx"` in the working
  directory.

- sheet:

  Name of the worksheet to write. If a sheet of that name already exists
  (ignoring case) it is replaced, in the same tab position. The default,
  `NULL`, uses the response variable name recorded on the first object
  in `x`, falling back to `"Comparisons"`. Characters Excel does not
  allow in sheet names (`\ / ? * [ ] :`) are replaced with `_`, and the
  name is truncated to Excel's 31-character limit.

  \[ \]: R:%20

- title:

  Heading written in cell A1 of the sheet. Defaults to the sheet name as
  supplied (before cleaning and truncation), so a long heading can be
  given here with a shorter `sheet` name.

- friendly_names:

  Logical. If `TRUE` (the default) the estimate columns are renamed to
  be clearer to readers unfamiliar with the package output (see
  Details). Set `FALSE` to keep the column names exactly as the
  comparison functions return them.

## Value

Invisibly, the path to the workbook (`filename`).

## Details

Each section of the sheet consists of a title, a one-row summary of how
the comparisons were made, and the results as a formatted Excel table.

The summary row records the multiplicity adjustment and significance
level. For
[`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
output it also gives the transformation (if one was used) and, for
Tukey's test, the largest HSD across all pairwise comparisons
(`Max HSD`). When the HSD varies between comparisons (e.g. unequal
replication, or `by` groups), the maximum is a conservative threshold:
any two means differing by more than it are significantly different, but
some smaller differences may be significant too, so the letter groups
remain the definitive result. The HSD is on the scale the model was
fitted on, i.e. the transformed scale when a transformation was used,
because it cannot be validly back-transformed. For
[`reference_comparisons()`](https://biometryhub.github.io/biometryassist/reference/reference_comparisons.md)
output the summary row also names the reference level.

Aliased (non-estimable) levels are not included in the results table, so
any aliased levels are listed in a note directly below it.

With `friendly_names = TRUE` the following columns are renamed:

- [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md):
  `predicted.value` becomes `estimated.mean`, or
  `estimated.<trans>.mean` (e.g. `estimated.log.mean`) when a
  transformation was used, in which case the back-transformed
  `PredictedValue` becomes `EstimatedMean`.

- [`reference_comparisons()`](https://biometryhub.github.io/biometryassist/reference/reference_comparisons.md):
  `level1` and `level2` become `treatment` and `reference`,
  `level1.mean` and `level2.mean` become `treatment.mean` and
  `reference.mean`, and `estimate` becomes `difference`.

- [`pairwise_comparisons()`](https://biometryhub.github.io/biometryassist/reference/pairwise_comparisons.md):
  `estimate` becomes `difference` (except for the `contrasts` form,
  where it is a general linear combination).

Values are written at full precision; use Excel's number formatting to
control the number of decimal places shown. Note that the differences
from
[`pairwise_comparisons()`](https://biometryhub.github.io/biometryassist/reference/pairwise_comparisons.md)
and
[`reference_comparisons()`](https://biometryhub.github.io/biometryassist/reference/reference_comparisons.md)
are always on the scale the model was fitted on.

The workbook must not be open in Excel when this function is run, as
Excel locks the file and it cannot be saved.

Requires the 'openxlsx2' package to be installed.

## See also

[`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md),
[`pairwise_comparisons()`](https://biometryhub.github.io/biometryassist/reference/pairwise_comparisons.md),
[`reference_comparisons()`](https://biometryhub.github.io/biometryassist/reference/reference_comparisons.md),
[`export_design_to_excel()`](https://biometryhub.github.io/biometryassist/reference/export_design_to_excel.md)

## Examples

``` r
dat.aov <- aov(Petal.Width ~ Species, data = iris)
mc <- multiple_comparisons(dat.aov, classify = "Species")
rc <- reference_comparisons(dat.aov, classify = "Species",
                            reference = "setosa")

file <- tempfile(fileext = ".xlsx")

# A single object on a sheet named after the response
export_comparisons_to_excel(mc, file)
#> Sheet 'Petal.Width' written to: /tmp/RtmpyZuUpu/file21976368a5e3.xlsx

# Several objects as titled sections on one sheet
export_comparisons_to_excel(
    list("Means by species" = mc,
         "Each species compared with setosa" = rc),
    file,
    sheet = "Petal width"
)
#> Sheet 'Petal width' written to: /tmp/RtmpyZuUpu/file21976368a5e3.xlsx

# Add a further sheet to the same workbook
dat.aov2 <- aov(Sepal.Length ~ Species, data = iris)
mc2 <- multiple_comparisons(dat.aov2, classify = "Species")
export_comparisons_to_excel(mc2, file, sheet = "Sepal length")
#> Sheet 'Sepal length' written to: /tmp/RtmpyZuUpu/file21976368a5e3.xlsx
```
