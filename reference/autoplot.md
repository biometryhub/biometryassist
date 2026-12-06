# Generate automatic plots for objects generated in biometryassist

[`ggplot2::autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
methods are provided for the objects created by `biometryassist`. See
the per-class methods for the available options:
[`autoplot.mct()`](https://biometryhub.github.io/biometryassist/reference/autoplot.mct.md)
for
[`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
output,
[`autoplot.design()`](https://biometryhub.github.io/biometryassist/reference/autoplot.design.md)
for
[`design()`](https://biometryhub.github.io/biometryassist/reference/design.md)
output, and
[`autoplot.pairwise_comparisons()`](https://biometryhub.github.io/biometryassist/reference/pairwise_comparisons.md)
/
[`autoplot.reference_comparisons()`](https://biometryhub.github.io/biometryassist/reference/reference_comparisons.md),
which are documented alongside their respective functions.

## Usage

``` r
autoplot(object, ...)

# S3 method for class 'compare_transformations'
autoplot(object, ...)
```

## Arguments

- object:

  A `compare_transformations` object, as produced by
  [`compare_transformations()`](https://biometryhub.github.io/biometryassist/reference/compare_transformations.md).
  With a Box-Cox profile, plots the profile log-likelihood against the
  power with its confidence interval shaded, named power transformations
  marked, and other transformations as horizontal reference lines.
  Otherwise, plots the log-likelihood of each transformation, shading
  those not clearly distinguishable from the best.

- ...:

  Arguments passed to the individual `autoplot` methods.

## Value

A `ggplot2` object.

A `ggplot2` object.

## See also

[`autoplot.mct()`](https://biometryhub.github.io/biometryassist/reference/autoplot.mct.md),
[`autoplot.design()`](https://biometryhub.github.io/biometryassist/reference/autoplot.design.md),
[`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
and
[`design()`](https://biometryhub.github.io/biometryassist/reference/design.md)
