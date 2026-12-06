# Compare transformations of the response of a linear (mixed) model

Refits a model under a set of response transformations and compares
their REML log-likelihoods, adjusted so they are comparable across
transformations. Optionally profiles the log-likelihood over a grid of
Box-Cox powers. This gives an objective comparison of transformations
(log, square root, logit, ...) in place of refitting each candidate by
hand and inspecting residual plots.

## Usage

``` r
compare_transformations(
  model.obj,
  trans = "default",
  power = NULL,
  offset = NULL,
  conf_level = 0.95,
  max_refits = 5,
  env = parent.frame(),
  ...
)

# Default S3 method
compare_transformations(model.obj, ...)

# S3 method for class 'asreml'
compare_transformations(
  model.obj,
  trans = "default",
  power = NULL,
  offset = NULL,
  conf_level = 0.95,
  max_refits = 5,
  env = parent.frame(),
  ...
)

# S3 method for class 'lm'
compare_transformations(
  model.obj,
  trans = "default",
  power = NULL,
  offset = NULL,
  conf_level = 0.95,
  max_refits = 5,
  env = parent.frame(),
  ...
)

# S3 method for class 'compare_transformations'
print(x, ...)
```

## Arguments

- model.obj:

  A fitted model: an `asreml`, `lm` or `aov` object. Its call is
  re-evaluated with the response replaced, so the data and any other
  objects referenced in the call must be findable from `env`.

- trans:

  The transformations to compare: a character vector, or a list whose
  elements are any of:

  - `"default"`: the standard set, every transformation supported by
    [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md):
    `"none"`, `"sqrt"`, `"log"`, `"inverse"`, `"logit"` and `"arcsin"`.
    Members of the standard set that do not apply to the response (e.g.
    `"logit"` and `"arcsin"` when it is not a proportion) are skipped
    and listed when printed.

  - a transformation name from the standard set. Named transformations
    are always reported, with a note where they do not apply to the
    response.

  - a single number, giving a power transformation, e.g. `1/3` for a
    cube root;

  - a named function of the response, for any other monotone,
    differentiable transformation, e.g.
    `list(log10 = function(y) log10(y + 1))`. Custom functions are
    applied to the raw response, so include any offset in the function.

  For example, `c("default", 1/3)` adds a cube root to the standard set,
  and `c("none", "sqrt", "log")` compares only those three. `"none"` is
  always included as the baseline. Default is `"default"`.

- power:

  Optional numeric vector of at least 3 Box-Cox powers (\\\lambda\\) at
  which to profile the log-likelihood, e.g. `seq(-1, 2, by = 0.25)`.
  Default `NULL` skips the profile.

- offset:

  Numeric constant added to the response before power transformations
  (including `"sqrt"`, `"log"` and `"inverse"`). Default `NULL` chooses
  one automatically: `0` if all responses are positive, otherwise a
  shift placing the smallest response at half the smallest positive gap
  above it. Not applied to `"logit"`, `"arcsin"` or custom functions.

- conf_level:

  Confidence level used for the Box-Cox interval and for judging which
  transformations are distinguishable. Default is `0.95`.

- max_refits:

  For `asreml` models, the maximum number of times to restart a
  non-converged fit from its own final parameter values. Default is `5`.

- env:

  Environment in which to evaluate the model call. Default is the
  calling environment.

- ...:

  Not used.

- x:

  A `compare_transformations` object.

## Value

An object of class `compare_transformations`, a list containing:

- `comparison`: data frame with one row per transformation, sorted by
  log-likelihood: `transformation`, `loglik`, `difference` (from the
  best), `converge`, `n_bound` (number of variance parameters at a
  boundary or singular), `note`, `lambda` (the power, for power
  transformations), `expression` (the transformed response, for
  refitting) and `mct_args` (the matching
  [`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
  arguments for back-transforming).

- `suggested`: the suggested transformation (see Details).

- `skipped`: named character vector of standard-set transformations that
  do not apply to the response, with the reason.

- `profile`: `NULL`, or for a Box-Cox profile a list with `profile`
  (data frame of `lambda`, `loglik`, `converge`, `n_bound`, `in_ci`),
  `lambda_hat`, `ci` (`NA` where the interval extends beyond the grid)
  and `suggested`.

- `varcomp`: long data frame of variance parameter estimates and
  boundary codes for each fit.

- `response`, `offset`, `conf_level`.

## Details

Log-likelihoods of models fitted to differently transformed responses
are not comparable as they stand. Under maximum likelihood, adding the
log-Jacobian \\\sum \log\|g'(y_i)\|\\ of the transformation \\g\\ fixes
this, but the REML log-likelihood is the density of error contrasts
rather than of \\y\\, and the same adjustment is out by \\p \log c\\
even for a rescaling \\z = cy\\ (\\p\\ fixed effects). Instead, each
model is fitted to the *normalised* transformation \$\$z = g(y) /
\exp\\\overline{\log\|g'(y)\|}\\,\$\$ whose derivative has geometric
mean 1. The fitted log-likelihoods are then directly comparable, under
both ML and REML. For power transformations this is the normalised
Box-Cox transformation (Box and Cox, 1964), extended to linear mixed
models by Gurka et al. (2006); the same normalisation applies to any
monotone transformation. Derivatives are analytic for the named
transformations and numerical for custom functions.

Transformations whose log-likelihoods differ by less than \\\chi^2\_{1,
\alpha} / 2\\ (about 1.92 at 95%) are not clearly distinguishable.
Prefer the simplest such transformation: `suggested` is `"none"` if it
is within that distance of the best, and the best transformation
otherwise. This is a heuristic for non-nested candidates.

For the Box-Cox profile, the approximate confidence interval contains
all \\\lambda\\ with log-likelihood within the same distance of the
maximum, with the end points found by linear interpolation between grid
values. Rather than the exact maximum, choose an interpretable power
inside the interval: 1 (no transformation) if it is included, otherwise
e.g. 0.5 (square root), 0 (log) or -1 (inverse).

`lm` and `aov` models are compared on their REML log-likelihoods (as
[`stats::logLik()`](https://rdrr.io/r/stats/logLik.html) with
`REML = TRUE`), refitting with
[`stats::lm()`](https://rdrr.io/r/stats/lm.html). `aov` models with an
`Error()` term are not supported.

The comparison is only valid if every fit uses the same fixed, random
and residual structures and the same observations. Each transformation
is fitted as the original model was: if its call supplied
`G.param`/`R.param` (e.g. from
[`update()`](https://rdrr.io/r/stats/update.html), or to fix or
constrain parameters), the model object's own parameter tables are used,
keeping any constraints; otherwise default starting values are used. The
untransformed fit is compared with the original model's log-likelihood
as a check that the data have not changed.

## Caveats

- The offset is effectively a second transformation parameter. Results,
  particularly for log and negative powers, depend on it, but
  comparisons remain valid because it is held fixed.

- With many zeros, results for log-like transformations are driven by
  how the zeros are shifted. A GLMM or a two-part model may be more
  appropriate; GLMM likelihoods are not comparable with these Gaussian
  fits.

- `"logit"` and `"arcsin"` need proportions strictly between 0 and 1
  (the Jacobian is infinite at 0 and 1). Percentages must be divided by
  100.

- Variance parameters (especially spatial correlations) can change
  between transformations. Check the `converge` and `n_bound` columns,
  and the `varcomp` element, for the transformations you are choosing
  between.

- Heterogeneous variance between groups (e.g. environments) may be
  better modelled directly, with `dsum()` or `at()`, than transformed
  away.

- Back-transformed predictions from a transformed scale estimate medians
  rather than means.

## References

Box, G. E. P. and Cox, D. R. (1964). An analysis of transformations.
*Journal of the Royal Statistical Society: Series B*, 26(2), 211–252.

Gurka, M. J., Edwards, L. J., Muller, K. E. and Kupper, L. L. (2006).
Extending the Box-Cox transformation to the linear mixed model. *Journal
of the Royal Statistical Society: Series A*, 169(2), 273–288.

## See also

[`autoplot.compare_transformations()`](https://biometryhub.github.io/biometryassist/reference/autoplot.md),
[`multiple_comparisons()`](https://biometryhub.github.io/biometryassist/reference/multiple_comparisons.md)
for back-transforming predictions,
[`resplot()`](https://biometryhub.github.io/biometryassist/reference/resplot.md)
for residual diagnostics.

## Examples

``` r
# Counts of warp breaks: a square root or log may stabilise the variance
model <- aov(breaks ~ wool * tension, data = warpbreaks)
tr <- compare_transformations(model)
tr
#> Response transformations for 'breaks'
#> REML log-likelihoods, normalised to be comparable
#> 
#>  Transformation logLik   Difference Note
#>  log             -183.08       0.00     
#>  sqrt            -184.79      -1.71     
#>  inverse         -188.40      -5.32     
#>  none            -189.54      -6.46     
#> 
#> Transformations within 1.92 of the best are not clearly distinguishable.
#> Suggested: log
#>   Refit with the response log(breaks)
#>   and back-transform with multiple_comparisons(..., trans = "log")
#> 
#> Not applicable to this response:
#>   logit, arcsin (needs proportions in (0, 1))
#> 
#> The log-likelihood compares transformations; it does not show that
#> any is adequate. Check the residuals of the refitted model with resplot().
autoplot(tr)


if (FALSE) { # requireNamespace("asreml", quietly = TRUE)
library(asreml)
dat <- asreml::oats
model <- asreml(
    yield ~ Nitrogen * Variety,
    random = ~ Blocks/Wplots,
    data = dat,
    trace = FALSE
)

# All standard transformations
tr <- compare_transformations(model)
tr
autoplot(tr)

# Add a cube root and a custom transformation to the standard set, plus a
# Box-Cox profile over a grid of powers
tr <- compare_transformations(
    model,
    trans = list("default", 1/3, log10p1 = function(y) log10(y + 1)),
    power = seq(-1, 2, by = 0.25)
)
tr
autoplot(tr)
}
```
