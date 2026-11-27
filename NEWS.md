# ggFishPlots 0.4.14

* `plot_lw()`: with `correct.units = TRUE` and `length.unit = "mm"`, lengths were divided by 100 instead of 10, so the estimated `a` was wrong for millimetre data. Added a test.

# ggFishPlots 0.4.13

* Tests for `plot_lw()`: metre-to-cm conversion and `outlier.sd`.

# ggFishPlots 0.4.12

* `plot_lw()`: conversion from metres to cm is rounded (`round(length * 100, 6)`) so floating-point error (0.57 * 100 = 56.999...) does not shift lengths below a whole centimetre.

# ggFishPlots 0.4.11

* `plot_lw()` gains `outlier.sd` to flag records with absolute standardised residuals above a limit.

# ggFishPlots 0.4.10

* Generate source-version citations with R’s standard citation metadata handling, preserving author roles.

# ggFishPlots 0.4.9

* Publish pkgdown directly through GitHub Pages artifacts, with source-version verification and no generated commits.

# ggFishPlots 0.4.8

* Correct the package name in the README attribution and document the named-list return values of the maturity, length-weight, and growth plotting functions.

# ggFishPlots 0.4.5

* `plot_maturity()`: the default (non-bootstrap) 95% confidence interval of L50 is now a delta-method interval computed from the variance-covariance matrix of the logistic model (equivalent to `MASS::dose.p()`). Earlier versions combined the marginal profile-likelihood limits of the intercept and slope in `unlogit()`, which ignored their strong negative correlation and gave far too wide intervals (e.g. 77–132 cm instead of about 97–105 cm for Atlantic halibut females, n = 774). L50 point estimates are unchanged; confidence intervals from earlier versions without `bootstrap.n` should be recalculated.
* `unlogit()` no longer calls `confint()`, which also makes `plot_maturity(bootstrap.n = ...)` much faster.
* `plot_maturity()` gains a `bootstrap.cluster` argument for cluster (e.g. haul-level) bootstrapping of the L50 interval. Whole sampling units are resampled with replacement, which accounts for fish from the same haul not being independent. Requires `bootstrap.n`.
* `plot_maturity(bootstrap.n = ...)` ignores bootstrap replicates in which the model could not be fitted instead of returning `NA`.
* `plot_maturity()` uses `geom_errorbar(orientation = "y")` instead of `geom_errorbarh()`, which is deprecated in ggplot2 4.0.0.
* README updated to describe the new confidence interval methods.
* Added a testthat suite.
