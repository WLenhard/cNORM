## cNORM version 4.0.0

Major revision streamlining the code base and unifying distribution-free and
parametric continuous norming under a single `cnorm()` formula and `family`
interface (`"poly"`, `"betabinomial"`, `"normal"`, `"cmp"`, `"poisson"`, and
`"shash"`), while maintaining full backwards compatibility with all legacy
vector and family-specific calls.

### New features
* Unified `cnorm()` formula (`raw ~ age`, `raw ~ group`, `raw ~ 1`) and
  `family` interface, plus unified `autoselect()` dispatcher for BIC-based
  automatic degree selection across parametric families.
* New Normal (Gaussian) parametric family (`cnorm.normal()`,
  `autoselect.normal()`, `normTable.normal()`, `diagnostics.normal()`,
  `predictMoments.cnormNormal()`).
* Support for descending raw-score scales (`descend = TRUE`) across all
  parametric families and downstream prediction, tabulation, plotting, and
  diagnostic functions.
* Full S3 method parity across all six model classes (`predict()`, `coef()`,
  `vcov()`, `logLik()`, `nobs()`, `fitted()`, `residuals()`, `print()`,
  `plot()`, `summary()`, and `predictMoments()`), enabling native `AIC()` and
  `BIC()` comparisons across comparable families.

### Changes and bug fixes
* Consolidated shared parametric infrastructure (`R/parametric_core.R`) and
  extended QR-orthogonalized maximum likelihood estimation (with analytic
  gradients and exact covariance back-transformation) to all parametric
  families.
* Consistent filtering of observations with non-positive case weights across
  all modeling functions.
* Unified `normTable()` to accept both `(A, model)` and `(model, A)` argument
  orders and extended `diagnostics()` to distribution-free `cnorm` models.
* Deprecated `weighted.quantile.inflation()` and `weighted.quantile.type7()`
  in favor of the default Harrell-Davis estimator in `weighted.quantile()`.
* Fixed L-BFGS-B `factr` defaults in `cnorm.shash()` and `cnorm.normal()`,
  weighted manifest percentiles in `plotPercentiles()`, `cnormNormal` handling
  in plotting helpers, `R (>= 4.0.0)` compatibility, and various edge cases
  and documentation inconsistencies.


## Test environments
* local Windows 11, 64-bit install, R 4.6.2
* win-builder (release, oldrelease, devel)
* GitHub Actions: Ubuntu (oldrel-1, release, devel), macOS (release),
  Windows (release)


## R CMD check results
There were no ERRORs, WARNINGs or NOTEs.


## Downstream dependencies
There are currently no downstream dependencies on CRAN for this package.
