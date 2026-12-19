<!-- badges: start -->
[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version/cNORM)](https://cran.r-project.org/package=cNORM)
[![R-CMD-check](https://github.com/WLenhard/cNORM/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/WLenhard/cNORM/actions/workflows/R-CMD-check.yaml)
[![CRAN RStudio mirror downloads](https://cranlogs.r-pkg.org/badges/cNORM)](https://cran.r-project.org/package=cNORM)
[![CRAN RStudio mirror downloads](https://cranlogs.r-pkg.org/badges/grand-total/cNORM?color=blue)](https://r-pkg.org/pkg/cNORM)
[![Lifecycle: stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
<!-- badges: end -->
<img src="vignettes/logo.png" align="right" style="border:0;">

# cNORM

**cNORM** (A. Lenhard, W. Lenhard & S. Gary) is an R package for creating continuous test norms in psychometrics and biometrics. Conventional norming splits a sample into age or grade bands and builds a separate norm table for each. This requires large subsamples and can produce jumps between neighboring tables. cNORM instead models all groups together - and more generalized across a continuous explanatory variable like age - so that norm scores change smoothly with an explanatory variable like age. Thus, norm scores can be computed for any age within the observed range. Moreover, the models close gaps within the norm samples (e. g. interpolate raw scores not present in the norm sample) and can be used to cautiously extrapolate beyond the age and raw score range.

cNORM was developed for psychometric and educational tests (e.g., vocabulary development: A. Lenhard, Lenhard, Segerer & Suggate, 2015; written language acquisition: W. Lenhard, Lenhard & Schneider, 2017). It applies wherever mental (e.g., reaction time), physical (e.g., height, BMI), or behavioral scores depend on a continuous (e.g., age, duration of schooling) or discrete explanatory variable (e.g., grade). Conventional single-group norming is supported as well.

The last major revision  (v. 4.x) aims at streamlining the grown code base and at unifing the usage of the different modeling approaches by using formula noation and a `family` argument. The new `cnorm()` function serves as a single entry point for both distribution-free and parametric continuous norming. The package now supports one distribution-free (Taylor polynoials) and five parametric families (Beta-binomial, Normal, CMP, Poisson, and SinH-ArcsinH) with consistent S3 methods for prediction, plotting, diagnostics, and model comparison. The release also streamlines automatic degree selection via BIC and improved handling of descending scales.

## Installation

```r
# Released version from CRAN
install.packages("cNORM")

# Development version from GitHub
# install.packages("remotes")
remotes::install_github("WLenhard/cNORM")
```

## Quick start

You need one row per person, with a column for the **raw score** and a column for the **explanatory variable** (e.g., age or grade). The formula `raw ~ group` reads as "norm the raw score depending on group". Replace both names with your own column names.

```r
library(cNORM)

# 1. Fit a model (elfe: reading comprehension, grades 2 to 5)
model <- cnorm(raw ~ group, data = elfe)

# 2. Check the fit: do the percentile curves follow the data without crossing?
# Do the percentile curves sufficiently capture the manifest distribution of 
# raw scores? (Plot is displayed automatically)
plot(model, "percentiles")

# 3. Get the norm score for a raw score of 15 at grade 3
predict(model, age = 3, score = 15)

# ... or calculate the norm scores for new data
newData$norm <- predict(model, age=newData$age, score = newData$raw)

# 4. Create a raw score -> norm score table for grade 3
rawTable(3, model, CI = .9, reliability = .94)
```

Norm scores are T scores (M = 50, SD = 10) by default. Use `scale = "IQ"`, `scale = "z"`, or `scale = c(mean, sd)` for other metrics.

## Choosing a model

All models are fitted with `cnorm()`. The `family` argument selects the method. **If in doubt, start with the default.** It makes no assumption about the distribution of the raw scores.

| `family` | Method | Typical use |
|---|---|---|
| `"poly"` *(default, alias `"taylor"`)* | Taylor polynomials (distribution-free) | Most scales, including skewed distributions and floor or ceiling effects |
| `"betabinomial"` *(alias `"bb"`)* | Beta-binomial regression | Number-correct scores on tests with a fixed number of items (0 to *n*) |
| `"cmp"` | Conway-Maxwell-Poisson regression | Speeded tests and counts, with variance below or above the mean |
| `"poisson"` | Poisson regression | Counts with variance equal to the mean (CMP with ν = 1) |
| `"shash"` | Sinh-arcsinh regression | Continuous scores with age-dependent skewness and tail weight, including zero and negative values |
| `"normal"` *(alias `"gaussian"`)* | Gaussian regression, linear model | Approximately normal scores without floor or ceiling effects, most parsimonious approach that however does not model skewness and thus usually has the poorest fit |

All families support:

* Case weights to correct for non-representative samples (`weights`, see `computeWeights()`), specifically for applying post-stratification to known population shares (raking)
* Descending scales, where lower raw scores mean better performance (`descend = TRUE`)
* Common S3 methods for all families are `predict()`, `plot()`, `summary()`, `print()`, `coef()`, `vcov()`, `logLik()`, `nobs()`, `AIC()`, `BIC()`, `fitted()`, `residuals()`, `normTable()`, `diagnostics()`, `predictMoments()`, and `compare()`

Parametric families (all except `"poly"`) can select the polynomial degrees by BIC with `autoselect = TRUE`. Taylor models select their terms automatically by default.

The vector-based call `cnorm(raw = ..., group = ...)` and the functions `cnorm.betabinomial()`, `cnorm.cmp()`, `cnorm.shash()`, `cnorm.normal()` and `autoselect()` from earlier versions remain available.

For an in-depth tutorial, visit the [project homepage](https://www.psychometrica.de/cNorm_en.html), try the online demonstrations there, and explore the package vignettes.

---

## Workflows

The examples use the datasets included in the package.

### 1. Distribution-free modeling (Taylor polynomials)

```r
# Distribution-free polynomial modelling is the default method in
# cNORM. It flexibly adjusts to the shape of the raw score distribution and is 
# robust against floor or ceiling effects. The example uses the inbuilt ELFE 
# demo dataset (reading comprehension test for elementary school with grade 
# variable; 28 items).

library(cNORM)

# Formula interface ...
cnorm.elfe <- cnorm(raw ~ group, data = elfe)

# ... or the equivalent vector-based call
cnorm.elfe <- cnorm(raw = elfe$raw, group = elfe$group)

# How many terms are needed?
plot(cnorm.elfe, "subset", type = 0)  # adjusted R2 by number of terms
plot(cnorm.elfe, "subset", type = 3)  # raw score RMSE by number of terms

# Optional: fix the number of terms
cnorm.elfe <- cnorm(raw ~ group, data = elfe, terms = 4)

# Optional: fix the polynomial degree for age (t) and/or location (k)
cnorm.elfe <- cnorm(raw ~ group, data = elfe, t = 2, k = 4)

# Inspect the model
plot(cnorm.elfe, "percentiles")
plot(cnorm.elfe, "norm")
plot(cnorm.elfe, "raw")

# Predict norm scores
predict(cnorm.elfe, age = c(3, 3.5), score = c(15, 20))

# Cross-validation across numbers of terms (repeated 80/20 splits)
cnorm.cv(cnorm.elfe$data, max = 10, repetitions = 3)

# Norm score -> raw score tables for three points within grade 3
normTable(c(3, 3.25, 3.5), cnorm.elfe)

# Raw score -> norm score table with 90% confidence intervals
rawTable(3, cnorm.elfe, CI = .9, reliability = .94)
```

For Taylor models, `normTable()` lists norm scores with the corresponding raw scores, and `rawTable()` lists raw scores with the corresponding norm scores. For parametric models, `normTable()` lists raw scores with norm scores, and `rawTable()` is not available.

### 2. Accuracy tests (beta-binomial)

```r
# cNORM can as well model norm data using the beta-binomial
# distribution, which usually performs well on tests with
# a fixed number of dichotomous items without time cutoff.
# Ideal use case: 1PL IRT scale / Rasch modelling
# It is restricted to integer raw scores between 0 and n (number of items).
# The example uses the inbuilt ELFE demo dataset (reading comprehension test
# for elementary school with grade variable; 28 items).

library(cNORM)

# n is the number of items in the test
model.bb <- cnorm(raw ~ group, data = elfe, family = "betabinomial", n = 28)

# Alternative: set the polynomial degree for alpha and beta yourself
model.bb4 <- cnorm(raw ~ group, data = elfe, family = "betabinomial",
                   n = 28, alpha = 4, beta = 3)

# Alternative: select the degrees by BIC
model.bb.auto <- cnorm(raw ~ group, data = elfe, family = "betabinomial",
                       n = 28, autoselect = TRUE)

# Plots and diagnostics
plot(model.bb)
plotNorm(model.bb, width = 1)   # manifest vs. fitted norm scores
summary(model.bb)

# Predict norm scores for new observations
predict(model.bb, age = c(2.0, 2.2, 2.4, 2.6), score = c(10, 15, 13, 22))
predict(model.bb, newdata = data.frame(group = c(2.5, 3.5), raw = c(12, 18)))

# Norm tables with confidence intervals
tables <- normTable(c(2, 3, 4), model.bb, reliability = 0.9)
```

### 3. Speeded tests and counts (CMP and Poisson)

```r
# The Conway-Maxwell-Poisson (CMP) model is designed for count data and speeded tests
# where the raw score is the number of processed items within a time limit.
# It smoothly models location mu(age) and dispersion nu(age), naturally capturing
# under-dispersion (nu > 1; Var < Mean) common in speeded tasks.
# The distribution is restricted to non-negative integers. A finite number of 
# items (max_score) is not a prerequisite, but it can be set explicitely.

library(cNORM)

# CMP models the location (mu) and dispersion (nu) across age.
# nu > 1: variance below the mean, nu < 1: variance above the mean.
# Set max_score if the test has a finite number of items.
# Possible adjustments are location 'mu_degree' and dispersion 'nu_degree'.
model.cmp <- cnorm(fluency ~ age, data = speed, family = "cmp", max_score = 75)

# Poisson special case (nu = 1)
model.pois <- cnorm(fluency ~ age, data = speed, family = "poisson",
                    max_score = 75)

# Alternative: select the degrees by BIC
model.cmp.auto <- cnorm(fluency ~ age, data = speed, family = "cmp",
                        max_score = 75, autoselect = TRUE)

# Model comparison and diagnostics
AIC(model.pois, model.cmp)
BIC(model.pois, model.cmp)
summary(model.cmp, age = speed$age, score = speed$fluency)

# Percentile curves and randomized quantile residuals
plot(model.cmp)
qqnorm(residuals(model.cmp, seed = 1))

# Predictions and norm tables
predict(model.cmp, age = c(7.5, 8.2, 9.0), score = c(18, 24, 30))
tables <- normTable(c(7.5, 8.5), model.cmp, start = 0, end = 60,
                    reliability = 0.88)

# Model-implied mean, variance, skewness and excess kurtosis
predictMoments(model.cmp, age = seq(7, 10, by = 0.5))
```

### 4. Continuous scores (SHASH and normal)

```r
# The Sinh-Arcsinh (ShaSh) distribution is a flexible approach.
# It can handle rational number, including zeros and negative
# values, which pose a problem to Box Cox distributions.
# Shape parameters mu, sigma, epsilon and delta can be adjusted as well.
# The following example uses the inbuilt PPVT4 demo dataset for receptive
# vocabulary development from 3 to 18.

library(cNORM)

# SHASH models location, scale, skewness and tail weight across age.
# ppvt: German PPVT-4 receptive vocabulary data, ages 2.5 to 17
# Possible adjustments are location 'mu_degree', scale 'sigma_degree',
# skewness 'epsilon_degree' and tail weight 'delta_degree'.
model.shash <- cnorm(raw ~ age, data = ppvt, family = "shash")

# Note: For a simple normal distribution, use cnorm.normal() instead of
# cnorm.shash() or set delta to 0 and epsilon to 1. The cnormNormal
# family functions parallel that of ShaSh and poduce sparser models with fewer
# parameters, but their fit is less close to the data.
# Possible adjustments are location 'mu_degree' and scale 'sigma_degree'.
model.norm <- cnorm(raw ~ age, data = ppvt, family = "normal")

# Alternative: select the degrees by BIC
model.shash.auto <- cnorm(raw ~ age, data = ppvt, family = "shash",
                          autoselect = TRUE)

# Compare both models
compare(model.norm, model.shash)
AIC(model.norm, model.shash)
BIC(model.norm, model.shash)

# Inspect, predict, tabulate
plot(model.shash)
summary(model.shash, age = ppvt$age, score = ppvt$raw)
predict(model.shash, age = c(8.9, 10.1), score = c(153, 121))
tables <- normTable(c(10, 15), model.shash, reliability = 0.9)
```

---

## Further options

### Weighting non-representative samples

If your sample deviates from the population, compute weights from the known population shares (raking) and pass them to `cnorm()`.

```r
# Population shares for sex and migration background
margins <- data.frame(variables = c("sex", "sex", "migration", "migration"),
                      levels    = c(1, 2, 0, 1),
                      share     = c(.52, .48, .7, .3))

w <- computeWeights(ppvt, margins)
model.weighted <- cnorm(raw ~ group, data = ppvt, weights = w)
```

### Comparing models

```r
model.poly <- cnorm(raw ~ group, data = elfe)
model.bb   <- cnorm(raw ~ group, data = elfe, family = "betabinomial", n = 28)
compare(model.poly, model.bb)
```

Use AIC and BIC only to compare models of the same type, not Taylor with parametric models.

### Descending scales

```r
# Lower raw scores receive higher norm scores (e.g., errors, reaction times)
elfe$errors <- 28 - elfe$raw
model.err <- cnorm(errors ~ group, data = elfe, family = "betabinomial",
                   n = 28, descend = TRUE)
plot(model.err)
```

### Conventional norming

```r
# Single group without an explanatory variable
cnorm(raw ~ 1, data = elfe)
```

### Graphical user interfaces

If you prefer not to write code, cNORM provides two Shiny apps. They need additional packages, which you will be offered to install on first launch.

```r
cNORM.GUI()    # distribution-free modeling
cNORM.GUI2()   # parametric modeling
```

### Vignettes

```r
vignette("cNORM-Demo", package = "cNORM")
vignette("WeightedRegression", package = "cNORM")
vignette("BetaBinomial", package = "cNORM")
vignette("sinh", package = "cNORM")
vignette("CMP", package = "cNORM")
```

---

## Sample data

The package includes data from psychometric norming studies and public biometric surveys:

* `elfe`: Sentence comprehension test from ELFE 1-6 (Lenhard & Schneider, 2006; *N* = 1,400, grades 2–5).
* `speed`: Synthetic word reading fluency data modeled on ELFE II (Lenhard, Lenhard & Schneider, 2017; *N* = 1,438).
* `ppvt`: German adaptation of the PPVT-4 vocabulary test (A. Lenhard, Lenhard, Segerer & Suggate, 2015; *N* = 4,542, ages 2.5–17).
* `CDC`: NHANES growth data (height, weight, BMI) from age 2 to 25 (CDC, 2012; *N* = 45,035).

Type `?elfe`, `?speed`, `?ppvt`, or `?CDC` for details.

## Terms of use, license and declaration of interest
cNORM is licensed under GNU Affero General Public License v3 (AGPL-3.0). This means that copyrighted parts of cNORM can be used free of charge for commercial and non-commercial purposes that run under this same license, retain the copyright notice, provide their source code and correctly cite cNORM. Copyright protection includes, for example, the reproduction and distribution of source code or parts of the source code of cNORM. The integration of the package into a server environment in order to access the functionality of the software (e.g. for online delivery of norm scores) is also subject to this license. However, a regression function determined with cNORM, the norm tables and plots are not subject to copyright protection and may be used freely without preconditions. If you want to apply cNORM in a way that is not compatible with the terms of the AGPL 3.0 license, please do not hesitate to contact us to negotiate individual conditions. If you want to use cNORM for scientific publications, we would also ask you to quote the source.

The authors would like to thank WPS (<https://www.wpspublish.com/>) for providing funding for developing, integrating and evaluating weighting and post-stratification in the cNORM package. The research project was conducted in 2022.

## References

* Gary, S., Lenhard, W., Lenhard, A., & Herzberg, D. (2023a). A tutorial on automatic post-stratification and weighting in conventional and regression-based norming of psychometric tests. *Behavior Research Methods*, 55, 3695–3711. https://doi.org/10.3758/s13428-023-02207-0
* Gary, S., Lenhard, A., Lenhard, W., & Herzberg, D. S. (2023b). Reducing the bias of norm scores in non-representative samples: Weighting as an adjunct to continuous norming methods. *Assessment*, 30(8), 2491–2509. https://doi.org/10.1177/10731911231153832
* Lenhard, A., Lenhard, W., Segerer, R., & Suggate, S. (2015). *Peabody Picture Vocabulary Test - Revision IV (Deutsche Adaption)*. Frankfurt a. M.: Pearson Assessment.
* Lenhard, A., Lenhard, W., Suggate, S., & Segerer, R. (2016). A continuous solution to the norming problem. *Assessment*, 25(1), 112–125. https://doi.org/10.1177/1073191116656437
* Lenhard, A., Lenhard, W., & Gary, S. (2018). Continuous Norming (cNORM). The Comprehensive R Archive Network, Package cNORM. https://CRAN.R-project.org/package=cNORM
* Lenhard, A., Lenhard, W., & Gary, S. (2019). Continuous norming of psychometric tests: A simulation study of parametric and semi-parametric approaches. *PLoS ONE*, 14(9), e0222279. https://doi.org/10.1371/journal.pone.0222279
* Lenhard, W., & Lenhard, A. (2021). Improvement of norm score quality via regression-based continuous norming. *Educational and Psychological Measurement*, 81(2), 229–261. https://doi.org/10.1177/0013164420928457
* Lenhard, W., Lenhard, A., & Schneider, W. (2017). *ELFE II: Ein Leseverständnistest für Erst- bis Siebtklässler*. Göttingen: Hogrefe.
* Lenhard, W., & Schneider, W. (2006). *Ein Leseverständnistest für Erst- bis Sechstklässler*. Göttingen: Hogrefe.
<!-- badges: start -->
[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version/cNORM)](https://cran.r-project.org/package=cNORM)
[![R-CMD-check](https://github.com/WLenhard/cNORM/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/WLenhard/cNORM/actions/workflows/R-CMD-check.yaml)
[![CRAN RStudio mirror downloads](https://cranlogs.r-pkg.org/badges/cNORM)](https://cran.r-project.org/package=cNORM)
[![CRAN RStudio mirror downloads](https://cranlogs.r-pkg.org/badges/grand-total/cNORM?color=blue)](https://r-pkg.org/pkg/cNORM)
[![Lifecycle: stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
<!-- badges: end -->
<img src="vignettes/logo.png" align="right" style="border:0;">

# cNORM

**cNORM** (A. Lenhard, W. Lenhard & S. Gary) is an R package for creating continuous test norms in psychometrics and biometrics.

Conventional norming splits a sample into age or grade bands and builds a separate norm table for each. This requires large subsamples and can produce jumps between neighboring tables. cNORM instead models all groups together, so that norm scores change smoothly with age and can be computed for any age within the observed range.

cNORM was developed for psychometric and educational tests (e.g., vocabulary development: A. Lenhard, Lenhard, Segerer & Suggate, 2015; written language acquisition: W. Lenhard, Lenhard & Schneider, 2017). It applies wherever mental (e.g., reaction time), physical (e.g., height, BMI), or behavioral scores depend on a continuous (e.g., age, duration of schooling) or discrete explanatory variable (e.g., grade). Conventional single-group norming is supported as well.

*A note on version 4.0.0*: This major revision aims at streamlining the grown code base and at unifing the usage of the different modeling approaches by using formula noation and a `family` argument. The new `cnorm()` function serves as a single entry point for both distribution-free and parametric continuous norming. The package now supports six parametric families (Taylor, Beta-binomial, Normal, CMP, Poisson, and SHASH) with consistent S3 methods for prediction, plotting, diagnostics, and model comparison. The release also introduces automatic degree selection via BIC and improved handling of descending scales.

## Installation

```r
# Released version from CRAN
install.packages("cNORM")

# Development version from GitHub
# install.packages("remotes")
remotes::install_github("WLenhard/cNORM")
```

## Quick start

You need one row per person, with a column for the **raw score** and a column for the **explanatory variable** (e.g., age or grade). The formula `raw ~ group` reads as "norm the raw score depending on group". Replace both names with your own column names.

```r
library(cNORM)

# 1. Fit a model (elfe: reading comprehension, grades 2 to 5)
model <- cnorm(raw ~ group, data = elfe)

# 2. Check the fit: do the percentile curves follow the data without crossing?
# Do the percentile curves sufficiently capture the manifest distribution of 
# raw scores? (Plot is displayed automatically)
plot(model, "percentiles")

# 3. Get the norm score for a raw score of 15 at grade 3
predict(model, age = 3, score = 15)

# ... or calculate the norm scores for new data
newData$norm <- predict(model, age=newData$age, score = newData$raw)

# 4. Create a raw score -> norm score table for grade 3
rawTable(3, model, CI = .9, reliability = .94)
```

Norm scores are T scores (M = 50, SD = 10) by default. Use `scale = "IQ"`, `scale = "z"`, or `scale = c(mean, sd)` for other metrics.

## Choosing a model

All models are fitted with `cnorm()`. The `family` argument selects the method. **If in doubt, start with the default.** It makes no assumption about the distribution of the raw scores.

| `family` | Method | Typical use |
|---|---|---|
| `"poly"` *(default, alias `"taylor"`)* | Taylor polynomials (distribution-free) | Most scales, including skewed distributions and floor or ceiling effects |
| `"betabinomial"` *(alias `"bb"`)* | Beta-binomial regression | Number-correct scores on tests with a fixed number of items (0 to *n*) |
| `"cmp"` | Conway-Maxwell-Poisson regression | Speeded tests and counts, with variance below or above the mean |
| `"poisson"` | Poisson regression | Counts with variance equal to the mean (CMP with ν = 1) |
| `"shash"` | Sinh-arcsinh regression | Continuous scores with age-dependent skewness and tail weight, including zero and negative values |
| `"normal"` *(alias `"gaussian"`)* | Gaussian regression, linear model | Approximately normal scores without floor or ceiling effects, most parsimonious approach that however does not model skewness and thus usually has the poorest fit |

All families support:

* Case weights to correct for non-representative samples (`weights`, see `computeWeights()`), specifically for applying post-stratification to known population shares (raking)
* Descending scales, where lower raw scores mean better performance (`descend = TRUE`)
* Common S3 methods for all families are `predict()`, `plot()`, `summary()`, `print()`, `coef()`, `vcov()`, `logLik()`, `nobs()`, `AIC()`, `BIC()`, `fitted()`, `residuals()`, `normTable()`, `diagnostics()`, `predictMoments()`, and `compare()`

Parametric families (all except `"poly"`) can select the polynomial degrees by BIC with `autoselect = TRUE`. Taylor models select their terms automatically by default.

The vector-based call `cnorm(raw = ..., group = ...)` and the functions `cnorm.betabinomial()`, `cnorm.cmp()`, `cnorm.shash()`, `cnorm.normal()` and `autoselect()` from earlier versions remain available.

For an in-depth tutorial, visit the [project homepage](https://www.psychometrica.de/cNorm_en.html), try the online demonstrations there, and explore the package vignettes.

---

## Workflows

The examples use the datasets included in the package.

### 1. Distribution-free modeling (Taylor polynomials)

```r
# Distribution-free polynomial modelling is the default method in
# cNORM. It flexibly adjusts to the shape of the raw score distribution and is 
# robust against floor or ceiling effects. The example uses the inbuilt ELFE 
# demo dataset (reading comprehension test for elementary school with grade 
# variable; 28 items).

library(cNORM)

# Formula interface ...
cnorm.elfe <- cnorm(raw ~ group, data = elfe)

# ... or the equivalent vector-based call
cnorm.elfe <- cnorm(raw = elfe$raw, group = elfe$group)

# How many terms are needed?
plot(cnorm.elfe, "subset", type = 0)  # adjusted R2 by number of terms
plot(cnorm.elfe, "subset", type = 3)  # raw score RMSE by number of terms

# Optional: fix the number of terms
cnorm.elfe <- cnorm(raw ~ group, data = elfe, terms = 4)

# Optional: fix the polynomial degree for age (t) and/or location (k)
cnorm.elfe <- cnorm(raw ~ group, data = elfe, t = 2, k = 4)

# Inspect the model
plot(cnorm.elfe, "percentiles")
plot(cnorm.elfe, "norm")
plot(cnorm.elfe, "raw")

# Predict norm scores
predict(cnorm.elfe, age = c(3, 3.5), score = c(15, 20))

# Cross-validation across numbers of terms (repeated 80/20 splits)
cnorm.cv(cnorm.elfe$data, max = 10, repetitions = 3)

# Norm score -> raw score tables for three points within grade 3
normTable(c(3, 3.25, 3.5), cnorm.elfe)

# Raw score -> norm score table with 90% confidence intervals
rawTable(3, cnorm.elfe, CI = .9, reliability = .94)
```

For Taylor models, `normTable()` lists norm scores with the corresponding raw scores, and `rawTable()` lists raw scores with the corresponding norm scores. For parametric models, `normTable()` lists raw scores with norm scores, and `rawTable()` is not available.

### 2. Accuracy tests (beta-binomial)

```r
# cNORM can as well model norm data using the beta-binomial
# distribution, which usually performs well on tests with
# a fixed number of dichotomous items without time cutoff.
# Ideal use case: 1PL IRT scale / Rasch modelling
# It is restricted to integer raw scores between 0 and n (number of items).
# The example uses the inbuilt ELFE demo dataset (reading comprehension test
# for elementary school with grade variable; 28 items).

library(cNORM)

# n is the number of items in the test
model.bb <- cnorm(raw ~ group, data = elfe, family = "betabinomial", n = 28)

# Alternative: set the polynomial degree for alpha and beta yourself
model.bb4 <- cnorm(raw ~ group, data = elfe, family = "betabinomial",
                   n = 28, alpha = 4, beta = 3)

# Alternative: select the degrees by BIC
model.bb.auto <- cnorm(raw ~ group, data = elfe, family = "betabinomial",
                       n = 28, autoselect = TRUE)

# Plots and diagnostics
plot(model.bb)
plotNorm(model.bb, width = 1)   # manifest vs. fitted norm scores
summary(model.bb)

# Predict norm scores for new observations
predict(model.bb, age = c(2.0, 2.2, 2.4, 2.6), score = c(10, 15, 13, 22))
predict(model.bb, newdata = data.frame(group = c(2.5, 3.5), raw = c(12, 18)))

# Norm tables with confidence intervals
tables <- normTable(c(2, 3, 4), model.bb, reliability = 0.9)
```

### 3. Speeded tests and counts (CMP and Poisson)

```r
# The Conway-Maxwell-Poisson (CMP) model is designed for count data and speeded tests
# where the raw score is the number of processed items within a time limit.
# It smoothly models location mu(age) and dispersion nu(age), naturally capturing
# under-dispersion (nu > 1; Var < Mean) common in speeded tasks.
# The distribution is restricted to non-negative integers. A finite number of 
# items (max_score) is not a prerequisite, but it can be set explicitely.

library(cNORM)

# CMP models the location (mu) and dispersion (nu) across age.
# nu > 1: variance below the mean, nu < 1: variance above the mean.
# Set max_score if the test has a finite number of items.
# Possible adjustments are location 'mu_degree' and dispersion 'nu_degree'.
model.cmp <- cnorm(fluency ~ age, data = speed, family = "cmp", max_score = 75)

# Poisson special case (nu = 1)
model.pois <- cnorm(fluency ~ age, data = speed, family = "poisson",
                    max_score = 75)

# Alternative: select the degrees by BIC
model.cmp.auto <- cnorm(fluency ~ age, data = speed, family = "cmp",
                        max_score = 75, autoselect = TRUE)

# Model comparison and diagnostics
AIC(model.pois, model.cmp)
BIC(model.pois, model.cmp)
summary(model.cmp, age = speed$age, score = speed$fluency)

# Percentile curves and randomized quantile residuals
plot(model.cmp)
qqnorm(residuals(model.cmp, seed = 1))

# Predictions and norm tables
predict(model.cmp, age = c(7.5, 8.2, 9.0), score = c(18, 24, 30))
tables <- normTable(c(7.5, 8.5), model.cmp, start = 0, end = 60,
                    reliability = 0.88)

# Model-implied mean, variance, skewness and excess kurtosis
predictMoments(model.cmp, age = seq(7, 10, by = 0.5))
```

### 4. Continuous scores (SHASH and normal)

```r
# The Sinh-Arcsinh (ShaSh) distribution is a flexible approach.
# It can handle rational number, including zeros and negative
# values, which pose a problem to Box Cox distributions.
# Shape parameters mu, sigma, epsilon and delta can be adjusted as well.
# The following example uses the inbuilt PPVT4 demo dataset for receptive
# vocabulary development from 3 to 18.

library(cNORM)

# SHASH models location, scale, skewness and tail weight across age.
# ppvt: German PPVT-4 receptive vocabulary data, ages 2.5 to 17
# Possible adjustments are location 'mu_degree', scale 'sigma_degree',
# skewness 'epsilon_degree' and tail weight 'delta_degree'.
model.shash <- cnorm(raw ~ age, data = ppvt, family = "shash")

# Note: For a simple normal distribution, use cnorm.normal() instead of
# cnorm.shash() or set delta to 0 and epsilon to 1. The cnormNormal
# family functions parallel that of ShaSh and poduce sparser models with fewer
# parameters, but their fit is less close to the data.
# Possible adjustments are location 'mu_degree' and scale 'sigma_degree'.
model.norm <- cnorm(raw ~ age, data = ppvt, family = "normal")

# Alternative: select the degrees by BIC
model.shash.auto <- cnorm(raw ~ age, data = ppvt, family = "shash",
                          autoselect = TRUE)

# Compare both models
compare(model.norm, model.shash)
AIC(model.norm, model.shash)
BIC(model.norm, model.shash)

# Inspect, predict, tabulate
plot(model.shash)
summary(model.shash, age = ppvt$age, score = ppvt$raw)
predict(model.shash, age = c(8.9, 10.1), score = c(153, 121))
tables <- normTable(c(10, 15), model.shash, reliability = 0.9)
```

---

## Further options

### Weighting non-representative samples

If your sample deviates from the population, compute weights from the known population shares (raking) and pass them to `cnorm()`.

```r
# Population shares for sex and migration background
margins <- data.frame(variables = c("sex", "sex", "migration", "migration"),
                      levels    = c(1, 2, 0, 1),
                      share     = c(.52, .48, .7, .3))

w <- computeWeights(ppvt, margins)
model.weighted <- cnorm(raw ~ group, data = ppvt, weights = w)
```

### Comparing models

```r
model.poly <- cnorm(raw ~ group, data = elfe)
model.bb   <- cnorm(raw ~ group, data = elfe, family = "betabinomial", n = 28)
compare(model.poly, model.bb)
```

Use AIC and BIC only to compare models of the same type, not Taylor with parametric models.

### Descending scales

```r
# Lower raw scores receive higher norm scores (e.g., errors, reaction times)
elfe$errors <- 28 - elfe$raw
model.err <- cnorm(errors ~ group, data = elfe, family = "betabinomial",
                   n = 28, descend = TRUE)
plot(model.err)
```

### Conventional norming

```r
# Single group without an explanatory variable
cnorm(raw ~ 1, data = elfe)
```

### Graphical user interfaces

If you prefer not to write code, cNORM provides two Shiny apps. They need additional packages, which you will be offered to install on first launch.

```r
cNORM.GUI()    # distribution-free modeling
cNORM.GUI2()   # parametric modeling
```

### Vignettes

```r
vignette("cNORM-Demo", package = "cNORM")
vignette("WeightedRegression", package = "cNORM")
vignette("BetaBinomial", package = "cNORM")
vignette("sinh", package = "cNORM")
vignette("CMP", package = "cNORM")
```

---

## Sample data

The package includes data from psychometric norming studies and public biometric surveys:

* `elfe`: Sentence comprehension test from ELFE 1-6 (Lenhard & Schneider, 2006; *N* = 1,400, grades 2–5).
* `speed`: Synthetic word reading fluency data modeled on ELFE II (Lenhard, Lenhard & Schneider, 2017; *N* = 1,438).
* `ppvt`: German adaptation of the PPVT-4 vocabulary test (A. Lenhard, Lenhard, Segerer & Suggate, 2015; *N* = 4,542, ages 2.5–17).
* `CDC`: NHANES growth data (height, weight, BMI) from age 2 to 25 (CDC, 2012; *N* = 45,035).

Type `?elfe`, `?speed`, `?ppvt`, or `?CDC` for details.

## Terms of use, license and declaration of interest
cNORM is licensed under GNU Affero General Public License v3 (AGPL-3.0). This means that copyrighted parts of cNORM can be used free of charge for commercial and non-commercial purposes that run under this same license, retain the copyright notice, provide their source code and correctly cite cNORM. Copyright protection includes, for example, the reproduction and distribution of source code or parts of the source code of cNORM. The integration of the package into a server environment in order to access the functionality of the software (e.g. for online delivery of norm scores) is also subject to this license. However, a regression function determined with cNORM, the norm tables and plots are not subject to copyright protection and may be used freely without preconditions. If you want to apply cNORM in a way that is not compatible with the terms of the AGPL 3.0 license, please do not hesitate to contact us to negotiate individual conditions. If you want to use cNORM for scientific publications, we would also ask you to quote the source.

The authors would like to thank WPS (<https://www.wpspublish.com/>) for providing funding for developing, integrating and evaluating weighting and post-stratification in the cNORM package. The research project was conducted in 2022.

## References

* Gary, S., Lenhard, W., Lenhard, A., & Herzberg, D. (2023a). A tutorial on automatic post-stratification and weighting in conventional and regression-based norming of psychometric tests. *Behavior Research Methods*, 55, 3695–3711. https://doi.org/10.3758/s13428-023-02207-0
* Gary, S., Lenhard, A., Lenhard, W., & Herzberg, D. S. (2023b). Reducing the bias of norm scores in non-representative samples: Weighting as an adjunct to continuous norming methods. *Assessment*, 30(8), 2491–2509. https://doi.org/10.1177/10731911231153832
* Lenhard, A., Lenhard, W., Segerer, R., & Suggate, S. (2015). *Peabody Picture Vocabulary Test - Revision IV (Deutsche Adaption)*. Frankfurt a. M.: Pearson Assessment.
* Lenhard, A., Lenhard, W., Suggate, S., & Segerer, R. (2016). A continuous solution to the norming problem. *Assessment*, 25(1), 112–125. https://doi.org/10.1177/1073191116656437
* Lenhard, A., Lenhard, W., & Gary, S. (2018). Continuous Norming (cNORM). The Comprehensive R Archive Network, Package cNORM. https://CRAN.R-project.org/package=cNORM
* Lenhard, A., Lenhard, W., & Gary, S. (2019). Continuous norming of psychometric tests: A simulation study of parametric and semi-parametric approaches. *PLoS ONE*, 14(9), e0222279. https://doi.org/10.1371/journal.pone.0222279
* Lenhard, W., & Lenhard, A. (2021). Improvement of norm score quality via regression-based continuous norming. *Educational and Psychological Measurement*, 81(2), 229–261. https://doi.org/10.1177/0013164420928457
* Lenhard, W., Lenhard, A., & Schneider, W. (2017). *ELFE II: Ein Leseverständnistest für Erst- bis Siebtklässler*. Göttingen: Hogrefe.
* Lenhard, W., & Schneider, W. (2006). *Ein Leseverständnistest für Erst- bis Sechstklässler*. Göttingen: Hogrefe.
