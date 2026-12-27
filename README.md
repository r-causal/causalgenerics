
<!-- README.md is generated from README.Rmd. Please edit that file -->

# causalgenerics

<!-- badges: start -->

[![R-CMD-check](https://github.com/r-causal/causalgenerics/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/r-causal/causalgenerics/actions/workflows/R-CMD-check.yaml)
[![R-universe
version](https://r-causal.r-universe.dev/causalgenerics/badges/version)](https://r-causal.r-universe.dev/causalgenerics)
[![CRAN
status](https://www.r-pkg.org/badges/version/causalgenerics)](https://CRAN.R-project.org/package=causalgenerics)
<!-- badges: end -->

causalgenerics is the shared generics package for the r-causal
ecosystem. It provides a near-zero-dependency home for the S3 generics
that packages such as propensity, halfmoon, positively, and balancing
register methods on. Owning the generic definitions in one place means
that attaching several r-causal packages at once produces no masking:
each package contributes methods to a common generic instead of
redefining the function.

The package is modeled on the [generics](https://generics.r-lib.org)
package, which provides commonly used S3 generics for the same reason:
so that packages can share a definition instead of each defining their
own.

## Installation

You can install the released version of causalgenerics from
[CRAN](https://cran.r-project.org/) with:

``` r
install.packages("causalgenerics")
```

You can install the development version of causalgenerics from
[r-causal.r-universe.dev](https://r-causal.r-universe.dev/) with:

``` r
install.packages(
  "causalgenerics",
  repos = c("https://r-causal.r-universe.dev", getOption("repos"))
)
```

You can also install the development version of causalgenerics from
source from [GitHub](https://github.com/r-causal/causalgenerics) with:

``` r
# install.packages("pak")
pak::pak("r-causal/causalgenerics")
```

Most users will get causalgenerics as a dependency of another r-causal
package rather than installing it directly.

## What causalgenerics provides

causalgenerics owns eight generics: `ipw()`, `aipw()`, `as_marginal()`,
`as_conditional()`, `ess()`, `is_causal_wt()`, `estimand()`, and
`estimand<-()`. Alongside them it supplies the classes those generics
return or are written against, the constructors that build them, and the
helpers that classify an exposure. The generics are intentionally
minimal: method-specific arguments are passed through `...`, and the
concrete weight classes and model methods live in the packages that own
them.

### Causal weights

- `ess()` computes the effective sample size of a set of weights. Its
  default method uses the Kish formula and works on any numeric vector,
  including every causal weight class.
- `is_causal_wt()`, `estimand()`, and `estimand<-()` inspect and update
  the metadata a causal weight vector carries.

### Inverse probability weighting

- `ipw()` estimates causal effects from a fitted weighting model and a
  weighted outcome model. propensity provides methods for propensity
  score models such as a `glm()` fit, and balancing provides one for its
  fitted balancing weights.
- `aipw()` estimates causal effects by augmented inverse probability
  weighting, a doubly robust method. It takes a fitted weighting model
  and an outcome model fitted without weights. Packages that define the
  weighting model classes, such as propensity, provide the methods.
- `as_marginal()` presents a result’s causal contrast estimates, and
  `as_conditional()` presents the outcome model’s coefficients, for a
  result that supports that reading.
- `pool_ipw()` combines results fitted to multiply imputed datasets by
  Rubin’s rules, with the Barnard-Rubin small-sample degrees of freedom.
  The results must all come from the same estimator. It returns an
  `ipw_pooled` result for `ipw()` results, and for `aipw()` results an
  `aipw_pooled` result, a subclass of `ipw_pooled`.

The `ipw` and `ipw_pooled` classes both support `print()`, `coef()`,
`vcov()`, `confint()`, `nobs()`, `estimand()`, and `as.data.frame()`.
Which inference a result can report depends on what the fitting method
supplied.

### Exposures

- `detect_exposure_type()` classifies an exposure as binary,
  categorical, or continuous, counting only observed values, so a
  missing value is never read as a level of its own.
- `match_exposure_type()` resolves the type a caller declared against
  the types a function supports, detecting it when the caller asked for
  detection, and `check_forced_type()` refuses a declared type the data
  cannot carry.
- `observed_values()`, `has_two_levels()`, and `is_categorical()` are
  the readings detection is built from.
- `joint_exposure()` crosses two discrete treatments into one
  categorical exposure with a level per combination.
  `is_joint_exposure()`, `joint_components()`, and `joint_reference()`
  read back the declaration: whether a vector is one, the two treatments
  and their levels, and the reference combination the effects are
  reported against.

### For package developers

- `new_causal_wts()` builds a concrete subclass of the abstract
  `causal_wts` weight class, which inherits the accessors, the
  summaries, and the comparison operators registered here.
  `causal_wts_ptype2()` supplies the shared rule for combining two
  weight vectors of one class.
- `new_ipw()` builds the `ipw` result an `ipw()` method returns, so that
  it carries the shared reporting methods. `new_aipw()` builds the
  `aipw` result an `aipw()` method returns, which inherits those methods
  from `ipw`.
- `new_ipw_model()` attaches the covariance implied by the two-step
  estimation to a component model of an `ipw` result, which is what the
  conditional reading reports its standard errors from.

Packages in the r-causal ecosystem import causalgenerics and register
their methods against these generics. Because each generic is defined
once, a user can attach any combination of those packages without one
masking another.

## Examples

``` r
library(causalgenerics)

# Unequal weights reduce the effective sample size.
ess(c(1, 1, 1, 1))
#> [1] 4
ess(c(1, 1, 1, 5))
#> [1] 2.285714

# A missing value is not counted as another exposure level.
detect_exposure_type(c(0, 1, NA, 1))
#> ℹ Treating `.exposure` as binary
#> [1] "binary"

# Cross two treatments into one exposure with a level per combination.
treatment <- joint_exposure(
  medication = c(0, 1, 0, 1),
  exercise = c(0, 0, 1, 1)
)

levels(treatment)
#> [1] "medication = 0, exercise = 0" "medication = 1, exercise = 0"
#> [3] "medication = 0, exercise = 1" "medication = 1, exercise = 1"
joint_components(treatment)
#> $medication
#> [1] "0" "1"
#> 
#> $exercise
#> [1] "0" "1"
joint_reference(treatment)
#> [1] "medication = 0, exercise = 0"
```
