# causalgenerics (development version)

* New generic `aipw()` for augmented inverse probability weighted (doubly
  robust) estimation. Like `ipw()`, it dispatches on the weighting object, such
  as a fitted propensity score model, and a method also takes an outcome model
  fitted without weights. Packages such as propensity provide the methods for
  the weighting models they support.

* The new constructor `new_aipw()` builds the result an `aipw()` method returns.
  It takes the same eight fields as `new_ipw()` and makes the same checks. The
  result has class `c("aipw", "ipw")`, so every `ipw` accessor, both
  presentation modes, and `pool_ipw()` work on it unchanged. Its `print()`
  method names the augmented estimator and labels the outcome model `Outcome
  Model (unweighted):`. `weights()` returns `NULL` on such a result, because its
  outcome model is fitted without weights.

* Pooling `aipw()` results with `pool_ipw()` returns a result of class
  `c("aipw_pooled", "ipw_pooled")`, whose printed summary names the pooled
  augmented estimator. A set mixing `aipw()` and `ipw()` results is refused with
  an error of class `causalgenerics_pool_mismatch_estimator`.

# causalgenerics 0.2.0

## Breaking changes

No package on CRAN depended on causalgenerics 0.1.0, so these changes affect
code that calls the package directly.

* `as.data.frame()` on an `ipw` result now returns a tidier-shaped table of the
  effect estimates rather than a copy of the `estimates` component. Its columns
  are `term`, `contrast` when the result names contrasts, `group` when it names
  subgroups, `estimate`, `std.error`, `statistic`, and `p.value`. The storage
  names `effect`, `std.err`, and `z` no longer appear, and neither do
  `ci.lower`, `ci.upper`, and `conf.level`. Use the new `conf.int = TRUE` to
  append `conf.low` and `conf.high`, and `conf.level` to choose the level they
  report. `conf.level` defaults to 0.95. The stored bounds are returned when
  every row records the level asked for; otherwise the normal approximation is
  built from the estimate and its standard error. So a result that stores 90
  percent bounds, which 0.1.0 returned as stored, now reports 0.95 normal
  bounds under `conf.int = TRUE` and returns its stored bounds only with
  `conf.level = 0.9`. `as.data.frame()` on a pooled result differs here: by
  default it reports the level the result records. `exponentiate = TRUE` still
  moves the `log(rr)` and `log(or)` rows to their natural scale and relabels
  them `rr` and `or`. The `estimates` component itself is unchanged and is
  still available as `result$estimates`.

* The column that names the contrasts of a categorical exposure is now
  `contrast` rather than `comparison`, in the `estimates` frame `new_ipw()`
  takes and in the table `as.data.frame()` returns. `contrast` is the name
  `mice::pool()` and marginaleffects use for the same column. The old name is
  still read as an alias wherever the column is read, so existing results
  label and report their rows as before. An `ipw()` method should write
  `contrast`.

* The arguments `as.data.frame()` adds on `ipw` and `ipw_pooled` results
  (`conf.int`, `conf.level`, `exponentiate`, `effects`, and `call`) now come
  after `...` and must be written by their full names. In 0.1.0 `exponentiate`
  came before the dots, so it could be passed by position or abbreviated. Such
  a call would now be collected by `...` and return the log-scale table, so
  `as.data.frame()` refuses it with an error of class
  `causalgenerics_invalid_argument`: it refuses any unnamed argument in `...`
  and any named one whose name is a prefix of an argument after the dots.
  Replace `as.data.frame(x, NULL, FALSE, TRUE)` and
  `as.data.frame(x, exp = TRUE)` with `as.data.frame(x, exponentiate = TRUE)`.
  Other named arguments in `...`, such as the `stringsAsFactors` that
  `data.frame()` passes, are still accepted and ignored.

* `as.data.frame()` now requires `exponentiate` to be a single `TRUE` or
  `FALSE`. In 0.1.0 a number such as `exponentiate = 1` exponentiated the
  ratios; it is now an error of class `causalgenerics_invalid_argument`. The
  new `conf.int` must also be a single `TRUE` or `FALSE`, and `conf.level` a
  single number between 0 and 1.

* `new_ipw()` now checks the `estimates` frame it is given. It must be a data
  frame with an `effect` column of strings or factor levels and no missing
  values, and an optional `group` column must be character with no missing
  values. Anything else is an error of class
  `causalgenerics_invalid_argument_estimates`. It also checks its new `effects`
  and `readings` arguments (see below). In 0.1.0 `new_ipw()` stored whatever it
  was given.

* The object `new_ipw()` returns now has eight components rather than six:
  `effects` and `readings` follow `fit`. The first six are unchanged in name
  and position. Code that tests the length or the names of a result needs
  updating.

* `print()` on an `ipw` result now writes an `Effects:` line after the
  estimand, and heads the table `Marginal estimates:` rather than
  `Estimates:`. The table itself is unchanged for a marginal result.

## New features

* New generics `as_marginal()` and `as_conditional()` choose which estimates an
  `ipw` or `ipw_pooled` result presents: the causal contrasts the method
  targeted, or the coefficients of the outcome model. They return a modified
  copy and refit nothing. A result supports both readings unless the package
  that built it restricted them through the `readings` argument of `new_ipw()`,
  and asking for a reading a result does not support is an error of class
  `causalgenerics_unsupported_reading`. On a pooled result, asking for a
  reading the pooling could not compute is an error of class
  `causalgenerics_pool_missing_surface`.

* `ipw` results now have methods for `coef()`, `vcov()`, `confint()`, `nobs()`,
  `df.residual()`, `weights()`, `model.frame()`, and `estimand()`. `coef()`,
  `vcov()`, `confint()`, and `as.data.frame()` report the reading the result
  presents and take an `effects` argument to name the other reading for one
  call. `vcov()` reads the covariance a method attaches to its `estimates`
  frame as the `ipw_vcov` attribute, and when there is none it raises an error
  of class `causalgenerics_no_vcov` rather than building one from the standard
  errors. In the conditional reading, standard errors come only from the
  corrected covariance attached with `new_ipw_model()`, never from the outcome
  model's own: without it, `vcov()`, `confint()`, and `as.data.frame()` raise an
  error of class `causalgenerics_no_conditional_vcov`, and `print()` shows the
  coefficients with a note. `model.frame()` drops the `(weights)` column,
  which `weights()` reports instead. There is deliberately no `estimand<-()`
  method for a result, since relabeling an estimate does not recompute it.

* New `new_ipw_model()` lets an `ipw()` method attach the covariance of the
  two-step estimation to a component model, so that `vcov()` on the model
  accounts for the weights having been estimated. Neither the model's own
  covariance nor a robust covariance that treats the weights as fixed is the
  covariance of the two-step estimator. Everything else about the model reaches
  its own methods. For the conditional reading, both dimnames of the matrix must
  be the outcome model's coefficient names, in any order; a block that cannot
  be paired with them is refused with an error of class
  `causalgenerics_conditional_vcov_mismatch`.

* With `exponentiate = TRUE`, a conditional table, pooled or not,
  exponentiates every coefficient when the outcome model has a `logit` or `log`
  link. The coefficient on a single predictor becomes an odds ratio under a
  `logit` link and a ratio of conditional means under a `log` link, which is a
  risk ratio for a binary outcome and a rate ratio for a count; a product term
  becomes a ratio of two such ratios. Any other link is an error of class
  `causalgenerics_exponentiate_link`.

* New `pool_ipw()` combines `ipw` results fitted to multiply imputed datasets
  by Rubin's rules and returns an object of class `ipw_pooled`. It takes a
  list of at least two results or the `mira` object that `with()` returns for
  a mice `mids` object, without depending on mice. The degrees of freedom
  carry the Barnard-Rubin small-sample adjustment, and every interval and
  p-value is referred to t on each effect's own degrees of freedom. The
  complete-data degrees of freedom come from `dfcom` or are read off the
  results; when nothing reports them, a large sample is assumed with a warning.
  Ratio effects are pooled on the log scale.

  The results must agree on their estimand, standard error method, and outcome
  model link; on the presentation mode they record, unless `effects` is
  supplied; on the effects they report, in order, in the reading being pooled;
  and on that reading's stored confidence level, unless `conf_level` is
  supplied. A disagreement is an error of class `causalgenerics_pool_mismatch`.
  Both readings are pooled whenever both can be, and the one not presented is
  stored under `alternate`, so `as_marginal()` and `as_conditional()` move the
  pooled result between them without pooling again. When the other reading
  cannot be pooled, `alternate` records why, and a disagreement confined to
  that reading is recorded there rather than refused.

  `ipw_pooled` results have methods for `print()`, `coef()`, `vcov()`,
  `confint()`, `nobs()`, `estimand()`, and `as.data.frame()`, which adds a
  `df` column and by default reports bounds at the level the result records.

* New `joint_exposure()` crosses two discrete treatments into one categorical
  exposure, for analyses that intervene on both treatments jointly. Each level
  is one combination of treatment values, and the first level crosses the two
  treatments' reference levels. The result is a factor, so `model.matrix()`
  treats it as one, and it records which treatments were crossed and their
  levels, which `is_joint_exposure()`, `joint_components()`, and
  `joint_reference()` read back. It takes exactly two named components with
  distinct names. Every cell of the crossing must be observed at least once in
  the data; an empty cell is refused because contrasts involving it would have
  no data to estimate them from. A component with a missing value or a single
  observed level is refused too. Operations that keep every cell, such as `[`,
  `sort()`, and combining two joint exposures of the same crossing, keep the
  declaration. `droplevels()`, `x[i, drop = TRUE]`, `levels<-`, and combining
  with a plain factor or with a different crossing warn and return a plain
  factor; combining with a character vector warns and returns a character
  vector. `unlist()`, and `c()` with a plain factor first, return a plain
  factor without a warning; use `vctrs::vec_c()` instead.

* New exposure-type functions give the r-causal packages one shared reading of
  whether an exposure is binary, categorical, or continuous.
  `detect_exposure_type()` classifies a vector, counting only observed values:
  two observed values are binary; a factor or character vector with more is
  categorical; any vector that is neither a factor nor a character vector,
  logical included, is categorical when it takes fewer distinct values than 20
  percent of its non-missing observations, and continuous otherwise.
  `match_exposure_type()` resolves a declared type, or `"auto"`, against the
  types a function supports, and `check_forced_type()` refuses a declaration
  the data cannot carry. A declared type the function supports
  takes precedence over detection. An unsupported type and a contradicted
  declaration are errors of class `causalgenerics_unsupported_exposure_type`
  and `causalgenerics_forced_exposure_type`, both also of class
  `causalgenerics_error`, and report the calling function's call.
  `observed_values()`, `has_two_levels()`, and `is_categorical()` expose the
  underlying rules. Detection announces the type it chose; pass
  `announce = FALSE` to silence one call, or set
  `options(causalgenerics.quiet = TRUE)` to silence every call.

## Minor improvements and bug fixes

* `new_ipw()` gains an `effects` argument naming the reading a result presents
  (`"marginal"`, the default, or `"conditional"`) and a `readings` argument
  naming the readings it supports (both, by default). The reading presented
  must be one of the readings supported.

* The `estimates` frame of an `ipw` result may carry a `group` column naming
  the subgroup each row was estimated in, as a `"var = value"` string such as
  `"sex = 0"`. Row labels, `print()`, the accessors, `as.data.frame()`, and
  `pool_ipw()` all key rows by it.

* An `ipw()` method can attach the covariance of the effects it reports to its
  `estimates` frame as the `ipw_vcov` attribute, a square matrix with the
  effect labels as dimnames. `as.data.frame()` carries it on the returned
  table, except when `exponentiate = TRUE`.

* `as.data.frame()` on `ipw` results, and on the new `ipw_pooled` results,
  takes a `call` argument, so a `tidy()` method that delegates to it reports
  errors against the call the user wrote.

* Results built with causalgenerics 0.1.0 still work. They are read as
  presenting the marginal reading and as supporting both.

* The documentation of `new_causal_wts()` and `causal_wts_ptype2()` now says
  what a concrete weight class relies on: it may build its vectors with
  `vctrs::new_vctr()` directly, it must store its estimand in the `estimand`
  attribute to inherit the `estimand()` and `estimand<-()` methods, and calling
  `causal_wts_ptype2()` is optional. The behavior of `causal_wts`, its methods,
  and `ess()` is unchanged.

* causalgenerics now imports cli and rlang.

# causalgenerics 0.1.0

* Initial CRAN submission.
