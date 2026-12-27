#' Augmented inverse probability weighted estimation
#'
#' @description
#' `aipw()` is the generic for bring-your-own-model augmented inverse
#' probability weighted (doubly robust) estimation of causal effects. A method
#' takes a fitted propensity score or weighting object together with a fitted
#' *unweighted* outcome model and returns augmented estimates of the causal
#' effects, with standard errors that account for both models having been
#' estimated.
#'
#' @details
#' The augmented estimator adds to the outcome model's predictions under each
#' exposure level a weighted mean of that model's residuals, with the weights
#' built from the propensity score or weighting object. The estimate is
#' consistent when either of the two models is correctly specified, which is the
#' sense in which it is doubly robust. Where [ipw()] fits the outcome model with
#' the weights, `aipw()` takes it fitted without them and applies the weights to
#' its residuals instead, so the two generics take different outcome models and
#' a method for one is not written for the other's.
#'
#' This package defines the generic and the shared result class its methods
#' return. The methods themselves live in the packages that own the relevant
#' model classes, such as `propensity` for propensity score models and,
#' potentially, `balancing` for balancing weight fits. Dispatch is on `wt_mod`,
#' the weighting object, as it is for [ipw()], so a package that supplies a
#' method for one generic writes the method for the other against the same
#' class. Each method documents the outcome model classes, estimands, and
#' further arguments it accepts.
#'
#' A method builds its return value with [new_aipw()], which gives it the
#' fields of an [ipw()] result and every method registered against that class.
#'
#' @param wt_mod The weighting object the augmentation weights are built from,
#'   for example a fitted propensity score model. `aipw()` dispatches on this
#'   argument.
#' @param outcome_mod A fitted outcome model, fitted without weights.
#' @param ... Arguments passed to methods.
#'
#' @return An object of class `c("aipw", "ipw")`, holding the augmented effect
#'   estimates and their standard errors alongside the models they came from.
#'   See [new_aipw()] for the components and the methods the result answers to.
#'
#' @seealso [new_aipw()], the constructor every method returns through, [ipw()]
#'   for the weighted-regression estimator, and the `propensity` package for
#'   methods.
#'
#' @export
#'
#' @examples
#' # The confounded toy data set of `?ipw`: the confounder `x` raises both the
#' # chance of exposure `z` and the risk of outcome `y`. Within either level of
#' # `x` the risk difference is 0.25.
#' dat <- data.frame(
#'   x = rep(c(0, 1), each = 10),
#'   z = c(0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0),
#'   y = c(1, 1, 0, 0, 0, 0, 0, 0, 1, 0, 1, 1, 1, 1, 1, 1, 0, 0, 1, 0)
#' )
#'
#' # A weighting object of a toy class holding the fitted propensity scores,
#' # standing in for the fitted models that the methods in other packages
#' # dispatch on.
#' wt_mod <- structure(
#'   list(ps = fitted(glm(z ~ x, family = binomial(), data = dat))),
#'   class = "cg_toy_ps"
#' )
#'
#' # A method for that class, computing the augmented estimate of the risk
#' # difference. Each observation's pseudo-outcome under an exposure level is
#' # the outcome model's prediction plus its inverse probability weighted
#' # residual, and the estimate is the mean difference of the two. The standard
#' # error is the plug-in one, from the spread of those differences; a real
#' # method uses a variance estimator that also accounts for both models having
#' # been estimated.
#' aipw.cg_toy_ps <- function(wt_mod, outcome_mod, ...) {
#'   mf <- model.frame(outcome_mod)
#'   ps <- wt_mod$ps
#'   treated <- mf
#'   treated$z <- 1
#'   untreated <- mf
#'   untreated$z <- 0
#'   m1 <- predict(outcome_mod, newdata = treated)
#'   m0 <- predict(outcome_mod, newdata = untreated)
#'
#'   y1 <- m1 + mf$z * (mf$y - m1) / ps
#'   y0 <- m0 + (1 - mf$z) * (mf$y - m0) / (1 - ps)
#'   estimate <- mean(y1 - y0)
#'   std_err <- sd(y1 - y0) / sqrt(nrow(mf))
#'   z <- estimate / std_err
#'   half_width <- qnorm(0.975) * std_err
#'
#'   new_aipw(
#'     estimand = "ate",
#'     wt_mod = wt_mod,
#'     outcome_mod = outcome_mod,
#'     estimates = data.frame(
#'       effect = "rd",
#'       estimate = estimate,
#'       std.err = std_err,
#'       z = z,
#'       ci.lower = estimate - half_width,
#'       ci.upper = estimate + half_width,
#'       conf.level = 0.95,
#'       p.value = 2 * pnorm(-abs(z))
#'     ),
#'     se_method = "plug-in",
#'     fit = NULL
#'   )
#' }
#'
#' # The outcome model is fitted without weights. It adjusts for `x`, separately
#' # in each exposure group, as augmented estimators ordinarily recommend.
#' outcome_mod <- lm(y ~ z * x, data = dat)
#'
#' # Dispatch on the weighting object finds the method, and the augmented
#' # estimate recovers the 0.25 risk difference.
#' aipw(wt_mod, outcome_mod)
aipw <- function(wt_mod, outcome_mod, ...) {
  UseMethod("aipw")
}

#' Construct an augmented inverse probability weighted result
#'
#' @description
#' `new_aipw()` is the low-level constructor for the object that every [aipw()]
#' method returns. It is intended for package developers writing an `aipw()`
#' method, not for end users. It takes the eight fields [new_ipw()] takes, makes
#' the same checks, and returns a result of class `c("aipw", "ipw")`.
#'
#' @details
#' An augmented result reports through the same fields as an [ipw()] result, in
#' the same order, so that code reading either one by name or by position reads
#' both. The `aipw` class in front of `ipw` is what tells the two estimators
#' apart, and the only methods registered against it are `print()` methods:
#' everything else is the `ipw` method, which reads fields the two share.
#'
#' `print()` names the augmented estimator in its first line and heads the
#' outcome model's call `Outcome Model (unweighted):`, since the outcome model of
#' an augmented estimator is fitted without weights and a reader comparing the
#' summary with one from [ipw()] needs to see that. A method therefore refuses
#' an outcome model fitted with weights rather than passing it here: the printed
#' heading would describe it wrongly, and `weights()` would report weights the
#' estimator never used. The weighting object is reported under the same
#' `Weight Estimator:` heading as in an `ipw` result, since the augmentation
#' weights are built from it, and below the two calls the same marginal or
#' conditional table is written.
#'
#' # Inherited methods
#'
#' [`coef()`][ipw-accessors], [`vcov()`][ipw-accessors],
#' [`confint()`][ipw-accessors], `as.data.frame()`, [as_marginal()],
#' [as_conditional()], [`estimand()`][ipw-accessors], [`nobs()`][ipw-accessors],
#' [`df.residual()`][ipw-accessors], [`weights()`][ipw-accessors],
#' [`model.frame()`][ipw-accessors], and [pool_ipw()] are the methods for `ipw`,
#' and each answers an augmented result as follows.
#'
#' * The marginal reading reports the augmented effect estimates the method
#'   stored, and the conditional reading reports the coefficients of the
#'   unweighted outcome model with the corrected covariance a method attaches
#'   with [new_ipw_model()]. That covariance is the outcome block of the joint
#'   estimation of both models, as it is for an `ipw` result.
#' * `nobs()` counts the observations the outcome model was fitted on, and
#'   `df.residual()` reads the fitted variance object, as for any result.
#' * `weights()` reports the weights the outcome model was fitted with, which for
#'   an augmented estimator is `NULL`. The weights the residuals are averaged
#'   with are built from `wt_mod` inside the method and are not the outcome
#'   model's.
#' * `model.frame()` returns the columns of the outcome model's frame, all of
#'   them, since there is no `(weights)` column to drop. As for an `ipw`
#'   result, the frame comes back without its `terms` attribute.
#' * `pool_ipw()` pools a set of augmented results by Rubin's rules exactly as it
#'   pools plain ones and returns an `ipw_pooled` result with `aipw_pooled` in
#'   front of that class, which prints under the augmented estimator's name. A
#'   set mixing augmented and plain results is refused with an error of class
#'   `causalgenerics_pool_mismatch_estimator`, and of the general class
#'   `causalgenerics_pool_mismatch`.
#'
#' @inheritParams new_ipw
#' @param estimates A data frame of effect estimates, in the shape the
#'   `estimates` component of [new_ipw()] describes, holding the augmented
#'   estimates. It is checked as [new_ipw()] checks it, and anything else is
#'   refused with an error of class `causalgenerics_invalid_argument_estimates`,
#'   and of the general class `causalgenerics_invalid_argument`.
#' @param wt_mod The weighting object: the fitted propensity score or weighting
#'   model the augmentation weights were built from.
#' @param outcome_mod The fitted outcome model, fitted without weights. A method
#'   refuses a weighted one rather than passing it here.
#' @param effects The presentation mode the result reports its effects in,
#'   either `"marginal"` or `"conditional"`; a method that names no mode reports
#'   marginal effects.
#' @param x An `aipw` object.
#' @param ... Further arguments, which `print()` ignores.
#'
#' @return `new_aipw()` returns an S3 object of class `c("aipw", "ipw")`: a list
#'   of the eight components [new_ipw()] documents, in the same order, with
#'   `outcome_mod` holding the unweighted outcome model. `print()` returns its
#'   input invisibly.
#'
#' @seealso [aipw()], the generic these results come from, and [new_ipw()] for
#'   the fields and the checks the two constructors share.
#'
#' @export
#'
#' @examples
#' dat <- data.frame(
#'   x = rep(c(-1.5, -0.5, 0.5, 1.5), each = 5),
#'   z = rep(c(0, 1), 10),
#'   y = c(rep(c(0, 1), 7), rep(c(1, 0), 3))
#' )
#'
#' wt_mod <- glm(z ~ x, family = binomial(), data = dat)
#'
#' # Fitted without weights, as an augmented estimator's outcome model is.
#' outcome_mod <- glm(y ~ z + x, family = binomial(), data = dat)
#'
#' # Written out literally, in the shape the return contract documents. These
#' # stand in for what an `aipw()` method would compute from the models above.
#' estimates <- data.frame(
#'   effect = c("rd", "log(rr)", "log(or)"),
#'   estimate = c(0.392, 0.865, 1.648),
#'   std.err = c(0.198, 0.468, 0.889),
#'   z = c(1.980, 1.848, 1.854),
#'   ci.lower = c(0.004, -0.052, -0.094),
#'   ci.upper = c(0.780, 1.782, 3.390),
#'   conf.level = 0.95,
#'   p.value = c(0.048, 0.065, 0.064)
#' )
#'
#' res <- new_aipw(
#'   estimand = "ate",
#'   wt_mod = wt_mod,
#'   outcome_mod = outcome_mod,
#'   estimates = estimates,
#'   se_method = "mestimation",
#'   fit = NULL
#' )
#'
#' res
#'
#' # Every accessor is the one an `ipw` result answers to.
#' class(res)
#' coef(res)
#' confint(res)
#' as.data.frame(res)
#'
#' # The outcome model was fitted without weights, so it reports none.
#' weights(res)
new_aipw <- function(
  estimand,
  wt_mod,
  outcome_mod,
  estimates,
  se_method,
  fit,
  effects = "marginal",
  readings = c("marginal", "conditional")
) {
  build_ipw_result(
    estimand = estimand,
    wt_mod = wt_mod,
    outcome_mod = outcome_mod,
    estimates = estimates,
    se_method = se_method,
    fit = fit,
    effects = effects,
    readings = readings,
    class = c("aipw", "ipw"),
    call = sys.call()
  )
}

#' @rdname new_aipw
#' @export
print.aipw <- function(x, ...) {
  print_ipw_result(
    x,
    title = "Augmented Inverse Probability Weight Estimator",
    outcome_heading = "Outcome Model (unweighted):",
    call = sys.call()
  )
}
