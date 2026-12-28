#' Augmented inverse probability weighted estimation
#'
#' @description
#' `aipw()` is the generic for bring-your-own-model augmented inverse
#' probability weighted (doubly robust) estimation of causal effects. A method
#' takes a weighting object, such as a fitted propensity score model, and an
#' outcome model fitted *without* weights. It returns augmented estimates of the
#' causal effects, with standard errors that account for both models having been
#' estimated.
#'
#' @details
#' For each exposure level, the augmented estimator adds a weighted mean of the
#' outcome model's residuals to the mean of the model's predictions under that
#' level. The weights come from the propensity score or weighting object. For an
#' estimand whose target population does not depend on the weighting model, such
#' as the average treatment effect, the estimator is doubly robust: it is
#' consistent when either model is correctly specified. Each method documents
#' what holds for the other estimands it supports. [ipw()] takes an outcome
#' model fitted with the weights. `aipw()` takes one fitted without them and
#' applies the weights to its residuals instead, so the two generics take
#' different outcome models.
#'
#' This package defines the generic and the shared result class its methods
#' return. The methods themselves live in other packages, such as `propensity`
#' for propensity score models and `balancing` for balancing weight fits. Like
#' [ipw()], `aipw()` dispatches on the weighting object, `wt_mod`, so a package
#' that implements both generics registers their methods for the same weighting
#' class. Each method documents the outcome model classes, estimands, and
#' further arguments it accepts.
#'
#' A method builds its return value with [new_aipw()], which gives it the
#' fields of an [ipw()] result and every method registered against that class.
#'
#' @param wt_mod The weighting object the augmentation weights are built from,
#'   for example a fitted propensity score model. `aipw()` dispatches on this
#'   argument.
#' @param outcome_mod An outcome model fitted without weights.
#' @param ... Arguments passed to methods.
#'
#' @return An object of class `c("aipw", "ipw")`, holding the augmented effect
#'   estimates and their standard errors alongside the models they came from.
#'   See [new_aipw()] for the result's components and supported methods.
#'
#' @seealso [new_aipw()], the constructor every method returns through, [ipw()]
#'   for the weighted-regression estimator, and the `propensity` and
#'   `balancing` packages for methods.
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
#' # difference. For each observation and exposure level, the pseudo-outcome is
#' # the outcome model's prediction plus its inverse probability weighted
#' # residual. The estimate is the mean of the differences between the two
#' # pseudo-outcomes, exposed minus unexposed. The standard error here is a
#' # plug-in one, computed from the spread of those differences; a real method
#' # uses a variance estimator that also accounts for both models having been
#' # estimated.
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
#' # The outcome model is fitted without weights and adjusts for `x` separately
#' # in each exposure group, as is generally recommended for augmented
#' # estimation.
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
#' An augmented result has the same fields, in the same order, as an [ipw()]
#' result, so code reading either one by name or by position reads both. The
#' `aipw` subclass identifies the augmented estimator. It defines its own
#' `print()` method and inherits every other method from `ipw`, since those read
#' only the fields the two share.
#'
#' The first line of the `print()` summary names the augmented estimator, and
#' the heading `Outcome Model (unweighted):` distinguishes the outcome model
#' from the weighted one an [ipw()] result reports. An `aipw()` method therefore
#' refuses an outcome model fitted with weights rather than passing it to
#' `new_aipw()`: the heading would describe it wrongly, and `weights()` would
#' report weights the estimator never used. The weighting object is reported
#' under the same `Weight Estimator:` heading as in an `ipw` result, since the
#' augmentation weights are built from it. As in an `ipw` summary, the marginal
#' or conditional table follows the two model calls.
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
#' * The marginal reading reports the stored augmented effect estimates. The
#'   conditional reading reports the coefficients of the unweighted outcome
#'   model, with the corrected covariance a method attaches with
#'   [new_ipw_model()]. As for an `ipw` result, that covariance is the outcome
#'   model's block of the covariance of the joint estimation of both models.
#'   Because the outcome model is fitted without weights, its coefficients do
#'   not depend on the weighting model, and neither does that block.
#' * `nobs()` counts the observations the outcome model was fitted on, and
#'   `df.residual()` reads the fitted variance object, as for any result.
#' * `weights()` returns `NULL`, because the outcome model was fitted without
#'   weights. The weights the residuals are averaged with are built from
#'   `wt_mod` inside the `aipw()` method and are not the outcome model's.
#' * `model.frame()` returns all the columns of the outcome model's frame, since
#'   there is no `(weights)` column to drop. As for an `ipw` result, the
#'   returned frame has no `terms` attribute.
#' * `pool_ipw()` pools a set of `aipw()` results by Rubin's rules exactly as it
#'   pools a set of `ipw()` results. The pooled result has class
#'   `c("aipw_pooled", "ipw_pooled")` and prints under the augmented estimator's
#'   name. A set mixing `aipw()` and `ipw()` results is refused with an error of
#'   class `causalgenerics_pool_mismatch_estimator`, and of the general class
#'   `causalgenerics_pool_mismatch`.
#'
#' @inheritParams new_ipw
#' @param estimates A data frame of augmented effect estimates, in the shape
#'   documented for the `estimates` component of [new_ipw()]. Both constructors
#'   make the same checks, and anything else is refused with an error of class
#'   `causalgenerics_invalid_argument_estimates`, and of the general class
#'   `causalgenerics_invalid_argument`.
#' @param wt_mod The weighting object: the fitted propensity score or weighting
#'   model the augmentation weights were built from.
#' @param outcome_mod An outcome model fitted without weights. An `aipw()`
#'   method refuses a weighted outcome model rather than passing it to
#'   `new_aipw()`.
#' @param effects The presentation mode the result reports its effects in,
#'   either `"marginal"`, the default, or `"conditional"`.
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
