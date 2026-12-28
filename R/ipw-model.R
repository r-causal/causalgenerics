#' Attach a corrected covariance to a component model of an IPW fit
#'
#' @description
#' `new_ipw_model()` wraps one of the models an [ipw()] method was given so that
#' the model reports the covariance the two-step estimation implies rather than
#' the one it computed for itself. It is intended for package developers writing
#' an `ipw()` method, not for end users, and beyond the shape of `vcov` it
#' assumes its arguments are already validated.
#'
#' @details
#' The covariance a weighted outcome model reports for itself treats its weights
#' as fixed constants, although they were estimated from the same data. For an
#' `lm()` or `glm()` fit the model's own covariance is ordinarily model-based
#' rather than robust, and it is not the covariance of the two-step estimator:
#' it can be too small or too large, with no guaranteed direction. A robust
#' sandwich variance that treats the weights as fixed is not the covariance of
#' the two-step estimator either. In large samples the robust variance is
#' conservative for the ATE when the weighting model is correctly specified and
#' fitted by maximum likelihood, and for the ATT it can be too small or too
#' large (Reifeis and Hudgens, 2022). A method that solves the estimating
#' equations of both steps as one stacked system already has the covariance that
#' accounts for both, and wrapping the model makes that covariance available to
#' a caller who writes `vcov(result$outcome_mod)`.
#'
#' The wrapper is two changes and no more: `"ipw_model"` is prepended to the
#' model's class vector, and the matrix is attached as the `ipw_vcov` attribute.
#' Nothing is registered for the class beyond `vcov()`, so `predict()`, `coef()`,
#' `model.frame()`, and every other generic use the model's own methods. That is
#' what lets the corrected covariance travel with the model rather than beside
#' it.
#'
#' The constructor requires dimnames on both margins of `vcov` and checks that
#' they are present rather than what they say, since only the fitting package
#' knows which block of its stacked covariance belongs to which model. The
#' conditional reading of an [ipw()] result is stricter: the matrix is matched
#' to the outcome model's coefficients by name, so both margins must carry
#' exactly `names(coef(model))`. The names can be in any order unless a
#' coefficient name is repeated, in which case they must be in coefficient
#' order, since a repeated name does not say which coefficient a row belongs to.
#' A matrix labeled otherwise is refused, with an error of class
#' `causalgenerics_conditional_vcov_mismatch`, when [`vcov()`][ipw-accessors],
#' [`confint()`][ipw-accessors], `as.data.frame()`, or `print()` is asked for
#' that reading, and by [pool_ipw()] when it pools that reading; when the call
#' names the other reading, [pool_ipw()] records the error's message under
#' `alternate` instead. A method
#' whose estimating equations name the outcome parameters differently should
#' rename the matrix to the coefficient names before wrapping the outcome model.
#'
#' @param model The fitted component model to wrap, such as the outcome model or
#'   the weighting model of an [ipw()] result.
#' @param vcov The corrected covariance of that model's parameters: a square
#'   numeric matrix with dimnames on both margins.
#' @param object An `ipw_model` object.
#' @param ... Further arguments. `vcov()` ignores them.
#'
#' @return `new_ipw_model()` returns `model` with `"ipw_model"` prepended to its
#'   class vector and `vcov` attached as the `ipw_vcov` attribute. Everything
#'   else about the model is untouched. `vcov()` returns that matrix, and raises
#'   an error of class `causalgenerics_no_vcov_ipw_model`, and of the general
#'   class `causalgenerics_no_vcov`, when the attribute is absent. The
#'   constructor adds the class and the attribute together, so a model that has
#'   the class but not the attribute has passed through code that dropped its
#'   attributes and kept its class. The model's own covariance is not a
#'   substitute for the one it lost, so `vcov()` signals an error rather than
#'   falling back to it.
#'
#' @references
#' Reifeis, S. A. and Hudgens, M. G. (2022). On variance of the treatment effect
#' in the treated when estimated by inverse probability weighting. *American
#' Journal of Epidemiology*, 191(6), 1092-1097. \doi{10.1093/aje/kwac014}
#'
#' @seealso [new_ipw()] for the result these models are components of, and
#'   [ipw-accessors] for the accessors on the result itself.
#'
#' @export
#'
#' @examples
#' dat <- data.frame(
#'   x = rep(c(-1.5, -0.5, 0.5, 1.5), each = 5),
#'   z = rep(c(0, 1), 10),
#'   y = rep(c(0, 1, 1, 0, 1), 4)
#' )
#'
#' ps <- fitted(glm(z ~ x, family = binomial(), data = dat))
#' wts <- ifelse(dat$z == 1, 1 / ps, 1 / (1 - ps))
#' outcome_mod <- glm(y ~ z, family = quasibinomial(), data = dat, weights = wts)
#'
#' # Written out literally, to show the wrapper rather than how the matrix is
#' # computed. A real method takes this matrix from the estimating equations of
#' # both steps, labeled with the outcome model's coefficient names.
#' terms <- names(coef(outcome_mod))
#' corrected <- matrix(
#'   c(0.10, -0.03, -0.03, 0.15),
#'   nrow = 2,
#'   dimnames = list(terms, terms)
#' )
#'
#' wrapped <- new_ipw_model(outcome_mod, corrected)
#'
#' class(wrapped)
#'
#' # The attached covariance rather than the model's own.
#' identical(vcov(wrapped), corrected)
#'
#' # Every other generic uses the model's own method.
#' coef(wrapped)
new_ipw_model <- function(model, vcov) {
  if (!is.matrix(vcov) || !is.numeric(vcov)) {
    stop_invalid_argument("vcov", "be a square numeric matrix")
  }
  if (nrow(vcov) != ncol(vcov)) {
    stop_invalid_argument(
      "vcov",
      paste0("be square, but it is ", nrow(vcov), " by ", ncol(vcov))
    )
  }
  if (is.null(rownames(vcov)) || is.null(colnames(vcov))) {
    stop_invalid_argument("vcov", "have dimnames on both margins")
  }

  attr(model, "ipw_vcov") <- vcov
  class(model) <- c("ipw_model", class(model))
  model
}

#' @rdname new_ipw_model
#' @export
#' @importFrom stats vcov
vcov.ipw_model <- function(object, ...) {
  # The class and the attribute go on together, so an object carrying one
  # without the other was assembled somewhere other than the constructor. Handing
  # the attribute back as it was found would answer `NULL`, and `NULL` travels:
  # the standard errors taken from it are an empty vector and the limits built
  # from those come back as `NA` with nothing said about why.
  covariance <- attr(object, "ipw_vcov", exact = TRUE)
  if (is.null(covariance)) {
    stop_no_vcov("ipw_model")
  }
  covariance
}
