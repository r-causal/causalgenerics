#' Causal weight accessors
#'
#' @description
#' Generics for inspecting and setting the metadata carried by causal weight
#' vectors.
#'
#' * `is_causal_wt()` tests whether an object is a causal weight vector.
#' * `estimand()` returns the causal estimand the weights target, such as
#'   `"ate"` or `"att"`.
#' * `estimand<-()` sets the causal estimand.
#'
#' @details
#' This package defines the generics and the abstract weight class they are
#' written against. It supplies a method for each generic on `causal_wts`, so a
#' concrete class built with [new_causal_wts()] inherits all three. The concrete
#' weight classes themselves are defined in packages such as `propensity`. This
#' package also provides `estimand()` methods for the [`ipw`][new_ipw()] and
#' [`ipw_pooled`][pool_ipw()] results, and deliberately no `estimand<-()`
#' method for either, since relabeling an estimate is not recomputing it.
#' `is_causal_wt()` returns `FALSE` by default, for any object that is not a
#' recognized causal weight vector; `estimand()` and `estimand<-()` have no
#' meaningful default and signal an error when no method is registered for the
#' object.
#'
#' @param x An object to inspect or modify. These generics dispatch on this
#'   argument.
#' @param value The causal estimand to assign.
#' @param ... Arguments passed to methods.
#'
#' @return
#' `is_causal_wt()` returns a single logical value. `estimand()` returns the
#' estimand, typically a character string, or `NULL` when none is recorded.
#' `estimand<-()` returns `x` with the estimand updated.
#'
#' @seealso [new_causal_wts()] for the class these generics have methods for,
#'   and the `propensity` package for concrete weight classes. [ipw()] estimates
#'   an effect from a set of weights, and `estimand()` on the result it returns
#'   gives the estimand those weights targeted, so the same accessor works on
#'   the weights and on the estimate made from them.
#'
#' @examples
#' wts <- new_causal_wts(
#'   c(1.2, 0.8, 1.5),
#'   subclass = "cg_toy_wts",
#'   estimand = "ate"
#' )
#'
#' is_causal_wt(wts)
#' estimand(wts)
#'
#' # The estimand is metadata on the vector, so it can be replaced in place.
#' # This corrects the label and does not recalculate the weights.
#' estimand(wts) <- "att"
#' estimand(wts)
#'
#' # `is_causal_wt()` returns `FALSE` for an object that is not a causal weight
#' # vector, rather than an error.
#' is_causal_wt(1:3)
#'
#' # `estimand()` has no meaningful default, so it errors instead.
#' try(estimand(1:3))
#'
#' @name causal-weights
NULL

#' @rdname causal-weights
#' @export
is_causal_wt <- function(x, ...) {
  UseMethod("is_causal_wt")
}

#' @export
is_causal_wt.default <- function(x, ...) {
  FALSE
}

#' @rdname causal-weights
#' @export
estimand <- function(x, ...) {
  UseMethod("estimand")
}

#' @export
estimand.default <- function(x, ...) {
  stop_no_method("estimand", x)
}

#' @rdname causal-weights
#' @export
`estimand<-` <- function(x, ..., value) {
  UseMethod("estimand<-")
}

#' @export
`estimand<-.default` <- function(x, ..., value) {
  stop_no_method("estimand<-", x)
}
