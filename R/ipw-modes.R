#' Marginal and conditional readings of an inverse probability weighted result
#'
#' @description
#' The two readings of a result, defined for the class [new_ipw()] constructs
#' and for the pooled results [pool_ipw()] returns. A reading is the set of
#' estimates a result presents.
#'
#' * `as_marginal()` selects the estimated causal contrasts.
#' * `as_conditional()` selects the outcome model's coefficients.
#'
#' Both return a modified copy of the result without refitting either model.
#'
#' @details
#' On an `ipw` result these generics set the `effects` field
#' described in [new_ipw()], after checking the `readings` field beside it, and
#' compute nothing.
#' They are the supported way to change the reading of a result: a caller writes
#' `as_conditional(res)` rather than assigning to the field, and a reading the
#' result does not support is refused rather than recorded.
#'
#' Selecting a reading is not the same as having the inference it needs. The
#' marginal estimates carry their standard errors in the `estimates` frame. The
#' conditional coefficients' standard errors, confidence intervals, and
#' data-frame summary come from the corrected covariance a fitting package
#' attaches with [new_ipw_model()]. On a result that supports the conditional
#' reading and whose outcome model was not wrapped, the coefficients can still
#' be selected and printed: [`vcov()`][ipw-accessors],
#' [`confint()`][ipw-accessors], and `as.data.frame()` raise an error of class
#' `causalgenerics_no_conditional_vcov`, and `print()` shows the coefficients
#' with a note in place of standard errors. An outcome model that carries the
#' wrapper class with no covariance behind it, or a covariance that cannot be
#' matched to its coefficients, is refused by `print()` as well, as [new_ipw()]
#' describes.
#'
#' A result supports both readings unless the package that built it said
#' otherwise. On such a result neither method errors, selecting a reading twice
#' gives what selecting it once gave, and a result taken to the other reading
#' and back is the result that went in. A result built with causalgenerics
#' 0.1.0 comes back with one field added, as described below.
#'
#' A result that supports one reading is refused the other rather than moved to
#' it. The `readings` field says which ones a result can present, and a fitting
#' package records one of them when the other has no meaning for the analysis it
#' ran. Asking for a reading outside that set raises an error of class
#' `causalgenerics_unsupported_reading_marginal` or
#' `causalgenerics_unsupported_reading_conditional`, and of the general class
#' `causalgenerics_unsupported_reading`, which carries the reading asked for
#' under `effects` and the set the result records under `readings`. Asking such
#' a result for the reading it does support returns it unchanged, as it would
#' for a result that supports both.
#'
#' A result built with causalgenerics 0.1.0 has six fields rather than eight. It
#' is treated as presenting the marginal reading, which is what every method
#' produced then, and as supporting both readings. Either generic adds an
#' `effects` field to it, so `as_marginal()`, or a trip to the conditional
#' reading and back, returns its six fields unchanged plus an `effects` field
#' that records the marginal reading.
#'
#' The generics live here for the reason `print()` does. Two packages each
#' registering `as_conditional.ipw()` would collide in the shared S3 method
#' table, and a caller writing against a result would then get the method of
#' whichever package's namespace was loaded last rather than the method
#' documented here.
#' There is no marginal or conditional reading of an object that is not an IPW
#' result, so the default method signals an error rather than inventing one.
#'
#' # The readings a pooled result carries
#'
#' [pool_ipw()] pools both readings of one set of results whenever it can
#' compute both, and stores the complete pooled reading that the call did not
#' name under the `alternate` component. The methods on `ipw_pooled` therefore
#' swap which reading the result presents rather than setting a field: the
#' pooled estimates, the pooling diagnostics, and the recorded reading move
#' together, and
#' the components that describe the pooled analyses rather than a reading of
#' them stay where they are.
#'
#' Where both readings were pooled, the properties above hold. Asking a pooled
#' result for the reading it already presents gives that result back, and a
#' result taken out to the other reading and back is the result that went in.
#' Unlike the methods on `ipw`, these can fail even when the pooled results
#' support both readings. A reading the pooling could not compute is recorded as
#' unavailable, and asking for it raises an error of class
#' `causalgenerics_pool_missing_surface_marginal` or
#' `causalgenerics_pool_missing_surface_conditional`, and of the general class
#' `causalgenerics_pool_missing_surface`. That condition carries the reading
#' under `effects` and, under `reason`, the message of the error that reading
#' raised when it was pooled. The caller would have seen the same message from
#' [pool_ipw()] had they asked for that reading there, and the message of the
#' new error repeats it after a sentence saying the reading is missing.
#'
#' Asking a pooled result with no `alternate` component, such as one assembled
#' without [pool_ipw()], for the other reading raises an error of the same two
#' classes with a `reason` of `NULL`, and the message says that pooling the
#' original results with [pool_ipw()] gives a result that carries both readings
#' if both can be pooled.
#'
#' @param x An `ipw` or `ipw_pooled` object. These generics dispatch on this
#'   argument.
#' @param ... Arguments passed to methods.
#'
#' @return `x` presenting the reading asked for. The methods on `ipw` change the
#'   `effects` field and nothing else, so every other field comes back as it
#'   went in, the covariance attached to `estimates` and the set of readings the
#'   result supports included. A result that does not support the reading asked
#'   for raises an error rather than returning one. The methods on
#'   `ipw_pooled` exchange `estimates`, `pooling`, and the recorded reading with
#'   the reading stored under `alternate`, so the reading that was presented is
#'   what the returned result stores there, and the components shared by both
#'   readings come back as they went in. A pooled result that does not carry the
#'   reading asked for raises an error rather than returning one.
#'
#' @seealso [new_ipw()] for the result class and the field these generics set,
#'   and [pool_ipw()] for the pooled result and the reading it stores beside the
#'   one it presents.
#'
#' @examples
#' dat <- data.frame(
#'   x = rep(c(-1.5, -0.5, 0.5, 1.5), each = 5),
#'   z = rep(c(0, 1), 10),
#'   y = rep(c(0, 1, 1, 0, 1), 4)
#' )
#'
#' wt_mod <- glm(z ~ x, family = binomial(), data = dat)
#' ps <- fitted(wt_mod)
#' wts <- ifelse(dat$z == 1, 1 / ps, 1 / (1 - ps))
#' outcome_mod <- glm(y ~ z, family = quasibinomial(), data = dat, weights =
#' wts)
#'
#' # Written out literally, in the shape `new_ipw()` documents.
#' estimates <- data.frame(
#'   effect = "rd",
#'   estimate = 0.199882,
#'   std.err = 0.092425,
#'   z = 2.1626,
#'   ci.lower = 0.018732,
#'   ci.upper = 0.381032,
#'   conf.level = 0.95,
#'   p.value = 0.030570
#' )
#'
#' res <- new_ipw(
#'   estimand = "ate",
#'   wt_mod = wt_mod,
#'   outcome_mod = outcome_mod,
#'   estimates = estimates,
#'   se_method = "linearization",
#'   fit = NULL
#' )
#'
#' # A result built without naming a reading presents the marginal one.
#' res$effects
#'
#' as_conditional(res)$effects
#'
#' # Asking for the reading a result already reports gives the result back, and
#' # the two readings round-trip.
#' identical(as_marginal(res), res)
#' identical(as_marginal(as_conditional(res)), res)
#'
#' # A result that supports one reading is refused the other rather than moved
#' # to it.
#' marginal_only <- new_ipw(
#'   estimand = "ate",
#'   wt_mod = wt_mod,
#'   outcome_mod = outcome_mod,
#'   estimates = estimates,
#'   se_method = "linearization",
#'   fit = NULL,
#'   readings = "marginal"
#' )
#'
#' try(as_conditional(marginal_only))
#'
#' # Neither reading exists for an object that is not an IPW result.
#' try(as_marginal(1:3))
#'
#' @name ipw-modes
NULL

#' @rdname ipw-modes
#' @export
as_marginal <- function(x, ...) {
  UseMethod("as_marginal")
}

#' @export
as_marginal.ipw <- function(x, ...) {
  # The set the result records is read before the field is written, so that a
  # result which cannot present this reading is refused rather than left
  # recording a mode it has no surface for.
  check_ipw_reading(x, "marginal")
  x$effects <- "marginal"
  x
}

#' @export
as_marginal.ipw_pooled <- function(x, ...) {
  flip_ipw_pooled(x, "marginal")
}

#' @export
as_marginal.default <- function(x, ...) {
  stop_no_method("as_marginal", x)
}

#' @rdname ipw-modes
#' @export
as_conditional <- function(x, ...) {
  UseMethod("as_conditional")
}

#' @export
as_conditional.ipw <- function(x, ...) {
  check_ipw_reading(x, "conditional")
  x$effects <- "conditional"
  x
}

#' @export
as_conditional.ipw_pooled <- function(x, ...) {
  flip_ipw_pooled(x, "conditional")
}

#' @export
as_conditional.default <- function(x, ...) {
  stop_no_method("as_conditional", x)
}

#' Move a pooled result between the two readings it carries
#'
#' [pool_ipw()] pools both readings of one set of results and stores the one the
#' call did not name under `alternate`, so a pooled result is moved between them
#' by swapping the three fields that differ rather than by setting one. The
#' shared fields are properties of the analyses rather than of a reading of
#' them, and they stay where they are.
#'
#' The swap is by assignment to fields the result already has, which is what
#' makes the round trip the object that went in: the field order is the
#' contract, and the reading that was active goes back under `alternate` in the
#' shape it was recorded in. Asking for the reading the result already presents
#' is answered with the result itself, so the generics are idempotent on a
#' pooled result and on one with no `alternate` component alike.
#'
#' Unlike the methods on `ipw`, these cannot be total. A reading that could not
#' be pooled is recorded as unavailable, and a result with no `alternate`
#' component has nothing recorded for the other reading; both are refused here
#' rather than answered with a surface the result does not hold. The recorded
#' reason is the message of the refusal the same request raised at pooling
#' time, so it is passed on as it stands.
#'
#' @param x An `ipw_pooled` object.
#' @param effects The reading to present.
#' @param call The call to report a missing reading against, which is the
#'   generic's or the accessor's rather than this helper's.
#'
#' @return `x` presenting the reading asked for.
#'
#' @noRd
flip_ipw_pooled <- function(x, effects, call = sys.call(-1)) {
  current <- ipw_effects(x, call = call)
  if (current == effects) {
    return(x)
  }

  alternate <- x$alternate
  if (is.null(alternate)) {
    stop_pool_missing_surface(effects, reason = NULL, call = call)
  }
  if (is.null(alternate$estimates)) {
    stop_pool_missing_surface(effects, alternate$reason, call = call)
  }

  # Read out before either side is written, since the two halves of a swap
  # cannot both be assigned first.
  stashed <- list(
    effects = current,
    estimates = x$estimates,
    pooling = x$pooling
  )

  x$effects <- alternate$effects
  x$estimates <- alternate$estimates
  x$pooling <- alternate$pooling
  x$alternate <- stashed
  x
}

#' The presentation mode a result records
#'
#' The mode is the `effects` field of the [new_ipw()] contract, read through one
#' helper so that a result which does not carry it is read the same way
#' everywhere. Two shapes do not carry it: a result stored before the field
#' existed has six fields, and a list built with `effects = NULL` has seven, one
#' of them empty. Neither records a mode, and marginal is the reading every
#' method produced when neither did, so both are read as marginal rather than
#' refused.
#'
#' A field holding anything else was assigned to directly, which is outside the
#' contract the constructor and the mode generics keep. It is refused here
#' rather than passed on, so that a caller reading the mode gets one of the two
#' readings or an error and never a third thing to branch on.
#'
#' The mode is checked against the readings the result records for the same
#' reason. The constructor refuses a set that leaves the mode out and the mode
#' generics refuse a reading outside the set, so a result whose two fields
#' disagree was assigned to directly as well, and the mode read off it names a
#' surface the result itself says it has no reading of. Reading it back would
#' report that surface, which is the state both of those refusals exist to keep
#' out, so it is refused here in the words and with the classes the mode
#' generics use.
#'
#' Neither field has to be there. A result recording no mode reads as marginal
#' and one recording no set reads as supporting both, and the check is made
#' between what the two are read as rather than between what they store: a
#' result that records the conditional reading alone and no mode reads as
#' presenting a reading it does not support, which is the disagreement, whether
#' or not the mode was written out.
#'
#' The position is passed on to the cross-check for the reason
#' `pool_surface()` passes one on. A caller reading the mode of one result has
#' no set to place it in, and the pooling reads the mode of each result of a set
#' in turn, so the refusal a set raises says which result of it was being read.
#'
#' @param object An `ipw` object.
#' @param position The result's position in the set being pooled, or `NULL`
#'   where a single result was asked directly and there is no set to place it
#'   in.
#' @param call The call to report an invalid stored mode against, which is the
#'   accessor's rather than this helper's.
#'
#' @return A single string, either `"marginal"` or `"conditional"`.
#'
#' @noRd
ipw_effects <- function(object, position = NULL, call = sys.call(-1)) {
  effects <- object$effects
  if (is.null(effects)) {
    effects <- "marginal"
  } else {
    check_ipw_effects(effects, call = call)
  }
  check_ipw_reading(object, effects, position = position, call = call)
  effects
}

#' The mode an accessor's `effects` argument asks a result for
#'
#' An accessor that takes an `effects` argument reports the mode the caller
#' names, and the mode the result records when the caller names none. `NULL` is
#' therefore how a caller declines to override, and any other value has to meet
#' the contract the constructor holds its own argument to.
#'
#' A named mode says which surface to report, so the stored field is not read at
#' all in that case. A result whose field was assigned to directly is therefore
#' still readable by naming a mode, and reading it without naming one is refused
#' where the field is read.
#'
#' A named mode is checked against the readings the result supports, and one
#' outside them is refused rather than reported from a surface the result has no
#' reading of. A mode read off the result is checked against them too, in
#' `ipw_effects()` where it is read rather than here, so that the two routes to
#' a mode answer the same way.
#'
#' That last part is about resolving the mode, which is all this helper does. It
#' holds for a caller that goes on to report the resolved mode directly, as the
#' accessors on `ipw` do. A pooled result is reported by moving it to the
#' reading asked for, and the move has to read the stored mode to know whether
#' that reading is the one the result already presents, so naming a mode there
#' does not keep the stored field from being read.
#'
#' @param object An `ipw` object.
#' @param effects The `effects` argument as the caller supplied it, or `NULL`.
#' @param call The call to report an invalid value against, which is the
#'   accessor's rather than this helper's.
#'
#' @return A single string, either `"marginal"` or `"conditional"`.
#'
#' @noRd
resolve_ipw_effects <- function(object, effects, call = sys.call(-1)) {
  if (is.null(effects)) {
    return(ipw_effects(object, call = call))
  }
  check_ipw_effects(effects, call = call)
  check_ipw_reading(object, effects, call = call)
  effects
}

#' The readings a result supports
#'
#' The set is the `readings` field of the [new_ipw()] contract, read through one
#' helper so that a result which does not carry it is read the same way
#' everywhere. Three shapes do not carry it: a result stored before either field
#' existed has six fields, one stored between them has seven, and a list built
#' with `readings = NULL` has eight, one of them empty. None of them records a
#' set, and both readings were assumed to exist on every result when none of
#' them recorded otherwise, so all three are read as supporting both rather than
#' refused.
#'
#' A field holding anything else was assigned to directly, which is outside the
#' contract the constructor keeps, and it is refused here rather than passed on.
#' The mode the field has to include is not checked here, since the field being
#' read says nothing about which reading the result presents. A stored mode the
#' set leaves out is refused in `ipw_effects()`, where the mode is read.
#'
#' @param object An `ipw` object.
#' @param call The call to report an invalid stored set against, which is the
#'   accessor's rather than this helper's.
#'
#' @return A character vector of one or both of `"marginal"` and
#'   `"conditional"`.
#'
#' @noRd
ipw_readings <- function(object, call = sys.call(-1)) {
  readings <- object$readings
  if (is.null(readings)) {
    return(c("marginal", "conditional"))
  }
  check_ipw_readings(readings, call = call)
  readings
}

#' Refuse a reading the result does not support
#'
#' Several surfaces ask the same question of a result: the mode generics, which
#' would otherwise record a reading the result cannot present; the accessors,
#' `as.data.frame()`, and the pooling, which would otherwise report one; and
#' `ipw_effects()`, whose answer would otherwise be a mode the result records no
#' reading of. The question is asked here once so that all of them refuse in the
#' same words and with the same classes.
#'
#' @param object An `ipw` object.
#' @param effects The reading that was asked for.
#' @param position The result's position in the set being pooled, or `NULL`
#'   where a single result was asked directly and there is no set to place it
#'   in.
#' @param call The call to report the refusal against, which is the generic's or
#'   the method's rather than this helper's.
#'
#' @return `effects`, invisibly, when the result supports it.
#'
#' @noRd
check_ipw_reading <- function(
  object,
  effects,
  position = NULL,
  call = sys.call(-1)
) {
  readings <- ipw_readings(object, call = call)
  if (!effects %in% readings) {
    stop_unsupported_reading(
      effects,
      readings,
      position = position,
      call = call
    )
  }

  invisible(effects)
}

#' Refuse an `effects` value that is not a mode
#'
#' The field has two readings and no third, and it holds the string itself, so
#' anything that is not one of the two exactly is refused. `NULL` is refused
#' along with the rest: it is not a single string, and a result that stored it
#' would record no mode at all. The callers that do treat `NULL` as an answer,
#' such as `resolve_ipw_effects()`, deal with it before they get here.
#'
#' @param effects The `effects` argument as the caller supplied it.
#' @param call The call to report the error against, which is the constructor's
#'   or the accessor's rather than this helper's.
#'
#' @return `effects`, invisibly, when it is a mode.
#'
#' @noRd
check_ipw_effects <- function(effects, call = sys.call(-1)) {
  # `%in%` rather than `==` so that a missing string is refused along with the
  # rest rather than making the test itself missing.
  is_mode <- is.character(effects) &&
    length(effects) == 1L &&
    effects %in% c("marginal", "conditional")

  if (!is_mode) {
    stop_invalid_argument(
      "effects",
      'be a single string, either "marginal" or "conditional"',
      call = call
    )
  }

  invisible(effects)
}

#' Refuse a set of readings that is not one
#'
#' There are two readings and no third, so a set is one or both of them. The
#' empty set is refused along with the rest, since a result supporting no
#' reading reports nothing at all, and so is `NULL`: that is how a result stored
#' before the field existed records no set, and it is read as both wherever it
#' is read, so naming it here would ask the constructor to write that shape
#' deliberately. A reading named twice says nothing a set naming it once does
#' not, and it would leave the field with more entries than there are readings.
#'
#' The set is checked against the mode as well when there is a mode to check it
#' against. A result cannot record a reading it does not support: the mode says
#' which surface the result presents, and a result presenting one it has no
#' reading of is a state every method downstream would have to have an answer
#' for. `effects` is `NULL` where a stored set is read back rather than
#' supplied, which is the one case with no mode in hand to compare it to.
#'
#' @param readings The `readings` argument as the caller supplied it, or the
#'   field as a result stores it.
#' @param effects The mode the result records, or `NULL` when there is none to
#'   check the set against.
#' @param call The call to report the error against, which is the constructor's
#'   or the accessor's rather than this helper's.
#'
#' @return `readings`, invisibly, when it is a set of readings.
#'
#' @noRd
check_ipw_readings <- function(readings, effects = NULL, call = sys.call(-1)) {
  # `%in%` rather than `==` so that a missing string is refused along with the
  # rest rather than making the test itself missing.
  # Membership and distinctness bound the length between them, so a set of the
  # right kind cannot be longer than there are readings.
  is_set <- is.character(readings) &&
    length(readings) >= 1L &&
    all(readings %in% c("marginal", "conditional")) &&
    anyDuplicated(readings) == 0L

  if (!is_set) {
    stop_invalid_argument(
      "readings",
      paste0(
        'be a character vector of one or both of "marginal" and ',
        '"conditional", each named at most once'
      ),
      call = call
    )
  }

  if (!is.null(effects) && !effects %in% readings) {
    stop_invalid_argument(
      "readings",
      paste0(
        "include the reading named by `effects`, since a result cannot present ",
        "a reading it does not support, but `effects` is ",
        encodeString(effects, quote = '"')
      ),
      call = call
    )
  }

  invisible(readings)
}
