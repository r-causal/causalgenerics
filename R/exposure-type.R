# The exposure-type resolver the r-causal ecosystem shares. Whether an exposure
# reads as binary, categorical, or continuous decides which weight formula is
# applied, which balance statistic is computed, and which diagnostic is run, so
# the reading has to be the same wherever it is taken. Four packages carried a
# copy of it, and copies drift: two of them counted a missing value as a level
# of its own, which reads a binary exposure recorded with any missingness as a
# three-level one and takes it off the binary path entirely. The reading here is
# the one propensity established, and it is the reading the ecosystem inherits.
#
# The machinery is three layers. `observed_values()`, `has_two_levels()`, and
# `is_categorical()` read the data. `detect_exposure_type()` classifies from
# those readings and announces what it read. `match_exposure_type()` resolves a
# caller's declared type against the set its function supports, and
# `check_forced_type()` refuses a declaration the data cannot carry.
#
# The division between the last two is the design. A declared type is how the
# caller models the exposure and wins over the heuristics outright, so
# `match_exposure_type()` returns it without looking at the data at all: a
# ten-level dose declared continuous is fitted as a dose, and no unique-value
# ratio gets to overrule that. The only declarations that are impossible are
# structural, and a function that wants them refused asks for that separately
# through `check_forced_type()`.

#' Detect the type of an exposure
#'
#' @description
#' `detect_exposure_type()` looks at an exposure vector and reports whether the
#' analysis it feeds should treat it as binary, categorical, or continuous. The
#' r-causal packages call it when a caller declares no type, so the
#' classification is defined in one place and every package gives the same
#' answer for the same column.
#'
#' @details
#' The rules are applied in this order. A vector with exactly two observed
#' values is binary, whatever its type. A factor or character vector taking more
#' than two observed values is categorical, and one taking fewer is binary, so a
#' single-level factor is treated as a degenerate binary exposure rather than as
#' a categorical one. Any other vector is categorical when `is_categorical()`
#' finds few enough distinct values in it, and continuous otherwise.
#'
#' A missing value is not a level. Every count is taken over the observed
#' values, so missing values do not change the type: two observed values are
#' binary however many observations are missing, and a categorical exposure has
#' as many categories as it has observed values, not one more.
#'
#' Detection does not signal errors. An exposure with one observed value, or
#' with none, still gets a type, because what a degenerate exposure means
#' depends on what the calling function will fit with it. Refusing one is up to
#' the calling function. [check_forced_type()] checks a type the caller
#' declared.
#'
#' @param .exposure The exposure vector to classify.
#' @param arg The name of the exposure argument, used in the announcement. A
#'   function whose exposure argument has a different name passes that name, so
#'   the message names an argument the caller actually has.
#' @param announce Should the detected type be announced? The announcement says
#'   which type was chosen, so a caller passes `FALSE` where that is not worth
#'   reporting, such as when detecting several exposures at once. It is
#'   suppressed for every call, whatever this argument says, when
#'   `options(causalgenerics.quiet = TRUE)`.
#' @param call The environment an error reports as its calling context.
#'   Detection raises no errors of its own; the argument exists so that a caller
#'   can pass its call the same way to `detect_exposure_type()`,
#'   `match_exposure_type()`, and `check_forced_type()`.
#'
#' @return A single string: `"binary"`, `"categorical"`, or `"continuous"`.
#'
#' @seealso [match_exposure_type()], which resolves a declared type against the
#'   types a function supports and calls this when the caller asked for
#'   detection.
#'
#' @export
#'
#' @examples
#' # Two observed values are binary, and the missing one is not a third value.
#' detect_exposure_type(c(0, 1, NA, 1))
#'
#' # More than two levels are categorical.
#' detect_exposure_type(factor(c("low", "medium", "high")))
#'
#' # A numeric exposure taking many distinct values is continuous.
#' detect_exposure_type(seq_len(300) / 300)
#'
#' # Pass `arg` when the exposure argument has a different name.
#' detect_exposure_type(c(0, 1), arg = ".exposures")
#'
#' # With `announce = FALSE`, the type is returned without an announcement.
#' detect_exposure_type(c(0, 1), announce = FALSE)
detect_exposure_type <- function(
  .exposure,
  arg = ".exposure",
  announce = TRUE,
  call = rlang::caller_env()
) {
  exposure_type <- if (has_two_levels(.exposure)) {
    "binary"
  } else if (is.factor(.exposure) || is.character(.exposure)) {
    if (length(observed_values(.exposure)) > 2) {
      "categorical"
    } else {
      "binary"
    }
  } else if (is_categorical(.exposure)) {
    "categorical"
  } else {
    "continuous"
  }

  if (announce) {
    announce_exposure_type(exposure_type, arg)
  }

  exposure_type
}

#' Resolve the exposure type a function will work on
#'
#' @description
#' `match_exposure_type()` turns the `exposure_type` argument a function
#' exposes into the type it will actually work on. A caller either declares one
#' of the three types or asks for `"auto"`, and a function declares through
#' `valid_types` which of them it supports.
#'
#' @details
#' An invalid type gets one of two errors, depending on the problem. A type this
#' package knows but the calling function does not support is refused as
#' unsupported, with an error of class
#' `causalgenerics_unsupported_exposure_type` and of the general class
#' `causalgenerics_error`, and the message names the types the function does
#' support. A string that is not an exposure type at all is refused as an
#' unrecognized value instead, by [rlang::arg_match()], which names the choices
#' and suggests the nearest one. Both errors report the environment given in
#' `call`, so a consumer package names its own function rather than this one.
#'
#' A detected type that is not in `valid_types` gets the same error as a
#' declared one, so naming a type and leaving it to detection give the same
#' answer, and a caller cannot get further into a function by leaving the type
#' off.
#'
#' A declared type that the function supports is returned as it is. The data are
#' not consulted and nothing is announced: the declaration is how the caller
#' models the exposure, and a heuristic over unique values does not overrule it.
#' A function that also wants to refuse a declaration the data cannot support
#' calls [check_forced_type()] separately.
#'
#' A function that narrows `valid_types` should narrow the default of its
#' `exposure_type` argument to match. The two are matched against each other, so
#' a function that offers all four choices but supports three gets an error the
#' first time a caller leaves the argument at its default.
#'
#' @inheritParams detect_exposure_type
#' @param exposure_type The type the caller declared, or `"auto"` to detect it
#'   from `.exposure`. A calling function passes its own argument through.
#' @param valid_types The types the calling function supports, including
#'   `"auto"` where it offers detection. The unsupported-type error names this
#'   set without `"auto"`, which is a request for detection rather than a type
#'   an exposure can have.
#' @param call The environment both errors report as their calling context.
#'
#' @return A single string: `"binary"`, `"categorical"`, or `"continuous"`.
#'
#' @seealso [detect_exposure_type()], which supplies the type under `"auto"`,
#'   and [check_forced_type()], which refuses a declaration the data cannot
#'   support.
#'
#' @export
#'
#' @examples
#' dose <- rep_len(1:15, 300)
#'
#' # With `"auto"`, the type is detected from the data and announced: 15
#' # distinct values among 300 observations is categorical.
#' match_exposure_type("auto", dose)
#'
#' # A declared type is returned as it is, without consulting the data, so
#' # the same dose declared continuous is continuous.
#' match_exposure_type("continuous", dose)
#'
#' # A function that supports only two of the types lists them in
#' # `valid_types`, and a declared type outside them is an error.
#' try(match_exposure_type(
#'   "continuous",
#'   c(0, 1),
#'   valid_types = c("auto", "binary", "categorical")
#' ))
match_exposure_type <- function(
  exposure_type = c("auto", "binary", "categorical", "continuous"),
  .exposure,
  valid_types = c("auto", "binary", "categorical", "continuous"),
  arg = ".exposure",
  announce = TRUE,
  call = rlang::caller_env()
) {
  # A known type the function cannot answer is refused before the match, so that
  # it is reported as unsupported rather than as a value nobody recognizes. The
  # two say different things: one is a function that does not go this way, and
  # the other is a typo.
  if (
    rlang::is_string(exposure_type) &&
      exposure_type %in% exposure_types &&
      !exposure_type %in% valid_types
  ) {
    stop_unsupported_exposure_type(exposure_type, valid_types, call = call)
  }

  exposure_type <- rlang::arg_match(
    exposure_type,
    valid_types,
    error_call = call
  )

  if (exposure_type != "auto") {
    return(exposure_type)
  }

  exposure_type <- detect_exposure_type(
    .exposure,
    arg = arg,
    announce = announce,
    call = call
  )

  if (!exposure_type %in% valid_types) {
    stop_unsupported_exposure_type(exposure_type, valid_types, call = call)
  }

  exposure_type
}

#' Refuse an exposure type the data cannot support
#'
#' @description
#' `check_forced_type()` is the structural check on a declared exposure type. A
#' declaration wins over the detection heuristics wherever the data can support
#' it, so this refuses only the declarations that no data of this shape could
#' support.
#'
#' @details
#' Two declarations can be contradicted. A binary exposure takes exactly two
#' observed values, and a continuous one is numeric. Every vector can be read as
#' the set of levels it takes, so a categorical declaration is always possible
#' and always passes.
#'
#' Every other declaration passes. Detection would call a numeric dose with 15
#' distinct values among 300 observations categorical, since the ratio is below
#' 0.2, but declared continuous it passes the check, and the calling function
#' can fit it as a dose. A numeric exposure taking two values declared
#' continuous is likewise the caller's decision. A check that refused those
#' would put the unique-value heuristic in charge of a decision the caller had
#' already made.
#'
#' The error says what detection would have chosen, since dropping the
#' declaration is one way to fix the call. That type is computed without the
#' usual announcement: the caller declared a type, so an alert naming a
#' different one would look like the answer rather than the alternative.
#'
#' The error names `exposure_type` as the argument the declaration came from,
#' which is what the r-causal packages call it.
#'
#' A contradicted declaration is refused with an error of class
#' `causalgenerics_forced_exposure_type`, and of the general class
#' `causalgenerics_error`, which the unsupported-type refusal of
#' [match_exposure_type()] has as well. A `forced` value that is not one of
#' the three types is refused before the data are read, by
#' [rlang::arg_match0()], whose error carries none of this package's classes.
#'
#' @inheritParams detect_exposure_type
#' @param forced The type the caller declared: `"binary"`, `"categorical"`, or
#'   `"continuous"`. `"auto"` is a request for detection rather than a
#'   declaration, and is refused here along with anything else that is not one
#'   of the three.
#' @param arg The name of the exposure argument, used in the error.
#' @param call The environment the error reports as its calling context.
#'
#' @return `NULL`, invisibly, when the data can support the declaration.
#'   Otherwise it raises an error of class `causalgenerics_forced_exposure_type`
#'   and `causalgenerics_error`. A `forced` value that is not one of the three
#'   types is refused first, by [rlang::arg_match0()].
#'
#' @seealso [match_exposure_type()], which resolves the declaration this checks,
#'   and [detect_exposure_type()], which supplies the type the error names.
#'
#' @export
#'
#' @examples
#' # A declaration the data can support passes silently.
#' check_forced_type("binary", c(0, 1, NA, 1))
#'
#' # So does a declaration that differs from what detection would choose.
#' check_forced_type("continuous", rep_len(1:15, 300))
#'
#' # A binary exposure takes two values, and this one takes three.
#' try(check_forced_type("binary", factor(c("low", "medium", "high"))))
#'
#' # A continuous exposure is numeric.
#' try(check_forced_type("continuous", c("a", "b", "c")))
check_forced_type <- function(
  forced,
  .exposure,
  arg = ".exposure",
  call = rlang::caller_env()
) {
  forced <- rlang::arg_match0(forced, exposure_types, error_call = call)

  # The problem is written as a template and interpolated at the refusal, so
  # that the branch that found it is the branch that words it.
  problem <- switch(
    forced,
    binary = if (!has_two_levels(.exposure)) {
      paste0(
        "A {.val binary} exposure takes exactly two observed values, and ",
        "{.arg {arg}} takes {n_observed}."
      )
    },
    continuous = if (!is.numeric(.exposure)) {
      paste0(
        "A {.val continuous} exposure is numeric, and {.arg {arg}} is ",
        "{.obj_type_friendly {exposure_vec}}."
      )
    },
    categorical = NULL
  )

  if (is.null(problem)) {
    return(invisible(NULL))
  }

  # The facts the refusal words itself from, read once the refusal is certain.
  # `exposure_vec` is the exposure under a name cli can interpolate: a leading
  # dot reads as the start of inline markup rather than as a value.
  exposure_vec <- .exposure
  n_observed <- length(observed_values(.exposure))
  detected <- detect_exposure_type(
    .exposure,
    arg = arg,
    announce = FALSE,
    call = call
  )

  stop_exposure_type(
    c(
      paste0(
        "{.arg exposure_type} was set to {.val {forced}}, but {.arg {arg}} ",
        "cannot be treated that way."
      ),
      x = problem,
      i = paste0(
        "Drop {.arg exposure_type} to detect the type from the data instead; ",
        "detection would treat {.arg {arg}} as {.val {detected}}."
      )
    ),
    error_class = "causalgenerics_forced_exposure_type",
    call = call
  )
}

#' Read the values an exposure takes
#'
#' @description
#' The three checks [detect_exposure_type()] builds its classification from.
#' They are exported so that a package making its own decision from the same
#' facts computes them the same way.
#'
#' `observed_values()` returns the distinct values a vector takes.
#' `has_two_levels()` reports whether there are exactly two of them.
#' `is_categorical()` applies the unique-value heuristic that separates a
#' categorical numeric exposure from a continuous one.
#'
#' @details
#' A missing value is not a level. `observed_values()` drops the missing values
#' before taking the distinct ones, and that is what the other two count, so
#' missing values do not change the type. Counting them as a value of their own
#' would give a binary exposure three levels, so it would no longer be treated
#' as binary, and would make a categorical one look as though it had one
#' category more than it has.
#'
#' `is_categorical()` treats a vector as categorical when the number of values
#' it takes is less than 20 percent of the number of observations that are not
#' missing. The threshold is strict, so a ratio of exactly 0.2 is not
#' categorical. An exposure with nothing observed has no ratio to take, and
#' `is_categorical()` returns `FALSE` for it rather than a missing value.
#' [detect_exposure_type()] classifies factor and character vectors before it
#' applies this heuristic, so an entirely missing factor or character vector is
#' classified as binary, and any other entirely missing vector as continuous.
#'
#' The distinct values are returned in the order they first appear rather than
#' sorted, since they are only ever counted and sorting them would impose an
#' ordering on a categorical exposure that nothing else here honors. The values
#' keep the type they came in as, so the observed values of a factor are a
#' factor over the same declared levels.
#'
#' @param .x A vector.
#' @param .exposure An exposure vector.
#'
#' @return `observed_values()` returns the distinct observed values, as a vector
#'   of the same type as its input. `has_two_levels()` and `is_categorical()`
#'   each return a single logical value.
#'
#' @seealso [detect_exposure_type()], which combines these into a type.
#'
#' @name exposure-type-helpers
#'
#' @examples
#' observed_values(c(0, 1, NA, 1))
#' has_two_levels(c(0, 1, NA, 1))
#'
#' # 15 values over 300 observations is categorical; 300 over 300 is not.
#' is_categorical(rep_len(1:15, 300))
#' is_categorical(seq_len(300) / 300)
NULL

#' @rdname exposure-type-helpers
#' @export
observed_values <- function(.x) {
  unique(.x[!is.na(.x)])
}

#' @rdname exposure-type-helpers
#' @export
has_two_levels <- function(.x) {
  length(observed_values(.x)) == 2
}

#' @rdname exposure-type-helpers
#' @export
is_categorical <- function(.exposure) {
  n_non_na <- sum(!is.na(.exposure))
  if (n_non_na == 0) {
    return(FALSE)
  }

  ratio <- length(observed_values(.exposure)) / n_non_na
  if (is.nan(ratio)) {
    return(FALSE)
  }

  ratio < 0.2
}

# The types an exposure can be read as. `"auto"` is not among them: it is how a
# caller asks for detection, not an answer detection can give, which is why the
# unsupported refusal names the supported set without it.
exposure_types <- c("binary", "categorical", "continuous")

# Report the reading. The option is the user's route to silence and `announce`
# is the calling function's, and either one is enough on its own, so a user who
# has asked for quiet gets it whatever the function passes. `isTRUE()` rather
# than the option's own truthiness, so a value that is not a flag leaves the
# announcement in place rather than silencing it by accident.
announce_exposure_type <- function(exposure_type, arg) {
  if (isTRUE(getOption("causalgenerics.quiet", FALSE))) {
    return(invisible(NULL))
  }

  cli::cli_alert_info("Treating {.arg {arg}} as {exposure_type}")

  invisible(NULL)
}

# The condition shape of the resolver. The classes follow `stop_no_method()` in
# `R/utils.R`: one keyed to the fault, for tests and for handlers that care
# about this one refusal, and one general class for callers that want any
# refusal this package raised.
#
# These are the only conditions in the package built with cli rather than with
# base `errorCondition()`. The messages are the ones the ecosystem already
# shows, down to the `{.val}` and `{.arg}` markup the consuming packages format
# their own refusals with, and rewriting them in plain text would have made this
# package's copy the odd one out in every transcript. The rest of the package's
# conditions are unaffected and stay as they are.
#
# `.envir` defaults to the caller's frame, so the facts a refusal words itself
# from are read where they were computed.
stop_exposure_type <- function(
  message,
  error_class,
  call,
  .envir = parent.frame()
) {
  cli::cli_abort(
    message,
    class = c(error_class, "causalgenerics_error"),
    call = call,
    .envir = .envir
  )
}

# Signal that the type is one this package reads but the calling function cannot
# work on. The supported set is named without `"auto"`, which is a request
# rather than a type, and it is what the caller can do something about: the
# reading itself was not wrong.
stop_unsupported_exposure_type <- function(exposure_type, valid_types, call) {
  supported <- setdiff(valid_types, "auto")
  stop_exposure_type(
    c(
      "Exposure type {.val {exposure_type}} is not supported.",
      i = "Supported exposure types: {.val {supported}}."
    ),
    error_class = "causalgenerics_unsupported_exposure_type",
    call = call
  )
}
