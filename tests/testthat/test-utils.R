# The condition contract is pinned here, at the helpers that build it, and
# nowhere else. Every other assertion in the suite matches these conditions by
# class membership, which is the right altitude for a call site: it says the
# error a function signals is the one the caller is told to handle, and it stays
# true when the helper's message or fields change. What membership cannot say is
# what the helpers themselves promise, and that is what the tests below are for,
# one per helper.
#
# Class order is part of that promise. `class(cnd)` is the S3 dispatch order for
# the condition object, so `print()`, `format()`, `conditionMessage()`, and
# rlang's `cnd_header()`, `cnd_body()`, and `cnd_footer()` all consult it in
# sequence: with the specific class first, a method registered for one argument
# or one generic wins over a method registered for the general class, and with
# the order reversed the specific method would never run. This is not about
# `tryCatch()`, which picks a handler by the order the handlers were supplied
# rather than by the order of the condition's classes.

test_that("stop_invalid_argument() builds the documented condition", {
  # A named wrapper rather than a bare call, so that the call the helper records
  # is one this test can write down. `sys.call(-1)` records the caller's call,
  # and for a helper invoked straight from `tryCatch()` that is one of
  # `tryCatch()`'s own frames.
  reject_arg <- function(value) {
    stop_invalid_argument("value", "be a numeric vector")
  }

  cnd <- tryCatch(reject_arg(1), error = identity)

  expect_identical(
    class(cnd),
    c(
      "causalgenerics_invalid_argument_value",
      "causalgenerics_invalid_argument",
      "error",
      "condition"
    )
  )
  # The field, which is what a handler reads to report which argument was
  # rejected without parsing the message for it.
  expect_identical(cnd$arg, "value")
  # `must` completes the sentence, so the helper owns the backticks, the leading
  # "must", and the period.
  expect_identical(
    conditionMessage(cnd),
    "`value` must be a numeric vector."
  )
  expect_identical(conditionCall(cnd), quote(reject_arg(1)))
})

test_that("stop_no_vcov() builds the documented condition", {
  # A named wrapper rather than a bare call, for the reason the test above uses
  # one: `sys.call(-1)` records the caller's call, and this is the caller.
  refuse_vcov <- function(result) stop_no_vcov(result)

  cnd <- tryCatch(refuse_vcov("ipw"), error = identity)

  expect_identical(
    class(cnd),
    c(
      "causalgenerics_no_vcov_ipw",
      "causalgenerics_no_vcov",
      "error",
      "condition"
    )
  )
  # The field, which is what a handler reads to report which kind of object
  # carried no covariance without parsing the message for it.
  expect_identical(cnd$result, "ipw")
  # The message names the object in backticks and says what is missing and
  # where the fix belongs. For a result, that is the fitting package, which
  # attaches the covariance as the `ipw_vcov` attribute.
  expect_identical(
    conditionMessage(cnd),
    paste0(
      "This `ipw` result has no covariance of its effects to report; the ",
      "package that produced it needs to attach one as the `ipw_vcov` ",
      "attribute of its `estimates` frame."
    )
  )
  expect_identical(conditionCall(cnd), quote(refuse_vcov("ipw")))

  # The cause differs by class, so each one is worded for its own. A wrapped
  # model has lost the attribute its constructor attached, and the fitting
  # package has nothing more to attach.
  model_cnd <- tryCatch(refuse_vcov("ipw_model"), error = identity)
  expect_identical(
    conditionMessage(model_cnd),
    paste0(
      "This `ipw_model` object has no covariance to report; it has the ",
      "`ipw_model` class but has lost the `ipw_vcov` attribute that ",
      "`new_ipw_model()` attaches."
    )
  )

  # A pooled result is built by this package, so the message names the real
  # cause: at least one of the results it pooled carried no covariance.
  pooled_cnd <- tryCatch(refuse_vcov("ipw_pooled"), error = identity)
  expect_identical(
    conditionMessage(pooled_cnd),
    paste0(
      "This `ipw_pooled` result has no covariance to report, because at least ",
      "one of the results it pooled had none."
    )
  )
})

test_that("stop_no_vcov() words a class with no wording of its own", {
  # No caller raises this today, since each class the package refuses has its
  # own sentence. The fallback keeps a class added later from being refused with
  # an unrelated message, and the condition classes are still keyed on it.
  refuse_vcov <- function(result) stop_no_vcov(result)

  cnd <- tryCatch(refuse_vcov("cg_probe"), error = identity)

  expect_identical(
    class(cnd),
    c(
      "causalgenerics_no_vcov_cg_probe",
      "causalgenerics_no_vcov",
      "error",
      "condition"
    )
  )
  expect_identical(cnd$result, "cg_probe")
  expect_identical(
    conditionMessage(cnd),
    "This `cg_probe` object has no covariance to report."
  )
})

test_that("format_series() joins three or more items with the serial comma", {
  # The conjunction is what makes the last item the last one, and the comma
  # before it is the serial comma. Both conjunctions are pinned, since the
  # three-item path with "or" has no caller to exercise it.
  expect_identical(format_series(c("a", "b", "c")), "a, b, and c")
  expect_identical(
    format_series(c("a", "b", "c"), conjunction = "or"),
    "a, b, or c"
  )
  expect_identical(
    format_series(c("a", "b", "c", "d"), conjunction = "or"),
    "a, b, c, or d"
  )
  # Two items take no comma, and one or none takes no conjunction.
  expect_identical(format_series(c("a", "b"), conjunction = "or"), "a or b")
  expect_identical(format_series("a"), "a")
  expect_identical(format_series(character()), "")
})

test_that("stop_no_conditional_vcov() builds the documented condition", {
  # A named wrapper rather than a bare call, for the reason the test above uses
  # one: `sys.call(-1)` records the caller's call, and this is the caller.
  refuse_conditional <- function() stop_no_conditional_vcov()

  cnd <- tryCatch(refuse_conditional(), error = identity)

  # The specific class first and the general one behind it. A handler written
  # for any covariance this package cannot report catches this one alongside
  # `stop_no_vcov()`, and a handler written for the conditional reading tells
  # the two apart: the first says the result records no covariance of its
  # effects, the second that the outcome model carries no corrected one.
  expect_identical(
    class(cnd),
    c(
      "causalgenerics_no_conditional_vcov",
      "causalgenerics_no_vcov",
      "error",
      "condition"
    )
  )

  # The shape of the message rather than its wording, which the snapshots at the
  # accessors record: a single string naming the reading that cannot be
  # answered, ending in a period the way every condition here does.
  message <- conditionMessage(cnd)

  expect_type(message, "character")
  expect_length(message, 1L)
  expect_match(message, "conditional", fixed = TRUE)
  expect_match(message, "\\.$")
  expect_identical(conditionCall(cnd), quote(refuse_conditional()))
})

test_that("stop_conditional_vcov_mismatch() builds the documented condition", {
  # A named wrapper rather than a bare call, for the reason the tests above use
  # one: `sys.call(-1)` records the caller's call, and this is the caller.
  refuse_pairing <- function() {
    stop_conditional_vcov_mismatch(
      c("theta1", "theta2"),
      c("(Intercept)", "z")
    )
  }

  cnd <- tryCatch(refuse_pairing(), error = identity)

  # The specific class first and the general one behind it, which is the shape
  # every condition here has. A handler written for any covariance this package
  # cannot report catches this one alongside `stop_no_vcov()` and
  # `stop_no_conditional_vcov()`.
  expect_identical(
    class(cnd),
    c(
      "causalgenerics_conditional_vcov_mismatch",
      "causalgenerics_no_vcov",
      "error",
      "condition"
    )
  )

  # Not the reading's own refusal, and the class vector above is not the whole
  # of that claim: `inherits()` is what a handler asks, and `print.ipw()` asks
  # it of every condition the covariance lookup raises. Answering yes would put
  # the note that says to wrap the model over a block that is already there and
  # cannot be read against these coefficients.
  expect_false(inherits(cnd, "causalgenerics_no_conditional_vcov"))

  # The fields, which are what a handler reads to report the two label sets
  # without parsing the message for them.
  expect_identical(cnd$block_labels, c("theta1", "theta2"))
  expect_identical(cnd$coef_labels, c("(Intercept)", "z"))

  # The message names both sets, since the pairing is what failed and neither
  # set on its own says why. The lists are quoted and comma separated the way
  # `select_effects()` writes the labels of a surface, the two clauses are
  # joined with a semicolon, and the remedy names the constructor as code.
  expect_identical(
    conditionMessage(cnd),
    paste0(
      "The conditional covariance is labeled \"theta1\", \"theta2\" and the ",
      "outcome model reports coefficients named \"(Intercept)\", \"z\"; the ",
      "package that produced the result needs to label the matrix with the ",
      "coefficient names when it attaches it with `new_ipw_model()`."
    )
  )
  expect_identical(conditionCall(cnd), quote(refuse_pairing()))
})

test_that("stop_conditional_vcov_mismatch() names coefficients that have none", {
  # A model whose coefficients carry no names is one of the ways the pairing
  # cannot be made, and the clause that would list them has nothing to list.
  # Naming an empty set would read as a model reporting no coefficients at all,
  # which is a different fact about a different model.
  refuse_unnamed <- function() {
    stop_conditional_vcov_mismatch(c("theta1", "theta2"), NULL)
  }

  cnd <- tryCatch(refuse_unnamed(), error = identity)

  expect_identical(
    class(cnd),
    c(
      "causalgenerics_conditional_vcov_mismatch",
      "causalgenerics_no_vcov",
      "error",
      "condition"
    )
  )
  expect_null(cnd$coef_labels)
  expect_identical(
    conditionMessage(cnd),
    paste0(
      "The conditional covariance is labeled \"theta1\", \"theta2\" and the ",
      "outcome model reports unnamed coefficients; the package that produced ",
      "the result needs to label the matrix with the coefficient names when it ",
      "attaches it with `new_ipw_model()`."
    )
  )
})

test_that("stop_conditional_vcov_mismatch() separates none from unnamed", {
  # A model with no coefficients and a model that names none of the ones it has
  # both answer `NULL` to `names()`, so the count is what tells them apart. The
  # two sentences describe different models and do not overlap: one says there
  # is nothing to name, the other says the names are missing from entries that
  # are there.
  refuse_none <- function() {
    stop_conditional_vcov_mismatch(c("theta1", "theta2"), NULL, 0L)
  }

  cnd <- tryCatch(refuse_none(), error = identity)

  expect_identical(
    class(cnd),
    c(
      "causalgenerics_conditional_vcov_mismatch",
      "causalgenerics_no_vcov",
      "error",
      "condition"
    )
  )
  expect_identical(cnd$n_coefs, 0L)
  expect_identical(
    conditionMessage(cnd),
    paste0(
      "The conditional covariance is labeled \"theta1\", \"theta2\" and the ",
      "outcome model reports no coefficients; the package that produced ",
      "the result needs to label the matrix with the coefficient names when it ",
      "attaches it with `new_ipw_model()`."
    )
  )

  # A count the caller does not know leaves the wording where it was, which is
  # what keeps a refusal raised from anywhere else saying what it said.
  unnamed <- tryCatch(
    stop_conditional_vcov_mismatch(c("theta1", "theta2"), NULL, 2L),
    error = identity
  )

  expect_match(
    conditionMessage(unnamed),
    "reports unnamed coefficients",
    fixed = TRUE
  )
})

test_that("stop_conditional_vcov_mismatch() says a repeated name is the fault", {
  # The two label sets are the same set here, so listing them says nothing on
  # its own about why the block was refused. The clause that would ask for a
  # block labeled by coefficient name asks for the one that is already there,
  # and the sentence names the reordering and the repetition instead.
  refuse_duplicated <- function() {
    stop_conditional_vcov_mismatch(
      c("ab", "ab", "(Intercept)"),
      c("(Intercept)", "ab", "ab"),
      3L,
      duplicated_names = TRUE
    )
  }

  cnd <- tryCatch(refuse_duplicated(), error = identity)

  expect_identical(
    class(cnd),
    c(
      "causalgenerics_conditional_vcov_mismatch",
      "causalgenerics_no_vcov",
      "error",
      "condition"
    )
  )
  expect_true(cnd$duplicated_names)
  expect_identical(
    conditionMessage(cnd),
    paste0(
      "The conditional covariance is labeled \"ab\", \"ab\", \"(Intercept)\" ",
      "and the outcome model reports coefficients named \"(Intercept)\", ",
      "\"ab\", \"ab\"; the matrix is in a different order, and a name that ",
      "two coefficients share does not say which of them a row belongs to, so ",
      "the package that produced the result needs to attach the matrix in ",
      "coefficient order with `new_ipw_model()`."
    )
  )
  expect_identical(conditionCall(cnd), quote(refuse_duplicated()))
})

test_that("stop_no_method() builds the documented condition", {
  refuse_method <- function(x) stop_no_method("estimand", x)

  # Two classes, so that the message pins which one it names rather than
  # matching whatever a single-class object would give either way.
  x <- structure(list(), class = c("cg_probe", "cg_probe_base"))
  cnd <- tryCatch(refuse_method(x), error = identity)

  expect_identical(
    class(cnd),
    c(
      "causalgenerics_no_method_estimand",
      "causalgenerics_no_method",
      "error",
      "condition"
    )
  )
  expect_identical(cnd$generic, "estimand")
  expect_identical(
    conditionMessage(cnd),
    "No `estimand()` method for an object of class <cg_probe>."
  )
  expect_identical(conditionCall(cnd), quote(refuse_method(x)))
})
