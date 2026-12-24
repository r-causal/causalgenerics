# `new_ipw()`, `print.ipw()`, `format_model_call()`, and `as.data.frame.ipw()`
# are the shared result layer for `ipw()`. Every package that supplies an
# `ipw()` method builds its return with this constructor and inherits these
# methods, so the field names, their order, and the printed and data frame forms
# are a cross-package contract rather than a presentation detail. Two packages
# each defining their own `print.ipw()` would collide in the shared S3 method
# table, which is the situation this package exists to prevent.
#
# The estimates frames below are written out literally, in the shape the `ipw()`
# return contract documents, rather than produced by fitting a model. Nothing
# here needs a real estimator, and this package holds no model-fitting
# dependency to build one with.
#
# A result also records which of the two readings it supports, in the
# `readings` field. Both surfaces exist on most results, but not on all of
# them: an exposure that enters the outcome model through several columns has
# no single coefficient to read as the conditional effect, so the package that
# builds such a result records the readings it can answer for. The field is the
# eighth and last of the contract, and the reading the result records has to be
# one of them.

# A binary-exposure estimates frame: one row per effect measure, no `contrast`
# column. The risk difference is on the raw scale and the two ratios are on the
# log scale, which is what makes `exponentiate` mean anything.
binary_estimates <- function() {
  data.frame(
    effect = c("rd", "log(rr)", "log(or)"),
    estimate = c(0.199882, 0.560414, 0.878313),
    std.err = c(0.092425, 0.273519, 0.418661),
    z = c(2.1626, 2.0489, 2.0979),
    ci.lower = c(0.018732, 0.024326, 0.057753),
    ci.upper = c(0.381032, 1.096502, 1.698873),
    conf.level = 0.95,
    p.value = c(0.030570, 0.040470, 0.035910)
  )
}

# A categorical-exposure estimates frame as an earlier version of the contract
# stored one. The effect labels repeat across contrasts, so a column sits
# immediately after `effect` naming the non-reference and reference level of each
# one, and this vintage calls that column `comparison`. It is read directly only
# by the three tests at the foot of this file that are about a frame stored under
# the older name; every other categorical assertion is written against the
# canonical frame below.
categorical_estimates <- function() {
  data.frame(
    effect = rep(c("rd", "log(rr)", "log(or)"), times = 2),
    comparison = rep(c("b vs a", "c vs a"), each = 3),
    estimate = c(0.081945, 0.168870, 0.328762, 0.166939, 0.318293, 0.676435),
    std.err = c(0.050387, 0.104633, 0.203058, 0.045182, 0.091898, 0.185786),
    z = c(1.6263, 1.6139, 1.6191, 3.6948, 3.4635, 3.6409),
    ci.lower = c(-0.016811, -0.036207, -0.069225, 0.078384, 0.138176, 0.312300),
    ci.upper = c(0.180701, 0.373947, 0.726749, 0.255494, 0.498410, 1.040570),
    conf.level = 0.95,
    p.value = c(
      0.1038822,
      0.1065433,
      0.1054363,
      0.0002200,
      0.0005331,
      0.0002717
    )
  )
}

# The same frame with the column naming its contrasts called `contrast`, which is
# what the constructor's contract calls it and what the result layer reports it
# under. This is the categorical frame every assertion outside the legacy tests
# is written against. It is derived from the frame above rather than written out
# again, so that the two differ in the column name and in nothing else. The
# section at the foot of this file says why the name matters.
contrast_estimates <- function() {
  estimates <- categorical_estimates()
  names(estimates)[names(estimates) == "comparison"] <- "contrast"
  estimates
}

# A binary-exposure estimates frame reported once per level of a grouping
# variable. Each effect measure repeats across the subgroups, so a column sits
# after the effect saying which subgroup each row describes, written as the
# `"var = value"` string the contract spells a group with. The frame names no
# contrasts, which is what makes it the shape where the group alone tells two
# rows of the same measure apart.
group_estimates <- function() {
  data.frame(
    effect = rep(c("rd", "log(rr)", "log(or)"), times = 2),
    group = rep(c("sex = 0", "sex = 1"), each = 3),
    estimate = c(0.151234, 0.421887, 0.664215, 0.248531, 0.698742, 1.092408),
    std.err = c(0.081422, 0.240118, 0.371244, 0.104663, 0.308951, 0.472183),
    z = c(1.8574, 1.7570, 1.7892, 2.3746, 2.2617, 2.3135),
    ci.lower = c(
      -0.008350,
      -0.048736,
      -0.063410,
      0.043395,
      0.093209,
      0.166946
    ),
    ci.upper = c(0.310818, 0.892510, 1.391840, 0.453667, 1.304275, 2.017870),
    conf.level = 0.95,
    p.value = c(
      0.0632529,
      0.0789180,
      0.0735890,
      0.0175688,
      0.0237184,
      0.0206937
    )
  )
}

# A categorical-exposure estimates frame crossing the contrast with the group:
# two effect measures, two contrasts, and two subgroups. None of the three
# columns names a row on its own, and no two of them do either, so this is the
# frame that says a row's identity is all three together.
contrast_group_estimates <- function() {
  data.frame(
    effect = rep(c("rd", "log(rr)"), times = 4),
    contrast = rep(rep(c("b vs a", "c vs a"), each = 2), times = 2),
    group = rep(c("sex = 0", "sex = 1"), each = 4),
    estimate = c(
      0.081945,
      0.168870,
      0.166939,
      0.318293,
      0.062318,
      0.129441,
      0.128507,
      0.245106
    ),
    std.err = c(
      0.050387,
      0.104633,
      0.045182,
      0.091898,
      0.041205,
      0.085734,
      0.037164,
      0.075611
    ),
    z = c(1.6263, 1.6139, 3.6948, 3.4635, 1.5124, 1.5098, 3.4578, 3.2417),
    ci.lower = c(
      -0.016812,
      -0.036207,
      0.078384,
      0.138176,
      -0.018442,
      -0.038595,
      0.055667,
      0.096911
    ),
    ci.upper = c(
      0.180702,
      0.373947,
      0.255494,
      0.498410,
      0.143078,
      0.297477,
      0.201347,
      0.393301
    ),
    conf.level = 0.95,
    p.value = c(
      0.1038832,
      0.1065433,
      0.0002200,
      0.0005331,
      0.1304349,
      0.1310950,
      0.0005445,
      0.0011883
    )
  )
}

# A continuous-outcome estimates frame. There is only a difference in means, so
# neither ratio row is present and `exponentiate = TRUE` has nothing to act on.
continuous_estimates <- function() {
  data.frame(
    effect = "diff",
    estimate = 2.25255,
    std.err = 0.17524,
    z = 12.854,
    ci.lower = 1.909083,
    ci.upper = 2.596017,
    conf.level = 0.95,
    p.value = 4.5e-38
  )
}

# Fixed rather than simulated data, so that the deparsed calls the snapshots pin
# never move between runs.
ipw_result_data <- function() {
  data.frame(
    x = rep(c(-1.5, -0.5, 0.5, 1.5), each = 5),
    z = rep(c(0, 1), 10),
    y = rep(c(0, 1, 1, 0, 1), 4)
  )
}

# The model slots hold real fits, so that the `Call:` lines the snapshots pin are
# the ones a caller actually sees rather than a stand-in.
ipw_result_models <- function() {
  dat <- ipw_result_data()
  list(
    wt_mod = glm(z ~ x, family = binomial(), data = dat),
    outcome_mod = glm(y ~ z, family = quasibinomial(), data = dat)
  )
}

# Assemble a result the way a method would, so that each test names only the
# part it is about.
ipw_result <- function(estimates) {
  mods <- ipw_result_models()
  new_ipw(
    estimand = "ate",
    wt_mod = mods$wt_mod,
    outcome_mod = mods$outcome_mod,
    estimates = estimates,
    se_method = "mestimation",
    fit = NULL
  )
}

# A result built with a given presentation mode, so that a test naming a mode
# does not restate the other six fields. The two model slots hold strings rather
# than fits, since nothing about the mode reads them.
ipw_with_effects <- function(effects) {
  new_ipw(
    estimand = "ate",
    wt_mod = "a propensity score model",
    outcome_mod = "an outcome model",
    estimates = binary_estimates(),
    se_method = "mestimation",
    fit = NULL,
    effects = effects
  )
}

# A result built with a given set of supported readings, so that a test naming
# them does not restate the other seven fields. The mode is an argument too,
# because the readings a result supports have to include the one it records and
# a fixture naming a narrower set has to name that one as well.
ipw_with_readings <- function(readings, effects = "marginal") {
  new_ipw(
    estimand = "ate",
    wt_mod = "a propensity score model",
    outcome_mod = "an outcome model",
    estimates = binary_estimates(),
    se_method = "mestimation",
    fit = NULL,
    effects = effects,
    readings = readings
  )
}

# A result of the shape the constructor built before the mode existed: six
# fields, with neither `effects` nor `readings` after them. Results stored from
# an earlier version of a fitting package have this shape, as does one built by
# hand against the earlier contract. It is derived from the current result
# rather than written out again, so that the two differ in the two fields and in
# nothing else.
legacy_result <- function(estimates = binary_estimates()) {
  fields <- unclass(ipw_result(estimates))
  fields$effects <- NULL
  fields$readings <- NULL
  structure(fields, class = "ipw")
}

# Data for the conditional fixtures, where the outcome moves with the exposure:
# three of the ten unexposed observations and seven of the ten exposed ones have
# `y == 1`. The frame the other fixtures use is balanced against both `x` and
# `z`, so its outcome model has a slope of zero to machine noise, and a number
# that small is not the same in its last digits from one platform to the next.
# The conditional table prints the coefficients themselves, so it needs
# coefficients worth printing.
conditional_data <- function() {
  data.frame(
    x = rep(c(-1.5, -0.5, 0.5, 1.5), each = 5),
    z = rep(c(0, 1), 10),
    y = c(rep(c(0, 1), 7), rep(c(1, 0), 3))
  )
}

# The models a conditional result is built around, fitted the way the marginal
# fixtures' are so that the metadata block above the table reads the same in
# both modes.
conditional_models <- function() {
  dat <- conditional_data()
  list(
    wt_mod = glm(z ~ x, family = binomial(), data = dat),
    outcome_mod = glm(y ~ z, family = quasibinomial(), data = dat)
  )
}

# The corrected covariance of that model's coefficients, in the shape a fitting
# package hands to `new_ipw_model()`: the outcome block of the stacked sandwich,
# labeled with the coefficient names. It is built from the model's own
# covariance so that the dimnames agree without being restated, and scaled so
# that it differs from it. Accounting for the weights having been estimated
# ordinarily widens the block, and the scaling is what separates "the printed
# standard errors are the corrected ones" from "the printed standard errors are
# whatever the outcome model computed for itself".
corrected_outcome_vcov <- function(mod) {
  stats::vcov(mod) * 1.4
}

# The corrected block labeled in the reverse of the coefficient order, which is
# the shape a fitting package produces when its stacked system holds the outcome
# parameters the other way round. The two diagonal entries are far apart, so a
# table that took the standard errors off the diagonal by position rather than
# by label would print the intercept's against the slope and the slope's against
# the intercept, and it would look exactly like a correct table while doing it.
reversed_outcome_vcov <- function() {
  matrix(
    c(0.0625, 0.03125, 0.03125, 0.25),
    nrow = 2,
    dimnames = list(c("z", "(Intercept)"), c("z", "(Intercept)"))
  )
}

# A block labeled with the parameter names of a stacked system rather than with
# the model's coefficient names. `new_ipw_model()` takes it, since only the
# fitting package knows which block of the sandwich belongs to which model, and
# there is no reading of it against these coefficients.
theta_outcome_vcov <- function() {
  matrix(
    c(0.0625, 0.03125, 0.03125, 0.25),
    nrow = 2,
    dimnames = list(c("theta1", "theta2"), c("theta1", "theta2"))
  )
}

# A result that presents the conditional reading. `wrap = FALSE` leaves the
# outcome model as it was fitted, carrying no covariance from the joint
# estimation, which is the shape `print()` has to report rather than refuse.
# `vcov` names the block to wrap it with, for the tests that are about which
# block the table is built from; the default is the corrected one.
conditional_result <- function(wrap = TRUE, vcov = NULL) {
  mods <- conditional_models()
  outcome_mod <- mods$outcome_mod
  if (wrap) {
    if (is.null(vcov)) {
      vcov <- corrected_outcome_vcov(outcome_mod)
    }
    outcome_mod <- new_ipw_model(outcome_mod, vcov)
  }

  new_ipw(
    estimand = "ate",
    wt_mod = mods$wt_mod,
    outcome_mod = outcome_mod,
    estimates = binary_estimates(),
    se_method = "mestimation",
    fit = NULL,
    effects = "conditional"
  )
}

# ---- new_ipw() ---------------------------------------------------------------

test_that("new_ipw() builds the documented eight-field list", {
  estimates <- binary_estimates()
  fit <- structure(list(theta = c(1, 2)), class = "cg_mestimator")

  res <- new_ipw(
    estimand = "ate",
    wt_mod = "a propensity score model",
    outcome_mod = "an outcome model",
    estimates = estimates,
    se_method = "mestimation",
    fit = fit,
    effects = "conditional"
  )

  expect_type(res, "list")
  expect_s3_class(res, "ipw", exact = TRUE)
  expect_identical(
    names(res),
    c(
      "estimand",
      "wt_mod",
      "outcome_mod",
      "estimates",
      "se_method",
      "fit",
      "effects",
      "readings"
    )
  )

  expect_identical(res$estimand, "ate")
  expect_identical(res$wt_mod, "a propensity score model")
  expect_identical(res$outcome_mod, "an outcome model")
  expect_identical(res$estimates, estimates)
  expect_identical(res$se_method, "mestimation")
  expect_identical(res$fit, fit)
  expect_identical(res$effects, "conditional")
  expect_identical(res$readings, c("marginal", "conditional"))
})

test_that("new_ipw() keeps a NULL fit as a named field", {
  # The linearization path has no M-estimator object to report. `fit` still has
  # to be present and `NULL`, because callers read the field by name and a list
  # that dropped it would have seven elements rather than eight.
  res <- new_ipw(
    estimand = "att",
    wt_mod = NULL,
    outcome_mod = NULL,
    estimates = binary_estimates(),
    se_method = "linearization",
    fit = NULL
  )

  expect_length(res, 8L)
  expect_identical(
    names(res),
    c(
      "estimand",
      "wt_mod",
      "outcome_mod",
      "estimates",
      "se_method",
      "fit",
      "effects",
      "readings"
    )
  )
  expect_null(res$fit)
  expect_identical(res$se_method, "linearization")
})

test_that("new_ipw() takes its arguments in the documented order", {
  # Both packages downstream call this positionally in places, so the signature
  # order is part of the contract and not just the field order.
  estimates <- binary_estimates()

  positional <- new_ipw(
    "ate",
    "wt",
    "outcome",
    estimates,
    "mestimation",
    "fit",
    "conditional",
    "conditional"
  )
  named <- new_ipw(
    estimand = "ate",
    wt_mod = "wt",
    outcome_mod = "outcome",
    estimates = estimates,
    se_method = "mestimation",
    fit = "fit",
    effects = "conditional",
    readings = "conditional"
  )

  expect_identical(positional, named)
  expect_identical(
    names(formals(new_ipw)),
    c(
      "estimand",
      "wt_mod",
      "outcome_mod",
      "estimates",
      "se_method",
      "fit",
      "effects",
      "readings"
    )
  )

  # `readings` is the last argument as well as the last field and `effects` is
  # the one before it, so a call written against either earlier signature is
  # still a call this one answers. The seven-argument call means the readings
  # every result supported when there was nothing to say otherwise, and the
  # six-argument call means the marginal reading as well.
  seven <- new_ipw(
    "ate",
    "wt",
    "outcome",
    estimates,
    "mestimation",
    "fit",
    "conditional"
  )
  earlier <- new_ipw("ate", "wt", "outcome", estimates, "mestimation", "fit")

  expect_identical(names(seven), names(positional))
  expect_identical(seven$readings, c("marginal", "conditional"))
  expect_identical(names(earlier), names(positional))
  expect_identical(earlier$effects, "marginal")
  expect_identical(earlier$readings, c("marginal", "conditional"))
})

# ---- the effects mode --------------------------------------------------------

test_that("new_ipw() defaults the effects mode to marginal", {
  # A method that names no mode reports marginal effects, which is what every
  # method downstream computes today. The default is stored rather than left
  # absent, so that a caller reading `res$effects` gets the mode whichever way
  # the result was built.
  res <- new_ipw(
    estimand = "ate",
    wt_mod = "a propensity score model",
    outcome_mod = "an outcome model",
    estimates = binary_estimates(),
    se_method = "mestimation",
    fit = NULL
  )

  expect_identical(res$effects, "marginal")
  expect_identical(names(res)[[7]], "effects")
  expect_identical(res[[7]], "marginal")

  # The readings sit after the mode, which is what puts the mode where it always
  # was for a caller reading the result positionally.
  expect_identical(names(res)[[8]], "readings")
  expect_identical(res[[8]], c("marginal", "conditional"))
})

test_that("new_ipw() stores either mode as given", {
  expect_identical(ipw_with_effects("marginal")$effects, "marginal")
  expect_identical(ipw_with_effects("conditional")$effects, "conditional")
})

test_that("new_ipw() rejects an effects value that is not a mode", {
  # The field has two readings and no third. A misspelling stored unchecked
  # would sit in the result until something downstream branched on the mode and
  # took the branch neither reading names.
  expect_error(
    ipw_with_effects("conditonal"),
    class = "causalgenerics_invalid_argument_effects"
  )
  expect_error(
    ipw_with_effects("conditonal"),
    class = "causalgenerics_invalid_argument"
  )
  expect_error(
    ipw_with_effects("everything"),
    class = "causalgenerics_invalid_argument_effects"
  )
  # The value is the string, so case is part of it.
  expect_error(
    ipw_with_effects("Marginal"),
    class = "causalgenerics_invalid_argument_effects"
  )
})

test_that("new_ipw() rejects an effects value that is not a single string", {
  # A factor prints as its label and a length-two vector holds a mode in its
  # first element, so both would pass a check that read the first element of
  # whatever it was given, and neither is a mode.
  expect_error(
    ipw_with_effects(factor("marginal")),
    class = "causalgenerics_invalid_argument_effects"
  )
  expect_error(
    ipw_with_effects(1),
    class = "causalgenerics_invalid_argument_effects"
  )
  expect_error(
    ipw_with_effects(TRUE),
    class = "causalgenerics_invalid_argument_effects"
  )
  expect_error(
    ipw_with_effects(c("marginal", "conditional")),
    class = "causalgenerics_invalid_argument_effects"
  )
  expect_error(
    ipw_with_effects(c("marginal", "marginal")),
    class = "causalgenerics_invalid_argument_effects"
  )
  # `NULL` is not a single string either, and a result that stored it would
  # record no mode at all.
  expect_error(
    ipw_with_effects(NULL),
    class = "causalgenerics_invalid_argument_effects"
  )
})

test_that("the effects error states the contract", {
  expect_snapshot(error = TRUE, ipw_with_effects("everything"))
  expect_snapshot(error = TRUE, ipw_with_effects(c("marginal", "conditional")))
})

# ---- the readings a result supports ------------------------------------------

# The mode says which reading a result presents; the readings say which ones it
# can present at all. The two are separate facts because they answer separate
# questions, and the second one is new: both surfaces were assumed to exist on
# every result, and for a result whose exposure enters the outcome model through
# several columns the conditional one does not, since no single coefficient of
# it is the effect. A package that builds such a result records the reading it
# can answer for, and the layer here refuses the other rather than reporting a
# surface that means nothing.

test_that("new_ipw() records both readings by default", {
  # Both readings exist on the results every fitting package builds today, so a
  # call that names none supports both. The default is stored rather than left
  # absent, so that a caller reading `res$readings` gets the set whichever way
  # the result was built.
  res <- ipw_with_effects("marginal")

  expect_identical(res$readings, c("marginal", "conditional"))
  expect_identical(ipw_with_effects("conditional")$readings, res$readings)
})

test_that("new_ipw() stores a narrower set of readings as given", {
  # One reading is the case the field exists for. The set is stored in the order
  # it was given, since it is the value the caller supplied rather than a set
  # this layer canonicalizes.
  expect_identical(ipw_with_readings("marginal")$readings, "marginal")
  expect_identical(
    ipw_with_readings("conditional", effects = "conditional")$readings,
    "conditional"
  )
  expect_identical(
    ipw_with_readings(c("conditional", "marginal"))$readings,
    c("conditional", "marginal")
  )
})

test_that("new_ipw() refuses readings that are not a set of modes", {
  # There are two readings and no third, so anything else names a surface this
  # layer has no reading of. A misspelling stored unchecked would leave a result
  # refusing the reading it meant to support, with nothing to say why.
  expect_error(
    ipw_with_readings("conditonal"),
    class = "causalgenerics_invalid_argument_readings"
  )
  expect_error(
    ipw_with_readings("conditonal"),
    class = "causalgenerics_invalid_argument"
  )
  expect_error(
    ipw_with_readings(c("marginal", "everything")),
    class = "causalgenerics_invalid_argument_readings"
  )
  # The value is the string, so case is part of it.
  expect_error(
    ipw_with_readings("Marginal"),
    class = "causalgenerics_invalid_argument_readings"
  )

  # A result supporting no reading at all reports nothing, so the empty set is
  # refused rather than stored. `NULL` is how an older result records no set,
  # and it is read as both wherever it is read; naming it here would ask the
  # constructor to write that shape deliberately.
  expect_error(
    ipw_with_readings(character()),
    class = "causalgenerics_invalid_argument_readings"
  )
  expect_error(
    ipw_with_readings(NULL),
    class = "causalgenerics_invalid_argument_readings"
  )

  # A set naming one reading twice says nothing a set naming it once does not,
  # and it would leave the field with more entries than there are readings.
  expect_error(
    ipw_with_readings(c("marginal", "marginal")),
    class = "causalgenerics_invalid_argument_readings"
  )

  # A factor prints as its labels and a list holds the strings one level down,
  # so both would pass a check that read whatever it was given as character.
  expect_error(
    ipw_with_readings(factor("marginal")),
    class = "causalgenerics_invalid_argument_readings"
  )
  expect_error(
    ipw_with_readings(list("marginal")),
    class = "causalgenerics_invalid_argument_readings"
  )
  expect_error(
    ipw_with_readings(NA_character_),
    class = "causalgenerics_invalid_argument_readings"
  )
})

test_that("new_ipw() refuses readings that leave out the mode it records", {
  # A result cannot record a reading it does not support: the mode says which
  # surface the result presents, and presenting one it has no reading of is the
  # state every method downstream would have to have an answer for. The two
  # arguments are checked against each other rather than each on its own.
  expect_error(
    ipw_with_readings("conditional", effects = "marginal"),
    class = "causalgenerics_invalid_argument_readings"
  )
  expect_error(
    ipw_with_readings("conditional", effects = "marginal"),
    class = "causalgenerics_invalid_argument"
  )
  expect_error(
    ipw_with_readings("marginal", effects = "conditional"),
    class = "causalgenerics_invalid_argument_readings"
  )

  # The pairings that agree are constructed rather than refused, which is what
  # says the refusal is about the disagreement and not about a narrow set.
  expect_no_error(ipw_with_readings("marginal", effects = "marginal"))
  expect_no_error(ipw_with_readings("conditional", effects = "conditional"))
})

test_that("the readings error states the contract", {
  expect_snapshot(error = TRUE, ipw_with_readings("everything"))
  expect_snapshot(error = TRUE, ipw_with_readings(c("marginal", "marginal")))
  expect_snapshot(
    error = TRUE,
    ipw_with_readings("marginal", effects = "conditional")
  )
})

# ---- the estimates frame -----------------------------------------------------

# The `estimates` component is what every surface of a result reports from, and
# each of them starts by reading the `effect` column: the label a row is keyed
# by begins with it, and `print()`, `as.data.frame()`, the accessors, and the
# pooling all read those labels. A component of another shape fails at whichever
# of those a caller reaches first, in whatever words the subscript that failed
# used, so the shape is checked where the result is built and the refusal names
# the argument that was wrong.

# The binary fixture with its `effect` column removed, which is the frame a
# fitting package writes when it names its rows in a column of its own choosing.
effectless_estimates <- function() {
  estimates <- binary_estimates()
  estimates$effect <- NULL
  estimates
}

# The same frame with the effects numbered rather than named. A number pastes
# into a label that reads as a row index rather than as the measure the row
# reports, and nothing downstream fails on it.
numeric_effect_estimates <- function() {
  estimates <- binary_estimates()
  estimates$effect <- seq_len(nrow(estimates))
  estimates
}

# The frame as it was written when `data.frame()` coded its strings as factors.
# Results built that way are results a caller still has in hand, and the labels
# read off the column are the strings either way.
factor_effect_estimates <- function() {
  estimates <- binary_estimates()
  estimates$effect <- factor(estimates$effect, levels = estimates$effect)
  estimates
}

# The binary fixture with the first `rows` rows recording no measure. The count
# is an argument because the refusal reports it, and the sentence it reports it
# in agrees with it.
unnamed_effect_estimates <- function(rows) {
  estimates <- binary_estimates()
  estimates$effect[seq_len(rows)] <- NA_character_
  estimates
}

# The same frame written as a factor, so that the missing measure is a missing
# level rather than a missing string. A factor column is accepted where a
# character one is, so the check has to read the values the column holds rather
# than the type it has.
factor_unnamed_effect_estimates <- function() {
  estimates <- unnamed_effect_estimates(1L)
  estimates$effect <- factor(
    estimates$effect,
    levels = binary_estimates()$effect
  )
  estimates
}

test_that("new_ipw() refuses estimates that are not a data frame", {
  # The three shapes a caller reaches for instead. A list of the columns answers
  # `$effect` and nothing that indexes rows; a matrix answers by column name and
  # gives a vector back, having coerced every number to a string on the way in;
  # `NULL` answers the first column asked for with `NULL`.
  expect_error(
    ipw_result(NULL),
    class = "causalgenerics_invalid_argument_estimates"
  )
  expect_error(ipw_result(NULL), class = "causalgenerics_invalid_argument")
  expect_error(
    ipw_result(as.list(binary_estimates())),
    class = "causalgenerics_invalid_argument_estimates"
  )
  expect_error(
    ipw_result(as.list(binary_estimates())),
    class = "causalgenerics_invalid_argument"
  )
  expect_error(
    ipw_result(as.matrix(binary_estimates())),
    class = "causalgenerics_invalid_argument_estimates"
  )
  expect_error(
    ipw_result(as.matrix(binary_estimates())),
    class = "causalgenerics_invalid_argument"
  )

  expect_snapshot(error = TRUE, ipw_result(as.list(binary_estimates())))
})

test_that("new_ipw() refuses an estimates frame that names no effects", {
  # Every label a result reports starts with this column, so a frame without it
  # has no row identity at all: `coef()` would name nothing, `vcov()` would have
  # no dimnames, and the pooling would have no key to average rows by.
  expect_error(
    ipw_result(effectless_estimates()),
    class = "causalgenerics_invalid_argument_estimates"
  )
  expect_error(
    ipw_result(effectless_estimates()),
    class = "causalgenerics_invalid_argument"
  )

  expect_snapshot(error = TRUE, ipw_result(effectless_estimates()))
})

test_that("new_ipw() refuses an effect column that names no measures", {
  # The labels are read off the column as strings, so a column of numbers pastes
  # into labels that read as row indices rather than as the measures the rows
  # report. Nothing downstream fails on that, which is why it is refused here.
  expect_error(
    ipw_result(numeric_effect_estimates()),
    class = "causalgenerics_invalid_argument_estimates"
  )
  expect_error(
    ipw_result(numeric_effect_estimates()),
    class = "causalgenerics_invalid_argument"
  )

  expect_snapshot(error = TRUE, ipw_result(numeric_effect_estimates()))
})

test_that("new_ipw() refuses an effect column that leaves a row unnamed", {
  # A missing measure pastes into a label reading `"NA"`, which names no effect,
  # and a second one pastes into the same label as the first, which leaves
  # `coef()` naming two elements the same thing and `vcov()` repeating a name
  # down both of its dimnames. It is the fault the `group` column is already
  # refused for, in the column every result has.
  expect_error(
    ipw_result(unnamed_effect_estimates(1L)),
    class = "causalgenerics_invalid_argument_estimates"
  )
  expect_error(
    ipw_result(unnamed_effect_estimates(1L)),
    class = "causalgenerics_invalid_argument"
  )

  # A factor records the missing measure as a missing level, which reads as the
  # same label and is refused in the same words.
  expect_error(
    ipw_result(factor_unnamed_effect_estimates()),
    class = "causalgenerics_invalid_argument_estimates"
  )
  expect_error(
    ipw_result(factor_unnamed_effect_estimates()),
    class = "causalgenerics_invalid_argument"
  )

  # Both counts are recorded, because the message counts the rows and the
  # sentence reporting the count agrees with it.
  expect_snapshot(error = TRUE, ipw_result(unnamed_effect_estimates(1L)))
  expect_snapshot(error = TRUE, ipw_result(unnamed_effect_estimates(2L)))
  expect_snapshot(error = TRUE, ipw_result(factor_unnamed_effect_estimates()))
})

test_that("new_ipw() constructs a result from the documented frame", {
  # The lawful half of the check. Every frame the contract describes is stored
  # as it was handed over, whichever optional identity columns it carries, and
  # the labels come off it as they always did.
  for (estimates in list(
    binary_estimates(),
    contrast_estimates(),
    categorical_estimates(),
    continuous_estimates()
  )) {
    expect_identical(ipw_result(estimates)$estimates, estimates)
  }

  # A factor column is stored too. The labels are the strings either way, and a
  # frame written when `data.frame()` coded its strings as factors is a frame a
  # caller still has in hand.
  factored <- factor_effect_estimates()

  expect_identical(ipw_result(factored)$estimates, factored)
  expect_identical(
    ipw_effect_labels(ipw_result(factored)$estimates),
    c("rd", "log(rr)", "log(or)")
  )
})

# ---- print.ipw() -------------------------------------------------------------

# Each print test snapshots the whole output and then asserts the few lines that
# carry the contract. The snapshot alone would not hold it, for two reasons. On
# the run that first writes `_snaps/ipw-result.md` the implementation supplies
# its own baseline, so a printed form that was wrong from the outset is recorded
# as correct rather than rejected. And testthat skips snapshot comparison on
# CRAN, so on the checks that matter most the snapshot verifies nothing at all.
# The named assertions below are what make these tests fail rather than record,
# and they are the only print coverage that runs on CRAN. This pairing mirrors
# the one the error tests use, where the condition class is asserted alongside
# the snapshotted message.

# Where a model's heading sits in the captured output. A model's `Call:` line is
# the line directly below its heading, so reading the call through the heading
# index is what ties it to the model it reports and fixes the order of the two
# blocks. Asserting that both headings and both calls merely appear somewhere
# holds just as well when the two models are printed under each other's heading,
# which misstates the caller's own fits rather than formatting them differently.
heading_index <- function(out, heading) {
  index <- which(out == heading)
  expect_length(index, 1L)
  index
}

# Whether `print()` writes a row labeled exactly `label`.
#
# The estimate columns are numeric, so a row label is a line whose remainder
# after the label is spaces and then a number. Testing only that a line starts
# with the label would hold for a prefix of the real one, and `printCoefmat()`
# also wraps significance stars onto lines of their own under the same labels
# when the frame is wide. Requiring a number keeps both out.
labels_a_printed_row <- function(out, label) {
  candidates <- out[startsWith(out, label)]
  remainder <- substring(candidates, nchar(label) + 1L)
  any(grepl("^ +-?[0-9]", remainder))
}

# The numbers `print()` writes on the row labeled `label`.
#
# Which columns a coefficient table carries is the implementation's to choose,
# and the estimate and its standard error are the first two whichever others are
# there, so reading the row by position is what lets an assertion name those two
# quantities without fixing the rest of the table. Tokens that are not numbers,
# such as significance stars and the `<` of a small p-value, are dropped rather
# than parsed. A row that is not there gives back nothing, so that the caller's
# assertions fail on an empty vector rather than on a subscript error.
printed_numbers <- function(out, label) {
  rows <- out[startsWith(out, label)]
  expect_length(rows, 1L)
  if (length(rows) != 1L) {
    return(numeric())
  }

  tokens <- strsplit(trimws(substring(rows, nchar(label) + 1L)), " +")[[1]]
  as.numeric(tokens[grepl("^-?[0-9]", tokens)])
}

test_that("print() summarizes a binary-exposure result", {
  res <- ipw_result(binary_estimates())

  expect_snapshot(print(res))

  out <- capture.output(print(res))

  expect_match(out, "^Inverse Probability Weight Estimator$", all = FALSE)
  # The estimand is reported in upper case, so `ate` reads as ATE.
  expect_match(out, "^Estimand: ATE\\s*$", all = FALSE)
  # The weight estimator is reported first, and each `Call:` line belongs to the
  # heading above it. The two fixtures differ in both formula and family, which
  # is what makes the two lines tell each other apart.
  wt_heading <- heading_index(out, "Weight Estimator:")
  outcome_heading <- heading_index(out, "Outcome Model:")

  expect_lt(wt_heading, outcome_heading)
  expect_match(out[wt_heading + 1L], "glm(formula = z ~ x", fixed = TRUE)
  expect_match(out[outcome_heading + 1L], "glm(formula = y ~ z", fixed = TRUE)

  expect_match(out, "^Marginal estimates:$", all = FALSE)

  # Rows are labeled by effect, and the character `effect` column is gone
  # rather than formatted as a number.
  expect_match(out, "^rd +0\\.199882 ", all = FALSE)
  expect_match(out, "^log\\(rr\\) +0\\.560414 ", all = FALSE)
  expect_match(out, "^log\\(or\\) +0\\.878313 ", all = FALSE)
  expect_false(any(grepl("effect", out, fixed = TRUE)))

  # Significance stars are left on, which is what `has.Pvalue` is for.
  expect_match(out, "^rd .*\\*$", all = FALSE)
  expect_match(out, "^Signif\\. codes:", all = FALSE)
})

test_that("print() keys rows by effect and contrast for a categorical result", {
  # The categorical shape is the only place the two print paths differ. Row
  # labels become `effect` and `contrast` together, and both character columns
  # have to be gone before `printCoefmat()` sees the frame.
  res <- ipw_result(contrast_estimates())

  expect_snapshot(print(res))

  out <- capture.output(print(res))

  expect_match(out, "^rd b vs a +0\\.081945 ", all = FALSE)
  expect_match(out, "^log\\(rr\\) b vs a +0\\.168870 ", all = FALSE)
  expect_match(out, "^log\\(or\\) c vs a +0\\.676435 ", all = FALSE)

  # Dropping `effect` alone is the failure worth guarding against, because it
  # does not error: `printCoefmat()` sends the character `contrast` column
  # through `data.matrix()`, which factor-codes it into a column reading
  # `1.000000` and `2.000000` alongside the real estimates.
  expect_false(any(grepl("contrast", out, fixed = TRUE)))
  expect_false(any(grepl("effect", out, fixed = TRUE)))

  # With six rows the stars do not fit beside the estimates and
  # `printCoefmat()` wraps them into a block of their own, still keyed by the
  # same row labels.
  expect_match(out, "^rd c vs a +\\*\\*\\*$", all = FALSE)
  expect_match(out, "^Signif\\. codes:", all = FALSE)
})

test_that("print() summarizes a continuous-outcome result", {
  # A continuous outcome has one row and no ratio rows, so it takes the same
  # path as the binary shape with a single effect label.
  res <- ipw_result(continuous_estimates())

  expect_snapshot(print(res))

  out <- capture.output(print(res))

  expect_match(out, "^diff +2\\.25255 ", all = FALSE)
  expect_match(out, "^Signif\\. codes:", all = FALSE)
  expect_false(any(grepl("effect", out, fixed = TRUE)))
})

test_that("print() returns its input invisibly", {
  res <- ipw_result(binary_estimates())

  # The printed form is snapshotted above, so here the output only needs to go
  # somewhere other than the test report.
  withr::local_output_sink(withr::local_tempfile())
  printed <- withVisible(print(res))

  expect_false(printed$visible)
  expect_identical(printed$value, res)
})

# ---- print.ipw() and the presentation mode -----------------------------------

# The two readings are different tables of different numbers, and a printed
# result that did not say which one it was showing would be read as the other.
# So the mode is reported twice over: once in the metadata block, where a reader
# looking for what the result is finds it beside the estimand, and once in the
# heading of the table itself, where a reader looking at the numbers finds it
# without scrolling back. The two are asserted separately below for that reason.

test_that("print() names the marginal reading in its metadata and its table", {
  res <- ipw_result(binary_estimates())

  out <- capture.output(print(res))

  # The mode is a fact about the result rather than about the table, so it is
  # reported with the estimand, and it is reported in both readings rather than
  # only in the one a reader might not expect.
  expect_match(
    out,
    "^Effects: marginal \\(population-averaged\\)\\s*$",
    all = FALSE
  )

  effects <- grep("^Effects:", out)
  expect_length(effects, 1L)
  expect_true(all(effects < heading_index(out, "Weight Estimator:")))

  # The heading names the reading the table reports. The unqualified heading is
  # gone rather than kept alongside: a result printed under it says nothing
  # about which of the two surfaces its numbers came from.
  expect_match(out, "^Marginal estimates:$", all = FALSE)
  expect_false(any(grepl("^Estimates:$", out)))

  # The table under that heading is the effects table it always was, keyed by
  # effect label and not by the outcome model's coefficient names.
  expect_true(labels_a_printed_row(out, "rd"))
  expect_true(labels_a_printed_row(out, "log(rr)"))
  expect_false(labels_a_printed_row(out, "(Intercept)"))
})

test_that("print() names the conditional reading in its metadata and its table", {
  res <- conditional_result()

  expect_snapshot(print(res))

  out <- capture.output(print(res))

  # The parenthetical is the implementation's to word, but it has to name the
  # outcome model: "conditional" on its own says the estimates are conditional
  # on something without saying on what.
  expect_match(
    out,
    "^Effects: conditional \\(.*outcome model.*\\)\\s*$",
    all = FALSE
  )

  effects <- grep("^Effects:", out)
  expect_length(effects, 1L)
  expect_true(all(effects < heading_index(out, "Weight Estimator:")))

  expect_match(out, "^Conditional estimates \\(outcome model\\):$", all = FALSE)
  expect_false(any(grepl("^Estimates:$", out)))
  expect_false(any(grepl("^Marginal estimates:$", out)))

  # Everything above the table is the same block in either reading: the
  # estimand, and the two component models with each call under its own
  # heading. The mode changes which surface is tabulated and nothing else about
  # what the result is.
  expect_match(out, "^Inverse Probability Weight Estimator$", all = FALSE)
  expect_match(out, "^Estimand: ATE\\s*$", all = FALSE)

  wt_heading <- heading_index(out, "Weight Estimator:")
  outcome_heading <- heading_index(out, "Outcome Model:")

  expect_lt(wt_heading, outcome_heading)
  expect_match(out[wt_heading + 1L], "glm(formula = z ~ x", fixed = TRUE)
  expect_match(out[outcome_heading + 1L], "glm(formula = y ~ z", fixed = TRUE)

  # The table is the outcome model's coefficient surface. The effects the other
  # reading reports are still on the object, and they are not what this reading
  # prints.
  expect_true(labels_a_printed_row(out, "(Intercept)"))
  expect_true(labels_a_printed_row(out, "z"))
  expect_false(labels_a_printed_row(out, "rd"))
  expect_false(labels_a_printed_row(out, "log(rr)"))
  expect_false(labels_a_printed_row(out, "log(or)"))
})

test_that("print() builds the conditional table from the corrected covariance", {
  # The estimate column is the outcome model's coefficients and the column
  # beside it is the standard error implied by the corrected block, which is
  # the covariance the joint estimation of the weights and the outcome gives.
  # The covariance the model computed for itself is the wrong answer rather
  # than an approximate one, and it is right there to be printed instead: it
  # treats the estimated weights as fixed and reports an uncertainty the
  # coefficients do not have.
  mod <- conditional_models()$outcome_mod
  res <- conditional_result()

  out <- capture.output(print(res))

  coefficients <- coef(mod)
  corrected_se <- sqrt(diag(corrected_outcome_vcov(mod)))
  own_se <- sqrt(diag(stats::vcov(mod)))

  intercept <- printed_numbers(out, "(Intercept)")
  slope <- printed_numbers(out, "z")

  expect_equal(
    intercept[1],
    unname(coefficients["(Intercept)"]),
    tolerance = 1e-4
  )
  expect_equal(slope[1], unname(coefficients["z"]), tolerance = 1e-4)
  expect_equal(
    intercept[2],
    unname(corrected_se["(Intercept)"]),
    tolerance = 1e-4
  )
  expect_equal(slope[2], unname(corrected_se["z"]), tolerance = 1e-4)

  # The fixture is discriminating: the two sets of standard errors are far
  # enough apart that the assertions above tell them apart at the printed
  # precision.
  expect_gt(abs(corrected_se[["z"]] - own_se[["z"]]), 1e-3)
})

test_that("print() pairs each coefficient with its own standard error", {
  # The block a fitting package attaches is labeled, and the labels are what
  # say which coefficient each variance belongs to. A table that took the
  # standard errors off the diagonal by position instead prints one
  # coefficient's uncertainty against another's and looks exactly like a
  # correct table: the column is where it belongs, the numbers are plausible,
  # and nothing in the output says they were crossed.
  res <- conditional_result(vcov = reversed_outcome_vcov())

  expect_snapshot(print(res))

  out <- capture.output(print(res))

  # The block's diagonal is 0.25 for the intercept and 0.0625 for the slope, so
  # the standard errors are 0.5 and 0.25. Crossed, they would be 0.25 and 0.5.
  expect_equal(printed_numbers(out, "(Intercept)")[2], 0.5, tolerance = 1e-4)
  expect_equal(printed_numbers(out, "z")[2], 0.25, tolerance = 1e-4)

  # The z statistic is the estimate over that standard error, so the rest of
  # the row moves with the pairing and reports a significance that belongs to
  # neither coefficient.
  coefficients <- coef(conditional_models()$outcome_mod)
  expect_equal(
    printed_numbers(out, "z")[3],
    unname(coefficients["z"]) / 0.25,
    tolerance = 1e-4
  )
  expect_equal(
    printed_numbers(out, "(Intercept)")[3],
    unname(coefficients["(Intercept)"]) / 0.5,
    tolerance = 1e-4
  )
})

test_that("print() reports a conditional result with no corrected covariance", {
  # An outcome model that was not wrapped carries no covariance from the joint
  # estimation, and `vcov()` refuses the reading for that reason. `print()` is
  # the summary of whatever the caller is holding, so refusing here would leave
  # a result that cannot be looked at at all. It reports the coefficients and
  # says what is missing instead.
  res <- conditional_result(wrap = FALSE)

  expect_error(vcov(res), class = "causalgenerics_no_conditional_vcov")
  expect_no_error(capture.output(print(res)))

  expect_snapshot(print(res))

  out <- capture.output(print(res))

  expect_match(out, "^Conditional estimates \\(outcome model\\):$", all = FALSE)
  expect_true(labels_a_printed_row(out, "(Intercept)"))
  expect_true(labels_a_printed_row(out, "z"))

  # The coefficients are the ones the model reports, whatever else the table
  # can carry with no covariance to compute it from.
  expect_equal(
    printed_numbers(out, "z")[1],
    unname(coef(conditional_models()$outcome_mod)["z"]),
    tolerance = 1e-4
  )

  # The standard errors the model computed for itself are not among the numbers
  # on the row. A column of them would satisfy everything above while reporting
  # the uncertainty the coefficients would have had if the weights had been
  # fixed rather than estimated, which is the reading this table exists to
  # correct, and a reader has no way to tell such a column from the corrected
  # one.
  own_se <- sqrt(diag(stats::vcov(conditional_models()$outcome_mod)))
  expect_false(any(abs(printed_numbers(out, "z") - own_se[["z"]]) < 1e-4))

  # The note states the fact. Its wording is the implementation's, but a reader
  # has to be told that the covariance is the missing part rather than left to
  # notice that a column is absent. It is part of the printed form rather than
  # a condition, so it travels with the output a caller captures.
  expect_true(any(grepl("covariance", out, ignore.case = TRUE)))
})

test_that("print() refuses a conditional result whose wrapper carries nothing", {
  # The test above is the fitting package that attached no block, which is a
  # result a caller can still look at: the note says what is missing and the
  # coefficients are printed without it. This is a different object. The outcome
  # model claims the wrapper class and carries no covariance behind it, which
  # `new_ipw_model()` cannot produce, so the note would tell a caller to wrap a
  # model that is already wrapped. It is reported as the error it is instead.
  # The handler `print()` puts around the covariance names the reading's
  # condition, and this one is the model's, so it travels past.
  #
  # `capture.output()` because the error is raised partway down the summary, and
  # the lines written before it belong in neither the test report nor the
  # assertion.
  res <- conditional_result()
  attr(res$outcome_mod, "ipw_vcov") <- NULL

  expect_error(
    capture.output(print(res)),
    class = "causalgenerics_no_vcov_ipw_model"
  )
  expect_error(capture.output(print(res)), class = "causalgenerics_no_vcov")
})

test_that("print() refuses a conditional block labeled for other parameters", {
  # A model that was never wrapped is reported rather than refused: the note
  # says what is missing and the coefficients are still worth looking at. This
  # is not that case. The block is there and cannot be read against these
  # coefficients, so there is no table to write and the note has nothing to
  # tell the caller, whose model is wrapped already. The condition travels past
  # the handler and out of `print()` the way a wrapper carrying nothing does.
  #
  # `capture.output()` because the error is raised partway down the summary,
  # and the lines written before it belong in neither the test report nor the
  # assertion.
  res <- conditional_result(vcov = theta_outcome_vcov())

  expect_error(
    capture.output(print(res)),
    class = "causalgenerics_conditional_vcov_mismatch"
  )
  expect_error(capture.output(print(res)), class = "causalgenerics_no_vcov")

  # The frame the condition names is the method the caller invoked, which is
  # what the accessors' conditions name too. The covariance is asked for inside
  # a `tryCatch()` here, so a call resolved when the helper's own default was
  # forced would name `doTryCatch()`: an internal frame of base R, in neither
  # this package nor the code the caller wrote.
  cnd <- tryCatch(capture.output(print(res)), error = identity)
  expect_identical(conditionCall(cnd), quote(print.ipw(res)))
})

test_that("print() says a conditional result has no coefficients to tabulate", {
  # An outcome model that reports no coefficients has no rows to tabulate under
  # this heading. Everything above the table is still the summary of a result
  # the caller is holding, so it is written, the heading names the reading, and
  # the reason the table is absent takes its place.
  res <- new_ipw(
    estimand = "ate",
    wt_mod = conditional_models()$wt_mod,
    outcome_mod = structure(list(), class = "cg_no_coef"),
    estimates = binary_estimates(),
    se_method = "mestimation",
    fit = NULL,
    effects = "conditional"
  )

  expect_no_error(capture.output(print(res)))

  expect_snapshot(print(res))

  out <- capture.output(print(res))

  expect_match(out, "^Inverse Probability Weight Estimator$", all = FALSE)
  expect_match(out, "^Conditional estimates \\(outcome model\\):$", all = FALSE)

  # The sentence itself, read out of the output with its line breaks collapsed.
  # Where the lines are broken is the implementation's to choose; that the
  # reader is told why the table is missing, in those words, is not.
  expect_match(
    paste(trimws(out), collapse = " "),
    paste0(
      "The outcome model reports no coefficients, so there is no ",
      "conditional table to print."
    ),
    fixed = TRUE
  )

  # The metadata block is the one both readings write, so a result with no
  # table is still a result a caller can look at.
  expect_match(out[heading_index(out, "Outcome Model:") + 1L], "cg_no_coef")
})

test_that("print() reports no coefficients without asking for a covariance", {
  # The guard is on the coefficients, and it runs before the covariance is
  # looked up. A wrapper carrying nothing raises an error of its own from that
  # lookup, and a result with no rows to tabulate has no use for a covariance
  # either way, so reaching for one would refuse a result over a part of it
  # that nothing was going to read.
  stripped <- new_ipw(
    estimand = "ate",
    wt_mod = conditional_models()$wt_mod,
    outcome_mod = structure(list(), class = c("ipw_model", "cg_no_coef")),
    estimates = binary_estimates(),
    se_method = "mestimation",
    fit = NULL,
    effects = "conditional"
  )

  expect_no_error(capture.output(print(stripped)))

  # `coef()` answers `NULL` for the fixture above, through the default method
  # reading a list element that is not there. A model with a method of its own
  # reports the same fact as an empty numeric vector, and both are a model with
  # no coefficients, so the guard is on the length rather than on the value.
  local_s3_method("coef", "cg_empty_coef", function(object, ...) numeric())
  empty <- new_ipw(
    estimand = "ate",
    wt_mod = conditional_models()$wt_mod,
    outcome_mod = structure(list(), class = "cg_empty_coef"),
    estimates = binary_estimates(),
    se_method = "mestimation",
    fit = NULL,
    effects = "conditional"
  )

  expect_no_error(capture.output(print(empty)))
  expect_match(
    paste(trimws(capture.output(print(empty))), collapse = " "),
    paste0(
      "The outcome model reports no coefficients, so there is no ",
      "conditional table to print."
    ),
    fixed = TRUE
  )
})

test_that("print() reads a result with no mode as marginal", {
  # A result stored before the field existed carries six fields. Marginal is
  # the reading every method produced then, so it is the one printed, and what
  # is printed is the seven-field marginal result's form exactly rather than a
  # third thing that says the mode some other way.
  legacy <- legacy_result()

  expect_length(legacy, 6L)
  expect_null(legacy$effects)

  out <- capture.output(print(legacy))

  expect_match(
    out,
    "^Effects: marginal \\(population-averaged\\)\\s*$",
    all = FALSE
  )
  expect_match(out, "^Marginal estimates:$", all = FALSE)
  expect_identical(out, capture.output(print(ipw_result(binary_estimates()))))
})

test_that("print() refuses a stored mode that is not a reading", {
  # The field is set by the constructor, `as_marginal()`, and
  # `as_conditional()`, none of which can put anything but a reading there. A
  # field that says something else was assigned to directly, and there is no
  # reading to fall back on: printing the marginal table would present a result
  # that names neither reading as though it named that one. The accessors
  # refuse the same value, so a caller handles one class wherever it came from.
  res <- ipw_result(binary_estimates())
  res$effects <- "banana"

  expect_error(print(res), class = "causalgenerics_invalid_argument_effects")
  expect_error(print(res), class = "causalgenerics_invalid_argument")

  # The supported route back is the one that put a reading there in the first
  # place, and taking it leaves nothing behind to print around.
  expect_no_error(capture.output(print(as_marginal(res))))

  expect_snapshot(error = TRUE, print(res))
})

test_that("print() returns its input invisibly in the conditional mode", {
  res <- conditional_result()

  # The conditional table is what ran, so the invisible return asserted below is
  # that branch's rather than one taken by a `print()` that never read the mode.
  expect_match(
    capture.output(print(res)),
    "^Conditional estimates \\(outcome model\\):$",
    all = FALSE
  )

  # The printed form is snapshotted above, so from here the output only needs to
  # go somewhere other than the test report.
  withr::local_output_sink(withr::local_tempfile())
  printed <- withVisible(print(res))

  expect_false(printed$visible)
  expect_identical(printed$value, res)
})

# ---- format_model_call() -----------------------------------------------------

test_that("format_model_call() deparses a call the object exposes", {
  dat <- ipw_result_data()
  mod <- lm(y ~ x, data = dat)

  expect_identical(format_model_call(mod), "lm(formula = y ~ x, data = dat)")
})

test_that("format_model_call() joins a call that deparses to several lines", {
  # `deparse()` breaks a long call into several elements. The result has to be a
  # single string, because `print()` writes it as one field of one line.
  dat <- ipw_result_data()
  mod <- lm(y ~ x + I(x^2) + I(x^3) + I(x^4) + I(x^5) + I(x^6), data = dat)

  formatted <- format_model_call(mod)

  expect_length(formatted, 1L)
  expect_match(formatted, "\n", fixed = TRUE)
  expect_match(formatted, "lm(formula = y ~ x + I(x^2)", fixed = TRUE)
  expect_match(formatted, "data = dat)", fixed = TRUE)
})

test_that("format_model_call() falls back to a class label with no call", {
  # `getCall()` returns `NULL` for an object that is subsettable but records no
  # call, which is the ordinary case for a weighting object that was not fitted
  # by a modeling function.
  expect_identical(
    format_model_call(structure(list(), class = "cg_no_call")),
    "<cg_no_call>"
  )
  expect_identical(
    format_model_call(structure(list(), class = c("cg_fit", "cg_base"))),
    "<cg_fit/cg_base>"
  )
})

test_that("format_model_call() falls back for an object that cannot be subset", {
  # `getCall()` reaches the call through `getElement()`, which subsets. An
  # object that cannot be subset therefore raises a condition instead of
  # returning `NULL`, and the fallback has to catch that as well. This is the
  # path a fit built on an object system with no `$` method takes, and it is why
  # `print()` works for a weighting object of any shape.
  mod <- structure(1:3, class = "cg_unsubsettable")

  expect_error(stats::getCall(mod))
  expect_identical(format_model_call(mod), "<cg_unsubsettable>")
})

test_that("print() shows the class label for a model with no accessible call", {
  res <- new_ipw(
    estimand = "ate",
    wt_mod = structure(1:3, class = "cg_unsubsettable"),
    outcome_mod = structure(list(), class = "cg_no_call"),
    estimates = binary_estimates(),
    se_method = "mestimation",
    fit = NULL
  )

  out <- capture.output(print(res))

  wt_heading <- heading_index(out, "Weight Estimator:")
  outcome_heading <- heading_index(out, "Outcome Model:")

  expect_match(out[wt_heading + 1L], "Call: <cg_unsubsettable>", fixed = TRUE)
  expect_match(out[outcome_heading + 1L], "Call: <cg_no_call>", fixed = TRUE)
})

# ---- as.data.frame.ipw() -----------------------------------------------------

# `as.data.frame()` is the result's tidier-shaped table rather than a copy of the
# `estimates` frame. The storage names of that frame are the constructor's
# contract with the packages that build a result; the names below are the
# contract with the packages that report one, and they are the column names a
# tidier uses. A fitting package's `tidy()` method is `as_tibble()` over this
# table and nothing else, so what that method returns is settled here rather than
# restated in every package that has one.
#
# The interval is the one part of the table this method computes rather than
# reads. At the level the frame stores, the stored bounds come back as they
# stand: they need not be the normal pair at all, a bootstrap or profile interval
# being asymmetric about the estimate, and even a normal one rounded on its way
# into the frame is not the number recomputing gives. At any other level the
# normal approximation is built from the estimate and its standard error.

# The bounds the method builds at a level the frame does not store: one half
# width from the normal approximation, added and subtracted. `qnorm()` is not
# exactly antisymmetric, so taking the lower bound from the lower tail instead
# would put the two a little apart from each other.
normal_bounds <- function(estimates, level) {
  half_width <- stats::qnorm(1 - (1 - level) / 2) * estimates$std.err
  list(
    lower = estimates$estimate - half_width,
    upper = estimates$estimate + half_width
  )
}

# A binary-exposure frame whose rows do not share one confidence level. A frame
# like this is what tells a rule reading the stored level row by row from one
# reading it as a property of the frame, and the two disagree about the rows
# whose stored level is the one asked for.
mixed_level_estimates <- function() {
  estimates <- binary_estimates()
  estimates$conf.level <- c(0.95, 0.90, 0.95)
  estimates
}

# An estimates frame whose `$` refuses to answer for a column it does not
# carry, which is how a tibble behaves and how a plain data frame does not: that
# one answers `NULL` and says nothing. A frame of this class is therefore what
# tells a read by exact name from one that falls back on `$`. A fitting package
# is free to store its estimates in a tibble, and the optional columns of the
# contract are optional, so a frame without one of them is a frame to build the
# bounds for rather than one to warn about.
strict_estimates <- function(estimates) {
  structure(estimates, class = c("cg_strict_df", "data.frame"))
}

# The method that class carries, written the way tibble writes it. It is
# registered by the test that needs it and taken back out when that test
# returns, since a `$` method for a class no other test builds would otherwise
# sit in base's method table for the rest of the session.
strict_dollar <- function(x, name) {
  if (!name %in% names(x)) {
    warning("Unknown or uninitialised column: `", name, "`.")
    return(NULL)
  }
  .subset2(x, name)
}

# A binary-exposure frame whose ratios are already on the natural scale, which is
# what separates matching the `log(rr)` and `log(or)` labels exactly from
# matching every label holding `rr` or `or` somewhere. Only the labels are
# changed: what the numbers under them mean is beside the point for a test about
# which rows are picked out.
exponentiated_estimates <- function() {
  estimates <- binary_estimates()
  estimates$effect <- c("rd", "rr", "or")
  estimates
}

# The covariance of the binary fixture's three effects, in the shape a method
# attaches it: a square matrix labeled on both margins by effect label, with
# off-diagonal entries, since effects computed from the same weighted means are
# correlated.
binary_vcov <- function() {
  labels <- binary_estimates()$effect
  matrix(
    c(
      0.008542,
      0.022753,
      0.034812,
      0.022753,
      0.074813,
      0.113106,
      0.034812,
      0.113106,
      0.175277
    ),
    nrow = 3,
    dimnames = list(labels, labels)
  )
}

# An estimates frame carrying the covariance a method attaches to it.
with_vcov <- function(estimates, covariance = binary_vcov()) {
  attr(estimates, "ipw_vcov") <- covariance
  estimates
}

test_that("as.data.frame() renames the estimates into the tidier columns", {
  estimates <- binary_estimates()
  res <- ipw_result(estimates)

  df <- as.data.frame(res)

  expect_s3_class(df, "data.frame", exact = TRUE)
  expect_identical(
    names(df),
    c("term", "estimate", "std.error", "statistic", "p.value")
  )

  # The label of a row is its term, and the label is what the frame's `effect`
  # column holds. The contrast a categorical result reports is a column of its
  # own rather than part of this one.
  expect_type(df$term, "character")
  expect_identical(df$term, c("rd", "log(rr)", "log(or)"))

  # Renamed and selected, not recomputed. The statistic is the frame's `z` and
  # the p-value is the frame's own, so a result reporting a statistic that is
  # not the estimate over its standard error still reports that statistic here.
  expect_identical(df$estimate, estimates$estimate)
  expect_identical(df$std.error, estimates$std.err)
  expect_identical(df$statistic, estimates$z)
  expect_identical(df$p.value, estimates$p.value)

  # The storage names are gone rather than kept alongside. A table carrying both
  # spellings of one quantity would let a caller read the same column twice
  # under two names and would not stack with a tidier's output.
  expect_false(
    any(
      c("effect", "std.err", "z", "ci.lower", "ci.upper", "conf.level") %in%
        names(df)
    )
  )
})

test_that("as.data.frame() puts contrast after term for a categorical result", {
  # A categorical exposure reports each effect measure once per contrast, so the
  # term alone names several rows the same thing. The column naming the contrast
  # follows the term it qualifies rather than sitting among the numbers, and it
  # is the only column that names it: a table carrying two spellings of one
  # quantity would let a caller read the same column twice under two names.
  estimates <- contrast_estimates()
  res <- ipw_result(estimates)

  df <- as.data.frame(res)

  expect_identical(
    names(df),
    c("term", "contrast", "estimate", "std.error", "statistic", "p.value")
  )
  expect_identical(names(df)[1:2], c("term", "contrast"))
  expect_false("comparison" %in% names(df))

  expect_identical(df$term, rep(c("rd", "log(rr)", "log(or)"), times = 2))
  expect_identical(df$contrast, estimates$contrast)
  expect_identical(df$estimate, estimates$estimate)
  expect_identical(df$std.error, estimates$std.err)
})

test_that("as.data.frame() omits contrast when the result reports none", {
  # A binary or continuous exposure has one contrast, so there is nothing for a
  # contrast column to say. It is absent rather than present and constant: a
  # column of one repeated value would stack with a categorical result's table
  # and read as a contrast that was named.
  df <- as.data.frame(ipw_result(continuous_estimates()))

  expect_identical(
    names(df),
    c("term", "estimate", "std.error", "statistic", "p.value")
  )
  expect_identical(nrow(df), 1L)
  expect_identical(df$term, "diff")
  expect_identical(df$estimate, continuous_estimates()$estimate)
})

test_that("as.data.frame() reports no interval and no level by default", {
  # The bounds are opt-in, and the level is an argument rather than a column.
  # A `conf.level` column would repeat one number down every row and would be
  # read as a column of the table rather than as the level the two bounds beside
  # it were built at.
  df <- as.data.frame(ipw_result(binary_estimates()))

  expect_false(any(c("conf.low", "conf.high", "conf.level") %in% names(df)))
})

test_that("as.data.frame(conf.int = TRUE) appends the bounds last", {
  estimates <- binary_estimates()
  res <- ipw_result(estimates)

  df <- as.data.frame(res, conf.int = TRUE)

  expect_identical(
    names(df),
    c(
      "term",
      "estimate",
      "std.error",
      "statistic",
      "p.value",
      "conf.low",
      "conf.high"
    )
  )

  # The level the bounds were built at is not a column of the table.
  expect_false("conf.level" %in% names(df))
})

test_that("as.data.frame(conf.int = TRUE) keeps contrast after term", {
  # The bounds go on the end, so the categorical table adds them after the same
  # six columns it already had and leaves the contrast where it was.
  estimates <- contrast_estimates()

  df <- as.data.frame(ipw_result(estimates), conf.int = TRUE)

  expect_identical(
    names(df),
    c(
      "term",
      "contrast",
      "estimate",
      "std.error",
      "statistic",
      "p.value",
      "conf.low",
      "conf.high"
    )
  )
  expect_identical(df$contrast, estimates$contrast)
  expect_false("comparison" %in% names(df))
})

test_that("as.data.frame(conf.int = TRUE) returns the stored bounds", {
  # At the level the frame stores, the frame's own bounds come back. They need
  # not be the normal pair, and the fixture is discriminating on that point: its
  # bounds are rounded to six places, so recomputing them from the estimate and
  # the standard error gives numbers that agree to the eye and differ in the
  # digits an assertion reads.
  estimates <- binary_estimates()
  res <- ipw_result(estimates)

  df <- as.data.frame(res, conf.int = TRUE, conf.level = 0.95)

  expect_identical(df$conf.low, estimates$ci.lower)
  expect_identical(df$conf.high, estimates$ci.upper)

  recomputed <- normal_bounds(estimates, 0.95)
  expect_false(any(df$conf.low == recomputed$lower))
  expect_false(any(df$conf.high == recomputed$upper))
})

test_that("as.data.frame(conf.int = TRUE) recomputes at another level", {
  # A level the frame does not store has no bounds to return, so the normal
  # approximation is built from the estimate and its standard error.
  estimates <- binary_estimates()
  res <- ipw_result(estimates)

  df <- as.data.frame(res, conf.int = TRUE, conf.level = 0.9)

  expected <- normal_bounds(estimates, 0.9)
  expect_identical(df$conf.low, expected$lower)
  expect_identical(df$conf.high, expected$upper)

  # The stored bounds describe the level the frame stores, and reporting them
  # under another one would label a 95% interval as a 90% one.
  expect_false(any(df$conf.low == estimates$ci.lower))
  expect_false(any(df$conf.high == estimates$ci.upper))

  # The rest of the table is what it is without an interval, so asking for one
  # changes nothing but the two columns it adds.
  expect_identical(
    df[names(as.data.frame(res))],
    as.data.frame(res)
  )
})

test_that("as.data.frame(conf.int = TRUE) recomputes every row when the stored levels differ", {
  # The stored level is a property of the frame rather than of a row: the bounds
  # come back as they stand only when every row was reported at the level asked
  # for. A frame whose rows disagree has no one level to return bounds for, and
  # a table mixing stored bounds with recomputed ones would report two intervals
  # under one column heading.
  estimates <- mixed_level_estimates()
  res <- ipw_result(estimates)

  df <- as.data.frame(res, conf.int = TRUE, conf.level = 0.95)

  expected <- normal_bounds(estimates, 0.95)
  expect_identical(df$conf.low, expected$lower)
  expect_identical(df$conf.high, expected$upper)

  # The two rows whose stored level is the one asked for are recomputed with the
  # rest, which is what makes this a claim about the frame and not about a row.
  expect_false(any(df$conf.low[c(1, 3)] == estimates$ci.lower[c(1, 3)]))
})

test_that("as.data.frame(conf.int = TRUE) recomputes when the frame stores no level", {
  # A frame with no `conf.level` column says nothing about what its bounds
  # describe, so there is no level for the stored pair to be returned at and the
  # normal approximation is built for whatever was asked for.
  estimates <- binary_estimates()
  estimates$conf.level <- NULL
  res <- ipw_result(estimates)

  df <- as.data.frame(res, conf.int = TRUE, conf.level = 0.95)

  expected <- normal_bounds(estimates, 0.95)
  expect_identical(df$conf.low, expected$lower)
  expect_identical(df$conf.high, expected$upper)
})

test_that("as.data.frame(conf.int = TRUE) reads the stored level by exact name", {
  # The `conf.level` column is optional, and a frame without it is read as
  # saying nothing about what its bounds describe. Reading it with `$` reads it
  # inexactly: a plain data frame answers `NULL`, but a frame whose `$` is
  # stricter, as a tibble's is, warns instead, and the caller is warned about a
  # column the contract never required. An exact read asks the frame for the
  # column it has rather than for one it might have.
  local_s3_method("$", "cg_strict_df", strict_dollar)

  estimates <- binary_estimates()
  estimates$conf.level <- NULL
  res <- ipw_result(strict_estimates(estimates))

  expect_no_warning(df <- as.data.frame(res, conf.int = TRUE))

  expected <- normal_bounds(estimates, 0.95)
  expect_identical(df$conf.low, expected$lower)
  expect_identical(df$conf.high, expected$upper)
})

test_that("as.data.frame(exponentiate = TRUE) moves only the ratio rows", {
  estimates <- binary_estimates()
  res <- ipw_result(estimates)

  df <- as.data.frame(res, exponentiate = TRUE)

  # The two log rows move to the natural scale and their terms move with them,
  # since the label names the scale. The risk difference was never on the log
  # scale, so it is untouched.
  expect_identical(df$term, c("rd", "rr", "or"))
  expect_identical(
    df$estimate,
    c(estimates$estimate[1], exp(estimates$estimate[2:3]))
  )

  # Inference stays on the log scale, where it is done. Exponentiating a
  # standard error would state a quantity nobody asked for, and the statistic
  # and the p-value describe the log scale estimate.
  expect_identical(df$std.error, estimates$std.err)
  expect_identical(df$statistic, estimates$z)
  expect_identical(df$p.value, estimates$p.value)

  # The columns are the ones the table always has: exponentiating changes what
  # the numbers mean and not which columns report them.
  expect_identical(names(df), names(as.data.frame(res)))
})

test_that("as.data.frame(exponentiate = TRUE) moves the bounds it reports", {
  estimates <- binary_estimates()
  res <- ipw_result(estimates)

  stored <- as.data.frame(res, conf.int = TRUE, exponentiate = TRUE)

  expect_identical(
    stored$conf.low,
    c(estimates$ci.lower[1], exp(estimates$ci.lower[2:3]))
  )
  expect_identical(
    stored$conf.high,
    c(estimates$ci.upper[1], exp(estimates$ci.upper[2:3]))
  )

  # The interval is settled before the scale is: the bounds a level the frame
  # does not store gets are built on the log scale, where the standard error
  # lives, and exponentiated afterwards. Building them from the exponentiated
  # estimate instead would add a half width on the log scale to a number on the
  # natural one.
  recomputed <- as.data.frame(
    res,
    conf.int = TRUE,
    conf.level = 0.9,
    exponentiate = TRUE
  )
  expected <- normal_bounds(estimates, 0.9)

  expect_identical(
    recomputed$conf.low,
    c(expected$lower[1], exp(expected$lower[2:3]))
  )
  expect_identical(
    recomputed$conf.high,
    c(expected$upper[1], exp(expected$upper[2:3]))
  )
})

test_that("as.data.frame(exponentiate = TRUE) keeps every contrast label", {
  estimates <- contrast_estimates()
  res <- ipw_result(estimates)

  df <- as.data.frame(res, conf.int = TRUE, exponentiate = TRUE)

  expect_identical(df$term, rep(c("rd", "rr", "or"), times = 2))

  # The contrast labels identify the contrast, not the scale, so they survive
  # untouched and stay in place after the term while the two ratio rows move.
  expect_identical(df$contrast, estimates$contrast)
  expect_identical(names(df)[1:2], c("term", "contrast"))

  ratios <- df$term %in% c("rr", "or")
  expect_identical(df$estimate[ratios], exp(estimates$estimate[ratios]))
  expect_identical(df$conf.low[ratios], exp(estimates$ci.lower[ratios]))
  expect_identical(df$conf.high[ratios], exp(estimates$ci.upper[ratios]))
  expect_identical(df$std.error, estimates$std.err)
})

test_that("as.data.frame(exponentiate = TRUE) matches the log labels exactly", {
  # The rows to move are the ones labeled `log(rr)` and `log(or)`, not every
  # row whose label happens to contain `rr` or `or`. A frame whose ratios are
  # already on the natural scale is the fixture that separates the two: its
  # labels are `rr` and `or`, so a substring match would exponentiate it a
  # second time while an equality match leaves it alone.
  res <- ipw_result(exponentiated_estimates())

  df <- as.data.frame(res, conf.int = TRUE, exponentiate = TRUE)

  expect_identical(df$term, c("rd", "rr", "or"))
  expect_identical(df, as.data.frame(res, conf.int = TRUE))
})

test_that("as.data.frame(exponentiate = TRUE) is a no-op with no ratio rows", {
  # A continuous outcome reports a difference in means and nothing else, so
  # asking for the natural scale has to leave the table alone rather than error
  # on the absent rows.
  res <- ipw_result(continuous_estimates())

  df <- as.data.frame(res, conf.int = TRUE, exponentiate = TRUE)

  expect_identical(df$term, "diff")
  expect_identical(df, as.data.frame(res, conf.int = TRUE))
})

test_that("as.data.frame() carries the covariance the result stores", {
  # The covariance belongs to the estimates rather than to a column of them, so
  # it travels on the table as the attribute the `new_ipw()` contract names it
  # under. A caller who reads the table and then asks it for the covariance of
  # the rows it holds gets the matrix the fitting package attached.
  covariance <- binary_vcov()
  estimates <- with_vcov(binary_estimates(), covariance)
  res <- ipw_result(estimates)

  df <- as.data.frame(res)

  expect_identical(
    names(df),
    c("term", "estimate", "std.error", "statistic", "p.value")
  )
  expect_identical(attr(df, "ipw_vcov", exact = TRUE), covariance)

  # Asking for the interval adds two columns and says nothing about the
  # covariance of the rows.
  expect_identical(
    attr(as.data.frame(res, conf.int = TRUE), "ipw_vcov", exact = TRUE),
    covariance
  )

  # Including at a level the frame does not store, where the bounds are built
  # here rather than read off. Recomputing an interval says nothing about the
  # covariance of the rows either: the estimates are the ones the result holds
  # whichever level the bounds beside them report.
  expect_identical(
    attr(
      as.data.frame(res, conf.int = TRUE, conf.level = 0.9),
      "ipw_vcov",
      exact = TRUE
    ),
    covariance
  )

  # A result whose method attached none reports none rather than a matrix built
  # from the standard errors, which would report the effects as uncorrelated.
  expect_null(attr(as.data.frame(ipw_result(binary_estimates())), "ipw_vcov"))
})

test_that("as.data.frame(exponentiate = TRUE) drops the covariance", {
  # The covariance describes the estimates on the scale they were estimated on.
  # Exponentiating two of the rows leaves it describing neither the table it is
  # attached to nor anything else, and a caller has no way to tell such a matrix
  # from one that still matches. There is no correct matrix to put in its place
  # either, since the delta method answer is not what the fitting package
  # computed, so it is dropped.
  covariance <- binary_vcov()
  res <- ipw_result(with_vcov(binary_estimates(), covariance))

  expect_null(attr(as.data.frame(res, exponentiate = TRUE), "ipw_vcov"))
  expect_null(
    attr(
      as.data.frame(res, conf.int = TRUE, exponentiate = TRUE),
      "ipw_vcov"
    )
  )

  # The result is the caller's own and reading a table off it does not change
  # it, whichever scale the table was asked for.
  expect_identical(attr(res$estimates, "ipw_vcov", exact = TRUE), covariance)
})

test_that("as.data.frame() returns the same table for a result with no mode", {
  # A result stored before the field existed carries six fields. It reads as
  # marginal, and the marginal table is the estimates it holds, so it is the
  # eight-field result's table exactly rather than a third thing.
  legacy <- legacy_result()

  expect_length(legacy, 6L)
  expect_null(legacy$effects)
  expect_null(legacy$readings)

  marginal <- ipw_result(binary_estimates())

  expect_identical(as.data.frame(legacy), as.data.frame(marginal))
  expect_identical(
    as.data.frame(legacy, conf.int = TRUE, conf.level = 0.9),
    as.data.frame(marginal, conf.int = TRUE, conf.level = 0.9)
  )
  expect_identical(
    as.data.frame(legacy, conf.int = TRUE, exponentiate = TRUE),
    as.data.frame(marginal, conf.int = TRUE, exponentiate = TRUE)
  )
})

test_that("as.data.frame() reports either reading of a result with no mode", {
  # The older result records no set of readings either, and it reads as
  # supporting both, so naming the conditional reading reports the outcome
  # model's coefficients rather than being refused. The table is the one the
  # same models give from a result that records the mode, so what the argument
  # reports does not depend on the vintage of the result it was asked of.
  fields <- unclass(conditional_result())
  fields$effects <- NULL
  fields$readings <- NULL
  legacy <- structure(fields, class = "ipw")

  expect_length(legacy, 6L)
  expect_null(legacy$effects)
  expect_null(legacy$readings)

  expect_identical(
    as.data.frame(legacy, effects = "conditional"),
    as.data.frame(conditional_result())
  )
  expect_identical(
    as.data.frame(legacy, effects = "marginal"),
    as.data.frame(legacy)
  )
})

test_that("as.data.frame() sets the row names from row.names", {
  res <- ipw_result(binary_estimates())

  df <- as.data.frame(res, row.names = c("first", "second", "third"))

  expect_identical(rownames(df), c("first", "second", "third"))
  expect_identical(
    df[names(as.data.frame(res))],
    `rownames<-`(as.data.frame(res), c("first", "second", "third"))
  )
})

test_that("as.data.frame() reads a length-one row.names as a row name", {
  # `row.names` names the rows of the returned table. Handing it to
  # `data.frame()` gives a length-one value a second meaning: base R reads it as
  # the name or position of a column to take the row names from, and drops that
  # column on the way. A caller who names one row of a three-row table has
  # written a length mismatch, and is told so, rather than getting a table with
  # a column missing and the terms in the row names.
  res <- ipw_result(binary_estimates())

  expect_error(as.data.frame(res, row.names = "term"), regexp = "row.names")
  expect_error(as.data.frame(res, row.names = 1), regexp = "row.names")

  # One name for one row is the case where the two readings differ in what they
  # produce rather than in whether they refuse: the name belongs to the row, and
  # the column it happens to spell stays in the table.
  one <- as.data.frame(ipw_result(continuous_estimates()), row.names = "term")

  expect_identical(rownames(one), "term")
  expect_identical(one$term, "diff")
})

test_that("as.data.frame() takes row.names and optional positionally", {
  # The generic in \pkg{base} takes `row.names` and `optional` in that order
  # before its dots, and this method matches it, so a positional call written
  # against the generic means here what it means there. The three arguments this
  # method adds sit after the dots and are named at every call site, which is
  # what keeps a second positional argument from being read as one of them.
  res <- ipw_result(binary_estimates())

  expect_identical(
    as.data.frame(res, c("first", "second", "third")),
    as.data.frame(res, row.names = c("first", "second", "third"))
  )

  # Every column this method builds is named, so there is nothing for `optional`
  # to make optional. It is accepted for the generic's sake and changes nothing.
  expect_identical(as.data.frame(res, NULL, TRUE), as.data.frame(res))
  expect_identical(
    as.data.frame(res, optional = TRUE, conf.int = TRUE),
    as.data.frame(res, conf.int = TRUE)
  )

  # Partial matching reaches only the arguments before the dots, so an
  # abbreviation of one that sits after them is collected by the dots rather
  # than being matched. `exponentiate` sat before the dots in 0.1.0, where
  # `expon = TRUE` meant `exponentiate = TRUE`, so the abbreviation is refused
  # rather than ignored: ignoring it would return the log-scale table the call
  # asked to leave.
  expect_error(
    as.data.frame(res, expon = TRUE),
    class = "causalgenerics_invalid_argument_..."
  )
})

test_that("as.data.frame() ignores further arguments", {
  # The dots are the generic's, and this method reads nothing out of them. An
  # argument it does not know is neither an error nor a column of the table.
  res <- ipw_result(binary_estimates())

  expect_identical(
    as.data.frame(res, cg_unused = "ignored"),
    as.data.frame(res)
  )
})

test_that("as.data.frame() refuses an unnamed argument in its dots", {
  # `exponentiate` was the fourth positional argument of this method in 0.1.0
  # and now sits after the dots with the other arguments this method adds, so a
  # call written against the old signature passes its flag into the dots. Read
  # as an unused extra, it would return the log-scale table the caller asked to
  # leave, with nothing to say so. Nothing in base R passes an unnamed extra
  # to an `as.data.frame()` method, so an unnamed argument there is always a
  # positional call to one of the arguments after the dots.
  res <- ipw_result(binary_estimates())

  expect_error(
    as.data.frame(res, NULL, FALSE, TRUE),
    class = "causalgenerics_invalid_argument_..."
  )
  expect_error(
    as.data.frame(res, NULL, FALSE, TRUE),
    class = "causalgenerics_invalid_argument"
  )
  expect_error(
    as.data.frame(res, NULL, FALSE, TRUE, cg_unused = 1, 0.9),
    class = "causalgenerics_invalid_argument"
  )
  expect_snapshot(error = TRUE, as.data.frame(res, NULL, FALSE, TRUE))

  # The refusal names the call it is given, as every other check here does.
  entry <- quote(tidy(result, TRUE))
  expect_identical(
    conditionCall(tryCatch(
      as.data.frame(res, NULL, FALSE, TRUE, call = entry),
      error = identity
    )),
    entry
  )
})

test_that("as.data.frame() refuses an abbreviation of an argument after its dots", {
  # Every prefix of an argument after the dots is refused, including one such
  # as `conf` that would abbreviate two of them, since the method matches none
  # of them partially and a caller who wrote one meant one of them. The
  # single letters `c` and `e` are the shortest prefixes, and `effect` is one
  # character short of `effects`, so the two ends of the prefix rule are pinned
  # as well as its middle.
  res <- ipw_result(binary_estimates())

  for (abbreviation in c(
    "exp",
    "conf",
    "eff",
    "conf.l",
    "ca",
    "c",
    "e",
    "effect"
  )) {
    args <- stats::setNames(list(TRUE), abbreviation)
    expect_error(
      do.call(as.data.frame, c(list(res), args)),
      class = "causalgenerics_invalid_argument_..."
    )
    expect_error(
      do.call(as.data.frame, c(list(res), args)),
      class = "causalgenerics_invalid_argument"
    )
  }
  expect_snapshot(error = TRUE, as.data.frame(res, exp = TRUE))
  expect_snapshot(error = TRUE, as.data.frame(res, conf = 0.9))

  # A named extra that abbreviates nothing after the dots is the generic's, and
  # stays accepted.
  expect_identical(
    as.data.frame(res, stringsAsFactors = FALSE, check.names = TRUE),
    as.data.frame(res)
  )
})

test_that("as.data.frame() reads its dots without evaluating them", {
  # The dots are checked by name, so an extra the method ignores is never
  # evaluated, and an empty trailing argument is refused as an unnamed one
  # rather than failing in base R with an unclassed error.
  res <- ipw_result(binary_estimates())

  expect_identical(
    as.data.frame(res, cg_unused = stop("evaluated")),
    as.data.frame(res)
  )
  expect_error(
    # jarl-ignore missing_argument: the empty trailing argument is under test
    as.data.frame(res, NULL, FALSE, ),
    class = "causalgenerics_invalid_argument_..."
  )
})

test_that("as.data.frame() accepts named extras and the base R routes", {
  # Named extras are the generic's, and base R passes one of them through the
  # dots: the character branch of `data.frame()` and `rbind.data.frame()` add
  # `stringsAsFactors`. `data.frame()` also calls a method with
  # `optional = TRUE`, which matches the formal before the dots.
  res <- ipw_result(binary_estimates())

  expect_identical(
    as.data.frame(res, stringsAsFactors = FALSE),
    as.data.frame(res)
  )
  table <- as.data.frame(res)
  attr(table, "ipw_vcov") <- NULL
  expect_identical(data.frame(res), table)
})

test_that("as.data.frame() refuses a conf.level that is not a probability", {
  res <- ipw_result(binary_estimates())

  expect_error(
    as.data.frame(res, conf.int = TRUE, conf.level = 1),
    class = "causalgenerics_invalid_argument_conf.level"
  )
  expect_error(
    as.data.frame(res, conf.int = TRUE, conf.level = 1),
    class = "causalgenerics_invalid_argument"
  )

  # The bounds of the open interval are refused along with everything outside
  # it: an interval at level 0 or 1 is not one the normal approximation gives a
  # finite pair of numbers for.
  expect_error(
    as.data.frame(res, conf.int = TRUE, conf.level = 0),
    class = "causalgenerics_invalid_argument_conf.level"
  )
  expect_error(
    as.data.frame(res, conf.int = TRUE, conf.level = -0.1),
    class = "causalgenerics_invalid_argument_conf.level"
  )
  expect_error(
    as.data.frame(res, conf.int = TRUE, conf.level = 95),
    class = "causalgenerics_invalid_argument_conf.level"
  )

  # A missing level names no interval, and a vector of levels names several
  # where the table reports one.
  expect_error(
    as.data.frame(res, conf.int = TRUE, conf.level = NA_real_),
    class = "causalgenerics_invalid_argument_conf.level"
  )
  expect_error(
    as.data.frame(res, conf.int = TRUE, conf.level = c(0.9, 0.95)),
    class = "causalgenerics_invalid_argument_conf.level"
  )
  expect_error(
    as.data.frame(res, conf.int = TRUE, conf.level = numeric()),
    class = "causalgenerics_invalid_argument_conf.level"
  )
  expect_error(
    as.data.frame(res, conf.int = TRUE, conf.level = NULL),
    class = "causalgenerics_invalid_argument_conf.level"
  )

  # A level is a number. A string that reads as one is not, and neither is the
  # logical a comparison would produce.
  expect_error(
    as.data.frame(res, conf.int = TRUE, conf.level = "0.95"),
    class = "causalgenerics_invalid_argument_conf.level"
  )
  expect_error(
    as.data.frame(res, conf.int = TRUE, conf.level = TRUE),
    class = "causalgenerics_invalid_argument_conf.level"
  )
})

test_that("as.data.frame() checks conf.level with no interval asked for", {
  # The argument means the same thing whether or not the bounds are reported,
  # and a call that names a level the method cannot build an interval at has
  # said something wrong. Checking only on the branch that reads it would accept
  # the call now and refuse the same value the moment `conf.int` was turned on.
  res <- ipw_result(binary_estimates())

  expect_error(
    as.data.frame(res, conf.level = 95),
    class = "causalgenerics_invalid_argument_conf.level"
  )
  expect_error(
    as.data.frame(res, conf.int = FALSE, conf.level = NA_real_),
    class = "causalgenerics_invalid_argument_conf.level"
  )
})

test_that("as.data.frame() refuses a conf.int that is not a flag", {
  res <- ipw_result(binary_estimates())

  expect_error(
    as.data.frame(res, conf.int = NA),
    class = "causalgenerics_invalid_argument_conf.int"
  )
  expect_error(
    as.data.frame(res, conf.int = NA),
    class = "causalgenerics_invalid_argument"
  )
  expect_error(
    as.data.frame(res, conf.int = c(TRUE, FALSE)),
    class = "causalgenerics_invalid_argument_conf.int"
  )
  expect_error(
    as.data.frame(res, conf.int = logical()),
    class = "causalgenerics_invalid_argument_conf.int"
  )
  expect_error(
    as.data.frame(res, conf.int = NULL),
    class = "causalgenerics_invalid_argument_conf.int"
  )

  # A number and a string are not flags. Both would take the true branch of a
  # bare `if`, so a method that did not check them would report an interval for
  # `conf.int = "no"`.
  expect_error(
    as.data.frame(res, conf.int = 1),
    class = "causalgenerics_invalid_argument_conf.int"
  )
  expect_error(
    as.data.frame(res, conf.int = "TRUE"),
    class = "causalgenerics_invalid_argument_conf.int"
  )
})

test_that("as.data.frame() refuses an exponentiate that is not a flag", {
  res <- ipw_result(binary_estimates())

  expect_error(
    as.data.frame(res, exponentiate = NA),
    class = "causalgenerics_invalid_argument_exponentiate"
  )
  expect_error(
    as.data.frame(res, exponentiate = NA),
    class = "causalgenerics_invalid_argument"
  )
  expect_error(
    as.data.frame(res, exponentiate = c(TRUE, TRUE)),
    class = "causalgenerics_invalid_argument_exponentiate"
  )
  expect_error(
    as.data.frame(res, exponentiate = NULL),
    class = "causalgenerics_invalid_argument_exponentiate"
  )
  expect_error(
    as.data.frame(res, exponentiate = 1),
    class = "causalgenerics_invalid_argument_exponentiate"
  )
  expect_error(
    as.data.frame(res, exponentiate = "yes"),
    class = "causalgenerics_invalid_argument_exponentiate"
  )
})

test_that("the as.data.frame() argument errors state the contract", {
  # One value per argument. The message names the argument and the contract it
  # broke rather than the value that broke it, so a second value of the same
  # argument would record the same sentence again.
  #
  # Each value below is one the method reports on rather than one base R trips
  # over on its way past. A logical argument that reaches an `if` unchecked
  # errors from the `if` itself, and a snapshot of that message would record the
  # absence of the check as though it were the check.
  res <- ipw_result(binary_estimates())

  expect_snapshot(error = TRUE, as.data.frame(res, conf.level = 95))
  expect_snapshot(error = TRUE, as.data.frame(res, conf.int = NA))
  expect_snapshot(error = TRUE, as.data.frame(res, exponentiate = 1))
})

test_that("as.data.frame() reports its refusals against the call it is given", {
  # A tidier in a fitting package delegates its table to this method, so the
  # call a user wrote is the tidier's and the call the refusals name is this
  # one, which is an internal step the user never typed. The call travels as an
  # argument, the way it already does into `conditional_data_frame()`, so a
  # delegating caller says which call to report against and every validator on
  # the way reports against that one.
  res <- ipw_result(binary_estimates())
  entry <- quote(tidy(result, conf.level = 95))
  refusal_call <- function(expr) {
    conditionCall(tryCatch(expr, error = identity))
  }

  expect_identical(
    refusal_call(as.data.frame(res, conf.level = 95, call = entry)),
    entry
  )
  expect_identical(
    refusal_call(as.data.frame(res, conf.int = NA, call = entry)),
    entry
  )
  expect_identical(
    refusal_call(as.data.frame(res, exponentiate = 1, call = entry)),
    entry
  )
  expect_identical(
    refusal_call(as.data.frame(res, effects = "both", call = entry)),
    entry
  )

  # A caller who supplies no call is reported against the method's own, which is
  # what a direct call has always named and what the snapshots above record.
  expect_identical(
    refusal_call(as.data.frame(res, conf.level = 95))[[1L]],
    quote(as.data.frame.ipw)
  )
})

# ---- as.data.frame.ipw() and the reading it presents -------------------------

# The table is a reading of the result rather than a copy of one component of
# it, so it presents the reading the result records and takes an `effects`
# argument naming one for a single call, the way `coef()`, `vcov()`, and
# `confint()` do. The marginal reading is the table every assertion in the
# section above is written against, and it is unchanged: a result that records
# it reports exactly what it reported before the argument existed.
#
# The conditional reading is the outcome model's coefficient surface, keyed by
# coefficient name, with the standard errors implied by the corrected block a
# fitting package attached with `new_ipw_model()`. It carries neither a
# `contrast` column nor a `group` one: those name the rows of the effects table,
# and a coefficient is named by itself. The shape is the one
# `as.data.frame.ipw_pooled()` reports for the same reading, without the `df`
# column that a pooled result has and an unpooled one does not, so a caller who
# pools a set of results reads the same table under the same headings.

# The corrected block the conditional fixtures carry, rebuilt here so that the
# expected standard errors are written from the block rather than read back off
# the object under test.
conditional_block <- function() {
  corrected_outcome_vcov(conditional_models()$outcome_mod)
}

# A conditional result whose outcome model was fitted with the identity link.
# Nothing about such a coefficient is on a scale an exponential undoes, and the
# conditional reading has no ratio rows to pick out instead, so the link is what
# settles whether the table can be reported on the exponentiated scale at all.
identity_link_result <- function() {
  dat <- conditional_data()
  mod <- glm(y ~ z, family = gaussian(), data = dat)

  new_ipw(
    estimand = "ate",
    wt_mod = glm(z ~ x, family = binomial(), data = dat),
    outcome_mod = new_ipw_model(mod, corrected_outcome_vcov(mod)),
    estimates = binary_estimates(),
    se_method = "mestimation",
    fit = NULL,
    effects = "conditional"
  )
}

# A result that supports one reading only, which is what a fitting package
# records when the other one has no meaning for the analysis it ran. The outcome
# model carries its corrected block, so the reading is refused for being
# unsupported rather than for the block being absent.
marginal_only_result <- function() {
  mods <- conditional_models()
  outcome_mod <- new_ipw_model(
    mods$outcome_mod,
    corrected_outcome_vcov(mods$outcome_mod)
  )

  new_ipw(
    estimand = "ate",
    wt_mod = mods$wt_mod,
    outcome_mod = outcome_mod,
    estimates = binary_estimates(),
    se_method = "mestimation",
    fit = NULL,
    effects = "marginal",
    readings = "marginal"
  )
}

# A conditional result whose estimates carry the covariance of the effects the
# other reading reports, so that the two blocks a table can travel with are
# both present and a test can say which one it got.
conditional_with_effects_vcov <- function() {
  res <- conditional_result()
  attr(res$estimates, "ipw_vcov") <- binary_vcov()
  res
}

test_that("as.data.frame() takes an effects argument after its named ones", {
  # The argument order is the contract a positional call is written against.
  # `effects` sits after the three arguments this method already had, and `call`
  # after that, so every call written against an earlier signature means here
  # what it meant there. Both are past the dots as well, so neither can be
  # matched by position at all.
  expect_identical(
    names(formals(as.data.frame.ipw)),
    c(
      "x",
      "row.names",
      "optional",
      "...",
      "conf.int",
      "conf.level",
      "exponentiate",
      "effects",
      "call"
    )
  )
})

test_that("as.data.frame() presents the reading the result records", {
  # The mode says which surface the result presents, and the table is a
  # presentation of the result. A conditional result therefore reports its
  # coefficients here rather than the effects the other reading holds.
  marginal <- ipw_result(binary_estimates())
  conditional <- conditional_result()

  expect_identical(
    names(as.data.frame(marginal)),
    c("term", "estimate", "std.error", "statistic", "p.value")
  )
  expect_identical(as.data.frame(marginal)$term, c("rd", "log(rr)", "log(or)"))

  expect_identical(as.data.frame(conditional)$term, c("(Intercept)", "z"))
  expect_false(identical(
    as.data.frame(conditional),
    as.data.frame(marginal)
  ))
})

test_that("as.data.frame() reports the coefficient surface conditionally", {
  res <- conditional_result()
  covariance <- conditional_block()
  estimate <- coef(conditional_models()$outcome_mod)
  std_error <- sqrt(diag(covariance))
  statistic <- estimate / std_error

  df <- as.data.frame(res)

  expect_s3_class(df, "data.frame", exact = TRUE)
  expect_identical(
    names(df),
    c("term", "estimate", "std.error", "statistic", "p.value")
  )

  # The term is the coefficient's name. A conditional table names no contrasts
  # and no subgroups: those key the rows of the effects table, and a coefficient
  # is named by itself.
  expect_identical(df$term, c("(Intercept)", "z"))
  expect_false(any(c("contrast", "comparison", "group") %in% names(df)))

  # Every numeric column is unnamed and the row names are the automatic ones,
  # which is what keeps this table the shape the pooled method reports rather
  # than one whose rows are keyed twice over.
  expect_identical(df$estimate, unname(estimate))
  expect_identical(df$std.error, unname(std_error))
  expect_identical(df$statistic, unname(statistic))
  expect_identical(df$p.value, unname(2 * pnorm(-abs(statistic))))
  expect_identical(rownames(df), c("1", "2"))

  # The standard errors are the corrected ones rather than the ones the outcome
  # model computed for itself, which treat the estimated weights as fixed.
  expect_false(identical(
    df$std.error,
    unname(sqrt(diag(vcov(conditional_models()$outcome_mod))))
  ))
})

test_that("as.data.frame() names a reading for one call", {
  # The argument overrides the recorded mode in both directions, and `NULL`
  # declines to override rather than naming a third reading.
  marginal <- as_marginal(conditional_result())
  conditional <- conditional_result()

  expect_identical(
    as.data.frame(marginal, effects = "conditional"),
    as.data.frame(conditional)
  )
  expect_identical(
    as.data.frame(conditional, effects = "marginal"),
    as.data.frame(marginal)
  )

  # The two tables are keyed differently, so the identities above are about the
  # argument rather than about a pair of readings that report the same rows.
  expect_identical(
    as.data.frame(marginal, effects = "conditional")$term,
    c("(Intercept)", "z")
  )
  expect_identical(
    as.data.frame(conditional, effects = "marginal")$term,
    c("rd", "log(rr)", "log(or)")
  )
  expect_identical(
    as.data.frame(conditional, effects = NULL),
    as.data.frame(
      conditional
    )
  )
  expect_identical(
    as.data.frame(marginal, effects = NULL),
    as.data.frame(
      marginal
    )
  )
})

test_that("the marginal table is the one that was there before the reading", {
  # The reading adds a surface; it does not move the one that was already
  # reported. A marginal result and a conditional one asked for the marginal
  # reading both report the effects table, with every argument meaning what it
  # meant before.
  res <- ipw_result(binary_estimates())
  conditional <- conditional_result()

  for (arguments in list(
    list(),
    list(conf.int = TRUE),
    list(conf.int = TRUE, conf.level = 0.9),
    list(conf.int = TRUE, exponentiate = TRUE)
  )) {
    expect_identical(
      do.call(as.data.frame, c(list(res), arguments)),
      do.call(as.data.frame, c(list(res, effects = "marginal"), arguments))
    )
    expect_identical(
      do.call(
        as.data.frame,
        c(list(conditional, effects = "marginal"), arguments)
      ),
      do.call(as.data.frame, c(list(res), arguments))
    )
  }
})

test_that("as.data.frame(conf.int = TRUE) bounds the conditional rows", {
  # The frame's stored bounds belong to the effects the other reading reports,
  # so there is no stored pair to prefer here and every level is the normal
  # approximation built from the coefficient and its corrected standard error.
  # The bounds are appended after the columns the table always carries.
  res <- conditional_result()
  estimate <- unname(coef(conditional_models()$outcome_mod))
  std_error <- unname(sqrt(diag(conditional_block())))

  df <- as.data.frame(res, conf.int = TRUE)

  expect_identical(
    names(df),
    c(
      "term",
      "estimate",
      "std.error",
      "statistic",
      "p.value",
      "conf.low",
      "conf.high"
    )
  )

  half_width <- qnorm(1 - (1 - 0.95) / 2) * std_error
  expect_identical(df$conf.low, estimate - half_width)
  expect_identical(df$conf.high, estimate + half_width)

  # Another level moves the bounds and nothing else.
  wider <- as.data.frame(res, conf.int = TRUE, conf.level = 0.9)
  narrow_width <- qnorm(1 - (1 - 0.9) / 2) * std_error

  expect_identical(wider$conf.low, estimate - narrow_width)
  expect_identical(wider$conf.high, estimate + narrow_width)
  expect_identical(wider$estimate, df$estimate)
})

test_that("as.data.frame() carries the conditional block as the covariance", {
  # The covariance belongs to the estimates the table reports, so the reading
  # decides which block travels on it: the corrected block for the coefficients,
  # and the effects covariance for the effects. The two are different matrices
  # of different sizes, so a table carrying the wrong one is not a table that
  # happens to agree.
  res <- conditional_with_effects_vcov()

  expect_identical(
    attr(as.data.frame(res), "ipw_vcov", exact = TRUE),
    conditional_block()
  )
  expect_identical(
    attr(as.data.frame(res, effects = "marginal"), "ipw_vcov", exact = TRUE),
    binary_vcov()
  )
})

test_that("as.data.frame(exponentiate = TRUE) moves every conditional row", {
  # A conditional table has no rows labeled as ratios to pick out, so the link
  # settles it for the whole table at once, which is what the pooled method does
  # for the same reading. The labels are coefficient names rather than scales,
  # so they stay as they are, and the covariance is dropped because it describes
  # the coefficients on the scale they were estimated on.
  res <- conditional_result()
  estimate <- unname(coef(conditional_models()$outcome_mod))
  std_error <- unname(sqrt(diag(conditional_block())))

  df <- as.data.frame(res, conf.int = TRUE, exponentiate = TRUE)

  expect_identical(df$term, c("(Intercept)", "z"))
  expect_identical(df$estimate, exp(estimate))
  # The inference stays on the log scale, which is where it was done.
  expect_identical(df$std.error, std_error)
  expect_identical(df$statistic, as.data.frame(res)$statistic)
  expect_identical(df$p.value, as.data.frame(res)$p.value)

  half_width <- qnorm(1 - (1 - 0.95) / 2) * std_error
  expect_identical(df$conf.low, exp(estimate - half_width))
  expect_identical(df$conf.high, exp(estimate + half_width))

  expect_null(attr(df, "ipw_vcov", exact = TRUE))
})

test_that("as.data.frame() refuses to exponentiate an unexponentiable link", {
  # An identity link puts the coefficients on no scale an exponential undoes,
  # and there is no subset of rows to move instead, so the call is refused
  # rather than answered in part. It is the refusal the pooled method raises for
  # the same reading, in the same words.
  res <- identity_link_result()

  expect_error(
    as.data.frame(res, exponentiate = TRUE),
    class = "causalgenerics_exponentiate_link"
  )
  expect_error(
    as.data.frame(res, exponentiate = TRUE),
    class = "causalgenerics_invalid_argument_exponentiate"
  )
  expect_error(
    as.data.frame(res, exponentiate = TRUE),
    class = "causalgenerics_invalid_argument"
  )
  expect_snapshot(error = TRUE, as.data.frame(res, exponentiate = TRUE))

  # The marginal reading of the same result picks its rows out by label, so it
  # is unaffected by the link.
  expect_no_error(
    as.data.frame(res, effects = "marginal", exponentiate = TRUE)
  )
})

test_that("as.data.frame() refuses a conditional reading with no block", {
  # The conditional standard errors are the ones the joint estimation implies,
  # and a model a fitting package never wrapped carries none. `print()` reports
  # such a result with a note in place of the errors, because the printed form
  # is the view of whatever a caller is holding; a table has no place to put a
  # note, and a column of the model's own standard errors would be read as the
  # corrected ones.
  res <- conditional_result(wrap = FALSE)

  expect_error(
    as.data.frame(res),
    class = "causalgenerics_no_conditional_vcov"
  )
  expect_error(as.data.frame(res), class = "causalgenerics_no_vcov")
  expect_snapshot(error = TRUE, as.data.frame(res))

  # The marginal reading of the same result is unaffected, so the refusal is
  # about the one request rather than about the result.
  expect_no_error(as.data.frame(res, effects = "marginal"))
})

test_that("as.data.frame() refuses a reading the result does not support", {
  # A result that supports one reading has no table to report for the other, so
  # naming it is refused here the way it is at the accessors. The classes and
  # the fields are the same ones, since a handler cares that the reading is not
  # there rather than which surface asked for it.
  res <- marginal_only_result()

  expect_error(
    as.data.frame(res, effects = "conditional"),
    class = "causalgenerics_unsupported_reading_conditional"
  )
  expect_error(
    as.data.frame(res, effects = "conditional"),
    class = "causalgenerics_unsupported_reading"
  )
  expect_snapshot(error = TRUE, as.data.frame(res, effects = "conditional"))

  cnd <- tryCatch(
    as.data.frame(res, effects = "conditional"),
    error = identity
  )
  expect_identical(cnd$effects, "conditional")
  expect_identical(cnd$readings, "marginal")

  # The reading it does support is reported as it always was.
  expect_identical(
    as.data.frame(res, effects = "marginal"),
    as.data.frame(res)
  )
})

# ---- the contrast column -----------------------------------------------------

# The column a categorical result names its contrasts with is `contrast`, in the
# `estimates` frame the constructor takes and in the tidier-shaped table
# `as.data.frame()` reports. The sections above assert that name one surface at a
# time, beside everything else each surface does. Why it is that name, and the
# two claims about it that belong to no single surface, are here.
#
# Two things downstream read the table by column name and both spell it that way.
# `mice::pool()` groups the rows it pools by a closed whitelist of column names
# that holds `contrast` and not `comparison`, so a table under the other name
# loses the contrast it was keyed by. And \pkg{marginaleffects} names the same
# column `contrast`, so a table under the other name does not stack with one of
# theirs.
#
# The first claim is that the labels the rows carry are not the column. A label
# is `effect` and the contrast pasted together, such as `"rd b vs a"`, and those
# strings are what `print()` writes down the side of its table and what `coef()`,
# `vcov()`, and `confint()` name their results with. The column the labels are
# built from is renamed and the labels themselves are not, so every one of those
# surfaces reads the same before and after. That is the half a rename is most
# likely to break quietly.
#
# The second is that a frame stored under the older name is still read as one
# that names contrasts. The comment further down says what that buys and what it
# does not, and the three tests after it are what hold it.

# The labels the rows of both categorical fixtures carry, since the column name
# is not part of a label. They are written out rather than pasted together: the
# label rule is what these assertions are for, so restating it with the `paste()`
# the implementation uses would assert nothing.
contrast_labels <- function() {
  c(
    "rd b vs a",
    "log(rr) b vs a",
    "log(or) b vs a",
    "rd c vs a",
    "log(rr) c vs a",
    "log(or) c vs a"
  )
}

# The covariance of those six effects, in the shape a method attaches it: a
# square matrix labeled on both margins by effect label, with off-diagonal
# entries, since effects computed from the same weighted means are correlated.
contrast_vcov <- function() {
  std_err <- contrast_estimates()$std.err
  index <- seq_along(std_err)
  covariance <- 0.9^abs(outer(index, index, "-")) * outer(std_err, std_err)
  dimnames(covariance) <- list(contrast_labels(), contrast_labels())
  covariance
}

test_that("the contrast column leaves the effect labels as they were", {
  # Renaming the column renames no row. `"rd b vs a"` is the line `print()`
  # writes, the name `coef()` gives, the dimname `vcov()` carries, and the row
  # `confint()` both labels and matches a character `parm` against, and it was
  # all four of those before the column was renamed as well.
  covariance <- contrast_vcov()
  res <- ipw_result(with_vcov(contrast_estimates(), covariance))

  expect_identical(names(coef(res)), contrast_labels())
  expect_identical(rownames(confint(res)), contrast_labels())
  expect_identical(
    dimnames(vcov(res)),
    list(contrast_labels(), contrast_labels())
  )

  # Asserted against each other as well as against the literal, so that a change
  # reaching one surface and not the rest is caught here rather than by a caller
  # who reads a covariance out by the name `coef()` gave.
  expect_identical(rownames(vcov(res)), names(coef(res)))
  expect_identical(colnames(vcov(res)), names(coef(res)))
  expect_identical(rownames(confint(res)), names(coef(res)))

  # The label selects a row as well as naming one, which is the surface a caller
  # addresses `confint()` through.
  expect_identical(
    rownames(confint(res, parm = "log(or) c vs a")),
    "log(or) c vs a"
  )
})

# A frame stored by an earlier version of a fitting package names the same column
# `comparison`, and results built against that contract are still results a
# caller is holding. The frame is read the way `legacy_result()` above is read:
# the older spelling is an alias for the canonical one rather than a shape the
# result layer has no reading for.
#
# What the alias buys is only on the way in. Every surface on the way out is the
# canonical one whichever name the stored frame used, so a caller cannot tell
# from a table, a label, or a printed row which vintage of frame produced it.
# That is the whole of the guarantee, and each half of it needs its own
# assertion: a frame whose column the reader does not recognize reaches the
# output surfaces as no contrast at all, and the damage is silent rather than
# loud. `as.data.frame()` drops the column, leaving six rows whose terms repeat
# in pairs, which is exactly the shape `mice::pool()` groups across; and the
# labels collapse to three names used twice, which `coef()` and `confint()`
# report as duplicates and which `print()` cannot use as row names at all.
#
# The three tests below are that guarantee, one output surface each. Every one of
# them is built from a frame of the older vintage and asserts the canonical
# answer, so a reader that lost the alias fails them whichever way it lost it.

test_that("as.data.frame() reports a stored comparison column as contrast", {
  # The column name is the caller's contract, and it is the canonical one for a
  # frame of either vintage. A table that reported the stored spelling would
  # hand `mice::pool()` a column outside the whitelist it groups by and would
  # not stack with a table built from a frame that used the other name.
  estimates <- categorical_estimates()
  res <- ipw_result(estimates)

  df <- as.data.frame(res)

  expect_identical(
    names(df),
    c("term", "contrast", "estimate", "std.error", "statistic", "p.value")
  )
  expect_identical(names(df)[1:2], c("term", "contrast"))
  expect_false("comparison" %in% names(df))

  expect_identical(df$contrast, estimates$comparison)
  expect_identical(df$term, rep(c("rd", "log(rr)", "log(or)"), times = 2))

  # The table is the one the canonical frame gives, down to the covariance it
  # carries. Which column name the result was built with is not a fact about the
  # table, so there is nothing in it for a caller to branch on.
  expect_identical(df, as.data.frame(ipw_result(contrast_estimates())))
})

test_that("a stored comparison column keeps the effect labels as they were", {
  # The labels are built from the contrast whatever the column holding it is
  # called, so they are the six full ones rather than three names used twice.
  # Duplicated labels are the failure this guards against: `coef()` would return
  # two elements answering to `"rd"`, and `confint(parm = "rd b vs a")` would
  # refuse a label the result reports.
  covariance <- contrast_vcov()
  res <- ipw_result(with_vcov(categorical_estimates(), covariance))

  expect_identical(names(coef(res)), contrast_labels())
  expect_identical(rownames(confint(res)), contrast_labels())
  expect_identical(
    dimnames(vcov(res)),
    list(contrast_labels(), contrast_labels())
  )

  expect_identical(anyDuplicated(names(coef(res))), 0L)
  expect_identical(rownames(vcov(res)), names(coef(res)))
  expect_identical(rownames(confint(res)), names(coef(res)))
  expect_identical(
    rownames(confint(res, parm = "log(or) c vs a")),
    "log(or) c vs a"
  )
})

test_that("print() keys rows by effect and a stored comparison column", {
  # Row labels are the same six, and both character columns are gone before
  # `printCoefmat()` sees the frame. A reader that did not know the stored
  # spelling would leave that column in the numeric matrix and would have three
  # row names to give six rows, which `printCoefmat()` cannot be handed at all.
  legacy <- ipw_result(categorical_estimates())

  out <- capture.output(print(legacy))

  expect_match(out, "^rd b vs a +0\\.081945 ", all = FALSE)
  expect_match(out, "^log\\(rr\\) b vs a +0\\.168870 ", all = FALSE)
  expect_match(out, "^log\\(or\\) c vs a +0\\.676435 ", all = FALSE)

  expect_false(any(grepl("comparison", out, fixed = TRUE)))
  expect_false(any(grepl("contrast", out, fixed = TRUE)))
  expect_false(any(grepl("effect", out, fixed = TRUE)))

  # The printed form is the canonical frame's line for line. The assertions above
  # say what each row reads; this one says there is nothing anywhere else in the
  # output to tell the two vintages apart.
  canonical <- ipw_result(contrast_estimates())
  expect_identical(out, capture.output(print(canonical)))
})

# A frame carrying both columns is no vintage anything wrote. It is what a caller
# produces by adding the canonical column to a stored frame without taking the
# old one away, and the two can disagree. The canonical name wins, so such a
# frame reports what its `contrast` column says and the stray column reaches no
# surface at all.
#
# Dropping only the column that was read is the failure this guards against, and
# like the others in this section it does not error. The stray one survives into
# the frame `printCoefmat()` formats, where `data.matrix()` factor-codes it into
# the first numeric position, shifting every column along one so that `cs.ind`
# and `tst.ind` name the wrong ones and the standard errors are formatted as a
# test statistic.

test_that("a frame carrying both columns is read under the canonical name", {
  canonical <- contrast_estimates()

  # The stray column holds labels naming no contrast the result has, and sits
  # immediately after the canonical one, which is the position that does the most
  # damage if it survives. A surface reading the wrong column is then caught by
  # what it reports rather than only by the name it reports it under.
  both <- canonical
  both$comparison <- rep(c("x vs y", "z vs y"), each = 3)
  both <- both[append(names(canonical), "comparison", after = 2L)]

  res <- ipw_result(both)
  expected <- ipw_result(canonical)

  df <- as.data.frame(res)

  expect_identical(names(df)[1:2], c("term", "contrast"))
  expect_false("comparison" %in% names(df))
  expect_identical(df$contrast, canonical$contrast)
  expect_identical(df, as.data.frame(expected))

  expect_identical(names(coef(res)), contrast_labels())
  expect_identical(rownames(confint(res)), contrast_labels())

  out <- capture.output(print(res))

  expect_identical(out, capture.output(print(expected)))
  expect_false(any(grepl("x vs y", out, fixed = TRUE)))
})

# ---- the group column --------------------------------------------------------

# A result may report each effect measure once per level of a grouping variable,
# and the column naming that level is `group`. It is the third component of a
# row's identity, after the effect and the column naming the contrast, and it is
# optional in the way the contrast column is: a result that reports one set of
# effects for the whole sample carries no such column, and its rows read exactly
# as they always have.
#
# The values are written as `"var = value"` strings, such as `"sex = 0"`, so that
# a row says which subgroup it describes without the frame carrying the variable
# name in a column of its own. A label is then the three columns pasted together,
# `"rd b vs a sex = 0"`, and those strings are what `print()` writes down the side
# of its table and what `coef()`, `vcov()`, and `confint()` name their results
# with.
#
# Four surfaces read a row's identity, and the group has to reach all four or
# none: `ipw_effect_labels()`, `as.data.frame()`, `print_effect_table()`, and the
# pooling. The first three are here and the fourth is in `test-ipw-pool.R`. The
# damage a missed surface does is silent rather than loud, and it differs by
# surface. A label that leaves the group out names two rows the same thing, which
# `coef()` and `confint()` report as duplicates and which `printCoefmat()` cannot
# be handed as row names at all; and a `group` column left in the numeric matrix
# is factor-coded by `data.matrix()` into a column reading `1.000000` and
# `2.000000` beside the real estimates.

# The labels the rows of each grouped fixture carry, written out rather than
# pasted together. The label rule is what these assertions are for, so restating
# it with the `paste()` the implementation uses would assert nothing.
group_labels <- function() {
  c(
    "rd sex = 0",
    "log(rr) sex = 0",
    "log(or) sex = 0",
    "rd sex = 1",
    "log(rr) sex = 1",
    "log(or) sex = 1"
  )
}

contrast_group_labels <- function() {
  c(
    "rd b vs a sex = 0",
    "log(rr) b vs a sex = 0",
    "rd c vs a sex = 0",
    "log(rr) c vs a sex = 0",
    "rd b vs a sex = 1",
    "log(rr) b vs a sex = 1",
    "rd c vs a sex = 1",
    "log(rr) c vs a sex = 1"
  )
}

# The covariance of a grouped fixture's effects, in the shape a method attaches
# it: a square matrix labeled on both margins by effect label, with off-diagonal
# entries, since effects computed from the same weighted means are correlated.
labeled_vcov <- function(std_err, labels) {
  index <- seq_along(std_err)
  covariance <- 0.9^abs(outer(index, index, "-")) * outer(std_err, std_err)
  dimnames(covariance) <- list(labels, labels)
  covariance
}

test_that("the group completes the label of every row it keys", {
  # The label is the effect and the group together when the frame names no
  # contrasts, and all three columns together when it names both. Nothing else
  # about a label changes: the pieces are joined the way the effect and the
  # contrast already were, and the group comes last because it qualifies the
  # whole contrast rather than one side of it.
  expect_identical(ipw_effect_labels(group_estimates()), group_labels())
  expect_identical(
    ipw_effect_labels(contrast_group_estimates()),
    contrast_group_labels()
  )

  # The labels stay unique, which is the property the surfaces that key rows by
  # them depend on.
  expect_identical(anyDuplicated(ipw_effect_labels(group_estimates())), 0L)
  expect_identical(
    anyDuplicated(ipw_effect_labels(contrast_group_estimates())),
    0L
  )
})

test_that("a frame with no group column labels its rows as it always did", {
  # The backward-compatible half. A frame that names no subgroups is every frame
  # a fitting package writes today, and reading a column that is not there must
  # leave the label the effect, or the effect and the contrast, and nothing else.
  expect_identical(
    ipw_effect_labels(binary_estimates()),
    c("rd", "log(rr)", "log(or)")
  )
  expect_identical(ipw_effect_labels(contrast_estimates()), contrast_labels())
  expect_identical(ipw_effect_labels(continuous_estimates()), "diff")

  # Including a frame stored under the older contrast spelling, which is read as
  # one that names contrasts and as one that names no subgroups.
  expect_identical(
    ipw_effect_labels(categorical_estimates()),
    contrast_labels()
  )
})

test_that("as.data.frame() puts group after the contrast column", {
  # The tidier-shaped table carries the same three identity columns the labels
  # are built from, in the same order: the term, the contrast it qualifies, and
  # the subgroup it was estimated in. The group follows the contrast rather than
  # sitting among the numbers, for the reason the contrast follows the term.
  estimates <- contrast_group_estimates()
  res <- ipw_result(estimates)

  df <- as.data.frame(res)

  expect_identical(
    names(df),
    c(
      "term",
      "contrast",
      "group",
      "estimate",
      "std.error",
      "statistic",
      "p.value"
    )
  )
  expect_identical(names(df)[1:3], c("term", "contrast", "group"))
  expect_identical(df$term, rep(c("rd", "log(rr)"), times = 4))
  expect_identical(df$contrast, estimates$contrast)
  expect_identical(df$group, estimates$group)
  expect_identical(df$estimate, estimates$estimate)
  expect_identical(df$std.error, estimates$std.err)

  # The bounds go on the end, so asking for an interval adds to the table rather
  # than rearranging the columns that name a row.
  expect_identical(
    names(as.data.frame(res, conf.int = TRUE)),
    c(
      "term",
      "contrast",
      "group",
      "estimate",
      "std.error",
      "statistic",
      "p.value",
      "conf.low",
      "conf.high"
    )
  )
})

test_that("as.data.frame() puts group after term when no contrast is named", {
  # A result with one contrast and several subgroups names no contrast column,
  # and the group takes the place after the term that the contrast would have
  # had. The column is absent rather than present and constant, which is the rule
  # the contrast column already follows.
  estimates <- group_estimates()
  res <- ipw_result(estimates)

  df <- as.data.frame(res)

  expect_identical(
    names(df),
    c("term", "group", "estimate", "std.error", "statistic", "p.value")
  )
  expect_false("contrast" %in% names(df))
  expect_identical(df$term, rep(c("rd", "log(rr)", "log(or)"), times = 2))
  expect_identical(df$group, estimates$group)
})

test_that("as.data.frame() omits group when the frame names none", {
  # The backward-compatible half. Every frame a fitting package writes today
  # names no subgroups, and its table is the one it always was: a `group` column
  # of one repeated value would stack with a grouped result's table and read as a
  # subgroup that was named.
  for (estimates in list(
    binary_estimates(),
    contrast_estimates(),
    categorical_estimates(),
    continuous_estimates()
  )) {
    df <- as.data.frame(ipw_result(estimates))
    expect_false("group" %in% names(df))
  }

  expect_identical(
    names(as.data.frame(ipw_result(binary_estimates()))),
    c("term", "estimate", "std.error", "statistic", "p.value")
  )
  expect_identical(
    names(as.data.frame(ipw_result(contrast_estimates()), conf.int = TRUE)),
    c(
      "term",
      "contrast",
      "estimate",
      "std.error",
      "statistic",
      "p.value",
      "conf.low",
      "conf.high"
    )
  )
})

test_that("print() keys rows by the effect and the group together", {
  # The group is an identity column, so it leaves the frame with the effect
  # before `printCoefmat()` sees it and comes back as part of the row label. The
  # failure this guards against does not error: a `group` column left in the
  # numeric matrix is factor-coded by `data.matrix()` into the first numeric
  # position, which shifts every column along one so that `cs.ind` and `tst.ind`
  # name the wrong ones and the standard errors are formatted as a statistic.
  res <- ipw_result(group_estimates())

  expect_snapshot(print(res))

  out <- capture.output(print(res))

  expect_match(out, "^rd sex = 0 +0\\.151234 ", all = FALSE)
  expect_match(out, "^log\\(rr\\) sex = 0 +0\\.421887 ", all = FALSE)
  expect_match(out, "^log\\(or\\) sex = 1 +1\\.092408 ", all = FALSE)

  for (label in group_labels()) {
    expect_true(labels_a_printed_row(out, label))
  }

  # Neither identity column is formatted as a number, and neither heading
  # reaches the table.
  expect_false(any(grepl("group", out, fixed = TRUE)))
  expect_false(any(grepl("effect", out, fixed = TRUE)))
  expect_false(any(grepl("1.000000", out, fixed = TRUE)))
})

test_that("print() keys rows by effect, contrast, and group together", {
  # All three columns at once, which is the shape where dropping any one of them
  # leaves a duplicated row label. `printCoefmat()` cannot be handed one at all,
  # so a reader that missed the group would not print a wrong table here so much
  # as fail to print one.
  res <- ipw_result(contrast_group_estimates())

  expect_snapshot(print(res))

  out <- capture.output(print(res))

  expect_match(out, "^rd b vs a sex = 0 +0\\.081945 ", all = FALSE)
  expect_match(out, "^log\\(rr\\) c vs a sex = 1 +0\\.245106 ", all = FALSE)

  for (label in contrast_group_labels()) {
    expect_true(labels_a_printed_row(out, label))
  }

  expect_false(any(grepl("group", out, fixed = TRUE)))
  expect_false(any(grepl("contrast", out, fixed = TRUE)))
  expect_false(any(grepl("effect", out, fixed = TRUE)))
})

test_that("print() keys an ungrouped result the way it always did", {
  # The backward-compatible half of the printed form. A frame that names no
  # subgroups is labeled by the effect, or the effect and the contrast, and the
  # rows read as they read before the group column existed.
  binary <- capture.output(print(ipw_result(binary_estimates())))
  categorical <- capture.output(print(ipw_result(contrast_estimates())))

  expect_match(binary, "^rd +0\\.199882 ", all = FALSE)
  expect_match(categorical, "^rd b vs a +0\\.081945 ", all = FALSE)

  # Nothing in either output says a subgroup was named, and no row label carries
  # one on the end.
  expect_false(any(grepl("group", binary, fixed = TRUE)))
  expect_false(any(grepl("group", categorical, fixed = TRUE)))
  expect_false(any(grepl("sex", binary, fixed = TRUE)))
  expect_false(any(grepl("sex", categorical, fixed = TRUE)))
})

test_that("the group column names the rows of every reported surface", {
  # The labels are one rule read by four surfaces, and this is the assertion that
  # they are the same rule. A caller who reads a covariance out by the name
  # `coef()` gave has to get the entry `print()` showed, whether the name it gave
  # carries a group or not.
  estimates <- contrast_group_estimates()
  covariance <- labeled_vcov(estimates$std.err, contrast_group_labels())
  res <- ipw_result(with_vcov(estimates, covariance))

  expect_identical(names(coef(res)), contrast_group_labels())
  expect_identical(rownames(confint(res)), contrast_group_labels())
  expect_identical(
    dimnames(vcov(res)),
    list(contrast_group_labels(), contrast_group_labels())
  )

  expect_identical(rownames(vcov(res)), names(coef(res)))
  expect_identical(rownames(confint(res)), names(coef(res)))

  out <- capture.output(print(res))
  for (label in names(coef(res))) {
    expect_true(labels_a_printed_row(out, label))
  }
})

# The grouped fixture with its subgroups named in a factor rather than in
# strings. The column is built from the lawful one, so the two frames differ in
# the type of that column and in nothing else.
factor_group_estimates <- function() {
  estimates <- group_estimates()
  estimates$group <- factor(estimates$group)
  estimates
}

# The grouped fixture with its subgroups numbered rather than named, which is
# the other kind of column the check refuses.
numeric_group_estimates <- function() {
  estimates <- group_estimates()
  estimates$group <- rep(c(0, 1), each = 3)
  estimates
}

# The grouped fixture with the first `rows` rows recording no subgroup. The
# count is an argument because the refusal reports it, and the sentence it
# reports it in agrees with it.
unnamed_group_estimates <- function(rows) {
  estimates <- group_estimates()
  estimates$group[seq_len(rows)] <- NA_character_
  estimates
}

test_that("new_ipw() refuses a group column that is not character", {
  # A factor is the near miss the check is written for. It prints as the
  # `"var = value"` strings the contract asks for and pastes into a label that
  # reads like the real one, so nothing downstream fails on it; what the column
  # holds is level codes, and it carries a set of levels the frame may have no
  # rows for. A number pastes as a formatted number, which names a value without
  # saying which variable took it.
  expect_error(
    ipw_result(factor_group_estimates()),
    class = "causalgenerics_invalid_argument_estimates"
  )
  expect_error(
    ipw_result(factor_group_estimates()),
    class = "causalgenerics_invalid_argument"
  )
  expect_error(
    ipw_result(numeric_group_estimates()),
    class = "causalgenerics_invalid_argument_estimates"
  )
  expect_error(
    ipw_result(numeric_group_estimates()),
    class = "causalgenerics_invalid_argument"
  )

  expect_snapshot(error = TRUE, ipw_result(factor_group_estimates()))
})

test_that("new_ipw() refuses a group column that leaves a row unnamed", {
  # A missing name pastes into a label reading `"rd NA"`, which describes no
  # subgroup, and a second one pastes into the same label as the first, which
  # leaves `coef()` naming two elements the same thing and `printCoefmat()` with
  # row names it cannot be handed.
  expect_error(
    ipw_result(unnamed_group_estimates(1L)),
    class = "causalgenerics_invalid_argument_estimates"
  )
  expect_error(
    ipw_result(unnamed_group_estimates(1L)),
    class = "causalgenerics_invalid_argument"
  )
  expect_error(
    ipw_result(unnamed_group_estimates(2L)),
    class = "causalgenerics_invalid_argument_estimates"
  )
  expect_error(
    ipw_result(unnamed_group_estimates(2L)),
    class = "causalgenerics_invalid_argument"
  )

  # Both counts are recorded, because the message counts the rows and the
  # sentence reporting the count agrees with it.
  expect_snapshot(error = TRUE, ipw_result(unnamed_group_estimates(1L)))
  expect_snapshot(error = TRUE, ipw_result(unnamed_group_estimates(2L)))
})

test_that("new_ipw() constructs a result whose subgroups are named", {
  # The lawful half of the check. A character column naming a subgroup in every
  # row is the column the contract describes, so the constructor builds the
  # result and stores the frame it was handed, and the rows carry the grouped
  # labels.
  estimates <- group_estimates()

  res <- ipw_result(estimates)

  expect_s3_class(res, "ipw", exact = TRUE)
  expect_identical(res$estimates, estimates)
  expect_identical(ipw_effect_labels(res$estimates), group_labels())

  # Including the frame that names contrasts and subgroups at once, which is the
  # shape with the most for the check to read.
  crossed <- ipw_result(contrast_group_estimates())

  expect_identical(crossed$estimates, contrast_group_estimates())
  expect_identical(
    ipw_effect_labels(crossed$estimates),
    contrast_group_labels()
  )
})

test_that("new_ipw() leaves a frame that names no subgroups alone", {
  # The backward-compatible half. A frame that names no subgroups is the frame
  # every fitting package writes today: there is no column for the check to
  # read, so it has nothing to fail and nothing to change, and the result
  # carries the frame it was given.
  for (estimates in list(
    binary_estimates(),
    contrast_estimates(),
    categorical_estimates(),
    continuous_estimates()
  )) {
    expect_identical(ipw_result(estimates)$estimates, estimates)
  }

  expect_identical(
    ipw_effect_labels(ipw_result(binary_estimates())$estimates),
    c("rd", "log(rr)", "log(or)")
  )
})

# ---- registration and export -------------------------------------------------

test_that("the print and data frame methods are registered against ipw", {
  # Every assertion above reaches these methods from the test frame, and
  # `UseMethod()` searches the calling frame before it consults the method
  # table. All of them therefore pass whether or not the NAMESPACE carries an
  # `S3method()` directive. Downstream packages call `print()` and
  # `as.data.frame()` from their own namespaces, where the table is the only
  # route, so table membership is the claim that matters and nothing else here
  # makes it.
  #
  # Both generics are base closures, so both entries belong to base's table
  # rather than to this package's.
  generics <- c("print", "as.data.frame")

  registered <- vapply(
    generics,
    function(generic) {
      table <- s3_methods_table(generic)
      !is.null(table) &&
        exists(paste0(generic, ".ipw"), envir = table, inherits = FALSE)
    },
    logical(1)
  )

  expect_identical(generics[!registered], character())
})

test_that("new_ipw() is exported and format_model_call() is not", {
  # `new_ipw()` is the reason the result layer moved here: a package supplying
  # an `ipw()` method has to be able to build the object. `format_model_call()`
  # is a helper of `print()` and stays internal.
  #
  # `pkgload::load_all()` attaches every object in the package to the search
  # path, so an assertion made against `package:causalgenerics` would hold for
  # an unexported function too. The namespace's own export registry is not
  # widened that way, and the second assertion is what keeps that true: it names
  # a function that is present in the namespace and must be absent from the
  # registry, so if the registry ever did report everything this test would fail
  # rather than pass for the wrong reason.
  #
  # A namespace's parent chain runs out through its imports environment and
  # `namespace:base` to the global environment and the search path, so the
  # default `inherits = TRUE` would report a name found anywhere on that chain,
  # including the `package:causalgenerics` copy that `load_all()` attaches.
  # `inherits = FALSE` is what makes the assertion about the namespace itself.
  exports <- getNamespaceExports("causalgenerics")

  expect_true("new_ipw" %in% exports)

  expect_true(
    exists(
      "format_model_call",
      envir = asNamespace("causalgenerics"),
      inherits = FALSE
    )
  )
  expect_false("format_model_call" %in% exports)
})
