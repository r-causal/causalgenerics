# `as_marginal()` and `as_conditional()` set the presentation mode an `ipw`
# result reports its effects in. The mode is the `effects` field of the
# `new_ipw()` contract, and these generics are the supported way to move a
# result between the two readings: a caller writes `as_conditional(res)` rather
# than reaching into the field and setting it.
#
# The generics live here for the reason `print.ipw()` does. Two packages each
# registering `as_conditional.ipw()` would collide in the shared S3 method
# table, and a caller writing against a result would then get whichever package
# was installed last rather than the contract.
#
# The `ipw` methods were once total, and they are no longer. A result records
# which of the two readings it supports, in the `readings` field, and most
# results support both: asking either of those for either reading is always
# answerable, the methods never error on one, they are idempotent, and they
# round-trip. They set one field and read nothing else, which is what the
# assertions below say by comparing the whole object rather than a few
# components of it.
#
# A result that supports one reading is what a fitting package builds when the
# other reading has no meaning for the analysis it ran: an exposure entering the
# outcome model through several columns has no single coefficient to read as the
# conditional effect. Asking such a result for the reading it does not support
# is refused rather than answered with a surface it does not have. The reading
# it does support is still the no-op it is on a result carrying both, so the two
# kinds of result behave the same way wherever they can.
#
# A result produced before either field existed carries six fields rather than
# eight. `ipw_effects()` reads that shape as marginal and `ipw_readings()` reads
# it as supporting both, so an older result and a result built today behave the
# same way.
#
# A pooled result carries both readings too, in the active fields and in the
# `alternate` component beside them, so the generics are a swap there rather
# than an assignment. The swap keeps the properties above where both readings
# were pooled: the same-reading request is the result itself and the round trip
# is what went in. It cannot keep totality. A reading that could not be pooled
# is recorded as unavailable rather than computed, and a result pooled before
# both readings were kept has no `alternate` at all, so the methods on
# `ipw_pooled` refuse those requests instead of answering them with a surface
# they do not hold.
#
# The estimates frames are written out literally, in the shape the `ipw()`
# return contract documents, rather than produced by fitting a model. Nothing
# here needs a real estimator, and this package holds no model-fitting
# dependency to build one with. The pooled fixtures below are the exception:
# they pool several such frames through `pool_ipw()`, since a pooled result is
# what the methods under test dispatch on.

# ---- fixtures ----------------------------------------------------------------

# A binary-exposure estimates frame: one row per effect measure, no `contrast`
# column. It holds the same numbers as its counterpart in `test-ipw-result.R`.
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

# The covariance of those effects, in the shape a fitting package attaches it.
# It rides along on the `estimates` frame as an attribute, which is the part of
# the result a flip is most likely to lose: rebuilding the frame rather than
# carrying it over drops the attribute and leaves `vcov()` with nothing.
effects_vcov <- function() {
  std_err <- binary_estimates()$std.err
  labels <- c("rd", "log(rr)", "log(or)")
  index <- seq_along(std_err)
  covariance <- 0.9^abs(outer(index, index, "-")) * outer(std_err, std_err)
  dimnames(covariance) <- list(labels, labels)
  covariance
}

# Fixed rather than simulated data, so the fits never move between runs.
ipw_data <- function() {
  data.frame(
    x = rep(c(-1.5, -0.5, 0.5, 1.5), each = 5),
    z = rep(c(0, 1), 10),
    y = rep(c(0, 1, 1, 0, 1), 4)
  )
}

ipw_models <- function() {
  dat <- ipw_data()
  list(
    wt_mod = glm(z ~ x, family = binomial(), data = dat),
    outcome_mod = glm(y ~ z, family = quasibinomial(), data = dat)
  )
}

# A result in the mode a method that names none produces. The mode is left at
# its default here rather than passed, because the marginal result these tests
# flip is the one every method downstream builds today.
marginal_result <- function(estimates = binary_estimates()) {
  mods <- ipw_models()
  new_ipw(
    estimand = "ate",
    wt_mod = mods$wt_mod,
    outcome_mod = mods$outcome_mod,
    estimates = estimates,
    se_method = "mestimation",
    fit = NULL
  )
}

# A result a method built in the conditional mode, rather than one flipped into
# it. A test of `as_marginal()` that started from `as_conditional()` would hold
# whatever the pair did to each other and say nothing about a stored mode.
conditional_result <- function(estimates = binary_estimates()) {
  mods <- ipw_models()
  new_ipw(
    estimand = "ate",
    wt_mod = mods$wt_mod,
    outcome_mod = mods$outcome_mod,
    estimates = estimates,
    se_method = "mestimation",
    fit = NULL,
    effects = "conditional"
  )
}

# A result that supports one reading only. The mode it records is that reading,
# since a result cannot record a reading it does not support, so the fixture
# takes one argument and writes both fields from it.
narrow_result <- function(reading) {
  mods <- ipw_models()
  new_ipw(
    estimand = "ate",
    wt_mod = mods$wt_mod,
    outcome_mod = mods$outcome_mod,
    estimates = binary_estimates(),
    se_method = "mestimation",
    fit = NULL,
    effects = reading,
    readings = reading
  )
}

# The other shape an absent set of readings takes: the field is there and holds
# `NULL`, which is what building the list with `readings = NULL` gives. A reader
# that tested for the name rather than the value would take this one for a set.
null_readings_result <- function() {
  fields <- unclass(marginal_result())
  fields["readings"] <- list(NULL)
  structure(fields, class = "ipw")
}

# A result recording the conditional mode and no set of readings, which is the
# shape a fitting package stored between the two fields being added. An absent
# set is read as both readings, so the mode falls inside what the result is read
# as supporting.
conditional_legacy_readings_result <- function() {
  fields <- unclass(conditional_result())
  structure(fields[names(fields) != "readings"], class = "ipw")
}

# The same pair with the field present and empty, which is what building the
# list with `readings = NULL` gives.
conditional_null_readings_result <- function() {
  fields <- unclass(conditional_result())
  fields["readings"] <- list(NULL)
  structure(fields, class = "ipw")
}

# A list whose stored mode falls outside the set of readings stored beside it.
# The constructor cannot build one, since it refuses a `readings` argument that
# leaves the mode out, so the shape comes from assigning to the fields directly.
# It is the one pair of values that says two things at once: the result presents
# a surface it also says it has no reading of.
mismatched_result <- function() {
  fields <- unclass(conditional_result())
  fields$readings <- "marginal"
  structure(fields, class = "ipw")
}

# The same mismatch reached without a mode being written at all. A result that
# records none reads as marginal, so a set naming the conditional reading alone
# leaves the reading such a result is read as outside the set it records.
readings_only_result <- function() {
  fields <- unclass(legacy_result())
  fields$readings <- "conditional"
  structure(fields, class = "ipw")
}

# A result with the covariance attached, which is where the `new_ipw()` contract
# puts it.
result_with_vcov <- function() {
  estimates <- binary_estimates()
  attr(estimates, "ipw_vcov") <- effects_vcov()
  marginal_result(estimates)
}

# A result of the shape the constructor built before the mode existed: six
# fields and no `effects`. Results stored from an earlier version of a fitting
# package have this shape, as does one built by hand against the earlier
# contract.
legacy_result <- function() {
  mods <- ipw_models()
  structure(
    list(
      estimand = "ate",
      wt_mod = mods$wt_mod,
      outcome_mod = mods$outcome_mod,
      estimates = binary_estimates(),
      se_method = "mestimation",
      fit = NULL
    ),
    class = "ipw"
  )
}

# The other shape an absent mode takes: the field is there and holds `NULL`,
# which is what building the list with `effects = NULL` gives. A reader that
# tested for the name rather than the value would take this one for a mode.
null_effects_result <- function() {
  legacy <- legacy_result()
  fields <- unclass(legacy)
  fields["effects"] <- list(NULL)
  structure(fields, class = "ipw")
}

# One imputation of the fixture data: a single cell filled in differently, which
# is what separates two imputations of the same incomplete data. The
# coefficients move with it, so the conditional reading of the pooled result has
# a between-imputation variance to report rather than none.
imputed_data <- function(i) {
  dat <- ipw_data()
  dat$y[i] <- 1 - dat$y[i]
  dat
}

# The three imputations' estimates and standard errors, one row per imputation
# and one column per effect. They are the numbers `test-ipw-pool.R` pools by
# hand; testthat sources each file in an environment of its own, so the fixtures
# are rebuilt here rather than shared.
pooled_estimate <- function() {
  rbind(
    c(0.20, 0.55, 0.85),
    c(0.30, 0.60, 0.95),
    c(0.40, 0.65, 1.05)
  )
}

pooled_std_err <- function() {
  rbind(
    c(0.10, 0.25, 0.40),
    c(0.20, 0.30, 0.45),
    c(0.30, 0.35, 0.50)
  )
}

pooled_labels <- function() {
  c("rd", "log(rr)", "log(or)")
}

# One imputation's estimates frame. The level is an argument because the level
# the results stored is one of the things the marginal reading needs the set to
# agree on, and a set that disagrees is one of the ways that reading cannot be
# pooled.
pooled_estimates <- function(estimate, std.err, conf.level = 0.95) {
  half_width <- stats::qnorm(1 - (1 - conf.level) / 2) * std.err
  data.frame(
    effect = pooled_labels(),
    estimate = estimate,
    std.err = std.err,
    z = estimate / std.err,
    ci.lower = estimate - half_width,
    ci.upper = estimate + half_width,
    conf.level = conf.level,
    p.value = 2 * stats::pnorm(-abs(estimate / std.err))
  )
}

# The covariance of one imputation's effects, in the shape a fitting package
# attaches it. It rides on the estimates frame, so the pooled block rides on the
# pooled frame, which is the part of a swapped reading most likely to be lost.
pooled_effects_vcov <- function(std_err, labels) {
  index <- seq_along(std_err)
  covariance <- 0.9^abs(outer(index, index, "-")) * outer(std_err, std_err)
  dimnames(covariance) <- list(labels, labels)
  covariance
}

# The outcome models of three imputations, each wrapped with the corrected
# covariance the joint estimation of the weights and the outcome implies. The
# conditional reading is pooled from that block, so a set built on these models
# is one whose two readings can both be pooled. The scaling differs by
# imputation so that the within-imputation variance is not constant either.
wrapped_models <- function() {
  lapply(1:3, function(i) {
    mod <- glm(y ~ z, family = quasibinomial(), data = imputed_data(i))
    new_ipw_model(mod, stats::vcov(mod) * (1 + i / 10))
  })
}

# The same models with no corrected block attached, which is what the
# linearization path produces. The conditional reading of a set built on these
# cannot be pooled at all, so a pooling of them records why rather than holding
# a second reading.
unwrapped_models <- function() {
  lapply(1:3, function(i) {
    glm(y ~ z, family = quasibinomial(), data = imputed_data(i))
  })
}

# The three results a pooling reads, recording the reading named here. The
# estimates frames carry the covariance of the effects the marginal reading
# pools and the outcome models carry the block the conditional one pools, so
# both readings of the default set are available.
pooled_fits <- function(
  effects = "marginal",
  conf.level = c(0.95, 0.95, 0.95),
  models = wrapped_models()
) {
  estimate <- pooled_estimate()
  std_err <- pooled_std_err()
  Map(
    function(i, mod) {
      estimates <- pooled_estimates(
        estimate[i, ],
        std_err[i, ],
        conf.level[[i]]
      )
      attr(estimates, "ipw_vcov") <- pooled_effects_vcov(
        std_err[i, ],
        pooled_labels()
      )
      new_ipw(
        estimand = "ate",
        wt_mod = glm(z ~ x, family = binomial(), data = imputed_data(i)),
        outcome_mod = mod,
        estimates = estimates,
        se_method = "mestimation",
        fit = NULL,
        effects = effects
      )
    },
    1:3,
    models
  )
}

# A pooled result of the shape the constructor built before the other reading
# was kept: the nine documented components in their documented order and no
# `alternate` after them. A result stored from an earlier version of this
# package has this shape, and there is nothing on it to flip to.
#
# The two frames are ones a pooling produced rather than numbers written for the
# fixture. What makes the object legacy is the field it does not carry, and
# inventing values for the fields it does carry would say that the flip reads
# them.
legacy_pooled_result <- function() {
  pooled <- pool_ipw(pooled_fits(models = unwrapped_models()), dfcom = 18)
  structure(
    list(
      estimand = pooled$estimand,
      estimates = pooled$estimates,
      pooling = pooled$pooling,
      se_method = pooled$se_method,
      effects = "marginal",
      m = pooled$m,
      dfcom = pooled$dfcom,
      nobs = pooled$nobs,
      outcome_link = pooled$outcome_link
    ),
    class = "ipw_pooled"
  )
}

# ---- as_conditional() --------------------------------------------------------

test_that("as_conditional() sets the mode on a marginal result", {
  res <- marginal_result()

  conditional <- as_conditional(res)

  expect_s3_class(conditional, "ipw", exact = TRUE)
  expect_identical(conditional$effects, "conditional")
  expect_identical(names(conditional), names(res))
})

test_that("as_conditional() leaves every other field alone", {
  # The method sets one field. Setting that field back has to give the object
  # that went in, which is a stronger claim than comparing a few components by
  # name: a method that rebuilt the result, reordered the list, or dropped the
  # covariance attached to the estimates would fail here and nowhere else.
  res <- result_with_vcov()

  conditional <- as_conditional(res)

  restored <- conditional
  restored$effects <- res$effects

  expect_identical(restored, res)
  expect_identical(
    attr(conditional$estimates, "ipw_vcov", exact = TRUE),
    effects_vcov()
  )
})

test_that("as_conditional() leaves a conditional result as it is", {
  # Asking a result for the mode it already reports is a legitimate call, not a
  # mistake, so it answers with the result rather than refusing.
  res <- conditional_result()

  expect_no_error(as_conditional(res))
  expect_identical(as_conditional(res), res)
})

# ---- as_marginal() -----------------------------------------------------------

test_that("as_marginal() sets the mode on a conditional result", {
  res <- conditional_result()

  marginal <- as_marginal(res)

  expect_s3_class(marginal, "ipw", exact = TRUE)
  expect_identical(marginal$effects, "marginal")
  expect_identical(names(marginal), names(res))
})

test_that("as_marginal() leaves every other field alone", {
  estimates <- binary_estimates()
  attr(estimates, "ipw_vcov") <- effects_vcov()
  res <- conditional_result(estimates)

  marginal <- as_marginal(res)

  restored <- marginal
  restored$effects <- res$effects

  expect_identical(restored, res)
  expect_identical(
    attr(marginal$estimates, "ipw_vcov", exact = TRUE),
    effects_vcov()
  )
})

test_that("as_marginal() leaves a marginal result as it is", {
  res <- marginal_result()

  expect_no_error(as_marginal(res))
  expect_identical(as_marginal(res), res)
})

# ---- idempotence and the round trip ------------------------------------------

test_that("both modes are idempotent", {
  # The mode is a state rather than a toggle, so applying either generic twice
  # says the same thing as applying it once.
  conditional <- as_conditional(marginal_result())
  marginal <- as_marginal(conditional_result())

  expect_identical(as_conditional(conditional), conditional)
  expect_identical(as_conditional(as_conditional(conditional)), conditional)
  expect_identical(as_marginal(marginal), marginal)
  expect_identical(as_marginal(as_marginal(marginal)), marginal)
})

test_that("the two modes round-trip", {
  # A caller who looks at a result the other way round and then goes back is
  # holding what they started with, whichever mode they started in. Nothing is
  # dropped on the way out and nothing is invented on the way back.
  marginal <- marginal_result()
  conditional <- conditional_result()

  expect_identical(as_marginal(as_conditional(marginal)), marginal)
  expect_identical(as_conditional(as_marginal(conditional)), conditional)
})

test_that("the mode methods read no field but the mode", {
  # A result whose components are the awkward ones: a weighting object that
  # cannot be subset, an outcome model that records no call, and an estimates
  # frame with no rows. None of them is anything a flip has business reading,
  # and a method that validated the result rather than setting a field would
  # fail on one of them.
  res <- new_ipw(
    estimand = "ate",
    wt_mod = structure(1:3, class = "cg_unsubsettable"),
    outcome_mod = structure(list(), class = "cg_no_call"),
    estimates = binary_estimates()[0, ],
    se_method = "linearization",
    fit = NULL
  )

  expect_no_error(as_conditional(res))
  expect_no_error(as_marginal(as_conditional(res)))
  expect_identical(as_conditional(res)$effects, "conditional")
  expect_identical(as_marginal(as_conditional(res)), res)
})

# ---- results that predate the mode -------------------------------------------

test_that("ipw_effects() reads the stored mode", {
  expect_identical(ipw_effects(marginal_result()), "marginal")
  expect_identical(ipw_effects(conditional_result()), "conditional")
})

test_that("ipw_effects() reads a result with no mode as marginal", {
  # Both shapes an absent mode takes. A result stored before the field existed
  # has six fields; a list built with `effects = NULL` has seven, one of them
  # empty. Neither records a mode, and the marginal reading is the one every
  # method produced when neither did.
  legacy <- legacy_result()
  null_effects <- null_effects_result()

  expect_length(legacy, 6L)
  expect_null(legacy$effects)
  expect_identical(ipw_effects(legacy), "marginal")

  expect_length(null_effects, 7L)
  expect_true("effects" %in% names(null_effects))
  expect_null(null_effects$effects)
  expect_identical(ipw_effects(null_effects), "marginal")
})

test_that("as_conditional() gives a result with no mode the field", {
  # The flip is from the reading the older result already had, so a result that
  # records no mode is flipped as the marginal one it is. Every field it does
  # carry survives the trip.
  legacy <- legacy_result()

  conditional <- as_conditional(legacy)

  expect_s3_class(conditional, "ipw", exact = TRUE)
  expect_identical(conditional$effects, "conditional")
  expect_identical(ipw_effects(conditional), "conditional")
  expect_identical(unclass(conditional)[names(legacy)], unclass(legacy))
})

test_that("as_marginal() leaves a result with no mode reading as marginal", {
  # The older result already reads as marginal, so asking for that reading
  # cannot change what it reports, whether or not the field is written out.
  legacy <- legacy_result()

  marginal <- as_marginal(legacy)

  expect_s3_class(marginal, "ipw", exact = TRUE)
  expect_identical(ipw_effects(marginal), "marginal")
  expect_identical(unclass(marginal)[names(legacy)], unclass(legacy))
})

test_that("either generic adds an effects field to a six-field result", {
  # The documentation says a result built before the mode existed comes back
  # from either generic with its six fields unchanged and an `effects` field
  # added. That holds for `as_marginal()` as well as for a trip to the
  # conditional reading and back, so neither returns such a result as it went
  # in, and neither alters the fields it already carried.
  legacy <- legacy_result()
  fields <- names(legacy)

  marginal <- as_marginal(legacy)
  expect_identical(names(marginal), c(fields, "effects"))
  expect_identical(marginal$effects, "marginal")
  expect_identical(unclass(marginal)[fields], unclass(legacy))
  expect_false(identical(marginal, legacy))

  conditional <- as_conditional(legacy)
  expect_identical(names(conditional), c(fields, "effects"))
  expect_identical(conditional$effects, "conditional")
  expect_identical(unclass(conditional)[fields], unclass(legacy))

  round_trip <- as_marginal(conditional)
  expect_identical(names(round_trip), c(fields, "effects"))
  expect_identical(round_trip$effects, "marginal")
  expect_identical(unclass(round_trip)[fields], unclass(legacy))
})

# ---- the readings a result supports ------------------------------------------

test_that("ipw_readings() reads the set a result records", {
  # The field holds the readings the result can present, and the helper is how
  # every method here asks for them, so a result that records a set is read as
  # that set and nothing is added to it.
  expect_identical(
    ipw_readings(marginal_result()),
    c("marginal", "conditional")
  )
  expect_identical(
    ipw_readings(narrow_result("marginal")),
    "marginal"
  )
  expect_identical(
    ipw_readings(narrow_result("conditional")),
    "conditional"
  )
})

test_that("ipw_readings() reads a result with no set as supporting both", {
  # Three shapes record no set. A result stored before either field existed has
  # six fields; one stored between them has seven; and a list built with
  # `readings = NULL` has eight, one of them empty. Both readings were assumed
  # to exist on every result when none of them recorded otherwise, so all three
  # are read as supporting both rather than refused.
  legacy <- legacy_result()
  null_effects <- null_effects_result()
  null_readings <- null_readings_result()

  expect_length(legacy, 6L)
  expect_false("readings" %in% names(legacy))
  expect_identical(
    ipw_readings(legacy),
    c("marginal", "conditional")
  )

  expect_length(null_effects, 7L)
  expect_false("readings" %in% names(null_effects))
  expect_identical(
    ipw_readings(null_effects),
    c("marginal", "conditional")
  )

  expect_length(null_readings, 8L)
  expect_true("readings" %in% names(null_readings))
  expect_null(null_readings$readings)
  expect_identical(
    ipw_readings(null_readings),
    c("marginal", "conditional")
  )
})

test_that("as_conditional() refuses a result that supports marginal only", {
  # The reading is not there to be presented, so the request is refused rather
  # than answered by writing a mode the result cannot report in. The specific
  # class names the reading that was asked for, which is what a caller who wants
  # only that one matches on, and the general class is for a caller who cares
  # that a reading is absent rather than which.
  res <- narrow_result("marginal")

  expect_error(
    as_conditional(res),
    class = "causalgenerics_unsupported_reading_conditional"
  )
  expect_error(
    as_conditional(res),
    class = "causalgenerics_unsupported_reading"
  )
  expect_snapshot(error = TRUE, as_conditional(res))

  # The reading asked for and the ones the result supports travel on the
  # condition, so a handler reports them without parsing the sentence for them.
  cnd <- tryCatch(as_conditional(res), error = identity)
  expect_identical(cnd$effects, "conditional")
  expect_identical(cnd$readings, "marginal")
})

test_that("as_marginal() refuses a result that supports conditional only", {
  # The refusal the other way round, from the result a continuous exposure
  # entering the outcome model through several columns produces.
  res <- narrow_result("conditional")

  expect_error(
    as_marginal(res),
    class = "causalgenerics_unsupported_reading_marginal"
  )
  expect_error(as_marginal(res), class = "causalgenerics_unsupported_reading")
  expect_snapshot(error = TRUE, as_marginal(res))

  cnd <- tryCatch(as_marginal(res), error = identity)
  expect_identical(cnd$effects, "marginal")
  expect_identical(cnd$readings, "conditional")
})

test_that("the mode generics answer for the reading a narrow result supports", {
  # The absent reading says nothing about the one the result does present, so
  # asking for that one is the no-op it is on a result carrying both, and
  # applying the generic twice says what applying it once said.
  marginal <- narrow_result("marginal")
  conditional <- narrow_result("conditional")

  expect_no_error(as_marginal(marginal))
  expect_identical(as_marginal(marginal), marginal)
  expect_identical(as_marginal(as_marginal(marginal)), marginal)

  expect_no_error(as_conditional(conditional))
  expect_identical(as_conditional(conditional), conditional)
  expect_identical(as_conditional(as_conditional(conditional)), conditional)
})

test_that("the readings a result records survive the round trip", {
  # The generics set the mode and read nothing else, so the set of readings goes
  # out and comes back as it went in. A result whose readings were rewritten on
  # the way through would support a different set afterwards, and the round trip
  # would no longer be the object that went in.
  res <- marginal_result()

  expect_identical(
    as_conditional(res)$readings,
    c("marginal", "conditional")
  )
  expect_identical(as_marginal(as_conditional(res)), res)

  # An older result gains the mode on the way through and keeps the set it never
  # recorded, which is still read as both.
  legacy <- legacy_result()

  expect_false("readings" %in% names(as_conditional(legacy)))
  expect_identical(
    ipw_readings(as_conditional(legacy)),
    c("marginal", "conditional")
  )
})

# ---- a stored mode outside the stored readings -------------------------------

test_that("ipw_effects() refuses a stored mode outside the stored readings", {
  # The two fields are written together by the constructor, which refuses a set
  # that leaves the mode out, so a result carrying that pair was assigned to
  # directly. Reading the mode off it would report a surface the result records
  # no reading of, and every caller downstream would then have to have an answer
  # for a result presenting one, so it is refused where the mode is read, in the
  # words and with the classes any other unsupported reading is refused in.
  res <- mismatched_result()

  expect_error(
    ipw_effects(res),
    class = "causalgenerics_unsupported_reading_conditional"
  )
  expect_error(ipw_effects(res), class = "causalgenerics_unsupported_reading")

  # The reading that was read and the ones the result records travel on the
  # condition, so a handler reports them without parsing the sentence for them.
  cnd <- tryCatch(ipw_effects(res), error = identity)
  expect_identical(cnd$effects, "conditional")
  expect_identical(cnd$readings, "marginal")

  # The refusal names the surface that read the mode rather than the helper it
  # was read through.
  expect_snapshot(error = TRUE, print(res))
})

test_that("a result with no mode is refused a set that leaves marginal out", {
  # An absent mode reads as marginal, which is the reading every method produced
  # when none of them recorded one, so a set naming the conditional reading
  # alone is one the reading such a result is read as falls outside. What is
  # wrong with the pair is what is wrong with a written-out mode outside its
  # set, so the refusal is the same one.
  res <- readings_only_result()

  expect_length(res, 7L)
  expect_false("effects" %in% names(res))
  expect_identical(ipw_readings(res), "conditional")

  expect_error(
    ipw_effects(res),
    class = "causalgenerics_unsupported_reading_marginal"
  )
  expect_error(ipw_effects(res), class = "causalgenerics_unsupported_reading")

  cnd <- tryCatch(ipw_effects(res), error = identity)
  expect_identical(cnd$effects, "marginal")
  expect_identical(cnd$readings, "conditional")

  # The reading the set does name is answered as it is on any other result, so
  # what the cross-check refuses is reading a mode off this pair rather than the
  # result itself.
  expect_identical(as_conditional(res)$effects, "conditional")
  expect_identical(ipw_effects(as_conditional(res)), "conditional")

  expect_snapshot(error = TRUE, print(res))
})

test_that("the cross-check refuses nothing a constructor can build", {
  # A result recording no set supports both readings, so no mode of one falls
  # outside its set, and the constructor refuses a result whose mode falls
  # outside the set it was handed. Every shape but the two above therefore
  # reads its mode the way it always did.
  #
  # The two conditional shapes are what say the sweep is about the pair of
  # fields rather than about the marginal default: an absent set is read as both
  # readings, so a mode written out beside it is answered from what the result
  # records rather than from the reading an absent mode is read as.
  expect_identical(ipw_effects(legacy_result()), "marginal")
  expect_identical(ipw_effects(null_effects_result()), "marginal")
  expect_identical(ipw_effects(null_readings_result()), "marginal")
  expect_identical(
    ipw_effects(conditional_legacy_readings_result()),
    "conditional"
  )
  expect_identical(
    ipw_effects(conditional_null_readings_result()),
    "conditional"
  )
  expect_identical(ipw_effects(marginal_result()), "marginal")
  expect_identical(ipw_effects(conditional_result()), "conditional")
  expect_identical(ipw_effects(narrow_result("marginal")), "marginal")
  expect_identical(ipw_effects(narrow_result("conditional")), "conditional")
})

# ---- pooled results ----------------------------------------------------------

test_that("the mode generics leave a pooled result in the reading it records", {
  # Asking a pooled result for the reading it already presents is a legitimate
  # call, not a mistake, so it answers with the result rather than refusing,
  # exactly as it does for an unpooled one. The whole object comes back, which
  # is what says the answer is the result itself rather than a rebuilt copy of
  # it, and applying the generic twice says what applying it once said.
  marginal <- pool_ipw(pooled_fits(), dfcom = 18)
  conditional <- pool_ipw(pooled_fits(effects = "conditional"), dfcom = 18)

  expect_no_error(as_marginal(marginal))
  expect_identical(as_marginal(marginal), marginal)
  expect_identical(as_marginal(as_marginal(marginal)), marginal)

  expect_no_error(as_conditional(conditional))
  expect_identical(as_conditional(conditional), conditional)
  expect_identical(as_conditional(as_conditional(conditional)), conditional)
})

test_that("the two readings of a pooled result round-trip", {
  # A pooled result holds both readings, the active one in `estimates` and
  # `pooling` and the other under `alternate`, so the flip is a swap between
  # them. A caller who looks at the other reading and then goes back is holding
  # what they started with, down to the covariance attached to the estimates.
  marginal <- pool_ipw(pooled_fits(), dfcom = 18)
  conditional <- pool_ipw(pooled_fits(effects = "conditional"), dfcom = 18)

  expect_identical(as_marginal(as_conditional(marginal)), marginal)
  expect_identical(as_conditional(as_marginal(conditional)), conditional)

  # The flip moved something, so the round trips above are not the identity
  # applied twice: the two readings report different rows under different
  # labels.
  expect_identical(as_conditional(marginal)$effects, "conditional")
  expect_identical(
    as_conditional(marginal)$estimates$effect,
    c("(Intercept)", "z")
  )
  expect_false(identical(
    as_conditional(marginal)$estimates,
    marginal$estimates
  ))
})

test_that("flipping a pooled result gives the pooling of the other reading", {
  # The property the two-reading pooling is for. One set of results gives the
  # same four frames whichever reading is asked for, and the flip decides which
  # pair is the active one, so a caller who pooled the reading they did not want
  # reads the other one without pooling again. The complete-data count is named
  # rather than read off the fits, so both callings work at the same one.
  fits <- pooled_fits()

  marginal <- pool_ipw(fits, effects = "marginal", dfcom = 18)
  conditional <- pool_ipw(fits, effects = "conditional", dfcom = 18)

  expect_identical(as_conditional(marginal), conditional)
  expect_identical(as_marginal(conditional), marginal)

  # The two pooled results differ to begin with, so the identities above are
  # about the swap rather than about a fixture whose readings agree.
  expect_false(identical(marginal, conditional))
  expect_identical(marginal$estimates$effect, pooled_labels())
  expect_identical(conditional$estimates$effect, c("(Intercept)", "z"))
})

test_that("a pooled result refuses the reading it could not pool", {
  # The conditional reading is pooled from the corrected block a fitting package
  # attaches with `new_ipw_model()`, and results from the linearization path
  # carry none. `pool_ipw()` records why that reading is unavailable rather than
  # raising it, since nothing about the reading the caller asked for is wrong;
  # the flip is the request that reason answers, so it is raised here.
  fits <- pooled_fits(models = unwrapped_models())
  reason <- conditionMessage(tryCatch(
    pool_ipw(fits, effects = "conditional", dfcom = 18),
    error = identity
  ))

  res <- pool_ipw(fits, dfcom = 18)

  expect_error(
    as_conditional(res),
    class = "causalgenerics_pool_missing_surface_conditional"
  )
  expect_error(
    as_conditional(res),
    class = "causalgenerics_pool_missing_surface"
  )
  expect_snapshot(error = TRUE, as_conditional(res))

  # The reading asked for and what stopped it travel on the condition, so a
  # handler reports them without parsing the sentence for them. The reason is
  # what the same refusal said when the caller asked to pool that reading rather
  # than a second wording of it, and the message embeds it.
  cnd <- tryCatch(as_conditional(res), error = identity)
  expect_identical(cnd$effects, "conditional")
  expect_identical(cnd$reason, reason)
  expect_match(conditionMessage(cnd), reason, fixed = TRUE)

  # The reading it does carry is unaffected, so the refusal is about the one
  # request rather than about the result.
  expect_identical(as_marginal(res), res)
})

test_that("a pooled result refuses the marginal reading the same way", {
  # The refusal the other way round, from a set whose stored levels disagree.
  # That disagreement stops the marginal reading and says nothing about the
  # conditional one, so a conditional pooling of the set is a result with no
  # marginal reading to flip to. The specific class names the reading that was
  # asked for, which is what makes it worth carrying beside the general one.
  fits <- pooled_fits(
    effects = "conditional",
    conf.level = c(0.95, 0.9, 0.95)
  )
  reason <- conditionMessage(tryCatch(
    pool_ipw(fits, effects = "marginal", dfcom = 18),
    error = identity
  ))

  res <- pool_ipw(fits, dfcom = 18)

  expect_error(
    as_marginal(res),
    class = "causalgenerics_pool_missing_surface_marginal"
  )
  expect_error(as_marginal(res), class = "causalgenerics_pool_missing_surface")

  cnd <- tryCatch(as_marginal(res), error = identity)
  expect_identical(cnd$effects, "marginal")
  expect_identical(cnd$reason, reason)
  expect_match(conditionMessage(cnd), reason, fixed = TRUE)

  expect_identical(as_conditional(res), res)
})

test_that("a pooled result with no other reading stored refuses its own way", {
  # A pooled result with no `alternate` component carries the nine documented
  # components and nothing for the other reading. That is a different fact
  # from a reading that was tried and could not be pooled: there is no reason
  # to report, and what the caller has to do is pool the original results with
  # `pool_ipw()` rather than change how they were fitted. It is refused with
  # the same two classes, since a handler cares that the reading is not there
  # rather than why.
  legacy <- legacy_pooled_result()

  expect_length(legacy, 9L)
  expect_false("alternate" %in% names(legacy))

  expect_error(
    as_conditional(legacy),
    class = "causalgenerics_pool_missing_surface_conditional"
  )
  expect_error(
    as_conditional(legacy),
    class = "causalgenerics_pool_missing_surface"
  )
  expect_snapshot(error = TRUE, as_conditional(legacy))

  cnd <- tryCatch(as_conditional(legacy), error = identity)
  expect_identical(cnd$effects, "conditional")
  expect_null(cnd$reason)

  # Not the sentence a recorded reason gets, which tells a caller to wrap their
  # outcome models when what this result needs is to be pooled again.
  recorded <- tryCatch(
    as_conditional(pool_ipw(
      pooled_fits(models = unwrapped_models()),
      dfcom = 18
    )),
    error = identity
  )
  expect_false(identical(conditionMessage(cnd), conditionMessage(recorded)))
})

test_that("a pooled result with no other reading keeps the one it has", {
  # The absent field says nothing about the reading the result does present, so
  # asking for that one is the no-op it is on a result carrying both. An older
  # result and one pooled today therefore behave the same way wherever they can.
  legacy <- legacy_pooled_result()

  expect_no_error(as_marginal(legacy))
  expect_identical(as_marginal(legacy), legacy)
  expect_identical(as_marginal(as_marginal(legacy)), legacy)
})

# ---- the default methods -----------------------------------------------------

test_that("the mode generics have no default", {
  # There is no marginal or conditional reading of an object that is not an IPW
  # result, so the default refuses rather than inventing one. The condition
  # carries the classes `stop_no_method()` builds, specific first, which is what
  # a downstream handler matches on.
  x <- structure(list(), class = "cg_unregistered")

  expect_error(
    dispatch_from_baseenv(as_marginal, x),
    class = "causalgenerics_no_method_as_marginal"
  )
  expect_error(
    dispatch_from_baseenv(as_marginal, x),
    class = "causalgenerics_no_method"
  )
  expect_error(
    dispatch_from_baseenv(as_conditional, x),
    class = "causalgenerics_no_method_as_conditional"
  )
  expect_error(
    dispatch_from_baseenv(as_conditional, x),
    class = "causalgenerics_no_method"
  )
})

test_that("the mode generics refuse an object with no class of its own", {
  # A bare vector reaches the default the same way, which is the call a caller
  # who passed the wrong argument makes.
  expect_error(
    dispatch_from_baseenv(as_marginal, 1:10),
    class = "causalgenerics_no_method"
  )
  expect_error(
    dispatch_from_baseenv(as_conditional, 1:10),
    class = "causalgenerics_no_method"
  )
})

test_that("the no-method error names the generic and the class", {
  x <- structure(list(), class = "cg_unregistered")

  expect_snapshot(error = TRUE, as_marginal(x))
  expect_snapshot(error = TRUE, as_conditional(x))
})

# ---- registration and export -------------------------------------------------

test_that("the mode generics dispatch through the method table", {
  # Every assertion above reaches these methods from the test frame, and
  # `UseMethod()` searches the calling frame before it consults the method
  # table. All of them therefore pass whether or not the NAMESPACE carries an
  # `S3method()` directive. `baseenv()` cannot see the test frame, so a call
  # made from there reaches the registered method or nothing at all, which is
  # the route a downstream package's own namespace takes.
  res <- marginal_result()

  expect_identical(
    dispatch_from_baseenv(as_conditional, res)$effects,
    "conditional"
  )
  expect_identical(
    dispatch_from_baseenv(as_marginal, conditional_result())$effects,
    "marginal"
  )

  # The pooled methods take the same route. They are a second pair of methods on
  # the same two generics, so a registration that reached only the `ipw` ones
  # would leave a downstream caller with the default's refusal here.
  pooled <- pool_ipw(pooled_fits(), dfcom = 18)

  expect_identical(
    dispatch_from_baseenv(as_conditional, pooled)$effects,
    "conditional"
  )
  expect_identical(
    dispatch_from_baseenv(
      as_marginal,
      dispatch_from_baseenv(as_conditional, pooled)
    ),
    pooled
  )
})

test_that("the mode generics and their methods are registered", {
  # Both generics belong to this package, so their entries are in this package's
  # own method table rather than base's or stats'. Each carries three methods:
  # one for each result class, and the default that refuses everything else.
  # `ipw_pooled` does not inherit from `ipw`, so its method has to be in the
  # table under its own name rather than reached through the unpooled one.
  generics <- c("as_marginal", "as_conditional")

  registered <- vapply(
    generics,
    function(generic) {
      table <- s3_methods_table(generic)
      !is.null(table) &&
        exists(paste0(generic, ".ipw"), envir = table, inherits = FALSE) &&
        exists(
          paste0(generic, ".ipw_pooled"),
          envir = table,
          inherits = FALSE
        ) &&
        exists(paste0(generic, ".default"), envir = table, inherits = FALSE)
    },
    logical(1)
  )

  expect_identical(generics[!registered], character())
})

test_that("the mode generics are exported and ipw_effects() is not", {
  # The generics are the supported way to move a result between the two
  # readings, so a caller and a fitting package both need them. `ipw_effects()`
  # and `ipw_readings()` are how the methods here read two fields that an older
  # result may not carry, and they stay internal.
  #
  # A namespace's parent chain runs out to the search path, where
  # `pkgload::load_all()` has attached every object in the package, so
  # `inherits = FALSE` is what makes the second assertion about the namespace
  # itself rather than about the attached copy.
  exports <- getNamespaceExports("causalgenerics")

  expect_true("as_marginal" %in% exports)
  expect_true("as_conditional" %in% exports)

  expect_true(
    exists(
      "ipw_effects",
      envir = asNamespace("causalgenerics"),
      inherits = FALSE
    )
  )
  expect_false("ipw_effects" %in% exports)

  expect_true(
    exists(
      "ipw_readings",
      envir = asNamespace("causalgenerics"),
      inherits = FALSE
    )
  )
  expect_false("ipw_readings" %in% exports)
})
