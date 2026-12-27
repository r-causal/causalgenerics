# `aipw()` is the generic for augmented, doubly robust estimation, and
# `new_aipw()` builds the result its methods return. That result is an `ipw`
# result with one more class in front, so it answers every accessor, both
# presentation modes, and `pool_ipw()` through the methods registered against
# `ipw`. What it does not inherit is the printed form, which names the augmented
# estimator and says that the outcome model was fitted unweighted, and the label
# a pooled set of such results prints under.
#
# The estimates frames below are written out literally, in the shape the
# `new_ipw()` contract documents, for the reason the other result tests give:
# nothing here needs a real estimator.

# ---- fixtures ----------------------------------------------------------------

# Fixed rather than simulated data, so that the deparsed calls the snapshots pin
# never move between runs. The outcome moves with both the exposure and the
# confounder, so the outcome model's coefficients are worth printing.
aipw_data <- function() {
  data.frame(
    x = rep(c(-1.5, -0.5, 0.5, 1.5), each = 5),
    z = rep(c(0, 1), 10),
    y = c(rep(c(0, 1), 7), rep(c(1, 0), 3))
  )
}

# The two models an augmented estimator is built from. The outcome model is
# fitted without weights, which is what separates it from the outcome model of
# an `ipw()` result, and it adjusts for the confounder, as an augmented
# estimator's outcome model ordinarily does.
aipw_models <- function(dat = aipw_data()) {
  list(
    wt_mod = glm(z ~ x, family = binomial(), data = dat),
    outcome_mod = glm(y ~ z + x, family = binomial(), data = dat)
  )
}

aipw_labels <- function() {
  c("rd", "log(rr)", "log(or)")
}

aipw_estimates <- function(
  estimate = c(0.199882, 0.560414, 0.878313),
  std.err = c(0.092425, 0.273519, 0.418661)
) {
  z <- estimate / std.err
  estimates <- data.frame(
    effect = aipw_labels(),
    estimate = estimate,
    std.err = std.err,
    z = z,
    ci.lower = estimate - stats::qnorm(0.975) * std.err,
    ci.upper = estimate + stats::qnorm(0.975) * std.err,
    conf.level = 0.95,
    p.value = 2 * stats::pnorm(-abs(z))
  )
  index <- seq_along(std.err)
  covariance <- 0.9^abs(outer(index, index, "-")) * outer(std.err, std.err)
  dimnames(covariance) <- list(aipw_labels(), aipw_labels())
  attr(estimates, "ipw_vcov") <- covariance
  estimates
}

# The outcome model wrapped with a corrected covariance, the way a fitting
# package attaches the outcome block of its stacked sandwich. It is scaled from
# the model's own so that a table built from the model's covariance would show
# different standard errors.
aipw_wrapped_outcome <- function(mod) {
  new_ipw_model(mod, stats::vcov(mod) * 1.4)
}

# The arguments a fitting package would hand to either constructor, so that an
# `aipw` result and an `ipw` result built from the same pieces can be compared.
aipw_fields <- function(
  estimates = aipw_estimates(),
  effects = "marginal",
  dat = aipw_data()
) {
  mods <- aipw_models(dat)
  list(
    estimand = "ate",
    wt_mod = mods$wt_mod,
    outcome_mod = aipw_wrapped_outcome(mods$outcome_mod),
    estimates = estimates,
    se_method = "mestimation",
    fit = NULL,
    effects = effects
  )
}

aipw_result <- function(...) {
  do.call(new_aipw, aipw_fields(...))
}

# The same result built as a plain `ipw` one, which is what every inherited
# accessor has to agree with.
aipw_as_ipw <- function(...) {
  do.call(new_ipw, aipw_fields(...))
}

# One imputation of the data: a single outcome cell filled in differently, so
# the coefficients and the between-imputation variance move.
aipw_imputed_data <- function(i) {
  dat <- aipw_data()
  dat$y[i] <- 1 - dat$y[i]
  dat
}

aipw_pool_estimate <- function() {
  list(c(0.20, 0.55, 0.90), c(0.30, 0.60, 0.95), c(0.40, 0.65, 1.00))
}

aipw_pool_std_err <- function() {
  list(c(0.10, 0.25, 0.40), c(0.20, 0.30, 0.45), c(0.30, 0.35, 0.50))
}

# Three imputations' results, built with the constructor named.
aipw_pool_fits <- function(constructor = new_aipw) {
  Map(
    function(i, estimate, std.err) {
      fields <- aipw_fields(
        estimates = aipw_estimates(estimate, std.err),
        dat = aipw_imputed_data(i)
      )
      do.call(constructor, fields)
    },
    1:3,
    aipw_pool_estimate(),
    aipw_pool_std_err()
  )
}

heading_index <- function(out, heading) {
  index <- which(out == heading)
  expect_length(index, 1L)
  index[1L]
}

# ---- aipw() ------------------------------------------------------------------

test_that("aipw() dispatches on the weighting object", {
  local_s3_method("aipw", "cg_weight", function(wt_mod, outcome_mod, ...) {
    "dispatched"
  })

  wt_mod <- structure(list(), class = "cg_weight")
  expect_identical(
    dispatch_from_baseenv(aipw, wt_mod, outcome_mod = NULL),
    "dispatched"
  )
})

test_that("aipw() passes its arguments through to the method", {
  local_s3_method("aipw", "cg_weight", function(wt_mod, outcome_mod, ...) {
    list(outcome_mod = outcome_mod, dots = list(...))
  })

  wt_mod <- structure(list(), class = "cg_weight")
  expect_identical(
    dispatch_from_baseenv(aipw, wt_mod, outcome_mod = "outcome", extra = 1),
    list(outcome_mod = "outcome", dots = list(extra = 1))
  )
})

test_that("aipw() errors for an object with no registered method", {
  # There is no default method, so the failure comes from base R's dispatch.
  # Pin that message, since a bare `expect_error()` would also be satisfied by
  # a call that failed before it reached dispatch.
  x <- structure(list(), class = "cg_unregistered")
  expect_error(
    dispatch_from_baseenv(aipw, x, outcome_mod = NULL),
    "no applicable method for 'aipw'"
  )
})

test_that("aipw() mirrors the signature of ipw()", {
  # A package dispatching on a weighting object writes one method shape for
  # both generics, so the first argument is the weighting object in both.
  expect_identical(names(formals(aipw)), c("wt_mod", "outcome_mod", "..."))
  expect_identical(formals(aipw), formals(ipw))
  expect_true("aipw" %in% getNamespaceExports("causalgenerics"))
  expect_true("new_aipw" %in% getNamespaceExports("causalgenerics"))
})

# ---- new_aipw() --------------------------------------------------------------

test_that("new_aipw() returns an ipw result with the aipw class in front", {
  res <- aipw_result()

  expect_identical(class(res), c("aipw", "ipw"))
  expect_s3_class(res, "ipw")
})

test_that("new_aipw() stores the eight fields of new_ipw() in the same order", {
  fields <- aipw_fields()
  res <- aipw_result()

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
  expect_identical(names(res), names(aipw_as_ipw()))
  expect_identical(res$estimand, "ate")
  expect_identical(res$wt_mod, fields$wt_mod)
  expect_identical(res$outcome_mod, fields$outcome_mod)
  expect_identical(res$estimates, fields$estimates)
  expect_identical(res$se_method, "mestimation")
  expect_null(res$fit)
  expect_identical(res$effects, "marginal")
  expect_identical(res$readings, c("marginal", "conditional"))

  # Apart from the class, it is the result `new_ipw()` builds from the same
  # pieces.
  expect_identical(unclass(res), unclass(aipw_as_ipw()))
})

test_that("new_aipw() takes the mode and the readings new_ipw() takes", {
  fields <- aipw_fields(effects = "conditional")
  fields$readings <- "conditional"
  res <- do.call(new_aipw, fields)

  expect_identical(res$effects, "conditional")
  expect_identical(res$readings, "conditional")
})

test_that("new_aipw() makes the checks new_ipw() makes, against its own call", {
  bad_effects <- aipw_fields()
  bad_effects$effects <- "everything"
  expect_error(
    do.call(new_aipw, bad_effects),
    class = "causalgenerics_invalid_argument_effects"
  )

  bad_readings <- aipw_fields(effects = "conditional")
  bad_readings$readings <- "marginal"
  expect_error(
    do.call(new_aipw, bad_readings),
    class = "causalgenerics_invalid_argument_readings"
  )

  bad_estimates <- aipw_fields()
  bad_estimates$estimates <- as.list(aipw_estimates())
  expect_error(
    do.call(new_aipw, bad_estimates),
    class = "causalgenerics_invalid_argument_estimates"
  )

  bad_group <- aipw_fields()
  bad_group$estimates$group <- c(1, 2, 3)
  expect_error(
    do.call(new_aipw, bad_group),
    class = "causalgenerics_invalid_argument_estimates"
  )

  # The refusal names the constructor the caller wrote rather than the one it
  # is built on.
  expect_snapshot(
    error = TRUE,
    new_aipw(
      estimand = "ate",
      wt_mod = NULL,
      outcome_mod = NULL,
      estimates = aipw_estimates(),
      se_method = "mestimation",
      fit = NULL,
      effects = "everything"
    )
  )
  expect_snapshot(
    error = TRUE,
    new_aipw(
      estimand = "ate",
      wt_mod = NULL,
      outcome_mod = NULL,
      estimates = list(),
      se_method = "mestimation",
      fit = NULL
    )
  )
})

test_that("new_ipw() still names itself in its refusals", {
  expect_snapshot(
    error = TRUE,
    new_ipw(
      estimand = "ate",
      wt_mod = NULL,
      outcome_mod = NULL,
      estimates = aipw_estimates(),
      se_method = "mestimation",
      fit = NULL,
      effects = "everything"
    )
  )
})

# ---- print() -----------------------------------------------------------------

test_that("print() names the augmented estimator and the unweighted outcome model", {
  res <- aipw_result()

  expect_snapshot(print(res))

  out <- capture.output(print(res))
  expect_identical(out[[1L]], "Augmented Inverse Probability Weight Estimator")
  expect_match(out, "^Estimand: ATE\\s*$", all = FALSE)
  expect_match(out, "^Effects: marginal", all = FALSE)

  wt_heading <- heading_index(out, "Weight Estimator:")
  outcome_heading <- heading_index(out, "Outcome Model (unweighted):")
  expect_lt(wt_heading, outcome_heading)
  expect_match(out[wt_heading + 1L], "glm(formula = z ~ x", fixed = TRUE)
  expect_match(
    out[outcome_heading + 1L],
    "glm(formula = y ~ z + x",
    fixed = TRUE
  )

  expect_match(out, "^Marginal estimates:$", all = FALSE)
  expect_match(out, "^rd +0\\.199882 ", all = FALSE)

  # The plain heading belongs to the plain estimator.
  expect_false("Outcome Model:" %in% out)
  expect_false("Inverse Probability Weight Estimator" %in% out)
})

test_that("print() writes the conditional table for a conditional aipw result", {
  res <- aipw_result(effects = "conditional")

  expect_snapshot(print(res))

  out <- capture.output(print(res))
  expect_match(out, "^Conditional estimates \\(outcome model\\):$", all = FALSE)
  expect_match(out, "^Effects: conditional", all = FALSE)

  # The printed standard errors are the corrected ones attached to the model.
  mod <- res$outcome_mod
  corrected <- sqrt(diag(vcov(mod)))
  z_row <- out[startsWith(out, "z ")]
  expect_length(z_row, 1L)
  printed <- as.numeric(strsplit(trimws(z_row), " +")[[1]][3])
  expect_equal(printed, unname(corrected[["z"]]), tolerance = 1e-4)
})

test_that("print() on an aipw result writes the tables print() on an ipw one does", {
  # Only the header and the outcome model's heading differ, so everything from
  # the table's heading down is the same text.
  for (effects in c("marginal", "conditional")) {
    aipw_out <- capture.output(print(aipw_result(effects = effects)))
    ipw_out <- capture.output(print(aipw_as_ipw(effects = effects)))
    heading <- if (effects == "marginal") {
      "Marginal estimates:"
    } else {
      "Conditional estimates (outcome model):"
    }
    expect_identical(
      aipw_out[seq(heading_index(aipw_out, heading), length(aipw_out))],
      ipw_out[seq(heading_index(ipw_out, heading), length(ipw_out))]
    )
  }
})

test_that("print() returns an aipw result invisibly", {
  res <- aipw_result()
  returned <- withr::with_output_sink(nullfile(), withVisible(print(res)))
  expect_false(returned$visible)
  expect_identical(returned$value, res)
})

# ---- inherited accessors -----------------------------------------------------

test_that("the accessors answer an aipw result as they answer an ipw one", {
  res <- aipw_result()
  ref <- aipw_as_ipw()

  expect_identical(coef(res), coef(ref))
  expect_identical(names(coef(res)), aipw_labels())
  expect_identical(vcov(res), vcov(ref))
  expect_identical(confint(res), confint(ref))
  expect_identical(confint(res, level = 0.9), confint(ref, level = 0.9))
  expect_identical(as.data.frame(res), as.data.frame(ref))
  expect_identical(
    as.data.frame(res, conf.int = TRUE, exponentiate = TRUE),
    as.data.frame(ref, conf.int = TRUE, exponentiate = TRUE)
  )
  expect_identical(estimand(res), "ate")
  expect_identical(nobs(res), 20L)
  expect_identical(df.residual(res), NA_integer_)
})

test_that("the conditional reading of an aipw result is the unweighted model's", {
  res <- aipw_result()
  ref <- aipw_as_ipw()

  expect_identical(
    coef(res, effects = "conditional"),
    coef(res$outcome_mod)
  )
  expect_identical(
    vcov(res, effects = "conditional"),
    vcov(ref, effects = "conditional")
  )
  expect_identical(
    confint(res, effects = "conditional"),
    confint(ref, effects = "conditional")
  )
  expect_identical(
    as.data.frame(res, effects = "conditional"),
    as.data.frame(ref, effects = "conditional")
  )
})

test_that("as_marginal() and as_conditional() keep the aipw class", {
  res <- aipw_result()

  conditional <- as_conditional(res)
  expect_identical(class(conditional), c("aipw", "ipw"))
  expect_identical(conditional$effects, "conditional")
  expect_identical(coef(conditional), coef(res$outcome_mod))

  expect_identical(as_marginal(conditional), res)
  expect_identical(as_marginal(res), res)
})

test_that("weights() reports the unweighted outcome model as unweighted", {
  # The outcome model of an augmented estimator is fitted without weights, so
  # there are none for it to report. The weights the augmentation is computed
  # with come from the weighting model and are not the outcome model's.
  expect_null(weights(aipw_result()))
})

test_that("model.frame() returns every column of the unweighted outcome model's frame", {
  res <- aipw_result()

  mf <- model.frame(res)
  expect_identical(colnames(mf), c("y", "z", "x"))
  # Selecting the columns drops the `terms` attribute, as it does for an `ipw`
  # result, so the comparison is of everything else.
  expected <- model.frame(res$outcome_mod)
  attr(expected, "terms") <- NULL
  expect_identical(mf, expected)
})

# ---- pool_ipw() --------------------------------------------------------------

test_that("pool_ipw() pools aipw results as it pools ipw ones", {
  aipw_pooled <- pool_ipw(aipw_pool_fits())
  ipw_pooled <- pool_ipw(aipw_pool_fits(new_ipw))

  expect_identical(aipw_pooled$estimates, ipw_pooled$estimates)
  expect_identical(aipw_pooled$pooling, ipw_pooled$pooling)
  expect_identical(aipw_pooled$alternate, ipw_pooled$alternate)
  expect_identical(unclass(aipw_pooled), unclass(ipw_pooled))
  expect_identical(coef(aipw_pooled), coef(ipw_pooled))
  expect_identical(vcov(aipw_pooled), vcov(ipw_pooled))
  expect_identical(confint(aipw_pooled), confint(ipw_pooled))
  expect_identical(as.data.frame(aipw_pooled), as.data.frame(ipw_pooled))
  expect_identical(nobs(aipw_pooled), nobs(ipw_pooled))
  expect_identical(estimand(aipw_pooled), "ate")
})

test_that("pool_ipw() records that it pooled augmented results", {
  pooled <- pool_ipw(aipw_pool_fits())

  expect_identical(class(pooled), c("aipw_pooled", "ipw_pooled"))
  expect_s3_class(pooled, "ipw_pooled")
  expect_false(inherits(pooled, "ipw"))

  # A pool of plain results keeps the plain class.
  expect_identical(class(pool_ipw(aipw_pool_fits(new_ipw))), "ipw_pooled")
})

test_that("pool_ipw() takes a mira of aipw results", {
  mira <- structure(list(analyses = aipw_pool_fits()), class = "mira")
  expect_identical(pool_ipw(mira), pool_ipw(aipw_pool_fits()))
})

test_that("moving a pooled aipw result between readings keeps its class", {
  pooled <- pool_ipw(aipw_pool_fits())

  conditional <- as_conditional(pooled)
  expect_identical(class(conditional), c("aipw_pooled", "ipw_pooled"))
  expect_identical(conditional$effects, "conditional")
  expect_identical(as_marginal(conditional), pooled)
})

test_that("print() names a pooled set of aipw results as augmented", {
  pooled <- pool_ipw(aipw_pool_fits())

  expect_snapshot(print(pooled))
  expect_snapshot(print(as_conditional(pooled)))

  out <- capture.output(print(pooled))
  expect_identical(
    out[[1L]],
    "Pooled Augmented Inverse Probability Weight Estimator"
  )

  # Below the header the summary is the one a plain pool prints.
  plain <- capture.output(print(pool_ipw(aipw_pool_fits(new_ipw))))
  expect_identical(plain[[1L]], "Pooled Inverse Probability Weight Estimator")
  expect_identical(out[-1L], plain[-1L])
})

test_that("pool_ipw() refuses to pool aipw results with plain ipw results", {
  # The two estimators answer the same question under different assumptions,
  # so averaging one with the other describes neither.
  fits <- aipw_pool_fits()
  fits[[2L]] <- aipw_pool_fits(new_ipw)[[2L]]

  expect_error(pool_ipw(fits), class = "causalgenerics_pool_mismatch_estimator")
  expect_error(pool_ipw(fits), class = "causalgenerics_pool_mismatch")

  cnd <- tryCatch(pool_ipw(fits), error = identity)
  expect_identical(cnd$field, "estimator")
  expect_identical(cnd$values, list("aipw", "ipw"))

  expect_snapshot(error = TRUE, pool_ipw(fits))
})

test_that("pool_ipw() refuses a mixed set before it compares the estimands", {
  # The estimator is the first thing the results have to agree on, so a set
  # that mixes the two estimators and also disagrees about the estimand is
  # refused for the estimator.
  fits <- aipw_pool_fits()
  plain <- aipw_pool_fits(new_ipw)[[2L]]
  plain$estimand <- "att"
  fits[[2L]] <- plain

  expect_error(pool_ipw(fits), class = "causalgenerics_pool_mismatch_estimator")

  # Without the mix, the same disagreement is refused for the estimand.
  fits[[2L]] <- aipw_pool_fits()[[2L]]
  fits[[2L]]$estimand <- "att"
  expect_error(pool_ipw(fits), class = "causalgenerics_pool_mismatch_estimand")
})

test_that("pool_ipw() refuses a mixed set arriving as a mira", {
  analyses <- aipw_pool_fits()
  analyses[[3L]] <- aipw_pool_fits(new_ipw)[[3L]]
  mira <- structure(list(analyses = analyses), class = "mira")

  expect_error(pool_ipw(mira), class = "causalgenerics_pool_mismatch_estimator")
})

# ---- refusals from the print methods -----------------------------------------

test_that("print() on an aipw result names its own method in a refusal", {
  # A stored mode the result records no reading of is refused before any of
  # the summary is written, and the refusal names the method the caller
  # reached.
  res <- aipw_result()
  res$readings <- "marginal"
  res$effects <- "conditional"

  expect_error(print(res), class = "causalgenerics_unsupported_reading")
  expect_snapshot(error = TRUE, print(res))

  res$effects <- "everything"
  expect_error(print(res), class = "causalgenerics_invalid_argument_effects")
  expect_snapshot(error = TRUE, print(res))
})

test_that("print() on a pooled aipw result names its own method in a refusal", {
  pooled <- pool_ipw(aipw_pool_fits())
  pooled$effects <- "everything"

  expect_error(print(pooled), class = "causalgenerics_invalid_argument_effects")
  expect_snapshot(error = TRUE, print(pooled))
})
