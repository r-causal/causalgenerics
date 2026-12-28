# vcov() errors when no covariance was attached

    Code
      vcov(res)
    Condition
      Error in `vcov.ipw()`:
      ! This `ipw` result has no covariance of its effects to report; the package that produced it needs to attach one as the `ipw_vcov` attribute of its `estimates` frame.

# confint() errors on labels the result does not have

    Code
      confint(res, parm = "rr")
    Condition
      Error in `confint.ipw()`:
      ! `parm` must name effects the result reports, which are "rd", "log(rr)", "log(or)".

---

    Code
      confint(res, parm = c("rd", "rr"))
    Condition
      Error in `confint.ipw()`:
      ! `parm` must name effects the result reports, which are "rd", "log(rr)", "log(or)".

# confint() errors on positions the result does not have

    Code
      confint(res, parm = 99)
    Condition
      Error in `confint.ipw()`:
      ! `parm` must index effects the result reports, numbered 1 to 3.

# estimand<-() has no method for a result

    Code
      estimand(res) <- "att"
    Condition
      Error in `estimand<-.default`:
      ! No `estimand<-()` method for an object of class <ipw>.

# vcov() refuses a conditional block labeled for other parameters

    Code
      vcov(res)
    Condition
      Error in `vcov.ipw()`:
      ! The conditional covariance is labeled "theta1", "theta2" and the outcome model reports coefficients named "(Intercept)", "z"; the package that produced the result needs to label the matrix with the coefficient names when it attaches it with `new_ipw_model()`.

# vcov() says a conditional outcome model reports no coefficients

    Code
      vcov(bare)
    Condition
      Error in `vcov.ipw()`:
      ! The conditional covariance is labeled "(Intercept)", "z" and the outcome model reports no coefficients; the package that produced the result needs to label the matrix with the coefficient names when it attaches it with `new_ipw_model()`.

# vcov() refuses to reorder a conditional block whose labels repeat

    Code
      vcov(res)
    Condition
      Error in `vcov.ipw()`:
      ! The conditional covariance is labeled "ab", "ab", "(Intercept)" and the outcome model reports coefficients named "(Intercept)", "ab", "ab"; the matrix is in a different order, and a name that two coefficients share does not say which of them a row belongs to, so the package that produced the result needs to attach the matrix in coefficient order with `new_ipw_model()`.

# vcov() refuses the conditional mode without a corrected block

    Code
      vcov(res)
    Condition
      Error in `vcov.ipw()`:
      ! The conditional reading needs the covariance implied by the joint estimation of the weights and the outcome, and this result's outcome model has none; the package that produced the result can attach one by wrapping the model with `new_ipw_model()`.

# confint() refuses a conditional parm the outcome model lacks

    Code
      confint(res, parm = "rd")
    Condition
      Error in `confint.ipw()`:
      ! `parm` must name coefficients the outcome model reports, which are "(Intercept)", "z".

# confint() refuses the conditional mode without a corrected block

    Code
      confint(res)
    Condition
      Error in `confint.ipw()`:
      ! The conditional reading needs the covariance implied by the joint estimation of the weights and the outcome, and this result's outcome model has none; the package that produced the result can attach one by wrapping the model with `new_ipw_model()`.

# the accessors refuse an effects argument that is not a reading

    Code
      coef(res, effects = "banana")
    Condition
      Error in `coef.ipw()`:
      ! `effects` must be a single string, either "marginal" or "conditional".

---

    Code
      vcov(res, effects = 1)
    Condition
      Error in `vcov.ipw()`:
      ! `effects` must be a single string, either "marginal" or "conditional".

---

    Code
      confint(res, effects = c("marginal", "conditional"))
    Condition
      Error in `confint.ipw()`:
      ! `effects` must be a single string, either "marginal" or "conditional".

# the accessors refuse a stored mode that is not a reading

    Code
      coef(res)
    Condition
      Error in `coef.ipw()`:
      ! `effects` must be a single string, either "marginal" or "conditional".

# the accessors refuse a reading the result does not support

    Code
      coef(res, effects = "conditional")
    Condition
      Error in `coef.ipw()`:
      ! This result supports the marginal reading only, so there is no conditional reading of it to report; the package that produced it records the readings it supports when it builds the result.

---

    Code
      vcov(res, effects = "conditional")
    Condition
      Error in `vcov.ipw()`:
      ! This result supports the marginal reading only, so there is no conditional reading of it to report; the package that produced it records the readings it supports when it builds the result.

---

    Code
      confint(res, effects = "conditional")
    Condition
      Error in `confint.ipw()`:
      ! This result supports the marginal reading only, so there is no conditional reading of it to report; the package that produced it records the readings it supports when it builds the result.

# the accessors refuse the marginal reading the same way

    Code
      coef(res, effects = "marginal")
    Condition
      Error in `coef.ipw()`:
      ! This result supports the conditional reading only, so there is no marginal reading of it to report; the package that produced it records the readings it supports when it builds the result.

---

    Code
      vcov(res, effects = "marginal")
    Condition
      Error in `vcov.ipw()`:
      ! This result supports the conditional reading only, so there is no marginal reading of it to report; the package that produced it records the readings it supports when it builds the result.

---

    Code
      confint(res, effects = "marginal")
    Condition
      Error in `confint.ipw()`:
      ! This result supports the conditional reading only, so there is no marginal reading of it to report; the package that produced it records the readings it supports when it builds the result.

