# new_aipw() makes the checks new_ipw() makes, against its own call

    Code
      new_aipw(estimand = "ate", wt_mod = NULL, outcome_mod = NULL, estimates = aipw_estimates(),
      se_method = "mestimation", fit = NULL, effects = "everything")
    Condition
      Error in `new_aipw()`:
      ! `effects` must be a single string, either "marginal" or "conditional".

---

    Code
      new_aipw(estimand = "ate", wt_mod = NULL, outcome_mod = NULL, estimates = list(),
      se_method = "mestimation", fit = NULL)
    Condition
      Error in `new_aipw()`:
      ! `estimates` must be a data frame of effect estimates, since every surface of a result reports from its rows and its columns, but it is <list>.

# new_ipw() still names itself in its refusals

    Code
      new_ipw(estimand = "ate", wt_mod = NULL, outcome_mod = NULL, estimates = aipw_estimates(),
      se_method = "mestimation", fit = NULL, effects = "everything")
    Condition
      Error in `new_ipw()`:
      ! `effects` must be a single string, either "marginal" or "conditional".

# print() names the augmented estimator and the unweighted outcome model

    Code
      print(res)
    Output
      Augmented Inverse Probability Weight Estimator
      Estimand: ATE 
      Effects: marginal (population-averaged) 
      
      Weight Estimator:
        Call: glm(formula = z ~ x, family = binomial(), data = dat) 
      
      Outcome Model (unweighted):
        Call: glm(formula = y ~ z + x, family = binomial(), data = dat) 
      
      Marginal estimates:
              estimate  std.err      z ci.lower ci.upper conf.level p.value  
      rd      0.199882 0.092425 2.1626 0.018732  0.38103       0.95 0.03057 *
      log(rr) 0.560414 0.273519 2.0489 0.024327  1.09650       0.95 0.04047 *
      log(or) 0.878313 0.418661 2.0979 0.057753  1.69887       0.95 0.03591 *
      ---
      Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

# print() writes the conditional table for a conditional aipw result

    Code
      print(res)
    Output
      Augmented Inverse Probability Weight Estimator
      Estimand: ATE 
      Effects: conditional (outcome model) 
      
      Weight Estimator:
        Call: glm(formula = z ~ x, family = binomial(), data = dat) 
      
      Outcome Model (unweighted):
        Call: glm(formula = y ~ z + x, family = binomial(), data = dat) 
      
      Conditional estimates (outcome model):
                   Estimate Std. Error z value Pr(>|z|)
      (Intercept) -0.856460   0.820273 -1.0441   0.2964
      z            1.712920   1.164477  1.4710   0.1413
      x           -0.076935   0.519642 -0.1481   0.8823

# print() names a pooled set of aipw results as augmented

    Code
      print(pooled)
    Output
      Pooled Augmented Inverse Probability Weight Estimator
      Estimand: ATE 
      Effects: marginal (population-averaged) 
      Imputations: 3 
      Complete-data df: 17 
      
      Pooled marginal estimates:
              estimate std.err      t      df  ci.lower ci.upper conf.level p.value  
      rd       0.30000 0.24495 1.2247  9.1975 -0.252304   0.8523       0.95 0.25111  
      log(rr)  0.60000 0.30822 1.9467 14.6302 -0.058406   1.2584       0.95 0.07104 .
      log(or)  0.95000 0.45552 2.0855 15.0250 -0.020781   1.9208       0.95 0.05449 .
      ---
      Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

---

    Code
      print(as_conditional(pooled))
    Output
      Pooled Augmented Inverse Probability Weight Estimator
      Estimand: ATE 
      Effects: conditional (outcome model) 
      Imputations: 3 
      Complete-data df: 17 
      
      Pooled conditional estimates (outcome model):
                  estimate  std.err       t      df ci.lower ci.upper conf.level
      (Intercept) -0.58036  0.83557 -0.6946 13.0469  -2.3848   1.2241       0.95
      z            1.31494  1.15035  1.1431 15.2062  -1.1341   3.7640       0.95
      x           -0.14738  0.62911 -0.2343  6.4818  -1.6594   1.3647       0.95
                  p.value
      (Intercept)  0.4995
      z            0.2707
      x            0.8220

# pool_ipw() refuses to pool aipw results with plain ipw results

    Code
      pool_ipw(fits)
    Condition
      Error in `pool_ipw()`:
      ! The estimator must be the same in every result, but they report "aipw" and "ipw".

# print() on an aipw result names its own method in a refusal

    Code
      print(res)
    Condition
      Error in `print.aipw()`:
      ! This result supports the marginal reading only, so there is no conditional reading of it to report; the package that produced it records the readings it supports when it builds the result.

---

    Code
      print(res)
    Condition
      Error in `print.aipw()`:
      ! `effects` must be a single string, either "marginal" or "conditional".

# print() on a pooled aipw result names its own method in a refusal

    Code
      print(pooled)
    Condition
      Error in `print.aipw_pooled()`:
      ! `effects` must be a single string, either "marginal" or "conditional".

