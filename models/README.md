# Stan models

All models are kept for peer review, including those not used by the current pipeline. Time is in years and age in years. In the time-to-event (TTE) models the recovery rate is `r0 * exp(ba1 * Age)`, so the disutility period is 1 / rate.

Compiled `.rds` files are created by `rstan` (`auto_write = TRUE`) and are not tracked.

## Used by the main pipeline (`_targets.R`)

| Model | Called from | What it fits |
|---|---|---|
| `time2zero_age.stan` | `fit_tte_exact()` in `R/gen_fit.R` | Exponential TTE with age effect, **exact** event times |
| `reff_norm_tg.stan` | `fit_qol_bayes()` in `R/fit_qol_b.R` | EQ-5D level within a cluster (C1 mild, C2 severe): normal, intercept `b0`, study-specific time slope `bg[g] * t` |
| `reff_logistic_d.stan` | `fit_qol_bayes()` in `R/fit_qol_b.R` | Probabilities PZ (temporarily well) and PC1 (mild given not well): logistic, intercept `b0`, step effects for the first 15 and 30 days (`bd15`, `bd30`), study random effect `bg[g]` |

## Used by round 1 (`round1/`, archived, not run)

| Model | Called from | What it fits |
|---|---|---|
| `time2zero_surv_age.stan` | `round1/_targets_r1.R` → `fit_tte()` | Exponential TTE with age effect, **interval-censored** (recovery between two visits, `Ts0`–`Ts1`) plus right-censoring (`Ts_Cen`). Produced the round-1 posteriors (`post_ph_tte.csv`, `post_pn_tte.csv`) |

## Used by the methods work (`scripts_methods/`)

| Model | Called from | What it fits |
|---|---|---|
| `time2zero_age.stan` | `exp_refit_biases.R`, `exp_refit_biases_sample_size.R` | Parameter recovery and sample-size checks (same model as the pipeline) |
| `response_shift.stan` | `exp_response_shift.R` | Population-level QoL trajectory: pre-onset level `qol0`, drop `qol_drop`, exponential recovery (`rec`) to `qol0 - qol_diff` |

## Alternative specifications considered (round-1 model development)

Not called by any code in this repository. They document the alternatives compared during round 1; the comparison code is in the private round-1 repository.

**TTE distributions** (interval-censored, age effect; for choosing the TTE distribution):

| Model | Distribution | Age effect |
|---|---|---|
| `t2z_surv_exp.stan` | exponential | `S(t)^exp(ba1 * Age)` (proportional hazards) |
| `t2z_surv_gamma.stan` | gamma | as above |
| `t2z_surv_lognorm.stan` | log-normal | as above |
| `t2z_haz_baseline_exp.stan` | exponential | `exp(ba0 + ba1 * Age)`; `ba0` not identifiable from `r0` (noted in the file) |
| `t2z_haz_baseline_gamma.stan` | gamma | `exp(ba0 + ba1 * Age)` |
| `t2z_haz_baseline_lognorm.stan` | log-normal | `exp(ba0 + ba1 * Age)` |
| `t2z_haz_baseline_weibull.stan` | Weibull | `exp(ba0 + ba1 * Age)` |
| `time2zero.stan` | exponential | none; binary recovered-by-time-t likelihood |
| `time2zero_surv.stan` | exponential | none; interval- and right-censored |

**QoL level and state models** (random-effect variants; the commented-out lines in `fit_qol_bayes()` refer to some of them):

| Model | Form |
|---|---|
| `reff_norm_0.stan` | normal, `b0 + bg[g]` (no time effect) |
| `reff_norm_t.stan` | normal, `b0 + bt * t + bg[g]` (common time slope) |
| `reff_norm_tg_ind.stan` | currently identical to `reff_norm_tg.stan` |
| `reff_logistic_0.stan` | logistic, `b0 + bg[g]` |
| `reff_logistic_t.stan` | logistic, `b0 + bt * t + bg[g]` |
| `reff_logistic_ad.stan` | logistic, `reff_logistic_d` plus quadratic age (`ba1`, `ba2`) |
| `reff_logistic_d_ind.stan` | `reff_logistic_d` without the study random effect; used by `fit_qol_bayes(ind = TRUE)`, which the pipeline does not call |

**QoL clustering** (alternatives to the k-means split into mild/severe clusters):

| Model | Form |
|---|---|
| `k_simplex.stan` | K-component normal mixture |
| `logit_qol_mixture.stan` | two-component normal mixture |
| `soft_k_qol.stan` | soft k-means |
