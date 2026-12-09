# Round 1: ARCHIVED, NOT RUN

> **Status: archived. This code is not run in this repository.** It is kept read-only for provenance and peer review. The main pipeline (`_targets.R`) never loads it, and its outputs are used only through the frozen files listed below.

This folder keeps the round-1 code that produced the frozen inputs used by the main pipeline (`_targets.R`). The round-1 repository and raw patient data are not public, so this code is here for provenance and peer review. It cannot be re-run without the private data.

## Contents

| Path | What it is |
|---|---|
| `_targets_r1.R` | Round-1 targets pipeline (restored from git, commit `85220ed~1`). Loads both `R/` and `round1/R/` |
| `R/data_extraction.R` | `get_data_qol`, `get_data_pn`, `get_data_qol_shift`, `get_data_norm`: raw-data extraction |
| `R/data_processing_r1.R` | `calc_timing`, `calc_hazard`, `empirical_surv`, `format_tte`: disutility periods from visits (KM-based fill for censored cases) |
| `R/fit_tte.R` | `fit_tte`: age-dependent TTE model (`models/time2zero_surv_age.stan`) |
| `R/fit_tte_slope.R` | `fit_tte_slope`: regression of `ba1` on `log(r0)` across study-level fits |
| `R/fit_qol_b_r1.R` | `summarise_qol_bayes`: writes QoL posterior draws and summaries |
| `R/fn_stan_r1.R` | `output_posterior`: writes TTE posterior draws and summaries |
| `R/boot_pars.R` | `boot_pars`, `boot_pars_bayes`: joins TTE and QoL posteriors for projection |
| `R/proj_ql.R` | `simulate_ql*`, `summarise_ql*`, `bind_ql_tabs`, ...: QALY-loss projection (perfect health, population norm, baseline) |
| `R/proj_baseline.R` | `get_pars_baseline`: pre-HZ baseline QoL model (for the "Baseline" projection) |
| `R/desc_res_shift.R` | `desc_disuti`: disutility period with vs without baseline shift |
| `R/vis_tte.R` | `visualise_tte`, `output_vis_tte`, `vis_tte_comparing`: TTE figures (the `gs` list in `gs_tte.rdata`) |
| `R/misc_r1.R` | `save_tab_r1`, `save_tabs_r1`: renamed from `save_tab`/`save_tabs` to avoid clashing with `save_tab(df, file)` in `R/` |

Shared functions still live in `R/` and are used by both pipelines: `fit_qol_bayes`, `restructure_stan`, `format_qol`, `amlu`.

## Provenance of frozen inputs

The mapping is inferred from function outputs and file names.

| Frozen file | Produced by |
|---|---|
| `data/inputs_r1_post/stats_ph_tte.csv`, `stats_pn_tte.csv`, `stats_base_tte.csv`, `stats_tte_sub_<SID>.csv` | `fit_tte` + `output_posterior` (summaries) |
| `data/inputs_r1_post/stats_qol_b_*.csv` (incl. `_bg_`, `_orig`/`_uk`, `_sub_<SID>`) | `fit_qol_bayes` + `summarise_qol_bayes` (summaries) |
| `data/inputs_r1_post/stats_tte_slopes.csv` | `fit_tte_slope` across study-level fits |
| `data/inputs_r1_post/summary_qloss_ph_orig.csv`, `summary_qloss_pn_orig.csv` | `boot_pars_bayes` + `simulate_ql*` + `summarise_ql*` |
| `data/inputs_for_gen/post_ph_tte.csv`, `post_pn_tte.csv` | `fit_tte` + `output_posterior` (draws) |
| `data/inputs_for_gen/post_qol_b_uk.csv` | `fit_qol_bayes` + `summarise_qol_bayes` (draws) |
| `data/inputs_for_gen/summary_qloss_0_uk.csv` | `get_data_qol_shift` + `get_pars_baseline` + `simulate_ql_0` + `summarise_ql` |
| `data/inputs_for_gen/gs_tte.rdata` | `visualise_tte` (saved ggplot list) |

The main pipeline uses these files through `data/inputs_gen/` (built by `scripts/1_collect_data.R`) and `data/inputs_for_gen/`.

## Not run

This code is not run as part of this repository and its results are not regenerated here. The frozen files above are the outputs of the original round-1 run in the private repository. `_targets_r1.R` is kept to document how the pieces fit together; it needs the private round-1 data (`data/generated/data_generated_11667.csv`).
