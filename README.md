# HPRU_HZQLoss

Quality-adjusted life years (QALYs) lost to herpes zoster (HZ), by age at rash onset, synthesised from heterogeneous HRQoL studies.

## Concept

Estimating the QALY loss from an HZ episode needs two things:

1. **How long the disutility lasts:** the time from rash onset to recovery.
2. **How much quality of life is lost while it lasts:** the EQ-5D trajectory before recovery.

Both vary with age and between studies, and the individual-level data behind them cannot be pooled directly. This repository takes a **generative approach**:

1. **Study-level posteriors.** Each data source was analysed separately (Set A: nine published studies; Set B: four countries). Only posterior summaries leave those analyses.
2. **Synthetic patients.** For each study, synthetic patients are generated from those posteriors, keeping the study's age profile. All synthetic patients share one visit schedule.
3. **Pooled refit.** The pooled models are refitted to the synthetic data. This is repeated over 100 replicates to carry the uncertainty through.
4. **Projection.** QALY loss is projected by age, with different baselines and discount rates.

### Model components

- **Disutility period:** exponential time-to-recovery with an age effect on the rate, `rate = r0 * exp(ba1 * Age)`.
- **QoL during illness:** a three-state description. Observations are split into *temporarily well* (EQ-5D = 1), *mild discomfort* and *severe discomfort* (two clusters found by k-means).
  - Within each state, EQ-5D is modelled with a study-specific time trend.
  - The probability of each state over time is modelled by logistic regression, with separate effects for the first 15 and 30 days.
- **QALY loss:** the integral of (1 − QoL) over the disutility period, undiscounted and discounted at 1.5% and 3.5%.
- **Baselines:** perfect health (EQ-5D = 1) or an age-specific population norm.
- **Sensitivity:** Set A vs Set B (G1 / G2) estimated separately.

The Stan models are in `models/`; see `models/README.md` for which model is used where.

## Running

The analysis is a [`targets`](https://docs.ropensci.org/targets/) pipeline:

```r
targets::tar_make()        # or source("main.R")
targets::tar_visnetwork()  # dependency graph
```

Outputs are written to `docs/gen/tabs/` and `docs/gen/figs/`. The full run fits several hundred Stan models (100 replicates × several fits), so expect hours rather than minutes. Results are cached and only outdated targets re-run.

Requirements: R with `targets`, `tarchetypes`, `rstan`, `tidyverse`, `tidybayes`, `ggpubr`, `here`, `glue`, `readxl`, `lme4`.

## Repository layout

| Path | Role |
|---|---|
| `_targets.R`, `R/` | The pipeline and its functions |
| `models/` | Stan models |
| `data/` | Inputs; see `data/README.md` |
| `scripts/` | Preparation steps outside the pipeline (building `data/inputs_gen/`, posterior tables) |
| `round1/` | **Archived, not run.** Round-1 code that produced the frozen inputs; kept for provenance |
| `scripts_methods/` | Methodological checks (simulation experiments) |
| `docs/` | Outputs |

## Data availability

No individual-level patient data are included. The pipeline starts from study-level posterior summaries in `data/`.

## Use of AI

Claude (Anthropic) was used in this project for:

- **Code review and clean-up:** identifying redundant and legacy code, unused functions and models, and bugs in the pipeline.
- **Refactoring:** moving stand-alone scripts into the `targets` pipeline, reducing single-use targets by writing helper functions, and separating the archived round-1 code into `round1/`.
- **Documentation:** drafting this README and those in `data/`, `models/` and `round1/`.
- **Planning methodological work:** proposing the design of the simulation studies supporting the methods.

Claude was not used to design the statistical models, analyse or interpret the data, or write the results. All AI-assisted changes were reviewed, run and checked by the author, who takes full responsibility for the code and its outputs.

## License

This repository is dual-licensed:

| Content | Licence | File |
|---|---|---|
| Code: `_targets.R`, `main.R`, `R/`, `round1/`, `scripts/`, `scripts_methods/`, `models/` | MIT | [LICENSE](LICENSE) |
| Data, documentation and outputs: `data/` (except `data/external/`), `docs/`, README files | [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/) | [LICENSE-CC-BY-4.0](LICENSE-CC-BY-4.0) |

Third-party reference data in `data/external/` (UK mortality and population statistics, published population norms) remain under their original terms.
