# data/

Inputs to the analysis. Individual-level patient data are **not** included: the main pipeline starts from study-level posterior summaries, and round 1 (archived in `round1/`) worked from data that are not shared.

## Flow

```
inputs_r1_post/  (Set A: 9 published studies, round-1 posteriors) ─┐
inputs_gsk_post/ (Set B: 4 countries, posterior summaries)        ├─ scripts/1_collect_data.R ─> inputs_gen/ ─> _targets.R
inputs_studies/  (age distribution per study)                      ┘
list_studies.csv ───────────────────────────────────────────────────────────────────────────────────────────────> _targets.R
inputs_for_gen/  (frozen round-1 outputs) ──────────────────────────────────────────────────────────────────────> _targets.R
processed/qol_uk_jitter.csv ────────────────────────────────────────────────────────────────────────────────────> _targets.R
```

## Folders

| Folder / file | Content | Produced by | Used by |
|---|---|---|---|
| `list_studies.csv` | Study register: `SID` (study ID), citation, setting, `StudyGroup` (`r1` = Set A / G1, `gsk` = Set B / G2) | hand-curated | `_targets.R`, `scripts/` |
| `inputs_r1_post/` | Set A posterior summaries: TTE (`stats_ph_tte`, `stats_pn_tte`, `stats_base_tte`, per study `stats_tte_sub_<SID>`), QoL (`stats_qol_b_*`, with `_bg_` = study random effects, `_orig`/`_uk` = original/UK EQ-5D value set, `_sub_<SID>` = per study), TTE slopes (`stats_tte_slopes`) and round-1 QALY-loss summaries | round 1 (`round1/`, not run here) | `scripts/1_collect_data.R`, `scripts/3_tab_posts.R` |
| `inputs_gsk_post/` | Set B posterior summaries for DEU, ESP, ITA and JPN: TTE (`Summary_tte*`), slopes (`Summary_slopes*`), QoL (`Summary_qols*`), age counts (`tab_cnt`) | analysed outside this repository | `scripts/1_collect_data.R`, `scripts/3_tab_posts.R` |
| `inputs_studies/` | Age-group counts (`tab_agp_by_studies`) and visit timing (`tab_t_by_studies`) per Set A study | round 1 | `scripts/1_collect_data.R` (age); visit timing is not used yet (planned for the methods work) |
| `inputs_gen/` | Generator parameters: `pars_qol` (QoL parameters, mean and SD), `pars_tte` (TTE parameters by set and baseline), `prof_a` (age profile per study) | `scripts/1_collect_data.R` | `_targets.R` |
| `inputs_for_gen/` | Frozen round-1 outputs: posterior draws (`post_qol_b_uk`, `post_ph_tte`, `post_pn_tte`), baseline QALY-loss summary (`summary_qloss_0_uk`) and TTE figure panels (`gs_tte.rdata`) | round 1 (see `round1/README.md`) | `_targets.R` (summary table, TTE figure, G1 in the by-group analysis) |
| `processed/` | `qol_uk_jitter.csv`: jittered EQ-5D observations (UK value set) for panel A of `g_qol.png`; population norms (`population_norm*`, `pn_mapped`) | round 1 | `_targets.R` (`qol_uk_jitter.csv` only); the norms are used by round 1 only |
| `external/` | Public reference data: UK mortality and population (`uk_mor`, `uk_pop_*`), published population norms (`raw_pnorm_*`), QALE shortfall (`qale_shortfall`) | downloaded | round 1 only |

## Conventions

- **Sets and groups:** Set A = G1 = round-1 studies (`StudyGroup == "r1"`); Set B = G2 = DEU, ESP, ITA, JPN (`StudyGroup == "gsk"`).
- **Baselines:** `PH` = perfect health (EQ-5D = 1); `PN` = age-specific population norm; `Baseline` = pre-HZ (then-test) baseline, round 1 only.
- **Units:** time in years, age in years.
- Files in `inputs_r1_post/`, `inputs_gsk_post/` and `inputs_for_gen/` are frozen; do not edit by hand. Regenerate `inputs_gen/` with `scripts/1_collect_data.R`.
