## Todos

#### Data description

-   [ ] Summary table
-   [ ] Raw QoL calculations

#### First round modelling

-   [ ] Projections, Set 1
-   [ ] Projections, Set 2
-   [ ] Comparison

#### Generative approach, methods

-   [ ] Sample size requirements
-   [x] Validity test

#### Generative approach, results

- [ ] Combined projections 

#### Codebase clean-up

-   [ ] Remove old figures: `git rm docs/gen/figs/*_pn_.png`
-   [ ] Guard `summarise_qls()` against failed (NULL) fits
-   [ ] By-group analysis as targets (G1 from data/inputs_for_gen posteriors, G2 from post_*_g2, all 100 batches); then delete scripts_post_tar/
-   [ ] `scripts/2_vis_qols.R` as targets (g_qol.png); choose data_gen_ph or data_gen_pn for both panels
-   [ ] Delete `scripts/2_vis_results.R` and `scripts/2_vis_qols.R` once replaced
-   [ ] Fix `save_tab` name clash: the new `save_tab(df, file)` in R/misc.R replaced the round-1 `save_tab(ss, key, ...)`; rename the new one (e.g. `write_tab`)
-   [ ] Move round-1 components out of R/ into `round1/R/` (not loaded by `tar_source()`); restore the round-one targets file from git as `round1/_targets_r1.R`; add `round1/README.md` (provenance of data/inputs_r1_post and data/inputs_for_gen; needs private data)
-   [ ] Decide on the older shortfall chain (projection.R, vis_qloss.R, outputing.R, reload_pars.R, vis_qol_t.R) and explore.R, desc.R, vis_qol_b.R: round-1 component or delete
-   [ ] Add `models/README.md`: which .stan file is used by the pipeline, round 1, or the methods work (all kept for peer review)
-   [ ] Remove unused `_targets.R` globals: post_path, root_path
-   [ ] Review scripts_methods/, docs/test/, docs/experiments/, docs/full/
-   [ ] `git rm --cached models/*.rds`
-   [ ] Add .gitattributes (`* text=auto eol=lf`)
-   [ ] Decide whether to track `_targets/meta/meta`
-   [ ] Rewrite README.md around `tar_make()`
-   [ ] Optional: scripts/1_collect_data.R and scripts/3_tab_posts.R as targets
