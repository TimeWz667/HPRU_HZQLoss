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

-   [x] Remove old figures: `git rm docs/gen/figs/*_pn_.png`
-   [ ] Guard `summarise_qls()` against failed (NULL) fits
-   [x] By-group analysis as targets (G1 from data/inputs_for_gen posteriors, G2 from post_*_g2, all 100 batches); then delete scripts_post_tar/
-   [x] Delete `scripts/2_vis_results.R` and `scripts/2_vis_qols.R` (both now replaced by targets)
-   [ ] Decide on the 5 remaining unused files in R/ (projection.R, vis_qloss.R, reload_pars.R, vis_qol_t.R, vis_qol_b.R): move to round1/R/ or delete
-   [x] Delete `revive_pars()` from R/gen_analyses.R (only used by the deleted scripts_gen/)
-   [ ] Add `models/README.md`: which .stan file is used by the pipeline, round 1, or the methods work (all kept for peer review)
-   [ ] Remove unused `_targets.R` global `post_path` (keep `root_path`'s `dir.create`, or use `recursive = TRUE` on fig_path/tab_path: it creates docs/gen, the parent of figs/ and tabs/)
-   [ ] Review scripts_methods/, docs/test/, docs/experiments/, docs/full/
-   [x] `git rm --cached models/*.rds`
-   [ ] Add .gitattributes (`* text=auto eol=lf`)
-   [x] Decide whether to track `_targets/meta/meta`: keep tracking (decided 9 Dec); run `tar_prune()` before committing it
-   [ ] Rewrite README.md around `tar_make()`
-   [ ] Optional: scripts/1_collect_data.R and scripts/3_tab_posts.R as targets
