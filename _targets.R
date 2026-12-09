library(targets)
library(tarchetypes)
library(rstan)
library(tidyverse)


tar_option_set(
  packages = c("tibble", "tidyverse", "tidybayes", "rstan", "readxl", "glue", "lme4")
)
options(dplyr.summarise.inform = FALSE)
options(mc.cores = 8)
rstan_options(auto_write = TRUE)
theme_set(theme_bw())


tar_source()


## Root settings

root_path <- here::here("docs", "gen")
dir.create(root_path, showWarnings = F)

fig_path <- here::here("docs", "gen", "figs")
fig_ext <- glue::as_glue(".png")
dir.create(fig_path, showWarnings = F)

tab_path <- here::here("docs", "gen", "tabs")
dir.create(tab_path, showWarnings = F)

post_path <- here::here("posteriors", "gen")
dir.create(post_path, showWarnings = F)


input_path <- here::here("data", "inputs_gen")




## Meta parameters
n_seeds <- 100
n_iter <- 2000
n_warmup <- 1500

tar_option_set(seed = 11667)


root_src <- here::here("data", "inputs_for_gen")

list(
  # Inputs
  tar_target(file_list_studies, here::here("data", "list_studies.csv"), format = "file"),
  tar_target(file_pars_qol,     here::here(input_path, "pars_qol.csv"),   format = "file"),
  tar_target(file_pars_tte,     here::here(input_path, "pars_tte.csv"),   format = "file"),
  tar_target(file_prof_a,       here::here(input_path, "prof_a.csv"),     format = "file"),
  tar_target(file_qloss_0_r1,   here::here(root_src, "summary_qloss_0_uk.csv"), format = "file"),
  tar_target(file_gs_tte_r1,    here::here(root_src, "gs_tte.rdata"),           format = "file"),

  tar_target(list_studies, load_list_studies(file_list_studies)),
  tar_target(list_g2, list_studies %>% filter(Set == "SetB") %>% pull(SID)),
  tar_target(pars_qol, load_pars_qol(file_pars_qol)),
  tar_target(pars_tte_ph, load_pars_tte(file_pars_tte, list_studies, "PH")),
  tar_target(pars_tte_pn, load_pars_tte(file_pars_tte, list_studies, "PN")),
  tar_target(prof_a, read_csv(file_prof_a)),
  tar_target(time_steps, c(seq(7, 28, 7), 60, 90, 180, 270) / 365.25),
  
  
  # Generating Data
  tar_target(seed, runif(n_seeds)),
  tar_target(data_gen_ph, gen_patients(prof_a, time_steps, pars_qol, pars_tte_ph, list_studies, seed = seed), pattern = map(seed)),
  tar_target(data_gen_pn, gen_patients(prof_a, time_steps, pars_qol, pars_tte_pn, list_studies, seed = seed), pattern = map(seed)),
  
  # Model fitting
  tar_target(post_qol, fit_qol(data_gen_ph, n_iter, n_warmup, n_attempts = 10), pattern = map(data_gen_ph)),
  tar_target(post_tte, fit_tte_exact(data_gen_ph, n_iter, n_warmup, n_attempts = 10), pattern = map(data_gen_ph)),
  tar_target(post_tte_pn, fit_tte_exact(data_gen_pn, n_iter, n_warmup, n_attempts = 10), pattern = map(data_gen_pn)),
  
  # Projection
  tar_target(summ_qloss, summarise_qls(post_qol, post_tte, batch = seed), pattern = map(post_qol, post_tte, seed)),
  tar_target(summ_qloss_pn, summarise_qls(post_qol, post_tte_pn, batch = seed), pattern = map(post_qol, post_tte_pn, seed)),

  tar_target(tab_time, summ_qloss$tab_time, pattern = map(summ_qloss)),
  tar_target(tab_age, summ_qloss$tab_age, pattern = map(summ_qloss)),
  tar_target(tab_age_pn, summ_qloss_pn$tab_age, pattern = map(summ_qloss_pn)),
  
  tar_target(dur, summ_dur(post_tte), pattern = map(post_tte)),
  
  # Output - Data vis
  tar_target(file_qol_jitter, here::here("data", "processed", "qol_uk_jitter.csv"), format = "file"),
  tar_target(eff_fix,      summ_fix_eff(post_qol),         pattern = map(post_qol)),
  tar_target(prop_cluster, summ_prop_cluster(data_gen_ph), pattern = map(data_gen_ph)),
  tar_target(file_g_qol,
             save_qol_panel(file_qol_jitter, data_gen_ph, eff_fix, prop_cluster, fig_path, tab_path),
             pattern = head(data_gen_ph, 1), format = "file"),
  
  
  # Output - Q loss
  tar_target(file_tabs_qloss, save_qloss_tabs(tab_age, tab_age_pn, tab_time, tab_path), format = "file"),
  tar_target(file_figs_qloss, save_qloss_figs(tab_age, tab_age_pn, fig_path), format = "file"),
  tar_target(file_tab_qloss_summary, 
             save_qloss_summary(tab_age, tab_age_pn, file_qloss_0_r1, here::here(tab_path, "summary_qloss_uk.csv")), 
             format = "file"),
  tar_target(g_qloss, make_fig_qloss(avg_by(tab_age, "Age"), read_csv(file_qloss_0_r1))),
  tar_target(file_fig_qloss, save_fig(g_qloss, here::here(fig_path, "g_qloss_2.png"), height = 3, width = 6), format = "file"),
  tar_target(file_g_tte_bind, save_tte_bind(dur, file_gs_tte_r1, here::here(fig_path, "g_tte_bind.png")), format = "file"),
  


  # Output - Q loss by groups
  tar_target(post_qol_g2, fit_qol(data_gen_ph %>% filter(SID %in% list_g2), n_iter, n_warmup, n_attempts = 10), pattern = map(data_gen_ph)),
  tar_target(post_tte_g2, fit_tte_exact(data_gen_ph %>% filter(SID %in% list_g2), n_iter, n_warmup, n_attempts = 10), pattern = map(data_gen_ph)),
  tar_target(post_tte_pn_g2, fit_tte_exact(data_gen_pn %>% filter(SID %in% list_g2), n_iter, n_warmup, n_attempts = 10), pattern = map(data_gen_pn)),
    
  # Inputs
  tar_target(files_post_r1, here::here(root_src, c("post_qol_b_uk.csv", "post_ph_tte.csv", "post_pn_tte.csv")), format = "file"),
  
  # Output (after the post_*_g2 fits)
  tar_target(tab_age_g2, summ_qls_group(post_qol_g2, post_tte_g2, post_tte_pn_g2, seed, "G2"),
             pattern = map(post_qol_g2, post_tte_g2, post_tte_pn_g2, seed)),
  tar_target(file_gloss_groups, save_gloss_groups(tab_age_g2, files_post_r1, tab_age, tab_path, fig_path), format = "file")
)
