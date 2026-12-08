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


list_studies <- read_csv(here::here("data", "list_studies.csv"))  %>% 
  mutate(Set = ifelse(StudyGroup == "r1", "SetA", "SetB"))%>% 
  select(study, Cite, Setting, SID, SIK, Set)
list_studies

list_g1 <- list_studies %>% filter(Set == "SetA") %>% pull(SID)
list_g2 <- list_studies %>% filter(Set == "SetB") %>% pull(SID)

root_src <- here::here("data", "inputs_for_gen")

list(
  # Loading Data
  tar_target(file_pars_qol, here::here(input_path, "pars_qol.csv"), format = "file"),
  tar_target(pars_qol, read_csv(file_pars_qol) %>% filter(VSet == "UK")),
  
  tar_target(file_pars_tte, here::here(input_path, "pars_tte.csv"), format = "file"),
  tar_target(pars_tte_all, list_studies %>% select(SID, Set) %>% 
               left_join(read_csv(file_pars_tte), relationship = "many-to-many")),
  
  tar_target(pars_tte_ph, pars_tte_all %>% filter(Base == "PH")),
  tar_target(pars_tte_pn, pars_tte_all %>% filter(Base == "PN")),

  
  tar_target(time_steps, c(seq(7, 28, 7), 60, 90, 180, 270) / 365.25),
  
  tar_target(file_prof_a, here::here(input_path, "prof_a.csv"), format = "file"),
  tar_target(prof_a, read_csv(file_prof_a)),
  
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
  
  tar_target(tab_age_avg,    tab_age    %>% summarise(across(everything(), mean), .by = Age) %>% select(-Batch)),
  tar_target(tab_age_pn_avg, tab_age_pn %>% summarise(across(everything(), mean), .by = Age) %>% select(-Batch)),
  tar_target(tab_time_avg,   tab_time   %>% summarise(across(everything(), mean), .by = Time) %>% select(-Batch)),

  
  # Output
  tar_target(gs_qloss, vis_qls(tab_age)),
  tar_target(gs_qloss_pn, vis_qls(tab_age_pn)),

  tar_target(file_tab_time_batch, write_csv(tab_time, here::here(tab_path, "tab_time_by_batch.csv"))),
  tar_target(file_tab_time,  write_csv(tab_time_avg, here::here(tab_path, "tab_time.csv"))),
  
  tar_target(file_tab_age_batch,  write_csv(tab_age, here::here(tab_path, "tab_age_by_batch.csv"))),
  tar_target(file_tab_age,  write_csv(tab_age_avg, here::here(tab_path, "tab_age.csv"))),
  
  tar_target(file_tab_age_pn,  write_csv(tab_age_pn_avg, here::here(tab_path, "tab_age_pn.csv"))),
  
  tar_target(file_gs_age, {
    for (key in names(gs_qloss)) {
      ggsave(gs_qloss[[key]], filename = here::here(fig_path, paste0(key, fig_ext)), width = 6, height = 5)
    }
    fig_path
  }, format = "file"),
  tar_target(file_gs_age_pn, {
    for (key in names(gs_qloss_pn)) {
      ggsave(gs_qloss_pn[[key]], filename = here::here(fig_path, paste0(key, "_pn_", fig_ext)), width = 6, height = 5)
    }
    fig_path
  }, format = "file"),
  ## sub-models
  # Model fitting
  tar_target(post_qol_g2, fit_qol(data_gen_ph %>% filter(SID %in% list_g2), n_iter, n_warmup, n_attempts = 10), pattern = map(data_gen_ph)),
  tar_target(post_tte_g2, fit_tte_exact(data_gen_ph %>% filter(SID %in% list_g2), n_iter, n_warmup, n_attempts = 10), pattern = map(data_gen_ph)),
  tar_target(post_tte_pn_g2, fit_tte_exact(data_gen_pn %>% filter(SID %in% list_g2), n_iter, n_warmup, n_attempts = 10), pattern = map(data_gen_pn)),

  tar_target(file_qloss_0_r1, here::here("subset_analysis", "docs", "tabs", "summary_qloss_0_uk.csv"), format = "file"),
  tar_target(tab_qloss_summary, make_tab_qloss(tab_age_avg, tab_age_pn_avg, read_csv(file_qloss_0_r1))),
  tar_target(file_tab_qloss_summary, {
    f <- here::here(tab_path, "summary_qloss_uk.csv"); write_csv(tab_qloss_summary, f); f
  }, format = "file"),
  
  tar_target(dur_b, summ_dur(post_tte), pattern = map(post_tte)),
  tar_target(dur, dur_b %>% summarise(across(everything(), mean), .by = Age)),
  tar_target(file_gs_tte_r1, here::here("subset_analysis", "docs", "figs", "gs_tte.rdata"), format = "file"),
  tar_target(g_tte_bind, vis_tte_bind(file_gs_tte_r1, dur)),
  tar_target(file_g_tte_bind, save_fig(g_tte_bind, here::here(fig_path, "g_tte_bind.png"), 9, 12), format = "file")
  
)





