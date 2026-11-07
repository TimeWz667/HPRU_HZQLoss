library(tidyverse)
library(targets)

theme_set(theme_bw())



for (script in dir("r")) {
  source(here::here("r", script))
}


valid <- which(sapply(1:100, \(i) !(tar_read(post_tte_g2, i) %>% is.null)))



post_qol_g1 <- read_csv(here::here("subset_analysis", "posteriors", "post_qol_b_uk.csv"))

post_tte_g1 <- read_csv(here::here("subset_analysis", "posteriors", "post_ph_tte.csv"))
post_tte_pn_g1 <- read_csv(here::here("subset_analysis", "posteriors", "post_pn_tte.csv"))

summ_qloss_g1 <- summarise_qls(post_qol_g1, post_tte_g1, batch = 0)$tab_age %>% 
  mutate(Baseline = "PH", Group = "G1")
summ_qloss_pn_g1 <- summarise_qls(post_qol_g1, post_tte_pn_g1, batch = 0)$tab_age %>% 
  mutate(Baseline = "PN", Group = "G1")



summ_gloss <- lapply(1:5, \(i) {
  print(i)
  
  post_qol_g2 <- tar_read(post_qol_g2, i)
  post_tte_g2 <- tar_read(post_tte_g2, i)
  post_tte_pn_g2 <- tar_read(post_tte_pn_g2, i)
  
  
  summ_qloss_g2 <- summarise_qls(post_qol_g2, post_tte_g2, batch = i)$tab_age %>% 
    mutate(Baseline = "PH", Group = "G2")
  summ_qloss_pn_g2 <- summarise_qls(post_qol_g2, post_tte_pn_g2, batch = i)$tab_age %>% 
    mutate(Baseline = "PN", Group = "G2")
  
  bind_rows(
    summ_qloss_g2, summ_qloss_pn_g2
  )
}) %>% 
  bind_rows(
    summ_qloss_g1, summ_qloss_pn_g1
  )


summ_gloss %>% write_csv(here::here("out", "summ_gloss_batch_baseline_group.csv"))





summ_gloss_all <- bind_rows(
  read_csv(here::here("docs", "gen", "tabs", "tab_age_pn.csv")) %>% 
    mutate(Baseline = "PN"),
  read_csv(here::here("docs", "gen", "tabs", "tab_age.csv")) %>% 
    mutate(Baseline = "PH")
)


summ_gloss %>% 
  select(-Batch) %>% 
  group_by(Age, Baseline, Group) %>% 
  summarise_all(mean) %>% 
  ggplot(aes(x = Age)) +
  geom_ribbon(aes(ymin = QL35_L, ymax = QL35_U, fill = Group), alpha = 0.2) +
  geom_line(aes(y = QL35_M, colour = Group)) +
  geom_ribbon(data = summ_gloss_all, aes(ymin = QL35_L, ymax = QL35_U), alpha = 0.2) +
  geom_line(data = summ_gloss_all, aes(y = QL35_M)) +
  facet_grid(.~Baseline) +
  expand_limits(y = 0)



