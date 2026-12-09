library(tidyverse)
library(xtable)
theme_set(theme_bw())


pars_g1 <- bind_rows(
  read_csv(here::here("data", "inputs_r1_post", "stats_ph_tte.csv")),
  read_csv(here::here("data", "inputs_r1_post", "stats_qol_b_uk.csv"))
) %>% 
  relocate(Model, Var) %>% 
  filter(Var != "lp__") %>% 
  mutate(
    Rhat = pmax(Rhat, 1)
  ) %>% 
  data.frame() %>% 
  select(-se_mean) %>% 
  xtable::xtable(caption = "Posterior distribution, G1", label = "tab:post_x_g1")

pars_g1



pars_g2 <- bind_rows(
  read_csv(here::here("data", "inputs_gsk_post", "Summary_tte.csv")),
  read_csv(here::here("data", "inputs_gsk_post", "Summary_qols.csv"))
) %>% 
  relocate(Model, Var) %>% 
  filter(Var != "lp__") %>% 
  filter(SID == "GSK") %>% 
  filter(!startsWith(Var, "bg")) %>% 
  mutate(
    Rhat = pmax(Rhat, 1)
  ) %>% 
  select(-se_mean, -SID) %>% 
  data.frame() %>% 
  xtable::xtable(caption = "Posterior distribution, G2", label = "tab:post_x_g2")

pars_g2



map_gp <- read_csv(here::here("data", "list_studies.csv"))
labs_models <- c(
  C1 = "Model 1: mild discomfort", 
  C2 = "Model 2: severe discomfort",
  PZ = "Model 3: Pr(temporally well)", 
  PC1 = "Model 4: Pr(mild discomfort|not temporally well)"
)



pars_gp <- read_csv(here::here("data", "inputs_r1_post", "stats_qol_b_bg_uk.csv"))


heter_beta <- pars_gp %>% 
  filter(startsWith(Var, "bg")) %>% 
  tidyr::extract(Var, "Gs", "bg\\[(\\d+)\\]", convert = T) %>% 
  left_join(map_gp %>% filter(StudyGroup != "gsk")) %>% 
  arrange(Model, Gs) %>% 
  mutate(
    SID = sprintf("%s %s\n%s", Author, Year, Country),
    SID = ifelse(is.na(Year), "Pooled", SID), 
    SID = factor(SID)
  )



g_heter_beta <- heter_beta %>% 
  select(Model, SID, M = mean, L = `X2.5.`, U = `X97.5.`) %>%
  mutate(Model = factor(Model, levels = names(labs_models))) %>% 
  ggplot(aes(y = SID)) +
  geom_vline(xintercept = 0, linetype = 2) +
  geom_point(aes(x = M)) +
  geom_errorbar(aes(xmin = L, xmax = U), width = 0.3) +
  facet_wrap(.~Model, labeller = labeller(Model = labs_models)) +
  scale_x_continuous("Random-effect term") +
  scale_y_discrete("", limits = rev) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

g_heter_beta


ggsave(g_heter_beta, filename = here::here("docs", "full", paste0("g_qol_heter_g1.png")), width = 7, height = 8)




pars_gp <- read_csv(here::here("data", "inputs_gsk_post", "Summary_qols.csv"))


heter_beta <- pars_gp %>% 
  filter(SID == "GSK") %>% 
  filter(startsWith(Var, "bg")) %>% 
  tidyr::extract(Var, "Gs", "bg\\[(\\d+)\\]", convert = T) %>% 
  select(-SID) %>% 
  left_join(map_gp %>% filter(StudyGroup == "gsk")) %>% 
  arrange(Model, Gs) %>% 
  mutate(
    SID = sprintf("%s %s\n%s", Author, Year, Country),
    SID = ifelse(is.na(Year), "Pooled", SID), 
    SID = factor(SID)
  )



g_heter_beta <- heter_beta %>% 
  select(Model, SID, M = mean, L = `X2.5.`, U = `X97.5.`) %>%
  mutate(Model = factor(Model, levels = names(labs_models))) %>% 
  ggplot(aes(y = SID)) +
  geom_vline(xintercept = 0, linetype = 2) +
  geom_point(aes(x = M)) +
  geom_errorbar(aes(xmin = L, xmax = U), width = 0.3) +
  facet_wrap(.~Model, labeller = labeller(Model = labs_models)) +
  scale_x_continuous("Random-effect term") +
  scale_y_discrete("", limits = rev) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

g_heter_beta


ggsave(g_heter_beta, filename = here::here("docs", "full", paste0("g_qol_heter_g2.png")), width = 7, height = 4)







