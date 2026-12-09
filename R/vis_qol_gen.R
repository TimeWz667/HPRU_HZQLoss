label_cluster <- function(dat_qol) {
  dat_qol <- dat_qol %>% filter(!is.na(Age))
  ds_nz <- dat_qol %>% filter(EQ5D < 1)
  ds_z  <- dat_qol %>% filter(EQ5D >= 1)
  clu <- kmeans(ds_nz$EQ5D, 2)
  
  if (clu$centers[1] > clu$centers[2]) {
    ds_nz <- ds_nz %>% mutate(cluster = clu$cluster)
  } else {
    ds_nz <- ds_nz %>% mutate(cluster = 3 - clu$cluster)
  }
  bind_rows(ds_nz, ds_z %>% mutate(cluster = 0)) %>%
    arrange(SID, PID, ti) %>%
    mutate(visit = 1:n(), .by = PID)
}


summ_fix_eff <- function(post_qol) {
  if (is.null(post_qol)) return(NULL)
  post_qol %>%
    filter(Model %in% c("C1", "C2")) %>%
    summarise(across(b0, amlu), .by = Model)
}


summ_prop_cluster <- function(data_gen) {
  dat <- data_gen %>% format_qol() %>% label_cluster()
  
  d90 <- dat %>%
    mutate(Intv = ifelse(ti < 90 / 365.25, "< 90", ">= 90")) %>%
    summarise(N = n(), .by = c(cluster, Intv)) %>%
    mutate(Prop = N / sum(N), .by = Intv)
  
  d30 <- dat %>%
    mutate(Intv = case_when(
      ti < 30 / 365.25  ~ "0 mo.",
      ti < 90 / 365.25  ~ "1~3 mo.",
      ti < 180 / 365.25 ~ "4~6 mo.",
      T ~ "7 mo.~"
    )) %>%
    summarise(N = n(), .by = c(cluster, Intv)) %>%
    mutate(Prop = N / sum(N), .by = Intv)
  
  bind_rows(d90, d30)
}


save_qol_panel <- function(file_qol, data_gen, eff_fix, prop_cluster, fig_path, tab_path) {
  colour_sch <- c("0" = "cadetblue1", "1" = "chartreuse2", "2" = "coral")
  labs_cl <- c("0" = "temporarily well", "1" = "mild discomfort", "2" = "severe discomfort")
  
  dat_qol <- read_csv(file_qol) %>% mutate(SID = "Set A", PID = 1:n())
  eff  <- avg_by(eff_fix, "Model")
  prop <- avg_by(prop_cluster, c("cluster", "Intv"))
  
  g_dat <- dat_qol %>% label_cluster() %>%
    mutate(cluster = factor(cluster, c("0", "1", "2"))) %>%
    ggplot() +
    geom_point(aes(x = ti, y = EQ5D, colour = cluster)) +
    scale_colour_manual("", labels = labs_cl, values = colour_sch) +
    scale_y_continuous("EQ-5D score", breaks = seq(-0.5, 1, 0.5)) +
    scale_x_continuous("Time since the onset of rash", breaks = seq(0, 1.25, 0.25),
                       labels = scales::number_format(scale = 12, suffix = " mo."),
                       limits = c(0, 1.25))
  
  g_sim <- data_gen %>%
    filter(ti < disuti) %>%
    label_cluster() %>%
    mutate(cluster = factor(cluster, c("0", "1", "2"))) %>%
    filter(EQ5D < 1, EQ5D >= -0.5) %>%
    ggplot() +
    geom_density(aes(y = EQ5D, fill = cluster, colour = cluster)) +
    geom_hline(data = eff, aes(yintercept = b0_M)) +
    geom_hline(data = eff, aes(yintercept = b0_L), linetype = 2) +
    geom_hline(data = eff, aes(yintercept = b0_U), linetype = 2) +
    geom_text(data = eff, aes(y = b0_L, x = 0, label = sprintf("Fixed effect: %.3f (%.3f, %.3f)", b0_M, b0_L, b0_U)),
              hjust = -0.2, vjust = 1.3) +
    scale_fill_manual("", labels = labs_cl, values = colour_sch) +
    scale_colour_manual("", labels = labs_cl, values = colour_sch) +
    scale_y_continuous("EQ-5D score", breaks = seq(-0.5, 1, 0.5)) +
    scale_x_continuous("Density") +
    theme(legend.position = c(1, 0.2), legend.justification = c(1.2, 0))
  
  g_prop <- prop %>%
    filter(Intv %in% c("0 mo.", "1~3 mo.", "4~6 mo.", "7 mo.~")) %>%
    mutate(cluster = factor(cluster, c("0", "1", "2"))) %>%
    ggplot() +
    geom_bar(aes(x = Intv, y = Prop, fill = cluster), stat = "identity", position = "dodge", width = 0.8) +
    scale_x_discrete("Time since the onset of rash") +
    scale_y_continuous("Proportion in cluster, %", labels = scales::percent) +
    scale_fill_manual("", labels = labs_cl, values = colour_sch) +
    theme(legend.position = c(0, 1), legend.justification = c(-0.2, 1.2))
  
  g <- ggpubr::ggarrange(
    g_dat  + labs(subtitle = "(A)"),
    g_sim  + labs(subtitle = "(B)"),
    g_prop + labs(subtitle = "(C)"),
    nrow = 2, ncol = 2, common.legend = TRUE, legend = "bottom",
    widths = c(5, 3), heights = c(5, 3)
  )
  
  c(
    save_fig(g, file.path(fig_path, "g_qol.png"), 12, 11),
    save_tab(eff,  file.path(tab_path, "tab_qol_fix_eff.csv")),
    save_tab(prop, file.path(tab_path, "tab_qol_prop_cluster.csv"))
  )
}