
summ_dur <- function(post_tte, ages = seq(20, 95, 5)) {
  if (is.null(post_tte)) return(NULL)
  post_tte %>% crossing(Age = ages) %>%
    mutate(dur = 1 / (r0 * exp(Age * ba1))) %>%
    summarise(M = median(dur), L = quantile(dur, 0.025), U = quantile(dur, 0.975), .by = Age)
}


make_tab_qloss <- function(tab_ph, tab_pn, tab_0, ages = seq(50, 100, 10)) {
  bind_rows(
    tab_ph %>% mutate(Base = "Perfect health"),
    tab_pn %>% mutate(Base = "Population norm"),
    tab_0 %>%
      select(Age, disuti_M = dur_M, disuti_L = dur_L, disuti_U = dur_U, starts_with("QL")) %>%
      select(-ends_with("_A")) %>%
      mutate(Base = "Baseline")
  ) %>%
    filter(Age %in% ages) %>%
    relocate(Base, Age) %>%
    mutate(
      Disuti = sprintf("%.0f (%.0f - %.0f)", disuti_M * 365, disuti_L * 365, disuti_U * 365),
      QL00 = sprintf("%.3f (%.3f - %.3f)", QL00_M, QL00_L, QL00_U),
      QL15 = sprintf("%.3f (%.3f - %.3f)", QL15_M, QL15_L, QL15_U),
      QL35 = sprintf("%.3f (%.3f - %.3f)", QL35_M, QL35_L, QL35_U)
    ) %>%
    select(Base, Age, Disuti:QL35)
}


make_fig_qloss <- function(tab_ph, tab_0, ages = seq(50, 90, 5)) {
  dat <- bind_rows(
    tab_ph %>% mutate(Base = "Perfect health"),
    # tab_pn %>% mutate(Base = "Population norm"),
    tab_0 %>%
      select(Age, starts_with("QL")) %>%
      select(-ends_with("_A")) %>%
      mutate(Base = "Baseline")
  ) %>%
    filter(Age %in% ages) %>% 
    relocate(Base, Age) %>% 
    mutate(
      Base = case_when(
        Base == "Baseline" ~ "Pre-HZ baseline",
        T ~ Base
      ),
      Base = factor(Base, c("Perfect health", "Pre-HZ baseline"))
    )

  g_qloss <- ggplot(dat) +
    geom_ribbon(aes(x = Age, ymin = QL35_L, ymax = QL35_U, fill = Base), alpha = 0.5) +
    geom_line(aes(x = Age, y = QL35_M, colour = Base)) +
    facet_wrap(~Base) +
    ylim(c(0, NA)) +
    labs(x = "Age", y = "HZ-related QALY loss") +
    theme(legend.position = "none")
  
  g_qloss
}


vis_tte_bind <- function(file_gs_tte, dur) {
  e <- new.env(); load(file_gs_tte, envir = e); gs <- e$gs
  
  y_dur <- scale_y_continuous("Disutility period, months", breaks = seq(0, 2.5, 0.5),
                              labels = scales::number_format(scale = 12, suffix = " mo."))
  leg_tr <- theme(legend.position = c(1, 1), legend.justification = c(1.1, 1.1))
  
  g_tte <- ggplot(dur, aes(x = Age)) +
    geom_ribbon(aes(ymin = L, ymax = U), alpha = 0.3) +
    geom_line(aes(y = M)) +
    y_dur + scale_x_continuous("Age") +
    coord_cartesian(xlim = c(0, 100), ylim = c(0, 1.5))
  
  ggpubr::ggarrange(
    gs$g_imp + labs(subtitle = "(A) Survival curve, examplar data") + leg_tr,
    gs$g_tte_data + labs(subtitle = "(B) Simulated values") + y_dur + coord_cartesian(ylim = c(0, 1.5)) + leg_tr,
    g_tte + labs(subtitle = "(C) Predicted values"),
    ncol = 1
  )
}