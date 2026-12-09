summ_qls_group <- function(post_qol, post_tte, post_tte_pn, batch, group) {
  if (is.null(post_qol) || is.null(post_tte) || is.null(post_tte_pn)) return(NULL)
  bind_rows(
    summarise_qls(post_qol, post_tte,    batch = batch)$tab_age %>% mutate(Baseline = "PH", Group = group),
    summarise_qls(post_qol, post_tte_pn, batch = batch)$tab_age %>% mutate(Baseline = "PN", Group = group)
  )
}


vis_gloss_groups <- function(tab, tab_all) {
  tab %>%
    filter(Baseline == "PH") %>%
    select(-Batch) %>%
    summarise(across(everything(), mean), .by = c(Age, Baseline, Group)) %>%
    ggplot(aes(x = Age)) +
    geom_ribbon(aes(ymin = QL35_L, ymax = QL35_U, fill = Group), alpha = 0.2) +
    geom_line(aes(y = QL35_M, colour = Group)) +
    geom_ribbon(data = tab_all, aes(ymin = QL35_L, ymax = QL35_U), alpha = 0.2) +
    geom_line(data = tab_all, aes(y = QL35_M)) +
    expand_limits(y = 0) +
    labs(x = "Age", y = "HZ-related QALY loss") +
    theme(legend.position = c(1, 0), legend.justification = c(2, -1))
}


save_gloss_groups <- function(tab_g2, files_r1, tab_age, tab_path, fig_path) {
  # files_r1, in this order: post_qol_b_uk.csv, post_ph_tte.csv, post_pn_tte.csv
  post_r1 <- lapply(files_r1, read_csv)
  tab_g1 <- summ_qls_group(post_r1[[1]], post_r1[[2]], post_r1[[3]], batch = 0, group = "G1")
  tab <- bind_rows(tab_g2, tab_g1)
  
  g <- vis_gloss_groups(tab, avg_by(tab_age, "Age"))
  c(
    save_tab(tab, file.path(tab_path, "tab_age_by_group.csv")),
    save_fig(g, file.path(fig_path, "g_gloss_2g.png"), 7, 4.5)
  )
}