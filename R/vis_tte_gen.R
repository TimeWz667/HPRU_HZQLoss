
summ_dur <- function(post_tte, ages = seq(20, 95, 5)) {
  if (is.null(post_tte)) return(NULL)
  post_tte %>% crossing(Age = ages) %>%
    mutate(dur = 1 / (r0 * exp(Age * ba1))) %>%
    summarise(M = median(dur), L = quantile(dur, 0.025), U = quantile(dur, 0.975), .by = Age)
}

vis_tte_bind <- function(file_gs_tte, dur) {
  e <- new.env(); load(file_gs_tte, envir = e); gs <- e$gs
  # g_tte + ggarrange(gs$g_imp, gs$g_tte_data, g_tte) as in the script
}

make_tab_qloss <- function(tab_ph, tab_pn, tab_0) {
  # body of the tab_qloss pipe in the script
}
