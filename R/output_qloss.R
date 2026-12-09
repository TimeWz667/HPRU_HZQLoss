
avg_by <- function(df, by) {
  df %>%
    summarise(across(everything(), mean), .by = all_of(by)) %>%
    select(-any_of("Batch"))
}


save_qloss_tabs <- function(tab_age, tab_age_pn, tab_time, folder) {
  c(
    save_tab(tab_time,                file.path(folder, "tab_time_by_batch.csv")),
    save_tab(tab_age,                 file.path(folder, "tab_age_by_batch.csv")),
    save_tab(avg_by(tab_time, "Time"), file.path(folder, "tab_time.csv")),
    save_tab(avg_by(tab_age, "Age"),   file.path(folder, "tab_age.csv")),
    save_tab(avg_by(tab_age_pn, "Age"), file.path(folder, "tab_age_pn.csv"))
  )
}


save_qloss_figs <- function(tab_age, tab_age_pn, folder) {
  unname(c(
    save_figs(vis_qls(tab_age), folder),
    save_figs(vis_qls(tab_age_pn), folder, suffix = "_pn")
  ))
}


save_qloss_summary <- function(tab_age, tab_age_pn, file_qloss_0, file) {
  tab <- make_tab_qloss(avg_by(tab_age, "Age"), avg_by(tab_age_pn, "Age"), read_csv(file_qloss_0))
  save_tab(tab, file)
}


save_tte_bind <- function(dur, file_gs_tte, file) {
  g <- vis_tte_bind(file_gs_tte, avg_by(dur, "Age"))
  save_fig(g, file, width = 9, height = 12)
}
