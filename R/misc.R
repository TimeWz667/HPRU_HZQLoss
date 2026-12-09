amlu <- list(
  A = mean,
  M = median,
  L = \(x) quantile(x, 0.025),
  U = \(x) quantile(x, 0.975)
)

save_tab <- function(df, file) { write_csv(df, file); file }

save_fig <- function(g, file, width, height) {
  ggsave(g, filename = file, width = width, height = height)
  file
}


save_figs <- function(gs, folder, suffix = "", ext = ".png", width = 6, height = 5) {
  vapply(names(gs), \(k) save_fig(gs[[k]], file.path(folder, paste0(k, suffix, ext)), width, height), character(1))
}

