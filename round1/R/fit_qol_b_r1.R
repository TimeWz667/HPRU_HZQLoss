# Round-1 component (provenance of frozen inputs); not loaded by the main pipeline.

summarise_qol_bayes <- function(fit, suffix = NA) {
  
  if (is.na(suffix)) {
    suffix <- ""
  } else {
    suffix <- paste0("_", suffix)
  }
  
  #fit <- tar_read(pars_qol_b, 1)
  write_csv(fit$Summary, file = here::here("docs", "tabs", paste0("stats_qol", suffix, ".csv")))
  write_csv(fit$Ext, file = here::here("posteriors", paste0("post_qol", suffix, ".csv")))
  
  write_csv(fit$SummaryBG, file = here::here("docs", "tabs", paste0("stats_qol_bg", suffix, ".csv")))
  write_csv(fit$ExtBG, file = here::here("posteriors", paste0("post_qol_bg", suffix, ".csv")))
  return(here::here("posteriors", paste0("post_qol", suffix, ".csv")))
}
