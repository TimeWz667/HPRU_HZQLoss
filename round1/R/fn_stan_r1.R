# Round-1 component (provenance of frozen inputs); not loaded by the main pipeline.

output_posterior <- function(res, tag) {
  tag <- glue::as_glue(tag)
  write_csv(res$Summary, file = here::here("docs", "tabs", "stats_" + tag + ".csv"))
  write_csv(res$Ext, file = here::here("posteriors", "post_" + tag + ".csv"))
  return(here::here("posteriors", "post_" + tag + ".csv"))
}
