# Round-1 component (provenance of frozen inputs); not loaded by the main pipeline.

# Renamed from save_tabs()/save_tab() to avoid clashing with save_tab(df, file) in R/misc.R.

save_tabs_r1 <- function(ss, prefix = "", folder = NA) {
  require(tidyverse)
  
  if (!is.na(folder)) {
    root <- here::here("docs", "tabs", folder)
    dir.create(root, showWarnings = F)
  } else {
    root <- here::here("docs", "tabs")
  }
  
  if (prefix != "") {
    prefix <- paste0(prefix, "_")
  }
  
  for (key in names(ss)) {
    write_csv(ss[[key]], here::here(root, paste0(prefix, key, ".csv")))
  }
}


save_tab_r1 <- function(ss, key, prefix = "", folder = NA) {
  require(tidyverse)
  
  if (!is.na(folder)) {
    root <- here::here("docs", "tabs", folder)
    dir.create(root, showWarnings = F)
  } else {
    root <- here::here("docs", "tabs")
  }
  
  if (prefix != "") {
    prefix <- paste0(prefix, "_")
  }
  
  write_csv(ss, here::here(root, paste0(prefix, key, ".csv")))
}
