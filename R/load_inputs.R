
load_list_studies <- function(file) {
  read_csv(file) %>%
    mutate(Set = ifelse(StudyGroup == "r1", "SetA", "SetB")) %>%
    select(study, Cite, Setting, SID, SIK, Set)
}


load_pars_qol <- function(file, vset = "UK") {
  read_csv(file) %>% filter(VSet == vset)
}


load_pars_tte <- function(file, list_studies, base) {
  list_studies %>%
    select(SID, Set) %>%
    left_join(read_csv(file), relationship = "many-to-many") %>%
    filter(Base == base)
}
