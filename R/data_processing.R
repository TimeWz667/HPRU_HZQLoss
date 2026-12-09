format_qol <- function(df) {
  dat <- df %>% 
    arrange(PID, ti) %>% 
    group_by(PID) %>% 
    filter(!all(EQ5D == 1)) %>% 
    mutate(
      loss = 1 - EQ5D,
      End = cumsum(loss) == sum(loss) & loss == loss[n()],
      EndZeros = End * (loss == 0)
    ) %>% 
    filter(EndZeros == 0) %>% 
    ungroup() %>% 
    select(PID, SID, ti, Age, Agp, EQ5D, loss) %>% 
    mutate(
      Key = 1:n()
    )
  
  return(dat)
}


