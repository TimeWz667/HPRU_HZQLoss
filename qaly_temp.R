library(ggplot2)
library(data.table)

d = fread("./qaly_temp.txt")
d[, baselabel := dplyr::recode_values(baseline,
    "perfect" ~ "Perfect health",
    "popnorm" ~ "Population norm",
    "preHZ" ~ "Pre-HZ baseline")]
d[, baselabel := factor(baselabel, unique(baselabel))]

ggplot(d) +
    geom_ribbon(aes(x = age, ymin = q15l, ymax = q15h, fill = baseline), alpha = 0.5) +
    geom_line(aes(x = age, y = q15m, colour = baseline)) +
    facet_wrap(~baselabel) +
    ylim(c(0, NA)) +
    labs(x = "Age", y = "HZ-related QALY loss") +
    theme(legend.position = "none")

