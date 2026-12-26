library(tidyverse)


prev_tbl = readRDS("data/brfss_prev_recalc_tbl.rds") |> ungroup()

ggplot(prev_tbl, aes(year, prev, color = sex, linetype = alc_group))+
  geom_line(se = F)+
  facet_grid(state ~ prev_type)

ggsave("testing/brfss_prev_poster.png", width = 20, height = 100, limitsize = F)

ggplot(prev_tbl |> filter(state == "US"), aes(year, prev, color = sex, linetype = alc_group))+
  geom_line()+
  facet_grid(state ~ prev_type)
