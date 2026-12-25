# NOTES: 
## Alcohol-involved crash definition:
# Crash is alcohol-involved when at least one person (occupant or non-occupant) with a
# person's BAC multiple-imputation value (P1:P10) has BAC >= 0.08 g/dL. Note this is 
# different than CDC's previous code.
#
# BAC multiple imputation:
#   p1:p10 are evaluated separately. P1:P10 is the person-level imputation from FARS. For persons involved
#                                    in the crash (driver/non-occupant)
#                                    A1:A10 (not used here): FYI is the BAC for the crash-level highest driver BAC
#
#   Counts are calculated within each imputation and then averaged across the 10 imputations (mean)
#   (consistent with CDC methods, I tried median too and mean got us within very small rounding margins)
# =====================================================================
# MODIFIED by Mike

source("R/ardi_setup.R")
library(tidyverse)

# refresh_fars_person_tbl = function(state)
# prepare_fars_person_tbl



# CALCULATE FARS MVC AAF TABLE ####

fars_person_tbl = refresh_fars_person_tbl() # a few minutes to refresh
mvc_aaf_tbl = make_mvc_aaf_tbl(fars_person_tbl) # ... or use your own FARS person table. Though this uses imputations
get_mvc_aaf_tbl() # Get MVC AAF tbl (from storage)


# TESTING ####
# TODO Break out into a throw-away (?) script?
# TODO maybe - a quarto report of the current FARS AAFs? With a function to make it after a refresh?
## vs. prior calculations ####
mvc_aaf_tbl = readRDS("data/mvc_aaf_tbl.rds") # went back to 2010
rfars_mvc_aaf_tbl = readRDS("data/FARS/rfars_mvc_aaf_tbl.rds") # 2015 forward

fars_method_compare_tbl = mvc_aaf_tbl |> 
  rename_with(.cols = c(total_n, aaf_num, n_alc_att), .fn = \(x){str_glue("v1_{x}")}) |> 
  left_join(rfars_mvc_aaf_tbl) |> 
  group_by(state, year) |> 
  summarize(across(where(is.numeric), sum), .groups = "drop") |> 
  mutate(aaf_num = n_alc_att / n_total, v1_aaf_num = v1_n_alc_att / v1_total_n)
fars_method_compare_tbl

ggplot(fars_method_compare_tbl, aes(x = year))+
  geom_line(aes(y = aaf_num), color = "blue") + # TODO consider renaming aaf pct
  geom_line(aes(y = v1_aaf_num), color = "light blue")+
  facet_wrap(~state)+
  labs(title = "FARS-based MVC AAFs: V2 vs V1",
    subtitle = "V2 (w imputation) in dark blue, V1 (no imputation) in light blue")
ggsave("testing/MVC AAFs - V2 vs V1 - Nov 2026.png")

