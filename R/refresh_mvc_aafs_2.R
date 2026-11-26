# NOTES: ####
## Alcohol-involved crash definition: ####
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

# 1. LOAD FARS PERSON DATA ####
# TODO years should be variable. Need to make this a function
# TODO save, and only re-download if not present

print("Downloading fars for years [2014-2025] using rfars package") # if verbose
fars_list <- rfars::get_fars(years = 2014:2024, proceed = TRUE) # 10 years are 100MB # Data lag is slow.
fars_list |> saveRDS("data/rfars_dl_list.rds")

fars_person_tbl <- fars_list$flat |> # flat table has ~880k obs for 10y
  select(
    st_case, year, state, # place and time identifiers
    veh_no, per_no, # vehicle and person numbers
    age, sex, # demographics
    per_typ, # crash position
    inj_sev, # injury severity
  p1:p10) |> # person imputations for alcohol involvement
  as_tibble()

# 2. ...PIVOT TO LONG CRASH-IMPUTATION ####
fars_crash_mi_tbl = fars_person_tbl |> # One row per person... 
  select(year, state, st_case, matches("^p[0-9]{1,2}")) |> 
  pivot_longer(cols = matches("^p[0-9]{1,2}"), names_to = "mi_num", values_to = "mi_bac") |> # ... to one row per person-imputation...  
  group_by(year, state, st_case, mi_num) # ...to one row per crash-imputation

# 3. SUMMARIZE TO CRASH ####
fars_crash_summary_tbl = fars_crash_mi_tbl |> 
  summarize(any_alc_caused = any(mi_bac >= 8, na.rm = T)) |> # 8 = 0.08 g/dL BAC (range 0 to 94 = 0.94 g/DL BAC)    
  group_by(year, state, st_case) |> 
  summarize(pct_alc_caused = mean(any_alc_caused, na.rm = T)) # per-crash imptuation avg of alc_caused crash (0-100%)

# 4. JOIN CRASH CAUSE RESULTS TO DEATHS ####
fars_death_tbl = fars_person_tbl |>
  filter(inj_sev == "Fatal Injury (K)") |> 
  left_join(fars_crash_summary_tbl) |> # adds the alc cause % of the crash
  mutate(age_int = case_when(
    as.character(age) == "Less than One Year" ~ 0, 
    str_detect(as.character(age),"^\\d+ Years?$") ~ as.integer(str_extract(as.character(age),"\\d+")),
    TRUE ~ NA_integer_)) |> 
  mutate(age_range = age_int |> recode_mvc_age_group())
# NOTE above: imputing the fractional cause per crash is same as getting all the ways to deaths per imputation

# 5. MAKE MVC ALC AAF TBL ####
rfars_mvc_aaf_tbl = fars_death_tbl |>   
  group_by(state, year, age_range, sex) |> 
  summarize(n_total = n(), n_alc_att = sum(pct_alc_caused), .groups = "drop") |>   
  mutate(aaf_num = n_alc_att / n_total) |> 
  complete(year, state, age_range, sex, fill = list(aaf_num = 0, n_alc_att = 0, n_total = 0)) |> 
  mutate(across(sex, str_to_lower)) |> 
  mutate(cod_long = "Motor-vehicle traffic crashes") |>   
  filter(!is.na(age_range)) |> filter(!is.na(sex)) |>
  filter(sex %in% c("female", "male")) # case complete counting
rfars_mvc_aaf_tbl |> saveRDS("data/rfars_mvc_aaf_tbl.rds")  

# TODO MDF functionalize these above processes to give more control.

# TESTING ####
## vs. prior calculations ####
mvc_aaf_tbl = readRDS("data/mvc_aaf_tbl.rds")
rfars_mvc_aaf_tbl = readRDS("data/rfars_mvc_aaf_tbl.rds")
mvc_aaf_tbl
rfars_mvc_aaf_tbl

fars_method_compare_tbl = rfars_mvc_aaf_tbl |> 
  left_join(mvc_aaf_tbl |> 
    rename_with(.cols = c(total_n, aaf_num, n_alc_att), .fn = \(x){str_glue("v1_{x}")})) |> 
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
