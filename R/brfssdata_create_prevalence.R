library(tidyverse)
library(tictoc) # For timing
library(brfssdata) # For BRFSS

# QUESTIONS
# - Calc DRNKDY/WEK/MO seem msising in later years. Where are they? What are they used for?
# - why drop territories? 66 72 78

# FUNCTIONS PROPOSED
# 1 - load_brfss_for_ardi(years)
# 2 - prepare_brfss_ardi_vars()
# 3 - make-prev_

# STEP 1: LOAD BRFSS ####
# Critical BRFSS variables (from CDC instructions)
# _STATE SEX AGE _AGE80 _AGEG5YR ALCDAY5 AVEDRNK2 DRNK3GE5 MAXDRNKS _LLCPWT DRNKANY5 DROCDY3_ _RFBING5 _DRNKDY4 _DRNKWEK _DRNKMO4 _RFDRHV4 _RFDRHV5;
brfss_var_regex = c("_STATE", "SEX", "_AGE80", "_AGEG5YR", "ALCDAY", "AVEDRNK", "DRNK3GE5", "MAXDRNKS", "DRNKANY", "DROCDY", "RFBING", "_LLCPWT") #, "DRNKDY", "DRNKWEK", "DRNKMO", "RFDRHV", "RFDRHV")
# Dropped AGE and DRNKDY/WEK/MO and "RFDRHV", "RFDRHV" for now (?)

map(brfss_var_regex, brfss_vars)
# TODO For QC, spit out some of this table cross walk to a quarto, perhaps
brfss_vars("SEX") |> print(n=Inf)

brfss_correct_year_vars = function(var_tbl, find_year, find_var, replace_var){  
  # Expects table with year,then a var_list. Convoluted. External BRFSS table is better.
  var_tbl |> 
    mutate(var_list = case_when(
      year %in% find_year ~ map(var_list, \(x) str_replace_all(x, find_var, replace_var)), 
      T ~ var_list))
}

brfss_year_var_tbl = tibble(year = 2015:2025, var_list = list(brfss_var_regex)) |> 
  # TODO - some of these are unused in the recent code. Let's discuss w team.
  brfss_correct_year_vars(2018, "SEX", "SEX1") |> 
  brfss_correct_year_vars(2019:2025, "SEX", "_SEX") |> 
  brfss_correct_year_vars(2011:2021, "ALCDAY", "ALCDAY5") |> 
  brfss_correct_year_vars(2022:2025, "ALCDAY", "ALCDAY4") |> 
  brfss_correct_year_vars(2005:2018, "AVEDRNK", "AVEDRNK2") |> 
  brfss_correct_year_vars(2019:2023, "AVEDRNK", "AVEDRNK3") |> 
  brfss_correct_year_vars(2024:2025, "AVEDRNK", "AVEDRNK4") |> 
  # Binge drink DRNK3GE5 is unchanged 2006-2025
  # MAXDRNKS unchanged 2005-2025
  brfss_correct_year_vars(2005:2010, "DRNKANY", "DRNKANY4") |> 
  brfss_correct_year_vars(2011:2021, "DRNKANY", "DRNKANY5") |> 
  brfss_correct_year_vars(2022:2025, "DRNKANY", "DRNKANY6") |> 
  brfss_correct_year_vars(2005:2010, "DROCDY", "DROCDY2_") |> 
  brfss_correct_year_vars(2011:2021, "DROCDY", "DROCDY3_") |> 
  brfss_correct_year_vars(2022:2025, "DROCDY", "DROCDY4_") |> 
  brfss_correct_year_vars(2011:2021, "RFBING", "_RFBING5") |> 
  brfss_correct_year_vars(2022:2025, "RFBING", "_RFBING6")
  
brfss_data_nest_tbl = brfss_year_var_tbl |> 
  mutate(data = map2(year, var_list, \(x,y) read_brfss(x, y, labels = T)))
brfss_data_nest_tbl
brfss_data_nest_tbl |> slice_head(n=1) |> select(data) |> unnest(data)
# Survey design object also works but flags many notes / pitfalls
# brfss_data_tbl = brfss_year_var_tbl |>  
#   mutate(data = map2(year, var_list, \(x,y) brfss_design(x, y, labels = T)))

# Harmonize names
brfss_data_tbl = brfss_data_nest_tbl |> 
  mutate(data = map(data, clean_names)) |> 
  mutate(data = map(data, \(x){x |> rename_with(\(x) {x |> str_remove_all("[0-9]$")})})) |> 
  select(data) |> unnest(data)

# Drop territories and join state name abbr
brfss_data_tbl = brfss_data_tbl |> 
  rename(state_code = state) |> 
  filter(!(state_code %in% c(66, 72, 78))) |> # Drop Guam, PR, Virgin Islands
  left_join(us_fips_tbl |> mutate(state_code = state_code |> as.numeric())) |> 
  select(-state_code)

# STEP 2: CALCULATE DRINKING ####


## 2A Two alc vars ####
brfss_data_tbl = brfss_data_tbl |> 
  mutate(prop_drink_days = case_when( # 777, 888, 999?
    (alcday >= 101) & (alcday <= 107) ~ (alcday-100)/7,
    (alcday >= 201) & (alcday <= 230) ~ (alcday-200)/30,
    alcday == 888 ~ 0,
    T ~ NA_real_
  )) |> 
  mutate(avg_quant_day = case_when(
    (avedrnk >= 1) & (avedrnk <= 30) ~ avedrnk,
    (avedrnk >= 31) & (avedrnk <= 76) ~ 30,
    alcday == 888 ~ 0,
    T ~ NA_integer_
  ))

## 2B Complete cases ####
brfss_data_tbl = brfss_data_tbl |> 
  filter(sex %in% c("Male", "Female")) |> # Drops "Refused" for sex per CDC instructions, even though some prevalance don't require sex.
  drop_na(sex, age8, prop_drink_days, avg_quant_day) # and age, yes? Added age

## 2C (Self-reported) Drinks per day ####
brfss_data_tbl = brfss_data_tbl |> mutate(drinks_per_day_self_report = prop_drink_days * avg_quant_day)
#  QUESTION - where is DPD itself being calculated?

## 2D Weighted drinks per day ####
#  Based on BRFSS upweighting to 73% of national per capita (?) alcohol sales
brfss_data_tbl = brfss_data_tbl |> mutate(drinks_per_day = drinks_per_day_self_report * 2.3166)
brfss_data_tbl |> count(state)
# STEP 3: Prevalence estimates (muliple groups) ####
# /***************************************************************/
# 1. Standardized cut-points
# /* Men: Low >0 to <=2; Medium >2 to <=4; High >4              */
# /* Women: Low >0 to <=1; Medium >1 to <=2; High >2            */
# /***************************************************************/
# /* 2. Corrao et al. (1999,2004) cut-points                    */
# /* Men: Low >=0.1 to <1.8; Medium >=1.8 to <3.6; High >=3.6   */
# /* Women: Low >=0.1 to <1.8; Medium >=1.8 to <3.6; High >=3.6 */
# /***************************************************************/
# /* 3. English and Holman 1995 cut-points                      */
# /* Men: Low >=0.2 to <2.9; Medium >=2.9 to <4.3; High >=4.3   */
# /* Women: Low >=0.2 to <1.4; Medium >=1.4 to <2.9; High >=2.9 */
# /***************************************************************/
# /* 4. Zhao et al. (2017) cut-points                           */
# /* Men: Low >=0.09 to <1.8; Medium >=1.8 to <3.2; High >=3.2  */
# /* Women: Low >=0.09 to <1.8; Medium >=1.8 to <3.2; High >=3.2 */
# /***************************************************************/
# TODO I'd rather do this with a table. Or functions

## A. Standard - Men - 20+ (Chronic) 
## B. Standard - Women - 20+ (Chronic)
## C. Standard - Men - 20-64 (Pneumonia) 
## D. Standard - Women - 20-64 (Pneumonia) 
## E. Standard - Women - 18-44 (Infant deaths)
## F. Corrao - Men - 20+ (Chronic pancreatitis & hep)
## G. Corrao - Men - 20+ (Chronic pancreatitis & hep)
## H. English - Men - 20+ (Gallbladder) 
## I. English - Women - 20+ (Gallbladder)
## J. Zhao - Men - 20+ (Coronary heart disease)
## K. Zhao - Women - 20+ (Coronary heart disease)

make_brfss_prev_tbl = function(brfss_tbl, prev_type, sexes, ages, cut_breaks, cut_include_right){
  # Add cuts
  this_brfss_tbl = brfss_tbl |> 
    filter(age8 %in% ages, sex %in% sexes) |> 
    mutate(alc_group = drinks_per_day |> cut(breaks = cut_breaks, labels = c("abstain", "low", "medium", "high"), right = cut_include_right))

  # Make US table
  us_tbl = this_brfss_tbl |>     
    group_by(sex, alc_group, year) |> 
    count(wt = llcpwt) |> 
    group_by(sex, year) |> 
    mutate(total = sum(n), prev = n/total) |> 
    mutate(prev_type = prev_type) |>
    mutate(state = "US") |> 
    select(prev_type, state, year, alc_group, everything())
  
  state_tbl = this_brfss_tbl |>     
    group_by(state, sex, alc_group, year) |> 
    count(wt = llcpwt) |> 
    group_by(state, sex, year) |> 
    mutate(total = sum(n), prev = n/total) |> 
    mutate(prev_type = prev_type) |>    
    select(prev_type, state, year, alc_group, everything())

  prev_tbl = bind_rows(us_tbl, state_tbl)

  return(prev_tbl)
}

prev_tbl = bind_rows(
  make_brfss_prev_tbl(brfss_data_tbl, "Standardized 20+", "Male", 20:120, cut_breaks = c(-0.01, 0, 2, 4, 70), cut_include_right = T),
  make_brfss_prev_tbl(brfss_data_tbl, "Standardized 20+", "Female", 20:120, cut_breaks = c(-0.01, 0, 1, 2, 70), cut_include_right = T),
  make_brfss_prev_tbl(brfss_data_tbl, "Standardized 20-64", "Male", 20:64, cut_breaks = c(-0.01, 0, 2, 4, 70), cut_include_right = T),
  make_brfss_prev_tbl(brfss_data_tbl, "Standardized 20-64", "Female", 20:64, cut_breaks = c(-0.01, 0, 1, 2, 70), cut_include_right = T),
  make_brfss_prev_tbl(brfss_data_tbl, "Standardized 18-44", "Female", 20:120, cut_breaks = c(-0.01, 0, 1, 2, 70), cut_include_right = T),
  make_brfss_prev_tbl(brfss_data_tbl, "Corrao 20+", c("Male","Female"), 20:120, cut_breaks = c(-0.01, 0.1, 1.8, 3.6, 70), cut_include_right = F),
  make_brfss_prev_tbl(brfss_data_tbl, "English 20+", "Male", 20:120, cut_breaks = c(-0.01, 0.2, 2.9, 4.3, 70), cut_include_right = F),
  make_brfss_prev_tbl(brfss_data_tbl, "English 20+", "Female", 20:120, cut_breaks = c(-0.01, 0.2, 1.4, 2.9, 70), cut_include_right = F),
  make_brfss_prev_tbl(brfss_data_tbl, "Zhao 20+", c("Male","Female"), 20:120, cut_breaks = c(-0.01, 0.09, 1.8, 3.2, 70), cut_include_right = F) 
)
prev_tbl

prev_tbl |> write_csv("data/brfss_prev_recalc_tbl.csv")
prev_tbl |> saveRDS("data/brfss_prev_recalc_tbl.rds")

# Save in wide form
prev_wide_tbl = prev_tbl |> 
  select(prev_type, state, year, sex, alc_group, prev) |> 
  mutate(alc_group = "prev_" |> paste0(alc_group)) |> 
  pivot_wider(names_from = "alc_group", values_from = "prev") |> 
  mutate(sex = sex |> str_to_lower())
prev_wide_tbl |> saveRDS("data/brfss_alcohol_prev_wide_tbl.rds")
 
# readRDS("data/brfss_alcohol_prev_tbl.rds")

## OLD METHOD -  Tag with groups 
# brfss_data_tbl = brfss_data_tbl |>   
#   mutate(standard_group = case_when(
#     sex == "Male" ~ drinks_per_day |> cut(breaks = c(-0.01, 0, 2, 4, 70), labels = c("abstain", "low", "med", "high")),
#     sex == "Female" ~ drinks_per_day |> cut(breaks = c(-0.01, 0, 1, 2, 70), labels = c("abstain", "low", "med", "high")),
#     )) |> 
#   mutate(corrao_group = drinks_per_day |> cut(breaks = c(-0.01, 0.1, 1.8, 3.6, 70), labels = c("abstain", "low", "med", "high"), right = F)) |> 
#   mutate(english_group = case_when(
#     sex == "Male" ~ drinks_per_day |> cut(breaks = c(-0.01, 0.2, 2.9, 4.3, 70), labels = c("abstain", "low", "med", "high"), right = F),
#     sex == "Female" ~ drinks_per_day |> cut(breaks = c(-0.01, 0.2, 1.4, 2.9, 70), labels = c("abstain", "low", "med", "high"), right = F),
#     )) |> 
#   mutate(zhao_group = drinks_per_day |> cut(breaks = c(-0.01, 0.09, 1.8, 3.2, 70), labels = c("abstain", "low", "med", "high"), right = F))

# brfss_data_tbl |> count(standard_group)
# brfss_data_tbl |> count(standard_group, wt = llcpwt)
