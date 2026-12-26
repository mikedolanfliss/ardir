# SETUP ####
library(tidyverse)
library(gtsummary)
source("R/ardi_setup.R")

# FIRST: Prepare Death Data ####
## A) Load deaths (synthetic example) ####
death_tbl = create_synth_death_data(1000000) |> # Create 1M fake records
  mutate(year = sample(2020:2025, size = n(), replace = T)) |> 
  arrange(year)
# TODO consider some NC influenced synthetic data.

## B) Load & join AA CoD classification table ####
ardi_cod_lookup_tbl = fetch_ardi_cod_tbl() # Retrieve from online / TODO Testing
death_aaf_tbl = death_tbl |> assign_ardi_cods(ardi_cod_lookup_tbl) # Label 1M ICD codes with CoD. Seconds.
# TODO save this and other tables inside a package, refresh by function parameter
# (^ in practice this could all be one pipe chain)

# SECOND: Join known direct AAFs ####
## A) Join known / literature / pre-calculated direct AAFs ####
aaf_direct_tbl = fetch_direct_aaf_tbl() |> select(cod_long, direct_aaf_num = aaf_num)
death_aaf_tbl2 = death_aaf_tbl |> left_join(aaf_direct_tbl) |> replace_na(list(direct_aaf_num = 0))
# TODO I don't like ...# variables. Make a second version of this with a single pipe chain.

## B) Join direct MVC AAFs ####
# TODO: Demonstrate REPLACING these better MVC AAFs instead of adding.
# TODO: check if new FARS code generates this same structure
# TODO make vignette
mvc_aaf_tbl = get_mvc_aaf_tbl() |> # Get MVC AAF tbl from storage
  filter(state == "North Carolina") |> 
  expand_age_range() |> 
  filter(year == max(year)) |> 
  select(cod_long, age, sex, mvc_aaf_num = aaf_num) # could do year-specific
death_aaf_tbl3 = death_aaf_tbl2 |> left_join(mvc_aaf_tbl) |> replace_na(list(mvc_aaf_num = 0))

# THIRD: Create / join indirect (RRs/prevalence) AAFs  ####
rr_tbl = fetch_rr_wide_tbl() |> pivot_rr_tbl_long() # TODO could change to a parameter on "get rr table", e.g. tidy = T = long/tidy
brfss_alcohol_prev_tbl = readRDS("data/brfss_alcohol_prev_wide_tbl.rds") |> 
  filter(state == "NC") |> 
  filter(year == max(year))

indirect_aaf_tbl = calc_indirect_aaf(rr_tbl, brfss_alcohol_prev_tbl)
indirect_aaf_tbl |> select(cod_long = cause, year, sex, indirect_total_aaf, indirect_excess_aaf)

death_aaf_tbl4 = death_aaf_tbl3 |> 
  left_join(indirect_aaf_tbl |> 
    filter(year == max(year)) |> 
    select(cod_long = cause, year, sex, indirect_total_aaf, indirect_excess_aaf)) |> 
  replace_na(list(indirect_total_aaf = 0, indirect_excess_aaf = 0))
# TODO MDF can't remember why I approached this in "wide" format instead of building AAF table and joining once.

# FOURTH: Combine all AAFs ####
death_aaf_full_tbl = death_aaf_tbl4 |> 
  mutate(aaf = direct_aaf_num + mvc_aaf_num + indirect_total_aaf) |> # Technically not a sum, but either or. Could case-when.
  arrange(desc(aaf)) |> 
  filter(aaf >= 0) |>   
  left_join(ardi_cod_lookup_tbl |> select(matches("^cod_"))) # join all CoD variables for grouping
  
# TODO here - record level AAF can't be flatted to integer. 
# Process - group and summarize, then uncount.

# DONE! ####
# Death data tagged and ready for counting
death_aaf_full_tbl |> arrange(desc(indirect_excess_aaf))
death_aaf_full_tbl |> arrange(desc(mvc_aaf_num))
# death_aaf_full_tbl |> saveRDS("testing/death_aaf_full_tbl.rds")

# EXAMPLE TABLES ####
# Tables are a two step process. Fractional deaths are first totalled across a group. 
# This can be directly tabulated, or "ungrouped" into implied records and then gtsummary can be used.
## By Cause of Death ####
aaf_cod_tbl = death_aaf_full_tbl |> 
  group_by(cod_long, cod_time_group, cod_disease_group, cod_short, year) |> 
  summarize(
    ex_cods = paste(icd_cod, collapse = ", ") |> str_trunc(width = 20),
    n_records = n(),
    aaf_sum = aaf |> sum() |> as.integer(), .groups = "drop") |> 
  arrange(desc(aaf_sum))
aaf_cod_tbl

# Using gt...
aaf_cod_tbl |> 
  mutate(cod_short = cod_short |> fct_lump_n(n = 20, w = aaf_sum, other_level = "Other CoD")) |> 
  group_by(cod_short) |> summarize(aaf_sum = sum(aaf_sum)) |> 
  select(cod_short, aaf_sum) |> 
  gt::gt()

# Using gtsummary...
aaf_cod_gt = aaf_cod_tbl |>   
  mutate(aaf_sum = aaf_sum |> as.integer()) |> filter(aaf_sum >= 0) |> # Prepare for un-county  
  uncount(aaf_sum) |> # aaf_sum disappears
  select(cod_short, year) |>   
  tbl_summary(by = year) |>   
  add_overall(last = T)
aaf_cod_gt

## By COD time group ####
death_aaf_full_tbl |> 
  group_by(cod_time_group, year) |> 
  summarize(aaf_sum = sum(aaf) |> as.integer()) |> 
  uncount(aaf_sum) |> 
  tbl_summary(by = year) |>   
  add_overall(last = T)

## By sex, etc. ####
death_aaf_full_tbl |> 
  group_by(cod_disease_group, cod_time_group, year, sex) |> 
  summarize(aaf_sum = sum(aaf) |> as.integer()) |> 
  uncount(aaf_sum) |> # duplicates rows per a weight
  tbl_summary(by = year) |>   
  add_overall(last = T)
# NB there are some additive dynamics of doing many groups at once here, given the group-sum-uncount method.

## Weight based table methods ####
death_aaf_full_tbl |> count(cod_disease_group, wt = aaf, sort = T)
