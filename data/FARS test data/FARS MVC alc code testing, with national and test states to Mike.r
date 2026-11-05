# =====================================================================
# FARS MOTOR-VEHICLE TRAFFIC DEATHS BY ALCOHOL INVOLVEMENT, USING RFARS
#
# Giving us:
#   1. State-year counts and AAFs for all states
#   2. Team Testing States: year-age-sex counts and AAFs for:
#        Rhode Island
#        North Carolina
#        New Mexico
#        Colorado
#   3. A final code to do these calculations for the whole country
#   ~ testing section after to compare CDC AAF's for 2020-2021 for RI, CO, NC, & NM
#
# Alcohol definition:
#   Crash is alcohol-involved when at least one person (occupant or non-occupant) with a
#   person's BAC multiple-imputation value (P1:P10) has BAC >= 0.08 g/dL.
#
# BAC multiple imputation:
#   p1:p10 are evaluated separately. P1:P10 is the person-level imputation from FARS. For persons involved
#                                    in the crash (driver/non-occupant)
#                                    A1:A10 (not used here): FYI is the BAC for the crash-level highest driver BAC
# 
#   Counts are calculated within each imputation and then averaged across the 10 imputations (mean)
#   (consistent with CDC methods, I tried median too and mean got us within very small rounding margins)
# =====================================================================

library(rfars)
library(dplyr)
library(tidyr)
library(stringr)

# =====================================================================
# 1. LOAD FARS DATA (if needed, only do once) ####
# =====================================================================

fars <- rfars::get_fars(
  years = 2015:2024,
  proceed = TRUE
)

# =====================================================================
# 2. CREATE PERSON-LEVEL WORKING DATASET ####
#
# One row = one person involved in a FARS fatal crash.
# =====================================================================

fars_person_tbl <- fars$flat |>
  select(
    year,
    state,
    st_case,
    veh_no,
    per_no,
    age,
    sex,
    per_typ,
    inj_sev,
    p1:p10
  )

# =====================================================================
# 3. CREATE CRASH-LEVEL ALCOHOL FLAGS THEN DATASET
#
# For each crash and each BAC imputation:
#
#   alc_p1 = TRUE if any eligible person has p1 >= 8
#   then the rest of the p1 imputations
#   alc_p10 = TRUE if any eligible person has p10 >= 8
#
# BAC values are stored in hundredths:
#   8 = 0.08 g/dL
#  Dataset: 1 row = 1 death
# =====================================================================

fars_crash_bac_tbl <- fars_person_tbl |>
  group_by(
    year,
    state,
    st_case
  ) |>
  summarise(
    across(
      p1:p10,
      ~ any(.x >= 8, na.rm = TRUE),
      .names = "alc_{.col}"
    ),
    .groups = "drop"
  )

fars_death_tbl <- fars_person_tbl |>
  left_join(
    fars_crash_bac_tbl,
    by = c(
      "year",
      "state",
      "st_case"
    )
  ) |>
  filter(
    inj_sev == "Fatal Injury (K)"
  )

# =====================================================================
# 4. CREATE AGE GROUPS ####
#
# Age and sex refer to the DECEDENT.
# =====================================================================

fars_death_tbl <- fars_death_tbl |>
  mutate(

    age_numeric = case_when(

      as.character(age) == "Less than One Year" ~ 0,

      str_detect(
        as.character(age),
        "^\\d+ Years?$"
      ) ~
        as.numeric(
          str_extract(
            as.character(age),
            "\\d+"
          )
        ),

      TRUE ~ NA_real_
    ),

    age_group = case_when(

      age_numeric >= 0  & age_numeric <= 14 ~ "0-14",
      age_numeric >= 15 & age_numeric <= 19 ~ "15-19",
      age_numeric >= 20 & age_numeric <= 24 ~ "20-24",
      age_numeric >= 25 & age_numeric <= 34 ~ "25-34",
      age_numeric >= 35 & age_numeric <= 44 ~ "35-44",
      age_numeric >= 45 & age_numeric <= 54 ~ "45-54",
      age_numeric >= 55 & age_numeric <= 64 ~ "55-64",
      age_numeric >= 65 ~ "65+",

      TRUE ~ NA_character_
    ),

    age_group = factor(
      age_group,
      levels = c(
        "0-14",
        "15-19",
        "20-24",
        "25-34",
        "35-44",
        "45-54",
        "55-64",
        "65+"
      ),
      ordered = TRUE
    )
  )

# =====================================================================
# 5. CONVERT BAC IMPUTATIONS TO LONG FORMAT ####
#
# Each death appears 10 times: one observation for each BAC imputation.
# Makes next calculations easier to have long format instead of wide
#
# =====================================================================

fars_death_mi_tbl <- fars_death_tbl |>
  pivot_longer(
    cols = alc_p1:alc_p10,
    names_to = "imputation",
    values_to = "alcohol_involved"
  ) |>
  mutate(
    imputation = as.integer(
      str_extract(
        imputation,
        "\\d+"
      )
    )
  )

# =====================================================================
# 6. COUNT DEATHS WITHIN EACH IMPUTATION (ALL STATES) ####
#
#   Gives us baseline understanding of the counts by state, year for each separateimputation
#   year × state × imputation
# =====================================================================

fars_state_year_mi_counts <- fars_death_mi_tbl |>
  group_by(
    year,
    state,
    imputation
  ) |>
  summarise(

    total_deaths = n(),

    alcohol_deaths = sum(
      alcohol_involved,
      na.rm = TRUE
    ),

    nonalcohol_deaths = sum(
      !alcohol_involved,
      na.rm = TRUE
    ),

    .groups = "drop"
  )

# =====================================================================
# 7. AVERAGE COUNTS ACROSS THE 10 IMPUTATIONS ####
#
# Total deaths remain integer counts.
# Alcohol and non-alcohol counts may be fractional because they are
# averages across the 10 completed BAC datasets. Follows CDC methods, and
# the FARS methods taking the 10 imputated estimates, then averaging the 10
# imputation counts to get final estimated alcohol deaths (then the AAF)
# =====================================================================

fars_state_year_tbl <- fars_state_year_mi_counts |>
  group_by(
    year,
    state
  ) |>
  summarise(

    total_deaths = first(total_deaths),

    alcohol_deaths = mean(
      alcohol_deaths
    ),

    nonalcohol_deaths = mean(
      nonalcohol_deaths
    ),

    .groups = "drop"
  ) |>
  mutate(

    aaf = alcohol_deaths /
      total_deaths,

    alcohol_pct = aaf * 100
  ) |>
  arrange(
    state,
    year
  )

# =====================================================================
# 8. QC: SEE IF STATE-YEAR COUNTS ADD UP ####
#
# We want: no rows
# =====================================================================

state_year_count_check <- fars_state_year_tbl |>
  mutate(
    difference =
      alcohol_deaths +
      nonalcohol_deaths -
      total_deaths
  ) |>
  filter(
    abs(difference) > 0.000001
  )

print(state_year_count_check)


# =====================================================================
# 9. VIEW THE STATE-YEAR RESULTS ####
# =====================================================================

View(fars_state_year_tbl)

# =====================================================================
# 10. NOW LET'S DOUBLE CHECKING OUR LIL TEAM STATES  ####
#    THEN JUST KEEP TEAM STATES AND VALID AGE AND SEX VALUES
# =====================================================================

selected_states <- c(
  "Rhode Island",
  "North Carolina",
  "New Mexico",
  "Colorado"
)

selected_state_death_mi_tbl <- fars_death_mi_tbl |>
  filter(
    state %in% selected_states,
    !is.na(age_group),
    sex %in% c(
      "Male",
      "Female"
    )
  )

# =====================================================================
# 11. COUNTING DEATHS WITHIN EACH IMPUTATION FOR TEAM STATES BY DEMOGRAPHICS ####
#
# Unit:
#   state × year × age group × sex × imputation
# =====================================================================

selected_state_age_sex_mi_counts <-
  selected_state_death_mi_tbl |>
  group_by(
    state,
    year,
    age_group,
    sex,
    imputation
  ) |>
  summarise(

    total_deaths = n(),

    alcohol_deaths = sum(
      alcohol_involved,
      na.rm = TRUE
    ),

    nonalcohol_deaths = sum(
      !alcohol_involved,
      na.rm = TRUE
    ),

    .groups = "drop"
  )


# =====================================================================
# 12. AVERAGE COUNTS ACROSS IMPUTATIONS  ####
#     This is where we take the average across the 10 imputations 
#     
# =====================================================================

selected_state_age_sex_tbl <-
  selected_state_age_sex_mi_counts |>
  group_by(
    state,
    year,
    age_group,
    sex
  ) |>
  summarise(

    total_deaths = first(total_deaths),

    alcohol_deaths = mean(
      alcohol_deaths
    ),

    nonalcohol_deaths = mean(
      nonalcohol_deaths
    ),

    .groups = "drop"
  )

# =====================================================================
# 13. MAKING SURE TO ADD ZERO-DEATH CELLS ####
#
#  Every selected state/year receives: 8 age groups × 2 sexes = 16 rows
#
# =====================================================================

selected_state_age_sex_tbl <-
  selected_state_age_sex_tbl |>
  complete(

    nesting(
      state,
      year
    ),

    age_group = factor(
      c(
        "0-14",
        "15-19",
        "20-24",
        "25-34",
        "35-44",
        "45-54",
        "55-64",
        "65+"
      ),
      levels = c(
        "0-14",
        "15-19",
        "20-24",
        "25-34",
        "35-44",
        "45-54",
        "55-64",
        "65+"
      ),
      ordered = TRUE
    ),

    sex = c(
      "Male",
      "Female"
    ),

    fill = list(
      total_deaths = 0,
      alcohol_deaths = 0,
      nonalcohol_deaths = 0
    )
  ) |>

  mutate(

    aaf = case_when(
      total_deaths > 0 ~
        alcohol_deaths /
          total_deaths,

      TRUE ~ NA_real_
    ),

    alcohol_pct = case_when(
      total_deaths > 0 ~
        aaf * 100,

      TRUE ~ NA_real_
    )
  ) |>

  arrange(
    state,
    year,
    age_group,
    sex
  )


# =====================================================================
# 14. QC: EACH STATE-YEAR SHOULD HAVE 16 ROWS ####
#
# 8 age groups × 2 sexes = 16
#
# We want zero rows here
# =====================================================================

selected_state_row_check <-
  selected_state_age_sex_tbl |>
  count(
    state,
    year,
    name = "n_rows"
  ) |>
  filter(
    n_rows != 16
  )

print(selected_state_row_check)


# =====================================================================
# 15. QC: COUNTS MUST ADD UP ####
#
# Expected result: ZERO rows
# =====================================================================

selected_state_count_check <-
  selected_state_age_sex_tbl |>
  mutate(
    difference =
      alcohol_deaths +
      nonalcohol_deaths -
      total_deaths
  ) |>
  filter(
    abs(difference) > 0.000001
  )

print(selected_state_count_check)


# =====================================================================
# 16. VIEW ALL FOUR TEST DUMMY TEAM STATES (OVERALL COUNTS) ####
# =====================================================================

View(selected_state_age_sex_tbl)

# =====================================================================
# 17. CREATE STATE-SPECIFIC TABLES & VIEW RESULTS ####
# # (look year by year and compare with ARDI too for 2020-2021, RI and CO accurate)
#     It is expected there could be some variation with our output and the CDC (just a few cases) if they were re-classified or added
#     or removed from the FARS or alcohol-specific counts. Should be very close though. 
# =====================================================================

ri_age_sex_tbl <- selected_state_age_sex_tbl |>
  filter(
    state == "Rhode Island"
  )

nc_age_sex_tbl <- selected_state_age_sex_tbl |>
  filter(
    state == "North Carolina"
  )

nm_age_sex_tbl <- selected_state_age_sex_tbl |>
  filter(
    state == "New Mexico"
  )

co_age_sex_tbl <- selected_state_age_sex_tbl |>
  filter(
    state == "Colorado"
  )

View(ri_age_sex_tbl)

View(nc_age_sex_tbl)

View(nm_age_sex_tbl)

View(co_age_sex_tbl)


# =====================================================================
# 18. EXPORT ####
# =====================================================================

write.csv(
  fars_state_year_tbl,
  "FARS_alcohol_deaths_state_year_2015_2024.csv",
  row.names = FALSE
)

write.csv(
  selected_state_age_sex_tbl,
  "FARS_alcohol_deaths_selected_states_age_sex_2015_2024.csv",
  row.names = FALSE
)


# =====================================================================
# 19. TEAM TESTING STATES × YEAR ####
#
# Create annual totals for RI, NC, NM, and CO so we can double check our data
#
# =====================================================================

selected_state_year_tbl <- fars_state_year_tbl |>
  filter(
    state %in% c(
      "Rhode Island",
      "North Carolina",
      "New Mexico",
      "Colorado"
    )
  ) |>
  arrange(
    state,
    year
  )

View(selected_state_year_tbl)

# ============================================================
# IF WE ARE READY..... THEN ####
# AGE × SEX × YEAR ALCOHOL-ATTRIBUTABLE DEATHS — FOR ALL STATES??
# ============================================================

# Count deaths separately within each BAC imputation

fars_state_age_sex_mi_counts <- fars_death_mi_tbl |>
  filter(
    !is.na(age_group),
    sex %in% c(
      "Male",
      "Female"
    )
  ) |>
  group_by(
    state,
    year,
    age_group,
    sex,
    imputation
  ) |>
  summarise(

    total_deaths = n(),

    alcohol_deaths = sum(
      alcohol_involved,
      na.rm = TRUE
    ),

    nonalcohol_deaths = sum(
      !alcohol_involved,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

# ============================================================
# TAKES COMBINED MEAN ESTIMATE ACROSS THE 10 BAC IMPUTATIONS ####
# Chat GPT generated this portion
# ============================================================

state_year_combinations <- fars_state_age_sex_tbl |>
  distinct(
    state,
    year
  )

fars_state_age_sex_tbl <- fars_state_age_sex_tbl |>
  right_join(
    expand_grid(
      state_year_combinations,
      
      age_group = factor(
        c(
          "0-14",
          "15-19",
          "20-24",
          "25-34",
          "35-44",
          "45-54",
          "55-64",
          "65+"
        ),
        levels = c(
          "0-14",
          "15-19",
          "20-24",
          "25-34",
          "35-44",
          "45-54",
          "55-64",
          "65+"
        ),
        ordered = TRUE
      ),
      
      sex = c(
        "Male",
        "Female"
      )
    ),
    by = c(
      "state",
      "year",
      "age_group",
      "sex"
    )
  ) |>
  
  mutate(
    
    total_deaths = replace_na(
      total_deaths,
      0
    ),
    
    alcohol_deaths = replace_na(
      alcohol_deaths,
      0
    ),
    
    nonalcohol_deaths = replace_na(
      nonalcohol_deaths,
      0
    ),
    
    aaf = case_when(
      total_deaths > 0 ~
        alcohol_deaths / total_deaths,
      TRUE ~ NA_real_
    ),
    
    alcohol_pct = case_when(
      total_deaths > 0 ~
        aaf * 100,
      TRUE ~ NA_real_
    )
  ) |>
  
  arrange(
    state,
    year,
    age_group,
    sex
  )

write.csv(
  fars_state_age_sex_tbl,
  "FARS_state_age_sex_2015_2024.csv",
  row.names = FALSE
)

# ============================================================
# QC CHECK! With 50 states + DC there should be 8160 rows ####
# ============================================================
nrow(fars_state_age_sex_tbl)


##  ====================================================================
##  CHAT GPT CREATED CODE THAT VALIDATES OUR NEW 2020-2021 OUTPUTS AGAINST CDC ARDI
##  GENERATED 10/7/26 TO HELP DOUBLE CHECK RESULTS, I COPY/PASTED OUR STATES MVC AAF OUTPUTS
##  THEN HAD CHAT GENERATE THE CODE BY HARD CODING IN THOSE ESTIMATES AND COMPARING IT TO THE 
##  ABOVE CODE OUTPUT. IT IS EXPECTED THERE COULD BE MINIMAL DIFFERENCES (ROUNDING) OR MAYBE SLIGHTLY
##  BIGGER DIFFERENCES FROM CASE RECLASSIFICATIONS, ADDITIONS, REMOVALS
### =====================================================================
# 
# 20. VALIDATE 2020-2021 AAFs AGAINST CDC ARDI
#
# Test states:
#   Rhode Island
#   North Carolina
#   New Mexico
#   Colorado
#
# Uses the existing all-state age × sex results.
# No need to repeat crash classification or BAC MI calculations.
#
# CDC AAFs are pooled 2020-2021 estimates, so first pool the
# 2020 and 2021 death counts and then calculate the pooled AAF.
# =====================================================================


# ---------------------------------------------------------------------
# 20A. POOL OUR 2020-2021 ESTIMATES ####
# ---------------------------------------------------------------------

validation_2020_2021 <- fars_state_age_sex_tbl |>
  filter(
    state %in% c(
      "Rhode Island",
      "North Carolina",
      "New Mexico",
      "Colorado"
    ),
    year %in% c(2020, 2021)
  ) |>
  group_by(
    state,
    age_group,
    sex
  ) |>
  summarise(

    total_deaths = sum(
      total_deaths
    ),

    alcohol_deaths = sum(
      alcohol_deaths
    ),

    nonalcohol_deaths = sum(
      nonalcohol_deaths
    ),

    .groups = "drop"
  ) |>
  mutate(
    our_aaf = case_when(
      total_deaths > 0 ~
        alcohol_deaths / total_deaths,

      TRUE ~ NA_real_
    )
  )


# ---------------------------------------------------------------------
# 20B. ENTER CDC ARDI 2020-2021 MVC AAFs ####
# TODO MDF - yikes, read a table! Or at least use tribble
#
# Values are ordered within each state:
#   Male:   0-14 through 65+
#   Female: 0-14 through 65+
# ---------------------------------------------------------------------

cdc_aaf_2020_2021 <- tibble(

  state = rep(
    c(
      "Rhode Island",
      "North Carolina",
      "New Mexico",
      "Colorado"
    ),
    each = 16
  ),

  sex = rep(
    c(
      rep("Male", 8),
      rep("Female", 8)
    ),
    times = 4
  ),

  age_group = rep(
    c(
      "0-14",
      "15-19",
      "20-24",
      "25-34",
      "35-44",
      "45-54",
      "55-64",
      "65+"
    ),
    times = 8
  ),

  cdc_aaf = c(

    # ================================================================
    # RHODE ISLAND
    # ================================================================

    # Male
    0.000,
    0.190,
    0.680,
    0.680,
    0.670,
    0.610,
    0.440,
    0.100,

    # Female
    0.000,
    0.780,
    0.500,
    1.000,
    1.000,
    0.500,
    0.030,
    0.130,


    # ================================================================
    # NORTH CAROLINA
    # ================================================================

    # Male
    0.280,
    0.270,
    0.410,
    0.430,
    0.440,
    0.410,
    0.330,
    0.190,

    # Female
    0.290,
    0.200,
    0.290,
    0.340,
    0.360,
    0.260,
    0.240,
    0.100,


    # ================================================================
    # NEW MEXICO
    # ================================================================

    # Male
    0.130,
    0.390,
    0.640,
    0.490,
    0.390,
    0.500,
    0.310,
    0.260,

    # Female
    0.220,
    0.250,
    0.570,
    0.420,
    0.480,
    0.410,
    0.240,
    0.180,


    # ================================================================
    # COLORADO
    # ================================================================

    # Male
    0.190,
    0.300,
    0.490,
    0.450,
    0.470,
    0.430,
    0.240,
    0.180,

    # Female
    0.040,
    0.330,
    0.470,
    0.550,
    0.290,
    0.230,
    0.290,
    0.120
  )
)


# ---------------------------------------------------------------------
# 20C. COMPARE OUR AAFs WITH CDC ####
# ---------------------------------------------------------------------
cdc_aaf_comparison <- validation_2020_2021 |>
  left_join(
    cdc_aaf_2020_2021,
    by = c(
      "state",
      "age_group",
      "sex"
    )
  ) |>
  mutate(
    difference = our_aaf - cdc_aaf,
    absolute_difference = abs(difference)
  ) |>
  arrange(
    state,
    sex,
    age_group
  )

View(cdc_aaf_comparison)


# ---------------------------------------------------------------------
# 20D. AGREEMENT STATISTICS BY STATE ####
# ---------------------------------------------------------------------

cdc_aaf_agreement <- cdc_aaf_comparison |>
  group_by(
    state
  ) |>
  summarise(

    n_groups = sum(
      !is.na(our_aaf) &
      !is.na(cdc_aaf)
    ),

    mean_absolute_difference =
      mean(
        absolute_difference,
        na.rm = TRUE
      ),

    max_absolute_difference =
      max(
        absolute_difference,
        na.rm = TRUE
      ),

    correlation =
      cor(
        our_aaf,
        cdc_aaf,
        use = "complete.obs"
      ),

    exact_to_2dp =
      sum(
        round(our_aaf, 2) ==
          round(cdc_aaf, 2),
        na.rm = TRUE
      ),

    within_01 =
      sum(
        absolute_difference <= .01,
        na.rm = TRUE
      ),

    within_02 =
      sum(
        absolute_difference <= .02,
        na.rm = TRUE
      ),

    within_05 =
      sum(
        absolute_difference <= .05,
        na.rm = TRUE
      ),

    .groups = "drop"
  )


print(cdc_aaf_agreement)


write.csv(
  cdc_aaf_agreement,
  "CDC_MVC_AAF_agreement_by_state_2020_2021.csv",
  row.names = FALSE
)