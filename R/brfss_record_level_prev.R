library(tidyverse)
library(httr2)
library(tictoc)
library(rvest)
library(janitor)
library(haven) # to read SAS

# About data: https://data.cdc.gov/Behavioral-Risk-Factors/Behavioral-Risk-Factor-Surveillance-System-BRFSS-H/dttw-5yxu/about_data 
# Full data CSV endpoint. Probably BIG. # https://data.cdc.gov/api/v3/views/dttw-5yxu/query.csv (3M records unless filtered)
# Details: https://dev.socrata.com/foundry/data.cdc.gov/dttw-5yxu
# Full data download: https://data.cdc.gov/api/v3/views/dttw-5yxu/export.csv?accessType=DOWNLOAD&app_token=bHWsGtRFRP9x8Hl8lYivqM1hQ

# brfss_request_url example = "https://data.cdc.gov/api/v3/views/dttw-5yxu/query.csv?app_token=YOUR_APP_TOKEN"
# Pulled from: https://data.cdc.gov/Behavioral-Risk-Factors/Behavioral-Risk-Factor-Surveillance-System-BRFSS-P/dttw-5yxu/explore/query/SELECT%0A%20%20%60year%60%2C%0A%20%20%60locationabbr%60%2C%0A%20%20%60locationdesc%60%2C%0A%20%20%60class%60%2C%0A%20%20%60topic%60%2C%0A%20%20%60question%60%2C%0A%20%20%60response%60%2C%0A%20%20%60break_out%60%2C%0A%20%20%60break_out_category%60%2C%0A%20%20%60sample_size%60%2C%0A%20%20%60data_value%60%2C%0A%20%20%60confidence_limit_low%60%2C%0A%20%20%60confidence_limit_high%60%2C%0A%20%20%60display_order%60%2C%0A%20%20%60data_value_unit%60%2C%0A%20%20%60data_value_type%60%2C%0A%20%20%60data_value_footnote_symbol%60%2C%0A%20%20%60data_value_footnote%60%2C%0A%20%20%60datasource%60%2C%0A%20%20%60classid%60%2C%0A%20%20%60topicid%60%2C%0A%20%20%60locationid%60%2C%0A%20%20%60breakoutid%60%2C%0A%20%20%60breakoutcategoryid%60%2C%0A%20%20%60questionid%60%2C%0A%20%20%60responseid%60%2C%0A%20%20%60geolocation%60%0AORDER%20BY%0A%20%20%60year%60%20DESC%20NULL%20FIRST%2C%0A%20%20%60locationabbr%60%20ASC%20NULL%20LAST%2C%0A%20%20%60display_order%60%20ASC%20NULL%20LAST/page/filter
# read_csv("creds/cred_tbl.csv") # cred test

# brfss_request_url = "https://data.cdc.gov/api/v3/views/dttw-5yxu/query.csv?query=SELECT%0A%20%20%60year%60%2C%0A%20%20%60locationabbr%60%2C%0A%20%20%60locationdesc%60%2C%0A%20%20%60class%60%2C%0A%20%20%60topic%60%2C%0A%20%20%60question%60%2C%0A%20%20%60response%60%2C%0A%20%20%60break_out%60%2C%0A%20%20%60break_out_category%60%2C%0A%20%20%60sample_size%60%2C%0A%20%20%60data_value%60%2C%0A%20%20%60confidence_limit_low%60%2C%0A%20%20%60confidence_limit_high%60%2C%0A%20%20%60display_order%60%2C%0A%20%20%60data_value_unit%60%2C%0A%20%20%60data_value_type%60%2C%0A%20%20%60data_value_footnote_symbol%60%2C%0A%20%20%60data_value_footnote%60%2C%0A%20%20%60datasource%60%2C%0A%20%20%60classid%60%2C%0A%20%20%60topicid%60%2C%0A%20%20%60locationid%60%2C%0A%20%20%60breakoutid%60%2C%0A%20%20%60breakoutcategoryid%60%2C%0A%20%20%60questionid%60%2C%0A%20%20%60responseid%60%2C%0A%20%20%60geolocation%60%0AWHERE%0A%20%20caseless_one_of(%60class%60%2C%20%22Alcohol%20Consumption%22)%0A%20%20AND%20caseless_one_of(%0A%20%20%20%20%60break_out_category%60%2C%0A%20%20%20%20%22Age%20Group%22%2C%0A%20%20%20%20%22Overall%22%2C%0A%20%20%20%20%22Sex%22%0A%20%20)%0AORDER%20BY%0A%20%20%60year%60%20DESC%20NULL%20FIRST%2C%0A%20%20%60locationabbr%60%20ASC%20NULL%20LAST%2C%0A%20%20%60display_order%60%20ASC%20NULL%20LAST"
# brfss_tbl = brfss_request_url |> 
#   str_replace("YOUR_APP_TOKEN", read_csv("creds/cred_tbl.csv") |> pull(app_token)) |> 
#   read_csv()

# Calculated variables: https://www.cdc.gov/brfss/annual_data/2024/pdf/2024-calculated-variables-version4-508.pdf

# Download raw, record level BRFSS. Try to shrink this.

# STEP 1: GET BRFSS ####\

## 2023 ####
download.file(url = "https://www.cdc.gov/brfss/annual_data/2023/files/LLCP2023ASC.zip", destfile = "temp/brfss_2023.zip")
unzip("temp/brfss_2023.zip", exdir = "temp/brfss2023")
download.file(url = "https://www.cdc.gov/brfss/annual_data/2023/files/LLCP2023XPT.zip", destfile = "temp/brfss_sas_2023.zip")
unzip("temp/brfss_sas_2023.zip", exdir = "temp/brfss2023")
download.file(url = "https://www.cdc.gov/brfss/annual_data/2023/files/format23_64.zip", destfile = "temp/brfss_sas_formats_2023.zip")
unzip("temp/brfss_sas_formats_2023.zip", exdir = "temp/brfss2023")

brfss_response_tbl = haven::read_xpt("temp/brfss2023/LLCP2023.XPT", n_max = 1000) |> janitor::clean_names()
brfss_response_tbl = haven::read_sas("temp/brfss2023/LLCP2023.XPT", catalog_file = "temp/brfss2023/format23_64.sas7bcat", n_max = 1000) |> janitor::clean_names()
# from https://www.cdc.gov/brfss/annual_data/annual_2023.html

# Read from ASCII - issues!
# brfss_meta_tbl = rvest::read_html("https://www.cdc.gov/brfss/annual_data/2023/llcp_varlayout_23_onecolumn.html") |> 
#   rvest::html_table() |> first() |> janitor::clean_names() |> 
#   mutate(col_position = cumsum(field_length) - 1)
# read_lines("temp/brfss2023/LLCP2023.ASC", n_max = 10)
# brfss_response_tbl = read_fwf("temp/brfss2023/LLCP2023.ASC", 
#   col_positions = fwf_widths(brfss_meta_tbl$field_length), 
#   col_types = cols(.default = col_character())) |> 
#   set_names(brfss_meta_tbl$variable_name) |> janitor::clean_names()

brfss_response_sm_tbl = brfss_response_tbl |> 
  select(state, sex, age80, 
    alc_freq = alcday4, alc_quant = avedrnk3, # harmonized names
    drnk3ge5, maxdrnks, rfbing6, drnkany6, 
    ststr, strwt, llcpwt)
brfss_response_sm_tbl |> distinct(sex, alc_freq, alc_quant)

## 2024 ####
# Year over year BRFSS data: https://www.cdc.gov/brfss/annual_data/annual_2024.html
brfss_tbl = read_csv("temp/brfss_full_export.csv", n_max = 1000) # Prevelance only

# 2024 table is here: https://www.cdc.gov/brfss/annual_data/2024/llcp_varlayout_24_onecolumn.html
brfss_meta_tbl = rvest::read_html("https://www.cdc.gov/brfss/annual_data/2024/llcp_varlayout_24_onecolumn.html") |> 
  rvest::html_table() |> first() |> janitor::clean_names() |> 
  mutate(col_position = cumsum(field_length) - 1)
brfss_meta_tbl
# TODO nested / iterative read based on a table of metadata URLs

# TODO can make this download.files() into temp and process there instead. 
# From: https://www.cdc.gov/brfss/annual_data/2024/files/LLCP2024ASC.zip on https://www.cdc.gov/brfss/annual_data/annual_2024.html 
brfss_response_tbl = read_fwf("temp/LLCP2024.ASC", col_positions = fwf_widths(brfss_meta_tbl$field_length)) |> 
  set_names(brfss_meta_tbl$variable_name) |> janitor::clean_names()
brfss_response_tbl
brfss_response_tbl |> distinct(sex, age80, alcday4)

# For 2015: 
# _STATE SEX AGE _AGE80 _AGEG5YR ALCDAY5 AVEDRNK2 DRNK3GE5 MAXDRNKS _LLCPWT DRNKANY5 DROCDY3_ _RFBING5 _DRNKDY4 _DRNKWEK _DRNKMO4 _RFDRHV4 _RFDRHV5;
# brfss_response_tbl |> names() |> sort()
brfss_response_tbl |> select(matches("STATE|SEX|AGE|AGE80|_AGEG5YR|ALCDAY5|AVEDRNK2|DRNK3GE5|MAXDRNKS|LLCPWT|DRNKANY5|DROCDY3|RFBING5|DRNKDY4|DRNKWEK|DRNKMO4|RFDRHV4|RFDRHV5"))
brfss_response_sm_tbl = brfss_response_tbl |> 
  select(state, sex, age80, 
    alc_freq = alcday4, alc_quant = avedrnk4, # harmonized names
    drnk3ge5, maxdrnks, rfbing6, drnkany6, 
    ststr, strwt, llcpwt)


# brfss_tbl |> saveRDS("data/brfss_tbl.rds")

# For BRFSS, the variables we need are: survey year, sex, _age80, alcday5, avedrnk3, drnk3ge5, maxdrnks, _rfbing6, drnkany5, _sststr, _strwt and _llcpwt

# TODO idea in the reading - convert to harmonized concepts like alc_quant / alc_freq

# STEP 2: CALC DRINKS PER DAY (@ 73%) ####
# TODO also this is where CDC replaces the missing NJ year
# TODO note - uses national 73% instead of state specific?
brfss_response_sm_tbl
brfss_response_sm_tbl |> count(alc_freq, alc_quant)

brfss_response_sm_tbl |> 
  filter(!is.na(sex), !is.na())



