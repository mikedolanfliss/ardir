#
#
#
#
#
#
#
#
#
#
#
#| echo: false
#| output: false

library(gtsummary)
library(gt)
library(tidyverse)
source("r/ardi_setup.R")

#
#
#
#
#
#
#
## Load deaths (synthetic example) ####
death_tbl = create_synth_death_data(1000000) |> # Create 1M fake records
  mutate(year = sample(2020:2025, size = n(), replace = T)) |> 
  arrange(year)
death_tbl
#
#
#
#
#
## B) Load & join AA CoD classification table ####
ardi_cod_lookup_tbl = fetch_ardi_cod_tbl() # Retrieve from online / TODO Testing
death_aaf_tbl = death_tbl |> assign_ardi_cods(ardi_cod_lookup_tbl) # Label 1M ICD codes with CoD. Seconds.
# TODO save this and other tables inside a package, refresh by function parameter
# (^ in practice this could all be one pipe chain)

#
#
#
#
#
#
