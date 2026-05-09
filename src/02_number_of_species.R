################################################################################
# Script:      02_number_of_species.R
# Title:       Count Species Richness by Hotspot and Month
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Counts unique bird species observed at each eBird hotspot,
#              both overall (all-time) and broken down by month.
#              Restricted to hotspot (H) and personal (P) locality types,
#              observations from 2009 onward.
# Inputs:      data/base/ebd_CA-AB_prv_relJan-2020_subset.csv
# Outputs:     data/processed/n_species_monthly.csv  (species count by locality x month)
#              data/processed/n_species_loc.csv       (total species count by locality)
################################################################################

library(tidyverse)
library(janitor)
library(lubridate)

#------------------------------------------------------------------------------#
# Import data
#------------------------------------------------------------------------------#
df_ebd_ab_all <- read_csv("./data/base/ebd_CA-AB_prv_relJan-2020_subset.csv")

#------------------------------------------------------------------------------#
# Subset and tidy
#------------------------------------------------------------------------------#
df_ebd_ab_sub <- df_ebd_ab_all %>%
  clean_names(case = "snake") %>%
  mutate(observation_date = ymd(observation_date)) %>%
  filter(observation_date >= "2009-01-01") %>%
  select(common_name, scientific_name, county, iba_code, bcr_code,
         locality:observation_date, observer_id, sampling_event_identifier,
         group_identifier, trip_comments)

#------------------------------------------------------------------------------#
# Species richness by locality x month
#------------------------------------------------------------------------------#
df_loc_check <- df_ebd_ab_sub %>%
  mutate(month = month(observation_date)) %>%
  filter(locality_type == "H" | locality_type == "P") %>%
  group_by(locality_id, month) %>%
  summarise(n_species = n_distinct(scientific_name), .groups = "drop")

write_csv(df_loc_check, "./data/processed/n_species_monthly.csv")

#------------------------------------------------------------------------------#
# Total species richness per hotspot (all-time)
#------------------------------------------------------------------------------#
df_unique_species_loc <- df_ebd_ab_sub %>%
  select(scientific_name, locality_id, sampling_event_identifier) %>%
  group_by(locality_id) %>%
  summarise(n_species = n_distinct(scientific_name), .groups = "drop")

write_csv(df_unique_species_loc, "./data/processed/n_species_loc.csv")
