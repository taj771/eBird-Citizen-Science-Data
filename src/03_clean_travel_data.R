################################################################################
# Script:      03_clean_travel_data.R
# Title:       Clean Travel Data and Construct Choice Set Matrix
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Filters person-trips to relevant distance range (5-120 km),
#              joins travel costs, and constructs the full observer x hotspot x
#              month x year choice set matrix for discrete choice modeling.
#              Each row = one potential trip occasion; n_trips = observed count.
# Inputs:      data/processed/ab-ebdusers-person-trips.csv
#              data/processed/ab-ebd-travel-costs.csv
#              data/processed/ab-ebdusers-pc-locations.csv
#              data/processed/pc-hotspot-euclidean-distances.csv
#              data/processed/ab-ebd-hotspot-locations.csv
# Outputs:     df_modeling (in-memory; used by downstream modeling scripts)
################################################################################

library(tidyverse)
library(lubridate)

#------------------------------------------------------------------------------#
# Import data
#------------------------------------------------------------------------------#
df_pt          <- read_csv("./data/processed/ab-ebdusers-person-trips.csv")
df_travel_costs <- read_csv("./data/processed/ab-ebd-travel-costs.csv")
df_pc_sub      <- read_csv("./data/processed/ab-ebdusers-pc-locations.csv")
df_euc_dist    <- read_csv("./data/processed/pc-hotspot-euclidean-distances.csv")
df_hot_loc     <- read_csv("./data/processed/ab-ebd-hotspot-locations.csv")

#------------------------------------------------------------------------------#
# Parameters
#------------------------------------------------------------------------------#
travel_cutoff_lo <- 5    # minimum Euclidean distance (km)
travel_cutoff_hi <- 120  # maximum Euclidean distance (km)

#------------------------------------------------------------------------------#
# Filter person-trips to relevant distance range
#------------------------------------------------------------------------------#
# Drops trips missing postal code and outside 5-120 km window
df_pt_rel <- df_pt %>%
  left_join(df_pc_sub, by = "observer_id") %>%
  filter(!is.na(postal_code)) %>%
  left_join(df_euc_dist, by = c("postal_code", "locality_id")) %>%
  filter(euc_distance_km <= travel_cutoff_hi & euc_distance_km >= travel_cutoff_lo) %>%
  select(observer_id, observation_date, locality_id, locality)

#------------------------------------------------------------------------------#
# Aggregate trip counts by observer x hotspot x month x year
#------------------------------------------------------------------------------#
df_trip_counts <- df_pt_rel %>%
  mutate(
    month = as.character(month(observation_date, label = TRUE)),
    year  = year(observation_date)
  ) %>%
  group_by(observer_id, locality_id, month, year) %>%
  tally()

#------------------------------------------------------------------------------#
# Build choice set matrix: all observer x hotspot x month x year combinations
#------------------------------------------------------------------------------#
locality_id <- df_hot_loc %>% pull(locality_id)          # 1,227 hotspots
observer_id <- df_pt_rel %>% distinct(observer_id) %>% pull()  # 404 observers
year        <- seq(2009, 2020, 1)
month       <- month.abb

df_costs <- df_travel_costs %>% select(locality_id, postal_code, cost_total)

# Earliest observed trip per observer (truncates choice set start date)
earliest <- df_pt_rel %>%
  group_by(observer_id) %>%
  summarise(earliest_trip = floor_date(min(observation_date), unit = "month"),
            .groups = "drop")

df_modeling <- crossing(observer_id, locality_id) %>%
  left_join(df_pc_sub, by = "observer_id") %>%
  select(-c(latitude, longitude)) %>%
  left_join(df_euc_dist, by = c("postal_code", "locality_id")) %>%
  filter(euc_distance_km <= travel_cutoff_hi & euc_distance_km >= travel_cutoff_lo) %>%
  crossing(month, year) %>%
  filter(!(year == "2020" & !month == "Jan")) %>%  # truncate at Jan 2020
  left_join(df_costs, by = c("postal_code", "locality_id")) %>%
  select(observer_id, locality_id, month, year, cost_total) %>%
  left_join(df_trip_counts, by = c("observer_id", "locality_id", "month", "year")) %>%
  mutate(n_trips = ifelse(is.na(n), 0, n)) %>%
  select(-n) %>%
  mutate(
    month = factor(month, levels = month.abb),
    year  = factor(year)
  ) %>%
  arrange(observer_id, locality_id, month, year) %>%
  mutate(choice_date = as.Date(paste0("01", " ", month, " ", year), format = "%d %b %Y")) %>%
  left_join(earliest, by = "observer_id") %>%
  mutate(relevant_choice = ifelse(earliest_trip <= choice_date, 1, 0)) %>%
  filter(relevant_choice == "1") %>%
  select(observer_id:n_trips)






