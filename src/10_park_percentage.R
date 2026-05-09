################################################################################
# Script:      10_park_percentage.R
# Title:       Park Type Distribution — Hotspot and Trip Shares
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Computes the share of hotspots and birdwatching trips by park
#              type (national, provincial, other, outside). Reads park type
#              assignments from 09_AB_park.R output and merges with trip counts.
# Inputs:      ./type_of_hotspt.csv
#              data/processed/df_pt_rel.csv
# Outputs:     Console summary (no file saved)
################################################################################

library(tidyverse)

df_parks <- read_csv("./type_of_hotspt.csv")
df_trips <- read_csv("./data/processed/df_pt_rel.csv")

#------------------------------------------------------------------------------#
# Hotspot counts by park type
#------------------------------------------------------------------------------#
hotspot_summary <- df_parks %>%
  count(TYPE, name = "n_hotspots") %>%
  mutate(pct_hotspots = n_hotspots / sum(n_hotspots) * 100)

cat("=== Hotspot distribution by park type ===\n")
print(hotspot_summary)

#------------------------------------------------------------------------------#
# Trip counts by park type
#------------------------------------------------------------------------------#
trip_counts <- df_trips %>%
  count(locality_id, name = "n_trips")

df_merged <- df_parks %>%
  left_join(trip_counts, by = "locality_id") %>%
  drop_na(n_trips)

trip_summary <- df_merged %>%
  group_by(TYPE) %>%
  summarise(n_trips = sum(n_trips), .groups = "drop") %>%
  mutate(pct_trips = n_trips / sum(n_trips) * 100)

cat("\n=== Trip distribution by park type ===\n")
print(trip_summary)
