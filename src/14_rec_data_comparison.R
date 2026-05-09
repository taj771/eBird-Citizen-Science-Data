################################################################################
# Script:      14_rec_data_comparison.R
# Title:       Sample Bias Assessment — eBird vs. Recreation Survey Trip Counts
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-10-14
# Last updated: 2025-04-09
# Description: Compares annual birdwatching trip frequency between eBird
#              members (trips >20 km, 2009–2020, scaled to 12 months) and
#              the Canadian Recreation Survey (2011 day-trip birders).
#              Also isolates eBird trips in 2011 only for direct comparison.
# Inputs:      data/processed/ab-ebdusers-person-trips.csv
#              data/processed/ab-ebd-travel-costs.csv
#              data/processed/ab-ebdusers-pc-locations.csv
#              data/processed/pc-hotspot-euclidean-distances.csv
#              data/processed/ab-ebd-hotspot-locations.csv
#              data/processed/df_modeling.csv
#              data/clean/CleanData.csv
# Outputs:     data/processed/recdata_plot.csv
#              Console summary statistics
################################################################################

library(tidyverse)
library(lubridate)
library(ggExtra)
library(hrbrthemes)

#------------------------------------------------------------------------------#
# Load data
#------------------------------------------------------------------------------#
df_pt        <- read_csv("./data/processed/ab-ebdusers-person-trips.csv")
df_pc_sub    <- read_csv("./data/processed/ab-ebdusers-pc-locations.csv")
df_euc_dist  <- read_csv("./data/processed/pc-hotspot-euclidean-distances.csv")

# Travel distance bounds (20–1206 km to match RecData day-trip definition)
travel_cutoff_lo <- 20
travel_cutoff_hi <- max(df_euc_dist$euc_distance_km)

#------------------------------------------------------------------------------#
# Filter eBird person-trips: have postal code, within distance bounds
#------------------------------------------------------------------------------#
df_pt_rel <- df_pt %>%
  left_join(df_pc_sub, by = "observer_id") %>%
  filter(!is.na(postal_code)) %>%
  left_join(df_euc_dist, by = c("postal_code", "locality_id")) %>%
  filter(euc_distance_km >= travel_cutoff_lo,
         euc_distance_km <= travel_cutoff_hi) %>%
  select(observer_id, observation_date, locality_id, locality)

#------------------------------------------------------------------------------#
# Trip counts per observer (2009–2020, 121 months → scaled to 12)
#------------------------------------------------------------------------------#
df_trip_counts <- df_pt_rel %>%
  mutate(month = as.character(month(observation_date, label = TRUE)),
         year  = year(observation_date)) %>%
  group_by(observer_id, locality_id, month, year) %>%
  tally(.groups = "drop")

df_modeling_trips <- df_trip_counts %>%
  filter(n > 0) %>%
  group_by(observer_id) %>%
  summarise(count = sum(n), .groups = "drop") %>%
  mutate(ave_trip = count / 121 * 12)

# Restrict to observers in the consideration set
obs_id <- read_csv("./data/processed/df_modeling.csv") %>%
  distinct(observer_id)

df_indi_conside <- obs_id %>%
  left_join(df_modeling_trips, by = "observer_id") %>%
  drop_na()

cat("=== eBird members (2009-2020, >20km, in consideration set) ===\n")
cat("Mean trips (full period):", mean(df_indi_conside$count), "\n")
cat("Max trips:", max(df_indi_conside$count), "\n")
cat("Mean annual trips (scaled to 12 months):", mean(df_indi_conside$ave_trip), "\n")

# Annual trip histogram — eBird members
df_modeling_trips %>%
  ggplot(aes(x = ave_trip)) +
  geom_histogram(binwidth = 7, color = "#e9ecef") +
  theme_bw() +
  labs(x = "Number of Annual Trips", y = "Number of eBird members")

#------------------------------------------------------------------------------#
# RecData — Canadian Nature Survey (national, birding day-trips)
#------------------------------------------------------------------------------#
df_recBird <- read_csv("data/clean/CleanData.csv") %>%
  filter(activity == "birding")

df_activities_day <- df_recBird %>%
  filter(type == "day_close", value > 0) %>%
  drop_na()

cat("\n=== Recreation Survey (birding day-trips) ===\n")
cat("Mean trips per person:", mean(df_activities_day$value), "\n")

df_activities_day %>%
  ggplot(aes(x = value)) +
  geom_histogram(binwidth = 12, color = "#e9ecef") +
  theme_bw() +
  labs(x = "Number of Annual Trips", y = "Number of individuals — Nature Survey")

#------------------------------------------------------------------------------#
# Combined comparison: RecData vs. eBird
#------------------------------------------------------------------------------#
df_rec_box <- df_activities_day %>%
  mutate(cat = "rec") %>%
  select(cat, count = value)

df_ebird_box <- df_indi_conside %>%
  mutate(cat = "eBird") %>%
  select(cat, count = ave_trip)

write_csv(df_rec_box, "./data/processed/recdata_plot.csv")

total <- bind_rows(df_rec_box, df_ebird_box)

ggplot(total) +
  geom_boxplot(aes(x = cat, y = count, color = cat)) +
  theme_bw() +
  labs(x = "Data source", y = "Annual trips per person")

ggplot(total, aes(x = count, group = cat, fill = cat)) +
  geom_density(adjust = 1.5, alpha = 0.5) +
  theme_ipsum() +
  labs(x = "Number of annual trips", y = "Density")

# t-test: eBird vs. RecData trip counts
t.test(df_modeling_trips$count, df_activities_day$value,
       alternative = "two.sided", var.equal = FALSE)

var.test(count ~ cat, data = total)

#------------------------------------------------------------------------------#
# eBird 2011 only (direct year-match with RecData)
#------------------------------------------------------------------------------#
df_trip_count_2011 <- df_trip_counts %>%
  filter(year == 2011, n > 0) %>%
  group_by(observer_id) %>%
  summarise(count = sum(n), .groups = "drop")

df_indi_2011 <- obs_id %>%
  left_join(df_trip_count_2011, by = "observer_id") %>%
  drop_na()

cat("\n=== eBird members (2011 only, >20km) ===\n")
cat("Mean trips:", mean(df_indi_2011$count), "\n")

df_indi_2011 %>%
  ggplot(aes(x = count)) +
  geom_histogram(binwidth = 7, color = "#e9ecef") +
  theme_bw() +
  labs(x = "Number of Annual Trips", y = "Number of eBird members")
