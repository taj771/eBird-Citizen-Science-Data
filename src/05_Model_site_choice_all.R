################################################################################
# Script:      05_Model_site_choice_all.R
# Title:       Construct Choice Dataset — All Hotspots (n_alts = 398, with inflation adjustment)
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Builds the Apollo-format discrete choice dataset for MNL/RPL
#              modeling. For each observed trip (chosen alternative), samples
#              up to n_alts = 398 non-chosen alternatives from each observer's
#              consideration set. Travel costs inflation-adjusted to 2015 CAD.
#              Consideration set filtered by travel time (5 min – 2 hrs).
#              Wage rate = 1/2. For sensitivity variants see 18_, 20_, 22_.
# Inputs:      data/processed/ab-ebdusers-person-trips1.csv
#              data/processed/df_travel_osrm_hotspots.rds
#              data/base/ab-pc-income.csv
#              data/processed/ab-ebdusers-pc-locations.csv
#              data/processed/pc-hotspot-euclidean-distances.csv
#              data/processed/ab-ebd-hotspot-locations.csv
#              data/processed/number_of_species.csv
#              data/processed/endangered_species.csv
#              data/processed/nat_parks.csv, prov_parks.csv, other_parks.csv, out_parks.csv
# Outputs:     data/processed/adjusted_cost_1_2_wagerate.csv
#              data/processed/ApolloData_nalt500.csv
################################################################################

library(tidyverse)
library(lubridate)
library(furrr)
library(priceR)

#------------------------------------------------------------------------------#
# Parameters
#------------------------------------------------------------------------------#
n_workers        <- 6
consider_time    <- 1      # 1 = filter by travel time; 0 = filter by distance
travel_cutoff_lo <- 5
travel_cutoff_hi <- 120
travel_hours_lo  <- 5/60   # 5 minutes
travel_hours_hi  <- 2      # 2 hours
n_alts           <- 398    # non-chosen alternatives per choice occasion
yearly_hours     <- 2040
opp_time         <- 1/2
vehicle_cost     <- 0.3

#------------------------------------------------------------------------------#
# Helper: sample non-chosen alternatives for one choice occasion
# Returns chosen row + up to n_alts non-chosen rows from consideration set
#------------------------------------------------------------------------------#
SampleAlternatives <- function(choices, consideration_sets, n_alts) {
  trip_other <- choices %>% select(-choice, -locality_id)
  choices    <- choices %>% select(observer_id, locality_id, choice)

  df_alts <- consideration_sets %>%
    filter(observer_id == choices$observer_id,
           locality_id != choices$locality_id) %>%
    mutate(choice = 0)

  if (n_alts < nrow(df_alts))
    df_alts <- slice_sample(df_alts, n = n_alts)

  bind_rows(choices, df_alts) %>%
    left_join(trip_other, by = "observer_id")
}

#------------------------------------------------------------------------------#
# Import data
#------------------------------------------------------------------------------#
df_pt           <- read_csv("./data/processed/ab-ebdusers-person-trips1.csv")
df_income       <- read_csv("./data/base/ab-pc-income.csv")
df_travel_costs <- readRDS("./data/processed/df_travel_osrm_hotspots.rds")
df_pc_sub       <- read_csv("./data/processed/ab-ebdusers-pc-locations.csv")
df_euc_dist     <- read_csv("./data/processed/pc-hotspot-euclidean-distances.csv")
df_hot_loc      <- read_csv("./data/processed/ab-ebd-hotspot-locations.csv")
df_spe          <- read_csv("./data/processed/number_of_species.csv")
df_risk         <- read_csv("./data/processed/endangered_species.csv")
df_park         <- read_csv("./data/processed/nat_parks.csv") %>%
  left_join(read_csv("./data/processed/prov_parks.csv"), by = "locality_id") %>%
  left_join(read_csv("./data/processed/other_parks.csv"), by = "locality_id") %>%
  left_join(read_csv("./data/processed/out_parks.csv"), by = "locality_id")

#------------------------------------------------------------------------------#
# Compute travel costs (1/2 wage rate)
#------------------------------------------------------------------------------#
df_travel_costs <- df_travel_costs %>%
  left_join(df_income, by = "postal_code") %>%
  mutate(
    cost_time    = 2 * opp_time * (med_net_15 / yearly_hours) * hours,
    cost_driving = 2 * vehicle_cost * km,
    cost_total   = cost_time + cost_driving
  ) %>%
  distinct(locality_id, postal_code, .keep_all = TRUE) %>%
  select(locality_id, postal_code, cost_total, hours, km)

df_pc_id <- df_pc_sub %>% select(-longitude, -latitude)

#------------------------------------------------------------------------------#
# Build chosen-trip dataframe
#------------------------------------------------------------------------------#
df_pt_rel <- df_pt %>%
  left_join(df_pc_sub, by = "observer_id") %>%
  filter(!is.na(postal_code)) %>%
  select(observer_id, observation_date, locality_id, locality)

df_trip <- df_pt_rel %>%
  mutate(
    month = as.character(month(observation_date, label = TRUE)),
    year  = year(observation_date)
  ) %>%
  group_by(observer_id, month, year) %>%
  mutate(choice = 1, choice_occasion = seq(n())) %>%
  ungroup() %>%
  mutate(month = factor(month, levels = month.abb), year = factor(year)) %>%
  left_join(df_pc_id, by = "observer_id") %>%
  left_join(df_travel_costs, by = c("postal_code", "locality_id")) %>%
  left_join(df_spe, by = "locality_id") %>%
  left_join(df_risk, by = "locality_id") %>%
  left_join(df_park, by = "locality_id") %>%
  filter(!is.na(cost_total), !is.na(num_species), !is.na(num_species_endangered),
         !is.na(nat_bin), !is.na(prov_bin), !is.na(otr_bin), !is.na(out_bin)) %>%
  select(observer_id, locality_id, month, year, choice_occasion, choice)

#------------------------------------------------------------------------------#
# Build consideration sets (all observer x hotspot combos within travel window)
#------------------------------------------------------------------------------#
locality_id <- df_hot_loc %>% pull(locality_id)
observer_id <- df_pt_rel %>% distinct(observer_id) %>% pull()

df_consideration_sets <- crossing(observer_id, locality_id) %>%
  left_join(df_pc_id, by = "observer_id") %>%
  left_join(df_euc_dist, by = c("postal_code", "locality_id")) %>%
  left_join(df_travel_costs, by = c("postal_code", "locality_id")) %>%
  filter(!is.na(cost_total)) %>%
  left_join(df_spe, by = "locality_id") %>%
  filter(!is.na(num_species)) %>%
  left_join(df_risk, by = "locality_id") %>%
  filter(!is.na(num_species_endangered)) %>%
  left_join(df_park, by = "locality_id") %>%
  filter(!is.na(nat_bin), !is.na(prov_bin), !is.na(otr_bin), !is.na(out_bin))

if (consider_time == 1) {
  df_consideration_sets <- df_consideration_sets %>%
    filter(hours <= travel_hours_hi & hours >= travel_hours_lo) %>%
    select(observer_id, locality_id)
} else {
  df_consideration_sets <- df_consideration_sets %>%
    filter(km <= travel_cutoff_hi & km >= travel_cutoff_lo) %>%
    select(observer_id, locality_id)
}

#------------------------------------------------------------------------------#
# Sample non-chosen alternatives (parallel)
#------------------------------------------------------------------------------#
df_trip_list <- split(df_trip, seq(nrow(df_trip)))
plan(cluster, workers = n_workers)
df_modeling <- future_map_dfr(
  df_trip_list, SampleAlternatives,
  consideration_sets = df_consideration_sets,
  n_alts = n_alts,
  .options = furrr_options(seed = TRUE)
)
closeAllConnections()

#------------------------------------------------------------------------------#
# Inflation-adjust travel costs to 2015 CAD (base year)
#------------------------------------------------------------------------------#
df_adj <- df_modeling %>%
  distinct(observer_id, locality_id, year) %>%
  left_join(df_pc_id, by = "observer_id") %>%
  left_join(df_travel_costs, by = c("postal_code", "locality_id")) %>%
  mutate(adj_cost_total = adjust_for_inflation(cost_total, year, "CA", to_date = 2015))

write_csv(df_adj, "./data/processed/adjusted_cost_1_2_wagerate.csv")

df_adj_cost <- read_csv("./data/processed/adjusted_cost_1_2_wagerate.csv") %>%
  mutate(year = as.factor(year))

#------------------------------------------------------------------------------#
# Merge attributes back onto modeling dataset
#------------------------------------------------------------------------------#
df_modeling <- df_modeling %>%
  left_join(df_adj_cost, by = c("observer_id", "locality_id", "year")) %>%
  left_join(df_spe, by = "locality_id") %>%
  left_join(df_risk, by = "locality_id") %>%
  left_join(df_park, by = "locality_id")

#------------------------------------------------------------------------------#
# Prepare Apollo-format wide dataset
#------------------------------------------------------------------------------#
df_modeling <- df_modeling %>%
  arrange(observer_id, year, month, choice_occasion, locality_id) %>%
  group_by(observer_id, year, month, choice_occasion) %>%
  mutate(
    choice_id = cur_group_id(),
    alt       = seq(n()),
    choice    = choice * alt
  ) %>%
  ungroup() %>%
  mutate(park = case_when(
    nat_bin  == 1              ~ "nat",
    prov_bin == 1 | otr_bin == 1 ~ "prov",
    TRUE                       ~ "other"
  ),
  season = case_when(
    month %in% c("Dec", "Jan", "Feb") ~ "winter",
    month %in% c("Mar", "Apr", "May") ~ "spring",
    month %in% c("Jun", "Jul", "Aug") ~ "summer",
    month %in% c("Sep", "Oct", "Nov") ~ "fall"
  ))

df_tc    <- df_modeling %>% pivot_wider(choice_id, names_from = "alt", names_prefix = "tc_",    values_from = "adj_cost_total")
df_sr    <- df_modeling %>% pivot_wider(choice_id, names_from = "alt", names_prefix = "sr_",    values_from = "num_species")
df_ri    <- df_modeling %>% pivot_wider(choice_id, names_from = "alt", names_prefix = "es_",    values_from = "num_species_endangered")
df_park_wide <- df_modeling %>% pivot_wider(choice_id, names_from = "alt", names_prefix = "park_", values_from = "park")
df_avail <- df_modeling %>%
  pivot_wider(choice_id, names_from = "alt", names_prefix = "avail_", values_from = "cost_total") %>%
  mutate(across(contains("avail_"), ~ ifelse(is.na(.), 0, 1)))

df_apollo <- df_modeling %>%
  filter(choice > 0) %>%
  select(observer_id, choice_id, choice, season) %>%
  left_join(df_tc, by = "choice_id") %>%
  left_join(df_sr, by = "choice_id") %>%
  left_join(df_ri, by = "choice_id") %>%
  left_join(df_park_wide, by = "choice_id") %>%
  left_join(df_avail, by = "choice_id")

write_csv(df_apollo, "./data/processed/ApolloData_nalt500.csv")

