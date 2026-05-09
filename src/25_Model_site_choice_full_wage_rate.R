################################################################################
# Script:      25_Model_site_choice_full_wage_rate.R
# Title:       Build Apollo Dataset — Marginal Cost + Full Wage Rate (nalt=398)
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2022-03-27
# Last updated: 2025-04-09
# Description: Constructs the wide-format Apollo input dataset using marginal
#              driving cost and full wage rate opportunity cost of time.
#              Also constructs non-risk species count (nonrisk_spe = n_species -
#              num_species_endangered) for use in Models 2–4.
# Note:        Check that ab-ebd-travel-costs-marginal-half-wagerate.csv is
#              correct; filename suggests 1/2 wage rate but script labelled full.
# Inputs:      data/processed/ab-ebdusers-person-trips1.csv
#              data/processed/ab-ebd-travel-costs-marginal-half-wagerate.csv
#              data/processed/ab-ebdusers-pc-locations.csv
#              data/processed/pc-hotspot-euclidean-distances.csv
#              data/processed/ab-ebd-hotspot-locations.csv
#              data/processed/n_species_loc.csv
#              data/processed/endangered_species.csv
#              data/processed/nat_parks.csv, prov_parks.csv, other_parks.csv, out_parks.csv
# Outputs:     data/processed/adjusted_cost_full_wagerate_mc.csv
#              data/processed/ApolloData_nalt500_MNL_basic_mc+full-wagerate.csv
################################################################################

library(tidyverse)
library(lubridate)
library(furrr)
library(priceR)

#------------------------------------------------------------------------------#
# Parameters
#------------------------------------------------------------------------------#
n_workers        <- 10
consider_time    <- 1
travel_cutoff_lo <- 5
travel_cutoff_hi <- 120
travel_hours_lo  <- 5 / 60
travel_hours_hi  <- 2
n_alts           <- 398

#------------------------------------------------------------------------------#
# Helper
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
# Load data
#------------------------------------------------------------------------------#
df_pt          <- read_csv("./data/processed/ab-ebdusers-person-trips1.csv")
df_travel_costs <- read_csv("./data/processed/ab-ebd-travel-costs-marginal-half-wagerate.csv")
df_pc_sub      <- read_csv("./data/processed/ab-ebdusers-pc-locations.csv")
df_euc_dist    <- read_csv("./data/processed/pc-hotspot-euclidean-distances.csv")
df_hot_loc     <- read_csv("./data/processed/ab-ebd-hotspot-locations.csv")
df_spe         <- read_csv("./data/processed/n_species_loc.csv")
df_risk        <- read_csv("./data/processed/endangered_species.csv")
df_nat_park    <- read_csv("./data/processed/nat_parks.csv")
df_prov_park   <- read_csv("./data/processed/prov_parks.csv")
df_other_park  <- read_csv("./data/processed/other_parks.csv")
df_out_park    <- read_csv("./data/processed/out_parks.csv")

df_nonrisk <- df_spe %>%
  left_join(df_risk, by = "locality_id") %>%
  mutate(nonrisk_spe = n_species - num_species_endangered) %>%
  select(locality_id, nonrisk_spe)

df_costs <- df_travel_costs %>%
  distinct(locality_id, postal_code, .keep_all = TRUE) %>%
  select(locality_id, postal_code, cost_total, hours)

df_pc_id <- df_pc_sub %>% select(-longitude, -latitude)

#------------------------------------------------------------------------------#
# Filter person-trips
#------------------------------------------------------------------------------#
df_pt_rel <- df_pt %>%
  left_join(df_pc_sub, by = "observer_id") %>%
  filter(!is.na(postal_code)) %>%
  left_join(df_euc_dist, by = c("postal_code", "locality_id")) %>%
  select(observer_id, observation_date, locality_id, locality)

#------------------------------------------------------------------------------#
# Chosen trips
#------------------------------------------------------------------------------#
df_trip <- df_pt_rel %>%
  mutate(month = as.character(month(observation_date, label = TRUE)),
         year  = year(observation_date)) %>%
  group_by(observer_id, month, year) %>%
  mutate(choice          = 1,
         choice_occasion = seq(n())) %>%
  ungroup() %>%
  mutate(month = factor(month, levels = month.abb), year = factor(year)) %>%
  left_join(df_pc_id,    by = "observer_id") %>%
  left_join(df_costs,    by = c("postal_code", "locality_id")) %>%
  left_join(df_spe,      by = "locality_id") %>%
  left_join(df_nonrisk,  by = "locality_id") %>%
  left_join(df_risk,     by = "locality_id") %>%
  left_join(df_nat_park,   by = "locality_id") %>%
  left_join(df_prov_park,  by = "locality_id") %>%
  left_join(df_other_park, by = "locality_id") %>%
  left_join(df_out_park,   by = "locality_id") %>%
  filter(!is.na(cost_total), !is.na(n_species), !is.na(num_species_endangered),
         !is.na(nat_bin), !is.na(prov_bin), !is.na(otr_bin), !is.na(out_bin)) %>%
  select(observer_id, locality_id, month, year, choice_occasion, choice)

#------------------------------------------------------------------------------#
# Consideration sets
#------------------------------------------------------------------------------#
locality_id <- df_hot_loc %>% pull(locality_id)
observer_id <- df_pt_rel  %>% distinct(observer_id) %>% pull()

df_consideration_sets <- crossing(observer_id, locality_id) %>%
  left_join(df_pc_id,    by = "observer_id") %>%
  left_join(df_euc_dist, by = c("postal_code", "locality_id")) %>%
  left_join(df_costs,    by = c("postal_code", "locality_id")) %>%
  filter(!is.na(cost_total)) %>%
  left_join(df_spe,        by = "locality_id") %>% filter(!is.na(n_species)) %>%
  left_join(df_nonrisk,    by = "locality_id") %>% filter(!is.na(nonrisk_spe)) %>%
  left_join(df_risk,       by = "locality_id") %>% filter(!is.na(num_species_endangered)) %>%
  left_join(df_nat_park,   by = "locality_id") %>% filter(!is.na(nat_bin)) %>%
  left_join(df_prov_park,  by = "locality_id") %>% filter(!is.na(prov_bin)) %>%
  left_join(df_other_park, by = "locality_id") %>% filter(!is.na(otr_bin)) %>%
  left_join(df_out_park,   by = "locality_id") %>% filter(!is.na(out_bin))

if (consider_time == 1) {
  df_consideration_sets <- df_consideration_sets %>%
    filter(hours >= travel_hours_lo, hours <= travel_hours_hi) %>%
    select(observer_id, locality_id)
} else {
  df_consideration_sets <- df_consideration_sets %>%
    filter(euc_distance_km >= travel_cutoff_lo, euc_distance_km <= travel_cutoff_hi) %>%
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
# Inflate-adjust travel costs
#------------------------------------------------------------------------------#
df_adj <- df_modeling %>%
  distinct(observer_id, locality_id, year) %>%
  left_join(df_pc_id, by = "observer_id") %>%
  left_join(df_costs, by = c("postal_code", "locality_id")) %>%
  mutate(adj_cost_total = adjust_for_inflation(cost_total, year, "CA", to_date = 2015))

write_csv(df_adj, "data/processed/adjusted_cost_full_wagerate_mc.csv")

df_adj <- read_csv("data/processed/adjusted_cost_full_wagerate_mc.csv") %>%
  mutate(year = as.factor(year))

df_modeling <- df_modeling %>%
  left_join(df_adj,        by = c("observer_id", "locality_id", "year")) %>%
  left_join(df_spe,        by = "locality_id") %>%
  left_join(df_nonrisk,    by = "locality_id") %>%
  left_join(df_risk,       by = "locality_id") %>%
  left_join(df_nat_park,   by = "locality_id") %>%
  left_join(df_prov_park,  by = "locality_id") %>%
  left_join(df_other_park, by = "locality_id") %>%
  left_join(df_out_park,   by = "locality_id")

#------------------------------------------------------------------------------#
# Apollo-format wide data
#------------------------------------------------------------------------------#
df_modeling <- df_modeling %>%
  arrange(observer_id, year, month, choice_occasion, locality_id) %>%
  group_by(observer_id, year, month, choice_occasion) %>%
  mutate(choice_id = cur_group_id(), alt = seq(n()), choice = choice * alt) %>%
  ungroup() %>%
  mutate(season = case_when(
    month %in% c("Dec", "Jan", "Feb") ~ "winter",
    month %in% c("Mar", "Apr", "May") ~ "spring",
    month %in% c("Jun", "Jul", "Aug") ~ "summer",
    month %in% c("Sep", "Oct", "Nov") ~ "fall"
  ))

df_choice <- df_modeling %>% filter(choice > 0) %>%
  select(observer_id, choice_id, choice, season)

df_tc    <- df_modeling %>% pivot_wider(choice_id, names_from = "alt", names_prefix = "tc_",   values_from = "adj_cost_total")
df_sr    <- df_modeling %>% pivot_wider(choice_id, names_from = "alt", names_prefix = "sr_",   values_from = "n_species")
df_nonri <- df_modeling %>% pivot_wider(choice_id, names_from = "alt", names_prefix = "nrsr_", values_from = "nonrisk_spe")
df_ri    <- df_modeling %>% pivot_wider(choice_id, names_from = "alt", names_prefix = "es_",   values_from = "num_species_endangered")
df_park  <- df_modeling %>%
  mutate(park = case_when(nat_bin == 1 ~ "nat", prov_bin == 1 | otr_bin == 1 ~ "prov", TRUE ~ "other")) %>%
  pivot_wider(choice_id, names_from = "alt", names_prefix = "park_", values_from = "park")
df_avail <- df_modeling %>%
  pivot_wider(choice_id, names_from = "alt", names_prefix = "avail_", values_from = "adj_cost_total") %>%
  mutate(across(starts_with("avail_"), ~ ifelse(is.na(.), 0, 1)))

df_apollo <- df_choice %>%
  left_join(df_tc,    by = "choice_id") %>%
  left_join(df_sr,    by = "choice_id") %>%
  left_join(df_nonri, by = "choice_id") %>%
  left_join(df_ri,    by = "choice_id") %>%
  left_join(df_park,  by = "choice_id") %>%
  left_join(df_avail, by = "choice_id")

write_csv(df_apollo, "data/processed/ApolloData_nalt500_MNL_basic_mc+full-wagerate.csv")
