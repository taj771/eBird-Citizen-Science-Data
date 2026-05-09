################################################################################
# Script:      CreateLocateData.R
# Title:       Extract Postal Code and Hotspot Location Data
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2022-03-27
# Last updated: 2025-04-09
# Description: Extracts distinct postal code (observer home location) and
#              hotspot (locality) coordinates from the eBird dataset. Saves
#              them to locatedata.RData for use in travel distance calculations.
#              Also reports summary statistics on Euclidean distances between
#              postal codes and hotspots (full dataset and consideration set).
# Inputs:      data/base/ebd_CA-AB_prv_relJan-2020_subset.csv
#              data/processed/ab-ebdusers-pc-locations.csv
#              data/processed/ab-ebd-hotspot-locations.csv
#              data/processed/pc-hotspot-euclidean-distances.csv
#              data/processed/df_modeling.csv
# Outputs:     locatedata.RData (df_pc_locate, df_hotspot_locate)
#              Console distance summary statistics
################################################################################

library(tidyverse)

#------------------------------------------------------------------------------#
# Extract location coordinates
#------------------------------------------------------------------------------#
df       <- read_csv("./data/base/ebd_CA-AB_prv_relJan-2020_subset.csv")
df_pc    <- read_csv("./data/processed/ab-ebdusers-pc-locations.csv")

df_id_all <- df %>% distinct(observer_id)

df_hotspot <- df %>%
  filter(!is.na(latitude), locality_type == "H") %>%
  distinct(locality_id, latitude, longitude)

df_id_pc <- df_id_all %>%
  left_join(df_pc, by = "observer_id") %>%
  filter(!is.na(postal_code))

df_pc_locate      <- df_id_pc %>% distinct(postal_code, latitude, longitude)
df_hotspot_locate <- df_hotspot %>% distinct(locality_id, latitude, longitude)

save(df_pc_locate, df_hotspot_locate, file = "locatedata.RData")

#------------------------------------------------------------------------------#
# Distance summary — full pc-hotspot distance matrix
#------------------------------------------------------------------------------#
df_euc_dist <- read_csv("./data/processed/pc-hotspot-euclidean-distances.csv")

cat("=== Euclidean distance summary (full matrix) ===\n")
cat("Mean:", mean(df_euc_dist$euc_distance_km), "km\n")
cat("Median:", median(df_euc_dist$euc_distance_km), "km\n")
print(summary(df_euc_dist$euc_distance_km))

#------------------------------------------------------------------------------#
# Distance summary — consideration set (distinct postal_code × locality_id pairs)
#------------------------------------------------------------------------------#
df_modeling <- read_csv("data/processed/df_modeling.csv")

df_dist_set <- df_modeling %>%
  arrange(observer_id, year, month, choice_occasion, locality_id) %>%
  group_by(observer_id, year, month, choice_occasion) %>%
  mutate(choice_id = cur_group_id(), alt = seq(n()), choice = choice * alt) %>%
  ungroup() %>%
  select(observer_id, choice_id, postal_code, locality_id) %>%
  distinct(choice_id, .keep_all = TRUE) %>%
  left_join(df_euc_dist, by = c("postal_code", "locality_id")) %>%
  distinct(postal_code, locality_id, .keep_all = TRUE)

cat("\n=== Euclidean distance summary (consideration set) ===\n")
cat("Mean:", mean(df_dist_set$euc_distance_km, na.rm = TRUE), "km\n")
cat("Median:", median(df_dist_set$euc_distance_km, na.rm = TRUE), "km\n")
print(summary(df_dist_set$euc_distance_km))
