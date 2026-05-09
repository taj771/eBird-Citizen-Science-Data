################################################################################
# Script:      12_remove_endan_species_from_total.R
# Title:       Compute Non-Risk Species Richness per Hotspot
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Subtracts the count of at-risk species from total species
#              richness to produce a "non-risk species richness" variable
#              (num_species). Also creates a squared term (num_spe2) for
#              use in quadratic model specifications (Model 3).
# Bug fix:     Original used `freq` which does not exist in endangered_species.csv;
#              corrected to `num_species_endangered`.
# Inputs:      data/processed/n_species_loc.csv
#              data/processed/endangered_species.csv
# Outputs:     data/processed/number_of_species.csv
#              data/processed/number_of_species2.csv
################################################################################

library(tidyverse)

df_spe  <- read_csv("./data/processed/n_species_loc.csv")
df_risk <- read_csv("./data/processed/endangered_species.csv")

# Subtract at-risk species count from total to get non-risk species richness
df <- df_spe %>%
  left_join(df_risk, by = "locality_id") %>%
  mutate(num_species = n_species - num_species_endangered) %>%
  select(locality_id, num_species)

write_csv(df, "./data/processed/number_of_species.csv")

# Squared term for quadratic specification (Model 3)
df_sq <- df %>%
  mutate(num_spe2 = num_species^2) %>%
  select(locality_id, num_spe2)

write_csv(df_sq, "./data/processed/number_of_species2.csv")
