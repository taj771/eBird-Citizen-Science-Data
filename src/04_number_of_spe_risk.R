################################################################################
# Script:      04_number_of_spe_risk.R
# Title:       Code Species at Risk and Endangered Species per Hotspot
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Assigns endangerment codes to 27 Alberta bird species at risk
#              and computes two site-level metrics:
#              (1) num_species_endangered: count of at-risk species per hotspot
#              (2) end_bin: binary indicator for strictly endangered species
#                  (COSEWIC Endangered/Threatened: Burrowing Owl, Ferruginous
#                   Hawk, Greater Sage-Grouse, Mountain Plover, Peregrine Falcon,
#                   Piping Plover, Western Grebe, Whooping Crane)
# Inputs:      data/base/ebd_CA-AB_prv_relJan-2020_subset.csv
# Outputs:     data/processed/endangered_species.csv
#              data/processed/endangered_species_binary.csv
################################################################################

library(tidyverse)

#------------------------------------------------------------------------------#
# Import data
#------------------------------------------------------------------------------#
df_ebd_ab_all <- read_csv("./data/base/ebd_CA-AB_prv_relJan-2020_subset.csv")

#------------------------------------------------------------------------------#
# Assign species-at-risk codes (1-27; 0 = not at risk)
#------------------------------------------------------------------------------#
df_risk <- df_ebd_ab_all %>%
  select(scientific_name, locality_id) %>%
  mutate(endang_code = case_when(
    scientific_name == "Strix varia"                  ~ 1,
    scientific_name == "Dendroica castanea"            ~ 2,
    scientific_name == "Dendroica virens"              ~ 3,
    scientific_name == "Certhia americana"             ~ 4,
    scientific_name == "Athene cunicularia"            ~ 5,
    scientific_name == "Cardellina canadensis"         ~ 6,
    scientific_name == "Dendroica tigrina"             ~ 7,
    scientific_name == "Calcarius ornatus"             ~ 8,
    scientific_name == "Buteo regalis"                 ~ 9,
    scientific_name == "Centrocercus urophasianus"     ~ 10,
    scientific_name == "Histrionicus histrionicus"     ~ 11,
    scientific_name == "Lanius ludovicianus"           ~ 12,
    scientific_name == "Numenius americanus"           ~ 13,
    scientific_name == "Charadrius montanus"           ~ 14,
    scientific_name == "Glaucidium gnoma"              ~ 15,
    scientific_name == "Falco peregrinus"              ~ 16,
    scientific_name == "Charadrius melodus"            ~ 17,
    scientific_name == "Falco mexicanus"               ~ 18,
    scientific_name == "Oreoscoptes montanus"          ~ 19,
    scientific_name == "Asio flammeus"                 ~ 20,
    scientific_name == "Anthus spragueii"              ~ 21,
    scientific_name == "Cygnus buccinator"             ~ 22,
    scientific_name == "Cathartes aura"                ~ 23,
    scientific_name == "Aechmophorus occidentalis"     ~ 24,
    scientific_name == "Melanitta fusca"               ~ 25,
    scientific_name == "Grus americana"                ~ 26,
    scientific_name == "Empidonax traillii"            ~ 27,
    TRUE                                               ~ 0
  ))

#------------------------------------------------------------------------------#
# Output 1: count of at-risk species per hotspot
#------------------------------------------------------------------------------#
df_endangered <- df_risk %>%
  distinct(locality_id, endang_code) %>%
  group_by(locality_id) %>%
  summarise(num_species_endangered = sum(endang_code > 0), .groups = "drop")

write_csv(df_endangered, "./data/processed/endangered_species.csv")

#------------------------------------------------------------------------------#
# Output 2: binary indicator for strictly endangered species per hotspot
# end_bin = 1 for COSEWIC Endangered/Threatened species only
#------------------------------------------------------------------------------#
df_binary <- df_ebd_ab_all %>%
  mutate(end_bin = case_when(
    scientific_name == "Athene cunicularia"        ~ 1,  # Burrowing Owl
    scientific_name == "Buteo regalis"             ~ 1,  # Ferruginous Hawk
    scientific_name == "Centrocercus urophasianus" ~ 1,  # Greater Sage-Grouse
    scientific_name == "Charadrius montanus"       ~ 1,  # Mountain Plover
    scientific_name == "Falco peregrinus"          ~ 1,  # Peregrine Falcon
    scientific_name == "Charadrius melodus"        ~ 1,  # Piping Plover
    scientific_name == "Aechmophorus occidentalis" ~ 1,  # Western Grebe
    scientific_name == "Grus americana"            ~ 1,  # Whooping Crane
    TRUE                                           ~ 0
  )) %>%
  replace(is.na(.), 0) %>%
  distinct(locality_id, end_bin)

write_csv(df_binary, "./data/processed/endangered_species_binary.csv")
