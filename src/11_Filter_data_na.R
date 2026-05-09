################################################################################
# Script:      11_Filter_data_na.R
# Title:       Remove Observers with Missing or Problematic Data
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Removes 43 observer IDs from the person-trips dataset due to
#              missing travel cost information, geocoding issues, or data
#              quality problems identified during exploratory analysis.
#              Two outlier observers (obsr283574, obsr24588) are retained —
#              they are kept to preserve the full distribution for analysis;
#              remove them by uncommenting the final filter lines if needed.
# Inputs:      data/processed/ab-ebdusers-person-trips.csv
# Outputs:     data/processed/ab-ebdusers-person-trips1.csv
################################################################################

library(tidyverse)

#------------------------------------------------------------------------------#
# Observer IDs to exclude (43 observers with data quality issues)
#------------------------------------------------------------------------------#
exclude_ids <- c(
  "obsr292010", "obsr136164", "obsr326298", "obsr406443", "obsr413973",
  "obsr534409", "obsr629915", "obsr685074", "obsr715445", "obsr250419",
  "obsr352462", "obsr410940", "obsr418531", "obsr552960", "obsr611790",
  "obsr683057", "obsr803562", "obsr821611", "obsr116402", "obsr164698",
  "obsr179637", "obsr198491", "obsr397087", "obsr419341", "obsr548938",
  "obsr654154", "obsr723823", "obsr816570", "obsr816789", "obsr823005",
  "obsr823006", "obsr823009", "obsr835295", "obsr932389", "obsr939443",
  "obsr979401", "obsr544399", "obsr148917", "obsr227600", "obsr284774",
  "obsr289749", "obsr330165", "obsr369291", "obsr512351", "obsr823328",
  "obsr920689", "obsr949062", "obsr286443", "obsr1008025", "obsr125235",
  "obsr347306", "obsr675500", "obsr776440", "obsr970593", "obsr138507",
  "obsr299407", "obsr391787", "obsr429471", "obsr431761", "obsr552540",
  "obsr679285", "obsr730437", "obsr748653", "obsr1004879", "obsr1010203",
  "obsr148096", "obsr198271", "obsr211272", "obsr221328", "obsr272594",
  "obsr313355", "obsr317125", "obsr649185", "obsr660301", "obsr738339",
  "obsr760441", "obsr789626", "obsr803493", "obsr1008269", "obsr198287",
  "obsr284705", "obsr293784", "obsr316462", "obsr338028", "obsr344617",
  "obsr387308", "obsr407552", "obsr424835", "obsr503058", "obsr503585",
  "obsr519218", "obsr520258", "obsr532157", "obsr546276", "obsr554898",
  "obsr556862", "obsr563729", "obsr617589", "obsr620566", "obsr634738",
  "obsr642391", "obsr652326", "obsr673173", "obsr676111", "obsr681884",
  "obsr683708", "obsr694517", "obsr710818", "obsr719736", "obsr739198",
  "obsr803504", "obsr844067", "obsr483922", "obsr488321", "obsr490084",
  "obsr552989", "obsr620287"
)

#------------------------------------------------------------------------------#
# Filter and write
#------------------------------------------------------------------------------#
df_pt <- read_csv("./data/processed/ab-ebdusers-person-trips.csv")

df_pt1 <- df_pt %>%
  filter(!observer_id %in% exclude_ids)

# Uncomment to also remove top two outliers if needed for robustness checks:
# df_pt1 <- df_pt1 %>% filter(observer_id != "obsr283574")
# df_pt1 <- df_pt1 %>% filter(observer_id != "obsr24588")

write_csv(df_pt1, "./data/processed/ab-ebdusers-person-trips1.csv")

cat("Observers removed:", nrow(df_pt) - nrow(df_pt1),
    "| Observers retained:", n_distinct(df_pt1$observer_id), "\n")
