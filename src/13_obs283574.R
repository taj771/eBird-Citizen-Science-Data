################################################################################
# Script:      13_obs283574.R
# Title:       Outlier Observer Diagnostic — Trip Frequency Analysis
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Examines trip frequency distribution per observer to identify
#              outliers retained in the dataset. Focuses on obsr283574 (2,269
#              trips) and obsr433096 (70 trips) as flagged cases.
#              Retained observers are documented in 11_Filter_data_na.R.
# Inputs:      data/processed/df_modeling.csv
#              data/processed/ab-ebdusers-person-trips1.csv
# Outputs:     Console summary (no file saved)
################################################################################

library(tidyverse)

df_modeling <- read_csv("./data/processed/df_modeling.csv")
df_trips    <- read_csv("./data/processed/ab-ebdusers-person-trips1.csv")

#------------------------------------------------------------------------------#
# Trip frequency distribution across observers
#------------------------------------------------------------------------------#
obs_freq <- df_modeling %>%
  count(observer_id, name = "n_rows")

cat("Mean rows per observer in modeling data:", mean(obs_freq$n_rows), "\n")
cat("Quantiles:\n")
print(quantile(obs_freq$n_rows))

#------------------------------------------------------------------------------#
# Inspect specific high-frequency outliers
#------------------------------------------------------------------------------#
for (obs in c("obsr283574", "obsr433096")) {
  df_obs <- df_modeling %>% filter(observer_id == obs)
  n_chosen <- sum(df_obs$choice == 1)
  n_total  <- nrow(df_obs)
  cat(sprintf("\n%s: %d rows, %d chosen (%.1f%%)\n",
              obs, n_total, n_chosen, n_chosen / n_total * 100))
}
