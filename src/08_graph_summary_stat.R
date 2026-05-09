################################################################################
# Script:      08_graph_summary_stat.R
# Title:       Descriptive Statistics and Summary Plots
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Generates descriptive statistics and plots used in the paper:
#              (1) hotspot count and species richness in the consideration set
#              (2) histogram and boxplot of species by month
#              (3) scatter plot of trip frequency vs species richness
#              (4) parameter stability plots across n_alt values
#              (5) summary statistics for travel cost, park shares, species counts
# Inputs:      data/processed/ab-ebd-hotspot-locations.csv
#              data/processed/df_pt_rel.csv
#              data/processed/n_species_loc.csv
#              data/processed/n_species_monthly.csv
#              data/processed/number_of_species.csv
#              data/processed/df_modeling.csv
#              data/processed/travel_cost_plot.csv
#              data/processed/species_rich_plot.csv
#              data/processed/birds_risk_plot.csv
#              data/processed/2nd_quar_sr_pot.csv, 3rd_quar_sr_plot.csv, 4th_quar_sr_plot.csv
# Outputs:     data/processed/num_hotspot.csv
#              data/processed/num_species.csv
#              Console summary statistics
################################################################################

library(tidyverse)
library(ggplot2)
library(priceR)

#------------------------------------------------------------------------------#
# Hotspot counts and species richness in consideration set
#------------------------------------------------------------------------------#
df_pt_rel     <- read_csv("./data/processed/df_pt_rel.csv")
df_num_species_loc <- read_csv("./data/processed/n_species_loc.csv")

df_num_hot <- df_pt_rel %>%
  group_by(locality_id) %>%
  tally()

write_csv(df_num_hot, "./data/processed/num_hotspot.csv")

df_num_species_set <- df_num_hot %>%
  left_join(df_num_species_loc, by = "locality_id")

write_csv(df_num_species_set, "./data/processed/num_species.csv")

#------------------------------------------------------------------------------#
# Species richness distribution (consideration set vs full set)
#------------------------------------------------------------------------------#
df_hot_loc_all  <- read_csv("./data/processed/number_of_species.csv")
df_modeling     <- read_csv("./data/processed/df_modeling.csv")

df_num_species <- df_modeling %>%
  distinct(locality_id) %>%
  left_join(df_hot_loc_all, by = "locality_id")

cat("Species richness range in consideration set:",
    min(df_num_species$num_species), "-", max(df_num_species$num_species), "\n")

df_num_species_set %>%
  ggplot(aes(x = n_species)) +
  geom_histogram(binwidth = 3, color = "#e9ecef") +
  theme_bw() +
  labs(x = "Number of species in a given month", y = "Number of hotspot-month pairs")

#------------------------------------------------------------------------------#
# Species richness by month (boxplot + mean per month)
#------------------------------------------------------------------------------#
df_hot_loc_month <- read_csv("./data/processed/n_species_monthly.csv")

df_num_species_month <- df_num_hot %>%
  left_join(df_hot_loc_month, by = "locality_id")

boxplot(df_num_species_month$n_species ~ df_num_species_month$month,
        names = month.abb,
        main  = "Number of bird Species by Month",
        ylab  = "Number of bird species",
        xlab  = "Month")

# Mean species richness per month
df_num_species_month %>%
  group_by(month) %>%
  summarise(mean_n_species = mean(n_species), .groups = "drop") %>%
  print()

#------------------------------------------------------------------------------#
# Scatter: trip frequency vs species richness
#------------------------------------------------------------------------------#
df_num_sp_set <- read_csv("./data/processed/num_species_set.csv") %>%
  mutate(across(c(3, 4), log))

ggplot(df_num_sp_set, aes(x = n_species, y = n)) +
  geom_point() +
  scale_x_log10() + scale_y_log10() +
  labs(x = "Number of species (log)", y = "Number of trips (log)")

plot(df_num_sp_set$n_species, df_num_sp_set$n,
     main = "Number of trips vs number of species",
     xlab = "Number of species", ylab = "Number of trips")
abline(lm(n ~ n_species, data = df_num_sp_set), col = "red")

#------------------------------------------------------------------------------#
# Parameter stability across n_alt values
#------------------------------------------------------------------------------#
df_tc_plot   <- read_csv("./data/processed/travel_cost_plot.csv")
df_sr_plot   <- read_csv("./data/processed/species_rich_plot.csv")
df_2nd_plot  <- read_csv("./data/processed/2nd_quar_sr_pot.csv")
df_3rd_plot  <- read_csv("./data/processed/3rd_quar_sr_plot.csv")
df_4th_plot  <- read_csv("./data/processed/4th_quar_sr_plot.csv")

plot_param <- function(df, title) {
  ggplot(df, aes(x = n_alt, y = para, group = 1)) +
    geom_point() + geom_line() +
    labs(title = title, x = "Number of alternative sites", y = "Estimated parameter value")
}

plot_param(df_tc_plot, "Travel cost parameter")
plot_param(df_sr_plot, "Species richness parameter")
plot_param(df_2nd_plot, "Spring SR interaction")
plot_param(df_3rd_plot, "Summer SR interaction")
plot_param(df_4th_plot, "Fall SR interaction")

#------------------------------------------------------------------------------#
# Summary statistics: travel cost, park shares, species counts
#------------------------------------------------------------------------------#
df_modeling <- read_csv("./data/processed/df_modeling.csv") %>%
  mutate(adj_cost_total = adjust_for_inflation(cost_total, year, "CA", to_date = 2015))

# Travel cost
tc_stats <- df_modeling %>%
  distinct(locality_id, observer_id, .keep_all = TRUE) %>%
  summarise(mean = mean(adj_cost_total), sd = sd(adj_cost_total),
            min = min(adj_cost_total), max = max(adj_cost_total))
print(tc_stats)

# Park shares (distinct hotspots)
park_summary <- df_modeling %>%
  distinct(locality_id, .keep_all = TRUE) %>%
  summarise(
    n_nat  = sum(nat_bin == 1),
    n_prov = sum(prov_bin == 1 | otr_bin == 1),
    n_out  = sum(out_bin == 1)
  ) %>%
  mutate(total = n_nat + n_prov + n_out,
         pct_nat  = n_nat  / total,
         pct_prov = n_prov / total,
         pct_out  = n_out  / total)
print(park_summary)

# Species richness
sp_stats <- df_modeling %>%
  distinct(locality_id, .keep_all = TRUE) %>%
  summarise(mean = mean(num_species), sd = sd(num_species),
            min = min(num_species), max = max(num_species),
            median = median(num_species),
            p25 = quantile(num_species, 0.25),
            p75 = quantile(num_species, 0.75))
print(sp_stats)

# Species at risk
risk_stats <- df_modeling %>%
  distinct(locality_id, .keep_all = TRUE) %>%
  summarise(mean = mean(num_species_endangered), sd = sd(num_species_endangered),
            min = min(num_species_endangered), max = max(num_species_endangered))
print(risk_stats)

# Distribution of non-risk species
df_modeling %>%
  distinct(locality_id, .keep_all = TRUE) %>%
  ggplot(aes(x = num_species)) +
  geom_histogram(binwidth = 3, color = "#e9ecef") +
  theme_bw() +
  labs(x = "Number of species", y = "Count")
