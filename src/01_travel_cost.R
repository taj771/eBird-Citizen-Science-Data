################################################################################
# Script:      01_travel_cost.R
# Title:       Calculate Travel Costs
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-30
# Last updated: 2025-04-09
# Description: Calculates round-trip travel costs for birding trips in Alberta,
#              combining vehicle operating costs and opportunity cost of travel
#              time using median household income as wage proxy.
#              Default wage rate fraction: opp_time = 1/2.
#              Sensitivity analysis: change opp_time to 1/3 (see 18_) or 1 (see 20_).
# Inputs:      data/base/ab-pc-income.csv
#              data/processed/ab-ebd-pc-hotspot-driving-dist-time_5-20km.csv
#              data/processed/ab-ebd-pc-hotspot-driving-dist-time_20-80km.csv
#              data/processed/ab-ebd-pc-hotspot-driving-dist-time_80-120km.csv
# Outputs:     data/processed/ab-ebd-travel-costs.csv
#              data/processed/hotspot_geoc.csv
################################################################################

library(tidyverse)

#------------------------------------------------------------------------------#
# Import data
#------------------------------------------------------------------------------#

# Income data from 2016 general census
df_income <- read_csv("./data/base/ab-pc-income.csv")

# Driving distance and time across three distance bands (5-20, 20-80, 80-120 km)
df_drive_dist_labs <- read_csv("./data/processed/ab-ebd-pc-hotspot-driving-dist-time_20-80km.csv") %>%
  bind_rows(read_csv("./data/processed/ab-ebd-pc-hotspot-driving-dist-time_5-20km.csv"),
            read_csv("./data/processed/ab-ebd-pc-hotspot-driving-dist-time_80-120km.csv"))

# Extract hotspot coordinates for mapping
df_hot_geo <- df_drive_dist_labs %>%
  select(locality_id, hot_loc)
write_csv(df_hot_geo, "./data/processed/hotspot_geoc.csv")

#------------------------------------------------------------------------------#
# Parameters
#------------------------------------------------------------------------------#
yearly_hours  <- 2040   # Annual working hours
opp_time      <- 1/2    # Fraction of wage rate for opportunity cost of time
vehicle_cost  <- 0.3    # Cost per km (CAD)

#------------------------------------------------------------------------------#
# Calculate travel costs
#------------------------------------------------------------------------------#
# cost_time    = 2 * opp_time * (annual_income / yearly_hours) * travel_hours
# cost_driving = 2 * vehicle_cost * km
# Note: 7 postal codes have missing income data and are dropped via left_join
df_travel_costs <- df_drive_dist_labs %>%
  left_join(df_income, by = "postal_code") %>%
  mutate(
    cost_time    = 2 * opp_time * (med_net_15 / yearly_hours) * hours,
    cost_driving = 2 * vehicle_cost * km,
    cost_total   = cost_time + cost_driving
  ) %>%
  select(locality_id, postal_code, cost_time, cost_driving, cost_total, hours, km)

write_csv(df_travel_costs, "./data/processed/ab-ebd-travel-costs.csv")
