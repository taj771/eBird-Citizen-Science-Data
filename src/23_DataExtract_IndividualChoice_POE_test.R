################################################################################
# Script:      23_DataExtract_IndividualChoice_POE_test.R
# Title:       Individual MNL Estimation for POE Test — Data Extraction
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Estimates individual-level MNL models for observers with ≥30
#              trips (using the marginal cost half-wage-rate dataset). Extracts
#              coefficients, observation counts, and variance-covariance matrices
#              for use in the POE (Poe-Giraud-Balcombe) test simulation in
#              25_Poe_test_simulation.R. Runs in parallel via furrr.
# Inputs:      data/processed/ApolloData_nalt500_MNL_mc_halfWR.csv
# Outputs:     data/processed/POE.csv
#              data/processed/indi_trips.csv
#              data/estimate_indi.csv
#              data/num_trips.csv
#              data/cov_indi.csv
################################################################################

library(tidyverse)
library(apollo)
library(furrr)
library(progressr)
library(rlist)

apollo_initialise()

#------------------------------------------------------------------------------#
# Load and filter data
#------------------------------------------------------------------------------#
database <- read_csv("data/processed/ApolloData_nalt500_MNL_mc_halfWR.csv") %>%
  dplyr::select(observer_id, choice_id, choice,
                starts_with("tc_"), starts_with("sr_"), starts_with("avail_"))

# Remove choice occasions where availability flags exist but TC is missing
bad_tc <- database %>%
  dplyr::select(observer_id, choice_id, starts_with("avail_"), starts_with("tc_")) %>%
  pivot_longer(-c(observer_id, choice_id),
               names_to = c("type", "site"),
               names_sep = "_",
               values_to = "value") %>%
  pivot_wider(names_from = "type", values_from = "value") %>%
  filter(avail > 0, is.na(tc))

database <- database %>%
  filter(!(choice_id %in% bad_tc$choice_id))

rm(bad_tc)
gc()

# Keep observers with ≥30 choice occasions
df_indiv <- database %>%
  group_by(observer_id) %>%
  tally() %>%
  arrange(desc(n)) %>%
  filter(n >= 30)

database <- database %>%
  filter(observer_id %in% df_indiv$observer_id) %>%
  mutate(across(starts_with("tc_"), ~ . / 10),
         across(starts_with("sr_"), ~ . / 10)) %>%
  arrange(observer_id, choice_id) %>%
  as.data.frame()

write_csv(database,  "./data/processed/POE.csv")
write_csv(df_indiv, "./data/processed/indi_trips.csv")

#------------------------------------------------------------------------------#
# Apollo setup (shared across all individual models)
#------------------------------------------------------------------------------#
apollo_control <- list(
  outputDirectory = "output",
  modelName       = "mnl_indi_poe",
  modelDescr      = "Individual MNL for POE test",
  indivID         = "observer_id",
  workInLogs      = TRUE
)

J <- database %>% dplyr::select(starts_with("tc_")) %>% ncol()

apollo_beta  <- c(b_tc = -0.2, b_sr = 0.2)
apollo_fixed <- c()

apollo_probabilities <- function(apollo_beta, apollo_inputs, functionality = "estimate") {
  apollo_attach(apollo_beta, apollo_inputs)
  on.exit(apollo_detach(apollo_beta, apollo_inputs))

  P     <- list()
  V     <- list()
  avail <- list()

  for (j in 1:apollo_inputs$J) {
    V[[paste0("choice", j)]]     <- b_tc * get(paste0("tc_", j)) +
                                     b_sr * get(paste0("sr_", j))
    avail[[paste0("choice", j)]] <- get(paste0("avail_", j))
  }

  mnl_settings <- list(
    alternatives = setNames(1:apollo_inputs$J, names(V)),
    avail        = avail,
    choiceVar    = choice,
    V            = V
  )

  P[["model"]] <- apollo_mnl(mnl_settings, functionality)
  P <- apollo_panelProd(P, apollo_inputs, functionality)
  P <- apollo_prepareProb(P, apollo_inputs, functionality)
  return(P)
}

apollo_inputs   <- apollo::apollo_validateInputs()
apollo_inputs$J <- J

#------------------------------------------------------------------------------#
# Estimate per-individual models in parallel
#------------------------------------------------------------------------------#
database_list <- split(database, database$observer_id)
names(database_list) <- rep("database", length(database_list))

rm(database)

EstimateApollo <- function(database) {
  p()
  database              <- as.data.frame(database)
  apollo_inputs$database <- database
  apollo_estimate(apollo_beta, apollo_fixed, apollo_probabilities, apollo_inputs)
}

plan(cluster, workers = 4)
with_progress({
  p   <- progressor(steps = length(database_list))
  out <- future_map(database_list, EstimateApollo)
})
closeAllConnections()

#------------------------------------------------------------------------------#
# Extract results for POE simulation
#------------------------------------------------------------------------------#
estimate <- do.call("rbind", lapply(out, "[[", "estimate")) %>%
  as.data.frame() %>%
  mutate(id = seq_len(length(database_list)))

write_csv(estimate, "./data/estimate_indi.csv")

num_trips <- do.call("rbind", lapply(out, "[[", "nObs")) %>%
  as.data.frame() %>%
  mutate(id = seq_len(length(database_list)))

write_csv(num_trips, "./data/num_trips.csv")

vcov_estimate <- do.call("rbind", lapply(out, "[[", "varcov")) %>%
  as.data.frame() %>%
  mutate(id = rep(seq_len(length(database_list)), each = 2))

write_csv(vcov_estimate, "./data/cov_indi.csv")
