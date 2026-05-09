################################################################################
# Script:      24_DataExtract_MNL_POE_test.R
# Title:       Trip-Weighted MNL for POE Test — Aggregate Model
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Estimates a trip-weighted MNL model on the same observers used
#              in the individual-level models (23_DataExtract_IndividualChoice_POE_test.R).
#              Each trip receives weight 1/n_trips so that all individuals
#              contribute equally regardless of trip frequency. Coefficients and
#              standard errors are extracted for use in 25_Poe_test_simulation.R.
# Inputs:      data/processed/POE.csv
#              data/processed/indi_trips.csv
# Outputs:     output/mnl_poe_weighted* (Apollo model output)
################################################################################

library(tidyverse)
library(apollo)

apollo_initialise()

#------------------------------------------------------------------------------#
# Load data and attach trip weights
#------------------------------------------------------------------------------#
database <- read_csv("./data/processed/POE.csv")
df_indiv <- read_csv("./data/processed/indi_trips.csv")

weight <- df_indiv %>%
  mutate(WEIGHT = 1 / n) %>%
  select(observer_id, WEIGHT)

database <- database %>%
  left_join(weight, by = "observer_id") %>%
  select(-starts_with("park_"), -starts_with("es_")) %>%
  arrange(choice_id) %>%
  as.data.frame()

J <- database %>% dplyr::select(starts_with("tc_")) %>% ncol()

#------------------------------------------------------------------------------#
# Apollo setup
#------------------------------------------------------------------------------#
apollo_control <- list(
  outputDirectory = "output",
  modelName       = "mnl_poe_weighted",
  modelDescr      = "Trip-weighted MNL for POE test",
  indivID         = "observer_id",
  nCores          = 6,
  calculateLLC    = FALSE,
  workInLogs      = TRUE
)

apollo_beta  <- c(b_tc = 0, b_sr = 0)
apollo_fixed <- c()

apollo_beta <- apollo_readBeta(apollo_beta, apollo_fixed,
                                apollo_control$modelName,
                                overwriteFixed = FALSE)

apollo_inputs   <- apollo_validateInputs()
apollo_inputs$J <- J

#------------------------------------------------------------------------------#
# Likelihood
#------------------------------------------------------------------------------#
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

#------------------------------------------------------------------------------#
# Estimation
#------------------------------------------------------------------------------#
model <- apollo_estimate(apollo_beta, apollo_fixed,
                          apollo_probabilities, apollo_inputs)

apollo_modelOutput(model, modelOutput_settings = list(printPVal = 2))
apollo_saveOutput(model,  saveOutput_settings  = list(printPVal = 2))
