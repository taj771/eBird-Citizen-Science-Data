################################################################################
# Script:      06_MNL_SR.R
# Title:       MNL Model — Full Specification with Seasonal Interactions (Small Test Dataset)
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: MNL model with TC, SR, endangered species, seasonal SR
#              interactions, and park type dummies. Uses a small test dataset
#              (ApolloData_nalt5.csv, J=6 hardcoded). Note: this is an
#              exploratory script; main analysis uses 06_MNL_model_4.R.
# Inputs:      data/processed/ApolloData_nalt5.csv
# Outputs:     output/mnl_sr/ (Apollo model output files)
################################################################################

library(apollo)
library(tidyverse)

apollo_initialise()

#------------------------------------------------------------------------------#
# Apollo control settings
#------------------------------------------------------------------------------#
apollo_control <- list(
  outputDirectory = "output",
  modelName       = "mnl_sr",
  modelDescr      = "MNL: TC + SR + ES + seasonal interactions + park types (nalt=5 test)",
  indivID         = "observer_id",
  nCores          = 6,
  workInLogs      = TRUE
)

#------------------------------------------------------------------------------#
# Load and prepare data
#------------------------------------------------------------------------------#
database <- read_csv("./data/processed/ApolloData_nalt5.csv") %>%
  mutate(across(starts_with("tc_"), ~ . / 10)) %>%
  mutate(across(starts_with("sr_"), ~ . / 10)) %>%
  arrange(choice_id) %>%
  as.data.frame()

J <- 6  # hardcoded for nalt=5 test dataset; required when nCores > 1

#------------------------------------------------------------------------------#
# Model parameters
#------------------------------------------------------------------------------#
apollo_beta <- c(
  b_tc     = 0,
  b_sr     = 0,
  b_es     = 0,
  b_2nd_sr = 0,
  b_3rd_sr = 0,
  b_4th_sr = 0,
  b_pr_nat  = 0,
  b_pr_prov = 0
)
apollo_fixed <- c()

apollo_inputs <- apollo_validateInputs()

#------------------------------------------------------------------------------#
# Probability function
#------------------------------------------------------------------------------#
apollo_probabilities <- function(apollo_beta, apollo_inputs, functionality = "estimate") {
  apollo_attach(apollo_beta, apollo_inputs)
  on.exit(apollo_detach(apollo_beta, apollo_inputs))

  P     <- list()
  V     <- list()
  avail <- list()

  for (j in 1:J) {
    V[[paste0("choice", j)]] <- b_tc * get(paste0("tc_", j)) +
      b_sr     * get(paste0("sr_", j)) +
      b_es     * get(paste0("es_", j)) +
      b_2nd_sr * get(paste0("sr_", j)) * (season == "spring") +
      b_3rd_sr * get(paste0("sr_", j)) * (season == "summer") +
      b_4th_sr * get(paste0("sr_", j)) * (season == "fall") +
      b_pr_nat  * (get(paste0("park_", j)) == "nat") +
      b_pr_prov * (get(paste0("park_", j)) == "prov")
    avail[[paste0("choice", j)]] <- get(paste0("avail_", j))
  }

  mnl_settings <- list(
    alternatives = setNames(1:J, names(V)),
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
# Estimate and save
#------------------------------------------------------------------------------#
model <- apollo_estimate(apollo_beta, apollo_fixed, apollo_probabilities, apollo_inputs)

apollo_modelOutput(model, modelOutput_settings = list(printPVal = 2))
apollo_saveOutput(model, saveOutput_settings = list(printPVal = 2))

