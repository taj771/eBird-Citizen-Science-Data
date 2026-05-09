################################################################################
# Script:      06_MNL_basic_model.R
# Title:       MNL Model — Basic (Travel Cost + Species Richness)
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Estimates a Multinomial Logit model with two parameters:
#              b_tc (travel cost) and b_sr (species richness). TC and SR
#              scaled by /10 for numerical convergence. Uses Apollo package.
#              Panel likelihood accounts for repeated choices per observer.
# Inputs:      data/processed/ApolloData_nalt500_new.RDS
# Outputs:     output/mnl_basic/ (Apollo model output files)
################################################################################

library(apollo)
library(tidyverse)

apollo_initialise()

#------------------------------------------------------------------------------#
# Apollo control settings
#------------------------------------------------------------------------------#
apollo_control <- list(
  outputDirectory = "output",
  modelName       = "mnl_basic",
  modelDescr      = "MNL: travel cost + species richness",
  indivID         = "observer_id",
  nCores          = 1,
  calculateLLC    = FALSE,
  workInLogs      = TRUE
)

#------------------------------------------------------------------------------#
# Load and prepare data
#------------------------------------------------------------------------------#
database <- readRDS("./data/processed/ApolloData_nalt500_new.RDS") %>%
  mutate(across(starts_with("tc_"), ~ . / 10)) %>%
  mutate(across(starts_with("sr_"), ~ . / 10)) %>%
  select(-starts_with(c("park_", "es_"))) %>%
  arrange(choice_id) %>%
  as.data.frame()

J <- database %>% select(starts_with("tc_")) %>% ncol()

#------------------------------------------------------------------------------#
# Model parameters
#------------------------------------------------------------------------------#
apollo_beta  <- c(b_tc = 0, b_sr = 0)
apollo_fixed <- c()

apollo_beta <- apollo_readBeta(apollo_beta, apollo_fixed,
                               apollo_control$modelName, overwriteFixed = FALSE)

apollo_inputs <- apollo_validateInputs()
apollo_inputs$J <- J

#------------------------------------------------------------------------------#
# Probability function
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
# Estimate and save
#------------------------------------------------------------------------------#
model <- apollo_estimate(apollo_beta, apollo_fixed, apollo_probabilities, apollo_inputs)

apollo_modelOutput(model, modelOutput_settings = list(printPVal = 2))
apollo_saveOutput(model, saveOutput_settings = list(printPVal = 2))

