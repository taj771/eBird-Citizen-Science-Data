################################################################################
# Script:      21_MNL_basic_fullwage_rate.R
# Title:       MNL Basic Model — Full Wage Rate Sensitivity
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2022-03-27
# Last updated: 2025-04-09
# Description: MNL with TC and SR estimated on the full wage rate dataset.
#              Wage rate sensitivity check for Model 1. TC and SR scaled /10
#              for convergence. Cross-reference: 06_MNL_model_1_fullWR.R.
# Inputs:      data/processed/ApolloData_nalt500_wagerate_full.csv
# Outputs:     output/mnl_basic_fullwr* (Apollo model output)
################################################################################

library(tidyverse)
library(apollo)

apollo_initialise()

apollo_control <- list(
  outputDirectory = "output",
  modelName       = "mnl_basic_fullwr",
  modelDescr      = "MNL TC+SR — full wage rate",
  indivID         = "observer_id",
  nCores          = 6,
  calculateLLC    = FALSE,
  workInLogs      = TRUE
)

#------------------------------------------------------------------------------#
# Load and prepare data
#------------------------------------------------------------------------------#
database <- read_csv("./data/processed/ApolloData_nalt500_wagerate_full.csv") %>%
  mutate(across(starts_with("tc_"), ~ . / 10),
         across(starts_with("sr_"), ~ . / 10)) %>%
  select(-starts_with("park_"), -starts_with("es_")) %>%
  arrange(choice_id) %>%
  as.data.frame()

J <- database %>% select(starts_with("tc_")) %>% ncol()

#------------------------------------------------------------------------------#
# Parameters
#------------------------------------------------------------------------------#
apollo_beta <- c(b_tc = -0.20, b_sr = 0.2)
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
