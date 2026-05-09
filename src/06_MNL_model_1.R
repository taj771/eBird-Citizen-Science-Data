################################################################################
# Script:      06_MNL_model_1.R
# Title:       MNL Model 1 — Travel Cost + Species Richness (1/2 wage rate)
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: MNL model with travel cost (b_tc) and species richness (b_sr).
#              Uses marginal cost dataset (1/2 wage rate). Starting values set
#              close to expected signs to aid convergence.
#              MWTP for species richness = b_sr / (-b_tc).
# Inputs:      data/processed/ApolloData_nalt500_MNL_mc.csv
# Outputs:     output/mnl_model_1/ (Apollo model output files)
################################################################################

library(apollo)
library(tidyverse)
library(car)

apollo_initialise()

#------------------------------------------------------------------------------#
# Apollo control settings
#------------------------------------------------------------------------------#
apollo_control <- list(
  outputDirectory = "output",
  modelName       = "mnl_model_1",
  modelDescr      = "MNL Model 1: TC + SR (1/2 wage rate)",
  indivID         = "observer_id",
  nCores          = 6,
  calculateLLC    = FALSE,
  workInLogs      = TRUE
)

#------------------------------------------------------------------------------#
# Load and prepare data
#------------------------------------------------------------------------------#
database <- read_csv("./data/processed/ApolloData_nalt500_MNL_mc.csv") %>%
  select(-starts_with(c("park_", "es_"))) %>%
  arrange(choice_id) %>%
  as.data.frame()

J <- database %>% select(starts_with("tc_")) %>% ncol()

#------------------------------------------------------------------------------#
# Model parameters
#------------------------------------------------------------------------------#
apollo_beta  <- c(b_tc = -0.20, b_sr = 0.2)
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

#------------------------------------------------------------------------------#
# MWTP: species richness = b_sr / (-b_tc)
#------------------------------------------------------------------------------#
deltaMethod(model, "(b_sr) / (-b_tc)")
