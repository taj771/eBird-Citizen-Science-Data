################################################################################
# Script:      06_MNL_model_2.R
# Title:       MNL Model 2 — TC + Non-Risk Species Richness + Endangered Species
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Extends Model 1 by separating species richness into non-risk
#              species (b_nrsr) and endangered species count (b_es).
#              MWTP: non-risk SR = b_nrsr / (-b_tc); ES = b_es / (-b_tc).
# Inputs:      data/processed/ApolloData_nalt500_MNL_mc.csv
# Outputs:     output/mnl_model_2/ (Apollo model output files)
################################################################################

library(apollo)
library(tidyverse)
library(car)

apollo_initialise()

apollo_control <- list(
  outputDirectory = "output",
  modelName       = "mnl_model_2",
  modelDescr      = "MNL Model 2: TC + non-risk SR + endangered species",
  indivID         = "observer_id",
  nCores          = 6,
  calculateLLC    = FALSE,
  workInLogs      = TRUE
)

database <- read_csv("./data/processed/ApolloData_nalt500_MNL_mc.csv") %>%
  arrange(choice_id) %>%
  as.data.frame()

J <- database %>% select(starts_with("tc_")) %>% ncol()

apollo_beta  <- c(b_tc = 0, b_nrsr = 0, b_es = 0)
apollo_fixed <- c()

apollo_beta <- apollo_readBeta(apollo_beta, apollo_fixed,
                               apollo_control$modelName, overwriteFixed = FALSE)

apollo_inputs <- apollo_validateInputs()
apollo_inputs$J <- J

apollo_probabilities <- function(apollo_beta, apollo_inputs, functionality = "estimate") {
  apollo_attach(apollo_beta, apollo_inputs)
  on.exit(apollo_detach(apollo_beta, apollo_inputs))

  P <- list(); V <- list(); avail <- list()

  for (j in 1:apollo_inputs$J) {
    V[[paste0("choice", j)]] <- b_tc   * get(paste0("tc_", j)) +
                                b_nrsr * get(paste0("nrsr_", j)) +
                                b_es   * get(paste0("es_", j))
    avail[[paste0("choice", j)]] <- get(paste0("avail_", j))
  }

  mnl_settings <- list(
    alternatives = setNames(1:apollo_inputs$J, names(V)),
    avail = avail, choiceVar = choice, V = V
  )

  P[["model"]] <- apollo_mnl(mnl_settings, functionality)
  P <- apollo_panelProd(P, apollo_inputs, functionality)
  P <- apollo_prepareProb(P, apollo_inputs, functionality)
  return(P)
}

model <- apollo_estimate(apollo_beta, apollo_fixed, apollo_probabilities, apollo_inputs)

apollo_modelOutput(model, modelOutput_settings = list(printPVal = 2))
apollo_saveOutput(model, saveOutput_settings = list(printPVal = 2))

#------------------------------------------------------------------------------#
# MWTP
#------------------------------------------------------------------------------#
deltaMethod(model, "(b_nrsr) / (-b_tc)")  # non-risk species richness
deltaMethod(model, "(b_es) / (-b_tc)")    # endangered species
