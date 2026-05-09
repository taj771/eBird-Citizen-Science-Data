################################################################################
# Script:      26_MNL_model_4_mc.R
# Title:       MNL Full Model (Model 4) — Marginal Cost Dataset
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Apollo MNL estimating the full specification (Model 4) using the
#              marginal cost dataset: TC + NRSR + NRSR² + ES + seasonal SR
#              interactions + park type dummies. MWTP computed at 5 percentiles
#              of NRSR distribution (1, 39, 72, 112, 257). Cross-reference:
#              06_MNL_model_4.R (same model, average cost dataset).
# Inputs:      data/processed/ApolloData_nalt500_MNL_basic_mc.csv
# Outputs:     output/mnl_model4_mc* (Apollo model output)
################################################################################

library(tidyverse)
library(apollo)
library(car)

apollo_initialise()

apollo_control <- list(
  outputDirectory = "output",
  modelName       = "mnl_model4_mc",
  modelDescr      = "MNL Model 4 — marginal cost, TC+NRSR+NRSR²+ES+season+park",
  indivID         = "observer_id",
  nCores          = 6,
  calculateLLC    = FALSE,
  workInLogs      = TRUE
)

#------------------------------------------------------------------------------#
# Load and prepare data
#------------------------------------------------------------------------------#
database <- read_csv("./data/processed/ApolloData_nalt500_MNL_basic_mc.csv") %>%
  arrange(choice_id) %>%
  as.data.frame()

J <- database %>% select(starts_with("tc_")) %>% ncol()

#------------------------------------------------------------------------------#
# Parameters
#------------------------------------------------------------------------------#
apollo_beta <- c(b_tc      = 0,
                 b_sr      = 0,
                 b_sr2     = 0,
                 b_es      = 0,
                 b_2nd_sr  = 0,
                 b_3rd_sr  = 0,
                 b_4th_sr  = 0,
                 b_pr_nat  = 0,
                 b_pr_prov = 0)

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
    V[[paste0("choice", j)]] <-
      b_tc     * get(paste0("tc_", j)) +
      b_sr     * get(paste0("sr_", j)) +
      b_sr2    * get(paste0("sr_", j))^2 +
      b_es     * get(paste0("es_", j)) +
      b_2nd_sr * get(paste0("sr_", j)) * (season == "spring") +
      b_3rd_sr * get(paste0("sr_", j)) * (season == "summer") +
      b_4th_sr * get(paste0("sr_", j)) * (season == "fall") +
      b_pr_nat  * (get(paste0("park_", j)) == "nat") +
      b_pr_prov * (get(paste0("park_", j)) == "prov")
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

#------------------------------------------------------------------------------#
# MWTP — non-risk species richness at 5 percentiles (equal season weights)
# Percentiles: 1st=1, 25th=39, 50th=72, 75th=112, max=257
#------------------------------------------------------------------------------#
for (nrsr in c(1, 39, 72, 112, 257)) {
  cat(sprintf("MWTP at NRSR = %d:\n", nrsr))
  print(deltaMethod(model,
    sprintf("(b_sr + (2*b_sr2*%d) + (0.25*b_2nd_sr) + (0.25*b_3rd_sr) + (0.25*b_4th_sr)) / (-b_tc)",
            nrsr)))
}

# MWTP — at-risk species
cat("MWTP for one additional at-risk species:\n")
print(deltaMethod(model, "b_es / (-b_tc)"))

# MWTP — seasonal species richness interactions
cat("MWTP spring SR:\n")
print(deltaMethod(model, "b_2nd_sr / (-b_tc)"))
cat("MWTP summer SR:\n")
print(deltaMethod(model, "b_3rd_sr / (-b_tc)"))
cat("MWTP fall SR:\n")
print(deltaMethod(model, "b_4th_sr / (-b_tc)"))
