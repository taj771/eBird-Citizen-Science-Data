################################################################################
# Script:      17_RPM_apolloSearch.R
# Title:       RPL with Apollo Start-Value Search (nalt=500)
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Mixed Logit (RPL) using apollo_searchStart to find better
#              starting values before estimation. Uses nalt=500 dataset with
#              TC and SR scaled /10, normal random SR, 50 Halton draws.
#              Cross-reference: 07_RPM.R (same model, direct estimation).
# Inputs:      data/processed/ApolloData_nalt500.csv
# Outputs:     output/MXL* (Apollo model output)
################################################################################

library(tidyverse)
library(apollo)

apollo_initialise()

apollo_control <- list(
  outputDirectory = "output",
  modelName       = "mnl_rpm_search",
  modelDescr      = "RPL with apollo_searchStart — TC+SR, nalt=500",
  indivID         = "observer_id",
  mixing          = TRUE,
  workInLogs      = TRUE,
  nCores          = 6
)

#------------------------------------------------------------------------------#
# Load and prepare data
#------------------------------------------------------------------------------#
database <- read_csv("./data/processed/ApolloData_nalt500.csv") %>%
  mutate(across(starts_with("tc_"), ~ . / 10),
         across(starts_with("sr_"), ~ . / 10)) %>%
  arrange(choice_id) %>%
  select(observer_id, choice_id, choice,
         starts_with("tc_"), starts_with("sr_"), starts_with("avail_")) %>%
  as.data.frame()

J <- 201

#------------------------------------------------------------------------------#
# Parameters (warm-started from prior MNL run)
#------------------------------------------------------------------------------#
apollo_beta <- c(b_tc     = -0.1620,
                 mu_sr    =  0.2352,
                 sigma_sr =  0.0726)

apollo_fixed <- c()

apollo_draws <- list(
  interDrawsType = "halton",
  interNDraws    = 50,
  interUnifDraws = c(),
  interNormDraws = c("draws_sr"),
  intraDrawsType = "halton",
  intraNDraws    = 0,
  intraUnifDraws = c(),
  intraNormDraws = c()
)

apollo_randCoeff <- function(apollo_beta, apollo_inputs) {
  randcoeff <- list()
  randcoeff[["b_sr"]] <- mu_sr + sigma_sr * draws_sr
  return(randcoeff)
}

apollo_inputs <- apollo_validateInputs()

#------------------------------------------------------------------------------#
# Likelihood
#------------------------------------------------------------------------------#
apollo_probabilities <- function(apollo_beta, apollo_inputs, functionality = "estimate") {
  apollo_attach(apollo_beta, apollo_inputs)
  on.exit(apollo_detach(apollo_beta, apollo_inputs))

  P     <- list()
  V     <- list()
  avail <- list()

  for (j in 1:J) {
    V[[paste0("choice", j)]]     <- b_tc * get(paste0("tc_", j)) +
                                     b_sr * get(paste0("sr_", j))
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
  P <- apollo_avgInterDraws(P, apollo_inputs, functionality)
  P <- apollo_prepareProb(P, apollo_inputs, functionality)
  return(P)
}

#------------------------------------------------------------------------------#
# Search starting values, then estimate
#------------------------------------------------------------------------------#
apollo_beta <- apollo_searchStart(apollo_beta, apollo_fixed,
                                   apollo_probabilities, apollo_inputs)

model <- apollo_estimate(apollo_beta, apollo_fixed,
                          apollo_probabilities, apollo_inputs)

apollo_modelOutput(model)
