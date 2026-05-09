################################################################################
# Script:      15_single_birder_RPM.R
# Title:       Single-Observer RPL — Diagnostic Test on Two Observers
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Exploratory RPL (mixed logit) estimated on a two-observer subset
#              as a convergence diagnostic before full-sample estimation.
#              Uses nalt=50, 50 Halton draws, normal random SR parameter.
#              Not used in the main analysis; retained as a diagnostic reference.
# Inputs:      data/processed/ApolloData_nalt50.csv
# Outputs:     data/processed/ApolloData.csv (subset)
#              output/MXL* (Apollo model output)
################################################################################

library(tidyverse)
library(apollo)

#------------------------------------------------------------------------------#
# Extract two-observer subset for diagnostic
#------------------------------------------------------------------------------#
database_full <- read_csv("./data/processed/ApolloData_nalt50.csv")

database <- database_full %>%
  filter(observer_id %in% c("obsr1003923", "obsr1004857"))

write_csv(database, "./data/processed/ApolloData.csv")

#------------------------------------------------------------------------------#
# Apollo setup
#------------------------------------------------------------------------------#
apollo_initialise()

apollo_control <- list(
  outputDirectory = "output",
  modelName       = "mnl_single_birder",
  modelDescr      = "RPL diagnostic — two observers, nalt=50",
  indivID         = "observer_id",
  mixing          = TRUE,
  workInLogs      = TRUE,
  nCores          = 6
)

database <- read_csv("./data/processed/ApolloData.csv") %>%
  mutate(across(starts_with("tc_"), ~ . / 10),
         across(starts_with("sr_"), ~ . / 10)) %>%
  arrange(choice_id) %>%
  select(observer_id, choice_id, choice,
         starts_with("tc_"), starts_with("sr_"), starts_with("avail_")) %>%
  as.data.frame()

J <- 51

#------------------------------------------------------------------------------#
# Parameters
#------------------------------------------------------------------------------#
apollo_beta <- c(b_tc  = -0.01,
                 mu_sr  =  0.01,
                 sigma_sr = 0.001)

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
    V[[paste0("choice", j)]]  <- b_tc * get(paste0("tc_", j)) +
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
# Estimation
#------------------------------------------------------------------------------#
model <- apollo_estimate(apollo_beta, apollo_fixed, apollo_probabilities, apollo_inputs)
apollo_modelOutput(model)
