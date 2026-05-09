################################################################################
# Script:      07_RPM.R
# Title:       Mixed Logit (RPL) — Random Species Richness Parameter
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Estimates a Random Parameter Logit (Mixed Logit) model allowing
#              taste heterogeneity in species richness valuation. b_tc is fixed;
#              b_sr follows a normal distribution (mean b_sr, SD sigma_sr).
#              Uses 50 Halton draws for integration. Sample of 25,000 rows for
#              computational feasibility.
# Inputs:      data/processed/ApolloData_nalt500.csv
# Outputs:     output/rpl_base/ (Apollo model output files)
################################################################################

library(apollo)
library(tidyverse)

apollo_initialise()

apollo_control <- list(
  outputDirectory = "output",
  modelName       = "rpl_base",
  modelDescr      = "RPL: TC (fixed) + SR (normal random), Halton draws=50",
  indivID         = "observer_id",
  mixing          = TRUE,
  workInLogs      = TRUE,
  calculateLLC    = FALSE,
  nCores          = 6
)

#------------------------------------------------------------------------------#
# Load and prepare data (25k sample for speed)
#------------------------------------------------------------------------------#
database <- read_csv("./data/processed/ApolloData_nalt500.csv") %>%
  mutate(across(starts_with("tc_"), ~ . / 10)) %>%
  mutate(across(starts_with("sr_"), ~ . / 10)) %>%
  arrange(choice_id) %>%
  sample_n(25000) %>%
  arrange(observer_id) %>%
  select(observer_id, choice_id, choice,
         starts_with("tc_"), starts_with("sr_"), starts_with("avail_")) %>%
  as.data.frame()

J <- database %>% select(starts_with("tc_")) %>% ncol()
gc()

#------------------------------------------------------------------------------#
# Model parameters
#------------------------------------------------------------------------------#
apollo_beta  <- c(b_tc = -0.23, b_sr = 0.25, sigma_sr = 0.07)
apollo_fixed <- c()

apollo_beta <- apollo_readBeta(apollo_beta, apollo_fixed, "rpl_base",
                               overwriteFixed = FALSE)

#------------------------------------------------------------------------------#
# Halton draws for random SR coefficient
#------------------------------------------------------------------------------#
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
  list(beta_sr = b_sr + sigma_sr * draws_sr)
}

apollo_inputs <- apollo_validateInputs()
apollo_inputs$J <- J
rm(database)
gc()

#------------------------------------------------------------------------------#
# Probability function
#------------------------------------------------------------------------------#
apollo_probabilities <- function(apollo_beta, apollo_inputs, functionality = "estimate") {
  apollo_attach(apollo_beta, apollo_inputs)
  on.exit(apollo_detach(apollo_beta, apollo_inputs))

  P <- list(); V <- list(); avail <- list()

  for (j in 1:apollo_inputs$J) {
    V[[paste0("choice", j)]]     <- b_tc    * get(paste0("tc_", j)) +
                                    beta_sr * get(paste0("sr_", j))
    avail[[paste0("choice", j)]] <- get(paste0("avail_", j))
  }

  mnl_settings <- list(
    alternatives = setNames(1:apollo_inputs$J, names(V)),
    avail = avail, choiceVar = choice, V = V
  )

  P[["model"]] <- apollo_mnl(mnl_settings, functionality)
  P <- apollo_panelProd(P, apollo_inputs, functionality)
  P <- apollo_avgInterDraws(P, apollo_inputs, functionality)
  P <- apollo_prepareProb(P, apollo_inputs, functionality)
  return(P)
}

#------------------------------------------------------------------------------#
# Estimate and save
#------------------------------------------------------------------------------#
model <- apollo_estimate(apollo_beta, apollo_fixed, apollo_probabilities, apollo_inputs)

apollo_modelOutput(model)
apollo_saveOutput(model)
