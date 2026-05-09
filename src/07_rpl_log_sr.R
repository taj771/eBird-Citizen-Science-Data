################################################################################
# Script:      07_rpl_log_sr.R
# Title:       Mixed Logit — Log-Transformed Species Richness
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Variant of 07_RPM.R using log(SR + 1) transformation for
#              species richness instead of /10 scaling. Random SR coefficient
#              (normal, Halton draws=50). Sample of 20,000 rows.
#              Starting values from a preliminary run of this specification.
# Inputs:      data/processed/ApolloData_nalt500.csv
# Outputs:     output/rpl_log_sr/ (Apollo model output files)
################################################################################

library(apollo)
library(tidyverse)

apollo_initialise()

apollo_control <- list(
  outputDirectory = "output",
  modelName       = "rpl_log_sr",
  modelDescr      = "RPL: TC (/10) + log(SR+1) random normal, Halton draws=50",
  indivID         = "observer_id",
  mixing          = TRUE,
  workInLogs      = TRUE,
  calculateLLC    = FALSE,
  nCores          = 6
)

#------------------------------------------------------------------------------#
# Load and prepare data
#------------------------------------------------------------------------------#
database <- read_csv("./data/processed/ApolloData_nalt500.csv") %>%
  mutate(across(starts_with("tc_"), ~ . / 10)) %>%
  mutate(across(starts_with("sr_"), ~ log(. + 1))) %>%
  arrange(choice_id) %>%
  sample_n(20000) %>%
  arrange(observer_id) %>%
  select(observer_id, choice_id, choice,
         starts_with("tc_"), starts_with("sr_"), starts_with("avail_")) %>%
  as.data.frame()

J <- database %>% select(starts_with("tc_")) %>% ncol()
gc()

#------------------------------------------------------------------------------#
# Model parameters (starting values from preliminary run)
#------------------------------------------------------------------------------#
apollo_beta  <- c(b_tc = -0.23, b_sr = 3.86, sigma_sr = 2.26)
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
