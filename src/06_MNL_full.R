################################################################################
# Script:      06_MNL_full.R
# Title:       MNL Full Model — TWTP and MWTP Calculations
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Full MNL specification using the non-marginal-cost dataset
#              (ApolloData_nalt500.csv). Includes TC/SR scaled by /10 for
#              convergence. Computes both Total WTP (TWTP, at mean attribute
#              values) and Marginal WTP (MWTP) for each species percentile
#              and seasonal interaction.
#              Species percentiles: min=1, p25=39, p50=72, p75=112, max=257
#              Mean species = 79.48; mean nat park = 0.069; mean prov = 0.147
# Inputs:      data/processed/ApolloData_nalt500.csv
# Outputs:     output/mnl_full/ (Apollo model output files)
################################################################################

library(apollo)
library(tidyverse)
library(car)

apollo_initialise()

apollo_control <- list(
  outputDirectory = "output",
  modelName       = "mnl_full",
  modelDescr      = "MNL full model: TC + SR + SR^2 + ES + seasonal + park types",
  indivID         = "observer_id",
  nCores          = 6,
  calculateLLC    = FALSE,
  workInLogs      = TRUE
)

database <- read_csv("./data/processed/ApolloData_nalt500.csv") %>%
  mutate(across(starts_with("tc_"), ~ . / 10)) %>%
  mutate(across(starts_with("sr_"), ~ . / 10)) %>%
  arrange(choice_id) %>%
  as.data.frame()

J <- database %>% select(starts_with("tc_")) %>% ncol()

apollo_beta <- c(
  b_tc      = 0,
  b_sr      = 0,
  b_sr2     = 0,
  b_es      = 0,
  b_2nd_sr  = 0,
  b_3rd_sr  = 0,
  b_4th_sr  = 0,
  b_pr_nat  = 0,
  b_pr_prov = 0
)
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
    V[[paste0("choice", j)]] <-
      b_tc      * get(paste0("tc_", j)) +
      b_sr      * get(paste0("sr_", j)) +
      b_sr2     * get(paste0("sr_", j))^2 +
      b_es      * get(paste0("es_", j)) +
      b_2nd_sr  * get(paste0("sr_", j)) * (season == "spring") +
      b_3rd_sr  * get(paste0("sr_", j)) * (season == "summer") +
      b_4th_sr  * get(paste0("sr_", j)) * (season == "fall") +
      b_pr_nat  * (get(paste0("park_", j)) == "nat") +
      b_pr_prov * (get(paste0("park_", j)) == "prov")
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
# TWTP at minimum species richness (s=1, mean park shares)
# Note: TC and SR divided by 10 in data prep, so /10 terms cancel in ratio
#------------------------------------------------------------------------------#
deltaMethod(model,
  "((b_sr/10)*1 + (b_sr2/100)*1 + (b_es)*2.22 +
    (b_2nd_sr/10)*1 + (b_3rd_sr/10)*1 + (b_4th_sr/10)*1 +
    (b_pr_nat)*0.069 + (b_pr_prov)*0.1474) / (-b_tc/10)")

# TWTP at mean species richness (s=79.48, fall season, mean park shares)
deltaMethod(model,
  "((b_sr/10)*79.48 + (b_sr2/100)*6317 + (b_es)*2.22 +
    (b_4th_sr/10)*70.48 + (b_pr_nat)*0.069 + (b_pr_prov)*0.1474) / (-b_tc/10)")

#------------------------------------------------------------------------------#
# MWTP: seasonal SR interaction effects
#------------------------------------------------------------------------------#
deltaMethod(model, "(b_4th_sr/10) / (-b_tc/10)")  # fall vs winter
deltaMethod(model, "(b_2nd_sr/10) / (-b_tc/10)")  # spring vs winter
deltaMethod(model, "(b_3rd_sr/10) / (-b_tc/10)")  # summer vs winter
