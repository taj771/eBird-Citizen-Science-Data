################################################################################
# Script:      06_MNL_model_4.R
# Title:       MNL Model 4 — Full Model with Seasonal Interactions (1/2 wage rate)
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Primary model. Extends Model 3 with seasonal species richness
#              interactions (spring/summer/fall vs winter baseline) and park
#              type dummies (national, provincial). Uses 1/2 wage rate.
#              MWTP at species level s, season q:
#                (b_nrsr + 2*b_nrsr2*s + b_q_sr) / (-b_tc)
#              Percentiles: min=1, p25=39, p50=72, p75=112, max=257
# Inputs:      data/processed/ApolloData_nalt500_MNL_mc.csv
# Outputs:     output/mnl_model_4/ (Apollo model output files)
################################################################################

library(apollo)
library(tidyverse)
library(car)

apollo_initialise()

apollo_control <- list(
  outputDirectory = "output",
  modelName       = "mnl_model_4",
  modelDescr      = "MNL Model 4: TC + non-risk SR + SR^2 + ES + seasonal + park types (1/2 WR)",
  indivID         = "observer_id",
  nCores          = 6,
  calculateLLC    = FALSE,
  workInLogs      = TRUE
)

database <- read_csv("./data/processed/ApolloData_nalt500_MNL_mc.csv") %>%
  arrange(choice_id) %>%
  as.data.frame()

J <- database %>% select(starts_with("tc_")) %>% ncol()

apollo_beta <- c(
  b_tc      = 0,
  b_nrsr    = 0,
  b_nrsr2   = 0,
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
      b_nrsr    * get(paste0("sr_", j)) +
      b_nrsr2   * get(paste0("sr_", j))^2 +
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
# MWTP at species richness percentiles (average across seasons: 0.25 each)
# Formula: (b_nrsr + 2*b_nrsr2*s + 0.25*(b_2nd+b_3rd+b_4th)) / (-b_tc)
#------------------------------------------------------------------------------#
deltaMethod(model, "(b_nrsr + (2*b_nrsr2*1)   + (0.25*b_2nd_sr) + (0.25*b_3rd_sr) + (0.25*b_4th_sr)) / (-b_tc)")  # min=1
deltaMethod(model, "(b_nrsr + (2*b_nrsr2*39)  + (0.25*b_2nd_sr) + (0.25*b_3rd_sr) + (0.25*b_4th_sr)) / (-b_tc)")  # p25=39
deltaMethod(model, "(b_nrsr + (2*b_nrsr2*72)  + (0.25*b_2nd_sr) + (0.25*b_3rd_sr) + (0.25*b_4th_sr)) / (-b_tc)")  # p50=72
deltaMethod(model, "(b_nrsr + (2*b_nrsr2*112) + (0.25*b_2nd_sr) + (0.25*b_3rd_sr) + (0.25*b_4th_sr)) / (-b_tc)")  # p75=112
deltaMethod(model, "(b_nrsr + (2*b_nrsr2*257) + (0.25*b_2nd_sr) + (0.25*b_3rd_sr) + (0.25*b_4th_sr)) / (-b_tc)")  # max=257

# MWTP: endangered species
deltaMethod(model, "(b_es) / (-b_tc)")

# MWTP: seasonal SR interaction effects
deltaMethod(model, "(b_2nd_sr) / (-b_tc)")  # spring vs winter
deltaMethod(model, "(b_3rd_sr) / (-b_tc)")  # summer vs winter
deltaMethod(model, "(b_4th_sr) / (-b_tc)")  # fall vs winter
