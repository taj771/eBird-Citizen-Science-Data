################################################################################
# Script:      06_MNL_model_3.R
# Title:       MNL Model 3 — TC + Non-Risk SR (quadratic) + Endangered Species
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Extends Model 2 with a quadratic species richness term (b_nrsr2)
#              to allow a non-linear relationship between species diversity and
#              site utility.
#              MWTP at species level s: (b_nrsr + 2*b_nrsr2*s) / (-b_tc)
#              Percentiles: min=1, p25=39, p50=72, p75=112, max=257
# Inputs:      data/processed/ApolloData_nalt500_MNL_mc.csv
# Outputs:     output/mnl_model_3/ (Apollo model output files)
################################################################################

library(apollo)
library(tidyverse)
library(car)

apollo_initialise()

apollo_control <- list(
  outputDirectory = "output",
  modelName       = "mnl_model_3",
  modelDescr      = "MNL Model 3: TC + non-risk SR + SR^2 + endangered species",
  indivID         = "observer_id",
  nCores          = 6,
  calculateLLC    = FALSE,
  workInLogs      = TRUE
)

database <- read_csv("./data/processed/ApolloData_nalt500_MNL_mc.csv") %>%
  arrange(choice_id) %>%
  as.data.frame()

J <- database %>% select(starts_with("tc_")) %>% ncol()

apollo_beta  <- c(b_tc = 0, b_nrsr = 0, b_nrsr2 = 0, b_es = 0)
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
    V[[paste0("choice", j)]] <- b_tc    * get(paste0("tc_", j)) +
                                b_nrsr  * get(paste0("nrsr_", j)) +
                                b_nrsr2 * get(paste0("nrsr_", j))^2 +
                                b_es    * get(paste0("es_", j))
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
# MWTP at species richness percentiles (MWTP = (b_nrsr + 2*b_nrsr2*s) / (-b_tc))
#------------------------------------------------------------------------------#
deltaMethod(model, "(b_nrsr + (2*b_nrsr2*1))   / (-b_tc)")   # minimum = 1
deltaMethod(model, "(b_nrsr + (2*b_nrsr2*39))  / (-b_tc)")   # 25th pct = 39
deltaMethod(model, "(b_nrsr + (2*b_nrsr2*72))  / (-b_tc)")   # 50th pct = 72
deltaMethod(model, "(b_nrsr + (2*b_nrsr2*112)) / (-b_tc)")   # 75th pct = 112
deltaMethod(model, "(b_nrsr + (2*b_nrsr2*257)) / (-b_tc)")   # maximum = 257

# MWTP: endangered species
deltaMethod(model, "(b_es) / (-b_tc)")
