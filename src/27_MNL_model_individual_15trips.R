################################################################################
# Script:      27_MNL_model_individual_15trips.R
# Title:       Individual MNL — Lower Trip Threshold (≥15 trips)
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Estimates individual-level MNL models for observers with ≥15
#              trips (lower threshold than 23_DataExtract, which uses ≥30).
#              Serves as a robustness check on the individual WTP distribution.
#              Excludes obsr272870 (unusually high standard errors). Parallel
#              via furrr. WTP plot saved to output/inidividual15_wtp.png.
# Inputs:      data/processed/ApolloData_nalt500_MNL_mc.csv
# Outputs:     output/inidividual15_wtp.png
#              Console WTP summary
################################################################################

library(tidyverse)
library(apollo)
library(car)
library(furrr)
library(progressr)
library(ggExtra)

apollo_initialise()

#------------------------------------------------------------------------------#
# Load, filter, and prepare data
#------------------------------------------------------------------------------#
database <- read_csv("data/processed/ApolloData_nalt500_MNL_mc.csv") %>%
  filter(observer_id != "obsr272870") %>%
  dplyr::select(observer_id, choice_id, choice,
                starts_with("tc_"), starts_with("sr_"), starts_with("avail_"))

# Remove choice occasions where availability exists but TC is missing
bad_tc <- database %>%
  dplyr::select(observer_id, choice_id, starts_with("avail_"), starts_with("tc_")) %>%
  pivot_longer(-c(observer_id, choice_id),
               names_to  = c("type", "site"),
               names_sep = "_",
               values_to = "value") %>%
  pivot_wider(names_from = "type", values_from = "value") %>%
  filter(avail > 0, is.na(tc))

database <- database %>%
  filter(!(choice_id %in% bad_tc$choice_id))

rm(bad_tc)
gc()

# Keep observers with ≥15 choice occasions
df_indiv <- database %>%
  group_by(observer_id) %>%
  tally() %>%
  arrange(desc(n)) %>%
  filter(n >= 15)

database <- database %>%
  filter(observer_id %in% df_indiv$observer_id) %>%
  mutate(across(starts_with("tc_"), ~ . / 10),
         across(starts_with("sr_"), ~ . / 10)) %>%
  arrange(observer_id, choice_id) %>%
  as.data.frame()

#------------------------------------------------------------------------------#
# Apollo setup
#------------------------------------------------------------------------------#
apollo_control <- list(
  outputDirectory = "output",
  modelName       = "mnl_indi_15trips",
  modelDescr      = "Individual MNL — 15-trip threshold",
  indivID         = "observer_id",
  workInLogs      = TRUE
)

J <- database %>% dplyr::select(starts_with("tc_")) %>% ncol()

apollo_beta  <- c(b_tc = -0.2, b_sr = 0.2)
apollo_fixed <- c()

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

apollo_inputs   <- apollo::apollo_validateInputs()
apollo_inputs$J <- J

#------------------------------------------------------------------------------#
# Parallel individual estimation
#------------------------------------------------------------------------------#
database_list <- split(database, database$observer_id)

num_trips <- map_dfr(database_list, nrow) %>%
  t() %>%
  as.data.frame() %>%
  rownames_to_column(var = "observer_id") %>%
  rename(num_trips = V1)

names(database_list) <- rep("database", length(database_list))

rm(database)

EstimateApollo <- function(database) {
  p()
  database              <- as.data.frame(database)
  apollo_inputs$database <- database
  apollo_estimate(apollo_beta, apollo_fixed, apollo_probabilities, apollo_inputs)
}

plan(cluster, workers = 4)
with_progress({
  p   <- progressor(steps = length(database_list))
  out <- future_map(database_list, EstimateApollo)
})
closeAllConnections()

#------------------------------------------------------------------------------#
# Extract WTP and plot
#------------------------------------------------------------------------------#
wtp <- map_dfr(out, function(x) {
  if (x[["message"]] == "successful convergence ")
    deltaMethod(x, "(b_sr) / -b_tc")
  else
    tibble(Estimate = 0, SE = 0, `2.5 %` = 0, `97.5 %` = 0)
})

low_cutoff  <- -10
high_cutoff <- 15

wtp2 <- bind_cols(num_trips, wtp) %>%
  filter(num_trips > 14,
         low_cutoff  < Estimate,
         Estimate    < high_cutoff,
         !is.nan(SE),
         !is.infinite(SE)) %>%
  arrange(Estimate) %>%
  mutate(zstat    = abs(Estimate / SE),
         rank     = seq_len(nrow(.)),
         Estimate = round(Estimate, 2))

p <- wtp2 %>%
  mutate(`2.5 %`  = ifelse(`2.5 %`  < low_cutoff,  low_cutoff,  `2.5 %`),
         `97.5 %` = ifelse(`97.5 %` > high_cutoff, high_cutoff, `97.5 %`)) %>%
  ggplot(aes(y = Estimate, x = rank)) +
  geom_point(alpha = 0.5) +
  geom_hline(yintercept = 0) +
  geom_errorbar(aes(ymin = `2.5 %`, ymax = `97.5 %`), width = 0.1) +
  ylab("WTP for one additional species") +
  xlab("Individual birders") +
  theme_bw()

p <- ggMarginal(p, type = "histogram", margins = "y", binwidth = 0.5)
ggsave("output/inidividual15_wtp.png", plot = p, height = 10, width = 8)

cat("Mean WTP (≥15-trip observers):", mean(wtp2$Estimate), "\n")
