################################################################################
# Script:      06_MNL_model_individual.R
# Title:       Individual-Level MNL Models — WTP Heterogeneity (≥30 trips)
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Estimates separate MNL(TC, SR) models for each observer who
#              has at least 30 choice occasions. Models run in parallel via
#              furrr. Plots individual WTP distribution with 95% CIs.
#              WTP = b_sr / (-b_tc) per observer.
#              Output filtered to WTP in (-10, 15) range; non-converged models
#              assigned WTP = 0.
# Inputs:      data/processed/ApolloData_nalt500_new.RDS
# Outputs:     output/inidividual_wtp.png
################################################################################

library(apollo)
library(tidyverse)
library(car)
library(furrr)
library(progressr)
library(ggExtra)

apollo_initialise()

#------------------------------------------------------------------------------#
# Load data: drop rows where an available site has missing TC (data integrity)
#------------------------------------------------------------------------------#
database <- readRDS("./data/processed/ApolloData_nalt500_new.RDS") %>%
  select(observer_id, choice_id, choice,
         starts_with("tc_"), starts_with("sr_"), starts_with("avail_"))

# Identify choice_ids with available sites but missing TC
tc_long <- database %>%
  select(observer_id, choice_id, starts_with("tc_")) %>%
  pivot_longer(-c(observer_id, choice_id), values_to = "tc") %>%
  mutate(site = parse_number(name)) %>%
  select(-name)

avail_long <- database %>%
  select(observer_id, choice_id, starts_with("avail_")) %>%
  pivot_longer(-c(observer_id, choice_id), values_to = "avail") %>%
  mutate(site = parse_number(name)) %>%
  select(-name) %>%
  left_join(tc_long, by = c("observer_id", "choice_id", "site"))

bad_ids <- avail_long %>%
  filter(avail > 0 & is.na(tc)) %>%
  pull(choice_id)

rm(tc_long, avail_long)
gc()

database <- database %>%
  filter(!(choice_id %in% bad_ids))

#------------------------------------------------------------------------------#
# Restrict to observers with >= 30 choice occasions
#------------------------------------------------------------------------------#
keep_id <- database %>%
  group_by(observer_id) %>%
  tally() %>%
  filter(n >= 30) %>%
  pull(observer_id)

database <- database %>%
  filter(observer_id %in% keep_id) %>%
  mutate(across(starts_with("tc_"), ~ . / 10)) %>%
  mutate(across(starts_with("sr_"), ~ . / 10)) %>%
  arrange(observer_id, choice_id) %>%
  as.data.frame()

database_list <- split(database, database$observer_id)

num_trips <- map_dfr(database_list, nrow) %>%
  t() %>%
  as.data.frame() %>%
  rownames_to_column(var = "observer_id") %>%
  rename(num_trips = V1)

names(database_list) <- rep("database", length(database_list))

#------------------------------------------------------------------------------#
# Apollo settings (single-core per individual; parallelism at observer level)
#------------------------------------------------------------------------------#
apollo_control <- list(
  outputDirectory = "output",
  modelName       = "mnl_individual",
  modelDescr      = "Individual MNL: TC + SR",
  indivID         = "observer_id",
  workInLogs      = TRUE
)

J <- database %>% select(starts_with("tc_")) %>% ncol()

apollo_beta  <- c(b_tc = -0.2, b_sr = 0.2)
apollo_fixed <- c()

apollo_probabilities <- function(apollo_beta, apollo_inputs, functionality = "estimate") {
  apollo_attach(apollo_beta, apollo_inputs)
  on.exit(apollo_detach(apollo_beta, apollo_inputs))

  P <- list(); V <- list(); avail <- list()

  for (j in 1:apollo_inputs$J) {
    V[[paste0("choice", j)]]     <- b_tc * get(paste0("tc_", j)) +
                                    b_sr * get(paste0("sr_", j))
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

apollo_inputs <- apollo::apollo_validateInputs()
apollo_inputs$J <- J

rm(database)

#------------------------------------------------------------------------------#
# Fit individual models in parallel
#------------------------------------------------------------------------------#
EstimateApollo <- function(database) {
  p()
  apollo_inputs$database <- as.data.frame(database)
  apollo_estimate(apollo_beta, apollo_fixed, apollo_probabilities, apollo_inputs,
                  estimate_settings = list(silent = TRUE))
}

plan(cluster, workers = 6)
with_progress({
  p   <- progressor(steps = length(database_list))
  out <- future_map(database_list, EstimateApollo)
})
closeAllConnections()

#------------------------------------------------------------------------------#
# Extract WTP per individual; non-converged models → WTP = 0
#------------------------------------------------------------------------------#
wtp <- map_dfr(out, function(x) {
  if (x[["message"]] == "successful convergence ")
    deltaMethod(x, "(b_sr) / -b_tc")
  else
    tibble(Estimate = 0, SE = 0, `2.5 %` = 0, `97.5 %` = 0)
})

low_cutoff  <- -10
high_cutoff <-  15

wtp2 <- bind_cols(num_trips, wtp) %>%
  filter(
    num_trips > 29,
    Estimate > low_cutoff,
    Estimate < high_cutoff,
    !is.nan(SE),
    !is.infinite(SE)
  ) %>%
  arrange(Estimate) %>%
  mutate(
    zstat    = abs(Estimate / SE),
    rank     = seq_len(nrow(.)),
    Estimate = round(Estimate, 2)
  )

#------------------------------------------------------------------------------#
# Plot: individual WTP ranked with 95% CI
#------------------------------------------------------------------------------#
p_plot <- wtp2 %>%
  mutate(
    `2.5 %`  = pmax(`2.5 %`, low_cutoff),
    `97.5 %` = pmin(`97.5 %`, high_cutoff)
  ) %>%
  ggplot(aes(y = Estimate, x = rank)) +
  geom_point(alpha = 0.5) +
  geom_hline(yintercept = 0) +
  geom_errorbar(aes(ymin = `2.5 %`, ymax = `97.5 %`), width = 0.1) +
  ylab("WTP for one additional species") +
  xlab("Individual birders") +
  theme_bw()

p_plot <- ggMarginal(p_plot, type = "histogram", margins = "y", binwidth = 0.5)

ggsave("./output/inidividual_wtp.png", plot = p_plot, height = 10, width = 8)

mean(wtp2$Estimate)
