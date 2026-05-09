################################################################################
# Script:      25_Poe_test_simulation.R
# Title:       POE Test — Simulated WTP Comparison (Individual vs. MNL)
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Implements the Poe-Giraud-Balcombe test by drawing 1,000 WTP
#              simulations from individual model distributions and the aggregate
#              MNL distribution. Tests H0: WTP_MNL = WTP_individual vs
#              H1: WTP_MNL > WTP_individual. Uses trip-count weights so all
#              observers contribute equally to the individual WTP distribution.
# Inputs:      data/estimate_indi.csv
#              data/num_trips.csv
#              data/cov_indi.csv
#              output/mnl_base_model.rds
# Outputs:     Console POE test result
#              WTP density plot
################################################################################

library(tidyverse)
library(MASS)
library(mded)
library(hrbrthemes)

set.seed(1234)

num_sims <- 1000

#------------------------------------------------------------------------------#
# Load individual model outputs
#------------------------------------------------------------------------------#
estimate  <- read_csv("./data/estimate_indi.csv") %>%
  dplyr::select(b_tc, b_sr)

num_trips <- read_csv("./data/num_trips.csv")

weight <- num_trips %>%
  mutate(weight = V1 / mean(V1)) %>%
  dplyr::select(id, weight)

cov <- read_csv("./data/cov_indi.csv")

mu  <- split(as.matrix(estimate), seq(nrow(estimate)))
var <- cov %>%
  dplyr::select(b_tc, b_sr, id) %>%
  group_split(id, .keep = FALSE) %>%
  map(as.matrix)

#------------------------------------------------------------------------------#
# Simulate WTP from individual models (trip-weighted)
#------------------------------------------------------------------------------#
sim_indiv <- map2(mu, var, ~ mvrnorm(mu = .x, Sigma = .y, n = num_sims))

weight_list <- as.list(weight$weight)

wtp_indiv <- map2(sim_indiv, weight_list, function(x, y) {
  x[, 2] / -x[, 1] * y
})

wtp_indiv <- bind_rows(wtp_indiv) %>% rowMeans()

#------------------------------------------------------------------------------#
# Simulate WTP from aggregate MNL model
#------------------------------------------------------------------------------#
model <- readRDS("./output/mnl_base_model.rds")

wtp_mnl <- mvrnorm(n     = num_sims,
                   mu    = model[["estimate"]],
                   Sigma = model[["robvarcov"]]) %>%
  as.data.frame() %>%
  mutate(wtp = b_sr / -b_tc) %>%
  pull(wtp)

#------------------------------------------------------------------------------#
# POE test: H0: WTP_MNL = WTP_individual, H1: WTP_MNL > WTP_individual
#------------------------------------------------------------------------------#
cat("=== WTP summary — individual models ===\n")
print(summary(wtp_indiv))
cat("\n=== WTP summary — aggregate MNL ===\n")
print(summary(wtp_mnl))

cat("\n=== POE test result ===\n")
mded(wtp_indiv, wtp_mnl, detail = TRUE, independent = TRUE)

#------------------------------------------------------------------------------#
# WTP distribution plot
#------------------------------------------------------------------------------#
df_wtp <- bind_rows(
  tibble(model = "indiv", sim_id = seq_len(num_sims), wtp = wtp_indiv),
  tibble(model = "mnl",   sim_id = seq_len(num_sims), wtp = wtp_mnl)
)

ggplot(df_wtp, aes(x = wtp, fill = model)) +
  geom_density(adjust = 10, alpha = 0.4) +
  scale_x_continuous(limits = c(-10, 10)) +
  scale_fill_manual(values  = c("gray10", "gray70"),
                    name    = "",
                    breaks  = c("indiv", "mnl"),
                    labels  = c("Individual Models", "RUM model")) +
  theme_bw() +
  labs(x = "MWTP", y = "Density")
