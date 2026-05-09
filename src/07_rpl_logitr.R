################################################################################
# Script:      07_rpl_logitr.R
# Title:       Mixed Logit via logitr and mlogit Packages (Alternative Estimation)
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Alternative estimation of MNL and RPL models using logitr and
#              mlogit packages (instead of Apollo) on a small sample (n=2,000).
#              SR transformed as log(SR+1). Serves as a cross-validation
#              check against 07_RPM.R / 07_rpl_log_sr.R.
#              Includes MNL and RPL (normal random SR, R=50 Halton draws).
# Inputs:      data/processed/ApolloData_nalt500.csv
# Outputs:     Console output only (no saved files)
################################################################################

library(tidyverse)
library(logitr)
library(mlogit)

#------------------------------------------------------------------------------#
# Load and reshape data to long format (logitr/mlogit require long format)
#------------------------------------------------------------------------------#
dat <- read_csv("./data/processed/ApolloData_nalt500.csv") %>%
  mutate(across(starts_with("tc_"), ~ . / 10)) %>%
  mutate(across(starts_with("sr_"), ~ log(. + 1))) %>%
  arrange(observer_id) %>%
  select(observer_id, choice_id, choice,
         starts_with("tc_"), starts_with("sr_"), starts_with("avail_")) %>%
  sample_n(2000) %>%
  pivot_longer(-c(observer_id:choice), names_to = c("type", "site"),
               names_sep = "_", values_to = "value") %>%
  pivot_wider(names_from = "type", values_from = "value") %>%
  filter(avail == 1) %>%
  mutate(
    observer_id = as.numeric(as.factor(observer_id)),
    site        = as.numeric(site),
    choice      = ifelse(choice == site, 1, 0)
  ) %>%
  group_by(observer_id, site) %>%
  mutate(choice_id2 = seq(n())) %>%
  arrange(observer_id, choice_id2, site) %>%
  select(id = observer_id, obs_id = choice_id, site, choice, tc, sr) %>%
  ungroup()

gc()

#------------------------------------------------------------------------------#
# MNL via logitr
#------------------------------------------------------------------------------#
mnl_pref <- logitr(
  data      = dat,
  panelID   = "id",
  startVals = c(-0.23, 2.7),
  outcome   = "choice",
  numCores  = 6,
  robust    = TRUE,
  obsID     = "obs_id",
  options   = list(print_level = 1),
  pars      = c("tc", "sr")
)
summary(mnl_pref)

#------------------------------------------------------------------------------#
# RPL (normal random SR) via logitr
#------------------------------------------------------------------------------#
mxl_pref <- logitr(
  data        = dat,
  panelID     = "id",
  startVals   = c(-0.2, 3, 3),
  outcome     = "choice",
  scaleInputs = FALSE,
  numCores    = 10,
  obsID       = "obs_id",
  options     = list(print_level = 1),
  pars        = c("tc", "sr"),
  randPars    = c(sr = "n")
)
summary(mxl_pref)

#------------------------------------------------------------------------------#
# MNL via mlogit
#------------------------------------------------------------------------------#
dat2 <- dfidx(dat, idx = c("obs_id", "site"))

mnl1 <- mlogit(choice ~ tc + sr | 0, dat2,
               start = c(-0.2, 0.2),
               print.level = 2)
summary(mnl1)

#------------------------------------------------------------------------------#
# RPL via mlogit (Halton draws, R=50)
#------------------------------------------------------------------------------#
rpl1 <- mlogit(choice ~ tc + sr | 0, dat2,
               start   = c(-0.2, 0.2, 0.2),
               rpar    = c(sr = "n"),
               print.level = 2,
               panel   = TRUE,
               R       = 50,
               halton  = NA)
summary(rpl1)
