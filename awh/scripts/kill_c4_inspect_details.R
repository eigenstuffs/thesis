#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(fixest)
})
setFixest_notes(FALSE)
options(scipen = 999, width = 160)

# 1. C4a Alternative FEs & SEs (Full Sample & Discovery)
cat("=== 1. C4a ALT FEs & SEs (FULL SAMPLE 50x98-20) ===\n")
t2b <- read_csv("awh/outputs/kill_c4_2b_alt_fe_se_estimators.csv", show_col_types = FALSE)
print(as.data.frame(t2b %>%
  filter(sample == "Full_50x98_20",
         outcome %in% c("climate_irt", "RPS_binding", "EERS_target", "Polarization", "Dems", "Reps"),
         (spec == "RepFlip_Clean" & estimator == "sunab") | (spec == "DemFlip_LP" & estimator == "lpdid_clean")) %>%
  select(spec, estimator, fe, vcov, outcome, pre_wald_p, k_5, k_5_p, att, att_se, att_p) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# 2. C4a Stacked DiD & DemFlip_All sunab across all samples
cat("\n=== 2. C4a STACKED DiD & DemFlip_All SUNAB ACROSS SAMPLES ===\n")
t2 <- read_csv("awh/outputs/kill_c4_2_event_studies_all_samples.csv", show_col_types = FALSE)
print(as.data.frame(t2 %>%
  filter(estimator == "stacked_did" | (spec == "DemFlip_All" & estimator == "sunab") | (spec == "RepFlip_All" & estimator == "sunab"),
         outcome %in% c("climate_irt", "RPS_binding", "EERS_target", "Polarization", "Dems", "Reps", "log_ElecCO2")) %>%
  select(sample, spec, estimator, outcome, n_tr_states, pre_wald_p, k_5, k_5_p, att, att_se, att_p) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# 3. C4b RPS sunab decomposition: log_ElecCO2 = log_Gen_pc + log_ElecCI, plus log_EPC & Gen_AllRenew_Share
cat("\n=== 3. C4b RPS SUNAB ACCOUNTING DECOMPOSITION (log_ElecCO2 = log_Gen_pc + log_ElecCI) ===\n")
t3b <- read_csv("awh/outputs/kill_c4_3b_horizon_rps_sunab.csv", show_col_types = FALSE)
print(as.data.frame(t3b %>%
  filter(sample %in% c("Discovery_40x98_16", "HoldoutA_10x98_20", "Full_50x98_20", "Full_Drop_VT_ID_ME_CA"),
         ref_p == -1, vcov == "State",
         fe %in% c("State + Year", "State + CensusRegion^Year", "State + BEARegion^Year"),
         outcome %in% c("log_ElecCO2", "log_Gen_pc", "log_ElecCI", "log_EPC", "Gen_WindSolar_Share", "Gen_AllRenew_Share", "Gen_Coal_Share", "Gen_Gas_Share")) %>%
  select(sample, fe, outcome, pre_wald_p, k_m2, k_5, k_10, k_10_p, att, att_se, att_p) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# 4. C4b climate_irt across ALL FEs in Discovery, Holdout A, Holdout B, Full Sample (lag3)
cat("\n=== 4. C4b climate_irt (irt_lag3) ACROSS ALL SAMPLES & FEs ===\n")
t3 <- read_csv("awh/outputs/kill_c4_3_horizon_climate_irt.csv", show_col_types = FALSE)
print(as.data.frame(t3 %>%
  filter(term == "irt_lag3",
         outcome %in% c("log_ElecCO2", "log_ElecCI", "log_Gen_pc", "log_EPC"),
         sample %in% c("Discovery_40x98_16", "HoldoutA_10x98_16", "HoldoutA_10x98_20",
                       "HoldoutB_40x17_20", "HoldoutB_50x17_20", "Full_50x98_20", "Full_Drop_VT_ID")) %>%
  select(sample, fe, outcome, n_obs, est, se, p_state, p_twoway, p_dk) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 5. C4c PPML Sign Flip: UnifiedDem_lag1, Region^Year, State[Year], BasePos subset
cat("\n=== 5. C4c PPML SIGN FLIP: ALT FEs, UnifiedDem_lag1, & BASELINE > 0 SUBSET ===\n")
t4 <- read_csv("awh/outputs/kill_c4_4_ppml_sign_flip.csv", show_col_types = FALSE)
print(as.data.frame(t4 %>%
  filter(
    (sample %in% c("Discovery_40x98_16", "HoldoutA_10x98_16", "HoldoutA_10x98_20", "Full_50x98_18", "Full_50x98_20") &
     outcome %in% c("Pol_MandateCount_Bal", "Pol_MandateCount_Bal5", "Pol_MandateCount") &
     iv == "UnifiedDem_lag1" & fe == "State + Year") |
    (sample %in% c("Discovery_40x98_16", "Full_50x98_18", "Full_50x98_20") &
     outcome %in% c("Pol_MandateCount_Bal", "Pol_MandateCount_Bal5") &
     iv == "Ideology_lag1" & (fe != "State + Year" | subset != "AllStates"))
  ) %>%
  select(sample, subset, outcome, iv, fe, estimator, n_obs, est, se, p_state) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 6. Check LOSO on Pol_MandateCount_Bal (6-item, 1998-2018) AND check why Holdout A flips climate_irt lag3 positive!
cat("\n=== 6. QUICK DIAGNOSTIC: Pol_MandateCount_Bal (6-item) 50-STATE LOSO & HOLDOUT A climate_irt LOSO ===\n")
master <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel.rds") %>%
  arrange(State, Year) %>%
  mutate(
    log_ElecCO2 = log(Elec_CO2_pc),
    log_ElecCI  = log(Elec_CarbonIntensity_t_per_MWh),
    Pol_MandateCount_Bal = ifelse(Year <= 2018L,
      rowSums(across(c("w4_environment_state_rps_21", "ghg_standards_21", "w_ghg_targets_21",
                       "fgd_21", "w_mgpo_21", "w_gg_rr_21"), ~as.integer(.x > 0))), NA_integer_)
  ) %>%
  group_by(State) %>% arrange(Year, .by_group = TRUE) %>%
  mutate(irt_lag3 = lag(climate_irt, 3)) %>% ungroup()

# LOSO on Pol_MandateCount_Bal PPML (50 states, 1998-2018)
loso_m6 <- purrr::map_dfr(sort(unique(master$State)), function(st) {
  d <- master %>% filter(State != st, Year <= 2018L)
  m_o <- feols(Pol_MandateCount_Bal ~ Ideology_lag1 | State + Year, data = d, vcov = ~State)
  m_p <- fepois(Pol_MandateCount_Bal ~ Ideology_lag1 | State + Year, data = d, vcov = ~State)
  tibble(dropped = st, ols_est = coef(m_o)[1], ols_p = pvalue(m_o)[1],
         ppml_est = coef(m_p)[1], ppml_p = pvalue(m_p)[1])
})
cat(sprintf("Pol_MandateCount_Bal (6-item, 50x98-18) PPML LOSO: est [%.4f, %.4f], p [%.4f, %.4f], pct_sig05 = %.1f%%, worst=%s\n",
            min(loso_m6$ppml_est), max(loso_m6$ppml_est), min(loso_m6$ppml_p), max(loso_m6$ppml_p),
            mean(loso_m6$ppml_p < 0.05)*100, loso_m6$dropped[which.max(loso_m6$ppml_p)]))

# Check which Holdout A states drive the positive climate_irt lag3 under State[Year] + Year
ha20 <- master %>% filter(holdout_state)
loso_ha <- purrr::map_dfr(sort(unique(ha20$State)), function(st) {
  d <- ha20 %>% filter(State != st)
  f <- feols(log_ElecCO2 ~ irt_lag3 | State[Year] + Year, data = d, vcov = ~State)
  f2 <- feols(log_ElecCI ~ irt_lag3 | State[Year] + Year, data = d, vcov = ~State)
  tibble(dropped = st, elec_est = coef(f)[1], elec_p = pvalue(f)[1],
         ci_est = coef(f2)[1], ci_p = pvalue(f2)[1])
})
cat("\nHoldout A (10 states, 1998-2020) LOSO for climate_irt_lag3 under State[Year] + Year:\n")
print(as.data.frame(loso_ha %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# Check which state(s) drive the k=-2 pre-trend blip (+0.060, p=0.0001) in Discovery RPS sunab on log_ElecCI!
cat("\n=== 7. WHICH STATE DRIVES k=-2 BLIP IN DISCOVERY RPS SUNAB (log_ElecCI)? ===\n")
disc <- master %>% filter(!holdout_state, Year <= 2016L)
rps98 <- disc %>% filter(Year == 1998, !is.na(RPS_binding), RPS_binding > 0) %>% pull(State)
drps <- disc %>% filter(!(State %in% rps98)) %>% group_by(State) %>%
  mutate(rps_adopt = ifelse(any(RPS_binding > 0, na.rm=TRUE), min(Year[RPS_binding > 0], na.rm=TRUE), NA_integer_)) %>%
  ungroup() %>% mutate(rps_cohort = ifelse(is.na(rps_adopt), 10000L, as.integer(rps_adopt)))

k2_loso <- purrr::map_dfr(unique(drps$State[drps$rps_cohort < 10000L]), function(st) {
  f <- feols(log_ElecCI ~ sunab(rps_cohort, Year, ref.p = -1) | State + Year, data = drps %>% filter(State != st), vcov = ~State)
  ct <- coeftable(f)
  r_m2 <- ct["Year::-2", ]
  r_10 <- ct["Year::10", ]
  att  <- coeftable(summary(f, agg = "att"))[1, ]
  tibble(dropped = st, k_m2 = r_m2[1], k_m2_p = r_m2[4], k_10 = r_10[1], k_10_p = r_10[4], att = att[1], att_p = att[4])
}) %>% arrange(k_m2)
print(as.data.frame(k2_loso %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)
