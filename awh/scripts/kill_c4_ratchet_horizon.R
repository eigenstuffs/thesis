#!/usr/bin/env Rscript
# ==============================================================================
# HOSTILE REVIEWER 2 — KILL-TEST BRANCH C4
# Claims tested:
#   C4a: Asymmetric Policy Ratchet (Dem expansion vs Rep freeze-without-repeal)
#        + Asymmetric Caucus Polarization (Rep takeover wipes out moderate Dems)
#   C4b: Electoral-Infrastructure Horizon Mismatch
#        (climate_irt lags 2-3 under State[Year] + RPS sunab k=5..10 vs 0-5yr flip null)
#   C4c: OLS vs Poisson PPML Sign Flip on Policy Counts (Roth & Sant'Anna 2023)
#        + Mandates vs Incentives
#
# Full Unlock: Discovery (40x98-16), Holdout A (10x98-16 & 10x98-20),
#              Holdout B (40x17-20 & 50x17-20), Full Sample (50x98-20).
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(fixest)
  library(sensemakr)
})
setFixest_notes(FALSE)
options(scipen = 999, width = 160)
set.seed(20261225)

out_dir <- "awh/outputs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# ------------------------------------------------------------------------------
# 0. LOAD MASTER PANEL & BUILD DERIVED VARIABLES (ALL 50 STATES, 1998-2020)
# ------------------------------------------------------------------------------
master <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel.rds") %>%
  arrange(State, Year)

stopifnot(nrow(master) == 1150L, n_distinct(master$State) == 50L,
          min(master$Year) == 1998L, max(master$Year) == 2020L)

# Balanced mandate/incentive counts matching hunt1_measurement.R
# Note: w_gg_rr_21 is NA in 2019-2020 for all 50 states -> build BOTH 6-item (98-18) and 5-item (98-20)!
mandate_bal6 <- c("w4_environment_state_rps_21", "ghg_standards_21", "w_ghg_targets_21",
                  "fgd_21", "w_mgpo_21", "w_gg_rr_21")
mandate_bal5 <- c("w4_environment_state_rps_21", "ghg_standards_21", "w_ghg_targets_21",
                  "fgd_21", "w_mgpo_21")
incentive_bal <- c("w_ee_21", "w4_electric_decoupling_21", "w4_gas_decoupling_21",
                   "w_complete_streets_21", "pace_21", "w_environment_solar_taxcredit_21",
                   "netmeter_yearadopted_21", "environment_publicbenefit_funds_21",
                   "climate_action_plan_21")

df_all <- master %>%
  mutate(
    log_EPC     = log(EmissionsPerCapita_tCO2),
    log_ElecCO2 = log(Elec_CO2_pc),
    log_NonElec = ifelse(NonElec_CO2_pc > 0, log(NonElec_CO2_pc), NA_real_),
    log_CI      = log(CarbonIntensity_kg_per_MMBtu),
    log_EI      = log(EnergyIntensity_kBtu_per_2012USD),
    log_RGDPpc  = log(RealGDPPerCapita_2012USD),
    Gen_Total_MWh_pc = Gen_Total_MWh / (Pop_Thousands * 1000),
    log_Gen_pc  = log(Gen_Total_MWh_pc),
    log_ElecCI  = log(Elec_CarbonIntensity_t_per_MWh),
    ElecCons_pc = ElecRetailCons_BBtu / Pop_Thousands,
    log_ElecCons_pc = log(ElecCons_pc),
    Post2008    = as.integer(Year >= 2008L),
    Pol_MandateCount_Bal = ifelse(Year <= 2018L,
      rowSums(across(all_of(mandate_bal6), ~as.integer(.x > 0))), NA_integer_),
    Pol_MandateCount_Bal5 = rowSums(across(all_of(mandate_bal5), ~as.integer(.x > 0))),
    Pol_IncentiveEffCount_Bal = rowSums(across(all_of(incentive_bal), ~as.integer(.x > 0))),
    State_num = as.integer(factor(State))
  ) %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    d_climate_irt = climate_irt - lag(climate_irt, 1),
    d_RPS         = RPS_binding - lag(RPS_binding, 1),
    d_EERS        = EERS_target - lag(EERS_target, 1),
    d_Mandate     = Pol_MandateCount - lag(Pol_MandateCount, 1),
    d_MandBal5    = Pol_MandateCount_Bal5 - lag(Pol_MandateCount_Bal5, 1),
    d_PolBin      = Pol_CleanBinaryCount_Balanced - lag(Pol_CleanBinaryCount_Balanced, 1),
    irt_lead3 = lead(climate_irt, 3), irt_lead2 = lead(climate_irt, 2), irt_lead1 = lead(climate_irt, 1),
    irt_lag0  = climate_irt,
    irt_lag1  = lag(climate_irt, 1), irt_lag2 = lag(climate_irt, 2), irt_lag3 = lag(climate_irt, 3),
    irt_lag4  = lag(climate_irt, 4), irt_lag5 = lag(climate_irt, 5),
    rps_lead3 = lead(RPS_binding, 3), rps_lead2 = lead(RPS_binding, 2), rps_lead1 = lead(RPS_binding, 1),
    rps_lag0  = RPS_binding,
    rps_lag1  = lag(RPS_binding, 1), rps_lag2 = lag(RPS_binding, 2), rps_lag3 = lag(RPS_binding, 3),
    rps_lag4  = lag(RPS_binding, 4), rps_lag5 = lag(RPS_binding, 5),
    d_log_ElecCO2 = log_ElecCO2 - lag(log_ElecCO2, 1),
    d_log_ElecCI  = log_ElecCI - lag(log_ElecCI, 1),
    d_log_EPC     = log_EPC - lag(log_EPC, 1),
    d_irt_lag0    = d_climate_irt,
    d_irt_lag1    = lag(d_climate_irt, 1),
    d_irt_lag2    = lag(d_climate_irt, 2),
    d_irt_lag3    = lag(d_climate_irt, 3),
    d5_log_ElecCO2 = log_ElecCO2 - lag(log_ElecCO2, 5),
    d5_log_ElecCI  = log_ElecCI - lag(log_ElecCI, 5),
    d5_irt         = climate_irt - lag(climate_irt, 5),
    d10_log_ElecCO2 = log_ElecCO2 - lag(log_ElecCO2, 10),
    d10_log_ElecCI  = log_ElecCI - lag(log_ElecCI, 10),
    d10_irt         = climate_irt - lag(climate_irt, 10)
  ) %>%
  ungroup()

# Helper: build state transition metadata WITHIN any sample panel
add_state_meta <- function(dat) {
  meta_cols <- c("ctrl_init", "first_rep_yr", "n_rep_flips", "first_dem_yr", "n_dem_flips",
                 "rps_adopt_yr", "rps_init_pos", "n_rep", "n_dem", "n_spl",
                 "always_rep", "always_dem", "clean_first_rep_yr", "clean_first_dem_yr")
  dat <- dat %>% select(-any_of(meta_cols))
  yr_min <- min(dat$Year)
  n_yrs  <- n_distinct(dat$Year)
  ctrl_init <- dat %>% filter(Year == yr_min) %>% select(State, ctrl_init = LegControl)
  first_rep <- dat %>% filter(FlipToUnifiedRep == 1L) %>% group_by(State) %>%
    summarise(first_rep_yr = min(Year), n_rep_flips = n(), .groups = "drop")
  first_dem <- dat %>% filter(FlipToUnifiedDem == 1L) %>% group_by(State) %>%
    summarise(first_dem_yr = min(Year), n_dem_flips = n(), .groups = "drop")
  rps_adopt <- dat %>% group_by(State) %>%
    summarise(
      rps_adopt_yr = ifelse(any(RPS_binding > 0, na.rm = TRUE), min(Year[RPS_binding > 0], na.rm = TRUE), NA_integer_),
      rps_init_pos = any(Year == yr_min & !is.na(RPS_binding) & RPS_binding > 0),
      n_rep = sum(UnifiedRep == 1L, na.rm = TRUE),
      n_dem = sum(UnifiedDem == 1L, na.rm = TRUE),
      n_spl = sum(SplitLegislature == 1L, na.rm = TRUE),
      always_rep = (n_rep >= (n_yrs - 1L) & n_dem == 0L & n_spl == 0L),
      always_dem = (n_dem >= (n_yrs - 1L) & n_rep == 0L & n_spl == 0L),
      .groups = "drop"
    )
  meta <- rps_adopt %>%
    left_join(ctrl_init, by = "State") %>%
    left_join(first_rep, by = "State") %>%
    left_join(first_dem, by = "State") %>%
    mutate(
      clean_first_rep_yr = ifelse(!is.na(first_rep_yr) & (is.na(ctrl_init) | ctrl_init != "UnifiedRep"), first_rep_yr, NA_integer_),
      clean_first_dem_yr = ifelse(!is.na(first_dem_yr) & (is.na(ctrl_init) | ctrl_init != "UnifiedDem"), first_dem_yr, NA_integer_)
    )
  dat %>% left_join(meta, by = "State")
}

# Pre-build core sample slices
s_disc     <- add_state_meta(df_all %>% filter(!holdout_state, Year <= 2016L))
s_holdA16  <- add_state_meta(df_all %>% filter(holdout_state,  Year <= 2016L))
s_holdA20  <- add_state_meta(df_all %>% filter(holdout_state))
s_disc20   <- add_state_meta(df_all %>% filter(!holdout_state))
s_holdB40  <- df_all %>% filter(!holdout_state, Year >= 2017L)
s_holdB50  <- df_all %>% filter(Year >= 2017L)
s_full     <- add_state_meta(df_all)

# Also recompute leads/lags strictly inside Discovery & HoldoutA16 so 2017+ never leaks into leads!
recompute_leads_within <- function(dat) {
  dat %>%
    group_by(State) %>%
    arrange(Year, .by_group = TRUE) %>%
    mutate(
      irt_lead3 = lead(climate_irt, 3), irt_lead2 = lead(climate_irt, 2), irt_lead1 = lead(climate_irt, 1),
      rps_lead3 = lead(RPS_binding, 3), rps_lead2 = lead(RPS_binding, 2), rps_lead1 = lead(RPS_binding, 1)
    ) %>%
    ungroup()
}
s_disc    <- recompute_leads_within(s_disc)
s_holdA16 <- recompute_leads_within(s_holdA16)

# Helper: EXACT joint Wald F-test on sunab aggregated pre-trend coefficients (k in -4, -3, -2)
sunab_pre_wald <- function(fit, pre_ks = c(-4, -3, -2), vcov_spec = NULL) {
  s <- if (is.null(vcov_spec)) summary(fit) else summary(fit, vcov = vcov_spec)
  b <- coef(s)
  V <- tryCatch(vcov(s), error = function(e) NULL)
  if (is.null(V) || is.null(b)) return(list(p = NA_real_, stat = NA_real_, df = 0L))
  nms <- names(b)
  ks  <- suppressWarnings(as.integer(gsub("^.*::(-?[0-9]+)$", "\\1", nms)))
  idx <- which(ks %in% pre_ks)
  if (length(idx) == 0L) return(list(p = NA_real_, stat = NA_real_, df = 0L))
  b_pre <- as.numeric(b[idx])
  V_pre <- as.matrix(V[idx, idx, drop = FALSE])
  if (any(is.na(b_pre)) || any(is.na(V_pre))) return(list(p = NA_real_, stat = NA_real_, df = length(idx)))
  chi2 <- tryCatch(as.numeric(t(b_pre) %*% solve(V_pre) %*% b_pre),
                   error = function(e) tryCatch(as.numeric(t(b_pre) %*% qr.solve(V_pre, tol = 1e-12) %*% b_pre), error = function(e2) NA_real_))
  if (is.na(chi2) || chi2 < 0) return(list(p = NA_real_, stat = NA_real_, df = length(idx)))
  df1 <- length(idx)
  df2 <- tryCatch(as.numeric(degrees_freedom(s, type = "t")), error = function(e) Inf)
  p_val <- if (is.finite(df2) && df2 > df1) pf(chi2 / df1, df1, df2, lower.tail = FALSE) else pchisq(chi2, df1, lower.tail = FALSE)
  list(p = p_val, stat = chi2 / df1, df = df1)
}

# ==============================================================================
# MODULE 1: POLICY RATCHET RAW AUDIT (ALL SAMPLES + TRUMP-ERA 2017-2020 AUDIT)
# ==============================================================================
cat("\n==============================================================================\n")
cat("MODULE 1: POLICY RATCHET RAW AUDIT & TRUMP-ERA (2017-2020) ROLLBACK CHECK\n")
cat("==============================================================================\n")

calc_ratchet_table <- function(dat, sample_name) {
  # Simple LegControl + detailed regime if meta exists
  base_leg <- dat %>%
    filter(!is.na(LegControl)) %>%
    group_by(group_type = "LegControl", regime = LegControl) %>%
    summarise(
      n_obs       = n(),
      mean_d_irt  = mean(d_climate_irt, na.rm = TRUE),
      med_d_irt   = median(d_climate_irt, na.rm = TRUE),
      pct_neg05_irt = mean(d_climate_irt < -0.05, na.rm = TRUE) * 100,
      pct_neg10_irt = mean(d_climate_irt < -0.10, na.rm = TRUE) * 100,
      pct_pos05_irt = mean(d_climate_irt > 0.05, na.rm = TRUE) * 100,
      mean_d_RPS  = mean(d_RPS, na.rm = TRUE),
      pct_neg_RPS = mean(d_RPS < -0.1, na.rm = TRUE) * 100,
      pct_pos_RPS = mean(d_RPS > 0.1, na.rm = TRUE) * 100,
      mean_d_EERS = mean(d_EERS, na.rm = TRUE),
      pct_neg_EERS = mean(d_EERS < -0.05, na.rm = TRUE) * 100,
      mean_d_Mand = mean(d_Mandate, na.rm = TRUE),
      pct_neg_Mand = mean(d_Mandate < 0, na.rm = TRUE) * 100,
      mean_d_Bin  = mean(d_PolBin, na.rm = TRUE),
      .groups = "drop"
    )
  out <- base_leg
  if ("first_rep_yr" %in% names(dat)) {
    det <- dat %>%
      filter(!is.na(LegControl)) %>%
      mutate(
        rel_rep = Year - first_rep_yr,
        rel_dem = Year - first_dem_yr,
        regime = case_when(
          !is.na(rel_rep) & rel_rep >= 0 & rel_rep <= 4 & UnifiedRep == 1 ~ "PostRepFlip(k=0..4,inRep)",
          !is.na(rel_dem) & rel_dem >= 0 & rel_dem <= 4 & UnifiedDem == 1 ~ "PostDemFlip(k=0..4,inDem)",
          always_rep ~ "AlwaysRep",
          always_dem ~ "AlwaysDem",
          UnifiedRep == 1 ~ "OtherUnifiedRep",
          UnifiedDem == 1 ~ "OtherUnifiedDem",
          TRUE ~ "Split"
        )
      ) %>%
      group_by(group_type = "DetailedRegime", regime) %>%
      summarise(
        n_obs       = n(),
        mean_d_irt  = mean(d_climate_irt, na.rm = TRUE),
        med_d_irt   = median(d_climate_irt, na.rm = TRUE),
        pct_neg05_irt = mean(d_climate_irt < -0.05, na.rm = TRUE) * 100,
        pct_neg10_irt = mean(d_climate_irt < -0.10, na.rm = TRUE) * 100,
        pct_pos05_irt = mean(d_climate_irt > 0.05, na.rm = TRUE) * 100,
        mean_d_RPS  = mean(d_RPS, na.rm = TRUE),
        pct_neg_RPS = mean(d_RPS < -0.1, na.rm = TRUE) * 100,
        pct_pos_RPS = mean(d_RPS > 0.1, na.rm = TRUE) * 100,
        mean_d_EERS = mean(d_EERS, na.rm = TRUE),
        pct_neg_EERS = mean(d_EERS < -0.05, na.rm = TRUE) * 100,
        mean_d_Mand = mean(d_Mandate, na.rm = TRUE),
        pct_neg_Mand = mean(d_Mandate < 0, na.rm = TRUE) * 100,
        mean_d_Bin  = mean(d_PolBin, na.rm = TRUE),
        .groups = "drop"
      )
    out <- bind_rows(out, det)
  }
  out %>% mutate(sample = sample_name, .before = 1)
}

ratchet_all <- bind_rows(
  calc_ratchet_table(s_disc,    "Discovery_40x98_16"),
  calc_ratchet_table(s_holdA16, "HoldoutA_10x98_16"),
  calc_ratchet_table(s_holdA20, "HoldoutA_10x98_20"),
  calc_ratchet_table(s_holdB40, "HoldoutB_40x17_20"),
  calc_ratchet_table(s_holdB50, "HoldoutB_50x17_20"),
  calc_ratchet_table(s_full,    "Full_50x98_20")
)
write_csv(ratchet_all, file.path(out_dir, "kill_c4_1_ratchet_raw.csv"))

print(as.data.frame(ratchet_all %>% filter(group_type == "LegControl") %>%
  select(sample, regime, n_obs, mean_d_irt, pct_neg05_irt, pct_neg10_irt, mean_d_RPS, pct_neg_RPS, mean_d_EERS, pct_neg_EERS, mean_d_Mand, pct_neg_Mand) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# Diagnose EXACT drivers of 2017-2020 climate_irt drops!
# Check every policy indicator column in master_panel for changes in 2017-2020
pol_cols <- c("RPS_binding", "EERS_target", "GasTax", "PreemptGasBan",
              "climate_action_plan_21", "netmeter_yearadopted_21", "pace_21", "w_ee_21",
              "w_environment_solar_taxcredit_21", "w_low_income_ee_21", "public_building_standards",
              "w4_electric_decoupling_21", "w4_gas_decoupling_21", "environment_ca_car_emissions_standards_21",
              "w4_environment_state_rps_21", "w_ghg_targets_21", "community_solar",
              "environment_ghg_cap_21", "environment_publicbenefit_funds_21", "fgd_21",
              "ghg_standards_21", "w_complete_streets_21", "w_environment_state_nepas_21", "w_mgpo_21")
pol_cols <- intersect(pol_cols, names(df_all))

trump_drops <- df_all %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(across(all_of(pol_cols), ~ .x - lag(.x, 1), .names = "chg_{.col}")) %>%
  ungroup() %>%
  filter(Year >= 2017L) %>%
  mutate(
    any_neg_pol = rowSums(across(starts_with("chg_"), ~ as.integer(!is.na(.x) & .x < 0))) > 0,
    preempt_new = !is.na(chg_PreemptGasBan) & chg_PreemptGasBan > 0
  )

# Summarize which policy columns changed negatively or PreemptGasBan turned on in 2017-2020
cat("\n--- TRUMP ERA (2017-2020) DIAGNOSTIC: WHAT DROVE climate_irt DROPS? ---\n")
trump_diag <- trump_drops %>%
  filter(d_climate_irt < -0.05 | d_RPS < -0.1 | d_EERS < -0.05 | preempt_new | State %in% c("OH", "KS", "WV", "IA", "IN")) %>%
  select(State, Year, holdout_state, LegControl, climate_irt, d_climate_irt, RPS_binding, d_RPS, EERS_target, d_EERS,
         PreemptGasBan, chg_PreemptGasBan, d_Mandate, d_PolBin) %>%
  arrange(Year, d_climate_irt)
write_csv(trump_diag, file.path(out_dir, "kill_c4_1b_trump_era_drops.csv"))
print(as.data.frame(trump_diag %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# Check ALL policy columns in df_all for changes in 2019 among dropping GOP states!
all_pol_like <- grep("(_21$|^x_|^z_|^w_|^w4_|^environment_|^public_|^community_|^climate_|^netmeter|^pace_|^fgd_|^ghg_|^RPS_|^EERS_|^Preempt)", names(df_all), value = TRUE)
all_pol_like <- setdiff(all_pol_like, c("climate_irt", "climate_irt_se", "climate_irt_lag1", "climate_irt_lag2", "climate_irt_lag3", "d_climate_irt"))
chgs_2019 <- df_all %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(across(all_of(all_pol_like), ~ .x - lag(.x, 1))) %>%
  ungroup() %>%
  filter(Year == 2019L, State %in% c("WY", "WV", "AK", "TN", "ID", "AL", "FL", "KS", "NC", "WI", "IA")) %>%
  select(State, all_of(all_pol_like)) %>%
  pivot_longer(-State, names_to = "policy_col", values_to = "chg_2019") %>%
  filter(!is.na(chg_2019), abs(chg_2019) > 1e-6)
cat("\n--- EXACT POLICY COLUMN CHANGES IN 2019 FOR THE 11 DROPPING GOP STATES ---\n")
if (nrow(chgs_2019) == 0L) {
  cat("ZERO individual policy columns changed negatively (or at all) in 2019 in these states! Checking 2018-2020 all policy columns...\n")
} else {
  print(as.data.frame(chgs_2019), row.names = FALSE)
}
# Check whether 2019 drop is correlated with baseline climate_irt (IRT mean/scale shift or new 2019 item!)
cat("\n--- CORRELATION OF d_climate_irt IN 2019 WITH 2018 LEVEL & IDEOLOGY ---\n")
d19 <- df_all %>% filter(Year == 2019L) %>%
  left_join(df_all %>% filter(Year == 2018L) %>% select(State, irt18 = climate_irt), by = "State")
cat(sprintf("cor(d_irt_2019, irt_2018) = %.3f | cor(d_irt_2019, Ideology_2019) = %.3f | mean(d_irt_2019) all 50 = %.4f\n",
            cor(d19$d_climate_irt, d19$irt18, use="complete.obs"),
            cor(d19$d_climate_irt, d19$Ideology, use="complete.obs"),
            mean(d19$d_climate_irt, na.rm=TRUE)))
yr_leg_irt <- df_all %>%
  filter(Year >= 2010L, !is.na(LegControl)) %>%
  group_by(Year, LegControl) %>%
  summarise(n = n(), mean_d_irt = mean(d_climate_irt, na.rm = TRUE),
            pct_neg05 = mean(d_climate_irt < -0.05, na.rm = TRUE)*100,
            mean_d_RPS = mean(d_RPS, na.rm = TRUE),
            n_preempt_new = sum(PreemptGasBan == 1, na.rm = TRUE), .groups = "drop")
cat("\n--- ANNUAL d_climate_irt BY YEAR x LEGCONTROL (2010-2020) ---\n")
print(as.data.frame(yr_leg_irt %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# ==============================================================================
# MODULE 2: C4a EVENT STUDIES ACROSS SAMPLES, ESTIMATORS, FEs, SEs, & PLACEBOS
# ==============================================================================
cat("\n==============================================================================\n")
cat("MODULE 2: C4a RATCHET & ASYMMETRIC POLARIZATION KILL TESTS\n")
cat("==============================================================================\n")

run_sunab_exact <- function(dat, y, cohort_col, sample_lbl, spec_lbl,
                            fe_str = "State + Year", vcov_spec = ~State) {
  d <- dat %>%
    mutate(y_val = .data[[y]],
           cohort = ifelse(is.na(.data[[cohort_col]]), 10000L, as.integer(.data[[cohort_col]]))) %>%
    filter(!is.na(y_val))
  n_tr_states <- n_distinct(d$State[d$cohort < 10000L])
  n_ctrl_states <- n_distinct(d$State[d$cohort == 10000L])
  if (nrow(d) < 40L || n_tr_states < 2L || n_ctrl_states < 1L) return(NULL)
  fml <- as.formula(paste0("y_val ~ sunab(cohort, Year, ref.p = -1) | ", fe_str))
  fit <- tryCatch(feols(fml, data = d, vcov = vcov_spec), error = function(e) NULL)
  if (is.null(fit)) return(NULL)
  ct <- as.data.frame(coeftable(fit))
  ct$term <- rownames(ct)
  ct$k <- suppressWarnings(as.integer(gsub("^.*::(-?[0-9]+)$", "\\1", ct$term)))
  pw <- sunab_pre_wald(fit, c(-4, -3, -2))
  att_fit <- tryCatch(summary(fit, agg = "att"), error = function(e) NULL)
  att_est <- att_se <- att_p <- NA_real_
  if (!is.null(att_fit)) {
    ac <- coeftable(att_fit)
    if (nrow(ac) >= 1) { att_est <- ac[1,1]; att_se <- ac[1,2]; att_p <- ac[1,4] }
  }
  get_k <- function(kk, col = "Estimate") { r <- ct %>% filter(k == kk); if (nrow(r) == 1) r[[col]] else NA_real_ }
  tibble(
    sample = sample_lbl, spec = spec_lbl, estimator = "sunab", fe = fe_str,
    outcome = y, n_obs = nobs(fit), n_tr_states = n_tr_states, n_ctrl_states = n_ctrl_states,
    pre_wald_p = pw$p, pre_wald_df = pw$df,
    k_m4 = get_k(-4), k_m3 = get_k(-3), k_m2 = get_k(-2),
    k_0 = get_k(0), k_1 = get_k(1), k_2 = get_k(2), k_3 = get_k(3), k_4 = get_k(4), k_5 = get_k(5),
    k_5_se = get_k(5, "Std. Error"), k_5_p = get_k(5, "Pr(>|t|)"),
    att = att_est, att_se = att_se, att_p = att_p
  )
}

run_lpdid_exact <- function(dat, y, flip_col, state_col, sample_lbl, spec_lbl,
                            fe_str = "Year", vcov_spec = ~State) {
  horizons <- c(-4, -3, -2, 0, 1, 2, 3, 4, 5)
  res <- map_dfr(horizons, function(h) {
    d <- dat %>%
      arrange(State, Year) %>%
      group_by(State) %>%
      mutate(
        y_base = lag(.data[[y]], 1),
        y_h    = if (h >= 0) lead(.data[[y]], h) else lag(.data[[y]], -h),
        dy     = y_h - y_base,
        D_it   = .data[[flip_col]],
        prev_in = lag(.data[[state_col]], 1)
      ) %>%
      mutate(
        any_flip_fwd = if (h >= 0) {
          v <- rep(0L, n()); fl <- replace_na(.data[[flip_col]], 0L)
          for (s in 0:h) v <- v + replace_na(lead(fl, s), 0L)
          v > 0L
        } else {
          v <- rep(0L, n()); fl <- replace_na(.data[[flip_col]], 0L)
          for (s in 0:(-h)) v <- v + replace_na(lag(fl, s), 0L)
          v > 0L
        }
      ) %>%
      ungroup()
    d_clean <- d %>%
      filter(!is.na(dy), !is.na(D_it),
             D_it == 1L | (D_it == 0L & !is.na(prev_in) & prev_in == 0L & !any_flip_fwd))
    n_tr <- sum(d_clean$D_it == 1L)
    if (nrow(d_clean) < 25L || n_tr < 2L) return(NULL)
    fit <- tryCatch(feols(as.formula(paste0("dy ~ D_it | ", fe_str)), data = d_clean, vcov = vcov_spec), error = function(e) NULL)
    if (is.null(fit)) return(NULL)
    ct <- coeftable(fit)
    if (!("D_it" %in% rownames(ct))) return(NULL)
    tibble(k = h, est = ct["D_it", 1], se = ct["D_it", 2], pval = ct["D_it", 4],
           n_obs = nobs(fit), n_tr = n_tr)
  })
  if (nrow(res) == 0L) return(NULL)
  get_k <- function(kk, col = "est") { r <- res %>% filter(k == kk); if (nrow(r) == 1) r[[col]] else NA_real_ }
  # Also compute pooled post (h=0..5 average dy per event) for an exact SE/p on post-average ATT
  d_pool <- dat %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(
      y_base = lag(.data[[y]], 1),
      y_post_avg = (lead(.data[[y]], 0) + lead(.data[[y]], 1) + lead(.data[[y]], 2) +
                    lead(.data[[y]], 3) + lead(.data[[y]], 4) + lead(.data[[y]], 5)) / 6,
      dy_pool = y_post_avg - y_base,
      D_it = .data[[flip_col]],
      prev_in = lag(.data[[state_col]], 1),
      fl = replace_na(.data[[flip_col]], 0L),
      any_flip5 = (fl + replace_na(lead(fl,1),0L) + replace_na(lead(fl,2),0L) +
                   replace_na(lead(fl,3),0L) + replace_na(lead(fl,4),0L) + replace_na(lead(fl,5),0L)) > 0L
    ) %>%
    ungroup() %>%
    filter(!is.na(dy_pool), !is.na(D_it),
           D_it == 1L | (D_it == 0L & !is.na(prev_in) & prev_in == 0L & !any_flip5))
  att_est <- att_se <- att_p <- NA_real_
  if (nrow(d_pool) >= 25L && sum(d_pool$D_it == 1L) >= 2L) {
    fp <- tryCatch(feols(as.formula(paste0("dy_pool ~ D_it | ", fe_str)), data = d_pool, vcov = vcov_spec), error = function(e) NULL)
    if (!is.null(fp) && "D_it" %in% rownames(coeftable(fp))) {
      cp <- coeftable(fp)["D_it", ]
      att_est <- cp[1]; att_se <- cp[2]; att_p <- cp[4]
    }
  }
  pre_ps <- res$pval[res$k %in% c(-4, -3, -2)]
  pre_ps <- pre_ps[!is.na(pre_ps)]
  tibble(
    sample = sample_lbl, spec = spec_lbl, estimator = "lpdid_clean", fe = fe_str,
    outcome = y, n_obs = max(res$n_obs, na.rm = TRUE),
    n_tr_states = max(res$n_tr, na.rm = TRUE), n_ctrl_states = NA_integer_,
    pre_wald_p = if (length(pre_ps) > 0) min(pre_ps) else NA_real_, pre_wald_df = length(pre_ps),
    k_m4 = get_k(-4), k_m3 = get_k(-3), k_m2 = get_k(-2),
    k_0 = get_k(0), k_1 = get_k(1), k_2 = get_k(2), k_3 = get_k(3), k_4 = get_k(4), k_5 = get_k(5),
    k_5_se = get_k(5, "se"), k_5_p = get_k(5, "pval"),
    att = att_est, att_se = att_se, att_p = att_p
  )
}

# Stacked DiD (Cengiz et al. 2019): clean cohort-specific stacks, window [-4, +5], never-treated or not-yet-treated (> g+5)
run_stacked_did <- function(dat, y, cohort_col, sample_lbl, spec_lbl, win_pre = -4L, win_post = 5L,
                            fe_type = "StateYear", vcov_spec = ~State) {
  d <- dat %>%
    mutate(y_val = .data[[y]],
           g = .data[[cohort_col]]) %>%
    filter(!is.na(y_val))
  cohorts <- sort(unique(d$g[!is.na(d$g)]))
  if (length(cohorts) < 1L) return(NULL)
  stacks <- map_dfr(cohorts, function(cg) {
    sub <- d %>%
      filter(Year >= (cg + win_pre), Year <= (cg + win_post)) %>%
      filter((!is.na(g) & g == cg) | is.na(g) | g > (cg + win_post)) %>%
      mutate(
        stack_id = cg,
        treated = as.integer(!is.na(g) & g == cg),
        rel_time = Year - cg,
        post = as.integer(rel_time >= 0L)
      )
    if (sum(sub$treated == 1L) == 0L || sum(sub$treated == 0L) == 0L) return(NULL)
    sub
  })
  if (nrow(stacks) < 40L || n_distinct(stacks$State[stacks$treated == 1L]) < 2L) return(NULL)
  fe_rhs <- if (fe_type == "RegionYear") "State^stack_id + CensusRegion^Year^stack_id" else "State^stack_id + Year^stack_id"
  fit_es  <- tryCatch(feols(as.formula(paste0("y_val ~ i(rel_time, treated, ref = -1) | ", fe_rhs)), data = stacks, vcov = vcov_spec), error = function(e) NULL)
  fit_did <- tryCatch(feols(as.formula(paste0("y_val ~ treated:post | ", fe_rhs)), data = stacks, vcov = vcov_spec), error = function(e) NULL)
  if (is.null(fit_es) || is.null(fit_did)) return(NULL)
  ct <- as.data.frame(coeftable(fit_es))
  ct$term <- rownames(ct)
  ct$k <- suppressWarnings(as.integer(gsub("^rel_time::(-?[0-9]+):treated$", "\\1", ct$term)))
  # Exact Wald test on pre-trends k in -4,-3,-2
  nms <- names(coef(fit_es))
  ks  <- suppressWarnings(as.integer(gsub("^rel_time::(-?[0-9]+):treated$", "\\1", nms)))
  idx <- which(ks %in% c(-4, -3, -2))
  pre_p <- NA_real_
  if (length(idx) > 0L) {
    esc <- gsub("([.|()\\^{}+$*?\\[\\]])", "\\\\\\1", nms[idx])
    wt <- tryCatch(wald(fit_es, keep = paste0("^(", paste(esc, collapse = "|"), ")$"), print = FALSE), error = function(e) NULL)
    if (is.list(wt) && !is.null(wt$p)) pre_p <- as.numeric(wt$p)
  }
  cd <- coeftable(fit_did)
  get_k <- function(kk, col = "Estimate") { r <- ct %>% filter(k == kk); if (nrow(r) == 1) r[[col]] else NA_real_ }
  tibble(
    sample = sample_lbl, spec = spec_lbl, estimator = "stacked_did", fe = fe_rhs,
    outcome = y, n_obs = nobs(fit_did),
    n_tr_states = n_distinct(stacks$State[stacks$treated == 1L]),
    n_ctrl_states = n_distinct(stacks$State[stacks$treated == 0L]),
    pre_wald_p = pre_p, pre_wald_df = length(idx),
    k_m4 = get_k(-4), k_m3 = get_k(-3), k_m2 = get_k(-2),
    k_0 = get_k(0), k_1 = get_k(1), k_2 = get_k(2), k_3 = get_k(3), k_4 = get_k(4), k_5 = get_k(5),
    k_5_se = get_k(5, "Std. Error"), k_5_p = get_k(5, "Pr(>|t|)"),
    att = cd[1, 1], att_se = cd[1, 2], att_p = cd[1, 4]
  )
}

c4a_outcomes <- c("Ideology", "Polarization", "Dems", "Reps", "climate_irt",
                  "RPS_binding", "EERS_target", "Pol_CleanBinaryCount_Balanced",
                  "Pol_MandateCount", "log_EPC", "log_ElecCO2", "log_ElecCI")

sample_list <- list(
  list(lbl = "Discovery_40x98_16", dat = s_disc),
  list(lbl = "HoldoutA_10x98_16",  dat = s_holdA16),
  list(lbl = "HoldoutA_10x98_20",  dat = s_holdA20),
  list(lbl = "DiscStates_40x98_20", dat = s_disc20),
  list(lbl = "Full_50x98_20",      dat = s_full)
)

es_all_rows <- list()
for (sl in sample_list) {
  d_no_ne <- sl$dat %>% filter(State != "NE")
  d_rep_clean <- d_no_ne %>% filter(is.na(ctrl_init) | ctrl_init != "UnifiedRep")
  d_dem_clean <- d_no_ne %>% filter(is.na(ctrl_init) | ctrl_init != "UnifiedDem")
  for (y in c4a_outcomes) {
    es_all_rows[[length(es_all_rows)+1]] <- run_lpdid_exact(d_no_ne, y, "FlipToUnifiedDem", "UnifiedDem", sl$lbl, "DemFlip_AllEvents")
    es_all_rows[[length(es_all_rows)+1]] <- run_lpdid_exact(d_no_ne, y, "FlipToUnifiedRep", "UnifiedRep", sl$lbl, "RepFlip_AllEvents")
    es_all_rows[[length(es_all_rows)+1]] <- run_sunab_exact(d_no_ne, y, "first_dem_yr", sl$lbl, "DemFlip_All")
    es_all_rows[[length(es_all_rows)+1]] <- run_sunab_exact(d_no_ne, y, "first_rep_yr", sl$lbl, "RepFlip_All")
    es_all_rows[[length(es_all_rows)+1]] <- run_sunab_exact(d_rep_clean, y, "clean_first_rep_yr", sl$lbl, "RepFlip_Clean_vsNeverRep")
    es_all_rows[[length(es_all_rows)+1]] <- run_sunab_exact(d_dem_clean, y, "clean_first_dem_yr", sl$lbl, "DemFlip_Clean_vsNeverDem")
    es_all_rows[[length(es_all_rows)+1]] <- run_stacked_did(d_rep_clean, y, "clean_first_rep_yr", sl$lbl, "RepFlip_Clean_Stacked")
    es_all_rows[[length(es_all_rows)+1]] <- run_stacked_did(d_no_ne, y, "first_dem_yr", sl$lbl, "DemFlip_All_Stacked")
  }
}
es_all_df <- bind_rows(es_all_rows)
write_csv(es_all_df, file.path(out_dir, "kill_c4_2_event_studies_all_samples.csv"))

cat("--- C4a KEY HEADLINE COMPARISON ACROSS SAMPLES ---\n")
print(as.data.frame(es_all_df %>%
  filter(
    (spec == "DemFlip_AllEvents" & estimator == "lpdid_clean" & outcome %in% c("climate_irt", "RPS_binding", "EERS_target", "Polarization", "Dems", "log_ElecCO2")) |
    (spec == "RepFlip_Clean_vsNeverRep" & estimator == "sunab" & outcome %in% c("climate_irt", "RPS_binding", "EERS_target", "Polarization", "Dems", "Reps", "log_ElecCO2")) |
    (spec == "RepFlip_AllEvents" & estimator == "lpdid_clean" & outcome %in% c("climate_irt", "RPS_binding", "Polarization", "Dems"))
  ) %>%
  select(sample, spec, estimator, outcome, n_tr_states, pre_wald_p, k_0, k_5, k_5_p, att, att_p) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# 2B. Alternative FEs & Clustering (Discovery & Full Sample) on core C4a outcomes (fit ONCE per FE, evaluate 3 vcovs!)
extract_sunab_vcov <- function(fit, y, sample_lbl, spec_lbl, fe_str, n_tr_states, n_ctrl_states, vc_nm, vc) {
  s <- tryCatch(summary(fit, vcov = vc), error = function(e) NULL)
  if (is.null(s)) return(NULL)
  ct <- as.data.frame(coeftable(s)); ct$term <- rownames(ct)
  ct$k <- suppressWarnings(as.integer(gsub("^.*::(-?[0-9]+)$", "\\1", ct$term)))
  pw <- sunab_pre_wald(fit, c(-4, -3, -2), vcov_spec = vc)
  att_fit <- tryCatch(summary(fit, agg = "att", vcov = vc), error = function(e) NULL)
  att_est <- att_se <- att_p <- NA_real_
  if (!is.null(att_fit)) { ac <- coeftable(att_fit); if (nrow(ac) >= 1) { att_est <- ac[1,1]; att_se <- ac[1,2]; att_p <- ac[1,4] } }
  get_k <- function(kk, col = "Estimate") { r <- ct %>% filter(k == kk); if (nrow(r) == 1) r[[col]] else NA_real_ }
  tibble(
    sample = sample_lbl, spec = spec_lbl, estimator = "sunab", fe = fe_str, vcov = vc_nm,
    outcome = y, n_obs = nobs(fit), n_tr_states = n_tr_states, n_ctrl_states = n_ctrl_states,
    pre_wald_p = pw$p, pre_wald_df = pw$df,
    k_m4 = get_k(-4), k_m3 = get_k(-3), k_m2 = get_k(-2),
    k_0 = get_k(0), k_1 = get_k(1), k_2 = get_k(2), k_3 = get_k(3), k_4 = get_k(4), k_5 = get_k(5),
    k_5_se = get_k(5, "Std. Error"), k_5_p = get_k(5, "Pr(>|t|)"),
    att = att_est, att_se = att_se, att_p = att_p
  )
}

alt_fe_se_rows <- list()
core_c4a_y <- c("climate_irt", "RPS_binding", "EERS_target", "Polarization", "Dems", "Reps", "log_ElecCO2")
vc_list <- list(State = ~State, TwoWay_StateYear = ~State + Year, DK = vcov_DK(~Year))
for (sl in list(list(lbl = "Discovery_40x98_16", dat = s_disc), list(lbl = "Full_50x98_20", dat = s_full))) {
  d_no_ne <- sl$dat %>% filter(State != "NE")
  d_rep_clean <- d_no_ne %>% filter(is.na(ctrl_init) | ctrl_init != "UnifiedRep")
  for (y in core_c4a_y) {
    for (fe_s in c("State + Year", "State + CensusRegion^Year", "State + BEARegion^Year", "State[Year] + Year")) {
      # RepFlip_Clean sunab
      d1 <- d_rep_clean %>% mutate(y_val = .data[[y]], cohort = ifelse(is.na(clean_first_rep_yr), 10000L, as.integer(clean_first_rep_yr))) %>% filter(!is.na(y_val))
      f1 <- tryCatch(feols(as.formula(paste0("y_val ~ sunab(cohort, Year, ref.p = -1) | ", fe_s)), data = d1), error = function(e) NULL)
      if (!is.null(f1)) {
        for (vc_nm in names(vc_list)) {
          alt_fe_se_rows[[length(alt_fe_se_rows)+1]] <- extract_sunab_vcov(
            f1, y, sl$lbl, "RepFlip_Clean", fe_s,
            n_distinct(d1$State[d1$cohort < 10000L]), n_distinct(d1$State[d1$cohort == 10000L]), vc_nm, vc_list[[vc_nm]])
        }
      }
      # DemFlip_All sunab
      d2 <- d_no_ne %>% mutate(y_val = .data[[y]], cohort = ifelse(is.na(first_dem_yr), 10000L, as.integer(first_dem_yr))) %>% filter(!is.na(y_val))
      f2 <- tryCatch(feols(as.formula(paste0("y_val ~ sunab(cohort, Year, ref.p = -1) | ", fe_s)), data = d2), error = function(e) NULL)
      if (!is.null(f2)) {
        for (vc_nm in names(vc_list)) {
          alt_fe_se_rows[[length(alt_fe_se_rows)+1]] <- extract_sunab_vcov(
            f2, y, sl$lbl, "DemFlip_All", fe_s,
            n_distinct(d2$State[d2$cohort < 10000L]), n_distinct(d2$State[d2$cohort == 10000L]), vc_nm, vc_list[[vc_nm]])
        }
      }
    }
    # LP-DiD across FEs (State SE, plus TwoWay and DK on Year FE)
    for (fe_s in c("Year", "CensusRegion^Year", "BEARegion^Year")) {
      vcs_lp <- if (fe_s == "Year") names(vc_list) else c("State")
      for (vc_nm in vcs_lp) {
        r3 <- run_lpdid_exact(d_no_ne, y, "FlipToUnifiedDem", "UnifiedDem", sl$lbl, "DemFlip_LP", fe_str = fe_s, vcov_spec = vc_list[[vc_nm]])
        r4 <- run_lpdid_exact(d_no_ne, y, "FlipToUnifiedRep", "UnifiedRep", sl$lbl, "RepFlip_LP", fe_str = fe_s, vcov_spec = vc_list[[vc_nm]])
        if (!is.null(r3)) alt_fe_se_rows[[length(alt_fe_se_rows)+1]] <- r3 %>% mutate(vcov = vc_nm)
        if (!is.null(r4)) alt_fe_se_rows[[length(alt_fe_se_rows)+1]] <- r4 %>% mutate(vcov = vc_nm)
      }
    }
  }
}
alt_fe_se_df <- bind_rows(alt_fe_se_rows)
write_csv(alt_fe_se_df, file.path(out_dir, "kill_c4_2b_alt_fe_se_estimators.csv"))

# 2C. Drop 2011 REDMAP Wave + Placebo Timing (-4 yrs pre-treatment) + B=500 Permutation Test
cat("\n--- C4a DROP 2011 REDMAP WAVE & PLACEBO TIMING (-4 YRS) ---\n")
redmap_states_all <- unique(df_all$State[df_all$FlipToUnifiedRep == 1L & df_all$Year == 2011L])
cat("2011 REDMAP Rep-flip states (all 50):", paste(sort(redmap_states_all), collapse = ", "), "\n")

non2011_rows <- list()
for (sl in list(list(lbl = "Discovery_40x98_16", dat = s_disc), list(lbl = "Full_50x98_20", dat = s_full))) {
  d_no2011_st <- add_state_meta(sl$dat %>% filter(State != "NE", !(State %in% redmap_states_all)))
  d_no2011_clean <- d_no2011_st %>% filter(is.na(ctrl_init) | ctrl_init != "UnifiedRep")
  # Also drop only 2011 flip events (keep states that flipped in other years like MI 1999, NH 2001/2015, WI 2003)
  d_no2011_ev <- sl$dat %>% filter(State != "NE") %>%
    mutate(FlipToUnifiedRep_no11 = ifelse(Year == 2011L, 0L, FlipToUnifiedRep))
  for (y in c("Ideology", "Polarization", "Dems", "Reps", "climate_irt", "RPS_binding", "EERS_target", "Pol_MandateCount")) {
    non2011_rows[[length(non2011_rows)+1]] <- run_sunab_exact(d_no2011_clean, y, "clean_first_rep_yr", sl$lbl, "RepFlip_Clean_Drop2011States")
    non2011_rows[[length(non2011_rows)+1]] <- run_sunab_exact(d_no2011_st, y, "first_rep_yr", sl$lbl, "RepFlip_All_Drop2011States")
    non2011_rows[[length(non2011_rows)+1]] <- run_lpdid_exact(d_no2011_st, y, "FlipToUnifiedRep", "UnifiedRep", sl$lbl, "RepFlip_LP_Drop2011States")
    non2011_rows[[length(non2011_rows)+1]] <- run_lpdid_exact(d_no2011_ev, y, "FlipToUnifiedRep_no11", "UnifiedRep", sl$lbl, "RepFlip_LP_Drop2011Events")
  }
}

# Placebo Timing Test: shift flip years backward by 4 years, restricted strictly to pre-treatment years (Year < actual first flip)!
placebo_rows <- list()
for (sl in list(list(lbl = "Discovery_40x98_16", dat = s_disc), list(lbl = "Full_50x98_20", dat = s_full))) {
  # RepClean placebo (-4 yrs, strictly Year < clean_first_rep_yr)
  d_rep_plac <- sl$dat %>%
    filter(State != "NE", is.na(ctrl_init) | ctrl_init != "UnifiedRep") %>%
    filter(is.na(clean_first_rep_yr) | Year < clean_first_rep_yr) %>%
    mutate(plac_rep_yr = ifelse(!is.na(clean_first_rep_yr) & (clean_first_rep_yr - 4L) >= 2001L,
                                clean_first_rep_yr - 4L, NA_integer_))
  # DemAll placebo (-4 yrs, strictly Year < first_dem_yr)
  d_dem_plac <- sl$dat %>%
    filter(State != "NE") %>%
    filter(is.na(first_dem_yr) | Year < first_dem_yr) %>%
    mutate(plac_dem_yr = ifelse(!is.na(first_dem_yr) & (first_dem_yr - 4L) >= 2001L,
                                first_dem_yr - 4L, NA_integer_))
  for (y in c("Ideology", "Polarization", "Dems", "Reps", "climate_irt", "RPS_binding", "EERS_target")) {
    placebo_rows[[length(placebo_rows)+1]] <- run_sunab_exact(d_rep_plac, y, "plac_rep_yr", sl$lbl, "Placebo_m4yr_RepClean")
    placebo_rows[[length(placebo_rows)+1]] <- run_sunab_exact(d_dem_plac, y, "plac_dem_yr", sl$lbl, "Placebo_m4yr_DemAll")
  }
}

# B = 500 Block-Permutation Test (permute state-level treatment assignments across states!)
cat("--- RUNNING B=500 STATE-BLOCK PERMUTATION TESTS (C4a) ---\n")
perm_c4a <- function(dat, y, cohort_col, B = 500L, sample_lbl, spec_lbl) {
  d <- dat %>%
    mutate(y_val = .data[[y]],
           cohort = ifelse(is.na(.data[[cohort_col]]), 10000L, as.integer(.data[[cohort_col]]))) %>%
    filter(!is.na(y_val))
  fit0 <- feols(y_val ~ sunab(cohort, Year, ref.p = -1) | State + Year, data = d, vcov = ~State)
  att0 <- coeftable(summary(fit0, agg = "att"))[1, 1]
  st_coh <- d %>% distinct(State, cohort) %>% arrange(State)
  sts <- st_coh$State
  cohs <- st_coh$cohort
  perm_atts <- numeric(B)
  for (b in seq_len(B)) {
    p_map <- setNames(sample(cohs, replace = FALSE), sts)
    d$cohort_p <- p_map[d$State]
    fb <- tryCatch(feols(y_val ~ sunab(cohort_p, Year, ref.p = -1) | State + Year, data = d), error = function(e) NULL)
    perm_atts[b] <- if (!is.null(fb)) tryCatch(coeftable(summary(fb, agg = "att"))[1, 1], error = function(e) NA_real_) else NA_real_
  }
  perm_atts <- perm_atts[!is.na(perm_atts)]
  p_ri <- (1 + sum(abs(perm_atts) >= abs(att0))) / (1 + length(perm_atts))
  tibble(sample = sample_lbl, spec = spec_lbl, outcome = y, obs_est = att0,
         perm_mean = mean(perm_atts), perm_sd = sd(perm_atts),
         B_valid = length(perm_atts), ri_p_twosided = p_ri)
}

perm_lpdid_k5 <- function(dat, y, flip_col, state_col, B = 500L, sample_lbl, spec_lbl) {
  # Pre-compute dy at h=5 for every state-year
  d_base <- dat %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(dy5 = lead(.data[[y]], 5) - lag(.data[[y]], 1)) %>%
    ungroup()
  # Extract state-level treatment profiles (flip_col, state_col by Year)
  sts <- sort(unique(d_base$State))
  tr_mat <- d_base %>% select(State, Year, fl = all_of(flip_col), stv = all_of(state_col))
  get_est <- function(tr_df) {
    dd <- d_base %>% select(State, Year, dy5) %>%
      left_join(tr_df, by = c("State", "Year")) %>%
      arrange(State, Year) %>%
      group_by(State) %>%
      mutate(
        prev_in = lag(stv, 1),
        fl0 = replace_na(fl, 0L),
        any_fwd = (fl0 + replace_na(lead(fl0,1),0L) + replace_na(lead(fl0,2),0L) +
                   replace_na(lead(fl0,3),0L) + replace_na(lead(fl0,4),0L) + replace_na(lead(fl0,5),0L)) > 0L
      ) %>%
      ungroup() %>%
      filter(!is.na(dy5), !is.na(fl), fl == 1L | (fl == 0L & !is.na(prev_in) & prev_in == 0L & !any_fwd))
    if (nrow(dd) < 30L || sum(dd$fl == 1L) < 2L) return(NA_real_)
    fit <- tryCatch(feols(dy5 ~ fl | Year, data = dd), error = function(e) NULL)
    if (is.null(fit) || !("fl" %in% names(coef(fit)))) return(NA_real_)
    unname(coef(fit)["fl"])
  }
  est0 <- get_est(tr_mat)
  perm_ests <- numeric(B)
  for (b in seq_len(B)) {
    perm_st <- setNames(sample(sts, replace = FALSE), sts)
    tr_p <- tr_mat %>% mutate(State = perm_st[State])
    perm_ests[b] <- get_est(tr_p)
  }
  perm_ests <- perm_ests[!is.na(perm_ests)]
  p_ri <- (1 + sum(abs(perm_ests) >= abs(est0))) / (1 + length(perm_ests))
  tibble(sample = sample_lbl, spec = spec_lbl, outcome = y, obs_est = est0,
         perm_mean = mean(perm_ests), perm_sd = sd(perm_ests),
         B_valid = length(perm_ests), ri_p_twosided = p_ri)
}

d_full_no_ne <- s_full %>% filter(State != "NE")
d_full_rep_clean <- d_full_no_ne %>% filter(is.na(ctrl_init) | ctrl_init != "UnifiedRep")
d_disc_no_ne <- s_disc %>% filter(State != "NE")
d_disc_rep_clean <- d_disc_no_ne %>% filter(is.na(ctrl_init) | ctrl_init != "UnifiedRep")

perm_c4a_df <- bind_rows(
  perm_c4a(d_disc_rep_clean, "climate_irt",  "clean_first_rep_yr", 500L, "Discovery_40x98_16", "sunab_RepFlip_Clean"),
  perm_c4a(d_disc_rep_clean, "Polarization", "clean_first_rep_yr", 500L, "Discovery_40x98_16", "sunab_RepFlip_Clean"),
  perm_c4a(d_disc_rep_clean, "Dems",         "clean_first_rep_yr", 500L, "Discovery_40x98_16", "sunab_RepFlip_Clean"),
  perm_c4a(d_full_rep_clean, "climate_irt",  "clean_first_rep_yr", 500L, "Full_50x98_20",      "sunab_RepFlip_Clean"),
  perm_c4a(d_full_rep_clean, "Polarization", "clean_first_rep_yr", 500L, "Full_50x98_20",      "sunab_RepFlip_Clean"),
  perm_c4a(d_full_rep_clean, "Dems",         "clean_first_rep_yr", 500L, "Full_50x98_20",      "sunab_RepFlip_Clean"),
  perm_lpdid_k5(d_disc_no_ne, "climate_irt", "FlipToUnifiedDem", "UnifiedDem", 500L, "Discovery_40x98_16", "lpdid_DemFlip_k5"),
  perm_lpdid_k5(d_full_no_ne, "climate_irt", "FlipToUnifiedDem", "UnifiedDem", 500L, "Full_50x98_20",      "lpdid_DemFlip_k5")
)

non2011_plac_df <- bind_rows(non2011_rows, placebo_rows)
write_csv(non2011_plac_df, file.path(out_dir, "kill_c4_2c_non2011_placebo.csv"))
write_csv(perm_c4a_df,     file.path(out_dir, "kill_c4_2d_perm_c4a.csv"))

print(as.data.frame(non2011_plac_df %>%
  filter(outcome %in% c("climate_irt", "RPS_binding", "Polarization", "Dems", "Reps")) %>%
  select(sample, spec, estimator, outcome, n_tr_states, pre_wald_p, k_5, k_5_p, att, att_p) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

cat("\n--- B=500 PERMUTATION TEST RESULTS (C4a) ---\n")
print(as.data.frame(perm_c4a_df %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# MODULE 3: C4b HORIZON MISMATCH KILL TESTS (climate_irt State[Year] & RPS sunab)
# ==============================================================================
cat("\n==============================================================================\n")
cat("MODULE 3: C4b HORIZON MISMATCH KILL TESTS (OUTLIERS, DETRENDING, RPS SUNAB)\n")
cat("==============================================================================\n")

# 3A. climate_irt leads/lags across ALL SAMPLES & FEs & SEs & OUTLIER DROPS
c4b_samples <- list(
  list(lbl = "Discovery_40x98_16",  dat = s_disc),
  list(lbl = "HoldoutA_10x98_16",   dat = s_holdA16),
  list(lbl = "HoldoutA_10x98_20",   dat = s_holdA20),
  list(lbl = "HoldoutB_40x17_20",   dat = s_holdB40),
  list(lbl = "HoldoutB_50x17_20",   dat = s_holdB50),
  list(lbl = "DiscStates_40x98_20", dat = s_disc20),
  list(lbl = "Full_50x98_20",       dat = s_full),
  # Outlier drops on Discovery & Full Sample!
  list(lbl = "Disc_Drop_VT",              dat = s_disc %>% filter(State != "VT")),
  list(lbl = "Disc_Drop_ID",              dat = s_disc %>% filter(State != "ID")),
  list(lbl = "Disc_Drop_VT_ID",           dat = s_disc %>% filter(!(State %in% c("VT", "ID")))),
  list(lbl = "Disc_Drop_VT_ID_RI_HI_DE",  dat = s_disc %>% filter(!(State %in% c("VT", "ID", "RI", "HI", "DE")))),
  list(lbl = "Disc_Drop_VT_ID_ME_CA",     dat = s_disc %>% filter(!(State %in% c("VT", "ID", "ME", "CA")))),
  list(lbl = "Full_Drop_VT",              dat = s_full %>% filter(State != "VT")),
  list(lbl = "Full_Drop_ID",              dat = s_full %>% filter(State != "ID")),
  list(lbl = "Full_Drop_VT_ID",           dat = s_full %>% filter(!(State %in% c("VT", "ID")))),
  list(lbl = "Full_Drop_VT_ID_RI_HI_DE",  dat = s_full %>% filter(!(State %in% c("VT", "ID", "RI", "HI", "DE")))),
  list(lbl = "Full_Drop_VT_ID_ME_CA",     dat = s_full %>% filter(!(State %in% c("VT", "ID", "ME", "CA")))),
  list(lbl = "Full_Drop_TinyFossil7",     dat = s_full %>% filter(!(State %in% c("VT", "ID", "RI", "HI", "DE", "WA", "OR"))))
)

c4b_fe_specs <- c("State + Year", "State + CensusRegion^Year", "State + BEARegion^Year", "State[Year] + Year")
c4b_outcomes <- c("log_ElecCO2", "log_ElecCI", "log_Gen_pc", "log_EPC",
                  "Elec_CO2_pc", "Elec_CarbonIntensity_t_per_MWh", "Gen_WindSolar_Share")
c4b_terms    <- c("irt_lead2", "irt_lead1", "irt_lag0", "irt_lag1", "irt_lag2", "irt_lag3", "irt_lag4")

c4b_rows <- list()
for (sl in c4b_samples) {
  is_short <- grepl("HoldoutB", sl$lbl)
  fe_use <- if (is_short) c("State + Year", "State + CensusRegion^Year") else c4b_fe_specs
  terms_use <- if (is_short) c("irt_lag0", "irt_lag1", "irt_lag2", "irt_lag3") else c4b_terms
  for (y in c4b_outcomes) {
    for (fe_s in fe_use) {
      for (xv in terms_use) {
        d_sub <- sl$dat %>% filter(!is.na(.data[[y]]), !is.na(.data[[xv]]))
        if (nrow(d_sub) < 40L) next
        fit <- tryCatch(feols(as.formula(paste0(y, " ~ ", xv, " | ", fe_s)), data = d_sub, vcov = ~State), error = function(e) NULL)
        if (is.null(fit)) next
        ct <- coeftable(fit)
        # Also get two-way and DK SEs for key lags on Discovery and Full
        p_tw <- p_dk <- NA_real_
        if (sl$lbl %in% c("Discovery_40x98_16", "Full_50x98_20", "Disc_Drop_VT_ID", "Full_Drop_VT_ID") &&
            xv %in% c("irt_lag2", "irt_lag3") && y %in% c("log_ElecCO2", "log_ElecCI", "log_EPC")) {
          p_tw <- tryCatch(coeftable(fit, vcov = ~State + Year)[1, 4], error = function(e) NA_real_)
          p_dk <- tryCatch(coeftable(fit, vcov = vcov_DK(~Year))[1, 4], error = function(e) NA_real_)
        }
        c4b_rows[[length(c4b_rows)+1]] <- tibble(
          sample = sl$lbl, outcome = y, fe = fe_s, term = xv, n_obs = nobs(fit),
          est = ct[1, 1], se = ct[1, 2], p_state = ct[1, 4], p_twoway = p_tw, p_dk = p_dk
        )
      }
    }
  }
}
c4b_df <- bind_rows(c4b_rows)
write_csv(c4b_df, file.path(out_dir, "kill_c4_3_horizon_climate_irt.csv"))

cat("--- C4b KILL TEST 1: climate_irt lag2 & lag3 -> log_ElecCO2 & log_ElecCI (State[Year]+Year) ---\n")
print(as.data.frame(c4b_df %>%
  filter(fe == "State[Year] + Year", term %in% c("irt_lead1", "irt_lag2", "irt_lag3"),
         outcome %in% c("log_ElecCO2", "log_ElecCI", "Elec_CarbonIntensity_t_per_MWh")) %>%
  select(sample, outcome, term, est, se, p_state, p_twoway, p_dk) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 3A-extra: JOINT Distributed-Lag Model & First-Difference & Long-Difference & Quadratic Trends & B=500 Perm
cat("\n--- C4b KILL TEST 2: JOINT DISTRIBUTED LAG, FIRST DIFF, LONG DIFF, QUADRATIC TRENDS ---\n")
nickell_rows <- list()
for (sl in list(
  list(lbl = "Discovery_40x98_16", dat = s_disc),
  list(lbl = "Disc_Drop_VT_ID",    dat = s_disc %>% filter(!(State %in% c("VT", "ID")))),
  list(lbl = "Full_50x98_20",      dat = s_full),
  list(lbl = "Full_Drop_VT_ID",    dat = s_full %>% filter(!(State %in% c("VT", "ID"))))
)) {
  for (y in c("log_ElecCO2", "log_ElecCI", "Elec_CarbonIntensity_t_per_MWh")) {
    # Joint distributed lag: lead2 + lead1 + lag0 + lag1 + lag2 + lag3
    for (fe_s in c("State + Year", "State[Year] + Year", "State[Year] + State[I(Year^2)] + Year")) {
      fit_j <- tryCatch(feols(as.formula(paste0(y, " ~ irt_lead2 + irt_lead1 + irt_lag0 + irt_lag1 + irt_lag2 + irt_lag3 | ", fe_s)),
                              data = sl$dat, vcov = ~State), error = function(e) NULL)
      if (!is.null(fit_j)) {
        ct <- as.data.frame(coeftable(fit_j)); ct$term <- rownames(ct)
        nickell_rows[[length(nickell_rows)+1]] <- ct %>%
          transmute(sample = sl$lbl, model = paste0("JointDL_", fe_s), outcome = y, term,
                    est = Estimate, se = `Std. Error`, pval = `Pr(>|t|)`, n_obs = nobs(fit_j))
      }
    }
    # Single-lag Quadratic trend check for irt_lag3
    fit_q3 <- tryCatch(feols(as.formula(paste0(y, " ~ irt_lag3 | State[Year] + State[I(Year^2)] + Year")),
                             data = sl$dat, vcov = ~State), error = function(e) NULL)
    if (!is.null(fit_q3)) {
      ct <- coeftable(fit_q3)
      nickell_rows[[length(nickell_rows)+1]] <- tibble(
        sample = sl$lbl, model = "SingleLag_QuadTrends", outcome = y, term = "irt_lag3",
        est = ct[1,1], se = ct[1,2], pval = ct[1,4], n_obs = nobs(fit_q3)
      )
    }
  }
  # First Differences (no Nickell trend distortion!) & Long Differences (5-yr and 10-yr)
  for (pair in list(
    list(y = "d_log_ElecCO2", fml = "d_log_ElecCO2 ~ d_irt_lag0 + d_irt_lag1 + d_irt_lag2 + d_irt_lag3 | Year", mod = "FD_DistributedLag"),
    list(y = "d_log_ElecCI",  fml = "d_log_ElecCI  ~ d_irt_lag0 + d_irt_lag1 + d_irt_lag2 + d_irt_lag3 | Year", mod = "FD_DistributedLag"),
    list(y = "d5_log_ElecCO2", fml = "d5_log_ElecCO2 ~ d5_irt | Year", mod = "LD_5yr"),
    list(y = "d5_log_ElecCI",  fml = "d5_log_ElecCI  ~ d5_irt | Year", mod = "LD_5yr"),
    list(y = "d10_log_ElecCO2", fml = "d10_log_ElecCO2 ~ d10_irt | Year", mod = "LD_10yr"),
    list(y = "d10_log_ElecCI",  fml = "d10_log_ElecCI  ~ d10_irt | Year", mod = "LD_10yr")
  )) {
    fit <- tryCatch(feols(as.formula(pair$fml), data = sl$dat, vcov = ~State), error = function(e) NULL)
    if (!is.null(fit)) {
      ct <- as.data.frame(coeftable(fit)); ct$term <- rownames(ct)
      nickell_rows[[length(nickell_rows)+1]] <- ct %>%
        transmute(sample = sl$lbl, model = pair$mod, outcome = pair$y, term,
                  est = Estimate, se = `Std. Error`, pval = `Pr(>|t|)`, n_obs = nobs(fit))
    }
  }
}
nickell_df <- bind_rows(nickell_rows)
write_csv(nickell_df, file.path(out_dir, "kill_c4_3c_outlier_nickell_audit.csv"))

print(as.data.frame(nickell_df %>%
  filter(model %in% c("JointDL_State[Year] + Year", "SingleLag_QuadTrends", "FD_DistributedLag", "LD_5yr", "LD_10yr"),
         outcome %in% c("log_ElecCO2", "log_ElecCI", "d_log_ElecCO2", "d_log_ElecCI", "d5_log_ElecCI", "d10_log_ElecCI")) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# Also run B=500 state-block permutation test on C4b climate_irt_lag3 under State[Year] + Year!
perm_c4b_trends <- function(dat, y, xcol, B = 500L, sample_lbl) {
  d <- dat %>% select(State, Year, y = all_of(y), x = all_of(xcol)) %>% filter(!is.na(y), !is.na(x))
  # Residualize y on State[Year] + Year ONCE, then permute x across states and residualize x on State[Year] + Year?
  # Even cleaner & exact: fit feols(y ~ x_p | State[Year] + Year) inside loop (fast in fixest!)
  f0 <- feols(y ~ x | State[Year] + Year, data = d, vcov = ~State)
  b0 <- unname(coef(f0)[1]); t0 <- unname(coeftable(f0)[1, 3])
  sts <- sort(unique(d$State))
  x_df <- d %>% select(State, Year, x)
  y_df <- d %>% select(State, Year, y)
  perm_b <- numeric(B)
  for (b in seq_len(B)) {
    pm <- setNames(sample(sts, replace = FALSE), sts)
    xp <- x_df %>% mutate(State = pm[State])
    dd <- inner_join(y_df, xp, by = c("State", "Year"))
    fb <- tryCatch(feols(y ~ x | State[Year] + Year, data = dd), error = function(e) NULL)
    perm_b[b] <- if (!is.null(fb)) unname(coef(fb)[1]) else NA_real_
  }
  perm_b <- perm_b[!is.na(perm_b)]
  tibble(sample = sample_lbl, outcome = y, term = xcol, obs_est = b0, obs_t = t0,
         perm_mean = mean(perm_b), perm_sd = sd(perm_b), B_valid = length(perm_b),
         ri_p_twosided = (1 + sum(abs(perm_b) >= abs(b0))) / (1 + length(perm_b)))
}
perm_c4b_df <- bind_rows(
  perm_c4b_trends(s_disc, "log_ElecCO2", "irt_lag3", 500L, "Discovery_40x98_16"),
  perm_c4b_trends(s_disc %>% filter(!(State %in% c("VT", "ID"))), "log_ElecCO2", "irt_lag3", 500L, "Disc_Drop_VT_ID"),
  perm_c4b_trends(s_full, "log_ElecCO2", "irt_lag3", 500L, "Full_50x98_20"),
  perm_c4b_trends(s_full %>% filter(!(State %in% c("VT", "ID"))), "log_ElecCO2", "irt_lag3", 500L, "Full_Drop_VT_ID"),
  perm_c4b_trends(s_full, "log_ElecCI",  "irt_lag3", 500L, "Full_50x98_20"),
  perm_c4b_trends(s_full %>% filter(!(State %in% c("VT", "ID"))), "log_ElecCI",  "irt_lag3", 500L, "Full_Drop_VT_ID")
)
write_csv(perm_c4b_df, file.path(out_dir, "kill_c4_3e_perm_c4b_trends.csv"))
cat("\n--- B=500 STATE-BLOCK PERMUTATION TEST ON C4b State[Year] + Year ---\n")
print(as.data.frame(perm_c4b_df %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 3B. RPS sunab Long-Horizon Event Study (k = -4..+10) KILL TESTS!
cat("\n--- C4b KILL TEST 3: RPS SUNAB EVENT STUDY ACROSS SAMPLES, FEs, OUTLIERS, REF PERIODS, & STACKED DiD ---\n")

run_rps_sunab_kill <- function(dat, sample_lbl, fe_str = "State + Year", ref_p = -1L,
                               vcov_spec = ~State, vcov_lbl = "State") {
  yr_min <- min(dat$Year)
  rps_init <- dat %>% filter(Year == yr_min, !is.na(RPS_binding), RPS_binding > 0) %>% pull(State)
  d_rps <- dat %>%
    filter(!(State %in% rps_init)) %>%
    group_by(State) %>%
    mutate(rps_adopt = ifelse(any(RPS_binding > 0, na.rm = TRUE), min(Year[RPS_binding > 0], na.rm = TRUE), NA_integer_)) %>%
    ungroup() %>%
    mutate(rps_cohort = ifelse(is.na(rps_adopt), 10000L, as.integer(rps_adopt)))

  n_adopt <- n_distinct(d_rps$State[d_rps$rps_cohort < 10000L])
  n_never <- n_distinct(d_rps$State[d_rps$rps_cohort == 10000L])
  if (n_adopt < 2L || n_never < 1L) return(NULL)

  # Cohort counts at k = 0, 5, 8, 10
  rel_cnt <- d_rps %>% filter(rps_cohort < 10000L) %>% mutate(k = Year - rps_cohort) %>%
    count(k)
  get_cnt <- function(kk) { r <- rel_cnt %>% filter(k == kk); if (nrow(r) == 1) r$n else 0L }

  outcomes_rps <- c("RPS_binding", "log_ElecCO2", "log_ElecCI", "Elec_CarbonIntensity_t_per_MWh",
                    "log_Gen_pc", "log_EPC", "Gen_WindSolar_Share", "Gen_AllRenew_Share", "Gen_Coal_Share", "Gen_Gas_Share")

  map_dfr(outcomes_rps, function(y) {
    fit <- tryCatch(feols(as.formula(paste0(y, " ~ sunab(rps_cohort, Year, ref.p = ", ref_p, ") | ", fe_str)),
                          data = d_rps, vcov = vcov_spec), error = function(e) NULL)
    if (is.null(fit)) return(NULL)
    ct <- as.data.frame(coeftable(fit))
    ct$term <- rownames(ct)
    ct$k <- suppressWarnings(as.integer(gsub("^.*::(-?[0-9]+)$", "\\1", ct$term)))
    pre_ks <- setdiff(c(-4, -3, -2, -1), ref_p)
    pw <- sunab_pre_wald(fit, pre_ks)
    att_fit <- tryCatch(summary(fit, agg = "att"), error = function(e) NULL)
    ac <- if (!is.null(att_fit)) coeftable(att_fit) else matrix(NA_real_, 1, 4)
    get_k <- function(kk, col = "Estimate") { r <- ct %>% filter(k == kk); if (nrow(r) == 1) r[[col]] else NA_real_ }
    # Mean of k=5..10
    k510 <- ct %>% filter(k >= 5, k <= 10)
    k510_mean <- if (nrow(k510) > 0) mean(k510$Estimate, na.rm = TRUE) else NA_real_
    tibble(
      sample = sample_lbl, fe = fe_str, ref_p = ref_p, vcov = vcov_lbl, outcome = y,
      n_obs = nobs(fit), n_adopt = n_adopt, n_never = n_never,
      n_k0 = get_cnt(0), n_k5 = get_cnt(5), n_k8 = get_cnt(8), n_k10 = get_cnt(10),
      pre_wald_p = pw$p,
      k_m4 = get_k(-4), k_m3 = get_k(-3), k_m2 = get_k(-2), k_m2_p = get_k(-2, "Pr(>|t|)"),
      k_0 = get_k(0), k_2 = get_k(2), k_4 = get_k(4),
      k_5 = get_k(5), k_6 = get_k(6), k_8 = get_k(8), k_10 = get_k(10), k_10_p = get_k(10, "Pr(>|t|)"),
      k5_10_avg = k510_mean,
      att = ac[1, 1], att_se = ac[1, 2], att_p = ac[1, 4]
    )
  })
}

rps_rows <- bind_rows(
  # Core samples
  run_rps_sunab_kill(s_disc,    "Discovery_40x98_16", "State + Year", -1L),
  run_rps_sunab_kill(s_disc,    "Discovery_40x98_16", "State + CensusRegion^Year", -1L),
  run_rps_sunab_kill(s_disc,    "Discovery_40x98_16", "State + BEARegion^Year", -1L),
  run_rps_sunab_kill(s_disc,    "Discovery_40x98_16", "State[Year] + Year", -1L),
  # Ref period sensitivity (remove k=-2 blip artifact!)
  run_rps_sunab_kill(s_disc,    "Discovery_40x98_16", "State + Year", -2L),
  run_rps_sunab_kill(s_disc,    "Discovery_40x98_16", "State + Year", -3L),
  # Holdout A (98-20) & DiscStates (98-20) & Full Sample (50x98-20)
  run_rps_sunab_kill(s_holdA20, "HoldoutA_10x98_20",  "State + Year", -1L),
  run_rps_sunab_kill(s_disc20,  "DiscStates_40x98_20", "State + Year", -1L),
  run_rps_sunab_kill(s_disc20,  "DiscStates_40x98_20", "State + CensusRegion^Year", -1L),
  run_rps_sunab_kill(s_full,    "Full_50x98_20",      "State + Year", -1L),
  run_rps_sunab_kill(s_full,    "Full_50x98_20",      "State + CensusRegion^Year", -1L),
  run_rps_sunab_kill(s_full,    "Full_50x98_20",      "State + BEARegion^Year", -1L),
  run_rps_sunab_kill(s_full,    "Full_50x98_20",      "State[Year] + Year", -1L),
  run_rps_sunab_kill(s_full,    "Full_50x98_20",      "State + Year", -2L),
  run_rps_sunab_kill(s_full,    "Full_50x98_20",      "State + Year", -1L, ~State + Year, "TwoWay_StateYear"),
  run_rps_sunab_kill(s_full,    "Full_50x98_20",      "State + Year", -1L, vcov_DK(~Year), "DK"),
  # Outlier drops (Discovery & Full Sample)
  run_rps_sunab_kill(s_disc %>% filter(State != "VT"), "Disc_Drop_VT", "State + Year", -1L),
  run_rps_sunab_kill(s_disc %>% filter(!(State %in% c("VT", "ID"))), "Disc_Drop_VT_ID", "State + Year", -1L),
  run_rps_sunab_kill(s_disc %>% filter(!(State %in% c("VT", "ID", "ME", "CA"))), "Disc_Drop_VT_ID_ME_CA", "State + Year", -1L),
  run_rps_sunab_kill(s_disc %>% filter(!(State %in% c("VT", "ID", "ME", "CA"))), "Disc_Drop_VT_ID_ME_CA", "State + CensusRegion^Year", -1L),
  run_rps_sunab_kill(s_full %>% filter(State != "VT"), "Full_Drop_VT", "State + Year", -1L),
  run_rps_sunab_kill(s_full %>% filter(!(State %in% c("VT", "ID"))), "Full_Drop_VT_ID", "State + Year", -1L),
  run_rps_sunab_kill(s_full %>% filter(!(State %in% c("VT", "ID", "ME", "CA"))), "Full_Drop_VT_ID_ME_CA", "State + Year", -1L),
  run_rps_sunab_kill(s_full %>% filter(!(State %in% c("VT", "ID", "ME", "CA"))), "Full_Drop_VT_ID_ME_CA", "State + CensusRegion^Year", -1L),
  run_rps_sunab_kill(s_full %>% filter(!(State %in% c("VT", "ID", "RI", "HI", "DE"))), "Full_Drop_VT_ID_RI_HI_DE", "State + Year", -1L),
  run_rps_sunab_kill(s_full %>% filter(!(State %in% c("VT", "ID", "ME", "CA", "OH", "WI", "NY"))), "Full_Drop_7Key", "State + Year", -1L)
)
write_csv(rps_rows, file.path(out_dir, "kill_c4_3b_horizon_rps_sunab.csv"))

print(as.data.frame(rps_rows %>%
  filter(outcome %in% c("log_ElecCO2", "log_ElecCI", "Elec_CarbonIntensity_t_per_MWh", "Gen_WindSolar_Share", "Gen_Gas_Share")) %>%
  select(sample, fe, ref_p, vcov, outcome, n_k0, n_k5, n_k10, pre_wald_p, k_m2, k_5, k_10, k_10_p, att, att_p) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# Diagnose WHICH state drives k = -2 blip in RPS sunab AND run Balanced-Window Stacked DiD for RPS!
cat("\n--- RPS BALANCED STACKED DiD (k = -3..+8) TO ELIMINATE COHORT COMPOSITION SHIFT ---\n")
rps_stacked_rows <- list()
for (sl in list(
  list(lbl = "Discovery_40x98_16", dat = s_disc),
  list(lbl = "Full_50x98_20",      dat = s_full),
  list(lbl = "Full_Drop_VT_ID_ME_CA", dat = s_full %>% filter(!(State %in% c("VT", "ID", "ME", "CA"))))
)) {
  yr_min <- min(sl$dat$Year)
  rps_init <- sl$dat %>% filter(Year == yr_min, !is.na(RPS_binding), RPS_binding > 0) %>% pull(State)
  d_rps <- sl$dat %>%
    filter(!(State %in% rps_init)) %>%
    group_by(State) %>%
    mutate(rps_adopt = ifelse(any(RPS_binding > 0, na.rm = TRUE), min(Year[RPS_binding > 0], na.rm = TRUE), NA_integer_)) %>%
    ungroup()
  for (y in c("log_ElecCO2", "log_ElecCI", "Elec_CarbonIntensity_t_per_MWh", "Gen_WindSolar_Share", "Gen_Coal_Share", "Gen_Gas_Share")) {
    # Require cohorts observed for full [-3, +8] window (so 2001 <= g <= max_yr - 8)
    max_g <- max(d_rps$Year) - 8L
    d_bal <- d_rps %>% mutate(g_bal = ifelse(!is.na(rps_adopt) & rps_adopt >= 2001L & rps_adopt <= max_g, rps_adopt, NA_integer_))
    # Keep never-adopters + clean-window adopters
    d_bal_clean <- d_bal %>% filter(is.na(rps_adopt) | !is.na(g_bal))
    rps_stacked_rows[[length(rps_stacked_rows)+1]] <- run_stacked_did(d_bal_clean, y, "g_bal", sl$lbl, "RPS_BalancedStack_m3_p8", win_pre = -3L, win_post = 8L, fe_type = "StateYear")
    rps_stacked_rows[[length(rps_stacked_rows)+1]] <- run_stacked_did(d_bal_clean, y, "g_bal", sl$lbl, "RPS_BalancedStack_m3_p8_RegYr", win_pre = -3L, win_post = 8L, fe_type = "RegionYear")
  }
}
rps_stacked_df <- bind_rows(rps_stacked_rows)
write_csv(rps_stacked_df, file.path(out_dir, "kill_c4_3d_rps_stacked_balanced.csv"))
print(as.data.frame(rps_stacked_df %>%
  select(sample, spec, outcome, n_tr_states, n_ctrl_states, pre_wald_p, k_m2, k_0, k_5, att, att_se, att_p) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# ==============================================================================
# MODULE 4: C4c OLS vs POISSON PPML SIGN FLIP + MANDATES vs INCENTIVES
# ==============================================================================
cat("\n==============================================================================\n")
cat("MODULE 4: C4c OLS vs POISSON PPML SIGN FLIP (ALL SAMPLES, FEs, SEs, OUTCOMES)\n")
cat("==============================================================================\n")

ppml_samples <- list(
  list(lbl = "Discovery_40x98_16",  dat = s_disc),
  list(lbl = "HoldoutA_10x98_16",   dat = s_holdA16),
  list(lbl = "HoldoutA_10x98_20",   dat = s_holdA20),
  list(lbl = "HoldoutB_40x17_20",   dat = s_holdB40),
  list(lbl = "HoldoutB_50x17_20",   dat = s_holdB50),
  list(lbl = "DiscStates_40x98_20", dat = s_disc20),
  list(lbl = "Full_50x98_20",       dat = s_full),
  list(lbl = "Full_50x98_18",       dat = df_all %>% filter(Year <= 2018L))
)

ppml_outcomes <- c("Pol_MandateCount_Bal", "Pol_MandateCount_Bal5", "Pol_MandateCount",
                   "Pol_IncentiveEffCount_Bal", "Pol_CleanBinaryCount_Balanced")
ppml_ivs <- c("Ideology_lag1", "UnifiedDem_lag1", "UnifiedRep_lag1")

ppml_rows <- list()
for (sl in ppml_samples) {
  is_short <- grepl("HoldoutB", sl$lbl)
  fe_use <- if (is_short) c("State + Year", "State + CensusRegion^Year") else c("State + Year", "State + CensusRegion^Year", "State + BEARegion^Year", "State[Year] + Year")
  for (y in ppml_outcomes) {
    if (all(is.na(sl$dat[[y]]))) next
    # Identify states with baseline > 0 (first 4 years of sample)
    yr_min <- min(sl$dat$Year)
    st_pos0 <- sl$dat %>% filter(Year <= (yr_min + 3L)) %>% group_by(State) %>%
      summarise(m0 = mean(.data[[y]], na.rm = TRUE), .groups = "drop") %>% filter(!is.na(m0), m0 > 0) %>% pull(State)
    for (iv in ppml_ivs) {
      # Run across all FEs for Ideology_lag1 & UnifiedDem_lag1; State+Year for UnifiedRep_lag1
      fes_here <- if (iv == "Ideology_lag1" && y %in% c("Pol_MandateCount_Bal", "Pol_MandateCount_Bal5", "Pol_MandateCount", "Pol_IncentiveEffCount_Bal")) fe_use else c("State + Year")
      for (fe_s in fes_here) {
        d_sub <- sl$dat %>% filter(!is.na(.data[[y]]), !is.na(.data[[iv]]))
        if (nrow(d_sub) < 30L) next
        m_ols  <- tryCatch(feols(as.formula(paste0(y, " ~ ", iv, " | ", fe_s)), data = d_sub, vcov = ~State), error = function(e) NULL)
        m_ppml <- tryCatch(fepois(as.formula(paste0(y, " ~ ", iv, " | ", fe_s)), data = d_sub, vcov = ~State), error = function(e) NULL)
        m_log1 <- tryCatch(feols(as.formula(paste0("log(", y, " + 1) ~ ", iv, " | ", fe_s)), data = d_sub, vcov = ~State), error = function(e) NULL)
        for (pair in list(list("OLS", m_ols), list("PPML", m_ppml), list("log_Y_plus_1", m_log1))) {
          if (is.null(pair[[2]])) next
          ct <- coeftable(pair[[2]])
          if (nrow(ct) < 1L) next
          p_tw <- p_dk <- NA_real_
          if (sl$lbl %in% c("Discovery_40x98_16", "Full_50x98_20", "Full_50x98_18") && fe_s == "State + Year") {
            p_tw <- tryCatch(coeftable(pair[[2]], vcov = ~State + Year)[1, 4], error = function(e) NA_real_)
            p_dk <- tryCatch(coeftable(pair[[2]], vcov = vcov_DK(~Year))[1, 4], error = function(e) NA_real_)
          }
          ppml_rows[[length(ppml_rows)+1]] <- tibble(
            sample = sl$lbl, subset = "AllStates", outcome = y, iv = iv, fe = fe_s, estimator = pair[[1]],
            n_obs = nobs(pair[[2]]), n_states_kept = n_distinct(d_sub$State) - ifelse(pair[[1]] == "PPML" && !is.null(pair[[2]]$obs_selection$obsRemoved), 0L, 0L),
            est = ct[1, 1], se = ct[1, 2], p_state = ct[1, 4], p_twoway = p_tw, p_dk = p_dk
          )
        }
        # Also run Baseline > 0 subset on State + Year for Ideology_lag1
        if (fe_s == "State + Year" && iv == "Ideology_lag1" && length(st_pos0) >= 6L) {
          d_pos <- d_sub %>% filter(State %in% st_pos0)
          m_o2 <- tryCatch(feols(as.formula(paste0(y, " ~ ", iv, " | State + Year")), data = d_pos, vcov = ~State), error = function(e) NULL)
          m_p2 <- tryCatch(fepois(as.formula(paste0(y, " ~ ", iv, " | State + Year")), data = d_pos, vcov = ~State), error = function(e) NULL)
          for (pair in list(list("OLS", m_o2), list("PPML", m_p2))) {
            if (is.null(pair[[2]])) next
            ct <- coeftable(pair[[2]])
            ppml_rows[[length(ppml_rows)+1]] <- tibble(
              sample = sl$lbl, subset = paste0("BasePos_N", length(st_pos0)), outcome = y, iv = iv, fe = fe_s, estimator = pair[[1]],
              n_obs = nobs(pair[[2]]), n_states_kept = length(st_pos0),
              est = ct[1, 1], se = ct[1, 2], p_state = ct[1, 4], p_twoway = NA_real_, p_dk = NA_real_
            )
          }
        }
      }
    }
  }
}
ppml_df <- bind_rows(ppml_rows)
write_csv(ppml_df, file.path(out_dir, "kill_c4_4_ppml_sign_flip.csv"))

print(as.data.frame(ppml_df %>%
  filter(fe == "State + Year", iv == "Ideology_lag1", subset == "AllStates",
         outcome %in% c("Pol_MandateCount_Bal", "Pol_MandateCount_Bal5", "Pol_MandateCount", "Pol_IncentiveEffCount_Bal")) %>%
  select(sample, outcome, estimator, n_obs, est, se, p_state, p_twoway, p_dk) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# MODULE 5: FULL 50-STATE LOSO & SENSEMAKR ON ALL CORE SPECS (FULL SAMPLE 50x98-20)
# ==============================================================================
cat("\n==============================================================================\n")
cat("MODULE 5: 50-STATE LOSO & SENSEMAKR ROBUSTNESS ON FULL SAMPLE (50x98-20)\n")
cat("==============================================================================\n")

all_50 <- sort(unique(s_full$State))
loso_rows <- list()

for (drop_st in all_50) {
  d_l <- s_full %>% filter(State != drop_st)
  d_l_none <- d_l %>% filter(State != "NE")
  d_l_repclean <- d_l_none %>% filter(is.na(ctrl_init) | ctrl_init != "UnifiedRep")

  # 1. C4a: RepFlip_Clean sunab -> climate_irt ATT
  r1 <- run_sunab_exact(d_l_repclean, "climate_irt", "clean_first_rep_yr", "LOSO", "C4a_RepClean_climate_irt")
  # 2. C4a: RepFlip_Clean sunab -> Polarization ATT
  r2 <- run_sunab_exact(d_l_repclean, "Polarization", "clean_first_rep_yr", "LOSO", "C4a_RepClean_Polarization")
  # 3. C4a: RepFlip_Clean sunab -> Dems ATT
  r3 <- run_sunab_exact(d_l_repclean, "Dems", "clean_first_rep_yr", "LOSO", "C4a_RepClean_Dems")
  # 4. C4a: DemFlip LP-DiD -> climate_irt k=5
  r4 <- run_lpdid_exact(d_l_none, "climate_irt", "FlipToUnifiedDem", "UnifiedDem", "LOSO", "C4a_DemLP_climate_irt_k5")

  # 5. C4b: climate_irt lag3 -> log_ElecCO2 (State[Year] + Year)
  f5 <- feols(log_ElecCO2 ~ irt_lag3 | State[Year] + Year, data = d_l, vcov = ~State)
  # 6. C4b: climate_irt lag3 -> log_ElecCI (State[Year] + Year)
  f6 <- feols(log_ElecCI  ~ irt_lag3 | State[Year] + Year, data = d_l, vcov = ~State)

  # 7. C4b: RPS sunab -> log_ElecCI ATT (State + Year) & Region x Year
  rps_init_l <- d_l %>% filter(Year == 1998L, !is.na(RPS_binding), RPS_binding > 0) %>% pull(State)
  d_rps_l <- d_l %>% filter(!(State %in% rps_init_l)) %>%
    mutate(rps_cohort = ifelse(is.na(rps_adopt_yr), 10000L, as.integer(rps_adopt_yr)))
  f7 <- tryCatch(feols(log_ElecCI ~ sunab(rps_cohort, Year, ref.p = -1) | State + Year, data = d_rps_l, vcov = ~State), error = function(e) NULL)
  f8 <- tryCatch(feols(log_ElecCI ~ sunab(rps_cohort, Year, ref.p = -1) | State + CensusRegion^Year, data = d_rps_l, vcov = ~State), error = function(e) NULL)
  a7 <- if (!is.null(f7)) coeftable(summary(f7, agg = "att"))[1, c(1, 2, 4)] else c(NA, NA, NA)
  a8 <- if (!is.null(f8)) coeftable(summary(f8, agg = "att"))[1, c(1, 2, 4)] else c(NA, NA, NA)

  # 8. C4c: OLS vs PPML on Pol_MandateCount_Bal5 ~ Ideology_lag1
  f9  <- feols(Pol_MandateCount_Bal5 ~ Ideology_lag1 | State + Year, data = d_l, vcov = ~State)
  f10 <- fepois(Pol_MandateCount_Bal5 ~ Ideology_lag1 | State + Year, data = d_l, vcov = ~State)

  loso_rows[[length(loso_rows)+1]] <- tibble(
    dropped_state = drop_st,
    spec = c("C4a_RepClean_climate_irt_ATT", "C4a_RepClean_Polarization_ATT", "C4a_RepClean_Dems_ATT",
             "C4a_DemLP_climate_irt_k5", "C4b_irt_lag3_logElecCO2_Trends", "C4b_irt_lag3_logElecCI_Trends",
             "C4b_RPS_sunab_logElecCI_SY_ATT", "C4b_RPS_sunab_logElecCI_RY_ATT",
             "C4c_MandBal5_OLS_Ideo", "C4c_MandBal5_PPML_Ideo"),
    est = c(r1$att, r2$att, r3$att, r4$k_5,
            coeftable(f5)[1,1], coeftable(f6)[1,1], a7[1], a8[1],
            coeftable(f9)[1,1], coeftable(f10)[1,1]),
    se  = c(r1$att_se, r2$att_se, r3$att_se, r4$k_5_se,
            coeftable(f5)[1,2], coeftable(f6)[1,2], a7[2], a8[2],
            coeftable(f9)[1,2], coeftable(f10)[1,2]),
    pval = c(r1$att_p, r2$att_p, r3$att_p, r4$k_5_p,
             coeftable(f5)[1,4], coeftable(f6)[1,4], a7[3], a8[3],
             coeftable(f9)[1,4], coeftable(f10)[1,4])
  )
}
loso_df <- bind_rows(loso_rows)
write_csv(loso_df, file.path(out_dir, "kill_c4_5_loso_50states.csv"))

loso_summ <- loso_df %>%
  group_by(spec) %>%
  summarise(
    min_est = min(est, na.rm = TRUE), max_est = max(est, na.rm = TRUE),
    max_p   = max(pval, na.rm = TRUE), min_p = min(pval, na.rm = TRUE),
    worst_state = dropped_state[which.max(pval)],
    best_state  = dropped_state[which.min(pval)],
    pct_sig05   = mean(pval < 0.05, na.rm = TRUE) * 100,
    sign_flips  = sum(sign(est) != sign(median(est, na.rm = TRUE)), na.rm = TRUE),
    .groups = "drop"
  )
write_csv(loso_summ, file.path(out_dir, "kill_c4_5_loso_summary.csv"))
cat("--- 50-STATE LOSO SUMMARY (FULL SAMPLE 50x98-20) ---\n")
print(as.data.frame(loso_summ %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# SENSEMAKR (RV_q, RV_qa, partial R2) on surviving/core specs (Full Sample 50x98-20)
# Using lm() with exact State + Year FEs (or State*Year trends) and economic covariates so sensemakr computes exact RV_q and RV_qa!
run_sense <- function(dat, fml_str, tr_var, lbl, bench_vars = NULL) {
  fit <- lm(as.formula(fml_str), data = dat)
  sm <- tryCatch(
    sensemakr(model = fit, treatment = tr_var, benchmark_covariates = bench_vars, q = 1, alpha = 0.05),
    error = function(e) sensemakr(model = fit, treatment = tr_var, q = 1, alpha = 0.05)
  )
  ss <- sm$sensitivity_stats
  tibble(
    spec = lbl, treatment = tr_var,
    est = ss$estimate, se = ss$se, t_stat = ss$t_statistic,
    r2yd_x = ss$r2yd.x, rv_q = ss$rv_q, rv_qa = ss$rv_qa
  )
}

# Build clean static DiD datasets for C4a sensemakr
d_sm_rep <- s_full %>%
  filter(State != "NE", is.na(ctrl_init) | ctrl_init != "UnifiedRep") %>%
  mutate(PostRepFlip = as.integer(!is.na(clean_first_rep_yr) & Year >= clean_first_rep_yr))

d_sm_dem <- s_full %>%
  filter(State != "NE") %>%
  mutate(PostDemFlip = as.integer(!is.na(first_dem_yr) & Year >= first_dem_yr))

# Build clean RPS post>=5 indicator for C4b RPS sensemakr
rps_init_50 <- s_full %>% filter(Year == 1998L, !is.na(RPS_binding), RPS_binding > 0) %>% pull(State)
d_sm_rps <- s_full %>%
  filter(!(State %in% rps_init_50)) %>%
  mutate(PostRPS_k5plus = as.integer(!is.na(rps_adopt_yr) & (Year - rps_adopt_yr) >= 5L))

sense_df <- bind_rows(
  run_sense(d_sm_rep %>% filter(!is.na(climate_irt), !is.na(log_RGDPpc)),
            "climate_irt ~ PostRepFlip + log_RGDPpc + factor(State) + factor(Year)",
            "PostRepFlip", "C4a_RepClean_climate_irt_Full", "log_RGDPpc"),
  run_sense(d_sm_rep %>% filter(!is.na(Polarization), !is.na(log_RGDPpc)),
            "Polarization ~ PostRepFlip + log_RGDPpc + factor(State) + factor(Year)",
            "PostRepFlip", "C4a_RepClean_Polarization_Full", "log_RGDPpc"),
  run_sense(d_sm_rep %>% filter(!is.na(Dems), !is.na(log_RGDPpc)),
            "Dems ~ PostRepFlip + log_RGDPpc + factor(State) + factor(Year)",
            "PostRepFlip", "C4a_RepClean_Dems_Full", "log_RGDPpc"),
  run_sense(d_sm_dem %>% filter(!is.na(climate_irt), !is.na(log_RGDPpc)),
            "climate_irt ~ PostDemFlip + log_RGDPpc + factor(State) + factor(Year)",
            "PostDemFlip", "C4a_DemAll_climate_irt_Full", "log_RGDPpc"),
  run_sense(s_full %>% filter(!is.na(log_ElecCO2), !is.na(irt_lag3), !is.na(log_RGDPpc)),
            "log_ElecCO2 ~ irt_lag3 + log_RGDPpc + factor(State)*Year + factor(Year)",
            "irt_lag3", "C4b_irt_lag3_logElecCO2_Trends_Full", "log_RGDPpc"),
  run_sense(s_full %>% filter(!(State %in% c("VT", "ID")), !is.na(log_ElecCO2), !is.na(irt_lag3), !is.na(log_RGDPpc)),
            "log_ElecCO2 ~ irt_lag3 + log_RGDPpc + factor(State)*Year + factor(Year)",
            "irt_lag3", "C4b_irt_lag3_logElecCO2_Trends_NoVTID", "log_RGDPpc"),
  run_sense(s_full %>% filter(!is.na(log_ElecCI), !is.na(irt_lag3), !is.na(log_RGDPpc)),
            "log_ElecCI ~ irt_lag3 + log_RGDPpc + factor(State)*Year + factor(Year)",
            "irt_lag3", "C4b_irt_lag3_logElecCI_Trends_Full", "log_RGDPpc"),
  run_sense(d_sm_rps %>% filter(!is.na(log_ElecCI), !is.na(log_RGDPpc)),
            "log_ElecCI ~ PostRPS_k5plus + log_RGDPpc + factor(State) + factor(Year)",
            "PostRPS_k5plus", "C4b_RPS_k5plus_logElecCI_Full", "log_RGDPpc"),
  run_sense(s_full %>% filter(!is.na(Pol_MandateCount_Bal5), !is.na(Ideology_lag1), !is.na(log_RGDPpc)),
            "Pol_MandateCount_Bal5 ~ Ideology_lag1 + log_RGDPpc + factor(State) + factor(Year)",
            "Ideology_lag1", "C4c_MandBal5_OLS_Ideo_Full", "log_RGDPpc")
)
write_csv(sense_df, file.path(out_dir, "kill_c4_5b_sensemakr.csv"))
cat("\n--- SENSEMAKR SENSITIVITY STATS (RV_q & RV_qa) ---\n")
print(as.data.frame(sense_df %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

cat("\n==============================================================================\n")
cat("ALL C4 KILL TESTS COMPLETED. CSVs saved to awh/outputs/kill_c4_*.csv\n")
cat("==============================================================================\n")
