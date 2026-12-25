#!/usr/bin/env Rscript
# Wave-2 Hunter 7: Distributive Energy Prices, Weather Shocks, Coal-Gas Spread & Gas Tax Pass-Through
# STRICT HOLDOUT RULE: in_discovery == TRUE ONLY (40 states, 1998-2016, N=760).
# ZERO access to holdout_state == TRUE or Year >= 2017.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
})

options(scipen = 999, width = 160)

# ==============================================================================
# 0. LOAD & STRICTLY FILTER TO DISCOVERY SAMPLE
# ==============================================================================
raw_panel <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds")
stopifnot("in_discovery" %in% names(raw_panel))
disc <- raw_panel %>% filter(in_discovery == TRUE)
rm(raw_panel)
gc(verbose = FALSE)

# Hard assertions against holdout leakage
stopifnot(
  nrow(disc) == 760,
  n_distinct(disc$State) == 40,
  min(disc$Year) == 1998,
  max(disc$Year) == 2016,
  !any(disc$holdout_state == TRUE, na.rm = TRUE),
  !any(disc$Year >= 2017, na.rm = TRUE)
)

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/outputs"

# Construct baseline & cleaned derived variables STRICTLY within discovery (1998-2016)
base_1998 <- disc %>%
  filter(Year == 1998) %>%
  select(
    State,
    Base_Mfg_Share = GDP_Manufacturing_Share,
    Base_EmpMfg_Share = Emp_Manufacturing_Share,
    Base_ElecResInd = log_Elec_ResInd_Ratio
  )

disc <- disc %>%
  left_join(base_1998, by = "State") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    # Clean log prices & ratios
    log_Price_Elec_Res = log(Price_Elec_Res),
    log_Price_Elec_Com = log(Price_Elec_Com),
    log_Price_Elec_Ind = log(Price_Elec_Ind),
    log_Price_Gas_Res  = log(Price_Gas_Res),
    log_Price_Gas_Ind  = ifelse(Price_Gas_Ind > 0, log(Price_Gas_Ind), NA_real_),
    log_Gas_ResInd_Ratio_clean = ifelse(Price_Gas_Ind > 0 & Price_Gas_Res > 0,
                                        log(Price_Gas_Res) - log(Price_Gas_Ind), NA_real_),
    # Clean coal-to-gas price ratio (removes ND 1998-2000 zero-coded Price_Gas_Elec)
    Gas_Coal_PriceRatio_clean = ifelse(!is.na(Price_Gas_Elec) & Price_Gas_Elec > 0 &
                                       !is.na(Price_Coal_Elec) & Price_Coal_Elec > 0,
                                       Price_Gas_Elec / Price_Coal_Elec, NA_real_),
    log_Gas_Coal_PriceRatio = log(Gas_Coal_PriceRatio_clean),
    Gas_Coal_PriceRatio_lag1 = lag(Gas_Coal_PriceRatio_clean, 1),
    log_Gas_Coal_PriceRatio_lag1 = lag(log_Gas_Coal_PriceRatio, 1),
    # Motor gas & gas tax
    log_Price_MotorGas = log(Price_MotorGas),
    Price_MotorGas_real = Price_MotorGas / StateGDPDeflator,
    Price_MotorGas_gal_nom = Price_MotorGas * 0.124,
    Price_MotorGas_gal_real = (Price_MotorGas / StateGDPDeflator) * 0.124,
    GasTax_nom_approx = GasTax * StateGDPDeflator,
    log_MotorGas_pc = log(MotorGas_pc_MMBtu),
    GasTax_lag1 = lag(GasTax, 1),
    GasTax_lead1 = lead(GasTax, 1),
    GasTax_lead2 = lead(GasTax, 2),
    # Policy binary / ordinal indicators & within-discovery lags/leads
    RPS_any = as.integer(!is.na(RPS_binding) & RPS_binding > 0),
    decoupling_any = as.integer(!is.na(w4_electric_decoupling_21) & w4_electric_decoupling_21 > 0),
    RPS_binding_lag1 = lag(RPS_binding, 1),
    RPS_any_lag1 = lag(RPS_any, 1),
    EERS_target_lag1 = lag(EERS_target, 1),
    w4_electric_decoupling_21_lag1 = lag(w4_electric_decoupling_21, 1),
    decoupling_any_lag1 = lag(decoupling_any, 1),
    netmeter_yearadopted_21_lag1 = lag(netmeter_yearadopted_21, 1),
    environment_ghg_cap_21_lag1 = lag(environment_ghg_cap_21, 1),
    environment_publicbenefit_funds_21_lag1 = lag(environment_publicbenefit_funds_21, 1),
    Pol_MandateCount_lag1 = lag(Pol_MandateCount, 1),
    Pol_IncentiveEffCount_lag1 = lag(Pol_IncentiveEffCount, 1),
    UtilityDereg_lag1 = lag(UtilityDereg, 1),
    # Strict within-discovery leads (Year == 2016 is NA -> ZERO 2017 leakage!)
    climate_irt_lead1 = lead(climate_irt, 1),
    climate_irt_lead2 = lead(climate_irt, 2),
    RPS_binding_lead1 = lead(RPS_binding, 1),
    RPS_binding_lead2 = lead(RPS_binding, 2),
    RPS_any_lead1 = lead(RPS_any, 1),
    RPS_any_lead2 = lead(RPS_any, 2),
    EERS_target_lead1 = lead(EERS_target, 1),
    EERS_target_lead2 = lead(EERS_target, 2),
    w4_electric_decoupling_21_lead1 = lead(w4_electric_decoupling_21, 1),
    w4_electric_decoupling_21_lead2 = lead(w4_electric_decoupling_21, 2),
    decoupling_any_lead1 = lead(decoupling_any, 1),
    decoupling_any_lead2 = lead(decoupling_any, 2),
    netmeter_yearadopted_21_lead1 = lead(netmeter_yearadopted_21, 1),
    netmeter_yearadopted_21_lead2 = lead(netmeter_yearadopted_21, 2),
    environment_ghg_cap_21_lead1 = lead(environment_ghg_cap_21, 1),
    environment_ghg_cap_21_lead2 = lead(environment_ghg_cap_21, 2),
    environment_publicbenefit_funds_21_lead1 = lead(environment_publicbenefit_funds_21, 1),
    environment_publicbenefit_funds_21_lead2 = lead(environment_publicbenefit_funds_21, 2),
    UtilityDereg_lead1 = lead(UtilityDereg, 1),
    UtilityDereg_lead2 = lead(UtilityDereg, 2),
    Pol_MandateCount_lead1 = lead(Pol_MandateCount, 1),
    Pol_MandateCount_lead2 = lead(Pol_MandateCount, 2),
    Pol_IncentiveEffCount_lead1 = lead(Pol_IncentiveEffCount, 1),
    Pol_IncentiveEffCount_lead2 = lead(Pol_IncentiveEffCount, 2),
    Ideology_lead1 = lead(Ideology, 1),
    Ideology_lead2 = lead(Ideology, 2),
    UnifiedRep_lead1 = lead(UnifiedRep, 1),
    UnifiedRep_lead2 = lead(UnifiedRep, 2),
    UnifiedDem_lead1 = lead(UnifiedDem, 1),
    UnifiedDem_lead2 = lead(UnifiedDem, 2),
    Polarization_lead1 = lead(Polarization, 1),
    Polarization_lead2 = lead(Polarization, 2),
    # Mass opinion first differences
    d_mass_cult = mass_cult_con_est - lag(mass_cult_con_est, 1),
    d_mass_econ = mass_econ_con_est - lag(mass_econ_con_est, 1),
    # Weather winsorized & leads
    CDD_z_win5 = pmin(CDD_z, 5),
    CDD_z_lead1 = lead(CDD_z, 1),
    HDD_z_lead1 = lead(HDD_z, 1),
    # Energy logs
    log_Solar_Res_pc = log(Solar_Res_pc_MMBtu + 0.001),
    log_Elec_Res_pc = log(Elec_Res_pc_MMBtu),
    log_Elec_CO2_Coal_pc = log(Elec_CO2_Coal_pc + 0.1)
  ) %>%
  ungroup() %>%
  mutate(
    Base_Mfg_Share_c = Base_Mfg_Share - mean(Base_Mfg_Share, na.rm = TRUE),
    Base_Ideology_c  = Base_Ideology - mean(Base_Ideology, na.rm = TRUE),
    Base_CoalGen_c   = Base_CoalGen_Share - mean(Base_CoalGen_Share, na.rm = TRUE)
  )

# ==============================================================================
# HELPER FUNCTIONS: ROBUSTNESS & FRAGILITY BATTERY
# ==============================================================================
safe_extract <- function(mod, term) {
  if (is.null(mod)) return(c(b = NA_real_, se = NA_real_, p = NA_real_, n = NA_real_))
  ct <- tryCatch(coeftable(mod), error = function(e) NULL)
  if (is.null(ct) || !(term %in% rownames(ct))) return(c(b = NA_real_, se = NA_real_, p = NA_real_, n = nobs(mod)))
  c(b = ct[term, 1], se = ct[term, 2], p = ct[term, 4], n = nobs(mod))
}

run_single_battery <- function(df, y, x, x_lead1 = NULL, x_lead2 = NULL, do_loso = TRUE) {
  f_base <- as.formula(sprintf("%s ~ %s | State + Year", y, x))
  f_reg  <- as.formula(sprintf("%s ~ %s | State + CensusRegion^Year", y, x))
  f_trnd <- as.formula(sprintf("%s ~ %s | State[Year] + Year", y, x))

  m_base <- tryCatch(feols(f_base, data = df, vcov = ~State, notes = FALSE), error = function(e) NULL)
  m_reg  <- tryCatch(feols(f_reg,  data = df, vcov = ~State, notes = FALSE), error = function(e) NULL)
  m_trnd <- tryCatch(feols(f_trnd, data = df, vcov = ~State, notes = FALSE), error = function(e) NULL)

  r_base <- safe_extract(m_base, x)
  r_reg  <- safe_extract(m_reg,  x)
  r_trnd <- safe_extract(m_trnd, x)

  r_l1 <- c(b = NA_real_, se = NA_real_, p = NA_real_, n = NA_real_)
  r_l2 <- c(b = NA_real_, se = NA_real_, p = NA_real_, n = NA_real_)
  if (!is.null(x_lead1) && x_lead1 %in% names(df)) {
    m_l1 <- tryCatch(feols(as.formula(sprintf("%s ~ %s | State + Year", y, x_lead1)),
                           data = df, vcov = ~State, notes = FALSE), error = function(e) NULL)
    r_l1 <- safe_extract(m_l1, x_lead1)
  }
  if (!is.null(x_lead2) && x_lead2 %in% names(df)) {
    m_l2 <- tryCatch(feols(as.formula(sprintf("%s ~ %s | State + Year", y, x_lead2)),
                           data = df, vcov = ~State, notes = FALSE), error = function(e) NULL)
    r_l2 <- safe_extract(m_l2, x_lead2)
  }

  # LOSO across states in sample
  loso_min_b <- NA_real_; loso_max_b <- NA_real_; loso_max_p <- NA_real_
  loso_sign_flips <- NA_integer_; loso_worst_st <- NA_character_
  if (do_loso && !is.na(r_base["p"]) && (r_base["p"] < 0.15 || (!is.na(r_reg["p"]) && r_reg["p"] < 0.15))) {
    sts <- unique(df$State)
    lb <- numeric(length(sts)); lp <- numeric(length(sts))
    for (i in seq_along(sts)) {
      mi <- tryCatch(feols(f_base, data = df %>% filter(State != sts[i]), vcov = ~State, notes = FALSE),
                     error = function(e) NULL)
      ri <- safe_extract(mi, x)
      lb[i] <- ri["b"]; lp[i] <- ri["p"]
    }
    loso_min_b <- min(lb, na.rm = TRUE)
    loso_max_b <- max(lb, na.rm = TRUE)
    loso_max_p <- max(lp, na.rm = TRUE)
    loso_sign_flips <- sum(sign(lb) != sign(r_base["b"]), na.rm = TRUE)
    loso_worst_st <- sts[which.max(lp)]
  }

  tibble(
    outcome = y, treatment = x, n_base = r_base["n"],
    b_base = r_base["b"], se_base = r_base["se"], p_base = r_base["p"],
    b_reg  = r_reg["b"],  se_reg  = r_reg["se"],  p_reg  = r_reg["p"],
    b_trnd = r_trnd["b"], se_trnd = r_trnd["se"], p_trnd = r_trnd["p"],
    b_lead1 = r_l1["b"],  p_lead1 = r_l1["p"],
    b_lead2 = r_l2["b"],  p_lead2 = r_l2["p"],
    loso_min_b = loso_min_b, loso_max_b = loso_max_b, loso_max_p = loso_max_p,
    loso_sign_flips = loso_sign_flips, loso_worst_st = loso_worst_st
  )
}

run_interaction_battery <- function(df, y, x, z, extra_rhs = NULL, do_loso = TRUE) {
  rhs <- sprintf("%s * %s", x, z)
  if (!is.null(extra_rhs)) rhs <- paste(rhs, "+", extra_rhs)
  f_base <- as.formula(sprintf("%s ~ %s | State + Year", y, rhs))
  f_reg  <- as.formula(sprintf("%s ~ %s | State + CensusRegion^Year", y, rhs))
  f_trnd <- as.formula(sprintf("%s ~ %s | State[Year] + Year", y, rhs))

  m_base <- tryCatch(feols(f_base, data = df, vcov = ~State, notes = FALSE), error = function(e) NULL)
  m_reg  <- tryCatch(feols(f_reg,  data = df, vcov = ~State, notes = FALSE), error = function(e) NULL)
  m_trnd <- tryCatch(feols(f_trnd, data = df, vcov = ~State, notes = FALSE), error = function(e) NULL)

  # Identify interaction term name
  get_int <- function(m) {
    if (is.null(m)) return(c(b = NA_real_, se = NA_real_, p = NA_real_, n = NA_real_))
    ct <- tryCatch(coeftable(m), error = function(e) NULL)
    if (is.null(ct)) return(c(b = NA_real_, se = NA_real_, p = NA_real_, n = NA_real_))
    idx <- which(rownames(ct) %in% c(paste0(x, ":", z), paste0(z, ":", x)))
    if (length(idx) == 0) return(c(b = NA_real_, se = NA_real_, p = NA_real_, n = nobs(m)))
    c(b = ct[idx[1], 1], se = ct[idx[1], 2], p = ct[idx[1], 4], n = nobs(m))
  }

  rb <- get_int(m_base); rr <- get_int(m_reg); rt <- get_int(m_trnd)
  mb <- safe_extract(m_base, x)

  loso_min_b <- NA_real_; loso_max_b <- NA_real_; loso_max_p <- NA_real_; loso_worst_st <- NA_character_
  if (do_loso && !is.na(rb["p"]) && (rb["p"] < 0.15 || (!is.na(rr["p"]) && rr["p"] < 0.15))) {
    sts <- unique(df$State)
    lb <- numeric(length(sts)); lp <- numeric(length(sts))
    for (i in seq_along(sts)) {
      mi <- tryCatch(feols(f_base, data = df %>% filter(State != sts[i]), vcov = ~State, notes = FALSE),
                     error = function(e) NULL)
      ri <- get_int(mi)
      lb[i] <- ri["b"]; lp[i] <- ri["p"]
    }
    loso_min_b <- min(lb, na.rm = TRUE)
    loso_max_b <- max(lb, na.rm = TRUE)
    loso_max_p <- max(lp, na.rm = TRUE)
    loso_worst_st <- sts[which.max(lp)]
  }

  tibble(
    outcome = y, treatment = x, moderator = z, extra = ifelse(is.null(extra_rhs), "", extra_rhs),
    n_base = rb["n"],
    b_main_base = mb["b"], p_main_base = mb["p"],
    b_int_base = rb["b"], se_int_base = rb["se"], p_int_base = rb["p"],
    b_int_reg  = rr["b"], se_int_reg  = rr["se"], p_int_reg  = rr["p"],
    b_int_trnd = rt["b"], se_int_trnd = rt["se"], p_int_trnd = rt["p"],
    loso_min_b = loso_min_b, loso_max_b = loso_max_b, loso_max_p = loso_max_p,
    loso_worst_st = loso_worst_st
  )
}

# ==============================================================================
# TRACK 1: DISTRIBUTIVE COST-SHIFTING IN ELECTRICITY & NATURAL GAS RATES
# ==============================================================================
cat("\n====================================================================\n")
cat("TRACK 1: DISTRIBUTIVE COST-SHIFTING IN ELECTRICITY & GAS RATES\n")
cat("====================================================================\n")

t1_outcomes <- c("log_Elec_ResInd_Ratio", "log_Price_Elec_Res", "log_Price_Elec_Com",
                 "log_Price_Elec_Ind", "log_Gas_ResInd_Ratio_clean",
                 "log_Price_Gas_Res", "log_Price_Gas_Ind")

t1_specs <- tribble(
  ~x, ~l1, ~l2,
  "climate_irt_lag1",                        "climate_irt_lead1",                        "climate_irt_lead2",
  "RPS_binding_lag1",                        "RPS_binding_lead1",                        "RPS_binding_lead2",
  "RPS_any_lag1",                            "RPS_any_lead1",                            "RPS_any_lead2",
  "EERS_target_lag1",                        "EERS_target_lead1",                        "EERS_target_lead2",
  "w4_electric_decoupling_21_lag1",          "w4_electric_decoupling_21_lead1",          "w4_electric_decoupling_21_lead2",
  "decoupling_any_lag1",                     "decoupling_any_lead1",                     "decoupling_any_lead2",
  "netmeter_yearadopted_21_lag1",            "netmeter_yearadopted_21_lead1",            "netmeter_yearadopted_21_lead2",
  "environment_ghg_cap_21_lag1",             "environment_ghg_cap_21_lead1",             "environment_ghg_cap_21_lead2",
  "environment_publicbenefit_funds_21_lag1", "environment_publicbenefit_funds_21_lead1", "environment_publicbenefit_funds_21_lead2",
  "UtilityDereg",                            "UtilityDereg_lead1",                       "UtilityDereg_lead2",
  "UtilityDereg_lag1",                       "UtilityDereg_lead1",                       "UtilityDereg_lead2",
  "Pol_MandateCount_lag1",                   "Pol_MandateCount_lead1",                   "Pol_MandateCount_lead2",
  "Pol_IncentiveEffCount_lag1",              "Pol_IncentiveEffCount_lead1",              "Pol_IncentiveEffCount_lead2",
  "Ideology_lag1",                           "Ideology_lead1",                           "Ideology_lead2",
  "UnifiedRep_lag1",                         "UnifiedRep_lead1",                         "UnifiedRep_lead2",
  "UnifiedDem_lag1",                         "UnifiedDem_lead1",                         "UnifiedDem_lead2",
  "Polarization_lag1",                       "Polarization_lead1",                       "Polarization_lead2"
)

t1_main <- list()
k <- 1
for (y in t1_outcomes) {
  for (i in seq_len(nrow(t1_specs))) {
    t1_main[[k]] <- run_single_battery(disc, y, t1_specs$x[i], t1_specs$l1[i], t1_specs$l2[i])
    k <- k + 1
  }
}
t1_main_df <- bind_rows(t1_main)
write_csv(t1_main_df, file.path(out_dir, "hunt7_t1_cost_shifting_main.csv"))

cat("\n--- Track 1 Main Hits (p_base < 0.10 OR p_reg < 0.10) ---\n")
t1_hits <- t1_main_df %>%
  filter(p_base < 0.10 | p_reg < 0.10) %>%
  arrange(outcome, p_base)
print(as.data.frame(t1_hits %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# Track 1 Interactions with EverDeregulated & Base_Mfg_Share
t1_int_x <- c("climate_irt_lag1", "RPS_binding_lag1", "RPS_any_lag1", "EERS_target_lag1",
              "w4_electric_decoupling_21_lag1", "netmeter_yearadopted_21_lag1",
              "environment_publicbenefit_funds_21_lag1", "Ideology_lag1", "UnifiedRep_lag1", "UnifiedDem_lag1")
t1_int_y <- c("log_Elec_ResInd_Ratio", "log_Price_Elec_Res", "log_Price_Elec_Ind", "log_Gas_ResInd_Ratio_clean")
t1_int_z <- c("EverDeregulated", "Base_Mfg_Share_c")

t1_ints <- list()
k <- 1
for (y in t1_int_y) {
  for (x in t1_int_x) {
    for (z in t1_int_z) {
      t1_ints[[k]] <- run_interaction_battery(disc, y, x, z)
      k <- k + 1
    }
  }
}
t1_ints_df <- bind_rows(t1_ints)
write_csv(t1_ints_df, file.path(out_dir, "hunt7_t1_cost_shifting_interactions.csv"))

cat("\n--- Track 1 Interaction Hits (p_int_base < 0.10 OR p_int_reg < 0.10) ---\n")
print(as.data.frame(t1_ints_df %>%
      filter(p_int_base < 0.10 | p_int_reg < 0.10) %>%
      arrange(outcome, p_int_base) %>%
      mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# TRACK 2: EXOGENOUS WEATHER / HEATWAVE SHOCKS (CDD_z, HDD_z)
# ==============================================================================
cat("\n====================================================================\n")
cat("TRACK 2: EXOGENOUS WEATHER / HEATWAVE SHOCKS\n")
cat("====================================================================\n")

t2_outcomes <- c("mass_cult_con_est", "mass_econ_con_est", "d_mass_cult", "d_mass_econ",
                 "climate_irt", "d_climate_irt", "Pol_MandateCount", "RPS_binding",
                 "climate_action_plan_21", "w_ghg_targets_21",
                 "Solar_Res_pc_MMBtu", "log_Solar_Res_pc", "Elec_Res_pc_MMBtu", "log_Elec_Res_pc")
t2_xs <- c("CDD_z", "HDD_z", "CDD_z_lag1", "HDD_z_lag1", "CDD_z_3yr", "HDD_z_3yr")

t2_main <- list()
k <- 1
for (smp_name in c("All40", "NoAK39")) {
  df_s <- if (smp_name == "All40") disc else disc %>% filter(State != "AK")
  for (y in t2_outcomes) {
    for (x in t2_xs) {
      l1 <- if (grepl("^CDD", x)) "CDD_z_lead1" else "HDD_z_lead1"
      res <- run_single_battery(df_s, y, x, x_lead1 = l1, x_lead2 = NULL) %>%
        mutate(sample = smp_name, .before = 1)
      t2_main[[k]] <- res
      k <- k + 1
    }
  }
}
t2_main_df <- bind_rows(t2_main)
write_csv(t2_main_df, file.path(out_dir, "hunt7_t2_weather_main.csv"))

cat("\n--- Track 2 Main Hits (NoAK39, p_base < 0.10 OR p_reg < 0.10) ---\n")
print(as.data.frame(t2_main_df %>%
      filter(sample == "NoAK39", p_base < 0.10 | p_reg < 0.10) %>%
      arrange(outcome, p_base) %>%
      mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# Track 2 Partisan Filtering Interactions (All40 & NoAK39)
t2_int_y <- c("climate_irt", "d_climate_irt", "Pol_MandateCount", "RPS_binding",
              "climate_action_plan_21", "w_ghg_targets_21",
              "mass_cult_con_est", "mass_econ_con_est", "d_mass_cult", "d_mass_econ",
              "Solar_Res_pc_MMBtu", "log_Solar_Res_pc")
t2_int_x <- c("CDD_z", "CDD_z_lag1", "CDD_z_3yr", "HDD_z", "HDD_z_3yr")
t2_int_z <- c("Base_Ideology_c", "UnifiedRep_lag1", "UnifiedDem_lag1")

t2_ints <- list()
k <- 1
for (smp_name in c("All40", "NoAK39")) {
  df_s <- if (smp_name == "All40") disc else disc %>% filter(State != "AK")
  for (y in t2_int_y) {
    for (x in t2_int_x) {
      for (z in t2_int_z) {
        t2_ints[[k]] <- run_interaction_battery(df_s, y, x, z) %>%
          mutate(sample = smp_name, .before = 1)
        k <- k + 1
      }
    }
  }
}
t2_ints_df <- bind_rows(t2_ints)
write_csv(t2_ints_df, file.path(out_dir, "hunt7_t2_weather_interactions.csv"))

cat("\n--- Track 2 Partisan Filtering Hits (NoAK39, p_int_base < 0.05 OR p_int_reg < 0.05) ---\n")
print(as.data.frame(t2_ints_df %>%
      filter(sample == "NoAK39", p_int_base < 0.05 | p_int_reg < 0.05) %>%
      arrange(outcome, p_int_base) %>%
      mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# TRACK 3: COAL-TO-GAS PRICE SPREAD & POLITICAL ECONOMY OF COAL RETIREMENT
# ==============================================================================
cat("\n====================================================================\n")
cat("TRACK 3: COAL-TO-GAS PRICE SPREAD & POLITICAL ECONOMY OF COAL\n")
cat("====================================================================\n")

disc_coal20 <- disc %>% filter(Base_CoalGen_Share >= 20)
cat("Coal-exposed discovery sample (Base_CoalGen_Share >= 20):",
    n_distinct(disc_coal20$State), "states,", nrow(disc_coal20), "state-years\n")

t3_outcomes <- c("Gen_Coal_Share", "Elec_CO2_Coal_pc", "Gen_Gas_Share", "Elec_CarbonIntensity_t_per_MWh")
t3_xs <- c("Gas_Coal_PriceRatio_clean", "log_Gas_Coal_PriceRatio",
           "Gas_Coal_PriceRatio_lag1", "log_Gas_Coal_PriceRatio_lag1")

t3_main <- list()
k <- 1
for (smp_name in c("AllValid", "Coal20")) {
  df_s <- if (smp_name == "AllValid") disc else disc_coal20
  for (y in t3_outcomes) {
    for (x in t3_xs) {
      t3_main[[k]] <- run_single_battery(df_s, y, x, do_loso = TRUE) %>%
        mutate(sample = smp_name, .before = 1)
      k <- k + 1
    }
  }
}
t3_main_df <- bind_rows(t3_main)
write_csv(t3_main_df, file.path(out_dir, "hunt7_t3_coal_gas_main.csv"))

cat("\n--- Track 3 Main Price-Spread Effects ---\n")
print(as.data.frame(t3_main_df %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# Track 3 Horse-race: Gas_Coal_PriceRatio vs Climate Policy vs Partisanship
cat("\n--- Track 3 Horse-Race (TWFE: State + Year, and State + CensusRegion^Year) ---\n")
hr_list <- list()
k <- 1
for (smp_name in c("AllValid", "Coal20")) {
  df_s <- if (smp_name == "AllValid") disc else disc_coal20
  for (y in c("Gen_Coal_Share", "Elec_CO2_Coal_pc", "Gen_Gas_Share")) {
    for (fe_spec in c("State + Year", "State + CensusRegion^Year")) {
      m <- feols(as.formula(sprintf("%s ~ log_Gas_Coal_PriceRatio + climate_irt_lag1 + RPS_binding_lag1 + Ideology_lag1 + UnifiedRep_lag1 | %s", y, fe_spec)),
                 data = df_s, vcov = ~State, notes = FALSE)
      ct <- coeftable(m)
      hr_list[[k]] <- tibble(
        sample = smp_name, outcome = y, fe = fe_spec, n = nobs(m),
        wr2 = as.numeric(fitstat(m, "wr2")[[1]]),
        term = rownames(ct), b = ct[, 1], se = ct[, 2], p = ct[, 4]
      )
      k <- k + 1
    }
  }
}
hr_df <- bind_rows(hr_list)
write_csv(hr_df, file.path(out_dir, "hunt7_t3_horserace.csv"))
print(as.data.frame(hr_df %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# Track 3 Interactions: Deregulation, Partisanship, RPS, Climate IRT (with & without Base_CoalGen control!)
t3_mods <- c("EverDeregulated", "UtilityDereg", "Base_Ideology_c", "Ideology_lag1",
             "UnifiedRep_lag1", "RPS_binding_lag1", "climate_irt_lag1")
t3_ints <- list()
k <- 1
for (smp_name in c("AllValid", "Coal20")) {
  df_s <- if (smp_name == "AllValid") disc else disc_coal20
  for (y in c("Gen_Coal_Share", "Elec_CO2_Coal_pc", "Gen_Gas_Share")) {
    for (x in c("Gas_Coal_PriceRatio_clean", "log_Gas_Coal_PriceRatio")) {
      for (z in t3_mods) {
        # Raw interaction
        t3_ints[[k]] <- run_interaction_battery(df_s, y, x, z, extra_rhs = NULL) %>%
          mutate(sample = smp_name, .before = 1)
        k <- k + 1
        # Controlling for baseline coal share x price ratio (crucial positivity/confounder check!)
        t3_ints[[k]] <- run_interaction_battery(df_s, y, x, z, extra_rhs = sprintf("%s:Base_CoalGen_c", x)) %>%
          mutate(sample = smp_name, .before = 1)
        k <- k + 1
      }
    }
  }
}
t3_ints_df <- bind_rows(t3_ints)
write_csv(t3_ints_df, file.path(out_dir, "hunt7_t3_coal_gas_interactions.csv"))

cat("\n--- Track 3 Political Economy Interaction Hits (p_int_base < 0.10 OR p_int_reg < 0.10) ---\n")
print(as.data.frame(t3_ints_df %>%
      filter(p_int_base < 0.10 | p_int_reg < 0.10) %>%
      arrange(sample, outcome, treatment, moderator, extra) %>%
      mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# TRACK 4: GAS TAX PASS-THROUGH (GasTax -> Price_MotorGas -> MotorGas_pc_MMBtu)
# ==============================================================================
cat("\n====================================================================\n")
cat("TRACK 4: GAS TAX PASS-THROUGH\n")
cat("====================================================================\n")

t4_outcomes <- c("Price_MotorGas", "log_Price_MotorGas", "Price_MotorGas_gal_nom",
                 "Price_MotorGas_gal_real", "MotorGas_pc_MMBtu", "log_MotorGas_pc")
t4_xs <- c("GasTax", "GasTax_lag1", "GasTax_nom_approx")

t4_list <- list()
k <- 1
for (y in t4_outcomes) {
  for (x in t4_xs) {
    l1 <- if (x == "GasTax") "GasTax_lead1" else NULL
    l2 <- if (x == "GasTax") "GasTax_lead2" else NULL
    t4_list[[k]] <- run_single_battery(disc, y, x, x_lead1 = l1, x_lead2 = l2)
    k <- k + 1
  }
}
t4_df <- bind_rows(t4_list)
write_csv(t4_df, file.path(out_dir, "hunt7_t4_gastax_passthrough.csv"))

cat("\n--- Track 4 Gas Tax Pass-Through Results ---\n")
print(as.data.frame(t4_df %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# Also test 2SLS IV: GasTax -> log_Price_MotorGas -> log_MotorGas_pc
cat("\n--- Track 4 2SLS IV (log_MotorGas_pc ~ log_Price_MotorGas, IV = GasTax) ---\n")
for (fe_spec in c("State + Year", "State + CensusRegion^Year", "State[Year] + Year")) {
  m_iv <- tryCatch(
    feols(as.formula(sprintf("log_MotorGas_pc ~ 1 | %s | log_Price_MotorGas ~ GasTax", fe_spec)),
          data = disc, vcov = ~State, notes = FALSE),
    error = function(e) NULL
  )
  if (!is.null(m_iv)) {
    ct <- coeftable(m_iv)
    fstat <- tryCatch(fitstat(m_iv, "ivf")[[1]]$stat, error = function(e) NA_real_)
    cat(sprintf("FE=%-25s | b=%.4f (SE=%.4f, p=%.4f) | 1st-stage F=%.2f | N=%d\n",
                fe_spec, ct[1,1], ct[1,2], ct[1,4], fstat, nobs(m_iv)))
  }
}

cat("\n=== DONE: ALL 4 TRACKS SAVED TO awh/outputs/hunt7_*.csv ===\n")
