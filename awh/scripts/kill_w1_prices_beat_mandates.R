#!/usr/bin/env Rscript
# ==============================================================================
# HOSTILE REVIEWER 2 — KILL-TEST BRANCH W1
# "Prices & Statutory Gas Taxes Cut Energy Consumption Across Sectors While
#  Regulatory & Efficiency Mandates Do Not — Plus the IRT Negative-Weight Irony"
#
# Unlocks:
#   - Discovery:  40 states, 72 border pairs, 1998-2016
#   - Holdout A:  10 unseen states (AZ,DE,HI,MS,NH,NY,OH,OR,SC,WI), 35 pairs
#   - Holdout B:  2017-2019 (pre-COVID) AND 2017-2020 (COVID separated!)
#   - Full 50:    50 states, 107 border pairs, 1998-2019 AND 1998-2020
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999, width = 160)
setFixest_notes(FALSE)
set.seed(20261225)

panel_path   <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds"
borders_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/state_borders.csv"
out_dir      <- "awh/outputs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

holdout_states <- c("AZ", "DE", "HI", "MS", "NH", "NY", "OH", "OR", "SC", "WI")
adval_core     <- c("PA", "CA", "GA", "FL", "NY", "NC")
adval_broad    <- c("PA", "CA", "GA", "FL", "NY", "NC", "WV", "KY", "VA", "MD")

# ==============================================================================
# 0. LOAD & PREPARE MASTER PANEL + BORDER-PAIR STACKS
# ==============================================================================
raw <- readRDS(panel_path)
borders_all <- read.csv(borders_path, stringsAsFactors = FALSE)

# Build complete panel variables across all 50 states (1998-2020)
p_all <- raw %>%
  arrange(State, Year) %>%
  mutate(
    is_holdout = State %in% holdout_states,
    log_MotorGas_pc     = log(MotorGas_pc_MMBtu),
    log_Diesel_pc       = log(Diesel_pc_MMBtu),
    log_Trans_pc        = log(Trans_pc_MMBtu),
    log_NonElec_CO2_pc  = log(NonElec_CO2_pc),
    log_Elec_Res_pc     = log(Elec_Res_pc_MMBtu),
    log_Elec_Ind_pc     = log(Elec_Ind_pc_MMBtu),
    log_Gas_Res_pc      = log(Gas_Res_pc_MMBtu),
    log_Gas_Ind_pc      = log(Gas_Ind_pc_MMBtu),
    log_Price_MotorGas  = log(Price_MotorGas),
    log_Price_Elec_Res  = log(Price_Elec_Res),
    log_Price_Elec_Ind  = log(Price_Elec_Ind),
    log_Price_Gas_Res   = log(Price_Gas_Res),
    log_Price_Gas_Ind   = if_else(!is.na(Price_Gas_Ind) & Price_Gas_Ind > 0, log(Price_Gas_Ind), NA_real_),
    log_Price_Gas_Elec  = if_else(!is.na(Price_Gas_Elec) & Price_Gas_Elec > 0, log(Price_Gas_Elec), NA_real_),
    log_Price_Coal_Elec = if_else(!is.na(Price_Coal_Elec) & Price_Coal_Elec > 0, log(Price_Coal_Elec), NA_real_),
    log_RealGDP_pc      = log(RealGDPPerCapita_2012USD),
    CDD_z_win           = pmax(-5, pmin(5, CDD_z)),
    HDD_z_win           = pmax(-5, pmin(5, HDD_z)),
    Post17_19           = as.integer(Year >= 2017 & Year <= 2019),
    Is2020              = as.integer(Year == 2020)
  ) %>%
  group_by(State) %>%
  mutate(
    Base_GasTax_98      = mean(GasTax[Year <= 1999], na.rm = TRUE),
    Base_GasGen_98      = mean(Gen_Gas_Share[Year <= 2000], na.rm = TRUE),
    Base_CoalGen_98     = mean(Gen_Coal_Share[Year <= 2000], na.rm = TRUE),
    d_GasTax            = GasTax - lag(GasTax, 1),
    d_log_MotorGas_pc   = log_MotorGas_pc - lag(log_MotorGas_pc, 1),
    d_log_Price_MG      = log_Price_MotorGas - lag(log_Price_MotorGas, 1),
    d_log_Elec_Res_pc   = log_Elec_Res_pc - lag(log_Elec_Res_pc, 1),
    d_log_Gas_Ind_pc    = log_Gas_Ind_pc - lag(log_Gas_Ind_pc, 1),
    d_log_Price_ElecRes = log_Price_Elec_Res - lag(log_Price_Elec_Res, 1),
    d_log_Price_GasInd  = log_Price_Gas_Ind - lag(log_Price_Gas_Ind, 1),
    d_log_GDP_pc        = log_RealGDP_pc - lag(log_RealGDP_pc, 1),
    d_CDD_z             = CDD_z - lag(CDD_z, 1),
    d_HDD_z             = HDD_z - lag(HDD_z, 1),
    # Exact Discovery definition of cumulative statutory hikes (> $0.01/gal)
    cum_stat_hike       = cumsum(if_else(!is.na(d_GasTax) & d_GasTax > 0.01, d_GasTax, 0)),
    # Stricter threshold (>= $0.03/gal)
    cum_stat_hike03     = cumsum(if_else(!is.na(d_GasTax) & d_GasTax >= 0.03, d_GasTax, 0)),
    hike03_bin          = as.integer(!is.na(d_GasTax) & d_GasTax >= 0.03),
    hike03_sz           = if_else(!is.na(d_GasTax) & d_GasTax >= 0.03, d_GasTax, 0),
    # Lags and leads
    GasTax_lag1         = lag(GasTax, 1),
    GasTax_lag2         = lag(GasTax, 2),
    GasTax_lead1        = lead(GasTax, 1),
    GasTax_lead2        = lead(GasTax, 2),
    cum_stat_hike_lag1   = lag(cum_stat_hike, 1),
    cum_stat_hike03_lag1 = lag(cum_stat_hike03, 1),
    ca_car_lag1         = lag(environment_ca_car_emissions_standards_21, 1),
    complete_st_lag1    = lag(w_complete_streets_21, 1),
    climate_irt_L1      = lag(climate_irt, 1),
    EERS_target_L1      = lag(EERS_target, 1),
    elec_decoup_L1      = lag(w4_electric_decoupling_21, 1),
    gas_decoup_L1       = lag(w4_gas_decoupling_21, 1),
    w_ee_21_L1          = lag(w_ee_21, 1),
    RPS_binding_L1      = lag(RPS_binding, 1),
    across(
      c(log_Price_Elec_Res, log_Price_Gas_Ind, log_Price_MotorGas,
        log_Price_Gas_Elec, log_Price_Coal_Elec, log_Price_Gas_Res),
      list(L1 = ~lag(.x, 1), L2 = ~lag(.x, 2), L3 = ~lag(.x, 3),
           F1 = ~lead(.x, 1), F2 = ~lead(.x, 2)),
      .names = "{.col}_{.fn}"
    )
  ) %>%
  ungroup()

# National leave-one-out average fuel prices for Bartik shift-share IV
natl_fuel <- p_all %>%
  group_by(Year) %>%
  summarise(
    sum_pge = sum(log_Price_Gas_Elec, na.rm = TRUE),
    n_pge   = sum(!is.na(log_Price_Gas_Elec)),
    sum_pce = sum(log_Price_Coal_Elec, na.rm = TRUE),
    n_pce   = sum(!is.na(log_Price_Coal_Elec)),
    .groups = "drop"
  )

p_all <- p_all %>%
  left_join(natl_fuel, by = "Year") %>%
  mutate(
    loo_natl_pge = if_else(!is.na(log_Price_Gas_Elec), (sum_pge - log_Price_Gas_Elec) / (n_pge - 1), sum_pge / n_pge),
    loo_natl_pce = if_else(!is.na(log_Price_Coal_Elec), (sum_pce - log_Price_Coal_Elec) / (n_pce - 1), sum_pce / n_pce),
    bartik_gas_elec  = Base_GasGen_98  * loo_natl_pge,
    bartik_coal_elec = Base_CoalGen_98 * loo_natl_pce
  ) %>%
  group_by(State) %>%
  mutate(
    bartik_gas_elec_L1  = lag(bartik_gas_elec, 1),
    bartik_coal_elec_L1 = lag(bartik_coal_elec, 1)
  ) %>%
  ungroup()

# Adjacency & Neighbor Averages (Full 48 contiguous states, 107 border pairs)
state_reg <- p_all %>% distinct(State, CensusRegion, CensusDivision, is_holdout)
adj_all <- bind_rows(
  borders_all %>% transmute(State = State1, Partner = State2, PairID),
  borders_all %>% transmute(State = State2, Partner = State1, PairID)
) %>%
  left_join(state_reg %>% rename(PartnerRegion = CensusRegion, PartnerHoldout = is_holdout) %>% select(Partner = State, PartnerRegion, PartnerHoldout), by = "Partner")

deg_all <- adj_all %>% count(State, name = "n_nbrs_all")
borders_disc <- borders_all %>% filter(!(State1 %in% holdout_states) & !(State2 %in% holdout_states))
borders_hold <- borders_all %>% filter(State1 %in% holdout_states | State2 %in% holdout_states)

stopifnot(nrow(borders_all) == 107L, nrow(borders_disc) == 72L, nrow(borders_hold) == 35L)

# Helper to build border-pair stacked dataframe for any border subset & panel subset
build_pair_stack <- function(b_sub, p_sub) {
  adj_s <- bind_rows(
    b_sub %>% transmute(PairID, State = State1, Partner = State2),
    b_sub %>% transmute(PairID, State = State2, Partner = State1)
  )
  deg_s <- adj_s %>% count(State, name = "n_nbrs")
  adj_s %>%
    left_join(deg_s, by = "State") %>%
    mutate(w_invdeg = 1 / n_nbrs) %>%
    inner_join(p_sub, by = "State", relationship = "many-to-many") %>%
    left_join(state_reg %>% select(Partner = State, PartnerRegion = CensusRegion, PartnerHoldout = is_holdout), by = "Partner")
}

# Compute contiguous neighbor average GasTax & stat_hike on ALL 48 contiguous states (and Discovery 38)
nbr_all_yr <- adj_all %>%
  inner_join(p_all %>% select(Partner = State, Year,
                              p_gt = GasTax, p_gt_L1 = GasTax_lag1,
                              p_sh_L1 = cum_stat_hike_lag1, p_sh03_L1 = cum_stat_hike03_lag1,
                              p_dgt = d_GasTax, p_pop = Pop_Thousands),
             by = "Partner", relationship = "many-to-many") %>%
  group_by(State, Year) %>%
  summarise(
    n_nbrs_cnt          = n(),
    n_gastax            = mean(p_gt, na.rm = TRUE),
    n_gastax_lag1       = mean(p_gt_L1, na.rm = TRUE),
    n_gastax_lag1_popw  = weighted.mean(p_gt_L1, p_pop, na.rm = TRUE),
    n_stat_hike_lag1    = mean(p_sh_L1, na.rm = TRUE),
    n_stat_hike_popw    = weighted.mean(p_sh_L1, p_pop, na.rm = TRUE),
    n_stat_hike03_lag1  = mean(p_sh03_L1, na.rm = TRUE),
    n_d_gastax          = mean(p_dgt, na.rm = TRUE),
    .groups = "drop"
  )

p_c48 <- p_all %>%
  filter(State %in% unique(adj_all$State)) %>%
  left_join(nbr_all_yr, by = c("State", "Year"))

# Small / dense / border-exposed state classification (land area from state.area in R!)
area_df <- tibble(State = state.abb, Area_sqmi = state.area)
p_all <- p_all %>% left_join(area_df, by = "State") %>%
  mutate(
    PopDensity = (Pop_Thousands * 1000) / Area_sqmi,
    SmallState = as.integer(Area_sqmi < median(state.area)),
    SmallDense = as.integer(Area_sqmi < 35000 & PopDensity > 150)
  )
p_c48 <- p_c48 %>% left_join(area_df, by = "State") %>%
  mutate(
    PopDensity = (Pop_Thousands * 1000) / Area_sqmi,
    SmallState = as.integer(Area_sqmi < median(state.area)),
    SmallDense = as.integer(Area_sqmi < 35000 & PopDensity > 150)
  )

# Utility extraction & TOST helper
extract_term <- function(mod, trm, meta = list()) {
  if (is.null(mod)) return(tibble())
  ct <- tryCatch(coeftable(mod), error = function(e) NULL)
  if (is.null(ct) || !(trm %in% rownames(ct))) return(tibble())
  b <- ct[trm, 1]; se <- ct[trm, 2]; tv <- ct[trm, 3]; pv <- ct[trm, 4]
  df_out <- tibble(
    term = trm, est = b, se = se, t = tv, p = pv,
    ci95_lo = b - 1.96 * se, ci95_hi = b + 1.96 * se,
    ci90_lo = b - 1.6449 * se, ci90_hi = b + 1.6449 * se,
    n = nobs(mod)
  )
  for (nm in names(meta)) df_out[[nm]] <- meta[[nm]]
  df_out
}

safe_feols <- function(fml, data, weights = NULL, vcov = ~State) {
  tryCatch({
    if (is.null(weights)) feols(fml, data = data, vcov = vcov)
    else feols(fml, data = data, weights = weights, vcov = vcov)
  }, error = function(e) NULL)
}

# ==============================================================================
# PART 1: CLAIM W1a — SIDE-BY-SIDE SPLITS (PRICES/TAXES VS TRANSPORT MANDATES)
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 1: CLAIM W1a — GAS TAX & STATUTORY HIKES VS TRANSPORT MANDATES (ALL SPLITS)\n")
cat("==============================================================================\n")

w1a_preds <- c("GasTax_lag1", "cum_stat_hike_lag1", "cum_stat_hike03_lag1",
               "ca_car_lag1", "complete_st_lag1", "climate_irt_L1")

# Define splits
splits_w1a <- list(
  list(name = "1_Discovery_40st_98_16",    p = filter(p_all, !is_holdout, Year <= 2016), b = borders_disc),
  list(name = "2a_HoldoutA_10st_98_16",    p = filter(p_all,  is_holdout, Year <= 2016), b = NULL),
  list(name = "2b_HoldoutA_10st_98_19",    p = filter(p_all,  is_holdout, Year <= 2019), b = NULL),
  list(name = "2c_HoldoutA_35pairs_98_16", p = filter(p_all, Year <= 2016),              b = borders_hold),
  list(name = "2d_HoldoutA_35pairs_98_19", p = filter(p_all, Year <= 2019),              b = borders_hold),
  list(name = "3a_HoldoutB_50st_17_19",    p = filter(p_all, Year >= 2017, Year <= 2019), b = borders_all),
  list(name = "3b_HoldoutB_50st_17_20",    p = filter(p_all, Year >= 2017, Year <= 2020), b = borders_all),
  list(name = "4a_Full50_98_19_preCOVID",  p = filter(p_all, Year <= 2019),              b = borders_all),
  list(name = "4b_Full50_98_20_withCOVID", p = filter(p_all, Year <= 2020),              b = borders_all)
)

w1a_split_rows <- list()
for (sp in splits_w1a) {
  d_p <- sp$p
  ps  <- if (!is.null(sp$b)) build_pair_stack(sp$b, d_p) else NULL
  for (x in w1a_preds) {
    sd_x <- sd(d_p[[x]], na.rm = TRUE)
    # Only run state-panel specs on state splits (skip on 35pairs-only splits which use full panel for partners)
    if (!grepl("35pairs", sp$name)) {
      f_twfe  <- as.formula(sprintf("log_MotorGas_pc ~ %s + log_RealGDP_pc + CDD_z + HDD_z | State + Year", x))
      f_regyr <- as.formula(sprintf("log_MotorGas_pc ~ %s + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year", x))
      f_trend <- as.formula(sprintf("log_MotorGas_pc ~ %s + log_RealGDP_pc + CDD_z + HDD_z | State[Year] + Year", x))
      w1a_split_rows[[length(w1a_split_rows) + 1]] <- extract_term(safe_feols(f_twfe, d_p, vcov = ~State), x,
        list(split = sp$name, spec = "TWFE_StYr", sd_x = sd_x))
      w1a_split_rows[[length(w1a_split_rows) + 1]] <- extract_term(safe_feols(f_regyr, d_p, vcov = ~State), x,
        list(split = sp$name, spec = "TWFE_RegYr", sd_x = sd_x))
      if (!grepl("HoldoutB", sp$name)) {
        w1a_split_rows[[length(w1a_split_rows) + 1]] <- extract_term(safe_feols(f_trend, d_p, vcov = ~State), x,
          list(split = sp$name, spec = "TWFE_StTrend", sd_x = sd_x))
      }
    }
    # Border-pair DLR specs
    if (!is.null(ps)) {
      f_dlr <- as.formula(sprintf("log_MotorGas_pc ~ %s + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year", x))
      w1a_split_rows[[length(w1a_split_rows) + 1]] <- extract_term(
        safe_feols(f_dlr, ps, weights = ~w_invdeg, vcov = ~State + PairID), x,
        list(split = sp$name, spec = "DLR_Weighted", sd_x = sd_x))
      w1a_split_rows[[length(w1a_split_rows) + 1]] <- extract_term(
        safe_feols(f_dlr, ps, weights = NULL, vcov = ~State + PairID), x,
        list(split = sp$name, spec = "DLR_Unweighted", sd_x = sd_x))
    }
  }
}

# CRITICAL CHECK on Holdout A 35 pairs: isolate variation ONLY from the 10 unseen holdout states!
# (In a Holdout-Discovery pair, split treatment into X_hold = X*is_holdout vs X_disc = X*(1-is_holdout))
for (yr_max in c(2016, 2019)) {
  ps_h <- build_pair_stack(borders_hold, filter(p_all, Year <= yr_max)) %>%
    mutate(
      GasTax_lag1_H        = GasTax_lag1 * is_holdout,
      GasTax_lag1_D        = GasTax_lag1 * (1L - is_holdout),
      cum_stat_hike_lag1_H = cum_stat_hike_lag1 * is_holdout,
      cum_stat_hike_lag1_D = cum_stat_hike_lag1 * (1L - is_holdout)
    )
  m_h1 <- safe_feols(log_MotorGas_pc ~ GasTax_lag1_H + GasTax_lag1_D + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year,
                     ps_h, weights = ~w_invdeg, vcov = ~State + PairID)
  m_h2 <- safe_feols(log_MotorGas_pc ~ cum_stat_hike_lag1_H + cum_stat_hike_lag1_D + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year,
                     ps_h, weights = ~w_invdeg, vcov = ~State + PairID)
  w1a_split_rows[[length(w1a_split_rows) + 1]] <- extract_term(m_h1, "GasTax_lag1_H",
    list(split = paste0("2e_HoldoutA_35pairs_OwnOnly_98_", yr_max - 2000), spec = "DLR_Weighted", sd_x = sd(p_all$GasTax_lag1[p_all$is_holdout], na.rm = TRUE)))
  w1a_split_rows[[length(w1a_split_rows) + 1]] <- extract_term(m_h2, "cum_stat_hike_lag1_H",
    list(split = paste0("2e_HoldoutA_35pairs_OwnOnly_98_", yr_max - 2000), spec = "DLR_Weighted", sd_x = sd(p_all$cum_stat_hike_lag1[p_all$is_holdout], na.rm = TRUE)))
}

# CRITICAL CHECK on Holdout B (2017-2019 vs 2020): First-differences & Full-panel Period Interactions!
for (yr_tag in c("17_19", "17_20")) {
  d_fd <- if (yr_tag == "17_19") filter(p_all, Year >= 2017, Year <= 2019) else filter(p_all, Year >= 2017, Year <= 2020)
  d_fd <- d_fd %>% group_by(State) %>% mutate(d_GasTax_L1 = lag(d_GasTax, 1)) %>% ungroup()
  m_fd0 <- safe_feols(d_log_MotorGas_pc ~ d_GasTax + d_log_GDP_pc + d_CDD_z + d_HDD_z | CensusRegion^Year, d_fd, vcov = ~State)
  w1a_split_rows[[length(w1a_split_rows) + 1]] <- extract_term(m_fd0, "d_GasTax",
    list(split = paste0("3c_HoldoutB_FD_", yr_tag), spec = "FD_RegYr", sd_x = sd(d_fd$d_GasTax, na.rm = TRUE)))
}
# Period interaction in Full 50 (1998-2020): GasTax_lag1 in 1998-2016 vs 2017-2019 vs 2020
ps_full20 <- build_pair_stack(borders_all, p_all) %>%
  mutate(era = case_when(Year <= 2016 ~ "1_1998_2016", Year <= 2019 ~ "2_2017_2019", TRUE ~ "3_2020_COVID"))
m_era_dlr <- feols(log_MotorGas_pc ~ i(era, GasTax_lag1) + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year,
                   data = ps_full20, weights = ~w_invdeg, vcov = ~State + PairID)
m_era_ry  <- feols(log_MotorGas_pc ~ i(era, GasTax_lag1) + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year,
                   data = p_all %>% mutate(era = case_when(Year <= 2016 ~ "1_1998_2016", Year <= 2019 ~ "2_2017_2019", TRUE ~ "3_2020_COVID")),
                   vcov = ~State)
for (nm in rownames(coeftable(m_era_dlr))[grepl("era::", rownames(coeftable(m_era_dlr)))]) {
  w1a_split_rows[[length(w1a_split_rows) + 1]] <- extract_term(m_era_dlr, nm,
    list(split = "4c_Full50_EraInteract", spec = "DLR_Weighted", sd_x = sd(p_all$GasTax_lag1, na.rm = TRUE)))
  w1a_split_rows[[length(w1a_split_rows) + 1]] <- extract_term(m_era_ry, nm,
    list(split = "4c_Full50_EraInteract", spec = "TWFE_RegYr", sd_x = sd(p_all$GasTax_lag1, na.rm = TRUE)))
}

w1a_splits_df <- bind_rows(w1a_split_rows) %>%
  mutate(
    pct_per_1sd = 100 * est * sd_x,
    ci90_1sd_lo = 100 * ci90_lo * sd_x,
    ci90_1sd_hi = 100 * ci90_hi * sd_x,
    tost_2pct_1sd = abs(ci90_1sd_lo) < 2 & abs(ci90_1sd_hi) < 2,
    tost_3pct_1sd = abs(ci90_1sd_lo) < 3 & abs(ci90_1sd_hi) < 3
  ) %>%
  select(split, spec, term, est, se, t, p, ci90_lo, ci90_hi, sd_x, pct_per_1sd, ci90_1sd_lo, ci90_1sd_hi, tost_2pct_1sd, tost_3pct_1sd, n)

write_csv(w1a_splits_df, file.path(out_dir, "kill_w1_w1a_splits_prices_vs_mandates.csv"))

cat("--- W1a Core GasTax_lag1 & cum_stat_hike_lag1 Across All Splits (DLR_Weighted & TWFE_RegYr) ---\n")
w1a_splits_df %>%
  filter(term %in% c("GasTax_lag1", "cum_stat_hike_lag1", "GasTax_lag1_H", "cum_stat_hike_lag1_H", "d_GasTax") | grepl("era::", term)) %>%
  filter(spec %in% c("DLR_Weighted", "TWFE_RegYr", "FD_RegYr")) %>%
  select(split, spec, term, est, se, t, p, n) %>%
  mutate(across(c(est, se, t), ~round(.x, 4)), p = signif(p, 3)) %>%
  print(n = 60, width = 200)

cat("\n--- W1a Regulatory Mandates vs Prices (Full 50 Pre-COVID 98-19 & Discovery 98-16, with TOST 90% CI per 1-SD) ---\n")
w1a_splits_df %>%
  filter(split %in% c("1_Discovery_40st_98_16", "4a_Full50_98_19_preCOVID", "4b_Full50_98_20_withCOVID"),
         spec %in% c("DLR_Weighted", "TWFE_RegYr")) %>%
  select(split, spec, term, est, se, t, p, pct_per_1sd, ci90_1sd_lo, ci90_1sd_hi, tost_2pct_1sd, tost_3pct_1sd) %>%
  mutate(across(c(est, se, t, pct_per_1sd, ci90_1sd_lo, ci90_1sd_hi), ~round(.x, 3)), p = signif(p, 3)) %>%
  print(n = 40, width = 200)

# ==============================================================================
# PART 2: KILLER ATTACK 1(a) — CROSS-BORDER FUEL SHOPPING VS TRUE DEMAND REDUCTION
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 2: KILLER ATTACK 1(a) — CROSS-BORDER FUEL SHOPPING VS TRUE DEMAND REDUCTION\n")
cat("==============================================================================\n")

spill_rows <- list()
for (sample_tag in c("Discovery_38c48_98_16", "Full48_98_19_preCOVID", "Full48_98_20_withCOVID")) {
  ds <- switch(sample_tag,
    "Discovery_38c48_98_16"  = filter(p_c48, !is_holdout, Year <= 2016),
    "Full48_98_19_preCOVID"  = filter(p_c48, Year <= 2019),
    "Full48_98_20_withCOVID" = filter(p_c48, Year <= 2020)
  )
  # Wait: for Discovery 38, recompute neighbor avg among ALL 48 neighbors (which is the true geographic neighbor!)
  for (pair_x in list(
    c("GasTax_lag1", "n_gastax_lag1", "EqualWt"),
    c("GasTax_lag1", "n_gastax_lag1_popw", "PopWt"),
    c("cum_stat_hike_lag1", "n_stat_hike_lag1", "EqualWt"),
    c("cum_stat_hike_lag1", "n_stat_hike_popw", "PopWt")
  )) {
    own_v <- pair_x[1]; nbr_v <- pair_x[2]; wt_lbl <- pair_x[3]
    for (fe_spec in list(
      c("StYr",   "State + Year"),
      c("RegYr",  "State + CensusRegion^Year"),
      c("DivYr",  "State + CensusDivision^Year"),
      c("StTrnd", "State[Year] + Year")
    )) {
      fe_nm <- fe_spec[1]; fe_str <- fe_spec[2]
      f_sp <- as.formula(sprintf("log_MotorGas_pc ~ %s + %s + log_RealGDP_pc + CDD_z + HDD_z | %s", own_v, nbr_v, fe_str))
      m_sp <- safe_feols(f_sp, ds, vcov = ~State)
      if (!is.null(m_sp)) {
        ct <- coeftable(m_sp)
        V  <- vcov(m_sp)
        b_own <- ct[own_v, 1]; se_own <- ct[own_v, 2]; t_own <- ct[own_v, 3]; p_own <- ct[own_v, 4]
        b_nbr <- ct[nbr_v, 1]; se_nbr <- ct[nbr_v, 2]; t_nbr <- ct[nbr_v, 3]; p_nbr <- ct[nbr_v, 4]
        # Net aggregate demand effect = own + neighbor (if neighbor > 0, border shopping offsets own drop!)
        b_net  <- b_own + b_nbr
        se_net <- sqrt(V[own_v, own_v] + V[nbr_v, nbr_v] + 2 * V[own_v, nbr_v])
        t_net  <- b_net / se_net
        p_net  <- 2 * pt(-abs(t_net), df = n_distinct(ds$State) - 1)
        # Share of own drop that is border shopping = b_nbr / (-b_own)
        shop_share <- if (b_own < 0) b_nbr / (-b_own) else NA_real_
        spill_rows[[length(spill_rows) + 1]] <- tibble(
          sample = sample_tag, x_own = own_v, nbr_wt = wt_lbl, fe = fe_nm,
          b_own = b_own, se_own = se_own, t_own = t_own, p_own = p_own,
          b_nbr = b_nbr, se_nbr = se_nbr, t_nbr = t_nbr, p_nbr = p_nbr,
          b_net_agg = b_net, se_net = se_net, t_net = t_net, p_net = p_net,
          est_shop_share = shop_share, n = nobs(m_sp)
        )
      }
    }
  }
}

# Small/Dense vs Large/Interior state heterogeneity (border shopping test!)
het_rows <- list()
for (yr_max in c(2019, 2020)) {
  ds <- filter(p_all, Year <= yr_max)
  ps <- build_pair_stack(borders_all, ds)
  for (x in c("GasTax_lag1", "cum_stat_hike_lag1")) {
    m_sm_ry  <- safe_feols(as.formula(sprintf("log_MotorGas_pc ~ %s * SmallState + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year", x)), ds, vcov = ~State)
    m_sd_ry  <- safe_feols(as.formula(sprintf("log_MotorGas_pc ~ %s * SmallDense + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year", x)), ds, vcov = ~State)
    m_sm_dlr <- safe_feols(as.formula(sprintf("log_MotorGas_pc ~ %s * SmallState + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year", x)), ps, weights = ~w_invdeg, vcov = ~State + PairID)
    m_sd_dlr <- safe_feols(as.formula(sprintf("log_MotorGas_pc ~ %s * SmallDense + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year", x)), ps, weights = ~w_invdeg, vcov = ~State + PairID)
    for (pair_m in list(
      list(m = m_sm_ry,  sp = "TWFE_RegYr",   mod = "SmallState"),
      list(m = m_sd_ry,  sp = "TWFE_RegYr",   mod = "SmallDense"),
      list(m = m_sm_dlr, sp = "DLR_Weighted", mod = "SmallState"),
      list(m = m_sd_dlr, sp = "DLR_Weighted", mod = "SmallDense")
    )) {
      if (!is.null(pair_m$m)) {
        for (tr in c(x, paste0(x, ":", pair_m$mod))) {
          het_rows[[length(het_rows) + 1]] <- extract_term(pair_m$m, tr,
            list(sample = paste0("Full50_98_", yr_max - 2000), spec = pair_m$sp, moderator = pair_m$mod))
        }
      }
    }
  }
}

# Anti-CPI-Erosion + Pass-through & 2SLS IV across splits
iv_rows <- list()
for (sp_iv in list(
  list(nm = "Discovery_40st_98_16",    d = filter(p_all, !is_holdout, Year <= 2016)),
  list(nm = "HoldoutA_10st_98_19",     d = filter(p_all,  is_holdout, Year <= 2019)),
  list(nm = "Full50_98_19_preCOVID",   d = filter(p_all, Year <= 2019)),
  list(nm = "Full50_98_20_withCOVID",  d = filter(p_all, Year <= 2020)),
  list(nm = "Full50_98_19_NoAdVal",    d = filter(p_all, Year <= 2019, !(State %in% adval_core)))
)) {
  d <- sp_iv$d
  m_cpi <- safe_feols(log_MotorGas_pc ~ GasTax_lag1 + Base_GasTax_98:i(Year) + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, d, vcov = ~State)
  m_fs  <- safe_feols(log_Price_MotorGas ~ GasTax + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, d, vcov = ~State)
  m_iv  <- tryCatch(feols(log_MotorGas_pc ~ log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year | log_Price_MotorGas ~ GasTax, data = d, vcov = ~State), error = function(e) NULL)
  m_ivl <- tryCatch(feols(log_MotorGas_pc ~ log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year | log_Price_MotorGas_L1 ~ GasTax_lag1, data = d, vcov = ~State), error = function(e) NULL)
  iv_rows[[length(iv_rows) + 1]] <- extract_term(m_cpi, "GasTax_lag1", list(sample = sp_iv$nm, check = "AntiCPI_BaseGTxYr"))
  iv_rows[[length(iv_rows) + 1]] <- extract_term(m_fs,  "GasTax",      list(sample = sp_iv$nm, check = "FirstStage_PriceMG_on_GT"))
  if (!is.null(m_iv)) {
    f1 <- tryCatch(fitstat(m_iv, "ivf")$ivf1$stat, error = function(e) NA_real_)
    iv_rows[[length(iv_rows) + 1]] <- extract_term(m_iv, "fit_log_Price_MotorGas", list(sample = sp_iv$nm, check = "2SLS_Contemp_PriceMG", iv_F = f1))
  }
  if (!is.null(m_ivl)) {
    f1l <- tryCatch(fitstat(m_ivl, "ivf")$ivf1$stat, error = function(e) NA_real_)
    iv_rows[[length(iv_rows) + 1]] <- extract_term(m_ivl, "fit_log_Price_MotorGas_L1", list(sample = sp_iv$nm, check = "2SLS_Lag1_PriceMG", iv_F = f1l))
  }
}

spill_df <- bind_rows(spill_rows)
write_csv(spill_df, file.path(out_dir, "kill_w1_w1a_border_shopping_spillover.csv"))
write_csv(bind_rows(het_rows), file.path(out_dir, "kill_w1_w1a_border_heterogeneity.csv"))
write_csv(bind_rows(iv_rows), file.path(out_dir, "kill_w1_w1a_anticpi_and_iv.csv"))

cat("--- Neighbor Spillover Test (Own GasTax/StatHike vs Neighbor Avg -> Own log_MotorGas_pc) ---\n")
spill_df %>%
  filter(nbr_wt == "EqualWt", fe %in% c("RegYr", "DivYr", "StTrnd")) %>%
  select(sample, x_own, fe, b_own, t_own, b_nbr, t_nbr, p_nbr, b_net_agg, t_net, p_net, est_shop_share) %>%
  mutate(across(c(b_own, t_own, b_nbr, t_nbr, b_net_agg, t_net, est_shop_share), ~round(.x, 3)),
         p_nbr = signif(p_nbr, 3), p_net = signif(p_net, 3)) %>%
  print(n = 30, width = 220)

cat("\n--- Small/Dense vs Large/Interior State Heterogeneity (Pre-COVID 98-19) ---\n")
bind_rows(het_rows) %>%
  filter(sample == "Full50_98_19") %>%
  select(spec, moderator, term, est, se, t, p) %>%
  mutate(across(c(est, se, t), ~round(.x, 4)), p = signif(p, 3)) %>%
  print(n = 20, width = 200)

cat("\n--- Anti-CPI-Erosion & 2SLS Pass-Through Checks ---\n")
bind_rows(iv_rows) %>%
  select(sample, check, term, est, se, t, p, iv_F, n) %>%
  mutate(across(c(est, se, t, iv_F), ~round(.x, 3)), p = signif(p, 3)) %>%
  print(n = 30, width = 200)

# ==============================================================================
# PART 3: KILLER ATTACK 1(b) — AD-VALOREM AUDIT + CLEAN SUNAB & LP-DiD EVENT STUDIES
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 3: KILLER ATTACK 1(b) — AD-VALOREM EXCLUSION + SUNAB & LP-DiD EVENT STUDIES\n")
cat("==============================================================================\n")

adval_rows <- list()
for (yr_max in c(2016, 2019, 2020)) {
  for (sub_nm in c("All50", "Excl_AdVal6_PACAGAFLNYNC", "Excl_AdVal10_Broad")) {
    drop_s <- switch(sub_nm,
      "All50" = character(0),
      "Excl_AdVal6_PACAGAFLNYNC" = adval_core,
      "Excl_AdVal10_Broad" = adval_broad
    )
    ds <- filter(p_all, Year <= yr_max, !(State %in% drop_s))
    bs <- filter(borders_all, !(State1 %in% drop_s) & !(State2 %in% drop_s))
    ps <- build_pair_stack(bs, ds)
    for (x in c("GasTax_lag1", "cum_stat_hike_lag1", "cum_stat_hike03_lag1")) {
      m_ry  <- safe_feols(as.formula(sprintf("log_MotorGas_pc ~ %s + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year", x)), ds, vcov = ~State)
      m_tr  <- safe_feols(as.formula(sprintf("log_MotorGas_pc ~ %s + log_RealGDP_pc + CDD_z + HDD_z | State[Year] + Year", x)), ds, vcov = ~State)
      m_dlr <- safe_feols(as.formula(sprintf("log_MotorGas_pc ~ %s + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year", x)), ps, weights = ~w_invdeg, vcov = ~State + PairID)
      adval_rows[[length(adval_rows) + 1]] <- extract_term(m_ry,  x, list(yr_max = yr_max, subset = sub_nm, spec = "TWFE_RegYr", n_states = n_distinct(ds$State)))
      adval_rows[[length(adval_rows) + 1]] <- extract_term(m_tr,  x, list(yr_max = yr_max, subset = sub_nm, spec = "TWFE_StTrend", n_states = n_distinct(ds$State)))
      adval_rows[[length(adval_rows) + 1]] <- extract_term(m_dlr, x, list(yr_max = yr_max, subset = sub_nm, spec = "DLR_Weighted", n_states = n_distinct(ds$State), n_pairs = nrow(bs)))
    }
  }
}

# Clean Sun-Abraham (2021) event study on FIRST discrete statutory hike >= $0.03/gal
sunab_rows <- list()
for (yr_max in c(2019, 2020)) {
  for (sub_nm in c("All50", "Excl_AdVal6")) {
    drop_s <- if (sub_nm == "All50") character(0) else adval_core
    ds <- filter(p_all, Year <= yr_max, !(State %in% drop_s))
    first_h <- ds %>%
      filter(hike03_bin == 1L) %>%
      group_by(State) %>%
      summarise(cohort_yr = min(Year), .groups = "drop")
    ds_sa <- ds %>%
      left_join(first_h, by = "State") %>%
      mutate(cohort_yr = replace_na(cohort_yr, 10000L))
    
    # State + Region^Year sunab
    m_sa_ry <- feols(log_MotorGas_pc ~ sunab(cohort_yr, Year, ref.p = -1) + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year,
                     data = ds_sa, vcov = ~State)
    # Border-pair sunab (107 pairs or non-adval pairs)
    bs <- filter(borders_all, !(State1 %in% drop_s) & !(State2 %in% drop_s))
    ps_sa <- build_pair_stack(bs, ds_sa)
    m_sa_dlr <- feols(log_MotorGas_pc ~ sunab(cohort_yr, Year, ref.p = -1) + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year,
                      data = ps_sa, weights = ~w_invdeg, vcov = ~State + PairID)
    
    for (pair_sa in list(list(m = m_sa_ry, sp = "SunAb_RegYr"), list(m = m_sa_dlr, sp = "SunAb_DLR"))) {
      ct <- coeftable(pair_sa$m)
      rel_idx <- grep("^Year::", rownames(ct))
      for (idx in rel_idx) {
        h <- as.integer(sub("^Year::", "", rownames(ct)[idx]))
        if (h >= -4 && h <= 5) {
          sunab_rows[[length(sunab_rows) + 1]] <- tibble(
            method = pair_sa$sp, yr_max = yr_max, subset = sub_nm, horizon = h,
            est = ct[idx, 1], se = ct[idx, 2], t = ct[idx, 3], p = ct[idx, 4], n = nobs(pair_sa$m)
          )
        }
      }
      att_ct <- summary(pair_sa$m, agg = "ATT")$coeftable
      sunab_rows[[length(sunab_rows) + 1]] <- tibble(
        method = pair_sa$sp, yr_max = yr_max, subset = sub_nm, horizon = 999L,
        est = att_ct[1, 1], se = att_ct[1, 2], t = att_ct[1, 3], p = att_ct[1, 4], n = nobs(pair_sa$m)
      )
    }
  }
}

# Clean-Control LP-DiD (Dube, Girardi, Jorda & Taylor 2023) on discrete hikes >= $0.03/gal
# Allows MULTIPLE hikes cleanly by enforcing clean-control window: no hike >= 0.03 in [t-3, t+max(h,0)] for controls!
lpdid_rows <- list()
run_lpdid <- function(ds, bs = NULL, yr_max_lbl, sub_nm, trt_col = "hike03_bin", trt_lbl = "Bin03") {
  res_list <- list()
  # Pre-compute forward/backward hike indicators per state
  d_lp <- ds %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(
      # Was there a hike in the past 3 years (t-3..t-1)?
      prev_hike3 = (replace_na(lag(hike03_bin, 1), 0L) + replace_na(lag(hike03_bin, 2), 0L) + replace_na(lag(hike03_bin, 3), 0L)) > 0L
    ) %>%
    ungroup()
  
  for (h in c(-4, -3, -2, 0, 1, 2, 3, 4)) {
    # Outcome: y_{t+h} - y_{t-1}
    d_h <- d_lp %>%
      arrange(State, Year) %>%
      group_by(State) %>%
      mutate(
        y_base = lag(log_MotorGas_pc, 1),
        y_h    = if (h >= 0) lead(log_MotorGas_pc, h) else lag(log_MotorGas_pc, abs(h)),
        dy_h   = y_h - y_base,
        dgdp_h = (if (h >= 0) lead(log_RealGDP_pc, h) else lag(log_RealGDP_pc, abs(h))) - lag(log_RealGDP_pc, 1),
        dcdd_h = (if (h >= 0) lead(CDD_z, h) else lag(CDD_z, abs(h))) - lag(CDD_z, 1),
        dhdd_h = (if (h >= 0) lead(HDD_z, h) else lag(HDD_z, abs(h))) - lag(HDD_z, 1),
        # Check if any hike happens between t and t+h (for controls, must be 0 in [t-3, t+max(h,0)])
        fut_hike = if (h <= 0) 0L else {
          tmp <- rep(0L, n())
          for (k in 1:h) tmp <- tmp + replace_na(lead(hike03_bin, k), 0L)
          tmp
        }
      ) %>%
      ungroup() %>%
      filter(!is.na(dy_h), !is.na(.data[[trt_col]])) %>%
      # Clean-control condition (Dube et al. 2023):
      # Treated: hike03_bin == 1 AND not treated in [t-3, t-1] (avoids overlapping prior hikes)
      # Clean control: hike03_bin == 0 AND no hike in [t-3, t-1] AND no hike in [t+1, t+h]
      filter((hike03_bin == 1L & !prev_hike3) | (hike03_bin == 0L & !prev_hike3 & fut_hike == 0L))
    
    # TWFE RegYr LP-DiD
    m_lp_ry <- safe_feols(as.formula(sprintf("dy_h ~ %s + dgdp_h + dcdd_h + dhdd_h | CensusRegion^Year", trt_col)), d_h, vcov = ~State)
    if (!is.null(m_lp_ry)) {
      ct <- coeftable(m_lp_ry)
      if (trt_col %in% rownames(ct)) {
        res_list[[length(res_list) + 1]] <- tibble(
          method = paste0("LPDiD_RegYr_", trt_lbl), yr_max = yr_max_lbl, subset = sub_nm, horizon = h,
          est = ct[trt_col, 1], se = ct[trt_col, 2], t = ct[trt_col, 3], p = ct[trt_col, 4],
          n = nobs(m_lp_ry), n_treated = sum(d_h$hike03_bin == 1L)
        )
      }
    }
    # Border-Pair LP-DiD
    if (!is.null(bs)) {
      ps_h <- build_pair_stack(bs, d_h)
      # Keep pair-years where BOTH states are in clean sample
      ps_h <- ps_h %>% group_by(PairID, Year) %>% filter(n() == 2L) %>% ungroup()
      m_lp_dlr <- safe_feols(as.formula(sprintf("dy_h ~ %s + dgdp_h + dcdd_h + dhdd_h | PairID^Year", trt_col)),
                             ps_h, weights = ~w_invdeg, vcov = ~State + PairID)
      if (!is.null(m_lp_dlr)) {
        ct <- coeftable(m_lp_dlr)
        if (trt_col %in% rownames(ct)) {
          res_list[[length(res_list) + 1]] <- tibble(
            method = paste0("LPDiD_DLR_", trt_lbl), yr_max = yr_max_lbl, subset = sub_nm, horizon = h,
            est = ct[trt_col, 1], se = ct[trt_col, 2], t = ct[trt_col, 3], p = ct[trt_col, 4],
            n = nobs(m_lp_dlr), n_treated = n_distinct(paste(ps_h$State[ps_h$hike03_bin == 1L], ps_h$Year[ps_h$hike03_bin == 1L]))
          )
        }
      }
    }
  }
  bind_rows(res_list)
}

lpdid_df <- bind_rows(
  run_lpdid(filter(p_all, Year <= 2019), borders_all, 2019L, "All50", "hike03_bin", "Bin03"),
  run_lpdid(filter(p_all, Year <= 2020), borders_all, 2020L, "All50", "hike03_bin", "Bin03"),
  run_lpdid(filter(p_all, Year <= 2019, !(State %in% adval_core)),
            filter(borders_all, !(State1 %in% adval_core) & !(State2 %in% adval_core)),
            2019L, "Excl_AdVal6", "hike03_bin", "Bin03"),
  run_lpdid(filter(p_all, Year <= 2019), borders_all, 2019L, "All50", "hike03_sz", "ContSize03")
)

adval_df <- bind_rows(adval_rows)
es_all_df <- bind_rows(bind_rows(sunab_rows), lpdid_df)
write_csv(adval_df, file.path(out_dir, "kill_w1_w1a_advalorem_audit.csv"))
write_csv(es_all_df, file.path(out_dir, "kill_w1_w1a_sunab_lpdid_eventstudy.csv"))

cat("--- Ad-Valorem / Indexed State Exclusion Audit (1998-2019 & 1998-2020) ---\n")
adval_df %>%
  filter(yr_max %in% c(2019, 2020), term %in% c("GasTax_lag1", "cum_stat_hike_lag1"),
         spec %in% c("TWFE_RegYr", "DLR_Weighted")) %>%
  select(yr_max, subset, spec, term, est, se, t, p, n_states, n_pairs) %>%
  mutate(across(c(est, se, t), ~round(.x, 4)), p = signif(p, 3)) %>%
  print(n = 30, width = 200)

cat("\n--- Clean Sun-Abraham (2021) Event Study on Discrete Statutory Hikes >= $0.03/gal (1998-2019) ---\n")
bind_rows(sunab_rows) %>%
  filter(yr_max == 2019) %>%
  select(method, subset, horizon, est, se, t, p) %>%
  mutate(across(c(est, se, t), ~round(.x, 4)), p = signif(p, 3)) %>%
  print(n = 50, width = 200)

cat("\n--- Clean-Control LP-DiD Event Study on Discrete Hikes >= $0.03/gal (1998-2019, All50 & Excl_AdVal6) ---\n")
lpdid_df %>%
  filter(yr_max == 2019, method %in% c("LPDiD_RegYr_Bin03", "LPDiD_DLR_Bin03", "LPDiD_DLR_ContSize03")) %>%
  select(method, subset, horizon, est, se, t, p, n_treated) %>%
  mutate(across(c(est, se, t), ~round(.x, 4)), p = signif(p, 3)) %>%
  print(n = 50, width = 200)

# ==============================================================================
# PART 4: KILLER ATTACK 1(d) — DOWNSTREAM FUELS & NON-ELECTRIC CO2
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 4: KILLER ATTACK 1(d) — DIESEL, TOTAL TRANSPORT & NON-ELECTRIC CO2\n")
cat("==============================================================================\n")

down_ys <- c("log_MotorGas_pc", "log_Diesel_pc", "log_Trans_pc", "log_NonElec_CO2_pc")
down_rows <- list()
for (sp_d in list(
  list(nm = "Discovery_40st_98_16",    d = filter(p_all, !is_holdout, Year <= 2016), b = borders_disc),
  list(nm = "Full50_98_19_preCOVID",   d = filter(p_all, Year <= 2019),              b = borders_all),
  list(nm = "Full50_98_20_withCOVID",  d = filter(p_all, Year <= 2020),              b = borders_all),
  list(nm = "Full50_98_19_ExclAdVal6", d = filter(p_all, Year <= 2019, !(State %in% adval_core)),
       b = filter(borders_all, !(State1 %in% adval_core) & !(State2 %in% adval_core)))
)) {
  ps <- build_pair_stack(sp_d$b, sp_d$d)
  for (y in down_ys) {
    for (x in c("GasTax_lag1", "cum_stat_hike_lag1")) {
      m_ry  <- safe_feols(as.formula(sprintf("%s ~ %s + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year", y, x)), sp_d$d, vcov = ~State)
      m_dlr <- safe_feols(as.formula(sprintf("%s ~ %s + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year", y, x)), ps, weights = ~w_invdeg, vcov = ~State + PairID)
      down_rows[[length(down_rows) + 1]] <- extract_term(m_ry,  x, list(sample = sp_d$nm, outcome = y, spec = "TWFE_RegYr"))
      down_rows[[length(down_rows) + 1]] <- extract_term(m_dlr, x, list(sample = sp_d$nm, outcome = y, spec = "DLR_Weighted"))
    }
  }
}
down_df <- bind_rows(down_rows) %>% select(sample, outcome, spec, term, est, se, t, p, n)
write_csv(down_df, file.path(out_dir, "kill_w1_w1a_downstream_fuels_co2.csv"))

down_df %>%
  filter(sample %in% c("Discovery_40st_98_16", "Full50_98_19_preCOVID", "Full50_98_20_withCOVID")) %>%
  mutate(across(c(est, se, t), ~round(.x, 4)), p = signif(p, 3)) %>%
  print(n = 60, width = 200)

# ==============================================================================
# PART 5: CLAIM W1b — SECTORAL PRICES VS UTILITY EFFICIENCY MANDATES (ALL SPLITS)
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 5: CLAIM W1b — RES ELEC & IND GAS PRICES VS EFFICIENCY MANDATES (ALL SPLITS)\n")
cat("==============================================================================\n")

w1b_rows <- list()

# Define W1b outcome-predictor sets
w1b_sets <- list(
  list(y = "log_Elec_Res_pc", preds = c("log_Price_Elec_Res_L1", "EERS_target_L1", "elec_decoup_L1", "w_ee_21_L1", "climate_irt_L1", "RPS_binding_L1")),
  list(y = "log_Gas_Ind_pc",  preds = c("log_Price_Gas_Ind_L1",  "EERS_target_L1", "gas_decoup_L1",  "w_ee_21_L1", "climate_irt_L1", "RPS_binding_L1"))
)

splits_w1b <- list(
  list(name = "1_Discovery_40st_98_16",    p = filter(p_all, !is_holdout, Year <= 2016), b = borders_disc),
  list(name = "2a_HoldoutA_10st_98_16",    p = filter(p_all,  is_holdout, Year <= 2016), b = NULL),
  list(name = "2b_HoldoutA_10st_98_19",    p = filter(p_all,  is_holdout, Year <= 2019), b = NULL),
  list(name = "2c_HoldoutA_35pairs_98_19", p = filter(p_all, Year <= 2019),              b = borders_hold),
  list(name = "3a_HoldoutB_50st_17_19",    p = filter(p_all, Year >= 2017, Year <= 2019), b = borders_all),
  list(name = "3b_HoldoutB_50st_17_20",    p = filter(p_all, Year >= 2017, Year <= 2020), b = borders_all),
  list(name = "4a_Full50_98_19_preCOVID",  p = filter(p_all, Year <= 2019),              b = borders_all),
  list(name = "4b_Full50_98_20_withCOVID", p = filter(p_all, Year <= 2020),              b = borders_all),
  list(name = "4c_Full48_NoAKHI_98_19",    p = filter(p_all, Year <= 2019, !(State %in% c("AK", "HI"))), b = NULL)
)

for (wset in w1b_sets) {
  yv <- wset$y
  for (sp in splits_w1b) {
    d_p <- sp$p
    ps  <- if (!is.null(sp$b)) build_pair_stack(sp$b, d_p) else NULL
    for (x in wset$preds) {
      sd_x <- sd(d_p[[x]], na.rm = TRUE)
      if (!grepl("35pairs", sp$name)) {
        f_twfe  <- as.formula(sprintf("%s ~ %s + CDD_z + HDD_z + log_RealGDP_pc | State + Year", yv, x))
        f_regyr <- as.formula(sprintf("%s ~ %s + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year", yv, x))
        f_trend <- as.formula(sprintf("%s ~ %s + CDD_z + HDD_z + log_RealGDP_pc | State[Year] + Year", yv, x))
        f_tr_ry <- as.formula(sprintf("%s ~ %s + CDD_z + HDD_z + log_RealGDP_pc | State[Year] + CensusRegion^Year", yv, x))
        w1b_rows[[length(w1b_rows) + 1]] <- extract_term(safe_feols(f_twfe,  d_p, vcov = ~State), x, list(outcome = yv, split = sp$name, spec = "TWFE_StYr", sd_x = sd_x))
        w1b_rows[[length(w1b_rows) + 1]] <- extract_term(safe_feols(f_regyr, d_p, vcov = ~State), x, list(outcome = yv, split = sp$name, spec = "TWFE_RegYr", sd_x = sd_x))
        if (!grepl("HoldoutB", sp$name)) {
          w1b_rows[[length(w1b_rows) + 1]] <- extract_term(safe_feols(f_trend, d_p, vcov = ~State), x, list(outcome = yv, split = sp$name, spec = "TWFE_StTrend", sd_x = sd_x))
          w1b_rows[[length(w1b_rows) + 1]] <- extract_term(safe_feols(f_tr_ry, d_p, vcov = ~State), x, list(outcome = yv, split = sp$name, spec = "TWFE_StTrend_RegYr", sd_x = sd_x))
        }
      }
      if (!is.null(ps)) {
        f_dlr   <- as.formula(sprintf("%s ~ %s + CDD_z + HDD_z + log_RealGDP_pc | PairID^State + PairID^Year", yv, x))
        f_dlrtr <- as.formula(sprintf("%s ~ %s + CDD_z + HDD_z + log_RealGDP_pc | PairID^State + PairID^Year + State[Year]", yv, x))
        w1b_rows[[length(w1b_rows) + 1]] <- extract_term(safe_feols(f_dlr, ps, weights = ~w_invdeg, vcov = ~State + PairID), x,
          list(outcome = yv, split = sp$name, spec = "DLR_Weighted", sd_x = sd_x))
        if (!grepl("HoldoutB", sp$name)) {
          w1b_rows[[length(w1b_rows) + 1]] <- extract_term(safe_feols(f_dlrtr, ps, weights = ~w_invdeg, vcov = ~State + PairID), x,
            list(outcome = yv, split = sp$name, spec = "DLR_Weighted_StTrend", sd_x = sd_x))
        }
      }
    }
  }
}

# Period interactions in Full 50 (1998-2020) for Holdout B check (prices in 1998-2016 vs 2017-2019 vs 2020)
p_era <- p_all %>% mutate(era = case_when(Year <= 2016 ~ "1_1998_2016", Year <= 2019 ~ "2_2017_2019", TRUE ~ "3_2020_COVID"))
for (pair_e in list(c("log_Elec_Res_pc", "log_Price_Elec_Res_L1"), c("log_Gas_Ind_pc", "log_Price_Gas_Ind_L1"))) {
  yv <- pair_e[1]; xv <- pair_e[2]
  m_e_ry <- feols(as.formula(sprintf("%s ~ i(era, %s) + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year", yv, xv)), data = p_era, vcov = ~State)
  m_e_tr <- feols(as.formula(sprintf("%s ~ i(era, %s) + CDD_z + HDD_z + log_RealGDP_pc | State[Year] + Year", yv, xv)), data = p_era, vcov = ~State)
  for (nm in rownames(coeftable(m_e_ry))[grepl("era::", rownames(coeftable(m_e_ry)))]) {
    w1b_rows[[length(w1b_rows) + 1]] <- extract_term(m_e_ry, nm, list(outcome = yv, split = "4d_Full50_EraInteract", spec = "TWFE_RegYr", sd_x = sd(p_all[[xv]], na.rm = TRUE)))
    w1b_rows[[length(w1b_rows) + 1]] <- extract_term(m_e_tr, nm, list(outcome = yv, split = "4d_Full50_EraInteract", spec = "TWFE_StTrend", sd_x = sd(p_all[[xv]], na.rm = TRUE)))
  }
}

# Also First-Differences in Holdout B (2017-2019 & 2017-2020) for lagged price change!
p_fd_b <- p_all %>% group_by(State) %>%
  mutate(d_P_ER_L1 = lag(d_log_Price_ElecRes, 1), d_P_GI_L1 = lag(d_log_Price_GasInd, 1)) %>% ungroup()
for (yr_tag in c("17_19", "17_20")) {
  dsub <- if (yr_tag == "17_19") filter(p_fd_b, Year >= 2017, Year <= 2019) else filter(p_fd_b, Year >= 2017, Year <= 2020)
  m1 <- safe_feols(d_log_Elec_Res_pc ~ d_P_ER_L1 + d_CDD_z + d_HDD_z + d_log_GDP_pc | CensusRegion^Year, dsub, vcov = ~State)
  m2 <- safe_feols(d_log_Gas_Ind_pc  ~ d_P_GI_L1 + d_CDD_z + d_HDD_z + d_log_GDP_pc | CensusRegion^Year, dsub, vcov = ~State)
  w1b_rows[[length(w1b_rows) + 1]] <- extract_term(m1, "d_P_ER_L1", list(outcome = "log_Elec_Res_pc", split = paste0("3c_HoldoutB_FD_", yr_tag), spec = "FD_RegYr", sd_x = sd(dsub$d_P_ER_L1, na.rm = TRUE)))
  w1b_rows[[length(w1b_rows) + 1]] <- extract_term(m2, "d_P_GI_L1", list(outcome = "log_Gas_Ind_pc",  split = paste0("3c_HoldoutB_FD_", yr_tag), spec = "FD_RegYr", sd_x = sd(dsub$d_P_GI_L1, na.rm = TRUE)))
}

w1b_splits_df <- bind_rows(w1b_rows) %>%
  mutate(
    pct_per_1sd = 100 * est * sd_x,
    ci90_1sd_lo = 100 * ci90_lo * sd_x,
    ci90_1sd_hi = 100 * ci90_hi * sd_x,
    tost_1pct_1sd = abs(ci90_1sd_lo) < 1 & abs(ci90_1sd_hi) < 1,
    tost_2pct_1sd = abs(ci90_1sd_lo) < 2 & abs(ci90_1sd_hi) < 2,
    tost_3pct_1sd = abs(ci90_1sd_lo) < 3 & abs(ci90_1sd_hi) < 3
  ) %>%
  select(outcome, split, spec, term, est, se, t, p, ci90_lo, ci90_hi, sd_x, pct_per_1sd, ci90_1sd_lo, ci90_1sd_hi, tost_1pct_1sd, tost_2pct_1sd, tost_3pct_1sd, n)

write_csv(w1b_splits_df, file.path(out_dir, "kill_w1_w1b_splits_prices_vs_mandates.csv"))

cat("--- W1b Lagged Prices Across ALL Splits (Elec Res & Gas Ind) ---\n")
w1b_splits_df %>%
  filter(grepl("Price|d_P_", term), spec %in% c("TWFE_RegYr", "TWFE_StTrend", "DLR_Weighted", "DLR_Weighted_StTrend", "FD_RegYr")) %>%
  select(outcome, split, spec, term, est, se, t, p, n) %>%
  mutate(across(c(est, se, t), ~round(.x, 4)), p = signif(p, 3)) %>%
  print(n = 80, width = 220)

cat("\n--- W1b Utility Efficiency Mandates TOST Equivalence (Full 50 Pre-COVID 98-19, 107 Border Pairs & State[Year]) ---\n")
w1b_splits_df %>%
  filter(outcome == "log_Elec_Res_pc", split == "4a_Full50_98_19_preCOVID",
         spec %in% c("TWFE_RegYr", "TWFE_StTrend", "DLR_Weighted", "DLR_Weighted_StTrend")) %>%
  select(spec, term, est, se, t, p, pct_per_1sd, ci90_1sd_lo, ci90_1sd_hi, tost_1pct_1sd, tost_2pct_1sd) %>%
  mutate(across(c(est, se, t, pct_per_1sd, ci90_1sd_lo, ci90_1sd_hi), ~round(.x, 3)), p = signif(p, 3)) %>%
  print(n = 40, width = 220)

# ==============================================================================
# PART 6: KILLER ATTACK 2(b) — DIVISION BIAS, L2/L3, LEAD-LAG, 3-YR DIFFS, IV
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 6: KILLER ATTACK 2(b) — DIVISION BIAS, DYNAMICS, 3-YR DIFFS & SUPPLY IV\n")
cat("==============================================================================\n")

d98_19 <- filter(p_all, Year <= 2019)
d98_20 <- filter(p_all, Year <= 2020)
ps98_19 <- build_pair_stack(borders_all, d98_19)

dyn_rows <- list()

for (pair_d in list(
  list(y = "log_Elec_Res_pc", p = "log_Price_Elec_Res"),
  list(y = "log_Gas_Ind_pc",  p = "log_Price_Gas_Ind")
)) {
  yv <- pair_d$y; pv <- pair_d$p
  # 6.1 Individual lags: t, L1, L2, L3 across RegYr, StTrend, DLR, DLR+StTrend (Full 50, 98-19)
  for (lag_s in c("", "_L1", "_L2", "_L3")) {
    xv <- paste0(pv, lag_s)
    lag_lbl <- if (lag_s == "") "t0" else sub("^_", "", lag_s)
    m_ry   <- safe_feols(as.formula(sprintf("%s ~ %s + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year", yv, xv)), d98_19, vcov = ~State)
    m_tr   <- safe_feols(as.formula(sprintf("%s ~ %s + CDD_z + HDD_z + log_RealGDP_pc | State[Year] + Year", yv, xv)), d98_19, vcov = ~State)
    m_dlr  <- safe_feols(as.formula(sprintf("%s ~ %s + CDD_z + HDD_z + log_RealGDP_pc | PairID^State + PairID^Year", yv, xv)), ps98_19, weights = ~w_invdeg, vcov = ~State + PairID)
    m_dlrt <- safe_feols(as.formula(sprintf("%s ~ %s + CDD_z + HDD_z + log_RealGDP_pc | PairID^State + PairID^Year + State[Year]", yv, xv)), ps98_19, weights = ~w_invdeg, vcov = ~State + PairID)
    dyn_rows[[length(dyn_rows) + 1]] <- extract_term(m_ry,   xv, list(outcome = yv, block = "IndivLag_98_19", spec = "TWFE_RegYr", lag_tag = lag_lbl))
    dyn_rows[[length(dyn_rows) + 1]] <- extract_term(m_tr,   xv, list(outcome = yv, block = "IndivLag_98_19", spec = "TWFE_StTrend", lag_tag = lag_lbl))
    dyn_rows[[length(dyn_rows) + 1]] <- extract_term(m_dlr,  xv, list(outcome = yv, block = "IndivLag_98_19", spec = "DLR_Weighted", lag_tag = lag_lbl))
    dyn_rows[[length(dyn_rows) + 1]] <- extract_term(m_dlrt, xv, list(outcome = yv, block = "IndivLag_98_19", spec = "DLR_StTrend", lag_tag = lag_lbl))
  }
  
  # 6.2 Simultaneous Distributed Lead-Lag (L2 + L1 + t + F1 + F2) AND (L2 + L1 + F1 + F2 without t0!)
  terms5 <- paste0(pv, c("_L2", "_L1", "", "_F1", "_F2"))
  terms4 <- paste0(pv, c("_L2", "_L1", "_F1", "_F2"))
  for (blk_info in list(
    list(blk = "Simul_5LeadLag_98_19", trms = terms5),
    list(blk = "Simul_4NoT0_98_19",    trms = terms4)
  )) {
    rhs <- paste(blk_info$trms, collapse = " + ")
    m_ry  <- safe_feols(as.formula(sprintf("%s ~ %s + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year", yv, rhs)), d98_19, vcov = ~State)
    m_tr  <- safe_feols(as.formula(sprintf("%s ~ %s + CDD_z + HDD_z + log_RealGDP_pc | State[Year] + Year", yv, rhs)), d98_19, vcov = ~State)
    m_dlr <- safe_feols(as.formula(sprintf("%s ~ %s + CDD_z + HDD_z + log_RealGDP_pc | PairID^State + PairID^Year", yv, rhs)), ps98_19, weights = ~w_invdeg, vcov = ~State + PairID)
    for (tr in blk_info$trms) {
      dyn_rows[[length(dyn_rows) + 1]] <- extract_term(m_ry,  tr, list(outcome = yv, block = blk_info$blk, spec = "TWFE_RegYr"))
      dyn_rows[[length(dyn_rows) + 1]] <- extract_term(m_tr,  tr, list(outcome = yv, block = blk_info$blk, spec = "TWFE_StTrend"))
      dyn_rows[[length(dyn_rows) + 1]] <- extract_term(m_dlr, tr, list(outcome = yv, block = blk_info$blk, spec = "DLR_Weighted"))
    }
  }
  
  # 6.3 Non-overlapping 3-year differences (1998->2001, 2001->2004, ..., 2016->2019)
  # Test BOTH: (i) contemporaneous d3_Q ~ d3_P, (ii) 1-yr shifted d3_Q_{t+1} ~ d3_P_t (zero shared year!), (iii) full 3-yr lagged d3_Q_t ~ d3_P_{t-3}
  d3 <- d98_19 %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(
      d3_y       = .data[[yv]] - lag(.data[[yv]], 3),
      d3_y_lead1 = lead(.data[[yv]], 1) - lag(.data[[yv]], 2), # (t+1) - (t-2) vs P_t - P_{t-3}: NO shared year!
      d3_p       = .data[[pv]] - lag(.data[[pv]], 3),
      d3_p_lag3  = lag(d3_p, 3),
      d3_gdp     = log_RealGDP_pc - lag(log_RealGDP_pc, 3),
      d3_cdd     = CDD_z - lag(CDD_z, 3),
      d3_hdd     = HDD_z - lag(HDD_z, 3)
    ) %>%
    ungroup() %>%
    filter(Year %in% c(2001, 2004, 2007, 2010, 2013, 2016, 2019))
  
  m_3c <- safe_feols(d3_y       ~ d3_p      + d3_gdp + d3_cdd + d3_hdd | CensusRegion^Year, d3, vcov = ~State)
  m_3s <- safe_feols(d3_y_lead1 ~ d3_p      + d3_gdp + d3_cdd + d3_hdd | CensusRegion^Year, d3, vcov = ~State)
  m_3l <- safe_feols(d3_y       ~ d3_p_lag3 + d3_gdp + d3_cdd + d3_hdd | CensusRegion^Year, d3, vcov = ~State)
  m_3c_fe <- safe_feols(d3_y       ~ d3_p      + d3_gdp + d3_cdd + d3_hdd | State + CensusRegion^Year, d3, vcov = ~State)
  m_3s_fe <- safe_feols(d3_y_lead1 ~ d3_p      + d3_gdp + d3_cdd + d3_hdd | State + CensusRegion^Year, d3, vcov = ~State)
  dyn_rows[[length(dyn_rows) + 1]] <- extract_term(m_3c,    "d3_p",      list(outcome = yv, block = "NonOverlap3YrDiff", spec = "Contemp_RegYr"))
  dyn_rows[[length(dyn_rows) + 1]] <- extract_term(m_3s,    "d3_p",      list(outcome = yv, block = "NonOverlap3YrDiff", spec = "Shift1Yr_NoSharedYr_RegYr"))
  dyn_rows[[length(dyn_rows) + 1]] <- extract_term(m_3l,    "d3_p_lag3", list(outcome = yv, block = "NonOverlap3YrDiff", spec = "Lag3Yr_RegYr"))
  dyn_rows[[length(dyn_rows) + 1]] <- extract_term(m_3c_fe, "d3_p",      list(outcome = yv, block = "NonOverlap3YrDiff", spec = "Contemp_StRegYr"))
  dyn_rows[[length(dyn_rows) + 1]] <- extract_term(m_3s_fe, "d3_p",      list(outcome = yv, block = "NonOverlap3YrDiff", spec = "Shift1Yr_NoSharedYr_StRegYr"))
}

# 6.4 Supply-Shifter / Cross-Sector Price IVs (Zero Division Bias!)
# (a) Residential Electricity: instrument log_Price_Elec_Res(_L1) with Fuel Input Prices AND Bartik Fuel Shift-Share!
iv_w1b_specs <- list(
  list(y = "log_Elec_Res_pc", nm = "IV_FuelInput_t0_RegYr",  fml = log_Elec_Res_pc ~ CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year | log_Price_Elec_Res ~ log_Price_Gas_Elec + log_Price_Coal_Elec, trm = "fit_log_Price_Elec_Res"),
  list(y = "log_Elec_Res_pc", nm = "IV_FuelInput_L1_RegYr",  fml = log_Elec_Res_pc ~ CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year | log_Price_Elec_Res_L1 ~ log_Price_Gas_Elec_L1 + log_Price_Coal_Elec_L1, trm = "fit_log_Price_Elec_Res_L1"),
  list(y = "log_Elec_Res_pc", nm = "IV_BartikFuel_L1_RegYr", fml = log_Elec_Res_pc ~ CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year | log_Price_Elec_Res_L1 ~ bartik_gas_elec_L1 + bartik_coal_elec_L1, trm = "fit_log_Price_Elec_Res_L1"),
  list(y = "log_Elec_Res_pc", nm = "IV_IndElecPrice_L1_RegYr", fml = log_Elec_Res_pc ~ CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year | log_Price_Elec_Res_L1 ~ lag_P_Elec_Ind, trm = "fit_log_Price_Elec_Res_L1"),
  # (b) Industrial Gas: instrument log_Price_Gas_Ind(_L1) with Electric-Utility Gas Price & Residential Gas Price (disjoint denominators!)
  list(y = "log_Gas_Ind_pc",  nm = "IV_ElecGasPrice_t0_RegYr", fml = log_Gas_Ind_pc ~ CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year | log_Price_Gas_Ind ~ log_Price_Gas_Elec + log_Price_Gas_Res, trm = "fit_log_Price_Gas_Ind"),
  list(y = "log_Gas_Ind_pc",  nm = "IV_ElecGasPrice_L1_RegYr", fml = log_Gas_Ind_pc ~ CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year | log_Price_Gas_Ind_L1 ~ log_Price_Gas_Elec_L1 + log_Price_Gas_Res_L1, trm = "fit_log_Price_Gas_Ind_L1"),
  list(y = "log_Gas_Ind_pc",  nm = "IV_ElecGasPrice_L1_StTrend", fml = log_Gas_Ind_pc ~ CDD_z + HDD_z + log_RealGDP_pc | State[Year] + Year | log_Price_Gas_Ind_L1 ~ log_Price_Gas_Elec_L1 + log_Price_Gas_Res_L1, trm = "fit_log_Price_Gas_Ind_L1")
)

d98_19_iv <- d98_19 %>% group_by(State) %>% mutate(lag_P_Elec_Ind = lag(log_Price_Elec_Ind, 1)) %>% ungroup()
for (sp_iv in iv_w1b_specs) {
  m <- tryCatch(feols(sp_iv$fml, data = d98_19_iv, vcov = ~State), error = function(e) NULL)
  if (!is.null(m)) {
    f1 <- tryCatch(fitstat(m, "ivf")$ivf1$stat, error = function(e) NA_real_)
    dyn_rows[[length(dyn_rows) + 1]] <- extract_term(m, sp_iv$trm, list(outcome = sp_iv$y, block = "SupplyShifter_IV_98_19", spec = sp_iv$nm, iv_F = f1))
  }
}

dyn_df <- bind_rows(dyn_rows)
write_csv(dyn_df, file.path(out_dir, "kill_w1_w1b_division_bias_dynamics_iv.csv"))

cat("--- Individual Lags (t0, L1, L2, L3) on Full 50 (1998-2019) ---\n")
dyn_df %>%
  filter(block == "IndivLag_98_19") %>%
  select(outcome, spec, lag_tag, est, se, t, p) %>%
  mutate(across(c(est, se, t), ~round(.x, 4)), p = signif(p, 3)) %>%
  print(n = 40, width = 200)

cat("\n--- Simultaneous Distributed Lead-Lag (L2, L1, t0, F1, F2) on Full 50 (1998-2019) ---\n")
dyn_df %>%
  filter(block %in% c("Simul_5LeadLag_98_19", "Simul_4NoT0_98_19"), spec %in% c("TWFE_RegYr", "TWFE_StTrend", "DLR_Weighted")) %>%
  select(outcome, block, spec, term, est, se, t, p) %>%
  mutate(across(c(est, se, t), ~round(.x, 4)), p = signif(p, 3)) %>%
  print(n = 60, width = 200)

cat("\n--- Non-Overlapping 3-Year Differences & Supply-Shifter / Cross-Sector IVs (Full 50, 1998-2019) ---\n")
dyn_df %>%
  filter(block %in% c("NonOverlap3YrDiff", "SupplyShifter_IV_98_19")) %>%
  select(outcome, block, spec, term, est, se, t, p, iv_F, n) %>%
  mutate(across(c(est, se, t, iv_F), ~round(.x, 4)), p = signif(p, 3)) %>%
  print(n = 30, width = 200)

# ==============================================================================
# PART 7: BRUTAL STRESS SUITE — 50-STATE LOSO, 4-REGION LORO, B=500 RI, SENSEMAKR
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 7: 50-STATE LOSO, 4-REGION LORO, B=500 PERMUTATION RI, AND SENSEMAKR\n")
cat("==============================================================================\n")

# Helper for exact block-permutation RI (permutes entire state treatment trajectories across states!)
run_ri_twfe <- function(df_in, y_col, x_col, ctrls, fe_str, B = 500L, within_region = TRUE) {
  fml <- as.formula(sprintf("%s ~ %s + %s | %s", y_col, x_col, paste(ctrls, collapse = " + "), fe_str))
  m_obs <- feols(fml, data = df_in, vcov = ~State)
  b_obs <- unname(coef(m_obs)[x_col])
  t_obs <- unname(coeftable(m_obs)[x_col, 3])
  
  # Build wide state -> year treatment matrix
  st_meta <- df_in %>% distinct(State, CensusRegion) %>% arrange(State)
  x_map   <- df_in %>% select(State, Year, x_val = all_of(x_col))
  
  b_perm <- numeric(B)
  t_perm <- numeric(B)
  for (b in seq_len(B)) {
    if (within_region) {
      perm_map <- st_meta %>%
        group_by(CensusRegion) %>%
        mutate(Donor = sample(State)) %>%
        ungroup() %>%
        select(State, Donor)
    } else {
      perm_map <- st_meta %>% mutate(Donor = sample(State)) %>% select(State, Donor)
    }
    d_b <- df_in %>%
      select(-all_of(x_col)) %>%
      left_join(perm_map, by = "State") %>%
      left_join(x_map, by = c("Donor" = "State", "Year" = "Year")) %>%
      rename(!!x_col := x_val)
    mb <- suppressMessages(feols(fml, data = d_b, vcov = ~State))
    b_perm[b] <- unname(coef(mb)[x_col])
    t_perm[b] <- unname(coeftable(mb)[x_col, 3])
  }
  list(
    b_obs = b_obs, t_obs = t_obs,
    ri_p_b = (1 + sum(abs(b_perm) >= abs(b_obs), na.rm = TRUE)) / (B + 1),
    ri_p_t = (1 + sum(abs(t_perm) >= abs(t_obs), na.rm = TRUE)) / (B + 1),
    perm_sd_b = sd(b_perm, na.rm = TRUE)
  )
}

run_ri_dlr <- function(df_state, b_sub, y_col, x_col, ctrls, fe_str = "PairID^State + PairID^Year", B = 500L) {
  ps_obs <- build_pair_stack(b_sub, df_state)
  fml <- as.formula(sprintf("%s ~ %s + %s | %s", y_col, x_col, paste(ctrls, collapse = " + "), fe_str))
  m_obs <- feols(fml, data = ps_obs, weights = ~w_invdeg, vcov = ~State + PairID)
  b_obs <- unname(coef(m_obs)[x_col])
  t_obs <- unname(coeftable(m_obs)[x_col, 3])
  
  sts <- sort(unique(ps_obs$State))
  x_map <- df_state %>% filter(State %in% sts) %>% select(State, Year, x_val = all_of(x_col))
  # Pre-build base pair stack without x_col for speed!
  ps_base <- ps_obs %>% select(PairID, State, Partner, Year, w_invdeg, all_of(y_col), all_of(ctrls))
  
  b_perm <- numeric(B)
  t_perm <- numeric(B)
  for (b in seq_len(B)) {
    perm_df <- tibble(State = sts, Donor = sample(sts))
    ps_b <- ps_base %>%
      left_join(perm_df, by = "State") %>%
      left_join(x_map, by = c("Donor" = "State", "Year" = "Year")) %>%
      rename(!!x_col := x_val)
    mb <- suppressMessages(feols(fml, data = ps_b, weights = ~w_invdeg, vcov = ~State + PairID))
    b_perm[b] <- unname(coef(mb)[x_col])
    t_perm[b] <- unname(coeftable(mb)[x_col, 3])
  }
  list(
    b_obs = b_obs, t_obs = t_obs,
    ri_p_b = (1 + sum(abs(b_perm) >= abs(b_obs), na.rm = TRUE)) / (B + 1),
    ri_p_t = (1 + sum(abs(t_perm) >= abs(t_obs), na.rm = TRUE)) / (B + 1),
    perm_sd_b = sd(b_perm, na.rm = TRUE)
  )
}

# Helper for honest clustered-DoF sensemakr RV_q and RV_qa (using exact clustered t-stat and G-1 DoF)
calc_sensemakr <- function(t_stat, dof) {
  list(
    partial_r2 = unname(sensemakr::partial_r2(t_statistic = t_stat, dof = dof)),
    rv_q1      = unname(sensemakr::robustness_value(t_statistic = t_stat, dof = dof, q = 1, alpha = 1)),
    rv_qa05    = unname(sensemakr::robustness_value(t_statistic = t_stat, dof = dof, q = 1, alpha = 0.05))
  )
}

# Define core W1a & W1b targets for full stress suite (Pre-COVID 1998-2019 AND 1998-2020)
stress_specs <- list(
  # W1a: Motor Gas
  list(id = "W1a_GasTax_DLR_98_19",     type = "DLR",  yr = 2019, y = "log_MotorGas_pc", x = "GasTax_lag1",          ctrls = c("log_RealGDP_pc", "CDD_z", "HDD_z"), fe = "PairID^State + PairID^Year"),
  list(id = "W1a_StatHike_DLR_98_19",   type = "DLR",  yr = 2019, y = "log_MotorGas_pc", x = "cum_stat_hike_lag1",   ctrls = c("log_RealGDP_pc", "CDD_z", "HDD_z"), fe = "PairID^State + PairID^Year"),
  list(id = "W1a_GasTax_RegYr_98_19",   type = "TWFE", yr = 2019, y = "log_MotorGas_pc", x = "GasTax_lag1",          ctrls = c("log_RealGDP_pc", "CDD_z", "HDD_z"), fe = "State + CensusRegion^Year"),
  list(id = "W1a_StatHike_RegYr_98_19", type = "TWFE", yr = 2019, y = "log_MotorGas_pc", x = "cum_stat_hike_lag1",   ctrls = c("log_RealGDP_pc", "CDD_z", "HDD_z"), fe = "State + CensusRegion^Year"),
  list(id = "W1a_StatHike_DLR_98_20",   type = "DLR",  yr = 2020, y = "log_MotorGas_pc", x = "cum_stat_hike_lag1",   ctrls = c("log_RealGDP_pc", "CDD_z", "HDD_z"), fe = "PairID^State + PairID^Year"),
  # W1b: Elec Res & Gas Ind
  list(id = "W1b_ElecRes_RegYr_98_19",  type = "TWFE", yr = 2019, y = "log_Elec_Res_pc", x = "log_Price_Elec_Res_L1", ctrls = c("log_RealGDP_pc", "CDD_z", "HDD_z"), fe = "State + CensusRegion^Year"),
  list(id = "W1b_ElecRes_StTr_98_19",   type = "TWFE", yr = 2019, y = "log_Elec_Res_pc", x = "log_Price_Elec_Res_L1", ctrls = c("log_RealGDP_pc", "CDD_z", "HDD_z"), fe = "State[Year] + Year"),
  list(id = "W1b_ElecRes_DLR_98_19",    type = "DLR",  yr = 2019, y = "log_Elec_Res_pc", x = "log_Price_Elec_Res_L1", ctrls = c("log_RealGDP_pc", "CDD_z", "HDD_z"), fe = "PairID^State + PairID^Year"),
  list(id = "W1b_ElecRes_RegYr_98_20",  type = "TWFE", yr = 2020, y = "log_Elec_Res_pc", x = "log_Price_Elec_Res_L1", ctrls = c("log_RealGDP_pc", "CDD_z", "HDD_z"), fe = "State + CensusRegion^Year"),
  list(id = "W1b_GasInd_RegYr_98_19",   type = "TWFE", yr = 2019, y = "log_Gas_Ind_pc",  x = "log_Price_Gas_Ind_L1",  ctrls = c("log_RealGDP_pc", "CDD_z", "HDD_z"), fe = "State + CensusRegion^Year"),
  list(id = "W1b_GasInd_StTr_98_19",    type = "TWFE", yr = 2019, y = "log_Gas_Ind_pc",  x = "log_Price_Gas_Ind_L1",  ctrls = c("log_RealGDP_pc", "CDD_z", "HDD_z"), fe = "State[Year] + Year"),
  list(id = "W1b_GasInd_DLR_98_19",     type = "DLR",  yr = 2019, y = "log_Gas_Ind_pc",  x = "log_Price_Gas_Ind_L1",  ctrls = c("log_RealGDP_pc", "CDD_z", "HDD_z"), fe = "PairID^State + PairID^Year")
)

stress_rows <- list()
regs <- sort(unique(p_all$CensusRegion))

for (ss in stress_specs) {
  ds <- filter(p_all, Year <= ss$yr)
  fml <- as.formula(sprintf("%s ~ %s + %s | %s", ss$y, ss$x, paste(ss$ctrls, collapse = " + "), ss$fe))
  
  if (ss$type == "TWFE") {
    m_main <- feols(fml, data = ds, vcov = ~State)
    ct <- coeftable(m_main)[ss$x, ]
    sts <- sort(unique(ds$State))
    
    # 50-state LOSO
    loso_res <- map_dfr(sts, function(s) {
      m <- feols(fml, data = filter(ds, State != s), vcov = ~State)
      c1 <- coeftable(m)[ss$x, ]
      tibble(s = s, b = c1[1], t = c1[3], p = c1[4])
    })
    # 4-region LORO
    loro_res <- map_dfr(regs, function(r) {
      m <- feols(fml, data = filter(ds, CensusRegion != r), vcov = ~State)
      c1 <- coeftable(m)[ss$x, ]
      tibble(r = r, b = c1[1], t = c1[3], p = c1[4])
    })
    # B = 500 RI
    ri <- run_ri_twfe(ds, ss$y, ss$x, ss$ctrls, ss$fe, B = 500L, within_region = grepl("CensusRegion", ss$fe))
    dof_c <- length(sts) - 1L
    sm <- calc_sensemakr(ct[3], dof_c)
    
    stress_rows[[length(stress_rows) + 1]] <- tibble(
      spec_id = ss$id, est = ct[1], se = ct[2], t = ct[3], p = ct[4], n = nobs(m_main),
      loso_n = nrow(loso_res), loso_pass_p05 = sum(loso_res$p < 0.05 & sign(loso_res$b) == sign(ct[1])),
      loso_min_abs_t = min(abs(loso_res$t)), loso_worst = loso_res$s[which.min(abs(loso_res$t))],
      loso_b_min = min(loso_res$b), loso_b_max = max(loso_res$b),
      loro_pass_p05 = sum(loro_res$p < 0.05 & sign(loro_res$b) == sign(ct[1])),
      loro_min_abs_t = min(abs(loro_res$t)), loro_worst = loro_res$r[which.min(abs(loro_res$t))],
      ri_p_b = ri$ri_p_b, ri_p_t = ri$ri_p_t,
      sm_partial_r2 = sm$partial_r2, sm_RV_q1 = sm$rv_q1, sm_RV_qa05 = sm$rv_qa05, sm_dof = dof_c
    )
  } else {
    ps <- build_pair_stack(borders_all, ds)
    m_main <- feols(fml, data = ps, weights = ~w_invdeg, vcov = ~State + PairID)
    ct <- coeftable(m_main)[ss$x, ]
    sts <- sort(unique(ps$State))
    
    # 48-state border LOSO
    loso_res <- map_dfr(sts, function(s) {
      m <- feols(fml, data = filter(ps, State != s & Partner != s), weights = ~w_invdeg, vcov = ~State + PairID)
      c1 <- coeftable(m)[ss$x, ]
      tibble(s = s, b = c1[1], t = c1[3], p = c1[4])
    })
    # 4-region LORO
    loro_res <- map_dfr(regs, function(r) {
      m <- feols(fml, data = filter(ps, CensusRegion != r & PartnerRegion != r), weights = ~w_invdeg, vcov = ~State + PairID)
      c1 <- coeftable(m)[ss$x, ]
      tibble(r = r, b = c1[1], t = c1[3], p = c1[4])
    })
    # B = 500 RI
    ri <- run_ri_dlr(ds, borders_all, ss$y, ss$x, ss$ctrls, ss$fe, B = 500L)
    dof_c <- length(sts) - 1L
    sm <- calc_sensemakr(ct[3], dof_c)
    
    stress_rows[[length(stress_rows) + 1]] <- tibble(
      spec_id = ss$id, est = ct[1], se = ct[2], t = ct[3], p = ct[4], n = nobs(m_main),
      loso_n = nrow(loso_res), loso_pass_p05 = sum(loso_res$p < 0.05 & sign(loso_res$b) == sign(ct[1])),
      loso_min_abs_t = min(abs(loso_res$t)), loso_worst = loso_res$s[which.min(abs(loso_res$t))],
      loso_b_min = min(loso_res$b), loso_b_max = max(loso_res$b),
      loro_pass_p05 = sum(loro_res$p < 0.05 & sign(loro_res$b) == sign(ct[1])),
      loro_min_abs_t = min(abs(loro_res$t)), loro_worst = loro_res$r[which.min(abs(loro_res$t))],
      ri_p_b = ri$ri_p_b, ri_p_t = ri$ri_p_t,
      sm_partial_r2 = sm$partial_r2, sm_RV_q1 = sm$rv_q1, sm_RV_qa05 = sm$rv_qa05, sm_dof = dof_c
    )
  }
  cat(sprintf("  [DONE] %s: b=%.4f (t=%.2f) | LOSO=%d/%d (min|t|=%.2f, %s) | LORO=%d/4 (min|t|=%.2f, %s) | RI p=%.4f | RV_q=%.3f, RV_qa=%.3f\n",
              ss$id, ct[1], ct[3],
              tail(stress_rows, 1)[[1]]$loso_pass_p05, tail(stress_rows, 1)[[1]]$loso_n,
              tail(stress_rows, 1)[[1]]$loso_min_abs_t, tail(stress_rows, 1)[[1]]$loso_worst,
              tail(stress_rows, 1)[[1]]$loro_pass_p05, tail(stress_rows, 1)[[1]]$loro_min_abs_t, tail(stress_rows, 1)[[1]]$loro_worst,
              ri$ri_p_b, sm$rv_q1, sm$rv_qa05))
}

stress_df <- bind_rows(stress_rows)
write_csv(stress_df, file.path(out_dir, "kill_w1_stress_loso_loro_ri_sensemakr.csv"))

cat("\n=== FULL STRESS TABLE SUMMARY ===\n")
stress_df %>%
  select(spec_id, est, t, p, loso_pass_p05, loso_n, loso_worst, loro_pass_p05, loro_worst, ri_p_b, ri_p_t, sm_RV_q1, sm_RV_qa05) %>%
  mutate(across(c(est, t, ri_p_b, ri_p_t, sm_RV_q1, sm_RV_qa05), ~round(.x, 4)), p = signif(p, 3)) %>%
  print(n = 20, width = 220)

cat("\n=== ALL W1 KILL-TEST ANALYSES COMPLETE ===\n")
