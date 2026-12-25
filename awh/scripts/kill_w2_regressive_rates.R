#!/usr/bin/env Rscript
# ==============================================================================
# HOSTILE REVIEWER 2 — KILL-TEST BRANCH W2
# Industrial Carve-Outs & Regressive Rate-Shifting:
#   W2a: EERS -> Regressive Rate-Shifting (Res/Ind Ratio & Ind Price)
#        AND Cross-Border Electric CO2 Reduction + 3-Way Decomp & ELISB Imports
#   W2b: Public Benefit Funds (PBF) -> Household Cost-Shifting
#   W2c: UnifiedRep_lag1 x Base_Mfg_Share -> Res/Ind Ratio & Ind Price
#
# UNLOCKED HOLDOUTS:
#   - Holdout A: 10 unseen states (AZ, DE, HI, MS, NH, NY, OH, OR, SC, WI)
#                + 35 holdout-touching border pairs
#   - Holdout B: Later waves (2017-2020)
#   - Full Sample: 50 states x 1998-2020 (N = 1,150), 107 contiguous border pairs
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999, width = 160)
setFixest_notes(FALSE)
set.seed(20261225)

data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
out_dir   <- "awh/outputs"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# ==============================================================================
# HELPER FUNCTIONS
# ==============================================================================
extract_term <- function(mod, term, label = "", extra = list()) {
  if (is.null(mod)) return(tibble())
  ct <- tryCatch(coeftable(mod), error = function(e) NULL)
  if (is.null(ct) || !(term %in% rownames(ct))) return(tibble())
  out <- tibble(
    label = label,
    term  = term,
    est   = unname(ct[term, 1]),
    se    = unname(ct[term, 2]),
    t     = unname(ct[term, 3]),
    p     = unname(ct[term, 4]),
    n     = nobs(mod)
  )
  for (nm in names(extra)) out[[nm]] <- extra[[nm]]
  out
}

build_pair_stack <- function(df, borders_sub, state_reg_tbl) {
  adj <- bind_rows(
    borders_sub %>% transmute(PairID, State = State1, Partner = State2),
    borders_sub %>% transmute(PairID, State = State2, Partner = State1)
  )
  deg <- adj %>% count(State, name = "n_nbrs")
  adj %>%
    left_join(deg, by = "State") %>%
    mutate(w_invdeg = 1 / n_nbrs) %>%
    inner_join(df, by = "State", relationship = "many-to-many") %>%
    left_join(state_reg_tbl %>% rename(PartnerRegion = CensusRegion), by = c("Partner" = "State"))
}

build_pair_diff <- function(df, borders_sub) {
  # Exact pair-differenced panel (State1 - State2) for native lm()/sensemakr
  vcols <- c(
    "log_Elec_ResInd_Ratio", "log_Price_Elec_Ind", "log_Price_Elec_Res",
    "log_Elec_CO2_pc", "comp1_log_CO2_per_MWh", "comp2_log_GenToSales",
    "comp3_log_Sales_pc", "NetElecImport_Share_ELISB",
    "EERS_bin_lag1", "EERS_target_lag1", "pbf_lag1",
    "UtilityDereg", "RPS_binding", "w4_electric_decoupling_21",
    "Gas_Coal_PriceRatio_imp", "Gas_Coal_NA", "log_RGDPpc", "CDD_z", "HDD_z",
    "UnifiedRep_lag1", "UnifiedRep_x_Mfg"
  )
  d1 <- df %>% select(State, Year, all_of(vcols))
  d2 <- df %>% select(State, Year, all_of(vcols))
  out <- borders_sub %>%
    inner_join(d1, by = c("State1" = "State"), relationship = "many-to-many") %>%
    inner_join(d2, by = c("State2" = "State", "Year" = "Year"), suffix = c("_1", "_2"))
  for (v in vcols) {
    out[[paste0("d_", v)]] <- out[[paste0(v, "_1")]] - out[[paste0(v, "_2")]]
  }
  out %>% select(PairID, State1, State2, Year, starts_with("d_"))
}

# Clean-control LP-DiD (Dube et al. 2023) at state level or border-pair level
run_lpdid <- function(df, y_col, d_col, ctrl_rhs = NULL, horizons = c(-4, -3, -2, 0, 1, 2, 3, 4, 5),
                      is_pair = FALSE, weighted = TRUE, label = "") {
  # Expect df has State, Year, y_col, d_col (and PairID, Partner, w_invdeg if is_pair)
  # First compute lead/lag columns cleanly on state-year level
  if (!is_pair) {
    base <- df %>%
      arrange(State, Year) %>%
      group_by(State) %>%
      mutate(
        D_curr = .data[[d_col]],
        D_lag1 = lag(D_curr, 1),
        dD     = D_curr - D_lag1,
        Y_lag1 = lag(.data[[y_col]], 1)
      ) %>%
      ungroup()
    res <- map_dfr(horizons, function(h) {
      sub <- base %>%
        arrange(State, Year) %>%
        group_by(State) %>%
        mutate(
          Y_h  = if (h >= 0) lead(.data[[y_col]], h) else lag(.data[[y_col]], -h),
          D_end = if (h >= 0) lead(D_curr, h) else D_curr,
          # Also check no treatment in between for clean controls
          dY_h = Y_h - Y_lag1
        ) %>%
        ungroup() %>%
        filter(!is.na(dY_h), !is.na(dD)) %>%
        filter(
          # Treated switcher entering at t (and still treated at t+h if h>=0)
          (dD == 1 & D_lag1 == 0 & (if (h >= 0) D_end == 1 else TRUE)) |
          # Clean never/not-yet-treated control (untreated at t-1, t, and t+max(h,0))
          (dD == 0 & D_lag1 == 0 & D_curr == 0 & D_end == 0)
        )
      if (nrow(sub) < 30 || sum(sub$dD == 1) < 3) {
        return(tibble(label = label, horizon = h, est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_,
                      n = nrow(sub), n_treated = sum(sub$dD == 1)))
      }
      rhs <- paste(c("dD", ctrl_rhs), collapse = " + ")
      f <- as.formula(paste0("dY_h ~ ", rhs, " | Year"))
      m <- tryCatch(feols(f, data = sub, cluster = ~State), error = function(e) NULL)
      if (is.null(m) || !("dD" %in% names(coef(m)))) {
        return(tibble(label = label, horizon = h, est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_,
                      n = nrow(sub), n_treated = sum(sub$dD == 1)))
      }
      ct <- coeftable(m)
      tibble(label = label, horizon = h, est = ct["dD", 1], se = ct["dD", 2],
             t = ct["dD", 3], p = ct["dD", 4], n = nobs(m), n_treated = sum(sub$dD == 1))
    })
    return(res)
  } else {
    # Border-pair LP-DiD: compute state-level long differences first, then join onto pairs!
    # Keep pairs where at least one side is clean treated (dD==1) and partner is clean untreated, OR both clean untreated
    st_df <- df %>%
      select(-any_of(c("PairID", "Partner", "w_invdeg", "n_nbrs", "PartnerRegion"))) %>%
      distinct(State, Year, .keep_all = TRUE) %>%
      arrange(State, Year) %>%
      group_by(State) %>%
      mutate(
        D_curr = .data[[d_col]],
        D_lag1 = lag(D_curr, 1),
        dD     = D_curr - D_lag1,
        Y_lag1 = lag(.data[[y_col]], 1)
      ) %>%
      ungroup()
    pairs_only <- df %>% distinct(PairID, State, Partner, w_invdeg)
    res <- map_dfr(horizons, function(h) {
      st_h <- st_df %>%
        arrange(State, Year) %>%
        group_by(State) %>%
        mutate(
          Y_h   = if (h >= 0) lead(.data[[y_col]], h) else lag(.data[[y_col]], -h),
          D_end = if (h >= 0) lead(D_curr, h) else D_curr,
          dY_h  = Y_h - Y_lag1,
          is_clean_tr  = (dD == 1 & D_lag1 == 0 & (if (h >= 0) D_end == 1 else TRUE)),
          is_clean_ctl = (dD == 0 & D_lag1 == 0 & D_curr == 0 & D_end == 0)
        ) %>%
        ungroup()
      sub <- pairs_only %>%
        inner_join(st_h, by = "State", relationship = "many-to-many") %>%
        left_join(
          st_h %>% select(Partner = State, Year, p_clean_tr = is_clean_tr, p_clean_ctl = is_clean_ctl),
          by = c("Partner", "Year")
        ) %>%
        filter(!is.na(dY_h), !is.na(dD)) %>%
        filter((is_clean_tr & p_clean_ctl) | (is_clean_ctl & (p_clean_tr | p_clean_ctl)))
      n_tr <- sum(sub$is_clean_tr, na.rm = TRUE)
      if (nrow(sub) < 40 || n_tr < 3) {
        return(tibble(label = label, horizon = h, est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_,
                      n = nrow(sub), n_treated = n_tr))
      }
      rhs <- paste(c("dD", ctrl_rhs), collapse = " + ")
      f <- as.formula(paste0("dY_h ~ ", rhs, " | PairID^Year"))
      m <- tryCatch(
        if (weighted) feols(f, data = sub, weights = ~w_invdeg, cluster = ~State + PairID)
        else feols(f, data = sub, cluster = ~State + PairID),
        error = function(e) NULL
      )
      if (is.null(m) || !("dD" %in% names(coef(m)))) {
        return(tibble(label = label, horizon = h, est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_,
                      n = nrow(sub), n_treated = n_tr))
      }
      ct <- coeftable(m)
      tibble(label = label, horizon = h, est = ct["dD", 1], se = ct["dD", 2],
             t = ct["dD", 3], p = ct["dD", 4], n = nobs(m), n_treated = n_tr)
    })
    return(res)
  }
}

# ==============================================================================
# MODULE 0: LOAD DATA, CONSTRUCT VARIABLES, EXACT IDENTITY & SWITCHER CENSUS
# ==============================================================================
cat("================================================================================\n")
cat("MODULE 0: DATA AUDIT, SWITCHER CENSUS & EXACT 3-WAY CO2 IDENTITY\n")
cat("================================================================================\n")

raw <- readRDS(file.path(data_root, "master_panel_v2.rds"))
borders_all <- read.csv(file.path(data_root, "state_borders.csv"), stringsAsFactors = FALSE)
stopifnot(nrow(raw) == 1150L, n_distinct(raw$State) == 50L, nrow(borders_all) == 107L)

state_reg <- raw %>% distinct(State, CensusRegion, holdout_state)
disc_states <- sort(unique(raw$State[!raw$holdout_state]))
ha_states   <- sort(unique(raw$State[raw$holdout_state]))

b_disc     <- borders_all %>% filter(State1 %in% disc_states & State2 %in% disc_states)
b_ha_touch <- borders_all %>% filter(State1 %in% ha_states   | State2 %in% ha_states)
stopifnot(nrow(b_disc) == 72L, nrow(b_ha_touch) == 35L)

# Baseline 1998 time-invariant shares across ALL 50 states
base_1998 <- raw %>%
  filter(Year == 1998) %>%
  select(
    State,
    Base_Mfg_Share     = GDP_Manufacturing_Share,
    Base_EmpMfg_Share  = Emp_Manufacturing_Share,
    Base_CompMfg_Share = Comp_Manufacturing_Share
  )

# Compute panel variables cleanly across full 1998-2020 timeline
panel <- raw %>%
  left_join(base_1998, by = "State") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    # Prices & ratios
    log_Price_Elec_Res = log(Price_Elec_Res),
    log_Price_Elec_Ind = log(Price_Elec_Ind),
    log_Price_Elec_Com = log(Price_Elec_Com),
    log_RGDPpc         = log(RealGDPPerCapita_2012USD),
    log_Gen_pc         = log(Gen_Total_MWh / Pop_Thousands),
    log_Elec_CO2_pc    = log(Elec_CO2_pc),

    # Exact 3-way Electric CO2 decomposition
    RetailSales_MWh       = ElecRetailCons_BBtu * (1000 / 3.4121416),
    comp1_log_CO2_per_MWh = log(Elec_CO2_mt / Gen_Total_MWh),
    comp2_log_GenToSales  = log(Gen_Total_MWh / RetailSales_MWh),
    comp3_log_Sales_pc    = log(RetailSales_MWh / (Pop_Thousands * 1e3)),
    identity_check        = log_Elec_CO2_pc - (comp1_log_CO2_per_MWh + comp2_log_GenToSales + comp3_log_Sales_pc),
    log_Elec_Res_pc       = log(Elec_Res_pc_MMBtu),
    log_Elec_Ind_pc       = log(Elec_Ind_pc_MMBtu),

    # EERS variables
    EERS_bin         = if_else(is.na(EERS_target), NA_integer_, as.integer(EERS_target > 0)),
    EERS_bin_lag1    = lag(EERS_bin, 1),
    EERS_bin_lead1   = lead(EERS_bin, 1),
    EERS_bin_lead2   = lead(EERS_bin, 2),
    EERS_target_lag1 = lag(EERS_target, 1),
    EERS_target_lead1 = lead(EERS_target, 1),
    EERS_target_lead2 = lead(EERS_target, 2),

    # PBF variables
    pbf              = environment_publicbenefit_funds_21,
    pbf_lag1         = lag(environment_publicbenefit_funds_21, 1),
    pbf_lead1        = lead(environment_publicbenefit_funds_21, 1),
    pbf_lead2        = lead(environment_publicbenefit_funds_21, 2),

    # Other controls
    RPS_binding_lag1 = lag(RPS_binding, 1),
    decoup_lag1      = lag(w4_electric_decoupling_21, 1),
    UnifiedRep_lead1 = lead(UnifiedRep, 1),
    UnifiedRep_lead2 = lead(UnifiedRep, 2),
    GDP_Mfg_lag1     = lag(GDP_Manufacturing_Share, 1),
    Emp_Mfg_lag1     = lag(Emp_Manufacturing_Share, 1),
    Comp_Mfg_lag1    = lag(Comp_Manufacturing_Share, 1)
  ) %>%
  ungroup()

# Imputed Gas_Coal_PriceRatio + NA indicator (so controlling doesn't silently drop VT/RI/CA/HI!)
gc_med <- median(panel$Gas_Coal_PriceRatio, na.rm = TRUE)
panel <- panel %>%
  mutate(
    Gas_Coal_NA             = as.integer(is.na(Gas_Coal_PriceRatio)),
    Gas_Coal_PriceRatio_imp = if_else(is.na(Gas_Coal_PriceRatio), gc_med, Gas_Coal_PriceRatio),
    # Centered baseline moderators (centered on full 50-state mean; note centering only shifts main effect, NOT interaction!)
    Base_Mfg_c      = Base_Mfg_Share     - mean(Base_Mfg_Share, na.rm = TRUE),
    Base_EmpMfg_c   = Base_EmpMfg_Share  - mean(Base_EmpMfg_Share, na.rm = TRUE),
    Base_CompMfg_c  = Base_CompMfg_Share - mean(Base_CompMfg_Share, na.rm = TRUE),
    Base_CoalGen_c  = Base_CoalGen_Share - mean(Base_CoalGen_Share, na.rm = TRUE),
    Base_Mining_c   = Base_MiningGDP_Share - mean(Base_MiningGDP_Share, na.rm = TRUE),
    Base_Ideology_c = Base_Ideology      - mean(Base_Ideology, na.rm = TRUE),
    UnifiedRep_x_Mfg = UnifiedRep_lag1 * Base_Mfg_c,
    post2016        = as.integer(Year >= 2017)
  )

# Cohort tables for EERS & PBF (full 50 states, 1998-2020)
eers_cohort <- panel %>%
  group_by(State) %>%
  summarise(
    eers_first_yr = if (any(EERS_bin == 1, na.rm = TRUE)) min(Year[EERS_bin == 1], na.rm = TRUE) else NA_integer_,
    eers_always   = !is.na(eers_first_yr) & eers_first_yr <= 2000L,
    eers_repeal   = if (!is.na(eers_first_yr)) any(EERS_bin[Year > eers_first_yr] == 0, na.rm = TRUE) else FALSE,
    .groups = "drop"
  ) %>%
  mutate(eers_sunab_yr = if_else(is.na(eers_first_yr) | eers_always, 10000L, eers_first_yr))

pbf_cohort <- panel %>%
  group_by(State) %>%
  summarise(
    pbf_first_yr = if (min(pbf, na.rm = TRUE) == 0 & max(pbf, na.rm = TRUE) == 1) min(Year[pbf == 1], na.rm = TRUE) else NA_integer_,
    pbf_always   = min(pbf, na.rm = TRUE) == 1,
    .groups = "drop"
  ) %>%
  mutate(pbf_sunab_yr = if_else(is.na(pbf_first_yr), 10000L, pbf_first_yr))

panel <- panel %>%
  left_join(eers_cohort, by = "State") %>%
  left_join(pbf_cohort, by = "State")

cat(sprintf("Exact 3-way Elec CO2 identity max abs error (50 states x 1999-2020): %.2e\n",
            max(abs(panel$identity_check), na.rm = TRUE)))

# Save complete switcher census CSV
sw_census <- panel %>%
  group_by(State, CensusRegion, holdout_state, EverDeregulated) %>%
  summarise(
    Base_Mfg_98        = round(first(Base_Mfg_Share), 2),
    Base_EmpMfg_98     = round(first(Base_EmpMfg_Share), 2),
    Base_CompMfg_98    = round(first(Base_CompMfg_Share), 2),
    eers_first_yr      = first(eers_first_yr),
    eers_always        = first(eers_always),
    eers_repeal        = first(eers_repeal),
    eers_max_target    = round(max(EERS_target, na.rm = TRUE), 2),
    pbf_first_yr       = first(pbf_first_yr),
    pbf_always         = first(pbf_always),
    rep_yrs_98_16      = sum(UnifiedRep_lag1[Year <= 2016] == 1, na.rm = TRUE),
    nonrep_yrs_98_16   = sum(UnifiedRep_lag1[Year <= 2016] == 0, na.rm = TRUE),
    rep_yrs_17_20      = sum(UnifiedRep_lag1[Year >= 2017] == 1, na.rm = TRUE),
    nonrep_yrs_17_20   = sum(UnifiedRep_lag1[Year >= 2017] == 0, na.rm = TRUE),
    mean_ResIndRatio   = round(mean(log_Elec_ResInd_Ratio, na.rm = TRUE), 4),
    mean_ELISB_Import  = round(mean(NetElecImport_Share_ELISB, na.rm = TRUE), 4),
    .groups = "drop"
  ) %>%
  arrange(holdout_state, State)
write_csv(sw_census, file.path(out_dir, "kill_w2_00_descriptives_switchers.csv"))

cat("EERS switchers (excl 2000 always-treated TX, VT): Disc =",
    sum(!sw_census$holdout_state & !is.na(sw_census$eers_first_yr) & !sw_census$eers_always & sw_census$eers_first_yr <= 2016),
    "| Holdout A =", sum(sw_census$holdout_state & !is.na(sw_census$eers_first_yr) & !sw_census$eers_always),
    "| Holdout B new (NJ 2020) =", sum(!sw_census$holdout_state & !is.na(sw_census$eers_first_yr) & sw_census$eers_first_yr >= 2017), "\n")
cat("PBF switchers: Disc (1998-2016) =",
    sum(!sw_census$holdout_state & !is.na(sw_census$pbf_first_yr) & sw_census$pbf_first_yr <= 2016),
    "| Holdout A =", sum(sw_census$holdout_state & !is.na(sw_census$pbf_first_yr)),
    "| Holdout B new (VA 2018, CO 2019) =", sum(!sw_census$holdout_state & !is.na(sw_census$pbf_first_yr) & sw_census$pbf_first_yr >= 2017),
    "| Total =", sum(!is.na(sw_census$pbf_first_yr)), "\n")

# Define sample slices
p_disc      <- panel %>% filter(!holdout_state, Year <= 2016)
p_ha_16     <- panel %>% filter(holdout_state,  Year <= 2016)
p_ha_20     <- panel %>% filter(holdout_state,  Year <= 2020)
p_hb_disc20 <- panel %>% filter(!holdout_state, Year <= 2020)
p_full_16   <- panel %>% filter(Year <= 2016)
p_full_20   <- panel

# Border pair stacks
ps_disc72_16   <- build_pair_stack(p_disc,      b_disc,      state_reg)
ps_ha35_16     <- build_pair_stack(p_full_16,   b_ha_touch,  state_reg)
ps_ha35_20     <- build_pair_stack(p_full_20,   b_ha_touch,  state_reg)
ps_disc72_20   <- build_pair_stack(p_hb_disc20, b_disc,      state_reg)
ps_full107_16  <- build_pair_stack(p_full_16,   borders_all, state_reg)
ps_full107_20  <- build_pair_stack(p_full_20,   borders_all, state_reg)

# ==============================================================================
# CLAIM W2a: EERS -> REGRESSIVE RATE-SHIFTING & ELECTRIC CO2 REDUCTION
# ==============================================================================
cat("\n================================================================================\n")
cat("CLAIM W2a: EERS KILL BATTERY (SPLITS, CONTROLS, EVENT STUDIES, 3-WAY DECOMP)\n")
cat("================================================================================\n")

base_ctrls <- "UtilityDereg + log_RGDPpc + CDD_z + HDD_z"
full_ctrls_raw <- "UtilityDereg + RPS_binding + pbf + w4_electric_decoupling_21 + Gas_Coal_PriceRatio + log_RGDPpc + CDD_z + HDD_z"
full_ctrls_imp <- "UtilityDereg + RPS_binding + pbf + w4_electric_decoupling_21 + Gas_Coal_PriceRatio_imp + Gas_Coal_NA + log_RGDPpc + CDD_z + HDD_z"

w2a_ys <- c("log_Elec_ResInd_Ratio", "log_Price_Elec_Ind", "log_Price_Elec_Res",
            "log_Price_Elec_Com", "log_Elec_CO2_pc", "NetElecImport_Share_ELISB", "log_Gen_pc")

run_w2a_suite <- function(y, x) {
  rows <- list()
  add_m <- function(mod, split_nm, spec_nm) {
    rows[[length(rows) + 1]] <<- extract_term(mod, x, label = paste0(split_nm, " | ", spec_nm),
                                              extra = list(y = y, x = x, split = split_nm, spec = spec_nm))
  }
  f_twfe     <- as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " | State + Year"))
  f_ry       <- as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " | State + CensusRegion^Year"))
  f_tr       <- as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " | State[Year] + Year"))
  f_full_imp <- as.formula(paste0(y, " ~ ", x, " + ", full_ctrls_imp, " | State + Year"))
  f_full_raw <- as.formula(paste0(y, " ~ ", x, " + ", full_ctrls_raw, " | State + Year"))
  f_full_ry  <- as.formula(paste0(y, " ~ ", x, " + ", full_ctrls_imp, " | State + CensusRegion^Year"))

  f_dlr          <- as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " | PairID^State + PairID^Year"))
  f_dlr_tr       <- as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " | PairID^State + PairID^Year + State[Year]"))
  f_dlr_full_imp <- as.formula(paste0(y, " ~ ", x, " + ", full_ctrls_imp, " | PairID^State + PairID^Year"))
  f_dlr_full_raw <- as.formula(paste0(y, " ~ ", x, " + ", full_ctrls_raw, " | PairID^State + PairID^Year"))
  f_dlr_tr_full  <- as.formula(paste0(y, " ~ ", x, " + ", full_ctrls_imp, " | PairID^State + PairID^Year + State[Year]"))

  # 1. Discovery (replication)
  add_m(feols(f_twfe, data = p_disc, cluster = ~State), "Disc40_98_16", "State_TWFE_base")
  add_m(feols(f_dlr,  data = ps_disc72_16, weights = ~w_invdeg, cluster = ~State + PairID), "Disc72Pairs_98_16", "DLR_w_base")

  # 2. Holdout A (10 unseen states + 35 holdout border pairs)
  add_m(feols(f_twfe, data = p_ha_16, cluster = ~State), "HoldoutA10_98_16", "State_TWFE_base")
  add_m(feols(f_twfe, data = p_ha_20, cluster = ~State), "HoldoutA10_98_20", "State_TWFE_base")
  add_m(feols(f_dlr,  data = ps_ha35_16, weights = ~w_invdeg, cluster = ~State + PairID), "HoldoutA35Pairs_98_16", "DLR_w_base")
  add_m(feols(f_dlr,  data = ps_ha35_16, cluster = ~State + PairID), "HoldoutA35Pairs_98_16", "DLR_uw_base")
  add_m(feols(f_dlr,  data = ps_ha35_20, weights = ~w_invdeg, cluster = ~State + PairID), "HoldoutA35Pairs_98_20", "DLR_w_base")
  add_m(feols(f_dlr,  data = ps_ha35_20, cluster = ~State + PairID), "HoldoutA35Pairs_98_20", "DLR_uw_base")

  # 3. Holdout B (extending Discovery 40 to 2020 + 72 pairs to 2020 + post-2016 interaction)
  add_m(feols(f_twfe, data = p_hb_disc20, cluster = ~State), "Disc40_98_20", "State_TWFE_base")
  add_m(feols(f_dlr,  data = ps_disc72_20, weights = ~w_invdeg, cluster = ~State + PairID), "Disc72Pairs_98_20", "DLR_w_base")
  # Post-2016 interaction on 107 pairs (does effect shrink/reverse in 2017-2020?)
  f_int <- as.formula(paste0(y, " ~ ", x, " + ", x, ":post2016 + ", base_ctrls, " | PairID^State + PairID^Year"))
  m_int <- feols(f_int, data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID)
  rows[[length(rows) + 1]] <- extract_term(m_int, paste0(x, ":post2016"), label = "Full107Pairs_98_20 | DLR_post2016_diff",
                                           extra = list(y = y, x = x, split = "Full107Pairs_98_20", spec = "DLR_post2016_diff"))

  # 4. Full 50 States (1998-2016 and 1998-2020)
  add_m(feols(f_twfe,     data = p_full_16, cluster = ~State), "Full50_98_16", "State_TWFE_base")
  add_m(feols(f_twfe,     data = p_full_20, cluster = ~State), "Full50_98_20", "State_TWFE_base")
  add_m(feols(f_ry,       data = p_full_20, cluster = ~State), "Full50_98_20", "State_RegYr_base")
  add_m(feols(f_tr,       data = p_full_20, cluster = ~State), "Full50_98_20", "State_Trends_base")
  add_m(feols(f_full_imp, data = p_full_20, cluster = ~State), "Full50_98_20", "State_TWFE_FullCtrls_imp")
  add_m(feols(f_full_raw, data = p_full_20, cluster = ~State), "Full50_98_20", "State_TWFE_FullCtrls_raw")
  add_m(feols(f_full_ry,  data = p_full_20, cluster = ~State), "Full50_98_20", "State_RegYr_FullCtrls_imp")
  add_m(feols(f_twfe,     data = p_full_20 %>% filter(!State %in% c("VT", "ID", "MD", "NV")), cluster = ~State),
        "Full50_98_20", "State_TWFE_DropVTIDMDNV")

  # 5. Full 107 Border Pairs (1998-2016 and 1998-2020)
  add_m(feols(f_dlr,          data = ps_full107_16, weights = ~w_invdeg, cluster = ~State + PairID), "Full107Pairs_98_16", "DLR_w_base")
  add_m(feols(f_dlr,          data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID), "Full107Pairs_98_20", "DLR_w_base")
  add_m(feols(f_dlr,          data = ps_full107_20, cluster = ~State + PairID),                      "Full107Pairs_98_20", "DLR_uw_base")
  add_m(feols(f_dlr,          data = ps_full107_20, weights = ~w_invdeg, cluster = ~State),          "Full107Pairs_98_20", "DLR_w_base_clState")
  add_m(feols(f_dlr_tr,       data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID), "Full107Pairs_98_20", "DLR_w_StateTrends")
  add_m(feols(f_dlr_full_imp, data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID), "Full107Pairs_98_20", "DLR_w_FullCtrls_imp")
  add_m(feols(f_dlr_full_raw, data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID), "Full107Pairs_98_20", "DLR_w_FullCtrls_raw")
  add_m(feols(f_dlr_tr_full,  data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID), "Full107Pairs_98_20", "DLR_w_Trends_FullCtrls")
  add_m(feols(f_dlr,          data = ps_full107_20 %>% filter(!State %in% c("VT","ID","MD","NV") & !Partner %in% c("VT","ID","MD","NV")),
              weights = ~w_invdeg, cluster = ~State + PairID), "Full107Pairs_98_20", "DLR_w_DropVTIDMDNV")
  add_m(feols(f_dlr,          data = ps_full107_20 %>% filter(State != "IN" & Partner != "IN"),
              weights = ~w_invdeg, cluster = ~State + PairID), "Full107Pairs_98_20", "DLR_w_DropIN_repeal")
  # Joint leads check on 107 pairs
  x_lead1 <- sub("_lag1$", "_lead1", x)
  x_lead2 <- sub("_lag1$", "_lead2", x)
  f_jl <- as.formula(paste0(y, " ~ ", x, " + ", x_lead1, " + ", x_lead2, " + ", base_ctrls, " | PairID^State + PairID^Year"))
  m_jl <- feols(f_jl, data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID)
  add_m(m_jl, "Full107Pairs_98_20", "DLR_w_JointLeads_lag1")
  rows[[length(rows) + 1]] <- extract_term(m_jl, x_lead1, label = "Full107Pairs_98_20 | DLR_w_JointLeads_lead1",
                                           extra = list(y = y, x = x, split = "Full107Pairs_98_20", spec = "DLR_w_JointLeads_lead1"))
  rows[[length(rows) + 1]] <- extract_term(m_jl, x_lead2, label = "Full107Pairs_98_20 | DLR_w_JointLeads_lead2",
                                           extra = list(y = y, x = x, split = "Full107Pairs_98_20", spec = "DLR_w_JointLeads_lead2"))
  bind_rows(rows)
}

w2a_res <- expand_grid(y = w2a_ys, x = c("EERS_bin_lag1", "EERS_target_lag1")) %>%
  pmap_dfr(run_w2a_suite)
write_csv(w2a_res, file.path(out_dir, "kill_w2a_eers_splits_controls.csv"))

cat("\n--- W2a Headline Print: EERS_bin_lag1 -> log_Elec_ResInd_Ratio & log_Price_Elec_Ind & log_Price_Elec_Res ---\n")
print(as.data.frame(
  w2a_res %>%
    filter(x == "EERS_bin_lag1", y %in% c("log_Elec_ResInd_Ratio", "log_Price_Elec_Ind", "log_Price_Elec_Res")) %>%
    select(y, split, spec, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)

cat("\n--- W2a Headline Print: EERS_target_lag1 -> log_Elec_CO2_pc & NetElecImport_Share_ELISB ---\n")
print(as.data.frame(
  w2a_res %>%
    filter(x == "EERS_target_lag1", y %in% c("log_Elec_CO2_pc", "NetElecImport_Share_ELISB", "log_Elec_ResInd_Ratio", "log_Price_Elec_Ind")) %>%
    select(y, split, spec, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)

# --- Clean Treated-vs-Never-Treated Contiguous Border Pairs (Holdout A vs Full 107) ---
eers_treated_st <- eers_cohort %>% filter(!is.na(eers_first_yr), !eers_always, eers_first_yr <= 2019)
eers_never_st   <- eers_cohort %>% filter(is.na(eers_first_yr)) %>% pull(State)
adj_all <- bind_rows(
  borders_all %>% transmute(PairID, State = State1, Neighbor = State2),
  borders_all %>% transmute(PairID, State = State2, Neighbor = State1)
)
clean_eers_pairs_all <- adj_all %>%
  inner_join(eers_treated_st, by = "State") %>%
  filter(Neighbor %in% eers_never_st) %>%
  mutate(touches_holdout = (State %in% ha_states) | (Neighbor %in% ha_states))

pair_did_eers_all <- clean_eers_pairs_all %>%
  pmap_dfr(function(PairID, State, Neighbor, eers_first_yr, eers_always, eers_repeal, eers_sunab_yr, touches_holdout) {
    d1 <- panel %>% filter(State == !!State) %>% select(Year, r1 = log_Elec_ResInd_Ratio, i1 = log_Price_Elec_Ind, imp1 = NetElecImport_Share_ELISB, c1 = log_Elec_CO2_pc)
    d2 <- panel %>% filter(State == !!Neighbor) %>% select(Year, r2 = log_Elec_ResInd_Ratio, i2 = log_Price_Elec_Ind, imp2 = NetElecImport_Share_ELISB, c2 = log_Elec_CO2_pc)
    dd <- inner_join(d1, d2, by = "Year") %>%
      mutate(post = Year >= eers_first_yr, dr = r1 - r2, di = i1 - i2, dimp = imp1 - imp2, dc = c1 - c2) %>%
      filter(Year >= eers_first_yr - 4 & Year <= eers_first_yr + 5)
    tibble(
      PairID, Treated = State, Control = Neighbor, eers_yr = eers_first_yr, touches_holdout,
      DiD_ResIndRatio = mean(dd$dr[dd$post], na.rm=TRUE) - mean(dd$dr[!dd$post], na.rm=TRUE),
      DiD_IndPrice    = mean(dd$di[dd$post], na.rm=TRUE) - mean(dd$di[!dd$post], na.rm=TRUE),
      DiD_ImportShare = mean(dd$dimp[dd$post], na.rm=TRUE) - mean(dd$dimp[!dd$post], na.rm=TRUE),
      DiD_logElecCO2  = mean(dd$dc[dd$post], na.rm=TRUE) - mean(dd$dc[!dd$post], na.rm=TRUE)
    )
  })
write_csv(pair_did_eers_all, file.path(out_dir, "kill_w2a_eers_clean_pairs.csv"))

cat("\n--- Clean EERS Treated-vs-Never-Treated Border Pairs Summary ---\n")
print(as.data.frame(
  pair_did_eers_all %>%
    group_by(group = if_else(touches_holdout, "HoldoutA_Touching", "Discovery_Only")) %>%
    summarise(
      n_pairs = n(),
      pos_ResInd = sum(DiD_ResIndRatio > 0),
      med_ResInd = round(median(DiD_ResIndRatio), 4),
      neg_IndPr  = sum(DiD_IndPrice < 0),
      med_IndPr  = round(median(DiD_IndPrice), 4),
      pos_Import = sum(DiD_ImportShare > 0),
      med_Import = round(median(DiD_ImportShare), 4),
      neg_CO2    = sum(DiD_logElecCO2 < 0),
      med_CO2    = round(median(DiD_logElecCO2), 4),
      .groups = "drop"
    )
), row.names = FALSE)
cat(sprintf("ALL clean pairs (N=%d): ResInd>0 = %d/%d (med=%.4f) | IndPrice<0 = %d/%d (med=%.4f) | Import>0 = %d/%d (med=%.4f) | CO2<0 = %d/%d (med=%.4f)\n",
            nrow(pair_did_eers_all),
            sum(pair_did_eers_all$DiD_ResIndRatio > 0), nrow(pair_did_eers_all), median(pair_did_eers_all$DiD_ResIndRatio),
            sum(pair_did_eers_all$DiD_IndPrice < 0), nrow(pair_did_eers_all), median(pair_did_eers_all$DiD_IndPrice),
            sum(pair_did_eers_all$DiD_ImportShare > 0), nrow(pair_did_eers_all), median(pair_did_eers_all$DiD_ImportShare),
            sum(pair_did_eers_all$DiD_logElecCO2 < 0), nrow(pair_did_eers_all), median(pair_did_eers_all$DiD_logElecCO2)))

# ==============================================================================
# W2a EVENT STUDIES: sunab() & LP-DiD (State-Level Full 50 & 107 Border Pairs)
# ==============================================================================
cat("\n--- W2a Event Studies: sunab() & LP-DiD (State-Level Full 50 & 107 Border Pairs) ---\n")
es_ys_w2a <- c("log_Elec_ResInd_Ratio", "log_Price_Elec_Ind", "log_Price_Elec_Res",
               "log_Elec_CO2_pc", "NetElecImport_Share_ELISB")

# Filter to 2000-2020 (where EERS is observed) and drop always-treated TX & VT (and check with/without IN)
p_eers_sa <- p_full_20 %>% filter(Year >= 2000, !eers_always)
ps_eers_sa <- ps_full107_20 %>% filter(Year >= 2000, !eers_always, !Partner %in% c("TX", "VT"))
p_eers_sa_noIN <- p_eers_sa %>% filter(State != "IN")
ps_eers_sa_noIN <- ps_eers_sa %>% filter(State != "IN", Partner != "IN")

extract_sunab <- function(mod, label, y) {
  ct <- coeftable(mod)
  att <- summary(mod, agg = "ATT")$coeftable
  ev_rows <- grep("^Year::", rownames(ct), value = TRUE)
  ev_df <- tibble(
    label = label, y = y, method = "sunab",
    horizon = as.integer(sub("^Year::", "", ev_rows)),
    est = ct[ev_rows, 1], se = ct[ev_rows, 2], t = ct[ev_rows, 3], p = ct[ev_rows, 4],
    n = nobs(mod)
  ) %>% filter(horizon >= -4 & horizon <= 5)
  att_row <- tibble(
    label = label, y = y, method = "sunab_ATT", horizon = 999L,
    est = att[1, 1], se = att[1, 2], t = att[1, 3], p = att[1, 4], n = nobs(mod)
  )
  bind_rows(ev_df, att_row)
}

w2a_es_list <- list()
for (y in es_ys_w2a) {
  # 1. State-level sunab (Full 50 excl TX, VT)
  m_sa_st <- feols(as.formula(paste0(y, " ~ sunab(eers_sunab_yr, Year, ref.p = -1) + ", base_ctrls, " | State + Year")),
                   data = p_eers_sa, cluster = ~State)
  m_sa_st_ry <- feols(as.formula(paste0(y, " ~ sunab(eers_sunab_yr, Year, ref.p = -1) + ", base_ctrls, " | State + CensusRegion^Year")),
                      data = p_eers_sa, cluster = ~State)
  # 2. 107 Border-Pairs sunab (excl TX, VT)
  m_sa_bp <- feols(as.formula(paste0(y, " ~ sunab(eers_sunab_yr, Year, ref.p = -1) + ", base_ctrls, " | PairID^State + PairID^Year")),
                   data = ps_eers_sa, weights = ~w_invdeg, cluster = ~State + PairID)
  m_sa_bp_noIN <- feols(as.formula(paste0(y, " ~ sunab(eers_sunab_yr, Year, ref.p = -1) + ", base_ctrls, " | PairID^State + PairID^Year")),
                        data = ps_eers_sa_noIN, weights = ~w_invdeg, cluster = ~State + PairID)
  # 3. LP-DiD State-level (Full 50) & 107 Border-Pairs
  lp_st <- run_lpdid(p_full_20 %>% filter(Year >= 2000), y, "EERS_bin",
                     ctrl_rhs = c("UtilityDereg", "log_RGDPpc", "CDD_z", "HDD_z"),
                     is_pair = FALSE, label = "LPDiD_State_Full50") %>%
    mutate(y = y, method = "LPDiD")
  lp_bp <- run_lpdid(ps_full107_20 %>% filter(Year >= 2000), y, "EERS_bin",
                     ctrl_rhs = c("UtilityDereg", "log_RGDPpc", "CDD_z", "HDD_z"),
                     is_pair = TRUE, weighted = TRUE, label = "LPDiD_Pairs107_w") %>%
    mutate(y = y, method = "LPDiD")

  w2a_es_list[[length(w2a_es_list) + 1]] <- bind_rows(
    extract_sunab(m_sa_st, "SunAb_State_TWFE_Full50", y),
    extract_sunab(m_sa_st_ry, "SunAb_State_RegYr_Full50", y),
    extract_sunab(m_sa_bp, "SunAb_Pairs107_w", y),
    extract_sunab(m_sa_bp_noIN, "SunAb_Pairs107_w_noIN", y),
    lp_st, lp_bp
  )
}
w2a_es_df <- bind_rows(w2a_es_list)
write_csv(w2a_es_df, file.path(out_dir, "kill_w2a_eers_event_studies.csv"))

cat("\nW2a sunab() ATTs across outcomes:\n")
print(as.data.frame(
  w2a_es_df %>% filter(method == "sunab_ATT") %>% select(y, label, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)

cat("\nW2a Dynamic Path (SunAb_Pairs107_w & LPDiD_Pairs107_w) for ResInd_Ratio, Ind_Price, Elec_CO2_pc:\n")
print(as.data.frame(
  w2a_es_df %>%
    filter(y %in% c("log_Elec_ResInd_Ratio", "log_Price_Elec_Ind", "log_Elec_CO2_pc"),
           label %in% c("SunAb_Pairs107_w", "LPDiD_Pairs107_w", "SunAb_State_TWFE_Full50", "LPDiD_State_Full50"),
           horizon != 999) %>%
    select(y, label, horizon, est, se, p) %>%
    mutate(across(c(est, se, p), ~round(.x, 4))) %>%
    arrange(y, label, horizon)
), row.names = FALSE)

# ==============================================================================
# W2a EXACT 3-WAY ELECTRIC CO2 DECOMPOSITION + ELISB IMPORTS + RETAIL SALES
# ==============================================================================
cat("\n--- W2a Exact 3-Way Electric CO2 Decomposition + ELISB Imports ---\n")
decomp_ys <- c("log_Elec_CO2_pc", "comp1_log_CO2_per_MWh", "comp2_log_GenToSales",
               "comp3_log_Sales_pc", "NetElecImport_Share_ELISB", "log_Gen_pc",
               "log_Elec_Res_pc", "log_Elec_Ind_pc")

w2a_decomp <- expand_grid(y = decomp_ys, x = c("EERS_target_lag1", "EERS_bin_lag1")) %>%
  pmap_dfr(function(y, x) {
    f_st   <- as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " | State + Year"))
    f_stf  <- as.formula(paste0(y, " ~ ", x, " + ", full_ctrls_imp, " | State + Year"))
    f_dlr  <- as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " | PairID^State + PairID^Year"))
    f_dlrf <- as.formula(paste0(y, " ~ ", x, " + ", full_ctrls_imp, " | PairID^State + PairID^Year"))
    f_dlrt <- as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " | PairID^State + PairID^Year + State[Year]"))
    bind_rows(
      extract_term(feols(f_dlr,  data = ps_disc72_16,  weights = ~w_invdeg, cluster = ~State + PairID), x, "Disc72_DLR_base", list(y=y, x=x)),
      extract_term(feols(f_dlr,  data = ps_ha35_20,    weights = ~w_invdeg, cluster = ~State + PairID), x, "HoldoutA35_DLR_base", list(y=y, x=x)),
      extract_term(feols(f_st,   data = p_full_20,     cluster = ~State),                               x, "Full50_State_TWFE", list(y=y, x=x)),
      extract_term(feols(f_stf,  data = p_full_20,     cluster = ~State),                               x, "Full50_State_FullCtrls", list(y=y, x=x)),
      extract_term(feols(f_dlr,  data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID), x, "Full107_DLR_base", list(y=y, x=x)),
      extract_term(feols(f_dlrf, data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID), x, "Full107_DLR_FullCtrls", list(y=y, x=x)),
      extract_term(feols(f_dlrt, data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID), x, "Full107_DLR_StateTrends", list(y=y, x=x))
    )
  })
write_csv(w2a_decomp, file.path(out_dir, "kill_w2a_eers_co2_decomp.csv"))

cat("W2a 3-Way Decomposition Print (EERS_target_lag1):\n")
print(as.data.frame(
  w2a_decomp %>% filter(x == "EERS_target_lag1") %>%
    select(label, y, est, se, t, p) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4))) %>%
    arrange(label, match(y, decomp_ys))
), row.names = FALSE)

# ==============================================================================
# W2a LOSO, LORO, PERMUTATION RI (B = 500), AND SENSEMAKR
# ==============================================================================
cat("\n--- W2a LOSO (48 border states), LORO (4 regions), RI (B=500) & sensemakr ---\n")
contig_states <- sort(unique(c(borders_all$State1, borders_all$State2)))
all_regions   <- sort(unique(state_reg$CensusRegion))
pdiff_full107 <- build_pair_diff(p_full_20, borders_all)

run_w2a_diagnostics <- function(y, x, B = 500L) {
  f_dlr <- as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " | PairID^State + PairID^Year"))
  m0 <- feols(f_dlr, data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID)
  b0 <- coef(m0)[x]; t0 <- coeftable(m0)[x, 3]; p0 <- coeftable(m0)[x, 4]

  # LOSO across 48 contiguous states
  loso_res <- map_dfr(contig_states, function(s) {
    m <- feols(f_dlr, data = ps_full107_20 %>% filter(State != s & Partner != s),
               weights = ~w_invdeg, cluster = ~State + PairID)
    tibble(drop = s, b = coef(m)[x], t = coeftable(m)[x, 3], p = coeftable(m)[x, 4])
  })
  # LORO across 4 Census regions
  loro_res <- map_dfr(all_regions, function(r) {
    m <- feols(f_dlr, data = ps_full107_20 %>% filter(CensusRegion != r & PartnerRegion != r),
               weights = ~w_invdeg, cluster = ~State + PairID)
    tibble(drop = r, b = coef(m)[x], t = coeftable(m)[x, 3], p = coeftable(m)[x, 4])
  })

  # State-block permutation RI (B = 500) on 107 border pairs!
  st_x_mat <- p_full_20 %>% filter(State %in% contig_states) %>% select(State, Year, val = all_of(x))
  perm_b <- numeric(B)
  ps_base <- ps_full107_20 %>% select(PairID, State, Partner, Year, w_invdeg, all_of(y), UtilityDereg, log_RGDPpc, CDD_z, HDD_z)
  for (b_i in seq_len(B)) {
    perm_map <- tibble(State = contig_states, PermState = sample(contig_states))
    x_perm <- st_x_mat %>%
      left_join(perm_map, by = c("State" = "PermState")) %>%
      select(State = State.y, Year, x_p = val)
    dd <- ps_base %>% left_join(x_perm, by = c("State", "Year"))
    mp <- tryCatch(feols(as.formula(paste0(y, " ~ x_p + ", base_ctrls, " | PairID^State + PairID^Year")),
                         data = dd, weights = ~w_invdeg), error = function(e) NULL)
    perm_b[b_i] <- if (!is.null(mp) && "x_p" %in% names(coef(mp))) coef(mp)["x_p"] else NA_real_
  }
  ri_p <- mean(abs(perm_b) >= abs(b0), na.rm = TRUE)

  # sensemakr on pair-differenced lm (exact unweighted PairID^State + PairID^Year)
  f_lm <- as.formula(paste0("d_", y, " ~ d_", x, " + d_UtilityDereg + d_log_RGDPpc + d_CDD_z + d_HDD_z + factor(PairID)"))
  m_lm <- lm(f_lm, data = pdiff_full107)
  sm <- tryCatch(sensemakr(model = m_lm, treatment = paste0("d_", x),
                           benchmark_covariates = c("d_UtilityDereg", "d_log_RGDPpc"), kd = 1),
                 error = function(e) NULL)
  rv_q1 <- if (!is.null(sm)) sm$sensitivity_stats$rv_q else NA_real_
  rv_qa <- if (!is.null(sm)) sm$sensitivity_stats$rv_qa else NA_real_
  r2yd  <- if (!is.null(sm)) sm$sensitivity_stats$r2yd.x else NA_real_

  tibble(
    claim = "W2a", y = y, x = x,
    b_full107 = b0, t_full107 = t0, p_full107 = p0,
    loso_pass_05 = sum(loso_res$p < 0.05 & sign(loso_res$b) == sign(b0)),
    loso_n = nrow(loso_res),
    loso_min_abs_t = min(abs(loso_res$t)),
    loso_worst = loso_res$drop[which.min(abs(loso_res$t))],
    loro_pass_05 = sum(loro_res$p < 0.05 & sign(loro_res$b) == sign(b0)),
    loro_min_abs_t = min(abs(loro_res$t)),
    loro_worst = loro_res$drop[which.min(abs(loro_res$t))],
    ri_B = B, ri_p = ri_p,
    sm_r2yd = r2yd, sm_rv_q1 = rv_q1, sm_rv_qa = rv_qa
  )
}

w2a_diag <- bind_rows(
  run_w2a_diagnostics("log_Elec_ResInd_Ratio", "EERS_bin_lag1",    B = 500L),
  run_w2a_diagnostics("log_Price_Elec_Ind",    "EERS_bin_lag1",    B = 500L),
  run_w2a_diagnostics("log_Elec_CO2_pc",       "EERS_target_lag1", B = 500L),
  run_w2a_diagnostics("log_Elec_CO2_pc",       "EERS_bin_lag1",    B = 500L),
  run_w2a_diagnostics("NetElecImport_Share_ELISB", "EERS_target_lag1", B = 500L)
)
write_csv(w2a_diag, file.path(out_dir, "kill_w2a_eers_loso_loro_ri_sense.csv"))
print(as.data.frame(w2a_diag %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# CLAIM W2b: PUBLIC BENEFIT FUNDS (PBF) -> HOUSEHOLD COST-SHIFTING
# ==============================================================================
cat("\n================================================================================\n")
cat("CLAIM W2b: PUBLIC BENEFIT FUNDS (PBF) KILL BATTERY\n")
cat("================================================================================\n")

pbf_ys <- c("log_Elec_ResInd_Ratio", "log_Price_Elec_Res", "log_Price_Elec_Ind", "log_Price_Elec_Com")
w2b_rows <- list()
add_w2b <- function(mod, term, y, split, spec) {
  w2b_rows[[length(w2b_rows) + 1]] <<- extract_term(mod, term, label = paste0(split, " | ", spec),
                                                    extra = list(y = y, split = split, spec = spec))
}

for (y in pbf_ys) {
  # Basic formulas (both pbf_lag1 and contemporaneous pbf!)
  f_twfe   <- as.formula(paste0(y, " ~ pbf_lag1 | State + Year"))
  f_ry     <- as.formula(paste0(y, " ~ pbf_lag1 | State + CensusRegion^Year"))
  f_tr     <- as.formula(paste0(y, " ~ pbf_lag1 | State[Year] + Year"))
  f_tr_ry  <- as.formula(paste0(y, " ~ pbf_lag1 | State[Year] + CensusRegion^Year"))
  f_hr     <- as.formula(paste0(y, " ~ pbf_lag1 + EERS_bin_lag1 + EERS_target_lag1 + UtilityDereg + w4_electric_decoupling_21 + RPS_binding + log_RGDPpc + CDD_z + HDD_z | State + Year"))
  f_hr_ry  <- as.formula(paste0(y, " ~ pbf_lag1 + EERS_bin_lag1 + EERS_target_lag1 + UtilityDereg + w4_electric_decoupling_21 + RPS_binding + log_RGDPpc + CDD_z + HDD_z | State + CensusRegion^Year"))
  f_hr_dlr <- as.formula(paste0(y, " ~ pbf_lag1 + EERS_bin_lag1 + EERS_target_lag1 + UtilityDereg + w4_electric_decoupling_21 + RPS_binding + log_RGDPpc + CDD_z + HDD_z | PairID^State + PairID^Year"))
  f_dlr    <- as.formula(paste0(y, " ~ pbf_lag1 | PairID^State + PairID^Year"))
  f_dlr_c  <- as.formula(paste0(y, " ~ pbf_lag1 + UtilityDereg + log_RGDPpc + CDD_z + HDD_z | PairID^State + PairID^Year"))
  f_dlr_tr <- as.formula(paste0(y, " ~ pbf_lag1 + UtilityDereg + log_RGDPpc + CDD_z + HDD_z | PairID^State + PairID^Year + State[Year]"))

  # Discovery
  add_w2b(feols(f_twfe, data = p_disc, cluster = ~State), "pbf_lag1", y, "Disc40_98_16", "TWFE")
  add_w2b(feols(f_ry,   data = p_disc, cluster = ~State), "pbf_lag1", y, "Disc40_98_16", "RegYr")
  add_w2b(feols(f_dlr,  data = ps_disc72_16, weights = ~w_invdeg, cluster = ~State + PairID), "pbf_lag1", y, "Disc72Pairs_98_16", "DLR_w")

  # Holdout A (6 new switchers: DE, OH, OR, WI, NH, HI!)
  add_w2b(feols(f_twfe, data = p_ha_16, cluster = ~State), "pbf_lag1", y, "HoldoutA10_98_16", "TWFE")
  add_w2b(feols(f_twfe, data = p_ha_20, cluster = ~State), "pbf_lag1", y, "HoldoutA10_98_20", "TWFE")
  add_w2b(feols(f_dlr,  data = ps_ha35_16, weights = ~w_invdeg, cluster = ~State + PairID), "pbf_lag1", y, "HoldoutA35Pairs_98_16", "DLR_w")
  add_w2b(feols(f_dlr,  data = ps_ha35_20, weights = ~w_invdeg, cluster = ~State + PairID), "pbf_lag1", y, "HoldoutA35Pairs_98_20", "DLR_w")
  add_w2b(feols(f_dlr,  data = ps_ha35_20, cluster = ~State + PairID),                      "pbf_lag1", y, "HoldoutA35Pairs_98_20", "DLR_uw")

  # Holdout B (Disc 40 extended to 2020 with VA 2018 & CO 2019!)
  add_w2b(feols(f_twfe, data = p_hb_disc20, cluster = ~State), "pbf_lag1", y, "Disc40_98_20", "TWFE")
  add_w2b(feols(f_ry,   data = p_hb_disc20, cluster = ~State), "pbf_lag1", y, "Disc40_98_20", "RegYr")

  # Full 50 (1998-2016 and 1998-2020)
  add_w2b(feols(f_twfe,  data = p_full_16, cluster = ~State), "pbf_lag1", y, "Full50_98_16", "TWFE")
  add_w2b(feols(f_twfe,  data = p_full_20, cluster = ~State), "pbf_lag1", y, "Full50_98_20", "TWFE")
  add_w2b(feols(f_twfe,  data = p_full_20, cluster = ~State + Year), "pbf_lag1", y, "Full50_98_20", "TWFE_2wayCl")
  add_w2b(feols(f_ry,    data = p_full_20, cluster = ~State), "pbf_lag1", y, "Full50_98_20", "RegYr")
  add_w2b(feols(f_tr,    data = p_full_20, cluster = ~State), "pbf_lag1", y, "Full50_98_20", "StateTrends")
  add_w2b(feols(f_tr_ry, data = p_full_20, cluster = ~State), "pbf_lag1", y, "Full50_98_20", "StateTrends_RegYr")
  add_w2b(feols(f_hr,    data = p_full_20, cluster = ~State), "pbf_lag1", y, "Full50_98_20", "HorseRace_TWFE")
  add_w2b(feols(f_hr_ry, data = p_full_20, cluster = ~State), "pbf_lag1", y, "Full50_98_20", "HorseRace_RegYr")
  # Contemporaneous pbf
  add_w2b(feols(as.formula(paste0(y, " ~ pbf | State + Year")), data = p_full_20, cluster = ~State),
          "pbf", y, "Full50_98_20", "Contemp_TWFE")
  add_w2b(feols(as.formula(paste0(y, " ~ pbf | State + CensusRegion^Year")), data = p_full_20, cluster = ~State),
          "pbf", y, "Full50_98_20", "Contemp_RegYr")

  # Full 107 Border Pairs
  add_w2b(feols(f_dlr,    data = ps_full107_16, weights = ~w_invdeg, cluster = ~State + PairID), "pbf_lag1", y, "Full107Pairs_98_16", "DLR_w")
  add_w2b(feols(f_dlr,    data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID), "pbf_lag1", y, "Full107Pairs_98_20", "DLR_w")
  add_w2b(feols(f_dlr,    data = ps_full107_20, cluster = ~State + PairID),                      "pbf_lag1", y, "Full107Pairs_98_20", "DLR_uw")
  add_w2b(feols(f_dlr_c,  data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID), "pbf_lag1", y, "Full107Pairs_98_20", "DLR_w_baseCtrls")
  add_w2b(feols(f_hr_dlr, data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID), "pbf_lag1", y, "Full107Pairs_98_20", "DLR_w_HorseRace")
  add_w2b(feols(f_dlr_tr, data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID), "pbf_lag1", y, "Full107Pairs_98_20", "DLR_w_StateTrends")

  # Cohort & Deregulation Forensics (CRUCIAL Reviewer 2 attack!)
  add_w2b(feols(f_twfe, data = p_full_20 %>% filter(is.na(pbf_first_yr) | pbf_first_yr >= 2000), cluster = ~State),
          "pbf_lag1", y, "Full50_98_20", "Drop1999Cohort_TWFE")
  add_w2b(feols(f_ry,   data = p_full_20 %>% filter(is.na(pbf_first_yr) | pbf_first_yr >= 2000), cluster = ~State),
          "pbf_lag1", y, "Full50_98_20", "Drop1999Cohort_RegYr")
  add_w2b(feols(f_twfe, data = p_full_20 %>% filter(is.na(pbf_first_yr) | pbf_first_yr >= 2005), cluster = ~State),
          "pbf_lag1", y, "Full50_98_20", "Only2005Plus_TWFE")
  add_w2b(feols(f_twfe, data = p_full_20 %>% filter(EverDeregulated == 0), cluster = ~State),
          "pbf_lag1", y, "Full50_98_20", "RegulatedOnly_TWFE")
  add_w2b(feols(f_twfe, data = p_full_20 %>% filter(EverDeregulated == 1), cluster = ~State),
          "pbf_lag1", y, "Full50_98_20", "DeregulatedOnly_TWFE")
  # Control for UtilityDereg alone
  add_w2b(feols(as.formula(paste0(y, " ~ pbf_lag1 + UtilityDereg | State + Year")), data = p_full_20, cluster = ~State),
          "pbf_lag1", y, "Full50_98_20", "TWFE_CtrlDereg")
  add_w2b(feols(as.formula(paste0(y, " ~ pbf_lag1 + UtilityDereg | State + CensusRegion^Year")), data = p_full_20, cluster = ~State),
          "pbf_lag1", y, "Full50_98_20", "RegYr_CtrlDereg")
  # Joint leads
  m_jl <- feols(as.formula(paste0(y, " ~ pbf_lag1 + pbf_lead1 + pbf_lead2 | State + Year")), data = p_full_20, cluster = ~State)
  add_w2b(m_jl, "pbf_lag1",  y, "Full50_98_20", "JointLeads_lag1")
  add_w2b(m_jl, "pbf_lead1", y, "Full50_98_20", "JointLeads_lead1")
  add_w2b(m_jl, "pbf_lead2", y, "Full50_98_20", "JointLeads_lead2")
}

# PBF Sun-Abraham & LP-DiD Event Studies
p_pbf_sa    <- p_full_20 %>% filter(!pbf_always)
p_pbf_sa_ha <- p_ha_20   %>% filter(!pbf_always)
p_pbf_sa_dc <- p_disc    %>% filter(!pbf_always)
always_pbf_st <- pbf_cohort %>% filter(pbf_always) %>% pull(State)
ps_pbf_sa   <- ps_full107_20 %>% filter(!pbf_always, !Partner %in% always_pbf_st)

w2b_es_list <- list()
for (y in c("log_Elec_ResInd_Ratio", "log_Price_Elec_Res", "log_Price_Elec_Ind")) {
  m_sa_dc   <- feols(as.formula(paste0(y, " ~ sunab(pbf_sunab_yr, Year, ref.p = -1) | State + Year")), data = p_pbf_sa_dc, cluster = ~State)
  m_sa_ha   <- feols(as.formula(paste0(y, " ~ sunab(pbf_sunab_yr, Year, ref.p = -1) | State + Year")), data = p_pbf_sa_ha, cluster = ~State)
  m_sa_f50  <- feols(as.formula(paste0(y, " ~ sunab(pbf_sunab_yr, Year, ref.p = -1) | State + Year")), data = p_pbf_sa, cluster = ~State)
  m_sa_f50r <- feols(as.formula(paste0(y, " ~ sunab(pbf_sunab_yr, Year, ref.p = -1) | State + CensusRegion^Year")), data = p_pbf_sa, cluster = ~State)
  m_sa_f50d <- feols(as.formula(paste0(y, " ~ sunab(pbf_sunab_yr, Year, ref.p = -1) + UtilityDereg | State + Year")), data = p_pbf_sa, cluster = ~State)
  m_sa_bp   <- feols(as.formula(paste0(y, " ~ sunab(pbf_sunab_yr, Year, ref.p = -1) | PairID^State + PairID^Year")),
                     data = ps_pbf_sa, weights = ~w_invdeg, cluster = ~State + PairID)
  m_sa_2000 <- feols(as.formula(paste0(y, " ~ sunab(pbf_sunab_yr, Year, ref.p = -1) | State + Year")),
                     data = p_pbf_sa %>% filter(is.na(pbf_first_yr) | pbf_first_yr >= 2000), cluster = ~State)
  lp_st <- run_lpdid(p_full_20, y, "pbf", ctrl_rhs = NULL, is_pair = FALSE, label = "LPDiD_PBF_State50") %>% mutate(y = y, method = "LPDiD")
  lp_bp <- run_lpdid(ps_full107_20, y, "pbf", ctrl_rhs = NULL, is_pair = TRUE, weighted = TRUE, label = "LPDiD_PBF_Pairs107") %>% mutate(y = y, method = "LPDiD")

  w2b_es_list[[length(w2b_es_list) + 1]] <- bind_rows(
    extract_sunab(m_sa_dc,   "SunAb_PBF_Disc40_TWFE", y),
    extract_sunab(m_sa_ha,   "SunAb_PBF_HoldoutA10_TWFE", y),
    extract_sunab(m_sa_f50,  "SunAb_PBF_Full50_TWFE", y),
    extract_sunab(m_sa_f50r, "SunAb_PBF_Full50_RegYr", y),
    extract_sunab(m_sa_f50d, "SunAb_PBF_Full50_CtrlDereg", y),
    extract_sunab(m_sa_bp,   "SunAb_PBF_Pairs107_w", y),
    extract_sunab(m_sa_2000, "SunAb_PBF_Full50_Drop1999", y),
    lp_st, lp_bp
  )
}
w2b_es_df <- bind_rows(w2b_es_list)
write_csv(w2b_es_df, file.path(out_dir, "kill_w2b_pbf_es.csv"))

# W2b LOSO (50 states), LORO (4 regions), RI (B = 500), sensemakr on log_Elec_ResInd_Ratio
all_states50 <- sort(unique(p_full_20$State))
m_pbf_twfe50 <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 | State + Year, data = p_full_20, cluster = ~State)
m_pbf_ry50   <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 | State + CensusRegion^Year, data = p_full_20, cluster = ~State)
m_pbf_bp107  <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 | PairID^State + PairID^Year, data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID)

pbf_loso_twfe <- map_dfr(all_states50, function(s) {
  m <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 | State + Year, data = p_full_20 %>% filter(State != s), cluster = ~State)
  tibble(drop = s, b = coef(m)["pbf_lag1"], t = coeftable(m)["pbf_lag1", 3], p = coeftable(m)["pbf_lag1", 4])
})
pbf_loso_ry <- map_dfr(all_states50, function(s) {
  m <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 | State + CensusRegion^Year, data = p_full_20 %>% filter(State != s), cluster = ~State)
  tibble(drop = s, b = coef(m)["pbf_lag1"], t = coeftable(m)["pbf_lag1", 3], p = coeftable(m)["pbf_lag1", 4])
})
pbf_loso_bp <- map_dfr(contig_states, function(s) {
  m <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 | PairID^State + PairID^Year,
             data = ps_full107_20 %>% filter(State != s & Partner != s), weights = ~w_invdeg, cluster = ~State + PairID)
  tibble(drop = s, b = coef(m)["pbf_lag1"], t = coeftable(m)["pbf_lag1", 3], p = coeftable(m)["pbf_lag1", 4])
})
pbf_loro_twfe <- map_dfr(all_regions, function(r) {
  m <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 | State + Year, data = p_full_20 %>% filter(CensusRegion != r), cluster = ~State)
  tibble(drop = r, b = coef(m)["pbf_lag1"], t = coeftable(m)["pbf_lag1", 3], p = coeftable(m)["pbf_lag1", 4])
})
pbf_loro_bp <- map_dfr(all_regions, function(r) {
  m <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 | PairID^State + PairID^Year,
             data = ps_full107_20 %>% filter(CensusRegion != r & PartnerRegion != r), weights = ~w_invdeg, cluster = ~State + PairID)
  tibble(drop = r, b = coef(m)["pbf_lag1"], t = coeftable(m)["pbf_lag1", 3], p = coeftable(m)["pbf_lag1", 4])
})

# Permutation RI (B = 500) for PBF (TWFE, Region^Year, and 107 Border Pairs)
B_ri <- 500L
pbf_traj <- p_full_20 %>% select(State, Year, pbf_lag1)
perm_pbf_twfe <- numeric(B_ri); perm_pbf_ry <- numeric(B_ri); perm_pbf_bp <- numeric(B_ri)
b0_pbf_twfe <- coef(m_pbf_twfe50)["pbf_lag1"]
b0_pbf_ry   <- coef(m_pbf_ry50)["pbf_lag1"]
b0_pbf_bp   <- coef(m_pbf_bp107)["pbf_lag1"]
ps_pbf_base <- ps_full107_20 %>% select(PairID, State, Partner, Year, w_invdeg, log_Elec_ResInd_Ratio)
st_pbf_base <- p_full_20 %>% select(State, Year, CensusRegion, log_Elec_ResInd_Ratio)

for (b_i in seq_len(B_ri)) {
  pmap <- tibble(State = all_states50, PermState = sample(all_states50))
  xp <- pbf_traj %>% left_join(pmap, by = c("State" = "PermState")) %>% select(State = State.y, Year, xp = pbf_lag1)
  dd_st <- st_pbf_base %>% left_join(xp, by = c("State", "Year"))
  perm_pbf_twfe[b_i] <- coef(feols(log_Elec_ResInd_Ratio ~ xp | State + Year, data = dd_st))["xp"]
  perm_pbf_ry[b_i]   <- coef(feols(log_Elec_ResInd_Ratio ~ xp | State + CensusRegion^Year, data = dd_st))["xp"]
  dd_bp <- ps_pbf_base %>% left_join(xp, by = c("State", "Year"))
  perm_pbf_bp[b_i]   <- coef(feols(log_Elec_ResInd_Ratio ~ xp | PairID^State + PairID^Year, data = dd_bp, weights = ~w_invdeg))["xp"]
}

# sensemakr for PBF (State TWFE & Pair-diff)
m_pbf_lm <- lm(log_Elec_ResInd_Ratio ~ pbf_lag1 + UtilityDereg + log_RGDPpc + factor(State) + factor(Year), data = p_full_20)
sm_pbf_st <- sensemakr(m_pbf_lm, treatment = "pbf_lag1", benchmark_covariates = c("UtilityDereg", "log_RGDPpc"), kd = 1)
m_pbf_bp_lm <- lm(d_log_Elec_ResInd_Ratio ~ d_pbf_lag1 + d_UtilityDereg + d_log_RGDPpc + factor(PairID), data = pdiff_full107)
sm_pbf_bp <- sensemakr(m_pbf_bp_lm, treatment = "d_pbf_lag1", benchmark_covariates = c("d_UtilityDereg", "d_log_RGDPpc"), kd = 1)

w2b_diag <- tibble(
  spec = c("Full50_TWFE", "Full50_RegYr", "Full107_DLR_w"),
  b = c(b0_pbf_twfe, b0_pbf_ry, b0_pbf_bp),
  p = c(coeftable(m_pbf_twfe50)[1,4], coeftable(m_pbf_ry50)[1,4], coeftable(m_pbf_bp107)[1,4]),
  loso_pass_05 = c(sum(pbf_loso_twfe$p < 0.05 & pbf_loso_twfe$b > 0),
                   sum(pbf_loso_ry$p   < 0.05 & pbf_loso_ry$b   > 0),
                   sum(pbf_loso_bp$p   < 0.05 & pbf_loso_bp$b   > 0)),
  loso_n = c(50L, 50L, 48L),
  loso_min_abs_t = c(min(abs(pbf_loso_twfe$t)), min(abs(pbf_loso_ry$t)), min(abs(pbf_loso_bp$t))),
  loso_worst = c(pbf_loso_twfe$drop[which.min(abs(pbf_loso_twfe$t))],
                 pbf_loso_ry$drop[which.min(abs(pbf_loso_ry$t))],
                 pbf_loso_bp$drop[which.min(abs(pbf_loso_bp$t))]),
  loro_pass_05 = c(sum(pbf_loro_twfe$p < 0.05 & pbf_loro_twfe$b > 0), NA_integer_,
                   sum(pbf_loro_bp$p < 0.05 & pbf_loro_bp$b > 0)),
  loro_min_abs_t = c(min(abs(pbf_loro_twfe$t)), NA_real_, min(abs(pbf_loro_bp$t))),
  ri_p = c(mean(abs(perm_pbf_twfe) >= abs(b0_pbf_twfe), na.rm=TRUE),
           mean(abs(perm_pbf_ry)   >= abs(b0_pbf_ry),   na.rm=TRUE),
           mean(abs(perm_pbf_bp)   >= abs(b0_pbf_bp),   na.rm=TRUE)),
  sm_r2yd  = c(sm_pbf_st$sensitivity_stats$r2yd.x, NA_real_, sm_pbf_bp$sensitivity_stats$r2yd.x),
  sm_rv_q1 = c(sm_pbf_st$sensitivity_stats$rv_q,   NA_real_, sm_pbf_bp$sensitivity_stats$rv_q),
  sm_rv_qa = c(sm_pbf_st$sensitivity_stats$rv_qa,  NA_real_, sm_pbf_bp$sensitivity_stats$rv_qa)
)
w2b_tbl <- bind_rows(w2b_rows)
write_csv(w2b_tbl,  file.path(out_dir, "kill_w2b_pbf_killbattery.csv"))
write_csv(w2b_diag, file.path(out_dir, "kill_w2b_pbf_loso_loro_ri_sense.csv"))

cat("\n--- W2b PBF Summary (log_Elec_ResInd_Ratio) ---\n")
print(as.data.frame(
  w2b_tbl %>% filter(y == "log_Elec_ResInd_Ratio") %>%
    select(split, spec, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)
cat("\n--- W2b PBF sunab() ATTs ---\n")
print(as.data.frame(
  w2b_es_df %>% filter(method == "sunab_ATT") %>% select(y, label, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)
cat("\n--- W2b PBF LOSO, LORO, RI & sensemakr ---\n")
print(as.data.frame(w2b_diag %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# CLAIM W2c: UnifiedRep_lag1 x Base_Mfg_Share -> ResInd Ratio & Ind Price
# ==============================================================================
cat("\n================================================================================\n")
cat("CLAIM W2c: UnifiedRep_lag1 x Base_Mfg_Share KILL BATTERY\n")
cat("================================================================================\n")

extractive_drop <- c("AK", "NV", "MT", "WY", "ND", "WV")
w2c_ys <- c("log_Elec_ResInd_Ratio", "log_Price_Elec_Ind", "log_Price_Elec_Res")
w2c_rows <- list()
add_w2c <- function(mod, term, y, split, spec) {
  w2c_rows[[length(w2c_rows) + 1]] <<- extract_term(mod, term, label = paste0(split, " | ", spec),
                                                    extra = list(y = y, split = split, spec = spec))
}

for (y in w2c_ys) {
  f_twfe   <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * Base_Mfg_c | State + Year"))
  f_ry     <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * Base_Mfg_c | State + CensusRegion^Year"))
  f_tr     <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * Base_Mfg_c | State[Year] + Year"))
  f_my     <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + Year"))
  f_my_ry  <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year"))
  f_my_tr  <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State[Year] + CensusRegion^Year"))
  f_hr     <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * (Base_Mfg_c + Base_CoalGen_c + Base_Mining_c + EverDeregulated + Base_Ideology_c) | State + CensusRegion^Year"))
  f_pol    <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) + UtilityDereg + EERS_bin_lag1 + pbf_lag1 + w4_electric_decoupling_21 + RPS_binding + log_RGDPpc + CDD_z + HDD_z | State + CensusRegion^Year"))
  f_comp   <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * Base_CompMfg_c + i(Year, Base_CompMfg_c) | State + Year"))
  f_comp_r <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * Base_CompMfg_c + i(Year, Base_CompMfg_c) | State + CensusRegion^Year"))
  f_emp    <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * Base_EmpMfg_c + i(Year, Base_EmpMfg_c) | State + Year"))
  f_emp_r  <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * Base_EmpMfg_c + i(Year, Base_EmpMfg_c) | State + CensusRegion^Year"))
  f_tv_gdp <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * GDP_Mfg_lag1 | State + CensusRegion^Year"))
  f_tv_cmp <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * Comp_Mfg_lag1 | State + CensusRegion^Year"))
  f_tv_emp <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * Emp_Mfg_lag1 | State + CensusRegion^Year"))
  f_dlr    <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * Base_Mfg_c | PairID^State + PairID^Year"))
  f_dlr_my <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | PairID^State + PairID^Year"))
  f_dlr_tr <- as.formula(paste0(y, " ~ UnifiedRep_lag1 * Base_Mfg_c | PairID^State + PairID^Year + State[Year]"))

  # Discovery
  add_w2c(feols(f_twfe,  data = p_disc, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "Disc40_98_16", "TWFE")
  add_w2c(feols(f_my_ry, data = p_disc, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "Disc40_98_16", "MfgYr_RegYr")
  add_w2c(feols(f_dlr,   data = ps_disc72_16, weights = ~w_invdeg, cluster = ~State + PairID), "UnifiedRep_lag1:Base_Mfg_c", y, "Disc72Pairs_98_16", "DLR_w")

  # Holdout A (10 states + 35 holdout border pairs)
  add_w2c(feols(f_twfe,  data = p_ha_16, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "HoldoutA10_98_16", "TWFE")
  add_w2c(feols(f_twfe,  data = p_ha_20, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "HoldoutA10_98_20", "TWFE")
  add_w2c(feols(f_my,    data = p_ha_20, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "HoldoutA10_98_20", "MfgYr_TWFE")
  add_w2c(feols(f_dlr,   data = ps_ha35_16, weights = ~w_invdeg, cluster = ~State + PairID), "UnifiedRep_lag1:Base_Mfg_c", y, "HoldoutA35Pairs_98_16", "DLR_w")
  add_w2c(feols(f_dlr,   data = ps_ha35_20, weights = ~w_invdeg, cluster = ~State + PairID), "UnifiedRep_lag1:Base_Mfg_c", y, "HoldoutA35Pairs_98_20", "DLR_w")
  add_w2c(feols(f_dlr_my,data = ps_ha35_20, weights = ~w_invdeg, cluster = ~State + PairID), "UnifiedRep_lag1:Base_Mfg_c", y, "HoldoutA35Pairs_98_20", "DLR_w_MfgYr")

  # Holdout B (Disc 40 extended to 2020 + Post-2016 interaction + 2010-2020 / 2014-2020 subsamples)
  add_w2c(feols(f_twfe,  data = p_hb_disc20, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "Disc40_98_20", "TWFE")
  add_w2c(feols(f_my_ry, data = p_hb_disc20, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "Disc40_98_20", "MfgYr_RegYr")
  add_w2c(feols(f_twfe,  data = p_full_20 %>% filter(Year >= 2010), cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_10_20", "TWFE")
  add_w2c(feols(f_twfe,  data = p_full_20 %>% filter(Year >= 2014), cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_14_20", "TWFE")
  m_p16 <- feols(as.formula(paste0(y, " ~ UnifiedRep_lag1 * Base_Mfg_c * post2016 + i(Year, Base_Mfg_c) | State + CensusRegion^Year")),
                 data = p_full_20, cluster = ~State)
  add_w2c(m_p16, "UnifiedRep_lag1:Base_Mfg_c:post2016", y, "Full50_98_20", "Post2016_Diff_MfgYr_RegYr")

  # Full 50 (1998-2016 and 1998-2020)
  add_w2c(feols(f_twfe,  data = p_full_16, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_98_16", "TWFE")
  add_w2c(feols(f_my_ry, data = p_full_16, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_98_16", "MfgYr_RegYr")
  add_w2c(feols(f_twfe,  data = p_full_20, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_98_20", "TWFE")
  add_w2c(feols(f_twfe,  data = p_full_20, cluster = ~State + Year), "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_98_20", "TWFE_2wayCl")
  add_w2c(feols(f_ry,    data = p_full_20, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_98_20", "RegYr")
  add_w2c(feols(f_tr,    data = p_full_20, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_98_20", "StateTrends")
  add_w2c(feols(f_my,    data = p_full_20, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_98_20", "MfgYr_TWFE")
  add_w2c(feols(f_my_ry, data = p_full_20, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_98_20", "MfgYr_RegYr")
  add_w2c(feols(f_my_tr, data = p_full_20, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_98_20", "MfgYr_StateTrends_RegYr")
  add_w2c(feols(f_hr,    data = p_full_20, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_98_20", "HorseRace_Mods_RegYr")
  add_w2c(feols(f_pol,   data = p_full_20, cluster = ~State), "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_98_20", "FullPolCtrls_MfgYr_RegYr")

  # Alternative Mfg codings
  add_w2c(feols(f_comp,   data = p_full_20, cluster = ~State), "UnifiedRep_lag1:Base_CompMfg_c", y, "Full50_98_20", "Alt_CompMfg_TWFE")
  add_w2c(feols(f_comp_r, data = p_full_20, cluster = ~State), "UnifiedRep_lag1:Base_CompMfg_c", y, "Full50_98_20", "Alt_CompMfg_RegYr")
  add_w2c(feols(f_emp,    data = p_full_20, cluster = ~State), "UnifiedRep_lag1:Base_EmpMfg_c",  y, "Full50_98_20", "Alt_EmpMfg_TWFE")
  add_w2c(feols(f_emp_r,  data = p_full_20, cluster = ~State), "UnifiedRep_lag1:Base_EmpMfg_c",  y, "Full50_98_20", "Alt_EmpMfg_RegYr")
  add_w2c(feols(f_tv_gdp, data = p_full_20, cluster = ~State), "UnifiedRep_lag1:GDP_Mfg_lag1",   y, "Full50_98_20", "Alt_TimeVar_GDP_Mfg")
  add_w2c(feols(f_tv_cmp, data = p_full_20, cluster = ~State), "UnifiedRep_lag1:Comp_Mfg_lag1",  y, "Full50_98_20", "Alt_TimeVar_Comp_Mfg")
  add_w2c(feols(f_tv_emp, data = p_full_20, cluster = ~State), "UnifiedRep_lag1:Emp_Mfg_lag1",   y, "Full50_98_20", "Alt_TimeVar_Emp_Mfg")

  # Drop extractive outliers (AK, NV, MT, WY, ND, WV) & drop AK+HI
  add_w2c(feols(f_twfe,  data = p_full_20 %>% filter(!State %in% extractive_drop), cluster = ~State),
          "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_98_20", "DropExtractive6_TWFE")
  add_w2c(feols(f_my_ry, data = p_full_20 %>% filter(!State %in% extractive_drop), cluster = ~State),
          "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_98_20", "DropExtractive6_MfgYr_RegYr")
  add_w2c(feols(f_tr,    data = p_full_20 %>% filter(!State %in% extractive_drop), cluster = ~State),
          "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_98_20", "DropExtractive6_StateTrends")
  add_w2c(feols(f_my_ry, data = p_full_20 %>% filter(!State %in% c("AK", "HI")), cluster = ~State),
          "UnifiedRep_lag1:Base_Mfg_c", y, "Full50_98_20", "DropAKHI_MfgYr_RegYr")

  # Full 107 Border Pairs
  add_w2c(feols(f_dlr,    data = ps_full107_16, weights = ~w_invdeg, cluster = ~State + PairID), "UnifiedRep_lag1:Base_Mfg_c", y, "Full107Pairs_98_16", "DLR_w")
  add_w2c(feols(f_dlr,    data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID), "UnifiedRep_lag1:Base_Mfg_c", y, "Full107Pairs_98_20", "DLR_w")
  add_w2c(feols(f_dlr,    data = ps_full107_20, cluster = ~State + PairID),                      "UnifiedRep_lag1:Base_Mfg_c", y, "Full107Pairs_98_20", "DLR_uw")
  add_w2c(feols(f_dlr_my, data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID), "UnifiedRep_lag1:Base_Mfg_c", y, "Full107Pairs_98_20", "DLR_w_MfgYr")
  add_w2c(feols(f_dlr_tr, data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID), "UnifiedRep_lag1:Base_Mfg_c", y, "Full107Pairs_98_20", "DLR_w_StateTrends")
  add_w2c(feols(f_dlr_my, data = ps_full107_20 %>% filter(!State %in% extractive_drop & !Partner %in% extractive_drop),
                weights = ~w_invdeg, cluster = ~State + PairID), "UnifiedRep_lag1:Base_Mfg_c", y, "Full107Pairs_98_20", "DLR_w_MfgYr_DropExtractive6")

  # Joint leads check
  m_jl <- feols(as.formula(paste0(y, " ~ UnifiedRep_lag1 + UnifiedRep_lead1 + UnifiedRep_lag1:Base_Mfg_c + UnifiedRep_lead1:Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year")),
                data = p_full_20, cluster = ~State)
  add_w2c(m_jl, "UnifiedRep_lag1:Base_Mfg_c",  y, "Full50_98_20", "JointLead1_lag1_MfgYr_RegYr")
  add_w2c(m_jl, "UnifiedRep_lead1:Base_Mfg_c", y, "Full50_98_20", "JointLead1_lead1_MfgYr_RegYr")
}
w2c_tbl <- bind_rows(w2c_rows)
write_csv(w2c_tbl, file.path(out_dir, "kill_w2c_unifiedrep_mfg_killbattery.csv"))

cat("\n--- W2c Summary Print (log_Elec_ResInd_Ratio) ---\n")
print(as.data.frame(
  w2c_tbl %>% filter(y == "log_Elec_ResInd_Ratio") %>%
    select(split, spec, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)

cat("\n--- W2c Summary Print (log_Price_Elec_Ind & log_Price_Elec_Res, key specs) ---\n")
print(as.data.frame(
  w2c_tbl %>% filter(y %in% c("log_Price_Elec_Ind", "log_Price_Elec_Res"),
                     spec %in% c("TWFE", "MfgYr_RegYr", "StateTrends", "DropExtractive6_MfgYr_RegYr", "DLR_w", "DLR_w_MfgYr", "Alt_CompMfg_RegYr", "Alt_EmpMfg_RegYr")) %>%
    select(y, split, spec, est, se, t, p) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)

# W2c Event Study of first FlipToUnifiedRep x Base_Mfg_c (Full 50 & Disc 40) + Tertiles
build_rep_es <- function(df, lbl) {
  ev_df <- df %>%
    group_by(State) %>%
    mutate(first_flip = if (any(FlipToUnifiedRep == 1, na.rm = TRUE)) min(Year[FlipToUnifiedRep == 1], na.rm = TRUE) else NA_integer_) %>%
    ungroup() %>%
    mutate(
      ev_rep = if_else(!is.na(first_flip), Year - first_flip, -999L),
      ev_bin = case_when(is.na(first_flip) ~ -999L, ev_rep <= -4 ~ -4L, ev_rep >= 5 ~ 5L, TRUE ~ as.integer(ev_rep))
    )
  map_dfr(c("log_Elec_ResInd_Ratio", "log_Price_Elec_Ind", "log_Price_Elec_Res"), function(y) {
    m <- feols(as.formula(paste0(y, " ~ i(ev_bin, Base_Mfg_c, ref = c(-1, -999)) + i(ev_bin, ref = c(-1, -999)) | State + CensusRegion^Year")),
               data = ev_df, cluster = ~State)
    ct <- coeftable(m)
    rows <- grep("Base_Mfg_c", rownames(ct), value = TRUE)
    tibble(
      label = lbl, y = y,
      horizon = as.integer(sub("ev_bin::(-?[0-9]+):Base_Mfg_c", "\\1", rows)),
      est = ct[rows, 1], se = ct[rows, 2], t = ct[rows, 3], p = ct[rows, 4], n = nobs(m)
    )
  })
}
w2c_es <- bind_rows(
  build_rep_es(p_disc,    "Disc40_98_16_RegYr"),
  build_rep_es(p_full_20, "Full50_98_20_RegYr"),
  build_rep_es(p_full_20 %>% filter(!State %in% extractive_drop), "Full50_DropExtractive6_RegYr")
)
write_csv(w2c_es, file.path(out_dir, "kill_w2c_unifiedrep_mfg_es.csv"))

cat("\n--- W2c Event Study (Full50_98_20_RegYr) ---\n")
print(as.data.frame(
  w2c_es %>% filter(label == "Full50_98_20_RegYr", y %in% c("log_Elec_ResInd_Ratio", "log_Price_Elec_Ind")) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)

# Tertile split on Full 50 (1998-2020)
cat("\n--- W2c Marginal Effect of UnifiedRep_lag1 by Base_Mfg_Share Tertile (Full 50, 1998-2020) ---\n")
p50_t <- p_full_20 %>% mutate(mfg_t = ntile(Base_Mfg_Share, 3))
for (tt in 1:3) {
  sub <- p50_t %>% filter(mfg_t == tt)
  mr <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 | State + Year, data = sub, cluster = ~State)
  mi <- feols(log_Price_Elec_Ind    ~ UnifiedRep_lag1 | State + Year, data = sub, cluster = ~State)
  mh <- feols(log_Price_Elec_Res    ~ UnifiedRep_lag1 | State + Year, data = sub, cluster = ~State)
  cat(sprintf("Tertile %d (Mfg %.1f-%.1f%%): ResInd=%.4f (p=%.4f) | Ind=%.4f (p=%.4f) | Res=%.4f (p=%.4f)\n",
              tt, min(sub$Base_Mfg_Share), max(sub$Base_Mfg_Share),
              coef(mr)[1], pvalue(mr)[1], coef(mi)[1], pvalue(mi)[1], coef(mh)[1], pvalue(mh)[1]))
}

# W2c LOSO (50 states), LORO (4 regions), Permutation RI (B = 500: permute UnifiedRep AND permute Base_Mfg_c), sensemakr
m_w2c_twfe <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c | State + Year, data = p_full_20, cluster = ~State)
m_w2c_myry <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year, data = p_full_20, cluster = ~State)
m_w2c_dlr  <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | PairID^State + PairID^Year,
                    data = ps_full107_20, weights = ~w_invdeg, cluster = ~State + PairID)

w2c_loso_twfe <- map_dfr(all_states50, function(s) {
  m <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c | State + Year, data = p_full_20 %>% filter(State != s), cluster = ~State)
  tibble(drop = s, b = coef(m)["UnifiedRep_lag1:Base_Mfg_c"], t = coeftable(m)["UnifiedRep_lag1:Base_Mfg_c", 3], p = coeftable(m)["UnifiedRep_lag1:Base_Mfg_c", 4])
})
w2c_loso_myry <- map_dfr(all_states50, function(s) {
  m <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year,
             data = p_full_20 %>% filter(State != s), cluster = ~State)
  tibble(drop = s, b = coef(m)["UnifiedRep_lag1:Base_Mfg_c"], t = coeftable(m)["UnifiedRep_lag1:Base_Mfg_c", 3], p = coeftable(m)["UnifiedRep_lag1:Base_Mfg_c", 4])
})
w2c_loro_myry <- map_dfr(all_regions, function(r) {
  m <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year,
             data = p_full_20 %>% filter(CensusRegion != r), cluster = ~State)
  tibble(drop = r, b = coef(m)["UnifiedRep_lag1:Base_Mfg_c"], t = coeftable(m)["UnifiedRep_lag1:Base_Mfg_c", 3], p = coeftable(m)["UnifiedRep_lag1:Base_Mfg_c", 4])
})
w2c_loro_twfe <- map_dfr(all_regions, function(r) {
  m <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c | State + Year,
             data = p_full_20 %>% filter(CensusRegion != r), cluster = ~State)
  tibble(drop = r, b = coef(m)["UnifiedRep_lag1:Base_Mfg_c"], t = coeftable(m)["UnifiedRep_lag1:Base_Mfg_c", 3], p = coeftable(m)["UnifiedRep_lag1:Base_Mfg_c", 4])
})

# Permutation RI (B = 500): (1) permute UnifiedRep trajectories across states, (2) permute Base_Mfg_c across states
b0_w2c_twfe <- coef(m_w2c_twfe)["UnifiedRep_lag1:Base_Mfg_c"]
b0_w2c_myry <- coef(m_w2c_myry)["UnifiedRep_lag1:Base_Mfg_c"]
rep_traj <- p_full_20 %>% select(State, Year, UnifiedRep_lag1)
mfg_vec  <- p_full_20 %>% distinct(State, Base_Mfg_c)
st_w2c_base <- p_full_20 %>% select(State, Year, CensusRegion, log_Elec_ResInd_Ratio, UnifiedRep_lag1, Base_Mfg_c)

perm_rep_twfe <- numeric(B_ri); perm_rep_myry <- numeric(B_ri)
perm_mfg_twfe <- numeric(B_ri); perm_mfg_myry <- numeric(B_ri)
for (b_i in seq_len(B_ri)) {
  # (1) Permute UnifiedRep trajectories across states
  pmap <- tibble(State = all_states50, PermState = sample(all_states50))
  rp <- rep_traj %>% left_join(pmap, by = c("State" = "PermState")) %>% select(State = State.y, Year, rp = UnifiedRep_lag1)
  d1 <- st_w2c_base %>% left_join(rp, by = c("State", "Year"))
  perm_rep_twfe[b_i] <- coef(feols(log_Elec_ResInd_Ratio ~ rp * Base_Mfg_c | State + Year, data = d1))["rp:Base_Mfg_c"]
  perm_rep_myry[b_i] <- coef(feols(log_Elec_ResInd_Ratio ~ rp * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year, data = d1))["rp:Base_Mfg_c"]
  # (2) Permute Base_Mfg_c across states
  mp <- tibble(State = all_states50, mfg_p = sample(mfg_vec$Base_Mfg_c))
  d2 <- st_w2c_base %>% left_join(mp, by = "State")
  perm_mfg_twfe[b_i] <- coef(feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * mfg_p | State + Year, data = d2))["UnifiedRep_lag1:mfg_p"]
  perm_mfg_myry[b_i] <- coef(feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * mfg_p + i(Year, mfg_p) | State + CensusRegion^Year, data = d2))["UnifiedRep_lag1:mfg_p"]
}

# sensemakr for W2c (TWFE and MfgYr + Region^Year)
m_w2c_lm1 <- lm(log_Elec_ResInd_Ratio ~ UnifiedRep_x_Mfg + UnifiedRep_lag1 + UtilityDereg + log_RGDPpc + factor(State) + factor(Year),
                data = p_full_20)
sm_w2c_1 <- sensemakr(m_w2c_lm1, treatment = "UnifiedRep_x_Mfg", benchmark_covariates = c("UtilityDereg", "log_RGDPpc"), kd = 1)
m_w2c_lm2 <- lm(log_Elec_ResInd_Ratio ~ UnifiedRep_x_Mfg + UnifiedRep_lag1 + UtilityDereg + log_RGDPpc + factor(Year):Base_Mfg_c + factor(State) + factor(CensusRegion):factor(Year),
                data = p_full_20)
sm_w2c_2 <- sensemakr(m_w2c_lm2, treatment = "UnifiedRep_x_Mfg", benchmark_covariates = c("UtilityDereg", "log_RGDPpc"), kd = 1)

w2c_diag <- tibble(
  spec = c("Full50_TWFE", "Full50_MfgYr_RegYr"),
  b = c(b0_w2c_twfe, b0_w2c_myry),
  p = c(coeftable(m_w2c_twfe)["UnifiedRep_lag1:Base_Mfg_c", 4], coeftable(m_w2c_myry)["UnifiedRep_lag1:Base_Mfg_c", 4]),
  loso_pass_05 = c(sum(w2c_loso_twfe$p < 0.05 & sign(w2c_loso_twfe$b) == sign(b0_w2c_twfe)),
                   sum(w2c_loso_myry$p < 0.05 & sign(w2c_loso_myry$b) == sign(b0_w2c_myry))),
  loso_n = c(50L, 50L),
  loso_min_abs_t = c(min(abs(w2c_loso_twfe$t)), min(abs(w2c_loso_myry$t))),
  loso_worst = c(w2c_loso_twfe$drop[which.min(abs(w2c_loso_twfe$t))], w2c_loso_myry$drop[which.min(abs(w2c_loso_myry$t))]),
  loro_pass_05 = c(sum(w2c_loro_twfe$p < 0.05 & sign(w2c_loro_twfe$b) == sign(b0_w2c_twfe)),
                   sum(w2c_loro_myry$p < 0.05 & sign(w2c_loro_myry$b) == sign(b0_w2c_myry))),
  loro_min_abs_t = c(min(abs(w2c_loro_twfe$t)), min(abs(w2c_loro_myry$t))),
  loro_worst = c(w2c_loro_twfe$drop[which.min(abs(w2c_loro_twfe$t))], w2c_loro_myry$drop[which.min(abs(w2c_loro_myry$t))]),
  ri_p_permRep = c(mean(abs(perm_rep_twfe) >= abs(b0_w2c_twfe), na.rm=TRUE), mean(abs(perm_rep_myry) >= abs(b0_w2c_myry), na.rm=TRUE)),
  ri_p_permMfg = c(mean(abs(perm_mfg_twfe) >= abs(b0_w2c_twfe), na.rm=TRUE), mean(abs(perm_mfg_myry) >= abs(b0_w2c_myry), na.rm=TRUE)),
  sm_r2yd  = c(sm_w2c_1$sensitivity_stats$r2yd.x, sm_w2c_2$sensitivity_stats$r2yd.x),
  sm_rv_q1 = c(sm_w2c_1$sensitivity_stats$rv_q,   sm_w2c_2$sensitivity_stats$rv_q),
  sm_rv_qa = c(sm_w2c_1$sensitivity_stats$rv_qa,  sm_w2c_2$sensitivity_stats$rv_qa)
)
write_csv(w2c_diag, file.path(out_dir, "kill_w2c_unifiedrep_mfg_loso_loro_ri_sense.csv"))
cat("\n--- W2c LOSO, LORO, Permutation RI (B=500) & sensemakr ---\n")
print(as.data.frame(w2c_diag %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

cat("\nALL KILL-W2 TESTS COMPLETED SUCCESSFULLY.\n")
