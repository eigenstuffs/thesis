#!/usr/bin/env Rscript
# ==============================================================================
# RED-TEAM R4 — TARGET 2: W2c (Unified-Legislature x Manufacturing -> Industrial Rates)
# Mission: Test the TRUE Unified-Government estimand (UnifiedAny_lag1 x Base_Mfg_c,
# i.e. Unified Legislature vs Split Legislature) directly across:
#   1. Regulated PUC vs Deregulated states + Full 50 & 107 Border Pairs
#   2. Holdout A (all 10 states, Regulated-only vs Deregulated-only, 35 pairs) & Holdout B
#   3. Symmetric Event Studies: FlipToUnifiedAny x Mfg AND FlipToDivided x Mfg
#      (and separately for Q1 low-Mfg and Q4 high-Mfg states!)
#   4. Placebo Outcomes: Unregulated fuel prices (log_Price_Gas_Ind, log_Price_Gas_Elec,
#      log_Price_Coal_Elec, log_Price_Dist_Ind, log_Price_MotorGas), log_Price_Elec_Res,
#      log_Price_Elec_Com, Utilities GDP (SAGDP2N), EITE GDP, Gen_IPP_Share
#   5. Outlier & Functional Form Stress: Drop extractive/outlier states
#      (AK, HI, NV, WY, ND, WV, MT), non-parametric quartiles & tertiles,
#      EITE_Mfg_Share (Primary Metals + Chemicals + Paper + Petroleum/Coal from SAGDP2N),
#      50/50 LOSO, 4/4 LORO, RI (B=500), and sensemakr!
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

extract_term <- function(mod, term, extra = list()) {
  if (is.null(mod)) return(tibble())
  ct <- tryCatch(coeftable(mod), error = function(e) NULL)
  if (is.null(ct) || !(term %in% rownames(ct))) return(tibble())
  out <- tibble(
    term = term,
    est  = unname(ct[term, 1]),
    se   = unname(ct[term, 2]),
    t    = unname(ct[term, 3]),
    p    = unname(ct[term, 4]),
    n    = nobs(mod)
  )
  for (nm in names(extra)) out[[nm]] <- extra[[nm]]
  out
}

# ------------------------------------------------------------------------------
# 0. LOAD MASTER PANEL + BUILD EITE MFG SHARE & UTILITIES GDP FROM BEA SAGDP2N
# ------------------------------------------------------------------------------
cat("================================================================================\n")
cat("W2c RED-TEAM R4: BUILDING BEA SAGDP2N EITE SHARES & UNIFIED-GOV PANEL\n")
cat("================================================================================\n")

raw <- readRDS(file.path(data_root, "master_panel_v2.rds"))
borders_all <- read.csv(file.path(data_root, "state_borders.csv"), stringsAsFactors = FALSE)
all_states50 <- sort(unique(raw$State))

# Parse BEA SAGDP2N for all 50 states:
#   LineCode 1  = All industry total
#   LineCode 10 = Utilities
#   LineCode 12 = Manufacturing
#   LineCode 16 = Primary metal manufacturing (331)
#   LineCode 29 = Paper manufacturing (322)
#   LineCode 31 = Petroleum and coal products manufacturing (324)
#   LineCode 32 = Chemical manufacturing (325)
read_sagdp_st <- function(st) {
  f <- file.path(data_root, sprintf("repo_data/replication/outcome_data/StateGDP/SAGDP2N_%s_1997_2021.csv", st))
  if (!file.exists(f)) return(tibble())
  df <- read.csv(f, stringsAsFactors = FALSE) %>%
    filter(LineCode %in% c(1, 10, 12, 16, 29, 31, 32)) %>%
    select(LineCode, num_range("X", 1998:2020)) %>%
    mutate(across(starts_with("X"), as.character)) %>%
    pivot_longer(starts_with("X"), names_to = "Year", values_to = "val") %>%
    mutate(
      State = st,
      Year  = as.integer(sub("^X", "", Year)),
      val   = suppressWarnings(as.numeric(val))
    ) %>%
    pivot_wider(names_from = LineCode, values_from = val, names_prefix = "L")
  df %>%
    mutate(
      # Sum available EITE sub-industries (handle rare BEA (D) suppression cleanly!)
      EITE_n_obs   = (!is.na(L16)) + (!is.na(L29)) + (!is.na(L31)) + (!is.na(L32)),
      EITE_sum     = rowSums(cbind(L16, L29, L31, L32), na.rm = TRUE),
      EITE_GDP_Share = if_else(EITE_n_obs >= 2 & !is.na(L1) & L1 > 0, 100 * EITE_sum / L1, NA_real_),
      Util_GDP_MUSD  = L10,
      log_Util_GDP   = if_else(!is.na(L10) & L10 > 0, log(L10), NA_real_),
      Mfg_GDP_MUSD   = L12,
      log_Mfg_GDP    = if_else(!is.na(L12) & L12 > 0, log(L12), NA_real_)
    ) %>%
    select(State, Year, EITE_GDP_Share, EITE_n_obs, Util_GDP_MUSD, log_Util_GDP, Mfg_GDP_MUSD, log_Mfg_GDP)
}
bea_df <- map_dfr(all_states50, read_sagdp_st)

# Load extra industrial fuel prices from raw_prices.csv
rp_extra <- read.csv(file.path(data_root, "repo_data/extra_history/raw_prices.csv"), stringsAsFactors = FALSE) %>%
  filter(MSN %in% c("DFICD", "CLICD"), State %in% all_states50) %>%
  select(State, MSN, num_range("X", 1998:2020)) %>%
  pivot_longer(starts_with("X"), names_to = "Year", values_to = "val") %>%
  mutate(Year = as.integer(sub("^X", "", Year)), val = as.numeric(val)) %>%
  pivot_wider(names_from = MSN, values_from = val)

panel <- raw %>%
  left_join(bea_df, by = c("State", "Year")) %>%
  left_join(rp_extra, by = c("State", "Year")) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    # Outcomes
    log_Price_Elec_Ind  = log(Price_Elec_Ind),
    log_Price_Elec_Res  = log(Price_Elec_Res),
    log_Price_Elec_Com  = log(Price_Elec_Com),
    log_Price_Gas_Ind   = if_else(Price_Gas_Ind > 0, log(Price_Gas_Ind), NA_real_),
    log_Price_Gas_Elec  = if_else(Price_Gas_Elec > 0, log(Price_Gas_Elec), NA_real_),
    log_Price_Coal_Elec = if_else(Price_Coal_Elec > 0, log(Price_Coal_Elec), NA_real_),
    log_Price_Dist_Ind  = if_else(DFICD > 0, log(DFICD), NA_real_),
    log_Price_MotorGas  = if_else(Price_MotorGas > 0, log(Price_MotorGas), NA_real_),
    log_Elec_Ind_pc     = log(Elec_Ind_pc_MMBtu),
    log_RGDPpc          = log(RealGDPPerCapita_2012USD),

    # Baseline 1998 shares
    Base_Mfg_Share      = first(GDP_Manufacturing_Share[Year == 1998]),
    Base_CompMfg_Share  = first(Comp_Manufacturing_Share[Year == 1998]),
    Base_EmpMfg_Share   = first(Emp_Manufacturing_Share[Year == 1998]),
    Base_EITE_Share     = first(EITE_GDP_Share[Year == 1998]),
    Base_GasShare_98    = first(Gen_Gas_Share[Year == 1998]),
    Base_CoalShare_98   = first(Gen_Coal_Share[Year == 1998]),

    # TRUE Unified-Legislature variables (1 = Unified Rep or Unified Dem; 0 = Split Legislature)
    UnifiedAny          = case_when(is.na(SplitLegislature) ~ NA_integer_, TRUE ~ as.integer(SplitLegislature == 0L)),
    UnifiedAny_lag1     = lag(UnifiedAny, 1),
    UnifiedAny_lag2     = lag(UnifiedAny, 2),
    UnifiedAny_lead1    = lead(UnifiedAny, 1),
    UnifiedAny_lead2    = lead(UnifiedAny, 2),
    UnifiedDem_lag1     = lag(UnifiedDem, 1),
    FlipToUnifiedAny    = as.integer(UnifiedAny == 1L & lag(UnifiedAny, 1) == 0L),
    FlipToDivided       = as.integer(UnifiedAny == 0L & lag(UnifiedAny, 1) == 1L)
  ) %>%
  ungroup() %>%
  mutate(
    Base_Mfg_c     = Base_Mfg_Share     - mean(Base_Mfg_Share,     na.rm = TRUE),
    Base_CompMfg_c = Base_CompMfg_Share - mean(Base_CompMfg_Share, na.rm = TRUE),
    Base_EmpMfg_c  = Base_EmpMfg_Share  - mean(Base_EmpMfg_Share,  na.rm = TRUE),
    Base_EITE_c    = Base_EITE_Share    - mean(Base_EITE_Share,    na.rm = TRUE),
    UnifiedAny_x_Mfg = UnifiedAny_lag1 * Base_Mfg_c,
    post2016       = as.integer(Year >= 2017)
  )

# Check EITE coverage
cat("Base_EITE_Share (1998) summary across 50 states:\n")
print(summary(panel %>% filter(Year == 1998) %>% pull(Base_EITE_Share)))
cat("States with missing Base_EITE_Share (1998):\n")
print(panel %>% filter(Year == 1998, is.na(Base_EITE_Share)) %>% pull(State))

# Build 107 border-pair stack
state_meta <- panel %>% distinct(State, CensusRegion, EverDeregulated, holdout_state)
ha_states  <- sort(unique(panel$State[panel$holdout_state]))
adj <- bind_rows(
  borders_all %>% transmute(PairID, State = State1, Partner = State2),
  borders_all %>% transmute(PairID, State = State2, Partner = State1)
)
deg <- adj %>% count(State, name = "n_nbrs")
ps107 <- adj %>%
  left_join(deg, by = "State") %>%
  mutate(w_invdeg = 1 / n_nbrs) %>%
  inner_join(panel, by = "State", relationship = "many-to-many") %>%
  left_join(state_meta %>% rename(PartnerRegion = CensusRegion, PartnerDereg = EverDeregulated, PartnerHoldout = holdout_state),
            by = c("Partner" = "State")) %>%
  mutate(
    pair_regime = case_when(
      EverDeregulated == 0 & PartnerDereg == 0 ~ "Both_Regulated",
      EverDeregulated == 1 & PartnerDereg == 1 ~ "Both_Deregulated",
      TRUE ~ "Cross_Regime"
    ),
    pair_ha = as.integer(holdout_state | PartnerHoldout)
  )
ps35 <- ps107 %>% filter(pair_ha == 1)

# ------------------------------------------------------------------------------
# 1. DIRECT TEST OF TRUE ESTIMAND: UnifiedAny_lag1 x Base_Mfg_c
#    Across Full 50, Regulated vs Deregulated, Holdout A, Holdout B, Outliers, EITE!
# ------------------------------------------------------------------------------
cat("\n================================================================================\n")
cat("1. CORE TEST OF UnifiedAny_lag1 x Base_Mfg_c (REGULATED vs DEREGULATED, HOLDOUTS)\n")
cat("================================================================================\n")

extractive7 <- c("AK", "HI", "NV", "WY", "ND", "WV", "MT")
w2c_rows <- list()
add_w <- function(mod, term, y, sample_nm, spec_nm) {
  w2c_rows[[length(w2c_rows) + 1]] <<- extract_term(mod, term, list(y = y, sample = sample_nm, spec = spec_nm))
}

for (y in c("log_Price_Elec_Ind", "log_Elec_ResInd_Ratio", "log_Price_Elec_Res")) {
  f_twfe    <- as.formula(paste0(y, " ~ UnifiedAny_lag1 * Base_Mfg_c | State + Year"))
  f_my      <- as.formula(paste0(y, " ~ UnifiedAny_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + Year"))
  f_my_ry   <- as.formula(paste0(y, " ~ UnifiedAny_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year"))
  f_tr      <- as.formula(paste0(y, " ~ UnifiedAny_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State[Year] + CensusRegion^Year"))
  f_ctrls   <- as.formula(paste0(y, " ~ UnifiedAny_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) + log_RGDPpc + CDD_z + HDD_z + UtilityDereg + i(Year, Base_GasShare_98) + i(Year, Base_CoalShare_98) | State + CensusRegion^Year"))
  f_eite    <- as.formula(paste0(y, " ~ UnifiedAny_lag1 * Base_EITE_c + i(Year, Base_EITE_c) | State + CensusRegion^Year"))
  f_comp    <- as.formula(paste0(y, " ~ UnifiedAny_lag1 * Base_CompMfg_c + i(Year, Base_CompMfg_c) | State + CensusRegion^Year"))
  f_emp     <- as.formula(paste0(y, " ~ UnifiedAny_lag1 * Base_EmpMfg_c + i(Year, Base_EmpMfg_c) | State + CensusRegion^Year"))
  f_dlr     <- as.formula(paste0(y, " ~ UnifiedAny_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | PairID^State + PairID^Year"))

  # A. Full 50 (1998-2020)
  add_w(feols(f_twfe,  data = panel, cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Full50_98_20", "TWFE")
  add_w(feols(f_my,    data = panel, cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Full50_98_20", "MfgYr_TWFE")
  add_w(feols(f_my_ry, data = panel, cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Full50_98_20", "MfgYr_RegYr")
  add_w(feols(f_tr,    data = panel, cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Full50_98_20", "MfgYr_StateTrends_RegYr")
  add_w(feols(f_ctrls, data = panel, cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Full50_98_20", "MfgYr_RegYr_MacroFuelCtrls")
  add_w(feols(f_dlr,   data = ps107, weights = ~w_invdeg, cluster = ~State + PairID), "UnifiedAny_lag1:Base_Mfg_c", y, "Pairs107_98_20", "DLR_w_MfgYr")

  # B. Regulated PUC (EverDeregulated == 0) vs Deregulated (EverDeregulated == 1)
  p_reg   <- panel %>% filter(EverDeregulated == 0)
  p_dereg <- panel %>% filter(EverDeregulated == 1)

  add_w(feols(f_twfe,  data = p_reg,   cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Regulated33_98_20", "TWFE")
  add_w(feols(f_my,    data = p_reg,   cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Regulated33_98_20", "MfgYr_TWFE")
  add_w(feols(f_my_ry, data = p_reg,   cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Regulated33_98_20", "MfgYr_RegYr")
  add_w(feols(f_tr,    data = p_reg,   cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Regulated33_98_20", "MfgYr_StateTrends_RegYr")
  add_w(feols(f_ctrls, data = p_reg,   cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Regulated33_98_20", "MfgYr_RegYr_MacroFuelCtrls")
  add_w(feols(f_eite,  data = p_reg,   cluster = ~State), "UnifiedAny_lag1:Base_EITE_c", y, "Regulated33_98_20", "Alt_EITE_Mfg_RegYr")
  add_w(feols(f_comp,  data = p_reg,   cluster = ~State), "UnifiedAny_lag1:Base_CompMfg_c", y, "Regulated33_98_20", "Alt_CompMfg_RegYr")
  add_w(feols(f_emp,   data = p_reg,   cluster = ~State), "UnifiedAny_lag1:Base_EmpMfg_c", y, "Regulated33_98_20", "Alt_EmpMfg_RegYr")
  add_w(feols(f_dlr,   data = ps107 %>% filter(pair_regime == "Both_Regulated"), weights = ~w_invdeg, cluster = ~State + PairID),
        "UnifiedAny_lag1:Base_Mfg_c", y, "Pairs_BothReg_98_20", "DLR_w_MfgYr")

  add_w(feols(f_twfe,  data = p_dereg, cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Deregulated17_98_20", "TWFE")
  add_w(feols(f_my_ry, data = p_dereg, cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Deregulated17_98_20", "MfgYr_RegYr")
  add_w(feols(f_dlr,   data = ps107 %>% filter(pair_regime == "Both_Deregulated"), weights = ~w_invdeg, cluster = ~State + PairID),
        "UnifiedAny_lag1:Base_Mfg_c", y, "Pairs_BothDereg_98_20", "DLR_w_MfgYr")

  # Formal triple interaction: UnifiedAny_lag1 * Base_Mfg_c * EverDeregulated
  m_trip <- feols(as.formula(paste0(y, " ~ UnifiedAny_lag1 * Base_Mfg_c * EverDeregulated + i(Year, Base_Mfg_c) + i(Year, EverDeregulated) | State + CensusRegion^Year")),
                  data = panel, cluster = ~State)
  add_w(m_trip, "UnifiedAny_lag1:Base_Mfg_c", y, "TripleInt_Full50", "Regulated_Slope")
  add_w(m_trip, "UnifiedAny_lag1:Base_Mfg_c:EverDeregulated", y, "TripleInt_Full50", "Dereg_Minus_Reg_Diff")

  # C. OUTLIER STRESS: Drop extractive7 (AK, HI, NV, WY, ND, WV, MT) AND drop NV/AK individually!
  add_w(feols(f_my_ry, data = panel %>% filter(!State %in% extractive7), cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Full50_DropExtractive7", "MfgYr_RegYr")
  add_w(feols(f_my_ry, data = p_reg %>% filter(!State %in% extractive7), cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Regulated_DropExtractive7", "MfgYr_RegYr")
  add_w(feols(f_twfe,  data = p_reg %>% filter(!State %in% extractive7), cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Regulated_DropExtractive7", "TWFE")
  add_w(feols(f_my_ry, data = p_reg %>% filter(State != "NV"), cluster = ~State),           "UnifiedAny_lag1:Base_Mfg_c", y, "Regulated_DropNV", "MfgYr_RegYr")
  add_w(feols(f_my_ry, data = p_reg %>% filter(!State %in% c("NV", "AK", "CO")), cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Regulated_DropNV_AK_CO", "MfgYr_RegYr")

  # D. HOLDOUT A & HOLDOUT B!
  p_disc <- panel %>% filter(!holdout_state, Year <= 2016)
  p_ha   <- panel %>% filter(holdout_state)
  p_ha_r <- panel %>% filter(holdout_state, EverDeregulated == 0)
  p_ha_d <- panel %>% filter(holdout_state, EverDeregulated == 1)

  add_w(feols(f_my_ry, data = p_disc, cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Disc40_98_16", "MfgYr_RegYr")
  add_w(feols(f_my_ry, data = p_disc %>% filter(EverDeregulated == 0), cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "DiscReg28_98_16", "MfgYr_RegYr")
  add_w(feols(f_twfe,  data = p_ha,   cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "HoldoutA_All10_98_20", "TWFE")
  add_w(feols(f_my,    data = p_ha,   cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "HoldoutA_All10_98_20", "MfgYr_TWFE")
  add_w(feols(f_twfe,  data = p_ha_r, cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "HoldoutA_Reg5_98_20", "TWFE")
  add_w(feols(f_twfe,  data = p_ha_d, cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "HoldoutA_Dereg5_98_20", "TWFE")
  add_w(feols(f_dlr,   data = ps35, weights = ~w_invdeg, cluster = ~State + PairID), "UnifiedAny_lag1:Base_Mfg_c", y, "HoldoutA_35Pairs_98_20", "DLR_w_MfgYr")
  add_w(feols(f_dlr,   data = ps35 %>% filter(pair_regime == "Both_Regulated"), weights = ~w_invdeg, cluster = ~State + PairID),
        "UnifiedAny_lag1:Base_Mfg_c", y, "HoldoutA_BothRegPairs_98_20", "DLR_w_MfgYr")

  # Holdout B: 2017-2020 extension & post2016 interaction in Regulated states
  add_w(feols(f_my_ry, data = p_reg %>% filter(Year >= 2010), cluster = ~State), "UnifiedAny_lag1:Base_Mfg_c", y, "Regulated33_10_20", "MfgYr_RegYr")
  m_hb <- feols(as.formula(paste0(y, " ~ UnifiedAny_lag1 * Base_Mfg_c * post2016 + i(Year, Base_Mfg_c) | State + CensusRegion^Year")),
                data = p_reg, cluster = ~State)
  add_w(m_hb, "UnifiedAny_lag1:Base_Mfg_c:post2016", y, "Regulated33_98_20", "Post2016_Diff_MfgYr_RegYr")

  # E. SEPARATE UnifiedRep vs UnifiedDem (vs Split) inside Regulated33!
  m_part <- feols(as.formula(paste0(y, " ~ UnifiedRep_lag1 * Base_Mfg_c + UnifiedDem_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year")),
                  data = p_reg, cluster = ~State)
  add_w(m_part, "UnifiedRep_lag1:Base_Mfg_c", y, "Regulated33_PartisanSplit", "UnifiedRep_vs_Split")
  add_w(m_part, "UnifiedDem_lag1:Base_Mfg_c", y, "Regulated33_PartisanSplit", "UnifiedDem_vs_Split")
}

w2c_core <- bind_rows(w2c_rows)
write_csv(w2c_core, file.path(out_dir, "redteam_r4_w2c_unifiedany_core.csv"))

cat("\n--- W2c Core Table: UnifiedAny_lag1 x Base_Mfg_c -> log_Price_Elec_Ind ---\n")
print(as.data.frame(
  w2c_core %>% filter(y == "log_Price_Elec_Ind") %>%
    select(sample, spec, term, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)

cat("\n--- W2c Core Table: UnifiedAny_lag1 x Base_Mfg_c -> log_Elec_ResInd_Ratio ---\n")
print(as.data.frame(
  w2c_core %>% filter(y == "log_Elec_ResInd_Ratio") %>%
    select(sample, spec, term, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)

# ------------------------------------------------------------------------------
# 2. NON-PARAMETRIC QUARTILES & TERTILES (REGULATED vs FULL 50, WITH/WITHOUT NV+AK)
# ------------------------------------------------------------------------------
cat("\n================================================================================\n")
cat("2. NON-PARAMETRIC QUARTILES OF Base_Mfg_Share (UnifiedAny_lag1 MARGINAL EFFECTS)\n")
cat("================================================================================\n")

q_rows <- list()
for (sub_nm in c("Full50", "Regulated33", "Regulated_DropExtractive7")) {
  df_s <- if (sub_nm == "Full50") panel else if (sub_nm == "Regulated33") panel %>% filter(EverDeregulated == 0) else panel %>% filter(EverDeregulated == 0, !State %in% extractive7)
  st_q <- df_s %>% distinct(State, Base_Mfg_Share) %>% mutate(mfg_q = ntile(Base_Mfg_Share, 4))
  df_q <- df_s %>% left_join(st_q %>% select(State, mfg_q), by = "State")
  for (qq in 1:4) {
    sq <- df_q %>% filter(mfg_q == qq)
    n_sw <- sq %>% group_by(State) %>% summarise(sw = any(UnifiedAny_lag1 == 1, na.rm=TRUE) & any(UnifiedAny_lag1 == 0, na.rm=TRUE), .groups="drop") %>% pull(sw) %>% sum()
    sw_sts <- sq %>% group_by(State) %>% summarise(sw = any(UnifiedAny_lag1 == 1, na.rm=TRUE) & any(UnifiedAny_lag1 == 0, na.rm=TRUE), .groups="drop") %>% filter(sw) %>% pull(State) %>% paste(collapse=",")
    mi <- feols(log_Price_Elec_Ind    ~ UnifiedAny_lag1 | State + Year, data = sq, cluster = ~State)
    mr <- feols(log_Elec_ResInd_Ratio ~ UnifiedAny_lag1 | State + Year, data = sq, cluster = ~State)
    mh <- feols(log_Price_Elec_Res    ~ UnifiedAny_lag1 | State + Year, data = sq, cluster = ~State)
    q_rows[[length(q_rows) + 1]] <- tibble(
      sample = sub_nm, quartile = paste0("Q", qq),
      mfg_min = round(min(sq$Base_Mfg_Share), 1), mfg_max = round(max(sq$Base_Mfg_Share), 1),
      n_states = n_distinct(sq$State), n_switchers = n_sw, switchers = sw_sts,
      b_Ind = coef(mi)[1], p_Ind = pvalue(mi)[1],
      b_ResInd = coef(mr)[1], p_ResInd = pvalue(mr)[1],
      b_Res = coef(mh)[1], p_Res = pvalue(mh)[1]
    )
  }
}
q_df <- bind_rows(q_rows)
write_csv(q_df, file.path(out_dir, "redteam_r4_w2c_quartiles.csv"))
print(as.data.frame(q_df %>% mutate(across(starts_with("b_") | starts_with("p_"), ~round(.x, 4)))), row.names = FALSE)

# ------------------------------------------------------------------------------
# 3. PLACEBO OUTCOMES BATTERY (UNREGULATED FUELS, UTILITIES GDP, RESIDENTIAL!)
# ------------------------------------------------------------------------------
cat("\n================================================================================\n")
cat("3. PLACEBO OUTCOMES BATTERY FOR UnifiedAny_lag1 x Base_Mfg_c (REGULATED vs FULL)\n")
cat("================================================================================\n")

w2c_placebo_ys <- c(
  "log_Price_Elec_Ind", "log_Elec_ResInd_Ratio", "log_Price_Elec_Com", "log_Price_Elec_Res",
  "log_Price_Gas_Ind", "log_Price_Gas_Elec", "log_Price_Coal_Elec", "log_Price_Dist_Ind", "log_Price_MotorGas",
  "log_Elec_Ind_pc", "log_Util_GDP", "GDP_Utilities_Share", "log_Mfg_GDP", "log_RGDPpc"
)

w2c_plac_rows <- list()
for (y in w2c_placebo_ys) {
  for (samp in c("Regulated33", "Full50", "Regulated_DropExtractive7")) {
    ds <- if (samp == "Full50") panel else if (samp == "Regulated33") panel %>% filter(EverDeregulated == 0) else panel %>% filter(EverDeregulated == 0, !State %in% extractive7)
    m <- feols(as.formula(paste0(y, " ~ UnifiedAny_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year")),
               data = ds, cluster = ~State)
    w2c_plac_rows[[length(w2c_plac_rows) + 1]] <- extract_term(m, "UnifiedAny_lag1:Base_Mfg_c", list(sample = samp, y = y))
  }
}
w2c_plac_df <- bind_rows(w2c_plac_rows)
write_csv(w2c_plac_df, file.path(out_dir, "redteam_r4_w2c_placebos.csv"))
print(as.data.frame(
  w2c_plac_df %>% select(sample, y, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)

# ------------------------------------------------------------------------------
# 4. SYMMETRIC EVENT STUDIES: FlipToUnifiedAny vs FlipToDivided (Overall & Q1/Q4)
#    AND DISTRIBUTED LEADS/LAGS TIMING PROFILE
# ------------------------------------------------------------------------------
cat("\n================================================================================\n")
cat("4. SYMMETRIC EVENT STUDIES: FlipToUnifiedAny vs FlipToDivided (REGULATED 33)\n")
cat("================================================================================\n")

p_reg <- panel %>% filter(EverDeregulated == 0)

# Stacked event-study helper for FlipToUnifiedAny and FlipToDivided
run_flip_es <- function(df, flip_col, label) {
  flips <- df %>% filter(.data[[flip_col]] == 1) %>% select(State, flip_yr = Year)
  # Use FIRST flip per state (and also report count of states!)
  first_flips <- flips %>% group_by(State) %>% summarise(first_yr = min(flip_yr), .groups = "drop")
  ev_df <- df %>%
    left_join(first_flips, by = "State") %>%
    mutate(
      ev = if_else(!is.na(first_yr), Year - first_yr, -999L),
      ev_bin = case_when(is.na(first_yr) ~ -999L, ev <= -4 ~ -4L, ev >= 4 ~ 4L, TRUE ~ as.integer(ev))
    )
  n_fl <- nrow(first_flips)
  map_dfr(c("log_Price_Elec_Ind", "log_Elec_ResInd_Ratio", "log_Price_Gas_Ind"), function(y) {
    m <- feols(as.formula(paste0(y, " ~ i(ev_bin, Base_Mfg_c, ref = c(-1, -999)) + i(ev_bin, ref = c(-1, -999)) + i(Year, Base_Mfg_c) | State + CensusRegion^Year")),
               data = ev_df, cluster = ~State)
    ct <- coeftable(m)
    rows <- grep("Base_Mfg_c", rownames(ct), value = TRUE)
    rows <- grep("^ev_bin::", rows, value = TRUE)
    tibble(
      label = label, flip_type = flip_col, n_flip_states = n_fl, y = y,
      horizon = as.integer(sub("ev_bin::(-?[0-9]+):Base_Mfg_c", "\\1", rows)),
      est = ct[rows, 1], se = ct[rows, 2], t = ct[rows, 3], p = ct[rows, 4], n = nobs(m)
    )
  })
}

# Also separate Q1 (low-Mfg) and Q4 (high-Mfg) event studies for FlipToUnifiedAny & FlipToDivided!
run_flip_es_group <- function(df, flip_col, grp_label) {
  first_flips <- df %>% filter(.data[[flip_col]] == 1) %>% group_by(State) %>% summarise(first_yr = min(Year), .groups = "drop")
  ev_df <- df %>%
    left_join(first_flips, by = "State") %>%
    mutate(
      ev = if_else(!is.na(first_yr), Year - first_yr, -999L),
      ev_bin = case_when(is.na(first_yr) ~ -999L, ev <= -3 ~ -3L, ev >= 4 ~ 4L, TRUE ~ as.integer(ev))
    )
  m <- tryCatch(feols(log_Price_Elec_Ind ~ i(ev_bin, ref = c(-1, -999)) | State + Year, data = ev_df, cluster = ~State), error = function(e) NULL)
  if (is.null(m)) return(tibble())
  ct <- coeftable(m)
  rows <- grep("^ev_bin::", rownames(ct), value = TRUE)
  tibble(
    label = grp_label, flip_type = flip_col, n_flip_states = nrow(first_flips), y = "log_Price_Elec_Ind",
    horizon = as.integer(sub("ev_bin::(-?[0-9]+)", "\\1", rows)),
    est = ct[rows, 1], se = ct[rows, 2], t = ct[rows, 3], p = ct[rows, 4], n = nobs(m)
  )
}

reg_q_map <- p_reg %>% distinct(State, Base_Mfg_Share) %>% mutate(q4 = ntile(Base_Mfg_Share, 4))
p_reg_q   <- p_reg %>% left_join(reg_q_map %>% select(State, q4), by = "State")

es_all <- bind_rows(
  run_flip_es(p_reg, "FlipToUnifiedAny", "Reg33_FlipToUnifiedAny_x_Mfg"),
  run_flip_es(p_reg, "FlipToDivided",    "Reg33_FlipToDivided_x_Mfg"),
  run_flip_es(panel, "FlipToUnifiedAny", "Full50_FlipToUnifiedAny_x_Mfg"),
  run_flip_es(panel, "FlipToDivided",    "Full50_FlipToDivided_x_Mfg"),
  run_flip_es_group(p_reg_q %>% filter(q4 == 1), "FlipToUnifiedAny", "Reg33_Q1_LowMfg_FlipToUnified"),
  run_flip_es_group(p_reg_q %>% filter(q4 == 4), "FlipToUnifiedAny", "Reg33_Q4_HighMfg_FlipToUnified"),
  run_flip_es_group(p_reg_q %>% filter(q4 == 1), "FlipToDivided",    "Reg33_Q1_LowMfg_FlipToDivided"),
  run_flip_es_group(p_reg_q %>% filter(q4 == 4), "FlipToDivided",    "Reg33_Q4_HighMfg_FlipToDivided")
)
write_csv(es_all, file.path(out_dir, "redteam_r4_w2c_event_studies.csv"))

cat("\n--- Symmetric Flip Event Studies on log_Price_Elec_Ind (Regulated 33) ---\n")
print(as.data.frame(
  es_all %>% filter(y == "log_Price_Elec_Ind", grepl("^Reg33_", label)) %>%
    select(label, n_flip_states, horizon, est, se, p) %>%
    mutate(across(c(est, se, p), ~round(.x, 4)))
), row.names = FALSE)

# Timing profile: lead2, lead1, contemp, lag1, lag2 in Regulated33
cat("\n--- Timing Profile for UnifiedAny x Base_Mfg_c (Regulated 33, log_Price_Elec_Ind) ---\n")
timing_rows <- map_dfr(c("UnifiedAny_lead2", "UnifiedAny_lead1", "UnifiedAny", "UnifiedAny_lag1", "UnifiedAny_lag2"), function(v) {
  m <- feols(as.formula(paste0("log_Price_Elec_Ind ~ ", v, " * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year")),
             data = p_reg, cluster = ~State)
  extract_term(m, paste0(v, ":Base_Mfg_c"), list(timing = v))
})
print(as.data.frame(timing_rows %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))), row.names = FALSE)

# ------------------------------------------------------------------------------
# 5. LOSO, LORO, PERMUTATION RI (B = 500) & SENSEMAKR ON UnifiedAny x Base_Mfg_c
# ------------------------------------------------------------------------------
cat("\n================================================================================\n")
cat("5. LOSO, LORO, PERMUTATION RI (B=500) & SENSEMAKR (UnifiedAny_lag1 x Base_Mfg_c)\n")
cat("================================================================================\n")

run_w2c_diag <- function(df, y, label, B = 500L) {
  f <- as.formula(paste0(y, " ~ UnifiedAny_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year"))
  m0 <- feols(f, data = df, cluster = ~State)
  term <- "UnifiedAny_lag1:Base_Mfg_c"
  b0 <- coef(m0)[term]; t0 <- coeftable(m0)[term, 3]; p0 <- coeftable(m0)[term, 4]
  sts <- sort(unique(df$State))
  regs <- sort(unique(df$CensusRegion))

  loso <- map_dfr(sts, function(s) {
    m <- feols(f, data = df %>% filter(State != s), cluster = ~State)
    tibble(drop = s, b = coef(m)[term], t = coeftable(m)[term, 3], p = coeftable(m)[term, 4])
  })
  loro <- map_dfr(regs, function(r) {
    m <- feols(f, data = df %>% filter(CensusRegion != r), cluster = ~State)
    tibble(drop = r, b = coef(m)[term], t = coeftable(m)[term, 3], p = coeftable(m)[term, 4])
  })

  # RI (B=500): (1) permute UnifiedAny trajectories across states; (2) permute Base_Mfg_c across states
  traj <- df %>% select(State, Year, UnifiedAny_lag1)
  mfgv <- df %>% distinct(State, Base_Mfg_c)
  base <- df %>% select(State, Year, CensusRegion, all_of(y), UnifiedAny_lag1, Base_Mfg_c)
  p_u <- numeric(B); p_m <- numeric(B)
  for (bi in seq_len(B)) {
    pmap <- tibble(State = sts, PermState = sample(sts))
    up <- traj %>% left_join(pmap, by = c("State" = "PermState")) %>% select(State = State.y, Year, up = UnifiedAny_lag1)
    d1 <- base %>% left_join(up, by = c("State", "Year"))
    m1 <- tryCatch(feols(as.formula(paste0(y, " ~ up * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year")), data = d1), error = function(e) NULL)
    p_u[bi] <- if (!is.null(m1) && "up:Base_Mfg_c" %in% names(coef(m1))) coef(m1)["up:Base_Mfg_c"] else NA_real_

    mp <- tibble(State = sts, mfg_p = sample(mfgv$Base_Mfg_c))
    d2 <- base %>% left_join(mp, by = "State")
    m2 <- tryCatch(feols(as.formula(paste0(y, " ~ UnifiedAny_lag1 * mfg_p + i(Year, mfg_p) | State + CensusRegion^Year")), data = d2), error = function(e) NULL)
    p_m[bi] <- if (!is.null(m2) && "UnifiedAny_lag1:mfg_p" %in% names(coef(m2))) coef(m2)["UnifiedAny_lag1:mfg_p"] else NA_real_
  }

  # sensemakr
  df_lm <- df %>% mutate(U_x_Mfg = UnifiedAny_lag1 * Base_Mfg_c)
  m_lm <- lm(as.formula(paste0(y, " ~ U_x_Mfg + UnifiedAny_lag1 + log_RGDPpc + CDD_z + HDD_z + factor(Year):Base_Mfg_c + factor(State) + factor(CensusRegion):factor(Year)")),
             data = df_lm)
  sm <- tryCatch(sensemakr(m_lm, treatment = "U_x_Mfg", benchmark_covariates = c("log_RGDPpc", "CDD_z"), kd = 1), error = function(e) NULL)

  # Also save state-by-state LOSO table for worst influencers!
  if (label == "Reg33_IndPrice") write_csv(loso %>% arrange(abs(t)), file.path(out_dir, "redteam_r4_w2c_loso_detail_reg33.csv"))

  tibble(
    label = label, y = y, b0 = b0, t0 = t0, p0 = p0, n = nobs(m0),
    loso_pass_05 = sum(loso$p < 0.05 & sign(loso$b) == sign(b0)),
    loso_n = nrow(loso),
    loso_min_abs_t = min(abs(loso$t)),
    loso_worst = loso$drop[which.min(abs(loso$t))],
    loso_worst2 = loso$drop[order(abs(loso$t))[2]],
    loro_pass_05 = sum(loro$p < 0.05 & sign(loro$b) == sign(b0)),
    loro_min_abs_t = min(abs(loro$t)),
    loro_worst = loro$drop[which.min(abs(loro$t))],
    ri_p_permUnif = mean(abs(p_u) >= abs(b0), na.rm = TRUE),
    ri_p_permMfg  = mean(abs(p_m) >= abs(b0), na.rm = TRUE),
    sm_r2yd  = if (!is.null(sm)) sm$sensitivity_stats$r2yd.x else NA_real_,
    sm_rv_q1 = if (!is.null(sm)) sm$sensitivity_stats$rv_q else NA_real_,
    sm_rv_qa = if (!is.null(sm)) sm$sensitivity_stats$rv_qa else NA_real_
  )
}

diag_w2c <- bind_rows(
  run_w2c_diag(p_reg, "log_Price_Elec_Ind",    "Reg33_IndPrice",    B = 500L),
  run_w2c_diag(p_reg, "log_Elec_ResInd_Ratio", "Reg33_ResIndRatio", B = 500L),
  run_w2c_diag(panel, "log_Price_Elec_Ind",    "Full50_IndPrice",   B = 500L),
  run_w2c_diag(p_reg %>% filter(!State %in% extractive7), "log_Price_Elec_Ind", "Reg_DropExt7_IndPrice", B = 500L)
)
write_csv(diag_w2c, file.path(out_dir, "redteam_r4_w2c_loso_loro_ri_sense.csv"))
print(as.data.frame(diag_w2c %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

cat("\nW2c RED-TEAM R4 COMPLETE.\n")
