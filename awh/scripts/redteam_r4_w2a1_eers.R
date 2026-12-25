#!/usr/bin/env Rscript
# ==============================================================================
# RED-TEAM R4 — TARGET 1: W2a-1 (EERS Adoption -> Industrial Electricity Price)
# Mission: Test whether EERS -> log_Price_Elec_Ind is a genuine EERS / utility
# rate-design effect OR a Fracking x Restructuring / Wholesale Gas collapse confound.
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

# ------------------------------------------------------------------------------
# HELPER FUNCTIONS
# ------------------------------------------------------------------------------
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

build_pair_stack <- function(df, borders_sub, state_meta) {
  adj <- bind_rows(
    borders_sub %>% transmute(PairID, State = State1, Partner = State2),
    borders_sub %>% transmute(PairID, State = State2, Partner = State1)
  )
  deg <- adj %>% count(State, name = "n_nbrs")
  adj %>%
    left_join(deg, by = "State") %>%
    mutate(w_invdeg = 1 / n_nbrs) %>%
    inner_join(df, by = "State", relationship = "many-to-many") %>%
    left_join(
      state_meta %>% rename(PartnerRegion = CensusRegion, PartnerDereg = EverDeregulated, PartnerHoldout = holdout_state),
      by = c("Partner" = "State")
    ) %>%
    mutate(
      pair_regime = case_when(
        EverDeregulated == 0 & PartnerDereg == 0 ~ "Both_Regulated",
        EverDeregulated == 1 & PartnerDereg == 1 ~ "Both_Deregulated",
        TRUE ~ "Cross_Regime"
      ),
      pair_ha = as.integer(holdout_state | PartnerHoldout)
    )
}

# ------------------------------------------------------------------------------
# 0. LOAD MASTER PANEL + EIA GENERATION (PRODUCER TYPES) + RAW PRICES
# ------------------------------------------------------------------------------
cat("================================================================================\n")
cat("W2a-1 RED-TEAM R4: DATA CONSTRUCTION & FUEL/DEREGULATION AUDIT\n")
cat("================================================================================\n")

raw <- readRDS(file.path(data_root, "master_panel_v2.rds"))
borders_all <- read.csv(file.path(data_root, "state_borders.csv"), stringsAsFactors = FALSE)
stopifnot(nrow(raw) == 1150L, nrow(borders_all) == 107L)

# Check EIA_annual_generation_state.csv for producer-type shares (Utility vs IPP vs Industrial CHP)
eia_g <- read.csv(file.path(data_root, "repo_data/replication/outcome_data/EIA_annual_generation_state.csv"),
                  stringsAsFactors = FALSE) %>%
  filter(ENERGY.SOURCE == "Total", STATE %in% unique(raw$State), YEAR >= 1998, YEAR <= 2020) %>%
  mutate(gen = as.numeric(gsub(",", "", GENERATION..Megawatthours.))) %>%
  select(State = STATE, Year = YEAR, prod = TYPE.OF.PRODUCER, gen) %>%
  pivot_wider(names_from = prod, values_from = gen, values_fn = sum) %>%
  mutate(
    Gen_Util_Share_EIA   = 100 * `Electric Generators, Electric Utilities` / `Total Electric Power Industry`,
    Gen_IPP_Share_EIA    = 100 * `Electric Generators, Independent Power Producers` / `Total Electric Power Industry`,
    Gen_CHPInd_Share_EIA = 100 * `Combined Heat and Power, Industrial Power` / `Total Electric Power Industry`
  ) %>%
  select(State, Year, Gen_Util_Share_EIA, Gen_IPP_Share_EIA, Gen_CHPInd_Share_EIA)

# Also load extra industrial fuel prices from raw_prices.csv (CLICD, DFICD, NGRCD)
rp_extra <- read.csv(file.path(data_root, "repo_data/extra_history/raw_prices.csv"), stringsAsFactors = FALSE) %>%
  filter(MSN %in% c("NGICD", "NGEID", "CLEID", "CLICD", "DFICD", "MGACD"), State %in% unique(raw$State)) %>%
  select(State, MSN, num_range("X", 1998:2020)) %>%
  pivot_longer(starts_with("X"), names_to = "Year", values_to = "val") %>%
  mutate(Year = as.integer(sub("^X", "", Year)), val = as.numeric(val)) %>%
  pivot_wider(names_from = MSN, values_from = val)

panel <- raw %>%
  left_join(eia_g, by = c("State", "Year")) %>%
  left_join(rp_extra, by = c("State", "Year")) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    # Outcomes
    log_Price_Elec_Ind   = log(Price_Elec_Ind),
    log_Price_Elec_Res   = log(Price_Elec_Res),
    log_Price_Elec_Com   = log(Price_Elec_Com),
    log_Elec_Ind_pc      = log(Elec_Ind_pc_MMBtu),
    log_Elec_Res_pc      = log(Elec_Res_pc_MMBtu),
    log_RGDPpc           = log(RealGDPPerCapita_2012USD),
    log_Price_Gas_Ind    = if_else(Price_Gas_Ind > 0, log(Price_Gas_Ind), NA_real_),
    log_Price_Gas_Elec   = if_else(Price_Gas_Elec > 0, log(Price_Gas_Elec), NA_real_),
    log_Price_Coal_Elec  = if_else(Price_Coal_Elec > 0, log(Price_Coal_Elec), NA_real_),
    log_Price_Dist_Ind   = if_else(DFICD > 0, log(DFICD), NA_real_),
    log_Price_MotorGas   = if_else(Price_MotorGas > 0, log(Price_MotorGas), NA_real_),

    # Baseline 1998 structural shares (pre-treatment!)
    Base_GasShare_98     = first(Gen_Gas_Share[Year == 1998]),
    Base_CoalShare_98    = first(Gen_Coal_Share[Year == 1998]),
    Base_GasShare_00     = first(Gen_Gas_Share[Year == 2000]),
    Base_CoalShare_00    = first(Gen_Coal_Share[Year == 2000]),
    Base_OilShare_98     = first(Gen_Oil_MWh[Year == 1998] / Gen_Total_MWh[Year == 1998] * 100),
    Base_NuclearShare_98 = first(Gen_Nuclear_Share[Year == 1998]),
    Base_HydroShare_98   = first(Gen_Hydro_Share[Year == 1998]),
    Base_IPP_00          = first(Gen_IPP_Share_EIA[Year == 2000]),
    Base_Mfg_98          = first(GDP_Manufacturing_Share[Year == 1998]),

    # EERS variables
    EERS_bin         = if_else(is.na(EERS_target), NA_integer_, as.integer(EERS_target > 0)),
    EERS_bin_lag1    = lag(EERS_bin, 1),
    EERS_target_lag1 = lag(EERS_target, 1),
    pbf              = environment_publicbenefit_funds_21,
    pbf_lag1         = lag(pbf, 1)
  ) %>%
  ungroup()

# Impute missing log fuel prices with year-median + NA indicators (and also test complete-case raw!)
panel <- panel %>%
  group_by(Year) %>%
  mutate(
    NA_Gas_Elec  = as.integer(is.na(log_Price_Gas_Elec)),
    NA_Coal_Elec = as.integer(is.na(log_Price_Coal_Elec)),
    log_Price_Gas_Elec_imp  = if_else(is.na(log_Price_Gas_Elec),  median(log_Price_Gas_Elec,  na.rm = TRUE), log_Price_Gas_Elec),
    log_Price_Coal_Elec_imp = if_else(is.na(log_Price_Coal_Elec), median(log_Price_Coal_Elec, na.rm = TRUE), log_Price_Coal_Elec)
  ) %>%
  ungroup() %>%
  mutate(
    Base_Gas_c  = Base_GasShare_98  - mean(Base_GasShare_98,  na.rm = TRUE),
    Base_Coal_c = Base_CoalShare_98 - mean(Base_CoalShare_98, na.rm = TRUE),
    Gas_x_Dereg = Base_Gas_c * EverDeregulated
  )

eers_cohort <- panel %>%
  group_by(State) %>%
  summarise(
    eers_first_yr = if (any(EERS_bin == 1, na.rm = TRUE)) min(Year[EERS_bin == 1], na.rm = TRUE) else NA_integer_,
    eers_always   = !is.na(eers_first_yr) & eers_first_yr <= 2000L,
    eers_repeal   = if (!is.na(eers_first_yr)) any(EERS_bin[Year > eers_first_yr] == 0, na.rm = TRUE) else FALSE,
    .groups = "drop"
  ) %>%
  mutate(eers_sunab_yr = if_else(is.na(eers_first_yr) | eers_always, 10000L, eers_first_yr))

panel <- panel %>% left_join(eers_cohort, by = "State")

cat("Missingness audit on fuel prices (out of N=1,150):\n")
print(colSums(is.na(panel[, c("log_Price_Elec_Ind", "log_Price_Gas_Ind", "log_Price_Gas_Elec",
                              "log_Price_Coal_Elec", "log_Price_Dist_Ind", "EERS_bin_lag1")])))

state_meta <- panel %>% distinct(State, CensusRegion, EverDeregulated, holdout_state)
ha_states  <- sort(unique(panel$State[panel$holdout_state]))
b_ha       <- borders_all %>% filter(State1 %in% ha_states | State2 %in% ha_states)

ps107 <- build_pair_stack(panel, borders_all, state_meta)
ps35  <- build_pair_stack(panel, b_ha, state_meta)

cat("\nBorder-pair regime breakdown (107 pairs -> 214 directed rows per year):\n")
print(ps107 %>% distinct(PairID, pair_regime) %>% count(pair_regime))

cat("\nCohort breakdown of EERS switchers by EverDeregulated:\n")
print(as.data.frame(
  panel %>% distinct(State, EverDeregulated, holdout_state, eers_first_yr, eers_always) %>%
    filter(!is.na(eers_first_yr)) %>%
    arrange(eers_first_yr, EverDeregulated, State)
), row.names = FALSE)

# ------------------------------------------------------------------------------
# 1. PROGRESSIVE CONFOUNDER BATTERY (107 BORDER PAIRS + FULL 50 STATES)
# ------------------------------------------------------------------------------
cat("\n================================================================================\n")
cat("1. PROGRESSIVE CONFOUNDER BATTERY: DEREG x YEAR, FUEL-MIX x YEAR, FUEL PRICES\n")
cat("================================================================================\n")

base_ctrls <- "UtilityDereg + log_RGDPpc + CDD_z + HDD_z"
pol_ctrls  <- "RPS_binding + pbf + w4_electric_decoupling_21"
fuel_imp   <- "log_Price_Gas_Ind + log_Price_Gas_Elec_imp + NA_Gas_Elec + log_Price_Coal_Elec_imp + NA_Coal_Elec"
fuel_raw   <- "log_Price_Gas_Ind + log_Price_Gas_Elec + log_Price_Coal_Elec"

specs_list <- list(
  list(nm = "S0_Base",                      rhs = base_ctrls,                                                                                                    fe_bp = "PairID^State + PairID^Year", fe_st = "State + Year"),
  list(nm = "S1_Base_plus_DeregYr",         rhs = paste(base_ctrls, "+ i(Year, EverDeregulated)"),                                                               fe_bp = "PairID^State + PairID^Year", fe_st = "State + Year"),
  list(nm = "S2_Base_plus_FuelMixYr",       rhs = paste(base_ctrls, "+ i(Year, Base_Gas_c) + i(Year, Base_Coal_c)"),                                             fe_bp = "PairID^State + PairID^Year", fe_st = "State + Year"),
  list(nm = "S3_Base_DeregYr_FuelMixYr",    rhs = paste(base_ctrls, "+ i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c)"),                  fe_bp = "PairID^State + PairID^Year", fe_st = "State + Year"),
  list(nm = "S4_Base_3Way_GasDeregYr",      rhs = paste(base_ctrls, "+ i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) + i(Year, Gas_x_Dereg)"), fe_bp = "PairID^State + PairID^Year", fe_st = "State + Year"),
  list(nm = "S5_Base_plus_FuelPrices_imp",  rhs = paste(base_ctrls, "+", fuel_imp),                                                                              fe_bp = "PairID^State + PairID^Year", fe_st = "State + Year"),
  list(nm = "S6_Base_plus_FuelPrices_raw",  rhs = paste(base_ctrls, "+", fuel_raw),                                                                              fe_bp = "PairID^State + PairID^Year", fe_st = "State + Year"),
  list(nm = "S7_DeregYr_FuelMixYr_FuelPr",  rhs = paste(base_ctrls, "+ i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) +", fuel_imp),      fe_bp = "PairID^State + PairID^Year", fe_st = "State + Year"),
  list(nm = "S8_Full_AllCtrls_Pol_Fuel",    rhs = paste(base_ctrls, "+", pol_ctrls, "+ i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) +", fuel_imp), fe_bp = "PairID^State + PairID^Year", fe_st = "State + Year"),
  list(nm = "S9_Full_plus_GenIPP_Share",    rhs = paste(base_ctrls, "+", pol_ctrls, "+ Gen_IPP_Share_EIA + i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) +", fuel_imp), fe_bp = "PairID^State + PairID^Year", fe_st = "State + Year"),
  list(nm = "S10_DeregYr_FuelMix_StateTr",  rhs = paste(base_ctrls, "+ i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c)"),                  fe_bp = "PairID^State + PairID^Year + State[Year]", fe_st = "State[Year] + Year"),
  list(nm = "S11_Full_All_plus_StateTr",    rhs = paste(base_ctrls, "+", pol_ctrls, "+ i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) +", fuel_imp), fe_bp = "PairID^State + PairID^Year + State[Year]", fe_st = "State[Year] + Year"),
  list(nm = "S12_Base_RegYr_StatePanel",    rhs = paste(base_ctrls, "+ i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c)"),                  fe_bp = NULL, fe_st = "State + CensusRegion^Year")
)

conf_rows <- list()
for (y in c("log_Price_Elec_Ind", "log_Elec_ResInd_Ratio", "log_Price_Elec_Res")) {
  for (x in c("EERS_bin_lag1", "EERS_target_lag1")) {
    for (sp in specs_list) {
      # 107 Border pairs
      if (!is.null(sp$fe_bp)) {
        m_bp <- feols(as.formula(paste0(y, " ~ ", x, " + ", sp$rhs, " | ", sp$fe_bp)),
                      data = ps107, weights = ~w_invdeg, cluster = ~State + PairID)
        conf_rows[[length(conf_rows) + 1]] <- extract_term(m_bp, x, list(design = "Pairs107_w", y = y, x = x, spec = sp$nm))
      }
      # Full 50 State panel
      m_st <- feols(as.formula(paste0(y, " ~ ", x, " + ", sp$rhs, " | ", sp$fe_st)),
                    data = panel, cluster = ~State)
      conf_rows[[length(conf_rows) + 1]] <- extract_term(m_st, x, list(design = "State50", y = y, x = x, spec = sp$nm))
    }
  }
}
conf_df <- bind_rows(conf_rows)
write_csv(conf_df, file.path(out_dir, "redteam_r4_w2a1_confounder_battery.csv"))

cat("\n--- W2a-1 Confounder Battery: EERS_bin_lag1 -> log_Price_Elec_Ind (Pairs107_w & State50) ---\n")
print(as.data.frame(
  conf_df %>% filter(x == "EERS_bin_lag1", y == "log_Price_Elec_Ind") %>%
    select(design, spec, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)

cat("\n--- W2a-1 Confounder Battery: EERS_target_lag1 (Continuous Dose) -> log_Price_Elec_Ind ---\n")
print(as.data.frame(
  conf_df %>% filter(x == "EERS_target_lag1", y == "log_Price_Elec_Ind") %>%
    select(design, spec, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)

# ------------------------------------------------------------------------------
# 2. REGULATED PUC vs. DEREGULATED SPLIT + HOLDOUT A + INTENSIVE MARGIN DOSE
# ------------------------------------------------------------------------------
cat("\n================================================================================\n")
cat("2. REGULATED PUC vs. DEREGULATED SPLIT, HOLDOUT A & CONTINUOUS DOSE-RESPONSE\n")
cat("================================================================================\n")

split_rows <- list()
add_sp <- function(mod, term, grp, design, y, spec) {
  split_rows[[length(split_rows) + 1]] <<- extract_term(mod, term, list(group = grp, design = design, y = y, spec = spec))
}

for (y in c("log_Price_Elec_Ind", "log_Elec_ResInd_Ratio", "log_Price_Elec_Res")) {
  for (x in c("EERS_bin_lag1", "EERS_target_lag1")) {
    # State panel splits: Regulated (33 states) vs Deregulated (17 states)
    for (reg_val in c(0L, 1L)) {
      lbl <- if (reg_val == 0L) "Regulated_PUC_33st" else "Deregulated_17st"
      sub <- panel %>% filter(EverDeregulated == reg_val)
      add_sp(feols(as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " | State + Year")), data = sub, cluster = ~State),
             x, lbl, "State_TWFE", y, "Base")
      add_sp(feols(as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | State + Year")), data = sub, cluster = ~State),
             x, lbl, "State_TWFE", y, "FuelMixYr")
      add_sp(feols(as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " + ", fuel_imp, " + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | State + Year")), data = sub, cluster = ~State),
             x, lbl, "State_TWFE", y, "FuelMixYr_FuelPr")
      add_sp(feols(as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " | State + CensusRegion^Year")), data = sub, cluster = ~State),
             x, lbl, "State_RegYr", y, "Base")
      add_sp(feols(as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " | State[Year] + Year")), data = sub, cluster = ~State),
             x, lbl, "State_Trends", y, "Base")
    }

    # Formal interaction: EERS x EverDeregulated (Full 50 and 107 Pairs)
    m_int_st <- feols(as.formula(paste0(y, " ~ ", x, " * EverDeregulated + ", base_ctrls, " + i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | State + Year")),
                      data = panel, cluster = ~State)
    add_sp(m_int_st, x, "Interaction_Full50", "State_TWFE", y, "Main_Regulated_withDeregYrFuelMix")
    add_sp(m_int_st, paste0(x, ":EverDeregulated"), "Interaction_Full50", "State_TWFE", y, "Diff_DeregMinusReg")

    m_int_bp <- feols(as.formula(paste0(y, " ~ ", x, " * EverDeregulated + ", base_ctrls, " + i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year")),
                      data = ps107, weights = ~w_invdeg, cluster = ~State + PairID)
    add_sp(m_int_bp, x, "Interaction_Pairs107", "Pairs107_w", y, "Main_Regulated_withDeregYrFuelMix")
    add_sp(m_int_bp, paste0(x, ":EverDeregulated"), "Interaction_Pairs107", "Pairs107_w", y, "Diff_DeregMinusReg")

    # Border-pair splits by pair_regime!
    for (pr in c("Both_Regulated", "Both_Deregulated", "Cross_Regime")) {
      sub_p <- ps107 %>% filter(pair_regime == pr)
      add_sp(feols(as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " | PairID^State + PairID^Year")),
                   data = sub_p, weights = ~w_invdeg, cluster = ~State + PairID),
             x, paste0("Pairs_", pr), "Pairs_w", y, "Base")
      add_sp(feols(as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year")),
                   data = sub_p, weights = ~w_invdeg, cluster = ~State + PairID),
             x, paste0("Pairs_", pr), "Pairs_w", y, "FuelMixYr")
      add_sp(feols(as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " + ", fuel_imp, " + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year")),
                   data = sub_p, weights = ~w_invdeg, cluster = ~State + PairID),
             x, paste0("Pairs_", pr), "Pairs_w", y, "FuelMixYr_FuelPr")
    }

    # Holdout A (35 pairs) with confounder controls AND Both_Regulated split!
    add_sp(feols(as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " | PairID^State + PairID^Year")),
                 data = ps35, weights = ~w_invdeg, cluster = ~State + PairID),
           x, "HoldoutA_35Pairs", "Pairs_w", y, "Base")
    add_sp(feols(as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " + i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year")),
                 data = ps35, weights = ~w_invdeg, cluster = ~State + PairID),
           x, "HoldoutA_35Pairs", "Pairs_w", y, "DeregYr_FuelMixYr")
    add_sp(feols(as.formula(paste0(y, " ~ ", x, " + ", base_ctrls, " | PairID^State + PairID^Year")),
                 data = ps35 %>% filter(pair_regime == "Both_Regulated"), weights = ~w_invdeg, cluster = ~State + PairID),
           x, "HoldoutA_BothRegulated", "Pairs_w", y, "Base")
  }

  # Intensive margin dose-response: EERS_target_lag1 conditional on EERS_bin_lag1 == 1 (AND horse-race bin + target!)
  m_hr_bp <- feols(as.formula(paste0(y, " ~ EERS_bin_lag1 + EERS_target_lag1 + ", base_ctrls, " + i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year")),
                   data = ps107, weights = ~w_invdeg, cluster = ~State + PairID)
  add_sp(m_hr_bp, "EERS_bin_lag1",    "HorseRace_BinVsTarget", "Pairs107_w", y, "DeregYr_FuelMixYr_BinTerm")
  add_sp(m_hr_bp, "EERS_target_lag1", "HorseRace_BinVsTarget", "Pairs107_w", y, "DeregYr_FuelMixYr_TargetTerm")

  m_int_only <- feols(as.formula(paste0(y, " ~ EERS_target_lag1 + ", base_ctrls, " | State + Year")),
                      data = panel %>% filter(EERS_bin_lag1 == 1), cluster = ~State)
  add_sp(m_int_only, "EERS_target_lag1", "IntensiveMargin_EERS1_Only", "State_TWFE", y, "Base")
}

split_df <- bind_rows(split_rows)
write_csv(split_df, file.path(out_dir, "redteam_r4_w2a1_regime_splits_dose.csv"))

cat("\n--- W2a-1 Regulated vs Deregulated Splits & Holdout A (log_Price_Elec_Ind, EERS_bin_lag1) ---\n")
print(as.data.frame(
  split_df %>% filter(y == "log_Price_Elec_Ind", term %in% c("EERS_bin_lag1", "EERS_bin_lag1:EverDeregulated")) %>%
    select(group, design, spec, term, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)

cat("\n--- W2a-1 Continuous Dose-Response (log_Price_Elec_Ind, EERS_target_lag1) ---\n")
print(as.data.frame(
  split_df %>% filter(y == "log_Price_Elec_Ind", term %in% c("EERS_target_lag1", "EERS_target_lag1:EverDeregulated")) %>%
    select(group, design, spec, term, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)

# ------------------------------------------------------------------------------
# 3. PLACEBO OUTCOMES BATTERY (107 BORDER PAIRS + FULL 50 STATES)
# ------------------------------------------------------------------------------
cat("\n================================================================================\n")
cat("3. PLACEBO OUTCOMES BATTERY (FUEL PRICES, SECTORS, CONSUMPTION, GDP, IPP)\n")
cat("================================================================================\n")

placebo_ys <- c(
  "log_Price_Elec_Ind", "log_Price_Elec_Com", "log_Price_Elec_Res", "log_Elec_ResInd_Ratio",
  "log_Price_Gas_Ind", "log_Price_Gas_Elec", "log_Price_Coal_Elec", "log_Price_Dist_Ind", "log_Price_MotorGas",
  "log_Elec_Ind_pc", "log_Elec_Res_pc",
  "Gen_IPP_Share_EIA", "Gen_CHPInd_Share_EIA", "GDP_Manufacturing_Share", "GDP_Utilities_Share"
)

plac_rows <- list()
for (y in placebo_ys) {
  # 107 Pairs Base
  m1 <- feols(as.formula(paste0(y, " ~ EERS_bin_lag1 + ", base_ctrls, " | PairID^State + PairID^Year")),
              data = ps107, weights = ~w_invdeg, cluster = ~State + PairID)
  # 107 Pairs + DeregYr + FuelMixYr
  m2 <- feols(as.formula(paste0(y, " ~ EERS_bin_lag1 + ", base_ctrls, " + i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year")),
              data = ps107, weights = ~w_invdeg, cluster = ~State + PairID)
  # Both Regulated Pairs Base
  m3 <- feols(as.formula(paste0(y, " ~ EERS_bin_lag1 + ", base_ctrls, " | PairID^State + PairID^Year")),
              data = ps107 %>% filter(pair_regime == "Both_Regulated"), weights = ~w_invdeg, cluster = ~State + PairID)
  # State 50 + DeregYr + FuelMixYr
  m4 <- feols(as.formula(paste0(y, " ~ EERS_bin_lag1 + ", base_ctrls, " + i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | State + Year")),
              data = panel, cluster = ~State)
  plac_rows[[length(plac_rows) + 1]] <- bind_rows(
    extract_term(m1, "EERS_bin_lag1", list(y = y, spec = "Pairs107_Base")),
    extract_term(m2, "EERS_bin_lag1", list(y = y, spec = "Pairs107_DeregYr_FuelMixYr")),
    extract_term(m3, "EERS_bin_lag1", list(y = y, spec = "Pairs_BothReg_Base")),
    extract_term(m4, "EERS_bin_lag1", list(y = y, spec = "State50_DeregYr_FuelMixYr"))
  )
}
plac_df <- bind_rows(plac_rows)
write_csv(plac_df, file.path(out_dir, "redteam_r4_w2a1_placebos.csv"))

print(as.data.frame(
  plac_df %>% select(y, spec, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4))) %>%
    arrange(spec, match(y, placebo_ys))
), row.names = FALSE)

# ------------------------------------------------------------------------------
# 4. SUN-ABRAHAM EVENT STUDIES, COHORT EXCLUSIONS & PRE-TREND SENSITIVITY
# ------------------------------------------------------------------------------
cat("\n================================================================================\n")
cat("4. SUN-ABRAHAM EVENT STUDIES (CONFOUNDER-ADJUSTED, REG-ONLY, DROP 2008-11)\n")
cat("================================================================================\n")

extract_sunab <- function(mod, label) {
  ct <- coeftable(mod)
  att <- summary(mod, agg = "ATT")$coeftable
  ev_rows <- grep("^Year::", rownames(ct), value = TRUE)
  ev_df <- tibble(
    label = label, type = "event",
    horizon = as.integer(sub("^Year::", "", ev_rows)),
    est = ct[ev_rows, 1], se = ct[ev_rows, 2], t = ct[ev_rows, 3], p = ct[ev_rows, 4], n = nobs(mod)
  ) %>% filter(horizon >= -5 & horizon <= 6)
  att_row <- tibble(
    label = label, type = "ATT", horizon = 999L,
    est = att[1, 1], se = att[1, 2], t = att[1, 3], p = att[1, 4], n = nobs(mod)
  )
  bind_rows(ev_df, att_row)
}

ps_sa <- ps107 %>% filter(Year >= 2000, !eers_always, !Partner %in% c("TX", "VT"))
p_sa  <- panel %>% filter(Year >= 2000, !eers_always)

m_sa_base  <- feols(log_Price_Elec_Ind ~ sunab(eers_sunab_yr, Year, ref.p = -1) + UtilityDereg + log_RGDPpc + CDD_z + HDD_z | PairID^State + PairID^Year,
                    data = ps_sa, weights = ~w_invdeg, cluster = ~State + PairID)
m_sa_conf  <- feols(log_Price_Elec_Ind ~ sunab(eers_sunab_yr, Year, ref.p = -1) + UtilityDereg + log_RGDPpc + CDD_z + HDD_z + i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year,
                    data = ps_sa, weights = ~w_invdeg, cluster = ~State + PairID)
m_sa_full  <- feols(log_Price_Elec_Ind ~ sunab(eers_sunab_yr, Year, ref.p = -1) + UtilityDereg + log_RGDPpc + CDD_z + HDD_z + i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) + log_Price_Gas_Ind + log_Price_Gas_Elec_imp + NA_Gas_Elec + log_Price_Coal_Elec_imp + NA_Coal_Elec | PairID^State + PairID^Year,
                    data = ps_sa, weights = ~w_invdeg, cluster = ~State + PairID)
m_sa_reg   <- feols(log_Price_Elec_Ind ~ sunab(eers_sunab_yr, Year, ref.p = -1) + UtilityDereg + log_RGDPpc + CDD_z + HDD_z | PairID^State + PairID^Year,
                    data = ps_sa %>% filter(pair_regime == "Both_Regulated"), weights = ~w_invdeg, cluster = ~State + PairID)
m_sa_regf  <- feols(log_Price_Elec_Ind ~ sunab(eers_sunab_yr, Year, ref.p = -1) + UtilityDereg + log_RGDPpc + CDD_z + HDD_z + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year,
                    data = ps_sa %>% filter(pair_regime == "Both_Regulated"), weights = ~w_invdeg, cluster = ~State + PairID)
m_sa_dereg <- feols(log_Price_Elec_Ind ~ sunab(eers_sunab_yr, Year, ref.p = -1) + UtilityDereg + log_RGDPpc + CDD_z + HDD_z | PairID^State + PairID^Year,
                    data = ps_sa %>% filter(pair_regime == "Both_Deregulated"), weights = ~w_invdeg, cluster = ~State + PairID)
m_sa_no0811 <- feols(log_Price_Elec_Ind ~ sunab(eers_sunab_yr, Year, ref.p = -1) + UtilityDereg + log_RGDPpc + CDD_z + HDD_z | PairID^State + PairID^Year,
                     data = ps_sa %>% filter(!(eers_first_yr %in% 2008:2011) | is.na(eers_first_yr)), weights = ~w_invdeg, cluster = ~State + PairID)
m_sa_st_reg <- feols(log_Price_Elec_Ind ~ sunab(eers_sunab_yr, Year, ref.p = -1) + UtilityDereg + log_RGDPpc + CDD_z + HDD_z + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | State + Year,
                     data = p_sa %>% filter(EverDeregulated == 0), cluster = ~State)
m_sa_st_drg <- feols(log_Price_Elec_Ind ~ sunab(eers_sunab_yr, Year, ref.p = -1) + UtilityDereg + log_RGDPpc + CDD_z + HDD_z + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | State + Year,
                     data = p_sa %>% filter(EverDeregulated == 1), cluster = ~State)

sa_df <- bind_rows(
  extract_sunab(m_sa_base,   "Pairs107_Base"),
  extract_sunab(m_sa_conf,   "Pairs107_DeregYr_FuelMixYr"),
  extract_sunab(m_sa_full,   "Pairs107_FullFuelPr"),
  extract_sunab(m_sa_reg,    "Pairs_BothReg_Base"),
  extract_sunab(m_sa_regf,   "Pairs_BothReg_FuelMixYr"),
  extract_sunab(m_sa_dereg,  "Pairs_BothDereg_Base"),
  extract_sunab(m_sa_no0811, "Pairs107_Drop2008_2011Cohorts"),
  extract_sunab(m_sa_st_reg, "State_RegOnly_FuelMixYr"),
  extract_sunab(m_sa_st_drg, "State_DeregOnly_FuelMixYr")
)
write_csv(sa_df, file.path(out_dir, "redteam_r4_w2a1_sunab_es.csv"))

cat("\n--- W2a-1 SunAb ATT Summary ---\n")
print(as.data.frame(
  sa_df %>% filter(type == "ATT") %>% select(label, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)

cat("\n--- W2a-1 SunAb Dynamic Paths (Conf-Adjusted, BothReg, Drop2008_2011) ---\n")
print(as.data.frame(
  sa_df %>% filter(type == "event", label %in% c("Pairs107_DeregYr_FuelMixYr", "Pairs107_FullFuelPr", "Pairs_BothReg_FuelMixYr", "Pairs107_Drop2008_2011Cohorts")) %>%
    select(label, horizon, est, se, p) %>%
    mutate(across(c(est, se, p), ~round(.x, 4)))
), row.names = FALSE)

# Cohort-by-cohort ATT decomposition!
cat("\n--- Cohort-by-Cohort ATTs (Pairs107_Base vs Pairs107_DeregYr_FuelMixYr) ---\n")
coh_base <- summary(m_sa_base, agg = "cohort")$coeftable
coh_conf <- summary(m_sa_conf, agg = "cohort")$coeftable
coh_tbl <- full_join(
  as_tibble(coh_base, rownames = "cohort") %>% rename(est_base = Estimate, se_base = `Std. Error`, p_base = `Pr(>|t|)`),
  as_tibble(coh_conf, rownames = "cohort") %>% rename(est_conf = Estimate, se_conf = `Std. Error`, p_conf = `Pr(>|t|)`),
  by = "cohort"
) %>% select(cohort, est_base, p_base, est_conf, p_conf)
write_csv(coh_tbl, file.path(out_dir, "redteam_r4_w2a1_cohort_atts.csv"))
print(as.data.frame(coh_tbl %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# Check if HonestDiD package is installed; otherwise compute analytical linear-trend sensitivity bound
cat("\n--- Pre-trend & Linear-Trend Sensitivity Check (Rambachan-Roth style) ---\n")
for (lbl in c("Pairs107_Base", "Pairs107_DeregYr_FuelMixYr", "Pairs_BothReg_FuelMixYr")) {
  sub <- sa_df %>% filter(label == lbl, type == "event")
  pre <- sub %>% filter(horizon %in% c(-4, -3, -2))
  post <- sub %>% filter(horizon %in% c(0, 1, 2, 3, 4, 5))
  max_pre_slope <- max(abs(diff(c(pre$est, 0))), na.rm = TRUE)
  att_val <- sa_df %>% filter(label == lbl, type == "ATT") %>% pull(est)
  att_se  <- sa_df %>% filter(label == lbl, type == "ATT") %>% pull(se)
  # Worst-case linear drift at avg post horizon h=3 under M = 1 * max_pre_slope:
  bias_M1 <- 3 * max_pre_slope
  cat(sprintf("%-28s | ATT=%.4f (SE=%.4f) | max|pre_diff|=%.4f | worst_h3_drift(M=1)=%.4f | post_t+5=%.4f\n",
              lbl, att_val, att_se, max_pre_slope, bias_M1, post$est[post$horizon == 5]))
}

# ------------------------------------------------------------------------------
# 5. LOSO (48 STATES), LORO (4 REGIONS), AND PERMUTATION RI (B = 500)
#    ON CONFOUNDER-ADJUSTED SPEC (S3) AND BOTH-REGULATED SPEC!
# ------------------------------------------------------------------------------
cat("\n================================================================================\n")
cat("5. LOSO, LORO & STATE-BLOCK PERMUTATION RI (B=500) ON CONFOUNDER-ADJUSTED SPEC\n")
cat("================================================================================\n")

contig_states <- sort(unique(c(borders_all$State1, borders_all$State2)))
all_regions   <- sort(unique(state_meta$CensusRegion))

run_diag_w2a1 <- function(dat, fml_str, term, label, B = 500L) {
  f <- as.formula(fml_str)
  m0 <- feols(f, data = dat, weights = ~w_invdeg, cluster = ~State + PairID)
  b0 <- coef(m0)[term]; t0 <- coeftable(m0)[term, 3]; p0 <- coeftable(m0)[term, 4]
  sts <- sort(unique(c(dat$State, dat$Partner)))

  loso <- map_dfr(sts, function(s) {
    m <- tryCatch(feols(f, data = dat %>% filter(State != s & Partner != s),
                        weights = ~w_invdeg, cluster = ~State + PairID), error = function(e) NULL)
    if (is.null(m) || !(term %in% names(coef(m)))) return(tibble(drop = s, b = NA_real_, t = NA_real_, p = NA_real_))
    tibble(drop = s, b = coef(m)[term], t = coeftable(m)[term, 3], p = coeftable(m)[term, 4])
  })
  loro <- map_dfr(all_regions, function(r) {
    m <- tryCatch(feols(f, data = dat %>% filter(CensusRegion != r & PartnerRegion != r),
                        weights = ~w_invdeg, cluster = ~State + PairID), error = function(e) NULL)
    if (is.null(m) || !(term %in% names(coef(m)))) return(tibble(drop = r, b = NA_real_, t = NA_real_, p = NA_real_))
    tibble(drop = r, b = coef(m)[term], t = coeftable(m)[term, 3], p = coeftable(m)[term, 4])
  })

  # State-block permutation RI (within same EverDeregulated stratum for S3!)
  st_x <- panel %>% filter(State %in% sts) %>% select(State, Year, EverDeregulated, val = all_of(term))
  reg_groups <- st_x %>% distinct(State, EverDeregulated)
  base_dat <- dat %>% select(-all_of(term))
  f_p <- as.formula(sub(term, "x_perm", fml_str, fixed = TRUE))
  perm_b <- numeric(B)
  for (bi in seq_len(B)) {
    # Permute EERS trajectories across states WITHIN same EverDeregulated status (stricter RI!)
    pmap <- reg_groups %>% group_by(EverDeregulated) %>% mutate(PermState = sample(State)) %>% ungroup() %>% select(State, PermState)
    xp <- st_x %>% left_join(pmap, by = c("State" = "PermState")) %>% select(State = State.y, Year, x_perm = val)
    dd <- base_dat %>% left_join(xp, by = c("State", "Year"))
    mp <- tryCatch(feols(f_p, data = dd, weights = ~w_invdeg), error = function(e) NULL)
    perm_b[bi] <- if (!is.null(mp) && "x_perm" %in% names(coef(mp))) coef(mp)["x_perm"] else NA_real_
  }
  ri_p <- mean(abs(perm_b) >= abs(b0), na.rm = TRUE)

  tibble(
    label = label, b0 = b0, t0 = t0, p0 = p0, n = nobs(m0),
    loso_pass_05 = sum(loso$p < 0.05 & sign(loso$b) == sign(b0), na.rm = TRUE),
    loso_n = nrow(loso),
    loso_min_abs_t = min(abs(loso$t), na.rm = TRUE),
    loso_worst = loso$drop[which.min(abs(loso$t))],
    loro_pass_05 = sum(loro$p < 0.05 & sign(loro$b) == sign(b0), na.rm = TRUE),
    loro_min_abs_t = min(abs(loro$t), na.rm = TRUE),
    loro_worst = loro$drop[which.min(abs(loro$t))],
    ri_B = B, ri_p = ri_p
  )
}

diag_w2a1 <- bind_rows(
  run_diag_w2a1(
    ps107,
    paste0("log_Price_Elec_Ind ~ EERS_bin_lag1 + ", base_ctrls, " + i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year"),
    "EERS_bin_lag1", "Pairs107_S3_DeregYr_FuelMixYr", B = 500L
  ),
  run_diag_w2a1(
    ps107,
    paste0("log_Price_Elec_Ind ~ EERS_bin_lag1 + ", base_ctrls, " + i(Year, EverDeregulated) + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) + ", fuel_imp, " | PairID^State + PairID^Year"),
    "EERS_bin_lag1", "Pairs107_S7_DeregYr_FuelMixYr_FuelPr", B = 500L
  ),
  run_diag_w2a1(
    ps107 %>% filter(pair_regime == "Both_Regulated"),
    paste0("log_Price_Elec_Ind ~ EERS_bin_lag1 + ", base_ctrls, " + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year"),
    "EERS_bin_lag1", "Pairs_BothReg_FuelMixYr", B = 500L
  )
)
write_csv(diag_w2a1, file.path(out_dir, "redteam_r4_w2a1_loso_loro_ri.csv"))
print(as.data.frame(diag_w2a1 %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

cat("\nW2a-1 RED-TEAM R4 COMPLETE.\n")
