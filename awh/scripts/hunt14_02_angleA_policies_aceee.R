#!/usr/bin/env Rscript
# Wave-3 Hunter 14 - Angle A: Untouched Policy-to-Outcome Direct Matches & ACEEE Scorecard
# STRICT DISCOVERY LOCK: 40 Discovery states ONLY, Year <= 2016 ONLY.

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(broom)
})

options(scipen = 999)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
cache_dir <- file.path(repo_root, "awh/data_cache")
raw_dir   <- file.path(cache_dir, "repo_data")
out_dir   <- file.path(repo_root, "awh/outputs")

# 0. STRICT DISCOVERY LOCK
holdout <- read_csv(file.path(repo_root, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
disc_states <- holdout %>% filter(!holdout_state) %>% pull(State)
stopifnot(length(disc_states) == 40)

panel <- readRDS(file.path(cache_dir, "master_panel_v2.rds")) %>%
  filter(State %in% disc_states, Year <= 2016) %>%
  arrange(State, Year)
stopifnot(n_distinct(panel$State) == 40, max(panel$Year) == 2016)

# Helper to read raw individual policy CSV cleanly (handles UTF-8 BOM, no NOCB)
read_pol_csv <- function(fname, colname) {
  df <- read_csv(file.path(raw_dir, "replication/policy_data", fname),
                 show_col_types = FALSE, name_repair = "minimal")
  yr_cols <- grep("^[0-9]{4}$", names(df), value = TRUE)
  st_col <- names(df)[1]
  df %>%
    select(State = all_of(st_col), all_of(yr_cols)) %>%
    filter(State %in% disc_states) %>%
    pivot_longer(-State, names_to = "Year", values_to = colname) %>%
    mutate(Year = as.integer(Year), !!colname := suppressWarnings(as.numeric(.data[[colname]]))) %>%
    filter(Year >= 1998, Year <= 2016)
}

# Load raw untouched policies cleanly
pol_netmeter <- read_pol_csv("netmeter_yearadopted_21.csv", "raw_netmeter")
pol_solartax <- read_pol_csv("w_Environment_Solar_TaxCredit_21.csv", "raw_solartax")
pol_commsol  <- read_pol_csv("community_solar.csv", "raw_commsolar")
pol_pace     <- read_pol_csv("pace_21.csv", "raw_pace")
pol_gasdec   <- read_pol_csv("w4_gas_decoupling_21.csv", "raw_gas_decoup")
pol_elecdec  <- read_pol_csv("w4_electric_decoupling_21.csv", "raw_elec_decoup")
pol_fgd      <- read_pol_csv("fgd_21.csv", "raw_fgd")
pol_ghgstd   <- read_pol_csv("ghg_standards_21.csv", "raw_ghg_std")
pol_mgpo     <- read_pol_csv("w_mgpo_21.csv", "raw_mgpo")
pol_pubbldg  <- read_pol_csv("public_building_standards.csv", "raw_pubbldg")
pol_compst   <- read_pol_csv("w_complete_streets_21.csv", "raw_complete_st")

# Also load full-history adoption year (back to 1970) to properly classify never-treated vs already-treated for sunab!
get_first_adopt <- function(fname, treat_col) {
  df <- read_csv(file.path(raw_dir, "replication/policy_data", fname),
                 show_col_types = FALSE, name_repair = "minimal")
  yr_cols <- grep("^[0-9]{4}$", names(df), value = TRUE)
  st_col <- names(df)[1]
  df %>%
    select(State = all_of(st_col), all_of(yr_cols)) %>%
    filter(State %in% disc_states) %>%
    pivot_longer(-State, names_to = "Year", values_to = "v") %>%
    mutate(Year = as.integer(Year), v = suppressWarnings(as.numeric(v))) %>%
    filter(Year <= 2016) %>%
    group_by(State) %>%
    summarise(
      !!paste0("adopt_yr_", treat_col) := if (any(!is.na(v) & v > 0)) min(Year[!is.na(v) & v > 0]) else 10000L,
      .groups = "drop"
    )
}

adopt_yrs <- tibble(State = disc_states) %>%
  left_join(get_first_adopt("netmeter_yearadopted_21.csv", "netmeter"), by = "State") %>%
  left_join(get_first_adopt("w_Environment_Solar_TaxCredit_21.csv", "solartax"), by = "State") %>%
  left_join(get_first_adopt("community_solar.csv", "commsolar"), by = "State") %>%
  left_join(get_first_adopt("pace_21.csv", "pace"), by = "State") %>%
  left_join(get_first_adopt("w4_gas_decoupling_21.csv", "gas_decoup"), by = "State") %>%
  left_join(get_first_adopt("w4_electric_decoupling_21.csv", "elec_decoup"), by = "State") %>%
  left_join(get_first_adopt("fgd_21.csv", "fgd"), by = "State") %>%
  left_join(get_first_adopt("ghg_standards_21.csv", "ghg_std"), by = "State") %>%
  left_join(get_first_adopt("w_mgpo_21.csv", "mgpo"), by = "State") %>%
  left_join(get_first_adopt("public_building_standards.csv", "pubbldg"), by = "State") %>%
  left_join(get_first_adopt("w_complete_streets_21.csv", "complete_st"), by = "State")

# Merge into discovery panel and construct exact outcomes/controls
df <- panel %>%
  left_join(pol_netmeter, by = c("State", "Year")) %>%
  left_join(pol_solartax, by = c("State", "Year")) %>%
  left_join(pol_commsol, by = c("State", "Year")) %>%
  left_join(pol_pace, by = c("State", "Year")) %>%
  left_join(pol_gasdec, by = c("State", "Year")) %>%
  left_join(pol_elecdec, by = c("State", "Year")) %>%
  left_join(pol_fgd, by = c("State", "Year")) %>%
  left_join(pol_ghgstd, by = c("State", "Year")) %>%
  left_join(pol_mgpo, by = c("State", "Year")) %>%
  left_join(pol_pubbldg, by = c("State", "Year")) %>%
  left_join(pol_compst, by = c("State", "Year")) %>%
  left_join(adopt_yrs, by = "State") %>%
  mutate(
    # Binary indicators for ordinal policies
    bin_netmeter   = as.integer(raw_netmeter > 0),
    bin_solartax   = as.integer(raw_solartax > 0),
    bin_commsolar  = as.integer(raw_commsolar > 0),
    bin_pace       = as.integer(raw_pace > 0),
    bin_gas_decoup = as.integer(raw_gas_decoup > 0),
    bin_elec_decoup= as.integer(raw_elec_decoup > 0),
    bin_fgd        = as.integer(raw_fgd > 0),
    bin_ghg_std    = as.integer(raw_ghg_std > 0),
    bin_mgpo       = as.integer(raw_mgpo > 0),
    bin_pubbldg    = as.integer(raw_pubbldg > 0),
    bin_complete_st= as.integer(raw_complete_st > 0),
    # Outcomes
    Solar_Com_pc_MMBtu = Solar_Com_BBtu / Pop_Thousands,
    log1p_Solar_Res_pc = log1p(Solar_Res_pc_MMBtu),
    log1p_Solar_Com_pc = log1p(Solar_Com_pc_MMBtu),
    log1p_Solar_Dist_pc = log1p(Solar_Dist_pc_MMBtu),
    asinh_Solar_Res_pc = asinh(Solar_Res_pc_MMBtu * 100), # scaled to avoid tiny-x linearity
    asinh_Solar_Dist_pc = asinh(Solar_Dist_pc_MMBtu * 100),
    log_Solar_Res_pos = ifelse(Solar_Res_pc_MMBtu > 0, log(Solar_Res_pc_MMBtu), NA_real_),
    log_Gas_Res_pc = log(Gas_Res_pc_MMBtu),
    Gas_Com_pc_MMBtu = Gas_Com_BBtu / Pop_Thousands,
    log_Gas_Com_pc = log(Gas_Com_pc_MMBtu),
    Elec_Com_pc_MMBtu = Elec_Com_BBtu / Pop_Thousands,
    log_Elec_Res_pc = log(Elec_Res_pc_MMBtu),
    log_Elec_Com_pc = log(Elec_Com_pc_MMBtu),
    log_EnergyInt = log(EnergyIntensity_kBtu_per_2012USD),
    log_Elec_CO2_pc = log(Elec_CO2_pc),
    log_Total_CO2_pc = log(EmissionsPerCapita_tCO2),
    log_Elec_SO2_pc = log(Elec_SO2_pc),
    log_Elec_NOx_pc = log(Elec_NOx_pc),
    log_Elec_CI = log(Elec_CarbonIntensity_t_per_MWh),
    log_MotorGas_pc = log(MotorGas_pc_MMBtu),
    # Controls
    log_Price_Elec_Res = log(Price_Elec_Res),
    log_Price_Elec_Com = log(Price_Elec_Com),
    log_Price_Gas_Res  = log(Price_Gas_Res),
    log_Price_Gas_Com  = log(Price_Gas_Com),
    log_RealGDP_pc = log(RealGDP_M2012USD / Pop_Thousands),
    SolarCF_std = as.numeric(scale(NREL_Solar_MeanCF)),
    Year_num = Year - 1998
  ) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    # Lags and Leads for placebo checks
    across(c(bin_netmeter, bin_solartax, raw_solartax, bin_commsolar, bin_pace,
             bin_gas_decoup, raw_gas_decoup, bin_elec_decoup, bin_fgd, bin_ghg_std,
             bin_mgpo, bin_pubbldg, bin_complete_st, ACEEE_Score, EERS_target, climate_irt),
           list(lag1 = ~lag(.x, 1), lead1 = ~lead(.x, 1), lead2 = ~lead(.x, 2)))
  ) %>%
  ungroup()

# Build 72 Discovery Border Pairs panel
borders <- read_csv(file.path(cache_dir, "state_borders.csv"), show_col_types = FALSE) %>%
  filter(State1 %in% disc_states, State2 %in% disc_states)
stopifnot(nrow(borders) == 72)

bp_df <- bind_rows(
  borders %>% transmute(PairID, State = State1),
  borders %>% transmute(PairID, State = State2)
) %>%
  inner_join(df, by = "State", relationship = "many-to-many")

# Helper to extract coefficient from feols safely
extract_coef <- function(mod, term_pat, label_block, outcome, treat, spec) {
  if (is.null(mod)) return(NULL)
  ct <- as.data.frame(coeftable(mod))
  ct$term <- rownames(ct)
  row <- ct %>% filter(term == term_pat)
  if (nrow(row) == 0) return(NULL)
  tibble(
    block = label_block,
    outcome = outcome,
    treat = treat,
    spec = spec,
    n = nobs(mod),
    est = row$Estimate[1],
    se = row$`Std. Error`[1],
    t_stat = row$`t value`[1],
    p_val = row$`Pr(>|t|)`[1]
  )
}

run_policy_battery <- function(data, bp_data, block, outcome, treat, treat_lead1, treat_lead2,
                               adopt_col, controls_rhs = NULL, min_year = 1998) {
  dsub <- data %>% filter(Year >= min_year, !is.na(.data[[outcome]]), !is.na(.data[[treat]]))
  bsub <- bp_data %>% filter(Year >= min_year, !is.na(.data[[outcome]]), !is.na(.data[[treat]]))
  ctrl <- if (is.null(controls_rhs) || controls_rhs == "") "" else paste("+", controls_rhs)

  res <- list()
  # 1. Baseline TWFE (State + Year)
  f1 <- as.formula(paste0(outcome, " ~ ", treat, ctrl, " | State + Year"))
  m1 <- tryCatch(feols(f1, data = dsub, vcov = ~State), error = function(e) NULL)
  res[[1]] <- extract_coef(m1, treat, block, outcome, treat, "TWFE_State_Year")

  # 2. Region x Year FE
  f2 <- as.formula(paste0(outcome, " ~ ", treat, ctrl, " | State + CensusRegion^Year"))
  m2 <- tryCatch(feols(f2, data = dsub, vcov = ~State), error = function(e) NULL)
  res[[2]] <- extract_coef(m2, treat, block, outcome, treat, "RegionXYear")

  # 3. State linear trends
  f3 <- as.formula(paste0(outcome, " ~ ", treat, ctrl, " | State[Year_num] + Year"))
  m3 <- tryCatch(feols(f3, data = dsub, vcov = ~State), error = function(e) NULL)
  res[[3]] <- extract_coef(m3, treat, block, outcome, treat, "StateTrends")

  # 4. 72 Discovery Border Pairs (State + PairID^Year)
  f4 <- as.formula(paste0(outcome, " ~ ", treat, ctrl, " | State + PairID^Year"))
  m4 <- tryCatch(feols(f4, data = bsub, vcov = ~State + PairID), error = function(e) NULL)
  res[[4]] <- extract_coef(m4, treat, block, outcome, treat, "BorderPairs_72")

  # 5. Lead-1 Placebo (controlling for contemporaneous)
  if (!is.null(treat_lead1) && treat_lead1 %in% names(dsub)) {
    f5 <- as.formula(paste0(outcome, " ~ ", treat, " + ", treat_lead1, ctrl, " | State + CensusRegion^Year"))
    m5 <- tryCatch(feols(f5, data = dsub, vcov = ~State), error = function(e) NULL)
    res[[5]] <- extract_coef(m5, treat_lead1, block, outcome, treat, "Placebo_Lead1_in_RegYr")
  }
  # 6. Lead-2 Placebo
  if (!is.null(treat_lead2) && treat_lead2 %in% names(dsub)) {
    f6 <- as.formula(paste0(outcome, " ~ ", treat, " + ", treat_lead2, ctrl, " | State + CensusRegion^Year"))
    m6 <- tryCatch(feols(f6, data = dsub, vcov = ~State), error = function(e) NULL)
    res[[6]] <- extract_coef(m6, treat_lead2, block, outcome, treat, "Placebo_Lead2_in_RegYr")
  }

  # 7. Clean Staggered Sun & Abraham (2021) ATT (exclude already-treated before min_year+1)
  if (!is.null(adopt_col) && adopt_col %in% names(dsub)) {
    d_sa <- dsub %>% filter(.data[[adopt_col]] == 10000L | .data[[adopt_col]] > min_year)
    n_sw <- n_distinct(d_sa$State[d_sa[[adopt_col]] < 10000L])
    n_nv <- n_distinct(d_sa$State[d_sa[[adopt_col]] == 10000L])
    if (n_sw >= 4 && n_nv >= 3) {
      f_sa <- as.formula(paste0(outcome, " ~ sunab(", adopt_col, ", Year)", ctrl, " | State + Year"))
      m_sa <- tryCatch(feols(f_sa, data = d_sa, vcov = ~State), error = function(e) NULL)
      if (!is.null(m_sa)) {
        att <- tryCatch(summary(m_sa, agg = "ATT"), error = function(e) NULL)
        if (!is.null(att)) {
          ct <- as.data.frame(coeftable(att))
          ct$term <- rownames(ct)
          row <- ct %>% filter(term == "ATT")
          if (nrow(row) > 0) {
            res[[7]] <- tibble(
              block = block, outcome = outcome, treat = treat,
              spec = sprintf("SunAb_ATT(sw=%d,nv=%d)", n_sw, n_nv),
              n = nobs(m_sa), est = row$Estimate[1], se = row$`Std. Error`[1],
              t_stat = row$`t value`[1], p_val = row$`Pr(>|t|)`[1]
            )
          }
        }
        # Also test joint pre-trend (t = -4 to -2)
        ct_all <- as.data.frame(coeftable(m_sa))
        ct_all$term <- rownames(ct_all)
        pre_terms <- ct_all %>% filter(grepl("Year::-([234])$", term))
        if (nrow(pre_terms) > 0) {
          res[[8]] <- tibble(
            block = block, outcome = outcome, treat = treat,
            spec = "SunAb_PreTrend_Avg(-4..-2)",
            n = nobs(m_sa),
            est = mean(pre_terms$Estimate),
            se = sqrt(mean(pre_terms$`Std. Error`^2)),
            t_stat = mean(pre_terms$Estimate) / sqrt(mean(pre_terms$`Std. Error`^2)),
            p_val = NA_real_
          )
        }
      }
    }
  }
  bind_rows(res)
}

# ==============================================================================
# BLOCK A1: ROOFTOP SOLAR POLICIES (Net Metering, Solar Tax Credit, Community Solar, PACE)
# ==============================================================================
cat("=== RUNNING BLOCK A1: ROOFTOP SOLAR POLICIES ===\n")
solar_ctrl <- "log_Price_Elec_Res + i(Year, SolarCF_std)"
solar_ctrl_nodup <- "log_Price_Elec_Res" # for BorderPairs where PairID^Year absorbs local solar trends

a1_specs <- tribble(
  ~outcome, ~treat, ~l1, ~l2, ~adopt, ~ctrl, ~min_yr,
  "log1p_Solar_Res_pc",  "bin_netmeter",  "bin_netmeter_lead1",  "bin_netmeter_lead2",  "adopt_yr_netmeter",  solar_ctrl, 1998,
  "log1p_Solar_Com_pc",  "bin_netmeter",  "bin_netmeter_lead1",  "bin_netmeter_lead2",  "adopt_yr_netmeter",  solar_ctrl, 1998,
  "log1p_Solar_Dist_pc", "bin_netmeter",  "bin_netmeter_lead1",  "bin_netmeter_lead2",  "adopt_yr_netmeter",  solar_ctrl, 1998,
  "asinh_Solar_Res_pc",  "bin_netmeter",  "bin_netmeter_lead1",  "bin_netmeter_lead2",  "adopt_yr_netmeter",  solar_ctrl, 1998,
  "log1p_Solar_Res_pc",  "bin_solartax",  "bin_solartax_lead1",  "bin_solartax_lead2",  "adopt_yr_solartax",  solar_ctrl, 1998,
  "log1p_Solar_Dist_pc", "bin_solartax",  "bin_solartax_lead1",  "bin_solartax_lead2",  "adopt_yr_solartax",  solar_ctrl, 1998,
  "log1p_Solar_Res_pc",  "raw_solartax",  "raw_solartax_lead1",  "raw_solartax_lead2",  "adopt_yr_solartax",  solar_ctrl, 1998,
  "log1p_Solar_Res_pc",  "bin_commsolar", "bin_commsolar_lead1", "bin_commsolar_lead2", "adopt_yr_commsolar", solar_ctrl, 2008,
  "log1p_Solar_Com_pc",  "bin_commsolar", "bin_commsolar_lead1", "bin_commsolar_lead2", "adopt_yr_commsolar", solar_ctrl, 2008,
  "log1p_Solar_Dist_pc", "bin_commsolar", "bin_commsolar_lead1", "bin_commsolar_lead2", "adopt_yr_commsolar", solar_ctrl, 2008,
  "log1p_Solar_Res_pc",  "bin_pace",      "bin_pace_lead1",      "bin_pace_lead2",      "adopt_yr_pace",      solar_ctrl, 1998,
  "log1p_Solar_Com_pc",  "bin_pace",      "bin_pace_lead1",      "bin_pace_lead2",      "adopt_yr_pace",      solar_ctrl, 1998,
  "log1p_Solar_Dist_pc", "bin_pace",      "bin_pace_lead1",      "bin_pace_lead2",      "adopt_yr_pace",      solar_ctrl, 1998
)

res_a1 <- pmap_dfr(a1_specs, function(outcome, treat, l1, l2, adopt, ctrl, min_yr) {
  run_policy_battery(df, bp_df, "A1_RooftopSolar", outcome, treat, l1, l2, adopt, ctrl, min_yr)
})

# Also extract the Price_Elec_Res benchmark from the netmeter RegYr model
m_solar_bench <- feols(log1p_Solar_Dist_pc ~ bin_netmeter + bin_solartax + bin_pace + log_Price_Elec_Res + i(Year, SolarCF_std) | State + CensusRegion^Year,
                       data = df, vcov = ~State)
cat("Joint Rooftop Solar Horse-Race (Region x Year + SolarCF x Year):\n")
print(summary(m_solar_bench))

# ==============================================================================
# BLOCK A2: GAS DECOUPLING -> NATURAL GAS CONSUMPTION (vs GAS PRICE)
# ==============================================================================
cat("\n=== RUNNING BLOCK A2: GAS DECOUPLING ===\n")
a2_specs <- tribble(
  ~outcome, ~treat, ~l1, ~l2, ~adopt, ~ctrl, ~min_yr,
  "log_Gas_Res_pc", "bin_gas_decoup", "bin_gas_decoup_lead1", "bin_gas_decoup_lead2", "adopt_yr_gas_decoup", "HDD_z + log_Price_Gas_Res", 1998,
  "log_Gas_Com_pc", "bin_gas_decoup", "bin_gas_decoup_lead1", "bin_gas_decoup_lead2", "adopt_yr_gas_decoup", "HDD_z + log_Price_Gas_Com", 1998,
  "log_Gas_Res_pc", "raw_gas_decoup", "raw_gas_decoup_lead1", "raw_gas_decoup_lead2", "adopt_yr_gas_decoup", "HDD_z + log_Price_Gas_Res", 1998,
  "log_Gas_Com_pc", "raw_gas_decoup", "raw_gas_decoup_lead1", "raw_gas_decoup_lead2", "adopt_yr_gas_decoup", "HDD_z + log_Price_Gas_Com", 1998
)
res_a2 <- pmap_dfr(a2_specs, function(outcome, treat, l1, l2, adopt, ctrl, min_yr) {
  run_policy_battery(df, bp_df, "A2_GasDecoupling", outcome, treat, l1, l2, adopt, ctrl, min_yr)
})

# Price & HDD benchmark comparison
m_gas_res <- feols(log_Gas_Res_pc ~ bin_gas_decoup + log_Price_Gas_Res + HDD_z | State + CensusRegion^Year, data = df, vcov = ~State)
m_gas_com <- feols(log_Gas_Com_pc ~ bin_gas_decoup + log_Price_Gas_Com + HDD_z | State + CensusRegion^Year, data = df, vcov = ~State)
cat("Gas Decoupling vs Gas Price & HDD (Res & Com):\n")
etable(m_gas_res, m_gas_com)

# ==============================================================================
# BLOCK A4: POWER-PLANT STANDARDS & OTHER UNTOUCHED POLICIES
# ==============================================================================
cat("\n=== RUNNING BLOCK A4: POWER-PLANT STANDARDS & OTHER POLICIES ===\n")
a4_specs <- tribble(
  ~outcome, ~treat, ~l1, ~l2, ~adopt, ~ctrl, ~min_yr,
  "log_Elec_SO2_pc", "bin_fgd",         "bin_fgd_lead1",         "bin_fgd_lead2",         "adopt_yr_fgd",         "log_RealGDP_pc", 1998,
  "log_Elec_NOx_pc", "bin_fgd",         "bin_fgd_lead1",         "bin_fgd_lead2",         "adopt_yr_fgd",         "log_RealGDP_pc", 1998,
  "log_Elec_CO2_pc", "bin_fgd",         "bin_fgd_lead1",         "bin_fgd_lead2",         "adopt_yr_fgd",         "log_RealGDP_pc", 1998,
  "log_Elec_CI",     "bin_fgd",         "bin_fgd_lead1",         "bin_fgd_lead2",         "adopt_yr_fgd",         "log_RealGDP_pc", 1998,
  "log_Elec_CO2_pc", "bin_ghg_std",     "bin_ghg_std_lead1",     "bin_ghg_std_lead2",     "adopt_yr_ghg_std",     "log_RealGDP_pc", 1998,
  "log_Elec_CI",     "bin_ghg_std",     "bin_ghg_std_lead1",     "bin_ghg_std_lead2",     "adopt_yr_ghg_std",     "log_RealGDP_pc", 1998,
  "log_Elec_SO2_pc", "bin_ghg_std",     "bin_ghg_std_lead1",     "bin_ghg_std_lead2",     "adopt_yr_ghg_std",     "log_RealGDP_pc", 1998,
  "log_Elec_NOx_pc", "bin_ghg_std",     "bin_ghg_std_lead1",     "bin_ghg_std_lead2",     "adopt_yr_ghg_std",     "log_RealGDP_pc", 1998,
  "log_Elec_CO2_pc", "bin_mgpo",        "bin_mgpo_lead1",        "bin_mgpo_lead2",        "adopt_yr_mgpo",        "log_RealGDP_pc", 1998,
  "log_Elec_Com_pc", "bin_pubbldg",     "bin_pubbldg_lead1",     "bin_pubbldg_lead2",     "adopt_yr_pubbldg",     "CDD_z + HDD_z + log_Price_Elec_Com", 2000,
  "log_EnergyInt",   "bin_pubbldg",     "bin_pubbldg_lead1",     "bin_pubbldg_lead2",     "adopt_yr_pubbldg",     "CDD_z + HDD_z", 2000,
  "log_MotorGas_pc", "bin_complete_st", "bin_complete_st_lead1", "bin_complete_st_lead2", "adopt_yr_complete_st", "log(Price_MotorGas) + log_RealGDP_pc", 1998
)
res_a4 <- pmap_dfr(a4_specs, function(outcome, treat, l1, l2, adopt, ctrl, min_yr) {
  run_policy_battery(df, bp_df, "A4_Standards_Other", outcome, treat, l1, l2, adopt, ctrl, min_yr)
})

# ==============================================================================
# BLOCK A3: ACEEE SCORECARD (2006-2016) & STATUTE-IMPLEMENTATION GAP
# ==============================================================================
cat("\n=== RUNNING BLOCK A3: ACEEE SCORECARD & STATUTE-IMPLEMENTATION GAP ===\n")
df_ac <- df %>%
  filter(!is.na(ACEEE_Score)) %>%
  group_by(Year) %>%
  mutate(
    z_ACEEE = as.numeric(scale(ACEEE_Score)),
    z_IRT   = as.numeric(scale(climate_irt)),
    z_EERS  = as.numeric(scale(EERS_target)),
    Statute_Impl_Gap = z_ACEEE - z_IRT # positive = stronger implementation than statutory IRT
  ) %>%
  ungroup() %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    z_ACEEE_lag1 = lag(z_ACEEE, 1), # note: 2008 lag1 is 2006 (2yr jump); also compute strict yr-1
    ACEEE_strict_lag1 = ifelse(Year - lag(Year, 1) == 1, lag(z_ACEEE, 1), NA_real_),
    ACEEE_strict_lead1 = ifelse(lead(Year, 1) - Year == 1, lead(z_ACEEE, 1), NA_real_),
    z_IRT_strict_lag1 = ifelse(Year - lag(Year, 1) == 1, lag(z_IRT, 1), NA_real_),
    z_EERS_strict_lag1 = ifelse(Year - lag(Year, 1) == 1, lag(z_EERS, 1), NA_real_)
  ) %>%
  ungroup()

bp_ac <- bind_rows(
  borders %>% transmute(PairID, State = State1),
  borders %>% transmute(PairID, State = State2)
) %>%
  inner_join(df_ac, by = "State", relationship = "many-to-many")

aceee_outcomes <- c("log_EnergyInt", "log_Elec_Res_pc", "log_Elec_Com_pc", "log_Elec_CO2_pc", "log_Total_CO2_pc")
res_a3_list <- list()
for (y in aceee_outcomes) {
  ctrl_y <- if (y %in% c("log_Elec_Res_pc", "log_Elec_Com_pc")) " + CDD_z + HDD_z + log_Price_Elec_Res" else " + CDD_z + HDD_z"
  # Horserace: z_ACEEE + z_IRT + z_EERS (TWFE, RegYr, BorderPairs)
  m_tw <- feols(as.formula(paste0(y, " ~ z_ACEEE + z_IRT + z_EERS", ctrl_y, " | State + Year")), data = df_ac, vcov = ~State)
  m_ry <- feols(as.formula(paste0(y, " ~ z_ACEEE + z_IRT + z_EERS", ctrl_y, " | State + CensusRegion^Year")), data = df_ac, vcov = ~State)
  m_bp <- feols(as.formula(paste0(y, " ~ z_ACEEE + z_IRT + z_EERS", ctrl_y, " | State + PairID^Year")), data = bp_ac, vcov = ~State + PairID)
  # Strict lagged horserace
  m_lg <- feols(as.formula(paste0(y, " ~ ACEEE_strict_lag1 + z_IRT_strict_lag1 + z_EERS_strict_lag1", ctrl_y, " | State + CensusRegion^Year")), data = df_ac, vcov = ~State)
  # Lead-1 placebo
  m_pl <- feols(as.formula(paste0(y, " ~ z_ACEEE + ACEEE_strict_lead1 + z_IRT", ctrl_y, " | State + CensusRegion^Year")), data = df_ac, vcov = ~State)

  for (tr in c("z_ACEEE", "z_IRT", "z_EERS")) {
    res_a3_list[[length(res_a3_list)+1]] <- extract_coef(m_tw, tr, "A3_ACEEE_Horserace", y, tr, "TWFE_State_Year")
    res_a3_list[[length(res_a3_list)+1]] <- extract_coef(m_ry, tr, "A3_ACEEE_Horserace", y, tr, "RegionXYear")
    res_a3_list[[length(res_a3_list)+1]] <- extract_coef(m_bp, tr, "A3_ACEEE_Horserace", y, tr, "BorderPairs_72")
  }
  res_a3_list[[length(res_a3_list)+1]] <- extract_coef(m_lg, "ACEEE_strict_lag1", "A3_ACEEE_Horserace", y, "ACEEE_lag1", "Lagged_RegionXYear")
  res_a3_list[[length(res_a3_list)+1]] <- extract_coef(m_pl, "ACEEE_strict_lead1", "A3_ACEEE_Horserace", y, "ACEEE_lead1", "Placebo_Lead1_RegYr")
}
res_a3 <- bind_rows(res_a3_list)

# Statute-Implementation Gap Determinants (Cross-Sectional & Panel!)
gap_state_avg <- df_ac %>%
  group_by(State, CensusRegion) %>%
  summarise(
    mean_ACEEE = mean(ACEEE_Score, na.rm = TRUE),
    mean_z_ACEEE = mean(z_ACEEE, na.rm = TRUE),
    mean_z_IRT = mean(z_IRT, na.rm = TRUE),
    mean_Gap = mean(Statute_Impl_Gap, na.rm = TRUE),
    mean_Ideology = mean(Ideology, na.rm = TRUE),
    mean_TW_Ideol = mean(TW_MRP_Ideology, na.rm = TRUE),
    mean_UnifiedDem = mean(UnifiedDem, na.rm = TRUE),
    mean_UnifiedRep = mean(UnifiedRep, na.rm = TRUE),
    EverDereg = max(EverDeregulated, na.rm = TRUE),
    mean_PriceElec = mean(Price_Elec_All, na.rm = TRUE),
    mean_UnionPub = mean(Union_Public, na.rm = TRUE),
    mean_GDPpc = mean(RealGDP_M2012USD / Pop_Thousands, na.rm = TRUE),
    mean_MiningShare = mean(GDP_MiningOilGas_Share, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_Gap))

cat("\nTop 8 Implementation Over-Performers (z_ACEEE - z_IRT > 0) and Bottom 8 Under-Performers:\n")
print(head(gap_state_avg %>% select(State, CensusRegion, mean_ACEEE, mean_z_ACEEE, mean_z_IRT, mean_Gap, EverDereg, mean_UnifiedDem, mean_Ideology), 8))
print(tail(gap_state_avg %>% select(State, CensusRegion, mean_ACEEE, mean_z_ACEEE, mean_z_IRT, mean_Gap, EverDereg, mean_UnifiedDem, mean_Ideology), 8))

# Panel & Cross-sectional regressions of Statute-Implementation Gap
m_gap_cs1 <- lm(mean_Gap ~ mean_Ideology + EverDereg + log(mean_PriceElec) + log(mean_GDPpc) + mean_MiningShare, data = gap_state_avg)
m_gap_cs2 <- lm(mean_Gap ~ mean_UnifiedDem + mean_UnifiedRep + EverDereg + mean_UnionPub + log(mean_GDPpc), data = gap_state_avg)
m_gap_fe1 <- feols(Statute_Impl_Gap ~ UnifiedDem + UnifiedRep + Ideology + UtilityDereg | State + Year, data = df_ac, vcov = ~State)
m_gap_fe2 <- feols(Statute_Impl_Gap ~ UnifiedDem + UnifiedRep + Ideology + UtilityDereg | State + CensusRegion^Year, data = df_ac, vcov = ~State)
m_gap_bp  <- feols(Statute_Impl_Gap ~ UnifiedDem + UnifiedRep + Ideology + UtilityDereg | State + PairID^Year, data = bp_ac, vcov = ~State + PairID)
m_ac_fe1  <- feols(z_ACEEE ~ UnifiedDem + UnifiedRep + Ideology + UtilityDereg | State + CensusRegion^Year, data = df_ac, vcov = ~State)
m_irt_fe1 <- feols(z_IRT   ~ UnifiedDem + UnifiedRep + Ideology + UtilityDereg | State + CensusRegion^Year, data = df_ac, vcov = ~State)

cat("\nStatute-Implementation Gap (Cross-Section OLS):\n")
print(summary(m_gap_cs1)$coefficients)
print(summary(m_gap_cs2)$coefficients)
cat("\nStatute-Implementation Gap & Components (Panel FE + Border Pairs):\n")
etable(m_gap_fe1, m_gap_fe2, m_gap_bp, m_ac_fe1, m_irt_fe1)

gap_panel_tbl <- bind_rows(
  tidy(m_gap_cs1) %>% mutate(model = "CS_Gap_Ideol"),
  tidy(m_gap_cs2) %>% mutate(model = "CS_Gap_Party"),
  as.data.frame(coeftable(m_gap_fe1)) %>% rownames_to_column("term") %>% rename(estimate = Estimate, std.error = `Std. Error`, statistic = `t value`, p.value = `Pr(>|t|)`) %>% mutate(model = "FE_Gap_StateYear"),
  as.data.frame(coeftable(m_gap_fe2)) %>% rownames_to_column("term") %>% rename(estimate = Estimate, std.error = `Std. Error`, statistic = `t value`, p.value = `Pr(>|t|)`) %>% mutate(model = "FE_Gap_RegYear"),
  as.data.frame(coeftable(m_gap_bp))  %>% rownames_to_column("term") %>% rename(estimate = Estimate, std.error = `Std. Error`, statistic = `t value`, p.value = `Pr(>|t|)`) %>% mutate(model = "FE_Gap_Border72"),
  as.data.frame(coeftable(m_ac_fe1))  %>% rownames_to_column("term") %>% rename(estimate = Estimate, std.error = `Std. Error`, statistic = `t value`, p.value = `Pr(>|t|)`) %>% mutate(model = "FE_zACEEE_RegYear"),
  as.data.frame(coeftable(m_irt_fe1)) %>% rownames_to_column("term") %>% rename(estimate = Estimate, std.error = `Std. Error`, statistic = `t value`, p.value = `Pr(>|t|)`) %>% mutate(model = "FE_zIRT_RegYear")
)

all_angleA <- bind_rows(res_a1, res_a2, res_a3, res_a4)
write_csv(all_angleA, file.path(out_dir, "hunt14_angleA_policy_matches.csv"))
write_csv(gap_state_avg, file.path(out_dir, "hunt14_aceee_gap_states.csv"))
write_csv(gap_panel_tbl, file.path(out_dir, "hunt14_aceee_gap_drivers.csv"))

cat("\n=== SUMMARY OF SIGNIFICANT / NOTABLE HITS IN ANGLE A (|t| >= 1.8) ===\n")
print(all_angleA %>% filter(abs(t_stat) >= 1.8) %>% arrange(block, outcome, treat, spec), n = 100, width = 160)
