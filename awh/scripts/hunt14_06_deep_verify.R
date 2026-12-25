#!/usr/bin/env Rscript
# Wave-3 Hunter 14 - Step 6: Deep Verification Battery (LP-DiD, Event Studies, Border Pairs, Placebos, LOSO)
# STRICT DISCOVERY LOCK: 40 Discovery states ONLY, Year <= 2016 ONLY.

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999)
set.seed(1406)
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

borders <- read_csv(file.path(cache_dir, "state_borders.csv"), show_col_types = FALSE) %>%
  filter(State1 %in% disc_states, State2 %in% disc_states)
stopifnot(nrow(borders) == 72)

nrel <- read_csv(file.path(out_dir, "hunt14_nrel_spatial_discovery.csv"), show_col_types = FALSE) %>%
  filter(State %in% disc_states)

# Read raw policies cleanly
read_pol_csv <- function(fname, colname) {
  df <- read_csv(file.path(raw_dir, "replication/policy_data", fname), show_col_types = FALSE, name_repair = "minimal")
  yr_cols <- grep("^[0-9]{4}$", names(df), value = TRUE)
  st_col <- names(df)[1]
  df %>%
    select(State = all_of(st_col), all_of(yr_cols)) %>%
    filter(State %in% disc_states) %>%
    pivot_longer(-State, names_to = "Year", values_to = colname) %>%
    mutate(Year = as.integer(Year), !!colname := suppressWarnings(as.numeric(.data[[colname]]))) %>%
    filter(Year <= 2016)
}

get_adopt_yr <- function(df_pol, colname) {
  df_pol %>%
    group_by(State) %>%
    summarise(adopt_yr = if (any(!is.na(.data[[colname]]) & .data[[colname]] > 0)) min(Year[!is.na(.data[[colname]]) & .data[[colname]] > 0]) else 10000L,
              .groups = "drop")
}

p_nm  <- read_pol_csv("netmeter_yearadopted_21.csv", "nm")
p_pac <- read_pol_csv("pace_21.csv", "pace")
p_cs  <- read_pol_csv("community_solar.csv", "commsol")
p_fgd <- read_pol_csv("fgd_21.csv", "fgd")
p_cst <- read_pol_csv("w_complete_streets_21.csv", "compst")
p_pbf <- read_pol_csv("environment_publicbenefit_funds_21.csv", "pbf")
p_stx <- read_pol_csv("w_Environment_Solar_TaxCredit_21.csv", "solartax")
p_rps <- read_pol_csv("x_RPS_targets_bindingonly.csv", "rps_b")
p_eer <- read_pol_csv("x_eers.csv", "eers_b")
p_edc <- read_pol_csv("w4_electric_decoupling_21.csv", "edec")
p_ghg <- read_pol_csv("environment_ghg_cap_21.csv", "ghgcap")
p_car <- read_pol_csv("environment_CA_car_emissions_standards_21.csv", "cacar")

df <- panel %>%
  left_join(p_nm  %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_pac %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_cs  %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_fgd %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_cst %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_pbf %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_stx %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_rps %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_eer %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_edc %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_ghg %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_car %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(get_adopt_yr(p_nm, "nm") %>% rename(adopt_nm = adopt_yr), by = "State") %>%
  left_join(get_adopt_yr(p_pac, "pace") %>% rename(adopt_pace = adopt_yr), by = "State") %>%
  left_join(get_adopt_yr(p_cs, "commsol") %>% rename(adopt_cs = adopt_yr), by = "State") %>%
  left_join(get_adopt_yr(p_fgd, "fgd") %>% rename(adopt_fgd = adopt_yr), by = "State") %>%
  left_join(get_adopt_yr(p_cst, "compst") %>% rename(adopt_compst = adopt_yr), by = "State") %>%
  left_join(get_adopt_yr(p_pbf, "pbf") %>% rename(adopt_pbf = adopt_yr), by = "State") %>%
  mutate(
    across(c(nm, pace, commsol, fgd, compst, pbf, solartax, rps_b, eers_b, edec, ghgcap, cacar),
           ~as.integer(!is.na(.x) & .x > 0), .names = "b_{.col}"),
    Solar_Com_pc_MMBtu  = Solar_Com_BBtu / Pop_Thousands,
    log1p_Solar_Res_pc  = log1p(Solar_Res_pc_MMBtu),
    log1p_Solar_Com_pc  = log1p(Solar_Com_pc_MMBtu),
    log1p_Solar_Dist_pc = log1p(Solar_Dist_pc_MMBtu),
    log_Elec_SO2_pc     = log(Elec_SO2_pc),
    log_Elec_NOx_pc     = log(Elec_NOx_pc),
    log_Elec_CO2_pc     = log(Elec_CO2_pc),
    log_MotorGas_pc     = log(MotorGas_pc_MMBtu),
    log_Price_Elec_Res  = log(Price_Elec_Res),
    log_Price_MotorGas  = log(Price_MotorGas),
    log_RealGDP_pc      = log(RealGDP_M2012USD / Pop_Thousands),
    SolarCF_std         = as.numeric(scale(NREL_Solar_MeanCF)),
    IncentiveCount      = b_nm + b_solartax + b_pbf,
    MandateCount        = b_rps_b + b_eers_b + b_edec + b_ghgcap + b_cacar,
    Year_num            = Year - 1998
  ) %>%
  arrange(State, Year)

# Partisan group from TW_MRP_Ideology
st_party <- df %>%
  group_by(State) %>%
  summarise(TW = first(TW_MRP_Ideology), .groups = "drop") %>%
  mutate(PartisanGroup = case_when(
    TW <= quantile(TW, 1/3, na.rm = TRUE) ~ "Blue",
    TW >= quantile(TW, 2/3, na.rm = TRUE) ~ "Red",
    TRUE ~ "Purple"
  ))
df <- df %>% left_join(st_party %>% select(State, PartisanGroup), by = "State")

# ==============================================================================
# HELPER: CLEAN LP-DiD (Dube, Girardi, Jordà & Taylor 2023)
# For horizon h in -3..+4: Delta_h y = y_{t+h} - y_{t-1} regressed on Delta D_{t}
# Clean control restriction: (D_{t} == 1 & D_{t-1} == 0) OR (D_{t+h} == 0 & D_{t-1} == 0 for h>=0; D_{t}==0 for h<0)
# ==============================================================================
run_lpdid <- function(data, outcome, treat_bin, controls_diff = NULL, fe_str = "CensusRegion^Year",
                      horizons = -3:4, min_yr = 1998) {
  d0 <- data %>%
    filter(Year >= min_yr) %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(
      D_cur = .data[[treat_bin]],
      D_lag1 = lag(D_cur, 1),
      dD = D_cur - D_lag1,
      Y_lag1 = lag(.data[[outcome]], 1)
    ) %>%
    ungroup()

  map_dfr(horizons, function(h) {
    dh <- d0 %>%
      group_by(State) %>%
      mutate(
        Y_h = if (h >= 0) lead(.data[[outcome]], h) else lag(.data[[outcome]], -h),
        D_h = if (h >= 0) lead(D_cur, h) else lag(D_cur, -h),
        dY_h = Y_h - Y_lag1
      ) %>%
      ungroup() %>%
      filter(!is.na(dY_h), !is.na(dD), !is.na(D_lag1))

    # Clean control sample (Dube et al. 2023):
    # Treated switchers: dD == 1 (switched at t)
    # Clean controls: never treated through max(t, t+h): D_lag1 == 0 & D_cur == 0 & (if h>=0 then D_h == 0 else TRUE)
    if (h >= 0) {
      dh <- dh %>% filter(dD == 1 | (D_lag1 == 0 & D_cur == 0 & D_h == 0))
    } else {
      dh <- dh %>% filter(dD == 1 | (D_lag1 == 0 & D_cur == 0))
    }
    n_tr <- sum(dh$dD == 1)
    n_ct <- sum(dh$dD == 0)
    if (n_tr < 4 || n_ct < 10) return(tibble(horizon = h, n = nrow(dh), n_tr = n_tr, est = NA, se = NA, t_stat = NA, p_val = NA))

    rhs <- if (is.null(controls_diff) || controls_diff == "") "dD" else paste("dD +", controls_diff)
    m <- tryCatch(feols(as.formula(paste0("dY_h ~ ", rhs, " | ", fe_str)), data = dh, vcov = ~State), error = function(e) NULL)
    if (is.null(m)) return(tibble(horizon = h, n = nrow(dh), n_tr = n_tr, est = NA, se = NA, t_stat = NA, p_val = NA))
    ct <- coeftable(m)
    tibble(horizon = h, n = nobs(m), n_tr = n_tr,
           est = ct["dD", "Estimate"], se = ct["dD", "Std. Error"],
           t_stat = ct["dD", "t value"], p_val = ct["dD", "Pr(>|t|)"])
  })
}

# ==============================================================================
# VERIFY 1: LP-DiD EVENT STUDIES FOR ANGLE A CANDIDATES
# ==============================================================================
cat("=== VERIFY 1: CLEAN LP-DiD EVENT STUDIES (RegYr FE, Clean Controls) ===\n")
lpdid_all <- bind_rows(
  run_lpdid(df, "log1p_Solar_Dist_pc", "b_nm",      NULL, "CensusRegion^Year", -3:5, 1998) %>% mutate(case = "NetMeter -> SolarDist"),
  run_lpdid(df, "log1p_Solar_Com_pc",  "b_pace",    NULL, "CensusRegion^Year", -3:4, 1998) %>% mutate(case = "PACE -> SolarCom"),
  run_lpdid(df, "log1p_Solar_Res_pc",  "b_commsol", NULL, "CensusRegion^Year", -3:3, 2008) %>% mutate(case = "CommSolar -> SolarRes"),
  run_lpdid(df, "log_Elec_SO2_pc",     "b_fgd",     NULL, "CensusRegion^Year", -3:5, 1998) %>% mutate(case = "FGD -> ElecSO2_pc"),
  run_lpdid(df, "log_Elec_SO2_pc",     "b_fgd",     NULL, "Year",              -3:5, 1998) %>% mutate(case = "FGD -> ElecSO2_pc (YearFE)"),
  run_lpdid(df, "log_MotorGas_pc",     "b_compst",  NULL, "CensusRegion^Year", -3:5, 1998) %>% mutate(case = "CompleteSt -> MotorGas_pc"),
  run_lpdid(df, "log_MotorGas_pc",     "b_compst",  NULL, "Year",              -3:5, 1998) %>% mutate(case = "CompleteSt -> MotorGas_pc (YearFE)")
)
print(lpdid_all, n = 65, width = 140)
write_csv(lpdid_all, file.path(out_dir, "hunt14_verify_lpdid_angleA.csv"))

# Also run LOSO for FGD -> ElecSO2 (SunAb) and PACE -> SolarCom (RegYr) and CompleteSt -> MotorGas (SunAb)
loso_angleA <- list()
d_fgd_sa <- df %>% filter(adopt_fgd == 10000L | adopt_fgd > 1998)
d_cst_sa <- df %>% filter(adopt_compst == 10000L | adopt_compst > 1998)
for (st in disc_states) {
  # FGD SunAb ATT
  m1 <- tryCatch(summary(feols(log_Elec_SO2_pc ~ sunab(adopt_fgd, Year) + log_RealGDP_pc | State + Year,
                               data = d_fgd_sa %>% filter(State != st), vcov = ~State), agg = "ATT"), error = function(e) NULL)
  if (!is.null(m1)) {
    ct <- coeftable(m1)
    loso_angleA[[length(loso_angleA)+1]] <- tibble(case = "FGD_SunAb_SO2", dropped = st, est = ct["ATT", 1], se = ct["ATT", 2], t_stat = ct["ATT", 3], p_val = ct["ATT", 4])
  }
  # FGD SunAb with Region x Year FE!
  m1r <- tryCatch(summary(feols(log_Elec_SO2_pc ~ sunab(adopt_fgd, Year) + log_RealGDP_pc | State + CensusRegion^Year,
                                data = d_fgd_sa %>% filter(State != st), vcov = ~State), agg = "ATT"), error = function(e) NULL)
  if (!is.null(m1r)) {
    ct <- coeftable(m1r)
    loso_angleA[[length(loso_angleA)+1]] <- tibble(case = "FGD_SunAb_RegYr_SO2", dropped = st, est = ct["ATT", 1], se = ct["ATT", 2], t_stat = ct["ATT", 3], p_val = ct["ATT", 4])
  }
  # Complete Streets SunAb with Region x Year FE!
  m2 <- tryCatch(summary(feols(log_MotorGas_pc ~ sunab(adopt_compst, Year) + log_Price_MotorGas + log_RealGDP_pc | State + CensusRegion^Year,
                               data = d_cst_sa %>% filter(State != st), vcov = ~State), agg = "ATT"), error = function(e) NULL)
  if (!is.null(m2)) {
    ct <- coeftable(m2)
    loso_angleA[[length(loso_angleA)+1]] <- tibble(case = "CompleteSt_SunAb_RegYr_MotorGas", dropped = st, est = ct["ATT", 1], se = ct["ATT", 2], t_stat = ct["ATT", 3], p_val = ct["ATT", 4])
  }
  # PACE -> SolarCom RegYr
  m3 <- tryCatch(feols(log1p_Solar_Com_pc ~ b_pace + log_Price_Elec_Res + i(Year, SolarCF_std) | State + CensusRegion^Year,
                       data = df %>% filter(State != st), vcov = ~State), error = function(e) NULL)
  if (!is.null(m3)) {
    ct <- coeftable(m3)
    loso_angleA[[length(loso_angleA)+1]] <- tibble(case = "PACE_RegYr_SolarCom", dropped = st, est = ct["b_pace", 1], se = ct["b_pace", 2], t_stat = ct["b_pace", 3], p_val = ct["b_pace", 4])
  }
}
loso_a_tbl <- bind_rows(loso_angleA) %>%
  group_by(case) %>%
  summarise(min_est = min(est), max_est = max(est), min_t = min(t_stat), max_t = max(t_stat),
            min_p = min(p_val), max_p = max(p_val),
            worst_drop = dropped[which.max(p_val)],
            n_p05 = sum(p_val < 0.05), n_tot = n(), .groups = "drop")
cat("\n=== VERIFY 1B: ANGLE A LOSO JACKKNIFE SUMMARY ===\n")
print(loso_a_tbl, width = 160)
write_csv(loso_a_tbl, file.path(out_dir, "hunt14_verify_loso_angleA.csv"))

# ==============================================================================
# VERIFY 2: ACEEE STATUTE-IMPLEMENTATION GAP DIAGNOSTICS (Switcher check + LOSO)
# ==============================================================================
cat("\n=== VERIFY 2: ACEEE GAP SWITCHER CHECK & LOSO ===\n")
df_ac <- df %>%
  filter(!is.na(ACEEE_Score)) %>%
  group_by(Year) %>%
  mutate(z_ACEEE = as.numeric(scale(ACEEE_Score)), z_IRT = as.numeric(scale(climate_irt)),
         Gap = z_ACEEE - z_IRT) %>%
  ungroup()

dereg_sw <- df_ac %>%
  group_by(State) %>%
  summarise(min_d = min(UtilityDereg, na.rm = TRUE), max_d = max(UtilityDereg, na.rm = TRUE), .groups = "drop") %>%
  filter(min_d != max_d)
cat("UtilityDereg switchers inside ACEEE 2006-2016 Discovery sample:\n")
print(dereg_sw)

# LOSO on cross-sectional EverDereg -> mean_Gap
gap_cs <- df_ac %>%
  group_by(State) %>%
  summarise(mean_Gap = mean(Gap), EverDereg = max(EverDeregulated),
            mean_UnifDem = mean(UnifiedDem, na.rm = TRUE), mean_UnifRep = mean(UnifiedRep, na.rm = TRUE),
            mean_GDPpc = mean(RealGDP_M2012USD / Pop_Thousands), mean_UnionPub = mean(Union_Public, na.rm = TRUE),
            .groups = "drop")

loso_gap_cs <- map_dfr(gap_cs$State, function(st) {
  m <- lm(mean_Gap ~ EverDereg + mean_UnifDem + mean_UnifRep + log(mean_GDPpc) + mean_UnionPub, data = gap_cs %>% filter(State != st))
  s <- summary(m)$coefficients
  tibble(dropped = st, est = s["EverDereg", 1], se = s["EverDereg", 2], t_stat = s["EverDereg", 3], p_val = s["EverDereg", 4])
})
cat("Cross-sectional EverDereg -> Statute_Impl_Gap LOSO range:\n")
print(loso_gap_cs %>% summarise(min_est = min(est), max_est = max(est), min_t = min(t_stat), max_t = max(t_stat),
                                max_p = max(p_val), worst_drop = dropped[which.max(p_val)], n_p05 = sum(p_val < 0.05)))
write_csv(loso_gap_cs, file.path(out_dir, "hunt14_verify_aceee_gap_loso.csv"))

# ==============================================================================
# VERIFY 3: ANGLE B POLICY FEEDBACK STRESS TEST (PartisanGroup^Year FE, Placebos, Border72, LOSO)
# ==============================================================================
cat("\n=== VERIFY 3: ANGLE B POLICY FEEDBACK STRESS TESTS ===\n")
df_b <- df %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    Incent_lag1 = lag(IncentiveCount, 1),
    Incent_lead1 = lead(IncentiveCount, 1),
    pbf_lag1 = lag(b_pbf, 1),
    pbf_lead1 = lead(b_pbf, 1),
    pbf_lead2 = lead(b_pbf, 2)
  ) %>%
  ungroup()

bp_b <- bind_rows(borders %>% transmute(PairID, State = State1), borders %>% transmute(PairID, State = State2)) %>%
  inner_join(df_b, by = "State", relationship = "many-to-many")

m_b_py1 <- feols(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PartisanGroup^Year,
                 data = df_b, vcov = ~State)
m_b_pbf1 <- feols(MandateCount ~ pbf_lag1 + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 + log_RealGDP_pc | State + CensusRegion^Year,
                  data = df_b, vcov = ~State)
m_b_pbf2 <- feols(MandateCount ~ pbf_lag1 + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 + log_RealGDP_pc | State + PartisanGroup^Year,
                  data = df_b, vcov = ~State)
m_b_pbf3 <- feols(MandateCount ~ pbf_lag1 + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 + log_RealGDP_pc | State[Year_num] + Year,
                  data = df_b, vcov = ~State)
m_b_pbf4 <- feols(MandateCount ~ pbf_lag1 + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 + log_RealGDP_pc | State + PairID^Year,
                  data = bp_b, vcov = ~State + PairID)
m_b_pbf_pl <- feols(MandateCount ~ pbf_lag1 + pbf_lead1 + pbf_lead2 + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + CensusRegion^Year,
                    data = df_b, vcov = ~State)

cat("Incentive x PartisanGroup WITH PartisanGroup^Year FE (kills spurious partisan trends!):\n")
print(coeftable(m_b_py1))
cat("\nPBF_lag1 -> MandateCount Battery (RegYr, PartyYr, StateTrends, Border72, Placebos):\n")
etable(m_b_pbf1, m_b_pbf2, m_b_pbf3, m_b_pbf4, m_b_pbf_pl)

# ==============================================================================
# VERIFY 4: ANGLE D NREL SPATIAL GEOMETRY — FULL DECOMPOSITION, BORDER PAIRS, PLACEBOS, LOSO!
# ==============================================================================
cat("\n=== VERIFY 4: ANGLE D NREL GEOMETRY FULL DECOMPOSITION & STRESS TESTS ===\n")
base2000 <- df %>% filter(Year == 2000) %>% select(State, Pop_2000 = Pop_Thousands, GenTotal_2000 = Gen_Total_MWh)

nrel_d <- nrel %>%
  filter(!is.na(Wind_N_Sites)) %>%
  left_join(base2000, by = "State") %>%
  mutate(
    log_Pop_2000                = log(Pop_2000),
    log_GenTotal_2000           = log(GenTotal_2000),
    log1p_Wind_GW_Total         = log1p(Wind_Total_GW),
    log1p_Wind_GW_HighCF        = log1p(Wind_GW_HighCF),
    log1p_Wind_GW_EliteCF       = log1p(Wind_GW_EliteCF),
    log1p_Wind_GW_HighCF_Near15 = log1p(Wind_GW_HighCF_Near15),
    log1p_Wind_GW_Elite_Near15  = log1p(Wind_GW_EliteCF_Near15),
    log1p_Wind_GW_Near15_pc     = log1p(1000 * Wind_GW_HighCF_Near15 / Pop_2000),
    log1p_Wind_GW_Elite_pc      = log1p(1000 * Wind_GW_EliteCF / Pop_2000),
    log1p_Wind_GW_Elite_Near15_pc = log1p(1000 * Wind_GW_EliteCF_Near15 / Pop_2000),
    log_Wind_Elite_DistTrans    = log(Wind_Elite_DistTrans_Mean)
  ) %>%
  mutate(across(c(Wind_CF_Mean, Wind_CF_P95, log_Pop_2000, log_GenTotal_2000,
                  log1p_Wind_GW_Total, log1p_Wind_GW_HighCF, log1p_Wind_GW_EliteCF,
                  log1p_Wind_GW_HighCF_Near15, log1p_Wind_GW_Elite_Near15,
                  log1p_Wind_GW_Near15_pc, log1p_Wind_GW_Elite_pc, log1p_Wind_GW_Elite_Near15_pc,
                  Wind_Share_HighCF_Near15, log_Wind_Elite_DistTrans),
                ~as.numeric(scale(.x)), .names = "z_{.col}"))

cs16 <- df %>% filter(Year == 2016) %>% inner_join(nrel_d, by = "State") %>%
  mutate(log1p_Wind_MWh_pc = log1p(Gen_Wind_MWh_pc))

# Clean nested decomposition in 2016 cross-section (N=39)
cat("--- 4A. Cross-Sectional Decomposition (Does Near15 beat All Elite GW? Does Pop_2000 drive it?) ---\n")
cs_models <- list(
  "CS_WindSh: MeanCF only"                    = lm(Gen_Wind_Share ~ z_Wind_CF_Mean, data = cs16),
  "CS_WindSh: P95CF only"                     = lm(Gen_Wind_Share ~ z_Wind_CF_P95, data = cs16),
  "CS_WindSh: EliteGW (all) only"             = lm(Gen_Wind_Share ~ z_log1p_Wind_GW_EliteCF, data = cs16),
  "CS_WindSh: EliteGW_Near15 only"            = lm(Gen_Wind_Share ~ z_log1p_Wind_GW_Elite_Near15, data = cs16),
  "CS_WindSh: EliteGW_Near15 + MeanCF"        = lm(Gen_Wind_Share ~ z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean, data = cs16),
  "CS_WindSh: EliteGW_Near15 + EliteGW_all"   = lm(Gen_Wind_Share ~ z_log1p_Wind_GW_Elite_Near15 + z_log1p_Wind_GW_EliteCF, data = cs16),
  "CS_WindSh: EliteGW_Near15 + logPop2000"    = lm(Gen_Wind_Share ~ z_log1p_Wind_GW_Elite_Near15 + z_log_Pop_2000, data = cs16),
  "CS_WindSh: MeanCF + logPop2000"            = lm(Gen_Wind_Share ~ z_Wind_CF_Mean + z_log_Pop_2000, data = cs16),
  "CS_WindSh: Full HorseRace"                 = lm(Gen_Wind_Share ~ z_Wind_CF_Mean + z_Wind_CF_P95 + z_log1p_Wind_GW_EliteCF + z_log1p_Wind_GW_Elite_Near15 + z_log_Pop_2000, data = cs16),
  "CS_WindMWhpc: MeanCF + logPop2000"         = lm(log1p_Wind_MWh_pc ~ z_Wind_CF_Mean + z_log_Pop_2000, data = cs16),
  "CS_WindMWhpc: EliteGW_Near15 + logPop2000" = lm(log1p_Wind_MWh_pc ~ z_log1p_Wind_GW_Elite_Near15 + z_log_Pop_2000, data = cs16),
  "CS_WindMWhpc: EliteGW_all + Near15 + Pop"  = lm(log1p_Wind_MWh_pc ~ z_log1p_Wind_GW_EliteCF + z_log1p_Wind_GW_Elite_Near15 + z_log_Pop_2000, data = cs16)
)

cs_decomp_tbl <- imap_dfr(cs_models, function(m, nm) {
  s <- summary(m)
  cf <- as.data.frame(s$coefficients) %>% rownames_to_column("term") %>% filter(term != "(Intercept)")
  tibble(model = nm, r2 = s$r.squared, adj_r2 = s$adj.r.squared, aic = AIC(m),
         term = cf$term, est = cf$Estimate, se = cf$`Std. Error`, t_stat = cf$`t value`, p_val = cf$`Pr(>|t|)`)
})
print(cs_decomp_tbl, n = 40, width = 160)
write_csv(cs_decomp_tbl, file.path(out_dir, "hunt14_verify_nrel_cs_decomp.csv"))

# 4B. Panel & 72-Border-Pair Stress Tests + Pre-2004 Placebo + Policy Interaction Stress Tests!
p_d <- df %>%
  inner_join(nrel_d, by = "State") %>%
  mutate(
    Post2008 = as.integer(Year >= 2008),
    Placebo_02_04 = as.integer(Year >= 2002 & Year <= 2004),
    log1p_Wind_MWh_pc = log1p(Gen_Wind_MWh_pc),
    climate_irt_lead1 = lead(climate_irt, 1), # fix by state below
    RPS_bin = as.integer(!is.na(RPS_binding) & RPS_binding > 0)
  ) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    climate_irt_lead1 = lead(climate_irt, 1),
    climate_irt_lead2 = lead(climate_irt, 2)
  ) %>%
  ungroup()

bp_d <- bind_rows(borders %>% transmute(PairID, State = State1), borders %>% transmute(PairID, State = State2)) %>%
  inner_join(p_d, by = "State", relationship = "many-to-many")

# Check BorderPairs (72 pairs): Across shared state borders, does EliteGW_Near15 x Post2008 crush MeanCF x Post2008?
m_d_bp1 <- feols(Gen_Wind_Share ~ z_Wind_CF_Mean:Post2008 + z_log1p_Wind_GW_Elite_Near15:Post2008 + z_log_Pop_2000:Post2008 | State + PairID^Year,
                 data = bp_d, vcov = ~State + PairID)
m_d_bp2 <- feols(log1p_Wind_MWh_pc ~ z_Wind_CF_Mean:Post2008 + z_log1p_Wind_GW_Elite_Near15:Post2008 + z_log_Pop_2000:Post2008 | State + PairID^Year,
                 data = bp_d, vcov = ~State + PairID)
m_d_ry1 <- feols(Gen_Wind_Share ~ z_Wind_CF_Mean:Post2008 + z_log1p_Wind_GW_Elite_Near15:Post2008 + z_log_Pop_2000:Post2008 | State + CensusRegion^Year,
                 data = p_d, vcov = ~State)
m_d_ry2 <- feols(log1p_Wind_MWh_pc ~ z_Wind_CF_Mean:Post2008 + z_log1p_Wind_GW_Elite_Near15:Post2008 + z_log_Pop_2000:Post2008 | State + CensusRegion^Year,
                 data = p_d, vcov = ~State)
# Placebo pre-period (1998-2004 ONLY: Placebo_02_04)
m_d_pl  <- feols(Gen_Wind_Share ~ z_Wind_CF_Mean:Placebo_02_04 + z_log1p_Wind_GW_Elite_Near15:Placebo_02_04 + z_log_Pop_2000:Placebo_02_04 | State + CensusRegion^Year,
                 data = p_d %>% filter(Year <= 2004), vcov = ~State)

# Policy x NREL Geometry Interaction Stress Test (State+RegYr, StateTrends, BorderPairs72, Lead1 Placebo!)
m_int_ry <- feols(Gen_Wind_Share ~ climate_irt_lag1 * z_log1p_Wind_GW_Elite_Near15 + climate_irt_lag1:z_Wind_CF_Mean + climate_irt_lag1:z_log_Pop_2000 | State + CensusRegion^Year,
                  data = p_d, vcov = ~State)
m_int_st <- feols(Gen_Wind_Share ~ climate_irt_lag1 * z_log1p_Wind_GW_Elite_Near15 + climate_irt_lag1:z_Wind_CF_Mean + climate_irt_lag1:z_log_Pop_2000 | State[Year_num] + Year,
                  data = p_d, vcov = ~State)
m_int_bp <- feols(Gen_Wind_Share ~ climate_irt_lag1 * z_log1p_Wind_GW_Elite_Near15 + climate_irt_lag1:z_Wind_CF_Mean + climate_irt_lag1:z_log_Pop_2000 | State + PairID^Year,
                  data = bp_d, vcov = ~State + PairID)
m_int_pl <- feols(Gen_Wind_Share ~ climate_irt_lag1 * z_log1p_Wind_GW_Elite_Near15 + climate_irt_lead1 * z_log1p_Wind_GW_Elite_Near15 + climate_irt_lag1:z_Wind_CF_Mean | State + CensusRegion^Year,
                  data = p_d, vcov = ~State)

cat("\n--- 4B. Panel & 72 Border Pairs: EliteGW_Near15 vs MeanCF vs Pop_2000 ---\n")
etable(m_d_ry1, m_d_bp1, m_d_ry2, m_d_bp2, m_d_pl)

cat("\n--- 4C. Policy (IRT) x EliteGW_Near15 Interaction Stress Tests ---\n")
etable(m_int_ry, m_int_st, m_int_bp, m_int_pl)

# 4D. Full 39-state LOSO for EliteGW_Near15 (Cross-section, Panel RegYr, BorderPairs72, Policy Interaction)
loso_d <- map_dfr(nrel_d$State, function(st) {
  m_cs <- lm(Gen_Wind_Share ~ z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean + z_log_Pop_2000, data = cs16 %>% filter(State != st))
  m_ry <- feols(Gen_Wind_Share ~ z_Wind_CF_Mean:Post2008 + z_log1p_Wind_GW_Elite_Near15:Post2008 + z_log_Pop_2000:Post2008 | State + CensusRegion^Year,
                data = p_d %>% filter(State != st), vcov = ~State)
  m_bp <- feols(Gen_Wind_Share ~ z_Wind_CF_Mean:Post2008 + z_log1p_Wind_GW_Elite_Near15:Post2008 + z_log_Pop_2000:Post2008 | State + PairID^Year,
                data = bp_d %>% filter(State != st), vcov = ~State + PairID)
  m_in <- feols(Gen_Wind_Share ~ climate_irt_lag1 * z_log1p_Wind_GW_Elite_Near15 + climate_irt_lag1:z_Wind_CF_Mean + climate_irt_lag1:z_log_Pop_2000 | State + CensusRegion^Year,
                data = p_d %>% filter(State != st), vcov = ~State)

  bind_rows(
    tibble(spec = "CS_EliteNear15_ctrlMeanPop", dropped = st,
           est = summary(m_cs)$coefficients["z_log1p_Wind_GW_Elite_Near15", 1],
           t_stat = summary(m_cs)$coefficients["z_log1p_Wind_GW_Elite_Near15", 3],
           p_val = summary(m_cs)$coefficients["z_log1p_Wind_GW_Elite_Near15", 4]),
    tibble(spec = "RegYr_EliteNear15xPost08", dropped = st,
           est = coeftable(m_ry)["Post2008:z_log1p_Wind_GW_Elite_Near15", 1],
           t_stat = coeftable(m_ry)["Post2008:z_log1p_Wind_GW_Elite_Near15", 3],
           p_val = coeftable(m_ry)["Post2008:z_log1p_Wind_GW_Elite_Near15", 4]),
    tibble(spec = "Border72_EliteNear15xPost08", dropped = st,
           est = coeftable(m_bp)["Post2008:z_log1p_Wind_GW_Elite_Near15", 1],
           t_stat = coeftable(m_bp)["Post2008:z_log1p_Wind_GW_Elite_Near15", 3],
           p_val = coeftable(m_bp)["Post2008:z_log1p_Wind_GW_Elite_Near15", 4]),
    tibble(spec = "RegYr_IRTxEliteNear15", dropped = st,
           est = coeftable(m_in)["climate_irt_lag1:z_log1p_Wind_GW_Elite_Near15", 1],
           t_stat = coeftable(m_in)["climate_irt_lag1:z_log1p_Wind_GW_Elite_Near15", 3],
           p_val = coeftable(m_in)["climate_irt_lag1:z_log1p_Wind_GW_Elite_Near15", 4])
  )
})

loso_d_summ <- loso_d %>%
  group_by(spec) %>%
  summarise(min_est = min(est), max_est = max(est), min_t = min(t_stat), max_t = max(t_stat),
            max_p = max(p_val), worst_drop = dropped[which.max(p_val)], n_p05 = sum(p_val < 0.05), n_tot = n(), .groups = "drop")
cat("\n--- 4D. NREL GEOMETRY 39-STATE LOSO SUMMARY ---\n")
print(loso_d_summ, width = 160)
write_csv(loso_d_summ, file.path(out_dir, "hunt14_verify_nrel_loso.csv"))

# ==============================================================================
# VERIFY 5: ANGLE C — B&W EXACT 100-DRAW MOC BOOTSTRAP & 72-BORDER-PAIR LOO CHECK
# Check key sensitive policies: BASELINE_FULL vs drop climate_action_plan_21, x_RPS_targets_bindingonly,
# w4_environment_state_rps_21, x_eers, netmeter_yearadopted_21, pace_21, z_gasoline_tax
# ==============================================================================
cat("\n=== VERIFY 5: ANGLE C EXACT MOC (100 POSTERIOR DRAWS) & BORDER-PAIR LOO CHECK ===\n")
key_loo <- c(
  "BASELINE_FULL" = file.path(raw_dir, "replication/policy_index_outputs/state_climate_policy_liberalism_posterior_sample.RDS"),
  "drop_climate_action_plan_21" = file.path(raw_dir, "replication/robustness_checks/state_climate_policy_liberalism_posterior_sample_drop_climate_action_plan_21.RDS"),
  "drop_x_RPS_targets_bindingonly" = file.path(raw_dir, "replication/robustness_checks/state_climate_policy_liberalism_posterior_sample_drop_x_RPS_targets_bindingonly.RDS"),
  "drop_w4_environment_state_rps_21" = file.path(raw_dir, "replication/robustness_checks/state_climate_policy_liberalism_posterior_sample_drop_w4_environment_state_rps_21.RDS"),
  "drop_x_eers" = file.path(raw_dir, "replication/robustness_checks/state_climate_policy_liberalism_posterior_sample_drop_x_eers.RDS"),
  "drop_netmeter_yearadopted_21" = file.path(raw_dir, "replication/robustness_checks/state_climate_policy_liberalism_posterior_sample_drop_netmeter_yearadopted_21.RDS"),
  "drop_pace_21" = file.path(raw_dir, "replication/robustness_checks/state_climate_policy_liberalism_posterior_sample_drop_pace_21.RDS"),
  "drop_z_gasoline_tax" = file.path(raw_dir, "replication/robustness_checks/state_climate_policy_liberalism_posterior_sample_drop_z_gasoline_tax.RDS")
)

p_c <- panel %>%
  mutate(log_Elec_CO2_pc = log(Elec_CO2_pc), log_Total_CO2_pc = log(EmissionsPerCapita_tCO2),
         log_Gen_Coal_eps = log(Gen_Coal_MWh + 1e-9)) %>%
  filter(Year >= 2000, Year <= 2016)

moc_rows <- list()
for (nm in names(key_loo)) {
  post <- readRDS(key_loo[[nm]]) %>% filter(abb %in% disc_states, year <= 2016)
  iters <- sort(unique(post$.iteration))
  # Deterministic 100 draws (sampled with fixed seed)
  set.seed(1234)
  draw_ids <- sample(iters, 100, replace = FALSE)

  # Also compute posterior mean for BorderPairs72
  p_mean <- post %>%
    group_by(State = abb, Year = as.integer(year)) %>%
    summarise(irt = mean(value), .groups = "drop") %>%
    arrange(State, Year) %>% group_by(State) %>% mutate(irt_lag1 = lag(irt, 1)) %>% ungroup()
  d_bp <- bind_rows(borders %>% transmute(PairID, State = State1), borders %>% transmute(PairID, State = State2)) %>%
    inner_join(p_c %>% inner_join(p_mean, by = c("State", "Year")), by = "State", relationship = "many-to-many") %>%
    mutate(z_irt_lag1 = as.numeric(scale(irt_lag1)))

  for (dv in c("log_Elec_CO2_pc", "log_Total_CO2_pc", "log_Gen_Coal_eps")) {
    mbp <- feols(as.formula(paste0(dv, " ~ z_irt_lag1 | State + PairID^Year")), data = d_bp, vcov = ~State + PairID)
    ctbp <- coeftable(mbp)
    moc_rows[[length(moc_rows)+1]] <- tibble(
      model = nm, dv = dv, method = "BorderPairs72_PostMean",
      est = ctbp[1, 1], se = ctbp[1, 2], t_stat = ctbp[1, 3], p_val = ctbp[1, 4]
    )
  }

  # 100-draw MOC bootstrap (exact B&W procedure in 3climatepolicy_analysis.R!)
  draws_out <- map_dfr(draw_ids, function(it) {
    pit <- post %>% filter(.iteration == it) %>%
      transmute(State = abb, Year = as.integer(year), irt = value) %>%
      arrange(State, Year) %>% group_by(State) %>% mutate(irt_lag1 = lag(irt, 1)) %>% ungroup()
    dit <- p_c %>% inner_join(pit, by = c("State", "Year")) %>% mutate(z_irt_lag1 = as.numeric(scale(irt_lag1)))
    m_all <- feols(c(log_Elec_CO2_pc, log_Total_CO2_pc, log_Gen_Coal_eps) ~ z_irt_lag1 | State + CensusRegion^Year,
                   data = dit, vcov = ~State)
    ct <- as.data.frame(coeftable(m_all))
    tibble(dv = ct$lhs, b_draw = rnorm(nrow(ct), mean = ct$Estimate, sd = ct$`Std. Error`))
  })

  moc_sum <- draws_out %>%
    group_by(dv) %>%
    summarise(est = mean(b_draw), se = sd(b_draw), t_stat = est / se,
              p_val = 2 * pnorm(-abs(t_stat)), .groups = "drop") %>%
    mutate(model = nm, method = "BW_MOC_100draws_RegYr")
  moc_rows[[length(moc_rows)+1]] <- moc_sum
}

moc_tbl <- bind_rows(moc_rows) %>% select(method, dv, model, est, se, t_stat, p_val) %>% arrange(method, dv, est)
print(moc_tbl, n = 50, width = 140)
write_csv(moc_tbl, file.path(out_dir, "hunt14_verify_angleC_moc_border.csv"))
