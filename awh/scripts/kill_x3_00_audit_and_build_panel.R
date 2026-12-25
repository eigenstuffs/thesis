# ==============================================================================
# Kill-Tester X3: Step 0 — Full 50-State (1993-2020) Missingness Audit & Panel Build
# Unlocks Discovery (40), Holdout A (10), Holdout B (2017-2020), Full 49 Bicameral,
# and All 107 Border Pairs (72 Discovery, 35 Holdout-A, 101 Bicameral)
# Enforces strict BothChambers to avoid KY 2009-2016 and HI 2017-2018 bugs!
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(haven)
  library(tibble)
})

work_dir  <- getwd()
cache_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
out_dir   <- file.path(work_dir, "awh/outputs")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Load Holdout Split
split_df <- read_csv(file.path(work_dir, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
stopifnot(nrow(split_df) == 50)
holdout_a_states <- split_df %>% filter(holdout_state == TRUE) %>% pull(State) %>% sort()
disc_states      <- split_df %>% filter(holdout_state == FALSE) %>% pull(State) %>% sort()
cat("Holdout A states (n =", length(holdout_a_states), "):", paste(holdout_a_states, collapse = ", "), "\n")
cat("Discovery states (n =", length(disc_states), "):", paste(disc_states, collapse = ", "), "\n")

# 2. Load raw datasets WITHOUT Discovery lock
sm_raw <- read_dta(file.path(cache_dir, "repo_data/data/raw_shormccarty.dta")) %>%
  rename(State = st, Year = year) %>%
  mutate(State = as.character(State), Year = as.integer(Year)) %>%
  select(-any_of(c("alpha", "fips", "icpsr")))

pol_raw <- read_csv(file.path(cache_dir, "repo_data/replication/policies_updated.csv"), show_col_types = FALSE) %>%
  rename(State = abb, Year = year) %>%
  select(-any_of("...1")) %>%
  mutate(State = as.character(State), Year = as.integer(Year))

cw_raw <- read_dta(file.path(cache_dir, "repo_data/replication/validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta"))
st_cw <- intersect(names(cw_raw), c("abb", "st", "state", "State", "stpo"))[1]
yr_cw <- intersect(names(cw_raw), c("year", "Year"))[1]
cw_raw <- cw_raw %>%
  rename(State = all_of(st_cw), Year = all_of(yr_cw)) %>%
  mutate(State = as.character(State), Year = as.integer(Year))

mp_raw <- readRDS(file.path(cache_dir, "master_panel_v2.rds")) %>%
  mutate(State = as.character(State), Year = as.integer(Year))

cat("\n=== RAW DATASET YEAR RANGES ===\n")
cat("raw_shormccarty: ", min(sm_raw$Year), "-", max(sm_raw$Year), "| rows:", nrow(sm_raw), "| states:", n_distinct(sm_raw$State), "\n")
cat("policies_updated:", min(pol_raw$Year), "-", max(pol_raw$Year), "| rows:", nrow(pol_raw), "| states:", n_distinct(pol_raw$State), "\n")
cat("Caughey-Warshaw: ", min(cw_raw$Year), "-", max(cw_raw$Year), "| rows:", nrow(cw_raw), "| states:", n_distinct(cw_raw$State), "\n")
cat("master_panel_v2: ", min(mp_raw$Year), "-", max(mp_raw$Year), "| rows:", nrow(mp_raw), "| states:", n_distinct(mp_raw$State), "\n")

# Check Shor-McCarty columns (including error columns!)
cat("\nShor-McCarty columns:\n", paste(names(sm_raw), collapse = ", "), "\n")

# 3. Audit Shor-McCarty missingness & anomalies in 1993-2020 (especially Holdout A & Holdout B!)
sm_93_20 <- sm_raw %>%
  filter(Year >= 1993, Year <= 2020) %>%
  left_join(split_df, by = "State")

cat("\n=== SHOR-MCCARTY COVERAGE BY YEAR (1993-2020, All 50 States) ===\n")
sm_by_yr <- sm_93_20 %>%
  group_by(Year) %>%
  summarise(
    n_rows = n(),
    ok_hou_ch = sum(!is.na(hou_chamber)),
    ok_sen_ch = sum(!is.na(sen_chamber)),
    ok_hou_mj = sum(!is.na(hou_majority)),
    ok_sen_mj = sum(!is.na(sen_majority)),
    ok_h_diff = sum(!is.na(h_diffs)),
    ok_s_diff = sum(!is.na(s_diffs)),
    ok_strict_both = sum(!is.na(hou_chamber) & !is.na(sen_chamber) &
                         !is.na(hou_majority) & !is.na(sen_majority) &
                         !is.na(h_diffs) & !is.na(s_diffs)),
    ok_holdoutA = sum(holdout_state & !is.na(hou_chamber) & !is.na(sen_chamber) &
                      !is.na(hou_majority) & !is.na(sen_majority) &
                      !is.na(h_diffs) & !is.na(s_diffs)),
    .groups = "drop"
  )
print(sm_by_yr, n = 30, width = 160)

cat("\n=== EXACT MISSING / ANOMALOUS STATE-YEARS IN SHOR-MCCARTY (1996-2020, excl NE) ===\n")
sm_anomalies <- sm_93_20 %>%
  filter(Year >= 1996, State != "NE") %>%
  mutate(
    strict_ok = !is.na(hou_chamber) & !is.na(sen_chamber) &
                !is.na(hou_majority) & !is.na(sen_majority) &
                !is.na(h_diffs) & !is.na(s_diffs)
  ) %>%
  filter(!strict_ok) %>%
  select(State, holdout_state, Year, hou_chamber, sen_chamber, hou_majority, sen_majority, h_diffs, s_diffs) %>%
  arrange(State, Year)
print(sm_anomalies, n = 100, width = 150)
write_csv(sm_anomalies, file.path(out_dir, "kill_x3_00_shormccarty_anomalies_96_20.csv"))

# Also check if any state-years in 1996-2020 are COMPLETELY absent from sm_raw (missing rows, not just NAs)
full_grid_93_20 <- expand_grid(State = sort(unique(split_df$State)), Year = 1993L:2020L) %>%
  left_join(split_df, by = "State")

missing_sm_rows <- full_grid_93_20 %>%
  filter(Year >= 1996, State != "NE") %>%
  anti_join(sm_raw %>% select(State, Year), by = c("State", "Year"))
cat("\nState-years completely absent from raw_shormccarty (1996-2020, excl NE):", nrow(missing_sm_rows), "\n")
if (nrow(missing_sm_rows) > 0) print(missing_sm_rows, n = 60)

# 4. Audit Policy & Caughey-Warshaw & master_panel_v2 availability in 2017-2020 (Holdout B) & Holdout A
ord6 <- c("w_ghg_targets_21", "w_ee_21", "w4_environment_state_rps_21",
          "w_gg_rr_21", "w_mgpo_21", "w_complete_streets_21")
other_pol <- c("climate_action_plan_21", "fgd_21", "ghg_standards_21", "netmeter_yearadopted_21",
               "pace_21", "w_environment_solar_taxcredit_21", "w4_electric_decoupling_21",
               "w4_gas_decoupling_21", "x_rps_targets_bindingonly", "x_eers")

cat("\n=== POLICY & CW & MASTER_PANEL COVERAGE IN 2015-2020 ===\n")
cov_15_20 <- full_grid_93_20 %>%
  filter(Year >= 2015) %>%
  left_join(sm_raw %>% select(State, Year, hou_chamber, sen_chamber, h_diffs, s_diffs), by = c("State", "Year")) %>%
  left_join(pol_raw %>% select(State, Year, all_of(ord6), all_of(other_pol)), by = c("State", "Year")) %>%
  left_join(cw_raw %>% select(State, Year, policy_updated_economic, policy_updated_social, mass_econ_con_est, mass_cult_con_est), by = c("State", "Year")) %>%
  left_join(mp_raw %>% select(State, Year, climate_irt, RPS_binding, UnifiedRep, SplitLegislature), by = c("State", "Year")) %>%
  group_by(Year) %>%
  summarise(
    SM_strict = sum(!is.na(hou_chamber) & !is.na(sen_chamber) & !is.na(h_diffs) & !is.na(s_diffs)),
    ord6_ok   = sum(!is.na(w_ghg_targets_21) & !is.na(w_ee_21) & !is.na(w4_environment_state_rps_21) &
                    !is.na(w_gg_rr_21) & !is.na(w_mgpo_21) & !is.na(w_complete_streets_21)),
    rps_x_ok  = sum(!is.na(x_rps_targets_bindingonly)),
    irt_ok    = sum(!is.na(climate_irt)),
    cw_econ_p = sum(!is.na(policy_updated_economic)),
    cw_soc_p  = sum(!is.na(policy_updated_social)),
    cw_mass_e = sum(!is.na(mass_econ_con_est)),
    cw_mass_c = sum(!is.na(mass_cult_con_est)),
    mp_unifR  = sum(!is.na(UnifiedRep)),
    .groups = "drop"
  )
print(cov_15_20, n = 10, width = 160)

# Check if any ord6 items have NAs anywhere in 1993-2020
cat("\n=== ORD6 MISSINGNESS CHECK (1993-2020, All 50 states) ===\n")
pol_na <- full_grid_93_20 %>%
  left_join(pol_raw, by = c("State", "Year")) %>%
  summarise(across(all_of(c(ord6, other_pol)), ~sum(is.na(.))))
print(t(pol_na))

# Check values of ord6 in 1993-2020 (make sure no unexpected coding like 3 or -1)
cat("\n=== ORD6 VALUE TABLES (1993-2020, All 50 states) ===\n")
pol_93_20 <- pol_raw %>% filter(Year >= 1993, Year <= 2020)
for (v in ord6) {
  cat(v, ": "); print(table(pol_93_20[[v]], useNA = "ifany"))
}

# 5. Build Complete 50-State (1993-2020) Clean Panel
mp_extra <- mp_raw %>%
  select(State, Year,
         any_of(c("climate_irt", "climate_irt_se", "Pol_MandateCount", "Pol_IncentiveEffCount",
                  "Pol_CleanSum_Balanced", "Pol_CleanBinaryCount_Balanced", "RPS_binding", "EERS_target",
                  "RealGDPPerCapita_2012USD", "TotalCO2_SEDS_MMT", "EmissionsPerCapita_tCO2",
                  "GDP_MiningOilGas_Share", "Union_PubMinusPriv",
                  "UnifiedRep", "UnifiedDem", "SplitLegislature")))

# Check which columns overlap between cw_raw and pol_raw or mp_extra
cw_keep <- cw_raw %>%
  filter(Year >= 1993, Year <= 2020) %>%
  select(State, Year, any_of(c("policy_updated_economic", "policy_updated_social",
                               "policy_economic", "policy_social",
                               "mass_econ_con_est", "mass_cult_con_est",
                               "mass_econ_con_se", "mass_cult_con_se",
                               "dem_gov", "gov_party", "dem_house", "dem_senate")))

panel <- full_grid_93_20 %>%
  left_join(sm_raw %>% filter(Year >= 1993, Year <= 2020), by = c("State", "Year")) %>%
  left_join(pol_93_20, by = c("State", "Year")) %>%
  left_join(cw_keep, by = c("State", "Year")) %>%
  left_join(mp_extra, by = c("State", "Year"))

# Construct variables with STRICT BothChambers!
# Note: Require !is.na(hou_chamber) & !is.na(sen_chamber) & !is.na(hou_majority) & !is.na(sen_majority) & !is.na(h_diffs) & !is.na(s_diffs)
panel <- panel %>%
  mutate(
    # Sample flags
    is_HoldoutA  = holdout_state,
    is_Discovery = !holdout_state,
    is_HoldoutB  = (Year >= 2017 & Year <= 2020),
    is_DiscPeriod = (Year >= 1993 & Year <= 2016),
    is_Bicameral = (State != "NE"),

    # STRICT BothChambers guard (blocks KY 2009-2016 missing Senate AND HI 2017-2018 25-0 Senate!)
    BothChambers = !is.na(hou_chamber) & !is.na(sen_chamber) &
                   !is.na(hou_majority) & !is.na(sen_majority) &
                   !is.na(h_diffs) & !is.na(s_diffs),

    ChamberMedian  = ifelse(BothChambers, (hou_chamber + sen_chamber) / 2, NA_real_),
    MajorityMedian = ifelse(BothChambers, (hou_majority + sen_majority) / 2, NA_real_),
    MinorityMedian = ifelse(BothChambers, (hou_minority + sen_minority) / 2, NA_real_),
    CartelWedge    = MajorityMedian - ChamberMedian,
    HouseWedge     = ifelse(BothChambers, hou_majority - hou_chamber, NA_real_),
    SenateWedge    = ifelse(BothChambers, sen_majority - sen_chamber, NA_real_),

    PartyDiffs     = ifelse(BothChambers, (h_diffs + s_diffs) / 2, NA_real_),
    PartyDistance  = ifelse(BothChambers, (h_distance + s_distance) / 2, NA_real_),
    DemMedian      = ifelse(BothChambers, (hou_dem + sen_dem) / 2, NA_real_),
    RepMedian      = ifelse(BothChambers, (hou_rep + sen_rep) / 2, NA_real_),

    # Shor-McCarty Measurement Errors (if present)
    ChambErr_var   = ifelse(BothChambers, (hou_chamber_error^2 + sen_chamber_error^2) / 4, NA_real_),
    MajErr_var     = ifelse(BothChambers, (hou_majority_error^2 + sen_majority_error^2) / 4, NA_real_),
    ChambErr       = sqrt(ChambErr_var),
    MajErr         = sqrt(MajErr_var),
    InvVarWt_Chamb = ifelse(!is.na(ChambErr_var) & ChambErr_var > 0, 1 / ChambErr_var, NA_real_),
    InvVarWt_Both  = ifelse(!is.na(ChambErr_var) & !is.na(MajErr_var) & (ChambErr_var + MajErr_var) > 0,
                            1 / (ChambErr_var + MajErr_var), NA_real_),

    # Party Control from Shor-McCarty (strictly gated on BothChambers)
    HouseRepMaj  = ifelse(BothChambers & !is.na(hou_rep) & !is.na(hou_dem),
                          as.integer(abs(hou_majority - hou_rep) < abs(hou_majority - hou_dem)), NA_integer_),
    SenateRepMaj = ifelse(BothChambers & !is.na(sen_rep) & !is.na(sen_dem),
                          as.integer(abs(sen_majority - sen_rep) < abs(sen_majority - sen_dem)), NA_integer_),
    HouseTie     = ifelse(BothChambers & !is.na(hou_rep) & !is.na(hou_dem),
                          as.integer(abs(abs(hou_majority - hou_rep) - abs(hou_majority - hou_dem)) < 1e-6), NA_integer_),
    SenateTie    = ifelse(BothChambers & !is.na(sen_rep) & !is.na(sen_dem),
                          as.integer(abs(abs(sen_majority - sen_rep) - abs(sen_majority - sen_dem)) < 1e-6), NA_integer_),

    UnifiedRep_SM  = ifelse(BothChambers, as.integer(HouseRepMaj == 1 & SenateRepMaj == 1), NA_integer_),
    UnifiedDem_SM  = ifelse(BothChambers, as.integer(HouseRepMaj == 0 & SenateRepMaj == 0), NA_integer_),
    SplitLeg_SM    = ifelse(BothChambers, as.integer(HouseRepMaj != SenateRepMaj), NA_integer_),

    # Cubic ChamberMedian terms
    Chamb2 = ChamberMedian^2,
    Chamb3 = ChamberMedian^3,

    # Mass opinion (liberalism = -conservatism; also keep raw conservatism)
    MassEconLib = -mass_econ_con_est,
    MassCultLib = -mass_cult_con_est,

    # ==========================================================================
    # TARGET 1 OUTCOMES: 6 Ordinal Climate Policies (Voluntary/Exec vs Statutory)
    # ==========================================================================
    VolExec_6 = as.integer(w_ghg_targets_21 == 1) +
                as.integer(w_ee_21 == 1) +
                as.integer(w4_environment_state_rps_21 == 1) +
                as.integer(w_gg_rr_21 == 1) +
                as.integer(w_mgpo_21 == 1) +
                as.integer(w_complete_streets_21 == 1),

    VolExec_7_withCAP = VolExec_6 + as.integer(climate_action_plan_21 == 1),

    Statutory_6 = as.integer(w_ghg_targets_21 >= 2) +
                  as.integer(w_ee_21 >= 2) +
                  as.integer(w4_environment_state_rps_21 >= 2) +
                  as.integer(w_gg_rr_21 >= 2) +
                  as.integer(w_mgpo_21 >= 2) +
                  as.integer(w_complete_streets_21 >= 2),

    AnyOf6         = VolExec_6 + Statutory_6,
    VolExec_Share6 = ifelse(AnyOf6 > 0, VolExec_6 / AnyOf6, NA_real_),
    VolExec_Diff6  = VolExec_6 - Statutory_6,

    # 5-item balanced index through 2020 (excludes w_gg_rr_21 which ends in 2018)
    VolExec_5 = as.integer(w_ghg_targets_21 == 1) +
                as.integer(w_ee_21 == 1) +
                as.integer(w4_environment_state_rps_21 == 1) +
                as.integer(w_mgpo_21 == 1) +
                as.integer(w_complete_streets_21 == 1),
    Statutory_5 = as.integer(w_ghg_targets_21 >= 2) +
                  as.integer(w_ee_21 >= 2) +
                  as.integer(w4_environment_state_rps_21 >= 2) +
                  as.integer(w_mgpo_21 >= 2) +
                  as.integer(w_complete_streets_21 >= 2),
    VolExec_Diff5 = VolExec_5 - Statutory_5,

    # Balanced 14-item climate sum (identical to Hunter 11, through 2018) and 13-item (through 2020)
    ClimSum_14 = as.integer(climate_action_plan_21 == 1) +
                 as.integer(fgd_21 == 1) +
                 as.integer(ghg_standards_21 == 1) +
                 as.integer(netmeter_yearadopted_21 == 1) +
                 as.integer(pace_21 == 1) +
                 w_complete_streets_21 + w_ee_21 + w_environment_solar_taxcredit_21 +
                 w_gg_rr_21 + w_ghg_targets_21 + w_mgpo_21 +
                 w4_electric_decoupling_21 + w4_environment_state_rps_21 + w4_gas_decoupling_21,
    ClimSum_13 = as.integer(climate_action_plan_21 == 1) +
                 as.integer(fgd_21 == 1) +
                 as.integer(ghg_standards_21 == 1) +
                 as.integer(netmeter_yearadopted_21 == 1) +
                 as.integer(pace_21 == 1) +
                 w_complete_streets_21 + w_ee_21 + w_environment_solar_taxcredit_21 +
                 w_ghg_targets_21 + w_mgpo_21 +
                 w4_electric_decoupling_21 + w4_environment_state_rps_21 + w4_gas_decoupling_21,

    # Former Confederacy (11 states) & Census South (16 states)
    is_CensusSouth = (CensusRegion == "South"),
    is_Confederacy = State %in% c("AL", "AR", "FL", "GA", "LA", "MS", "NC", "SC", "TN", "TX", "VA")
  ) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    # First differences & lags/leads
    d_ChamberMedian  = ChamberMedian - lag(ChamberMedian),
    d_MajorityMedian = MajorityMedian - lag(MajorityMedian),
    d_hou_chamber    = hou_chamber - lag(hou_chamber),
    d_hou_majority   = hou_majority - lag(hou_majority),
    d_sen_chamber    = sen_chamber - lag(sen_chamber),
    d_sen_majority   = sen_majority - lag(sen_majority),

    ChamberMedian_lag1   = lag(ChamberMedian, 1),
    MajorityMedian_lag1  = lag(MajorityMedian, 1),
    ChamberMedian_lead1  = lead(ChamberMedian, 1),
    ChamberMedian_lead2  = lead(ChamberMedian, 2),
    MajorityMedian_lead1 = lead(MajorityMedian, 1),
    MajorityMedian_lead2 = lead(MajorityMedian, 2),

    UnifiedRep_SM_lag1   = lag(UnifiedRep_SM, 1),
    UnifiedDem_SM_lag1   = lag(UnifiedDem_SM, 1),
    SplitLeg_SM_lag1     = lag(SplitLeg_SM, 1),
    UnifiedRep_SM_lead1  = lead(UnifiedRep_SM, 1),
    UnifiedRep_SM_lead2  = lead(UnifiedRep_SM, 2),
    SplitLeg_SM_lead1    = lead(SplitLeg_SM, 1),
    SplitLeg_SM_lead2    = lead(SplitLeg_SM, 2),
    PartyDiffs_lead1     = lead(PartyDiffs, 1),
    PartyDiffs_lead2     = lead(PartyDiffs, 2),

    climate_irt_lag1     = lag(climate_irt, 1),
    AnyOf6_lag1          = lag(AnyOf6, 1),

    # Forward 2-yr (t-1 to t+1) and 3-yr (t-1 to t+2) policy changes for Narrow-Flip natural experiment
    d2_irt   = lead(climate_irt, 1) - lag(climate_irt, 1),
    d3_irt   = lead(climate_irt, 2) - lag(climate_irt, 1),
    d2_stat6 = lead(Statutory_6, 1) - lag(Statutory_6, 1),
    d3_stat6 = lead(Statutory_6, 2) - lag(Statutory_6, 1),
    d2_stat5 = lead(Statutory_5, 1) - lag(Statutory_5, 1),
    d3_stat5 = lead(Statutory_5, 2) - lag(Statutory_5, 1),
    d2_rps   = lead(x_rps_targets_bindingonly, 1) - lag(x_rps_targets_bindingonly, 1),
    d3_rps   = lead(x_rps_targets_bindingonly, 2) - lag(x_rps_targets_bindingonly, 1),
    d2_csum  = lead(ClimSum_14, 1) - lag(ClimSum_14, 1),
    d3_csum  = lead(ClimSum_14, 2) - lag(ClimSum_14, 1),
    d2_csum13 = lead(ClimSum_13, 1) - lag(ClimSum_13, 1),
    d3_csum13 = lead(ClimSum_13, 2) - lag(ClimSum_13, 1),
    d2_econ  = lead(policy_updated_economic, 1) - lag(policy_updated_economic, 1),
    d3_econ  = lead(policy_updated_economic, 2) - lag(policy_updated_economic, 1),
    d2_soc   = lead(policy_updated_social, 1) - lag(policy_updated_social, 1),
    d3_soc   = lead(policy_updated_social, 2) - lag(policy_updated_social, 1),

    # Narrow vs Broad flips (exact Hunter 11 definition)
    SignedFlip_Narrow = ifelse(!is.na(d_MajorityMedian) & !is.na(d_ChamberMedian) &
                               abs(d_MajorityMedian) > 0.5 & abs(d_ChamberMedian) < 0.30,
                               sign(d_MajorityMedian), 0L),
    SignedFlip_Broad  = ifelse(!is.na(d_MajorityMedian) & !is.na(d_ChamberMedian) &
                               abs(d_MajorityMedian) > 0.5 & abs(d_ChamberMedian) >= 0.30,
                               sign(d_MajorityMedian), 0L)
  ) %>%
  ungroup()

# Verify SM party control vs master_panel_v2 across ALL 49 states & years where both exist
chk_ctrl <- panel %>% filter(BothChambers, !is.na(UnifiedRep))
cat("\n=== SM vs master_panel_v2 PARTY CONTROL AGREEMENT (All 49 states) ===\n")
cat("  N overlap:", nrow(chk_ctrl), "| Years:", min(chk_ctrl$Year), "-", max(chk_ctrl$Year), "\n")
cat("  UnifiedRep match:", round(mean(chk_ctrl$UnifiedRep_SM == chk_ctrl$UnifiedRep), 4), "\n")
cat("  UnifiedDem match:", round(mean(chk_ctrl$UnifiedDem_SM == chk_ctrl$UnifiedDem), 4), "\n")
cat("  SplitLeg match:  ", round(mean(chk_ctrl$SplitLeg_SM == chk_ctrl$SplitLegislature), 4), "\n")
# Print any mismatches (ties?)
mism <- chk_ctrl %>% filter(UnifiedRep_SM != UnifiedRep | SplitLeg_SM != SplitLegislature) %>%
  select(State, Year, holdout_state, HouseTie, SenateTie, UnifiedRep_SM, UnifiedRep, SplitLeg_SM, SplitLegislature)
cat("  Mismatches count:", nrow(mism), "\n")
if (nrow(mism) > 0) print(mism, n = 30)

# Identify 2011 REDMAP takeover states (UnifiedRep_SM == 1 in 2011 & UnifiedRep_SM == 0 in 2010)
redmap_2011 <- panel %>%
  filter(Year %in% c(2010, 2011), BothChambers) %>%
  select(State, Year, UnifiedRep_SM, holdout_state) %>%
  pivot_wider(names_from = Year, values_from = UnifiedRep_SM, names_prefix = "y") %>%
  filter(y2010 == 0 & y2011 == 1)
cat("\n=== 2011 REDMAP TAKEOVER STATES (n =", nrow(redmap_2011), ") ===\n")
print(redmap_2011, n = 20)

panel <- panel %>%
  mutate(is_REDMAP2011 = State %in% redmap_2011$State)

# 6. Audit Border Pairs
borders_all <- read_csv(file.path(cache_dir, "state_borders.csv"), show_col_types = FALSE)
borders_audit <- borders_all %>%
  mutate(
    s1_ho = State1 %in% holdout_a_states,
    s2_ho = State2 %in% holdout_a_states,
    has_NE = (State1 == "NE" | State2 == "NE"),
    pair_group = case_when(
      !s1_ho & !s2_ho ~ "Discovery_Only",
      s1_ho | s2_ho   ~ "HoldoutA_Involved"
    )
  )
cat("\n=== BORDER PAIRS AUDIT ===\n")
print(table(borders_audit$pair_group, borders_audit$has_NE, dnn = c("Group", "Has_NE")))
cat("Total pairs:", nrow(borders_audit),
    "| Bicameral (no NE):", sum(!borders_audit$has_NE),
    "| Discovery pairs (all):", sum(borders_audit$pair_group == "Discovery_Only"),
    "| Discovery bicameral:", sum(borders_audit$pair_group == "Discovery_Only" & !borders_audit$has_NE),
    "| HoldoutA-involved pairs:", sum(borders_audit$pair_group == "HoldoutA_Involved"), "\n")
write_csv(borders_audit, file.path(out_dir, "kill_x3_00_border_pairs_audit.csv"))

# 7. Descriptives by Sample Split (Discovery 39 93-16, Holdout A 10 93-20, Holdout B 17-20, Full 49 93-20)
splits <- list(
  Disc39_93_16     = panel %>% filter(is_Discovery, is_Bicameral, Year <= 2016, BothChambers),
  HoldoutA10_93_16 = panel %>% filter(is_HoldoutA,  is_Bicameral, Year <= 2016, BothChambers),
  HoldoutA10_93_20 = panel %>% filter(is_HoldoutA,  is_Bicameral, Year <= 2020, BothChambers),
  HoldoutB_17_20   = panel %>% filter(is_Bicameral, Year >= 2017, Year <= 2020, BothChambers),
  Full49_93_20     = panel %>% filter(is_Bicameral, Year <= 2020, BothChambers)
)

key_vars <- c("ChamberMedian", "MajorityMedian", "CartelWedge", "PartyDiffs",
              "UnifiedRep_SM", "SplitLeg_SM", "UnifiedDem_SM",
              "VolExec_6", "Statutory_6", "VolExec_Diff6", "ClimSum_14",
              "climate_irt", "x_rps_targets_bindingonly",
              "policy_updated_economic", "policy_updated_social",
              "mass_cult_con_est", "mass_econ_con_est",
              "ChambErr", "MajErr")

desc_tbl <- bind_rows(lapply(names(splits), function(sp_name) {
  d <- splits[[sp_name]]
  bind_rows(lapply(key_vars, function(v) {
    tmp <- d %>% select(State, Year, val = all_of(v)) %>% filter(!is.na(val))
    if (nrow(tmp) == 0) {
      return(tibble(split = sp_name, var = v, n = 0L, n_states = 0L, min_yr = NA_integer_, max_yr = NA_integer_,
                    mean = NA_real_, sd = NA_real_, p50 = NA_real_, min = NA_real_, max = NA_real_))
    }
    tibble(
      split = sp_name, var = v, n = nrow(tmp), n_states = n_distinct(tmp$State),
      min_yr = min(tmp$Year), max_yr = max(tmp$Year),
      mean = mean(tmp$val), sd = sd(tmp$val), p50 = median(tmp$val),
      min = min(tmp$val), max = max(tmp$val)
    )
  }))
}))
write_csv(desc_tbl, file.path(out_dir, "kill_x3_00_descriptives_by_split.csv"))

cat("\n=== KEY SAMPLE SIZES & MEANS BY SPLIT (Strict BothChambers) ===\n")
desc_tbl %>%
  filter(var %in% c("ChamberMedian", "MajorityMedian", "UnifiedRep_SM", "SplitLeg_SM",
                    "VolExec_6", "Statutory_6", "climate_irt", "policy_updated_economic")) %>%
  select(split, var, n, n_states, min_yr, max_yr, mean, sd) %>%
  print(n = 60, width = 140)

saveRDS(panel, file.path(out_dir, "kill_x3_full_panel.rds"))
cat("\nSaved full audited 50-state (1993-2020) panel to awh/outputs/kill_x3_full_panel.rds\n")
