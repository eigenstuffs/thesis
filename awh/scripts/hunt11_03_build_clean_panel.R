# ==============================================================================
# Wave-3 Hunter 11: Step 3 — Build Clean Discovery-Locked Panel (1993-2016)
# STRICT DISCOVERY LOCK: 40 Discovery States ONLY, Year <= 2016 ONLY
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(haven)
  library(tibble)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir  <- file.path(base_dir, "awh/outputs")

# 1. Enforce Discovery Lock
split_df <- read_csv(file.path(base_dir, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
disc_states <- split_df %>% filter(holdout_state == FALSE) %>% pull(State)
stopifnot(length(disc_states) == 40)

# 2. Load Caughey-Warshaw (strictly filtered to 40 Discovery states, 1993-2016)
cw_raw <- read_dta(file.path(base_dir, "awh/data_cache/repo_data/replication/validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta"))
cat("Caughey-Warshaw cols:\n", paste(names(cw_raw), collapse=", "), "\n")
st_cw <- intersect(names(cw_raw), c("abb", "st", "state", "State", "stpo"))[1]
yr_cw <- intersect(names(cw_raw), c("year", "Year"))[1]
cat("CW state col:", st_cw, "| year col:", yr_cw, "\n")

cw_disc <- cw_raw %>%
  rename(State = all_of(st_cw), Year = all_of(yr_cw)) %>%
  mutate(State = as.character(State), Year = as.integer(Year)) %>%
  filter(State %in% disc_states, Year >= 1993, Year <= 2016)
cat("CW discovery (1993-2016) rows:", nrow(cw_disc), "| Years:", min(cw_disc$Year), "to", max(cw_disc$Year), "\n")
cat("CW non-NA counts (1993-2016):\n")
cw_non_na <- sapply(cw_disc, function(x) sum(!is.na(x)))
print(cw_non_na)

# 3. Load raw_shormccarty.dta (strictly filtered to 40 Discovery states, 1993-2016)
sm_disc <- read_dta(file.path(base_dir, "awh/data_cache/repo_data/data/raw_shormccarty.dta")) %>%
  rename(State = st, Year = year) %>%
  mutate(State = as.character(State), Year = as.integer(Year)) %>%
  filter(State %in% disc_states, Year >= 1993, Year <= 2016) %>%
  select(-alpha, -fips, -icpsr)

# Inspect exact missingness in sm_disc for 1996-2016
cat("\nMissing sen_chamber or hou_chamber (1996-2016, excl NE hou):\n")
sm_disc %>%
  filter(Year >= 1996) %>%
  filter(is.na(sen_chamber) | (State != "NE" & is.na(hou_chamber))) %>%
  select(State, Year, hou_chamber, sen_chamber) %>%
  print(n = 40)

# 4. Load policies_updated.csv (strictly filtered to 40 Discovery states, 1993-2016)
pol_disc <- read_csv(file.path(base_dir, "awh/data_cache/repo_data/replication/policies_updated.csv"), show_col_types = FALSE) %>%
  rename(State = abb, Year = year) %>%
  select(-any_of("...1")) %>%
  mutate(State = as.character(State), Year = as.integer(Year)) %>%
  filter(State %in% disc_states, Year >= 1993, Year <= 2016)

# 5. Load master_panel_v2.rds (strictly filtered to 40 Discovery states, 1998-2016)
mp_disc <- readRDS(file.path(base_dir, "awh/data_cache/master_panel_v2.rds")) %>%
  filter(State %in% disc_states, Year <= 2016)

# Check how master_panel_v2 defines LegControl, SplitLegislature, UnifiedRep, UnifiedDem, Pol_MandateCount, climate_irt
cat("\nCheck master_panel_v2 key variables summary:\n")
mp_disc %>%
  summarise(
    n = n(),
    min_yr = min(Year), max_yr = max(Year),
    climate_irt_ok = sum(!is.na(climate_irt)),
    pol_econ_ok = sum(!is.na(policy_updated_economic)),
    pol_soc_ok = sum(!is.na(policy_updated_social)),
    mass_econ_ok = sum(!is.na(mass_econ_con_est)),
    mass_cult_ok = sum(!is.na(mass_cult_con_est)),
    UnifiedRep_n = sum(UnifiedRep == 1, na.rm=TRUE),
    UnifiedDem_n = sum(UnifiedDem == 1, na.rm=TRUE),
    SplitLeg_n = sum(SplitLegislature == 1, na.rm=TRUE)
  ) %>% print()

# 6. Merge full 1993-2016 Discovery panel
# Base grid: 40 states x 24 years (1993-2016) = 960 rows
grid_df <- expand_grid(State = sort(disc_states), Year = 1993L:2016L) %>%
  left_join(split_df %>% select(State, CensusRegion), by = "State")

# Select non-overlapping columns from master_panel_v2 (climate_irt, economic/energy controls, etc.)
mp_extra <- mp_disc %>%
  select(State, Year, climate_irt, climate_irt_se, Pol_MandateCount, Pol_IncentiveEffCount,
         Pol_CleanSum_Balanced, Pol_CleanBinaryCount_Balanced, RPS_binding, EERS_target,
         RealGDPPerCapita_2012USD, TotalCO2_SEDS_MMT, EmissionsPerCapita_tCO2,
         GDP_MiningOilGas_Share, Union_PubMinusPriv)

panel <- grid_df %>%
  left_join(sm_disc, by = c("State", "Year")) %>%
  left_join(pol_disc, by = c("State", "Year")) %>%
  left_join(cw_disc, by = c("State", "Year")) %>%
  left_join(mp_extra, by = c("State", "Year"))

# 7. Construct Clean Legislative Institution Variables (GUARDING AGAINST SINGLE-CHAMBER NA ARTIFACTS!)
panel <- panel %>%
  mutate(
    # Strict two-chamber averages (NA if EITHER chamber is missing -> avoids KY 2009 / AK 2009 / NE artifacts!)
    BothChambers = !is.na(hou_chamber) & !is.na(sen_chamber) & !is.na(hou_majority) & !is.na(sen_majority),
    ChamberMedian  = ifelse(BothChambers, (hou_chamber + sen_chamber) / 2, NA_real_),
    MajorityMedian = ifelse(BothChambers, (hou_majority + sen_majority) / 2, NA_real_),
    MinorityMedian = ifelse(BothChambers, (hou_minority + sen_minority) / 2, NA_real_),
    # Also construct na.rm=TRUE version strictly for sensitivity check
    ChamberMedian_any  = rowMeans(cbind(hou_chamber, sen_chamber), na.rm = TRUE),
    MajorityMedian_any = rowMeans(cbind(hou_majority, sen_majority), na.rm = TRUE),

    # Cartel wedge: MajorityMedian - ChamberMedian (positive = Rep cartel pulls right of floor; negative = Dem cartel pulls left of floor)
    CartelWedge    = MajorityMedian - ChamberMedian,
    HouseWedge     = hou_majority - hou_chamber,
    SenateWedge    = sen_majority - sen_chamber,

    # Party distances & polarization (strict two-chamber)
    PartyDiffs     = ifelse(BothChambers, (h_diffs + s_diffs) / 2, NA_real_),
    PartyDistance  = ifelse(BothChambers, (h_distance + s_distance) / 2, NA_real_),
    DemMedian      = ifelse(BothChambers, (hou_dem + sen_dem) / 2, NA_real_),
    RepMedian      = ifelse(BothChambers, (hou_rep + sen_rep) / 2, NA_real_),

    # Intra-party SDs and Homogeneity (-SD)
    DemSD          = ifelse(BothChambers, (h_dem_sd + s_dem_sd) / 2, NA_real_),
    RepSD          = ifelse(BothChambers, (h_rep_sd + s_rep_sd) / 2, NA_real_),
    ChamberSD      = ifelse(BothChambers, (h_chamber_sd + s_chamber_sd) / 2, NA_real_),
    AvgPartySD     = ifelse(BothChambers, (DemSD + RepSD) / 2, NA_real_),

    # Party Control from Shor-McCarty (majority > chamber <=> majority == rep, verify!)
    # Exact rule: is hou_majority closer to hou_rep than hou_dem?
    HouseRepMaj = ifelse(!is.na(hou_majority) & !is.na(hou_rep) & !is.na(hou_dem),
                         as.integer(abs(hou_majority - hou_rep) < abs(hou_majority - hou_dem)), NA_integer_),
    SenateRepMaj = ifelse(!is.na(sen_majority) & !is.na(sen_rep) & !is.na(sen_dem),
                          as.integer(abs(sen_majority - sen_rep) < abs(sen_majority - sen_dem)), NA_integer_),
    # Exact tie check (when hou_majority == hou_chamber or halfway)
    HouseTie = ifelse(!is.na(hou_majority) & !is.na(hou_rep) & !is.na(hou_dem),
                      as.integer(abs(abs(hou_majority - hou_rep) - abs(hou_majority - hou_dem)) < 1e-6), NA_integer_),
    SenateTie = ifelse(!is.na(sen_majority) & !is.na(sen_rep) & !is.na(sen_dem),
                       as.integer(abs(abs(sen_majority - sen_rep) - abs(sen_majority - sen_dem)) < 1e-6), NA_integer_),

    UnifiedRep_SM  = ifelse(BothChambers, as.integer(HouseRepMaj == 1 & SenateRepMaj == 1), NA_integer_),
    UnifiedDem_SM  = ifelse(BothChambers, as.integer(HouseRepMaj == 0 & SenateRepMaj == 0), NA_integer_),
    SplitLeg_SM    = ifelse(BothChambers, as.integer(HouseRepMaj != SenateRepMaj), NA_integer_),

    # Majority Party's OWN intra-party SD (key for Aldrich-Rohde Conditional Party Government!)
    HouseMajSD  = ifelse(HouseRepMaj == 1, h_rep_sd, ifelse(HouseRepMaj == 0, h_dem_sd, NA_real_)),
    SenateMajSD = ifelse(SenateRepMaj == 1, s_rep_sd, ifelse(SenateRepMaj == 0, s_dem_sd, NA_real_)),
    MajPartySD  = ifelse(BothChambers, (HouseMajSD + SenateMajSD) / 2, NA_real_),
    MajHomog    = -MajPartySD,

    # Skewness: mean - median (positive = right tail / more extreme right wing; negative = left tail)
    HouseRepSkew = hou_rep_mean - hou_rep,
    HouseDemSkew = hou_dem_mean - hou_dem,
    SenateRepSkew = sen_rep_mean - sen_rep,
    SenateDemSkew = sen_dem_mean - sen_dem,
    RepSkew = ifelse(BothChambers, (HouseRepSkew + SenateRepSkew) / 2, NA_real_),
    DemSkew = ifelse(BothChambers, (HouseDemSkew + SenateDemSkew) / 2, NA_real_),

    # ==========================================================================
    # ANGLE B: Voluntary/Executive/Plan (level == 1) vs Binding Statutory (level >= 2)
    # ==========================================================================
    # Six core 0/1/2(+3) ordinal policies where 1 = voluntary/exec/plan and >=2 = statutory/mandatory:
    # 1. w_ghg_targets_21 (0=none, 1=exec order, 2=statutory/PUC)
    # 2. w_ee_21 (0=none, 1=voluntary, 2=mandatory)
    # 3. w4_environment_state_rps_21 (0=none, 1=voluntary/<1%, 2=mandatory <100%, 3=100%)
    # 4. w_gg_rr_21 (0=none, 1=voluntary, 2=mandatory)
    # 5. w_mgpo_21 (0=none, 1=voluntary, 2=mandatory)
    # 6. w_complete_streets_21 (0=none, 1=plan/guide, 2=law/ordinance/directive)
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

    # Purely Executive/Plan (GHG target exec order + Climate Action Plan + Complete Streets plan)
    PureExecPlan_3 = as.integer(w_ghg_targets_21 == 1) +
                     as.integer(climate_action_plan_21 == 1) +
                     as.integer(w_complete_streets_21 == 1),

    # Purely Voluntary Market Targets (Voluntary RPS + Voluntary EE + Voluntary GHG registry + Voluntary MGPO)
    PureVoluntary_4 = as.integer(w4_environment_state_rps_21 == 1) +
                      as.integer(w_ee_21 == 1) +
                      as.integer(w_gg_rr_21 == 1) +
                      as.integer(w_mgpo_21 == 1),

    # Broad Statutory/Binding including Solar Tax Credit state mandate (==2) + Decoupling (==3) + PBF + FGD + NetMeter
    Statutory_Broad = Statutory_6 +
                      as.integer(w_environment_solar_taxcredit_21 == 2) +
                      as.integer(w4_electric_decoupling_21 == 3) +
                      as.integer(w4_gas_decoupling_21 == 3) +
                      as.integer(fgd_21 == 1) +
                      as.integer(ghg_standards_21 == 1) +
                      as.integer(netmeter_yearadopted_21 == 1),

    # Any policy adopted among the 6 ordinal items (level >= 1) and Executive/Voluntary SHARE among adopted
    AnyOf6 = VolExec_6 + Statutory_6,
    VolExec_Share6 = ifelse(AnyOf6 > 0, VolExec_6 / AnyOf6, NA_real_),
    VolExec_Diff6  = VolExec_6 - Statutory_6,

    # Also balanced 1993-2016 climate policy index (sum of all 14 non-NA policies available 1993-2016!)
    # Check which policies have 0 NAs in 1993-2016:
    ClimSum_93_16 = as.integer(climate_action_plan_21 == 1) +
                    as.integer(fgd_21 == 1) +
                    as.integer(ghg_standards_21 == 1) +
                    as.integer(netmeter_yearadopted_21 == 1) +
                    as.integer(pace_21 == 1) +
                    w_complete_streets_21 + w_ee_21 + w_environment_solar_taxcredit_21 +
                    w_gg_rr_21 + w_ghg_targets_21 + w_mgpo_21 +
                    w4_electric_decoupling_21 + w4_environment_state_rps_21 + w4_gas_decoupling_21
  ) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    # First differences
    d_ChamberMedian  = ChamberMedian - lag(ChamberMedian),
    d_MajorityMedian = MajorityMedian - lag(MajorityMedian),
    d_MinorityMedian = MinorityMedian - lag(MinorityMedian),
    d_hou_chamber    = hou_chamber - lag(hou_chamber),
    d_hou_majority   = hou_majority - lag(hou_majority),
    d_sen_chamber    = sen_chamber - lag(sen_chamber),
    d_sen_majority   = sen_majority - lag(sen_majority),
    d_climate_irt    = climate_irt - lag(climate_irt),
    d_VolExec_6      = VolExec_6 - lag(VolExec_6),
    d_VolExec_7      = VolExec_7_withCAP - lag(VolExec_7_withCAP),
    d_Statutory_6    = Statutory_6 - lag(Statutory_6),
    d_ClimSum_93_16  = ClimSum_93_16 - lag(ClimSum_93_16),
    d_RPS_binding    = RPS_binding - lag(RPS_binding),

    # Lags (t-1, t-2) and Leads (t+1, t+2) of key institutional predictors
    ChamberMedian_lag1  = lag(ChamberMedian, 1),
    MajorityMedian_lag1 = lag(MajorityMedian, 1),
    MinorityMedian_lag1 = lag(MinorityMedian, 1),
    ChamberMedian_lead1  = lead(ChamberMedian, 1),
    MajorityMedian_lead1 = lead(MajorityMedian, 1),
    ChamberMedian_lead2  = lead(ChamberMedian, 2),
    MajorityMedian_lead2 = lead(MajorityMedian, 2),

    UnifiedRep_SM_lag1  = lag(UnifiedRep_SM, 1),
    UnifiedDem_SM_lag1  = lag(UnifiedDem_SM, 1),
    SplitLeg_SM_lag1    = lag(SplitLeg_SM, 1),
    SplitLeg_SM_lead1   = lead(SplitLeg_SM, 1),
    SplitLeg_SM_lead2   = lead(SplitLeg_SM, 2),
    UnifiedRep_SM_lead1 = lead(UnifiedRep_SM, 1),
    UnifiedRep_SM_lead2 = lead(UnifiedRep_SM, 2),

    PartyDiffs_lag1     = lag(PartyDiffs, 1),
    PartyDistance_lag1  = lag(PartyDistance, 1),
    PartyDiffs_lead1    = lead(PartyDiffs, 1),
    PartyDiffs_lead2    = lead(PartyDiffs, 2),

    # Adoption flows (strictly positive changes: new adoptions vs upgrades vs repeals)
    New_VolExec_6   = pmax(0, d_VolExec_6),
    New_Statutory_6 = pmax(0, d_Statutory_6),
    # Exact item-level new adoption indicators (0->1 vs 0->2/1->2)
    Adopt_VolExec_Any = as.integer(
      (lag(w_ghg_targets_21) == 0 & w_ghg_targets_21 == 1) |
      (lag(w_ee_21) == 0 & w_ee_21 == 1) |
      (lag(w4_environment_state_rps_21) == 0 & w4_environment_state_rps_21 == 1) |
      (lag(w_gg_rr_21) == 0 & w_gg_rr_21 == 1) |
      (lag(w_mgpo_21) == 0 & w_mgpo_21 == 1) |
      (lag(w_complete_streets_21) == 0 & w_complete_streets_21 == 1) |
      (lag(climate_action_plan_21) == 0 & climate_action_plan_21 == 1)
    ),
    Adopt_VolExec_Count = as.integer(lag(w_ghg_targets_21) == 0 & w_ghg_targets_21 == 1) +
                          as.integer(lag(w_ee_21) == 0 & w_ee_21 == 1) +
                          as.integer(lag(w4_environment_state_rps_21) == 0 & w4_environment_state_rps_21 == 1) +
                          as.integer(lag(w_gg_rr_21) == 0 & w_gg_rr_21 == 1) +
                          as.integer(lag(w_mgpo_21) == 0 & w_mgpo_21 == 1) +
                          as.integer(lag(w_complete_streets_21) == 0 & w_complete_streets_21 == 1) +
                          as.integer(lag(climate_action_plan_21) == 0 & climate_action_plan_21 == 1),
    Adopt_Stat_Count = as.integer(lag(w_ghg_targets_21) < 2 & w_ghg_targets_21 >= 2) +
                       as.integer(lag(w_ee_21) < 2 & w_ee_21 >= 2) +
                       as.integer(lag(w4_environment_state_rps_21) < 2 & w4_environment_state_rps_21 >= 2) +
                       as.integer(lag(w_gg_rr_21) < 2 & w_gg_rr_21 >= 2) +
                       as.integer(lag(w_mgpo_21) < 2 & w_mgpo_21 >= 2) +
                       as.integer(lag(w_complete_streets_21) < 2 & w_complete_streets_21 >= 2)
  ) %>%
  ungroup()

# Verify our UnifiedRep_SM / SplitLeg_SM matches master_panel_v2 where both non-NA
check_match <- panel %>%
  left_join(mp_disc %>% select(State, Year, UnifiedRep, UnifiedDem, SplitLegislature), by = c("State", "Year")) %>%
  filter(!is.na(UnifiedRep_SM), !is.na(UnifiedRep))
cat("\nAgreement between SM-derived party control and master_panel_v2 (1998-2016):\n")
cat("  UnifiedRep match:", mean(check_match$UnifiedRep_SM == check_match$UnifiedRep), "\n")
cat("  UnifiedDem match:", mean(check_match$UnifiedDem_SM == check_match$UnifiedDem), "\n")
cat("  SplitLeg match:  ", mean(check_match$SplitLeg_SM == check_match$SplitLegislature), "\n")

# Summarize our newly built indices across Discovery 1993-2016 and 1998-2016
cat("\n=== Summary of Constructed Institutional & Policy Indices (Discovery 1993-2016) ===\n")
idx_vars <- c("ChamberMedian", "MajorityMedian", "MinorityMedian", "CartelWedge",
              "PartyDiffs", "PartyDistance", "DemSD", "RepSD", "MajPartySD", "ChamberSD",
              "RepSkew", "DemSkew", "UnifiedRep_SM", "UnifiedDem_SM", "SplitLeg_SM",
              "VolExec_6", "VolExec_7_withCAP", "Statutory_6", "PureExecPlan_3", "PureVoluntary_4",
              "Statutory_Broad", "VolExec_Share6", "Adopt_VolExec_Count", "Adopt_Stat_Count",
              "ClimSum_93_16", "climate_irt")

idx_summary <- bind_rows(lapply(idx_vars, function(v) {
  x <- panel[[v]]
  tmp <- panel %>% select(State, Year, val = all_of(v)) %>% filter(!is.na(val))
  st_m <- tmp %>% group_by(State) %>% summarise(m = mean(val), .groups = "drop")
  tmp2 <- tmp %>% left_join(st_m, by = "State") %>% mutate(w = val - m)
  tibble(
    var = v, n_ok = nrow(tmp), n_states = n_distinct(tmp$State),
    min_yr = min(tmp$Year), max_yr = max(tmp$Year),
    mean = mean(tmp$val), sd_tot = sd(tmp$val), sd_bet = sd(st_m$m), sd_win = sd(tmp2$w),
    min = min(tmp$val), median = median(tmp$val), max = max(tmp$val)
  )
}))
write_csv(idx_summary, file.path(out_dir, "hunt11_03_constructed_vars_descriptives.csv"))
print(idx_summary, n = 35, width = 180)

# Save Discovery-only RDS for fast clean loading in subsequent scripts
saveRDS(panel, file.path(out_dir, "hunt11_discovery_panel.rds"))
cat("\nSaved clean Discovery-only panel to awh/outputs/hunt11_discovery_panel.rds (", nrow(panel), "rows )\n")
