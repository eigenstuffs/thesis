# ==============================================================================
# Wave-3 Hunter 11: Angle A — Median Voter vs. Majority Cartel Horse-Race
# (Krehbiel vs. Cox-McCubbins, Negative Agenda Control, Narrow Flips, CPG)
# STRICT DISCOVERY LOCK: 40 Discovery States ONLY, Year <= 2016 ONLY
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(tibble)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir  <- file.path(base_dir, "awh/outputs")

panel <- readRDS(file.path(out_dir, "hunt11_discovery_panel.rds"))
stopifnot(n_distinct(panel$State) == 40, max(panel$Year) <= 2016)

# Load 72 Discovery-only border pairs
borders <- read_csv(file.path(base_dir, "awh/data_cache/state_borders.csv"), show_col_types = FALSE) %>%
  filter(State1 %in% unique(panel$State), State2 %in% unique(panel$State))
stopifnot(nrow(borders) == 72)

# Build stacked border-pair panel (72 pairs x 2 states x years)
bp_df <- bind_rows(
  borders %>% select(PairID, State = State1),
  borders %>% select(PairID, State = State2)
) %>%
  left_join(panel, by = "State", relationship = "many-to-many")

# Helper to extract fixest coef rows cleanly
extract_fe <- function(mod, label_list) {
  ct <- coeftable(mod)
  if (is.null(ct) || nrow(ct) == 0) return(tibble())
  tibble(
    term = rownames(ct),
    est  = ct[, 1],
    se   = ct[, 2],
    t    = ct[, 3],
    p    = ct[, 4],
    n    = nobs(mod),
    r2_within = tryCatch(fitstat(mod, "wr2")[[1]], error = function(e) NA_real_)
  ) %>% bind_cols(as_tibble(label_list))
}

# ==============================================================================
# PART A1: Core Horse-Race — ChamberMedian vs MajorityMedian (and MinorityMedian)
# ==============================================================================
outcomes <- c("climate_irt", "x_rps_targets_bindingonly", "x_eers",
              "Pol_MandateCount", "Statutory_6", "ClimSum_93_16",
              "policy_updated_economic", "policy_updated_social")

a1_results <- list()

for (y in outcomes) {
  # Determine sample window: 1993-2016 where available, else 1998/1999-2016 automatically via non-NA
  df_y  <- panel %>% filter(!is.na(.data[[y]]), !is.na(ChamberMedian), !is.na(MajorityMedian))
  bp_y  <- bp_df %>% filter(!is.na(.data[[y]]), !is.na(ChamberMedian), !is.na(MajorityMedian))

  # 1. Contemporaneous Horse-Race: ChamberMedian + MajorityMedian
  f_base <- as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian | State + Year"))
  f_ry   <- as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian | State + CensusRegion^Year"))
  f_tr   <- as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian | State + Year + State[Year]"))
  f_bp   <- as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian | State + PairID^Year"))

  a1_results[[length(a1_results) + 1]] <- extract_fe(feols(f_base, data = df_y, cluster = ~State),
                                                     list(outcome = y, spec = "TWFE", model = "Chamb+Maj_t"))
  a1_results[[length(a1_results) + 1]] <- extract_fe(feols(f_ry, data = df_y, cluster = ~State),
                                                     list(outcome = y, spec = "RegionYear", model = "Chamb+Maj_t"))
  a1_results[[length(a1_results) + 1]] <- extract_fe(feols(f_tr, data = df_y, cluster = ~State),
                                                     list(outcome = y, spec = "StateTrend", model = "Chamb+Maj_t"))
  a1_results[[length(a1_results) + 1]] <- extract_fe(feols(f_bp, data = bp_y, cluster = ~State + PairID),
                                                     list(outcome = y, spec = "BorderPair72", model = "Chamb+Maj_t"))

  # 2. Lagged (t-1) Horse-Race
  df_l <- panel %>% filter(!is.na(.data[[y]]), !is.na(ChamberMedian_lag1), !is.na(MajorityMedian_lag1))
  bp_l <- bp_df %>% filter(!is.na(.data[[y]]), !is.na(ChamberMedian_lag1), !is.na(MajorityMedian_lag1))

  a1_results[[length(a1_results) + 1]] <- extract_fe(
    feols(as.formula(paste0(y, " ~ ChamberMedian_lag1 + MajorityMedian_lag1 | State + Year")), data = df_l, cluster = ~State),
    list(outcome = y, spec = "TWFE", model = "Chamb+Maj_lag1"))
  a1_results[[length(a1_results) + 1]] <- extract_fe(
    feols(as.formula(paste0(y, " ~ ChamberMedian_lag1 + MajorityMedian_lag1 | State + CensusRegion^Year")), data = df_l, cluster = ~State),
    list(outcome = y, spec = "RegionYear", model = "Chamb+Maj_lag1"))
  a1_results[[length(a1_results) + 1]] <- extract_fe(
    feols(as.formula(paste0(y, " ~ ChamberMedian_lag1 + MajorityMedian_lag1 | State + Year + State[Year]")), data = df_l, cluster = ~State),
    list(outcome = y, spec = "StateTrend", model = "Chamb+Maj_lag1"))
  a1_results[[length(a1_results) + 1]] <- extract_fe(
    feols(as.formula(paste0(y, " ~ ChamberMedian_lag1 + MajorityMedian_lag1 | State + PairID^Year")), data = bp_l, cluster = ~State + PairID),
    list(outcome = y, spec = "BorderPair72", model = "Chamb+Maj_lag1"))

  # 3. Include MinorityMedian (does minority matter at all?)
  a1_results[[length(a1_results) + 1]] <- extract_fe(
    feols(as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian + MinorityMedian | State + Year")), data = df_y, cluster = ~State),
    list(outcome = y, spec = "TWFE", model = "Chamb+Maj+Min_t"))
  a1_results[[length(a1_results) + 1]] <- extract_fe(
    feols(as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian + MinorityMedian | State + CensusRegion^Year")), data = df_y, cluster = ~State),
    list(outcome = y, spec = "RegionYear", model = "Chamb+Maj+Min_t"))

  # 4. First-Differences: d_Y ~ d_ChamberMedian + d_MajorityMedian | Year
  df_fd <- panel %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(dY = .data[[y]] - lag(.data[[y]])) %>%
    ungroup() %>%
    filter(!is.na(dY), !is.na(d_ChamberMedian), !is.na(d_MajorityMedian))
  a1_results[[length(a1_results) + 1]] <- extract_fe(
    feols(dY ~ d_ChamberMedian + d_MajorityMedian | Year, data = df_fd, cluster = ~State),
    list(outcome = y, spec = "FirstDiff", model = "dChamb+dMaj"))

  # 5. Univariate baselines (Chamber alone vs Majority alone) in TWFE
  a1_results[[length(a1_results) + 1]] <- extract_fe(
    feols(as.formula(paste0(y, " ~ ChamberMedian | State + Year")), data = df_y, cluster = ~State),
    list(outcome = y, spec = "TWFE", model = "Chamb_only"))
  a1_results[[length(a1_results) + 1]] <- extract_fe(
    feols(as.formula(paste0(y, " ~ MajorityMedian | State + Year")), data = df_y, cluster = ~State),
    list(outcome = y, spec = "TWFE", model = "Maj_only"))
}

a1_df <- bind_rows(a1_results)
write_csv(a1_df, file.path(out_dir, "hunt11_angleA1_horserace.csv"))

cat("=== ANGLE A1: Horse-Race Summary (TWFE, RegionYear, StateTrend, BorderPair72, FirstDiff) ===\n")
a1_df %>%
  filter(model %in% c("Chamb+Maj_t", "Chamb+Maj_lag1", "dChamb+dMaj")) %>%
  select(outcome, model, spec, term, est, se, t, p, n) %>%
  print(n = 120, width = 160)

# ==============================================================================
# PART A2: Separate House vs. Senate Horse-Race (and 4-var Joint)
# ==============================================================================
a2_results <- list()
for (y in c("climate_irt", "x_rps_targets_bindingonly", "Statutory_6", "ClimSum_93_16", "policy_updated_economic", "policy_updated_social")) {
  df_h <- panel %>% filter(!is.na(.data[[y]]), !is.na(hou_chamber), !is.na(hou_majority))
  df_s <- panel %>% filter(!is.na(.data[[y]]), !is.na(sen_chamber), !is.na(sen_majority))
  df_b <- panel %>% filter(!is.na(.data[[y]]), BothChambers)

  for (sp in c("TWFE", "RegionYear", "StateTrend")) {
    fe_rhs <- switch(sp, TWFE = "State + Year", RegionYear = "State + CensusRegion^Year", StateTrend = "State + Year + State[Year]")
    a2_results[[length(a2_results) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ hou_chamber + hou_majority | ", fe_rhs)), data = df_h, cluster = ~State),
      list(outcome = y, spec = sp, chamber = "House"))
    a2_results[[length(a2_results) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ sen_chamber + sen_majority | ", fe_rhs)), data = df_s, cluster = ~State),
      list(outcome = y, spec = sp, chamber = "Senate"))
    a2_results[[length(a2_results) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ hou_chamber + hou_majority + sen_chamber + sen_majority | ", fe_rhs)), data = df_b, cluster = ~State),
      list(outcome = y, spec = sp, chamber = "House+Senate"))
  }
}
a2_df <- bind_rows(a2_results)
write_csv(a2_df, file.path(out_dir, "hunt11_angleA2_house_vs_senate.csv"))

cat("\n=== ANGLE A2: House vs Senate Horse-Race (TWFE & RegionYear) ===\n")
a2_df %>%
  filter(spec %in% c("TWFE", "RegionYear"), chamber %in% c("House", "Senate")) %>%
  select(outcome, chamber, spec, term, est, se, t, p, n) %>%
  print(n = 80, width = 160)

# ==============================================================================
# PART A3: Natural Experiment / Narrow-Flip Identification + Negative Agenda Control
# ==============================================================================
# Check: (1) CartelWedge = MajorityMedian - ChamberMedian controlling for ChamberMedian
# Note: Y ~ ChamberMedian + MajorityMedian is algebraically equivalent to
#       Y ~ (b1+b2)*ChamberMedian + b2*(MajorityMedian - ChamberMedian), so b2 IS the pure cartel wedge effect!
# (2) Direct Narrow-Flip test: Restrict to chamber flips where |d_h_maj| > 0.5 or |d_s_maj| > 0.5
#     Compare Narrow Flips (|d_Chamb| <= 0.30) vs Landslide Flips (|d_Chamb| > 0.30) on 2-year/3-year policy change!
panel_flips <- panel %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    # Forward 2-yr and 3-yr changes in outcomes after flip year t (from t-1 to t+1 or t+2)
    d2_irt   = lead(climate_irt, 1) - lag(climate_irt, 1),
    d3_irt   = lead(climate_irt, 2) - lag(climate_irt, 1),
    d2_stat6 = lead(Statutory_6, 1) - lag(Statutory_6, 1),
    d3_stat6 = lead(Statutory_6, 2) - lag(Statutory_6, 1),
    d2_csum  = lead(ClimSum_93_16, 1) - lag(ClimSum_93_16, 1),
    d3_csum  = lead(ClimSum_93_16, 2) - lag(ClimSum_93_16, 1),
    d2_econ  = lead(policy_updated_economic, 1) - lag(policy_updated_economic, 1),
    d3_econ  = lead(policy_updated_economic, 2) - lag(policy_updated_economic, 1),
    d2_soc   = lead(policy_updated_social, 1) - lag(policy_updated_social, 1),
    d3_soc   = lead(policy_updated_social, 2) - lag(policy_updated_social, 1),
    # Flip indicators (Rep takeover vs Dem takeover, narrow vs broad)
    RepFlip_any    = as.integer(d_MajorityMedian > 0.5),
    DemFlip_any    = as.integer(d_MajorityMedian < -0.5),
    NarrowFlip_abs = as.integer(abs(d_MajorityMedian) > 0.5 & abs(d_ChamberMedian) < 0.30),
    BroadFlip_abs  = as.integer(abs(d_MajorityMedian) > 0.5 & abs(d_ChamberMedian) >= 0.30),
    SignedFlip_Narrow = ifelse(abs(d_MajorityMedian) > 0.5 & abs(d_ChamberMedian) < 0.30, sign(d_MajorityMedian), 0),
    SignedFlip_Broad  = ifelse(abs(d_MajorityMedian) > 0.5 & abs(d_ChamberMedian) >= 0.30, sign(d_MajorityMedian), 0)
  ) %>%
  ungroup()

cat("\n=== Narrow vs Broad Flip Counts (Discovery 1993-2016) ===\n")
cat("Narrow flips (|d_Maj|>0.5 & |d_Chamb|<0.30):", sum(panel_flips$NarrowFlip_abs == 1, na.rm=TRUE),
    "| Rep:", sum(panel_flips$SignedFlip_Narrow == 1, na.rm=TRUE),
    "| Dem:", sum(panel_flips$SignedFlip_Narrow == -1, na.rm=TRUE), "\n")
cat("Broad flips  (|d_Maj|>0.5 & |d_Chamb|>=0.30):", sum(panel_flips$BroadFlip_abs == 1, na.rm=TRUE),
    "| Rep:", sum(panel_flips$SignedFlip_Broad == 1, na.rm=TRUE),
    "| Dem:", sum(panel_flips$SignedFlip_Broad == -1, na.rm=TRUE), "\n")

a3_flips <- list()
for (dy in c("d2_irt", "d3_irt", "d2_stat6", "d3_stat6", "d2_csum", "d3_csum", "d2_econ", "d3_econ", "d2_soc", "d3_soc")) {
  sub <- panel_flips %>% filter(!is.na(.data[[dy]]), !is.na(SignedFlip_Narrow))
  # Regression of 2yr/3yr policy change on SignedFlip_Narrow + SignedFlip_Broad + d_ChamberMedian | Year
  m1 <- feols(as.formula(paste0(dy, " ~ SignedFlip_Narrow + SignedFlip_Broad | Year")), data = sub, cluster = ~State)
  m2 <- feols(as.formula(paste0(dy, " ~ SignedFlip_Narrow + SignedFlip_Broad + d_ChamberMedian | Year")), data = sub, cluster = ~State)
  a3_flips[[length(a3_flips) + 1]] <- extract_fe(m1, list(outcome = dy, spec = "YearFE_NoChambCtrl"))
  a3_flips[[length(a3_flips) + 1]] <- extract_fe(m2, list(outcome = dy, spec = "YearFE_WithChambCtrl"))
}
a3_flips_df <- bind_rows(a3_flips)
write_csv(a3_flips_df, file.path(out_dir, "hunt11_angleA3_narrow_flips.csv"))

cat("\n=== ANGLE A3: Narrow vs Broad Flip Effects on Forward Policy Changes ===\n")
print(a3_flips_df %>% select(outcome, spec, term, est, se, t, p, n), n = 60, width = 150)

# ==============================================================================
# PART A4: Negative Agenda Control & Conditional Party Government (Aldrich-Rohde)
# ==============================================================================
# Test 1 (Negative Agenda Control): Does Rep majority (MajorityMedian > 0 or UnifiedRep_SM)
#        mute the slope of ChamberMedian or Mass Liberalism (-mass_econ_con_est, -mass_cult_con_est)?
# Test 2 (Asymmetric Cartel): Separate slopes when UnifiedRep_SM == 1 vs UnifiedDem_SM == 1 vs SplitLeg_SM == 1
# Test 3 (CPG / Aldrich-Rohde): MajorityMedian * MajHomog (-MajPartySD) and MajorityMedian * PartyDiffs
panel_nac <- panel %>%
  mutate(
    MassEconLib = -mass_econ_con_est,
    MassCultLib = -mass_cult_con_est,
    RepMajIndicator = as.integer(MajorityMedian > 0)
  )

a4_results <- list()
for (y in c("climate_irt", "x_rps_targets_bindingonly", "Statutory_6", "ClimSum_93_16", "policy_updated_economic", "policy_updated_social")) {
  sub <- panel_nac %>% filter(!is.na(.data[[y]]), !is.na(ChamberMedian), !is.na(MajorityMedian))

  for (sp in c("TWFE", "RegionYear")) {
    fe_rhs <- ifelse(sp == "TWFE", "State + Year", "State + CensusRegion^Year")
    # 1. NAC: ChamberMedian * MajorityMedian (continuous)
    a4_results[[length(a4_results) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ ChamberMedian * MajorityMedian | ", fe_rhs)), data = sub, cluster = ~State),
      list(outcome = y, spec = sp, test = "NAC_Chamb_x_Maj"))
    # 2. NAC: ChamberMedian * UnifiedRep_SM (does floor median matter less under Rep cartel?)
    a4_results[[length(a4_results) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ ChamberMedian * UnifiedRep_SM | ", fe_rhs)), data = sub, cluster = ~State),
      list(outcome = y, spec = sp, test = "NAC_Chamb_x_UnifRep"))
    # 3. NAC: MassEconLib * MajorityMedian
    a4_results[[length(a4_results) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ MassEconLib * MajorityMedian | ", fe_rhs)), data = sub, cluster = ~State),
      list(outcome = y, spec = sp, test = "NAC_MassEconLib_x_Maj"))
    # 4. NAC: MassCultLib * MajorityMedian
    a4_results[[length(a4_results) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ MassCultLib * MajorityMedian | ", fe_rhs)), data = sub, cluster = ~State),
      list(outcome = y, spec = sp, test = "NAC_MassCultLib_x_Maj"))
    # 5. CPG (Aldrich-Rohde): MajorityMedian * MajHomog (-MajPartySD)
    a4_results[[length(a4_results) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ MajorityMedian * MajHomog + ChamberMedian | ", fe_rhs)), data = sub, cluster = ~State),
      list(outcome = y, spec = sp, test = "CPG_Maj_x_MajHomog"))
    # 6. CPG: MajorityMedian * PartyDiffs (inter-party polarization)
    a4_results[[length(a4_results) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ MajorityMedian * PartyDiffs + ChamberMedian | ", fe_rhs)), data = sub, cluster = ~State),
      list(outcome = y, spec = sp, test = "CPG_Maj_x_PartyDiffs"))
    # 7. CPG: MajorityMedian * PartyDistance
    a4_results[[length(a4_results) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ MajorityMedian * PartyDistance + ChamberMedian | ", fe_rhs)), data = sub, cluster = ~State),
      list(outcome = y, spec = sp, test = "CPG_Maj_x_PartyDist"))
  }
}

a4_df <- bind_rows(a4_results)
write_csv(a4_df, file.path(out_dir, "hunt11_angleA4_nac_and_cpg.csv"))

cat("\n=== ANGLE A4: Negative Agenda Control & Conditional Party Government (Interaction Terms) ===\n")
a4_df %>%
  filter(grepl(":", term)) %>%
  select(outcome, test, spec, term, est, se, t, p, n) %>%
  print(n = 90, width = 160)
