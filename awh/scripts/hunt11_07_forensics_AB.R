# ==============================================================================
# Wave-3 Hunter 11: Deep Forensics on Angle A & Angle B Hits
# 1. Angle A: Why did ChamberMedian beat MajorityMedian? Measurement error,
#    nonlinearity/step-function at 50% seat share, Lead placebos, LOSO, and
#    NAC (MassCultLib x Majority vs Chamber) + CPG (PartyDiffs x Majority vs Chamber)
# 2. Angle B: Transition Decomposition (0->1 vs 0->2 vs 1->2 vs 2->1/0),
#    LP-DiD + Sun-Abraham with Region x Year, and LOSO across all 39/40 Discovery states!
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

panel <- readRDS(file.path(out_dir, "hunt11_discovery_panel.rds")) %>%
  mutate(
    MassEconLib = -mass_econ_con_est,
    MassCultLib = -mass_cult_con_est,
    # Center ChamberMedian, MajorityMedian, PartyDiffs, MassCultLib for clean interaction interpretation
    Chamb_c = ChamberMedian - mean(ChamberMedian, na.rm = TRUE),
    Maj_c   = MajorityMedian - mean(MajorityMedian, na.rm = TRUE),
    Polar_c = PartyDiffs - mean(PartyDiffs, na.rm = TRUE),
    Cult_c  = MassCultLib - mean(MassCultLib, na.rm = TRUE),
    # Cubic polynomial of ChamberMedian to test if MajorityMedian / UnifiedRep has a DISCONTINUOUS jump at majority control!
    Chamb2  = ChamberMedian^2,
    Chamb3  = ChamberMedian^3,
    # Weight by inverse measurement error variance (1 / (hou_chamber_error^2 + sen_chamber_error^2))
    ChambErr = sqrt((hou_chamber_error^2 + sen_chamber_error^2) / 4),
    InvVarWt = ifelse(!is.na(ChambErr) & ChambErr > 0, 1 / (ChambErr^2), NA_real_)
  )
stopifnot(n_distinct(panel$State) == 40, max(panel$Year) <= 2016)

borders <- read_csv(file.path(base_dir, "awh/data_cache/state_borders.csv"), show_col_types = FALSE) %>%
  filter(State1 %in% unique(panel$State), State2 %in% unique(panel$State))
stopifnot(nrow(borders) == 72)

bp_df <- bind_rows(
  borders %>% select(PairID, State = State1),
  borders %>% select(PairID, State = State2)
) %>%
  left_join(panel, by = "State", relationship = "many-to-many")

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
# FORENSICS 1: Why does MajorityMedian flip sign conditional on ChamberMedian?
# ==============================================================================
# Check: (a) VIF / residual variance of MajorityMedian | ChamberMedian, State, Year
#        (b) Nonlinearity: add ChamberMedian^2 + ChamberMedian^3!
#        (c) Replace MajorityMedian with discrete party control (UnifiedRep_SM + SplitLeg_SM) conditional on smooth ChamberMedian!
#        (d) Errors-in-variables / WLS check using inverse Shor-McCarty error weights!
#        (e) Lead-1 and Lead-2 placebos for ChamberMedian & MajorityMedian!
f1_res <- list()
for (y in c("climate_irt", "Statutory_6", "ClimSum_93_16", "x_rps_targets_bindingonly", "policy_updated_economic", "policy_updated_social")) {
  sub <- panel %>% filter(!is.na(.data[[y]]), BothChambers)

  # (a) Linear baseline
  f1_res[[length(f1_res) + 1]] <- extract_fe(
    feols(as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian | State + Year")), data = sub, cluster = ~State),
    list(outcome = y, check = "1_Linear_TWFE"))
  # (b) Cubic ChamberMedian + MajorityMedian (does nonlinearity explain the + sign?)
  f1_res[[length(f1_res) + 1]] <- extract_fe(
    feols(as.formula(paste0(y, " ~ ChamberMedian + Chamb2 + Chamb3 + MajorityMedian | State + Year")), data = sub, cluster = ~State),
    list(outcome = y, check = "2_CubicChamb_Plus_Maj"))
  # (c) Discrete party control (UnifiedRep_SM + SplitLeg_SM) conditional on ChamberMedian (pure majority-status jump!)
  f1_res[[length(f1_res) + 1]] <- extract_fe(
    feols(as.formula(paste0(y, " ~ ChamberMedian + UnifiedRep_SM + SplitLeg_SM | State + Year")), data = sub, cluster = ~State),
    list(outcome = y, check = "3_Chamb_Plus_PartyControl"))
  # (d) Discrete party control conditional on CUBIC ChamberMedian
  f1_res[[length(f1_res) + 1]] <- extract_fe(
    feols(as.formula(paste0(y, " ~ ChamberMedian + Chamb2 + Chamb3 + UnifiedRep_SM + SplitLeg_SM | State + Year")), data = sub, cluster = ~State),
    list(outcome = y, check = "4_CubicChamb_Plus_PartyControl"))
  # (e) Inverse-variance weighted (downweight noisy Shor-McCarty chambers!)
  f1_res[[length(f1_res) + 1]] <- extract_fe(
    feols(as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian | State + Year")), data = sub, weights = ~InvVarWt, cluster = ~State),
    list(outcome = y, check = "5_InvErrorVar_WLS"))
  # (f) Lead-1 & Lead-2 Placebos
  f1_res[[length(f1_res) + 1]] <- extract_fe(
    feols(as.formula(paste0(y, " ~ ChamberMedian + ChamberMedian_lead1 + ChamberMedian_lead2 + MajorityMedian + MajorityMedian_lead1 + MajorityMedian_lead2 | State + Year")),
          data = sub, cluster = ~State),
    list(outcome = y, check = "6_Lead1_Lead2_Placebo"))
}
f1_df <- bind_rows(f1_res)
write_csv(f1_df, file.path(out_dir, "hunt11_f1_horserace_forensics.csv"))

cat("=== FORENSICS 1: Cubic ChamberMedian, Discrete Control Jump, WLS, and Lead Placebos ===\n")
f1_df %>%
  filter(outcome %in% c("climate_irt", "Statutory_6", "policy_updated_economic", "policy_updated_social"),
         !term %in% c("Chamb2", "Chamb3")) %>%
  select(outcome, check, term, est, se, t, p) %>%
  print(n = 100, width = 150)

# Also inspect the residualized relationship between MajorityMedian and ChamberMedian (VIF!)
m_vif <- feols(MajorityMedian ~ ChamberMedian | State + Year, data = panel %>% filter(BothChambers))
cat("\nWithin-State-Year R2 of MajorityMedian on ChamberMedian:", fitstat(m_vif, "wr2")[[1]],
    "| Implied VIF:", 1 / (1 - fitstat(m_vif, "wr2")[[1]]), "\n")

# ==============================================================================
# FORENSICS 2: NAC & CPG Horse-Races (Does MajorityMedian or ChamberMedian drive the interaction?)
# ==============================================================================
# Crucial test: Earlier we saw MassCultLib * MajorityMedian (t = -4.66) and PartyDiffs * MajorityMedian (t = -5.07)!
# Put MassCultLib * MajorityMedian AND MassCultLib * ChamberMedian in the SAME regression!
# Put PartyDiffs * MajorityMedian AND PartyDiffs * ChamberMedian in the SAME regression!
f2_res <- list()
for (y in c("climate_irt", "Statutory_6", "ClimSum_93_16", "x_rps_targets_bindingonly", "policy_updated_economic", "policy_updated_social")) {
  sub <- panel %>% filter(!is.na(.data[[y]]), BothChambers)
  bp_sub <- bp_df %>% filter(!is.na(.data[[y]]), BothChambers)

  for (sp in c("TWFE", "RegionYear", "StateTrend", "BorderPair72")) {
    run_f2 <- function(rhs, mlabel) {
      if (sp == "BorderPair72") {
        mod <- feols(as.formula(paste0(y, " ~ ", rhs, " | State + PairID^Year")), data = bp_sub, cluster = ~State + PairID)
      } else {
        fe_rhs <- switch(sp, TWFE = "State + Year", RegionYear = "State + CensusRegion^Year", StateTrend = "State + Year + State[Year]")
        mod <- feols(as.formula(paste0(y, " ~ ", rhs, " | ", fe_rhs)), data = sub, cluster = ~State)
      }
      extract_fe(mod, list(outcome = y, test = mlabel, spec = sp))
    }

    # 1. NAC Horse-Race: MassCultLib x MajorityMedian vs MassCultLib x ChamberMedian
    f2_res[[length(f2_res) + 1]] <- run_f2("Cult_c * Maj_c + Cult_c * Chamb_c", "NAC_Cult_Maj_vs_Chamb")
    # 2. NAC Discrete: MassCultLib x UnifiedRep_SM + MassCultLib x SplitLeg_SM (vs UnifiedDem_SM!)
    f2_res[[length(f2_res) + 1]] <- run_f2("Cult_c * UnifiedRep_SM + Cult_c * SplitLeg_SM", "NAC_Cult_by_LegControl")
    # 3. CPG Horse-Race: PartyDiffs x MajorityMedian vs PartyDiffs x ChamberMedian
    f2_res[[length(f2_res) + 1]] <- run_f2("Polar_c * Maj_c + Polar_c * Chamb_c", "CPG_Polar_Maj_vs_Chamb")
    # 4. CPG Discrete: PartyDiffs x UnifiedRep_SM + PartyDiffs x SplitLeg_SM
    f2_res[[length(f2_res) + 1]] <- run_f2("Polar_c * UnifiedRep_SM + Polar_c * SplitLeg_SM", "CPG_Polar_by_LegControl")
    # 5. Pure Majority x PartyDiffs (without Chamber x PartyDiffs, across all 4 specs incl StateTrend & BorderPair72!)
    f2_res[[length(f2_res) + 1]] <- run_f2("Polar_c * Maj_c + Chamb_c", "CPG_Polar_x_Maj_only")
    # 6. Pure MassCultLib x MajorityMedian (across all 4 specs incl StateTrend & BorderPair72!)
    f2_res[[length(f2_res) + 1]] <- run_f2("Cult_c * Maj_c", "NAC_Cult_x_Maj_only")
    # 7. Pure MassCultLib x ChamberMedian
    f2_res[[length(f2_res) + 1]] <- run_f2("Cult_c * Chamb_c", "NAC_Cult_x_Chamb_only")
  }
}
f2_df <- bind_rows(f2_res)
write_csv(f2_df, file.path(out_dir, "hunt11_f2_nac_cpg_horseraces.csv"))

cat("\n=== FORENSICS 2: NAC & CPG Interaction Horse-Races (Interaction Terms Only) ===\n")
f2_df %>%
  filter(grepl(":", term), outcome %in% c("climate_irt", "Statutory_6", "policy_updated_economic", "policy_updated_social")) %>%
  select(outcome, test, spec, term, est, se, t, p) %>%
  print(n = 120, width = 160)

# ==============================================================================
# FORENSICS 3: Angle B Exact Transition Decomposition + Sun-Abraham & LP-DiD Forensics + LOSO
# ==============================================================================
# Decompose EVERY state-year transition across the 6 ordinal items (1993-2016, Discovery)
# by legislative control at year t (UnifiedDem_SM, SplitLeg_SM, UnifiedRep_SM)
ord6 <- c("w_ghg_targets_21", "w_ee_21", "w4_environment_state_rps_21",
          "w_gg_rr_21", "w_mgpo_21", "w_complete_streets_21")

trans_long <- bind_rows(lapply(ord6, function(item) {
  panel %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(prev = lag(.data[[item]]), curr = .data[[item]]) %>%
    ungroup() %>%
    filter(BothChambers, !is.na(prev), !is.na(curr)) %>%
    mutate(
      item = item,
      LegRegime = case_when(
        UnifiedDem_SM == 1 ~ "UnifiedDem",
        SplitLeg_SM == 1   ~ "SplitLeg",
        UnifiedRep_SM == 1 ~ "UnifiedRep"
      ),
      trans_type = case_when(
        prev == 0 & curr == 1 ~ "Adopt_0_to_1_VolExec",
        prev == 0 & curr >= 2 ~ "Adopt_0_to_2_Statutory",
        prev == 1 & curr >= 2 ~ "Upgrade_1_to_2_Escalate",
        prev >= 2 & curr == 1 ~ "Downgrade_2_to_1_VolExec",
        prev >= 2 & curr == 0 ~ "Repeal_2_to_0",
        prev == 1 & curr == 0 ~ "Repeal_1_to_0",
        TRUE ~ "NoChange"
      )
    ) %>%
    select(State, Year, item, LegRegime, prev, curr, trans_type)
}))

# Table 1: Raw transition counts & rates (per 100 eligible item-years) by Legislative Regime!
trans_summary <- trans_long %>%
  group_by(LegRegime) %>%
  summarise(
    n_at_0 = sum(prev == 0),
    n_at_1 = sum(prev == 1),
    n_at_2 = sum(prev >= 2),
    c_0_to_1 = sum(trans_type == "Adopt_0_to_1_VolExec"),
    c_0_to_2 = sum(trans_type == "Adopt_0_to_2_Statutory"),
    c_1_to_2 = sum(trans_type == "Upgrade_1_to_2_Escalate"),
    c_2_to_1 = sum(trans_type == "Downgrade_2_to_1_VolExec"),
    c_2_to_0 = sum(trans_type == "Repeal_2_to_0"),
    c_1_to_0 = sum(trans_type == "Repeal_1_to_0"),
    rate_0_to_1_pct = 100 * c_0_to_1 / n_at_0,
    rate_0_to_2_pct = 100 * c_0_to_2 / n_at_0,
    rate_1_to_2_pct = 100 * c_1_to_2 / n_at_1,
    vol_share_of_new_adoptions = c_0_to_1 / (c_0_to_1 + c_0_to_2),
    .groups = "drop"
  )
write_csv(trans_summary, file.path(out_dir, "hunt11_f3_transition_decomposition.csv"))

cat("\n=== FORENSICS 3A: EXACT TRANSITION DECOMPOSITION BY LEGISLATIVE REGIME (6 Ordinal Items, Discovery 1993-2016) ===\n")
print(trans_summary, width = 200)

# Also list exact state-years of 1->2 upgrades, 2->1 downgrades, and 2->0 repeals
cat("\nExact 1->2 Upgrades, 2->1 Downgrades, 2->0 Repeals in Discovery (1993-2016):\n")
trans_events <- trans_long %>%
  filter(trans_type %in% c("Upgrade_1_to_2_Escalate", "Downgrade_2_to_1_VolExec", "Repeal_2_to_0", "Repeal_1_to_0"))
write_csv(trans_events, file.path(out_dir, "hunt11_f3_transition_events_list.csv"))
print(trans_events, n = 40, width = 140)

# Regression on item-year hazard of 0->1 vs 0->2 (conditional on prev == 0) and 1->2 (conditional on prev == 1)!
haz_0 <- trans_long %>% filter(prev == 0) %>%
  left_join(panel %>% select(State, Year, CensusRegion, UnifiedRep_SM, SplitLeg_SM, ChamberMedian, MajorityMedian, PartyDiffs), by = c("State", "Year")) %>%
  mutate(go_vol = as.integer(curr == 1), go_stat = as.integer(curr >= 2))

haz_1 <- trans_long %>% filter(prev == 1) %>%
  left_join(panel %>% select(State, Year, CensusRegion, UnifiedRep_SM, SplitLeg_SM, ChamberMedian, MajorityMedian, PartyDiffs), by = c("State", "Year")) %>%
  mutate(upgrade_stat = as.integer(curr >= 2))

f3_haz <- bind_rows(
  extract_fe(feols(go_vol ~ UnifiedRep_SM + SplitLeg_SM | State + Year + item, data = haz_0, cluster = ~State), list(sample = "At0", dv = "Adopt_0_to_1_Vol", spec = "TWFE")),
  extract_fe(feols(go_stat ~ UnifiedRep_SM + SplitLeg_SM | State + Year + item, data = haz_0, cluster = ~State), list(sample = "At0", dv = "Adopt_0_to_2_Stat", spec = "TWFE")),
  extract_fe(feols(go_vol ~ UnifiedRep_SM + SplitLeg_SM | State + CensusRegion^Year + item, data = haz_0, cluster = ~State), list(sample = "At0", dv = "Adopt_0_to_1_Vol", spec = "RegionYear")),
  extract_fe(feols(go_stat ~ UnifiedRep_SM + SplitLeg_SM | State + CensusRegion^Year + item, data = haz_0, cluster = ~State), list(sample = "At0", dv = "Adopt_0_to_2_Stat", spec = "RegionYear")),
  extract_fe(feols(go_vol ~ ChamberMedian + MajorityMedian | State + Year + item, data = haz_0, cluster = ~State), list(sample = "At0", dv = "Adopt_0_to_1_Vol", spec = "HR_TWFE")),
  extract_fe(feols(go_stat ~ ChamberMedian + MajorityMedian | State + Year + item, data = haz_0, cluster = ~State), list(sample = "At0", dv = "Adopt_0_to_2_Stat", spec = "HR_TWFE")),
  extract_fe(feols(upgrade_stat ~ UnifiedRep_SM + SplitLeg_SM | Year + item, data = haz_1, cluster = ~State), list(sample = "At1", dv = "Upgrade_1_to_2_Stat", spec = "YearItemFE")),
  extract_fe(feols(upgrade_stat ~ UnifiedRep_SM + SplitLeg_SM | State + Year + item, data = haz_1, cluster = ~State), list(sample = "At1", dv = "Upgrade_1_to_2_Stat", spec = "TWFE"))
)
write_csv(f3_haz, file.path(out_dir, "hunt11_f3_hazard_regressions.csv"))
cat("\n=== FORENSICS 3B: Item-Level Adoption & Escalation Hazard Regressions ===\n")
print(f3_haz %>% select(sample, dv, spec, term, est, se, t, p, n), n = 30, width = 140)

# ==============================================================================
# FORENSICS 4: Sun-Abraham with Region x Year + LOSO for Top Findings
# ==============================================================================
# 4A: Sun-Abraham Rep Takeover with Region x Year AND LOSO on ATT (rel_t in 0..5)
panel_98 <- panel %>% filter(Year >= 1998, BothChambers)
always_rep <- panel_98 %>% group_by(State) %>% summarise(first_rep = first(UnifiedRep_SM[order(Year)]), .groups="drop") %>%
  filter(first_rep == 1) %>% pull(State)
first_rep_yr <- panel_98 %>%
  filter(!(State %in% always_rep)) %>%
  group_by(State) %>%
  summarise(cohort_rep = ifelse(any(UnifiedRep_SM == 1), min(Year[UnifiedRep_SM == 1]), 10000L), .groups = "drop")
es_df <- panel_98 %>% filter(!(State %in% always_rep)) %>% left_join(first_rep_yr, by = "State")

sa_ry <- list()
for (y in c("VolExec_6", "Statutory_6", "VolExec_Diff6", "climate_irt")) {
  sub <- es_df %>% filter(!is.na(.data[[y]]))
  m_tw <- feols(as.formula(paste0(y, " ~ sunab(cohort_rep, Year, ref.p = -1) | State + Year")), data = sub, cluster = ~State)
  m_ry <- feols(as.formula(paste0(y, " ~ sunab(cohort_rep, Year, ref.p = -1) | State + CensusRegion^Year")), data = sub, cluster = ~State)
  sa_ry[[length(sa_ry) + 1]] <- extract_fe(m_tw, list(outcome = y, spec = "TWFE"))
  sa_ry[[length(sa_ry) + 1]] <- extract_fe(m_ry, list(outcome = y, spec = "RegionYear"))
  # Aggregate post ATT (rel_t >= 0) via summary(agg = "att")
  att_tw <- summary(m_tw, agg = "att")
  att_ry <- summary(m_ry, agg = "att")
  cat(sprintf("SunAb ATT [%s]: TWFE = %.3f (SE=%.3f, p=%.4f) | RegionYear = %.3f (SE=%.3f, p=%.4f)\n",
              y, coef(att_tw)[1], se(att_tw)[1], pvalue(att_tw)[1],
              coef(att_ry)[1], se(att_ry)[1], pvalue(att_ry)[1]))
}
write_csv(bind_rows(sa_ry), file.path(out_dir, "hunt11_f4_sunab_twfe_vs_regionyear.csv"))

# 4B: LOSO (Leave-One-State-Out) across ALL Discovery states for our 5 strongest candidate findings!
states_39 <- sort(unique(panel$State[panel$BothChambers]))
loso_rows <- list()

for (st_drop in states_39) {
  d_sub <- panel %>% filter(State != st_drop, BothChambers)
  es_sub <- es_df %>% filter(State != st_drop)

  # Hit 1: Horse-race ChamberMedian vs MajorityMedian on Statutory_6 (TWFE)
  m1 <- feols(Statutory_6 ~ ChamberMedian + MajorityMedian | State + Year, data = d_sub, cluster = ~State)
  # Hit 2: Horse-race ChamberMedian vs MajorityMedian on climate_irt (StateTrend, lag1)
  m2 <- feols(climate_irt ~ ChamberMedian_lag1 + MajorityMedian_lag1 | State + Year + State[Year], data = d_sub, cluster = ~State)
  # Hit 3: NAC Cult_c * Maj_c on Statutory_6 (RegionYear)
  m3 <- feols(Statutory_6 ~ Cult_c * Maj_c | State + CensusRegion^Year, data = d_sub, cluster = ~State)
  # Hit 4: CPG Polar_c * Maj_c on climate_irt (RegionYear)
  m4 <- feols(climate_irt ~ Polar_c * Maj_c + Chamb_c | State + CensusRegion^Year, data = d_sub, cluster = ~State)
  # Hit 5: Sun-Abraham ATT on VolExec_Diff6 (TWFE) and Statutory_6 (TWFE)
  m5_diff <- tryCatch(summary(feols(VolExec_Diff6 ~ sunab(cohort_rep, Year, ref.p = -1) | State + Year, data = es_sub, cluster = ~State), agg = "att"), error = function(e) NULL)
  m5_stat <- tryCatch(summary(feols(Statutory_6 ~ sunab(cohort_rep, Year, ref.p = -1) | State + Year, data = es_sub, cluster = ~State), agg = "att"), error = function(e) NULL)
  # Hit 6: w_gg_rr_21 == 1 (Voluntary GHG registry) on PartyDiffs (TWFE)
  m6 <- feols(I(w_gg_rr_21 == 1) ~ PartyDiffs | State + Year, data = d_sub, cluster = ~State)

  loso_rows[[length(loso_rows) + 1]] <- tibble(
    dropped_state = st_drop,
    H1_Chamb_Stat6_b = coef(m1)["ChamberMedian"], H1_Chamb_Stat6_p = pvalue(m1)["ChamberMedian"],
    H1_Maj_Stat6_b   = coef(m1)["MajorityMedian"], H1_Maj_Stat6_p = pvalue(m1)["MajorityMedian"],
    H2_ChambL1_IRT_b = coef(m2)["ChamberMedian_lag1"], H2_ChambL1_IRT_p = pvalue(m2)["ChamberMedian_lag1"],
    H3_CultxMaj_Stat6_b = coef(m3)["Cult_c:Maj_c"], H3_CultxMaj_Stat6_p = pvalue(m3)["Cult_c:Maj_c"],
    H4_PolarxMaj_IRT_b  = coef(m4)["Polar_c:Maj_c"], H4_PolarxMaj_IRT_p = pvalue(m4)["Polar_c:Maj_c"],
    H5_SunAb_Diff6_b = if (!is.null(m5_diff)) coef(m5_diff)[1] else NA_real_,
    H5_SunAb_Diff6_p = if (!is.null(m5_diff)) pvalue(m5_diff)[1] else NA_real_,
    H5_SunAb_Stat6_b = if (!is.null(m5_stat)) coef(m5_stat)[1] else NA_real_,
    H5_SunAb_Stat6_p = if (!is.null(m5_stat)) pvalue(m5_stat)[1] else NA_real_,
    H6_Polar_VolGHG_b = coef(m6)["PartyDiffs"], H6_Polar_VolGHG_p = pvalue(m6)["PartyDiffs"]
  )
}
loso_df <- bind_rows(loso_rows)
write_csv(loso_df, file.path(out_dir, "hunt11_f4_loso_all_hits.csv"))

cat("\n=== FORENSICS 4B: LOSO STABILITY SUMMARY (39 Discovery States) ===\n")
loso_summary <- tibble(
  hit = c("H1_Chamb_Stat6", "H2_ChambL1_IRT_Trend", "H3_CultxMaj_Stat6_RY", "H4_PolarxMaj_IRT_RY",
          "H5_SunAb_Diff6_ATT", "H5_SunAb_Stat6_ATT", "H6_Polar_VolGHG_TWFE"),
  min_b = c(min(loso_df$H1_Chamb_Stat6_b), min(loso_df$H2_ChambL1_IRT_b), min(loso_df$H3_CultxMaj_Stat6_b),
            min(loso_df$H4_PolarxMaj_IRT_b), min(loso_df$H5_SunAb_Diff6_b, na.rm=T), min(loso_df$H5_SunAb_Stat6_b, na.rm=T),
            min(loso_df$H6_Polar_VolGHG_b)),
  max_b = c(max(loso_df$H1_Chamb_Stat6_b), max(loso_df$H2_ChambL1_IRT_b), max(loso_df$H3_CultxMaj_Stat6_b),
            max(loso_df$H4_PolarxMaj_IRT_b), max(loso_df$H5_SunAb_Diff6_b, na.rm=T), max(loso_df$H5_SunAb_Stat6_b, na.rm=T),
            max(loso_df$H6_Polar_VolGHG_b)),
  max_p = c(max(loso_df$H1_Chamb_Stat6_p), max(loso_df$H2_ChambL1_IRT_p), max(loso_df$H3_CultxMaj_Stat6_p),
            max(loso_df$H4_PolarxMaj_IRT_p), max(loso_df$H5_SunAb_Diff6_p, na.rm=T), max(loso_df$H5_SunAb_Stat6_p, na.rm=T),
            max(loso_df$H6_Polar_VolGHG_p)),
  pct_p_lt_05 = 100 * c(mean(loso_df$H1_Chamb_Stat6_p < .05), mean(loso_df$H2_ChambL1_IRT_p < .05),
                        mean(loso_df$H3_CultxMaj_Stat6_p < .05), mean(loso_df$H4_PolarxMaj_IRT_p < .05),
                        mean(loso_df$H5_SunAb_Diff6_p < .05, na.rm=T), mean(loso_df$H5_SunAb_Stat6_p < .05, na.rm=T),
                        mean(loso_df$H6_Polar_VolGHG_p < .05))
)
print(loso_summary, width = 140)
