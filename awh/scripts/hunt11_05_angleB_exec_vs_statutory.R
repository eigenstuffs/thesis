# ==============================================================================
# Wave-3 Hunter 11: Angle B — Executive-Order & Voluntary Substitution vs. Statutory Mandates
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
# PART B1: Core Substitution Matrix — Levels, Shares, and Annual Adoptions
# ==============================================================================
outcomes_b <- c("VolExec_6", "VolExec_7_withCAP", "PureExecPlan_3", "PureVoluntary_4",
                "Statutory_6", "Statutory_Broad", "VolExec_Share6", "VolExec_Diff6",
                "Adopt_VolExec_Count", "Adopt_Stat_Count")

# Institutional RHS specs:
# 1. LegControl: UnifiedRep_SM + SplitLeg_SM (UnifiedDem_SM is omitted baseline!)
# 2. SplitLeg_SM alone (Divided vs Unified Legislature)
# 3. PartyDiffs (Polarization)
# 4. PartyDistance
# 5. MajorityMedian + ChamberMedian
rhs_specs <- list(
  LegControl    = "UnifiedRep_SM + SplitLeg_SM",
  LegControl_L1 = "UnifiedRep_SM_lag1 + SplitLeg_SM_lag1",
  SplitOnly     = "SplitLeg_SM",
  PartyDiffs    = "PartyDiffs",
  PartyDist     = "PartyDistance",
  MajAndChamb   = "MajorityMedian + ChamberMedian"
)

b1_results <- list()
for (y in outcomes_b) {
  for (rname in names(rhs_specs)) {
    rhs <- rhs_specs[[rname]]
    df_y <- panel %>% filter(!is.na(.data[[y]]), BothChambers)
    bp_y <- bp_df %>% filter(!is.na(.data[[y]]), BothChambers)

    for (sp in c("TWFE", "RegionYear", "StateTrend", "BorderPair72")) {
      if (sp == "BorderPair72") {
        mod <- feols(as.formula(paste0(y, " ~ ", rhs, " | State + PairID^Year")), data = bp_y, cluster = ~State + PairID)
      } else {
        fe_rhs <- switch(sp, TWFE = "State + Year", RegionYear = "State + CensusRegion^Year", StateTrend = "State + Year + State[Year]")
        mod <- feols(as.formula(paste0(y, " ~ ", rhs, " | ", fe_rhs)), data = df_y, cluster = ~State)
      }
      b1_results[[length(b1_results) + 1]] <- extract_fe(mod, list(outcome = y, rhs = rname, spec = sp))
    }
  }
}

b1_df <- bind_rows(b1_results)
write_csv(b1_df, file.path(out_dir, "hunt11_angleB1_exec_vs_statutory.csv"))

cat("=== ANGLE B1: Voluntary/Exec vs Statutory Mandates (TWFE & RegionYear) ===\n")
b1_df %>%
  filter(spec %in% c("TWFE", "RegionYear"), rhs %in% c("LegControl", "PartyDiffs", "MajAndChamb")) %>%
  select(outcome, rhs, spec, term, est, se, t, p, n) %>%
  print(n = 120, width = 160)

# ==============================================================================
# PART B2: Item-by-Item Level 1 (Voluntary/Exec) vs Level >= 2 (Statutory)
# ==============================================================================
ordinal_items <- c("w_ghg_targets_21", "w_ee_21", "w4_environment_state_rps_21",
                   "w_gg_rr_21", "w_mgpo_21", "w_complete_streets_21")

b2_results <- list()
for (item in ordinal_items) {
  df_i <- panel %>%
    filter(BothChambers, !is.na(.data[[item]])) %>%
    mutate(
      lvl1_only = as.integer(.data[[item]] == 1),
      lvl2_plus = as.integer(.data[[item]] >= 2),
      any_pol   = as.integer(.data[[item]] >= 1)
    )
  for (dv in c("lvl1_only", "lvl2_plus")) {
    for (rname in c("LegControl", "PartyDiffs", "MajAndChamb")) {
      rhs <- rhs_specs[[rname]]
      mod <- feols(as.formula(paste0(dv, " ~ ", rhs, " | State + Year")), data = df_i, cluster = ~State)
      b2_results[[length(b2_results) + 1]] <- extract_fe(mod, list(item = item, level = dv, rhs = rname, spec = "TWFE"))
      mod_ry <- feols(as.formula(paste0(dv, " ~ ", rhs, " | State + CensusRegion^Year")), data = df_i, cluster = ~State)
      b2_results[[length(b2_results) + 1]] <- extract_fe(mod_ry, list(item = item, level = dv, rhs = rname, spec = "RegionYear"))
    }
  }
}
# Also add climate_action_plan_21 (pure plan, binary 0/1)
df_cap <- panel %>% filter(BothChambers, !is.na(climate_action_plan_21))
for (rname in c("LegControl", "PartyDiffs", "MajAndChamb")) {
  rhs <- rhs_specs[[rname]]
  b2_results[[length(b2_results) + 1]] <- extract_fe(
    feols(as.formula(paste0("climate_action_plan_21 ~ ", rhs, " | State + Year")), data = df_cap, cluster = ~State),
    list(item = "climate_action_plan_21", level = "lvl1_plan", rhs = rname, spec = "TWFE"))
  b2_results[[length(b2_results) + 1]] <- extract_fe(
    feols(as.formula(paste0("climate_action_plan_21 ~ ", rhs, " | State + CensusRegion^Year")), data = df_cap, cluster = ~State),
    list(item = "climate_action_plan_21", level = "lvl1_plan", rhs = rname, spec = "RegionYear"))
}

b2_df <- bind_rows(b2_results)
write_csv(b2_df, file.path(out_dir, "hunt11_angleB2_item_by_item.csv"))

cat("\n=== ANGLE B2: Item-by-Item Level 1 (Exec/Vol) vs Level >= 2 (Statutory) [TWFE] ===\n")
b2_df %>%
  filter(spec == "TWFE", rhs %in% c("LegControl", "PartyDiffs")) %>%
  select(item, level, rhs, term, est, se, t, p) %>%
  print(n = 80, width = 150)

# ==============================================================================
# PART B3: Lead-1 & Lead-2 Pre-Trends + Sun-Abraham Event Study for Rep Takeover & SplitLeg
# ==============================================================================
b3_leads <- list()
for (y in c("VolExec_6", "VolExec_7_withCAP", "PureExecPlan_3", "Statutory_6", "VolExec_Share6", "VolExec_Diff6")) {
  df_y <- panel %>% filter(!is.na(.data[[y]]), BothChambers)
  # Lead test for UnifiedRep & SplitLeg
  m_leg <- feols(as.formula(paste0(y, " ~ UnifiedRep_SM + UnifiedRep_SM_lead1 + UnifiedRep_SM_lead2 + SplitLeg_SM + SplitLeg_SM_lead1 + SplitLeg_SM_lead2 | State + Year")),
                 data = df_y, cluster = ~State)
  b3_leads[[length(b3_leads) + 1]] <- extract_fe(m_leg, list(outcome = y, test = "Leads_LegControl"))

  # Lead test for PartyDiffs
  m_pol <- feols(as.formula(paste0(y, " ~ PartyDiffs + PartyDiffs_lead1 + PartyDiffs_lead2 | State + Year")),
                 data = df_y, cluster = ~State)
  b3_leads[[length(b3_leads) + 1]] <- extract_fe(m_pol, list(outcome = y, test = "Leads_PartyDiffs"))
}
b3_leads_df <- bind_rows(b3_leads)
write_csv(b3_leads_df, file.path(out_dir, "hunt11_angleB3_lead_placebos.csv"))

cat("\n=== ANGLE B3: Lead-1 / Lead-2 Pre-Trends ===\n")
print(b3_leads_df %>% select(outcome, test, term, est, se, t, p), n = 60, width = 140)

# Sun-Abraham event study: First transition into UnifiedRep_SM (among states NOT UnifiedRep in 1997/1998)
# Identify clean cohort of first UnifiedRep transition after 1998 (1999-2016)
panel_98 <- panel %>% filter(Year >= 1998, BothChambers)
always_rep <- panel_98 %>% group_by(State) %>% summarise(first_rep = first(UnifiedRep_SM[order(Year)]), .groups="drop") %>%
  filter(first_rep == 1) %>% pull(State)

first_rep_yr <- panel_98 %>%
  filter(!(State %in% always_rep)) %>%
  group_by(State) %>%
  summarise(cohort_rep = ifelse(any(UnifiedRep_SM == 1), min(Year[UnifiedRep_SM == 1]), 10000L), .groups = "drop")

cat("\nSun-Abraham Rep Takeover Cohorts (excluding always-Rep in 1998):\n")
print(table(first_rep_yr$cohort_rep))

es_df <- panel_98 %>%
  filter(!(State %in% always_rep)) %>%
  left_join(first_rep_yr, by = "State")

b3_sunab <- list()
for (y in c("VolExec_6", "VolExec_7_withCAP", "PureExecPlan_3", "Statutory_6", "VolExec_Diff6", "climate_irt")) {
  sub <- es_df %>% filter(!is.na(.data[[y]]))
  mod_sa <- tryCatch(
    feols(as.formula(paste0(y, " ~ sunab(cohort_rep, Year, ref.p = -1) | State + Year")), data = sub, cluster = ~State),
    error = function(e) NULL
  )
  if (!is.null(mod_sa)) {
    b3_sunab[[length(b3_sunab) + 1]] <- extract_fe(mod_sa, list(outcome = y, estimator = "sunab_RepTakeover"))
  }
}
b3_sunab_df <- bind_rows(b3_sunab)
write_csv(b3_sunab_df, file.path(out_dir, "hunt11_angleB3_sunab_rep_takeover.csv"))

cat("\n=== ANGLE B3: Sun-Abraham Event Study (First Rep Takeover, rel_t in -4..+5) ===\n")
b3_sunab_df %>%
  mutate(rel_t = as.integer(gsub("Year::", "", term))) %>%
  filter(rel_t >= -4, rel_t <= 5) %>%
  select(outcome, rel_t, est, se, t, p) %>%
  print(n = 80, width = 120)
