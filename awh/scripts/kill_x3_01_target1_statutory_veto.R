# ==============================================================================
# Kill-Tester X3: Target 1 (X3a) — Statutory Veto / Voluntary Ceiling
# Hostile Reviewer 2 Out-of-Sample Kill Tests across Discovery 39, Holdout A 10,
# Holdout B (2017-2020), Full 49 Bicameral States, and All 101 Bicameral Border Pairs
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(sensemakr)
  library(tibble)
})
setFixest_notes(FALSE)

work_dir  <- getwd()
cache_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
out_dir   <- file.path(work_dir, "awh/outputs")

panel <- readRDS(file.path(out_dir, "kill_x3_full_panel.rds"))
borders_all <- read_csv(file.path(cache_dir, "state_borders.csv"), show_col_types = FALSE)
holdout_a_states <- sort(unique(panel$State[panel$is_HoldoutA]))

# Bicameral border pair subsets (strictly excluding NE)
bp_all101  <- borders_all %>% filter(State1 != "NE", State2 != "NE")
bp_disc66  <- bp_all101 %>% filter(!(State1 %in% holdout_a_states), !(State2 %in% holdout_a_states))
bp_hoA35   <- bp_all101 %>% filter((State1 %in% holdout_a_states) | (State2 %in% holdout_a_states))
stopifnot(nrow(bp_all101) == 101, nrow(bp_disc66) == 66, nrow(bp_hoA35) == 35)

ord6 <- c("w_ghg_targets_21", "w_ee_21", "w4_environment_state_rps_21",
          "w_gg_rr_21", "w_mgpo_21", "w_complete_streets_21")

extract_fe <- function(mod, label_list) {
  if (is.null(mod)) return(tibble())
  ct <- tryCatch(coeftable(mod), error = function(e) NULL)
  if (is.null(ct) || nrow(ct) == 0) return(tibble())
  tibble(
    term = rownames(ct),
    est  = as.numeric(ct[, 1]),
    se   = as.numeric(ct[, 2]),
    t    = as.numeric(ct[, 3]),
    p    = as.numeric(ct[, 4]),
    n    = as.integer(nobs(mod))
  ) %>% bind_cols(as_tibble(label_list))
}

# ==============================================================================
# PART 1.1: EXACT TRANSITION MATRIX OUT OF SAMPLE
# ==============================================================================
# Build item-year transition table across all 49 bicameral states, 1993-2020
trans_long <- bind_rows(lapply(ord6, function(item) {
  panel %>%
    filter(is_Bicameral) %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(prev = lag(.data[[item]], 1), curr = .data[[item]]) %>%
    ungroup() %>%
    filter(BothChambers, !is.na(prev), !is.na(curr)) %>%
    mutate(
      item = item,
      LegRegime = case_when(
        UnifiedDem_SM == 1 ~ "UnifiedDem",
        SplitLeg_SM   == 1 ~ "SplitLeg",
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
    select(State, Year, CensusRegion, is_HoldoutA, is_Discovery, is_HoldoutB,
           is_REDMAP2011, is_CensusSouth, is_Confederacy,
           item, LegRegime, prev, curr, trans_type,
           UnifiedRep_SM, SplitLeg_SM, UnifiedDem_SM,
           ChamberMedian, MajorityMedian, PartyDiffs,
           mass_cult_con_est, mass_econ_con_est, climate_irt, climate_irt_lag1, AnyOf6_lag1)
}))

split_defs <- list(
  Disc39_93_16     = trans_long %>% filter(is_Discovery, Year <= 2016),
  HoldoutA10_93_16 = trans_long %>% filter(is_HoldoutA,  Year <= 2016),
  HoldoutA10_93_20 = trans_long %>% filter(is_HoldoutA,  Year <= 2020),
  HoldoutB_17_20   = trans_long %>% filter(Year >= 2017, Year <= 2020),
  HoldoutB_Disc39  = trans_long %>% filter(is_Discovery, Year >= 2017, Year <= 2020),
  Full49_93_18     = trans_long %>% filter(Year <= 2018),
  Full49_93_20     = trans_long %>% filter(Year <= 2020)
)

trans_matrix <- bind_rows(lapply(names(split_defs), function(sp) {
  d <- split_defs[[sp]]
  d %>%
    group_by(LegRegime) %>%
    summarise(
      split = sp,
      n_states = n_distinct(State),
      n_at_0 = sum(prev == 0),
      n_at_1 = sum(prev == 1),
      n_at_2 = sum(prev >= 2),
      c_0_to_1 = sum(trans_type == "Adopt_0_to_1_VolExec"),
      c_0_to_2 = sum(trans_type == "Adopt_0_to_2_Statutory"),
      c_1_to_2 = sum(trans_type == "Upgrade_1_to_2_Escalate"),
      c_2_to_1 = sum(trans_type == "Downgrade_2_to_1_VolExec"),
      c_2_to_0 = sum(trans_type == "Repeal_2_to_0"),
      c_1_to_0 = sum(trans_type == "Repeal_1_to_0"),
      rate_0_to_1_pct = ifelse(n_at_0 > 0, 100 * c_0_to_1 / n_at_0, NA_real_),
      rate_0_to_2_pct = ifelse(n_at_0 > 0, 100 * c_0_to_2 / n_at_0, NA_real_),
      rate_1_to_2_pct = ifelse(n_at_1 > 0, 100 * c_1_to_2 / n_at_1, NA_real_),
      rate_rollback_from2_pct = ifelse(n_at_2 > 0, 100 * (c_2_to_1 + c_2_to_0) / n_at_2, NA_real_),
      vol_share_new_adopt = ifelse((c_0_to_1 + c_0_to_2) > 0, c_0_to_1 / (c_0_to_1 + c_0_to_2), NA_real_),
      .groups = "drop"
    ) %>%
    select(split, LegRegime, everything())
}))
write_csv(trans_matrix, file.path(out_dir, "kill_x3_1_1_transition_matrix.csv"))

cat("=== 1.1 EXACT TRANSITION MATRIX ACROSS ALL SPLITS ===\n")
print(trans_matrix %>% select(split, LegRegime, n_at_0, c_0_to_1, c_0_to_2, rate_0_to_1_pct, rate_0_to_2_pct,
                              n_at_1, c_1_to_2, rate_1_to_2_pct, c_2_to_1, c_2_to_0, vol_share_new_adopt),
      n = 30, width = 180)

# Fisher's exact tests on New Adoption Mix (Voluntary vs Statutory) and 0->2 rate differences
fisher_tbl <- bind_rows(lapply(names(split_defs), function(sp) {
  d <- split_defs[[sp]]
  tab <- d %>% filter(prev == 0) %>%
    group_by(LegRegime) %>%
    summarise(n0 = n(), v = sum(curr == 1), s = sum(curr >= 2), .groups = "drop")
  get_row <- function(r) {
    x <- tab %>% filter(LegRegime == r)
    if (nrow(x) == 0) c(0, 0, 0) else c(x$n0, x$v, x$s)
  }
  dem <- get_row("UnifiedDem"); spl <- get_row("SplitLeg"); rep <- get_row("UnifiedRep")
  p_mix_rep <- if ((dem[2]+dem[3]) > 0 && (rep[2]+rep[3]) > 0) fisher.test(matrix(c(dem[2], dem[3], rep[2], rep[3]), nrow = 2))$p.value else NA_real_
  p_mix_spl <- if ((dem[2]+dem[3]) > 0 && (spl[2]+spl[3]) > 0) fisher.test(matrix(c(dem[2], dem[3], spl[2], spl[3]), nrow = 2))$p.value else NA_real_
  p_stat_rep <- if (dem[1] > 0 && rep[1] > 0) fisher.test(matrix(c(dem[3], dem[1]-dem[3], rep[3], rep[1]-rep[3]), nrow = 2))$p.value else NA_real_
  p_vol_rep  <- if (dem[1] > 0 && rep[1] > 0) fisher.test(matrix(c(dem[2], dem[1]-dem[2], rep[2], rep[1]-rep[2]), nrow = 2))$p.value else NA_real_
  tibble(split = sp, p_fisher_mix_RepVsDem = p_mix_rep, p_fisher_mix_SplitVsDem = p_mix_spl,
         p_fisher_stat02_RepVsDem = p_stat_rep, p_fisher_vol01_RepVsDem = p_vol_rep)
}))
write_csv(fisher_tbl, file.path(out_dir, "kill_x3_1_1_transition_fisher.csv"))
cat("\nFisher exact tests on Transition Matrix:\n")
print(fisher_tbl, width = 140)

# List all 1->2 escalations and rollbacks in Full 49 (1993-2020)
events_12_roll <- trans_long %>%
  filter(trans_type %in% c("Upgrade_1_to_2_Escalate", "Downgrade_2_to_1_VolExec", "Repeal_2_to_0", "Repeal_1_to_0")) %>%
  select(State, is_HoldoutA, Year, item, LegRegime, prev, curr, trans_type) %>%
  arrange(trans_type, Year, State)
write_csv(events_12_roll, file.path(out_dir, "kill_x3_1_1_escalation_and_rollback_events.csv"))

# ==============================================================================
# PART 1.2: STACKED HAZARD DIFFERENCE-IN-SLOPES (LPM, LOGIT, POISSON, BORDERS, CONTROLS, POOLING, LOSO, LORO, LOPO, RI, SENSEMAKR)
# ==============================================================================
haz0_base <- trans_long %>%
  filter(prev == 0) %>%
  mutate(go_vol = as.integer(curr == 1), go_stat = as.integer(curr >= 2))

haz0_stacked <- bind_rows(
  haz0_base %>% mutate(is_Stat = 0L, adopt = go_vol),
  haz0_base %>% mutate(is_Stat = 1L, adopt = go_stat)
)

run_stacked_suite <- function(df_st, split_name) {
  out <- list()
  # 1. TWFE
  out[[1]] <- extract_fe(tryCatch(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + Year^is_Stat + item^is_Stat,
                                        data = df_st, cluster = ~State), error = function(e) NULL),
                         list(split = split_name, model = "LPM", spec = "TWFE"))
  # 2. Region x Year
  out[[2]] <- extract_fe(tryCatch(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat,
                                        data = df_st, cluster = ~State), error = function(e) NULL),
                         list(split = split_name, model = "LPM", spec = "RegionYear"))
  # 3. Policy x Year
  out[[3]] <- extract_fe(tryCatch(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + item^Year^is_Stat,
                                        data = df_st, cluster = ~State), error = function(e) NULL),
                         list(split = split_name, model = "LPM", spec = "PolicyYear"))
  # 4. Region x Year + Policy x Year
  out[[4]] <- extract_fe(tryCatch(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + CensusRegion^Year^is_Stat + item^Year^is_Stat,
                                        data = df_st, cluster = ~State), error = function(e) NULL),
                         list(split = split_name, model = "LPM", spec = "RegionYear_PolicyYear"))
  # 5. Controls: CW mass_cult + mass_econ + ChamberMedian (interacted with is_Stat) in TWFE & RegionYear
  df_ctrl <- df_st %>% filter(!is.na(mass_cult_con_est), !is.na(mass_econ_con_est), !is.na(ChamberMedian))
  out[[5]] <- extract_fe(tryCatch(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM + mass_cult_con_est + mass_econ_con_est + ChamberMedian) |
                                          State^is_Stat + Year^is_Stat + item^is_Stat,
                                        data = df_ctrl, cluster = ~State), error = function(e) NULL),
                         list(split = split_name, model = "LPM", spec = "TWFE_Ctrl_CW_Chamb"))
  out[[6]] <- extract_fe(tryCatch(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM + mass_cult_con_est + mass_econ_con_est + ChamberMedian) |
                                          State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat,
                                        data = df_ctrl, cluster = ~State), error = function(e) NULL),
                         list(split = split_name, model = "LPM", spec = "RegionYear_Ctrl_CW_Chamb"))
  # 6. Controls: CW mass_cult + mass_econ ONLY (without collinear ChamberMedian!)
  out[[7]] <- extract_fe(tryCatch(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM + mass_cult_con_est + mass_econ_con_est) |
                                          State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat,
                                        data = df_ctrl, cluster = ~State), error = function(e) NULL),
                         list(split = split_name, model = "LPM", spec = "RegionYear_Ctrl_CW_Only"))
  # 7. Poisson QMLE (fepois) — TWFE, RegionYear, PolicyYear, and Year+Item FE (no State FE drop)
  out[[8]] <- extract_fe(tryCatch(fepois(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | Year^is_Stat + item^is_Stat,
                                         data = df_st, cluster = ~State), error = function(e) NULL),
                         list(split = split_name, model = "Poisson", spec = "YearItemFE"))
  out[[9]] <- extract_fe(tryCatch(fepois(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + Year^is_Stat + item^is_Stat,
                                         data = df_st, cluster = ~State), error = function(e) NULL),
                         list(split = split_name, model = "Poisson", spec = "TWFE"))
  out[[10]] <- extract_fe(tryCatch(fepois(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat,
                                          data = df_st, cluster = ~State), error = function(e) NULL),
                          list(split = split_name, model = "Poisson", spec = "RegionYear"))
  out[[11]] <- extract_fe(tryCatch(fepois(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM + mass_cult_con_est + mass_econ_con_est + ChamberMedian) |
                                            State^is_Stat + Year^is_Stat + item^is_Stat,
                                          data = df_ctrl, cluster = ~State), error = function(e) NULL),
                          list(split = split_name, model = "Poisson", spec = "TWFE_Ctrl_CW_Chamb"))
  # 8. Logit (feglm binomial) — Year+Item FE and TWFE
  out[[12]] <- extract_fe(tryCatch(feglm(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | Year^is_Stat + item^is_Stat,
                                         data = df_st, family = "binomial", cluster = ~State), error = function(e) NULL),
                          list(split = split_name, model = "Logit", spec = "YearItemFE"))
  out[[13]] <- extract_fe(tryCatch(feglm(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + Year^is_Stat + item^is_Stat,
                                         data = df_st, family = "binomial", cluster = ~State), error = function(e) NULL),
                          list(split = split_name, model = "Logit", spec = "TWFE"))
  out[[14]] <- extract_fe(tryCatch(feglm(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM + mass_cult_con_est + mass_econ_con_est + ChamberMedian) |
                                           Year^is_Stat + item^is_Stat,
                                         data = df_ctrl, family = "binomial", cluster = ~State), error = function(e) NULL),
                          list(split = split_name, model = "Logit", spec = "YearItemFE_Ctrl_CW_Chamb"))
  bind_rows(out)
}

haz_suite <- bind_rows(
  run_stacked_suite(haz0_stacked %>% filter(is_Discovery, Year <= 2016), "Disc39_93_16"),
  run_stacked_suite(haz0_stacked %>% filter(is_HoldoutA,  Year <= 2016), "HoldoutA10_93_16"),
  run_stacked_suite(haz0_stacked %>% filter(is_HoldoutA,  Year <= 2020), "HoldoutA10_93_20"),
  run_stacked_suite(haz0_stacked %>% filter(Year >= 2017, Year <= 2020), "HoldoutB_17_20"),
  run_stacked_suite(haz0_stacked %>% filter(Year <= 2018),               "Full49_93_18"),
  run_stacked_suite(haz0_stacked %>% filter(Year <= 2020),               "Full49_93_20")
)

# Border-pair stacked hazards: 66 Discovery bicameral pairs (93-16), 35 Holdout-A pairs (93-20), 101 Full bicameral pairs (93-20)
run_bp_haz <- function(bp_tbl, haz_df, label) {
  d_bp <- bind_rows(
    bp_tbl %>% select(PairID, State = State1),
    bp_tbl %>% select(PairID, State = State2)
  ) %>% left_join(haz_df, by = "State", relationship = "many-to-many")
  bind_rows(
    extract_fe(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + PairID^Year^is_Stat + item^is_Stat,
                     data = d_bp, cluster = ~State + PairID),
               list(split = label, model = "LPM", spec = "BorderPair_PairYear")),
    extract_fe(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM + mass_cult_con_est + mass_econ_con_est) |
                       State^is_Stat + PairID^Year^is_Stat + item^is_Stat,
                     data = d_bp %>% filter(!is.na(mass_cult_con_est), !is.na(mass_econ_con_est)),
                     cluster = ~State + PairID),
               list(split = label, model = "LPM", spec = "BorderPair_PairYear_CtrlCW")),
    extract_fe(tryCatch(fepois(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + PairID^Year^is_Stat + item^is_Stat,
                               data = d_bp, cluster = ~State + PairID), error = function(e) NULL),
               list(split = label, model = "Poisson", spec = "BorderPair_PairYear"))
  )
}

haz_bp_res <- bind_rows(
  run_bp_haz(bp_disc66, haz0_stacked %>% filter(Year <= 2016), "BP66_Disc_93_16"),
  run_bp_haz(bp_hoA35,  haz0_stacked %>% filter(Year <= 2020), "BP35_HoldoutA_93_20"),
  run_bp_haz(bp_all101, haz0_stacked %>% filter(Year <= 2020), "BP101_Full_93_20")
)

haz_all <- bind_rows(haz_suite, haz_bp_res)
write_csv(haz_all, file.path(out_dir, "kill_x3_1_2_stacked_hazard_suite.csv"))

cat("\n=== 1.2 STACKED HAZARD DIFFERENCE-IN-SLOPES (Key Interaction Terms) ===\n")
haz_all %>%
  filter(term %in% c("UnifiedRep_SM", "SplitLeg_SM", "is_Stat:UnifiedRep_SM", "is_Stat:SplitLeg_SM"),
         spec %in% c("TWFE", "RegionYear", "PolicyYear", "RegionYear_Ctrl_CW_Chamb", "RegionYear_Ctrl_CW_Only",
                     "YearItemFE", "BorderPair_PairYear")) %>%
  select(split, model, spec, term, est, se, t, p, n) %>%
  print(n = 120, width = 160)

# Formal Discovery vs Holdout A Pooling Test
pool_res <- bind_rows(
  extract_fe(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) * is_HoldoutA | State^is_Stat + Year^is_Stat + item^is_Stat,
                   data = haz0_stacked %>% filter(Year <= 2016), cluster = ~State),
             list(window = "1993-2016", spec = "TWFE")),
  extract_fe(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) * is_HoldoutA | State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat,
                   data = haz0_stacked %>% filter(Year <= 2016), cluster = ~State),
             list(window = "1993-2016", spec = "RegionYear")),
  extract_fe(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) * is_HoldoutA | State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat,
                   data = haz0_stacked %>% filter(Year <= 2020), cluster = ~State),
             list(window = "1993-2020", spec = "RegionYear"))
)
write_csv(pool_res, file.path(out_dir, "kill_x3_1_2_pooling_disc_vs_holdoutA.csv"))
cat("\n=== Formal Discovery vs Holdout A Pooling Test ===\n")
print(pool_res %>% filter(grepl("is_HoldoutA", term)) %>% select(window, spec, term, est, se, t, p), n = 20, width = 140)

# 1->2 Escalation Hazard Out of Sample
haz1_base <- trans_long %>% filter(prev == 1) %>% mutate(upgrade = as.integer(curr >= 2))
esc_res <- bind_rows(
  extract_fe(feols(upgrade ~ UnifiedRep_SM + SplitLeg_SM | Year + item, data = haz1_base %>% filter(is_Discovery, Year <= 2016), cluster = ~State),
             list(split = "Disc39_93_16", spec = "YearItemFE")),
  extract_fe(feols(upgrade ~ UnifiedRep_SM + SplitLeg_SM | Year + item, data = haz1_base %>% filter(is_HoldoutA, Year <= 2020), cluster = ~State),
             list(split = "HoldoutA10_93_20", spec = "YearItemFE")),
  extract_fe(feols(upgrade ~ UnifiedRep_SM + SplitLeg_SM | Year + item, data = haz1_base %>% filter(Year <= 2020), cluster = ~State),
             list(split = "Full49_93_20", spec = "YearItemFE")),
  extract_fe(feols(upgrade ~ UnifiedRep_SM + SplitLeg_SM | State + Year + item, data = haz1_base %>% filter(Year <= 2020), cluster = ~State),
             list(split = "Full49_93_20", spec = "TWFE")),
  extract_fe(feols(upgrade ~ UnifiedRep_SM + SplitLeg_SM | State + CensusRegion^Year + item, data = haz1_base %>% filter(Year <= 2020), cluster = ~State),
             list(split = "Full49_93_20", spec = "RegionYear"))
)
write_csv(esc_res, file.path(out_dir, "kill_x3_1_2_escalation_1to2_hazard.csv"))

# 49/49 LOSO, 4/4 LORO, 6/6 LOPO on Full 49 (1993-2020) Stacked Hazard (RegionYear + PolicyYear)
states_49 <- sort(unique(haz0_stacked$State))
loso_haz49 <- bind_rows(lapply(states_49, function(st) {
  m <- feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat,
             data = haz0_stacked %>% filter(State != st), cluster = ~State)
  tibble(dropped_state = st,
         b_StatRep = coef(m)["is_Stat:UnifiedRep_SM"], p_StatRep = pvalue(m)["is_Stat:UnifiedRep_SM"],
         b_StatSpl = coef(m)["is_Stat:SplitLeg_SM"],   p_StatSpl = pvalue(m)["is_Stat:SplitLeg_SM"])
}))
write_csv(loso_haz49, file.path(out_dir, "kill_x3_1_2_loso49_stacked_hazard.csv"))

regions_4 <- sort(unique(haz0_stacked$CensusRegion))
loro_haz4 <- bind_rows(lapply(regions_4, function(rg) {
  m <- feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat,
             data = haz0_stacked %>% filter(CensusRegion != rg), cluster = ~State)
  tibble(dropped_region = rg,
         b_StatRep = coef(m)["is_Stat:UnifiedRep_SM"], se_StatRep = se(m)["is_Stat:UnifiedRep_SM"], p_StatRep = pvalue(m)["is_Stat:UnifiedRep_SM"],
         b_StatSpl = coef(m)["is_Stat:SplitLeg_SM"],   se_StatSpl = se(m)["is_Stat:SplitLeg_SM"],   p_StatSpl = pvalue(m)["is_Stat:SplitLeg_SM"],
         n = nobs(m))
}))
write_csv(loro_haz4, file.path(out_dir, "kill_x3_1_2_loro4_stacked_hazard.csv"))

lopo_haz6 <- bind_rows(lapply(ord6, function(it) {
  m_ry <- feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat,
                data = haz0_stacked %>% filter(item != it), cluster = ~State)
  m_py <- feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + item^Year^is_Stat,
                data = haz0_stacked %>% filter(item != it), cluster = ~State)
  bind_rows(
    tibble(dropped_policy = it, spec = "RegionYear",
           b_StatRep = coef(m_ry)["is_Stat:UnifiedRep_SM"], se_StatRep = se(m_ry)["is_Stat:UnifiedRep_SM"], p_StatRep = pvalue(m_ry)["is_Stat:UnifiedRep_SM"],
           b_StatSpl = coef(m_ry)["is_Stat:SplitLeg_SM"],   se_StatSpl = se(m_ry)["is_Stat:SplitLeg_SM"],   p_StatSpl = pvalue(m_ry)["is_Stat:SplitLeg_SM"],
           n = nobs(m_ry)),
    tibble(dropped_policy = it, spec = "PolicyYear",
           b_StatRep = coef(m_py)["is_Stat:UnifiedRep_SM"], se_StatRep = se(m_py)["is_Stat:UnifiedRep_SM"], p_StatRep = pvalue(m_py)["is_Stat:UnifiedRep_SM"],
           b_StatSpl = coef(m_py)["is_Stat:SplitLeg_SM"],   se_StatSpl = se(m_py)["is_Stat:SplitLeg_SM"],   p_StatSpl = pvalue(m_py)["is_Stat:SplitLeg_SM"],
           n = nobs(m_py))
  )
}))
write_csv(lopo_haz6, file.path(out_dir, "kill_x3_1_2_lopo6_stacked_hazard.csv"))

cat(sprintf("\n49/49 LOSO Stacked Hazard (RegionYear): Stat*Rep range [%.4f, %.4f] max_p=%.6f (%.0f%% p<.05) | Stat*Split range [%.4f, %.4f] max_p=%.6f (%.0f%% p<.05)\n",
            min(loso_haz49$b_StatRep), max(loso_haz49$b_StatRep), max(loso_haz49$p_StatRep), 100*mean(loso_haz49$p_StatRep < 0.05),
            min(loso_haz49$b_StatSpl), max(loso_haz49$b_StatSpl), max(loso_haz49$p_StatSpl), 100*mean(loso_haz49$p_StatSpl < 0.05)))
cat("\n4/4 LORO Stacked Hazard (RegionYear):\n"); print(loro_haz4, width = 140)
cat("\n6/6 LOPO Stacked Hazard (RegionYear & PolicyYear):\n"); print(lopo_haz6, width = 150)

# B = 500 State-Block Randomization Inference (RI) on Full 49 RegionYear Stacked Hazard
set.seed(20261225)
m_obs_ry <- feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat,
                  data = haz0_stacked, cluster = ~State)
obs_b_rep <- coef(m_obs_ry)["is_Stat:UnifiedRep_SM"]
obs_t_rep <- coeftable(m_obs_ry)["is_Stat:UnifiedRep_SM", 3]
obs_b_spl <- coef(m_obs_ry)["is_Stat:SplitLeg_SM"]
obs_t_spl <- coeftable(m_obs_ry)["is_Stat:SplitLeg_SM", 3]

# Build state-year legislative control lookup for clean block permutation across states
leg_traj <- panel %>%
  filter(is_Bicameral) %>%
  select(orig_State = State, Year, UnifiedRep_SM_p = UnifiedRep_SM, SplitLeg_SM_p = SplitLeg_SM)

n_perm <- 500
ri_b_rep <- numeric(n_perm); ri_t_rep <- numeric(n_perm)
ri_b_spl <- numeric(n_perm); ri_t_spl <- numeric(n_perm)
haz_skeleton <- haz0_stacked %>% select(State, Year, CensusRegion, item, is_Stat, adopt)

for (b in seq_len(n_perm)) {
  perm_map <- tibble(State = states_49, orig_State = sample(states_49, length(states_49), replace = FALSE))
  d_perm <- haz_skeleton %>%
    left_join(perm_map, by = "State") %>%
    left_join(leg_traj, by = c("orig_State", "Year")) %>%
    filter(!is.na(UnifiedRep_SM_p), !is.na(SplitLeg_SM_p))
  mb <- feols(adopt ~ is_Stat * (UnifiedRep_SM_p + SplitLeg_SM_p) | State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat,
              data = d_perm, cluster = ~State)
  ct <- coeftable(mb)
  ri_b_rep[b] <- ct["is_Stat:UnifiedRep_SM_p", 1]; ri_t_rep[b] <- ct["is_Stat:UnifiedRep_SM_p", 3]
  ri_b_spl[b] <- ct["is_Stat:SplitLeg_SM_p", 1];   ri_t_spl[b] <- ct["is_Stat:SplitLeg_SM_p", 3]
}

ri_summary <- tibble(
  term = c("is_Stat:UnifiedRep_SM", "is_Stat:SplitLeg_SM"),
  obs_b = as.numeric(c(obs_b_rep, obs_b_spl)),
  obs_t = as.numeric(c(obs_t_rep, obs_t_spl)),
  B = n_perm,
  ri_p_coef_2sided = c((1 + sum(abs(ri_b_rep) >= abs(obs_b_rep), na.rm = TRUE)) / (n_perm + 1),
                       (1 + sum(abs(ri_b_spl) >= abs(obs_b_spl), na.rm = TRUE)) / (n_perm + 1)),
  ri_p_tstat_2sided = c((1 + sum(abs(ri_t_rep) >= abs(obs_t_rep), na.rm = TRUE)) / (n_perm + 1),
                        (1 + sum(abs(ri_t_spl) >= abs(obs_t_spl), na.rm = TRUE)) / (n_perm + 1))
)
write_csv(ri_summary, file.path(out_dir, "kill_x3_1_2_ri500_stacked_hazard.csv"))
cat("\n=== B=500 State-Block Randomization Inference (Full 49 Stacked Hazard RegionYear) ===\n")
print(ri_summary, width = 140)

# sensemakr sensitivity analysis (residualized by State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat)
d_sm <- haz0_stacked %>%
  filter(!is.na(mass_cult_con_est), !is.na(mass_econ_con_est), !is.na(ChamberMedian)) %>%
  mutate(
    x_StatRep   = is_Stat * UnifiedRep_SM,
    x_StatSpl   = is_Stat * SplitLeg_SM,
    x_StatCult  = is_Stat * mass_cult_con_est,
    x_StatEcon  = is_Stat * mass_econ_con_est,
    x_StatChamb = is_Stat * ChamberMedian
  )
# FWL demean all variables on the high-dimensional FEs
fwl_vars <- c("adopt", "UnifiedRep_SM", "SplitLeg_SM", "x_StatRep", "x_StatSpl",
              "mass_cult_con_est", "mass_econ_con_est", "x_StatCult", "x_StatEcon", "ChamberMedian", "x_StatChamb")
d_fwl <- as_tibble(sapply(fwl_vars, function(v) {
  resid(feols(as.formula(paste0(v, " ~ 1 | State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat")), data = d_sm))
}))
lm_fwl <- lm(adopt ~ x_StatRep + x_StatSpl + UnifiedRep_SM + SplitLeg_SM +
               mass_cult_con_est + mass_econ_con_est + x_StatCult + x_StatEcon, data = d_fwl)
sm_rep <- sensemakr(lm_fwl, treatment = "x_StatRep", benchmark_covariates = c("x_StatCult", "x_StatEcon"), kd = 1:3)
sm_spl <- sensemakr(lm_fwl, treatment = "x_StatSpl", benchmark_covariates = c("x_StatCult", "x_StatEcon"), kd = 1:3)
sense_tbl <- tibble(
  treatment = c("is_Stat:UnifiedRep_SM", "is_Stat:SplitLeg_SM"),
  est_fwl = c(sm_rep$sensitivity_stats$estimate, sm_spl$sensitivity_stats$estimate),
  se_ols  = c(sm_rep$sensitivity_stats$se, sm_spl$sensitivity_stats$se),
  r2yd_x  = c(sm_rep$sensitivity_stats$r2yd.x, sm_spl$sensitivity_stats$r2yd.x),
  rv_q1   = c(sm_rep$sensitivity_stats$rv_q, sm_spl$sensitivity_stats$rv_q),
  rv_qa05 = c(sm_rep$sensitivity_stats$rv_qa, sm_spl$sensitivity_stats$rv_qa)
)
write_csv(sense_tbl, file.path(out_dir, "kill_x3_1_2_sensemakr_stacked_hazard.csv"))
cat("\n=== sensemakr Robustness Values (FWL RegionYear Stacked Hazard) ===\n")
print(sense_tbl, width = 140)

# ==============================================================================
# PART 1.3: DYNAMIC EVENT STUDIES (SunAb + Clean-Control LP-DiD) + NO REDMAP + NO SOUTH + LEADS + 6-ITEM LOPO
# ==============================================================================
# Build SunAb & LP-DiD helper
run_sunab_block <- function(df_in, y_vars, label, fe_type = "RegionYear", max_yr = 2018) {
  p98 <- df_in %>% filter(Year >= 1998, Year <= max_yr, BothChambers, is_Bicameral)
  always_rep <- p98 %>% group_by(State) %>%
    summarise(first_rep = first(UnifiedRep_SM[order(Year)]), .groups = "drop") %>%
    filter(first_rep == 1) %>% pull(State)
  first_rep_yr <- p98 %>% filter(!(State %in% always_rep)) %>%
    group_by(State) %>%
    summarise(cohort_rep = ifelse(any(UnifiedRep_SM == 1), min(Year[UnifiedRep_SM == 1]), 10000L), .groups = "drop")
  es_df <- p98 %>% filter(!(State %in% always_rep)) %>% left_join(first_rep_yr, by = "State")
  n_tr_states <- sum(first_rep_yr$cohort_rep < 10000L)
  if (n_tr_states < 3) return(list(dyn = tibble(), agg = tibble()))

  fe_rhs <- ifelse(fe_type == "RegionYear", "State + CensusRegion^Year", "State + Year")
  dyn_out <- list(); agg_out <- list()

  for (y in y_vars) {
    sub <- es_df %>% filter(!is.na(.data[[y]]))
    m_dyn <- tryCatch(feols(as.formula(paste0(y, " ~ sunab(cohort_rep, Year, ref.p = -1) | ", fe_rhs)),
                            data = sub, cluster = ~State), error = function(e) NULL)
    if (!is.null(m_dyn)) {
      ct_d <- extract_fe(m_dyn, list(sample = label, outcome = y, spec = fe_type, n_tr_states = n_tr_states)) %>%
        mutate(rel_t = suppressWarnings(as.integer(gsub("Year::", "", term))))
      dyn_out[[length(dyn_out) + 1]] <- ct_d

      # Pre-trend joint Wald test for h = -4..-2
      pre_terms <- rownames(coeftable(m_dyn))[rownames(coeftable(m_dyn)) %in% c("Year::-4", "Year::-3", "Year::-2")]
      pre_p <- if (length(pre_terms) > 0) {
        tryCatch(wald(m_dyn, keep = paste0("^(", paste(pre_terms, collapse = "|"), ")$"))$p, error = function(e) NA_real_)
      } else NA_real_

      # Balanced window post05 (0..5) & full ATT
      m_bin <- tryCatch(feols(as.formula(paste0(y, " ~ sunab(cohort_rep, Year, ref.p = -1, bin.rel = list('post05' = 0:5)) | ", fe_rhs)),
                              data = sub, cluster = ~State), error = function(e) NULL)
      att_full <- tryCatch(summary(m_dyn, agg = "att"), error = function(e) NULL)
      b_p05 <- se_p05 <- p_p05 <- NA_real_
      if (!is.null(m_bin)) {
        ctb <- coeftable(m_bin); idx <- grep("post05", rownames(ctb))[1]
        if (!is.na(idx)) { b_p05 <- ctb[idx, 1]; se_p05 <- ctb[idx, 2]; p_p05 <- ctb[idx, 4] }
      }
      agg_out[[length(agg_out) + 1]] <- tibble(
        sample = label, outcome = y, spec = fe_type, n_tr_states = n_tr_states, n_obs = nobs(m_dyn),
        post05_est = b_p05, post05_se = se_p05, post05_p = p_p05,
        att_est = if (!is.null(att_full)) coef(att_full)[1] else NA_real_,
        att_se  = if (!is.null(att_full)) se(att_full)[1] else NA_real_,
        att_p   = if (!is.null(att_full)) pvalue(att_full)[1] else NA_real_,
        pretrend_wald_p = pre_p
      )
    }
  }
  list(dyn = bind_rows(dyn_out), agg = bind_rows(agg_out))
}

run_lpdid <- function(df_in, treat_var, y_vars, label, horizons = c(-4, -3, -2, 0, 1, 2, 3, 4, 5), fe_type = "RegionYear", max_yr = 2018) {
  df2 <- df_in %>%
    filter(Year >= 1998, Year <= max_yr, BothChambers, is_Bicameral) %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(tr = .data[[treat_var]], tr_prev = lag(tr, 1),
           sw = as.integer(!is.na(tr) & !is.na(tr_prev) & tr == 1 & tr_prev == 0)) %>%
    ungroup()
  out <- list()
  for (y in y_vars) {
    for (h in horizons) {
      dh <- df2 %>%
        group_by(State) %>%
        mutate(
          y_base = lag(.data[[y]], 1),
          y_h    = if (h >= 0) lead(.data[[y]], h) else lag(.data[[y]], abs(h)),
          dy     = y_h - y_base,
          future_tr = if (h >= 0) {
            sapply(seq_along(tr), function(idx) any(tr[idx:min(length(tr), idx + h)] == 1, na.rm = TRUE))
          } else { tr == 1 },
          is_clean_ctrl = (!is.na(tr_prev) & tr_prev == 0 & !future_tr),
          is_treated    = (sw == 1)
        ) %>%
        ungroup() %>%
        filter((is_treated | is_clean_ctrl), !is.na(dy))
      if (sum(dh$is_treated) < 3) next
      fe_rhs <- ifelse(fe_type == "RegionYear", "CensusRegion^Year", "Year")
      mod <- tryCatch(feols(as.formula(paste0("dy ~ is_treated | ", fe_rhs)), data = dh, cluster = ~State), error = function(e) NULL)
      out[[length(out) + 1]] <- extract_fe(mod, list(sample = label, treat = treat_var, outcome = y, h = h, spec = fe_type,
                                                     n_treated = sum(dh$is_treated)))
    }
  }
  bind_rows(out)
}

es_y6 <- c("Statutory_6", "VolExec_6", "VolExec_Diff6", "climate_irt")
es_y5 <- c("Statutory_5", "VolExec_5", "VolExec_Diff5", "climate_irt")

sa_runs <- list(
  run_sunab_block(panel %>% filter(is_Discovery),            es_y6, "Disc39_98_16",         "TWFE",       2016),
  run_sunab_block(panel %>% filter(is_Discovery),            es_y6, "Disc39_98_16",         "RegionYear", 2016),
  run_sunab_block(panel %>% filter(is_HoldoutA),             es_y6, "HoldoutA10_98_18",     "TWFE",       2018),
  run_sunab_block(panel %>% filter(is_HoldoutA),             es_y5, "HoldoutA10_98_20_5it", "TWFE",       2020),
  run_sunab_block(panel,                                     es_y6, "Full49_98_18",         "TWFE",       2018),
  run_sunab_block(panel,                                     es_y6, "Full49_98_18",         "RegionYear", 2018),
  run_sunab_block(panel,                                     es_y5, "Full49_98_20_5it",     "TWFE",       2020),
  run_sunab_block(panel,                                     es_y5, "Full49_98_20_5it",     "RegionYear", 2020),
  run_sunab_block(panel %>% filter(!is_REDMAP2011),          es_y6, "Full49_NoREDMAP11",    "TWFE",       2018),
  run_sunab_block(panel %>% filter(!is_REDMAP2011),          es_y6, "Full49_NoREDMAP11",    "RegionYear", 2018),
  run_sunab_block(panel %>% filter(!is_CensusSouth),         es_y6, "Full49_NoCensusSouth", "TWFE",       2018),
  run_sunab_block(panel %>% filter(!is_CensusSouth),         es_y6, "Full49_NoCensusSouth", "RegionYear", 2018),
  run_sunab_block(panel %>% filter(!is_Confederacy),         es_y6, "Full49_NoConfed11",    "RegionYear", 2018)
)

sa_agg_df <- bind_rows(lapply(sa_runs, `[[`, "agg"))
sa_dyn_df <- bind_rows(lapply(sa_runs, `[[`, "dyn"))
write_csv(sa_agg_df, file.path(out_dir, "kill_x3_1_3_sunab_summary.csv"))
write_csv(sa_dyn_df %>% filter(rel_t >= -4, rel_t <= 5), file.path(out_dir, "kill_x3_1_3_sunab_dynamic.csv"))

cat("\n=== 1.3A SUN-ABRAHAM EVENT STUDY SUMMARY (post05 ATT + Pre-Trend Wald p) ===\n")
print(sa_agg_df %>% select(sample, outcome, spec, n_tr_states, post05_est, post05_se, post05_p, pretrend_wald_p),
      n = 60, width = 160)

# Clean-Control LP-DiD across splits, NoREDMAP, NoSouth
lpdid_df <- bind_rows(
  run_lpdid(panel %>% filter(is_Discovery),    "UnifiedRep_SM", es_y6, "Disc39_98_16",         fe_type = "RegionYear", max_yr = 2016),
  run_lpdid(panel %>% filter(is_HoldoutA),     "UnifiedRep_SM", es_y6, "HoldoutA10_98_18",     fe_type = "Year",       max_yr = 2018),
  run_lpdid(panel,                             "UnifiedRep_SM", es_y6, "Full49_98_18",         fe_type = "RegionYear", max_yr = 2018),
  run_lpdid(panel,                             "UnifiedRep_SM", es_y5, "Full49_98_20_5it",     fe_type = "RegionYear", max_yr = 2020),
  run_lpdid(panel %>% filter(!is_REDMAP2011),  "UnifiedRep_SM", es_y6, "Full49_NoREDMAP11",    fe_type = "RegionYear", max_yr = 2018),
  run_lpdid(panel %>% filter(!is_CensusSouth), "UnifiedRep_SM", es_y6, "Full49_NoCensusSouth", fe_type = "RegionYear", max_yr = 2018)
)
write_csv(lpdid_df, file.path(out_dir, "kill_x3_1_3_lpdid_dynamic.csv"))

cat("\n=== 1.3B LP-DiD CLEAN-CONTROL EVENT STUDY (h = -3, -2, +2, +3, +4, +5) ===\n")
lpdid_df %>%
  filter(h %in% c(-3, -2, 2, 3, 4, 5), outcome %in% c("Statutory_6", "VolExec_6", "VolExec_Diff6", "VolExec_Diff5")) %>%
  select(sample, outcome, h, est, se, t, p, n_treated) %>%
  print(n = 80, width = 140)

# Lead-1 / Lead-2 Placebos on Full 49 (1993-2018 / 2020) and Holdout A
lead_res <- list()
for (sp_nm in c("Disc39_93_16", "HoldoutA10_93_18", "Full49_93_18")) {
  dsub <- switch(sp_nm,
                 Disc39_93_16     = panel %>% filter(is_Discovery, is_Bicameral, Year <= 2016, BothChambers),
                 HoldoutA10_93_18 = panel %>% filter(is_HoldoutA,  is_Bicameral, Year <= 2018, BothChambers),
                 Full49_93_18     = panel %>% filter(is_Bicameral, Year <= 2018, BothChambers))
  for (y in c("Statutory_6", "VolExec_6", "VolExec_Diff6")) {
    fe_rhs <- ifelse(sp_nm == "HoldoutA10_93_18", "State + Year", "State + CensusRegion^Year")
    lead_res[[length(lead_res) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ UnifiedRep_SM + UnifiedRep_SM_lead1 + UnifiedRep_SM_lead2 + SplitLeg_SM + SplitLeg_SM_lead1 + SplitLeg_SM_lead2 | ", fe_rhs)),
            data = dsub, cluster = ~State),
      list(split = sp_nm, outcome = y, spec = fe_rhs)
    )
  }
}
lead_df <- bind_rows(lead_res)
write_csv(lead_df, file.path(out_dir, "kill_x3_1_3_lead_placebos.csv"))

# Drop-One-Policy LOPO across ALL 6 ordinal policies for SunAb (post05) and LP-DiD (h=4) on Full 49!
lopo_es_list <- list()
for (drop_it in ord6) {
  keep5 <- setdiff(ord6, drop_it)
  p_lopo <- panel
  p_lopo$Stat_lopo <- rowSums(sapply(keep5, function(v) as.integer(p_lopo[[v]] >= 2)))
  p_lopo$Vol_lopo  <- rowSums(sapply(keep5, function(v) as.integer(p_lopo[[v]] == 1)))
  p_lopo$Diff_lopo <- p_lopo$Vol_lopo - p_lopo$Stat_lopo
  sa_l <- run_sunab_block(p_lopo, c("Stat_lopo", "Vol_lopo", "Diff_lopo"), paste0("Drop_", drop_it), "RegionYear", 2018)$agg
  lp_l <- run_lpdid(p_lopo, "UnifiedRep_SM", c("Stat_lopo", "Vol_lopo", "Diff_lopo"), paste0("Drop_", drop_it),
                    horizons = c(-2, 3, 4, 5), fe_type = "RegionYear", max_yr = 2018)
  lopo_es_list[[length(lopo_es_list) + 1]] <- list(sa = sa_l, lp = lp_l)
}
lopo_sa_df <- bind_rows(lapply(lopo_es_list, `[[`, "sa"))
lopo_lp_df <- bind_rows(lapply(lopo_es_list, `[[`, "lp"))
write_csv(lopo_sa_df, file.path(out_dir, "kill_x3_1_3_lopo6_sunab.csv"))
write_csv(lopo_lp_df, file.path(out_dir, "kill_x3_1_3_lopo6_lpdid.csv"))

cat("\n=== 1.3C DROP-ONE-POLICY LOPO (SunAb RegionYear post05, Full 49) ===\n")
print(lopo_sa_df %>% select(sample, outcome, post05_est, post05_se, post05_p, pretrend_wald_p), n = 25, width = 140)

# ==============================================================================
# PART 1.4: DIRECT ITEM-LEVEL SUBSTITUTION (w_gg_rr_21, w_ghg_targets_21, AND ALL 6 ITEMS)
# ==============================================================================
item_sub_res <- list()
split_panel_defs <- list(
  Disc39_93_16     = panel %>% filter(is_Discovery, is_Bicameral, Year <= 2016, BothChambers),
  HoldoutA10_93_16 = panel %>% filter(is_HoldoutA,  is_Bicameral, Year <= 2016, BothChambers),
  HoldoutA10_93_20 = panel %>% filter(is_HoldoutA,  is_Bicameral, Year <= 2020, BothChambers),
  HoldoutB_17_20   = panel %>% filter(is_Bicameral, Year >= 2017, Year <= 2020, BothChambers),
  Full49_93_20     = panel %>% filter(is_Bicameral, Year <= 2020, BothChambers)
)

for (sp_nm in names(split_panel_defs)) {
  d_sp <- split_panel_defs[[sp_nm]]
  for (it in ord6) {
    di <- d_sp %>% filter(!is.na(.data[[it]])) %>%
      mutate(lvl1 = as.integer(.data[[it]] == 1), lvl2 = as.integer(.data[[it]] >= 2))
    if (nrow(di) < 30) next
    for (dv in c("lvl1", "lvl2")) {
      for (rhs_nm in c("LegControl", "PartyDiffs")) {
        rhs <- ifelse(rhs_nm == "LegControl", "UnifiedRep_SM + SplitLeg_SM", "PartyDiffs")
        # TWFE always; RegionYear when not tiny HoldoutA10
        item_sub_res[[length(item_sub_res) + 1]] <- extract_fe(
          tryCatch(feols(as.formula(paste0(dv, " ~ ", rhs, " | State + Year")), data = di, cluster = ~State), error = function(e) NULL),
          list(split = sp_nm, item = it, level = dv, rhs = rhs_nm, spec = "TWFE")
        )
        if (!grepl("HoldoutA10", sp_nm)) {
          item_sub_res[[length(item_sub_res) + 1]] <- extract_fe(
            tryCatch(feols(as.formula(paste0(dv, " ~ ", rhs, " | State + CensusRegion^Year")), data = di, cluster = ~State), error = function(e) NULL),
            list(split = sp_nm, item = it, level = dv, rhs = rhs_nm, spec = "RegionYear")
          )
        }
      }
    }
  }
}
item_sub_df <- bind_rows(item_sub_res)
write_csv(item_sub_df, file.path(out_dir, "kill_x3_1_4_item_substitution.csv"))

cat("\n=== 1.4 DIRECT ITEM-LEVEL SUBSTITUTION (w_gg_rr_21 & w_ghg_targets_21) ===\n")
item_sub_df %>%
  filter(item %in% c("w_gg_rr_21", "w_ghg_targets_21"), spec == "TWFE") %>%
  select(split, item, level, rhs, term, est, se, t, p, n) %>%
  print(n = 60, width = 150)

# ==============================================================================
# PART 1.5: HOSTILE ATTACK — IS X3a JUST A REPACKAGING OF WAVE-1 C4a (PARTISAN RATCHET)?
# ==============================================================================
# Test 5a: Level divergence controlling for climate_irt!
c4a_level_res <- list()
for (sp_nm in c("Disc39_93_16", "HoldoutA10_93_20", "Full49_93_20")) {
  d_sp <- split_panel_defs[[sp_nm]] %>% filter(!is.na(climate_irt), !is.na(VolExec_6), !is.na(Statutory_6))
  fe_rhs <- ifelse(sp_nm == "HoldoutA10_93_20", "State + Year", "State + CensusRegion^Year")
  for (dv in c("VolExec_6", "Statutory_6", "VolExec_Diff6", "VolExec_Share6")) {
    sub <- d_sp %>% filter(!is.na(.data[[dv]]))
    c4a_level_res[[length(c4a_level_res) + 1]] <- extract_fe(
      feols(as.formula(paste0(dv, " ~ UnifiedRep_SM + SplitLeg_SM | ", fe_rhs)), data = sub, cluster = ~State),
      list(split = sp_nm, outcome = dv, spec = "No_IRT_Ctrl"))
    c4a_level_res[[length(c4a_level_res) + 1]] <- extract_fe(
      feols(as.formula(paste0(dv, " ~ UnifiedRep_SM + SplitLeg_SM + climate_irt | ", fe_rhs)), data = sub, cluster = ~State),
      list(split = sp_nm, outcome = dv, spec = "Ctrl_climate_irt"))
  }
}
c4a_level_df <- bind_rows(c4a_level_res)
write_csv(c4a_level_df, file.path(out_dir, "kill_x3_1_5_c4a_orthogonality_levels.csv"))

# Test 5b: PURE INSTRUMENT-CHOICE MARGIN (Conditional on NEW ADOPTION from 0: curr >= 1!)
# Completely orthogonal to total adoption volume (C4a)!
new_adopt <- trans_long %>%
  filter(prev == 0, curr >= 1) %>%
  mutate(chose_vol = as.integer(curr == 1))

inst_choice_res <- list()
for (sp_nm in c("Disc39_93_16", "HoldoutA10_93_20", "HoldoutB_17_20", "Full49_93_20")) {
  da <- switch(sp_nm,
               Disc39_93_16     = new_adopt %>% filter(is_Discovery, Year <= 2016),
               HoldoutA10_93_20 = new_adopt %>% filter(is_HoldoutA,  Year <= 2020),
               HoldoutB_17_20   = new_adopt %>% filter(Year >= 2017, Year <= 2020),
               Full49_93_20     = new_adopt %>% filter(Year <= 2020))
  if (nrow(da) < 15) next
  # Raw OLS / LPM, + Item + Year FE, + Region + Item + Year FE, + Controls (climate_irt_lag1 + mass opinion + ChamberMedian), + Logit
  inst_choice_res[[length(inst_choice_res) + 1]] <- extract_fe(
    tryCatch(feols(chose_vol ~ UnifiedRep_SM + SplitLeg_SM, data = da, cluster = ~State), error = function(e) NULL),
    list(split = sp_nm, model = "LPM", spec = "Raw"))
  inst_choice_res[[length(inst_choice_res) + 1]] <- extract_fe(
    tryCatch(feols(chose_vol ~ UnifiedRep_SM + SplitLeg_SM | item + Year, data = da, cluster = ~State), error = function(e) NULL),
    list(split = sp_nm, model = "LPM", spec = "Item_Year_FE"))
  inst_choice_res[[length(inst_choice_res) + 1]] <- extract_fe(
    tryCatch(feols(chose_vol ~ UnifiedRep_SM + SplitLeg_SM | State + item + Year, data = da, cluster = ~State), error = function(e) NULL),
    list(split = sp_nm, model = "LPM", spec = "State_Item_Year_FE"))
  inst_choice_res[[length(inst_choice_res) + 1]] <- extract_fe(
    tryCatch(feols(chose_vol ~ UnifiedRep_SM + SplitLeg_SM + climate_irt_lag1 + mass_cult_con_est + mass_econ_con_est | item + Year,
                   data = da %>% filter(!is.na(climate_irt_lag1), !is.na(mass_cult_con_est)), cluster = ~State), error = function(e) NULL),
    list(split = sp_nm, model = "LPM", spec = "Item_Year_Ctrl_IRT_CW"))
  inst_choice_res[[length(inst_choice_res) + 1]] <- extract_fe(
    tryCatch(feglm(chose_vol ~ UnifiedRep_SM + SplitLeg_SM | item, data = da, family = "binomial", cluster = ~State), error = function(e) NULL),
    list(split = sp_nm, model = "Logit", spec = "Item_FE"))
}
inst_choice_df <- bind_rows(inst_choice_res)
write_csv(inst_choice_df, file.path(out_dir, "kill_x3_1_5_pure_instrument_choice_margin.csv"))

# Test 5c: Stacked Hazard controlling for is_Stat * (climate_irt_lag1 + AnyOf6_lag1)
haz_c4a_ctrl <- bind_rows(
  extract_fe(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM + climate_irt_lag1 + AnyOf6_lag1) |
                     State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat,
                   data = haz0_stacked %>% filter(!is.na(climate_irt_lag1), !is.na(AnyOf6_lag1)), cluster = ~State),
             list(split = "Full49_99_20", spec = "RegionYear_Ctrl_LagIRT_LagAny6")),
  extract_fe(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM + climate_irt_lag1 + AnyOf6_lag1) |
                     State^is_Stat + Year^is_Stat + item^is_Stat,
                   data = haz0_stacked %>% filter(is_HoldoutA, !is.na(climate_irt_lag1), !is.na(AnyOf6_lag1)), cluster = ~State),
             list(split = "HoldoutA10_99_20", spec = "TWFE_Ctrl_LagIRT_LagAny6"))
)
write_csv(haz_c4a_ctrl, file.path(out_dir, "kill_x3_1_5_stacked_hazard_ctrl_c4a.csv"))

cat("\n=== 1.5 HOSTILE C4a-REPACKAGING TEST: PURE INSTRUMENT CHOICE P(Vol | New Adopt) ===\n")
print(inst_choice_df %>% filter(term %in% c("UnifiedRep_SM", "SplitLeg_SM")) %>%
        select(split, model, spec, term, est, se, t, p, n), n = 40, width = 150)

cat("\n=== 1.5 LEVEL DIVERGENCE CONTROLLING FOR climate_irt ===\n")
print(c4a_level_df %>% filter(term %in% c("UnifiedRep_SM", "SplitLeg_SM", "climate_irt")) %>%
        select(split, outcome, spec, term, est, se, t, p, n), n = 50, width = 150)

cat("\nTarget 1 (X3a) kill-test script completed cleanly!\n")
