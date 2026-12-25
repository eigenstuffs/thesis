# ==============================================================================
# Kill-Tester X3: Target 2 (X3b) — Krehbiel Floor Median vs. Cox-McCubbins Cartel
# Narrow-Flip Natural Experiment + Cubic S-Curve + Measurement-Error (EIV/SIMEX)
# + Sharp Crossing-Zero RD + Pre-Trend Audit + House-vs-Senate Split Kill-Test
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

bp_all101 <- borders_all %>% filter(State1 != "NE", State2 != "NE")
bp_disc66 <- bp_all101 %>% filter(!(State1 %in% holdout_a_states), !(State2 %in% holdout_a_states))
bp_hoA35  <- bp_all101 %>% filter((State1 %in% holdout_a_states) | (State2 %in% holdout_a_states))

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
    n    = as.integer(nobs(mod)),
    wr2  = tryCatch(fitstat(mod, "wr2")[[1]], error = function(e) NA_real_)
  ) %>% bind_cols(as_tibble(label_list))
}

# Build stacked border-pair panels
make_bp <- function(bp_tbl, df_in) {
  bind_rows(
    bp_tbl %>% select(PairID, State = State1),
    bp_tbl %>% select(PairID, State = State2)
  ) %>% left_join(df_in, by = "State", relationship = "many-to-many")
}

# ==============================================================================
# PART 2.1: FLOOR MEDIAN vs MAJORITY CARTEL HORSE-RACE (LINEAR, CUBIC, 5-BIN, DISCRETE, BORDERS, POOLING, LOSO, LORO, RI, SENSEMAKR)
# ==============================================================================
outcomes_2 <- c("climate_irt", "Statutory_6", "Statutory_5", "x_rps_targets_bindingonly",
                "ClimSum_14", "ClimSum_13", "policy_updated_economic", "policy_updated_social")

splits_2 <- list(
  Disc39_93_16     = panel %>% filter(is_Discovery, is_Bicameral, Year <= 2016, BothChambers),
  HoldoutA10_93_16 = panel %>% filter(is_HoldoutA,  is_Bicameral, Year <= 2016, BothChambers),
  HoldoutA10_93_20 = panel %>% filter(is_HoldoutA,  is_Bicameral, Year <= 2020, BothChambers),
  HoldoutB_17_20   = panel %>% filter(is_Bicameral, Year >= 2017, Year <= 2020, BothChambers),
  Full49_93_20     = panel %>% filter(is_Bicameral, Year <= 2020, BothChambers)
)

hr_res <- list()
for (sp_nm in names(splits_2)) {
  d_sp <- splits_2[[sp_nm]]
  for (y in outcomes_2) {
    dy <- d_sp %>% filter(!is.na(.data[[y]]))
    if (nrow(dy) < 30 || n_distinct(dy$Year) < 2) next

    # 1. Linear TWFE
    hr_res[[length(hr_res) + 1]] <- extract_fe(
      tryCatch(feols(as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian | State + Year")), data = dy, cluster = ~State), error = function(e) NULL),
      list(split = sp_nm, outcome = y, model = "Linear_Chamb_Maj", spec = "TWFE"))
    # 2. Univariate Chamber & Univariate Majority (TWFE)
    hr_res[[length(hr_res) + 1]] <- extract_fe(
      tryCatch(feols(as.formula(paste0(y, " ~ ChamberMedian | State + Year")), data = dy, cluster = ~State), error = function(e) NULL),
      list(split = sp_nm, outcome = y, model = "Univ_Chamb", spec = "TWFE"))
    hr_res[[length(hr_res) + 1]] <- extract_fe(
      tryCatch(feols(as.formula(paste0(y, " ~ MajorityMedian | State + Year")), data = dy, cluster = ~State), error = function(e) NULL),
      list(split = sp_nm, outcome = y, model = "Univ_Maj", spec = "TWFE"))

    # 3. RegionYear & StateTrend (skip RegionYear for HoldoutA10 since only 2-3 states/region; skip StateTrend for 4-yr HoldoutB)
    if (!grepl("HoldoutA10", sp_nm)) {
      hr_res[[length(hr_res) + 1]] <- extract_fe(
        tryCatch(feols(as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian | State + CensusRegion^Year")), data = dy, cluster = ~State), error = function(e) NULL),
        list(split = sp_nm, outcome = y, model = "Linear_Chamb_Maj", spec = "RegionYear"))
    }
    if (!grepl("HoldoutB", sp_nm)) {
      hr_res[[length(hr_res) + 1]] <- extract_fe(
        tryCatch(feols(as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian | State + Year + State[Year]")), data = dy, cluster = ~State), error = function(e) NULL),
        list(split = sp_nm, outcome = y, model = "Linear_Chamb_Maj", spec = "StateTrend"))
      # Lag-1 TWFE & StateTrend
      dyl <- dy %>% filter(!is.na(ChamberMedian_lag1), !is.na(MajorityMedian_lag1))
      if (nrow(dyl) >= 30) {
        hr_res[[length(hr_res) + 1]] <- extract_fe(
          tryCatch(feols(as.formula(paste0(y, " ~ ChamberMedian_lag1 + MajorityMedian_lag1 | State + Year")), data = dyl, cluster = ~State), error = function(e) NULL),
          list(split = sp_nm, outcome = y, model = "Lag1_Chamb_Maj", spec = "TWFE"))
        hr_res[[length(hr_res) + 1]] <- extract_fe(
          tryCatch(feols(as.formula(paste0(y, " ~ ChamberMedian_lag1 + MajorityMedian_lag1 | State + Year + State[Year]")), data = dyl, cluster = ~State), error = function(e) NULL),
          list(split = sp_nm, outcome = y, model = "Lag1_Chamb_Maj", spec = "StateTrend"))
      }
      # Cubic ChamberMedian + MajorityMedian (TWFE & RegionYear)
      hr_res[[length(hr_res) + 1]] <- extract_fe(
        tryCatch(feols(as.formula(paste0(y, " ~ ChamberMedian + Chamb2 + Chamb3 + MajorityMedian | State + Year")), data = dy, cluster = ~State), error = function(e) NULL),
        list(split = sp_nm, outcome = y, model = "Cubic_Chamb_Plus_Maj", spec = "TWFE"))
      hr_res[[length(hr_res) + 1]] <- extract_fe(
        tryCatch(feols(as.formula(paste0(y, " ~ ChamberMedian + Chamb2 + Chamb3 + UnifiedRep_SM + SplitLeg_SM | State + Year")), data = dy, cluster = ~State), error = function(e) NULL),
        list(split = sp_nm, outcome = y, model = "Cubic_Chamb_Plus_Ctrl", spec = "TWFE"))
      # Controls: Caughey-Warshaw mass opinion
      dyc <- dy %>% filter(!is.na(mass_cult_con_est), !is.na(mass_econ_con_est))
      if (nrow(dyc) >= 30) {
        hr_res[[length(hr_res) + 1]] <- extract_fe(
          tryCatch(feols(as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian + mass_cult_con_est + mass_econ_con_est | State + Year")),
                         data = dyc, cluster = ~State), error = function(e) NULL),
          list(split = sp_nm, outcome = y, model = "Linear_Chamb_Maj_CtrlCW", spec = "TWFE"))
      }
    }
    # First-differences
    dfd <- panel %>%
      filter(is_Bicameral) %>%
      arrange(State, Year) %>%
      group_by(State) %>%
      mutate(dY = .data[[y]] - lag(.data[[y]], 1)) %>%
      ungroup() %>%
      semi_join(dy %>% select(State, Year), by = c("State", "Year")) %>%
      filter(!is.na(dY), !is.na(d_ChamberMedian), !is.na(d_MajorityMedian))
    if (nrow(dfd) >= 30) {
      hr_res[[length(hr_res) + 1]] <- extract_fe(
        tryCatch(feols(dY ~ d_ChamberMedian + d_MajorityMedian | Year, data = dfd, cluster = ~State), error = function(e) NULL),
        list(split = sp_nm, outcome = y, model = "FirstDiff", spec = "YearFE"))
    }
  }
}

# Border Pair Horse-Races (BP66 Discovery 93-16, BP35 HoldoutA 93-20, BP101 Full 93-20)
bp_sets <- list(
  BP66_Disc_93_16    = make_bp(bp_disc66, panel %>% filter(Year <= 2016, BothChambers)),
  BP35_HoldoutA_93_20 = make_bp(bp_hoA35, panel %>% filter(Year <= 2020, BothChambers)),
  BP101_Full_93_20   = make_bp(bp_all101, panel %>% filter(Year <= 2020, BothChambers))
)
for (bp_nm in names(bp_sets)) {
  dbp <- bp_sets[[bp_nm]]
  for (y in c("climate_irt", "Statutory_6", "x_rps_targets_bindingonly", "ClimSum_14", "policy_updated_economic", "policy_updated_social")) {
    dy <- dbp %>% filter(!is.na(.data[[y]]))
    hr_res[[length(hr_res) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian | State + PairID^Year")), data = dy, cluster = ~State + PairID),
      list(split = bp_nm, outcome = y, model = "Linear_Chamb_Maj", spec = "BorderPair"))
    hr_res[[length(hr_res) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ ChamberMedian + Chamb2 + Chamb3 + MajorityMedian | State + PairID^Year")), data = dy, cluster = ~State + PairID),
      list(split = bp_nm, outcome = y, model = "Cubic_Chamb_Plus_Maj", spec = "BorderPair"))
  }
}

hr_df <- bind_rows(hr_res)
write_csv(hr_df, file.path(out_dir, "kill_x3_2_1_horserace_all_splits.csv"))

cat("=== 2.1A FLOOR MEDIAN vs MAJORITY CARTEL HORSE-RACE (Key Outcomes, Linear TWFE/RY/StateTrend/BorderPair) ===\n")
hr_df %>%
  filter(outcome %in% c("climate_irt", "Statutory_6", "x_rps_targets_bindingonly", "policy_updated_economic", "policy_updated_social"),
         model == "Linear_Chamb_Maj", term %in% c("ChamberMedian", "MajorityMedian")) %>%
  select(outcome, split, spec, term, est, se, t, p, n) %>%
  print(n = 90, width = 160)

cat("\n=== 2.1B CUBIC S-CURVE TEST (Chamb3 + MajorityMedian across Discovery, Holdout A, Full 49, BP101) ===\n")
hr_df %>%
  filter(outcome %in% c("climate_irt", "Statutory_6", "x_rps_targets_bindingonly", "policy_updated_economic", "policy_updated_social"),
         model == "Cubic_Chamb_Plus_Maj", term %in% c("ChamberMedian", "Chamb3", "MajorityMedian")) %>%
  select(outcome, split, spec, term, est, se, t, p, n) %>%
  print(n = 80, width = 160)

# 5-Bin Nonparametric Shape across Discovery, Holdout A, and Full 49
bin_res <- list()
for (sp_nm in c("Disc39_93_16", "HoldoutA10_93_20", "Full49_93_20")) {
  d_sp <- splits_2[[sp_nm]] %>%
    mutate(ChambBin = cut(ChamberMedian, breaks = c(-Inf, -0.6, -0.2, 0.2, 0.6, Inf),
                          labels = c("1_DeepDem", "2_ModDem", "3_Center", "4_ModRep", "5_DeepRep")),
           ChambBin = relevel(ChambBin, ref = "3_Center"))
  for (y in c("climate_irt", "Statutory_6", "x_rps_targets_bindingonly", "policy_updated_economic", "policy_updated_social")) {
    dy <- d_sp %>% filter(!is.na(.data[[y]]))
    bin_res[[length(bin_res) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ ChambBin + MajorityMedian | State + Year")), data = dy, cluster = ~State),
      list(split = sp_nm, outcome = y, spec = "Binned_Plus_Maj"))
    bin_res[[length(bin_res) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ ChambBin + UnifiedRep_SM + SplitLeg_SM | State + Year")), data = dy, cluster = ~State),
      list(split = sp_nm, outcome = y, spec = "Binned_Plus_Ctrl"))
  }
}
bin_df <- bind_rows(bin_res)
write_csv(bin_df, file.path(out_dir, "kill_x3_2_1_binned_5bin_scurve.csv"))

# Formal Discovery vs Holdout A Pooling Test on Horse-Race
pool_hr <- bind_rows(lapply(c("climate_irt", "Statutory_6", "x_rps_targets_bindingonly", "ClimSum_14", "policy_updated_economic", "policy_updated_social"), function(y) {
  d16 <- panel %>% filter(is_Bicameral, Year <= 2016, BothChambers, !is.na(.data[[y]]))
  d20 <- panel %>% filter(is_Bicameral, Year <= 2020, BothChambers, !is.na(.data[[y]]))
  bind_rows(
    extract_fe(feols(as.formula(paste0(y, " ~ (ChamberMedian + MajorityMedian) * is_HoldoutA | State + Year")), data = d16, cluster = ~State),
               list(outcome = y, window = "1993-2016")),
    extract_fe(feols(as.formula(paste0(y, " ~ (ChamberMedian + MajorityMedian) * is_HoldoutA | State + Year")), data = d20, cluster = ~State),
               list(outcome = y, window = "1993-2020"))
  )
}))
write_csv(pool_hr, file.path(out_dir, "kill_x3_2_1_pooling_disc_vs_holdoutA.csv"))

# 49/49 LOSO, 4/4 LORO, B=500 RI, and sensemakr on Full 49 (climate_irt & Statutory_6)
d_full <- splits_2[["Full49_93_20"]]
states_49 <- sort(unique(d_full$State))
loso_hr49 <- bind_rows(lapply(states_49, function(st) {
  sub <- d_full %>% filter(State != st)
  m_irt  <- feols(climate_irt ~ ChamberMedian + MajorityMedian | State + Year, data = sub %>% filter(!is.na(climate_irt)), cluster = ~State)
  m_stat <- feols(Statutory_6 ~ ChamberMedian + MajorityMedian | State + Year, data = sub %>% filter(!is.na(Statutory_6)), cluster = ~State)
  m_cub  <- feols(Statutory_6 ~ ChamberMedian + Chamb2 + Chamb3 + MajorityMedian | State + Year, data = sub %>% filter(!is.na(Statutory_6)), cluster = ~State)
  tibble(dropped_state = st,
         irt_Chamb_b = coef(m_irt)["ChamberMedian"], irt_Chamb_p = pvalue(m_irt)["ChamberMedian"],
         irt_Maj_b   = coef(m_irt)["MajorityMedian"], irt_Maj_p   = pvalue(m_irt)["MajorityMedian"],
         stat6_Chamb_b = coef(m_stat)["ChamberMedian"], stat6_Chamb_p = pvalue(m_stat)["ChamberMedian"],
         stat6_Maj_b   = coef(m_stat)["MajorityMedian"], stat6_Maj_p   = pvalue(m_stat)["MajorityMedian"],
         stat6_Chamb3_b = coef(m_cub)["Chamb3"], stat6_Chamb3_p = pvalue(m_cub)["Chamb3"])
}))
write_csv(loso_hr49, file.path(out_dir, "kill_x3_2_1_loso49_horserace.csv"))

loro_hr4 <- bind_rows(lapply(sort(unique(d_full$CensusRegion)), function(rg) {
  sub <- d_full %>% filter(CensusRegion != rg)
  bind_rows(
    extract_fe(feols(climate_irt ~ ChamberMedian + MajorityMedian | State + Year, data = sub %>% filter(!is.na(climate_irt)), cluster = ~State),
               list(dropped_region = rg, outcome = "climate_irt", spec = "TWFE")),
    extract_fe(feols(Statutory_6 ~ ChamberMedian + MajorityMedian | State + Year, data = sub %>% filter(!is.na(Statutory_6)), cluster = ~State),
               list(dropped_region = rg, outcome = "Statutory_6", spec = "TWFE")),
    extract_fe(feols(Statutory_6 ~ ChamberMedian + Chamb2 + Chamb3 + MajorityMedian | State + Year, data = sub %>% filter(!is.na(Statutory_6)), cluster = ~State),
               list(dropped_region = rg, outcome = "Statutory_6", spec = "Cubic_TWFE"))
  )
}))
write_csv(loro_hr4, file.path(out_dir, "kill_x3_2_1_loro4_horserace.csv"))

# B=500 State-Block RI on Full 49 TWFE Horse-Race (climate_irt & Statutory_6)
set.seed(20261226)
n_perm <- 500
sm_traj <- d_full %>% select(orig_State = State, Year, Chamb_p = ChamberMedian, Maj_p = MajorityMedian, Chamb2_p = Chamb2, Chamb3_p = Chamb3)
m_obs_irt  <- feols(climate_irt ~ ChamberMedian + MajorityMedian | State + Year, data = d_full %>% filter(!is.na(climate_irt)), cluster = ~State)
m_obs_stat <- feols(Statutory_6 ~ ChamberMedian + MajorityMedian | State + Year, data = d_full %>% filter(!is.na(Statutory_6)), cluster = ~State)
m_obs_cub  <- feols(Statutory_6 ~ ChamberMedian + Chamb2 + Chamb3 + MajorityMedian | State + Year, data = d_full %>% filter(!is.na(Statutory_6)), cluster = ~State)

ri_mat <- matrix(NA_real_, nrow = n_perm, ncol = 6)
colnames(ri_mat) <- c("irt_Chamb_t", "irt_Maj_t", "stat6_Chamb_t", "stat6_Maj_t", "stat6_Chamb3_t", "stat6_Chamb_b")
skel_full <- d_full %>% select(State, Year, climate_irt, Statutory_6)

for (b in seq_len(n_perm)) {
  pmap <- tibble(State = states_49, orig_State = sample(states_49, length(states_49), replace = FALSE))
  dp <- skel_full %>% left_join(pmap, by = "State") %>% left_join(sm_traj, by = c("orig_State", "Year")) %>% filter(!is.na(Chamb_p))
  mi <- feols(climate_irt ~ Chamb_p + Maj_p | State + Year, data = dp %>% filter(!is.na(climate_irt)), cluster = ~State)
  ms <- feols(Statutory_6 ~ Chamb_p + Maj_p | State + Year, data = dp %>% filter(!is.na(Statutory_6)), cluster = ~State)
  mc <- feols(Statutory_6 ~ Chamb_p + Chamb2_p + Chamb3_p + Maj_p | State + Year, data = dp %>% filter(!is.na(Statutory_6)), cluster = ~State)
  ri_mat[b, ] <- c(coeftable(mi)["Chamb_p", 3], coeftable(mi)["Maj_p", 3],
                   coeftable(ms)["Chamb_p", 3], coeftable(ms)["Maj_p", 3],
                   coeftable(mc)["Chamb3_p", 3], coef(ms)["Chamb_p"])
}
obs_vals <- as.numeric(c(coeftable(m_obs_irt)["ChamberMedian", 3], coeftable(m_obs_irt)["MajorityMedian", 3],
                         coeftable(m_obs_stat)["ChamberMedian", 3], coeftable(m_obs_stat)["MajorityMedian", 3],
                         coeftable(m_obs_cub)["Chamb3", 3], coef(m_obs_stat)["ChamberMedian"]))
ri_hr_tbl <- tibble(
  metric = colnames(ri_mat),
  obs_val = obs_vals,
  B = n_perm,
  ri_p_2sided = vapply(seq_along(obs_vals), function(j) (1 + sum(abs(ri_mat[, j]) >= abs(obs_vals[j]), na.rm = TRUE)) / (n_perm + 1), numeric(1))
)
write_csv(ri_hr_tbl, file.path(out_dir, "kill_x3_2_1_ri500_horserace.csv"))

# sensemakr on Full 49 ChamberMedian (FWL residualized TWFE controlling for MajorityMedian + CW mass opinion)
sense_hr <- bind_rows(lapply(c("climate_irt", "Statutory_6"), function(y) {
  ds <- d_full %>% filter(!is.na(.data[[y]]), !is.na(mass_cult_con_est), !is.na(mass_econ_con_est))
  vs <- c(y, "ChamberMedian", "MajorityMedian", "mass_cult_con_est", "mass_econ_con_est")
  dfwl <- as_tibble(sapply(vs, function(v) resid(feols(as.formula(paste0(v, " ~ 1 | State + Year")), data = ds))))
  names(dfwl)[1] <- "Y"
  lmod <- lm(Y ~ ChamberMedian + MajorityMedian + mass_cult_con_est + mass_econ_con_est, data = dfwl)
  sm <- sensemakr(lmod, treatment = "ChamberMedian", benchmark_covariates = c("mass_cult_con_est", "mass_econ_con_est"), kd = 1:3)
  tibble(outcome = y, est = sm$sensitivity_stats$estimate, se_ols = sm$sensitivity_stats$se,
         r2yd_x = sm$sensitivity_stats$r2yd.x, rv_q1 = sm$sensitivity_stats$rv_q, rv_qa05 = sm$sensitivity_stats$rv_qa)
}))
write_csv(sense_hr, file.path(out_dir, "kill_x3_2_1_sensemakr_horserace.csv"))

cat(sprintf("\n49/49 LOSO Full49 TWFE: IRT Chamb p<.05=%.0f%% (max_p=%.5f) | Stat6 Chamb p<.05=%.0f%% (max_p=%.5f) | Stat6 Chamb3 p<.05=%.0f%% (max_p=%.5f)\n",
            100*mean(loso_hr49$irt_Chamb_p < .05), max(loso_hr49$irt_Chamb_p),
            100*mean(loso_hr49$stat6_Chamb_p < .05), max(loso_hr49$stat6_Chamb_p),
            100*mean(loso_hr49$stat6_Chamb3_p < .05), max(loso_hr49$stat6_Chamb3_p)))
cat("RI500 Horse-Race:\n"); print(ri_hr_tbl, width = 120)
cat("sensemakr Horse-Race:\n"); print(sense_hr, width = 120)

# ==============================================================================
# PART 2.2: NARROW-FLIP NATURAL EXPERIMENT + EXACT TOST EQUIVALENCE BOUNDS
# ==============================================================================
# List ALL Narrow Flips across ALL 49 states (1993-2020)
nf_all <- panel %>%
  filter(is_Bicameral, BothChambers, SignedFlip_Narrow != 0) %>%
  select(State, is_HoldoutA, is_HoldoutB, Year, d_MajorityMedian, d_ChamberMedian, SignedFlip_Narrow,
         d2_irt, d3_irt, d2_stat6, d3_stat6, d2_stat5, d3_stat5, d2_rps, d3_rps, d2_econ, d3_econ, d2_soc, d3_soc)
write_csv(nf_all, file.path(out_dir, "kill_x3_2_2_narrow_flips_all49_events.csv"))

cat("\n=== 2.2A NARROW vs BROAD FLIP COUNTS ACROSS SPLITS ===\n")
flip_counts <- bind_rows(lapply(c("Disc39_93_16", "HoldoutA10_93_20", "HoldoutB_17_20", "Full49_93_20"), function(sp_nm) {
  d <- splits_2[[sp_nm]]
  tibble(split = sp_nm,
         n_narrow = sum(d$SignedFlip_Narrow != 0, na.rm = TRUE),
         n_narrow_rep = sum(d$SignedFlip_Narrow == 1, na.rm = TRUE),
         n_narrow_dem = sum(d$SignedFlip_Narrow == -1, na.rm = TRUE),
         n_broad = sum(d$SignedFlip_Broad != 0, na.rm = TRUE),
         n_broad_rep = sum(d$SignedFlip_Broad == 1, na.rm = TRUE),
         n_broad_dem = sum(d$SignedFlip_Broad == -1, na.rm = TRUE))
}))
print(flip_counts, width = 140)
write_csv(flip_counts, file.path(out_dir, "kill_x3_2_2_flip_counts.csv"))

# Run Narrow-Flip regressions + Exact TOST Equivalence Bounds across splits
nf_outcomes <- c("d2_irt", "d3_irt", "d2_stat6", "d3_stat6", "d2_stat5", "d3_stat5",
                 "d2_rps", "d3_rps", "d2_csum", "d3_csum", "d2_econ", "d3_econ", "d2_soc", "d3_soc")
nf_res <- list()
tost_res <- list()

for (sp_nm in c("Disc39_93_16", "HoldoutA10_93_20", "Full49_93_20")) {
  d_sp <- splits_2[[sp_nm]]
  for (dy in nf_outcomes) {
    sub <- d_sp %>% filter(!is.na(.data[[dy]]), !is.na(SignedFlip_Narrow), !is.na(SignedFlip_Broad))
    if (sum(sub$SignedFlip_Narrow != 0) < 3) next
    m1 <- feols(as.formula(paste0(dy, " ~ SignedFlip_Narrow + SignedFlip_Broad | Year")), data = sub, cluster = ~State)
    m2 <- feols(as.formula(paste0(dy, " ~ SignedFlip_Narrow + SignedFlip_Broad + d_ChamberMedian | Year")), data = sub, cluster = ~State)
    nf_res[[length(nf_res) + 1]] <- extract_fe(m1, list(split = sp_nm, outcome = dy, spec = "YearFE_NoChambCtrl"))
    nf_res[[length(nf_res) + 1]] <- extract_fe(m2, list(split = sp_nm, outcome = dy, spec = "YearFE_WithChambCtrl"))

    # Exact TOST equivalence bounds on SignedFlip_Narrow (from m1, using t_{0.95, df = n_clusters - 1})
    ct1 <- coeftable(m1)
    b_n <- ct1["SignedFlip_Narrow", 1]; se_n <- ct1["SignedFlip_Narrow", 2]; p_n <- ct1["SignedFlip_Narrow", 4]
    b_b <- ct1["SignedFlip_Broad", 1];  se_b <- ct1["SignedFlip_Broad", 2];  p_b <- ct1["SignedFlip_Broad", 4]
    n_cl <- n_distinct(sub$State)
    t90 <- qt(0.95, df = max(n_cl - 1, 1))
    ci90_lo <- b_n - t90 * se_n
    ci90_hi <- b_n + t90 * se_n
    delta_tost <- max(abs(ci90_lo), abs(ci90_hi))
    y_sd <- sd(sub[[dy]], na.rm = TRUE)
    tost_res[[length(tost_res) + 1]] <- tibble(
      split = sp_nm, outcome = dy, n = nobs(m1), n_narrow = sum(sub$SignedFlip_Narrow != 0),
      n_broad = sum(sub$SignedFlip_Broad != 0),
      b_narrow = b_n, se_narrow = se_n, p_narrow = p_n,
      b_broad = b_b, se_broad = se_b, p_broad = p_b,
      ci90_lo = ci90_lo, ci90_hi = ci90_hi,
      delta_tost_raw = delta_tost,
      delta_tost_in_dY_SD = delta_tost / y_sd,
      delta_tost_pct_of_Broad = ifelse(abs(b_b) > 1e-6, 100 * delta_tost / abs(b_b), NA_real_)
    )
  }
}
nf_df   <- bind_rows(nf_res)
tost_df <- bind_rows(tost_res)
write_csv(nf_df, file.path(out_dir, "kill_x3_2_2_narrow_flips_regressions.csv"))
write_csv(tost_df, file.path(out_dir, "kill_x3_2_2_narrow_flips_tost.csv"))

cat("\n=== 2.2B NARROW-FLIP REGRESSIONS & EXACT TOST EQUIVALENCE BOUNDS ===\n")
print(tost_df %>% filter(outcome %in% c("d2_irt", "d3_irt", "d2_stat6", "d3_stat6", "d2_rps", "d3_rps", "d2_econ", "d3_econ", "d2_soc", "d3_soc")) %>%
        select(split, outcome, n_narrow, b_narrow, se_narrow, p_narrow, b_broad, p_broad, delta_tost_in_dY_SD, delta_tost_pct_of_Broad),
      n = 40, width = 170)

# Bandwidth sensitivity on Full 49 (|d_Chamb| < 0.20, 0.25, 0.30, 0.35)
bw_res <- list()
for (bw in c(0.20, 0.25, 0.30, 0.35)) {
  dbw <- splits_2[["Full49_93_20"]] %>%
    mutate(
      NF = ifelse(!is.na(d_MajorityMedian) & !is.na(d_ChamberMedian) & abs(d_MajorityMedian) > 0.5 & abs(d_ChamberMedian) < bw, sign(d_MajorityMedian), 0L),
      BF = ifelse(!is.na(d_MajorityMedian) & !is.na(d_ChamberMedian) & abs(d_MajorityMedian) > 0.5 & abs(d_ChamberMedian) >= bw, sign(d_MajorityMedian), 0L)
    )
  for (dy in c("d2_irt", "d3_irt", "d2_stat6", "d3_stat6", "d2_econ", "d3_econ")) {
    sub <- dbw %>% filter(!is.na(.data[[dy]]))
    m <- feols(as.formula(paste0(dy, " ~ NF + BF | Year")), data = sub, cluster = ~State)
    bw_res[[length(bw_res) + 1]] <- extract_fe(m, list(bw = bw, outcome = dy, n_narrow = sum(sub$NF != 0), n_broad = sum(sub$BF != 0)))
  }
}
write_csv(bind_rows(bw_res), file.path(out_dir, "kill_x3_2_2_narrow_flips_bandwidths.csv"))

# ==============================================================================
# PART 2.3: HOSTILE MEASUREMENT-ERROR ATTACK (RELIABILITY, WLS, EIV, SIMEX) + SHARP CROSSING-ZERO RD + PRE-TRENDS
# ==============================================================================
# 2.3A: Within-State-Year Reliability Audit & VIF on Full 49
d_me <- d_full %>% filter(!is.na(ChambErr_var), !is.na(MajErr_var))
me_vars <- list(
  ChamberMedian  = list(x = "ChamberMedian",  e2 = "ChambErr_var"),
  MajorityMedian = list(x = "MajorityMedian", e2 = "MajErr_var"),
  hou_chamber    = list(x = "hou_chamber",    e2 = "hou_chamber_error"),
  hou_majority   = list(x = "hou_majority",   e2 = "hou_majority_error"),
  sen_chamber    = list(x = "sen_chamber",    e2 = "sen_chamber_error"),
  sen_majority   = list(x = "sen_majority",   e2 = "sen_majority_error")
)
rel_tbl <- bind_rows(lapply(names(me_vars), function(nm) {
  xv <- me_vars[[nm]]$x; ev <- me_vars[[nm]]$e2
  x_w <- resid(feols(as.formula(paste0(xv, " ~ 1 | State + Year")), data = d_me))
  e2_vec <- if (grepl("_error$", ev)) d_me[[ev]]^2 else d_me[[ev]]
  var_tot <- var(d_me[[xv]], na.rm = TRUE)
  var_win <- var(x_w, na.rm = TRUE)
  mean_e2 <- mean(e2_vec, na.rm = TRUE)
  tibble(
    var = nm, n = nrow(d_me),
    sd_total = sqrt(var_tot), sd_within_TWFE = sqrt(var_win),
    rms_SM_error = sqrt(mean_e2),
    reliability_total  = 1 - mean_e2 / var_tot,
    reliability_within = 1 - mean_e2 / var_win
  )
}))
m_vif_full <- feols(MajorityMedian ~ ChamberMedian | State + Year, data = d_full)
wr2_full   <- fitstat(m_vif_full, "wr2")[[1]]
cat(sprintf("\n=== 2.3A MEASUREMENT ERROR & RELIABILITY AUDIT (Full 49) | Within R2=%.4f, VIF=%.2f ===\n",
            wr2_full, 1 / (1 - wr2_full)))
print(rel_tbl, width = 140)
write_csv(rel_tbl, file.path(out_dir, "kill_x3_2_3_reliability_audit.csv"))

# 2.3B: WLS + Method-of-Moments Exact EIV De-Attenuation + SIMEX (Full 49 TWFE on climate_irt & Statutory_6)
eiv_simex_res <- list()
set.seed(20261227)

for (y in c("climate_irt", "Statutory_6", "x_rps_targets_bindingonly", "policy_updated_economic")) {
  ds <- d_me %>% filter(!is.na(.data[[y]]))
  # 1. Baseline OLS TWFE
  m_ols <- feols(as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian | State + Year")), data = ds, cluster = ~State)
  # 2. WLS by InvVarWt_Chamb & InvVarWt_Both
  m_wls_c <- feols(as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian | State + Year")), data = ds, weights = ~InvVarWt_Chamb, cluster = ~State)
  m_wls_b <- feols(as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian | State + Year")), data = ds, weights = ~InvVarWt_Both, cluster = ~State)

  # 3. Method-of-Moments EIV (within-transformed TWFE) for error correlation rho in {0, 0.5}
  yw  <- resid(feols(as.formula(paste0(y, " ~ 1 | State + Year")), data = ds))
  x1w <- resid(feols(ChamberMedian  ~ 1 | State + Year, data = ds))
  x2w <- resid(feols(MajorityMedian ~ 1 | State + Year, data = ds))
  X <- cbind(x1w, x2w)
  XtX <- crossprod(X)
  Xty <- crossprod(X, yw)
  # Note: under TWFE with T_i ~ 22, within-transformation scales error variance by roughly (1 - 1/T_bar) ~ 0.95
  T_bar <- nrow(ds) / n_distinct(ds$State)
  fe_scale <- (T_bar - 1) / T_bar
  sum_e1 <- fe_scale * sum(ds$ChambErr_var)
  sum_e2 <- fe_scale * sum(ds$MajErr_var)
  sum_e12_r05 <- fe_scale * 0.5 * sum(ds$ChambErr * ds$MajErr)

  b_eiv_r0  <- as.numeric(solve(XtX - matrix(c(sum_e1, 0, 0, sum_e2), 2, 2), Xty))
  b_eiv_r05 <- as.numeric(solve(XtX - matrix(c(sum_e1, sum_e12_r05, sum_e12_r05, sum_e2), 2, 2), Xty))

  # 4. SIMEX (lambda = 0, 0.5, 1.0, 1.5, 2.0; M = 80 Monte Carlo draws per lambda; quadratic extrapolation to lambda = -1)
  lambdas <- c(0, 0.5, 1.0, 1.5, 2.0)
  M_sim <- 80
  simex_coefs <- function(rho_err) {
    mat_l <- matrix(0, nrow = length(lambdas), ncol = 2)
    for (li in seq_along(lambdas)) {
      lam <- lambdas[li]
      if (lam == 0) {
        mat_l[li, ] <- c(coef(m_ols)["ChamberMedian"], coef(m_ols)["MajorityMedian"])
      } else {
        acc <- c(0, 0)
        for (m_i in seq_len(M_sim)) {
          z1 <- rnorm(nrow(ds))
          z2 <- rho_err * z1 + sqrt(1 - rho_err^2) * rnorm(nrow(ds))
          ds_tmp <- ds %>% mutate(
            Ch_s = ChamberMedian  + sqrt(lam) * ChambErr * z1,
            Mj_s = MajorityMedian + sqrt(lam) * MajErr   * z2
          )
          ms <- feols(as.formula(paste0(y, " ~ Ch_s + Mj_s | State + Year")), data = ds_tmp)
          acc <- acc + c(coef(ms)["Ch_s"], coef(ms)["Mj_s"])
        }
        mat_l[li, ] <- acc / M_sim
      }
    }
    # Quadratic extrapolation to lambda = -1
    fit1 <- lm(mat_l[, 1] ~ lambdas + I(lambdas^2))
    fit2 <- lm(mat_l[, 2] ~ lambdas + I(lambdas^2))
    c(predict(fit1, newdata = data.frame(lambdas = -1)),
      predict(fit2, newdata = data.frame(lambdas = -1)))
  }
  b_simex_r0  <- simex_coefs(0.0)
  b_simex_r05 <- simex_coefs(0.5)

  eiv_simex_res[[length(eiv_simex_res) + 1]] <- tibble(
    outcome = y,
    method = c("OLS_TWFE", "WLS_InvChambErr", "WLS_InvBothErr",
               "EIV_MoM_rho0", "EIV_MoM_rho05", "SIMEX_Quad_rho0", "SIMEX_Quad_rho05"),
    b_ChamberMedian = c(coef(m_ols)["ChamberMedian"], coef(m_wls_c)["ChamberMedian"], coef(m_wls_b)["ChamberMedian"],
                        b_eiv_r0[1], b_eiv_r05[1], b_simex_r0[1], b_simex_r05[1]),
    b_MajorityMedian = c(coef(m_ols)["MajorityMedian"], coef(m_wls_c)["MajorityMedian"], coef(m_wls_b)["MajorityMedian"],
                         b_eiv_r0[2], b_eiv_r05[2], b_simex_r0[2], b_simex_r05[2]),
    p_Chamb_if_reg = c(pvalue(m_ols)["ChamberMedian"], pvalue(m_wls_c)["ChamberMedian"], pvalue(m_wls_b)["ChamberMedian"],
                       NA, NA, NA, NA),
    p_Maj_if_reg   = c(pvalue(m_ols)["MajorityMedian"], pvalue(m_wls_c)["MajorityMedian"], pvalue(m_wls_b)["MajorityMedian"],
                       NA, NA, NA, NA),
    n = nrow(ds)
  )
}
eiv_df <- bind_rows(eiv_simex_res)
write_csv(eiv_df, file.path(out_dir, "kill_x3_2_3_eiv_simex_wls.csv"))
cat("\n=== 2.3B MEASUREMENT-ERROR ATTACK (OLS vs WLS vs Exact EIV vs SIMEX, Full 49) ===\n")
print(eiv_df, n = 40, width = 160)

# 2.3C: SHARP CROSSING-ZERO / LOCAL-RD MAJORITY-SWITCH TEST (House & Senate & Bicameral)
# Test whether crossing chamber median = 0 (and flipping majority party) has a DISCONTINUOUS jump!
# First check how closely HouseRepMaj / SenateRepMaj aligns with chamber median > 0
cat("\n=== 2.3C SHARP RD CROSSING-ZERO CHECK ===\n")
d_rd_h <- d_full %>% filter(!is.na(hou_chamber), !is.na(HouseRepMaj))
d_rd_s <- d_full %>% filter(!is.na(sen_chamber), !is.na(SenateRepMaj))
cat("House: P(HouseRepMaj==1 | hou_chamber > 0) =", round(mean(d_rd_h$HouseRepMaj[d_rd_h$hou_chamber > 0]), 3),
    "| P(HouseRepMaj==1 | hou_chamber < 0) =", round(mean(d_rd_h$HouseRepMaj[d_rd_h$hou_chamber < 0]), 3), "\n")
cat("Senate: P(SenateRepMaj==1 | sen_chamber > 0) =", round(mean(d_rd_s$SenateRepMaj[d_rd_s$sen_chamber > 0]), 3),
    "| P(SenateRepMaj==1 | sen_chamber < 0) =", round(mean(d_rd_s$SenateRepMaj[d_rd_s$sen_chamber < 0]), 3), "\n")

rd_res <- list()
for (bw in c(0.15, 0.25, 0.35)) {
  for (y in c("climate_irt", "Statutory_6", "policy_updated_economic", "policy_updated_social")) {
    # House local linear RD around hou_chamber = 0 (testing discontinuous jump of HouseRepMaj at floor median = 0!)
    sub_h <- d_rd_h %>% filter(abs(hou_chamber) <= bw, !is.na(.data[[y]]))
    if (nrow(sub_h) >= 40) {
      rd_res[[length(rd_res) + 1]] <- extract_fe(
        tryCatch(feols(as.formula(paste0(y, " ~ HouseRepMaj * hou_chamber | State + Year")), data = sub_h, cluster = ~State), error = function(e) NULL),
        list(chamber = "House", bw = bw, outcome = y, spec = "LocalLinear_TWFE"))
      rd_res[[length(rd_res) + 1]] <- extract_fe(
        tryCatch(feols(as.formula(paste0(y, " ~ HouseRepMaj * hou_chamber | Year")), data = sub_h, cluster = ~State), error = function(e) NULL),
        list(chamber = "House", bw = bw, outcome = y, spec = "LocalLinear_YearFE"))
    }
    # Senate local linear RD around sen_chamber = 0
    sub_s <- d_rd_s %>% filter(abs(sen_chamber) <= bw, !is.na(.data[[y]]))
    if (nrow(sub_s) >= 40) {
      rd_res[[length(rd_res) + 1]] <- extract_fe(
        tryCatch(feols(as.formula(paste0(y, " ~ SenateRepMaj * sen_chamber | State + Year")), data = sub_s, cluster = ~State), error = function(e) NULL),
        list(chamber = "Senate", bw = bw, outcome = y, spec = "LocalLinear_TWFE"))
    }
    # Bicameral local linear RD around ChamberMedian = 0 (UnifiedRep vs UnifiedDem / SplitLeg)
    sub_b <- d_full %>% filter(abs(ChamberMedian) <= bw, !is.na(.data[[y]]))
    if (nrow(sub_b) >= 40) {
      rd_res[[length(rd_res) + 1]] <- extract_fe(
        tryCatch(feols(as.formula(paste0(y, " ~ (UnifiedRep_SM + SplitLeg_SM) + ChamberMedian | State + Year")), data = sub_b, cluster = ~State), error = function(e) NULL),
        list(chamber = "Bicameral", bw = bw, outcome = y, spec = "LocalLinear_TWFE"))
    }
  }
}
rd_df <- bind_rows(rd_res)
write_csv(rd_df, file.path(out_dir, "kill_x3_2_3_sharp_zero_rd.csv"))
cat("\nLocal-RD Discontinuity at Chamber Median = 0 (BW = 0.25, TWFE):\n")
print(rd_df %>% filter(bw == 0.25, spec == "LocalLinear_TWFE", term %in% c("HouseRepMaj", "SenateRepMaj", "UnifiedRep_SM", "SplitLeg_SM", "hou_chamber", "sen_chamber", "ChamberMedian")) %>%
        select(chamber, outcome, term, est, se, t, p, n), n = 40, width = 150)

# 2.3D: LEAD-1 / LEAD-2 PRE-TREND AUDIT ON ChamberMedian & MajorityMedian (Levels TWFE, StateTrend, AND First-Differences Distributed Lag!)
lead_hr_res <- list()
for (sp_nm in c("Disc39_93_16", "HoldoutA10_93_20", "Full49_93_20")) {
  d_sp <- splits_2[[sp_nm]]
  for (y in c("climate_irt", "Statutory_6", "x_rps_targets_bindingonly", "policy_updated_economic")) {
    dy <- d_sp %>% filter(!is.na(.data[[y]]), !is.na(ChamberMedian_lead1), !is.na(ChamberMedian_lead2))
    if (nrow(dy) < 40) next
    lead_hr_res[[length(lead_hr_res) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ ChamberMedian + ChamberMedian_lead1 + ChamberMedian_lead2 + MajorityMedian + MajorityMedian_lead1 + MajorityMedian_lead2 | State + Year")),
            data = dy, cluster = ~State),
      list(split = sp_nm, outcome = y, spec = "Levels_TWFE"))
    lead_hr_res[[length(lead_hr_res) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ ChamberMedian + ChamberMedian_lead1 + ChamberMedian_lead2 + MajorityMedian + MajorityMedian_lead1 + MajorityMedian_lead2 | State + Year + State[Year]")),
            data = dy, cluster = ~State),
      list(split = sp_nm, outcome = y, spec = "Levels_StateTrend"))
  }
}

# First-Differences Distributed Lag (leads -2, -1, contemporaneous 0, lags +1, +2) on Full 49!
d_fd_dl <- panel %>%
  filter(is_Bicameral) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    d_Ch_lead2 = lead(d_ChamberMedian, 2),
    d_Ch_lead1 = lead(d_ChamberMedian, 1),
    d_Ch_lag1  = lag(d_ChamberMedian, 1),
    d_Ch_lag2  = lag(d_ChamberMedian, 2),
    d_Mj_lead2 = lead(d_MajorityMedian, 2),
    d_Mj_lead1 = lead(d_MajorityMedian, 1),
    d_Mj_lag1  = lag(d_MajorityMedian, 1),
    d_Mj_lag2  = lag(d_MajorityMedian, 2)
  ) %>%
  ungroup()

for (y in c("climate_irt", "Statutory_6", "x_rps_targets_bindingonly", "policy_updated_economic")) {
  dy <- d_fd_dl %>%
    arrange(State, Year) %>% group_by(State) %>% mutate(dY = .data[[y]] - lag(.data[[y]], 1)) %>% ungroup() %>%
    filter(BothChambers, !is.na(dY), !is.na(d_Ch_lead2), !is.na(d_Ch_lag2))
  lead_hr_res[[length(lead_hr_res) + 1]] <- extract_fe(
    feols(dY ~ d_Ch_lead2 + d_Ch_lead1 + d_ChamberMedian + d_Ch_lag1 + d_Ch_lag2 | Year, data = dy, cluster = ~State),
    list(split = "Full49_93_20", outcome = y, spec = "FirstDiff_DistLag_ChambOnly"))
  lead_hr_res[[length(lead_hr_res) + 1]] <- extract_fe(
    feols(dY ~ d_Ch_lead2 + d_Ch_lead1 + d_ChamberMedian + d_Ch_lag1 + d_Ch_lag2 +
               d_Mj_lead2 + d_Mj_lead1 + d_MajorityMedian + d_Mj_lag1 + d_Mj_lag2 | Year, data = dy, cluster = ~State),
    list(split = "Full49_93_20", outcome = y, spec = "FirstDiff_DistLag_ChambAndMaj"))
}
lead_hr_df <- bind_rows(lead_hr_res)
write_csv(lead_hr_df, file.path(out_dir, "kill_x3_2_3_leads_pretrends.csv"))

cat("\n=== 2.3D LEAD-1 / LEAD-2 PRE-TRENDS ON ChamberMedian (Full 49) ===\n")
print(lead_hr_df %>% filter(split == "Full49_93_20", outcome %in% c("climate_irt", "Statutory_6")) %>%
        select(outcome, spec, term, est, se, t, p), n = 60, width = 150)

# ==============================================================================
# PART 2.4: HOUSE-vs-SENATE SPLIT KILL-TEST (hou_chamber -> Climate vs sen_chamber -> Econ/Social)
# ==============================================================================
# Reparameterization to get exact SE and p-value on (hou_chamber - sen_chamber):
#   Let AvgCh = (hou_chamber + sen_chamber)/2, DiffCh = (hou_chamber - sen_chamber)/2
#   Then b_H * hou + b_S * sen = (b_H + b_S) * AvgCh + (b_H - b_S) * DiffCh!
#   So coefficient on DiffCh IS EXACTLY (b_hou_chamber - b_sen_chamber)!
hs_res <- list()
for (sp_nm in names(splits_2)) {
  d_sp <- splits_2[[sp_nm]] %>%
    mutate(AvgCh = (hou_chamber + sen_chamber)/2, DiffCh = (hou_chamber - sen_chamber)/2,
           AvgMj = (hou_majority + sen_majority)/2, DiffMj = (hou_majority - sen_majority)/2)
  for (y in c("climate_irt", "Statutory_6", "ClimSum_14", "x_rps_targets_bindingonly", "policy_updated_economic", "policy_updated_social")) {
    dy <- d_sp %>% filter(!is.na(.data[[y]]))
    if (nrow(dy) < 30 || n_distinct(dy$Year) < 2) next
    spec_list <- if (grepl("HoldoutA10", sp_nm)) c("TWFE", "StateTrend") else if (grepl("HoldoutB", sp_nm)) c("TWFE", "RegionYear") else c("TWFE", "RegionYear", "StateTrend")
    for (sp in spec_list) {
      fe_rhs <- switch(sp, TWFE = "State + Year", RegionYear = "State + CensusRegion^Year", StateTrend = "State + Year + State[Year]")
      # Separate House & Senate
      hs_res[[length(hs_res) + 1]] <- extract_fe(
        tryCatch(feols(as.formula(paste0(y, " ~ hou_chamber + hou_majority | ", fe_rhs)), data = dy, cluster = ~State), error = function(e) NULL),
        list(split = sp_nm, outcome = y, spec = sp, model = "House_Only"))
      hs_res[[length(hs_res) + 1]] <- extract_fe(
        tryCatch(feols(as.formula(paste0(y, " ~ sen_chamber + sen_majority | ", fe_rhs)), data = dy, cluster = ~State), error = function(e) NULL),
        list(split = sp_nm, outcome = y, spec = sp, model = "Senate_Only"))
      # Joint House + Senate
      hs_res[[length(hs_res) + 1]] <- extract_fe(
        tryCatch(feols(as.formula(paste0(y, " ~ hou_chamber + hou_majority + sen_chamber + sen_majority | ", fe_rhs)), data = dy, cluster = ~State), error = function(e) NULL),
        list(split = sp_nm, outcome = y, spec = sp, model = "Joint_HS"))
      # Exact Difference Test (coef on DiffCh == b_hou_chamber - b_sen_chamber)
      hs_res[[length(hs_res) + 1]] <- extract_fe(
        tryCatch(feols(as.formula(paste0(y, " ~ AvgCh + DiffCh + hou_majority + sen_majority | ", fe_rhs)), data = dy, cluster = ~State), error = function(e) NULL),
        list(split = sp_nm, outcome = y, spec = sp, model = "Joint_HS_DiffTest"))
    }
  }
}

# Border Pair 101 Joint House vs Senate
for (bp_nm in c("BP35_HoldoutA_93_20", "BP101_Full_93_20")) {
  dbp <- bp_sets[[bp_nm]] %>% mutate(AvgCh = (hou_chamber + sen_chamber)/2, DiffCh = (hou_chamber - sen_chamber)/2)
  for (y in c("climate_irt", "Statutory_6", "policy_updated_economic", "policy_updated_social")) {
    dy <- dbp %>% filter(!is.na(.data[[y]]))
    hs_res[[length(hs_res) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ hou_chamber + hou_majority + sen_chamber + sen_majority | State + PairID^Year")), data = dy, cluster = ~State + PairID),
      list(split = bp_nm, outcome = y, spec = "BorderPair", model = "Joint_HS"))
    hs_res[[length(hs_res) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ AvgCh + DiffCh + hou_majority + sen_majority | State + PairID^Year")), data = dy, cluster = ~State + PairID),
      list(split = bp_nm, outcome = y, spec = "BorderPair", model = "Joint_HS_DiffTest"))
  }
}
hs_df <- bind_rows(hs_res)
write_csv(hs_df, file.path(out_dir, "kill_x3_2_4_house_vs_senate_all.csv"))

cat("\n=== 2.4A HOUSE-vs-SENATE SPLIT ACROSS DISCOVERY, HOLDOUT A, HOLDOUT B, FULL 49, BP101 ===\n")
hs_df %>%
  filter(model %in% c("Joint_HS", "Joint_HS_DiffTest"),
         term %in% c("hou_chamber", "sen_chamber", "DiffCh"),
         spec %in% c("TWFE", "RegionYear", "BorderPair"),
         outcome %in% c("climate_irt", "Statutory_6", "policy_updated_economic", "policy_updated_social")) %>%
  select(outcome, split, spec, term, est, se, t, p, n) %>%
  print(n = 100, width = 160)

# 49/49 LOSO, 4/4 LORO, and B=500 RI on (hou_chamber - sen_chamber) = DiffCh in Full 49 TWFE!
d_hs <- d_full %>% mutate(AvgCh = (hou_chamber + sen_chamber)/2, DiffCh = (hou_chamber - sen_chamber)/2)
loso_hs49 <- bind_rows(lapply(states_49, function(st) {
  sub <- d_hs %>% filter(State != st)
  m_irt  <- feols(climate_irt ~ AvgCh + DiffCh + hou_majority + sen_majority | State + Year, data = sub %>% filter(!is.na(climate_irt)), cluster = ~State)
  m_stat <- feols(Statutory_6 ~ AvgCh + DiffCh + hou_majority + sen_majority | State + Year, data = sub %>% filter(!is.na(Statutory_6)), cluster = ~State)
  m_econ <- feols(policy_updated_economic ~ AvgCh + DiffCh + hou_majority + sen_majority | State + Year, data = sub %>% filter(!is.na(policy_updated_economic)), cluster = ~State)
  tibble(dropped_state = st,
         irt_DiffCh_b = coef(m_irt)["DiffCh"], irt_DiffCh_p = pvalue(m_irt)["DiffCh"],
         stat_DiffCh_b = coef(m_stat)["DiffCh"], stat_DiffCh_p = pvalue(m_stat)["DiffCh"],
         econ_DiffCh_b = coef(m_econ)["DiffCh"], econ_DiffCh_p = pvalue(m_econ)["DiffCh"])
}))
write_csv(loso_hs49, file.path(out_dir, "kill_x3_2_4_loso49_house_vs_senate.csv"))

loro_hs4 <- bind_rows(lapply(sort(unique(d_hs$CensusRegion)), function(rg) {
  sub <- d_hs %>% filter(CensusRegion != rg)
  bind_rows(lapply(c("climate_irt", "Statutory_6", "policy_updated_economic", "policy_updated_social"), function(y) {
    extract_fe(feols(as.formula(paste0(y, " ~ AvgCh + DiffCh + hou_majority + sen_majority | State + Year")),
                     data = sub %>% filter(!is.na(.data[[y]])), cluster = ~State),
               list(dropped_region = rg, outcome = y))
  }))
})) %>% filter(term == "DiffCh")
write_csv(loro_hs4, file.path(out_dir, "kill_x3_2_4_loro4_house_vs_senate.csv"))

# B=500 RI for House-vs-Senate split: randomly swap House <-> Senate label within each state (exact sharp null H0: House == Senate!)
set.seed(20261228)
obs_hs <- sapply(c("climate_irt", "Statutory_6", "policy_updated_economic", "policy_updated_social"), function(y) {
  m <- feols(as.formula(paste0(y, " ~ AvgCh + DiffCh + hou_majority + sen_majority | State + Year")),
             data = d_hs %>% filter(!is.na(.data[[y]])), cluster = ~State)
  coeftable(m)["DiffCh", 3]
})
ri_hs_mat <- matrix(NA_real_, nrow = n_perm, ncol = 4)
colnames(ri_hs_mat) <- c("climate_irt", "Statutory_6", "policy_updated_economic", "policy_updated_social")

for (b in seq_len(n_perm)) {
  # Within each state, flip sign of DiffCh (and swap hou_majority <-> sen_majority) with prob 0.5!
  swap_st <- tibble(State = states_49, sgn = sample(c(-1, 1), length(states_49), replace = TRUE))
  dp <- d_hs %>% left_join(swap_st, by = "State") %>%
    mutate(DiffCh_p = sgn * DiffCh,
           hm_p = ifelse(sgn == 1, hou_majority, sen_majority),
           sm_p = ifelse(sgn == 1, sen_majority, hou_majority))
  for (j in seq_along(colnames(ri_hs_mat))) {
    y <- colnames(ri_hs_mat)[j]
    m <- feols(as.formula(paste0(y, " ~ AvgCh + DiffCh_p + hm_p + sm_p | State + Year")),
               data = dp %>% filter(!is.na(.data[[y]])), cluster = ~State)
    ri_hs_mat[b, j] <- coeftable(m)["DiffCh_p", 3]
  }
}
ri_hs_tbl <- tibble(
  outcome = names(obs_hs),
  obs_t_DiffCh = as.numeric(obs_hs),
  B = n_perm,
  ri_swap_p_2sided = vapply(seq_along(obs_hs), function(j) (1 + sum(abs(ri_hs_mat[, j]) >= abs(obs_hs[j]), na.rm = TRUE)) / (n_perm + 1), numeric(1))
)
write_csv(ri_hs_tbl, file.path(out_dir, "kill_x3_2_4_ri500_house_vs_senate.csv"))

cat("\n=== 2.4B HOUSE-vs-SENATE LOSO, LORO, AND EXACT CHAMBER-SWAP RI (B=500, Full 49 TWFE) ===\n")
cat(sprintf("LOSO DiffCh p<.05: IRT=%.0f%% (max_p=%.4f) | Stat6=%.0f%% (max_p=%.4f) | Econ=%.0f%% (max_p=%.4f)\n",
            100*mean(loso_hs49$irt_DiffCh_p < .05), max(loso_hs49$irt_DiffCh_p),
            100*mean(loso_hs49$stat_DiffCh_p < .05), max(loso_hs49$stat_DiffCh_p),
            100*mean(loso_hs49$econ_DiffCh_p < .05), max(loso_hs49$econ_DiffCh_p)))
print(loro_hs4 %>% select(dropped_region, outcome, est, se, t, p), width = 120)
print(ri_hs_tbl, width = 120)

cat("\nTarget 2 (X3b) kill-test script completed cleanly!\n")
