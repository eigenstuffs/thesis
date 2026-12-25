# ==============================================================================
# Kill-Tester X3: Step 3 — Surgical Deep Forensics on Key Paradoxes & Wounds
# 1. Print Full 49 & BP101 Linear Horse-Race summary from Step 2 CSV
# 2. Solve the Target 2 Paradox: Linear vs Cubic vs 5-Bin vs Fine Natural Splines
#    (df=4,5,7) vs Symmetric Cubic (poly(Chamb,3) + poly(Maj,3)) + Holdout-A 10-state LOSO
# 3. Solve the Target 1 SunAb w_ghg_targets_21 LOPO collapse + Exact Pre-trend Wald p
#    + Holdout-A SplitLeg events + Separate 0->1 TOST & ChamberMedian vs PartyControl in Hazard
# 4. Narrow-Flip Economic vs Climate Formal Stacked Contrast & LOSO on d2_econ/d3_econ
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(splines)
  library(tibble)
})
setFixest_notes(FALSE)

work_dir  <- getwd()
cache_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
out_dir   <- file.path(work_dir, "awh/outputs")

panel <- readRDS(file.path(out_dir, "kill_x3_full_panel.rds"))
hr_prev <- read_csv(file.path(out_dir, "kill_x3_2_1_horserace_all_splits.csv"), show_col_types = FALSE)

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

# ==============================================================================
# 1. FULL 49 & BP101 LINEAR / LAG1 / FIRSTDIFF / CTRLCW HORSE-RACE SUMMARY
# ==============================================================================
cat("=== 1. FULL 49 & BORDER PAIRS HORSE-RACE SUMMARY (from kill_x3_2_1_horserace_all_splits.csv) ===\n")
hr_prev %>%
  filter(split %in% c("Full49_93_20", "BP66_Disc_93_16", "BP35_HoldoutA_93_20", "BP101_Full_93_20"),
         outcome %in% c("climate_irt", "Statutory_6", "Statutory_5", "x_rps_targets_bindingonly", "ClimSum_14", "policy_updated_economic", "policy_updated_social"),
         model %in% c("Linear_Chamb_Maj", "Lag1_Chamb_Maj", "FirstDiff", "Linear_Chamb_Maj_CtrlCW"),
         term %in% c("ChamberMedian", "MajorityMedian", "ChamberMedian_lag1", "MajorityMedian_lag1", "d_ChamberMedian", "d_MajorityMedian")) %>%
  select(outcome, split, model, spec, term, est, se, t, p, n) %>%
  print(n = 120, width = 165)

# ==============================================================================
# 2. SOLVE THE CUBIC vs 5-BIN vs SYMMETRIC POLYNOMIAL vs SPLINE PARADOX (Target 2)
# ==============================================================================
d_disc <- panel %>% filter(is_Discovery, is_Bicameral, Year <= 2016, BothChambers)
d_hoA  <- panel %>% filter(is_HoldoutA,  is_Bicameral, Year <= 2020, BothChambers)
d_full <- panel %>% filter(is_Bicameral, Year <= 2020, BothChambers)

paradox_res <- list()
for (sp_nm in c("Disc39_93_16", "HoldoutA10_93_20", "Full49_93_20")) {
  d_sp <- switch(sp_nm, Disc39_93_16 = d_disc, HoldoutA10_93_20 = d_hoA, Full49_93_20 = d_full) %>%
    mutate(
      Maj2 = MajorityMedian^2, Maj3 = MajorityMedian^3,
      ChambBin10 = cut(ChamberMedian, breaks = quantile(ChamberMedian, probs = seq(0, 1, 0.1), na.rm = TRUE), include.lowest = TRUE)
    )
  for (y in c("climate_irt", "Statutory_6", "x_rps_targets_bindingonly", "policy_updated_economic", "policy_updated_social")) {
    dy <- d_sp %>% filter(!is.na(.data[[y]]))
    # (a) Natural spline df=5 of ChamberMedian + MajorityMedian
    paradox_res[[length(paradox_res) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ ns(ChamberMedian, df = 5) + MajorityMedian | State + Year")), data = dy, cluster = ~State),
      list(split = sp_nm, outcome = y, spec = "NS5_Chamb_Plus_Maj"))
    # (b) Natural spline df=7 of ChamberMedian + MajorityMedian
    paradox_res[[length(paradox_res) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ ns(ChamberMedian, df = 7) + MajorityMedian | State + Year")), data = dy, cluster = ~State),
      list(split = sp_nm, outcome = y, spec = "NS7_Chamb_Plus_Maj"))
    # (c) Natural spline df=5 of ChamberMedian + UnifiedRep_SM + SplitLeg_SM
    paradox_res[[length(paradox_res) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ ns(ChamberMedian, df = 5) + UnifiedRep_SM + SplitLeg_SM | State + Year")), data = dy, cluster = ~State),
      list(split = sp_nm, outcome = y, spec = "NS5_Chamb_Plus_Ctrl"))
    # (d) 10-bin deciles of ChamberMedian + MajorityMedian
    paradox_res[[length(paradox_res) + 1]] <- extract_fe(
      feols(as.formula(paste0(y, " ~ ChambBin10 + MajorityMedian | State + Year")), data = dy, cluster = ~State),
      list(split = sp_nm, outcome = y, spec = "Bin10_Chamb_Plus_Maj"))
    # (e) FAIR SYMMETRIC CUBIC: Chamb + Chamb2 + Chamb3 + Maj + Maj2 + Maj3
    m_sym <- feols(as.formula(paste0(y, " ~ ChamberMedian + Chamb2 + Chamb3 + MajorityMedian + Maj2 + Maj3 | State + Year")), data = dy, cluster = ~State)
    paradox_res[[length(paradox_res) + 1]] <- extract_fe(m_sym, list(split = sp_nm, outcome = y, spec = "Symmetric_Cubic_Both"))
    # Joint Wald F-test of ALL 3 Chamber terms vs ALL 3 Majority terms in Symmetric Cubic!
    w_ch <- tryCatch(wald(m_sym, keep = "^Chamb"), error = function(e) list(stat = NA, p = NA))
    w_mj <- tryCatch(wald(m_sym, keep = "^Maj"),   error = function(e) list(stat = NA, p = NA))
    # Also Univariate Cubic Chamber R2 vs Univariate Cubic Majority R2
    m_uc <- feols(as.formula(paste0(y, " ~ ChamberMedian + Chamb2 + Chamb3 | State + Year")), data = dy, cluster = ~State)
    m_um <- feols(as.formula(paste0(y, " ~ MajorityMedian + Maj2 + Maj3 | State + Year")), data = dy, cluster = ~State)
    paradox_res[[length(paradox_res) + 1]] <- tibble(
      term = c("WALD_Chamb3_joint", "WALD_Maj3_joint"),
      est = c(fitstat(m_uc, "wr2")[[1]], fitstat(m_um, "wr2")[[1]]),
      se = c(NA_real_, NA_real_),
      t = c(as.numeric(w_ch$stat), as.numeric(w_mj$stat)),
      p = c(as.numeric(w_ch$p), as.numeric(w_mj$p)),
      n = as.integer(nobs(m_sym)),
      wr2 = fitstat(m_sym, "wr2")[[1]],
      split = sp_nm, outcome = y, spec = "Symmetric_Cubic_Wald_and_UnivWR2"
    )
  }
}
paradox_df <- bind_rows(paradox_res)
write_csv(paradox_df, file.path(out_dir, "kill_x3_3_1_spline_symmetric_cubic_paradox.csv"))

cat("\n=== 2A. NATURAL SPLINE (df=5, df=7) & 10-BIN TEST OF CARTEL EFFECT ===\n")
paradox_df %>%
  filter(spec %in% c("NS5_Chamb_Plus_Maj", "NS7_Chamb_Plus_Maj", "NS5_Chamb_Plus_Ctrl", "Bin10_Chamb_Plus_Maj"),
         term %in% c("MajorityMedian", "UnifiedRep_SM", "SplitLeg_SM")) %>%
  select(outcome, split, spec, term, est, se, t, p, wr2) %>%
  print(n = 80, width = 160)

cat("\n=== 2B. FAIR SYMMETRIC CUBIC (Chamb 1-3 vs Maj 1-3): JOINT WALD F-TESTS & UNIVARIATE WITHIN-R2 ===\n")
paradox_df %>%
  filter(spec == "Symmetric_Cubic_Wald_and_UnivWR2") %>%
  select(outcome, split, term, univ_wr2 = est, wald_F = t, wald_p = p, joint_wr2 = wr2) %>%
  print(n = 40, width = 150)

# Holdout A 10-State LOSO on Linear Horse-Race (which state(s) in Holdout A made MajorityMedian beat linear ChamberMedian?)
hoA_states <- sort(unique(d_hoA$State))
hoA_loso <- bind_rows(lapply(hoA_states, function(st) {
  sub <- d_hoA %>% filter(State != st)
  m_irt  <- feols(climate_irt ~ ChamberMedian + MajorityMedian | State + Year, data = sub %>% filter(!is.na(climate_irt)), cluster = ~State)
  m_stat <- feols(Statutory_6 ~ ChamberMedian + MajorityMedian | State + Year, data = sub %>% filter(!is.na(Statutory_6)), cluster = ~State)
  tibble(dropped_hoA = st,
         irt_Chamb = coef(m_irt)["ChamberMedian"], irt_Maj = coef(m_irt)["MajorityMedian"], irt_Maj_p = pvalue(m_irt)["MajorityMedian"],
         stat_Chamb = coef(m_stat)["ChamberMedian"], stat_Maj = coef(m_stat)["MajorityMedian"], stat_Maj_p = pvalue(m_stat)["MajorityMedian"])
}))
write_csv(hoA_loso, file.path(out_dir, "kill_x3_3_1_holdoutA_loso10_horserace.csv"))
cat("\n=== 2C. HOLDOUT A 10-STATE LOSO ON LINEAR HORSE-RACE ===\n")
print(hoA_loso, width = 140)

# ==============================================================================
# 3. TARGET 1 FORENSICS: SunAb Pre-Trend Wald p + w_ghg_targets_21 LOPO Autopsy
#    + Holdout-A SplitLeg Adoptions + Separate 0->1 TOST & Chamb vs PartyControl in Hazard
# ==============================================================================
p98 <- panel %>% filter(Year >= 1998, Year <= 2018, BothChambers, is_Bicameral)
always_rep <- p98 %>% group_by(State) %>% summarise(fr = first(UnifiedRep_SM[order(Year)]), .groups = "drop") %>% filter(fr == 1) %>% pull(State)
first_rep <- p98 %>% filter(!(State %in% always_rep)) %>% group_by(State) %>%
  summarise(cohort_rep = ifelse(any(UnifiedRep_SM == 1), min(Year[UnifiedRep_SM == 1]), 10000L), .groups = "drop")
es_full <- p98 %>% filter(!(State %in% always_rep)) %>% left_join(first_rep, by = "State")

cat("\n=== 3A. EXACT SUN-ABRAHAM PRE-TRENDS (h = -4..-2) & JOINT WALD TEST (Full 49 RegionYear) ===\n")
sa_pre_res <- list()
for (y in c("Statutory_6", "VolExec_6", "VolExec_Diff6", "climate_irt")) {
  m <- feols(as.formula(paste0(y, " ~ sunab(cohort_rep, Year, ref.p = -1) | State + CensusRegion^Year")), data = es_full, cluster = ~State)
  ct <- coeftable(m)
  rn <- rownames(ct)
  pre_idx <- which(rn %in% c("Year::-4", "Year::-3", "Year::-2"))
  w_pre <- tryCatch(wald(m, keep = c("Year::-4", "Year::-3", "Year::-2")), error = function(e) list(stat = NA, p = NA))
  sa_pre_res[[length(sa_pre_res) + 1]] <- tibble(
    outcome = y,
    h_m4 = ct["Year::-4", 1], p_m4 = ct["Year::-4", 4],
    h_m3 = ct["Year::-3", 1], p_m3 = ct["Year::-3", 4],
    h_m2 = ct["Year::-2", 1], p_m2 = ct["Year::-2", 4],
    h_0  = ct["Year::0", 1],  p_0  = ct["Year::0", 4],
    h_p2 = ct["Year::2", 1],  p_p2 = ct["Year::2", 4],
    h_p4 = ct["Year::4", 1],  p_p4 = ct["Year::4", 4],
    pretrend_wald_F = as.numeric(w_pre$stat),
    pretrend_wald_p = as.numeric(w_pre$p)
  )
}
sa_pre_df <- bind_rows(sa_pre_res)
write_csv(sa_pre_df, file.path(out_dir, "kill_x3_3_2_sunab_exact_pretrends.csv"))
print(sa_pre_df, width = 160)

# AUTOPSY: Why did SunAb VolExec_6 jump +0.713 and collapse to -0.036 when dropping w_ghg_targets_21?!
# Run SunAb separately on EACH of the 6 individual items (lvl1 = VolExec, lvl2 = Statutory)!
ord6 <- c("w_ghg_targets_21", "w_ee_21", "w4_environment_state_rps_21",
          "w_gg_rr_21", "w_mgpo_21", "w_complete_streets_21")
item_sa <- bind_rows(lapply(ord6, function(it) {
  d_it <- es_full %>% mutate(v1 = as.integer(.data[[it]] == 1), v2 = as.integer(.data[[it]] >= 2))
  m1 <- feols(v1 ~ sunab(cohort_rep, Year, ref.p = -1, bin.rel = list("post05" = 0:5)) | State + CensusRegion^Year, data = d_it, cluster = ~State)
  m2 <- feols(v2 ~ sunab(cohort_rep, Year, ref.p = -1, bin.rel = list("post05" = 0:5)) | State + CensusRegion^Year, data = d_it, cluster = ~State)
  ct1 <- coeftable(m1); i1 <- grep("post05", rownames(ct1))[1]
  ct2 <- coeftable(m2); i2 <- grep("post05", rownames(ct2))[1]
  tibble(item = it,
         vol_post05_est = ct1[i1, 1], vol_post05_se = ct1[i1, 2], vol_post05_p = ct1[i1, 4],
         stat_post05_est = ct2[i2, 1], stat_post05_se = ct2[i2, 2], stat_post05_p = ct2[i2, 4])
}))
write_csv(item_sa, file.path(out_dir, "kill_x3_3_2_sunab_item_by_item.csv"))
cat("\n=== 3B. SUN-ABRAHAM ITEM-BY-ITEM AUTOPSY (post05, Full 49 RegionYear) ===\n")
print(item_sa, width = 140)

# Inspect exact treated cohorts in SunAb and which states changed w_ghg_targets_21 around takeover!
cat("\nSunAb treated cohorts (first Rep takeover after 1998):\n")
print(first_rep %>% filter(cohort_rep < 10000L) %>% arrange(cohort_rep, State), n = 30)

# Check Holdout-A SplitLeg adoption events (why did SplitLeg have 6 statutory vs 1 voluntary in Holdout A?)
hoA_split_adopts <- bind_rows(lapply(ord6, function(it) {
  panel %>% filter(is_HoldoutA, is_Bicameral) %>% arrange(State, Year) %>% group_by(State) %>%
    mutate(prev = lag(.data[[it]], 1), curr = .data[[it]]) %>% ungroup() %>%
    filter(BothChambers, SplitLeg_SM == 1, prev == 0, curr >= 1) %>%
    mutate(item = it) %>% select(State, Year, item, prev, curr, ChamberMedian, MajorityMedian)
}))
write_csv(hoA_split_adopts, file.path(out_dir, "kill_x3_3_2_holdoutA_splitleg_adoptions.csv"))
cat("\n=== 3C. HOLDOUT A SplitLeg ADOPTION EVENTS (prev==0, curr>=1) ===\n")
print(hoA_split_adopts, n = 20, width = 120)

# Separate 0->1 TOST Equivalence Test + ChamberMedian vs PartyControl Horse-Race in Stacked Hazard!
haz0 <- bind_rows(lapply(ord6, function(it) {
  panel %>% filter(is_Bicameral) %>% arrange(State, Year) %>% group_by(State) %>%
    mutate(prev = lag(.data[[it]], 1), curr = .data[[it]]) %>% ungroup() %>%
    filter(BothChambers, !is.na(prev), !is.na(curr), prev == 0) %>%
    mutate(item = it, go_vol = as.integer(curr == 1), go_stat = as.integer(curr >= 2))
}))
haz0_st <- bind_rows(haz0 %>% mutate(is_Stat = 0L, adopt = go_vol), haz0 %>% mutate(is_Stat = 1L, adopt = go_stat))

# TOST on 0->1 voluntary hazard (UnifiedRep_SM & SplitLeg_SM in Full 49 RegionYear)
m_v01 <- feols(go_vol ~ UnifiedRep_SM + SplitLeg_SM | State + CensusRegion^Year + item, data = haz0, cluster = ~State)
m_s02 <- feols(go_stat ~ UnifiedRep_SM + SplitLeg_SM | State + CensusRegion^Year + item, data = haz0, cluster = ~State)
t90_49 <- qt(0.95, df = 48)
v01_tost <- tibble(
  term = c("UnifiedRep_SM", "SplitLeg_SM"),
  b_vol01 = coef(m_v01)[c("UnifiedRep_SM", "SplitLeg_SM")],
  se_vol01 = se(m_v01)[c("UnifiedRep_SM", "SplitLeg_SM")],
  p_vol01 = pvalue(m_v01)[c("UnifiedRep_SM", "SplitLeg_SM")],
  vol01_tost90_max_pp = 100 * pmax(abs(b_vol01 - t90_49 * se_vol01), abs(b_vol01 + t90_49 * se_vol01)),
  b_stat02 = coef(m_s02)[c("UnifiedRep_SM", "SplitLeg_SM")],
  se_stat02 = se(m_s02)[c("UnifiedRep_SM", "SplitLeg_SM")],
  p_stat02 = pvalue(m_s02)[c("UnifiedRep_SM", "SplitLeg_SM")]
)
write_csv(v01_tost, file.path(out_dir, "kill_x3_3_2_vol01_tost_vs_stat02.csv"))
cat("\n=== 3D. SEPARATE 0->1 (VOLUNTARY TOST) vs 0->2 (STATUTORY VETO) IN FULL 49 RegionYear ===\n")
print(v01_tost, width = 150)

# Unified Test linking Target 1 and Target 2: is_Stat * (ChamberMedian + MajorityMedian) vs is_Stat * (ChamberMedian + UnifiedRep + SplitLeg)
haz_u1 <- feols(adopt ~ is_Stat * (ChamberMedian + MajorityMedian) | State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat, data = haz0_st, cluster = ~State)
haz_u2 <- feols(adopt ~ is_Stat * (ChamberMedian + Chamb2 + Chamb3 + UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat, data = haz0_st, cluster = ~State)
haz_u3 <- feols(adopt ~ is_Stat * (ChamberMedian + UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat, data = haz0_st, cluster = ~State)
haz_unified <- bind_rows(
  extract_fe(haz_u1, list(spec = "Hazard_Chamb_vs_Maj")),
  extract_fe(haz_u3, list(spec = "Hazard_Chamb_vs_LegCtrl")),
  extract_fe(haz_u2, list(spec = "Hazard_CubicChamb_vs_LegCtrl"))
)
write_csv(haz_unified, file.path(out_dir, "kill_x3_3_2_hazard_unified_chamb_vs_cartel.csv"))
cat("\n=== 3E. UNIFIED TARGET 1 + TARGET 2: DOES FLOOR MEDIAN OR PARTY CONTROL DRIVE THE STATUTORY VETO? ===\n")
print(haz_unified %>% filter(grepl("^is_Stat:", term)) %>% select(spec, term, est, se, t, p), width = 140)

# ==============================================================================
# 4. NARROW-FLIP FORMAL CLIMATE vs ECONOMIC CONTRAST & LOSO ON d2_econ / d3_econ
# ==============================================================================
# Standardize d2_econ, d3_econ, d2_irt (sign-flipped so conservative = +), d2_stat6 (sign-flipped)
nf_contrast <- list()
for (sp_nm in c("Disc39_93_16", "HoldoutA10_93_20", "Full49_93_20")) {
  d_sp <- switch(sp_nm, Disc39_93_16 = d_disc, HoldoutA10_93_20 = d_hoA, Full49_93_20 = d_full)
  # Stack z(d2_econ) [is_Econ=1] vs z(-d2_irt) [is_Econ=0]
  d_s2 <- bind_rows(
    d_sp %>% filter(!is.na(d2_irt)) %>% mutate(is_Econ = 0L, z_dY = (-d2_irt) / sd(d2_irt, na.rm = TRUE)),
    d_sp %>% filter(!is.na(d2_econ)) %>% mutate(is_Econ = 1L, z_dY = d2_econ / sd(d2_econ, na.rm = TRUE))
  )
  d_s3 <- bind_rows(
    d_sp %>% filter(!is.na(d3_irt)) %>% mutate(is_Econ = 0L, z_dY = (-d3_irt) / sd(d3_irt, na.rm = TRUE)),
    d_sp %>% filter(!is.na(d3_econ)) %>% mutate(is_Econ = 1L, z_dY = d3_econ / sd(d3_econ, na.rm = TRUE))
  )
  d_st2 <- bind_rows(
    d_sp %>% filter(!is.na(d2_stat6)) %>% mutate(is_Econ = 0L, z_dY = (-d2_stat6) / sd(d2_stat6, na.rm = TRUE)),
    d_sp %>% filter(!is.na(d2_econ)) %>% mutate(is_Econ = 1L, z_dY = d2_econ / sd(d2_econ, na.rm = TRUE))
  )
  nf_contrast[[length(nf_contrast) + 1]] <- extract_fe(
    feols(z_dY ~ is_Econ * (SignedFlip_Narrow + SignedFlip_Broad) | Year^is_Econ, data = d_s2, cluster = ~State),
    list(split = sp_nm, contrast = "d2_Econ_vs_NegIRT"))
  nf_contrast[[length(nf_contrast) + 1]] <- extract_fe(
    feols(z_dY ~ is_Econ * (SignedFlip_Narrow + SignedFlip_Broad) | Year^is_Econ, data = d_s3, cluster = ~State),
    list(split = sp_nm, contrast = "d3_Econ_vs_NegIRT"))
  nf_contrast[[length(nf_contrast) + 1]] <- extract_fe(
    feols(z_dY ~ is_Econ * (SignedFlip_Narrow + SignedFlip_Broad) | Year^is_Econ, data = d_st2, cluster = ~State),
    list(split = sp_nm, contrast = "d2_Econ_vs_NegStat6"))
}
nf_c_df <- bind_rows(nf_contrast)
write_csv(nf_c_df, file.path(out_dir, "kill_x3_3_3_narrow_flip_econ_vs_climate_contrast.csv"))
cat("\n=== 4A. NARROW-FLIP FORMAL CONTRAST (Economic vs Climate Standardized) ===\n")
print(nf_c_df %>% filter(grepl("SignedFlip_Narrow", term)) %>% select(split, contrast, term, est, se, t, p), width = 140)

# 49/49 LOSO on Full 49 d2_econ and d3_econ Narrow Flip
states_49 <- sort(unique(d_full$State))
nf_econ_loso <- bind_rows(lapply(states_49, function(st) {
  m2 <- feols(d2_econ ~ SignedFlip_Narrow + SignedFlip_Broad | Year, data = d_full %>% filter(State != st, !is.na(d2_econ)), cluster = ~State)
  m3 <- feols(d3_econ ~ SignedFlip_Narrow + SignedFlip_Broad | Year, data = d_full %>% filter(State != st, !is.na(d3_econ)), cluster = ~State)
  tibble(dropped = st,
         d2_econ_NF_b = coef(m2)["SignedFlip_Narrow"], d2_econ_NF_p = pvalue(m2)["SignedFlip_Narrow"],
         d3_econ_NF_b = coef(m3)["SignedFlip_Narrow"], d3_econ_NF_p = pvalue(m3)["SignedFlip_Narrow"])
}))
write_csv(nf_econ_loso, file.path(out_dir, "kill_x3_3_3_narrow_flip_econ_loso49.csv"))
cat(sprintf("\n49/49 LOSO Narrow-Flip Economic Policy: d2_econ range [%.4f, %.4f], %.0f%% p<.05 (max_p=%.4f) | d3_econ range [%.4f, %.4f], %.0f%% p<.05 (max_p=%.4f)\n",
            min(nf_econ_loso$d2_econ_NF_b), max(nf_econ_loso$d2_econ_NF_b), 100*mean(nf_econ_loso$d2_econ_NF_p < .05), max(nf_econ_loso$d2_econ_NF_p),
            min(nf_econ_loso$d3_econ_NF_b), max(nf_econ_loso$d3_econ_NF_b), 100*mean(nf_econ_loso$d3_econ_NF_p < .05), max(nf_econ_loso$d3_econ_NF_p)))

cat("\nStep 3 Deep Forensics completed cleanly!\n")
