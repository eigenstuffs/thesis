#!/usr/bin/env Rscript
# Kill-Tester X1 - Step 5: Surgical Forensics on Every Anomaly & Nuance
# 1. Print 107 Border Pairs 2x2 shift-share + full Nuc/Coal/CI event study summary
# 2. Diagnose why BDR_Oil70_to_PR90 flipped in the 35 Holdout-touching border pairs (NY, NH, DE, OR, etc.)
# 3. Diagnose Target 2:
#    (a) Exact 1990-2020 trajectories of the 8 Holdout A coal states (OH, WI, DE, AZ, MS, SC, NH, NY)
#    (b) Why log_SO2 drifted positive partisan in 2010-2019 while log_SO2_CoalBTU stayed ZERO:
#        Compare Percentage-of-1990-Baseline (Pct_1990 = 100 * Y_t / Y_1990) vs log units in stacked CO2-vs-SO2 / CO2-vs-NOx tests!
#    (c) Check 1994->1995 NOx anomaly (was there an EIA NOx reporting break in 1995?)
#    (d) Check Holdout B (2017-2020) specifically on both Target 1 and Target 2!

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 160)
set.seed(20261228)

work_root <- getwd()
data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
out_dir   <- file.path(work_root, "awh/outputs")
cache_dir <- file.path(work_root, "awh/data_cache")

panel   <- readRDS(file.path(cache_dir, "kill_x1_panel_50st_1970_2020.rds"))
borders <- read_csv(file.path(data_root, "state_borders.csv"), show_col_types = FALSE)
decomp  <- read_csv(file.path(out_dir, "kill_x1_02_realignment_2x2_decomp.csv"), show_col_types = FALSE)
era_es  <- read_csv(file.path(out_dir, "kill_x1_02_oilshock_eras_1970_2020.csv"), show_col_types = FALSE)
cs      <- read_csv(file.path(out_dir, "kill_x1_03_cross_section_50states.csv"), show_col_types = FALSE)

# ==============================================================================
# 1. 107 BORDER PAIRS 2x2 SHIFT-SHARE & OIL-SHOCK ERA SUMMARY (NUC, COAL, CI)
# ==============================================================================
cat("\n=== 1A. 107 Border Pairs 2x2 Shift-Share (mass_cult_con_est & policy_updated -> CI_Gross, Coal, Price) ===\n")
print(decomp %>%
        filter(sample == "6_BorderPairs_107",
               outcome %in% c("CarbonIntensity_Gross", "Coal_Share_Elec", "log_PR_ESTCD"),
               Year %in% c(1970, 1980, 1990, 2000, 2010, 2016, 2019, 2020)) %>%
        select(ideol, outcome, Year, r_actual, r_infra_only, r_pol_on_70, r_pol_on_90, diff_infra_minus_pol70) %>%
        mutate(across(where(is.double), ~round(., 3))), n = 50)

cat("\n=== 1B. 1973 Oil-Shock Event Study: Nuc_Share_Elec, Coal_Share_Elec, CarbonIntensity_Gross ===\n")
print(era_es %>%
        filter(outcome %in% c("Nuc_Share_Elec", "Coal_Share_Elec", "CarbonIntensity_Gross"),
               era %in% c("01_1973_75_OPEC1", "03_1981_85_Fork", "04_1986_90_LockIn", "06_1996_00_Dereg", "09_2011_16_LateDisc", "10_2017_20_HoldoutB"),
               spec %in% c("1_Disc40_70_16_TWFE", "2_HoldoutA10_TWFE", "3_HoldoutA9_noHI_TWFE", "4_Full50_TWFE", "5_Full50_RegYr", "6_Contig48_TWFE", "7_Contig48_RegYr", "9_Border107_Diff_2WayClust")) %>%
        select(outcome, spec, era, beta, p) %>%
        pivot_wider(names_from = era, values_from = c(beta, p)) %>%
        select(outcome, spec,
               b_81_85 = `beta_03_1981_85_Fork`, p_81_85 = `p_03_1981_85_Fork`,
               b_86_90 = `beta_04_1986_90_LockIn`, p_86_90 = `p_04_1986_90_LockIn`,
               b_11_16 = `beta_09_2011_16_LateDisc`, p_11_16 = `p_09_2011_16_LateDisc`,
               b_17_20 = `beta_10_2017_20_HoldoutB`, p_17_20 = `p_10_2017_20_HoldoutB`) %>%
        mutate(across(where(is.double), ~round(., 3))), n = 30)

# ==============================================================================
# 2. DIAGNOSE 35 HOLDOUT-TOUCHING BORDER PAIRS ON Oil_Elec_70 -> log_PR_90
# ==============================================================================
cat("\n=== 2. Top Border Pairs in Holdout-Touching 35 by |d_Oil_70| ===\n")
b_cs <- borders %>%
  left_join(cs, by = c("State1" = "State")) %>%
  left_join(cs, by = c("State2" = "State"), suffix = c("_1", "_2")) %>%
  mutate(
    involves_holdout = holdout_state_1 | holdout_state_2,
    d_Oil_70 = Oil_Elec_70_1 - Oil_Elec_70_2,
    d_PR_70  = log_PR_70_1 - log_PR_70_2,
    d_PR_90  = log_PR_90_1 - log_PR_90_2,
    d_dPR_70_90 = d_PR_90 - d_PR_70,
    d_EverDereg = EverDereg_1 - EverDereg_2
  )
print(b_cs %>% filter(involves_holdout) %>% arrange(desc(abs(d_Oil_70))) %>%
        select(State1, State2, Oil_Elec_70_1, Oil_Elec_70_2, d_Oil_70, log_PR_90_1, log_PR_90_2, d_PR_90, d_dPR_70_90, d_EverDereg) %>%
        head(15) %>% mutate(across(where(is.double), ~round(., 3))), n = 15)

# ==============================================================================
# 3. TARGET 2 FORENSICS: HOLDOUT A COAL STATES, LOG-NEAR-ZERO ARTIFACT, & 1995 NOx JUMP
# ==============================================================================
cat("\n=== 3A. Holdout A 8 Coal States: SO2_per_CoalBTU (1990-2004, 2010, 2019) ===\n")
print(panel %>%
        filter(holdout_state, State %in% c("OH", "WI", "DE", "AZ", "MS", "SC", "NH", "NY"),
               Year %in% c(1990, 1992, 1994, 1995, 1996, 1999, 2000, 2001, 2005, 2010, 2019)) %>%
        select(State, Year, SO2_per_CoalBTU) %>%
        pivot_wider(names_from = Year, values_from = SO2_per_CoalBTU) %>%
        mutate(across(where(is.double), ~round(., 3))), n = 15)

cat("\n=== 3B. Check 1994 -> 1995 NOx Anomaly in EIA_emission_annual_1990-2020.csv ===\n")
nox_chk <- panel %>%
  filter(Year %in% 1990:1998) %>%
  group_by(Year) %>%
  summarise(
    tot_Elec_SO2_kmt = sum(Elec_SO2_mt_90, na.rm = TRUE) / 1000,
    tot_Coal_SO2_kmt = sum(Coal_SO2_mt_90, na.rm = TRUE) / 1000,
    tot_Elec_NOx_kmt = sum(Elec_NOx_mt_90, na.rm = TRUE) / 1000,
    tot_Coal_NOx_kmt = sum(Coal_NOx_mt_90, na.rm = TRUE) / 1000,
    med_NOx_CoalBTU  = median(NOx_per_CoalBTU, na.rm = TRUE),
    mean_NOx_CoalBTU = mean(NOx_per_CoalBTU, na.rm = TRUE),
    .groups = "drop"
  )
print(nox_chk %>% mutate(across(where(is.double), ~round(., 3))))

cat("\nTop 8 states by 1994->1995 drop in log_NOx_CoalBTU:\n")
print(panel %>%
        filter(Year %in% c(1994, 1995)) %>%
        select(State, Year, Coal_NOx_mt_90, CLEIB, NOx_per_CoalBTU, SO2_per_CoalBTU) %>%
        pivot_wider(names_from = Year, values_from = c(Coal_NOx_mt_90, CLEIB, NOx_per_CoalBTU, SO2_per_CoalBTU)) %>%
        mutate(d_log_NOx_Coal = log(NOx_per_CoalBTU_1995) - log(NOx_per_CoalBTU_1994)) %>%
        arrange(d_log_NOx_Coal) %>%
        select(State, NOx_per_CoalBTU_1994, NOx_per_CoalBTU_1995, d_log_NOx_Coal, SO2_per_CoalBTU_1994) %>%
        head(10) %>% mutate(across(where(is.double), ~round(., 3))))

# ==============================================================================
# 3C. LOG-NEAR-ZERO ARTIFACT TEST: PCT-OF-1990-BASELINE vs LOG UNITS (SO2, NOx, CO2!)
# ==============================================================================
cat("\n=== 3C. Formal Difference-in-Reductions in % of 1990 Baseline (1990=100) vs Log Units ===\n")
b90 <- panel %>%
  filter(Year == 1990) %>%
  select(State, CensusRegion, holdout_state, contiguous_48,
         pol_90 = policy_updated, Coal_Elec_90 = Coal_Share_Elec,
         SO2_90 = Elec_SO2_mt_90, NOx_90 = Elec_NOx_mt_90, CO2_90 = Elec_CO2_mt_90,
         SO2_CoalBTU_90 = SO2_per_CoalBTU) %>%
  mutate(
    pol_90_z = (pol_90 - mean(pol_90)) / sd(pol_90),
    cons_90  = as.integer(pol_90 > median(pol_90)),
    coal_ge5 = !is.na(Coal_Elec_90) & Coal_Elec_90 >= 0.05,
    S90_clean = replace_na(SO2_CoalBTU_90, 0)
  )

p90_pct <- panel %>%
  filter(Year >= 1990, Year <= 2020) %>%
  left_join(b90 %>% select(-CensusRegion, -holdout_state, -contiguous_48), by = "State") %>%
  mutate(
    t_dec = (Year - 1990) / 10,
    SO2_idx = 100 * Elec_SO2_mt_90 / SO2_90,
    NOx_idx = 100 * Elec_NOx_mt_90 / NOx_90,
    CO2_idx = 100 * Elec_CO2_mt_90 / CO2_90,
    SO2_Coal_idx = ifelse(!is.na(SO2_CoalBTU_90) & SO2_CoalBTU_90 > 0, 100 * SO2_per_CoalBTU / SO2_CoalBTU_90, NA_real_)
  )

# Inspect which states drove log_SO2 partisan drift in 2010-2019 (states with tiny 2019 SO2!)
cat("\nBottom 10 states by 2019 Elec_SO2_mt_90 (driving log_SO2 asymptote near zero!):\n")
print(p90_pct %>% filter(Year == 2019) %>% arrange(Elec_SO2_mt_90) %>%
        select(State, holdout_state, pol_90, SO2_90, Elec_SO2_mt_90, SO2_idx, log_SO2, CO2_idx) %>%
        head(12) %>% mutate(across(where(is.double), ~round(., 2))))

# Run state-level & stacked difference-in-reductions on % of 1990 baseline (1990=100 -> change in % points!)
# Both panel slope (per decade) AND direct 1990->2019 / 1990->2020 cross-sectional % reduction!
pct_rows <- list()
for (yr_end in c(2005, 2016, 2019, 2020)) {
  for (sn in c("1_Disc40", "2_HoldoutA10", "3_Contig48", "4_Full50", "5_Coal42")) {
    d_yr <- switch(sn,
      "1_Disc40"     = p90_pct %>% filter(!holdout_state, Year == yr_end),
      "2_HoldoutA10" = p90_pct %>% filter(holdout_state, Year == yr_end),
      "3_Contig48"   = p90_pct %>% filter(contiguous_48, Year == yr_end),
      "4_Full50"     = p90_pct %>% filter(Year == yr_end),
      "5_Coal42"     = p90_pct %>% filter(coal_ge5, State != "AK", Year == yr_end)
    ) %>%
      mutate(
        pct_chg_SO2 = SO2_idx - 100,
        pct_chg_NOx = NOx_idx - 100,
        pct_chg_CO2 = CO2_idx - 100,
        diff_CO2_minus_SO2 = pct_chg_CO2 - pct_chg_SO2,
        diff_CO2_minus_NOx = pct_chg_CO2 - pct_chg_NOx
      )

    for (yv in c("pct_chg_SO2", "pct_chg_NOx", "pct_chg_CO2", "diff_CO2_minus_SO2", "diff_CO2_minus_NOx")) {
      m1 <- feols(as.formula(paste0(yv, " ~ pol_90_z")), data = d_yr, vcov = "HC1")
      m2 <- feols(as.formula(paste0(yv, " ~ pol_90_z + S90_clean + Coal_Elec_90")), data = d_yr, vcov = "HC1")
      m3 <- if (nrow(d_yr) >= 20) feols(as.formula(paste0(yv, " ~ pol_90_z + S90_clean + Coal_Elec_90 + factor(CensusRegion)")), data = d_yr, vcov = "HC1") else NULL
      # Also simple Cons vs Lib unweighted mean difference
      mean_cons <- mean(d_yr[[yv]][d_yr$cons_90 == 1], na.rm = TRUE)
      mean_lib  <- mean(d_yr[[yv]][d_yr$cons_90 == 0], na.rm = TRUE)
      pct_rows[[length(pct_rows) + 1]] <- tibble(
        yr_end = yr_end, sample = sn, outcome = yv, n = nrow(d_yr),
        mean_cons = mean_cons, mean_lib = mean_lib, gap_cons_minus_lib = mean_cons - mean_lib,
        b_biv = coef(m1)["pol_90_z"], p_biv = pvalue(m1)["pol_90_z"],
        b_ctrl = coef(m2)["pol_90_z"], se_ctrl = se(m2)["pol_90_z"], p_ctrl = pvalue(m2)["pol_90_z"],
        b_reg = if (!is.null(m3)) coef(m3)["pol_90_z"] else NA_real_,
        p_reg = if (!is.null(m3)) pvalue(m3)["pol_90_z"] else NA_real_
      )
    }
  }
}
pct_df <- bind_rows(pct_rows)
write_csv(pct_df, file.path(out_dir, "kill_x1_05_pct_reduction_CO2_vs_SO2_NOx.csv"))

cat("\n--- Percentage Reduction (1990->2019 & 1990->2020): Cons vs Lib & pol_90_z Slope (pp per 1 SD Conservative) ---\n")
print(pct_df %>% filter(yr_end %in% c(2005, 2019, 2020), sample %in% c("1_Disc40", "2_HoldoutA10", "3_Contig48", "5_Coal42")) %>%
        select(yr_end, sample, outcome, mean_cons, mean_lib, gap_cons_minus_lib, b_ctrl, se_ctrl, p_ctrl, b_reg, p_reg) %>%
        mutate(across(where(is.double), ~round(., 2))), n = 65)

# Also run LOSO, LORO, RI (B=500) on Contig 48 pct_chg_CO2 - pct_chg_SO2 (1990->2019 & 1990->2020)!
B <- 500
d48_19 <- p90_pct %>% filter(contiguous_48, Year == 2019) %>%
  mutate(
    pct_chg_SO2 = SO2_idx - 100, pct_chg_NOx = NOx_idx - 100, pct_chg_CO2 = CO2_idx - 100,
    diff_CO2_minus_SO2 = pct_chg_CO2 - pct_chg_SO2,
    diff_CO2_minus_NOx = pct_chg_CO2 - pct_chg_NOx
  )
sts48 <- sort(unique(d48_19$State))
regs  <- sort(unique(d48_19$CensusRegion))

pct_rob <- map_dfr(c("pct_chg_SO2", "pct_chg_NOx", "pct_chg_CO2", "diff_CO2_minus_SO2", "diff_CO2_minus_NOx"), function(yv) {
  fml <- as.formula(paste0(yv, " ~ pol_90_z + S90_clean + Coal_Elec_90"))
  m0 <- feols(fml, data = d48_19, vcov = "HC1")
  b0 <- coef(m0)["pol_90_z"]; se0 <- se(m0)["pol_90_z"]; p0 <- pvalue(m0)["pol_90_z"]
  loso <- map_dfr(sts48, function(st) {
    m <- feols(fml, data = d48_19 %>% filter(State != st), vcov = "HC1")
    tibble(st = st, b = coef(m)["pol_90_z"], p = pvalue(m)["pol_90_z"])
  })
  loro <- map_dfr(regs, function(rg) {
    m <- feols(fml, data = d48_19 %>% filter(CensusRegion != rg), vcov = "HC1")
    tibble(rg = rg, b = coef(m)["pol_90_z"], p = pvalue(m)["pol_90_z"])
  })
  ri_bs <- replicate(B, {
    dp <- d48_19; dp$pol_90_z <- sample(dp$pol_90_z)
    coef(lm(fml, data = dp))["pol_90_z"]
  })
  ri_p <- (1 + sum(abs(ri_bs) >= abs(b0))) / (B + 1)
  # TOST on pp scale (equivalence bound +/- 10 pp and +/- 15 pp)
  df_t <- nrow(d48_19) - 4
  tost10 <- max(pt((b0 - 10)/se0, df_t, lower.tail = TRUE), pt((b0 + 10)/se0, df_t, lower.tail = FALSE))
  tost15 <- max(pt((b0 - 15)/se0, df_t, lower.tail = TRUE), pt((b0 + 15)/se0, df_t, lower.tail = FALSE))
  tibble(
    outcome = yv, beta_pp = b0, se_pp = se0, p = p0,
    tost_p_10pp = tost10, tost_p_15pp = tost15,
    loso_min = min(loso$b), loso_max = max(loso$b), loso_pct_p05 = 100 * mean(loso$p < 0.05), loso_worst = loso$st[which.max(loso$p)],
    loro_min = min(loro$b), loro_max = max(loro$b), loro_pct_p05 = 100 * mean(loro$p < 0.05), loro_worst = loro$rg[which.max(loro$p)],
    ri_p_500 = ri_p
  )
})
write_csv(pct_rob, file.path(out_dir, "kill_x1_05_pct_reduction_loso_loro_ri.csv"))
cat("\n--- Robustness of 1990->2019 Percentage Reductions (Contig 48, pp per 1 SD Conservative) ---\n")
print(pct_rob %>% mutate(across(where(is.double), ~round(., 4))))

# Also check 107 Border Pairs in % reduction (1990->2019)
b_pct19 <- borders %>%
  inner_join(d48_19 %>% select(State, pol_90_z, S90_clean, Coal_Elec_90, pct_chg_SO2, pct_chg_NOx, pct_chg_CO2, diff_CO2_minus_SO2, diff_CO2_minus_NOx),
             by = c("State1" = "State")) %>%
  inner_join(d48_19 %>% select(State, pol_90_z, S90_clean, Coal_Elec_90, pct_chg_SO2, pct_chg_NOx, pct_chg_CO2, diff_CO2_minus_SO2, diff_CO2_minus_NOx),
             by = c("State2" = "State"), suffix = c("_1", "_2")) %>%
  mutate(
    d_pol90 = pol_90_z_1 - pol_90_z_2,
    d_S90   = S90_clean_1 - S90_clean_2,
    d_C90   = Coal_Elec_90_1 - Coal_Elec_90_2,
    d_SO2   = pct_chg_SO2_1 - pct_chg_SO2_2,
    d_NOx   = pct_chg_NOx_1 - pct_chg_NOx_2,
    d_CO2   = pct_chg_CO2_1 - pct_chg_CO2_2,
    d_gap_SO2 = diff_CO2_minus_SO2_1 - diff_CO2_minus_SO2_2,
    d_gap_NOx = diff_CO2_minus_NOx_1 - diff_CO2_minus_NOx_2
  )
bdr_pct_out <- map_dfr(c("d_SO2", "d_NOx", "d_CO2", "d_gap_SO2", "d_gap_NOx"), function(yv) {
  m <- feols(as.formula(paste0(yv, " ~ d_pol90 + d_S90 + d_C90")), data = b_pct19, cluster = ~State1 + State2)
  tibble(outcome = yv, beta_pp = coef(m)["d_pol90"], se_pp = se(m)["d_pol90"], t = tstat(m)["d_pol90"], p = pvalue(m)["d_pol90"])
})
write_csv(bdr_pct_out, file.path(out_dir, "kill_x1_05_border107_pct_reduction_2019.csv"))
cat("\n--- 107 Border Pairs: 1990->2019 Percentage Reductions (pp per 1 SD Conservative) ---\n")
print(bdr_pct_out %>% mutate(across(where(is.double), ~round(., 4))))
