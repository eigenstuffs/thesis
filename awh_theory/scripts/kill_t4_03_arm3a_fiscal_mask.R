#!/usr/bin/env Rscript
# kill_t4_03_arm3a_fiscal_mask.R
# Hostile Reviewer 2 Kill-Test for Theory 4, Arm 3A:
#   "The Fiscal Mask (Political Half): Explicit Carbon Caps & ACC2 Hit an Ideological Wall,
#    Whereas Major Gasoline Tax Hikes Cross Party Lines, Driven by Highway-Fund Inflation Erosion"
# STRICT FE DISCIPLINE: State + Year FE ONLY (feols(..., | abb + year, cluster = ~abb)).

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(sensemakr)
})

set.seed(20260403)
wd <- getwd()
out_dir <- file.path(wd, "awh_theory/outputs")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cat("=== ARM 3A KILL-TEST: THE FISCAL MASK (POLITICAL HALF) ===\n")
cat("Working dir:", wd, "\n\n")

panel <- readRDS(file.path(wd, "awh_theory/data/theory_panel_1998_2026.rds"))
df50 <- panel %>%
  filter(split != "dc_special") %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    ln_gastax_nom  = ifelse(z_gasoline_tax_nominal > 0, log(z_gasoline_tax_nominal), NA_real_),
    real_gt_l1     = dplyr::lag(z_gasoline_tax_real_cpi, 1),
    nom_gt_l1      = dplyr::lag(z_gasoline_tax_nominal, 1),
    d_ln_gdp_l1    = dplyr::lag(ln_realgdp_pc, 1) - dplyr::lag(ln_realgdp_pc, 2),
    d3_mgas_prior  = dplyr::lag(ln_motorgas_pc, 1) - dplyr::lag(ln_motorgas_pc, 4),
    d1_mgas_prior  = dplyr::lag(ln_motorgas_pc, 1) - dplyr::lag(ln_motorgas_pc, 2),
    mgas_l1        = dplyr::lag(ln_motorgas_pc, 1),
    # Proxy real highway gas-tax revenue per capita (real $/gal * motor gas Btu / pop)
    rev_gt_pc      = z_gasoline_tax_real_cpi * seds_MGACB / pop,
    ln_rev_gt_pc   = ifelse(!is.na(rev_gt_pc) & rev_gt_pc > 0, log(rev_gt_pc), NA_real_),
    ln_rev_gt_l1   = dplyr::lag(ln_rev_gt_pc, 1),
    d3_rev_gt_prior = dplyr::lag(ln_rev_gt_pc, 1) - dplyr::lag(ln_rev_gt_pc, 4),
    hike_2c        = as.integer(!is.na(d_gastax_nom) & d_gastax_nom >= 0.02),
    hike_4c        = as.integer(!is.na(d_gastax_nom) & d_gastax_nom >= 0.04),
    hike_5c        = as.integer(!is.na(d_gastax_nom) & d_gastax_nom >= 0.05),
    # Cap enactment onset (first year enactment == 1, or compliance == 1)
    cap_en_prev    = dplyr::lag(environment_ghg_cap_audited_enactment, 1),
    cap_au_prev    = dplyr::lag(environment_ghg_cap_audited, 1),
    cap_en_onset   = as.integer(environment_ghg_cap_audited_enactment == 1 & cap_en_prev == 0),
    cap_au_onset   = as.integer(environment_ghg_cap_audited == 1 & cap_au_prev == 0),
    ca_car_clean   = ifelse(year < 2002 & is.na(environment_CA_car_emissions_standards_21), 0, environment_CA_car_emissions_standards_21),
    ca_car_onset   = as.integer(ca_car_clean == 1 & dplyr::lag(ca_car_clean, 1) == 0),
    # Flag variable-rate / CPI-indexed states (states with >= 6 distinct nominal changes >= 0.5c in 1999-2020)
    n_nom_changes_99_20 = sum(!is.na(d_gastax_nom[year >= 1999 & year <= 2020]) & abs(d_gastax_nom[year >= 1999 & year <= 2020]) >= 0.005)
  ) %>%
  ungroup()

# ==============================================================================
# PART 1: PARTISAN ENACTMENT WALL — CARBON CAPS & ACC2 vs GAS TAX HIKES
#   Across Discovery 35, Holdout 15, and Full 50!
# ==============================================================================
cat("=== PART 1A: EXPLICIT CARBON CAPS & ACC2 IDEOLOGICAL WALL (DISC 35, HOLDOUT 15, FULL 50) ===\n")
wall_rows <- list()
for (sm in list(
  list(lbl = "Disc35",    d = df50 %>% filter(split == "discovery")),
  list(lbl = "Holdout15", d = df50 %>% filter(split == "holdout")),
  list(lbl = "Full50",    d = df50)
)) {
  d <- sm$d
  # Cap compliance onset (1999-2020) & enactment onset (1999-2020)
  for (ev in list(
    list(name = "Cap_Compliance_Onset_99_20", sub = d %>% filter(year >= 1999, year <= 2020, cap_au_onset == 1)),
    list(name = "Cap_Enactment_Onset_99_20",  sub = d %>% filter(year >= 1999, year <= 2020, cap_en_onset == 1)),
    list(name = "CA_Car_Stds_Onset_02_20",    sub = d %>% filter(year >= 2002, year <= 2020, ca_car_onset == 1)),
    list(name = "GasTax_Hike_5c_99_20",       sub = d %>% filter(year >= 1999, year <= 2020, hike_5c == 1)),
    list(name = "GasTax_Hike_4c_99_20",       sub = d %>% filter(year >= 1999, year <= 2020, hike_4c == 1)),
    list(name = "GasTax_Hike_2c_99_20",       sub = d %>% filter(year >= 1999, year <= 2020, hike_2c == 1))
  )) {
    s <- ev$sub %>% filter(!is.na(LegControl))
    wall_rows[[length(wall_rows)+1]] <- tibble(
      sample = sm$lbl, event = ev$name, n_events = nrow(s), n_states = n_distinct(s$abb),
      n_dem = sum(s$UnifiedDem == 1, na.rm=TRUE),
      n_split = sum(s$SplitLegislature == 1, na.rm=TRUE),
      n_rep = sum(s$UnifiedRep == 1, na.rm=TRUE),
      pct_dem = ifelse(nrow(s)>0, 100*mean(s$UnifiedDem, na.rm=TRUE), NA_real_),
      pct_split = ifelse(nrow(s)>0, 100*mean(s$SplitLegislature, na.rm=TRUE), NA_real_),
      pct_rep = ifelse(nrow(s)>0, 100*mean(s$UnifiedRep, na.rm=TRUE), NA_real_),
      mean_ideo = ifelse(nrow(s)>0, mean(s$Ideology, na.rm=TRUE), NA_real_),
      max_ideo  = ifelse(nrow(s)>0, max(s$Ideology, na.rm=TRUE), NA_real_)
    )
  }
}
wall_df <- bind_rows(wall_rows)
write_csv(wall_df, file.path(out_dir, "kill_t4_arm3a_partisan_wall.csv"))
print(wall_df %>% mutate(across(where(is.numeric) & !matches("^n_"), ~round(.x, 2))), n = 25, width = 180)

# List EVERY Cap Enactment & Compliance Onset with LegControl and Ideology (Full 50)!
cat("\n--- Audit of ALL Carbon Cap Enactment & Compliance Onsets (1999-2020, Full 50) ---\n")
print(
  df50 %>%
    filter(year >= 1999, year <= 2020, cap_en_onset == 1 | cap_au_onset == 1) %>%
    select(abb, split, year, cap_en_onset, cap_au_onset, LegControl, Ideology, pre21_Ideology) %>%
    arrange(year, abb),
  n = 35, width = 150
)

# Audit ACC2 ZEV Mandate & 2025-2026 pauses on Disc 35, Holdout 15, Full 50!
cat("\n--- PART 1B: ACC2 ZEV MANDATE & 2025-2026 PAUSES (DISC 35, HOLDOUT 15, FULL 50) ---\n")
acc2_ever <- df50 %>%
  group_by(abb, split) %>%
  summarise(
    ever_acc2 = as.integer(any(acc2_zev_mandate == 1, na.rm=TRUE)),
    paused_2526 = as.integer(any(acc2_state_pause_2526 == 1, na.rm=TRUE)),
    pre21_Ideology = first(pre21_Ideology),
    irt_2026 = irt_audited_2026[year == 2026][1],
    .groups = "drop"
  )
print(acc2_ever %>% filter(ever_acc2 == 1 | paused_2526 == 1) %>% arrange(split, pre21_Ideology), n = 25, width = 150)
acc2_sum <- acc2_ever %>%
  group_by(split) %>%
  summarise(
    n_states = n(),
    n_acc2 = sum(ever_acc2),
    n_paused = sum(paused_2526),
    pct_paused = ifelse(n_acc2 > 0, 100 * n_paused / n_acc2, NA_real_),
    mean_ideo_acc2 = mean(pre21_Ideology[ever_acc2 == 1], na.rm=TRUE),
    max_ideo_acc2  = max(pre21_Ideology[ever_acc2 == 1], na.rm=TRUE),
    mean_ideo_non  = mean(pre21_Ideology[ever_acc2 == 0], na.rm=TRUE),
    .groups = "drop"
  )
acc2_sum_all <- acc2_ever %>%
  summarise(
    split = "Full50", n_states = n(), n_acc2 = sum(ever_acc2), n_paused = sum(paused_2526),
    pct_paused = 100 * n_paused / n_acc2,
    mean_ideo_acc2 = mean(pre21_Ideology[ever_acc2 == 1], na.rm=TRUE),
    max_ideo_acc2  = max(pre21_Ideology[ever_acc2 == 1], na.rm=TRUE),
    mean_ideo_non  = mean(pre21_Ideology[ever_acc2 == 0], na.rm=TRUE)
  )
acc2_tbl <- bind_rows(acc2_sum, acc2_sum_all)
write_csv(acc2_tbl, file.path(out_dir, "kill_t4_arm3a_acc2_pauses.csv"))
print(acc2_tbl %>% mutate(across(where(is.numeric) & !matches("^n_"), ~round(.x, 3))), width = 160)

# ==============================================================================
# PART 2: GAS TAX HIKE HAZARD RATES BY LEGISLATIVE CONTROL (DISC 35, HOLDOUT 15, FULL 50)
#   + HOSTILE CHECK: EXCLUDING AUTOMATIC INDEXED/VARIABLE-RATE STATES!
# ==============================================================================
cat("\n=== PART 2: GAS TAX HIKE HAZARD RATES BY LEG CONTROL (1999-2020) ===\n")
cat("States with >=6 nominal changes (>=0.5c) in 1999-2020 (likely variable-rate / CPI-indexed):\n")
var_states <- df50 %>% filter(year == 2020, n_nom_changes_99_20 >= 6) %>%
  select(abb, split, n_nom_changes_99_20) %>% arrange(desc(n_nom_changes_99_20))
print(var_states, n = 25)

hazard_rows <- list()
for (sm in list(
  list(lbl = "Disc35_All",         d = df50 %>% filter(split == "discovery", year >= 1999, year <= 2020, !is.na(LegControl))),
  list(lbl = "Holdout15_All",      d = df50 %>% filter(split == "holdout",   year >= 1999, year <= 2020, !is.na(LegControl))),
  list(lbl = "Full50_All",         d = df50 %>% filter(year >= 1999, year <= 2020, !is.na(LegControl))),
  list(lbl = "Full50_ExclVarRate", d = df50 %>% filter(year >= 1999, year <= 2020, !is.na(LegControl), n_nom_changes_99_20 < 6))
)) {
  h <- sm$d %>%
    group_by(LegControl) %>%
    summarise(
      sample = sm$lbl,
      state_years = n(),
      n_5c = sum(hike_5c, na.rm=TRUE), rate_5c_pct = 100 * mean(hike_5c, na.rm=TRUE),
      n_4c = sum(hike_4c, na.rm=TRUE), rate_4c_pct = 100 * mean(hike_4c, na.rm=TRUE),
      n_2c = sum(hike_2c, na.rm=TRUE), rate_2c_pct = 100 * mean(hike_2c, na.rm=TRUE),
      mean_d_nom_cents = 100 * mean(d_gastax_nom, na.rm=TRUE),
      .groups = "drop"
    )
  hazard_rows[[length(hazard_rows)+1]] <- h
}
hazard_df <- bind_rows(hazard_rows)
write_csv(hazard_df, file.path(out_dir, "kill_t4_arm3a_gastax_hazard_by_legcontrol.csv"))
print(hazard_df %>% mutate(across(where(is.numeric) & !matches("state_years|^n_"), ~round(.x, 2))), n = 20, width = 180)

# Print ALL >=5c hikes in Holdout 15 (1999-2026) so Reviewer 2 can inspect every single one!
cat("\n--- ALL >=5c Nominal Gas Tax Hikes in HOLDOUT 15 (1999-2026) ---\n")
h15_hikes <- df50 %>%
  filter(split == "holdout", year >= 1999, hike_5c == 1) %>%
  select(abb, year, d_gastax_nom, z_gasoline_tax_nominal, real_gt_l1, LegControl, Ideology, pre21_Ideology, n_nom_changes_99_20) %>%
  arrange(year, abb)
write_csv(h15_hikes, file.path(out_dir, "kill_t4_arm3a_holdout15_major_hikes.csv"))
print(h15_hikes, n = 40, width = 160)

# ==============================================================================
# PART 3: WHAT TRIGGERS GAS TAX HIKES? INFLATION EROSION (real_gt_l1) vs IDEOLOGY vs PRIOR GAS DROP
#   State + Year FE (2000-2020) across Disc 35, Holdout 15, Full 50, & Full 50 Excl Variable-Rate!
# ==============================================================================
cat("\n=== PART 3: TRIGGERS OF GAS TAX HIKES (STATE + YEAR FE, 2000-2020) ===\n")
trig_rows <- list()
for (sm in list(
  list(lbl = "Disc35",             d = df50 %>% filter(split == "discovery", year >= 2000, year <= 2020)),
  list(lbl = "Holdout15",          d = df50 %>% filter(split == "holdout",   year >= 2000, year <= 2020)),
  list(lbl = "Full50",             d = df50 %>% filter(year >= 2000, year <= 2020)),
  list(lbl = "Full50_ExclVarRate", d = df50 %>% filter(year >= 2000, year <= 2020, n_nom_changes_99_20 < 6))
)) {
  for (dv in c("hike_5c", "hike_4c", "hike_2c", "d_gastax_nom")) {
    # Spec 1: Baseline Fiscal Mask (real_gt_l1 + Ideology + UnifiedRep + SplitLegislature + d_ln_gdp_l1)
    m1 <- feols(as.formula(paste0(dv, " ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature + d_ln_gdp_l1 | abb + year")),
                data = sm$d, cluster = ~abb)
    ct1 <- coeftable(m1)
    for (tm in rownames(ct1)) {
      trig_rows[[length(trig_rows)+1]] <- tibble(sample=sm$lbl, spec="Baseline_FiscalMask", dv=dv, term=tm,
                                                 beta=ct1[tm,1], se=ct1[tm,2], tstat=ct1[tm,3], pval=ct1[tm,4], n=nobs(m1))
    }
    # Spec 2: Add Prior Motor Gas Consumption Drop (d3_mgas_prior + mgas_l1) to test reverse causality!
    m2 <- feols(as.formula(paste0(dv, " ~ real_gt_l1 + d3_mgas_prior + mgas_l1 + Ideology + UnifiedRep + SplitLegislature + d_ln_gdp_l1 | abb + year")),
                data = sm$d, cluster = ~abb)
    ct2 <- coeftable(m2)
    for (tm in rownames(ct2)) {
      trig_rows[[length(trig_rows)+1]] <- tibble(sample=sm$lbl, spec="With_PriorMgas_RevCaus", dv=dv, term=tm,
                                                 beta=ct2[tm,1], se=ct2[tm,2], tstat=ct2[tm,3], pval=ct2[tm,4], n=nobs(m2))
    }
    # Spec 3: Test proxy highway revenue per capita erosion (ln_rev_gt_l1 + d3_rev_gt_prior)
    m3 <- feols(as.formula(paste0(dv, " ~ ln_rev_gt_l1 + d3_rev_gt_prior + Ideology + UnifiedRep + SplitLegislature | abb + year")),
                data = sm$d, cluster = ~abb)
    ct3 <- coeftable(m3)
    for (tm in rownames(ct3)) {
      trig_rows[[length(trig_rows)+1]] <- tibble(sample=sm$lbl, spec="HighwayRev_Erosion", dv=dv, term=tm,
                                                 beta=ct3[tm,1], se=ct3[tm,2], tstat=ct3[tm,3], pval=ct3[tm,4], n=nobs(m3))
    }
  }
}
trig_df <- bind_rows(trig_rows)
write_csv(trig_df, file.path(out_dir, "kill_t4_arm3a_hike_triggers_twfe.csv"))

fmt_b <- function(b, se, p) sprintf("%+.3f (%.3f)%s", b, se, ifelse(p<0.01,"***",ifelse(p<0.05,"**",ifelse(p<0.1,"*",""))))
for (dv_show in c("hike_5c", "hike_2c", "d_gastax_nom")) {
  cat(sprintf("\n--- Triggers for DV = %s (Baseline_FiscalMask) ---\n", dv_show))
  print(
    trig_df %>%
      filter(spec == "Baseline_FiscalMask", dv == dv_show) %>%
      mutate(cell = fmt_b(beta, se, pval)) %>%
      select(term, sample, cell) %>%
      pivot_wider(names_from = sample, values_from = cell),
    n = 10, width = 180
  )
}

cat("\n--- Reverse-Causality Check inside Trigger Model (With_PriorMgas_RevCaus, DV = d_gastax_nom & hike_5c) ---\n")
print(
  trig_df %>%
    filter(spec == "With_PriorMgas_RevCaus", dv %in% c("hike_5c", "hike_2c", "d_gastax_nom"),
           term %in% c("real_gt_l1", "d3_mgas_prior", "mgas_l1", "Ideology", "UnifiedRep", "SplitLegislature")) %>%
    mutate(cell = fmt_b(beta, se, pval)) %>%
    select(dv, term, sample, cell) %>%
    pivot_wider(names_from = sample, values_from = cell),
  n = 20, width = 190
)

# ==============================================================================
# PART 4: FRAGILITY SUITE FOR FISCAL MASK (50-STATE LOSO, 4-REGION LORO, 1000-PERM RI, SENSEMAKR)
#   Focus: real_gt_l1 erosion trigger & Ideology null on Full 50 (2000-2020)
# ==============================================================================
cat("\n=== PART 4: FRAGILITY SUITE ON FISCAL MASK (Full 50, 2000-2020) ===\n")
d_fm <- df50 %>% filter(year >= 2000, year <= 2020, !is.na(real_gt_l1), !is.na(Ideology), !is.na(UnifiedRep), !is.na(d_ln_gdp_l1))

# 4A. 50-state LOSO
loso_fm <- bind_rows(lapply(c("NONE", sort(unique(d_fm$abb))), function(st) {
  ds <- if (st == "NONE") d_fm else d_fm %>% filter(abb != st)
  m5 <- feols(hike_5c ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature + d_ln_gdp_l1 | abb + year, data = ds, cluster = ~abb)
  md <- feols(d_gastax_nom ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature + d_ln_gdp_l1 | abb + year, data = ds, cluster = ~abb)
  tibble(
    dropped = st,
    h5_real_b = coeftable(m5)["real_gt_l1", 1], h5_real_p = coeftable(m5)["real_gt_l1", 4],
    h5_ideo_b = coeftable(m5)["Ideology", 1],   h5_ideo_p = coeftable(m5)["Ideology", 4],
    dn_real_b = coeftable(md)["real_gt_l1", 1], dn_real_p = coeftable(md)["real_gt_l1", 4],
    dn_ideo_b = coeftable(md)["Ideology", 1],   dn_ideo_p = coeftable(md)["Ideology", 4]
  )
}))
write_csv(loso_fm, file.path(out_dir, "kill_t4_arm3a_loso_50.csv"))
cat(sprintf("LOSO 50-state (hike_5c ~ real_gt_l1): b in [%+.3f, %+.3f], max_p=%.4f (drop %s) | Ideology min_p=%.4f\n",
            min(loso_fm$h5_real_b), max(loso_fm$h5_real_b), max(loso_fm$h5_real_p),
            loso_fm$dropped[which.max(loso_fm$h5_real_p)], min(loso_fm$h5_ideo_p)))
cat(sprintf("LOSO 50-state (d_gastax_nom ~ real_gt_l1): b in [%+.3f, %+.3f], max_p=%.4f (drop %s) | Ideology min_p=%.4f\n",
            min(loso_fm$dn_real_b), max(loso_fm$dn_real_b), max(loso_fm$dn_real_p),
            loso_fm$dropped[which.max(loso_fm$dn_real_p)], min(loso_fm$dn_ideo_p)))

# 4B. 4-Region LORO
loro_fm <- bind_rows(lapply(c("NONE", sort(unique(na.omit(d_fm$census_region)))), function(reg) {
  ds <- if (reg == "NONE") d_fm else d_fm %>% filter(census_region != reg)
  m5 <- feols(hike_5c ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature + d_ln_gdp_l1 | abb + year, data = ds, cluster = ~abb)
  md <- feols(d_gastax_nom ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature + d_ln_gdp_l1 | abb + year, data = ds, cluster = ~abb)
  tibble(
    dropped_region = reg, n = nobs(m5),
    h5_real = fmt_b(coeftable(m5)["real_gt_l1",1], coeftable(m5)["real_gt_l1",2], coeftable(m5)["real_gt_l1",4]),
    h5_ideo = fmt_b(coeftable(m5)["Ideology",1],   coeftable(m5)["Ideology",2],   coeftable(m5)["Ideology",4]),
    h5_rep  = fmt_b(coeftable(m5)["UnifiedRep",1], coeftable(m5)["UnifiedRep",2], coeftable(m5)["UnifiedRep",4]),
    dn_real = fmt_b(coeftable(md)["real_gt_l1",1], coeftable(md)["real_gt_l1",2], coeftable(md)["real_gt_l1",4]),
    dn_ideo = fmt_b(coeftable(md)["Ideology",1],   coeftable(md)["Ideology",2],   coeftable(md)["Ideology",4])
  )
}))
write_csv(loro_fm, file.path(out_dir, "kill_t4_arm3a_loro_4region.csv"))
print(loro_fm, width = 180)

# 4C. 1,000-Permutation RI (permute state-level real_gt_l1 trajectories across states, or note that real_gt_l1 is lagged dependent level!
# WAIT: A sharp Reviewer 2 check! In dynamic panel Y_t = (X_t - X_{t-1}) ~ X_{t-1} | state FE, there is Nickell / mean-reversion bias!!
# OH!! WHAT A CATCH BY HOSTILE REVIEWER 2!! Let's check Nickell bias in d_gastax_nom ~ real_gt_l1 | abb + year!!)
cat("\n=== HOSTILE REVIEWER 2 TRAP CHECK: NICKELL / MEAN-REVERSION BIAS IN d_gastax_nom ~ real_gt_l1 | abb + year! ===\n")
# Think! If a state had a BIG hike in year t-1, real_gt_l1 is HIGH in year t, so it is less likely to hike AGAIN in year t,
# AND even pure white-noise AR(1) / random-walk steps regressed on lagged level with State FE have NEGATIVE Nickell bias ~ -1/(T-1)!
# Let's test: (1) POOLED OLS (no State FE, only Year FE!), (2) Years-since-last-hike / cumulative real erosion since last hike,
# (3) Cross-state test: do states with LOW real gas tax in 2000 hike more over 2000-2020?,
# (4) Placebo simulation: random walk with NO erosion trigger + State FE -> how big is pure Nickell bias?!
m_pool_h5 <- feols(hike_5c ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature + d_ln_gdp_l1 | year, data = d_fm, cluster = ~abb)
m_pool_dn <- feols(d_gastax_nom ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature + d_ln_gdp_l1 | year, data = d_fm, cluster = ~abb)
cat("WITHOUT State FE (Year FE only — eliminates Nickell bias!):\n")
cat("  hike_5c ~ real_gt_l1 (Year FE only):      ", fmt_b(coeftable(m_pool_h5)["real_gt_l1",1], coeftable(m_pool_h5)["real_gt_l1",2], coeftable(m_pool_h5)["real_gt_l1",4]), "\n")
cat("  d_gastax_nom ~ real_gt_l1 (Year FE only): ", fmt_b(coeftable(m_pool_dn)["real_gt_l1",1], coeftable(m_pool_dn)["real_gt_l1",2], coeftable(m_pool_dn)["real_gt_l1",4]), "\n")

# Compute exact cumulative CPI erosion since last statutory hike (>= 1c) — genuinely exogenous to State FE!
d_eros <- df50 %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    cpi_idx = electricityprice_nominal / electricityprice_real2024, # ~ CPI / CPI_2024
    # Wait: check exact CPI from z_gasoline_tax_nominal / z_gasoline_tax_real_cpi!
    cpi_gt  = z_gasoline_tax_nominal / z_gasoline_tax_real_cpi,
    any_hike_1c = as.integer(!is.na(d_gastax_nom) & d_gastax_nom >= 0.01)
  ) %>%
  mutate(
    # Years since last nominal hike >= 1c (lagged by 1 so strictly predetermined!)
    yrs_since_hike = {
      ysh <- rep(NA_real_, n())
      cnt <- 0
      for (i in seq_len(n())) {
        ysh[i] <- cnt
        if (!is.na(any_hike_1c[i]) && any_hike_1c[i] == 1) cnt <- 0 else cnt <- cnt + 1
      }
      ysh
    },
    # Cumulative % real erosion since last hike (or since 1998): 1 - cpi_last_hike / cpi_{t-1}
    cum_cpi_erosion_pct = {
      er <- rep(NA_real_, n())
      ref_cpi <- cpi_gt[1]
      for (i in seq_len(n())) {
        er[i] <- if (i == 1) 0 else 100 * (1 - ref_cpi / cpi_gt[i - 1])
        if (!is.na(any_hike_1c[i]) && any_hike_1c[i] == 1 && !is.na(cpi_gt[i])) ref_cpi <- cpi_gt[i]
      }
      er
    }
  ) %>%
  ungroup() %>%
  filter(year >= 2000, year <= 2020, !is.na(Ideology), !is.na(UnifiedRep))

m_er_pool <- feols(hike_5c ~ cum_cpi_erosion_pct + Ideology + UnifiedRep + SplitLegislature | year, data = d_eros, cluster = ~abb)
m_er_fe   <- feols(hike_5c ~ cum_cpi_erosion_pct + Ideology + UnifiedRep + SplitLegislature | abb + year, data = d_eros, cluster = ~abb)
m_ys_pool <- feols(hike_5c ~ yrs_since_hike + Ideology + UnifiedRep + SplitLegislature | year, data = d_eros, cluster = ~abb)
m_ys_fe   <- feols(hike_5c ~ yrs_since_hike + Ideology + UnifiedRep + SplitLegislature | abb + year, data = d_eros, cluster = ~abb)

nickell_tbl <- tibble(
  spec = c("Real_GT_l1_YearFE_Only", "Real_GT_l1_StateYearFE",
           "CumCPI_ErosionPct_YearFE_Only", "CumCPI_ErosionPct_StateYearFE",
           "YrsSinceHike_YearFE_Only", "YrsSinceHike_StateYearFE"),
  dv = "hike_5c",
  trigger_b = c(coeftable(m_pool_h5)[1,1], coeftable(feols(hike_5c ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature + d_ln_gdp_l1 | abb + year, data=d_fm, cluster=~abb))[1,1],
                coeftable(m_er_pool)[1,1], coeftable(m_er_fe)[1,1],
                coeftable(m_ys_pool)[1,1], coeftable(m_ys_fe)[1,1]),
  trigger_se = c(coeftable(m_pool_h5)[1,2], coeftable(feols(hike_5c ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature + d_ln_gdp_l1 | abb + year, data=d_fm, cluster=~abb))[1,2],
                 coeftable(m_er_pool)[1,2], coeftable(m_er_fe)[1,2],
                 coeftable(m_ys_pool)[1,2], coeftable(m_ys_fe)[1,2]),
  trigger_p = c(coeftable(m_pool_h5)[1,4], coeftable(feols(hike_5c ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature + d_ln_gdp_l1 | abb + year, data=d_fm, cluster=~abb))[1,4],
                coeftable(m_er_pool)[1,4], coeftable(m_er_fe)[1,4],
                coeftable(m_ys_pool)[1,4], coeftable(m_ys_fe)[1,4]),
  ideo_p = c(coeftable(m_pool_h5)["Ideology",4], coeftable(feols(hike_5c ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature + d_ln_gdp_l1 | abb + year, data=d_fm, cluster=~abb))["Ideology",4],
             coeftable(m_er_pool)["Ideology",4], coeftable(m_er_fe)["Ideology",4],
             coeftable(m_ys_pool)["Ideology",4], coeftable(m_ys_fe)["Ideology",4])
)
write_csv(nickell_tbl, file.path(out_dir, "kill_t4_arm3a_nickell_and_erosion_test.csv"))
print(nickell_tbl %>% mutate(across(where(is.numeric), ~round(.x, 4))), width = 160)

# 4D. sensemakr on Year-FE-only AND State+Year-FE erosion models
m5_fe <- feols(hike_5c ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature + d_ln_gdp_l1 | abb + year, data = d_fm, cluster = ~abb)
ss_fe   <- sensemakr::sensitivity_stats(coeftable(m5_fe)["real_gt_l1",1], coeftable(m5_fe)["real_gt_l1",2], dof = 49, q = 1, alpha = 0.05)
ss_pool <- sensemakr::sensitivity_stats(coeftable(m_pool_h5)["real_gt_l1",1], coeftable(m_pool_h5)["real_gt_l1",2], dof = 49, q = 1, alpha = 0.05)
ss_er   <- sensemakr::sensitivity_stats(coeftable(m_er_pool)["cum_cpi_erosion_pct",1], coeftable(m_er_pool)["cum_cpi_erosion_pct",2], dof = 49, q = 1, alpha = 0.05)
sm_fm <- tibble(
  model = c("hike5c_real_gt_l1_StateYearFE", "hike5c_real_gt_l1_YearFE_Only", "hike5c_cum_cpi_erosion_YearFE_Only"),
  beta = c(coeftable(m5_fe)["real_gt_l1",1], coeftable(m_pool_h5)["real_gt_l1",1], coeftable(m_er_pool)["cum_cpi_erosion_pct",1]),
  se_cl = c(coeftable(m5_fe)["real_gt_l1",2], coeftable(m_pool_h5)["real_gt_l1",2], coeftable(m_er_pool)["cum_cpi_erosion_pct",2]),
  rv_q_cl = c(ss_fe$rv_q, ss_pool$rv_q, ss_er$rv_q),
  rv_qa_cl = c(ss_fe$rv_qa, ss_pool$rv_qa, ss_er$rv_qa)
)
write_csv(sm_fm, file.path(out_dir, "kill_t4_arm3a_sensemakr.csv"))
print(sm_fm %>% mutate(across(where(is.numeric), ~round(.x, 4))), width = 140)

# 4E. 1,000-perm RI for Year-FE-only hike_5c ~ real_gt_l1 AND cum_cpi_erosion_pct (permuting state outcome trajectories)
cat("\n--- 1,000-Perm RI for Erosion Trigger (Year FE only, avoiding Nickell mechanical artifact) ---\n")
B <- 1000
st_list <- sort(unique(d_eros$abb))
obs_b_er <- unname(coeftable(m_er_pool)["cum_cpi_erosion_pct", 1])
obs_b_rl <- unname(coeftable(m_pool_h5)["real_gt_l1", 1])
perm_er <- numeric(B); perm_rl <- numeric(B)
# Residualize X and Y on Year FE + covariates
for (b in seq_len(B)) {
  perm_map <- setNames(sample(st_list), st_list)
  dp <- d_eros %>% mutate(abb_p = perm_map[abb]) %>%
    select(abb_p, year, hike_5c) %>%
    rename(abb = abb_p, hike_5c_p = hike_5c)
  dm <- d_eros %>% select(-hike_5c) %>% inner_join(dp, by = c("abb", "year"))
  perm_er[b] <- unname(coef(feols(hike_5c_p ~ cum_cpi_erosion_pct + Ideology + UnifiedRep + SplitLegislature | year, data = dm))["cum_cpi_erosion_pct"])
  perm_rl[b] <- unname(coef(feols(hike_5c_p ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature | year, data = dm))["real_gt_l1"])
}
ri_fm <- tibble(
  trigger = c("cum_cpi_erosion_pct_YearFE", "real_gt_l1_YearFE"),
  b_obs = c(obs_b_er, obs_b_rl),
  p_cl  = c(coeftable(m_er_pool)["cum_cpi_erosion_pct", 4], coeftable(m_pool_h5)["real_gt_l1", 4]),
  p_ri_2sided = c((1 + sum(abs(perm_er) >= abs(obs_b_er))) / (B + 1),
                  (1 + sum(abs(perm_rl) >= abs(obs_b_rl))) / (B + 1)),
  B = B
)
write_csv(ri_fm, file.path(out_dir, "kill_t4_arm3a_ri_1000.csv"))
print(ri_fm %>% mutate(across(where(is.numeric) & !matches("^B$"), ~round(.x, 4))), width = 140)

cat("\nDONE kill_t4_03_arm3a_fiscal_mask.R\n")
