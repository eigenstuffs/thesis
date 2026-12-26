#!/usr/bin/env Rscript
# hunt6_06_rigorous_checks.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery").
# Phase 5: Rigorous Falsification, Event Studies, Lead-Lag Checks & Stress Tests
#   1. Gas Tax Reverse-Causality & Event-Study Test (does falling gasoline consumption trigger tax hikes?
#      Lead-lag test + dynamic event study around first >=5c nominal gas tax hike!)
#   2. Climate Plan & Binding RPS Event-Study Pre-Trend Test (is D3_SymbolicProc's CO2 coef pre-trend selection?)
#   3. Paradox Meta-Correlation Robustness (t-3 lags, 2000-2024 Long-Diffs, drop Gas Tax outlier check!)
#   4. Exact Year-by-Year Dimensionality Collapse Curve (1999-2026: PC1 %var & lam1/lam2)
#   5. Horseshoe Net-Billing Split-Sample Mechanism Check (Blue states: solar_dist_19 vs Red states: utility capture)
#   6. Raw Data Audit of Surprising 2020->2026 IRT Movers (ID, WY, MA) to ensure zero IRT measurement artifacts!

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(lmtest)
  library(sandwich)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory"
out_dir  <- file.path(base_dir, "outputs")

# STRICT QUARANTINE LOAD
raw_panel <- readRDS(file.path(base_dir, "data/theory_panel_1998_2026.rds"))
df <- raw_panel %>% filter(split == "discovery")
rm(raw_panel)

stopifnot(
  n_distinct(df$abb) == 35,
  all(df$split == "discovery"),
  !("DC" %in% df$abb),
  nrow(df) == 1015
)

zstd <- function(x) {
  s <- sd(x, na.rm = TRUE)
  if (is.na(s) || s == 0) return(rep(NA_real_, length(x)))
  (x - mean(x, na.rm = TRUE)) / s
}

df <- df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    ca_car_std_clean = ifelse(year < 2002 & is.na(environment_CA_car_emissions_standards_21), 0,
                              environment_CA_car_emissions_standards_21),
    x_eers_ffill = x_eers,
    ln_gastax_nom = log(z_gasoline_tax_nominal)
  ) %>%
  tidyr::fill(x_eers_ffill, .direction = "down") %>%
  ungroup()

# -------------------------------------------------------------------------
# 1. GAS TAX LEAD-LAG FALSIFICATION, REVERSE-CAUSALITY CHECK & EVENT STUDY!
# -------------------------------------------------------------------------
cat("=== STRESS TEST 1A: GAS TAX LEAD-LAG FALSIFICATION (STATE+YEAR FE) ===\n")
df_ll <- df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    gt_f3 = lead(ln_gastax_nom, 3),
    gt_f2 = lead(ln_gastax_nom, 2),
    gt_f1 = lead(ln_gastax_nom, 1),
    gt_0  = ln_gastax_nom,
    gt_l1 = lag(ln_gastax_nom, 1),
    gt_l2 = lag(ln_gastax_nom, 2),
    gt_l3 = lag(ln_gastax_nom, 3),
    d_gt_f2 = lead(ln_gastax_nom, 2) - lead(ln_gastax_nom, 1),
    d_gt_f1 = lead(ln_gastax_nom, 1) - ln_gastax_nom,
    d_gt_0  = ln_gastax_nom - lag(ln_gastax_nom, 1),
    d_gt_l1 = lag(ln_gastax_nom, 1) - lag(ln_gastax_nom, 2),
    d_gt_l2 = lag(ln_gastax_nom, 2) - lag(ln_gastax_nom, 3),
    # Reverse causality check: does PRIOR drop in motor gas sales trigger a gas tax hike?
    d3_mgas_prior = lag(ln_motorgas_pc, 1) - lag(ln_motorgas_pc, 4),
    d1_mgas_prior = lag(ln_motorgas_pc, 1) - lag(ln_motorgas_pc, 2),
    mgas_l1       = lag(ln_motorgas_pc, 1),
    real_gt_l1    = lag(z_gasoline_tax_real_cpi, 1),
    hike_2c       = as.integer(d_gastax_nom >= 0.02),
    hike_5c       = as.integer(d_gastax_nom >= 0.05)
  ) %>%
  ungroup()

# Distributed-lag model in first differences of log gas tax (cleanest test of pre-trends vs post-shock!)
# Model: Y_it = b_f2*d_gt_{t+2} + b_f1*d_gt_{t+1} + b_0*d_gt_t + b_l1*d_gt_{t-1} + b_l2*d_gt_{t-2} + b_level*gt_{t-3} | abb + year
for (ov in c("ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_total_pc", "ln_co2_bldg_pc", "windgen_pct")) {
  m_dl <- feols(as.formula(paste0(ov, " ~ d_gt_f2 + d_gt_f1 + d_gt_0 + d_gt_l1 + d_gt_l2 + gt_l3 | abb + year")),
                data = df_ll, cluster = ~abb)
  ct <- coeftable(m_dl)
  cat(sprintf("\nDistributed Lead-Lag for DV = %s (N=%d):\n", ov, m_dl$nobs))
  print(round(ct, 4))
}

# Direct Reverse-Causality Test: Does prior drop in per-capita motor gas consumption trigger a gas tax hike?
cat("\n=== STRESS TEST 1B: REVERSE CAUSALITY — DOES FALLING GASOLINE DEMAND TRIGGER GAS TAX HIKES? ===\n")
m_rc1 <- feols(d_gastax_nom ~ d3_mgas_prior + mgas_l1 + real_gt_l1 | abb + year,
               data = df_ll %>% filter(year <= 2024), cluster = ~abb)
m_rc2 <- feols(hike_2c ~ d3_mgas_prior + mgas_l1 + real_gt_l1 | abb + year,
               data = df_ll %>% filter(year <= 2024), cluster = ~abb)
cat("DV = d_gastax_nom ($/gal):\n"); print(round(coeftable(m_rc1), 4))
cat("DV = hike_2c (>= 2c):\n"); print(round(coeftable(m_rc2), 4))

# Event Study around FIRST major nominal gas tax hike (>= 5 cents/gal, 2000-2023)!
cat("\n=== STRESS TEST 1C: DYNAMIC EVENT STUDY AROUND FIRST >= 5-CENT GAS TAX HIKE (STATE+YEAR FE) ===\n")
first_hike5 <- df %>%
  filter(year >= 2000, year <= 2023, d_gastax_nom >= 0.05) %>%
  group_by(abb) %>%
  summarise(g_hike5 = min(year), .groups = "drop")
cat(sprintf("Treated states (first >=5c hike in 2000-2023): N=%d (%s)\n",
            nrow(first_hike5), paste(paste0(first_hike5$abb, "(", first_hike5$g_hike5, ")"), collapse = ", ")))

df_es <- df %>%
  left_join(first_hike5, by = "abb") %>%
  mutate(
    rel_yr = ifelse(is.na(g_hike5), -999L, as.integer(year - g_hike5)),
    rel_bin = case_when(
      is.na(g_hike5) ~ -999L,
      rel_yr <= -5   ~ -5L,
      rel_yr >= 5    ~ 5L,
      TRUE           ~ rel_yr
    )
  )

es_gt_rows <- list()
for (ov in c("ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_total_pc", "ln_co2_bldg_pc", "ln_co2_elec_pc", "windgen_pct")) {
  m_es <- feols(as.formula(paste0(ov, " ~ i(rel_bin, ref = c(-1, -999)) | abb + year")),
                data = df_es %>% filter(year <= 2024), cluster = ~abb)
  ct <- coeftable(m_es)
  # Extract -4..+4 cleanly
  es_tbl <- tibble(
    outcome = ov,
    rel_yr = as.integer(gsub("^rel_bin::", "", rownames(ct))),
    est = round(ct[, 1], 4),
    se  = round(ct[, 2], 4),
    pval = round(ct[, 4], 4)
  )
  es_gt_rows[[length(es_gt_rows) + 1]] <- es_tbl
}
es_gt_df <- bind_rows(es_gt_rows)
write_csv(es_gt_df, file.path(out_dir, "hunt6_06_eventstudy_gastax5c.csv"))

print(es_gt_df %>%
        filter(rel_yr >= -4, rel_yr <= 4) %>%
        mutate(cell = sprintf("%+.3f%s", est, ifelse(pval < 0.01, "**", ifelse(pval < 0.05, "*", ifelse(pval < 0.10, ".", ""))))) %>%
        select(rel_yr, outcome, cell) %>%
        pivot_wider(names_from = outcome, values_from = cell),
      n = 12, width = 170)

# Also check Plains Wind States sensitivity for ln_gastax_nom!
cat("\n--- Sensitivity: Dropping top wind states (IA, KS, ND, OK, WY) from Gas Tax regression ---\n")
df_no_wind <- df %>%
  filter(!abb %in% c("IA", "KS", "ND", "OK", "WY")) %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(gt_ln_l1 = lag(ln_gastax_nom, 1)) %>%
  ungroup()
for (ov in c("ln_co2_total_pc", "ln_co2_trans_pc", "ln_motorgas_pc", "ln_co2_bldg_pc", "windgen_pct")) {
  m_nw <- feols(as.formula(paste0(ov, " ~ gt_ln_l1 | abb + year")), data = df_no_wind, cluster = ~abb)
  ct <- coeftable(m_nw)
  cat(sprintf("  No-Plains-Wind (N_st=30) %-16s: b=%+.4f (se=%.4f, p=%.4f)\n", ov, ct[1,1], ct[1,2], ct[1,4]))
}

# -------------------------------------------------------------------------
# 2. EVENT STUDY PRE-TREND CHECK ON CLIMATE ACTION PLAN & BINDING RPS!
# -------------------------------------------------------------------------
cat("\n=== STRESS TEST 2: EVENT STUDY PRE-TREND CHECK — CLIMATE PLAN vs BINDING RPS ===\n")
run_es_policy <- function(pol_col, cond_expr, label) {
  first_ad <- df %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(active = as.integer(eval(parse(text = cond_expr)))) %>%
    summarise(
      always_on = first(active) == 1,
      g_yr = ifelse(any(active == 1) & first(active) == 0, min(year[active == 1]), NA_real_),
      .groups = "drop"
    )
  d_sub <- df %>%
    left_join(first_ad, by = "abb") %>%
    filter(!always_on, year <= 2024) %>%
    mutate(
      rel_yr = ifelse(is.na(g_yr), -999L, as.integer(year - g_yr)),
      rel_bin = case_when(
        is.na(g_yr) ~ -999L,
        rel_yr <= -5 ~ -5L,
        rel_yr >= 5  ~ 5L,
        TRUE         ~ rel_yr
      )
    )
  cat(sprintf("\n[%s] Switchers: %d states | Never-treated: %d states | Dropped always-on: %d\n",
              label, sum(!is.na(first_ad$g_yr)), sum(is.na(first_ad$g_yr) & !first_ad$always_on), sum(first_ad$always_on)))
  res <- bind_rows(lapply(c("ln_co2_total_pc", "ln_co2_elec_pc", "ln_sales_pc", "ln_p_elec_res"), function(ov) {
    m <- feols(as.formula(paste0(ov, " ~ i(rel_bin, ref = c(-1, -999)) | abb + year")),
               data = d_sub, cluster = ~abb)
    ct <- coeftable(m)
    tibble(policy = label, outcome = ov,
           rel_yr = as.integer(gsub("^rel_bin::", "", rownames(ct))),
           est = round(ct[, 1], 4), se = round(ct[, 2], 4), pval = round(ct[, 4], 4))
  }))
  print(res %>%
          filter(rel_yr >= -4, rel_yr <= 4) %>%
          mutate(cell = sprintf("%+.3f%s", est, ifelse(pval < 0.01, "**", ifelse(pval < 0.05, "*", ifelse(pval < 0.10, ".", ""))))) %>%
          select(rel_yr, outcome, cell) %>%
          pivot_wider(names_from = outcome, values_from = cell),
        n = 12, width = 140)
  res
}

es_cap <- run_es_policy("climate_action_plan_state_initiated", "climate_action_plan_state_initiated == 1", "Climate_Plan")
es_rps <- run_es_policy("w4_rps_audited", "w4_rps_audited >= 2", "Binding_RPS")
es_ghg <- run_es_policy("environment_ghg_cap_audited", "environment_ghg_cap_audited == 1", "GHG_Cap")
write_csv(bind_rows(es_cap, es_rps, es_ghg), file.path(out_dir, "hunt6_06_eventstudy_cap_rps_ghg.csv"))

# -------------------------------------------------------------------------
# 3. PARADOX META-CORRELATION ROBUSTNESS (t-3 LAGS, 2000-2024 LONG-DIFF, NO-OUTLIER!)
# -------------------------------------------------------------------------
cat("\n=== STRESS TEST 3: PARADOX META-CORRELATION ROBUSTNESS (19 POLICIES & 18 EXCL GAS TAX) ===\n")
pol19 <- c(
  "x_rps_binding_audited", "x_eers_ffill", "w4_electric_decoupling_21", "w4_gas_decoupling_21",
  "environment_publicbenefit_funds_21", "netmeter_yearadopted_21", "community_solar",
  "fgd_21", "w_mgpo_21", "climate_action_plan_state_initiated", "w_ghg_targets_audited",
  "w_complete_streets_21", "w_gg_rr_21", "pace_21", "w_Environment_Solar_TaxCredit_21",
  "ln_gastax_nom", "environment_ghg_cap_audited", "ghg_standards_audited", "ca_car_std_clean"
)

d26 <- df %>% filter(year == 2026)
d_ld <- df %>% filter(year %in% c(2000, 2024))

meta_rob <- bind_rows(lapply(pol19, function(v) {
  # Political polarization (2026 vs pre21_Ideology) & IRT loading
  r_ideo26 <- cor(d26[[v]], d26$pre21_Ideology)
  r_irt26  <- cor(d26[[v]], d26$irt_audited_2026)
  
  # t-3 TWFE standardized effect
  get_l3 <- function(ov) {
    dt <- df %>% arrange(abb, year) %>% group_by(abb) %>% mutate(x = lag(.data[[v]], 3)) %>% ungroup() %>%
      filter(!is.na(x), !is.na(.data[[ov]]))
    dt$xz <- zstd(dt$x)
    coeftable(feols(as.formula(paste0(ov, " ~ xz | abb + year")), data = dt, cluster = ~abb))[1, 1]
  }
  # 2000->2024 Long-Difference standardized effect (1-SD delta_X -> delta_Y)
  get_ld <- function(ov) {
    w <- d_ld %>% select(abb, year, x = all_of(v), y = all_of(ov)) %>%
      pivot_wider(names_from = year, values_from = c(x, y)) %>%
      mutate(dx = x_2024 - x_2000, dy = y_2024 - y_2000)
    if (sd(w$dx, na.rm = TRUE) == 0) return(NA_real_)
    w$dxz <- zstd(w$dx)
    coef(lm(dy ~ dxz, data = w))[2]
  }
  tibble(
    var = v,
    pol_pol = -r_ideo26,
    irt_load = r_irt26,
    tot_red_l3  = -get_l3("ln_co2_total_pc"),
    elec_red_l3 = -get_l3("ln_co2_elec_pc"),
    pres_l3     =  get_l3("ln_p_elec_res"),
    tot_red_ld  = -get_ld("ln_co2_total_pc"),
    elec_red_ld = -get_ld("ln_co2_elec_pc"),
    pres_ld     =  get_ld("ln_p_elec_res")
  )
}))
write_csv(meta_rob, file.path(out_dir, "hunt6_06_paradox_robustness_by_policy.csv"))

for (subset_lbl in c("All_19_Policies", "Excl_GasTax_18")) {
  sub_m <- if (subset_lbl == "All_19_Policies") meta_rob else meta_rob %>% filter(var != "ln_gastax_nom")
  cat(sprintf("\n[%s, k=%d]\n", subset_lbl, nrow(sub_m)))
  for (ycol in c("tot_red_l3", "elec_red_l3", "pres_l3", "tot_red_ld", "elec_red_ld", "pres_ld")) {
    ct1 <- cor.test(sub_m$pol_pol, sub_m[[ycol]])
    ct2 <- cor.test(sub_m$irt_load, sub_m[[ycol]])
    cat(sprintf("  %-12s | vs Pol_Polarization: r=%+.3f (p=%.4f) | vs IRT_Loading: r=%+.3f (p=%.4f)\n",
                ycol, ct1$estimate, ct1$p.value, ct2$estimate, ct2$p.value))
  }
}

# -------------------------------------------------------------------------
# 4. EXACT YEAR-BY-YEAR DIMENSIONALITY COLLAPSE CURVE (1999-2026, N=35/yr)
# -------------------------------------------------------------------------
cat("\n=== STRESS TEST 4: YEAR-BY-YEAR DIMENSIONALITY CONVERGENCE (1999-2026, N=35 STATES/YR) ===\n")
vars_21_nonred <- c(
  "x_rps_binding_audited", "x_eers_ffill",
  "w4_electric_decoupling_21", "w4_gas_decoupling_21",
  "environment_publicbenefit_funds_21", "netmeter_yearadopted_21",
  "community_solar", "fgd_21", "w_mgpo_21",
  "climate_action_plan_state_initiated", "w_ghg_targets_audited",
  "w_complete_streets_21", "w_gg_rr_21", "w_environment_state_nepas_21",
  "pace_21", "w_Environment_Solar_TaxCredit_21",
  "z_gasoline_tax_real_cpi", "environment_ghg_cap_audited",
  "ghg_standards_audited", "ca_car_std_clean",
  "gas_preemption_audited"
)

yr_dim <- bind_rows(lapply(1999:2026, function(yr) {
  sub <- df %>% filter(year == yr) %>% select(all_of(vars_21_nonred))
  sds <- sapply(sub, sd, na.rm = TRUE)
  keep <- names(sds)[sds > 1e-8]
  M <- as.matrix(sub[, keep, drop = FALSE])
  eigs <- eigen(cor(M), symmetric = TRUE, only.values = TRUE)$values
  # Also correlate PC1 score with pre21_Ideology & contemporaneous Ideology!
  pc1 <- prcomp(M, scale. = TRUE)$x[, 1]
  dsub <- df %>% filter(year == yr)
  r_pre21 <- abs(cor(pc1, dsub$pre21_Ideology))
  r_cont  <- if (!all(is.na(dsub$Ideology))) abs(cor(pc1, dsub$Ideology, use = "complete.obs")) else NA_real_
  tibble(
    year = yr, p_active = length(keep),
    eig1 = round(eigs[1], 3), eig2 = round(eigs[2], 3),
    pct1 = round(100 * eigs[1] / sum(eigs), 1),
    pct2 = round(100 * eigs[2] / sum(eigs), 1),
    lam1_lam2 = round(eigs[1] / eigs[2], 2),
    abs_r_pc1_ideo_contemp = round(r_cont, 3),
    abs_r_pc1_ideo_pre21   = round(r_pre21, 3)
  )
}))
write_csv(yr_dim, file.path(out_dir, "hunt6_06_dimensionality_by_year_1999_2026.csv"))
print(yr_dim %>% filter(year %in% c(1999, 2002, 2005, 2008, 2011, 2014, 2017, 2020, 2023, 2026)), n = 15, width = 140)

# -------------------------------------------------------------------------
# 5. HORSESHOE NET BILLING SPLIT-SAMPLE MECHANISM CHECK (BLUE vs RED STATES!)
# -------------------------------------------------------------------------
cat("\n=== STRESS TEST 5: HORSESHOE NET-BILLING MECHANISM (BLUE vs RED STATES) ===\n")
d_nb <- df %>%
  filter(year == 2026) %>%
  select(abb, nb_2026 = net_billing_shifted, pre21_Ideology, pre21_Dereg, irt_2026 = irt_audited_2026) %>%
  left_join(df %>% filter(year == 2019) %>% select(abb, solar_dist_19 = solar_dist_share_tot_elec,
                                                   solargen_19 = solargen_pct, p_res_19 = electricityprice_res_real2024),
            by = "abb") %>%
  mutate(blue = pre21_Ideology < 0)

for (grp in c(TRUE, FALSE)) {
  sub <- d_nb %>% filter(blue == grp)
  lbl <- ifelse(grp, "BLUE STATES (pre21_Ideology < 0)", "RED/PURPLE STATES (pre21_Ideology >= 0)")
  cat(sprintf("\n[%s, N=%d, NB Rollbacks=%d (%.1f%%)]\n", lbl, nrow(sub), sum(sub$nb_2026), 100*mean(sub$nb_2026)))
  cat(sprintf("  Mean solar_dist_19: NB=1 -> %.2f%% vs NB=0 -> %.2f%% | r=%.3f (p=%.4f)\n",
              mean(sub$solar_dist_19[sub$nb_2026 == 1]), mean(sub$solar_dist_19[sub$nb_2026 == 0]),
              cor(sub$solar_dist_19, sub$nb_2026), cor.test(sub$solar_dist_19, sub$nb_2026)$p.value))
  cat(sprintf("  Mean p_res_19:      NB=1 -> %.2fc vs NB=0 -> %.2fc | r=%.3f (p=%.4f)\n",
              mean(sub$p_res_19[sub$nb_2026 == 1]), mean(sub$p_res_19[sub$nb_2026 == 0]),
              cor(sub$p_res_19, sub$nb_2026), cor.test(sub$p_res_19, sub$nb_2026)$p.value))
  cat(sprintf("  Mean pre21_Ideology:NB=1 -> %+.3f vs NB=0 -> %+.3f | r=%.3f (p=%.4f)\n",
              mean(sub$pre21_Ideology[sub$nb_2026 == 1]), mean(sub$pre21_Ideology[sub$nb_2026 == 0]),
              cor(sub$pre21_Ideology, sub$nb_2026), cor.test(sub$pre21_Ideology, sub$nb_2026)$p.value))
  cat(sprintf("  Deregulated share:  NB=1 -> %.1f%% vs NB=0 -> %.1f%%\n",
              100*mean(sub$pre21_Dereg[sub$nb_2026 == 1]), 100*mean(sub$pre21_Dereg[sub$nb_2026 == 0])))
}

# -------------------------------------------------------------------------
# 6. RAW DATA AUDIT OF SURPRISING 2020->2026 IRT MOVERS (ID, WY, MA)
# -------------------------------------------------------------------------
cat("\n=== STRESS TEST 6: RAW POLICY AUDIT OF ID, WY, MA (2020 vs 2026) ===\n")
audit_cols <- c("abb", "year", "irt_audited_2026", "policy_count_22_complete", "policy_count_binding",
                "w4_rps_audited", "x_rps_binding_audited", "w_ee_21", "x_eers", "w4_electric_decoupling_21",
                "w4_gas_decoupling_21", "community_solar", "pace_21", "w_Environment_Solar_TaxCredit_21",
                "climate_action_plan_state_initiated", "w_ghg_targets_audited", "w_gg_rr_21",
                "w_complete_streets_21", "environment_ghg_cap_audited", "ghg_standards_audited",
                "ca_car_std_clean", "acc2_zev_mandate", "gas_preemption_audited", "z_gasoline_tax_real_cpi")

for (st in c("ID", "WY", "MA")) {
  sub <- df %>% filter(abb == st, year %in% c(2020, 2026)) %>% select(all_of(audit_cols))
  # Show ONLY columns that changed between 2020 and 2026!
  changed <- names(sub)[sapply(sub, function(x) !isTRUE(all.equal(x[1], x[2])))]
  cat(sprintf("\nState %s — Columns that changed 2020 -> 2026:\n", st))
  print(sub %>% select(all_of(changed)), width = 180)
}

cat("\nDONE: hunt6_06_rigorous_checks.R completed.\n")
