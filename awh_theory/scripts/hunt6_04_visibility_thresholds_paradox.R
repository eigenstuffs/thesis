#!/usr/bin/env Rscript
# hunt6_04_visibility_thresholds_paradox.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery").
# Phase 3: The "Invisible Mandate Preference", Policy-by-Policy Thresholds & Effectiveness Paradox
#   1. Complete 29-policy audit: adoption ideology thresholds, partisan enactment shares (UnifiedDem/Split/Rep),
#      IRT loading, ideological slope, retreat rate, AND clean State+Year FE emissions/rate effects!
#   2. Meta-test across policies: Polarization / IRT Loading vs. Empirical CO2 Reduction & Rate Incidence.
#   3. Gas Tax Deep Dive & CPI-Interaction Diagnostic Check: log(nom_tax) vs real_tax, event study, & WHO raises gas taxes!
#   4. Split Legislature / Divided Control / Ideological Instrument-Mix Distortion & RPS Loophole Design.
#   5. 2025-2026 Retreat/Durability Audit (Visible Consumer Mandates vs Hidden Utility Mandates).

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
    ln_gastax_nom = log(z_gasoline_tax_nominal),
    ln_gastax_real = log(z_gasoline_tax_real_cpi),
    rps_binding_bin = as.integer(w4_rps_audited >= 2),
    eers_binding_bin = as.integer(w_ee_21 == 2),
    ghg_target_stat_bin = as.integer(w_ghg_targets_audited == 2),
    ghg_target_exec_only = as.integer(w_ghg_targets_audited == 1)
  ) %>%
  tidyr::fill(x_eers_ffill, .direction = "down") %>%
  ungroup()

# -------------------------------------------------------------------------
# 1. POLICY-BY-POLICY AUDIT: THRESHOLDS, PARTISANSHIP, POLARIZATION & EFFECTS
# -------------------------------------------------------------------------
pol_list <- tribble(
  ~var, ~short_name, ~visibility, ~is_pro_climate,
  "w4_rps_audited",                   "RPS_Ordinal",        "Hidden_Utility",   TRUE,
  "x_rps_binding_audited",            "RPS_Target_Pct",     "Hidden_Utility",   TRUE,
  "rps_binding_bin",                  "RPS_Binding_Bin",    "Hidden_Utility",   TRUE,
  "w_ee_21",                          "EERS_Ordinal",       "Hidden_Utility",   TRUE,
  "x_eers_ffill",                     "EERS_Target_Pct",    "Hidden_Utility",   TRUE,
  "w4_electric_decoupling_21",        "Elec_Decoupling",    "Hidden_Utility",   TRUE,
  "w4_gas_decoupling_21",             "Gas_Decoupling",     "Hidden_Utility",   TRUE,
  "environment_publicbenefit_funds_21","PBF",               "Hidden_Utility",   TRUE,
  "netmeter_yearadopted_21",          "Net_Metering",       "Subsidy_Vol",      TRUE,
  "community_solar",                  "Community_Solar",    "Hidden_Utility",   TRUE,
  "fgd_21",                           "Fuel_Disclosure",    "Hidden_Utility",   TRUE,
  "w_mgpo_21",                        "Green_Power_Opt",    "Subsidy_Vol",      TRUE,
  "climate_action_plan_state_initiated","Climate_Plan",     "Symbolic_Proc",    TRUE,
  "w_ghg_targets_audited",            "GHG_Targets_All",    "Symbolic_Proc",    TRUE,
  "ghg_target_stat_bin",              "GHG_Target_Stat",    "Visible_Cap_Mand", TRUE,
  "ghg_target_exec_only",             "GHG_Target_ExecOnly","Symbolic_Proc",    TRUE,
  "public_building_standards_audited","Pub_Bldg_Std",       "Symbolic_Proc",    TRUE,
  "w_complete_streets_21",            "Complete_Streets",   "Symbolic_Proc",    TRUE,
  "w_gg_rr_21",                       "GHG_Registry",       "Symbolic_Proc",    TRUE,
  "w_environment_state_nepas_21",     "State_NEPA",         "Symbolic_Proc",    TRUE,
  "pace_21",                          "PACE_Financing",     "Subsidy_Vol",      TRUE,
  "w_Environment_Solar_TaxCredit_21", "Solar_Tax_Credit",   "Subsidy_Vol",      TRUE,
  "z_gasoline_tax_real_cpi",          "Gas_Tax_Real_Lvl",   "Visible_DirectTax",TRUE,
  "ln_gastax_nom",                    "Gas_Tax_LogNom",     "Visible_DirectTax",TRUE,
  "environment_ghg_cap_audited",      "GHG_Cap_Pricing",    "Visible_Cap_Mand", TRUE,
  "ghg_standards_audited",            "Power_EPS",          "Visible_Cap_Mand", TRUE,
  "ca_car_std_clean",                 "CA_Car_Stds",        "Visible_Cap_Mand", TRUE,
  "acc2_zev_mandate",                 "ACC2_ZEV_Mandate",   "Visible_Cap_Mand", TRUE,
  "is_100_ces",                       "CES_100_Pct",        "Hidden_Utility",   TRUE,
  "gas_preemption_audited",           "Gas_Preemption",     "Backlash_Counter", FALSE,
  "net_billing_shifted",              "Net_Billing_Shift",  "Backlash_Counter", FALSE,
  "acc2_state_pause_2526",            "ACC2_Pause_2526",    "Backlash_Counter", FALSE
)

# Helper to estimate clean State+Year FE standardized effect (1-SD policy at t-1 -> outcome at t)
fe_std_effect <- function(data, pol_var, out_var, lag_k = 1) {
  d <- data %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(x_raw = lag(.data[[pol_var]], lag_k)) %>%
    ungroup() %>%
    filter(!is.na(x_raw), !is.na(.data[[out_var]]))
  if (nrow(d) < 100 || sd(d$x_raw) == 0) return(c(est = NA_real_, pval = NA_real_, n = nrow(d)))
  # Check within-state variance
  m_chk <- feols(x_raw ~ 1 | abb + year, data = d)
  if (sd(resid(m_chk)) < 1e-6) return(c(est = NA_real_, pval = NA_real_, n = nrow(d)))
  d$x_z <- (d$x_raw - mean(d$x_raw)) / sd(d$x_raw)
  m <- feols(as.formula(paste0(out_var, " ~ x_z | abb + year")), data = d, cluster = ~abb)
  ct <- coeftable(m)
  c(est = ct[1, 1], pval = ct[1, 4], n = m$nobs)
}

d19 <- df %>% filter(year == 2019)
d20 <- df %>% filter(year == 2020)
d26 <- df %>% filter(year == 2026)

pol_audit_rows <- lapply(seq_len(nrow(pol_list)), function(i) {
  v <- pol_list$var[i]
  sn <- pol_list$short_name[i]
  vis <- pol_list$visibility[i]
  
  # Define "active/adopted" threshold: >0 for binary/ordinal/continuous; >median for gas tax
  is_cont_tax <- v %in% c("z_gasoline_tax_real_cpi", "ln_gastax_nom")
  
  # Cross-section 2019 (exact Shor-McCarty + Caughey-Warshaw) & 2026 (pre21_Ideology)
  x19 <- d19[[v]]
  x26 <- d26[[v]]
  
  # Ideological correlation in 2019 (and 2026 using pre21_Ideology)
  r_ideo19 <- if (!all(is.na(x19)) && sd(x19, na.rm = TRUE) > 0) cor(x19, d19$Ideology, use = "complete.obs") else NA_real_
  r_cult19 <- if (!all(is.na(x19)) && sd(x19, na.rm = TRUE) > 0) cor(x19, d19$mass_cult_con_est, use = "complete.obs") else NA_real_
  r_econ19 <- if (!all(is.na(x19)) && sd(x19, na.rm = TRUE) > 0) cor(x19, d19$mass_econ_con_est, use = "complete.obs") else NA_real_
  r_ideo26 <- if (!all(is.na(x26)) && sd(x26, na.rm = TRUE) > 0) cor(x26, d26$pre21_Ideology, use = "complete.obs") else NA_real_
  r_irt26  <- if (!all(is.na(x26)) && sd(x26, na.rm = TRUE) > 0) cor(x26, d26$irt_audited_2026, use = "complete.obs") else NA_real_
  r_irt20  <- if (!all(is.na(d20[[v]])) && sd(d20[[v]], na.rm = TRUE) > 0) cor(d20[[v]], d20$irt_audited_2026, use = "complete.obs") else NA_real_
  
  # Adopters in 2026 (using pre21_Ideology so even 2021-2026 policies like ACC2, 100% CES, Gas Preemption have thresholds!)
  ad26_idx <- if (is_cont_tax) which(x26 > median(x26, na.rm = TRUE)) else which(!is.na(x26) & x26 > 0)
  non26_idx <- if (is_cont_tax) which(x26 <= median(x26, na.rm = TRUE)) else which(!is.na(x26) & x26 == 0)
  
  n_ad26 <- length(ad26_idx)
  mean_ideo_ad26 <- if (n_ad26 > 0) mean(d26$pre21_Ideology[ad26_idx], na.rm = TRUE) else NA_real_
  max_ideo_ad26  <- if (n_ad26 > 0) max(d26$pre21_Ideology[ad26_idx], na.rm = TRUE) else NA_real_
  p90_ideo_ad26  <- if (n_ad26 > 0) unname(quantile(d26$pre21_Ideology[ad26_idx], 0.90, na.rm = TRUE)) else NA_real_
  mean_ideo_non26 <- if (length(non26_idx) > 0) mean(d26$pre21_Ideology[non26_idx], na.rm = TRUE) else NA_real_
  mean_cult_ad26 <- if (n_ad26 > 0) mean(d26$pre21_MassCultCon[ad26_idx], na.rm = TRUE) else NA_real_
  max_cult_ad26  <- if (n_ad26 > 0) max(d26$pre21_MassCultCon[ad26_idx], na.rm = TRUE) else NA_real_
  
  # Exact ENACTMENT events (1999-2020, first transition 0 -> >0) by LegControl!
  enact_df <- df %>%
    filter(year <= 2020) %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(prev_v = lag(.data[[v]], 1)) %>%
    ungroup() %>%
    filter(!is.na(.data[[v]]), !is.na(prev_v))
  
  if (is_cont_tax) {
    # Nominal tax hikes >= 2 cents/gal!
    enact_ev <- df %>%
      filter(year <= 2020, d_gastax_nom >= 0.02)
  } else {
    enact_ev <- enact_df %>% filter(prev_v == 0, .data[[v]] > 0)
  }
  n_enact <- nrow(enact_ev)
  pct_enact_dem   <- if (sum(!is.na(enact_ev$UnifiedDem)) > 0) 100 * mean(enact_ev$UnifiedDem, na.rm = TRUE) else NA_real_
  pct_enact_split <- if (sum(!is.na(enact_ev$SplitLegislature)) > 0) 100 * mean(enact_ev$SplitLegislature, na.rm = TRUE) else NA_real_
  pct_enact_rep   <- if (sum(!is.na(enact_ev$UnifiedRep)) > 0) 100 * mean(enact_ev$UnifiedRep, na.rm = TRUE) else NA_real_
  mean_enact_ideo <- if (sum(!is.na(enact_ev$Ideology)) > 0) mean(enact_ev$Ideology, na.rm = TRUE) else NA_real_
  
  # Clean State+Year FE standardized 1-SD effects (t-1 lag) on core outcomes!
  e_tot  <- fe_std_effect(df, v, "ln_co2_total_pc", 1)
  e_elec <- fe_std_effect(df, v, "ln_co2_elec_pc", 1)
  e_int  <- fe_std_effect(df, v, "ln_co2_per_mwh", 1)
  e_sal  <- fe_std_effect(df, v, "ln_sales_pc", 1)
  e_trn  <- fe_std_effect(df, v, "ln_co2_trans_pc", 1)
  e_gas  <- fe_std_effect(df, v, "ln_motorgas_pc", 1)
  e_ren  <- fe_std_effect(df, v, "wind_plus_solar_pct", 1)
  e_sol  <- fe_std_effect(df, v, "solargen_pct", 1)
  e_pres <- fe_std_effect(df, v, "ln_p_elec_res", 1)
  e_rat  <- fe_std_effect(df, v, "ln_res_ind_ratio", 1)
  
  # Also t-3 lag on ln_co2_total_pc and ln_co2_elec_pc
  e_tot3  <- fe_std_effect(df, v, "ln_co2_total_pc", 3)
  e_elec3 <- fe_std_effect(df, v, "ln_co2_elec_pc", 3)
  
  tibble(
    var = v, short_name = sn, visibility = vis, is_pro_climate = pol_list$is_pro_climate[i],
    n_ad26 = n_ad26,
    r_ideo19 = round(r_ideo19, 3), r_ideo26 = round(r_ideo26, 3),
    r_cult19 = round(r_cult19, 3), r_econ19 = round(r_econ19, 3),
    r_irt20 = round(r_irt20, 3), r_irt26 = round(r_irt26, 3),
    mean_ideo_ad26 = round(mean_ideo_ad26, 3),
    p90_ideo_ad26  = round(p90_ideo_ad26, 3),
    max_ideo_ad26  = round(max_ideo_ad26, 3),
    ideo_gap_ad_vs_non = round(mean_ideo_non26 - mean_ideo_ad26, 3),
    max_cult_ad26  = round(max_cult_ad26, 3),
    n_enact_99_20 = n_enact,
    pct_enact_dem = round(pct_enact_dem, 1),
    pct_enact_split = round(pct_enact_split, 1),
    pct_enact_rep = round(pct_enact_rep, 1),
    mean_enact_ideo = round(mean_enact_ideo, 3),
    b_co2_tot_l1 = round(e_tot["est"], 4), p_co2_tot_l1 = round(e_tot["pval"], 4),
    b_co2_tot_l3 = round(e_tot3["est"], 4), p_co2_tot_l3 = round(e_tot3["pval"], 4),
    b_co2_elec_l1 = round(e_elec["est"], 4), p_co2_elec_l1 = round(e_elec["pval"], 4),
    b_co2_elec_l3 = round(e_elec3["est"], 4), p_co2_elec_l3 = round(e_elec3["pval"], 4),
    b_co2_mwh_l1 = round(e_int["est"], 4), p_co2_mwh_l1 = round(e_int["pval"], 4),
    b_sales_l1 = round(e_sal["est"], 4), p_sales_l1 = round(e_sal["pval"], 4),
    b_trans_l1 = round(e_trn["est"], 4), p_trans_l1 = round(e_trn["pval"], 4),
    b_mgas_l1 = round(e_gas["est"], 4), p_mgas_l1 = round(e_gas["pval"], 4),
    b_ws_pct_l1 = round(e_ren["est"], 3), p_ws_pct_l1 = round(e_ren["pval"], 4),
    b_sol_pct_l1 = round(e_sol["est"], 3), p_sol_pct_l1 = round(e_sol["pval"], 4),
    b_pres_l1 = round(e_pres["est"], 4), p_pres_l1 = round(e_pres["pval"], 4),
    b_resind_l1 = round(e_rat["est"], 4), p_resind_l1 = round(e_rat["pval"], 4)
  )
}) %>% bind_rows()

write_csv(pol_audit_rows, file.path(out_dir, "hunt6_04_policy_thresholds_and_effects.csv"))

cat("=== TABLE 1: ALL POLICIES RANKED BY IDEOLOGICAL THRESHOLD / PARTISAN POLARIZATION (DISCOVERY 35) ===\n")
print(pol_audit_rows %>%
        arrange(r_ideo26) %>%
        select(short_name, visibility, n_ad26, r_ideo26, r_irt26, mean_ideo_ad26, max_ideo_ad26,
               n_enact_99_20, pct_enact_dem, pct_enact_split, pct_enact_rep),
      n = 35, width = 190)

cat("\n=== TABLE 2: POLICY-BY-POLICY CLEAN STATE+YEAR FE EFFECTS (1-SD LAGGED t-1 -> OUTCOMES) ===\n")
print(pol_audit_rows %>%
        arrange(b_co2_tot_l1) %>%
        select(short_name, visibility, r_irt26, r_ideo26,
               b_co2_tot_l1, p_co2_tot_l1, b_co2_elec_l1, p_co2_elec_l1,
               b_trans_l1, p_trans_l1, b_sol_pct_l1, b_pres_l1, b_resind_l1),
      n = 35, width = 190)

# -------------------------------------------------------------------------
# 2. THE PARADOX META-TEST ACROSS PRO-CLIMATE POLICIES!
# -------------------------------------------------------------------------
# Use the clean non-redundant set of pro-climate policies with within-state variation
# (excluding State_NEPA which has 0 within-state variance, and avoiding duplicate RPS/EERS/GasTax)
meta_pols <- pol_audit_rows %>%
  filter(is_pro_climate,
         !short_name %in% c("RPS_Ordinal", "RPS_Binding_Bin", "EERS_Ordinal",
                            "GHG_Target_Stat", "GHG_Target_ExecOnly", "Gas_Tax_Real_Lvl",
                            "State_NEPA", "Pub_Bldg_Std", "ACC2_ZEV_Mandate", "CES_100_Pct"),
         !is.na(b_co2_tot_l1), !is.na(r_ideo26))

cat(sprintf("\n=== PARADOX META-CORRELATIONS ACROSS %d NON-REDUNDANT PRO-CLIMATE POLICIES ===\n", nrow(meta_pols)))
cat("Policies included:", paste(meta_pols$short_name, collapse = ", "), "\n")
# Polarity: higher -r_ideo26 = MORE liberal/polarized; higher -b_co2_tot_l1 = MORE CO2 reduction!
meta_pols <- meta_pols %>%
  mutate(
    pol_polarization = -r_ideo26,
    irt_loading = r_irt26,
    co2_tot_reduction = -b_co2_tot_l1,
    co2_elec_reduction = -b_co2_elec_l1,
    co2_trans_reduction = -b_trans_l1
  )

meta_pairs <- list(
  c("pol_polarization", "co2_tot_reduction"),
  c("pol_polarization", "co2_elec_reduction"),
  c("pol_polarization", "co2_trans_reduction"),
  c("pol_polarization", "b_pres_l1"),
  c("pol_polarization", "b_resind_l1"),
  c("irt_loading", "co2_tot_reduction"),
  c("irt_loading", "co2_elec_reduction"),
  c("irt_loading", "b_pres_l1"),
  c("irt_loading", "b_resind_l1"),
  c("max_ideo_ad26", "co2_tot_reduction"),
  c("max_ideo_ad26", "b_pres_l1")
)
meta_res <- bind_rows(lapply(meta_pairs, function(pr) {
  ct_p <- cor.test(meta_pols[[pr[1]]], meta_pols[[pr[2]]], method = "pearson")
  ct_s <- cor.test(meta_pols[[pr[1]]], meta_pols[[pr[2]]], method = "spearman", exact = FALSE)
  tibble(
    x = pr[1], y = pr[2], k = nrow(meta_pols),
    r_pearson = round(unname(ct_p$estimate), 3), p_pearson = round(ct_p$p.value, 4),
    rho_spearman = round(unname(ct_s$estimate), 3), p_spearman = round(ct_s$p.value, 4)
  )
}))
print(meta_res, n = 20, width = 140)
write_csv(meta_res, file.path(out_dir, "hunt6_04_paradox_meta_correlations.csv"))

# Group summary by Visibility Class!
cat("\n=== VISIBILITY CLASS SUMMARY ACROSS POLICIES ===\n")
vis_sum <- pol_audit_rows %>%
  filter(!short_name %in% c("RPS_Ordinal", "RPS_Binding_Bin", "EERS_Ordinal", "Gas_Tax_Real_Lvl")) %>%
  group_by(visibility) %>%
  summarise(
    n_pols = n(),
    mean_r_ideo26 = round(mean(r_ideo26, na.rm = TRUE), 3),
    mean_max_ideo_ad26 = round(mean(max_ideo_ad26, na.rm = TRUE), 3),
    mean_pct_enact_dem = round(mean(pct_enact_dem, na.rm = TRUE), 1),
    mean_pct_enact_split = round(mean(pct_enact_split, na.rm = TRUE), 1),
    mean_pct_enact_rep = round(mean(pct_enact_rep, na.rm = TRUE), 1),
    mean_b_co2_tot = round(mean(b_co2_tot_l1, na.rm = TRUE), 4),
    mean_b_pres = round(mean(b_pres_l1, na.rm = TRUE), 4),
    mean_b_resind = round(mean(b_resind_l1, na.rm = TRUE), 4),
    .groups = "drop"
  )
print(vis_sum, width = 180)
write_csv(vis_sum, file.path(out_dir, "hunt6_04_visibility_class_summary.csv"))

# -------------------------------------------------------------------------
# 3. CRITICAL GAS TAX DIAGNOSTIC CHECK: REAL LEVEL vs LOG(NOMINAL) + WHO RAISES GAS TAXES?!
# -------------------------------------------------------------------------
cat("\n=== CRITICAL DIAGNOSTIC: GAS TAX REAL LEVEL vs LOG(NOMINAL) vs NOMINAL LEVEL (STATE+YEAR FE) ===\n")
# Recall: log(real_tax) = log(nom_tax) - log(CPI), so in State+Year FE, log(real_tax) === log(nom_tax) EXACTLY!
# Checking if real-level CPI interaction caused any bias!
df_gt <- df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    gt_real_l1 = lag(z_gasoline_tax_real_cpi, 1),
    gt_nom_l1  = lag(z_gasoline_tax_nominal, 1),
    gt_ln_l1   = lag(ln_gastax_nom, 1),
    gt_ln_l3   = lag(ln_gastax_nom, 3),
    gt_real_z_l1 = zstd(gt_real_l1),
    gt_ln_z_l1   = zstd(gt_ln_l1)
  ) %>%
  ungroup()

gt_outcomes <- c("ln_co2_total_pc", "ln_co2_trans_pc", "ln_motorgas_pc",
                 "ln_co2_elec_pc", "ln_co2_bldg_pc", "ln_co2_ind_pc", "windgen_pct", "ln_realgdp_pc")
gt_diag <- bind_rows(lapply(gt_outcomes, function(ov) {
  m_real <- feols(as.formula(paste0(ov, " ~ gt_real_l1 | abb + year")), data = df_gt, cluster = ~abb)
  m_ln   <- feols(as.formula(paste0(ov, " ~ gt_ln_l1 | abb + year")), data = df_gt, cluster = ~abb)
  m_ln_g <- feols(as.formula(paste0(ov, " ~ gt_ln_l1 + ln_realgdp_pc | abb + year")), data = df_gt, cluster = ~abb)
  m_nom  <- feols(as.formula(paste0(ov, " ~ gt_nom_l1 | abb + year")), data = df_gt, cluster = ~abb)
  tibble(
    outcome = ov,
    b_real_lvl = round(coeftable(m_real)[1, 1], 4), p_real = round(coeftable(m_real)[1, 4], 4),
    b_ln_nom   = round(coeftable(m_ln)[1, 1], 4),   p_ln   = round(coeftable(m_ln)[1, 4], 4),
    b_ln_gdp   = round(coeftable(m_ln_g)[1, 1], 4), p_ln_gdp = round(coeftable(m_ln_g)[1, 4], 4),
    b_nom_lvl  = round(coeftable(m_nom)[1, 1], 4),  p_nom  = round(coeftable(m_nom)[1, 4], 4),
    n = m_ln$nobs
  )
}))
print(gt_diag, width = 160)
write_csv(gt_diag, file.path(out_dir, "hunt6_04_gastax_diagnostic_cpi_vs_lognom.csv"))

# WHO RAISES NOMINAL GAS TAXES (>= 2 cents/gal and >= 5 cents/gal)?!
cat("\n=== WHO RAISES NOMINAL GASOLINE TAXES? (DISCOVERY 35, 1999-2026 & 1999-2020 BY PARTISAN CONTROL) ===\n")
hikes_all <- df %>%
  filter(year >= 1999, !is.na(d_gastax_nom), d_gastax_nom >= 0.02) %>%
  select(abb, year, d_gastax_nom, z_gasoline_tax_nominal, z_gasoline_tax_real_cpi_lag1,
         LegControl, Ideology, pre21_Ideology, mass_cult_con_est, mass_econ_con_est, ln_realgdp_pc)
cat(sprintf("Total state-year nominal gas tax hikes >= $0.02/gal (1999-2026): %d across %d unique states\n",
            nrow(hikes_all), n_distinct(hikes_all$abb)))

hikes_99_20 <- hikes_all %>% filter(year <= 2020, !is.na(LegControl))
base_99_20  <- df %>% filter(year >= 1999, year <= 2020, !is.na(LegControl))

hike_by_leg <- base_99_20 %>%
  mutate(hike_2c = as.integer(d_gastax_nom >= 0.02),
         hike_5c = as.integer(d_gastax_nom >= 0.05)) %>%
  group_by(LegControl) %>%
  summarise(
    state_years = n(),
    n_hikes_2c = sum(hike_2c, na.rm = TRUE),
    rate_2c_pct = round(100 * mean(hike_2c, na.rm = TRUE), 2),
    n_hikes_5c = sum(hike_5c, na.rm = TRUE),
    rate_5c_pct = round(100 * mean(hike_5c, na.rm = TRUE), 2),
    mean_d_nom_cents = round(100 * mean(d_gastax_nom, na.rm = TRUE), 3),
    mean_d_real_cents = round(100 * mean(d_gastax_real, na.rm = TRUE), 3),
    .groups = "drop"
  )
print(hike_by_leg, width = 160)

# Major gas tax hikes (>= 5 cents) listed explicitly!
cat("\nMajor nominal gas tax hikes (>= 5 cents/gal) in Discovery 35 (1999-2026):\n")
major_hikes <- df %>%
  filter(year >= 1999, d_gastax_nom >= 0.05) %>%
  select(abb, year, d_gastax_nom, z_gasoline_tax_nominal, z_gasoline_tax_real_cpi_lag1, LegControl, pre21_Ideology) %>%
  arrange(year, abb)
print(major_hikes, n = 60, width = 140)
write_csv(major_hikes, file.path(out_dir, "hunt6_04_major_gastax_hikes.csv"))

# What predicts a nominal gas tax hike (>= 2c) in State+Year FE (1999-2020)?
# Test lagged real erosion (z_gasoline_tax_real_cpi_lag1), GDP growth, LegControl, Ideology!
df_hike_mod <- df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    hike_2c = as.integer(d_gastax_nom >= 0.02),
    hike_5c = as.integer(d_gastax_nom >= 0.05),
    d_ln_gdp_l1 = lag(ln_realgdp_pc, 1) - lag(ln_realgdp_pc, 2),
    real_gt_l1 = lag(z_gasoline_tax_real_cpi, 1),
    # Years since last nominal hike (fiscal starvation clock!)
    nom_gt_change = as.integer(d_gastax_nom >= 0.01)
  ) %>%
  ungroup() %>%
  filter(year >= 2000, year <= 2020)

m_hk1 <- feols(hike_2c ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature + d_ln_gdp_l1 | abb + year,
               data = df_hike_mod, cluster = ~abb)
m_hk2 <- feols(d_gastax_nom ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature + d_ln_gdp_l1 | abb + year,
               data = df_hike_mod, cluster = ~abb)
cat("\n--- What Triggers Nominal Gas Tax Hikes? (State+Year FE, 2000-2020) ---\n")
cat("DV = hike_2c (>= 2 cents):\n"); print(coeftable(m_hk1))
cat("DV = d_gastax_nom ($/gal):\n"); print(coeftable(m_hk2))

# -------------------------------------------------------------------------
# 4. INSTRUMENT-MIX DISTORTION: SPLIT CONTROL / CONSERVATISM -> HIDDEN vs VISIBLE & RPS EXEMPTIONS!
# -------------------------------------------------------------------------
df_mix <- df %>%
  mutate(
    D1_Hidden = zstd(rowMeans(cbind(zstd(x_rps_binding_audited), zstd(x_eers_ffill),
                                    zstd(environment_publicbenefit_funds_21), zstd(community_solar)), na.rm = TRUE)),
    D4_Subsidy = zstd(rowMeans(cbind(zstd(w_Environment_Solar_TaxCredit_21), zstd(pace_21),
                                     zstd(netmeter_yearadopted_21), zstd(w_mgpo_21)), na.rm = TRUE)),
    D3a_PureSymb = zstd(rowMeans(cbind(zstd(climate_action_plan_state_initiated),
                                       zstd(as.numeric(w_ghg_targets_audited == 1)),
                                       zstd(as.numeric(w4_rps_audited == 1)),
                                       zstd(as.numeric(w_gg_rr_21 == 1))), na.rm = TRUE)),
    D5_VisCapCar = zstd(rowMeans(cbind(zstd(environment_ghg_cap_audited), zstd(ca_car_std_clean),
                                       zstd(ghg_standards_audited)), na.rm = TRUE)),
    D6_VisTax = zstd(ln_gastax_nom),
    Mix_Hidden_minus_Cap = D1_Hidden - D5_VisCapCar,
    Mix_Sub_minus_Cap    = D4_Subsidy - D5_VisCapCar,
    Mix_Symb_minus_Bind  = D3a_PureSymb - zstd(policy_count_binding)
  )

cat("\n=== INSTRUMENT MIX BY LEGISLATIVE CONTROL (1998-2020 POOLED MEANS & 2015-2020 MEANS) ===\n")
mix_by_leg <- df_mix %>%
  filter(year >= 2010, year <= 2020, !is.na(LegControl)) %>%
  group_by(LegControl) %>%
  summarise(
    n = n(),
    D1_Hidden = round(mean(D1_Hidden, na.rm = TRUE), 3),
    D4_Subsidy = round(mean(D4_Subsidy, na.rm = TRUE), 3),
    D3a_PureSymb = round(mean(D3a_PureSymb, na.rm = TRUE), 3),
    D5_VisCapCar = round(mean(D5_VisCapCar, na.rm = TRUE), 3),
    D6_VisTax = round(mean(D6_VisTax, na.rm = TRUE), 3),
    Mix_Hidden_minus_Cap = round(mean(Mix_Hidden_minus_Cap, na.rm = TRUE), 3),
    Mix_Sub_minus_Cap = round(mean(Mix_Sub_minus_Cap, na.rm = TRUE), 3),
    rps_exempt_share = round(mean(rps_exempt_load_share, na.rm = TRUE), 3),
    rps_cost_bill = round(mean(lbnl_rps_cost_pct_bill, na.rm = TRUE), 3),
    .groups = "drop"
  )
print(mix_by_leg, width = 180)
write_csv(mix_by_leg, file.path(out_dir, "hunt6_04_instrument_mix_by_legcontrol.csv"))

# Within-state (State+Year FE, 1998-2020) effect of LegControl (ref = UnifiedDem) & Ideology on each instrument & mix!
cat("\n=== WITHIN-STATE (STATE+YEAR FE, 1998-2020): SPLIT & UNIFIED REP vs UNIFIED DEM ===\n")
mix_dvs <- c("D1_Hidden", "D4_Subsidy", "D3a_PureSymb", "D5_VisCapCar", "D6_VisTax",
             "Mix_Hidden_minus_Cap", "Mix_Sub_minus_Cap", "Mix_Symb_minus_Bind",
             "environment_ghg_cap_audited", "ca_car_std_clean", "x_rps_binding_audited",
             "rps_exempt_load_share", "rps_headline_minus_eff")

leg_fe_rows <- bind_rows(lapply(mix_dvs, function(dv) {
  dsub <- df_mix %>% filter(year <= 2020, !is.na(LegControl), !is.na(.data[[dv]]))
  if (nrow(dsub) < 80) return(NULL)
  m <- feols(as.formula(paste0(dv, " ~ SplitLegislature + UnifiedRep | abb + year")), data = dsub, cluster = ~abb)
  ct <- coeftable(m)
  tibble(
    dv = dv, n = m$nobs,
    b_Split_vs_Dem = round(ct["SplitLegislature", 1], 3), p_Split = round(ct["SplitLegislature", 4], 4),
    b_Rep_vs_Dem   = round(ct["UnifiedRep", 1], 3),       p_Rep   = round(ct["UnifiedRep", 4], 4)
  )
}))
print(leg_fe_rows, n = 20, width = 160)
write_csv(leg_fe_rows, file.path(out_dir, "hunt6_04_legcontrol_instrument_mix_twfe.csv"))

# Also check RPS Exemption Share & Voluntary-vs-Binding RPS cross-sectionally among RPS adopters (2019-2020)!
cat("\n=== AMONG RPS STATES (2019-2020): DOES CONSERVATISM/SPLIT PREDICT EXEMPTIONS & LOOPHOLES? ===\n")
rps_ad <- df %>%
  filter(year == 2019, w4_rps_audited >= 1) %>%
  select(abb, w4_rps_audited, x_rps_binding_audited, lbnl_rps_effective_target_pct,
         rps_headline_minus_eff, rps_exempt_load_share, lbnl_rps_cost_pct_bill,
         Ideology, mass_cult_con_est, mass_econ_con_est, LegControl, UtilityDereg)
print(rps_ad %>% arrange(Ideology), n = 30, width = 170)

rps_bind19 <- rps_ad %>% filter(!is.na(rps_exempt_load_share))
if (nrow(rps_bind19) >= 8) {
  cat(sprintf("RPS Binding States (N=%d): cor(Ideology, rps_exempt_load_share) = %.3f (p=%.4f)\n",
              nrow(rps_bind19),
              cor(rps_bind19$Ideology, rps_bind19$rps_exempt_load_share),
              cor.test(rps_bind19$Ideology, rps_bind19$rps_exempt_load_share)$p.value))
  cat(sprintf("RPS All States (N=%d): mean Ideology of Voluntary RPS (w4==1, n=%d) = %.3f vs Binding RPS (w4>=2, n=%d) = %.3f\n",
              nrow(rps_ad),
              sum(rps_ad$w4_rps_audited == 1), mean(rps_ad$Ideology[rps_ad$w4_rps_audited == 1]),
              sum(rps_ad$w4_rps_audited >= 2), mean(rps_ad$Ideology[rps_ad$w4_rps_audited >= 2])))
}

# -------------------------------------------------------------------------
# 5. 2020-2026 RETREAT / BACKLASH DURABILITY AUDIT (VISIBLE vs HIDDEN MANDATES!)
# -------------------------------------------------------------------------
cat("\n=== 2020-2026 RETREAT & DURABILITY AUDIT ON DISCOVERY 35 ===\n")
cat("1. ACC II ZEV Mandate adopters (ever) & 2025-2026 Pauses:\n")
acc2_st <- df %>%
  filter(year == 2026) %>%
  filter(acc2_zev_mandate == 1 | acc2_state_pause_2526 == 1) %>%
  select(abb, acc2_zev_mandate, acc2_full_2035, acc2_state_pause_2526, pre21_Ideology, pre21_MassCultCon, irt_audited_2026)
print(acc2_st, n = 20, width = 140)
# Wait: check ever-adopted ACC2 across 2020-2026!
acc2_ever <- df %>%
  filter(year >= 2020) %>%
  group_by(abb) %>%
  summarise(
    ever_acc2 = max(acc2_zev_mandate, na.rm = TRUE),
    acc2_2026 = acc2_zev_mandate[year == 2026],
    paused_2526 = max(acc2_state_pause_2526, na.rm = TRUE),
    pre21_Ideology = first(pre21_Ideology),
    .groups = "drop"
  ) %>%
  filter(ever_acc2 == 1 | paused_2526 == 1)
cat("ACC II ever-adopters vs 2025-2026 pause (Discovery 35):\n")
print(acc2_ever, n = 20)

cat("\n2. RPS / EERS / GHG Cap Repeals or Weakening (2010-2026) on Discovery 35:\n")
retreat_rps <- df %>%
  filter(year >= 2010) %>%
  group_by(abb) %>%
  summarise(
    max_w4_rps = max(w4_rps_audited), rps_2026 = w4_rps_audited[year == 2026],
    max_x_rps = max(x_rps_binding_audited), xrps_2026 = x_rps_binding_audited[year == 2026],
    max_ee = max(w_ee_21), ee_2026 = w_ee_21[year == 2026],
    max_cap = max(environment_ghg_cap_audited), cap_2026 = environment_ghg_cap_audited[year == 2026],
    pre21_Ideology = first(pre21_Ideology),
    .groups = "drop"
  ) %>%
  filter(rps_2026 < max_w4_rps | xrps_2026 < max_x_rps - 0.5 | ee_2026 < max_ee | cap_2026 < max_cap)
print(retreat_rps, n = 25, width = 160)

cat("\n3. Net Billing Shift (Rooftop Solar NEM Rollback) by 2026 on Discovery 35:\n")
nb_st <- df %>%
  filter(year == 2026) %>%
  select(abb, netmeter_retail_vs_netbilling, net_billing_shifted, pre21_Ideology, pre21_MassCultCon,
         solar_dist_share_tot_elec, solargen_pct, irt_audited_2026) %>%
  filter(net_billing_shifted == 1) %>%
  arrange(pre21_Ideology)
print(nb_st, n = 20, width = 160)

cat("\nDONE: hunt6_04_visibility_thresholds_paradox.R completed.\n")
