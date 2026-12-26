#!/usr/bin/env Rscript
# hunt6_05_representation_cultural_divergence.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery").
# Phase 4: Dynamic Representation, Cultural vs. Economic Sorting & 2021-2026 Divergence
#   1. Descriptives First: correlation & VIF of mass_cult_con_est vs mass_econ_con_est (cross-section & TWFE)
#   2. Era Shift ("Culturalization of Climate Policy"): 1998-2008 vs 2009-2019 vs 2020-2026
#   3. Policy-Family Representation Horse-Race (1998-2019 State+Year FE + formal Wald test beta_Cult == beta_Econ)
#   4. Explaining 2021-2026 Great Divergence (N=35): Cultural vs Economic Opinion vs Polarization vs Material Interests
#   5. Testing the Horseshoe / Bimodal Theory of Net Billing Rollback (Ideology^2 & Rooftop Solar Penetration)!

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
  ungroup() %>%
  mutate(
    D1_UtilityMandates = zstd(rowMeans(cbind(
      zstd(x_rps_binding_audited), zstd(x_eers_ffill),
      zstd(environment_publicbenefit_funds_21), zstd(community_solar), zstd(fgd_21)
    ), na.rm = TRUE)),
    D2_Decoupling = zstd(rowMeans(cbind(
      zstd(w4_electric_decoupling_21), zstd(w4_gas_decoupling_21)
    ), na.rm = TRUE)),
    D3_SymbolicProc = zstd(rowMeans(cbind(
      zstd(climate_action_plan_state_initiated), zstd(w_ghg_targets_audited),
      zstd(w_complete_streets_21), zstd(w_gg_rr_21), zstd(w_environment_state_nepas_21)
    ), na.rm = TRUE)),
    D4_SubsidyVol = zstd(rowMeans(cbind(
      zstd(w_Environment_Solar_TaxCredit_21), zstd(pace_21),
      zstd(netmeter_yearadopted_21), zstd(w_mgpo_21)
    ), na.rm = TRUE)),
    D5_CapAndCar = zstd(rowMeans(cbind(
      zstd(environment_ghg_cap_audited), zstd(ca_car_std_clean), zstd(ghg_standards_audited)
    ), na.rm = TRUE)),
    D6_GasTaxLogNom = zstd(ln_gastax_nom)
  )

# -------------------------------------------------------------------------
# 1. DESCRIPTIVES FIRST: MASS CULTURAL vs ECONOMIC CONSERVATISM (1998-2019)
# -------------------------------------------------------------------------
d_op <- df %>%
  filter(year <= 2019) %>%
  mutate(
    z_Cult = zstd(mass_cult_con_est),
    z_Econ = zstd(mass_econ_con_est),
    z_Ideo = zstd(Ideology),
    z_Pol  = zstd(Polarization),
    z_Min  = zstd(sh_realgdp_mining_og),
    z_GDP  = zstd(ln_realgdp_pc)
  )

cat("=== DESCRIPTIVES: MASS CULTURAL vs ECONOMIC CONSERVATISM (DISCOVERY 35, 1998-2019) ===\n")
for (yr in c(1998, 2005, 2012, 2019)) {
  sub <- d_op %>% filter(year == yr)
  cat(sprintf("  Year %d (N=%d): cor(Cult, Econ)=%.3f | cor(Cult, Ideo)=%.3f | cor(Econ, Ideo)=%.3f | sd(Cult)=%.3f, sd(Econ)=%.3f\n",
              yr, nrow(sub),
              cor(sub$mass_cult_con_est, sub$mass_econ_con_est, use="complete.obs"),
              cor(sub$mass_cult_con_est, sub$Ideology, use="complete.obs"),
              cor(sub$mass_econ_con_est, sub$Ideology, use="complete.obs"),
              sd(sub$mass_cult_con_est, na.rm=TRUE), sd(sub$mass_econ_con_est, na.rm=TRUE)))
}

# Within-state (State+Year FE demeaned) correlation & SDs!
r_cult <- resid(feols(z_Cult ~ 1 | abb + year, data = d_op))
r_econ <- resid(feols(z_Econ ~ 1 | abb + year, data = d_op))
r_ideo <- resid(feols(z_Ideo ~ 1 | abb + year, data = d_op %>% filter(!is.na(z_Ideo))))
d_op_res <- d_op %>% filter(!is.na(z_Ideo)) %>%
  mutate(
    rc = resid(feols(z_Cult ~ 1 | abb + year, data = .)),
    re = resid(feols(z_Econ ~ 1 | abb + year, data = .)),
    ri = resid(feols(z_Ideo ~ 1 | abb + year, data = .))
  )
cat(sprintf("  WITHIN-STATE TWFE (N=%d): cor(Cult, Econ)=%.3f | cor(Cult, Ideo)=%.3f | cor(Econ, Ideo)=%.3f\n",
            nrow(d_op_res), cor(d_op_res$rc, d_op_res$re), cor(d_op_res$rc, d_op_res$ri), cor(d_op_res$re, d_op_res$ri)))
cat(sprintf("  WITHIN-STATE SDs (of z-scored vars): sd(z_Cult)=%.3f, sd(z_Econ)=%.3f, sd(z_Ideo)=%.3f\n",
            sd(d_op_res$rc), sd(d_op_res$re), sd(d_op_res$ri)))
cat("  NOTE: Because within-state SD of z_Cult (%.3f) vs z_Econ (%.3f) differs, we report BOTH\n",
    "        global-SD coefficients AND within-state-SD standardized coefficients!\n")

# Scale by within-state SD too for exact apples-to-apples comparison!
sd_w_cult <- sd(d_op_res$rc)
sd_w_econ <- sd(d_op_res$re)
sd_w_ideo <- sd(d_op_res$ri)
d_op <- d_op %>%
  mutate(
    zw_Cult = z_Cult / sd_w_cult,
    zw_Econ = z_Econ / sd_w_econ,
    zw_Ideo = z_Ideo / sd_w_ideo
  )

# -------------------------------------------------------------------------
# 2. POLICY-FAMILY REPRESENTATION HORSE-RACE (1998-2019 STATE+YEAR FE + WALD TEST)
# -------------------------------------------------------------------------
rep_dvs <- c(
  "irt_audited_2026", "policy_count_binding", "policy_count_22_complete",
  "D1_UtilityMandates", "D2_Decoupling", "D3_SymbolicProc", "D4_SubsidyVol", "D5_CapAndCar", "D6_GasTaxLogNom",
  "x_rps_binding_audited", "w4_rps_audited", "x_eers_ffill", "w4_electric_decoupling_21",
  "environment_ghg_cap_audited", "ca_car_std_clean", "ghg_standards_audited",
  "climate_action_plan_state_initiated", "w_ghg_targets_audited", "w_complete_streets_21",
  "w_Environment_Solar_TaxCredit_21", "pace_21", "netmeter_yearadopted_21"
)

# Helper for Wald test H0: b_Cult - b_Econ = 0 using clustered vcov!
wald_diff_test <- function(mod, v1, v2) {
  b <- coef(mod)
  V <- vcov(mod)
  diff_est <- unname(b[v1] - b[v2])
  diff_se  <- sqrt(unname(V[v1, v1] + V[v2, v2] - 2 * V[v1, v2]))
  t_stat   <- diff_est / diff_se
  df_g     <- length(unique(mod$fixef_id$abb)) - 1
  p_val    <- 2 * pt(-abs(t_stat), df = df_g)
  c(diff = diff_est, se = diff_se, t = t_stat, p = p_val)
}

rep_rows <- list()
for (spec in c("opinion_only_globalSD", "opinion_only_withinSD", "full_controls_withinSD")) {
  for (dv in rep_dvs) {
    fml <- if (spec == "opinion_only_globalSD") {
      as.formula(paste0(dv, " ~ z_Cult + z_Econ | abb + year"))
    } else if (spec == "opinion_only_withinSD") {
      as.formula(paste0(dv, " ~ zw_Cult + zw_Econ | abb + year"))
    } else {
      as.formula(paste0(dv, " ~ zw_Cult + zw_Econ + zw_Ideo + UtilityDereg + z_Min + z_GDP | abb + year"))
    }
    m <- feols(fml, data = d_op, cluster = ~abb)
    ct <- coeftable(m)
    c_name <- ifelse(spec == "opinion_only_globalSD", "z_Cult", "zw_Cult")
    e_name <- ifelse(spec == "opinion_only_globalSD", "z_Econ", "zw_Econ")
    wt <- wald_diff_test(m, c_name, e_name)
    rep_rows[[length(rep_rows) + 1]] <- tibble(
      spec = spec, dv = dv, n = m$nobs,
      b_Cult = round(ct[c_name, 1], 4), p_Cult = round(ct[c_name, 4], 4),
      b_Econ = round(ct[e_name, 1], 4), p_Econ = round(ct[e_name, 4], 4),
      b_Ideo = if ("zw_Ideo" %in% rownames(ct)) round(ct["zw_Ideo", 1], 4) else NA_real_,
      p_Ideo = if ("zw_Ideo" %in% rownames(ct)) round(ct["zw_Ideo", 4], 4) else NA_real_,
      diff_Cult_minus_Econ = round(wt["diff"], 4),
      p_wald_diff = round(wt["p"], 4),
      r2_within = round(fitstat(m, "wr2")$wr2, 4)
    )
  }
}
rep_df <- bind_rows(rep_rows)
write_csv(rep_df, file.path(out_dir, "hunt6_05_representation_cult_vs_econ_twfe.csv"))

cat("\n=== TABLE 1: CULTURAL vs ECONOMIC OPINION (WITHIN-STATE SD SCALE, STATE+YEAR FE, 1998-2019) ===\n")
cat("Note: 1 unit of zw_Cult / zw_Econ = 1 within-state SD shift (exact apples-to-apples scale!)\n")
print(rep_df %>% filter(spec == "opinion_only_withinSD") %>%
        select(dv, b_Cult, p_Cult, b_Econ, p_Econ, diff_Cult_minus_Econ, p_wald_diff, r2_within),
      n = 25, width = 160)

cat("\n=== TABLE 2: WITH LEGISLATIVE IDEOLOGY + DEREG + MINING + GDP CONTROLS (WITHIN-STATE SD) ===\n")
print(rep_df %>% filter(spec == "full_controls_withinSD") %>%
        select(dv, b_Cult, p_Cult, b_Econ, p_Econ, b_Ideo, p_Ideo, diff_Cult_minus_Econ, p_wald_diff),
      n = 25, width = 170)

# -------------------------------------------------------------------------
# 3. THE "CULTURALIZATION OF CLIMATE POLICY": CROSS-SECTIONAL YEAR-BY-YEAR (1998-2019)
#    & ERA INTERACTION IN STATE+YEAR FE!
# -------------------------------------------------------------------------
yr_cult_econ <- bind_rows(lapply(1998:2019, function(yr) {
  sub <- d_op %>% filter(year == yr)
  # Standardize within year so slopes are exact standardized betas!
  sub <- sub %>% mutate(
    y_irt = zstd(irt_audited_2026),
    y_bind = zstd(policy_count_binding),
    xc = zstd(mass_cult_con_est),
    xe = zstd(mass_econ_con_est)
  )
  m_irt <- lm(y_irt ~ xc + xe, data = sub)
  m_bind <- lm(y_bind ~ xc + xe, data = sub)
  ct_i <- coeftest(m_irt, vcov = vcovHC(m_irt, type = "HC2"))
  ct_b <- coeftest(m_bind, vcov = vcovHC(m_bind, type = "HC2"))
  tibble(
    year = yr,
    r_irt_cult = round(cor(sub$y_irt, sub$xc), 3),
    r_irt_econ = round(cor(sub$y_irt, sub$xe), 3),
    beta_irt_cult = round(ct_i["xc", 1], 3), p_irt_cult = round(ct_i["xc", 4], 4),
    beta_irt_econ = round(ct_i["xe", 1], 3), p_irt_econ = round(ct_i["xe", 4], 4),
    beta_bind_cult = round(ct_b["xc", 1], 3), beta_bind_econ = round(ct_b["xe", 1], 3),
    r2_irt = round(summary(m_irt)$r.squared, 3)
  )
}))
write_csv(yr_cult_econ, file.path(out_dir, "hunt6_05_culturalization_by_year_1998_2019.csv"))

cat("\n=== YEAR-BY-YEAR CROSS-SECTIONAL HORSE-RACE (STD BETAS ON IRT & BINDING COUNT, N=35) ===\n")
print(yr_cult_econ %>% filter(year %in% c(1998, 2001, 2004, 2007, 2010, 2013, 2016, 2019)), n = 15, width = 160)

# Era-interaction in TWFE (Era2 = 2009-2019 vs Era1 = 1998-2008)
d_op <- d_op %>% mutate(post09 = as.integer(year >= 2009))
cat("\n=== ERA INTERACTION TEST IN STATE+YEAR FE (1998-2008 vs 2009-2019) ===\n")
for (dv in c("irt_audited_2026", "D1_UtilityMandates", "D3_SymbolicProc", "D5_CapAndCar", "policy_count_binding")) {
  m_era <- feols(as.formula(paste0(dv, " ~ zw_Cult * post09 + zw_Econ * post09 | abb + year")),
                 data = d_op, cluster = ~abb)
  ct <- coeftable(m_era)
  cat(sprintf("  %-22s | Cult_98_08=%+.3f (p=%.3f), Cult_x_Post09=%+.3f (p=%.3f) | Econ_98_08=%+.3f (p=%.3f), Econ_x_Post09=%+.3f (p=%.3f)\n",
              dv,
              ct["zw_Cult", 1], ct["zw_Cult", 4], ct["zw_Cult:post09", 1], ct["zw_Cult:post09", 4],
              ct["zw_Econ", 1], ct["zw_Econ", 4], ct["post09:zw_Econ", 1], ct["post09:zw_Econ", 4]))
}

# -------------------------------------------------------------------------
# 4. EXPLAINING THE 2021-2026 GREAT DIVERGENCE (N = 35 DISCOVERY STATES!)
# -------------------------------------------------------------------------
d19_s <- df %>% filter(year == 2019) %>%
  select(abb, sh_mining_19 = sh_realgdp_mining_og, res_gas_share_19 = res_gas_share,
         solar_dist_19 = solar_dist_share_tot_elec, ln_gdp_19 = ln_realgdp_pc,
         co2_elec_int_19 = co2_elec_intensity_mt_per_mwh)

d20_s <- df %>% filter(year == 2020) %>%
  select(abb, irt_2020 = irt_audited_2026, bind_2020 = policy_count_binding,
         ces_2020 = is_100_ces, gas_pre_2020 = gas_preemption_audited,
         nb_2020 = net_billing_shifted, rps_2020 = x_rps_binding_audited,
         gastax_real_2020 = z_gasoline_tax_real_cpi)

d26_s <- df %>% filter(year == 2026) %>%
  select(abb, irt_2026 = irt_audited_2026, bind_2026 = policy_count_binding,
         ces_2026 = is_100_ces, gas_pre_2026 = gas_preemption_audited,
         acc2_2026 = acc2_zev_mandate, acc2_pause_26 = acc2_state_pause_2526,
         nb_2026 = net_billing_shifted, rps_2026 = x_rps_binding_audited,
         gastax_real_2026 = z_gasoline_tax_real_cpi,
         pre21_MassCultCon, pre21_MassEconCon, pre21_Ideology, pre21_Polarization,
         pre21_UnifiedRep, pre21_UnifiedDem, pre21_Dereg,
         Base_CoalGen_Share, NREL_Wind_MeanCF, NREL_Solar_MeanCF, PctUrban_2020)

# Flag RPS/EERS retreat between 2010 and 2026
retreat_flag <- df %>%
  filter(year >= 2010) %>%
  group_by(abb) %>%
  summarise(
    rps_eers_retreat = as.integer(
      w4_rps_audited[year == 2026] < max(w4_rps_audited) |
      x_rps_binding_audited[year == 2026] < max(x_rps_binding_audited) - 0.5 |
      w_ee_21[year == 2026] < max(w_ee_21)
    ),
    .groups = "drop"
  )

div35 <- d26_s %>%
  left_join(d20_s, by = "abb") %>%
  left_join(d19_s, by = "abb") %>%
  left_join(retreat_flag, by = "abb") %>%
  mutate(
    delta_irt_20_26     = irt_2026 - irt_2020,
    delta_bind_20_26    = bind_2026 - bind_2020,
    adopt_ces_21_26     = as.integer(ces_2026 == 1 & ces_2020 == 0),
    adopt_gaspre_21_26  = as.integer(gas_pre_2026 == 1 & gas_pre_2020 == 0),
    adopt_nb_21_26      = as.integer(nb_2026 == 1 & nb_2020 == 0),
    delta_rps_20_26     = rps_2026 - rps_2020,
    delta_gastax_20_26  = gastax_real_2026 - gastax_real_2020,
    # Extremity / Horseshoe term!
    pre21_Ideo_abs      = abs(pre21_Ideology),
    pre21_Ideo_sq       = pre21_Ideology^2
  )

write_csv(div35, file.path(out_dir, "hunt6_05_divergence_2021_2026_state_table.csv"))

cat("\n=== DISCOVERY 35: STATE-BY-STATE 2020->2026 POLICY DIVERGENCE TABLE ===\n")
print(div35 %>%
        arrange(desc(delta_irt_20_26)) %>%
        select(abb, irt_2020, irt_2026, delta_irt_20_26, delta_bind_20_26,
               ces_2026, acc2_2026, gas_pre_2026, nb_2026, rps_eers_retreat,
               pre21_MassCultCon, pre21_MassEconCon, pre21_Ideology, pre21_Polarization),
      n = 35, width = 190)

# Bivariate correlation matrix: ALL 2021-2026 divergence outcomes vs ALL pre-2021 predictors!
div_outcomes <- c("delta_irt_20_26", "delta_bind_20_26", "ces_2026", "adopt_ces_21_26",
                  "gas_pre_2026", "acc2_2026", "nb_2026", "rps_eers_retreat", "delta_rps_20_26", "delta_gastax_20_26")
div_preds <- c("pre21_MassCultCon", "pre21_MassEconCon", "pre21_Ideology", "pre21_Polarization",
               "pre21_UnifiedRep", "pre21_Dereg", "Base_CoalGen_Share", "sh_mining_19",
               "res_gas_share_19", "solar_dist_19", "NREL_Wind_MeanCF", "NREL_Solar_MeanCF",
               "irt_2020", "pre21_Ideo_sq")

div_biv <- bind_rows(lapply(div_outcomes, function(ov) {
  bind_rows(lapply(div_preds, function(pr) {
    ok <- !is.na(div35[[ov]]) & !is.na(div35[[pr]])
    ct <- cor.test(div35[[ov]][ok], div35[[pr]][ok])
    tibble(outcome = ov, pred = pr, n = sum(ok), r = round(unname(ct$estimate), 3), p = round(ct$p.value, 4))
  }))
}))
write_csv(div_biv, file.path(out_dir, "hunt6_05_divergence_bivariate_corrs.csv"))

cat("\n=== 2021-2026 DIVERGENCE BIVARIATE CORRELATIONS WITH PRE-2021 PREDICTORS (N=35; NREL N=33) ===\n")
div_biv_wide <- div_biv %>%
  mutate(cell = sprintf("%+.2f%s", r, ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", ifelse(p < 0.10, ".", ""))))) %>%
  select(outcome, pred, cell) %>%
  pivot_wider(names_from = pred, values_from = cell)
print(div_biv_wide %>% select(outcome, pre21_MassCultCon, pre21_MassEconCon, pre21_Ideology,
                              pre21_Polarization, Base_CoalGen_Share, sh_mining_19, res_gas_share_19,
                              NREL_Wind_MeanCF, irt_2020, pre21_Ideo_sq),
      n = 15, width = 190)

# Parsimonious Standardized Multivariate Horse-Races (HC2 SEs, N=35)!
# Model A: Cultural vs Economic Mass Opinion (exact 2-variable horse race!)
# Model B: Cultural + Economic + Polarization + Material (Base_CoalGen_Share + sh_mining_19)
# Model C: Opinion (Cult + Econ) + Elite Ideology + Baseline irt_2020 (controlling for path dependence!)
div35_z <- div35 %>%
  mutate(
    z_Cult = zstd(pre21_MassCultCon),
    z_Econ = zstd(pre21_MassEconCon),
    z_Ideo = zstd(pre21_Ideology),
    z_Pol  = zstd(pre21_Polarization),
    z_Coal = zstd(Base_CoalGen_Share),
    z_Min  = zstd(sh_mining_19),
    z_GasH = zstd(res_gas_share_19),
    z_Wind = zstd(NREL_Wind_MeanCF),
    z_SolD = zstd(solar_dist_19),
    z_IRT20 = zstd(irt_2020),
    z_IdeoSq = zstd(pre21_Ideo_sq)
  )

cat("\n=== MULTIVARIATE HORSE-RACES FOR 2021-2026 DIVERGENCE (N=35, HC2 SEs) ===\n")
hr_div_rows <- list()
key_div_outs <- c("delta_irt_20_26", "delta_bind_20_26", "ces_2026", "adopt_ces_21_26",
                  "gas_pre_2026", "acc2_2026", "rps_eers_retreat")

for (ov in key_div_outs) {
  specs <- list(
    M1_Cult_vs_Econ = paste0(ov, " ~ z_Cult + z_Econ"),
    M2_Cult_Econ_Pol_Coal = paste0(ov, " ~ z_Cult + z_Econ + z_Pol + z_Coal"),
    M3_Cult_Econ_Ideo_IRT20 = paste0(ov, " ~ z_Cult + z_Econ + z_Ideo + z_IRT20"),
    M4_Cult_Econ_Mining_Wind = paste0(ov, " ~ z_Cult + z_Econ + z_Min + z_Wind")
  )
  cat(sprintf("\n--- DV: %s ---\n", ov))
  for (sname in names(specs)) {
    m <- lm(as.formula(specs[[sname]]), data = div35_z)
    ct <- coeftest(m, vcov = vcovHC(m, type = "HC2"))
    r2 <- summary(m)$r.squared
    adj_r2 <- summary(m)$adj.r.squared
    terms_str <- paste(sapply(rownames(ct)[-1], function(tm) {
      sprintf("%s=%+.3f(p=%.3f)", tm, ct[tm, 1], ct[tm, 4])
    }), collapse = " | ")
    cat(sprintf("  %-24s (N=%d, R2=%.3f, adjR2=%.3f): %s\n", sname, nobs(m), r2, adj_r2, terms_str))
    for (tm in rownames(ct)[-1]) {
      hr_div_rows[[length(hr_div_rows) + 1]] <- tibble(
        outcome = ov, model = sname, term = tm,
        est = round(ct[tm, 1], 4), se = round(ct[tm, 2], 4), pval = round(ct[tm, 4], 4),
        r2 = round(r2, 4), adj_r2 = round(adj_r2, 4), n = nobs(m)
      )
    }
  }
}
write_csv(bind_rows(hr_div_rows), file.path(out_dir, "hunt6_05_divergence_horserace_models.csv"))

# -------------------------------------------------------------------------
# 5. SPECIFIC TESTS: (a) GAS PREEMPTION vs HEATING GAS DEPENDENCE!
#    (b) NET BILLING ROLLBACK HORSESHOE (IDEOLOGY^2 + DISTRIBUTED SOLAR!)
# -------------------------------------------------------------------------
cat("\n=== SPECIAL TEST A: GAS PREEMPTION (2026) — CULTURE WAR vs MATERIAL RESIDENTIAL GAS DEPENDENCE! ===\n")
m_gp1 <- lm(gas_pre_2026 ~ z_Cult + z_Econ + z_GasH + z_Min, data = div35_z)
print(coeftest(m_gp1, vcov = vcovHC(m_gp1, type = "HC2")))
cat(sprintf("R2 = %.3f | Adj R2 = %.3f\n", summary(m_gp1)$r.squared, summary(m_gp1)$adj.r.squared))

cat("\n=== SPECIAL TEST B: NET BILLING SHIFT (2026) — HORSESHOE THEORY (IDEOLOGY^2 & DISTRIBUTED SOLAR)! ===\n")
m_nb1 <- lm(nb_2026 ~ pre21_Ideology + pre21_Ideo_sq, data = div35_z)
print(coeftest(m_nb1, vcov = vcovHC(m_nb1, type = "HC2")))
cat(sprintf("Linear + Quadratic Ideology: R2 = %.3f | Adj R2 = %.3f\n",
            summary(m_nb1)$r.squared, summary(m_nb1)$adj.r.squared))

m_nb2 <- lm(nb_2026 ~ pre21_Ideology + pre21_Ideo_sq + solar_dist_19 + pre21_Dereg, data = div35_z)
print(coeftest(m_nb2, vcov = vcovHC(m_nb2, type = "HC2")))
cat(sprintf("Adding solar_dist_19 & Dereg: R2 = %.3f | Adj R2 = %.3f\n",
            summary(m_nb2)$r.squared, summary(m_nb2)$adj.r.squared))

# Check Net Billing rate by Ideology tercile (Blue vs Purple vs Red)!
div35_terc <- div35 %>%
  mutate(ideo_bin = case_when(
    pre21_Ideology < -0.4 ~ "1_DeepBlue (<-0.4)",
    pre21_Ideology <= 0.4 ~ "2_Purple (-0.4 to +0.4)",
    TRUE                  ~ "3_DeepRed (>+0.4)"
  )) %>%
  group_by(ideo_bin) %>%
  summarise(
    n = n(),
    states = paste(abb, collapse = ","),
    nb_rate_pct = round(100 * mean(nb_2026), 1),
    nb_states = paste(abb[nb_2026 == 1], collapse = ","),
    mean_solar_dist_19_nb = round(mean(solar_dist_19[nb_2026 == 1], na.rm = TRUE), 2),
    gas_pre_pct = round(100 * mean(gas_pre_2026), 1),
    ces100_pct = round(100 * mean(ces_2026), 1),
    .groups = "drop"
  )
cat("\n=== HORSESHOE TABLE: NET BILLING ROLLBACK vs GAS PREEMPTION vs 100% CES BY IDEOLOGY GROUP ===\n")
print(div35_terc, width = 180)
write_csv(div35_terc, file.path(out_dir, "hunt6_05_horseshoe_netbilling_table.csv"))

cat("\nDONE: hunt6_05_representation_cultural_divergence.R completed.\n")
