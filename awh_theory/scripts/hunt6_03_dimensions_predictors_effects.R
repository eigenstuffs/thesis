#!/usr/bin/env Rscript
# hunt6_03_dimensions_predictors_effects.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery").
# Phase 2: What Predicts Each Climate Policy Dimension & What Does Each Dimension Do?
#   - Compares empirical rotated factors AND transparent theory-based sub-indices
#   - Descriptives first: pooled & within-state correlations, SDs, VIFs
#   - Antecedents: Cross-sectional (2019, 2026) & State+Year FE (1998-2019/2020)
#   - Consequences: Clean State+Year FE (t-1 and t-3 lags) + 2000->2024 long differences
#     on CO2 (total, elec + exact Kaya-Trade decomposition, trans, bldg), renewables, and rates.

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
    x_eers_ffill = x_eers
  ) %>%
  tidyr::fill(x_eers_ffill, .direction = "down") %>%
  ungroup()

# -------------------------------------------------------------------------
# 1. BUILD TRANSPARENT POLICY DIMENSIONS + EMPIRICAL VARIMAX SCORES
# -------------------------------------------------------------------------
# Theory-grounded transparent sub-indices (standardized over Discovery 35 1998-2026):
#   D1_UtilityMandates : Upstream/hidden utility supply & efficiency mandates
#                        (x_rps_binding_audited, x_eers_ffill, PBF, community_solar, fgd_21)
#   D2_Decoupling      : Utility revenue-decoupling rate design (empirically orthogonal within-state!)
#                        (w4_electric_decoupling_21, w4_gas_decoupling_21)
#   D3_SymbolicProc    : Symbolic/expressive/procedural commitments
#                        (climate_action_plan_state_initiated, w_ghg_targets_audited,
#                         w_complete_streets_21, w_gg_rr_21, w_environment_state_nepas_21)
#   D3a_PureSymbolic   : Strictly non-binding / advisory / voluntary versions only
#                        (climate_action_plan, w_ghg_targets==1, w_complete_streets>0, w_gg_rr==1, w4_rps==1)
#   D4_SubsidyVol      : Subsidies & voluntary consumer options
#                        (w_Environment_Solar_TaxCredit_21, pace_21, netmeter_yearadopted_21, w_mgpo_21)
#   D5_CapAndCar       : Visible direct-cap & vehicle emissions regulations
#                        (environment_ghg_cap_audited, ca_car_std_clean, ghg_standards_audited)
#   D6_GasTaxReal      : Direct visible carbon/fuel price (z_gasoline_tax_real_cpi, standardized)
#   D7_GasPreempt      : Partisan counter-policy (gas_preemption_audited)
#   D8_NetBillingShift : Technocratic utility solar rollback (net_billing_shifted)

df <- df %>%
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
    D3a_PureSymbolic = zstd(rowMeans(cbind(
      zstd(climate_action_plan_state_initiated),
      zstd(as.numeric(w_ghg_targets_audited == 1)),
      zstd(as.numeric(w_complete_streets_21 > 0)),
      zstd(as.numeric(w_gg_rr_21 == 1)),
      zstd(as.numeric(w4_rps_audited == 1))
    ), na.rm = TRUE)),
    D4_SubsidyVol = zstd(rowMeans(cbind(
      zstd(w_Environment_Solar_TaxCredit_21), zstd(pace_21),
      zstd(netmeter_yearadopted_21), zstd(w_mgpo_21)
    ), na.rm = TRUE)),
    D5_CapAndCar = zstd(rowMeans(cbind(
      zstd(environment_ghg_cap_audited), zstd(ca_car_std_clean), zstd(ghg_standards_audited)
    ), na.rm = TRUE)),
    D6_GasTaxReal = zstd(z_gasoline_tax_real_cpi),
    D7_GasPreempt = as.numeric(gas_preemption_audited),
    D8_NetBillingShift = as.numeric(net_billing_shifted)
  )

# Also compute empirical 3-factor Varimax scores on Pooled 21 non-redundant (oriented positively)
vars_21 <- c(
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
M <- scale(as.matrix(df[, vars_21]))
eig <- eigen(cor(M), symmetric = TRUE)
L3 <- eig$vectors[, 1:3] %*% diag(sqrt(eig$values[1:3]))
vm3 <- varimax(L3)
S3 <- M %*% eig$vectors[, 1:3] %*% diag(1 / sqrt(eig$values[1:3])) %*% vm3$rotmat
# Orient F1 positively with RPS, F2 positively with Gas_Tax_Real (anti-preemption), F3 positively with Power_EPS
if (cor(S3[, 1], df$x_rps_binding_audited) < 0) S3[, 1] <- -S3[, 1]
if (cor(S3[, 2], df$z_gasoline_tax_real_cpi) < 0) S3[, 2] <- -S3[, 2]
if (cor(S3[, 3], df$ghg_standards_audited) < 0) S3[, 3] <- -S3[, 3]
df$EmpF1_CoreMandates  <- as.numeric(scale(S3[, 1]))
df$EmpF2_TaxVsPreempt  <- as.numeric(scale(S3[, 2]))
df$EmpF3_VolIncentEPS  <- as.numeric(scale(S3[, 3]))

# Lagged dimensions (t-1 and t-3) strictly within state
dim_vars <- c("D1_UtilityMandates", "D2_Decoupling", "D3_SymbolicProc", "D3a_PureSymbolic",
              "D4_SubsidyVol", "D5_CapAndCar", "D6_GasTaxReal", "D7_GasPreempt", "D8_NetBillingShift",
              "EmpF1_CoreMandates", "EmpF2_TaxVsPreempt", "EmpF3_VolIncentEPS", "irt_audited_2026")

df <- df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(across(all_of(dim_vars), list(l1 = ~lag(.x, 1), l3 = ~lag(.x, 3)))) %>%
  ungroup()

# -------------------------------------------------------------------------
# 2. DESCRIPTIVES FIRST: CORRELATIONS (POOLED & WITHIN-STATE TWFE) + SDs
# -------------------------------------------------------------------------
sub_dims <- c("D1_UtilityMandates", "D2_Decoupling", "D3_SymbolicProc", "D3a_PureSymbolic",
              "D4_SubsidyVol", "D5_CapAndCar", "D6_GasTaxReal", "D7_GasPreempt", "D8_NetBillingShift",
              "irt_audited_2026", "EmpF1_CoreMandates", "EmpF2_TaxVsPreempt", "EmpF3_VolIncentEPS")

cat("=== DESCRIPTIVES: POOLED CORRELATIONS AMONG DIMENSIONS (1998-2026, N=1015) ===\n")
cor_pool <- round(cor(df[, sub_dims], use = "pairwise.complete.obs"), 3)
print(cor_pool)

# Within-state (State + Year FE demeaned) correlations & within-state SDs!
df_res <- df %>% select(abb, year, all_of(sub_dims))
within_sds <- numeric(length(sub_dims)); names(within_sds) <- sub_dims
for (v in sub_dims) {
  m <- feols(as.formula(paste0(v, " ~ 1 | abb + year")), data = df_res)
  df_res[[v]] <- as.numeric(resid(m))
  within_sds[v] <- sd(df_res[[v]])
}
cat("\n=== DESCRIPTIVES: WITHIN-STATE (STATE+YEAR FE DEMEANED) SDs ===\n")
print(round(within_sds, 3))
cat("\n=== DESCRIPTIVES: WITHIN-STATE (STATE+YEAR FE DEMEANED) CORRELATIONS ===\n")
cor_twfe <- round(cor(df_res[, sub_dims], use = "pairwise.complete.obs"), 3)
print(cor_twfe)

write_csv(as_tibble(cor_pool, rownames = "dim"), file.path(out_dir, "hunt6_03_dim_corr_pooled.csv"))
write_csv(as_tibble(cor_twfe, rownames = "dim"), file.path(out_dir, "hunt6_03_dim_corr_twfe.csv"))

# Check VIF among the 6 core pro-climate dimensions in TWFE space!
core6 <- c("D1_UtilityMandates", "D2_Decoupling", "D3_SymbolicProc", "D4_SubsidyVol", "D5_CapAndCar", "D6_GasTaxReal")
vifs <- sapply(core6, function(v) {
  others <- setdiff(core6, v)
  r2 <- summary(lm(as.formula(paste0(v, " ~ ", paste(others, collapse = " + "))), data = df_res))$r.squared
  1 / (1 - r2)
})
cat("\n=== WITHIN-STATE (TWFE) VIF AMONG 6 THEORY DIMENSIONS ===\n")
print(round(vifs, 2))

# -------------------------------------------------------------------------
# 3. WHAT PREDICTS EACH DIMENSION? (ANTECEDENTS: CROSS-SECTION & STATE+YEAR FE)
# -------------------------------------------------------------------------
# Standardized predictors for apples-to-apples comparison
df_ant <- df %>%
  mutate(
    z_Ideology     = zstd(Ideology),
    z_Polarization = zstd(Polarization),
    z_MassCultCon  = zstd(mass_cult_con_est),
    z_MassEconCon  = zstd(mass_econ_con_est),
    z_MiningGDP    = zstd(sh_realgdp_mining_og),
    z_RealGDPpc    = zstd(ln_realgdp_pc),
    z_CoalBase     = zstd(Base_CoalGen_Share),
    z_WindCF       = zstd(NREL_Wind_MeanCF),
    z_SolarCF      = zstd(NREL_Solar_MeanCF),
    z_UnionPriv    = zstd(Union_Private),
    z_UnionPub     = zstd(Union_Public)
  )

target_dims <- c("D1_UtilityMandates", "D2_Decoupling", "D3_SymbolicProc", "D3a_PureSymbolic",
                 "D4_SubsidyVol", "D5_CapAndCar", "D6_GasTaxReal",
                 "EmpF1_CoreMandates", "EmpF2_TaxVsPreempt", "EmpF3_VolIncentEPS", "irt_audited_2026")

# 3A. Cross-sectional (2019, N=35, exact overlap with Caughey-Warshaw & Shor-McCarty!)
# Wait: check missingness in 2019 for political/NREL variables!
d19 <- df_ant %>% filter(year == 2019)
cat("\n--- 2019 Cross-Section Predictor Non-NA counts (Discovery 35) ---\n")
print(sapply(d19[, c("Ideology", "Polarization", "mass_cult_con_est", "mass_econ_con_est",
                     "UtilityDereg", "Base_CoalGen_Share", "sh_realgdp_mining_og",
                     "NREL_Wind_MeanCF", "ln_realgdp_pc", "UnifiedDem", "UnifiedRep", "SplitLegislature")],
             function(x) sum(!is.na(x))))

# Bivariate cross-sectional correlations in 2019 (N=35; N=33 for NREL)
pred_cs <- c("Ideology", "Polarization", "mass_cult_con_est", "mass_econ_con_est",
             "UnifiedDem", "UnifiedRep", "UtilityDereg", "Base_CoalGen_Share",
             "sh_realgdp_mining_og", "NREL_Wind_MeanCF", "NREL_Solar_MeanCF",
             "ln_realgdp_pc", "Union_Private", "Union_Public", "PctUrban_2020")

ant_grid <- expand.grid(dim = c(target_dims, "D7_GasPreempt", "D8_NetBillingShift"),
                        pred = pred_cs, stringsAsFactors = FALSE)
d19_ord <- d19 %>% arrange(abb)
d26_ord <- df %>% filter(year == 2026) %>% arrange(abb)

ant_cs_biv <- bind_rows(lapply(seq_len(nrow(ant_grid)), function(i) {
  dm <- ant_grid$dim[i]
  pr <- ant_grid$pred[i]
  yvec <- if (dm %in% c("D7_GasPreempt", "D8_NetBillingShift")) d26_ord[[dm]] else d19_ord[[dm]]
  xvec <- d19_ord[[pr]]
  ok <- !is.na(xvec) & !is.na(yvec)
  if (sum(ok) >= 10 && sd(yvec[ok]) > 0 && sd(xvec[ok]) > 0) {
    ct <- cor.test(xvec[ok], yvec[ok])
    tibble(dim = dm, pred = pr, n = sum(ok), r = unname(ct$estimate), p = ct$p.value)
  } else {
    tibble(dim = dm, pred = pr, n = sum(ok), r = NA_real_, p = NA_real_)
  }
}))

write_csv(ant_cs_biv, file.path(out_dir, "hunt6_03_antecedents_cs2019_bivariate.csv"))

cat("\n=== CROSS-SECTIONAL (2019, N=35) CORRELATIONS: WHAT PREDICTS EACH DIMENSION? ===\n")
ant_wide <- ant_cs_biv %>%
  mutate(r_str = sprintf("%+.2f%s", r, ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", ifelse(p < 0.10, ".", ""))))) %>%
  select(dim, pred, r_str) %>%
  pivot_wider(names_from = pred, values_from = r_str)
print(ant_wide %>% select(dim, Ideology, mass_cult_con_est, mass_econ_con_est, UtilityDereg,
                          Base_CoalGen_Share, sh_realgdp_mining_og, NREL_Wind_MeanCF, ln_realgdp_pc),
      n = 20, width = 180)

# 3B. Within-State (State + Year FE, 1998-2019, clustered by state): What MOVES each dimension over time?
# Clean horse-race: z_Ideology + z_MassCultCon + z_MassEconCon + UtilityDereg + z_MiningGDP + z_RealGDPpc | abb + year
ant_twfe_rows <- lapply(target_dims, function(dv) {
  fml <- as.formula(paste0(dv, " ~ z_Ideology + z_MassCultCon + z_MassEconCon + UtilityDereg + z_MiningGDP + z_RealGDPpc | abb + year"))
  m <- feols(fml, data = df_ant %>% filter(year <= 2019), cluster = ~abb)
  ct <- coeftable(m)
  tibble(
    dim = dv,
    term = rownames(ct),
    est = ct[, 1],
    se = ct[, 2],
    tval = ct[, 3],
    pval = ct[, 4],
    n_obs = m$nobs,
    r2_within = fitstat(m, "wr2")$wr2
  )
}) %>% bind_rows()

write_csv(ant_twfe_rows, file.path(out_dir, "hunt6_03_antecedents_twfe_1998_2019.csv"))

cat("\n=== WITHIN-STATE (STATE+YEAR FE, 1998-2019) ANTECEDENTS OF EACH DIMENSION ===\n")
ant_twfe_wide <- ant_twfe_rows %>%
  mutate(cell = sprintf("%+.3f (p=%.3f)", est, pval)) %>%
  select(dim, term, cell) %>%
  pivot_wider(names_from = term, values_from = cell)
print(ant_twfe_wide, n = 20, width = 200)

# -------------------------------------------------------------------------
# 4. WHAT DOES EACH DIMENSION DO TO EMISSIONS, RENEWABLES, DEMAND & RATES?
# -------------------------------------------------------------------------
outcomes <- c(
  "ln_co2_total_pc",
  "ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh",
  "ln_co2_trans_pc", "ln_motorgas_pc", "ln_co2_bldg_pc",
  "wind_plus_solar_pct", "solargen_pct", "windgen_pct", "solar_dist_share_tot_elec",
  "ln_p_elec_res", "ln_p_elec_ind", "ln_res_ind_ratio"
)

# 4A. Univariate State + Year FE (lagged t-1 and t-3) for EVERY dimension & EVERY outcome
# Estimand: Average within-state association between a 1-SD increase in Dimension k (at t-1 or t-3)
# and outcome Y at t, netting out state-fixed traits and national year shocks (Discovery 35).
univ_rows <- list()
for (lag_tag in c("l1", "l3")) {
  for (dv in outcomes) {
    for (dm in c("D1_UtilityMandates", "D2_Decoupling", "D3_SymbolicProc", "D3a_PureSymbolic",
                 "D4_SubsidyVol", "D5_CapAndCar", "D6_GasTaxReal",
                 "EmpF1_CoreMandates", "EmpF2_TaxVsPreempt", "EmpF3_VolIncentEPS", "irt_audited_2026")) {
      xcol <- paste0(dm, "_", lag_tag)
      m <- feols(as.formula(paste0(dv, " ~ ", xcol, " | abb + year")), data = df, cluster = ~abb)
      ct <- coeftable(m)
      univ_rows[[length(univ_rows) + 1]] <- tibble(
        lag = lag_tag, outcome = dv, dim = dm,
        est = ct[1, 1], se = ct[1, 2], tval = ct[1, 3], pval = ct[1, 4],
        n_obs = m$nobs, r2_within = fitstat(m, "wr2")$wr2
      )
    }
  }
}
univ_df <- bind_rows(univ_rows)
write_csv(univ_df, file.path(out_dir, "hunt6_03_effects_univariate_twfe.csv"))

cat("\n=== UNIVARIATE STATE+YEAR FE EFFECTS (LAGGED t-1, 1-SD POLICY -> OUTCOME) ===\n")
u1_wide <- univ_df %>%
  filter(lag == "l1", dim %in% c("D1_UtilityMandates", "D2_Decoupling", "D3_SymbolicProc",
                                 "D4_SubsidyVol", "D5_CapAndCar", "D6_GasTaxReal", "irt_audited_2026")) %>%
  mutate(cell = sprintf("%+.3f%s", est, ifelse(pval < 0.01, "**", ifelse(pval < 0.05, "*", ifelse(pval < 0.10, ".", ""))))) %>%
  select(outcome, dim, cell) %>%
  pivot_wider(names_from = dim, values_from = cell)
print(u1_wide, n = 20, width = 180)

# 4B. SIMULTANEOUS HORSE-RACE (ALL 6 THEORY DIMENSIONS TOGETHER IN ONE STATE+YEAR FE MODEL!)
# Also check BOTH with and without ln_realgdp_pc control, and BOTH t-1 and t-3 lags!
hr_rows <- list()
for (lag_tag in c("l1", "l3")) {
  rhs_vars <- paste0(core6, "_", lag_tag)
  for (ctrl_tag in c("no_ctrl", "gdp_ctrl")) {
    rhs <- paste(rhs_vars, collapse = " + ")
    if (ctrl_tag == "gdp_ctrl") rhs <- paste0(rhs, " + ln_realgdp_pc")
    for (dv in outcomes) {
      m <- feols(as.formula(paste0(dv, " ~ ", rhs, " | abb + year")), data = df, cluster = ~abb)
      ct <- coeftable(m)
      for (r in seq_len(nrow(ct))) {
        hr_rows[[length(hr_rows) + 1]] <- tibble(
          lag = lag_tag, spec = ctrl_tag, outcome = dv,
          term = rownames(ct)[r],
          est = ct[r, 1], se = ct[r, 2], tval = ct[r, 3], pval = ct[r, 4],
          n_obs = m$nobs, r2_within = fitstat(m, "wr2")$wr2
        )
      }
    }
  }
}
hr_df <- bind_rows(hr_rows)
write_csv(hr_df, file.path(out_dir, "hunt6_03_effects_horserace_6dims_twfe.csv"))

cat("\n=== MULTIVARIATE HORSE-RACE (ALL 6 DIMENSIONS JOINTLY, STATE+YEAR FE, t-1, NO EXTRA CTRL) ===\n")
hr1_wide <- hr_df %>%
  filter(lag == "l1", spec == "no_ctrl", term != "ln_realgdp_pc") %>%
  mutate(term = gsub("_l1$", "", term),
         cell = sprintf("%+.3f (p=%.2f)%s", est, pval, ifelse(pval < 0.01, "**", ifelse(pval < 0.05, "*", "")))) %>%
  select(outcome, term, cell) %>%
  pivot_wider(names_from = term, values_from = cell)
print(hr1_wide, n = 20, width = 200)

cat("\n=== MULTIVARIATE HORSE-RACE (ALL 6 DIMENSIONS JOINTLY, STATE+YEAR FE, t-3, NO EXTRA CTRL) ===\n")
hr3_wide <- hr_df %>%
  filter(lag == "l3", spec == "no_ctrl", term != "ln_realgdp_pc") %>%
  mutate(term = gsub("_l3$", "", term),
         cell = sprintf("%+.3f (p=%.2f)%s", est, pval, ifelse(pval < 0.01, "**", ifelse(pval < 0.05, "*", "")))) %>%
  select(outcome, term, cell) %>%
  pivot_wider(names_from = term, values_from = cell)
print(hr3_wide, n = 20, width = 200)

# 4C. Also Horse-Race on the 3 EMPIRICAL VARIMAX FACTORS!
emp_hr_rows <- list()
for (dv in outcomes) {
  m <- feols(as.formula(paste0(dv, " ~ EmpF1_CoreMandates_l1 + EmpF2_TaxVsPreempt_l1 + EmpF3_VolIncentEPS_l1 | abb + year")),
             data = df, cluster = ~abb)
  ct <- coeftable(m)
  for (r in seq_len(nrow(ct))) {
    emp_hr_rows[[length(emp_hr_rows) + 1]] <- tibble(
      outcome = dv, term = rownames(ct)[r],
      est = ct[r, 1], se = ct[r, 2], tval = ct[r, 3], pval = ct[r, 4], n_obs = m$nobs
    )
  }
}
emp_hr_df <- bind_rows(emp_hr_rows)
write_csv(emp_hr_df, file.path(out_dir, "hunt6_03_effects_horserace_3empfactors_twfe.csv"))

cat("\n=== HORSE-RACE: 3 EMPIRICAL VARIMAX FACTORS (STATE+YEAR FE, t-1) ===\n")
print(emp_hr_df %>%
        mutate(cell = sprintf("%+.3f (p=%.3f)", est, pval)) %>%
        select(outcome, term, cell) %>%
        pivot_wider(names_from = term, values_from = cell),
      n = 20, width = 180)

# 4D. LONG-DIFFERENCE CHECK (2000 -> 2024, N = 35 Discovery States, HC2 SEs)
# Eliminates short-run dynamics/attenuation!
d_ld <- df %>%
  filter(year %in% c(2000, 2024)) %>%
  select(abb, year, all_of(core6), all_of(outcomes), irt_audited_2026) %>%
  pivot_wider(names_from = year, values_from = -c(abb, year))

ld_rows <- list()
for (dv in c("ln_co2_total_pc", "ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh",
             "ln_co2_trans_pc", "ln_motorgas_pc", "wind_plus_solar_pct", "ln_p_elec_res", "ln_res_ind_ratio")) {
  d_ld$dy <- d_ld[[paste0(dv, "_2024")]] - d_ld[[paste0(dv, "_2000")]]
  for (dm in c(core6, "irt_audited_2026")) {
    d_ld$dx <- d_ld[[paste0(dm, "_2024")]] - d_ld[[paste0(dm, "_2000")]]
    m <- lm(dy ~ dx, data = d_ld)
    ct <- coeftest(m, vcov = vcovHC(m, type = "HC2"))
    ld_rows[[length(ld_rows) + 1]] <- tibble(
      outcome = dv, dim = dm, est = ct[2, 1], se = ct[2, 2], pval = ct[2, 4],
      r2 = summary(m)$r.squared, n = nobs(m)
    )
  }
}
ld_df <- bind_rows(ld_rows)
write_csv(ld_df, file.path(out_dir, "hunt6_03_effects_longdiff_2000_2024.csv"))

cat("\n=== LONG-DIFFERENCE (2000 -> 2024, N=35, HC2) UNIVARIATE EFFECTS ===\n")
print(ld_df %>%
        mutate(cell = sprintf("%+.3f (p=%.2f)", est, pval)) %>%
        select(outcome, dim, cell) %>%
        pivot_wider(names_from = dim, values_from = cell),
      n = 20, width = 180)

cat("\nDONE: hunt6_03_dimensions_predictors_effects.R completed.\n")
