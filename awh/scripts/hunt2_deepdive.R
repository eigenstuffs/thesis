#!/usr/bin/env Rscript
# AWH Hunter 2 - Deep-Dive Stress Tests & Mechanism Diagnostics
# STRICT DISCOVERY-ONLY (in_discovery == TRUE; 40 states, 1998-2016)

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 140)
out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/outputs"

df <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel.rds")
d <- df %>% filter(in_discovery == TRUE)
stopifnot(nrow(d) == 760, length(unique(d$State)) == 40, all(d$Year <= 2016), all(!d$holdout_state))

d <- d %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    mass_econ_lag2 = lag(mass_econ_con_est, 2),
    mass_cult_lag2 = lag(mass_cult_con_est, 2),
    mass_econ_lag3 = lag(mass_econ_con_est, 3),
    mass_cult_lag3 = lag(mass_cult_con_est, 3),
    mass_econ_lag5 = lag(mass_econ_con_est, 5),
    mass_cult_lag5 = lag(mass_cult_con_est, 5),
    climate_irt_lag5 = lag(climate_irt, 5),
    pol_mean_st = mean(Polarization, na.rm = TRUE),
    pol_within  = Polarization - pol_mean_st,
    dems_mean_st = mean(Dems, na.rm = TRUE),
    dems_within  = Dems - dems_mean_st,
    reps_mean_st = mean(Reps, na.rm = TRUE),
    reps_within  = Reps - reps_mean_st,
    econ_mean_st = mean(mass_econ_con_est, na.rm = TRUE),
    cult_mean_st = mean(mass_cult_con_est, na.rm = TRUE),
    econ_within  = mass_econ_con_est - econ_mean_st,
    cult_within  = mass_cult_con_est - cult_mean_st,
    Year_num = as.numeric(Year)
  ) %>%
  ungroup() %>%
  mutate(
    z_econ = as.numeric(scale(mass_econ_con_est)),
    z_cult = as.numeric(scale(mass_cult_con_est)),
    z_econ_l1 = as.numeric(scale(mass_econ_con_lag1)),
    z_cult_l1 = as.numeric(scale(mass_cult_con_lag1)),
    z_econ_l3 = as.numeric(scale(mass_econ_lag3)),
    z_cult_l3 = as.numeric(scale(mass_cult_lag3)),
    z_econ_l5 = as.numeric(scale(mass_econ_lag5)),
    z_cult_l5 = as.numeric(scale(mass_cult_lag5)),
    z_pol_econ = as.numeric(scale(policy_updated_economic)),
    z_pol_soc  = as.numeric(scale(policy_updated_social)),
    z_clim     = as.numeric(scale(climate_irt)),
    z_mand     = as.numeric(scale(Pol_MandateCount)),
    z_inc      = as.numeric(scale(Pol_IncentiveEffCount)),
    z_rps      = as.numeric(scale(RPS_binding)),
    z_ideo     = as.numeric(scale(Ideology)),
    z_ideo_l1  = as.numeric(scale(Ideology_lag1)),
    z_ideo_l2  = as.numeric(scale(Ideology_lag2)),
    z_polar    = as.numeric(scale(Polarization)),
    z_polar_l1 = as.numeric(scale(Polarization_lag1)),
    z_polar_between = as.numeric(scale(pol_mean_st)),
    z_polar_within  = pol_within / sd(Polarization, na.rm = TRUE),
    z_dems     = as.numeric(scale(Dems)),
    z_reps     = as.numeric(scale(Reps)),
    Year_c     = (Year - 2007.5) / 10,
    Post2008   = as.integer(Year >= 2008),
    log_epc    = log(EmissionsPerCapita_tCO2),
    log_elec_pc = log(pmax(Elec_CO2_pc, 0.01)),
    log_nonelec_pc = log(pmax(NonElec_CO2_pc, 0.01)),
    log_ci     = log(CarbonIntensity_kg_per_MMBtu),
    log_ei     = log(EnergyIntensity_kBtu_per_2012USD),
    log_rgdp   = log(RealGDPPerCapita_2012USD)
  )

d99 <- d %>% filter(Year >= 1999)

extract_feols <- function(mod, label_list = list()) {
  ct <- as.data.frame(coeftable(mod))
  ct$term <- rownames(ct)
  rownames(ct) <- NULL
  names(ct) <- c("est", "se", "tstat", "pval", "term")
  out <- as_tibble(ct) %>%
    select(term, est, se, tstat, pval) %>%
    mutate(nobs = nobs(mod), r2_within = as.numeric(fitstat(mod, "wr2")[[1]]))
  for (nm in names(label_list)) out[[nm]] <- label_list[[nm]]
  out
}

# ==============================================================================
# DEEP DIVE 1: WHY DID z_cult FLIP IN 2008-2016 TWFE? (RAW DATA DIAGNOSTIC!)
# ==============================================================================
cat("=================================================================\n")
cat("DEEP DIVE 1: DIAGNOSING THE 2008-2016 z_cult SIGN FLIP & TRAJECTORIES\n")
cat("=================================================================\n")

ld_diag <- d %>%
  filter(Year %in% c(1999, 2007, 2016)) %>%
  select(State, CensusRegion, Year, climate_irt, mass_econ_con_est, mass_cult_con_est,
         policy_updated_economic, policy_updated_social, RPS_binding, Pol_MandateCount, UnifiedRep, Polarization) %>%
  pivot_wider(names_from = Year, values_from = -c(State, CensusRegion, Year)) %>%
  mutate(
    d_cult_99_07 = mass_cult_con_est_2007 - mass_cult_con_est_1999,
    d_cult_07_16 = mass_cult_con_est_2016 - mass_cult_con_est_2007,
    d_econ_99_07 = mass_econ_con_est_2007 - mass_econ_con_est_1999,
    d_econ_07_16 = mass_econ_con_est_2016 - mass_econ_con_est_2007,
    d_clim_99_07 = climate_irt_2007 - climate_irt_1999,
    d_clim_07_16 = climate_irt_2016 - climate_irt_2007,
    d_pe_07_16   = policy_updated_economic_2016 - policy_updated_economic_2007,
    d_ps_07_16   = policy_updated_social_2016 - policy_updated_social_2007
  )

cat("Correlations of baseline (1999/2007) levels with changes:\n")
cat(sprintf("  cor(cult_1999, d_cult_99_07) = %.3f\n", cor(ld_diag$mass_cult_con_est_1999, ld_diag$d_cult_99_07)))
cat(sprintf("  cor(cult_2007, d_cult_07_16) = %.3f\n", cor(ld_diag$mass_cult_con_est_2007, ld_diag$d_cult_07_16)))
cat(sprintf("  cor(clim_2007, d_clim_07_16) = %.3f\n", cor(ld_diag$climate_irt_2007, ld_diag$d_clim_07_16)))
cat(sprintf("  cor(cult_2007, d_clim_07_16) = %.3f\n", cor(ld_diag$mass_cult_con_est_2007, ld_diag$d_clim_07_16)))
cat(sprintf("  cor(econ_2007, d_clim_07_16) = %.3f\n", cor(ld_diag$mass_econ_con_est_2007, ld_diag$d_clim_07_16)))
cat(sprintf("  cor(d_cult_07_16, d_clim_07_16) = %.3f\n", cor(ld_diag$d_cult_07_16, ld_diag$d_clim_07_16)))
cat(sprintf("  cor(d_econ_07_16, d_clim_07_16) = %.3f\n", cor(ld_diag$d_econ_07_16, ld_diag$d_clim_07_16)))
cat(sprintf("  cor(d_cult_99_07, d_cult_07_16) = %.3f\n", cor(ld_diag$d_cult_99_07, ld_diag$d_cult_07_16)))

cat("\nStates with biggest NEGATIVE vs POSITIVE d_cult_07_16 (cultural liberalization 2007->2016):\n")
print(ld_diag %>% arrange(d_cult_07_16) %>% select(State, CensusRegion, cult07 = mass_cult_con_est_2007, d_cult_07_16, d_econ_07_16, clim07 = climate_irt_2007, d_clim_07_16) %>% slice(c(1:8, 33:40)) %>% mutate(across(where(is.numeric), ~round(.x, 2))) %>% as.data.frame(), row.names = FALSE)

cat("\nCheck Region x Year FE and State linear trends for Angle 1 (climate_irt, Pol_MandateCount, RPS_binding, EERS_target):\n")
for (y in c("climate_irt", "Pol_MandateCount", "Pol_IncentiveEffCount", "RPS_binding", "EERS_target")) {
  sub <- d99 %>% filter(!is.na(.data[[y]]))
  m_base <- feols(as.formula(paste0(y, " ~ z_econ + z_cult | State + Year")), data = sub, vcov = ~State)
  m_reg  <- feols(as.formula(paste0(y, " ~ z_econ + z_cult | State + CensusRegion^Year")), data = sub, vcov = ~State)
  m_trnd <- feols(as.formula(paste0(y, " ~ z_econ + z_cult | State[Year_num] + Year")), data = sub, vcov = ~State)
  cat(sprintf("\nDV: %-22s | Base: ec=%6.3f(p=%.3f) cu=%6.3f(p=%.3f) | RegxYr: ec=%6.3f(p=%.3f) cu=%6.3f(p=%.3f) | StTrend: ec=%6.3f(p=%.3f) cu=%6.3f(p=%.3f)\n",
              y,
              coef(m_base)["z_econ"], pvalue(m_base)["z_econ"], coef(m_base)["z_cult"], pvalue(m_base)["z_cult"],
              coef(m_reg)["z_econ"], pvalue(m_reg)["z_econ"], coef(m_reg)["z_cult"], pvalue(m_reg)["z_cult"],
              coef(m_trnd)["z_econ"], pvalue(m_trnd)["z_econ"], coef(m_trnd)["z_cult"], pvalue(m_trnd)["z_cult"]))
}

# Individual policy breakdown (all 16 consistently observed policies!)
cat("\n--- Individual Policy Breakdown (TWFE: y ~ z_econ + z_cult | State + Year) ---\n")
ind_pols <- c(
  "w4_environment_state_rps_21", "environment_ghg_cap_21", "environment_ca_car_emissions_standards_21",
  "ghg_standards_21", "w_ghg_targets_21", "fgd_21", "w_mgpo_21",
  "w_ee_21", "w4_electric_decoupling_21", "w4_gas_decoupling_21", "public_building_standards",
  "w_complete_streets_21", "pace_21", "w_environment_solar_taxcredit_21", "netmeter_yearadopted_21",
  "environment_publicbenefit_funds_21", "climate_action_plan_21", "w_environment_state_nepas_21"
)
ind_res <- map_dfr(ind_pols, function(p) {
  sub <- d99 %>% filter(!is.na(.data[[p]])) %>% mutate(y_bin = as.integer(.data[[p]] > 0))
  if (sd(sub$y_bin) == 0) return(NULL)
  m <- feols(y_bin ~ z_econ + z_cult | State + Year, data = sub, vcov = ~State)
  tibble(
    policy = p, n = nobs(m), mean_adopt = round(mean(sub$y_bin), 2),
    b_econ = round(coef(m)["z_econ"], 3), p_econ = round(pvalue(m)["z_econ"], 4),
    b_cult = round(coef(m)["z_cult"], 3), p_cult = round(pvalue(m)["z_cult"], 4)
  )
})
write_csv(ind_res, file.path(out_dir, "hunt2_deepdive_individual_policies.csv"))
print(as.data.frame(ind_res), row.names = FALSE)

# ==============================================================================
# DEEP DIVE 2: STRESS-TESTING POLARIZATION x MASS OPINION AMPLIFICATION!
# ==============================================================================
cat("\n=================================================================\n")
cat("DEEP DIVE 2: POLARIZATION x MASS OPINION AMPLIFICATION STRESS TESTS\n")
cat("=================================================================\n")

pol_stress <- map_dfr(c("z_clim", "z_mand", "z_rps", "z_inc", "z_pol_econ", "z_pol_soc"), function(y) {
  sub <- d99 %>% filter(!is.na(.data[[y]]), !is.na(z_polar))
  # M1: Baseline TWFE
  m1 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * z_polar | State + Year")), data = sub, vcov = ~State)
  # M2: Control for (z_econ + z_cult) * Year_c (CRITICAL: rule out secular time trend proxy!)
  m2 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * z_polar + (z_econ + z_cult) * Year_c | State + Year")), data = sub, vcov = ~State)
  # M3: Control for FULL year-specific slopes i(Year, z_econ) + i(Year, z_cult)!!
  m3 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year")), data = sub, vcov = ~State)
  # M4: Two-way clustered SEs on M3
  m4 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year")), data = sub, vcov = ~State + Year)
  # M5: Decompose Between vs Within Polarization (with full year-specific opinion slopes!)
  m5 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * (z_polar_between + z_polar_within) + i(Year, z_econ) + i(Year, z_cult) | State + Year")), data = sub, vcov = ~State)
  # M6: Region x Year FE + full year-specific slopes
  m6 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + CensusRegion^Year")), data = sub, vcov = ~State)
  # M7: State linear trends + (z_econ+z_cult)*Year_c
  m7 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * z_polar + (z_econ + z_cult) * Year_c | State[Year_num] + Year")), data = sub, vcov = ~State)
  # M8: Lagged Polarization (t-1) + full year-specific slopes
  m8 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * z_polar_l1 + i(Year, z_econ) + i(Year, z_cult) | State + Year")), data = sub, vcov = ~State)
  # M9: Asymmetric Dems vs Reps polarization (with full year-specific slopes)
  m9 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * (z_dems + z_reps) + i(Year, z_econ) + i(Year, z_cult) | State + Year")), data = sub, vcov = ~State)
  
  bind_rows(
    extract_feols(m1, list(dv = y, spec = "M1_Base")),
    extract_feols(m2, list(dv = y, spec = "M2_PlusYearSlope")),
    extract_feols(m3, list(dv = y, spec = "M3_PlusYearFE_Slopes")),
    extract_feols(m4, list(dv = y, spec = "M4_M3_TwoWayClust")),
    extract_feols(m5, list(dv = y, spec = "M5_BetweenVsWithinPol")),
    extract_feols(m6, list(dv = y, spec = "M6_RegxYr_PlusYrSlopes")),
    extract_feols(m7, list(dv = y, spec = "M7_StateTrends")),
    extract_feols(m8, list(dv = y, spec = "M8_Lag1Polar")),
    extract_feols(m9, list(dv = y, spec = "M9_DemsVsReps"))
  )
})
write_csv(pol_stress, file.path(out_dir, "hunt2_deepdive_polarization_stress.csv"))

cat("\n--- Polarization Interaction Terms Across Stress Specs (All DVs Standardized!) ---\n")
pol_stress %>%
  filter(grepl(":", term), !grepl("^Year::", term)) %>%
  select(dv, spec, term, est, se, pval) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>%
  print(n = 150)

# Binned marginal effect check (Interflex-style linearity check across Polarization terciles!)
cat("\n--- Binned Marginal Effect Check: Opinion Slopes by Polarization Tercile (with Year-specific slopes!) ---\n")
d99_bin <- d99 %>% filter(!is.na(Polarization)) %>% mutate(pol_terc = factor(ntile(Polarization, 3), labels = c("LowPol", "MidPol", "HighPol")))
for (y in c("z_clim", "z_mand", "z_rps", "z_pol_soc", "z_pol_econ")) {
  m_b <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * pol_terc + i(Year, z_econ) + i(Year, z_cult) | State + Year")), data = d99_bin, vcov = ~State)
  cat(sprintf("\nDV: %s (ref = LowPol)\n", y))
  ct <- coeftable(m_b)
  print(round(ct[!grepl("^Year::", rownames(ct)), ], 4))
}

# ==============================================================================
# DEEP DIVE 3: STRESS-TESTING ASYMMETRIC PARTISAN RESPONSIVENESS (z_cult * UnifiedRep)
# ==============================================================================
cat("\n=================================================================\n")
cat("DEEP DIVE 3: ASYMMETRIC PARTISAN RESPONSIVENESS (UnifiedRep) STRESS TESTS\n")
cat("=================================================================\n")

rep_stress <- map_dfr(c("z_clim", "z_mand", "z_rps", "EERS_target", "z_pol_econ", "z_pol_soc"), function(y) {
  sub <- d99 %>% filter(!is.na(.data[[y]]), !is.na(UnifiedRep))
  m1 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * (UnifiedRep + SplitLegislature) | State + Year")), data = sub, vcov = ~State)
  m2 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * (UnifiedRep + SplitLegislature) + i(Year, z_econ) + i(Year, z_cult) | State + Year")), data = sub, vcov = ~State)
  m3 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * (UnifiedRep + SplitLegislature) + (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year")), data = sub, vcov = ~State)
  m4 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * (UnifiedRep_lag1 + SplitLegislature_lag1) + i(Year, z_econ) + i(Year, z_cult) | State + Year")), data = sub, vcov = ~State)
  m5 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * (UnifiedRep + SplitLegislature) + i(Year, z_econ) + i(Year, z_cult) | State + CensusRegion^Year")), data = sub, vcov = ~State)
  bind_rows(
    extract_feols(m1, list(dv = y, spec = "R1_Base")),
    extract_feols(m2, list(dv = y, spec = "R2_PlusYearSlopes")),
    extract_feols(m3, list(dv = y, spec = "R3_PlusPolarInt_YearSlopes")),
    extract_feols(m4, list(dv = y, spec = "R4_Lag1Control_YearSlopes")),
    extract_feols(m5, list(dv = y, spec = "R5_RegxYr_YearSlopes"))
  )
})
write_csv(rep_stress, file.path(out_dir, "hunt2_deepdive_partisan_asymmetry_stress.csv"))

rep_stress %>%
  filter(!grepl("^Year::", term)) %>%
  select(dv, spec, term, est, se, pval) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>%
  print(n = 150)

# Check floor effect: restrict to states that EVER had Pol_MandateCount >= 1 or > median climate_irt
cat("\n--- Floor-Effect Check: Drop Always-Zero-Mandate States (N states with max mandate >= 1) ---\n")
ever_mand_states <- d99 %>% group_by(State) %>% summarise(mx = max(Pol_MandateCount), .groups="drop") %>% filter(mx >= 1) %>% pull(State)
cat("States with >=1 mandate ever:", length(ever_mand_states), "\n")
m_fl1 <- feols(z_mand ~ (z_econ + z_cult) * (UnifiedRep + SplitLegislature) + i(Year, z_econ) + i(Year, z_cult) | State + Year,
               data = d99 %>% filter(State %in% ever_mand_states, !is.na(UnifiedRep)), vcov = ~State)
ct <- coeftable(m_fl1)
print(round(ct[!grepl("^Year::", rownames(ct)), ], 4))

# ==============================================================================
# DEEP DIVE 4: ELITE REPRESENTATION GAP WITH LAGS + SUBPERIODS
# ==============================================================================
cat("\n=================================================================\n")
cat("DEEP DIVE 4: ELITE GAP WITH LAGS (t-1, t-2) & EARLY vs LATE\n")
cat("=================================================================\n")
eg1 <- feols(climate_irt ~ z_ideo_l1 + z_polar_l1 + z_econ_l1 + z_cult_l1 + z_pol_econ + z_pol_soc | State + Year, data = d99, vcov = ~State)
eg2 <- feols(climate_irt ~ z_ideo_l2 + z_polar_l1 + z_econ_l1 + z_cult_l1 + z_pol_econ + z_pol_soc | State + Year, data = d99, vcov = ~State)
eg3 <- feols(climate_irt ~ UnifiedRep_lag1 + SplitLegislature_lag1 + z_econ_l1 + z_cult_l1 + z_pol_econ + z_pol_soc | State + Year, data = d99, vcov = ~State)
eg4 <- feols(climate_irt ~ z_ideo * Post2008 + z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year, data = d99, vcov = ~State)
eg5 <- feols(d_climate_irt ~ d_Ideology + z_ideo_l1 + z_econ_l1 + z_cult_l1 + climate_irt_lag1 | State + Year, data = d99, vcov = ~State)
print(etable(eg1, eg2, eg3, eg4, eg5, se.below = FALSE, digits = 3))

# ==============================================================================
# DEEP DIVE 5: SYMBOLIC vs MATERIAL DECOUPLING (OUTLIERS, LAGS, LONG DIFFS!)
# ==============================================================================
cat("\n=================================================================\n")
cat("DEEP DIVE 5: SYMBOLIC vs MATERIAL DECOUPLING (OUTLIERS, LAGS, LONG DIFFS)\n")
cat("=================================================================\n")

# 5A: Check outlier states in EmissionsPerCapita_tCO2 (WY, ND, AK, WV, LA)
cat("--- 5A. Raw EmissionsPerCapita vs Drop Top-4 Energy Extractors (WY, ND, AK, WV) ---\n")
m_epc_all  <- feols(EmissionsPerCapita_tCO2 ~ z_econ + z_cult | State + Year, data = d99, vcov = ~State)
m_epc_no4  <- feols(EmissionsPerCapita_tCO2 ~ z_econ + z_cult | State + Year, data = d99 %>% filter(!State %in% c("WY", "ND", "AK", "WV")), vcov = ~State)
m_lepc_all <- feols(log_epc ~ z_econ + z_cult | State + Year, data = d99, vcov = ~State)
m_lepc_no4 <- feols(log_epc ~ z_econ + z_cult | State + Year, data = d99 %>% filter(!State %in% c("WY", "ND", "AK", "WV")), vcov = ~State)
m_ci_all   <- feols(CarbonIntensity_kg_per_MMBtu ~ z_econ + z_cult | State + Year, data = d99, vcov = ~State)
m_ci_no4   <- feols(CarbonIntensity_kg_per_MMBtu ~ z_econ + z_cult | State + Year, data = d99 %>% filter(!State %in% c("WY", "ND", "AK", "WV")), vcov = ~State)
print(etable(m_epc_all, m_epc_no4, m_lepc_all, m_lepc_no4, m_ci_all, m_ci_no4, se.below = FALSE, digits = 3))

# 5B: Standardized apples-to-apples comparison: Policy outcomes vs Material outcomes in TWFE & 17-Year Long Difference (1999->2016)!
cat("\n--- 5B. APPLES-TO-APPLES STANDARDIZED TWFE & 17-YEAR LONG DIFF (1999->2016): POLICY vs MATERIAL ---\n")
d_std <- d99 %>%
  mutate(
    std_clim = as.numeric(scale(climate_irt)),
    std_mand = as.numeric(scale(Pol_MandateCount)),
    std_rps  = as.numeric(scale(RPS_binding)),
    std_eers = as.numeric(scale(EERS_target)),
    std_log_epc   = as.numeric(scale(log_epc)),
    std_log_elec  = as.numeric(scale(log_elec_pc)),
    std_log_nonelec = as.numeric(scale(log_nonelec_pc)),
    std_ci        = as.numeric(scale(CarbonIntensity_kg_per_MMBtu)),
    std_elec_ci   = as.numeric(scale(Elec_CarbonIntensity_t_per_MWh)),
    std_ei        = as.numeric(scale(EnergyIntensity_kBtu_per_2012USD)),
    std_coal      = as.numeric(scale(Gen_Coal_Share)),
    std_windsolar = as.numeric(scale(Gen_WindSolar_Share))
  )

comp_vars <- c("std_clim", "std_mand", "std_rps", "std_eers",
               "std_log_epc", "std_log_elec", "std_log_nonelec",
               "std_ci", "std_elec_ci", "std_ei", "std_coal", "std_windsolar")

# TWFE (contemporaneous and 3-yr lag and 5-yr lag)
twfe_comp <- map_dfr(comp_vars, function(v) {
  sub <- d_std %>% filter(!is.na(.data[[v]]))
  m0 <- feols(as.formula(paste0(v, " ~ z_econ + z_cult | State + Year")), data = sub, vcov = ~State)
  m3 <- feols(as.formula(paste0(v, " ~ z_econ_l3 + z_cult_l3 | State + Year")), data = sub, vcov = ~State)
  m5 <- feols(as.formula(paste0(v, " ~ z_econ_l5 + z_cult_l5 | State + Year")), data = sub, vcov = ~State)
  tibble(
    outcome = v,
    twfe_t0_econ = coef(m0)["z_econ"], twfe_t0_econ_p = pvalue(m0)["z_econ"],
    twfe_t0_cult = coef(m0)["z_cult"], twfe_t0_cult_p = pvalue(m0)["z_cult"],
    twfe_t3_econ = coef(m3)["z_econ_l3"], twfe_t3_econ_p = pvalue(m3)["z_econ_l3"],
    twfe_t3_cult = coef(m3)["z_cult_l3"], twfe_t3_cult_p = pvalue(m3)["z_cult_l3"],
    twfe_t5_econ = coef(m5)["z_econ_l5"], twfe_t5_econ_p = pvalue(m5)["z_econ_l5"],
    twfe_t5_cult = coef(m5)["z_cult_l5"], twfe_t5_cult_p = pvalue(m5)["z_cult_l5"]
  )
})
write_csv(twfe_comp, file.path(out_dir, "hunt2_deepdive_symbolic_vs_material_twfe.csv"))
print(twfe_comp %>% mutate(across(where(is.numeric), ~round(.x, 3))) %>% as.data.frame(), row.names = FALSE)

# 17-Year Long Difference (1999 -> 2016)
ld17 <- d_std %>%
  filter(Year %in% c(1999, 2016)) %>%
  select(State, Year, z_econ, z_cult, all_of(comp_vars)) %>%
  pivot_wider(names_from = Year, values_from = -c(State, Year))

ld17_res <- map_dfr(comp_vars, function(v) {
  y0 <- ld17[[paste0(v, "_1999")]]
  y1 <- ld17[[paste0(v, "_2016")]]
  if (all(is.na(y0)) || all(is.na(y1))) return(NULL)
  tmp <- tibble(
    dy = y1 - y0,
    decon = ld17$z_econ_2016 - ld17$z_econ_1999,
    dcult = ld17$z_cult_2016 - ld17$z_cult_1999,
    dclim = ld17$std_clim_2016 - ld17$std_clim_1999,
    base_econ = ld17$z_econ_1999,
    base_cult = ld17$z_cult_1999
  )
  m_chg  <- feols(dy ~ decon + dcult, data = tmp, vcov = "HC1")
  m_base <- feols(dy ~ base_econ + base_cult, data = tmp, vcov = "HC1")
  m_clim <- feols(dy ~ dclim, data = tmp, vcov = "HC1")
  tibble(
    outcome = v,
    ld_decon = coef(m_chg)["decon"], ld_decon_p = pvalue(m_chg)["decon"],
    ld_dcult = coef(m_chg)["dcult"], ld_dcult_p = pvalue(m_chg)["dcult"],
    base99_econ = coef(m_base)["base_econ"], base99_econ_p = pvalue(m_base)["base_econ"],
    base99_cult = coef(m_base)["base_cult"], base99_cult_p = pvalue(m_base)["base_cult"],
    ld_dclim = coef(m_clim)["dclim"], ld_dclim_p = pvalue(m_clim)["dclim"]
  )
})
write_csv(ld17_res, file.path(out_dir, "hunt2_deepdive_symbolic_vs_material_ld17.csv"))
cat("\n--- 17-Year Long Difference (1999->2016): Change on Change, Change on 1999 Baseline Opinion, & Change on d_climate_irt ---\n")
print(ld17_res %>% mutate(across(where(is.numeric), ~round(.x, 3))) %>% as.data.frame(), row.names = FALSE)

cat("\n=== DEEP DIVE COMPLETE ===\n")
