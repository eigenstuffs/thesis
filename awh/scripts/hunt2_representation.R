#!/usr/bin/env Rscript
# AWH Hunter 2 (Opinion & Representation Hunter)
# STRICT DISCOVERY-ONLY ANALYSIS (in_discovery == TRUE; 40 states, 1998-2016)
# Exploits Caughey & Warshaw (2021) dynamic mass opinion & policy conservatism,
# Shor & McCarty (2023) legislative ideology/polarization, and Bergquist & Warshaw (2023) climate policy & outcomes.

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 140)

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/outputs"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

df <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel.rds")
d <- df %>% filter(in_discovery == TRUE)

# Hard holdout assertions
stopifnot(
  nrow(d) == 760,
  length(unique(d$State)) == 40,
  all(d$Year <= 2016),
  all(d$Year >= 1998),
  all(!d$holdout_state),
  all(!d$holdout_wave)
)

# Standardize key variables on the discovery panel (1998-2016) for cross-variable comparability.
# Also compute TWFE-within-SD standardized versions so we can compare both total-SD and within-SD effects!
# NOTE ON SIGNS (verified on raw discovery data):
#   mass_econ_con_est:       + = MORE CONSERVATIVE
#   mass_cult_con_est:       + = MORE CONSERVATIVE
#   policy_updated_economic: + = MORE CONSERVATIVE (C&W policy conservatism)
#   policy_updated_social:   + = MORE CONSERVATIVE (C&W policy conservatism)
#   climate_irt:             + = MORE LIBERAL / PRO-CLIMATE (B&W climate policy liberalism)
#   Ideology, Dems, Reps:    + = MORE CONSERVATIVE (Shor-McCarty)

d <- d %>%
  mutate(
    z_econ      = as.numeric(scale(mass_econ_con_est)),
    z_cult      = as.numeric(scale(mass_cult_con_est)),
    z_econ_l1   = as.numeric(scale(mass_econ_con_lag1)),
    z_cult_l1   = as.numeric(scale(mass_cult_con_lag1)),
    z_pol_econ  = as.numeric(scale(policy_updated_economic)),
    z_pol_soc   = as.numeric(scale(policy_updated_social)),
    z_pol_all   = as.numeric(scale(policy_updated)),
    z_clim      = as.numeric(scale(climate_irt)),
    z_ideo      = as.numeric(scale(Ideology)),
    z_ideo_l1   = as.numeric(scale(Ideology_lag1)),
    z_polar     = as.numeric(scale(Polarization)),
    z_polar_l1  = as.numeric(scale(Polarization_lag1)),
    z_dems      = as.numeric(scale(Dems)),
    z_reps      = as.numeric(scale(Reps)),
    z_maj       = as.numeric(scale(MajorityMed)),
    z_min       = as.numeric(scale(MinorityMed)),
    z_chgap     = as.numeric(scale(ChamberGap)),
    z_demsd     = as.numeric(scale(DemSD)),
    z_repsd     = as.numeric(scale(RepSD)),
    Year_c      = (Year - 2007.5) / 10, # per decade centered at midpoint
    Post2008    = as.integer(Year >= 2008),
    log_epc     = log(EmissionsPerCapita_tCO2),
    log_elec_pc = log(pmax(Elec_CO2_pc, 0.01)),
    log_nonelec_pc = log(pmax(NonElec_CO2_pc, 0.01)),
    log_ci      = log(CarbonIntensity_kg_per_MMBtu),
    log_ei      = log(EnergyIntensity_kBtu_per_2012USD),
    log_rgdp    = log(RealGDPPerCapita_2012USD)
  )

# Compute TWFE residual SDs so we can also report effects per 1 within-TWFE SD!
twfe_sd <- function(x_name, data) {
  sub <- data %>% filter(!is.na(.data[[x_name]]))
  sd(resid(feols(as.formula(paste0(x_name, " ~ 1 | State + Year")), data = sub)))
}
sd_w_econ <- twfe_sd("mass_econ_con_est", d)
sd_w_cult <- twfe_sd("mass_cult_con_est", d)
d <- d %>%
  mutate(
    w_econ = mass_econ_con_est / sd_w_econ,
    w_cult = mass_cult_con_est / sd_w_cult
  )

d99 <- d %>% filter(Year >= 1999)

# Helper to extract coefficient stats cleanly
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
# PART 0: SAVE DESCRIPTIVES & VARIANCE DECOMPOSITION
# ==============================================================================
cat("=== PART 0: VARIANCE DECOMPOSITION & DESCRIPTIVES ===\n")
vars_desc <- c(
  "mass_econ_con_est", "mass_cult_con_est", "policy_updated", "policy_updated_economic", "policy_updated_social",
  "climate_irt", "Pol_MandateCount", "Pol_IncentiveEffCount", "RPS_binding", "EERS_target", "GasTax", "ACEEE_Score",
  "Ideology", "Polarization", "Dems", "Reps", "MajorityMed", "MinorityMed", "ChamberGap", "DemSD", "RepSD",
  "EmissionsPerCapita_tCO2", "Elec_CO2_pc", "NonElec_CO2_pc", "CarbonIntensity_kg_per_MMBtu",
  "EnergyIntensity_kBtu_per_2012USD", "Gen_Coal_Share", "Gen_WindSolar_Share"
)
desc_tbl <- map_dfr(vars_desc, function(v) {
  sub <- d %>% filter(!is.na(.data[[v]]))
  x <- sub[[v]]
  st_m <- sub %>% group_by(State) %>% summarise(m = mean(.data[[v]]), .groups = "drop") %>% pull(m)
  w_st <- sub %>% group_by(State) %>% mutate(w = .data[[v]] - mean(.data[[v]])) %>% pull(w)
  tw_r <- resid(feols(as.formula(paste0(v, " ~ 1 | State + Year")), data = sub))
  se_col <- paste0(sub("_est$", "", v), "_se")
  mean_se <- if (se_col %in% names(sub)) mean(sub[[se_col]], na.rm = TRUE) else NA_real_
  tibble(
    var = v, n = nrow(sub), mean = mean(x), sd_total = sd(x),
    sd_between = sd(st_m), sd_within_st = sd(w_st), sd_twfe_resid = sd(tw_r),
    pct_twfe_var = 100 * var(tw_r) / var(x), mean_measurement_se = mean_se
  )
})
write_csv(desc_tbl, file.path(out_dir, "hunt2_descriptives_variance.csv"))

# ==============================================================================
# ANGLE 1: CULTURE-WAR CAPTURE OF CLIMATE POLICY (ECONOMIC vs CULTURAL OPINION)
# ==============================================================================
cat("\n=== ANGLE 1: CULTURE-WAR CAPTURE (ECONOMIC vs CULTURAL MASS OPINION) ===\n")

dvs_a1 <- c("climate_irt", "RPS_binding", "EERS_target", "GasTax",
            "Pol_MandateCount", "Pol_IncentiveEffCount", "ACEEE_Score",
            "policy_updated_economic", "policy_updated_social")

a1_main <- map_dfr(dvs_a1, function(y) {
  sub <- d %>% filter(!is.na(.data[[y]]))
  m_cs    <- feols(as.formula(paste0(y, " ~ z_econ + z_cult | Year")), data = sub, vcov = ~State)
  m_fe    <- feols(as.formula(paste0(y, " ~ z_econ + z_cult | State + Year")), data = sub, vcov = ~State)
  m_fe2   <- feols(as.formula(paste0(y, " ~ z_econ + z_cult | State + Year")), data = sub, vcov = ~State + Year)
  m_few   <- feols(as.formula(paste0(y, " ~ w_econ + w_cult | State + Year")), data = sub, vcov = ~State)
  m_lag   <- feols(as.formula(paste0(y, " ~ z_econ_l1 + z_cult_l1 | State + Year")), data = sub, vcov = ~State)
  m_ctrl  <- feols(as.formula(paste0(y, " ~ z_econ + z_cult + log_rgdp + GDP_MiningOilGas_Share + UtilityDereg | State + Year")), data = sub, vcov = ~State)
  bind_rows(
    extract_feols(m_cs,   list(dv = y, spec = "YearFE_z")),
    extract_feols(m_fe,   list(dv = y, spec = "TWFE_z_StateClust")),
    extract_feols(m_fe2,  list(dv = y, spec = "TWFE_z_TwoWayClust")),
    extract_feols(m_few,  list(dv = y, spec = "TWFE_withinSD_StateClust")),
    extract_feols(m_lag,  list(dv = y, spec = "TWFE_lag1_StateClust")),
    extract_feols(m_ctrl, list(dv = y, spec = "TWFE_z_EconControls"))
  )
})
write_csv(a1_main, file.path(out_dir, "hunt2_angle1_econ_vs_cult_main.csv"))

cat("\n--- 1A. Key summary (TWFE_z_StateClust & TWFE_withinSD_StateClust) ---\n")
a1_main %>%
  filter(spec %in% c("YearFE_z", "TWFE_z_StateClust", "TWFE_z_TwoWayClust", "TWFE_withinSD_StateClust", "TWFE_lag1_StateClust"),
         term %in% c("z_econ", "z_cult", "w_econ", "w_cult", "z_econ_l1", "z_cult_l1")) %>%
  select(dv, spec, term, est, se, pval, nobs) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>%
  print(n = 120)

# 1B: Dynamic migration over time (1999-2007 vs 2008-2016 AND continuous Year interaction AND year-by-year partial slopes!)
dvs_dyn <- c("climate_irt", "policy_updated_economic", "policy_updated_social",
             "RPS_binding", "EERS_target", "Pol_MandateCount", "Pol_IncentiveEffCount", "Ideology")

a1_dyn <- map_dfr(dvs_dyn, function(y) {
  sub <- d99 %>% filter(!is.na(.data[[y]]))
  m_cs_yr   <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * Year_c | Year")), data = sub, vcov = ~State)
  m_fe_yr   <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * Year_c | State + Year")), data = sub, vcov = ~State)
  m_fe_yr2  <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * Year_c | State + Year")), data = sub, vcov = ~State + Year)
  m_fe_post <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * Post2008 | State + Year")), data = sub, vcov = ~State)
  m_early   <- feols(as.formula(paste0(y, " ~ z_econ + z_cult | State + Year")), data = sub %>% filter(Year <= 2007), vcov = ~State)
  m_late    <- feols(as.formula(paste0(y, " ~ z_econ + z_cult | State + Year")), data = sub %>% filter(Year >= 2008), vcov = ~State)
  m_cs_early <- feols(as.formula(paste0(y, " ~ z_econ + z_cult | Year")), data = sub %>% filter(Year <= 2007), vcov = ~State)
  m_cs_late  <- feols(as.formula(paste0(y, " ~ z_econ + z_cult | Year")), data = sub %>% filter(Year >= 2008), vcov = ~State)
  bind_rows(
    extract_feols(m_cs_yr,   list(dv = y, spec = "YearFE_x_Year")),
    extract_feols(m_fe_yr,   list(dv = y, spec = "TWFE_x_Year_StateClust")),
    extract_feols(m_fe_yr2,  list(dv = y, spec = "TWFE_x_Year_TwoWayClust")),
    extract_feols(m_fe_post, list(dv = y, spec = "TWFE_x_Post2008")),
    extract_feols(m_early,   list(dv = y, spec = "TWFE_Early_1999_2007")),
    extract_feols(m_late,    list(dv = y, spec = "TWFE_Late_2008_2016")),
    extract_feols(m_cs_early, list(dv = y, spec = "YearFE_Early_1999_2007")),
    extract_feols(m_cs_late,  list(dv = y, spec = "YearFE_Late_2008_2016"))
  )
})
write_csv(a1_dyn, file.path(out_dir, "hunt2_angle1_dynamic_migration.csv"))

cat("\n--- 1B. Dynamic Migration Summary ---\n")
a1_dyn %>%
  filter(spec %in% c("YearFE_x_Year", "TWFE_x_Year_StateClust", "TWFE_x_Post2008", "TWFE_Early_1999_2007", "TWFE_Late_2008_2016")) %>%
  select(dv, spec, term, est, se, pval) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>%
  print(n = 150)

# 1C: Year-by-year cross-sectional partial slopes (comparing climate_irt vs policy_updated_economic vs policy_updated_social)
a1_by_year <- map_dfr(1999:2016, function(yr) {
  sub <- d99 %>% filter(Year == yr)
  map_dfr(c("z_clim", "z_pol_econ", "z_pol_soc"), function(y) {
    # Note: flip sign of z_pol_econ & z_pol_soc? Keep raw signs and note clearly!
    m <- lm(as.formula(paste0(y, " ~ z_econ + z_cult")), data = sub)
    s <- summary(m)$coefficients
    tibble(
      Year = yr, dv = y,
      b_econ = s["z_econ", 1], se_econ = s["z_econ", 2], p_econ = s["z_econ", 4],
      b_cult = s["z_cult", 1], se_cult = s["z_cult", 2], p_cult = s["z_cult", 4],
      r2 = summary(m)$r.squared
    )
  })
})
write_csv(a1_by_year, file.path(out_dir, "hunt2_angle1_yearly_partial_slopes.csv"))

cat("\n--- 1C. Year-by-year Cross-Sectional Partial Slopes for z_clim ---\n")
a1_by_year %>% filter(dv == "z_clim") %>% mutate(across(b_econ:r2, ~round(.x, 3))) %>% print(n = 20)

# 1D: Long differences (1999->2016, 1999->2007, 2007->2016)
a1_ld <- map_dfr(list(c(1999, 2016), c(1999, 2007), c(2007, 2016)), function(pr) {
  t0 <- pr[1]; t1 <- pr[2]
  ld <- d %>% filter(Year %in% c(t0, t1)) %>%
    select(State, Year, climate_irt, policy_updated_economic, policy_updated_social,
           mass_econ_con_est, mass_cult_con_est, Ideology, Polarization, RPS_binding, Pol_MandateCount, Pol_IncentiveEffCount) %>%
    pivot_wider(names_from = Year, values_from = -c(State, Year)) %>%
    mutate(
      d_clim = .data[[paste0("climate_irt_", t1)]] - .data[[paste0("climate_irt_", t0)]],
      d_pe   = .data[[paste0("policy_updated_economic_", t1)]] - .data[[paste0("policy_updated_economic_", t0)]],
      d_ps   = .data[[paste0("policy_updated_social_", t1)]] - .data[[paste0("policy_updated_social_", t0)]],
      d_econ = (.data[[paste0("mass_econ_con_est_", t1)]] - .data[[paste0("mass_econ_con_est_", t0)]]) / sd(d$mass_econ_con_est),
      d_cult = (.data[[paste0("mass_cult_con_est_", t1)]] - .data[[paste0("mass_cult_con_est_", t0)]]) / sd(d$mass_cult_con_est),
      d_ideo = (.data[[paste0("Ideology_", t1)]] - .data[[paste0("Ideology_", t0)]]) / sd(d$Ideology, na.rm = TRUE),
      d_rps  = .data[[paste0("RPS_binding_", t1)]] - .data[[paste0("RPS_binding_", t0)]]
    )
  map_dfr(c("d_clim", "d_pe", "d_ps", "d_rps"), function(y) {
    m <- feols(as.formula(paste0(y, " ~ d_econ + d_cult")), data = ld, vcov = "HC1")
    extract_feols(m, list(window = paste0(t0, "_", t1), dv = y))
  })
})
write_csv(a1_ld, file.path(out_dir, "hunt2_angle1_long_differences.csv"))
cat("\n--- 1D. Long Differences (HC1 SEs) ---\n")
a1_ld %>% filter(term != "(Intercept)") %>% select(window, dv, term, est, se, pval, nobs) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>% print(n = 40)

# ==============================================================================
# ANGLE 2: DEMOCRATIC RESPONSIVENESS, POLARIZATION, ELITE GAP & CLIMATE EXCESS
# ==============================================================================
cat("\n=== ANGLE 2: RESPONSIVENESS, POLARIZATION, ELITE GAP & CLIMATE EXCESS ===\n")

# 2A: Mass opinion x Polarization
dvs_a2 <- c("climate_irt", "RPS_binding", "EERS_target", "Pol_MandateCount", "Pol_IncentiveEffCount",
            "policy_updated_economic", "policy_updated_social")

a2_pol <- map_dfr(dvs_a2, function(y) {
  sub <- d99 %>% filter(!is.na(.data[[y]]), !is.na(z_polar))
  m1 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * z_polar | State + Year")), data = sub, vcov = ~State)
  m2 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * z_polar | State + Year")), data = sub, vcov = ~State + Year)
  m3 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * Base_Polarization | State + Year")), data = sub, vcov = ~State)
  bind_rows(
    extract_feols(m1, list(dv = y, spec = "TWFE_x_Polar_StateClust")),
    extract_feols(m2, list(dv = y, spec = "TWFE_x_Polar_TwoWayClust")),
    extract_feols(m3, list(dv = y, spec = "TWFE_x_BasePolar_StateClust"))
  )
})
write_csv(a2_pol, file.path(out_dir, "hunt2_angle2_polarization_interactions.csv"))

cat("\n--- 2A. Mass Opinion x Polarization Interactions ---\n")
a2_pol %>%
  filter(spec %in% c("TWFE_x_Polar_StateClust", "TWFE_x_Polar_TwoWayClust")) %>%
  select(dv, spec, term, est, se, pval) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>%
  print(n = 100)

# 2B: Mass opinion x Legislative Control (UnifiedRep / SplitLegislature, ref = UnifiedDem)
a2_ctrl <- map_dfr(c("climate_irt", "RPS_binding", "EERS_target", "Pol_MandateCount", "Pol_IncentiveEffCount",
                     "policy_updated_economic", "policy_updated_social"), function(y) {
  sub <- d99 %>% filter(!is.na(.data[[y]]), !is.na(UnifiedRep))
  m1 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * (UnifiedRep + SplitLegislature) | State + Year")), data = sub, vcov = ~State)
  m2 <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * (UnifiedRep + SplitLegislature) | State + Year")), data = sub, vcov = ~State + Year)
  bind_rows(
    extract_feols(m1, list(dv = y, spec = "TWFE_x_LegControl_StateClust")),
    extract_feols(m2, list(dv = y, spec = "TWFE_x_LegControl_TwoWayClust"))
  )
})
write_csv(a2_ctrl, file.path(out_dir, "hunt2_angle2_legcontrol_interactions.csv"))

cat("\n--- 2B. Mass Opinion x LegControl (ref = UnifiedDem) ---\n")
a2_ctrl %>%
  filter(spec == "TWFE_x_LegControl_StateClust") %>%
  select(dv, term, est, se, pval) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>%
  print(n = 100)

# 2C: Elite Representation Gap (Ideology / Party Control / Polarization / Dems / Reps ABOVE mass opinion + general policy conservatism!)
sub_gap <- d99 %>% filter(!is.na(climate_irt), !is.na(Ideology))
g1 <- feols(climate_irt ~ z_ideo + z_polar | State + Year, data = sub_gap, vcov = ~State)
g2 <- feols(climate_irt ~ z_ideo + z_polar + z_econ + z_cult | State + Year, data = sub_gap, vcov = ~State)
g3 <- feols(climate_irt ~ z_ideo + z_polar + z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year, data = sub_gap, vcov = ~State)
g3_2w <- feols(climate_irt ~ z_ideo + z_polar + z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year, data = sub_gap, vcov = ~State + Year)
g4 <- feols(climate_irt ~ UnifiedRep + SplitLegislature + z_polar + z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year,
            data = sub_gap %>% filter(!is.na(UnifiedRep)), vcov = ~State)
g5 <- feols(climate_irt ~ z_dems + z_reps + UnifiedRep + SplitLegislature + z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year,
            data = sub_gap %>% filter(!is.na(UnifiedRep)), vcov = ~State)
# Also test on RPS_binding, EERS_target, Pol_MandateCount, Pol_IncentiveEffCount!
g_rps  <- feols(RPS_binding ~ z_ideo + z_polar + z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year, data = sub_gap, vcov = ~State)
g_eers <- feols(EERS_target ~ z_ideo + z_polar + z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year, data = sub_gap, vcov = ~State)
g_mand <- feols(Pol_MandateCount ~ z_ideo + z_polar + z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year, data = sub_gap, vcov = ~State)
g_inc  <- feols(Pol_IncentiveEffCount ~ z_ideo + z_polar + z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year, data = sub_gap, vcov = ~State)

a2_gap <- bind_rows(
  extract_feols(g1,    list(model = "M1_Clim_IdeoPol")),
  extract_feols(g2,    list(model = "M2_Clim_PlusMass")),
  extract_feols(g3,    list(model = "M3_Clim_PlusGenPol_StClust")),
  extract_feols(g3_2w, list(model = "M3_Clim_PlusGenPol_2Way")),
  extract_feols(g4,    list(model = "M4_Clim_PartyCtrl_PlusGenPol")),
  extract_feols(g5,    list(model = "M5_Clim_DemsReps_PlusGenPol")),
  extract_feols(g_rps,  list(model = "M6_RPS_Full")),
  extract_feols(g_eers, list(model = "M7_EERS_Full")),
  extract_feols(g_mand, list(model = "M8_Mandate_Full")),
  extract_feols(g_inc,  list(model = "M9_Incentive_Full"))
)
write_csv(a2_gap, file.path(out_dir, "hunt2_angle2_elite_gap.csv"))

cat("\n--- 2C. Elite Representation Gap Models ---\n")
print(etable(g1, g2, g3, g4, g5, se.below = FALSE, digits = 3))
print(etable(g_rps, g_eers, g_mand, g_inc, se.below = FALSE, digits = 3))

# 2D: Climate Excess (climate_irt relative to general policy liberalism = -policy_updated_economic/social)
# Residualized within each year (so common national trend in climate_irt doesn't contaminate excess) AND pooled!
m_exc_yr <- feols(z_clim ~ z_pol_econ + z_pol_soc | Year, data = d99)
d99$ClimateExcess_resid <- resid(m_exc_yr)
d99$ClimateExcess_econ_diff <- d99$z_clim + d99$z_pol_econ # both liberal-positive: z_clim - (-z_pol_econ)
d99$ClimateExcess_soc_diff  <- d99$z_clim + d99$z_pol_soc

st_exc <- d99 %>%
  filter(Year >= 2008) %>%
  group_by(State, CensusRegion) %>%
  summarise(
    mean_excess_resid = mean(ClimateExcess_resid),
    mean_excess_econ  = mean(ClimateExcess_econ_diff),
    mean_clim = mean(climate_irt),
    mean_pe   = mean(policy_updated_economic),
    mean_ps   = mean(policy_updated_social),
    mean_coal = mean(Gen_Coal_Share),
    mean_mining_gdp = mean(GDP_MiningOilGas_Share),
    ever_dereg = mean(EverDeregulated),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_excess_resid))
write_csv(st_exc, file.path(out_dir, "hunt2_angle2_climate_excess_states.csv"))

cat("\n--- 2D. Climate Excess: Top 10 & Bottom 10 States (2008-2016) ---\n")
print(as.data.frame(head(st_exc, 10) %>% mutate(across(where(is.numeric), ~round(.x, 2)))), row.names = FALSE)
print(as.data.frame(tail(st_exc, 10) %>% mutate(across(where(is.numeric), ~round(.x, 2)))), row.names = FALSE)

me1 <- feols(ClimateExcess_resid ~ z_econ + z_cult + z_ideo + z_polar | Year, data = d99, vcov = ~State)
me2 <- feols(ClimateExcess_resid ~ z_econ + z_cult + z_ideo + z_polar | State + Year, data = d99, vcov = ~State)
me3 <- feols(ClimateExcess_resid ~ z_econ + z_cult + UnifiedRep + SplitLegislature + z_polar + log_rgdp + GDP_MiningOilGas_Share + UtilityDereg | State + Year, data = d99, vcov = ~State)
me4 <- feols(ClimateExcess_resid ~ z_econ + z_cult + z_ideo + z_polar + log_rgdp + GDP_MiningOilGas_Share + Base_CoalGen_Share + EverDeregulated + NREL_Wind_MeanCF + NREL_Solar_MeanCF | Year, data = d99, vcov = ~State)
a2_exc <- bind_rows(
  extract_feols(me1, list(model = "Exc_YearFE_Pol")),
  extract_feols(me2, list(model = "Exc_TWFE_Pol")),
  extract_feols(me3, list(model = "Exc_TWFE_Full")),
  extract_feols(me4, list(model = "Exc_YearFE_Structural"))
)
write_csv(a2_exc, file.path(out_dir, "hunt2_angle2_climate_excess_models.csv"))
cat("\n--- Predictors of ClimateExcess_resid ---\n")
print(etable(me1, me2, me3, me4, se.below = FALSE, digits = 3))

# ==============================================================================
# ANGLE 3: MASS OPINION -> POLICY -> REAL EMISSIONS TRANSMISSION
# ==============================================================================
cat("\n=== ANGLE 3: MASS OPINION -> POLICY -> REAL EMISSIONS TRANSMISSION ===\n")

em_dvs <- c("EmissionsPerCapita_tCO2", "log_epc", "Elec_CO2_pc", "log_elec_pc",
            "NonElec_CO2_pc", "log_nonelec_pc",
            "CarbonIntensity_kg_per_MMBtu", "EnergyIntensity_kBtu_per_2012USD",
            "Gen_Coal_Share", "Gen_WindSolar_Share", "Elec_CarbonIntensity_t_per_MWh")

a3_res <- map_dfr(em_dvs, function(y) {
  m_cs   <- feols(as.formula(paste0(y, " ~ z_econ + z_cult | Year")), data = d99, vcov = ~State)
  m_fe   <- feols(as.formula(paste0(y, " ~ z_econ + z_cult | State + Year")), data = d99, vcov = ~State)
  m_fe2  <- feols(as.formula(paste0(y, " ~ z_econ + z_cult | State + Year")), data = d99, vcov = ~State + Year)
  m_lag  <- feols(as.formula(paste0(y, " ~ z_econ_l1 + z_cult_l1 | State + Year")), data = d99, vcov = ~State)
  m_med  <- feols(as.formula(paste0(y, " ~ z_econ + z_cult + climate_irt_lag1 | State + Year")), data = d99, vcov = ~State)
  m_med3 <- feols(as.formula(paste0(y, " ~ z_econ + z_cult + climate_irt_lag3 | State + Year")), data = d99, vcov = ~State)
  bind_rows(
    extract_feols(m_cs,   list(dv = y, spec = "YearFE")),
    extract_feols(m_fe,   list(dv = y, spec = "TWFE_StateClust")),
    extract_feols(m_fe2,  list(dv = y, spec = "TWFE_TwoWayClust")),
    extract_feols(m_lag,  list(dv = y, spec = "TWFE_Lag1")),
    extract_feols(m_med,  list(dv = y, spec = "TWFE_PlusClimL1")),
    extract_feols(m_med3, list(dv = y, spec = "TWFE_PlusClimL3"))
  )
})
write_csv(a3_res, file.path(out_dir, "hunt2_angle3_emissions_transmission.csv"))

cat("\n--- 3A. Emissions & Generation Outcomes (YearFE vs TWFE vs TWFE+ClimL1) ---\n")
a3_res %>%
  filter(spec %in% c("YearFE", "TWFE_StateClust", "TWFE_PlusClimL1")) %>%
  select(dv, spec, term, est, se, pval) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>%
  print(n = 120)

# ==============================================================================
# ANGLE 4: CHAMBER & INTRA-PARTY STRUCTURE
# ==============================================================================
cat("\n=== ANGLE 4: CHAMBER & INTRA-PARTY STRUCTURE ===\n")

c1 <- feols(climate_irt ~ z_chgap + SplitLegislature + z_demsd + z_repsd + z_maj + z_min | State + Year, data = d99, vcov = ~State)
c2 <- feols(climate_irt ~ z_chgap + SplitLegislature + z_demsd + z_repsd + z_maj + z_min + z_econ + z_cult | State + Year, data = d99, vcov = ~State)
c3 <- feols(climate_irt ~ (z_econ + z_cult) * z_chgap | State + Year, data = d99, vcov = ~State)
c4 <- feols(climate_irt ~ (z_econ + z_cult) * (z_demsd + z_repsd) | State + Year, data = d99, vcov = ~State)
c5 <- feols(RPS_binding ~ z_chgap + SplitLegislature + z_demsd + z_repsd + z_maj + z_min + z_econ + z_cult | State + Year, data = d99, vcov = ~State)
c6 <- feols(Pol_MandateCount ~ z_chgap + SplitLegislature + z_demsd + z_repsd + z_maj + z_min + z_econ + z_cult | State + Year, data = d99, vcov = ~State)
c7 <- feols(Pol_IncentiveEffCount ~ z_chgap + SplitLegislature + z_demsd + z_repsd + z_maj + z_min + z_econ + z_cult | State + Year, data = d99, vcov = ~State)
c8 <- feols(climate_irt ~ z_maj + z_min + z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year, data = d99, vcov = ~State)

a4_res <- bind_rows(
  extract_feols(c1, list(model = "C1_Clim_Chamber")),
  extract_feols(c2, list(model = "C2_Clim_Chamber_Mass")),
  extract_feols(c3, list(model = "C3_Clim_Mass_x_ChGap")),
  extract_feols(c4, list(model = "C4_Clim_Mass_x_PartySD")),
  extract_feols(c5, list(model = "C5_RPS_Chamber")),
  extract_feols(c6, list(model = "C6_Mandate_Chamber")),
  extract_feols(c7, list(model = "C7_Incentive_Chamber")),
  extract_feols(c8, list(model = "C8_Clim_MajMin_PlusGenPol"))
)
write_csv(a4_res, file.path(out_dir, "hunt2_angle4_chamber_intraparty.csv"))

print(etable(c1, c2, c3, c4, se.below = FALSE, digits = 3))
print(etable(c5, c6, c7, c8, se.below = FALSE, digits = 3))

cat("\n=== DONE! All hunt2 outputs saved to", out_dir, "===\n")
