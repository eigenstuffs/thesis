#!/usr/bin/env Rscript
# AWH Hunter 2 - Final Verification & Robustness on Top APSR Candidates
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
    d_pol_econ = policy_updated_economic - lag(policy_updated_economic, 1),
    d_pol_soc  = policy_updated_social - lag(policy_updated_social, 1),
    d_mass_econ = mass_econ_con_est - lag(mass_econ_con_est, 1),
    d_mass_cult = mass_cult_con_est - lag(mass_cult_con_est, 1),
    pol_mean_st = mean(Polarization, na.rm = TRUE),
    pol_within  = Polarization - pol_mean_st
  ) %>%
  ungroup() %>%
  mutate(
    z_econ = as.numeric(scale(mass_econ_con_est)),
    z_cult = as.numeric(scale(mass_cult_con_est)),
    z_econ_l1 = as.numeric(scale(mass_econ_con_lag1)),
    z_cult_l1 = as.numeric(scale(mass_cult_con_lag1)),
    z_pol_econ = as.numeric(scale(policy_updated_economic)),
    z_pol_soc  = as.numeric(scale(policy_updated_social)),
    z_clim = as.numeric(scale(climate_irt)),
    z_mand = as.numeric(scale(Pol_MandateCount)),
    z_rps  = as.numeric(scale(RPS_binding)),
    z_eers = as.numeric(scale(EERS_target)),
    z_ideo = as.numeric(scale(Ideology)),
    z_ideo_l1 = as.numeric(scale(Ideology_lag1)),
    z_polar = as.numeric(scale(Polarization)),
    z_polar_l1 = as.numeric(scale(Polarization_lag1)),
    z_dems = as.numeric(scale(Dems)),
    z_reps = as.numeric(scale(Reps)),
    Post2008 = as.integer(Year >= 2008),
    Year_c = (Year - 2007.5) / 10,
    log_epc = log(EmissionsPerCapita_tCO2),
    log_elec_pc = log(pmax(Elec_CO2_pc, 0.01)),
    log_nonelec_pc = log(pmax(NonElec_CO2_pc, 0.01)),
    log_rgdp = log(RealGDPPerCapita_2012USD)
  )
d99 <- d %>% filter(Year >= 1999)

# ==============================================================================
# CHECK 1: POLARIZATION x CULTURAL OPINION AMPLIFICATION - FULL ROBUSTNESS & JACKKNIFE
# ==============================================================================
cat("=================================================================\n")
cat("CHECK 1: POLARIZATION x CULTURAL OPINION - CONTROLS, JACKKNIFE, & EMISSIONS\n")
cat("=================================================================\n")

# 1A: Does z_cult:z_polar survive controlling for general policy (z_pol_econ + z_pol_soc),
#     economic covariates (log_rgdp + GDP_MiningOilGas_Share + UtilityDereg), AND year-specific slopes?
p_clim_1 <- feols(z_clim ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year, data = d99, vcov = ~State)
p_clim_2 <- feols(z_clim ~ (z_econ + z_cult) * z_polar + z_pol_econ + z_pol_soc + log_rgdp + GDP_MiningOilGas_Share + UtilityDereg + i(Year, z_econ) + i(Year, z_cult) | State + Year, data = d99, vcov = ~State)
p_mand_1 <- feols(z_mand ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year, data = d99, vcov = ~State)
p_mand_2 <- feols(z_mand ~ (z_econ + z_cult) * z_polar + z_pol_econ + z_pol_soc + log_rgdp + GDP_MiningOilGas_Share + UtilityDereg + i(Year, z_econ) + i(Year, z_cult) | State + Year, data = d99, vcov = ~State)
p_rps_1  <- feols(z_rps  ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year, data = d99, vcov = ~State)
p_rps_2  <- feols(z_rps  ~ (z_econ + z_cult) * z_polar + z_pol_econ + z_pol_soc + log_rgdp + GDP_MiningOilGas_Share + UtilityDereg + i(Year, z_econ) + i(Year, z_cult) | State + Year, data = d99, vcov = ~State)

cat("--- Policy models with full controls + general policy conservatism + year-specific opinion slopes ---\n")
print(etable(p_clim_1, p_clim_2, p_mand_1, p_mand_2, p_rps_1, p_rps_2,
             keep = c("z_econ", "z_cult", "z_polar", "z_pol_econ", "z_pol_soc"), se.below = FALSE, digits = 3))

# 1B: Leave-one-state-out (Jackknife across all 40 discovery states) for z_cult:z_polar on z_clim, z_mand, z_rps!
cat("\n--- Leave-One-State-Out Jackknife for z_cult:z_polar (M3 spec with Year-specific slopes) ---\n")
states <- sort(unique(d99$State))
jk_res <- map_dfr(c("z_clim", "z_mand", "z_rps"), function(y) {
  vals <- map_dfr(states, function(st) {
    m <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year")),
               data = d99 %>% filter(State != st), vcov = ~State)
    tibble(dropped = st, est = coef(m)["z_cult:z_polar"], pval = pvalue(m)["z_cult:z_polar"])
  })
  tibble(
    dv = y,
    min_est = round(min(vals$est), 4),
    max_est = round(max(vals$est), 4),
    worst_state = vals$dropped[which.max(vals$pval)],
    max_pval = round(max(vals$pval), 4),
    pct_p05 = round(100 * mean(vals$pval < 0.05), 1)
  )
})
write_csv(jk_res, file.path(out_dir, "hunt2_verify_jackknife_polarization.csv"))
print(as.data.frame(jk_res), row.names = FALSE)

# 1C: Does z_cult * z_polar transmit to EMISSIONS / GRID outcomes? (Killer Symbolic vs Material test!)
cat("\n--- Does Polarized Cultural Responsiveness Transmit to Real Emissions / Grid? (M3 spec) ---\n")
em_pol <- map_dfr(c("log_epc", "log_elec_pc", "log_nonelec_pc", "CarbonIntensity_kg_per_MMBtu",
                    "Elec_CarbonIntensity_t_per_MWh", "Gen_Coal_Share", "Gen_WindSolar_Share"), function(y) {
  sub <- d99 %>% mutate(y_std = as.numeric(scale(.data[[y]])))
  m <- feols(y_std ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year, data = sub, vcov = ~State)
  tibble(
    dv = y,
    b_econ_pol = round(coef(m)["z_econ:z_polar"], 4), p_econ_pol = round(pvalue(m)["z_econ:z_polar"], 4),
    b_cult_pol = round(coef(m)["z_cult:z_polar"], 4), p_cult_pol = round(pvalue(m)["z_cult:z_polar"], 4)
  )
})
write_csv(em_pol, file.path(out_dir, "hunt2_verify_polar_to_emissions.csv"))
print(as.data.frame(em_pol), row.names = FALSE)

# ==============================================================================
# CHECK 2: POST-2008 ELITE IDEOLOGY SHIFT & DYNAMIC ECM (eg4, eg5)
# ==============================================================================
cat("\n=================================================================\n")
cat("CHECK 2: POST-2008 ELITE PARTISAN CONSOLIDATION & ERROR-CORRECTION MODELS\n")
cat("=================================================================\n")

# Year-by-year partial slope of z_ideo on z_clim controlling for z_econ + z_cult + z_pol_econ + z_pol_soc!
yr_ideo <- map_dfr(1999:2016, function(yr) {
  sub <- d99 %>% filter(Year == yr, !is.na(z_ideo))
  m1 <- lm(z_clim ~ z_ideo + z_econ + z_cult, data = sub)
  m2 <- lm(z_clim ~ z_ideo + z_econ + z_cult + z_pol_econ + z_pol_soc, data = sub)
  s1 <- summary(m1)$coefficients
  s2 <- summary(m2)$coefficients
  tibble(
    Year = yr,
    b_ideo_mass = round(s1["z_ideo", 1], 3), p_ideo_mass = round(s1["z_ideo", 4], 3),
    b_ideo_full = round(s2["z_ideo", 1], 3), p_ideo_full = round(s2["z_ideo", 4], 3)
  )
})
write_csv(yr_ideo, file.path(out_dir, "hunt2_verify_yearly_elite_gap.csv"))
print(as.data.frame(yr_ideo), row.names = FALSE)

# TWFE Post-2008 elite shift across policy DVs & ECM models with general policy controls!
e1 <- feols(z_clim ~ z_ideo * Post2008 + (z_econ + z_cult) * Post2008 + z_pol_econ + z_pol_soc | State + Year, data = d99, vcov = ~State)
e2 <- feols(z_mand ~ z_ideo * Post2008 + (z_econ + z_cult) * Post2008 + z_pol_econ + z_pol_soc | State + Year, data = d99, vcov = ~State)
e3 <- feols(z_rps  ~ z_ideo * Post2008 + (z_econ + z_cult) * Post2008 + z_pol_econ + z_pol_soc | State + Year, data = d99, vcov = ~State)
e4 <- feols(d_climate_irt ~ d_Ideology + z_ideo_l1 + d_mass_econ + d_mass_cult + z_econ_l1 + z_cult_l1 + d_pol_econ + d_pol_soc + z_pol_econ + z_pol_soc + climate_irt_lag1 | State + Year, data = d99, vcov = ~State)
e5 <- feols(d_climate_irt ~ d_Ideology + z_ideo_l1 + d_mass_econ + d_mass_cult + z_econ_l1 + z_cult_l1 + d_pol_econ + d_pol_soc + z_pol_econ + z_pol_soc + climate_irt_lag1 | State + Year, data = d99, vcov = ~State + Year)
e6 <- feols(z_clim ~ z_ideo * Year_c + (z_econ + z_cult) * Year_c + z_pol_econ + z_pol_soc | State + Year, data = d99, vcov = ~State)
print(etable(e1, e2, e3, e6, se.below = FALSE, digits = 3))
print(etable(e4, e5, se.below = FALSE, digits = 3))

# ==============================================================================
# CHECK 3: LEAVE-ONE-STATE-OUT JACKKNIFE FOR CORE z_cult EFFECT ON z_clim & z_mand
# ==============================================================================
cat("\n=================================================================\n")
cat("CHECK 3: JACKKNIFE FOR CORE z_cult EFFECT (TWFE WITH GEN POLICY CONTROLS)\n")
cat("=================================================================\n")
jk_cult <- map_dfr(c("z_clim", "z_mand"), function(y) {
  vals <- map_dfr(states, function(st) {
    m <- feols(as.formula(paste0(y, " ~ z_econ + z_cult + z_ideo + z_pol_econ + z_pol_soc | State + Year")),
               data = d99 %>% filter(State != st), vcov = ~State)
    tibble(dropped = st, est = coef(m)["z_cult"], pval = pvalue(m)["z_cult"])
  })
  tibble(
    dv = y,
    min_est = round(min(vals$est), 4),
    max_est = round(max(vals$est), 4),
    worst_state = vals$dropped[which.max(vals$pval)],
    max_pval = round(max(vals$pval), 4),
    pct_p05 = round(100 * mean(vals$pval < 0.05), 1)
  )
})
write_csv(jk_cult, file.path(out_dir, "hunt2_verify_jackknife_culture.csv"))
print(as.data.frame(jk_cult), row.names = FALSE)

# ==============================================================================
# CHECK 4: CHECK log_elec_pc ROBUSTNESS (IS THE -0.104 climate_irt_lag1 REAL?)
# ==============================================================================
cat("\n=================================================================\n")
cat("CHECK 4: ELECTRIC SECTOR CO2 PER CAPITA ROBUSTNESS\n")
cat("=================================================================\n")
el1 <- feols(log_elec_pc ~ climate_irt_lag1 + z_econ + z_cult | State + Year, data = d99, vcov = ~State)
el2 <- feols(log_elec_pc ~ climate_irt_lag1 + z_econ + z_cult + log_rgdp + GDP_MiningOilGas_Share + UtilityDereg | State + Year, data = d99, vcov = ~State)
el3 <- feols(log_elec_pc ~ climate_irt_lag1 + z_econ + z_cult | State + CensusRegion^Year, data = d99, vcov = ~State)
el4 <- feols(log_elec_pc ~ climate_irt_lag3 + z_econ + z_cult | State + Year, data = d99, vcov = ~State)
el5 <- feols(log_elec_pc ~ climate_irt_lag1 + z_econ + z_cult | State + Year, data = d99 %>% filter(!State %in% c("VT", "ID", "WA", "OR")), vcov = ~State)
el6 <- feols(log_epc ~ climate_irt_lag1 + z_econ + z_cult + log_rgdp + GDP_MiningOilGas_Share | State + Year, data = d99, vcov = ~State)
print(etable(el1, el2, el3, el4, el5, el6, se.below = FALSE, digits = 3))

cat("\n=== VERIFICATION COMPLETE ===\n")
