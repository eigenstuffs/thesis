#!/usr/bin/env Rscript
# Hunt 12 - Step 3: Angle C (Behind-the-Meter Industrial & Commercial CHP Self-Generation, 1990-2016)
#                   Angle D (Untouched SEDS Fuels: Industrial Coal, Jet Fuel, Wood/Biomass, Propane, Interstate Electricity Trade ELISB, Losses)
# STRICT DISCOVERY LOCK: 40 Discovery states, Year <= 2016 ONLY.

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 150)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir   <- file.path(repo_root, "awh/outputs")

panel <- readRDS(file.path(out_dir, "hunt12_panel_1970_2016_disc.rds"))
borders <- read_csv(file.path(repo_root, "awh/data_cache/state_borders.csv"), show_col_types = FALSE)
disc_states <- unique(panel$State)
stopifnot(length(disc_states) == 40, max(panel$Year) == 2016)
disc_borders <- borders %>% filter(State1 %in% disc_states, State2 %in% disc_states)
stopifnot(nrow(disc_borders) == 72)

panel <- panel %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    TETCB_Gross = TETCB - ELISB,
    # CHP outcomes
    log_CHP_Ind = log(pmax(Gen_CHP_Ind_MWh, 0) + 1),
    log_CHP_Com = log(pmax(Gen_CHP_Com_MWh, 0) + 1),
    log_CHP_Ind_Gas  = log(pmax(CHP_Ind_Gas_MWh, 0) + 1),
    log_CHP_Ind_Coal = log(pmax(CHP_Ind_Coal_MWh, 0) + 1),
    log_CHP_Ind_Wood = log(pmax(CHP_Ind_Wood_MWh, 0) + 1),
    CHP_Ind_Gas_Share  = ifelse(Gen_CHP_Ind_MWh > 0, CHP_Ind_Gas_MWh / Gen_CHP_Ind_MWh, NA_real_),
    CHP_Ind_Coal_Share = ifelse(Gen_CHP_Ind_MWh > 0, CHP_Ind_Coal_MWh / Gen_CHP_Ind_MWh, NA_real_),
    CHP_Ind_Wood_Share = ifelse(Gen_CHP_Ind_MWh > 0, CHP_Ind_Wood_MWh / Gen_CHP_Ind_MWh, NA_real_),
    CHP_Ind_CO2_Share  = ifelse(Elec_CO2_mt_90 > 0, replace_na(CHP_Ind_CO2_mt, 0) / Elec_CO2_mt_90, NA_real_),
    # Price & Spark Spread predictors
    log_PR_ESICD = ifelse(PR_ESICD > 0, log(PR_ESICD), NA_real_),
    log_PR_ESRCD = ifelse(PR_ESRCD > 0, log(PR_ESRCD), NA_real_),
    log_PR_ESTCD = ifelse(PR_ESTCD > 0, log(PR_ESTCD), NA_real_),
    log_PR_NGICD = ifelse(PR_NGICD > 0, log(PR_NGICD), NA_real_),
    Ind_ElecGas_Spread = ifelse(PR_ESICD > 0 & PR_NGICD > 0, log(PR_ESICD) - log(PR_NGICD), NA_real_),
    # Untouched SEDS fuel outcomes (1970-2016)
    log_CLICB = log(pmax(replace_na(CLICB, 0), 0) + 1),
    log_CLOCB = log(pmax(replace_na(CLOCB, 0), 0) + 1),
    log_CLKCB = log(pmax(replace_na(CLKCB, 0), 0) + 1),
    log_JFACB = log(pmax(replace_na(JFACB, 0), 0) + 1),
    log_WDRCB = log(pmax(replace_na(WDRCB, 0), 0) + 1),
    log_WDICB = log(pmax(replace_na(WDICB, 0), 0) + 1),
    log_PQTCB = log(pmax(replace_na(PQTCB, 0), 0) + 1),
    log_PQRCB = log(pmax(replace_na(PQRCB, 0), 0) + 1),
    log_HLTCB = log(pmax(replace_na(HLTCB, 0), 0) + 1),
    Propane_Share_Res = ifelse(TERCB > 0, replace_na(PQRCB, 0) / TERCB, NA_real_),
    Propane_Share_Tot = ifelse(TETCB_Gross > 0, replace_na(PQTCB, 0) / TETCB_Gross, NA_real_),
    # Leads of policy/price for placebo checks
    climate_irt_lead1 = lead(climate_irt, 1),
    climate_irt_lead2 = lead(climate_irt, 2),
    RPS_lead1 = lead(RPS_binding, 1),
    EERS_lead1 = lead(EERS_target, 1),
    Mandate_lead1 = lead(Pol_MandateCount, 1),
    log_PR_ESICD_lead1 = lead(log_PR_ESICD, 1),
    Ind_Spread_lead1 = lead(Ind_ElecGas_Spread, 1),
    # Lags
    climate_irt_lag1 = lag(climate_irt, 1),
    RPS_lag1 = lag(RPS_binding, 1),
    log_PR_ESICD_lag1 = lag(log_PR_ESICD, 1),
    Ind_Spread_lag1 = lag(Ind_ElecGas_Spread, 1)
  ) %>%
  ungroup()

# ==============================================================================
# ANGLE C: Behind-the-Meter Industrial & Commercial CHP (1990-2016 & 1998-2016)
# ==============================================================================
cat("\n================ ANGLE C: Behind-the-Meter CHP Self-Generation ================\n")
p_chp_90 <- panel %>% filter(Year >= 1990, Year <= 2016)
p_chp_98 <- panel %>% filter(Year >= 1998, Year <= 2016)

# Descriptives of CHP fuel shares over time
chp_trend <- p_chp_90 %>%
  filter(Year %in% c(1990, 1995, 2000, 2005, 2010, 2016)) %>%
  group_by(Year) %>%
  summarise(
    tot_CHP_Ind_TWh = sum(Gen_CHP_Ind_MWh, na.rm = TRUE) / 1e6,
    tot_CHP_Com_TWh = sum(Gen_CHP_Com_MWh, na.rm = TRUE) / 1e6,
    mean_CHP_Ind_Share = mean(CHP_Ind_Share, na.rm = TRUE),
    mean_CHP_Com_Share = mean(CHP_Com_Share, na.rm = TRUE),
    gas_pct = 100 * sum(CHP_Ind_Gas_MWh, na.rm = TRUE) / sum(Gen_CHP_Ind_MWh, na.rm = TRUE),
    coal_pct = 100 * sum(CHP_Ind_Coal_MWh, na.rm = TRUE) / sum(Gen_CHP_Ind_MWh, na.rm = TRUE),
    wood_pct = 100 * sum(CHP_Ind_Wood_MWh, na.rm = TRUE) / sum(Gen_CHP_Ind_MWh, na.rm = TRUE),
    .groups = "drop"
  )
write_csv(chp_trend, file.path(out_dir, "hunt12_angleC_chp_trends.csv"))
print(chp_trend %>% mutate(across(where(is.double), ~round(., 3))))

chp_outcomes <- c("CHP_Ind_Share", "log_CHP_Ind", "CHP_Com_Share", "log_CHP_Com",
                  "log_CHP_Ind_Gas", "log_CHP_Ind_Coal", "log_CHP_Ind_Wood", "CHP_Ind_CO2_Share")

# Scan C1: 1998-2016 Policy + Prices -> CHP
c_preds_98 <- c("climate_irt", "RPS_binding", "EERS_target", "Pol_MandateCount",
                "UtilityDereg", "log_PR_ESICD", "Ind_ElecGas_Spread")

c_rows <- list()
for (yv in chp_outcomes) {
  for (xv in c_preds_98) {
    m1 <- feols(as.formula(paste0(yv, " ~ ", xv, " | State + Year")), data = p_chp_98, cluster = ~State)
    m2 <- feols(as.formula(paste0(yv, " ~ ", xv, " | State + CensusRegion^Year")), data = p_chp_98, cluster = ~State)
    m3 <- feols(as.formula(paste0(yv, " ~ ", xv, " | State[Year] + Year")), data = p_chp_98, cluster = ~State)
    c_rows[[length(c_rows) + 1]] <- tibble(
      sample = "1998_2016", outcome = yv, predictor = xv,
      b_twfe = coef(m1)[1], se_twfe = se(m1)[1], p_twfe = pvalue(m1)[1],
      b_regyr = coef(m2)[1], se_regyr = se(m2)[1], p_regyr = pvalue(m2)[1],
      b_trend = coef(m3)[1], se_trend = se(m3)[1], p_trend = pvalue(m3)[1]
    )
  }
}

# Scan C2: 1990-2016 Prices / Ideology -> CHP (longer window!)
for (yv in chp_outcomes) {
  for (xv in c("log_PR_ESICD", "Ind_ElecGas_Spread", "policy_updated", "mass_cult_con_est")) {
    m1 <- feols(as.formula(paste0(yv, " ~ ", xv, " | State + Year")), data = p_chp_90, cluster = ~State)
    m2 <- feols(as.formula(paste0(yv, " ~ ", xv, " | State + CensusRegion^Year")), data = p_chp_90, cluster = ~State)
    m3 <- feols(as.formula(paste0(yv, " ~ ", xv, " | State[Year] + Year")), data = p_chp_90, cluster = ~State)
    c_rows[[length(c_rows) + 1]] <- tibble(
      sample = "1990_2016", outcome = yv, predictor = xv,
      b_twfe = coef(m1)[1], se_twfe = se(m1)[1], p_twfe = pvalue(m1)[1],
      b_regyr = coef(m2)[1], se_regyr = se(m2)[1], p_regyr = pvalue(m2)[1],
      b_trend = coef(m3)[1], se_trend = se(m3)[1], p_trend = pvalue(m3)[1]
    )
  }
}

c_df <- bind_rows(c_rows)
write_csv(c_df, file.path(out_dir, "hunt12_angleC_chp_regressions.csv"))
cat("\n--- Angle C Hits (p < 0.10 in at least 2 of 3 specs, or p_trend < 0.05) ---\n")
print(c_df %>% filter((p_twfe < 0.10 & p_regyr < 0.10) | p_trend < 0.05) %>%
        arrange(p_trend) %>% mutate(across(where(is.double), ~round(., 4))), n = 50)

# ==============================================================================
# ANGLE D: Untouched SEDS Fuels (1970-2016 & 1998-2016)
# ==============================================================================
cat("\n================ ANGLE D: Untouched SEDS Sectors ================\n")
d_outcomes <- c("IndCoal_Share_Ind", "log_CLICB", "log_CLOCB", "log_CLKCB",
                "Jet_Share_Trans", "log_JFACB",
                "WoodRes_Share_Res", "log_WDRCB",
                "WoodInd_Share_Ind", "log_WDICB",
                "Propane_Share_Res", "log_PQRCB", "log_PQTCB",
                "NetElecImport_Share", "Loss_Share_Elec")

# D1: 50-year (1970-2016) TWFE against policy_updated, mass_cult_con_est, log_PR_ESTCD, log_PR_ESICD
d1_rows <- list()
for (yv in d_outcomes) {
  for (xv in c("policy_updated", "mass_cult_con_est", "log_PR_ESTCD", "log_PR_ESICD")) {
    m1 <- feols(as.formula(paste0(yv, " ~ ", xv, " | State + Year")), data = panel, cluster = ~State)
    m2 <- feols(as.formula(paste0(yv, " ~ ", xv, " | State + CensusRegion^Year")), data = panel, cluster = ~State)
    m3 <- feols(as.formula(paste0(yv, " ~ ", xv, " | State[Year] + Year")), data = panel, cluster = ~State)
    d1_rows[[length(d1_rows) + 1]] <- tibble(
      sample = "1970_2016", outcome = yv, predictor = xv,
      b_twfe = coef(m1)[1], se_twfe = se(m1)[1], p_twfe = pvalue(m1)[1],
      b_regyr = coef(m2)[1], se_regyr = se(m2)[1], p_regyr = pvalue(m2)[1],
      b_trend = coef(m3)[1], se_trend = se(m3)[1], p_trend = pvalue(m3)[1]
    )
  }
}

# D2: 1998-2016 Policy scan on untouched SEDS sectors
for (yv in d_outcomes) {
  for (xv in c("climate_irt", "RPS_binding", "EERS_target", "Pol_MandateCount", "UtilityDereg", "log_PR_ESICD", "log_PR_ESRCD")) {
    m1 <- feols(as.formula(paste0(yv, " ~ ", xv, " | State + Year")), data = p_chp_98, cluster = ~State)
    m2 <- feols(as.formula(paste0(yv, " ~ ", xv, " | State + CensusRegion^Year")), data = p_chp_98, cluster = ~State)
    m3 <- feols(as.formula(paste0(yv, " ~ ", xv, " | State[Year] + Year")), data = p_chp_98, cluster = ~State)
    d1_rows[[length(d1_rows) + 1]] <- tibble(
      sample = "1998_2016", outcome = yv, predictor = xv,
      b_twfe = coef(m1)[1], se_twfe = se(m1)[1], p_twfe = pvalue(m1)[1],
      b_regyr = coef(m2)[1], se_regyr = se(m2)[1], p_regyr = pvalue(m2)[1],
      b_trend = coef(m3)[1], se_trend = se(m3)[1], p_trend = pvalue(m3)[1]
    )
  }
}

d_df <- bind_rows(d1_rows)
write_csv(d_df, file.path(out_dir, "hunt12_angleD_untouched_seds.csv"))
cat("\n--- Angle D Hits (surviving BOTH Region x Year AND State[Year] at p < 0.05) ---\n")
print(d_df %>% filter(p_twfe < 0.05, p_regyr < 0.05, p_trend < 0.05) %>%
        arrange(p_trend) %>% mutate(across(where(is.double), ~round(., 4))), n = 50)

# Also check cross-sectional 1970 vs 2016 correlation of untouched SEDS sectors with policy_updated
d_cs <- panel %>%
  filter(Year %in% c(1970, 1985, 2000, 2016)) %>%
  group_by(Year) %>%
  summarise(across(all_of(c("IndCoal_Share_Ind", "Jet_Share_Trans", "WoodRes_Share_Res",
                            "WoodInd_Share_Ind", "Propane_Share_Res", "NetElecImport_Share", "Loss_Share_Elec")),
                   ~cor(.x, policy_updated, use = "complete.obs")),
            .groups = "drop")
write_csv(d_cs, file.path(out_dir, "hunt12_angleD_cross_sectional_ideol.csv"))
cat("\n--- Angle D Cross-Sectional r(policy_updated, sector) over 50 Years ---\n")
print(d_cs %>% mutate(across(-Year, ~round(., 3))))
