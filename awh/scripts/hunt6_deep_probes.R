#!/usr/bin/env Rscript
# ==============================================================================
# AWH Hunter 6 — Pass 2 Deep Probes on Top Empirical Discoveries
# STRICT HOLDOUT RULE: in_discovery == TRUE ONLY (40 states, 1998-2016, N=760)
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 165)

repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir   <- file.path(repo_root, "awh/outputs")

raw_panel <- readRDS(file.path(repo_root, "awh/data_cache/master_panel.rds"))
disc <- raw_panel %>%
  filter(in_discovery == TRUE) %>%
  arrange(State, Year)

stopifnot(nrow(disc) == 760, length(unique(disc$State)) == 40, max(disc$Year) == 2016, !any(disc$holdout_state))

# Construct decomposition & lag/lead variables strictly within discovery
disc <- disc %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    log_EPC          = log(EmissionsPerCapita_tCO2),
    log_CI           = log(CarbonIntensity_kg_per_MMBtu),
    log_EI           = log(EnergyIntensity_kBtu_per_2012USD),
    log_ElecCO2      = log(Elec_CO2_pc),
    log_NonElecCO2   = log(NonElec_CO2_pc),
    log_RGDPpc       = log(RealGDPPerCapita_2012USD),
    log_ElecPrice    = log(ElecPrice_cents_kWh),
    log_JobsPC       = log(JobsPerCapita),
    log_WagesPW      = log(WagesPerWorker),
    # Exact 3-way Electricity CO2 Decomposition:
    # Elec_CO2_pc = (Elec_CO2_mt / Gen_Total_MWh) * (Gen_Total_MWh / ElecRetailCons_MWh) * (ElecRetailCons_MWh / Pop)
    # 1 BBtu = 293.07107 MWh
    ElecRetailCons_MWh = ElecRetailCons_BBtu * 293.07107,
    Gen_Total_MWh_pc   = Gen_Total_MWh / (Pop_Thousands * 1000),
    RetailCons_MWh_pc  = ElecRetailCons_MWh / (Pop_Thousands * 1000),
    Gen_to_Cons_Ratio  = Gen_Total_MWh / ElecRetailCons_MWh, # >1 net exporter, <1 net importer
    log_ElecCI         = log(Elec_CarbonIntensity_t_per_MWh),
    log_GenPC          = log(Gen_Total_MWh_pc),
    log_GenToCons      = log(Gen_to_Cons_Ratio),
    log_RetailPC       = log(RetailCons_MWh_pc),
    # Lags and leads (within discovery only)
    climate_irt_lead1  = lead(climate_irt, 1),
    climate_irt_lead2  = lead(climate_irt, 2),
    RPS_binding_lag1   = lag(RPS_binding, 1),
    EERS_target_lag1   = lag(EERS_target, 1),
    Pol_lead1          = lead(Polarization, 1),
    Pol_lead2          = lead(Polarization, 2),
    # Baseline electricity price (2001)
    Price_2001         = ElecPrice_cents_kWh[Year == 2001],
    # Piecewise IRT at 0
    IRT_neg            = pmin(climate_irt_lag1, 0),
    IRT_pos            = pmax(climate_irt_lag1, 0),
    IRT_thresh = factor(case_when(
      is.na(climate_irt_lag1) ~ NA_character_,
      climate_irt_lag1 < -0.5 ~ "0_Low_lt_m0.5",
      climate_irt_lag1 < 0.25 ~ "1_MidLow",
      climate_irt_lag1 < 1.0  ~ "2_MidHigh",
      climate_irt_lag1 < 1.5  ~ "3_High_1to1.5",
      TRUE                    ~ "4_Extreme_gt1.5"
    ), levels = c("0_Low_lt_m0.5", "1_MidLow", "2_MidHigh", "3_High_1to1.5", "4_Extreme_gt1.5"))
  ) %>%
  ungroup()

cat("==============================================================================\n")
cat("PROBE 1: DECOMPOSING THE climate_irt_lag1 -> log(Elec_CO2_pc) PARADOX\n")
cat("==============================================================================\n")

# Verify exact accounting identity first!
id_chk <- disc %>%
  filter(!is.na(log_GenToCons), !is.na(log_RetailPC)) %>%
  mutate(
    diff_2way = log_ElecCO2 - (log_ElecCI + log_GenPC),
    diff_3way = log_ElecCO2 - (log_ElecCI + log_GenToCons + log_RetailPC)
  )
cat(sprintf("Identity check 2-way (log_ElecCO2 = log_ElecCI + log_GenPC): max abs diff = %.6f\n",
            max(abs(id_chk$diff_2way))))
cat(sprintf("Identity check 3-way (log_ElecCO2 = log_ElecCI + log_GenToCons + log_RetailPC): max abs diff = %.6f\n\n",
            max(abs(id_chk$diff_3way))))

# Run exact decomposition on SAME sample (where ElecRetailCons is non-missing, 1999-2016 or 2000-2016)
decomp_dvs <- c("log_ElecCO2", "log_ElecCI", "log_GenPC", "log_GenToCons", "log_RetailPC", "Elec_CO2_pc", "Gen_to_Cons_Ratio")

decomp_tbl <- map_dfr(decomp_dvs, function(dv) {
  d_sub <- disc %>% filter(!is.na(climate_irt_lag1), !is.na(log_GenToCons), !is.na(log_RetailPC))
  m_twfe  <- feols(as.formula(paste(dv, "~ climate_irt_lag1 | State + Year")), data = d_sub, vcov = ~State)
  m_gdp   <- feols(as.formula(paste(dv, "~ climate_irt_lag1 + log_RGDPpc | State + Year")), data = d_sub, vcov = ~State)
  m_reg   <- feols(as.formula(paste(dv, "~ climate_irt_lag1 | State + CensusRegion^Year")), data = d_sub, vcov = ~State)
  m_novt  <- feols(as.formula(paste(dv, "~ climate_irt_lag1 | State + Year")), data = d_sub %>% filter(State != "VT"), vcov = ~State)
  m_popw  <- feols(as.formula(paste(dv, "~ climate_irt_lag1 | State + Year")), data = d_sub, weights = ~Pop_Thousands, vcov = ~State)
  tibble(
    dv = dv, n = nobs(m_twfe),
    b_twfe = round(coef(m_twfe)[1], 4), se_twfe = round(se(m_twfe)[1], 4), p_twfe = round(pvalue(m_twfe)[1], 4),
    b_gdp  = round(coef(m_gdp)[1], 4),  p_gdp  = round(pvalue(m_gdp)[1], 4),
    b_reg  = round(coef(m_reg)[1], 4),  p_reg  = round(pvalue(m_reg)[1], 4),
    b_noVT = round(coef(m_novt)[1], 4), p_noVT = round(pvalue(m_novt)[1], 4),
    b_popw = round(coef(m_popw)[1], 4), p_popw = round(pvalue(m_popw)[1], 4)
  )
})
cat("1A. Exact 3-way Decomposition of climate_irt_lag1 -> log(Elec_CO2_pc) [Common Sample]:\n")
print(decomp_tbl, n = 20, width = 165)

# Check LOSO on log_GenToCons and log_RetailPC and log_GenPC!
cat("\n1B. LOSO on the 3 decomposition components (log_ElecCI, log_GenToCons, log_RetailPC):\n")
for (dv in c("log_ElecCO2", "log_ElecCI", "log_GenPC", "log_GenToCons", "log_RetailPC")) {
  d_sub <- disc %>% filter(!is.na(climate_irt_lag1), !is.na(log_GenToCons))
  m_full <- feols(as.formula(paste(dv, "~ climate_irt_lag1 | State + Year")), data = d_sub, vcov = ~State)
  res_i <- map_dfr(unique(d_sub$State), function(st) {
    mi <- feols(as.formula(paste(dv, "~ climate_irt_lag1 | State + Year")), data = d_sub %>% filter(State != st), vcov = ~State)
    tibble(st = st, b = coef(mi)[1], p = pvalue(mi)[1])
  })
  top_pull <- res_i %>% slice_max(abs(b - coef(m_full)[1]), n = 1)
  cat(sprintf("  %-15s full=%.4f (p=%.4f) | LOSO [%.4f, %.4f] | max_st=%s (b=%.4f, p=%.4f) | sig05=%d/40\n",
              dv, coef(m_full)[1], pvalue(m_full)[1], min(res_i$b), max(res_i$b),
              top_pull$st, top_pull$b, top_pull$p, sum(res_i$p < 0.05)))
}

# Check Piecewise (IRT_neg vs IRT_pos) and Thresholds on the 3 components!
cat("\n1C. Piecewise & Thresholds on 3 decomposition components:\n")
for (dv in c("log_ElecCO2", "log_ElecCI", "log_GenPC", "log_GenToCons", "log_RetailPC")) {
  d_sub <- disc %>% filter(!is.na(climate_irt_lag1), !is.na(log_GenToCons))
  mp <- feols(as.formula(paste(dv, "~ IRT_neg + IRT_pos | State + Year")), data = d_sub, vcov = ~State)
  mt <- feols(as.formula(paste(dv, "~ IRT_thresh | State + Year")), data = d_sub, vcov = ~State)
  cat(sprintf("  %-15s | IRT_neg=%.4f (p=%.3f), IRT_pos=%.4f (p=%.4f) | Extreme>1.5=%.4f (p=%.4f)\n",
              dv, coef(mp)["IRT_neg"], pvalue(mp)["IRT_neg"],
              coef(mp)["IRT_pos"], pvalue(mp)["IRT_pos"],
              coef(mt)["IRT_thresh4_Extreme_gt1.5"], pvalue(mt)["IRT_thresh4_Extreme_gt1.5"]))
}

# Check Leads & Lags (Pre-trend check!) on log_ElecCO2, log_GenToCons, log_RetailPC
cat("\n1D. Lead/Lag Pre-Trend Check for climate_irt on log_ElecCO2, log_GenToCons, log_RetailPC:\n")
for (dv in c("log_ElecCO2", "log_ElecCI", "log_GenPC", "log_GenToCons", "log_RetailPC")) {
  d_sub <- disc %>% filter(!is.na(log_GenToCons))
  cat("  DV:", dv, "\n")
  for (xv in c("climate_irt_lead2", "climate_irt_lead1", "climate_irt", "climate_irt_lag1", "climate_irt_lag2", "climate_irt_lag3")) {
    m <- feols(as.formula(paste(dv, "~", xv, "| State + Year")), data = d_sub, vcov = ~State)
    cat(sprintf("    %-18s b=%8.4f  se=%6.4f  p=%.4f  (n=%d)\n", xv, coef(m)[1], se(m)[1], pvalue(m)[1], nobs(m)))
  }
}

# Show raw 2000-2016 changes in Gen_to_Cons_Ratio & RetailCons_MWh_pc for Extreme IRT (>1.5) states vs Low IRT states!
cat("\n1E. Raw 1999-2016 Change in Net Generation Ratio (Gen/RetailCons) & Retail Demand for High-IRT vs Low-IRT states:\n")
raw_import <- disc %>%
  filter(Year %in% c(1999, 2016)) %>%
  group_by(State) %>%
  summarise(
    irt_1999 = climate_irt[Year == 1999],
    irt_2016 = climate_irt[Year == 2016],
    d_irt    = irt_2016 - irt_1999,
    ratio_99 = Gen_to_Cons_Ratio[Year == 1999],
    ratio_16 = Gen_to_Cons_Ratio[Year == 2016],
    d_log_ratio = log(ratio_16 / ratio_99),
    ret_99   = RetailCons_MWh_pc[Year == 1999],
    ret_16   = RetailCons_MWh_pc[Year == 2016],
    d_log_ret = log(ret_16 / ret_99),
    d_log_eci = log(Elec_CarbonIntensity_t_per_MWh[Year == 2016] / Elec_CarbonIntensity_t_per_MWh[Year == 1999]),
    d_log_eco2= log(Elec_CO2_pc[Year == 2016] / Elec_CO2_pc[Year == 1999]),
    .groups = "drop"
  ) %>%
  mutate(High_IRT = irt_2016 >= 1.5)

print(raw_import %>% group_by(High_IRT) %>%
        summarise(n = n(), mean_d_irt = mean(d_irt), ratio_99 = mean(ratio_99), ratio_16 = mean(ratio_16),
                  mean_d_log_ratio = mean(d_log_ratio), mean_d_log_ret = mean(d_log_ret),
                  mean_d_log_eci = mean(d_log_eci), mean_d_log_eco2 = mean(d_log_eco2)),
      width = 165)

cat("\nTop 10 states with largest DROP in Gen_to_Cons_Ratio (1999-2016) [became bigger electricity importers]:\n")
print(raw_import %>% arrange(d_log_ratio) %>% head(10), width = 165)

write.csv(decomp_tbl, file.path(out_dir, "hunt6_elec_co2_decomposition.csv"), row.names = FALSE)
write.csv(raw_import, file.path(out_dir, "hunt6_state_import_changes.csv"), row.names = FALSE)

cat("\n==============================================================================\n")
cat("PROBE 2: UNMASKING THE POLARIZATION QUADRATIC (p=0.0000!) & PARTISAN ASYMMETRY\n")
cat("==============================================================================\n")

cat("2A. Which states EVER have Polarization_lag1 > 2.0 in discovery?\n")
print(disc %>% filter(Polarization_lag1 > 2.0) %>%
        group_by(State) %>%
        summarise(n_yrs = n(), min_Pol = min(Polarization_lag1), max_Pol = max(Polarization_lag1),
                  Base_Ideo = first(Base_Ideology), mean_Ideo = mean(Ideology_lag1, na.rm=TRUE),
                  max_RPS = max(RPS_binding, na.rm=TRUE), max_IRT = max(climate_irt, na.rm=TRUE)) %>%
        arrange(desc(max_Pol)))

cat("\n2B. LOSO on Quadratic Polarization_lag1 (does U-shape survive dropping CA, CO, WA?):\n")
for (dv in c("climate_irt", "RPS_binding", "EERS_target", "log_ElecCO2", "log_EI", "log_EPC")) {
  m_all  <- feols(as.formula(paste(dv, "~ Polarization_lag1 + I(Polarization_lag1^2) + log_RGDPpc | State + Year")), data = disc, vcov = ~State)
  m_noCA <- feols(as.formula(paste(dv, "~ Polarization_lag1 + I(Polarization_lag1^2) + log_RGDPpc | State + Year")), data = disc %>% filter(State != "CA"), vcov = ~State)
  m_noCACO <- feols(as.formula(paste(dv, "~ Polarization_lag1 + I(Polarization_lag1^2) + log_RGDPpc | State + Year")), data = disc %>% filter(!State %in% c("CA", "CO")), vcov = ~State)
  m_noTop3 <- feols(as.formula(paste(dv, "~ Polarization_lag1 + I(Polarization_lag1^2) + log_RGDPpc | State + Year")), data = disc %>% filter(!State %in% c("CA", "CO", "WA")), vcov = ~State)
  cat(sprintf("  %-13s | ALL: b1=%6.2f(p=%.4f) b2=%5.2f(p=%.4f) | -CA: b2=%5.2f(p=%.4f) | -CA,CO: b2=%5.2f(p=%.4f) | -CA,CO,WA: b2=%5.2f(p=%.4f)\n",
              dv,
              coef(m_all)[1], pvalue(m_all)[1], coef(m_all)[2], pvalue(m_all)[2],
              coef(m_noCA)[2], pvalue(m_noCA)[2],
              coef(m_noCACO)[2], pvalue(m_noCACO)[2],
              coef(m_noTop3)[2], pvalue(m_noTop3)[2]))
}

cat("\n2C. PARTISAN POLARIZATION INTERACTION: Polarization_lag1 * Base_Ideology & UnifiedRep/UnifiedDem:\n")
pol_int_tbl <- map_dfr(c("climate_irt", "RPS_binding", "EERS_target", "GasTax", "log_EPC", "log_CI", "log_ElecCO2"), function(dv) {
  m1 <- feols(as.formula(paste(dv, "~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc | State + Year")), data = disc, vcov = ~State)
  m2 <- feols(as.formula(paste(dv, "~ Polarization_lag1 * UnifiedRep_lag1 + Polarization_lag1 * UnifiedDem_lag1 + log_RGDPpc | State + Year")), data = disc, vcov = ~State)
  m3 <- feols(as.formula(paste(dv, "~ Dems_lag1 + Reps_lag1 + log_RGDPpc | State + Year")), data = disc, vcov = ~State)
  tibble(
    dv = dv,
    b_Pol_at0 = round(coef(m1)["Polarization_lag1"], 4), p_Pol_at0 = round(pvalue(m1)["Polarization_lag1"], 4),
    b_PolxBaseIdeo = round(coef(m1)["Polarization_lag1:Base_Ideology"], 4), p_PolxBaseIdeo = round(pvalue(m1)["Polarization_lag1:Base_Ideology"], 4),
    b_Pol_Split = round(coef(m2)["Polarization_lag1"], 4),
    b_PolxUR = round(coef(m2)["Polarization_lag1:UnifiedRep_lag1"], 4), p_PolxUR = round(pvalue(m2)["Polarization_lag1:UnifiedRep_lag1"], 4),
    b_PolxUD = round(coef(m2)["Polarization_lag1:UnifiedDem_lag1"], 4), p_PolxUD = round(pvalue(m2)["Polarization_lag1:UnifiedDem_lag1"], 4),
    b_Dems = round(coef(m3)["Dems_lag1"], 4), p_Dems = round(pvalue(m3)["Dems_lag1"], 4),
    b_Reps = round(coef(m3)["Reps_lag1"], 4), p_Reps = round(pvalue(m3)["Reps_lag1"], 4)
  )
})
print(pol_int_tbl, width = 165)

cat("\n2D. Linear Polarization_lag1 on Policy AFTER dropping CA & CO (did CA/CO mask a negative linear effect?):\n")
for (dv in c("climate_irt", "RPS_binding", "EERS_target", "GasTax", "log_CI", "log_EPC")) {
  m_all    <- feols(as.formula(paste(dv, "~ Polarization_lag1 + Ideology_lag1 + log_RGDPpc | State + Year")), data = disc, vcov = ~State)
  m_noCA   <- feols(as.formula(paste(dv, "~ Polarization_lag1 + Ideology_lag1 + log_RGDPpc | State + Year")), data = disc %>% filter(State != "CA"), vcov = ~State)
  m_noCACO <- feols(as.formula(paste(dv, "~ Polarization_lag1 + Ideology_lag1 + log_RGDPpc | State + Year")), data = disc %>% filter(!State %in% c("CA", "CO")), vcov = ~State)
  cat(sprintf("  %-13s | ALL: %7.4f (p=%.4f) | -CA: %7.4f (p=%.4f) | -CA,CO: %7.4f (p=%.4f)\n",
              dv, coef(m_all)["Polarization_lag1"], pvalue(m_all)["Polarization_lag1"],
              coef(m_noCA)["Polarization_lag1"], pvalue(m_noCA)["Polarization_lag1"],
              coef(m_noCACO)["Polarization_lag1"], pvalue(m_noCACO)["Polarization_lag1"]))
}

write.csv(pol_int_tbl, file.path(out_dir, "hunt6_polarization_asymmetry.csv"), row.names = FALSE)

cat("\n==============================================================================\n")
cat("PROBE 3: BLUE POLICY VS RED WIND — GEOGRAPHY VS POLICY HORSE RACE (1998-2016)\n")
cat("==============================================================================\n")

chg <- read.csv(file.path(out_dir, "hunt6_raw_state_changes.csv")) %>%
  filter(window == "1998_2016") %>%
  left_join(disc %>% group_by(State) %>% summarise(
    NREL_Wind_MeanCF = first(NREL_Wind_MeanCF),
    NREL_Solar_MeanCF = first(NREL_Solar_MeanCF),
    Base_Coal = first(Base_CoalGen_Share),
    Base_FossilProd = first(Base_FossilProd_pc),
    d_FossilProd = FossilProd_pc_MMBtu[Year == 2016] - FossilProd_pc_MMBtu[Year == 1998],
    d_OilProd = OilProd_pc_MMBtu[Year == 2016] - OilProd_pc_MMBtu[Year == 1998],
    d_GasProd = GasProd_pc_MMBtu[Year == 2016] - GasProd_pc_MMBtu[Year == 1998],
    Pop_Growth_pct = 100 * (Pop_Thousands[Year == 2016] / Pop_Thousands[Year == 1998] - 1),
    .groups = "drop"
  ), by = "State")

cat("3A. Cross-State R^2 Horse Race (1998-2016 changes across 40 discovery states):\n")
r2_race <- function(y_var, x1, x2, data) {
  d <- data %>% filter(!is.na(.data[[y_var]]), !is.na(.data[[x1]]), !is.na(.data[[x2]]))
  m1 <- lm(as.formula(paste(y_var, "~", x1)), data = d)
  m2 <- lm(as.formula(paste(y_var, "~", x2)), data = d)
  m3 <- lm(as.formula(paste(y_var, "~", x1, "+", x2)), data = d)
  tibble(
    outcome = y_var, n = nrow(d),
    x1 = x1, r2_x1 = round(summary(m1)$r.squared, 3), b_x1_uni = round(coef(m1)[2], 3), p_x1_uni = round(summary(m1)$coefficients[2,4], 4),
    x2 = x2, r2_x2 = round(summary(m2)$r.squared, 3), b_x2_uni = round(coef(m2)[2], 3), p_x2_uni = round(summary(m2)$coefficients[2,4], 4),
    r2_both = round(summary(m3)$r.squared, 3),
    p_x1_joint = round(summary(m3)$coefficients[2,4], 4),
    p_x2_joint = round(summary(m3)$coefficients[3,4], 4)
  )
}

race_tbl <- bind_rows(
  r2_race("d_Wind_Sh",     "NREL_Wind_MeanCF",  "d_climate_irt", chg),
  r2_race("d_Wind_Sh",     "NREL_Wind_MeanCF",  "RPS_end",       chg),
  r2_race("d_Wind_MWh_pc", "NREL_Wind_MeanCF",  "d_climate_irt", chg),
  r2_race("d_Wind_MWh_pc", "NREL_Wind_MeanCF",  "RPS_end",       chg),
  r2_race("d_Solar_Sh",    "NREL_Solar_MeanCF", "d_climate_irt", chg),
  r2_race("d_Solar_Sh",    "NREL_Solar_MeanCF", "RPS_end",       chg),
  r2_race("pct_EPC",       "d_climate_irt",     "Base_Ideology", chg),
  r2_race("pct_ElecCO2",   "d_climate_irt",     "Base_Coal",     chg),
  r2_race("pct_NonElec",   "d_climate_irt",     "d_OilProd",     chg)
)
print(race_tbl, width = 165)

cat("\n3B. Simple Pearson Correlations (1998-2016 state changes, N=40):\n")
cor_vars <- c("Base_Ideology", "d_climate_irt", "RPS_end", "NREL_Wind_MeanCF", "NREL_Solar_MeanCF",
              "d_Wind_Sh", "d_Wind_MWh_pc", "d_Solar_Sh", "d_Coal_Sh", "pct_EPC", "pct_ElecCO2", "pct_NonElec", "d_Price", "pct_Price")
cm <- round(cor(chg[, cor_vars], use = "pairwise.complete.obs"), 2)
print(cm[1:5, 6:14])

write.csv(race_tbl, file.path(out_dir, "hunt6_geography_vs_policy_race.csv"), row.names = FALSE)

cat("\n==============================================================================\n")
cat("PROBE 4: ELECTRICITY PRICE SCALE ILLUSION & BAKKEN/ND ECONOMIC ILLUSION\n")
cat("==============================================================================\n")

cat("4A. Electricity Price Scale Illusion: Levels vs Logs vs Baseline-Price x Year FE:\n")
d_prc <- disc %>% filter(!is.na(ElecPrice_cents_kWh))
for (tr in c("climate_irt_lag1", "RPS_binding_lag1", "EERS_target_lag1")) {
  m_lvl    <- feols(as.formula(paste("ElecPrice_cents_kWh ~", tr, "| State + Year")), data = d_prc, vcov = ~State)
  m_log    <- feols(as.formula(paste("log_ElecPrice ~", tr, "| State + Year")), data = d_prc, vcov = ~State)
  m_lvl_bp <- feols(as.formula(paste("ElecPrice_cents_kWh ~", tr, "+ i(Year, Price_2001) | State + Year")), data = d_prc, vcov = ~State)
  m_log_bp <- feols(as.formula(paste("log_ElecPrice ~", tr, "+ i(Year, log(Price_2001)) | State + Year")), data = d_prc, vcov = ~State)
  cat(sprintf("  %-18s | Levels: %7.4f (p=%.3f) | Levels+P01xYr: %7.4f (p=%.3f) | Logs: %7.4f (p=%.3f) | Logs+logP01xYr: %7.4f (p=%.3f)\n",
              tr,
              coef(m_lvl)[1], pvalue(m_lvl)[1],
              coef(m_lvl_bp)[1], pvalue(m_lvl_bp)[1],
              coef(m_log)[1], pvalue(m_log)[1],
              coef(m_log_bp)[1], pvalue(m_log_bp)[1]))
}

cat("\n4B. Bakken/North Dakota Illusion in Economic Outcomes (climate_irt_lag1 & Polarization_lag1 & EERS):\n")
econ_probe <- map_dfr(c("log_RGDPpc", "JobsPerCapita", "log_JobsPC", "WagesPerWorker", "log_WagesPW",
                        "Emp_Mining_Share", "GDP_MiningOilGas_Share", "GDP_MiningExOG_Share",
                        "Emp_Manufacturing_Share", "Emp_Construction_Share"), function(dv) {
  # Test climate_irt_lag1: Full vs No-ND vs No-(ND,WY,AK) vs Control for FossilProd_pc_MMBtu
  m_all   <- feols(as.formula(paste(dv, "~ climate_irt_lag1 | State + Year")), data = disc, vcov = ~State)
  m_noND  <- feols(as.formula(paste(dv, "~ climate_irt_lag1 | State + Year")), data = disc %>% filter(State != "ND"), vcov = ~State)
  m_noOil <- feols(as.formula(paste(dv, "~ climate_irt_lag1 | State + Year")), data = disc %>% filter(!State %in% c("ND", "WY", "AK")), vcov = ~State)
  m_ctrl  <- feols(as.formula(paste(dv, "~ climate_irt_lag1 + OilProd_pc_MMBtu + GasProd_pc_MMBtu + CoalProd_pc_MMBtu | State + Year")), data = disc, vcov = ~State)
  tibble(
    dv = dv,
    b_all = round(coef(m_all)[1], 4), p_all = round(pvalue(m_all)[1], 4),
    b_noND = round(coef(m_noND)[1], 4), p_noND = round(pvalue(m_noND)[1], 4),
    b_noNDWYAK = round(coef(m_noOil)[1], 4), p_noNDWYAK = round(pvalue(m_noOil)[1], 4),
    b_ctrlFoss = round(coef(m_ctrl)[1], 4), p_ctrlFoss = round(pvalue(m_ctrl)[1], 4)
  )
})
print(econ_probe, width = 165)

cat("\n4C. Audit the 3 Significant Economic Effects (Pre-trends, Fossil Controls, Region x Year):\n")
check_econ_causal <- function(dv, tr, tr_lead) {
  m0 <- feols(as.formula(paste(dv, "~", tr, "| State + Year")), data = disc, vcov = ~State)
  m1 <- feols(as.formula(paste(dv, "~", tr, "| State + CensusRegion^Year")), data = disc, vcov = ~State)
  m2 <- feols(as.formula(paste(dv, "~", tr, "+ OilProd_pc_MMBtu + GasProd_pc_MMBtu + CoalProd_pc_MMBtu | State + Year")), data = disc, vcov = ~State)
  m3 <- feols(as.formula(paste(dv, "~", tr, "+ log_RGDPpc | State + Year")), data = disc, vcov = ~State)
  m_lead <- feols(as.formula(paste(dv, "~", tr_lead, "| State + Year")), data = disc, vcov = ~State)
  cat(sprintf("  %-24s ~ %-18s | TWFE=%.4f(p=%.4f) | RegYr=%.4f(p=%.4f) | +Foss=%.4f(p=%.4f) | +GDP=%.4f(p=%.4f) | LEAD=%.4f(p=%.4f)\n",
              dv, tr,
              coef(m0)[1], pvalue(m0)[1],
              coef(m1)[1], pvalue(m1)[1],
              coef(m2)[1], pvalue(m2)[1],
              coef(m3)[1], pvalue(m3)[1],
              coef(m_lead)[1], pvalue(m_lead)[1]))
}
disc <- disc %>% group_by(State) %>% mutate(EERS_lead1 = lead(EERS_target, 1)) %>% ungroup()
check_econ_causal("JobsPerCapita",          "Polarization_lag1", "Pol_lead1")
check_econ_causal("log_JobsPC",             "Polarization_lag1", "Pol_lead1")
check_econ_causal("Emp_Construction_Share", "Polarization_lag1", "Pol_lead1")
check_econ_causal("Emp_Mining_Share",       "EERS_target_lag1",  "EERS_lead1")
check_econ_causal("GDP_MiningExOG_Share",   "climate_irt_lag1",  "climate_irt_lead1")
check_econ_causal("Emp_Manufacturing_Share","climate_irt_lag1",  "climate_irt_lead1")

write.csv(econ_probe, file.path(out_dir, "hunt6_bakken_nd_audit.csv"), row.names = FALSE)

cat("\n==============================================================================\n")
cat("PROBE 5: STRESS-TESTING log_CI ~ Polarization_lag1 (b=+0.083, p=0.022)\n")
cat("==============================================================================\n")
ci_checks <- list(
  "TWFE bare"        = feols(log_CI ~ Polarization_lag1 + Ideology_lag1 | State + Year, data = disc, vcov = ~State),
  "TWFE + GDP"       = feols(log_CI ~ Polarization_lag1 + Ideology_lag1 + log_RGDPpc | State + Year, data = disc, vcov = ~State),
  "Region x Year FE" = feols(log_CI ~ Polarization_lag1 + Ideology_lag1 + log_RGDPpc | State + CensusRegion^Year, data = disc, vcov = ~State),
  "Div x Year FE"    = feols(log_CI ~ Polarization_lag1 + Ideology_lag1 + log_RGDPpc | State + CensusDivision^Year, data = disc, vcov = ~State),
  "Drop SD, ID"      = feols(log_CI ~ Polarization_lag1 + Ideology_lag1 + log_RGDPpc | State + Year, data = disc %>% filter(!State %in% c("SD", "ID")), vcov = ~State),
  "Drop SD, ID, NE"  = feols(log_CI ~ Polarization_lag1 + Ideology_lag1 + log_RGDPpc | State + Year, data = disc %>% filter(!State %in% c("SD", "ID", "NE")), vcov = ~State),
  "Pop-weighted"     = feols(log_CI ~ Polarization_lag1 + Ideology_lag1 + log_RGDPpc | State + Year, data = disc, weights = ~Pop_Thousands, vcov = ~State),
  "Control Coal+Gas" = feols(log_CI ~ Polarization_lag1 + Ideology_lag1 + log_RGDPpc + Gen_Coal_Share + Gen_Wind_Share | State + Year, data = disc, vcov = ~State),
  "LEAD Pol(t+1)"    = feols(log_CI ~ Pol_lead1 + Ideology_lag1 + log_RGDPpc | State + Year, data = disc, vcov = ~State),
  "LEAD Pol(t+2)"    = feols(log_CI ~ Pol_lead2 + Ideology_lag1 + log_RGDPpc | State + Year, data = disc, vcov = ~State)
)
for (nm in names(ci_checks)) {
  m <- ci_checks[[nm]]
  tr <- intersect(c("Polarization_lag1", "Pol_lead1", "Pol_lead2"), names(coef(m)))[1]
  cat(sprintf("  %-20s b=%8.4f  se=%6.4f  p=%.4f  (n=%d)\n", nm, coef(m)[tr], se(m)[tr], pvalue(m)[tr], nobs(m)))
}

cat("\n=== PASS 2 DEEP PROBES COMPLETE ===\n")
