#!/usr/bin/env Rscript
# AWH (APSR Win Hunt) - Step 1: Raw Data Audit (Descriptives First!)
# Inspects sample sizes, units, Kaya identity, missingness, distributions, outliers,
# treatment-covariate overlap (positivity), and exact baseline replication of thesis tables.

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(sandwich)
  library(lmtest)
})

options(scipen = 999)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
panel <- readRDS(file.path(repo_root, "awh/data_cache/master_panel.rds"))
orig_panel <- read.csv(file.path(repo_root, "awh/data_cache/repo_data/extra_history/panel_with_counts.csv"))

cat("====================================================================\n")
cat("AWH RAW DATA AUDIT — MASTER PANEL (50 states x 1998-2020, N = 1150)\n")
cat("====================================================================\n\n")

# 1. Exact Kaya Identity Verification: Real GDP vs Current GDP
kaya <- panel %>%
  mutate(
    log_EPC = log(EmissionsPerCapita_tCO2),
    log_CI  = log(CarbonIntensity_kg_per_MMBtu),
    log_EI  = log(EnergyIntensity_kBtu_per_2012USD),
    log_RGDPpc = log(RealGDPPerCapita_2012USD),
    log_CGDPpc = log(CurrentGDPPerCapita_USD),
    kaya_real_diff = log_EPC - (log_CI + log_EI + log_RGDPpc),
    kaya_curr_diff = log_EPC - (log_CI + log_EI + log_CGDPpc)
  )

cat("1. KAYA IDENTITY VERIFICATION:\n")
cat(sprintf("   Using REAL GDP (2012 chained $): mean diff = %.5f, SD = %.5f, cor = %.6f\n",
            mean(kaya$kaya_real_diff, na.rm=TRUE), sd(kaya$kaya_real_diff, na.rm=TRUE),
            cor(kaya$log_EPC, kaya$log_CI + kaya$log_EI + kaya$log_RGDPpc, use="complete.obs")))
cat(sprintf("   Using CURRENT GDP (nominal $):   mean diff = %.5f, SD = %.5f, cor = %.6f\n",
            mean(kaya$kaya_curr_diff, na.rm=TRUE), sd(kaya$kaya_curr_diff, na.rm=TRUE),
            cor(kaya$log_EPC, kaya$log_CI + kaya$log_EI + kaya$log_CGDPpc, use="complete.obs")))
cat("   -> NOTE: Thesis used Current GDP while EnergyIntensity used Real 2012 GDP!\n")
cat("   -> Wait: Check max absolute deviation from constant with Real GDP:\n")
cat(sprintf("      Range of kaya_real_diff: [%.5f, %.5f] (spread = %.5f)\n\n",
            min(kaya$kaya_real_diff, na.rm=TRUE), max(kaya$kaya_real_diff, na.rm=TRUE),
            diff(range(kaya$kaya_real_diff, na.rm=TRUE))))

# 2. Key Variable Summary Stats & Missingness (Discovery split vs Full metadata)
key_vars <- c(
  "EmissionsPerCapita_tCO2", "CarbonIntensity_kg_per_MMBtu", "EnergyIntensity_kBtu_per_2012USD",
  "RealGDPPerCapita_2012USD", "CurrentGDPPerCapita_USD", "Elec_CO2_pc", "NonElec_CO2_pc",
  "Elec_SO2_pc", "Elec_NOx_pc", "Elec_CarbonIntensity_t_per_MWh", "ElecPrice_cents_kWh",
  "Gen_Coal_Share", "Gen_Gas_Share", "Gen_Wind_Share", "Gen_Solar_Share", "Gen_WindSolar_Share",
  "Gen_Nuclear_Share", "Gen_Hydro_Share", "Gen_IPP_Share",
  "FossilProd_pc_MMBtu", "CoalProd_pc_MMBtu", "GasProd_pc_MMBtu", "OilProd_pc_MMBtu",
  "GDP_MiningOilGas_Share", "GDP_Manufacturing_Share", "UnionRate_BW",
  "Ideology", "Polarization", "Dems", "Reps", "UnifiedRep", "UnifiedDem", "SplitLegislature", "ChamberGap",
  "mass_econ_con_est", "mass_cult_con_est", "policy_updated_economic", "policy_updated_social",
  "climate_irt", "Pol_CleanBinaryCount_Balanced", "Pol_MandateCount", "Pol_IncentiveEffCount",
  "RPS_binding", "EERS_target", "GasTax", "UtilityDereg", "ACEEE_Score",
  "NREL_Wind_MeanCF", "NREL_Solar_MeanCF", "PctUrban_2010"
)

cat("2. UNIVARIATE SUMMARY & MISSINGNESS (DISCOVERY CORE: 40 states x 1998-2016, N=760):\n")
disc <- panel %>% filter(in_discovery)
sum_tbl <- map_dfr(key_vars, function(v) {
  x <- disc[[v]]
  tibble(
    var = v,
    n_obs = sum(!is.na(x)),
    n_na  = sum(is.na(x)),
    pct_zero = round(100 * mean(x == 0, na.rm = TRUE), 1),
    mean = round(mean(x, na.rm = TRUE), 3),
    sd   = round(sd(x, na.rm = TRUE), 3),
    p10  = round(quantile(x, 0.10, na.rm = TRUE), 3),
    med  = round(median(x, na.rm = TRUE), 3),
    p90  = round(quantile(x, 0.90, na.rm = TRUE), 3),
    max  = round(max(x, na.rm = TRUE), 3)
  )
})
print(sum_tbl, n = 60, width = 140)
write.csv(sum_tbl, file.path(repo_root, "awh/outputs/01_raw_descriptives_discovery.csv"), row.names = FALSE)

# 3. Check NonElec_CO2_raw_MMT for any negative/anomalous values
cat("\n3. ANOMALY CHECK (NonElec_CO2_raw_MMT < 0 or extreme outliers in discovery):\n")
neg_ne <- disc %>% filter(NonElec_CO2_raw_MMT <= 0)
cat("   Rows with NonElec_CO2_raw_MMT <= 0:", nrow(neg_ne), "\n")
if (nrow(neg_ne) > 0) print(neg_ne %>% select(State, Year, TotalCO2_SEDS_MMT, Elec_CO2_MMT, NonElec_CO2_raw_MMT))

cat("\n   Top 5 outlier states by Discovery Mean EmissionsPerCapita_tCO2:\n")
print(disc %>% group_by(State) %>% summarise(
  EPC = mean(EmissionsPerCapita_tCO2), CI = mean(CarbonIntensity_kg_per_MMBtu),
  EI = mean(EnergyIntensity_kBtu_per_2012USD), CoalShare = mean(Gen_Coal_Share),
  FossilProd_pc = mean(FossilProd_pc_MMBtu), Ideo = mean(Ideology, na.rm=T), Pol = mean(Polarization, na.rm=T)
) %>% arrange(desc(EPC)) %>% head(8))

cat("\n   Bottom 5 states by Discovery Mean EmissionsPerCapita_tCO2:\n")
print(disc %>% group_by(State) %>% summarise(
  EPC = mean(EmissionsPerCapita_tCO2), CI = mean(CarbonIntensity_kg_per_MMBtu),
  EI = mean(EnergyIntensity_kBtu_per_2012USD), CoalShare = mean(Gen_Coal_Share),
  FossilProd_pc = mean(FossilProd_pc_MMBtu), Ideo = mean(Ideology, na.rm=T), Pol = mean(Polarization, na.rm=T)
) %>% arrange(EPC) %>% head(8))

# 4. Positivity & Overlap Audit (Discovery Core)
cat("\n4. TREATMENT-COVARIATE OVERLAP (POSITIVITY CHECK IN DISCOVERY):\n")
cat("   Legislative Control x Utility Deregulation (state-years):\n")
print(table(LegControl = disc$LegControl, UtilityDereg = disc$UtilityDereg, useNA = "ifany"))

cat("\n   Legislative Control x High Fossil Producer (Base_FossilProd_pc > median):\n")
med_fp <- median(disc$Base_FossilProd_pc, na.rm = TRUE)
print(table(LegControl = disc$LegControl, HighFossil = disc$Base_FossilProd_pc > med_fp, useNA = "ifany"))

cat("\n   Legislative Control x High Wind Resource (NREL_Wind_MeanCF > median):\n")
med_wind <- median(disc$NREL_Wind_MeanCF, na.rm = TRUE)
print(table(LegControl = disc$LegControl, HighWind = disc$NREL_Wind_MeanCF > med_wind, useNA = "ifany"))

cat("\n   Within-State Party Control Transitions in Discovery (40 states, 1998-2016):\n")
trans <- disc %>%
  group_by(State) %>%
  summarise(
    ever_UR = any(UnifiedRep == 1, na.rm = TRUE),
    ever_UD = any(UnifiedDem == 1, na.rm = TRUE),
    ever_Split = any(SplitLegislature == 1, na.rm = TRUE),
    n_flips_UR = sum(FlipToUnifiedRep == 1, na.rm = TRUE),
    n_flips_UD = sum(FlipToUnifiedDem == 1, na.rm = TRUE),
    sd_Ideo = sd(Ideology, na.rm = TRUE),
    sd_Pol = sd(Polarization, na.rm = TRUE),
    .groups = "drop"
  )
cat("   States ever switching into UnifiedRep:", sum(trans$n_flips_UR > 0),
    "Total flips to UnifiedRep:", sum(trans$n_flips_UR), "\n")
cat("   States ever switching into UnifiedDem:", sum(trans$n_flips_UD > 0),
    "Total flips to UnifiedDem:", sum(trans$n_flips_UD), "\n")
cat("   States with both UR and non-UR years:", sum(trans$ever_UR & (trans$ever_UD | trans$ever_Split)), "\n")
cat("   List of states flipping to UnifiedRep by year (Discovery):\n")
print(disc %>% filter(FlipToUnifiedRep == 1) %>% select(Year, State, Ideology, Polarization) %>% arrange(Year, State), n = 40)

# 5. Exact Baseline Replication Check of Thesis (on original panel_with_counts.csv, full sample ONLY for verifying thesis claims)
cat("\n5. BASELINE AUDIT OF THESIS HEADLINE CLAIMS (on original panel_with_counts.csv):\n")
orig <- orig_panel %>%
  mutate(
    log_EPC = log(EmissionsPerCapita),
    log_CI  = log(CarbonIntensity),
    log_EI  = log(EnergyIntensity),
    log_GDP = log(GDPPerCapita)
  )

check_thesis_spec <- function(dv, rhs) {
  f <- as.formula(paste(dv, "~", rhs, "| State + Year"))
  m_reg <- feols(f, data = orig, vcov = ~Region)
  m_st  <- feols(f, data = orig, vcov = ~State)
  m_dk  <- feols(f, data = orig, vcov = "DK", panel.id = ~State + Year)
  t1 <- coeftable(m_reg); t2 <- coeftable(m_st); t3 <- coeftable(m_dk)
  tibble(
    DV = dv,
    Term = rownames(t1),
    Est = round(t1[, 1], 4),
    SE_4Region = round(t1[, 2], 4), p_4Region = round(t1[, 4], 4),
    SE_50State = round(t2[, 2], 4), p_50State = round(t2[, 4], 4),
    SE_DK      = round(t3[, 2], 4), p_DK      = round(t3[, 4], 4)
  ) %>% filter(!grepl("log_GDP", Term))
}

audit_res <- bind_rows(
  check_thesis_spec("log_EPC", "IdeologyLag1 + PolarizationLag1 + log_GDP"),
  check_thesis_spec("log_CI",  "IdeologyLag1 + PolarizationLag1 + log_GDP"),
  check_thesis_spec("log_EI",  "IdeologyLag1 + PolarizationLag1 + log_GDP"),
  check_thesis_spec("log_EPC", "DemsLag1 + RepsLag1 + I(HouseMajorityLag1==1 & SenateMajorityLag1==1) + log_GDP"),
  check_thesis_spec("RPS",     "IdeologyLag1 + PolarizationLag1 + log_GDP"),
  check_thesis_spec("EERS",    "IdeologyLag1 + PolarizationLag1 + log_GDP"),
  check_thesis_spec("GasTax",  "IdeologyLag1 + PolarizationLag1 + log_GDP")
)
print(audit_res, n = 30, width = 140)
write.csv(audit_res, file.path(repo_root, "awh/outputs/01_thesis_baseline_audit.csv"), row.names = FALSE)
