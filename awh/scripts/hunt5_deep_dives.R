#!/usr/bin/env Rscript
# AWH (APSR Win Hunt) - Hunter 5 Deep Dives & Robustness Checks (DISCOVERY ONLY)
# Strictly filters in_discovery == TRUE (40 states, 1998-2016, N = 760).

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 140)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir   <- file.path(repo_root, "awh/outputs")

raw_panel <- readRDS(file.path(repo_root, "awh/data_cache/master_panel.rds"))
disc <- raw_panel %>% filter(in_discovery == TRUE)
stopifnot(nrow(disc) == 760L, length(unique(disc$State)) == 40L, max(disc$Year) == 2016L, all(!disc$holdout_state))
rm(raw_panel)

# Construct exact 3-way decomposition of Electric CO2 per capita:
# ElecRetailCons_BBtu is in Billion BTU. 1 MWh = 3.4121416 MMBtu => 1 BBtu = 1000 / 3.4121416 MWh = 293.07107 MWh
disc <- disc %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    log_Total_CO2_pc      = log(EmissionsPerCapita_tCO2),
    log_Elec_CO2_pc       = log(Elec_CO2_pc),
    log_NonElec_CO2_pc    = log(NonElec_CO2_pc),
    log_RGDP_pc           = log(RealGDPPerCapita_2012USD),
    RetailSales_MWh       = ElecRetailCons_BBtu * (1000 / 3.4121416),
    Gen_to_Sales_Ratio    = Gen_Total_MWh / RetailSales_MWh, # >1 net exporter, <1 net importer
    NetImport_Share_pct   = 100 * (1 - Gen_Total_MWh / RetailSales_MWh),

    # EXACT 3-WAY IDENTITY: log_Elec_CO2_pc == comp1_CarbonInt + comp2_GenToSales + comp3_RetailDemand_pc
    comp1_log_CO2_per_MWh = log(Elec_CO2_mt / Gen_Total_MWh),
    comp2_log_GenToSales  = log(Gen_Total_MWh / RetailSales_MWh),
    comp3_log_Sales_pc    = log(RetailSales_MWh / (Pop_Thousands * 1e3)),
    identity_check        = log_Elec_CO2_pc - (comp1_log_CO2_per_MWh + comp2_log_GenToSales + comp3_log_Sales_pc),

    # Leads & lags of climate_irt (strictly within discovery 1998-2016)
    climate_irt_lead2 = lead(climate_irt, 2),
    climate_irt_lead1 = lead(climate_irt, 1),
    climate_irt_lag1_d = climate_irt_lag1,

    # Policy lags (within discovery)
    RPS_binding_lag1 = lag(RPS_binding, 1),
    EERS_target_lag1 = lag(EERS_target, 1),
    ACEEE_Score_lag1 = lag(ACEEE_Score, 1),
    GasTax_lag1 = lag(GasTax, 1),
    environment_ghg_cap_21_lag1 = lag(environment_ghg_cap_21, 1),
    w4_electric_decoupling_21_lag1 = lag(w4_electric_decoupling_21, 1),
    climate_action_plan_21_lag1 = lag(climate_action_plan_21, 1),
    w_ghg_targets_21_lag1 = lag(w_ghg_targets_21, 1),
    environment_ca_car_emissions_standards_21_lag1 = lag(environment_ca_car_emissions_standards_21, 1),
    environment_ca_car_lead2 = lead(environment_ca_car_emissions_standards_21, 2),
    environment_ca_car_lead1 = lead(environment_ca_car_emissions_standards_21, 1),
    environment_ca_car_lag2  = lag(environment_ca_car_emissions_standards_21, 2),

    # Local pollutants
    log_Elec_SO2_pc = log(Elec_SO2_pc),
    log_Elec_NOx_pc = log(Elec_NOx_pc),
    log_SO2_per_MWh = log(1000 * Elec_SO2_mt / Gen_Total_MWh),
    log_NOx_per_MWh = log(1000 * Elec_NOx_mt / Gen_Total_MWh),
    log_SO2_to_CO2  = log(1000 * Elec_SO2_mt / Elec_CO2_mt),
    log_NOx_to_CO2  = log(1000 * Elec_NOx_mt / Elec_CO2_mt)
  ) %>%
  ungroup()

cat("====================================================================\n")
cat("DEEP DIVE 1: EXACT 3-WAY DECOMPOSITION OF ELECTRIC CO2 (LEAKAGE TEST)\n")
cat("====================================================================\n")
cat("Max absolute identity error |log_Elec_CO2_pc - (comp1 + comp2 + comp3)|:",
    max(abs(disc$identity_check), na.rm = TRUE), "\n")
cat("Gen_to_Sales_Ratio summary in discovery (1.0 = self-sufficient, <1 = net importer):\n")
print(quantile(disc$Gen_to_Sales_Ratio, probs = c(0, 0.05, 0.1, 0.25, 0.5, 0.75, 0.9, 0.95, 1), na.rm = TRUE))

cat("\nStates with biggest drops in Gen_to_Sales_Ratio (1998-2000 vs 2014-2016) & climate_irt change:\n")
st_leak <- disc %>%
  group_by(State, CensusRegion, EverDeregulated) %>%
  summarise(
    G2S_early = mean(Gen_to_Sales_Ratio[Year %in% 1998:2000], na.rm = TRUE),
    G2S_late  = mean(Gen_to_Sales_Ratio[Year %in% 2014:2016], na.rm = TRUE),
    d_log_G2S = log(G2S_late / G2S_early),
    d_climate_irt = mean(climate_irt[Year %in% 2014:2016], na.rm = TRUE) - mean(climate_irt[Year %in% 1999:2001], na.rm = TRUE),
    d_log_ElecCO2 = log(mean(Elec_CO2_pc[Year %in% 2014:2016]) / mean(Elec_CO2_pc[Year %in% 1998:2000])),
    d_log_CI_MWh  = log(mean(Elec_CarbonIntensity_t_per_MWh[Year %in% 2014:2016]) / mean(Elec_CarbonIntensity_t_per_MWh[Year %in% 1998:2000])),
    d_log_Sales   = log(mean(RetailSales_MWh[Year %in% 2014:2016] / Pop_Thousands[Year %in% 2014:2016], na.rm = TRUE) /
                        mean(RetailSales_MWh[Year %in% 1998:2000] / Pop_Thousands[Year %in% 1998:2000], na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  arrange(d_log_G2S)
print(st_leak %>% head(12), n = 12)
cat("\nStates with biggest INCREASES in Gen_to_Sales_Ratio (net exporters gaining share):\n")
print(st_leak %>% tail(8), n = 8)

run_decomp <- function(dat, rhs_var, fe_str, label, weight_pop = FALSE) {
  dvs <- c("log_Elec_CO2_pc", "comp1_log_CO2_per_MWh", "comp2_log_GenToSales", "comp3_log_Sales_pc",
           "log_NonElec_CO2_pc", "Elec_CarbonIntensity_t_per_MWh", "ElecPrice_cents_kWh")
  map_dfr(dvs, function(dv) {
    fml <- as.formula(paste0(dv, " ~ ", rhs_var, " + log_RGDP_pc | ", fe_str))
    m <- if (weight_pop) {
      feols(fml, data = dat, weights = ~Pop_Thousands, vcov = ~State, notes = FALSE)
    } else {
      feols(fml, data = dat, vcov = ~State, notes = FALSE)
    }
    ct <- coeftable(m)
    tibble(Label = label, FE = fe_str, Term = rhs_var, DV = dv,
           Est = ct[rhs_var, 1], SE = ct[rhs_var, 2], p_val = ct[rhs_var, 4], N = nobs(m))
  })
}

# Restrict to complete cases for exact additive decomposition (2000-2016, N=680)
d_comp <- disc %>% filter(!is.na(climate_irt_lag1), !is.na(comp2_log_GenToSales))
d_comp_no_vtid <- d_comp %>% filter(!State %in% c("VT", "ID"))

dd1 <- bind_rows(
  run_decomp(d_comp, "climate_irt_lag1", "State + Year", "All40_Unw"),
  run_decomp(d_comp, "climate_irt_lag1", "State + CensusRegion^Year", "All40_Unw"),
  run_decomp(d_comp_no_vtid, "climate_irt_lag1", "State + Year", "NoVTID_Unw"),
  run_decomp(d_comp_no_vtid, "climate_irt_lag1", "State + CensusRegion^Year", "NoVTID_Unw"),
  run_decomp(d_comp, "climate_irt_lag1", "State + Year", "All40_PopWt", weight_pop = TRUE),
  run_decomp(d_comp, "climate_irt_lag1", "State + CensusRegion^Year", "All40_PopWt", weight_pop = TRUE),
  # Also with Ideology + Mass Opinion + UtilityDereg controls
  map_dfr(c("log_Elec_CO2_pc", "comp1_log_CO2_per_MWh", "comp2_log_GenToSales", "comp3_log_Sales_pc"), function(dv) {
    m <- feols(as.formula(paste0(dv, " ~ climate_irt_lag1 + Ideology_lag1 + mass_econ_con_lag1 + UtilityDereg + log_RGDP_pc | State + CensusRegion^Year")),
               data = d_comp_no_vtid, vcov = ~State, notes = FALSE)
    ct <- coeftable(m)
    tibble(Label = "NoVTID_FullCtrls", FE = "State + CensusRegion^Year", Term = "climate_irt_lag1", DV = dv,
           Est = ct["climate_irt_lag1", 1], SE = ct["climate_irt_lag1", 2], p_val = ct["climate_irt_lag1", 4], N = nobs(m))
  }),
  # Also with State-specific linear time trends!
  map_dfr(c("log_Elec_CO2_pc", "comp1_log_CO2_per_MWh", "comp2_log_GenToSales", "comp3_log_Sales_pc"), function(dv) {
    m <- feols(as.formula(paste0(dv, " ~ climate_irt_lag1 + log_RGDP_pc | State[Year] + Year")),
               data = d_comp_no_vtid, vcov = ~State, notes = FALSE)
    ct <- coeftable(m)
    tibble(Label = "NoVTID_StateTrends", FE = "State[Year] + Year", Term = "climate_irt_lag1", DV = dv,
           Est = ct["climate_irt_lag1", 1], SE = ct["climate_irt_lag1", 2], p_val = ct["climate_irt_lag1", 4], N = nobs(m))
  })
)

cat("\nExact 3-Way Decomposition of climate_irt_lag1 -> log(Elec_CO2_pc):\n")
print(dd1 %>% mutate(across(c(Est, SE, p_val), ~round(.x, 4))), n = 60)
write.csv(dd1, file.path(out_dir, "hunt5_deep1_leakage_decomp.csv"), row.names = FALSE)

# Policy-by-policy 3-way decomposition (excluding VT & ID so intensity isn't distorted by VT!)
pol_decomp <- bind_rows(lapply(c("RPS_binding_lag1", "EERS_target_lag1", "environment_ghg_cap_21_lag1",
                                 "ACEEE_Score_lag1", "w4_electric_decoupling_21_lag1", "climate_action_plan_21_lag1",
                                 "w_ghg_targets_21_lag1", "UtilityDereg"), function(p) {
  bind_rows(
    run_decomp(disc %>% filter(!State %in% c("VT", "ID")), p, "State + Year", "NoVTID"),
    run_decomp(disc %>% filter(!State %in% c("VT", "ID")), p, "State + CensusRegion^Year", "NoVTID")
  )
}))
cat("\nPolicy-by-Policy 3-Way Decomposition (NoVTID, State + CensusRegion^Year):\n")
print(pol_decomp %>%
  filter(FE == "State + CensusRegion^Year", DV %in% c("log_Elec_CO2_pc", "comp1_log_CO2_per_MWh", "comp2_log_GenToSales", "comp3_log_Sales_pc", "ElecPrice_cents_kWh")) %>%
  select(Term, DV, Est, SE, p_val, N) %>%
  mutate(across(c(Est, SE, p_val), ~round(.x, 4))), n = 50)
write.csv(pol_decomp, file.path(out_dir, "hunt5_deep1_policy_3way.csv"), row.names = FALSE)

# Leave-one-state-out jackknife for comp2_log_GenToSales and comp3_log_Sales_pc (NoVTID, Region^Year)
cat("\nLOSO Jackknife for climate_irt_lag1 -> comp2_log_GenToSales (Leakage) & comp3_log_Sales_pc (Demand) [Region^Year]:\n")
loso_leak <- map_dfr(unique(d_comp$State), function(st) {
  m2 <- feols(comp2_log_GenToSales ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year,
              data = d_comp %>% filter(State != st), vcov = ~State, notes = FALSE)
  m3 <- feols(comp3_log_Sales_pc ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year,
              data = d_comp %>% filter(State != st), vcov = ~State, notes = FALSE)
  tibble(Dropped = st,
         Leak_Est = coeftable(m2)["climate_irt_lag1", 1], Leak_p = coeftable(m2)["climate_irt_lag1", 4],
         Dem_Est  = coeftable(m3)["climate_irt_lag1", 1], Dem_p  = coeftable(m3)["climate_irt_lag1", 4])
})
cat(sprintf("  Leakage (comp2) Est range: [%.4f, %.4f], p range: [%.4f, %.4f]\n",
            min(loso_leak$Leak_Est), max(loso_leak$Leak_Est), min(loso_leak$Leak_p), max(loso_leak$Leak_p)))
cat(sprintf("  Demand  (comp3) Est range: [%.4f, %.4f], p range: [%.4f, %.4f]\n",
            min(loso_leak$Dem_Est), max(loso_leak$Dem_Est), min(loso_leak$Dem_p), max(loso_leak$Dem_p)))
print(loso_leak %>% arrange(desc(Leak_p)) %>% head(5))

# Pre-trend / Lead-Lag test for climate_irt on comp1, comp2, comp3 (NoVTID)
cat("\nLead-Lag Pre-Trend Check for climate_irt (NoVTID, State + CensusRegion^Year):\n")
for (dv in c("log_Elec_CO2_pc", "comp1_log_CO2_per_MWh", "comp2_log_GenToSales", "comp3_log_Sales_pc")) {
  m <- feols(as.formula(paste0(dv, " ~ climate_irt_lead2 + climate_irt_lead1 + climate_irt + climate_irt_lag1 + climate_irt_lag2 + log_RGDP_pc | State + CensusRegion^Year")),
             data = disc %>% filter(!State %in% c("VT", "ID")), vcov = ~State, notes = FALSE)
  ct <- coeftable(m)
  cat(sprintf("  DV = %s (N=%d):\n", dv, nobs(m)))
  print(round(ct[grep("climate_irt", rownames(ct)), , drop = FALSE], 4))
}

# ==============================================================================
# DEEP DIVE 2: INSTITUTIONAL GATEKEEPING — RPS x DEREGULATION vs WIND GEOGRAPHY
# ==============================================================================
cat("\n====================================================================\n")
cat("DEEP DIVE 2: RPS x EVER-DEREGULATED vs WIND GEOGRAPHY CONFOUNDER\n")
cat("====================================================================\n")

# Check overlap of EverDeregulated x NREL_Wind_MeanCF
cat("Descriptive check: Wind potential & Wind share by EverDeregulated:\n")
print(disc %>%
  group_by(State, EverDeregulated, CensusRegion) %>%
  summarise(
    Wind_CF = first(NREL_Wind_MeanCF),
    RPS_2016 = RPS_binding[Year == 2016],
    Wind_1998 = Gen_Wind_Share[Year == 1998],
    Wind_2016 = Gen_Wind_Share[Year == 2016],
    Solar_2016 = Gen_Solar_Share[Year == 2016],
    .groups = "drop"
  ) %>%
  arrange(desc(EverDeregulated), desc(RPS_2016)), n = 40)

d_wind <- disc %>% filter(!is.na(NREL_Wind_MeanCF)) %>% # excludes AK (missing NREL)
  mutate(WindCF_z = as.numeric(scale(NREL_Wind_MeanCF)),
         SolarCF_z = as.numeric(scale(NREL_Solar_MeanCF)),
         Urban_z = as.numeric(scale(PctUrban_2010)))

dd2_specs <- list(
  "1_Base_RPS_x_Dereg"         = "RPS_binding * EverDeregulated + log_RGDP_pc",
  "2_Plus_RPS_x_WindCF"        = "RPS_binding * EverDeregulated + RPS_binding:WindCF_z + log_RGDP_pc",
  "3_Plus_RPS_x_WindSolarUrb"  = "RPS_binding * EverDeregulated + RPS_binding:WindCF_z + RPS_binding:SolarCF_z + RPS_binding:Urban_z + log_RGDP_pc",
  "4_RPS_Lag1_x_Dereg_WindCF"  = "RPS_binding_lag1 * EverDeregulated + RPS_binding_lag1:WindCF_z + log_RGDP_pc",
  "5_RPS_Ord_x_Dereg_WindCF"   = "w4_environment_state_rps_21 * EverDeregulated + w4_environment_state_rps_21:WindCF_z + log_RGDP_pc",
  "6_Irt_x_Dereg_WindCF"       = "climate_irt_lag1 * EverDeregulated + climate_irt_lag1:WindCF_z + log_RGDP_pc"
)

dd2_rows <- list()
for (fe in c("State + Year", "State + CensusRegion^Year")) {
  for (dv in c("Gen_WindSolar_Share", "Gen_Wind_Share", "Gen_Solar_Share", "Elec_CarbonIntensity_t_per_MWh", "comp2_log_GenToSales")) {
    for (sp in names(dd2_specs)) {
      m <- feols(as.formula(paste0(dv, " ~ ", dd2_specs[[sp]], " | ", fe)), data = d_wind, vcov = ~State, notes = FALSE)
      ct <- coeftable(m)
      dd2_rows[[length(dd2_rows) + 1]] <- tibble(
        FE = fe, DV = dv, Spec = sp, Term = rownames(ct),
        Est = ct[, 1], SE = ct[, 2], p_val = ct[, 4], N = nobs(m)
      ) %>% filter(!grepl("log_RGDP", Term))
    }
  }
}
dd2_res <- bind_rows(dd2_rows)
write.csv(dd2_res, file.path(out_dir, "hunt5_deep2_rps_dereg_vs_wind.csv"), row.names = FALSE)

cat("\nKey Deep Dive 2 Results (Gen_WindSolar_Share & Gen_Wind_Share & Gen_Solar_Share):\n")
print(dd2_res %>%
  filter(DV %in% c("Gen_WindSolar_Share", "Gen_Wind_Share", "Gen_Solar_Share"),
         Spec %in% c("1_Base_RPS_x_Dereg", "2_Plus_RPS_x_WindCF", "3_Plus_RPS_x_WindSolarUrb", "6_Irt_x_Dereg_WindCF")) %>%
  mutate(across(c(Est, SE, p_val), ~round(.x, 4))), n = 80)

# ==============================================================================
# DEEP DIVE 3: LOCAL POLLUTANTS (NoCAVTID) + CA CAR STANDARDS + GHG_STANDARDS CHECK
# ==============================================================================
cat("\n====================================================================\n")
cat("DEEP DIVE 3: SO2/NOx ROBUSTNESS, CA CAR STANDARDS, & GHG_STANDARDS\n")
cat("====================================================================\n")

m2_csv <- read.csv(file.path(out_dir, "hunt5_m2_co2_vs_so2_nox.csv"))
cat("Module 2 Robustness (NoCAVTID_GDP — excluding CA, VT, ID):\n")
print(as_tibble(m2_csv) %>%
  filter(Label == "NoCAVTID_GDP") %>%
  select(FE, Term, DV, Est, SE, p_val) %>%
  mutate(across(c(Est, SE, p_val), ~round(.x, 4))), n = 70)

cat("\nCA Car Emissions Standards -> log_NonElec_CO2_pc (State + Year vs Region^Year + Pre-Trends + LOSO):\n")
for (fe in c("State + Year", "State + CensusRegion^Year")) {
  m_ca <- feols(as.formula(paste0("log_NonElec_CO2_pc ~ environment_ca_car_emissions_standards_21_lag1 + log_RGDP_pc | ", fe)),
                data = disc, vcov = ~State, notes = FALSE)
  cat(sprintf("  [%s] Lag1 Est = %.4f (SE = %.4f, p = %.4f, N = %d)\n",
              fe, coeftable(m_ca)[1,1], coeftable(m_ca)[1,2], coeftable(m_ca)[1,4], nobs(m_ca)))
  m_ca_ll <- feols(as.formula(paste0("log_NonElec_CO2_pc ~ environment_ca_car_lead2 + environment_ca_car_lead1 + environment_ca_car_emissions_standards_21 + environment_ca_car_emissions_standards_21_lag1 + environment_ca_car_lag2 + log_RGDP_pc | ", fe)),
                   data = disc, vcov = ~State, notes = FALSE)
  cat(sprintf("  [%s] Lead-Lag:\n", fe))
  print(round(coeftable(m_ca_ll)[1:5, ], 4))
}

cat("\nWhich 4 states changed ghg_standards_21 in discovery?\n")
print(disc %>% group_by(State) %>% filter(any(ghg_standards_21 > 0, na.rm = TRUE)) %>%
  summarise(first_yr = min(Year[ghg_standards_21 > 0]), n_yrs = sum(ghg_standards_21 > 0)))

cat("\nCheck GasTax_Hike_1c under State + CensusRegion^Year:\n")
m4_csv <- read.csv(file.path(out_dir, "hunt5_m4_gastax_mechanism.csv"))
print(m4_csv %>%
  filter(FE == "State + CensusRegion^Year", DV == "GasTax_Hike_1c",
         Label %in% c("Ideo_Pol_GDP", "Ideo_Pol_Mass", "Control_Pol_GDP")) %>%
  select(Label, Term, Est, SE, p_val, N) %>%
  mutate(across(c(Est, SE, p_val), ~round(.x, 4))))
