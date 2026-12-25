#!/usr/bin/env Rscript
# AWH (APSR Win Hunt) - Hunter 5: Mechanisms & Disaggregated Outcomes
# STRICT HOLDOUT COMPLIANCE: Uses ONLY in_discovery == TRUE (40 states, 1998-2016, N = 760).

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 140)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir   <- file.path(repo_root, "awh/outputs")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 0. LOAD & ENFORCE STRICT DISCOVERY FILTER
# ------------------------------------------------------------------------------
raw_panel <- readRDS(file.path(repo_root, "awh/data_cache/master_panel.rds"))
disc <- raw_panel %>% filter(in_discovery == TRUE)

stopifnot(
  nrow(disc) == 760L,
  length(unique(disc$State)) == 40L,
  min(disc$Year) == 1998L,
  max(disc$Year) == 2016L,
  all(!disc$holdout_state),
  all(!disc$holdout_wave)
)
rm(raw_panel) # ensure holdout rows are completely out of memory

cat("====================================================================\n")
cat("HUNTER 5: MECHANISMS & DISAGGREGATED OUTCOMES (DISCOVERY ONLY)\n")
cat(sprintf("N = %d | States = %d | Years = %d-%d\n",
            nrow(disc), n_distinct(disc$State), min(disc$Year), max(disc$Year)))
cat("====================================================================\n\n")

# Construct derived outcomes & discovery-internal lags
# Note: Texas nominal gas tax was $0.20/gal constantly 1991-2020; check if TX matches other flat states!
tx_gt <- disc %>% filter(State == "TX") %>% select(Year, TX_GasTax = GasTax)

disc <- disc %>%
  left_join(tx_gt, by = "Year") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    # Core log outcomes
    log_Total_CO2_pc   = log(EmissionsPerCapita_tCO2),
    log_Elec_CO2_pc    = log(Elec_CO2_pc),
    log_NonElec_CO2_pc = log(NonElec_CO2_pc),
    Elec_Share_CO2     = 100 * Elec_CO2_MMT / TotalCO2_SEDS_MMT,
    log_CI             = log(CarbonIntensity_kg_per_MMBtu),
    log_EI             = log(EnergyIntensity_kBtu_per_2012USD),
    log_RGDP_pc        = log(RealGDPPerCapita_2012USD),

    # Exact decomposition of log_Elec_CO2_pc = log(Elec_CO2/Gen_Total) + log(Gen_Total/Pop)
    Gen_Total_MWh_pc       = Gen_Total_MWh / (Pop_Thousands * 1e3),
    log_Gen_Total_pc       = log(Gen_Total_MWh_pc),
    log_Elec_CO2_per_MWh   = log(Elec_CarbonIntensity_t_per_MWh),
    ElecRetailCons_pc      = ElecRetailCons_BBtu / Pop_Thousands,
    log_ElecRetailCons_pc  = ifelse(!is.na(ElecRetailCons_pc) & ElecRetailCons_pc > 0, log(ElecRetailCons_pc), NA_real_),

    # Local pollutants (SO2 & NOx)
    log_Elec_SO2_pc        = log(Elec_SO2_pc),
    log_Elec_NOx_pc        = log(Elec_NOx_pc),
    Elec_SO2_kg_per_MWh    = 1000 * Elec_SO2_mt / Gen_Total_MWh,
    Elec_NOx_kg_per_MWh    = 1000 * Elec_NOx_mt / Gen_Total_MWh,
    log_Elec_SO2_per_MWh   = log(Elec_SO2_kg_per_MWh),
    log_Elec_NOx_per_MWh   = log(Elec_NOx_kg_per_MWh),
    log_SO2_to_CO2         = log(1000 * Elec_SO2_mt / Elec_CO2_mt),
    log_NOx_to_CO2         = log(1000 * Elec_NOx_mt / Elec_CO2_mt),

    # Utility vs IPP
    Util_CO2_pc            = Util_CO2_mt / (Pop_Thousands * 1e3),
    IPP_CO2_pc_raw         = IPP_CO2_mt / (Pop_Thousands * 1e3),
    IPP_CO2_pc_zero        = replace_na(IPP_CO2_mt, 0) / (Pop_Thousands * 1e3),
    log_Util_CO2_pc        = ifelse(!is.na(Util_CO2_pc) & Util_CO2_pc > 0, log(Util_CO2_pc), NA_real_),
    asinh_Util_CO2_pc      = asinh(replace_na(Util_CO2_pc, 0)),
    log_IPP_CO2_pc_pos     = ifelse(!is.na(IPP_CO2_pc_raw) & IPP_CO2_pc_raw > 0, log(IPP_CO2_pc_raw), NA_real_),
    asinh_IPP_CO2_pc       = asinh(IPP_CO2_pc_zero),
    IPP_CO2_Share_pct      = 100 * replace_na(IPP_CO2_mt, 0) / Elec_CO2_mt,

    # Gas Tax nominal reconstruction & erosion indicators (using TX constant $0.20 nominal tax as exact deflator)
    CPI_Deflator_from_TX   = 0.20 / TX_GasTax, # ~0.678 in 1998 -> 1.036 in 2016
    Nominal_GasTax_est     = GasTax * CPI_Deflator_from_TX,
    log_GasTax             = log(GasTax),
    d_GasTax               = GasTax - lag(GasTax, 1),
    d_Nominal_GasTax       = Nominal_GasTax_est - lag(Nominal_GasTax_est, 1),
    GasTax_Hike_05c        = as.integer(!is.na(d_Nominal_GasTax) & d_Nominal_GasTax >= 0.005),
    GasTax_Hike_1c         = as.integer(!is.na(d_Nominal_GasTax) & d_Nominal_GasTax >= 0.010),
    GasTax_Cut_05c         = as.integer(!is.na(d_Nominal_GasTax) & d_Nominal_GasTax <= -0.005),
    GasTax_Flat            = as.integer(!is.na(d_Nominal_GasTax) & abs(d_Nominal_GasTax) < 0.005),

    # Additional discovery-internal lags
    ChamberGap_lag1        = lag(ChamberGap, 1),
    GasTax_lag1            = lag(GasTax, 1),
    RPS_binding_lag1       = lag(RPS_binding, 1),
    EERS_target_lag1       = lag(EERS_target, 1),
    UtilityDereg_lag1      = lag(UtilityDereg, 1),
    ACEEE_Score_lag1       = lag(ACEEE_Score, 1),
    environment_ghg_cap_21_lag1 = lag(environment_ghg_cap_21, 1),
    w4_environment_state_rps_21_lag1 = lag(w4_environment_state_rps_21, 1),
    w4_electric_decoupling_21_lag1 = lag(w4_electric_decoupling_21, 1),
    w4_gas_decoupling_21_lag1 = lag(w4_gas_decoupling_21, 1),
    netmeter_yearadopted_21_lag1 = lag(netmeter_yearadopted_21, 1),
    environment_ca_car_emissions_standards_21_lag1 = lag(environment_ca_car_emissions_standards_21, 1),
    climate_action_plan_21_lag1 = lag(climate_action_plan_21, 1),
    ghg_standards_21_lag1 = lag(ghg_standards_21, 1),
    w_ghg_targets_21_lag1 = lag(w_ghg_targets_21, 1),
    fgd_21_lag1 = lag(fgd_21, 1),
    w_ee_21_lag1 = lag(w_ee_21, 1),
    environment_publicbenefit_funds_21_lag1 = lag(environment_publicbenefit_funds_21, 1)
  ) %>%
  ungroup()

# Baseline ideology terciles (1998-2000) for descriptive plots/tables
st_terc <- disc %>%
  distinct(State, Base_Ideology) %>%
  mutate(Base_Ideo_Group = ntile(Base_Ideology, 3),
         Base_Ideo_Label = recode(Base_Ideo_Group, `1` = "Blue (1998-00)", `2` = "Purple (1998-00)", `3` = "Red (1998-00)"))
disc <- disc %>% left_join(st_terc %>% select(State, Base_Ideo_Label), by = "State")

# Helper function to run TWFE and extract tidy coefficients
run_twfe <- function(data, dv, rhs, fe = "State + Year", keep_pattern = NULL, label = "") {
  fml <- as.formula(paste0(dv, " ~ ", rhs, " | ", fe))
  m <- tryCatch(feols(fml, data = data, vcov = ~State, notes = FALSE), error = function(e) NULL)
  if (is.null(m)) return(tibble())
  ct <- coeftable(m)
  if (is.null(ct) || nrow(ct) == 0) return(tibble())
  res <- tibble(
    Label = label,
    DV = dv,
    FE = fe,
    Term = rownames(ct),
    Est = ct[, 1],
    SE = ct[, 2],
    t_stat = ct[, 3],
    p_val = ct[, 4],
    N = nobs(m),
    R2_within = tryCatch(as.numeric(fitstat(m, "wr2")[[1]]), error = function(e) NA_real_)
  )
  if (!is.null(keep_pattern)) {
    res <- res %>% filter(grepl(keep_pattern, Term))
  }
  res
}

# ==============================================================================
# MODULE 1: ELECTRIC CO2 vs NON-ELECTRIC CO2
# ==============================================================================
cat("--------------------------------------------------------------------\n")
cat("MODULE 1: ELECTRIC CO2 vs NON-ELECTRIC CO2\n")
cat("--------------------------------------------------------------------\n")

# Descriptive trajectories by 1998-2000 baseline partisan group
m1_desc <- disc %>%
  filter(Year %in% c(1998, 2005, 2010, 2016)) %>%
  group_by(Base_Ideo_Label, Year) %>%
  summarise(
    n_st = n(),
    Elec_CO2_pc = mean(Elec_CO2_pc),
    NonElec_CO2_pc = mean(NonElec_CO2_pc),
    Elec_Share_CO2 = mean(Elec_Share_CO2),
    Elec_CI = mean(Elec_CarbonIntensity_t_per_MWh),
    .groups = "drop"
  )
print(m1_desc, n = 20)

# Regressions across predictors, outcomes, and FE specs
m1_dvs <- c("log_Total_CO2_pc", "log_Elec_CO2_pc", "log_NonElec_CO2_pc",
            "Elec_CO2_pc", "NonElec_CO2_pc", "Elec_Share_CO2",
            "log_Elec_CO2_per_MWh", "log_Gen_Total_pc")
m1_preds <- c("climate_irt_lag1", "Ideology_lag1", "Polarization_lag1", "UnifiedRep_lag1",
              "RPS_binding", "EERS_target", "GasTax")
m1_fes <- c("State + Year", "State + CensusRegion^Year")

m1_rows <- list()
for (fe in m1_fes) {
  for (dv in m1_dvs) {
    for (p in m1_preds) {
      # Uncontrolled TWFE
      m1_rows[[length(m1_rows) + 1]] <- run_twfe(disc, dv, p, fe, label = "Uncontrolled")
      # GDP-controlled TWFE
      m1_rows[[length(m1_rows) + 1]] <- run_twfe(disc, dv, paste(p, "+ log_RGDP_pc"), fe,
                                                 keep_pattern = paste0("^", p, "$"), label = "Ctrl_GDP")
    }
    # Joint Ideology + Polarization
    m1_rows[[length(m1_rows) + 1]] <- run_twfe(disc, dv, "Ideology_lag1 + Polarization_lag1 + log_RGDP_pc",
                                               fe, keep_pattern = "Ideology_lag1|Polarization_lag1", label = "Joint_IdeoPol_GDP")
    # Robustness excluding VT and ID (tiny electric CO2 denominators)
    if (dv %in% c("log_Elec_CO2_pc", "log_NonElec_CO2_pc")) {
      disc_no_vtid <- disc %>% filter(!State %in% c("VT", "ID"))
      for (p in c("climate_irt_lag1", "Ideology_lag1", "Polarization_lag1", "UnifiedRep_lag1", "RPS_binding", "EERS_target", "GasTax")) {
        m1_rows[[length(m1_rows) + 1]] <- run_twfe(disc_no_vtid, dv, paste(p, "+ log_RGDP_pc"), fe,
                                                   keep_pattern = paste0("^", p, "$"), label = "NoVTID_GDP")
      }
    }
  }
}
m1_res <- bind_rows(m1_rows)
write.csv(m1_res, file.path(out_dir, "hunt5_m1_elec_vs_nonelec.csv"), row.names = FALSE)

cat("\nKey Module 1 Results (Ctrl_GDP, State + Year vs State + Region^Year):\n")
print(m1_res %>%
  filter(Label == "Ctrl_GDP", DV %in% c("log_Total_CO2_pc", "log_Elec_CO2_pc", "log_NonElec_CO2_pc", "log_Elec_CO2_per_MWh", "log_Gen_Total_pc")) %>%
  select(FE, Term, DV, Est, SE, p_val, N) %>%
  mutate(across(c(Est, SE, p_val), ~round(.x, 4))), n = 80)

cat("\nModule 1 Robustness (Excl VT & ID, log_Elec_CO2_pc vs log_NonElec_CO2_pc):\n")
print(m1_res %>%
  filter(Label == "NoVTID_GDP") %>%
  select(FE, Term, DV, Est, SE, p_val, N) %>%
  mutate(across(c(Est, SE, p_val), ~round(.x, 4))), n = 40)

# ==============================================================================
# MODULE 2: GLOBAL PUBLIC GOOD (CO2) vs LOCAL AIR POLLUTANTS (SO2 & NOx)
# ==============================================================================
cat("\n--------------------------------------------------------------------\n")
cat("MODULE 2: GLOBAL CO2 vs LOCAL AIR POLLUTANTS (SO2 & NOx)\n")
cat("--------------------------------------------------------------------\n")

m2_desc <- disc %>%
  filter(Year %in% c(1998, 2005, 2010, 2016)) %>%
  group_by(Base_Ideo_Label, Year) %>%
  summarise(
    Elec_CO2_pc = mean(Elec_CO2_pc),
    Elec_SO2_pc = mean(Elec_SO2_pc),
    Elec_NOx_pc = mean(Elec_NOx_pc),
    CO2_MWh = mean(Elec_CarbonIntensity_t_per_MWh),
    SO2_MWh = mean(Elec_SO2_kg_per_MWh),
    NOx_MWh = mean(Elec_NOx_kg_per_MWh),
    .groups = "drop"
  )
print(m2_desc, n = 20)

m2_dvs <- c("log_Elec_CO2_pc", "log_Elec_SO2_pc", "log_Elec_NOx_pc",
            "log_Elec_CO2_per_MWh", "log_Elec_SO2_per_MWh", "log_Elec_NOx_per_MWh",
            "Elec_CarbonIntensity_t_per_MWh", "Elec_SO2_kg_per_MWh", "Elec_NOx_kg_per_MWh",
            "log_SO2_to_CO2", "log_NOx_to_CO2")
m2_preds <- c("climate_irt_lag1", "Ideology_lag1", "Polarization_lag1", "UnifiedRep_lag1", "RPS_binding", "environment_ghg_cap_21")

m2_rows <- list()
for (fe in m1_fes) {
  for (dv in m2_dvs) {
    for (p in m2_preds) {
      m2_rows[[length(m2_rows) + 1]] <- run_twfe(disc, dv, paste(p, "+ log_RGDP_pc"), fe,
                                                 keep_pattern = paste0("^", p, "$"), label = "Ctrl_GDP")
      m2_rows[[length(m2_rows) + 1]] <- run_twfe(disc, dv, p, fe, label = "Uncontrolled")
    }
    m2_rows[[length(m2_rows) + 1]] <- run_twfe(disc, dv, "Ideology_lag1 + Polarization_lag1 + log_RGDP_pc",
                                               fe, keep_pattern = "Ideology_lag1|Polarization_lag1", label = "Joint_IdeoPol_GDP")
  }
}
# Sensitivity excluding tiny SO2/CO2 states (CA, VT, ID)
disc_m2_rob <- disc %>% filter(!State %in% c("CA", "VT", "ID"))
for (fe in m1_fes) {
  for (dv in c("log_Elec_CO2_pc", "log_Elec_SO2_pc", "log_Elec_NOx_pc", "log_Elec_CO2_per_MWh", "log_Elec_SO2_per_MWh", "log_Elec_NOx_per_MWh", "log_SO2_to_CO2", "log_NOx_to_CO2")) {
    for (p in c("climate_irt_lag1", "Ideology_lag1", "Polarization_lag1", "UnifiedRep_lag1")) {
      m2_rows[[length(m2_rows) + 1]] <- run_twfe(disc_m2_rob, dv, paste(p, "+ log_RGDP_pc"), fe,
                                                 keep_pattern = paste0("^", p, "$"), label = "NoCAVTID_GDP")
    }
  }
}
m2_res <- bind_rows(m2_rows)
write.csv(m2_res, file.path(out_dir, "hunt5_m2_co2_vs_so2_nox.csv"), row.names = FALSE)

cat("\nKey Module 2 Results (Ctrl_GDP, per-capita & per-MWh & abatement ratios):\n")
print(m2_res %>%
  filter(Label == "Ctrl_GDP", Term %in% c("climate_irt_lag1", "Ideology_lag1", "Polarization_lag1", "UnifiedRep_lag1", "RPS_binding")) %>%
  select(FE, Term, DV, Est, SE, p_val) %>%
  mutate(across(c(Est, SE, p_val), ~round(.x, 4))), n = 90)

# ==============================================================================
# MODULE 3: REGULATED UTILITIES vs MERCHANT IPPs
# ==============================================================================
cat("\n--------------------------------------------------------------------\n")
cat("MODULE 3: REGULATED UTILITIES vs MERCHANT IPPs\n")
cat("--------------------------------------------------------------------\n")

# Check divestiture timeline: how much does IPP_CO2_Share jump in 1998-2002 vs 2003-2016?
m3_divest <- disc %>%
  group_by(EverDeregulated, Year) %>%
  summarise(
    n_st = n(),
    Util_CO2_pc = mean(Util_CO2_pc, na.rm = TRUE),
    IPP_CO2_pc = mean(IPP_CO2_pc_zero, na.rm = TRUE),
    IPP_CO2_Share_pct = mean(IPP_CO2_Share_pct, na.rm = TRUE),
    Gen_IPP_Share = mean(Gen_IPP_Share, na.rm = TRUE),
    Elec_CO2_pc = mean(Elec_CO2_pc, na.rm = TRUE),
    .groups = "drop"
  )
cat("Utility vs IPP trajectories by EverDeregulated (1998, 2002, 2008, 2016):\n")
print(m3_divest %>% filter(Year %in% c(1998, 2000, 2002, 2005, 2010, 2016)), n = 20)

m3_dvs <- c("log_Util_CO2_pc", "asinh_Util_CO2_pc", "log_IPP_CO2_pc_pos", "asinh_IPP_CO2_pc",
            "IPP_CO2_Share_pct", "Gen_IPP_Share", "log_Elec_CO2_pc", "Elec_CarbonIntensity_t_per_MWh")
m3_preds <- c("climate_irt_lag1", "RPS_binding", "Ideology_lag1", "UnifiedRep_lag1", "Polarization_lag1", "UtilityDereg")

m3_rows <- list()
samples_m3 <- list(
  "All_1998_2016"    = disc,
  "PostDivest_03_16" = disc %>% filter(Year >= 2003),
  "Regulated_Only"   = disc %>% filter(EverDeregulated == 0),
  "Deregulated_Only" = disc %>% filter(EverDeregulated == 1),
  "Dereg_Post03"     = disc %>% filter(EverDeregulated == 1, Year >= 2003)
)

for (sname in names(samples_m3)) {
  sdat <- samples_m3[[sname]]
  for (fe in m1_fes) {
    for (dv in m3_dvs) {
      for (p in m3_preds) {
        if (p == "UtilityDereg" && sname %in% c("Regulated_Only", "Dereg_Post03")) next
        m3_rows[[length(m3_rows) + 1]] <- run_twfe(sdat, dv, paste(p, "+ log_RGDP_pc"), fe,
                                                   keep_pattern = paste0("^", p, "$"), label = sname)
      }
    }
  }
}

# Formal interaction test: Does climate_irt / RPS / Ideology work differently in Deregulated vs Regulated states?
for (fe in m1_fes) {
  for (dv in c("log_Elec_CO2_pc", "Elec_CarbonIntensity_t_per_MWh", "Gen_Coal_Share", "Gen_Gas_Share", "Gen_WindSolar_Share")) {
    for (p in c("climate_irt_lag1", "RPS_binding", "Ideology_lag1", "UnifiedRep_lag1")) {
      m3_rows[[length(m3_rows) + 1]] <- run_twfe(disc, dv, paste0(p, " * EverDeregulated + log_RGDP_pc"), fe,
                                                 keep_pattern = p, label = "Interact_EverDereg")
      m3_rows[[length(m3_rows) + 1]] <- run_twfe(disc %>% filter(Year >= 2003), dv, paste0(p, " * EverDeregulated + log_RGDP_pc"), fe,
                                                 keep_pattern = p, label = "Interact_EverDereg_Post03")
    }
  }
}

m3_res <- bind_rows(m3_rows)
write.csv(m3_res, file.path(out_dir, "hunt5_m3_utility_vs_ipp.csv"), row.names = FALSE)

cat("\nKey Module 3 Results (Util vs IPP CO2, All vs PostDivest_03_16, State + Year):\n")
print(m3_res %>%
  filter(FE == "State + Year", Label %in% c("All_1998_2016", "PostDivest_03_16"),
         DV %in% c("log_Util_CO2_pc", "log_IPP_CO2_pc_pos", "asinh_IPP_CO2_pc", "IPP_CO2_Share_pct", "Gen_IPP_Share")) %>%
  select(Label, Term, DV, Est, SE, p_val, N) %>%
  mutate(across(c(Est, SE, p_val), ~round(.x, 4))), n = 70)

cat("\nKey Module 3 Interaction (Regulated vs Deregulated states, All 1998-2016):\n")
print(m3_res %>%
  filter(Label == "Interact_EverDereg") %>%
  select(FE, DV, Term, Est, SE, p_val, N) %>%
  mutate(across(c(Est, SE, p_val), ~round(.x, 4))), n = 60)

# ==============================================================================
# MODULE 4: GAS TAX POLARIZATION MECHANISM (GRIDLOCK & REAL TAX EROSION)
# ==============================================================================
cat("\n--------------------------------------------------------------------\n")
cat("MODULE 4: GAS TAX POLARIZATION & POLICY DRIFT MECHANISM\n")
cat("--------------------------------------------------------------------\n")

# Step 4.1: Verify nominal gas tax reconstruction across historically flat states
cat("Verification of TX-deflated Nominal Gas Tax (should be flat for TX, OK, AL, LA, NM, AK):\n")
print(disc %>%
  filter(State %in% c("TX", "OK", "AL", "LA", "NM", "AK", "CA", "PA", "WA", "WY")) %>%
  group_by(State) %>%
  summarise(
    nom_1998 = round(Nominal_GasTax_est[Year == 1998], 4),
    nom_2005 = round(Nominal_GasTax_est[Year == 2005], 4),
    nom_2010 = round(Nominal_GasTax_est[Year == 2010], 4),
    nom_2016 = round(Nominal_GasTax_est[Year == 2016], 4),
    sd_nom   = round(sd(Nominal_GasTax_est, na.rm = TRUE), 4),
    n_hikes_1c = sum(GasTax_Hike_1c, na.rm = TRUE),
    n_cuts_05c = sum(GasTax_Cut_05c, na.rm = TRUE)
  ))

cat("\nSummary of reconstructed nominal gas tax events across all 40 discovery states (1999-2016):\n")
print(disc %>%
  filter(Year >= 1999) %>%
  summarise(
    n_obs = sum(!is.na(d_Nominal_GasTax)),
    n_hikes_05c = sum(GasTax_Hike_05c, na.rm = TRUE),
    n_hikes_1c  = sum(GasTax_Hike_1c, na.rm = TRUE),
    n_cuts_05c  = sum(GasTax_Cut_05c, na.rm = TRUE),
    n_flat      = sum(GasTax_Flat, na.rm = TRUE),
    mean_d_real = mean(d_GasTax, na.rm = TRUE),
    mean_d_nom  = mean(d_Nominal_GasTax, na.rm = TRUE)
  ))

# Step 4.2: Regressions of GasTax outcomes on Polarization, Ideology, Gridlock measures
m4_dvs <- c("GasTax", "log_GasTax", "Nominal_GasTax_est", "d_GasTax", "d_Nominal_GasTax",
            "GasTax_Hike_05c", "GasTax_Hike_1c", "GasTax_Cut_05c")
m4_specs <- list(
  "Pol_only"         = "Polarization_lag1",
  "Ideo_only"        = "Ideology_lag1",
  "Ideo_Pol"         = "Ideology_lag1 + Polarization_lag1",
  "Ideo_Pol_GDP"     = "Ideology_lag1 + Polarization_lag1 + log_RGDP_pc",
  "Ideo_Pol_Mass"    = "Ideology_lag1 + Polarization_lag1 + mass_econ_con_lag1 + log_RGDP_pc",
  "Dems_Reps_GDP"    = "Dems_lag1 + Reps_lag1 + log_RGDP_pc",
  "Split_GDP"        = "SplitLegislature_lag1 + log_RGDP_pc",
  "Split_Pol_GDP"    = "SplitLegislature_lag1 + Polarization_lag1 + Ideology_lag1 + log_RGDP_pc",
  "ChamberGap_GDP"   = "ChamberGap_lag1 + log_RGDP_pc",
  "ChamberGap_Pol"   = "ChamberGap_lag1 + Polarization_lag1 + Ideology_lag1 + log_RGDP_pc",
  "UnifiedRep_GDP"   = "UnifiedRep_lag1 + log_RGDP_pc",
  "UnifiedDem_GDP"   = "UnifiedDem_lag1 + log_RGDP_pc",
  "Control_Pol_GDP"  = "UnifiedRep_lag1 + SplitLegislature_lag1 + Polarization_lag1 + log_RGDP_pc",
  "Pol_lag2_GDP"     = "Ideology_lag2 + Polarization_lag2 + log_RGDP_pc",
  "Pol_lag3_GDP"     = "Ideology_lag3 + Polarization_lag3 + log_RGDP_pc",
  "Pol_lag4_GDP"     = "Ideology_lag4 + Polarization_lag4 + log_RGDP_pc"
)

m4_rows <- list()
for (fe in m1_fes) {
  for (dv in m4_dvs) {
    for (sp_name in names(m4_specs)) {
      m4_rows[[length(m4_rows) + 1]] <- run_twfe(disc, dv, m4_specs[[sp_name]], fe,
                                                 keep_pattern = "Polarization|Ideology|Dems|Reps|Split|ChamberGap|Unified|mass_econ",
                                                 label = sp_name)
    }
  }
}
m4_res <- bind_rows(m4_rows)
write.csv(m4_res, file.path(out_dir, "hunt5_m4_gastax_mechanism.csv"), row.names = FALSE)

cat("\nKey Module 4 Results (GasTax & Nominal_GasTax_est & GasTax_Hike_1c):\n")
print(m4_res %>%
  filter(DV %in% c("GasTax", "log_GasTax", "Nominal_GasTax_est", "GasTax_Hike_1c", "GasTax_Cut_05c"),
         Label %in% c("Pol_only", "Ideo_only", "Ideo_Pol_GDP", "Ideo_Pol_Mass", "Dems_Reps_GDP", "Split_Pol_GDP", "ChamberGap_Pol", "Control_Pol_GDP")) %>%
  select(FE, DV, Label, Term, Est, SE, p_val, N) %>%
  mutate(across(c(Est, SE, p_val), ~round(.x, 4))), n = 100)

# Leave-one-state-out jackknife for GasTax ~ Polarization_lag1 + Ideology_lag1 + log_RGDP_pc | State + Year
loso_gt <- map_dfr(unique(disc$State), function(st) {
  m <- feols(GasTax ~ Polarization_lag1 + Ideology_lag1 + log_RGDP_pc | State + Year,
             data = disc %>% filter(State != st), vcov = ~State, notes = FALSE)
  ct <- coeftable(m)
  tibble(Dropped = st, Est = ct["Polarization_lag1", 1], SE = ct["Polarization_lag1", 2], p_val = ct["Polarization_lag1", 4])
})
cat("\nGasTax ~ Polarization_lag1 Leave-One-State-Out Jackknife (40 states):\n")
cat(sprintf("  Est range: [%.4f, %.4f] | p_val range: [%.4f, %.4f]\n",
            min(loso_gt$Est), max(loso_gt$Est), min(loso_gt$p_val), max(loso_gt$p_val)))
print(loso_gt %>% arrange(desc(p_val)) %>% head(5))
write.csv(loso_gt, file.path(out_dir, "hunt5_m4_gastax_loso.csv"), row.names = FALSE)

# ==============================================================================
# MODULE 5: POLICY-BY-POLICY DISAGGREGATION & MEDIATION OF climate_irt
# ==============================================================================
cat("\n--------------------------------------------------------------------\n")
cat("MODULE 5: POLICY-BY-POLICY MECHANISM DISAGGREGATION & MEDIATION\n")
cat("--------------------------------------------------------------------\n")

m5_dvs <- c("log_Elec_CO2_pc", "log_NonElec_CO2_pc", "Elec_CarbonIntensity_t_per_MWh",
            "log_EI", "Gen_Coal_Share", "Gen_Gas_Share", "Gen_Wind_Share", "Gen_Solar_Share",
            "ElecPrice_cents_kWh")

m5_policies <- c(
  "environment_ghg_cap_21", "w4_environment_state_rps_21", "RPS_binding", "EERS_target",
  "GasTax", "w4_electric_decoupling_21", "netmeter_yearadopted_21",
  "environment_ca_car_emissions_standards_21", "climate_action_plan_21", "ghg_standards_21",
  "w_ghg_targets_21", "fgd_21", "w_ee_21", "environment_publicbenefit_funds_21",
  "ACEEE_Score", "UtilityDereg", "climate_irt"
)
m5_policies_lag1 <- paste0(m5_policies, "_lag1")

# Standardize policies to 1-SD within discovery for comparable effect-size ranking alongside raw units
disc_std <- disc
pol_sds <- sapply(m5_policies, function(v) sd(disc[[v]], na.rm = TRUE))

m5_rows <- list()
for (fe in m1_fes) {
  for (dv in m5_dvs) {
    # Lagged individual policy regressions (1999-2016)
    for (p in m5_policies_lag1) {
      base_p <- sub("_lag1$", "", p)
      r <- run_twfe(disc, dv, paste(p, "+ log_RGDP_pc"), fe, keep_pattern = paste0("^", p, "$"), label = "Single_Lag1_GDP")
      if (nrow(r) > 0) {
        r$SD_X <- pol_sds[base_p]
        r$Est_1SD <- r$Est * r$SD_X
        m5_rows[[length(m5_rows) + 1]] <- r
      }
    }
    # Contemporaneous individual policy regressions
    for (p in m5_policies) {
      r <- run_twfe(disc, dv, paste(p, "+ log_RGDP_pc"), fe, keep_pattern = paste0("^", p, "$"), label = "Single_Contemp_GDP")
      if (nrow(r) > 0) {
        r$SD_X <- pol_sds[p]
        r$Est_1SD <- r$Est * r$SD_X
        m5_rows[[length(m5_rows) + 1]] <- r
      }
    }
    # Horse-race: Binding Mandates vs Symbolic/Planning vs Efficiency/Ratepayer (1999-2016 balanced policies)
    hr_rhs <- paste(
      "RPS_binding_lag1 + ghg_standards_21_lag1 +",
      "climate_action_plan_21_lag1 + w_ghg_targets_21_lag1 + fgd_21_lag1 +",
      "w4_electric_decoupling_21_lag1 + w_ee_21_lag1 + netmeter_yearadopted_21_lag1 +",
      "environment_publicbenefit_funds_21_lag1 + GasTax_lag1 + UtilityDereg_lag1 + log_RGDP_pc"
    )
    r_hr <- run_twfe(disc, dv, hr_rhs, fe, keep_pattern = "_lag1$", label = "HorseRace_Balanced_Lag1")
    if (nrow(r_hr) > 0) {
      r_hr$SD_X <- pol_sds[sub("_lag1$", "", r_hr$Term)]
      r_hr$Est_1SD <- r_hr$Est * r_hr$SD_X
      m5_rows[[length(m5_rows) + 1]] <- r_hr
    }
    # Horse-race 2006-2016 including Cap-and-Trade (RGGI/AB32), EERS_target, CA Car Standards
    hr2_rhs <- paste(
      "environment_ghg_cap_21_lag1 + RPS_binding_lag1 + EERS_target_lag1 +",
      "environment_ca_car_emissions_standards_21_lag1 + climate_action_plan_21_lag1 +",
      "w_ghg_targets_21_lag1 + w4_electric_decoupling_21_lag1 + netmeter_yearadopted_21_lag1 +",
      "GasTax_lag1 + log_RGDP_pc"
    )
    r_hr2 <- run_twfe(disc %>% filter(Year >= 2007), dv, hr2_rhs, fe, keep_pattern = "_lag1$", label = "HorseRace_07_16_WithCap")
    if (nrow(r_hr2) > 0) {
      r_hr2$SD_X <- pol_sds[sub("_lag1$", "", r_hr2$Term)]
      r_hr2$Est_1SD <- r_hr2$Est * r_hr2$SD_X
      m5_rows[[length(m5_rows) + 1]] <- r_hr2
    }
  }
}

m5_res <- bind_rows(m5_rows)
write.csv(m5_res, file.path(out_dir, "hunt5_m5_policy_disaggregation.csv"), row.names = FALSE)

cat("\nTop Significant Policy-Outcome Links (Single_Lag1_GDP, State + Year, p < 0.10):\n")
print(m5_res %>%
  filter(Label == "Single_Lag1_GDP", FE == "State + Year", p_val < 0.10) %>%
  arrange(DV, p_val) %>%
  select(DV, Term, Est, SE, Est_1SD, p_val, N) %>%
  mutate(across(c(Est, SE, Est_1SD, p_val), ~round(.x, 4))), n = 80)

cat("\nHorse-Race Results (HorseRace_Balanced_Lag1, State + Year, p < 0.10):\n")
print(m5_res %>%
  filter(Label == "HorseRace_Balanced_Lag1", FE == "State + Year", p_val < 0.10) %>%
  arrange(DV, p_val) %>%
  select(DV, Term, Est, SE, Est_1SD, p_val, N) %>%
  mutate(across(c(Est, SE, Est_1SD, p_val), ~round(.x, 4))), n = 60)

cat("\nHorse-Race 2007-2016 With Cap-and-Trade (State + Year, p < 0.10):\n")
print(m5_res %>%
  filter(Label == "HorseRace_07_16_WithCap", FE == "State + Year", p_val < 0.10) %>%
  arrange(DV, p_val) %>%
  select(DV, Term, Est, SE, Est_1SD, p_val, N) %>%
  mutate(across(c(Est, SE, Est_1SD, p_val), ~round(.x, 4))), n = 60)

# ==============================================================================
# MODULE 5B: MEDIATION / CHANNEL DECOMPOSITION OF climate_irt_lag1
# ==============================================================================
cat("\n--------------------------------------------------------------------\n")
cat("MODULE 5B: MEDIATION / CHANNEL DECOMPOSITION OF climate_irt_lag1\n")
cat("--------------------------------------------------------------------\n")

# Restrict to common complete-case sample for clean mediation comparison
med_dat <- disc %>%
  filter(!is.na(climate_irt_lag1), !is.na(log_Elec_CO2_pc), !is.na(log_ElecRetailCons_pc), !is.na(log_RGDP_pc))
cat(sprintf("Mediation complete-case sample: N = %d, Years = %d-%d, States = %d\n",
            nrow(med_dat), min(med_dat$Year), max(med_dat$Year), n_distinct(med_dat$State)))

med_rows <- list()
for (fe in m1_fes) {
  # 1. Exact identity decomposition: log_Elec_CO2_pc = log_Elec_CO2_per_MWh + log_Gen_Total_pc
  for (dv in c("log_Total_CO2_pc", "log_Elec_CO2_pc", "log_NonElec_CO2_pc",
               "log_Elec_CO2_per_MWh", "log_Gen_Total_pc", "log_ElecRetailCons_pc",
               "Elec_CarbonIntensity_t_per_MWh",
               "Gen_Coal_Share", "Gen_Gas_Share", "Gen_Wind_Share", "Gen_Solar_Share",
               "Gen_WindSolar_Share", "Gen_Nuclear_Share", "Gen_Hydro_Share")) {
    med_rows[[length(med_rows) + 1]] <- run_twfe(med_dat, dv, "climate_irt_lag1 + log_RGDP_pc", fe,
                                                 keep_pattern = "^climate_irt_lag1$", label = "Stage1_TotalEffect")
  }
  # 2. Sequential mediator inclusion on log_Elec_CO2_pc and Elec_CarbonIntensity_t_per_MWh
  for (dv in c("log_Elec_CO2_pc", "Elec_CarbonIntensity_t_per_MWh", "log_Total_CO2_pc")) {
    med_specs <- list(
      "M0_Baseline"        = "climate_irt_lag1 + log_RGDP_pc",
      "M1_PlusCoal"        = "climate_irt_lag1 + Gen_Coal_Share + log_RGDP_pc",
      "M2_PlusGas"         = "climate_irt_lag1 + Gen_Gas_Share + log_RGDP_pc",
      "M3_PlusCoalGas"     = "climate_irt_lag1 + Gen_Coal_Share + Gen_Gas_Share + log_RGDP_pc",
      "M4_PlusWindSolar"   = "climate_irt_lag1 + Gen_Wind_Share + Gen_Solar_Share + log_RGDP_pc",
      "M5_PlusDemand"      = "climate_irt_lag1 + log_ElecRetailCons_pc + log_RGDP_pc",
      "M6_PlusGenVol"      = "climate_irt_lag1 + log_Gen_Total_pc + log_RGDP_pc",
      "M7_AllFuelMix"      = "climate_irt_lag1 + Gen_Coal_Share + Gen_Gas_Share + Gen_Wind_Share + Gen_Solar_Share + log_RGDP_pc",
      "M8_AllFuelDemand"   = "climate_irt_lag1 + Gen_Coal_Share + Gen_Gas_Share + Gen_Wind_Share + Gen_Solar_Share + log_ElecRetailCons_pc + log_RGDP_pc"
    )
    for (ms in names(med_specs)) {
      med_rows[[length(med_rows) + 1]] <- run_twfe(med_dat, dv, med_specs[[ms]], fe,
                                                   keep_pattern = "^climate_irt_lag1$", label = ms)
    }
  }
}

med_res <- bind_rows(med_rows)
write.csv(med_res, file.path(out_dir, "hunt5_m5b_mediation.csv"), row.names = FALSE)

cat("\nStage 1: Effect of climate_irt_lag1 across decomposition & fuel-mix channels:\n")
print(med_res %>%
  filter(Label == "Stage1_TotalEffect") %>%
  select(FE, DV, Est, SE, p_val, N) %>%
  mutate(across(c(Est, SE, p_val), ~round(.x, 4))), n = 40)

cat("\nStage 2: Sequential Mediation of climate_irt_lag1 -> log_Elec_CO2_pc & Elec_CarbonIntensity:\n")
print(med_res %>%
  filter(Label != "Stage1_TotalEffect", DV %in% c("log_Elec_CO2_pc", "Elec_CarbonIntensity_t_per_MWh")) %>%
  select(FE, DV, Label, Est, SE, p_val) %>%
  mutate(across(c(Est, SE, p_val), ~round(.x, 4))), n = 50)

cat("\nALL HUNTER 5 OUTPUTS SAVED SUCCESSFULLY.\n")
