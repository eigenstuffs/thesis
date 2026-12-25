#!/usr/bin/env Rscript
# Wave-2 Hunter 7: Step 1 - Strictly Discovery-Only Variable & Descriptive Inspection

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
})

panel_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds"
raw <- readRDS(panel_path)

# STRICT HOLDOUT FILTER IMMEDIATELY ON LOAD
stopifnot("in_discovery" %in% names(raw))
disc <- raw %>% filter(in_discovery == TRUE)
rm(raw)
gc(verbose = FALSE)

cat("=== DISCOVERY PANEL VERIFICATION ===\n")
cat("Rows:", nrow(disc), "\n")
cat("States:", n_distinct(disc$State), "\n")
cat("Year range:", min(disc$Year), "to", max(disc$Year), "\n")
if ("holdout_state" %in% names(disc)) {
  cat("Any holdout_state == TRUE:", any(disc$holdout_state == TRUE, na.rm = TRUE), "\n")
}
cat("Any Year >= 2017:", any(disc$Year >= 2017, na.rm = TRUE), "\n")
cat("Discovery states:", paste(sort(unique(disc$State)), collapse = ", "), "\n\n")

cat("=== ALL COLUMN NAMES ===\n")
cat(paste(sort(names(disc)), collapse = "\n"), "\n\n")

# Key variable groups to inspect
target_vars <- c(
  # Energy prices & ratios
  "Price_Elec_Res", "Price_Elec_Com", "Price_Elec_Ind", "log_Elec_ResInd_Ratio",
  "Price_Gas_Res", "Price_Gas_Ind", "log_Gas_ResInd_Ratio",
  "Price_MotorGas", "GasTax", "MotorGas_pc_MMBtu",
  "Gas_Coal_PriceRatio", "NGEID", "CLEID", "ESRCD", "ESICD", "MGACD",
  # Policy & politics
  "climate_irt", "climate_irt_lag1", "d_climate_irt",
  "RPS_binding", "RPS_binding_lag1", "EERS_target", "EERS_target_lag1",
  "w4_electric_decoupling_21", "w4_electric_decoupling_21_lag1",
  "netmeter_yearadopted_21", "netmeter_yearadopted_21_lag1",
  "environment_ghg_cap_21", "environment_ghg_cap_21_lag1",
  "environment_publicbenefit_funds_21", "environment_publicbenefit_funds_21_lag1",
  "UtilityDereg", "EverDeregulated", "Base_Mfg_Share",
  "Ideology", "Ideology_lag1", "Base_Ideology",
  "UnifiedRep", "UnifiedRep_lag1", "UnifiedDem", "UnifiedDem_lag1",
  "Polarization", "Polarization_lag1",
  "Pol_MandateCount", "climate_action_plan_21", "w_ghg_targets_21",
  # Weather shocks
  "CDD_z", "HDD_z", "CDD_z_lag1", "HDD_z_lag1", "CDD_z_3yr", "HDD_z_3yr",
  # Mass opinion & energy outcomes
  "mass_cult_con_est", "mass_econ_con_est", "d_mass_cult", "d_mass_econ",
  "Solar_Res_pc_MMBtu", "Elec_Res_pc_MMBtu",
  "Gen_Coal_Share", "Elec_CO2_Coal_pc", "Gen_Gas_Share", "Gen_Renew_Share",
  "CensusRegion", "CensusDivision"
)

present <- intersect(target_vars, names(disc))
missing <- setdiff(target_vars, names(disc))
cat("=== TARGET VARS MISSING FROM PANEL ===\n")
cat(paste(missing, collapse = ", "), "\n\n")

# Fuzzy search for any missing ones
for (m in missing) {
  hits <- grep(gsub("_lag1$", "", m), names(disc), ignore.case = TRUE, value = TRUE)
  if (length(hits) > 0) {
    cat("Possible matches for", m, ":", paste(hits, collapse = ", "), "\n")
  }
}
cat("\n")

# Numeric summary table
num_present <- present[sapply(disc[present], is.numeric)]
summ <- lapply(num_present, function(v) {
  x <- disc[[v]]
  data.frame(
    var = v,
    n_nonmiss = sum(!is.na(x)),
    n_miss = sum(is.na(x)),
    pct_miss = round(100 * mean(is.na(x)), 1),
    n_states_nonmiss = n_distinct(disc$State[!is.na(x)]),
    mean = round(mean(x, na.rm = TRUE), 4),
    sd = round(sd(x, na.rm = TRUE), 4),
    min = round(min(x, na.rm = TRUE), 4),
    p10 = round(quantile(x, 0.10, na.rm = TRUE), 4),
    p50 = round(median(x, na.rm = TRUE), 4),
    p90 = round(quantile(x, 0.90, na.rm = TRUE), 4),
    max = round(max(x, na.rm = TRUE), 4),
    stringsAsFactors = FALSE
  )
}) %>% bind_rows()

print(as.data.frame(summ), row.names = FALSE, right = FALSE)
write_csv(summ, "/Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/hunt7_descriptives.csv")

# Check categorical / region vars
cat("\n=== REGION & DEREGULATION STRUCTURE ===\n")
for (v in intersect(c("CensusRegion", "CensusDivision", "EverDeregulated", "UtilityDereg"), names(disc))) {
  cat("\nTable of", v, ":\n")
  print(table(disc[[v]], useNA = "ifany"))
}

# Check within-state variation (switchers) for binary/policy variables
cat("\n=== WITHIN-STATE VARIATION FOR KEY TREATMENTS ===\n")
treat_check <- intersect(c(
  "climate_irt_lag1", "RPS_binding_lag1", "EERS_target_lag1",
  "w4_electric_decoupling_21_lag1", "netmeter_yearadopted_21_lag1",
  "environment_ghg_cap_21_lag1", "environment_publicbenefit_funds_21_lag1",
  "UtilityDereg", "Ideology_lag1", "UnifiedRep_lag1", "UnifiedDem_lag1",
  "Polarization_lag1", "GasTax", "Gas_Coal_PriceRatio", "CDD_z", "HDD_z"
), names(disc))

sw <- lapply(treat_check, function(v) {
  by_st <- disc %>%
    group_by(State) %>%
    summarise(
      sd_w = sd(.data[[v]], na.rm = TRUE),
      rng = ifelse(all(is.na(.data[[v]])), NA_real_, max(.data[[v]], na.rm = TRUE) - min(.data[[v]], na.rm = TRUE)),
      .groups = "drop"
    )
  data.frame(
    var = v,
    n_states_varying = sum(!is.na(by_st$sd_w) & by_st$sd_w > 0),
    within_sd_mean = round(mean(by_st$sd_w, na.rm = TRUE), 4),
    max_within_rng = round(max(by_st$rng, na.rm = TRUE), 4)
  )
}) %>% bind_rows()
print(sw, row.names = FALSE)
