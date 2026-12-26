#!/usr/bin/env Rscript
# hunt4_01_inspect.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery")
# Inspects exact schema, policy codings, missingness, and baseline distributions.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
})

panel_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds"
out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs"

df <- readRDS(panel_path) %>%
  filter(split == "discovery")

# HARD QUARANTINE ASSERTIONS
stopifnot(
  all(df$split == "discovery"),
  n_distinct(df$abb) == 35,
  !"DC" %in% df$abb,
  nrow(df) == 35 * 29
)

cat("=== QUARANTINE PASSED ===\n")
cat(sprintf("Rows: %d | States: %d | Years: %d-%d\n",
            nrow(df), n_distinct(df$abb), min(df$year), max(df$year)))

states_df <- df %>%
  filter(year == 2020) %>%
  arrange(abb) %>%
  select(abb, state_name, census_region, CensusDivision, bea_region,
         pre21_Ideology, pre21_UnifiedRep, pre21_UnifiedDem, Base_Ideology,
         irt_audited_2026, irt_2000)

cat("\n=== DISCOVERY 35 STATES ===\n")
print(states_df, n = 40, width = 140)

cat("\n=== CHECK AVAILABLE PACKAGES ===\n")
pkgs <- c("fixest", "logistf", "diptest", "mclust", "survival", "broom", "pROC", "sandwich", "lmtest")
for (p in pkgs) {
  cat(sprintf("  %-12s: %s\n", p, requireNamespace(p, quietly = TRUE)))
}

# List all policy columns and their unique values & non-NA year ranges in Discovery 35
policy_cols <- c(
  "w4_rps_audited", "w4_environment_state_rps_21", "x_rps_binding_audited", "lbnl_rps_effective_target_pct",
  "w4_rps_ces_flag", "w4_rps_100_renewables_only_flag", "w4_rps_100_voluntary_flag",
  "environment_ghg_cap_audited", "environment_ghg_cap_audited_enactment",
  "ghg_standards_audited", "ghg_standards_audited_effective",
  "w_ghg_targets_audited",
  "w_ee_21", "x_eers", "w_low_income_ee_21",
  "w4_electric_decoupling_21", "w4_gas_decoupling_21",
  "community_solar",
  "netmeter_yearadopted_21", "netmeter_retail_vs_netbilling", "net_billing_shifted",
  "pace_21",
  "w_Environment_Solar_TaxCredit_21",
  "w_mgpo_21",
  "environment_CA_car_emissions_standards_21", "acc2_zev_mandate", "acc2_full_2035", "acc2_state_pause_2526",
  "gas_preemption_audited", "gas_preemption_incl_wa_i2066",
  "z_gasoline_tax_nominal", "z_gasoline_tax_real_cpi",
  "w_complete_streets_21", "w_complete_streets_21_conservative",
  "public_building_standards_audited", "public_building_standards_dsire",
  "climate_action_plan_21", "climate_action_plan_state_initiated", "climate_action_plan_incl_cprg",
  "environment_publicbenefit_funds_21",
  "fgd_21",
  "w_gg_rr_21",
  "w_environment_state_nepas_21"
)

cat("\n=== POLICY VARIABLES AUDIT (DISCOVERY 35) ===\n")
pol_summary <- lapply(policy_cols, function(col) {
  x <- df[[col]]
  non_na <- !is.na(x)
  yrs <- df$year[non_na]
  vals <- sort(unique(x[non_na]))
  val_str <- if (length(vals) <= 8) paste(vals, collapse = ",") else sprintf("[%s..%s] (%d uniq)", round(min(vals), 2), round(max(vals), 2), length(vals))
  tibble(
    col = col,
    type = class(x)[1],
    n_non_na = sum(non_na),
    min_yr = ifelse(length(yrs) > 0, min(yrs), NA_real_),
    max_yr = ifelse(length(yrs) > 0, max(yrs), NA_real_),
    values = val_str
  )
}) %>% bind_rows()

print(pol_summary, n = 60, width = 160)
write_csv(pol_summary, file.path(out_dir, "hunt4_policy_schema_discovery35.csv"))

# Check key covariate missingness in 2019/2020 on Discovery 35
cov_cols <- c(
  "res_gas_share", "NGMPB", "pop", "gasprod_pct", "gascons_enduse_pct",
  "sh_realgdp_mining_og", "sh_realgdp_utilities", "sh_realgdp_mfg",
  "w4_gas_decoupling_21", "EverDeregulated", "pre21_Dereg",
  "PctUrban_2020", "PctUrban_2010",
  "pre21_Ideology", "pre21_UnifiedRep", "pre21_UnifiedDem",
  "pre21_MassCultCon", "pre21_MassEconCon", "pre21_Polarization",
  "pre21_PolicyLib", "TW_MRP_Ideology",
  "Base_Ideology", "Base_MassCultCon", "Base_MassEconCon", "Base_Polarization",
  "Base_CoalGen_Share", "Base_FossilProd_pc", "Base_MiningGDP_Share",
  "policy_updated", "policy_updated_economic", "policy_updated_social",
  "irt_audited_2026", "irt_audited_2020",
  "electricityprice_res_real2024", "res_ind_price_ratio",
  "gdp_real2017_percapita_usd", "unionizationrate_pct",
  "HDD", "CDD"
)

cat("\n=== COVARIATE COVERAGE IN 2019 & 2020 (DISCOVERY 35) ===\n")
cov_cov <- lapply(cov_cols, function(col) {
  x19 <- df[[col]][df$year == 2019]
  x20 <- df[[col]][df$year == 2020]
  tibble(
    col = col,
    non_na_2019 = sum(!is.na(x19)),
    non_na_2020 = sum(!is.na(x20)),
    mean_2019 = if (is.numeric(x19) && any(!is.na(x19))) round(mean(x19, na.rm = TRUE), 3) else NA_real_,
    sd_2019   = if (is.numeric(x19) && any(!is.na(x19))) round(sd(x19, na.rm = TRUE), 3) else NA_real_,
    min_2019  = if (is.numeric(x19) && any(!is.na(x19))) round(min(x19, na.rm = TRUE), 3) else NA_real_,
    max_2019  = if (is.numeric(x19) && any(!is.na(x19))) round(max(x19, na.rm = TRUE), 3) else NA_real_
  )
}) %>% bind_rows()
print(cov_cov, n = 50, width = 140)
