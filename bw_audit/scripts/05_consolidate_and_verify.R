#!/usr/bin/env Rscript
# Step 5: Consolidate all 5 policy group panels & logs + verify cross-group consistency
# Outputs:
#   - bw_audit/logs/source_validation_log.csv (all 25 policies + 13 outcome series)
#   - bw_audit/logs/extension_2021_2026_provenance.csv (all 428 verified state-policy records)
#   - bw_audit/data_clean/policies_audited_extended_1998_2026.csv (51 x 29 = 1,479 rows)
#   - bw_audit/logs/policy_audit_diff_summary.csv (exact B&W vs Audited 1998-2020 & 2021-2026 diff counts)

suppressPackageStartupMessages({
  library(tidyverse)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit"
rep_dir  <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication"
dc_dir   <- file.path(base_dir, "data_clean")
log_dir  <- file.path(base_dir, "logs")

# -------------------------------------------------------------------------
# 1. Consolidate validation logs -> source_validation_log.csv
# -------------------------------------------------------------------------
val_pol <- map_dfr(c("A", "B", "C", "D", "E"), function(g) {
  read_csv(file.path(log_dir, paste0("validation_group_", g, ".csv")),
           show_col_types = FALSE, col_types = cols(.default = col_character())) %>%
    mutate(group = paste0("Policy Group ", g), record_type = "policy")
})

val_out <- read_csv(file.path(log_dir, "validation_outcomes.csv"),
                    show_col_types = FALSE, col_types = cols(.default = col_character())) %>%
  transmute(
    record_type = "outcome",
    group = "Outcomes & Covariates",
    variable = paste0(outcome_group, " [", variables, "]"),
    bw_source_url = bw_source_url,
    url_status = "see_new_official_url",
    validation_status = "verified_and_extended",
    historical_discrepancies_1998_2020 = revision_and_audit_notes,
    definitional_notes = paste0("Units: ", units, "; First year: ", first_year, "; Non-NA rows (1998-2026): ", n_non_na_1998_2026),
    last_verified_year_2026 = latest_official_year,
    primary_sources_2026 = new_official_url
  )

source_val_all <- bind_rows(
  val_pol %>% select(record_type, group, variable, bw_source_url, url_status, validation_status,
                     historical_discrepancies_1998_2020, definitional_notes,
                     last_verified_year_2026, primary_sources_2026),
  val_out
)
write_csv(source_val_all, file.path(log_dir, "source_validation_log.csv"))
cat("Wrote source_validation_log.csv:", nrow(source_val_all), "rows (", nrow(val_pol), "policy +", nrow(val_out), "outcome).\n")

# -------------------------------------------------------------------------
# 2. Consolidate provenance logs -> extension_2021_2026_provenance.csv
# -------------------------------------------------------------------------
prov_all <- map_dfr(c("A", "B", "C", "D", "E"), function(g) {
  read_csv(file.path(log_dir, paste0("extension_group_", g, "_provenance.csv")),
           show_col_types = FALSE, col_types = cols(.default = col_character())) %>%
    mutate(policy_group = g)
}) %>%
  select(policy_group, everything())

write_csv(prov_all, file.path(log_dir, "extension_2021_2026_provenance.csv"))
cat("Wrote extension_2021_2026_provenance.csv:", nrow(prov_all), "rows.\n")
cat("Provenance counts by change_type:\n")
print(prov_all %>% count(change_type, sort = TRUE), n = 30)

# -------------------------------------------------------------------------
# 3. Merge all 5 policy group panels & check CPI / internal consistency
# -------------------------------------------------------------------------
gA <- read_csv(file.path(dc_dir, "policies_group_A_1998_2026.csv"), show_col_types = FALSE) %>% select(-state)
gB <- read_csv(file.path(dc_dir, "policies_group_B_1998_2026.csv"), show_col_types = FALSE) %>% select(-state_name)
gC <- read_csv(file.path(dc_dir, "policies_group_C_1998_2026.csv"), show_col_types = FALSE) %>% select(-state_name)
gD <- read_csv(file.path(dc_dir, "policies_group_D_1998_2026.csv"), show_col_types = FALSE)
gE <- read_csv(file.path(dc_dir, "policies_group_E_1998_2026.csv"), show_col_types = FALSE) %>% select(-state_name)
out_df <- read_csv(file.path(dc_dir, "outcomes_extended_1998_2026.csv"), show_col_types = FALSE)

# Check CPI consistency between gD and out_df
cpi_cmp <- gD %>%
  distinct(year, cpi_gD = cpi_u_annual) %>%
  left_join(out_df %>% distinct(year, cpi_out = cpi_u_annual, cpi_months_obs), by = "year") %>%
  mutate(diff = cpi_gD - cpi_out)
cat("\n--- CPI-U Comparison (Group D vs Outcomes) ---\n")
print(cpi_cmp %>% filter(year >= 2020 | abs(diff) > 1e-4 | is.na(diff)), n = 30)

# Check z_gasoline_tax_real_cpi in 2026!
cat("\nGroup D z_gasoline_tax_real_cpi 2024-2026 sample (CA, TX, MI):\n")
print(gD %>% filter(abb %in% c("CA", "TX", "MI"), year >= 2024) %>%
        select(abb, year, z_gasoline_tax_nominal, z_gasoline_tax_real_cpi, cpi_u_annual))

# Merge all 5 policy groups onto clean (abb, year, state_name) scaffold
pol_all <- out_df %>%
  select(abb, year, state_name) %>%
  left_join(gA, by = c("abb", "year")) %>%
  left_join(gB, by = c("abb", "year")) %>%
  left_join(gC, by = c("abb", "year")) %>%
  left_join(gD %>% rename(cpi_u_annual_gD = cpi_u_annual), by = c("abb", "year")) %>%
  left_join(gE, by = c("abb", "year"))

stopifnot(nrow(pol_all) == 1479L)
stopifnot(sum(duplicated(pol_all[, c("abb", "year")])) == 0L)

# -------------------------------------------------------------------------
# 3b. Second-round corrections: every row of verified_corrections.csv was checked against the source it cites,
#     and the gasoline tax is replaced by the one-definition series from 04b_build_gas_tax_consistent.py
# -------------------------------------------------------------------------
fixes <- read_csv(file.path(dc_dir, "verified_corrections.csv"), show_col_types = FALSE,
                  col_types = cols(value = col_character(), .default = col_guess()))
stopifnot(all(fixes$column %in% names(pol_all)), all(fixes$abb %in% pol_all$abb),
          all(fixes$year_start <= fixes$year_end), all(grepl("^http|^LBNL", fixes$source_url)))
fix_cells <- fixes %>% rowwise() %>% reframe(column, abb, year = year_start:year_end, value)
stopifnot(!any(duplicated(fix_cells[c("column", "abb", "year")])))
n_changed <- 0L
for (i in seq_len(nrow(fix_cells))) {
  k <- which(pol_all$abb == fix_cells$abb[i] & pol_all$year == fix_cells$year[i])
  new <- suppressWarnings(as.numeric(fix_cells$value[i])); old <- pol_all[[fix_cells$column[i]]][k]
  if (!identical(is.na(old), is.na(new)) || (!is.na(new) && abs(old - new) > 1e-9)) n_changed <- n_changed + 1L
  pol_all[[fix_cells$column[i]]][k] <- new
}
cat("\nSecond-round corrections:", nrow(fixes), "rows,", nrow(fix_cells), "cells listed,", n_changed, "cells changed.\n")

gas <- read_csv(file.path(dc_dir, "gas_tax_consistent_1998_2026.csv"), show_col_types = FALSE)
cpi20 <- unique(pol_all$cpi_u_annual_gD[pol_all$year == 2020])
pol_all <- pol_all %>%
  rename(z_gasoline_tax_fta_spliced_old = z_gasoline_tax_nominal) %>%
  left_join(gas %>% transmute(abb, year, z_gasoline_tax_nominal = gas_tax_cpg / 100), by = c("abb", "year")) %>%
  mutate(z_gasoline_tax_real_cpi = z_gasoline_tax_nominal * cpi20 / cpi_u_annual_gD)
stopifnot(nrow(pol_all) == 1479L, !anyNA(pol_all$z_gasoline_tax_real_cpi))

# Standardize canonical 25 audited policy column names (keeping all companion columns!)
# Let's map each B&W original variable name -> canonical audited column in pol_all
pol_map <- tribble(
  ~bw_var, ~audited_col, ~policy_type, ~group,
  "climate_action_plan_21",                   "climate_action_plan_state_initiated",       "binary",     "E",
  "community_solar",                          "community_solar",                           "binary",     "C",
  "environment_CA_car_emissions_standards_21","environment_CA_car_emissions_standards_21", "binary",     "D",
  "environment_ghg_cap_21",                   "environment_ghg_cap_audited",               "binary",     "A",
  "environment_preemption_naturalgasbans",    "gas_preemption_audited",                    "binary",     "D",
  "environment_publicbenefit_funds_21",       "environment_publicbenefit_funds_21",        "binary",     "E",
  "fgd_21",                                   "fgd_21",                                    "binary",     "E",
  "ghg_standards_21",                         "ghg_standards_audited",                     "binary",     "A",
  "netmeter_yearadopted_21",                  "netmeter_yearadopted_21",                   "binary",     "C",
  "pace_21",                                  "pace_21",                                   "binary",     "C",
  "public_building_standards",                "public_building_standards_audited",         "binary",     "D",
  "w_complete_streets_21",                    "w_complete_streets_21",                     "ordinal_3",  "D",
  "w_ee_21",                                  "w_ee_21",                                   "ordinal_3",  "B",
  "w_Environment_Solar_TaxCredit_21",         "w_Environment_Solar_TaxCredit_21",          "ordinal_3",  "C",
  "w_environment_state_nepas_21",             "w_environment_state_nepas_21",              "ordinal_3",  "E",
  "w_gg_rr_21",                               "w_gg_rr_21",                                "ordinal_3",  "E",
  "w_ghg_targets_21",                         "w_ghg_targets_audited",                     "ordinal_3",  "A",
  "w_low_income_ee_21",                       "w_low_income_ee_21",                        "ordinal_3",  "B",
  "w_mgpo_21",                                "w_mgpo_21",                                 "ordinal_3",  "C",
  "w4_electric_decoupling_21",                "w4_electric_decoupling_21",                 "ordinal_4",  "B",
  "w4_environment_state_rps_21",              "w4_rps_audited",                            "ordinal_4",  "A",
  "w4_gas_decoupling_21",                     "w4_gas_decoupling_21",                      "ordinal_4",  "B",
  "x_eers",                                   "x_eers",                                    "continuous", "B",
  "x_RPS_targets_bindingonly",                "x_rps_binding_audited",                     "continuous", "A",
  "z_gasoline_tax",                           "z_gasoline_tax_real_cpi",                   "continuous", "D"
)

# -------------------------------------------------------------------------
# 4. Exact cell-by-cell audit diff: B&W raw (1998-2020) vs Audited (1998-2020)
#    AND 2021-2026 transition summary
# -------------------------------------------------------------------------
bw_long <- read_csv(file.path(rep_dir, "policies_long.csv"), show_col_types = FALSE) %>%
  filter(!is.na(abb), year >= 1998, year <= 2020, variable != "environment_utility_deregulation_21")

diff_rows <- pmap_dfr(pol_map, function(bw_var, audited_col, policy_type, group) {
  bw_sub <- bw_long %>%
    filter(variable == bw_var) %>%
    select(abb, year, bw_val = value, bw_val_real = value_real)
  
  # Compare nominal vs nominal for gas tax, value vs audited for all others
  aud_col_for_cmp <- if (bw_var == "z_gasoline_tax") "z_gasoline_tax_nominal" else audited_col
  aud_sub <- pol_all %>% select(abb, year, aud_val = all_of(aud_col_for_cmp))
  
  j98 <- aud_sub %>%
    filter(year <= 2020) %>%
    left_join(bw_sub, by = c("abb", "year")) %>%
    mutate(
      both_obs = !is.na(bw_val) & !is.na(aud_val),
      val_changed = both_obs & abs(bw_val - aud_val) > 1e-6,
      bw_na_now_obs = is.na(bw_val) & !is.na(aud_val),
      bw_obs_now_na = !is.na(bw_val) & is.na(aud_val),
      dc_filled = (abb == "DC") & bw_na_now_obs
    )
  
  # 2021-2026 transitions (comparing each observed 2021-2026 value to the previous observed value >= 2020,
  # so periodic trackers like w_low_income_ee_21 [2020 -> 2022 -> 2025] count transitions accurately!)
  j21 <- aud_sub %>%
    filter(year >= 2020, !is.na(aud_val)) %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(prev = lag(aud_val),
           chg = year >= 2021 & !is.na(prev) & abs(aud_val - prev) > 1e-6) %>%
    ungroup()
  
  # 2020 vs 2026 net changes
  s20 <- aud_sub %>% filter(year == 2020) %>% select(abb, v20 = aud_val)
  s26 <- aud_sub %>% filter(year == 2026) %>% select(abb, v26 = aud_val)
  s25 <- aud_sub %>% filter(year == 2025) %>% select(abb, v25 = aud_val)
  s_last_yr <- max(aud_sub$year[!is.na(aud_sub$aud_val)])
  s_last <- aud_sub %>% filter(year == s_last_yr) %>% select(abb, v_last = aud_val)
  
  tibble(
    group = group,
    bw_var = bw_var,
    audited_col = audited_col,
    policy_type = policy_type,
    cells_98_20_val_changed = sum(j98$val_changed),
    states_98_20_val_changed = n_distinct(j98$abb[j98$val_changed]),
    cells_98_20_bw_na_filled = sum(j98$bw_na_now_obs),
    dc_cells_filled_98_20 = sum(j98$dc_filled),
    states_changed_2021_2026 = n_distinct(j21$abb[j21$chg]),
    state_year_transitions_2021_2026 = sum(j21$chg),
    last_verified_yr = s_last_yr,
    na_cells_2021_2026 = sum(is.na(aud_sub$aud_val[aud_sub$year >= 2021])),
    n_nonzero_2020_aud = sum(!is.na(s20$v20) & s20$v20 > 0),
    n_nonzero_last_aud = sum(!is.na(s_last$v_last) & s_last$v_last > 0),
    mean_2020_aud = round(mean(s20$v20, na.rm = TRUE), 3),
    mean_last_aud = round(mean(s_last$v_last, na.rm = TRUE), 3)
  )
})

write_csv(diff_rows, file.path(log_dir, "policy_audit_diff_summary.csv"))
cat("\n--- Exact B&W (1998-2020) vs Audited (1998-2020) & 2021-2026 Extension Summary ---\n")
print(diff_rows %>% select(group, bw_var, cells_98_20_val_changed, states_98_20_val_changed,
                           cells_98_20_bw_na_filled, states_changed_2021_2026,
                           last_verified_yr, na_cells_2021_2026, n_nonzero_2020_aud, n_nonzero_last_aud),
      n = 30, width = 200)

cat("\nTOTAL historical value cells corrected (1998-2020, excluding gas-tax CPI deflation):",
    sum(diff_rows$cells_98_20_val_changed), "\n")
cat("TOTAL historical NA cells repaired (1998-2020, incl. DC, w_gg_rr_21 2019-20, pre-onset 0s):",
    sum(diff_rows$cells_98_20_bw_na_filled), "\n")
cat("TOTAL state-year policy transitions in 2021-2026 (non-gas-tax):",
    sum(diff_rows$state_year_transitions_2021_2026[diff_rows$bw_var != "z_gasoline_tax"]), "\n")
cat("TOTAL state-year transitions in 2021-2026 (incl. gas-tax):",
    sum(diff_rows$state_year_transitions_2021_2026), "\n")

# -------------------------------------------------------------------------
# 5. Cross-policy logical coherence checks (all 1,479 state-years)
# -------------------------------------------------------------------------
cat("\n--- Cross-Policy Internal Coherence Checks (1998-2026) ---\n")
# Check 1: w4_rps_audited >= 2 vs x_rps_binding_audited > 0
rps_mismatch <- pol_all %>%
  filter((w4_rps_audited >= 2 & x_rps_binding_audited == 0) |
         (w4_rps_audited < 2 & x_rps_binding_audited > 0)) %>%
  select(abb, year, w4_rps_audited, x_rps_binding_audited, w4_rps_ces_flag)
cat("RPS categorical >=2 vs binding % >0 mismatches (expected: early ramp years before 1st compliance yr, or CES-only NC/OR/VA):",
    nrow(rps_mismatch), "rows across states:", paste(sort(unique(rps_mismatch$abb)), collapse=", "), "\n")
print(rps_mismatch %>% group_by(abb) %>% summarise(yrs = paste0(min(year), "-", max(year), " (n=", n(), ")"),
                                                   w4 = paste(unique(w4_rps_audited), collapse=","),
                                                   x = paste(unique(x_rps_binding_audited), collapse=","), .groups="drop"), n = 30)

# Check 2: w_ee_21 == 2 vs x_eers > 0
ee_mismatch <- pol_all %>%
  filter(!is.na(x_eers), (w_ee_21 == 2 & x_eers == 0) | (w_ee_21 < 2 & x_eers > 0)) %>%
  select(abb, year, w_ee_21, x_eers)
cat("\nw_ee_21 == 2 vs x_eers > 0 mismatches:", nrow(ee_mismatch), "rows across states:",
    paste(sort(unique(ee_mismatch$abb)), collapse=", "), "\n")
if (nrow(ee_mismatch) > 0) {
  print(ee_mismatch %>% group_by(abb) %>% summarise(yrs = paste0(min(year), "-", max(year), " (n=", n(), ")"),
                                                    w_ee = paste(unique(w_ee_21), collapse=","),
                                                    x_eers = paste(unique(x_eers), collapse=","), .groups="drop"), n = 30)
}

# Check 3: environment_ghg_cap_audited == 1 vs w_gg_rr_21 == 2 (every cap-and-trade state should have mandatory GHG reporting!)
cap_rr_mismatch <- pol_all %>%
  filter(environment_ghg_cap_audited == 1 & w_gg_rr_21 < 2) %>%
  select(abb, year, environment_ghg_cap_audited, w_gg_rr_21)
cat("\nGHG cap == 1 but GHG reporting < 2:", nrow(cap_rr_mismatch), "rows\n")
if (nrow(cap_rr_mismatch) > 0) print(cap_rr_mismatch, n = 30)

# Check 4: acc2_zev_mandate == 1 vs environment_CA_car_emissions_standards_21 == 1
acc_mismatch <- pol_all %>%
  filter(acc2_zev_mandate == 1 & environment_CA_car_emissions_standards_21 != 1)
cat("ACC II == 1 but CA clean cars != 1:", nrow(acc_mismatch), "rows\n")

# Save clean consolidated 25-policy panel
write_csv(pol_all, file.path(dc_dir, "policies_audited_extended_1998_2026.csv"))
cat("\nSaved policies_audited_extended_1998_2026.csv:", nrow(pol_all), "rows x", ncol(pol_all), "cols.\n")
