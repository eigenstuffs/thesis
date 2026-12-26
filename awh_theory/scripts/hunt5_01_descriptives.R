#!/usr/bin/env Rscript
# hunt5_01_descriptives.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery")
# Comprehensive descriptives, missingness, unit checks, positivity/overlap, and long-run trajectories.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(purrr)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory"
out_dir  <- file.path(base_dir, "outputs")

# IMMEDIATE QUARANTINE FILTER
df <- readRDS(file.path(base_dir, "data/theory_panel_1998_2026.rds")) %>%
  filter(split == "discovery")

stopifnot(length(unique(df$abb)) == 35, all(df$split == "discovery"), !("DC" %in% df$abb))

cat("=================================================================\n")
cat("HUNT 5: QUARANTINE CHECK PASSED\n")
cat("=================================================================\n")
cat(sprintf("Discovery states (N = %d): %s\n",
            length(unique(df$abb)), paste(sort(unique(df$abb)), collapse = ", ")))
cat(sprintf("Rows: %d, Cols: %d, Years: %d to %d\n\n",
            nrow(df), ncol(df), min(df$year), max(df$year)))

# 1. Column inventory for relevant patterns
patterns <- "price|ratio|seds_|irt|policy|rps|ces|ghg|cap|eers|decoupl|publicbenefit|netmeter|dereg|realgdp|comp_|gdp|wage|job|union|pop|deflator|cpi|lbnl|ipp|solar|coal|mining|mfg|util|const|prof|w4_|x_|z_|environment_|ideology|leg|unified"
rel_cols <- names(df)[str_detect(tolower(names(df)), patterns)]

col_inv <- map_dfr(rel_cols, function(cn) {
  v <- df[[cn]]
  non_na <- !is.na(v)
  yrs <- df$year[non_na]
  tibble(
    var = cn,
    class = paste(class(v), collapse = "/"),
    n_non_na = sum(non_na),
    n_states = length(unique(df$abb[non_na])),
    min_yr = ifelse(length(yrs) > 0, min(yrs), NA_real_),
    max_yr = ifelse(length(yrs) > 0, max(yrs), NA_real_),
    n_unique = length(unique(v[non_na])),
    min_val = if (is.numeric(v) && sum(non_na) > 0) min(v, na.rm = TRUE) else NA_real_,
    p50_val = if (is.numeric(v) && sum(non_na) > 0) median(v, na.rm = TRUE) else NA_real_,
    mean_val = if (is.numeric(v) && sum(non_na) > 0) mean(v, na.rm = TRUE) else NA_real_,
    max_val = if (is.numeric(v) && sum(non_na) > 0) max(v, na.rm = TRUE) else NA_real_
  )
})
write_csv(col_inv, file.path(out_dir, "hunt5_01_var_inventory.csv"))
cat("Saved full variable inventory (", nrow(col_inv), " vars) to hunt5_01_var_inventory.csv\n\n")

# Print key subsets of column inventory
cat("--- KEY PRICE, POLICY, DEREG, BEA, UNION VARIABLES ---\n")
key_vars <- c(
  "electricityprice_res_real2024", "electricityprice_ind_real2024", "electricityprice_com_real2024",
  "electricityprice_real2024", "electricityprice_res_nominal", "electricityprice_ind_nominal",
  "res_ind_price_ratio", "ln_p_elec_res", "ln_p_elec_ind", "ln_res_ind_ratio",
  "seds_ESRCD", "seds_ESCCD", "seds_ESICD", "seds_NGRCD", "seds_NGCCD", "seds_NGICD", "seds_NGEID",
  "EverDeregulated", "UtilityDereg", "Gen_IPP_Share",
  "irt_audited_2026", "irt_audited_2026_lag1",
  "policy_zscore_binding", "policy_zscore_binding_lag1",
  "policy_count_elec_binding", "policy_count_elec_binding_lag1",
  "policy_count_binding", "policy_count_binding_lag1",
  "x_rps_binding_audited", "x_rps_binding_audited_lag1",
  "lbnl_rps_effective_target_pct", "lbnl_rps_effective_target_pct_lag1",
  "lbnl_rps_cost_pct_bill", "lbnl_rps_cost_pct_bill_lag1",
  "lbnl_rps_applicable_share", "rps_exempt_load_share",
  "environment_ghg_cap_audited", "environment_ghg_cap_audited_lag1",
  "x_eers", "x_eers_lag1",
  "w4_electric_decoupling_21", "w4_gas_decoupling_21",
  "environment_publicbenefit_funds_21", "w4_rps_audited", "is_100_ces",
  "realgdp_all", "realgdp_utilities", "realgdp_manufacturing", "realgdp_mining_og", "realgdp_construction", "realgdp_prof_sci_tech",
  "comp_all", "comp_utilities", "comp_manufacturing", "comp_mining_og", "comp_construction",
  "gdp_real2017_musd", "gdp_real2017_percapita_usd", "gdp_nominal_musd", "gdp_deflator_2017",
  "jobs_percapita", "wages_per_totaljob_real2024", "pop",
  "unionizationrate_pct", "Union_Construction", "Union_Manufacturing", "Union_Private", "Union_Public",
  "sh_realgdp_mining_og", "sh_realgdp_utilities", "sh_realgdp_mfg", "sh_realgdp_prof"
)
key_inv <- col_inv %>% filter(var %in% key_vars)
print(key_inv, n = 100, width = 160)

# Print any vars matching decoupling, publicbenefit, electricityprice, deflator, cpi, rps, cap, eers, union not in key_vars
cat("\n--- OTHER MATCHING VARS (checking exact names) ---\n")
other_interesting <- names(df)[str_detect(tolower(names(df)), "decoupl|publicbenefit|pbf|price|deflator|cpi|wage|comp_|realgdp|rps|ces|cap|eers|union|dereg|netmeter|seds_es|seds_ng|bill|cost")]
cat(paste(sort(other_interesting), collapse = "\n"), "\n\n")

# 2. Check exact BEA units & nominal vs real relationship on 3 sample rows (2017 and 2024)
cat("--- UNIT CHECK: BEA REALGDP vs COMP vs NOMINAL/REAL GDP (CA, OH, TX in 2017 & 2023) ---\n")
sample_states <- intersect(c("CA", "OH", "TX", "NY", "IL", "WA", "FL"), unique(df$abb))[1:3]
unit_cols <- intersect(c("abb", "year", "pop", "gdp_real2017_musd", "gdp_nominal_musd", "gdp_deflator_2017",
                         "cpi_u_annual", "realgdp_all", "realgdp_utilities", "comp_all", "comp_utilities",
                         "electricityprice_res_nominal", "electricityprice_ind_nominal",
                         "electricityprice_res_real2024", "electricityprice_ind_real2024",
                         "seds_ESRCD", "seds_ESICD", "seds_NGRCD", "seds_NGICD"), names(df))
print(df %>% filter(abb %in% sample_states, year %in% c(2017, 2023)) %>% select(all_of(unit_cols)), width = 200)

# 3. Missingness by year for core price & BEA & policy vars (1998-2026)
cat("\n--- YEAR COVERAGE TABLE (count of non-NA out of 35 Discovery states) ---\n")
cov_tbl <- df %>%
  group_by(year) %>%
  summarise(
    p_res = sum(!is.na(electricityprice_res_real2024)),
    p_ind = sum(!is.na(electricityprice_ind_real2024)),
    ratio = sum(!is.na(res_ind_price_ratio)),
    ng_res = sum(!is.na(seds_NGRCD)),
    ng_ind = sum(!is.na(seds_NGICD)),
    irt = sum(!is.na(irt_audited_2026)),
    lbnl_eff = sum(!is.na(lbnl_rps_effective_target_pct)),
    lbnl_cost = sum(!is.na(lbnl_rps_cost_pct_bill)),
    realgdp_u = sum(!is.na(realgdp_utilities)),
    comp_u = sum(!is.na(comp_utilities)),
    union = sum(!is.na(unionizationrate_pct)),
    .groups = "drop"
  )
print(cov_tbl, n = 35, width = 160)

# 4. State-level Deregulation & Policy Adoption Positivity / Overlap Matrix
cat("\n--- POSITIVITY / OVERLAP MATRIX: DEREGULATED vs REGULATED PUC (35 DISCOVERY STATES) ---\n")
state_summary <- df %>%
  filter(year <= 2025) %>%
  group_by(abb) %>%
  summarise(
    EverDereg = first(na.omit(EverDeregulated)),
    max_UtilDereg = suppressWarnings(max(UtilityDereg, na.rm = TRUE)),
    ever_rps_bind = as.integer(any(x_rps_binding_audited > 0, na.rm = TRUE)),
    first_yr_rps_bind = ifelse(any(x_rps_binding_audited > 0, na.rm = TRUE),
                               min(year[x_rps_binding_audited > 0], na.rm = TRUE), NA_real_),
    ever_100_ces = as.integer(any(is_100_ces == 1, na.rm = TRUE)),
    first_yr_100_ces = ifelse(any(is_100_ces == 1, na.rm = TRUE),
                              min(year[is_100_ces == 1], na.rm = TRUE), NA_real_),
    ever_ghg_cap = as.integer(any(environment_ghg_cap_audited > 0, na.rm = TRUE)),
    first_yr_ghg_cap = ifelse(any(environment_ghg_cap_audited > 0, na.rm = TRUE),
                              min(year[environment_ghg_cap_audited > 0], na.rm = TRUE), NA_real_),
    ever_eers = as.integer(any(x_eers > 0, na.rm = TRUE)),
    first_yr_eers = ifelse(any(x_eers > 0, na.rm = TRUE),
                           min(year[x_eers > 0], na.rm = TRUE), NA_real_),
    ever_elec_decoupl = as.integer(any(w4_electric_decoupling_21 > 0, na.rm = TRUE)),
    first_yr_elec_decoupl = ifelse(any(w4_electric_decoupling_21 > 0, na.rm = TRUE),
                                   min(year[w4_electric_decoupling_21 > 0], na.rm = TRUE), NA_real_),
    ever_gas_decoupl = as.integer(any(w4_gas_decoupling_21 > 0, na.rm = TRUE)),
    first_yr_gas_decoupl = ifelse(any(w4_gas_decoupling_21 > 0, na.rm = TRUE),
                                  min(year[w4_gas_decoupling_21 > 0], na.rm = TRUE), NA_real_),
    ever_pbf = as.integer(any(environment_publicbenefit_funds_21 > 0, na.rm = TRUE)),
    first_yr_pbf = ifelse(any(environment_publicbenefit_funds_21 > 0, na.rm = TRUE),
                          min(year[environment_publicbenefit_funds_21 > 0], na.rm = TRUE), NA_real_),
    ever_lbnl_cost = as.integer(any(!is.na(lbnl_rps_cost_pct_bill) & lbnl_rps_cost_pct_bill > 0)),
    irt_1998 = irt_audited_2026[year == 1998][1],
    irt_2025 = irt_audited_2026[year == 2025][1],
    d_irt_98_25 = irt_2025 - irt_1998,
    p_res_1998 = electricityprice_res_real2024[year == 1998][1],
    p_res_2025 = electricityprice_res_real2024[year == 2025][1],
    p_ind_1998 = electricityprice_ind_real2024[year == 1998][1],
    p_ind_2025 = electricityprice_ind_real2024[year == 2025][1],
    ratio_1998 = res_ind_price_ratio[year == 1998][1],
    ratio_2025 = res_ind_price_ratio[year == 2025][1],
    d_ratio_98_25 = ratio_2025 - ratio_1998,
    d_ln_ratio_98_25 = log(ratio_2025) - log(ratio_1998),
    ng_ratio_1998 = ifelse(!is.na(seds_NGRCD[year == 1998][1]) & !is.na(seds_NGICD[year == 1998][1]),
                           seds_NGRCD[year == 1998][1] / seds_NGICD[year == 1998][1], NA_real_),
    ng_ratio_2024 = ifelse(!is.na(seds_NGRCD[year == 2024][1]) & !is.na(seds_NGICD[year == 2024][1]),
                           seds_NGRCD[year == 2024][1] / seds_NGICD[year == 2024][1], NA_real_),
    .groups = "drop"
  ) %>%
  arrange(desc(EverDereg), desc(irt_2025))

write_csv(state_summary, file.path(out_dir, "hunt5_01_state_summary.csv"))

print(state_summary %>% select(abb, EverDereg, ever_rps_bind, ever_100_ces, ever_ghg_cap, ever_eers,
                               ever_elec_decoupl, ever_gas_decoupl, ever_pbf, irt_2025, ratio_1998, ratio_2025, d_ratio_98_25),
      n = 40, width = 180)

cat("\n--- POSITIVITY CROSS-TAB: POLICY ADOPTION BY EverDeregulated ---\n")
pos_tab <- state_summary %>%
  group_by(EverDereg) %>%
  summarise(
    n_states = n(),
    rps_bind = sum(ever_rps_bind),
    rps_bind_post98 = sum(!is.na(first_yr_rps_bind) & first_yr_rps_bind > 1998),
    ces_100 = sum(ever_100_ces),
    ghg_cap = sum(ever_ghg_cap),
    eers = sum(ever_eers),
    eers_post98 = sum(!is.na(first_yr_eers) & first_yr_eers > 1998),
    elec_decoupl = sum(ever_elec_decoupl),
    elec_decoupl_post98 = sum(!is.na(first_yr_elec_decoupl) & first_yr_elec_decoupl > 1998),
    gas_decoupl = sum(ever_gas_decoupl),
    gas_decoupl_post98 = sum(!is.na(first_yr_gas_decoupl) & first_yr_gas_decoupl > 1998),
    pbf = sum(ever_pbf),
    pbf_post98 = sum(!is.na(first_yr_pbf) & first_yr_pbf > 1998),
    lbnl_cost = sum(ever_lbnl_cost),
    .groups = "drop"
  )
print(pos_tab, width = 180)
write_csv(pos_tab, file.path(out_dir, "hunt5_01_positivity_dereg.csv"))

# 5. Long-run price trajectories by Deregulation and by Policy Stringency (2025 IRT halves/tertiles)
cat("\n--- LONG-RUN TRAJECTORIES (1998, 2005, 2010, 2015, 2020, 2025) BY EverDeregulated ---\n")
traj_dereg <- df %>%
  filter(year %in% c(1998, 2000, 2005, 2010, 2015, 2020, 2024, 2025)) %>%
  group_by(EverDeregulated, year) %>%
  summarise(
    n = n(),
    p_res = mean(electricityprice_res_real2024, na.rm = TRUE),
    p_ind = mean(electricityprice_ind_real2024, na.rm = TRUE),
    ratio = mean(res_ind_price_ratio, na.rm = TRUE),
    ln_ratio = mean(ln_res_ind_ratio, na.rm = TRUE),
    ng_res = mean(seds_NGRCD, na.rm = TRUE),
    ng_ind = mean(seds_NGICD, na.rm = TRUE),
    ng_ratio = mean(seds_NGRCD / seds_NGICD, na.rm = TRUE),
    irt = mean(irt_audited_2026, na.rm = TRUE),
    .groups = "drop"
  )
print(traj_dereg, n = 30, width = 160)
write_csv(traj_dereg, file.path(out_dir, "hunt5_01_traj_dereg.csv"))

# Split by 2025 policy stringency tertiles
state_tertiles <- state_summary %>%
  mutate(
    policy_tertile = ntile(irt_2025, 3),
    policy_group = factor(policy_tertile, levels = 1:3, labels = c("Low_IRT_T1", "Mid_IRT_T2", "High_IRT_T3")),
    d_irt_group = ifelse(d_irt_98_25 >= median(d_irt_98_25, na.rm = TRUE), "High_dIRT", "Low_dIRT")
  ) %>%
  select(abb, policy_group, d_irt_group)

cat("\n--- LONG-RUN TRAJECTORIES BY 2025 POLICY STRINGENCY TERTILE ---\n")
traj_pol <- df %>%
  left_join(state_tertiles, by = "abb") %>%
  filter(year %in% c(1998, 2000, 2005, 2010, 2015, 2020, 2024, 2025)) %>%
  group_by(policy_group, year) %>%
  summarise(
    n = n(),
    p_res = mean(electricityprice_res_real2024, na.rm = TRUE),
    p_ind = mean(electricityprice_ind_real2024, na.rm = TRUE),
    ratio = mean(res_ind_price_ratio, na.rm = TRUE),
    ln_ratio = mean(ln_res_ind_ratio, na.rm = TRUE),
    ng_ratio = mean(seds_NGRCD / seds_NGICD, na.rm = TRUE),
    irt = mean(irt_audited_2026, na.rm = TRUE),
    .groups = "drop"
  )
print(traj_pol, n = 30, width = 160)
write_csv(traj_pol, file.path(out_dir, "hunt5_01_traj_policy_tertile.csv"))

# 6. Check 2x2 cell means: EverDereg x Policy Stringency (1998 vs 2025)
cat("\n--- 2x2 LONG-RUN CHANGE (1998 -> 2025): EverDereg x High/Low 2025 IRT ---\n")
ss2 <- state_summary %>%
  mutate(high_irt25 = as.integer(irt_2025 >= median(irt_2025, na.rm = TRUE))) %>%
  group_by(EverDereg, high_irt25) %>%
  summarise(
    n = n(),
    states = paste(abb, collapse = ","),
    mean_d_irt = mean(d_irt_98_25, na.rm = TRUE),
    p_res_98 = mean(p_res_1998, na.rm = TRUE),
    p_res_25 = mean(p_res_2025, na.rm = TRUE),
    pct_chg_res = 100 * (mean(log(p_res_2025) - log(p_res_1998), na.rm = TRUE)),
    p_ind_98 = mean(p_ind_1998, na.rm = TRUE),
    p_ind_25 = mean(p_ind_2025, na.rm = TRUE),
    pct_chg_ind = 100 * (mean(log(p_ind_2025) - log(p_ind_1998), na.rm = TRUE)),
    ratio_98 = mean(ratio_1998, na.rm = TRUE),
    ratio_25 = mean(ratio_2025, na.rm = TRUE),
    d_ratio = mean(d_ratio_98_25, na.rm = TRUE),
    d_ln_ratio_pct = 100 * mean(d_ln_ratio_98_25, na.rm = TRUE),
    .groups = "drop"
  )
print(ss2, width = 200)
write_csv(ss2, file.path(out_dir, "hunt5_01_2x2_longrun.csv"))

# 7. Outliers check in prices, ratio, and gas ratio
cat("\n--- EXTREME VALUES / OUTLIERS CHECK (1998-2025) ---\n")
cat("Top 10 res_ind_price_ratio state-years:\n")
print(df %>% filter(year <= 2025) %>% arrange(desc(res_ind_price_ratio)) %>%
        select(abb, year, EverDeregulated, electricityprice_res_real2024, electricityprice_ind_real2024, res_ind_price_ratio, irt_audited_2026) %>% head(10))
cat("\nBottom 10 res_ind_price_ratio state-years:\n")
print(df %>% filter(year <= 2025) %>% arrange(res_ind_price_ratio) %>%
        select(abb, year, EverDeregulated, electricityprice_res_real2024, electricityprice_ind_real2024, res_ind_price_ratio, irt_audited_2026) %>% head(10))
cat("\nTop 10 NG res/ind ratio state-years:\n")
print(df %>% filter(year <= 2024, !is.na(seds_NGRCD), !is.na(seds_NGICD)) %>%
        mutate(ng_ratio = seds_NGRCD / seds_NGICD) %>%
        arrange(desc(ng_ratio)) %>%
        select(abb, year, seds_NGRCD, seds_NGICD, ng_ratio, w4_gas_decoupling_21) %>% head(10))
cat("\nBottom 10 NG res/ind ratio state-years:\n")
print(df %>% filter(year <= 2024, !is.na(seds_NGRCD), !is.na(seds_NGICD)) %>%
        mutate(ng_ratio = seds_NGRCD / seds_NGICD) %>%
        arrange(ng_ratio) %>%
        select(abb, year, seds_NGRCD, seds_NGICD, ng_ratio, w4_gas_decoupling_21) %>% head(10))
