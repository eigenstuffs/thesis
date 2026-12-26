#!/usr/bin/env Rscript
# hunt2_01_descriptives.R
# STRICTLY Discovery 35 (split == "discovery"). Zero access to holdout or DC.
# Full descriptive audit of Territory 1 (LBNL compliance costs/achievement/exemptions),
# Territory 2 (NEM->net billing rollback, RPS/EERS cuts/freezes, ACC II pauses),
# and Territory 3 (Hollowing-out / exemption gradient).

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
})

options(width = 160, pillar.sigfig = 4)

panel_raw <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds")

# HARD QUARANTINE FILTER: IMMEDIATELY DROP ALL NON-DISCOVERY ROWS
df <- panel_raw %>%
  filter(split == "discovery", abb != "DC")
rm(panel_raw)

stopifnot(
  n_distinct(df$abb) == 35,
  all(df$split == "discovery"),
  !("DC" %in% df$abb)
)

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs"

cat("================================================================================\n")
cat("0. QUARANTINE VERIFIED & COLUMN INVENTORY (DISCOVERY 35 ONLY)\n")
cat("================================================================================\n")
cat(sprintf("Rows: %d | States: %d | Years: %d-%d\n",
            nrow(df), n_distinct(df$abb), min(df$year), max(df$year)))
cat("Discovery 35 states:", paste(sort(unique(df$abb)), collapse = ", "), "\n\n")

# Inventory of relevant columns and their year spans
key_patterns <- "lbnl|rps|ces|netmeter|net_bill|decoupl|eers|acc2|zev|irt|policy_count|dereg|ideol|unified|gov|leg|party|mass_|solar|price|p_elec|gen_to_sales|import|nrel|urban|coal|fossil|mining|hydro|nuclear|union|aceee|sh_realgdp|d_"
rel_cols <- sort(grep(key_patterns, names(df), ignore.case = TRUE, value = TRUE))
cat(sprintf("Total columns in panel: %d | Relevant matching columns: %d\n", ncol(df), length(rel_cols)))

col_inv <- lapply(rel_cols, function(cn) {
  v <- df[[cn]]
  non_na <- !is.na(v)
  yrs <- df$year[non_na]
  tibble(
    col = cn,
    class = paste(class(v), collapse = "/"),
    n_non_na = sum(non_na),
    n_states = n_distinct(df$abb[non_na]),
    min_yr = if (length(yrs) > 0) min(yrs) else NA_real_,
    max_yr = if (length(yrs) > 0) max(yrs) else NA_real_,
    n_unique = n_distinct(v[non_na])
  )
}) %>% bind_rows()

write_csv(col_inv, file.path(out_dir, "hunt2_col_inventory.csv"))
print(col_inv, n = 200)

cat("\n================================================================================\n")
cat("1. TERRITORY 1: LBNL COMPLIANCE COSTS, ACHIEVEMENT, SHORTFALL & EXEMPTIONS\n")
cat("================================================================================\n")

lbnl_vars <- c(
  "lbnl_rps_cost_pct_bill",
  "lbnl_rps_achievement_pct",
  "rps_shortfall_pct",
  "lbnl_rps_applicable_share",
  "rps_exempt_load_share",
  "lbnl_rps_target_pct",
  "lbnl_rps_effective_target_pct",
  "x_rps_binding_audited",
  "rps_headline_minus_eff",
  "lbnl_ces_incremental_demand_gwh"
)
lbnl_vars <- intersect(lbnl_vars, names(df))

sum_tbl <- lapply(lbnl_vars, function(v) {
  x <- df[[v]]
  ok <- !is.na(x)
  tibble(
    var = v,
    n = sum(ok),
    n_st = n_distinct(df$abb[ok]),
    yr_min = min(df$year[ok]),
    yr_max = max(df$year[ok]),
    min = min(x[ok]),
    p10 = quantile(x[ok], 0.10),
    p25 = quantile(x[ok], 0.25),
    med = median(x[ok]),
    mean = mean(x[ok]),
    sd = sd(x[ok]),
    p75 = quantile(x[ok], 0.75),
    p90 = quantile(x[ok], 0.90),
    max = max(x[ok])
  )
}) %>% bind_rows()
print(sum_tbl, n = 30)

# By-year summary of LBNL variables
lbnl_by_yr <- df %>%
  group_by(year) %>%
  summarise(
    n_cost = sum(!is.na(lbnl_rps_cost_pct_bill)),
    mean_cost = mean(lbnl_rps_cost_pct_bill, na.rm = TRUE),
    med_cost = median(lbnl_rps_cost_pct_bill, na.rm = TRUE),
    max_cost = suppressWarnings(max(lbnl_rps_cost_pct_bill, na.rm = TRUE)),
    n_ach = sum(!is.na(lbnl_rps_achievement_pct)),
    mean_ach = mean(lbnl_rps_achievement_pct, na.rm = TRUE),
    mean_shortfall = mean(rps_shortfall_pct, na.rm = TRUE),
    n_shortfall_gt5 = sum(rps_shortfall_pct > 5, na.rm = TRUE),
    n_app = sum(!is.na(lbnl_rps_applicable_share) & lbnl_rps_target_pct > 0),
    mean_app_share = mean(lbnl_rps_applicable_share[lbnl_rps_target_pct > 0], na.rm = TRUE),
    mean_eff_tgt = mean(lbnl_rps_effective_target_pct[lbnl_rps_effective_target_pct > 0], na.rm = TRUE),
    mean_hl_minus_eff = mean(rps_headline_minus_eff[x_rps_binding_audited > 0], na.rm = TRUE),
    n_inc_gwh = sum(!is.na(lbnl_ces_incremental_demand_gwh)),
    sum_inc_gwh = sum(lbnl_ces_incremental_demand_gwh, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.x) | is.infinite(.x), NA_real_, .x)))

write_csv(lbnl_by_yr, file.path(out_dir, "hunt2_lbnl_by_year.csv"))
cat("\n--- LBNL Variables by Year (Discovery 35) ---\n")
print(lbnl_by_yr, n = 35)

# By-state summary for all Discovery 35 states that ever had RPS or LBNL data
lbnl_by_st <- df %>%
  group_by(abb) %>%
  summarise(
    ever_rps_audited = as.integer(any(x_rps_binding_audited > 0, na.rm = TRUE)),
    first_rps_yr = suppressWarnings(min(year[x_rps_binding_audited > 0], na.rm = TRUE)),
    max_rps_audited = suppressWarnings(max(x_rps_binding_audited, na.rm = TRUE)),
    rps_2026 = x_rps_binding_audited[year == 2026][1],
    max_eff_tgt = suppressWarnings(max(lbnl_rps_effective_target_pct, na.rm = TRUE)),
    n_cost = sum(!is.na(lbnl_rps_cost_pct_bill)),
    yr_cost_min = suppressWarnings(min(year[!is.na(lbnl_rps_cost_pct_bill)])),
    yr_cost_max = suppressWarnings(max(year[!is.na(lbnl_rps_cost_pct_bill)])),
    mean_cost = mean(lbnl_rps_cost_pct_bill, na.rm = TRUE),
    max_cost = suppressWarnings(max(lbnl_rps_cost_pct_bill, na.rm = TRUE)),
    latest_cost = if (any(!is.na(lbnl_rps_cost_pct_bill))) last(na.omit(lbnl_rps_cost_pct_bill)) else NA_real_,
    n_ach = sum(!is.na(lbnl_rps_achievement_pct)),
    mean_ach = mean(lbnl_rps_achievement_pct, na.rm = TRUE),
    min_ach = suppressWarnings(min(lbnl_rps_achievement_pct, na.rm = TRUE)),
    mean_shortfall = mean(rps_shortfall_pct, na.rm = TRUE),
    max_shortfall = suppressWarnings(max(rps_shortfall_pct, na.rm = TRUE)),
    mean_app_share = mean(lbnl_rps_applicable_share[lbnl_rps_target_pct > 0], na.rm = TRUE),
    min_app_share = suppressWarnings(min(lbnl_rps_applicable_share[lbnl_rps_target_pct > 0], na.rm = TRUE)),
    mean_hl_minus_eff = mean(rps_headline_minus_eff[x_rps_binding_audited > 0], na.rm = TRUE),
    max_hl_minus_eff = suppressWarnings(max(rps_headline_minus_eff[x_rps_binding_audited > 0], na.rm = TRUE)),
    ever_dereg = first(EverDeregulated),
    pre21_ideo = first(pre21_Ideology),
    wind_cf = first(NREL_Wind_MeanCF),
    solar_cf = first(NREL_Solar_MeanCF),
    gen_sales_mean = mean(gen_to_sales, na.rm = TRUE),
    legacy_hydro = max(x_rps_legacy_hydro_flag, na.rm = TRUE),
    ces_flag = max(w4_rps_ces_flag, na.rm = TRUE),
    ren100_flag = max(w4_rps_100_renewables_only_flag, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.x) | is.infinite(.x), NA_real_, .x))) %>%
  arrange(desc(ever_rps_audited), desc(max_cost))

write_csv(lbnl_by_st, file.path(out_dir, "hunt2_lbnl_by_state.csv"))
cat("\n--- LBNL Variables by State (Discovery 35) ---\n")
print(lbnl_by_st %>% select(abb, ever_rps_audited, first_rps_yr, max_rps_audited, max_eff_tgt, n_cost, mean_cost, max_cost, latest_cost, mean_ach, max_shortfall, mean_app_share, mean_hl_minus_eff), n = 35)
print(lbnl_by_st %>% filter(ever_rps_audited == 1 | n_cost > 0 | n_ach > 0) %>% select(abb, ever_dereg, pre21_ideo, wind_cf, solar_cf, gen_sales_mean, legacy_hydro, ces_flag, ren100_flag), n = 35)

# Inspect extreme outliers in cost and achievement
cat("\n--- Top 20 Highest Compliance Cost State-Years (Discovery 35) ---\n")
df %>%
  filter(!is.na(lbnl_rps_cost_pct_bill)) %>%
  arrange(desc(lbnl_rps_cost_pct_bill)) %>%
  select(abb, year, lbnl_rps_cost_pct_bill, lbnl_rps_effective_target_pct, x_rps_binding_audited,
         lbnl_rps_applicable_share, lbnl_rps_achievement_pct, EverDeregulated, gen_to_sales,
         electricityprice_res_real2024) %>%
  head(20) %>%
  print(n = 20)

cat("\n--- Top 20 Largest RPS Shortfalls State-Years (Discovery 35) ---\n")
df %>%
  filter(!is.na(rps_shortfall_pct), rps_shortfall_pct > 0) %>%
  arrange(desc(rps_shortfall_pct)) %>%
  select(abb, year, lbnl_rps_achievement_pct, rps_shortfall_pct, lbnl_rps_cost_pct_bill,
         lbnl_rps_effective_target_pct, x_rps_binding_audited, EverDeregulated, gen_to_sales) %>%
  head(20) %>%
  print(n = 20)

cat("\n================================================================================\n")
cat("2A. TERRITORY 2A: NET METERING -> NET BILLING TRANSITIONS (DISCOVERY 35)\n")
cat("================================================================================\n")

cat("Value counts of netmeter_retail_vs_netbilling across Discovery 35:\n")
print(table(df$netmeter_retail_vs_netbilling, useNA = "ifany"))

# Check all columns containing 'netmeter' or 'decoupl'
nm_cols <- grep("netmeter|net_bill|decoupl", names(df), ignore.case = TRUE, value = TRUE)
cat("Net-metering & decoupling columns:", paste(nm_cols, collapse = ", "), "\n")

# Full state-by-state NEM history
nem_hist <- df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    prev_nem = lag(netmeter_retail_vs_netbilling, 1),
    changed = !is.na(netmeter_retail_vs_netbilling) & !is.na(prev_nem) & (netmeter_retail_vs_netbilling != prev_nem)
  ) %>%
  summarise(
    ever_retail_nem = as.integer(any(netmeter_retail_vs_netbilling == "retail_nem", na.rm = TRUE)),
    first_retail_yr = suppressWarnings(min(year[netmeter_retail_vs_netbilling == "retail_nem"], na.rm = TRUE)),
    ever_shifted = as.integer(any(net_billing_shifted == 1, na.rm = TRUE)),
    first_shift_yr = suppressWarnings(min(year[net_billing_shifted == 1], na.rm = TRUE)),
    left_retail_yr = suppressWarnings(min(year[prev_nem == "retail_nem" & netmeter_retail_vs_netbilling != "retail_nem"], na.rm = TRUE)),
    regime_2015 = netmeter_retail_vs_netbilling[year == 2015][1],
    regime_2020 = netmeter_retail_vs_netbilling[year == 2020][1],
    regime_2026 = netmeter_retail_vs_netbilling[year == 2026][1],
    transitions = paste(year[changed], paste0(prev_nem[changed], "->", netmeter_retail_vs_netbilling[changed]), sep = ":", collapse = "; "),
    ever_dereg = first(EverDeregulated),
    pre21_dereg = first(pre21_Dereg),
    decoupl_2015 = w4_electric_decoupling_21[year == 2015][1],
    decoupl_2020 = w4_electric_decoupling_21[year == 2020][1],
    decoupl_2026 = w4_electric_decoupling_21[year == 2026][1],
    ever_decoupl = max(w4_electric_decoupling_21, na.rm = TRUE),
    pre21_ideo = first(pre21_Ideology),
    solar_res_2024 = solar_res_share_res_elec[year == 2024][1],
    solar_dist_2024 = solar_dist_share_tot_elec[year == 2024][1],
    p_res_2024 = electricityprice_res_real2024[year == 2024][1],
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.infinite(.x) | is.nan(.x), NA_real_, .x))) %>%
  arrange(left_retail_yr, first_shift_yr, abb)

write_csv(nem_hist, file.path(out_dir, "hunt2_nem_transitions.csv"))
cat("\n--- Full State-by-State Net Metering Transitions (Discovery 35) ---\n")
print(nem_hist %>% select(abb, first_retail_yr, left_retail_yr, first_shift_yr, regime_2015, regime_2026, ever_dereg, ever_decoupl, pre21_ideo, solar_res_2024), n = 35)
cat("\n--- Exact Transition Strings ---\n")
print(nem_hist %>% filter(transitions != "") %>% select(abb, transitions), n = 35)

# Detailed covariates AT transition year (and t-1) for every state leaving retail_nem
cat("\n--- Lagged (t-1) Covariates at Year of Leaving retail_nem ---\n")
df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    prev_nem = lag(netmeter_retail_vs_netbilling, 1),
    lag_solar_res = lag(solar_res_share_res_elec, 1),
    lag_solar_dist = lag(solar_dist_share_tot_elec, 1),
    lag_p_res = lag(electricityprice_res_real2024, 1),
    lag_decoupl = lag(w4_electric_decoupling_21, 1),
    lag_dereg = lag(UtilityDereg, 1),
    lag_ideo = lag(Ideology, 1),
    lag_unifrep = lag(UnifiedRep, 1)
  ) %>%
  ungroup() %>%
  filter(prev_nem == "retail_nem" & netmeter_retail_vs_netbilling != "retail_nem") %>%
  select(abb, year, new_regime = netmeter_retail_vs_netbilling, lag_solar_res, lag_solar_dist,
         lag_p_res, EverDeregulated, lag_dereg, lag_decoupl, pre21_Ideology, lag_ideo, lag_unifrep) %>%
  arrange(year, abb) %>%
  print(n = 35)

# Check solar_res_share_res_elec & solar_dist_share_tot_elec distribution (units sanity check!)
cat("\n--- Solar Penetration Distribution (2015-2024, Discovery 35) ---\n")
df %>%
  filter(year >= 2015, year <= 2024) %>%
  summarise(
    n_res = sum(!is.na(solar_res_share_res_elec)),
    min_res = min(solar_res_share_res_elec, na.rm = TRUE),
    p50_res = median(solar_res_share_res_elec, na.rm = TRUE),
    p90_res = quantile(solar_res_share_res_elec, 0.90, na.rm = TRUE),
    max_res = max(solar_res_share_res_elec, na.rm = TRUE),
    p50_dist = median(solar_dist_share_tot_elec, na.rm = TRUE),
    max_dist = max(solar_dist_share_tot_elec, na.rm = TRUE)
  ) %>% print()

cat("Top 10 states by solar_res_share_res_elec in 2024:\n")
df %>% filter(year == 2024) %>% arrange(desc(solar_res_share_res_elec)) %>%
  select(abb, solar_res_share_res_elec, solar_dist_share_tot_elec, seds_SORCB, seds_ESRCB, netmeter_retail_vs_netbilling, EverDeregulated, w4_electric_decoupling_21) %>%
  head(15) %>% print(n = 15)

# Positivity / Overlap check for NEM rollback risk set (states that ever had retail_nem)
cat("\n--- Positivity / Overlap: EverDeregulated x Decoupling (2015) x Ideology (states ever retail_nem) ---\n")
nem_risk <- nem_hist %>%
  filter(ever_retail_nem == 1) %>%
  mutate(
    ideo_grp = ifelse(pre21_ideo < 0, "Blue (ideo<0)", "Red (ideo>=0)"),
    dereg_grp = ifelse(ever_dereg == 1, "Dereg", "Regulated"),
    decoupl_grp = ifelse(ever_decoupl == 1, "EverDecoupl", "NoDecoupl"),
    left_retail = as.integer(!is.na(left_retail_yr))
  )
nem_risk %>%
  group_by(dereg_grp, decoupl_grp, ideo_grp) %>%
  summarise(
    n_states = n(),
    n_left = sum(left_retail),
    rate_left = mean(left_retail),
    states = paste(abb, collapse = ","),
    left_states = paste(abb[left_retail == 1], collapse = ","),
    .groups = "drop"
  ) %>% print(n = 20)

cat("\n================================================================================\n")
cat("2B. TERRITORY 2B: RPS/EERS CUTS, FREEZES, SLOWDOWNS & ACC II PAUSES (2010-2026)\n")
cat("================================================================================\n")

# Every negative change in RPS, LBNL effective RPS, EERS, binding policy count, or large negative d_irt
reversals <- df %>%
  filter(year >= 2005) %>%
  filter(
    (!is.na(d_rps_binding) & d_rps_binding < 0) |
    (!is.na(d_lbnl_eff_rps) & d_lbnl_eff_rps < -0.5) |
    (!is.na(d_eers) & d_eers < 0) |
    (!is.na(d_policy_count_binding) & d_policy_count_binding < 0)
  ) %>%
  select(abb, year, x_rps_binding_audited, d_rps_binding, lbnl_rps_effective_target_pct, d_lbnl_eff_rps,
         x_eers, d_eers, policy_count_binding, d_policy_count_binding, d_irt,
         lbnl_rps_cost_pct_bill, rps_shortfall_pct, pre21_Ideology) %>%
  arrange(year, abb)

write_csv(reversals, file.path(out_dir, "hunt2_policy_reversals_raw.csv"))
cat(sprintf("Total state-year negative policy changes (RPS/effRPS/EERS/count, 2005-2026): %d\n", nrow(reversals)))
print(reversals, n = 100)

# ACC II / ZEV pause columns check
acc_cols <- grep("acc2|zev|pause|repeal|rollback|freeze", names(df), ignore.case = TRUE, value = TRUE)
cat("\nACC2 / ZEV / pause / rollback columns:", paste(acc_cols, collapse = ", "), "\n")
if ("acc2_state_pause_2526" %in% names(df)) {
  cat("States with acc2_state_pause_2526 (checking 2024-2026 values):\n")
  df %>%
    filter(year %in% 2022:2026) %>%
    group_by(abb) %>%
    summarise(
      acc2_pause_max = suppressWarnings(max(acc2_state_pause_2526, na.rm = TRUE)),
      acc2_pause_25 = acc2_state_pause_2526[year == 2025][1],
      acc2_pause_26 = acc2_state_pause_2526[year == 2026][1],
      across(any_of(setdiff(acc_cols, "acc2_state_pause_2526")), ~ suppressWarnings(max(.x, na.rm = TRUE))),
      .groups = "drop"
    ) %>%
    filter(if_any(-abb, ~ !is.na(.x) & is.finite(.x) & .x != 0)) %>%
    print(n = 35)
}

# Check RPS freezes / plateaus among RPS adopters (2015-2026)
cat("\n--- RPS Trajectory 2015 vs 2020 vs 2026 among Discovery 35 RPS states ---\n")
df %>%
  group_by(abb) %>%
  filter(any(x_rps_binding_audited > 0, na.rm = TRUE)) %>%
  summarise(
    rps_2015 = x_rps_binding_audited[year == 2015][1],
    rps_2020 = x_rps_binding_audited[year == 2020][1],
    rps_2026 = x_rps_binding_audited[year == 2026][1],
    chg_15_26 = rps_2026 - rps_2015,
    chg_20_26 = rps_2026 - rps_2020,
    max_cost_pre20 = suppressWarnings(max(lbnl_rps_cost_pct_bill[year <= 2020], na.rm = TRUE)),
    mean_cost_all = mean(lbnl_rps_cost_pct_bill, na.rm = TRUE),
    max_shortfall_pre20 = suppressWarnings(max(rps_shortfall_pct[year <= 2020], na.rm = TRUE)),
    pre21_ideo = first(pre21_Ideology),
    ever_dereg = first(EverDeregulated),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.infinite(.x) | is.nan(.x), NA_real_, .x))) %>%
  arrange(chg_15_26, pre21_ideo) %>%
  print(n = 35)

cat("\n================================================================================\n")
cat("3. TERRITORY 3: HOLLOWING-OUT / EXEMPTION GRADIENT DESCRIPTIVES\n")
cat("================================================================================\n")
rps_design_cols <- grep("rps|ces|hydro|nuclear", names(df), ignore.case = TRUE, value = TRUE)
cat("All RPS/CES/hydro/nuclear columns:", paste(rps_design_cols, collapse = ", "), "\n")

df %>%
  group_by(abb) %>%
  filter(any(x_rps_binding_audited > 0 | lbnl_rps_target_pct > 0, na.rm = TRUE)) %>%
  summarise(
    first_rps_yr = suppressWarnings(min(year[x_rps_binding_audited > 0], na.rm = TRUE)),
    mean_exempt_share = mean(rps_exempt_load_share, na.rm = TRUE),
    exempt_2023 = rps_exempt_load_share[year == 2023][1],
    mean_hl_minus_eff = mean(rps_headline_minus_eff[x_rps_binding_audited > 0], na.rm = TRUE),
    hl_minus_eff_2023 = rps_headline_minus_eff[year == 2023][1],
    ratio_eff_hl_2023 = ifelse(x_rps_binding_audited[year == 2023][1] > 0,
                               lbnl_rps_effective_target_pct[year == 2023][1] / x_rps_binding_audited[year == 2023][1],
                               NA_real_),
    legacy_hydro = max(x_rps_legacy_hydro_flag, na.rm = TRUE),
    ces_flag = max(w4_rps_ces_flag, na.rm = TRUE),
    ren100_flag = max(w4_rps_100_renewables_only_flag, na.rm = TRUE),
    w4_rps_max = max(w4_rps_audited, na.rm = TRUE),
    ever_dereg = first(EverDeregulated),
    base_ideo = first(Base_Ideology),
    pre21_ideo = first(pre21_Ideology),
    base_coal = first(Base_CoalGen_Share),
    base_mining = first(Base_MiningGDP_Share),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.infinite(.x) | is.nan(.x), NA_real_, .x))) %>%
  arrange(desc(mean_exempt_share)) %>%
  print(n = 35)

cat("\nDONE hunt2_01_descriptives.R\n")
