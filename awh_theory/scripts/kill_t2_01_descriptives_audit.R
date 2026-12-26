#!/usr/bin/env Rscript
# kill_t2_01_descriptives_audit.R
# Full 50-state + DC descriptive audit (Discovery 35 vs Holdout 15 vs DC)
# for Candidate Theory 2: "The Market-Structure Dilemma & The Broken Green Spiral"

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
})

options(width = 180)
cat("Working directory:", getwd(), "\n")

panel <- readRDS("awh_theory/data/theory_panel_1998_2026.rds")
out_dir <- "awh_theory/outputs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cat(sprintf("Panel dims: %d rows x %d cols | States: %d | Splits:\n",
            nrow(panel), ncol(panel), n_distinct(panel$abb)))
print(panel %>% distinct(abb, split) %>% count(split))

# Map CensusDivision -> 4 Census Regions cleanly
div_to_reg <- c(
  "New England" = "Northeast", "Middle Atlantic" = "Northeast",
  "East North Central" = "Midwest", "West North Central" = "Midwest",
  "South Atlantic" = "South", "East South Central" = "South", "West South Central" = "South",
  "Mountain" = "West", "Pacific" = "West"
)

cat("\nUnique CensusDivision values:\n")
print(sort(unique(panel$CensusDivision), na.last = TRUE))

panel <- panel %>%
  mutate(region4 = unname(div_to_reg[as.character(CensusDivision)]))

cat("Missing region4 states:\n")
print(panel %>% filter(is.na(region4)) %>% distinct(abb, CensusDivision, split))

# Check UtilityDereg, EverDeregulated, pre21_Dereg across ALL 51 jurisdictions
cat("\n================================================================================\n")
cat("1. MARKET STRUCTURE AUDIT (ALL 51 JURISDICTIONS)\n")
cat("================================================================================\n")
mkt_audit <- panel %>%
  arrange(abb, year) %>%
  group_by(abb, split, region4) %>%
  summarise(
    EverDereg = first(EverDeregulated),
    pre21_Dereg = first(pre21_Dereg),
    dereg_yrs_2000_2020 = sum(UtilityDereg == 1, na.rm = TRUE),
    first_dereg_yr = suppressWarnings(min(year[UtilityDereg == 1], na.rm = TRUE)),
    last_dereg_yr = suppressWarnings(max(year[UtilityDereg == 1], na.rm = TRUE)),
    gen_ipp_2019 = mean(Gen_IPP_Share[year %in% 2018:2020], na.rm = TRUE),
    base_gen_to_sales = mean(gen_to_sales[year %in% 1998:2006], na.rm = TRUE),
    base_net_import = 1 - base_gen_to_sales,
    base_elisb_imp = mean(elisb_net_import_share[year %in% 1998:2006], na.rm = TRUE),
    ever_rps = as.integer(any(x_rps_binding_audited > 0, na.rm = TRUE)),
    has_lbnl_cost = as.integer(any(!is.na(lbnl_rps_cost_pct_bill))),
    n_cost_yrs = sum(!is.na(lbnl_rps_cost_pct_bill)),
    pre21_ideo = first(pre21_Ideology),
    base_ideo = first(Base_Ideology),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.infinite(.x) | is.nan(.x), NA_real_, .x))) %>%
  arrange(split, desc(pre21_Dereg), desc(EverDereg), abb)

print(mkt_audit, n = 55)
write_csv(mkt_audit, file.path(out_dir, "kill_t2_01_market_structure_audit.csv"))

# Check discrepancies between EverDeregulated and pre21_Dereg
cat("\nStates where EverDereg != pre21_Dereg:\n")
print(mkt_audit %>% filter(EverDereg != pre21_Dereg))

# Check Holdout 15 RPS states & LBNL columns
cat("\n================================================================================\n")
cat("2. ARM 1A: RPS HOLLOWING-OUT AUDIT (ALL RPS STATES: DISCOVERY, HOLDOUT, DC)\n")
cat("================================================================================\n")
p2 <- panel %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    base_gen_to_sales = mean(gen_to_sales[year %in% 1998:2006], na.rm = TRUE),
    base_net_import = 1 - base_gen_to_sales,
    exempt_load_clean = ifelse(lbnl_rps_target_pct > 0 & lbnl_rps_applicable_sales_gwh > 0,
                               1 - lbnl_rps_applicable_share, NA_real_),
    hollow_frac_raw = ifelse(x_rps_binding_audited > 0 & !is.na(lbnl_rps_effective_target_pct),
                             (x_rps_binding_audited - lbnl_rps_effective_target_pct) / x_rps_binding_audited, NA_real_),
    hollow_frac_pos = pmax(0, hollow_frac_raw)
  ) %>%
  ungroup()

rps_all <- p2 %>%
  group_by(abb, split, region4) %>%
  filter(any(x_rps_binding_audited > 0, na.rm = TRUE) | any(lbnl_rps_target_pct > 0, na.rm = TRUE)) %>%
  mutate(first_rps_yr = suppressWarnings(min(year[x_rps_binding_audited > 0], na.rm = TRUE))) %>%
  summarise(
    first_rps_yr = first(first_rps_yr),
    EverDereg = first(EverDeregulated),
    pre21_Dereg = first(pre21_Dereg),
    exempt_mature = {
      m <- exempt_load_clean[year >= first(first_rps_yr) + 2 & !is.na(exempt_load_clean)]
      if (length(m) > 0) mean(m) else mean(exempt_load_clean, na.rm = TRUE)
    },
    exempt_all = mean(exempt_load_clean, na.rm = TRUE),
    n_app_yrs = sum(!is.na(exempt_load_clean)),
    hollow_frac_raw_mat = {
      m <- hollow_frac_raw[year >= first(first_rps_yr) + 2 & !is.na(hollow_frac_raw)]
      if (length(m) > 0) mean(m) else mean(hollow_frac_raw, na.rm = TRUE)
    },
    hollow_frac_pos_mat = {
      m <- hollow_frac_pos[year >= first(first_rps_yr) + 2 & !is.na(hollow_frac_pos)]
      if (length(m) > 0) mean(m) else mean(hollow_frac_pos, na.rm = TRUE)
    },
    mean_hl_minus_eff = mean(rps_headline_minus_eff[x_rps_binding_audited > 0], na.rm = TRUE),
    max_hl = max(x_rps_binding_audited, na.rm = TRUE),
    max_eff = max(lbnl_rps_effective_target_pct, na.rm = TRUE),
    leg_hydro = max(x_rps_legacy_hydro_flag, na.rm = TRUE),
    base_ideo = first(Base_Ideology),
    pre21_ideo = first(pre21_Ideology),
    base_fossil_pc = first(Base_FossilProd_pc),
    base_coal = first(Base_CoalGen_Share),
    base_net_import = first(base_net_import),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.infinite(.x) | is.nan(.x), NA_real_, .x))) %>%
  arrange(split, desc(exempt_mature))

print(rps_all, n = 40)
write_csv(rps_all, file.path(out_dir, "kill_t2_01_rps_hollowing_all51.csv"))

# Check TX, KS, IA, NY, CT, CO, VA, MA year-by-year LBNL applicable share & targets!
cat("\n--- Detailed LBNL Target/Share check for edge cases (TX, KS, IA, NY, CT, CO, VA, MA, MI) ---\n")
p2 %>%
  filter(abb %in% c("TX", "KS", "IA", "NY", "CT", "CO", "VA", "MA", "MI"), year %in% c(2002, 2005, 2008, 2012, 2016, 2020, 2023, 2024, 2025)) %>%
  select(abb, split, year, x_rps_binding_audited, lbnl_rps_target_pct, lbnl_rps_applicable_sales_gwh,
         lbnl_rps_applicable_share, lbnl_rps_effective_target_pct, lbnl_rps_cost_pct_bill) %>%
  print(n = 100)

cat("\n================================================================================\n")
cat("3. ARM 1B: COMPLIANCE COST AUDIT (ALL COST-REPORTING STATES)\n")
cat("================================================================================\n")
cost_all <- p2 %>%
  filter(!is.na(lbnl_rps_cost_pct_bill)) %>%
  group_by(abb, split, region4) %>%
  summarise(
    n = n(),
    yr_min = min(year), yr_max = max(year),
    EverDereg = first(EverDeregulated),
    pre21_Dereg = first(pre21_Dereg),
    leg_hydro = max(x_rps_legacy_hydro_flag, na.rm = TRUE),
    base_net_import = first(base_net_import),
    eff_min = min(lbnl_rps_effective_target_pct, na.rm = TRUE),
    eff_max = max(lbnl_rps_effective_target_pct, na.rm = TRUE),
    cost_min = min(lbnl_rps_cost_pct_bill),
    cost_max = max(lbnl_rps_cost_pct_bill),
    cost_mean = mean(lbnl_rps_cost_pct_bill),
    first_cost3 = suppressWarnings(min(year[lbnl_rps_cost_pct_bill >= 3])),
    within_slope = if (n() >= 3 && sd(lbnl_rps_effective_target_pct, na.rm = TRUE) > 0.1)
      coef(lm(lbnl_rps_cost_pct_bill ~ lbnl_rps_effective_target_pct))[2] else NA_real_,
    .groups = "drop"
  ) %>%
  mutate(first_cost3 = ifelse(is.infinite(first_cost3), NA_real_, first_cost3)) %>%
  arrange(split, desc(base_net_import))

print(cost_all, n = 40)
write_csv(cost_all, file.path(out_dir, "kill_t2_01_cost_states_all51.csv"))

cat("\n================================================================================\n")
cat("4. ARM 2A: EXACT NEM TRAJECTORIES FOR ALL 51 JURISDICTIONS\n")
cat("================================================================================\n")
nem_traj <- panel %>%
  arrange(abb, year) %>%
  group_by(abb, split, region4) %>%
  mutate(
    prev_nem = lag(netmeter_retail_vs_netbilling, 1),
    changed = year == min(year) | (netmeter_retail_vs_netbilling != prev_nem) |
      (is.na(netmeter_retail_vs_netbilling) != is.na(prev_nem)),
    lag_solar_res = lag(solar_res_share_res_elec, 1),
    lag_p_res = lag(electricityprice_res_real2024, 1),
    lag_dec = lag(w4_electric_decoupling_21, 1)
  ) %>%
  summarise(
    EverDereg = first(EverDeregulated),
    pre21_Dereg = first(pre21_Dereg),
    pre21_ideo = round(first(pre21_Ideology), 3),
    ever_retail = as.integer(any(netmeter_retail_vs_netbilling == "retail_nem", na.rm = TRUE)),
    n_transitions_from_retail = sum(prev_nem == "retail_nem" & netmeter_retail_vs_netbilling != "retail_nem", na.rm = TRUE),
    first_exit_any = suppressWarnings(min(year[prev_nem == "retail_nem" & netmeter_retail_vs_netbilling != "retail_nem"], na.rm = TRUE)),
    first_exit_nb = suppressWarnings(min(year[prev_nem == "retail_nem" & netmeter_retail_vs_netbilling %in% c("net_billing_dg_tariff", "mixed_nem_netbilling")], na.rm = TRUE)),
    solar_at_exit = if (!is.infinite(first_exit_any)) round(lag_solar_res[year == first_exit_any][1], 3) else NA_real_,
    dec_at_exit = if (!is.infinite(first_exit_any)) lag_dec[year == first_exit_any][1] else NA_real_,
    p_at_exit = if (!is.infinite(first_exit_any)) round(lag_p_res[year == first_exit_any][1], 2) else NA_real_,
    max_solar_24 = round(max(solar_res_share_res_elec, na.rm = TRUE), 3),
    trajectory = paste(paste0(year[changed], ":", netmeter_retail_vs_netbilling[changed]), collapse = " -> "),
    .groups = "drop"
  ) %>%
  mutate(
    first_exit_any = ifelse(is.infinite(first_exit_any), NA_real_, first_exit_any),
    first_exit_nb = ifelse(is.infinite(first_exit_nb), NA_real_, first_exit_nb)
  ) %>%
  arrange(split, desc(ever_retail), first_exit_any, abb)

cat("--- HOLDOUT 15 + DC NEM TRAJECTORIES ---\n")
print(nem_traj %>% filter(split != "discovery"), n = 20)
cat("\n--- DISCOVERY 35 NEM EXITERS ---\n")
print(nem_traj %>% filter(split == "discovery", !is.na(first_exit_any)), n = 20)
cat("\n--- DISCOVERY 35 NON-EXITERS (ever_retail == 1) ---\n")
print(nem_traj %>% filter(split == "discovery", ever_retail == 1, is.na(first_exit_any)), n = 25)
write_csv(nem_traj, file.path(out_dir, "kill_t2_01_nem_trajectories_all51.csv"))

cat("\n================================================================================\n")
cat("5. ARM 2B: SEDS ROOFTOP SOLAR (seds_SORCB) COVERAGE & ZERO/NA CHECK\n")
cat("================================================================================\n")
sor_audit <- panel %>%
  filter(year >= 2008, year <= 2024) %>%
  group_by(split) %>%
  summarise(
    n_rows = n(),
    n_na_sorcb = sum(is.na(seds_SORCB)),
    n_zero_sorcb = sum(!is.na(seds_SORCB) & seds_SORCB == 0),
    n_pos_sorcb = sum(!is.na(seds_SORCB) & seds_SORCB > 0),
    min_pos_sorcb = min(seds_SORCB[seds_SORCB > 0], na.rm = TRUE),
    med_sorcb = median(seds_SORCB[seds_SORCB > 0], na.rm = TRUE),
    .groups = "drop"
  )
print(sor_audit)

# Check states with zero or tiny seds_SORCB during 2008-2024
cat("\nState-years in 2008-2024 with seds_SORCB == 0 or NA:\n")
print(panel %>% filter(year >= 2008, year <= 2024, is.na(seds_SORCB) | seds_SORCB == 0) %>%
        group_by(abb, split) %>% summarise(n_zero_na = n(), yrs = paste(range(year), collapse="-"), .groups = "drop"), n = 40)

cat("\nDONE kill_t2_01_descriptives_audit.R\n")
