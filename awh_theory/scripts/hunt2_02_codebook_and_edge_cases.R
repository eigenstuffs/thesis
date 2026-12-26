#!/usr/bin/env Rscript
# hunt2_02_codebook_and_edge_cases.R
# STRICTLY Discovery 35 (split == "discovery").
# Deep inspection of:
#   1) All 445 column names & post-2020 political/regulatory variables
#   2) w4_electric_decoupling_21 exact distribution by state and year
#   3) EverDeregulated vs UtilityDereg vs pre21_Dereg discrepancies
#   4) Year-by-year LBNL cost, achievement, applicable_share, target vs effective_target for key edge-case states
#   5) All policy reversal variables (EERS, RPS, GHG cap, gas preemption, ACC2, NEM)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
})

options(width = 160)

panel_raw <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds")
df <- panel_raw %>% filter(split == "discovery", abb != "DC")
rm(panel_raw)
stopifnot(n_distinct(df$abb) == 35, all(df$split == "discovery"), !("DC" %in% df$abb))

cat("================================================================================\n")
cat("1. ALL COLUMNS WITH NON-NA DATA IN 2021-2026 (POLITICAL, POLICY, ENERGY, ECON)\n")
cat("================================================================================\n")
post20_cols <- lapply(names(df), function(cn) {
  v21 <- df[[cn]][df$year >= 2021]
  if (any(!is.na(v21))) {
    tibble(
      col = cn,
      n_21_26 = sum(!is.na(v21)),
      max_yr = max(df$year[!is.na(df[[cn]])]),
      n_uniq_21_26 = n_distinct(v21[!is.na(v21)])
    )
  } else NULL
}) %>% bind_rows()
cat(sprintf("Columns with 2021-2026 data: %d of %d\n", nrow(post20_cols), ncol(df)))
# Print political / policy / regulator-looking columns
pol_cols <- post20_cols %>%
  filter(!grepl("^(seds_|co2seds_|realgdp_|comp_|sh_realgdp_|NREL_|Base_|ln_|co2_|coal|gas|oil|petrol|wind|solar|hydro|nuclear|geotherm|biomass|elec_sales|totalgen|pop|gdp|inc|emp|unemp|cpi|pce|EL|TE|NG|CL|MG|DF|SO|PA|NU)", col))
print(pol_cols, n = 200)

cat("\n================================================================================\n")
cat("2. w4_electric_decoupling_21: VALUES AND TRANSITIONS (DISCOVERY 35)\n")
cat("================================================================================\n")
print(table(df$w4_electric_decoupling_21, useNA = "ifany"))
df %>%
  group_by(abb) %>%
  summarise(
    v2005 = w4_electric_decoupling_21[year == 2005][1],
    v2010 = w4_electric_decoupling_21[year == 2010][1],
    v2015 = w4_electric_decoupling_21[year == 2015][1],
    v2020 = w4_electric_decoupling_21[year == 2020][1],
    v2023 = w4_electric_decoupling_21[year == 2023][1],
    v2026 = w4_electric_decoupling_21[year == 2026][1],
    ever_dereg = first(EverDeregulated),
    pre21_dereg = first(pre21_Dereg),
    dereg_2015 = UtilityDereg[year == 2015][1],
    dereg_2020 = UtilityDereg[year == 2020][1],
    .groups = "drop"
  ) %>%
  arrange(desc(v2020), desc(ever_dereg), abb) %>%
  print(n = 35)

cat("\n================================================================================\n")
cat("3. EverDeregulated vs UtilityDereg (2000, 2005, 2010, 2015, 2020)\n")
cat("================================================================================\n")
df %>%
  group_by(abb) %>%
  summarise(
    EverDereg = first(EverDeregulated),
    pre21_Dereg = first(pre21_Dereg),
    u2000 = UtilityDereg[year == 2000][1],
    u2005 = UtilityDereg[year == 2005][1],
    u2010 = UtilityDereg[year == 2010][1],
    u2015 = UtilityDereg[year == 2015][1],
    u2020 = UtilityDereg[year == 2020][1],
    .groups = "drop"
  ) %>%
  filter(EverDereg == 1 | pre21_Dereg == 1 | u2000 == 1 | u2010 == 1 | u2020 == 1) %>%
  print(n = 35)

cat("\n================================================================================\n")
cat("4. EDGE-CASE INSPECTION: VA, CA, HI, IL, MD, MA, NJ, KS, MT, NC, OR, VT\n")
cat("================================================================================\n")
edge_states <- c("VA", "CA", "HI", "IL", "MD", "MA", "NJ", "KS", "MT", "NC", "OR", "VT")
for (st in edge_states) {
  cat(sprintf("\n--- %s (2007-2026) ---\n", st))
  df %>%
    filter(abb == st, year >= 2007) %>%
    select(year, x_rps = x_rps_binding_audited, lbnl_tgt = lbnl_rps_target_pct,
           lbnl_eff = lbnl_rps_effective_target_pct, app_sh = lbnl_rps_applicable_share,
           cost = lbnl_rps_cost_pct_bill, ach = lbnl_rps_achievement_pct,
           ces_gwh = lbnl_ces_incremental_demand_gwh, p_res = electricityprice_res_real2024) %>%
    print(n = 25)
}

cat("\n================================================================================\n")
cat("5. NEGATIVE LBNL COSTS AND ZERO/EXTREME APPLICABLE SHARES\n")
cat("================================================================================\n")
cat("All state-years with lbnl_rps_cost_pct_bill < 0:\n")
df %>%
  filter(lbnl_rps_cost_pct_bill < 0) %>%
  select(abb, year, lbnl_rps_cost_pct_bill, lbnl_rps_effective_target_pct, lbnl_rps_achievement_pct, EverDeregulated, pre21_Dereg) %>%
  print(n = 30)

cat("\nAll state-years where lbnl_rps_target_pct > 0 and lbnl_rps_applicable_share < 0.75:\n")
df %>%
  filter(lbnl_rps_target_pct > 0, lbnl_rps_applicable_share < 0.75) %>%
  select(abb, year, x_rps_binding_audited, lbnl_rps_target_pct, lbnl_rps_effective_target_pct, lbnl_rps_applicable_share, rps_exempt_load_share) %>%
  print(n = 60)

cat("\n================================================================================\n")
cat("6. CHECKING ALL 25 POLICY COLUMNS FOR REVERSALS / CUTS (2000-2026)\n")
cat("================================================================================\n")
# Check what columns look like policy indicators (w4_, w_, z_, x_, environment_, etc.)
pol_ind <- grep("^(w4_|w_|x_|z_|environment_|netmeter|community_solar|acc2|gas_preemption|ghg_standards)", names(df), value = TRUE)
cat("Policy indicator columns:\n")
print(pol_ind)

# Check states with largest negative d_irt or cumulative 2015-2026 d_irt
cat("\nStates by IRT change (2015->2026 and 2020->2026):\n")
df %>%
  group_by(abb) %>%
  summarise(
    irt_2010 = irt_audited_2026[year == 2010][1],
    irt_2015 = irt_audited_2026[year == 2015][1],
    irt_2020 = irt_audited_2026[year == 2020][1],
    irt_2026 = irt_audited_2026[year == 2026][1],
    d_irt_15_26 = irt_2026 - irt_2015,
    d_irt_20_26 = irt_2026 - irt_2020,
    pre21_ideo = first(pre21_Ideology),
    mean_cost_15_25 = mean(lbnl_rps_cost_pct_bill[year >= 2015], na.rm = TRUE),
    p_res_chg_15_25 = electricityprice_res_real2024[year == 2025][1] - electricityprice_res_real2024[year == 2015][1],
    .groups = "drop"
  ) %>%
  arrange(d_irt_15_26) %>%
  print(n = 35)
