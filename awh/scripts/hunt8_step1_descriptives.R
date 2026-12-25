#!/usr/bin/env Rscript
# Hunt 8 - Step 1: Raw Descriptives, Zeros, Missingness, Trajectories & Overlap
# STRICTLY discovery sample only (in_discovery == TRUE: 40 states, 1998-2016, N=760)

suppressPackageStartupMessages({
  library(tidyverse)
})

options(scipen = 999, width = 140)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir   <- file.path(repo_root, "awh/outputs")

df <- readRDS(file.path(repo_root, "awh/data_cache/master_panel_v2.rds")) %>%
  filter(in_discovery == TRUE)

stopifnot(nrow(df) == 760, n_distinct(df$State) == 40, min(df$Year) == 1998, max(df$Year) == 2016)
cat("=== DISCOVERY SAMPLE VERIFIED: 40 states, 1998-2016, N =", nrow(df), "===\n")
cat("Discovery states:", paste(sort(unique(df$State)), collapse = ", "), "\n\n")

# Check available policy column names matching our mission
pol_cols <- names(df)[grepl("solar|netmeter|pace|rps|eers|decoup|ee_|aceee|ghg|gas|car|street|dereg|climate_irt|mass_|Ideology|Unified|Price_|NREL_|CDD|HDD", names(df), ignore.case = TRUE)]
cat("Matching policy/predictor columns:\n")
print(pol_cols)
cat("\n")

# Key variables across all 4 domains
vars_d1 <- c("Solar_Res_pc_MMBtu", "Solar_Dist_pc_MMBtu", "Solar_Util_pc_MMBtu",
             "Solar_Res_BBtu", "Solar_Com_BBtu", "Solar_Ind_BBtu", "Solar_Util_BBtu", "Solar_Dist_ShareOfSolar",
             "Gen_Solar_MWh_pc", "Gen_Solar_Share")
vars_d2 <- c("NetElecFlow_ELISB_BBtu", "NetElecImport_Share_ELISB", "ElecSector_TotalInput_BBtu",
             "Elec_Res_pc_MMBtu", "Elec_Ind_pc_MMBtu", "Gas_Res_pc_MMBtu", "Gas_Ind_pc_MMBtu",
             "Res_pc_MMBtu", "Com_pc_MMBtu", "Ind_pc_MMBtu")
vars_d3 <- c("Prod_Ethanol_pc", "Prod_Ethanol_kbbl", "Prod_Biofuels_BBtu", "Prod_Biodiesel_kbbl",
             "Ethanol_Share_MotorFuel", "Ethanol_Trans_BBtu", "Biofuels_Total_BBtu",
             "Gen_Nuclear_Share", "Nuclear_Cons_BBtu", "Gen_Nuclear_MWh")
vars_d4 <- c("MotorGas_pc_MMBtu", "Diesel_pc_MMBtu", "Trans_pc_MMBtu")

vars_pol <- c("netmeter_yearadopted_21", "w_environment_solar_taxcredit_21", "community_solar",
              "pace_21", "RPS_binding", "w4_environment_state_rps_21", "climate_irt",
              "environment_ghg_cap_21", "EERS_target", "w4_electric_decoupling_21", "w4_gas_decoupling_21",
              "w_ee_21", "ACEEE_Score", "UtilityDereg", "EverDeregulated",
              "GasTax", "environment_ca_car_emissions_standards_21", "w_complete_streets_21",
              "Price_Elec_Res", "Price_Elec_Ind", "log_Elec_ResInd_Ratio", "Elec_ResInd_Ratio",
              "Price_Gas_Res", "Price_Gas_Ind", "Price_Gas_Elec", "Price_Coal_Elec", "Gas_Coal_PriceRatio",
              "Price_MotorGas", "NREL_Solar_MeanCF", "NREL_Wind_MeanCF",
              "mass_cult_con_est", "mass_econ_con_est", "Ideology", "UnifiedRep", "UnifiedDem",
              "CDD_z", "HDD_z", "RealGDPPerCapita_2012USD", "Pop_Thousands", "Emp_Farm_Share")

all_check <- intersect(c(vars_d1, vars_d2, vars_d3, vars_d4, vars_pol), names(df))
missing_from_df <- setdiff(c(vars_d1, vars_d2, vars_d3, vars_d4, vars_pol), names(df))
if (length(missing_from_df) > 0) {
  cat("MISSING COLUMNS:", paste(missing_from_df, collapse = ", "), "\n\n")
}

desc_tbl <- map_dfr(all_check, function(v) {
  x <- df[[v]]
  x_ok <- x[!is.na(x)]
  yrs_ok <- df$Year[!is.na(x)]
  st_pos <- df %>% filter(!is.na(.data[[v]]), .data[[v]] > 0) %>% pull(State) %>% n_distinct()
  st_chg <- df %>%
    filter(!is.na(.data[[v]])) %>%
    group_by(State) %>%
    summarise(sd_st = sd(.data[[v]]), .groups = "drop") %>%
    filter(!is.na(sd_st), sd_st > 0) %>%
    nrow()
  tibble(
    var = v,
    n_ok = length(x_ok),
    n_na = sum(is.na(x)),
    yr_min = ifelse(length(yrs_ok) > 0, min(yrs_ok), NA_integer_),
    yr_max = ifelse(length(yrs_ok) > 0, max(yrs_ok), NA_integer_),
    pct_zero = round(100 * mean(x_ok == 0), 1),
    pct_neg  = round(100 * mean(x_ok < 0), 1),
    n_states_pos = st_pos,
    n_states_within_var = st_chg,
    mean = round(mean(x_ok), 4),
    sd   = round(sd(x_ok), 4),
    p10  = round(quantile(x_ok, 0.10), 4),
    p50  = round(quantile(x_ok, 0.50), 4),
    p90  = round(quantile(x_ok, 0.90), 4),
    min  = round(min(x_ok), 4),
    max  = round(max(x_ok), 4)
  )
})

print(desc_tbl, n = 100)
write_csv(desc_tbl, file.path(out_dir, "hunt8_00_descriptives.csv"))

cat("\n=== DOMAIN 1: SOLAR TRAJECTORIES (1998, 2005, 2010, 2016) ===\n")
solar_yr <- df %>%
  group_by(Year) %>%
  summarise(
    n_pos_res  = sum(Solar_Res_pc_MMBtu > 0),
    n_pos_com  = sum(Solar_Com_BBtu > 0),
    n_pos_util = sum(Solar_Util_pc_MMBtu > 0),
    mean_res_pc  = mean(Solar_Res_pc_MMBtu),
    p90_res_pc   = quantile(Solar_Res_pc_MMBtu, 0.9),
    max_res_pc   = max(Solar_Res_pc_MMBtu),
    mean_util_pc = mean(Solar_Util_pc_MMBtu),
    p90_util_pc  = quantile(Solar_Util_pc_MMBtu, 0.9),
    max_util_pc  = max(Solar_Util_pc_MMBtu),
    .groups = "drop"
  )
print(solar_yr, n = 25)

cat("\nTop 12 Discovery States in 2016 — Rooftop Res Solar vs Utility Solar (pc MMBtu):\n")
df %>%
  filter(Year == 2016) %>%
  select(State, CensusRegion, Solar_Res_pc_MMBtu, Solar_Dist_pc_MMBtu, Solar_Util_pc_MMBtu,
         Price_Elec_Res, log_Elec_ResInd_Ratio, NREL_Solar_MeanCF, RPS_binding,
         netmeter_yearadopted_21, w_environment_solar_taxcredit_21, community_solar, Ideology, mass_cult_con_est) %>%
  arrange(desc(Solar_Res_pc_MMBtu)) %>%
  head(15) %>%
  print(n = 15)

cat("\nTop 12 Discovery States in 2016 — Utility Solar (pc MMBtu):\n")
df %>%
  filter(Year == 2016) %>%
  select(State, CensusRegion, Solar_Util_pc_MMBtu, Solar_Res_pc_MMBtu,
         NREL_Solar_MeanCF, RPS_binding, Price_Elec_Res, Ideology, climate_irt) %>%
  arrange(desc(Solar_Util_pc_MMBtu)) %>%
  head(15) %>%
  print(n = 15)

cat("\n=== DOMAIN 2: ELISB NET INTERSTATE ELECTRICITY FLOWS ===\n")
cat("Summary of ELISB by State (mean 1998-2016 & change 1998-2000 to 2014-2016):\n")
elisb_st <- df %>%
  group_by(State, CensusRegion) %>%
  summarise(
    mean_ELISB = mean(NetElecFlow_ELISB_BBtu, na.rm = TRUE),
    sd_ELISB   = sd(NetElecFlow_ELISB_BBtu, na.rm = TRUE),
    mean_ImpSh = mean(NetElecImport_Share_ELISB, na.rm = TRUE),
    early_ELISB = mean(NetElecFlow_ELISB_BBtu[Year <= 2000], na.rm = TRUE),
    late_ELISB  = mean(NetElecFlow_ELISB_BBtu[Year >= 2014], na.rm = TRUE),
    chg_ELISB   = late_ELISB - early_ELISB,
    early_ImpSh = mean(NetElecImport_Share_ELISB[Year <= 2000], na.rm = TRUE),
    late_ImpSh  = mean(NetElecImport_Share_ELISB[Year >= 2014], na.rm = TRUE),
    chg_ImpSh   = late_ImpSh - early_ImpSh,
    mean_cirt   = mean(climate_irt, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(chg_ImpSh))
print(elisb_st, n = 40)

cat("\n=== DOMAIN 3: ETHANOL / BIOFUELS & NUCLEAR ===\n")
cat("Top 15 Ethanol Producers (2016) & Ideology/Region:\n")
df %>%
  filter(Year == 2016) %>%
  select(State, CensusRegion, Prod_Ethanol_pc, Prod_Ethanol_kbbl, Prod_Biofuels_BBtu,
         Ethanol_Share_MotorFuel, Ideology, UnifiedRep, mass_cult_con_est, Emp_Farm_Share) %>%
  arrange(desc(Prod_Ethanol_pc)) %>%
  head(15) %>%
  print(n = 15)

cat("\nEthanol Production & Consumption by Ideology Tercile (2014-2016 mean):\n")
df %>%
  filter(Year >= 2014) %>%
  group_by(State) %>%
  summarise(
    Ideology = mean(Ideology, na.rm = TRUE),
    Prod_Ethanol_pc = mean(Prod_Ethanol_pc, na.rm = TRUE),
    Ethanol_Share = mean(Ethanol_Share_MotorFuel, na.rm = TRUE),
    Gen_Wind_Share = mean(Gen_Wind_Share, na.rm = TRUE),
    Gen_Solar_Share = mean(Gen_Solar_Share, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Ideo_Group = ntile(Ideology, 3)) %>%
  group_by(Ideo_Group) %>%
  summarise(
    n_st = n(),
    mean_Ideo = mean(Ideology),
    mean_EthProd_pc = mean(Prod_Ethanol_pc),
    mean_EthShare = mean(Ethanol_Share),
    mean_WindShare = mean(Gen_Wind_Share),
    mean_SolarShare = mean(Gen_Solar_Share),
    .groups = "drop"
  ) %>%
  print()

cat("\nNuclear States in Discovery (ever Gen_Nuclear_Share > 0):\n")
nuc_st <- df %>%
  group_by(State, CensusRegion) %>%
  summarise(
    ever_nuc = any(Gen_Nuclear_Share > 0),
    early_nuc = mean(Gen_Nuclear_Share[Year <= 2000]),
    late_nuc  = mean(Gen_Nuclear_Share[Year >= 2014]),
    chg_nuc   = late_nuc - early_nuc,
    ever_dereg = max(EverDeregulated, na.rm = TRUE),
    mean_dereg = mean(UtilityDereg, na.rm = TRUE),
    min_nuc = min(Gen_Nuclear_Share),
    max_nuc = max(Gen_Nuclear_Share),
    .groups = "drop"
  ) %>%
  filter(ever_nuc) %>%
  arrange(chg_nuc)
print(nuc_st, n = 35)

cat("\n=== DOMAIN 4: TRANSPORT & GASOLINE ===\n")
df %>%
  group_by(State, CensusRegion) %>%
  summarise(
    early_mg = mean(MotorGas_pc_MMBtu[Year <= 2000], na.rm = TRUE),
    late_mg  = mean(MotorGas_pc_MMBtu[Year >= 2014], na.rm = TRUE),
    chg_mg   = late_mg - early_mg,
    early_tax = mean(GasTax[Year <= 2000], na.rm = TRUE),
    late_tax  = mean(GasTax[Year >= 2014], na.rm = TRUE),
    chg_tax   = late_tax - early_tax,
    ever_ca_car = max(environment_ca_car_emissions_standards_21, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(chg_mg) %>%
  print(n = 40)

cat("\n=== CHECK POLICY CODING (UNIQUE VALUES) ===\n")
pol_check <- c("netmeter_yearadopted_21", "w_environment_solar_taxcredit_21", "community_solar",
               "pace_21", "RPS_binding", "w4_environment_state_rps_21",
               "environment_ghg_cap_21", "EERS_target", "w4_electric_decoupling_21", "w4_gas_decoupling_21",
               "w_ee_21", "UtilityDereg", "environment_ca_car_emissions_standards_21", "w_complete_streets_21")
for (p in intersect(pol_check, names(df))) {
  vals <- sort(unique(na.omit(df[[p]])))
  cat(sprintf("%-42s: n_uniq=%d | vals=%s\n", p, length(vals), paste(head(vals, 10), collapse=", ")))
}
