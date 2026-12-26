#!/usr/bin/env Rscript
# 01_build_theory_panel.R
# Builds the clean, verified 1998-2026 master analysis panel for awh_theory/
# Combines:
#   1) bw_audited_extended_1998_2026.rds (all 25 twice-verified policies + LBNL + core outcomes)
#   2) locked_holdout_split.csv (pre-registered 35 discovery / 15 holdout / DC special)
#   3) co2_all.csv (SEDS 2024F exact sectoral CO2 1998-2024: Elec, Trans, Res, Com, Ind + fuels)
#   4) complete_seds.csv (SEDS 2024F sectoral electricity sales, gas, motor gas, rooftop/utility solar, prices, flows 1998-2024)
#   5) BEA SAGDP9 real industry GDP & SAINC6N industry compensation 1998-2025 (Utilities, Mining/OG, Manufacturing, Construction)
#   6) master_panel_v2.rds political, opinion, deregulation, NREL geography, weather, baseline covariates

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(data.table)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_data <- file.path(base_dir, "awh_theory/data")

cat("1. Loading bw_audited_extended_1998_2026 and locked holdout split...\n")
bw <- readRDS(file.path(base_dir, "bw_audit/data_clean/bw_audited_extended_1998_2026.rds"))
split_df <- read_csv(file.path(out_data, "locked_holdout_split.csv"), show_col_types = FALSE) %>%
  select(abb, split, irt_2000)

panel <- bw %>%
  left_join(split_df, by = "abb")

stopifnot(nrow(panel) == 1479, sum(is.na(panel$split)) == 0)

cat("2. Extracting SEDS 2024F sectoral CO2 (1998-2024) from co2_all.csv...\n")
co2_raw <- read_csv(file.path(base_dir, "bw_audit/data_raw/outcomes_2026/co2_all.csv"), show_col_types = FALSE)
co2_msns <- c("TETCE", "TEEIE", "TEACE", "TERCE", "TECCE", "TEICE",
              "CLEIE", "NNEIE", "PMEIE", "NNRCE", "NNCCE", "NNICE", "MMACE")
yr_cols <- as.character(1998:2024)

co2_long <- co2_raw %>%
  filter(MSN %in% co2_msns, State %in% unique(panel$abb)) %>%
  select(abb = State, MSN, all_of(yr_cols)) %>%
  pivot_longer(cols = all_of(yr_cols), names_to = "year", values_to = "val") %>%
  mutate(year = as.numeric(year), val = as.numeric(val)) %>%
  pivot_wider(names_from = MSN, values_from = val, names_prefix = "co2seds_")

# Check identity TEACE+TERCE+TECCE+TEICE+TEEIE vs TETCE
co2_check <- co2_long %>%
  mutate(sum5 = co2seds_TEACE + co2seds_TERCE + co2seds_TECCE + co2seds_TEICE + co2seds_TEEIE,
         diff = abs(sum5 - co2seds_TETCE))
cat(sprintf("   CO2 5-sector identity max abs diff vs TETCE: %.4f MMT (median %.4f)\n",
            max(co2_check$diff, na.rm = TRUE), median(co2_check$diff, na.rm = TRUE)))

panel <- panel %>%
  left_join(co2_long, by = c("abb", "year"))

cat("3. Extracting SEDS 2024F sectoral energy, solar, gas, motor fuel, and prices (1998-2024)...\n")
seds_msns <- c(
  # Electricity retail sales & prices (sector)
  "ESRCB", "ESCCB", "ESICB", "ESACB", "ESTCB",
  "ESRCD", "ESCCD", "ESICD", "ESTCD",
  # Natural gas consumption & prices (sector)
  "NGRCB", "NGCCB", "NGICB", "NGEIB", "NGTCB",
  "NGRCD", "NGCCD", "NGICD", "NGEID",
  # Coal electric & industrial
  "CLEIB", "CLICB", "CLEID",
  # Motor gasoline & distillate (transport)
  "MGACB", "MGACD", "DFACB",
  # Solar by sector (rooftop/distributed vs utility)
  "SORCB", "SOCCB", "SOICB", "SOEGB", "SOTCB",
  # Total energy by sector
  "TERCB", "TECCB", "TEICB", "TEACB",
  # Electric sector input & interstate flows (already have ELISB/ELNIB, add TEEIB)
  "TEEIB", "NUETB",
  # Fossil fuel production (coal, gas, crude oil)
  "PAPRB"
)
seds_dt <- fread(file.path(base_dir, "bw_audit/data_raw/outcomes_2026/complete_seds.csv"),
                 select = c("MSN", "StateCode", "Year", "Data"))
seds_sub <- seds_dt[MSN %in% seds_msns & Year >= 1998 & Year <= 2024 & StateCode %in% unique(panel$abb)]
seds_wide <- dcast(seds_sub, StateCode + Year ~ MSN, value.var = "Data")
setnames(seds_wide, c("StateCode", "Year"), c("abb", "year"))
# Prefix cleanly to avoid collisions
seds_cols <- setdiff(names(seds_wide), c("abb", "year"))
setnames(seds_wide, seds_cols, paste0("seds_", seds_cols))
seds_df <- as_tibble(seds_wide) %>% mutate(year = as.numeric(year))

panel <- panel %>%
  left_join(seds_df, by = c("abb", "year"))

cat("4. Extracting BEA SAGDP9 real industry GDP (1998-2025) & SAINC6N industry compensation (1998-2025)...\n")
bea_dir <- file.path(base_dir, "bw_audit/data_raw/outcomes_2026/bea_extracted")

parse_bea_lines <- function(file_path, line_map, prefix) {
  df <- read_csv(file_path, show_col_types = FALSE, col_types = cols(.default = col_character()))
  yr_c <- intersect(as.character(1998:2025), names(df))
  # Match GeoFIPS (first 2 digits + 000) to panel geofips5
  out <- df %>%
    filter(GeoFIPS %in% unique(panel$geofips5), as.integer(LineCode) %in% as.integer(names(line_map))) %>%
    mutate(var_name = paste0(prefix, line_map[as.character(as.integer(LineCode))])) %>%
    select(geofips5 = GeoFIPS, var_name, all_of(yr_c)) %>%
    pivot_longer(cols = all_of(yr_c), names_to = "year", values_to = "val") %>%
    mutate(year = as.numeric(year),
           val = suppressWarnings(as.numeric(val))) %>%
    pivot_wider(names_from = var_name, values_from = val)
  out
}

gdp9_map <- c(
  "1" = "all",
  "6" = "mining_og",
  "7" = "oil_gas",
  "8" = "mining_ex_og",
  "10" = "utilities",
  "11" = "construction",
  "12" = "manufacturing",
  "60" = "prof_sci_tech"
)
inc6_map <- c(
  "1" = "all",
  "200" = "mining_og",
  "201" = "oil_gas",
  "202" = "mining_ex_og",
  "300" = "utilities",
  "400" = "construction",
  "500" = "manufacturing"
)

gdp9_df <- parse_bea_lines(file.path(bea_dir, "SAGDP9__ALL_AREAS_1997_2025.csv"), gdp9_map, "realgdp_")
inc6_df <- parse_bea_lines(file.path(bea_dir, "SAINC6N__ALL_AREAS_1998_2025.csv"), inc6_map, "comp_")

panel <- panel %>%
  left_join(gdp9_df, by = c("geofips5", "year")) %>%
  left_join(inc6_df, by = c("geofips5", "year"))

cat("5. Merging political, opinion, utility deregulation, NREL geography & weather from master_panel_v2...\n")
mp2 <- readRDS(file.path(base_dir, "awh/data_cache/master_panel_v2.rds"))

# Time-varying political/regulatory/weather variables (1998-2020)
mp2_tv_cols <- c(
  "State", "Year",
  "Ideology", "Polarization", "PartyDistance", "Dems", "Reps", "MajorityMed", "MinorityMed",
  "DemSD", "RepSD", "ChamberSD", "ChamberGap",
  "HouseMajorityRep", "SenateMajorityRep", "UnifiedRep", "UnifiedDem", "SplitLegislature", "LegControl",
  "FlipToUnifiedRep", "FlipToUnifiedDem",
  "Polarization_BothChambersOnly",
  "policy_updated", "policy_updated_economic", "policy_updated_social",
  "mass_cult_con_est", "mass_cult_con_se", "mass_econ_con_est", "mass_econ_con_se",
  "UtilityDereg", "ACEEE_Score", "CDD", "HDD", "CDD_z", "HDD_z",
  "Union_Construction", "Union_Manufacturing", "Union_Private", "Union_Public", "Union_PubMinusPriv",
  "Gen_IPP_Share", "IPP_CO2_Share", "Solar_Dist_ShareOfSolar",
  "Elec_CO2_Coal_mt", "Elec_CO2_Gas_mt", "Elec_CO2_Oil_mt"
)
mp2_tv <- mp2 %>%
  select(all_of(intersect(mp2_tv_cols, names(mp2)))) %>%
  rename(abb = State, year = Year)

# Time-invariant state characteristics (valid across 1998-2026)
mp2_ti_cols <- c(
  "State", "CensusDivision", "EverDeregulated", "TW_MRP_Ideology",
  "PctUrban_2010", "PctUrban_2020",
  "NREL_Solar_Sites", "NREL_Solar_CapMW", "NREL_Solar_MeanCF", "NREL_Solar_P90CF", "NREL_Solar_MeanGHI",
  "NREL_Solar_MeanDistTrans_km", "NREL_Solar_P10DistTrans_km",
  "NREL_Wind_Sites", "NREL_Wind_CapMW", "NREL_Wind_MeanCF", "NREL_Wind_P90CF", "NREL_Wind_MeanSpeed",
  "NREL_Wind_MeanDistTrans_km", "NREL_Wind_P10DistTrans_km",
  "Base_CoalGen_Share", "Base_FossilProd_pc", "Base_MiningGDP_Share",
  "Base_CarbonIntensity", "Base_EnergyIntensity", "Base_Emissions_pc",
  "Base_Ideology", "Base_Polarization", "Base_MassEconCon", "Base_MassCultCon"
)
mp2_ti <- mp2 %>%
  select(all_of(intersect(mp2_ti_cols, names(mp2)))) %>%
  rename(abb = State) %>%
  group_by(abb) %>%
  slice(1) %>%
  ungroup()

# Pre-2021 political baseline summaries (2018-2020 means for predicting 2021-2026 regime shifts cleanly)
mp2_pre21 <- mp2 %>%
  filter(Year %in% 2018:2020) %>%
  group_by(abb = State) %>%
  summarise(
    pre21_Ideology = mean(Ideology, na.rm = TRUE),
    pre21_Polarization = mean(Polarization, na.rm = TRUE),
    pre21_MassCultCon = mean(mass_cult_con_est, na.rm = TRUE),
    pre21_MassEconCon = mean(mass_econ_con_est, na.rm = TRUE),
    pre21_UnifiedRep = max(UnifiedRep[Year == 2020], na.rm = TRUE),
    pre21_UnifiedDem = max(UnifiedDem[Year == 2020], na.rm = TRUE),
    pre21_Dereg = max(UtilityDereg[Year == 2020], na.rm = TRUE),
    pre21_PolicyLib = mean(policy_updated, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.infinite(.x) | is.nan(.x), NA_real_, .x)))

panel <- panel %>%
  left_join(mp2_tv, by = c("abb", "year")) %>%
  left_join(mp2_ti, by = "abb") %>%
  left_join(mp2_pre21, by = "abb")

cat("6. Computing exact derived variables (Kaya-Trade decomposition, rate incidence, solar/gas shares, policy regimes)...\n")
panel <- panel %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    # Exact Kaya-Trade electric CO2 decomposition:
    # log(CO2_elec/Pop) = log(Sales/Pop) + log(Gen/Sales) + log(CO2_elec/Gen)
    ln_co2_elec_pc   = ifelse(co2_elec_mt > 0, log(co2_elec_mt / pop), NA_real_),
    ln_sales_pc      = ifelse(elec_sales_total_mwh > 0, log(elec_sales_total_mwh / pop), NA_real_),
    gen_to_sales     = ifelse(elec_sales_total_mwh > 0 & totalgen_mwh > 0, totalgen_mwh / elec_sales_total_mwh, NA_real_),
    ln_gen_to_sales  = ifelse(gen_to_sales > 0, log(gen_to_sales), NA_real_),
    ln_co2_per_mwh   = ifelse(co2_elec_mt > 0 & totalgen_mwh > 0, log(co2_elec_mt / totalgen_mwh), NA_real_),
    net_import_share_gen = 1 - gen_to_sales,  # positive = net importer of electricity
    elisb_net_import_share = ifelse(!is.na(ELISB) & !is.na(seds_TEEIB) & seds_TEEIB > 0, ELISB / seds_TEEIB, NA_real_),

    # Exact Total CO2 decomposition (1998-2024):
    # log(CO2_tot/Pop) = log(RealGDP/Pop) + log(Energy/RealGDP) + log(CO2_tot/Energy)
    ln_co2_total_pc   = ifelse(co2seds_TETCE > 0, log(co2seds_TETCE * 1e6 / pop), NA_real_),
    ln_realgdp_pc     = ifelse(gdp_real2017_percapita_usd > 0, log(gdp_real2017_percapita_usd), NA_real_),
    ln_energy_per_gdp = ifelse(TETCB > 0 & gdp_real2017_musd > 0, log(TETCB / gdp_real2017_musd), NA_real_),
    ln_co2_per_btu    = ifelse(co2seds_TETCE > 0 & TETCB > 0, log(co2seds_TETCE * 1e6 / TETCB), NA_real_),

    # Sectoral CO2 per capita (1998-2024, metric tons per capita)
    co2_trans_pc = ifelse(!is.na(co2seds_TEACE), co2seds_TEACE * 1e6 / pop, NA_real_),
    co2_res_pc   = ifelse(!is.na(co2seds_TERCE), co2seds_TERCE * 1e6 / pop, NA_real_),
    co2_com_pc   = ifelse(!is.na(co2seds_TECCE), co2seds_TECCE * 1e6 / pop, NA_real_),
    co2_ind_pc   = ifelse(!is.na(co2seds_TEICE), co2seds_TEICE * 1e6 / pop, NA_real_),
    co2_nonelec_pc = ifelse(!is.na(co2seds_TETCE) & !is.na(co2seds_TEEIE),
                            (co2seds_TETCE - co2seds_TEEIE) * 1e6 / pop, NA_real_),
    ln_co2_trans_pc   = ifelse(co2_trans_pc > 0, log(co2_trans_pc), NA_real_),
    ln_co2_res_pc     = ifelse(co2_res_pc > 0, log(co2_res_pc), NA_real_),
    ln_co2_com_pc     = ifelse(co2_com_pc > 0, log(co2_com_pc), NA_real_),
    ln_co2_ind_pc     = ifelse(co2_ind_pc > 0, log(co2_ind_pc), NA_real_),
    ln_co2_nonelec_pc = ifelse(co2_nonelec_pc > 0, log(co2_nonelec_pc), NA_real_),
    ln_co2_bldg_pc    = ifelse((co2_res_pc + co2_com_pc) > 0, log(co2_res_pc + co2_com_pc), NA_real_),

    # Rate incidence (1998-2025 real CPI-deflated electricity prices)
    ln_p_elec_res = ifelse(electricityprice_res_real2024 > 0, log(electricityprice_res_real2024), NA_real_),
    ln_p_elec_ind = ifelse(electricityprice_ind_real2024 > 0, log(electricityprice_ind_real2024), NA_real_),
    ln_p_elec_all = ifelse(electricityprice_real2024 > 0, log(electricityprice_real2024), NA_real_),
    res_ind_price_ratio = ifelse(electricityprice_ind_nominal > 0,
                                 electricityprice_res_nominal / electricityprice_ind_nominal, NA_real_),
    ln_res_ind_ratio = ifelse(res_ind_price_ratio > 0, log(res_ind_price_ratio), NA_real_),

    # Distributed / rooftop solar penetration (1998-2024 SEDS)
    solar_dist_bbtu = seds_SORCB + seds_SOCCB + seds_SOICB,
    solar_res_share_res_elec = ifelse(!is.na(seds_SORCB) & !is.na(seds_ESRCB) & seds_ESRCB > 0,
                                      100 * seds_SORCB / seds_ESRCB, NA_real_),
    solar_dist_share_tot_elec = ifelse(!is.na(solar_dist_bbtu) & !is.na(seds_ESTCB) & seds_ESTCB > 0,
                                       100 * solar_dist_bbtu / seds_ESTCB, NA_real_),

    # Residential natural gas heating dependence (1998-2024)
    res_gas_share = ifelse(!is.na(seds_NGRCB) & !is.na(seds_TERCB) & seds_TERCB > 0,
                           100 * seds_NGRCB / seds_TERCB, NA_real_),
    # Motor gasoline per capita (1998-2024)
    ln_motorgas_pc = ifelse(!is.na(seds_MGACB) & seds_MGACB > 0, log(seds_MGACB / pop), NA_real_),

    # RPS / CES design & bindingness metrics
    rps_headline_minus_eff = x_rps_binding_audited - lbnl_rps_effective_target_pct,
    rps_exempt_load_share = ifelse(lbnl_rps_target_pct > 0, 1 - lbnl_rps_applicable_share, NA_real_),
    rps_shortfall_pct = ifelse(!is.na(lbnl_rps_achievement_pct), pmax(0, 100 - lbnl_rps_achievement_pct), NA_real_),
    net_billing_shifted = as.integer(netmeter_retail_vs_netbilling %in% c("net_billing_dg_tariff", "mixed_nem_netbilling")),
    is_100_ces = as.integer(w4_rps_audited == 3),
    wind_plus_solar_pct = windgen_pct + solargen_pct,
    zero_carbon_pct = windgen_pct + solargen_pct + hydrogen_pct + nucleargen_pct,

    # Policy change indicators (for retrenchment / ratchet / durability analysis)
    d_irt = irt_audited_2026 - dplyr::lag(irt_audited_2026, 1),
    d_rps_binding = x_rps_binding_audited - dplyr::lag(x_rps_binding_audited, 1),
    d_lbnl_eff_rps = lbnl_rps_effective_target_pct - dplyr::lag(lbnl_rps_effective_target_pct, 1),
    d_eers = x_eers - dplyr::lag(x_eers, 1),
    d_gastax_real = z_gasoline_tax_real_cpi - dplyr::lag(z_gasoline_tax_real_cpi, 1),
    d_gastax_nom = z_gasoline_tax_nominal - dplyr::lag(z_gasoline_tax_nominal, 1),
    d_policy_count_binding = policy_count_binding - dplyr::lag(policy_count_binding, 1),

    # Industry real GDP shares (1998-2025)
    sh_realgdp_mining_og = ifelse(realgdp_all > 0, 100 * realgdp_mining_og / realgdp_all, NA_real_),
    sh_realgdp_utilities = ifelse(realgdp_all > 0, 100 * realgdp_utilities / realgdp_all, NA_real_),
    sh_realgdp_mfg       = ifelse(realgdp_all > 0, 100 * realgdp_manufacturing / realgdp_all, NA_real_),
    sh_realgdp_prof      = ifelse(realgdp_all > 0, 100 * realgdp_prof_sci_tech / realgdp_all, NA_real_)
  ) %>%
  ungroup()

# Verify exact Kaya-Trade identity
kaya_check <- panel %>%
  filter(!is.na(ln_co2_elec_pc) & !is.na(ln_sales_pc) & !is.na(ln_gen_to_sales) & !is.na(ln_co2_per_mwh)) %>%
  mutate(err = abs(ln_co2_elec_pc - (ln_sales_pc + ln_gen_to_sales + ln_co2_per_mwh)))
cat(sprintf("   Exact Kaya-Trade identity max error: %.2e across %d state-years\n",
            max(kaya_check$err), nrow(kaya_check)))

# Save master panel
saveRDS(panel, file.path(out_data, "theory_panel_1998_2026.rds"))
cat(sprintf("DONE! Saved theory_panel_1998_2026.rds: %d rows x %d cols\n", nrow(panel), ncol(panel)))
