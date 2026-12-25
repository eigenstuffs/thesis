#!/usr/bin/env Rscript
# AWH (APSR Win Hunt) - Step 0: Build Clean Unified Master Panel & Lock Holdout Split
# Reproducible straight from git history (commit 4b87bed & 65c58cd) without mutating main files.

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
  library(readxl)
  library(sf)
  library(usmapdata)
})

options(scipen = 999)
set.seed(20261225)

repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
cache_dir <- file.path(repo_root, "awh/data_cache")
raw_dir   <- file.path(cache_dir, "repo_data")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(repo_root, "awh/outputs"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(repo_root, "awh/logs"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(repo_root, "awh/figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(repo_root, "awh/memos"), recursive = TRUE, showWarnings = FALSE)

# 1. Extract historical archive from git if not already cached
if (!file.exists(file.path(raw_dir, "data/raw_shormccarty.dta"))) {
  message("Extracting data/ and replication/ from git commit 4b87bed...")
  cmd <- sprintf("cd %s && git archive 4b87bed data replication | tar -x -C %s",
                 shQuote(repo_root), shQuote(raw_dir))
  stopifnot(system(cmd) == 0)
}
extra_dir <- file.path(raw_dir, "extra_history")
dir.create(extra_dir, recursive = TRUE, showWarnings = FALSE)
if (!file.exists(file.path(extra_dir, "panel_with_counts.csv"))) {
  cmd <- sprintf("cd %s && git show 65c58cd:panel_with_counts.csv > %s",
                 shQuote(repo_root), shQuote(file.path(extra_dir, "panel_with_counts.csv")))
  stopifnot(system(cmd) == 0)
}
if (!file.exists(file.path(extra_dir, "raw_prices.csv"))) {
  cmd <- sprintf("cd %s && git show 04b25d7:data/raw_prices.csv > %s",
                 shQuote(repo_root), shQuote(file.path(extra_dir, "raw_prices.csv")))
  stopifnot(system(cmd) == 0)
}

# Helper: state name <-> abbreviation
state_map <- tibble(
  StateName = c(state.name, "District of Columbia"),
  State = c(state.abb, "DC"),
  StateNoSpace = gsub(" ", "", c(state.name, "District of Columbia"))
)

clean_eia_wide <- function(path, header_row, data_rows, val_name) {
  raw <- read.csv(path, header = FALSE, stringsAsFactors = FALSE, check.names = FALSE)
  hdr <- as.character(unlist(raw[header_row, ]))
  df <- raw[data_rows, , drop = FALSE]
  colnames(df) <- hdr
  # keep only State and valid 4-digit year columns
  yr_cols <- which(grepl("^[0-9]{4}$", colnames(df)))
  df <- df[, c(1, yr_cols), drop = FALSE]
  colnames(df)[1] <- "StateRaw"
  df %>%
    mutate(StateClean = gsub("[* ]", "", trimws(StateRaw))) %>%
    left_join(state_map %>% select(StateNoSpace, State), by = c("StateClean" = "StateNoSpace")) %>%
    mutate(State = coalesce(State, ifelse(StateClean %in% state_map$State, StateClean, NA_character_))) %>%
    filter(!is.na(State), State != "DC") %>%
    select(State, all_of(colnames(df)[-1])) %>%
    mutate(across(-State, as.character)) %>%
    pivot_longer(-State, names_to = "Year", values_to = val_name) %>%
    mutate(
      Year = as.integer(Year),
      !!val_name := as.numeric(gsub(",", "", trimws(.data[[val_name]])))
    ) %>%
    filter(Year >= 1995, Year <= 2021)
}

# 2. Load EIA SEDS core series (exact definitions!)
# raw_emissions.csv: Energy-related CO2 emissions (MMT)
e_raw <- read.csv(file.path(raw_dir, "data/raw_emissions.csv"), header = FALSE, stringsAsFactors = FALSE)
e_hdr_row <- which(trimws(e_raw[, 1]) == "State")[1]
emissions <- clean_eia_wide(file.path(raw_dir, "data/raw_emissions.csv"),
                            header_row = e_hdr_row,
                            data_rows = (e_hdr_row + 1):(e_hdr_row + 51),
                            val_name = "TotalCO2_SEDS_MMT")

ci_raw <- read.csv(file.path(raw_dir, "data/raw_ci.csv"), header = FALSE, stringsAsFactors = FALSE)
ci_hdr_row <- which(trimws(ci_raw[, 1]) == "State")[1]
ci <- clean_eia_wide(file.path(raw_dir, "data/raw_ci.csv"),
                     header_row = ci_hdr_row,
                     data_rows = (ci_hdr_row + 1):(ci_hdr_row + 51),
                     val_name = "CarbonIntensity_kg_per_MMBtu")

ei_raw <- read.csv(file.path(raw_dir, "data/raw_ei.csv"), header = FALSE, stringsAsFactors = FALSE)
ei_hdr_row <- which(trimws(ei_raw[, 1]) == "State")[1]
ei <- clean_eia_wide(file.path(raw_dir, "data/raw_ei.csv"),
                     header_row = ei_hdr_row,
                     data_rows = (ei_hdr_row + 1):(ei_hdr_row + 51),
                     val_name = "EnergyIntensity_kBtu_per_2012USD")

rgdp_raw <- read.csv(file.path(raw_dir, "data/raw_gdp.csv"), header = FALSE, stringsAsFactors = FALSE)
rgdp_hdr_row <- which(trimws(rgdp_raw[, 1]) == "State")[1]
real_gdp <- clean_eia_wide(file.path(raw_dir, "data/raw_gdp.csv"),
                           header_row = rgdp_hdr_row,
                           data_rows = (rgdp_hdr_row + 1):(rgdp_hdr_row + 51),
                           val_name = "RealGDP_M2012USD")

cgdp_raw <- read.csv(file.path(raw_dir, "data/raw_currentgdp.csv"), header = FALSE, stringsAsFactors = FALSE)
cgdp_hdr_row <- which(trimws(cgdp_raw[, 1]) == "State")[1]
curr_gdp <- clean_eia_wide(file.path(raw_dir, "data/raw_currentgdp.csv"),
                           header_row = cgdp_hdr_row,
                           data_rows = (cgdp_hdr_row + 1):(cgdp_hdr_row + 51),
                           val_name = "CurrentGDP_MUSD")

pop_raw <- read.csv(file.path(raw_dir, "data/raw_pop.csv"), header = FALSE, stringsAsFactors = FALSE)
pop_hdr_row <- which(trimws(pop_raw[, 1]) == "State")[1]
pop <- clean_eia_wide(file.path(raw_dir, "data/raw_pop.csv"),
                      header_row = pop_hdr_row,
                      data_rows = (pop_hdr_row + 1):(pop_hdr_row + 51),
                      val_name = "Pop_Thousands")

# Base grid: 50 states x 1998-2020
panel <- expand_grid(State = state.abb, Year = 1998L:2020L) %>%
  left_join(emissions, by = c("State", "Year")) %>%
  left_join(ci, by = c("State", "Year")) %>%
  left_join(ei, by = c("State", "Year")) %>%
  left_join(real_gdp, by = c("State", "Year")) %>%
  left_join(curr_gdp, by = c("State", "Year")) %>%
  left_join(pop, by = c("State", "Year")) %>%
  mutate(
    EmissionsPerCapita_tCO2 = (TotalCO2_SEDS_MMT * 1e6) / (Pop_Thousands * 1e3), # metric tons CO2 per person
    RealGDPPerCapita_2012USD = (RealGDP_M2012USD * 1e6) / (Pop_Thousands * 1e3),
    CurrentGDPPerCapita_USD = (CurrentGDP_MUSD * 1e6) / (Pop_Thousands * 1e3),
    StateGDPDeflator = CurrentGDP_MUSD / RealGDP_M2012USD
  )

# Regions (Census & BEA)
regions_cph <- read.csv(file.path(raw_dir, "data/regions from cphalpert.csv")) %>%
  select(State = State.Code, CensusRegion = Region, CensusDivision = Division)
bea_reg <- read.csv(file.path(raw_dir, "replication/covariates/bea_regions.csv")) %>%
  select(State = abb, BEARegion = bea_region)

panel <- panel %>%
  left_join(regions_cph, by = "State") %>%
  left_join(bea_reg, by = "State")

# 3. Shor & McCarty (2023) State Legislature Ideology & Polarization (1993-2020)
sm <- read_dta(file.path(raw_dir, "data/raw_shormccarty.dta")) %>%
  rename(State = st, Year = year) %>%
  mutate(
    Year = as.integer(Year),
    HouseMajorityRep = case_when(
      is.na(hou_rep) | is.na(hou_majority) ~ NA_integer_,
      hou_rep == hou_majority ~ 1L,
      TRUE ~ 0L
    ),
    SenateMajorityRep = case_when(
      is.na(sen_rep) | is.na(sen_majority) ~ NA_integer_,
      sen_rep == sen_majority ~ 1L,
      TRUE ~ 0L
    ),
    UnifiedRep = case_when(
      is.na(HouseMajorityRep) | is.na(SenateMajorityRep) ~ NA_integer_,
      HouseMajorityRep == 1L & SenateMajorityRep == 1L ~ 1L,
      TRUE ~ 0L
    ),
    UnifiedDem = case_when(
      is.na(HouseMajorityRep) | is.na(SenateMajorityRep) ~ NA_integer_,
      HouseMajorityRep == 0L & SenateMajorityRep == 0L ~ 1L,
      TRUE ~ 0L
    ),
    SplitLegislature = case_when(
      is.na(HouseMajorityRep) | is.na(SenateMajorityRep) ~ NA_integer_,
      HouseMajorityRep != SenateMajorityRep ~ 1L,
      TRUE ~ 0L
    ),
    LegControl = case_when(
      UnifiedDem == 1L ~ "UnifiedDem",
      SplitLegislature == 1L ~ "Split",
      UnifiedRep == 1L ~ "UnifiedRep",
      TRUE ~ NA_character_
    )
  ) %>%
  rowwise() %>%
  mutate(
    Ideology = mean(c(hou_chamber, sen_chamber), na.rm = TRUE),
    Polarization = mean(c(h_diffs, s_diffs), na.rm = TRUE),
    PartyDistance = mean(c(h_distance, s_distance), na.rm = TRUE),
    Dems = mean(c(hou_dem, sen_dem), na.rm = TRUE),
    Reps = mean(c(hou_rep, sen_rep), na.rm = TRUE),
    MajorityMed = mean(c(hou_majority, sen_majority), na.rm = TRUE),
    MinorityMed = mean(c(hou_minority, sen_minority), na.rm = TRUE),
    DemSD = mean(c(h_dem_sd, s_dem_sd), na.rm = TRUE),
    RepSD = mean(c(h_rep_sd, s_rep_sd), na.rm = TRUE),
    ChamberSD = mean(c(h_chamber_sd, s_chamber_sd), na.rm = TRUE),
    ChamberGap = ifelse(!is.na(hou_chamber) & !is.na(sen_chamber), abs(hou_chamber - sen_chamber), NA_real_)
  ) %>%
  ungroup() %>%
  mutate(across(c(Ideology, Polarization, PartyDistance, Dems, Reps, MajorityMed, MinorityMed, DemSD, RepSD, ChamberSD),
                ~ifelse(is.nan(.x), NA_real_, .x))) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    Ideology_lag1 = lag(Ideology, 1), Ideology_lag2 = lag(Ideology, 2), Ideology_lag3 = lag(Ideology, 3), Ideology_lag4 = lag(Ideology, 4),
    Polarization_lag1 = lag(Polarization, 1), Polarization_lag2 = lag(Polarization, 2), Polarization_lag3 = lag(Polarization, 3), Polarization_lag4 = lag(Polarization, 4),
    Dems_lag1 = lag(Dems, 1), Dems_lag2 = lag(Dems, 2),
    Reps_lag1 = lag(Reps, 1), Reps_lag2 = lag(Reps, 2),
    UnifiedRep_lag1 = lag(UnifiedRep, 1), UnifiedRep_lag2 = lag(UnifiedRep, 2), UnifiedRep_lag3 = lag(UnifiedRep, 3),
    UnifiedDem_lag1 = lag(UnifiedDem, 1), UnifiedDem_lag2 = lag(UnifiedDem, 2),
    SplitLegislature_lag1 = lag(SplitLegislature, 1), SplitLegislature_lag2 = lag(SplitLegislature, 2),
    d_Ideology = Ideology - lag(Ideology, 1),
    d_Polarization = Polarization - lag(Polarization, 1),
    d_Reps = Reps - lag(Reps, 1),
    d_Dems = Dems - lag(Dems, 1),
    FlipToUnifiedRep = as.integer(UnifiedRep == 1L & lag(UnifiedRep, 1) == 0L),
    FlipToUnifiedDem = as.integer(UnifiedDem == 1L & lag(UnifiedDem, 1) == 0L)
  ) %>%
  ungroup() %>%
  select(State, Year, hou_chamber, sen_chamber, hou_dem, sen_dem, hou_rep, sen_rep, h_diffs, s_diffs,
         Ideology, Polarization, PartyDistance, Dems, Reps, MajorityMed, MinorityMed, DemSD, RepSD, ChamberSD, ChamberGap,
         HouseMajorityRep, SenateMajorityRep, UnifiedRep, UnifiedDem, SplitLegislature, LegControl,
         ends_with("_lag1"), ends_with("_lag2"), ends_with("_lag3"), ends_with("_lag4"),
         starts_with("d_"), starts_with("FlipTo"))

panel <- panel %>% left_join(sm, by = c("State", "Year"))

# 4. Caughey & Warshaw (2021) Mass Public Opinion & General Policy Liberalism
cw <- read_dta(file.path(raw_dir, "replication/validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta")) %>%
  rename(State = abb, Year = year) %>%
  mutate(Year = as.integer(Year)) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    mass_econ_con_lag1 = lag(mass_econ_con_est, 1),
    mass_cult_con_lag1 = lag(mass_cult_con_est, 1),
    policy_econ_lag1 = lag(policy_updated_economic, 1),
    policy_soc_lag1 = lag(policy_updated_social, 1)
  ) %>%
  ungroup()

panel <- panel %>% left_join(cw, by = c("State", "Year"))

# 5. Bergquist & Warshaw (2023) Climate Policy Liberalism + Individual Policies + Utility Dereg + ACEEE
cpl <- read.csv(file.path(raw_dir, "replication/policy_index_outputs/state_climate_policy_liberalism.csv")) %>%
  select(State = abb, Year = year, climate_irt = est, climate_irt_se = std_err) %>%
  mutate(Year = as.integer(Year)) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    climate_irt_lag1 = lag(climate_irt, 1),
    climate_irt_lag2 = lag(climate_irt, 2),
    climate_irt_lag3 = lag(climate_irt, 3),
    d_climate_irt = climate_irt - lag(climate_irt, 1)
  ) %>%
  ungroup()

pol <- read.csv(file.path(raw_dir, "replication/policies_updated.csv")) %>%
  filter(year >= 1998, year <= 2020, abb != "DC") %>%
  select(-X) %>%
  rename(State = abb, Year = year) %>%
  mutate(Year = as.integer(Year))

# Clean policy indices WITHOUT BanGasHookupBans contamination and WITHOUT NOCB corruption!
# Separate Mandate vs Voluntary/Incentive vs Clean Total (using consistently observed 1998-2020 policies)
always_observed_proclimate <- c(
  "climate_action_plan_21", "environment_publicbenefit_funds_21", "fgd_21", "ghg_standards_21",
  "netmeter_yearadopted_21", "pace_21", "w_complete_streets_21", "w_ee_21",
  "w_environment_solar_taxcredit_21", "w_environment_state_nepas_21", "w_ghg_targets_21",
  "w_mgpo_21", "w4_electric_decoupling_21", "w4_environment_state_rps_21", "w4_gas_decoupling_21"
)
# Distinguish binary count of adopted policies vs ordinal sum
mandate_policies <- c("w4_environment_state_rps_21", "environment_ghg_cap_21", "environment_ca_car_emissions_standards_21",
                      "ghg_standards_21", "w_ghg_targets_21", "fgd_21", "w_mgpo_21")
incentive_efficiency_policies <- c("w_ee_21", "w4_electric_decoupling_21", "w4_gas_decoupling_21",
                                   "public_building_standards", "w_complete_streets_21", "pace_21",
                                   "w_environment_solar_taxcredit_21", "netmeter_yearadopted_21",
                                   "environment_publicbenefit_funds_21", "climate_action_plan_21")

pol <- pol %>%
  mutate(
    Pol_CleanSum_Balanced = rowSums(across(all_of(always_observed_proclimate)), na.rm = TRUE),
    Pol_CleanBinaryCount_Balanced = rowSums(across(all_of(always_observed_proclimate), ~as.integer(.x > 0)), na.rm = TRUE),
    Pol_MandateCount = rowSums(across(all_of(mandate_policies), ~as.integer(!is.na(.x) & .x > 0))),
    Pol_IncentiveEffCount = rowSums(across(all_of(incentive_efficiency_policies), ~as.integer(!is.na(.x) & .x > 0))),
    RPS_binding = x_rps_targets_bindingonly,
    EERS_target = x_eers,
    GasTax = z_gasoline_tax,
    PreemptGasBan = environment_preemption_naturalgasbans
  )

# Utility deregulation (UNUSED in thesis & B&W!)
ud <- read.csv(file.path(raw_dir, "replication/policy_data/environment_utility_deregulation_21.csv")) %>%
  pivot_longer(starts_with("X"), names_to = "Year", values_to = "UtilityDereg") %>%
  mutate(Year = as.integer(sub("X", "", Year))) %>%
  filter(abb != "DC", Year >= 1998, Year <= 2020) %>%
  select(State = abb, Year, UtilityDereg) %>%
  group_by(State) %>%
  mutate(EverDeregulated = as.integer(any(UtilityDereg == 1, na.rm = TRUE))) %>%
  ungroup()

# ACEEE Energy Efficiency Scorecard
aceee <- read.csv(file.path(raw_dir, "replication/validation_data/aceee_scores.csv")) %>%
  filter(abb != "DC") %>%
  pivot_longer(starts_with("aceee_"), names_to = "yr2", values_to = "ACEEE_Score") %>%
  mutate(Year = 2000L + as.integer(sub("aceee_", "", yr2))) %>%
  select(State = abb, Year, ACEEE_Score)

panel <- panel %>%
  left_join(cpl, by = c("State", "Year")) %>%
  left_join(pol, by = c("State", "Year")) %>%
  left_join(ud, by = c("State", "Year")) %>%
  left_join(aceee, by = c("State", "Year"))

# 6. EIA Electric-Sector Emissions (CO2, SO2, NOx) — Total, Utility, and IPP!
em_elec <- read_csv(file.path(raw_dir, "replication/outcome_data/EIA_emission_annual_1990-2020.csv"), show_col_types = FALSE) %>%
  rename(Year = Year, State = State, Producer = `Producer Type`, Source = `Energy Source`,
         CO2_mt = `CO2\n(Metric Tons)`, SO2_mt = `SO2\n(Metric Tons)`, NOx_mt = `NOx\n(Metric Tons)`) %>%
  filter(Source == "All Sources", Year >= 1998, Year <= 2020, State %in% state.abb)

em_tot <- em_elec %>% filter(Producer == "Total Electric Power Industry") %>%
  select(State, Year, Elec_CO2_mt = CO2_mt, Elec_SO2_mt = SO2_mt, Elec_NOx_mt = NOx_mt)
em_util <- em_elec %>% filter(Producer == "Electric Utility") %>%
  select(State, Year, Util_CO2_mt = CO2_mt, Util_SO2_mt = SO2_mt, Util_NOx_mt = NOx_mt)
em_ipp <- em_elec %>% filter(Producer %in% c("IPP NAICS-22 Non-Cogen", "IPP NAICS-22 Cogen")) %>%
  group_by(State, Year) %>%
  summarise(IPP_CO2_mt = sum(CO2_mt, na.rm = TRUE), IPP_SO2_mt = sum(SO2_mt, na.rm = TRUE), IPP_NOx_mt = sum(NOx_mt, na.rm = TRUE), .groups = "drop")

panel <- panel %>%
  left_join(em_tot, by = c("State", "Year")) %>%
  left_join(em_util, by = c("State", "Year")) %>%
  left_join(em_ipp, by = c("State", "Year")) %>%
  mutate(
    Elec_CO2_MMT = Elec_CO2_mt / 1e6,
    NonElec_CO2_MMT = pmax(TotalCO2_SEDS_MMT - Elec_CO2_MMT, NA_real_), # check if any negative in audit!
    NonElec_CO2_raw_MMT = TotalCO2_SEDS_MMT - Elec_CO2_MMT,
    Elec_CO2_pc = Elec_CO2_mt / (Pop_Thousands * 1e3),
    NonElec_CO2_pc = (NonElec_CO2_raw_MMT * 1e6) / (Pop_Thousands * 1e3),
    Elec_SO2_pc = Elec_SO2_mt / (Pop_Thousands * 1e3),
    Elec_NOx_pc = Elec_NOx_mt / (Pop_Thousands * 1e3),
    IPP_CO2_Share = IPP_CO2_mt / Elec_CO2_mt
  )

# 7. EIA Disaggregated Electricity Generation (Levels + Shares + Per Capita)
gen <- read_csv(file.path(raw_dir, "replication/outcome_data/EIA_annual_generation_state.csv"), show_col_types = FALSE) %>%
  filter(`TYPE OF PRODUCER` == "Total Electric Power Industry", YEAR >= 1998, YEAR <= 2020, STATE %in% state.abb) %>%
  select(State = STATE, Year = YEAR, Source = `ENERGY SOURCE`, MWh = `GENERATION (Megawatthours)`) %>%
  pivot_wider(names_from = Source, values_from = MWh, values_fill = 0) %>%
  transmute(
    State, Year = as.integer(Year),
    Gen_Total_MWh = Total,
    Gen_Coal_MWh = Coal,
    Gen_Gas_MWh = `Natural Gas`,
    Gen_Nuclear_MWh = Nuclear,
    Gen_Wind_MWh = Wind,
    Gen_Solar_MWh = `Solar Thermal and Photovoltaic`,
    Gen_Hydro_MWh = `Hydroelectric Conventional`,
    Gen_Oil_MWh = Petroleum,
    Gen_OtherRenew_MWh = `Wood and Wood Derived Fuels` + `Other Biomass` + Geothermal,
    Gen_WindSolar_MWh = Gen_Wind_MWh + Gen_Solar_MWh,
    Gen_AllRenew_MWh = Gen_Wind_MWh + Gen_Solar_MWh + Gen_Hydro_MWh + Gen_OtherRenew_MWh,
    Gen_ZeroCarbon_MWh = Gen_AllRenew_MWh + Gen_Nuclear_MWh,
    Gen_Coal_Share = 100 * Gen_Coal_MWh / Gen_Total_MWh,
    Gen_Gas_Share = 100 * Gen_Gas_MWh / Gen_Total_MWh,
    Gen_Nuclear_Share = 100 * Gen_Nuclear_MWh / Gen_Total_MWh,
    Gen_Wind_Share = 100 * Gen_Wind_MWh / Gen_Total_MWh,
    Gen_Solar_Share = 100 * Gen_Solar_MWh / Gen_Total_MWh,
    Gen_WindSolar_Share = 100 * Gen_WindSolar_MWh / Gen_Total_MWh,
    Gen_Hydro_Share = 100 * Gen_Hydro_MWh / Gen_Total_MWh,
    Gen_AllRenew_Share = 100 * Gen_AllRenew_MWh / Gen_Total_MWh,
    Gen_ZeroCarbon_Share = 100 * Gen_ZeroCarbon_MWh / Gen_Total_MWh,
    Elec_CarbonIntensity_t_per_MWh = NA_real_ # filled after join
  )

# Also compute IPP share of total generation!
gen_ipp <- read_csv(file.path(raw_dir, "replication/outcome_data/EIA_annual_generation_state.csv"), show_col_types = FALSE) %>%
  filter(`TYPE OF PRODUCER` %in% c("Electric Generators, Independent Power Producers", "Combined Heat and Power, Electric Power"),
         `ENERGY SOURCE` == "Total", YEAR >= 1998, YEAR <= 2020, STATE %in% state.abb) %>%
  group_by(State = STATE, Year = as.integer(YEAR)) %>%
  summarise(Gen_IPP_Total_MWh = sum(`GENERATION (Megawatthours)`, na.rm = TRUE), .groups = "drop")

panel <- panel %>%
  left_join(gen, by = c("State", "Year")) %>%
  left_join(gen_ipp, by = c("State", "Year")) %>%
  mutate(
    Elec_CarbonIntensity_t_per_MWh = Elec_CO2_mt / Gen_Total_MWh,
    Gen_IPP_Share = 100 * replace_na(Gen_IPP_Total_MWh, 0) / Gen_Total_MWh,
    Gen_Wind_MWh_pc = Gen_Wind_MWh / (Pop_Thousands * 1e3),
    Gen_Solar_MWh_pc = Gen_Solar_MWh / (Pop_Thousands * 1e3),
    Gen_WindSolar_MWh_pc = Gen_WindSolar_MWh / (Pop_Thousands * 1e3),
    Gen_Coal_MWh_pc = Gen_Coal_MWh / (Pop_Thousands * 1e3),
    Gen_Gas_MWh_pc = Gen_Gas_MWh / (Pop_Thousands * 1e3)
  )

# 8. EIA State Primary Energy Production (Coal, Gas, Crude Oil, Renewables, Nuclear, Total) & Consumption
prod <- read_excel(file.path(raw_dir, "replication/outcome_data/EIA_StateEnergyProduction.xlsx"), sheet = 1) %>%
  filter(StateCode %in% state.abb, MSN %in% c("CLPRB", "NGMPB", "PAPRB", "REPRB", "NUETB", "TEPRB", "TETCB", "WYTCB", "SOTCB")) %>%
  select(State = StateCode, MSN, `1998`:`2020`) %>%
  pivot_longer(`1998`:`2020`, names_to = "Year", values_to = "BBtu") %>%
  mutate(Year = as.integer(Year)) %>%
  pivot_wider(names_from = MSN, values_from = BBtu, values_fill = 0) %>%
  transmute(
    State, Year,
    Prod_Coal_BBtu = CLPRB,
    Prod_Gas_BBtu = NGMPB,
    Prod_Oil_BBtu = PAPRB,
    Prod_Fossil_BBtu = CLPRB + NGMPB + PAPRB,
    Prod_Renew_BBtu = REPRB,
    Prod_Nuclear_BBtu = NUETB,
    Prod_Total_BBtu = TEPRB,
    Cons_Total_BBtu = TETCB,
    EnergyExporterRatio = TEPRB / TETCB
  )

panel <- panel %>%
  left_join(prod, by = c("State", "Year")) %>%
  mutate(
    FossilProd_pc_MMBtu = Prod_Fossil_BBtu / Pop_Thousands,
    CoalProd_pc_MMBtu = Prod_Coal_BBtu / Pop_Thousands,
    GasProd_pc_MMBtu = Prod_Gas_BBtu / Pop_Thousands,
    OilProd_pc_MMBtu = Prod_Oil_BBtu / Pop_Thousands,
    FossilShareOfEnergyCons = Prod_Fossil_BBtu / Cons_Total_BBtu
  )

# 9. EIA Electricity Prices (2001-2020) + Bergquist & Warshaw Economic & Energy Outcomes
bw_env <- new.env()
load(file.path(raw_dir, "replication/cleaned_data_for_analysis.Rda"), envir = bw_env)
bw <- bw_env$analysis2 %>%
  filter(abb %in% state.abb) %>%
  select(State = abb, Year = year,
         ElecPrice_cents_kWh = electricityprice_current,
         Jobs_Total = jobs_current,
         Wages_Total = wages_current,
         JobsPerCapita = jobspercapita_current,
         WagesPerWorker = wagesperworker_current,
         UnionRate_BW = unionizationrate,
         FFCons_Share = ffcons_current,
         RenewCons_Share = renewcons_current,
         ElecRetailCons_BBtu = electricity.retailsales.enduse_current)

panel <- panel %>% left_join(bw, by = c("State", "Year"))

# 10. BEA Sectoral GDP (Mining/Oil/Gas, Utilities, Manufacturing shares of All Industry Total)
read_bea_gdp_state <- function(st) {
  f <- file.path(raw_dir, sprintf("replication/outcome_data/StateGDP/SAGDP2N_%s_1997_2021.csv", st))
  if (!file.exists(f)) return(NULL)
  d <- suppressWarnings(read_csv(f, show_col_types = FALSE)) %>%
    filter(LineCode %in% c(1, 6, 7, 8, 10, 12)) %>%
    select(LineCode, `1998`:`2020`) %>%
    mutate(across(-LineCode, as.character)) %>%
    pivot_longer(-LineCode, names_to = "Year", values_to = "val") %>%
    mutate(State = st, Year = as.integer(Year), val = suppressWarnings(as.numeric(val))) %>%
    pivot_wider(names_from = LineCode, values_from = val, names_prefix = "GDP_L")
  d
}
bea_gdp_sec <- bind_rows(lapply(state.abb, read_bea_gdp_state)) %>%
  transmute(
    State, Year,
    GDP_MiningOilGas_Share = 100 * GDP_L6 / GDP_L1,
    GDP_OilGas_Share = 100 * GDP_L7 / GDP_L1,
    GDP_MiningExOG_Share = 100 * GDP_L8 / GDP_L1,
    GDP_Utilities_Share = 100 * GDP_L10 / GDP_L1,
    GDP_Manufacturing_Share = 100 * GDP_L12 / GDP_L1
  )

# BEA Sectoral Employment (Mining, Utilities, Manufacturing, Farm)
read_bea_emp_state <- function(st) {
  f <- file.path(raw_dir, sprintf("replication/outcome_data/StateEmployment/SAEMP25N_%s_1998_2020.csv", st))
  if (!file.exists(f)) return(NULL)
  d <- suppressWarnings(read_csv(f, show_col_types = FALSE)) %>%
    filter(LineCode %in% c(10, 70, 200, 300, 400, 500)) %>%
    select(LineCode, `1998`:`2020`) %>%
    mutate(across(-LineCode, as.character)) %>%
    pivot_longer(-LineCode, names_to = "Year", values_to = "val") %>%
    mutate(State = st, Year = as.integer(Year), val = suppressWarnings(as.numeric(val))) %>%
    pivot_wider(names_from = LineCode, values_from = val, names_prefix = "EMP_L")
  d
}
bea_emp_sec <- bind_rows(lapply(state.abb, read_bea_emp_state)) %>%
  transmute(
    State, Year,
    Emp_Total = EMP_L10,
    Emp_Farm_Share = 100 * EMP_L70 / EMP_L10,
    Emp_Mining_Share = 100 * EMP_L200 / EMP_L10,
    Emp_Utilities_Share = 100 * EMP_L300 / EMP_L10,
    Emp_Construction_Share = 100 * EMP_L400 / EMP_L10,
    Emp_Manufacturing_Share = 100 * EMP_L500 / EMP_L10
  )

panel <- panel %>%
  left_join(bea_gdp_sec, by = c("State", "Year")) %>%
  left_join(bea_emp_sec, by = c("State", "Year"))

# 11. Urbanization (2010 & 2020 Census)
urb <- read.csv(file.path(raw_dir, "data/raw_urban.csv"), check.names = FALSE)
urb_clean <- tibble(
  State = urb$`STATE ABBREV`,
  PctUrban_2010 = as.numeric(gsub("%", "", urb[[grep("2010 PCT URBAN", names(urb))]])),
  PctUrban_2020 = as.numeric(gsub("%", "", urb[[grep("2020 PCT URBAN", names(urb))]]))
) %>% filter(State %in% state.abb)

panel <- panel %>% left_join(urb_clean, by = "State")

# 12. NREL Geospatial Wind & Solar Technical Potential (spatial join to US states)
# Note: usmapdata uses Alaska/Hawaii shifted projection; for lat/lon point-in-polygon we use contiguous 48 via sf!
# Check CRS of usmapdata::us_map("states")
us_states_sf <- usmapdata::us_map("states") %>%
  filter(!abbr %in% c("AK", "HI", "DC")) %>%
  st_transform(4326) %>%
  st_make_valid()

pv_pts <- read_csv(file.path(raw_dir, "data/pv_reference_2020.csv"), show_col_types = FALSE) %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326)
pv_joined <- st_join(pv_pts, us_states_sf %>% select(State = abbr), join = st_within) %>%
  st_drop_geometry() %>%
  filter(!is.na(State)) %>%
  group_by(State) %>%
  summarise(
    NREL_Solar_Sites = n(),
    NREL_Solar_CapMW = sum(capacity_mw, na.rm = TRUE),
    NREL_Solar_MeanCF = mean(capacity_factor, na.rm = TRUE),
    NREL_Solar_P90CF = quantile(capacity_factor, 0.90, na.rm = TRUE),
    NREL_Solar_MeanGHI = mean(global_horizontal_irradiance, na.rm = TRUE),
    .groups = "drop"
  )

wind_pts <- read_csv(file.path(raw_dir, "data/Reference_Access_Siting_Regime_ATB_Mid_Turbine.csv"), show_col_types = FALSE) %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326)
wind_joined <- st_join(wind_pts, us_states_sf %>% select(State = abbr), join = st_within) %>%
  st_drop_geometry() %>%
  filter(!is.na(State)) %>%
  group_by(State) %>%
  summarise(
    NREL_Wind_Sites = n(),
    NREL_Wind_CapMW = sum(capacity_mw, na.rm = TRUE),
    NREL_Wind_MeanCF = mean(capacity_factor, na.rm = TRUE),
    NREL_Wind_P90CF = quantile(capacity_factor, 0.90, na.rm = TRUE),
    NREL_Wind_MeanSpeed = mean(wind_speed_120meters, na.rm = TRUE),
    .groups = "drop"
  )

panel <- panel %>%
  left_join(pv_joined, by = "State") %>%
  left_join(wind_joined, by = "State")

# 13. Pre-baseline state characteristics (1998-2000 averages for clean heterogeneity / positivity checks)
baseline_98_00 <- panel %>%
  filter(Year %in% 1998:2000) %>%
  group_by(State) %>%
  summarise(
    Base_CoalGen_Share = mean(Gen_Coal_Share, na.rm = TRUE),
    Base_FossilProd_pc = mean(FossilProd_pc_MMBtu, na.rm = TRUE),
    Base_MiningGDP_Share = mean(GDP_MiningOilGas_Share, na.rm = TRUE),
    Base_CarbonIntensity = mean(CarbonIntensity_kg_per_MMBtu, na.rm = TRUE),
    Base_EnergyIntensity = mean(EnergyIntensity_kBtu_per_2012USD, na.rm = TRUE),
    Base_Emissions_pc = mean(EmissionsPerCapita_tCO2, na.rm = TRUE),
    Base_Ideology = mean(Ideology, na.rm = TRUE),
    Base_Polarization = mean(Polarization, na.rm = TRUE),
    Base_MassEconCon = mean(mass_econ_con_est, na.rm = TRUE),
    Base_MassCultCon = mean(mass_cult_con_est, na.rm = TRUE),
    .groups = "drop"
  )

panel <- panel %>% left_join(baseline_98_00, by = "State")

# 14. LOCK PRE-REGISTERED HOLDOUT SPLIT (BEFORE ANY EXPLORATORY REGRESSIONS!)
# Stratified 20% cross-state holdout (10 states: 2 NE, 2 MW, 3 S, 3 W) + Later-wave temporal holdout (2017-2020)
set.seed(20261225)
state_reg <- panel %>% distinct(State, CensusRegion) %>% arrange(CensusRegion, State)
holdout_counts <- c("Northeast" = 2L, "Midwest" = 2L, "South" = 3L, "West" = 3L)
holdout_states <- state_reg %>%
  group_by(CensusRegion) %>%
  group_modify(~ slice_sample(.x, n = holdout_counts[.y$CensusRegion[1]])) %>%
  ungroup() %>%
  pull(State) %>%
  sort()

holdout_df <- state_reg %>%
  mutate(holdout_state = State %in% holdout_states)
write.csv(holdout_df, file.path(repo_root, "awh/logs/holdout_split.csv"), row.names = FALSE)

panel <- panel %>%
  mutate(
    holdout_state = State %in% holdout_states,
    holdout_wave  = Year >= 2017L,
    in_discovery  = (!holdout_state) & (!holdout_wave),
    split_label   = case_when(
      !holdout_state & !holdout_wave ~ "Discovery (40 states, 1998-2016)",
      !holdout_state &  holdout_wave ~ "Holdout_Wave (40 states, 2017-2020)",
       holdout_state & !holdout_wave ~ "Holdout_State (10 states, 1998-2016)",
       holdout_state &  holdout_wave ~ "Holdout_Both (10 states, 2017-2020)"
    )
  )

saveRDS(panel, file.path(cache_dir, "master_panel.rds"))
write.csv(panel, file.path(cache_dir, "master_panel.csv"), row.names = FALSE)

cat("SUCCESS: Master panel built.\n")
cat("Dimensions:", nrow(panel), "rows x", ncol(panel), "cols\n")
cat("Holdout states (10, locked):", paste(holdout_states, collapse = ", "), "\n")
print(table(panel$split_label))
