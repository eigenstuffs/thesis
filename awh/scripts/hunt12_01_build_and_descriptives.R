#!/usr/bin/env Rscript
# Hunt 12 - Step 1: Build clean 1970-2016 Discovery Panel (40 states x 47 years = 1,880)
# and 1990-2016 EIA Generation/Emissions Panel (40 states x 27 years = 1,080).
# STRICT DISCOVERY LOCK: 40 Discovery states ONLY, Year <= 2016 ONLY.

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
  library(readxl)
})

options(scipen = 999, width = 150)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
raw_dir   <- file.path(repo_root, "awh/data_cache/repo_data/replication")
extra_dir <- file.path(repo_root, "awh/data_cache/repo_data/extra_history")
out_dir   <- file.path(repo_root, "awh/outputs")

holdout <- read_csv(file.path(repo_root, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
disc_meta <- holdout %>% filter(!holdout_state)
disc_states <- disc_meta$State
stopifnot(length(disc_states) == 40)

state_map <- tibble(StateName = state.name, State = state.abb)
bea_reg <- read_csv(file.path(raw_dir, "covariates/bea_regions.csv"), show_col_types = FALSE)

# ------------------------------------------------------------------------------
# 1. EIA_energy.csv (State energy-related CO2, 1970-2016, MMT CO2)
# ------------------------------------------------------------------------------
co2_raw <- read_csv(file.path(raw_dir, "outcome_data/EIA_energy.csv"), show_col_types = FALSE)
co2_disc <- co2_raw %>%
  rename(StateName = State) %>%
  inner_join(state_map, by = "StateName") %>%
  filter(State %in% disc_states) %>%
  select(State, `1970`:`2016`) %>%
  mutate(across(`1970`:`2016`, as.numeric)) %>%
  pivot_longer(`1970`:`2016`, names_to = "Year", values_to = "CO2_MMT") %>%
  mutate(Year = as.integer(Year))

stopifnot(nrow(co2_disc) == 1880)
cat("CO2_MMT NAs:", sum(is.na(co2_disc$CO2_MMT)), "Min/Max:", min(co2_disc$CO2_MMT), max(co2_disc$CO2_MMT), "\n")

# ------------------------------------------------------------------------------
# 2. SEDS Consumption (1970-2016, Billion Btu)
# ------------------------------------------------------------------------------
seds_raw <- read_csv(file.path(raw_dir, "outcome_data/EIA_annual_totalconsumption_state.csv"), show_col_types = FALSE)
msn_codes <- read_csv(file.path(raw_dir, "outcome_data/MSN_codes.csv"), show_col_types = FALSE)

# Check propane/HGL/LPG MSNs in SEDS
cat("\nPropane / HGL / LPG MSNs in SEDS:\n")
print(tibble(MSN = unique(seds_raw$MSN)) %>%
        left_join(msn_codes %>% select(MSN, Description, Unit), by = "MSN") %>%
        filter(grepl("propane|hydrocarbon gas|liquefied|jet fuel|wood|biomass|coal.*ind|interstate|loss", Description, ignore.case = TRUE)) %>%
        filter(grepl("B$", MSN)), n = 40)

seds_msns <- c(
  # Totals & sectors
  "TETCB", "TEEIB", "TEICB", "TERCB", "TECCB", "TEACB",
  # Coal
  "CLTCB", "CLEIB", "CLICB", "CLCCB", "CLRCB", "CLKCB", "CLOCB",
  # Natural gas
  "NGTCB", "NGEIB", "NGICB", "NGRCB", "NGCCB",
  # Petroleum & sub-fuels
  "PATCB", "PAEIB", "PAICB", "PAACB", "PARCB", "PACCB",
  "RFEIB", "DFEIB", "MGACB", "DFACB", "JFACB",
  "HLTCB", "HLICB", "HLRCB", "HLACB", "PQTCB", "PQICB", "PQRCB",
  # Nuclear & Renewables
  "NUETB", "NUEGB", "HYTCB", "HYEGB", "WYTCB", "WYEGB", "SOTCB", "SOEGB", "SORCB",
  "RETCB", "BMTCB", "WDTCB", "WDRCB", "WDICB", "WDEIB", "WSTCB", "BFTCB", "EMACB", "BDACB",
  # Electricity sales, trade, losses
  "ESTCB", "ESICB", "ESRCB", "ESCCB", "ELISB", "LOTCB"
)
avail_seds_msns <- intersect(seds_msns, unique(seds_raw$MSN))

seds_disc <- seds_raw %>%
  filter(State %in% disc_states, MSN %in% avail_seds_msns) %>%
  select(State, MSN, `1970`:`2016`) %>%
  mutate(across(`1970`:`2016`, as.numeric)) %>%
  pivot_longer(`1970`:`2016`, names_to = "Year", values_to = "val") %>%
  mutate(Year = as.integer(Year)) %>%
  pivot_wider(names_from = MSN, values_from = val)

stopifnot(nrow(seds_disc) == 1880)

# ------------------------------------------------------------------------------
# 3. EIA State Energy Production (1970-2016, Billion Btu)
# ------------------------------------------------------------------------------
prod_path <- file.path(raw_dir, "outcome_data/EIA_StateEnergyProduction.xlsx")
prod_msns_tbl <- suppressMessages(read_excel(prod_path, sheet = "MSN Codes"))
cat("\nProduction MSNs:\n")
print(prod_msns_tbl, n = 40)

prod_raw <- suppressMessages(read_excel(prod_path, sheet = "Data"))
prod_msns <- intersect(c("CLPRB", "NGMPB", "PAPRB", "NUETB", "REPRB", "TEPRB", "WDPRB", "HYTCB"), unique(prod_raw$MSN))
prod_disc <- prod_raw %>%
  rename(State = StateCode) %>%
  filter(State %in% disc_states, MSN %in% prod_msns) %>%
  select(State, MSN, `1970`:`2016`) %>%
  mutate(across(`1970`:`2016`, as.numeric)) %>%
  pivot_longer(`1970`:`2016`, names_to = "Year", values_to = "val") %>%
  mutate(Year = as.integer(Year)) %>%
  pivot_wider(names_from = MSN, values_from = val, names_prefix = "PROD_")

# ------------------------------------------------------------------------------
# 4. Caughey & Warshaw (1970-2016)
# ------------------------------------------------------------------------------
cw_disc <- read_dta(file.path(raw_dir, "validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta")) %>%
  rename(State = abb, Year = year) %>%
  filter(State %in% disc_states, Year >= 1970, Year <= 2016) %>%
  mutate(across(where(is.numeric), as.numeric))

stopifnot(nrow(cw_disc) == 1880)

# ------------------------------------------------------------------------------
# 5. Prices & Weather (raw_prices.csv, 1970-2016)
# ------------------------------------------------------------------------------
pr_raw <- read.csv(file.path(extra_dir, "raw_prices.csv"), stringsAsFactors = FALSE)
pr_msns <- c("ESRCD", "ESCCD", "ESICD", "ESTCD", "NGEID", "NGICD", "CLEID", "PAEID", "RFEID", "MGACD", "TETCD", "ZWCDP", "ZWHDP")
pr_avail <- intersect(pr_msns, unique(pr_raw$MSN))
pr_disc <- pr_raw %>%
  filter(State %in% disc_states, MSN %in% pr_avail) %>%
  select(State, MSN, paste0("X", 1970:2016)) %>%
  mutate(across(starts_with("X"), ~suppressWarnings(as.numeric(.)))) %>%
  pivot_longer(starts_with("X"), names_to = "Year", values_to = "val") %>%
  mutate(Year = as.integer(sub("^X", "", Year))) %>%
  pivot_wider(names_from = MSN, values_from = val, names_prefix = "PR_")

# ------------------------------------------------------------------------------
# 6. EIA Annual Generation (1990-2016) - Inspect all producer types & fuels!
# ------------------------------------------------------------------------------
gen_raw <- read_csv(file.path(raw_dir, "outcome_data/EIA_annual_generation_state.csv"), show_col_types = FALSE) %>%
  select(1:5)
names(gen_raw) <- c("Year", "State", "ProducerType", "EnergySource", "Gen_MWh")
gen_disc <- gen_raw %>%
  filter(State %in% disc_states, Year >= 1990, Year <= 2016) %>%
  mutate(Year = as.integer(Year), Gen_MWh = as.numeric(Gen_MWh))

cat("\nEIA Generation Producer Types (Discovery 1990-2016):\n")
print(gen_disc %>% count(ProducerType))
cat("\nEIA Generation Energy Sources (Discovery 1990-2016):\n")
print(gen_disc %>% count(EnergySource))

# Aggregate key generation series (1990-2016)
gen_tot <- gen_disc %>%
  filter(ProducerType == "Total Electric Power Industry", EnergySource == "Total") %>%
  select(State, Year, Gen_Total_MWh = Gen_MWh)

gen_by_prod <- gen_disc %>%
  filter(EnergySource == "Total") %>%
  mutate(prod_clean = case_when(
    ProducerType == "Combined Heat and Power, Industrial Power" ~ "Gen_CHP_Ind_MWh",
    ProducerType == "Combined Heat and Power, Commercial Power" ~ "Gen_CHP_Com_MWh",
    ProducerType == "Combined Heat and Power, Electric Power" ~ "Gen_CHP_Elec_MWh",
    ProducerType == "Electric Generators, Electric Utilities" ~ "Gen_Util_MWh",
    ProducerType == "Electric Generators, Independent Power Producers" ~ "Gen_IPP_MWh",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(prod_clean)) %>%
  select(State, Year, prod_clean, Gen_MWh) %>%
  pivot_wider(names_from = prod_clean, values_from = Gen_MWh, values_fill = 0)

gen_chp_ind_fuels <- gen_disc %>%
  filter(ProducerType == "Combined Heat and Power, Industrial Power", EnergySource != "Total") %>%
  mutate(fuel_clean = case_when(
    EnergySource == "Natural Gas" ~ "CHP_Ind_Gas_MWh",
    EnergySource == "Coal" ~ "CHP_Ind_Coal_MWh",
    EnergySource == "Wood and Wood Derived Fuels" ~ "CHP_Ind_Wood_MWh",
    EnergySource == "Petroleum" ~ "CHP_Ind_Oil_MWh",
    EnergySource == "Other Gases" ~ "CHP_Ind_OtherGas_MWh",
    TRUE ~ "CHP_Ind_Other_MWh"
  )) %>%
  group_by(State, Year, fuel_clean) %>%
  summarise(Gen_MWh = sum(Gen_MWh, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = fuel_clean, values_from = Gen_MWh, values_fill = 0)

gen_chp_com_fuels <- gen_disc %>%
  filter(ProducerType == "Combined Heat and Power, Commercial Power", EnergySource != "Total") %>%
  mutate(fuel_clean = case_when(
    EnergySource == "Natural Gas" ~ "CHP_Com_Gas_MWh",
    EnergySource == "Coal" ~ "CHP_Com_Coal_MWh",
    EnergySource == "Petroleum" ~ "CHP_Com_Oil_MWh",
    TRUE ~ "CHP_Com_Other_MWh"
  )) %>%
  group_by(State, Year, fuel_clean) %>%
  summarise(Gen_MWh = sum(Gen_MWh, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = fuel_clean, values_from = Gen_MWh, values_fill = 0)

gen_panel <- expand_grid(State = disc_states, Year = 1990:2016) %>%
  left_join(gen_tot, by = c("State", "Year")) %>%
  left_join(gen_by_prod, by = c("State", "Year")) %>%
  left_join(gen_chp_ind_fuels, by = c("State", "Year")) %>%
  left_join(gen_chp_com_fuels, by = c("State", "Year")) %>%
  mutate(across(starts_with("Gen_CHP_") | starts_with("CHP_"), ~replace_na(., 0))) %>%
  mutate(
    CHP_Ind_Share = ifelse(Gen_Total_MWh > 0, Gen_CHP_Ind_MWh / Gen_Total_MWh, NA_real_),
    CHP_Com_Share = ifelse(Gen_Total_MWh > 0, Gen_CHP_Com_MWh / Gen_Total_MWh, NA_real_),
    CHP_EndUse_Share = ifelse(Gen_Total_MWh > 0, (Gen_CHP_Ind_MWh + Gen_CHP_Com_MWh) / Gen_Total_MWh, NA_real_)
  )

# ------------------------------------------------------------------------------
# 7. EIA Emissions 1990-2016 (CO2, SO2, NOx - Acid Rain Title IV!)
# ------------------------------------------------------------------------------
em_raw <- read_csv(file.path(raw_dir, "outcome_data/EIA_emission_annual_1990-2020.csv"), show_col_types = FALSE)
names(em_raw) <- c("Year", "State", "ProducerType", "EnergySource", "CO2_mt", "SO2_mt", "NOx_mt")
em_disc <- em_raw %>%
  filter(State %in% disc_states, Year >= 1990, Year <= 2016) %>%
  mutate(Year = as.integer(Year),
         CO2_mt = as.numeric(CO2_mt), SO2_mt = as.numeric(SO2_mt), NOx_mt = as.numeric(NOx_mt))

cat("\nEIA Emissions Producer Types (Discovery 1990-2016):\n")
print(em_disc %>% count(ProducerType))
cat("\nEIA Emissions Energy Sources (Discovery 1990-2016):\n")
print(em_disc %>% count(EnergySource))

em_tot <- em_disc %>%
  filter(ProducerType == "Total Electric Power Industry", EnergySource == "All Sources") %>%
  select(State, Year, Elec_CO2_mt_90 = CO2_mt, Elec_SO2_mt_90 = SO2_mt, Elec_NOx_mt_90 = NOx_mt)

em_coal <- em_disc %>%
  filter(ProducerType == "Total Electric Power Industry", EnergySource == "Coal") %>%
  select(State, Year, Coal_CO2_mt_90 = CO2_mt, Coal_SO2_mt_90 = SO2_mt, Coal_NOx_mt_90 = NOx_mt)

em_chp_ind <- em_disc %>%
  filter(ProducerType == "Industrial Cogen", EnergySource == "All Sources") %>%
  select(State, Year, CHP_Ind_CO2_mt = CO2_mt, CHP_Ind_SO2_mt = SO2_mt, CHP_Ind_NOx_mt = NOx_mt)

# ------------------------------------------------------------------------------
# 8. Population 1990-2016 (stitch 90-99, 2000-2010, 2010-2022)
# ------------------------------------------------------------------------------
pop90 <- read_csv(file.path(raw_dir, "population/state_population_estimates_9099.csv"), show_col_types = FALSE) %>%
  rename(StateName = state) %>%
  inner_join(state_map, by = "StateName") %>%
  filter(State %in% disc_states) %>%
  select(State, `1990`:`1999`) %>%
  pivot_longer(`1990`:`1999`, names_to = "Year", values_to = "Pop") %>%
  mutate(Year = as.integer(Year), Pop = as.numeric(Pop))

mp_v2 <- readRDS(file.path(repo_root, "awh/data_cache/master_panel_v2.rds")) %>%
  filter(State %in% disc_states, Year <= 2016)

pop_98_16 <- mp_v2 %>% select(State, Year, Pop_Thousands) %>%
  mutate(Pop_mp = Pop_Thousands * 1000)

# Check overlap 1998-1999 between pop90 and pop_98_16 to verify units
pop_chk <- pop90 %>% inner_join(pop_98_16, by = c("State", "Year"))
cat("\nPop90 vs master_panel ratio (1998-1999) median:", median(pop_chk$Pop / pop_chk$Pop_mp, na.rm = TRUE), "\n")

pop_90_16 <- bind_rows(
  pop90 %>% filter(Year <= 1997) %>% mutate(Pop_Thousands = Pop / 1000) %>% select(State, Year, Pop_Thousands),
  mp_v2 %>% select(State, Year, Pop_Thousands)
)

# ------------------------------------------------------------------------------
# 9. Check policies_updated.csv year range!
# ------------------------------------------------------------------------------
pol_upd <- read_csv(file.path(raw_dir, "policies_updated.csv"), show_col_types = FALSE)
cat("\npolicies_updated.csv cols (first 12):", paste(head(names(pol_upd), 12), collapse = ", "), "\n")
if ("year" %in% names(pol_upd)) {
  cat("policies_updated years:", min(pol_upd$year, na.rm = TRUE), "-", max(pol_upd$year, na.rm = TRUE), "\n")
} else if ("Year" %in% names(pol_upd)) {
  cat("policies_updated years:", min(pol_upd$Year, na.rm = TRUE), "-", max(pol_upd$Year, na.rm = TRUE), "\n")
}

# ------------------------------------------------------------------------------
# 10. Assemble Master 1970-2016 Discovery Panel
# ------------------------------------------------------------------------------
panel_70_16 <- co2_disc %>%
  left_join(disc_meta, by = "State") %>%
  left_join(seds_disc, by = c("State", "Year")) %>%
  left_join(prod_disc, by = c("State", "Year")) %>%
  left_join(cw_disc, by = c("State", "Year")) %>%
  left_join(pr_disc, by = c("State", "Year")) %>%
  left_join(gen_panel, by = c("State", "Year")) %>%
  left_join(em_tot, by = c("State", "Year")) %>%
  left_join(em_coal, by = c("State", "Year")) %>%
  left_join(em_chp_ind, by = c("State", "Year")) %>%
  left_join(pop_90_16, by = c("State", "Year")) %>%
  left_join(
    mp_v2 %>% select(any_of(c("State", "Year", "climate_irt", "climate_irt_se", "RPS_binding", "EERS_target",
                     "Pol_MandateCount", "Pol_IncentiveEffCount", "Pol_CleanBinaryCount_Balanced",
                     "UtilityDereg", "EverDeregulated", "w4_environment_state_rps_21",
                     "x_eers", "climate_action_plan_21", "environment_ghg_cap_21",
                     "environment_ca_car_emissions_standards_21",
                     "Ideology", "TW_MRP_Ideology", "ElecPrice_cents_kWh"))),
    by = c("State", "Year")
  ) %>%
  mutate(
    # Core carbon & energy metrics (1970-2016)
    log_CO2 = log(CO2_MMT),
    CarbonIntensity = CO2_MMT / (TETCB / 1000),  # MMT CO2 per Trillion Btu
    log_CarbonIntensity = log(CarbonIntensity),
    # Total energy shares
    Coal_Share_Tot = CLTCB / TETCB,
    Oil_Share_Tot  = PATCB / TETCB,
    Gas_Share_Tot  = NGTCB / TETCB,
    Nuc_Share_Tot  = replace_na(NUETB, 0) / TETCB,
    Hydro_Share_Tot = replace_na(HYTCB, 0) / TETCB,
    Ren_Share_Tot  = replace_na(RETCB, 0) / TETCB,
    Wood_Share_Tot = replace_na(WDTCB, 0) / TETCB,
    # Electric power sector shares (using TEEIB)
    Coal_Share_Elec = ifelse(TEEIB > 0, replace_na(CLEIB, 0) / TEEIB, NA_real_),
    Oil_Share_Elec  = ifelse(TEEIB > 0, replace_na(PAEIB, 0) / TEEIB, NA_real_),
    Gas_Share_Elec  = ifelse(TEEIB > 0, replace_na(NGEIB, 0) / TEEIB, NA_real_),
    Nuc_Share_Elec  = ifelse(TEEIB > 0, replace_na(NUEGB, 0) / TEEIB, NA_real_),
    Hydro_Share_Elec = ifelse(TEEIB > 0, replace_na(HYEGB, 0) / TEEIB, NA_real_),
    # Untouched SEDS sectors
    IndCoal_Share_Ind = ifelse(TEICB > 0, replace_na(CLICB, 0) / TEICB, NA_real_),
    Jet_Share_Trans   = ifelse(TEACB > 0, replace_na(JFACB, 0) / TEACB, NA_real_),
    WoodRes_Share_Res = ifelse(TERCB > 0, replace_na(WDRCB, 0) / TERCB, NA_real_),
    WoodInd_Share_Ind = ifelse(TEICB > 0, replace_na(WDICB, 0) / TEICB, NA_real_),
    NetElecImport_Share = ifelse(TEEIB > 0, ELISB / (TEEIB + pmax(ELISB, 0)), NA_real_),
    Loss_Share_Elec   = ifelse(TEEIB > 0, LOTCB / TEEIB, NA_real_),
    # Fossil production intensity
    CoalProd_Share_Cons = ifelse(TETCB > 0, replace_na(PROD_CLPRB, 0) / TETCB, NA_real_),
    FossilProd_Share_Cons = ifelse(TETCB > 0, (replace_na(PROD_CLPRB, 0) + replace_na(PROD_NGMPB, 0) + replace_na(PROD_PAPRB, 0)) / TETCB, NA_real_),
    # Acid Rain (1990-2016) SO2 & NOx intensities per MMT CO2 or per MWh
    SO2_per_MWh = ifelse(!is.na(Gen_Total_MWh) & Gen_Total_MWh > 0, Elec_SO2_mt_90 / (Gen_Total_MWh / 1000), NA_real_), # mt per GWh
    NOx_per_MWh = ifelse(!is.na(Gen_Total_MWh) & Gen_Total_MWh > 0, Elec_NOx_mt_90 / (Gen_Total_MWh / 1000), NA_real_),
    CO2_per_MWh = ifelse(!is.na(Gen_Total_MWh) & Gen_Total_MWh > 0, Elec_CO2_mt_90 / (Gen_Total_MWh / 1000), NA_real_),
    SO2_per_CoalBTU = ifelse(!is.na(CLEIB) & CLEIB > 0, Coal_SO2_mt_90 / CLEIB, NA_real_), # mt SO2 per BBtu coal
    NOx_per_CoalBTU = ifelse(!is.na(CLEIB) & CLEIB > 0, Coal_NOx_mt_90 / CLEIB, NA_real_),
    log_SO2 = ifelse(!is.na(Elec_SO2_mt_90) & Elec_SO2_mt_90 > 0, log(Elec_SO2_mt_90), NA_real_),
    log_NOx = ifelse(!is.na(Elec_NOx_mt_90) & Elec_NOx_mt_90 > 0, log(Elec_NOx_mt_90), NA_real_),
    log_Elec_CO2 = ifelse(!is.na(Elec_CO2_mt_90) & Elec_CO2_mt_90 > 0, log(Elec_CO2_mt_90), NA_real_),
    CO2_pc_90 = ifelse(!is.na(Pop_Thousands) & Pop_Thousands > 0, CO2_MMT * 1000 / Pop_Thousands, NA_real_)
  ) %>%
  arrange(State, Year)

stopifnot(nrow(panel_70_16) == 1880)
stopifnot(all(panel_70_16$State %in% disc_states))
stopifnot(max(panel_70_16$Year) == 2016)

saveRDS(panel_70_16, file.path(out_dir, "hunt12_panel_1970_2016_disc.rds"))
cat("\nSaved hunt12_panel_1970_2016_disc.rds with", nrow(panel_70_16), "rows and", ncol(panel_70_16), "cols.\n")

# ------------------------------------------------------------------------------
# 11. Comprehensive Raw Descriptives (Full 1970-2016 + Benchmark Years)
# ------------------------------------------------------------------------------
desc_vars <- c(
  "CO2_MMT", "CarbonIntensity", "TETCB", "TEEIB",
  "Coal_Share_Tot", "Oil_Share_Tot", "Gas_Share_Tot", "Nuc_Share_Tot", "Hydro_Share_Tot", "Ren_Share_Tot",
  "Coal_Share_Elec", "Oil_Share_Elec", "Gas_Share_Elec", "Nuc_Share_Elec", "Hydro_Share_Elec",
  "IndCoal_Share_Ind", "Jet_Share_Trans", "WoodRes_Share_Res", "WoodInd_Share_Ind", "NetElecImport_Share",
  "policy_updated", "policy_updated_economic", "policy_updated_social",
  "mass_cult_con_est", "mass_econ_con_est",
  "PR_ESTCD", "PR_ESICD", "PR_ESRCD", "PR_CLEID", "PR_NGEID",
  "CHP_Ind_Share", "CHP_Com_Share", "CHP_EndUse_Share",
  "Elec_SO2_mt_90", "Elec_NOx_mt_90", "Elec_CO2_mt_90", "SO2_per_CoalBTU", "NOx_per_CoalBTU",
  "climate_irt", "RPS_binding", "Pol_MandateCount"
)

desc_tbl <- map_dfr(desc_vars, function(v) {
  x <- panel_70_16[[v]]
  ok <- !is.na(x)
  yrs <- panel_70_16$Year[ok]
  tibble(
    variable = v,
    n_obs = sum(ok),
    n_na = sum(!ok),
    min_year = if (sum(ok) > 0) min(yrs) else NA_integer_,
    max_year = if (sum(ok) > 0) max(yrs) else NA_integer_,
    mean = mean(x, na.rm = TRUE),
    sd = sd(x, na.rm = TRUE),
    min = min(x, na.rm = TRUE),
    p10 = quantile(x, 0.10, na.rm = TRUE),
    p50 = quantile(x, 0.50, na.rm = TRUE),
    p90 = quantile(x, 0.90, na.rm = TRUE),
    max = max(x, na.rm = TRUE)
  )
})

write_csv(desc_tbl, file.path(out_dir, "hunt12_raw_descriptives.csv"))
cat("\n=== Raw Descriptives Summary ===\n")
print(desc_tbl %>% mutate(across(where(is.double), ~round(., 4))), n = 50)

# Benchmark year snapshot (1970, 1980, 1990, 2000, 2010, 2016)
snap <- panel_70_16 %>%
  filter(Year %in% c(1970, 1980, 1990, 2000, 2010, 2016)) %>%
  group_by(Year) %>%
  summarise(
    mean_CO2 = mean(CO2_MMT, na.rm = TRUE),
    mean_CI = mean(CarbonIntensity, na.rm = TRUE),
    mean_CoalElec = mean(Coal_Share_Elec, na.rm = TRUE),
    mean_OilElec = mean(Oil_Share_Elec, na.rm = TRUE),
    mean_GasElec = mean(Gas_Share_Elec, na.rm = TRUE),
    mean_NucElec = mean(Nuc_Share_Elec, na.rm = TRUE),
    mean_IndCoal = mean(IndCoal_Share_Ind, na.rm = TRUE),
    mean_CHPInd = mean(CHP_Ind_Share, na.rm = TRUE),
    mean_SO2_kmt = mean(Elec_SO2_mt_90 / 1000, na.rm = TRUE),
    mean_NOx_kmt = mean(Elec_NOx_mt_90 / 1000, na.rm = TRUE),
    mean_pol = mean(policy_updated, na.rm = TRUE),
    .groups = "drop"
  )
write_csv(snap, file.path(out_dir, "hunt12_decade_snapshots.csv"))
cat("\n=== Decade Snapshots (40 Discovery States) ===\n")
print(snap %>% mutate(across(where(is.double), ~round(., 4))))

# Check top 10 states in 1970 Oil_Share_Elec, Coal_Share_Elec, and 1990 SO2_per_CoalBTU, CHP_Ind_Share
cat("\nTop 10 Discovery States by 1970 Oil Share in Electricity:\n")
print(panel_70_16 %>% filter(Year == 1970) %>% arrange(desc(Oil_Share_Elec)) %>%
        select(State, CensusRegion, Oil_Share_Elec, Coal_Share_Elec, Gas_Share_Elec, Nuc_Share_Elec, policy_updated) %>% head(12))

cat("\nTop 10 Discovery States by 1985 Nuclear Share in Electricity (post-oil-shock buildout):\n")
print(panel_70_16 %>% filter(Year == 1985) %>% arrange(desc(Nuc_Share_Elec)) %>%
        select(State, CensusRegion, Nuc_Share_Elec, Oil_Share_Elec, Coal_Share_Elec, policy_updated) %>% head(12))

cat("\nTop 10 Discovery States by 1990 Electric SO2 (mt) & SO2/CoalBTU:\n")
print(panel_70_16 %>% filter(Year == 1990) %>% arrange(desc(Elec_SO2_mt_90)) %>%
        select(State, CensusRegion, Elec_SO2_mt_90, SO2_per_CoalBTU, Coal_Share_Elec, policy_updated) %>% head(12))

cat("\nTop 10 Discovery States by 1998 CHP Industrial Share:\n")
print(panel_70_16 %>% filter(Year == 1998) %>% arrange(desc(CHP_Ind_Share)) %>%
        select(State, CensusRegion, CHP_Ind_Share, Gen_CHP_Ind_MWh, CHP_Ind_Gas_MWh, CHP_Ind_Coal_MWh, CHP_Ind_Wood_MWh, PR_ESICD) %>% head(12))
