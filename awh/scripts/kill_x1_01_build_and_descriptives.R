#!/usr/bin/env Rscript
# Kill-Tester X1 - Step 1: Build Full 50-State 1970-2020 Panel & Audit Raw Descriptives
# Unlocks: Discovery (40st 1970-2016), Holdout A (10 unseen states: AZ, DE, HI, MS, NH, NY, OH, OR, SC, WI),
#          Holdout B (2017-2020), Full 50 (1970-2020), Contiguous 48, and 107 Contiguous Border Pairs.

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
  library(readxl)
})

options(scipen = 999, width = 160)

work_root <- getwd()
data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
raw_dir   <- file.path(data_root, "repo_data/replication")
extra_dir <- file.path(data_root, "repo_data/extra_history")
out_dir   <- file.path(work_root, "awh/outputs")
cache_dir <- file.path(work_root, "awh/data_cache")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)

holdout <- read_csv(file.path(work_root, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
stopifnot(nrow(holdout) == 50)
all_states  <- sort(holdout$State)
disc_states <- sort(holdout$State[!holdout$holdout_state])
hold_states <- sort(holdout$State[holdout$holdout_state])
stopifnot(length(disc_states) == 40, length(hold_states) == 10)
cat("Holdout A 10 states:", paste(hold_states, collapse = ", "), "\n")

state_map <- tibble(StateName = state.name, State = state.abb)

# ------------------------------------------------------------------------------
# 1. EIA_energy.csv (State energy-related CO2, 1970-2020, MMT CO2)
# ------------------------------------------------------------------------------
co2_raw <- read_csv(file.path(raw_dir, "outcome_data/EIA_energy.csv"), show_col_types = FALSE)
co2_all <- co2_raw %>%
  rename(StateName = State) %>%
  inner_join(state_map, by = "StateName") %>%
  select(State, `1970`:`2020`) %>%
  mutate(across(`1970`:`2020`, as.numeric)) %>%
  pivot_longer(`1970`:`2020`, names_to = "Year", values_to = "CO2_MMT") %>%
  mutate(Year = as.integer(Year))

stopifnot(nrow(co2_all) == 50 * 51)
cat("CO2_MMT NAs:", sum(is.na(co2_all$CO2_MMT)), "Range:", min(co2_all$CO2_MMT), "-", max(co2_all$CO2_MMT), "\n")

# ------------------------------------------------------------------------------
# 2. SEDS Consumption (1970-2020, Billion Btu)
# ------------------------------------------------------------------------------
seds_raw <- read_csv(file.path(raw_dir, "outcome_data/EIA_annual_totalconsumption_state.csv"), show_col_types = FALSE)
seds_msns <- c(
  "TETCB", "TEEIB", "TEICB", "TERCB", "TECCB", "TEACB",
  "CLTCB", "CLEIB", "CLICB", "CLCCB", "CLRCB", "CLKCB", "CLOCB",
  "NGTCB", "NGEIB", "NGICB", "NGRCB", "NGCCB",
  "PATCB", "PAEIB", "PAICB", "PAACB", "PARCB", "PACCB",
  "RFEIB", "DFEIB", "MGACB", "DFACB", "JFACB",
  "NUETB", "NUEGB", "HYTCB", "HYEGB", "WYTCB", "WYEGB", "SOTCB", "SOEGB", "SORCB",
  "RETCB", "BMTCB", "WDTCB", "WDRCB", "WDICB", "WDEIB", "WSTCB", "BFTCB",
  "ESTCB", "ESICB", "ESRCB", "ESCCB", "ELISB", "LOTCB"
)
avail_seds_msns <- intersect(seds_msns, unique(seds_raw$MSN))
yrs_seds <- intersect(as.character(1970:2020), names(seds_raw))
stopifnot(length(yrs_seds) == 51)

seds_all <- seds_raw %>%
  filter(State %in% all_states, MSN %in% avail_seds_msns) %>%
  select(State, MSN, all_of(yrs_seds)) %>%
  mutate(across(all_of(yrs_seds), as.numeric)) %>%
  pivot_longer(all_of(yrs_seds), names_to = "Year", values_to = "val") %>%
  mutate(Year = as.integer(Year)) %>%
  pivot_wider(names_from = MSN, values_from = val)

stopifnot(nrow(seds_all) == 50 * 51)

# ------------------------------------------------------------------------------
# 3. EIA State Energy Production (1970-2020, Billion Btu)
# ------------------------------------------------------------------------------
prod_path <- file.path(raw_dir, "outcome_data/EIA_StateEnergyProduction.xlsx")
prod_raw <- suppressMessages(read_excel(prod_path, sheet = "Data"))
prod_msns <- intersect(c("CLPRB", "NGMPB", "PAPRB", "NUETB", "REPRB", "TEPRB", "WDPRB", "HYTCB"), unique(prod_raw$MSN))
yrs_prod <- intersect(as.character(1970:2020), names(prod_raw))
cat("Production years available:", min(as.integer(yrs_prod)), "-", max(as.integer(yrs_prod)), "\n")

prod_all <- prod_raw %>%
  rename(State = StateCode) %>%
  filter(State %in% all_states, MSN %in% prod_msns) %>%
  select(State, MSN, all_of(yrs_prod)) %>%
  mutate(across(all_of(yrs_prod), as.numeric)) %>%
  pivot_longer(all_of(yrs_prod), names_to = "Year", values_to = "val") %>%
  mutate(Year = as.integer(Year)) %>%
  pivot_wider(names_from = MSN, values_from = val, names_prefix = "PROD_")

# ------------------------------------------------------------------------------
# 4. Caughey & Warshaw (1970-2020)
# ------------------------------------------------------------------------------
cw_all <- read_dta(file.path(raw_dir, "validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta")) %>%
  rename(State = abb, Year = year) %>%
  filter(State %in% all_states, Year >= 1970, Year <= 2020) %>%
  mutate(across(where(is.numeric), as.numeric))

cat("CW rows:", nrow(cw_all),
    "| policy_updated NAs by year>2016:",
    paste(sapply(2017:2020, function(y) paste0(y, ":", sum(is.na(cw_all$policy_updated[cw_all$Year == y])))), collapse = " "),
    "| mass_cult_con_est NAs by year>2016:",
    paste(sapply(2017:2020, function(y) paste0(y, ":", sum(is.na(cw_all$mass_cult_con_est[cw_all$Year == y])))), collapse = " "), "\n")

# ------------------------------------------------------------------------------
# 5. Prices & Weather (raw_prices.csv, 1970-2020)
# ------------------------------------------------------------------------------
pr_raw <- read.csv(file.path(extra_dir, "raw_prices.csv"), stringsAsFactors = FALSE)
pr_msns <- c("ESRCD", "ESCCD", "ESICD", "ESTCD", "NGEID", "NGICD", "CLEID", "PAEID", "RFEID", "MGACD", "TETCD", "ZWCDP", "ZWHDP")
pr_avail <- intersect(pr_msns, unique(pr_raw$MSN))
pr_all <- pr_raw %>%
  filter(State %in% all_states, MSN %in% pr_avail) %>%
  select(State, MSN, paste0("X", 1970:2020)) %>%
  mutate(across(starts_with("X"), ~suppressWarnings(as.numeric(.)))) %>%
  pivot_longer(starts_with("X"), names_to = "Year", values_to = "val") %>%
  mutate(Year = as.integer(sub("^X", "", Year))) %>%
  pivot_wider(names_from = MSN, values_from = val, names_prefix = "PR_")

# ------------------------------------------------------------------------------
# 6. EIA Annual Generation (1990-2020)
# ------------------------------------------------------------------------------
gen_raw <- read_csv(file.path(raw_dir, "outcome_data/EIA_annual_generation_state.csv"), show_col_types = FALSE) %>%
  select(1:5)
names(gen_raw) <- c("Year", "State", "ProducerType", "EnergySource", "Gen_MWh")
gen_all <- gen_raw %>%
  filter(State %in% all_states, Year >= 1990, Year <= 2020) %>%
  mutate(Year = as.integer(Year), Gen_MWh = as.numeric(Gen_MWh))

gen_tot <- gen_all %>%
  filter(ProducerType == "Total Electric Power Industry", EnergySource == "Total") %>%
  select(State, Year, Gen_Total_MWh = Gen_MWh)

gen_coal_mwh <- gen_all %>%
  filter(ProducerType == "Total Electric Power Industry", EnergySource == "Coal") %>%
  select(State, Year, Gen_Coal_MWh = Gen_MWh)

# ------------------------------------------------------------------------------
# 7. EIA Emissions (1990-2020: CO2, SO2, NOx)
# ------------------------------------------------------------------------------
em_raw <- read_csv(file.path(raw_dir, "outcome_data/EIA_emission_annual_1990-2020.csv"), show_col_types = FALSE)
names(em_raw) <- c("Year", "State", "ProducerType", "EnergySource", "CO2_mt", "SO2_mt", "NOx_mt")
em_all <- em_raw %>%
  filter(State %in% all_states, Year >= 1990, Year <= 2020) %>%
  mutate(Year = as.integer(Year),
         CO2_mt = as.numeric(CO2_mt), SO2_mt = as.numeric(SO2_mt), NOx_mt = as.numeric(NOx_mt))

em_tot <- em_all %>%
  filter(ProducerType == "Total Electric Power Industry", EnergySource == "All Sources") %>%
  select(State, Year, Elec_CO2_mt_90 = CO2_mt, Elec_SO2_mt_90 = SO2_mt, Elec_NOx_mt_90 = NOx_mt)

em_coal <- em_all %>%
  filter(ProducerType == "Total Electric Power Industry", EnergySource == "Coal") %>%
  select(State, Year, Coal_CO2_mt_90 = CO2_mt, Coal_SO2_mt_90 = SO2_mt, Coal_NOx_mt_90 = NOx_mt)

# ------------------------------------------------------------------------------
# 8. Population (1990-2020) & Master Panel v2 (1998-2020 climate policies & deregulation)
# ------------------------------------------------------------------------------
pop90 <- read_csv(file.path(raw_dir, "population/state_population_estimates_9099.csv"), show_col_types = FALSE) %>%
  rename(StateName = state) %>%
  inner_join(state_map, by = "StateName") %>%
  select(State, `1990`:`1999`) %>%
  pivot_longer(`1990`:`1999`, names_to = "Year", values_to = "Pop") %>%
  mutate(Year = as.integer(Year), Pop = as.numeric(Pop))

mp_v2 <- readRDS(file.path(data_root, "master_panel_v2.rds"))

pop_90_20 <- bind_rows(
  pop90 %>% filter(Year <= 1997) %>% mutate(Pop_Thousands = Pop / 1000) %>% select(State, Year, Pop_Thousands),
  mp_v2 %>% select(State, Year, Pop_Thousands)
)

# ------------------------------------------------------------------------------
# 9. Assemble Master 50-State 1970-2020 Panel
# ------------------------------------------------------------------------------
panel <- co2_all %>%
  left_join(holdout, by = "State") %>%
  left_join(seds_all, by = c("State", "Year")) %>%
  left_join(prod_all, by = c("State", "Year")) %>%
  left_join(cw_all, by = c("State", "Year")) %>%
  left_join(pr_all, by = c("State", "Year")) %>%
  left_join(gen_tot, by = c("State", "Year")) %>%
  left_join(gen_coal_mwh, by = c("State", "Year")) %>%
  left_join(em_tot, by = c("State", "Year")) %>%
  left_join(em_coal, by = c("State", "Year")) %>%
  left_join(pop_90_20, by = c("State", "Year")) %>%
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
    contiguous_48 = !(State %in% c("AK", "HI")),
    sample_group = case_when(
      !holdout_state & Year <= 2016 ~ "Discovery_40_70_16",
      !holdout_state & Year >  2016 ~ "Discovery_40_HoldoutB_17_20",
      holdout_state  & Year <= 2016 ~ "HoldoutA_10_70_16",
      holdout_state  & Year >  2016 ~ "HoldoutA_10_HoldoutB_17_20"
    ),
    # Gross primary energy: subtract net interstate electricity inflows (ELISB < 0 for exporters)
    TETCB_Gross = TETCB - ELISB,
    CarbonIntensity_Net   = CO2_MMT / (TETCB / 1000),
    CarbonIntensity_Gross = CO2_MMT / (TETCB_Gross / 1000),
    log_CO2      = log(CO2_MMT),
    log_CI_Gross = log(CarbonIntensity_Gross),
    # Gross primary shares
    Coal_Share_Gross  = CLTCB / TETCB_Gross,
    Oil_Share_Gross   = PATCB / TETCB_Gross,
    Gas_Share_Gross   = NGTCB / TETCB_Gross,
    Nuc_Share_Gross   = replace_na(NUETB, 0) / TETCB_Gross,
    Hydro_Share_Gross = replace_na(HYTCB, 0) / TETCB_Gross,
    Ren_Share_Gross   = replace_na(RETCB, 0) / TETCB_Gross,
    # Electric power sector shares (TEEIB)
    Coal_Share_Elec  = ifelse(TEEIB > 0, replace_na(CLEIB, 0) / TEEIB, NA_real_),
    Oil_Share_Elec   = ifelse(TEEIB > 0, replace_na(PAEIB, 0) / TEEIB, NA_real_),
    Gas_Share_Elec   = ifelse(TEEIB > 0, replace_na(NGEIB, 0) / TEEIB, NA_real_),
    Nuc_Share_Elec   = ifelse(TEEIB > 0, replace_na(NUEGB, 0) / TEEIB, NA_real_),
    Hydro_Share_Elec = ifelse(TEEIB > 0, replace_na(HYEGB, 0) / TEEIB, NA_real_),
    NetElecImport_Share = ifelse(TEEIB > 0, ELISB / (TEEIB + pmax(ELISB, 0)), NA_real_),
    CoalProd_Share_Cons = ifelse(TETCB > 0, replace_na(PROD_CLPRB, 0) / TETCB, NA_real_),
    FossilProd_Share_Cons = ifelse(TETCB > 0, (replace_na(PROD_CLPRB, 0) + replace_na(PROD_NGMPB, 0) + replace_na(PROD_PAPRB, 0)) / TETCB, NA_real_),
    # Prices
    log_PR_ESTCD = ifelse(!is.na(PR_ESTCD) & PR_ESTCD > 0, log(PR_ESTCD), NA_real_),
    log_PR_ESICD = ifelse(!is.na(PR_ESICD) & PR_ESICD > 0, log(PR_ESICD), NA_real_),
    # Acid Rain / Emissions (1990-2020)
    SO2_per_MWh     = ifelse(!is.na(Gen_Total_MWh) & Gen_Total_MWh > 0, Elec_SO2_mt_90 / (Gen_Total_MWh / 1000), NA_real_),
    NOx_per_MWh     = ifelse(!is.na(Gen_Total_MWh) & Gen_Total_MWh > 0, Elec_NOx_mt_90 / (Gen_Total_MWh / 1000), NA_real_),
    CO2_per_MWh     = ifelse(!is.na(Gen_Total_MWh) & Gen_Total_MWh > 0, Elec_CO2_mt_90 / (Gen_Total_MWh / 1000), NA_real_),
    SO2_per_CoalBTU = ifelse(!is.na(CLEIB) & CLEIB > 0, Coal_SO2_mt_90 / CLEIB, NA_real_),
    NOx_per_CoalBTU = ifelse(!is.na(CLEIB) & CLEIB > 0, Coal_NOx_mt_90 / CLEIB, NA_real_),
    SO2_per_CoalMWh = ifelse(!is.na(Gen_Coal_MWh) & Gen_Coal_MWh > 0, Coal_SO2_mt_90 / (Gen_Coal_MWh / 1000), NA_real_),
    log_SO2         = ifelse(!is.na(Elec_SO2_mt_90) & Elec_SO2_mt_90 > 0, log(Elec_SO2_mt_90), NA_real_),
    log_NOx         = ifelse(!is.na(Elec_NOx_mt_90) & Elec_NOx_mt_90 > 0, log(Elec_NOx_mt_90), NA_real_),
    log_Elec_CO2    = ifelse(!is.na(Elec_CO2_mt_90) & Elec_CO2_mt_90 > 0, log(Elec_CO2_mt_90), NA_real_),
    log_SO2_CoalBTU = ifelse(!is.na(SO2_per_CoalBTU) & SO2_per_CoalBTU > 0, log(SO2_per_CoalBTU), NA_real_),
    log_NOx_CoalBTU = ifelse(!is.na(NOx_per_CoalBTU) & NOx_per_CoalBTU > 0, log(NOx_per_CoalBTU), NA_real_),
    log_SO2_CoalMWh = ifelse(!is.na(SO2_per_CoalMWh) & SO2_per_CoalMWh > 0, log(SO2_per_CoalMWh), NA_real_),
    log_CO2_per_MWh = ifelse(!is.na(CO2_per_MWh) & CO2_per_MWh > 0, log(CO2_per_MWh), NA_real_),
    CO2_pc_90       = ifelse(!is.na(Pop_Thousands) & Pop_Thousands > 0, CO2_MMT * 1000 / Pop_Thousands, NA_real_),
    log_CO2_pc_90   = ifelse(!is.na(CO2_pc_90) & CO2_pc_90 > 0, log(CO2_pc_90), NA_real_)
  ) %>%
  arrange(State, Year)

stopifnot(nrow(panel) == 2550)
saveRDS(panel, file.path(cache_dir, "kill_x1_panel_50st_1970_2020.rds"))
cat("Saved full 50-state 1970-2020 panel:", nrow(panel), "rows x", ncol(panel), "cols.\n")

# ------------------------------------------------------------------------------
# 10. AUDIT 1: Raw Descriptives by Split (Discovery 40, Holdout A 10, Holdout A 9 excl HI, Holdout B 17-20, Full 50)
# ------------------------------------------------------------------------------
key_vars <- c(
  "CO2_MMT", "TETCB", "ELISB", "TETCB_Gross", "CarbonIntensity_Net", "CarbonIntensity_Gross",
  "Coal_Share_Elec", "Oil_Share_Elec", "Gas_Share_Elec", "Nuc_Share_Elec", "Hydro_Share_Elec",
  "PR_ESTCD", "log_PR_ESTCD", "policy_updated", "mass_cult_con_est", "mass_econ_con_est",
  "climate_irt", "RPS_binding", "Pol_MandateCount", "EverDeregulated",
  "Elec_SO2_mt_90", "Elec_NOx_mt_90", "Elec_CO2_mt_90", "SO2_per_CoalBTU", "NOx_per_CoalBTU", "CO2_per_MWh"
)

splits <- list(
  "1_Discovery_40_70_16" = panel %>% filter(!holdout_state, Year <= 2016),
  "2_HoldoutA_10_70_20"  = panel %>% filter(holdout_state),
  "3_HoldoutA_9_noHI"    = panel %>% filter(holdout_state, State != "HI"),
  "4_HoldoutB_50_17_20"  = panel %>% filter(Year >= 2017),
  "5_Full50_70_20"       = panel,
  "6_Contig48_70_20"     = panel %>% filter(contiguous_48)
)

desc_all <- map_dfr(names(splits), function(sp) {
  df <- splits[[sp]]
  map_dfr(key_vars, function(v) {
    x <- df[[v]]
    ok <- !is.na(x)
    tibble(
      split = sp, variable = v,
      n_obs = sum(ok), n_na = sum(!ok),
      min_yr = if (sum(ok) > 0) min(df$Year[ok]) else NA_integer_,
      max_yr = if (sum(ok) > 0) max(df$Year[ok]) else NA_integer_,
      mean = mean(x, na.rm = TRUE), sd = sd(x, na.rm = TRUE),
      min = min(x, na.rm = TRUE),
      p10 = quantile(x, 0.10, na.rm = TRUE),
      p50 = quantile(x, 0.50, na.rm = TRUE),
      p90 = quantile(x, 0.90, na.rm = TRUE),
      max = max(x, na.rm = TRUE)
    )
  })
})
write_csv(desc_all, file.path(out_dir, "kill_x1_01_raw_descriptives.csv"))

cat("\n=== Full 50 (1970-2020) Raw Descriptives ===\n")
print(desc_all %>% filter(split == "5_Full50_70_20") %>% select(-split) %>% mutate(across(where(is.double), ~round(., 3))), n = 30)

# ------------------------------------------------------------------------------
# 11. AUDIT 2: TETCB_Gross, CarbonIntensity_Gross, & SO2_per_CoalBTU Outlier Forensics
# ------------------------------------------------------------------------------
cat("\n=== AUDIT: TETCB_Gross = TETCB - ELISB & CarbonIntensity_Gross Anomalies ===\n")
cat("Any TETCB_Gross <= 0:", sum(panel$TETCB_Gross <= 0, na.rm = TRUE), "\n")
cat("CarbonIntensity_Net vs CarbonIntensity_Gross extremes:\n")
ci_ext <- bind_rows(
  panel %>% arrange(desc(CarbonIntensity_Net)) %>% head(8) %>% mutate(flag = "Top8_CI_Net"),
  panel %>% arrange(desc(CarbonIntensity_Gross)) %>% head(8) %>% mutate(flag = "Top8_CI_Gross"),
  panel %>% arrange(CarbonIntensity_Gross) %>% head(8) %>% mutate(flag = "Bot8_CI_Gross"),
  panel %>% filter(Year == 1990, !is.na(SO2_per_CoalBTU)) %>% arrange(desc(SO2_per_CoalBTU)) %>% head(12) %>% mutate(flag = "Top12_SO2_CoalBTU_1990"),
  panel %>% filter(Year == 1970) %>% arrange(desc(Oil_Share_Elec)) %>% head(12) %>% mutate(flag = "Top12_Oil_Elec_1970")
) %>%
  select(flag, State, holdout_state, CensusRegion, Year, TETCB, ELISB, TETCB_Gross,
         CarbonIntensity_Net, CarbonIntensity_Gross, Oil_Share_Elec, Coal_Share_Elec,
         CLEIB, Coal_SO2_mt_90, SO2_per_CoalBTU, SO2_per_CoalMWh)
write_csv(ci_ext, file.path(out_dir, "kill_x1_01_outlier_forensics.csv"))

print(ci_ext %>% filter(flag %in% c("Top8_CI_Net", "Top8_CI_Gross")) %>%
        select(flag, State, holdout_state, Year, TETCB, ELISB, TETCB_Gross, CarbonIntensity_Net, CarbonIntensity_Gross) %>%
        mutate(across(where(is.double), ~round(., 3))), n = 20)

cat("\n=== AUDIT: Top 12 SO2_per_CoalBTU in 1990 (All 50 States - check AK, HI, OH, DE!) ===\n")
print(ci_ext %>% filter(flag == "Top12_SO2_CoalBTU_1990") %>%
        select(State, holdout_state, CensusRegion, Coal_Share_Elec, CLEIB, Coal_SO2_mt_90, SO2_per_CoalBTU, SO2_per_CoalMWh) %>%
        mutate(across(where(is.double), ~round(., 3))), n = 15)

cat("\n=== AUDIT: Top 12 Oil_Share_Elec in 1970 (All 50 States - check HI, DE, NY, NH!) ===\n")
print(ci_ext %>% filter(flag == "Top12_Oil_Elec_1970") %>%
        select(State, holdout_state, CensusRegion, Oil_Share_Elec, Coal_Share_Elec, CarbonIntensity_Gross) %>%
        mutate(across(where(is.double), ~round(., 3))), n = 15)

# ------------------------------------------------------------------------------
# 12. AUDIT 3: Holdout A (10 Unseen States) Detailed Profiles (1970, 1990, 2000, 2015, 2019, 2020)
# ------------------------------------------------------------------------------
ha_prof <- panel %>%
  filter(holdout_state, Year %in% c(1970, 1990, 2000, 2015, 2019, 2020)) %>%
  select(State, CensusRegion, Year,
         Oil_Share_Elec, Coal_Share_Elec, Nuc_Share_Elec, Gas_Share_Elec,
         CarbonIntensity_Gross, PR_ESTCD, EverDeregulated,
         policy_updated, mass_cult_con_est, climate_irt, RPS_binding, Pol_MandateCount,
         Elec_SO2_mt_90, SO2_per_CoalBTU, Elec_CO2_mt_90)
write_csv(ha_prof, file.path(out_dir, "kill_x1_01_holdoutA_state_profiles.csv"))

cat("\n=== Holdout A 10 States Snapshot: 1970 vs 1990 vs 2019 ===\n")
print(ha_prof %>% filter(Year %in% c(1970, 1990, 2019)) %>%
        select(State, Year, Oil_Share_Elec, Coal_Share_Elec, Nuc_Share_Elec, CarbonIntensity_Gross, PR_ESTCD, EverDeregulated, climate_irt, SO2_per_CoalBTU) %>%
        mutate(across(where(is.double), ~round(., 3))), n = 35)

# Check which states have Coal_Share_Elec >= 0.05 in 1990 (Holdout A vs Discovery)
coal90_chk <- panel %>%
  filter(Year == 1990) %>%
  mutate(coal_ge5 = !is.na(Coal_Share_Elec) & Coal_Share_Elec >= 0.05) %>%
  select(State, holdout_state, CensusRegion, Coal_Share_Elec, coal_ge5, CLEIB, Coal_SO2_mt_90, SO2_per_CoalBTU, policy_updated) %>%
  arrange(holdout_state, desc(Coal_Share_Elec))
cat("\n=== 1990 Coal States in Holdout A (10 states) ===\n")
print(coal90_chk %>% filter(holdout_state) %>% mutate(across(where(is.double), ~round(., 3))), n = 15)
cat("Counts of Coal_Elec_90 >= 5%: Discovery=", sum(!coal90_chk$holdout_state & coal90_chk$coal_ge5),
    "(excl AK:", sum(!coal90_chk$holdout_state & coal90_chk$coal_ge5 & coal90_chk$State != "AK"), ")",
    "| Holdout A=", sum(coal90_chk$holdout_state & coal90_chk$coal_ge5),
    "| Full 50=", sum(coal90_chk$coal_ge5),
    "(excl AK:", sum(coal90_chk$coal_ge5 & coal90_chk$State != "AK"), ")\n")
