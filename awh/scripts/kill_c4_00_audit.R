#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr)
})

df <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel.rds") %>%
  arrange(State, Year)

cat("Dimensions:", nrow(df), "x", ncol(df), "\n")
cat("Years:", min(df$Year), "-", max(df$Year), "\n")
cat("Holdout states:", paste(sort(unique(df$State[df$holdout_state])), collapse = ", "), "\n\n")

# Missingness by Year for key variables
key_vars <- c("Ideology", "Polarization", "Reps", "Dems", "UnifiedRep", "UnifiedDem",
              "FlipToUnifiedRep", "FlipToUnifiedDem", "climate_irt", "RPS_binding",
              "EERS_target", "Pol_CleanBinaryCount_Balanced", "Pol_MandateCount",
              "Pol_IncentiveEffCount", "Elec_CO2_pc", "Elec_CarbonIntensity_t_per_MWh",
              "EmissionsPerCapita_tCO2", "Gen_WindSolar_Share", "Gen_Coal_Share", "Gen_Gas_Share",
              "w4_environment_state_rps_21", "ghg_standards_21", "w_ghg_targets_21",
              "fgd_21", "w_mgpo_21", "w_gg_rr_21")

miss_by_yr <- df %>%
  group_by(Year) %>%
  summarise(across(all_of(key_vars), ~sum(!is.na(.x))), .groups = "drop")

cat("=== NON-NA COUNTS BY YEAR (out of 50 states) ===\n")
print(as.data.frame(miss_by_yr %>% select(Year, Ideology, UnifiedRep, climate_irt, RPS_binding, EERS_target,
                                          Pol_MandateCount, Elec_CO2_pc, Elec_CarbonIntensity_t_per_MWh, w_gg_rr_21)),
      row.names = FALSE)

# Inspect Holdout A transitions (1998-2020)
cat("\n=== HOLDOUT A (10 UNSEEN STATES) TRANSITIONS 1998-2020 ===\n")
ha <- df %>% filter(holdout_state)
ha_flips <- ha %>%
  filter(FlipToUnifiedRep == 1 | FlipToUnifiedDem == 1) %>%
  select(State, Year, LegControl, FlipToUnifiedRep, FlipToUnifiedDem, Ideology, Polarization, climate_irt, RPS_binding, EERS_target)
print(as.data.frame(ha_flips), row.names = FALSE)

# Inspect Holdout A state summary
ha_summ <- ha %>%
  group_by(State) %>%
  summarise(
    ctrl98 = LegControl[Year == 1998][1],
    n_rep = sum(UnifiedRep == 1, na.rm = TRUE),
    n_dem = sum(UnifiedDem == 1, na.rm = TRUE),
    n_spl = sum(SplitLegislature == 1, na.rm = TRUE),
    first_rep = ifelse(any(FlipToUnifiedRep == 1, na.rm = TRUE), min(Year[FlipToUnifiedRep == 1], na.rm = TRUE), NA_integer_),
    first_dem = ifelse(any(FlipToUnifiedDem == 1, na.rm = TRUE), min(Year[FlipToUnifiedDem == 1], na.rm = TRUE), NA_integer_),
    rps_adopt = ifelse(any(RPS_binding > 0, na.rm = TRUE), min(Year[RPS_binding > 0], na.rm = TRUE), NA_integer_),
    rps_max   = max(RPS_binding, na.rm = TRUE),
    rps_2020  = RPS_binding[Year == 2020][1],
    .groups = "drop"
  )
cat("\n=== HOLDOUT A STATE SUMMARY (1998-2020) ===\n")
print(as.data.frame(ha_summ), row.names = FALSE)

# Inspect ALL RPS / EERS / climate_irt / Mandate DROPS across 50 states in 1998-2016 vs 2017-2020!
df_chg <- df %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    d_irt = climate_irt - lag(climate_irt, 1),
    d_rps = RPS_binding - lag(RPS_binding, 1),
    d_eers = EERS_target - lag(EERS_target, 1),
    d_mand = Pol_MandateCount - lag(Pol_MandateCount, 1),
    d_bin  = Pol_CleanBinaryCount_Balanced - lag(Pol_CleanBinaryCount_Balanced, 1)
  ) %>%
  ungroup()

cat("\n=== ALL RPS_binding DROPS (d_rps < -0.1) ACROSS ALL 50 STATES, 1998-2020 ===\n")
print(as.data.frame(df_chg %>% filter(d_rps < -0.1) %>%
  select(State, Year, holdout_state, LegControl, RPS_binding, d_rps, climate_irt, d_irt)), row.names = FALSE)

cat("\n=== ALL EERS_target DROPS (d_eers < -0.05) ACROSS ALL 50 STATES, 1998-2020 ===\n")
print(as.data.frame(df_chg %>% filter(d_eers < -0.05) %>%
  select(State, Year, holdout_state, LegControl, EERS_target, d_eers, climate_irt, d_irt)), row.names = FALSE)

cat("\n=== ALL LARGE climate_irt DROPS (d_irt < -0.10) ACROSS ALL 50 STATES, 1998-2020 ===\n")
print(as.data.frame(df_chg %>% filter(d_irt < -0.10) %>%
  select(State, Year, holdout_state, LegControl, climate_irt, d_irt, d_rps, d_eers, d_mand)), row.names = FALSE)

cat("\n=== ALL FLIPS IN 2017-2020 (HOLDOUT B WAVE) ===\n")
print(as.data.frame(df %>% filter(Year >= 2017, FlipToUnifiedRep == 1 | FlipToUnifiedDem == 1) %>%
  select(State, Year, holdout_state, LegControl, FlipToUnifiedRep, FlipToUnifiedDem, Ideology, Polarization, climate_irt, RPS_binding)), row.names = FALSE)

cat("\n=== ALL NON-2011 FLIPS TO UNIFIED REP (50 STATES, 1998-2020) ===\n")
print(as.data.frame(df %>% filter(FlipToUnifiedRep == 1) %>%
  select(State, Year, holdout_state, LegControl, Ideology, Polarization, climate_irt)), row.names = FALSE)
