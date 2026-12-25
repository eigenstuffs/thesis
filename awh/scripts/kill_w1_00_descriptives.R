#!/usr/bin/env Rscript
# ==============================================================================
# Hostile Reviewer 2 — Kill-Test Branch W1: STEP 0 Raw Data & Descriptives Audit
# Unlocks Full 50 States (1998-2020) & 107 Contiguous Border Pairs
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
})

options(scipen = 999, width = 160)

panel_path   <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds"
borders_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/state_borders.csv"
irt_disc_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication/policy_index_outputs/state_climate_policy_liberalism_discrimination.RDS"

df <- readRDS(panel_path)
borders <- read.csv(borders_path, stringsAsFactors = FALSE)

cat("=== PANEL DIMENSIONS ===\n")
cat(sprintf("Rows: %d | States: %d | Years: %d..%d\n", nrow(df), n_distinct(df$State), min(df$Year), max(df$Year)))

holdout_states <- c("AZ", "DE", "HI", "MS", "NH", "NY", "OH", "OR", "SC", "WI")
disc_states    <- setdiff(sort(unique(df$State)), holdout_states)
cat("Check holdout_state flag matches exact 10 states:",
    identical(sort(unique(df$State[df$holdout_state])), sort(holdout_states)), "\n")
cat("Discovery states:", length(disc_states), "| Holdout A states:", length(holdout_states), "\n")

# Border pairs breakdown
borders <- borders %>%
  mutate(
    both_disc = State1 %in% disc_states & State2 %in% disc_states,
    both_hold = State1 %in% holdout_states & State2 %in% holdout_states,
    any_hold  = State1 %in% holdout_states | State2 %in% holdout_states
  )
cat(sprintf("Border pairs: Total=%d | Discovery (both disc)=%d | Holdout-touching (any hold)=%d (of which both hold=%d)\n",
            nrow(borders), sum(borders$both_disc), sum(borders$any_hold), sum(borders$both_hold)))

# Check relevant columns and missingness by year
key_vars <- c(
  "GasTax", "Price_MotorGas", "MotorGas_pc_MMBtu", "Diesel_pc_MMBtu", "Trans_pc_MMBtu", "NonElec_CO2_pc",
  "Ethanol_Share_MotorFuel",
  "environment_ca_car_emissions_standards_21", "w_complete_streets_21", "climate_irt",
  "Price_Elec_Res", "Price_Elec_Ind", "Elec_Res_pc_MMBtu", "Elec_Ind_pc_MMBtu",
  "Price_Gas_Res", "Price_Gas_Ind", "Gas_Res_pc_MMBtu", "Gas_Ind_pc_MMBtu",
  "Price_Gas_Elec", "Price_Coal_Elec",
  "EERS_target", "w4_electric_decoupling_21", "w4_gas_decoupling_21", "w_ee_21", "RPS_binding",
  "UtilityDereg", "EverDeregulated", "RealGDPPerCapita_2012USD", "CDD_z", "HDD_z", "Ideology", "Pop_Thousands"
)

missing_cols <- setdiff(key_vars, names(df))
if (length(missing_cols) > 0) {
  cat("MISSING COLUMNS:", paste(missing_cols, collapse = ", "), "\n")
}
key_vars <- intersect(key_vars, names(df))

cat("\n=== NON-MISSING COUNT BY YEAR (2014..2020) OUT OF 50 STATES ===\n")
miss_yr <- df %>%
  filter(Year >= 2014) %>%
  group_by(Year) %>%
  summarise(across(all_of(key_vars), ~sum(!is.na(.x))), .groups = "drop") %>%
  pivot_longer(-Year, names_to = "var", values_to = "n_nonmiss") %>%
  pivot_wider(names_from = Year, values_from = n_nonmiss)
print(as.data.frame(miss_yr), row.names = FALSE)

cat("\n=== OVERALL MISSINGNESS & SUMMARY STATS (1998-2020, ALL 50 STATES) ===\n")
summ <- df %>%
  summarise(across(all_of(key_vars), list(
    n = ~sum(!is.na(.x)),
    mean = ~mean(.x, na.rm = TRUE),
    sd = ~sd(.x, na.rm = TRUE),
    min = ~min(.x, na.rm = TRUE),
    p50 = ~median(.x, na.rm = TRUE),
    max = ~max(.x, na.rm = TRUE)
  ), .names = "{.col}___{.fn}")) %>%
  pivot_longer(everything(), names_to = c("var", "stat"), names_sep = "___") %>%
  pivot_wider(names_from = stat, values_from = value) %>%
  mutate(across(c(mean, sd, min, p50, max), ~round(.x, 4)))
print(as.data.frame(summ), row.names = FALSE)

cat("\n=== INSPECT GAS TAX JUMPS (d_GasTax >= 0.03) ACROSS ALL 50 STATES (1998-2020) ===\n")
df_gt <- df %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    d_GasTax = GasTax - lag(GasTax, 1),
    d_log_MG = log(MotorGas_pc_MMBtu) - lag(log(MotorGas_pc_MMBtu), 1),
    d_log_PMG = log(Price_MotorGas) - lag(log(Price_MotorGas), 1)
  ) %>%
  ungroup()

hikes_all <- df_gt %>%
  filter(!is.na(d_GasTax) & d_GasTax >= 0.03) %>%
  select(State, holdout_state, Year, GasTax, d_GasTax, Price_MotorGas, d_log_PMG, d_log_MG) %>%
  arrange(Year, State)
cat("Total state-year jumps >= $0.03/gal (1999-2020):", nrow(hikes_all),
    "across", n_distinct(hikes_all$State), "states.\n")
print(as.data.frame(hikes_all %>% mutate(across(c(GasTax, d_GasTax, Price_MotorGas, d_log_PMG, d_log_MG), ~round(.x, 4)))), row.names = FALSE)

cat("\n=== NEGATIVE GAS TAX DROPS (d_GasTax <= -0.03) ===\n")
drops_all <- df_gt %>%
  filter(!is.na(d_GasTax) & d_GasTax <= -0.03) %>%
  select(State, holdout_state, Year, GasTax, d_GasTax, Price_MotorGas) %>%
  arrange(Year, State)
print(as.data.frame(drops_all %>% mutate(across(c(GasTax, d_GasTax, Price_MotorGas), ~round(.x, 4)))), row.names = FALSE)

cat("\n=== CHECK WHICH STATES HAVE CONTINUOUS/INDEXED/AD-VALOREM GAS TAX CHANGES ===\n")
gt_freq <- df_gt %>%
  filter(!is.na(d_GasTax)) %>%
  group_by(State, holdout_state) %>%
  summarise(
    n_pos_01 = sum(d_GasTax > 0.01),
    n_pos_03 = sum(d_GasTax >= 0.03),
    n_neg_02 = sum(d_GasTax <= -0.02),
    min_gt = round(min(GasTax, na.rm = TRUE), 3),
    max_gt = round(max(GasTax, na.rm = TRUE), 3),
    sd_dgt = round(sd(d_GasTax, na.rm = TRUE), 4),
    .groups = "drop"
  ) %>%
  arrange(desc(n_pos_01))
print(as.data.frame(gt_freq %>% head(25)), row.names = FALSE)

cat("\n=== CHECK 2020 COVID SHOCK ON MOTOR GAS, ELEC RES, GAS IND ===\n")
yr_means <- df %>%
  filter(Year >= 2014) %>%
  group_by(Year) %>%
  summarise(
    mean_log_MG = mean(log(MotorGas_pc_MMBtu), na.rm = TRUE),
    mean_log_Diesel = mean(log(Diesel_pc_MMBtu), na.rm = TRUE),
    mean_log_ElecRes = mean(log(Elec_Res_pc_MMBtu), na.rm = TRUE),
    mean_log_GasInd = mean(log(Gas_Ind_pc_MMBtu), na.rm = TRUE),
    mean_GasTax = mean(GasTax, na.rm = TRUE),
    mean_Price_ElecRes = mean(Price_Elec_Res, na.rm = TRUE),
    mean_Price_GasInd = mean(Price_Gas_Ind, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(-Year, ~round(.x, 4)))
print(as.data.frame(yr_means), row.names = FALSE)

cat("\n=== CHECK IRT DISCRIMINATION WEIGHTS ===\n")
if (file.exists(irt_disc_path)) {
  irt_d <- readRDS(irt_disc_path)
  print(as.data.frame(irt_d %>% arrange(est)))
} else {
  cat("IRT discrimination file not found.\n")
}
