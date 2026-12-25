#!/usr/bin/env Rscript
# ==============================================================================
# Kill-Test W3 — Step 0: Descriptives & Data Integrity Audit (50 States, 1970-2020)
# ==============================================================================
suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
  library(fixest)
})

options(scipen = 999, width = 160)
cat("Checking installed packages: sensemakr =", requireNamespace("sensemakr", quietly = TRUE),
    "| fixest =", as.character(packageVersion("fixest")), "\n")

repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
cache_dir <- file.path(repo_root, "awh/data_cache")
holdout   <- read.csv(file.path(repo_root, "awh/logs/holdout_split.csv"), stringsAsFactors = FALSE)
all50     <- sort(holdout$State)
disc40    <- sort(holdout$State[!holdout$holdout_state])
hold10    <- sort(holdout$State[holdout$holdout_state])

pol22 <- c(
  "climate_action_plan_21", "community_solar", "environment_ca_car_emissions_standards_21",
  "environment_ghg_cap_21", "environment_publicbenefit_funds_21", "fgd_21",
  "ghg_standards_21", "netmeter_yearadopted_21", "pace_21", "public_building_standards",
  "w_complete_streets_21", "w_ee_21", "w_environment_solar_taxcredit_21",
  "w_environment_state_nepas_21", "w_gg_rr_21", "w_ghg_targets_21", "w_mgpo_21",
  "w4_electric_decoupling_21", "w4_environment_state_rps_21", "w4_gas_decoupling_21",
  "x_eers", "x_rps_targets_bindingonly"
)

pol_raw <- read_csv(file.path(cache_dir, "repo_data/replication/policies_updated.csv"), show_col_types = FALSE) %>%
  filter(abb %in% all50, year >= 1969, year <= 2020) %>%
  rename(State = abb, Year = year)

cw_raw <- read_dta(file.path(cache_dir, "repo_data/replication/validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta")) %>%
  filter(abb %in% all50, year >= 1968, year <= 2020) %>%
  rename(State = abb, Year = year)

borders_all <- read_csv(file.path(cache_dir, "state_borders.csv"), show_col_types = FALSE)
mp <- readRDS(file.path(cache_dir, "master_panel_v2.rds"))

cat("\n--- 1. Policy Coverage Across 22 Policies (50 states, 1970-2020) ---\n")
pol_audit <- map_dfr(pol22, function(pcol) {
  d <- pol_raw %>%
    select(State, Year, val = all_of(pcol)) %>%
    filter(!is.na(val)) %>%
    arrange(State, Year) %>%
    mutate(adopted = as.integer(val > 0)) %>%
    group_by(State) %>%
    mutate(
      adopted_lag1 = lag(adopted, 1),
      ever_lag1 = cummax(replace_na(adopted_lag1, 0L)),
      new_adopt = as.integer(ever_lag1 == 0L & adopted == 1L & !is.na(adopted_lag1))
    ) %>%
    ungroup() %>%
    filter(Year >= 1970)
  tibble(
    Policy = pcol,
    min_yr = min(d$Year),
    max_yr = max(d$Year),
    first_adopt_yr = suppressWarnings(min(d$Year[d$adopted == 1], na.rm = TRUE)),
    n_adopters_70_16 = sum(d$new_adopt[d$Year <= 2016], na.rm = TRUE),
    n_adopters_17_20 = sum(d$new_adopt[d$Year >= 2017], na.rm = TRUE),
    n_adopters_holdA = sum(d$new_adopt[d$State %in% hold10], na.rm = TRUE),
    n_adopters_total = sum(d$new_adopt, na.rm = TRUE)
  )
})
print(as.data.frame(pol_audit))
cat("Totals -> 1970-2016:", sum(pol_audit$n_adopters_70_16),
    "| 2017-2020:", sum(pol_audit$n_adopters_17_20),
    "| Holdout A (10st, 70-20):", sum(pol_audit$n_adopters_holdA),
    "| Total (50st, 70-20):", sum(pol_audit$n_adopters_total), "\n")

cat("\n--- 2. Borders Audit ---\n")
adj50 <- bind_rows(
  borders_all %>% transmute(State = State1, Neighbor = State2, PairID),
  borders_all %>% transmute(State = State2, Neighbor = State1, PairID)
)
cat("Total border pairs:", nrow(borders_all), "| Unique states in borders:", n_distinct(adj50$State), "\n")
cat("Missing from borders:", paste(setdiff(all50, unique(adj50$State)), collapse = ", "), "\n")
cat("Holdout A states in borders:", n_distinct(intersect(hold10, unique(adj50$State))),
    "-> missing:", paste(setdiff(hold10, unique(adj50$State)), collapse = ", "), "\n")
cat("Discovery states in borders (within disc only):",
    n_distinct(c(borders_all$State1[borders_all$State1 %in% disc40 & borders_all$State2 %in% disc40],
                 borders_all$State2[borders_all$State1 %in% disc40 & borders_all$State2 %in% disc40])), "\n")

cat("\n--- 3. Caughey-Warshaw & Master Panel Lag Coverage (1970-2020) ---\n")
cw_check <- cw_raw %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    cult_lag1 = lag(mass_cult_con_est, 1),
    econ_lag1 = lag(mass_econ_con_est, 1),
    psoc_lag1 = lag(policy_updated_social, 1),
    pecon_lag1 = lag(policy_updated_economic, 1)
  ) %>%
  ungroup() %>%
  filter(Year >= 1970)
cat("CW 1970-2020 rows:", nrow(cw_check),
    "| NA cult_lag1:", sum(is.na(cw_check$cult_lag1)),
    "| NA econ_lag1:", sum(is.na(cw_check$econ_lag1)),
    "| NA psoc_lag1:", sum(is.na(cw_check$psoc_lag1)),
    "| NA pecon_lag1:", sum(is.na(cw_check$pecon_lag1)), "\n")

cat("Master panel LegControl / Ideology coverage by year (2015-2020):\n")
print(mp %>% filter(Year >= 2015) %>% group_by(Year) %>%
        summarise(n = n(),
                  n_ideol = sum(!is.na(Ideology)),
                  n_ideol_lag1 = sum(!is.na(Ideology_lag1)),
                  n_leg = sum(!is.na(LegControl)),
                  n_udem = sum(!is.na(UnifiedDem)),
                  n_urep = sum(!is.na(UnifiedRep)),
                  .groups = "drop"))
