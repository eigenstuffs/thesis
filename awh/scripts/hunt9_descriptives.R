#!/usr/bin/env Rscript
# Hunt 9 Step 1: Descriptives First (Strict Discovery Split: 40 states, Year <= 2016)
suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
})
options(scipen = 999, width = 160)

repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
cache_dir <- file.path(repo_root, "awh/data_cache")
out_dir   <- file.path(repo_root, "awh/outputs")

holdout <- read.csv(file.path(repo_root, "awh/logs/holdout_split.csv"), stringsAsFactors = FALSE)
disc_states <- sort(holdout$State[!holdout$holdout_state])

p <- readRDS(file.path(cache_dir, "master_panel_v2.rds")) %>%
  filter(in_discovery == TRUE)
stopifnot(all(p$State %in% disc_states), max(p$Year) <= 2016, length(unique(p$State)) == 40)

borders <- read.csv(file.path(cache_dir, "state_borders.csv"), stringsAsFactors = FALSE)
b_disc <- borders %>% filter(State1 %in% disc_states & State2 %in% disc_states)

cat("=== DISCOVERY PANEL CHECK ===\n")
cat("Rows:", nrow(p), "| States:", n_distinct(p$State), "| Years:", min(p$Year), "-", max(p$Year), "\n")
cat("LegControl distribution (1998-2016 discovery):\n")
print(table(p$LegControl, useNA = "ifany"))
cat("Missingness of key vars in discovery (1998-2016, N=760):\n")
key_vars <- c("climate_irt", "climate_irt_lag1", "d_climate_irt", "RPS_binding", "EERS_target",
              "Pol_MandateCount", "Pol_IncentiveEffCount", "GasTax", "UtilityDereg",
              "Ideology", "Ideology_lag1", "Polarization_lag1", "UnifiedRep_lag1", "UnifiedDem_lag1",
              "mass_cult_con_est", "mass_econ_con_est",
              "Elec_CO2_pc", "NonElec_CO2_pc", "Elec_CarbonIntensity_t_per_MWh",
              "NetElecFlow_ELISB_BBtu", "Gen_Wind_Share", "Gen_Solar_Share", "Solar_Res_pc_MMBtu",
              "Price_Elec_Res", "Price_Elec_Ind", "log_Elec_ResInd_Ratio", "MotorGas_pc_MMBtu",
              "RealGDPPerCapita_2012USD", "JobsPerCapita", "Gen_Total_MWh")
na_tbl <- tibble(
  var = key_vars,
  n_ok = sapply(key_vars, function(v) sum(!is.na(p[[v]]))),
  n_na = sapply(key_vars, function(v) sum(is.na(p[[v]]))),
  mean = sapply(key_vars, function(v) round(mean(p[[v]], na.rm = TRUE), 3)),
  sd   = sapply(key_vars, function(v) round(sd(p[[v]], na.rm = TRUE), 3)),
  min  = sapply(key_vars, function(v) round(min(p[[v]], na.rm = TRUE), 3)),
  max  = sapply(key_vars, function(v) round(max(p[[v]], na.rm = TRUE), 3))
)
print(as.data.frame(na_tbl))

# ------------------------------------------------------------------------------
# PART A DESCRIPTIVES: Historical Policies & Adoption Counts by Era (1970-2016)
# ------------------------------------------------------------------------------
pol <- read_csv(file.path(cache_dir, "repo_data/replication/policies_updated.csv"), show_col_types = FALSE) %>%
  filter(abb %in% disc_states, year >= 1969, year <= 2016) %>%
  rename(State = abb, Year = year)

# Exclude continuous z_gasoline_tax, x_eers, x_rps_targets_bindingonly (keep discrete policies) and empty cols
bin_ord_pols <- c(
  "climate_action_plan_21", "community_solar", "environment_ca_car_emissions_standards_21",
  "environment_ghg_cap_21", "environment_publicbenefit_funds_21", "fgd_21",
  "ghg_standards_21", "netmeter_yearadopted_21", "pace_21", "public_building_standards",
  "w_complete_streets_21", "w_ee_21", "w_environment_solar_taxcredit_21",
  "w_environment_state_nepas_21", "w_gg_rr_21", "w_ghg_targets_21", "w_mgpo_21",
  "w4_electric_decoupling_21", "w4_environment_state_rps_21", "w4_gas_decoupling_21"
)
# Also check x_eers > 0 and x_rps_targets_bindingonly > 0 as binary adoptions (22 policies total!)
pol22 <- c(bin_ord_pols, "x_eers", "x_rps_targets_bindingonly")

cat("\n=== HISTORICAL ADOPTION EVENTS BY ERA (Discovery 40 states, 1970-2016) ===\n")
adopt_events <- map_dfr(pol22, function(col) {
  df <- pol %>%
    select(State, Year, val = all_of(col)) %>%
    filter(!is.na(val)) %>%
    arrange(State, Year) %>%
    mutate(adopted = as.integer(val > 0)) %>%
    group_by(State) %>%
    mutate(
      adopted_lag1 = lag(adopted, 1),
      first_adopt = as.integer(adopted == 1 & adopted_lag1 == 0),
      repeal = as.integer(adopted == 0 & adopted_lag1 == 1)
    ) %>%
    ungroup()
  tibble(
    policy = col,
    yr_min = min(df$Year),
    yr_max = max(df$Year),
    n_at_start = sum(df$Year == min(df$Year) & df$adopted == 1),
    n_adopts_total = sum(df$first_adopt, na.rm = TRUE),
    n_repeals = sum(df$repeal, na.rm = TRUE),
    adopts_pre1995 = sum(df$first_adopt[df$Year < 1995], na.rm = TRUE),
    adopts_1995_2004 = sum(df$first_adopt[df$Year >= 1995 & df$Year <= 2004], na.rm = TRUE),
    adopts_2005_2016 = sum(df$first_adopt[df$Year >= 2005 & df$Year <= 2016], na.rm = TRUE),
    adopts_1999_2007 = sum(df$first_adopt[df$Year >= 1999 & df$Year <= 2007], na.rm = TRUE),
    adopts_2008_2016 = sum(df$first_adopt[df$Year >= 2008 & df$Year <= 2016], na.rm = TRUE)
  )
})
print(as.data.frame(adopt_events))
cat("Totals across 22 policies:\n")
print(adopt_events %>% summarise(across(starts_with("n_") | starts_with("adopts_"), sum)))

# ------------------------------------------------------------------------------
# PART B DESCRIPTIVES: Contiguous Border-Pairs (72 Discovery Pairs, 1998-2016)
# ------------------------------------------------------------------------------
cat("\n=== CONTIGUOUS BORDER-PAIRS DESCRIPTIVES (72 Discovery Pairs, 1998-2016) ===\n")
# Check pair-level cross-border contrasts
pair_wide <- b_disc %>%
  inner_join(p %>% select(State, Year, climate_irt, RPS_binding, Ideology, UnifiedRep, UnifiedDem,
                          LegControl, Elec_CO2_pc, Elec_CarbonIntensity_t_per_MWh,
                          Gen_Wind_Share, Price_Elec_Res, NetElecFlow_ELISB_BBtu, UtilityDereg),
             by = c("State1" = "State"), relationship = "many-to-many") %>%
  inner_join(p %>% select(State, Year, climate_irt, RPS_binding, Ideology, UnifiedRep, UnifiedDem,
                          LegControl, Elec_CO2_pc, Elec_CarbonIntensity_t_per_MWh,
                          Gen_Wind_Share, Price_Elec_Res, NetElecFlow_ELISB_BBtu, UtilityDereg),
             by = c("State2" = "State", "Year" = "Year"), suffix = c("_1", "_2"))

pair_sum <- pair_wide %>%
  group_by(PairID, State1, State2) %>%
  summarise(
    n_yrs = n(),
    mean_abs_d_irt = mean(abs(climate_irt_1 - climate_irt_2), na.rm = TRUE),
    sd_within_d_irt = sd(climate_irt_1 - climate_irt_2, na.rm = TRUE),
    mean_abs_d_ideol = mean(abs(Ideology_1 - Ideology_2), na.rm = TRUE),
    sd_within_d_ideol = sd(Ideology_1 - Ideology_2, na.rm = TRUE),
    pct_diff_party = mean(LegControl_1 != LegControl_2, na.rm = TRUE),
    pct_opp_unified = mean((UnifiedRep_1 == 1 & UnifiedDem_2 == 1) | (UnifiedDem_1 == 1 & UnifiedRep_2 == 1), na.rm = TRUE),
    mean_abs_d_rps = mean(abs(RPS_binding_1 - RPS_binding_2), na.rm = TRUE),
    sd_within_d_rps = sd(RPS_binding_1 - RPS_binding_2, na.rm = TRUE),
    mean_abs_d_co2 = mean(abs(Elec_CO2_pc_1 - Elec_CO2_pc_2), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_abs_d_irt))

cat("Total pair-years:", nrow(pair_wide), "| Unique pairs:", n_distinct(pair_wide$PairID), "\n")
cat("Summary across 72 pairs:\n")
print(summary(pair_sum %>% select(-PairID, -State1, -State2)))
cat("\nTop 20 sharpest climate_irt contrast border pairs:\n")
print(as.data.frame(head(pair_sum, 20)))

# Also check variance decomposition: how much within-state variation survives PairID^Year + State FE vs State + Year FE?
pair_stack <- bind_rows(
  b_disc %>% mutate(State = State1),
  b_disc %>% mutate(State = State2)
) %>%
  inner_join(p, by = "State", relationship = "many-to-many")

library(fixest)
var_check <- c("climate_irt", "RPS_binding", "EERS_target", "Ideology_lag1", "UnifiedRep_lag1",
               "UnifiedDem_lag1", "Polarization_lag1", "UtilityDereg", "GasTax",
               "Elec_CO2_pc", "Elec_CarbonIntensity_t_per_MWh", "Gen_Wind_Share", "Price_Elec_Res")
v_surv <- map_dfr(var_check, function(v) {
  d1 <- p %>% filter(!is.na(.data[[v]]))
  d2 <- pair_stack %>% filter(!is.na(.data[[v]]))
  r_sy <- resid(feols(as.formula(paste(v, "~ 1 | State + Year")), data = d1))
  r_py <- resid(feols(as.formula(paste(v, "~ 1 | PairID^State + PairID^Year")), data = d2))
  tibble(
    var = v,
    raw_sd = round(sd(d1[[v]]), 4),
    twfe_resid_sd = round(sd(r_sy), 4),
    border_resid_sd = round(sd(r_py), 4),
    pct_twfe_retained = round(100 * var(r_py) / var(r_sy), 1)
  )
})
cat("\n=== VARIANCE SURVIVING PairID^State + PairID^Year FE vs State + Year TWFE ===\n")
print(as.data.frame(v_surv))

write.csv(adopt_events, file.path(out_dir, "hunt9_desc_policy_adoptions.csv"), row.names = FALSE)
write.csv(pair_sum, file.path(out_dir, "hunt9_desc_border_pairs.csv"), row.names = FALSE)
write.csv(v_surv, file.path(out_dir, "hunt9_desc_border_variance.csv"), row.names = FALSE)
