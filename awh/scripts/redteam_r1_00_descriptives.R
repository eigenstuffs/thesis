#!/usr/bin/env Rscript
# Red-Team R1 — Step 0: Raw Data Descriptives & Support Audit
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
})
options(scipen = 999, width = 160)

df <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds") %>%
  arrange(State, Year)
borders <- read_csv("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/state_borders.csv", show_col_types = FALSE)

cat("Panel:", nrow(df), "rows,", n_distinct(df$State), "states,", min(df$Year), "-", max(df$Year), "\n")
cat("Borders:", nrow(borders), "pairs,", n_distinct(c(borders$State1, borders$State2)), "contiguous states\n\n")

# 1. C4a: South vs Non-South flip counts & Hawaii/NE audit
south12 <- c("AL", "AR", "GA", "LA", "MS", "NC", "OK", "SC", "TN", "TX", "VA", "WV")
confed11 <- c("AL", "AR", "FL", "GA", "LA", "MS", "NC", "SC", "TN", "TX", "VA")

ctrl98 <- df %>% filter(Year == 1998L) %>% select(State, ctrl_init = LegControl,
                                                   h_init = HouseMajorityRep, s_init = SenateMajorityRep)
df_c4 <- df %>%
  left_join(ctrl98, by = "State") %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    FlipHouseRep = as.integer(HouseMajorityRep == 1L & lag(HouseMajorityRep) == 0L),
    FlipSenateRep = as.integer(SenateMajorityRep == 1L & lag(SenateMajorityRep) == 0L),
    FlipHouseDem = as.integer(HouseMajorityRep == 0L & lag(HouseMajorityRep) == 1L),
    FlipSenateDem = as.integer(SenateMajorityRep == 0L & lag(SenateMajorityRep) == 1L)
  ) %>%
  ungroup()

flips_rep <- df_c4 %>% filter(FlipToUnifiedRep == 1L) %>%
  select(State, Year, ctrl_init) %>%
  mutate(in_south12 = State %in% south12, in_confed11 = State %in% confed11,
         clean = is.na(ctrl_init) | ctrl_init != "UnifiedRep")
cat("=== ALL FlipToUnifiedRep EVENTS (Full 1998-2020) ===\n")
print(as.data.frame(flips_rep), row.names = FALSE)
cat(sprintf("Total RepFlips: %d (%d states) | Clean RepFlips: %d states | South12 clean states: %d | Non-South12 clean states: %d\n",
            nrow(flips_rep), n_distinct(flips_rep$State),
            n_distinct(flips_rep$State[flips_rep$clean]),
            n_distinct(flips_rep$State[flips_rep$clean & flips_rep$in_south12]),
            n_distinct(flips_rep$State[flips_rep$clean & !flips_rep$in_south12])))
cat(sprintf("Confed11 clean states: %d | Non-Confed11 clean states: %d\n\n",
            n_distinct(flips_rep$State[flips_rep$clean & flips_rep$in_confed11]),
            n_distinct(flips_rep$State[flips_rep$clean & !flips_rep$in_confed11])))

cat("Clean House Rep Flips (h_init==0):", n_distinct(df_c4$State[df_c4$FlipHouseRep == 1L & df_c4$h_init == 0L]),
    "states | All House Rep Flips:", sum(df_c4$FlipHouseRep == 1L, na.rm = TRUE), "events\n")
cat("Clean Senate Rep Flips (s_init==0):", n_distinct(df_c4$State[df_c4$FlipSenateRep == 1L & df_c4$s_init == 0L]),
    "states | All Senate Rep Flips:", sum(df_c4$FlipSenateRep == 1L, na.rm = TRUE), "events\n")

# Missingness check for C4 variables
c4_vars <- c("Polarization", "Polarization_BothChambersOnly", "h_diffs", "s_diffs",
             "Dems", "Reps", "hou_dem", "hou_rep", "sen_dem", "sen_rep",
             "mass_cult_con_est", "mass_econ_con_est", "climate_irt", "RPS_binding", "Pol_MandateCount")
cat("\nC4 Variable Missingness (out of 1150; excl NE out of 1127):\n")
for (v in c4_vars) {
  cat(sprintf("  %-30s NA_all=%3d  NA_noNE=%3d  min=%.3f  med=%.3f  max=%.3f\n",
              v, sum(is.na(df[[v]])), sum(is.na(df[[v]][df$State != "NE"])),
              min(df[[v]], na.rm = TRUE), median(df[[v]], na.rm = TRUE), max(df[[v]], na.rm = TRUE)))
}
cat("Where Polarization != Polarization_BothChambersOnly (non-NE):\n")
print(as.data.frame(df %>% filter(State != "NE", !is.na(Polarization) & is.na(Polarization_BothChambersOnly)) %>%
                      select(State, Year, Polarization, h_diffs, s_diffs, Dems, Reps, hou_dem, sen_dem)))

# 2. C2b: Solar Util vs Res vs Dist descriptives
cat("\n=== C2b SOLAR VARIABLES AUDIT ===\n")
sol_vars <- c("Solar_Util_pc_MMBtu", "Solar_Res_pc_MMBtu", "Solar_Dist_pc_MMBtu",
              "Solar_Util_BBtu", "Solar_Res_BBtu", "Solar_Dist_BBtu", "Gen_Solar_Share", "Gen_Solar_MWh_pc")
for (v in sol_vars) {
  x <- df[[v]]
  cat(sprintf("  %-22s NA=%3d  zeros=%4d  neg=%2d  mean=%.4f  p50=%.4f  p90=%.4f  max=%.4f\n",
              v, sum(is.na(x)), sum(x == 0, na.rm = TRUE), sum(x < 0, na.rm = TRUE),
              mean(x, na.rm = TRUE), median(x, na.rm = TRUE), quantile(x, 0.9, na.rm = TRUE), max(x, na.rm = TRUE)))
}
cat("\nSolar Util vs Res by Year (selected years, 48 contiguous mean):\n")
print(as.data.frame(df %>% filter(!is.na(NREL_Solar_MeanCF), Year %in% c(2000, 2005, 2010, 2013, 2016, 2017, 2018, 2019, 2020)) %>%
                      group_by(Year) %>%
                      summarise(
                        n_pos_util = sum(Solar_Util_pc_MMBtu > 0),
                        mean_util  = mean(Solar_Util_pc_MMBtu),
                        n_pos_res  = sum(Solar_Res_pc_MMBtu > 0),
                        mean_res   = mean(Solar_Res_pc_MMBtu),
                        mean_dist  = mean(Solar_Dist_pc_MMBtu),
                        .groups = "drop"
                      ) %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 3. C2c: Sectoral Prices & BEA SAINC6N Compensation audit
cat("\n=== C2c PRICES & BEA SAINC6N COMPENSATION AUDIT ===\n")
c2c_vars <- c("Price_Elec_Res", "Price_Elec_Com", "Price_Elec_Ind", "Price_Elec_All",
              "Elec_ResInd_Ratio", "log_Elec_ResInd_Ratio", "ElecPrice_cents_kWh",
              "RealGDPPerCapita_2012USD", "JobsPerCapita", "WagesPerWorker",
              "Comp_PerJob_USD", "Comp_Manufacturing_Share", "Comp_CoalExOG_Share",
              "Comp_HeavyCivil_Share", "Comp_Mining_Share", "Comp_Utilities_Share")
for (v in c2c_vars) {
  x <- df[[v]]
  cat(sprintf("  %-26s NA=%3d  min=%.3f  p50=%.3f  max=%.3f  yr_range=%d-%d\n",
              v, sum(is.na(x)), min(x, na.rm = TRUE), median(x, na.rm = TRUE), max(x, na.rm = TRUE),
              min(df$Year[!is.na(x)]), max(df$Year[!is.na(x)])))
}
