#!/usr/bin/env Rscript
# Hunt 3: Script 02 - Discovery 35 Descriptives, Positivity/Overlap, and Geographic-Ideological Mismatch
suppressPackageStartupMessages({
  library(tidyverse)
})

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs"
raw_panel <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds")
d35 <- raw_panel %>% filter(split == "discovery")
rm(raw_panel)
stopifnot(n_distinct(d35$abb) == 35, all(d35$split == "discovery"))

# 1. VERIFY VARIABLE UNITS, SIGN CONVENTIONS, AND MISSING STATES
cat("=== 1. SIGN & UNIT CHECK ON KEY BENCHMARK STATES (2020 & 2024) ===\n")
bench <- d35 %>%
  filter(year == 2020, abb %in% c("CA", "MA", "VT", "IA", "KS", "OK", "ND", "WY", "WV", "FL", "GA", "OH", "IL", "WA", "AK", "HI")) %>%
  select(abb, irt_audited_2026, lbnl_rps_effective_target_pct, x_rps_binding_audited,
         Base_Ideology, pre21_Ideology, TW_MRP_Ideology, EverDeregulated, UtilityDereg, Gen_IPP_Share,
         NREL_Wind_MeanCF, NREL_Wind_CapMW, NREL_Solar_MeanCF, NREL_Solar_CapMW, PctUrban_2020,
         windgen_pct, solargen_pct, solar_dist_share_tot_elec, coalgen_pct, co2_elec_mt, co2_elec_intensity_mt_per_mwh)
print(bench, n = 20, width = 200)

cat("\n=== 2. WHICH DISCOVERY STATES HAVE MISSING NREL OR POLITICS? ===\n")
st_meta <- d35 %>%
  filter(year == 2020) %>%
  select(abb, state_name, census_region, bea_region, EverDeregulated, pre21_Dereg,
         NREL_Wind_MeanCF, NREL_Wind_CapMW, NREL_Solar_MeanCF, NREL_Solar_CapMW,
         PctUrban_2020, Base_Ideology, pre21_Ideology, TW_MRP_Ideology,
         pre21_UnifiedRep, pre21_UnifiedDem, Base_CoalGen_Share)
cat("Missing NREL_Wind_MeanCF:", paste(st_meta$abb[is.na(st_meta$NREL_Wind_MeanCF)], collapse = ", "), "\n")
cat("Missing pre21_UnifiedRep:", paste(st_meta$abb[is.na(st_meta$pre21_UnifiedRep)], collapse = ", "), "\n")
cat("EverDeregulated == 1 states (N =", sum(st_meta$EverDeregulated == 1), "):",
    paste(st_meta$abb[st_meta$EverDeregulated == 1], collapse = ", "), "\n")
cat("pre21_Dereg == 1 states (N =", sum(st_meta$pre21_Dereg == 1), "):",
    paste(st_meta$abb[st_meta$pre21_Dereg == 1], collapse = ", "), "\n")
cat("Differences EverDeregulated vs pre21_Dereg:",
    paste(st_meta$abb[st_meta$EverDeregulated != st_meta$pre21_Dereg], collapse = ", "), "\n\n")

# Check solargen_pct vs seds_SOEGB / seds_SOTCB / solar_dist_share_tot_elec in 2024
cat("=== 3. SOLAR MEASURES SANITY CHECK (2024, TOP 10 SOLAR STATES IN D35) ===\n")
sol_chk <- d35 %>%
  filter(year == 2024) %>%
  select(abb, solargen_pct, solar_dist_share_tot_elec, solar_res_share_res_elec,
         seds_SOEGB, solar_dist_bbtu, seds_SOTCB, windgen_pct, wind_plus_solar_pct) %>%
  arrange(desc(solargen_pct + solar_dist_share_tot_elec))
print(sol_chk, n = 15, width = 160)

# Check co2_elec_mt units vs co2_seds_elec_mmt
cat("\n=== 4. CO2 UNITS CHECK (2024, TOP 5 EMITTERS IN D35) ===\n")
co2_chk <- d35 %>%
  filter(year == 2024) %>%
  select(abb, co2_elec_mt, co2_seds_elec_mmt, co2_elec_percapita_mt, co2_elec_intensity_mt_per_mwh, pop) %>%
  mutate(co2_elec_mmt_calc = co2_elec_mt / 1e6,
         ratio_eia_seds = co2_elec_mmt_calc / co2_seds_elec_mmt) %>%
  arrange(desc(co2_elec_mt))
print(co2_chk, n = 10, width = 160)

# 2. SUMMARY STATS ACROSS BENCHMARK YEARS ON DISCOVERY 35
cat("\n=== 5. DISCOVERY 35 SUMMARY STATS BY BENCHMARK YEAR (2000, 2005, 2010, 2015, 2020, 2024, 2025) ===\n")
yr_stats <- d35 %>%
  filter(year %in% c(2000, 2005, 2010, 2015, 2020, 2024, 2025)) %>%
  group_by(year) %>%
  summarise(
    n_states = n(),
    irt_mean = round(mean(irt_audited_2026, na.rm = TRUE), 3),
    irt_sd   = round(sd(irt_audited_2026, na.rm = TRUE), 3),
    rps_eff_mean = round(mean(lbnl_rps_effective_target_pct, na.rm = TRUE), 2),
    rps_any_n = sum(lbnl_rps_effective_target_pct > 0, na.rm = TRUE),
    wind_mean = round(mean(windgen_pct, na.rm = TRUE), 2),
    wind_med  = round(median(windgen_pct, na.rm = TRUE), 2),
    wind_max  = round(max(windgen_pct, na.rm = TRUE), 1),
    solar_mean = round(mean(solargen_pct, na.rm = TRUE), 2),
    solar_med  = round(median(solargen_pct, na.rm = TRUE), 2),
    solar_max  = round(max(solargen_pct, na.rm = TRUE), 1),
    dg_mean    = round(mean(solar_dist_share_tot_elec, na.rm = TRUE), 2),
    ws_mean    = round(mean(wind_plus_solar_pct, na.rm = TRUE), 2),
    coal_mean  = round(mean(coalgen_pct, na.rm = TRUE), 1),
    gas_mean   = round(mean(gasgen_pct, na.rm = TRUE), 1),
    co2_int_mean = round(mean(co2_elec_intensity_mt_per_mwh, na.rm = TRUE), 3),
    tot_co2_mmt = round(sum(co2_elec_mt, na.rm = TRUE) / 1e6, 1),
    .groups = "drop"
  )
print(yr_stats, width = 200)
write_csv(yr_stats, file.path(out_dir, "hunt3_d35_yearly_summary.csv"))

# 3. GEOGRAPHIC-IDEOLOGICAL MISMATCH MATRIX (DISCOVERY 35 / CONUS 33)
d35_cs <- d35 %>%
  filter(year %in% c(2005, 2010, 2015, 2020, 2025)) %>%
  select(abb, year, irt_audited_2026, lbnl_rps_effective_target_pct, x_rps_binding_audited,
         policy_count_elec_binding, windgen_pct, solargen_pct, wind_plus_solar_pct,
         coalgen_pct, gasgen_pct, co2_elec_intensity_mt_per_mwh, co2_elec_mt, pop) %>%
  pivot_wider(names_from = year, values_from = -c(abb, year)) %>%
  left_join(st_meta, by = "abb") %>%
  left_join(
    d35 %>% filter(year == 2024) %>% select(abb, solar_dist_2024 = solar_dist_share_tot_elec),
    by = "abb"
  ) %>%
  mutate(
    ln_wind_cap = log1p(NREL_Wind_CapMW),
    ln_solar_cap = log1p(NREL_Solar_CapMW)
  )

write_csv(d35_cs, file.path(out_dir, "hunt3_d35_state_cross_section.csv"))

geo_vars <- c("NREL_Wind_MeanCF", "ln_wind_cap", "NREL_Wind_CapMW",
              "NREL_Solar_MeanCF", "ln_solar_cap", "NREL_Solar_CapMW",
              "PctUrban_2020", "Base_CoalGen_Share")
pol_vars <- c("Base_Ideology", "pre21_Ideology", "TW_MRP_Ideology",
              "irt_audited_2026_2005", "irt_audited_2026_2015", "irt_audited_2026_2025",
              "lbnl_rps_effective_target_pct_2010", "lbnl_rps_effective_target_pct_2020", "lbnl_rps_effective_target_pct_2025",
              "EverDeregulated")

corr_rows <- list()
for (gv in geo_vars) {
  for (pv in pol_vars) {
    ok <- !is.na(d35_cs[[gv]]) & !is.na(d35_cs[[pv]])
    ct_p <- cor.test(d35_cs[[gv]][ok], d35_cs[[pv]][ok], method = "pearson")
    ct_s <- suppressWarnings(cor.test(d35_cs[[gv]][ok], d35_cs[[pv]][ok], method = "spearman"))
    corr_rows[[length(corr_rows) + 1]] <- tibble(
      geo_var = gv, pol_var = pv, n = sum(ok),
      pearson_r = round(unname(ct_p$estimate), 3),
      pearson_p = round(ct_p$p.value, 4),
      spearman_rho = round(unname(ct_s$estimate), 3),
      spearman_p = round(ct_s$p.value, 4)
    )
  }
}
corr_df <- bind_rows(corr_rows)
write_csv(corr_df, file.path(out_dir, "hunt3_d35_geo_ideology_mismatch.csv"))

cat("\n=== 6. GEOGRAPHIC-IDEOLOGICAL MISMATCH (PEARSON r & p, CONUS N=33 for NREL, N=35 for Urban/Coal) ===\n")
print(corr_df %>%
        filter(pol_var %in% c("Base_Ideology", "pre21_Ideology", "irt_audited_2026_2015", "irt_audited_2026_2025", "lbnl_rps_effective_target_pct_2020", "EverDeregulated")) %>%
        mutate(cell = sprintf("%+.2f (p=%.3f)", pearson_r, pearson_p)) %>%
        select(geo_var, pol_var, cell) %>%
        pivot_wider(names_from = pol_var, values_from = cell),
      width = 200)

# 4. POSITIVITY / OVERLAP DIAGNOSTIC: 2x2 QUADRANTS OF POLICY x WIND ENDOWMENT AND POLICY x SOLAR ENDOWMENT
conus33 <- d35_cs %>% filter(!is.na(NREL_Wind_MeanCF))
med_irt15 <- median(conus33$irt_audited_2026_2015)
med_wind  <- median(conus33$NREL_Wind_MeanCF)
med_solar <- median(conus33$NREL_Solar_MeanCF)

conus33 <- conus33 %>%
  mutate(
    pol_grp = ifelse(irt_audited_2026_2015 >= med_irt15, "High_Policy_2015", "Low_Policy_2015"),
    wind_grp = ifelse(NREL_Wind_MeanCF >= med_wind, "High_Wind_CF", "Low_Wind_CF"),
    solar_grp = ifelse(NREL_Solar_MeanCF >= med_solar, "High_Solar_CF", "Low_Solar_CF")
  )

cat("\n=== 7a. POSITIVITY / OVERLAP: POLICY (2015 IRT) x WIND ENDOWMENT (CONUS 33) ===\n")
quad_wind <- conus33 %>%
  group_by(pol_grp, wind_grp) %>%
  summarise(
    n = n(),
    states = paste(sort(abb), collapse = ","),
    mean_wind_2005 = round(mean(windgen_pct_2005), 2),
    mean_wind_2015 = round(mean(windgen_pct_2015), 2),
    mean_wind_2025 = round(mean(windgen_pct_2025), 2),
    d_wind_15_25   = round(mean(windgen_pct_2025 - windgen_pct_2015), 2),
    mean_coal_drop_05_25 = round(mean(coalgen_pct_2025 - coalgen_pct_2005), 1),
    .groups = "drop"
  )
print(quad_wind, width = 200)

cat("\n=== 7b. POSITIVITY / OVERLAP: POLICY (2015 IRT) x SOLAR ENDOWMENT (CONUS 33) ===\n")
quad_solar <- conus33 %>%
  group_by(pol_grp, solar_grp) %>%
  summarise(
    n = n(),
    states = paste(sort(abb), collapse = ","),
    mean_solar_2010 = round(mean(solargen_pct_2010), 2),
    mean_solar_2015 = round(mean(solargen_pct_2015), 2),
    mean_solar_2025 = round(mean(solargen_pct_2025), 2),
    d_solar_15_25   = round(mean(solargen_pct_2025 - solargen_pct_2015), 2),
    mean_dg_2024    = round(mean(solar_dist_2024), 2),
    .groups = "drop"
  )
print(quad_solar, width = 200)

# 5. TOP 15 WIND AND TOP 15 SOLAR STATES IN DISCOVERY 35 IN 2025 (WITH POLITICS & POLICY)
cat("\n=== 8a. TOP 12 WIND SHARE STATES IN DISCOVERY 35 (2025) ===\n")
print(d35_cs %>%
        arrange(desc(windgen_pct_2025)) %>%
        select(abb, windgen_pct_2005, windgen_pct_2015, windgen_pct_2025,
               NREL_Wind_MeanCF, irt_audited_2026_2015, irt_audited_2026_2025,
               lbnl_rps_effective_target_pct_2025, pre21_Ideology, EverDeregulated) %>%
        head(12), width = 200)

cat("\n=== 8b. TOP 12 UTILITY SOLAR SHARE STATES IN DISCOVERY 35 (2025) ===\n")
print(d35_cs %>%
        arrange(desc(solargen_pct_2025)) %>%
        select(abb, solargen_pct_2015, solargen_pct_2020, solargen_pct_2025, solar_dist_2024,
               NREL_Solar_MeanCF, irt_audited_2026_2015, irt_audited_2026_2025,
               lbnl_rps_effective_target_pct_2025, pre21_Ideology, EverDeregulated) %>%
        head(12), width = 200)
