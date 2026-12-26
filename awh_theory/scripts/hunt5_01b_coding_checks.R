#!/usr/bin/env Rscript
# hunt5_01b_coding_checks.R
# Inspect exact coding of policy instruments, deregulation indicators, BEA missingness, and LBNL cost/exemption vars
# STRICT QUARANTINE: split == "discovery" ONLY

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory"
out_dir  <- file.path(base_dir, "outputs")

df <- readRDS(file.path(base_dir, "data/theory_panel_1998_2026.rds")) %>%
  filter(split == "discovery")
stopifnot(length(unique(df$abb)) == 35, all(df$split == "discovery"))

cat("=== 1. VALUE COUNTS OF DISCRETE / ORDINAL POLICY INSTRUMENTS (1998-2025) ===\n")
d25 <- df %>% filter(year <= 2025)
for (v in c("w4_electric_decoupling_21", "w4_gas_decoupling_21", "environment_publicbenefit_funds_21",
            "environment_ghg_cap_audited", "w4_rps_audited", "is_100_ces",
            "w4_rps_100_renewables_only_flag", "w4_rps_ces_flag", "w4_rps_100_voluntary_flag",
            "net_billing_shifted", "EverDeregulated", "UtilityDereg")) {
  if (v %in% names(d25)) {
    cat("\n--", v, "--\n")
    print(table(d25[[v]], useNA = "ifany"))
  }
}

cat("\n=== 2. COMPARE EverDeregulated vs UtilityDereg BY STATE (1998-2020) ===\n")
dereg_chk <- df %>%
  filter(year <= 2020) %>%
  group_by(abb) %>%
  summarise(
    EverDereg = first(EverDeregulated),
    yrs_UtilDereg1 = sum(UtilityDereg == 1, na.rm = TRUE),
    first_UtilDereg = ifelse(any(UtilityDereg == 1, na.rm = TRUE), min(year[UtilityDereg == 1], na.rm = TRUE), NA_real_),
    last_UtilDereg = ifelse(any(UtilityDereg == 1, na.rm = TRUE), max(year[UtilityDereg == 1], na.rm = TRUE), NA_real_),
    ipp_1998 = Gen_IPP_Share[year == 1998][1],
    ipp_2020 = Gen_IPP_Share[year == 2020][1],
    .groups = "drop"
  ) %>%
  filter(EverDereg == 1 | yrs_UtilDereg1 > 0 | ipp_2020 > 40) %>%
  arrange(desc(EverDereg), desc(ipp_2020))
print(dereg_chk, n = 35)

cat("\n=== 3. STATES WITH environment_ghg_cap_audited == 1 ===\n")
print(df %>% filter(environment_ghg_cap_audited == 1) %>%
        group_by(abb) %>%
        summarise(min_yr = min(year), max_yr = max(year), EverDereg = first(EverDeregulated), .groups = "drop"))

cat("\n=== 4. STATES WITH w4_electric_decoupling_21 > 0 (showing values & timing) ===\n")
dec_e <- df %>% filter(year <= 2025) %>%
  group_by(abb) %>%
  summarise(
    EverDereg = first(EverDeregulated),
    vals = paste(sort(unique(w4_electric_decoupling_21)), collapse = ","),
    first_ge1 = ifelse(any(w4_electric_decoupling_21 >= 1), min(year[w4_electric_decoupling_21 >= 1]), NA_real_),
    first_ge2 = ifelse(any(w4_electric_decoupling_21 >= 2), min(year[w4_electric_decoupling_21 >= 2]), NA_real_),
    first_3 = ifelse(any(w4_electric_decoupling_21 == 3), min(year[w4_electric_decoupling_21 == 3]), NA_real_),
    val_2025 = w4_electric_decoupling_21[year == 2025][1],
    .groups = "drop"
  ) %>%
  arrange(desc(val_2025), first_ge1)
print(dec_e, n = 35)

cat("\n=== 5. STATES WITH w4_gas_decoupling_21 > 0 (showing values & timing) ===\n")
dec_g <- df %>% filter(year <= 2025) %>%
  group_by(abb) %>%
  summarise(
    EverDereg = first(EverDeregulated),
    vals = paste(sort(unique(w4_gas_decoupling_21)), collapse = ","),
    first_ge1 = ifelse(any(w4_gas_decoupling_21 >= 1), min(year[w4_gas_decoupling_21 >= 1]), NA_real_),
    first_3 = ifelse(any(w4_gas_decoupling_21 == 3), min(year[w4_gas_decoupling_21 == 3]), NA_real_),
    val_2025 = w4_gas_decoupling_21[year == 2025][1],
    .groups = "drop"
  ) %>%
  arrange(desc(val_2025), first_ge1)
print(dec_g, n = 35)

cat("\n=== 6. STATES WITH x_eers > 0 (and check NA values in x_eers) ===\n")
print(df %>% filter(is.na(x_eers)) %>% select(abb, year, x_eers))
eers_s <- df %>% filter(year <= 2025) %>%
  group_by(abb) %>%
  summarise(
    EverDereg = first(EverDeregulated),
    first_pos = ifelse(any(x_eers > 0, na.rm = TRUE), min(year[x_eers > 0], na.rm = TRUE), NA_real_),
    max_eers = max(x_eers, na.rm = TRUE),
    eers_2025 = x_eers[year == 2025][1],
    .groups = "drop"
  ) %>%
  filter(max_eers > 0) %>%
  arrange(first_pos)
print(eers_s, n = 35)

cat("\n=== 7. RPS EXEMPT LOAD SHARE & 100% CES vs 100% RENEWABLES-ONLY ===\n")
rps_s <- df %>% filter(year <= 2025) %>%
  group_by(abb) %>%
  summarise(
    EverDereg = first(EverDeregulated),
    max_rps = max(x_rps_binding_audited, na.rm = TRUE),
    max_eff_rps = max(lbnl_rps_effective_target_pct, na.rm = TRUE),
    max_w4_rps = max(w4_rps_audited, na.rm = TRUE),
    is_100_ces = max(is_100_ces, na.rm = TRUE),
    is_100_re_only = max(w4_rps_100_renewables_only_flag, na.rm = TRUE),
    is_ces_flag = max(w4_rps_ces_flag, na.rm = TRUE),
    mean_exempt_share = mean(rps_exempt_load_share, na.rm = TRUE),
    n_lbnl_cost = sum(!is.na(lbnl_rps_cost_pct_bill)),
    mean_lbnl_cost = mean(lbnl_rps_cost_pct_bill, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(max_rps > 0 | max_w4_rps > 0) %>%
  arrange(desc(max_w4_rps), desc(max_rps))
print(rps_s, n = 35, width = 180)

cat("\n=== 8. MISSINGNESS IN BEA comp_utilities & comp_manufacturing & comp_mining_og ===\n")
print(df %>% filter(year <= 2025, is.na(comp_utilities)) %>%
        group_by(abb) %>% summarise(years = paste(year, collapse = ","), .groups = "drop"))

cat("\n=== 9. CHECK COMMERCIAL PRICE & SEDS vs EIA ELECTRICITY PRICES CORRELATION ===\n")
d24 <- df %>% filter(year <= 2024)
cat(sprintf("cor(electricityprice_res_nominal, seds_ESRCD) = %.5f\n",
            cor(d24$electricityprice_res_nominal, d24$seds_ESRCD, use = "complete.obs")))
cat(sprintf("cor(electricityprice_ind_nominal, seds_ESICD) = %.5f\n",
            cor(d24$electricityprice_ind_nominal, d24$seds_ESICD, use = "complete.obs")))
cat(sprintf("cor(res_ind_price_ratio, seds_ESRCD/seds_ESICD) = %.5f\n",
            cor(d24$res_ind_price_ratio, d24$seds_ESRCD / d24$seds_ESICD, use = "complete.obs")))
cat(sprintf("Non-NA electricityprice_com_nominal (1998-2025): %d\n",
            sum(!is.na(d25$electricityprice_com_nominal))))
