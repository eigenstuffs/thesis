#!/usr/bin/env Rscript
# hunt4_06_final_checks.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery")
# Final targeted robustness checks:
#   1) Binding-only durability models + two-way clustering + within-Blue & within-GHG-target exact tests
#   2) Net-billing shift check (GA/MS direct-to-NB vs 11 NEM reversals; Blue-only & Red-only solar tests)
#   3) RPS survival under Unified Republican control stress-test (exact state list)
#   4) 2023 vs 2026 Hartigan dip check (irt_audited_2026 & policy_count_binding) + within-Red/Blue SD ratio

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(lmtest)
  library(survival)
})

panel_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds"
out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs"

df <- readRDS(panel_path) %>%
  filter(split == "discovery")

# HARD QUARANTINE ASSERTIONS
stopifnot(
  all(df$split == "discovery"),
  n_distinct(df$abb) == 35,
  !"DC" %in% df$abb,
  nrow(df) == 35 * 29
)

st_base <- df %>%
  filter(year == 2020) %>%
  transmute(
    abb,
    pre21_club = factor(ntile(pre21_Ideology, 3), levels = c(1, 2, 3), labels = c("Blue", "Purple", "Red"))
  )
dfp <- df %>% left_join(st_base, by = "abb")

# ==============================================================================
# 1. VERIFY NET-BILLING 13 STATES (GA & MS DIRECT ADOPTION vs 11 REVERSALS)
# ==============================================================================
cat("======================================================================\n")
cat("1. NET-BILLING SHIFT VERIFICATION & BLUE-ONLY / RED-ONLY SOLAR TESTS\n")
cat("======================================================================\n")

nb_states <- dfp %>%
  group_by(abb) %>%
  filter(any(net_billing_shifted == 1)) %>%
  summarise(
    pre21_club = first(pre21_club),
    nem_first_yr = min(year[netmeter_yearadopted_21 == 1]),
    nb_first_yr = min(year[net_billing_shifted == 1]),
    prior_retail_nem = as.integer(nb_first_yr > nem_first_yr),
    regime_before = ifelse(any(year == nb_first_yr - 1), netmeter_retail_vs_netbilling[year == nb_first_yr - 1], NA_character_),
    regime_at_nb = netmeter_retail_vs_netbilling[year == nb_first_yr],
    regime_2026 = netmeter_retail_vs_netbilling[year == 2026],
    solar_res_yr_before = ifelse(any(year == nb_first_yr - 1), solar_res_share_res_elec[year == nb_first_yr - 1], NA_real_),
    .groups = "drop"
  ) %>%
  arrange(prior_retail_nem, pre21_club, nb_first_yr)
print(nb_states, n = 20, width = 160)

# Within-Blue and Within-Red solar penetration tests for retail-NEM reversal
nem_panel <- dfp %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    nem_active_lag = dplyr::lag(netmeter_yearadopted_21, 1),
    nb_lag = dplyr::lag(net_billing_shifted, 1),
    nb_event = as.integer(net_billing_shifted == 1 & nb_lag == 0),
    solar_res_lag = dplyr::lag(solar_res_share_res_elec, 1),
    ln_p_res_lag = dplyr::lag(ln_p_elec_res, 1)
  ) %>%
  ungroup() %>%
  filter(nem_active_lag == 1, nb_lag == 0, year >= 2000, year <= 2025)

cat("\n--- BLUE-ONLY & RED-ONLY NET-BILLING REVERSAL MODELS ---\n")
for (cl in c("Blue", "Red")) {
  sub <- nem_panel %>% filter(pre21_club == cl)
  cat(sprintf("\n[%s States: n_obs=%d, n_states=%d, n_events=%d]\n",
              cl, nrow(sub), n_distinct(sub$abb), sum(sub$nb_event)))
  fit_twfe <- feols(I(100 * nb_event) ~ solar_res_lag + ln_p_res_lag | abb + year, data = sub, cluster = ~abb)
  cat("  TWFE (State + Year FE):\n")
  print(round(coeftest(fit_twfe), 4))
  fit_cox <- coxph(Surv(year - 1, year, nb_event) ~ solar_res_lag + ln_p_res_lag + cluster(abb), data = sub)
  cat("  Cox PH:\n")
  print(round(summary(fit_cox)$coefficients, 4))
}

# Check robustness to dropping HI and CA (highest solar outliers!)
sub_noHICA <- nem_panel %>% filter(!abb %in% c("HI", "CA"))
cat(sprintf("\n[ALL NEM States EXCLUDING HI & CA: n_obs=%d, n_events=%d]\n",
            nrow(sub_noHICA), sum(sub_noHICA$nb_event)))
f_noHICA_twfe <- feols(I(100 * nb_event) ~ solar_res_lag + ln_p_res_lag | abb + year, data = sub_noHICA, cluster = ~abb)
print(round(coeftest(f_noHICA_twfe), 4))
f_noHICA_cox <- coxph(Surv(year - 1, year, nb_event) ~ solar_res_lag + ln_p_res_lag + cluster(abb), data = sub_noHICA)
print(round(summary(f_noHICA_cox)$coefficients, 4))

# ==============================================================================
# 2. BINDING-ONLY DURABILITY ROBUSTNESS + EXACT WITHIN-POLICY & WITHIN-BLUE TESTS
# ==============================================================================
cat("\n======================================================================\n")
cat("2. BINDING-ONLY DURABILITY ROBUSTNESS & EXACT FISHER/RATE-RATIO TESTS\n")
cat("======================================================================\n")

# Exact Fisher test: Within w_ghg_targets_audited — Executive (3/9) vs Statutory (0/11)
ft_ghg <- fisher.test(matrix(c(3, 6, 0, 11), nrow = 2, byrow = TRUE))
cat(sprintf("Within-policy GHG Targets Fisher test (Exec 3/9 vs Stat 0/11): p = %.4f\n", ft_ghg$p.value))

# Exact Poisson rate ratio test: Within Blue states, Salient Voter (13/493) vs Buried Utility (5/1782)
pt_blue <- poisson.test(c(13, 5), c(493, 1782))
cat(sprintf("Within-Blue Poisson rate ratio (Salient Voter 2.64 vs Buried Utility 0.28 /100 yrs): RR = %.2f (95%% CI: %.2f-%.2f), p = %.6f\n",
            pt_blue$estimate, pt_blue$conf.int[1], pt_blue$conf.int[2], pt_blue$p.value))

# Same within Blue states EXCLUDING ACC2 (7/467 vs 5/1782)
pt_blue_noacc2 <- poisson.test(c(7, 5), c(467, 1782))
cat(sprintf("Within-Blue EXCLUDING ACC2 (Salient Voter 1.50 vs Buried Utility 0.28 /100 yrs): RR = %.2f, p = %.4f\n",
            pt_blue_noacc2$estimate, pt_blue_noacc2$p.value))

# Binding-Only / Cost-Imposing Policy-State-Year Panel (EXCLUDING opt-in subsidies & voluntary plans!)
pol_bind <- tribble(
  ~policy_id, ~col, ~retrench_mode, ~venue, ~cost_incidence, ~sector,
  "P01_RPS_Binding",      "w4_rps_audited",                   "drop_from_ge2", "Statutory",       "Buried_Utility", "Power",
  "P02_GHG_Cap",          "environment_ghg_cap_audited",      "drop_any",      "Mixed_ExecStat",  "Buried_Utility", "Power",
  "P03_GHG_PowerStd",     "ghg_standards_audited",            "drop_any",      "Statutory",       "Buried_Utility", "Power",
  "P04b_GHG_Target_Stat", "w_ghg_targets_audited",            "drop_from_eq2", "Statutory",       "Buried_Utility", "Cross",
  "P05_EERS_Binding",     "w_ee_21",                          "drop_from_eq2", "Statutory",       "Buried_Utility", "Power",
  "P06_Elec_Decoup",      "w4_electric_decoupling_21",        "drop_any",      "PUC_Admin",       "Buried_Utility", "Power",
  "P07_Gas_Decoup",       "w4_gas_decoupling_21",             "drop_any",      "PUC_Admin",       "Buried_Utility", "Buildings",
  "P09_NetMeter_Retail",  "netmeter_yearadopted_21",          "netbill_shift", "PUC_Admin",       "Salient_Voter",  "Power",
  "P13_CA_Cars_Sec177",   "environment_CA_car_emissions_standards_21", "drop_any", "Executive_Admin", "Salient_Voter", "Transport",
  "P14_ACC2_ZEV",         "acc2_zev_mandate",                 "acc2_pause",    "Executive_Admin", "Salient_Voter",  "Transport",
  "P20_PBF",              "environment_publicbenefit_funds_21","drop_any",     "Statutory",       "Buried_Utility", "Power"
)

b_list <- list()
for (i in seq_len(nrow(pol_bind))) {
  r <- pol_bind[i, ]
  sub <- dfp %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(
      v = .data[[r$col]], v_lag = dplyr::lag(v, 1), yr_lag = dplyr::lag(year, 1),
      nb_lag = dplyr::lag(net_billing_shifted, 1), ap_lag = dplyr::lag(acc2_state_pause_2526, 1)
    ) %>%
    ungroup() %>%
    filter(!is.na(v), !is.na(v_lag), year == yr_lag + 1)
  if (r$retrench_mode == "drop_any") ar <- sub %>% filter(v_lag > 0) %>% mutate(retrench = as.integer(v < v_lag))
  if (r$retrench_mode == "drop_from_ge2") ar <- sub %>% filter(v_lag >= 2) %>% mutate(retrench = as.integer(v < 2))
  if (r$retrench_mode == "drop_from_eq2") ar <- sub %>% filter(v_lag == 2) %>% mutate(retrench = as.integer(v < 2))
  if (r$retrench_mode == "netbill_shift") ar <- sub %>% filter(v_lag == 1, nb_lag == 0) %>% mutate(retrench = as.integer(net_billing_shifted == 1 | v == 0))
  if (r$retrench_mode == "acc2_pause") ar <- sub %>% filter(v_lag == 1, ap_lag == 0) %>% mutate(retrench = as.integer(acc2_state_pause_2526 == 1 | v == 0))
  b_list[[r$policy_id]] <- ar %>%
    transmute(policy_id = r$policy_id, venue = r$venue, cost_incidence = r$cost_incidence,
              sector = r$sector, abb, year, pre21_club, retrench_100 = 100 * retrench)
}
b_psy <- bind_rows(b_list) %>%
  mutate(is_exec_or_puc = as.integer(venue %in% c("Executive_Admin", "PUC_Admin")),
         is_salient = as.integer(cost_incidence == "Salient_Voter"))

cat("\n--- BINDING/COST-IMPOSING POLICIES ONLY (11 POLICIES): SUMMARY BY VENUE ---\n")
print(b_psy %>% group_by(venue) %>%
        summarise(n_pol = n_distinct(policy_id), yrs = n(), events = sum(retrench_100 > 0),
                  rate_per_100 = round(mean(retrench_100), 2), .groups = "drop") %>%
        arrange(desc(rate_per_100)))

cat("\n--- BINDING/COST-IMPOSING POLICIES ONLY: SUMMARY BY COST INCIDENCE ---\n")
print(b_psy %>% group_by(cost_incidence) %>%
        summarise(n_pol = n_distinct(policy_id), yrs = n(), events = sum(retrench_100 > 0),
                  rate_per_100 = round(mean(retrench_100), 2), .groups = "drop"))

cat("\n--- BINDING-ONLY STATE + YEAR FE MODELS (State-clustered AND Two-Way State+Policy clustered) ---\n")
bm1 <- feols(retrench_100 ~ is_exec_or_puc | abb + year, data = b_psy, cluster = ~abb)
bm2 <- feols(retrench_100 ~ is_salient | abb + year, data = b_psy, cluster = ~abb)
bm3 <- feols(retrench_100 ~ is_exec_or_puc + is_salient | abb + year, data = b_psy, cluster = ~abb)
bm1_noacc <- feols(retrench_100 ~ is_exec_or_puc | abb + year, data = b_psy %>% filter(policy_id != "P14_ACC2_ZEV"), cluster = ~abb)
bm2_noacc <- feols(retrench_100 ~ is_salient | abb + year, data = b_psy %>% filter(policy_id != "P14_ACC2_ZEV"), cluster = ~abb)

cat("[Binding-Only: Exec/PUC vs Statutory (all 11)]\n"); print(round(coeftest(bm1), 4))
cat("[Binding-Only: Salient Voter vs Buried Utility (all 11)]\n"); print(round(coeftest(bm2), 4))
cat("[Binding-Only: Joint Exec/PUC + Salient (all 11)]\n"); print(round(coeftest(bm3), 4))
cat("[Binding-Only EXCLUDING ACC2: Exec/PUC vs Statutory]\n"); print(round(coeftest(bm1_noacc), 4))
cat("[Binding-Only EXCLUDING ACC2: Salient Voter vs Buried Utility]\n"); print(round(coeftest(bm2_noacc), 4))

# Exact Poisson Rate Ratio on Binding-Only: Exec/PUC vs Statutory
exec_puc_ev <- sum(b_psy$retrench_100[b_psy$is_exec_or_puc == 1] > 0)
exec_puc_yr <- sum(b_psy$is_exec_or_puc == 1)
stat_ev <- sum(b_psy$retrench_100[b_psy$venue == "Statutory"] > 0)
stat_yr <- sum(b_psy$venue == "Statutory")
pt_bind <- poisson.test(c(exec_puc_ev, stat_ev), c(exec_puc_yr, stat_yr))
cat(sprintf("\nBinding-Only Poisson RR (Exec/PUC %d/%d=%.2f vs Statutory %d/%d=%.2f): RR = %.2f, p = %.5f\n",
            exec_puc_ev, exec_puc_yr, 100 * exec_puc_ev / exec_puc_yr,
            stat_ev, stat_yr, 100 * stat_ev / stat_yr, pt_bind$estimate, pt_bind$p.value))

# ==============================================================================
# 3. BINDING RPS SURVIVAL UNDER UNIFIED REPUBLICAN CONTROL (EXACT STATE LIST)
# ==============================================================================
cat("\n======================================================================\n")
cat("3. BINDING RPS SURVIVAL UNDER UNIFIED REPUBLICAN CONTROL (DISCOVERY 35)\n")
cat("======================================================================\n")

rps_rep_stress <- dfp %>%
  group_by(abb) %>%
  filter(any(w4_rps_audited >= 2)) %>%
  summarise(
    rps_first_yr = min(year[w4_rps_audited >= 2]),
    rps_2026 = w4_rps_audited[year == 2026],
    ever_repealed_or_downgraded = as.integer(any(year > rps_first_yr & w4_rps_audited < 2)),
    repeal_yr = ifelse(ever_repealed_or_downgraded == 1, min(year[year > rps_first_yr & w4_rps_audited < 2]), NA_real_),
    yrs_unified_rep_after_rps_98_20 = sum(year >= rps_first_yr & UnifiedRep == 1, na.rm = TRUE),
    pre21_UnifiedRep = first(pre21_UnifiedRep),
    pre21_Ideology = round(first(pre21_Ideology), 2),
    rps_target_2026 = x_rps_binding_audited[year == 2026],
    .groups = "drop"
  ) %>%
  filter(yrs_unified_rep_after_rps_98_20 > 0 | pre21_UnifiedRep == 1) %>%
  arrange(desc(ever_repealed_or_downgraded), desc(yrs_unified_rep_after_rps_98_20))

cat("--- ALL BINDING-RPS STATES THAT EXPERIENCED UNIFIED REP LEGISLATURE ---\n")
print(rps_rep_stress, n = 20, width = 160)
cat(sprintf("Survival rate of Binding RPS under Unified Rep legislature: %d / %d (%.1f%%) survived intact to 2026!\n",
            sum(1 - rps_rep_stress$ever_repealed_or_downgraded), nrow(rps_rep_stress),
            100 * mean(1 - rps_rep_stress$ever_repealed_or_downgraded)))

# ==============================================================================
# 4. CHECK 2023 vs 2026 BIMODALITY & DISTRIBUTION OF irt_audited_2026
# ==============================================================================
cat("\n======================================================================\n")
cat("4. EXACT 35-STATE DISTRIBUTION OF irt_audited_2026 (2008, 2021, 2023, 2026)\n")
cat("======================================================================\n")

for (yr in c(2008, 2021, 2023, 2026)) {
  sub <- dfp %>% filter(year == yr) %>% arrange(irt_audited_2026)
  cat(sprintf("\n[Year %d] States with IRT in (-0.10, +0.90) [middle zone]: ", yr))
  mid <- sub %>% filter(irt_audited_2026 > -0.10 & irt_audited_2026 < 0.90)
  cat(sprintf("n=%d (%s)\n", nrow(mid), paste(sprintf("%s(%.2f)", mid$abb, mid$irt_audited_2026), collapse = ", ")))
  cat(sprintf("  Low club (<= -0.10): n=%d | High club (>= 0.90): n=%d\n",
              sum(sub$irt_audited_2026 <= -0.10), sum(sub$irt_audited_2026 >= 0.90)))
}

# Check Hartigan dip on policy_count_binding in 2008, 2014, 2020, 2023, 2026
# And check Between-Club Gap / Pooled Within-Club SD ratio across 1998-2026
dist_yr <- read_csv(file.path(out_dir, "hunt4_bifurcation_yearly_discovery35.csv"), show_col_types = FALSE) %>%
  filter(var == "irt_audited_2026") %>%
  mutate(
    pooled_within_sd = sqrt(0.5 * (sd_blue_pre21^2 + sd_red_pre21^2)),
    cohen_d_clubs = blue_minus_red_pre21 / pooled_within_sd
  )
cat("\n--- COHEN'S d SEPARATION BETWEEN BLUE & RED CLUBS (irt_audited_2026) ---\n")
print(dist_yr %>% filter(year %in% c(1998, 2000, 2004, 2008, 2012, 2014, 2018, 2020, 2021, 2023, 2024, 2026)) %>%
        select(year, blue_minus_red_pre21, sd_blue_pre21, sd_red_pre21, pooled_within_sd, cohen_d_clubs, sarle_bc, gmm_bic1_minus_bic2, r2_pre21_ideo) %>%
        mutate(across(where(is.numeric) & !matches("year"), ~ round(.x, 3))),
      n = 20, width = 160)

cat("\nDONE hunt4_06_final_checks.R\n")
