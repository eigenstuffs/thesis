#!/usr/bin/env Rscript
# hunt2_04_territory2_policy_backlash.R
# STRICTLY Discovery 35 (split == "discovery").
# Territory 2: Policy Feedback Reversal / Backlash Theory (Pierson/Stokes/Hacker 2015-2026)
#   2A) Net Metering -> Net Billing Rollback (Discrete-time Hazard, Cox PH, State+Year FE, Two-Path Test, Post-Rollback Solar Effect)
#   2B) RPS/EERS Slowdown, Freezes, Cuts, Repeals, d_irt, Gas Preemption & ACC II Pauses (2015-2026)
# STRICT FE DISCIPLINE: ONLY State + Year FE (| abb + year, cluster = ~abb) or Year FE in hazard models.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(survival)
})

options(width = 160)

panel_raw <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds")
df <- panel_raw %>% filter(split == "discovery", abb != "DC")
rm(panel_raw)
stopifnot(n_distinct(df$abb) == 35, all(df$split == "discovery"), !("DC" %in% df$abb))

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs"

extract_fe <- function(mod, label) {
  ct <- coeftable(mod)
  tibble(
    model = label,
    term = rownames(ct),
    est = ct[, 1],
    se = ct[, 2],
    t_stat = ct[, 3],
    p_val = ct[, 4],
    n = mod$nobs,
    r2_within = tryCatch(fitstat(mod, "wr2")[[1]], error = function(e) NA_real_)
  )
}

# Build lagged covariates cleanly within state
df <- df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    prev_nem = lag(netmeter_retail_vs_netbilling, 1),
    exit_any = as.integer(prev_nem == "retail_nem" & netmeter_retail_vs_netbilling != "retail_nem"),
    exit_strict_nb = as.integer(prev_nem == "retail_nem" & netmeter_retail_vs_netbilling %in% c("net_billing_dg_tariff", "mixed_nem_netbilling")),
    first_exit_any_yr = suppressWarnings(min(year[exit_any == 1], na.rm = TRUE)),
    first_exit_nb_yr = suppressWarnings(min(year[exit_strict_nb == 1], na.rm = TRUE)),
    first_exit_any_yr = ifelse(is.infinite(first_exit_any_yr), NA_real_, first_exit_any_yr),
    first_exit_nb_yr = ifelse(is.infinite(first_exit_nb_yr), NA_real_, first_exit_nb_yr),
    # Lagged solar & price & regulatory variables
    lag_solar_res = lag(solar_res_share_res_elec, 1),
    lag_solar_dist = lag(solar_dist_share_tot_elec, 1),
    lag_log_solar_res = log1p(lag_solar_res),
    lag_log_solar_dist = log1p(lag_solar_dist),
    lag_p_res = lag(electricityprice_res_real2024, 1),
    lag_ln_p_res = lag(ln_p_elec_res, 1),
    lag_d1_ln_p_res = lag(ln_p_elec_res, 1) - lag(ln_p_elec_res, 2),
    lag_d3_ln_p_res = lag(ln_p_elec_res, 1) - lag(ln_p_elec_res, 4),
    # Decoupling exact codes: 3 = Full decoupling, 2 = LRAM, 1 = PI only, 0 = None
    lag_decoupl = lag(w4_electric_decoupling_21, 1),
    lag_full_decoupl = as.integer(lag_decoupl == 3),
    lag_lram = as.integer(lag_decoupl == 2),
    lag_any_dec_lram = as.integer(lag_decoupl >= 2),
    # Vertically integrated regulated utility (NOT deregulated)
    regulated = as.integer(pre21_Dereg == 0),
    regulated_ever = as.integer(EverDeregulated == 0),
    # Partisanship (time-invariant pre21 for 1998-2026 full coverage + time-varying 1998-2020)
    red_state = as.integer(pre21_Ideology > 0),
    blue_state = as.integer(pre21_Ideology < 0),
    lag_ideo = lag(Ideology, 1),
    lag_unifrep = lag(UnifiedRep, 1),
    lag_cult_con = lag(mass_cult_con_est, 1),
    # RPS costs & shortfalls lagged
    rps_cost_full = case_when(
      !is.na(lbnl_rps_cost_pct_bill) ~ lbnl_rps_cost_pct_bill,
      x_rps_binding_audited == 0 & (is.na(lbnl_rps_target_pct) | lbnl_rps_target_pct == 0) ~ 0,
      TRUE ~ NA_real_
    ),
    lag_rps_cost_full = lag(rps_cost_full, 1),
    lag_shortfall = lag(rps_shortfall_pct, 1),
    # Distributed solar growth (for closing the feedback loop!)
    log_solar_res_bbtu = ifelse(!is.na(seds_SORCB) & seds_SORCB > 0, log(seds_SORCB), NA_real_),
    d_log_solar_res_bbtu = log_solar_res_bbtu - lag(log_solar_res_bbtu, 1),
    d_solar_res_share = solar_res_share_res_elec - lag(solar_res_share_res_elec, 1),
    # Policy retrenchment indicators
    rps_active_lag = as.integer(lag(x_rps_binding_audited, 1) > 0),
    rps_freeze_or_cut = as.integer(rps_active_lag == 1 & d_rps_binding <= 0),
    rps_cut = as.integer(rps_active_lag == 1 & d_rps_binding < -0.1),
    eers_active_lag = as.integer(lag(x_eers, 1) > 0),
    eers_cut = as.integer(eers_active_lag == 1 & d_eers < 0),
    # Ever left retail_nem indicator for TWFE panel
    left_retail_status = as.integer(!is.na(first_exit_any_yr) & year >= first_exit_any_yr),
    strict_nb_status = as.integer(!is.na(first_exit_nb_yr) & year >= first_exit_nb_yr)
  ) %>%
  ungroup()

cat("================================================================================\n")
cat("2A. NET METERING -> NET BILLING ROLLBACK: DESCRIPTIVES & POSITIVITY CHECK\n")
cat("================================================================================\n")

# Discrete-time survival risk set: on retail_nem at t-1, and not yet exited prior to year t
# Note: SEDS lag_solar_res exists through 2025 (captures ALL 13 exit events, latest in 2025!)
risk_any <- df %>%
  filter(
    year >= 2000, year <= 2025,
    prev_nem == "retail_nem",
    is.na(first_exit_any_yr) | year <= first_exit_any_yr
  )

risk_nb <- df %>%
  filter(
    year >= 2000, year <= 2025,
    prev_nem == "retail_nem",
    is.na(first_exit_nb_yr) | year <= first_exit_nb_yr
  )

cat(sprintf("Risk set (exit_any, 2000-2025): %d state-years, %d states, %d exits\n",
            nrow(risk_any), n_distinct(risk_any$abb), sum(risk_any$exit_any)))
cat(sprintf("Risk set (exit_strict_nb, 2000-2025): %d state-years, %d states, %d exits\n",
            nrow(risk_nb), n_distinct(risk_nb$abb), sum(risk_nb$exit_strict_nb)))

# Exact 2x2x2 Positivity & Hazard Rate table (post-2014 modern era 2015-2025, when ALL 13 exits occur!)
risk_15 <- risk_any %>% filter(year >= 2015)
cat("\n--- 2x2x2 Positivity & Hazard Table (2015-2025, ALL 13 Exits) ---\n")
pos_tbl <- risk_15 %>%
  mutate(
    market = ifelse(regulated == 1, "Regulated", "Dereg"),
    dec = ifelse(lag_full_decoupl == 1, "FullDecoupl(3)", "NoFullDecoupl(0-2)"),
    party = ifelse(red_state == 1, "Red", "Blue")
  ) %>%
  group_by(party, market, dec) %>%
  summarise(
    sy = n(),
    n_st = n_distinct(abb),
    exits_any = sum(exit_any),
    exits_nb = sum(exit_strict_nb),
    ann_haz_pct = 100 * mean(exit_any),
    med_solar_at_exit = if (sum(exit_any) > 0) median(lag_solar_res[exit_any == 1], na.rm = TRUE) else NA_real_,
    med_solar_risk = median(lag_solar_res, na.rm = TRUE),
    exit_states = paste(abb[exit_any == 1], year[exit_any == 1], sep = ":", collapse = ", "),
    .groups = "drop"
  )
print(pos_tbl, n = 20)
write_csv(pos_tbl, file.path(out_dir, "hunt2_nem_positivity_2015_2025.csv"))

# Exact comparison of Blue vs Red exiters (Two-Path Threshold Test!)
exits_13 <- risk_any %>% filter(exit_any == 1)
cat("\n--- TWO-PATH TEST: Solar Penetration & Price AT ROLLBACK (Blue vs Red Exiters) ---\n")
exits_13 %>%
  group_by(party = ifelse(red_state == 1, "Red", "Blue")) %>%
  summarise(
    n = n(),
    n_regulated = sum(regulated),
    n_full_decoupl = sum(lag_full_decoupl),
    min_solar = min(lag_solar_res),
    med_solar = median(lag_solar_res),
    mean_solar = mean(lag_solar_res),
    max_solar = max(lag_solar_res),
    med_p_res = median(lag_p_res),
    mean_p_res = mean(lag_p_res),
    .groups = "drop"
  ) %>% print()

wt_solar_party <- wilcox.test(lag_solar_res ~ red_state, data = exits_13, exact = TRUE)
wt_price_party <- wilcox.test(lag_p_res ~ red_state, data = exits_13, exact = TRUE)
wt_solar_dec   <- wilcox.test(lag_solar_res ~ lag_full_decoupl, data = exits_13, exact = TRUE)
cat(sprintf("Exact Wilcoxon rank-sum (Blue vs Red exiters) on lag_solar_res: W = %.1f, p = %.5f\n",
            wt_solar_party$statistic, wt_solar_party$p.value))
cat(sprintf("Exact Wilcoxon rank-sum (Blue vs Red exiters) on lag_p_res:     W = %.1f, p = %.5f\n",
            wt_price_party$statistic, wt_price_party$p.value))
cat(sprintf("Exact Wilcoxon rank-sum (FullDecoupl=3 vs 0-2 exiters) on lag_solar_res: W = %.1f, p = %.5f\n",
            wt_solar_dec$statistic, wt_solar_dec$p.value))

# Also check Regulated vs Deregulated among RED states specifically!
cat("\n--- Red States (ever retail_nem, N=20): Regulated vs Deregulated Rollback Rate ---\n")
red_st_tab <- df %>%
  filter(year == 2025, red_state == 1, abb %in% unique(risk_any$abb)) %>%
  mutate(ever_left = as.integer(!is.na(first_exit_any_yr)),
         ever_left_nb = as.integer(!is.na(first_exit_nb_yr)))
print(table(Regulated = red_st_tab$regulated, Left_Retail_NEM = red_st_tab$ever_left))
cat("Fisher exact p (Red Regulated vs Red Dereg -> Left Retail NEM):",
    fisher.test(table(red_st_tab$regulated, red_st_tab$ever_left))$p.value, "\n")

cat("\n================================================================================\n")
cat("2A-MODELS: DISCRETE-TIME HAZARD, COX PH & STATE+YEAR FE HORSE RACES\n")
cat("  Estimand: Annual hazard of exiting retail_nem (2012-2025 & 2000-2025 risk set)\n")
cat("================================================================================\n")

# Use 2012-2025 (and check 2000-2025 full risk set!)
risk_12 <- risk_any %>% filter(year >= 2012)
risk_nb_12 <- risk_nb %>% filter(year >= 2012)

nem_mods <- list(
  # Additive horse race (LPM with Year FE, clustered by state)
  list(name = "H1_Erosion_12_25", f = exit_any ~ lag_log_solar_res + lag_p_res + regulated + lag_full_decoupl | year, d = risk_12),
  list(name = "H2_Partisan_12_25", f = exit_any ~ pre21_Ideology | year, d = risk_12),
  list(name = "H3_HorseRace_12_25", f = exit_any ~ lag_log_solar_res + lag_p_res + regulated + lag_full_decoupl + pre21_Ideology | year, d = risk_12),
  list(name = "H3b_HorseRace_00_25", f = exit_any ~ lag_log_solar_res + lag_p_res + regulated + lag_full_decoupl + pre21_Ideology | year, d = risk_any),
  list(name = "H3c_StrictNB_12_25", f = exit_strict_nb ~ lag_log_solar_res + lag_p_res + regulated + lag_full_decoupl + pre21_Ideology | year, d = risk_nb_12),
  # Utility Revenue Erosion Interactions
  list(name = "H4a_Solar_x_Reg", f = exit_any ~ lag_log_solar_res * regulated + pre21_Ideology | year, d = risk_12),
  list(name = "H4b_Solar_x_FullDec", f = exit_any ~ lag_log_solar_res * lag_full_decoupl + regulated + pre21_Ideology | year, d = risk_12),
  list(name = "H4c_Reg_x_FullDec", f = exit_any ~ lag_log_solar_res + regulated * lag_full_decoupl + pre21_Ideology | year, d = risk_12),
  list(name = "H4d_Solar_x_Reg_x_NoDec", f = exit_any ~ lag_log_solar_res + I(regulated * (1 - lag_full_decoupl)) + lag_log_solar_res:I(regulated * (1 - lag_full_decoupl)) + pre21_Ideology | year, d = risk_12),
  # TWO-PATH THEORY: Blue states exit via high solar penetration; Red states exit via Regulated utility capture even at low solar!
  list(name = "H5a_TwoPath_Solar_x_Party", f = exit_any ~ lag_log_solar_res * blue_state + regulated + lag_full_decoupl | year, d = risk_12),
  list(name = "H5b_TwoPath_RedReg_BlueSolar", f = exit_any ~ red_state * regulated + blue_state:lag_log_solar_res + red_state:lag_log_solar_res | year, d = risk_12),
  list(name = "H5c_TwoPath_StrictNB", f = exit_strict_nb ~ red_state * regulated + blue_state:lag_log_solar_res + red_state:lag_log_solar_res | year, d = risk_nb_12),
  list(name = "H5d_TwoPath_00_25", f = exit_any ~ red_state * regulated + blue_state:lag_log_solar_res + red_state:lag_log_solar_res | year, d = risk_any),
  list(name = "H5e_TwoPath_DistSolar", f = exit_any ~ red_state * regulated + blue_state:lag_log_solar_dist + red_state:lag_log_solar_dist | year, d = risk_12),
  # Separate Blue vs Red subsamples!
  list(name = "H6a_BlueOnly_12_25", f = exit_any ~ lag_log_solar_res + lag_p_res + regulated + lag_full_decoupl | year, d = filter(risk_12, blue_state == 1)),
  list(name = "H6b_BlueOnly_SolarOnly", f = exit_any ~ lag_log_solar_res | year, d = filter(risk_12, blue_state == 1)),
  list(name = "H6c_RedOnly_12_25", f = exit_any ~ lag_log_solar_res + lag_p_res + regulated + lag_full_decoupl + lag_lram | year, d = filter(risk_12, red_state == 1)),
  list(name = "H6d_RedOnly_Reg_LRAM", f = exit_any ~ regulated + lag_lram + lag_full_decoupl | year, d = filter(risk_12, red_state == 1)),
  # Time-varying partisanship subsample (2000-2020, note only 4 exits by 2020!)
  list(name = "H7_TV_Partisan_00_20", f = exit_any ~ lag_log_solar_res + lag_p_res + regulated + lag_full_decoupl + lag_ideo + lag_unifrep | year, d = filter(risk_any, year <= 2020)),
  # Strict State + Year FE panel LPM (ever-retail-NEM states, 2000-2025)
  list(name = "H8a_TWFE_Status_Solar", f = left_retail_status ~ lag_log_solar_res + lag_p_res + lag_full_decoupl | abb + year,
       d = filter(df, year >= 2000, year <= 2025, abb %in% unique(risk_any$abb))),
  list(name = "H8b_TWFE_Status_TwoPath", f = left_retail_status ~ lag_log_solar_res * blue_state + lag_p_res + lag_full_decoupl | abb + year,
       d = filter(df, year >= 2000, year <= 2025, abb %in% unique(risk_any$abb))),
  list(name = "H8c_TWFE_StrictNB_TwoPath", f = strict_nb_status ~ lag_log_solar_res * blue_state + lag_p_res + lag_full_decoupl | abb + year,
       d = filter(df, year >= 2000, year <= 2025, abb %in% unique(risk_any$abb))),
  list(name = "H8d_TWFE_Status_Reg", f = left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year,
       d = filter(df, year >= 2000, year <= 2025, abb %in% unique(risk_any$abb)))
)

nem_tbl <- lapply(nem_mods, function(sp) {
  m <- feols(sp$f, data = sp$d, cluster = ~abb)
  extract_fe(m, sp$name)
}) %>% bind_rows()
write_csv(nem_tbl, file.path(out_dir, "hunt2_territory2_nem_hazard_models.csv"))
print(nem_tbl, n = 120)

# Cox Proportional Hazards survival model (time-varying covariates, clustered by state!)
cat("\n--- Cox Proportional Hazards Models (2000-2025, Time-Varying Covariates, Cluster = abb) ---\n")
cox_df <- risk_any %>%
  mutate(tstart = year - 1, tstop = year)
c1 <- coxph(Surv(tstart, tstop, exit_any) ~ lag_log_solar_res + lag_p_res + regulated + lag_full_decoupl + pre21_Ideology,
            data = cox_df, cluster = abb)
c2 <- coxph(Surv(tstart, tstop, exit_any) ~ lag_log_solar_res * blue_state + regulated + lag_full_decoupl,
            data = cox_df, cluster = abb)
c3 <- coxph(Surv(tstart, tstop, exit_strict_nb) ~ lag_log_solar_res * blue_state + regulated + lag_full_decoupl,
            data = risk_nb %>% mutate(tstart = year - 1, tstop = year), cluster = abb)
cat("Cox C1 (Additive Horse Race):\n"); print(summary(c1)$coefficients)
cat("Cox C2 (Two-Path Solar x Blue, any exit):\n"); print(summary(c2)$coefficients)
cat("Cox C3 (Two-Path Solar x Blue, strict net billing):\n"); print(summary(c3)$coefficients)

# LOSO check on Two-Path hazard (H5a & H5b) dropping HI and CA (the two extreme solar states!)
cat("\n--- Sensitivity of Two-Path Hazard to Dropping HI and/or CA ---\n")
for (drop_set in list(c("HI"), c("CA"), c("HI", "CA"))) {
  lbl <- paste(drop_set, collapse = "+")
  m_s <- feols(exit_any ~ red_state * regulated + blue_state:lag_log_solar_res + red_state:lag_log_solar_res | year,
               data = filter(risk_12, !(abb %in% drop_set)), cluster = ~abb)
  m_b <- feols(exit_any ~ lag_log_solar_res | year,
               data = filter(risk_12, blue_state == 1, !(abb %in% drop_set)), cluster = ~abb)
  cat(sprintf("Drop %s | H5b blue:solar = %.4f (p=%.4f), red*reg = %.4f (p=%.4f) | Blue-only solar = %.4f (p=%.4f)\n",
              lbl,
              coef(m_s)["blue_state:lag_log_solar_res"], pvalue(m_s)["blue_state:lag_log_solar_res"],
              coef(m_s)["red_state:regulated"], pvalue(m_s)["red_state:regulated"],
              coef(m_b)["lag_log_solar_res"], pvalue(m_b)["lag_log_solar_res"]))
}

# CLOSING THE FEEDBACK LOOP: Does exiting retail_nem actually slow distributed solar growth?
cat("\n--- CLOSING THE FEEDBACK LOOP: Effect of Net-Billing Rollback on Distributed Solar Growth (2008-2024) ---\n")
fb_df <- df %>%
  filter(year >= 2008, year <= 2024) %>%
  mutate(
    cohort_nb = ifelse(is.na(first_exit_nb_yr) | first_exit_nb_yr > 2024, 10000, first_exit_nb_yr),
    post_nb = as.integer(net_billing_shifted == 1 & !(abb %in% c("GA", "MS")))
  )
m_fb1 <- feols(d_log_solar_res_bbtu ~ post_nb | abb + year, data = fb_df, cluster = ~abb)
m_fb2 <- feols(d_solar_res_share ~ post_nb | abb + year, data = fb_df, cluster = ~abb)
m_fb3 <- feols(d_log_solar_res_bbtu ~ sunab(cohort_nb, year, ref.p = -1) | abb + year, data = fb_df, cluster = ~abb)
cat("TWFE post_nb on d_log(residential solar Btu):\n"); print(coeftable(m_fb1))
cat("TWFE post_nb on d(residential solar share of sales):\n"); print(coeftable(m_fb2))
cat("Sun-Abraham ATT on d_log(residential solar Btu) (cohorts <=2024: HI 15, VT 17, ME 18, UT 18, KY 21, IN 22, CA 23, AR 24, OR 24):\n")
print(coeftable(summary(m_fb3, agg = "ATT")))

cat("\n================================================================================\n")
cat("2B. RPS/EERS SLOWDOWN, FREEZES, CUTS, d_irt, GAS PREEMPTION & ACC II PAUSES\n")
cat("================================================================================\n")

# Panel TWFE tests (2008-2026 & 2015-2026)
p08 <- df %>% filter(year >= 2008, year <= 2026)
p15 <- df %>% filter(year >= 2015, year <= 2026)
p15_rps <- p15 %>% filter(rps_active_lag == 1)
p15_blue <- p15 %>% filter(blue_state == 1)

bl_specs <- list(
  # 1) Does lagged compliance cost slow d_rps_binding / d_lbnl_eff_rps / cause freeze?
  list(name = "BL_RPS_on_Cost_All08", f = d_rps_binding ~ lag_rps_cost_full | abb + year, d = p08),
  list(name = "BL_RPS_on_Cost_RPS15", f = d_rps_binding ~ lbnl_rps_cost_pct_bill_lag1 | abb + year, d = p15_rps),
  list(name = "BL_EffRPS_on_Cost_RPS15", f = d_lbnl_eff_rps ~ lbnl_rps_cost_pct_bill_lag1 | abb + year, d = p15_rps),
  list(name = "BL_Freeze_on_Cost_RPS15", f = rps_freeze_or_cut ~ lbnl_rps_cost_pct_bill_lag1 | abb + year, d = p15_rps),
  list(name = "BL_RPS_on_Shortfall_RPS15", f = d_rps_binding ~ lag_shortfall | abb + year, d = p15_rps),
  list(name = "BL_RPS_on_Pchg3_RPS15", f = d_rps_binding ~ lag_d3_ln_p_res | abb + year, d = p15_rps),
  list(name = "BL_Freeze_on_Pchg3_RPS15", f = rps_freeze_or_cut ~ lag_d3_ln_p_res | abb + year, d = p15_rps),
  # 2) EERS cuts / changes
  list(name = "BL_EERS_on_Cost_All08", f = d_eers ~ lag_rps_cost_full | abb + year, d = p08),
  list(name = "BL_EERS_on_Cost_RPS15", f = d_eers ~ lbnl_rps_cost_pct_bill_lag1 | abb + year, d = p15_rps),
  list(name = "BL_EERScut_on_Cost_15", f = eers_cut ~ lag_rps_cost_full | abb + year, d = p15),
  list(name = "BL_EERS_on_Pchg3_15", f = d_eers ~ lag_d3_ln_p_res | abb + year, d = p15),
  list(name = "BL_EERScut_on_Pchg3_15", f = eers_cut ~ lag_d3_ln_p_res | abb + year, d = p15),
  list(name = "BL_EERS_on_Cost_Blue15", f = d_eers ~ lbnl_rps_cost_pct_bill_lag1 | abb + year, d = p15_blue),
  # 3) Overall climate policy growth (d_irt) & binding count
  list(name = "BL_dIRT_on_Cost_All08", f = d_irt ~ lag_rps_cost_full | abb + year, d = p08),
  list(name = "BL_dIRT_on_Cost_All15", f = d_irt ~ lag_rps_cost_full | abb + year, d = p15),
  list(name = "BL_dIRT_on_Cost_RPS15", f = d_irt ~ lbnl_rps_cost_pct_bill_lag1 | abb + year, d = p15_rps),
  list(name = "BL_dIRT_on_Cost_Blue15", f = d_irt ~ lbnl_rps_cost_pct_bill_lag1 | abb + year, d = p15_blue),
  list(name = "BL_dIRT_on_Shortfall_15", f = d_irt ~ lag_shortfall | abb + year, d = p15_rps),
  list(name = "BL_dIRT_on_Pchg1_15", f = d_irt ~ lag_d1_ln_p_res | abb + year, d = p15),
  list(name = "BL_dIRT_on_Pchg3_15", f = d_irt ~ lag_d3_ln_p_res | abb + year, d = p15),
  list(name = "BL_dIRT_on_Pchg3_Blue15", f = d_irt ~ lag_d3_ln_p_res | abb + year, d = p15_blue),
  list(name = "BL_dIRT_on_Plevel_15", f = d_irt ~ lag_ln_p_res | abb + year, d = p15),
  list(name = "BL_dCnt_on_Cost_15", f = d_policy_count_binding ~ lag_rps_cost_full | abb + year, d = p15),
  list(name = "BL_dCnt_on_Pchg3_15", f = d_policy_count_binding ~ lag_d3_ln_p_res | abb + year, d = p15),
  # 4) Gas preemption adoption (backlash against building electrification!)
  list(name = "BL_GasPre_on_Pchg3_15", f = gas_preemption_audited ~ lag_d3_ln_p_res | abb + year, d = p15),
  list(name = "BL_GasPre_on_Cost_15", f = gas_preemption_audited ~ lag_rps_cost_full | abb + year, d = p15)
)

bl_tbl <- lapply(bl_specs, function(sp) {
  m <- feols(sp$f, data = sp$d, cluster = ~abb)
  extract_fe(m, sp$name)
}) %>% bind_rows()
write_csv(bl_tbl, file.path(out_dir, "hunt2_territory2_rps_eers_backlash.csv"))
print(bl_tbl, n = 50)

# Cross-sectional 2020-2026 slowdown test (does pre-2020 cost / price growth predict 2020-2026 d_irt / d_rps / d_eers?)
cat("\n--- Cross-Sectional 2020-2026 Slowdown Test (Discovery 35 & 16 Cost-Reporting States) ---\n")
cs_bl <- df %>%
  group_by(abb) %>%
  summarise(
    pre21_ideo = first(pre21_Ideology),
    irt_2020 = irt_audited_2026[year == 2020][1],
    d_irt_20_26 = irt_audited_2026[year == 2026][1] - irt_audited_2026[year == 2020][1],
    d_rps_20_26 = x_rps_binding_audited[year == 2026][1] - x_rps_binding_audited[year == 2020][1],
    d_eers_20_26 = x_eers[year == 2026][1] - x_eers[year == 2020][1],
    mean_cost_15_20 = mean(lbnl_rps_cost_pct_bill[year %in% 2015:2020], na.rm = TRUE),
    max_cost_15_20 = suppressWarnings(max(lbnl_rps_cost_pct_bill[year %in% 2015:2020], na.rm = TRUE)),
    p_res_2020 = electricityprice_res_real2024[year == 2020][1],
    d_ln_p_15_20 = log(electricityprice_res_real2024[year == 2020][1] / electricityprice_res_real2024[year == 2015][1]),
    d_ln_p_20_25 = log(electricityprice_res_real2024[year == 2025][1] / electricityprice_res_real2024[year == 2020][1]),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.infinite(.x) | is.nan(.x), NA_real_, .x)))

cat("All 35 states: d_irt_20_26 ~ pre21_ideo + p_res_2020 + d_ln_p_15_20:\n")
print(summary(lm(d_irt_20_26 ~ pre21_ideo + p_res_2020 + d_ln_p_15_20, data = cs_bl))$coefficients)
cat("15 states w/ 2015-2020 LBNL cost: d_irt_20_26 ~ pre21_ideo + mean_cost_15_20:\n")
print(summary(lm(d_irt_20_26 ~ pre21_ideo + mean_cost_15_20, data = cs_bl))$coefficients)
cat("15 states w/ 2015-2020 LBNL cost: d_eers_20_26 ~ pre21_ideo + mean_cost_15_20:\n")
print(summary(lm(d_eers_20_26 ~ pre21_ideo + mean_cost_15_20, data = cs_bl))$coefficients)

# Exact ACC II Pause 2025-2026 comparison (N = 9 ACC II adopters on Discovery 35!)
cat("\n--- ACC II State Pauses (2025-2026) among the 9 ACC II Adopters (Discovery 35) ---\n")
acc_df <- df %>%
  group_by(abb) %>%
  filter(any(acc2_zev_mandate == 1, na.rm = TRUE)) %>%
  summarise(
    paused = max(acc2_state_pause_2526, na.rm = TRUE),
    full_2035 = max(acc2_full_2035, na.rm = TRUE),
    pre21_ideo = first(pre21_Ideology),
    ever_dereg = first(EverDeregulated),
    urban_2020 = first(PctUrban_2020),
    cost_2024 = lbnl_rps_cost_pct_bill[year == 2024][1],
    mean_cost_21_24 = mean(lbnl_rps_cost_pct_bill[year %in% 2021:2024], na.rm = TRUE),
    max_sf_21_24 = suppressWarnings(max(rps_shortfall_pct[year %in% 2021:2024], na.rm = TRUE)),
    p_res_2024 = electricityprice_res_real2024[year == 2024][1],
    p_chg_20_24 = log(electricityprice_res_real2024[year == 2024][1] / electricityprice_res_real2024[year == 2020][1]),
    motorgas_pc_24 = exp(ln_motorgas_pc[year == 2024][1]),
    gastax_24 = z_gasoline_tax_real_cpi[year == 2024][1],
    d_irt_20_25 = irt_audited_2026[year == 2025][1] - irt_audited_2026[year == 2020][1],
    .groups = "drop"
  ) %>%
  arrange(desc(paused), abb)
print(acc_df, n = 15)
write_csv(acc_df, file.path(out_dir, "hunt2_acc2_pause_comparison.csv"))

for (v in c("pre21_ideo", "urban_2020", "mean_cost_21_24", "p_res_2024", "p_chg_20_24", "motorgas_pc_24")) {
  sub <- acc_df %>% filter(!is.na(.data[[v]]))
  wt <- suppressWarnings(wilcox.test(sub[[v]] ~ sub$paused))
  cat(sprintf("ACC II pause (N=%d) Wilcoxon on %-16s: med_pause=%.3f vs med_keep=%.3f | p=%.4f\n",
              nrow(sub), v, median(sub[[v]][sub$paused == 1]), median(sub[[v]][sub$paused == 0]), wt$p.value))
}

cat("\nDONE hunt2_04_territory2_policy_backlash.R\n")
