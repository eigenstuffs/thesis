#!/usr/bin/env Rscript
# hunt2_06_deep_mechanisms.R
# STRICTLY Discovery 35 (split == "discovery").
# Surgical stress-tests & robustness checks on the 4 core discoveries:
#   1) NEM Rollback TWFE interaction (lag_log_solar_res x regulated) — horse race, LOSO (incl. drop HI+CA), strict_nb & net_billing_shifted
#   2) Closing the Feedback Loop: Event-study dynamics (sunab + LP-DiD) & LOSO of net-billing rollback on residential solar growth
#   3) EERS cuts in high-cost states (audit & LOSO)
#   4) Pass-through threshold sensitivity (>=2%, >=3%, >=5% compliance cost) in sunab & LP-DiD
#   5) Territory 3 Hollowing-Out LOSO + lbnl_ces_incremental_demand_gwh coverage audit

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
})

options(width = 160)

panel_raw <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds")
df <- panel_raw %>% filter(split == "discovery", abb != "DC")
rm(panel_raw)
stopifnot(n_distinct(df$abb) == 35, all(df$split == "discovery"), !("DC" %in% df$abb))

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs"

extract_fe <- function(mod, label) {
  ct <- coeftable(mod)
  tibble(model = label, term = rownames(ct), est = ct[, 1], se = ct[, 2],
         t_stat = ct[, 3], p_val = ct[, 4], n = mod$nobs,
         r2_within = tryCatch(fitstat(mod, "wr2")[[1]], error = function(e) NA_real_))
}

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
    left_retail_status = as.integer(!is.na(first_exit_any_yr) & year >= first_exit_any_yr),
    strict_nb_status = as.integer(!is.na(first_exit_nb_yr) & year >= first_exit_nb_yr),
    lag_solar_res = lag(solar_res_share_res_elec, 1),
    lag_log_solar_res = log1p(lag_solar_res),
    lag_solar_dist = lag(solar_dist_share_tot_elec, 1),
    lag_log_solar_dist = log1p(lag_solar_dist),
    lag_p_res = lag(electricityprice_res_real2024, 1),
    lag_decoupl = lag(w4_electric_decoupling_21, 1),
    lag_full_decoupl = as.integer(lag_decoupl == 3),
    lag_lram = as.integer(lag_decoupl == 2),
    regulated = as.integer(pre21_Dereg == 0),
    pure_rec_market = as.integer(abb %in% c("IL", "MA", "MD", "ME", "NJ", "OH", "PA", "RI")),
    non_rec_reg = as.integer(pure_rec_market == 0),
    red_state = as.integer(pre21_Ideology > 0),
    blue_state = as.integer(pre21_Ideology < 0),
    log_solar_res_bbtu = ifelse(!is.na(seds_SORCB) & seds_SORCB > 0, log(seds_SORCB), NA_real_),
    d_log_solar_res_bbtu = log_solar_res_bbtu - lag(log_solar_res_bbtu, 1),
    ln_ng_elec = ifelse(!is.na(seds_NGEID) & seds_NGEID > 0, log(seds_NGEID), NA_real_),
    rps_cost_full = case_when(
      !is.na(lbnl_rps_cost_pct_bill) ~ lbnl_rps_cost_pct_bill,
      x_rps_binding_audited == 0 & (is.na(lbnl_rps_target_pct) | lbnl_rps_target_pct == 0) ~ 0,
      TRUE ~ NA_real_
    ),
    lag_rps_cost_full = lag(rps_cost_full, 1),
    eers_active_lag = as.integer(lag(x_eers, 1) > 0),
    eers_cut = as.integer(eers_active_lag == 1 & d_eers < 0),
    exempt_load_clean = ifelse(lbnl_rps_target_pct > 0 & lbnl_rps_applicable_sales_gwh > 0,
                               1 - lbnl_rps_applicable_share, NA_real_),
    hollow_frac_raw = ifelse(x_rps_binding_audited > 0 & !is.na(lbnl_rps_effective_target_pct),
                             (x_rps_binding_audited - lbnl_rps_effective_target_pct) / x_rps_binding_audited, NA_real_)
  ) %>%
  ungroup()

ever_nem_states <- df %>%
  group_by(abb) %>%
  summarise(ev = any(netmeter_retail_vs_netbilling == "retail_nem", na.rm = TRUE), .groups = "drop") %>%
  filter(ev) %>% pull(abb)

nem_pan <- df %>% filter(year >= 2000, year <= 2025, abb %in% ever_nem_states)

cat("================================================================================\n")
cat("1. STRESS-TEST OF NEM ROLLBACK TWFE INTERACTION (lag_log_solar_res x regulated)\n")
cat("================================================================================\n")

m_hr1 <- feols(left_retail_status ~ lag_log_solar_res * regulated + lag_log_solar_res:red_state + lag_log_solar_res:lag_full_decoupl + lag_p_res + lag_full_decoupl | abb + year, data = nem_pan, cluster = ~abb)
m_hr2 <- feols(strict_nb_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = nem_pan, cluster = ~abb)
m_hr3 <- feols(strict_nb_status ~ lag_log_solar_res * regulated + lag_log_solar_res:red_state + lag_log_solar_res:lag_full_decoupl + lag_p_res + lag_full_decoupl | abb + year, data = nem_pan, cluster = ~abb)
m_hr4 <- feols(net_billing_shifted ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = nem_pan, cluster = ~abb)
m_hr5 <- feols(left_retail_status ~ lag_log_solar_res * non_rec_reg + lag_p_res + lag_full_decoupl | abb + year, data = nem_pan, cluster = ~abb)
m_hr6 <- feols(left_retail_status ~ lag_log_solar_dist * regulated + lag_p_res + lag_full_decoupl | abb + year, data = nem_pan, cluster = ~abb)
# Drop HI, drop CA, drop HI+CA!
m_noHI <- feols(left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = filter(nem_pan, abb != "HI"), cluster = ~abb)
m_noCA <- feols(left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = filter(nem_pan, abb != "CA"), cluster = ~abb)
m_noHICA <- feols(left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = filter(nem_pan, !(abb %in% c("HI", "CA"))), cluster = ~abb)
m_noHICA_nb <- feols(strict_nb_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = filter(nem_pan, !(abb %in% c("HI", "CA"))), cluster = ~abb)
# Also restrict to 2012-2025!
m_12_25 <- feols(left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = filter(nem_pan, year >= 2012), cluster = ~abb)
m_12_25_noHICA <- feols(left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = filter(nem_pan, year >= 2012, !(abb %in% c("HI", "CA"))), cluster = ~abb)
# Separate Regulated-only vs Deregulated-only TWFE!
m_reg_only <- feols(left_retail_status ~ lag_log_solar_res + lag_p_res + lag_full_decoupl | abb + year, data = filter(nem_pan, regulated == 1), cluster = ~abb)
m_reg_noHICA <- feols(left_retail_status ~ lag_log_solar_res + lag_p_res + lag_full_decoupl | abb + year, data = filter(nem_pan, regulated == 1, !(abb %in% c("HI", "CA"))), cluster = ~abb)
m_dereg_only <- feols(left_retail_status ~ lag_log_solar_res + lag_p_res + lag_full_decoupl | abb + year, data = filter(nem_pan, regulated == 0), cluster = ~abb)

nem_st_tbl <- bind_rows(
  extract_fe(m_hr1, "HR1_Left_FullHorseRace"),
  extract_fe(m_hr2, "HR2_StrictNB_Solar_x_Reg"),
  extract_fe(m_hr3, "HR3_StrictNB_FullHorseRace"),
  extract_fe(m_hr4, "HR4_NetBillShifted_Solar_x_Reg"),
  extract_fe(m_hr5, "HR5_Left_Solar_x_NonREC"),
  extract_fe(m_hr6, "HR6_Left_DistSolar_x_Reg"),
  extract_fe(m_noHI, "HR7_Left_noHI"),
  extract_fe(m_noCA, "HR8_Left_noCA"),
  extract_fe(m_noHICA, "HR9_Left_noHICA"),
  extract_fe(m_noHICA_nb, "HR10_StrictNB_noHICA"),
  extract_fe(m_12_25, "HR11_Left_2012_2025"),
  extract_fe(m_12_25_noHICA, "HR12_Left_2012_2025_noHICA"),
  extract_fe(m_reg_only, "HR13_RegOnly_TWFE"),
  extract_fe(m_reg_noHICA, "HR14_RegOnly_noHICA"),
  extract_fe(m_dereg_only, "HR15_DeregOnly_TWFE")
)
write_csv(nem_st_tbl, file.path(out_dir, "hunt2_nem_twfe_stresstest.csv"))
print(nem_st_tbl, n = 80)

# Full 13-state LOSO on m_hr2 (strict_nb_status ~ lag_log_solar_res * regulated) & H8d (left_retail_status)
exited_13 <- sort(unique(nem_pan$abb[!is.na(nem_pan$first_exit_any_yr)]))
loso_nem <- lapply(exited_13, function(st) {
  f1 <- feols(left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = filter(nem_pan, abb != st), cluster = ~abb)
  f2 <- feols(strict_nb_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = filter(nem_pan, abb != st), cluster = ~abb)
  tibble(
    dropped = st,
    left_int = coef(f1)["lag_log_solar_res:regulated"], left_p = pvalue(f1)["lag_log_solar_res:regulated"],
    nb_int = coef(f2)["lag_log_solar_res:regulated"], nb_p = pvalue(f2)["lag_log_solar_res:regulated"]
  )
}) %>% bind_rows()
cat("\n--- 13-State LOSO on lag_log_solar_res:regulated (TWFE) ---\n")
print(loso_nem, n = 15)

cat("\n================================================================================\n")
cat("2. CLOSING THE FEEDBACK LOOP: EVENT-STUDY & LOSO OF NEM ROLLBACK ON SOLAR GROWTH\n")
cat("================================================================================\n")
fb_df <- df %>%
  filter(year >= 2008, year <= 2024) %>%
  mutate(
    cohort_nb = ifelse(is.na(first_exit_nb_yr) | first_exit_nb_yr > 2024, 10000, first_exit_nb_yr),
    cohort_any = ifelse(is.na(first_exit_any_yr) | first_exit_any_yr > 2024, 10000, first_exit_any_yr),
    post_nb = as.integer(net_billing_shifted == 1 & !(abb %in% c("GA", "MS"))),
    post_any = as.integer(!is.na(first_exit_any_yr) & year >= first_exit_any_yr)
  )

# Sun-Abraham dynamic coefficients on d_log_solar_res_bbtu AND log_solar_res_bbtu (level!)
m_fb_g_nb  <- feols(d_log_solar_res_bbtu ~ sunab(cohort_nb, year, ref.p = -1) | abb + year, data = fb_df, cluster = ~abb)
m_fb_l_nb  <- feols(log_solar_res_bbtu ~ sunab(cohort_nb, year, ref.p = -1) | abb + year, data = fb_df, cluster = ~abb)
m_fb_g_any <- feols(d_log_solar_res_bbtu ~ sunab(cohort_any, year, ref.p = -1) | abb + year, data = fb_df, cluster = ~abb)
m_fb_l_any <- feols(log_solar_res_bbtu ~ sunab(cohort_any, year, ref.p = -1) | abb + year, data = fb_df, cluster = ~abb)

cat("Sun-Abraham ATTs on Residential Rooftop Solar (2008-2024):\n")
cat("Strict NB -> growth (d_log_SORCB): "); print(coeftable(summary(m_fb_g_nb, agg = "ATT")))
cat("Strict NB -> level  (log_SORCB):   "); print(coeftable(summary(m_fb_l_nb, agg = "ATT")))
cat("Any Exit  -> growth (d_log_SORCB): "); print(coeftable(summary(m_fb_g_any, agg = "ATT")))
cat("Any Exit  -> level  (log_SORCB):   "); print(coeftable(summary(m_fb_l_any, agg = "ATT")))

cat("\nDynamic Event-Time Coefs (-4 to +5) for Strict NB -> log_solar_res_bbtu (level) & d_log_solar_res_bbtu (growth):\n")
fb_dyn <- bind_rows(
  extract_fe(m_fb_l_nb, "NB_level_logSORCB"),
  extract_fe(m_fb_g_nb, "NB_growth_dlogSORCB")
) %>%
  mutate(rel_yr = as.numeric(gsub("year::", "", term))) %>%
  filter(rel_yr >= -4, rel_yr <= 5)
print(fb_dyn, n = 25)
write_csv(fb_dyn, file.path(out_dir, "hunt2_feedback_loop_solar_eventstudy.csv"))

# Clean LP-DiD on log_solar_res_bbtu (cumulative % impact h = -3..+4 relative to t-1!)
cat("\nClean LP-DiD on log(residential solar Btu) around Strict NB exit (h = -3..+4):\n")
lp_fb <- lapply(c(-3, -2, 0, 1, 2, 3, 4), function(h) {
  tmp <- fb_df %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(
      ev = as.integer(year == cohort_nb),
      dy = (if (h >= 0) lead(log_solar_res_bbtu, h) else lag(log_solar_res_bbtu, -h)) - lag(log_solar_res_bbtu, 1)
    ) %>%
    ungroup() %>%
    filter(!is.na(dy), ev == 1 | (cohort_nb > year + max(0, h)))
  m <- feols(dy ~ ev | year, data = tmp, cluster = ~abb)
  ct <- coeftable(m)
  tibble(h = h, est = ct["ev", 1], se = ct["ev", 2], p_val = ct["ev", 4], n = m$nobs, n_tr = sum(tmp$ev == 1))
}) %>% bind_rows()
print(lp_fb, n = 10)
write_csv(lp_fb, file.path(out_dir, "hunt2_feedback_loop_solar_lpdid.csv"))

# LOSO on TWFE feedback loop (d_log_solar_res_bbtu ~ post_nb)
cat("\nLOSO on TWFE post_nb -> d_log_solar_res_bbtu (dropping each <=2024 exiter):\n")
tr_nb24 <- sort(unique(fb_df$abb[fb_df$cohort_nb < 10000]))
loso_fb <- lapply(tr_nb24, function(st) {
  m <- feols(d_log_solar_res_bbtu ~ post_nb | abb + year, data = filter(fb_df, abb != st), cluster = ~abb)
  tibble(dropped = st, est = coef(m)["post_nb"], se = se(m)["post_nb"], p_val = pvalue(m)["post_nb"])
}) %>% bind_rows()
print(loso_fb, n = 15)

cat("\n================================================================================\n")
cat("3. AUDIT OF EERS CUTS IN HIGH-COST STATES (2015-2026)\n")
cat("================================================================================\n")
df %>%
  filter(year >= 2015, eers_cut == 1) %>%
  select(abb, year, x_eers, d_eers, lbnl_rps_cost_pct_bill_lag1, lag_rps_cost_full, lag_p_res, pre21_Ideology) %>%
  arrange(year, abb) %>%
  print(n = 40)

cat("\nHigh-cost threshold (>=5% of bill) -> EERS cut (TWFE 2015-2026, all 35 states & RPS states):\n")
p15 <- df %>% filter(year >= 2015) %>% mutate(cost_ge5 = as.integer(lag_rps_cost_full >= 5))
print(coeftable(feols(eers_cut ~ cost_ge5 | abb + year, data = p15, cluster = ~abb)))
print(coeftable(feols(d_eers ~ cost_ge5 | abb + year, data = p15, cluster = ~abb)))

cat("\n================================================================================\n")
cat("4. TERRITORY 1 PASS-THROUGH THRESHOLD SENSITIVITY (>=2%, >=3%, >=5% COST)\n")
cat("================================================================================\n")
for (thr in c(2, 3, 5)) {
  coh <- df %>%
    group_by(abb) %>%
    summarise(fc = suppressWarnings(min(year[!is.na(lbnl_rps_cost_pct_bill) & lbnl_rps_cost_pct_bill >= thr])), .groups = "drop") %>%
    mutate(fc = ifelse(is.infinite(fc), 10000, fc))
  n_tr_st <- sum(coh$fc < 10000)
  sub <- df %>% left_join(coh, by = "abb") %>% filter(year >= 2000, year <= 2024, !is.na(ln_ng_elec))
  mr <- summary(feols(ln_p_elec_res ~ sunab(fc, year, ref.p = -1) + ln_ng_elec | abb + year, data = sub, cluster = ~abb), agg = "ATT")
  mi <- summary(feols(ln_p_elec_ind ~ sunab(fc, year, ref.p = -1) + ln_ng_elec | abb + year, data = sub, cluster = ~abb), agg = "ATT")
  mt <- summary(feols(ln_res_ind_ratio ~ sunab(fc, year, ref.p = -1) + ln_ng_elec | abb + year, data = sub, cluster = ~abb), agg = "ATT")
  cat(sprintf("Threshold >= %d%% (%d treated states, w/ NG ctrl) | Res: %+.4f (p=%.2e) | Ind: %+.4f (p=%.3f) | Ratio: %+.4f (p=%.2e)\n",
              thr, n_tr_st,
              coeftable(mr)["ATT", 1], coeftable(mr)["ATT", 4],
              coeftable(mi)["ATT", 1], coeftable(mi)["ATT", 4],
              coeftable(mt)["ATT", 1], coeftable(mt)["ATT", 4]))
}

cat("\n================================================================================\n")
cat("5. TERRITORY 3 HOLLOWING-OUT LOSO & CES INCREMENTAL DEMAND COVERAGE\n")
cat("================================================================================\n")
rps_st <- read_csv(file.path(out_dir, "hunt2_territory3_rps_hollowing_states.csv"), show_col_types = FALSE)

cat("--- LOSO on Key Territory 3 Correlations ---\n")
t3_loso <- lapply(rps_st$abb, function(st) {
  sub <- filter(rps_st, abb != st)
  s1 <- filter(sub, !is.na(exempt_mature))
  tibble(
    dropped = st,
    r_ex_ideo = cor(s1$exempt_mature, s1$base_ideo),
    p_ex_ideo = cor.test(s1$exempt_mature, s1$base_ideo)$p.value,
    rho_ex_foss = cor(s1$exempt_mature, s1$base_fossil_pc, method = "spearman"),
    r_hol_rec = cor(sub$hollow_frac_raw_mat, sub$pure_rec),
    p_hol_rec = cor.test(sub$hollow_frac_raw_mat, sub$pure_rec)$p.value,
    r_hol_ideo = cor(sub$hollow_frac_raw_mat, sub$base_ideo),
    p_hol_ideo = cor.test(sub$hollow_frac_raw_mat, sub$base_ideo)$p.value
  )
}) %>% bind_rows()
print(t3_loso, n = 25)
write_csv(t3_loso, file.path(out_dir, "hunt2_territory3_loso.csv"))

cat("\n--- Non-zero lbnl_ces_incremental_demand_gwh on Discovery 35 ---\n")
df %>%
  filter(!is.na(lbnl_ces_incremental_demand_gwh), lbnl_ces_incremental_demand_gwh > 0) %>%
  select(abb, year, lbnl_ces_target_pct, lbnl_ces_incremental_demand_gwh, lbnl_rps_effective_target_pct, lbnl_rps_cost_pct_bill) %>%
  print(n = 30)

cat("\nDONE hunt2_06_deep_mechanisms.R\n")
