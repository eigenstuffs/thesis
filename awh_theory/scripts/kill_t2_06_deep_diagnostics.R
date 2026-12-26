#!/usr/bin/env Rscript
# kill_t2_06_deep_diagnostics.R
# Surgical follow-up diagnostics resolving the 4 exact loose ends:
#   1) Arm 1A: Decompose hollow_jc vs hollow_lbnl vs exempt_mature state-by-state + Full50+DC
#   2) Arm 1B: Proper aggregated 4-lead pre-trend F-test (agg="period") + JC-alt x_rps*import + pass-through sensemakr
#   3) Arm 2A: Full battery (HR, noHICA, 2012-25, LOSO, LORO, 1000-RI, sensemakr) on strict dgOnly vs left_retail/nbs + hazard JC-alt
#   4) Arm 2B: State-by-state pre vs post d_log_SORCB for all 15 exiters + proper agg="period" pre-trend F-test + High vs Low exiters

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(sensemakr)
})

options(width = 180)
set.seed(20260406)
cat("WD:", getwd(), "\n")

panel <- readRDS("awh_theory/data/theory_panel_1998_2026.rds")
out_dir <- "awh_theory/outputs"

div_to_reg <- c(
  "New England" = "Northeast", "Middle Atlantic" = "Northeast",
  "East North Central" = "Midwest", "West North Central" = "Midwest",
  "South Atlantic" = "South", "East South Central" = "South", "West South Central" = "South",
  "Mountain" = "West", "Pacific" = "West"
)

panel <- panel %>%
  arrange(abb, year) %>%
  mutate(region4 = unname(div_to_reg[as.character(CensusDivision)])) %>%
  group_by(abb) %>%
  mutate(
    gen_ipp_18_20 = mean(Gen_IPP_Share[year %in% 2018:2020], na.rm = TRUE),
    pure_rec = as.integer(!is.na(pre21_Dereg) & pre21_Dereg == 1 & gen_ipp_18_20 > 60),
    regulated = as.integer(pre21_Dereg == 0),
    base_gen_to_sales = mean(gen_to_sales[year %in% 1998:2006], na.rm = TRUE),
    base_net_import = 1 - base_gen_to_sales,
    ln_ng_elec = ifelse(!is.na(seds_NGEID) & seds_NGEID > 0, log(seds_NGEID), NA_real_)
  ) %>%
  ungroup() %>%
  mutate(
    x_rps_jc_alt = case_when(
      abb == "CA" & year == 2007 ~ 15.85, abb == "CA" & year == 2008 ~ 16.85, abb == "CA" & year == 2009 ~ 17.85,
      abb == "CO" & year >= 2007 & !is.na(lbnl_rps_target_pct) ~ lbnl_rps_target_pct,
      abb == "CT" & year == 2001 ~ 6.25, abb == "CT" & year == 2002 ~ 6.50, abb == "CT" & year == 2003 ~ 6.75,
      abb == "KS" & year == 2011 ~ 7.04, abb == "KS" & year == 2012 ~ 7.21, abb == "KS" & year == 2013 ~ 7.43, abb == "KS" & year == 2014 ~ 7.26,
      abb == "MA" & year == 2009 ~ 11.10, abb == "MA" & year == 2010 ~ 12.10, abb == "MA" & year == 2011 ~ 13.10,
      abb == "MA" & year == 2012 ~ 14.10, abb == "MA" & year == 2013 ~ 13.00, abb == "MA" & year == 2014 ~ 14.25,
      abb == "MA" & year == 2015 ~ 15.50, abb == "MA" & year == 2016 ~ 17.03, abb == "MA" & year == 2017 ~ 18.09,
      abb == "MA" & year == 2018 ~ 19.12, abb == "MA" & year == 2019 ~ 20.19, abb == "MA" & year == 2020 ~ 22.71,
      abb == "MA" & year == 2021 ~ 25.26, abb == "MA" & year == 2022 ~ 27.30, abb == "MA" & year == 2023 ~ 29.17,
      abb == "MA" & year == 2024 ~ 31.30, abb == "MA" & year == 2025 ~ 34.11, abb == "MA" & year == 2026 ~ 37.07,
      abb == "NM" & year %in% c(2009, 2010) ~ 6.0,
      abb == "NY" & year %in% c(2004, 2005) ~ 0,
      abb == "NY" & year >= 2006 & year <= 2016 & !is.na(lbnl_rps_target_pct) ~ lbnl_rps_target_pct,
      abb == "NY" & year %in% c(2025, 2026) ~ NA_real_,
      abb == "TX" & year == 2023 ~ 4.84, abb == "TX" & year == 2025 ~ 0.20,
      abb == "VA" & year == 2021 ~ 8.95, abb == "VA" & year == 2022 ~ 10.78, abb == "VA" & year == 2023 ~ 12.89,
      abb == "VA" & year == 2024 ~ 15.27, abb == "VA" & year == 2025 ~ 17.91, abb == "VA" & year == 2026 ~ 20.25,
      TRUE ~ x_rps_binding_audited
    )
  )

cat("================================================================================\n")
cat("1. ARM 1A DECOMPOSITION: WHY hollow_jc (-14.3 pp, p=0.0027) != hollow_lbnl (-7.9 pp, p=0.165)\n")
cat("================================================================================\n")
decomp_1a <- panel %>%
  filter(abb != "DC") %>%
  group_by(abb) %>%
  filter(any(x_rps_binding_audited > 0, na.rm = TRUE)) %>%
  mutate(
    first_rps_yr = min(year[x_rps_binding_audited > 0], na.rm = TRUE),
    mat = year >= first_rps_yr + 2,
    exempt_clean = ifelse(lbnl_rps_target_pct > 0 & lbnl_rps_applicable_sales_gwh > 0, 1 - lbnl_rps_applicable_share, NA_real_),
    h_jc   = ifelse(!is.na(x_rps_jc_alt) & x_rps_jc_alt > 0 & !is.na(lbnl_rps_effective_target_pct),
                    (x_rps_jc_alt - lbnl_rps_effective_target_pct) / x_rps_jc_alt, NA_real_),
    h_lbnl = ifelse(!is.na(lbnl_rps_target_pct) & lbnl_rps_target_pct > 0 & !is.na(lbnl_rps_effective_target_pct),
                    (lbnl_rps_target_pct - lbnl_rps_effective_target_pct) / lbnl_rps_target_pct, NA_real_),
    # Gap purely between x_rps_jc_alt and lbnl_rps_target_pct!
    nonload_gap = ifelse(!is.na(x_rps_jc_alt) & x_rps_jc_alt > 0 & !is.na(lbnl_rps_target_pct),
                         (x_rps_jc_alt - lbnl_rps_target_pct) / x_rps_jc_alt, NA_real_)
  ) %>%
  summarise(
    split = first(split), pure_rec = first(pure_rec), pre21_dereg = first(pre21_Dereg),
    exempt_mat = mean(exempt_clean[mat], na.rm = TRUE),
    h_lbnl_mat = mean(h_lbnl[mat], na.rm = TRUE),
    h_jc_mat   = mean(h_jc[mat], na.rm = TRUE),
    nonload_gap_mat = mean(nonload_gap[mat], na.rm = TRUE),
    diff_jc_minus_lbnl = h_jc_mat - h_lbnl_mat,
    mean_x_jc = mean(x_rps_jc_alt[mat & !is.na(h_jc)], na.rm = TRUE),
    mean_lbnl_tgt = mean(lbnl_rps_target_pct[mat & !is.na(h_jc)], na.rm = TRUE),
    mean_lbnl_eff = mean(lbnl_rps_effective_target_pct[mat & !is.na(h_jc)], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(abs(diff_jc_minus_lbnl)))

print(decomp_1a, n = 35)
write_csv(decomp_1a, file.path(out_dir, "kill_t2_06_arm1a_decomp.csv"))

cat("\nRegression of nonload_gap_mat (x_rps_jc_alt vs lbnl_rps_target_pct) on pure_rec:\n")
print(summary(lm(nonload_gap_mat ~ pure_rec, data = decomp_1a))$coefficients)
cat("Regression of nonload_gap_mat on pure_rec EXCLUDING KS:\n")
print(summary(lm(nonload_gap_mat ~ pure_rec, data = filter(decomp_1a, abb != "KS")))$coefficients)

# Check why NC, OR, NV, HI, AZ, MO, MN, WA, DE have nonload_gap_mat > 0.05!
cat("\nSample years (2015, 2020, 2024) for top nonload_gap states:\n")
panel %>%
  filter(abb %in% c("NC", "HI", "OR", "NV", "DE", "AZ", "MN", "WI", "IL", "KS", "CO"), year %in% c(2015, 2020, 2024)) %>%
  select(abb, pure_rec, year, x_rps_binding_audited, x_rps_jc_alt, lbnl_rps_target_pct, lbnl_rps_applicable_share, lbnl_rps_effective_target_pct) %>%
  print(n = 40)

# Full50 + DC check on Arm 1A (DC is pure_rec = 1, exempt = 0, hollow = 0)
cat("\nFull50 + DC (N=32) check on hollow_jc_raw_mat & exempt_mature ~ pure_rec:\n")
dc_row <- tibble(abb = "DC", pure_rec = 1L, exempt_mat = 0, h_lbnl_mat = 0, h_jc_mat = 0.0002)
d32 <- bind_rows(decomp_1a %>% select(abb, pure_rec, exempt_mat, h_lbnl_mat, h_jc_mat), dc_row)
for (y in c("exempt_mat", "h_lbnl_mat", "h_jc_mat")) {
  m <- lm(as.formula(paste(y, "~ pure_rec")), data = d32)
  cat(sprintf("Full50+DC %-12s ~ pure_rec: est = %+.4f, p = %.5f\n", y, coef(m)[2], summary(m)$coefficients[2,4]))
}

cat("\n================================================================================\n")
cat("2. ARM 1B: PROPER AGGREGATED PRE-TREND F-TESTS (agg='period') & JC-ALT COST MODEL\n")
cat("================================================================================\n")
# Test x_rps_jc_alt * base_net_import on lbnl_rps_cost_pct_bill
cost_50 <- panel %>% filter(abb != "DC", !is.na(lbnl_rps_cost_pct_bill))
m_jc_cost <- feols(lbnl_rps_cost_pct_bill ~ x_rps_jc_alt * base_net_import | abb + year, data = cost_50, cluster = ~abb)
m_jc_cost_noVA <- feols(lbnl_rps_cost_pct_bill ~ x_rps_jc_alt * base_net_import | abb + year, data = filter(cost_50, abb != "VA"), cluster = ~abb)
cat("x_rps_jc_alt * base_net_import (Full50):      "); print(coeftable(m_jc_cost))
cat("x_rps_jc_alt * base_net_import (Full50 noVA): "); print(coeftable(m_jc_cost_noVA))

# Proper aggregated 4-lead (-5..-2) pre-trend Wald test on sunab(first_cost3)
p50 <- panel %>% filter(abb != "DC")
cohorts <- p50 %>%
  group_by(abb) %>%
  summarise(first_cost3 = suppressWarnings(min(year[!is.na(lbnl_rps_cost_pct_bill) & lbnl_rps_cost_pct_bill >= 3])), .groups = "drop") %>%
  mutate(first_cost3 = ifelse(is.infinite(first_cost3), 10000, first_cost3))
es_50 <- p50 %>% left_join(cohorts, by = "abb") %>% filter(year >= 2000, year <= 2025)

proper_pretrend <- function(dat, yvar, coh_var, label, add_ng = FALSE) {
  d <- if (add_ng) filter(dat, year <= 2024, !is.na(ln_ng_elec)) else dat
  rhs <- paste0("sunab(", coh_var, ", year, ref.p = -1)", if (add_ng) " + ln_ng_elec" else "", " | abb + year")
  m <- feols(as.formula(paste(yvar, "~", rhs)), data = d, cluster = ~abb)
  ma <- summary(m, agg = "period")
  ct_p <- coeftable(ma)
  m_raw <- summary(m, agg = FALSE)
  b_raw <- m_raw$coefficients
  V_raw <- m_raw$cov.scaled
  ok <- !is.na(b_raw)
  b_raw <- b_raw[ok]; cn <- names(b_raw)
  V_raw <- V_raw[cn, cn, drop = FALSE]
  leads <- intersect(paste0("year::", c(-5, -4, -3, -2)), rownames(ct_p))
  W <- matrix(0, nrow = length(leads), ncol = length(cn), dimnames = list(leads, cn))
  d_ev <- d %>% filter(.data[[coh_var]] < 10000) %>% mutate(rel_y = year - .data[[coh_var]])
  for (ld in leads) {
    k <- as.numeric(sub("year::", "", ld))
    cols_k <- cn[grepl(paste0("^year::", k, ":cohort::"), cn)]
    if (length(cols_k) == 0) next
    cohs <- as.numeric(sub(paste0("^year::", k, ":cohort::"), "", cols_k))
    cnts <- vapply(cohs, function(g) sum(d_ev$rel_y == k & d_ev[[coh_var]] == g), numeric(1))
    if (sum(cnts) > 0) W[ld, cols_k] <- cnts / sum(cnts)
  }
  b_agg <- as.numeric(W %*% b_raw)
  V_agg <- W %*% V_raw %*% t(W)
  se_err <- max(abs(sqrt(diag(V_agg)) - ct_p[leads, 2]))
  w_stat <- tryCatch(as.numeric(t(b_agg) %*% solve(V_agg) %*% b_agg) / length(leads), error = function(e) NA_real_)
  G <- length(fixef(m)$abb)
  p_F <- pf(w_stat, df1 = length(leads), df2 = G - 1, lower.tail = FALSE)
  p_chi <- pchisq(w_stat * length(leads), df = length(leads), lower.tail = FALSE)
  names(b_agg) <- leads
  tibble(spec = label, outcome = yvar, n_leads = length(leads), se_check_err = se_err,
         lead_m5 = if ("year::-5" %in% leads) unname(b_agg["year::-5"]) else NA_real_,
         lead_m4 = if ("year::-4" %in% leads) unname(b_agg["year::-4"]) else NA_real_,
         lead_m3 = if ("year::-3" %in% leads) unname(b_agg["year::-3"]) else NA_real_,
         lead_m2 = if ("year::-2" %in% leads) unname(b_agg["year::-2"]) else NA_real_,
         F_stat = w_stat, F_p = p_F, chi2_p = p_chi)
}

pt_1b_pre <- bind_rows(
  proper_pretrend(filter(es_50, split == "discovery"), "ln_p_elec_res",    "first_cost3", "D35_c3"),
  proper_pretrend(filter(es_50, split == "holdout"),   "ln_p_elec_res",    "first_cost3", "H15_c3"),
  proper_pretrend(es_50,                               "ln_p_elec_res",    "first_cost3", "Full50_c3"),
  proper_pretrend(es_50,                               "ln_p_elec_ind",    "first_cost3", "Full50_c3"),
  proper_pretrend(es_50,                               "ln_res_ind_ratio", "first_cost3", "Full50_c3"),
  proper_pretrend(es_50,                               "ln_p_elec_res",    "first_cost3", "Full50_c3_NG", add_ng = TRUE),
  proper_pretrend(es_50,                               "ln_res_ind_ratio", "first_cost3", "Full50_c3_NG", add_ng = TRUE)
)
cat("\nPROPER 4-Lead Aggregated Pre-Trend F-Tests (Arm 1B >=3% Cost):\n")
print(pt_1b_pre)
write_csv(pt_1b_pre, file.path(out_dir, "kill_t2_06_arm1b_proper_pretrends.csv"))

# sensemakr on Full50 sunab(first_cost3) Res & Ratio (using cluster-dof conservative on ATT t-stat)
m_res_att <- coeftable(summary(feols(ln_p_elec_res ~ sunab(first_cost3, year, ref.p = -1) | abb + year, data = es_50, cluster = ~abb), agg = "ATT"))
m_rat_att <- coeftable(summary(feols(ln_res_ind_ratio ~ sunab(first_cost3, year, ref.p = -1) | abb + year, data = es_50, cluster = ~abb), agg = "ATT"))
m_res_ng  <- coeftable(summary(feols(ln_p_elec_res ~ sunab(first_cost3, year, ref.p = -1) + ln_ng_elec | abb + year, data = filter(es_50, year <= 2024, !is.na(ln_ng_elec)), cluster = ~abb), agg = "ATT"))
for (item in list(list("Full50_sunab_Res", m_res_att[1,3]), list("Full50_sunab_Res_NG", m_res_ng[1,3]), list("Full50_sunab_Ratio", m_rat_att[1,3]))) {
  cat(sprintf("sensemakr %-22s: t=%.3f | partial_r2=%.4f | RV_q1=%.4f | RV_qa05=%.4f\n",
              item[[1]], item[[2]],
              partial_r2(t_statistic = item[[2]], dof = 49),
              robustness_value(t_statistic = item[[2]], dof = 49, q = 1, alpha = 1),
              robustness_value(t_statistic = item[[2]], dof = 49, q = 1, alpha = 0.05)))
}

cat("\n================================================================================\n")
cat("3. ARM 2A: FULL STRESS-TEST OF STRICT dgOnly (FULL NET BILLING ABOLITION) & JC HAZARD\n")
cat("================================================================================\n")
p50_nem <- p50 %>%
  group_by(abb) %>%
  mutate(
    prev_nem = lag(netmeter_retail_vs_netbilling, 1),
    exit_dg_only = as.integer(prev_nem == "retail_nem" & netmeter_retail_vs_netbilling == "net_billing_dg_tariff"),
    first_exit_dg_yr = suppressWarnings(min(year[exit_dg_only == 1], na.rm = TRUE)),
    first_exit_dg_yr = ifelse(is.infinite(first_exit_dg_yr), NA_real_, first_exit_dg_yr),
    dg_only_status = as.integer(!is.na(first_exit_dg_yr) & year >= first_exit_dg_yr),
    cur_dg_only = as.integer(netmeter_retail_vs_netbilling == "net_billing_dg_tariff" & !is.na(first_exit_dg_yr) & year >= first_exit_dg_yr),
    lag_solar_res = lag(solar_res_share_res_elec, 1),
    lag_log_solar_res = log1p(lag_solar_res),
    lag_p_res = lag(electricityprice_res_real2024, 1),
    lag_full_decoupl = as.integer(lag(w4_electric_decoupling_21, 1) == 3),
    red_state = as.integer(pre21_Ideology > 0),
    non_pure_rec = as.integer(pure_rec == 0)
  ) %>%
  ungroup()

ever_nem <- p50_nem %>% group_by(abb) %>% summarise(ev = any(netmeter_retail_vs_netbilling == "retail_nem", na.rm = TRUE), .groups = "drop") %>% filter(ev) %>% pull(abb)
nem50 <- p50_nem %>% filter(year >= 2000, year <= 2025, abb %in% ever_nem)

dg_specs <- list(
  list("DG_Full50_base",        dg_only_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, nem50),
  list("DG_Full50_cur_noMENV",  cur_dg_only ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, nem50),
  list("DG_Full50_HorseRace",   dg_only_status ~ lag_log_solar_res * regulated + lag_log_solar_res:red_state + lag_log_solar_res:lag_full_decoupl + lag_p_res + lag_full_decoupl | abb + year, nem50),
  list("DG_Full50_noHICA",      dg_only_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, filter(nem50, !(abb %in% c("HI","CA")))),
  list("DG_Full50_HR_noHICA",   dg_only_status ~ lag_log_solar_res * regulated + lag_log_solar_res:red_state + lag_log_solar_res:lag_full_decoupl + lag_p_res + lag_full_decoupl | abb + year, filter(nem50, !(abb %in% c("HI","CA")))),
  list("DG_Full50_2012_2025",   dg_only_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, filter(nem50, year >= 2012)),
  list("DG_Full50_12_25_noHICA",dg_only_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, filter(nem50, year >= 2012, !(abb %in% c("HI","CA")))),
  list("DG_Full50_LINEAR",      dg_only_status ~ lag_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, nem50),
  list("DG_Full50_nonPureREC",  dg_only_status ~ lag_log_solar_res * non_pure_rec + lag_p_res + lag_full_decoupl | abb + year, nem50),
  list("DG_H15_nonPureREC",     dg_only_status ~ lag_log_solar_res * non_pure_rec + lag_p_res + lag_full_decoupl | abb + year, filter(nem50, split == "holdout"))
)
dg_tbl <- lapply(dg_specs, function(sp) {
  m <- feols(sp[[2]], data = sp[[3]], cluster = ~abb)
  ct <- coeftable(m)
  r <- ct[grepl(":", rownames(ct)) & grepl("regulated|non_pure_rec", rownames(ct)), , drop = FALSE]
  tibble(spec = sp[[1]], term = rownames(r)[1], est = r[1,1], se = r[1,2], t = r[1,3], p = r[1,4], n = m$nobs)
}) %>% bind_rows()
print(dg_tbl)
write_csv(dg_tbl, file.path(out_dir, "kill_t2_06_arm2a_dgonly_checks.csv"))

# DG-only LORO, LOSO, and 1000-perm RI
loso_dg <- lapply(sort(unique(nem50$abb)), function(st) {
  m <- feols(dg_only_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = filter(nem50, abb != st), cluster = ~abb)
  tibble(dropped = st, est = coef(m)["lag_log_solar_res:regulated"], p = pvalue(m)["lag_log_solar_res:regulated"])
}) %>% bind_rows()
cat(sprintf("DG-only LOSO (43 st): est=[%.4f, %.4f] | p<0.05 in %d/43 | worst: %s (p=%.4f)\n",
            min(loso_dg$est), max(loso_dg$est), sum(loso_dg$p < 0.05), loso_dg$dropped[which.max(loso_dg$p)], max(loso_dg$p)))

loro_dg <- lapply(c("Northeast", "Midwest", "South", "West"), function(reg) {
  m <- feols(dg_only_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = filter(nem50, region4 != reg), cluster = ~abb)
  tibble(dropped_region = reg, est = coef(m)["lag_log_solar_res:regulated"], p = pvalue(m)["lag_log_solar_res:regulated"])
}) %>% bind_rows()
cat("DG-only 4-Region LORO:\n"); print(loro_dg)

# 1000-perm RI for dg_only_status
st_dg <- nem50 %>% distinct(abb, regulated)
idx_dg <- match(nem50$abb, st_dg$abb)
obs_dg <- coef(feols(dg_only_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = nem50, warn = FALSE, notes = FALSE))["lag_log_solar_res:regulated"]
B <- 1000; rv_dg <- numeric(B)
for (b in seq_len(B)) {
  nem50$p_int <- nem50$lag_log_solar_res * sample(st_dg$regulated)[idx_dg]
  rv_dg[b] <- coef(feols(dg_only_status ~ lag_log_solar_res + p_int + lag_p_res + lag_full_decoupl | abb + year, data = nem50, warn = FALSE, notes = FALSE))["p_int"]
}
cat(sprintf("DG-only 1000-Perm RI: obs = %+.4f | RI two-sided p = %.4f\n", obs_dg, (sum(abs(rv_dg) >= abs(obs_dg)) + 1)/(B+1)))

cat("\n================================================================================\n")
cat("4. ARM 2B: STATE-BY-STATE HOLDOUT 15 AUDIT, PROPER PRE-TRENDS & HIGH VS LOW EXITERS\n")
cat("================================================================================\n")
fb_50 <- p50 %>%
  group_by(abb) %>%
  mutate(
    prev_nem = lag(netmeter_retail_vs_netbilling, 1),
    exit_nb = as.integer(prev_nem == "retail_nem" & netmeter_retail_vs_netbilling %in% c("net_billing_dg_tariff", "mixed_nem_netbilling")),
    first_exit_nb_yr = suppressWarnings(min(year[exit_nb == 1], na.rm = TRUE)),
    first_exit_nb_yr = ifelse(is.infinite(first_exit_nb_yr), NA_real_, first_exit_nb_yr),
    log_SORCB = ifelse(!is.na(seds_SORCB) & seds_SORCB > 0, log(seds_SORCB), NA_real_),
    d_log_SORCB = log_SORCB - lag(log_SORCB, 1),
    solar_share = solar_res_share_res_elec,
    lag_solar_share = lag(solar_share, 1)
  ) %>%
  ungroup() %>%
  filter(year >= 2008, year <= 2024) %>%
  mutate(cohort_nb = ifelse(is.na(first_exit_nb_yr) | first_exit_nb_yr > 2024, 10000, first_exit_nb_yr))

# State-by-state pre (t-3..t-1) vs post (t..t+3) raw growth & year-demeaned growth for ALL 15 exiters!
yr_means <- fb_50 %>% filter(cohort_nb == 10000) %>% group_by(year) %>% summarise(ctrl_g = mean(d_log_SORCB, na.rm = TRUE), .groups = "drop")
st_audit_2b <- fb_50 %>%
  left_join(yr_means, by = "year") %>%
  mutate(excess_g = d_log_SORCB - ctrl_g) %>%
  filter(cohort_nb < 10000) %>%
  group_by(abb, split, cohort_nb) %>%
  summarise(
    exit_type = netmeter_retail_vs_netbilling[year == cohort_nb][1],
    next_yr_type = netmeter_retail_vs_netbilling[year == min(2024, cohort_nb + 1)][1],
    solar_m1 = round(solar_share[year == cohort_nb - 1][1], 2),
    pre_g_raw  = round(mean(d_log_SORCB[year %in% (cohort_nb - 3):(cohort_nb - 1)], na.rm = TRUE), 3),
    post_g_raw = round(mean(d_log_SORCB[year %in% cohort_nb:min(2024, cohort_nb + 3)], na.rm = TRUE), 3),
    pre_g_exc  = round(mean(excess_g[year %in% (cohort_nb - 3):(cohort_nb - 1)], na.rm = TRUE), 3),
    post_g_exc = round(mean(excess_g[year %in% cohort_nb:min(2024, cohort_nb + 3)], na.rm = TRUE), 3),
    did_exc    = round(post_g_exc - pre_g_exc, 3),
    .groups = "drop"
  ) %>%
  arrange(split, cohort_nb)
print(st_audit_2b, n = 20)
write_csv(st_audit_2b, file.path(out_dir, "kill_t2_06_arm2b_exiter_trajectories.csv"))

# Proper 4-lead aggregated pre-trend F-tests for Arm 2B!
pt_2b_pre <- bind_rows(
  proper_pretrend(filter(fb_50, split == "discovery"), "log_SORCB",   "cohort_nb", "D35_NB"),
  proper_pretrend(filter(fb_50, split == "holdout"),   "log_SORCB",   "cohort_nb", "H15_NB"),
  proper_pretrend(fb_50,                               "log_SORCB",   "cohort_nb", "Full50_NB"),
  proper_pretrend(filter(fb_50, split == "discovery"), "d_log_SORCB", "cohort_nb", "D35_NB"),
  proper_pretrend(filter(fb_50, split == "holdout"),   "d_log_SORCB", "cohort_nb", "H15_NB"),
  proper_pretrend(fb_50,                               "d_log_SORCB", "cohort_nb", "Full50_NB")
)
cat("\nPROPER 4-Lead Aggregated Pre-Trend F-Tests (Arm 2B Solar Feedback):\n")
print(pt_2b_pre)
write_csv(pt_2b_pre, file.path(out_dir, "kill_t2_06_arm2b_proper_pretrends.csv"))

# High vs Low solar exiter TWFE exact printout + S-curve residual TWFE/sunab printout
fb_50 <- fb_50 %>%
  group_by(abb) %>%
  mutate(
    solar_at_exit = if (first(cohort_nb) < 10000) lag_solar_share[year == first(cohort_nb)][1] else NA_real_,
    lag_log_SORCB = lag(log_SORCB, 1),
    lag_log_solar_share = ifelse(!is.na(lag_solar_share) & lag_solar_share > 0, log(lag_solar_share), NA_real_)
  ) %>%
  ungroup() %>%
  mutate(
    post_nb_abs = as.integer(cohort_nb < 10000 & year >= cohort_nb),
    post_nb_high = post_nb_abs * as.integer(!is.na(solar_at_exit) & solar_at_exit >= 2.5),
    post_nb_low  = post_nb_abs * as.integer(!is.na(solar_at_exit) & solar_at_exit < 2.5),
    post_nb_cur = as.integer(net_billing_shifted == 1 & !(abb %in% c("GA", "MS")))
  )

cat("\nHigh-Solar (>=2.5% at exit) vs Low-Solar Preemptive (<2.5% at exit) Exiters (Full 50):\n")
cat("1) d_log_SORCB no sat ctrl:\n"); print(coeftable(feols(d_log_SORCB ~ post_nb_high + post_nb_low | abb + year, data = fb_50, cluster = ~abb)))
cat("2) d_log_SORCB w/ lag_log_share + lag_log_SORCB:\n"); print(coeftable(feols(d_log_SORCB ~ post_nb_high + post_nb_low + lag_log_solar_share + lag_log_SORCB | abb + year, data = fb_50, cluster = ~abb)))
cat("3) d_log_SORCB w/ quadratic lag_solar_share:\n"); print(coeftable(feols(d_log_SORCB ~ post_nb_high + post_nb_low + lag_solar_share + I(lag_solar_share^2) | abb + year, data = fb_50, cluster = ~abb)))

# Also check Holdout 15 strict DG-only (AZ, MI, LA) vs Mixed (NV, NH, NY)!
h15_fb <- fb_50 %>% filter(split == "holdout") %>%
  mutate(
    post_h15_dg  = as.integer(abb %in% c("AZ", "MI", "LA") & year >= cohort_nb),
    post_h15_mix = as.integer(abb %in% c("NV", "NH", "NY") & year >= cohort_nb)
  )
cat("\nHoldout 15 Split: Strict DG Tariff (AZ, MI, LA) vs Mixed/Restored (NV, NH, NY):\n")
cat("d_log_SORCB:\n"); print(coeftable(feols(d_log_SORCB ~ post_h15_dg + post_h15_mix | abb + year, data = h15_fb, cluster = ~abb)))
cat("log_SORCB:\n");   print(coeftable(feols(log_SORCB   ~ post_h15_dg + post_h15_mix | abb + year, data = h15_fb, cluster = ~abb)))

# S-curve residual TWFE & sunab ATT exact printout
never_df <- fb_50 %>% filter(cohort_nb == 10000, !is.na(d_log_SORCB), !is.na(lag_log_solar_share), !is.na(lag_log_SORCB))
m_sc <- feols(d_log_SORCB ~ lag_log_solar_share + lag_solar_share + I(lag_solar_share^2) + lag_log_SORCB | year, data = never_df)
fb_sc <- fb_50 %>% filter(!is.na(d_log_SORCB), !is.na(lag_log_solar_share), !is.na(lag_log_SORCB)) %>%
  mutate(resid_sc = d_log_SORCB - predict(m_sc, newdata = .))
cat("\nOut-of-sample S-Curve Residual TWFE (post_nb_cur):\n")
print(coeftable(feols(resid_sc ~ post_nb_cur | abb + year, data = fb_sc, cluster = ~abb)))
cat("Out-of-sample S-Curve Residual sunab ATT:\n")
print(coeftable(summary(feols(resid_sc ~ sunab(cohort_nb, year, ref.p = -1) | abb + year, data = fb_sc, cluster = ~abb), agg = "ATT")))

cat("\nDONE kill_t2_06_deep_diagnostics.R\n")
