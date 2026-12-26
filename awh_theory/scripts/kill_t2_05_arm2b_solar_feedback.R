#!/usr/bin/env Rscript
# kill_t2_05_arm2b_solar_feedback.R
# Hostile Reviewer 2 Kill-Test of Candidate Theory 2, Arm 2B:
# "Closing the Negative Feedback Loop (NEM Rollback -> Subsequent Rooftop Solar Collapse)"
# BRUTAL MEAN-REVERSION / LOGISTIC S-CURVE SATURATION ATTACK!
# STRICT FE DISCIPLINE: ONLY State + Year FE (| abb + year, cluster = ~abb), clean sunab & LP-DiD.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(sensemakr)
})

options(width = 180)
set.seed(20260404)
cat("WD:", getwd(), "\n")

panel <- readRDS("awh_theory/data/theory_panel_1998_2026.rds")
out_dir <- "awh_theory/outputs"

div_to_reg <- c(
  "New England" = "Northeast", "Middle Atlantic" = "Northeast",
  "East North Central" = "Midwest", "West North Central" = "Midwest",
  "South Atlantic" = "South", "East South Central" = "South", "West South Central" = "South",
  "Mountain" = "West", "Pacific" = "West"
)

p50 <- panel %>%
  filter(abb != "DC") %>%
  arrange(abb, year) %>%
  mutate(region4 = unname(div_to_reg[as.character(CensusDivision)])) %>%
  group_by(abb) %>%
  mutate(
    prev_nem = lag(netmeter_retail_vs_netbilling, 1),
    exit_any = as.integer(prev_nem == "retail_nem" & netmeter_retail_vs_netbilling != "retail_nem"),
    exit_strict_nb = as.integer(prev_nem == "retail_nem" & netmeter_retail_vs_netbilling %in% c("net_billing_dg_tariff", "mixed_nem_netbilling")),
    exit_dg_only = as.integer(prev_nem == "retail_nem" & netmeter_retail_vs_netbilling == "net_billing_dg_tariff"),
    first_exit_any_yr = suppressWarnings(min(year[exit_any == 1], na.rm = TRUE)),
    first_exit_nb_yr  = suppressWarnings(min(year[exit_strict_nb == 1], na.rm = TRUE)),
    first_exit_dg_yr  = suppressWarnings(min(year[exit_dg_only == 1], na.rm = TRUE)),
    first_exit_any_yr = ifelse(is.infinite(first_exit_any_yr), NA_real_, first_exit_any_yr),
    first_exit_nb_yr  = ifelse(is.infinite(first_exit_nb_yr),  NA_real_, first_exit_nb_yr),
    first_exit_dg_yr  = ifelse(is.infinite(first_exit_dg_yr),  NA_real_, first_exit_dg_yr),
    # Outcomes
    log_SORCB = ifelse(!is.na(seds_SORCB) & seds_SORCB > 0, log(seds_SORCB), NA_real_),
    d_log_SORCB = log_SORCB - lag(log_SORCB, 1),
    log_solar_pc = ifelse(!is.na(seds_SORCB) & seds_SORCB > 0 & pop > 0, log(seds_SORCB / pop), NA_real_),
    d_log_solar_pc = log_solar_pc - lag(log_solar_pc, 1),
    solar_share = solar_res_share_res_elec,
    d_solar_share = solar_share - lag(solar_share, 1),
    log_solar_share = ifelse(!is.na(solar_share) & solar_share > 0, log(solar_share), NA_real_),
    d_log_solar_share = log_solar_share - lag(log_solar_share, 1),
    # Lags for saturation / mean-reversion controls
    lag_log_SORCB = lag(log_SORCB, 1),
    lag2_log_SORCB = lag(log_SORCB, 2),
    lag_solar_share = lag(solar_share, 1),
    lag_log_solar_share = lag(log_solar_share, 1),
    lag_log_solar_pc = lag(log_solar_pc, 1),
    lag_d_log_SORCB = lag(d_log_SORCB, 1),
    # Peak solar penetration achieved by 2024 (for identifying matched high-penetration controls)
    max_solar_24 = max(solar_share[year <= 2024], na.rm = TRUE),
    solar_2015 = solar_share[year == 2015][1],
    # Solar share right at exit (t-1)
    solar_at_exit_nb = if (!is.na(first(first_exit_nb_yr)) && first(first_exit_nb_yr) <= 2024)
      lag_solar_share[year == first(first_exit_nb_yr)][1] else NA_real_
  ) %>%
  ungroup()

fb_50 <- p50 %>%
  filter(year >= 2008, year <= 2024) %>%
  mutate(
    cohort_nb  = ifelse(is.na(first_exit_nb_yr)  | first_exit_nb_yr > 2024,  10000, first_exit_nb_yr),
    cohort_any = ifelse(is.na(first_exit_any_yr) | first_exit_any_yr > 2024, 10000, first_exit_any_yr),
    cohort_dg  = ifelse(is.na(first_exit_dg_yr)  | first_exit_dg_yr > 2024,  10000, first_exit_dg_yr),
    # Post indicators (absorbing vs contemporaneous net_billing_shifted excluding always-NB GA/MS)
    post_nb_abs = as.integer(cohort_nb < 10000 & year >= cohort_nb),
    post_nb_cur = as.integer(net_billing_shifted == 1 & !(abb %in% c("GA", "MS"))),
    post_any    = as.integer(cohort_any < 10000 & year >= cohort_any),
    post_dg_abs = as.integer(cohort_dg < 10000 & year >= cohort_dg),
    # Split exiters by pre-exit solar share: High (>=2.5% at exit) vs Preemptive Low (<2.5% at exit)!
    high_solar_exiter = as.integer(!is.na(solar_at_exit_nb) & solar_at_exit_nb >= 2.5),
    low_solar_exiter  = as.integer(!is.na(solar_at_exit_nb) & solar_at_exit_nb < 2.5),
    post_nb_high = post_nb_abs * high_solar_exiter,
    post_nb_low  = post_nb_abs * low_solar_exiter
  )

cat("All <=2024 Strict NB Exiters across Discovery 35 and Holdout 15:\n")
fb_50 %>%
  filter(cohort_nb < 10000) %>%
  distinct(abb, split, region4, cohort_nb, solar_at_exit_nb, high_solar_exiter, max_solar_24) %>%
  arrange(split, cohort_nb) %>%
  print(n = 25)

cat("\n================================================================================\n")
cat("1. BASELINE REPLICATION & HOLDOUT (D35 vs H15 vs FULL 50): TWFE & SUNAB\n")
cat("   Outcomes: log_SORCB, d_log_SORCB, solar_share, d_solar_share, log_solar_pc\n")
cat("================================================================================\n")

run_twfe_fb <- function(dat, label, treat_var = "post_nb_cur") {
  lapply(c("log_SORCB", "d_log_SORCB", "solar_share", "d_solar_share", "log_solar_pc", "d_log_solar_pc"), function(y) {
    m <- feols(as.formula(paste(y, "~", treat_var, "| abb + year")), data = dat, cluster = ~abb)
    ct <- coeftable(m)
    tibble(spec = label, treat = treat_var, outcome = y,
           est = ct[1,1], se = ct[1,2], t = ct[1,3], p = ct[1,4], n = m$nobs)
  }) %>% bind_rows()
}

twfe_fb <- bind_rows(
  run_twfe_fb(filter(fb_50, split == "discovery"), "D35_08_24", "post_nb_cur"),
  run_twfe_fb(filter(fb_50, split == "holdout"),   "H15_08_24", "post_nb_cur"),
  run_twfe_fb(fb_50,                               "Full50_08_24", "post_nb_cur"),
  run_twfe_fb(fb_50,                               "Full50_08_24_abs", "post_nb_abs"),
  run_twfe_fb(fb_50,                               "Full50_08_24_dgOnly", "post_dg_abs"),
  run_twfe_fb(fb_50,                               "Full50_08_24_anyExit", "post_any"),
  run_twfe_fb(filter(fb_50, year >= 2012),         "Full50_12_24", "post_nb_cur"),
  run_twfe_fb(filter(fb_50, split == "holdout", year >= 2012), "H15_12_24", "post_nb_cur"),
  run_twfe_fb(filter(fb_50, !(abb %in% c("ME", "NV"))), "Full50_noMENV", "post_nb_cur")
)
write_csv(twfe_fb, file.path(out_dir, "kill_t2_arm2b_twfe_baseline.csv"))
print(twfe_fb %>% filter(outcome %in% c("log_SORCB", "d_log_SORCB", "solar_share", "log_solar_pc")), n = 60)

# Sun-Abraham across D35, H15, Full50 + exact pre-trends (-5..-2)
run_sunab_fb <- function(dat, label, coh_var = "cohort_nb") {
  n_tr <- n_distinct(dat$abb[dat[[coh_var]] < 10000])
  lapply(c("log_SORCB", "d_log_SORCB", "solar_share", "log_solar_pc"), function(y) {
    m <- feols(as.formula(paste(y, "~ sunab(", coh_var, ", year, ref.p = -1) | abb + year")), data = dat, cluster = ~abb)
    ct_att <- coeftable(summary(m, agg = "ATT"))
    g1 <- function(x, j) if (is.null(dim(x))) unname(x[j]) else unname(x["ATT", j])
    cn <- names(coef(m))
    pre_terms <- cn[grepl("year::-([2-5])$", cn)]
    pre_p <- tryCatch(wald(m, pre_terms, print = FALSE)$p, error = function(e) NA_real_)
    tibble(spec = label, outcome = y, n_tr = n_tr, n_obs = m$nobs,
           att = g1(ct_att, 1), se = g1(ct_att, 2), t = g1(ct_att, 3), p = g1(ct_att, 4),
           pretrend_F_p = pre_p)
  }) %>% bind_rows()
}

sunab_fb <- bind_rows(
  run_sunab_fb(filter(fb_50, split == "discovery"), "D35_NB"),
  run_sunab_fb(filter(fb_50, split == "holdout"),   "H15_NB"),
  run_sunab_fb(fb_50,                               "Full50_NB"),
  run_sunab_fb(fb_50,                               "Full50_DGonly", "cohort_dg"),
  run_sunab_fb(fb_50,                               "Full50_AnyExit", "cohort_any"),
  run_sunab_fb(filter(fb_50, year >= 2012),         "Full50_12_24_NB"),
  run_sunab_fb(filter(fb_50, !(abb %in% c("ME","NV"))), "Full50_noMENV_NB")
)
write_csv(sunab_fb, file.path(out_dir, "kill_t2_arm2b_sunab_baseline.csv"))
cat("\nSun-Abraham ATTs & Pre-Trend F-tests (D35 vs H15 vs Full 50):\n")
print(sunab_fb, n = 40)

# Print exact dynamic event-time coefficients (-5 to +5) on Full 50 & H15 for log_SORCB and d_log_SORCB!
extract_es <- function(dat, yvar, lbl) {
  m <- feols(as.formula(paste(yvar, "~ sunab(cohort_nb, year, ref.p = -1) | abb + year")), data = dat, cluster = ~abb)
  ct <- coeftable(m)
  tibble(spec = lbl, outcome = yvar, term = rownames(ct), est = ct[,1], se = ct[,2], p = ct[,4]) %>%
    mutate(rel_yr = as.numeric(gsub("year::", "", term))) %>%
    filter(rel_yr >= -5, rel_yr <= 5)
}
es_dyn <- bind_rows(
  extract_es(filter(fb_50, split == "discovery"), "log_SORCB",   "D35"),
  extract_es(filter(fb_50, split == "holdout"),   "log_SORCB",   "H15"),
  extract_es(fb_50,                               "log_SORCB",   "Full50"),
  extract_es(filter(fb_50, split == "discovery"), "d_log_SORCB", "D35"),
  extract_es(filter(fb_50, split == "holdout"),   "d_log_SORCB", "H15"),
  extract_es(fb_50,                               "d_log_SORCB", "Full50")
)
write_csv(es_dyn, file.path(out_dir, "kill_t2_arm2b_sunab_dynamics.csv"))
cat("\nDynamic Event-Time Coefs (-5..+5) for Full 50 & H15 (CHECK PRE-TRENDS IN BOTH LEVEL AND GROWTH!):\n")
print(es_dyn %>% filter(spec %in% c("Full50", "H15")), n = 50)

cat("\n================================================================================\n")
cat("2. BRUTAL REVIEWER 2 ATTACK: MEAN REVERSION / LOGISTIC S-CURVE SATURATION CONFOUND!\n")
cat("================================================================================\n")

# Attack A: Direct saturation controls in TWFE (lag_log_SORCB, lag_solar_share, quadratic, lag_log_SORCB*year)
sat_twfe_specs <- list(
  list(lbl = "SAT1_dlog_NoCtrl_Full50",         f = d_log_SORCB ~ post_nb_cur | abb + year, d = fb_50),
  list(lbl = "SAT2_dlog_Ctrl_lagLogSORCB",      f = d_log_SORCB ~ post_nb_cur + lag_log_SORCB | abb + year, d = fb_50),
  list(lbl = "SAT3_dlog_Ctrl_lag2LogSORCB",     f = d_log_SORCB ~ post_nb_cur + lag2_log_SORCB | abb + year, d = fb_50),
  list(lbl = "SAT4_dlog_Ctrl_lagShare_Quad",    f = d_log_SORCB ~ post_nb_cur + lag_solar_share + I(lag_solar_share^2) | abb + year, d = fb_50),
  list(lbl = "SAT5_dlog_Ctrl_lagLogShare",      f = d_log_SORCB ~ post_nb_cur + lag_log_solar_share | abb + year, d = fb_50),
  list(lbl = "SAT6_dlog_Ctrl_lagLogPC",         f = d_log_SORCB ~ post_nb_cur + lag_log_solar_pc | abb + year, d = fb_50),
  list(lbl = "SAT7_dlog_Ctrl_lagLogSORCB_x_Yr", f = d_log_SORCB ~ post_nb_cur + i(year, lag_log_SORCB) | abb + year, d = fb_50),
  list(lbl = "SAT8_dlog_Ctrl_ALL_Scurve",       f = d_log_SORCB ~ post_nb_cur + lag_log_SORCB + lag_solar_share + I(lag_solar_share^2) + lag_log_solar_pc | abb + year, d = fb_50),
  list(lbl = "SAT9_dlog_12_24_Ctrl_ALL",        f = d_log_SORCB ~ post_nb_cur + lag_log_SORCB + lag_solar_share + I(lag_solar_share^2) | abb + year, d = filter(fb_50, year >= 2012)),
  list(lbl = "SAT10_dlog_D35_Ctrl_lagLogShare", f = d_log_SORCB ~ post_nb_cur + lag_log_solar_share | abb + year, d = filter(fb_50, split == "discovery")),
  list(lbl = "SAT11_dlog_H15_Ctrl_lagLogShare", f = d_log_SORCB ~ post_nb_cur + lag_log_solar_share | abb + year, d = filter(fb_50, split == "holdout")),
  # Same on ABSORBING post_nb_abs and DG-ONLY!
  list(lbl = "SAT12_dlog_abs_Ctrl_lagLogShare", f = d_log_SORCB ~ post_nb_abs + lag_log_solar_share | abb + year, d = fb_50),
  list(lbl = "SAT13_dlog_dg_Ctrl_lagLogShare",  f = d_log_SORCB ~ post_dg_abs + lag_log_solar_share | abb + year, d = fb_50),
  # Also check d_log_solar_pc & d_solar_share with saturation controls!
  list(lbl = "SAT14_dlogPC_Ctrl_lagLogPC",      f = d_log_solar_pc ~ post_nb_cur + lag_log_solar_pc + lag_solar_share | abb + year, d = fb_50),
  list(lbl = "SAT15_dShare_Ctrl_lagShare_Quad", f = d_solar_share ~ post_nb_cur + lag_solar_share + I(lag_solar_share^2) | abb + year, d = fb_50)
)
sat_twfe_tbl <- lapply(sat_twfe_specs, function(sp) {
  m <- feols(sp$f, data = sp$d, cluster = ~abb)
  ct <- coeftable(m)
  r1 <- ct[1, , drop = FALSE]
  tibble(spec = sp$lbl, term = rownames(r1), est = r1[1,1], se = r1[1,2], t = r1[1,3], p = r1[1,4], n = m$nobs)
}) %>% bind_rows()
write_csv(sat_twfe_tbl, file.path(out_dir, "kill_t2_arm2b_saturation_twfe.csv"))
cat("--- Attack A: TWFE Growth Regressions Controlling for Lagged Base / S-Curve Saturation ---\n")
print(sat_twfe_tbl, n = 25)

# Attack B: Clean LP-DiD (NO state FE -> ZERO Nickell bias!) raw vs controlling for y_{t-1}, solar_share_{t-1}, AND pre-growth!
run_lpdid_fb <- function(dat, label, yvar = "log_SORCB", ctrl_mode = "none", horizons = c(-4,-3,-2,0,1,2,3,4,5)) {
  d <- dat %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(
      ev = as.integer(year == cohort_nb),
      y_m1 = lag(.data[[yvar]], 1),
      sh_m1 = lag(solar_share, 1),
      lsh_m1 = lag(log_solar_share, 1),
      pre_g1 = lag(.data[[yvar]], 1) - lag(.data[[yvar]], 2),
      pre_g2 = lag(.data[[yvar]], 1) - lag(.data[[yvar]], 3)
    ) %>%
    ungroup()
  lapply(horizons, function(h) {
    tmp <- d %>%
      group_by(abb) %>%
      mutate(dy = (if (h >= 0) lead(.data[[yvar]], h) else lag(.data[[yvar]], -h)) - y_m1) %>%
      ungroup() %>%
      filter(!is.na(dy), ev == 1 | (cohort_nb > year + max(0, h)))
    if (ctrl_mode == "sat") tmp <- tmp %>% filter(!is.na(y_m1), !is.na(lsh_m1), !is.na(sh_m1))
    if (ctrl_mode == "sat_preg") tmp <- tmp %>% filter(!is.na(y_m1), !is.na(lsh_m1), !is.na(sh_m1), !is.na(pre_g1))
    n_tr <- sum(tmp$ev == 1)
    if (n_tr < 3) return(tibble(spec = label, outcome = yvar, h = h, est = NA_real_, se = NA_real_, p = NA_real_, n = nrow(tmp), n_tr = n_tr))
    f <- switch(ctrl_mode,
                "none"     = dy ~ ev | year,
                "sat"      = dy ~ ev + y_m1 + lsh_m1 + sh_m1 | year,
                "sat_preg" = dy ~ ev + y_m1 + lsh_m1 + sh_m1 + pre_g1 | year)
    m <- feols(f, data = tmp, cluster = ~abb)
    ct <- coeftable(m)
    tibble(spec = label, outcome = yvar, h = h, est = ct["ev",1], se = ct["ev",2], p = ct["ev",4], n = m$nobs, n_tr = n_tr)
  }) %>% bind_rows()
}

lp_fb_tbl <- bind_rows(
  run_lpdid_fb(filter(fb_50, split == "discovery"), "D35_LP_raw",    "log_SORCB", "none"),
  run_lpdid_fb(filter(fb_50, split == "holdout"),   "H15_LP_raw",    "log_SORCB", "none"),
  run_lpdid_fb(fb_50,                               "Full50_LP_raw", "log_SORCB", "none"),
  run_lpdid_fb(fb_50,                               "Full50_LP_sat", "log_SORCB", "sat"),
  run_lpdid_fb(fb_50,                               "Full50_LP_sat_preg", "log_SORCB", "sat_preg"),
  run_lpdid_fb(filter(fb_50, split == "discovery"), "D35_LP_sat",    "log_SORCB", "sat"),
  run_lpdid_fb(filter(fb_50, split == "holdout"),   "H15_LP_sat",    "log_SORCB", "sat"),
  run_lpdid_fb(fb_50,                               "Full50_LP_raw_PC", "log_solar_pc", "none"),
  run_lpdid_fb(fb_50,                               "Full50_LP_sat_PC", "log_solar_pc", "sat")
)
write_csv(lp_fb_tbl, file.path(out_dir, "kill_t2_arm2b_lpdid_saturation.csv"))
cat("\n--- Attack B: Clean LP-DiD on log_SORCB (Raw vs Saturation-Controlled vs Saturation+PreGrowth) ---\n")
print(lp_fb_tbl %>% filter(spec %in% c("D35_LP_raw", "H15_LP_raw", "Full50_LP_raw", "Full50_LP_sat", "Full50_LP_sat_preg", "H15_LP_sat"),
                           h %in% c(-3,-2,0,1,2,3,4,5)), n = 70)

# Attack C: Matched High-Penetration Non-Exiter Control Group ONLY!
# Non-exiters with max_solar_24 >= 2% (or >= 3%): MA, NJ, MD, RI, CO, NM, FL, CT, DE, TX, ID, VA!
high_ctrl_ge2 <- fb_50 %>% filter(cohort_nb == 10000, max_solar_24 >= 2.0) %>% distinct(abb, max_solar_24) %>% arrange(desc(max_solar_24))
high_ctrl_ge3 <- fb_50 %>% filter(cohort_nb == 10000, max_solar_24 >= 3.0) %>% distinct(abb, max_solar_24) %>% arrange(desc(max_solar_24))
cat("\n--- Attack C: Matched High-Penetration Non-Exiter Controls (max_solar_24 >= 2%) ---\n")
print(high_ctrl_ge2)

fb_match_ge2 <- fb_50 %>% filter(cohort_nb < 10000 | max_solar_24 >= 2.0)
fb_match_ge3 <- fb_50 %>% filter(cohort_nb < 10000 | max_solar_24 >= 3.0)
# Even stricter: ONLY High-Solar Exiters (>=2.5% at exit) vs High-Solar Non-Exiters (>=3% max)!
fb_hi_vs_hi  <- fb_50 %>% filter(high_solar_exiter == 1 | (cohort_nb == 10000 & max_solar_24 >= 3.0))
# And ONLY Preemptive Low-Solar Exiters (<2.5% at exit) vs Low/Mid Non-Exiters (<3% max)!
fb_lo_vs_lo  <- fb_50 %>% filter(low_solar_exiter == 1  | (cohort_nb == 10000 & max_solar_24 < 3.0))

match_res <- bind_rows(
  # sunab log_SORCB
  run_sunab_fb(fb_match_ge2, "Matched_Ctrl_ge2pct"),
  run_sunab_fb(fb_match_ge3, "Matched_Ctrl_ge3pct"),
  run_sunab_fb(fb_hi_vs_hi,  "HighExiters_vs_HighCtrl"),
  run_sunab_fb(fb_lo_vs_lo,  "LowPreemptExiters_vs_LowCtrl")
)
write_csv(match_res, file.path(out_dir, "kill_t2_arm2b_matched_highpen.csv"))
cat("\nSun-Abraham on Matched High-Penetration Controls & High vs Low Preemptive Exiters:\n")
print(match_res %>% filter(outcome %in% c("log_SORCB", "d_log_SORCB", "solar_share")), n = 25)

# Also TWFE splitting post_nb_high vs post_nb_low directly (raw & saturation-controlled)!
cat("\n--- Splitting High-Solar Exiters (>=2.5% at exit) vs Preemptive Low-Solar Exiters (<2.5% at exit) ---\n")
m_hl1 <- feols(d_log_SORCB ~ post_nb_high + post_nb_low | abb + year, data = fb_50, cluster = ~abb)
m_hl2 <- feols(d_log_SORCB ~ post_nb_high + post_nb_low + lag_log_solar_share + lag_log_SORCB | abb + year, data = fb_50, cluster = ~abb)
m_hl3 <- feols(log_SORCB   ~ post_nb_high + post_nb_low | abb + year, data = fb_50, cluster = ~abb)
cat("d_log_SORCB (no sat ctrl):\n"); print(coeftable(m_hl1))
cat("d_log_SORCB (w/ sat ctrl):\n"); print(coeftable(m_hl2))
cat("log_SORCB   (level TWFE):\n"); print(coeftable(m_hl3))

# Attack D: Out-of-Sample Logistic / S-Curve Residual Test!
# Fit d_log_SORCB ~ lag_log_solar_share + lag_solar_share + I(lag_solar_share^2) + lag_log_SORCB | year
# STRICTLY on never-exiter states, predict expected S-curve growth for all states, and run sunab on residual!
cat("\n--- Attack D: Out-of-Sample S-Curve Residual Event Study (Calibrated Strictly on Never-Exiters!) ---\n")
never_df <- fb_50 %>% filter(cohort_nb == 10000, !is.na(d_log_SORCB), !is.na(lag_log_solar_share), !is.na(lag_log_SORCB))
m_scurve <- feols(d_log_SORCB ~ lag_log_solar_share + lag_solar_share + I(lag_solar_share^2) + lag_log_SORCB | year, data = never_df)
cat("S-curve model on never-exiters (R2 =", round(fitstat(m_scurve, "r2")[[1]], 3), "):\n")
print(coeftable(m_scurve))
fb_sc <- fb_50 %>%
  filter(!is.na(d_log_SORCB), !is.na(lag_log_solar_share), !is.na(lag_log_SORCB)) %>%
  mutate(
    pred_scurve = predict(m_scurve, newdata = .),
    resid_scurve = d_log_SORCB - pred_scurve
  )
m_sc_twfe  <- feols(resid_scurve ~ post_nb_cur | abb + year, data = fb_sc, cluster = ~abb)
m_sc_sunab <- feols(resid_scurve ~ sunab(cohort_nb, year, ref.p = -1) | abb + year, data = fb_sc, cluster = ~abb)
cat("S-Curve Residual TWFE (post_nb_cur):\n"); print(coeftable(m_sc_twfe))
cat("S-Curve Residual Sun-Abraham ATT:\n"); print(coeftable(summary(m_sc_sunab, agg = "ATT")))

# Compute cumulative S-curve residual around exit (h = -3..+4) in clean LP-DiD!
lp_sc <- lapply(c(-3, -2, -1, 0, 1, 2, 3, 4), function(h) {
  tmp <- fb_sc %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(ev = as.integer(year == cohort_nb),
           r_h = if (h >= 0) lead(resid_scurve, h) else lag(resid_scurve, -h)) %>%
    ungroup() %>%
    filter(!is.na(r_h), ev == 1 | (cohort_nb > year + max(0, h)))
  m <- feols(r_h ~ ev | year, data = tmp, cluster = ~abb)
  ct <- coeftable(m)
  tibble(h = h, est = ct["ev",1], se = ct["ev",2], p = ct["ev",4], n_tr = sum(tmp$ev == 1))
}) %>% bind_rows()
write_csv(lp_sc, file.path(out_dir, "kill_t2_arm2b_scurve_resid_lp.csv"))
cat("Annual S-Curve Growth Residual by Event Time h = -3..+4 (clean LP-DiD):\n")
print(lp_sc)

cat("\n================================================================================\n")
cat("3. FULL-50 LOSO, 4-REGION LORO, 1000-PERM RI & SENSEMAKR (RAW & SAT-CONTROLLED)\n")
cat("================================================================================\n")
tr_all <- sort(unique(fb_50$abb[fb_50$cohort_nb < 10000]))
loso_2b <- lapply(tr_all, function(st) {
  sub <- filter(fb_50, abb != st)
  m_l  <- coeftable(summary(feols(log_SORCB ~ sunab(cohort_nb, year, ref.p = -1) | abb + year, data = sub, cluster = ~abb), agg = "ATT"))
  g1 <- function(x, j) if (is.null(dim(x))) unname(x[j]) else unname(x[1, j])
  m_g  <- feols(d_log_SORCB ~ post_nb_cur | abb + year, data = sub, cluster = ~abb)
  m_gs <- feols(d_log_SORCB ~ post_nb_cur + lag_log_solar_share + lag_log_SORCB | abb + year, data = sub, cluster = ~abb)
  tibble(
    dropped = st,
    sunab_log_att = g1(m_l,1), sunab_log_p = g1(m_l,4),
    twfe_g_est = coef(m_g)[1], twfe_g_p = pvalue(m_g)[1],
    twfe_gsat_est = coef(m_gs)[1], twfe_gsat_p = pvalue(m_gs)[1]
  )
}) %>% bind_rows()
write_csv(loso_2b, file.path(out_dir, "kill_t2_arm2b_loso.csv"))
cat(sprintf("LOSO (%d treated st) sunab log_SORCB:  ATT=[%.4f, %.4f] | p<0.05 in %d/%d | worst: %s (p=%.4f)\n",
            nrow(loso_2b), min(loso_2b$sunab_log_att), max(loso_2b$sunab_log_att), sum(loso_2b$sunab_log_p < 0.05), nrow(loso_2b),
            loso_2b$dropped[which.max(loso_2b$sunab_log_p)], max(loso_2b$sunab_log_p)))
cat(sprintf("LOSO (%d treated st) d_log raw TWFE:   est=[%.4f, %.4f] | p<0.05 in %d/%d | worst: %s (p=%.4f)\n",
            nrow(loso_2b), min(loso_2b$twfe_g_est), max(loso_2b$twfe_g_est), sum(loso_2b$twfe_g_p < 0.05), nrow(loso_2b),
            loso_2b$dropped[which.max(loso_2b$twfe_g_p)], max(loso_2b$twfe_g_p)))
cat(sprintf("LOSO (%d treated st) d_log SAT-CTRL:   est=[%.4f, %.4f] | p<0.05 in %d/%d | worst: %s (p=%.4f)\n",
            nrow(loso_2b), min(loso_2b$twfe_gsat_est), max(loso_2b$twfe_gsat_est), sum(loso_2b$twfe_gsat_p < 0.05), nrow(loso_2b),
            loso_2b$dropped[which.max(loso_2b$twfe_gsat_p)], max(loso_2b$twfe_gsat_p)))

loro_2b <- lapply(c("Northeast", "Midwest", "South", "West"), function(reg) {
  sub <- filter(fb_50, region4 != reg)
  m_l  <- coeftable(summary(feols(log_SORCB ~ sunab(cohort_nb, year, ref.p = -1) | abb + year, data = sub, cluster = ~abb), agg = "ATT"))
  g1 <- function(x, j) if (is.null(dim(x))) unname(x[j]) else unname(x[1, j])
  m_g  <- feols(d_log_SORCB ~ post_nb_cur | abb + year, data = sub, cluster = ~abb)
  m_gs <- feols(d_log_SORCB ~ post_nb_cur + lag_log_solar_share + lag_log_SORCB | abb + year, data = sub, cluster = ~abb)
  tibble(
    dropped_region = reg, n_tr = n_distinct(sub$abb[sub$cohort_nb < 10000]),
    sunab_log_att = g1(m_l,1), sunab_log_p = g1(m_l,4),
    twfe_g_est = coef(m_g)[1], twfe_g_p = pvalue(m_g)[1],
    twfe_gsat_est = coef(m_gs)[1], twfe_gsat_p = pvalue(m_gs)[1]
  )
}) %>% bind_rows()
write_csv(loro_2b, file.path(out_dir, "kill_t2_arm2b_loro.csv"))
cat("\n4-Region LORO (Full 50):\n")
print(loro_2b)

# 1,000-perm RI (permuting cohort_nb across all 50 states!)
st_coh_2b <- fb_50 %>% distinct(abb, cohort_nb)
idx_2b <- match(fb_50$abb, st_coh_2b$abb)
obs_l  <- coef(feols(log_SORCB   ~ post_nb_abs | abb + year, data = fb_50, warn = FALSE, notes = FALSE))[1]
obs_g  <- coef(feols(d_log_SORCB ~ post_nb_abs | abb + year, data = fb_50, warn = FALSE, notes = FALSE))[1]
obs_gs <- coef(feols(d_log_SORCB ~ post_nb_abs + lag_log_solar_share + lag_log_SORCB | abb + year, data = fb_50, warn = FALSE, notes = FALSE))[1]
B <- 1000
ri_l <- numeric(B); ri_g <- numeric(B); ri_gs <- numeric(B)
for (b in seq_len(B)) {
  pc <- sample(st_coh_2b$cohort_nb)[idx_2b]
  fb_50$p_post <- as.integer(pc < 10000 & fb_50$year >= pc)
  ri_l[b]  <- coef(feols(log_SORCB   ~ p_post | abb + year, data = fb_50, warn = FALSE, notes = FALSE))[1]
  ri_g[b]  <- coef(feols(d_log_SORCB ~ p_post | abb + year, data = fb_50, warn = FALSE, notes = FALSE))[1]
  ri_gs[b] <- coef(feols(d_log_SORCB ~ p_post + lag_log_solar_share + lag_log_SORCB | abb + year, data = fb_50, warn = FALSE, notes = FALSE))[1]
}
ri_2b <- tibble(
  spec = c("TWFE_log_SORCB", "TWFE_d_log_SORCB_raw", "TWFE_d_log_SORCB_satCtrl"),
  obs_b = c(obs_l, obs_g, obs_gs),
  ri_p_two = c((sum(abs(ri_l) >= abs(obs_l)) + 1)/(B+1),
               (sum(abs(ri_g) >= abs(obs_g)) + 1)/(B+1),
               (sum(abs(ri_gs) >= abs(obs_gs)) + 1)/(B+1))
)
write_csv(ri_2b, file.path(out_dir, "kill_t2_arm2b_ri.csv"))
cat("\n1,000-Permutation RI (Full 50):\n")
print(ri_2b)

# sensemakr (Cluster-dof conservative + FWL-OLS) on raw & sat-controlled TWFE & LP-DiD h+3!
run_sm_2b <- function(m_cl, t_name, label, dof_val) {
  tc <- tstat(m_cl)[t_name]
  tibble(
    spec = label, est = as.numeric(coef(m_cl)[t_name]), se_cl = as.numeric(se(m_cl)[t_name]),
    t_cl = as.numeric(tc), p_cl = as.numeric(pvalue(m_cl)[t_name]),
    dof = dof_val, partial_r2 = as.numeric(partial_r2(t_statistic = tc, dof = dof_val)),
    rv_q1 = as.numeric(robustness_value(t_statistic = tc, dof = dof_val, q = 1, alpha = 1)),
    rv_qa = as.numeric(robustness_value(t_statistic = tc, dof = dof_val, q = 1, alpha = 0.05))
  )
}
m_sm_g  <- feols(d_log_SORCB ~ post_nb_cur | abb + year, data = fb_50, cluster = ~abb)
m_sm_gs <- feols(d_log_SORCB ~ post_nb_cur + lag_log_solar_share + lag_log_SORCB | abb + year, data = fb_50, cluster = ~abb)
m_sm_l  <- feols(log_SORCB   ~ post_nb_cur | abb + year, data = fb_50, cluster = ~abb)
# LP-DiD h+3 raw & sat-ctrl
tmp_h3 <- fb_50 %>% arrange(abb, year) %>% group_by(abb) %>%
  mutate(ev = as.integer(year == cohort_nb), dy = lead(log_SORCB, 3) - lag(log_SORCB, 1),
         y_m1 = lag(log_SORCB, 1), lsh_m1 = lag(log_solar_share, 1), sh_m1 = lag(solar_share, 1)) %>%
  ungroup() %>% filter(!is.na(dy), !is.na(y_m1), !is.na(lsh_m1), ev == 1 | (cohort_nb > year + 3))
m_lp3_raw <- feols(dy ~ ev | year, data = tmp_h3, cluster = ~abb)
m_lp3_sat <- feols(dy ~ ev + y_m1 + lsh_m1 + sh_m1 | year, data = tmp_h3, cluster = ~abb)

sm_2b <- bind_rows(
  run_sm_2b(m_sm_l,    "post_nb_cur", "TWFE_log_SORCB_raw",       49),
  run_sm_2b(m_sm_g,    "post_nb_cur", "TWFE_d_log_SORCB_raw",     49),
  run_sm_2b(m_sm_gs,   "post_nb_cur", "TWFE_d_log_SORCB_satCtrl", 49),
  run_sm_2b(m_lp3_raw, "ev",          "LPDiD_h3_log_SORCB_raw",   49),
  run_sm_2b(m_lp3_sat, "ev",          "LPDiD_h3_log_SORCB_satCtrl", 49)
)
write_csv(sm_2b, file.path(out_dir, "kill_t2_arm2b_sensemakr.csv"))
cat("\nsensemakr (Cluster-dof Conservative, Full 50):\n")
print(sm_2b)

cat("\nDONE kill_t2_05_arm2b_solar_feedback.R\n")
