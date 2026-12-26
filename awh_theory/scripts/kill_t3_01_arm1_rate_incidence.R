#!/usr/bin/env Rscript
# kill_t3_01_arm1_rate_incidence.R
# Hostile Reviewer 2 Kill Tests for Candidate Theory 3, Arm 1:
#   "The General Olsonian Rate-Incidence Law (Retail Mandates Shift Costs Regressively; Wholesale Carbon Caps Don't)"
# STRICT FE DISCIPLINE: ONLY State + Year FE (| abb + year, cluster = ~abb), clean sunab, clean LP-DiD.
# All outputs written to awh_theory/outputs/kill_t3_arm1_*.csv inside getwd().

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(purrr)
  library(sensemakr)
  library(tibble)
})

cat("WORKING DIR:", getwd(), "\n")
out_dir <- file.path(getwd(), "awh_theory", "outputs")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

raw <- readRDS(file.path(getwd(), "awh_theory", "data", "theory_panel_1998_2026.rds"))
post200_path <- "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit/data_clean/irt_outputs/irt_audited_1998_2026_posterior200.rds"

# Verify exact splits
stopifnot(
  n_distinct(raw$abb[raw$split == "discovery"]) == 35,
  n_distinct(raw$abb[raw$split == "holdout"]) == 15,
  n_distinct(raw$abb[raw$split == "dc_special"]) == 1
)

# Build exact derived variables matching hunt5_02 / hunt5_03 on Full 51
df <- raw %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    is_holdout = as.integer(split == "holdout"),
    electricityprice_com_real2024 = electricityprice_com_nominal * cpi_deflator_to_2024,
    ln_p_elec_com = ifelse(electricityprice_com_real2024 > 0, log(electricityprice_com_real2024), NA_real_),
    ln_res_com_ratio = ln_p_elec_res - ln_p_elec_com,
    ln_com_ind_ratio = ln_p_elec_com - ln_p_elec_ind,
    p_elec_res_minus_ind = electricityprice_res_real2024 - electricityprice_ind_real2024,

    ng_res_real2024  = ifelse(seds_NGRCD > 0, seds_NGRCD * cpi_deflator_to_2024, NA_real_),
    ng_ind_real2024  = ifelse(seds_NGICD > 0, seds_NGICD * cpi_deflator_to_2024, NA_real_),
    ng_elec_real2024 = ifelse(seds_NGEID > 0, seds_NGEID * cpi_deflator_to_2024, NA_real_),
    ln_p_ng_res  = ifelse(ng_res_real2024 > 0, log(ng_res_real2024), NA_real_),
    ln_p_ng_ind  = ifelse(ng_ind_real2024 > 0, log(ng_ind_real2024), NA_real_),
    ln_p_ng_elec = ifelse(ng_elec_real2024 > 0, log(ng_elec_real2024), NA_real_),
    ln_ng_res_ind_ratio = ifelse(seds_NGRCD > 0 & seds_NGICD > 0, log(seds_NGRCD / seds_NGICD), NA_real_),

    sh_elec_ind = ifelse(seds_ESTCB > 0, 100 * seds_ESICB / seds_ESTCB, NA_real_),
    ln_es_ind_pc = ifelse(seds_ESICB > 0, log(seds_ESICB / pop), NA_real_),

    # Policy treatments (t) and lags (t-1)
    rps_bind_any = as.integer(x_rps_binding_audited > 0),
    rps_bind_any_lag1 = as.integer(x_rps_binding_audited_lag1 > 0),
    x_rps_full_tiers_lag1 = dplyr::lag(x_rps_binding_full_tiers, 1),
    eers_any = as.integer(!is.na(x_eers) & x_eers > 0),
    eers_any_lag1 = as.integer(!is.na(x_eers_lag1) & x_eers_lag1 > 0),
    ee_bind_bin = as.integer(w_ee_21 == 2),
    ee_bind_bin_lag1 = as.integer(dplyr::lag(w_ee_21, 1) == 2),
    ghg_cap = as.integer(environment_ghg_cap_audited > 0),
    ghg_cap_lag1 = as.integer(environment_ghg_cap_audited_lag1 > 0),
    ghg_cap_enact = as.integer(environment_ghg_cap_audited_enactment > 0),
    ghg_cap_enact_lag1 = as.integer(dplyr::lag(environment_ghg_cap_audited_enactment, 1) > 0),
    w4_elec_decoupl_lag1 = dplyr::lag(w4_electric_decoupling_21, 1),
    elec_decoupl_full_lag1 = as.integer(w4_elec_decoupl_lag1 == 3),
    elec_decoupl_ge2_lag1  = as.integer(w4_elec_decoupl_lag1 >= 2),
    pbf_lag1 = dplyr::lag(environment_publicbenefit_funds_21, 1),

    treat_rps_bind = rps_bind_any,
    treat_eers     = eers_any,
    treat_ee_bind  = ee_bind_bin,
    treat_ghg_cap  = ghg_cap,
    treat_ghg_cap_enact = ghg_cap_enact,
    treat_dec_full = as.integer(w4_electric_decoupling_21 == 3),
    treat_pbf      = as.integer(environment_publicbenefit_funds_21 > 0),

    # Lead placebos (t+1, t+2)
    rps_bind_any_lead1 = dplyr::lead(rps_bind_any, 1),
    rps_bind_any_lead2 = dplyr::lead(rps_bind_any, 2),
    eers_any_lead1     = dplyr::lead(eers_any, 1),
    eers_any_lead2     = dplyr::lead(eers_any, 2),
    x_eers_lead1       = dplyr::lead(x_eers, 1),
    x_eers_lead2       = dplyr::lead(x_eers, 2),
    irt_lead1          = dplyr::lead(irt_audited_2026, 1),
    irt_lead2          = dplyr::lead(irt_audited_2026, 2)
  ) %>%
  ungroup()

# Note: check hunt5_02's eers_any_lag1 NA behavior: as.integer(x_eers_lag1 > 0) returns NA when x_eers_lag1 is NA (CA 2025)!
# Let's keep eers_any_lag1_na matching hunt5_02 EXACTLY so Discovery 35 replicates to the 4th decimal!
df <- df %>%
  mutate(
    eers_any_lag1_exact = as.integer(x_eers_lag1 > 0)
  )

# Define core datasets (1998-2025 for electricity prices, 1998-2024 for gas/SEDS/BEA)
get_splits <- function(data) {
  list(
    Discovery35 = data %>% filter(split == "discovery"),
    Holdout15   = data %>% filter(split == "holdout"),
    Full50      = data %>% filter(split %in% c("discovery", "holdout")),
    Full51_DC   = data
  )
}
d98_25 <- df %>% filter(year >= 1998, year <= 2025)
d98_24 <- df %>% filter(year >= 1998, year <= 2024)

splits25 <- get_splits(d98_25)
splits24 <- get_splits(d98_24)

# ==============================================================================
# 0. DESCRIPTIVES FIRST: COVERAGE, DISTRIBUTIONS & HOLDOUT vs DISCOVERY BALANCE
# ==============================================================================
cat("\n=================================================================\n")
cat("0. ARM 1 DESCRIPTIVES: DISCOVERY 35 vs HOLDOUT 15 vs FULL 50 vs DC\n")
cat("=================================================================\n")
desc_rows <- imap_dfr(splits25, function(dat, sname) {
  tibble(
    sample = sname,
    n_states = n_distinct(dat$abb),
    n_obs = nrow(dat),
    n_reg = n_distinct(dat$abb[dat$EverDeregulated == 0]),
    n_dereg = n_distinct(dat$abb[dat$EverDeregulated == 1]),
    mean_ln_ratio = mean(dat$ln_res_ind_ratio, na.rm = TRUE),
    sd_ln_ratio   = sd(dat$ln_res_ind_ratio, na.rm = TRUE),
    mean_p_res    = mean(dat$electricityprice_res_real2024, na.rm = TRUE),
    mean_p_ind    = mean(dat$electricityprice_ind_real2024, na.rm = TRUE),
    n_ever_rps    = n_distinct(dat$abb[dat$rps_bind_any == 1]),
    n_ever_eers   = n_distinct(dat$abb[dat$eers_any == 1]),
    n_ever_cap    = n_distinct(dat$abb[dat$ghg_cap == 1]),
    n_ever_dec3   = n_distinct(dat$abb[dat$treat_dec_full == 1]),
    n_switch_rps  = sum(dat %>% group_by(abb) %>% summarise(sw = any(rps_bind_any==1) & first(rps_bind_any)==0) %>% pull(sw)),
    n_switch_eers = sum(dat %>% group_by(abb) %>% summarise(sw = any(eers_any==1) & first(eers_any)==0) %>% pull(sw)),
    n_switch_cap  = sum(dat %>% group_by(abb) %>% summarise(sw = any(ghg_cap==1) & first(ghg_cap)==0) %>% pull(sw))
  )
})
print(desc_rows, width = 200)
write_csv(desc_rows, file.path(out_dir, "kill_t3_arm1_descriptives.csv"))

# ==============================================================================
# 1. TWFE REPLICATION ACROSS DISCOVERY 35, HOLDOUT 15, FULL 50, FULL 51 (w/ DC)
#    PLUS MONOTONIC OLSON GRADIENT (Res > Com > Ind) & FORMAL HOLDOUT POOLING!
# ==============================================================================
run_twfe <- function(data, yvar, xvar, sample_label) {
  d <- data %>% filter(!is.na(.data[[yvar]]), !is.na(.data[[xvar]]))
  if (nrow(d) < 30 || length(unique(d[[xvar]])) < 2) return(NULL)
  m <- tryCatch(feols(as.formula(paste0(yvar, " ~ ", xvar, " | abb + year")), data = d, cluster = ~abb),
                error = function(e) NULL)
  if (is.null(m)) return(NULL)
  ct <- coeftable(m)
  if (!(xvar %in% rownames(ct))) return(NULL)
  tibble(
    sample = sample_label, outcome = yvar, policy = xvar,
    n_obs = nobs(m), n_states = n_distinct(d$abb),
    beta = ct[xvar, 1], se = ct[xvar, 2], t_stat = ct[xvar, 3], p_val = ct[xvar, 4],
    r2_within = fitstat(m, "wr2")[[1]]
  )
}

arm1_policies <- c(
  "irt_audited_2026_lag1",
  "policy_zscore_binding_lag1",
  "rps_bind_any_lag1",
  "x_rps_binding_audited_lag1",
  "lbnl_rps_effective_target_pct_lag1",
  "eers_any_lag1_exact",
  "x_eers_lag1",
  "ee_bind_bin_lag1",
  "ghg_cap_lag1",
  "ghg_cap_enact_lag1",
  "elec_decoupl_full_lag1",
  "pbf_lag1"
)
arm1_outcomes <- c("ln_res_ind_ratio", "ln_p_elec_res", "ln_p_elec_com", "ln_p_elec_ind", "p_elec_res_minus_ind")

twfe_all <- imap_dfr(splits25, function(dat, sname) {
  map_dfr(arm1_outcomes, function(y) {
    map_dfr(arm1_policies, function(x) run_twfe(dat, y, x, sname))
  })
})
write_csv(twfe_all, file.path(out_dir, "kill_t3_arm1_twfe_splits.csv"))

cat("\n=================================================================\n")
cat("1A. TWFE ON ln_res_ind_ratio: DISCOVERY 35 vs HOLDOUT 15 vs FULL 50 vs FULL 51 (DC)\n")
cat("=================================================================\n")
print(twfe_all %>%
        filter(outcome == "ln_res_ind_ratio") %>%
        mutate(sig = case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
               cell = sprintf("%+.4f%s (%.4f, p=%.3f)", beta, sig, se, p_val)) %>%
        select(policy, sample, cell) %>%
        pivot_wider(names_from = sample, values_from = cell),
      n = 20, width = 220)

cat("\n--- 1B. MONOTONIC OLSON GRADIENT (Res > Com > Ind) IN HOLDOUT 15 & FULL 50 ---\n")
print(twfe_all %>%
        filter(sample %in% c("Discovery35", "Holdout15", "Full50", "Full51_DC"),
               policy %in% c("irt_audited_2026_lag1", "rps_bind_any_lag1", "eers_any_lag1_exact", "x_eers_lag1", "ghg_cap_lag1"),
               outcome %in% c("ln_p_elec_res", "ln_p_elec_com", "ln_p_elec_ind", "ln_res_ind_ratio")) %>%
        mutate(sig = case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
               cell = sprintf("%+.4f%s (p=%.3f)", beta, sig, p_val)) %>%
        select(sample, policy, outcome, cell) %>%
        pivot_wider(names_from = outcome, values_from = cell) %>%
        arrange(policy, sample),
      n = 30, width = 220)

# Formal Holdout x Policy Pooling Test on Full 50 (common year FE interaction + split-sample z-test)
cat("\n--- 1C. FORMAL HOLDOUT x POLICY POOLING TEST ON FULL 50 (ln_res_ind_ratio) ---\n")
pool_res <- map_dfr(arm1_policies, function(x) {
  d50 <- splits25$Full50 %>% filter(!is.na(ln_res_ind_ratio), !is.na(.data[[x]]))
  m_int <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", x, " + ", x, ":is_holdout | abb + year")), data = d50, cluster = ~abb)
  ct <- coeftable(m_int)
  inm <- paste0(x, ":is_holdout")
  r_d <- twfe_all %>% filter(sample == "Discovery35", outcome == "ln_res_ind_ratio", policy == x)
  r_h <- twfe_all %>% filter(sample == "Holdout15",   outcome == "ln_res_ind_ratio", policy == x)
  z_split <- (r_h$beta - r_d$beta) / sqrt(r_h$se^2 + r_d$se^2)
  p_split <- 2 * pnorm(-abs(z_split))
  tibble(
    policy = x,
    b_disc = r_d$beta, p_disc = r_d$p_val,
    b_hold = r_h$beta, p_hold = r_h$p_val,
    b_int_commonYrFE = ct[inm, 1], se_int = ct[inm, 2], p_int_commonYrFE = ct[inm, 4],
    diff_split = r_h$beta - r_d$beta, p_diff_splitYrFE = p_split
  )
})
write_csv(pool_res, file.path(out_dir, "kill_t3_arm1_holdout_pooling.csv"))
print(pool_res, n = 20, width = 220)

# ==============================================================================
# 2. STAGGERED EVENT STUDIES: SUNAB & CLEAN LP-DiD (DISCOVERY 35, HOLDOUT 15, FULL 50, FULL 51)
# ==============================================================================
run_sunab <- function(data, yvar, treat_var, label, k_min = -5, k_max = 8) {
  cohorts <- data %>%
    group_by(abb) %>%
    summarise(
      g = ifelse(any(.data[[treat_var]] == 1, na.rm = TRUE),
                 min(year[.data[[treat_var]] == 1], na.rm = TRUE),
                 10000),
      .groups = "drop"
    )
  min_yr <- min(data$year)
  d <- data %>% left_join(cohorts, by = "abb") %>% filter(g > min_yr, !is.na(.data[[yvar]]))
  n_tr <- n_distinct(d$abb[d$g < 10000])
  n_ct <- n_distinct(d$abb[d$g == 10000])
  if (n_tr < 2 || n_ct < 2) return(NULL)

  m <- tryCatch(feols(as.formula(paste0(yvar, " ~ sunab(g, year, ref.p = -1) | abb + year")),
                      data = d, cluster = ~abb), error = function(e) NULL)
  if (is.null(m)) return(NULL)
  m_per <- tryCatch(summary(m, agg = "period"), error = function(e) NULL)
  if (is.null(m_per)) return(NULL)
  ct <- as.data.frame(coeftable(m_per))
  ct$term <- rownames(ct)
  # Exact period-level covariance matrix A %*% V_raw %*% t(A) matching fixest::aggregate(m, agg="period")
  d_tr <- d %>% filter(g < 10000) %>% mutate(rel_t = year - g)
  b_raw <- m$coefficients
  V_raw <- tryCatch(vcov(m), error = function(e) NULL)
  get_period_vcov <- function(ks) {
    if (is.null(V_raw)) return(NULL)
    wts <- d_tr %>% filter(rel_t %in% ks) %>% count(rel_t, g) %>%
      mutate(cname = paste0("year::", rel_t, ":cohort::", g)) %>%
      filter(cname %in% names(b_raw)) %>%
      group_by(rel_t) %>% mutate(w = n / sum(n)) %>% ungroup()
    ks_ok <- sort(unique(wts$rel_t))
    if (length(ks_ok) == 0) return(NULL)
    A <- matrix(0, nrow = length(ks_ok), ncol = length(b_raw),
                dimnames = list(paste0("year::", ks_ok), names(b_raw)))
    for (i in seq_along(ks_ok)) {
      sub <- wts %>% filter(rel_t == ks_ok[i])
      A[i, sub$cname] <- sub$w
    }
    list(b = setNames(as.numeric(A %*% b_raw), rownames(A)), V = A %*% V_raw %*% t(A))
  }
  get_lc <- function(ks) {
    pv <- get_period_vcov(ks)
    if (is.null(pv)) return(c(est = NA_real_, se = NA_real_, p = NA_real_))
    w <- rep(1 / length(pv$b), length(pv$b))
    b <- sum(w * pv$b)
    se <- sqrt(as.numeric(t(w) %*% pv$V %*% w))
    c(est = b, se = se, p = 2 * pt(-abs(b / se), df = n_distinct(d$abb) - 1))
  }
  pre_lc <- get_lc(-5:-2)
  post08 <- get_lc(0:8)

  pre_wald_p <- tryCatch({
    pv <- get_period_vcov(-5:-2)
    if (!is.null(pv) && length(pv$b) >= 2) {
      stat <- as.numeric(t(pv$b) %*% solve(pv$V) %*% pv$b) / length(pv$b)
      pf(stat, df1 = length(pv$b), df2 = n_distinct(d$abb) - 1, lower.tail = FALSE)
    } else NA_real_
  }, error = function(e) NA_real_)

  s_att <- tryCatch(coeftable(summary(m, agg = "ATT")), error = function(e) NULL)
  att_est <- if (!is.null(s_att)) s_att["ATT", 1] else NA_real_
  att_se  <- if (!is.null(s_att)) s_att["ATT", 2] else NA_real_
  att_p   <- if (!is.null(s_att)) s_att["ATT", 4] else NA_real_

  es <- ct %>%
    filter(grepl("^year::", term)) %>%
    mutate(rel_t = as.numeric(sub("^year::", "", term))) %>%
    filter(rel_t >= k_min, rel_t <= k_max) %>%
    transmute(sample = label, outcome = yvar, treatment = treat_var, rel_t = rel_t,
              est = Estimate, se = `Std. Error`, p_val = `Pr(>|t|)`)

  summary_row <- tibble(
    sample = label, outcome = yvar, treatment = treat_var,
    n_treat = n_tr, n_ctrl = n_ct, n_obs = nobs(m),
    pre_mean = pre_lc["est"], pre_se = pre_lc["se"], pre_p = pre_lc["p"], pre_wald_p = pre_wald_p,
    post08_est = post08["est"], post08_se = post08["se"], post08_p = post08["p"],
    att_est = att_est, att_se = att_se, att_p = att_p
  )
  list(summary = summary_row, es = es)
}

sunab_treats <- c("treat_rps_bind", "treat_eers", "treat_ee_bind", "treat_ghg_cap", "treat_ghg_cap_enact", "treat_dec_full")
sunab_runs <- list()
for (sname in names(splits25)) {
  for (tr in sunab_treats) {
    for (y in c("ln_res_ind_ratio", "ln_p_elec_res", "ln_p_elec_ind")) {
      sunab_runs[[paste(sname, tr, y, sep = "_")]] <- run_sunab(splits25[[sname]], y, tr, sname)
    }
  }
}
sunab_sum <- bind_rows(map(sunab_runs, ~ if (!is.null(.x)) .x$summary else NULL))
sunab_es  <- bind_rows(map(sunab_runs, ~ if (!is.null(.x)) .x$es else NULL))
write_csv(sunab_sum, file.path(out_dir, "kill_t3_arm1_sunab_summary.csv"))
write_csv(sunab_es,  file.path(out_dir, "kill_t3_arm1_sunab_paths.csv"))

cat("\n=================================================================\n")
cat("2A. SUNAB ON ln_res_ind_ratio ACROSS ALL SPLITS\n")
cat("=================================================================\n")
print(sunab_sum %>%
        filter(outcome == "ln_res_ind_ratio") %>%
        select(treatment, sample, n_treat, n_ctrl, pre_mean, pre_p, pre_wald_p, post08_est, post08_p, att_est, att_se, att_p) %>%
        arrange(treatment, sample),
      n = 30, width = 220)

# Clean LP-DiD (Dube et al. 2025)
run_lpdid <- function(data, yvar, treat_var, label, horizons = c(-4, -3, -2, 0, 1, 2, 3, 4, 5, 6, 7, 8)) {
  d <- data %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(D = .data[[treat_var]], dD = D - dplyr::lag(D, 1), Y = .data[[yvar]], Y_tm1 = dplyr::lag(Y, 1)) %>%
    ungroup()
  map_dfr(horizons, function(h) {
    dh <- d %>%
      group_by(abb) %>%
      mutate(
        Y_th = if (h >= 0) dplyr::lead(Y, h) else dplyr::lag(Y, abs(h)),
        D_th = if (h >= 0) dplyr::lead(D, h) else dplyr::lag(D, abs(h)),
        is_new  = (dD == 1),
        is_ctrl = if (h >= 0) (D == 0 & dplyr::lag(D, 1) == 0 & D_th == 0) else (D == 0 & dplyr::lag(D, 1) == 0)
      ) %>%
      ungroup() %>%
      filter(is_new | is_ctrl) %>%
      mutate(dy = Y_th - Y_tm1) %>%
      filter(!is.na(dy), !is.na(dD))
    n_ev <- sum(dh$is_new)
    if (n_ev < 2 || nrow(dh) < 25) return(NULL)
    m <- tryCatch(feols(dy ~ dD | year, data = dh, cluster = ~abb), error = function(e) NULL)
    if (is.null(m)) return(NULL)
    ct <- coeftable(m)
    tibble(sample = label, outcome = yvar, treatment = treat_var, horizon = h,
           n_events = n_ev, n_obs = nobs(m), est = ct["dD", 1], se = ct["dD", 2], p_val = ct["dD", 4])
  })
}

lpdid_all <- imap_dfr(splits25, function(dat, sname) {
  map_dfr(c("treat_rps_bind", "treat_eers", "treat_ghg_cap", "treat_ghg_cap_enact"), function(tr) {
    run_lpdid(dat, "ln_res_ind_ratio", tr, sname)
  })
})
write_csv(lpdid_all, file.path(out_dir, "kill_t3_arm1_lpdid.csv"))

cat("\n=================================================================\n")
cat("2B. CLEAN LP-DiD ON ln_res_ind_ratio (SELECTED HORIZONS: -3, -2, 0, 2, 4, 6, 8)\n")
cat("=================================================================\n")
print(lpdid_all %>%
        filter(horizon %in% c(-3, -2, 0, 2, 4, 6, 8)) %>%
        mutate(sig = case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
               cell = sprintf("%+.3f%s(n=%d)", est, sig, n_events)) %>%
        select(treatment, sample, horizon, cell) %>%
        pivot_wider(names_from = horizon, values_from = cell, names_prefix = "h") %>%
        arrange(treatment, sample),
      n = 25, width = 220)

# ==============================================================================
# 3. 200-DRAW IRT POSTERIOR PROPAGATION (RUBIN'S RULES STRICTLY ON .draw!)
# ==============================================================================
cat("\n=================================================================\n")
cat("3. 200-DRAW IRT POSTERIOR PROPAGATION (RUBIN'S RULES ON .draw)\n")
cat("=================================================================\n")
post200 <- readRDS(post200_path)
stopifnot(".draw" %in% names(post200), n_distinct(post200$.draw) == 200)
# Create lag1 STRICTLY within (abb, .draw) sorted by year
post200_lag <- post200 %>%
  arrange(.draw, abb, year) %>%
  group_by(.draw, abb) %>%
  mutate(irt_draw_lag1 = dplyr::lag(value, 1)) %>%
  ungroup() %>%
  filter(year >= 1998, year <= 2025, !is.na(irt_draw_lag1))

rubin_irt <- function(panel_sub, label, yvar = "ln_res_ind_ratio") {
  base_p <- panel_sub %>% select(abb, year, Y = all_of(yvar)) %>% filter(!is.na(Y))
  draws <- sort(unique(post200_lag$.draw))
  res_d <- map_dfr(draws, function(dr) {
    dd <- post200_lag %>% filter(.draw == dr) %>% inner_join(base_p, by = c("abb", "year"))
    m <- feols(Y ~ irt_draw_lag1 | abb + year, data = dd, cluster = ~abb)
    ct <- coeftable(m)
    tibble(draw = dr, beta = ct[1, 1], se = ct[1, 2], df_within = n_distinct(dd$abb) - 1)
  })
  M <- nrow(res_d)
  q_bar <- mean(res_d$beta)
  W <- mean(res_d$se^2)
  B <- var(res_d$beta)
  T_var <- W + (1 + 1 / M) * B
  se_rubin <- sqrt(T_var)
  t_rubin <- q_bar / se_rubin
  # Barnard-Rubin finite-sample df adjustment using cluster df (G - 1)
  v_com <- unique(res_d$df_within)[1]
  r_val <- ((1 + 1 / M) * B) / W
  v_old <- (M - 1) * (1 + 1 / r_val)^2
  v_obs <- ((v_com + 1) / (v_com + 3)) * v_com * (1 - ((1 + 1 / M) * B) / T_var)
  df_br <- (v_old * v_obs) / (v_old + v_obs)
  p_rubin <- 2 * pt(-abs(t_rubin), df = df_br)
  fmi <- ((1 + 1 / M) * B) / T_var
  tibble(
    sample = label, outcome = yvar, M = M,
    beta_rubin = q_bar, se_within = sqrt(W), se_between = sqrt(B),
    se_rubin = se_rubin, fmi = fmi, t_rubin = t_rubin, df_br = df_br, p_rubin = p_rubin,
    ci_lo = q_bar - qt(0.975, df_br) * se_rubin,
    ci_hi = q_bar + qt(0.975, df_br) * se_rubin
  )
}

irt_rubin_res <- bind_rows(
  rubin_irt(splits25$Discovery35, "Discovery35", "ln_res_ind_ratio"),
  rubin_irt(splits25$Holdout15,   "Holdout15",   "ln_res_ind_ratio"),
  rubin_irt(splits25$Full50,      "Full50",      "ln_res_ind_ratio"),
  rubin_irt(splits25$Full51_DC,   "Full51_DC",   "ln_res_ind_ratio"),
  rubin_irt(splits25$Full50 %>% filter(EverDeregulated == 0), "Full50_RegulatedPUC", "ln_res_ind_ratio"),
  rubin_irt(splits25$Full50 %>% filter(EverDeregulated == 1), "Full50_Restructured", "ln_res_ind_ratio"),
  rubin_irt(splits25$Full50,      "Full50",      "ln_p_elec_res"),
  rubin_irt(splits25$Full50,      "Full50",      "ln_p_elec_com"),
  rubin_irt(splits25$Full50,      "Full50",      "ln_p_elec_ind")
)
write_csv(irt_rubin_res, file.path(out_dir, "kill_t3_arm1_irt_rubin200.csv"))
print(irt_rubin_res, width = 220)

# ==============================================================================
# 4. HOSTILE ALTERNATIVE CODING & open_judgment_calls.csv FLIPS + FORMAL WALD DIFF
# ==============================================================================
cat("\n=================================================================\n")
cat("4A. OPEN JUDGMENT CALLS SENSITIVITY (x_eers, w_ee_21, GHG Cap) ON FULL 50 & FULL 51\n")
cat("=================================================================\n")
# Build flipped versions of x_eers and ghg_cap on df (Full 51) before taking lag1
df_flip <- df %>%
  arrange(abb, year) %>%
  mutate(
    # Individual flips from bw_audit/logs/open_judgment_calls.csv
    x_eers_flip_IA = ifelse(abb == "IA" & year %in% 2024:2026, NA_real_, x_eers),
    x_eers_flip_MN = ifelse(abb == "MN" & year %in% 2022:2023, 1.5, x_eers),
    x_eers_flip_TX = ifelse(abb == "TX" & year %in% 2018:2026, 0.1, x_eers),
    x_eers_flip_DC = ifelse(abb == "DC" & year %in% 2022:2026, NA_real_, x_eers),
    x_eers_flip_NV = ifelse(abb == "NV" & year %in% 2005:2009, 0.4, x_eers),
    x_eers_flip_HI = ifelse(abb == "HI" & year %in% 2004:2009, 0.0, x_eers),
    x_eers_flip_CA = case_when(abb == "CA" & year %in% 2021:2023 ~ 1.6,
                               abb == "CA" & year %in% 2024:2026 ~ 1.5,
                               TRUE ~ x_eers),
    # ALL flips simultaneously!
    x_eers_flip_ALL = case_when(
      abb == "IA" & year %in% 2024:2026 ~ NA_real_,
      abb == "MN" & year %in% 2022:2023 ~ 1.5,
      abb == "TX" & year %in% 2018:2026 ~ 0.1,
      abb == "DC" & year %in% 2022:2026 ~ NA_real_,
      abb == "NV" & year %in% 2005:2009 ~ 0.4,
      abb == "HI" & year %in% 2004:2009 ~ 0.0,
      abb == "CA" & year %in% 2021:2023 ~ 1.6,
      abb == "CA" & year %in% 2024:2026 ~ 1.5,
      TRUE ~ x_eers
    ),
    # WA 2017 Clean Air Rule judgment call on GHG Cap
    ghg_cap_flip_WA17 = ifelse(abb == "WA" & year == 2017, 1L, ghg_cap)
  ) %>%
  group_by(abb) %>%
  mutate(
    across(starts_with("x_eers_flip_"), ~ dplyr::lag(.x, 1), .names = "{.col}_lag1"),
    across(starts_with("x_eers_flip_"), ~ as.integer(dplyr::lag(.x, 1) > 0), .names = "{.col}_any_lag1"),
    ghg_cap_flip_WA17_lag1 = dplyr::lag(ghg_cap_flip_WA17, 1)
  ) %>%
  ungroup() %>%
  filter(year >= 1998, year <= 2025)

flip_vars <- c(
  "x_eers_lag1", "x_eers_flip_IA_lag1", "x_eers_flip_MN_lag1", "x_eers_flip_TX_lag1",
  "x_eers_flip_DC_lag1", "x_eers_flip_NV_lag1", "x_eers_flip_HI_lag1", "x_eers_flip_CA_lag1",
  "x_eers_flip_ALL_lag1",
  "eers_any_lag1_exact", "x_eers_flip_NV_any_lag1", "x_eers_flip_HI_any_lag1", "x_eers_flip_ALL_any_lag1",
  "x_rps_binding_audited_lag1", "x_rps_full_tiers_lag1", "lbnl_rps_effective_target_pct_lag1", "rps_bind_any_lag1",
  "ghg_cap_lag1", "ghg_cap_enact_lag1", "ghg_cap_flip_WA17_lag1"
)

flip_res <- bind_rows(
  map_dfr(flip_vars, ~ run_twfe(df_flip %>% filter(split %in% c("discovery", "holdout")), "ln_res_ind_ratio", .x, "Full50")),
  map_dfr(flip_vars, ~ run_twfe(df_flip, "ln_res_ind_ratio", .x, "Full51_DC"))
)
write_csv(flip_res, file.path(out_dir, "kill_t3_arm1_judgment_flips.csv"))
print(flip_res %>%
        mutate(sig = case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
               cell = sprintf("%+.4f%s (%.4f, p=%.3f, n=%d)", beta, sig, se, p_val, n_obs)) %>%
        select(policy, sample, cell) %>%
        pivot_wider(names_from = sample, values_from = cell),
      n = 30, width = 200)

# Formal Wald Difference Test: RPS vs GHG Cap and EERS vs GHG Cap in JOINT Full-50 model!
cat("\n--- 4B. FORMAL WALD DIFFERENCE: RPS / EERS vs GHG CAP IN JOINT FULL-50 MODEL ---\n")
d50 <- splits25$Full50 %>%
  mutate(
    z_rps_pct = as.numeric(scale(x_rps_binding_audited_lag1)),
    z_rps_eff = as.numeric(scale(lbnl_rps_effective_target_pct_lag1)),
    z_eers    = as.numeric(scale(x_eers_lag1)),
    z_cap     = as.numeric(scale(ghg_cap_lag1))
  )

wald_pair <- function(mod, v1, v2, label) {
  b <- coef(mod); V <- vcov(mod)
  diff <- unname(b[v1] - b[v2])
  se   <- sqrt(unname(V[v1, v1] + V[v2, v2] - 2 * V[v1, v2]))
  tval <- diff / se
  df_g <- length(unique(mod$fixef_id$abb)) - 1
  pval <- 2 * pt(-abs(tval), df = df_g)
  tibble(spec = label, term1 = v1, b1 = unname(b[v1]), p1 = coeftable(mod)[v1, 4],
         term2 = v2, b2 = unname(b[v2]), p2 = coeftable(mod)[v2, 4],
         diff = diff, se_diff = se, t_diff = tval, p_wald_diff = pval)
}

m_j_bin <- feols(ln_res_ind_ratio ~ rps_bind_any_lag1 + eers_any_lag1_exact + ghg_cap_lag1 | abb + year, data = d50, cluster = ~abb)
m_j_en  <- feols(ln_res_ind_ratio ~ rps_bind_any_lag1 + eers_any_lag1_exact + ghg_cap_enact_lag1 | abb + year, data = d50, cluster = ~abb)
m_j_std <- feols(ln_res_ind_ratio ~ z_rps_pct + z_eers + z_cap | abb + year, data = d50, cluster = ~abb)
m_j_reg <- feols(ln_res_ind_ratio ~ rps_bind_any_lag1 + eers_any_lag1_exact + ghg_cap_lag1 | abb + year,
                 data = d50 %>% filter(EverDeregulated == 0), cluster = ~abb)
m_j_der <- feols(ln_res_ind_ratio ~ rps_bind_any_lag1 + eers_any_lag1_exact + ghg_cap_lag1 | abb + year,
                 data = d50 %>% filter(EverDeregulated == 1), cluster = ~abb)

wald_res <- bind_rows(
  wald_pair(m_j_bin, "rps_bind_any_lag1", "ghg_cap_lag1", "Full50_Binary_Joint"),
  wald_pair(m_j_bin, "eers_any_lag1_exact", "ghg_cap_lag1", "Full50_Binary_Joint"),
  wald_pair(m_j_en,  "rps_bind_any_lag1", "ghg_cap_enact_lag1", "Full50_Binary_EnactCap"),
  wald_pair(m_j_en,  "eers_any_lag1_exact", "ghg_cap_enact_lag1", "Full50_Binary_EnactCap"),
  wald_pair(m_j_std, "z_rps_pct", "z_cap", "Full50_1SD_Joint"),
  wald_pair(m_j_std, "z_eers", "z_cap", "Full50_1SD_Joint"),
  wald_pair(m_j_reg, "rps_bind_any_lag1", "ghg_cap_lag1", "Full50_RegulatedPUC_Binary"),
  wald_pair(m_j_reg, "eers_any_lag1_exact", "ghg_cap_lag1", "Full50_RegulatedPUC_Binary"),
  wald_pair(m_j_der, "rps_bind_any_lag1", "ghg_cap_lag1", "Full50_Restructured_Binary"),
  wald_pair(m_j_der, "eers_any_lag1_exact", "ghg_cap_lag1", "Full50_Restructured_Binary")
)
write_csv(wald_res, file.path(out_dir, "kill_t3_arm1_wald_vs_cap.csv"))
print(wald_res, width = 220)

# ==============================================================================
# 5. HOSTILE CONFOUNDER & MECHANISM ATTACKS ON FULL 50 (AND HOLDOUT 15)
#    (a) Gas prices (ln_p_ng_ind + ln_p_ng_elec)
#    (b) Industrial composition (sh_elec_ind, ln_es_ind_pc, sh_realgdp_mfg, sh_realgdp_prof)
#    (c) Regulated PUC vs Restructured split & interaction on Full 50 & Holdout 15
#    (d) Lead-1 & Lead-2 Granger placebos
# ==============================================================================
cat("\n=================================================================\n")
cat("5A. CONFOUNDER BATTERY ON FULL 50 (1998-2024 COMPLETE COVARIATE SAMPLE)\n")
cat("=================================================================\n")
d50_24 <- splits24$Full50
conf_pols <- c("irt_audited_2026_lag1", "rps_bind_any_lag1", "x_rps_binding_audited_lag1",
               "lbnl_rps_effective_target_pct_lag1", "eers_any_lag1_exact", "x_eers_lag1", "ghg_cap_lag1")

conf_res <- map_dfr(conf_pols, function(x) {
  d <- d50_24 %>% filter(!is.na(ln_res_ind_ratio), !is.na(.data[[x]]),
                         !is.na(ln_p_ng_ind), !is.na(ln_p_ng_elec),
                         !is.na(sh_elec_ind), !is.na(sh_realgdp_mfg), !is.na(sh_realgdp_prof))
  m0 <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", x, " | abb + year")), data = d, cluster = ~abb)
  m1 <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", x, " + ln_p_ng_ind + ln_p_ng_elec | abb + year")), data = d, cluster = ~abb)
  m2 <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", x, " + sh_elec_ind + sh_realgdp_mfg + sh_realgdp_prof | abb + year")), data = d, cluster = ~abb)
  m3 <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", x, " + ln_p_ng_ind + ln_p_ng_elec + sh_elec_ind + ln_es_ind_pc + sh_realgdp_mfg + sh_realgdp_prof | abb + year")), data = d, cluster = ~abb)
  tibble(
    policy = x, n_obs = nobs(m0),
    b_base = coef(m0)[x], p_base = coeftable(m0)[x, 4],
    b_gas  = coef(m1)[x], p_gas  = coeftable(m1)[x, 4],
    b_ind  = coef(m2)[x], p_ind  = coeftable(m2)[x, 4],
    b_all  = coef(m3)[x], se_all = coeftable(m3)[x, 2], p_all = coeftable(m3)[x, 4]
  )
})
write_csv(conf_res, file.path(out_dir, "kill_t3_arm1_confounders_full50.csv"))
print(conf_res, width = 220)

cat("\n--- 5B. REGULATED PUC vs RESTRUCTURED SPLIT-SAMPLE & INTERACTION (FULL 50 & HOLDOUT 15) ---\n")
reg_split <- bind_rows(
  map_dfr(conf_pols, ~ run_twfe(splits25$Full50 %>% filter(EverDeregulated == 0), "ln_res_ind_ratio", .x, "Full50_Regulated")),
  map_dfr(conf_pols, ~ run_twfe(splits25$Full50 %>% filter(EverDeregulated == 1), "ln_res_ind_ratio", .x, "Full50_Restructured")),
  map_dfr(conf_pols, ~ run_twfe(splits25$Holdout15 %>% filter(EverDeregulated == 0), "ln_res_ind_ratio", .x, "Hold15_Regulated")),
  map_dfr(conf_pols, ~ run_twfe(splits25$Holdout15 %>% filter(EverDeregulated == 1), "ln_res_ind_ratio", .x, "Hold15_Restructured")),
  map_dfr(conf_pols, ~ run_twfe(splits25$Discovery35 %>% filter(EverDeregulated == 0), "ln_res_ind_ratio", .x, "Disc35_Regulated")),
  map_dfr(conf_pols, ~ run_twfe(splits25$Discovery35 %>% filter(EverDeregulated == 1), "ln_res_ind_ratio", .x, "Disc35_Restructured"))
)
write_csv(reg_split, file.path(out_dir, "kill_t3_arm1_regulated_vs_restructured.csv"))
print(reg_split %>%
        mutate(sig = case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
               cell = sprintf("%+.4f%s (p=%.3f, G=%d)", beta, sig, p_val, n_states)) %>%
        select(policy, sample, cell) %>%
        pivot_wider(names_from = sample, values_from = cell),
      width = 240)

cat("\n--- 5C. LEAD-1 / LEAD-2 GRANGER PLACEBOS ON FULL 50 (ln_res_ind_ratio) ---\n")
# Test 1: Adding lead1 and lead2 alongside lag1 (strict exogeneity: future policy should NOT predict current ratio conditional on current/past policy!)
# Test 2: Pure pre-treatment lead test (restricting to observations with D_t == 0 & D_{t-1} == 0: does D_{t+1} or D_{t+2} predict Y_t?)
lead_rows <- list()
for (spec in list(
  list(name = "RPS_bind_any", lag1 = "rps_bind_any_lag1", curr = "rps_bind_any", l1 = "rps_bind_any_lead1", l2 = "rps_bind_any_lead2", is_bin = TRUE),
  list(name = "EERS_any",     lag1 = "eers_any_lag1_exact", curr = "eers_any",   l1 = "eers_any_lead1",     l2 = "eers_any_lead2",     is_bin = TRUE),
  list(name = "x_EERS",       lag1 = "x_eers_lag1",       curr = "x_eers",       l1 = "x_eers_lead1",       l2 = "x_eers_lead2",       is_bin = FALSE),
  list(name = "IRT_2026",     lag1 = "irt_audited_2026_lag1", curr = "irt_audited_2026", l1 = "irt_lead1", l2 = "irt_lead2",          is_bin = FALSE)
)) {
  d <- splits25$Full50 %>% filter(!is.na(ln_res_ind_ratio), !is.na(.data[[spec$lag1]]), !is.na(.data[[spec$l2]]))
  # Joint lag1 + lead1 + lead2
  m_j <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", spec$lag1, " + ", spec$l1, " + ", spec$l2, " | abb + year")),
               data = d, cluster = ~abb)
  ct_j <- coeftable(m_j)
  # Pure pre-treatment placebo (for binary treatments)
  b_pre1 <- NA_real_; p_pre1 <- NA_real_; b_pre2 <- NA_real_; p_pre2 <- NA_real_
  if (spec$is_bin) {
    d_pre <- splits25$Full50 %>% filter(.data[[spec$curr]] == 0, .data[[spec$lag1]] == 0, !is.na(.data[[spec$l1]]), !is.na(.data[[spec$l2]]))
    m_p1 <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", spec$l1, " | abb + year")), data = d_pre, cluster = ~abb)
    m_p2 <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", spec$l2, " | abb + year")), data = d_pre, cluster = ~abb)
    b_pre1 <- coef(m_p1)[1]; p_pre1 <- coeftable(m_p1)[1, 4]
    b_pre2 <- coef(m_p2)[1]; p_pre2 <- coeftable(m_p2)[1, 4]
  }
  lead_rows[[length(lead_rows) + 1]] <- tibble(
    policy = spec$name,
    b_lag1_joint = ct_j[spec$lag1, 1], p_lag1_joint = ct_j[spec$lag1, 4],
    b_lead1_joint = ct_j[spec$l1, 1],  p_lead1_joint = ct_j[spec$l1, 4],
    b_lead2_joint = ct_j[spec$l2, 1],  p_lead2_joint = ct_j[spec$l2, 4],
    b_pure_pre_lead1 = b_pre1, p_pure_pre_lead1 = p_pre1,
    b_pure_pre_lead2 = b_pre2, p_pure_pre_lead2 = p_pre2
  )
}
lead_df <- bind_rows(lead_rows)
write_csv(lead_df, file.path(out_dir, "kill_t3_arm1_lead_placebos.csv"))
print(lead_df, width = 220)

# ==============================================================================
# 6. 50-STATE LOSO, 4-REGION LORO, 1,000-PERM RI (STATE-CLUSTERED), & SENSEMAKR
# ==============================================================================
cat("\n=================================================================\n")
cat("6A. 50-STATE LOSO & 4-REGION LORO ON FULL 50 (ln_res_ind_ratio)\n")
cat("=================================================================\n")
key_arm1 <- c("irt_audited_2026_lag1", "rps_bind_any_lag1", "eers_any_lag1_exact", "x_eers_lag1", "ghg_cap_lag1")

loso_df <- map_dfr(key_arm1, function(x) {
  map_dfr(sort(unique(splits25$Full50$abb)), function(st) {
    d <- splits25$Full50 %>% filter(abb != st, !is.na(ln_res_ind_ratio), !is.na(.data[[x]]))
    m <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", x, " | abb + year")), data = d, cluster = ~abb)
    ct <- coeftable(m)
    tibble(policy = x, dropped = st, beta = ct[x, 1], se = ct[x, 2], p_val = ct[x, 4])
  })
})
write_csv(loso_df, file.path(out_dir, "kill_t3_arm1_loso50.csv"))
loso_sum <- loso_df %>%
  group_by(policy) %>%
  summarise(
    min_b = min(beta), min_st = dropped[which.min(beta)],
    max_b = max(beta), max_st = dropped[which.max(beta)],
    max_p = max(p_val), max_p_st = dropped[which.max(p_val)],
    n_p_lt_05 = sum(p_val < 0.05), n_p_lt_10 = sum(p_val < 0.10),
    .groups = "drop"
  )
print(loso_sum, width = 200)

# 4-Region LORO (census_region)
loro_df <- map_dfr(key_arm1, function(x) {
  map_dfr(sort(unique(splits25$Full50$census_region)), function(reg) {
    d <- splits25$Full50 %>% filter(census_region != reg, !is.na(ln_res_ind_ratio), !is.na(.data[[x]]))
    m <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", x, " | abb + year")), data = d, cluster = ~abb)
    ct <- coeftable(m)
    tibble(policy = x, dropped_region = reg, n_states = n_distinct(d$abb),
           beta = ct[x, 1], se = ct[x, 2], p_val = ct[x, 4])
  })
})
write_csv(loro_df, file.path(out_dir, "kill_t3_arm1_loro4.csv"))
print(loro_df %>%
        mutate(sig = case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
               cell = sprintf("%+.4f%s (p=%.3f)", beta, sig, p_val)) %>%
        select(policy, dropped_region, cell) %>%
        pivot_wider(names_from = dropped_region, values_from = cell),
      width = 200)

# 1,000-Permutation Randomization Inference (permuting entire state treatment paths across 50 states!)
cat("\n--- 6B. 1,000-PERMUTATION RI (WHOLE-STATE PATH PERMUTATION) ON FULL 50 ---\n")
set.seed(20260412)
B_perm <- 1000
run_ri_panel <- function(data, yvar, xvar, B = 1000) {
  d <- data %>% select(abb, year, Y = all_of(yvar), X = all_of(xvar)) %>% filter(!is.na(Y))
  # Demean Y by abb + year once (exact FWL)
  # Wait: if X has any NA (e.g. CA 2025 for x_eers_lag1), drop those rows or permute full balanced state-year panel!
  d_obs <- d %>% filter(!is.na(X))
  m_obs <- feols(Y ~ X | abb + year, data = d_obs, cluster = ~abb)
  b_obs <- unname(coef(m_obs)[1])
  t_obs <- unname(coeftable(m_obs)[1, 3])

  # Build wide state x year matrix for X and Y (for fast exact whole-state permutation)
  states <- sort(unique(d$abb))
  yrs    <- sort(unique(d$year))
  Y_mat <- d %>% select(abb, year, Y) %>% pivot_wider(names_from = year, values_from = Y) %>% arrange(abb) %>% select(-abb) %>% as.matrix()
  X_mat <- d %>% select(abb, year, X) %>% pivot_wider(names_from = year, values_from = X) %>% arrange(abb) %>% select(-abb) %>% as.matrix()
  n_st <- nrow(Y_mat)

  # Pre-compute double-demeaned Y_mat (when X has no NAs, exact FWL beta = sum(Y_dd * X_dd) / sum(X_dd^2)!)
  # If X has any NAs, handle cleanly inside loop via demeaned regression on non-NA cells
  has_na_x <- any(is.na(X_mat))
  if (!has_na_x) {
    dm <- function(M) {
      r_m <- rowMeans(M); c_m <- colMeans(M); g_m <- mean(M)
      M - outer(r_m, rep(1, ncol(M))) - outer(rep(1, nrow(M)), c_m) + g_m
    }
    Y_dd <- dm(Y_mat)
    X_dd <- dm(X_mat)
    denom <- sum(X_dd^2)
    b_perm <- numeric(B)
    for (b in seq_len(B)) {
      idx <- sample.int(n_st)
      b_perm[b] <- sum(Y_dd * X_dd[idx, , drop = FALSE]) / denom
    }
  } else {
    b_perm <- numeric(B)
    for (b in seq_len(B)) {
      idx <- sample.int(n_st)
      Xp <- X_mat[idx, , drop = FALSE]
      ok <- !is.na(Xp) & !is.na(Y_mat)
      dp <- tibble(
        abb = rep(states, times = ncol(Y_mat))[as.vector(ok)],
        year = rep(yrs, each = n_st)[as.vector(ok)],
        Y = Y_mat[ok], X = Xp[ok]
      )
      b_perm[b] <- unname(coef(feols(Y ~ X | abb + year, data = dp))[1])
    }
  }
  p_ri_two <- (1 + sum(abs(b_perm) >= abs(b_obs))) / (B + 1)
  p_ri_one <- (1 + sum(b_perm >= b_obs)) / (B + 1)
  tibble(policy = xvar, b_obs = b_obs, t_obs = t_obs,
         perm_sd = sd(b_perm), p_ri_two = p_ri_two, p_ri_one = p_ri_one)
}

ri_res <- bind_rows(
  map_dfr(key_arm1, ~ run_ri_panel(splits25$Full50, "ln_res_ind_ratio", .x, B_perm)),
  run_ri_panel(splits25$Full50 %>% filter(EverDeregulated == 0), "ln_res_ind_ratio", "irt_audited_2026_lag1", B_perm) %>%
    mutate(policy = "RegPUC_irt_audited_2026_lag1")
)
write_csv(ri_res, file.path(out_dir, "kill_t3_arm1_ri1000.csv"))
print(ri_res, width = 200)

# sensemakr (RV_q, RV_qa) using within-state/year demeaned Full 50 data (with cluster-adjusted conservative t-stat AND OLS t-stat!)
cat("\n--- 6C. SENSEMAKR (RV_q, RV_qa) ON FULL 50 (BOTH CLUSTER-ROBUST t-STAT & BENCHMARKED) ---\n")
sm_res <- map_dfr(key_arm1, function(x) {
  d <- splits24$Full50 %>%
    filter(!is.na(ln_res_ind_ratio), !is.na(.data[[x]]), !is.na(ln_p_ng_ind), !is.na(sh_elec_ind))
  # Cluster-robust feols with controls (ln_p_ng_ind, sh_elec_ind)
  m_fe <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", x, " + ln_p_ng_ind + sh_elec_ind | abb + year")),
                data = d, cluster = ~abb)
  ct <- coeftable(m_fe)
  t_cl <- ct[x, "t value"]
  df_cl <- n_distinct(d$abb) - 1 # conservative cluster df = 49!

  # Exact Cinelli-Hazlett formulas using conservative cluster-robust t_cl & dof = 49
  rv_q_cl  <- robustness_value(t_statistic = t_cl, dof = df_cl, q = 1, alpha = 1)
  rv_qa_cl <- robustness_value(t_statistic = t_cl, dof = df_cl, q = 1, alpha = 0.05)
  pr2_cl   <- partial_r2(t_statistic = t_cl, dof = df_cl)

  # Also standard sensemakr on FWL demeaned OLS (dof = N - G - T - k) with benchmark = ln_p_ng_ind, sh_elec_ind
  d_dm <- d %>%
    mutate(
      y_dm = resid(feols(ln_res_ind_ratio ~ 1 | abb + year, data = d)),
      x_dm = resid(feols(as.formula(paste0(x, " ~ 1 | abb + year")), data = d)),
      ng_dm = resid(feols(ln_p_ng_ind ~ 1 | abb + year, data = d)),
      sh_dm = resid(feols(sh_elec_ind ~ 1 | abb + year, data = d))
    )
  m_ols <- lm(y_dm ~ x_dm + ng_dm + sh_dm, data = d_dm)
  sm <- sensemakr(model = m_ols, treatment = "x_dm", benchmark_covariates = c("ng_dm", "sh_dm"), kd = 1:3)
  ss <- sm$sensitivity_stats
  tibble(
    policy = x, n_obs = nobs(m_fe),
    beta = ct[x, 1], se_cl = ct[x, 2], t_cl = t_cl, p_cl = ct[x, 4],
    pr2_cl = pr2_cl, RV_q_cl = rv_q_cl, RV_qa_cl = rv_qa_cl,
    RV_q_ols = ss$rv_q, RV_qa_ols = ss$rv_qa
  )
})
write_csv(sm_res, file.path(out_dir, "kill_t3_arm1_sensemakr.csv"))
print(sm_res, width = 220)

cat("\nDONE: kill_t3_01_arm1_rate_incidence.R completed cleanly.\n")
