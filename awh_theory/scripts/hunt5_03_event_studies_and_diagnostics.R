#!/usr/bin/env Rscript
# hunt5_03_event_studies_and_diagnostics.R
# Staggered Event Studies (sunab + LP-DiD), Leave-One-State-Out Jackknife,
# Monotonic Olson Gradient (Res > Com > Ind), Fuel-Price Mechanism Check, and RPS Exemption Interaction.
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery")
# STRICT FE DISCIPLINE: ONLY State + Year FE (| abb + year, cluster = ~abb)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(purrr)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory"
out_dir  <- file.path(base_dir, "outputs")

df <- readRDS(file.path(base_dir, "data/theory_panel_1998_2026.rds")) %>%
  filter(split == "discovery") %>%
  arrange(abb, year)
stopifnot(length(unique(df$abb)) == 35, all(df$split == "discovery"), !("DC" %in% df$abb))

df <- df %>%
  group_by(abb) %>%
  mutate(
    electricityprice_com_real2024 = electricityprice_com_nominal * cpi_deflator_to_2024,
    ln_p_elec_com = ifelse(electricityprice_com_real2024 > 0, log(electricityprice_com_real2024), NA_real_),
    ln_res_com_ratio = ln_p_elec_res - ln_p_elec_com,
    ln_com_ind_ratio = ln_p_elec_com - ln_p_elec_ind,
    p_elec_res_minus_ind = electricityprice_res_real2024 - electricityprice_ind_real2024,

    ng_res_real2024 = ifelse(seds_NGRCD > 0, seds_NGRCD * cpi_deflator_to_2024, NA_real_),
    ng_ind_real2024 = ifelse(seds_NGICD > 0, seds_NGICD * cpi_deflator_to_2024, NA_real_),
    ng_elec_real2024 = ifelse(seds_NGEID > 0, seds_NGEID * cpi_deflator_to_2024, NA_real_),
    ln_p_ng_res = ifelse(ng_res_real2024 > 0, log(ng_res_real2024), NA_real_),
    ln_p_ng_ind = ifelse(ng_ind_real2024 > 0, log(ng_ind_real2024), NA_real_),
    ln_p_ng_elec = ifelse(ng_elec_real2024 > 0, log(ng_elec_real2024), NA_real_),
    ln_ng_res_ind_ratio = ifelse(seds_NGRCD > 0 & seds_NGICD > 0, log(seds_NGRCD / seds_NGICD), NA_real_),

    # Lags
    w4_elec_decoupl_lag1 = dplyr::lag(w4_electric_decoupling_21, 1),
    elec_decoupl_full_lag1 = as.integer(w4_elec_decoupl_lag1 == 3),
    elec_decoupl_lram_lag1 = as.integer(w4_elec_decoupl_lag1 == 2),
    elec_decoupl_ge2_lag1 = as.integer(w4_elec_decoupl_lag1 >= 2),
    w4_gas_decoupl_lag1 = dplyr::lag(w4_gas_decoupling_21, 1),
    gas_decoupl_full_lag1 = as.integer(w4_gas_decoupl_lag1 == 3),
    pbf_lag1 = dplyr::lag(environment_publicbenefit_funds_21, 1),
    rps_bind_any_lag1 = as.integer(x_rps_binding_audited_lag1 > 0),
    eers_any_lag1 = as.integer(x_eers_lag1 > 0),

    # Binary indicators at t (for staggered adoption cohort g)
    treat_rps_bind = as.integer(x_rps_binding_audited > 0),
    treat_eers     = as.integer(!is.na(x_eers) & x_eers > 0),
    treat_ghg_cap  = as.integer(environment_ghg_cap_audited > 0),
    treat_dec_full = as.integer(w4_electric_decoupling_21 == 3),
    treat_dec_lram = as.integer(w4_electric_decoupling_21 == 2),
    treat_dec_ge2  = as.integer(w4_electric_decoupling_21 >= 2),
    treat_pbf      = as.integer(environment_publicbenefit_funds_21 > 0),
    treat_gas_dec3 = as.integer(w4_gas_decoupling_21 == 3),
    treat_100_ces  = as.integer(is_100_ces == 1)
  ) %>%
  ungroup()

d98 <- df %>% filter(year >= 1998, year <= 2025)
d98_24 <- df %>% filter(year >= 1998, year <= 2024)

# ==============================================================================
# 1. STAGGERED EVENT STUDIES: SUN & ABRAHAM (sunab) WITH CLEAN abb + year FE
# ==============================================================================
# Exclude always-treated states (first_yr == 1998) for clean pre-trend identification!
run_sunab <- function(data, yvar, treat_var, label, k_min = -5, k_max = 8) {
  # Determine first adoption year per state
  cohorts <- data %>%
    group_by(abb) %>%
    summarise(
      g = ifelse(any(.data[[treat_var]] == 1, na.rm = TRUE),
                 min(year[.data[[treat_var]] == 1], na.rm = TRUE),
                 10000),
      .groups = "drop"
    )
  # Drop always-treated (g == min(data$year))
  min_yr <- min(data$year)
  d <- data %>%
    left_join(cohorts, by = "abb") %>%
    filter(g > min_yr, !is.na(.data[[yvar]]))

  n_treat_states <- length(unique(d$abb[d$g < 10000]))
  n_ctrl_states  <- length(unique(d$abb[d$g == 10000]))
  if (n_treat_states < 3 || n_ctrl_states < 3) return(NULL)

  # Run sunab
  fml <- as.formula(paste0(yvar, " ~ sunab(g, year, ref.p = -1) | abb + year"))
  m <- tryCatch(feols(fml, data = d, cluster = ~abb), error = function(e) NULL)
  if (is.null(m)) return(NULL)

  # Aggregate to period-level event study cleanly so coeftable and vcov match 1-to-1
  m_per <- tryCatch(summary(m, agg = "period"), error = function(e) NULL)
  if (is.null(m_per)) return(NULL)
  ct <- as.data.frame(coeftable(m_per))
  ct$term <- rownames(ct)
  es <- ct %>%
    filter(grepl("^year::", term)) %>%
    mutate(rel_t = as.numeric(sub("^year::", "", term))) %>%
    filter(rel_t >= k_min, rel_t <= k_max) %>%
    transmute(
      sample = label, outcome = yvar, treatment = treat_var,
      n_treat = n_treat_states, n_ctrl = n_ctrl_states, n_obs = nobs(m),
      rel_t = rel_t, est = Estimate, se = `Std. Error`, p_val = `Pr(>|t|)`
    )

  # Summary via summary(m, agg = "ATT") and custom pre/post linear combinations
  att_sum <- tryCatch({
    s_att <- summary(m, agg = "ATT")
    ct_att <- coeftable(s_att)
    tibble(att_est = ct_att["ATT", 1], att_se = ct_att["ATT", 2], att_p = ct_att["ATT", 4])
  }, error = function(e) tibble(att_est = NA_real_, att_se = NA_real_, att_p = NA_real_))

  # Compute mean pre (-5..-2) and mean post (0..8) via delta method using vcov of period-aggregated model
  V <- tryCatch(vcov(m_per), error = function(e) NULL)
  get_lincomb <- function(ks) {
    if (is.null(V)) return(c(est = NA_real_, se = NA_real_, p = NA_real_))
    nms <- paste0("year::", ks)
    nms <- intersect(nms, intersect(rownames(ct), rownames(V)))
    if (length(nms) == 0) return(c(est = NA_real_, se = NA_real_, p = NA_real_))
    w <- rep(1 / length(nms), length(nms))
    b <- sum(w * ct[nms, "Estimate"])
    se <- sqrt(as.numeric(t(w) %*% V[nms, nms, drop = FALSE] %*% w))
    p <- 2 * pt(-abs(b / se), df = length(unique(d$abb)) - 1)
    c(est = b, se = se, p = p)
  }
  pre_lc  <- get_lincomb(-5:-2)
  post04  <- get_lincomb(0:4)
  post08  <- get_lincomb(0:8)
  post58  <- get_lincomb(5:8)

  # Joint Wald test of pre-trends (-5..-2)
  pre_nms <- if (!is.null(V)) intersect(paste0("year::", -5:-2), intersect(rownames(ct), rownames(V))) else character(0)
  pre_wald_p <- tryCatch({
    if (length(pre_nms) >= 2) {
      b_pre <- ct[pre_nms, "Estimate"]
      V_pre <- V[pre_nms, pre_nms, drop = FALSE]
      stat <- as.numeric(t(b_pre) %*% solve(V_pre) %*% b_pre) / length(pre_nms)
      pf(stat, df1 = length(pre_nms), df2 = length(unique(d$abb)) - 1, lower.tail = FALSE)
    } else NA_real_
  }, error = function(e) NA_real_)

  sum_row <- tibble(
    sample = label, outcome = yvar, treatment = treat_var,
    n_treat = n_treat_states, n_ctrl = n_ctrl_states, n_obs = nobs(m),
    pre_mean = pre_lc["est"], pre_se = pre_lc["se"], pre_p = pre_lc["p"], pre_wald_p = pre_wald_p,
    post04_est = post04["est"], post04_se = post04["se"], post04_p = post04["p"],
    post08_est = post08["est"], post08_se = post08["se"], post08_p = post08["p"],
    post58_est = post58["est"], post58_se = post58["se"], post58_p = post58["p"],
    att_all_est = att_sum$att_est, att_all_se = att_sum$att_se, att_all_p = att_sum$att_p
  )
  list(es = es, summary = sum_row)
}

treats_elec <- c("treat_rps_bind", "treat_eers", "treat_ghg_cap", "treat_dec_full",
                 "treat_dec_lram", "treat_dec_ge2", "treat_pbf", "treat_100_ces")
outcomes_es <- c("ln_res_ind_ratio", "ln_p_elec_res", "ln_p_elec_ind", "p_elec_res_minus_ind")

sunab_runs <- list()
for (tr in treats_elec) {
  for (y in outcomes_es) {
    sunab_runs[[paste("All35", tr, y, sep = "_")]] <- run_sunab(d98, y, tr, "All35_98_25")
  }
  # Also Regulated PUC subsample (N=24) for ln_res_ind_ratio, ln_p_elec_res, ln_p_elec_ind
  for (y in c("ln_res_ind_ratio", "ln_p_elec_res", "ln_p_elec_ind")) {
    sunab_runs[[paste("Reg24", tr, y, sep = "_")]] <- run_sunab(d98 %>% filter(EverDeregulated == 0), y, tr, "Regulated24_98_25")
  }
}
# Gas decoupling on Gas vs Elec ratio (1998-2024)
for (tr in c("treat_gas_dec3", "treat_rps_bind", "treat_eers", "treat_dec_full", "treat_ghg_cap")) {
  sunab_runs[[paste("Gas", tr, sep = "_")]] <- run_sunab(d98_24, "ln_ng_res_ind_ratio", tr, "All35_98_24_Gas")
}

sunab_summary <- bind_rows(map(sunab_runs, ~ if (!is.null(.x)) .x$summary else NULL))
sunab_es      <- bind_rows(map(sunab_runs, ~ if (!is.null(.x)) .x$es else NULL))
write_csv(sunab_summary, file.path(out_dir, "hunt5_03_sunab_summary.csv"))
write_csv(sunab_es,      file.path(out_dir, "hunt5_03_sunab_event_coefs.csv"))

cat("=================================================================\n")
cat("1. SUN & ABRAHAM (sunab) SUMMARY: ALL 35 DISCOVERY STATES (1998-2025)\n")
cat("=================================================================\n")
print(sunab_summary %>%
        filter(sample == "All35_98_25", outcome == "ln_res_ind_ratio") %>%
        select(treatment, n_treat, n_ctrl, pre_mean, pre_p, pre_wald_p, post04_est, post04_p, post08_est, post08_p, att_all_est, att_all_p),
      n = 20, width = 200)

cat("\n--- SUNAB ON ln_p_elec_res AND ln_p_elec_ind (ALL 35) ---\n")
print(sunab_summary %>%
        filter(sample == "All35_98_25", outcome %in% c("ln_p_elec_res", "ln_p_elec_ind", "p_elec_res_minus_ind")) %>%
        select(outcome, treatment, pre_mean, pre_p, post08_est, post08_p, att_all_est, att_all_p),
      n = 30, width = 200)

cat("\n--- SUNAB IN REGULATED PUC SUBSAMPLE (N=24) ON ln_res_ind_ratio ---\n")
print(sunab_summary %>%
        filter(sample == "Regulated24_98_25", outcome == "ln_res_ind_ratio") %>%
        select(treatment, n_treat, n_ctrl, pre_mean, pre_p, pre_wald_p, post04_est, post04_p, post08_est, post08_p, att_all_est, att_all_p),
      n = 20, width = 200)

cat("\n--- SUNAB CROSS-FUEL ON NATURAL GAS ln_ng_res_ind_ratio (ALL 35, 1998-2024) ---\n")
print(sunab_summary %>%
        filter(sample == "All35_98_24_Gas") %>%
        select(treatment, n_treat, n_ctrl, pre_mean, pre_p, post04_est, post04_p, post08_est, post08_p, att_all_est, att_all_p),
      n = 20, width = 200)

# Print year-by-year event study path for key policies on ln_res_ind_ratio
cat("\n--- YEAR-BY-YEAR SUNAB PATHS ON ln_res_ind_ratio (ALL 35) ---\n")
print(sunab_es %>%
        filter(sample == "All35_98_25", outcome == "ln_res_ind_ratio",
               treatment %in% c("treat_rps_bind", "treat_eers", "treat_dec_ge2", "treat_ghg_cap")) %>%
        mutate(cell = sprintf("%.3f%s", est, case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""))) %>%
        select(rel_t, treatment, cell) %>%
        pivot_wider(names_from = treatment, values_from = cell) %>%
        arrange(rel_t),
      n = 20, width = 160)

# ==============================================================================
# 2. CLEAN LP-DiD (Dube et al. 2025): Δ_h Y_{i,t+h} = Y_{i,t+h} - Y_{i,t-1} on ΔD_{i,t}
#    Restricting to clean controls: D_{i,t+h} == 0 & D_{i,t-1} == 0 (never/not-yet treated!)
# ==============================================================================
run_lpdid <- function(data, yvar, treat_var, label, horizons = c(-4, -3, -2, 0, 1, 2, 3, 4, 5, 6, 7, 8)) {
  d <- data %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(
      D = .data[[treat_var]],
      dD = D - dplyr::lag(D, 1),
      Y = .data[[yvar]],
      Y_tm1 = dplyr::lag(Y, 1)
    ) %>%
    ungroup()

  map_dfr(horizons, function(h) {
    dh <- d %>%
      group_by(abb) %>%
      mutate(
        Y_th = if (h >= 0) dplyr::lead(Y, h) else dplyr::lag(Y, abs(h)),
        D_th = if (h >= 0) dplyr::lead(D, h) else dplyr::lag(D, abs(h)),
        # Clean sample (Dube et al. 2025): either newly treated (dD == 1) OR clean control (D == 0 at t-1, t, and t+h)
        is_newly_treated = (dD == 1),
        is_clean_ctrl = if (h >= 0) (D == 0 & dplyr::lag(D, 1) == 0 & D_th == 0) else (D == 0 & dplyr::lag(D, 1) == 0)
      ) %>%
      ungroup() %>%
      filter(is_newly_treated | is_clean_ctrl) %>%
      mutate(dy = Y_th - Y_tm1) %>%
      filter(!is.na(dy), !is.na(dD))

    n_ev <- sum(dh$is_newly_treated)
    if (n_ev < 3 || nrow(dh) < 30) return(NULL)
    m <- tryCatch(feols(dy ~ dD | year, data = dh, cluster = ~abb), error = function(e) NULL)
    if (is.null(m)) return(NULL)
    ct <- coeftable(m)
    tibble(
      sample = label, outcome = yvar, treatment = treat_var, horizon = h,
      n_events = n_ev, n_obs = nobs(m),
      est = ct["dD", 1], se = ct["dD", 2], p_val = ct["dD", 4]
    )
  })
}

lpdid_res <- bind_rows(
  map_dfr(c("treat_rps_bind", "treat_eers", "treat_ghg_cap", "treat_dec_full", "treat_dec_ge2"), function(tr) {
    bind_rows(
      run_lpdid(d98, "ln_res_ind_ratio", tr, "All35"),
      run_lpdid(d98, "ln_p_elec_res", tr, "All35"),
      run_lpdid(d98, "ln_p_elec_ind", tr, "All35"),
      run_lpdid(d98 %>% filter(EverDeregulated == 0), "ln_res_ind_ratio", tr, "Regulated24")
    )
  }),
  run_lpdid(d98_24, "ln_ng_res_ind_ratio", "treat_gas_dec3", "All35_Gas")
)
write_csv(lpdid_res, file.path(out_dir, "hunt5_03_lpdid_results.csv"))

cat("\n=================================================================\n")
cat("2. CLEAN LP-DiD (Dube et al. 2025) ON ln_res_ind_ratio (ALL 35)\n")
cat("=================================================================\n")
print(lpdid_res %>%
        filter(sample == "All35", outcome == "ln_res_ind_ratio") %>%
        mutate(cell = sprintf("%.3f%s (p=%.2f)", est,
                              case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
                              p_val)) %>%
        select(horizon, treatment, cell) %>%
        pivot_wider(names_from = treatment, values_from = cell) %>%
        arrange(horizon),
      n = 15, width = 200)

cat("\n--- LP-DiD IN REGULATED PUC (N=24) ON ln_res_ind_ratio ---\n")
print(lpdid_res %>%
        filter(sample == "Regulated24", outcome == "ln_res_ind_ratio") %>%
        mutate(cell = sprintf("%.3f%s (p=%.2f)", est,
                              case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
                              p_val)) %>%
        select(horizon, treatment, cell) %>%
        pivot_wider(names_from = treatment, values_from = cell) %>%
        arrange(horizon),
      n = 15, width = 200)

# ==============================================================================
# 3. MONOTONIC OLSON GRADIENT: Res vs Com vs Ind (1998-2025, Clean State + Year FE)
# ==============================================================================
cat("\n=================================================================\n")
cat("3. MONOTONIC OLSON GRADIENT: Res > Com > Ind (1998-2025)\n")
cat("=================================================================\n")
grad_pols <- c("irt_audited_2026_lag1", "policy_zscore_binding_lag1", "rps_bind_any_lag1",
               "x_eers_lag1", "eers_any_lag1", "w4_elec_decoupl_lag1", "environment_ghg_cap_audited_lag1")
grad_outs <- c("ln_p_elec_res", "ln_p_elec_com", "ln_p_elec_ind", "ln_res_com_ratio", "ln_com_ind_ratio", "ln_res_ind_ratio")

grad_res <- map_dfr(grad_outs, function(y) {
  map_dfr(grad_pols, function(x) {
    d <- d98 %>% filter(!is.na(.data[[y]]), !is.na(.data[[x]]))
    m <- feols(as.formula(paste0(y, " ~ ", x, " | abb + year")), data = d, cluster = ~abb)
    ct <- coeftable(m)
    tibble(outcome = y, policy = x, beta = ct[x, 1], se = ct[x, 2], p_val = ct[x, 4])
  })
})
write_csv(grad_res, file.path(out_dir, "hunt5_03_olson_gradient.csv"))
print(grad_res %>%
        mutate(cell = sprintf("%.4f%s (p=%.3f)", beta,
                              case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
                              p_val)) %>%
        select(policy, outcome, cell) %>%
        pivot_wider(names_from = outcome, values_from = cell),
      width = 240)

# ==============================================================================
# 4. FUEL-PRICE MECHANISM & INDUSTRIAL EXEMPTION DIAGNOSTICS (1998-2024)
# ==============================================================================
cat("\n=================================================================\n")
cat("4. CONTROLLING FOR LOCAL NATURAL GAS PRICES (ln_p_ng_ind, ln_p_ng_elec) & RPS EXEMPTION\n")
cat("=================================================================\n")
# Does controlling for industrial / electric natural gas price make the electricity rate-shifting STRONGER or WEAKER?
fuel_res <- map_dfr(c("irt_audited_2026_lag1", "policy_zscore_binding_lag1", "rps_bind_any_lag1", "x_eers_lag1", "eers_any_lag1", "environment_ghg_cap_audited_lag1"), function(x) {
  d <- d98_24 %>% filter(!is.na(ln_res_ind_ratio), !is.na(.data[[x]]), !is.na(ln_p_ng_ind), !is.na(ln_p_ng_elec))
  m0 <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", x, " | abb + year")), data = d, cluster = ~abb)
  m1 <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", x, " + ln_p_ng_ind | abb + year")), data = d, cluster = ~abb)
  m2 <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", x, " + ln_p_ng_ind + ln_p_ng_elec | abb + year")), data = d, cluster = ~abb)
  tibble(
    policy = x, n_obs = nobs(m0),
    b_base = coef(m0)[x], p_base = coeftable(m0)[x, 4],
    b_ctrl_ngind = coef(m1)[x], p_ctrl_ngind = coeftable(m1)[x, 4], b_ngind = coef(m1)["ln_p_ng_ind"], p_ngind = coeftable(m1)["ln_p_ng_ind", 4],
    b_ctrl_both = coef(m2)[x], p_ctrl_both = coeftable(m2)[x, 4]
  )
})
write_csv(fuel_res, file.path(out_dir, "hunt5_03_fuel_control_diag.csv"))
print(fuel_res, width = 200)

# Check RPS exempt load share among RPS states: does higher exemption share correlate with wider Res/Ind ratio?
cat("\n--- RPS EXEMPT LOAD SHARE & EFFECTIVE vs HEADLINE TARGET (2000-2025) ---\n")
d_rps_ex <- d98 %>%
  filter(year >= 2000) %>%
  mutate(
    exempt_share_0 = ifelse(is.na(rps_exempt_load_share), 0, rps_exempt_load_share),
    rps_eff_x_exempt = lbnl_rps_effective_target_pct_lag1 * exempt_share_0
  )
m_ex1 <- feols(ln_res_ind_ratio ~ x_rps_binding_audited_lag1 + rps_headline_minus_eff | abb + year, data = d_rps_ex, cluster = ~abb)
m_ex2 <- feols(ln_res_ind_ratio ~ rps_bind_any_lag1 + exempt_share_0 | abb + year, data = d_rps_ex, cluster = ~abb)
print(etable(m_ex1, m_ex2))

# ==============================================================================
# 5. LEAVE-ONE-STATE-OUT JACKKNIFE SENSITIVITY (All 35 & Regulated 24)
# ==============================================================================
cat("\n=================================================================\n")
cat("5. LEAVE-ONE-STATE-OUT JACKKNIFE SENSITIVITY ON ln_res_ind_ratio\n")
cat("=================================================================\n")
jk_specs <- list(
  list(name = "All35_IRT",  data = d98, x = "irt_audited_2026_lag1"),
  list(name = "All35_RPS",  data = d98, x = "rps_bind_any_lag1"),
  list(name = "All35_EERS", data = d98, x = "x_eers_lag1"),
  list(name = "All35_EERS_any", data = d98, x = "eers_any_lag1"),
  list(name = "Reg24_IRT",  data = d98 %>% filter(EverDeregulated == 0), x = "irt_audited_2026_lag1"),
  list(name = "Reg24_EERS", data = d98 %>% filter(EverDeregulated == 0), x = "x_eers_lag1"),
  list(name = "Reg24_RPS",  data = d98 %>% filter(EverDeregulated == 0), x = "rps_bind_any_lag1")
)

jk_all <- map_dfr(jk_specs, function(sp) {
  states <- unique(sp$data$abb)
  map_dfr(states, function(st) {
    d <- sp$data %>% filter(abb != st, !is.na(ln_res_ind_ratio), !is.na(.data[[sp$x]]))
    m <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", sp$x, " | abb + year")), data = d, cluster = ~abb)
    ct <- coeftable(m)
    tibble(spec = sp$name, dropped_state = st, beta = ct[sp$x, 1], se = ct[sp$x, 2], p_val = ct[sp$x, 4])
  })
})
write_csv(jk_all, file.path(out_dir, "hunt5_03_jackknife.csv"))

jk_sum <- jk_all %>%
  group_by(spec) %>%
  summarise(
    min_beta = min(beta), min_state = dropped_state[which.min(beta)],
    max_beta = max(beta), max_state = dropped_state[which.max(beta)],
    max_p = max(p_val), max_p_state = dropped_state[which.max(p_val)],
    pct_p_lt_05 = 100 * mean(p_val < 0.05),
    pct_p_lt_10 = 100 * mean(p_val < 0.10),
    .groups = "drop"
  )
print(jk_sum, width = 200)
