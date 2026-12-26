#!/usr/bin/env Rscript
# kill_t5_03_arm3_bifurcation_posterior.R
# Hostile Reviewer 2 Kill-Test for Candidate Theory 5, Arm 3:
#   - Two-Club Policy Bifurcation (1998-2026) vs Unbifurcated Renewables/Emissions
#   - Discovery 35, Holdout 15, and Full 50
#   - 200-draw IRT posterior propagation (Rubin's Rules strictly on .draw!)
#   - Hunter 6 WY/ID 2020-2026 IRT upward drift audit vs non-IRT bidirectional divergence
#   - 50-state LOSO, 4-region LORO, 1000-perm RI, sensemakr

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(lmtest)
  library(sensemakr)
})

panel_path <- "awh_theory/data/theory_panel_1998_2026.rds"
post_path  <- "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit/data_clean/irt_outputs/irt_audited_1998_2026_posterior200.rds"
out_dir    <- "awh_theory/outputs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

df50 <- readRDS(panel_path) %>% filter(split != "dc_special")
stopifnot(n_distinct(df50$abb) == 50, nrow(df50) == 50 * 29)

# Helper functions matching hunt4_03 & hunt4_05 exactly
sarle_bc <- function(x) {
  x <- x[!is.na(x)]; n <- length(x)
  if (n < 4 || sd(x) == 0) return(NA_real_)
  m <- mean(x); s <- sd(x)
  g1 <- mean((x - m)^3) / (s^3) * (n^2 / ((n - 1) * (n - 2)))
  k_excess <- (n * (n + 1) / ((n - 1) * (n - 2) * (n - 3))) * sum(((x - m) / s)^4) -
    (3 * (n - 1)^2 / ((n - 2) * (n - 3)))
  denom <- k_excess + (3 * (n - 1)^2 / ((n - 2) * (n - 3)))
  (g1^2 + 1) / denom
}

gmm2_test <- function(x) {
  x <- x[!is.na(x)]; n <- length(x)
  if (n < 10 || sd(x) == 0) return(c(bic_diff = NA_real_, ashman_d = NA_real_, mu_gap = NA_real_))
  ll1 <- sum(dnorm(x, mean(x), sqrt(mean((x - mean(x))^2)), log = TRUE))
  bic1 <- -2 * ll1 + 2 * log(n)
  best_ll2 <- -Inf; best_par <- NULL
  qs <- quantile(x, c(0.2, 0.35, 0.65, 0.8))
  starts <- list(c(qs[1], qs[4]), c(qs[2], qs[3]), c(min(x) + 0.2 * diff(range(x)), max(x) - 0.2 * diff(range(x))))
  for (st in starts) {
    mu <- sort(as.numeric(st)); sd_v <- rep(sd(x) * 0.5, 2); pi_v <- c(0.5, 0.5)
    for (iter in 1:150) {
      d1 <- pi_v[1] * dnorm(x, mu[1], pmax(sd_v[1], 1e-3))
      d2 <- pi_v[2] * dnorm(x, mu[2], pmax(sd_v[2], 1e-3))
      tot <- d1 + d2 + 1e-300; r1 <- d1 / tot; r2 <- d2 / tot
      n1 <- sum(r1); n2 <- sum(r2)
      if (n1 < 2 || n2 < 2) break
      pi_v <- c(n1 / n, n2 / n)
      mu <- c(sum(r1 * x) / n1, sum(r2 * x) / n2)
      sd_v <- c(sqrt(sum(r1 * (x - mu[1])^2) / n1 + 1e-4), sqrt(sum(r2 * (x - mu[2])^2) / n2 + 1e-4))
    }
    ll2 <- sum(log(pi_v[1] * dnorm(x, mu[1], pmax(sd_v[1], 1e-3)) +
                     pi_v[2] * dnorm(x, mu[2], pmax(sd_v[2], 1e-3)) + 1e-300))
    if (ll2 > best_ll2) { best_ll2 <- ll2; best_par <- list(mu = mu, sd = sd_v) }
  }
  bic2 <- -2 * best_ll2 + 5 * log(n)
  ord <- order(best_par$mu)
  mu <- best_par$mu[ord]; sd_v <- best_par$sd[ord]
  ashman_d <- sqrt(2) * abs(mu[2] - mu[1]) / sqrt(sd_v[1]^2 + sd_v[2]^2)
  c(bic_diff = bic1 - bic2, ashman_d = ashman_d, mu_gap = mu[2] - mu[1])
}

compute_dip <- function(x) {
  x <- sort(x[!is.na(x)]); n <- length(x)
  if (n < 4 || x[1] == x[n]) return(0)
  gcm_max_dev <- function(xs, ys_low, ys_high) {
    k <- length(xs); if (k <= 2) return(0)
    hull <- c(1L, 2L)
    for (i in 3:k) {
      while (length(hull) >= 2) {
        j2 <- hull[length(hull)]; j1 <- hull[length(hull) - 1]
        s1 <- (ys_high[j2] - ys_high[j1]) / max(xs[j2] - xs[j1], 1e-12)
        s2 <- (ys_high[i] - ys_high[j2]) / max(xs[i] - xs[j2], 1e-12)
        if (s2 <= s1) hull <- hull[-length(hull)] else break
      }
      hull <- c(hull, i)
    }
    gcm <- approx(xs[hull], ys_high[hull], xout = xs, ties = "ordered")$y
    max(pmax(0, ys_low - gcm))
  }
  lcm_max_dev <- function(xs, ys_low, ys_high) {
    k <- length(xs); if (k <= 2) return(0)
    hull <- c(1L, 2L)
    for (i in 3:k) {
      while (length(hull) >= 2) {
        j2 <- hull[length(hull)]; j1 <- hull[length(hull) - 1]
        s1 <- (ys_low[j2] - ys_low[j1]) / max(xs[j2] - xs[j1], 1e-12)
        s2 <- (ys_low[i] - ys_low[j2]) / max(xs[i] - xs[j2], 1e-12)
        if (s2 >= s1) hull <- hull[-length(hull)] else break
      }
      hull <- c(hull, i)
    }
    lcm <- approx(xs[hull], ys_low[hull], xout = xs, ties = "ordered")$y
    max(pmax(0, lcm - ys_high))
  }
  y_hi <- (1:n) / n; y_lo <- (0:(n - 1)) / n; best <- Inf
  for (m in 1:n) {
    dL <- gcm_max_dev(x[1:m], y_lo[1:m], y_hi[1:m])
    dR <- lcm_max_dev(x[m:n], y_lo[m:n], y_hi[m:n])
    d_m <- 0.5 * max(dL, dR)
    if (d_m < best) best <- d_m
  }
  best
}

# Precompute uniform null distributions for Dip test (N=15, 35, 50)
set.seed(42)
dip_null_15 <- replicate(1000, compute_dip(runif(15)))
dip_null_35 <- replicate(1000, compute_dip(runif(35)))
dip_null_50 <- replicate(1000, compute_dip(runif(50)))
dip_null_map <- list("15" = dip_null_15, "35" = dip_null_35, "50" = dip_null_50)

# Standardize ideology within each sample (and define Blue/Purple/Red terciles)
prep_sample <- function(dat) {
  sb <- dat %>%
    filter(year == 2020) %>%
    transmute(
      abb,
      z_pre21_ideo = as.numeric(scale(pre21_Ideology)),
      z_base_ideo  = as.numeric(scale(Base_Ideology)),
      pre21_club = factor(ntile(pre21_Ideology, 3), levels = c(1, 2, 3), labels = c("Blue", "Purple", "Red")),
      base_club  = factor(ntile(Base_Ideology, 3),  levels = c(1, 2, 3), labels = c("Blue", "Purple", "Red"))
    )
  dat %>%
    left_join(sb, by = "abb") %>%
    mutate(
      era = factor(case_when(
        year <= 2008 ~ "1_1998_2008",
        year <= 2014 ~ "2_2009_2014",
        year <= 2020 ~ "3_2015_2020",
        TRUE         ~ "4_2021_2026"
      ), levels = c("1_1998_2008", "2_2009_2014", "3_2015_2020", "4_2021_2026"))
    )
}

s_d35 <- prep_sample(df50 %>% filter(split == "discovery"))
s_h15 <- prep_sample(df50 %>% filter(split == "holdout"))
s_f50 <- prep_sample(df50)

# ==============================================================================
# 3A. YEARLY BIMODALITY & CLUB-GAP TRAJECTORY (DISC 35, HOLDOUT 15, FULL 50)
# ==============================================================================
cat("======================================================================\n")
cat("3A. BIMODALITY, CLUB GAP & R2(pre21_Ideology): DISC 35, HOLDOUT 15, FULL 50\n")
cat("======================================================================\n")

dist_vars <- c("irt_audited_2026", "policy_count_binding", "lbnl_rps_effective_target_pct",
               "wind_plus_solar_pct", "coalgen_pct", "ln_co2_elec_pc", "ln_co2_total_pc",
               "ln_co2_nonelec_pc", "ln_p_elec_res")

compute_dist <- function(dat, label) {
  n_st <- as.character(n_distinct(dat$abb))
  null_d <- dip_null_map[[n_st]]
  lapply(dist_vars, function(v) {
    lapply(1998:2026, function(yr) {
      sub <- dat %>% filter(year == yr, !is.na(.data[[v]]))
      if (nrow(sub) < 12) return(NULL)
      x <- sub[[v]]
      gm <- gmm2_test(x)
      d_obs <- compute_dip(x)
      p_dip <- if (!is.null(null_d) && nrow(sub) == as.integer(n_st)) mean(null_d >= d_obs) else NA_real_
      mb <- mean(x[sub$pre21_club == "Blue"]); mr <- mean(x[sub$pre21_club == "Red"])
      sb <- sd(x[sub$pre21_club == "Blue"]);   sr <- sd(x[sub$pre21_club == "Red"])
      pool_sd <- sqrt(0.5 * (sb^2 + sr^2))
      r2_p21 <- if (sd(x) > 0) summary(lm(x ~ sub$pre21_Ideology))$r.squared else NA_real_
      r2_base <- if (sd(x) > 0) summary(lm(x ~ sub$Base_Ideology))$r.squared else NA_real_
      tibble(
        sample = label, var = v, year = yr, n = nrow(sub),
        mean = mean(x), sd = sd(x),
        sarle_bc = sarle_bc(x), gmm_bic_diff = gm["bic_diff"], ashman_d = gm["ashman_d"],
        dip_stat = d_obs, dip_p = p_dip,
        blue_minus_red = mb - mr, cohen_d_clubs = (mb - mr) / pool_sd,
        r2_pre21_ideo = r2_p21, r2_base_ideo = r2_base
      )
    }) %>% bind_rows()
  }) %>% bind_rows()
}

dist_all <- bind_rows(
  compute_dist(s_d35, "Discovery_35"),
  compute_dist(s_h15, "Holdout_15"),
  compute_dist(s_f50, "Full_50")
)
write_csv(dist_all, file.path(out_dir, "kill_t5_arm3_bifurcation_yearly.csv"))

cat("--- irt_audited_2026 MILESTONE YEARS (DISC 35 vs HOLDOUT 15 vs FULL 50) ---\n")
print(dist_all %>%
        filter(var == "irt_audited_2026", year %in% c(2000, 2008, 2014, 2020, 2023, 2026)) %>%
        select(sample, year, sd, sarle_bc, gmm_bic_diff, ashman_d, dip_stat, dip_p, blue_minus_red, cohen_d_clubs, r2_pre21_ideo) %>%
        mutate(across(where(is.numeric) & !matches("year"), ~ round(.x, 3))),
      n = 30, width = 180)

cat("\n--- FULL 50 ALL 9 VARIABLES: 2000 vs 2008 vs 2020 vs 2024/2026 ---\n")
print(dist_all %>%
        filter(sample == "Full_50", year %in% c(2000, 2008, 2020, 2024, 2026)) %>%
        select(var, year, sd, sarle_bc, ashman_d, dip_p, blue_minus_red, cohen_d_clubs, r2_pre21_ideo) %>%
        mutate(across(where(is.numeric) & !matches("year"), ~ round(.x, 3))),
      n = 60, width = 160)

# ==============================================================================
# 3B. STATE + YEAR FE ERA x IDEOLOGY MODELS (DISC 35, HOLDOUT 15, FULL 50)
# ==============================================================================
cat("\n======================================================================\n")
cat("3B. STATE + YEAR FE: ERA x z_pre21_ideo & z_base_ideo (STRICT FE)\n")
cat("======================================================================\n")

outcomes_era <- c("irt_audited_2026", "policy_count_binding", "lbnl_rps_effective_target_pct",
                  "wind_plus_solar_pct", "coalgen_pct", "ln_co2_elec_pc",
                  "ln_co2_total_pc", "ln_co2_nonelec_pc", "ln_p_elec_res")

run_era_fe <- function(dat, label) {
  rows <- list()
  for (y in outcomes_era) {
    for (idv in c("z_pre21_ideo", "z_base_ideo")) {
      sub <- dat %>% filter(!is.na(.data[[y]]), !is.na(.data[[idv]]))
      fit <- feols(as.formula(paste0(y, " ~ i(era, ", idv, ", ref = '1_1998_2008') | abb + year")),
                   data = sub, cluster = ~abb)
      ct <- coeftest(fit)
      rows[[paste(y, idv, sep = "__")]] <- tibble(
        sample = label, outcome = y, ideo_var = idv, n_obs = fit$nobs,
        era = gsub(paste0("era::(.*):", idv), "\\1", rownames(ct)),
        est = ct[, 1], se = ct[, 2], t_stat = ct[, 3], p_val = ct[, 4]
      )
    }
  }
  bind_rows(rows)
}

era_all <- bind_rows(
  run_era_fe(s_d35, "Discovery_35"),
  run_era_fe(s_h15, "Holdout_15"),
  run_era_fe(s_f50, "Full_50")
)
write_csv(era_all, file.path(out_dir, "kill_t5_arm3_era_twfe.csv"))

cat("--- 2021-2026 ERA x z_pre21_ideo (ref=1998-2008): DISC 35 vs HOLDOUT 15 vs FULL 50 ---\n")
print(era_all %>%
        filter(ideo_var == "z_pre21_ideo", era == "4_2021_2026") %>%
        select(outcome, sample, n_obs, est, se, t_stat, p_val) %>%
        arrange(outcome, sample) %>%
        mutate(across(c(est, se, t_stat, p_val), ~ round(.x, 4))),
      n = 40, width = 140)

cat("\n--- ROBUSTNESS WITH PREDETERMINED 1998-2000 z_base_ideo (2021-2026, Full 50 & Holdout 15) ---\n")
print(era_all %>%
        filter(ideo_var == "z_base_ideo", era == "4_2021_2026", sample %in% c("Holdout_15", "Full_50")) %>%
        select(outcome, sample, n_obs, est, se, t_stat, p_val) %>%
        arrange(outcome, sample) %>%
        mutate(across(c(est, se, t_stat, p_val), ~ round(.x, 4))),
      n = 30, width = 140)

# ==============================================================================
# 3C. 200-DRAW IRT POSTERIOR PROPAGATION (RUBIN'S RULES STRICTLY ON .draw!)
# ==============================================================================
cat("\n======================================================================\n")
cat("3C. 200-DRAW IRT POSTERIOR PROPAGATION (RUBIN'S RULES ON .draw)\n")
cat("======================================================================\n")

p200 <- readRDS(post_path) %>% filter(abb != "DC")
stopifnot(n_distinct(p200$.draw) == 200, n_distinct(p200$abb) == 50)

# Merge sample metadata once
meta50 <- s_f50 %>% select(abb, year, split, era, z_pre21_ideo_f50 = z_pre21_ideo,
                           z_base_ideo_f50 = z_base_ideo, pre21_Ideology, pre21_club_f50 = pre21_club)
meta35 <- s_d35 %>% select(abb, year, z_pre21_ideo_d35 = z_pre21_ideo, z_base_ideo_d35 = z_base_ideo, pre21_club_d35 = pre21_club)
meta15 <- s_h15 %>% select(abb, year, z_pre21_ideo_h15 = z_pre21_ideo, z_base_ideo_h15 = z_base_ideo, pre21_club_h15 = pre21_club)

rubin_combine <- function(est_vec, se_vec) {
  M <- length(est_vec)
  q_bar <- mean(est_vec)
  W <- mean(se_vec^2)
  B <- var(est_vec)
  T_var <- W + (1 + 1 / M) * B
  se_rr <- sqrt(T_var)
  t_rr <- q_bar / se_rr
  # Barnard-Rubin large-sample df
  r_m <- ((1 + 1 / M) * B) / max(W, 1e-12)
  df_rr <- (M - 1) * (1 + 1 / max(r_m, 1e-12))^2
  p_rr <- 2 * pt(-abs(t_rr), df = min(df_rr, 1e6))
  fmi <- ((1 + 1 / M) * B) / T_var
  tibble(est_rr = q_bar, se_within = sqrt(W), se_between = sqrt(B),
         se_rr = se_rr, t_rr = t_rr, p_rr = p_rr, fmi = fmi)
}

draws <- sort(unique(p200$.draw))
rr_era_list <- list()
rr_bimod_list <- list()
rr_red_dir_list <- list()

# Split p200 by .draw for fast vectorized loop
p200_split <- split(p200, p200$.draw)

for (idx in seq_along(draws)) {
  dr <- draws[idx]
  dd <- p200_split[[idx]] %>%
    inner_join(meta50, by = c("abb", "year")) %>%
    left_join(meta35, by = c("abb", "year")) %>%
    left_join(meta15, by = c("abb", "year"))

  # 1. Era x z_pre21_ideo & z_base_ideo on Full 50, Disc 35, Holdout 15
  for (cfg in list(
    list("Full_50", dd, "z_pre21_ideo_f50"),
    list("Full_50_base", dd, "z_base_ideo_f50"),
    list("Discovery_35", dd %>% filter(split == "discovery"), "z_pre21_ideo_d35"),
    list("Holdout_15", dd %>% filter(split == "holdout"), "z_pre21_ideo_h15")
  )) {
    fit <- feols(as.formula(paste0("value ~ i(era, ", cfg[[3]], ", ref = '1_1998_2008') | abb + year")),
                 data = cfg[[2]], cluster = ~abb)
    ct <- coeftest(fit)
    rr_era_list[[length(rr_era_list) + 1]] <- tibble(
      .draw = dr, spec = cfg[[1]],
      era = gsub(paste0("era::(.*):", cfg[[3]]), "\\1", rownames(ct)),
      est = ct[, 1], se = ct[, 2]
    )
  }

  # 2. Full 50 milestone-year bimodality stats on draw
  for (yr in c(2000, 2008, 2014, 2020, 2023, 2026)) {
    sub_y <- dd %>% filter(year == yr)
    x <- sub_y$value
    mb <- mean(x[sub_y$pre21_club_f50 == "Blue"]); mr <- mean(x[sub_y$pre21_club_f50 == "Red"])
    sb <- sd(x[sub_y$pre21_club_f50 == "Blue"]);   sr <- sd(x[sub_y$pre21_club_f50 == "Red"])
    rr_bimod_list[[length(rr_bimod_list) + 1]] <- tibble(
      .draw = dr, year = yr,
      sd = sd(x), sarle_bc = sarle_bc(x), dip_stat = compute_dip(x),
      blue_minus_red = mb - mr, cohen_d = (mb - mr) / sqrt(0.5 * (sb^2 + sr^2)),
      r2_pre21_ideo = summary(lm(x ~ sub_y$pre21_Ideology))$r.squared
    )
  }

  # 3. Full 50 Red-club vs Blue-club mean annual d_irt by era
  dd_chg <- dd %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(d_val = value - dplyr::lag(value, 1)) %>%
    ungroup() %>%
    filter(year >= 1999)
  for (cl in c("Red", "Blue")) {
    fit_c <- feols(d_val ~ 0 + era, data = dd_chg %>% filter(pre21_club_f50 == cl), cluster = ~abb)
    ct_c <- coeftest(fit_c)
    rr_red_dir_list[[length(rr_red_dir_list) + 1]] <- tibble(
      .draw = dr, club = cl,
      era = gsub("^era", "", rownames(ct_c)),
      est = ct_c[, 1], se = ct_c[, 2]
    )
  }
}

rr_era_df <- bind_rows(rr_era_list) %>%
  group_by(spec, era) %>%
  summarise(rubin_combine(est, se), .groups = "drop")

cat("--- RUBIN'S RULES (200 POSTERIOR DRAWS): ERA x IDEOLOGY TWFE ---\n")
print(rr_era_df %>% mutate(across(where(is.numeric), ~ round(.x, 4))), n = 20, width = 150)

rr_bimod_df <- bind_rows(rr_bimod_list) %>%
  group_by(year) %>%
  summarise(
    sd_med = median(sd), sd_lo = quantile(sd, 0.025), sd_hi = quantile(sd, 0.975),
    bc_med = median(sarle_bc), bc_lo = quantile(sarle_bc, 0.025), bc_hi = quantile(sarle_bc, 0.975),
    dip_med = median(dip_stat), dip_lo = quantile(dip_stat, 0.025), dip_hi = quantile(dip_stat, 0.975),
    gap_med = median(blue_minus_red), gap_lo = quantile(blue_minus_red, 0.025), gap_hi = quantile(blue_minus_red, 0.975),
    cohend_med = median(cohen_d), cohend_lo = quantile(cohen_d, 0.025), cohend_hi = quantile(cohen_d, 0.975),
    r2_med = median(r2_pre21_ideo), r2_lo = quantile(r2_pre21_ideo, 0.025), r2_hi = quantile(r2_pre21_ideo, 0.975),
    .groups = "drop"
  )
cat("\n--- FULL 50 POSTERIOR BIMODALITY & SEPARATION (200 DRAWS, MEDIAN & 95% CrI) ---\n")
print(rr_bimod_df %>% mutate(across(where(is.numeric) & !matches("year"), ~ round(.x, 3))), width = 180)

rr_club_dir <- bind_rows(rr_red_dir_list) %>%
  group_by(club, era) %>%
  summarise(rubin_combine(est, se), .groups = "drop")
cat("\n--- FULL 50 RUBIN'S RULES: MEAN ANNUAL d_IRT BY CLUB & ERA (200 DRAWS) ---\n")
print(rr_club_dir %>% mutate(across(where(is.numeric), ~ round(.x, 4))), width = 150)

write_csv(rr_era_df, file.path(out_dir, "kill_t5_arm3_rubin200_era_twfe.csv"))
write_csv(rr_bimod_df, file.path(out_dir, "kill_t5_arm3_rubin200_bimodality.csv"))
write_csv(rr_club_dir, file.path(out_dir, "kill_t5_arm3_rubin200_club_dir.csv"))

# ==============================================================================
# 3D. HUNTER 6 WY/ID DRIFT AUDIT & NON-IRT BIDIRECTIONAL DIVERGENCE (FULL 50)
# ==============================================================================
cat("\n======================================================================\n")
cat("3D. WY/ID IRT UPWARD-DRIFT AUDIT & NON-IRT BIDIRECTIONAL DIVERGENCE\n")
cat("======================================================================\n")

pro_discrete_cols <- c(
  "w4_rps_audited", "environment_ghg_cap_audited", "ghg_standards_audited",
  "w_ghg_targets_audited", "w_ee_21", "w4_electric_decoupling_21",
  "w4_gas_decoupling_21", "community_solar", "netmeter_yearadopted_21",
  "pace_21", "w_Environment_Solar_TaxCredit_21", "w_mgpo_21",
  "environment_CA_car_emissions_standards_21", "acc2_zev_mandate",
  "w_complete_streets_21", "public_building_standards_audited",
  "climate_action_plan_state_initiated", "environment_publicbenefit_funds_21",
  "fgd_21", "w_gg_rr_21", "w_environment_state_nepas_21"
)

build_moves <- function(dat) {
  m <- dat %>%
    arrange(abb, year) %>%
    select(abb, year, split, era, pre21_club, base_club, pre21_Ideology,
           irt_audited_2026, d_irt, policy_count_binding, d_policy_count_binding,
           lbnl_rps_effective_target_pct,
           all_of(pro_discrete_cols), gas_preemption_audited, net_billing_shifted, acc2_state_pause_2526)
  up_mat <- matrix(0L, nrow = nrow(m), ncol = length(pro_discrete_cols))
  dn_mat <- matrix(0L, nrow = nrow(m), ncol = length(pro_discrete_cols))
  for (j in seq_along(pro_discrete_cols)) {
    v <- m[[pro_discrete_cols[j]]]
    lag_v <- ave(v, m$abb, FUN = function(x) c(NA, x[-length(x)]))
    up_mat[, j] <- as.integer(!is.na(v) & !is.na(lag_v) & (v > lag_v))
    dn_mat[, j] <- as.integer(!is.na(v) & !is.na(lag_v) & (v < lag_v))
  }
  m %>%
    group_by(abb) %>%
    mutate(
      pro_up_21 = rowSums(up_mat[cur_group_rows(), , drop = FALSE]),
      pro_dn_21 = rowSums(dn_mat[cur_group_rows(), , drop = FALSE]),
      preempt_up = as.integer(gas_preemption_audited == 1 & dplyr::lag(gas_preemption_audited, default = 0) == 0),
      netbill_up = as.integer(net_billing_shifted == 1 & dplyr::lag(net_billing_shifted, default = 0) == 0),
      acc2_pause_up = as.integer(acc2_state_pause_2526 == 1 & dplyr::lag(acc2_state_pause_2526, default = 0) == 0),
      all_backlash = pro_dn_21 + preempt_up + netbill_up + acc2_pause_up,
      net_discrete = pro_up_21 - all_backlash
    ) %>%
    ungroup() %>%
    filter(year >= 1999)
}

moves50 <- build_moves(s_f50)

# Audit every Red-club state 2020->2026: delta_IRT vs actual discrete moves!
red_audit <- moves50 %>%
  filter(year >= 2021, pre21_club == "Red") %>%
  group_by(abb, split) %>%
  summarise(
    pro_up = sum(pro_up_21),
    pro_dn = sum(pro_dn_21),
    preempt = sum(preempt_up),
    netbill = sum(netbill_up),
    net_discrete = sum(net_discrete),
    .groups = "drop"
  ) %>%
  left_join(
    s_f50 %>%
      filter(year %in% c(2020, 2026)) %>%
      select(abb, year, irt_audited_2026, policy_count_binding) %>%
      pivot_wider(names_from = year, values_from = c(irt_audited_2026, policy_count_binding)) %>%
      mutate(
        delta_irt_20_26 = round(irt_audited_2026_2026 - irt_audited_2026_2020, 3),
        delta_bind_20_26 = policy_count_binding_2026 - policy_count_binding_2020
      ),
    by = "abb"
  ) %>%
  arrange(desc(delta_irt_20_26))

cat("--- RED CLUB (16 STATES) 2020-2026 AUDIT: DELTA_IRT vs ACTUAL DISCRETE ACTIONS ---\n")
print(red_audit %>% select(abb, split, pro_up, pro_dn, preempt, netbill, net_discrete,
                           delta_bind_20_26, delta_irt_20_26), n = 20, width = 140)
cat(sprintf("Red-club states with ZERO pro-climate additions yet delta_irt_20_26 > 0: %d (%s)\n",
            sum(red_audit$pro_up == 0 & red_audit$delta_irt_20_26 > 0),
            paste(red_audit$abb[red_audit$pro_up == 0 & red_audit$delta_irt_20_26 > 0], collapse = ", ")))
write_csv(red_audit, file.path(out_dir, "kill_t5_arm3_red_irt_drift_audit.csv"))

# 4-Era Discrete Actions by Club across Disc 35, Holdout 15, Full 50
summarize_moves <- function(m, lab) {
  m %>%
    group_by(era, pre21_club) %>%
    summarise(
      sample = lab,
      n_sy = n(),
      pro_up = sum(pro_up_21),
      pro_dn = sum(pro_dn_21),
      preempt = sum(preempt_up),
      netbill = sum(netbill_up),
      acc2_pause = sum(acc2_pause_up),
      all_backlash = sum(all_backlash),
      net_discrete = sum(net_discrete),
      mean_net_per_sy = round(mean(net_discrete), 4),
      mean_d_bind = round(mean(d_policy_count_binding, na.rm = TRUE), 4),
      mean_d_irt = round(mean(d_irt, na.rm = TRUE), 4),
      .groups = "drop"
    )
}
moves_sum <- bind_rows(
  summarize_moves(build_moves(s_d35), "Discovery_35"),
  summarize_moves(build_moves(s_h15), "Holdout_15"),
  summarize_moves(moves50, "Full_50")
)
cat("\n--- FULL 50: 4-ERA TRANSPARENT NON-IRT MOVES BY PARTISAN CLUB ---\n")
print(moves_sum %>% filter(sample == "Full_50"), n = 15, width = 170)

# Formal clustered tests on Red-Club & Blue-Club net_discrete and d_policy_count_binding (Full 50 & Holdout 15)
for (pair in list(list("Full_50", moves50), list("Holdout_15", build_moves(s_h15)))) {
  cat(sprintf("\n[%s — Red Club: mean annual net_discrete & d_policy_count_binding by era]\n", pair[[1]]))
  red_m <- pair[[2]] %>% filter(pre21_club == "Red")
  print(round(coeftest(feols(net_discrete ~ 0 + era, data = red_m, cluster = ~abb)), 4))
  print(round(coeftest(feols(d_policy_count_binding ~ 0 + era, data = red_m, cluster = ~abb)), 4))
}
write_csv(moves_sum, file.path(out_dir, "kill_t5_arm3_nonirt_moves_by_club.csv"))

# ==============================================================================
# 3E. FULL 50 STRESS TESTS ON BIFURCATION: LOSO, LORO, RI, SENSEMAKR
# ==============================================================================
cat("\n======================================================================\n")
cat("3E. FULL 50 STRESS TESTS ON 2021-2026 BIFURCATION (LOSO, LORO, RI, SENSEMAKR)\n")
cat("======================================================================\n")

# LOSO 50 on Era4 x z_pre21_ideo for irt_audited_2026, policy_count_binding, lbnl_rps_effective_target_pct
loso_bif <- lapply(sort(unique(s_f50$abb)), function(st) {
  sub <- s_f50 %>% filter(abb != st)
  f_irt <- feols(irt_audited_2026 ~ i(era, z_pre21_ideo, ref = "1_1998_2008") | abb + year, data = sub, cluster = ~abb)
  f_bnd <- feols(policy_count_binding ~ i(era, z_pre21_ideo, ref = "1_1998_2008") | abb + year, data = sub, cluster = ~abb)
  f_rps <- feols(lbnl_rps_effective_target_pct ~ i(era, z_pre21_ideo, ref = "1_1998_2008") | abb + year, data = sub, cluster = ~abb)
  c_irt <- coeftest(f_irt)["era::4_2021_2026:z_pre21_ideo", ]
  c_bnd <- coeftest(f_bnd)["era::4_2021_2026:z_pre21_ideo", ]
  c_rps <- coeftest(f_rps)["era::4_2021_2026:z_pre21_ideo", ]
  tibble(dropped = st,
         irt_est = c_irt[1], irt_p = c_irt[4],
         bind_est = c_bnd[1], bind_p = c_bnd[4],
         rps_est = c_rps[1], rps_p = c_rps[4])
}) %>% bind_rows()

cat(sprintf("50-state LOSO (2021-2026 x z_pre21_ideo):\n"))
cat(sprintf("  IRT:          est [%.3f, %.3f], max p = %.2e\n", min(loso_bif$irt_est), max(loso_bif$irt_est), max(loso_bif$irt_p)))
cat(sprintf("  Binding Cnt:  est [%.3f, %.3f], max p = %.2e\n", min(loso_bif$bind_est), max(loso_bif$bind_est), max(loso_bif$bind_p)))
cat(sprintf("  LBNL Eff RPS: est [%.3f, %.3f], max p = %.2e\n", min(loso_bif$rps_est), max(loso_bif$rps_est), max(loso_bif$rps_p)))
write_csv(loso_bif, file.path(out_dir, "kill_t5_arm3_loso50.csv"))

# 4-Region LORO
loro_bif <- lapply(sort(unique(s_f50$census_region)), function(rg) {
  sub <- s_f50 %>% filter(census_region != rg)
  f_irt <- feols(irt_audited_2026 ~ i(era, z_pre21_ideo, ref = "1_1998_2008") | abb + year, data = sub, cluster = ~abb)
  f_bnd <- feols(policy_count_binding ~ i(era, z_pre21_ideo, ref = "1_1998_2008") | abb + year, data = sub, cluster = ~abb)
  f_rps <- feols(lbnl_rps_effective_target_pct ~ i(era, z_pre21_ideo, ref = "1_1998_2008") | abb + year, data = sub, cluster = ~abb)
  c_irt <- coeftest(f_irt)["era::4_2021_2026:z_pre21_ideo", ]
  c_bnd <- coeftest(f_bnd)["era::4_2021_2026:z_pre21_ideo", ]
  c_rps <- coeftest(f_rps)["era::4_2021_2026:z_pre21_ideo", ]
  tibble(dropped_region = rg,
         irt_est = round(c_irt[1], 4), irt_p = c_irt[4],
         bind_est = round(c_bnd[1], 4), bind_p = c_bnd[4],
         rps_est = round(c_rps[1], 4), rps_p = c_rps[4])
}) %>% bind_rows()
cat("\n4-Region LORO (2021-2026 x z_pre21_ideo):\n")
print(loro_bif)
write_csv(loro_bif, file.path(out_dir, "kill_t5_arm3_loro4.csv"))

# Long-difference (2021-2026 mean minus 1998-2008 mean) sensemakr + 1000-perm RI
ld50 <- s_f50 %>%
  filter(era %in% c("1_1998_2008", "4_2021_2026")) %>%
  group_by(abb, era) %>%
  summarise(
    irt = mean(irt_audited_2026, na.rm = TRUE),
    bind = mean(policy_count_binding, na.rm = TRUE),
    rps = mean(lbnl_rps_effective_target_pct, na.rm = TRUE),
    ws = mean(wind_plus_solar_pct, na.rm = TRUE),
    co2_tot = mean(ln_co2_total_pc, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = era, values_from = c(irt, bind, rps, ws, co2_tot)) %>%
  left_join(
    s_f50 %>% filter(year == 2019) %>%
      transmute(abb, z_pre21_ideo, z_base_ideo,
                z_coal = as.numeric(scale(Base_CoalGen_Share)),
                z_mining = as.numeric(scale(Base_MiningGDP_Share)),
                z_urban = as.numeric(scale(PctUrban_2020)),
                EverDeregulated),
    by = "abb"
  ) %>%
  mutate(
    d_irt = irt_4_2021_2026 - irt_1_1998_2008,
    d_bind = bind_4_2021_2026 - bind_1_1998_2008,
    d_rps = rps_4_2021_2026 - rps_1_1998_2008
  )

# 1,000-perm RI on long-difference (= exact TWFE Era4 slope!)
set.seed(20260503)
B <- 1000
obs_d <- c(irt = coef(lm(d_irt ~ z_pre21_ideo, ld50))[2],
           bind = coef(lm(d_bind ~ z_pre21_ideo, ld50))[2],
           rps = coef(lm(d_rps ~ z_pre21_ideo, ld50))[2])
ri_mat <- matrix(NA_real_, B, 3)
for (b in 1:B) {
  zp <- sample(ld50$z_pre21_ideo)
  ri_mat[b, 1] <- coef(lm(ld50$d_irt ~ zp))[2]
  ri_mat[b, 2] <- coef(lm(ld50$d_bind ~ zp))[2]
  ri_mat[b, 3] <- coef(lm(ld50$d_rps ~ zp))[2]
}
cat("\n1,000-Perm RI on Full 50 Long-Diff (Era4 vs Era1 x z_pre21_ideo):\n")
for (k in 1:3) {
  p_ri <- (sum(abs(ri_mat[, k]) >= abs(obs_d[k])) + 1) / (B + 1)
  cat(sprintf("  %-6s: obs = %7.3f, RI p = %.4f\n", names(obs_d)[k], obs_d[k], p_ri))
}

# sensemakr on long-difference with baseline economic/energy covariates
sm_rows <- list()
for (yv in c("d_irt", "d_bind", "d_rps")) {
  fit_ld <- lm(as.formula(paste0(yv, " ~ z_pre21_ideo + z_coal + z_mining + z_urban + EverDeregulated")), data = ld50)
  sm <- sensemakr(fit_ld, treatment = "z_pre21_ideo", benchmark_covariates = c("z_coal", "z_mining", "z_urban", "EverDeregulated"), kd = 1:3)
  sm_rows[[yv]] <- tibble(
    outcome = yv,
    est = sm$sensitivity_stats$estimate, se = sm$sensitivity_stats$se,
    t_stat = sm$sensitivity_stats$t_statistic,
    r2yd_x = sm$sensitivity_stats$r2yd.x,
    rv_q = sm$sensitivity_stats$rv_q, rv_qa = sm$sensitivity_stats$rv_qa
  )
}
sm_bif <- bind_rows(sm_rows)
cat("\nsensemakr (Full 50 Long-Diff 2021-26 vs 1998-08 on z_pre21_ideo | coal, mining, urban, dereg):\n")
print(sm_bif %>% mutate(across(where(is.numeric), ~ round(.x, 4))))
write_csv(sm_bif, file.path(out_dir, "kill_t5_arm3_sensemakr.csv"))

cat("\nDONE kill_t5_03_arm3_bifurcation_posterior.R\n")
