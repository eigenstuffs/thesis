#!/usr/bin/env Rscript
# Kill Test 3: Heavy-Duty Fragility Battery on Candidate Theory 1
#   1. 200-Draw IRT Posterior Propagation (Rubin's Rules, STRICTLY joining on .draw!)
#      - Unconditional & Conditional (BaseCoal x Era + NREL Geo x Era) | abb + year
#      - Across Full 48 CONUS, Discovery 33 CONUS, and Holdout 15 CONUS
#   2. 48-State CONUS LOSO, 4-Region LORO, and Dropping Giant States (TX, CA, NY, FL)
#   3. 1,000-Permutation Cluster Randomization Inference (RI) on State Policy Trajectories
#   4. Cinelli & Hazlett sensemakr (RV_q, RV_qa — BOTH OLS-FE and State-Clustered t-stat!)
# Strict FE Discipline: ONLY | abb + year, cluster = ~abb.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(tibble)
  library(fixest)
  library(sensemakr)
})

ws_dir  <- getwd()
out_dir <- file.path(ws_dir, "awh_theory", "outputs")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

raw_panel <- readRDS(file.path(ws_dir, "awh_theory", "data", "theory_panel_1998_2026.rds"))
post200   <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/bw_audit/data_clean/irt_outputs/irt_audited_1998_2026_posterior200.rds")

stopifnot(
  ".draw" %in% names(post200),
  length(unique(post200$.draw)) == 200,
  nrow(post200) == 200 * nrow(raw_panel)
)
cat("Posterior 200 verified:", nrow(post200), "rows,", length(unique(post200$.draw)), "unique .draw values.\n")

panel <- raw_panel %>%
  filter(year >= 1998 & year <= 2025) %>%
  mutate(
    ln_wind_cap  = log1p(NREL_Wind_CapMW),
    ln_solar_cap = log1p(NREL_Solar_CapMW),
    era = factor(case_when(
      year >= 1998 & year <= 2008 ~ "1998-2008",
      year >= 2009 & year <= 2014 ~ "2009-2014",
      year >= 2015 & year <= 2020 ~ "2015-2020",
      year >= 2021 & year <= 2025 ~ "2021-2025",
      TRUE ~ NA_character_
    ), levels = c("1998-2008", "2009-2014", "2015-2020", "2021-2025"))
  )

st_z48 <- panel %>%
  filter(year == 2020, split != "dc_special") %>%
  select(abb, NREL_Wind_MeanCF, ln_wind_cap, NREL_Solar_MeanCF, ln_solar_cap,
         PctUrban_2020, Base_CoalGen_Share, Base_Ideology, pre21_Ideology) %>%
  mutate(
    z_wind_cf    = as.numeric(scale(NREL_Wind_MeanCF)),
    z_ln_windcap = as.numeric(scale(ln_wind_cap)),
    z_solar_cf   = as.numeric(scale(NREL_Solar_MeanCF)),
    z_ln_solcap  = as.numeric(scale(ln_solar_cap)),
    z_urban      = as.numeric(scale(PctUrban_2020)),
    z_base_coal  = as.numeric(scale(Base_CoalGen_Share)),
    z_base_ideo  = as.numeric(scale(Base_Ideology)),
    z_pre21_ideo = as.numeric(scale(pre21_Ideology))
  ) %>%
  select(abb, starts_with("z_"))

panel <- panel %>% left_join(st_z48, by = "abb")
c48 <- panel %>% filter(split != "dc_special", !is.na(z_wind_cf))
d33 <- c48 %>% filter(split == "discovery")
h15 <- c48 %>% filter(split == "holdout")

outcomes_all <- c("coalgen_pct", "co2_elec_intensity_mt_per_mwh", "ln_co2_elec_pc",
                  "solargen_pct", "windgen_pct", "solar_dist_share_tot_elec",
                  "ln_co2_trans_pc", "ln_co2_nonelec_pc")

# =========================================================================
# PART 1: 200-DRAW IRT POSTERIOR PROPAGATION (RUBIN'S RULES ON .draw)
# =========================================================================
cat("\n=== PART 1: 200-DRAW IRT POSTERIOR PROPAGATION (RUBIN'S RULES) ===\n")

# Pre-split posterior draws by .draw for fast indexing
post_sub <- post200 %>%
  filter(year >= 1998 & year <= 2025) %>%
  select(abb, year, .draw, irt_draw = value)
draw_ids <- sort(unique(post_sub$.draw))
stopifnot(length(draw_ids) == 200)
post_by_draw <- split(post_sub[, c("abb", "year", "irt_draw")], post_sub$.draw)

# Rubin's Rules combiner (with finite-cluster Barnard-Rubin adjustment using v_com = G - 1)
rubin_combine <- function(ests, ses, n_clusters) {
  M <- length(ests)
  qbar <- mean(ests)
  W <- mean(ses^2)
  B <- var(ests)
  T_var <- W + (1 + 1/M) * B
  se_rubin <- sqrt(T_var)
  fmi <- ((1 + 1/M) * B) / T_var
  # Barnard-Rubin small-sample df with complete-data df v_com = n_clusters - 1
  v_com <- n_clusters - 1
  v_old <- if (B > 0) (M - 1) / (fmi^2) else Inf
  v_obs <- ((v_com + 1) / (v_com + 3)) * v_com * (1 - fmi)
  df_br <- if (is.finite(v_old)) (v_old * v_obs) / (v_old + v_obs) else v_com
  t_stat <- qbar / se_rubin
  p_val <- 2 * pt(-abs(t_stat), df = df_br)
  # Individual-draw p < 0.05 share (using df = n_clusters - 1)
  p_draws <- 2 * pt(-abs(ests / ses), df = v_com)
  tibble(
    beta_rubin = round(qbar, 4),
    se_within  = round(sqrt(W), 4),
    se_between = round(sqrt(B), 4),
    se_rubin   = round(se_rubin, 4),
    fmi_pct    = round(100 * fmi, 2),
    t_rubin    = round(t_stat, 3),
    df_br      = round(df_br, 1),
    p_rubin    = round(p_val, 4),
    pct_draws_p05 = round(100 * mean(p_draws < 0.05), 1),
    pct_draws_same_sign = round(100 * mean(sign(ests) == sign(qbar)), 1)
  )
}

run_irt200_suite <- function(df_base, sample_label) {
  n_cl <- n_distinct(df_base$abb)
  # Point-estimate baselines first
  out_rows <- list()

  for (spec_nm in c("Unconditional", "BaseCoal_Geo")) {
    for (ycol in outcomes_all) {
      sub_pt <- df_base %>% filter(!is.na(.data[[ycol]]), !is.na(irt_audited_2026))
      fml_pt <- if (spec_nm == "Unconditional") {
        as.formula(paste0(ycol, " ~ i(era, irt_audited_2026) | abb + year"))
      } else {
        as.formula(paste0(
          ycol, " ~ i(era, irt_audited_2026) + i(era, z_base_coal, ref='1998-2008') + ",
          "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
          "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') | abb + year"
        ))
      }
      m_pt <- feols(fml_pt, data = sub_pt, cluster = ~abb)
      ct_pt <- coeftable(m_pt)
      pt_e4 <- ct_pt["era::2021-2025:irt_audited_2026", ]

      fml_dr <- if (spec_nm == "Unconditional") {
        as.formula(paste0(ycol, " ~ i(era, irt_draw) | abb + year"))
      } else {
        as.formula(paste0(
          ycol, " ~ i(era, irt_draw) + i(era, z_base_coal, ref='1998-2008') + ",
          "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
          "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') | abb + year"
        ))
      }

      # Pre-align row key for blazing-fast lookup inside draw loop
      key_df <- sub_pt %>% select(abb, year)
      ests_e4 <- numeric(200)
      ses_e4  <- numeric(200)
      ests_e3 <- numeric(200)
      ses_e3  <- numeric(200)

      for (m in seq_len(200)) {
        d_m <- post_by_draw[[m]]
        # Join strictly by (abb, year) from this specific .draw
        idx <- match(paste(key_df$abb, key_df$year), paste(d_m$abb, d_m$year))
        sub_pt$irt_draw <- d_m$irt_draw[idx]
        fit_m <- feols(fml_dr, data = sub_pt, cluster = ~abb, notes = FALSE, warn = FALSE)
        ct_m  <- coeftable(fit_m)
        ests_e4[m] <- ct_m["era::2021-2025:irt_draw", 1]
        ses_e4[m]  <- ct_m["era::2021-2025:irt_draw", 2]
        ests_e3[m] <- ct_m["era::2015-2020:irt_draw", 1]
        ses_e3[m]  <- ct_m["era::2015-2020:irt_draw", 2]
      }

      rb4 <- rubin_combine(ests_e4, ses_e4, n_cl) %>%
        mutate(sample = sample_label, spec = spec_nm, outcome = ycol, era = "2021-2025",
               beta_point = round(pt_e4[1], 4), se_point = round(pt_e4[2], 4), p_point = round(pt_e4[4], 4),
               attenuation_ratio = round(beta_rubin / pt_e4[1], 3))
      pt_e3 <- ct_pt["era::2015-2020:irt_audited_2026", ]
      rb3 <- rubin_combine(ests_e3, ses_e3, n_cl) %>%
        mutate(sample = sample_label, spec = spec_nm, outcome = ycol, era = "2015-2020",
               beta_point = round(pt_e3[1], 4), se_point = round(pt_e3[2], 4), p_point = round(pt_e3[4], 4),
               attenuation_ratio = round(beta_rubin / pt_e3[1], 3))
      out_rows[[length(out_rows) + 1]] <- bind_rows(rb3, rb4)
    }
  }
  bind_rows(out_rows)
}

irt200_df <- bind_rows(
  run_irt200_suite(c48, "Full_48_CONUS"),
  run_irt200_suite(d33, "Discovery_33_CONUS"),
  run_irt200_suite(h15, "Holdout_15_CONUS")
)
write_csv(irt200_df, file.path(out_dir, "kill_t1_03_irt200_rubin.csv"))

print(irt200_df %>%
        filter(era == "2021-2025", sample == "Full_48_CONUS") %>%
        select(spec, outcome, beta_point, p_point, beta_rubin, se_rubin, fmi_pct, p_rubin, attenuation_ratio, pct_draws_p05),
      n = 20, width = 200)

# =========================================================================
# PART 2: 48-STATE LOSO, 4-REGION LORO, AND DROPPING GIANT STATES (CONUS 48)
# =========================================================================
cat("\n=== PART 2: 48-STATE LOSO, 4-REGION LORO, & DROPPING TX/CA/NY/FL ===\n")

states48  <- sort(unique(c48$abb))
regions4  <- sort(unique(c48$census_region))

loso_rows <- list()
for (ycol in outcomes_all) {
  sub_all <- c48 %>% filter(!is.na(.data[[ycol]]), !is.na(irt_audited_2026))
  fml <- as.formula(paste0(
    ycol, " ~ i(era, irt_audited_2026) + i(era, z_base_coal, ref='1998-2008') + ",
    "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
    "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') | abb + year"
  ))

  # Full 48 baseline
  m0 <- feols(fml, data = sub_all, cluster = ~abb, notes = FALSE)
  c0 <- coeftable(m0)["era::2021-2025:irt_audited_2026", ]

  # 48-State LOSO
  for (st in states48) {
    m <- feols(fml, data = sub_all %>% filter(abb != st), cluster = ~abb, notes = FALSE)
    ct <- coeftable(m)["era::2021-2025:irt_audited_2026", ]
    loso_rows[[length(loso_rows) + 1]] <- tibble(
      outcome = ycol, kind = "LOSO", dropped = st,
      est = round(ct[1], 4), se = round(ct[2], 4), pval = round(ct[4], 4),
      base_est = round(c0[1], 4), base_pval = round(c0[4], 4)
    )
  }

  # 4-Region LORO
  for (rg in regions4) {
    m <- feols(fml, data = sub_all %>% filter(census_region != rg), cluster = ~abb, notes = FALSE)
    ct <- coeftable(m)["era::2021-2025:irt_audited_2026", ]
    loso_rows[[length(loso_rows) + 1]] <- tibble(
      outcome = ycol, kind = "LORO", dropped = rg,
      est = round(ct[1], 4), se = round(ct[2], 4), pval = round(ct[4], 4),
      base_est = round(c0[1], 4), base_pval = round(c0[4], 4)
    )
  }

  # Dropping giant states
  giant_sets <- list(
    "Drop_TX" = c("TX"), "Drop_CA" = c("CA"), "Drop_NY" = c("NY"),
    "Drop_TX_CA" = c("TX", "CA"), "Drop_TX_CA_NY" = c("TX", "CA", "NY"),
    "Drop_TX_CA_FL" = c("TX", "CA", "FL"), "Drop_CA_NY_MA_CT" = c("CA", "NY", "MA", "CT")
  )
  for (gn in names(giant_sets)) {
    m <- feols(fml, data = sub_all %>% filter(!(abb %in% giant_sets[[gn]])), cluster = ~abb, notes = FALSE)
    ct <- coeftable(m)["era::2021-2025:irt_audited_2026", ]
    loso_rows[[length(loso_rows) + 1]] <- tibble(
      outcome = ycol, kind = "DROP_GIANTS", dropped = gn,
      est = round(ct[1], 4), se = round(ct[2], 4), pval = round(ct[4], 4),
      base_est = round(c0[1], 4), base_pval = round(c0[4], 4)
    )
  }
}
loso_df <- bind_rows(loso_rows)
write_csv(loso_df, file.path(out_dir, "kill_t1_03_loso_loro.csv"))

# Summarize LOSO & LORO cleanly
loso_sum <- loso_df %>%
  filter(kind == "LOSO") %>%
  group_by(outcome) %>%
  summarise(
    base_est = first(base_est), base_p = first(base_pval),
    min_est = min(est), max_est = max(est),
    max_p = max(pval), n_p05 = sum(pval < 0.05), n_tot = n(),
    most_weak_state = dropped[which.max(pval)],
    .groups = "drop"
  )
cat("\n--- 48-STATE LOSO SUMMARY (2021-2025 Conditional IRT) ---\n")
print(loso_sum, width = 200)

cat("\n--- 4-REGION LORO RESULTS (2021-2025 Conditional IRT) ---\n")
print(loso_df %>% filter(kind == "LORO") %>%
        mutate(cell = sprintf("%+.3f (p=%.3f)", est, pval)) %>%
        select(outcome, dropped, cell) %>%
        pivot_wider(names_from = dropped, values_from = cell), width = 200)

cat("\n--- DROP GIANTS RESULTS (2021-2025 Conditional IRT) ---\n")
print(loso_df %>% filter(kind == "DROP_GIANTS") %>%
        mutate(cell = sprintf("%+.3f (p=%.3f)", est, pval)) %>%
        select(outcome, dropped, cell) %>%
        pivot_wider(names_from = dropped, values_from = cell), width = 220)

# =========================================================================
# PART 3: 1,000-PERMUTATION CLUSTER RANDOMIZATION INFERENCE (CONUS 48)
# Permute entire state policy trajectories (irt_audited_2026) across the 48 states
# =========================================================================
cat("\n=== PART 3: 1,000-PERMUTATION RANDOMIZATION INFERENCE (CONUS 48) ===\n")

set.seed(20261226)
B_ri <- 1000L

# Build state x year matrix of irt_audited_2026 for 1998-2025
irt_wide <- c48 %>%
  select(abb, year, irt_audited_2026) %>%
  pivot_wider(names_from = year, values_from = irt_audited_2026) %>%
  arrange(abb)
st_order <- irt_wide$abb
irt_mat  <- as.matrix(irt_wide[, -1]) # 48 x 28
yrs_vec  <- as.integer(colnames(irt_mat))

# Pre-generate 1,000 state permutations
perms <- replicate(B_ri, sample.int(length(st_order)))

ri_rows <- list()
for (ycol in outcomes_all) {
  sub <- c48 %>% filter(!is.na(.data[[ycol]]), !is.na(irt_audited_2026))
  # Fast row index into (state_idx, year_idx)
  s_idx <- match(sub$abb, st_order)
  y_idx <- match(sub$year, yrs_vec)

  fml_obs <- as.formula(paste0(
    ycol, " ~ i(era, irt_audited_2026) + i(era, z_base_coal, ref='1998-2008') + ",
    "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
    "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') | abb + year"
  ))
  m_obs <- feols(fml_obs, data = sub, cluster = ~abb, notes = FALSE)
  c_obs <- coeftable(m_obs)["era::2021-2025:irt_audited_2026", ]
  b_obs <- unname(c_obs[1])
  t_obs <- unname(c_obs[3])

  fml_perm <- as.formula(paste0(
    ycol, " ~ i(era, irt_perm) + i(era, z_base_coal, ref='1998-2008') + ",
    "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
    "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') | abb + year"
  ))

  b_perm <- numeric(B_ri)
  t_perm <- numeric(B_ri)
  for (b in seq_len(B_ri)) {
    p_map <- perms[, b]
    sub$irt_perm <- irt_mat[cbind(p_map[s_idx], y_idx)]
    mb <- feols(fml_perm, data = sub, cluster = ~abb, notes = FALSE, warn = FALSE)
    cb <- coeftable(mb)["era::2021-2025:irt_perm", ]
    b_perm[b] <- cb[1]
    t_perm[b] <- cb[3]
  }

  ri_p_beta <- (1 + sum(abs(b_perm) >= abs(b_obs))) / (B_ri + 1)
  ri_p_t    <- (1 + sum(abs(t_perm) >= abs(t_obs))) / (B_ri + 1)
  ri_rows[[length(ri_rows) + 1]] <- tibble(
    outcome = ycol, b_obs = round(b_obs, 4), se_obs = round(c_obs[2], 4),
    t_obs = round(t_obs, 3), p_asymp = round(c_obs[4], 4),
    ri_p_beta = round(ri_p_beta, 4), ri_p_t = round(ri_p_t, 4),
    perm_sd_beta = round(sd(b_perm), 4),
    perm_q025 = round(quantile(b_perm, 0.025), 4),
    perm_q975 = round(quantile(b_perm, 0.975), 4)
  )
}
ri_df <- bind_rows(ri_rows)
write_csv(ri_df, file.path(out_dir, "kill_t1_03_ri_1000.csv"))
print(ri_df, width = 200)

# =========================================================================
# PART 4: CINELLI & HAZLETT sensemakr (RV_q, RV_qa — OLS-FE AND STATE-CLUSTERED!)
# =========================================================================
cat("\n=== PART 4: sensemakr OMITTED-VARIABLE SENSITIVITY (CONUS 48) ===\n")

sm_rows <- list()
for (ycol in outcomes_all) {
  sub <- c48 %>%
    filter(!is.na(.data[[ycol]]), !is.na(irt_audited_2026)) %>%
    mutate(
      irt_e1 = as.numeric(era == "1998-2008") * irt_audited_2026,
      irt_e2 = as.numeric(era == "2009-2014") * irt_audited_2026,
      irt_e3 = as.numeric(era == "2015-2020") * irt_audited_2026,
      irt_e4 = as.numeric(era == "2021-2025") * irt_audited_2026,
      e2_coal = as.numeric(era == "2009-2014") * z_base_coal,
      e3_coal = as.numeric(era == "2015-2020") * z_base_coal,
      e4_coal = as.numeric(era == "2021-2025") * z_base_coal,
      e2_wcf  = as.numeric(era == "2009-2014") * z_wind_cf,
      e3_wcf  = as.numeric(era == "2015-2020") * z_wind_cf,
      e4_wcf  = as.numeric(era == "2021-2025") * z_wind_cf,
      e2_wcap = as.numeric(era == "2009-2014") * z_ln_windcap,
      e3_wcap = as.numeric(era == "2015-2020") * z_ln_windcap,
      e4_wcap = as.numeric(era == "2021-2025") * z_ln_windcap,
      e2_scf  = as.numeric(era == "2009-2014") * z_solar_cf,
      e3_scf  = as.numeric(era == "2015-2020") * z_solar_cf,
      e4_scf  = as.numeric(era == "2021-2025") * z_solar_cf,
      e2_scap = as.numeric(era == "2009-2014") * z_ln_solcap,
      e3_scap = as.numeric(era == "2015-2020") * z_ln_solcap,
      e4_scap = as.numeric(era == "2021-2025") * z_ln_solcap
    )

  # Exact lm() with factor(abb) + factor(year) for standard sensemakr + benchmark covariates
  fml_lm <- as.formula(paste0(
    ycol, " ~ irt_e1 + irt_e2 + irt_e3 + irt_e4 + ",
    "e2_coal + e3_coal + e4_coal + ",
    "e2_wcf + e3_wcf + e4_wcf + e2_wcap + e3_wcap + e4_wcap + ",
    "e2_scf + e3_scf + e4_scf + e2_scap + e3_scap + e4_scap + ",
    "factor(abb) + factor(year)"
  ))
  fit_lm <- lm(fml_lm, data = sub)
  sm_ols <- sensemakr(model = fit_lm, treatment = "irt_e4",
                      benchmark_covariates = c("e4_coal", "e4_scf", "e4_wcf"),
                      kd = 1, ky = 1, q = 1, alpha = 0.05)

  # ALSO get state-clustered t-stat from fixest and compute clustered-df RV_q & RV_qa!
  m_fe <- feols(as.formula(paste0(
    ycol, " ~ irt_e1 + irt_e2 + irt_e3 + irt_e4 + ",
    "e2_coal + e3_coal + e4_coal + ",
    "e2_wcf + e3_wcf + e4_wcf + e2_wcap + e3_wcap + e4_wcap + ",
    "e2_scf + e3_scf + e4_scf + e2_scap + e3_scap + e4_scap | abb + year"
  )), data = sub, cluster = ~abb, notes = FALSE)
  ct_cl <- coeftable(m_fe)["irt_e4", ]
  t_cl  <- unname(ct_cl[3])
  dof_cl <- n_distinct(sub$abb) - 1 # conservative G - 1 = 47

  rv_q_cl  <- robustness_value(t_statistic = t_cl, dof = dof_cl, q = 1, alpha = 1)
  rv_qa_cl <- robustness_value(t_statistic = t_cl, dof = dof_cl, q = 1, alpha = 0.05)
  r2_cl    <- partial_r2(t_statistic = t_cl, dof = dof_cl)

  # Extract OLS sensemakr sensitivity stats
  ss <- sm_ols$sensitivity_stats
  sm_rows[[length(sm_rows) + 1]] <- tibble(
    outcome = ycol,
    est = round(ss$estimate, 4),
    se_ols = round(ss$se, 4),
    t_ols = round(ss$t_statistic, 3),
    r2yd_x_ols = round(ss$r2yd.x, 4),
    rv_q_ols = round(ss$rv_q, 4),
    rv_qa_ols = round(ss$rv_qa, 4),
    se_cluster = round(ct_cl[2], 4),
    t_cluster = round(t_cl, 3),
    p_cluster = round(ct_cl[4], 4),
    r2yd_x_cluster = round(r2_cl, 4),
    rv_q_cluster = round(rv_q_cl, 4),
    rv_qa_cluster = round(rv_qa_cl, 4),
    bound_1x_e4coal_adj_est = round(sm_ols$bounds$adjusted_estimate[sm_ols$bounds$bound_label == "1x e4_coal"], 4),
    bound_1x_e4scf_adj_est  = round(sm_ols$bounds$adjusted_estimate[sm_ols$bounds$bound_label == "1x e4_scf"], 4)
  )
}
sm_df <- bind_rows(sm_rows)
write_csv(sm_df, file.path(out_dir, "kill_t1_03_sensemakr.csv"))
print(sm_df, width = 220)

cat("\nScript 3 completed cleanly.\n")
