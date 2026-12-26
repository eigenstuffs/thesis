#!/usr/bin/env Rscript
# kill_t4_04_arm3b_gastax_and_mandates.R
# Hostile Reviewer 2 Kill-Test for Theory 4, Arm 3B:
#   "Direct-Price vs. Mandate Asymmetry in Diffuse Sectors (Transport & Buildings)"
#   BRUTAL FORENSIC CAUSAL AUDIT resolving Hunter 1 vs Hunter 6:
#     1) Continuous TWFE: Real ($0.10) vs Nominal ($0.10) vs Log(Nominal) — CPI interaction check + Placebo outcomes!
#     2) Distributed Lead-Lag Falsification (d_gt_f3..d_gt_l2) on Disc 35, Holdout 15, Full 50!
#     3) Implied Price Elasticity (2SLS / Wald: beta_qty / beta_ln_price) — Economic Plausibility Check!
#     4) Discrete Hike Event Studies (sunab with exact pre-trend Wald + clean LP-DiD +/- pre-trend/GDP/revenue controls)
#        across >=5c nom, >=4c nom, >=4c real, >=5c real on Disc 35, Holdout 15, Full 50!
#     5) Cross-Border Fuel Shopping across ALL 107 Contiguous Border Pairs (incl. small Northeast states!)
#     6) 50-state LOSO, 4-Region LORO, 1,000-Perm RI, sensemakr on Gas Tax!
#     7) Diffuse-Sector Mandates: CA Car Standards (+ VA 25-26 / NV 26 judgment calls) & Gas Decoupling
#        (+ AL, OK, ME, MO, CO, GA judgment calls) & EERS / Elec Decoupling across Disc 35, Holdout 15, Full 50!

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(sensemakr)
})

set.seed(20260404)
wd <- getwd()
out_dir <- file.path(wd, "awh_theory/outputs")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cat("=== ARM 3B KILL-TEST: GAS TAX CAUSALITY (HUNTER 1 vs HUNTER 6) & DIFFUSE MANDATES ===\n")
cat("Working dir:", wd, "\n\n")

panel <- readRDS(file.path(wd, "awh_theory/data/theory_panel_1998_2026.rds"))
borders_all <- read_csv("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/state_borders.csv", show_col_types = FALSE)

df50 <- panel %>%
  filter(split != "dc_special") %>%
  arrange(abb, year) %>%
  mutate(
    cpi_factor_2024 = ifelse(!is.na(electricityprice_nominal) & electricityprice_nominal > 0,
                             electricityprice_real2024 / electricityprice_nominal, NA_real_),
    p_motorgas_real = seds_MGACD * cpi_factor_2024,
    ln_p_motorgas_real = ifelse(!is.na(p_motorgas_real) & p_motorgas_real > 0, log(p_motorgas_real), NA_real_),
    ln_res_gas_pc   = ifelse(!is.na(seds_NGRCB) & seds_NGRCB > 0, log(seds_NGRCB / pop), NA_real_),
    ln_gastax_nom   = ifelse(z_gasoline_tax_nominal > 0, log(z_gasoline_tax_nominal), NA_real_),
    p_gt_real_10c   = z_gasoline_tax_real_cpi * 10,
    p_gt_nom_10c    = z_gasoline_tax_nominal * 10,
    ca_car_base     = ifelse(year < 2002 & is.na(environment_CA_car_emissions_standards_21), 0, environment_CA_car_emissions_standards_21),
    # CA Car sensitivity per open_judgment_calls.csv (VA 2025-26=1, NV 2026=0; note CO2 ends 2024 so test both 1998-2024 & 2002-2024)
    ca_car_books    = case_when(abb == "VA" & year %in% 2025:2026 ~ 1, TRUE ~ ca_car_base),
    ca_car_enforced = case_when(abb == "NV" & year == 2026 ~ 0, TRUE ~ ca_car_base),
    # Gas decoupling baseline & judgment-call sensitivities (AL, OK, ME, MO, CO, GA)
    gas_dec_base    = w4_gas_decoupling_21,
    gas_dec_bin3    = as.integer(w4_gas_decoupling_21 == 3),
    gas_dec_bin2    = as.integer(w4_gas_decoupling_21 >= 2),
    # Sensitivity A: Consistent strict rule (OK=0 like AL, GA=0 like OH, ME/MO 24-26=0, CO 07-10=3)
    gas_dec_strict  = case_when(
      abb == "OK" & year >= 2009 ~ 0,
      abb == "GA" & year >= 2011 ~ 0,
      abb %in% c("ME", "MO") & year >= 2024 ~ 0,
      abb == "CO" & year %in% 2007:2010 ~ 3,
      TRUE ~ w4_gas_decoupling_21
    ),
    # Sensitivity B: Inclusive rule (AL=2 like OK, CO 07-10=3)
    gas_dec_incl    = case_when(
      abb == "AL" ~ 2,
      abb == "CO" & year %in% 2007:2010 ~ 3,
      TRUE ~ w4_gas_decoupling_21
    ),
    gas_dec_strict_bin3 = as.integer(gas_dec_strict == 3),
    gas_dec_strict_bin2 = as.integer(gas_dec_strict >= 2),
    gas_dec_incl_bin2   = as.integer(gas_dec_incl >= 2),
    elec_dec_bin2   = as.integer(w4_electric_decoupling_21 >= 2),
    x_eers_ffill    = x_eers
  ) %>%
  group_by(abb) %>%
  tidyr::fill(x_eers_ffill, .direction = "down") %>%
  mutate(
    across(c(ln_gastax_nom, p_gt_real_10c, p_gt_nom_10c, ca_car_base, ca_car_books, ca_car_enforced,
             gas_dec_base, gas_dec_bin3, gas_dec_bin2, gas_dec_strict, gas_dec_strict_bin3, gas_dec_strict_bin2,
             gas_dec_incl, gas_dec_incl_bin2, elec_dec_bin2, x_eers_ffill, w_complete_streets_21),
           ~dplyr::lag(.x, 1), .names = "{.col}_l1"),
    across(c(ca_car_base, gas_dec_bin2, gas_dec_strict_bin2, x_eers_ffill),
           ~dplyr::lag(.x, 3), .names = "{.col}_l3"),
    # Lead-lag differences for log(nom_tax) AND real_tax ($0.10)
    d_lgt_f3 = dplyr::lead(ln_gastax_nom, 3) - dplyr::lead(ln_gastax_nom, 2),
    d_lgt_f2 = dplyr::lead(ln_gastax_nom, 2) - dplyr::lead(ln_gastax_nom, 1),
    d_lgt_f1 = dplyr::lead(ln_gastax_nom, 1) - ln_gastax_nom,
    d_lgt_0  = ln_gastax_nom - dplyr::lag(ln_gastax_nom, 1),
    d_lgt_l1 = dplyr::lag(ln_gastax_nom, 1) - dplyr::lag(ln_gastax_nom, 2),
    d_lgt_l2 = dplyr::lag(ln_gastax_nom, 2) - dplyr::lag(ln_gastax_nom, 3),
    lgt_l3   = dplyr::lag(ln_gastax_nom, 3),

    d_rgt_f2 = dplyr::lead(p_gt_real_10c, 2) - dplyr::lead(p_gt_real_10c, 1),
    d_rgt_f1 = dplyr::lead(p_gt_real_10c, 1) - p_gt_real_10c,
    d_rgt_0  = p_gt_real_10c - dplyr::lag(p_gt_real_10c, 1),
    d_rgt_l1 = dplyr::lag(p_gt_real_10c, 1) - dplyr::lag(p_gt_real_10c, 2),
    d_rgt_l2 = dplyr::lag(p_gt_real_10c, 2) - dplyr::lag(p_gt_real_10c, 3),
    rgt_l3   = dplyr::lag(p_gt_real_10c, 3),

    # Pre-shock controls for LP-DiD
    d2_mgas_pre = dplyr::lag(ln_motorgas_pc, 1) - dplyr::lag(ln_motorgas_pc, 3),
    d2_gdp_pre  = dplyr::lag(ln_realgdp_pc, 1) - dplyr::lag(ln_realgdp_pc, 3),
    real_gt_l1  = dplyr::lag(z_gasoline_tax_real_cpi, 1),
    rev_gt_pc   = z_gasoline_tax_real_cpi * seds_MGACB / pop,
    ln_rev_gt_l1 = ifelse(!is.na(dplyr::lag(rev_gt_pc, 1)) & dplyr::lag(rev_gt_pc, 1) > 0, log(dplyr::lag(rev_gt_pc, 1)), NA_real_)
  ) %>%
  ungroup()

fmt_b <- function(b, se, p) sprintf("%+.4f (%.4f)%s", b, se, ifelse(p<0.01,"***",ifelse(p<0.05,"**",ifelse(p<0.1,"*",""))))

# ==============================================================================
# PART 1: CONTINUOUS GAS TAX TWFE — REAL vs NOMINAL vs LOG(NOMINAL) + PLACEBOS + IMPLIED ELASTICITY!
# ==============================================================================
cat("=== PART 1: CONTINUOUS GAS TAX TWFE (2000-2024) — DISC 35, HOLDOUT 15, FULL 50 ===\n")
cont_rows <- list()
for (sm in list(
  list(lbl = "Disc35",    d = df50 %>% filter(split == "discovery", year >= 2000, year <= 2024)),
  list(lbl = "Holdout15", d = df50 %>% filter(split == "holdout",   year >= 2000, year <= 2024)),
  list(lbl = "Full50",    d = df50 %>% filter(year >= 2000, year <= 2024))
)) {
  for (xvar in c("p_gt_real_10c_l1", "p_gt_nom_10c_l1", "ln_gastax_nom_l1", "p_gt_real_10c", "ln_gastax_nom")) {
    for (y in c("p_motorgas_real", "ln_p_motorgas_real", "ln_motorgas_pc", "ln_co2_trans_pc",
                "ln_co2_nonelec_pc", "ln_co2_total_pc",
                "ln_co2_bldg_pc", "ln_co2_elec_pc", "ln_co2_ind_pc", "windgen_pct", "ln_realgdp_pc")) {
      d2 <- sm$d %>% filter(!is.na(.data[[y]]), !is.na(.data[[xvar]]))
      m <- feols(as.formula(paste0(y, " ~ ", xvar, " | abb + year")), data = d2, cluster = ~abb)
      ct <- coeftable(m)
      cont_rows[[length(cont_rows)+1]] <- tibble(sample=sm$lbl, xvar=xvar, outcome=y,
                                                 beta=ct[1,1], se=ct[1,2], tstat=ct[1,3], pval=ct[1,4], n=nobs(m))
    }
  }
}
cont_df <- bind_rows(cont_rows)
write_csv(cont_df, file.path(out_dir, "kill_t4_arm3b_gastax_continuous_twfe.csv"))

for (xv in c("p_gt_real_10c_l1", "p_gt_nom_10c_l1", "ln_gastax_nom_l1")) {
  cat(sprintf("\n--- Continuous TWFE (%s) across Disc 35, Holdout 15, Full 50 ---\n", xv))
  print(
    cont_df %>%
      filter(xvar == xv) %>%
      mutate(cell = fmt_b(beta, se, pval)) %>%
      select(outcome, sample, cell) %>%
      pivot_wider(names_from = sample, values_from = cell),
    n = 15, width = 180
  )
}

# Implied Price Elasticity of Gasoline Demand via 2SLS (IV = gas tax -> ln_p_motorgas_real -> ln_motorgas_pc / ln_co2_trans_pc)!
cat("\n--- ECONOMIC PLAUSIBILITY CHECK: IMPLIED 2SLS PRICE ELASTICITY OF GASOLINE DEMAND! ---\n")
cat("(Literature consensus short/medium-run gasoline price elasticity: -0.20 to -0.45! Values < -1.0 scream CONFOUNDING!)\n")
iv_rows <- list()
for (sm in list(
  list(lbl = "Disc35",    d = df50 %>% filter(split == "discovery", year >= 2000, year <= 2024)),
  list(lbl = "Holdout15", d = df50 %>% filter(split == "holdout",   year >= 2000, year <= 2024)),
  list(lbl = "Full50",    d = df50 %>% filter(year >= 2000, year <= 2024))
)) {
  for (iv_x in c("p_gt_real_10c", "p_gt_nom_10c", "ln_gastax_nom")) {
    for (y in c("ln_motorgas_pc", "ln_co2_trans_pc")) {
      m_iv <- feols(as.formula(paste0(y, " ~ 1 | abb + year | ln_p_motorgas_real ~ ", iv_x)),
                    data = sm$d, cluster = ~abb)
      ct <- coeftable(m_iv)
      fs <- fitstat(m_iv, "ivf")$ivf1$stat
      iv_rows[[length(iv_rows)+1]] <- tibble(sample=sm$lbl, iv=iv_x, outcome=y,
                                             implied_elasticity=ct[1,1], se=ct[1,2], pval=ct[1,4], first_stage_F=fs)
    }
  }
}
iv_df <- bind_rows(iv_rows)
write_csv(iv_df, file.path(out_dir, "kill_t4_arm3b_gastax_implied_elasticity.csv"))
print(iv_df %>% mutate(across(where(is.numeric), ~round(.x, 3))), n = 20, width = 150)

# ==============================================================================
# PART 2: DISTRIBUTED LEAD-LAG FALSIFICATION (HUNTER 6 REVERSE-CAUSALITY TEST!)
#   Replicate on Disc 35, Holdout 15, AND Full 50!
# ==============================================================================
cat("\n=== PART 2: DISTRIBUTED LEAD-LAG FALSIFICATION (DO FUTURE GAS TAX HIKES PREDICT CURRENT CONSUMPTION?) ===\n")
ll_rows <- list()
for (sm in list(
  list(lbl = "Disc35",    d = df50 %>% filter(split == "discovery", year <= 2024)),
  list(lbl = "Holdout15", d = df50 %>% filter(split == "holdout",   year <= 2024)),
  list(lbl = "Full50",    d = df50 %>% filter(year <= 2024))
)) {
  for (spec in list(
    list(name = "LogNom_LeadLag", rhs = "d_lgt_f2 + d_lgt_f1 + d_lgt_0 + d_lgt_l1 + d_lgt_l2 + lgt_l3"),
    list(name = "Real10c_LeadLag",rhs = "d_rgt_f2 + d_rgt_f1 + d_rgt_0 + d_rgt_l1 + d_rgt_l2 + rgt_l3")
  )) {
    for (y in c("ln_p_motorgas_real", "ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_total_pc", "ln_co2_bldg_pc")) {
      m <- feols(as.formula(paste0(y, " ~ ", spec$rhs, " | abb + year")), data = sm$d, cluster = ~abb)
      ct <- coeftable(m)
      for (tm in rownames(ct)) {
        ll_rows[[length(ll_rows)+1]] <- tibble(sample=sm$lbl, spec=spec$name, outcome=y, term=tm,
                                               beta=ct[tm,1], se=ct[tm,2], pval=ct[tm,4], n=nobs(m))
      }
    }
  }
}
ll_df <- bind_rows(ll_rows)
write_csv(ll_df, file.path(out_dir, "kill_t4_arm3b_gastax_leadlag_falsification.csv"))

for (sp_nm in c("LogNom_LeadLag", "Real10c_LeadLag")) {
  cat(sprintf("\n--- %s (ln_motorgas_pc & ln_co2_trans_pc) ---\n", sp_nm))
  print(
    ll_df %>%
      filter(spec == sp_nm, outcome %in% c("ln_p_motorgas_real", "ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_total_pc")) %>%
      mutate(cell = fmt_b(beta, se, pval)) %>%
      select(outcome, term, sample, cell) %>%
      pivot_wider(names_from = sample, values_from = cell),
    n = 30, width = 180
  )
}

# ==============================================================================
# PART 3: DISCRETE GAS TAX HIKE EVENT STUDIES (SUNAB + CLEAN LP-DiD +/- PRE-TREND/GDP/REV CONTROLS)
#   Shock defs: >=5c nominal, >=4c nominal, >=4c real, >=5c real on Disc 35, Holdout 15, Full 50!
# ==============================================================================
cat("\n=== PART 3: DISCRETE GAS TAX HIKE EVENT STUDIES (SUNAB & CLEAN LP-DiD) ===\n")

exact_sunab_pretest <- function(m, data_used, gcol, min_k = -5, max_k = -2) {
  ct <- coeftable(summary(m))
  pre_names <- intersect(paste0("year::", min_k:max_k), rownames(ct))
  if (length(pre_names) < 2) return(list(pre_F = NA_real_, pre_p = NA_real_, pre_betas = ""))
  pre_b_str <- paste(sprintf("%s:%+.3f(p=%.2f)", sub("year::", "t", pre_names),
                             ct[pre_names, "Estimate"], ct[pre_names, "Pr(>|t|)"]), collapse = " ")
  b_raw <- coef(m); V_raw <- vcov(m)
  cn <- intersect(names(b_raw)[!is.na(b_raw)], rownames(V_raw))
  b_raw <- b_raw[cn]; V_raw <- V_raw[cn, cn, drop = FALSE]
  d_tr <- data_used %>% filter(.data[[gcol]] < 10000) %>% mutate(rel_t = year - .data[[gcol]])
  W <- matrix(0, nrow = length(pre_names), ncol = length(b_raw))
  colnames(W) <- cn
  for (i in seq_along(pre_names)) {
    k <- as.integer(sub("year::", "", pre_names[i]))
    cols_k <- grep(paste0("^year::", k, ":cohort::"), cn, value = TRUE)
    if (length(cols_k) == 0) next
    cohs <- as.integer(sub(".*cohort::", "", cols_k))
    cnts <- sapply(cohs, function(g) sum(d_tr[[gcol]] == g & d_tr$rel_t == k))
    if (sum(cnts) == 0) next
    W[i, cols_k] <- cnts / sum(cnts)
  }
  b_agg <- as.numeric(W %*% b_raw)
  V_agg <- W %*% V_raw %*% t(W)
  stat <- tryCatch(as.numeric(t(b_agg) %*% solve(V_agg) %*% b_agg) / length(pre_names), error = function(e) NA_real_)
  G <- n_distinct(data_used$abb)
  p_agg <- ifelse(!is.na(stat), pf(stat, df1 = length(pre_names), df2 = max(1, G - 1), lower.tail = FALSE), NA_real_)
  list(pre_F = stat, pre_p = p_agg, pre_betas = pre_b_str)
}

run_lpdid_gt <- function(data, treat_post_var, y_var, horizons = c(-5, -4, -3, -2, 0, 1, 2, 3, 4, 5, 6), ctrls = NULL) {
  d <- data %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(
      D = as.integer(.data[[treat_post_var]] > 0),
      D_lag1 = dplyr::lag(D, 1),
      onset = as.integer(D == 1 & D_lag1 == 0),
      ever_D_up_to_t = cummax(replace_na(D, 0)),
      y_lag1 = dplyr::lag(.data[[y_var]], 1)
    ) %>%
    ungroup()

  out <- list()
  for (h in horizons) {
    if (h == -1) {
      out[[length(out)+1]] <- tibble(h = -1L, beta = 0, se = 0, pval = NA_real_, n_obs = NA_integer_, n_tr = NA_integer_)
      next
    }
    dh <- d %>%
      group_by(abb) %>%
      mutate(
        y_lead = if (h >= 0) dplyr::lead(.data[[y_var]], h) else dplyr::lag(.data[[y_var]], -h),
        dy = y_lead - y_lag1,
        D_lead_max = if (h >= 0) sapply(seq_along(D), function(i) max(D[i:min(length(D), i + h)], na.rm = TRUE)) else D
      ) %>%
      ungroup() %>%
      filter(!is.na(dy), !is.na(onset), onset == 1 | (ever_D_up_to_t == 0 & D_lead_max == 0))

    n_tr <- sum(dh$onset == 1)
    if (n_tr < 3 || nrow(dh) < 25) next
    rhs <- if (is.null(ctrls)) "onset" else paste(c("onset", ctrls), collapse = " + ")
    m <- tryCatch(feols(as.formula(paste0("dy ~ ", rhs, " | year")), data = dh, cluster = ~abb), error = function(e) NULL)
    if (is.null(m)) next
    ct <- coeftable(m)
    out[[length(out)+1]] <- tibble(h = as.integer(h), beta = ct["onset", 1], se = ct["onset", 2], pval = ct["onset", 4],
                                   n_obs = nobs(m), n_tr = n_tr)
  }
  bind_rows(out)
}

# Construct cohort variables on 1998-2024 panel
df_es <- df50 %>%
  filter(year >= 1998, year <= 2024) %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    ev_nom5  = as.integer(year >= 2000 & !is.na(d_gastax_nom)  & d_gastax_nom  >= 0.05),
    ev_nom4  = as.integer(year >= 2000 & !is.na(d_gastax_nom)  & d_gastax_nom  >= 0.04),
    ev_real4 = as.integer(year >= 2000 & !is.na(d_gastax_real) & d_gastax_real >= 0.04),
    ev_real5 = as.integer(year >= 2000 & !is.na(d_gastax_real) & d_gastax_real >= 0.05),
    post_nom5  = cummax(ev_nom5),
    post_nom4  = cummax(ev_nom4),
    post_real4 = cummax(ev_real4),
    post_real5 = cummax(ev_real5),
    g_nom5  = ifelse(any(ev_nom5 == 1),  min(year[ev_nom5 == 1]),  10000),
    g_nom4  = ifelse(any(ev_nom4 == 1),  min(year[ev_nom4 == 1]),  10000),
    g_real4 = ifelse(any(ev_real4 == 1), min(year[ev_real4 == 1]), 10000),
    g_real5 = ifelse(any(ev_real5 == 1), min(year[ev_real5 == 1]), 10000)
  ) %>%
  ungroup()

cat("Treated state counts (2000-2024) by shock definition & split:\n")
print(
  df_es %>% distinct(abb, split, g_nom5, g_nom4, g_real4, g_real5) %>%
    group_by(split) %>%
    summarise(n_st = n(), n_nom5 = sum(g_nom5<10000), n_nom4 = sum(g_nom4<10000),
              n_real4 = sum(g_real4<10000), n_real5 = sum(g_real5<10000), .groups = "drop")
)

# 3A. SUNAB across all 4 shock definitions & 3 samples!
gt_sunab_rows <- list()
for (sm in list(
  list(lbl = "Disc35",    d = df_es %>% filter(split == "discovery")),
  list(lbl = "Holdout15", d = df_es %>% filter(split == "holdout")),
  list(lbl = "Full50",    d = df_es)
)) {
  for (gcol in c("g_nom5", "g_nom4", "g_real4", "g_real5")) {
    for (y in c("z_gasoline_tax_nominal", "z_gasoline_tax_real_cpi", "p_motorgas_real", "ln_p_motorgas_real",
                "ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_total_pc", "ln_co2_bldg_pc", "ln_co2_elec_pc")) {
      d2 <- sm$d %>% filter(!is.na(.data[[y]]))
      m <- tryCatch(feols(as.formula(paste0(y, " ~ sunab(", gcol, ", year, ref.p = -1) | abb + year")),
                          data = d2, cluster = ~abb), error = function(e) NULL)
      if (is.null(m)) next
      s_att <- summary(m, agg = "att")$coeftable
      pt <- exact_sunab_pretest(m, d2, gcol, -5, -2)
      # Also extract t=0, +1, +2, +4
      ct_ev <- coeftable(summary(m))
      get_k <- function(k) { nm <- paste0("year::", k); if (nm %in% rownames(ct_ev)) ct_ev[nm, 1] else NA_real_ }
      gt_sunab_rows[[length(gt_sunab_rows)+1]] <- tibble(
        sample = sm$lbl, shock = gcol, outcome = y, n_tr = n_distinct(d2$abb[d2[[gcol]] < 10000]),
        att = s_att[1,1], se = s_att[1,2], pval = s_att[1,4],
        pre_F = pt$pre_F, pre_p = pt$pre_p,
        b_m4 = get_k(-4), b_m3 = get_k(-3), b_m2 = get_k(-2),
        b_p0 = get_k(0), b_p1 = get_k(1), b_p2 = get_k(2), b_p4 = get_k(4),
        pre_betas = pt$pre_betas
      )
    }
  }
}
gt_sunab_df <- bind_rows(gt_sunab_rows)
write_csv(gt_sunab_df, file.path(out_dir, "kill_t4_arm3b_gastax_sunab.csv"))

cat("\n--- SUNAB DISCRETE GAS TAX HIKES: ATT & EXACT PRE-TREND WALD p (FULL 50 vs HOLDOUT 15 vs DISC 35) ---\n")
print(
  gt_sunab_df %>%
    filter(shock %in% c("g_nom5", "g_real4"),
           outcome %in% c("z_gasoline_tax_nominal", "ln_p_motorgas_real", "ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_total_pc", "ln_co2_bldg_pc")) %>%
    mutate(cell = sprintf("%+.3f (%.3f)%s [pre p=%.2f]", att, se,
                          ifelse(pval<0.01,"***",ifelse(pval<0.05,"**",ifelse(pval<0.1,"*",""))), pre_p)) %>%
    select(shock, outcome, sample, cell) %>%
    pivot_wider(names_from = sample, values_from = cell),
  n = 20, width = 220
)

cat("\n--- SUNAB PRE-TREND COEFFICIENTS (t=-4,-3,-2 vs t=0,+1,+2,+4) ON FULL 50 ---\n")
print(
  gt_sunab_df %>%
    filter(sample == "Full50", outcome %in% c("ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_total_pc", "ln_co2_bldg_pc")) %>%
    mutate(across(c(att, se, pval, pre_p, b_m4, b_m3, b_m2, b_p0, b_p1, b_p2, b_p4), ~round(.x, 3))) %>%
    select(shock, outcome, att, se, pval, pre_p, b_m4, b_m3, b_m2, b_p0, b_p1, b_p2, b_p4),
  n = 20, width = 190
)

# 3B. CLEAN LP-DiD (UNCONTROLLED + CONTROLLING FOR PRIOR VMT/MGAS DRIFT, GDP DRIFT, & HIGHWAY REVENUE!)
gt_lp_rows <- list()
for (sm in list(
  list(lbl = "Disc35",    d = df_es %>% filter(split == "discovery")),
  list(lbl = "Holdout15", d = df_es %>% filter(split == "holdout")),
  list(lbl = "Full50",    d = df_es)
)) {
  for (sh in list(
    list(name = "Nom5c_Raw",     pvar = "post_nom5",  ctrls = NULL),
    list(name = "Nom5c_CtrlAll", pvar = "post_nom5",  ctrls = c("d2_mgas_pre", "d2_gdp_pre", "real_gt_l1")),
    list(name = "Nom4c_Raw",     pvar = "post_nom4",  ctrls = NULL),
    list(name = "Real4c_Raw",    pvar = "post_real4", ctrls = NULL),
    list(name = "Real4c_CtrlAll",pvar = "post_real4", ctrls = c("d2_mgas_pre", "d2_gdp_pre", "real_gt_l1"))
  )) {
    for (y in c("z_gasoline_tax_nominal", "ln_p_motorgas_real", "ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_total_pc", "ln_co2_bldg_pc")) {
      r <- run_lpdid_gt(sm$d, sh$pvar, y, horizons = c(-5, -4, -3, -2, 0, 1, 2, 3, 4, 6), ctrls = sh$ctrls)
      if (nrow(r) > 0) {
        r$sample <- sm$lbl; r$spec <- sh$name; r$outcome <- y
        gt_lp_rows[[length(gt_lp_rows)+1]] <- r
      }
    }
  }
}
gt_lp_df <- bind_rows(gt_lp_rows)
write_csv(gt_lp_df, file.path(out_dir, "kill_t4_arm3b_gastax_lpdid.csv"))

cat("\n--- CLEAN LP-DiD (Nom5c Raw vs Controlled, Real4c Raw vs Controlled) ON FULL 50 & HOLDOUT 15 ---\n")
print(
  gt_lp_df %>%
    filter(sample %in% c("Holdout15", "Full50"),
           spec %in% c("Nom5c_Raw", "Nom5c_CtrlAll", "Real4c_Raw", "Real4c_CtrlAll"),
           outcome %in% c("ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_total_pc"),
           h %in% c(-4, -2, 0, 1, 2, 4, 6)) %>%
    mutate(cell = sprintf("%+.3f%s", beta, ifelse(!is.na(pval)&pval<0.01,"***",ifelse(!is.na(pval)&pval<0.05,"**",ifelse(!is.na(pval)&pval<0.1,"*",""))))) %>%
    select(sample, spec, outcome, h, cell) %>%
    pivot_wider(names_from = h, values_from = cell, names_prefix = "h"),
  n = 30, width = 190
)

# ==============================================================================
# PART 4: CROSS-BORDER FUEL SHOPPING ACROSS ALL 107 CONTIGUOUS BORDER PAIRS (FULL 48!)
#   Plus small Northeast/Mid-Atlantic state test!
# ==============================================================================
cat("\n=== PART 4: CROSS-BORDER FUEL SHOPPING (ALL 107 BORDER PAIRS, FULL 48 CONTIGUOUS STATES) ===\n")
dir_pairs50 <- bind_rows(
  borders_all %>% select(abb = State1, nbr = State2, PairID),
  borders_all %>% select(abb = State2, nbr = State1, PairID)
)

nbr_gt50 <- dir_pairs50 %>%
  inner_join(df50 %>% filter(year >= 1998, year <= 2024) %>%
               select(nbr = abb, year, nbr_gt_r = p_gt_real_10c, nbr_gt_n = p_gt_nom_10c,
                      nbr_lgt = ln_gastax_nom, nbr_pop = pop),
             by = "nbr", relationship = "many-to-many") %>%
  group_by(abb, year) %>%
  summarise(
    nbr_gt_r_mean  = mean(nbr_gt_r, na.rm=TRUE),
    nbr_gt_r_popwt = weighted.mean(nbr_gt_r, w = nbr_pop, na.rm=TRUE),
    nbr_lgt_mean   = mean(nbr_lgt, na.rm=TRUE),
    nbr_lgt_popwt  = weighted.mean(nbr_lgt, w = nbr_pop, na.rm=TRUE),
    .groups = "drop"
  )

d_shop <- df50 %>%
  filter(year >= 1998, year <= 2024) %>%
  inner_join(nbr_gt50, by = c("abb", "year")) %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    nbr_gt_r_mean_l1 = dplyr::lag(nbr_gt_r_mean, 1),
    nbr_lgt_mean_l1  = dplyr::lag(nbr_lgt_mean, 1),
    small_ne_state   = as.integer(abb %in% c("CT","DE","MA","MD","NH","NJ","RI","VT"))
  ) %>%
  ungroup() %>%
  filter(year >= 2000)

shop_rows <- list()
for (sp_def in list(
  list(tag = "All48_Real10c_t0",   d = d_shop, rhs = "p_gt_real_10c + nbr_gt_r_mean",     own = "p_gt_real_10c",    nbr = "nbr_gt_r_mean"),
  list(tag = "All48_Real10c_l1",   d = d_shop, rhs = "p_gt_real_10c_l1 + nbr_gt_r_mean_l1",own = "p_gt_real_10c_l1", nbr = "nbr_gt_r_mean_l1"),
  list(tag = "All48_LogNom_t0",    d = d_shop, rhs = "ln_gastax_nom + nbr_lgt_mean",      own = "ln_gastax_nom",    nbr = "nbr_lgt_mean"),
  list(tag = "All48_LogNom_l1",    d = d_shop, rhs = "ln_gastax_nom_l1 + nbr_lgt_mean_l1",own = "ln_gastax_nom_l1", nbr = "nbr_lgt_mean_l1"),
  list(tag = "SmallNE8_LogNom_t0", d = d_shop %>% filter(small_ne_state == 1), rhs = "ln_gastax_nom + nbr_lgt_mean", own = "ln_gastax_nom", nbr = "nbr_lgt_mean"),
  list(tag = "NonNE40_LogNom_t0",  d = d_shop %>% filter(small_ne_state == 0), rhs = "ln_gastax_nom + nbr_lgt_mean", own = "ln_gastax_nom", nbr = "nbr_lgt_mean")
)) {
  for (y in c("ln_motorgas_pc", "ln_co2_trans_pc", "p_motorgas_real")) {
    m <- feols(as.formula(paste0(y, " ~ ", sp_def$rhs, " | abb + year")), data = sp_def$d, cluster = ~abb)
    ct <- coeftable(m)
    shop_rows[[length(shop_rows)+1]] <- tibble(
      spec = sp_def$tag, outcome = y,
      own_b = ct[sp_def$own,1], own_se = ct[sp_def$own,2], own_p = ct[sp_def$own,4],
      nbr_b = ct[sp_def$nbr,1], nbr_se = ct[sp_def$nbr,2], nbr_p = ct[sp_def$nbr,4],
      n = nobs(m)
    )
  }
}

# Also Dyadic 107-pair border gas-tax difference regression!
dyad_gt <- borders_all %>%
  inner_join(df50 %>% filter(year >= 2000, year <= 2024) %>%
               select(State1 = abb, year, lgt1 = ln_gastax_nom, rgt1 = p_gt_real_10c, mg1 = ln_motorgas_pc, tr1 = ln_co2_trans_pc),
             by = "State1", relationship = "many-to-many") %>%
  inner_join(df50 %>% filter(year >= 2000, year <= 2024) %>%
               select(State2 = abb, year, lgt2 = ln_gastax_nom, rgt2 = p_gt_real_10c, mg2 = ln_motorgas_pc, tr2 = ln_co2_trans_pc),
             by = c("State2", "year")) %>%
  mutate(d_lgt = lgt1 - lgt2, d_rgt = rgt1 - rgt2, d_mg = mg1 - mg2, d_tr = tr1 - tr2)

for (y_pair in list(c("d_mg", "ln_motorgas_pc"), c("d_tr", "ln_co2_trans_pc"))) {
  m_dl <- feols(as.formula(paste0(y_pair[1], " ~ d_lgt | PairID + year")), data = dyad_gt, cluster = ~State1 + State2)
  m_dr <- feols(as.formula(paste0(y_pair[1], " ~ d_rgt | PairID + year")), data = dyad_gt, cluster = ~State1 + State2)
  shop_rows[[length(shop_rows)+1]] <- tibble(spec="Dyadic_107Pairs_LogNom", outcome=y_pair[2],
                                             own_b=coeftable(m_dl)[1,1], own_se=coeftable(m_dl)[1,2], own_p=coeftable(m_dl)[1,4],
                                             nbr_b=NA_real_, nbr_se=NA_real_, nbr_p=NA_real_, n=nobs(m_dl))
  shop_rows[[length(shop_rows)+1]] <- tibble(spec="Dyadic_107Pairs_Real10c", outcome=y_pair[2],
                                             own_b=coeftable(m_dr)[1,1], own_se=coeftable(m_dr)[1,2], own_p=coeftable(m_dr)[1,4],
                                             nbr_b=NA_real_, nbr_se=NA_real_, nbr_p=NA_real_, n=nobs(m_dr))
}
shop_df <- bind_rows(shop_rows)
write_csv(shop_df, file.path(out_dir, "kill_t4_arm3b_fuel_shopping_107pairs.csv"))
print(shop_df %>% mutate(across(where(is.numeric) & !matches("^n$"), ~round(.x, 4))), n = 25, width = 180)

# ==============================================================================
# PART 5: GAS TAX FRAGILITY SUITE ON FULL 50 (50-STATE LOSO, 4-REGION LORO, 1000-PERM RI, SENSEMAKR)
# ==============================================================================
cat("\n=== PART 5: GAS TAX FRAGILITY SUITE (FULL 50) ===\n")
d50_gt <- df50 %>% filter(year >= 2000, year <= 2024)

# 5A. 50-state LOSO (continuous ln_gastax_nom_l1 AND p_gt_real_10c_l1 AND discrete Nom5c LP-DiD h=2)
loso_gt <- bind_rows(lapply(c("NONE", sort(unique(d50_gt$abb))), function(st) {
  ds <- if (st == "NONE") d50_gt else d50_gt %>% filter(abb != st)
  m_lm <- feols(ln_motorgas_pc ~ ln_gastax_nom_l1 | abb + year, data = ds, cluster = ~abb)
  m_lt <- feols(ln_co2_trans_pc ~ ln_gastax_nom_l1 | abb + year, data = ds, cluster = ~abb)
  m_rm <- feols(ln_motorgas_pc ~ p_gt_real_10c_l1 | abb + year, data = ds, cluster = ~abb)
  m_rt <- feols(ln_co2_trans_pc ~ p_gt_real_10c_l1 | abb + year, data = ds, cluster = ~abb)
  ds_es <- if (st == "NONE") df_es else df_es %>% filter(abb != st)
  lp2 <- run_lpdid_gt(ds_es, "post_nom5", "ln_motorgas_pc", horizons = 2)
  tibble(
    dropped = st,
    lgt_mg_b = coeftable(m_lm)[1,1], lgt_mg_p = coeftable(m_lm)[1,4],
    lgt_tr_b = coeftable(m_lt)[1,1], lgt_tr_p = coeftable(m_lt)[1,4],
    rgt_mg_b = coeftable(m_rm)[1,1], rgt_mg_p = coeftable(m_rm)[1,4],
    rgt_tr_b = coeftable(m_rt)[1,1], rgt_tr_p = coeftable(m_rt)[1,4],
    lp_nom5_h2_mg_b = ifelse(nrow(lp2)==1, lp2$beta, NA_real_),
    lp_nom5_h2_mg_p = ifelse(nrow(lp2)==1, lp2$pval, NA_real_)
  )
}))
write_csv(loso_gt, file.path(out_dir, "kill_t4_arm3b_gastax_loso50.csv"))
cat(sprintf("LOSO 50 (ln_gastax_nom_l1 -> ln_motorgas_pc):  b in [%+.4f, %+.4f], max_p=%.4f (drop %s)\n",
            min(loso_gt$lgt_mg_b), max(loso_gt$lgt_mg_b), max(loso_gt$lgt_mg_p), loso_gt$dropped[which.max(loso_gt$lgt_mg_p)]))
cat(sprintf("LOSO 50 (ln_gastax_nom_l1 -> ln_co2_trans_pc): b in [%+.4f, %+.4f], max_p=%.4f (drop %s)\n",
            min(loso_gt$lgt_tr_b), max(loso_gt$lgt_tr_b), max(loso_gt$lgt_tr_p), loso_gt$dropped[which.max(loso_gt$lgt_tr_p)]))
cat(sprintf("LOSO 50 (LP-DiD Nom5c h=2 -> ln_motorgas_pc):  b in [%+.4f, %+.4f], max_p=%.4f (drop %s)\n",
            min(loso_gt$lp_nom5_h2_mg_b, na.rm=TRUE), max(loso_gt$lp_nom5_h2_mg_b, na.rm=TRUE),
            max(loso_gt$lp_nom5_h2_mg_p, na.rm=TRUE), loso_gt$dropped[which.max(loso_gt$lp_nom5_h2_mg_p)]))

# 5B. 4-Region LORO
loro_gt <- bind_rows(lapply(c("NONE", sort(unique(na.omit(d50_gt$census_region)))), function(reg) {
  ds <- if (reg == "NONE") d50_gt else d50_gt %>% filter(census_region != reg)
  ds_es <- if (reg == "NONE") df_es else df_es %>% filter(census_region != reg)
  m_lm <- feols(ln_motorgas_pc ~ ln_gastax_nom_l1 | abb + year, data = ds, cluster = ~abb)
  m_lt <- feols(ln_co2_trans_pc ~ ln_gastax_nom_l1 | abb + year, data = ds, cluster = ~abb)
  m_rm <- feols(ln_motorgas_pc ~ p_gt_real_10c_l1 | abb + year, data = ds, cluster = ~abb)
  lp2  <- run_lpdid_gt(ds_es, "post_nom5", "ln_motorgas_pc", horizons = 2)
  lp2t <- run_lpdid_gt(ds_es, "post_nom5", "ln_co2_trans_pc", horizons = 2)
  tibble(
    dropped_region = reg,
    lgt_mg = fmt_b(coeftable(m_lm)[1,1], coeftable(m_lm)[1,2], coeftable(m_lm)[1,4]),
    lgt_tr = fmt_b(coeftable(m_lt)[1,1], coeftable(m_lt)[1,2], coeftable(m_lt)[1,4]),
    rgt_mg = fmt_b(coeftable(m_rm)[1,1], coeftable(m_rm)[1,2], coeftable(m_rm)[1,4]),
    lp_nom5_h2_mg = ifelse(nrow(lp2)==1, fmt_b(lp2$beta, lp2$se, lp2$pval), NA_character_),
    lp_nom5_h2_tr = ifelse(nrow(lp2t)==1, fmt_b(lp2t$beta, lp2t$se, lp2t$pval), NA_character_)
  )
}))
write_csv(loro_gt, file.path(out_dir, "kill_t4_arm3b_gastax_loro4.csv"))
print(loro_gt, width = 180)

# 5C. 1,000-Perm RI & sensemakr on Full 50 (continuous & discrete!)
run_ri_fast <- function(dat, xvar, yvar, B = 1000) {
  d <- dat %>% filter(!is.na(.data[[yvar]]), !is.na(.data[[xvar]])) %>% select(abb, year, y = all_of(yvar), x = all_of(xvar))
  m <- feols(y ~ x | abb + year, data = d, cluster = ~abb)
  b_obs <- unname(coef(m)[1]); se_cl <- unname(coeftable(m)[1,2]); p_cl <- unname(coeftable(m)[1,4])
  G <- n_distinct(d$abb)
  ss <- sensemakr::sensitivity_stats(b_obs, se_cl, dof = G - 1, q = 1, alpha = 0.05)

  yw <- d %>% select(abb, year, y) %>% pivot_wider(names_from = year, values_from = y) %>% arrange(abb)
  xw <- d %>% select(abb, year, x) %>% pivot_wider(names_from = year, values_from = x) %>% arrange(abb)
  ym <- as.matrix(yw[,-1]); xm <- as.matrix(xw[,-1])
  dd <- function(M) sweep(sweep(M, 1, rowMeans(M), "-"), 2, colMeans(M), "-") + mean(M)
  yd <- dd(ym); xd <- dd(xm)
  nS <- nrow(ym)
  bp <- numeric(B)
  for (b in seq_len(B)) {
    xp <- xd[sample.int(nS), , drop = FALSE]
    bp[b] <- sum(yd * xp) / sum(xp * xp)
  }
  tibble(b_obs = b_obs, se_cl = se_cl, p_cl = p_cl, p_ri = (1 + sum(abs(bp) >= abs(b_obs))) / (B + 1),
         rv_q_cl = ss$rv_q, rv_qa_cl = ss$rv_qa, G = G)
}

ri_gt <- bind_rows(
  run_ri_fast(d50_gt, "ln_gastax_nom_l1", "ln_motorgas_pc") %>% mutate(spec = "Full50_LogNom_l1", outcome = "ln_motorgas_pc"),
  run_ri_fast(d50_gt, "ln_gastax_nom_l1", "ln_co2_trans_pc") %>% mutate(spec = "Full50_LogNom_l1", outcome = "ln_co2_trans_pc"),
  run_ri_fast(d50_gt, "ln_gastax_nom_l1", "ln_co2_total_pc") %>% mutate(spec = "Full50_LogNom_l1", outcome = "ln_co2_total_pc"),
  run_ri_fast(d50_gt, "p_gt_real_10c_l1", "ln_motorgas_pc") %>% mutate(spec = "Full50_Real10c_l1", outcome = "ln_motorgas_pc"),
  run_ri_fast(d50_gt, "p_gt_real_10c_l1", "ln_co2_trans_pc") %>% mutate(spec = "Full50_Real10c_l1", outcome = "ln_co2_trans_pc"),
  run_ri_fast(df50 %>% filter(split == "holdout", year >= 2000, year <= 2024), "ln_gastax_nom_l1", "ln_motorgas_pc") %>% mutate(spec = "Holdout15_LogNom_l1", outcome = "ln_motorgas_pc"),
  run_ri_fast(df50 %>% filter(split == "holdout", year >= 2000, year <= 2024), "ln_gastax_nom_l1", "ln_co2_trans_pc") %>% mutate(spec = "Holdout15_LogNom_l1", outcome = "ln_co2_trans_pc")
)
write_csv(ri_gt, file.path(out_dir, "kill_t4_arm3b_gastax_ri_sensemakr.csv"))
print(ri_gt %>% mutate(across(where(is.numeric) & !matches("^G$"), ~round(.x, 4))) %>%
        select(spec, outcome, b_obs, se_cl, p_cl, p_ri, rv_q_cl, rv_qa_cl), width = 160)

# ==============================================================================
# PART 6: DIFFUSE-SECTOR MANDATES AUDIT (CA CAR STANDARDS, GAS DECOUPLING, EERS, ELEC DECOUPLING)
#   With ALL open_judgment_calls.csv sensitivity codings on Disc 35, Holdout 15, Full 50!
# ==============================================================================
cat("\n=== PART 6: DIFFUSE-SECTOR MANDATES AUDIT (CA CAR STDS, GAS DECOUPLING, EERS) ===\n")
mand_rows <- list()
for (sm in list(
  list(lbl = "Disc35",    d = df50 %>% filter(split == "discovery", year >= 2000, year <= 2024)),
  list(lbl = "Holdout15", d = df50 %>% filter(split == "holdout",   year >= 2000, year <= 2024)),
  list(lbl = "Full50",    d = df50 %>% filter(year >= 2000, year <= 2024))
)) {
  # 1) CA Car Standards (2002-2024 & 2000-2024, l1 & l3)
  for (spec in list(
    list(name = "CA_Car_Base_02_24_l1",    d = sm$d %>% filter(year >= 2002), x = "ca_car_base_l1",    ys = c("ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_total_pc")),
    list(name = "CA_Car_Base_02_24_l3",    d = sm$d %>% filter(year >= 2002), x = "ca_car_base_l3",    ys = c("ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_total_pc")),
    list(name = "CA_Car_Base_00_24_l1",    d = sm$d,                          x = "ca_car_base_l1",    ys = c("ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_total_pc")),
    list(name = "GasDec_Ord_Base_l1",      d = sm$d,                          x = "gas_dec_base_l1",   ys = c("ln_res_gas_pc", "ln_co2_res_pc", "ln_co2_bldg_pc", "ln_co2_total_pc")),
    list(name = "GasDec_Bin2_Base_l1",     d = sm$d,                          x = "gas_dec_bin2_l1",   ys = c("ln_res_gas_pc", "ln_co2_res_pc", "ln_co2_bldg_pc", "ln_co2_total_pc")),
    list(name = "GasDec_Bin3_Base_l1",     d = sm$d,                          x = "gas_dec_bin3_l1",   ys = c("ln_res_gas_pc", "ln_co2_res_pc", "ln_co2_bldg_pc", "ln_co2_total_pc")),
    list(name = "GasDec_Strict_Bin2_l1",   d = sm$d,                          x = "gas_dec_strict_bin2_l1", ys = c("ln_res_gas_pc", "ln_co2_res_pc", "ln_co2_bldg_pc", "ln_co2_total_pc")),
    list(name = "GasDec_Strict_Bin3_l1",   d = sm$d,                          x = "gas_dec_strict_bin3_l1", ys = c("ln_res_gas_pc", "ln_co2_res_pc", "ln_co2_bldg_pc", "ln_co2_total_pc")),
    list(name = "GasDec_Incl_Bin2_l1",     d = sm$d,                          x = "gas_dec_incl_bin2_l1",   ys = c("ln_res_gas_pc", "ln_co2_res_pc", "ln_co2_bldg_pc", "ln_co2_total_pc")),
    list(name = "GasDec_Bin2_Base_l3",     d = sm$d,                          x = "gas_dec_bin2_l3",   ys = c("ln_res_gas_pc", "ln_co2_res_pc", "ln_co2_bldg_pc", "ln_co2_total_pc")),
    list(name = "EERS_Target_l1",          d = sm$d,                          x = "x_eers_ffill_l1",   ys = c("ln_sales_pc", "ln_co2_bldg_pc", "ln_co2_elec_pc", "ln_co2_total_pc")),
    list(name = "ElecDec_Bin2_l1",         d = sm$d,                          x = "elec_dec_bin2_l1",  ys = c("ln_sales_pc", "ln_co2_elec_pc", "ln_co2_total_pc")),
    list(name = "CompleteStreets_l1",      d = sm$d,                          x = "w_complete_streets_21_l1", ys = c("ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_total_pc"))
  )) {
    for (y in spec$ys) {
      d2 <- spec$d %>% filter(!is.na(.data[[y]]), !is.na(.data[[spec$x]]))
      if (sd(d2[[spec$x]]) == 0) next
      m <- feols(as.formula(paste0(y, " ~ ", spec$x, " | abb + year")), data = d2, cluster = ~abb)
      ct <- coeftable(m)
      mand_rows[[length(mand_rows)+1]] <- tibble(sample=sm$lbl, spec=spec$name, outcome=y,
                                                 beta=ct[1,1], se=ct[1,2], pval=ct[1,4], n=nobs(m))
    }
  }
}

# Add SUNAB for CA Car Standards & Gas Decoupling (Base & Strict) on Full 50!
df_m_es <- df50 %>%
  filter(year >= 1998, year <= 2024) %>%
  group_by(abb) %>%
  summarise(
    g_ca_car    = ifelse(any(ca_car_base == 1 & year >= 2002), min(year[ca_car_base == 1 & year >= 2002]), 10000),
    g_gdec_base = ifelse(any(gas_dec_bin2 == 1), min(year[gas_dec_bin2 == 1]), 10000),
    g_gdec_str  = ifelse(any(gas_dec_strict_bin2 == 1), min(year[gas_dec_strict_bin2 == 1]), 10000),
    .groups = "drop"
  ) %>%
  right_join(df50 %>% filter(year >= 1998, year <= 2024), by = "abb")

for (ms in list(
  list(name = "SunAb_CA_Car_Full50",     g = "g_ca_car",    d = df_m_es %>% filter(year >= 2002, g_ca_car > 2002), ys = c("ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_total_pc")),
  list(name = "SunAb_GasDec_Base_Full50",g = "g_gdec_base", d = df_m_es %>% filter(g_gdec_base > 1998),            ys = c("ln_res_gas_pc", "ln_co2_res_pc", "ln_co2_bldg_pc", "ln_co2_total_pc")),
  list(name = "SunAb_GasDec_Str_Full50", g = "g_gdec_str",  d = df_m_es %>% filter(g_gdec_str > 1998),             ys = c("ln_res_gas_pc", "ln_co2_res_pc", "ln_co2_bldg_pc", "ln_co2_total_pc"))
)) {
  for (y in ms$ys) {
    d2 <- ms$d %>% filter(!is.na(.data[[y]]))
    m <- feols(as.formula(paste0(y, " ~ sunab(", ms$g, ", year, ref.p = -1) | abb + year")), data = d2, cluster = ~abb)
    s <- summary(m, agg = "att")$coeftable
    pt <- exact_sunab_pretest(m, d2, ms$g, -5, -2)
    mand_rows[[length(mand_rows)+1]] <- tibble(sample="Full50", spec=ms$name, outcome=y,
                                               beta=s[1,1], se=s[1,2], pval=s[1,4], n=nobs(m), pre_p=pt$pre_p)
  }
}

mand_df <- bind_rows(mand_rows)
write_csv(mand_df, file.path(out_dir, "kill_t4_arm3b_diffuse_mandates.csv"))

cat("\n--- DIFFUSE MANDATES SUMMARY (CA CAR STDS, GAS DECOUPLING + JUDGMENT CALLS, EERS, ELEC DEC) ---\n")
print(
  mand_df %>%
    filter(outcome %in% c("ln_motorgas_pc", "ln_co2_trans_pc", "ln_res_gas_pc", "ln_co2_bldg_pc", "ln_sales_pc", "ln_co2_total_pc")) %>%
    mutate(cell = fmt_b(beta, se, pval)) %>%
    select(spec, outcome, sample, cell) %>%
    pivot_wider(names_from = sample, values_from = cell),
  n = 45, width = 180
)

cat("\nNote on CA Car judgment calls (VA 2025-26, NV 2026): SEDS CO2 & motor gas series end in 2024,\n")
cat("so VA 2025-26 and NV 2026 codings have 0 overlap with 1998-2024 outcome panel (0 rows changed in CO2/motorgas regressions).\n")

cat("\nDONE kill_t4_04_arm3b_gastax_and_mandates.R\n")
