#!/usr/bin/env Rscript
# kill_t4_02_arm2_baseline_paradox.R
# Hostile Reviewer 2 Kill-Test for Theory 4, Arm 2:
#   "The Baseline-Selection / Inverse-Weight Paradox ('Policy Lives Where Carbon Isn't')"
#   1) Baseline Year-2000 correlations across Discovery 35, Holdout 15, Full 50, Full 51
#   2) Exact Total CO2 Kaya Decomposition + Sectoral CO2 with 200-draw IRT Posterior Propagation (Rubin's Rules!)
#   3) Log vs Exact Additive Metric Tons/pc vs Emissions-Weighted vs Pop-Weighted regressions
#   4) Check SEDS TETCB vs ELISB accounting artifact on Holdout 15 & Full 50

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(data.table)
})

wd <- getwd()
out_dir <- file.path(wd, "awh_theory/outputs")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cat("=== ARM 2 KILL-TEST: BASELINE-SELECTION / INVERSE-WEIGHT PARADOX + 200-DRAW IRT POSTERIOR ===\n")
cat("Working dir:", wd, "\n\n")

panel <- readRDS(file.path(wd, "awh_theory/data/theory_panel_1998_2026.rds"))
post200 <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/bw_audit/data_clean/irt_outputs/irt_audited_1998_2026_posterior200.rds")

df_all <- panel %>%
  arrange(abb, year) %>%
  mutate(
    co2_elec_seds_pc  = ifelse(co2seds_TEEIE > 0, co2seds_TEEIE * 1e6 / pop, NA_real_),
    co2_total_seds_pc = ifelse(co2seds_TETCE > 0, co2seds_TETCE * 1e6 / pop, NA_real_),
    ln_co2_elec_seds_pc = ifelse(co2_elec_seds_pc > 0, log(co2_elec_seds_pc), NA_real_),
    w_elec_seds       = co2seds_TEEIE / co2seds_TETCE,
    tetcb_minus_elisb = TETCB - ELISB,
    ln_co2_per_btu_ex_elisb = ifelse(tetcb_minus_elisb > 0 & co2seds_TETCE > 0, log(co2seds_TETCE * 1e6 / tetcb_minus_elisb), NA_real_),
    ln_energy_per_gdp_ex_elisb = ifelse(tetcb_minus_elisb > 0 & gdp_real2017_musd > 0, log(tetcb_minus_elisb / gdp_real2017_musd), NA_real_),
    p_rps_lbnl_10pp   = lbnl_rps_effective_target_pct / 10,
    p_cap             = environment_ghg_cap_audited,
    p_gastax_10c      = z_gasoline_tax_real_cpi * 10,
    ln_gastax_nom     = ifelse(z_gasoline_tax_nominal > 0, log(z_gasoline_tax_nominal), NA_real_)
  ) %>%
  group_by(abb) %>%
  mutate(
    across(c(irt_audited_2026, p_rps_lbnl_10pp, p_cap, p_gastax_10c, ln_gastax_nom),
           ~dplyr::lag(.x, 1), .names = "{.col}_l1")
  ) %>%
  ungroup()

# ==============================================================================
# PART 1: BASELINE-SELECTION CORRELATIONS (YEAR-2000 CARBON STRUCTURE vs POLICY ADOPTION)
# ==============================================================================
cat("=== PART 1: BASELINE-SELECTION CORRELATIONS ACROSS DISCOVERY 35, HOLDOUT 15, FULL 50, FULL 51 ===\n")
st_base <- df_all %>%
  filter(year == 2000) %>%
  select(abb, split,
         co2_elec_pc_2000 = co2_elec_seds_pc,
         co2_tot_pc_2000  = co2_total_seds_pc,
         coal_pct_2000    = coalgen_pct,
         w_elec_2000      = w_elec_seds,
         ci_2000          = co2_elec_intensity_mt_per_mwh,
         irt_2000_val     = irt_audited_2026,
         lbnl_rps_2000    = lbnl_rps_effective_target_pct,
         gt_nom_2000      = z_gasoline_tax_nominal,
         gt_real_2000     = z_gasoline_tax_real_cpi,
         tot_co2_mmt_2000 = co2seds_TETCE,
         elec_co2_mmt_2000 = co2seds_TEEIE) %>%
  left_join(
    df_all %>% filter(year == 2024) %>%
      select(abb, irt_2024 = irt_audited_2026, lbnl_rps_2024 = lbnl_rps_effective_target_pct,
             gt_nom_2024 = z_gasoline_tax_nominal, gt_real_2024 = z_gasoline_tax_real_cpi,
             co2_tot_pc_2024 = co2_total_seds_pc, co2_elec_pc_2024 = co2_elec_seds_pc),
    by = "abb"
  ) %>%
  left_join(
    df_all %>% group_by(abb) %>%
      summarise(ever_ghg_cap = as.integer(any(environment_ghg_cap_audited > 0, na.rm=TRUE)),
                ever_rggi    = as.integer(abb[1] %in% c("CT","DE","MA","MD","ME","NH","NJ","NY","RI","VA","VT")),
                irt_2026     = irt_audited_2026[year == 2026][1],
                .groups = "drop"),
    by = "abb"
  ) %>%
  mutate(
    d_irt_00_24   = irt_2024 - irt_2000_val,
    d_irt_00_26   = irt_2026 - irt_2000_val,
    d_lbnl_rps    = lbnl_rps_2024 - lbnl_rps_2000,
    d_gt_nom      = gt_nom_2024 - gt_nom_2000,
    d_gt_real     = gt_real_2024 - gt_real_2000
  )

write_csv(st_base, file.path(out_dir, "kill_t4_arm2_state_baseline_table.csv"))

base_vars <- c("co2_elec_pc_2000", "co2_tot_pc_2000", "coal_pct_2000", "w_elec_2000", "ci_2000")
pol_vars  <- c("d_irt_00_24", "d_irt_00_26", "irt_2024", "ever_ghg_cap", "lbnl_rps_2024", "d_lbnl_rps", "d_gt_nom", "d_gt_real")

corr_rows <- list()
for (sm in list(
  list(lbl = "Disc35",    d = st_base %>% filter(split == "discovery")),
  list(lbl = "Holdout15", d = st_base %>% filter(split == "holdout")),
  list(lbl = "Full50",    d = st_base %>% filter(split != "dc_special")),
  list(lbl = "Full51_DC", d = st_base)
)) {
  for (pv in pol_vars) {
    for (bv in base_vars) {
      ok <- !is.na(sm$d[[pv]]) & !is.na(sm$d[[bv]])
      if (sum(ok) < 5 || sd(sm$d[[pv]][ok]) == 0) next
      ct_p <- cor.test(sm$d[[pv]][ok], sm$d[[bv]][ok], method = "pearson")
      ct_s <- cor.test(sm$d[[pv]][ok], sm$d[[bv]][ok], method = "spearman", exact = FALSE)
      corr_rows[[length(corr_rows)+1]] <- tibble(
        sample = sm$lbl, n = sum(ok), policy = pv, baseline_2000 = bv,
        r_pearson = unname(ct_p$estimate), p_pearson = ct_p$p.value,
        rho_spearman = unname(ct_s$estimate), p_spearman = ct_s$p.value
      )
    }
  }
}
corr_df <- bind_rows(corr_rows)
write_csv(corr_df, file.path(out_dir, "kill_t4_arm2_baseline_correlations.csv"))

for (bv in c("co2_elec_pc_2000", "coal_pct_2000", "w_elec_2000", "co2_tot_pc_2000")) {
  cat(sprintf("\n--- Correlations with Year-2000 %s ---\n", bv))
  print(
    corr_df %>%
      filter(baseline_2000 == bv) %>%
      mutate(cell = sprintf("%+.3f (p=%.3f)", r_pearson, p_pearson)) %>%
      select(policy, sample, cell) %>%
      pivot_wider(names_from = sample, values_from = cell),
    n = 10, width = 160
  )
}

# Aggregate share of US Year-2000 & Year-2024 CO2 residing in Cap states & Top-Quartile IRT states!
cat("\n--- INVERSE-WEIGHT EMISSIONS SHARE ACCOUNTING (FULL 50) ---\n")
sb50 <- st_base %>% filter(split != "dc_special")
q75_irt <- quantile(sb50$irt_2024, 0.75)
q25_irt <- quantile(sb50$irt_2024, 0.25)
inv_tbl <- tibble(
  group = c("Ever_GHG_Cap_14", "RGGI_11", "TopQuartile_IRT24", "BottomQuartile_IRT24", "Holdout15_RGGI_4"),
  n_states = c(sum(sb50$ever_ghg_cap==1), sum(sb50$ever_rggi==1), sum(sb50$irt_2024>=q75_irt),
               sum(sb50$irt_2024<=q25_irt), sum(sb50$split=="holdout" & sb50$ever_rggi==1)),
  sh_us_elec_co2_2000_pct = c(
    100*sum(sb50$elec_co2_mmt_2000[sb50$ever_ghg_cap==1])/sum(sb50$elec_co2_mmt_2000),
    100*sum(sb50$elec_co2_mmt_2000[sb50$ever_rggi==1])/sum(sb50$elec_co2_mmt_2000),
    100*sum(sb50$elec_co2_mmt_2000[sb50$irt_2024>=q75_irt])/sum(sb50$elec_co2_mmt_2000),
    100*sum(sb50$elec_co2_mmt_2000[sb50$irt_2024<=q25_irt])/sum(sb50$elec_co2_mmt_2000),
    100*sum(sb50$elec_co2_mmt_2000[sb50$split=="holdout" & sb50$ever_rggi==1])/sum(sb50$elec_co2_mmt_2000)
  ),
  sh_us_tot_co2_2000_pct = c(
    100*sum(sb50$tot_co2_mmt_2000[sb50$ever_ghg_cap==1])/sum(sb50$tot_co2_mmt_2000),
    100*sum(sb50$tot_co2_mmt_2000[sb50$ever_rggi==1])/sum(sb50$tot_co2_mmt_2000),
    100*sum(sb50$tot_co2_mmt_2000[sb50$irt_2024>=q75_irt])/sum(sb50$tot_co2_mmt_2000),
    100*sum(sb50$tot_co2_mmt_2000[sb50$irt_2024<=q25_irt])/sum(sb50$tot_co2_mmt_2000),
    100*sum(sb50$tot_co2_mmt_2000[sb50$split=="holdout" & sb50$ever_rggi==1])/sum(sb50$tot_co2_mmt_2000)
  ),
  mean_w_elec_2000 = c(
    mean(sb50$w_elec_2000[sb50$ever_ghg_cap==1]),
    mean(sb50$w_elec_2000[sb50$ever_rggi==1]),
    mean(sb50$w_elec_2000[sb50$irt_2024>=q75_irt]),
    mean(sb50$w_elec_2000[sb50$irt_2024<=q25_irt]),
    mean(sb50$w_elec_2000[sb50$split=="holdout" & sb50$ever_rggi==1])
  ),
  mean_coal_pct_2000 = c(
    mean(sb50$coal_pct_2000[sb50$ever_ghg_cap==1]),
    mean(sb50$coal_pct_2000[sb50$ever_rggi==1]),
    mean(sb50$coal_pct_2000[sb50$irt_2024>=q75_irt]),
    mean(sb50$coal_pct_2000[sb50$irt_2024<=q25_irt]),
    mean(sb50$coal_pct_2000[sb50$split=="holdout" & sb50$ever_rggi==1])
  )
)
write_csv(inv_tbl, file.path(out_dir, "kill_t4_arm2_inverse_weight_shares.csv"))
print(inv_tbl %>% mutate(across(where(is.numeric) & !matches("n_states"), ~round(.x, 2))), width = 180)

# ==============================================================================
# PART 2: EXACT TOTAL CO2 KAYA DECOMPOSITION WITH 200-DRAW IRT POSTERIOR (RUBIN'S RULES!)
# ==============================================================================
cat("\n=== PART 2: 200-DRAW IRT POSTERIOR PROPAGATION (RUBIN'S RULES) ON EXACT TOTAL CO2 KAYA ===\n")
# Verify exact join structure of posterior200
stopifnot(all(c("year", "abb", "value", ".draw") %in% names(post200)))
n_draws <- length(unique(post200$.draw))
cat(sprintf("Posterior draws: M = %d | Rows = %d | States = %d\n",
            n_draws, nrow(post200), length(unique(post200$abb))))

# Lag IRT value by 1 year within (abb, .draw) using data.table for speed!
dt_post <- as.data.table(post200)
setorder(dt_post, .draw, abb, year)
dt_post[, irt_l1 := shift(value, 1L, type = "lag"), by = .(.draw, abb)]

# Compute within-sample 1-SD per draw (and raw IRT units too!)
outcomes_kaya <- c("ln_co2_total_pc", "ln_realgdp_pc", "ln_energy_per_gdp", "ln_co2_per_btu",
                   "ln_co2_per_btu_ex_elisb", "ln_energy_per_gdp_ex_elisb",
                   "ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh",
                   "ln_co2_nonelec_pc", "ln_co2_trans_pc", "ln_co2_bldg_pc", "ln_co2_ind_pc",
                   "co2_total_seds_pc", "co2_elec_seds_pc", "co2_nonelec_pc")

dt_base <- as.data.table(df_all %>% filter(year >= 2000, year <= 2024) %>%
                           select(abb, year, split, pop, co2seds_TETCE, all_of(outcomes_kaya)))

# Rubin's Rules pooling function (with Barnard-Rubin small-sample df adjustment using G-1 complete-data df!)
rubin_pool <- function(betas, ses, df_com) {
  M <- length(betas)
  qbar <- mean(betas)
  W <- mean(ses^2)
  B <- var(betas)
  T_var <- W + (1 + 1/M) * B
  se_tot <- sqrt(T_var)
  fmi_share <- ((1 + 1/M) * B) / T_var
  # Barnard-Rubin adjusted df
  r_m <- ((1 + 1/M) * B) / W
  df_old <- if (B == 0) Inf else (M - 1) * (1 + 1 / r_m)^2
  lam <- ((1 + 1/M) * B) / T_var
  df_obs <- ((df_com + 1) / (df_com + 3)) * df_com * (1 - lam)
  df_adj <- if (is.infinite(df_old)) df_com else (df_old * df_obs) / (df_old + df_obs)
  tstat <- qbar / se_tot
  pval <- 2 * pt(-abs(tstat), df = df_adj)
  tibble(beta_rubin = qbar, se_rubin = se_tot, se_within = sqrt(W), se_between = sqrt(B),
         fmi_var_share = fmi_share, df_br = df_adj, tstat = tstat, pval = pval)
}

sample_filters <- list(
  Disc35      = function(dt) dt[split == "discovery"],
  Holdout15   = function(dt) dt[split == "holdout"],
  Full49_noVT = function(dt) dt[split != "dc_special" & abb != "VT"],
  Full50      = function(dt) dt[split != "dc_special"]
)

rubin_rows <- list()
for (sname in names(sample_filters)) {
  d_sm <- sample_filters[[sname]](dt_base)
  G_sm <- length(unique(d_sm$abb))
  st_keep <- unique(d_sm$abb)
  dp_sm <- dt_post[abb %in% st_keep & year >= 2000 & year <= 2024]

  # Standardize irt_l1 within each draw on that sample (so beta is per 1-SD of IRT!)
  dp_sm[, irt_sd_l1 := irt_l1 / sd(irt_l1, na.rm = TRUE), by = .draw]

  # Pre-split draws into list of 200 matrices or merge inside loop — actually FWL demean y once!
  # WAIT: for exact cluster-robust SE across 200 draws, fixest::feols with warm-start / loop over 200 draws
  # on 1200 rows takes ~0.002s per model -> 200 * 17 = 3400 models = ~6 seconds total!
  # Even faster: run fixest multi-LHS (c(y1, y2, ...) ~ irt_sd_l1 | abb + year) per draw!!
  # Wait: handle NAs carefully (some outcomes have NAs in specific years? Let's check!).
  lhs_str <- paste0("c(", paste(outcomes_kaya, collapse = ", "), ")")
  fml_sd  <- as.formula(paste0(lhs_str, " ~ irt_sd_l1 | abb + year"))
  fml_raw <- as.formula(paste0(lhs_str, " ~ irt_l1 | abb + year"))

  # Run across all 200 draws
  b_mat_sd <- matrix(NA_real_, nrow = n_draws, ncol = length(outcomes_kaya), dimnames = list(NULL, outcomes_kaya))
  s_mat_sd <- matrix(NA_real_, nrow = n_draws, ncol = length(outcomes_kaya), dimnames = list(NULL, outcomes_kaya))
  b_mat_raw <- matrix(NA_real_, nrow = n_draws, ncol = length(outcomes_kaya), dimnames = list(NULL, outcomes_kaya))
  s_mat_raw <- matrix(NA_real_, nrow = n_draws, ncol = length(outcomes_kaya), dimnames = list(NULL, outcomes_kaya))

  # Split dp_sm by .draw
  dp_list <- split(dp_sm[, .(abb, year, irt_l1, irt_sd_l1)], dp_sm$.draw)
  for (m_i in seq_len(n_draws)) {
    dm <- merge(d_sm, dp_list[[m_i]], by = c("abb", "year"))
    mods_sd  <- feols(fml_sd,  data = dm, cluster = ~abb)
    mods_raw <- feols(fml_raw, data = dm, cluster = ~abb)
    for (k in seq_along(outcomes_kaya)) {
      ct1 <- coeftable(mods_sd[[k]])
      ct2 <- coeftable(mods_raw[[k]])
      b_mat_sd[m_i, k]  <- ct1[1, 1]; s_mat_sd[m_i, k]  <- ct1[1, 2]
      b_mat_raw[m_i, k] <- ct2[1, 1]; s_mat_raw[m_i, k] <- ct2[1, 2]
    }
  }

  # Also run point-estimate IRT (mean posterior in panel) for exact comparison!
  d_pt <- df_all %>% filter(year >= 2000, year <= 2024, abb %in% st_keep) %>%
    mutate(irt_pt_sd_l1 = irt_audited_2026_l1 / sd(irt_audited_2026_l1, na.rm = TRUE))

  for (k in seq_along(outcomes_kaya)) {
    yk <- outcomes_kaya[k]
    m_pt <- feols(as.formula(paste0(yk, " ~ irt_pt_sd_l1 | abb + year")), data = d_pt, cluster = ~abb)
    ct_pt <- coeftable(m_pt)
    rp_sd  <- rubin_pool(b_mat_sd[, k],  s_mat_sd[, k],  df_com = G_sm - 1)
    rp_raw <- rubin_pool(b_mat_raw[, k], s_mat_raw[, k], df_com = G_sm - 1)
    rubin_rows[[length(rubin_rows)+1]] <- tibble(
      sample = sname, outcome = yk, scale = "1SD_IRT",
      beta_point = ct_pt[1,1], se_point = ct_pt[1,2], p_point = ct_pt[1,4]
    ) %>% bind_cols(rp_sd)
    rubin_rows[[length(rubin_rows)+1]] <- tibble(
      sample = sname, outcome = yk, scale = "Raw_IRT",
      beta_point = NA_real_, se_point = NA_real_, p_point = NA_real_
    ) %>% bind_cols(rp_raw)
  }
  cat(sprintf("  Completed 200-draw Rubin's Rules for %s (G=%d)\n", sname, G_sm))
}
rubin_df <- bind_rows(rubin_rows)
write_csv(rubin_df, file.path(out_dir, "kill_t4_arm2_irt_posterior200_rubin.csv"))

fmt_b <- function(b, se, p) sprintf("%+.3f (%.3f)%s", b, se, ifelse(p<0.01,"***",ifelse(p<0.05,"**",ifelse(p<0.1,"*",""))))

cat("\n--- 200-DRAW IRT POSTERIOR (RUBIN'S RULES, 1-SD IRT t-1) ACROSS SAMPLES ---\n")
print(
  rubin_df %>%
    filter(scale == "1SD_IRT",
           outcome %in% c("ln_co2_total_pc", "ln_realgdp_pc", "ln_energy_per_gdp", "ln_co2_per_btu",
                          "ln_co2_per_btu_ex_elisb", "ln_co2_elec_pc", "ln_gen_to_sales", "ln_co2_per_mwh",
                          "ln_co2_nonelec_pc", "ln_co2_trans_pc", "co2_total_seds_pc", "co2_elec_seds_pc")) %>%
    mutate(cell = sprintf("%+.3f (%.3f)%s [FMI=%.0f%%]", beta_rubin, se_rubin,
                          ifelse(pval<0.01,"***",ifelse(pval<0.05,"**",ifelse(pval<0.1,"*",""))), 100*fmi_var_share)) %>%
    select(outcome, sample, cell) %>%
    pivot_wider(names_from = sample, values_from = cell),
  n = 15, width = 220
)

# ==============================================================================
# PART 3: TOTAL CO2 KAYA & EXACT TONS/PC FOR CAP, RPS, GAS TAX + WEIGHTED REGRESSIONS
# ==============================================================================
cat("\n=== PART 3: TOTAL CO2 KAYA & LINEAR TONS/PC (CAP, RPS, GAS TAX) + WEIGHTED CHECKS ===\n")
pol_k_rows <- list()
for (sm in list(
  list(lbl = "Disc35",      d = df_all %>% filter(split == "discovery", year >= 2000, year <= 2024)),
  list(lbl = "Holdout15",   d = df_all %>% filter(split == "holdout", year >= 2000, year <= 2024)),
  list(lbl = "Full49_noVT", d = df_all %>% filter(split != "dc_special", abb != "VT", year >= 2000, year <= 2024)),
  list(lbl = "Full50",      d = df_all %>% filter(split != "dc_special", year >= 2000, year <= 2024))
)) {
  ds <- sm$d %>%
    left_join(st_base %>% select(abb, tot_co2_mmt_2000, elec_co2_mmt_2000), by = "abb") %>%
    mutate(irt_sd_l1 = irt_audited_2026_l1 / sd(irt_audited_2026_l1, na.rm = TRUE))

  for (pcol in c("irt_sd_l1", "p_cap_l1", "p_rps_lbnl_10pp_l1", "ln_gastax_nom_l1", "p_gastax_10c_l1")) {
    for (y in c("ln_co2_total_pc", "ln_realgdp_pc", "ln_energy_per_gdp", "ln_co2_per_btu",
                "ln_co2_per_btu_ex_elisb", "ln_co2_elec_seds_pc", "ln_co2_nonelec_pc",
                "co2_total_seds_pc", "co2_elec_seds_pc", "co2_trans_pc", "co2_res_pc", "co2_com_pc", "co2_ind_pc")) {
      d2 <- ds %>% filter(!is.na(.data[[y]]), !is.na(.data[[pcol]]))
      m_unw <- feols(as.formula(paste0(y, " ~ ", pcol, " | abb + year")), data = d2, cluster = ~abb)
      ct <- coeftable(m_unw)
      pol_k_rows[[length(pol_k_rows)+1]] <- tibble(sample = sm$lbl, weight = "Unweighted", policy = pcol, outcome = y,
                                                   beta = ct[1,1], se = ct[1,2], pval = ct[1,4], n = nobs(m_unw))
      if (sm$lbl == "Full50" && y %in% c("ln_co2_total_pc", "ln_co2_elec_seds_pc", "co2_total_seds_pc", "co2_elec_seds_pc")) {
        m_pop <- feols(as.formula(paste0(y, " ~ ", pcol, " | abb + year")), data = d2, weights = ~pop, cluster = ~abb)
        m_em  <- feols(as.formula(paste0(y, " ~ ", pcol, " | abb + year")), data = d2, weights = ~tot_co2_mmt_2000, cluster = ~abb)
        ct_p <- coeftable(m_pop); ct_e <- coeftable(m_em)
        pol_k_rows[[length(pol_k_rows)+1]] <- tibble(sample = sm$lbl, weight = "Pop_Weighted", policy = pcol, outcome = y,
                                                     beta = ct_p[1,1], se = ct_p[1,2], pval = ct_p[1,4], n = nobs(m_pop))
        pol_k_rows[[length(pol_k_rows)+1]] <- tibble(sample = sm$lbl, weight = "CO2_2000_Weighted", policy = pcol, outcome = y,
                                                     beta = ct_e[1,1], se = ct_e[1,2], pval = ct_e[1,4], n = nobs(m_em))
      }
    }
  }
}
pol_k_df <- bind_rows(pol_k_rows)
write_csv(pol_k_df, file.path(out_dir, "kill_t4_arm2_total_kaya_and_tons.csv"))

cat("\n--- TOTAL CO2 KAYA DECOMPOSITION (FULL 50, UNWEIGHTED) ---\n")
print(
  pol_k_df %>%
    filter(sample == "Full50", weight == "Unweighted",
           outcome %in% c("ln_co2_total_pc", "ln_realgdp_pc", "ln_energy_per_gdp", "ln_co2_per_btu", "ln_co2_per_btu_ex_elisb")) %>%
    mutate(cell = fmt_b(beta, se, pval)) %>%
    select(policy, outcome, cell) %>%
    pivot_wider(names_from = outcome, values_from = cell),
  n = 10, width = 200
)

cat("\n--- EXACT LINEAR METRIC TONS CO2/PC 5-SECTOR DECOMPOSITION (FULL 50) ---\n")
print(
  pol_k_df %>%
    filter(sample == "Full50", weight == "Unweighted",
           outcome %in% c("co2_total_seds_pc", "co2_elec_seds_pc", "co2_trans_pc", "co2_res_pc", "co2_com_pc", "co2_ind_pc")) %>%
    mutate(cell = fmt_b(beta, se, pval)) %>%
    select(policy, outcome, cell) %>%
    pivot_wider(names_from = outcome, values_from = cell),
  n = 10, width = 200
)

cat("\n--- UNWEIGHTED vs POP-WEIGHTED vs CO2-2000-WEIGHTED (FULL 50) ---\n")
print(
  pol_k_df %>%
    filter(sample == "Full50", outcome %in% c("ln_co2_total_pc", "ln_co2_elec_seds_pc", "co2_total_seds_pc", "co2_elec_seds_pc")) %>%
    mutate(cell = fmt_b(beta, se, pval)) %>%
    select(policy, outcome, weight, cell) %>%
    pivot_wider(names_from = weight, values_from = cell),
  n = 25, width = 180
)

cat("\nDONE kill_t4_02_arm2_baseline_paradox.R\n")
