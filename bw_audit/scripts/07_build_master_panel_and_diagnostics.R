#!/usr/bin/env Rscript
# Step 7: Build Master Audited & Extended Panel (1998-2026) + Econometric Diagnostics
# Outputs:
#   - bw_audit/data_clean/bw_audited_extended_1998_2026.rds
#   - bw_audit/data_clean/bw_audited_extended_1998_2026.csv
#   - bw_audit/logs/fe_diagnostics_comparison.csv
#   - bw_audit/logs/fe_diagnostics_summary.txt

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit"
rep_dir  <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication"
dc_dir   <- file.path(base_dir, "data_clean")
irt_dir  <- file.path(dc_dir, "irt_outputs")
log_dir  <- file.path(base_dir, "logs")

lag_by_year <- function(x, n = 1L, yr) {
  idx <- match(yr - n, yr, incomparable = NA)
  out <- x[idx]
  attributes(out) <- attributes(x)
  out
}

# 1. Load Outcomes (1998-2026), Audited Policies (1998-2026), and Policy Indices (1998-2026)
outcomes <- read_csv(file.path(dc_dir, "outcomes_extended_1998_2026.csv"), show_col_types = FALSE)
policies <- read_csv(file.path(dc_dir, "policies_audited_extended_1998_2026.csv"), show_col_types = FALSE) %>%
  select(-state_name)
indices  <- read_csv(file.path(irt_dir, "all_policy_indices_1998_2026.csv"), show_col_types = FALSE)

# 2. Merge cleanly onto 51 x 29 = 1,479 state-year scaffold
master <- outcomes %>%
  left_join(policies, by = c("abb", "year")) %>%
  left_join(indices,  by = c("abb", "year")) %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    # Lagged policy indices (1-year lag, matching B&W)
    irt_audited_2026_lag1       = lag_by_year(irt_audited_2026, 1L, year),
    irt_audited_2020_lag1       = lag_by_year(irt_audited_2020, 1L, year),
    irt_bw_repro_2020_lag1      = lag_by_year(irt_bw_repro_2020, 1L, year),
    irt_bw_published_lag1       = lag_by_year(irt_bw_published, 1L, year),
    policy_zscore_all_lag1      = lag_by_year(policy_zscore_all, 1L, year),
    policy_zscore_binding_lag1  = lag_by_year(policy_zscore_binding, 1L, year),
    policy_count_binding_lag1   = lag_by_year(policy_count_binding, 1L, year),
    policy_count_elec_binding_lag1 = lag_by_year(policy_count_elec_binding, 1L, year),
    policy_count_22_lag1        = lag_by_year(policy_count_22_complete, 1L, year),
    # Lagged individual core binding policies
    x_rps_binding_audited_lag1  = lag_by_year(x_rps_binding_audited, 1L, year),
    environment_ghg_cap_audited_lag1 = lag_by_year(environment_ghg_cap_audited, 1L, year),
    x_eers_lag1                 = lag_by_year(x_eers, 1L, year),
    w4_rps_audited_lag1         = lag_by_year(w4_rps_audited, 1L, year),
    gas_preemption_audited_lag1 = lag_by_year(gas_preemption_audited, 1L, year),
    z_gasoline_tax_real_cpi_lag1 = lag_by_year(z_gasoline_tax_real_cpi, 1L, year)
  ) %>%
  ungroup()

stopifnot(nrow(master) == 1479L)
stopifnot(sum(duplicated(master[, c("abb", "year")])) == 0L)

# Save final master panel (.rds and .csv)
saveRDS(master, file.path(dc_dir, "bw_audited_extended_1998_2026.rds"))
write_csv(master, file.path(dc_dir, "bw_audited_extended_1998_2026.csv"))
cat(sprintf("Saved master panel: %d rows x %d cols (.rds and .csv)\n", nrow(master), ncol(master)))

# -------------------------------------------------------------------------
# 3. DIAGNOSTIC FE COMPARISON:
#    Compare (A) B&W Original 2000-2020 (51 states),
#            (B) Audited 2000-2020 (51 states & 50 states excl DC),
#            (C) Audited & Extended 2000-2025/2024 (51 states & 50 states excl DC)
#    Across BOTH State + Region x Year FE AND strict State + Year FE,
#    AND across Policy Measures:
#      1. IRT index (point estimate, unadjusted)
#      2. IRT index with FIXED .draw MOC (200 posterior draws, Rubin's rules)
#      3. Equal-weight Binding Mandate z-score (zero IRT attenuation!)
#      4. Core Electricity Binding Count (0-6)
#      5. Binding RPS target % (continuous, 10pp scale)
#      6. Binding GHG Cap (binary 0/1)
#    AND on clean outcomes (log per-capita CO2, real & nominal GDP/wages/prices,
#    level percentage-point wind/solar/coal/gas/renew shares — NO log(x+1e-9)!)
# -------------------------------------------------------------------------
load(file.path(rep_dir, "cleaned_data_for_analysis.Rda"))
bw_a <- analysis2 %>%
  filter(year >= 2000, year <= 2020) %>%
  mutate(
    ln_co2_elec_pc   = log(co2percapita_current),
    ln_co2_total_pc  = log(co2totaleiapercapita_current),
    ln_elec_price    = log(electricityprice_current),
    ln_gdp_pc        = log(gdppercapita_current),
    ln_wages_pw      = log(wagesperworker_current),
    ln_jobs_pc       = log(jobspercapita_current),
    ln_elec_retail   = log(electricity.retailsales.enduse_current),
    ln_tot_cons      = log(totalcons_current)
  )

aud_df <- master %>%
  mutate(
    ln_co2_elec_pc       = log(co2_elec_percapita_mt),
    ln_co2_total_pc      = log(co2totaleia_percapita_mt),
    ln_elec_price_nom    = log(electricityprice_nominal),
    ln_elec_price_real   = log(electricityprice_real2024),
    ln_gdp_nom_pc        = log(gdp_nominal_percapita_usd),
    ln_gdp_real_pc       = log(gdp_real2017_percapita_usd),
    ln_wages_nom_pw      = log(wages_per_totaljob_nominal_kusd),
    ln_wages_real_pw     = log(wages_per_totaljob_real2024_kusd),
    ln_jobs_pc           = log(jobs_percapita),
    ln_elec_sales_pc     = log(elec_sales_percapita_mwh),
    ln_elec_retail_btu   = log(ESTXB),
    ln_tot_cons_btu      = log(TETCB),
    rps_10pp_lag1        = x_rps_binding_audited_lag1 / 10
  )

run_fe <- function(df, lhs, rhs_expr, fe_spec, sample_label, policy_label) {
  fml <- as.formula(paste0(lhs, " ~ ", rhs_expr, " | ", fe_spec))
  vc  <- if (grepl("region_year", fe_spec)) ~abb + region_year else ~abb + year
  m   <- feols(fml, vcov = vc, data = df)
  ct  <- coeftable(m)
  tibble(
    sample = sample_label,
    fe = fe_spec,
    policy = policy_label,
    dv = lhs,
    nobs = m$nobs,
    est = ct[1, 1],
    se = ct[1, 2],
    t_stat = ct[1, 3],
    p_val = ct[1, 4]
  )
}

# Fixed .draw MOC function (using exact Rubin's Rules over all 200 posterior draws!)
run_moc_rubin <- function(df, post_rds_path, lhs, fe_spec, sample_label, policy_label) {
  post <- readRDS(post_rds_path) %>%
    arrange(.draw, abb, year) %>%
    group_by(.draw, abb) %>%
    mutate(pol_lag1 = lag_by_year(value, 1L, year)) %>%
    ungroup()
  draws <- sort(unique(post$.draw))
  ests <- numeric(length(draws))
  ses  <- numeric(length(draws))
  nobs_v <- integer(length(draws))
  fml <- as.formula(paste0(lhs, " ~ scale(pol_lag1) | ", fe_spec))
  vc  <- if (grepl("region_year", fe_spec)) ~abb + region_year else ~abb + year
  for (k in seq_along(draws)) {
    sub_p <- post %>% filter(.draw == draws[k]) %>% select(abb, year, pol_lag1)
    d_k <- df %>% inner_join(sub_p, by = c("abb", "year"))
    m <- feols(fml, vcov = vc, data = d_k)
    ct <- coeftable(m)
    ests[k] <- ct[1, 1]; ses[k] <- ct[1, 2]; nobs_v[k] <- m$nobs
  }
  est_m <- mean(ests)
  se_rubin <- sqrt(mean(ses^2) + (1 + 1/length(draws)) * var(ests))
  t_val <- est_m / se_rubin
  tibble(
    sample = sample_label,
    fe = fe_spec,
    policy = policy_label,
    dv = lhs,
    nobs = median(nobs_v),
    est = est_m,
    se = se_rubin,
    t_stat = t_val,
    p_val = 2 * pnorm(-abs(t_val))
  )
}

res_list <- list()

# Core DVs for side-by-side comparison
core_dvs_bw <- c("ln_co2_elec_pc", "ln_co2_total_pc", "ln_elec_retail", "ln_tot_cons",
                 "ln_elec_price", "ln_gdp_pc", "ln_wages_pw", "ln_jobs_pc")
core_dvs_aud <- c("ln_co2_elec_pc", "ln_co2_total_pc", "ln_elec_retail_btu", "ln_tot_cons_btu",
                  "ln_elec_price_nom", "ln_elec_price_real", "ln_gdp_nom_pc", "ln_gdp_real_pc",
                  "ln_wages_nom_pw", "ln_wages_real_pw", "ln_jobs_pc",
                  "coalgen_pct", "gasgen_pct", "windgen_pct", "solargen_pct", "nonhydro_renewgen_pct", "renewgen_pct")

# (A) B&W Original 2000-2020 (51 states)
for (fe in c("abb + region_year", "abb + year")) {
  for (dv in core_dvs_bw) {
    res_list[[length(res_list)+1]] <- run_fe(bw_a, dv, "scale(climate_lag1)", fe, "BW_orig_2000_2020_51", "IRT_BW_pub_unadj")
  }
}

# (B) Audited 2000-2020 (51 states & 50 states excl DC)
aud_20_51 <- aud_df %>% filter(year >= 2000, year <= 2020)
aud_20_50 <- aud_20_51 %>% filter(abb != "DC")

for (fe in c("abb + region_year", "abb + year")) {
  for (dv in core_dvs_aud) {
    res_list[[length(res_list)+1]] <- run_fe(aud_20_51, dv, "scale(irt_audited_2020_lag1)", fe, "Audited_2000_2020_51", "IRT_aud20_unadj")
    res_list[[length(res_list)+1]] <- run_fe(aud_20_50, dv, "scale(irt_audited_2020_lag1)", fe, "Audited_2000_2020_50", "IRT_aud20_unadj")
    res_list[[length(res_list)+1]] <- run_fe(aud_20_50, dv, "scale(policy_zscore_binding_lag1)", fe, "Audited_2000_2020_50", "Binding_Zscore")
  }
}

# (C) Audited & Extended 2000-2025 (and 2000-2024 for SEDS/total CO2)
aud_25_51 <- aud_df %>% filter(year >= 2000, year <= 2025)
aud_25_50 <- aud_25_51 %>% filter(abb != "DC")

for (fe in c("abb + region_year", "abb + year")) {
  for (dv in core_dvs_aud) {
    res_list[[length(res_list)+1]] <- run_fe(aud_25_51, dv, "scale(irt_audited_2026_lag1)", fe, "Extended_2000_2025_51", "IRT_aud26_unadj")
    res_list[[length(res_list)+1]] <- run_fe(aud_25_50, dv, "scale(irt_audited_2026_lag1)", fe, "Extended_2000_2025_50", "IRT_aud26_unadj")
    res_list[[length(res_list)+1]] <- run_fe(aud_25_50, dv, "scale(policy_zscore_binding_lag1)", fe, "Extended_2000_2025_50", "Binding_Zscore")
    res_list[[length(res_list)+1]] <- run_fe(aud_25_50, dv, "rps_10pp_lag1", fe, "Extended_2000_2025_50", "Binding_RPS_10pp")
    res_list[[length(res_list)+1]] <- run_fe(aud_25_50, dv, "environment_ghg_cap_audited_lag1", fe, "Extended_2000_2025_50", "Binding_GHG_Cap")
  }
}

# (D) Exact Rubin-MOC over 200 posterior draws (fixed .draw join!) for headline emissions & econ DVs
moc_dvs <- c("ln_co2_elec_pc", "ln_co2_total_pc", "ln_elec_price_real", "ln_gdp_real_pc",
             "ln_wages_real_pw", "ln_jobs_pc", "coalgen_pct", "windgen_pct", "solargen_pct", "nonhydro_renewgen_pct")
for (fe in c("abb + region_year", "abb + year")) {
  for (dv in moc_dvs) {
    res_list[[length(res_list)+1]] <- run_moc_rubin(aud_20_51, file.path(irt_dir, "irt_audited_1998_2020_posterior200.rds"),
                                                    dv, fe, "Audited_2000_2020_51", "IRT_aud20_MOC_fixed")
    res_list[[length(res_list)+1]] <- run_moc_rubin(aud_25_51, file.path(irt_dir, "irt_audited_1998_2026_posterior200.rds"),
                                                    dv, fe, "Extended_2000_2025_51", "IRT_aud26_MOC_fixed")
    res_list[[length(res_list)+1]] <- run_moc_rubin(aud_25_50, file.path(irt_dir, "irt_audited_1998_2026_posterior200.rds"),
                                                    dv, fe, "Extended_2000_2025_50", "IRT_aud26_MOC_fixed")
  }
}

diag_tbl <- bind_rows(res_list)
write_csv(diag_tbl, file.path(log_dir, "fe_diagnostics_comparison.csv"))

# Print clean summary tables
cat("\n=== HEADLINE CO2 DIAGNOSTICS (State + Region x Year FE vs Strict State + Year FE) ===\n")
print(diag_tbl %>%
        filter(dv %in% c("ln_co2_elec_pc", "ln_co2_total_pc")) %>%
        mutate(est = round(est, 4), se = round(se, 4), t_stat = round(t_stat, 2), p_val = round(p_val, 4)) %>%
        arrange(dv, fe, sample, policy), n = 80, width = 160)

cat("\n=== GENERATION MIX (PERCENTAGE POINTS, NO log(x+1e-9)!) & REAL ECONOMIC OUTCOMES (Extended 2000-2025, 50 States) ===\n")
print(diag_tbl %>%
        filter(sample == "Extended_2000_2025_50",
               dv %in% c("coalgen_pct", "gasgen_pct", "windgen_pct", "solargen_pct", "nonhydro_renewgen_pct",
                         "ln_elec_price_real", "ln_gdp_real_pc", "ln_wages_real_pw", "ln_jobs_pc")) %>%
        mutate(est = round(est, 4), se = round(se, 4), t_stat = round(t_stat, 2), p_val = round(p_val, 4)) %>%
        arrange(fe, dv, policy), n = 100, width = 160)

cat("\nStep 7 completed successfully.\n")
