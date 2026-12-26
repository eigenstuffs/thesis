#!/usr/bin/env Rscript
# ==============================================================================
# Strict State + Year Fixed Effects Inference Battery on the Twice-Verified
# 1998-2026 Bergquist & Warshaw + LBNL June 2026 Panel (commit 7187e5a+)
#
# Spec discipline: STRICTLY `| abb + year`, clustered by `~abb`.
# NO state linear time slopes, NO region x year, NO state x year.
# Primary sample: 50 US states (DC sensitivity logged separately).
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})
setFixest_notes(FALSE)

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit"
out_dir  <- file.path(base_dir, "logs/strict_fe_2026")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

panel <- readRDS(file.path(base_dir, "data_clean/bw_audited_extended_1998_2026.rds"))
post26 <- readRDS(file.path(base_dir, "data_clean/irt_outputs/irt_audited_1998_2026_posterior200.rds")) %>%
  ungroup() %>%
  transmute(abb = as.character(abb), year = as.numeric(as.character(year)) + 1, k = .draw, pol = value)

# Check if SEDS motor gasoline (MGTCB / MGACB) exists in data_raw for 1998-2024 gas-tax check
seds_file <- list.files(file.path(base_dir, "data_raw"), pattern = "use_all_btu\\.csv$", recursive = TRUE, full.names = TRUE)[1]
if (!is.na(seds_file) && file.exists(seds_file)) {
  cat("Merging SEDS 2024F motor gasoline (MGTCB) from:", seds_file, "\n")
  seds_mg <- read_csv(seds_file, show_col_types = FALSE) %>%
    filter(MSN %in% c("MGTCB", "ESRCB")) %>%
    pivot_longer(cols = matches("^[0-9]{4}$"), names_to = "year", values_to = "val") %>%
    transmute(abb = State, year = as.integer(year), MSN, val = as.numeric(val)) %>%
    pivot_wider(names_from = MSN, values_from = val)
  panel <- panel %>% left_join(seds_mg, by = c("abb", "year"))
} else {
  panel$MGTCB <- NA_real_
}

# Build clean derived variables & lags/leads
d <- panel %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    # Exact grid Kaya components
    gen_percapita_mwh = totalgen_mwh / pop,
    log_co2_elec = log(pmax(co2_elec_percapita_mt, 1e-4)),
    log_gen_pc   = log(pmax(gen_percapita_mwh, 1e-4)),
    log_elec_ci  = log(pmax(co2_elec_intensity_mt_per_mwh, 1e-5)),
    log_co2_tot  = log(pmax(co2totaleia_percapita_mt, 1e-4)),
    nonelec_co2_pc = pmax((co2totaleia_mmt - co2_seds_elec_mmt) * 1e6 / pop, 1e-4),
    log_co2_nonelec = log(nonelec_co2_pc),
    log_mgtcb_pc = ifelse(!is.na(MGTCB) & MGTCB > 0, log((MGTCB * 1e3) / pop), NA_real_),

    # Renewables & compliance slack
    windsolar_pct = windgen_pct + solargen_pct,
    ws_of_retail_pct = 100 * (windgen_mwh + solargen_mwh) / elec_sales_total_mwh,
    nonhydro_of_retail_pct = 100 * nonhydro_renewgen_mwh / elec_sales_total_mwh,
    allrenew_of_retail_pct = 100 * renewgen_mwh / elec_sales_total_mwh,

    # Real electricity prices & sales
    log_p_res = log(electricityprice_res_real2024),
    log_p_ind = log(electricityprice_ind_real2024),
    log_p_all = log(electricityprice_real2024),
    log_p_res_lag1 = lag(log_p_res, 1),
    log_p_res_lead1 = lead(log_p_res, 1),
    log_p_ind_lag1 = lag(log_p_ind, 1),
    log_elec_sales_pc = log(elec_sales_percapita_mwh),

    # Real macro
    log_gdp_real = log(gdp_real2017_percapita_usd),
    log_jobs_pc  = log(jobs_percapita),
    log_wages_real = log(wages_per_totaljob_real2024_kusd),

    # Cumulative statutory gas tax hikes (Opus 5.6 consistent nominal & real series; already in $/gal)
    gastax_nom_dol = z_gasoline_tax_nominal,
    gastax_real_dol = z_gasoline_tax_real_cpi,
    gastax_real_dol_lag1 = lag(gastax_real_dol, 1),
    d_gastax_nom_dol = gastax_nom_dol - lag(gastax_nom_dol, 1),
    d_gastax_real_dol = gastax_real_dol - lag(gastax_real_dol, 1),
    stat_hike_dol = ifelse(!is.na(d_gastax_nom_dol) & d_gastax_nom_dol >= 0.01, d_gastax_nom_dol, 0),
    cum_stat_hike_dol = cumsum(stat_hike_dol),
    cum_stat_hike_dol_lag1 = lag(cum_stat_hike_dol, 1),
    stat_hike_ev3 = as.integer(!is.na(d_gastax_nom_dol) & d_gastax_nom_dol >= 0.03),
    log_esrcb_pc = ifelse(!is.na(ESRCB) & ESRCB > 0, log((ESRCB * 1e3) / pop), NA_real_),

    # Cumulative EERS statutory savings target
    cum_eers = cumsum(replace_na(x_eers, 0)),
    cum_eers_lag1 = lag(cum_eers, 1),
    cum_eers_lead2 = lead(cum_eers, 2),

    # Leads for pre-trend diagnostics
    rps_lead2 = lead(x_rps_binding_audited, 2),
    lbnl_eff_lead2 = lead(lbnl_rps_effective_target_pct, 2),
    irt_lead2 = lead(irt_audited_2026, 2),
    cap_lead2 = lead(environment_ghg_cap_audited, 2)
  ) %>%
  ungroup()

d50 <- d %>% filter(abb != "DC")

# Helper: strict | abb + year TWFE with TOST 90% bound and optional Lead-2
run_twfe <- function(data, dv, xvar, scale_div = 1, f2var = NULL, label = "") {
  sub <- data %>% filter(is.finite(.data[[dv]]), is.finite(.data[[xvar]]))
  m <- feols(as.formula(paste0(dv, " ~ I(", xvar, "/", scale_div, ") | abb + year")),
             data = sub, vcov = ~abb)
  ct <- coeftable(m)
  est <- unname(ct[1,1]); se <- unname(ct[1,2]); tval <- unname(ct[1,3]); pval <- unname(ct[1,4])
  crit90 <- qt(0.95, df = degrees_freedom(m, "t"))
  tost90 <- max(abs(est - crit90 * se), abs(est + crit90 * se))

  f2_est <- NA_real_; f2_p <- NA_real_
  if (!is.null(f2var)) {
    sub2 <- sub %>% filter(is.finite(.data[[f2var]]))
    m2 <- tryCatch(feols(as.formula(paste0(dv, " ~ I(", xvar, "/", scale_div, ") + I(", f2var, "/", scale_div, ") | abb + year")),
                         data = sub2, vcov = ~abb), error = function(e) NULL)
    if (!is.null(m2) && nrow(coeftable(m2)) >= 2) {
      f2_est <- unname(coeftable(m2)[2,1]); f2_p <- unname(coeftable(m2)[2,4])
    }
  }
  tibble(
    spec = label, dv = dv, x = xvar, N = nobs(m),
    y_min = min(sub$year), y_max = max(sub$year),
    est = est, se = se, t = tval, p = pval, tost90 = tost90,
    lead2_est = f2_est, lead2_p = f2_p
  )
}

# ==============================================================================
# BLOCK 1: HEADLINE STRICT | abb + year RESULTS (2000-2025/2024 vs 2000-2020)
# Including 200-draw MOC Rubin's Rules for irt_audited_2026_lag1!
# ==============================================================================
cat("\n=================================================================\n")
cat("BLOCK 1A: 200-DRAW MOC RUBIN'S RULES — STRICT | abb + year (50 STATES)\n")
cat("=================================================================\n")

d50_2000 <- d50 %>% filter(year >= 2000, year <= 2025)
d51_2000 <- d %>% filter(year >= 2000, year <= 2025)

headline_dvs <- c("log_co2_elec", "log_gen_pc", "log_elec_ci", "log_co2_tot", "log_co2_nonelec",
                  "windgen_pct", "solargen_pct", "windsolar_pct", "ws_of_retail_pct", "coalgen_pct", "gasgen_pct",
                  "log_p_res", "log_p_ind", "log_p_all", "log_elec_sales_pc",
                  "log_gdp_real", "log_jobs_pc", "log_wages_real")

run_moc_strict <- function(df_in, post_df, label, exclude_nd_macro = FALSE) {
  est_all <- map_dfr(split(post_df, post_df$k), function(q) {
    dk <- inner_join(df_in, q, by = c("abb", "year"))
    map_dfr(headline_dvs, function(y) {
      ds <- dk %>% filter(is.finite(.data[[y]]), is.finite(pol))
      if (exclude_nd_macro && y %in% c("log_gdp_real", "log_jobs_pc", "log_wages_real")) {
        ds <- ds %>% filter(abb != "ND")
      }
      m <- feols(as.formula(paste(y, "~ scale(pol) | abb + year")), data = ds, vcov = ~abb)
      ct <- coeftable(m)
      tibble(dv = y, b = unname(ct[1,1]), s = unname(ct[1,2]), n = nobs(m), y1 = max(ds$year))
    })
  })
  est_all %>%
    group_by(dv) %>%
    summarise(
      spec = label, N = first(n), y_max = max(y1),
      est = mean(b),
      se_within = sqrt(mean(s^2)),
      se_between = sd(b),
      se = sqrt(mean(s^2) + (1 + 1 / n()) * var(b)),
      t = est / se,
      p = 2 * pt(-abs(t), df = 49),
      tost90 = max(abs(est - qt(0.95, 49) * se), abs(est + qt(0.95, 49) * se)),
      .groups = "drop"
    )
}

moc_50_full <- run_moc_strict(d50_2000, post26, "50st_2000_2025_MOC", exclude_nd_macro = FALSE)
moc_50_nond <- run_moc_strict(d50_2000, post26, "50st_NoND_2000_2025_MOC", exclude_nd_macro = TRUE)
moc_50_pre20 <- run_moc_strict(d50_2000 %>% filter(year <= 2019), post26, "50st_2000_2019_MOC", exclude_nd_macro = FALSE)
moc_51_full <- run_moc_strict(d51_2000, post26, "51inclDC_2000_2025_MOC", exclude_nd_macro = FALSE)

moc_tbl <- bind_rows(moc_50_full, moc_50_pre20, moc_51_full)
write_csv(moc_tbl, file.path(out_dir, "01_moc_strict_state_year.csv"))

cat("50 States, 2000-2025/2024 (STRICT | abb + year, 200-draw MOC Rubin SEs):\n")
moc_50_full %>%
  mutate(across(c(est, se, t, p, tost90), ~round(.x, 4))) %>%
  select(dv, N, y_max, est, se, t, p, tost90) %>%
  print(n = 25, width = 160)

cat("\nCompare 50st (2000-2019 pre-COVID) vs 50st (2000-2025) vs 51 incl DC (2000-2025) on key outcomes:\n")
moc_tbl %>%
  filter(dv %in% c("log_co2_elec", "log_gen_pc", "log_elec_ci", "log_co2_tot", "log_co2_nonelec",
                   "windgen_pct", "solargen_pct", "ws_of_retail_pct", "log_p_res", "log_gdp_real", "log_jobs_pc")) %>%
  mutate(val = sprintf("%+.4f (p=%.3f)", est, p)) %>%
  select(dv, spec, val) %>%
  pivot_wider(names_from = spec, values_from = val) %>%
  print(n = 20, width = 160)

# ==============================================================================
# BLOCK 1B: SPECIFIC BINDING INSTRUMENTS (RPS, LBNL Effective RPS, GHG Cap, EERS)
# STRICT | abb + year, 50 states, 2000-2025/2024
# ==============================================================================
cat("\n=================================================================\n")
cat("BLOCK 1B: SPECIFIC POLICY INSTRUMENTS — STRICT | abb + year (50 STATES, 2000-2025)\n")
cat("=================================================================\n")

sd_rps25 <- sd(d50_2000$x_rps_binding_audited, na.rm = TRUE)
sd_lbnl25 <- sd(d50_2000$lbnl_rps_effective_target_pct, na.rm = TRUE)
sd_eers25 <- sd(d50_2000$x_eers, na.rm = TRUE)
cat(sprintf("SDs (50st, 2000-2025): x_rps_binding=%.2f pp | lbnl_eff_rps=%.2f pp | x_eers=%.3f\n",
            sd_rps25, sd_lbnl25, sd_eers25))

key_dvs <- c("log_co2_elec", "log_gen_pc", "log_elec_ci", "log_co2_tot",
             "windgen_pct", "solargen_pct", "ws_of_retail_pct", "coalgen_pct",
             "log_p_res", "log_p_ind", "log_elec_sales_pc", "log_gdp_real", "log_jobs_pc", "log_wages_real")

res_inst <- bind_rows(
  map_dfr(key_dvs, ~run_twfe(d50_2000, .x, "x_rps_binding_audited_lag1", 10, "rps_lead2", "RPS_10pp")),
  map_dfr(key_dvs, ~run_twfe(d50_2000, .x, "lbnl_rps_effective_target_pct_lag1", 10, "lbnl_eff_lead2", "LBNL_EffRPS_10pp")),
  map_dfr(key_dvs, ~run_twfe(d50_2000, .x, "environment_ghg_cap_audited_lag1", 1, "cap_lead2", "GHG_Cap_01")),
  map_dfr(key_dvs, ~run_twfe(d50_2000, .x, "x_eers_lag1", 1, NULL, "EERS_1pct_yr")),
  map_dfr(c("log_elec_sales_pc", "log_p_res", "log_p_ind", "log_co2_elec", "log_co2_tot"),
          ~run_twfe(d50_2000, .x, "cum_eers_lag1", 10, "cum_eers_lead2", "CumEERS_10pp"))
)
write_csv(res_inst, file.path(out_dir, "02_instruments_strict_state_year.csv"))

res_inst %>%
  mutate(across(c(est, se, p, tost90, lead2_p), ~round(.x, 4))) %>%
  select(spec, dv, N, y_max, est, se, p, tost90, lead2_p) %>%
  print(n = 70, width = 160)

# ==============================================================================
# BLOCK 2: ALL 24 AUDITED POLICIES INDIVIDUALLY (STRICT | abb + year, 50st)
# ==============================================================================
cat("\n=================================================================\n")
cat("BLOCK 2: ALL 24 AUDITED POLICIES — STRICT | abb + year (50 STATES, 2000-2025/2024)\n")
cat("=================================================================\n")

pol24 <- c(
  "w_gg_rr_21", "w_low_income_ee_21", "w_ghg_targets_audited", "w_ee_21",
  "w4_rps_audited", "x_eers", "x_rps_binding_audited",
  "environment_CA_car_emissions_standards_21", "community_solar",
  "climate_action_plan_state_initiated", "environment_publicbenefit_funds_21",
  "w4_electric_decoupling_21", "environment_ghg_cap_audited", "fgd_21",
  "w4_gas_decoupling_21", "pace_21", "public_building_standards_audited",
  "w_complete_streets_21", "netmeter_yearadopted_21", "w_mgpo_21",
  "w_Environment_Solar_TaxCredit_21", "ghg_standards_audited",
  "gas_preemption_audited", "z_gasoline_tax_real_cpi"
)

pol24_res <- map_dfr(pol24, function(p) {
  sub <- d50 %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(x_raw = .data[[p]], x_lag1 = lag(x_raw, 1), x_lead2 = lead(x_raw, 2)) %>%
    ungroup() %>%
    filter(year >= 2000, year <= 2025)
  sx <- sd(sub$x_raw, na.rm = TRUE)
  if (is.na(sx) || sx == 0) return(NULL)
  sub <- sub %>% mutate(xz = x_raw / sx, xz_l1 = x_lag1 / sx, xz_f2 = x_lead2 / sx)

  r_tot <- run_twfe(sub, "log_co2_tot", "xz_l1", 1, "xz_f2", p)
  r_elc <- run_twfe(sub, "log_co2_elec", "xz_l1", 1, "xz_f2", p)
  r_ci  <- run_twfe(sub, "log_elec_ci", "xz_l1", 1, "xz_f2", p)
  r_ws  <- run_twfe(sub, "ws_of_retail_pct", "xz_l1", 1, "xz_f2", p)
  r_prs <- run_twfe(sub, "log_p_res", "xz_l1", 1, "xz_f2", p)
  r_gdp <- run_twfe(sub %>% filter(abb != "ND"), "log_gdp_real", "xz_l1", 1, "xz_f2", p)

  tibble(
    policy = p,
    tot_co2 = r_tot$est, tot_p = r_tot$p,
    elec_co2 = r_elc$est, elec_p = r_elc$p,
    elec_ci = r_ci$est, ci_p = r_ci$p,
    ws_ret = r_ws$est, ws_p = r_ws$p,
    p_res = r_prs$est, prs_p = r_prs$p,
    gdp = r_gdp$est, gdp_p = r_gdp$p
  )
})
write_csv(pol24_res, file.path(out_dir, "03_all24_policies_strict_state_year.csv"))
pol24_res %>% mutate(across(where(is.numeric), ~round(.x, 3))) %>% print(n = 30, width = 180)

ng <- pol24_res %>% filter(!policy %in% c("z_gasoline_tax_real_cpi", "gas_preemption_audited"))
cat("\nSummary across 22 pro-climate non-gas-tax policies (50st, 2000-2025/2024, STRICT | abb + year):\n")
cat("  Sig negative on Total CO2 (p<0.05):      ", sum(ng$tot_p < 0.05 & ng$tot_co2 < 0, na.rm=TRUE), "/ 22 | median =", round(median(ng$tot_co2, na.rm=TRUE), 4), "\n")
cat("  Sig negative on Elec CO2 (p<0.05):       ", sum(ng$elec_p < 0.05 & ng$elec_co2 < 0, na.rm=TRUE), "/ 22 | median =", round(median(ng$elec_co2, na.rm=TRUE), 4), "\n")
cat("  Sig negative on Elec CI (CO2/MWh):       ", sum(ng$ci_p < 0.05 & ng$elec_ci < 0, na.rm=TRUE), "/ 22 | median =", round(median(ng$elec_ci, na.rm=TRUE), 4), "\n")
cat("  Sig positive on Wind+Solar/Retail (pp):  ", sum(ng$ws_p < 0.05 & ng$ws_ret > 0, na.rm=TRUE), "/ 22 | median =", round(median(ng$ws_ret, na.rm=TRUE), 3), "pp\n")
cat("  Sig positive on Real Home Power Bill:    ", sum(ng$prs_p < 0.05 & ng$p_res > 0, na.rm=TRUE), "/ 22 | median =", round(median(ng$p_res, na.rm=TRUE), 4), "\n")
cat("  Sig negative on Real GDP pc (excl ND):   ", sum(ng$gdp_p < 0.05 & ng$gdp < 0, na.rm=TRUE), "/ 22 | median =", round(median(ng$gdp, na.rm=TRUE), 4), "\n")

# ==============================================================================
# BLOCK 3: LBNL JUNE 2026 ADMINISTRATIVE BINDINGNESS & 2021-2025 BREAK
# ==============================================================================
cat("\n=================================================================\n")
cat("BLOCK 3: LBNL JUNE 2026 COMPLIANCE COSTS, ACHIEVEMENT & 2021-2025 BREAK\n")
cat("=================================================================\n")

lbnl_yr <- d %>%
  filter(year >= 2010, year <= 2025) %>%
  group_by(year) %>%
  summarise(
    n_cost = sum(!is.na(lbnl_rps_cost_pct_bill)),
    mean_cost_pct = round(mean(lbnl_rps_cost_pct_bill, na.rm=TRUE), 2),
    med_cost_pct  = round(median(lbnl_rps_cost_pct_bill, na.rm=TRUE), 2),
    max_cost_pct  = round(max(lbnl_rps_cost_pct_bill, na.rm=TRUE), 2),
    n_ach = sum(!is.na(lbnl_rps_achievement_pct)),
    mean_ach_pct  = round(mean(lbnl_rps_achievement_pct, na.rm=TRUE), 1),
    n_eff = sum(!is.na(lbnl_rps_effective_target_pct) & lbnl_rps_effective_target_pct > 0),
    mean_eff_rps  = round(mean(lbnl_rps_effective_target_pct[lbnl_rps_effective_target_pct > 0], na.rm=TRUE), 1),
    .groups = "drop"
  )
write_csv(lbnl_yr, file.path(out_dir, "04_lbnl_yearly_compliance_costs.csv"))
print(lbnl_yr, n = 20, width = 160)

cat("\nHighest LBNL RPS compliance cost states in 2024-2025 (% of retail bill):\n")
d %>% filter(year %in% c(2024, 2025), !is.na(lbnl_rps_cost_pct_bill)) %>%
  select(abb, year, lbnl_rps_effective_target_pct, lbnl_rps_cost_pct_bill, lbnl_rps_achievement_pct,
         electricityprice_res_real2024, ws_of_retail_pct) %>%
  arrange(desc(lbnl_rps_cost_pct_bill)) %>%
  mutate(across(where(is.numeric), ~round(.x, 2))) %>%
  print(n = 20, width = 160)

# Does LBNL compliance cost (% of bill) pass through into EIA real residential electricity prices? (STRICT | abb + year)
m_cost_p1 <- feols(log_p_res ~ lbnl_rps_cost_pct_bill | abb + year, data = d50 %>% filter(year <= 2025), vcov = ~abb)
m_cost_p2 <- feols(log_p_res ~ lbnl_rps_cost_pct_bill_lag1 | abb + year, data = d50 %>% filter(year <= 2025), vcov = ~abb)
m_cost_ind <- feols(log_p_ind ~ lbnl_rps_cost_pct_bill | abb + year, data = d50 %>% filter(year <= 2025), vcov = ~abb)
cat(sprintf("\nLBNL RPS Cost (per +1 pp of retail bill) -> EIA Real Prices (STRICT | abb + year, 50st):\n"))
cat(sprintf("  Contemp -> log_p_res: %+.4f (SE=%.4f, p=%.4f, N=%d)\n", coef(m_cost_p1)[1], se(m_cost_p1)[1], pvalue(m_cost_p1)[1], nobs(m_cost_p1)))
cat(sprintf("  Lag-1   -> log_p_res: %+.4f (SE=%.4f, p=%.4f, N=%d)\n", coef(m_cost_p2)[1], se(m_cost_p2)[1], pvalue(m_cost_p2)[1], nobs(m_cost_p2)))
cat(sprintf("  Contemp -> log_p_ind: %+.4f (SE=%.4f, p=%.4f, N=%d)\n", coef(m_cost_ind)[1], se(m_cost_ind)[1], pvalue(m_cost_ind)[1], nobs(m_cost_ind)))

# Test pre-2021 vs 2021-2025 break on LBNL effective RPS -> log_p_res, solargen_pct, windgen_pct, log_elec_ci (STRICT | abb + year)
cat("\nPre-2021 (2000-2020) vs Post-2020 (2021-2025) Interaction: LBNL_EffRPS_10pp * Post2020 (STRICT | abb + year, 50st):\n")
d50_brk <- d50_2000 %>% mutate(Post2020 = as.integer(year >= 2021), eff10 = lbnl_rps_effective_target_pct_lag1 / 10)
for (y in c("log_p_res", "log_p_ind", "solargen_pct", "windgen_pct", "ws_of_retail_pct", "log_elec_ci", "log_co2_elec")) {
  m <- feols(as.formula(paste0(y, " ~ eff10 + eff10:Post2020 | abb + year")), data = d50_brk, vcov = ~abb)
  ct <- coeftable(m)
  cat(sprintf("  %-18s | Pre2021=%+7.4f (p=%.3f) | Post2020 Diff=%+7.4f (p=%.3f)\n",
              y, ct[1,1], ct[1,4], ct[2,1], ct[2,4]))
}

# ==============================================================================
# BLOCK 4: RE-VERIFY PRICES BEAT MANDATES ON OPUS 5.6 REBUILT GAS TAX & REAL PRICES
# ==============================================================================
cat("\n=================================================================\n")
cat("BLOCK 4: PRICES VS MANDATES ON REBUILT CONSISTENT SERIES (STRICT | abb + year, 50st)\n")
cat("=================================================================\n")

# Electricity price elasticity (real 2024$ residential price -> retail electricity sales per capita)
sd_pres25 <- sd(d50_2000$log_p_res, na.rm = TRUE)
m_ep1 <- feols(log_elec_sales_pc ~ I(log_p_res_lag1 / sd_pres25) | abb + year, data = d50_2000, vcov = ~abb)
m_ep2 <- feols(log_elec_sales_pc ~ log_p_res_lag1 | abb + year, data = d50_2000, vcov = ~abb)
m_ep_iv <- feols(log_elec_sales_pc ~ 1 | abb + year | log_p_res_lag1 ~ log_p_ind_lag1, data = d50_2000, vcov = ~abb)
cat(sprintf("Real Home Elec Price -> log(ElecSales_pc) (2000-2025): per 1 SD=%+.4f (t=%.2f, p=%.2e) | Elast=%+.4f | Ind-Price IV=%+.4f (p=%.4f, F=%.1f)\n",
            coef(m_ep1)[1], coeftable(m_ep1)[1,3], pvalue(m_ep1)[1], coef(m_ep2)[1],
            coef(m_ep_iv)[1], pvalue(m_ep_iv)[1], fitstat(m_ep_iv, "ivf")[[1]]$stat))

# Rebuilt consistent gas tax (Opus 5.6) -> Motor Gasoline consumption per capita (SEDS 2024F: 1999-2019 & 1999-2024!)
if (any(!is.na(d50$log_mgtcb_pc))) {
  d_g19 <- d50 %>% filter(year >= 1999, year <= 2019, is.finite(log_mgtcb_pc))
  d_g24 <- d50 %>% filter(year >= 1999, year <= 2024, is.finite(log_mgtcb_pc))
  d_gno20 <- d50 %>% filter(year >= 1999, year <= 2024, year != 2020, is.finite(log_mgtcb_pc))

  for (nm in c("1999-2019", "1999-2024_incl2020", "1999-2024_excl2020")) {
    sub <- switch(nm, "1999-2019" = d_g19, "1999-2024_incl2020" = d_g24, "1999-2024_excl2020" = d_gno20)
    m_gt  <- feols(log_mgtcb_pc ~ gastax_real_dol_lag1 | abb + year, data = sub, vcov = ~abb)
    m_csh <- feols(log_mgtcb_pc ~ cum_stat_hike_dol_lag1 | abb + year, data = sub, vcov = ~abb)
    m_irt <- feols(log_mgtcb_pc ~ irt_audited_2026_lag1 | abb + year, data = sub, vcov = ~abb)
    cat(sprintf("MotorGas (%-18s): RealGasTax($/gal)=%+.4f(p=%.4f) | CumStatHike($/gal)=%+.4f(p=%.4f) | IRT(1SD)=%+.4f(p=%.4f)\n",
                nm, coef(m_gt)[1], pvalue(m_gt)[1], coef(m_csh)[1], pvalue(m_csh)[1], coef(m_irt)[1], pvalue(m_irt)[1]))
  }

  # Strict | abb + year LP-DiD on Opus 5.6 rebuilt discrete statutory gas tax hikes (>= 3 cents/gal), 1999-2024 excl 2020
  lp_gt <- map_dfr(-4:4, function(h) {
    sub <- d50 %>%
      filter(year >= 1998, year <= 2024) %>%
      arrange(abb, year) %>%
      group_by(abb) %>%
      mutate(y_h = if (h >= 0) lead(log_mgtcb_pc, h) - lag(log_mgtcb_pc, 1)
                   else lag(log_mgtcb_pc, abs(h)) - lag(log_mgtcb_pc, 1)) %>%
      ungroup() %>%
      filter(year != 2020, is.finite(y_h), !is.na(stat_hike_ev3))
    if (h == -1) return(tibble(h = -1, est = 0, se = 0, p = NA_real_, N = nrow(sub)))
    m <- feols(y_h ~ stat_hike_ev3 | abb + year, data = sub, vcov = ~abb)
    ct <- coeftable(m)
    tibble(h = h, est = unname(ct[1,1]), se = unname(ct[1,2]), p = unname(ct[1,4]), N = nobs(m))
  })
  cat("\nStrict | abb + year LP-DiD on Opus 5.6 Rebuilt Gas Tax Hikes (>=3c/gal, 1998-2024 excl 2020):\n")
  lp_gt %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% print(n = 10)
  write_csv(lp_gt, file.path(out_dir, "05_rebuilt_gastax_lpdid_2024.csv"))
}

# ==============================================================================
# BLOCK 5: 2021-2026 REPEAL & PREEMPTION AUDIT (RATCHET STILL HOLD IN 2021-2026?)
# ==============================================================================
cat("\n=================================================================\n")
cat("BLOCK 5: 2021-2026 ROLLBACKS, REPEALS, AND GAS-BAN PREEMPTIONS (50 STATES)\n")
cat("=================================================================\n")

d_roll <- d50 %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    d_rps = x_rps_binding_audited - lag(x_rps_binding_audited, 1),
    d_cap = environment_ghg_cap_audited - lag(environment_ghg_cap_audited, 1),
    d_eers = x_eers - lag(x_eers, 1),
    d_car = environment_CA_car_emissions_standards_21 - lag(environment_CA_car_emissions_standards_21, 1),
    d_preempt = gas_preemption_audited - lag(gas_preemption_audited, 1)
  ) %>%
  ungroup() %>%
  filter(year >= 2021, year <= 2026)

cat("2021-2026 Policy Rollbacks / Cuts (50 states, 300 state-years):\n")
cat("  Binding RPS target cuts (d_rps < -0.1):     ", sum(d_roll$d_rps < -0.1, na.rm=TRUE), "\n")
d_roll %>% filter(d_rps < -0.1) %>% select(abb, year, x_rps_binding_audited, d_rps) %>% print()
cat("  Carbon Cap exits (d_cap < 0):               ", sum(d_roll$d_cap < 0, na.rm=TRUE), "\n")
d_roll %>% filter(d_cap < 0) %>% select(abb, year, environment_ghg_cap_audited, d_cap) %>% print()
cat("  EERS cuts (d_eers < -0.05):                 ", sum(d_roll$d_eers < -0.05, na.rm=TRUE), "\n")
d_roll %>% filter(d_eers < -0.05) %>% select(abb, year, x_eers, d_eers) %>% print()
cat("  CA Car Standards exits (d_car < 0):         ", sum(d_roll$d_car < 0, na.rm=TRUE), "\n")
d_roll %>% filter(d_car < 0) %>% select(abb, year, environment_CA_car_emissions_standards_21, d_car) %>% print()
cat("  New Natural-Gas-Ban Preemptions (2021-2026):", sum(d_roll$d_preempt > 0, na.rm=TRUE),
    "| Total states with preemption in 2026:", sum(d50$gas_preemption_audited[d50$year == 2026] == 1, na.rm=TRUE), "\n")
cat("  Mean real gas tax (2024 cents/gal): 1998 =", round(mean(d50$z_gasoline_tax_real_cpi[d50$year == 1998], na.rm=TRUE), 1),
    "| 2019 =", round(mean(d50$z_gasoline_tax_real_cpi[d50$year == 2019], na.rm=TRUE), 1),
    "| 2026 =", round(mean(d50$z_gasoline_tax_real_cpi[d50$year == 2026], na.rm=TRUE), 1), "\n")
