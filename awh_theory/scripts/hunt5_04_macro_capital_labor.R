#!/usr/bin/env Rscript
# hunt5_04_macro_capital_labor.R
# PART 2: Does Industrial Insulation Explain the "Costless Macro Transition" Paradox (1998-2025)?
# Tests BEA sectoral real GDP, compensation, aggregate GDP/jobs/wages, utility capital vs labor share,
# and Regulated vs Deregulated / Industrial-rate mechanism.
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

# Construct clean BEA macro, sectoral, and utility capital-vs-labor share variables
# Verified units from hunt5_01:
#   realgdp_* : millions of chained 2017 USD
#   comp_*    : thousands of nominal USD -> comp_* / 1000 = millions of nominal USD
#   gdp_nominal_musd : millions of nominal USD
#   gdp_deflator_2017 : 2017 = 100
#   electricityprice_nominal : cents/kWh = $10/MWh -> price_nom * elec_sales_total_mwh * 10 / 1e6 = price_nom * sales_mwh / 1e5 ($M)

df <- df %>%
  group_by(abb) %>%
  mutate(
    ln_realgdp_mfg_pc   = ifelse(realgdp_manufacturing > 0, log(realgdp_manufacturing * 1e6 / pop), NA_real_),
    ln_realgdp_util_pc  = ifelse(realgdp_utilities > 0, log(realgdp_utilities * 1e6 / pop), NA_real_),
    ln_realgdp_mine_pc  = ifelse(realgdp_mining_og > 0, log(realgdp_mining_og * 1e6 / pop), NA_real_),
    ln_realgdp_const_pc = ifelse(realgdp_construction > 0, log(realgdp_construction * 1e6 / pop), NA_real_),
    ln_realgdp_prof_pc  = ifelse(realgdp_prof_sci_tech > 0, log(realgdp_prof_sci_tech * 1e6 / pop), NA_real_),
    ln_gdp_pc           = ifelse(gdp_real2017_percapita_usd > 0, log(gdp_real2017_percapita_usd), NA_real_),
    ln_jobs_pc          = ifelse(jobs_percapita > 0, log(jobs_percapita), NA_real_),
    ln_wages_real       = ifelse(wages_per_totaljob_real2024_kusd > 0, log(wages_per_totaljob_real2024_kusd), NA_real_),
    ln_ws_wages_real    = ifelse(avg_wages_per_ws_job_real2024 > 0, log(avg_wages_per_ws_job_real2024), NA_real_),

    # Real compensation per capita (deflated by state GDP deflator AND by CPI)
    comp_util_musd = comp_utilities / 1000,
    comp_mfg_musd  = comp_manufacturing / 1000,
    comp_all_musd  = comp_all / 1000,
    ln_real_comp_util_pc_gdpdef = ifelse(comp_util_musd > 0 & gdp_deflator_2017 > 0,
                                         log((comp_util_musd / (gdp_deflator_2017 / 100)) * 1e6 / pop), NA_real_),
    ln_real_comp_util_pc_cpi    = ifelse(comp_util_musd > 0 & cpi_deflator_to_2024 > 0,
                                         log((comp_util_musd * cpi_deflator_to_2024) * 1e6 / pop), NA_real_),
    ln_real_comp_mfg_pc_gdpdef  = ifelse(comp_mfg_musd > 0 & gdp_deflator_2017 > 0,
                                         log((comp_mfg_musd / (gdp_deflator_2017 / 100)) * 1e6 / pop), NA_real_),

    # Utility labor share proxies:
    # (1) Nominal utility comp / (Real utility GDP * state GDP deflator / 100)
    util_labshare_gdpdef = ifelse(comp_util_musd > 0 & realgdp_utilities > 0 & gdp_deflator_2017 > 0,
                                  comp_util_musd / (realgdp_utilities * gdp_deflator_2017 / 100), NA_real_),
    ln_util_labshare_gdpdef = ifelse(util_labshare_gdpdef > 0, log(util_labshare_gdpdef), NA_real_),

    # (2) Exact nominal retail electricity revenue ($M) & Nominal utility comp / Nominal electricity retail revenue!
    # Check unit: cents/kWh * 10 = $/MWh; $/MWh * MWh / 1e6 = $M = cents/kWh * MWh / 1e5
    elec_rev_nom_musd = ifelse(electricityprice_nominal > 0 & elec_sales_total_mwh > 0,
                               electricityprice_nominal * elec_sales_total_mwh / 1e5, NA_real_),
    ln_elec_rev_real_pc = ifelse(elec_rev_nom_musd > 0 & cpi_deflator_to_2024 > 0,
                                 log((elec_rev_nom_musd * cpi_deflator_to_2024) * 1e6 / pop), NA_real_),
    util_labshare_rev = ifelse(comp_util_musd > 0 & elec_rev_nom_musd > 0,
                               comp_util_musd / elec_rev_nom_musd, NA_real_),
    ln_util_labshare_rev = ifelse(util_labshare_rev > 0, log(util_labshare_rev), NA_real_),

    # (3) Benchmarks: Mfg labor share (approx) & All-industry exact nominal labor share
    ln_mfg_labshare_gdpdef = ifelse(comp_mfg_musd > 0 & realgdp_manufacturing > 0 & gdp_deflator_2017 > 0,
                                    log(comp_mfg_musd / (realgdp_manufacturing * gdp_deflator_2017 / 100)), NA_real_),
    all_labshare_exact = ifelse(comp_all_musd > 0 & gdp_nominal_musd > 0, comp_all_musd / gdp_nominal_musd, NA_real_),
    ln_all_labshare_exact = ifelse(all_labshare_exact > 0, log(all_labshare_exact), NA_real_),

    # Policy lags
    w4_elec_decoupl_lag1 = dplyr::lag(w4_electric_decoupling_21, 1),
    elec_decoupl_full_lag1 = as.integer(w4_elec_decoupl_lag1 == 3),
    elec_decoupl_ge2_lag1 = as.integer(w4_elec_decoupl_lag1 >= 2),
    pbf_lag1 = dplyr::lag(environment_publicbenefit_funds_21, 1),
    rps_bind_any_lag1 = as.integer(x_rps_binding_audited_lag1 > 0),
    eers_any_lag1 = as.integer(x_eers_lag1 > 0),
    is_100_ces_lag1 = dplyr::lag(is_100_ces, 1),

    # Binary adoption indicators at t for sunab
    treat_rps_bind = as.integer(x_rps_binding_audited > 0),
    treat_eers     = as.integer(!is.na(x_eers) & x_eers > 0),
    treat_ghg_cap  = as.integer(environment_ghg_cap_audited > 0),
    treat_dec_full = as.integer(w4_electric_decoupling_21 == 3),

    # Lagged rate variables to test direct price -> manufacturing link
    ln_p_elec_res_lag1 = dplyr::lag(ln_p_elec_res, 1),
    ln_p_elec_ind_lag1 = dplyr::lag(ln_p_elec_ind, 1),
    ln_res_ind_ratio_lag1 = dplyr::lag(ln_res_ind_ratio, 1)
  ) %>%
  ungroup()

d98_25 <- df %>% filter(year >= 1998, year <= 2025)
d98_24 <- df %>% filter(year >= 1998, year <= 2024)

# ==============================================================================
# 0. DESCRIPTIVES FIRST: BEA SECTORAL GDP, COMPENSATION & UTILITY LABOR SHARE
# ==============================================================================
cat("=================================================================\n")
cat("PART 2 DESCRIPTIVES: BEA SECTORAL GDP & UTILITY LABOR SHARE (1998-2025)\n")
cat("=================================================================\n")
desc_vars <- c("realgdp_utilities", "comp_util_musd", "elec_rev_nom_musd",
               "util_labshare_gdpdef", "util_labshare_rev", "all_labshare_exact",
               "sh_realgdp_utilities", "sh_realgdp_mfg", "sh_realgdp_mining_og", "sh_realgdp_prof",
               "gdp_real2017_percapita_usd", "jobs_percapita", "wages_per_totaljob_real2024_kusd")
desc_tbl <- map_dfr(desc_vars, function(v) {
  x <- d98_25[[v]]
  tibble(var = v, n = sum(!is.na(x)), mean = mean(x, na.rm = TRUE), sd = sd(x, na.rm = TRUE),
         min = min(x, na.rm = TRUE), p50 = median(x, na.rm = TRUE), max = max(x, na.rm = TRUE))
})
print(desc_tbl, n = 20, width = 160)
write_csv(desc_tbl, file.path(out_dir, "hunt5_04_macro_descriptives.csv"))

# Verify electricity revenue sanity on CA, IL, OH 2017 & 2023
cat("\n--- SANITY CHECK: UTIL COMP vs UTIL GDP vs RETAIL ELEC REVENUE (CA, IL, OH) ---\n")
print(d98_25 %>% filter(abb %in% c("CA", "IL", "OH"), year %in% c(2000, 2017, 2023)) %>%
        select(abb, year, realgdp_utilities, comp_util_musd, elec_rev_nom_musd, util_labshare_gdpdef, util_labshare_rev),
      width = 160)

# Trajectory of utility GDP, utility comp, and utility labor share 1998 -> 2024 by policy tertile
st_irt <- d98_25 %>% filter(year == 2025) %>%
  mutate(pol_tertile = factor(ntile(irt_audited_2026, 3), levels = 1:3, labels = c("Low_T1", "Mid_T2", "High_T3"))) %>%
  select(abb, pol_tertile)

cat("\n--- TRAJECTORY OF UTILITY LABOR SHARE & SECTORAL GDP BY POLICY TERTILE (1998, 2010, 2024) ---\n")
print(d98_24 %>% left_join(st_irt, by = "abb") %>%
        filter(year %in% c(1998, 2005, 2010, 2015, 2020, 2024)) %>%
        group_by(pol_tertile, year) %>%
        summarise(
          realgdp_util_pc = mean(realgdp_utilities * 1e6 / pop, na.rm = TRUE),
          realgdp_mfg_pc  = mean(realgdp_manufacturing * 1e6 / pop, na.rm = TRUE),
          util_labshare_gdp = mean(util_labshare_gdpdef, na.rm = TRUE),
          util_labshare_rev = mean(util_labshare_rev, na.rm = TRUE),
          all_labshare      = mean(all_labshare_exact, na.rm = TRUE),
          .groups = "drop"
        ),
      n = 25, width = 160)

# ==============================================================================
# 1. CLEAN STATE + YEAR FE: AUDITED POLICIES -> MACRO, SECTORAL GDP & LABOR SHARE
# ==============================================================================
run_twfe <- function(data, yvar, xvar, sample_label) {
  d <- data %>% filter(!is.na(.data[[yvar]]), !is.na(.data[[xvar]]))
  if (nrow(d) < 30 || length(unique(d[[xvar]])) < 2) return(NULL)
  m <- tryCatch(feols(as.formula(paste0(yvar, " ~ ", xvar, " | abb + year")), data = d, cluster = ~abb),
                error = function(e) NULL)
  if (is.null(m)) return(NULL)
  ct <- coeftable(m)
  tibble(
    sample = sample_label, outcome = yvar, policy = xvar,
    n_obs = nobs(m), n_states = length(unique(d$abb)),
    beta = ct[xvar, 1], se = ct[xvar, 2], t_stat = ct[xvar, 3], p_val = ct[xvar, 4],
    r2_within = fitstat(m, "wr2")[[1]]
  )
}

macro_outcomes <- c(
  "ln_realgdp_mfg_pc", "ln_realgdp_util_pc", "ln_realgdp_mine_pc",
  "ln_realgdp_const_pc", "ln_realgdp_prof_pc",
  "ln_gdp_pc", "ln_jobs_pc", "ln_wages_real",
  "ln_real_comp_util_pc_gdpdef", "ln_real_comp_util_pc_cpi", "ln_elec_rev_real_pc",
  "ln_util_labshare_gdpdef", "ln_util_labshare_rev",
  "ln_mfg_labshare_gdpdef", "ln_all_labshare_exact"
)
macro_policies <- c(
  "irt_audited_2026_lag1", "policy_zscore_binding_lag1",
  "x_rps_binding_audited_lag1", "rps_bind_any_lag1",
  "lbnl_rps_effective_target_pct_lag1", "lbnl_rps_cost_pct_bill_lag1",
  "environment_ghg_cap_audited_lag1", "x_eers_lag1", "eers_any_lag1",
  "w4_elec_decoupl_lag1", "elec_decoupl_full_lag1"
)

res_macro <- bind_rows(
  map_dfr(macro_outcomes, function(y) map_dfr(macro_policies, function(x) run_twfe(d98_25, y, x, "All35_98_25"))),
  map_dfr(macro_outcomes, function(y) map_dfr(macro_policies, function(x) run_twfe(d98_24, y, x, "All35_98_24"))),
  # Split by Regulated vs Deregulated for key sectoral + utility capital/labor outcomes
  map_dfr(c("ln_realgdp_mfg_pc", "ln_realgdp_util_pc", "ln_gdp_pc", "ln_jobs_pc",
            "ln_util_labshare_gdpdef", "ln_util_labshare_rev", "ln_real_comp_util_pc_gdpdef"), function(y) {
    map_dfr(c("irt_audited_2026_lag1", "lbnl_rps_effective_target_pct_lag1", "rps_bind_any_lag1",
              "environment_ghg_cap_audited_lag1", "x_eers_lag1", "elec_decoupl_full_lag1"), function(x) {
      bind_rows(
        run_twfe(d98_24 %>% filter(EverDeregulated == 0), y, x, "Reg24_98_24"),
        run_twfe(d98_24 %>% filter(EverDeregulated == 1), y, x, "Dereg11_98_24")
      )
    })
  })
)
write_csv(res_macro, file.path(out_dir, "hunt5_04_macro_sectoral_twfe.csv"))

cat("\n=================================================================\n")
cat("1A. CLEAN STATE + YEAR FE: POLICIES -> SECTORAL & MACRO GDP/JOBS/WAGES (1998-2025)\n")
cat("=================================================================\n")
print(res_macro %>%
        filter(sample == "All35_98_25",
               outcome %in% c("ln_realgdp_mfg_pc", "ln_realgdp_util_pc", "ln_realgdp_mine_pc",
                              "ln_realgdp_const_pc", "ln_gdp_pc", "ln_jobs_pc", "ln_wages_real")) %>%
        mutate(cell = sprintf("%.4f%s (p=%.3f)", beta,
                              case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""), p_val)) %>%
        select(policy, outcome, cell) %>%
        pivot_wider(names_from = outcome, values_from = cell),
      n = 20, width = 250)

cat("\n=================================================================\n")
cat("1B. UTILITY CAPITAL vs LABOR SHARE (1998-2024, CLEAN COMPLETE COMP SAMPLE)\n")
cat("=================================================================\n")
print(res_macro %>%
        filter(sample == "All35_98_24",
               outcome %in% c("ln_realgdp_util_pc", "ln_real_comp_util_pc_gdpdef", "ln_elec_rev_real_pc",
                              "ln_util_labshare_gdpdef", "ln_util_labshare_rev", "ln_mfg_labshare_gdpdef", "ln_all_labshare_exact")) %>%
        mutate(cell = sprintf("%.4f%s (p=%.3f)", beta,
                              case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""), p_val)) %>%
        select(policy, outcome, cell) %>%
        pivot_wider(names_from = outcome, values_from = cell),
      n = 20, width = 250)

cat("\n=================================================================\n")
cat("1C. REGULATED PUC vs DEREGULATED: MANUFACTURING & UTILITY CAPITAL/LABOR (1998-2024)\n")
cat("=================================================================\n")
print(res_macro %>%
        filter(sample %in% c("Reg24_98_24", "Dereg11_98_24"),
               outcome %in% c("ln_realgdp_mfg_pc", "ln_realgdp_util_pc", "ln_util_labshare_gdpdef", "ln_util_labshare_rev")) %>%
        mutate(cell = sprintf("%.4f%s (p=%.3f)", beta,
                              case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""), p_val),
               col = paste0(gsub("_98_24", "", sample), "_", gsub("ln_", "", outcome))) %>%
        select(policy, col, cell) %>%
        pivot_wider(names_from = col, values_from = cell),
      n = 15, width = 260)

# ==============================================================================
# 2. DIRECT PRICE -> MANUFACTURING TEST & UTILITY RENT-EXTRACTION TEST
# ==============================================================================
cat("\n=================================================================\n")
cat("2. DIRECT TEST: DO INDUSTRIAL vs RESIDENTIAL PRICES PREDICT MFG GDP, JOBS, UTILITY RENT?\n")
cat("=================================================================\n")
m_mfg_p <- feols(ln_realgdp_mfg_pc ~ ln_p_elec_ind_lag1 + ln_p_elec_res_lag1 | abb + year, data = d98_25, cluster = ~abb)
m_gdp_p <- feols(ln_gdp_pc ~ ln_p_elec_ind_lag1 + ln_p_elec_res_lag1 | abb + year, data = d98_25, cluster = ~abb)
m_job_p <- feols(ln_jobs_pc ~ ln_p_elec_ind_lag1 + ln_p_elec_res_lag1 | abb + year, data = d98_25, cluster = ~abb)
m_utl_p <- feols(ln_realgdp_util_pc ~ ln_p_elec_ind_lag1 + ln_p_elec_res_lag1 | abb + year, data = d98_25, cluster = ~abb)
m_uls_p <- feols(ln_util_labshare_gdpdef ~ ln_p_elec_ind_lag1 + ln_p_elec_res_lag1 | abb + year, data = d98_24, cluster = ~abb)
m_ulr_p <- feols(ln_util_labshare_rev ~ ln_p_elec_ind_lag1 + ln_p_elec_res_lag1 | abb + year, data = d98_24, cluster = ~abb)
print(etable(m_mfg_p, m_gdp_p, m_job_p, m_utl_p, m_uls_p, m_ulr_p,
             headers = c("Mfg_GDP", "Tot_GDP", "Jobs_pc", "Util_GDP", "Util_LS_GDP", "Util_LS_Rev")))

# ==============================================================================
# 3. SUNAB EVENT STUDIES ON KEY MACRO & UTILITY LABOR SHARE OUTCOMES (1998-2024)
# ==============================================================================
run_sunab_quick <- function(data, yvar, treat_var) {
  cohorts <- data %>%
    group_by(abb) %>%
    summarise(g = ifelse(any(.data[[treat_var]] == 1, na.rm = TRUE),
                         min(year[.data[[treat_var]] == 1], na.rm = TRUE), 10000), .groups = "drop")
  d <- data %>% left_join(cohorts, by = "abb") %>% filter(g > min(data$year), !is.na(.data[[yvar]]))
  if (length(unique(d$abb[d$g < 10000])) < 3 || length(unique(d$abb[d$g == 10000])) < 3) return(NULL)
  m <- tryCatch(feols(as.formula(paste0(yvar, " ~ sunab(g, year, ref.p = -1) | abb + year")), data = d, cluster = ~abb),
                error = function(e) NULL)
  if (is.null(m)) return(NULL)
  m_per <- summary(m, agg = "period")
  ct <- as.data.frame(coeftable(m_per))
  V <- vcov(m_per)
  get_lc <- function(ks) {
    nms <- intersect(paste0("year::", ks), intersect(rownames(ct), rownames(V)))
    if (length(nms) == 0) return(c(est = NA_real_, p = NA_real_))
    w <- rep(1 / length(nms), length(nms))
    b <- sum(w * ct[nms, "Estimate"])
    se <- sqrt(as.numeric(t(w) %*% V[nms, nms, drop = FALSE] %*% w))
    c(est = b, p = 2 * pt(-abs(b / se), df = length(unique(d$abb)) - 1))
  }
  pre <- get_lc(-5:-2); post <- get_lc(0:8)
  s_att <- coeftable(summary(m, agg = "ATT"))
  tibble(outcome = yvar, treatment = treat_var,
         pre_est = pre["est"], pre_p = pre["p"],
         post08_est = post["est"], post08_p = post["p"],
         att_est = s_att["ATT", 1], att_se = s_att["ATT", 2], att_p = s_att["ATT", 4])
}

macro_sunab <- map_dfr(c("ln_realgdp_mfg_pc", "ln_realgdp_util_pc", "ln_realgdp_mine_pc",
                         "ln_gdp_pc", "ln_jobs_pc", "ln_util_labshare_gdpdef", "ln_util_labshare_rev"), function(y) {
  map_dfr(c("treat_rps_bind", "treat_eers", "treat_ghg_cap", "treat_dec_full"), function(tr) {
    run_sunab_quick(d98_24, y, tr)
  })
})
write_csv(macro_sunab, file.path(out_dir, "hunt5_04_macro_sunab.csv"))
cat("\n=================================================================\n")
cat("3. SUNAB EVENT STUDIES ON MACRO & UTILITY LABOR SHARE (1998-2024)\n")
cat("=================================================================\n")
print(macro_sunab, n = 35, width = 200)
