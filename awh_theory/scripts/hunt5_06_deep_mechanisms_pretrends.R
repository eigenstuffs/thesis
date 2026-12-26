#!/usr/bin/env Rscript
# hunt5_06_deep_mechanisms_pretrends.R
# Deep falsification & mechanism checks for Parts 1 & 2:
#   1) Full year-by-year sunab pre-trends & post paths for ln_p_elec_res, ln_p_elec_ind, p_res-p_ind,
#      treat_pbf, ln_ng_res_ind_ratio, ln_util_labshare_rev, ln_real_comp_util_pc, ln_elec_rev_real_pc, ln_realgdp_const_pc
#   2) Sales volume mechanism (Res vs Com vs Ind kWh per capita) — why do retail electricity revenues fall under EERS/decoupling?
#   3) Manufacturing labor share diagnostic: realgdp_mfg vs comp_mfg (checking CA/OR/WA tech deflator artifact!)
#   4) Jackknife sensitivity for Utility Labor Share (ln_util_labshare_rev & ln_real_comp_util_pc)
#   5) Checking RPS + EERS joint / mutually-adjusted sunab & LP-DiD (are BOTH independent rate-shifters, or is one driving the other?)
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
    p_elec_res_minus_ind = electricityprice_res_real2024 - electricityprice_ind_real2024,
    ln_ng_res_ind_ratio = ifelse(seds_NGRCD > 0 & seds_NGICD > 0, log(seds_NGRCD / seds_NGICD), NA_real_),
    ln_p_ng_ind = ifelse(seds_NGICD > 0, log(seds_NGICD * cpi_deflator_to_2024), NA_real_),

    # Sectoral electricity sales per capita (SEDS BBTU / pop)
    ln_es_res_pc = ifelse(seds_ESRCB > 0, log(seds_ESRCB / pop), NA_real_),
    ln_es_com_pc = ifelse(seds_ESCCB > 0, log(seds_ESCCB / pop), NA_real_),
    ln_es_ind_pc = ifelse(seds_ESICB > 0, log(seds_ESICB / pop), NA_real_),
    ln_es_tot_pc = ifelse(seds_ESTCB > 0, log(seds_ESTCB / pop), NA_real_),
    sh_es_res    = ifelse(seds_ESTCB > 0, 100 * seds_ESRCB / seds_ESTCB, NA_real_),
    sh_es_ind    = ifelse(seds_ESTCB > 0, 100 * seds_ESICB / seds_ESTCB, NA_real_),

    # Utility & Mfg compensation / labor share
    comp_util_musd = comp_utilities / 1000,
    comp_mfg_musd  = comp_manufacturing / 1000,
    elec_rev_nom_musd = ifelse(electricityprice_nominal > 0 & elec_sales_total_mwh > 0,
                               electricityprice_nominal * elec_sales_total_mwh / 1e5, NA_real_),
    ln_elec_rev_real_pc = ifelse(elec_rev_nom_musd > 0, log((elec_rev_nom_musd * cpi_deflator_to_2024) * 1e6 / pop), NA_real_),
    ln_real_comp_util_pc = ifelse(comp_util_musd > 0 & gdp_deflator_2017 > 0,
                                  log((comp_util_musd / (gdp_deflator_2017 / 100)) * 1e6 / pop), NA_real_),
    ln_real_comp_mfg_pc  = ifelse(comp_mfg_musd > 0 & gdp_deflator_2017 > 0,
                                  log((comp_mfg_musd / (gdp_deflator_2017 / 100)) * 1e6 / pop), NA_real_),
    ln_util_labshare_rev = ifelse(comp_util_musd > 0 & elec_rev_nom_musd > 0, log(comp_util_musd / elec_rev_nom_musd), NA_real_),
    ln_util_labshare_gdp = ifelse(comp_util_musd > 0 & realgdp_utilities > 0 & gdp_deflator_2017 > 0,
                                  log(comp_util_musd / (realgdp_utilities * gdp_deflator_2017 / 100)), NA_real_),
    ln_mfg_labshare_gdp  = ifelse(comp_mfg_musd > 0 & realgdp_manufacturing > 0 & gdp_deflator_2017 > 0,
                                  log(comp_mfg_musd / (realgdp_manufacturing * gdp_deflator_2017 / 100)), NA_real_),
    ln_realgdp_mfg_pc    = ifelse(realgdp_manufacturing > 0, log(realgdp_manufacturing * 1e6 / pop), NA_real_),
    ln_realgdp_const_pc  = ifelse(realgdp_construction > 0, log(realgdp_construction * 1e6 / pop), NA_real_),

    # Treatments
    treat_rps_bind = as.integer(x_rps_binding_audited > 0),
    treat_eers     = as.integer(!is.na(x_eers) & x_eers > 0),
    treat_ghg_cap  = as.integer(environment_ghg_cap_audited > 0),
    treat_dec_full = as.integer(w4_electric_decoupling_21 == 3),
    treat_pbf      = as.integer(environment_publicbenefit_funds_21 > 0),
    treat_gas_dec3 = as.integer(w4_gas_decoupling_21 == 3),

    # Lags
    rps_bind_any_lag1 = as.integer(x_rps_binding_audited_lag1 > 0),
    eers_any_lag1     = as.integer(x_eers_lag1 > 0),
    elec_decoupl_full_lag1 = as.integer(dplyr::lag(w4_electric_decoupling_21, 1) == 3),
    pbf_lag1          = dplyr::lag(environment_publicbenefit_funds_21, 1)
  ) %>%
  ungroup()

d98_25 <- df %>% filter(year >= 1998, year <= 2025)
d98_24 <- df %>% filter(year >= 1998, year <= 2024)

# Helper to print full year-by-year sunab path (-5..8)
get_sunab_path <- function(data, yvar, treat_var) {
  cohorts <- data %>%
    group_by(abb) %>%
    summarise(g = ifelse(any(.data[[treat_var]] == 1, na.rm = TRUE),
                         min(year[.data[[treat_var]] == 1], na.rm = TRUE), 10000), .groups = "drop")
  d <- data %>% left_join(cohorts, by = "abb") %>% filter(g > min(data$year), !is.na(.data[[yvar]]))
  m <- feols(as.formula(paste0(yvar, " ~ sunab(g, year, ref.p = -1) | abb + year")), data = d, cluster = ~abb)
  ct <- as.data.frame(coeftable(summary(m, agg = "period")))
  ct$term <- rownames(ct)
  s_att <- coeftable(summary(m, agg = "ATT"))
  es <- ct %>%
    filter(grepl("^year::", term)) %>%
    mutate(rel_t = as.numeric(sub("^year::", "", term))) %>%
    filter(rel_t >= -5, rel_t <= 8) %>%
    transmute(outcome = yvar, treatment = treat_var, rel_t = rel_t,
              est = Estimate, se = `Std. Error`, p_val = `Pr(>|t|)`)
  att <- tibble(outcome = yvar, treatment = treat_var, rel_t = 999,
                est = s_att["ATT", 1], se = s_att["ATT", 2], p_val = s_att["ATT", 4])
  bind_rows(es, att)
}

cat("=================================================================\n")
cat("1. SUNAB EVENT-TIME PATHS: DECOMPOSING RPS, EERS, PBF INTO RES vs IND vs RATIO\n")
cat("=================================================================\n")
es_decomp <- bind_rows(
  get_sunab_path(d98_25, "ln_p_elec_res", "treat_rps_bind"),
  get_sunab_path(d98_25, "ln_p_elec_ind", "treat_rps_bind"),
  get_sunab_path(d98_25, "ln_res_ind_ratio", "treat_rps_bind"),
  get_sunab_path(d98_25, "ln_p_elec_res", "treat_eers"),
  get_sunab_path(d98_25, "ln_p_elec_ind", "treat_eers"),
  get_sunab_path(d98_25, "ln_res_ind_ratio", "treat_eers"),
  get_sunab_path(d98_25, "ln_p_elec_res", "treat_pbf"),
  get_sunab_path(d98_25, "ln_p_elec_ind", "treat_pbf"),
  get_sunab_path(d98_25, "ln_res_ind_ratio", "treat_pbf")
)
write_csv(es_decomp, file.path(out_dir, "hunt5_06_sunab_decomp_paths.csv"))

print(es_decomp %>%
        mutate(col = paste0(gsub("treat_", "", treatment), "_", gsub("ln_", "", outcome)),
               cell = sprintf("%.3f%s", est, case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""))) %>%
        select(rel_t, col, cell) %>%
        pivot_wider(names_from = col, values_from = cell) %>%
        arrange(rel_t),
      n = 20, width = 240)

cat("\n=================================================================\n")
cat("2. SUNAB EVENT-TIME PATHS: UTILITY LABOR SHARE, UTILITY COMP, ELEC REV, NG RATIO, CONSTRUCTION\n")
cat("=================================================================\n")
es_mech <- bind_rows(
  get_sunab_path(d98_24, "ln_util_labshare_rev", "treat_dec_full"),
  get_sunab_path(d98_24, "ln_real_comp_util_pc", "treat_dec_full"),
  get_sunab_path(d98_24, "ln_elec_rev_real_pc", "treat_dec_full"),
  get_sunab_path(d98_24, "ln_util_labshare_rev", "treat_eers"),
  get_sunab_path(d98_24, "ln_util_labshare_rev", "treat_ghg_cap"),
  get_sunab_path(d98_24, "ln_ng_res_ind_ratio", "treat_rps_bind"),
  get_sunab_path(d98_24, "ln_ng_res_ind_ratio", "treat_eers"),
  get_sunab_path(d98_24, "ln_ng_res_ind_ratio", "treat_gas_dec3"),
  get_sunab_path(d98_24, "ln_realgdp_const_pc", "treat_rps_bind")
)
write_csv(es_mech, file.path(out_dir, "hunt5_06_sunab_mech_paths.csv"))

print(es_mech %>%
        mutate(col = paste0(gsub("treat_", "", treatment), "_", gsub("ln_", "", outcome)),
               cell = sprintf("%.3f%s", est, case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""))) %>%
        select(rel_t, col, cell) %>%
        pivot_wider(names_from = col, values_from = cell) %>%
        arrange(rel_t),
      n = 20, width = 260)

cat("\n=================================================================\n")
cat("3. SALES VOLUME MECHANISM: SECTORAL ELECTRICITY CONSUMPTION (1998-2024)\n")
cat("=================================================================\n")
sales_res <- map_dfr(c("ln_es_res_pc", "ln_es_com_pc", "ln_es_ind_pc", "ln_es_tot_pc", "sh_es_res", "sh_es_ind"), function(y) {
  map_dfr(c("irt_audited_2026_lag1", "rps_bind_any_lag1", "x_eers_lag1", "eers_any_lag1",
            "elec_decoupl_full_lag1", "environment_ghg_cap_audited_lag1"), function(x) {
    d <- d98_24 %>% filter(!is.na(.data[[y]]), !is.na(.data[[x]]))
    m <- feols(as.formula(paste0(y, " ~ ", x, " | abb + year")), data = d, cluster = ~abb)
    ct <- coeftable(m)
    tibble(outcome = y, policy = x, beta = ct[x, 1], se = ct[x, 2], p_val = ct[x, 4])
  })
})
write_csv(sales_res, file.path(out_dir, "hunt5_06_sales_volume_mech.csv"))
print(sales_res %>%
        mutate(cell = sprintf("%.4f%s (p=%.3f)", beta,
                              case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""), p_val)) %>%
        select(policy, outcome, cell) %>%
        pivot_wider(names_from = outcome, values_from = cell),
      width = 240)

cat("\n=================================================================\n")
cat("4. MANUFACTURING LABOR SHARE CHECK: REAL COMP vs REAL GDP & DROPPING TECH STATES (CA, OR, WA, MA)\n")
cat("=================================================================\n")
mfg_chk <- map_dfr(c("irt_audited_2026_lag1", "x_eers_lag1", "environment_ghg_cap_audited_lag1", "elec_decoupl_full_lag1"), function(x) {
  m_comp <- feols(as.formula(paste0("ln_real_comp_mfg_pc ~ ", x, " | abb + year")), data = d98_24, cluster = ~abb)
  m_gdp  <- feols(as.formula(paste0("ln_realgdp_mfg_pc ~ ", x, " | abb + year")), data = d98_24, cluster = ~abb)
  m_ls   <- feols(as.formula(paste0("ln_mfg_labshare_gdp ~ ", x, " | abb + year")), data = d98_24, cluster = ~abb)
  m_ls_nt <- feols(as.formula(paste0("ln_mfg_labshare_gdp ~ ", x, " | abb + year")),
                   data = d98_24 %>% filter(!(abb %in% c("CA", "OR", "WA", "MA"))), cluster = ~abb)
  tibble(policy = x,
         b_comp = coef(m_comp)[x], p_comp = coeftable(m_comp)[x, 4],
         b_gdp  = coef(m_gdp)[x],  p_gdp  = coeftable(m_gdp)[x, 4],
         b_ls   = coef(m_ls)[x],   p_ls   = coeftable(m_ls)[x, 4],
         b_ls_noTech = coef(m_ls_nt)[x], p_ls_noTech = coeftable(m_ls_nt)[x, 4])
})
print(mfg_chk, width = 200)

cat("\n=================================================================\n")
cat("5. JACKKNIFE ON UTILITY LABOR SHARE (ln_util_labshare_rev) & JOINT RPS+EERS HORSE-RACE\n")
cat("=================================================================\n")
jk_u <- map_dfr(c("irt_audited_2026_lag1", "elec_decoupl_full_lag1", "x_eers_lag1", "environment_ghg_cap_audited_lag1"), function(x) {
  map_dfr(unique(d98_24$abb), function(st) {
    d <- d98_24 %>% filter(abb != st, !is.na(ln_util_labshare_rev), !is.na(.data[[x]]))
    m <- feols(as.formula(paste0("ln_util_labshare_rev ~ ", x, " | abb + year")), data = d, cluster = ~abb)
    ct <- coeftable(m)
    tibble(policy = x, dropped = st, beta = ct[x, 1], p_val = ct[x, 4])
  })
})
print(jk_u %>% group_by(policy) %>%
        summarise(min_b = min(beta), min_st = dropped[which.min(beta)],
                  max_b = max(beta), max_p = max(p_val), max_p_st = dropped[which.max(p_val)],
                  pct_p05 = 100 * mean(p_val < 0.05), .groups = "drop"),
      width = 180)
write_csv(jk_u, file.path(out_dir, "hunt5_06_util_labshare_jackknife.csv"))

# Joint RPS + EERS test on ln_res_ind_ratio and p_elec_res_minus_ind (1998-2025)
m_re1 <- feols(ln_res_ind_ratio ~ rps_bind_any_lag1 + eers_any_lag1 | abb + year, data = d98_25, cluster = ~abb)
m_re2 <- feols(ln_res_ind_ratio ~ rps_bind_any_lag1 + x_eers_lag1 | abb + year, data = d98_25, cluster = ~abb)
m_re3 <- feols(p_elec_res_minus_ind ~ rps_bind_any_lag1 + eers_any_lag1 | abb + year, data = d98_25, cluster = ~abb)
m_re4 <- feols(ln_res_ind_ratio ~ rps_bind_any_lag1 + x_eers_lag1 + environment_ghg_cap_audited_lag1 +
                 elec_decoupl_full_lag1 + pbf_lag1 | abb + year, data = d98_25, cluster = ~abb)
cat("\n--- JOINT RPS + EERS ON ln_res_ind_ratio & WEDGE (1998-2025) ---\n")
print(etable(m_re1, m_re2, m_re3, m_re4, headers = c("Ratio:RPS+EERS_any", "Ratio:RPS+xEERS", "Wedge:RPS+EERS", "Ratio:All5")))
