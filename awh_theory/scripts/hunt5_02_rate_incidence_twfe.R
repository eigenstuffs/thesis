#!/usr/bin/env Rscript
# hunt5_02_rate_incidence_twfe.R
# PART 1: Olsonian Rate Incidence, Deregulation Mechanism, Cross-Fuel Electricity vs Gas Check, & Long-Run Structural Shift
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

# IMMEDIATE QUARANTINE FILTER
df <- readRDS(file.path(base_dir, "data/theory_panel_1998_2026.rds")) %>%
  filter(split == "discovery") %>%
  arrange(abb, year)
stopifnot(length(unique(df$abb)) == 35, all(df$split == "discovery"), !("DC" %in% df$abb))

# Construct lagged policy variables and clean rate outcomes
df <- df %>%
  group_by(abb) %>%
  mutate(
    # Real commercial electricity price (deflated identically to res/ind using cpi_deflator_to_2024)
    electricityprice_com_real2024 = electricityprice_com_nominal * cpi_deflator_to_2024,
    ln_p_elec_com = ifelse(electricityprice_com_real2024 > 0, log(electricityprice_com_real2024), NA_real_),
    # Real absolute cents/kWh spread (Res - Ind)
    p_elec_res_minus_ind = electricityprice_res_real2024 - electricityprice_ind_real2024,
    # Natural gas real prices & Res/Ind ratio (strictly requiring > 0 to avoid AK 2007-2012 zeros!)
    ng_res_real2024 = ifelse(seds_NGRCD > 0, seds_NGRCD * cpi_deflator_to_2024, NA_real_),
    ng_ind_real2024 = ifelse(seds_NGICD > 0, seds_NGICD * cpi_deflator_to_2024, NA_real_),
    ln_p_ng_res = ifelse(ng_res_real2024 > 0, log(ng_res_real2024), NA_real_),
    ln_p_ng_ind = ifelse(ng_ind_real2024 > 0, log(ng_ind_real2024), NA_real_),
    ln_ng_res_ind_ratio = ifelse(seds_NGRCD > 0 & seds_NGICD > 0, log(seds_NGRCD / seds_NGICD), NA_real_),
    ng_res_minus_ind = ifelse(!is.na(ng_res_real2024) & !is.na(ng_ind_real2024), ng_res_real2024 - ng_ind_real2024, NA_real_),

    # Additional 1-year lags for instruments that don't have pre-built _lag1
    w4_elec_decoupl_lag1 = dplyr::lag(w4_electric_decoupling_21, 1),
    elec_decoupl_full_lag1 = as.integer(w4_elec_decoupl_lag1 == 3),
    elec_decoupl_ge2_lag1  = as.integer(w4_elec_decoupl_lag1 >= 2),
    elec_decoupl_any_lag1  = as.integer(w4_elec_decoupl_lag1 >= 1),
    elec_decoupl_lram_lag1 = as.integer(w4_elec_decoupl_lag1 == 2),

    w4_gas_decoupl_lag1  = dplyr::lag(w4_gas_decoupling_21, 1),
    gas_decoupl_full_lag1 = as.integer(w4_gas_decoupl_lag1 == 3),
    gas_decoupl_any_lag1  = as.integer(w4_gas_decoupl_lag1 >= 1),

    pbf_lag1 = dplyr::lag(environment_publicbenefit_funds_21, 1),
    is_100_ces_lag1 = dplyr::lag(is_100_ces, 1),
    rps_bind_any_lag1 = as.integer(x_rps_binding_audited_lag1 > 0),
    eers_any_lag1 = as.integer(x_eers_lag1 > 0),
    rps_exempt_share_lag1 = dplyr::lag(rps_exempt_load_share, 1),
    net_billing_lag1 = dplyr::lag(net_billing_shifted, 1)
  ) %>%
  ungroup()

# Verify commercial deflator matches res deflator
chk_def <- df %>% filter(year <= 2025) %>%
  mutate(diff_res = abs(electricityprice_res_nominal * cpi_deflator_to_2024 - electricityprice_res_real2024))
cat(sprintf("Check cpi_deflator_to_2024 max error vs electricityprice_res_real2024: %.2e\n",
            max(chk_def$diff_res, na.rm = TRUE)))

# Helper function for clean State+Year TWFE
run_twfe <- function(data, yvar, xvar, sample_label, extra_rhs = NULL) {
  d <- data %>% filter(!is.na(.data[[yvar]]), !is.na(.data[[xvar]]))
  if (!is.null(extra_rhs)) {
    for (ev in extra_rhs) d <- d %>% filter(!is.na(.data[[ev]]))
  }
  if (nrow(d) < 30 || length(unique(d[[xvar]])) < 2) return(NULL)
  rhs <- if (is.null(extra_rhs)) xvar else paste(c(xvar, extra_rhs), collapse = " + ")
  fml <- as.formula(paste0(yvar, " ~ ", rhs, " | abb + year"))
  m <- tryCatch(feols(fml, data = d, cluster = ~abb), error = function(e) NULL)
  if (is.null(m)) return(NULL)
  ct <- coeftable(m)
  if (!(xvar %in% rownames(ct))) return(NULL)
  sd_x <- sd(d[[xvar]], na.rm = TRUE)
  tibble(
    sample = sample_label,
    outcome = yvar,
    policy = xvar,
    n_obs = nobs(m),
    n_states = length(unique(d$abb)),
    beta = ct[xvar, "Estimate"],
    se = ct[xvar, "Std. Error"],
    t_stat = ct[xvar, "t value"],
    p_val = ct[xvar, "Pr(>|t|)"],
    sd_x = sd_x,
    beta_1sd = ct[xvar, "Estimate"] * sd_x,
    r2_within = fitstat(m, "wr2")[[1]]
  )
}

# ==============================================================================
# 1A. BATTERY OF ALL MAJOR POLICY INSTRUMENTS ON ELECTRICITY RATES (1998-2025 & 2000-2025)
# ==============================================================================
policies <- c(
  "irt_audited_2026_lag1",
  "policy_zscore_binding_lag1",
  "policy_count_elec_binding_lag1",
  "policy_count_binding_lag1",
  "x_rps_binding_audited_lag1",
  "rps_bind_any_lag1",
  "lbnl_rps_effective_target_pct_lag1",
  "lbnl_rps_cost_pct_bill_lag1",
  "environment_ghg_cap_audited_lag1",
  "x_eers_lag1",
  "eers_any_lag1",
  "w4_elec_decoupl_lag1",
  "elec_decoupl_full_lag1",
  "elec_decoupl_lram_lag1",
  "elec_decoupl_ge2_lag1",
  "pbf_lag1",
  "is_100_ces_lag1",
  "net_billing_lag1"
)

elec_outcomes <- c("ln_p_elec_res", "ln_p_elec_ind", "ln_p_elec_com", "ln_res_ind_ratio", "p_elec_res_minus_ind")

d_98_25 <- df %>% filter(year >= 1998, year <= 2025)
d_00_25 <- df %>% filter(year >= 2000, year <= 2025)

res_1a <- bind_rows(
  map_dfr(elec_outcomes, function(y) map_dfr(policies, function(x) run_twfe(d_98_25, y, x, "1998-2025"))),
  map_dfr(elec_outcomes, function(y) map_dfr(policies, function(x) run_twfe(d_00_25, y, x, "2000-2025")))
)
write_csv(res_1a, file.path(out_dir, "hunt5_02_elec_twfe_all.csv"))

cat("\n=================================================================\n")
cat("1A. CLEAN STATE + YEAR FE: ALL POLICIES ON RES, IND, RATIO, WEDGE (1998-2025)\n")
cat("=================================================================\n")
tab_1a <- res_1a %>%
  filter(sample == "1998-2025", outcome %in% c("ln_p_elec_res", "ln_p_elec_ind", "ln_res_ind_ratio", "p_elec_res_minus_ind")) %>%
  mutate(sig = case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
         cell = sprintf("%.4f%s (%.4f, p=%.3f)", beta, sig, se, p_val)) %>%
  select(policy, outcome, cell) %>%
  pivot_wider(names_from = outcome, values_from = cell)
print(tab_1a, n = 30, width = 220)

cat("\n--- SAME FOR 2000-2025 ---\n")
tab_1a_00 <- res_1a %>%
  filter(sample == "2000-2025", outcome %in% c("ln_p_elec_res", "ln_p_elec_ind", "ln_res_ind_ratio", "p_elec_res_minus_ind")) %>%
  mutate(sig = case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
         cell = sprintf("%.4f%s (%.4f, p=%.3f)", beta, sig, se, p_val)) %>%
  select(policy, outcome, cell) %>%
  pivot_wider(names_from = outcome, values_from = cell)
print(tab_1a_00, n = 30, width = 220)

# ==============================================================================
# 1B. INSTITUTIONAL MECHANISM: REGULATED PUC (EverDereg==0) vs DEREGULATED (EverDereg==1)
# ==============================================================================
# Both: (i) split-sample (allows market-specific year shocks!), and (ii) pooled interaction (common year FE)
res_1b_split <- bind_rows(
  map_dfr(c("ln_p_elec_res", "ln_p_elec_ind", "ln_res_ind_ratio", "p_elec_res_minus_ind"), function(y) {
    map_dfr(policies, function(x) {
      bind_rows(
        run_twfe(d_98_25 %>% filter(EverDeregulated == 0), y, x, "Regulated_98_25"),
        run_twfe(d_98_25 %>% filter(EverDeregulated == 1), y, x, "Deregulated_98_25"),
        run_twfe(d_00_25 %>% filter(EverDeregulated == 0), y, x, "Regulated_00_25"),
        run_twfe(d_00_25 %>% filter(EverDeregulated == 1), y, x, "Deregulated_00_25")
      )
    })
  })
)
write_csv(res_1b_split, file.path(out_dir, "hunt5_02_dereg_split_twfe.csv"))

# Pooled interaction with common year FE: Y ~ X + X:EverDeregulated | abb + year
run_inter <- function(data, yvar, xvar, sample_label) {
  d <- data %>% filter(!is.na(.data[[yvar]]), !is.na(.data[[xvar]]), !is.na(EverDeregulated))
  if (nrow(d) < 30) return(NULL)
  fml <- as.formula(paste0(yvar, " ~ ", xvar, " + ", xvar, ":EverDeregulated | abb + year"))
  m <- tryCatch(feols(fml, data = d, cluster = ~abb), error = function(e) NULL)
  if (is.null(m)) return(NULL)
  ct <- coeftable(m)
  int_name <- paste0(xvar, ":EverDeregulated")
  if (!(xvar %in% rownames(ct)) || !(int_name %in% rownames(ct))) return(NULL)
  # Also compute Deregulated linear combination = beta_reg + beta_int
  V <- vcov(m)
  b_reg <- ct[xvar, "Estimate"]
  se_reg <- ct[xvar, "Std. Error"]
  p_reg <- ct[xvar, "Pr(>|t|)"]
  b_int <- ct[int_name, "Estimate"]
  se_int <- ct[int_name, "Std. Error"]
  p_int <- ct[int_name, "Pr(>|t|)"]
  b_dereg <- b_reg + b_int
  se_dereg <- sqrt(V[xvar, xvar] + V[int_name, int_name] + 2 * V[xvar, int_name])
  p_dereg <- 2 * pt(-abs(b_dereg / se_dereg), df = length(unique(d$abb)) - 1)
  tibble(
    sample = sample_label, outcome = yvar, policy = xvar, n_obs = nobs(m),
    b_reg = b_reg, se_reg = se_reg, p_reg = p_reg,
    b_dereg = b_dereg, se_dereg = se_dereg, p_dereg = p_dereg,
    b_diff_dereg_minus_reg = b_int, se_diff = se_int, p_diff = p_int
  )
}

res_1b_inter <- map_dfr(c("ln_p_elec_res", "ln_p_elec_ind", "ln_res_ind_ratio", "p_elec_res_minus_ind"), function(y) {
  map_dfr(policies, function(x) {
    bind_rows(
      run_inter(d_98_25, y, x, "1998-2025"),
      run_inter(d_00_25, y, x, "2000-2025")
    )
  })
})
write_csv(res_1b_inter, file.path(out_dir, "hunt5_02_dereg_interaction_twfe.csv"))

cat("\n=================================================================\n")
cat("1B. MECHANISM: REGULATED PUC vs DEREGULATED ON ln_res_ind_ratio (SPLIT SAMPLE, 1998-2025)\n")
cat("=================================================================\n")
tab_1b_split <- res_1b_split %>%
  filter(sample %in% c("Regulated_98_25", "Deregulated_98_25"), outcome %in% c("ln_p_elec_res", "ln_p_elec_ind", "ln_res_ind_ratio")) %>%
  mutate(sig = case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
         cell = sprintf("%.4f%s (p=%.3f)", beta, sig, p_val),
         col = paste0(gsub("_98_25", "", sample), "_", gsub("ln_", "", outcome))) %>%
  select(policy, col, cell) %>%
  pivot_wider(names_from = col, values_from = cell)
print(tab_1b_split, n = 25, width = 240)

cat("\n--- POOLED INTERACTION TEST (EverDereg x Policy, common year FE, 1998-2025) on ln_res_ind_ratio ---\n")
print(res_1b_inter %>%
        filter(sample == "1998-2025", outcome == "ln_res_ind_ratio") %>%
        select(policy, b_reg, p_reg, b_dereg, p_dereg, b_diff_dereg_minus_reg, p_diff),
      n = 25, width = 200)

# ==============================================================================
# 1C. CROSS-FUEL PLACEBO / DOUBLE-DISSOCIATION: ELECTRICITY vs NATURAL GAS (1998-2024)
# ==============================================================================
d_98_24 <- df %>% filter(year >= 1998, year <= 2024)
cross_policies <- c(
  "irt_audited_2026_lag1", "policy_zscore_binding_lag1", "policy_count_elec_binding_lag1",
  "x_rps_binding_audited_lag1", "lbnl_rps_effective_target_pct_lag1", "environment_ghg_cap_audited_lag1",
  "x_eers_lag1", "eers_any_lag1",
  "w4_elec_decoupl_lag1", "elec_decoupl_full_lag1", "elec_decoupl_lram_lag1",
  "w4_gas_decoupl_lag1", "gas_decoupl_full_lag1",
  "pbf_lag1"
)
cross_outcomes <- c("ln_res_ind_ratio", "ln_ng_res_ind_ratio", "ln_p_ng_res", "ln_p_ng_ind", "ng_res_minus_ind")

res_1c <- map_dfr(cross_outcomes, function(y) {
  map_dfr(cross_policies, function(x) {
    bind_rows(
      run_twfe(d_98_24, y, x, "All35_98_24"),
      run_twfe(d_98_24 %>% filter(EverDeregulated == 0), y, x, "Regulated_98_24"),
      run_twfe(d_98_24 %>% filter(EverDeregulated == 1), y, x, "Deregulated_98_24")
    )
  })
})
write_csv(res_1c, file.path(out_dir, "hunt5_02_crossfuel_elec_vs_gas.csv"))

cat("\n=================================================================\n")
cat("1C. CROSS-FUEL CHECK (1998-2024, ALL 35): ELECTRICITY vs NATURAL GAS Res/Ind RATIO\n")
cat("=================================================================\n")
tab_1c <- res_1c %>%
  filter(sample == "All35_98_24", outcome %in% c("ln_res_ind_ratio", "ln_ng_res_ind_ratio", "ln_p_ng_res", "ln_p_ng_ind")) %>%
  mutate(sig = case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
         cell = sprintf("%.4f%s (%.4f, p=%.3f)", beta, sig, se, p_val)) %>%
  select(policy, outcome, cell) %>%
  pivot_wider(names_from = outcome, values_from = cell)
print(tab_1c, n = 25, width = 220)

# Simultaneous horse-race: electric decoupling + gas decoupling + EERS + RPS + GHG cap + PBF
cat("\n--- SIMULTANEOUS MULTIVARIATE HORSE-RACE (State + Year FE, 1998-2024) ---\n")
m_elec_hr <- feols(ln_res_ind_ratio ~ x_rps_binding_audited_lag1 + environment_ghg_cap_audited_lag1 +
                     x_eers_lag1 + elec_decoupl_full_lag1 + elec_decoupl_lram_lag1 + gas_decoupl_full_lag1 +
                     pbf_lag1 | abb + year, data = d_98_24, cluster = ~abb)
m_gas_hr  <- feols(ln_ng_res_ind_ratio ~ x_rps_binding_audited_lag1 + environment_ghg_cap_audited_lag1 +
                     x_eers_lag1 + elec_decoupl_full_lag1 + elec_decoupl_lram_lag1 + gas_decoupl_full_lag1 +
                     pbf_lag1 | abb + year, data = d_98_24, cluster = ~abb)
m_res_hr  <- feols(ln_p_elec_res ~ x_rps_binding_audited_lag1 + environment_ghg_cap_audited_lag1 +
                     x_eers_lag1 + elec_decoupl_full_lag1 + elec_decoupl_lram_lag1 + gas_decoupl_full_lag1 +
                     pbf_lag1 | abb + year, data = d_98_24, cluster = ~abb)
m_ind_hr  <- feols(ln_p_elec_ind ~ x_rps_binding_audited_lag1 + environment_ghg_cap_audited_lag1 +
                     x_eers_lag1 + elec_decoupl_full_lag1 + elec_decoupl_lram_lag1 + gas_decoupl_full_lag1 +
                     pbf_lag1 | abb + year, data = d_98_24, cluster = ~abb)
print(etable(m_res_hr, m_ind_hr, m_elec_hr, m_gas_hr,
             headers = c("ln_P_Res", "ln_P_Ind", "ln_Elec_Ratio", "ln_Gas_Ratio")))

# Also run the horse-race split by Regulated vs Deregulated (1998-2025 for electricity)
m_hr_reg <- feols(ln_res_ind_ratio ~ x_rps_binding_audited_lag1 + environment_ghg_cap_audited_lag1 +
                    x_eers_lag1 + elec_decoupl_full_lag1 + elec_decoupl_lram_lag1 + pbf_lag1 | abb + year,
                  data = d_98_25 %>% filter(EverDeregulated == 0), cluster = ~abb)
m_hr_der <- feols(ln_res_ind_ratio ~ x_rps_binding_audited_lag1 + environment_ghg_cap_audited_lag1 +
                    x_eers_lag1 + elec_decoupl_full_lag1 + elec_decoupl_lram_lag1 + pbf_lag1 | abb + year,
                  data = d_98_25 %>% filter(EverDeregulated == 1), cluster = ~abb)
cat("\n--- HORSE-RACE ON ln_res_ind_ratio SPLIT BY REGULATED vs DEREGULATED (1998-2025) ---\n")
print(etable(m_hr_reg, m_hr_der, headers = c("Regulated_PUC (N=24)", "Deregulated (N=11)")))

# ==============================================================================
# 1D. LONG-RUN STRUCTURAL SHIFT (1998 -> 2025 LONG-DIFFERENCE CROSS-SECTION, N = 35)
# ==============================================================================
cat("\n=================================================================\n")
cat("1D. LONG-RUN STRUCTURAL SHIFT: 1998 -> 2025 LONG DIFFERENCES (N = 35)\n")
cat("=================================================================\n")
ld <- df %>%
  filter(year %in% c(1998, 2000, 2010, 2025)) %>%
  group_by(abb) %>%
  summarise(
    EverDereg = first(EverDeregulated),
    d_ln_p_res_98_25 = ln_p_elec_res[year == 2025] - ln_p_elec_res[year == 1998],
    d_ln_p_ind_98_25 = ln_p_elec_ind[year == 2025] - ln_p_elec_ind[year == 1998],
    d_ln_ratio_98_25 = ln_res_ind_ratio[year == 2025] - ln_res_ind_ratio[year == 1998],
    d_wedge_98_25    = p_elec_res_minus_ind[year == 2025] - p_elec_res_minus_ind[year == 1998],
    d_ln_ratio_10_25 = ln_res_ind_ratio[year == 2025] - ln_res_ind_ratio[year == 2010],
    d_irt_98_25      = irt_audited_2026[year == 2025] - irt_audited_2026[year == 1998],
    d_polz_98_25     = policy_zscore_binding[year == 2025] - policy_zscore_binding[year == 1998],
    d_rps_98_25      = x_rps_binding_audited[year == 2025] - x_rps_binding_audited[year == 1998],
    d_eers_98_25     = coalesce(x_eers[year == 2025], 1.6) - x_eers[year == 1998], # note CA NA in 2025 -> check separately without imputation!
    ever_eers        = as.integer(any(x_eers > 0, na.rm = TRUE)),
    ever_ghg_cap     = as.integer(any(environment_ghg_cap_audited > 0, na.rm = TRUE)),
    d_decoupl_full   = as.integer(w4_electric_decoupling_21[year == 2025] == 3) - as.integer(w4_electric_decoupling_21[year == 1998] == 3),
    .groups = "drop"
  )

ld_res <- map_dfr(c("d_ln_p_res_98_25", "d_ln_p_ind_98_25", "d_ln_ratio_98_25", "d_wedge_98_25", "d_ln_ratio_10_25"), function(y) {
  map_dfr(c("d_irt_98_25", "d_polz_98_25", "d_rps_98_25", "ever_eers", "ever_ghg_cap", "d_decoupl_full"), function(x) {
    m <- feols(as.formula(paste0(y, " ~ ", x)), data = ld, vcov = "HC1")
    ct <- coeftable(m)
    tibble(outcome = y, predictor = x, beta = ct[x, 1], se = ct[x, 2], p_val = ct[x, 4], r2 = r2(m, "r2")[[1]])
  })
})
write_csv(ld_res, file.path(out_dir, "hunt5_02_longdiff_98_25.csv"))
print(ld_res %>% filter(outcome %in% c("d_ln_p_res_98_25", "d_ln_p_ind_98_25", "d_ln_ratio_98_25", "d_wedge_98_25")) %>%
        mutate(sig = case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
               cell = sprintf("%.4f%s (p=%.3f)", beta, sig, p_val)) %>%
        select(predictor, outcome, cell) %>%
        pivot_wider(names_from = outcome, values_from = cell),
      width = 200)
