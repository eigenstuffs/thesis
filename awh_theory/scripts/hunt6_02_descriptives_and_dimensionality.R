#!/usr/bin/env Rscript
# hunt6_02_descriptives_and_dimensionality.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery").
# Phase 1: Comprehensive Policy Descriptives + Latent Dimensionality Audit (1998-2026)
#   - Full policy inventory, variance decomposition (between vs within-state), missingness
#   - PCA + Horn's Parallel Analysis (500 perms) + MLE EFA (varimax & promax)
#   - Pooled 1998-2026, Non-redundant policy set, Spearman rank PCA, By-Era (98-08, 09-19, 20-26),
#     Pure Cross-Sections (2005, 2012, 2020, 2026), Within-State (State+Year Demeaned),
#     and 2020-2026 Extended Instrument + Backlash set.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
})

set.seed(20260606)

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory"
out_dir  <- file.path(base_dir, "outputs")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# STRICT QUARANTINE LOAD
raw_panel <- readRDS(file.path(base_dir, "data/theory_panel_1998_2026.rds"))
df <- raw_panel %>% filter(split == "discovery")
rm(raw_panel)

stopifnot(
  n_distinct(df$abb) == 35,
  all(df$split == "discovery"),
  !("DC" %in% df$abb),
  nrow(df) == 1015
)

cat("=== QUARANTINE CHECK PASSED: N=1015 (35 Discovery states x 29 years) ===\n\n")

# Clean policy aliases for transparent analysis
# Note: Check NA structure of environment_CA_car_emissions_standards_21 (1998-2001 NA -> Pavley enacted 2002)
# and x_eers (4 NAs -> check which state-years!)
cat("--- Inspecting NAs in audited policy items (Discovery 35) ---\n")
na_check_vars <- c(
  "climate_action_plan_state_initiated", "community_solar",
  "environment_CA_car_emissions_standards_21", "environment_ghg_cap_audited",
  "gas_preemption_audited", "environment_publicbenefit_funds_21",
  "fgd_21", "ghg_standards_audited", "netmeter_yearadopted_21",
  "pace_21", "public_building_standards_audited", "w_complete_streets_21",
  "w_ee_21", "w_Environment_Solar_TaxCredit_21", "w_environment_state_nepas_21",
  "w_gg_rr_21", "w_ghg_targets_audited", "w_low_income_ee_21", "w_mgpo_21",
  "w4_electric_decoupling_21", "w4_rps_audited", "w4_gas_decoupling_21",
  "x_eers", "x_rps_binding_audited", "z_gasoline_tax_real_cpi",
  "acc2_zev_mandate", "acc2_state_pause_2526", "net_billing_shifted", "is_100_ces"
)

for (v in na_check_vars) {
  n_na <- sum(is.na(df[[v]]))
  if (n_na > 0) {
    sub <- df %>% filter(is.na(.data[[v]])) %>% summarise(n = n(), states = paste(unique(abb), collapse=","), yrs = paste(range(year), collapse="-"))
    cat(sprintf("  %-42s: %d NAs (states: %s | yrs: %s)\n", v, sub$n, sub$states, sub$yrs))
  }
}

# Inspect CA x_eers values around 2020-2026 to understand those 4 NAs
cat("\nInspecting x_eers NAs:\n")
print(df %>% filter(is.na(x_eers)) %>% select(abb, year, w_ee_21, x_eers))
cat("Inspecting CA x_eers 2018-2026:\n")
print(df %>% filter(abb == "CA", year >= 2018) %>% select(abb, year, w_ee_21, x_eers))

# Create clean analysis variables (preserving raw NAs AND creating clean zero-filled pre-2002 CA car standard)
# Note: For x_eers, CA switched to TSB (Total System Benefit) in 2023-2026 so % energy savings is NA;
# we keep raw x_eers as-is (and for complete-matrix PCA we carry forward CA's last valid x_eers ONLY as sensitivity,
# while also running the non-redundant set using w_ee_21 which has 0 NAs!).
df <- df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    ca_car_std_clean = ifelse(year < 2002 & is.na(environment_CA_car_emissions_standards_21), 0,
                              environment_CA_car_emissions_standards_21),
    x_eers_ffill = ifelse(is.na(x_eers) & w_ee_21 == 2,
                          zoo::na.locf(x_eers, na.rm = FALSE), x_eers)
  ) %>%
  ungroup()

# Check if zoo exists; fallback if not
if (!requireNamespace("zoo", quietly = TRUE)) {
  df <- df %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    tidyr::fill(x_eers_ffill, .direction = "down") %>%
    ungroup()
}

# Wait: make sure x_eers_ffill was created cleanly without zoo dependency
df <- df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(x_eers_ffill = x_eers) %>%
  tidyr::fill(x_eers_ffill, .direction = "down") %>%
  ungroup()

# -------------------------------------------------------------------------
# 1. FULL POLICY DESCRIPTIVES & VARIANCE DECOMPOSITION (DISCOVERY 35)
# -------------------------------------------------------------------------
pol_meta <- tribble(
  ~var, ~short_name, ~type, ~theory_group,
  "w4_rps_audited",                   "RPS_Ordinal",        "ord4", "Hidden_Utility",
  "x_rps_binding_audited",            "RPS_Target_Pct",     "cont", "Hidden_Utility",
  "w_ee_21",                          "EERS_Ordinal",       "ord3", "Hidden_Utility",
  "x_eers_ffill",                     "EERS_Target_Pct",    "cont", "Hidden_Utility",
  "w4_electric_decoupling_21",        "Elec_Decoupling",    "ord4", "Hidden_Utility",
  "w4_gas_decoupling_21",             "Gas_Decoupling",     "ord4", "Hidden_Utility",
  "environment_publicbenefit_funds_21","PBF",               "bin",  "Hidden_Utility",
  "netmeter_yearadopted_21",          "Net_Metering",       "bin",  "Hidden_Utility",
  "community_solar",                  "Community_Solar",    "bin",  "Hidden_Utility",
  "fgd_21",                           "Fuel_Disclosure",    "bin",  "Hidden_Utility",
  "w_mgpo_21",                        "Green_Power_Opt",    "ord3", "Hidden_Utility",
  "climate_action_plan_state_initiated","Climate_Plan",     "bin",  "Symbolic_Proc",
  "w_ghg_targets_audited",            "GHG_Targets",        "ord3", "Symbolic_Proc",
  "public_building_standards_audited","Pub_Bldg_Std",       "bin",  "Symbolic_Proc",
  "w_complete_streets_21",            "Complete_Streets",   "ord3", "Symbolic_Proc",
  "w_gg_rr_21",                       "GHG_Registry",       "ord3", "Symbolic_Proc",
  "w_environment_state_nepas_21",     "State_NEPA",         "ord3", "Symbolic_Proc",
  "pace_21",                          "PACE_Financing",     "bin",  "Subsidy_Fin",
  "w_Environment_Solar_TaxCredit_21", "Solar_Tax_Credit",   "ord3", "Subsidy_Fin",
  "w_low_income_ee_21",               "LowInc_EE",          "ord3", "Subsidy_Fin",
  "z_gasoline_tax_real_cpi",          "Gas_Tax_Real",       "cont", "Visible_Price_Cap",
  "environment_ghg_cap_audited",      "GHG_Cap_Pricing",    "bin",  "Visible_Price_Cap",
  "ghg_standards_audited",            "Power_EPS",          "bin",  "Visible_Price_Cap",
  "ca_car_std_clean",                 "CA_Car_Stds",        "bin",  "Visible_Price_Cap",
  "acc2_zev_mandate",                 "ACC2_ZEV_Mandate",   "bin",  "Visible_Price_Cap",
  "is_100_ces",                       "CES_100_Pct",        "bin",  "Modern_Binding",
  "gas_preemption_audited",           "Gas_Preemption",     "bin",  "Backlash_Counter",
  "net_billing_shifted",              "Net_Billing_Shift",  "bin",  "Backlash_Counter",
  "acc2_state_pause_2526",            "ACC2_Pause_2526",    "bin",  "Backlash_Counter"
)

desc_rows <- lapply(seq_len(nrow(pol_meta)), function(i) {
  v <- pol_meta$var[i]
  x <- df[[v]]
  ok <- !is.na(x)
  dsub <- df[ok, ]
  xv <- dsub[[v]]
  # State-level and year-level variance decomposition
  tot_var <- var(xv)
  st_means <- dsub %>% group_by(abb) %>% summarise(m = mean(.data[[v]]), .groups = "drop")
  yr_means <- dsub %>% group_by(year) %>% summarise(m = mean(.data[[v]]), .groups = "drop")
  between_st_var <- var(st_means$m)
  between_yr_var <- var(yr_means$m)
  # Residual variance after State + Year FE
  fe_mod <- tryCatch(feols(as.formula(paste0(v, " ~ 1 | abb + year")), data = dsub), error = function(e) NULL)
  within_twfe_var <- if (!is.null(fe_mod)) var(resid(fe_mod)) else NA_real_

  # State adoption counts (val > 0)
  st_ever <- dsub %>% group_by(abb) %>% summarise(ever = any(.data[[v]] > 0), .groups = "drop") %>% pull(ever) %>% sum()
  st_2005 <- dsub %>% filter(year == 2005) %>% summarise(n = sum(.data[[v]] > 0)) %>% pull(n)
  st_2012 <- dsub %>% filter(year == 2012) %>% summarise(n = sum(.data[[v]] > 0)) %>% pull(n)
  st_2020 <- dsub %>% filter(year == 2020) %>% summarise(n = sum(.data[[v]] > 0)) %>% pull(n)
  st_2026 <- dsub %>% filter(year == 2026) %>% summarise(n = sum(.data[[v]] > 0)) %>% pull(n)
  if (length(st_2026) == 0) st_2026 <- NA_integer_

  # Transitions (positive changes & negative changes / repeals)
  trans <- dsub %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(dx = .data[[v]] - lag(.data[[v]])) %>%
    ungroup()
  n_up   <- sum(trans$dx > 1e-6, na.rm = TRUE)
  n_down <- sum(trans$dx < -1e-6, na.rm = TRUE)

  # Correlation with IRT audited 2026 (pooled & within-2020 & within-2026)
  r_irt_pool <- cor(xv, dsub$irt_audited_2026, use = "complete.obs")
  d20 <- dsub %>% filter(year == 2020)
  r_irt_2020 <- if (nrow(d20) == 35 && sd(d20[[v]]) > 0) cor(d20[[v]], d20$irt_audited_2026) else NA_real_
  d26 <- dsub %>% filter(year == 2026)
  r_irt_2026 <- if (nrow(d26) == 35 && sd(d26[[v]]) > 0) cor(d26[[v]], d26$irt_audited_2026) else NA_real_

  tibble(
    var = v,
    short_name = pol_meta$short_name[i],
    type = pol_meta$type[i],
    theory_group = pol_meta$theory_group[i],
    n_obs = nrow(dsub),
    min_yr = min(dsub$year),
    max_yr = max(dsub$year),
    mean = round(mean(xv), 4),
    sd = round(sd(xv), 4),
    pct_var_between_state = round(100 * between_st_var / tot_var, 1),
    pct_var_between_year  = round(100 * between_yr_var / tot_var, 1),
    pct_var_within_twfe   = round(100 * within_twfe_var / tot_var, 1),
    states_ever_pos = st_ever,
    st_2005 = ifelse(length(st_2005)==0, NA_integer_, st_2005),
    st_2012 = ifelse(length(st_2012)==0, NA_integer_, st_2012),
    st_2020 = ifelse(length(st_2020)==0, NA_integer_, st_2020),
    st_2026 = st_2026,
    n_increases = n_up,
    n_decreases = n_down,
    r_irt_pooled = round(r_irt_pool, 3),
    r_irt_2020   = round(r_irt_2020, 3),
    r_irt_2026   = round(r_irt_2026, 3)
  )
}) %>% bind_rows()

write_csv(desc_rows, file.path(out_dir, "hunt6_02_policy_descriptives.csv"))
cat("\n=== TABLE 1: POLICY DESCRIPTIVES & VARIANCE DECOMPOSITION (DISCOVERY 35) ===\n")
print(desc_rows %>% select(short_name, theory_group, n_obs, states_ever_pos, st_2005, st_2020, st_2026,
                           pct_var_between_state, pct_var_within_twfe, n_increases, n_decreases,
                           r_irt_pooled, r_irt_2020, r_irt_2026), n = 35, width = 180)

# -------------------------------------------------------------------------
# 2. DIMENSIONALITY HELPER: PCA + HORN PARALLEL ANALYSIS + EFA (VARIMAX/PROMAX)
# -------------------------------------------------------------------------
horn_parallel <- function(mat, n_perm = 500, cor_method = "pearson") {
  n <- nrow(mat); p <- ncol(mat)
  R <- cor(mat, method = cor_method)
  obs_eig <- eigen(R, symmetric = TRUE, only.values = TRUE)$values
  perm_eigs <- matrix(NA_real_, nrow = n_perm, ncol = p)
  for (b in seq_len(n_perm)) {
    # Column-wise permutation preserves exact marginal distributions (crucial for binary/ordinal data!)
    m_perm <- apply(mat, 2, sample)
    Rp <- cor(m_perm, method = cor_method)
    perm_eigs[b, ] <- eigen(Rp, symmetric = TRUE, only.values = TRUE)$values
  }
  tibble(
    dim = seq_len(p),
    obs_eig = obs_eig,
    pct_var = 100 * obs_eig / sum(obs_eig),
    cum_pct = 100 * cumsum(obs_eig) / sum(obs_eig),
    pa_mean = colMeans(perm_eigs),
    pa_p95  = apply(perm_eigs, 2, quantile, probs = 0.95),
    retain_kaiser = obs_eig > 1,
    retain_horn95 = obs_eig > apply(perm_eigs, 2, quantile, probs = 0.95)
  )
}

run_dim_suite <- function(data_sub, vars, short_names, label, cor_method = "pearson", n_factors_list = c(2, 3, 4)) {
  # Filter zero-variance columns
  M <- data_sub %>% select(all_of(vars)) %>% as.matrix()
  complete_idx <- complete.cases(M)
  M <- M[complete_idx, , drop = FALSE]
  sds <- apply(M, 2, sd)
  keep <- which(sds > 1e-8)
  if (length(keep) < ncol(M)) {
    cat(sprintf("  [%s] Dropping %d zero-variance items: %s\n",
                label, ncol(M) - length(keep), paste(short_names[-keep], collapse = ", ")))
  }
  M <- M[, keep, drop = FALSE]
  colnames(M) <- short_names[keep]
  
  R <- cor(M, method = cor_method)
  pa <- horn_parallel(M, n_perm = 300, cor_method = cor_method)
  n_kaiser <- sum(pa$retain_kaiser)
  n_horn   <- sum(pa$retain_horn95)
  cat(sprintf("\n=== DIMENSIONALITY SUITE: %s (N=%d, p=%d, method=%s) ===\n", label, nrow(M), ncol(M), cor_method))
  cat(sprintf("  Eigenvalues 1..6: %s\n", paste(round(pa$obs_eig[1:min(6, nrow(pa))], 3), collapse = ", ")))
  cat(sprintf("  %% Var       1..6: %s (Cum 1-3: %.1f%%)\n",
              paste(round(pa$pct_var[1:min(6, nrow(pa))], 1), collapse = "%, "),
              sum(pa$pct_var[1:min(3, nrow(pa))])))
  cat(sprintf("  Ratios: lam1/lam2 = %.2f | lam2/lam3 = %.2f | Kaiser>1: %d dims | Horn PA(95%%): %d dims\n",
              pa$obs_eig[1] / pa$obs_eig[2],
              pa$obs_eig[2] / pa$obs_eig[3],
              n_kaiser, n_horn))
  
  # Unrotated PCA loadings (first 4 PCs)
  eig <- eigen(R, symmetric = TRUE)
  pc_load <- eig$vectors[, 1:min(4, ncol(M))] %*% diag(sqrt(pmax(eig$values[1:min(4, ncol(M))], 0)))
  rownames(pc_load) <- colnames(M)
  colnames(pc_load) <- paste0("PC", seq_len(ncol(pc_load)))
  
  # Varimax & Promax rotated PCA (exact, never suffers Heywood cases on small N=35!)
  res_rot <- list()
  for (k in n_factors_list) {
    if (k >= ncol(M) - 1) next
    L_k <- pc_load[, 1:k, drop = FALSE]
    vm <- varimax(L_k)
    pm <- promax(L_k)
    # Factor correlations for promax: Phi = solve(t(T) %*% T) where rotmat = T
    # Wait: in stats::promax, loadings = L %*% rotmat is the pattern matrix;
    # factor correlation matrix Phi = cov2cor(solve(t(rotmat) %*% rotmat))?
    # Let's check exact formula: if L_rot = L %*% U where U = rotmat (not normalized),
    # wait: stats::promax returns normalized pattern; let's compute factor scores on standardized M
    # and take exact empirical correlation of oblique component scores!
    Z <- scale(M)
    # Exact varimax component scores:
    vm_scores <- Z %*% eig$vectors[, 1:k] %*% diag(1 / sqrt(eig$values[1:k])) %*% vm$rotmat
    # Exact promax oblique scores via regression: S = Z %*% R^{-1} %*% Structure, or Z %*% pinv(t(Pattern))
    pm_L <- unclass(pm$loadings)
    # Compute Phi from promax transformation:
    # In promax, U = pm$rotmat maps varimax-orthogonal basis to oblique pattern: L_pat = L_k %*% U
    # Since L_k is orthogonal (cols of Z_pc have cov I), Z_pc = Z_oblique %*% t(U) => Z_oblique = Z_pc %*% solve(t(U))
    Z_pc <- Z %*% eig$vectors[, 1:k] %*% diag(1 / sqrt(eig$values[1:k]))
    pm_scores <- tryCatch({
      S_raw <- Z_pc %*% solve(t(pm$rotmat))
      scale(S_raw)
    }, error = function(e) NULL)
    phi <- if (!is.null(pm_scores)) cor(pm_scores) else NULL
    
    # Also try MLE EFA (factanal) if N > p + 5 and R is positive definite
    efa_vm <- tryCatch(factanal(covmat = R, factors = k, n.obs = nrow(M), rotation = "varimax"), error = function(e) NULL)
    efa_pm <- tryCatch(factanal(covmat = R, factors = k, n.obs = nrow(M), rotation = "promax"), error = function(e) NULL)
    
    res_rot[[paste0("k", k)]] <- list(
      varimax_load = unclass(vm$loadings),
      promax_load  = pm_L,
      promax_phi   = phi,
      vm_scores    = vm_scores,
      pm_scores    = pm_scores,
      efa_vm       = efa_vm,
      efa_pm       = efa_pm
    )
  }
  
  list(label = label, N = nrow(M), p = ncol(M), pa = pa, R = R, pc_load = pc_load, rot = res_rot)
}

# Define policy sets:
# SET A: All 23 complete-coverage audited policies (1998-2026, zero NAs after pre-2002 ca_car=0 & CA x_eers_ffill)
vars_23 <- c(
  "w4_rps_audited", "x_rps_binding_audited",
  "w_ee_21", "x_eers_ffill",
  "w4_electric_decoupling_21", "w4_gas_decoupling_21",
  "environment_publicbenefit_funds_21", "netmeter_yearadopted_21",
  "community_solar", "fgd_21", "w_mgpo_21",
  "climate_action_plan_state_initiated", "w_ghg_targets_audited",
  "w_complete_streets_21", "w_gg_rr_21", "w_environment_state_nepas_21",
  "pace_21", "w_Environment_Solar_TaxCredit_21",
  "z_gasoline_tax_real_cpi", "environment_ghg_cap_audited",
  "ghg_standards_audited", "ca_car_std_clean",
  "gas_preemption_audited"
)
names_23 <- pol_meta$short_name[match(vars_23, pol_meta$var)]

# SET B: Non-redundant 21 policies (drops duplicate ordinal/continuous RPS & EERS: keeps x_rps_binding_audited & x_eers_ffill!)
vars_21_nonred <- setdiff(vars_23, c("w4_rps_audited", "w_ee_21"))
names_21_nonred <- pol_meta$short_name[match(vars_21_nonred, pol_meta$var)]

# SET C: 2000-2024 24-policy set (adds public_building_standards_audited)
vars_24 <- c(vars_23, "public_building_standards_audited")
names_24 <- pol_meta$short_name[match(vars_24, pol_meta$var)]

# SET D: 2020-2026 Modern Extended set (23 + acc2_zev_mandate + net_billing_shifted + acc2_state_pause_2526 + is_100_ces)
vars_27_mod <- c(vars_23, "acc2_zev_mandate", "net_billing_shifted", "acc2_state_pause_2526", "is_100_ces")
names_27_mod <- pol_meta$short_name[match(vars_27_mod, pol_meta$var)]

# Run suites!
s_pool23   <- run_dim_suite(df, vars_23, names_23, "Pooled_1998_2026_23pol")
s_pool21   <- run_dim_suite(df, vars_21_nonred, names_21_nonred, "Pooled_1998_2026_21nonred")
s_spear21  <- run_dim_suite(df, vars_21_nonred, names_21_nonred, "Pooled_1998_2026_21nonred_Spearman", cor_method = "spearman")
s_2000_24  <- run_dim_suite(df %>% filter(year >= 2000, year <= 2024), vars_24, names_24, "Pooled_2000_2024_24pol")

# By Era
s_era1 <- run_dim_suite(df %>% filter(year >= 1998, year <= 2008), vars_21_nonred, names_21_nonred, "Era1_1998_2008_nonred")
s_era2 <- run_dim_suite(df %>% filter(year >= 2009, year <= 2019), vars_21_nonred, names_21_nonred, "Era2_2009_2019_nonred")
s_era3 <- run_dim_suite(df %>% filter(year >= 2020, year <= 2026), vars_21_nonred, names_21_nonred, "Era3_2020_2026_nonred")
s_era3_ext <- run_dim_suite(df %>% filter(year >= 2020, year <= 2026),
                            setdiff(vars_27_mod, c("w4_rps_audited", "w_ee_21")),
                            pol_meta$short_name[match(setdiff(vars_27_mod, c("w4_rps_audited", "w_ee_21")), pol_meta$var)],
                            "Era3_2020_2026_Extended25")

# Pure Cross-Sections (N = 35 states each!)
s_cs2005 <- run_dim_suite(df %>% filter(year == 2005), vars_21_nonred, names_21_nonred, "CrossSec_2005_N35")
s_cs2012 <- run_dim_suite(df %>% filter(year == 2012), vars_21_nonred, names_21_nonred, "CrossSec_2012_N35")
s_cs2020 <- run_dim_suite(df %>% filter(year == 2020), vars_21_nonred, names_21_nonred, "CrossSec_2020_N35")
s_cs2026 <- run_dim_suite(df %>% filter(year == 2026),
                          setdiff(vars_27_mod, c("w4_rps_audited", "w_ee_21")),
                          pol_meta$short_name[match(setdiff(vars_27_mod, c("w4_rps_audited", "w_ee_21")), pol_meta$var)],
                          "CrossSec_2026_Ext25_N35")

# Year-demeaned (pure cross-sectional pooled across years, removes national diffusion trend!)
df_ydem <- df %>%
  group_by(year) %>%
  mutate(across(all_of(vars_21_nonred), ~ .x - mean(.x, na.rm = TRUE))) %>%
  ungroup()
s_ydem <- run_dim_suite(df_ydem, vars_21_nonred, names_21_nonred, "YearDemeaned_1998_2026_21nonred")

# State + Year demeaned (pure WITHIN-STATE policy change bundling!)
df_twfe <- df %>% select(abb, year, all_of(vars_21_nonred))
for (v in vars_21_nonred) {
  m <- feols(as.formula(paste0(v, " ~ 1 | abb + year")), data = df_twfe)
  df_twfe[[v]] <- as.numeric(resid(m))
}
s_twfe <- run_dim_suite(df_twfe, vars_21_nonred, names_21_nonred, "StateYearDemeaned_1998_2026_21nonred")

# Also State + Year demeaned on 2020-2026 Extended set!
vars_ext25 <- setdiff(vars_27_mod, c("w4_rps_audited", "w_ee_21"))
names_ext25 <- pol_meta$short_name[match(vars_ext25, pol_meta$var)]
df_twfe_2026 <- df %>% filter(year >= 2020) %>% select(abb, year, all_of(vars_ext25))
for (v in vars_ext25) {
  if (sd(df_twfe_2026[[v]], na.rm = TRUE) > 0) {
    m <- feols(as.formula(paste0(v, " ~ 1 | abb + year")), data = df_twfe_2026)
    df_twfe_2026[[v]] <- as.numeric(resid(m))
  }
}
s_twfe_2026 <- run_dim_suite(df_twfe_2026, vars_ext25, names_ext25, "StateYearDemeaned_2020_2026_Ext25")

# -------------------------------------------------------------------------
# 3. SAVE EIGENVALUE SUMMARY & PRINT DETAILED LOADINGS FOR KEY SUITES
# -------------------------------------------------------------------------
all_suites <- list(s_pool23, s_pool21, s_spear21, s_2000_24,
                   s_era1, s_era2, s_era3, s_era3_ext,
                   s_cs2005, s_cs2012, s_cs2020, s_cs2026,
                   s_ydem, s_twfe, s_twfe_2026)

eig_summary <- bind_rows(lapply(all_suites, function(s) {
  pa <- s$pa
  tibble(
    suite = s$label,
    N = s$N,
    p = s$p,
    eig1 = round(pa$obs_eig[1], 3),
    eig2 = round(pa$obs_eig[2], 3),
    eig3 = round(pa$obs_eig[3], 3),
    eig4 = round(pa$obs_eig[4], 3),
    pct1 = round(pa$pct_var[1], 1),
    pct2 = round(pa$pct_var[2], 1),
    pct3 = round(pa$pct_var[3], 1),
    pct4 = round(pa$pct_var[4], 1),
    cum3 = round(sum(pa$pct_var[1:3]), 1),
    ratio_1_2 = round(pa$obs_eig[1] / pa$obs_eig[2], 2),
    ratio_2_3 = round(pa$obs_eig[2] / pa$obs_eig[3], 2),
    kaiser_dims = sum(pa$retain_kaiser),
    horn95_dims = sum(pa$retain_horn95)
  )
}))

write_csv(eig_summary, file.path(out_dir, "hunt6_02_eigenvalue_summary.csv"))
cat("\n=== MASTER EIGENVALUE & HORN PARALLEL ANALYSIS SUMMARY ===\n")
print(eig_summary, n = 20, width = 180)

# Print detailed 3-factor and 4-factor Varimax & Promax loadings for:
# (1) Pooled 21 non-redundant
# (2) State+Year Demeaned 21 non-redundant
# (3) Cross-section 2020 & 2026 Extended
# (4) Era 1 vs Era 2 vs Era 3
print_loadings <- function(suite, k = 3) {
  cat(sprintf("\n--- %s : %d-Factor VARIMAX & PROMAX Loadings ---\n", suite$label, k))
  vm <- round(suite$rot[[paste0("k", k)]]$varimax_load, 3)
  pm <- round(suite$rot[[paste0("k", k)]]$promax_load, 3)
  colnames(vm) <- paste0("VM", 1:k)
  colnames(pm) <- paste0("PM", 1:k)
  out <- cbind(PC1 = round(suite$pc_load[, 1], 3), vm, pm)
  print(out)
  if (!is.null(suite$rot[[paste0("k", k)]]$promax_phi)) {
    cat("Promax oblique factor correlations:\n")
    print(round(suite$rot[[paste0("k", k)]]$promax_phi, 3))
  }
  if (!is.null(suite$rot[[paste0("k", k)]]$efa_vm)) {
    cat(sprintf("MLE EFA (%d factors) chi2=%.1f, p=%.4g, TLI/variance=%.1f%%\n",
                k,
                suite$rot[[paste0("k", k)]]$efa_vm$STATISTIC,
                suite$rot[[paste0("k", k)]]$efa_vm$PVAL,
                100 * sum(colSums(unclass(suite$rot[[paste0("k", k)]]$efa_vm$loadings)^2)) / suite$p))
  }
}

print_loadings(s_pool21, 3)
print_loadings(s_pool21, 4)
print_loadings(s_twfe, 3)
print_loadings(s_twfe, 4)
print_loadings(s_ydem, 3)
print_loadings(s_cs2020, 3)
print_loadings(s_cs2026, 3)
print_loadings(s_era1, 3)
print_loadings(s_era2, 3)
print_loadings(s_era3_ext, 3)

# Save full loadings tables to CSV
save_loadings_csv <- function(suite, k, fname) {
  vm <- as.data.frame(round(suite$rot[[paste0("k", k)]]$varimax_load, 4))
  pm <- as.data.frame(round(suite$rot[[paste0("k", k)]]$promax_load, 4))
  names(vm) <- paste0("VM", 1:k)
  names(pm) <- paste0("PM", 1:k)
  tbl <- tibble(policy = rownames(suite$pc_load), PC1 = round(suite$pc_load[, 1], 4)) %>%
    bind_cols(vm, pm)
  write_csv(tbl, file.path(out_dir, fname))
}

save_loadings_csv(s_pool21, 3, "hunt6_02_loadings_pooled21_k3.csv")
save_loadings_csv(s_pool21, 4, "hunt6_02_loadings_pooled21_k4.csv")
save_loadings_csv(s_twfe,   3, "hunt6_02_loadings_twfe21_k3.csv")
save_loadings_csv(s_twfe,   4, "hunt6_02_loadings_twfe21_k4.csv")
save_loadings_csv(s_cs2026, 3, "hunt6_02_loadings_cs2026_ext25_k3.csv")

cat("\nDONE: hunt6_02_descriptives_and_dimensionality.R completed.\n")
