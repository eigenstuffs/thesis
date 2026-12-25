#!/usr/bin/env Rscript
# ==============================================================================
# HOSTILE REVIEWER 2 — KILL-TEST BRANCH W4
#   W4a: Cultural-Symbolic vs. Economic-Binding 2x2 Double Dissociation,
#        4x IRT Discrimination Distortion, & Partisan Symbolic-vs-Utility Wedge
#   W4b: Mildenberger's Public-vs-Manufacturing Union Split (UnifiedRep x Unions)
#   W4c: Senate Democratic Caucus Skewness (Dem_Skew_S -> climate_irt)
#
# Unlocks: Holdout A (10 unseen states: AZ, DE, HI, MS, NH, NY, OH, OR, SC, WI),
#          Holdout B (2017-2020), Full 50 states (1998-2020), & 107 Border Pairs.
# All z-scores anchored strictly to Discovery (40 states, 1998-2016) to prevent
# holdout leakage and guarantee exact apples-to-apples scale comparison.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999, width = 190)
setFixest_notes(FALSE)

# Paths
data_path   <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds"
border_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/state_borders.csv"
disc_path   <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication/policy_index_outputs/state_climate_policy_liberalism_discrimination.RDS"
post_path   <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication/policy_index_outputs/state_climate_policy_liberalism_posterior_sample.RDS"
out_dir     <- "awh/outputs"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

cat("================================================================================\n")
cat("HOSTILE REVIEWER 2 KILL-TEST BATTERY: BRANCH W4 (SYMBOLIC, LABOR, SKEWNESS)\n")
cat("================================================================================\n\n")

df_raw   <- readRDS(data_path)
borders  <- read_csv(border_path, show_col_types = FALSE)
disc_irt <- readRDS(disc_path) %>% ungroup() %>% mutate(ITEM = as.character(ITEM))
post_raw <- readRDS(post_path)

stopifnot(nrow(df_raw) == 1150, n_distinct(df_raw$State) == 50, nrow(borders) == 107)

# ==============================================================================
# HELPER FUNCTIONS
# ==============================================================================
scale_ref <- function(x, ref) {
  s <- sd(ref, na.rm = TRUE)
  if (is.na(s) || s == 0) return(rep(NA_real_, length(x)))
  (x - mean(ref, na.rm = TRUE)) / s
}

feols_safe <- function(fml, data, vcov = ~State) {
  f <- as.formula(fml)
  vars <- intersect(all.vars(f), names(data))
  sub <- data %>% filter(if_all(all_of(vars), ~ !is.na(.x)))
  if (nrow(sub) < 15) return(NULL)
  tryCatch(feols(f, data = sub, vcov = vcov), error = function(e) NULL)
}

extract_term <- function(mod, term, meta = list()) {
  if (is.null(mod)) {
    out <- tibble(term = term, est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_,
                  n = NA_integer_, r2w = NA_real_)
  } else {
    ct <- coeftable(mod)
    if (is.null(ct) || !(term %in% rownames(ct))) {
      out <- tibble(term = term, est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_,
                    n = nobs(mod), r2w = NA_real_)
    } else {
      out <- tibble(
        term = term,
        est  = as.numeric(ct[term, 1]),
        se   = as.numeric(ct[term, 2]),
        t    = as.numeric(ct[term, 3]),
        p    = as.numeric(ct[term, 4]),
        n    = as.integer(nobs(mod)),
        r2w  = tryCatch(as.numeric(fitstat(mod, "wr2")[[1]]), error = function(e) NA_real_)
      )
    }
  }
  for (nm in names(meta)) out[[nm]] <- meta[[nm]]
  out
}

wald_diff <- function(mod, t1, t2) {
  if (is.null(mod)) return(c(diff = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_))
  b <- coef(mod); V <- vcov(mod)
  if (!(t1 %in% names(b)) || !(t2 %in% names(b))) {
    return(c(diff = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_))
  }
  d  <- as.numeric(b[t1] - b[t2])
  se <- sqrt(max(0, as.numeric(V[t1, t1] + V[t2, t2] - 2 * V[t1, t2])))
  tv <- d / se
  df_deg <- tryCatch(degrees_freedom(mod, type = "t"), error = function(e) 49)
  pv <- 2 * pt(-abs(tv), df = df_deg)
  c(diff = d, se = se, t = tv, p = pv)
}

run_loso_term <- function(fml, data, term, vcov = ~State) {
  m0 <- feols_safe(fml, data, vcov = vcov)
  if (is.null(m0)) return(NULL)
  ct0 <- coeftable(m0)
  b0 <- ct0[term, 1]; se0 <- ct0[term, 2]; p0 <- ct0[term, 4]
  sts <- sort(unique(data$State))
  res <- map_dfr(sts, function(st) {
    m <- feols_safe(fml, data %>% filter(State != st), vcov = vcov)
    if (is.null(m)) return(NULL)
    ct <- coeftable(m)
    if (!(term %in% rownames(ct))) return(NULL)
    tibble(dropped = st, est = ct[term, 1], se = ct[term, 2], p = ct[term, 4])
  })
  w_idx <- which.max(res$p)
  tibble(
    full_est = b0, full_se = se0, full_p = p0, n = nobs(m0), n_states = nrow(res),
    loso_min = min(res$est), loso_max = max(res$est),
    loso_max_p = max(res$p), worst_st = res$dropped[w_idx],
    pct_p05 = round(100 * mean(res$p < 0.05), 1),
    pct_p10 = round(100 * mean(res$p < 0.10), 1),
    sign_flips = sum(sign(res$est) != sign(b0))
  )
}

run_loso_wald <- function(fml, data, t1, t2, vcov = ~State) {
  m0 <- feols_safe(fml, data, vcov = vcov)
  if (is.null(m0)) return(NULL)
  w0 <- wald_diff(m0, t1, t2)
  sts <- sort(unique(data$State))
  res <- map_dfr(sts, function(st) {
    m <- feols_safe(fml, data %>% filter(State != st), vcov = vcov)
    if (is.null(m)) return(NULL)
    w <- wald_diff(m, t1, t2)
    tibble(dropped = st, est = w["diff"], se = w["se"], p = w["p"])
  }) %>% filter(!is.na(est))
  w_idx <- which.max(res$p)
  tibble(
    full_est = w0["diff"], full_se = w0["se"], full_p = w0["p"], n = nobs(m0), n_states = nrow(res),
    loso_min = min(res$est), loso_max = max(res$est),
    loso_max_p = max(res$p), worst_st = res$dropped[w_idx],
    pct_p05 = round(100 * mean(res$p < 0.05), 1),
    pct_p10 = round(100 * mean(res$p < 0.10), 1),
    sign_flips = sum(sign(res$est) != sign(w0["diff"]))
  )
}

# Build border-pair stacked dataset from any state-year panel
make_border_panel <- function(dat, borders_df) {
  bind_rows(
    borders_df %>% select(PairID, State = State1) %>% inner_join(dat, by = "State"),
    borders_df %>% select(PairID, State = State2) %>% inner_join(dat, by = "State")
  )
}

# AR(1) state-level Gaussian noise generator with exact marginal SD = se_vec
gen_ar1_noise <- function(state_vec, se_vec, rho) {
  n <- length(state_vec)
  u <- numeric(n)
  sts <- unique(state_vec)
  sd_innov <- sqrt(max(0, 1 - rho^2))
  for (st in sts) {
    idx <- which(state_vec == st)
    k <- length(idx)
    z <- numeric(k)
    z[1] <- rnorm(1)
    if (k > 1) {
      for (t in 2:k) z[t] <- rho * z[t - 1] + sd_innov * rnorm(1)
    }
    u[idx] <- z * se_vec[idx]
  }
  u
}

rubin_combine <- function(ests, ses, base_est, base_se, base_p) {
  ok <- !is.na(ests) & !is.na(ses)
  ests <- ests[ok]; ses <- ses[ok]
  m_est <- mean(ests)
  w_var <- mean(ses^2)
  b_var <- var(ests)
  tot_se <- sqrt(w_var + (1 + 1 / length(ests)) * b_var)
  t_rub <- m_est / tot_se
  p_rub <- 2 * pnorm(-abs(t_rub))
  tibble(
    point_est = base_est, point_se = base_se, point_p = base_p,
    mc_mean = m_est, mc_sd = sqrt(b_var), mc_within_se = sqrt(w_var),
    rubin_se = tot_se, rubin_t = t_rub, rubin_p = p_rub,
    pct_draws_p05 = round(100 * mean(2 * pnorm(-abs(ests / ses)) < 0.05), 1),
    pct_same_sign = round(100 * mean(sign(ests) == sign(base_est)), 1),
    atten_ratio = m_est / base_est
  )
}

calc_sensemakr <- function(est, se, dof_cl, dof_obs) {
  t_v <- est / se
  tibble(
    est = est, se_cl = se, t_cl = t_v, p_cl = 2 * pt(-abs(t_v), df = dof_cl),
    dof_cl = dof_cl,
    partial_r2_cl = as.numeric(partial_r2(t_statistic = t_v, dof = dof_cl)),
    RV_q_cl       = as.numeric(robustness_value(t_statistic = t_v, dof = dof_cl, q = 1, alpha = 1)),
    RV_qa_cl      = as.numeric(robustness_value(t_statistic = t_v, dof = dof_cl, q = 1, alpha = 0.05)),
    RV_q_obs      = as.numeric(robustness_value(t_statistic = t_v, dof = dof_obs, q = 1, alpha = 1)),
    RV_qa_obs     = as.numeric(robustness_value(t_statistic = t_v, dof = dof_obs, q = 1, alpha = 0.05))
  )
}

# ==============================================================================
# 0. BUILD PANEL WITH STRICT DISCOVERY-ANCHORED SCALING
# ==============================================================================
df_pre <- df_raw %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    log_GDPpc = log(RealGDP_M2012USD / Pop_Thousands),
    log_Pop   = log(Pop_Thousands),

    # Predetermined 1998-2000 state baselines (exact Hunter 10 definition for all 50 states)
    Base_Union_Public  = mean(Union_Public[Year <= 2000], na.rm = TRUE),
    Base_Union_Private = mean(Union_Private[Year <= 2000], na.rm = TRUE),
    Base_Union_Mfg     = mean(Union_Manufacturing[Year <= 2000], na.rm = TRUE),
    Base_Union_Con     = mean(Union_Construction[Year <= 2000], na.rm = TRUE),
    Base_MfgGDP        = mean(GDP_Manufacturing_Share[Year <= 2000], na.rm = TRUE),
    Base_GovComp       = mean(Comp_Gov_Share[Year <= 2000], na.rm = TRUE),
    Base_MassCult      = mean(mass_cult_con_est[Year <= 2000], na.rm = TRUE),
    Base_MassEcon      = mean(mass_econ_con_est[Year <= 2000], na.rm = TRUE),

    # Lags & leads on full 1998-2020 state time series
    mass_cult_lag1  = lag(mass_cult_con_est, 1),
    mass_cult_lag2  = lag(mass_cult_con_est, 2),
    mass_cult_lead1 = lead(mass_cult_con_est, 1),
    mass_cult_lead2 = lead(mass_cult_con_est, 2),
    mass_econ_lag1  = lag(mass_econ_con_est, 1),
    mass_econ_lag2  = lag(mass_econ_con_est, 2),
    mass_econ_lead1 = lead(mass_econ_con_est, 1),
    mass_econ_lead2 = lead(mass_econ_con_est, 2),

    UnifiedRep_lag1  = lag(UnifiedRep, 1),
    UnifiedRep_lead1 = lead(UnifiedRep, 1),
    UnifiedRep_lead2 = lead(UnifiedRep, 2),
    UnifiedDem_lag1  = lag(UnifiedDem, 1),
    UnifiedDem_lead1 = lead(UnifiedDem, 1),

    Union_Public_lag1        = lag(Union_Public, 1),
    Union_Manufacturing_lag1 = lag(Union_Manufacturing, 1),
    Union_Construction_lag1  = lag(Union_Construction, 1),
    Union_Private_lag1       = lag(Union_Private, 1),

    Dem_Skew_S_lag1  = lag(Dem_Skew_S, 1),
    Dem_Skew_S_lag2  = lag(Dem_Skew_S, 2),
    Dem_Skew_S_lead1 = lead(Dem_Skew_S, 1),
    Dem_Skew_S_lead2 = lead(Dem_Skew_S, 2),
    Rep_Skew_S_lag1  = lag(Rep_Skew_S, 1),

    SenateMajorityDem = 1 - SenateMajorityRep,
    Year_num = as.numeric(Year)
  ) %>%
  ungroup()

# Discovery reference subset (exact Hunter 10: in_discovery == TRUE, 40 states, 1998-2016)
d_ref <- df_pre %>% filter(in_discovery == TRUE)
stopifnot(nrow(d_ref) == 760, n_distinct(d_ref$State) == 40)

# Reference component z-scores on Discovery
ref_z_cap     <- scale_ref(d_ref$climate_action_plan_21, d_ref$climate_action_plan_21)
ref_z_ghgtarg <- scale_ref(d_ref$w_ghg_targets_21, d_ref$w_ghg_targets_21)
ref_sym_raw   <- (ref_z_cap + ref_z_ghgtarg) / 2

ref_z_rps     <- scale_ref(d_ref$RPS_binding, d_ref$RPS_binding)
ref_z_eers    <- scale_ref(d_ref$EERS_target, d_ref$EERS_target)
ref_z_ghgcap  <- scale_ref(d_ref$environment_ghg_cap_21, d_ref$environment_ghg_cap_21)
ref_z_cacar   <- scale_ref(d_ref$environment_ca_car_emissions_standards_21, d_ref$environment_ca_car_emissions_standards_21)
ref_z_rpsbin  <- scale_ref(d_ref$w4_environment_state_rps_21, d_ref$w4_environment_state_rps_21)
ref_bind2_raw <- (ref_z_rps + ref_z_eers) / 2
ref_bind3_raw <- (ref_z_rps + ref_z_eers + ref_z_cacar) / 3
ref_bind4_raw <- (ref_z_rps + ref_z_eers + ref_z_ghgcap + ref_z_cacar) / 4
ref_bind_capcar_raw <- (ref_z_ghgcap + ref_z_cacar) / 2
ref_bind_binrps_raw <- (ref_z_rpsbin + ref_z_eers) / 2

# Also zero-filled pre-start binding (GHG cap = 0 before 2006, CA car = 0 before 2002)
ref_ghgcap_zf <- ifelse(is.na(d_ref$environment_ghg_cap_21), 0, d_ref$environment_ghg_cap_21)
ref_cacar_zf  <- ifelse(is.na(d_ref$environment_ca_car_emissions_standards_21), 0, d_ref$environment_ca_car_emissions_standards_21)
ref_bind4zf_raw <- (ref_z_rps + ref_z_eers + scale_ref(ref_ghgcap_zf, ref_ghgcap_zf) + scale_ref(ref_cacar_zf, ref_cacar_zf)) / 4

ref_z_edec <- scale_ref(d_ref$w4_electric_decoupling_21, d_ref$w4_electric_decoupling_21)
ref_z_gdec <- scale_ref(d_ref$w4_gas_decoupling_21, d_ref$w4_gas_decoupling_21)
ref_z_netm <- scale_ref(d_ref$netmeter_yearadopted_21, d_ref$netmeter_yearadopted_21)
ref_z_pbf  <- scale_ref(d_ref$environment_publicbenefit_funds_21, d_ref$environment_publicbenefit_funds_21)
ref_util_raw <- (ref_z_edec + ref_z_gdec + ref_z_netm + ref_z_pbf) / 4

# Apply Discovery-anchored scaling to FULL 50-state 1998-2020 panel
df <- df_pre %>%
  mutate(
    z_cap     = scale_ref(climate_action_plan_21, d_ref$climate_action_plan_21),
    z_ghgtarg = scale_ref(w_ghg_targets_21, d_ref$w_ghg_targets_21),
    z_rps     = scale_ref(RPS_binding, d_ref$RPS_binding),
    z_eers    = scale_ref(EERS_target, d_ref$EERS_target),
    z_ghgcap  = scale_ref(environment_ghg_cap_21, d_ref$environment_ghg_cap_21),
    z_cacar   = scale_ref(environment_ca_car_emissions_standards_21, d_ref$environment_ca_car_emissions_standards_21),
    z_rpsbin  = scale_ref(w4_environment_state_rps_21, d_ref$w4_environment_state_rps_21),
    z_edec    = scale_ref(w4_electric_decoupling_21, d_ref$w4_electric_decoupling_21),
    z_gdec    = scale_ref(w4_gas_decoupling_21, d_ref$w4_gas_decoupling_21),
    z_netm    = scale_ref(netmeter_yearadopted_21, d_ref$netmeter_yearadopted_21),
    z_pbf     = scale_ref(environment_publicbenefit_funds_21, d_ref$environment_publicbenefit_funds_21),

    ghgcap_zf = ifelse(is.na(environment_ghg_cap_21), 0, environment_ghg_cap_21),
    cacar_zf  = ifelse(is.na(environment_ca_car_emissions_standards_21), 0, environment_ca_car_emissions_standards_21),

    Symbolic_Score          = scale_ref((z_cap + z_ghgtarg) / 2, ref_sym_raw),
    Binding_Score_RPSEERS   = scale_ref((z_rps + z_eers) / 2, ref_bind2_raw),
    Binding_Score_3item     = scale_ref((z_rps + z_eers + z_cacar) / 3, ref_bind3_raw),
    Binding_Score_4item     = scale_ref((z_rps + z_eers + z_ghgcap + z_cacar) / 4, ref_bind4_raw),
    Binding_Score_4item_ZF  = scale_ref((z_rps + z_eers + scale_ref(ghgcap_zf, ref_ghgcap_zf) + scale_ref(cacar_zf, ref_cacar_zf)) / 4, ref_bind4zf_raw),
    Binding_Score_CapCar    = scale_ref((z_ghgcap + z_cacar) / 2, ref_bind_capcar_raw),
    Binding_Score_BinRPS    = scale_ref((z_rpsbin + z_eers) / 2, ref_bind_binrps_raw),
    Utility_Incentive_Score = scale_ref((z_edec + z_gdec + z_netm + z_pbf) / 4, ref_util_raw),
    climate_irt_z           = scale_ref(climate_irt, d_ref$climate_irt),

    # Opinion z-scores (all on Discovery mass_cult / mass_econ scale!)
    z_MassCult       = scale_ref(mass_cult_con_est, d_ref$mass_cult_con_est),
    z_MassEcon       = scale_ref(mass_econ_con_est, d_ref$mass_econ_con_est),
    z_MassCult_lag1  = scale_ref(mass_cult_lag1,    d_ref$mass_cult_con_est),
    z_MassEcon_lag1  = scale_ref(mass_econ_lag1,    d_ref$mass_econ_con_est),
    z_MassCult_lag2  = scale_ref(mass_cult_lag2,    d_ref$mass_cult_con_est),
    z_MassEcon_lag2  = scale_ref(mass_econ_lag2,    d_ref$mass_econ_con_est),
    z_MassCult_lead1 = scale_ref(mass_cult_lead1,   d_ref$mass_cult_con_est),
    z_MassEcon_lead1 = scale_ref(mass_econ_lead1,   d_ref$mass_econ_con_est),
    z_MassCult_lead2 = scale_ref(mass_cult_lead2,   d_ref$mass_cult_con_est),
    z_MassEcon_lead2 = scale_ref(mass_econ_lead2,   d_ref$mass_econ_con_est),

    z_Ideology       = scale_ref(Ideology, d_ref$Ideology),
    z_Polarization   = scale_ref(Polarization, d_ref$Polarization),

    # Baseline union & horse-race moderators (Discovery-anchored)
    z_Base_Union_Public = scale_ref(Base_Union_Public, d_ref$Base_Union_Public),
    z_Base_Union_Mfg    = scale_ref(Base_Union_Mfg,    d_ref$Base_Union_Mfg),
    z_Base_Union_Con    = scale_ref(Base_Union_Con,    d_ref$Base_Union_Con),
    z_Base_Ideology     = scale_ref(Base_Ideology,     d_ref$Base_Ideology),
    z_Base_MassCult     = scale_ref(Base_MassCult,     d_ref$Base_MassCult),
    z_Base_MfgGDP       = scale_ref(Base_MfgGDP,       d_ref$Base_MfgGDP),
    z_Base_CoalShare    = scale_ref(Base_CoalGen_Share,d_ref$Base_CoalGen_Share),
    z_Base_GovComp      = scale_ref(Base_GovComp,      d_ref$Base_GovComp),

    # Time-varying standardized unions (Discovery-anchored)
    z_Union_Public      = scale_ref(Union_Public, d_ref$Union_Public),
    z_Union_Mfg         = scale_ref(Union_Manufacturing, d_ref$Union_Manufacturing),
    z_Union_Public_lag1 = scale_ref(Union_Public_lag1, d_ref$Union_Public),
    z_Union_Mfg_lag1    = scale_ref(Union_Manufacturing_lag1, d_ref$Union_Manufacturing)
  )

# ==============================================================================
# PART 0: DESCRIPTIVES & HOLDOUT A / OUTLIER AUDIT
# ==============================================================================
cat("================================================================================\n")
cat("PART 0: DESCRIPTIVES, HOLDOUT A PROFILE, & DEM_SKEW_S OUTLIER AUDIT\n")
cat("================================================================================\n")

desc_vars <- c("Symbolic_Score", "Binding_Score_RPSEERS", "Binding_Score_4item",
               "Utility_Incentive_Score", "climate_irt", "z_MassCult", "z_MassEcon",
               "UnifiedRep", "Base_Union_Public", "Base_Union_Mfg", "Dem_Skew_S", "sen_dem_mean", "sen_dem")

desc_tbl <- map_dfr(list(
  list(nm = "Discovery_40st_98_16", dat = df %>% filter(in_discovery == TRUE)),
  list(nm = "HoldoutA_10st_98_20",  dat = df %>% filter(holdout_state == TRUE)),
  list(nm = "HoldoutB_50st_17_20",  dat = df %>% filter(Year >= 2017)),
  list(nm = "Full50_98_20",         dat = df)
), function(sp) {
  map_dfr(desc_vars, function(v) {
    x <- sp$dat[[v]]
    tibble(
      split = sp$nm, var = v, n = sum(!is.na(x)), pct_miss = round(100 * mean(is.na(x)), 1),
      mean = mean(x, na.rm = TRUE), sd = sd(x, na.rm = TRUE),
      p05 = quantile(x, 0.05, na.rm = TRUE), median = median(x, na.rm = TRUE),
      p95 = quantile(x, 0.95, na.rm = TRUE), min = min(x, na.rm = TRUE), max = max(x, na.rm = TRUE)
    )
  })
})
write_csv(desc_tbl, file.path(out_dir, "kill_w4_00_descriptives.csv"))
print(desc_tbl %>% filter(split %in% c("Discovery_40st_98_16", "HoldoutA_10st_98_20", "Full50_98_20")) %>%
        select(split, var, n, mean, sd, min, max) %>% mutate(across(where(is.numeric), ~round(.x, 3))) %>%
        as.data.frame(), row.names = FALSE)

cat("\n--- Holdout A (10 Unseen States) Profile ---\n")
ha_prof <- df %>%
  filter(holdout_state == TRUE) %>%
  group_by(State, CensusRegion) %>%
  summarise(
    Base_Pub = first(Base_Union_Public), Base_Mfg = first(Base_Union_Mfg),
    URep_yrs = sum(UnifiedRep == 1, na.rm = TRUE),
    Sym_2000 = Symbolic_Score[Year == 2000][1], Sym_2019 = Symbolic_Score[Year == 2019][1],
    Bind_2000 = Binding_Score_RPSEERS[Year == 2000][1], Bind_2019 = Binding_Score_RPSEERS[Year == 2019][1],
    d_Cult_00_19 = z_MassCult[Year == 2019][1] - z_MassCult[Year == 2000][1],
    sd_DemSkew = sd(Dem_Skew_S, na.rm = TRUE),
    .groups = "drop"
  ) %>% arrange(desc(Base_Pub))
print(ha_prof %>% mutate(across(where(is.numeric), ~round(.x, 2))) %>% as.data.frame(), row.names = FALSE)

# Policy adoption trajectory by year (2000-2020) — check post-2008 saturation!
cat("\n--- Policy Adoption Count / Mean by Year (Full 50 States, 2000-2020) ---\n")
pol_yr <- df %>%
  filter(Year >= 2000) %>%
  group_by(Year) %>%
  summarise(
    n_CAP = sum(climate_action_plan_21 > 0, na.rm = TRUE),
    n_GHG = sum(w_ghg_targets_21 > 0, na.rm = TRUE),
    mean_Sym = mean(Symbolic_Score, na.rm = TRUE),
    n_RPS = sum(RPS_binding > 0, na.rm = TRUE),
    mean_RPS = mean(RPS_binding, na.rm = TRUE),
    n_EERS = sum(EERS_target > 0, na.rm = TRUE),
    mean_Bind = mean(Binding_Score_RPSEERS, na.rm = TRUE),
    sd_Sym = sd(Symbolic_Score, na.rm = TRUE),
    sd_Bind = sd(Binding_Score_RPSEERS, na.rm = TRUE),
    .groups = "drop"
  )
print(pol_yr %>% mutate(across(where(is.numeric), ~round(.x, 2))) %>% as.data.frame(), row.names = FALSE)

# ==============================================================================
# PART 1: KILL-TEST CLAIM W4a — SYMBOLIC vs BINDING 2x2 + IRT + PARTISAN WEDGE
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 1: CLAIM W4a — CULTURAL-SYMBOLIC vs ECONOMIC-BINDING + IRT + PARTISAN WEDGE\n")
cat("================================================================================\n")

# Helper to build 2x2 stacked dataframe (Symbolic vs chosen Binding/Utility comparator)
make_stacked <- function(dat, y1_col = "Symbolic_Score", y0_col = "Binding_Score_RPSEERS") {
  keep_cols <- intersect(
    c("State", "Year", "Year_num", "CensusRegion", "CensusDivision", "PairID",
      "z_MassCult", "z_MassEcon", "z_MassCult_lag1", "z_MassEcon_lag1",
      "z_MassCult_lag2", "z_MassEcon_lag2", "z_MassCult_lead1", "z_MassEcon_lead1",
      "z_MassCult_lead2", "z_MassEcon_lead2",
      "z_Ideology", "z_Polarization", "UnifiedRep", "UnifiedRep_lag1", "UnifiedRep_lead1", "UnifiedRep_lead2",
      "log_GDPpc", "GDP_Manufacturing_Share", "GDP_MiningOilGas_Share", "Union_Public", "Union_Manufacturing",
      "mass_cult_con_est", "mass_cult_con_se", "mass_econ_con_est", "mass_econ_con_se"),
    names(dat)
  )
  bind_rows(
    dat %>% select(all_of(keep_cols)) %>% mutate(y = dat[[y1_col]], IsSymbolic = 1L),
    dat %>% select(all_of(keep_cols)) %>% mutate(y = dat[[y0_col]], IsSymbolic = 0L)
  )
}

# 1A. Splits x FE Ladder for W4a (Single outcomes + 2x2 Double Difference)
w4a_splits <- list(
  list(nm = "Discovery_40st_00_16",  dat = df %>% filter(in_discovery == TRUE, Year >= 2000),              lag1 = FALSE),
  list(nm = "HoldoutA_10st_00_16",   dat = df %>% filter(holdout_state == TRUE, Year >= 2000, Year <= 2016),lag1 = FALSE),
  list(nm = "HoldoutA_10st_00_19",   dat = df %>% filter(holdout_state == TRUE, Year >= 2000, Year <= 2019),lag1 = FALSE),
  list(nm = "HoldoutA_10st_00_20L1", dat = df %>% filter(holdout_state == TRUE, Year >= 2000),              lag1 = TRUE),
  list(nm = "HoldoutB_40st_17_19",   dat = df %>% filter(holdout_state == FALSE, Year >= 2017, Year <= 2019),lag1 = FALSE),
  list(nm = "HoldoutB_50st_17_19",   dat = df %>% filter(Year >= 2017, Year <= 2019),                       lag1 = FALSE),
  list(nm = "HoldoutB_50st_17_20L1", dat = df %>% filter(Year >= 2017),                                     lag1 = TRUE),
  list(nm = "Full50_00_19",          dat = df %>% filter(Year >= 2000, Year <= 2019),                       lag1 = FALSE),
  list(nm = "Full50_00_20L1",        dat = df %>% filter(Year >= 2000),                                     lag1 = TRUE),
  list(nm = "Sub_Full50_00_07",      dat = df %>% filter(Year >= 2000, Year <= 2007),                       lag1 = FALSE),
  list(nm = "Sub_Full50_08_19",      dat = df %>% filter(Year >= 2008, Year <= 2019),                       lag1 = FALSE),
  list(nm = "Sub_Full50_08_20L1",    dat = df %>% filter(Year >= 2008),                                     lag1 = TRUE),
  list(nm = "Sub_Disc40_00_07",      dat = df %>% filter(in_discovery == TRUE, Year >= 2000, Year <= 2007), lag1 = FALSE),
  list(nm = "Sub_Disc40_08_16",      dat = df %>% filter(in_discovery == TRUE, Year >= 2008, Year <= 2016), lag1 = FALSE)
)

fe_single <- list(
  S1_TWFE    = "State + Year",
  S2_RegYr   = "State + CensusRegion^Year",
  S3_DivYr   = "State + CensusDivision^Year",
  S4_Trend   = "State[Year_num] + Year"
)
fe_stack <- list(
  S1_TWFE    = "State^IsSymbolic + Year^IsSymbolic",
  S2_RegYr   = "State^IsSymbolic + CensusRegion^Year^IsSymbolic",
  S3_DivYr   = "State^IsSymbolic + CensusDivision^Year^IsSymbolic",
  S4_Trend   = "State^IsSymbolic[Year_num] + Year^IsSymbolic"
)

w4a_single_rows <- list()
w4a_2x2_rows    <- list()

for (sp in w4a_splits) {
  xc <- if (sp$lag1) "z_MassCult_lag1" else "z_MassCult"
  xe <- if (sp$lag1) "z_MassEcon_lag1" else "z_MassEcon"

  # Single outcomes: Symbolic, Binding_RPSEERS, Utility, climate_irt_z
  for (y in c("Symbolic_Score", "Binding_Score_RPSEERS", "Utility_Incentive_Score", "climate_irt_z")) {
    for (fe_nm in names(fe_single)) {
      # Skip DivYr / Trend on 3-yr HoldoutB if infeasible, feols_safe handles gracefully
      m <- feols_safe(paste0(y, " ~ ", xc, " + ", xe, " | ", fe_single[[fe_nm]]), sp$dat, vcov = ~State)
      w4a_single_rows[[length(w4a_single_rows) + 1]] <- extract_term(m, xc, list(split = sp$nm, outcome = y, spec = fe_nm, role = "MassCult"))
      w4a_single_rows[[length(w4a_single_rows) + 1]] <- extract_term(m, xe, list(split = sp$nm, outcome = y, spec = fe_nm, role = "MassEcon"))
    }
  }

  # 2x2 Stacked Double Difference: (MassCult - MassEcon) x IsSymbolic
  stk <- make_stacked(sp$dat, "Symbolic_Score", "Binding_Score_RPSEERS")
  for (fe_nm in names(fe_stack)) {
    m <- feols_safe(paste0("y ~ (", xc, " + ", xe, ") * IsSymbolic | ", fe_stack[[fe_nm]]), stk, vcov = ~State)
    if (is.null(m)) next
    t_c <- paste0(xc, ":IsSymbolic")
    t_e <- paste0(xe, ":IsSymbolic")
    wd  <- wald_diff(m, t_c, t_e)
    ct  <- coeftable(m)
    w4a_2x2_rows[[length(w4a_2x2_rows) + 1]] <- tibble(
      split = sp$nm, spec = fe_nm, n = nobs(m),
      cult_x_sym = if (t_c %in% rownames(ct)) ct[t_c, 1] else NA_real_,
      cult_x_sym_p = if (t_c %in% rownames(ct)) ct[t_c, 4] else NA_real_,
      econ_x_sym = if (t_e %in% rownames(ct)) ct[t_e, 1] else NA_real_,
      econ_x_sym_p = if (t_e %in% rownames(ct)) ct[t_e, 4] else NA_real_,
      dd_est = wd["diff"], dd_se = wd["se"], dd_t = wd["t"], dd_p = wd["p"]
    )
  }
}

# Add Full-Controls RegYr spec on Full50_00_19
stk_full <- make_stacked(df %>% filter(Year >= 2000, Year <= 2019), "Symbolic_Score", "Binding_Score_RPSEERS")
m_fctrl <- feols_safe("y ~ (z_MassCult + z_MassEcon + z_Ideology + z_Polarization + log_GDPpc + GDP_Manufacturing_Share + GDP_MiningOilGas_Share + Union_Public + Union_Manufacturing) * IsSymbolic | State^IsSymbolic + CensusRegion^Year^IsSymbolic", stk_full, vcov = ~State)
wd_fc <- wald_diff(m_fctrl, "z_MassCult:IsSymbolic", "z_MassEcon:IsSymbolic")
w4a_2x2_rows[[length(w4a_2x2_rows) + 1]] <- tibble(
  split = "Full50_00_19", spec = "S5_FullCtrl_RegYr", n = nobs(m_fctrl),
  cult_x_sym = coeftable(m_fctrl)["z_MassCult:IsSymbolic", 1],
  cult_x_sym_p = coeftable(m_fctrl)["z_MassCult:IsSymbolic", 4],
  econ_x_sym = coeftable(m_fctrl)["z_MassEcon:IsSymbolic", 1],
  econ_x_sym_p = coeftable(m_fctrl)["z_MassEcon:IsSymbolic", 4],
  dd_est = wd_fc["diff"], dd_se = wd_fc["se"], dd_t = wd_fc["t"], dd_p = wd_fc["p"]
)

w4a_single_df <- bind_rows(w4a_single_rows)
w4a_2x2_df    <- bind_rows(w4a_2x2_rows)
write_csv(w4a_single_df, file.path(out_dir, "kill_w4_1a_symbolic_binding_single.csv"))
write_csv(w4a_2x2_df,    file.path(out_dir, "kill_w4_1a_symbolic_binding_2x2.csv"))

cat("\n--- W4a: MassCult & MassEcon on Symbolic vs Binding (Key Splits) ---\n")
print(w4a_single_df %>%
        filter(outcome %in% c("Symbolic_Score", "Binding_Score_RPSEERS"),
               spec %in% c("S1_TWFE", "S2_RegYr", "S4_Trend"),
               split %in% c("Discovery_40st_00_16", "HoldoutA_10st_00_19", "HoldoutB_50st_17_19",
                            "Full50_00_19", "Full50_00_20L1", "Sub_Full50_00_07", "Sub_Full50_08_19")) %>%
        select(split, outcome, spec, role, est, se, p, n) %>%
        mutate(across(c(est, se, p), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

cat("\n--- W4a: 2x2 Stacked Double Difference (MassCult - MassEcon) * IsSymbolic ---\n")
print(w4a_2x2_df %>%
        filter(spec %in% c("S1_TWFE", "S2_RegYr", "S3_DivYr", "S4_Trend", "S5_FullCtrl_RegYr")) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 1A-Partisan: UnifiedRep * IsSymbolic (Symbolic vs Utility, AND Symbolic vs Binding) across splits + Lead1/Lead2!
cat("\n--- W4a-Partisan: UnifiedRep * IsSymbolic (Symbolic vs Utility & Symbolic vs Binding) ---\n")
urep_splits <- list(
  list(nm = "Discovery_40st_00_16", dat = df %>% filter(in_discovery == TRUE, Year >= 2000)),
  list(nm = "HoldoutA_10st_00_16",  dat = df %>% filter(holdout_state == TRUE, Year >= 2000, Year <= 2016)),
  list(nm = "HoldoutA_10st_00_20",  dat = df %>% filter(holdout_state == TRUE, Year >= 2000)),
  list(nm = "HoldoutB_50st_17_20",  dat = df %>% filter(Year >= 2017)),
  list(nm = "Full50_00_20",         dat = df %>% filter(Year >= 2000)),
  list(nm = "Sub_Full50_00_07",     dat = df %>% filter(Year >= 2000, Year <= 2007)),
  list(nm = "Sub_Full50_08_20",     dat = df %>% filter(Year >= 2008))
)

w4a_urep_rows <- list()
for (sp in urep_splits) {
  for (comp in list(list(lbl = "Sym_vs_Util", y0 = "Utility_Incentive_Score"),
                    list(lbl = "Sym_vs_Bind", y0 = "Binding_Score_RPSEERS"))) {
    stk <- make_stacked(sp$dat, "Symbolic_Score", comp$y0)
    for (fe_nm in names(fe_stack)) {
      m  <- feols_safe(paste0("y ~ UnifiedRep * IsSymbolic | ", fe_stack[[fe_nm]]), stk, vcov = ~State)
      mL1 <- feols_safe(paste0("y ~ (UnifiedRep + UnifiedRep_lead1) * IsSymbolic | ", fe_stack[[fe_nm]]), stk, vcov = ~State)
      mL2 <- feols_safe(paste0("y ~ (UnifiedRep + UnifiedRep_lead2) * IsSymbolic | ", fe_stack[[fe_nm]]), stk, vcov = ~State)
      r0 <- extract_term(m, "UnifiedRep:IsSymbolic", list(split = sp$nm, pair = comp$lbl, spec = fe_nm))
      r0$lead1_est <- if (!is.null(mL1) && "UnifiedRep_lead1:IsSymbolic" %in% rownames(coeftable(mL1))) coeftable(mL1)["UnifiedRep_lead1:IsSymbolic", 1] else NA_real_
      r0$lead1_p   <- if (!is.null(mL1) && "UnifiedRep_lead1:IsSymbolic" %in% rownames(coeftable(mL1))) coeftable(mL1)["UnifiedRep_lead1:IsSymbolic", 4] else NA_real_
      r0$lead2_est <- if (!is.null(mL2) && "UnifiedRep_lead2:IsSymbolic" %in% rownames(coeftable(mL2))) coeftable(mL2)["UnifiedRep_lead2:IsSymbolic", 1] else NA_real_
      r0$lead2_p   <- if (!is.null(mL2) && "UnifiedRep_lead2:IsSymbolic" %in% rownames(coeftable(mL2))) coeftable(mL2)["UnifiedRep_lead2:IsSymbolic", 4] else NA_real_
      w4a_urep_rows[[length(w4a_urep_rows) + 1]] <- r0
    }
  }
}
w4a_urep_df <- bind_rows(w4a_urep_rows)
write_csv(w4a_urep_df, file.path(out_dir, "kill_w4_1a_partisan_wedge.csv"))
print(w4a_urep_df %>% filter(pair == "Sym_vs_Util") %>%
        select(split, spec, est, se, p, lead1_est, lead1_p, lead2_est, lead2_p, n) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 1B. 107 CONTIGUOUS BORDER-PAIRS FOR W4a (Single + 2x2 Double Difference + Partisan Wedge)
cat("\n--- W4a: 107 Contiguous Border-Pairs (Two-way cluster ~State + PairID) ---\n")
bp_0019 <- make_border_panel(df %>% filter(Year >= 2000, Year <= 2019), borders)
bp_0020 <- make_border_panel(df %>% filter(Year >= 2000), borders)
bp_0007 <- bp_0019 %>% filter(Year <= 2007)
bp_0819 <- bp_0019 %>% filter(Year >= 2008)

bp_w4a_rows <- list()
for (cfg in list(
  list(nm = "BP107_Full_00_19", dat = bp_0019, xc = "z_MassCult", xe = "z_MassEcon"),
  list(nm = "BP107_Full_00_20L1", dat = bp_0020, xc = "z_MassCult_lag1", xe = "z_MassEcon_lag1"),
  list(nm = "BP107_Sub_00_07",  dat = bp_0007, xc = "z_MassCult", xe = "z_MassEcon"),
  list(nm = "BP107_Sub_08_19",  dat = bp_0819, xc = "z_MassCult", xe = "z_MassEcon")
)) {
  # Single outcomes
  for (y in c("Symbolic_Score", "Binding_Score_RPSEERS", "Utility_Incentive_Score", "climate_irt_z")) {
    m <- feols_safe(paste0(y, " ~ ", cfg$xc, " + ", cfg$xe, " | PairID^State + PairID^Year"), cfg$dat, vcov = ~State + PairID)
    bp_w4a_rows[[length(bp_w4a_rows) + 1]] <- extract_term(m, cfg$xc, list(sample = cfg$nm, model = paste0("Single_", y), role = "MassCult"))
    bp_w4a_rows[[length(bp_w4a_rows) + 1]] <- extract_term(m, cfg$xe, list(sample = cfg$nm, model = paste0("Single_", y), role = "MassEcon"))
  }
  # Stacked 2x2: PairID^State^IsSymbolic + PairID^Year^IsSymbolic
  stk_bp <- make_stacked(cfg$dat, "Symbolic_Score", "Binding_Score_RPSEERS")
  m2 <- feols_safe(paste0("y ~ (", cfg$xc, " + ", cfg$xe, ") * IsSymbolic | PairID^State^IsSymbolic + PairID^Year^IsSymbolic"), stk_bp, vcov = ~State + PairID)
  t_c <- paste0(cfg$xc, ":IsSymbolic"); t_e <- paste0(cfg$xe, ":IsSymbolic")
  wd  <- wald_diff(m2, t_c, t_e)
  bp_w4a_rows[[length(bp_w4a_rows) + 1]] <- extract_term(m2, t_c, list(sample = cfg$nm, model = "Stacked_2x2_PairStYr", role = "Cult_x_Sym"))
  bp_w4a_rows[[length(bp_w4a_rows) + 1]] <- extract_term(m2, t_e, list(sample = cfg$nm, model = "Stacked_2x2_PairStYr", role = "Econ_x_Sym"))
  bp_w4a_rows[[length(bp_w4a_rows) + 1]] <- tibble(
    term = "DoubleDiff(Cult-Econ)*Sym", est = wd["diff"], se = wd["se"], t = wd["t"], p = wd["p"],
    n = nobs(m2), r2w = NA_real_, sample = cfg$nm, model = "Stacked_2x2_PairStYr", role = "DoubleDiff"
  )
}
# Border-pair UnifiedRep * IsSymbolic (Sym vs Util & Sym vs Bind)
for (comp in list(list(lbl = "BP107_URep_SymVsUtil", y0 = "Utility_Incentive_Score"),
                  list(lbl = "BP107_URep_SymVsBind", y0 = "Binding_Score_RPSEERS"))) {
  stk_u <- make_stacked(bp_0020, "Symbolic_Score", comp$y0)
  mu <- feols_safe("y ~ UnifiedRep * IsSymbolic | PairID^State^IsSymbolic + PairID^Year^IsSymbolic", stk_u, vcov = ~State + PairID)
  bp_w4a_rows[[length(bp_w4a_rows) + 1]] <- extract_term(mu, "UnifiedRep:IsSymbolic", list(sample = "BP107_Full_00_20", model = comp$lbl, role = "URep_x_Sym"))
}
bp_w4a_df <- bind_rows(bp_w4a_rows)
write_csv(bp_w4a_df, file.path(out_dir, "kill_w4_1b_border_pairs_w4a.csv"))
print(bp_w4a_df %>% select(sample, model, role, est, se, t, p, n) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 1D. PARAMETRIC RUBIN X-SIDE ERROR PROPAGATION (rho in {0, 0.50, 0.85, 0.95}, B=200) & LAG-2 IV
cat("\n--- W4a: Parametric Rubin X-Side Error Propagation (B=200) & Lag-2 IV (Full 50, 2000-2019) ---\n")
set.seed(20260402)
B_rubin <- 200L
dat_f0019 <- df %>% filter(Year >= 2000, Year <= 2019) %>% arrange(State, Year)
m_cult_ref <- mean(d_ref$mass_cult_con_est, na.rm = TRUE); s_cult_ref <- sd(d_ref$mass_cult_con_est, na.rm = TRUE)
m_econ_ref <- mean(d_ref$mass_econ_con_est, na.rm = TRUE); s_econ_ref <- sd(d_ref$mass_econ_con_est, na.rm = TRUE)

# Base point estimates for Rubin comparison
base_sym_s1 <- feols(Symbolic_Score ~ z_MassCult + z_MassEcon | State + Year, data = dat_f0019, vcov = ~State)
base_sym_s2 <- feols(Symbolic_Score ~ z_MassCult + z_MassEcon | State + CensusRegion^Year, data = dat_f0019, vcov = ~State)
base_sym_s4 <- feols(Symbolic_Score ~ z_MassCult + z_MassEcon | State[Year_num] + Year, data = dat_f0019, vcov = ~State)

stk_f0019 <- make_stacked(dat_f0019, "Symbolic_Score", "Binding_Score_RPSEERS")
base_dd_s1 <- feols(y ~ (z_MassCult + z_MassEcon) * IsSymbolic | State^IsSymbolic + Year^IsSymbolic, data = stk_f0019, vcov = ~State)
base_dd_s2 <- feols(y ~ (z_MassCult + z_MassEcon) * IsSymbolic | State^IsSymbolic + CensusRegion^Year^IsSymbolic, data = stk_f0019, vcov = ~State)
base_dd_s4 <- feols(y ~ (z_MassCult + z_MassEcon) * IsSymbolic | State^IsSymbolic[Year_num] + Year^IsSymbolic, data = stk_f0019, vcov = ~State)

w_dd_s1 <- wald_diff(base_dd_s1, "z_MassCult:IsSymbolic", "z_MassEcon:IsSymbolic")
w_dd_s2 <- wald_diff(base_dd_s2, "z_MassCult:IsSymbolic", "z_MassEcon:IsSymbolic")
w_dd_s4 <- wald_diff(base_dd_s4, "z_MassCult:IsSymbolic", "z_MassEcon:IsSymbolic")

rubin_rows <- list()
for (rho in c(0.00, 0.50, 0.85, 0.95)) {
  est_mat <- matrix(NA_real_, nrow = B_rubin, ncol = 6)
  se_mat  <- matrix(NA_real_, nrow = B_rubin, ncol = 6)
  colnames(est_mat) <- colnames(se_mat) <- c("Sym_TWFE", "Sym_RegYr", "Sym_Trend", "DD_TWFE", "DD_RegYr", "DD_Trend")

  for (b in seq_len(B_rubin)) {
    u_c <- gen_ar1_noise(dat_f0019$State, dat_f0019$mass_cult_con_se, rho)
    u_e <- gen_ar1_noise(dat_f0019$State, dat_f0019$mass_econ_con_se, rho)
    zc_b <- (dat_f0019$mass_cult_con_est + u_c - m_cult_ref) / s_cult_ref
    ze_b <- (dat_f0019$mass_econ_con_est + u_e - m_econ_ref) / s_econ_ref
    tmp <- dat_f0019
    tmp$z_MassCult <- zc_b; tmp$z_MassEcon <- ze_b

    m1 <- feols(Symbolic_Score ~ z_MassCult + z_MassEcon | State + Year, data = tmp, vcov = ~State)
    m2 <- feols(Symbolic_Score ~ z_MassCult + z_MassEcon | State + CensusRegion^Year, data = tmp, vcov = ~State)
    m4 <- feols(Symbolic_Score ~ z_MassCult + z_MassEcon | State[Year_num] + Year, data = tmp, vcov = ~State)
    est_mat[b, 1] <- coef(m1)["z_MassCult"]; se_mat[b, 1] <- se(m1)["z_MassCult"]
    est_mat[b, 2] <- coef(m2)["z_MassCult"]; se_mat[b, 2] <- se(m2)["z_MassCult"]
    est_mat[b, 3] <- coef(m4)["z_MassCult"]; se_mat[b, 3] <- se(m4)["z_MassCult"]

    stk_b <- stk_f0019
    stk_b$z_MassCult <- c(zc_b, zc_b)
    stk_b$z_MassEcon <- c(ze_b, ze_b)
    d1 <- feols(y ~ (z_MassCult + z_MassEcon) * IsSymbolic | State^IsSymbolic + Year^IsSymbolic, data = stk_b, vcov = ~State)
    d2 <- feols(y ~ (z_MassCult + z_MassEcon) * IsSymbolic | State^IsSymbolic + CensusRegion^Year^IsSymbolic, data = stk_b, vcov = ~State)
    d4 <- feols(y ~ (z_MassCult + z_MassEcon) * IsSymbolic | State^IsSymbolic[Year_num] + Year^IsSymbolic, data = stk_b, vcov = ~State)
    wd1 <- wald_diff(d1, "z_MassCult:IsSymbolic", "z_MassEcon:IsSymbolic")
    wd2 <- wald_diff(d2, "z_MassCult:IsSymbolic", "z_MassEcon:IsSymbolic")
    wd4 <- wald_diff(d4, "z_MassCult:IsSymbolic", "z_MassEcon:IsSymbolic")
    est_mat[b, 4] <- wd1["diff"]; se_mat[b, 4] <- wd1["se"]
    est_mat[b, 5] <- wd2["diff"]; se_mat[b, 5] <- wd2["se"]
    est_mat[b, 6] <- wd4["diff"]; se_mat[b, 6] <- wd4["se"]
  }

  base_list <- list(
    Sym_TWFE  = c(coef(base_sym_s1)["z_MassCult"], se(base_sym_s1)["z_MassCult"], pvalue(base_sym_s1)["z_MassCult"]),
    Sym_RegYr = c(coef(base_sym_s2)["z_MassCult"], se(base_sym_s2)["z_MassCult"], pvalue(base_sym_s2)["z_MassCult"]),
    Sym_Trend = c(coef(base_sym_s4)["z_MassCult"], se(base_sym_s4)["z_MassCult"], pvalue(base_sym_s4)["z_MassCult"]),
    DD_TWFE   = c(w_dd_s1["diff"], w_dd_s1["se"], w_dd_s1["p"]),
    DD_RegYr  = c(w_dd_s2["diff"], w_dd_s2["se"], w_dd_s2["p"]),
    DD_Trend  = c(w_dd_s4["diff"], w_dd_s4["se"], w_dd_s4["p"])
  )
  for (k in names(base_list)) {
    rubin_rows[[length(rubin_rows) + 1]] <- rubin_combine(
      est_mat[, k], se_mat[, k], base_list[[k]][1], base_list[[k]][2], base_list[[k]][3]
    ) %>% mutate(rho = rho, model = k, .before = 1)
  }
}
rubin_w4a_df <- bind_rows(rubin_rows)
write_csv(rubin_w4a_df, file.path(out_dir, "kill_w4_1d_rubin_x_error.csv"))
print(rubin_w4a_df %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# Lag-2 IV on Symbolic_Score & 2x2 Double Difference (Full 50, 2000-2019)
iv_rows <- list()
for (fe_nm in c("S1_TWFE", "S2_RegYr", "S4_Trend")) {
  m_iv <- feols_safe(paste0("Symbolic_Score ~ 1 | ", fe_single[[fe_nm]], " | z_MassCult + z_MassEcon ~ z_MassCult_lag2 + z_MassEcon_lag2"),
                     dat_f0019, vcov = ~State)
  f_iv1 <- tryCatch(as.numeric(fitstat(m_iv, "ivf")[[1]]$stat), error = function(e) NA_real_)
  f_iv2 <- tryCatch(as.numeric(fitstat(m_iv, "ivf")[[2]]$stat), error = function(e) NA_real_)
  iv_rows[[length(iv_rows) + 1]] <- extract_term(m_iv, "fit_z_MassCult", list(model = "IV_Lag2_Symbolic", spec = fe_nm, ivf_cult = f_iv1, ivf_econ = f_iv2))

  # Stacked 2x2 IV: instrument the 4 terms (z_MassCult, z_MassEcon, z_MassCult:IsSymbolic, z_MassEcon:IsSymbolic)
  stk_iv <- stk_f0019 %>%
    mutate(
      c_sym = z_MassCult * IsSymbolic, e_sym = z_MassEcon * IsSymbolic,
      c_l2_sym = z_MassCult_lag2 * IsSymbolic, e_l2_sym = z_MassEcon_lag2 * IsSymbolic
    )
  m_iv_dd <- feols_safe(paste0("y ~ 1 | ", fe_stack[[fe_nm]], " | z_MassCult + z_MassEcon + c_sym + e_sym ~ z_MassCult_lag2 + z_MassEcon_lag2 + c_l2_sym + e_l2_sym"),
                        stk_iv, vcov = ~State)
  wd_iv <- wald_diff(m_iv_dd, "fit_c_sym", "fit_e_sym")
  iv_rows[[length(iv_rows) + 1]] <- tibble(
    term = "IV_Lag2_DoubleDiff", est = wd_iv["diff"], se = wd_iv["se"], t = wd_iv["t"], p = wd_iv["p"],
    n = if (!is.null(m_iv_dd)) nobs(m_iv_dd) else NA_integer_, r2w = NA_real_,
    model = "IV_Lag2_2x2_DD", spec = fe_nm, ivf_cult = f_iv1, ivf_econ = f_iv2
  )
}
iv_w4a_df <- bind_rows(iv_rows)
write_csv(iv_w4a_df, file.path(out_dir, "kill_w4_1d_lag2_iv.csv"))
cat("\n--- W4a: Lag-2 IV (Full 50, 2000-2019) ---\n")
print(iv_w4a_df %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 1E. ALTERNATIVE BINDING DEFINITIONS & FULL 50-STATE 22-ITEM IRT AUDIT
cat("\n--- W4a: Alternative Binding Definitions (Full 50 States) ---\n")
alt_bind_defs <- list(
  list(nm = "Bind2_RPSEERS_00_19",    col = "Binding_Score_RPSEERS",  dat = df %>% filter(Year >= 2000, Year <= 2019)),
  list(nm = "Bind3_AddCACar_02_19",   col = "Binding_Score_3item",    dat = df %>% filter(Year >= 2002, Year <= 2019)),
  list(nm = "Bind4_AddCapCar_06_19",  col = "Binding_Score_4item",    dat = df %>% filter(Year >= 2006, Year <= 2019)),
  list(nm = "Bind4_ZeroFill_00_19",   col = "Binding_Score_4item_ZF", dat = df %>% filter(Year >= 2000, Year <= 2019)),
  list(nm = "Bind2_CapCarOnly_06_19", col = "Binding_Score_CapCar",   dat = df %>% filter(Year >= 2006, Year <= 2019)),
  list(nm = "Bind2_BinRPS_EERS_00_19",col = "Binding_Score_BinRPS",   dat = df %>% filter(Year >= 2000, Year <= 2019))
)
alt_bind_rows <- list()
for (ab in alt_bind_defs) {
  stk_a <- make_stacked(ab$dat, "Symbolic_Score", ab$col)
  for (fe_nm in c("S1_TWFE", "S2_RegYr", "S4_Trend")) {
    m_b <- feols_safe(paste0(ab$col, " ~ z_MassCult + z_MassEcon | ", fe_single[[fe_nm]]), ab$dat, vcov = ~State)
    m_s <- feols_safe(paste0("y ~ (z_MassCult + z_MassEcon) * IsSymbolic | ", fe_stack[[fe_nm]]), stk_a, vcov = ~State)
    wd  <- wald_diff(m_s, "z_MassCult:IsSymbolic", "z_MassEcon:IsSymbolic")
    alt_bind_rows[[length(alt_bind_rows) + 1]] <- tibble(
      binding_def = ab$nm, spec = fe_nm, n_single = nobs(m_b),
      bind_b_cult = coef(m_b)["z_MassCult"], bind_p_cult = pvalue(m_b)["z_MassCult"],
      bind_b_econ = coef(m_b)["z_MassEcon"], bind_p_econ = pvalue(m_b)["z_MassEcon"],
      dd_est = wd["diff"], dd_se = wd["se"], dd_p = wd["p"]
    )
  }
}
alt_bind_df <- bind_rows(alt_bind_rows)
write_csv(alt_bind_df, file.path(out_dir, "kill_w4_1e_alt_binding_defs.csv"))
print(alt_bind_df %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# Full 50-state 22-item IRT Discrimination Audit (All items vs Binary-only!)
cat("\n--- W4a: Full 50-State (2000-2019) 22-Item IRT Discrimination Audit ---\n")
item_map <- tibble(
  col = c("climate_action_plan_21", "w_ghg_targets_21", "w4_environment_state_rps_21",
          "environment_ca_car_emissions_standards_21", "w4_electric_decoupling_21",
          "w4_gas_decoupling_21", "community_solar", "environment_ghg_cap_21",
          "netmeter_yearadopted_21", "environment_publicbenefit_funds_21",
          "w_low_income_ee_21", "ghg_standards_21", "EERS_target",
          "w_environment_solar_taxcredit_21", "RPS_binding", "w_ee_21", "w_gg_rr_21",
          "pace_21", "public_building_standards", "fgd_21", "w_complete_streets_21", "w_mgpo_21"),
  ITEM = c("climate_action_plan_21", "w_ghg_targets_21", "w4_environment_state_rps_21",
           "environment_CA_car_emissions_standards_21", "w4_electric_decoupling_21",
           "w4_gas_decoupling_21", "community_solar", "environment_ghg_cap_21",
           "netmeter_yearadopted_21", "environment_publicbenefit_funds_21",
           "w_low_income_ee_21", "ghg_standards_21", "x_eers",
           "w_Environment_Solar_TaxCredit_21", "x_RPS_targets_bindingonly", "w_ee_21", "w_gg_rr_21",
           "pace_21", "public_building_standards", "fgd_21", "w_complete_streets_21", "w_mgpo_21"),
  is_continuous = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE,
                    FALSE, FALSE, FALSE, FALSE, TRUE,  FALSE, TRUE,  FALSE, FALSE,
                    FALSE, FALSE, FALSE, FALSE, FALSE)
) %>% left_join(disc_irt %>% select(ITEM, irt_disc = est), by = "ITEM")

irt_item_rows <- list()
for (i in seq_len(nrow(item_map))) {
  col_nm <- item_map$col[i]
  if (!(col_nm %in% names(dat_f0019))) next
  vals <- dat_f0019[[col_nm]]
  if (all(is.na(vals)) || sd(vals, na.rm = TRUE) == 0) next
  tmp <- dat_f0019 %>% mutate(y_z = scale_ref(.data[[col_nm]], d_ref[[col_nm]]))
  tmp_bp <- bp_0019 %>% mutate(y_z = scale_ref(.data[[col_nm]], d_ref[[col_nm]]))
  m1 <- feols_safe("y_z ~ z_MassCult + z_MassEcon | State + Year", tmp, vcov = ~State)
  m2 <- feols_safe("y_z ~ z_MassCult + z_MassEcon | State + CensusRegion^Year", tmp, vcov = ~State)
  m3 <- feols_safe("y_z ~ z_MassCult + z_MassEcon | State[Year_num] + Year", tmp, vcov = ~State)
  mb <- feols_safe("y_z ~ z_MassCult + z_MassEcon | PairID^State + PairID^Year", tmp_bp, vcov = ~State + PairID)
  if (is.null(m1) || is.null(m2)) next
  irt_item_rows[[length(irt_item_rows) + 1]] <- tibble(
    col = col_nm, is_continuous = item_map$is_continuous[i], irt_disc = item_map$irt_disc[i], n = nobs(m1),
    b_cult_TWFE = coef(m1)["z_MassCult"], p_cult_TWFE = pvalue(m1)["z_MassCult"],
    b_econ_TWFE = coef(m1)["z_MassEcon"], p_econ_TWFE = pvalue(m1)["z_MassEcon"],
    b_cult_RegYr = coef(m2)["z_MassCult"], p_cult_RegYr = pvalue(m2)["z_MassCult"],
    b_econ_RegYr = coef(m2)["z_MassEcon"], p_econ_RegYr = pvalue(m2)["z_MassEcon"],
    b_cult_Trend = if (!is.null(m3)) coef(m3)["z_MassCult"] else NA_real_,
    b_econ_Trend = if (!is.null(m3)) coef(m3)["z_MassEcon"] else NA_real_,
    b_cult_BP = if (!is.null(mb)) coef(mb)["z_MassCult"] else NA_real_,
    b_econ_BP = if (!is.null(mb)) coef(mb)["z_MassEcon"] else NA_real_
  )
}
irt_item_df <- bind_rows(irt_item_rows) %>% arrange(desc(irt_disc))
write_csv(irt_item_df, file.path(out_dir, "kill_w4_1e_irt_22item_audit.csv"))
print(irt_item_df %>% select(col, is_continuous, irt_disc, b_cult_TWFE, b_econ_TWFE, b_cult_RegYr, b_econ_RegYr, b_cult_BP) %>%
        mutate(across(where(is.numeric), ~round(.x, 3))) %>% as.data.frame(), row.names = FALSE)

irt_cor_summary <- map_dfr(list(
  list(nm = "All_Items", dat = irt_item_df),
  list(nm = "Binary_Ordinal_Only", dat = irt_item_df %>% filter(!is_continuous))
), function(g) {
  d <- g$dat
  tibble(
    subset = g$nm, n_items = nrow(d),
    cor_disc_bCult_TWFE  = cor(d$irt_disc, d$b_cult_TWFE, use = "complete.obs"),
    p_disc_bCult_TWFE    = cor.test(d$irt_disc, d$b_cult_TWFE)$p.value,
    cor_disc_bCult_RegYr = cor(d$irt_disc, d$b_cult_RegYr, use = "complete.obs"),
    p_disc_bCult_RegYr   = cor.test(d$irt_disc, d$b_cult_RegYr)$p.value,
    cor_disc_bCult_Trend = cor(d$irt_disc, d$b_cult_Trend, use = "complete.obs"),
    p_disc_bCult_Trend   = cor.test(d$irt_disc, d$b_cult_Trend)$p.value,
    cor_disc_bCult_BP    = cor(d$irt_disc, d$b_cult_BP, use = "complete.obs"),
    p_disc_bCult_BP      = cor.test(d$irt_disc, d$b_cult_BP)$p.value,
    cor_disc_bEcon_RegYr = cor(d$irt_disc, d$b_econ_RegYr, use = "complete.obs"),
    p_disc_bEcon_RegYr   = cor.test(d$irt_disc, d$b_econ_RegYr)$p.value,
    spearman_bCult_RegYr = cor(d$irt_disc, d$b_cult_RegYr, method = "spearman", use = "complete.obs")
  )
})
write_csv(irt_cor_summary, file.path(out_dir, "kill_w4_1e_irt_cor_summary.csv"))
cat("\n--- W4a: IRT Discrimination Correlation Summary (All Items vs Binary/Ordinal Only) ---\n")
print(irt_cor_summary %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 1F. W4a Lead-1/Lead-2 Placebos, 50-State LOSO, B=500 Permutation RI, sensemakr
cat("\n--- W4a: Lead-1/Lead-2 Placebos & 50-State LOSO (Full 50, 2000-2019) ---\n")
w4a_lead_rows <- list()
for (fe_nm in c("S1_TWFE", "S2_RegYr", "S4_Trend")) {
  m_l1 <- feols_safe(paste0("Symbolic_Score ~ z_MassCult_lag1 + z_MassCult_lead1 + z_MassEcon_lag1 + z_MassEcon_lead1 | ", fe_single[[fe_nm]]), dat_f0019, vcov = ~State)
  m_l2 <- feols_safe(paste0("Symbolic_Score ~ z_MassCult_lag1 + z_MassCult_lead2 + z_MassEcon_lag1 + z_MassEcon_lead2 | ", fe_single[[fe_nm]]), dat_f0019, vcov = ~State)
  w4a_lead_rows[[length(w4a_lead_rows) + 1]] <- extract_term(m_l1, "z_MassCult_lead1", list(test = "Lead1_Cult_on_Symbolic", spec = fe_nm))
  w4a_lead_rows[[length(w4a_lead_rows) + 1]] <- extract_term(m_l2, "z_MassCult_lead2", list(test = "Lead2_Cult_on_Symbolic", spec = fe_nm))

  # 2x2 Lead1 & Lead2
  m_dd_l1 <- feols_safe(paste0("y ~ (z_MassCult_lag1 + z_MassCult_lead1 + z_MassEcon_lag1 + z_MassEcon_lead1) * IsSymbolic | ", fe_stack[[fe_nm]]), stk_f0019, vcov = ~State)
  m_dd_l2 <- feols_safe(paste0("y ~ (z_MassCult_lag1 + z_MassCult_lead2 + z_MassEcon_lag1 + z_MassEcon_lead2) * IsSymbolic | ", fe_stack[[fe_nm]]), stk_f0019, vcov = ~State)
  w1 <- wald_diff(m_dd_l1, "z_MassCult_lead1:IsSymbolic", "z_MassEcon_lead1:IsSymbolic")
  w2 <- wald_diff(m_dd_l2, "z_MassCult_lead2:IsSymbolic", "z_MassEcon_lead2:IsSymbolic")
  w4a_lead_rows[[length(w4a_lead_rows) + 1]] <- tibble(term = "DD_Lead1", est = w1["diff"], se = w1["se"], t = w1["t"], p = w1["p"], n = nobs(m_dd_l1), r2w = NA_real_, test = "Lead1_2x2_DD", spec = fe_nm)
  w4a_lead_rows[[length(w4a_lead_rows) + 1]] <- tibble(term = "DD_Lead2", est = w2["diff"], se = w2["se"], t = w2["t"], p = w2["p"], n = nobs(m_dd_l2), r2w = NA_real_, test = "Lead2_2x2_DD", spec = fe_nm)
}
w4a_lead_df <- bind_rows(w4a_lead_rows)
write_csv(w4a_lead_df, file.path(out_dir, "kill_w4_1f_placebos_w4a.csv"))
print(w4a_lead_df %>% select(test, spec, est, se, t, p, n) %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 50-State LOSO for W4a
stk_u_f0020 <- make_stacked(df %>% filter(Year >= 2000), "Symbolic_Score", "Utility_Incentive_Score")
w4a_loso_df <- bind_rows(
  run_loso_term("Symbolic_Score ~ z_MassCult + z_MassEcon | State + Year", dat_f0019, "z_MassCult") %>% mutate(test = "Sym_Cult_TWFE", .before = 1),
  run_loso_term("Symbolic_Score ~ z_MassCult + z_MassEcon | State + CensusRegion^Year", dat_f0019, "z_MassCult") %>% mutate(test = "Sym_Cult_RegYr", .before = 1),
  run_loso_term("Symbolic_Score ~ z_MassCult + z_MassEcon | State[Year_num] + Year", dat_f0019, "z_MassCult") %>% mutate(test = "Sym_Cult_Trend", .before = 1),
  run_loso_wald("y ~ (z_MassCult + z_MassEcon) * IsSymbolic | State^IsSymbolic + Year^IsSymbolic", stk_f0019, "z_MassCult:IsSymbolic", "z_MassEcon:IsSymbolic") %>% mutate(test = "DD_2x2_TWFE", .before = 1),
  run_loso_wald("y ~ (z_MassCult + z_MassEcon) * IsSymbolic | State^IsSymbolic + CensusRegion^Year^IsSymbolic", stk_f0019, "z_MassCult:IsSymbolic", "z_MassEcon:IsSymbolic") %>% mutate(test = "DD_2x2_RegYr", .before = 1),
  run_loso_wald("y ~ (z_MassCult + z_MassEcon) * IsSymbolic | State^IsSymbolic[Year_num] + Year^IsSymbolic", stk_f0019, "z_MassCult:IsSymbolic", "z_MassEcon:IsSymbolic") %>% mutate(test = "DD_2x2_Trend", .before = 1),
  run_loso_term("y ~ UnifiedRep * IsSymbolic | State^IsSymbolic + Year^IsSymbolic", stk_u_f0020, "UnifiedRep:IsSymbolic") %>% mutate(test = "URep_SymVsUtil_TWFE", .before = 1),
  run_loso_term("y ~ UnifiedRep * IsSymbolic | State^IsSymbolic + CensusRegion^Year^IsSymbolic", stk_u_f0020, "UnifiedRep:IsSymbolic") %>% mutate(test = "URep_SymVsUtil_RegYr", .before = 1)
)
write_csv(w4a_loso_df, file.path(out_dir, "kill_w4_1f_loso50_w4a.csv"))
cat("\n--- W4a: 50-State LOSO Summary ---\n")
print(w4a_loso_df %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# ==============================================================================
# PART 2: KILL-TEST CLAIM W4b — MILDENBERGER'S LABOR SPLIT (UnifiedRep x Unions)
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 2: CLAIM W4b — MILDENBERGER'S PUBLIC-vs-MANUFACTURING UNION SPLIT\n")
cat("================================================================================\n")

w4b_splits <- list(
  list(nm = "Discovery_40st_00_16", dat = df %>% filter(in_discovery == TRUE, Year >= 2000)),
  list(nm = "HoldoutA_10st_00_16",  dat = df %>% filter(holdout_state == TRUE, Year >= 2000, Year <= 2016)),
  list(nm = "HoldoutA_10st_00_20",  dat = df %>% filter(holdout_state == TRUE, Year >= 2000)),
  list(nm = "HoldoutB_40st_17_20",  dat = df %>% filter(holdout_state == FALSE, Year >= 2017)),
  list(nm = "HoldoutB_50st_17_20",  dat = df %>% filter(Year >= 2017)),
  list(nm = "Full50_00_20",         dat = df %>% filter(Year >= 2000))
)

rhs_nohr   <- "UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Union_Con"
rhs_fullhr <- paste0("UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + ",
                     "UnifiedRep:z_Base_Ideology + UnifiedRep:z_Base_MassCult + UnifiedRep:z_Base_MfgGDP + ",
                     "UnifiedRep:z_Base_CoalShare + UnifiedRep:z_Base_GovComp")
rhs_tvlag1 <- "UnifiedRep * z_Union_Public_lag1 + UnifiedRep * z_Union_Mfg_lag1"
rhs_tvcurr <- "UnifiedRep * z_Union_Public + UnifiedRep * z_Union_Mfg"

w4b_rows <- list()
for (sp in w4b_splits) {
  for (mdl in list(
    list(nm = "Base_NoHR",   rhs = rhs_nohr,   tp = "UnifiedRep:z_Base_Union_Public", tm = "UnifiedRep:z_Base_Union_Mfg"),
    list(nm = "Base_FullHR", rhs = rhs_fullhr, tp = "UnifiedRep:z_Base_Union_Public", tm = "UnifiedRep:z_Base_Union_Mfg"),
    list(nm = "TV_Lag1",     rhs = rhs_tvlag1, tp = "UnifiedRep:z_Union_Public_lag1", tm = "UnifiedRep:z_Union_Mfg_lag1"),
    list(nm = "TV_Current",  rhs = rhs_tvcurr, tp = "UnifiedRep:z_Union_Public",      tm = "UnifiedRep:z_Union_Mfg")
  )) {
    for (fe_nm in names(fe_single)) {
      m <- feols_safe(paste0("Binding_Score_RPSEERS ~ ", mdl$rhs, " | ", fe_single[[fe_nm]]), sp$dat, vcov = ~State)
      if (is.null(m)) next
      wd <- wald_diff(m, mdl$tp, mdl$tm)
      ct <- coeftable(m)
      w4b_rows[[length(w4b_rows) + 1]] <- tibble(
        split = sp$nm, model = mdl$nm, spec = fe_nm, outcome = "Binding_Score_RPSEERS", n = nobs(m),
        pub_est = if (mdl$tp %in% rownames(ct)) ct[mdl$tp, 1] else NA_real_,
        pub_se  = if (mdl$tp %in% rownames(ct)) ct[mdl$tp, 2] else NA_real_,
        pub_p   = if (mdl$tp %in% rownames(ct)) ct[mdl$tp, 4] else NA_real_,
        mfg_est = if (mdl$tm %in% rownames(ct)) ct[mdl$tm, 1] else NA_real_,
        mfg_se  = if (mdl$tm %in% rownames(ct)) ct[mdl$tm, 2] else NA_real_,
        mfg_p   = if (mdl$tm %in% rownames(ct)) ct[mdl$tm, 4] else NA_real_,
        wedge_est = wd["diff"], wedge_se = wd["se"], wedge_p = wd["p"]
      )
    }
  }
}

# Border Pairs (107 pairs) for W4b: PairID^Year + State AND PairID^Year + PairID^State
for (bp_fe in list(
  list(nm = "BP107_PairYr_State",     fe = "PairID^Year + State"),
  list(nm = "BP107_PairYr_PairState", fe = "PairID^Year + PairID^State")
)) {
  for (mdl in list(
    list(nm = "Base_NoHR",   rhs = rhs_nohr,   tp = "UnifiedRep:z_Base_Union_Public", tm = "UnifiedRep:z_Base_Union_Mfg"),
    list(nm = "Base_FullHR", rhs = rhs_fullhr, tp = "UnifiedRep:z_Base_Union_Public", tm = "UnifiedRep:z_Base_Union_Mfg"),
    list(nm = "TV_Lag1",     rhs = rhs_tvlag1, tp = "UnifiedRep:z_Union_Public_lag1", tm = "UnifiedRep:z_Union_Mfg_lag1")
  )) {
    m <- feols_safe(paste0("Binding_Score_RPSEERS ~ ", mdl$rhs, " | ", bp_fe$fe), bp_0020, vcov = ~State + PairID)
    if (is.null(m)) next
    wd <- wald_diff(m, mdl$tp, mdl$tm)
    ct <- coeftable(m)
    w4b_rows[[length(w4b_rows) + 1]] <- tibble(
      split = "BP107_Full_00_20", model = mdl$nm, spec = bp_fe$nm, outcome = "Binding_Score_RPSEERS", n = nobs(m),
      pub_est = if (mdl$tp %in% rownames(ct)) ct[mdl$tp, 1] else NA_real_,
      pub_se  = if (mdl$tp %in% rownames(ct)) ct[mdl$tp, 2] else NA_real_,
      pub_p   = if (mdl$tp %in% rownames(ct)) ct[mdl$tp, 4] else NA_real_,
      mfg_est = if (mdl$tm %in% rownames(ct)) ct[mdl$tm, 1] else NA_real_,
      mfg_se  = if (mdl$tm %in% rownames(ct)) ct[mdl$tm, 2] else NA_real_,
      mfg_p   = if (mdl$tm %in% rownames(ct)) ct[mdl$tm, 4] else NA_real_,
      wedge_est = wd["diff"], wedge_se = wd["se"], wedge_p = wd["p"]
    )
  }
}

# Alternative outcomes on Full50_00_20 for W4b
df_f0020 <- df %>% filter(Year >= 2000)
for (y in c("RPS_binding", "EERS_target", "Binding_Score_4item", "climate_irt", "Symbolic_Score")) {
  for (fe_nm in c("S1_TWFE", "S2_RegYr")) {
    m <- feols_safe(paste0(y, " ~ ", rhs_fullhr, " | ", fe_single[[fe_nm]]), df_f0020, vcov = ~State)
    if (is.null(m)) next
    tp <- "UnifiedRep:z_Base_Union_Public"; tm <- "UnifiedRep:z_Base_Union_Mfg"
    wd <- wald_diff(m, tp, tm); ct <- coeftable(m)
    w4b_rows[[length(w4b_rows) + 1]] <- tibble(
      split = "Full50_00_20", model = "Base_FullHR", spec = fe_nm, outcome = y, n = nobs(m),
      pub_est = ct[tp, 1], pub_se = ct[tp, 2], pub_p = ct[tp, 4],
      mfg_est = ct[tm, 1], mfg_se = ct[tm, 2], mfg_p = ct[tm, 4],
      wedge_est = wd["diff"], wedge_se = wd["se"], wedge_p = wd["p"]
    )
  }
}

w4b_df <- bind_rows(w4b_rows)
write_csv(w4b_df, file.path(out_dir, "kill_w4_2a_labor_split.csv"))
cat("\n--- W4b: UnifiedRep x (Base_Union_Public vs Base_Union_Mfg) on Binding_Score_RPSEERS ---\n")
print(w4b_df %>% filter(outcome == "Binding_Score_RPSEERS", model %in% c("Base_NoHR", "Base_FullHR", "TV_Lag1")) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 2C. Rust-Belt / Act-10 Exclusion Forensics + Lead-1/Lead-2 Placebos + 50-State LOSO
cat("\n--- W4b: Rust-Belt Exclusions (WI, OH, MI, IN, NY) & Lead Placebos (Full50 2000-2020) ---\n")
excl_sets <- list(
  list(nm = "Full50_All",         drop = character(0)),
  list(nm = "Drop_WI",            drop = "WI"),
  list(nm = "Drop_OH",            drop = "OH"),
  list(nm = "Drop_MI",            drop = "MI"),
  list(nm = "Drop_IN",            drop = "IN"),
  list(nm = "Drop_NY",            drop = "NY"),
  list(nm = "Drop_WI_OH",         drop = c("WI", "OH")),
  list(nm = "Drop_WI_OH_MI_IN_NY",drop = c("WI", "OH", "MI", "IN", "NY"))
)
w4b_excl_rows <- map_dfr(excl_sets, function(ex) {
  sub <- df_f0020 %>% filter(!(State %in% ex$drop))
  map_dfr(c("S1_TWFE", "S2_RegYr", "S4_Trend"), function(fe_nm) {
    m <- feols_safe(paste0("Binding_Score_RPSEERS ~ ", rhs_fullhr, " | ", fe_single[[fe_nm]]), sub, vcov = ~State)
    tp <- "UnifiedRep:z_Base_Union_Public"; tm <- "UnifiedRep:z_Base_Union_Mfg"
    wd <- wald_diff(m, tp, tm); ct <- coeftable(m)
    tibble(
      subset = ex$nm, spec = fe_nm, n = nobs(m),
      pub_est = ct[tp, 1], pub_p = ct[tp, 4],
      mfg_est = ct[tm, 1], mfg_p = ct[tm, 4],
      wedge_est = wd["diff"], wedge_p = wd["p"]
    )
  })
})
write_csv(w4b_excl_rows, file.path(out_dir, "kill_w4_2c_rustbelt_exclusions.csv"))
print(w4b_excl_rows %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# Lead-1 & Lead-2 Placebos for W4b
w4b_lead_rows <- map_dfr(c("S1_TWFE", "S2_RegYr"), function(fe_nm) {
  m1 <- feols_safe(paste0("Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep_lead1 + ",
                          "UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + ",
                          "UnifiedRep_lead1:z_Base_Union_Public + UnifiedRep_lead1:z_Base_Union_Mfg | ", fe_single[[fe_nm]]),
                   df_f0020, vcov = ~State)
  m2 <- feols_safe(paste0("Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep_lead2 + ",
                          "UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + ",
                          "UnifiedRep_lead2:z_Base_Union_Public + UnifiedRep_lead2:z_Base_Union_Mfg | ", fe_single[[fe_nm]]),
                   df_f0020, vcov = ~State)
  bind_rows(
    extract_term(m1, "UnifiedRep_lead1:z_Base_Union_Public", list(test = "Lead1_Pub", spec = fe_nm)),
    extract_term(m1, "UnifiedRep_lead1:z_Base_Union_Mfg",    list(test = "Lead1_Mfg", spec = fe_nm)),
    extract_term(m2, "UnifiedRep_lead2:z_Base_Union_Public", list(test = "Lead2_Pub", spec = fe_nm)),
    extract_term(m2, "UnifiedRep_lead2:z_Base_Union_Mfg",    list(test = "Lead2_Mfg", spec = fe_nm))
  )
})
write_csv(w4b_lead_rows, file.path(out_dir, "kill_w4_2d_placebos_w4b.csv"))
cat("\n--- W4b: Lead-1 & Lead-2 Placebos (Full50 2000-2020) ---\n")
print(w4b_lead_rows %>% select(test, spec, est, se, t, p, n) %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 50-State LOSO for W4b
w4b_loso_df <- bind_rows(
  run_loso_term(paste0("Binding_Score_RPSEERS ~ ", rhs_fullhr, " | State + Year"), df_f0020, "UnifiedRep:z_Base_Union_Public") %>% mutate(test = "FullHR_Pub_TWFE", .before = 1),
  run_loso_term(paste0("Binding_Score_RPSEERS ~ ", rhs_fullhr, " | State + Year"), df_f0020, "UnifiedRep:z_Base_Union_Mfg")    %>% mutate(test = "FullHR_Mfg_TWFE", .before = 1),
  run_loso_wald(paste0("Binding_Score_RPSEERS ~ ", rhs_fullhr, " | State + Year"), df_f0020, "UnifiedRep:z_Base_Union_Public", "UnifiedRep:z_Base_Union_Mfg") %>% mutate(test = "FullHR_Wedge_TWFE", .before = 1),
  run_loso_term(paste0("Binding_Score_RPSEERS ~ ", rhs_fullhr, " | State + CensusRegion^Year"), df_f0020, "UnifiedRep:z_Base_Union_Public") %>% mutate(test = "FullHR_Pub_RegYr", .before = 1),
  run_loso_term(paste0("Binding_Score_RPSEERS ~ ", rhs_fullhr, " | State + CensusRegion^Year"), df_f0020, "UnifiedRep:z_Base_Union_Mfg")    %>% mutate(test = "FullHR_Mfg_RegYr", .before = 1),
  run_loso_wald(paste0("Binding_Score_RPSEERS ~ ", rhs_fullhr, " | State + CensusRegion^Year"), df_f0020, "UnifiedRep:z_Base_Union_Public", "UnifiedRep:z_Base_Union_Mfg") %>% mutate(test = "FullHR_Wedge_RegYr", .before = 1)
)
write_csv(w4b_loso_df, file.path(out_dir, "kill_w4_2d_loso50_w4b.csv"))
cat("\n--- W4b: 50-State LOSO Summary ---\n")
print(w4b_loso_df %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# ==============================================================================
# PART 3: KILL-TEST CLAIM W4c — SENATE DEMOCRATIC CAUCUS SKEWNESS (Dem_Skew_S)
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 3: CLAIM W4c — SENATE DEMOCRATIC CAUCUS SKEWNESS (Dem_Skew_S -> climate_irt)\n")
cat("================================================================================\n")

w4c_splits <- list(
  list(nm = "Discovery_40st_99_16", dat = df %>% filter(in_discovery == TRUE, Year >= 1999)),
  list(nm = "HoldoutA_10st_99_16",  dat = df %>% filter(holdout_state == TRUE, Year >= 1999, Year <= 2016)),
  list(nm = "HoldoutA_10st_99_20",  dat = df %>% filter(holdout_state == TRUE, Year >= 1999)),
  list(nm = "HoldoutB_40st_17_20",  dat = df %>% filter(holdout_state == FALSE, Year >= 2017)),
  list(nm = "HoldoutB_50st_17_20",  dat = df %>% filter(Year >= 2017)),
  list(nm = "Full50_99_20",         dat = df %>% filter(Year >= 1999))
)

rhs_skew_base <- "Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem"
rhs_skew_none <- "Dem_Skew_S"
rhs_skew_ks   <- "Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem + DemSD + sen_chamber_error + z_MassCult + z_MassEcon"

w4c_rows <- list()
for (sp in w4c_splits) {
  for (fe_nm in names(fe_single)) {
    m1 <- feols_safe(paste0("climate_irt ~ ", rhs_skew_base, " | ", fe_single[[fe_nm]]), sp$dat, vcov = ~State)
    m0 <- feols_safe(paste0("climate_irt ~ ", rhs_skew_none, " | ", fe_single[[fe_nm]]), sp$dat, vcov = ~State)
    w4c_rows[[length(w4c_rows) + 1]] <- extract_term(m1, "Dem_Skew_S", list(split = sp$nm, model = "CtrlMed", spec = fe_nm))
    w4c_rows[[length(w4c_rows) + 1]] <- extract_term(m0, "Dem_Skew_S", list(split = sp$nm, model = "NoCtrls", spec = fe_nm))
  }
  mks <- feols_safe(paste0("climate_irt ~ ", rhs_skew_ks, " | State + CensusRegion^Year"), sp$dat, vcov = ~State)
  w4c_rows[[length(w4c_rows) + 1]] <- extract_term(mks, "Dem_Skew_S", list(split = sp$nm, model = "KitchenSink", spec = "S2_RegYr"))
}

# 107 Border Pairs for W4c (Full50 1999-2020)
bp_9920 <- make_border_panel(df %>% filter(Year >= 1999), borders)
for (bp_fe in list(
  list(nm = "BP107_PairSt_PairYr", fe = "PairID^State + PairID^Year"),
  list(nm = "BP107_State_PairYr",  fe = "State + PairID^Year")
)) {
  m_bp <- feols_safe(paste0("climate_irt ~ ", rhs_skew_base, " | ", bp_fe$fe), bp_9920, vcov = ~State + PairID)
  w4c_rows[[length(w4c_rows) + 1]] <- extract_term(m_bp, "Dem_Skew_S", list(split = "BP107_Full_99_20", model = "CtrlMed", spec = bp_fe$nm))
}

w4c_df <- bind_rows(w4c_rows)
write_csv(w4c_df, file.path(out_dir, "kill_w4_3a_dem_skew_splits.csv"))
cat("\n--- W4c: Dem_Skew_S -> climate_irt Across Splits, FE Ladder & 107 Border Pairs ---\n")
print(w4c_df %>% filter(model %in% c("CtrlMed", "KitchenSink")) %>%
        select(split, model, spec, est, se, t, p, n) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 3B. TINY-CAUCUS / RED-SUPERMAJORITY OUTLIER FORENSICS (THE KILLER ATTACK!)
cat("\n--- W4c: Tiny-Caucus / Red-Supermajority Outlier Forensics (Full 50, 1999-2020) ---\n")
df_f9920 <- df %>% filter(Year >= 1999)

# Print top 15 states by within-state SD of Dem_Skew_S + mean SenateMajorityRep + mean sen_chamber
skew_state_diag <- df_f9920 %>%
  group_by(State, holdout_state) %>%
  summarise(
    sd_skew = sd(Dem_Skew_S, na.rm = TRUE),
    max_abs_skew = max(abs(Dem_Skew_S), na.rm = TRUE),
    mean_skew = mean(Dem_Skew_S, na.rm = TRUE),
    pct_SenRep = round(100 * mean(SenateMajorityRep == 1, na.rm = TRUE), 1),
    mean_sen_ch = mean(sen_chamber, na.rm = TRUE),
    d_irt = max(climate_irt, na.rm = TRUE) - min(climate_irt, na.rm = TRUE),
    .groups = "drop"
  ) %>% arrange(desc(sd_skew))
write_csv(skew_state_diag, file.path(out_dir, "kill_w4_3b_skew_state_diagnostics.csv"))
cat("Top 15 states by within-state SD of Dem_Skew_S:\n")
print(head(skew_state_diag, 15) %>% mutate(across(where(is.numeric), ~round(.x, 3))) %>% as.data.frame(), row.names = FALSE)

top5_sd_states  <- skew_state_diag$State[1:5]
top10_sd_states <- skew_state_diag$State[1:10]
red_super_states <- skew_state_diag %>% filter(pct_SenRep >= 80, mean_sen_ch > 0.35) %>% pull(State)
deep_red_states  <- skew_state_diag %>% filter(pct_SenRep == 100) %>% pull(State)
cat("Always-Rep Senate states (N=", length(deep_red_states), "):", paste(deep_red_states, collapse = ", "), "\n")
cat("Red-supermajority states (pct_SenRep>=80 & sen_ch>0.35, N=", length(red_super_states), "):", paste(red_super_states, collapse = ", "), "\n")

q01 <- quantile(df_f9920$Dem_Skew_S, 0.01, na.rm = TRUE); q99 <- quantile(df_f9920$Dem_Skew_S, 0.99, na.rm = TRUE)
q05 <- quantile(df_f9920$Dem_Skew_S, 0.05, na.rm = TRUE); q95 <- quantile(df_f9920$Dem_Skew_S, 0.95, na.rm = TRUE)

df_f9920_w <- df_f9920 %>%
  mutate(
    Dem_Skew_S_win1 = pmin(pmax(Dem_Skew_S, q01), q99),
    Dem_Skew_S_win5 = pmin(pmax(Dem_Skew_S, q05), q95)
  )

w4c_outlier_tests <- list(
  list(nm = "Full50_Base",                 dat = df_f9920, fml_rhs = rhs_skew_base, trm = "Dem_Skew_S"),
  list(nm = "Dem_MINORITY_Only (SenRep=1)",dat = df_f9920 %>% filter(SenateMajorityRep == 1), fml_rhs = rhs_skew_base, trm = "Dem_Skew_S"),
  list(nm = "Dem_MAJORITY_Only (SenRep=0)",dat = df_f9920 %>% filter(SenateMajorityRep == 0), fml_rhs = rhs_skew_base, trm = "Dem_Skew_S"),
  list(nm = "Drop_AlwaysRep_States",       dat = df_f9920 %>% filter(!(State %in% deep_red_states)), fml_rhs = rhs_skew_base, trm = "Dem_Skew_S"),
  list(nm = "Drop_RedSupermaj_States",     dat = df_f9920 %>% filter(!(State %in% red_super_states)), fml_rhs = rhs_skew_base, trm = "Dem_Skew_S"),
  list(nm = "Drop_Top5_SD_Skew_States",    dat = df_f9920 %>% filter(!(State %in% top5_sd_states)), fml_rhs = rhs_skew_base, trm = "Dem_Skew_S"),
  list(nm = "Drop_Top10_SD_Skew_States",   dat = df_f9920 %>% filter(!(State %in% top10_sd_states)), fml_rhs = rhs_skew_base, trm = "Dem_Skew_S"),
  list(nm = "Trim_AbsSkew_lt_0.15",        dat = df_f9920 %>% filter(abs(Dem_Skew_S) < 0.15), fml_rhs = rhs_skew_base, trm = "Dem_Skew_S"),
  list(nm = "Trim_AbsSkew_lt_0.10",        dat = df_f9920 %>% filter(abs(Dem_Skew_S) < 0.10), fml_rhs = rhs_skew_base, trm = "Dem_Skew_S"),
  list(nm = "Winsorize_1_99",              dat = df_f9920_w, fml_rhs = "Dem_Skew_S_win1 + Rep_Skew_S + sen_chamber + sen_rep + sen_dem", trm = "Dem_Skew_S_win1"),
  list(nm = "Winsorize_5_95",              dat = df_f9920_w, fml_rhs = "Dem_Skew_S_win5 + Rep_Skew_S + sen_chamber + sen_rep + sen_dem", trm = "Dem_Skew_S_win5"),
  list(nm = "Decomp_sen_dem_mean_alone",   dat = df_f9920, fml_rhs = "sen_dem_mean + sen_chamber + sen_rep", trm = "sen_dem_mean"),
  list(nm = "Decomp_sen_dem_median_alone", dat = df_f9920, fml_rhs = "sen_dem + sen_chamber + sen_rep", trm = "sen_dem"),
  list(nm = "Decomp_BOTH_mean",            dat = df_f9920, fml_rhs = "sen_dem_mean + sen_dem + sen_chamber + sen_rep", trm = "sen_dem_mean"),
  list(nm = "Decomp_BOTH_median",          dat = df_f9920, fml_rhs = "sen_dem_mean + sen_dem + sen_chamber + sen_rep", trm = "sen_dem"),
  list(nm = "Placebo_Lead1",               dat = df_f9920, fml_rhs = "Dem_Skew_S + Dem_Skew_S_lead1 + Rep_Skew_S + sen_chamber + sen_rep + sen_dem", trm = "Dem_Skew_S_lead1"),
  list(nm = "Placebo_Lead2",               dat = df_f9920, fml_rhs = "Dem_Skew_S + Dem_Skew_S_lead2 + Rep_Skew_S + sen_chamber + sen_rep + sen_dem", trm = "Dem_Skew_S_lead2"),
  list(nm = "Lag1_DemSkewS",               dat = df_f9920, fml_rhs = "Dem_Skew_S_lag1 + Rep_Skew_S_lag1 + sen_chamber_lag1 + sen_rep + sen_dem", trm = "Dem_Skew_S_lag1")
)

w4c_out_df <- map_dfr(w4c_outlier_tests, function(ot) {
  map_dfr(c("S1_TWFE", "S2_RegYr", "S4_Trend"), function(fe_nm) {
    m <- feols_safe(paste0("climate_irt ~ ", ot$fml_rhs, " | ", fe_single[[fe_nm]]), ot$dat, vcov = ~State)
    extract_term(m, ot$trm, list(test = ot$nm, spec = fe_nm))
  })
})
# Also test W4c across alternative outcomes (Full50 1999-2020)
w4c_y_df <- map_dfr(c("Symbolic_Score", "Binding_Score_RPSEERS", "RPS_binding", "Utility_Incentive_Score",
                      "Pol_MandateCount", "policy_updated_social", "policy_updated_economic"), function(y) {
  map_dfr(c("S1_TWFE", "S2_RegYr", "S4_Trend"), function(fe_nm) {
    m <- feols_safe(paste0(y, " ~ ", rhs_skew_base, " | ", fe_single[[fe_nm]]), df_f9920, vcov = ~State)
    extract_term(m, "Dem_Skew_S", list(test = paste0("DV_", y), spec = fe_nm))
  })
})
w4c_forensics_df <- bind_rows(w4c_out_df, w4c_y_df)
write_csv(w4c_forensics_df, file.path(out_dir, "kill_w4_3b_dem_skew_forensics.csv"))
print(w4c_forensics_df %>% filter(spec %in% c("S1_TWFE", "S2_RegYr", "S4_Trend")) %>%
        select(test, spec, est, se, t, p, n) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 3C. B&W 200 POSTERIOR DRAWS FOR W4c (Full 50, 1999-2020, S1/S2/S4)
cat("\n--- W4c: Bergquist & Warshaw 200 Posterior Draws (Rubin Rules, Full 50, 1999-2020) ---\n")
post_wide <- post_raw %>%
  filter(abb %in% unique(df$State), year >= 1999, year <= 2020) %>%
  select(State = abb, Year = year, .draw, value) %>%
  pivot_wider(names_from = .draw, values_from = value, names_prefix = "draw_")
draw_cols <- setdiff(names(post_wide), c("State", "Year"))

dat_post <- df_f9920 %>%
  filter(!is.na(Dem_Skew_S), !is.na(Rep_Skew_S), !is.na(sen_chamber), !is.na(sen_rep), !is.na(sen_dem)) %>%
  left_join(post_wide, by = c("State", "Year"))

w4c_post_rows <- map_dfr(c("S1_TWFE", "S2_RegYr", "S4_Trend"), function(fe_nm) {
  m0 <- feols_safe(paste0("climate_irt ~ ", rhs_skew_base, " | ", fe_single[[fe_nm]]), dat_post, vcov = ~State)
  b0 <- coef(m0)["Dem_Skew_S"]; se0 <- se(m0)["Dem_Skew_S"]; p0 <- pvalue(m0)["Dem_Skew_S"]
  ests <- numeric(length(draw_cols)); ses <- numeric(length(draw_cols))
  for (i in seq_along(draw_cols)) {
    dc <- draw_cols[i]
    m <- feols(as.formula(paste0(dc, " ~ ", rhs_skew_base, " | ", fe_single[[fe_nm]])), data = dat_post, vcov = ~State)
    ests[i] <- coef(m)["Dem_Skew_S"]
    ses[i]  <- se(m)["Dem_Skew_S"]
  }
  rubin_combine(ests, ses, b0, se0, p0) %>% mutate(spec = fe_nm, .before = 1)
})
write_csv(w4c_post_rows, file.path(out_dir, "kill_w4_3c_bw_posterior200.csv"))
print(w4c_post_rows %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 3D. 50-State LOSO for W4c
w4c_loso_df <- bind_rows(
  run_loso_term(paste0("climate_irt ~ ", rhs_skew_base, " | State + Year"), df_f9920, "Dem_Skew_S") %>% mutate(test = "DemSkewS_TWFE", .before = 1),
  run_loso_term(paste0("climate_irt ~ ", rhs_skew_base, " | State + CensusRegion^Year"), df_f9920, "Dem_Skew_S") %>% mutate(test = "DemSkewS_RegYr", .before = 1),
  run_loso_term(paste0("climate_irt ~ ", rhs_skew_base, " | State[Year_num] + Year"), df_f9920, "Dem_Skew_S") %>% mutate(test = "DemSkewS_Trend", .before = 1)
)
write_csv(w4c_loso_df, file.path(out_dir, "kill_w4_3d_loso50_w4c.csv"))
cat("\n--- W4c: 50-State LOSO Summary ---\n")
print(w4c_loso_df %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# ==============================================================================
# PART 4: B = 500 STATE-BLOCK PERMUTATION RI (ALL THREE CLAIMS: W4a, W4b, W4c)
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 4: B = 500 STATE-BLOCK PERMUTATION RANDOMIZATION INFERENCE (FULL 50 STATES)\n")
cat("================================================================================\n")
set.seed(20260403)
B_ri <- 500L

# 4A. W4a RI: permute (z_MassCult, z_MassEcon) state trajectories across 50 states
sts_50 <- sort(unique(dat_f0019$State))
op_by_st <- dat_f0019 %>% select(State, Year, z_MassCult, z_MassEcon)
obs_sym_s1 <- coef(base_sym_s1)["z_MassCult"]
obs_sym_s2 <- coef(base_sym_s2)["z_MassCult"]
obs_sym_s4 <- coef(base_sym_s4)["z_MassCult"]
obs_dd_s1  <- w_dd_s1["diff"]
obs_dd_s2  <- w_dd_s2["diff"]
obs_dd_s4  <- w_dd_s4["diff"]

# Also W4a-Partisan RI: permute UnifiedRep trajectory across 49 states (excluding NE)
dat_u50 <- df_f0020 %>% filter(!is.na(UnifiedRep))
sts_u   <- sort(unique(dat_u50$State))
stk_u50 <- make_stacked(dat_u50, "Symbolic_Score", "Utility_Incentive_Score")
m_u_s1  <- feols(y ~ UnifiedRep * IsSymbolic | State^IsSymbolic + Year^IsSymbolic, data = stk_u50, vcov = ~State)
m_u_s2  <- feols(y ~ UnifiedRep * IsSymbolic | State^IsSymbolic + CensusRegion^Year^IsSymbolic, data = stk_u50, vcov = ~State)
obs_u_s1 <- coef(m_u_s1)["UnifiedRep:IsSymbolic"]
obs_u_s2 <- coef(m_u_s2)["UnifiedRep:IsSymbolic"]

# 4B. W4b RI: permute (z_Base_Union_Public, z_Base_Union_Mfg, z_Base_Union_Con) jointly across states
# AND also permute UnifiedRep trajectories across states!
dat_w4b <- df_f0020 %>% filter(!is.na(UnifiedRep), !is.na(Binding_Score_RPSEERS))
m_w4b_s1 <- feols(as.formula(paste0("Binding_Score_RPSEERS ~ ", rhs_fullhr, " | State + Year")), data = dat_w4b, vcov = ~State)
m_w4b_s2 <- feols(as.formula(paste0("Binding_Score_RPSEERS ~ ", rhs_fullhr, " | State + CensusRegion^Year")), data = dat_w4b, vcov = ~State)
obs_w4b_pub_s1 <- coef(m_w4b_s1)["UnifiedRep:z_Base_Union_Public"]
obs_w4b_mfg_s1 <- coef(m_w4b_s1)["UnifiedRep:z_Base_Union_Mfg"]
obs_w4b_wdg_s1 <- obs_w4b_pub_s1 - obs_w4b_mfg_s1
obs_w4b_pub_s2 <- coef(m_w4b_s2)["UnifiedRep:z_Base_Union_Public"]
obs_w4b_mfg_s2 <- coef(m_w4b_s2)["UnifiedRep:z_Base_Union_Mfg"]
obs_w4b_wdg_s2 <- obs_w4b_pub_s2 - obs_w4b_mfg_s2

# 4C. W4c RI: permute Dem_Skew_S state trajectories across 50 states
dat_w4c <- df_f9920 %>% filter(!is.na(climate_irt), !is.na(Dem_Skew_S), !is.na(Rep_Skew_S), !is.na(sen_chamber), !is.na(sen_rep), !is.na(sen_dem))
m_w4c_s1 <- feols(as.formula(paste0("climate_irt ~ ", rhs_skew_base, " | State + Year")), data = dat_w4c, vcov = ~State)
m_w4c_s2 <- feols(as.formula(paste0("climate_irt ~ ", rhs_skew_base, " | State + CensusRegion^Year")), data = dat_w4c, vcov = ~State)
obs_w4c_s1 <- coef(m_w4c_s1)["Dem_Skew_S"]
obs_w4c_s2 <- coef(m_w4c_s2)["Dem_Skew_S"]

# Pre-compute state-level tables for ultra-fast lookup in RI loop
base_u_tbl <- dat_w4b %>% distinct(State, z_Base_Union_Public, z_Base_Union_Mfg)
sts_w4b <- sort(unique(base_u_tbl$State))
sts_w4c <- sort(unique(dat_w4c$State))
skew_by_st <- dat_w4c %>% select(State, Year, Dem_Skew_S)
urep_by_st <- dat_u50 %>% select(State, Year, UnifiedRep)

ri_mat <- matrix(NA_real_, nrow = B_ri, ncol = 16)
colnames(ri_mat) <- c(
  "W4a_Sym_TWFE", "W4a_Sym_RegYr", "W4a_Sym_Trend",
  "W4a_DD_TWFE",  "W4a_DD_RegYr",  "W4a_DD_Trend",
  "W4a_URep_TWFE","W4a_URep_RegYr",
  "W4b_Pub_TWFE", "W4b_Mfg_TWFE", "W4b_Wedge_TWFE",
  "W4b_Pub_RegYr","W4b_Mfg_RegYr","W4b_Wedge_RegYr",
  "W4c_Skew_TWFE","W4c_Skew_RegYr"
)

for (b in seq_len(B_ri)) {
  # --- W4a Opinion permutation ---
  perm_map_op <- tibble(State = sts_50, perm_st = sample(sts_50))
  op_p <- op_by_st %>% inner_join(perm_map_op, by = c("State" = "perm_st")) %>%
    select(State = State.y, Year, zc_p = z_MassCult, ze_p = z_MassEcon)
  d_op <- dat_f0019 %>% select(State, Year, Year_num, CensusRegion, Symbolic_Score, Binding_Score_RPSEERS) %>%
    inner_join(op_p, by = c("State", "Year"))
  ri_mat[b, 1] <- coef(feols(Symbolic_Score ~ zc_p + ze_p | State + Year, data = d_op))["zc_p"]
  ri_mat[b, 2] <- coef(feols(Symbolic_Score ~ zc_p + ze_p | State + CensusRegion^Year, data = d_op))["zc_p"]
  ri_mat[b, 3] <- coef(feols(Symbolic_Score ~ zc_p + ze_p | State[Year_num] + Year, data = d_op))["zc_p"]

  stk_p <- bind_rows(
    d_op %>% mutate(y = Symbolic_Score, IsSymbolic = 1L),
    d_op %>% mutate(y = Binding_Score_RPSEERS, IsSymbolic = 0L)
  )
  c1 <- coef(feols(y ~ (zc_p + ze_p) * IsSymbolic | State^IsSymbolic + Year^IsSymbolic, data = stk_p))
  c2 <- coef(feols(y ~ (zc_p + ze_p) * IsSymbolic | State^IsSymbolic + CensusRegion^Year^IsSymbolic, data = stk_p))
  c4 <- coef(feols(y ~ (zc_p + ze_p) * IsSymbolic | State^IsSymbolic[Year_num] + Year^IsSymbolic, data = stk_p))
  ri_mat[b, 4] <- c1["zc_p:IsSymbolic"] - c1["ze_p:IsSymbolic"]
  ri_mat[b, 5] <- c2["zc_p:IsSymbolic"] - c2["ze_p:IsSymbolic"]
  ri_mat[b, 6] <- c4["zc_p:IsSymbolic"] - c4["ze_p:IsSymbolic"]

  # --- W4a Partisan UnifiedRep permutation ---
  perm_map_u <- tibble(State = sts_u, perm_st = sample(sts_u))
  u_p <- urep_by_st %>% inner_join(perm_map_u, by = c("State" = "perm_st")) %>%
    select(State = State.y, Year, URep_p = UnifiedRep)
  d_u <- dat_u50 %>% select(State, Year, CensusRegion, Symbolic_Score, Utility_Incentive_Score) %>%
    inner_join(u_p, by = c("State", "Year"))
  stk_up <- bind_rows(
    d_u %>% mutate(y = Symbolic_Score, IsSymbolic = 1L),
    d_u %>% mutate(y = Utility_Incentive_Score, IsSymbolic = 0L)
  )
  ri_mat[b, 7] <- coef(feols(y ~ URep_p * IsSymbolic | State^IsSymbolic + Year^IsSymbolic, data = stk_up))["URep_p:IsSymbolic"]
  ri_mat[b, 8] <- coef(feols(y ~ URep_p * IsSymbolic | State^IsSymbolic + CensusRegion^Year^IsSymbolic, data = stk_up))["URep_p:IsSymbolic"]

  # --- W4b Baseline Union permutation (shuffle Pub+Mfg pair across states holding UnifiedRep & controls fixed!) ---
  perm_u_idx <- sample(seq_len(nrow(base_u_tbl)))
  u_shuf <- tibble(State = base_u_tbl$State,
                   z_Pub_p = base_u_tbl$z_Base_Union_Public[perm_u_idx],
                   z_Mfg_p = base_u_tbl$z_Base_Union_Mfg[perm_u_idx])
  d_w4b <- dat_w4b %>% left_join(u_shuf, by = "State")
  cw1 <- coef(feols(Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep:z_Pub_p + UnifiedRep:z_Mfg_p +
                      UnifiedRep:z_Base_Ideology + UnifiedRep:z_Base_MassCult + UnifiedRep:z_Base_MfgGDP +
                      UnifiedRep:z_Base_CoalShare + UnifiedRep:z_Base_GovComp | State + Year, data = d_w4b))
  cw2 <- coef(feols(Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep:z_Pub_p + UnifiedRep:z_Mfg_p +
                      UnifiedRep:z_Base_Ideology + UnifiedRep:z_Base_MassCult + UnifiedRep:z_Base_MfgGDP +
                      UnifiedRep:z_Base_CoalShare + UnifiedRep:z_Base_GovComp | State + CensusRegion^Year, data = d_w4b))
  ri_mat[b, 9]  <- cw1["UnifiedRep:z_Pub_p"]
  ri_mat[b, 10] <- cw1["UnifiedRep:z_Mfg_p"]
  ri_mat[b, 11] <- cw1["UnifiedRep:z_Pub_p"] - cw1["UnifiedRep:z_Mfg_p"]
  ri_mat[b, 12] <- cw2["UnifiedRep:z_Pub_p"]
  ri_mat[b, 13] <- cw2["UnifiedRep:z_Mfg_p"]
  ri_mat[b, 14] <- cw2["UnifiedRep:z_Pub_p"] - cw2["UnifiedRep:z_Mfg_p"]

  # --- W4c Dem_Skew_S trajectory permutation ---
  perm_map_sk <- tibble(State = sts_w4c, perm_st = sample(sts_w4c))
  sk_p <- skew_by_st %>% inner_join(perm_map_sk, by = c("State" = "perm_st")) %>%
    select(State = State.y, Year, sk_p = Dem_Skew_S)
  d_sk <- dat_w4c %>% select(State, Year, CensusRegion, climate_irt, Rep_Skew_S, sen_chamber, sen_rep, sen_dem) %>%
    inner_join(sk_p, by = c("State", "Year"))
  ri_mat[b, 15] <- coef(feols(climate_irt ~ sk_p + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State + Year, data = d_sk))["sk_p"]
  ri_mat[b, 16] <- coef(feols(climate_irt ~ sk_p + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State + CensusRegion^Year, data = d_sk))["sk_p"]
}

obs_vec <- c(
  obs_sym_s1, obs_sym_s2, obs_sym_s4,
  obs_dd_s1,  obs_dd_s2,  obs_dd_s4,
  obs_u_s1,   obs_u_s2,
  obs_w4b_pub_s1, obs_w4b_mfg_s1, obs_w4b_wdg_s1,
  obs_w4b_pub_s2, obs_w4b_mfg_s2, obs_w4b_wdg_s2,
  obs_w4c_s1, obs_w4c_s2
)

ri_summary <- tibble(
  test = colnames(ri_mat),
  obs_est = obs_vec,
  ri_mean = colMeans(ri_mat, na.rm = TRUE),
  ri_sd   = apply(ri_mat, 2, sd, na.rm = TRUE),
  ri_p_2sided = sapply(seq_along(obs_vec), function(j) (1 + sum(abs(ri_mat[, j]) >= abs(obs_vec[j]), na.rm = TRUE)) / (1 + sum(!is.na(ri_mat[, j])))),
  B = B_ri
)
write_csv(ri_summary, file.path(out_dir, "kill_w4_4_permutation_ri500.csv"))
print(ri_summary %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# ==============================================================================
# PART 5: SENSEMAKR SENSITIVITY ANALYSIS (CLUSTERED RV_q & RV_qa, FULL 50 STATES)
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 5: SENSEMAKR SENSITIVITY ANALYSIS (STATE-CLUSTERED RV_q & RV_qa, FULL 50)\n")
cat("================================================================================\n")

sm_df <- bind_rows(
  calc_sensemakr(coef(base_sym_s1)["z_MassCult"], se(base_sym_s1)["z_MassCult"], 49L, degrees_freedom(base_sym_s1, "resid")) %>% mutate(claim = "W4a_Sym_Cult_TWFE", .before = 1),
  calc_sensemakr(coef(base_sym_s2)["z_MassCult"], se(base_sym_s2)["z_MassCult"], 49L, degrees_freedom(base_sym_s2, "resid")) %>% mutate(claim = "W4a_Sym_Cult_RegYr", .before = 1),
  calc_sensemakr(coef(base_sym_s4)["z_MassCult"], se(base_sym_s4)["z_MassCult"], 49L, degrees_freedom(base_sym_s4, "resid")) %>% mutate(claim = "W4a_Sym_Cult_Trend", .before = 1),
  calc_sensemakr(w_dd_s1["diff"], w_dd_s1["se"], 49L, degrees_freedom(base_dd_s1, "resid")) %>% mutate(claim = "W4a_2x2_DD_TWFE", .before = 1),
  calc_sensemakr(w_dd_s2["diff"], w_dd_s2["se"], 49L, degrees_freedom(base_dd_s2, "resid")) %>% mutate(claim = "W4a_2x2_DD_RegYr", .before = 1),
  calc_sensemakr(w_dd_s4["diff"], w_dd_s4["se"], 49L, degrees_freedom(base_dd_s4, "resid")) %>% mutate(claim = "W4a_2x2_DD_Trend", .before = 1),
  calc_sensemakr(coef(m_u_s1)["UnifiedRep:IsSymbolic"], se(m_u_s1)["UnifiedRep:IsSymbolic"], 48L, degrees_freedom(m_u_s1, "resid")) %>% mutate(claim = "W4a_URep_SymVsUtil_TWFE", .before = 1),
  calc_sensemakr(coef(m_u_s2)["UnifiedRep:IsSymbolic"], se(m_u_s2)["UnifiedRep:IsSymbolic"], 48L, degrees_freedom(m_u_s2, "resid")) %>% mutate(claim = "W4a_URep_SymVsUtil_RegYr", .before = 1),
  calc_sensemakr(coef(m_w4b_s1)["UnifiedRep:z_Base_Union_Public"], se(m_w4b_s1)["UnifiedRep:z_Base_Union_Public"], 48L, degrees_freedom(m_w4b_s1, "resid")) %>% mutate(claim = "W4b_URep_Pub_FullHR_TWFE", .before = 1),
  calc_sensemakr(coef(m_w4b_s1)["UnifiedRep:z_Base_Union_Mfg"], se(m_w4b_s1)["UnifiedRep:z_Base_Union_Mfg"], 48L, degrees_freedom(m_w4b_s1, "resid")) %>% mutate(claim = "W4b_URep_Mfg_FullHR_TWFE", .before = 1),
  calc_sensemakr(coef(m_w4b_s2)["UnifiedRep:z_Base_Union_Public"], se(m_w4b_s2)["UnifiedRep:z_Base_Union_Public"], 48L, degrees_freedom(m_w4b_s2, "resid")) %>% mutate(claim = "W4b_URep_Pub_FullHR_RegYr", .before = 1),
  calc_sensemakr(coef(m_w4b_s2)["UnifiedRep:z_Base_Union_Mfg"], se(m_w4b_s2)["UnifiedRep:z_Base_Union_Mfg"], 48L, degrees_freedom(m_w4b_s2, "resid")) %>% mutate(claim = "W4b_URep_Mfg_FullHR_RegYr", .before = 1),
  calc_sensemakr(coef(m_w4c_s1)["Dem_Skew_S"], se(m_w4c_s1)["Dem_Skew_S"], 49L, degrees_freedom(m_w4c_s1, "resid")) %>% mutate(claim = "W4c_DemSkewS_TWFE", .before = 1),
  calc_sensemakr(coef(m_w4c_s2)["Dem_Skew_S"], se(m_w4c_s2)["Dem_Skew_S"], 49L, degrees_freedom(m_w4c_s2, "resid")) %>% mutate(claim = "W4c_DemSkewS_RegYr", .before = 1)
)
write_csv(sm_df, file.path(out_dir, "kill_w4_5_sensemakr.csv"))
print(sm_df %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

cat("\n================================================================================\n")
cat("W4 KILL-TEST BATTERY COMPLETE! ALL CSVs WRITTEN TO awh/outputs/kill_w4_*.csv\n")
cat("================================================================================\n")
