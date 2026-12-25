#!/usr/bin/env Rscript
# ==============================================================================
# AWH Hunter 4: Shocks, Dynamics, Event Studies, & Regime Shifts
# STRICT DISCOVERY SAMPLE ONLY: in_discovery == TRUE (40 states, 1998-2016, N=760)
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(fixest)
})
setFixest_notes(FALSE)

# ------------------------------------------------------------------------------
# 0. LOAD & ENFORCE STRICT HOLDOUT BOUNDARY
# ------------------------------------------------------------------------------
master <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel.rds")
df <- master %>%
  filter(in_discovery == TRUE) %>%
  arrange(State, Year)

# Hard safety assertions
stopifnot(
  nrow(df) == 760L,
  length(unique(df$State)) == 40L,
  min(df$Year) == 1998L,
  max(df$Year) == 2016L,
  all(df$in_discovery == TRUE),
  all(df$holdout_state == FALSE),
  !any(df$State %in% c("AZ", "DE", "HI", "MS", "NH", "NY", "OH", "OR", "SC", "WI"))
)

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/outputs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# Derived outcomes & extra lags (strictly within discovery sample)
df <- df %>%
  mutate(
    log_EPC     = log(EmissionsPerCapita_tCO2),
    log_ElecCO2 = log(Elec_CO2_pc),
    log_NonElec = log(NonElec_CO2_pc),
    log_CI      = log(CarbonIntensity_kg_per_MMBtu),
    log_EI      = log(EnergyIntensity_kBtu_per_2012USD),
    log_SO2     = log(Elec_SO2_pc + 1e-4),
    log_NOx     = log(Elec_NOx_pc + 1e-4),
    log_RGDPpc  = log(RealGDPPerCapita_2012USD)
  ) %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    # Ensure lags 1..5 exist cleanly for key exposures
    Ideology_lag5      = lag(Ideology, 5),
    Polarization_lag5  = lag(Polarization, 5),
    Reps_lag3          = lag(Reps, 3),
    Reps_lag4          = lag(Reps, 4),
    Reps_lag5          = lag(Reps, 5),
    Dems_lag3          = lag(Dems, 3),
    Dems_lag4          = lag(Dems, 4),
    Dems_lag5          = lag(Dems, 5),
    climate_irt_lag4   = lag(climate_irt, 4),
    climate_irt_lag5   = lag(climate_irt, 5),
    RPS_lag1           = lag(RPS_binding, 1),
    RPS_lag2           = lag(RPS_binding, 2),
    RPS_lag3           = lag(RPS_binding, 3),
    RPS_lag4           = lag(RPS_binding, 4),
    RPS_lag5           = lag(RPS_binding, 5),
    PolBin_lag1        = lag(Pol_CleanBinaryCount_Balanced, 1),
    PolBin_lag2        = lag(Pol_CleanBinaryCount_Balanced, 2),
    PolBin_lag3        = lag(Pol_CleanBinaryCount_Balanced, 3),
    PolBin_lag4        = lag(Pol_CleanBinaryCount_Balanced, 4),
    PolBin_lag5        = lag(Pol_CleanBinaryCount_Balanced, 5),
    UnifiedRep_lag4    = lag(UnifiedRep, 4),
    UnifiedRep_lag5    = lag(UnifiedRep, 5),
    UnifiedDem_lag3    = lag(UnifiedDem, 3),
    UnifiedDem_lag4    = lag(UnifiedDem, 4),
    UnifiedDem_lag5    = lag(UnifiedDem, 5),
    # 5-year and 10-year differences for exposures
    d5_Ideology        = Ideology - lag(Ideology, 5),
    d5_Polarization    = Polarization - lag(Polarization, 5),
    d5_Reps            = Reps - lag(Reps, 5),
    d5_Dems            = Dems - lag(Dems, 5),
    d5_climate_irt     = climate_irt - lag(climate_irt, 5),
    d5_RPS             = RPS_binding - lag(RPS_binding, 5),
    d5_UnifiedRep      = UnifiedRep - lag(UnifiedRep, 5),
    d10_Ideology       = Ideology - lag(Ideology, 10),
    d10_Polarization   = Polarization - lag(Polarization, 10),
    d10_Reps           = Reps - lag(Reps, 10),
    d10_Dems           = Dems - lag(Dems, 10),
    d10_climate_irt    = climate_irt - lag(climate_irt, 10),
    d10_RPS            = RPS_binding - lag(RPS_binding, 10),
    d10_UnifiedRep     = UnifiedRep - lag(UnifiedRep, 10)
  ) %>%
  ungroup()

outcomes_policy <- c(
  "climate_irt", "Pol_CleanBinaryCount_Balanced", "Pol_MandateCount",
  "Pol_IncentiveEffCount", "RPS_binding", "EERS_target", "GasTax", "ACEEE_Score"
)
outcomes_emiss <- c(
  "log_EPC", "log_ElecCO2", "log_NonElec", "log_CI", "log_EI",
  "Elec_CarbonIntensity_t_per_MWh", "log_SO2", "log_NOx"
)
outcomes_fuel_econ <- c(
  "Gen_Coal_Share", "Gen_Gas_Share", "Gen_Wind_Share", "Gen_Solar_Share",
  "Gen_WindSolar_Share", "ElecPrice_cents_kWh", "log_RGDPpc"
)
outcomes_firststage <- c("Ideology", "Polarization", "Reps", "Dems")

all_outcomes <- c(outcomes_firststage, outcomes_policy, outcomes_emiss, outcomes_fuel_econ)

domain_of <- function(y) {
  case_when(
    y %in% outcomes_firststage ~ "FirstStage",
    y %in% outcomes_policy     ~ "Policy",
    y %in% outcomes_emiss      ~ "Emissions",
    TRUE                       ~ "FuelEcon"
  )
}

# ------------------------------------------------------------------------------
# MODULE 0: TRANSITION AUDIT & PRE-TREATMENT BALANCE
# ------------------------------------------------------------------------------
cat("=== MODULE 0: TRANSITION AUDIT & PRE-TREATMENT BALANCE ===\n")

ctrl98 <- df %>% filter(Year == 1998) %>% select(State, ctrl98 = LegControl)

first_rep <- df %>%
  filter(FlipToUnifiedRep == 1) %>%
  group_by(State) %>%
  summarise(first_rep_yr = min(Year), n_rep_flips = n(), .groups = "drop")

first_dem <- df %>%
  filter(FlipToUnifiedDem == 1) %>%
  group_by(State) %>%
  summarise(first_dem_yr = min(Year), n_dem_flips = n(), .groups = "drop")

state_meta <- df %>%
  group_by(State) %>%
  summarise(
    n_rep   = sum(UnifiedRep == 1, na.rm = TRUE),
    n_dem   = sum(UnifiedDem == 1, na.rm = TRUE),
    n_split = sum(SplitLegislature == 1, na.rm = TRUE),
    n_na    = sum(is.na(UnifiedRep)),
    ever_rep = any(UnifiedRep == 1, na.rm = TRUE),
    ever_dem = any(UnifiedDem == 1, na.rm = TRUE),
    always_rep = (n_rep >= 18 & n_dem == 0 & n_split == 0), # includes ND (18R, 1 NA)
    always_dem = (n_dem == 19),                              # CA, CT, MA, MD, RI
    dem_0514   = all(UnifiedDem[Year >= 2005 & Year <= 2014] == 1, na.rm = TRUE) &
                 sum(!is.na(UnifiedDem[Year >= 2005 & Year <= 2014])) == 10,
    .groups = "drop"
  ) %>%
  left_join(ctrl98, by = "State") %>%
  left_join(first_rep, by = "State") %>%
  left_join(first_dem, by = "State") %>%
  mutate(
    flip2011 = State %in% c("AL", "LA", "ME", "MI", "MN", "MT", "NC", "PA"),
    flip2011_persist = State %in% c("AL", "LA", "MI", "MT", "NC", "PA"),
    flip2011_fromdem = State %in% c("AL", "LA", "ME", "MN", "NC"),
    clean_first_rep_yr = ifelse(!is.na(first_rep_yr) & (is.na(ctrl98) | ctrl98 != "UnifiedRep"), first_rep_yr, NA_integer_),
    clean_first_dem_yr = ifelse(!is.na(first_dem_yr) & (is.na(ctrl98) | ctrl98 != "UnifiedDem"), first_dem_yr, NA_integer_),
    group_2011 = case_when(
      flip2011 ~ "Flip2011",
      always_rep ~ "AlwaysRep",
      dem_0514 ~ "AlwaysDem_0514",
      TRUE ~ "Other"
    )
  )

write_csv(state_meta, file.path(out_dir, "hunt4_00_state_transitions.csv"))

df <- df %>%
  left_join(state_meta %>% select(State, ctrl98, first_rep_yr, first_dem_yr,
                                  clean_first_rep_yr, clean_first_dem_yr,
                                  always_rep, always_dem, dem_0514, ever_rep, ever_dem,
                                  flip2011, flip2011_persist, flip2011_fromdem, group_2011),
            by = "State")

# Pre-treatment balance (2005-2010 levels and changes) by group_2011
bal_vars <- c("Ideology", "Polarization", "climate_irt", "Pol_CleanBinaryCount_Balanced",
              "RPS_binding", "EERS_target", "log_EPC", "log_ElecCO2", "log_NonElec",
              "Gen_Coal_Share", "Gen_Gas_Share", "Gen_WindSolar_Share", "ElecPrice_cents_kWh", "log_RGDPpc")

pre_bal <- map_dfr(bal_vars, function(v) {
  d05 <- df %>% filter(Year >= 2005, Year <= 2010)
  d_ch <- df %>% filter(Year %in% c(2005, 2010)) %>%
    select(State, Year, group_2011, val = all_of(v)) %>%
    pivot_wider(names_from = Year, values_from = val, names_prefix = "y") %>%
    mutate(chg_0510 = y2010 - y2005)
  s1 <- d05 %>% group_by(group_2011) %>%
    summarise(mean_0510 = mean(.data[[v]], na.rm = TRUE),
              sd_0510   = sd(.data[[v]], na.rm = TRUE),
              n_states  = n_distinct(State[!is.na(.data[[v]])]), .groups = "drop")
  s2 <- d_ch %>% group_by(group_2011) %>%
    summarise(mean_chg_0510 = mean(chg_0510, na.rm = TRUE), .groups = "drop")
  left_join(s1, s2, by = "group_2011") %>% mutate(var = v)
})
write_csv(pre_bal, file.path(out_dir, "hunt4_00_pre_balance_2011groups.csv"))

# ------------------------------------------------------------------------------
# MODULE 1: ASYMMETRIC EVENT STUDIES (FlipToUnifiedRep vs FlipToUnifiedDem)
# ------------------------------------------------------------------------------
cat("=== MODULE 1: ASYMMETRIC EVENT STUDIES ===\n")

safe_wald_p <- function(fit, keep_regex) {
  wt <- tryCatch(wald(fit, keep = keep_regex, print = FALSE), error = function(e) NULL)
  if (is.list(wt) && !is.null(wt$p)) return(as.numeric(wt$p))
  NA_real_
}

# Helper: extract sunab event-study coefficients and summary stats
run_sunab <- function(dat, y, cohort_col, label) {
  d <- dat %>%
    mutate(y_val = .data[[y]],
           cohort = ifelse(is.na(.data[[cohort_col]]), 10000L, as.integer(.data[[cohort_col]]))) %>%
    filter(!is.na(y_val))
  if (nrow(d) < 100 || length(unique(d$cohort[d$cohort < 10000])) < 2) return(NULL)
  fit <- tryCatch(
    feols(y_val ~ sunab(cohort, Year, ref.p = -1) | State + Year, data = d, vcov = ~State),
    error = function(e) NULL
  )
  if (is.null(fit)) return(NULL)
  ct <- as.data.frame(coeftable(fit))
  ct$term <- rownames(ct)
  ct <- ct %>%
    mutate(rel_time = suppressWarnings(as.integer(gsub("^Year::", "", term)))) %>%
    filter(!is.na(rel_time)) %>%
    rename(est = Estimate, se = `Std. Error`, tval = `t value`, pval = `Pr(>|t|)`) %>%
    mutate(outcome = y, domain = domain_of(y), spec = label, estimator = "sunab", n_obs = nobs(fit))

  # Pre-trend joint Wald test on k in -4..-2
  pre_p <- safe_wald_p(fit, "^Year::(-4|-3|-2)$")

  # Aggregate ATT (sunab built-in summary agg = "att" and post 0..5)
  att_fit <- tryCatch(summary(fit, agg = "att"), error = function(e) NULL)
  att_est <- att_se <- att_p <- NA_real_
  if (!is.null(att_fit)) {
    ac <- coeftable(att_fit)
    if (nrow(ac) >= 1) {
      att_est <- ac[1, 1]; att_se <- ac[1, 2]; att_p <- ac[1, 4]
    }
  }

  # Also extract specific horizons
  get_k <- function(k, col) {
    r <- ct %>% filter(rel_time == k)
    if (nrow(r) == 1) r[[col]] else NA_real_
  }

  summ <- tibble(
    outcome = y, domain = domain_of(y), spec = label, estimator = "sunab",
    n_obs = nobs(fit),
    pre_wald_p = pre_p,
    est_m3 = get_k(-3, "est"), est_m2 = get_k(-2, "est"),
    est_0  = get_k(0, "est"),  se_0   = get_k(0, "se"),  p_0 = get_k(0, "pval"),
    est_1  = get_k(1, "est"),  se_1   = get_k(1, "se"),  p_1 = get_k(1, "pval"),
    est_2  = get_k(2, "est"),  se_2   = get_k(2, "se"),  p_2 = get_k(2, "pval"),
    est_3  = get_k(3, "est"),  se_3   = get_k(3, "se"),  p_3 = get_k(3, "pval"),
    est_4  = get_k(4, "est"),  se_4   = get_k(4, "se"),  p_4 = get_k(4, "pval"),
    est_5  = get_k(5, "est"),  se_5   = get_k(5, "se"),  p_5 = get_k(5, "pval"),
    att_post = att_est, att_se = att_se, att_p = att_p
  )
  list(coefs = ct, summary = summ)
}

# Helper: binned dynamic TWFE (bins: <=-4, -3, -2, -1 ref, 0, 1, 2, 3, 4, >=5)
run_twfe_es <- function(dat, y, cohort_col, label) {
  d <- dat %>%
    mutate(
      y_val = .data[[y]],
      treated_ever = as.integer(!is.na(.data[[cohort_col]])),
      rel_raw = ifelse(treated_ever == 1L, Year - as.integer(.data[[cohort_col]]), -1L),
      rel_bin = case_when(
        treated_ever == 0L ~ -1L,
        rel_raw <= -4L ~ -4L,
        rel_raw >= 5L  ~ 5L,
        TRUE ~ rel_raw
      )
    ) %>%
    filter(!is.na(y_val))
  if (nrow(d) < 100 || sum(d$treated_ever) < 20) return(NULL)
  fit <- tryCatch(
    feols(y_val ~ i(rel_bin, treated_ever, ref = -1) | State + Year, data = d, vcov = ~State),
    error = function(e) NULL
  )
  if (is.null(fit)) return(NULL)
  ct <- as.data.frame(coeftable(fit))
  ct$term <- rownames(ct)
  ct <- ct %>%
    mutate(rel_time = suppressWarnings(as.integer(gsub("^rel_bin::(-?[0-9]+):treated_ever$", "\\1", term)))) %>%
    filter(!is.na(rel_time)) %>%
    rename(est = Estimate, se = `Std. Error`, tval = `t value`, pval = `Pr(>|t|)`) %>%
    mutate(outcome = y, domain = domain_of(y), spec = label, estimator = "twfe_binned", n_obs = nobs(fit))

  # Pre-trend joint Wald test on k in -4..-2
  pre_p <- safe_wald_p(fit, "rel_bin::(-4|-3|-2):")

  # Simple static post DiD (rel_raw >= 0) for comparison
  d <- d %>% mutate(post_treat = as.integer(treated_ever == 1L & (Year >= as.integer(.data[[cohort_col]]))))
  fit_did <- tryCatch(feols(y_val ~ post_treat | State + Year, data = d, vcov = ~State), error = function(e) NULL)
  att_est <- att_se <- att_p <- NA_real_
  if (!is.null(fit_did)) {
    ac <- coeftable(fit_did)
    att_est <- ac["post_treat", 1]; att_se <- ac["post_treat", 2]; att_p <- ac["post_treat", 4]
  }

  get_k <- function(k, col) {
    r <- ct %>% filter(rel_time == k)
    if (nrow(r) == 1) r[[col]] else NA_real_
  }

  summ <- tibble(
    outcome = y, domain = domain_of(y), spec = label, estimator = "twfe_binned",
    n_obs = nobs(fit),
    pre_wald_p = pre_p,
    est_m3 = get_k(-3, "est"), est_m2 = get_k(-2, "est"),
    est_0  = get_k(0, "est"),  se_0   = get_k(0, "se"),  p_0 = get_k(0, "pval"),
    est_1  = get_k(1, "est"),  se_1   = get_k(1, "se"),  p_1 = get_k(1, "pval"),
    est_2  = get_k(2, "est"),  se_2   = get_k(2, "se"),  p_2 = get_k(2, "pval"),
    est_3  = get_k(3, "est"),  se_3   = get_k(3, "se"),  p_3 = get_k(3, "pval"),
    est_4  = get_k(4, "est"),  se_4   = get_k(4, "se"),  p_4 = get_k(4, "pval"),
    est_5  = get_k(5, "est"),  se_5   = get_k(5, "se"),  p_5 = get_k(5, "pval"),
    att_post = att_est, att_se = att_se, att_p = att_p
  )
  list(coefs = ct, summary = summ)
}

# Helper: LP-DiD (Dube, Girardi, Jorda, Taylor 2025) for reversible partisan flips
# At each horizon h in -4..+5 (excluding -1), regress (Y_{t+h} - Y_{t-1}) on Flip_{it} | Year
# Clean control condition: unit has Flip == 0 AND was NOT already in target regime at t-1,
# AND does not flip into target regime between t and t+h (for h >= 0) or t+h and t (for h < 0).
run_lpdid <- function(dat, y, flip_col, state_col, label) {
  horizons <- c(-4, -3, -2, 0, 1, 2, 3, 4, 5)
  res <- map_dfr(horizons, function(h) {
    d <- dat %>%
      arrange(State, Year) %>%
      group_by(State) %>%
      mutate(
        y_base = lag(.data[[y]], 1),
        y_h    = if (h >= 0) lead(.data[[y]], h) else lag(.data[[y]], -h),
        dy     = y_h - y_base,
        D_it   = .data[[flip_col]],
        prev_in = lag(.data[[state_col]], 1)
      ) %>%
      ungroup()

    # Build clean control mask: either D_it == 1 (treated event) OR
    # D_it == 0 & prev_in == 0 & no flip in window [min(0,h), max(0,h)]
    d <- d %>%
      group_by(State) %>%
      mutate(
        any_flip_fwd = if (h >= 0) {
          # check flips from t to t+h
          v <- rep(0L, n())
          fl <- replace_na(.data[[flip_col]], 0L)
          for (s in 0:h) {
            v <- v + replace_na(lead(fl, s), 0L)
          }
          v > 0L
        } else {
          # check flips from t+h to t
          v <- rep(0L, n())
          fl <- replace_na(.data[[flip_col]], 0L)
          for (s in 0:(-h)) {
            v <- v + replace_na(lag(fl, s), 0L)
          }
          v > 0L
        }
      ) %>%
      ungroup()

    d_clean <- d %>%
      filter(!is.na(dy), !is.na(D_it),
             D_it == 1L | (D_it == 0L & !is.na(prev_in) & prev_in == 0L & !any_flip_fwd))

    n_tr <- sum(d_clean$D_it == 1L)
    if (nrow(d_clean) < 50 || n_tr < 5) return(NULL)
    fit <- tryCatch(feols(dy ~ D_it | Year, data = d_clean, vcov = ~State), error = function(e) NULL)
    if (is.null(fit)) return(NULL)
    ct <- coeftable(fit)
    tibble(
      outcome = y, domain = domain_of(y), spec = label, estimator = "lpdid_clean",
      rel_time = h, est = ct["D_it", 1], se = ct["D_it", 2],
      tval = ct["D_it", 3], pval = ct["D_it", 4],
      n_obs = nobs(fit), n_treated_events = n_tr
    )
  })
  if (nrow(res) == 0) return(NULL)

  get_k <- function(k, col) {
    r <- res %>% filter(rel_time == k)
    if (nrow(r) == 1) r[[col]] else NA_real_
  }
  post_rows <- res %>% filter(rel_time >= 0)
  pre_ps <- res$pval[res$rel_time %in% c(-4,-3,-2)]
  pre_ps <- pre_ps[!is.na(pre_ps)]
  summ <- tibble(
    outcome = y, domain = domain_of(y), spec = label, estimator = "lpdid_clean",
    n_obs = max(res$n_obs, na.rm = TRUE),
    pre_wald_p = if (length(pre_ps) > 0) min(pre_ps) else NA_real_,
    est_m3 = get_k(-3, "est"), est_m2 = get_k(-2, "est"),
    est_0  = get_k(0, "est"),  se_0   = get_k(0, "se"),  p_0 = get_k(0, "pval"),
    est_1  = get_k(1, "est"),  se_1   = get_k(1, "se"),  p_1 = get_k(1, "pval"),
    est_2  = get_k(2, "est"),  se_2   = get_k(2, "se"),  p_2 = get_k(2, "pval"),
    est_3  = get_k(3, "est"),  se_3   = get_k(3, "se"),  p_3 = get_k(3, "pval"),
    est_4  = get_k(4, "est"),  se_4   = get_k(4, "se"),  p_4 = get_k(4, "pval"),
    est_5  = get_k(5, "est"),  se_5   = get_k(5, "se"),  p_5 = get_k(5, "pval"),
    att_post = mean(post_rows$est, na.rm = TRUE),
    att_se   = NA_real_,
    att_p    = NA_real_
  )
  list(coefs = res, summary = summ)
}

# Datasets for Module 1:
# (A) All 20 first FlipToUnifiedRep vs all non-flipping discovery states (excl NE/KY? keep all with non-NA Y or excl NE)
df_rep_all   <- df %>% filter(State != "NE")
# (B) Clean first-time FlipToUnifiedRep (16 states not UnifiedRep in 1998) vs Never-UnifiedRep states (not UnifiedRep in 1998 and no flip)
df_rep_clean <- df %>% filter(State != "NE", is.na(ctrl98) | ctrl98 != "UnifiedRep")
# (C) All 12 first FlipToUnifiedDem vs all non-flipping discovery states
df_dem_all   <- df %>% filter(State != "NE")
# (D) Clean first-time FlipToUnifiedDem (8 states not UnifiedDem in 1998) vs Never-UnifiedDem states
df_dem_clean <- df %>% filter(State != "NE", is.na(ctrl98) | ctrl98 != "UnifiedDem")

es_coefs_list <- list()
es_summ_list  <- list()

add_res <- function(res) {
  if (!is.null(res)) {
    es_coefs_list[[length(es_coefs_list) + 1]] <<- res$coefs
    es_summ_list[[length(es_summ_list) + 1]]   <<- res$summary
  }
}

for (y in all_outcomes) {
  add_res(run_sunab(df_rep_all,   y, "first_rep_yr",       "RepFlip_All20"))
  add_res(run_twfe_es(df_rep_all, y, "first_rep_yr",       "RepFlip_All20"))
  add_res(run_sunab(df_rep_clean, y, "clean_first_rep_yr", "RepFlip_Clean16_vsNeverRep"))
  add_res(run_twfe_es(df_rep_clean, y, "clean_first_rep_yr", "RepFlip_Clean16_vsNeverRep"))
  add_res(run_lpdid(df_rep_all,   y, "FlipToUnifiedRep", "UnifiedRep", "RepFlip_AllEvents"))

  add_res(run_sunab(df_dem_all,   y, "first_dem_yr",       "DemFlip_All12"))
  add_res(run_twfe_es(df_dem_all, y, "first_dem_yr",       "DemFlip_All12"))
  add_res(run_sunab(df_dem_clean, y, "clean_first_dem_yr", "DemFlip_Clean8_vsNeverDem"))
  add_res(run_twfe_es(df_dem_clean, y, "clean_first_dem_yr", "DemFlip_Clean8_vsNeverDem"))
  add_res(run_lpdid(df_dem_all,   y, "FlipToUnifiedDem", "UnifiedDem", "DemFlip_AllEvents"))
}

es_coefs <- bind_rows(es_coefs_list)
es_summ  <- bind_rows(es_summ_list)
write_csv(es_coefs, file.path(out_dir, "hunt4_01_event_study_coefs.csv"))
write_csv(es_summ,  file.path(out_dir, "hunt4_01_event_study_summary.csv"))

# ------------------------------------------------------------------------------
# MODULE 2: THE 2010/2011 REDMAP / TEA PARTY SHOCK
# ------------------------------------------------------------------------------
cat("=== MODULE 2: 2011 REDMAP SHOCK ===\n")

# Compare 2011 flippers (AL, LA, ME, MI, MN, MT, NC, PA) against 4 control sets:
# 1) CleanNonFlip (AlwaysRep + AlwaysDem_0514: 7 + 9 = 16 states with zero flips in 2005-2016)
# 2) AlwaysDem_0514 (9 states staying UnifiedDem: tests policy-freeze / falling behind Dem ratchet)
# 3) AlwaysRep (7 states always UnifiedRep: tests active rollback vs staying frozen)
# 4) AllNon2011 (all other 32 discovery states)
# Also test Flip2011_Persist (6 states staying UnifiedRep 2011-2016) vs AlwaysDem_0514 & CleanNonFlip

redmap_specs <- list(
  list(name = "Flip2011_vs_CleanNonFlip",   tr = "flip2011",         ctrl_expr = quote(always_rep | dem_0514)),
  list(name = "Flip2011_vs_AlwaysDem0514",  tr = "flip2011",         ctrl_expr = quote(dem_0514)),
  list(name = "Flip2011_vs_AlwaysRep",      tr = "flip2011",         ctrl_expr = quote(always_rep)),
  list(name = "Flip2011_vs_AllOther",       tr = "flip2011",         ctrl_expr = quote(!flip2011)),
  list(name = "Persist2011_vs_AlwaysDem0514", tr = "flip2011_persist", ctrl_expr = quote(dem_0514)),
  list(name = "Persist2011_vs_AlwaysRep",   tr = "flip2011_persist", ctrl_expr = quote(always_rep)),
  list(name = "FromDem2011_vs_AlwaysDem0514", tr = "flip2011_fromdem", ctrl_expr = quote(dem_0514))
)

redmap_summ_list <- list()
redmap_ev_list   <- list()

for (sp in redmap_specs) {
  d_sub_full <- df %>%
    filter(.data[[sp$tr]] | !!sp$ctrl_expr) %>%
    mutate(tr = as.integer(.data[[sp$tr]]),
           post = as.integer(Year >= 2011L))

  for (y in all_outcomes) {
    # Window 2005-2016 (focused pre-trend window 2005-2010 + post 2011-2016)
    d05 <- d_sub_full %>% filter(Year >= 2005L, !is.na(.data[[y]]))
    # Also full 1998-2016
    d98 <- d_sub_full %>% filter(!is.na(.data[[y]]))
    if (nrow(d05) < 60 || length(unique(d05$State[d05$tr == 1])) < 3) next

    # 2x2 DiD on 2005-2016
    f_did05 <- tryCatch(feols(as.formula(paste0(y, " ~ tr:post | State + Year")), data = d05, vcov = ~State), error = function(e) NULL)
    # 2x2 DiD on 1998-2016
    f_did98 <- tryCatch(feols(as.formula(paste0(y, " ~ tr:post | State + Year")), data = d98, vcov = ~State), error = function(e) NULL)
    # Event study on 2005-2016 (ref = 2010)
    f_es05  <- tryCatch(feols(as.formula(paste0(y, " ~ i(Year, tr, ref = 2010) | State + Year")), data = d05, vcov = ~State), error = function(e) NULL)

    if (is.null(f_did05) || is.null(f_es05)) next
    ct_did05 <- coeftable(f_did05)
    ct_did98 <- if (!is.null(f_did98)) coeftable(f_did98) else NULL

    # Pre-trend joint Wald test (2005..2009)
    pre_p  <- safe_wald_p(f_es05, "Year::(2005|2006|2007|2008|2009):tr")

    # Linear pre-trend check (2005-2010)
    d_pre <- d05 %>% filter(Year <= 2010L) %>% mutate(t_lin = Year - 2010L)
    f_prelin <- tryCatch(feols(as.formula(paste0(y, " ~ tr:t_lin | State + Year")), data = d_pre, vcov = ~State), error = function(e) NULL)
    pre_slope <- if (!is.null(f_prelin)) coeftable(f_prelin)["tr:t_lin", 1] else NA_real_
    pre_slope_p <- if (!is.null(f_prelin)) coeftable(f_prelin)["tr:t_lin", 4] else NA_real_

    ct_es <- as.data.frame(coeftable(f_es05))
    ct_es$term <- rownames(ct_es)
    ct_es <- ct_es %>%
      mutate(Year = suppressWarnings(as.integer(gsub("^Year::([0-9]+):tr$", "\\1", term)))) %>%
      filter(!is.na(Year)) %>%
      rename(est = Estimate, se = `Std. Error`, tval = `t value`, pval = `Pr(>|t|)`) %>%
      mutate(outcome = y, domain = domain_of(y), spec = sp$name, n_obs = nobs(f_es05))
    redmap_ev_list[[length(redmap_ev_list) + 1]] <- ct_es

    get_yr <- function(yr, col) {
      r <- ct_es %>% filter(Year == yr)
      if (nrow(r) == 1) r[[col]] else NA_real_
    }

    redmap_summ_list[[length(redmap_summ_list) + 1]] <- tibble(
      outcome = y, domain = domain_of(y), spec = sp$name,
      n_obs_0516 = nobs(f_did05),
      n_tr_states = length(unique(d05$State[d05$tr == 1])),
      n_ctrl_states = length(unique(d05$State[d05$tr == 0])),
      did_0516 = ct_did05["tr:post", 1], se_0516 = ct_did05["tr:post", 2], p_0516 = ct_did05["tr:post", 4],
      did_9816 = if (!is.null(ct_did98)) ct_did98["tr:post", 1] else NA_real_,
      p_9816   = if (!is.null(ct_did98)) ct_did98["tr:post", 4] else NA_real_,
      pre_wald_p = pre_p, pre_lin_slope = pre_slope, pre_lin_p = pre_slope_p,
      est_2011 = get_yr(2011, "est"), est_2012 = get_yr(2012, "est"),
      est_2013 = get_yr(2013, "est"), est_2014 = get_yr(2014, "est"),
      est_2015 = get_yr(2015, "est"), est_2016 = get_yr(2016, "est"),
      p_2015   = get_yr(2015, "pval"), p_2016  = get_yr(2016, "pval")
    )
  }
}

redmap_summ <- bind_rows(redmap_summ_list)
redmap_ev   <- bind_rows(redmap_ev_list)
write_csv(redmap_summ, file.path(out_dir, "hunt4_02_redmap2011_summary.csv"))
write_csv(redmap_ev,   file.path(out_dir, "hunt4_02_redmap2011_event.csv"))

# ------------------------------------------------------------------------------
# MODULE 3: LONG-HORIZON DISTRIBUTED LAGS (0..5) & LONG DIFFERENCES (5-YR, 10-YR)
# ------------------------------------------------------------------------------
cat("=== MODULE 3: DISTRIBUTED LAGS & LONG DIFFERENCES ===\n")

dl_exposures <- list(
  climate_irt  = c("climate_irt", "climate_irt_lag1", "climate_irt_lag2", "climate_irt_lag3", "climate_irt_lag4", "climate_irt_lag5"),
  RPS_binding  = c("RPS_binding", "RPS_lag1", "RPS_lag2", "RPS_lag3", "RPS_lag4", "RPS_lag5"),
  PolBin       = c("Pol_CleanBinaryCount_Balanced", "PolBin_lag1", "PolBin_lag2", "PolBin_lag3", "PolBin_lag4", "PolBin_lag5"),
  Ideology     = c("Ideology", "Ideology_lag1", "Ideology_lag2", "Ideology_lag3", "Ideology_lag4", "Ideology_lag5"),
  Polarization = c("Polarization", "Polarization_lag1", "Polarization_lag2", "Polarization_lag3", "Polarization_lag4", "Polarization_lag5"),
  Reps         = c("Reps", "Reps_lag1", "Reps_lag2", "Reps_lag3", "Reps_lag4", "Reps_lag5"),
  Dems         = c("Dems", "Dems_lag1", "Dems_lag2", "Dems_lag3", "Dems_lag4", "Dems_lag5"),
  UnifiedRep   = c("UnifiedRep", "UnifiedRep_lag1", "UnifiedRep_lag2", "UnifiedRep_lag3", "UnifiedRep_lag4", "UnifiedRep_lag5")
)

dl_outcomes <- c(
  "climate_irt", "Pol_CleanBinaryCount_Balanced", "RPS_binding", "EERS_target",
  "log_EPC", "log_ElecCO2", "log_NonElec", "log_CI", "log_EI",
  "Elec_CarbonIntensity_t_per_MWh", "log_SO2", "log_NOx",
  "Gen_Coal_Share", "Gen_Gas_Share", "Gen_Wind_Share", "Gen_Solar_Share",
  "Gen_WindSolar_Share", "ElecPrice_cents_kWh", "log_RGDPpc"
)

# 3A: Single-lag horizons (k = 0..5) AND Joint DL(0..5) cumulative sum
dl_rows <- list()
for (xname in names(dl_exposures)) {
  lags_vec <- dl_exposures[[xname]]
  for (y in dl_outcomes) {
    if (y == xname || y == lags_vec[1]) next
    # 1) Joint DL(0..5)
    fml_dl <- as.formula(paste0(y, " ~ ", paste(lags_vec, collapse = " + "), " | State + Year"))
    fit_dl <- tryCatch(feols(fml_dl, data = df, vcov = ~State), error = function(e) NULL)
    cum_est <- cum_se <- cum_p <- sr_est <- sr_p <- lr_est <- lr_p <- NA_real_
    n_dl <- NA_integer_
    if (!is.null(fit_dl) && all(lags_vec %in% names(coef(fit_dl)))) {
      b <- coef(fit_dl)[lags_vec]
      V <- vcov(fit_dl)[lags_vec, lags_vec]
      if (!any(is.na(b)) && !any(is.na(V))) {
        n_dl <- nobs(fit_dl)
        w_all <- rep(1, 6)
        w_sr  <- c(1, 1, 1, 0, 0, 0)
        w_lr  <- c(0, 0, 0, 1, 1, 1)
        cum_est <- sum(w_all * b); cum_se <- sqrt(as.numeric(t(w_all) %*% V %*% w_all))
        cum_p   <- 2 * pt(-abs(cum_est / cum_se), df = 39)
        sr_est  <- sum(w_sr * b);  sr_se  <- sqrt(as.numeric(t(w_sr) %*% V %*% w_sr))
        sr_p    <- 2 * pt(-abs(sr_est / sr_se), df = 39)
        lr_est  <- sum(w_lr * b);  lr_se  <- sqrt(as.numeric(t(w_lr) %*% V %*% w_lr))
        lr_p    <- 2 * pt(-abs(lr_est / lr_se), df = 39)
      }
    }

    # 2) Individual single-lag regressions Y_t ~ X_{t-k} | State + Year (on common sample where lag5 is non-NA)
    d_comm <- df %>% filter(!is.na(.data[[y]]), !is.na(.data[[lags_vec[6]]]))
    single_ests <- numeric(6); single_ses <- numeric(6); single_ps <- numeric(6)
    for (k in 1:6) {
      fk <- tryCatch(feols(as.formula(paste0(y, " ~ ", lags_vec[k], " | State + Year")), data = d_comm, vcov = ~State),
                     error = function(e) NULL)
      if (!is.null(fk)) {
        ct <- coeftable(fk)
        single_ests[k] <- ct[1, 1]; single_ses[k] <- ct[1, 2]; single_ps[k] <- ct[1, 4]
      } else {
        single_ests[k] <- single_ses[k] <- single_ps[k] <- NA_real_
      }
    }

    dl_rows[[length(dl_rows) + 1]] <- tibble(
      exposure = xname, outcome = y, domain = domain_of(y), n_dl = n_dl,
      lag0_est = single_ests[1], lag0_p = single_ps[1],
      lag1_est = single_ests[2], lag1_p = single_ps[2],
      lag2_est = single_ests[3], lag2_p = single_ps[3],
      lag3_est = single_ests[4], lag3_p = single_ps[4],
      lag4_est = single_ests[5], lag4_p = single_ps[5],
      lag5_est = single_ests[6], lag5_p = single_ps[6],
      dl_sr02_sum = sr_est, dl_sr02_p = sr_p,
      dl_lr35_sum = lr_est, dl_lr35_p = lr_p,
      dl_cum05_sum = cum_est, dl_cum05_se = cum_se, dl_cum05_p = cum_p
    )
  }
}
dl_df <- bind_rows(dl_rows)
write_csv(dl_df, file.path(out_dir, "hunt4_03_distributed_lags.csv"))

# 3B: Long Differences (5-year and 10-year pooled with Year FE, plus pure 15-year cross-section 2000->2015 / 1999->2016)
ld_exposures <- c("climate_irt", "RPS_binding", "Ideology", "Polarization", "Reps", "Dems", "UnifiedRep")
ld_rows <- list()

for (xname in ld_exposures) {
  for (y in dl_outcomes) {
    if (y == xname) next
    d_ld <- df %>%
      group_by(State) %>%
      arrange(Year, .by_group = TRUE) %>%
      mutate(
        d5_y  = .data[[y]] - lag(.data[[y]], 5),
        d5_x  = .data[[xname]] - lag(.data[[xname]], 5),
        d10_y = .data[[y]] - lag(.data[[y]], 10),
        d10_x = .data[[xname]] - lag(.data[[xname]], 10)
      ) %>%
      ungroup()

    # Pooled 5-yr diff | Year
    f5 <- tryCatch(feols(d5_y ~ d5_x | Year, data = d_ld, vcov = ~State), error = function(e) NULL)
    # Non-overlapping 5-yr diff (2006, 2011, 2016) | Year
    f5_no <- tryCatch(feols(d5_y ~ d5_x | Year, data = d_ld %>% filter(Year %in% c(2006, 2011, 2016)), vcov = ~State), error = function(e) NULL)
    # Pooled 10-yr diff | Year
    f10 <- tryCatch(feols(d10_y ~ d10_x | Year, data = d_ld, vcov = ~State), error = function(e) NULL)
    # Single pure long-difference 1999->2016 (17-yr) or 2001->2016 (15-yr)
    y_start <- if (y %in% c("ElecPrice_cents_kWh")) 2001L else if (y %in% c("EERS_target")) 2000L else 1999L
    d_cs <- df %>%
      filter(Year %in% c(y_start, 2016L)) %>%
      select(State, Year, yv = all_of(y), xv = all_of(xname)) %>%
      pivot_wider(names_from = Year, values_from = c(yv, xv))
    names(d_cs) <- c("State", "y0", "y1", "x0", "x1")
    d_cs <- d_cs %>% mutate(dy = y1 - y0, dx = x1 - x0) %>% filter(!is.na(dy), !is.na(dx))
    f_cs <- if (nrow(d_cs) >= 20) tryCatch(feols(dy ~ dx, data = d_cs, vcov = "HC1"), error = function(e) NULL) else NULL

    grab <- function(f, nm) {
      if (is.null(f)) return(c(NA_real_, NA_real_, NA_real_, NA_integer_))
      ct <- coeftable(f)
      if (!(nm %in% rownames(ct))) return(c(NA_real_, NA_real_, NA_real_, NA_integer_))
      c(ct[nm, 1], ct[nm, 2], ct[nm, 4], nobs(f))
    }
    r5    <- grab(f5, "d5_x")
    r5no  <- grab(f5_no, "d5_x")
    r10   <- grab(f10, "d10_x")
    rcs   <- grab(f_cs, "dx")

    ld_rows[[length(ld_rows) + 1]] <- tibble(
      exposure = xname, outcome = y, domain = domain_of(y),
      d5_est = r5[1], d5_se = r5[2], d5_p = r5[3], d5_n = r5[4],
      d5no_est = r5no[1], d5no_se = r5no[2], d5no_p = r5no[3], d5no_n = r5no[4],
      d10_est = r10[1], d10_se = r10[2], d10_p = r10[3], d10_n = r10[4],
      cs17_est = rcs[1], cs17_se = rcs[2], cs17_p = rcs[3], cs17_n = rcs[4]
    )
  }
}
ld_df <- bind_rows(ld_rows)
write_csv(ld_df, file.path(out_dir, "hunt4_03_long_differences.csv"))

# ------------------------------------------------------------------------------
# MODULE 4: THE SHALE GAS / FRACKING REGIME SHIFT (~2008-2012)
# ------------------------------------------------------------------------------
cat("=== MODULE 4: SHALE GAS REGIME SHIFT (PRE vs POST 2008) ===\n")

df <- df %>%
  mutate(
    Post2008 = as.integer(Year >= 2008L),
    Post2010 = as.integer(Year >= 2010L)
  )

shale_outcomes <- c(
  "climate_irt", "Pol_CleanBinaryCount_Balanced", "Pol_MandateCount",
  "RPS_binding", "EERS_target", "GasTax",
  "Gen_Coal_Share", "Gen_Gas_Share", "Gen_Wind_Share", "Gen_Solar_Share", "Gen_WindSolar_Share",
  "log_EPC", "log_ElecCO2", "log_NonElec", "log_CI", "log_EI",
  "Elec_CarbonIntensity_t_per_MWh", "log_SO2", "log_NOx", "ElecPrice_cents_kWh", "log_RGDPpc"
)

shale_x <- c("Ideology_lag1", "Polarization_lag1", "Reps_lag1", "Dems_lag1",
             "UnifiedRep_lag1", "climate_irt_lag1", "RPS_lag1", "Base_Ideology", "Base_CoalGen_Share")

shale_rows <- list()
for (x in shale_x) {
  for (y in shale_outcomes) {
    if (gsub("_lag1$", "", x) == y) next
    is_base <- grepl("^Base_", x)

    # 1) Cross-sectional / Year-FE interaction (how partisan/ideological GAP changed pre vs post 2008)
    fml_cs <- as.formula(paste0(y, " ~ ", x, " + ", x, ":Post2008 | Year"))
    f_cs <- tryCatch(feols(fml_cs, data = df, vcov = ~State), error = function(e) NULL)

    # 2) Within-state TWFE interaction (State + Year FE)
    # For Base_* (time-invariant), only interaction with Post2008 is identified in TWFE!
    fml_tw <- if (is_base) {
      as.formula(paste0(y, " ~ ", x, ":Post2008 | State + Year"))
    } else {
      as.formula(paste0(y, " ~ ", x, " + ", x, ":Post2008 | State + Year"))
    }
    f_tw <- tryCatch(feols(fml_tw, data = df, vcov = ~State), error = function(e) NULL)

    # 3) Separate Pre-2008 (1998-2007) and Post-2008 (2008-2016) TWFE slopes (for time-varying X)
    f_pre <- f_post <- NULL
    if (!is_base) {
      f_pre  <- tryCatch(feols(as.formula(paste0(y, " ~ ", x, " | State + Year")),
                               data = df %>% filter(Year <= 2007L), vcov = ~State), error = function(e) NULL)
      f_post <- tryCatch(feols(as.formula(paste0(y, " ~ ", x, " | State + Year")),
                               data = df %>% filter(Year >= 2008L), vcov = ~State), error = function(e) NULL)
    }

    int_nm <- paste0(x, ":Post2008")
    g <- function(f, nm) {
      if (is.null(f)) return(c(NA_real_, NA_real_, NA_real_))
      ct <- coeftable(f)
      if (!(nm %in% rownames(ct))) return(c(NA_real_, NA_real_, NA_real_))
      c(ct[nm, 1], ct[nm, 2], ct[nm, 4])
    }

    cs_main <- g(f_cs, x); cs_int <- g(f_cs, int_nm)
    tw_main <- g(f_tw, x); tw_int <- g(f_tw, int_nm)
    pr_m    <- g(f_pre, x); po_m  <- g(f_post, x)

    shale_rows[[length(shale_rows) + 1]] <- tibble(
      exposure = x, outcome = y, domain = domain_of(y),
      cs_pre_est = cs_main[1], cs_pre_p = cs_main[3],
      cs_diff_post08 = cs_int[1], cs_diff_se = cs_int[2], cs_diff_p = cs_int[3],
      tw_pre_est = tw_main[1], tw_pre_p = tw_main[3],
      tw_diff_post08 = tw_int[1], tw_diff_se = tw_int[2], tw_diff_p = tw_int[3],
      tw_split_pre07 = pr_m[1], tw_split_pre07_p = pr_m[3],
      tw_split_post08 = po_m[1], tw_split_post08_p = po_m[3]
    )
  }
}
shale_df <- bind_rows(shale_rows)
write_csv(shale_df, file.path(out_dir, "hunt4_04_shale_regime_shift.csv"))

# Year-by-year cross-sectional partisan/ideological gap (Y ~ i(Year, Base_Ideology) | State + Year, ref = 2007)
# AND cross-sectional slope by year (Y ~ i(Year, Ideology) | Year) for key outcomes
yby_outcomes <- c("climate_irt", "Pol_CleanBinaryCount_Balanced", "RPS_binding",
                  "Gen_Coal_Share", "Gen_Gas_Share", "Gen_Wind_Share", "Gen_WindSolar_Share",
                  "log_ElecCO2", "log_NonElec", "log_EPC", "Elec_CarbonIntensity_t_per_MWh", "log_SO2")
yby_list <- list()
for (y in yby_outcomes) {
  # 1) Relative to 2007 using time-invariant Base_Ideology (clean within-state divergence!)
  f1 <- tryCatch(feols(as.formula(paste0(y, " ~ i(Year, Base_Ideology, ref = 2007) | State + Year")),
                       data = df, vcov = ~State), error = function(e) NULL)
  if (!is.null(f1)) {
    ct <- as.data.frame(coeftable(f1)); ct$term <- rownames(ct)
    ct <- ct %>%
      mutate(Year = as.integer(gsub("^Year::([0-9]+):Base_Ideology$", "\\1", term)),
             outcome = y, model = "TWFE_BaseIdeology_ref2007") %>%
      rename(est = Estimate, se = `Std. Error`, tval = `t value`, pval = `Pr(>|t|)`)
    yby_list[[length(yby_list) + 1]] <- ct
  }
  # 2) Cross-sectional partisan slope each year (Ideology contemporaneous)
  f2 <- tryCatch(feols(as.formula(paste0(y, " ~ i(Year, Ideology) | Year")),
                       data = df, vcov = ~State), error = function(e) NULL)
  if (!is.null(f2)) {
    ct <- as.data.frame(coeftable(f2)); ct$term <- rownames(ct)
    ct <- ct %>%
      mutate(Year = as.integer(gsub("^Year::([0-9]+):Ideology$", "\\1", term)),
             outcome = y, model = "CS_Ideology_byYear") %>%
      rename(est = Estimate, se = `Std. Error`, tval = `t value`, pval = `Pr(>|t|)`)
    yby_list[[length(yby_list) + 1]] <- ct
  }
}
yby_df <- bind_rows(yby_list)
write_csv(yby_df, file.path(out_dir, "hunt4_04_year_by_year_slopes.csv"))

# ------------------------------------------------------------------------------
# MODULE 5: ASYMMETRIC FIRST-DIFFERENCE / SHOCK MODELS
# ------------------------------------------------------------------------------
cat("=== MODULE 5: ASYMMETRIC FIRST-DIFFERENCE MODELS ===\n")

# For dX in {d_Ideology, d_Polarization, d_Reps, d_Dems}:
# Split into dX_pos = pmax(dX, 0) [rightward / polarizing] and dX_neg_abs = pmax(-dX, 0) [leftward / depolarizing, >= 0]
# Under symmetry: beta_pos = -beta_neg_abs  <=>  beta_pos + beta_neg_abs = 0!
# Test across horizons h = 0 (Y_t - Y_{t-1}), h = 1 (Y_{t+1} - Y_{t-1}), h = 2 (Y_{t+2} - Y_{t-1}), h = 3 (Y_{t+3} - Y_{t-1})
asym_dx <- c("d_Ideology", "d_Polarization", "d_Reps", "d_Dems")
asym_outcomes <- c(
  "climate_irt", "Pol_CleanBinaryCount_Balanced", "Pol_MandateCount",
  "Pol_IncentiveEffCount", "RPS_binding", "EERS_target", "GasTax",
  "log_EPC", "log_ElecCO2", "log_NonElec", "log_CI", "log_EI",
  "Elec_CarbonIntensity_t_per_MWh", "log_SO2", "log_NOx",
  "Gen_Coal_Share", "Gen_Gas_Share", "Gen_Wind_Share", "Gen_WindSolar_Share",
  "ElecPrice_cents_kWh", "log_RGDPpc"
)

asym_rows <- list()
for (dx_col in asym_dx) {
  d_base <- df %>%
    mutate(
      dx_pos     = pmax(.data[[dx_col]], 0),
      dx_neg_abs = pmax(-.data[[dx_col]], 0)
    )
  for (y in asym_outcomes) {
    for (h in c(0L, 1L, 2L, 3L)) {
      d_h <- d_base %>%
        group_by(State) %>%
        arrange(Year, .by_group = TRUE) %>%
        mutate(dy_h = lead(.data[[y]], h) - lag(.data[[y]], 1)) %>%
        ungroup() %>%
        filter(!is.na(dy_h), !is.na(dx_pos), !is.na(dx_neg_abs))
      if (nrow(d_h) < 100) next

      # Spec A: Year FE only (standard FD with time effects)
      f_yr <- tryCatch(feols(dy_h ~ dx_pos + dx_neg_abs | Year, data = d_h, vcov = ~State), error = function(e) NULL)
      # Spec B: State + Year FE (controls for state-specific linear trends in Y!)
      f_sy <- tryCatch(feols(dy_h ~ dx_pos + dx_neg_abs | State + Year, data = d_h, vcov = ~State), error = function(e) NULL)

      for (sp_nm in c("YearFE", "StateYearFE")) {
        fit <- if (sp_nm == "YearFE") f_yr else f_sy
        if (is.null(fit)) next
        ct <- coeftable(fit)
        b <- coef(fit)[c("dx_pos", "dx_neg_abs")]
        V <- vcov(fit)[c("dx_pos", "dx_neg_abs"), c("dx_pos", "dx_neg_abs")]
        # Symmetry test: H0: b_pos + b_neg_abs == 0 (since neg_abs is positive magnitude of leftward shift)
        asym_sum <- b["dx_pos"] + b["dx_neg_abs"]
        asym_se  <- sqrt(as.numeric(t(c(1, 1)) %*% V %*% c(1, 1)))
        asym_p   <- 2 * pt(-abs(asym_sum / asym_se), df = 39)

        asym_rows[[length(asym_rows) + 1]] <- tibble(
          shock = dx_col, outcome = y, domain = domain_of(y),
          horizon = h, fe_spec = sp_nm, n_obs = nobs(fit),
          b_pos = ct["dx_pos", 1], se_pos = ct["dx_pos", 2], p_pos = ct["dx_pos", 4],
          b_neg_abs = ct["dx_neg_abs", 1], se_neg_abs = ct["dx_neg_abs", 2], p_neg_abs = ct["dx_neg_abs", 4],
          asym_diff = asym_sum, asym_se = asym_se, asym_p = asym_p
        )
      }
    }
  }
}
asym_df <- bind_rows(asym_rows)
write_csv(asym_df, file.path(out_dir, "hunt4_05_asymmetric_changes.csv"))

cat("ALL 5 MODULES COMPLETED SUCCESSFULLY!\n")
cat(sprintf("Saved:\n  - event study summary: %d rows\n  - redmap 2011 summary: %d rows\n  - distributed lags: %d rows\n  - long differences: %d rows\n  - shale regime shift: %d rows\n  - asymmetric changes: %d rows\n",
            nrow(es_summ), nrow(redmap_summ), nrow(dl_df), nrow(ld_df), nrow(shale_df), nrow(asym_df)))
