#!/usr/bin/env Rscript
# ==============================================================================
# HOSTILE REVIEWER 2 — KILL-TEST BRANCH C5
# Sectoral Political Economy of Climate Backlash:
#   C5a: Industrial Polarization Trap (Polarization_lag1 x z_Base_Mfg -> Climate Mandates)
#   C5b: Coal-Specific Ideological Conflict (Ideology_lag1 x z_Base_Coal, not OG -> climate_irt)
#   C5c: Polarized Gas Tax Erosion (Polarization_lag1 x Base_Ideology -> GasTax)
#
# Full unlocked holdout evaluation (Holdout A: 10 unseen states; Holdout B: 2017-2020;
# Full Sample: 50 states x 1998-2020), alternative FEs/clustering, nonlinearities,
# alternative codings, horse races, regional/leverage drops, pre-trends/lead placebos,
# placebo outcomes, 50-state LOSO, block permutation inference (B=500), and sensemakr.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999, width = 160)
setFixest_notes(FALSE)
set.seed(20261225)

data_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel.rds"
out_dir   <- file.path(getwd(), "awh/outputs")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cat("================================================================================\n")
cat("HOSTILE REVIEWER 2 — KILL-TEST BRANCH C5 (INDUSTRIAL, COAL, GAS TAX)\n")
cat("Output dir:", out_dir, "\n")
cat("================================================================================\n\n")

# ==============================================================================
# 0. LOAD MASTER PANEL & CONSTRUCT VARIABLES WITH STRICT DISCOVERY SCALING
# ==============================================================================
raw <- readRDS(data_path) %>% arrange(State, Year)

stopifnot(
  nrow(raw) == 1150L,
  n_distinct(raw$State) == 50L,
  min(raw$Year) == 1998L,
  max(raw$Year) == 2020L,
  sum(raw$in_discovery) == 760L,
  sum(raw$holdout_state & !raw$holdout_wave) == 190L
)

# 1998-2000 state baselines (computed cleanly per state across 50 states)
base_st <- raw %>%
  filter(Year %in% 1998:2000) %>%
  group_by(State) %>%
  summarise(
    Base_CoalProd_pc    = mean(CoalProd_pc_MMBtu, na.rm = TRUE),
    Base_GasProd_pc     = mean(GasProd_pc_MMBtu, na.rm = TRUE),
    Base_OilProd_pc     = mean(OilProd_pc_MMBtu, na.rm = TRUE),
    Base_OGProd_pc      = mean(GasProd_pc_MMBtu + OilProd_pc_MMBtu, na.rm = TRUE),
    Base_Mfg_Share      = mean(GDP_Manufacturing_Share, na.rm = TRUE),
    Base_Emp_Mfg_Share  = mean(Emp_Manufacturing_Share, na.rm = TRUE),
    Base_MiningExOG     = mean(GDP_MiningExOG_Share, na.rm = TRUE),
    Base_Union          = mean(UnionRate_BW, na.rm = TRUE),
    Base_GasTax         = mean(GasTax, na.rm = TRUE),
    Base_CoalGen_9800   = mean(Gen_Coal_Share, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    log_Base_Coal = log1p(Base_CoalProd_pc),
    log_Base_OG   = log1p(Base_OGProd_pc),
    log_Base_Mfg  = log(Base_Mfg_Share),
    Any_Base_Coal = as.integer(Base_CoalProd_pc > 0)
  )

# Compute Discovery (40 states) means & SDs for z-scoring so 1 SD unit is identical
# across Discovery, Holdout A, Holdout B, and Full Sample (exact replication of Hunt 3!)
disc_states <- sort(unique(raw$State[!raw$holdout_state]))
hold_states <- sort(unique(raw$State[raw$holdout_state]))
stopifnot(length(disc_states) == 40L, length(hold_states) == 10L)

# Note: in Hunt 3, scale() was called on the 760-row balanced discovery panel (19 obs per state),
# whose SD is sqrt((760-19)/(760-1)) vs 40-state SD; replicate EXACT Hunt 3 discovery scaling!
raw_tmp <- raw %>% left_join(base_st, by = "State")
disc_tmp <- raw_tmp %>% filter(in_discovery == TRUE)

z_disc <- function(x, ref_vec) {
  (x - mean(ref_vec, na.rm = TRUE)) / sd(ref_vec, na.rm = TRUE)
}

# TX Gas Tax deflator for Nominal Gas Tax reconstruction (verified TX = $0.20 flat 1998-2020)
tx_gt <- raw %>% filter(State == "TX") %>% select(Year, TX_GasTax = GasTax)

d <- raw_tmp %>%
  left_join(tx_gt, by = "Year") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    # Leads & lags (computed cleanly within state over full 1998-2020; note leads in 2016
    # for Discovery-only models will be recomputed inside Discovery subset where needed!)
    Polarization_lead1      = lead(Polarization, 1),
    Polarization_lead2      = lead(Polarization, 2),
    Ideology_lead1          = lead(Ideology, 1),
    Ideology_lead2          = lead(Ideology, 2),
    GDP_Mfg_lag1            = lag(GDP_Manufacturing_Share, 1),
    Emp_Mfg_lag1            = lag(Emp_Manufacturing_Share, 1),
    CoalProd_pc_lag1        = lag(CoalProd_pc_MMBtu, 1),
    Gen_Coal_Share_lag1     = lag(Gen_Coal_Share, 1),
    # Outcomes & controls
    log_RGDPpc              = log(RealGDPPerCapita_2012USD),
    log_GasTax              = log(GasTax),
    CPI_Deflator_from_TX    = 0.20 / TX_GasTax,
    Nominal_GasTax_est      = GasTax * CPI_Deflator_from_TX,
    d_GasTax                = GasTax - lag(GasTax, 1),
    d_Nominal_GasTax        = Nominal_GasTax_est - lag(Nominal_GasTax_est, 1),
    GasTax_Hike_05c         = as.integer(!is.na(d_Nominal_GasTax) & d_Nominal_GasTax >= 0.005),
    GasTax_Hike_1c          = as.integer(!is.na(d_Nominal_GasTax) & d_Nominal_GasTax >= 0.010),
    GasTax_Cut_05c          = as.integer(!is.na(d_Nominal_GasTax) & d_Nominal_GasTax <= -0.005),
    Year_num                = as.numeric(Year),
    Post2016                = as.integer(Year >= 2017)
  ) %>%
  ungroup() %>%
  mutate(
    # Discovery-anchored z-scores (exact match to Hunt 3 on Discovery!)
    z_Base_Mfg        = z_disc(Base_Mfg_Share, disc_tmp$Base_Mfg_Share),
    z_Base_Emp_Mfg    = z_disc(Base_Emp_Mfg_Share, disc_tmp$Base_Emp_Mfg_Share),
    z_log_Base_Mfg    = z_disc(log_Base_Mfg, disc_tmp$log_Base_Mfg),
    z_Base_Coal       = z_disc(log_Base_Coal, disc_tmp$log_Base_Coal),
    z_Base_OG         = z_disc(log_Base_OG, disc_tmp$log_Base_OG),
    z_Base_CoalGen    = z_disc(Base_CoalGen_9800, disc_tmp$Base_CoalGen_9800),
    z_Base_MiningExOG = z_disc(Base_MiningExOG, disc_tmp$Base_MiningExOG),
    z_Base_CoalRaw    = z_disc(Base_CoalProd_pc, disc_tmp$Base_CoalProd_pc),
    z_Base_Ideo       = z_disc(Base_Ideology, disc_tmp$Base_Ideology),
    z_Base_Union      = z_disc(Base_Union, disc_tmp$Base_Union),
    z_PctUrban        = z_disc(PctUrban_2010, disc_tmp$PctUrban_2010),
    z_Base_GasTax     = z_disc(Base_GasTax, disc_tmp$Base_GasTax),
    # Candidate 3 variables (standardized on Discovery 1998-2016)
    z_cult            = z_disc(mass_cult_con_est, disc_tmp$mass_cult_con_est),
    z_econ            = z_disc(mass_econ_con_est, disc_tmp$mass_econ_con_est),
    z_cult_l1         = z_disc(mass_cult_con_lag1, disc_tmp$mass_cult_con_lag1),
    z_econ_l1         = z_disc(mass_econ_con_lag1, disc_tmp$mass_econ_con_lag1),
    z_polar           = z_disc(Polarization, disc_tmp$Polarization),
    z_polar_l1        = z_disc(Polarization_lag1, disc_tmp$Polarization_lag1),
    # Time-varying Mfg standardized on Discovery
    z_GDP_Mfg_tv      = z_disc(GDP_Manufacturing_Share, disc_tmp$GDP_Manufacturing_Share),
    z_GDP_Mfg_lag1    = z_disc(GDP_Mfg_lag1, disc_tmp$GDP_Manufacturing_Share),
    z_Emp_Mfg_tv      = z_disc(Emp_Manufacturing_Share, disc_tmp$Emp_Manufacturing_Share),
    z_Emp_Mfg_lag1    = z_disc(Emp_Mfg_lag1, disc_tmp$Emp_Manufacturing_Share),
    z_log_CoalProd_l1 = z_disc(log1p(CoalProd_pc_lag1), log1p(disc_tmp$CoalProd_pc_MMBtu)),
    z_Gen_Coal_l1     = z_disc(Gen_Coal_Share_lag1, disc_tmp$Gen_Coal_Share),
    # Coal groups (exact Hunt 3 cutoffs)
    Coal_Grp = factor(case_when(
      Base_CoalProd_pc == 0   ~ "0_ZeroCoal",
      Base_CoalProd_pc <= 100 ~ "1_LowCoal",
      TRUE                    ~ "2_MajorCoal"
    ), levels = c("0_ZeroCoal", "1_LowCoal", "2_MajorCoal"))
  )

# Bins for Mfg & Ideology defined cleanly on 50 states (and also Discovery cutpoints)
st50 <- d %>% distinct(State, Base_Mfg_Share, Base_Ideology, Base_CoalProd_pc, holdout_state)
mfg_q3 <- quantile(st50$Base_Mfg_Share, probs = c(0, 1/3, 2/3, 1))
mfg_q4 <- quantile(st50$Base_Mfg_Share, probs = c(0, 0.25, 0.50, 0.75, 1))
ideo_q3 <- quantile(st50$Base_Ideology, probs = c(0, 1/3, 2/3, 1))

d <- d %>%
  mutate(
    Mfg_Tert  = cut(Base_Mfg_Share, breaks = mfg_q3, include.lowest = TRUE,
                    labels = c("Low_Mfg", "Mid_Mfg", "High_Mfg")),
    Mfg_Quart = cut(Base_Mfg_Share, breaks = mfg_q4, include.lowest = TRUE,
                    labels = c("Q1_LowMfg", "Q2_MidLow", "Q3_MidHigh", "Q4_HighMfg")),
    Ideo_Terc = cut(Base_Ideology, breaks = ideo_q3, include.lowest = TRUE,
                    labels = c("1_Blue", "2_Purple", "3_Red")),
    # Winsorized variants (5%/95% of full sample)
    z_Base_Mfg_w = pmin(pmax(z_Base_Mfg, quantile(z_Base_Mfg, 0.05)), quantile(z_Base_Mfg, 0.95)),
    Pol_l1_w     = pmin(pmax(Polarization_lag1, quantile(Polarization_lag1, 0.05, na.rm = TRUE)),
                        quantile(Polarization_lag1, 0.95, na.rm = TRUE)),
    z_CoalRaw_w  = pmin(pmax(z_Base_CoalRaw, quantile(z_Base_CoalRaw, 0.05)), quantile(z_Base_CoalRaw, 0.95))
  )

# Define the 6 sample splits (Note: Discovery recomputes internal lead1 so 2016 doesn't peek at 2017!)
d_disc <- d %>%
  filter(in_discovery == TRUE) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    Polarization_lead1 = lead(Polarization, 1),
    Polarization_lead2 = lead(Polarization, 2),
    Ideology_lead1     = lead(Ideology, 1),
    Ideology_lead2     = lead(Ideology, 2)
  ) %>%
  ungroup()

d_holdA_9816 <- d %>% filter(holdout_state == TRUE, Year <= 2016)
d_holdA_9820 <- d %>% filter(holdout_state == TRUE)
d_holdB_40   <- d %>% filter(holdout_state == FALSE, Year >= 2017)
d_holdB_50   <- d %>% filter(Year >= 2017)
d_full       <- d

splits <- list(
  "1_Discovery_40st_9816" = d_disc,
  "2_HoldoutA_10st_9816"  = d_holdA_9816,
  "3_HoldoutA_10st_9820"  = d_holdA_9820,
  "4_HoldoutB_40st_1720"  = d_holdB_40,
  "5_HoldoutB_50st_1720"  = d_holdB_50,
  "6_FullSample_50st_9820" = d_full
)

# Helper: safe feols + term extraction
extract_term <- function(fml, data, pattern, vcov_arg = ~State, meta = list()) {
  m <- tryCatch(feols(fml, data = data, vcov = vcov_arg), error = function(e) e)
  if (inherits(m, "error") || is.null(m)) {
    res <- tibble(term = pattern, est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_,
                  n = NA_integer_, n_states = NA_integer_, r2_within = NA_real_,
                  note = ifelse(inherits(m, "error"), conditionMessage(m), "null"))
  } else {
    ct <- coeftable(m)
    idx <- grep(pattern, rownames(ct))
    if (length(idx) == 0) {
      res <- tibble(term = pattern, est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_,
                    n = nobs(m), n_states = n_distinct(data$State),
                    r2_within = tryCatch(as.numeric(fitstat(m, "wr2")[[1]]), error = function(e) NA_real_),
                    note = "term_dropped_collinear")
    } else {
      i <- idx[1]
      res <- tibble(
        term      = rownames(ct)[i],
        est       = unname(ct[i, 1]),
        se        = unname(ct[i, 2]),
        t         = unname(ct[i, 3]),
        p         = unname(ct[i, 4]),
        n         = nobs(m),
        n_states  = n_distinct(data$State),
        r2_within = tryCatch(as.numeric(fitstat(m, "wr2")[[1]]), error = function(e) NA_real_),
        note      = "ok"
      )
    }
  }
  for (nm in names(meta)) res[[nm]] <- meta[[nm]]
  res
}

# Helper: 50-state LOSO
run_loso_df <- function(fml, data, pattern, claim_lbl, dv_lbl, spec_lbl) {
  m_full <- feols(fml, data = data, vcov = ~State)
  r_full <- extract_term(fml, data, pattern)
  sts <- sort(unique(data$State))
  rows <- map_dfr(sts, function(st) {
    r <- extract_term(fml, filter(data, State != st), pattern)
    r$dropped <- st
    r
  }) %>%
    mutate(
      claim = claim_lbl, dv = dv_lbl, spec = spec_lbl,
      b_full = r_full$est, p_full = r_full$p,
      influence = b_full - est,
      sign_flip = sign(est) != sign(b_full),
      sig05 = p < 0.05,
      sig10 = p < 0.10
    )
  rows
}

# Helper: Block Permutation Inference (permute moderator across states OR permute treatment trajectory across states)
run_ri_state_perm <- function(fml, data, pattern, mod_var, B = 500, seed = 20261225) {
  set.seed(seed)
  m_obs <- feols(fml, data = data, vcov = ~State)
  ct_obs <- coeftable(m_obs)
  idx <- grep(pattern, rownames(ct_obs))[1]
  b_obs <- unname(ct_obs[idx, 1])
  t_obs <- unname(ct_obs[idx, 3])
  p_obs <- unname(ct_obs[idx, 4])

  st_map <- data %>% distinct(State, val = .data[[mod_var]]) %>% arrange(State)
  b_perm <- numeric(B)
  t_perm <- numeric(B)

  for (b in seq_len(B)) {
    perm_df <- tibble(State = st_map$State, perm_val = sample(st_map$val, replace = FALSE))
    d_p <- data %>% select(-all_of(mod_var)) %>% left_join(perm_df, by = "State")
    names(d_p)[names(d_p) == "perm_val"] <- mod_var
    mp <- tryCatch(feols(fml, data = d_p, vcov = ~State), error = function(e) NULL)
    if (!is.null(mp)) {
      ctp <- coeftable(mp)
      id <- grep(pattern, rownames(ctp))
      if (length(id) > 0) {
        b_perm[b] <- ctp[id[1], 1]
        t_perm[b] <- ctp[id[1], 3]
      } else {
        b_perm[b] <- NA_real_; t_perm[b] <- NA_real_
      }
    } else {
      b_perm[b] <- NA_real_; t_perm[b] <- NA_real_
    }
  }
  valid <- !is.na(t_perm)
  tibble(
    b_obs = b_obs, t_obs = t_obs, p_cluster = p_obs,
    B_valid = sum(valid),
    ri_p_coef = (sum(abs(b_perm[valid]) >= abs(b_obs)) + 1) / (sum(valid) + 1),
    ri_p_tstat = (sum(abs(t_perm[valid]) >= abs(t_obs)) + 1) / (sum(valid) + 1),
    perm_b_sd = sd(b_perm[valid])
  )
}

# Helper: sensemakr on exact FWL-residualized model (matching State + FE + nuisance trends)
run_sensemakr_fwl <- function(data, dv, treat_expr, bench_expr, controls_rhs, fe_rhs, label) {
  df_s <- data %>%
    mutate(
      .Y_ = .data[[dv]],
      .D_ = !!rlang::parse_expr(treat_expr),
      .B_ = !!rlang::parse_expr(bench_expr)
    ) %>%
    filter(!is.na(.Y_), !is.na(.D_), !is.na(.B_))
  # Build complete-case filter across controls_rhs variables by running feols once
  full_fml <- as.formula(paste0(".Y_ ~ .D_ + .B_ + ", controls_rhs, " | ", fe_rhs))
  m_full <- feols(full_fml, data = df_s, vcov = ~State)
  # Extract exact estimation sample
  obs_keep <- if (!is.null(m_full$obs_selection$obsRemoved)) -m_full$obs_selection$obsRemoved else seq_len(nrow(df_s))
  df_cc <- df_s[obs_keep, , drop = FALSE]
  # Residualize Y, D, B against controls + FEs (Frisch-Waugh-Lovell exact equivalence!)
  m_y <- feols(as.formula(paste0(".Y_ ~ ", controls_rhs, " | ", fe_rhs)), data = df_cc)
  m_d <- feols(as.formula(paste0(".D_ ~ ", controls_rhs, " | ", fe_rhs)), data = df_cc)
  m_b <- feols(as.formula(paste0(".B_ ~ ", controls_rhs, " | ", fe_rhs)), data = df_cc)
  df_fwl <- tibble(y_res = resid(m_y), d_res = resid(m_d), b_res = resid(m_b))
  lm_fwl <- lm(y_res ~ d_res + b_res, data = df_fwl)
  # Adjust dof to match feols (residual df from m_full)
  dof_feols <- degrees_freedom(m_full, "resid")
  sm <- sensemakr(model = lm_fwl, treatment = "d_res", benchmark_covariates = "b_res", kd = 1:3)
  ss <- sm$sensitivity_stats
  # Also compute clustered t-based RV_q and RV_qa directly from clustered t-stat & G-1 df!
  ct_cl <- coeftable(m_full)
  t_cl <- unname(ct_cl[".D_", 3])
  df_cl <- n_distinct(df_cc$State) - 1
  rv_q_cl  <- robustness_value(t_statistic = t_cl, dof = df_cl, q = 1)
  rv_qa_cl <- robustness_value(t_statistic = t_cl, dof = df_cl, q = 1, alpha = 0.05)
  r2yd_cl  <- partial_r2(t_statistic = t_cl, dof = df_cl)
  tibble(
    label = label,
    n = nobs(m_full),
    est = unname(ct_cl[".D_", 1]),
    se_cluster = unname(ct_cl[".D_", 2]),
    t_cluster = t_cl,
    p_cluster = unname(ct_cl[".D_", 4]),
    r2_partial_ols = ss$r2yd.x,
    rv_q_ols = ss$rv_q,
    rv_qa_ols = ss$rv_qa,
    r2_partial_clust_df49 = r2yd_cl,
    rv_q_clust_df49 = rv_q_cl,
    rv_qa_clust_df49 = rv_qa_cl
  )
}

# ==============================================================================
# MODULE 0: DESCRIPTIVES FIRST & LEVERAGE ANATOMY
# ==============================================================================
cat("--- MODULE 0: DESCRIPTIVES & HOLDOUT BALANCE / LEVERAGE ANATOMY ---\n")

desc_vars <- c("Base_Mfg_Share", "Base_Emp_Mfg_Share", "Base_CoalProd_pc", "Base_CoalGen_9800",
               "Base_OGProd_pc", "Base_Ideology", "Polarization_lag1", "Ideology_lag1",
               "RPS_binding", "climate_irt", "Pol_MandateCount", "EERS_target", "GasTax")

desc_splits <- map_dfr(names(splits), function(sn) {
  df_s <- splits[[sn]]
  map_dfr(desc_vars, function(v) {
    x <- df_s[[v]]
    tibble(
      split = sn, var = v, n_obs = sum(!is.na(x)), n_na = sum(is.na(x)),
      n_states = n_distinct(df_s$State),
      mean = mean(x, na.rm = TRUE), sd = sd(x, na.rm = TRUE),
      p10 = quantile(x, 0.10, na.rm = TRUE), median = median(x, na.rm = TRUE),
      p90 = quantile(x, 0.90, na.rm = TRUE), min = min(x, na.rm = TRUE), max = max(x, na.rm = TRUE)
    )
  })
})
write.csv(desc_splits, file.path(out_dir, "kill_c5_00_descriptives_holdout.csv"), row.names = FALSE)

# State-level profile of the 10 Holdout A states (1998 vs 2016 vs 2020)
holdA_profile <- d_holdA_9820 %>%
  group_by(State, CensusRegion) %>%
  summarise(
    Base_Mfg = first(Base_Mfg_Share),
    Base_EmpMfg = first(Base_Emp_Mfg_Share),
    Base_CoalProd = first(Base_CoalProd_pc),
    Base_CoalGen = first(Base_CoalGen_9800),
    Base_OGProd = first(Base_OGProd_pc),
    Base_Ideo = first(Base_Ideology),
    Pol_98 = Polarization[Year == 1998],
    Pol_16 = Polarization[Year == 2016],
    Pol_20 = Polarization[Year == 2020],
    dPol_98_20 = Pol_20 - Pol_98,
    Ideo_98 = Ideology[Year == 1998],
    Ideo_20 = Ideology[Year == 2020],
    dIdeo_98_20 = Ideo_20 - Ideo_98,
    RPS_16 = RPS_binding[Year == 2016],
    RPS_20 = RPS_binding[Year == 2020],
    CIRT_98 = climate_irt[Year == 1998],
    CIRT_16 = climate_irt[Year == 2016],
    CIRT_20 = climate_irt[Year == 2020],
    GasTax_98 = GasTax[Year == 1998],
    GasTax_16 = GasTax[Year == 2016],
    GasTax_20 = GasTax[Year == 2020],
    .groups = "drop"
  ) %>%
  arrange(desc(Base_Mfg))
write.csv(holdA_profile, file.path(out_dir, "kill_c5_00_holdoutA_profile.csv"), row.names = FALSE)
cat("\nHoldout A (10 Unseen States) Profile:\n")
print(holdA_profile %>% mutate(across(where(is.numeric), ~round(.x, 2))), width = 160)

# Within-FE variance share (leverage anatomy) for each key treatment interaction in Full Sample & Discovery
calc_var_share <- function(df_s, x_expr, rhs_nuis, fe_str, label) {
  df_w <- df_s %>% mutate(.X_ = !!rlang::parse_expr(x_expr)) %>% filter(!is.na(.X_))
  fml <- as.formula(paste0(".X_ ~ ", rhs_nuis, " | ", fe_str))
  m <- feols(fml, data = df_w)
  obs_keep <- if (!is.null(m$obs_selection$obsRemoved)) -m$obs_selection$obsRemoved else seq_len(nrow(df_w))
  df_cc <- df_w[obs_keep, , drop = FALSE]
  df_cc$x_res <- resid(m)
  df_cc %>%
    group_by(State) %>%
    summarise(
      ss_res = sum(x_res^2),
      sd_res = sd(x_res),
      .groups = "drop"
    ) %>%
    mutate(
      var_share_pct = 100 * ss_res / sum(ss_res),
      rank = min_rank(desc(var_share_pct)),
      label = label
    ) %>%
    arrange(rank)
}

lev_all <- bind_rows(
  calc_var_share(d_disc, "Polarization_lag1", "1", "State + Year", "Disc_PolLag1_TWFE"),
  calc_var_share(d_full, "Polarization_lag1", "1", "State + Year", "Full_PolLag1_TWFE"),
  calc_var_share(d_disc, "Polarization_lag1 * z_Base_Mfg",
                 "Polarization_lag1 + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo)",
                 "State + CensusRegion^Year", "Disc_C5a_PolxMfg"),
  calc_var_share(d_full, "Polarization_lag1 * z_Base_Mfg",
                 "Polarization_lag1 + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo)",
                 "State + CensusRegion^Year", "Full_C5a_PolxMfg"),
  calc_var_share(d_disc, "Ideology_lag1 * z_Base_Coal",
                 "Ideology_lag1 + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal)",
                 "State + CensusRegion^Year", "Disc_C5b_IdeoxCoal"),
  calc_var_share(d_full, "Ideology_lag1 * z_Base_Coal",
                 "Ideology_lag1 + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal)",
                 "State + CensusRegion^Year", "Full_C5b_IdeoxCoal"),
  calc_var_share(d_disc, "Polarization_lag1 * Base_Ideology",
                 "Polarization_lag1 + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology)",
                 "State + Year", "Disc_C5c_PolxBaseIdeo"),
  calc_var_share(d_full, "Polarization_lag1 * Base_Ideology",
                 "Polarization_lag1 + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology)",
                 "State + Year", "Full_C5c_PolxBaseIdeo")
)
write.csv(lev_all, file.path(out_dir, "kill_c5_00_leverage_anatomy.csv"), row.names = FALSE)

cat("\nTop 6 High-Leverage States per Claim (Residualized Identifying Variance Share %):\n")
for (lb in unique(lev_all$label)) {
  top6 <- lev_all %>% filter(label == lb) %>% slice(1:6)
  cat(sprintf("  %-24s: %s (Top5 sum = %.1f%%)\n", lb,
              paste(sprintf("%s(%.1f%%)", top6$State, top6$var_share_pct), collapse = ", "),
              sum(top6$var_share_pct[1:5])))
}

# ==============================================================================
# MODULE 1: CLAIM C5a — INDUSTRIAL POLARIZATION TRAP (Polarization_lag1 x z_Base_Mfg)
# ==============================================================================
cat("\n================================================================================\n")
cat("MODULE 1: KILL-TESTING CLAIM C5a (Polarization_lag1 x z_Base_Mfg -> Mandates)\n")
cat("================================================================================\n")

c5a_dvs <- c("RPS_binding", "climate_irt", "Pol_MandateCount", "EERS_target",
             "Pol_CleanBinaryCount_Balanced", "GasTax")

# 1.1 Split Comparison Table: Discovery | Holdout A (98-16 & 98-20) | Holdout B (40st & 50st) | Full Sample
c5a_splits <- list()
for (dv in c5a_dvs) {
  fml_prereg <- as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year"))
  fml_parsim <- as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + Year"))
  fml_bare   <- as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Mfg | State + Year"))

  for (sn in names(splits)) {
    df_s <- splits[[sn]]
    c5a_splits[[length(c5a_splits)+1]] <- extract_term(fml_prereg, df_s, "Polarization_lag1:z_Base_Mfg",
                                                       meta = list(claim = "C5a", dv = dv, split = sn, spec = "PreReg_RegYr_MfgYr_IdeoIntYr"))
    c5a_splits[[length(c5a_splits)+1]] <- extract_term(fml_parsim, df_s, "Polarization_lag1:z_Base_Mfg",
                                                       meta = list(claim = "C5a", dv = dv, split = sn, spec = "Parsim_StYr_MfgYr_IdeoIntYr"))
    c5a_splits[[length(c5a_splits)+1]] <- extract_term(fml_bare,   df_s, "Polarization_lag1:z_Base_Mfg",
                                                       meta = list(claim = "C5a", dv = dv, split = sn, spec = "Bare_TWFE"))
  }

  # Formal Discovery vs Holdout A & Pre-2016 vs Post-2016 interaction tests in Full Sample
  fml_hetA <- as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Mfg * holdout_state + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year"))
  fml_hetB <- as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Mfg * Post2016 + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year"))
  c5a_splits[[length(c5a_splits)+1]] <- extract_term(fml_hetA, d_full, "Polarization_lag1:z_Base_Mfg:holdout_state",
                                                     meta = list(claim = "C5a_HetTest", dv = dv, split = "Full_50st_9820", spec = "Diff_HoldoutA_vs_Disc"))
  c5a_splits[[length(c5a_splits)+1]] <- extract_term(fml_hetB, d_full, "Polarization_lag1:z_Base_Mfg:Post2016",
                                                     meta = list(claim = "C5a_HetTest", dv = dv, split = "Full_50st_9820", spec = "Diff_Post2016_vs_Pre"))
}
df_c5a_splits <- bind_rows(c5a_splits)
write.csv(df_c5a_splits, file.path(out_dir, "kill_c5_a_splits.csv"), row.names = FALSE)

cat("\n[C5a] Split Comparison — Pre-Registered Spec (RegYr + Mfg*Yr + Ideo*Pol + Ideo*Yr):\n")
print(df_c5a_splits %>%
        filter(spec == "PreReg_RegYr_MfgYr_IdeoIntYr") %>%
        select(dv, split, est, se, t, p, n, n_states) %>%
        mutate(across(c(est, se, t, p), ~round(.x, 4))), n = 50)

cat("\n[C5a] Split Comparison — Parsimonious Spec (State + Year + Mfg*Yr + Ideo*Pol + Ideo*Yr):\n")
print(df_c5a_splits %>%
        filter(spec == "Parsim_StYr_MfgYr_IdeoIntYr") %>%
        select(dv, split, est, se, t, p, n, n_states) %>%
        mutate(across(c(est, se, t, p), ~round(.x, 4))), n = 50)

cat("\n[C5a] Formal Holdout Heterogeneity Tests (Holdout A diff & Post-2016 diff):\n")
print(df_c5a_splits %>%
        filter(claim == "C5a_HetTest") %>%
        select(dv, spec, est, se, t, p, n) %>%
        mutate(across(c(est, se, t, p), ~round(.x, 4))), n = 20)

# 1.2 Alternative FEs & Clustering (Full Sample 50st 1998-2020 AND Discovery)
c5a_fe_specs <- list(
  "FE1_State_Year"       = "State + Year",
  "FE2_CensusRegion_Yr"  = "State + CensusRegion^Year",
  "FE3_BEARegion_Yr"     = "State + BEARegion^Year",
  "FE4_CensusDiv_Yr"     = "State + CensusDivision^Year",
  "FE5_StateTrends_Yr"   = "State[Year_num] + Year",
  "FE6_StateTrends_RegY" = "State[Year_num] + CensusRegion^Year"
)
c5a_vcovs <- list(
  "Clust_State"     = ~State,
  "Clust_StateYear" = ~State + Year,
  "DK_DriscollKraay" = "DK",
  "Clust_CensusDiv" = ~CensusDivision
)

c5a_fe_res <- list()
for (samp_nm in c("Discovery", "FullSample")) {
  df_s <- if (samp_nm == "Discovery") d_disc else d_full
  for (dv in c("RPS_binding", "climate_irt", "Pol_MandateCount", "EERS_target")) {
    for (fe_nm in names(c5a_fe_specs)) {
      fml <- as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | ", c5a_fe_specs[[fe_nm]]))
      vc_list <- if (fe_nm == "FE2_CensusRegion_Yr") names(c5a_vcovs) else "Clust_State"
      for (vc_nm in vc_list) {
        vc_arg <- c5a_vcovs[[vc_nm]]
        if (identical(vc_arg, "DK")) {
          m_dk <- tryCatch(feols(fml, data = df_s, panel.id = ~State + Year, vcov = "DK"), error = function(e) NULL)
          if (!is.null(m_dk)) {
            ct <- coeftable(m_dk)
            idx <- grep("Polarization_lag1:z_Base_Mfg", rownames(ct))[1]
            r <- tibble(term = rownames(ct)[idx], est = ct[idx,1], se = ct[idx,2], t = ct[idx,3], p = ct[idx,4],
                        n = nobs(m_dk), n_states = n_distinct(df_s$State),
                        r2_within = as.numeric(fitstat(m_dk, "wr2")[[1]]), note = "ok",
                        sample = samp_nm, dv = dv, fe = fe_nm, vcov = vc_nm)
            c5a_fe_res[[length(c5a_fe_res)+1]] <- r
          }
        } else {
          c5a_fe_res[[length(c5a_fe_res)+1]] <- extract_term(fml, df_s, "Polarization_lag1:z_Base_Mfg", vcov_arg = vc_arg,
                                                             meta = list(sample = samp_nm, dv = dv, fe = fe_nm, vcov = vc_nm))
        }
      }
    }
  }
}
df_c5a_fe <- bind_rows(c5a_fe_res)
write.csv(df_c5a_fe, file.path(out_dir, "kill_c5_a_fe_cluster.csv"), row.names = FALSE)

cat("\n[C5a] Alternative FEs & Clustering (Full Sample 50st 1998-2020):\n")
print(df_c5a_fe %>%
        filter(sample == "FullSample") %>%
        select(dv, fe, vcov, est, se, t, p) %>%
        mutate(across(c(est, se, t, p), ~round(.x, 4))), n = 50)

# 1.3 Hostile Reviewer 2 Attacks on C5a: Codings, Nonlinearity, Horse Race (C3), Regional/Leverage Drops, Leads, Placebos
c5a_rob <- list()
add_c5a <- function(fml, df_s, pat, block, dv, spec_lbl, samp_lbl = "Full50_9820") {
  c5a_rob[[length(c5a_rob)+1]] <<- extract_term(fml, df_s, pat,
                                                meta = list(block = block, dv = dv, spec = spec_lbl, sample = samp_lbl))
}

for (dv in c("RPS_binding", "climate_irt", "Pol_MandateCount", "EERS_target")) {
  # A. Alternative Manufacturing codings (Full Sample & Discovery)
  for (sn in c("Full50_9820", "Disc40_9816")) {
    df_s <- if (sn == "Full50_9820") d_full else d_disc
    add_c5a(as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Emp_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Emp_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year")),
            df_s, "Polarization_lag1:z_Base_Emp_Mfg", "Alt_Coding", dv, "Emp_Mfg_Share_Base9800", sn)
    add_c5a(as.formula(paste0(dv, " ~ Polarization_lag1 * z_log_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_log_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year")),
            df_s, "Polarization_lag1:z_log_Base_Mfg", "Alt_Coding", dv, "log_GDP_Mfg_Base9800", sn)
    add_c5a(as.formula(paste0(dv, " ~ Polarization_lag1 * z_GDP_Mfg_lag1 + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year")),
            df_s, "Polarization_lag1:z_GDP_Mfg_lag1", "Alt_Coding", dv, "TimeVarying_GDP_Mfg_lag1", sn)
    add_c5a(as.formula(paste0(dv, " ~ Polarization_lag1 * z_GDP_Mfg_tv + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year")),
            df_s, "Polarization_lag1:z_GDP_Mfg_tv", "Alt_Coding", dv, "TimeVarying_GDP_Mfg_t", sn)
    add_c5a(as.formula(paste0(dv, " ~ Polarization_lag1 * z_Emp_Mfg_lag1 + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Emp_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year")),
            df_s, "Polarization_lag1:z_Emp_Mfg_lag1", "Alt_Coding", dv, "TimeVarying_Emp_Mfg_lag1", sn)
    add_c5a(as.formula(paste0(dv, " ~ Pol_l1_w * z_Base_Mfg_w + Pol_l1_w:z_Base_Ideo + i(Year, z_Base_Mfg_w) + i(Year, z_Base_Ideo) | State + CensusRegion^Year")),
            df_s, "Pol_l1_w:z_Base_Mfg_w", "Alt_Coding", dv, "Winsorized_5_95", sn)
  }

  # B. Nonlinear Binning (Tertiles & Quartiles of Base_Mfg_Share, Full Sample)
  m_t <- as.formula(paste0(dv, " ~ Polarization_lag1 * Mfg_Tert + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Ideo) | State + CensusRegion^Year + Mfg_Tert^Year"))
  add_c5a(m_t, d_full, "^Polarization_lag1$", "Nonlinear_Tertile", dv, "Tert1_LowMfg_Slope")
  add_c5a(m_t, d_full, "Polarization_lag1:Mfg_TertMid_Mfg", "Nonlinear_Tertile", dv, "Tert2_Mid_vs_Low")
  add_c5a(m_t, d_full, "Polarization_lag1:Mfg_TertHigh_Mfg", "Nonlinear_Tertile", dv, "Tert3_High_vs_Low")

  m_q <- as.formula(paste0(dv, " ~ Polarization_lag1 * Mfg_Quart + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Ideo) | State + CensusRegion^Year + Mfg_Quart^Year"))
  add_c5a(m_q, d_full, "^Polarization_lag1$", "Nonlinear_Quartile", dv, "Q1_LowMfg_Slope")
  add_c5a(m_q, d_full, "Polarization_lag1:Mfg_QuartQ2", "Nonlinear_Quartile", dv, "Q2_vs_Q1")
  add_c5a(m_q, d_full, "Polarization_lag1:Mfg_QuartQ3", "Nonlinear_Quartile", dv, "Q3_vs_Q1")
  add_c5a(m_q, d_full, "Polarization_lag1:Mfg_QuartQ4", "Nonlinear_Quartile", dv, "Q4_vs_Q1")

  # Subgroup TWFE slopes by Mfg Tertile (Full Sample)
  for (g in levels(d_full$Mfg_Tert)) {
    add_c5a(as.formula(paste0(dv, " ~ Polarization_lag1 | State + Year")),
            filter(d_full, Mfg_Tert == g), "^Polarization_lag1$", "Subgroup_MfgTert", dv, paste0("Subgroup_", g), paste0("Full_", g))
  }

  # C. Candidate 3 Horse Race (z_cult x z_polar) & Additional Controls
  d_c3_full <- d_full %>% filter(Year >= 1999, !is.na(z_cult), !is.na(z_polar))
  d_c3_disc <- d_disc %>% filter(Year >= 1999, !is.na(z_cult), !is.na(z_polar))
  fml_c3 <- as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + (z_econ + z_cult) * z_polar + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) + i(Year, z_econ) + i(Year, z_cult) | State + CensusRegion^Year"))
  add_c5a(fml_c3, d_c3_full, "Polarization_lag1:z_Base_Mfg", "HorseRace_C3", dv, "PolxMfg_ctrl_C3_Full9919", "Full50_9919")
  add_c5a(fml_c3, d_c3_full, "z_cult:z_polar", "HorseRace_C3", dv, "C3_CultxPol_in_HorseRace_Full9919", "Full50_9919")
  add_c5a(fml_c3, d_c3_disc, "Polarization_lag1:z_Base_Mfg", "HorseRace_C3", dv, "PolxMfg_ctrl_C3_Disc9916", "Disc40_9916")
  add_c5a(fml_c3, d_c3_disc, "z_cult:z_polar", "HorseRace_C3", dv, "C3_CultxPol_in_HorseRace_Disc9916", "Disc40_9916")

  # Additional political/economic controls & 6-way moderator horse race
  fml_ctrl <- as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + Ideology_lag1 + UnifiedRep_lag1 + log_RGDPpc + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year"))
  add_c5a(fml_ctrl, d_full, "Polarization_lag1:z_Base_Mfg", "Controls", dv, "Plus_Ideo_UnifRep_RGDP")

  fml_6way <- as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + Polarization_lag1:z_Base_Coal + Polarization_lag1:z_Base_Union + Polarization_lag1:z_PctUrban + Polarization_lag1:EverDeregulated + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) + i(Year, z_Base_Coal) | State + CensusRegion^Year"))
  add_c5a(fml_6way, d_full, "Polarization_lag1:z_Base_Mfg", "Controls", dv, "6Way_Moderator_HorseRace")

  # Asymmetric Dems vs Reps in manufacturing states
  fml_dr <- as.formula(paste0(dv, " ~ Dems_lag1 * z_Base_Mfg + Reps_lag1 * z_Base_Mfg + Dems_lag1:z_Base_Ideo + Reps_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year"))
  add_c5a(fml_dr, d_full, "Dems_lag1:z_Base_Mfg", "Asym_Party", dv, "Dems_lag1_x_Mfg")
  add_c5a(fml_dr, d_full, "z_Base_Mfg:Reps_lag1", "Asym_Party", dv, "Reps_lag1_x_Mfg")

  # D. Regional & High-Leverage Drops (Full Sample 50st)
  fml_base <- as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year"))
  add_c5a(fml_base, filter(d_full, !State %in% c("MI","IN","OH","WI","IA","IL","PA")),
          "Polarization_lag1:z_Base_Mfg", "Drops", dv, "Drop_RustBelt_7st", "NoRustBelt43")
  add_c5a(fml_base, filter(d_full, CensusRegion != "Midwest"),
          "Polarization_lag1:z_Base_Mfg", "Drops", dv, "Drop_All_Midwest_12st", "NoMidwest38")
  add_c5a(fml_base, filter(d_full, !State %in% c("CO","MO")),
          "Polarization_lag1:z_Base_Mfg", "Drops", dv, "Drop_CO_MO_HighPolVar", "NoCOMO48")
  top5_pol <- lev_all %>% filter(label == "Full_PolLag1_TWFE") %>% slice(1:5) %>% pull(State)
  add_c5a(fml_base, filter(d_full, !State %in% top5_pol),
          "Polarization_lag1:z_Base_Mfg", "Drops", dv, paste0("Drop_Top5PolVar_", paste(top5_pol, collapse="_")), "NoTop5Pol45")
  top5_mfg <- st50 %>% arrange(desc(Base_Mfg_Share)) %>% slice(1:5) %>% pull(State)
  add_c5a(fml_base, filter(d_full, !State %in% top5_mfg),
          "Polarization_lag1:z_Base_Mfg", "Drops", dv, paste0("Drop_Top5Mfg_", paste(top5_mfg, collapse="_")), "NoTop5Mfg45")
  add_c5a(fml_base, filter(d_full, !State %in% c("CA","CO")),
          "Polarization_lag1:z_Base_Mfg", "Drops", dv, "Drop_CA_CO", "NoCACO48")

  # E. Lead Placebos & Distributed Lags (Full Sample & Discovery)
  fml_ll1 <- as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Mfg + Polarization_lead1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year"))
  add_c5a(fml_ll1, d_full, "Polarization_lag1:z_Base_Mfg",  "LeadLag", dv, "Joint_Lag1_Full")
  add_c5a(fml_ll1, d_full, "z_Base_Mfg:Polarization_lead1", "LeadLag", dv, "Joint_Lead1_Full")
  add_c5a(fml_ll1, d_disc, "Polarization_lag1:z_Base_Mfg",  "LeadLag", dv, "Joint_Lag1_Disc", "Disc40_9816")
  add_c5a(fml_ll1, d_disc, "z_Base_Mfg:Polarization_lead1", "LeadLag", dv, "Joint_Lead1_Disc", "Disc40_9816")

  fml_l1only <- as.formula(paste0(dv, " ~ Polarization_lead1 * z_Base_Mfg + Polarization_lead1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year"))
  add_c5a(fml_l1only, d_full, "Polarization_lead1:z_Base_Mfg", "LeadLag", dv, "Lead1_Only_Full")
  fml_l2only <- as.formula(paste0(dv, " ~ Polarization_lead2 * z_Base_Mfg + Polarization_lead2:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year"))
  add_c5a(fml_l2only, d_full, "Polarization_lead2:z_Base_Mfg", "LeadLag", dv, "Lead2_Only_Full")
  fml_lag2 <- as.formula(paste0(dv, " ~ Polarization_lag2 * z_Base_Mfg + Polarization_lag2:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year"))
  add_c5a(fml_lag2, d_full, "Polarization_lag2:z_Base_Mfg", "LeadLag", dv, "Lag2_Full")
}

# F. Placebo Outcomes (Full Sample 50st 1998-2020)
for (pdv in c("GasTax", "log_RGDPpc", "JobsPerCapita", "WagesPerWorker",
              "policy_updated_social", "policy_updated_economic")) {
  add_c5a(as.formula(paste0(pdv, " ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year")),
          d_full, "Polarization_lag1:z_Base_Mfg", "Placebo_Outcome", pdv, "PreReg_Placebo_Full")
}

df_c5a_rob <- bind_rows(c5a_rob)
write.csv(df_c5a_rob, file.path(out_dir, "kill_c5_a_robustness.csv"), row.names = FALSE)

cat("\n[C5a] Key Robustness Attacks on RPS_binding & climate_irt (Full Sample unless noted):\n")
print(df_c5a_rob %>%
        filter(dv %in% c("RPS_binding", "climate_irt", "GasTax", "log_RGDPpc", "policy_updated_social", "policy_updated_economic")) %>%
        select(block, dv, spec, sample, est, se, t, p) %>%
        mutate(across(c(est, se, t, p), ~round(.x, 4))), n = 120)

# 1.4 50-State LOSO for C5a
c5a_loso <- bind_rows(
  run_loso_df(RPS_binding ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
              d_full, "Polarization_lag1:z_Base_Mfg", "C5a", "RPS_binding", "PreReg_Full50"),
  run_loso_df(climate_irt ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
              d_full, "Polarization_lag1:z_Base_Mfg", "C5a", "climate_irt", "PreReg_Full50"),
  run_loso_df(Pol_MandateCount ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
              d_full, "Polarization_lag1:z_Base_Mfg", "C5a", "Pol_MandateCount", "PreReg_Full50"),
  run_loso_df(EERS_target ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
              d_full, "Polarization_lag1:z_Base_Mfg", "C5a", "EERS_target", "PreReg_Full50")
)
write.csv(c5a_loso, file.path(out_dir, "kill_c5_a_loso.csv"), row.names = FALSE)

cat("\n[C5a] 50-State LOSO Summary (Full Sample 1998-2020):\n")
print(c5a_loso %>%
        group_by(dv) %>%
        summarise(
          b_full = first(b_full), p_full = first(p_full),
          min_b = min(est), max_b = max(est),
          max_p = max(p), worst_st = dropped[which.max(p)],
          sig05_cnt = sum(sig05), sig10_cnt = sum(sig10), n_loso = n(),
          .groups = "drop"
        ) %>% mutate(across(where(is.numeric), ~round(.x, 4))))

# 1.5 Permutation Inference (B = 500) & sensemakr for C5a
cat("\n[C5a] Running Permutation Inference (B=500) & sensemakr...\n")
c5a_ri <- bind_rows(
  run_ri_state_perm(RPS_binding ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
                    d_full, "Polarization_lag1:z_Base_Mfg", "z_Base_Mfg", B = 500) %>% mutate(dv = "RPS_binding", spec = "PreReg_Full50"),
  run_ri_state_perm(climate_irt ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
                    d_full, "Polarization_lag1:z_Base_Mfg", "z_Base_Mfg", B = 500) %>% mutate(dv = "climate_irt", spec = "PreReg_Full50"),
  run_ri_state_perm(Pol_MandateCount ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
                    d_full, "Polarization_lag1:z_Base_Mfg", "z_Base_Mfg", B = 500) %>% mutate(dv = "Pol_MandateCount", spec = "PreReg_Full50"),
  run_ri_state_perm(EERS_target ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
                    d_full, "Polarization_lag1:z_Base_Mfg", "z_Base_Mfg", B = 500) %>% mutate(dv = "EERS_target", spec = "PreReg_Full50")
)

c5a_sm <- bind_rows(
  run_sensemakr_fwl(d_full, "RPS_binding", "Polarization_lag1 * z_Base_Mfg", "Polarization_lag1 * z_Base_Ideo",
                    "Polarization_lag1 + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo)", "State + CensusRegion^Year", "C5a_RPS_Full50"),
  run_sensemakr_fwl(d_full, "climate_irt", "Polarization_lag1 * z_Base_Mfg", "Polarization_lag1 * z_Base_Ideo",
                    "Polarization_lag1 + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo)", "State + CensusRegion^Year", "C5a_CIRT_Full50"),
  run_sensemakr_fwl(d_full, "Pol_MandateCount", "Polarization_lag1 * z_Base_Mfg", "Polarization_lag1 * z_Base_Ideo",
                    "Polarization_lag1 + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo)", "State + CensusRegion^Year", "C5a_Mandate_Full50"),
  run_sensemakr_fwl(d_full, "EERS_target", "Polarization_lag1 * z_Base_Mfg", "Polarization_lag1 * z_Base_Ideo",
                    "Polarization_lag1 + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo)", "State + CensusRegion^Year", "C5a_EERS_Full50")
)
write.csv(c5a_ri, file.path(out_dir, "kill_c5_a_ri.csv"), row.names = FALSE)
write.csv(c5a_sm, file.path(out_dir, "kill_c5_a_sensemakr.csv"), row.names = FALSE)
print(c5a_ri %>% mutate(across(where(is.numeric), ~round(.x, 4))))
print(c5a_sm %>% mutate(across(where(is.numeric), ~round(.x, 4))))

# ==============================================================================
# MODULE 2: CLAIM C5b — COAL-SPECIFIC IDEOLOGICAL CONFLICT (Ideology_lag1 x z_Base_Coal)
# ==============================================================================
cat("\n================================================================================\n")
cat("MODULE 2: KILL-TESTING CLAIM C5b (Ideology_lag1 x z_Base_Coal, NOT OG -> Policy)\n")
cat("================================================================================\n")

c5b_dvs <- c("climate_irt", "Pol_CleanBinaryCount_Balanced", "Pol_MandateCount",
             "RPS_binding", "EERS_target", "GasTax")

# 2.1 Split Comparison Table
c5b_splits <- list()
for (dv in c5b_dvs) {
  # Exact Pre-Registered Spec from Hunt 3 (line 389 & 597): RegYr + CoalYr + Ideo:BaseIdeo (NO i(Year, z_Base_Ideo)!)
  fml_prereg <- as.formula(paste0(dv, " ~ Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year"))
  # CRITICAL R2 FIX: Add i(Year, z_Base_Ideo)!!
  fml_ideoYr <- as.formula(paste0(dv, " ~ Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) + i(Year, z_Base_Ideo) | State + CensusRegion^Year"))
  # Parsimonious State + Year + CoalYr
  fml_parsim <- as.formula(paste0(dv, " ~ Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + Year"))
  # Horse Race Coal vs OG (Hunt 3 line 391)
  fml_hr     <- as.formula(paste0(dv, " ~ Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_OG + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) + i(Year, z_Base_OG) | State + CensusRegion^Year"))

  for (sn in names(splits)) {
    df_s <- splits[[sn]]
    c5b_splits[[length(c5b_splits)+1]] <- extract_term(fml_prereg, df_s, "Ideology_lag1:z_Base_Coal",
                                                       meta = list(claim = "C5b_Coal", dv = dv, split = sn, spec = "PreReg_RegYr_CoalYr_IdeoInt"))
    c5b_splits[[length(c5b_splits)+1]] <- extract_term(fml_ideoYr, df_s, "Ideology_lag1:z_Base_Coal",
                                                       meta = list(claim = "C5b_Coal", dv = dv, split = sn, spec = "Plus_BaseIdeoXYr"))
    c5b_splits[[length(c5b_splits)+1]] <- extract_term(fml_parsim, df_s, "Ideology_lag1:z_Base_Coal",
                                                       meta = list(claim = "C5b_Coal", dv = dv, split = sn, spec = "Parsim_StYr_CoalYr_IdeoInt"))
    c5b_splits[[length(c5b_splits)+1]] <- extract_term(fml_hr, df_s, "Ideology_lag1:z_Base_Coal",
                                                       meta = list(claim = "C5b_HR_Coal", dv = dv, split = sn, spec = "HorseRace_Coal_vs_OG"))
    c5b_splits[[length(c5b_splits)+1]] <- extract_term(fml_hr, df_s, "Ideology_lag1:z_Base_OG",
                                                       meta = list(claim = "C5b_HR_OG", dv = dv, split = sn, spec = "HorseRace_Coal_vs_OG"))
  }

  # Formal Heterogeneity tests (Holdout A vs Disc, Post2016 vs Pre)
  fml_hetA <- as.formula(paste0(dv, " ~ Ideology_lag1 * z_Base_Coal * holdout_state + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year"))
  fml_hetB <- as.formula(paste0(dv, " ~ Ideology_lag1 * z_Base_Coal * Post2016 + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year"))
  c5b_splits[[length(c5b_splits)+1]] <- extract_term(fml_hetA, d_full, "Ideology_lag1:z_Base_Coal:holdout_state",
                                                     meta = list(claim = "C5b_HetTest", dv = dv, split = "Full_50st_9820", spec = "Diff_HoldoutA_vs_Disc"))
  c5b_splits[[length(c5b_splits)+1]] <- extract_term(fml_hetB, d_full, "Ideology_lag1:z_Base_Coal:Post2016",
                                                     meta = list(claim = "C5b_HetTest", dv = dv, split = "Full_50st_9820", spec = "Diff_Post2016_vs_Pre"))
}
df_c5b_splits <- bind_rows(c5b_splits)
write.csv(df_c5b_splits, file.path(out_dir, "kill_c5_b_splits.csv"), row.names = FALSE)

cat("\n[C5b] Split Comparison on climate_irt (PreReg vs +BaseIdeoXYr vs Parsim vs Coal/OG HorseRace):\n")
print(df_c5b_splits %>%
        filter(dv == "climate_irt") %>%
        select(claim, spec, split, est, se, t, p, n, n_states) %>%
        mutate(across(c(est, se, t, p), ~round(.x, 4))), n = 50)

cat("\n[C5b] Other DVs (Discovery vs Full Sample, PreReg & +BaseIdeoXYr):\n")
print(df_c5b_splits %>%
        filter(dv != "climate_irt", split %in% c("1_Discovery_40st_9816", "6_FullSample_50st_9820"),
               spec %in% c("PreReg_RegYr_CoalYr_IdeoInt", "Plus_BaseIdeoXYr")) %>%
        select(dv, spec, split, est, se, t, p) %>%
        mutate(across(c(est, se, t, p), ~round(.x, 4))), n = 40)

# 2.2 Alternative FEs & Clustering for C5b (on climate_irt, Discovery & Full Sample, both PreReg & +BaseIdeoXYr)
c5b_fe_res <- list()
for (samp_nm in c("Discovery", "FullSample")) {
  df_s <- if (samp_nm == "Discovery") d_disc else d_full
  for (ideo_yr in c(FALSE, TRUE)) {
    rhs <- if (!ideo_yr) {
      "Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal)"
    } else {
      "Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) + i(Year, z_Base_Ideo)"
    }
    sp_tag <- ifelse(ideo_yr, "Plus_BaseIdeoXYr", "PreReg")
    for (fe_nm in names(c5a_fe_specs)) {
      fml <- as.formula(paste0("climate_irt ~ ", rhs, " | ", c5a_fe_specs[[fe_nm]]))
      vc_list <- if (fe_nm == "FE2_CensusRegion_Yr") names(c5a_vcovs) else "Clust_State"
      for (vc_nm in vc_list) {
        vc_arg <- c5a_vcovs[[vc_nm]]
        if (identical(vc_arg, "DK")) {
          m_dk <- tryCatch(feols(fml, data = df_s, panel.id = ~State + Year, vcov = "DK"), error = function(e) NULL)
          if (!is.null(m_dk)) {
            ct <- coeftable(m_dk); idx <- grep("Ideology_lag1:z_Base_Coal", rownames(ct))[1]
            c5b_fe_res[[length(c5b_fe_res)+1]] <- tibble(
              term = rownames(ct)[idx], est = ct[idx,1], se = ct[idx,2], t = ct[idx,3], p = ct[idx,4],
              n = nobs(m_dk), n_states = n_distinct(df_s$State),
              r2_within = as.numeric(fitstat(m_dk, "wr2")[[1]]), note = "ok",
              sample = samp_nm, variant = sp_tag, fe = fe_nm, vcov = vc_nm
            )
          }
        } else {
          c5b_fe_res[[length(c5b_fe_res)+1]] <- extract_term(fml, df_s, "Ideology_lag1:z_Base_Coal", vcov_arg = vc_arg,
                                                             meta = list(sample = samp_nm, variant = sp_tag, fe = fe_nm, vcov = vc_nm))
        }
      }
    }
  }
}
df_c5b_fe <- bind_rows(c5b_fe_res)
write.csv(df_c5b_fe, file.path(out_dir, "kill_c5_b_fe_cluster.csv"), row.names = FALSE)

cat("\n[C5b] Alternative FEs & Clustering on climate_irt (Full Sample):\n")
print(df_c5b_fe %>%
        filter(sample == "FullSample") %>%
        select(variant, fe, vcov, est, se, t, p) %>%
        mutate(across(c(est, se, t, p), ~round(.x, 4))), n = 40)

# 2.3 Hostile Reviewer 2 Attacks on C5b: Alternative Coal Codings, Drops, Horse Races, Leads, Placebos
c5b_rob <- list()
add_c5b <- function(fml, df_s, pat, block, spec_lbl, dv = "climate_irt", samp_lbl = "Full50_9820") {
  c5b_rob[[length(c5b_rob)+1]] <<- extract_term(fml, df_s, pat,
                                                meta = list(block = block, dv = dv, spec = spec_lbl, sample = samp_lbl))
}

for (sn in c("Full50_9820", "Disc40_9816")) {
  df_s <- if (sn == "Full50_9820") d_full else d_disc
  # Alternative Coal Codings (both without and with i(Year, z_Base_Ideo))
  add_c5b(climate_irt ~ Ideology_lag1 * z_Base_CoalGen + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_CoalGen) | State + CensusRegion^Year,
          df_s, "Ideology_lag1:z_Base_CoalGen", "Alt_Coal_Coding", "Base_CoalGen_Share_Consumption", "climate_irt", sn)
  add_c5b(climate_irt ~ Ideology_lag1 * z_Base_CoalGen + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_CoalGen) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
          df_s, "Ideology_lag1:z_Base_CoalGen", "Alt_Coal_Coding", "Base_CoalGen_Share_PlusIdeoYr", "climate_irt", sn)
  add_c5b(climate_irt ~ Ideology_lag1 * Any_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, Any_Base_Coal) | State + CensusRegion^Year,
          df_s, "Ideology_lag1:Any_Base_Coal", "Alt_Coal_Coding", "Binary_AnyCoalProd", "climate_irt", sn)
  add_c5b(climate_irt ~ Ideology_lag1 * Any_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, Any_Base_Coal) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
          df_s, "Ideology_lag1:Any_Base_Coal", "Alt_Coal_Coding", "Binary_AnyCoalProd_PlusIdeoYr", "climate_irt", sn)
  add_c5b(climate_irt ~ Ideology_lag1 * z_Base_CoalRaw + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_CoalRaw) | State + CensusRegion^Year,
          df_s, "Ideology_lag1:z_Base_CoalRaw", "Alt_Coal_Coding", "Raw_CoalProd_pc_Linear", "climate_irt", sn)
  add_c5b(climate_irt ~ Ideology_lag1 * z_CoalRaw_w + Ideology_lag1:z_Base_Ideo + i(Year, z_CoalRaw_w) | State + CensusRegion^Year,
          df_s, "Ideology_lag1:z_CoalRaw_w", "Alt_Coal_Coding", "Raw_CoalProd_pc_Winsor5_95", "climate_irt", sn)
  add_c5b(climate_irt ~ Ideology_lag1 * z_Base_MiningExOG + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_MiningExOG) | State + CensusRegion^Year,
          df_s, "Ideology_lag1:z_Base_MiningExOG", "Alt_Coal_Coding", "GDP_MiningExOG_Share", "climate_irt", sn)
  add_c5b(climate_irt ~ Ideology_lag1 * z_log_CoalProd_l1 + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year,
          df_s, "Ideology_lag1:z_log_CoalProd_l1", "Alt_Coal_Coding", "TimeVarying_logCoalProd_lag1", "climate_irt", sn)
  add_c5b(climate_irt ~ Ideology_lag1 * z_Gen_Coal_l1 + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_CoalGen) | State + CensusRegion^Year,
          df_s, "Ideology_lag1:z_Gen_Coal_l1", "Alt_Coal_Coding", "TimeVarying_GenCoalShare_lag1", "climate_irt", sn)
}

# Nonlinear Coal Groups (Zero vs Low vs Major Coal, Full Sample)
m_cg <- climate_irt ~ Ideology_lag1 * Coal_Grp + Ideology_lag1:z_Base_Ideo | State + CensusRegion^Year + Coal_Grp^Year
add_c5b(m_cg, d_full, "^Ideology_lag1$", "Nonlinear_CoalGrp", "Grp0_ZeroCoal_Slope")
add_c5b(m_cg, d_full, "Ideology_lag1:Coal_Grp1_LowCoal", "Nonlinear_CoalGrp", "Grp1_LowCoal_vs_Zero")
add_c5b(m_cg, d_full, "Ideology_lag1:Coal_Grp2_MajorCoal", "Nonlinear_CoalGrp", "Grp2_MajorCoal_vs_Zero")

for (g in levels(d_full$Coal_Grp)) {
  add_c5b(climate_irt ~ Ideology_lag1 | State + Year, filter(d_full, Coal_Grp == g),
          "^Ideology_lag1$", "Subgroup_CoalGrp", paste0("Subgroup_", g), "climate_irt", paste0("Full_", g))
}

# Drops & Horse Races (Full Sample)
fml_c5b_base <- climate_irt ~ Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year
add_c5b(fml_c5b_base, filter(d_full, !State %in% c("WY","WV","ND","KY","MT")), "Ideology_lag1:z_Base_Coal", "Drops", "Drop_Top5Coal_WY_WV_ND_KY_MT", "climate_irt", "NoTop5Coal45")
add_c5b(fml_c5b_base, filter(d_full, !State %in% c("WY","WV")), "Ideology_lag1:z_Base_Coal", "Drops", "Drop_WY_WV", "climate_irt", "NoWY_WV48")
add_c5b(fml_c5b_base, filter(d_full, !State %in% c("CO","MO")), "Ideology_lag1:z_Base_Coal", "Drops", "Drop_CO_MO", "climate_irt", "NoCOMO48")
add_c5b(climate_irt ~ Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
        filter(d_full, !State %in% c("WY","WV","ND","KY","MT")), "Ideology_lag1:z_Base_Coal", "Drops", "Drop_Top5Coal_PlusIdeoYr", "climate_irt", "NoTop5Coal45")

# Horse race with C5a (Pol x Mfg) & with C3 (Cult x Pol) & UnifiedRep
add_c5b(climate_irt ~ Ideology_lag1 * z_Base_Coal + Polarization_lag1 * z_Base_Mfg + Ideology_lag1:z_Base_Ideo + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Coal) + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
        d_full, "Ideology_lag1:z_Base_Coal", "HorseRace", "Ctrl_C5a_PolxMfg_PlusIdeoYr")
add_c5b(climate_irt ~ Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + (z_econ + z_cult) * z_polar + i(Year, z_Base_Coal) + i(Year, z_econ) + i(Year, z_cult) | State + CensusRegion^Year,
        filter(d_full, Year >= 1999, !is.na(z_cult)), "Ideology_lag1:z_Base_Coal", "HorseRace", "Ctrl_C3_CultxPol_Full9919", "climate_irt", "Full50_9919")
add_c5b(climate_irt ~ UnifiedRep_lag1 * z_Base_Coal + UnifiedRep_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year,
        d_full, "UnifiedRep_lag1:z_Base_Coal", "Alt_Treatment", "UnifiedRep_lag1_x_Coal")

# Lead Placebos (Full Sample & Discovery)
add_c5b(climate_irt ~ Ideology_lag1 * z_Base_Coal + Ideology_lead1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year,
        d_full, "Ideology_lag1:z_Base_Coal", "LeadLag", "Joint_Lag1_Full")
add_c5b(climate_irt ~ Ideology_lag1 * z_Base_Coal + Ideology_lead1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year,
        d_full, "z_Base_Coal:Ideology_lead1", "LeadLag", "Joint_Lead1_Full")
add_c5b(climate_irt ~ Ideology_lag1 * z_Base_Coal + Ideology_lead1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year,
        d_disc, "Ideology_lag1:z_Base_Coal", "LeadLag", "Joint_Lag1_Disc", "climate_irt", "Disc40_9816")
add_c5b(climate_irt ~ Ideology_lag1 * z_Base_Coal + Ideology_lead1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year,
        d_disc, "z_Base_Coal:Ideology_lead1", "LeadLag", "Joint_Lead1_Disc", "climate_irt", "Disc40_9816")
add_c5b(climate_irt ~ Ideology_lead1 * z_Base_Coal + Ideology_lead1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year,
        d_full, "Ideology_lead1:z_Base_Coal", "LeadLag", "Lead1_Only_Full")
add_c5b(climate_irt ~ Ideology_lead2 * z_Base_Coal + Ideology_lead2:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year,
        d_full, "Ideology_lead2:z_Base_Coal", "LeadLag", "Lead2_Only_Full")

# Placebo Outcomes for C5b
for (pdv in c("GasTax", "log_RGDPpc", "JobsPerCapita", "policy_updated_social", "policy_updated_economic")) {
  add_c5b(as.formula(paste0(pdv, " ~ Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year")),
          d_full, "Ideology_lag1:z_Base_Coal", "Placebo_Outcome", "PreReg_Placebo_Full", pdv)
}

df_c5b_rob <- bind_rows(c5b_rob)
write.csv(df_c5b_rob, file.path(out_dir, "kill_c5_b_robustness.csv"), row.names = FALSE)

cat("\n[C5b] Key Robustness Attacks on climate_irt:\n")
print(df_c5b_rob %>%
        select(block, dv, spec, sample, est, se, t, p) %>%
        mutate(across(c(est, se, t, p), ~round(.x, 4))), n = 80)

# 2.4 50-State LOSO, Permutation Inference (B=500), & sensemakr for C5b
c5b_loso <- bind_rows(
  run_loso_df(climate_irt ~ Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year,
              d_full, "Ideology_lag1:z_Base_Coal", "C5b", "climate_irt", "PreReg_Full50"),
  run_loso_df(climate_irt ~ Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
              d_full, "Ideology_lag1:z_Base_Coal", "C5b", "climate_irt", "PlusIdeoYr_Full50")
)
write.csv(c5b_loso, file.path(out_dir, "kill_c5_b_loso.csv"), row.names = FALSE)

cat("\n[C5b] 50-State LOSO Summary:\n")
print(c5b_loso %>%
        group_by(spec) %>%
        summarise(
          b_full = first(b_full), p_full = first(p_full),
          min_b = min(est), max_b = max(est),
          max_p = max(p), worst_st = dropped[which.max(p)],
          sig05_cnt = sum(sig05), sig10_cnt = sum(sig10), n_loso = n(),
          .groups = "drop"
        ) %>% mutate(across(where(is.numeric), ~round(.x, 4))))

cat("\n[C5b] Running Permutation Inference (B=500) & sensemakr...\n")
c5b_ri <- bind_rows(
  run_ri_state_perm(climate_irt ~ Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year,
                    d_full, "Ideology_lag1:z_Base_Coal", "z_Base_Coal", B = 500) %>% mutate(spec = "PreReg_Full50"),
  run_ri_state_perm(climate_irt ~ Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
                    d_full, "Ideology_lag1:z_Base_Coal", "z_Base_Coal", B = 500) %>% mutate(spec = "PlusIdeoYr_Full50")
)
c5b_sm <- bind_rows(
  run_sensemakr_fwl(d_full, "climate_irt", "Ideology_lag1 * z_Base_Coal", "Ideology_lag1 * z_Base_Ideo",
                    "Ideology_lag1 + i(Year, z_Base_Coal)", "State + CensusRegion^Year", "C5b_PreReg_Full50"),
  run_sensemakr_fwl(d_full, "climate_irt", "Ideology_lag1 * z_Base_Coal", "Ideology_lag1 * z_Base_Ideo",
                    "Ideology_lag1 + i(Year, z_Base_Coal) + i(Year, z_Base_Ideo)", "State + CensusRegion^Year", "C5b_PlusIdeoYr_Full50")
)
write.csv(c5b_ri, file.path(out_dir, "kill_c5_b_ri.csv"), row.names = FALSE)
write.csv(c5b_sm, file.path(out_dir, "kill_c5_b_sensemakr.csv"), row.names = FALSE)
print(c5b_ri %>% mutate(across(where(is.numeric), ~round(.x, 4))))
print(c5b_sm %>% mutate(across(where(is.numeric), ~round(.x, 4))))

# ==============================================================================
# MODULE 3: CLAIM C5c — POLARIZED GAS TAX EROSION (Polarization_lag1 x Base_Ideology -> GasTax)
# ==============================================================================
cat("\n================================================================================\n")
cat("MODULE 3: KILL-TESTING CLAIM C5c (Polarization_lag1 x Base_Ideology -> GasTax)\n")
cat("================================================================================\n")

# 3.1 Split Comparison Table
c5c_splits <- list()
for (dv in c("GasTax", "log_GasTax", "Nominal_GasTax_est", "GasTax_Hike_1c")) {
  fml_prereg <- as.formula(paste0(dv, " ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year"))
  fml_regyr  <- as.formula(paste0(dv, " ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + CensusRegion^Year"))
  fml_base   <- as.formula(paste0(dv, " ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc | State + Year"))

  for (sn in names(splits)) {
    df_s <- splits[[sn]]
    c5c_splits[[length(c5c_splits)+1]] <- extract_term(fml_prereg, df_s, "Polarization_lag1:Base_Ideology",
                                                       meta = list(claim = "C5c", dv = dv, split = sn, spec = "PreReg_StYr_BaseIdeoXYr"))
    c5c_splits[[length(c5c_splits)+1]] <- extract_term(fml_regyr,  df_s, "Polarization_lag1:Base_Ideology",
                                                       meta = list(claim = "C5c", dv = dv, split = sn, spec = "RegYr_BaseIdeoXYr"))
    c5c_splits[[length(c5c_splits)+1]] <- extract_term(fml_base,   df_s, "Polarization_lag1:Base_Ideology",
                                                       meta = list(claim = "C5c", dv = dv, split = sn, spec = "Base_TWFE_NoIdeoYr"))
  }

  # Formal heterogeneity tests
  fml_hetA <- as.formula(paste0(dv, " ~ Polarization_lag1 * Base_Ideology * holdout_state + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year"))
  fml_hetB <- as.formula(paste0(dv, " ~ Polarization_lag1 * Base_Ideology * Post2016 + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year"))
  c5c_splits[[length(c5c_splits)+1]] <- extract_term(fml_hetA, d_full, "Polarization_lag1:Base_Ideology:holdout_state",
                                                     meta = list(claim = "C5c_HetTest", dv = dv, split = "Full_50st_9820", spec = "Diff_HoldoutA_vs_Disc"))
  c5c_splits[[length(c5c_splits)+1]] <- extract_term(fml_hetB, d_full, "Polarization_lag1:Base_Ideology:Post2016",
                                                     meta = list(claim = "C5c_HetTest", dv = dv, split = "Full_50st_9820", spec = "Diff_Post2016_vs_Pre"))
}
df_c5c_splits <- bind_rows(c5c_splits)
write.csv(df_c5c_splits, file.path(out_dir, "kill_c5_c_splits.csv"), row.names = FALSE)

cat("\n[C5c] Split Comparison — Pre-Registered Spec (+BaseIdeo x Year | State + Year):\n")
print(df_c5c_splits %>%
        filter(spec == "PreReg_StYr_BaseIdeoXYr") %>%
        select(dv, split, est, se, t, p, n, n_states) %>%
        mutate(across(c(est, se, t, p), ~round(.x, 4))), n = 40)

cat("\n[C5c] Split Comparison — GasTax across all 3 baseline specs:\n")
print(df_c5c_splits %>%
        filter(dv == "GasTax") %>%
        select(spec, split, est, se, t, p, n, n_states) %>%
        mutate(across(c(est, se, t, p), ~round(.x, 4))), n = 30)

# 3.2 Alternative FEs & Clustering for C5c
c5c_fe_specs <- c(c5a_fe_specs, list("FE7_IdeoTerc_Yr" = "State + Ideo_Terc^Year"))
c5c_fe_res <- list()
for (samp_nm in c("Discovery", "FullSample")) {
  df_s <- if (samp_nm == "Discovery") d_disc else d_full
  for (dv in c("GasTax", "log_GasTax", "Nominal_GasTax_est")) {
    for (fe_nm in names(c5c_fe_specs)) {
      rhs <- if (fe_nm == "FE7_IdeoTerc_Yr") {
        "Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc"
      } else {
        "Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology)"
      }
      fml <- as.formula(paste0(dv, " ~ ", rhs, " | ", c5c_fe_specs[[fe_nm]]))
      vc_list <- if (fe_nm %in% c("FE1_State_Year", "FE2_CensusRegion_Yr")) names(c5a_vcovs) else "Clust_State"
      for (vc_nm in vc_list) {
        vc_arg <- c5a_vcovs[[vc_nm]]
        if (identical(vc_arg, "DK")) {
          m_dk <- tryCatch(feols(fml, data = df_s, panel.id = ~State + Year, vcov = "DK"), error = function(e) NULL)
          if (!is.null(m_dk)) {
            ct <- coeftable(m_dk); idx <- grep("Polarization_lag1:Base_Ideology", rownames(ct))[1]
            c5c_fe_res[[length(c5c_fe_res)+1]] <- tibble(
              term = rownames(ct)[idx], est = ct[idx,1], se = ct[idx,2], t = ct[idx,3], p = ct[idx,4],
              n = nobs(m_dk), n_states = n_distinct(df_s$State),
              r2_within = as.numeric(fitstat(m_dk, "wr2")[[1]]), note = "ok",
              sample = samp_nm, dv = dv, fe = fe_nm, vcov = vc_nm
            )
          }
        } else {
          c5c_fe_res[[length(c5c_fe_res)+1]] <- extract_term(fml, df_s, "Polarization_lag1:Base_Ideology", vcov_arg = vc_arg,
                                                             meta = list(sample = samp_nm, dv = dv, fe = fe_nm, vcov = vc_nm))
        }
      }
    }
  }
}
df_c5c_fe <- bind_rows(c5c_fe_res)
write.csv(df_c5c_fe, file.path(out_dir, "kill_c5_c_fe_cluster.csv"), row.names = FALSE)

cat("\n[C5c] Alternative FEs & Clustering on GasTax, log_GasTax, Nominal_GasTax_est (Full Sample):\n")
print(df_c5c_fe %>%
        filter(sample == "FullSample") %>%
        select(dv, fe, vcov, est, se, t, p) %>%
        mutate(across(c(est, se, t, p), ~round(.x, 4))), n = 50)

# 3.3 Hostile Reviewer 2 Attacks on C5c: Mechanical Inflation Check, Drops (PA/FL/CA/CO), Mechanisms, Leads, Placebos
c5c_rob <- list()
add_c5c <- function(fml, df_s, pat, block, spec_lbl, dv = "GasTax", samp_lbl = "Full50_9820") {
  c5c_rob[[length(c5c_rob)+1]] <<- extract_term(fml, df_s, pat,
                                                meta = list(block = block, dv = dv, spec = spec_lbl, sample = samp_lbl))
}

# A. Mechanical inflation / initial GasTax check & Nominal vs Real decomposition
add_c5c(GasTax ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) + i(Year, Base_GasTax) | State + Year,
        d_full, "Polarization_lag1:Base_Ideology", "Mech_Inflation", "Ctrl_BaseGasTax_x_Year")
add_c5c(d_GasTax ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        d_full, "Polarization_lag1:Base_Ideology", "Mech_Nominal", "FirstDiff_Real_dGasTax", "d_GasTax")
add_c5c(d_Nominal_GasTax ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        d_full, "Polarization_lag1:Base_Ideology", "Mech_Nominal", "FirstDiff_Nominal_dGasTax", "d_Nominal_GasTax")
add_c5c(GasTax_Hike_05c ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        d_full, "Polarization_lag1:Base_Ideology", "Mech_Nominal", "Hike_0.5c_Prob", "GasTax_Hike_05c")
add_c5c(GasTax_Hike_1c ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        d_full, "Polarization_lag1:Base_Ideology", "Mech_Nominal", "Hike_1c_Prob", "GasTax_Hike_1c")
add_c5c(GasTax_Cut_05c ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        d_full, "Polarization_lag1:Base_Ideology", "Mech_Nominal", "Cut_0.5c_Prob", "GasTax_Cut_05c")

# Subgroup TWFE slopes of Polarization_lag1 within Blue / Purple / Red states (Full Sample & Discovery)
for (sn in c("Full50_9820", "Disc40_9816")) {
  df_s <- if (sn == "Full50_9820") d_full else d_disc
  for (trc in levels(d_full$Ideo_Terc)) {
    add_c5c(GasTax ~ Polarization_lag1 + Ideology_lag1 + log_RGDPpc | State + Year,
            filter(df_s, Ideo_Terc == trc), "^Polarization_lag1$", "Subgroup_IdeoTerc", paste0("Subgroup_", trc, "_GasTax"), "GasTax", sn)
    add_c5c(Nominal_GasTax_est ~ Polarization_lag1 + Ideology_lag1 + log_RGDPpc | State + Year,
            filter(df_s, Ideo_Terc == trc), "^Polarization_lag1$", "Subgroup_IdeoTerc", paste0("Subgroup_", trc, "_Nominal"), "Nominal_GasTax_est", sn)
  }
}

# B. Outlier / High-Variance GasTax & Polarization State Drops
fml_c5c_pre <- GasTax ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year
for (st_d in c("PA", "FL", "CA", "CO")) {
  add_c5c(fml_c5c_pre, filter(d_full, State != st_d), "Polarization_lag1:Base_Ideology", "Drops", paste0("Drop_", st_d), "GasTax", "Full49")
}
add_c5c(fml_c5c_pre, filter(d_full, !State %in% c("PA","FL","CA","CO")), "Polarization_lag1:Base_Ideology", "Drops", "Drop_PA_FL_CA_CO_4st", "GasTax", "NoPAFLCACO46")
add_c5c(fml_c5c_pre, filter(d_disc, !State %in% c("PA","FL","CA","CO")), "Polarization_lag1:Base_Ideology", "Drops", "Drop_PA_FL_CA_CO_Disc", "GasTax", "Disc_NoPAFLCACO36")
add_c5c(fml_c5c_pre, filter(d_full, !State %in% c("CO","MO")), "Polarization_lag1:Base_Ideology", "Drops", "Drop_CO_MO", "GasTax", "NoCOMO48")
add_c5c(fml_c5c_pre, filter(d_full, !State %in% c("PA","CA","WA","NJ","MD","MI","IN","OH")), "Polarization_lag1:Base_Ideology", "Drops", "Drop_BigHikers_8st", "GasTax", "NoBigHikers42")

# Also check Nominal_GasTax_est dropping PA/FL/CA/CO!
add_c5c(Nominal_GasTax_est ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        filter(d_full, !State %in% c("PA","FL","CA","CO")), "Polarization_lag1:Base_Ideology", "Drops", "Nominal_Drop_PA_FL_CA_CO", "Nominal_GasTax_est", "NoPAFLCACO46")
add_c5c(log_GasTax ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        filter(d_full, !State %in% c("PA","FL","CA","CO")), "Polarization_lag1:Base_Ideology", "Drops", "logGasTax_Drop_PA_FL_CA_CO", "log_GasTax", "NoPAFLCACO46")

# C. Alternative political mechanisms: Dems vs Reps, UnifiedRep, SplitLegislature
add_c5c(GasTax ~ Dems_lag1 * Base_Ideology + Reps_lag1 * Base_Ideology + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        d_full, "Dems_lag1:Base_Ideology", "Mechanism_Party", "Dems_lag1_x_BaseIdeo")
add_c5c(GasTax ~ Dems_lag1 * Base_Ideology + Reps_lag1 * Base_Ideology + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        d_full, "Base_Ideology:Reps_lag1", "Mechanism_Party", "Reps_lag1_x_BaseIdeo")
add_c5c(GasTax ~ UnifiedRep_lag1 * Base_Ideology + SplitLegislature_lag1 * Base_Ideology + Polarization_lag1 * Base_Ideology + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        d_full, "Polarization_lag1:Base_Ideology", "Mechanism_Party", "PolxBaseIdeo_Ctrl_UnifRep_Split")
add_c5c(GasTax ~ UnifiedRep_lag1 * Base_Ideology + SplitLegislature_lag1 * Base_Ideology + Polarization_lag1 * Base_Ideology + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        d_full, "UnifiedRep_lag1:Base_Ideology", "Mechanism_Party", "UnifRep_x_BaseIdeo")

# D. Lead Placebos (Full Sample & Discovery)
add_c5c(GasTax ~ Polarization_lag1 * Base_Ideology + Polarization_lead1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        d_full, "Polarization_lag1:Base_Ideology", "LeadLag", "Joint_Lag1_Full")
add_c5c(GasTax ~ Polarization_lag1 * Base_Ideology + Polarization_lead1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        d_full, "Base_Ideology:Polarization_lead1", "LeadLag", "Joint_Lead1_Full")
add_c5c(GasTax ~ Polarization_lag1 * Base_Ideology + Polarization_lead1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        d_disc, "Polarization_lag1:Base_Ideology", "LeadLag", "Joint_Lag1_Disc", "GasTax", "Disc40_9816")
add_c5c(GasTax ~ Polarization_lag1 * Base_Ideology + Polarization_lead1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        d_disc, "Base_Ideology:Polarization_lead1", "LeadLag", "Joint_Lead1_Disc", "GasTax", "Disc40_9816")
add_c5c(GasTax ~ Polarization_lead1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        d_full, "Polarization_lead1:Base_Ideology", "LeadLag", "Lead1_Only_Full")
add_c5c(GasTax ~ Polarization_lead2 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        d_full, "Polarization_lead2:Base_Ideology", "LeadLag", "Lead2_Only_Full")

# E. Placebo Outcomes for C5c (same PreReg spec with i(Year, Base_Ideology))
for (pdv in c("climate_irt", "RPS_binding", "EERS_target", "ElecPrice_cents_kWh", "JobsPerCapita")) {
  add_c5c(as.formula(paste0(pdv, " ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year")),
          d_full, "Polarization_lag1:Base_Ideology", "Placebo_Outcome", "PreReg_Placebo_Full", pdv)
}

df_c5c_rob <- bind_rows(c5c_rob)
write.csv(df_c5c_rob, file.path(out_dir, "kill_c5_c_robustness.csv"), row.names = FALSE)

cat("\n[C5c] Key Robustness Attacks on GasTax:\n")
print(df_c5c_rob %>%
        select(block, dv, spec, sample, est, se, t, p) %>%
        mutate(across(c(est, se, t, p), ~round(.x, 4))), n = 70)

# 3.4 50-State LOSO, Permutation Inference (B=500), & sensemakr for C5c
c5c_loso <- bind_rows(
  run_loso_df(GasTax ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
              d_full, "Polarization_lag1:Base_Ideology", "C5c", "GasTax", "PreReg_Full50"),
  run_loso_df(Nominal_GasTax_est ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
              d_full, "Polarization_lag1:Base_Ideology", "C5c", "Nominal_GasTax_est", "PreReg_Full50"),
  run_loso_df(log_GasTax ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
              d_full, "Polarization_lag1:Base_Ideology", "C5c", "log_GasTax", "PreReg_Full50")
)
write.csv(c5c_loso, file.path(out_dir, "kill_c5_c_loso.csv"), row.names = FALSE)

cat("\n[C5c] 50-State LOSO Summary:\n")
print(c5c_loso %>%
        group_by(dv) %>%
        summarise(
          b_full = first(b_full), p_full = first(p_full),
          min_b = min(est), max_b = max(est),
          max_p = max(p), worst_st = dropped[which.max(p)],
          sig05_cnt = sum(sig05), sig10_cnt = sum(sig10), n_loso = n(),
          .groups = "drop"
        ) %>% mutate(across(where(is.numeric), ~round(.x, 4))))

cat("\n[C5c] Running Permutation Inference (B=500) & sensemakr...\n")
c5c_ri <- bind_rows(
  run_ri_state_perm(GasTax ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
                    d_full, "Polarization_lag1:Base_Ideology", "Base_Ideology", B = 500) %>% mutate(dv = "GasTax", spec = "PreReg_Full50"),
  run_ri_state_perm(Nominal_GasTax_est ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
                    d_full, "Polarization_lag1:Base_Ideology", "Base_Ideology", B = 500) %>% mutate(dv = "Nominal_GasTax_est", spec = "PreReg_Full50"),
  run_ri_state_perm(log_GasTax ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
                    d_full, "Polarization_lag1:Base_Ideology", "Base_Ideology", B = 500) %>% mutate(dv = "log_GasTax", spec = "PreReg_Full50")
)
c5c_sm <- bind_rows(
  run_sensemakr_fwl(d_full, "GasTax", "Polarization_lag1 * Base_Ideology", "Ideology_lag1",
                    "Polarization_lag1 + log_RGDPpc + i(Year, Base_Ideology)", "State + Year", "C5c_GasTax_Full50"),
  run_sensemakr_fwl(d_full, "Nominal_GasTax_est", "Polarization_lag1 * Base_Ideology", "Ideology_lag1",
                    "Polarization_lag1 + log_RGDPpc + i(Year, Base_Ideology)", "State + Year", "C5c_NominalGasTax_Full50"),
  run_sensemakr_fwl(d_full, "log_GasTax", "Polarization_lag1 * Base_Ideology", "Ideology_lag1",
                    "Polarization_lag1 + log_RGDPpc + i(Year, Base_Ideology)", "State + Year", "C5c_logGasTax_Full50")
)
write.csv(c5c_ri, file.path(out_dir, "kill_c5_c_ri.csv"), row.names = FALSE)
write.csv(c5c_sm, file.path(out_dir, "kill_c5_c_sensemakr.csv"), row.names = FALSE)
print(c5c_ri %>% mutate(across(where(is.numeric), ~round(.x, 4))))
print(c5c_sm %>% mutate(across(where(is.numeric), ~round(.x, 4))))

cat("\n================================================================================\n")
cat("ALL KILL-TEST MODULES COMPLETE. CSVs written to:", out_dir, "\n")
cat("================================================================================\n")
