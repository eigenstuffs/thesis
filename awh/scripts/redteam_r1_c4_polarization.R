#!/usr/bin/env Rscript
# ==============================================================================
# RED-TEAM R1 — TARGET 1: C4a-ii (Asymmetric Caucus Polarization) & C4a-i (Ratchet)
# Tests:
#   1. Southern Realignment Kill Test (Drop South12, Drop Confed11, Drop Union13,
#      South-only vs Non-South-only; sunab & LP-DiD; State+Year & Region^Year)
#   2. Chamber-by-Chamber Decomposition (House vs Senate flips) + Hawaii-bug fix
#      (Polarization_BothChambersOnly vs Polarization)
#   3. Mass Opinion Controls (Caughey-Warshaw) + Contiguous Border-Pair FE
#      (107 pairs, PairID^Year + State FE, vcov = ~State + PairID)
#   4. -4 yr Timing Placebos (Non-South vs South; House vs Senate)
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(fixest)
})
setFixest_notes(FALSE)
options(scipen = 999, width = 170)
set.seed(20261225)

out_dir <- "awh/outputs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

df_raw <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds") %>%
  arrange(State, Year)
borders <- read_csv("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/state_borders.csv",
                    show_col_types = FALSE)

south12  <- c("AL", "AR", "GA", "LA", "MS", "NC", "OK", "SC", "TN", "TX", "VA", "WV")
confed11 <- c("AL", "AR", "FL", "GA", "LA", "MS", "NC", "SC", "TN", "TX", "VA")
south13  <- union(south12, confed11)

# Build chamber flip indicators & first differences
df_all <- df_raw %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    FlipHouseRep  = as.integer(!is.na(HouseMajorityRep)  & !is.na(lag(HouseMajorityRep))  & HouseMajorityRep  == 1L & lag(HouseMajorityRep)  == 0L),
    FlipHouseDem  = as.integer(!is.na(HouseMajorityRep)  & !is.na(lag(HouseMajorityRep))  & HouseMajorityRep  == 0L & lag(HouseMajorityRep)  == 1L),
    FlipSenateRep = as.integer(!is.na(SenateMajorityRep) & !is.na(lag(SenateMajorityRep)) & SenateMajorityRep == 1L & lag(SenateMajorityRep) == 0L),
    FlipSenateDem = as.integer(!is.na(SenateMajorityRep) & !is.na(lag(SenateMajorityRep)) & SenateMajorityRep == 0L & lag(SenateMajorityRep) == 1L),
    HouseMajorityDem  = as.integer(!is.na(HouseMajorityRep)  & HouseMajorityRep  == 0L),
    SenateMajorityDem = as.integer(!is.na(SenateMajorityRep) & SenateMajorityRep == 0L),
    d_climate_irt = climate_irt - lag(climate_irt, 1),
    d_RPS         = RPS_binding - lag(RPS_binding, 1),
    d_Mandate     = Pol_MandateCount - lag(Pol_MandateCount, 1),
    d_PolBoth     = Polarization_BothChambersOnly - lag(Polarization_BothChambersOnly, 1),
    d_Dems        = Dems - lag(Dems, 1),
    d_Reps        = Reps - lag(Reps, 1),
    d_mass_cult   = mass_cult_con_est - lag(mass_cult_con_est, 1),
    d_mass_econ   = mass_econ_con_est - lag(mass_econ_con_est, 1)
  ) %>%
  ungroup()

# Helper: build state transition metadata within any sample
add_meta <- function(dat) {
  drop_cols <- c("ctrl_init", "h_init", "s_init",
                 "first_rep_yr", "first_dem_yr", "clean_first_rep_yr", "clean_first_dem_yr",
                 "first_hrep_yr", "first_hdem_yr", "clean_first_hrep_yr", "clean_first_hdem_yr",
                 "first_srep_yr", "first_sdem_yr", "clean_first_srep_yr", "clean_first_sdem_yr")
  dat <- dat %>% select(-any_of(drop_cols))
  yr_min <- min(dat$Year)
  init <- dat %>% filter(Year == yr_min) %>%
    select(State, ctrl_init = LegControl, h_init = HouseMajorityRep, s_init = SenateMajorityRep)
  first_yr <- function(col, nm) {
    dat %>% filter(.data[[col]] == 1L) %>% group_by(State) %>%
      summarise(!!nm := min(Year), .groups = "drop")
  }
  meta <- dat %>% distinct(State) %>%
    left_join(init, by = "State") %>%
    left_join(first_yr("FlipToUnifiedRep", "first_rep_yr"), by = "State") %>%
    left_join(first_yr("FlipToUnifiedDem", "first_dem_yr"), by = "State") %>%
    left_join(first_yr("FlipHouseRep",     "first_hrep_yr"), by = "State") %>%
    left_join(first_yr("FlipHouseDem",     "first_hdem_yr"), by = "State") %>%
    left_join(first_yr("FlipSenateRep",    "first_srep_yr"), by = "State") %>%
    left_join(first_yr("FlipSenateDem",    "first_sdem_yr"), by = "State") %>%
    mutate(
      clean_first_rep_yr  = ifelse(!is.na(first_rep_yr)  & (is.na(ctrl_init) | ctrl_init != "UnifiedRep"), first_rep_yr, NA_integer_),
      clean_first_dem_yr  = ifelse(!is.na(first_dem_yr)  & (is.na(ctrl_init) | ctrl_init != "UnifiedDem"), first_dem_yr, NA_integer_),
      clean_first_hrep_yr = ifelse(!is.na(first_hrep_yr) & !is.na(h_init) & h_init == 0L, first_hrep_yr, NA_integer_),
      clean_first_hdem_yr = ifelse(!is.na(first_hdem_yr) & !is.na(h_init) & h_init == 1L, first_hdem_yr, NA_integer_),
      clean_first_srep_yr = ifelse(!is.na(first_srep_yr) & !is.na(s_init) & s_init == 0L, first_srep_yr, NA_integer_),
      clean_first_sdem_yr = ifelse(!is.na(first_sdem_yr) & !is.na(s_init) & s_init == 1L, first_sdem_yr, NA_integer_)
    )
  dat %>% left_join(meta, by = "State")
}

# Helper: exact joint pre-trend Wald test on sunab (k in -4,-3,-2)
sunab_pre_wald <- function(fit, pre_ks = c(-4, -3, -2)) {
  s <- summary(fit)
  b <- coef(s)
  V <- tryCatch(vcov(s), error = function(e) NULL)
  if (is.null(V) || is.null(b)) return(list(p = NA_real_, df = 0L))
  nms <- names(b)
  ks  <- suppressWarnings(as.integer(gsub("^.*::(-?[0-9]+)$", "\\1", nms)))
  idx <- which(ks %in% pre_ks)
  if (length(idx) == 0L) return(list(p = NA_real_, df = 0L))
  b_pre <- as.numeric(b[idx])
  V_pre <- as.matrix(V[idx, idx, drop = FALSE])
  if (any(is.na(b_pre)) || any(is.na(V_pre))) return(list(p = NA_real_, df = length(idx)))
  chi2 <- tryCatch(as.numeric(t(b_pre) %*% solve(V_pre) %*% b_pre),
                   error = function(e) tryCatch(as.numeric(t(b_pre) %*% qr.solve(V_pre, tol = 1e-12) %*% b_pre),
                                                error = function(e2) NA_real_))
  if (is.na(chi2) || chi2 < 0) return(list(p = NA_real_, df = length(idx)))
  df1 <- length(idx)
  df2 <- tryCatch(as.numeric(degrees_freedom(s, type = "t")), error = function(e) Inf)
  p_val <- if (is.finite(df2) && df2 > df1) pf(chi2 / df1, df1, df2, lower.tail = FALSE) else pchisq(chi2, df1, lower.tail = FALSE)
  list(p = p_val, df = df1)
}

run_sunab <- function(dat, y, cohort_col, sample_lbl, spec_lbl,
                      fe_str = "State + Year", ctrl_str = "", vcov_spec = ~State) {
  d <- dat %>%
    mutate(y_val = .data[[y]],
           cohort = ifelse(is.na(.data[[cohort_col]]), 10000L, as.integer(.data[[cohort_col]]))) %>%
    filter(!is.na(y_val))
  if (nzchar(ctrl_str)) {
    ctrl_vars <- trimws(strsplit(ctrl_str, "\\+")[[1]])
    for (cv in ctrl_vars) d <- d %>% filter(!is.na(.data[[cv]]))
  }
  n_tr   <- n_distinct(d$State[d$cohort < 10000L])
  n_ctrl <- n_distinct(d$State[d$cohort == 10000L])
  if (nrow(d) < 30L || n_tr < 2L || n_ctrl < 1L) return(NULL)
  rhs <- paste0("sunab(cohort, Year, ref.p = -1)", if (nzchar(ctrl_str)) paste0(" + ", ctrl_str) else "")
  fit <- tryCatch(feols(as.formula(paste0("y_val ~ ", rhs, " | ", fe_str)), data = d, vcov = vcov_spec),
                  error = function(e) NULL)
  if (is.null(fit)) return(NULL)
  ct <- as.data.frame(coeftable(fit))
  ct$term <- rownames(ct)
  ct$k <- suppressWarnings(as.integer(gsub("^Year::(-?[0-9]+)$", "\\1", ct$term)))
  pw <- sunab_pre_wald(fit, c(-4, -3, -2))
  att_fit <- tryCatch(summary(fit, agg = "att"), error = function(e) NULL)
  att_est <- att_se <- att_p <- NA_real_
  if (!is.null(att_fit)) {
    ac <- coeftable(att_fit)
    att_idx <- grep("^ATT$", rownames(ac))
    if (length(att_idx) >= 1) {
      att_est <- ac[att_idx[1], 1]; att_se <- ac[att_idx[1], 2]; att_p <- ac[att_idx[1], 4]
    }
  }
  get_k <- function(kk, col = "Estimate") {
    r <- ct %>% filter(!is.na(k), k == kk)
    if (nrow(r) == 1) r[[col]] else NA_real_
  }
  tibble(
    sample = sample_lbl, spec = spec_lbl, estimator = "sunab", fe = fe_str, controls = ctrl_str,
    outcome = y, n_obs = nobs(fit), n_tr_states = n_tr, n_ctrl_states = n_ctrl,
    pre_wald_p = pw$p,
    k_m4 = get_k(-4), k_m3 = get_k(-3), k_m2 = get_k(-2),
    k_0 = get_k(0), k_1 = get_k(1), k_2 = get_k(2), k_3 = get_k(3), k_4 = get_k(4), k_5 = get_k(5),
    k_0_p = get_k(0, "Pr(>|t|)"), k_5_se = get_k(5, "Std. Error"), k_5_p = get_k(5, "Pr(>|t|)"),
    att = att_est, att_se = att_se, att_p = att_p
  )
}

run_lpdid <- function(dat, y, flip_col, state_col, sample_lbl, spec_lbl,
                      fe_str = "Year", ctrl_mode = "none", vcov_spec = ~State) {
  # Note: if dat is border-pair panel, group by PairID+State for lags/leads
  grp_vars <- if ("PairID" %in% names(dat)) c("PairID", "State") else c("State")
  horizons <- c(-4, -3, -2, 0, 1, 2, 3, 4, 5)
  res <- map_dfr(horizons, function(h) {
    d <- dat %>%
      group_by(across(all_of(grp_vars))) %>%
      arrange(Year, .by_group = TRUE) %>%
      mutate(
        y_base = lag(.data[[y]], 1),
        y_h    = if (h >= 0) lead(.data[[y]], h) else lag(.data[[y]], -h),
        dy     = y_h - y_base,
        dm_cult = if (h >= 0) lead(mass_cult_con_est, h) - lag(mass_cult_con_est, 1) else lag(mass_cult_con_est, -h) - lag(mass_cult_con_est, 1),
        dm_econ = if (h >= 0) lead(mass_econ_con_est, h) - lag(mass_econ_con_est, 1) else lag(mass_econ_con_est, -h) - lag(mass_econ_con_est, 1),
        D_it   = .data[[flip_col]],
        prev_in = lag(.data[[state_col]], 1)
      ) %>%
      mutate(
        any_flip_fwd = if (h >= 0) {
          v <- rep(0L, n()); fl <- replace_na(.data[[flip_col]], 0L)
          for (s in 0:h) v <- v + replace_na(lead(fl, s), 0L)
          v > 0L
        } else {
          v <- rep(0L, n()); fl <- replace_na(.data[[flip_col]], 0L)
          for (s in 0:(-h)) v <- v + replace_na(lag(fl, s), 0L)
          v > 0L
        }
      ) %>%
      ungroup()
    d_clean <- d %>%
      filter(!is.na(dy), !is.na(D_it),
             D_it == 1L | (D_it == 0L & !is.na(prev_in) & prev_in == 0L & !any_flip_fwd))
    if (ctrl_mode == "mass_diff") {
      d_clean <- d_clean %>% filter(!is.na(dm_cult), !is.na(dm_econ))
    } else if (ctrl_mode == "mass_sample_only") {
      d_clean <- d_clean %>% filter(!is.na(dm_cult), !is.na(dm_econ))
    }
    n_tr <- n_distinct(d_clean$State[d_clean$D_it == 1L])
    n_ev <- sum(d_clean$D_it == 1L)
    if (nrow(d_clean) < 25L || n_tr < 2L) return(NULL)
    rhs <- if (ctrl_mode == "mass_diff") "D_it + dm_cult + dm_econ" else "D_it"
    fit <- tryCatch(feols(as.formula(paste0("dy ~ ", rhs, " | ", fe_str)), data = d_clean, vcov = vcov_spec),
                    error = function(e) NULL)
    if (is.null(fit) || !("D_it" %in% rownames(coeftable(fit)))) return(NULL)
    ct <- coeftable(fit)
    tibble(k = h, est = ct["D_it", 1], se = ct["D_it", 2], pval = ct["D_it", 4],
           n_obs = nobs(fit), n_tr_st = n_tr, n_ev = n_ev)
  })
  if (nrow(res) == 0L) return(NULL)
  get_k <- function(kk, col = "est") { r <- res %>% filter(k == kk); if (nrow(r) == 1) r[[col]] else NA_real_ }

  # Pooled post (h=0..5 average dy)
  d_pool <- dat %>%
    group_by(across(all_of(grp_vars))) %>%
    arrange(Year, .by_group = TRUE) %>%
    mutate(
      y_base = lag(.data[[y]], 1),
      y_post_avg = (lead(.data[[y]], 0) + lead(.data[[y]], 1) + lead(.data[[y]], 2) +
                    lead(.data[[y]], 3) + lead(.data[[y]], 4) + lead(.data[[y]], 5)) / 6,
      dy_pool = y_post_avg - y_base,
      mc_post = (lead(mass_cult_con_est, 0) + lead(mass_cult_con_est, 1) + lead(mass_cult_con_est, 2) +
                 lead(mass_cult_con_est, 3) + lead(mass_cult_con_est, 4) + lead(mass_cult_con_est, 5)) / 6,
      me_post = (lead(mass_econ_con_est, 0) + lead(mass_econ_con_est, 1) + lead(mass_econ_con_est, 2) +
                 lead(mass_econ_con_est, 3) + lead(mass_econ_con_est, 4) + lead(mass_econ_con_est, 5)) / 6,
      dm_cult = mc_post - lag(mass_cult_con_est, 1),
      dm_econ = me_post - lag(mass_econ_con_est, 1),
      D_it = .data[[flip_col]],
      prev_in = lag(.data[[state_col]], 1),
      fl = replace_na(.data[[flip_col]], 0L),
      any_flip5 = (fl + replace_na(lead(fl,1),0L) + replace_na(lead(fl,2),0L) +
                   replace_na(lead(fl,3),0L) + replace_na(lead(fl,4),0L) + replace_na(lead(fl,5),0L)) > 0L
    ) %>%
    ungroup() %>%
    filter(!is.na(dy_pool), !is.na(D_it),
           D_it == 1L | (D_it == 0L & !is.na(prev_in) & prev_in == 0L & !any_flip5))
  if (ctrl_mode %in% c("mass_diff", "mass_sample_only")) {
    d_pool <- d_pool %>% filter(!is.na(dm_cult), !is.na(dm_econ))
  }
  att_est <- att_se <- att_p <- NA_real_
  if (nrow(d_pool) >= 25L && n_distinct(d_pool$State[d_pool$D_it == 1L]) >= 2L) {
    rhs <- if (ctrl_mode == "mass_diff") "D_it + dm_cult + dm_econ" else "D_it"
    fp <- tryCatch(feols(as.formula(paste0("dy_pool ~ ", rhs, " | ", fe_str)), data = d_pool, vcov = vcov_spec),
                   error = function(e) NULL)
    if (!is.null(fp) && "D_it" %in% rownames(coeftable(fp))) {
      cp <- coeftable(fp)["D_it", ]
      att_est <- cp[1]; att_se <- cp[2]; att_p <- cp[4]
    }
  }
  pre_ps <- res$pval[res$k %in% c(-4, -3, -2)]
  pre_ps <- pre_ps[!is.na(pre_ps)]
  tibble(
    sample = sample_lbl, spec = spec_lbl, estimator = "lpdid_clean", fe = fe_str, controls = ctrl_mode,
    outcome = y, n_obs = max(res$n_obs, na.rm = TRUE),
    n_tr_states = max(res$n_tr_st, na.rm = TRUE), n_ctrl_states = NA_integer_,
    pre_wald_p = if (length(pre_ps) > 0) min(pre_ps) else NA_real_,
    k_m4 = get_k(-4), k_m3 = get_k(-3), k_m2 = get_k(-2),
    k_0 = get_k(0), k_1 = get_k(1), k_2 = get_k(2), k_3 = get_k(3), k_4 = get_k(4), k_5 = get_k(5),
    k_0_p = get_k(0, "pval"), k_5_se = get_k(5, "se"), k_5_p = get_k(5, "pval"),
    att = att_est, att_se = att_se, att_p = att_p
  )
}

# ==============================================================================
# PART 1: THE SOUTHERN REALIGNMENT KILL TEST (CRITICAL!)
# ==============================================================================
cat("==============================================================================\n")
cat("PART 1: SOUTHERN REALIGNMENT KILL TEST (NON-SOUTH vs SOUTH, FULL 1998-2020)\n")
cat("==============================================================================\n")

d49 <- add_meta(df_all %>% filter(State != "NE"))
subsamples <- list(
  list(lbl = "Full_49",      dat = d49),
  list(lbl = "NonSouth12",   dat = add_meta(d49 %>% filter(!(State %in% south12)))),
  list(lbl = "South12",      dat = add_meta(d49 %>% filter(State %in% south12))),
  list(lbl = "NonConfed11",  dat = add_meta(d49 %>% filter(!(State %in% confed11)))),
  list(lbl = "Confed11",     dat = add_meta(d49 %>% filter(State %in% confed11))),
  list(lbl = "NonSouth13",   dat = add_meta(d49 %>% filter(!(State %in% south13))))
)

outcomes_p1 <- c("Polarization", "Polarization_BothChambersOnly", "Dems", "Reps",
                 "climate_irt", "RPS_binding", "Pol_MandateCount")

p1_rows <- list()
for (ss in subsamples) {
  dat_s <- ss$dat
  d_rep_clean <- dat_s %>% filter(is.na(ctrl_init) | ctrl_init != "UnifiedRep")
  d_dem_clean <- dat_s %>% filter(is.na(ctrl_init) | ctrl_init != "UnifiedDem")
  fe_sunab <- if (ss$lbl %in% c("South12", "Confed11")) c("State + Year") else c("State + Year", "State + CensusRegion^Year")
  fe_lp    <- if (ss$lbl %in% c("South12", "Confed11")) c("Year") else c("Year", "CensusRegion^Year")
  for (y in outcomes_p1) {
    for (fs in fe_sunab) {
      p1_rows[[length(p1_rows)+1]] <- run_sunab(d_rep_clean, y, "clean_first_rep_yr", ss$lbl, "RepFlip_Clean", fe_str = fs)
      p1_rows[[length(p1_rows)+1]] <- run_sunab(dat_s,       y, "first_rep_yr",       ss$lbl, "RepFlip_All",   fe_str = fs)
      p1_rows[[length(p1_rows)+1]] <- run_sunab(dat_s,       y, "first_dem_yr",       ss$lbl, "DemFlip_All",   fe_str = fs)
      p1_rows[[length(p1_rows)+1]] <- run_sunab(d_dem_clean, y, "clean_first_dem_yr", ss$lbl, "DemFlip_Clean", fe_str = fs)
    }
    for (fl in fe_lp) {
      p1_rows[[length(p1_rows)+1]] <- run_lpdid(dat_s, y, "FlipToUnifiedRep", "UnifiedRep", ss$lbl, "RepFlip_LP", fe_str = fl)
      p1_rows[[length(p1_rows)+1]] <- run_lpdid(dat_s, y, "FlipToUnifiedDem", "UnifiedDem", ss$lbl, "DemFlip_LP", fe_str = fl)
    }
  }
}
df_p1 <- bind_rows(p1_rows)
write_csv(df_p1, file.path(out_dir, "redteam_r1_c4_1_south_killtest.csv"))

cat("\n--- 1A. RepFlip_Clean (sunab, State+Year): Full vs NonSouth12 vs South12 vs NonConfed11 vs Confed11 ---\n")
print(as.data.frame(df_p1 %>%
  filter(spec == "RepFlip_Clean", fe == "State + Year",
         outcome %in% c("Polarization_BothChambersOnly", "Polarization", "Dems", "Reps", "climate_irt", "RPS_binding")) %>%
  select(outcome, sample, n_tr_states, n_ctrl_states, pre_wald_p, k_0, k_5, k_5_p, att, att_se, att_p) %>%
  arrange(outcome, sample) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

cat("\n--- 1B. RepFlip_All (sunab) & RepFlip_LP (LP-DiD, ALL events incl. Non-South swing states!): ---\n")
print(as.data.frame(df_p1 %>%
  filter(spec %in% c("RepFlip_All", "RepFlip_LP"), fe %in% c("State + Year", "Year"),
         outcome %in% c("Polarization_BothChambersOnly", "Dems", "Reps", "climate_irt", "RPS_binding")) %>%
  select(spec, outcome, sample, n_tr_states, pre_wald_p, k_0, k_5, k_5_p, att, att_se, att_p) %>%
  arrange(spec, outcome, sample) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

cat("\n--- 1C. DemFlip_LP (LP-DiD) & DemFlip_All (sunab) — Policy Ratchet in Non-South vs South: ---\n")
print(as.data.frame(df_p1 %>%
  filter(spec %in% c("DemFlip_LP", "DemFlip_All"), fe %in% c("State + Year", "Year"),
         outcome %in% c("Polarization_BothChambersOnly", "Dems", "Reps", "climate_irt", "RPS_binding")) %>%
  select(spec, outcome, sample, n_tr_states, pre_wald_p, k_0, k_5, k_5_p, att, att_se, att_p) %>%
  arrange(spec, outcome, sample) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# Raw state-by-state anatomy of EVERY FlipToUnifiedRep event (Dems & Reps & Pol change from k=-1 to k=0..4 avg!)
anat_rep <- d49 %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    d_Dems_0 = Dems - lag(Dems, 1),
    d_Reps_0 = Reps - lag(Reps, 1),
    d_Pol_0  = Polarization_BothChambersOnly - lag(Polarization_BothChambersOnly, 1),
    d_Dems_03 = (lead(Dems, 0) + lead(Dems, 1) + lead(Dems, 2) + lead(Dems, 3))/4 - lag(Dems, 1),
    d_Reps_03 = (lead(Reps, 0) + lead(Reps, 1) + lead(Reps, 2) + lead(Reps, 3))/4 - lag(Reps, 1),
    d_Pol_03  = (lead(Polarization_BothChambersOnly, 0) + lead(Polarization_BothChambersOnly, 1) +
                 lead(Polarization_BothChambersOnly, 2) + lead(Polarization_BothChambersOnly, 3))/4 - lag(Polarization_BothChambersOnly, 1)
  ) %>%
  ungroup() %>%
  filter(FlipToUnifiedRep == 1L) %>%
  mutate(Region = ifelse(State %in% south12, "South12", "NonSouth12"),
         Clean = is.na(ctrl_init) | ctrl_init != "UnifiedRep") %>%
  select(Region, State, Year, Clean, ctrl_init, Dems_lag1 = Dems_lag1, d_Dems_0, d_Reps_0, d_Pol_0, d_Dems_03, d_Reps_03, d_Pol_03) %>%
  arrange(Region, Year, State)
write_csv(anat_rep, file.path(out_dir, "redteam_r1_c4_1b_repflip_state_anatomy.csv"))

cat("\n--- 1D. RAW STATE-BY-STATE ANATOMY OF RepFlip EVENTS (South12 vs NonSouth12) ---\n")
print(as.data.frame(anat_rep %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)
cat("\nSummary means by Region (All events vs Clean events):\n")
print(as.data.frame(anat_rep %>%
  group_by(Region, Clean) %>%
  summarise(n = n(), mean_Dems_pre = mean(Dems_lag1, na.rm=TRUE),
            mean_dDems_0 = mean(d_Dems_0, na.rm=TRUE), mean_dReps_0 = mean(d_Reps_0, na.rm=TRUE),
            mean_dDems_03 = mean(d_Dems_03, na.rm=TRUE), mean_dReps_03 = mean(d_Reps_03, na.rm=TRUE),
            mean_dPol_03 = mean(d_Pol_03, na.rm=TRUE), .groups = "drop") %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# ==============================================================================
# PART 2: CHAMBER-BY-CHAMBER DECOMPOSITION & HAWAII-BUG FIX
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 2: CHAMBER-BY-CHAMBER DECOMPOSITION (HOUSE vs SENATE) & HAWAII FIX\n")
cat("==============================================================================\n")

p2_rows <- list()
for (ss in list(list(lbl = "Full_49", dat = d49),
                list(lbl = "NonSouth12", dat = add_meta(d49 %>% filter(!(State %in% south12)))),
                list(lbl = "South12", dat = add_meta(d49 %>% filter(State %in% south12))))) {
  dat_s <- ss$dat
  d_hrep_clean <- dat_s %>% filter(!is.na(h_init) & h_init == 0L)
  d_srep_clean <- dat_s %>% filter(!is.na(s_init) & s_init == 0L)
  # House takeovers -> h_diffs, hou_dem, hou_rep, Polarization_BothChambersOnly
  for (y in c("h_diffs", "hou_dem", "hou_rep", "Polarization_BothChambersOnly", "climate_irt", "RPS_binding")) {
    p2_rows[[length(p2_rows)+1]] <- run_sunab(d_hrep_clean, y, "clean_first_hrep_yr", ss$lbl, "HouseRepFlip_Clean")
    p2_rows[[length(p2_rows)+1]] <- run_sunab(dat_s,        y, "first_hrep_yr",       ss$lbl, "HouseRepFlip_All")
    p2_rows[[length(p2_rows)+1]] <- run_lpdid(dat_s, y, "FlipHouseRep", "HouseMajorityRep", ss$lbl, "HouseRepFlip_LP")
    p2_rows[[length(p2_rows)+1]] <- run_lpdid(dat_s, y, "FlipHouseDem", "HouseMajorityDem", ss$lbl, "HouseDemFlip_LP")
  }
  # Senate takeovers -> s_diffs, sen_dem, sen_rep, Polarization_BothChambersOnly
  for (y in c("s_diffs", "sen_dem", "sen_rep", "Polarization_BothChambersOnly", "climate_irt", "RPS_binding")) {
    p2_rows[[length(p2_rows)+1]] <- run_sunab(d_srep_clean, y, "clean_first_srep_yr", ss$lbl, "SenateRepFlip_Clean")
    p2_rows[[length(p2_rows)+1]] <- run_sunab(dat_s,        y, "first_srep_yr",       ss$lbl, "SenateRepFlip_All")
    p2_rows[[length(p2_rows)+1]] <- run_lpdid(dat_s, y, "FlipSenateRep", "SenateMajorityRep", ss$lbl, "SenateRepFlip_LP")
    p2_rows[[length(p2_rows)+1]] <- run_lpdid(dat_s, y, "FlipSenateDem", "SenateMajorityDem", ss$lbl, "SenateDemFlip_LP")
  }
}
df_p2 <- bind_rows(p2_rows)
write_csv(df_p2, file.path(out_dir, "redteam_r1_c4_2_chamber_decomp.csv"))

print(as.data.frame(df_p2 %>%
  filter(spec %in% c("HouseRepFlip_Clean", "HouseRepFlip_LP", "SenateRepFlip_Clean", "SenateRepFlip_LP"),
         outcome %in% c("h_diffs", "hou_dem", "hou_rep", "s_diffs", "sen_dem", "sen_rep", "Polarization_BothChambersOnly")) %>%
  select(sample, spec, outcome, n_tr_states, pre_wald_p, k_0, k_0_p, k_5, k_5_p, att, att_se, att_p) %>%
  arrange(spec, outcome, sample) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# ==============================================================================
# PART 3: MASS OPINION CONTROLS + CONTIGUOUS BORDER-PAIR FE (107 PAIRS)
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 3A: MASS OPINION CONTROLS (CAUGHEY-WARSHAW, MATCHED 1999-2020 SAMPLE)\n")
cat("==============================================================================\n")

p3a_rows <- list()
for (ss in list(list(lbl = "Full_49_99_20", dat = d49 %>% filter(!is.na(mass_cult_con_est), !is.na(mass_econ_con_est))),
                list(lbl = "NonSouth12_99_20", dat = add_meta(d49 %>% filter(!(State %in% south12))) %>% filter(!is.na(mass_cult_con_est), !is.na(mass_econ_con_est))))) {
  dat_s <- ss$dat
  d_rep_clean <- dat_s %>% filter(is.na(ctrl_init) | ctrl_init != "UnifiedRep")
  for (y in c("Polarization_BothChambersOnly", "Dems", "Reps", "climate_irt", "RPS_binding")) {
    # Matched sample WITHOUT controls vs WITH contemporaneous mass opinion vs WITH lagged mass opinion
    p3a_rows[[length(p3a_rows)+1]] <- run_sunab(d_rep_clean, y, "clean_first_rep_yr", ss$lbl, "RepFlip_Clean_NoMassCtrl", ctrl_str = "")
    p3a_rows[[length(p3a_rows)+1]] <- run_sunab(d_rep_clean, y, "clean_first_rep_yr", ss$lbl, "RepFlip_Clean_PlusMassCtrl", ctrl_str = "mass_cult_con_est + mass_econ_con_est")
    p3a_rows[[length(p3a_rows)+1]] <- run_sunab(dat_s, y, "first_dem_yr", ss$lbl, "DemFlip_All_NoMassCtrl", ctrl_str = "")
    p3a_rows[[length(p3a_rows)+1]] <- run_sunab(dat_s, y, "first_dem_yr", ss$lbl, "DemFlip_All_PlusMassCtrl", ctrl_str = "mass_cult_con_est + mass_econ_con_est")
    # LP-DiD on matched sample without vs with mass diff controls
    p3a_rows[[length(p3a_rows)+1]] <- run_lpdid(dat_s, y, "FlipToUnifiedRep", "UnifiedRep", ss$lbl, "RepFlip_LP_NoMassCtrl", ctrl_mode = "mass_sample_only")
    p3a_rows[[length(p3a_rows)+1]] <- run_lpdid(dat_s, y, "FlipToUnifiedRep", "UnifiedRep", ss$lbl, "RepFlip_LP_PlusMassDiff", ctrl_mode = "mass_diff")
    p3a_rows[[length(p3a_rows)+1]] <- run_lpdid(dat_s, y, "FlipToUnifiedDem", "UnifiedDem", ss$lbl, "DemFlip_LP_NoMassCtrl", ctrl_mode = "mass_sample_only")
    p3a_rows[[length(p3a_rows)+1]] <- run_lpdid(dat_s, y, "FlipToUnifiedDem", "UnifiedDem", ss$lbl, "DemFlip_LP_PlusMassDiff", ctrl_mode = "mass_diff")
  }
}
df_p3a <- bind_rows(p3a_rows)
write_csv(df_p3a, file.path(out_dir, "redteam_r1_c4_3a_mass_opinion_controls.csv"))

print(as.data.frame(df_p3a %>%
  select(sample, spec, outcome, n_obs, pre_wald_p, k_0, k_5, k_5_p, att, att_se, att_p) %>%
  arrange(sample, outcome, spec) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

cat("\n==============================================================================\n")
cat("PART 3B: CONTIGUOUS BORDER-PAIR FE (107 PAIRS, PairID^Year + State, State+PairID CL)\n")
cat("==============================================================================\n")

# Build stacked border-pair panel (drop NE pairs for partisan control)
pair_long <- bind_rows(
  borders %>% transmute(PairID, State = State1, Neighbor = State2),
  borders %>% transmute(PairID, State = State2, Neighbor = State1)
) %>%
  filter(State != "NE", Neighbor != "NE") %>%
  left_join(d49, by = "State")

pair_nonsouth <- pair_long %>% filter(!(State %in% south12), !(Neighbor %in% south12))
cat(sprintf("Border-pair panel: %d pairs (excl NE pairs), %d rows | NonSouth12 pairs: %d pairs, %d rows\n",
            n_distinct(pair_long$PairID), nrow(pair_long),
            n_distinct(pair_nonsouth$PairID), nrow(pair_nonsouth)))

# 3B-i: Panel levels & changes regressions on UnifiedDem & UnifiedRep (Split omitted) with PairID^Year + State FE
bp_static_rows <- list()
extract_bp <- function(fit, sample_lbl, dv_lbl, spec_lbl) {
  ct <- coeftable(fit)
  # Also compute Wald contrast UnifiedDem - UnifiedRep if both present
  w_diff <- w_p <- NA_real_
  if (all(c("UnifiedDem", "UnifiedRep") %in% rownames(ct))) {
    b <- coef(fit); V <- vcov(fit)
    d_est <- unname(b["UnifiedDem"] - b["UnifiedRep"])
    d_se  <- sqrt(max(0, V["UnifiedDem","UnifiedDem"] + V["UnifiedRep","UnifiedRep"] - 2*V["UnifiedDem","UnifiedRep"]))
    df_t  <- tryCatch(degrees_freedom(fit, "t"), error = function(e) 45)
    w_diff <- d_est
    w_p    <- 2 * pt(-abs(d_est / d_se), df = df_t)
  }
  map_dfr(rownames(ct), function(rn) {
    tibble(sample = sample_lbl, spec = spec_lbl, dv = dv_lbl, term = rn,
           est = ct[rn,1], se = ct[rn,2], t = ct[rn,3], p = ct[rn,4],
           dem_minus_rep = w_diff, dem_minus_rep_p = w_p,
           n_obs = nobs(fit), n_pairs = n_distinct(fit$fixef_id$`PairID^Year`))
  })
}

bp_dvs <- c("climate_irt", "RPS_binding", "Pol_MandateCount",
            "d_climate_irt", "d_RPS", "d_Mandate",
            "Polarization_BothChambersOnly", "Polarization", "Dems", "Reps",
            "h_diffs", "hou_dem", "hou_rep", "s_diffs", "sen_dem", "sen_rep")

for (sp in list(list("AllPairs_NoNE", pair_long), list("NonSouth12_Pairs", pair_nonsouth))) {
  for (dv in bp_dvs) {
    # Levels / Changes on UnifiedDem + UnifiedRep (baseline = SplitLegislature)
    f1 <- tryCatch(feols(as.formula(paste0(dv, " ~ UnifiedDem + UnifiedRep | State + PairID^Year")),
                         data = sp[[2]], vcov = ~State + PairID), error = function(e) NULL)
    if (!is.null(f1)) bp_static_rows[[length(bp_static_rows)+1]] <- extract_bp(f1, sp[[1]], dv, "PairYr_NoMass")
    f2 <- tryCatch(feols(as.formula(paste0(dv, " ~ UnifiedDem + UnifiedRep + mass_cult_con_est + mass_econ_con_est | State + PairID^Year")),
                         data = sp[[2]], vcov = ~State + PairID), error = function(e) NULL)
    if (!is.null(f2)) bp_static_rows[[length(bp_static_rows)+1]] <- extract_bp(f2, sp[[1]], dv, "PairYr_PlusMass")
  }
}
df_bp_static <- bind_rows(bp_static_rows)
write_csv(df_bp_static, file.path(out_dir, "redteam_r1_c4_3b_borderpair_static.csv"))

cat("\n--- 3B-i. Border-Pair FE (PairID^Year + State, State+PairID CL): UnifiedDem & UnifiedRep vs Split ---\n")
print(as.data.frame(df_bp_static %>%
  filter(term %in% c("UnifiedDem", "UnifiedRep"),
         dv %in% c("climate_irt", "RPS_binding", "Pol_MandateCount", "d_climate_irt", "d_RPS",
                   "Polarization_BothChambersOnly", "Dems", "Reps", "hou_dem", "sen_dem")) %>%
  select(sample, spec, dv, term, est, se, p, dem_minus_rep, dem_minus_rep_p) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# 3B-ii: Border-Pair Event Studies (sunab & LP-DiD with PairID^Year FE, clustered by State + PairID!)
bp_es_rows <- list()
for (sp in list(list("AllPairs_NoNE", pair_long), list("NonSouth12_Pairs", pair_nonsouth))) {
  dat_bp <- sp[[2]]
  dat_bp_rep_clean <- dat_bp %>% filter(is.na(ctrl_init) | ctrl_init != "UnifiedRep")
  for (y in c("Polarization_BothChambersOnly", "Dems", "Reps", "climate_irt", "RPS_binding", "Pol_MandateCount")) {
    bp_es_rows[[length(bp_es_rows)+1]] <- run_sunab(dat_bp_rep_clean, y, "clean_first_rep_yr", sp[[1]],
                                                    "BP_RepFlip_Clean", fe_str = "State + PairID^Year", vcov_spec = ~State + PairID)
    bp_es_rows[[length(bp_es_rows)+1]] <- run_sunab(dat_bp, y, "first_dem_yr", sp[[1]],
                                                    "BP_DemFlip_All",   fe_str = "State + PairID^Year", vcov_spec = ~State + PairID)
    bp_es_rows[[length(bp_es_rows)+1]] <- run_lpdid(dat_bp, y, "FlipToUnifiedRep", "UnifiedRep", sp[[1]],
                                                    "BP_RepFlip_LP",    fe_str = "PairID^Year", vcov_spec = ~State + PairID)
    bp_es_rows[[length(bp_es_rows)+1]] <- run_lpdid(dat_bp, y, "FlipToUnifiedDem", "UnifiedDem", sp[[1]],
                                                    "BP_DemFlip_LP",    fe_str = "PairID^Year", vcov_spec = ~State + PairID)
  }
}
df_bp_es <- bind_rows(bp_es_rows)
write_csv(df_bp_es, file.path(out_dir, "redteam_r1_c4_3c_borderpair_eventstudy.csv"))

cat("\n--- 3B-ii. Border-Pair Event Studies (PairID^Year FE, vcov = ~State + PairID) ---\n")
print(as.data.frame(df_bp_es %>%
  select(sample, spec, outcome, n_tr_states, pre_wald_p, k_0, k_5, k_5_p, att, att_se, att_p) %>%
  arrange(sample, spec, outcome) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# ==============================================================================
# PART 4: -4 YEAR TIMING PLACEBOS (NON-SOUTH vs SOUTH; HOUSE vs SENATE)
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 4: -4 YEAR TIMING PLACEBOS (NON-SOUTH vs SOUTH & HOUSE vs SENATE)\n")
cat("==============================================================================\n")

plac_rows <- list()
for (ss in list(list(lbl = "Full_49", dat = d49),
                list(lbl = "NonSouth12", dat = add_meta(d49 %>% filter(!(State %in% south12)))),
                list(lbl = "South12", dat = add_meta(d49 %>% filter(State %in% south12))))) {
  dat_s <- ss$dat
  # Unified Rep clean placebo (-4 yrs, strictly pre-actual-flip)
  d_rep_p <- dat_s %>%
    filter(is.na(ctrl_init) | ctrl_init != "UnifiedRep") %>%
    filter(is.na(clean_first_rep_yr) | Year < clean_first_rep_yr) %>%
    mutate(plac_yr = ifelse(!is.na(clean_first_rep_yr) & (clean_first_rep_yr - 4L) >= 2001L,
                            clean_first_rep_yr - 4L, NA_integer_))
  for (y in c("Polarization_BothChambersOnly", "Polarization", "Dems", "Reps", "climate_irt", "RPS_binding")) {
    plac_rows[[length(plac_rows)+1]] <- run_sunab(d_rep_p, y, "plac_yr", ss$lbl, "Placebo_m4yr_RepClean")
  }
  # House Rep clean placebo (-4 yrs)
  d_hrep_p <- dat_s %>%
    filter(!is.na(h_init) & h_init == 0L) %>%
    filter(is.na(clean_first_hrep_yr) | Year < clean_first_hrep_yr) %>%
    mutate(plac_yr = ifelse(!is.na(clean_first_hrep_yr) & (clean_first_hrep_yr - 4L) >= 2001L,
                            clean_first_hrep_yr - 4L, NA_integer_))
  for (y in c("h_diffs", "hou_dem", "hou_rep")) {
    plac_rows[[length(plac_rows)+1]] <- run_sunab(d_hrep_p, y, "plac_yr", ss$lbl, "Placebo_m4yr_HouseRepClean")
  }
  # Senate Rep clean placebo (-4 yrs)
  d_srep_p <- dat_s %>%
    filter(!is.na(s_init) & s_init == 0L) %>%
    filter(is.na(clean_first_srep_yr) | Year < clean_first_srep_yr) %>%
    mutate(plac_yr = ifelse(!is.na(clean_first_srep_yr) & (clean_first_srep_yr - 4L) >= 2001L,
                            clean_first_srep_yr - 4L, NA_integer_))
  for (y in c("s_diffs", "sen_dem", "sen_rep")) {
    plac_rows[[length(plac_rows)+1]] <- run_sunab(d_srep_p, y, "plac_yr", ss$lbl, "Placebo_m4yr_SenateRepClean")
  }
}
df_plac <- bind_rows(plac_rows)
write_csv(df_plac, file.path(out_dir, "redteam_r1_c4_4_placebo_m4yr.csv"))

print(as.data.frame(df_plac %>%
  select(sample, spec, outcome, n_tr_states, pre_wald_p, k_0, k_2, k_3, att, att_se, att_p) %>%
  arrange(spec, outcome, sample) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

cat("\n=== RED-TEAM R1 TARGET 1 (C4a-i & C4a-ii) COMPLETE ===\n")
