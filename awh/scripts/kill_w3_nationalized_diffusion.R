#!/usr/bin/env Rscript
# ==============================================================================
# HOSTILE REVIEWER 2 — KILL-TEST BRANCH W3
# "The Nationalization of Subnational Climate Policy: Ideological Peer Diffusion
#  Replaces Contiguous Geographic Contagion Across 22 Policies, 1970-2020"
#
# Unlocks:
#   - Discovery Exact (38 border discovery states, 1970-2016, discovery-only net)
#   - Discovery FullNet (38/40 discovery states, 1970-2016, 50-state network)
#   - Holdout A (9/10 unseen states: AZ, DE, HI, MS, NH, NY, OH, OR, SC, WI; 1970-2020 & 1970-2016)
#   - Holdout B (48/50 states, 2017-2020)
#   - Full Sample (48/50 states, 1970-2020, all 22 policies, all 107 border pairs)
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999, width = 180)
setFixest_notes(FALSE)
setFixest_nthreads(4)

t0 <- proc.time()[3]
cat("==============================================================================\n")
cat("HOSTILE REVIEWER 2 — KILL-TEST W3: NATIONALIZED CLIMATE POLICY DIFFUSION\n")
cat("==============================================================================\n")

# Paths ------------------------------------------------------------------------
data_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
cache_dir <- file.path(data_root, "awh/data_cache")
out_dir   <- "awh/outputs"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

holdout   <- read.csv("awh/logs/holdout_split.csv", stringsAsFactors = FALSE)
all50     <- sort(holdout$State)
disc40    <- sort(holdout$State[!holdout$holdout_state])
hold10    <- sort(holdout$State[holdout$holdout_state])
state_reg <- holdout %>% select(State, CensusRegion, holdout_state)
stopifnot(length(all50) == 50, length(disc40) == 40, length(hold10) == 10)

pol22 <- c(
  "climate_action_plan_21", "community_solar", "environment_ca_car_emissions_standards_21",
  "environment_ghg_cap_21", "environment_publicbenefit_funds_21", "fgd_21",
  "ghg_standards_21", "netmeter_yearadopted_21", "pace_21", "public_building_standards",
  "w_complete_streets_21", "w_ee_21", "w_environment_solar_taxcredit_21",
  "w_environment_state_nepas_21", "w_gg_rr_21", "w_ghg_targets_21", "w_mgpo_21",
  "w4_electric_decoupling_21", "w4_environment_state_rps_21", "w4_gas_decoupling_21",
  "x_eers", "x_rps_targets_bindingonly"
)

# Load raw datasets ------------------------------------------------------------
borders_all <- read_csv(file.path(cache_dir, "state_borders.csv"), show_col_types = FALSE)
stopifnot(nrow(borders_all) == 107)

pol_all <- read_csv(file.path(cache_dir, "repo_data/replication/policies_updated.csv"), show_col_types = FALSE) %>%
  filter(abb %in% all50, year >= 1969, year <= 2020) %>%
  rename(State = abb, Year = year)

cw_all <- read_dta(file.path(cache_dir, "repo_data/replication/validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta")) %>%
  filter(abb %in% all50, year >= 1968, year <= 2020) %>%
  rename(State = abb, Year = year)

mp_all <- readRDS(file.path(cache_dir, "master_panel_v2.rds")) %>%
  filter(State %in% all50) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    LegControl_lag1 = lag(LegControl, 1),
    UnifiedRep_lag1 = lag(UnifiedRep, 1),
    UnifiedDem_lag1 = lag(UnifiedDem, 1),
    log_RealGDP_pc  = log(RealGDPPerCapita_2012USD)
  ) %>%
  ungroup()

# Helper functions -------------------------------------------------------------
tidy_fe <- function(mod, label = "", extra = list()) {
  if (is.null(mod)) return(tibble())
  ct <- tryCatch(coeftable(mod), error = function(e) NULL)
  if (is.null(ct) || nrow(ct) == 0) return(tibble())
  df <- tibble(
    model = label,
    term  = rownames(ct),
    est   = as.numeric(ct[, 1]),
    se    = as.numeric(ct[, 2]),
    t     = as.numeric(ct[, 3]),
    p     = as.numeric(ct[, 4]),
    n     = nobs(mod),
    wr2   = tryCatch(as.numeric(fitstat(mod, "wr2")), error = function(e) NA_real_)
  )
  for (nm in names(extra)) df[[nm]] <- extra[[nm]]
  df
}

# Formal Wald / linear contrast test for (term1 - term2 = 0)
wald_diff <- function(mod, term1, term2, label = "", extra = list()) {
  if (is.null(mod)) return(tibble())
  b <- coef(mod)
  V <- vcov(mod)
  if (!(term1 %in% names(b)) || !(term2 %in% names(b))) return(tibble())
  est1 <- b[term1]; est2 <- b[term2]
  se1  <- sqrt(V[term1, term1]); se2 <- sqrt(V[term2, term2])
  diff <- est1 - est2
  se_d <- sqrt(V[term1, term1] + V[term2, term2] - 2 * V[term1, term2])
  t_d  <- diff / se_d
  df_r <- tryCatch(degrees_freedom(mod, type = "t"), error = function(e) Inf)
  p_d  <- 2 * pt(abs(t_d), df = df_r, lower.tail = FALSE)
  res <- tibble(
    model = label,
    term1 = term1, est1 = as.numeric(est1), se1 = as.numeric(se1),
    t1 = as.numeric(est1 / se1), p1 = 2 * pt(abs(est1 / se1), df = df_r, lower.tail = FALSE),
    term2 = term2, est2 = as.numeric(est2), se2 = as.numeric(se2),
    t2 = as.numeric(est2 / se2), p2 = 2 * pt(abs(est2 / se2), df = df_r, lower.tail = FALSE),
    diff = as.numeric(diff), se_diff = as.numeric(se_d),
    t_diff = as.numeric(t_d), p_diff = as.numeric(p_d),
    df = as.numeric(df_r), n = nobs(mod)
  )
  for (nm in names(extra)) res[[nm]] <- extra[[nm]]
  res
}

# ==============================================================================
# BUILDER: EHA DIFFUSION RISK SET FOR ANY STATE UNIVERSE & YEAR SPAN
# ==============================================================================
build_eha_dataset <- function(state_universe, max_year, seed_crosspol = 20261225) {
  b_sub <- borders_all %>% filter(State1 %in% state_universe & State2 %in% state_universe)
  adj <- bind_rows(
    b_sub %>% transmute(State = State1, Neighbor = State2, PairID),
    b_sub %>% transmute(State = State2, Neighbor = State1, PairID)
  )
  
  cw <- cw_all %>%
    filter(State %in% state_universe, Year >= 1968, Year <= max_year) %>%
    arrange(State, Year) %>%
    group_by(Year) %>%
    mutate(
      mass_cult_z    = if (sum(!is.na(mass_cult_con_est)) > 1) as.numeric(scale(mass_cult_con_est)) else NA_real_,
      mass_econ_z    = if (sum(!is.na(mass_econ_con_est)) > 1) as.numeric(scale(mass_econ_con_est)) else NA_real_,
      mass_comp_z    = (mass_cult_z + mass_econ_z) / 2,
      ideol_q5       = if (sum(!is.na(mass_comp_z)) >= 5) ntile(mass_comp_z, 5) else NA_integer_,
      mass_cons_side = if (sum(!is.na(mass_comp_z)) > 1) as.integer(mass_comp_z > median(mass_comp_z, na.rm = TRUE)) else NA_integer_
    ) %>%
    ungroup() %>%
    group_by(State) %>%
    mutate(
      mass_cult_lag1      = lag(mass_cult_con_est, 1),
      mass_econ_lag1      = lag(mass_econ_con_est, 1),
      mass_cult_z_lag1    = lag(mass_cult_z, 1),
      mass_econ_z_lag1    = lag(mass_econ_z, 1),
      mass_comp_z_lag1    = lag(mass_comp_z, 1),
      ideol_q5_lag1       = lag(ideol_q5, 1),
      mass_cons_side_lag1 = lag(mass_cons_side, 1),
      policy_econ_lag1    = lag(policy_updated_economic, 1),
      policy_soc_lag1     = lag(policy_updated_social, 1)
    ) %>%
    ungroup()
  
  all_pairs <- expand_grid(State = state_universe, Peer = state_universe) %>%
    filter(State != Peer) %>%
    left_join(adj %>% transmute(State, Peer = Neighbor, is_nbr = 1L), by = c("State", "Peer")) %>%
    mutate(is_nbr = replace_na(is_nbr, 0L))
  
  # Fixed 1975-1985 baseline ideology network
  cw_base80 <- cw %>% filter(Year >= 1975 & Year <= 1985) %>%
    group_by(State) %>% summarise(base80_z = mean(mass_comp_z, na.rm = TRUE), .groups = "drop")
  net_fix80 <- all_pairs %>%
    left_join(cw_base80, by = "State") %>%
    left_join(cw_base80, by = c("Peer" = "State"), suffix = c("_s", "_p")) %>%
    mutate(d80 = abs(base80_z_s - base80_z_p)) %>%
    group_by(State) %>%
    mutate(w_fix80 = if_else(is_nbr == 0L, exp(-0.5 * (d80 / 0.5)^2), 0)) %>%
    mutate(w_fix80 = w_fix80 / sum(w_fix80, na.rm = TRUE)) %>%
    ungroup() %>%
    select(State, Peer, w_fix80)
  
  yrs_all <- 1970:max_year
  peer_net_list <- setNames(vector("list", length(yrs_all)), as.character(yrs_all))
  for (yr in yrs_all) {
    sub_cw <- cw %>% filter(Year == yr) %>%
      select(State, mass_comp_z_lag1, mass_cult_z_lag1, mass_econ_z_lag1, mass_cons_side_lag1)
    peer_net_list[[as.character(yr)]] <- all_pairs %>%
      left_join(sub_cw, by = "State") %>%
      left_join(sub_cw, by = c("Peer" = "State"), suffix = c("_s", "_p")) %>%
      mutate(
        ideol_dist = abs(mass_comp_z_lag1_s - mass_comp_z_lag1_p),
        cult_dist  = abs(mass_cult_z_lag1_s - mass_cult_z_lag1_p),
        econ_dist  = abs(mass_econ_z_lag1_s - mass_econ_z_lag1_p),
        same_side  = as.integer(mass_cons_side_lag1_s == mass_cons_side_lag1_p)
      ) %>%
      group_by(State) %>%
      mutate(
        rank_close = if_else(is_nbr == 0L, rank(ideol_dist, ties.method = "first"), NA_integer_),
        rank_far   = if_else(is_nbr == 0L, rank(-ideol_dist, ties.method = "first"), NA_integer_),
        is_top5    = as.integer(!is.na(rank_close) & rank_close <= 5L),
        is_far5    = as.integer(!is.na(rank_far) & rank_far <= 5L),
        w_kern     = if_else(is_nbr == 0L, exp(-0.5 * (ideol_dist / 0.5)^2), 0),
        w_cult     = if_else(is_nbr == 0L, exp(-0.5 * (cult_dist / 0.5)^2), 0),
        w_econ     = if_else(is_nbr == 0L, exp(-0.5 * (econ_dist / 0.5)^2), 0)
      ) %>%
      mutate(
        w_kern = w_kern / sum(w_kern, na.rm = TRUE),
        w_cult = w_cult / sum(w_cult, na.rm = TRUE),
        w_econ = w_econ / sum(w_econ, na.rm = TRUE)
      ) %>%
      ungroup() %>%
      left_join(net_fix80, by = c("State", "Peer")) %>%
      select(State, Peer, is_nbr, same_side, is_top5, is_far5, w_kern, w_cult, w_econ, w_fix80)
  }
  
  pol_sub <- pol_all %>% filter(State %in% state_universe, Year <= max_year)
  
  # First pass: compute peer exposures for ALL (State, Year, Policy) where policy has >=1 prior adopter
  # Store BOTH full exposure table (for cross-policy placebo!) and risk-set table
  exp_all_list <- vector("list", length(pol22))
  risk_list    <- vector("list", length(pol22))
  
  for (k in seq_along(pol22)) {
    pcol <- pol22[k]
    df_p <- pol_sub %>%
      select(State, Year, val = all_of(pcol)) %>%
      filter(!is.na(val)) %>%
      arrange(State, Year) %>%
      mutate(adopted = as.integer(val > 0)) %>%
      group_by(State) %>%
      mutate(
        adopted_lag1      = lag(adopted, 1),
        adopted_lead1     = lead(adopted, 1),
        adopted_lead2     = lead(adopted, 2),
        adopted_lead3     = lead(adopted, 3),
        new_adopt_lead1   = as.integer(!is.na(adopted_lead1) & adopted_lead1 == 1 & adopted == 0),
        new_adopt_lead2   = as.integer(!is.na(adopted_lead2) & adopted_lead2 == 1 & adopted_lead1 == 0),
        new_adopt_lead3   = as.integer(!is.na(adopted_lead3) & adopted_lead3 == 1 & adopted_lead2 == 0),
        ever_adopted_lag1 = cummax(replace_na(adopted_lag1, 0L))
      ) %>%
      ungroup()
    
    yrs_p <- sort(unique(df_p$Year[df_p$Year >= 1970 & !is.na(df_p$adopted_lag1)]))
    yr_exp <- vector("list", length(yrs_p))
    yr_rsk <- vector("list", length(yrs_p))
    
    for (j in seq_along(yrs_p)) {
      yr <- yrs_p[j]
      sub_y <- df_p %>% filter(Year == yr)
      n_prior <- sum(sub_y$adopted_lag1 == 1, na.rm = TRUE)
      if (n_prior == 0) next
      
      joined <- peer_net_list[[as.character(yr)]] %>%
        inner_join(sub_y %>% select(Peer = State, p_lag1 = adopted_lag1,
                                    p_nl1 = new_adopt_lead1, p_nl2 = new_adopt_lead2, p_nl3 = new_adopt_lead3),
                   by = "Peer")
      
      exp_y <- joined %>%
        group_by(State) %>%
        summarise(
          n_nbr = sum(is_nbr == 1L),
          n_nbr_same = sum(is_nbr == 1L & same_side == 1L),
          n_nbr_opp  = sum(is_nbr == 1L & same_side == 0L),
          nbr_share_lag1      = if_else(n_nbr > 0, sum(is_nbr * p_lag1) / n_nbr, NA_real_),
          nbr_same_contrib    = if_else(n_nbr > 0, sum(is_nbr * same_side * p_lag1) / n_nbr, NA_real_),
          nbr_opp_contrib     = if_else(n_nbr > 0, sum(is_nbr * (1L - same_side) * p_lag1) / n_nbr, NA_real_),
          nbr_same_cond_share = if_else(n_nbr_same > 0, sum(is_nbr * same_side * p_lag1) / n_nbr_same, NA_real_),
          nbr_opp_cond_share  = if_else(n_nbr_opp > 0, sum(is_nbr * (1L - same_side) * p_lag1) / n_nbr_opp, NA_real_),
          nbr_same_comp       = if_else(n_nbr > 0, n_nbr_same / n_nbr, NA_real_),
          nonnbr_top5_lag1    = sum(is_top5 * p_lag1) / sum(is_top5),
          nonnbr_far5_lag1    = sum(is_far5 * p_lag1) / sum(is_far5),
          nonnbr_kern_lag1    = sum(w_kern * p_lag1),
          nonnbr_cult_kern_lag1 = sum(w_cult * p_lag1),
          nonnbr_econ_kern_lag1 = sum(w_econ * p_lag1),
          nonnbr_fix80_lag1   = sum(w_fix80 * p_lag1),
          nonnbr_kern_nl1     = sum(w_kern * p_nl1, na.rm = TRUE),
          nonnbr_kern_nl2     = sum(w_kern * p_nl2, na.rm = TRUE),
          nonnbr_kern_nl3     = sum(w_kern * p_nl3, na.rm = TRUE),
          nbr_nl1             = if_else(n_nbr > 0, sum(is_nbr * p_nl1, na.rm = TRUE) / n_nbr, NA_real_),
          nbr_nl2             = if_else(n_nbr > 0, sum(is_nbr * p_nl2, na.rm = TRUE) / n_nbr, NA_real_),
          nbr_nl3             = if_else(n_nbr > 0, sum(is_nbr * p_nl3, na.rm = TRUE) / n_nbr, NA_real_),
          .groups = "drop"
        ) %>%
        mutate(Year = yr, Policy = pcol, n_prior = n_prior)
      
      yr_exp[[j]] <- exp_y %>% select(State, Year, Policy, nonnbr_kern_lag1, nbr_share_lag1, n_prior)
      yr_rsk[[j]] <- sub_y %>%
        filter(ever_adopted_lag1 == 0L) %>%
        transmute(State, Year, Policy = pcol, adopt = adopted) %>%
        left_join(exp_y, by = c("State", "Year", "Policy"))
    }
    exp_all_list[[k]] <- bind_rows(yr_exp)
    risk_list[[k]]    <- bind_rows(yr_rsk)
  }
  
  exp_all_df <- bind_rows(exp_all_list)
  
  # Cross-policy placebo:
  # (1) Leave-one-policy-out mean across ALL other active policies q != p in same (State, Year)
  # (2) Closest-prevalence SINGLE other active policy q != p in same Year (matched noise level!)
  sy_tot <- exp_all_df %>%
    group_by(State, Year) %>%
    summarise(
      tot_kern = sum(nonnbr_kern_lag1, na.rm = TRUE),
      tot_nbr  = sum(nbr_share_lag1, na.rm = TRUE),
      n_pol_yr = n(),
      .groups  = "drop"
    )
  
  # Match each (Policy, Year) to the single other active Policy q != p with closest n_prior in that Year
  py_prev <- exp_all_df %>% distinct(Policy, Year, n_prior)
  py_match <- py_prev %>%
    inner_join(py_prev, by = "Year", suffix = c("", "_q"), relationship = "many-to-many") %>%
    filter(Policy != Policy_q) %>%
    mutate(diff_prev = abs(n_prior - n_prior_q)) %>%
    group_by(Policy, Year) %>%
    arrange(diff_prev, Policy_q) %>%
    slice(1) %>%
    ungroup() %>%
    select(Policy, Year, Policy_match = Policy_q)
  
  eha_out <- bind_rows(risk_list) %>%
    left_join(sy_tot, by = c("State", "Year")) %>%
    mutate(
      nonnbr_kern_otherpol_mean = if_else(n_pol_yr > 1, (tot_kern - nonnbr_kern_lag1) / (n_pol_yr - 1), NA_real_),
      nbr_share_otherpol_mean   = if_else(n_pol_yr > 1, (tot_nbr - nbr_share_lag1) / (n_pol_yr - 1), NA_real_)
    ) %>%
    left_join(py_match, by = c("Policy", "Year")) %>%
    left_join(
      exp_all_df %>% select(State, Year, Policy_match = Policy,
                            nonnbr_kern_matchpol = nonnbr_kern_lag1,
                            nbr_share_matchpol   = nbr_share_lag1),
      by = c("State", "Year", "Policy_match")
    ) %>%
    left_join(cw %>% select(State, Year, mass_cult_lag1, mass_econ_lag1,
                            mass_comp_z_lag1, mass_cult_z_lag1, mass_econ_z_lag1,
                            ideol_q5_lag1, policy_econ_lag1, policy_soc_lag1),
              by = c("State", "Year")) %>%
    left_join(state_reg, by = "State") %>%
    mutate(
      mass_cult_sq    = mass_cult_lag1^2,
      mass_econ_sq    = mass_econ_lag1^2,
      mass_comp_z_sq  = mass_comp_z_lag1^2,
      PolicyYear      = paste0(Policy, "_", Year),
      era4 = case_when(
        Year <= 1999 ~ "1_1970_1999",
        Year <= 2007 ~ "2_2000_2007",
        Year <= 2016 ~ "3_2008_2016",
        TRUE         ~ "4_2017_2020"
      ),
      post2000  = as.integer(Year >= 2000),
      post2005  = as.integer(Year >= 2005),
      post2008  = as.integer(Year >= 2008),
      yr_scaled = (Year - 2000) / 10
    )
  
  return(eha_out)
}

# Build Partisan Neighbor EHA (1999-2020, Shor-McCarty + LegControl) -----------
build_partisan_eha <- function(state_universe, max_year) {
  b_sub <- borders_all %>% filter(State1 %in% state_universe & State2 %in% state_universe)
  adj <- bind_rows(
    b_sub %>% transmute(State = State1, Neighbor = State2, PairID),
    b_sub %>% transmute(State = State2, Neighbor = State1, PairID)
  )
  all_pairs <- expand_grid(State = state_universe, Peer = state_universe) %>%
    filter(State != Peer) %>%
    left_join(adj %>% transmute(State, Peer = Neighbor, is_nbr = 1L), by = c("State", "Peer")) %>%
    mutate(is_nbr = replace_na(is_nbr, 0L))
  
  mp_sub <- mp_all %>% filter(State %in% state_universe, Year >= 1999, Year <= max_year)
  yrs_sm <- sort(unique(mp_sub$Year))
  sm_net_list <- setNames(vector("list", length(yrs_sm)), as.character(yrs_sm))
  
  for (yr in yrs_sm) {
    sub_p <- mp_sub %>% filter(Year == yr) %>%
      select(State, Ideology_lag1, LegControl_lag1)
    sm_net_list[[as.character(yr)]] <- all_pairs %>%
      left_join(sub_p, by = "State") %>%
      left_join(sub_p, by = c("Peer" = "State"), suffix = c("_s", "_p")) %>%
      mutate(
        sm_dist    = abs(Ideology_lag1_s - Ideology_lag1_p),
        same_party = as.integer(!is.na(LegControl_lag1_s) & !is.na(LegControl_lag1_p) & LegControl_lag1_s == LegControl_lag1_p),
        has_party  = as.integer(!is.na(LegControl_lag1_s) & !is.na(LegControl_lag1_p))
      ) %>%
      group_by(State) %>%
      mutate(w_kern_sm = if_else(is_nbr == 0L & !is.na(sm_dist), exp(-0.5 * (sm_dist / 0.35)^2), 0)) %>%
      mutate(w_kern_sm = if (sum(w_kern_sm, na.rm = TRUE) > 0) w_kern_sm / sum(w_kern_sm, na.rm = TRUE) else NA_real_) %>%
      ungroup() %>%
      select(State, Peer, is_nbr, same_party, has_party, w_kern_sm)
  }
  
  pol_sub <- pol_all %>% filter(State %in% state_universe, Year >= 1998, Year <= max_year)
  out_list <- lapply(pol22, function(pcol) {
    df_p <- pol_sub %>%
      select(State, Year, val = all_of(pcol)) %>%
      filter(!is.na(val)) %>%
      arrange(State, Year) %>%
      mutate(adopted = as.integer(val > 0)) %>%
      group_by(State) %>%
      mutate(adopted_lag1 = lag(adopted, 1), ever_adopted_lag1 = cummax(replace_na(adopted_lag1, 0L))) %>%
      ungroup()
    yrs_p <- sort(unique(df_p$Year[df_p$Year >= 1999 & df_p$Year <= max_year & !is.na(df_p$adopted_lag1)]))
    if (length(yrs_p) == 0) return(NULL)
    bind_rows(lapply(yrs_p, function(yr) {
      sub_y <- df_p %>% filter(Year == yr)
      if (sum(sub_y$adopted_lag1 == 1, na.rm = TRUE) == 0) return(NULL)
      joined <- sm_net_list[[as.character(yr)]] %>%
        inner_join(sub_y %>% select(Peer = State, p_lag1 = adopted_lag1), by = "Peer")
      exp_y <- joined %>%
        group_by(State) %>%
        summarise(
          n_nbr = sum(is_nbr == 1L & has_party == 1L),
          nbr_share_lag1        = if_else(n_nbr > 0, sum(is_nbr * has_party * p_lag1) / n_nbr, NA_real_),
          nbr_sameparty_contrib = if_else(n_nbr > 0, sum(is_nbr * has_party * same_party * p_lag1) / n_nbr, NA_real_),
          nbr_diffparty_contrib = if_else(n_nbr > 0, sum(is_nbr * has_party * (1L - same_party) * p_lag1) / n_nbr, NA_real_),
          nbr_sameparty_comp    = if_else(n_nbr > 0, sum(is_nbr * has_party * same_party) / n_nbr, NA_real_),
          nonnbr_kern_sm_lag1   = sum(w_kern_sm * p_lag1, na.rm = TRUE),
          .groups = "drop"
        )
      sub_y %>% filter(ever_adopted_lag1 == 0L) %>%
        transmute(State, Year, Policy = pcol, adopt = adopted) %>%
        left_join(exp_y, by = "State")
    }))
  })
  
  cw_q5 <- cw_all %>%
    filter(State %in% state_universe, Year >= 1998, Year <= max_year) %>%
    arrange(State, Year) %>%
    group_by(Year) %>%
    mutate(mass_comp_z = (as.numeric(scale(mass_cult_con_est)) + as.numeric(scale(mass_econ_con_est))) / 2,
           ideol_q5 = if (sum(!is.na(mass_comp_z)) >= 5) ntile(mass_comp_z, 5) else NA_integer_) %>%
    ungroup() %>%
    group_by(State) %>%
    mutate(ideol_q5_lag1 = lag(ideol_q5, 1),
           mass_cult_lag1 = lag(mass_cult_con_est, 1),
           mass_econ_lag1 = lag(mass_econ_con_est, 1),
           policy_soc_lag1 = lag(policy_updated_social, 1)) %>%
    ungroup() %>%
    select(State, Year, ideol_q5_lag1, mass_cult_lag1, mass_econ_lag1, policy_soc_lag1)
  
  bind_rows(out_list) %>%
    left_join(mp_sub %>% select(State, Year, Ideology_lag1, UnifiedRep_lag1, UnifiedDem_lag1, log_RealGDP_pc),
              by = c("State", "Year")) %>%
    left_join(cw_q5, by = c("State", "Year")) %>%
    left_join(state_reg, by = "State") %>%
    filter(!is.na(nbr_share_lag1), !is.na(Ideology_lag1), !is.na(ideol_q5_lag1))
}

cat("Building Discovery Exact (38st, 1970-2016) and Full 50-State (1970-2020) EHA panels...\n")
eha_disc_raw <- build_eha_dataset(disc40, 2016)
eha_disc38   <- eha_disc_raw %>% filter(!is.na(nbr_share_lag1))

eha_full50   <- build_eha_dataset(all50, 2020)
eha_full48   <- eha_full50 %>% filter(!is.na(nbr_share_lag1))

# Clean Split Views from Full 50-state real-world network:
eha_disc_fn38   <- eha_full48 %>% filter(!holdout_state, Year <= 2016) # 39st (ME now has NH border!) - also 38st subset
eha_disc_fn38ex <- eha_full48 %>% filter(State %in% unique(eha_disc38$State), Year <= 2016)
eha_holdA_9st   <- eha_full48 %>% filter(holdout_state, Year <= 2020)
eha_holdA_9st16 <- eha_full48 %>% filter(holdout_state, Year <= 2016)
eha_holdA_10st  <- eha_full50 %>% filter(holdout_state, Year <= 2020)
eha_holdB_48st  <- eha_full48 %>% filter(Year >= 2017)
eha_holdB_50st  <- eha_full50 %>% filter(Year >= 2017)

# Partisan EHA (1999-2020)
eha_sm_disc38 <- build_partisan_eha(disc40, 2016)
eha_sm_full48 <- build_partisan_eha(all50, 2020)

# ==============================================================================
# PART 0: DESCRIPTIVES TABLE (ALWAYS FIRST!)
# ==============================================================================
cat("\n--- PART 0: DESCRIPTIVES ACROSS ALL SPLITS ---\n")
desc_splits <- list(
  Discovery_Exact_38st_7016 = eha_disc38,
  Discovery_FullNet_39st_7016 = eha_disc_fn38,
  HoldoutA_9st_7020 = eha_holdA_9st,
  HoldoutA_9st_7016 = eha_holdA_9st16,
  HoldoutA_10st_7020 = eha_holdA_10st,
  HoldoutB_48st_1720 = eha_holdB_48st,
  HoldoutB_50st_1720 = eha_holdB_50st,
  Full_48st_7020 = eha_full48,
  Full_50st_7020 = eha_full50
)

desc_tbl <- imap_dfr(desc_splits, function(df, nm) {
  tibble(
    split = nm,
    n_obs = nrow(df),
    n_states = n_distinct(df$State),
    n_policies = n_distinct(df$Policy),
    min_year = min(df$Year),
    max_year = max(df$Year),
    n_adoptions = sum(df$adopt, na.rm = TRUE),
    hazard_rate = mean(df$adopt, na.rm = TRUE),
    mean_nbr = mean(df$nbr_share_lag1, na.rm = TRUE),
    sd_nbr = sd(df$nbr_share_lag1, na.rm = TRUE),
    mean_kern = mean(df$nonnbr_kern_lag1, na.rm = TRUE),
    sd_kern = sd(df$nonnbr_kern_lag1, na.rm = TRUE),
    cor_nbr_kern = suppressWarnings(cor(df$nbr_share_lag1, df$nonnbr_kern_lag1, use = "complete.obs")),
    cor_kern_otherpol = suppressWarnings(cor(df$nonnbr_kern_lag1, df$nonnbr_kern_otherpol_mean, use = "complete.obs"))
  )
})
write.csv(desc_tbl, file.path(out_dir, "kill_w3_01_descriptives.csv"), row.names = FALSE)
print(as.data.frame(desc_tbl %>% mutate(across(where(is.numeric), ~round(.x, 4)))))

# Also show adoptions by era4 in Full 48 states
cat("\nFull 48-State Adoptions & Hazard by Era:\n")
print(as.data.frame(
  eha_full48 %>% group_by(era4) %>%
    summarise(n_obs = n(), n_adopt = sum(adopt), hazard = round(mean(adopt), 4),
              mean_nbr = round(mean(nbr_share_lag1), 3),
              mean_kern = round(mean(nonnbr_kern_lag1), 3), .groups = "drop")
))

# ==============================================================================
# PART 1: EXACT REPLICATION + SIDE-BY-SIDE SPLITS (W3a)
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 1: EXACT REPLICATION & SIDE-BY-SIDE SPLITS (CLAIM W3a)\n")
cat("==============================================================================\n")

run_w3a_suite <- function(df, split_label, has_nbr = TRUE) {
  out <- list()
  if (has_nbr) {
    out[["S0_Base_State_PolYr"]] <- tidy_fe(
      feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + mass_cult_lag1 + mass_econ_lag1 | State + Policy^Year,
            data = df, cluster = ~State), "S0_Base_State_PolYr", list(split = split_label))
    out[["S1_DiscMain_T1b"]] <- tidy_fe(
      feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
              State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
            data = df, cluster = ~State), "S1_DiscMain_T1b", list(split = split_label))
    out[["S2_DiscMain_T1c_PolReg"]] <- tidy_fe(
      feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
              State + Policy^Year + Policy^ideol_q5_lag1 + Policy^CensusRegion + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1],
            data = df, cluster = ~State), "S2_DiscMain_T1c_PolReg", list(split = split_label))
    out[["S3_Fix80_Net"]] <- tidy_fe(
      feols(adopt ~ nbr_share_lag1 + nonnbr_fix80_lag1 |
              State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
            data = df, cluster = ~State), "S3_Fix80_Net", list(split = split_label))
    out[["S4_Top5_vs_Far5"]] <- tidy_fe(
      feols(adopt ~ nbr_share_lag1 + nonnbr_top5_lag1 + nonnbr_far5_lag1 |
              State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
            data = df, cluster = ~State), "S4_Top5_vs_Far5", list(split = split_label))
  } else {
    out[["S0_Base_NoNbr"]] <- tidy_fe(
      feols(adopt ~ nonnbr_kern_lag1 + mass_cult_lag1 + mass_econ_lag1 | State + Policy^Year,
            data = df, cluster = ~State), "S0_Base_NoNbr", list(split = split_label))
    out[["S1_DiscMain_NoNbr"]] <- tidy_fe(
      feols(adopt ~ nonnbr_kern_lag1 |
              State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
            data = df, cluster = ~State), "S1_DiscMain_NoNbr", list(split = split_label))
    out[["S3_Fix80_NoNbr"]] <- tidy_fe(
      feols(adopt ~ nonnbr_fix80_lag1 |
              State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
            data = df, cluster = ~State), "S3_Fix80_NoNbr", list(split = split_label))
  }
  bind_rows(out)
}

splits_w3a <- bind_rows(
  run_w3a_suite(eha_disc38,      "Discovery_Exact_38st_7016", TRUE),
  run_w3a_suite(eha_disc_fn38ex, "Discovery_FullNet_38st_7016", TRUE),
  run_w3a_suite(eha_holdA_9st,   "HoldoutA_9st_7020", TRUE),
  run_w3a_suite(eha_holdA_9st16, "HoldoutA_9st_7016", TRUE),
  run_w3a_suite(eha_holdA_10st,  "HoldoutA_10st_7020_NoNbr", FALSE),
  run_w3a_suite(eha_holdB_48st,  "HoldoutB_48st_1720", TRUE),
  run_w3a_suite(eha_holdB_50st,  "HoldoutB_50st_1720_NoNbr", FALSE),
  run_w3a_suite(eha_full48,      "Full_48st_7020", TRUE),
  run_w3a_suite(eha_full50,      "Full_50st_7020_NoNbr", FALSE)
)
write.csv(splits_w3a, file.path(out_dir, "kill_w3_02_splits_w3a.csv"), row.names = FALSE)
cat("Key W3a Results Across Splits (S0, S1_DiscMain_T1b, S2_PolReg, S3_Fix80):\n")
print(as.data.frame(
  splits_w3a %>%
    filter(grepl("nbr|nonnbr", term)) %>%
    select(split, model, term, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
))

# ==============================================================================
# PART 2: THE MANSKI / NATIONALIZED-WAVE KILL TEST (CRITICAL!)
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 2: THE MANSKI / NATIONALIZED-WAVE KILL TEST\n")
cat("==============================================================================\n")

run_manski_battery <- function(df, split_label) {
  specs <- list(
    M0_DiscClaim_T1b = adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
      State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
    M1_StateYear_FE = adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
      State^Year + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
    M2_PolYr_Q5_FE = adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
      State + Policy^Year^ideol_q5_lag1,
    M2b_PolYr_Q5_Plus_PolQuad = adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
      State + Policy^Year^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
    M3_PolYr_LinCultEcon = adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
      State + Policy^Year + PolicyYear[mass_cult_lag1, mass_econ_lag1],
    M4_PolYr_QuadCultEcon = adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
      State + Policy^Year + PolicyYear[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq],
    M5_PolYr_QuadCompZ = adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
      State + Policy^Year + PolicyYear[mass_comp_z_lag1, mass_comp_z_sq],
    M6_PolYrQ5_Plus_PolYrLin = adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
      State + Policy^Year^ideol_q5_lag1 + PolicyYear[mass_cult_lag1, mass_econ_lag1],
    M7_PolYrQ5_Plus_PolYrQuad = adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
      State + Policy^Year^ideol_q5_lag1 + PolicyYear[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq],
    M8_PolYrQ5_Plus_StateYear = adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
      State^Year + Policy^Year^ideol_q5_lag1,
    M9_PolYrLin_Plus_StateYear = adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
      State^Year + Policy^Year + PolicyYear[mass_cult_lag1, mass_econ_lag1],
    M10_Fix80_PolYrQ5 = adopt ~ nbr_share_lag1 + nonnbr_fix80_lag1 |
      State + Policy^Year^ideol_q5_lag1,
    M11_Fix80_PolYrQuad = adopt ~ nbr_share_lag1 + nonnbr_fix80_lag1 |
      State + Policy^Year + PolicyYear[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq],
    M12_Top5_PolYrQ5 = adopt ~ nbr_share_lag1 + nonnbr_top5_lag1 |
      State + Policy^Year^ideol_q5_lag1,
    M13_Top5_PolYrQuad = adopt ~ nbr_share_lag1 + nonnbr_top5_lag1 |
      State + Policy^Year + PolicyYear[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq]
  )
  
  imap_dfr(specs, function(fml, nm) {
    m <- tryCatch(feols(fml, data = df, cluster = ~State), error = function(e) NULL)
    tidy_fe(m, nm, list(split = split_label))
  })
}

manski_res <- bind_rows(
  run_manski_battery(eha_disc38,    "Discovery_Exact_38st_7016"),
  run_manski_battery(eha_holdA_9st, "HoldoutA_9st_7020"),
  run_manski_battery(eha_full48,    "Full_48st_7020")
)
write.csv(manski_res, file.path(out_dir, "kill_w3_03_manski_killtest.csv"), row.names = FALSE)
cat("MANSKI KILL-TEST RESULTS (Full_48st_7020 & Discovery_Exact_38st_7016):\n")
print(as.data.frame(
  manski_res %>%
    filter(split %in% c("Discovery_Exact_38st_7016", "Full_48st_7020")) %>%
    select(split, model, term, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
))

# Collinearity / Residual Identifying Variation Audit on Full_48st!
cat("\n--- MANSKI COLLINEARITY / RESIDUAL VARIANCE AUDIT (Full_48st_7020) ---\n")
fe_rhs_list <- list(
  FE0_State_PolYr = "State + Policy^Year",
  FE1_Disc_T1b    = "State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1]",
  FE2_PolYr_Q5    = "State + Policy^Year^ideol_q5_lag1",
  FE3_PolYr_Lin   = "State + Policy^Year + PolicyYear[mass_cult_lag1, mass_econ_lag1]",
  FE4_PolYr_Quad  = "State + Policy^Year + PolicyYear[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq]",
  FE5_PolYr_CompZ = "State + Policy^Year + PolicyYear[mass_comp_z_lag1, mass_comp_z_sq]",
  FE6_PolYrQ5_Lin = "State + Policy^Year^ideol_q5_lag1 + PolicyYear[mass_cult_lag1, mass_econ_lag1]",
  FE7_PolYrQ5_Quad= "State + Policy^Year^ideol_q5_lag1 + PolicyYear[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq]",
  FE8_StateYr_PolYrQ5 = "State^Year + Policy^Year^ideol_q5_lag1"
)
raw_sd_kern <- sd(eha_full48$nonnbr_kern_lag1)
raw_sd_nbr  <- sd(eha_full48$nbr_share_lag1)
raw_sd_fix  <- sd(eha_full48$nonnbr_fix80_lag1)

var_audit <- imap_dfr(fe_rhs_list, function(rhs, nm) {
  mk <- feols(as.formula(paste0("nonnbr_kern_lag1 ~ 1 | ", rhs)), data = eha_full48)
  mn <- feols(as.formula(paste0("nbr_share_lag1 ~ 1 | ", rhs)), data = eha_full48)
  mf <- feols(as.formula(paste0("nonnbr_fix80_lag1 ~ 1 | ", rhs)), data = eha_full48)
  rk <- resid(mk); rn <- resid(mn); rf <- resid(mf)
  tibble(
    fe_spec = nm,
    kern_r2_absorbed = 1 - var(rk) / var(eha_full48$nonnbr_kern_lag1),
    kern_resid_sd = sd(rk),
    kern_pct_sd_left = 100 * sd(rk) / raw_sd_kern,
    fix80_r2_absorbed = 1 - var(rf) / var(eha_full48$nonnbr_fix80_lag1),
    fix80_resid_sd = sd(rf),
    nbr_r2_absorbed = 1 - var(rn) / var(eha_full48$nbr_share_lag1),
    nbr_resid_sd = sd(rn),
    cor_resid_kern_nbr = cor(rk, rn)
  )
})
write.csv(var_audit, file.path(out_dir, "kill_w3_03b_manski_variance_audit.csv"), row.names = FALSE)
print(as.data.frame(var_audit %>% mutate(across(where(is.numeric), ~round(.x, 4)))))

# Cultural vs Economic Peer Networks Separately + Cross-Policy Placebo! --------
cat("\n--- CULTURAL vs ECONOMIC PEER NETWORKS & CROSS-POLICY PLACEBO ---\n")
run_cult_econ_crosspol <- function(df, split_label) {
  bind_rows(
    # Cultural vs Economic under Discovery FE (T1b)
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_cult_kern_lag1 |
                    State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                  data = df, cluster = ~State), "CE1_CultOnly_T1b", list(split = split_label)),
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_econ_kern_lag1 |
                    State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                  data = df, cluster = ~State), "CE2_EconOnly_T1b", list(split = split_label)),
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_cult_kern_lag1 + nonnbr_econ_kern_lag1 |
                    State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                  data = df, cluster = ~State), "CE3_CultVsEcon_T1b", list(split = split_label)),
    # Cultural vs Economic under Manski Policy^Year^ideol_q5 FE
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_cult_kern_lag1 |
                    State + Policy^Year^ideol_q5_lag1,
                  data = df, cluster = ~State), "CE4_CultOnly_PolYrQ5", list(split = split_label)),
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_econ_kern_lag1 |
                    State + Policy^Year^ideol_q5_lag1,
                  data = df, cluster = ~State), "CE5_EconOnly_PolYrQ5", list(split = split_label)),
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_cult_kern_lag1 + nonnbr_econ_kern_lag1 |
                    State + Policy^Year^ideol_q5_lag1,
                  data = df, cluster = ~State), "CE6_CultVsEcon_PolYrQ5", list(split = split_label)),
    # Cultural vs Economic under PolicyYear[mass_cult, mass_econ] quadratic
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_cult_kern_lag1 + nonnbr_econ_kern_lag1 |
                    State + Policy^Year + PolicyYear[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq],
                  data = df, cluster = ~State), "CE7_CultVsEcon_PolYrQuad", list(split = split_label)),
    
    # Cross-policy placebo: mean of ALL other active policies q != p
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_otherpol_mean |
                    State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                  data = df, cluster = ~State), "XP1_OtherPolMean_Only_T1b", list(split = split_label)),
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + nonnbr_kern_otherpol_mean |
                    State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                  data = df, cluster = ~State), "XP2_SameVsOtherPolMean_T1b", list(split = split_label)),
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + nonnbr_kern_otherpol_mean |
                    State + Policy^Year^ideol_q5_lag1,
                  data = df, cluster = ~State), "XP3_SameVsOtherPolMean_PolYrQ5", list(split = split_label)),
    # Cross-policy placebo: single matched-prevalence OTHER policy q != p (same noise level!)
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_matchpol |
                    State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                  data = df, cluster = ~State), "XP4_MatchedOtherPol_Only_T1b", list(split = split_label)),
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + nonnbr_kern_matchpol |
                    State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                  data = df, cluster = ~State), "XP5_SameVsMatchedOtherPol_T1b", list(split = split_label)),
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + nonnbr_kern_matchpol |
                    State + Policy^Year^ideol_q5_lag1,
                  data = df, cluster = ~State), "XP6_SameVsMatchedOtherPol_PolYrQ5", list(split = split_label)),
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + nonnbr_kern_matchpol |
                    State^Year + Policy^Year + Policy^ideol_q5_lag1,
                  data = df, cluster = ~State), "XP7_SameVsMatchedOtherPol_StateYr", list(split = split_label))
  )
}

ce_xp_res <- bind_rows(
  run_cult_econ_crosspol(eha_disc38, "Discovery_Exact_38st_7016"),
  run_cult_econ_crosspol(eha_full48, "Full_48st_7020")
)
write.csv(ce_xp_res, file.path(out_dir, "kill_w3_04_cult_econ_crosspol.csv"), row.names = FALSE)
print(as.data.frame(
  ce_xp_res %>%
    filter(split == "Full_48st_7020") %>%
    select(model, term, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
))

# ==============================================================================
# PART 3: FORMAL ERA SHIFT & NATIONALIZATION TESTS
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 3: ERA SHIFT TESTS (1970-1999 vs 2000-2007 vs 2008-2016 vs 2017-2020)\n")
cat("==============================================================================\n")

run_era_tests <- function(df, split_label) {
  bind_rows(
    # 4 Eras (or 3 eras in Discovery) under T1b FE
    tidy_fe(feols(adopt ~ i(era4, nbr_share_lag1) + i(era4, nonnbr_kern_lag1) |
                    State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                  data = df, cluster = ~State), "Era4_T1b", list(split = split_label)),
    # 4 Eras under Manski Policy^Year^ideol_q5 FE
    tidy_fe(feols(adopt ~ i(era4, nbr_share_lag1) + i(era4, nonnbr_kern_lag1) |
                    State + Policy^Year^ideol_q5_lag1,
                  data = df, cluster = ~State), "Era4_PolYrQ5", list(split = split_label)),
    # 4 Eras under Manski PolicyYear quadratic slopes
    tidy_fe(feols(adopt ~ i(era4, nbr_share_lag1) + i(era4, nonnbr_kern_lag1) |
                    State + Policy^Year + PolicyYear[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq],
                  data = df, cluster = ~State), "Era4_PolYrQuad", list(split = split_label)),
    # Formal Post-2000 interaction (without Post2000 x ideology controls, as in Discovery)
    tidy_fe(feols(adopt ~ nbr_share_lag1 * post2000 + nonnbr_kern_lag1 * post2000 |
                    State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                  data = df, cluster = ~State), "Post2000_T1b", list(split = split_label)),
    # Formal Post-2000 interaction WITH Post2000 x Policy^ideol_q5 (allowing ideology slope to shift post-2000!)
    tidy_fe(feols(adopt ~ nbr_share_lag1 * post2000 + nonnbr_kern_lag1 * post2000 |
                    State + Policy^Year + Policy^post2000^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1],
                  data = df, cluster = ~State), "Post2000_T1b_ShiftIdeol", list(split = split_label)),
    # Formal Post-2000 interaction under Manski Policy^Year^ideol_q5 FE
    tidy_fe(feols(adopt ~ nbr_share_lag1 * post2000 + nonnbr_kern_lag1 * post2000 |
                    State + Policy^Year^ideol_q5_lag1,
                  data = df, cluster = ~State), "Post2000_PolYrQ5", list(split = split_label)),
    # Formal Post-2008 interaction under T1b and PolYrQ5
    tidy_fe(feols(adopt ~ nbr_share_lag1 * post2008 + nonnbr_kern_lag1 * post2008 |
                    State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                  data = df, cluster = ~State), "Post2008_T1b", list(split = split_label)),
    tidy_fe(feols(adopt ~ nbr_share_lag1 * post2008 + nonnbr_kern_lag1 * post2008 |
                    State + Policy^Year^ideol_q5_lag1,
                  data = df, cluster = ~State), "Post2008_PolYrQ5", list(split = split_label)),
    # Linear Year trend interaction
    tidy_fe(feols(adopt ~ nbr_share_lag1 * yr_scaled + nonnbr_kern_lag1 * yr_scaled |
                    State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                  data = df, cluster = ~State), "LinTrend_T1b", list(split = split_label)),
    tidy_fe(feols(adopt ~ nbr_share_lag1 * yr_scaled + nonnbr_kern_lag1 * yr_scaled |
                    State + Policy^Year^ideol_q5_lag1,
                  data = df, cluster = ~State), "LinTrend_PolYrQ5", list(split = split_label))
  )
}

era_res <- bind_rows(
  run_era_tests(eha_disc38,    "Discovery_Exact_38st_7016"),
  run_era_tests(eha_holdA_9st, "HoldoutA_9st_7020"),
  run_era_tests(eha_full48,    "Full_48st_7020")
)
write.csv(era_res, file.path(out_dir, "kill_w3_05_era_shifts.csv"), row.names = FALSE)
print(as.data.frame(
  era_res %>%
    filter(split == "Full_48st_7020", grepl("nbr|nonnbr", term)) %>%
    select(model, term, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
))

# ==============================================================================
# PART 4: CLAIM W3b KILL-TESTS (ALIGNED vs OPPOSITE NEIGHBORS + FORMAL DIFF TEST)
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 4: CLAIM W3b — ALIGNED vs OPPOSITE NEIGHBORS & FORMAL DIFFERENCE TESTS\n")
cat("==============================================================================\n")

run_w3b_ideol <- function(df, split_label) {
  specs <- list(
    W3b_1_Base_PolYr = adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 + mass_cult_lag1 + mass_econ_lag1 |
      State + Policy^Year,
    W3b_2_DiscH7_PolSlopes = adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 |
      State + Policy^Year + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1, policy_econ_lag1],
    W3b_3_DiscT1b_PolQ5Quad = adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 |
      State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
    W3b_4_PolRegYr = adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 + mass_cult_lag1 + mass_econ_lag1 |
      State + Policy^CensusRegion^Year,
    W3b_5_PolYrQ5 = adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 |
      State + Policy^Year^ideol_q5_lag1,
    W3b_6_PolRegYr_Plus_PolYrQ5 = adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 |
      State + Policy^CensusRegion^Year + Policy^Year^ideol_q5_lag1,
    W3b_7_PolYrQuad = adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 |
      State + Policy^Year + PolicyYear[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq],
    W3b_8_NoNonNbr_PolYrQ5 = adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp |
      State + Policy^Year^ideol_q5_lag1,
    W3b_9_StateYr_PolYrQ5 = adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 |
      State^Year + Policy^Year^ideol_q5_lag1
  )
  
  res_diff <- imap_dfr(specs, function(fml, nm) {
    m <- tryCatch(feols(fml, data = df, cluster = ~State), error = function(e) NULL)
    wald_diff(m, "nbr_same_contrib", "nbr_opp_contrib", nm, list(split = split_label, type = "Ideological_Contrib"))
  })
  
  # Also Conditional Shares (states with >=1 same-side AND >=1 opp-side neighbor)
  df_both <- df %>% filter(!is.na(nbr_same_cond_share) & !is.na(nbr_opp_cond_share))
  specs_cond <- list(
    W3b_Cond_T1b = adopt ~ nbr_same_cond_share + nbr_opp_cond_share + nonnbr_kern_lag1 |
      State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
    W3b_Cond_PolRegYr = adopt ~ nbr_same_cond_share + nbr_opp_cond_share + nonnbr_kern_lag1 + mass_cult_lag1 + mass_econ_lag1 |
      State + Policy^CensusRegion^Year,
    W3b_Cond_PolYrQ5 = adopt ~ nbr_same_cond_share + nbr_opp_cond_share + nonnbr_kern_lag1 |
      State + Policy^Year^ideol_q5_lag1
  )
  res_cond <- imap_dfr(specs_cond, function(fml, nm) {
    m <- tryCatch(feols(fml, data = df_both, cluster = ~State), error = function(e) NULL)
    wald_diff(m, "nbr_same_cond_share", "nbr_opp_cond_share", nm, list(split = split_label, type = "Ideological_CondShare"))
  })
  bind_rows(res_diff, res_cond)
}

run_w3b_party <- function(df, split_label) {
  specs <- list(
    W3b_Party_1_Base = adopt ~ nbr_sameparty_contrib + nbr_diffparty_contrib + nbr_sameparty_comp + nonnbr_kern_sm_lag1 +
      Ideology_lag1 + UnifiedRep_lag1 + UnifiedDem_lag1 + log_RealGDP_pc | State + Policy^Year,
    W3b_Party_2_PolQ5 = adopt ~ nbr_sameparty_contrib + nbr_diffparty_contrib + nbr_sameparty_comp + nonnbr_kern_sm_lag1 +
      Ideology_lag1 + UnifiedRep_lag1 + UnifiedDem_lag1 + log_RealGDP_pc | State + Policy^Year + Policy^ideol_q5_lag1,
    W3b_Party_3_PolRegYr = adopt ~ nbr_sameparty_contrib + nbr_diffparty_contrib + nbr_sameparty_comp + nonnbr_kern_sm_lag1 +
      Ideology_lag1 + UnifiedRep_lag1 + UnifiedDem_lag1 + log_RealGDP_pc | State + Policy^CensusRegion^Year,
    W3b_Party_4_PolYrQ5 = adopt ~ nbr_sameparty_contrib + nbr_diffparty_contrib + nbr_sameparty_comp + nonnbr_kern_sm_lag1 +
      Ideology_lag1 + UnifiedRep_lag1 + UnifiedDem_lag1 + log_RealGDP_pc | State + Policy^Year^ideol_q5_lag1,
    W3b_Party_5_PolRegYr_PolYrQ5 = adopt ~ nbr_sameparty_contrib + nbr_diffparty_contrib + nbr_sameparty_comp + nonnbr_kern_sm_lag1 +
      Ideology_lag1 + UnifiedRep_lag1 + UnifiedDem_lag1 + log_RealGDP_pc | State + Policy^CensusRegion^Year + Policy^Year^ideol_q5_lag1
  )
  imap_dfr(specs, function(fml, nm) {
    m <- tryCatch(feols(fml, data = df, cluster = ~State), error = function(e) NULL)
    wald_diff(m, "nbr_sameparty_contrib", "nbr_diffparty_contrib", nm, list(split = split_label, type = "Partisan_1999_2020"))
  })
}

w3b_res <- bind_rows(
  run_w3b_ideol(eha_disc38,    "Discovery_Exact_38st_7016"),
  run_w3b_ideol(eha_holdA_9st, "HoldoutA_9st_7020"),
  run_w3b_ideol(eha_holdB_48st,"HoldoutB_48st_1720"),
  run_w3b_ideol(eha_full48,    "Full_48st_7020"),
  run_w3b_party(eha_sm_disc38, "Discovery_SM_38st_9916"),
  run_w3b_party(eha_sm_full48, "Full_SM_48st_9920")
)
write.csv(w3b_res, file.path(out_dir, "kill_w3_06_w3b_aligned_borders.csv"), row.names = FALSE)
print(as.data.frame(
  w3b_res %>%
    select(split, model, est1, t1, p1, est2, t2, p2, diff, t_diff, p_diff, n) %>%
    mutate(across(where(is.numeric), ~round(.x, 4)))
))

# ==============================================================================
# PART 5: HARDER FALSIFICATIONS — LEADS, 2-WAY CLUSTER, LOGIT, LOSO/LOPO/LORO, RI, SENSEMAKR
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 5A: MULTI-LEAD PLACEBOS (t+1, t+2, t+3)\n")
cat("==============================================================================\n")

run_leads <- function(df, max_yr_lead, split_label) {
  d_sub <- df %>% filter(Year <= max_yr_lead)
  bind_rows(
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + nonnbr_kern_nl1 + nonnbr_kern_nl2 + nonnbr_kern_nl3 |
                    State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                  data = d_sub, cluster = ~State), "Leads_Kern_T1b", list(split = split_label)),
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + nbr_nl1 + nbr_nl2 + nbr_nl3 + nonnbr_kern_nl1 + nonnbr_kern_nl2 + nonnbr_kern_nl3 |
                    State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                  data = d_sub, cluster = ~State), "Leads_Both_T1b", list(split = split_label)),
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + nonnbr_kern_nl1 + nonnbr_kern_nl2 + nonnbr_kern_nl3 |
                    State + Policy^Year^ideol_q5_lag1,
                  data = d_sub, cluster = ~State), "Leads_Kern_PolYrQ5", list(split = split_label)),
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + nonnbr_kern_nl1 + nonnbr_kern_nl2 + nonnbr_kern_nl3 |
                    State + Policy^Year + PolicyYear[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq],
                  data = d_sub, cluster = ~State), "Leads_Kern_PolYrQuad", list(split = split_label)),
    tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_nl1 |
                    State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                  data = d_sub, cluster = ~State), "Lead1_Only_T1b", list(split = split_label))
  )
}

leads_res <- bind_rows(
  run_leads(eha_disc38,    2013, "Discovery_Exact_38st_7013"),
  run_leads(eha_holdA_9st, 2017, "HoldoutA_9st_7017"),
  run_leads(eha_full48,    2017, "Full_48st_7017"),
  run_leads(eha_full50 %>% mutate(nbr_share_lag1 = replace_na(nbr_share_lag1, 0)), 2017, "Full_50st_7017_ZeroNbrAKHI")
)
write.csv(leads_res, file.path(out_dir, "kill_w3_07_leads.csv"), row.names = FALSE)
print(as.data.frame(
  leads_res %>%
    filter(split %in% c("Discovery_Exact_38st_7013", "Full_48st_7017")) %>%
    select(split, model, term, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
))

# 5B: Two-way Clustering + Logit EHA -------------------------------------------
cat("\n==============================================================================\n")
cat("PART 5B: TWO-WAY CLUSTERING & LOGIT EHA (FULL 48 STATES)\n")
cat("==============================================================================\n")

m_full_t1b   <- feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
                        State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                      data = eha_full48, cluster = ~State)
m_full_q5    <- feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 | State + Policy^Year^ideol_q5_lag1,
                      data = eha_full48, cluster = ~State)
m_full_quad  <- feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
                        State + Policy^Year + PolicyYear[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq],
                      data = eha_full48, cluster = ~State)
m_full_w3b_t1b <- feols(adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 |
                          State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                        data = eha_full48, cluster = ~State)
m_full_w3b_q5  <- feols(adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 |
                          State + Policy^Year^ideol_q5_lag1,
                        data = eha_full48, cluster = ~State)

vcov_specs <- list(
  State = ~State,
  State_PolYr = ~State + Policy^Year,
  State_Year = ~State + Year,
  State_Policy = ~State + Policy
)

twoway_res <- bind_rows(
  imap_dfr(vcov_specs, function(vc, vnm) tidy_fe(summary(m_full_t1b, cluster = vc), "Full48_T1b", list(vcov = vnm))),
  imap_dfr(vcov_specs, function(vc, vnm) tidy_fe(summary(m_full_q5, cluster = vc), "Full48_PolYrQ5", list(vcov = vnm))),
  imap_dfr(vcov_specs, function(vc, vnm) tidy_fe(summary(m_full_quad, cluster = vc), "Full48_PolYrQuad", list(vcov = vnm))),
  imap_dfr(vcov_specs, function(vc, vnm) tidy_fe(summary(m_full_w3b_t1b, cluster = vc), "Full48_W3b_T1b", list(vcov = vnm))),
  imap_dfr(vcov_specs, function(vc, vnm) tidy_fe(summary(m_full_w3b_q5, cluster = vc), "Full48_W3b_PolYrQ5", list(vcov = vnm)))
)
write.csv(twoway_res, file.path(out_dir, "kill_w3_08_twoway_cluster.csv"), row.names = FALSE)
print(as.data.frame(
  twoway_res %>%
    select(model, vcov, term, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
))

# Logit EHA (feglm) across splits and FE specs
cat("\n--- LOGIT EHA (feglm) ---\n")
logit_res <- bind_rows(
  tidy_fe(tryCatch(feglm(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + mass_cult_lag1 + mass_econ_lag1 + policy_soc_lag1 | State + Policy^Year,
                         family = binomial("logit"), data = eha_disc38, cluster = ~State), error = function(e) NULL),
          "Logit_Base", list(split = "Discovery_Exact_38st")),
  tidy_fe(tryCatch(feglm(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + mass_cult_lag1 + mass_econ_lag1 + policy_soc_lag1 | State + Policy^Year,
                         family = binomial("logit"), data = eha_holdA_9st, cluster = ~State), error = function(e) NULL),
          "Logit_Base", list(split = "HoldoutA_9st")),
  tidy_fe(tryCatch(feglm(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + mass_cult_lag1 + mass_econ_lag1 + policy_soc_lag1 | State + Policy^Year,
                         family = binomial("logit"), data = eha_full48, cluster = ~State), error = function(e) NULL),
          "Logit_Base", list(split = "Full_48st")),
  tidy_fe(tryCatch(feglm(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + mass_cult_lag1 + mass_cult_sq + mass_econ_lag1 + mass_econ_sq + policy_soc_lag1 | State + Policy^Year + Policy^ideol_q5_lag1,
                         family = binomial("logit"), data = eha_full48, cluster = ~State), error = function(e) NULL),
          "Logit_PolQ5", list(split = "Full_48st")),
  tidy_fe(tryCatch(feglm(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 | State + Policy^Year^ideol_q5_lag1,
                         family = binomial("logit"), data = eha_full48, cluster = ~State), error = function(e) NULL),
          "Logit_Manski_PolYrQ5", list(split = "Full_48st")),
  tidy_fe(tryCatch(feglm(adopt ~ nbr_share_lag1 + nonnbr_fix80_lag1 + mass_cult_lag1 + mass_econ_lag1 + policy_soc_lag1 | State + Policy^Year + Policy^ideol_q5_lag1,
                         family = binomial("logit"), data = eha_full48, cluster = ~State), error = function(e) NULL),
          "Logit_Fix80_PolQ5", list(split = "Full_48st")),
  tidy_fe(tryCatch(feglm(adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 + mass_cult_lag1 + mass_econ_lag1 + policy_soc_lag1 | State + Policy^Year,
                         family = binomial("logit"), data = eha_full48, cluster = ~State), error = function(e) NULL),
          "Logit_W3b_Base", list(split = "Full_48st")),
  tidy_fe(tryCatch(feglm(adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 | State + Policy^Year^ideol_q5_lag1,
                         family = binomial("logit"), data = eha_full48, cluster = ~State), error = function(e) NULL),
          "Logit_W3b_PolYrQ5", list(split = "Full_48st"))
)
write.csv(logit_res, file.path(out_dir, "kill_w3_09_logit_eha.csv"), row.names = FALSE)
print(as.data.frame(
  logit_res %>%
    filter(grepl("nbr|nonnbr", term)) %>%
    select(split, model, term, est, se, t, p, n) %>%
    mutate(across(c(est, se, t, p), ~round(.x, 4)))
))

# 5C: LOSO (48/50 States), LOPO (22 Policies), LORO (4 Regions) ----------------
cat("\n==============================================================================\n")
cat("PART 5C: LOSO (48/50 STATES), LOPO (22 POLICIES), LORO (4 REGIONS)\n")
cat("==============================================================================\n")

st48 <- sort(unique(eha_full48$State))
st50 <- sort(unique(eha_full50$State))
pols <- sort(unique(eha_full48$Policy))
regs <- sort(unique(eha_full48$CensusRegion))

loso48 <- map_dfr(st48, function(s) {
  d <- eha_full48 %>% filter(State != s)
  c1 <- coeftable(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
                          State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                        data = d, cluster = ~State))["nonnbr_kern_lag1", ]
  c2 <- coeftable(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 | State + Policy^Year^ideol_q5_lag1,
                        data = d, cluster = ~State))["nonnbr_kern_lag1", ]
  m3 <- feols(adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 |
                State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
              data = d, cluster = ~State)
  w3 <- wald_diff(m3, "nbr_same_contrib", "nbr_opp_contrib")
  tibble(dim = "LOSO_48st", dropped = s,
         b_t1b = c1[1], t_t1b = c1[3], p_t1b = c1[4],
         b_q5  = c2[1], t_q5  = c2[3], p_q5  = c2[4],
         w3b_diff = w3$diff, w3b_t_diff = w3$t_diff, w3b_p_diff = w3$p_diff)
})

loso50 <- map_dfr(st50, function(s) {
  d <- eha_full50 %>% filter(State != s)
  c1 <- coeftable(feols(adopt ~ nonnbr_kern_lag1 |
                          State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                        data = d, cluster = ~State))["nonnbr_kern_lag1", ]
  c2 <- coeftable(feols(adopt ~ nonnbr_kern_lag1 | State + Policy^Year^ideol_q5_lag1,
                        data = d, cluster = ~State))["nonnbr_kern_lag1", ]
  tibble(dim = "LOSO_50st_NoNbr", dropped = s,
         b_t1b = c1[1], t_t1b = c1[3], p_t1b = c1[4],
         b_q5  = c2[1], t_q5  = c2[3], p_q5  = c2[4],
         w3b_diff = NA_real_, w3b_t_diff = NA_real_, w3b_p_diff = NA_real_)
})

lopo22 <- map_dfr(pols, function(pp) {
  d <- eha_full48 %>% filter(Policy != pp)
  c1 <- coeftable(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
                          State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                        data = d, cluster = ~State))["nonnbr_kern_lag1", ]
  c2 <- coeftable(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 | State + Policy^Year^ideol_q5_lag1,
                        data = d, cluster = ~State))["nonnbr_kern_lag1", ]
  m3 <- feols(adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 |
                State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
              data = d, cluster = ~State)
  w3 <- wald_diff(m3, "nbr_same_contrib", "nbr_opp_contrib")
  tibble(dim = "LOPO_22pol", dropped = pp,
         b_t1b = c1[1], t_t1b = c1[3], p_t1b = c1[4],
         b_q5  = c2[1], t_q5  = c2[3], p_q5  = c2[4],
         w3b_diff = w3$diff, w3b_t_diff = w3$t_diff, w3b_p_diff = w3$p_diff)
})

loro4 <- map_dfr(regs, function(rg) {
  d <- eha_full48 %>% filter(CensusRegion != rg)
  c1 <- coeftable(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
                          State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                        data = d, cluster = ~State))["nonnbr_kern_lag1", ]
  c2 <- coeftable(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 | State + Policy^Year^ideol_q5_lag1,
                        data = d, cluster = ~State))["nonnbr_kern_lag1", ]
  m3 <- feols(adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 |
                State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
              data = d, cluster = ~State)
  w3 <- wald_diff(m3, "nbr_same_contrib", "nbr_opp_contrib")
  tibble(dim = "LORO_4reg", dropped = rg,
         b_t1b = c1[1], t_t1b = c1[3], p_t1b = c1[4],
         b_q5  = c2[1], t_q5  = c2[3], p_q5  = c2[4],
         w3b_diff = w3$diff, w3b_t_diff = w3$t_diff, w3b_p_diff = w3$p_diff)
})

loo_all <- bind_rows(loso48, loso50, lopo22, loro4)
write.csv(loo_all, file.path(out_dir, "kill_w3_10_loso_lopo_loro.csv"), row.names = FALSE)

loo_summary <- loo_all %>%
  group_by(dim) %>%
  summarise(
    n_units = n(),
    t1b_min_b = min(b_t1b), t1b_max_b = max(b_t1b),
    t1b_min_t = min(t_t1b), t1b_worst = dropped[which.min(t_t1b)],
    t1b_share_p05 = mean(p_t1b < 0.05),
    q5_min_b = min(b_q5), q5_max_b = max(b_q5),
    q5_min_t = min(t_q5), q5_worst = dropped[which.min(t_q5)],
    q5_share_p05 = mean(p_q5 < 0.05),
    w3b_min_diff = suppressWarnings(min(w3b_diff, na.rm = TRUE)),
    w3b_share_p05 = mean(w3b_p_diff < 0.05, na.rm = TRUE),
    .groups = "drop"
  )
print(as.data.frame(loo_summary %>% mutate(across(where(is.numeric), ~round(.x, 4)))))
cat("\nLORO_4reg details:\n")
print(as.data.frame(loro4 %>% mutate(across(where(is.numeric), ~round(.x, 4)))))

# 5D: B = 500 State-Network Permutation RI (Full 48 States: T1b AND PolYrQ5) ---
cat("\n==============================================================================\n")
cat("PART 5D: B = 500 STATE-NETWORK PERMUTATION RI (FULL 48 STATES)\n")
cat("==============================================================================\n")

set.seed(20261225)
B <- 500
obs_t1b_ct <- coeftable(m_full_t1b)
obs_q5_ct  <- coeftable(m_full_q5)

# Fast state-network permutation using exact integer matching on (PermState, Year, Policy)
# First build complete lookup across all 48 states for every (Policy, Year) in eha_full48
# Note: in a permutation, PermState might already have adopted (not in risk set), so we pull
# peer exposures from the FULL state-year-policy exposure grid (computed for ALL 48 states, not just risk set)!
# Let's build the full 48-state exposure lookup cleanly so NO rows drop during permutation!
b48 <- borders_all %>% filter(State1 %in% st48 & State2 %in% st48)
adj48 <- bind_rows(b48 %>% transmute(State = State1, Peer = State2, is_nbr = 1L),
                   b48 %>% transmute(State = State2, Peer = State1, is_nbr = 1L))
cw50 <- cw_all %>%
  arrange(State, Year) %>%
  group_by(Year) %>%
  mutate(mass_comp_z = (as.numeric(scale(mass_cult_con_est)) + as.numeric(scale(mass_econ_con_est))) / 2) %>%
  ungroup() %>%
  group_by(State) %>%
  mutate(mass_comp_z_lag1 = lag(mass_comp_z, 1)) %>%
  ungroup()

all_pairs50 <- expand_grid(State = all50, Peer = all50) %>%
  filter(State != Peer) %>%
  left_join(bind_rows(borders_all %>% transmute(State = State1, Peer = State2, is_nbr = 1L),
                      borders_all %>% transmute(State = State2, Peer = State1, is_nbr = 1L)),
            by = c("State", "Peer")) %>%
  mutate(is_nbr = replace_na(is_nbr, 0L))

# Precompute complete exposure table for all 48 border states x active (Policy, Year)
pnet50 <- lapply(1970:2020, function(yr) {
  sub_cw <- cw50 %>% filter(Year == yr) %>% select(State, mass_comp_z_lag1)
  all_pairs50 %>%
    filter(State %in% st48) %>%
    left_join(sub_cw, by = "State") %>%
    left_join(sub_cw, by = c("Peer" = "State"), suffix = c("_s", "_p")) %>%
    mutate(d = abs(mass_comp_z_lag1_s - mass_comp_z_lag1_p)) %>%
    group_by(State) %>%
    mutate(w_kern = if_else(is_nbr == 0L, exp(-0.5 * (d / 0.5)^2), 0)) %>%
    mutate(w_kern = w_kern / sum(w_kern, na.rm = TRUE)) %>%
    ungroup() %>%
    select(State, Peer, is_nbr, w_kern)
})
names(pnet50) <- as.character(1970:2020)

full_exp_lookup <- bind_rows(lapply(pol22, function(pcol) {
  df_p <- pol_all %>% select(State, Year, val = all_of(pcol)) %>% filter(!is.na(val)) %>%
    arrange(State, Year) %>% mutate(adopted = as.integer(val > 0)) %>%
    group_by(State) %>% mutate(adopted_lag1 = lag(adopted, 1)) %>% ungroup()
  yrs_p <- sort(unique(df_p$Year[df_p$Year >= 1970 & !is.na(df_p$adopted_lag1)]))
  bind_rows(lapply(yrs_p, function(yr) {
    sub_y <- df_p %>% filter(Year == yr)
    if (sum(sub_y$adopted_lag1 == 1, na.rm = TRUE) == 0) return(NULL)
    pnet50[[as.character(yr)]] %>%
      inner_join(sub_y %>% select(Peer = State, p_lag1 = adopted_lag1), by = "Peer") %>%
      group_by(State) %>%
      summarise(
        nbr_p = sum(is_nbr * p_lag1) / sum(is_nbr),
        kern_p = sum(w_kern * p_lag1),
        .groups = "drop"
      ) %>%
      mutate(Year = yr, Policy = pcol)
  }))
}))

# Index lookup in matrix form for ultra-fast B=500 RI (zero join overhead in loop!)
eha_ri_base <- eha_full48 %>%
  mutate(py_key = paste0(Policy, "_", Year))
py_levels <- unique(eha_ri_base$py_key)
st_idx_map <- setNames(seq_along(st48), st48)
py_idx_map <- setNames(seq_along(py_levels), py_levels)

mat_nbr  <- matrix(NA_real_, nrow = length(st48), ncol = length(py_levels))
mat_kern <- matrix(NA_real_, nrow = length(st48), ncol = length(py_levels))
lk_sub <- full_exp_lookup %>%
  mutate(py_key = paste0(Policy, "_", Year)) %>%
  filter(py_key %in% py_levels, State %in% st48)
r_i <- st_idx_map[lk_sub$State]
c_i <- py_idx_map[lk_sub$py_key]
mat_nbr[cbind(r_i, c_i)]  <- lk_sub$nbr_p
mat_kern[cbind(r_i, c_i)] <- lk_sub$kern_p

obs_s_idx  <- st_idx_map[eha_ri_base$State]
obs_py_idx <- py_idx_map[eha_ri_base$py_key]

# Sanity check: identity permutation must match eha_full48 to 1e-12!
stopifnot(max(abs(mat_kern[cbind(obs_s_idx, obs_py_idx)] - eha_ri_base$nonnbr_kern_lag1)) < 1e-12)
stopifnot(max(abs(mat_nbr[cbind(obs_s_idx, obs_py_idx)]  - eha_ri_base$nbr_share_lag1)) < 1e-12)

ri_mat <- matrix(NA_real_, nrow = B, ncol = 8,
                 dimnames = list(NULL, c("t1b_b_nbr", "t1b_t_nbr", "t1b_b_kern", "t1b_t_kern",
                                         "q5_b_nbr", "q5_t_nbr", "q5_b_kern", "q5_t_kern")))

# Pre-create lightweight data frame for RI loop
ri_df_work <- eha_ri_base %>%
  select(State, Year, Policy, adopt, ideol_q5_lag1, mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1)

for (r in 1:B) {
  perm_st <- sample.int(length(st48))
  p_s_idx <- perm_st[obs_s_idx]
  ri_df_work$nbr_share_lag1   <- mat_nbr[cbind(p_s_idx, obs_py_idx)]
  ri_df_work$nonnbr_kern_lag1 <- mat_kern[cbind(p_s_idx, obs_py_idx)]
  
  m1 <- feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
                State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
              data = ri_df_work, cluster = ~State)
  m2 <- feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 | State + Policy^Year^ideol_q5_lag1,
              data = ri_df_work, cluster = ~State)
  ct1 <- coeftable(m1); ct2 <- coeftable(m2)
  ri_mat[r, ] <- c(ct1["nbr_share_lag1", 1], ct1["nbr_share_lag1", 3],
                   ct1["nonnbr_kern_lag1", 1], ct1["nonnbr_kern_lag1", 3],
                   ct2["nbr_share_lag1", 1], ct2["nbr_share_lag1", 3],
                   ct2["nonnbr_kern_lag1", 1], ct2["nonnbr_kern_lag1", 3])
}

ri_tbl <- as_tibble(ri_mat)
ri_summary <- tibble(
  spec = c("Full48_T1b_nbr", "Full48_T1b_kern", "Full48_PolYrQ5_nbr", "Full48_PolYrQ5_kern"),
  obs_b = c(obs_t1b_ct["nbr_share_lag1", 1], obs_t1b_ct["nonnbr_kern_lag1", 1],
            obs_q5_ct["nbr_share_lag1", 1],  obs_q5_ct["nonnbr_kern_lag1", 1]),
  obs_t = c(obs_t1b_ct["nbr_share_lag1", 3], obs_t1b_ct["nonnbr_kern_lag1", 3],
            obs_q5_ct["nbr_share_lag1", 3],  obs_q5_ct["nonnbr_kern_lag1", 3]),
  ri_p_two_sided_t = c(
    mean(abs(ri_tbl$t1b_t_nbr) >= abs(obs_t1b_ct["nbr_share_lag1", 3])),
    mean(abs(ri_tbl$t1b_t_kern) >= abs(obs_t1b_ct["nonnbr_kern_lag1", 3])),
    mean(abs(ri_tbl$q5_t_nbr) >= abs(obs_q5_ct["nbr_share_lag1", 3])),
    mean(abs(ri_tbl$q5_t_kern) >= abs(obs_q5_ct["nonnbr_kern_lag1", 3]))
  ),
  ri_p_two_sided_b = c(
    mean(abs(ri_tbl$t1b_b_nbr) >= abs(obs_t1b_ct["nbr_share_lag1", 1])),
    mean(abs(ri_tbl$t1b_b_kern) >= abs(obs_t1b_ct["nonnbr_kern_lag1", 1])),
    mean(abs(ri_tbl$q5_b_nbr) >= abs(obs_q5_ct["nbr_share_lag1", 1])),
    mean(abs(ri_tbl$q5_b_kern) >= abs(obs_q5_ct["nonnbr_kern_lag1", 1]))
  ),
  ri_null_sd_b = c(sd(ri_tbl$t1b_b_nbr), sd(ri_tbl$t1b_b_kern), sd(ri_tbl$q5_b_nbr), sd(ri_tbl$q5_b_kern)),
  B = B
)
write.csv(ri_summary, file.path(out_dir, "kill_w3_11_ri_perm500.csv"), row.names = FALSE)
print(as.data.frame(ri_summary %>% mutate(across(where(is.numeric), ~round(.x, 4)))))

# 5E: sensemakr Sensitivity Analysis (RV_q, RV_qa, partial R2) -----------------
cat("\n==============================================================================\n")
cat("PART 5E: SENSEMAKR SENSITIVITY ANALYSIS (FULL 48 STATES)\n")
cat("==============================================================================\n")

compute_sensemakr_fwl <- function(mod_fe, df, treat_var, label, alpha = 0.05) {
  ct <- coeftable(mod_fe)[treat_var, ]
  t_val <- as.numeric(ct[3])
  dof   <- as.numeric(degrees_freedom(mod_fe, type = "t")) # clustered dof = G - 1
  dof_r <- as.numeric(degrees_freedom(mod_fe, type = "resid"))
  # sensemakr formulas use exact t_value and dof (using conservative cluster dof = G - 1 AND residual dof!)
  r2_cl  <- partial_r2(t_statistic = t_val, dof = dof)
  rvq_cl <- robustness_value(t_statistic = t_val, dof = dof, q = 1)
  rvqa_cl<- robustness_value(t_statistic = t_val, dof = dof, q = 1, alpha = alpha)
  rvq_rd <- robustness_value(t_statistic = t_val, dof = dof_r, q = 1)
  rvqa_rd<- robustness_value(t_statistic = t_val, dof = dof_r, q = 1, alpha = alpha)
  tibble(
    model = label, term = treat_var,
    est = as.numeric(ct[1]), se = as.numeric(ct[2]), t = t_val, p = as.numeric(ct[4]),
    dof_cluster = dof, dof_resid = dof_r,
    partial_r2_cluster = r2_cl,
    RV_q_cluster = rvq_cl, RV_qa_cluster = rvqa_cl,
    RV_q_resid = rvq_rd,   RV_qa_resid = rvqa_rd
  )
}

sm_res <- bind_rows(
  compute_sensemakr_fwl(m_full_t1b,     eha_full48, "nonnbr_kern_lag1", "Full48_W3a_T1b"),
  compute_sensemakr_fwl(m_full_t1b,     eha_full48, "nbr_share_lag1",   "Full48_W3a_T1b"),
  compute_sensemakr_fwl(m_full_q5,      eha_full48, "nonnbr_kern_lag1", "Full48_W3a_Manski_PolYrQ5"),
  compute_sensemakr_fwl(m_full_quad,    eha_full48, "nonnbr_kern_lag1", "Full48_W3a_Manski_PolYrQuad"),
  compute_sensemakr_fwl(m_full_w3b_t1b, eha_full48, "nbr_same_contrib", "Full48_W3b_T1b"),
  compute_sensemakr_fwl(m_full_w3b_q5,  eha_full48, "nbr_same_contrib", "Full48_W3b_PolYrQ5")
)
write.csv(sm_res, file.path(out_dir, "kill_w3_12_sensemakr.csv"), row.names = FALSE)
print(as.data.frame(sm_res %>% mutate(across(where(is.numeric), ~round(.x, 4)))))

cat(sprintf("\nALL KILL-TESTS COMPLETE in %.1f seconds.\n", proc.time()[3] - t0))
