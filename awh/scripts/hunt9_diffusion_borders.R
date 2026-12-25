#!/usr/bin/env Rscript
# ==============================================================================
# Wave-2 Hunter 9: Spatial Policy Diffusion & Contiguous Border-Pairs Design
# STRICT HOLDOUT ISOLATION:
#   - ONLY the 40 discovery states and Year <= 2016 appear on LHS or RHS!
#   - Peer / neighbor means computed strictly among discovery states.
#   - Contiguous border pairs restricted strictly to discovery-discovery pairs (72 pairs).
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
  library(fixest)
})

options(scipen = 999, width = 160)
setFixest_notes(FALSE)

repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
cache_dir <- file.path(repo_root, "awh/data_cache")
out_dir   <- file.path(repo_root, "awh/outputs")

# 0. Load holdout split and verify strict discovery sets -----------------------
holdout <- read.csv(file.path(repo_root, "awh/logs/holdout_split.csv"), stringsAsFactors = FALSE)
disc_states <- sort(holdout$State[!holdout$holdout_state])
hold_states <- sort(holdout$State[holdout$holdout_state])
stopifnot(length(disc_states) == 40, length(hold_states) == 10)

borders_all <- read.csv(file.path(cache_dir, "state_borders.csv"), stringsAsFactors = FALSE)
b_disc <- borders_all %>% filter(State1 %in% disc_states & State2 %in% disc_states)
stopifnot(nrow(b_disc) == 72)

# Directed adjacency list (discovery-only)
adj_disc <- bind_rows(
  b_disc %>% transmute(State = State1, Neighbor = State2, PairID),
  b_disc %>% transmute(State = State2, Neighbor = State1, PairID)
)
deg_tbl <- adj_disc %>% count(State, name = "n_nbrs")
border_states <- sort(unique(adj_disc$State)) # 38 states (AK and ME have 0 discovery neighbors)

# Load master_panel_v2 (strict discovery subset)
p <- readRDS(file.path(cache_dir, "master_panel_v2.rds")) %>%
  filter(in_discovery == TRUE) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    RPS_binding_lag1 = lag(RPS_binding, 1),
    EERS_target_lag1 = lag(EERS_target, 1),
    Pol_MandateCount_lag1 = lag(Pol_MandateCount, 1),
    Pol_IncentiveEffCount_lag1 = lag(Pol_IncentiveEffCount, 1),
    GasTax_lag1 = lag(GasTax, 1),
    UtilityDereg_lag1 = lag(UtilityDereg, 1),
    LegControl_lag1 = lag(LegControl, 1),
    d_RPS_binding = RPS_binding - RPS_binding_lag1,
    d_EERS_target = EERS_target - EERS_target_lag1,
    log_Elec_CO2_pc = log(Elec_CO2_pc),
    log_NonElec_CO2_pc = log(NonElec_CO2_pc),
    log_RealGDP_pc = log(RealGDPPerCapita_2012USD),
    log_Gen_Total_MWh = log(Gen_Total_MWh)
  ) %>%
  ungroup()
stopifnot(all(p$State %in% disc_states), max(p$Year) <= 2016, nrow(p) == 760)

# Helper to extract tidy fixest terms
tidy_fe <- function(mod, label = "", extra = list()) {
  if (is.null(mod)) return(tibble())
  ct <- coeftable(mod)
  if (is.null(ct) || nrow(ct) == 0) return(tibble())
  df <- tibble(
    model = label,
    term = rownames(ct),
    est = ct[, 1],
    se = ct[, 2],
    t = ct[, 3],
    p = ct[, 4],
    n = nobs(mod),
    r2_within = tryCatch(as.numeric(fitstat(mod, "wr2")), error = function(e) NA_real_)
  )
  for (nm in names(extra)) df[[nm]] <- extra[[nm]]
  df
}

# ==============================================================================
# PART 1: HISTORICAL EVENT-HISTORY DIFFUSION (1970-2016, 22 POLICIES)
# ==============================================================================
cat("\n====================================================================\n")
cat("PART 1: EVENT-HISTORY DIFFUSION (22 POLICIES, 1970-2016, DISCOVERY)\n")
cat("====================================================================\n")

pol_raw <- read_csv(file.path(cache_dir, "repo_data/replication/policies_updated.csv"), show_col_types = FALSE) %>%
  filter(abb %in% disc_states, year >= 1969, year <= 2016) %>%
  rename(State = abb, Year = year)

cw_raw <- read_dta(file.path(cache_dir, "repo_data/replication/validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta")) %>%
  filter(abb %in% disc_states, year >= 1968, year <= 2016) %>%
  rename(State = abb, Year = year) %>%
  arrange(State, Year) %>%
  group_by(Year) %>%
  mutate(
    # Within-year standardized mass conservatism (economic + cultural) so median split is clean every year
    mass_cult_z = as.numeric(scale(mass_cult_con_est)),
    mass_econ_z = as.numeric(scale(mass_econ_con_est)),
    mass_comp_z = (mass_cult_z + mass_econ_z) / 2,
    mass_cons_side = as.integer(mass_comp_z > median(mass_comp_z, na.rm = TRUE)),
    cult_cons_side = as.integer(mass_cult_z > median(mass_cult_z, na.rm = TRUE)),
    econ_cons_side = as.integer(mass_econ_z > median(mass_econ_z, na.rm = TRUE)),
    pol_lib_z = as.numeric(scale(policy_updated_social))
  ) %>%
  ungroup() %>%
  group_by(State) %>%
  mutate(
    mass_cult_lag1 = lag(mass_cult_con_est, 1),
    mass_econ_lag1 = lag(mass_econ_con_est, 1),
    mass_comp_z_lag1 = lag(mass_comp_z, 1),
    mass_cult_z_lag1 = lag(mass_cult_z, 1),
    mass_econ_z_lag1 = lag(mass_econ_z, 1),
    mass_cons_side_lag1 = lag(mass_cons_side, 1),
    cult_cons_side_lag1 = lag(cult_cons_side, 1),
    policy_econ_lag1 = lag(policy_updated_economic, 1),
    policy_soc_lag1 = lag(policy_updated_social, 1)
  ) %>%
  ungroup()

state_reg <- holdout %>% select(State, CensusRegion)

pol22 <- c(
  "climate_action_plan_21", "community_solar", "environment_ca_car_emissions_standards_21",
  "environment_ghg_cap_21", "environment_publicbenefit_funds_21", "fgd_21",
  "ghg_standards_21", "netmeter_yearadopted_21", "pace_21", "public_building_standards",
  "w_complete_streets_21", "w_ee_21", "w_environment_solar_taxcredit_21",
  "w_environment_state_nepas_21", "w_gg_rr_21", "w_ghg_targets_21", "w_mgpo_21",
  "w4_electric_decoupling_21", "w4_environment_state_rps_21", "w4_gas_decoupling_21",
  "x_eers", "x_rps_targets_bindingonly"
)

# Precompute non-neighbor ideological peer matrices per year (using lagged mass_comp_z_lag1, strictly discovery states)
# Also precompute fixed 1990-1994 baseline ideology peers as robustness check against time-varying peer endogeneity
cw_yr_list <- cw_raw %>% filter(Year >= 1970, Year <= 2016)

# Build state-pair table of all discovery state pairs (s, j) with s != j
all_pairs_40 <- expand_grid(State = disc_states, Peer = disc_states) %>%
  filter(State != Peer) %>%
  left_join(adj_disc %>% transmute(State, Peer = Neighbor, is_nbr = 1L), by = c("State", "Peer")) %>%
  mutate(is_nbr = replace_na(is_nbr, 0L))

# Precompute ideological peer weights by Year (1970-2016)
cat("Computing yearly neighbor & ideological peer networks (1970-2016, discovery-only)...\n")
peer_net_list <- vector("list", length(1970:2016))
names(peer_net_list) <- as.character(1970:2016)

for (yr in 1970:2016) {
  sub_cw <- cw_yr_list %>%
    filter(Year == yr) %>%
    select(State, mass_comp_z_lag1, mass_cult_z_lag1, mass_econ_z_lag1, mass_cons_side_lag1)
  
  net_y <- all_pairs_40 %>%
    left_join(sub_cw, by = "State") %>%
    left_join(sub_cw, by = c("Peer" = "State"), suffix = c("_s", "_p")) %>%
    mutate(
      ideol_dist = abs(mass_comp_z_lag1_s - mass_comp_z_lag1_p),
      cult_dist  = abs(mass_cult_z_lag1_s - mass_cult_z_lag1_p),
      same_side  = as.integer(mass_cons_side_lag1_s == mass_cons_side_lag1_p)
    ) %>%
    group_by(State) %>%
    mutate(
      # Rank among NON-NEIGHBORS by ideological distance
      rank_nonnbr_close = if_else(is_nbr == 0L, rank(ideol_dist, ties.method = "first"), NA_integer_),
      rank_nonnbr_far   = if_else(is_nbr == 0L, rank(-ideol_dist, ties.method = "first"), NA_integer_),
      rank_nonnbr_cult  = if_else(is_nbr == 0L, rank(cult_dist, ties.method = "first"), NA_integer_),
      is_top5_nonnbr    = as.integer(!is.na(rank_nonnbr_close) & rank_nonnbr_close <= 5L),
      is_far5_nonnbr    = as.integer(!is.na(rank_nonnbr_far) & rank_nonnbr_far <= 5L),
      is_top5_cult      = as.integer(!is.na(rank_nonnbr_cult) & rank_nonnbr_cult <= 5L),
      # Smooth inverse-distance weight among non-neighbors (Gaussian kernel h=0.5 SD)
      w_kern_nonnbr     = if_else(is_nbr == 0L, exp(-0.5 * (ideol_dist / 0.5)^2), 0)
    ) %>%
    mutate(
      w_kern_nonnbr = w_kern_nonnbr / sum(w_kern_nonnbr, na.rm = TRUE)
    ) %>%
    ungroup() %>%
    select(State, Peer, is_nbr, same_side, is_top5_nonnbr, is_far5_nonnbr, is_top5_cult, w_kern_nonnbr)
  peer_net_list[[as.character(yr)]] <- net_y
}

# Build stacked Event-History Dataset across all 22 policies (1970-2016)
cat("Building 22-policy discrete-time Event History risk set...\n")
eha_list <- vector("list", length(pol22))
for (k in seq_along(pol22)) {
  pcol <- pol22[k]
  df_p <- pol_raw %>%
    select(State, Year, val = all_of(pcol)) %>%
    filter(!is.na(val)) %>%
    arrange(State, Year) %>%
    mutate(adopted = as.integer(val > 0)) %>%
    group_by(State) %>%
    mutate(
      adopted_lag1 = lag(adopted, 1),
      adopted_lead1 = lead(adopted, 1),
      new_adopt_lead1 = as.integer(!is.na(adopted_lead1) & adopted_lead1 == 1 & adopted == 0),
      # Once ever adopted, remove from risk set
      ever_adopted_lag1 = cummax(replace_na(adopted_lag1, 0L))
    ) %>%
    ungroup()
  
  yrs_p <- sort(unique(df_p$Year[df_p$Year >= 1970 & !is.na(df_p$adopted_lag1)]))
  if (length(yrs_p) == 0) next
  
  # Compute peer exposures for each year in yrs_p
  yr_rows <- lapply(yrs_p, function(yr) {
    sub_y <- df_p %>% filter(Year == yr)
    # Must have at least 1 prior discovery adopter so policy exists to diffuse (also track total_prior_adopters)
    n_prior <- sum(sub_y$adopted_lag1 == 1, na.rm = TRUE)
    if (n_prior == 0) return(NULL)
    
    net_y <- peer_net_list[[as.character(yr)]]
    joined <- net_y %>%
      inner_join(sub_y %>% select(Peer = State, p_lag1 = adopted_lag1, p_new_lead1 = new_adopt_lead1), by = "Peer")
    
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
        nonnbr_top5_lag1    = sum(is_top5_nonnbr * p_lag1) / sum(is_top5_nonnbr),
        nonnbr_far5_lag1    = sum(is_far5_nonnbr * p_lag1) / sum(is_far5_nonnbr),
        nonnbr_cult5_lag1   = sum(is_top5_cult * p_lag1) / sum(is_top5_cult),
        nonnbr_kern_lag1    = sum(w_kern_nonnbr * p_lag1),
        # Placebo leads: future NEW adoptions at t+1 by peers!
        nbr_newlead1        = if_else(n_nbr > 0, sum(is_nbr * p_new_lead1, na.rm = TRUE) / n_nbr, NA_real_),
        nonnbr_top5_newlead1 = sum(is_top5_nonnbr * p_new_lead1, na.rm = TRUE) / sum(is_top5_nonnbr),
        .groups = "drop"
      )
    
    sub_y %>%
      filter(ever_adopted_lag1 == 0L) %>% # Strict risk set: NOT yet adopted!
      transmute(State, Year, Policy = pcol, adopt = adopted, n_prior_disc = n_prior) %>%
      left_join(exp_y, by = "State")
  })
  eha_list[[k]] <- bind_rows(yr_rows)
}

eha <- bind_rows(eha_list) %>%
  left_join(cw_raw %>% select(State, Year, mass_cult_lag1, mass_econ_lag1, mass_comp_z_lag1,
                              policy_econ_lag1, policy_soc_lag1), by = c("State", "Year")) %>%
  left_join(state_reg, by = "State") %>%
  mutate(
    era3 = case_when(
      Year <= 1999 ~ "1_Pre2000",
      Year <= 2007 ~ "2_2000_2007",
      TRUE         ~ "3_2008_2016"
    ),
    post2005 = as.integer(Year >= 2005),
    post2008 = as.integer(Year >= 2008),
    post2000 = as.integer(Year >= 2000),
    yr_scaled = (Year - 2000) / 10
  )

# Restrict main EHA sample to 38 border discovery states (where nbr_share_lag1 is defined)
eha_b <- eha %>% filter(!is.na(nbr_share_lag1))
cat("EHA Risk Set (38 border discovery states, 1970-2016): N =", nrow(eha_b),
    "| Adoptions =", sum(eha_b$adopt), "| Mean hazard =", round(mean(eha_b$adopt), 4), "\n")
cat("EHA Adoptions by Era3:\n")
print(eha_b %>% group_by(era3) %>% summarise(n_risk = n(), n_adopt = sum(adopt), rate = round(mean(adopt), 4)))

# Estimate EHA Models
eha_results <- list()

# M1: Pooled 1970-2016: Neighbor vs Non-Neighbor Ideological Peer (State + Policy^Year FE)
m_eha_1 <- feols(adopt ~ nbr_share_lag1 + nonnbr_top5_lag1 + mass_cult_lag1 + mass_econ_lag1 | State + Policy^Year,
                 data = eha_b, cluster = ~State)
eha_results[["M1_Pooled_Top5"]] <- tidy_fe(m_eha_1, "M1_Pooled_Top5")

# M2: Pooled + Far5 Placebo Peer
m_eha_2 <- feols(adopt ~ nbr_share_lag1 + nonnbr_top5_lag1 + nonnbr_far5_lag1 + mass_cult_lag1 + mass_econ_lag1 | State + Policy^Year,
                 data = eha_b, cluster = ~State)
eha_results[["M2_Pooled_Top5_Far5"]] <- tidy_fe(m_eha_2, "M2_Pooled_Top5_Far5")

# M3: Pooled with Gaussian Kernel Non-Neighbor Ideological Peer
m_eha_3 <- feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + mass_cult_lag1 + mass_econ_lag1 | State + Policy^Year,
                 data = eha_b, cluster = ~State)
eha_results[["M3_Pooled_Kernel"]] <- tidy_fe(m_eha_3, "M3_Pooled_Kernel")

# M4: Pooled with Policy^CensusRegion^Year FE (absorbs ALL regional shocks!)
m_eha_4 <- feols(adopt ~ nbr_share_lag1 + nonnbr_top5_lag1 + mass_cult_lag1 + mass_econ_lag1 | State + Policy^CensusRegion^Year,
                 data = eha_b, cluster = ~State)
eha_results[["M4_Pooled_RegYrFE"]] <- tidy_fe(m_eha_4, "M4_Pooled_RegYrFE")

# M5: Pooled Same-Side vs Opposite-Side Neighbors (additive decomposition, controlling for neighbor composition)
m_eha_5 <- feols(adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_top5_lag1 +
                   mass_cult_lag1 + mass_econ_lag1 | State + Policy^Year,
                 data = eha_b, cluster = ~State)
eha_results[["M5_SameVsOpp_Nbrs"]] <- tidy_fe(m_eha_5, "M5_SameVsOpp_Nbrs")

# M5b: Conditional shares on subsample having >=1 same-side AND >=1 opp-side neighbor
eha_both <- eha_b %>% filter(!is.na(nbr_same_cond_share) & !is.na(nbr_opp_cond_share))
m_eha_5b <- feols(adopt ~ nbr_same_cond_share + nbr_opp_cond_share + nonnbr_top5_lag1 +
                    mass_cult_lag1 + mass_econ_lag1 | State + Policy^Year,
                  data = eha_both, cluster = ~State)
eha_results[["M5b_SameVsOpp_CondShare"]] <- tidy_fe(m_eha_5b, "M5b_SameVsOpp_CondShare")

# M6: STRUCTURAL SHIFT — Pre-2005 vs Post-2005 interaction!
m_eha_6 <- feols(adopt ~ nbr_share_lag1 * post2005 + nonnbr_top5_lag1 * post2005 +
                   mass_cult_lag1 * post2005 + mass_econ_lag1 * post2005 | State + Policy^Year,
                 data = eha_b, cluster = ~State)
eha_results[["M6_Shift_Post2005"]] <- tidy_fe(m_eha_6, "M6_Shift_Post2005")

# M7: STRUCTURAL SHIFT — Pre-2008 vs Post-2008 interaction!
m_eha_7 <- feols(adopt ~ nbr_share_lag1 * post2008 + nonnbr_top5_lag1 * post2008 +
                   mass_cult_lag1 * post2008 + mass_econ_lag1 * post2008 | State + Policy^Year,
                 data = eha_b, cluster = ~State)
eha_results[["M7_Shift_Post2008"]] <- tidy_fe(m_eha_7, "M7_Shift_Post2008")

# M8: STRUCTURAL SHIFT — 3 Eras (Pre2000, 2000-2007, 2008-2016) separate slopes!
m_eha_8 <- feols(adopt ~ i(era3, nbr_share_lag1) + i(era3, nonnbr_top5_lag1) +
                   i(era3, mass_cult_lag1) + i(era3, mass_econ_lag1) | State + Policy^Year,
                 data = eha_b, cluster = ~State)
eha_results[["M8_Shift_3Eras"]] <- tidy_fe(m_eha_8, "M8_Shift_3Eras")

# M8b: Same 3 Eras with Kernel non-neighbor peer
m_eha_8b <- feols(adopt ~ i(era3, nbr_share_lag1) + i(era3, nonnbr_kern_lag1) +
                    i(era3, mass_cult_lag1) + i(era3, mass_econ_lag1) | State + Policy^Year,
                  data = eha_b, cluster = ~State)
eha_results[["M8b_Shift_3Eras_Kernel"]] <- tidy_fe(m_eha_8b, "M8b_Shift_3Eras_Kernel")

# M8c: Same 3 Eras with Same-Side vs Opp-Side Neighbors!
m_eha_8c <- feols(adopt ~ i(era3, nbr_same_contrib) + i(era3, nbr_opp_contrib) + i(era3, nbr_same_comp) +
                    i(era3, nonnbr_top5_lag1) + i(era3, mass_cult_lag1) + i(era3, mass_econ_lag1) | State + Policy^Year,
                  data = eha_b, cluster = ~State)
eha_results[["M8c_Shift_3Eras_SameOpp"]] <- tidy_fe(m_eha_8c, "M8c_Shift_3Eras_SameOpp")

# M9: Continuous linear trend shift (Year interaction)
m_eha_9 <- feols(adopt ~ nbr_share_lag1 * yr_scaled + nonnbr_top5_lag1 * yr_scaled +
                   mass_cult_lag1 * yr_scaled + mass_econ_lag1 * yr_scaled | State + Policy^Year,
                 data = eha_b, cluster = ~State)
eha_results[["M9_LinearTrendShift"]] <- tidy_fe(m_eha_9, "M9_LinearTrendShift")

# M10: Placebo Lead Test (future t+1 NEW adoptions by neighbors/peers!)
m_eha_10 <- feols(adopt ~ nbr_share_lag1 + nonnbr_top5_lag1 + nbr_newlead1 + nonnbr_top5_newlead1 +
                    mass_cult_lag1 + mass_econ_lag1 | State + Policy^Year,
                  data = eha_b %>% filter(Year <= 2015), cluster = ~State)
eha_results[["M10_PlaceboLeads"]] <- tidy_fe(m_eha_10, "M10_PlaceboLeads")

# M11: EHA with Shor-McCarty Partisanship (1999-2016) — Same-Party vs Opp-Party Neighbors & Non-Neighbor Co-Partisans!
cat("\nComputing 1999-2016 Shor-McCarty partisan peer networks for EHA...\n")
sm_net_list <- vector("list", length(1999:2016))
names(sm_net_list) <- as.character(1999:2016)
for (yr in 1999:2016) {
  sub_p <- p %>%
    filter(Year == yr) %>%
    select(State, Ideology_lag1, LegControl_lag1, UnifiedRep_lag1, UnifiedDem_lag1)
  net_y <- all_pairs_40 %>%
    left_join(sub_p, by = "State") %>%
    left_join(sub_p, by = c("Peer" = "State"), suffix = c("_s", "_p")) %>%
    mutate(
      sm_dist = abs(Ideology_lag1_s - Ideology_lag1_p),
      same_party = as.integer(!is.na(LegControl_lag1_s) & !is.na(LegControl_lag1_p) & LegControl_lag1_s == LegControl_lag1_p),
      opp_unified = as.integer((UnifiedRep_lag1_s == 1 & UnifiedDem_lag1_p == 1) | (UnifiedDem_lag1_s == 1 & UnifiedRep_lag1_p == 1)),
      same_unified = as.integer((UnifiedRep_lag1_s == 1 & UnifiedRep_lag1_p == 1) | (UnifiedDem_lag1_s == 1 & UnifiedDem_lag1_p == 1))
    ) %>%
    group_by(State) %>%
    mutate(
      rank_sm_close = if_else(is_nbr == 0L & !is.na(sm_dist), rank(sm_dist, ties.method = "first"), NA_integer_),
      rank_sm_far   = if_else(is_nbr == 0L & !is.na(sm_dist), rank(-sm_dist, ties.method = "first"), NA_integer_),
      is_top5_sm    = as.integer(!is.na(rank_sm_close) & rank_sm_close <= 5L),
      is_far5_sm    = as.integer(!is.na(rank_sm_far) & rank_sm_far <= 5L),
      w_kern_sm     = if_else(is_nbr == 0L & !is.na(sm_dist), exp(-0.5 * (sm_dist / 0.35)^2), 0)
    ) %>%
    mutate(w_kern_sm = if (sum(w_kern_sm, na.rm = TRUE) > 0) w_kern_sm / sum(w_kern_sm, na.rm = TRUE) else rep(NA_real_, n())) %>%
    ungroup() %>%
    select(State, Peer, is_nbr, same_party, same_unified, opp_unified, is_top5_sm, is_far5_sm, w_kern_sm)
  sm_net_list[[as.character(yr)]] <- net_y
}

eha_sm_list <- vector("list", length(pol22))
for (k in seq_along(pol22)) {
  pcol <- pol22[k]
  df_p <- pol_raw %>%
    select(State, Year, val = all_of(pcol)) %>%
    filter(!is.na(val)) %>%
    arrange(State, Year) %>%
    mutate(adopted = as.integer(val > 0)) %>%
    group_by(State) %>%
    mutate(adopted_lag1 = lag(adopted, 1), ever_adopted_lag1 = cummax(replace_na(adopted_lag1, 0L))) %>%
    ungroup()
  yrs_p <- sort(unique(df_p$Year[df_p$Year >= 1999 & df_p$Year <= 2016 & !is.na(df_p$adopted_lag1)]))
  if (length(yrs_p) == 0) next
  yr_rows <- lapply(yrs_p, function(yr) {
    sub_y <- df_p %>% filter(Year == yr)
    if (sum(sub_y$adopted_lag1 == 1, na.rm = TRUE) == 0) return(NULL)
    joined <- sm_net_list[[as.character(yr)]] %>%
      inner_join(sub_y %>% select(Peer = State, p_lag1 = adopted_lag1), by = "Peer")
    exp_y <- joined %>%
      group_by(State) %>%
      summarise(
        n_nbr = sum(is_nbr == 1L),
        nbr_share_lag1 = if_else(n_nbr > 0, sum(is_nbr * p_lag1) / n_nbr, NA_real_),
        nbr_sameparty_contrib = if_else(n_nbr > 0, sum(is_nbr * same_party * p_lag1) / n_nbr, NA_real_),
        nbr_diffparty_contrib = if_else(n_nbr > 0, sum(is_nbr * (1L - same_party) * p_lag1) / n_nbr, NA_real_),
        nbr_sameparty_comp    = if_else(n_nbr > 0, sum(is_nbr * same_party) / n_nbr, NA_real_),
        nonnbr_top5_sm_lag1   = sum(is_top5_sm * p_lag1) / sum(is_top5_sm),
        nonnbr_far5_sm_lag1   = sum(is_far5_sm * p_lag1) / sum(is_far5_sm),
        nonnbr_kern_sm_lag1   = sum(w_kern_sm * p_lag1),
        nonnbr_sameparty_lag1 = if_else(sum(is_nbr == 0L & same_party == 1L) > 0,
                                        sum((1L - is_nbr) * same_party * p_lag1) / sum(is_nbr == 0L & same_party == 1L), NA_real_),
        .groups = "drop"
      )
    sub_y %>%
      filter(ever_adopted_lag1 == 0L) %>%
      transmute(State, Year, Policy = pcol, adopt = adopted) %>%
      left_join(exp_y, by = "State")
  })
  eha_sm_list[[k]] <- bind_rows(yr_rows)
}

eha_sm <- bind_rows(eha_sm_list) %>%
  left_join(p %>% select(State, Year, Ideology_lag1, UnifiedRep_lag1, UnifiedDem_lag1,
                         mass_cult_con_lag1, mass_econ_con_lag1, log_RealGDP_pc, CensusRegion),
            by = c("State", "Year")) %>%
  filter(!is.na(nbr_share_lag1), !is.na(Ideology_lag1)) %>%
  mutate(post2008 = as.integer(Year >= 2008), post2005 = as.integer(Year >= 2005))

m_eha_sm1 <- feols(adopt ~ nbr_share_lag1 + nonnbr_top5_sm_lag1 + Ideology_lag1 +
                     UnifiedRep_lag1 + UnifiedDem_lag1 + log_RealGDP_pc | State + Policy^Year,
                   data = eha_sm, cluster = ~State)
eha_results[["M11_SM9916_Top5"]] <- tidy_fe(m_eha_sm1, "M11_SM9916_Top5")

m_eha_sm2 <- feols(adopt ~ nbr_sameparty_contrib + nbr_diffparty_contrib + nbr_sameparty_comp +
                     nonnbr_top5_sm_lag1 + Ideology_lag1 + UnifiedRep_lag1 + UnifiedDem_lag1 + log_RealGDP_pc | State + Policy^Year,
                   data = eha_sm, cluster = ~State)
eha_results[["M12_SM9916_SameVsDiffPartyNbr"]] <- tidy_fe(m_eha_sm2, "M12_SM9916_SameVsDiffPartyNbr")

m_eha_sm3 <- feols(adopt ~ nbr_share_lag1 * post2008 + nonnbr_top5_sm_lag1 * post2008 +
                     Ideology_lag1 * post2008 + UnifiedRep_lag1 + UnifiedDem_lag1 + log_RealGDP_pc | State + Policy^Year,
                   data = eha_sm, cluster = ~State)
eha_results[["M13_SM9916_Shift2008"]] <- tidy_fe(m_eha_sm3, "M13_SM9916_Shift2008")

m_eha_sm4 <- feols(adopt ~ nbr_share_lag1 * post2008 + nonnbr_kern_sm_lag1 * post2008 +
                     Ideology_lag1 * post2008 + UnifiedRep_lag1 + UnifiedDem_lag1 + log_RealGDP_pc | State + Policy^Year,
                   data = eha_sm, cluster = ~State)
eha_results[["M14_SM9916_Shift2008_Kern"]] <- tidy_fe(m_eha_sm4, "M14_SM9916_Shift2008_Kern")

eha_df <- bind_rows(eha_results)
write.csv(eha_df, file.path(out_dir, "hunt9_part1_eha_diffusion.csv"), row.names = FALSE)
cat("\n--- PART 1 KEY EHA DIFFUSION RESULTS ---\n")
print(as.data.frame(eha_df %>% filter(grepl("nbr|nonnbr", term)) %>%
                      mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# ==============================================================================
# PART 2: CONTINUOUS POLICY DIFFUSION (climate_irt, d_climate_irt, RPS_binding, 1999-2016)
# ==============================================================================
cat("\n====================================================================\n")
cat("PART 2: CONTINUOUS DIFFUSION (climate_irt, d_climate_irt, RPS, 1999-2016)\n")
cat("====================================================================\n")

# Compute BOTH time-varying lagged ideological peers AND FIXED 1998-ideology peers (eliminates peer-weight endogeneity!)
p98_ideol <- p %>% filter(Year == 1998) %>% select(State, Ideol98 = Ideology, MassCult98 = mass_cult_con_est)
net_fixed98 <- all_pairs_40 %>%
  left_join(p98_ideol, by = "State") %>%
  left_join(p98_ideol, by = c("Peer" = "State"), suffix = c("_s", "_p")) %>%
  mutate(dist98 = abs(Ideol98_s - Ideol98_p)) %>%
  group_by(State) %>%
  mutate(
    r_close98 = if_else(is_nbr == 0L & !is.na(dist98), rank(dist98, ties.method = "first"), NA_integer_),
    r_far98   = if_else(is_nbr == 0L & !is.na(dist98), rank(-dist98, ties.method = "first"), NA_integer_),
    is_top5_98 = as.integer(!is.na(r_close98) & r_close98 <= 5L),
    is_far5_98 = as.integer(!is.na(r_far98) & r_far98 <= 5L),
    w_kern_98  = if_else(is_nbr == 0L & !is.na(dist98), exp(-0.5 * (dist98 / 0.35)^2), 0)
  ) %>%
  mutate(w_kern_98 = w_kern_98 / sum(w_kern_98, na.rm = TRUE)) %>%
  ungroup()

# Compute yearly peer means of climate_irt, d_climate_irt, RPS_binding, d_RPS_binding (strictly discovery states)
p_peer_rows <- lapply(1999:2016, function(yr) {
  sub_p <- p %>%
    filter(Year == yr) %>%
    select(Peer = State, p_irt = climate_irt, p_irt_lag1 = climate_irt_lag1, p_d_irt = d_climate_irt,
           p_rps = RPS_binding, p_rps_lag1 = RPS_binding_lag1, p_d_rps = d_RPS_binding)
  
  # Dynamic SM network at year yr
  dyn_y <- sm_net_list[[as.character(yr)]] %>% inner_join(sub_p, by = "Peer") %>%
    group_by(State) %>%
    summarise(
      n_nbr = sum(is_nbr == 1L),
      nbr_irt_lag1        = if_else(n_nbr > 0, mean(p_irt_lag1[is_nbr == 1L], na.rm = TRUE), NA_real_),
      nbr_d_irt           = if_else(n_nbr > 0, mean(p_d_irt[is_nbr == 1L], na.rm = TRUE), NA_real_),
      nbr_rps_lag1        = if_else(n_nbr > 0, mean(p_rps_lag1[is_nbr == 1L], na.rm = TRUE), NA_real_),
      nbr_sameparty_irt_lag1 = if_else(sum(is_nbr == 1L & same_party == 1L) > 0,
                                       mean(p_irt_lag1[is_nbr == 1L & same_party == 1L], na.rm = TRUE), NA_real_),
      nbr_diffparty_irt_lag1 = if_else(sum(is_nbr == 1L & same_party == 0L) > 0,
                                       mean(p_irt_lag1[is_nbr == 1L & same_party == 0L], na.rm = TRUE), NA_real_),
      nonnbr_top5_irt_lag1 = mean(p_irt_lag1[is_top5_sm == 1L], na.rm = TRUE),
      nonnbr_far5_irt_lag1 = mean(p_irt_lag1[is_far5_sm == 1L], na.rm = TRUE),
      nonnbr_kern_irt_lag1 = sum(w_kern_sm * p_irt_lag1, na.rm = TRUE),
      nonnbr_top5_rps_lag1 = mean(p_rps_lag1[is_top5_sm == 1L], na.rm = TRUE),
      .groups = "drop"
    )
  
  # Fixed 1998-ideology network
  fix_y <- net_fixed98 %>% inner_join(sub_p, by = "Peer") %>%
    group_by(State) %>%
    summarise(
      nonnbr_top5_98_irt_lag1 = mean(p_irt_lag1[is_top5_98 == 1L], na.rm = TRUE),
      nonnbr_far5_98_irt_lag1 = mean(p_irt_lag1[is_far5_98 == 1L], na.rm = TRUE),
      nonnbr_kern_98_irt_lag1 = sum(w_kern_98 * p_irt_lag1, na.rm = TRUE),
      nonnbr_top5_98_d_irt    = mean(p_d_irt[is_top5_98 == 1L], na.rm = TRUE),
      nonnbr_top5_98_rps_lag1 = mean(p_rps_lag1[is_top5_98 == 1L], na.rm = TRUE),
      .groups = "drop"
    )
  
  dyn_y %>% left_join(fix_y, by = "State") %>% mutate(Year = yr)
})

p_diff <- p %>%
  inner_join(bind_rows(p_peer_rows), by = c("State", "Year")) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    d_nbr_irt_lag1       = lag(nbr_d_irt, 1),
    d_nonnbr98_irt_lag1  = lag(nonnbr_top5_98_d_irt, 1),
    d_nbr_irt_lead1      = lead(nbr_d_irt, 1),
    d_nonnbr98_irt_lead1 = lead(nonnbr_top5_98_d_irt, 1),
    nbr_irt_lead1        = lead(nbr_irt_lag1, 2), # t+1 level!
    nonnbr98_irt_lead1   = lead(nonnbr_top5_98_irt_lag1, 2),
    post2008 = as.integer(Year >= 2008),
    post2006 = as.integer(Year >= 2006)
  ) %>%
  ungroup() %>%
  filter(State %in% border_states) # 38 border discovery states

cont_results <- list()

# C1: Levels of climate_irt (2000-2016) — Dynamic SM peers vs Neighbors
m_c1 <- feols(climate_irt ~ nbr_irt_lag1 + nonnbr_top5_irt_lag1 + Ideology_lag1 +
                UnifiedRep_lag1 + UnifiedDem_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | State + Year,
              data = p_diff, cluster = ~State)
cont_results[["C1_Level_IRT_DynSM"]] <- tidy_fe(m_c1, "C1_Level_IRT_DynSM")

# C2: Levels of climate_irt — FIXED 1998 ideology peers (cleanest against peer-sorting endogeneity!)
m_c2 <- feols(climate_irt ~ nbr_irt_lag1 + nonnbr_top5_98_irt_lag1 + nonnbr_far5_98_irt_lag1 +
                Ideology_lag1 + UnifiedRep_lag1 + UnifiedDem_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | State + Year,
              data = p_diff, cluster = ~State)
cont_results[["C2_Level_IRT_Fix98"]] <- tidy_fe(m_c2, "C2_Level_IRT_Fix98")

# C3: Levels with Region^Year FE!
m_c3 <- feols(climate_irt ~ nbr_irt_lag1 + nonnbr_top5_98_irt_lag1 +
                Ideology_lag1 + UnifiedRep_lag1 + UnifiedDem_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | State + CensusRegion^Year,
              data = p_diff, cluster = ~State)
cont_results[["C3_Level_IRT_RegYrFE"]] <- tidy_fe(m_c3, "C3_Level_IRT_RegYrFE")

# C4: Dynamic error-correction / d_climate_irt controlling for climate_irt_lag1!
m_c4 <- feols(d_climate_irt ~ climate_irt_lag1 + nbr_irt_lag1 + nonnbr_top5_98_irt_lag1 +
                Ideology_lag1 + UnifiedRep_lag1 + UnifiedDem_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | State + Year,
              data = p_diff, cluster = ~State)
cont_results[["C4_ECM_dIRT_Fix98"]] <- tidy_fe(m_c4, "C4_ECM_dIRT_Fix98")

# C5: Pure Change-on-Lagged-Change (d_climate_irt ~ d_nbr_irt_lag1 + d_nonnbr98_irt_lag1) + Placebo Leads!
m_c5 <- feols(d_climate_irt ~ d_nbr_irt_lag1 + d_nonnbr98_irt_lag1 +
                Ideology_lag1 + UnifiedRep_lag1 + UnifiedDem_lag1 + log_RealGDP_pc | State + Year,
              data = p_diff, cluster = ~State)
cont_results[["C5_DiffOnLagDiff"]] <- tidy_fe(m_c5, "C5_DiffOnLagDiff")

m_c5p <- feols(d_climate_irt ~ d_nbr_irt_lag1 + d_nonnbr98_irt_lag1 + d_nbr_irt_lead1 + d_nonnbr98_irt_lead1 +
                 Ideology_lag1 + UnifiedRep_lag1 + UnifiedDem_lag1 + log_RealGDP_pc | State + Year,
               data = p_diff, cluster = ~State)
cont_results[["C5p_DiffOnLagDiff_PlaceboLead"]] <- tidy_fe(m_c5p, "C5p_DiffOnLagDiff_PlaceboLead")

# C6: Era shift on continuous climate_irt (2000-2007 vs 2008-2016)
m_c6 <- feols(climate_irt ~ nbr_irt_lag1 * post2008 + nonnbr_top5_98_irt_lag1 * post2008 +
                Ideology_lag1 * post2008 + UnifiedRep_lag1 + UnifiedDem_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | State + Year,
              data = p_diff, cluster = ~State)
cont_results[["C6_Level_IRT_Shift2008"]] <- tidy_fe(m_c6, "C6_Level_IRT_Shift2008")

m_c6b <- feols(d_climate_irt ~ climate_irt_lag1 + nbr_irt_lag1 * post2008 + nonnbr_top5_98_irt_lag1 * post2008 +
                 Ideology_lag1 * post2008 + UnifiedRep_lag1 + UnifiedDem_lag1 + log_RealGDP_pc | State + Year,
               data = p_diff, cluster = ~State)
cont_results[["C6b_ECM_Shift2008"]] <- tidy_fe(m_c6b, "C6b_ECM_Shift2008")

# C7: Same-Party vs Diff-Party Neighbors on climate_irt (subsample with both)
m_c7 <- feols(climate_irt ~ nbr_sameparty_irt_lag1 + nbr_diffparty_irt_lag1 + nonnbr_top5_98_irt_lag1 +
                Ideology_lag1 + UnifiedRep_lag1 + UnifiedDem_lag1 + log_RealGDP_pc | State + Year,
              data = p_diff %>% filter(!is.na(nbr_sameparty_irt_lag1) & !is.na(nbr_diffparty_irt_lag1)),
              cluster = ~State)
cont_results[["C7_SameVsDiffParty_Nbr_IRT"]] <- tidy_fe(m_c7, "C7_SameVsDiffParty_Nbr_IRT")

# C8: RPS_binding continuous diffusion
m_c8 <- feols(RPS_binding ~ nbr_rps_lag1 + nonnbr_top5_98_rps_lag1 +
                Ideology_lag1 + UnifiedRep_lag1 + UnifiedDem_lag1 + log_RealGDP_pc | State + Year,
              data = p_diff, cluster = ~State)
cont_results[["C8_Level_RPS_Fix98"]] <- tidy_fe(m_c8, "C8_Level_RPS_Fix98")

m_c8b <- feols(RPS_binding ~ nbr_rps_lag1 * post2008 + nonnbr_top5_98_rps_lag1 * post2008 +
                 Ideology_lag1 * post2008 + UnifiedRep_lag1 + UnifiedDem_lag1 + log_RealGDP_pc | State + Year,
               data = p_diff, cluster = ~State)
cont_results[["C8b_Level_RPS_Shift2008"]] <- tidy_fe(m_c8b, "C8b_Level_RPS_Shift2008")

cont_df <- bind_rows(cont_results)
write.csv(cont_df, file.path(out_dir, "hunt9_part2_continuous_diffusion.csv"), row.names = FALSE)
cat("\n--- PART 2 KEY CONTINUOUS DIFFUSION RESULTS ---\n")
print(as.data.frame(cont_df %>% filter(grepl("nbr|nonnbr", term)) %>%
                      mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# ==============================================================================
# PART 3: CONTIGUOUS BORDER-STATE PAIRS DESIGN (Dube, Lester, Reich 2010)
# ==============================================================================
cat("\n====================================================================\n")
cat("PART 3: CONTIGUOUS BORDER-STATE PAIRS DESIGN (72 DISCOVERY PAIRS)\n")
cat("====================================================================\n")

pair_stack <- bind_rows(
  b_disc %>% transmute(PairID, State = State1, Partner = State2),
  b_disc %>% transmute(PairID, State = State2, Partner = State1)
) %>%
  left_join(deg_tbl, by = "State") %>%
  mutate(w_invdeg = 1 / n_nbrs) %>%
  inner_join(p, by = "State", relationship = "many-to-many")

p_border38 <- p %>% filter(State %in% border_states)
cat("Stacked border-pair panel rows:", nrow(pair_stack),
    "| Unique pairs:", n_distinct(pair_stack$PairID),
    "| Unique states:", n_distinct(pair_stack$State), "\n")

run_border_suite <- function(y_var, x_var, controls = NULL, domain = "") {
  rhs <- if (is.null(controls)) x_var else paste(c(x_var, controls), collapse = " + ")
  f_twfe   <- as.formula(paste0(y_var, " ~ ", rhs, " | State + Year"))
  f_regyr  <- as.formula(paste0(y_var, " ~ ", rhs, " | State + CensusRegion^Year"))
  f_dlr_ps <- as.formula(paste0(y_var, " ~ ", rhs, " | PairID^State + PairID^Year"))
  f_dlr_st <- as.formula(paste0(y_var, " ~ ", rhs, " | State + PairID^Year"))
  
  m_twfe   <- tryCatch(feols(f_twfe, data = p_border38, cluster = ~State), error = function(e) NULL)
  m_regyr  <- tryCatch(feols(f_regyr, data = p_border38, cluster = ~State), error = function(e) NULL)
  m_dlr_w  <- tryCatch(feols(f_dlr_ps, data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), error = function(e) NULL)
  m_dlr_uw <- tryCatch(feols(f_dlr_ps, data = pair_stack, cluster = ~State + PairID), error = function(e) NULL)
  m_dlr_sw <- tryCatch(feols(f_dlr_st, data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), error = function(e) NULL)
  
  bind_rows(
    tidy_fe(m_twfe,   "TWFE_State_Yr",        list(domain = domain, y = y_var, x = x_var, ctrl = !is.null(controls))),
    tidy_fe(m_regyr,  "TWFE_State_RegYr",     list(domain = domain, y = y_var, x = x_var, ctrl = !is.null(controls))),
    tidy_fe(m_dlr_w,  "DLR_PairSt_PairYr_W",  list(domain = domain, y = y_var, x = x_var, ctrl = !is.null(controls))),
    tidy_fe(m_dlr_uw, "DLR_PairSt_PairYr_UW", list(domain = domain, y = y_var, x = x_var, ctrl = !is.null(controls))),
    tidy_fe(m_dlr_sw, "DLR_State_PairYr_W",   list(domain = domain, y = y_var, x = x_var, ctrl = !is.null(controls)))
  ) %>% filter(term == x_var)
}

# 3A: Politics -> Policy
pol_xs <- c("Ideology_lag1", "UnifiedRep_lag1", "UnifiedDem_lag1", "Polarization_lag1",
            "Polarization_BothOnly_lag1", "mass_cult_con_lag1", "mass_econ_con_lag1")
pol_ys <- c("climate_irt", "RPS_binding", "EERS_target", "Pol_MandateCount", "Pol_IncentiveEffCount", "GasTax")

res_3a <- expand_grid(x = pol_xs, y = pol_ys) %>%
  pmap_dfr(~run_border_suite(..2, ..1, controls = NULL, domain = "Politics_to_Policy"))

write.csv(res_3a, file.path(out_dir, "hunt9_part3a_border_politics_policy.csv"), row.names = FALSE)

cat("\n--- PART 3A: POLITICS -> POLICY (DLR Weighted PairSt+PairYr vs TWFE, |t| >= 2 in DLR) ---\n")
sig_3a <- res_3a %>%
  filter(model %in% c("TWFE_State_Yr", "DLR_PairSt_PairYr_W", "DLR_PairSt_PairYr_UW")) %>%
  select(y, x, model, est, se, t, p) %>%
  pivot_wider(names_from = model, values_from = c(est, se, t, p)) %>%
  filter(abs(t_DLR_PairSt_PairYr_W) >= 2.0 | abs(t_DLR_PairSt_PairYr_UW) >= 2.0) %>%
  arrange(desc(abs(t_DLR_PairSt_PairYr_W)))
print(as.data.frame(sig_3a %>%
                      select(y, x, est_TWFE_State_Yr, t_TWFE_State_Yr,
                             est_DLR_PairSt_PairYr_W, t_DLR_PairSt_PairYr_W, p_DLR_PairSt_PairYr_W,
                             t_DLR_PairSt_PairYr_UW) %>%
                      mutate(across(where(is.numeric), ~round(.x, 4)))))

# 3B: Policy / Market -> Real Outcomes
out_xs <- c("climate_irt_lag1", "RPS_binding_lag1", "EERS_target_lag1", "UtilityDereg",
            "GasTax_lag1", "Pol_MandateCount_lag1", "Pol_IncentiveEffCount_lag1")
out_ys <- c("log_Elec_CO2_pc", "log_NonElec_CO2_pc", "Elec_CarbonIntensity_t_per_MWh",
            "NetElecFlow_ELISB_BBtu", "NetElecImport_Share_ELISB",
            "Gen_Wind_Share", "Gen_Solar_Share", "Solar_Res_pc_MMBtu",
            "Gen_Coal_Share", "Gen_Gas_Share",
            "Price_Elec_Res", "Price_Elec_Ind", "log_Elec_ResInd_Ratio",
            "MotorGas_pc_MMBtu", "log_RealGDP_pc", "JobsPerCapita")

res_3b <- expand_grid(x = out_xs, y = out_ys) %>%
  pmap_dfr(~run_border_suite(..2, ..1, controls = NULL, domain = "Policy_to_Outcome"))

write.csv(res_3b, file.path(out_dir, "hunt9_part3b_border_policy_outcomes.csv"), row.names = FALSE)

cat("\n--- PART 3B: POLICY/MARKET -> OUTCOMES (DLR Weighted PairSt+PairYr vs TWFE, |t| >= 2.2 in DLR) ---\n")
sig_3b <- res_3b %>%
  filter(model %in% c("TWFE_State_Yr", "TWFE_State_RegYr", "DLR_PairSt_PairYr_W", "DLR_PairSt_PairYr_UW")) %>%
  select(y, x, model, est, se, t, p) %>%
  pivot_wider(names_from = model, values_from = c(est, se, t, p)) %>%
  filter(abs(t_DLR_PairSt_PairYr_W) >= 2.2 | abs(t_DLR_PairSt_PairYr_UW) >= 2.2) %>%
  arrange(desc(abs(t_DLR_PairSt_PairYr_W)))
print(as.data.frame(sig_3b %>%
                      select(y, x, est_TWFE_State_Yr, t_TWFE_State_Yr,
                             est_DLR_PairSt_PairYr_W, t_DLR_PairSt_PairYr_W, p_DLR_PairSt_PairYr_W,
                             t_DLR_PairSt_PairYr_UW) %>%
                      mutate(across(where(is.numeric), ~round(.x, 4)))))

# ==============================================================================
# PART 4: DIRECT CROSS-BORDER ELECTRICITY / CARBON / REC SPILLOVERS!
# ==============================================================================
cat("\n====================================================================\n")
cat("PART 4: DIRECT CROSS-BORDER SPILLOVERS (LEAKAGE & REC EXPORTS)\n")
cat("====================================================================\n")

# Build neighbor-mean policy variables on the 38 border discovery states
nbr_pol_yr <- adj_disc %>%
  inner_join(p %>% select(Neighbor = State, Year,
                          n_irt_lag1 = climate_irt_lag1,
                          n_rps_lag1 = RPS_binding_lag1,
                          n_eers_lag1 = EERS_target_lag1,
                          n_dereg = UtilityDereg,
                          n_dereg_lag1 = UtilityDereg_lag1,
                          n_mand_lag1 = Pol_MandateCount_lag1,
                          n_gastax_lag1 = GasTax_lag1),
             by = "Neighbor", relationship = "many-to-many") %>%
  group_by(State, Year) %>%
  summarise(
    nbr_irt_lag1   = mean(n_irt_lag1, na.rm = TRUE),
    nbr_rps_lag1   = mean(n_rps_lag1, na.rm = TRUE),
    nbr_eers_lag1  = mean(n_eers_lag1, na.rm = TRUE),
    nbr_dereg      = mean(n_dereg, na.rm = TRUE),
    nbr_dereg_lag1 = mean(n_dereg_lag1, na.rm = TRUE),
    nbr_mand_lag1  = mean(n_mand_lag1, na.rm = TRUE),
    nbr_gastax_lag1 = mean(n_gastax_lag1, na.rm = TRUE),
    .groups = "drop"
  )

p_spill <- p_border38 %>% left_join(nbr_pol_yr, by = c("State", "Year"))

spill_ys <- c("log_Elec_CO2_pc", "Elec_CO2_pc", "Elec_CarbonIntensity_t_per_MWh",
              "log_Gen_Total_MWh", "Gen_Coal_Share", "Gen_Gas_Share", "Gen_Wind_Share",
              "Gen_Solar_Share", "NetElecFlow_ELISB_BBtu", "NetElecImport_Share_ELISB",
              "Price_Elec_Res", "Price_Elec_Ind", "MotorGas_pc_MMBtu")

spill_specs <- tribble(
  ~own_x,             ~nbr_x,            ~x_label,
  "climate_irt_lag1", "nbr_irt_lag1",    "climate_irt_lag1",
  "RPS_binding_lag1", "nbr_rps_lag1",    "RPS_binding_lag1",
  "EERS_target_lag1", "nbr_eers_lag1",   "EERS_target_lag1",
  "UtilityDereg",     "nbr_dereg",       "UtilityDereg",
  "GasTax_lag1",      "nbr_gastax_lag1", "GasTax_lag1"
)

spill_res <- expand_grid(y = spill_ys, idx = seq_len(nrow(spill_specs))) %>%
  pmap_dfr(function(y, idx) {
    ox <- spill_specs$own_x[idx]
    nx <- spill_specs$nbr_x[idx]
    xl <- spill_specs$x_label[idx]
    f1 <- as.formula(paste0(y, " ~ ", ox, " + ", nx, " | State + Year"))
    f2 <- as.formula(paste0(y, " ~ ", ox, " + ", nx, " | State + CensusRegion^Year"))
    m1 <- tryCatch(feols(f1, data = p_spill, cluster = ~State), error = function(e) NULL)
    m2 <- tryCatch(feols(f2, data = p_spill, cluster = ~State), error = function(e) NULL)
    bind_rows(
      tidy_fe(m1, "Spill_State_Yr",    list(y = y, policy = xl, role = NA_character_)),
      tidy_fe(m2, "Spill_State_RegYr", list(y = y, policy = xl, role = NA_character_))
    ) %>%
      mutate(role = if_else(term == ox, "Own", "NeighborMean"))
  })

write.csv(spill_res, file.path(out_dir, "hunt9_part4_crossborder_spillovers.csv"), row.names = FALSE)

cat("\n--- PART 4: SIGNIFICANT CROSS-BORDER NEIGHBOR SPILLOVERS (|t| >= 2.0 on NeighborMean) ---\n")
sig_spill <- spill_res %>%
  filter(role == "NeighborMean") %>%
  select(y, policy, model, est, se, t, p) %>%
  pivot_wider(names_from = model, values_from = c(est, se, t, p)) %>%
  filter(abs(t_Spill_State_Yr) >= 2.0 | abs(t_Spill_State_RegYr) >= 2.0) %>%
  arrange(desc(abs(t_Spill_State_RegYr)))
print(as.data.frame(sig_spill %>%
                      select(y, policy, est_Spill_State_Yr, t_Spill_State_Yr,
                             est_Spill_State_RegYr, t_Spill_State_RegYr, p_Spill_State_RegYr) %>%
                      mutate(across(where(is.numeric), ~round(.x, 4)))))

cat("\nDONE: Hunt 9 Pass 1 complete! All outputs saved to awh/outputs/hunt9_*.csv\n")
