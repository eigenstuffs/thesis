#!/usr/bin/env Rscript
# ==============================================================================
# Wave-2 Hunter 9 — PASS 2: RUTHLESS STRESS-TESTING & DIAGNOSTICS
# Strict Discovery Split ONLY (40 discovery states, Year <= 2016)
#   Suite A: Policy Diffusion Homophily Kill-Test (Policy x OwnIdeology) + RI
#   Suite B: Border-Pairs DLR Candidates — Joint Controls, Placebo Leads, LOSO, LORO, Pair Anatomy
#   Suite C: Cross-Border Spillovers — Placebo Leads, Controls, LOSO, Asymmetric Directed Pairs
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

holdout <- read.csv(file.path(repo_root, "awh/logs/holdout_split.csv"), stringsAsFactors = FALSE)
disc_states <- sort(holdout$State[!holdout$holdout_state])
state_reg <- holdout %>% select(State, CensusRegion)

borders_all <- read.csv(file.path(cache_dir, "state_borders.csv"), stringsAsFactors = FALSE)
b_disc <- borders_all %>% filter(State1 %in% disc_states & State2 %in% disc_states)
adj_disc <- bind_rows(
  b_disc %>% transmute(State = State1, Neighbor = State2, PairID),
  b_disc %>% transmute(State = State2, Neighbor = State1, PairID)
)
deg_tbl <- adj_disc %>% count(State, name = "n_nbrs")
border_states <- sort(unique(adj_disc$State))

p <- readRDS(file.path(cache_dir, "master_panel_v2.rds")) %>%
  filter(in_discovery == TRUE) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    RPS_binding_lag1 = lag(RPS_binding, 1),
    RPS_binding_lead1 = lead(RPS_binding, 1),
    RPS_binding_lead2 = lead(RPS_binding, 2),
    EERS_target_lag1 = lag(EERS_target, 1),
    EERS_target_lead1 = lead(EERS_target, 1),
    EERS_target_lead2 = lead(EERS_target, 2),
    climate_irt_lead1 = lead(climate_irt, 1),
    climate_irt_lead2 = lead(climate_irt, 2),
    Pol_MandateCount_lag1 = lag(Pol_MandateCount, 1),
    Pol_IncentiveEffCount_lag1 = lag(Pol_IncentiveEffCount, 1),
    GasTax_lag1 = lag(GasTax, 1),
    GasTax_lead1 = lead(GasTax, 1),
    GasTax_lead2 = lead(GasTax, 2),
    UtilityDereg_lag1 = lag(UtilityDereg, 1),
    UtilityDereg_lead1 = lead(UtilityDereg, 1),
    UtilityDereg_lead2 = lead(UtilityDereg, 2),
    Ideology_lead1 = lead(Ideology, 1),
    Ideology_lead2 = lead(Ideology, 2),
    UnifiedDem_lead1 = lead(UnifiedDem, 1),
    Polarization_lead1 = lead(Polarization, 1),
    mass_cult_con_lead1 = lead(mass_cult_con_est, 1),
    LegControl_lag1 = lag(LegControl, 1),
    log_Elec_CO2_pc = log(Elec_CO2_pc),
    log_NonElec_CO2_pc = log(NonElec_CO2_pc),
    log_RealGDP_pc = log(RealGDPPerCapita_2012USD),
    log_Gen_Total_MWh = log(Gen_Total_MWh),
    log_MotorGas_pc = log(MotorGas_pc_MMBtu),
    log_Price_Elec_Res = log(Price_Elec_Res),
    log_Price_Elec_Ind = log(Price_Elec_Ind),
    log_Solar_Res_pc = log1p(Solar_Res_pc_MMBtu)
  ) %>%
  ungroup()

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
    n = nobs(mod)
  )
  for (nm in names(extra)) df[[nm]] <- extra[[nm]]
  df
}

# ==============================================================================
# SUITE A: POLICY DIFFUSION HOMOPHILY KILL-TEST + RANDOM-NETWORK PERMUTATION
# ==============================================================================
cat("\n====================================================================\n")
cat("SUITE A: EHA DIFFUSION — POLICY x IDEOLOGY HOMOPHILY KILL-TEST + RI\n")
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
    mass_cult_z = as.numeric(scale(mass_cult_con_est)),
    mass_econ_z = as.numeric(scale(mass_econ_con_est)),
    mass_comp_z = (mass_cult_z + mass_econ_z) / 2,
    mass_cons_side = as.integer(mass_comp_z > median(mass_comp_z, na.rm = TRUE))
  ) %>%
  ungroup() %>%
  group_by(State) %>%
  mutate(
    mass_cult_lag1 = lag(mass_cult_con_est, 1),
    mass_econ_lag1 = lag(mass_econ_con_est, 1),
    mass_comp_z_lag1 = lag(mass_comp_z, 1),
    mass_cons_side_lag1 = lag(mass_cons_side, 1),
    policy_econ_lag1 = lag(policy_updated_economic, 1),
    policy_soc_lag1 = lag(policy_updated_social, 1)
  ) %>%
  ungroup()

pol22 <- c(
  "climate_action_plan_21", "community_solar", "environment_ca_car_emissions_standards_21",
  "environment_ghg_cap_21", "environment_publicbenefit_funds_21", "fgd_21",
  "ghg_standards_21", "netmeter_yearadopted_21", "pace_21", "public_building_standards",
  "w_complete_streets_21", "w_ee_21", "w_environment_solar_taxcredit_21",
  "w_environment_state_nepas_21", "w_gg_rr_21", "w_ghg_targets_21", "w_mgpo_21",
  "w4_electric_decoupling_21", "w4_environment_state_rps_21", "w4_gas_decoupling_21",
  "x_eers", "x_rps_targets_bindingonly"
)
mandate_pols <- c("environment_ca_car_emissions_standards_21", "environment_ghg_cap_21",
                  "ghg_standards_21", "w_gg_rr_21", "w_ghg_targets_21", "w_mgpo_21",
                  "w4_environment_state_rps_21", "x_eers", "x_rps_targets_bindingonly", "fgd_21")

all_pairs_40 <- expand_grid(State = disc_states, Peer = disc_states) %>%
  filter(State != Peer) %>%
  left_join(adj_disc %>% transmute(State, Peer = Neighbor, is_nbr = 1L), by = c("State", "Peer")) %>%
  mutate(is_nbr = replace_na(is_nbr, 0L))

peer_net_list <- setNames(vector("list", length(1970:2016)), as.character(1970:2016))
for (yr in 1970:2016) {
  sub_cw <- cw_raw %>% filter(Year == yr) %>% select(State, mass_comp_z_lag1, mass_cons_side_lag1)
  peer_net_list[[as.character(yr)]] <- all_pairs_40 %>%
    left_join(sub_cw, by = "State") %>%
    left_join(sub_cw, by = c("Peer" = "State"), suffix = c("_s", "_p")) %>%
    mutate(
      ideol_dist = abs(mass_comp_z_lag1_s - mass_comp_z_lag1_p),
      same_side  = as.integer(mass_cons_side_lag1_s == mass_cons_side_lag1_p)
    ) %>%
    group_by(State) %>%
    mutate(
      rank_close = if_else(is_nbr == 0L, rank(ideol_dist, ties.method = "first"), NA_integer_),
      is_top5    = as.integer(!is.na(rank_close) & rank_close <= 5L),
      w_kern     = if_else(is_nbr == 0L, exp(-0.5 * (ideol_dist / 0.5)^2), 0)
    ) %>%
    mutate(w_kern = w_kern / sum(w_kern, na.rm = TRUE)) %>%
    ungroup() %>%
    select(State, Peer, is_nbr, same_side, is_top5, w_kern)
}

# Build EHA risk set (re-using clean logic)
eha_list <- lapply(pol22, function(pcol) {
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
      ever_adopted_lag1 = cummax(replace_na(adopted_lag1, 0L))
    ) %>%
    ungroup()
  yrs_p <- sort(unique(df_p$Year[df_p$Year >= 1970 & !is.na(df_p$adopted_lag1)]))
  bind_rows(lapply(yrs_p, function(yr) {
    sub_y <- df_p %>% filter(Year == yr)
    if (sum(sub_y$adopted_lag1 == 1, na.rm = TRUE) == 0) return(NULL)
    joined <- peer_net_list[[as.character(yr)]] %>%
      inner_join(sub_y %>% select(Peer = State, p_lag1 = adopted_lag1, p_new_lead1 = new_adopt_lead1), by = "Peer")
    exp_y <- joined %>%
      group_by(State) %>%
      summarise(
        n_nbr = sum(is_nbr == 1L),
        nbr_share_lag1    = if_else(n_nbr > 0, sum(is_nbr * p_lag1) / n_nbr, NA_real_),
        nbr_same_contrib  = if_else(n_nbr > 0, sum(is_nbr * same_side * p_lag1) / n_nbr, NA_real_),
        nbr_opp_contrib   = if_else(n_nbr > 0, sum(is_nbr * (1L - same_side) * p_lag1) / n_nbr, NA_real_),
        nbr_same_comp     = if_else(n_nbr > 0, sum(is_nbr * same_side) / n_nbr, NA_real_),
        nonnbr_top5_lag1  = sum(is_top5 * p_lag1) / sum(is_top5),
        nonnbr_kern_lag1  = sum(w_kern * p_lag1),
        nbr_newlead1      = if_else(n_nbr > 0, sum(is_nbr * p_new_lead1, na.rm = TRUE) / n_nbr, NA_real_),
        nonnbr_top5_newlead1 = sum(is_top5 * p_new_lead1, na.rm = TRUE) / sum(is_top5),
        nonnbr_kern_newlead1 = sum(w_kern * p_new_lead1, na.rm = TRUE),
        .groups = "drop"
      )
    sub_y %>% filter(ever_adopted_lag1 == 0L) %>%
      transmute(State, Year, Policy = pcol, adopt = adopted) %>%
      left_join(exp_y, by = "State")
  }))
})

eha_b <- bind_rows(eha_list) %>%
  left_join(cw_raw %>% select(State, Year, mass_cult_lag1, mass_econ_lag1, mass_comp_z_lag1,
                              policy_econ_lag1, policy_soc_lag1), by = c("State", "Year")) %>%
  left_join(state_reg, by = "State") %>%
  filter(!is.na(nbr_share_lag1)) %>%
  mutate(
    is_mandate = as.integer(Policy %in% mandate_pols),
    era3 = case_when(Year <= 1999 ~ "1_Pre2000", Year <= 2007 ~ "2_2000_2007", TRUE ~ "3_2008_2016"),
    post2005 = as.integer(Year >= 2005),
    post2008 = as.integer(Year >= 2008)
  )

# Compare Naive vs Policy-Specific Ideological Slopes (the Manski Homophily Test!)
m_hom_0 <- feols(adopt ~ nbr_share_lag1 + nonnbr_top5_lag1 + mass_cult_lag1 + mass_econ_lag1 | State + Policy^Year,
                 data = eha_b, cluster = ~State)
m_hom_1 <- feols(adopt ~ nbr_share_lag1 + nonnbr_top5_lag1 | State + Policy^Year + Policy[mass_cult_lag1, mass_econ_lag1],
                 data = eha_b, cluster = ~State)
m_hom_2 <- feols(adopt ~ nbr_share_lag1 + nonnbr_top5_lag1 | State + Policy^Year + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1, policy_econ_lag1],
                 data = eha_b, cluster = ~State)
m_hom_3 <- feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 | State + Policy^Year + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1, policy_econ_lag1],
                 data = eha_b, cluster = ~State)
m_hom_4 <- feols(adopt ~ nbr_share_lag1 + nonnbr_top5_lag1 + nbr_newlead1 + nonnbr_top5_newlead1 |
                   State + Policy^Year + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1, policy_econ_lag1],
                 data = eha_b %>% filter(Year <= 2015), cluster = ~State)
m_hom_5 <- feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + nbr_newlead1 + nonnbr_kern_newlead1 |
                   State + Policy^Year + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1, policy_econ_lag1],
                 data = eha_b %>% filter(Year <= 2015), cluster = ~State)
m_hom_6 <- feols(adopt ~ i(era3, nbr_share_lag1) + i(era3, nonnbr_kern_lag1) |
                   State + Policy^Year + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1, policy_econ_lag1],
                 data = eha_b, cluster = ~State)
m_hom_7 <- feols(adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 |
                   State + Policy^Year + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1, policy_econ_lag1],
                 data = eha_b, cluster = ~State)
m_hom_8 <- feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
                   State + Policy^Year + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1, policy_econ_lag1],
                 data = eha_b %>% filter(is_mandate == 1L), cluster = ~State)
m_hom_9 <- feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
                   State + Policy^Year + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1, policy_econ_lag1],
                 data = eha_b %>% filter(is_mandate == 0L), cluster = ~State)

hom_df <- bind_rows(
  tidy_fe(m_hom_0, "H0_Naive_Top5"),
  tidy_fe(m_hom_1, "H1_PolSlopes_Mass_Top5"),
  tidy_fe(m_hom_2, "H2_PolSlopes_MassPol_Top5"),
  tidy_fe(m_hom_3, "H3_PolSlopes_MassPol_Kern"),
  tidy_fe(m_hom_4, "H4_PolSlopes_PlaceboLead_Top5"),
  tidy_fe(m_hom_5, "H5_PolSlopes_PlaceboLead_Kern"),
  tidy_fe(m_hom_6, "H6_PolSlopes_3Eras_Kern"),
  tidy_fe(m_hom_7, "H7_PolSlopes_SameVsOpp_Nbr"),
  tidy_fe(m_hom_8, "H8_PolSlopes_MandatesOnly"),
  tidy_fe(m_hom_9, "H9_PolSlopes_NonMandatesOnly")
)
write.csv(hom_df, file.path(out_dir, "hunt9_pass2_diffusion_homophily_killtest.csv"), row.names = FALSE)
cat("--- SUITE A: HOMOPHILY KILL-TEST RESULTS ---\n")
print(as.data.frame(hom_df %>% filter(grepl("nbr|nonnbr", term)) %>%
                      mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# Random-Network Permutation Test (200 draws) on H3 (nbr_share_lag1 + nonnbr_kern_lag1 with Policy-specific slopes)
# Permute State identities inside the peer/neighbor lookup while keeping own State's adopt & covariates fixed!
cat("\nRunning 200-draw Random-Network Permutation Test on H3...\n")
set.seed(202609)
obs_nbr_t  <- coeftable(m_hom_3)["nbr_share_lag1", "t value"]
obs_kern_t <- coeftable(m_hom_3)["nonnbr_kern_lag1", "t value"]
obs_nbr_b  <- coeftable(m_hom_3)["nbr_share_lag1", "Estimate"]
obs_kern_b <- coeftable(m_hom_3)["nonnbr_kern_lag1", "Estimate"]

# Fast state-level permutation of peer-exposure columns across states within each (Policy, Year)
# Wait: better to assign each state s a random state's peer vector (fixed permutation pi(s) across all Policy-Years!)
# That preserves the exact within-state serial and cross-policy correlation structure!
st_vec <- sort(unique(eha_b$State))
ri_mat <- matrix(NA_real_, nrow = 200, ncol = 4,
                 dimnames = list(NULL, c("b_nbr", "t_nbr", "b_kern", "t_kern")))
peer_lookup <- eha_b %>% select(State, Year, Policy, nbr_share_lag1, nonnbr_kern_lag1)

for (r in 1:200) {
  perm_map <- tibble(State = st_vec, PermState = sample(st_vec))
  eha_perm <- eha_b %>%
    select(State, Year, Policy, adopt, mass_cult_lag1, mass_econ_lag1, policy_soc_lag1, policy_econ_lag1) %>%
    left_join(perm_map, by = "State") %>%
    left_join(peer_lookup, by = c("PermState" = "State", "Year" = "Year", "Policy" = "Policy"))
  m_r <- tryCatch(
    feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 | State + Policy^Year + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1, policy_econ_lag1],
          data = eha_perm, cluster = ~State),
    error = function(e) NULL
  )
  if (!is.null(m_r)) {
    ct <- coeftable(m_r)
    ri_mat[r, ] <- c(ct["nbr_share_lag1", 1], ct["nbr_share_lag1", 3],
                     ct["nonnbr_kern_lag1", 1], ct["nonnbr_kern_lag1", 3])
  }
}
ri_df <- as_tibble(ri_mat) %>% filter(!is.na(b_nbr))
ri_p_nbr  <- mean(abs(ri_df$t_nbr) >= abs(obs_nbr_t))
ri_p_kern <- mean(abs(ri_df$t_kern) >= abs(obs_kern_t))
cat(sprintf("H3 RI (200 state-network permutations): nbr_share obs_b=%.4f obs_t=%.3f RI_p=%.3f | nonnbr_kern obs_b=%.4f obs_t=%.3f RI_p=%.3f\n",
            obs_nbr_b, obs_nbr_t, ri_p_nbr, obs_kern_b, obs_kern_t, ri_p_kern))

# ==============================================================================
# SUITE B: CONTIGUOUS BORDER-PAIRS STRESS-TESTING (CONTROLS, LEADS, LOSO, LORO)
# ==============================================================================
cat("\n====================================================================\n")
cat("SUITE B: BORDER-PAIRS DLR — JOINT HORSE-RACES, LEADS, LOSO, LORO\n")
cat("====================================================================\n")

pair_stack <- bind_rows(
  b_disc %>% transmute(PairID, State = State1, Partner = State2),
  b_disc %>% transmute(PairID, State = State2, Partner = State1)
) %>%
  left_join(deg_tbl, by = "State") %>%
  mutate(w_invdeg = 1 / n_nbrs) %>%
  inner_join(p, by = "State", relationship = "many-to-many") %>%
  left_join(state_reg %>% rename(PartnerRegion = CensusRegion), by = c("Partner" = "State"))

# B1: JOINT HORSE-RACES inside PairID^State + PairID^Year FE!
cat("--- B1: JOINT HORSE-RACES (Weighted DLR, PairID^State + PairID^Year, cluster ~State+PairID) ---\n")

# Horse-race 1: Politics -> Policy (Cultural vs Economic mass opinion vs Legislative Ideology vs Partisan Control)
hr_pol_list <- lapply(c("Pol_MandateCount", "RPS_binding", "Pol_IncentiveEffCount", "climate_irt", "EERS_target"), function(yv) {
  m <- feols(as.formula(paste0(yv, " ~ mass_cult_con_lag1 + mass_econ_con_lag1 + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 + log_RealGDP_pc | PairID^State + PairID^Year")),
             data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID)
  tidy_fe(m, paste0("HR_Pol_", yv), list(y = yv))
})
hr_pol_df <- bind_rows(hr_pol_list)
print(as.data.frame(hr_pol_df %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# Horse-race 2: Electricity Rate Shifting (log_Elec_ResInd_Ratio, log_Price_Elec_Res, log_Price_Elec_Ind, Price_Elec_Res, Price_Elec_Ind)
# Putting UtilityDereg + RPS_binding_lag1 + EERS_target_lag1 + climate_irt_lag1 + controls TOGETHER!
hr_rate_list <- lapply(c("log_Elec_ResInd_Ratio", "log_Price_Elec_Res", "log_Price_Elec_Ind", "Price_Elec_Res", "Price_Elec_Ind"), function(yv) {
  m1 <- feols(as.formula(paste0(yv, " ~ UtilityDereg + RPS_binding_lag1 + EERS_target_lag1 | PairID^State + PairID^Year")),
              data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID)
  m2 <- feols(as.formula(paste0(yv, " ~ UtilityDereg + RPS_binding_lag1 + EERS_target_lag1 + log_RealGDP_pc + CDD_z + HDD_z + Ideology_lag1 | PairID^State + PairID^Year")),
              data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID)
  bind_rows(
    tidy_fe(m1, paste0("HR_Rate_Base_", yv), list(y = yv)),
    tidy_fe(m2, paste0("HR_Rate_Ctrl_", yv), list(y = yv))
  )
})
hr_rate_df <- bind_rows(hr_rate_list)
cat("\n--- B1b: ELECTRICITY RATE-SHIFTING JOINT HORSE-RACE (UtilityDereg + RPS + EERS) ---\n")
print(as.data.frame(hr_rate_df %>% filter(term %in% c("UtilityDereg", "RPS_binding_lag1", "EERS_target_lag1")) %>%
                      mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# Horse-race 3: Emissions (log_Elec_CO2_pc, Elec_CarbonIntensity_t_per_MWh) & Solar & MotorGas with full controls!
hr_out_list <- list(
  tidy_fe(feols(log_Elec_CO2_pc ~ EERS_target_lag1 + RPS_binding_lag1 + UtilityDereg + log_RealGDP_pc + CDD_z + HDD_z + Ideology_lag1 | PairID^State + PairID^Year,
                data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), "HR_ElecCO2_Joint"),
  tidy_fe(feols(log_Elec_CO2_pc ~ climate_irt_lag1 + UtilityDereg + log_RealGDP_pc + CDD_z + HDD_z + Ideology_lag1 | PairID^State + PairID^Year,
                data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), "HR_ElecCO2_IRT"),
  tidy_fe(feols(Solar_Res_pc_MMBtu ~ RPS_binding_lag1 + EERS_target_lag1 + UtilityDereg + log_RealGDP_pc + Ideology_lag1 | PairID^State + PairID^Year,
                data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), "HR_SolarRes_Joint"),
  tidy_fe(feols(log_Solar_Res_pc ~ RPS_binding_lag1 + EERS_target_lag1 + UtilityDereg + log_RealGDP_pc + Ideology_lag1 | PairID^State + PairID^Year,
                data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), "HR_logSolarRes_Joint"),
  tidy_fe(feols(Gen_Solar_Share ~ climate_irt_lag1 + UtilityDereg + log_RealGDP_pc + Ideology_lag1 | PairID^State + PairID^Year,
                data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), "HR_GenSolar_IRT"),
  tidy_fe(feols(MotorGas_pc_MMBtu ~ GasTax_lag1 + log_RealGDP_pc + CDD_z + HDD_z + Ideology_lag1 | PairID^State + PairID^Year,
                data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), "HR_MotorGas_Ctrl"),
  tidy_fe(feols(log_MotorGas_pc ~ GasTax_lag1 + log_RealGDP_pc + CDD_z + HDD_z + Ideology_lag1 | PairID^State + PairID^Year,
                data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), "HR_logMotorGas_Ctrl"),
  tidy_fe(feols(GasTax ~ Polarization_lag1 + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 + log_RealGDP_pc | PairID^State + PairID^Year,
                data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), "HR_GasTax_PolarCtrl")
)
hr_out_df <- bind_rows(hr_out_list)
cat("\n--- B1c: OTHER TOP BORDER-PAIR OUTCOMES WITH CONTROLS ---\n")
print(as.data.frame(hr_out_df %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

write.csv(bind_rows(hr_pol_df, hr_rate_df, hr_out_df),
          file.path(out_dir, "hunt9_pass2_border_horseraces.csv"), row.names = FALSE)

# B2: COMPREHENSIVE DIAGNOSTIC BATTERY (Controls + Lead Placebo + LOSO + LORO + Sub-Periods)
#     for the top 10 Border-Pair DLR Candidates!
candidates <- tribble(
  ~cid, ~y,                      ~x,                   ~x_lead,             ~ctrls,
  "C1", "log_Elec_ResInd_Ratio", "UtilityDereg",       "UtilityDereg_lead2","log_RealGDP_pc + CDD_z + HDD_z + RPS_binding_lag1",
  "C2", "log_Elec_ResInd_Ratio", "RPS_binding_lag1",   "RPS_binding_lead1", "log_RealGDP_pc + CDD_z + HDD_z + UtilityDereg",
  "C3", "log_Elec_ResInd_Ratio", "EERS_target_lag1",   "EERS_target_lead1", "log_RealGDP_pc + CDD_z + HDD_z + UtilityDereg",
  "C4", "Price_Elec_Ind",        "UtilityDereg",       "UtilityDereg_lead2","log_RealGDP_pc + CDD_z + HDD_z + RPS_binding_lag1",
  "C5", "Solar_Res_pc_MMBtu",    "RPS_binding_lag1",   "RPS_binding_lead1", "log_RealGDP_pc + Ideology_lag1",
  "C6", "Gen_Solar_Share",       "climate_irt_lag1",   "climate_irt_lead1", "log_RealGDP_pc + Ideology_lag1",
  "C7", "log_Elec_CO2_pc",       "EERS_target_lag1",   "EERS_target_lead1", "log_RealGDP_pc + CDD_z + HDD_z + UtilityDereg",
  "C8", "log_Elec_CO2_pc",       "climate_irt_lag1",   "climate_irt_lead1", "log_RealGDP_pc + CDD_z + HDD_z + UtilityDereg",
  "C9", "MotorGas_pc_MMBtu",     "GasTax_lag1",        "GasTax_lead1",      "log_RealGDP_pc + CDD_z + HDD_z + Ideology_lag1",
  "C10","Pol_MandateCount",      "mass_cult_con_lag1", "mass_cult_con_lead1","mass_econ_con_lag1 + Ideology_lag1 + log_RealGDP_pc",
  "C11","RPS_binding",           "mass_cult_con_lag1", "mass_cult_con_lead1","mass_econ_con_lag1 + Ideology_lag1 + log_RealGDP_pc",
  "C12","GasTax",                "Polarization_lag1",  "Polarization_lead1","Ideology_lag1 + log_RealGDP_pc"
)

cat("\n--- B2: FULL STRESS BATTERY (BASELINE, CTRLS, LEAD PLACEBO, LOSO, LORO, ERA SPLIT) ---\n")
diag_summary <- list()
loso_all <- list()

for (i in seq_len(nrow(candidates))) {
  cid <- candidates$cid[i]
  yv  <- candidates$y[i]
  xv  <- candidates$x[i]
  xl  <- candidates$x_lead[i]
  ct  <- candidates$ctrls[i]
  
  f_base <- as.formula(paste0(yv, " ~ ", xv, " | PairID^State + PairID^Year"))
  f_ctrl <- as.formula(paste0(yv, " ~ ", xv, " + ", ct, " | PairID^State + PairID^Year"))
  f_lead <- as.formula(paste0(yv, " ~ ", xv, " + ", xl, " | PairID^State + PairID^Year"))
  
  m_base <- feols(f_base, data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID)
  m_ctrl <- feols(f_ctrl, data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID)
  m_lead <- feols(f_lead, data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID)
  
  # Era splits (1998-2007 vs 2008-2016)
  m_pre  <- tryCatch(feols(f_base, data = pair_stack %>% filter(Year <= 2007), weights = ~w_invdeg, cluster = ~State + PairID), error = function(e) NULL)
  m_post <- tryCatch(feols(f_base, data = pair_stack %>% filter(Year >= 2008), weights = ~w_invdeg, cluster = ~State + PairID), error = function(e) NULL)
  
  # LOSO across all 38 border discovery states (drop ALL pairs involving state s!)
  loso_i <- map_dfr(border_states, function(st_drop) {
    d_sub <- pair_stack %>% filter(State != st_drop & Partner != st_drop)
    m_s <- tryCatch(feols(f_base, data = d_sub, weights = ~w_invdeg, cluster = ~State + PairID), error = function(e) NULL)
    if (is.null(m_s)) return(NULL)
    c_s <- coeftable(m_s)[xv, ]
    tibble(cid = cid, dropped = st_drop, est = c_s[1], se = c_s[2], t = c_s[3], p = c_s[4])
  })
  loso_all[[cid]] <- loso_i
  
  # LORO across 4 Census Regions (drop ALL pairs where EITHER state is in region r!)
  loro_i <- map_dfr(unique(state_reg$CensusRegion), function(reg_drop) {
    d_sub <- pair_stack %>% filter(CensusRegion != reg_drop & PartnerRegion != reg_drop)
    m_r <- tryCatch(feols(f_base, data = d_sub, weights = ~w_invdeg, cluster = ~State + PairID), error = function(e) NULL)
    if (is.null(m_r)) return(NULL)
    c_r <- coeftable(m_r)[xv, ]
    tibble(region = reg_drop, est = c_r[1], t = c_r[3], p = c_r[4])
  })
  
  cb <- coeftable(m_base)[xv, ]
  cc <- coeftable(m_ctrl)[xv, ]
  cl_x <- coeftable(m_lead)[xv, ]
  cl_l <- coeftable(m_lead)[xl, ]
  
  worst_loso <- loso_i %>% slice_min(abs(t), n = 1)
  worst_loro <- loro_i %>% slice_min(abs(t), n = 1)
  
  diag_summary[[cid]] <- tibble(
    cid = cid, y = yv, x = xv,
    b_base = cb[1], t_base = cb[3], p_base = cb[4],
    b_ctrl = cc[1], t_ctrl = cc[3], p_ctrl = cc[4],
    b_x_wlead = cl_x[1], t_x_wlead = cl_x[3],
    b_lead = cl_l[1], t_lead = cl_l[3], p_lead = cl_l[4],
    loso_min_abs_t = abs(worst_loso$t[1]),
    loso_worst_st = worst_loso$dropped[1],
    loso_all_p05 = all(loso_i$p < 0.05),
    loro_min_abs_t = abs(worst_loro$t[1]),
    loro_worst_reg = worst_loro$region[1],
    t_pre07 = if (!is.null(m_pre)) coeftable(m_pre)[xv, 3] else NA_real_,
    t_post08 = if (!is.null(m_post)) coeftable(m_post)[xv, 3] else NA_real_
  )
}

diag_df <- bind_rows(diag_summary)
write.csv(diag_df, file.path(out_dir, "hunt9_pass2_border_stress_summary.csv"), row.names = FALSE)
write.csv(bind_rows(loso_all), file.path(out_dir, "hunt9_pass2_border_loso_detail.csv"), row.names = FALSE)

print(as.data.frame(diag_df %>%
                      select(cid, y, x, b_base, t_base, t_ctrl, t_x_wlead, t_lead,
                             loso_min_abs_t, loso_worst_st, loro_min_abs_t, loro_worst_reg, t_pre07, t_post08) %>%
                      mutate(across(where(is.numeric), ~round(.x, 3)))))

# ==============================================================================
# SUITE C: CROSS-BORDER SPILLOVERS STRESS-TEST (LEADS, CONTROLS, LOSO, ASYMMETRY)
# ==============================================================================
cat("\n====================================================================\n")
cat("SUITE C: CROSS-BORDER SPILLOVERS — LEADS, CONTROLS, LOSO & ASYMMETRY\n")
cat("====================================================================\n")

nbr_pol_yr <- adj_disc %>%
  inner_join(p %>% select(Neighbor = State, Year,
                          n_irt_lag1 = climate_irt_lag1, n_irt_lead1 = climate_irt_lead1,
                          n_rps_lag1 = RPS_binding_lag1, n_rps_lead1 = RPS_binding_lead1,
                          n_eers_lag1 = EERS_target_lag1, n_eers_lead1 = EERS_target_lead1,
                          n_dereg = UtilityDereg, n_dereg_lead2 = UtilityDereg_lead2,
                          n_gastax_lag1 = GasTax_lag1, n_gastax_lead1 = GasTax_lead1),
             by = "Neighbor", relationship = "many-to-many") %>%
  group_by(State, Year) %>%
  summarise(across(starts_with("n_"), ~mean(.x, na.rm = TRUE)), .groups = "drop")

p_spill <- p %>% filter(State %in% border_states) %>% left_join(nbr_pol_yr, by = c("State", "Year"))

spill_cands <- tribble(
  ~sid, ~y,                             ~own_x,             ~nbr_x,        ~nbr_lead,
  "S1", "Price_Elec_Ind",               "EERS_target_lag1", "n_eers_lag1", "n_eers_lead1",
  "S2", "Price_Elec_Res",               "climate_irt_lag1", "n_irt_lag1",  "n_irt_lead1",
  "S3", "Price_Elec_Ind",               "climate_irt_lag1", "n_irt_lag1",  "n_irt_lead1",
  "S4", "Price_Elec_Ind",               "RPS_binding_lag1", "n_rps_lag1",  "n_rps_lead1",
  "S5", "Gen_Solar_Share",              "RPS_binding_lag1", "n_rps_lag1",  "n_rps_lead1",
  "S6", "Gen_Coal_Share",               "EERS_target_lag1", "n_eers_lag1", "n_eers_lead1",
  "S7", "Elec_CarbonIntensity_t_per_MWh","EERS_target_lag1","n_eers_lag1", "n_eers_lead1",
  "S8", "log_Elec_CO2_pc",              "EERS_target_lag1", "n_eers_lag1", "n_eers_lead1",
  "S9", "log_Gen_Total_MWh",            "UtilityDereg",     "n_dereg",     "n_dereg_lead2",
  "S10","Gen_Wind_Share",               "UtilityDereg",     "n_dereg",     "n_dereg_lead2",
  "S11","MotorGas_pc_MMBtu",            "GasTax_lag1",      "n_gastax_lag1","n_gastax_lead1"
)

spill_stress <- pmap_dfr(spill_cands, function(sid, y, own_x, nbr_x, nbr_lead) {
  f_ry   <- as.formula(paste0(y, " ~ ", own_x, " + ", nbr_x, " | State + CensusRegion^Year"))
  f_ctrl <- as.formula(paste0(y, " ~ ", own_x, " + ", nbr_x, " + log_RealGDP_pc + CDD_z + HDD_z + Gas_Coal_PriceRatio + UtilityDereg | State + CensusRegion^Year"))
  f_lead <- as.formula(paste0(y, " ~ ", own_x, " + ", nbr_x, " + ", nbr_lead, " | State + CensusRegion^Year"))
  if (own_x == "UtilityDereg") {
    f_ctrl <- as.formula(paste0(y, " ~ ", own_x, " + ", nbr_x, " + log_RealGDP_pc + CDD_z + HDD_z + Gas_Coal_PriceRatio | State + CensusRegion^Year"))
  }
  m1 <- feols(f_ry,   data = p_spill, cluster = ~State)
  m2 <- feols(f_ctrl, data = p_spill, cluster = ~State)
  m3 <- feols(f_lead, data = p_spill, cluster = ~State)
  
  # LOSO on State + Region^Year
  loso_t <- sapply(border_states, function(st_drop) {
    ms <- tryCatch(feols(f_ry, data = p_spill %>% filter(State != st_drop), cluster = ~State), error = function(e) NULL)
    if (is.null(ms)) NA_real_ else coeftable(ms)[nbr_x, 3]
  })
  worst_idx <- which.min(abs(loso_t))
  
  tibble(
    sid = sid, y = y, policy = own_x,
    b_own = coeftable(m1)[own_x, 1], t_own = coeftable(m1)[own_x, 3],
    b_nbr_ry = coeftable(m1)[nbr_x, 1], t_nbr_ry = coeftable(m1)[nbr_x, 3], p_nbr_ry = coeftable(m1)[nbr_x, 4],
    b_nbr_ctrl = coeftable(m2)[nbr_x, 1], t_nbr_ctrl = coeftable(m2)[nbr_x, 3],
    t_nbr_wlead = coeftable(m3)[nbr_x, 3], t_lead = coeftable(m3)[nbr_lead, 3],
    loso_min_abs_t = min(abs(loso_t), na.rm = TRUE),
    loso_worst_st = border_states[worst_idx]
  )
})
write.csv(spill_stress, file.path(out_dir, "hunt9_pass2_spillover_stress.csv"), row.names = FALSE)
print(as.data.frame(spill_stress %>% mutate(across(where(is.numeric), ~round(.x, 3)))))

cat("\nDONE: Hunt 9 Pass 2 Stress-Testing Complete!\n")
