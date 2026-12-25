#!/usr/bin/env Rscript
# ==============================================================================
# Wave-2 Hunter 9 — PASS 3: SURGICAL FORENSICS, EVENT STUDIES & FALSIFICATIONS
# Strict Discovery Split ONLY (40 discovery states, Year <= 2016)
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
    EERS_target_lag1 = lag(EERS_target, 1),
    EERS_target_lead1 = lead(EERS_target, 1),
    GasTax_lag1 = lag(GasTax, 1),
    GasTax_lead1 = lead(GasTax, 1),
    GasTax_lead2 = lead(GasTax, 2),
    d_GasTax = GasTax - GasTax_lag1,
    d_GasTax_lag1 = lag(d_GasTax, 1),
    # Cumulative statutory hikes (positive jumps > 0.01) vs passive drift
    stat_hike_yr = as.integer(!is.na(d_GasTax) & d_GasTax > 0.01),
    cum_stat_hike = cumsum(if_else(!is.na(d_GasTax) & d_GasTax > 0.01, d_GasTax, 0)),
    cum_stat_hike_lag1 = lag(cum_stat_hike, 1),
    UtilityDereg_lag1 = lag(UtilityDereg, 1),
    d_UtilityDereg = UtilityDereg - UtilityDereg_lag1,
    RPS_mand_bin = as.integer(w4_environment_state_rps_21 >= 2),
    EERS_bin = as.integer(!is.na(EERS_target) & EERS_target > 0),
    log_Elec_CO2_pc = log(Elec_CO2_pc),
    log_NonElec_CO2_pc = log(NonElec_CO2_pc),
    log_RealGDP_pc = log(RealGDPPerCapita_2012USD),
    log_Gen_pc = log(Gen_Total_MWh / Pop_Thousands),
    log_CarbonInt = log(Elec_CarbonIntensity_t_per_MWh),
    log_Elec_Res_pc = log(Elec_Res_pc_MMBtu),
    log_Elec_Ind_pc = log(Elec_Ind_pc_MMBtu),
    log_Elec_Com_pc = log(Elec_Com_BBtu / Pop_Thousands),
    log_MotorGas_pc = log(MotorGas_pc_MMBtu),
    log_Diesel_pc = log(Diesel_pc_MMBtu),
    log_Trans_pc = log(Trans_pc_MMBtu),
    log_Price_Elec_Res = log(Price_Elec_Res),
    log_Price_Elec_Ind = log(Price_Elec_Ind),
    log_Solar_Util_pc = log1p(Solar_Util_pc_MMBtu),
    log_Solar_Res_pc = log1p(Solar_Res_pc_MMBtu)
  ) %>%
  ungroup()

tidy_fe <- function(mod, label = "", extra = list()) {
  if (is.null(mod)) return(tibble())
  ct <- coeftable(mod)
  if (is.null(ct) || nrow(ct) == 0) return(tibble())
  df <- tibble(
    model = label, term = rownames(ct),
    est = ct[, 1], se = ct[, 2], t = ct[, 3], p = ct[, 4], n = nobs(mod)
  )
  for (nm in names(extra)) df[[nm]] <- extra[[nm]]
  df
}

pair_stack <- bind_rows(
  b_disc %>% transmute(PairID, State = State1, Partner = State2),
  b_disc %>% transmute(PairID, State = State2, Partner = State1)
) %>%
  left_join(deg_tbl, by = "State") %>%
  mutate(w_invdeg = 1 / n_nbrs) %>%
  inner_join(p, by = "State", relationship = "many-to-many")

# ==============================================================================
# TEST 1: DIFFUSION NONLINEAR HOMOPHILY KILL-TEST (Policy x Quintile + t+2/t+3 Leads)
# ==============================================================================
cat("\n====================================================================\n")
cat("TEST 1: DIFFUSION — NONLINEAR HOMOPHILY & MULTI-LEAD FALSIFICATION\n")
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
    ideol_q5 = ntile(mass_comp_z, 5)
  ) %>%
  ungroup() %>%
  group_by(State) %>%
  mutate(
    mass_cult_lag1 = lag(mass_cult_con_est, 1),
    mass_econ_lag1 = lag(mass_econ_con_est, 1),
    mass_comp_z_lag1 = lag(mass_comp_z, 1),
    ideol_q5_lag1 = lag(ideol_q5, 1),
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

all_pairs_40 <- expand_grid(State = disc_states, Peer = disc_states) %>%
  filter(State != Peer) %>%
  left_join(adj_disc %>% transmute(State, Peer = Neighbor, is_nbr = 1L), by = c("State", "Peer")) %>%
  mutate(is_nbr = replace_na(is_nbr, 0L))

peer_net_list <- setNames(vector("list", length(1970:2016)), as.character(1970:2016))
for (yr in 1970:2016) {
  sub_cw <- cw_raw %>% filter(Year == yr) %>% select(State, mass_comp_z_lag1)
  peer_net_list[[as.character(yr)]] <- all_pairs_40 %>%
    left_join(sub_cw, by = "State") %>%
    left_join(sub_cw, by = c("Peer" = "State"), suffix = c("_s", "_p")) %>%
    mutate(ideol_dist = abs(mass_comp_z_lag1_s - mass_comp_z_lag1_p)) %>%
    group_by(State) %>%
    mutate(w_kern = if_else(is_nbr == 0L, exp(-0.5 * (ideol_dist / 0.5)^2), 0)) %>%
    mutate(w_kern = w_kern / sum(w_kern, na.rm = TRUE)) %>%
    ungroup() %>%
    select(State, Peer, is_nbr, w_kern)
}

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
      adopted_lead2 = lead(adopted, 2),
      adopted_lead3 = lead(adopted, 3),
      new_adopt_lead1 = as.integer(!is.na(adopted_lead1) & adopted_lead1 == 1 & adopted == 0),
      new_adopt_lead2 = as.integer(!is.na(adopted_lead2) & adopted_lead2 == 1 & adopted_lead1 == 0),
      new_adopt_lead3 = as.integer(!is.na(adopted_lead3) & adopted_lead3 == 1 & adopted_lead2 == 0),
      ever_adopted_lag1 = cummax(replace_na(adopted_lag1, 0L))
    ) %>%
    ungroup()
  yrs_p <- sort(unique(df_p$Year[df_p$Year >= 1970 & !is.na(df_p$adopted_lag1)]))
  bind_rows(lapply(yrs_p, function(yr) {
    sub_y <- df_p %>% filter(Year == yr)
    if (sum(sub_y$adopted_lag1 == 1, na.rm = TRUE) == 0) return(NULL)
    joined <- peer_net_list[[as.character(yr)]] %>%
      inner_join(sub_y %>% select(Peer = State, p_lag1 = adopted_lag1,
                                  p_nl1 = new_adopt_lead1, p_nl2 = new_adopt_lead2, p_nl3 = new_adopt_lead3),
                 by = "Peer")
    exp_y <- joined %>%
      group_by(State) %>%
      summarise(
        n_nbr = sum(is_nbr == 1L),
        nbr_share_lag1  = if_else(n_nbr > 0, sum(is_nbr * p_lag1) / n_nbr, NA_real_),
        nonnbr_kern_lag1 = sum(w_kern * p_lag1),
        nonnbr_kern_nl1  = sum(w_kern * p_nl1, na.rm = TRUE),
        nonnbr_kern_nl2  = sum(w_kern * p_nl2, na.rm = TRUE),
        nonnbr_kern_nl3  = sum(w_kern * p_nl3, na.rm = TRUE),
        nbr_nl1 = if_else(n_nbr > 0, sum(is_nbr * p_nl1, na.rm = TRUE) / n_nbr, NA_real_),
        nbr_nl2 = if_else(n_nbr > 0, sum(is_nbr * p_nl2, na.rm = TRUE) / n_nbr, NA_real_),
        .groups = "drop"
      )
    sub_y %>% filter(ever_adopted_lag1 == 0L) %>%
      transmute(State, Year, Policy = pcol, adopt = adopted) %>%
      left_join(exp_y, by = "State")
  }))
})

eha_b <- bind_rows(eha_list) %>%
  left_join(cw_raw %>% select(State, Year, mass_cult_lag1, mass_econ_lag1, mass_comp_z_lag1,
                              ideol_q5_lag1, policy_econ_lag1, policy_soc_lag1), by = c("State", "Year")) %>%
  left_join(state_reg, by = "State") %>%
  filter(!is.na(nbr_share_lag1)) %>%
  mutate(
    mass_cult_sq = mass_cult_lag1^2,
    mass_econ_sq = mass_econ_lag1^2,
    era3 = case_when(Year <= 1999 ~ "1_Pre2000", Year <= 2007 ~ "2_2000_2007", TRUE ~ "3_2008_2016")
  )

t1_res <- bind_rows(
  tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
                  State + Policy^Year + Policy^ideol_q5_lag1,
                data = eha_b, cluster = ~State), "T1a_PolQuintileFE"),
  tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
                  State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                data = eha_b, cluster = ~State), "T1b_PolQuintile_Quad_FE"),
  tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
                  State + Policy^Year + Policy^ideol_q5_lag1 + Policy^CensusRegion + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1],
                data = eha_b, cluster = ~State), "T1c_PolQuintile_PolRegion_FE"),
  tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + nonnbr_kern_nl1 + nonnbr_kern_nl2 + nonnbr_kern_nl3 |
                  State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1],
                data = eha_b %>% filter(Year <= 2013), cluster = ~State), "T1d_MultiLead_Falsification"),
  tidy_fe(feols(adopt ~ i(era3, nbr_share_lag1) + i(era3, nonnbr_kern_lag1) |
                  State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1],
                data = eha_b, cluster = ~State), "T1e_3Eras_PolQuintileFE")
)
write.csv(t1_res, file.path(out_dir, "hunt9_pass3_t1_diffusion_homophily.csv"), row.names = FALSE)
print(as.data.frame(t1_res %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# ==============================================================================
# TEST 2: UTILITY DEREGULATION -> RATE COMPRESSION EVENT STUDY & SWITCH ANATOMY
# ==============================================================================
cat("\n====================================================================\n")
cat("TEST 2: UTILITY DEREGULATION SWITCH ANATOMY & BORDER-PAIR EVENT STUDY\n")
cat("====================================================================\n")

dereg_switches <- p %>%
  filter(!is.na(d_UtilityDereg) & d_UtilityDereg != 0) %>%
  select(State, Year, UtilityDereg_lag1, UtilityDereg, d_UtilityDereg,
         Price_Elec_Res, Price_Elec_Ind, log_Elec_ResInd_Ratio)
cat("ALL UtilityDereg switches in Discovery (1998-2016):\n")
print(as.data.frame(dereg_switches))

# First year of Deregulation (0->1) for each state that switches IN-SAMPLE (1999-2016)
first_dereg <- p %>%
  filter(d_UtilityDereg == 1) %>%
  group_by(State) %>%
  summarise(dereg_yr = min(Year), .groups = "drop")
# Also check states ALREADY deregulated in 1998 (always-treated) and states that REVERTED (1->0)
ever_dereg_98 <- p %>% filter(Year == 1998, UtilityDereg == 1) %>% pull(State)
revert_dereg  <- p %>% filter(d_UtilityDereg == -1) %>% select(State, revert_yr = Year)
cat("Already deregulated in 1998:", paste(ever_dereg_98, collapse = ","), "\n")
cat("In-sample adopters (0->1):", paste(paste0(first_dereg$State, "(", first_dereg$dereg_yr, ")"), collapse = ", "), "\n")
cat("In-sample reverters (1->0):", paste(paste0(revert_dereg$State, "(", revert_dereg$revert_yr, ")"), collapse = ", "), "\n")

# Clean border-pair event study for IN-SAMPLE Deregulation ADOPTERS (excluding reverters after reversal, or keeping full panel)
ps_dereg <- pair_stack %>%
  left_join(first_dereg, by = "State") %>%
  left_join(first_dereg %>% rename(partner_dereg_yr = dereg_yr), by = c("Partner" = "State")) %>%
  mutate(
    # Clean event time for in-sample adopters (binned at -4 and +6)
    rel_dereg = if_else(!is.na(dereg_yr), pmax(-4L, pmin(6L, as.integer(Year - dereg_yr))), -999L)
  )

# Also check Separate 0->1 vs 1->0 effects inside DLR!
p_dereg_sep <- p %>%
  group_by(State) %>%
  mutate(
    dereg_adopt_ever = as.integer(cumsum(replace_na(as.integer(d_UtilityDereg == 1), 0L)) > 0),
    dereg_revert_ever = as.integer(cumsum(replace_na(as.integer(d_UtilityDereg == -1), 0L)) > 0)
  ) %>%
  ungroup()
ps_dereg_sep <- pair_stack %>%
  left_join(p_dereg_sep %>% select(State, Year, dereg_adopt_ever, dereg_revert_ever), by = c("State", "Year"))

m_dereg_sep <- feols(log_Elec_ResInd_Ratio ~ dereg_adopt_ever + dereg_revert_ever + log_RealGDP_pc + CDD_z + HDD_z + RPS_binding_lag1 |
                       PairID^State + PairID^Year,
                     data = ps_dereg_sep, weights = ~w_invdeg, cluster = ~State + PairID)
cat("\nSeparate 0->1 (Adoption) vs 1->0 (Reversal/Suspension) in Border-Pair DLR:\n")
print(as.data.frame(tidy_fe(m_dereg_sep, "Dereg_Adopt_vs_Revert") %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# Event study on in-sample adopters vs never-deregulated neighbors (exclude pairs where both switch or always-deregulated)
ps_dereg_es <- ps_dereg %>%
  filter(!(State %in% ever_dereg_98), !(Partner %in% ever_dereg_98)) %>%
  filter(!(State %in% revert_dereg$State & Year >= revert_dereg$revert_yr[match(State, revert_dereg$State)]))

m_es_dereg <- feols(log_Elec_ResInd_Ratio ~ i(rel_dereg, ref = c(-1, -999)) + log_RealGDP_pc + CDD_z + HDD_z + RPS_binding_lag1 |
                      PairID^State + PairID^Year,
                    data = ps_dereg_es, weights = ~w_invdeg, cluster = ~State + PairID)
m_es_dereg_ind <- feols(log_Price_Elec_Ind ~ i(rel_dereg, ref = c(-1, -999)) + log_RealGDP_pc + CDD_z + HDD_z + RPS_binding_lag1 |
                          PairID^State + PairID^Year,
                        data = ps_dereg_es, weights = ~w_invdeg, cluster = ~State + PairID)
m_es_dereg_res <- feols(log_Price_Elec_Res ~ i(rel_dereg, ref = c(-1, -999)) + log_RealGDP_pc + CDD_z + HDD_z + RPS_binding_lag1 |
                          PairID^State + PairID^Year,
                        data = ps_dereg_es, weights = ~w_invdeg, cluster = ~State + PairID)

es_dereg_df <- bind_rows(
  tidy_fe(m_es_dereg,     "ES_Dereg_ResIndRatio"),
  tidy_fe(m_es_dereg_ind, "ES_Dereg_logPriceInd"),
  tidy_fe(m_es_dereg_res, "ES_Dereg_logPriceRes")
) %>% filter(grepl("rel_dereg", term))
write.csv(es_dereg_df, file.path(out_dir, "hunt9_pass3_t2_dereg_eventstudy.csv"), row.names = FALSE)
cat("\nClean Border-Pair Event Study around Deregulation Adoption (0->1, ref = t-1):\n")
print(as.data.frame(es_dereg_df %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# ==============================================================================
# TEST 3: BINARY RPS & EERS ENACTMENT EVENT STUDY ON log_Elec_ResInd_Ratio
# ==============================================================================
cat("\n====================================================================\n")
cat("TEST 3: BINARY MANDATORY RPS & EERS EVENT STUDY ON RATE SHIFTING\n")
cat("====================================================================\n")

first_rps <- p %>%
  group_by(State) %>%
  summarise(
    rps_yr = if (any(RPS_mand_bin == 1, na.rm = TRUE)) min(Year[RPS_mand_bin == 1], na.rm = TRUE) else NA_integer_,
    .groups = "drop"
  ) %>%
  filter(!is.na(rps_yr), rps_yr >= 1999) # in-sample adopters

first_eers <- p %>%
  group_by(State) %>%
  summarise(
    eers_yr = if (any(EERS_bin == 1, na.rm = TRUE)) min(Year[EERS_bin == 1], na.rm = TRUE) else NA_integer_,
    .groups = "drop"
  ) %>%
  filter(!is.na(eers_yr), eers_yr >= 2001) # in-sample adopters (EERS starts 2000)

cat("In-sample mandatory RPS adopters (N=", nrow(first_rps), "):", paste(paste0(first_rps$State, "(", first_rps$rps_yr, ")"), collapse=", "), "\n")
cat("In-sample EERS adopters (N=", nrow(first_eers), "):", paste(paste0(first_eers$State, "(", first_eers$eers_yr, ")"), collapse=", "), "\n")

ps_rps <- pair_stack %>%
  left_join(first_rps, by = "State") %>%
  mutate(rel_rps = if_else(!is.na(rps_yr), pmax(-4L, pmin(6L, as.integer(Year - rps_yr))), -999L))

m_es_rps_ratio <- feols(log_Elec_ResInd_Ratio ~ i(rel_rps, ref = c(-1, -999)) + UtilityDereg + log_RealGDP_pc + CDD_z + HDD_z |
                          PairID^State + PairID^Year,
                        data = ps_rps, weights = ~w_invdeg, cluster = ~State + PairID)

ps_eers <- pair_stack %>%
  left_join(first_eers, by = "State") %>%
  mutate(rel_eers = if_else(!is.na(eers_yr), pmax(-4L, pmin(5L, as.integer(Year - eers_yr))), -999L))

m_es_eers_ratio <- feols(log_Elec_ResInd_Ratio ~ i(rel_eers, ref = c(-1, -999)) + UtilityDereg + log_RealGDP_pc + CDD_z + HDD_z |
                           PairID^State + PairID^Year,
                         data = ps_eers, weights = ~w_invdeg, cluster = ~State + PairID)

es_rate_pol <- bind_rows(
  tidy_fe(m_es_rps_ratio,  "ES_RPS_ResIndRatio"),
  tidy_fe(m_es_eers_ratio, "ES_EERS_ResIndRatio")
) %>% filter(grepl("rel_", term))
write.csv(es_rate_pol, file.path(out_dir, "hunt9_pass3_t3_rps_eers_rate_eventstudy.csv"), row.names = FALSE)
print(as.data.frame(es_rate_pol %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# ==============================================================================
# TEST 4: EERS -> ELECTRIC CO2 KAYA DECOMPOSITION & EVENT STUDY (C7)
# ==============================================================================
cat("\n====================================================================\n")
cat("TEST 4: EERS -> ELECTRIC CO2 KAYA MECHANISM & BORDER-PAIR EVENT STUDY\n")
cat("====================================================================\n")

eers_channels <- c("log_Elec_CO2_pc", "log_Gen_pc", "log_CarbonInt",
                   "log_Elec_Res_pc", "log_Elec_Ind_pc", "log_Elec_Com_pc",
                   "NetElecImport_Share_ELISB", "Gen_Coal_Share", "Gen_Gas_Share", "Gen_Wind_Share")

t4_kaya <- map_dfr(eers_channels, function(yv) {
  m <- feols(as.formula(paste0(yv, " ~ EERS_target_lag1 + RPS_binding_lag1 + UtilityDereg + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year")),
             data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID)
  tidy_fe(m, "EERS_Kaya_DLR", list(y = yv)) %>% filter(term == "EERS_target_lag1")
})
cat("EERS_target_lag1 Kaya & Consumption Channel Decomposition (Border-Pair DLR):\n")
print(as.data.frame(t4_kaya %>% select(y, est, se, t, p, n) %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

m_es_eers_co2 <- feols(log_Elec_CO2_pc ~ i(rel_eers, ref = c(-1, -999)) + UtilityDereg + log_RealGDP_pc + CDD_z + HDD_z |
                         PairID^State + PairID^Year,
                       data = ps_eers, weights = ~w_invdeg, cluster = ~State + PairID)
m_es_eers_gen <- feols(log_Gen_pc ~ i(rel_eers, ref = c(-1, -999)) + UtilityDereg + log_RealGDP_pc + CDD_z + HDD_z |
                         PairID^State + PairID^Year,
                       data = ps_eers, weights = ~w_invdeg, cluster = ~State + PairID)
es_eers_df <- bind_rows(
  tidy_fe(m_es_eers_co2, "ES_EERS_logElecCO2pc"),
  tidy_fe(m_es_eers_gen, "ES_EERS_logGenPc")
) %>% filter(grepl("rel_eers", term))
write.csv(bind_rows(t4_kaya, es_eers_df), file.path(out_dir, "hunt9_pass3_t4_eers_kaya_es.csv"), row.names = FALSE)
cat("\nEERS Binary Adoption Border-Pair Event Study on log_Elec_CO2_pc & log_Gen_pc:\n")
print(as.data.frame(es_eers_df %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# ==============================================================================
# TEST 5: GAS TAX -> MOTOR GASOLINE FORENSIC AUDIT (STATUTORY HIKES, LEADS, PLACEBOS)
# ==============================================================================
cat("\n====================================================================\n")
cat("TEST 5: GAS TAX -> MOTOR GASOLINE (STATUTORY HIKES, LEADS w/ GDP, DIESEL PLACEBO)\n")
cat("====================================================================\n")

# Check how many statutory real gas tax hikes (> $0.01/gal) exist in discovery
hikes_tbl <- p %>% filter(stat_hike_yr == 1) %>% select(State, Year, GasTax_lag1, GasTax, d_GasTax)
cat("Statutory real GasTax hikes (> $0.01/gal) in discovery (1999-2016): N =", nrow(hikes_tbl),
    "across", n_distinct(hikes_tbl$State), "states!\n")

t5_res <- bind_rows(
  tidy_fe(feols(log_MotorGas_pc ~ GasTax_lag1 + log_RealGDP_pc + CDD_z + HDD_z + Ideology_lag1 | PairID^State + PairID^Year,
                data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), "T5a_logMotorGas_GasTax_Ctrl"),
  tidy_fe(feols(log_MotorGas_pc ~ GasTax_lag1 + GasTax_lead1 + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year,
                data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), "T5b_logMotorGas_Lead1_Ctrl"),
  tidy_fe(feols(log_MotorGas_pc ~ GasTax_lag1 + GasTax_lead2 + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year,
                data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), "T5c_logMotorGas_Lead2_Ctrl"),
  tidy_fe(feols(log_MotorGas_pc ~ cum_stat_hike_lag1 + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year,
                data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), "T5d_logMotorGas_StatHikesOnly"),
  tidy_fe(feols(log_Diesel_pc ~ GasTax_lag1 + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year,
                data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), "T5e_Placebo_logDiesel"),
  tidy_fe(feols(log_Trans_pc ~ GasTax_lag1 + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year,
                data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), "T5f_logTransPc"),
  tidy_fe(feols(log_NonElec_CO2_pc ~ GasTax_lag1 + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year,
                data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID), "T5g_logNonElecCO2")
)
write.csv(t5_res, file.path(out_dir, "hunt9_pass3_t5_gastax_forensics.csv"), row.names = FALSE)
print(as.data.frame(t5_res %>% filter(grepl("GasTax|stat_hike", term)) %>%
                      mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# LOSO on T5a (log_MotorGas_pc ~ GasTax_lag1 + log_RealGDP_pc + CDD_z + HDD_z)
loso_gas <- map_dfr(border_states, function(st_drop) {
  d_sub <- pair_stack %>% filter(State != st_drop & Partner != st_drop)
  m <- feols(log_MotorGas_pc ~ GasTax_lag1 + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year,
             data = d_sub, weights = ~w_invdeg, cluster = ~State + PairID)
  ct <- coeftable(m)["GasTax_lag1", ]
  tibble(dropped = st_drop, est = ct[1], t = ct[3], p = ct[4])
})
cat(sprintf("T5a LOSO (all 38 states): est range [%.4f, %.4f], min |t| = %.3f (dropping %s), all p<0.01 = %s\n",
            min(loso_gas$est), max(loso_gas$est), min(abs(loso_gas$t)),
            loso_gas$dropped[which.min(abs(loso_gas$t))], all(loso_gas$p < 0.01)))

# ==============================================================================
# TEST 6: CROSS-BORDER SOLAR & PRICE SPILLOVERS — UTILITY vs ROOFTOP + DIVISION FE
# ==============================================================================
cat("\n====================================================================\n")
cat("TEST 6: SOLAR SPILLOVER (UTILITY vs ROOFTOP FALSIFICATION) & DIVISION FE\n")
cat("====================================================================\n")

nbr_pol_yr <- adj_disc %>%
  inner_join(p %>% select(Neighbor = State, Year,
                          n_irt_lag1 = climate_irt_lag1,
                          n_rps_lag1 = RPS_binding_lag1,
                          n_eers_lag1 = EERS_target_lag1),
             by = "Neighbor", relationship = "many-to-many") %>%
  group_by(State, Year) %>%
  summarise(across(starts_with("n_"), ~mean(.x, na.rm = TRUE)), .groups = "drop")

p_spill <- p %>% filter(State %in% border_states) %>% left_join(nbr_pol_yr, by = c("State", "Year"))

t6_res <- bind_rows(
  # Solar spillover: Utility-scale (Gen_Solar_Share, Solar_Util_pc_MMBtu, log_Solar_Util_pc) vs Residential Rooftop (Solar_Res_pc_MMBtu, log_Solar_Res_pc)
  tidy_fe(feols(Gen_Solar_Share ~ RPS_binding_lag1 + n_rps_lag1 + log_RealGDP_pc + UtilityDereg | State + CensusRegion^Year, data = p_spill, cluster = ~State), "S5_GenSolar_RegYr"),
  tidy_fe(feols(Gen_Solar_Share ~ RPS_binding_lag1 + n_rps_lag1 + log_RealGDP_pc + UtilityDereg | State + CensusDivision^Year, data = p_spill, cluster = ~State), "S5_GenSolar_DivYr"),
  tidy_fe(feols(Gen_Solar_Share ~ RPS_binding_lag1 + n_rps_lag1 + log_RealGDP_pc + UtilityDereg | State + BEARegion^Year, data = p_spill, cluster = ~State), "S5_GenSolar_BEAYr"),
  tidy_fe(feols(Solar_Util_pc_MMBtu ~ RPS_binding_lag1 + n_rps_lag1 + log_RealGDP_pc + UtilityDereg | State + CensusRegion^Year, data = p_spill, cluster = ~State), "S5_UtilSolarPC_RegYr"),
  tidy_fe(feols(Solar_Util_pc_MMBtu ~ RPS_binding_lag1 + n_rps_lag1 + log_RealGDP_pc + UtilityDereg | State + CensusDivision^Year, data = p_spill, cluster = ~State), "S5_UtilSolarPC_DivYr"),
  tidy_fe(feols(log_Solar_Util_pc ~ RPS_binding_lag1 + n_rps_lag1 + log_RealGDP_pc + UtilityDereg | State + CensusDivision^Year, data = p_spill, cluster = ~State), "S5_logUtilSolar_DivYr"),
  tidy_fe(feols(Solar_Res_pc_MMBtu ~ RPS_binding_lag1 + n_rps_lag1 + log_RealGDP_pc + UtilityDereg | State + CensusRegion^Year, data = p_spill, cluster = ~State), "S5_Falsif_RooftopPC_RegYr"),
  tidy_fe(feols(Solar_Res_pc_MMBtu ~ RPS_binding_lag1 + n_rps_lag1 + log_RealGDP_pc + UtilityDereg | State + CensusDivision^Year, data = p_spill, cluster = ~State), "S5_Falsif_RooftopPC_DivYr"),
  tidy_fe(feols(log_Solar_Res_pc ~ RPS_binding_lag1 + n_rps_lag1 + log_RealGDP_pc + UtilityDereg | State + CensusDivision^Year, data = p_spill, cluster = ~State), "S5_Falsif_logRooftop_DivYr"),
  # Price spillover under finer CensusDivision^Year & BEARegion^Year FE!
  tidy_fe(feols(Price_Elec_Res ~ climate_irt_lag1 + n_irt_lag1 + log_RealGDP_pc + CDD_z + HDD_z + Gas_Coal_PriceRatio + UtilityDereg | State + CensusDivision^Year, data = p_spill, cluster = ~State), "S2_PriceRes_DivYr"),
  tidy_fe(feols(Price_Elec_Res ~ climate_irt_lag1 + n_irt_lag1 + log_RealGDP_pc + CDD_z + HDD_z + Gas_Coal_PriceRatio + UtilityDereg | State + BEARegion^Year, data = p_spill, cluster = ~State), "S2_PriceRes_BEAYr"),
  tidy_fe(feols(Price_Elec_Ind ~ climate_irt_lag1 + n_irt_lag1 + log_RealGDP_pc + CDD_z + HDD_z + Gas_Coal_PriceRatio + UtilityDereg | State + CensusDivision^Year, data = p_spill, cluster = ~State), "S3_PriceInd_DivYr"),
  tidy_fe(feols(Price_Elec_Ind ~ climate_irt_lag1 + n_irt_lag1 + log_RealGDP_pc + CDD_z + HDD_z + Gas_Coal_PriceRatio + UtilityDereg | State + BEARegion^Year, data = p_spill, cluster = ~State), "S3_PriceInd_BEAYr")
)
write.csv(t6_res, file.path(out_dir, "hunt9_pass3_t6_spillover_falsification.csv"), row.names = FALSE)
print(as.data.frame(t6_res %>% filter(grepl("RPS|n_rps|irt", term)) %>%
                      mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# Inspect top solar-generating discovery states in 2016 so we see raw data behind S5 and C6!
cat("\nTop 12 Discovery States by Gen_Solar_Share in 2016 (with their own & neighbor RPS_binding_lag1):\n")
print(as.data.frame(p_spill %>% filter(Year == 2016) %>%
                      select(State, Gen_Solar_Share, Solar_Util_pc_MMBtu, Solar_Res_pc_MMBtu,
                             RPS_binding_lag1, n_rps_lag1, climate_irt_lag1) %>%
                      arrange(desc(Gen_Solar_Share)) %>% head(12)))

cat("\nDONE: Hunt 9 Pass 3 Forensic Verification Complete!\n")
