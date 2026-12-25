#!/usr/bin/env Rscript
# ==============================================================================
# Kill-Test W3 — Surgical Forensics Follow-Up:
#   1. Exact sensemakr RV_q (alpha=1) vs RV_qa (alpha=0.05) fix
#   2. Manski strict-convergence + no-nbr suppressor + all-peer kernel check
#   3. Cultural peer network vs Policy^Year^cult_q5_lag1 FE & cultural cross-policy
#   4. Zero-overlap Split-Sample Lead Placebo (Discovery peers -> Holdout A LHS)
#   5. Top-5 non-neighbor forensic audit (across splits, no-nbr, State^Year, cross-pol)
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999, width = 180)
setFixest_notes(FALSE)

data_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
cache_dir <- file.path(data_root, "awh/data_cache")
out_dir   <- "awh/outputs"

holdout   <- read.csv("awh/logs/holdout_split.csv", stringsAsFactors = FALSE)
all50     <- sort(holdout$State)
disc40    <- sort(holdout$State[!holdout$holdout_state])
hold10    <- sort(holdout$State[holdout$holdout_state])
state_reg <- holdout %>% select(State, CensusRegion, holdout_state)

pol22 <- c(
  "climate_action_plan_21", "community_solar", "environment_ca_car_emissions_standards_21",
  "environment_ghg_cap_21", "environment_publicbenefit_funds_21", "fgd_21",
  "ghg_standards_21", "netmeter_yearadopted_21", "pace_21", "public_building_standards",
  "w_complete_streets_21", "w_ee_21", "w_environment_solar_taxcredit_21",
  "w_environment_state_nepas_21", "w_gg_rr_21", "w_ghg_targets_21", "w_mgpo_21",
  "w4_electric_decoupling_21", "w4_environment_state_rps_21", "w4_gas_decoupling_21",
  "x_eers", "x_rps_targets_bindingonly"
)

borders_all <- read_csv(file.path(cache_dir, "state_borders.csv"), show_col_types = FALSE)
pol_all <- read_csv(file.path(cache_dir, "repo_data/replication/policies_updated.csv"), show_col_types = FALSE) %>%
  filter(abb %in% all50, year >= 1969, year <= 2020) %>%
  rename(State = abb, Year = year)
cw_all <- read_dta(file.path(cache_dir, "repo_data/replication/validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta")) %>%
  filter(abb %in% all50, year >= 1968, year <= 2020) %>%
  rename(State = abb, Year = year)

tidy_fe <- function(mod, label = "", extra = list()) {
  if (is.null(mod)) return(tibble())
  ct <- tryCatch(coeftable(mod), error = function(e) NULL)
  if (is.null(ct) || nrow(ct) == 0) return(tibble())
  df <- tibble(model = label, term = rownames(ct), est = as.numeric(ct[,1]),
               se = as.numeric(ct[,2]), t = as.numeric(ct[,3]), p = as.numeric(ct[,4]), n = nobs(mod))
  for (nm in names(extra)) df[[nm]] <- extra[[nm]]
  df
}

# Build Full 50-state dataset with cult_q5, econ_q5, all-peer kernel, and discovery-only peer exposures
adj50 <- bind_rows(
  borders_all %>% transmute(State = State1, Peer = State2, is_nbr = 1L),
  borders_all %>% transmute(State = State2, Peer = State1, is_nbr = 1L)
)
cw <- cw_all %>%
  arrange(State, Year) %>%
  group_by(Year) %>%
  mutate(
    mass_cult_z = if (sum(!is.na(mass_cult_con_est)) > 1) as.numeric(scale(mass_cult_con_est)) else NA_real_,
    mass_econ_z = if (sum(!is.na(mass_econ_con_est)) > 1) as.numeric(scale(mass_econ_con_est)) else NA_real_,
    mass_comp_z = (mass_cult_z + mass_econ_z) / 2,
    ideol_q5    = if (sum(!is.na(mass_comp_z)) >= 5) ntile(mass_comp_z, 5) else NA_integer_,
    cult_q5     = if (sum(!is.na(mass_cult_z)) >= 5) ntile(mass_cult_z, 5) else NA_integer_,
    econ_q5     = if (sum(!is.na(mass_econ_z)) >= 5) ntile(mass_econ_z, 5) else NA_integer_,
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
    cult_q5_lag1        = lag(cult_q5, 1),
    econ_q5_lag1        = lag(econ_q5, 1),
    mass_cons_side_lag1 = lag(mass_cons_side, 1),
    policy_soc_lag1     = lag(policy_updated_social, 1)
  ) %>%
  ungroup()

all_pairs50 <- expand_grid(State = all50, Peer = all50) %>%
  filter(State != Peer) %>%
  left_join(adj50, by = c("State", "Peer")) %>%
  mutate(is_nbr = replace_na(is_nbr, 0L), peer_in_disc = as.integer(Peer %in% disc40))

pnet <- setNames(vector("list", length(1970:2020)), as.character(1970:2020))
for (yr in 1970:2020) {
  sub_cw <- cw %>% filter(Year == yr) %>%
    select(State, mass_comp_z_lag1, mass_cult_z_lag1, mass_econ_z_lag1, mass_cons_side_lag1)
  pnet[[as.character(yr)]] <- all_pairs50 %>%
    left_join(sub_cw, by = "State") %>%
    left_join(sub_cw, by = c("Peer" = "State"), suffix = c("_s", "_p")) %>%
    mutate(
      d_comp = abs(mass_comp_z_lag1_s - mass_comp_z_lag1_p),
      d_cult = abs(mass_cult_z_lag1_s - mass_cult_z_lag1_p),
      same_side = as.integer(mass_cons_side_lag1_s == mass_cons_side_lag1_p)
    ) %>%
    group_by(State) %>%
    mutate(
      rk = if_else(is_nbr == 0L, rank(d_comp, ties.method = "first"), NA_integer_),
      is_top5 = as.integer(!is.na(rk) & rk <= 5L),
      w_kern  = if_else(is_nbr == 0L, exp(-0.5 * (d_comp / 0.5)^2), 0),
      w_all   = exp(-0.5 * (d_comp / 0.5)^2),
      w_cult  = if_else(is_nbr == 0L, exp(-0.5 * (d_cult / 0.5)^2), 0),
      w_disc_kern = if_else(is_nbr == 0L & peer_in_disc == 1L, exp(-0.5 * (d_comp / 0.5)^2), 0)
    ) %>%
    mutate(
      w_kern = w_kern / sum(w_kern, na.rm = TRUE),
      w_all  = w_all / sum(w_all, na.rm = TRUE),
      w_cult = w_cult / sum(w_cult, na.rm = TRUE),
      w_disc_kern = w_disc_kern / sum(w_disc_kern, na.rm = TRUE)
    ) %>%
    ungroup() %>%
    select(State, Peer, is_nbr, same_side, is_top5, w_kern, w_all, w_cult, w_disc_kern)
}

exp_list <- vector("list", length(pol22))
rsk_list <- vector("list", length(pol22))
for (k in seq_along(pol22)) {
  pcol <- pol22[k]
  df_p <- pol_all %>% select(State, Year, val = all_of(pcol)) %>% filter(!is.na(val)) %>%
    arrange(State, Year) %>% mutate(adopted = as.integer(val > 0)) %>%
    group_by(State) %>%
    mutate(
      adopted_lag1 = lag(adopted, 1),
      adopted_lead1 = lead(adopted, 1),
      adopted_lead2 = lead(adopted, 2),
      adopted_lead3 = lead(adopted, 3),
      nl1 = as.integer(!is.na(adopted_lead1) & adopted_lead1 == 1 & adopted == 0),
      nl2 = as.integer(!is.na(adopted_lead2) & adopted_lead2 == 1 & adopted_lead1 == 0),
      nl3 = as.integer(!is.na(adopted_lead3) & adopted_lead3 == 1 & adopted_lead2 == 0),
      ever_lag1 = cummax(replace_na(adopted_lag1, 0L))
    ) %>% ungroup()
  yrs_p <- sort(unique(df_p$Year[df_p$Year >= 1970 & !is.na(df_p$adopted_lag1)]))
  ye <- list(); yr_r <- list()
  for (j in seq_along(yrs_p)) {
    yr <- yrs_p[j]
    sub_y <- df_p %>% filter(Year == yr)
    n_pr <- sum(sub_y$adopted_lag1 == 1, na.rm = TRUE)
    if (n_pr == 0) next
    exp_y <- pnet[[as.character(yr)]] %>%
      inner_join(sub_y %>% select(Peer = State, p_lag1 = adopted_lag1, nl1, nl2, nl3), by = "Peer") %>%
      group_by(State) %>%
      summarise(
        n_nbr = sum(is_nbr == 1L),
        nbr_share_lag1       = if_else(n_nbr > 0, sum(is_nbr * p_lag1) / n_nbr, NA_real_),
        nbr_same_contrib     = if_else(n_nbr > 0, sum(is_nbr * same_side * p_lag1) / n_nbr, NA_real_),
        nbr_opp_contrib      = if_else(n_nbr > 0, sum(is_nbr * (1L - same_side) * p_lag1) / n_nbr, NA_real_),
        nbr_same_comp        = if_else(n_nbr > 0, sum(is_nbr * same_side) / n_nbr, NA_real_),
        nonnbr_kern_lag1     = sum(w_kern * p_lag1),
        allpeer_kern_lag1    = sum(w_all * p_lag1),
        nonnbr_cult_kern_lag1= sum(w_cult * p_lag1),
        nonnbr_top5_lag1     = sum(is_top5 * p_lag1) / sum(is_top5),
        disc_kern_lag1       = sum(w_disc_kern * p_lag1),
        disc_kern_nl1        = sum(w_disc_kern * nl1, na.rm = TRUE),
        disc_kern_nl2        = sum(w_disc_kern * nl2, na.rm = TRUE),
        disc_kern_nl3        = sum(w_disc_kern * nl3, na.rm = TRUE),
        .groups = "drop"
      ) %>% mutate(Year = yr, Policy = pcol, n_prior = n_pr)
    ye[[j]] <- exp_y %>% select(State, Year, Policy, nonnbr_cult_kern_lag1, nonnbr_top5_lag1, n_prior)
    yr_r[[j]] <- sub_y %>% filter(ever_lag1 == 0L) %>%
      transmute(State, Year, Policy = pcol, adopt = adopted) %>%
      left_join(exp_y, by = c("State", "Year", "Policy"))
  }
  exp_list[[k]] <- bind_rows(ye)
  rsk_list[[k]] <- bind_rows(yr_r)
}

exp_all <- bind_rows(exp_list)
py_prev <- exp_all %>% distinct(Policy, Year, n_prior)
py_match <- py_prev %>%
  inner_join(py_prev, by = "Year", suffix = c("", "_q"), relationship = "many-to-many") %>%
  filter(Policy != Policy_q) %>%
  mutate(dp = abs(n_prior - n_prior_q)) %>%
  group_by(Policy, Year) %>% arrange(dp, Policy_q) %>% slice(1) %>% ungroup() %>%
  select(Policy, Year, Policy_match = Policy_q)

eha <- bind_rows(rsk_list) %>%
  left_join(py_match, by = c("Policy", "Year")) %>%
  left_join(exp_all %>% select(State, Year, Policy_match = Policy,
                               nonnbr_cult_matchpol = nonnbr_cult_kern_lag1,
                               nonnbr_top5_matchpol = nonnbr_top5_lag1),
            by = c("State", "Year", "Policy_match")) %>%
  left_join(cw %>% select(State, Year, mass_cult_lag1, mass_econ_lag1,
                          mass_cult_z_lag1, mass_econ_z_lag1, mass_comp_z_lag1,
                          ideol_q5_lag1, cult_q5_lag1, econ_q5_lag1, policy_soc_lag1),
            by = c("State", "Year")) %>%
  left_join(state_reg, by = "State") %>%
  filter(!is.na(nbr_share_lag1)) %>%
  mutate(
    mass_cult_sq = mass_cult_lag1^2,
    mass_econ_sq = mass_econ_lag1^2,
    mass_cult_z_sq = mass_cult_z_lag1^2,
    mass_comp_z_sq = mass_comp_z_lag1^2,
    PolicyYear = paste0(Policy, "_", Year)
  )

# ==============================================================================
# 1. EXACT SENSEMAKR FIX (verify alpha=1 for RV_q vs alpha=0.05 for RV_qa)
# ==============================================================================
cat("\n=== 1. EXACT SENSEMAKR RV_q (alpha=1) & RV_qa (alpha=0.05) ===\n")
m_t1b   <- feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
                   State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                 data = eha, cluster = ~State)
m_q5    <- feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 | State + Policy^Year^ideol_q5_lag1,
                 data = eha, cluster = ~State)
m_q5_nn <- feols(adopt ~ nonnbr_kern_lag1 | State + Policy^Year^ideol_q5_lag1,
                 data = eha, cluster = ~State)
m_quad  <- feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 |
                   State + Policy^Year + PolicyYear[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq],
                 data = eha, cluster = ~State, fixef.tol = 1e-10, fixef.iter = 10000)
m_w3b_t1b <- feols(adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 |
                     State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                   data = eha, cluster = ~State)
m_w3b_q5  <- feols(adopt ~ nbr_same_contrib + nbr_opp_contrib + nbr_same_comp + nonnbr_kern_lag1 |
                     State + Policy^Year^ideol_q5_lag1,
                   data = eha, cluster = ~State)

sm_exact <- function(mod, var, lbl) {
  ct <- coeftable(mod)[var, ]
  tv <- as.numeric(ct[3])
  df_c <- as.numeric(degrees_freedom(mod, type = "t"))
  df_r <- as.numeric(degrees_freedom(mod, type = "resid"))
  tibble(
    model = lbl, term = var,
    est = as.numeric(ct[1]), se = as.numeric(ct[2]), t = tv, p = as.numeric(ct[4]),
    dof_cluster = df_c, dof_resid = df_r,
    partial_r2_cluster = partial_r2(t_statistic = tv, dof = df_c),
    RV_q_cluster  = robustness_value(t_statistic = tv, dof = df_c, q = 1, alpha = 1),
    RV_qa_cluster = robustness_value(t_statistic = tv, dof = df_c, q = 1, alpha = 0.05),
    RV_q_resid    = robustness_value(t_statistic = tv, dof = df_r, q = 1, alpha = 1),
    RV_qa_resid   = robustness_value(t_statistic = tv, dof = df_r, q = 1, alpha = 0.05)
  )
}
sm_fixed <- bind_rows(
  sm_exact(m_t1b,     "nonnbr_kern_lag1", "Full48_W3a_T1b"),
  sm_exact(m_t1b,     "nbr_share_lag1",   "Full48_W3a_T1b"),
  sm_exact(m_q5,      "nonnbr_kern_lag1", "Full48_W3a_Manski_PolYrQ5"),
  sm_exact(m_q5_nn,   "nonnbr_kern_lag1", "Full48_W3a_Manski_PolYrQ5_NoNbr"),
  sm_exact(m_quad,    "nonnbr_kern_lag1", "Full48_W3a_Manski_PolYrQuad_StrictTol"),
  sm_exact(m_w3b_t1b, "nbr_same_contrib", "Full48_W3b_T1b"),
  sm_exact(m_w3b_q5,  "nbr_same_contrib", "Full48_W3b_PolYrQ5")
)
write.csv(sm_fixed, file.path(out_dir, "kill_w3_12_sensemakr.csv"), row.names = FALSE)
print(as.data.frame(sm_fixed %>% mutate(across(where(is.numeric), ~round(.x, 4)))))

# ==============================================================================
# 2. MANSKI STRICT-CONVERGENCE + NO-NBR SUPPRESSOR + ALL-PEER KERNEL CHECK
# ==============================================================================
cat("\n=== 2. MANSKI STRICT-TOLERANCE & NO-SUPPRESSOR CHECK (Full 48) ===\n")
manski_strict <- bind_rows(
  tidy_fe(feols(adopt ~ nonnbr_kern_lag1 | State + Policy^Year^ideol_q5_lag1,
                data = eha, cluster = ~State), "NoNbr_PolYrQ5"),
  tidy_fe(feols(adopt ~ nonnbr_kern_lag1 | State + Policy^Year + PolicyYear[mass_cult_lag1, mass_econ_lag1],
                data = eha, cluster = ~State, fixef.tol = 1e-10, fixef.iter = 10000), "NoNbr_PolYrLin_Strict"),
  tidy_fe(feols(adopt ~ nonnbr_kern_lag1 | State + Policy^Year + PolicyYear[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq],
                data = eha, cluster = ~State, fixef.tol = 1e-10, fixef.iter = 10000), "NoNbr_PolYrQuad_Strict"),
  tidy_fe(feols(adopt ~ nonnbr_kern_lag1 | State + Policy^Year + PolicyYear[mass_comp_z_lag1, mass_comp_z_sq],
                data = eha, cluster = ~State, fixef.tol = 1e-10, fixef.iter = 10000), "NoNbr_PolYrCompZ_Strict"),
  tidy_fe(feols(adopt ~ allpeer_kern_lag1 | State + Policy^Year^ideol_q5_lag1,
                data = eha, cluster = ~State), "AllPeerKern_PolYrQ5"),
  tidy_fe(feols(adopt ~ allpeer_kern_lag1 | State + Policy^Year + PolicyYear[mass_comp_z_lag1, mass_comp_z_sq],
                data = eha, cluster = ~State, fixef.tol = 1e-10, fixef.iter = 10000), "AllPeerKern_PolYrCompZ_Strict"),
  tidy_fe(m_quad, "WithNbr_PolYrQuad_Strict"),
  tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 | State + Policy^Year + PolicyYear[mass_comp_z_lag1, mass_comp_z_sq],
                data = eha, cluster = ~State, fixef.tol = 1e-10, fixef.iter = 10000), "WithNbr_PolYrCompZ_Strict")
)
print(as.data.frame(manski_strict %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# ==============================================================================
# 3. CULTURAL PEER NETWORK vs Policy^Year^cult_q5_lag1 & CULTURAL CROSS-POLICY
# ==============================================================================
cat("\n=== 3. CULTURAL PEER NETWORK KILL-TEST (Full 48) ===\n")
cult_kill <- bind_rows(
  tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_cult_kern_lag1 | State + Policy^Year^cult_q5_lag1,
                data = eha, cluster = ~State), "CultKern_PolYrCultQ5"),
  tidy_fe(feols(adopt ~ nonnbr_cult_kern_lag1 | State + Policy^Year^cult_q5_lag1,
                data = eha, cluster = ~State), "CultKern_NoNbr_PolYrCultQ5"),
  tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_cult_kern_lag1 |
                  State + Policy^Year + PolicyYear[mass_cult_z_lag1, mass_cult_z_sq],
                data = eha, cluster = ~State, fixef.tol = 1e-10, fixef.iter = 10000), "CultKern_PolYrCultQuad"),
  tidy_fe(feols(adopt ~ nonnbr_cult_kern_lag1 |
                  State + Policy^Year + PolicyYear[mass_cult_z_lag1, mass_cult_z_sq],
                data = eha, cluster = ~State, fixef.tol = 1e-10, fixef.iter = 10000), "CultKern_NoNbr_PolYrCultQuad"),
  tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_cult_kern_lag1 + nonnbr_cult_matchpol |
                  State + Policy^Year + Policy^cult_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                data = eha, cluster = ~State), "CultKern_vs_CultMatchPol_T1b"),
  tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_cult_kern_lag1 |
                  State^Year + Policy^Year + Policy^cult_q5_lag1,
                data = eha, cluster = ~State), "CultKern_StateYr")
)
print(as.data.frame(cult_kill %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# ==============================================================================
# 4. ZERO-OVERLAP SPLIT-SAMPLE LEAD PLACEBO (Discovery Peers -> Holdout A States!)
# ==============================================================================
cat("\n=== 4. ZERO-OVERLAP SPLIT-SAMPLE LEAD PLACEBO (Discovery Peers -> Holdout A LHS) ===\n")
eha_hA_leads <- eha %>% filter(holdout_state, Year <= 2017)
split_leads <- bind_rows(
  tidy_fe(feols(adopt ~ disc_kern_lag1 + disc_kern_nl1 + disc_kern_nl2 + disc_kern_nl3 |
                  State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                data = eha_hA_leads, cluster = ~State), "SplitSample_HoldA_T1b"),
  tidy_fe(feols(adopt ~ disc_kern_lag1 + disc_kern_nl1 + disc_kern_nl2 + disc_kern_nl3 |
                  State + Policy^Year^ideol_q5_lag1,
                data = eha_hA_leads, cluster = ~State), "SplitSample_HoldA_PolYrQ5"),
  tidy_fe(feols(adopt ~ disc_kern_lag1 + disc_kern_nl1 |
                  State + Policy^Year^ideol_q5_lag1,
                data = eha_hA_leads, cluster = ~State), "SplitSample_HoldA_PolYrQ5_L1")
)
print(as.data.frame(split_leads %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# ==============================================================================
# 5. TOP-5 NON-NEIGHBOR PEER FORENSIC AUDIT (Why did M12/M13 hit t=2.4?)
# ==============================================================================
cat("\n=== 5. TOP-5 NON-NEIGHBOR PEER FORENSIC AUDIT ===\n")
top5_audit <- bind_rows(
  tidy_fe(feols(adopt ~ nonnbr_top5_lag1 | State + Policy^Year^ideol_q5_lag1,
                data = eha, cluster = ~State), "Top5_Full48_NoNbr_PolYrQ5"),
  tidy_fe(feols(adopt ~ nonnbr_top5_lag1 | State + Policy^Year + PolicyYear[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq],
                data = eha, cluster = ~State, fixef.tol = 1e-10, fixef.iter = 10000), "Top5_Full48_NoNbr_PolYrQuad"),
  tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_top5_lag1 | State^Year + Policy^Year^ideol_q5_lag1,
                data = eha, cluster = ~State), "Top5_Full48_StateYr_PolYrQ5"),
  tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_top5_lag1 | State^Year + Policy^Year + Policy^ideol_q5_lag1,
                data = eha, cluster = ~State), "Top5_Full48_StateYr_PolQ5"),
  tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_top5_lag1 + nonnbr_top5_matchpol |
                  State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_cult_sq, mass_econ_lag1, mass_econ_sq, policy_soc_lag1],
                data = eha, cluster = ~State), "Top5_vs_MatchPol_T1b"),
  tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_top5_lag1 | State + Policy^Year^ideol_q5_lag1,
                data = eha %>% filter(holdout_state), cluster = ~State), "Top5_HoldA_PolYrQ5"),
  tidy_fe(feols(adopt ~ nbr_share_lag1 + nonnbr_top5_lag1 | State + Policy^Year^ideol_q5_lag1,
                data = eha %>% filter(Year >= 2017), cluster = ~State), "Top5_HoldB_PolYrQ5")
)
print(as.data.frame(top5_audit %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

all_fu <- bind_rows(
  manski_strict %>% mutate(block = "Manski_Strict"),
  cult_kill     %>% mutate(block = "Cult_Kill"),
  split_leads   %>% mutate(block = "SplitSample_Leads"),
  top5_audit    %>% mutate(block = "Top5_Audit")
)
write.csv(all_fu, file.path(out_dir, "kill_w3_13_forensics_followup.csv"), row.names = FALSE)
cat("\nDONE: Follow-up Forensics Complete.\n")
