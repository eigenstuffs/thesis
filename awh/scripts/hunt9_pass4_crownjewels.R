#!/usr/bin/env Rscript
# ==============================================================================
# Wave-2 Hunter 9 — PASS 4: CROWN JEWEL VERIFICATION (LOSO, LOPO, LORO, ES, LD)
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
    EERS_target_lag1 = lag(EERS_target, 1),
    EERS_bin = as.integer(!is.na(EERS_target) & EERS_target > 0),
    EERS_bin_lag1 = lag(EERS_bin, 1),
    GasTax_lag1 = lag(GasTax, 1),
    d_GasTax = GasTax - GasTax_lag1,
    cum_stat_hike = cumsum(if_else(!is.na(d_GasTax) & d_GasTax > 0.01, d_GasTax, 0)),
    cum_stat_hike_lag1 = lag(cum_stat_hike, 1),
    log_Elec_CO2_pc = log(Elec_CO2_pc),
    log_Gen_pc = log(Gen_Total_MWh / Pop_Thousands),
    log_RealGDP_pc = log(RealGDPPerCapita_2012USD),
    log_MotorGas_pc = log(MotorGas_pc_MMBtu),
    log_Price_Elec_Res = log(Price_Elec_Res),
    log_Price_Elec_Ind = log(Price_Elec_Ind)
  ) %>%
  ungroup()

pair_stack <- bind_rows(
  b_disc %>% transmute(PairID, State = State1, Partner = State2),
  b_disc %>% transmute(PairID, State = State2, Partner = State1)
) %>%
  left_join(deg_tbl, by = "State") %>%
  mutate(w_invdeg = 1 / n_nbrs) %>%
  inner_join(p, by = "State", relationship = "many-to-many") %>%
  left_join(state_reg %>% rename(PartnerRegion = CensusRegion), by = c("Partner" = "State"))

p_b38 <- p %>% filter(State %in% border_states)

tidy_fe <- function(mod, label = "", extra = list()) {
  if (is.null(mod)) return(tibble())
  ct <- coeftable(mod)
  if (is.null(ct) || nrow(ct) == 0) return(tibble())
  df <- tibble(model = label, term = rownames(ct), est = ct[,1], se = ct[,2], t = ct[,3], p = ct[,4], n = nobs(mod))
  for (nm in names(extra)) df[[nm]] <- extra[[nm]]
  df
}

# ==============================================================================
# CROWN JEWEL A: EERS -> RATE SHIFTING + POWER IMPORTS + LOCAL GENERATION/CO2
# ==============================================================================
cat("\n====================================================================\n")
cat("CROWN JEWEL A: EERS BORDER-PAIR SUITE (ES, TWFE vs DLR, LOSO, LORO)\n")
cat("====================================================================\n")

first_eers <- p %>%
  group_by(State) %>%
  summarise(eers_yr = if (any(EERS_bin == 1, na.rm = TRUE)) min(Year[EERS_bin == 1], na.rm = TRUE) else NA_integer_, .groups = "drop") %>%
  filter(!is.na(eers_yr), eers_yr >= 2001)

ps_eers <- pair_stack %>%
  left_join(first_eers, by = "State") %>%
  mutate(
    rel_eers = if_else(!is.na(eers_yr), pmax(-4L, pmin(5L, as.integer(Year - eers_yr))), -999L),
    post_eers = as.integer(!is.na(eers_yr) & Year >= eers_yr)
  )

# Event studies for NetElecImport_Share_ELISB, log_Price_Elec_Res, log_Price_Elec_Ind
es_eers_extra <- bind_rows(
  tidy_fe(feols(NetElecImport_Share_ELISB ~ i(rel_eers, ref = c(-1, -999)) + UtilityDereg + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year,
                data = ps_eers, weights = ~w_invdeg, cluster = ~State + PairID), "ES_EERS_ImportShare"),
  tidy_fe(feols(log_Price_Elec_Res ~ i(rel_eers, ref = c(-1, -999)) + UtilityDereg + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year,
                data = ps_eers, weights = ~w_invdeg, cluster = ~State + PairID), "ES_EERS_logPriceRes"),
  tidy_fe(feols(log_Price_Elec_Ind ~ i(rel_eers, ref = c(-1, -999)) + UtilityDereg + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year,
                data = ps_eers, weights = ~w_invdeg, cluster = ~State + PairID), "ES_EERS_logPriceInd")
) %>% filter(grepl("rel_eers", term))
print(as.data.frame(es_eers_extra %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# TWFE vs DLR + LOSO + LORO for EERS (both binary post_eers and continuous EERS_target_lag1)
eers_ys <- c("log_Elec_ResInd_Ratio", "log_Price_Elec_Res", "log_Price_Elec_Ind",
             "NetElecImport_Share_ELISB", "log_Elec_CO2_pc", "log_Gen_pc")

eers_diag <- expand_grid(y = eers_ys, x = c("EERS_bin_lag1", "EERS_target_lag1")) %>%
  pmap_dfr(function(y, x) {
    f_twfe <- as.formula(paste0(y, " ~ ", x, " + UtilityDereg + log_RealGDP_pc + CDD_z + HDD_z | State + Year"))
    f_dlr  <- as.formula(paste0(y, " ~ ", x, " + UtilityDereg + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year"))
    m_twfe <- feols(f_twfe, data = p_b38, cluster = ~State)
    m_dlr  <- feols(f_dlr,  data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID)
    m_dlr_uw <- feols(f_dlr, data = pair_stack, cluster = ~State + PairID)
    
    loso_t <- sapply(border_states, function(s) {
      coeftable(feols(f_dlr, data = pair_stack %>% filter(State != s & Partner != s),
                      weights = ~w_invdeg, cluster = ~State + PairID))[x, 3]
    })
    loro_t <- sapply(unique(state_reg$CensusRegion), function(r) {
      coeftable(feols(f_dlr, data = pair_stack %>% filter(CensusRegion != r & PartnerRegion != r),
                      weights = ~w_invdeg, cluster = ~State + PairID))[x, 3]
    })
    tibble(
      y = y, x = x,
      b_twfe = coeftable(m_twfe)[x, 1], t_twfe = coeftable(m_twfe)[x, 3],
      b_dlr_w = coeftable(m_dlr)[x, 1], se_dlr_w = coeftable(m_dlr)[x, 2],
      t_dlr_w = coeftable(m_dlr)[x, 3], p_dlr_w = coeftable(m_dlr)[x, 4],
      t_dlr_uw = coeftable(m_dlr_uw)[x, 3],
      loso_min_t = min(abs(loso_t)), loso_worst = border_states[which.min(abs(loso_t))],
      loro_min_t = min(abs(loro_t)), loro_worst = unique(state_reg$CensusRegion)[which.min(abs(loro_t))]
    )
  })
cat("\nEERS Complete Comparison (TWFE vs Border-Pair DLR, LOSO, LORO):\n")
print(as.data.frame(eers_diag %>% mutate(across(where(is.numeric), ~round(.x, 4)))))
write.csv(eers_diag, file.path(out_dir, "hunt9_pass4_cjA_eers_summary.csv"), row.names = FALSE)
write.csv(es_eers_extra, file.path(out_dir, "hunt9_pass4_cjA_eers_es_extra.csv"), row.names = FALSE)

# Inspect raw border-pair pre-vs-post EERS contrasts (clean treated vs never-treated pairs!)
treated_eers_st <- first_eers$State
never_eers_st   <- p %>% group_by(State) %>% summarise(ever = any(EERS_bin == 1, na.rm = TRUE), .groups="drop") %>% filter(!ever) %>% pull(State)
clean_eers_pairs <- adj_disc %>%
  filter(State %in% treated_eers_st & Neighbor %in% never_eers_st) %>%
  left_join(first_eers, by = "State")
cat("\nClean EERS Treated vs Never-Treated Contiguous Border Pairs (N =", nrow(clean_eers_pairs), "):\n")
pair_did_eers <- clean_eers_pairs %>%
  pmap_dfr(function(State, Neighbor, PairID, eers_yr) {
    d1 <- p %>% filter(State == !!State) %>% select(Year, r1 = log_Elec_ResInd_Ratio, i1 = NetElecImport_Share_ELISB, c1 = log_Elec_CO2_pc)
    d2 <- p %>% filter(State == !!Neighbor) %>% select(Year, r2 = log_Elec_ResInd_Ratio, i2 = NetElecImport_Share_ELISB, c2 = log_Elec_CO2_pc)
    dd <- inner_join(d1, d2, by = "Year") %>%
      mutate(post = Year >= eers_yr, dr = r1 - r2, di = i1 - i2, dc = c1 - c2) %>%
      filter(Year >= eers_yr - 4 & Year <= eers_yr + 5)
    tibble(
      Treated = State, Control = Neighbor, eers_yr = eers_yr,
      DiD_ResIndRatio = mean(dd$dr[dd$post], na.rm=TRUE) - mean(dd$dr[!dd$post], na.rm=TRUE),
      DiD_ImportShare = mean(dd$di[dd$post], na.rm=TRUE) - mean(dd$di[!dd$post], na.rm=TRUE),
      DiD_logElecCO2  = mean(dd$dc[dd$post], na.rm=TRUE) - mean(dd$dc[!dd$post], na.rm=TRUE)
    )
  })
print(as.data.frame(pair_did_eers %>% mutate(across(starts_with("DiD_"), ~round(.x, 4))) %>% arrange(desc(DiD_ResIndRatio))))
cat("Median across clean EERS pairs -> ResIndRatio:", round(median(pair_did_eers$DiD_ResIndRatio, na.rm=TRUE), 4),
    "| ImportShare:", round(median(pair_did_eers$DiD_ImportShare, na.rm=TRUE), 4),
    "| logElecCO2:", round(median(pair_did_eers$DiD_logElecCO2, na.rm=TRUE), 4),
    "| Share positive ResIndRatio:", round(mean(pair_did_eers$DiD_ResIndRatio > 0, na.rm=TRUE), 3),
    "| Share positive ImportShare:", round(mean(pair_did_eers$DiD_ImportShare > 0, na.rm=TRUE), 3),
    "| Share negative CO2:", round(mean(pair_did_eers$DiD_logElecCO2 < 0, na.rm=TRUE), 3), "\n")
write.csv(pair_did_eers, file.path(out_dir, "hunt9_pass4_cjA_eers_raw_pairs.csv"), row.names = FALSE)

# ==============================================================================
# CROWN JEWEL B: STATUTORY GAS TAX HIKES -> MOTOR GASOLINE EVENT STUDY & LOSO
# ==============================================================================
cat("\n====================================================================\n")
cat("CROWN JEWEL B: GAS TAX HIKES -> MOTOR GASOLINE (ES, TWFE vs DLR, LORO)\n")
cat("====================================================================\n")

# First large statutory real gas tax hike (>= $0.03/gal real jump in a single year!)
big_hikes <- p %>%
  filter(!is.na(d_GasTax) & d_GasTax >= 0.03) %>%
  group_by(State) %>%
  summarise(hike_yr = min(Year), hike_sz = first(d_GasTax[Year == min(Year)]), .groups = "drop")
cat("First large statutory real GasTax hike (>= $0.03/gal) states (N =", nrow(big_hikes), "):\n")
print(paste(paste0(big_hikes$State, "(", big_hikes$hike_yr, ",+", round(big_hikes$hike_sz, 2), ")"), collapse = ", "))

ps_gas <- pair_stack %>%
  left_join(big_hikes, by = "State") %>%
  mutate(rel_hike = if_else(!is.na(hike_yr), pmax(-4L, pmin(4L, as.integer(Year - hike_yr))), -999L))

m_es_gas <- feols(log_MotorGas_pc ~ i(rel_hike, ref = c(-1, -999)) + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year,
                  data = ps_gas, weights = ~w_invdeg, cluster = ~State + PairID)
es_gas_df <- tidy_fe(m_es_gas, "ES_BigGasHike_logMotorGas") %>% filter(grepl("rel_hike", term))
print(as.data.frame(es_gas_df %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# Compare TWFE vs DLR (weighted & unweighted) + LORO + LOSO on GasTax_lag1 & cum_stat_hike_lag1
gas_diag <- map_dfr(c("GasTax_lag1", "cum_stat_hike_lag1"), function(x) {
  f_twfe <- as.formula(paste0("log_MotorGas_pc ~ ", x, " + log_RealGDP_pc + CDD_z + HDD_z | State + Year"))
  f_ry   <- as.formula(paste0("log_MotorGas_pc ~ ", x, " + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year"))
  f_dlr  <- as.formula(paste0("log_MotorGas_pc ~ ", x, " + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year"))
  m_twfe <- feols(f_twfe, data = p_b38, cluster = ~State)
  m_ry   <- feols(f_ry,   data = p_b38, cluster = ~State)
  m_dlr  <- feols(f_dlr,  data = pair_stack, weights = ~w_invdeg, cluster = ~State + PairID)
  m_dlru <- feols(f_dlr,  data = pair_stack, cluster = ~State + PairID)
  loso_t <- sapply(border_states, function(s) {
    coeftable(feols(f_dlr, data = pair_stack %>% filter(State != s & Partner != s),
                    weights = ~w_invdeg, cluster = ~State + PairID))[x, 3]
  })
  loro_t <- sapply(unique(state_reg$CensusRegion), function(r) {
    coeftable(feols(f_dlr, data = pair_stack %>% filter(CensusRegion != r & PartnerRegion != r),
                    weights = ~w_invdeg, cluster = ~State + PairID))[x, 3]
  })
  tibble(
    x = x,
    b_twfe = coeftable(m_twfe)[x, 1], t_twfe = coeftable(m_twfe)[x, 3],
    b_ry   = coeftable(m_ry)[x, 1],   t_ry   = coeftable(m_ry)[x, 3],
    b_dlr_w = coeftable(m_dlr)[x, 1], se_dlr_w = coeftable(m_dlr)[x, 2],
    t_dlr_w = coeftable(m_dlr)[x, 3], p_dlr_w = coeftable(m_dlr)[x, 4],
    t_dlr_uw = coeftable(m_dlru)[x, 3],
    loso_min_t = min(abs(loso_t)), loso_worst = border_states[which.min(abs(loso_t))],
    loro_min_t = min(abs(loro_t)), loro_worst = unique(state_reg$CensusRegion)[which.min(abs(loro_t))]
  )
})
cat("\nGasTax -> log_MotorGas_pc Comparison (TWFE vs RegYr vs Border-Pair DLR, LOSO, LORO):\n")
print(as.data.frame(gas_diag %>% mutate(across(where(is.numeric), ~round(.x, 4)))))
write.csv(gas_diag, file.path(out_dir, "hunt9_pass4_cjB_gastax_summary.csv"), row.names = FALSE)
write.csv(es_gas_df, file.path(out_dir, "hunt9_pass4_cjB_gastax_es.csv"), row.names = FALSE)

# ==============================================================================
# CROWN JEWEL C: 1970-2016 EHA DIFFUSION — LOSO, LOPO, FIXED-1980 NETWORK, LOGIT
# ==============================================================================
cat("\n====================================================================\n")
cat("CROWN JEWEL C: 1970-2016 DIFFUSION — LOSO, LOPO, FIXED-1980 NET, LOGIT\n")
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

# Fixed 1975-1985 average ideology network (100% time-invariant, pre-modern climate era!)
cw_base80 <- cw_raw %>% filter(Year >= 1975 & Year <= 1985) %>%
  group_by(State) %>% summarise(base80_z = mean(mass_comp_z, na.rm = TRUE), .groups = "drop")
net_fix80 <- all_pairs_40 %>%
  left_join(cw_base80, by = "State") %>%
  left_join(cw_base80, by = c("Peer" = "State"), suffix = c("_s", "_p")) %>%
  mutate(d80 = abs(base80_z_s - base80_z_p)) %>%
  group_by(State) %>%
  mutate(w_fix80 = if_else(is_nbr == 0L, exp(-0.5 * (d80 / 0.5)^2), 0)) %>%
  mutate(w_fix80 = w_fix80 / sum(w_fix80, na.rm = TRUE)) %>%
  ungroup() %>%
  select(State, Peer, is_nbr, w_fix80)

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
    left_join(net_fix80 %>% select(State, Peer, w_fix80), by = c("State", "Peer")) %>%
    select(State, Peer, is_nbr, w_kern, w_fix80)
}

eha_b <- bind_rows(lapply(pol22, function(pcol) {
  df_p <- pol_raw %>% select(State, Year, val = all_of(pcol)) %>% filter(!is.na(val)) %>%
    arrange(State, Year) %>% mutate(adopted = as.integer(val > 0)) %>%
    group_by(State) %>% mutate(adopted_lag1 = lag(adopted, 1), ever_adopted_lag1 = cummax(replace_na(adopted_lag1, 0L))) %>% ungroup()
  yrs_p <- sort(unique(df_p$Year[df_p$Year >= 1970 & !is.na(df_p$adopted_lag1)]))
  bind_rows(lapply(yrs_p, function(yr) {
    sub_y <- df_p %>% filter(Year == yr)
    if (sum(sub_y$adopted_lag1 == 1, na.rm = TRUE) == 0) return(NULL)
    exp_y <- peer_net_list[[as.character(yr)]] %>%
      inner_join(sub_y %>% select(Peer = State, p_lag1 = adopted_lag1), by = "Peer") %>%
      group_by(State) %>%
      summarise(
        n_nbr = sum(is_nbr == 1L),
        nbr_share_lag1   = if_else(n_nbr > 0, sum(is_nbr * p_lag1) / n_nbr, NA_real_),
        nonnbr_kern_lag1 = sum(w_kern * p_lag1),
        nonnbr_fix80_lag1 = sum(w_fix80 * p_lag1),
        .groups = "drop"
      )
    sub_y %>% filter(ever_adopted_lag1 == 0L) %>%
      transmute(State, Year, Policy = pcol, adopt = adopted) %>%
      left_join(exp_y, by = "State")
  }))
})) %>%
  left_join(cw_raw %>% select(State, Year, mass_cult_lag1, mass_econ_lag1, ideol_q5_lag1, policy_soc_lag1), by = c("State", "Year")) %>%
  filter(!is.na(nbr_share_lag1))

# Fixed-1980 network check + Logit check + LOSO + LOPO
m_fix80 <- feols(adopt ~ nbr_share_lag1 + nonnbr_fix80_lag1 | State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1],
                 data = eha_b, cluster = ~State)
m_logit <- feglm(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 + mass_cult_lag1 + mass_econ_lag1 + policy_soc_lag1 | State + Policy^Year,
                 family = binomial("logit"), data = eha_b, cluster = ~State)

cat("Fixed 1975-1985 Ideological Network (zero peer-sorting endogeneity!):\n")
print(as.data.frame(tidy_fe(m_fix80, "EHA_Fix80_PolQ5") %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))
cat("\nLogit EHA (State + Policy^Year FE):\n")
print(as.data.frame(tidy_fe(m_logit, "EHA_Logit") %>% filter(grepl("nbr|nonnbr", term)) %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# LOSO (38 states) and LOPO (22 policies) on T1a (State + Policy^Year + Policy^ideol_q5 + Policy[mass_cult, mass_econ, policy_soc])
loso_eha <- sapply(border_states, function(s) {
  coeftable(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 | State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1],
                  data = eha_b %>% filter(State != s), cluster = ~State))["nonnbr_kern_lag1", 3]
})
lopo_eha <- sapply(unique(eha_b$Policy), function(pp) {
  coeftable(feols(adopt ~ nbr_share_lag1 + nonnbr_kern_lag1 | State + Policy^Year + Policy^ideol_q5_lag1 + Policy[mass_cult_lag1, mass_econ_lag1, policy_soc_lag1],
                  data = eha_b %>% filter(Policy != pp), cluster = ~State))["nonnbr_kern_lag1", 3]
})
cat(sprintf("EHA nonnbr_kern_lag1 LOSO (38 states): min |t| = %.3f (dropping %s), all p<0.01 = %s\n",
            min(abs(loso_eha)), border_states[which.min(abs(loso_eha))], all(abs(loso_eha) > 2.7)))
cat(sprintf("EHA nonnbr_kern_lag1 LOPO (22 policies): min |t| = %.3f (dropping %s), all p<0.01 = %s\n",
            min(abs(lopo_eha)), unique(eha_b$Policy)[which.min(abs(lopo_eha))], all(abs(lopo_eha) > 2.7)))

# ==============================================================================
# CROWN JEWEL D: LONG-DIFFERENCE BORDER PAIRS (1999->2016) FOR CULTURAL IDEOLOGY & SOLAR
# ==============================================================================
cat("\n====================================================================\n")
cat("CROWN JEWEL D: 1999->2016 LONG-DIFFERENCE BORDER PAIRS (72 PAIRS)\n")
cat("====================================================================\n")

p_ld <- p %>%
  filter(Year %in% c(1999, 2016)) %>%
  select(State, Year, climate_irt, Pol_MandateCount, Pol_IncentiveEffCount, RPS_binding,
         mass_cult_con_est, mass_econ_con_est, Ideology, log_RealGDP_pc, Gen_Solar_Share, log_Elec_CO2_pc) %>%
  pivot_wider(names_from = Year, values_from = -c(State, Year)) %>%
  transmute(
    State,
    d_irt    = climate_irt_2016 - climate_irt_1999,
    d_mand   = Pol_MandateCount_2016 - Pol_MandateCount_1999,
    d_inc    = Pol_IncentiveEffCount_2016 - Pol_IncentiveEffCount_1999,
    d_rps    = RPS_binding_2016 - RPS_binding_1999,
    d_cult   = mass_cult_con_est_2016 - mass_cult_con_est_1999,
    d_econ   = mass_econ_con_est_2016 - mass_econ_con_est_1999,
    d_ideol  = Ideology_2016 - Ideology_1999,
    d_gdp    = log_RealGDP_pc_2016 - log_RealGDP_pc_1999,
    d_solar  = Gen_Solar_Share_2016 - Gen_Solar_Share_1999,
    d_co2    = log_Elec_CO2_pc_2016 - log_Elec_CO2_pc_1999
  )

# Border-pair cross-border difference of 17-year long differences! (Eliminates ALL AR(1) serial correlation!)
bp_ld <- b_disc %>%
  inner_join(p_ld, by = c("State1" = "State")) %>%
  inner_join(p_ld, by = c("State2" = "State"), suffix = c("_1", "_2")) %>%
  transmute(
    PairID, State1, State2,
    dd_irt   = d_irt_1 - d_irt_2,
    dd_mand  = d_mand_1 - d_mand_2,
    dd_inc   = d_inc_1 - d_inc_2,
    dd_rps   = d_rps_1 - d_rps_2,
    dd_cult  = d_cult_1 - d_cult_2,
    dd_econ  = d_econ_1 - d_econ_2,
    dd_ideol = d_ideol_1 - d_ideol_2,
    dd_gdp   = d_gdp_1 - d_gdp_2,
    dd_solar = d_solar_1 - d_solar_2,
    dd_co2   = d_co2_1 - d_co2_2
  )

ld_res <- bind_rows(
  tidy_fe(feols(dd_mand ~ dd_cult + dd_econ + dd_ideol + dd_gdp, data = bp_ld, cluster = ~State1 + State2), "LD9916_Border_MandateCount"),
  tidy_fe(feols(dd_inc  ~ dd_cult + dd_econ + dd_ideol + dd_gdp, data = bp_ld, cluster = ~State1 + State2), "LD9916_Border_IncentiveCount"),
  tidy_fe(feols(dd_irt  ~ dd_cult + dd_econ + dd_ideol + dd_gdp, data = bp_ld, cluster = ~State1 + State2), "LD9916_Border_ClimateIRT"),
  tidy_fe(feols(dd_rps  ~ dd_cult + dd_econ + dd_ideol + dd_gdp, data = bp_ld, cluster = ~State1 + State2), "LD9916_Border_RPS"),
  tidy_fe(feols(dd_solar ~ dd_irt + dd_gdp, data = bp_ld, cluster = ~State1 + State2), "LD9916_Border_Solar_on_IRT")
)
write.csv(ld_res, file.path(out_dir, "hunt9_pass4_cjD_longdiff_borders.csv"), row.names = FALSE)
print(as.data.frame(ld_res %>% filter(term != "(Intercept)") %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

# Check C6 (climate_irt_lag1 -> Gen_Solar_Share) dropping CA & NV simultaneously!
m_c6_noCANV <- feols(Gen_Solar_Share ~ climate_irt_lag1 + log_RealGDP_pc + Ideology_lag1 | PairID^State + PairID^Year,
                     data = pair_stack %>% filter(!(State %in% c("CA","NV")) & !(Partner %in% c("CA","NV"))),
                     weights = ~w_invdeg, cluster = ~State + PairID)
cat("\nC6 (climate_irt_lag1 -> Gen_Solar_Share) dropping CA & NV simultaneously:\n")
print(as.data.frame(tidy_fe(m_c6_noCANV, "C6_No_CA_NV") %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))))

cat("\nDONE: Hunt 9 Pass 4 Crown Jewel Verification Complete!\n")
