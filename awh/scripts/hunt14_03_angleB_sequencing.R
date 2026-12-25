#!/usr/bin/env Rscript
# Wave-3 Hunter 14 - Angle B: Policy Portfolio Sequencing, Guttman Scalability & Path Dependence
# STRICT DISCOVERY LOCK: 40 Discovery states ONLY, Year <= 2016 ONLY.

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
cache_dir <- file.path(repo_root, "awh/data_cache")
raw_dir   <- file.path(cache_dir, "repo_data")
out_dir   <- file.path(repo_root, "awh/outputs")

# 0. STRICT DISCOVERY LOCK
holdout <- read_csv(file.path(repo_root, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
disc_states <- holdout %>% filter(!holdout_state) %>% pull(State)
stopifnot(length(disc_states) == 40)

panel <- readRDS(file.path(cache_dir, "master_panel_v2.rds")) %>%
  filter(State %in% disc_states, Year <= 2016)
stopifnot(n_distinct(panel$State) == 40, max(panel$Year) == 2016)

# Classify Discovery states by partisan baseline (mean UnifiedDem - UnifiedRep & Ideology 1998-2016)
# Plus pre-2004 baseline Ideology to avoid post-treatment contamination!
state_party <- panel %>%
  group_by(State) %>%
  summarise(
    mean_Ideol_98_03 = mean(Ideology[Year <= 2003], na.rm = TRUE),
    mean_Ideol_all   = mean(Ideology, na.rm = TRUE),
    TW_MRP_Ideol     = first(TW_MRP_Ideology),
    share_UnifDem    = mean(UnifiedDem, na.rm = TRUE),
    share_UnifRep    = mean(UnifiedRep, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    # Note: in Shor-McCarty Ideology, higher = more conservative! Check sign!
    PartisanGroup = case_when(
      TW_MRP_Ideol <= quantile(TW_MRP_Ideol, 1/3, na.rm = TRUE) ~ "Blue",
      TW_MRP_Ideol >= quantile(TW_MRP_Ideol, 2/3, na.rm = TRUE) ~ "Red",
      TRUE ~ "Purple"
    )
  )

cat("Partisan group check (TW_MRP_Ideology sign & counts):\n")
print(state_party %>% group_by(PartisanGroup) %>%
        summarise(n = n(), mean_TW = mean(TW_MRP_Ideol), mean_SM = mean(mean_Ideol_all),
                  mean_UnifDem = mean(share_UnifDem), mean_UnifRep = mean(share_UnifRep),
                  states = paste(State, collapse = ",")))

# Read all raw individual policy CSVs (1970-2016) cleanly, excluding post-2016-only & z_gasoline_tax (continuous)
pol_dir <- file.path(raw_dir, "replication/policy_data")
target_pols <- c(
  "netmeter_yearadopted_21", "w_Environment_Solar_TaxCredit_21", "environment_publicbenefit_funds_21",
  "w4_environment_state_rps_21", "x_RPS_targets_bindingonly", "w_ee_21", "x_eers",
  "w4_electric_decoupling_21", "w4_gas_decoupling_21", "public_building_standards",
  "climate_action_plan_21", "pace_21", "w_complete_streets_21", "w_gg_rr_21",
  "w_ghg_targets_21", "environment_ghg_cap_21", "environment_CA_car_emissions_standards_21",
  "fgd_21", "ghg_standards_21", "w_mgpo_21", "community_solar", "w_environment_state_nepas_21"
)

read_pol_full <- function(pname) {
  df <- read_csv(file.path(pol_dir, paste0(pname, ".csv")), show_col_types = FALSE, name_repair = "minimal")
  yr_cols <- grep("^[0-9]{4}$", names(df), value = TRUE)
  st_col <- names(df)[1]
  df %>%
    select(State = all_of(st_col), all_of(yr_cols)) %>%
    filter(State %in% disc_states) %>%
    pivot_longer(-State, names_to = "Year", values_to = "val") %>%
    mutate(Year = as.integer(Year), val = suppressWarnings(as.numeric(val)), policy = pname) %>%
    filter(Year >= 1970, Year <= 2016)
}

pol_long <- map_dfr(target_pols, read_pol_full) %>%
  mutate(adopted = as.integer(!is.na(val) & val > 0))

# Build full balanced 40 states x 1970-2016 grid (if a CSV started later e.g. 2000/2008, pre-start is 0)
pol_wide <- expand_grid(State = disc_states, Year = 1970:2016, policy = target_pols) %>%
  left_join(pol_long %>% select(State, Year, policy, adopted), by = c("State", "Year", "policy")) %>%
  mutate(adopted = replace_na(adopted, 0L)) %>%
  pivot_wider(names_from = policy, values_from = adopted)

# ------------------------------------------------------------------------------
# 1. EXACT GUTTMAN SCALABILITY & LOEVINGER'S H (Cross-sections & Red vs Blue)
# ------------------------------------------------------------------------------
# Loevinger H_ij = 1 - E_ij / E_ij_indep, where for p_i < p_j (item i harder than item j),
# a Guttman error is (X_i = 1, X_j = 0). H = 1 - sum(E_ij) / sum(E_ij_indep).
# Classic Guttman Reproducibility CR = 1 - (total errors / (N * K)) using Cornell/Goodenough ordering.
compute_scalability <- function(mat) {
  # drop constant columns (all 0 or all 1)
  p <- colMeans(mat, na.rm = TRUE)
  keep <- which(p > 0 & p < 1)
  if (length(keep) < 3) return(tibble(n_states = nrow(mat), k_items = length(keep), CR = NA, MMR = NA, CS = NA, Loevinger_H = NA))
  M <- mat[, keep, drop = FALSE]
  p <- colMeans(M)
  # order items from easiest (highest p) to hardest (lowest p)
  ord <- order(p, decreasing = TRUE)
  M <- M[, ord, drop = FALSE]
  p <- p[ord]
  N <- nrow(M)
  K <- ncol(M)

  # Goodenough-Edwards Guttman errors: for each row with total score s, ideal pattern is s ones then K-s zeros
  row_s <- rowSums(M)
  errs <- 0
  for (i in seq_len(N)) {
    ideal <- c(rep(1L, row_s[i]), rep(0L, K - row_s[i]))
    errs <- errs + sum(M[i, ] != ideal)
  }
  CR <- 1 - errs / (N * K)
  MMR <- mean(pmax(p, 1 - p))
  CS <- ifelse(MMR < 1, (CR - MMR) / (1 - MMR), NA_real_)

  # Loevinger's H (exact Mokken scalability coefficient)
  tot_err <- 0
  tot_exp <- 0
  for (j in 1:(K - 1)) {
    for (k in (j + 1):K) {
      # p[j] >= p[k], so item k is harder; Guttman error is M[,k]==1 & M[,j]==0
      obs_err <- mean(M[, k] == 1 & M[, j] == 0)
      exp_err <- p[k] * (1 - p[j])
      tot_err <- tot_err + obs_err
      tot_exp <- tot_exp + exp_err
    }
  }
  H <- ifelse(tot_exp > 0, 1 - tot_err / tot_exp, NA_real_)
  tibble(n_states = N, k_items = K, CR = CR, MMR = MMR, CS = CS, Loevinger_H = H)
}

# Core 15 policy portfolio + full 22 policy portfolio across years & partisan groups
core15 <- c("netmeter_yearadopted_21", "w_Environment_Solar_TaxCredit_21", "environment_publicbenefit_funds_21",
            "w4_environment_state_rps_21", "x_RPS_targets_bindingonly", "w_ee_21", "x_eers",
            "w4_electric_decoupling_21", "w4_gas_decoupling_21", "public_building_standards",
            "climate_action_plan_21", "pace_21", "w_ghg_targets_21", "environment_ghg_cap_21",
            "environment_CA_car_emissions_standards_21")

scal_res <- list()
for (yr in c(2000, 2005, 2010, 2016)) {
  d_yr <- pol_wide %>% filter(Year == yr) %>% left_join(state_party, by = "State")
  scal_res[[length(scal_res)+1]] <- compute_scalability(as.matrix(d_yr[, target_pols])) %>% mutate(Year = yr, Set = "All22", Group = "All40")
  scal_res[[length(scal_res)+1]] <- compute_scalability(as.matrix(d_yr[, core15])) %>% mutate(Year = yr, Set = "Core15", Group = "All40")
  for (g in c("Blue", "Purple", "Red")) {
    dg <- d_yr %>% filter(PartisanGroup == g)
    scal_res[[length(scal_res)+1]] <- compute_scalability(as.matrix(dg[, core15])) %>% mutate(Year = yr, Set = "Core15", Group = g)
  }
}
scal_tbl <- bind_rows(scal_res)
cat("\n=== 1. GUTTMAN SCALABILITY & LOEVINGER H (Discovery 40 states) ===\n")
print(scal_tbl, n = 30)
write_csv(scal_tbl, file.path(out_dir, "hunt14_angleB_guttman_scalability.csv"))

# ------------------------------------------------------------------------------
# 2. ADOPTION ORDER & RED VS BLUE PATHWAY COMPARISON (1970-2016)
# ------------------------------------------------------------------------------
first_yr <- pol_long %>%
  filter(adopted == 1) %>%
  group_by(State, policy) %>%
  summarise(first_yr = min(Year), .groups = "drop")

adopt_by_party <- expand_grid(State = disc_states, policy = target_pols) %>%
  left_join(first_yr, by = c("State", "policy")) %>%
  left_join(state_party %>% select(State, PartisanGroup), by = "State") %>%
  group_by(policy, PartisanGroup) %>%
  summarise(
    n_adopted = sum(!is.na(first_yr)),
    pct_adopted = 100 * mean(!is.na(first_yr)),
    med_yr = median(first_yr, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = PartisanGroup, values_from = c(pct_adopted, med_yr, n_adopted)) %>%
  mutate(
    Blue_minus_Red_pct = pct_adopted_Blue - pct_adopted_Red,
    Red_minus_Blue_yr = med_yr_Red - med_yr_Blue
  ) %>%
  arrange(desc(Blue_minus_Red_pct))

cat("\n=== 2. POLICY ADOPTION RATES & MEDIAN YEARS: BLUE vs PURPLE vs RED ===\n")
print(adopt_by_party %>% select(policy, pct_adopted_Blue, pct_adopted_Purple, pct_adopted_Red, Blue_minus_Red_pct, med_yr_Blue, med_yr_Red), n = 25, width = 160)
write_csv(adopt_by_party, file.path(out_dir, "hunt14_angleB_partisan_pathways.csv"))

# Pairwise precedence matrix for key ladder policies
ladder_pols <- c("w_Environment_Solar_TaxCredit_21", "netmeter_yearadopted_21", "environment_publicbenefit_funds_21",
                 "w4_environment_state_rps_21", "x_RPS_targets_bindingonly", "public_building_standards",
                 "w4_electric_decoupling_21", "w4_gas_decoupling_21", "x_eers", "pace_21",
                 "environment_CA_car_emissions_standards_21", "environment_ghg_cap_21", "community_solar")

prec_rows <- list()
for (i in seq_along(ladder_pols)) {
  for (j in seq_along(ladder_pols)) {
    if (i == j) next
    pA <- ladder_pols[i]; pB <- ladder_pols[j]
    dA <- first_yr %>% filter(policy == pA) %>% select(State, yrA = first_yr)
    dB <- first_yr %>% filter(policy == pB) %>% select(State, yrB = first_yr)
    both <- inner_join(dA, dB, by = "State")
    if (nrow(both) >= 5) {
      prec_rows[[length(prec_rows)+1]] <- tibble(
        PolicyA = pA, PolicyB = pB, n_both = nrow(both),
        pct_A_strictly_before_B = 100 * mean(both$yrA < both$yrB),
        pct_A_leq_B = 100 * mean(both$yrA <= both$yrB),
        med_gap_yrs = median(both$yrB - both$yrA)
      )
    }
  }
}
prec_tbl <- bind_rows(prec_rows)
write_csv(prec_tbl, file.path(out_dir, "hunt14_angleB_precedence_matrix.csv"))

cat("\nStrongest Strict Precedence Pairs (n_both >= 10, pct_A_before_B >= 80%):\n")
print(prec_tbl %>% filter(n_both >= 10, pct_A_strictly_before_B >= 80) %>% arrange(desc(pct_A_strictly_before_B), desc(n_both)), n = 35, width = 160)

# ------------------------------------------------------------------------------
# 3. DYNAMIC POLICY FEEDBACK / PATH DEPENDENCE (Discrete-Time Hazard & Panel LPM)
# Does prior adoption of Incentives (NetMeter, SolarTax, PBF) predict later Mandate adoption
# (Binding RPS, EERS, Electric Decoupling, GHG Cap) controlling for State + Year FE & Partisanship?
# ------------------------------------------------------------------------------
p_dyn <- panel %>%
  select(State, Year, CensusRegion, Ideology, Ideology_lag1, UnifiedDem, UnifiedDem_lag1,
         UnifiedRep, UnifiedRep_lag1, UtilityDereg, RealGDP_M2012USD, Pop_Thousands) %>%
  left_join(pol_wide, by = c("State", "Year")) %>%
  left_join(state_party %>% select(State, PartisanGroup), by = "State") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    IncentiveCount = netmeter_yearadopted_21 + w_Environment_Solar_TaxCredit_21 + environment_publicbenefit_funds_21,
    MandateCount = x_RPS_targets_bindingonly + x_eers + w4_electric_decoupling_21 + environment_ghg_cap_21 + environment_CA_car_emissions_standards_21,
    # Lags (t-1, t-3)
    IncentiveCount_lag1 = lag(IncentiveCount, 1),
    IncentiveCount_lag3 = lag(IncentiveCount, 3),
    netmeter_lag1 = lag(netmeter_yearadopted_21, 1),
    netmeter_lag3 = lag(netmeter_yearadopted_21, 3),
    solartax_lag1 = lag(w_Environment_Solar_TaxCredit_21, 1),
    pbf_lag1      = lag(environment_publicbenefit_funds_21, 1),
    rps_lag1      = lag(x_RPS_targets_bindingonly, 1),
    # Adoption hazard indicators (1 in year of first adoption, 0 before, NA after!)
    haz_rps    = ifelse(lag(x_RPS_targets_bindingonly, 1) == 1, NA_integer_, x_RPS_targets_bindingonly),
    haz_eers   = ifelse(lag(x_eers, 1) == 1, NA_integer_, x_eers),
    haz_edec   = ifelse(lag(w4_electric_decoupling_21, 1) == 1, NA_integer_, w4_electric_decoupling_21),
    haz_gdec   = ifelse(lag(w4_gas_decoupling_21, 1) == 1, NA_integer_, w4_gas_decoupling_21),
    haz_ghgcap = ifelse(lag(environment_ghg_cap_21, 1) == 1, NA_integer_, environment_ghg_cap_21),
    haz_pace   = ifelse(lag(pace_21, 1) == 1, NA_integer_, pace_21),
    d_MandateCount = MandateCount - lag(MandateCount, 1),
    log_GDPpc = log(RealGDP_M2012USD / Pop_Thousands)
  ) %>%
  ungroup()

fb_models <- list(
  "MandateCount ~ Incent_lag1 (TWFE)"      = feols(MandateCount ~ IncentiveCount_lag1 + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 + log_GDPpc | State + Year, data = p_dyn, vcov = ~State),
  "MandateCount ~ Incent_lag1 (RegYr)"     = feols(MandateCount ~ IncentiveCount_lag1 + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 + log_GDPpc | State + CensusRegion^Year, data = p_dyn, vcov = ~State),
  "MandateCount ~ Incent_lag3 (RegYr)"     = feols(MandateCount ~ IncentiveCount_lag3 + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 + log_GDPpc | State + CensusRegion^Year, data = p_dyn, vcov = ~State),
  "MandateCount ~ Indiv_lag1 (RegYr)"      = feols(MandateCount ~ netmeter_lag1 + solartax_lag1 + pbf_lag1 + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + CensusRegion^Year, data = p_dyn, vcov = ~State),
  "Haz_RPS ~ Incent_lag1 (YearFE+Party)"   = feols(haz_rps ~ IncentiveCount_lag1 + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 + log_GDPpc | CensusRegion^Year, data = p_dyn, vcov = ~State),
  "Haz_EERS ~ Incent_lag1 (YearFE+Party)"  = feols(haz_eers ~ IncentiveCount_lag1 + rps_lag1 + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 + log_GDPpc | CensusRegion^Year, data = p_dyn, vcov = ~State),
  "Haz_EDec ~ Incent_lag1 (YearFE+Party)"  = feols(haz_edec ~ IncentiveCount_lag1 + rps_lag1 + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 + log_GDPpc | CensusRegion^Year, data = p_dyn, vcov = ~State),
  "Haz_GHGCap ~ Incent_lag1 (YearFE+Party)"= feols(haz_ghgcap ~ IncentiveCount_lag1 + rps_lag1 + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 + log_GDPpc | CensusRegion^Year, data = p_dyn, vcov = ~State),
  "MandateCount ~ Incent_lag1 x Red (RegYr)" = feols(MandateCount ~ IncentiveCount_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + CensusRegion^Year, data = p_dyn, vcov = ~State)
)

fb_tbl <- imap_dfr(fb_models, function(m, nm) {
  ct <- as.data.frame(coeftable(m))
  ct$term <- rownames(ct)
  tibble(model = nm, n = nobs(m), term = ct$term, est = ct$Estimate, se = ct$`Std. Error`, t_stat = ct$`t value`, p_val = ct$`Pr(>|t|)`)
})
write_csv(fb_tbl, file.path(out_dir, "hunt14_angleB_feedback_models.csv"))

cat("\n=== 3. POLICY FEEDBACK / PATH DEPENDENCE MODELS ===\n")
print(fb_tbl %>% filter(grepl("Incent|netmeter|solartax|pbf|rps_lag1", term)), n = 40, width = 160)
