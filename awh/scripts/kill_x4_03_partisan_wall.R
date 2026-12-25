#!/usr/bin/env Rscript
# Hostile Reviewer 2 Kill-Tester X4 - Target 3 (X4c):
# The Two-Regime Partisan Climate Policy Wall (Core15 Guttman Scalability & Red-State Incentive Substitution Ceiling)
# Tests: Discovery 40, Holdout A (10st & 35 BP), Holdout B (2017-2020 & 2020 CS), Full 50 (1998-2020), 107 BP,
# Restriction-of-Range Monte Carlo Audit of within-party Loevinger H collapse,
# IncentiveCount_lag1 x Red -> MandateCount (with PartisanGroup^Year FE!), State[Year], Lead-1/Lead-2,
# Red-State Floor/Zero-Variance Audit, 50/50 LOSO, 4/4 LORO, B=500 RI, sensemakr!

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999)
set.seed(403)

wt_root   <- getwd()
data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
raw_dir   <- file.path(data_root, "repo_data")
out_dir   <- file.path(wt_root, "awh/outputs")

holdout <- read_csv(file.path(wt_root, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
disc_states <- holdout %>% filter(!holdout_state) %>% pull(State)
hold_states <- holdout %>% filter(holdout_state) %>% pull(State)

panel <- readRDS(file.path(data_root, "master_panel_v2.rds")) %>%
  select(-any_of("holdout_state")) %>%
  mutate(holdout_state = State %in% hold_states) %>%
  arrange(State, Year)

borders <- read_csv(file.path(data_root, "state_borders.csv"), show_col_types = FALSE) %>%
  mutate(holdout_pair = (State1 %in% hold_states | State2 %in% hold_states))

# Classify ALL 50 states using BOTH:
# (a) Fixed Discovery tertile cutoffs of TW_MRP_Ideology (strict OOS classification for Holdout A!)
# (b) Full-50 tertile cutoffs of TW_MRP_Ideology
st_party <- panel %>%
  group_by(State) %>%
  summarise(
    holdout_state = first(holdout_state),
    CensusRegion  = first(CensusRegion),
    TW_MRP_Ideol  = first(TW_MRP_Ideology),
    mean_Ideol_98_03 = mean(Ideology[Year <= 2003], na.rm = TRUE),
    share_UnifDem = mean(UnifiedDem, na.rm = TRUE),
    share_UnifRep = mean(UnifiedRep, na.rm = TRUE),
    .groups = "drop"
  )

disc_q <- quantile(st_party$TW_MRP_Ideol[!st_party$holdout_state], probs = c(1/3, 2/3), na.rm = TRUE)
full_q <- quantile(st_party$TW_MRP_Ideol, probs = c(1/3, 2/3), na.rm = TRUE)

st_party <- st_party %>%
  mutate(
    PartisanGroup = case_when(
      TW_MRP_Ideol <= disc_q[1] ~ "Blue",
      TW_MRP_Ideol >= disc_q[2] ~ "Red",
      TRUE ~ "Purple"
    ),
    PartisanGroup_Full50Q = case_when(
      TW_MRP_Ideol <= full_q[1] ~ "Blue",
      TW_MRP_Ideol >= full_q[2] ~ "Red",
      TRUE ~ "Purple"
    )
  )

cat("Holdout A 10 states PartisanGroup assignments (using fixed Discovery tertile cutoffs):\n")
print(st_party %>% filter(holdout_state) %>% select(State, CensusRegion, TW_MRP_Ideol, PartisanGroup, PartisanGroup_Full50Q, share_UnifDem, share_UnifRep))
cat("\nFull 50 counts by PartisanGroup (fixed Disc cutoffs):\n")
print(st_party %>% count(holdout_state, PartisanGroup))

# Read all 22 binary policy CSVs cleanly through 2020 (1970-2020)
pol_dir <- file.path(raw_dir, "replication/policy_data")
target_pols <- c(
  "netmeter_yearadopted_21", "w_Environment_Solar_TaxCredit_21", "environment_publicbenefit_funds_21",
  "w4_environment_state_rps_21", "x_RPS_targets_bindingonly", "w_ee_21", "x_eers",
  "w4_electric_decoupling_21", "w4_gas_decoupling_21", "public_building_standards",
  "climate_action_plan_21", "pace_21", "w_complete_streets_21", "w_gg_rr_21",
  "w_ghg_targets_21", "environment_ghg_cap_21", "environment_CA_car_emissions_standards_21",
  "fgd_21", "ghg_standards_21", "w_mgpo_21", "community_solar", "w_environment_state_nepas_21"
)
core15 <- c(
  "netmeter_yearadopted_21", "w_Environment_Solar_TaxCredit_21", "environment_publicbenefit_funds_21",
  "w4_environment_state_rps_21", "x_RPS_targets_bindingonly", "w_ee_21", "x_eers",
  "w4_electric_decoupling_21", "w4_gas_decoupling_21", "public_building_standards",
  "climate_action_plan_21", "pace_21", "w_ghg_targets_21", "environment_ghg_cap_21",
  "environment_CA_car_emissions_standards_21"
)

read_pol_50 <- function(pname) {
  df <- read_csv(file.path(pol_dir, paste0(pname, ".csv")), show_col_types = FALSE, name_repair = "minimal")
  yr_cols <- grep("^[0-9]{4}$", names(df), value = TRUE)
  st_col <- names(df)[1]
  df %>%
    select(State = all_of(st_col), all_of(yr_cols)) %>%
    filter(State %in% holdout$State) %>%
    pivot_longer(-State, names_to = "Year", values_to = "val") %>%
    mutate(Year = as.integer(Year), val = suppressWarnings(as.numeric(val)), policy = pname) %>%
    filter(Year >= 1970, Year <= 2020)
}

pol_long <- map_dfr(target_pols, read_pol_50) %>%
  mutate(adopted = as.integer(!is.na(val) & val > 0))

pol_wide <- expand_grid(State = holdout$State, Year = 1970:2020, policy = target_pols) %>%
  left_join(pol_long %>% select(State, Year, policy, adopted), by = c("State", "Year", "policy")) %>%
  mutate(adopted = replace_na(adopted, 0L)) %>%
  pivot_wider(names_from = policy, values_from = adopted)

# ==============================================================================
# PART 3A: GUTTMAN / MOKKEN LOEVINGER'S H ACROSS 2000, 2005, 2010, 2016, 2020
#          + HOSTILE RESTRICTION-OF-RANGE MONTE CARLO BENCHMARK!
# ==============================================================================
compute_scalability <- function(mat) {
  p <- colMeans(mat, na.rm = TRUE)
  keep <- which(p > 0 & p < 1)
  if (length(keep) < 3) return(tibble(n_states = nrow(mat), k_items = length(keep), CR = NA_real_, MMR = NA_real_, CS = NA_real_, Loevinger_H = NA_real_))
  M <- mat[, keep, drop = FALSE]
  p <- colMeans(M)
  ord <- order(p, decreasing = TRUE)
  M <- M[, ord, drop = FALSE]
  p <- p[ord]
  N <- nrow(M); K <- ncol(M)

  row_s <- rowSums(M)
  errs <- 0
  for (i in seq_len(N)) {
    ideal <- c(rep(1L, row_s[i]), rep(0L, K - row_s[i]))
    errs <- errs + sum(M[i, ] != ideal)
  }
  CR <- 1 - errs / (N * K)
  MMR <- mean(pmax(p, 1 - p))
  CS <- ifelse(MMR < 1, (CR - MMR) / (1 - MMR), NA_real_)

  tot_err <- 0; tot_exp <- 0
  for (j in 1:(K - 1)) {
    for (k in (j + 1):K) {
      obs_err <- mean(M[, k] == 1 & M[, j] == 0)
      exp_err <- p[k] * (1 - p[j])
      tot_err <- tot_err + obs_err
      tot_exp <- tot_exp + exp_err
    }
  }
  H <- ifelse(tot_exp > 0, 1 - tot_err / tot_exp, NA_real_)
  tibble(n_states = N, k_items = K, CR = CR, MMR = MMR, CS = CS, Loevinger_H = H)
}

scal_rows <- list()
for (yr in c(2000, 2005, 2010, 2016, 2020)) {
  d_yr <- pol_wide %>% filter(Year == yr) %>% left_join(st_party, by = "State")

  # Discovery 40
  d40 <- d_yr %>% filter(!holdout_state)
  scal_rows[[length(scal_rows)+1]] <- compute_scalability(as.matrix(d40[, core15])) %>% mutate(Year = yr, Set = "Core15", Sample = "Disc40", Group = "All")
  # Holdout A 10
  d10 <- d_yr %>% filter(holdout_state)
  scal_rows[[length(scal_rows)+1]] <- compute_scalability(as.matrix(d10[, core15])) %>% mutate(Year = yr, Set = "Core15", Sample = "HoldoutA10", Group = "All")
  scal_rows[[length(scal_rows)+1]] <- compute_scalability(as.matrix(d10[, target_pols])) %>% mutate(Year = yr, Set = "All22", Sample = "HoldoutA10", Group = "All")
  # Full 50
  scal_rows[[length(scal_rows)+1]] <- compute_scalability(as.matrix(d_yr[, core15])) %>% mutate(Year = yr, Set = "Core15", Sample = "Full50", Group = "All")
  scal_rows[[length(scal_rows)+1]] <- compute_scalability(as.matrix(d_yr[, target_pols])) %>% mutate(Year = yr, Set = "All22", Sample = "Full50", Group = "All")
  # Within Blue / Purple / Red on Full 50 (fixed Disc cutoffs AND Full50 cutoffs)
  for (g in c("Blue", "Purple", "Red")) {
    dg <- d_yr %>% filter(PartisanGroup == g)
    scal_rows[[length(scal_rows)+1]] <- compute_scalability(as.matrix(dg[, core15])) %>% mutate(Year = yr, Set = "Core15", Sample = "Full50", Group = g)
    dg2 <- d_yr %>% filter(PartisanGroup_Full50Q == g)
    scal_rows[[length(scal_rows)+1]] <- compute_scalability(as.matrix(dg2[, core15])) %>% mutate(Year = yr, Set = "Core15", Sample = "Full50_FullQ", Group = g)
  }
}

# HOSTILE CHECK: Restriction-of-Range Monte Carlo Simulation!
# Under a PURE SINGLE-DIMENSION 2PL IRT model (NO two-regime wall, smooth continuous latent trait theta ~ N(0,1),
# with item difficulty/discrimination calibrated so overall Full-50 Core15 H matches observed 2020 H ~ 0.57),
# what happens to Loevinger's H when you split states into Top/Middle/Bottom tertiles of a noisy proxy of theta
# (with cor(proxy, theta) matching observed cor(TW_MRP_Ideol, climate_irt_2020))?!
d20_50 <- pol_wide %>% filter(Year == 2020) %>% left_join(st_party, by = "State") %>%
  left_join(panel %>% filter(Year == 2020) %>% select(State, climate_irt), by = "State")
r_tw_irt <- abs(cor(d20_50$TW_MRP_Ideol, d20_50$climate_irt, use = "complete.obs"))
p_obs20 <- colMeans(as.matrix(d20_50[, core15]))
# Calibrate 2PL alpha so overall H matches observed Full50 2020 H
obs_H20 <- compute_scalability(as.matrix(d20_50[, core15]))$Loevinger_H
cat(sprintf("\n=== HOSTILE RESTRICTION-OF-RANGE CHECK (2020 Full 50 Core15) ===\n"))
cat(sprintf("Observed Full-50 2020 Core15 Loevinger H = %.3f | |cor(TW_MRP_Ideol, climate_irt_2020)| = %.3f\n", obs_H20, r_tw_irt))

# Grid-search 2PL discrimination 'a' to match obs_H20 on N=50, K=15
sim_2pl_once <- function(a, p_vec, r_proxy) {
  N <- 50; K <- length(p_vec)
  theta <- rnorm(N)
  proxy <- r_proxy * theta + sqrt(1 - r_proxy^2) * rnorm(N)
  # item intercepts b_k calibrated so E[sigmoid(a*theta + b_k)] ≈ p_k (using probit approx scale 1.7)
  b <- qnorm(pmin(pmax(p_vec, 0.04), 0.96)) * sqrt(1 + (a / 1.7)^2) * 1.7
  M <- matrix(0L, N, K)
  for (k in seq_len(K)) {
    pr <- plogis(a * theta + b[k])
    M[, k] <- rbinom(N, 1, pr)
  }
  qs <- quantile(proxy, c(1/3, 2/3))
  g <- ifelse(proxy <= qs[1], "Red", ifelse(proxy >= qs[2], "Blue", "Purple"))
  c(
    All    = compute_scalability(M)$Loevinger_H,
    Blue   = compute_scalability(M[g == "Blue", , drop=FALSE])$Loevinger_H,
    Purple = compute_scalability(M[g == "Purple", , drop=FALSE])$Loevinger_H,
    Red    = compute_scalability(M[g == "Red", , drop=FALSE])$Loevinger_H
  )
}

set.seed(4031)
# Find 'a' matching observed Full50 H (~0.55-0.60)
a_grid <- c(2.0, 2.5, 3.0, 3.5)
sim_summary <- map_dfr(a_grid, function(a_val) {
  sims <- replicate(200, sim_2pl_once(a_val, p_obs20, r_tw_irt))
  tibble(
    alpha_2PL = a_val,
    sim_H_All = mean(sims["All", ], na.rm = TRUE),
    sim_H_Blue = mean(sims["Blue", ], na.rm = TRUE),
    sim_H_Purple = mean(sims["Purple", ], na.rm = TRUE),
    sim_H_Red = mean(sims["Red", ], na.rm = TRUE),
    sd_H_Red = sd(sims["Red", ], na.rm = TRUE)
  )
})
cat("Pure 1-Dimension 2PL Simulation (NO Two-Regime Wall! Pure restriction-of-range inside tertiles):\n")
print(sim_summary)
write_csv(sim_summary, file.path(out_dir, "kill_x4_3a_restriction_of_range_sim.csv"))

scal_tbl <- bind_rows(scal_rows)
write_csv(scal_tbl, file.path(out_dir, "kill_x4_3a_guttman_mokken.csv"))
cat("\n=== 3A. GUTTMAN / LOEVINGER H TABLE (2000-2020: Disc40, HoldoutA10, Full50, Blue/Purple/Red) ===\n")
print(scal_tbl %>% filter(Set == "Core15", Sample %in% c("Disc40", "HoldoutA10", "Full50")) %>%
        select(Year, Sample, Group, n_states, k_items, CR, CS, Loevinger_H), n = 40, width = 130)

# ==============================================================================
# PART 3B: INCENTIVE SUBSTITUTION CEILING (IncentiveCount_lag1 x Red -> MandateCount)
# ==============================================================================
cat("\n=== PART 3B: INCENTIVE COUNT x PARTISAN GROUP -> MANDATE COUNT (1998-2020) ===\n")

p_dyn <- panel %>%
  select(State, Year, holdout_state, CensusRegion, Ideology, Ideology_lag1,
         UnifiedDem, UnifiedDem_lag1, UnifiedRep, UnifiedRep_lag1,
         UtilityDereg, RealGDP_M2012USD, Pop_Thousands) %>%
  left_join(pol_wide, by = c("State", "Year")) %>%
  left_join(st_party %>% select(State, PartisanGroup, PartisanGroup_Full50Q, TW_MRP_Ideol), by = "State") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    IncentiveCount = netmeter_yearadopted_21 + w_Environment_Solar_TaxCredit_21 + environment_publicbenefit_funds_21,
    MandateCount   = x_RPS_targets_bindingonly + x_eers + w4_electric_decoupling_21 + environment_ghg_cap_21 + environment_CA_car_emissions_standards_21,
    Incent_lag1    = lag(IncentiveCount, 1),
    Incent_lag2    = lag(IncentiveCount, 2),
    Incent_lead1   = lead(IncentiveCount, 1),
    Incent_lead2   = lead(IncentiveCount, 2),
    nm_lag1        = lag(netmeter_yearadopted_21, 1),
    stx_lag1       = lag(w_Environment_Solar_TaxCredit_21, 1),
    pbf_lag1       = lag(environment_publicbenefit_funds_21, 1),
    Year_num       = Year - 1998,
    log_GDPpc      = log(RealGDP_M2012USD / Pop_Thousands),
    Red            = as.integer(PartisanGroup == "Red"),
    Blue           = as.integer(PartisanGroup == "Blue"),
    Purple         = as.integer(PartisanGroup == "Purple")
  ) %>%
  ungroup()

# RAW FLOOR / VARIANCE AUDIT: How many Blue / Purple / Red states EVER adopt ANY Mandate?
floor_audit <- p_dyn %>%
  group_by(State, holdout_state, PartisanGroup) %>%
  summarise(
    max_Incent_2016 = max(IncentiveCount[Year <= 2016]),
    max_Incent_2020 = max(IncentiveCount),
    max_Mand_2016   = max(MandateCount[Year <= 2016]),
    max_Mand_2020   = max(MandateCount),
    mand_2020       = MandateCount[Year == 2020],
    incent_2020     = IncentiveCount[Year == 2020],
    changed_Mand    = (max(MandateCount) > min(MandateCount)),
    changed_Incent  = (max(IncentiveCount) > min(IncentiveCount)),
    .groups = "drop"
  )

cat("\nRAW FLOOR / VARIANCE AUDIT BY PARTISAN GROUP (Full 50, 1998-2020):\n")
print(floor_audit %>% group_by(PartisanGroup) %>%
        summarise(
          n_states = n(),
          n_ever_mandate = sum(max_Mand_2020 > 0),
          pct_zero_mandate_always = 100 * mean(max_Mand_2020 == 0),
          mean_mand_2020 = mean(mand_2020),
          sd_mand_2020   = sd(mand_2020),
          mean_incent_2020 = mean(incent_2020),
          n_changed_incent = sum(changed_Incent),
          n_changed_mand   = sum(changed_Mand),
          states_with_mand = paste(State[max_Mand_2020 > 0], collapse = ","),
          .groups = "drop"
        ), width = 160)
write_csv(floor_audit, file.path(out_dir, "kill_x4_3b_floor_audit.csv"))

# Build 107 Border Pairs panel
bp_dyn <- bind_rows(
  borders %>% transmute(PairID, holdout_pair, State = State1),
  borders %>% transmute(PairID, holdout_pair, State = State2)
) %>%
  inner_join(p_dyn, by = "State", relationship = "many-to-many")

# Run complete model battery!
extract_terms <- function(mod, sample_nm, spec_nm) {
  if (is.null(mod)) return(NULL)
  ct <- as.data.frame(coeftable(mod)) %>% rownames_to_column("term") %>%
    filter(grepl("Incent|nm_lag1|stx_lag1|pbf_lag1", term))
  if (nrow(ct) == 0) return(NULL)
  tibble(sample = sample_nm, spec = spec_nm, n = nobs(mod),
         term = ct$term, est = ct$Estimate, se = ct$`Std. Error`, t_stat = ct$`t value`, p_val = ct$`Pr(>|t|)`)
}

m_list <- list()
# Samples
s_3b <- list(
  "Disc40_98_16"       = list(d = p_dyn %>% filter(!holdout_state, Year <= 2016), vc = ~State, bp = FALSE),
  "HoldoutA10_98_16"   = list(d = p_dyn %>% filter(holdout_state, Year <= 2016),  vc = ~State, bp = FALSE),
  "HoldoutA10_98_20"   = list(d = p_dyn %>% filter(holdout_state),                vc = ~State, bp = FALSE),
  "HoldoutB_17_20"     = list(d = p_dyn %>% filter(Year >= 2017),                 vc = ~State, bp = FALSE),
  "HoldoutB_15_20"     = list(d = p_dyn %>% filter(Year >= 2015),                 vc = ~State, bp = FALSE),
  "Full50_98_20"       = list(d = p_dyn,                                          vc = ~State, bp = FALSE),
  "BP35_HoldoutA_98_20"= list(d = bp_dyn %>% filter(holdout_pair),                vc = ~State + PairID, bp = TRUE),
  "BP107_Full_98_20"   = list(d = bp_dyn,                                         vc = ~State + PairID, bp = TRUE)
)

for (snm in names(s_3b)) {
  info <- s_3b[[snm]]
  dc <- info$d
  if (!info$bp) {
    # 1. Exact Hunter 14 spec WITH PartisanGroup^Year FE (controls for partisan time trends!)
    m1 <- tryCatch(feols(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PartisanGroup^Year,
                         data = dc, vcov = info$vc), error = function(e) NULL)
    m_list[[length(m_list)+1]] <- extract_terms(m1, snm, "PartyYrFE_RefBlue")

    # 2. Separate slopes by PartisanGroup (i(PartisanGroup, Incent_lag1) — cleaner reading of Blue, Purple, Red slopes!)
    m2 <- tryCatch(feols(MandateCount ~ i(PartisanGroup, Incent_lag1) + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PartisanGroup^Year,
                         data = dc, vcov = info$vc), error = function(e) NULL)
    m_list[[length(m_list)+1]] <- extract_terms(m2, snm, "PartyYrFE_GroupSlopes")

    # 3. Region^Year + PartisanGroup^Year FE
    m3 <- tryCatch(feols(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PartisanGroup^Year + CensusRegion^Year,
                         data = dc, vcov = info$vc), error = function(e) NULL)
    m_list[[length(m_list)+1]] <- extract_terms(m3, snm, "PartyYr_RegYrFE")

    # 4. State linear trends + PartisanGroup^Year FE
    m4 <- tryCatch(feols(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State[Year_num] + PartisanGroup^Year,
                         data = dc, vcov = info$vc), error = function(e) NULL)
    m_list[[length(m_list)+1]] <- extract_terms(m4, snm, "StateTrends_PartyYrFE")

    if (snm == "Full50_98_20") {
      # Lead-1 & Lead-2 Placebos
      ml1 <- feols(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Incent_lead1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PartisanGroup^Year,
                   data = dc, vcov = ~State)
      ml2 <- feols(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Incent_lead2 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PartisanGroup^Year,
                   data = dc, vcov = ~State)
      # Decompose which of the 3 incentives drives it (NetMeter vs SolarTax vs PBF)
      mdec <- feols(MandateCount ~ nm_lag1 * i(PartisanGroup, ref = "Blue") + stx_lag1 * i(PartisanGroup, ref = "Blue") + pbf_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PartisanGroup^Year,
                    data = dc, vcov = ~State)
      # Full-50 tertile cutoffs robustness
      mf50q <- feols(MandateCount ~ Incent_lag1 * i(PartisanGroup_Full50Q, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PartisanGroup_Full50Q^Year,
                     data = dc, vcov = ~State)
      # Continuous interaction: Incent_lag1 * TW_MRP_Ideol (with Year x TW_MRP_Ideol!)
      mcont <- feols(MandateCount ~ Incent_lag1 + Incent_lag1:TW_MRP_Ideol + i(Year, TW_MRP_Ideol) + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + Year,
                     data = dc, vcov = ~State)
      # Exclude states with ALWAYS ZERO MandateCount (pure intensive-margin / active-mandate states check!)
      active_st <- floor_audit$State[floor_audit$max_Mand_2020 > 0]
      mact <- feols(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PartisanGroup^Year,
                    data = dc %>% filter(State %in% active_st), vcov = ~State)
      # PPML (count outcome!)
      mppml <- tryCatch(fepois(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PartisanGroup^Year,
                               data = dc, vcov = ~State), error = function(e) NULL)

      m_list[[length(m_list)+1]] <- extract_terms(ml1,   snm, "Placebo_Lead1_PartyYrFE")
      m_list[[length(m_list)+1]] <- extract_terms(ml2,   snm, "Placebo_Lead2_PartyYrFE")
      m_list[[length(m_list)+1]] <- extract_terms(mdec,  snm, "Decomp_NM_STX_PBF_PartyYrFE")
      m_list[[length(m_list)+1]] <- extract_terms(mf50q, snm, "Full50Tertiles_PartyYrFE")
      m_list[[length(m_list)+1]] <- extract_terms(mcont, snm, "Continuous_TW_Ideol_YrXIdeol")
      m_list[[length(m_list)+1]] <- extract_terms(mact,  snm, "ActiveMandateStatesOnly_PartyYrFE")
      m_list[[length(m_list)+1]] <- extract_terms(mppml, snm, "PPML_Count_PartyYrFE")
    }
  } else {
    mbp1 <- tryCatch(feols(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PairID^Year + PartisanGroup^Year,
                           data = dc, vcov = info$vc), error = function(e) NULL)
    mbp2 <- tryCatch(feols(MandateCount ~ i(PartisanGroup, Incent_lag1) + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PairID^Year + PartisanGroup^Year,
                           data = dc, vcov = info$vc), error = function(e) NULL)
    m_list[[length(m_list)+1]] <- extract_terms(mbp1, snm, "BP_PairYr_PartyYrFE")
    m_list[[length(m_list)+1]] <- extract_terms(mbp2, snm, "BP_GroupSlopes")
  }
}

wall_tbl <- bind_rows(m_list)
write_csv(wall_tbl, file.path(out_dir, "kill_x4_3b_incentive_wall_models.csv"))
print(wall_tbl %>% filter(grepl("Red|Incent_lag1$|TW_MRP", term)) %>%
        select(sample, spec, n, term, est, se, t_stat, p_val), n = 70, width = 155)

# ==============================================================================
# PART 3C: 50/50 LOSO, 4/4 LORO, B=500 RI, AND SENSEMAKR (Full 50, 1998-2020)
# ==============================================================================
cat("\n=== PART 3C: 50/50 LOSO, 4/4 LORO, B=500 RI, SENSEMAKR ===\n")
states50 <- sort(unique(p_dyn$State))
regions4 <- sort(unique(p_dyn$CensusRegion))

loso50 <- map_dfr(states50, function(st) {
  m1 <- feols(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PartisanGroup^Year,
              data = p_dyn %>% filter(State != st), vcov = ~State)
  m2 <- feols(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State[Year_num] + PartisanGroup^Year,
              data = p_dyn %>% filter(State != st), vcov = ~State)
  m3 <- feols(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PairID^Year + PartisanGroup^Year,
              data = bp_dyn %>% filter(State != st), vcov = ~State + PairID)
  bind_rows(
    tibble(test = "LOSO50", spec = "Full50_PartyYrFE_IncentXRed", dropped = st,
           est = coeftable(m1)["Incent_lag1:PartisanGroup::Red", 1],
           t_stat = coeftable(m1)["Incent_lag1:PartisanGroup::Red", 3],
           p_val = coeftable(m1)["Incent_lag1:PartisanGroup::Red", 4]),
    tibble(test = "LOSO50", spec = "Full50_StateTrends_IncentXRed", dropped = st,
           est = coeftable(m2)["Incent_lag1:PartisanGroup::Red", 1],
           t_stat = coeftable(m2)["Incent_lag1:PartisanGroup::Red", 3],
           p_val = coeftable(m2)["Incent_lag1:PartisanGroup::Red", 4]),
    tibble(test = "LOSO50", spec = "BP107_IncentXRed", dropped = st,
           est = coeftable(m3)["Incent_lag1:PartisanGroup::Red", 1],
           t_stat = coeftable(m3)["Incent_lag1:PartisanGroup::Red", 3],
           p_val = coeftable(m3)["Incent_lag1:PartisanGroup::Red", 4])
  )
})

loro4 <- map_dfr(regions4, function(rg) {
  m1 <- feols(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PartisanGroup^Year,
              data = p_dyn %>% filter(CensusRegion != rg), vcov = ~State)
  m2 <- feols(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State[Year_num] + PartisanGroup^Year,
              data = p_dyn %>% filter(CensusRegion != rg), vcov = ~State)
  m3 <- feols(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PairID^Year + PartisanGroup^Year,
              data = bp_dyn %>% filter(CensusRegion != rg), vcov = ~State + PairID)
  bind_rows(
    tibble(test = "LORO4", spec = "Full50_PartyYrFE_IncentXRed", dropped = rg,
           est = coeftable(m1)["Incent_lag1:PartisanGroup::Red", 1],
           t_stat = coeftable(m1)["Incent_lag1:PartisanGroup::Red", 3],
           p_val = coeftable(m1)["Incent_lag1:PartisanGroup::Red", 4]),
    tibble(test = "LORO4", spec = "Full50_StateTrends_IncentXRed", dropped = rg,
           est = coeftable(m2)["Incent_lag1:PartisanGroup::Red", 1],
           t_stat = coeftable(m2)["Incent_lag1:PartisanGroup::Red", 3],
           p_val = coeftable(m2)["Incent_lag1:PartisanGroup::Red", 4]),
    tibble(test = "LORO4", spec = "BP107_IncentXRed", dropped = rg,
           est = coeftable(m3)["Incent_lag1:PartisanGroup::Red", 1],
           t_stat = coeftable(m3)["Incent_lag1:PartisanGroup::Red", 3],
           p_val = coeftable(m3)["Incent_lag1:PartisanGroup::Red", 4])
  )
})

# B=500 RI: Permute IncentiveCount_lag1 trajectories across states (keeping PartisanGroup & MandateCount fixed!)
B <- 500
m1_obs <- feols(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PartisanGroup^Year, data = p_dyn, vcov = ~State)
m2_obs <- feols(MandateCount ~ Incent_lag1 * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State[Year_num] + PartisanGroup^Year, data = p_dyn, vcov = ~State)
obs1 <- coeftable(m1_obs)["Incent_lag1:PartisanGroup::Red", 1]; se1 <- coeftable(m1_obs)["Incent_lag1:PartisanGroup::Red", 2]
obs2 <- coeftable(m2_obs)["Incent_lag1:PartisanGroup::Red", 1]; se2 <- coeftable(m2_obs)["Incent_lag1:PartisanGroup::Red", 2]

inc_traj <- p_dyn %>% select(State, Year, Incent_lag1)
ri1 <- numeric(B); ri2 <- numeric(B)
for (b in seq_len(B)) {
  perm_st <- sample(states50)
  p_inc <- inc_traj %>% mutate(State = perm_st[match(State, states50)]) %>% rename(inc_p = Incent_lag1)
  db <- p_dyn %>% left_join(p_inc, by = c("State", "Year"))
  ri1[b] <- coef(feols(MandateCount ~ inc_p * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State + PartisanGroup^Year, data = db, notes = FALSE))["inc_p:PartisanGroup::Red"]
  ri2[b] <- coef(feols(MandateCount ~ inc_p * i(PartisanGroup, ref = "Blue") + Ideology_lag1 + UnifiedDem_lag1 + UnifiedRep_lag1 | State[Year_num] + PartisanGroup^Year, data = db, notes = FALSE))["inc_p:PartisanGroup::Red"]
}

ri_3c <- tibble(
  spec = c("Full50_PartyYrFE_IncentXRed", "Full50_StateTrends_IncentXRed"),
  obs_est = c(obs1, obs2),
  obs_se  = c(se1, se2),
  obs_t   = c(obs1/se1, obs2/se2),
  ri_p_2sided = c((1 + sum(abs(ri1) >= abs(obs1))) / (B + 1), (1 + sum(abs(ri2) >= abs(obs2))) / (B + 1)),
  partial_r2 = c(sensemakr::partial_r2(obs1/se1, 49), sensemakr::partial_r2(obs2/se2, 49)),
  RV_q1   = c(sensemakr::robustness_value(obs1/se1, 49, q=1), sensemakr::robustness_value(obs2/se2, 49, q=1)),
  RV_qa05 = c(sensemakr::robustness_value(obs1/se1, 49, q=1, alpha=0.05), sensemakr::robustness_value(obs2/se2, 49, q=1, alpha=0.05))
)

stress_3c <- bind_rows(loso50, loro4) %>%
  group_by(test, spec) %>%
  summarise(min_est = min(est), max_est = max(est), min_t = min(t_stat), max_t = max(t_stat),
            max_p = max(p_val), worst_drop = dropped[which.max(p_val)],
            n_p05 = sum(p_val < 0.05), n_tot = n(), .groups = "drop") %>%
  left_join(ri_3c, by = "spec")

write_csv(stress_3c, file.path(out_dir, "kill_x4_3c_stress_loso_loro_ri_sense.csv"))
print(stress_3c, width = 160)
cat("\nLORO detail:\n")
print(loro4, width = 140)
