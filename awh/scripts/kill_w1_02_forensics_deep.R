#!/usr/bin/env Rscript
# ==============================================================================
# HOSTILE REVIEWER 2 — KILL-TEST BRANCH W1: DEEP FORENSICS SUPPLEMENT
# 1. Border-Shopping Smoking Gun: Pair-Sum vs Pair-Diff + Neighbor Hike LP-DiD
# 2. Mandate Pre-Trend & Horse-Race Audit (climate_irt/CompleteSt on MotorGas;
#    EERS/Decoupling on ElecRes)
# 3. ElecRes Price F2 Mean-Reversion Forensic + Sensemakr FWL Benchmarks
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999, width = 160)
setFixest_notes(FALSE)

panel_path   <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds"
borders_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/state_borders.csv"
out_dir      <- "awh/outputs"

raw <- readRDS(panel_path)
borders_all <- read.csv(borders_path, stringsAsFactors = FALSE)

p_all <- raw %>%
  arrange(State, Year) %>%
  mutate(
    log_MotorGas_pc     = log(MotorGas_pc_MMBtu),
    log_Elec_Res_pc     = log(Elec_Res_pc_MMBtu),
    log_Gas_Ind_pc      = log(Gas_Ind_pc_MMBtu),
    log_Price_Elec_Res  = log(Price_Elec_Res),
    log_Price_Gas_Ind   = if_else(!is.na(Price_Gas_Ind) & Price_Gas_Ind > 0, log(Price_Gas_Ind), NA_real_),
    log_RealGDP_pc      = log(RealGDPPerCapita_2012USD)
  ) %>%
  group_by(State) %>%
  mutate(
    d_GasTax             = GasTax - lag(GasTax, 1),
    cum_stat_hike        = cumsum(if_else(!is.na(d_GasTax) & d_GasTax > 0.01, d_GasTax, 0)),
    hike03_bin           = as.integer(!is.na(d_GasTax) & d_GasTax >= 0.03),
    GasTax_lag1          = lag(GasTax, 1),
    cum_stat_hike_lag1   = lag(cum_stat_hike, 1),
    ca_car_lag1          = lag(environment_ca_car_emissions_standards_21, 1),
    complete_st_lag1     = lag(w_complete_streets_21, 1),
    complete_st_F1       = lead(w_complete_streets_21, 1),
    complete_st_F2       = lead(w_complete_streets_21, 2),
    climate_irt_L1       = lag(climate_irt, 1),
    climate_irt_F1       = lead(climate_irt, 1),
    climate_irt_F2       = lead(climate_irt, 2),
    EERS_target_L1       = lag(EERS_target, 1),
    EERS_target_F1       = lead(EERS_target, 1),
    EERS_target_F2       = lead(EERS_target, 2),
    elec_decoup_L1       = lag(w4_electric_decoupling_21, 1),
    elec_decoup_F1       = lead(w4_electric_decoupling_21, 1),
    elec_decoup_F2       = lead(w4_electric_decoupling_21, 2),
    w_ee_21_L1           = lag(w_ee_21, 1),
    RPS_binding_L1       = lag(RPS_binding, 1),
    log_Price_Elec_Res_L1 = lag(log_Price_Elec_Res, 1),
    log_Price_Elec_Res_L2 = lag(log_Price_Elec_Res, 2),
    log_Price_Elec_Res_F1 = lead(log_Price_Elec_Res, 1),
    log_Price_Elec_Res_F2 = lead(log_Price_Elec_Res, 2),
    log_Price_Elec_Res_F3 = lead(log_Price_Elec_Res, 3),
    log_Price_Gas_Ind_L1  = lag(log_Price_Gas_Ind, 1)
  ) %>%
  ungroup()

adj_all <- bind_rows(
  borders_all %>% transmute(State = State1, Partner = State2, PairID),
  borders_all %>% transmute(State = State2, Partner = State1, PairID)
)
deg_all <- adj_all %>% count(State, name = "n_nbrs")

build_pair_stack <- function(b_sub, p_sub) {
  adj_s <- bind_rows(
    b_sub %>% transmute(PairID, State = State1, Partner = State2),
    b_sub %>% transmute(PairID, State = State2, Partner = State1)
  )
  deg_s <- adj_s %>% count(State, name = "n_nbrs")
  adj_s %>%
    left_join(deg_s, by = "State") %>%
    mutate(w_invdeg = 1 / n_nbrs) %>%
    inner_join(p_sub, by = "State", relationship = "many-to-many")
}

d19 <- filter(p_all, Year <= 2019)
ps19 <- build_pair_stack(borders_all, d19)

# ==============================================================================
# 1. BORDER-SHOPPING SMOKING GUN: PAIR-SUM VS PAIR-DIFF & NEIGHBOR HIKE LP-DiD
# ==============================================================================
cat("\n==============================================================================\n")
cat("FORENSIC 1: PAIR-SUM VS PAIR-DIFF + NEIGHBOR DISCRETE HIKE LP-DiD (1998-2019)\n")
cat("==============================================================================\n")

# 1A. Pair-level Sum vs Difference (107 pairs, 1998-2019)
pair_df <- borders_all %>%
  inner_join(d19 %>% select(State1 = State, Year, Reg1 = CensusRegion,
                            MG1 = MotorGas_Trans_BBtu, MGpc1 = MotorGas_pc_MMBtu, Pop1 = Pop_Thousands,
                            GT1 = GasTax_lag1, SH1 = cum_stat_hike_lag1, GDP1 = log_RealGDP_pc,
                            CDD1 = CDD_z, HDD1 = HDD_z),
             by = "State1", relationship = "many-to-many") %>%
  inner_join(d19 %>% select(State2 = State, Year, Reg2 = CensusRegion,
                            MG2 = MotorGas_Trans_BBtu, MGpc2 = MotorGas_pc_MMBtu, Pop2 = Pop_Thousands,
                            GT2 = GasTax_lag1, SH2 = cum_stat_hike_lag1, GDP2 = log_RealGDP_pc,
                            CDD2 = CDD_z, HDD2 = HDD_z),
             by = c("State2", "Year")) %>%
  mutate(
    # Pair-level difference (State1 - State2): captures true demand + 2x border shopping!
    diff_log_MGpc = log(MGpc1) - log(MGpc2),
    diff_GT       = GT1 - GT2,
    diff_SH       = SH1 - SH2,
    diff_GDP      = GDP1 - GDP2,
    diff_CDD      = CDD1 - CDD2,
    diff_HDD      = HDD1 - HDD2,
    # Pair-level aggregate (summed fuel / summed pop): border shopping between 1 & 2 CANCELS OUT!
    sum_log_MGpc  = log((MG1 + MG2) / (Pop1 + Pop2)),
    avg_GT_popw   = (GT1 * Pop1 + GT2 * Pop2) / (Pop1 + Pop2),
    avg_SH_popw   = (SH1 * Pop1 + SH2 * Pop2) / (Pop1 + Pop2),
    avg_GDP_popw  = (GDP1 * Pop1 + GDP2 * Pop2) / (Pop1 + Pop2),
    avg_CDD       = (CDD1 + CDD2) / 2,
    avg_HDD       = (HDD1 + HDD2) / 2,
    # Unweighted mean of log_MGpc and GasTax across pair
    mean_log_MGpc = (log(MGpc1) + log(MGpc2)) / 2,
    mean_GT       = (GT1 + GT2) / 2,
    mean_SH       = (SH1 + SH2) / 2
  )

m_pdiff_gt <- feols(diff_log_MGpc ~ diff_GT + diff_GDP + diff_CDD + diff_HDD | PairID + Year, data = pair_df, vcov = ~State1 + State2)
m_psum_gt  <- feols(sum_log_MGpc  ~ avg_GT_popw + avg_GDP_popw + avg_CDD + avg_HDD | PairID + Reg1^Year, data = pair_df, vcov = ~State1 + State2)
m_pmean_gt <- feols(mean_log_MGpc ~ mean_GT + avg_GDP_popw + avg_CDD + avg_HDD | PairID + Reg1^Year, data = pair_df, vcov = ~State1 + State2)
m_pdiff_sh <- feols(diff_log_MGpc ~ diff_SH + diff_GDP + diff_CDD + diff_HDD | PairID + Year, data = pair_df, vcov = ~State1 + State2)
m_psum_sh  <- feols(sum_log_MGpc  ~ avg_SH_popw + avg_GDP_popw + avg_CDD + avg_HDD | PairID + Reg1^Year, data = pair_df, vcov = ~State1 + State2)
m_pmean_sh <- feols(mean_log_MGpc ~ mean_SH + avg_GDP_popw + avg_CDD + avg_HDD | PairID + Reg1^Year, data = pair_df, vcov = ~State1 + State2)

cat("--- Pair-Diff (True + 2*Shopping) vs Pair-Sum (Shopping Cancels Out!) ---\n")
p_comp <- bind_rows(
  tibble(model = "PairDiff_GasTax",  est = coef(m_pdiff_gt)[1], se = se(m_pdiff_gt)[1], t = coeftable(m_pdiff_gt)[1,3], p = pvalue(m_pdiff_gt)[1]),
  tibble(model = "PairSumPopW_GasTax", est = coef(m_psum_gt)[1], se = se(m_psum_gt)[1], t = coeftable(m_psum_gt)[1,3], p = pvalue(m_psum_gt)[1]),
  tibble(model = "PairMeanEq_GasTax",  est = coef(m_pmean_gt)[1], se = se(m_pmean_gt)[1], t = coeftable(m_pmean_gt)[1,3], p = pvalue(m_pmean_gt)[1]),
  tibble(model = "PairDiff_StatHike",  est = coef(m_pdiff_sh)[1], se = se(m_pdiff_sh)[1], t = coeftable(m_pdiff_sh)[1,3], p = pvalue(m_pdiff_sh)[1]),
  tibble(model = "PairSumPopW_StatHike", est = coef(m_psum_sh)[1], se = se(m_psum_sh)[1], t = coeftable(m_psum_sh)[1,3], p = pvalue(m_psum_sh)[1]),
  tibble(model = "PairMeanEq_StatHike",  est = coef(m_pmean_sh)[1], se = se(m_pmean_sh)[1], t = coeftable(m_pmean_sh)[1,3], p = pvalue(m_pmean_sh)[1])
)
print(as.data.frame(p_comp %>% mutate(across(c(est, se, t), ~round(.x, 4)), p = signif(p, 3))), row.names = FALSE)

# 1B. Check TWFE_StTrend WITHOUT neighbor control vs WITH neighbor control (why did StTrend flip?)
nbr_d19 <- adj_all %>%
  inner_join(d19 %>% select(Partner = State, Year, p_gt = GasTax_lag1, p_sh = cum_stat_hike_lag1, p_h03 = hike03_bin, p_dgt = d_GasTax),
             by = "Partner", relationship = "many-to-many") %>%
  group_by(State, Year) %>%
  summarise(
    n_gastax_lag1    = mean(p_gt, na.rm = TRUE),
    n_stat_hike_lag1 = mean(p_sh, na.rm = TRUE),
    n_hike03_share   = mean(p_h03, na.rm = TRUE),
    n_any_hike03     = as.integer(any(p_h03 == 1L, na.rm = TRUE)),
    n_d_gastax_pos03 = mean(if_else(!is.na(p_dgt) & p_dgt >= 0.03, p_dgt, 0)),
    .groups = "drop"
  )
d19_c48 <- d19 %>% filter(State %in% unique(adj_all$State)) %>% left_join(nbr_d19, by = c("State", "Year"))

cat("\n--- GasTax_lag1 & cum_stat_hike_lag1 under State[Year] WITHOUT vs WITH Neighbor Control (98-19) ---\n")
m_tr_gt_no  <- feols(log_MotorGas_pc ~ GasTax_lag1 + log_RealGDP_pc + CDD_z + HDD_z | State[Year] + Year, data = d19_c48, vcov = ~State)
m_tr_gt_ry  <- feols(log_MotorGas_pc ~ GasTax_lag1 + log_RealGDP_pc + CDD_z + HDD_z | State[Year] + CensusRegion^Year, data = d19_c48, vcov = ~State)
m_tr_sh_no  <- feols(log_MotorGas_pc ~ cum_stat_hike_lag1 + log_RealGDP_pc + CDD_z + HDD_z | State[Year] + Year, data = d19_c48, vcov = ~State)
m_tr_sh_ry  <- feols(log_MotorGas_pc ~ cum_stat_hike_lag1 + log_RealGDP_pc + CDD_z + HDD_z | State[Year] + CensusRegion^Year, data = d19_c48, vcov = ~State)
m_dlr_tr_gt <- feols(log_MotorGas_pc ~ GasTax_lag1 + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year + State[Year], data = ps19, weights = ~w_invdeg, vcov = ~State + PairID)
m_dlr_tr_sh <- feols(log_MotorGas_pc ~ cum_stat_hike_lag1 + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year + State[Year], data = ps19, weights = ~w_invdeg, vcov = ~State + PairID)
print(etable(m_tr_gt_no, m_tr_gt_ry, m_tr_sh_no, m_tr_sh_ry, m_dlr_tr_gt, m_dlr_tr_sh, keep = "GasTax|stat_hike"))

# 1C. Event-Study LP-DiD on NEIGHBOR Discrete Statutory Hike (when OWN state does NOT hike!)
cat("\n--- Neighbor Discrete Hike (>= $0.03) LP-DiD on OWN log_MotorGas_pc (Controlling for OWN hike03!) ---\n")
nbr_lp_rows <- list()
for (h in c(-3, -2, 0, 1, 2, 3)) {
  dh <- d19_c48 %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(
      dy_h   = (if (h >= 0) lead(log_MotorGas_pc, h) else lag(log_MotorGas_pc, abs(h))) - lag(log_MotorGas_pc, 1),
      dgdp_h = (if (h >= 0) lead(log_RealGDP_pc, h) else lag(log_RealGDP_pc, abs(h))) - lag(log_RealGDP_pc, 1),
      dcdd_h = (if (h >= 0) lead(CDD_z, h) else lag(CDD_z, abs(h))) - lag(CDD_z, 1),
      dhdd_h = (if (h >= 0) lead(HDD_z, h) else lag(HDD_z, abs(h))) - lag(HDD_z, 1)
    ) %>%
    ungroup()
  m_nb <- feols(dy_h ~ hike03_bin + n_hike03_share + dgdp_h + dcdd_h + dhdd_h | CensusRegion^Year, data = dh, vcov = ~State)
  ct <- coeftable(m_nb)
  nbr_lp_rows[[length(nbr_lp_rows) + 1]] <- tibble(
    horizon = h,
    b_own = ct["hike03_bin", 1], t_own = ct["hike03_bin", 3], p_own = ct["hike03_bin", 4],
    b_nbr_share = ct["n_hike03_share", 1], se_nbr = ct["n_hike03_share", 2],
    t_nbr = ct["n_hike03_share", 3], p_nbr = ct["n_hike03_share", 4], n = nobs(m_nb)
  )
}
nbr_lp_df <- bind_rows(nbr_lp_rows)
print(as.data.frame(nbr_lp_df %>% mutate(across(c(b_own, t_own, b_nbr_share, se_nbr, t_nbr), ~round(.x, 4)), p_own = signif(p_own, 3), p_nbr = signif(p_nbr, 3))), row.names = FALSE)

# ==============================================================================
# 2. MANDATE PRE-TRENDS & HORSE RACES (W1a & W1b, Full 50, 1998-2019)
# ==============================================================================
cat("\n==============================================================================\n")
cat("FORENSIC 2: MANDATE PRE-TRENDS & HORSE RACES (W1a MotorGas & W1b ElecRes)\n")
cat("==============================================================================\n")

# W1a: Check climate_irt_L1 and complete_st_lag1 with State[Year], leads (F1/F2), and Horse Race with GasTax!
m_w1a_irt_tr   <- feols(log_MotorGas_pc ~ climate_irt_L1 + log_RealGDP_pc + CDD_z + HDD_z | State[Year] + Year, data = d19, vcov = ~State)
m_w1a_irt_lead <- feols(log_MotorGas_pc ~ climate_irt_L1 + climate_irt_F2 + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, data = d19, vcov = ~State)
m_w1a_cs_tr    <- feols(log_MotorGas_pc ~ complete_st_lag1 + log_RealGDP_pc + CDD_z + HDD_z | State[Year] + Year, data = d19, vcov = ~State)
m_w1a_cs_lead  <- feols(log_MotorGas_pc ~ complete_st_lag1 + complete_st_F2 + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, data = d19, vcov = ~State)
m_w1a_hr_ry    <- feols(log_MotorGas_pc ~ cum_stat_hike_lag1 + ca_car_lag1 + complete_st_lag1 + climate_irt_L1 + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, data = d19, vcov = ~State)
m_w1a_hr_dlr   <- feols(log_MotorGas_pc ~ cum_stat_hike_lag1 + ca_car_lag1 + complete_st_lag1 + climate_irt_L1 + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year, data = ps19, weights = ~w_invdeg, vcov = ~State + PairID)
m_w1a_hr_tr    <- feols(log_MotorGas_pc ~ cum_stat_hike_lag1 + ca_car_lag1 + complete_st_lag1 + climate_irt_L1 + log_RealGDP_pc + CDD_z + HDD_z | State[Year] + Year, data = d19, vcov = ~State)
m_w1a_hr_dlrtr <- feols(log_MotorGas_pc ~ cum_stat_hike_lag1 + ca_car_lag1 + complete_st_lag1 + climate_irt_L1 + log_RealGDP_pc + CDD_z + HDD_z | PairID^State + PairID^Year + State[Year], data = ps19, weights = ~w_invdeg, vcov = ~State + PairID)

cat("--- W1a Mandates Pre-Trend Check & Simultaneous Horse Race (1998-2019) ---\n")
print(etable(m_w1a_irt_tr, m_w1a_irt_lead, m_w1a_cs_tr, m_w1a_cs_lead, keep = "climate_irt|complete_st"))
print(etable(m_w1a_hr_ry, m_w1a_hr_dlr, m_w1a_hr_tr, m_w1a_hr_dlrtr, keep = "stat_hike|ca_car|complete_st|climate_irt"))

# W1b: Check EERS_target_L1 & elec_decoup_L1 pre-trends (leads F1/F2) and Horse Race with log_Price_Elec_Res_L1!
m_w1b_eers_ld <- feols(log_Elec_Res_pc ~ EERS_target_L1 + EERS_target_F2 + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = d19, vcov = ~State)
m_w1b_dec_ld  <- feols(log_Elec_Res_pc ~ elec_decoup_L1 + elec_decoup_F2 + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = d19, vcov = ~State)
m_w1b_hr_ry   <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_L1 + EERS_target_L1 + elec_decoup_L1 + w_ee_21_L1 + climate_irt_L1 + RPS_binding_L1 + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = d19, vcov = ~State)
m_w1b_hr_tr   <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_L1 + EERS_target_L1 + elec_decoup_L1 + w_ee_21_L1 + climate_irt_L1 + RPS_binding_L1 + CDD_z + HDD_z + log_RealGDP_pc | State[Year] + Year, data = d19, vcov = ~State)
m_w1b_hr_dlr  <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_L1 + EERS_target_L1 + elec_decoup_L1 + w_ee_21_L1 + climate_irt_L1 + RPS_binding_L1 + CDD_z + HDD_z + log_RealGDP_pc | PairID^State + PairID^Year, data = ps19, weights = ~w_invdeg, vcov = ~State + PairID)
m_w1b_hr_dlrt <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_L1 + EERS_target_L1 + elec_decoup_L1 + w_ee_21_L1 + climate_irt_L1 + RPS_binding_L1 + CDD_z + HDD_z + log_RealGDP_pc | PairID^State + PairID^Year + State[Year], data = ps19, weights = ~w_invdeg, vcov = ~State + PairID)

cat("\n--- W1b Mandates Pre-Trend Check & Simultaneous Horse Race (1998-2019) ---\n")
print(etable(m_w1b_eers_ld, m_w1b_dec_ld, keep = "EERS|elec_decoup"))
print(etable(m_w1b_hr_ry, m_w1b_hr_tr, m_w1b_hr_dlr, m_w1b_hr_dlrt, keep = "Price_Elec|EERS|elec_decoup|w_ee|climate_irt|RPS"))

# ==============================================================================
# 3. RES ELEC PRICE F2 FORENSIC + SENSEMAKR BENCHMARKS (AGAINST GDP & WEATHER)
# ==============================================================================
cat("\n==============================================================================\n")
cat("FORENSIC 3: RES ELEC PRICE F1/F2 STANDALONE VS JOINT + SENSEMAKR BENCHMARKS\n")
cat("==============================================================================\n")

# Check standalone F1, F2, F3 vs L1+F1 vs L1+F2 (shows whether F2=+0.091 is just AR(1) mean-reversion collinearity!)
m_f1_alone <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_F1 + CDD_z + HDD_z + log_RealGDP_pc | State[Year] + Year, data = d19, vcov = ~State)
m_f2_alone <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_F2 + CDD_z + HDD_z + log_RealGDP_pc | State[Year] + Year, data = d19, vcov = ~State)
m_l1_f1    <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_L1 + log_Price_Elec_Res_F1 + CDD_z + HDD_z + log_RealGDP_pc | State[Year] + Year, data = d19, vcov = ~State)
m_l1_f2    <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_L1 + log_Price_Elec_Res_F2 + CDD_z + HDD_z + log_RealGDP_pc | State[Year] + Year, data = d19, vcov = ~State)
print(etable(m_f1_alone, m_f2_alone, m_l1_f1, m_l1_f2, keep = "Price_Elec"))

# Also check First-Difference distributed lead-lag for ElecRes! (Eliminates AR(1) level collinearity!)
d19_fd <- d19 %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    d_y = log_Elec_Res_pc - lag(log_Elec_Res_pc, 1),
    d_p = log_Price_Elec_Res - lag(log_Price_Elec_Res, 1),
    d_p_L2 = lag(d_p, 2), d_p_L1 = lag(d_p, 1), d_p_F1 = lead(d_p, 1), d_p_F2 = lead(d_p, 2),
    d_gdp = log_RealGDP_pc - lag(log_RealGDP_pc, 1),
    d_cdd = CDD_z - lag(CDD_z, 1), d_hdd = HDD_z - lag(HDD_z, 1)
  ) %>% ungroup()
m_fd_ll <- feols(d_y ~ d_p_L2 + d_p_L1 + d_p + d_p_F1 + d_p_F2 + d_gdp + d_cdd + d_hdd | CensusRegion^Year, data = d19_fd, vcov = ~State)
cat("\n--- First-Difference Distributed Lead-Lag for Residential Electricity (Kills AR(1) Level Collinearity!) ---\n")
print(round(coeftable(m_fd_ll)[1:5, ], 4))

# FWL sensemakr benchmarked against log_RealGDP_pc (to report formal 1x/2x/3x GDP benchmarks!)
fwl_sense <- function(df_in, y, x, fe_str, label) {
  d0 <- df_in %>% drop_na(all_of(c(y, x, "log_RealGDP_pc", "CDD_z", "HDD_z")))
  # Demean each var by FE
  ry   <- resid(feols(as.formula(sprintf("%s ~ 1 | %s", y, fe_str)), data = d0))
  rx   <- resid(feols(as.formula(sprintf("%s ~ 1 | %s", x, fe_str)), data = d0))
  rgdp <- resid(feols(as.formula(sprintf("log_RealGDP_pc ~ 1 | %s", fe_str)), data = d0))
  rcdd <- resid(feols(as.formula(sprintf("CDD_z ~ 1 | %s", fe_str)), data = d0))
  rhdd <- resid(feols(as.formula(sprintf("HDD_z ~ 1 | %s", fe_str)), data = d0))
  fit_lm <- lm(ry ~ rx + rgdp + rcdd + rhdd)
  sm <- sensemakr(model = fit_lm, treatment = "rx", benchmark_covariates = c("rgdp", "rcdd", "rhdd"), kd = 1:3)
  cat(sprintf("\nSensemakr FWL Benchmark [%s]:\n", label))
  print(sm$bounds[, c("bound_label", "r2dz.x", "r2yz.dx", "adjusted_estimate", "adjusted_t")])
  as_tibble(sm$bounds) %>% mutate(spec = label)
}

sm_b1 <- fwl_sense(d19, "log_MotorGas_pc", "cum_stat_hike_lag1",    "State + CensusRegion^Year", "W1a_StatHike_RegYr_98_19")
sm_b2 <- fwl_sense(d19, "log_Elec_Res_pc", "log_Price_Elec_Res_L1", "State + CensusRegion^Year", "W1b_ElecRes_RegYr_98_19")
sm_b3 <- fwl_sense(d19, "log_Elec_Res_pc", "log_Price_Elec_Res_L1", "State[Year] + Year",        "W1b_ElecRes_StTrend_98_19")

# Save forensic tables
write_csv(p_comp, file.path(out_dir, "kill_w1_forensic_pairsum_vs_pairdiff.csv"))
write_csv(nbr_lp_df, file.path(out_dir, "kill_w1_forensic_neighbor_hike_lpdid.csv"))
write_csv(bind_rows(sm_b1, sm_b2, sm_b3), file.path(out_dir, "kill_w1_forensic_sensemakr_benchmarks.csv"))
cat("\n=== FORENSIC SUPPLEMENT COMPLETE ===\n")
