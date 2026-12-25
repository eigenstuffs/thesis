#!/usr/bin/env Rscript
# ==============================================================================
# HOSTILE REVIEWER 2 — SURGICAL FORENSICS FOR BRANCH W2
# Deep-dive into every crack found in kill_w2_regressive_rates.R:
#   1. Formal Discovery-vs-Holdout-A pooling tests across W2a, W2b, W2c
#   2. W2a: Pre-trend anatomy (Res vs Ind price dynamic paths & kink test),
#           EERS_bin_lag1 vs EERS_target_lag1 on CO2 & 3-way decomp,
#           Holdout A state-by-state EERS profiles
#   3. W2b: Individual state-by-state audit of all 16 PBF switchers,
#           Drop-HI / Contiguous-48 check (did HI alone kill Holdout A TWFE?),
#           107-pair SunAb dynamic path & pre-trends, PBF x Deregulation overlap
#   4. W2c: Positivity/support of Holdout A switchers, quartile marginal effects,
#           UnifiedDem symmetry test, contemporaneous vs lags/leads,
#           extra controls (Coal, Gas/Coal ratio, Union_Mfg), state-level contrasts,
#           and fixing loso_pass_05 / loro_pass_05 sign-check in W2c CSV
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 160)
setFixest_notes(FALSE)

data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
out_dir   <- "awh/outputs"

raw <- readRDS(file.path(data_root, "master_panel_v2.rds"))
borders_all <- read.csv(file.path(data_root, "state_borders.csv"), stringsAsFactors = FALSE)
state_reg <- raw %>% distinct(State, CensusRegion, holdout_state)
ha_states <- sort(unique(raw$State[raw$holdout_state]))

base_1998 <- raw %>%
  filter(Year == 1998) %>%
  select(State, Base_Mfg_Share = GDP_Manufacturing_Share,
         Base_EmpMfg_Share = Emp_Manufacturing_Share,
         Base_CompMfg_Share = Comp_Manufacturing_Share)

panel <- raw %>%
  left_join(base_1998, by = "State") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    log_Price_Elec_Res = log(Price_Elec_Res),
    log_Price_Elec_Ind = log(Price_Elec_Ind),
    log_RGDPpc         = log(RealGDPPerCapita_2012USD),
    log_Elec_CO2_pc    = log(Elec_CO2_pc),
    RetailSales_MWh    = ElecRetailCons_BBtu * (1000 / 3.4121416),
    comp1_log_CO2_per_MWh = log(Elec_CO2_mt / Gen_Total_MWh),
    comp2_log_GenToSales  = log(Gen_Total_MWh / RetailSales_MWh),
    comp3_log_Sales_pc    = log(RetailSales_MWh / (Pop_Thousands * 1e3)),
    EERS_bin         = if_else(is.na(EERS_target), NA_integer_, as.integer(EERS_target > 0)),
    EERS_bin_lag1    = lag(EERS_bin, 1),
    EERS_bin_lead1   = lead(EERS_bin, 1),
    EERS_bin_lead2   = lead(EERS_bin, 2),
    EERS_target_lag1 = lag(EERS_target, 1),
    pbf              = environment_publicbenefit_funds_21,
    pbf_lag1         = lag(environment_publicbenefit_funds_21, 1),
    UnifiedRep_lag2  = lag(UnifiedRep, 2),
    UnifiedRep_lead1 = lead(UnifiedRep, 1),
    UnifiedRep_lead2 = lead(UnifiedRep, 2),
    UnifiedDem_lag1  = lag(UnifiedDem, 1),
    Base_Mfg_c       = Base_Mfg_Share - mean(raw$GDP_Manufacturing_Share[raw$Year == 1998], na.rm = TRUE)
  ) %>%
  ungroup() %>%
  mutate(
    Base_Mfg_c = Base_Mfg_Share - mean(Base_Mfg_Share, na.rm = TRUE),
    ha_num = as.integer(holdout_state)
  )

build_pair_stack <- function(df, borders_sub) {
  adj <- bind_rows(
    borders_sub %>% transmute(PairID, State = State1, Partner = State2),
    borders_sub %>% transmute(PairID, State = State2, Partner = State1)
  )
  deg <- adj %>% count(State, name = "n_nbrs")
  adj %>%
    left_join(deg, by = "State") %>%
    mutate(w_invdeg = 1 / n_nbrs,
           pair_ha = as.integer((State %in% ha_states) | (Partner %in% ha_states))) %>%
    inner_join(df, by = "State", relationship = "many-to-many")
}
ps107 <- build_pair_stack(panel, borders_all)

# ==============================================================================
# 1. FORMAL DISCOVERY vs HOLDOUT A POOLING TESTS
# ==============================================================================
cat("================================================================================\n")
cat("1. FORMAL DISCOVERY vs HOLDOUT A POOLING TESTS (Full 1998-2020 & 1998-2016)\n")
cat("================================================================================\n")

pool_tests <- bind_rows(
  # W2a ResInd Ratio (107 pairs)
  {
    m <- feols(log_Elec_ResInd_Ratio ~ EERS_bin_lag1 * pair_ha + UtilityDereg + log_RGDPpc + CDD_z + HDD_z | PairID^State + PairID^Year,
               data = ps107, weights = ~w_invdeg, cluster = ~State + PairID)
    ct <- coeftable(m)
    tibble(claim = "W2a_ResInd_107pairs_98_20", b_disc = ct["EERS_bin_lag1",1], p_disc = ct["EERS_bin_lag1",4],
           diff_HA = ct["EERS_bin_lag1:pair_ha",1], se_diff = ct["EERS_bin_lag1:pair_ha",2], p_diff = ct["EERS_bin_lag1:pair_ha",4])
  },
  # W2a Ind Price (107 pairs)
  {
    m <- feols(log_Price_Elec_Ind ~ EERS_bin_lag1 * pair_ha + UtilityDereg + log_RGDPpc + CDD_z + HDD_z | PairID^State + PairID^Year,
               data = ps107, weights = ~w_invdeg, cluster = ~State + PairID)
    ct <- coeftable(m)
    tibble(claim = "W2a_IndPrice_107pairs_98_20", b_disc = ct["EERS_bin_lag1",1], p_disc = ct["EERS_bin_lag1",4],
           diff_HA = ct["EERS_bin_lag1:pair_ha",1], se_diff = ct["EERS_bin_lag1:pair_ha",2], p_diff = ct["EERS_bin_lag1:pair_ha",4])
  },
  # W2a Elec CO2 (107 pairs, EERS_target_lag1)
  {
    m <- feols(log_Elec_CO2_pc ~ EERS_target_lag1 * pair_ha + UtilityDereg + log_RGDPpc + CDD_z + HDD_z | PairID^State + PairID^Year,
               data = ps107, weights = ~w_invdeg, cluster = ~State + PairID)
    ct <- coeftable(m)
    tibble(claim = "W2a_CO2_tgt_107pairs_98_20", b_disc = ct["EERS_target_lag1",1], p_disc = ct["EERS_target_lag1",4],
           diff_HA = ct["EERS_target_lag1:pair_ha",1], se_diff = ct["EERS_target_lag1:pair_ha",2], p_diff = ct["EERS_target_lag1:pair_ha",4])
  },
  # W2a Elec CO2 (107 pairs, EERS_bin_lag1)
  {
    m <- feols(log_Elec_CO2_pc ~ EERS_bin_lag1 * pair_ha + UtilityDereg + log_RGDPpc + CDD_z + HDD_z | PairID^State + PairID^Year,
               data = ps107, weights = ~w_invdeg, cluster = ~State + PairID)
    ct <- coeftable(m)
    tibble(claim = "W2a_CO2_bin_107pairs_98_20", b_disc = ct["EERS_bin_lag1",1], p_disc = ct["EERS_bin_lag1",4],
           diff_HA = ct["EERS_bin_lag1:pair_ha",1], se_diff = ct["EERS_bin_lag1:pair_ha",2], p_diff = ct["EERS_bin_lag1:pair_ha",4])
  },
  # W2b PBF (Full 50 TWFE)
  {
    m <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 * ha_num | State + Year, data = panel, cluster = ~State)
    ct <- coeftable(m)
    tibble(claim = "W2b_PBF_Full50_TWFE", b_disc = ct["pbf_lag1",1], p_disc = ct["pbf_lag1",4],
           diff_HA = ct["pbf_lag1:ha_num",1], se_diff = ct["pbf_lag1:ha_num",2], p_diff = ct["pbf_lag1:ha_num",4])
  },
  # W2b PBF (Full 48 Contiguous - Drop AK, HI!)
  {
    m <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 * ha_num | State + Year, data = panel %>% filter(!State %in% c("AK","HI")), cluster = ~State)
    ct <- coeftable(m)
    tibble(claim = "W2b_PBF_Contig48_TWFE", b_disc = ct["pbf_lag1",1], p_disc = ct["pbf_lag1",4],
           diff_HA = ct["pbf_lag1:ha_num",1], se_diff = ct["pbf_lag1:ha_num",2], p_diff = ct["pbf_lag1:ha_num",4])
  },
  # W2b PBF (107 pairs)
  {
    m <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 * pair_ha | PairID^State + PairID^Year, data = ps107, weights = ~w_invdeg, cluster = ~State + PairID)
    ct <- coeftable(m)
    tibble(claim = "W2b_PBF_107pairs", b_disc = ct["pbf_lag1",1], p_disc = ct["pbf_lag1",4],
           diff_HA = ct["pbf_lag1:pair_ha",1], se_diff = ct["pbf_lag1:pair_ha",2], p_diff = ct["pbf_lag1:pair_ha",4])
  },
  # W2c UnifiedRep x Base_Mfg (Full 50 TWFE)
  {
    m <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c * ha_num | State + Year, data = panel, cluster = ~State)
    ct <- coeftable(m)
    tibble(claim = "W2c_RepMfg_Full50_TWFE", b_disc = ct["UnifiedRep_lag1:Base_Mfg_c",1], p_disc = ct["UnifiedRep_lag1:Base_Mfg_c",4],
           diff_HA = ct["UnifiedRep_lag1:Base_Mfg_c:ha_num",1], se_diff = ct["UnifiedRep_lag1:Base_Mfg_c:ha_num",2],
           p_diff = ct["UnifiedRep_lag1:Base_Mfg_c:ha_num",4])
  },
  # W2c UnifiedRep x Base_Mfg (Full 50 MfgYr + RegYr)
  {
    m <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c * ha_num + i(Year, Base_Mfg_c) | State + CensusRegion^Year, data = panel, cluster = ~State)
    ct <- coeftable(m)
    tibble(claim = "W2c_RepMfg_Full50_MfgYrRegYr", b_disc = ct["UnifiedRep_lag1:Base_Mfg_c",1], p_disc = ct["UnifiedRep_lag1:Base_Mfg_c",4],
           diff_HA = ct["UnifiedRep_lag1:Base_Mfg_c:ha_num",1], se_diff = ct["UnifiedRep_lag1:Base_Mfg_c:ha_num",2],
           p_diff = ct["UnifiedRep_lag1:Base_Mfg_c:ha_num",4])
  },
  # W2c UnifiedRep x Base_Mfg -> Ind Price (Full 50 MfgYr + RegYr)
  {
    m <- feols(log_Price_Elec_Ind ~ UnifiedRep_lag1 * Base_Mfg_c * ha_num + i(Year, Base_Mfg_c) | State + CensusRegion^Year, data = panel, cluster = ~State)
    ct <- coeftable(m)
    tibble(claim = "W2c_RepMfg_IndPrice_MfgYrRegYr", b_disc = ct["UnifiedRep_lag1:Base_Mfg_c",1], p_disc = ct["UnifiedRep_lag1:Base_Mfg_c",4],
           diff_HA = ct["UnifiedRep_lag1:Base_Mfg_c:ha_num",1], se_diff = ct["UnifiedRep_lag1:Base_Mfg_c:ha_num",2],
           p_diff = ct["UnifiedRep_lag1:Base_Mfg_c:ha_num",4])
  }
)
print(as.data.frame(pool_tests %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)
write_csv(pool_tests, file.path(out_dir, "kill_w2_forensics_pooling.csv"))

# ==============================================================================
# 2. W2a FORENSICS: Pre-Trend Anatomy (Res vs Ind) & EERS_bin_lag1 CO2 Decomp
# ==============================================================================
cat("\n================================================================================\n")
cat("2. W2a FORENSICS: Res Price Pre-Trends, Trend-Break Test & EERS_bin CO2\n")
cat("================================================================================\n")

w2a_es <- read_csv(file.path(out_dir, "kill_w2a_eers_event_studies.csv"), show_col_types = FALSE)
cat("Dynamic Path for log_Price_Elec_Res (SunAb_Pairs107_w & LPDiD_Pairs107_w):\n")
print(as.data.frame(
  w2a_es %>%
    filter(y == "log_Price_Elec_Res", label %in% c("SunAb_Pairs107_w", "LPDiD_Pairs107_w"), horizon != 999) %>%
    select(label, horizon, est, se, p) %>%
    mutate(across(c(est, se, p), ~round(.x, 4)))
), row.names = FALSE)

# Formal kink / slope-break test in event time (-4..-1 vs -1..+5) on 107 border pairs
eers_cohort <- panel %>%
  group_by(State) %>%
  summarise(eers_first_yr = if (any(EERS_bin == 1, na.rm = TRUE)) min(Year[EERS_bin == 1], na.rm = TRUE) else NA_integer_,
            .groups = "drop") %>%
  mutate(eers_always = !is.na(eers_first_yr) & eers_first_yr <= 2000L)
ps_kink <- ps107 %>%
  left_join(eers_cohort, by = "State") %>%
  filter(Year >= 2000, !eers_always, !Partner %in% c("TX", "VT")) %>%
  mutate(
    ev = if_else(!is.na(eers_first_yr), Year - eers_first_yr, NA_integer_),
    in_win = is.na(ev) | (ev >= -4 & ev <= 5),
    ev_lin = if_else(!is.na(ev) & ev >= -4 & ev <= 5, as.numeric(ev + 1), 0),
    ev_post = if_else(!is.na(ev) & ev >= 0 & ev <= 5, as.numeric(ev + 1), 0),
    is_tr_post = as.integer(!is.na(ev) & ev >= 0 & ev <= 5)
  ) %>%
  filter(in_win)

cat("\nFormal Pre-vs-Post Slope Break (Kink) Test on 107 Border Pairs (ev in -4..+5):\n")
for (y in c("log_Elec_ResInd_Ratio", "log_Price_Elec_Ind", "log_Price_Elec_Res", "log_Elec_CO2_pc")) {
  mk <- feols(as.formula(paste0(y, " ~ ev_lin + ev_post + UtilityDereg + log_RGDPpc + CDD_z + HDD_z | PairID^State + PairID^Year")),
              data = ps_kink, weights = ~w_invdeg, cluster = ~State + PairID)
  ct <- coeftable(mk)
  cat(sprintf("%-22s | pre_slope=%.4f (p=%.4f) | post_kink_delta=%.4f (SE=%.4f, t=%.2f, p=%.4f)\n",
              y, ct["ev_lin",1], ct["ev_lin",4], ct["ev_post",1], ct["ev_post",2], ct["ev_post",3], ct["ev_post",4]))
}

# EERS_bin_lag1 on log_Elec_CO2_pc across splits & 3-way decomp
cat("\nEERS_bin_lag1 -> log_Elec_CO2_pc & 3-Way Decomposition:\n")
w2a_sp <- read_csv(file.path(out_dir, "kill_w2a_eers_splits_controls.csv"), show_col_types = FALSE)
print(as.data.frame(
  w2a_sp %>% filter(x == "EERS_bin_lag1", y == "log_Elec_CO2_pc") %>%
    select(split, spec, est, se, t, p, n) %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)

w2a_dc <- read_csv(file.path(out_dir, "kill_w2a_eers_co2_decomp.csv"), show_col_types = FALSE)
print(as.data.frame(
  w2a_dc %>% filter(x == "EERS_bin_lag1", label %in% c("Disc72_DLR_base", "HoldoutA35_DLR_base", "Full107_DLR_base", "Full107_DLR_FullCtrls", "Full107_DLR_StateTrends")) %>%
    select(label, y, est, se, t, p) %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))
), row.names = FALSE)

# ==============================================================================
# 3. W2b FORENSICS: ALL 16 PBF SWITCHERS INDIVIDUALLY + DROP HI/AK CHECK!
# ==============================================================================
cat("\n================================================================================\n")
cat("3. W2b FORENSICS: ALL 16 PBF SWITCHERS & DROP-HI/AK CHECK\n")
cat("================================================================================\n")

pbf_sw_detail <- panel %>%
  group_by(State, holdout_state, CensusRegion, EverDeregulated) %>%
  filter(min(pbf) == 0 & max(pbf) == 1) %>%
  summarise(
    pbf_yr = min(Year[pbf == 1]),
    dereg_yr = if (any(UtilityDereg == 1)) min(Year[UtilityDereg == 1]) else NA_integer_,
    pre_ResInd  = mean(log_Elec_ResInd_Ratio[Year < pbf_yr]),
    post_ResInd = mean(log_Elec_ResInd_Ratio[Year >= pbf_yr]),
    d_ResInd    = post_ResInd - pre_ResInd,
    d_ResPr     = mean(log_Price_Elec_Res[Year >= pbf_yr]) - mean(log_Price_Elec_Res[Year < pbf_yr]),
    d_IndPr     = mean(log_Price_Elec_Ind[Year >= pbf_yr]) - mean(log_Price_Elec_Ind[Year < pbf_yr]),
    .groups = "drop"
  ) %>%
  arrange(holdout_state, pbf_yr, State)
print(as.data.frame(pbf_sw_detail %>% mutate(across(starts_with("d_") | starts_with("pre_") | starts_with("post_"), ~round(.x, 4)))), row.names = FALSE)
write_csv(pbf_sw_detail, file.path(out_dir, "kill_w2b_pbf_switcher_audit.csv"))

# Check PBF TWFE / RegYr / SunAb EXCLUDING HI (and AK)!!
cat("\nCRITICAL CHECK: Does HI alone cause the Holdout A / Full 50 TWFE PBF collapse?\n")
p_noHI <- panel %>% filter(State != "HI")
p_ha_noHI <- panel %>% filter(holdout_state, State != "HI")
for (nm_df in list(
  list("HoldoutA_excl_HI_98_20", p_ha_noHI),
  list("HoldoutA_excl_HI_98_16", p_ha_noHI %>% filter(Year <= 2016)),
  list("Full49_excl_HI_98_20",   p_noHI),
  list("Contig48_98_20",         panel %>% filter(!State %in% c("AK", "HI")))
)) {
  m1 <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 | State + Year, data = nm_df[[2]], cluster = ~State)
  m2 <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 | State + CensusRegion^Year, data = nm_df[[2]], cluster = ~State)
  m3 <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 + EERS_bin_lag1 + UtilityDereg + w4_electric_decoupling_21 + RPS_binding + log_RGDPpc + CDD_z + HDD_z | State + Year,
              data = nm_df[[2]], cluster = ~State)
  cat(sprintf("%-24s | TWFE=%.4f (p=%.4f) | RegYr=%.4f (p=%.4f) | HorseRace=%.4f (p=%.4f)\n",
              nm_df[[1]], coef(m1)[1], pvalue(m1)[1], coef(m2)[1], pvalue(m2)[1], coef(m3)["pbf_lag1"], pvalue(m3)["pbf_lag1"]))
}

# Print PBF 107-pair SunAb dynamic path!
w2b_es <- read_csv(file.path(out_dir, "kill_w2b_pbf_es.csv"), show_col_types = FALSE)
cat("\nPBF Dynamic Path (SunAb_PBF_Pairs107_w & SunAb_PBF_Full50_TWFE & LPDiD_PBF_Pairs107) on log_Elec_ResInd_Ratio:\n")
print(as.data.frame(
  w2b_es %>%
    filter(y == "log_Elec_ResInd_Ratio", label %in% c("SunAb_PBF_Pairs107_w", "SunAb_PBF_Full50_TWFE", "LPDiD_PBF_Pairs107"), horizon != 999) %>%
    select(label, horizon, est, se, p) %>% mutate(across(c(est, se, p), ~round(.x, 4)))
), row.names = FALSE)

# ==============================================================================
# 4. W2c FORENSICS: QUARTILES, SYMMETRY (UnifiedDem), EXTRA CONTROLS & TIMING
# ==============================================================================
cat("\n================================================================================\n")
cat("4. W2c FORENSICS: QUARTILES, UNIFIED DEM SYMMETRY, EXTRA CONTROLS & TIMING\n")
cat("================================================================================\n")

# Quartile marginal effects of UnifiedRep_lag1 across Full 50
p_q <- panel %>% mutate(mfg_q = ntile(Base_Mfg_Share, 4))
cat("Marginal effect of UnifiedRep_lag1 by Base_Mfg_Share QUARTILE (Full 50, 1998-2020):\n")
for (qq in 1:4) {
  sub <- p_q %>% filter(mfg_q == qq)
  mr <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 | State + Year, data = sub, cluster = ~State)
  mi <- feols(log_Price_Elec_Ind    ~ UnifiedRep_lag1 | State + Year, data = sub, cluster = ~State)
  mh <- feols(log_Price_Elec_Res    ~ UnifiedRep_lag1 | State + Year, data = sub, cluster = ~State)
  n_sw <- sub %>% group_by(State) %>% summarise(sw = any(UnifiedRep_lag1 == 1, na.rm=TRUE) & any(UnifiedRep_lag1 == 0, na.rm=TRUE), .groups="drop") %>% pull(sw) %>% sum()
  cat(sprintf("Q%d (Mfg %4.1f-%4.1f%%, %2d switchers): ResInd=%7.4f (p=%.4f) | Ind=%7.4f (p=%.4f) | Res=%7.4f (p=%.4f)\n",
              qq, min(sub$Base_Mfg_Share), max(sub$Base_Mfg_Share), n_sw,
              coef(mr)[1], pvalue(mr)[1], coef(mi)[1], pvalue(mi)[1], coef(mh)[1], pvalue(mh)[1]))
}

# Symmetry test: UnifiedRep_lag1 AND UnifiedDem_lag1 interacted with Base_Mfg_c (omitted = DividedGov)
cat("\nSymmetry test: UnifiedRep_lag1 vs UnifiedDem_lag1 (vs DividedGov) x Base_Mfg_c (Full 50, MfgYr + RegYr):\n")
panel <- panel %>%
  mutate(
    UnifiedAny_lag1 = as.integer(UnifiedRep_lag1 == 1 | UnifiedDem_lag1 == 1),
    Rep_vs_Dem_given_Unified = if_else(UnifiedAny_lag1 == 1, UnifiedRep_lag1, NA_integer_)
  )
m_sym_r <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c + UnifiedDem_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year, data = panel, cluster = ~State)
m_sym_i <- feols(log_Price_Elec_Ind    ~ UnifiedRep_lag1 * Base_Mfg_c + UnifiedDem_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year, data = panel, cluster = ~State)
print(round(coeftable(m_sym_r)[grep("Unified", rownames(coeftable(m_sym_r))), ], 4))
print(round(coeftable(m_sym_i)[grep("Unified", rownames(coeftable(m_sym_i))), ], 4))

# Exact Rep - Dem difference test: include UnifiedAny_lag1 * Base_Mfg_c + UnifiedRep_lag1 * Base_Mfg_c!
# Here UnifiedRep_lag1:Base_Mfg_c is literally (UnifiedRep - UnifiedDem) x Base_Mfg_c!
cat("\nEXACT PARTISAN CONTRAST: UnifiedRep vs UnifiedDem (UnifiedAny + UnifiedRep x Base_Mfg_c):\n")
m_diff_r <- feols(log_Elec_ResInd_Ratio ~ UnifiedAny_lag1 * Base_Mfg_c + UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year, data = panel, cluster = ~State)
m_diff_i <- feols(log_Price_Elec_Ind    ~ UnifiedAny_lag1 * Base_Mfg_c + UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year, data = panel, cluster = ~State)
cat("ResInd_Ratio (UnifiedRep term = Rep minus Dem):\n")
print(round(coeftable(m_diff_r)[grep("Unified", rownames(coeftable(m_diff_r))), ], 4))
cat("Ind_Price (UnifiedRep term = Rep minus Dem):\n")
print(round(coeftable(m_diff_i)[grep("Unified", rownames(coeftable(m_diff_i))), ], 4))

# Same exact partisan contrast in TWFE (without MfgYr + RegYr) & in Regulated states only!
m_diff_r_twfe <- feols(log_Elec_ResInd_Ratio ~ UnifiedAny_lag1 * Base_Mfg_c + UnifiedRep_lag1 * Base_Mfg_c | State + Year, data = panel, cluster = ~State)
m_diff_r_reg  <- feols(log_Elec_ResInd_Ratio ~ UnifiedAny_lag1 * Base_Mfg_c + UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year,
                       data = panel %>% filter(EverDeregulated == 0), cluster = ~State)
cat("ResInd_Ratio TWFE (UnifiedRep term = Rep minus Dem):\n")
print(round(coeftable(m_diff_r_twfe)[grep("Unified", rownames(coeftable(m_diff_r_twfe))), ], 4))
cat("ResInd_Ratio Regulated-Only MfgYr+RegYr (UnifiedRep term = Rep minus Dem):\n")
print(round(coeftable(m_diff_r_reg)[grep("Unified", rownames(coeftable(m_diff_r_reg))), ], 4))

# Save symmetry test table
sym_out <- bind_rows(
  as_tibble(coeftable(m_diff_r), rownames = "term") %>% filter(grepl("Unified", term)) %>% mutate(model = "ResInd_MfgYr_RegYr"),
  as_tibble(coeftable(m_diff_i), rownames = "term") %>% filter(grepl("Unified", term)) %>% mutate(model = "IndPrice_MfgYr_RegYr"),
  as_tibble(coeftable(m_diff_r_twfe), rownames = "term") %>% filter(grepl("Unified", term)) %>% mutate(model = "ResInd_TWFE"),
  as_tibble(coeftable(m_diff_r_reg), rownames = "term") %>% filter(grepl("Unified", term)) %>% mutate(model = "ResInd_RegulatedOnly")
)
write_csv(sym_out, file.path(out_dir, "kill_w2c_partisan_vs_unifiedgov.csv"))

# Timing profile: lead2, lead1, contemp, lag1, lag2 individually & jointly
cat("\nTiming profile for UnifiedRep x Base_Mfg_c (Full 50, MfgYr + RegYr, log_Elec_ResInd_Ratio):\n")
for (v in c("UnifiedRep_lead2", "UnifiedRep_lead1", "UnifiedRep", "UnifiedRep_lag1", "UnifiedRep_lag2")) {
  m <- feols(as.formula(paste0("log_Elec_ResInd_Ratio ~ ", v, " * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year")),
             data = panel, cluster = ~State)
  term <- paste0(v, ":Base_Mfg_c")
  ct <- coeftable(m)
  cat(sprintf("  %-18s: b=%.4f (SE=%.4f, t=%.2f, p=%.4f)\n", v, ct[term,1], ct[term,2], ct[term,3], ct[term,4]))
}

# Extra controls: Union_Manufacturing, Gen_Coal_Share, Gas_Coal_PriceRatio, UtilityDereg x Base_Mfg_c
cat("\nExtra confounder checks on W2c (Full 50, MfgYr + RegYr, log_Elec_ResInd_Ratio):\n")
m_ex1 <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) + Union_Manufacturing + Gen_Coal_Share + Gas_Coal_PriceRatio | State + CensusRegion^Year, data = panel, cluster = ~State)
m_ex2 <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c + UtilityDereg * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year, data = panel, cluster = ~State)
m_ex3 <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year, data = panel %>% filter(EverDeregulated == 0), cluster = ~State)
m_ex4 <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year, data = panel %>% filter(EverDeregulated == 1), cluster = ~State)
cat(sprintf("  + UnionMfg + CoalShare + GasCoal: b=%.4f (p=%.4f)\n", coef(m_ex1)["UnifiedRep_lag1:Base_Mfg_c"], pvalue(m_ex1)["UnifiedRep_lag1:Base_Mfg_c"]))
cat(sprintf("  + UtilityDereg x Base_Mfg_c:      b=%.4f (p=%.4f)\n", coef(m_ex2)["UnifiedRep_lag1:Base_Mfg_c"], pvalue(m_ex2)["UnifiedRep_lag1:Base_Mfg_c"]))
cat(sprintf("  Regulated States Only (N=%d):    b=%.4f (p=%.4f)\n", nobs(m_ex3), coef(m_ex3)["UnifiedRep_lag1:Base_Mfg_c"], pvalue(m_ex3)["UnifiedRep_lag1:Base_Mfg_c"]))
cat(sprintf("  Deregulated States Only (N=%d):  b=%.4f (p=%.4f)\n", nobs(m_ex4), coef(m_ex4)["UnifiedRep_lag1:Base_Mfg_c"], pvalue(m_ex4)["UnifiedRep_lag1:Base_Mfg_c"]))

# Fix the sign-check bug in kill_w2c_unifiedrep_mfg_loso_loro_ri_sense.csv!
w2c_diag_old <- read_csv(file.path(out_dir, "kill_w2c_unifiedrep_mfg_loso_loro_ri_sense.csv"), show_col_types = FALSE)
all_states50 <- sort(unique(panel$State))
all_regions  <- sort(unique(state_reg$CensusRegion))
l1 <- sapply(all_states50, function(s) {
  m <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c | State + Year, data = panel %>% filter(State != s), cluster = ~State)
  c(coef(m)["UnifiedRep_lag1:Base_Mfg_c"], pvalue(m)["UnifiedRep_lag1:Base_Mfg_c"])
})
l2 <- sapply(all_states50, function(s) {
  m <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year, data = panel %>% filter(State != s), cluster = ~State)
  c(coef(m)["UnifiedRep_lag1:Base_Mfg_c"], pvalue(m)["UnifiedRep_lag1:Base_Mfg_c"])
})
r1 <- sapply(all_regions, function(r) {
  m <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c | State + Year, data = panel %>% filter(CensusRegion != r), cluster = ~State)
  c(coef(m)["UnifiedRep_lag1:Base_Mfg_c"], pvalue(m)["UnifiedRep_lag1:Base_Mfg_c"])
})
r2 <- sapply(all_regions, function(r) {
  m <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year, data = panel %>% filter(CensusRegion != r), cluster = ~State)
  c(coef(m)["UnifiedRep_lag1:Base_Mfg_c"], pvalue(m)["UnifiedRep_lag1:Base_Mfg_c"])
})
w2c_diag_fixed <- w2c_diag_old %>%
  mutate(
    loso_pass_05 = c(sum(l1[2,] < 0.05 & l1[1,] < 0), sum(l2[2,] < 0.05 & l2[1,] < 0)),
    loro_pass_05 = c(sum(r1[2,] < 0.05 & r1[1,] < 0), sum(r2[2,] < 0.05 & r2[1,] < 0))
  )
write_csv(w2c_diag_fixed, file.path(out_dir, "kill_w2c_unifiedrep_mfg_loso_loro_ri_sense.csv"))
cat("\nUpdated kill_w2c_unifiedrep_mfg_loso_loro_ri_sense.csv:\n")
print(as.data.frame(w2c_diag_fixed %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)
