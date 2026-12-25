#!/usr/bin/env Rscript
# ==============================================================================
# HOSTILE REVIEWER 2 — FORENSIC FOLLOW-UP ON C5 (HAWAII ANOMALY, POLARITY, RV_q)
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999, width = 160)
setFixest_notes(FALSE)

data_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel.rds"
out_dir   <- file.path(getwd(), "awh/outputs")

raw <- readRDS(data_path) %>% arrange(State, Year)

# 1. FORENSIC AUDIT OF HAWAII (HI) & OTHER EXTREME POLARIZATION JUMPS IN 2017-2020
cat("================================================================================\n")
cat("1. FORENSIC AUDIT: HAWAII (HI) SHOR-MCCARTY & POLICY DATA (1998-2020)\n")
cat("================================================================================\n")
hi_audit <- raw %>%
  filter(State == "HI") %>%
  select(Year, hou_chamber, sen_chamber, hou_rep, sen_rep, h_diffs, s_diffs,
         Polarization, Polarization_lag1, Ideology, RPS_binding, climate_irt,
         Pol_MandateCount, EERS_target, GasTax)
print(as.data.frame(hi_audit %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

cat("\nCheck ALL states where h_diffs or s_diffs is NA or |d_Polarization| > 0.35 in any year:\n")
pol_anoms <- raw %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(d_pol = Polarization - lag(Polarization, 1)) %>%
  ungroup() %>%
  filter(is.na(h_diffs) | is.na(s_diffs) | abs(d_pol) > 0.35) %>%
  select(State, Year, holdout_state, h_diffs, s_diffs, Polarization, d_pol, RPS_binding, GasTax)
print(as.data.frame(pol_anoms %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# 2. CHECK POLARITY OF policy_updated_social & policy_updated_economic
cat("\n================================================================================\n")
cat("2. POLARITY CHECK: policy_updated_social & policy_updated_economic vs climate_irt\n")
cat("================================================================================\n")
pol_chk <- raw %>%
  filter(Year == 2016, State %in% c("CA", "NY", "MA", "VT", "TX", "WY", "AL", "OK")) %>%
  select(State, Ideology, climate_irt, policy_updated, policy_updated_economic, policy_updated_social)
print(as.data.frame(pol_chk %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)
cat(sprintf("Cor(climate_irt, policy_updated_social) = %.3f | Cor(climate_irt, policy_updated_economic) = %.3f | Cor(Ideology, policy_updated_social) = %.3f\n",
            cor(raw$climate_irt, raw$policy_updated_social, use="complete.obs"),
            cor(raw$climate_irt, raw$policy_updated_economic, use="complete.obs"),
            cor(raw$Ideology, raw$policy_updated_social, use="complete.obs")))

# 3. REBUILD STANDARDIZED DATASET & CHECK EX-HI SENSITIVITY FOR C5a, C5b, C5c
base_st <- raw %>%
  filter(Year %in% 1998:2000) %>%
  group_by(State) %>%
  summarise(
    Base_CoalProd_pc    = mean(CoalProd_pc_MMBtu, na.rm = TRUE),
    Base_OGProd_pc      = mean(GasProd_pc_MMBtu + OilProd_pc_MMBtu, na.rm = TRUE),
    Base_Mfg_Share      = mean(GDP_Manufacturing_Share, na.rm = TRUE),
    Base_Emp_Mfg_Share  = mean(Emp_Manufacturing_Share, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(log_Base_Coal = log1p(Base_CoalProd_pc), log_Base_OG = log1p(Base_OGProd_pc))

raw_tmp <- raw %>% left_join(base_st, by = "State")
disc_tmp <- raw_tmp %>% filter(in_discovery == TRUE)
z_disc <- function(x, ref_vec) (x - mean(ref_vec, na.rm = TRUE)) / sd(ref_vec, na.rm = TRUE)
tx_gt <- raw %>% filter(State == "TX") %>% select(Year, TX_GasTax = GasTax)

d <- raw_tmp %>%
  left_join(tx_gt, by = "Year") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    log_RGDPpc         = log(RealGDPPerCapita_2012USD),
    log_GasTax         = log(GasTax),
    Nominal_GasTax_est = GasTax * (0.20 / TX_GasTax),
    Year_num           = as.numeric(Year)
  ) %>%
  ungroup() %>%
  mutate(
    z_Base_Mfg      = z_disc(Base_Mfg_Share, disc_tmp$Base_Mfg_Share),
    z_Base_Emp_Mfg  = z_disc(Base_Emp_Mfg_Share, disc_tmp$Base_Emp_Mfg_Share),
    z_Base_Coal     = z_disc(log_Base_Coal, disc_tmp$log_Base_Coal),
    z_Base_OG       = z_disc(log_Base_OG, disc_tmp$log_Base_OG),
    z_Base_Ideo     = z_disc(Base_Ideology, disc_tmp$Base_Ideology),
    z_cult          = z_disc(mass_cult_con_est, disc_tmp$mass_cult_con_est),
    z_econ          = z_disc(mass_econ_con_est, disc_tmp$mass_econ_con_est),
    z_polar         = z_disc(Polarization, disc_tmp$Polarization)
  )

get_r <- function(fml, data, pat, label) {
  m <- feols(fml, data = data, vcov = ~State)
  ct <- coeftable(m)
  i <- grep(pat, rownames(ct))[1]
  tibble(label = label, term = rownames(ct)[i], est = ct[i,1], se = ct[i,2], t = ct[i,3], p = ct[i,4], n = nobs(m))
}

cat("\n================================================================================\n")
cat("3. HAWAII (HI) SENSITIVITY: FULL 50 vs 49 (EX-HI) & HOLDOUT A 10 vs 9 (EX-HI)\n")
cat("================================================================================\n")

hi_sens <- bind_rows(
  # C5a Full 50 vs 49 ex-HI vs 49 ex-HI StateTrends
  get_r(RPS_binding ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year, d, "Polarization_lag1:z_Base_Mfg", "C5a_RPS_Full50"),
  get_r(RPS_binding ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year, filter(d, State != "HI"), "Polarization_lag1:z_Base_Mfg", "C5a_RPS_ExHI_49st"),
  get_r(RPS_binding ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State[Year_num] + Year, filter(d, State != "HI"), "Polarization_lag1:z_Base_Mfg", "C5a_RPS_ExHI_StateTrends"),
  get_r(RPS_binding ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + Year, filter(d, holdout_state, State != "HI"), "Polarization_lag1:z_Base_Mfg", "C5a_RPS_HoldA_ExHI_9st_StYr"),
  get_r(RPS_binding ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + (z_econ+z_cult)*z_polar + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) + i(Year, z_econ) + i(Year, z_cult) | State + CensusRegion^Year, filter(d, State != "HI", Year >= 1999, !is.na(z_cult)), "Polarization_lag1:z_Base_Mfg", "C5a_RPS_ExHI_CtrlC3_9919"),
  get_r(climate_irt ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year, d, "Polarization_lag1:z_Base_Mfg", "C5a_CIRT_Full50"),
  get_r(climate_irt ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year, filter(d, State != "HI"), "Polarization_lag1:z_Base_Mfg", "C5a_CIRT_ExHI_49st"),
  get_r(climate_irt ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State[Year_num] + Year, filter(d, State != "HI"), "Polarization_lag1:z_Base_Mfg", "C5a_CIRT_ExHI_StateTrends"),
  get_r(Pol_MandateCount ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year, filter(d, State != "HI"), "Polarization_lag1:z_Base_Mfg", "C5a_Mandate_ExHI_49st"),
  get_r(EERS_target ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year, filter(d, State != "HI"), "Polarization_lag1:z_Base_Mfg", "C5a_EERS_ExHI_49st"),
  # C5a Holdout A ex-HI (1998-2020 & 1998-2016)
  get_r(climate_irt ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + Year, filter(d, holdout_state, State != "HI"), "Polarization_lag1:z_Base_Mfg", "C5a_CIRT_HoldA_ExHI_9st_StYr"),
  get_r(Pol_MandateCount ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + Year, filter(d, holdout_state, State != "HI"), "Polarization_lag1:z_Base_Mfg", "C5a_Mand_HoldA_ExHI_9st_StYr"),
  get_r(EERS_target ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + Year, filter(d, holdout_state, State != "HI"), "Polarization_lag1:z_Base_Mfg", "C5a_EERS_HoldA_ExHI_9st_StYr"),
  # C5a: What about using h_diffs (House-only polarization, which has NO 0-Rep Senate bug in HI!)?
  get_r(RPS_binding ~ lag(h_diffs, 1) * z_Base_Mfg + lag(h_diffs, 1):z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
        d %>% arrange(State, Year) %>% group_by(State) %>% mutate(h_diffs_l1 = lag(h_diffs, 1)) %>% ungroup(),
        "z_Base_Mfg", "C5a_RPS_HousePolOnly_Full50"),
  # C5c ex-HI in Full Sample & Holdout A!
  get_r(GasTax ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year, filter(d, State != "HI"), "Polarization_lag1:Base_Ideology", "C5c_GasTax_ExHI_49st"),
  get_r(Nominal_GasTax_est ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year, filter(d, State != "HI"), "Polarization_lag1:Base_Ideology", "C5c_Nominal_ExHI_49st"),
  get_r(log_GasTax ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year, filter(d, State != "HI"), "Polarization_lag1:Base_Ideology", "C5c_logGasTax_ExHI_49st"),
  get_r(GasTax ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year, filter(d, holdout_state, State != "HI"), "Polarization_lag1:Base_Ideology", "C5c_GasTax_HoldA_ExHI_9st"),
  get_r(Nominal_GasTax_est ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year, filter(d, holdout_state, State != "HI"), "Polarization_lag1:Base_Ideology", "C5c_Nominal_HoldA_ExHI_9st"),
  get_r(log_GasTax ~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year, filter(d, holdout_state, State != "HI"), "Polarization_lag1:Base_Ideology", "C5c_logGasTax_HoldA_ExHI_9st"),
  # C5c Fixed regex for UnifiedRep + Split control
  get_r(GasTax ~ Polarization_lag1 * Base_Ideology + UnifiedRep_lag1 * Base_Ideology + SplitLegislature_lag1 * Base_Ideology + log_RGDPpc + i(Year, Base_Ideology) | State + Year,
        d, "Polarization_lag1:Base_Ideology", "C5c_GasTax_Ctrl_UnifRep_Split")
)
# Fix HousePolOnly cleanly
d_hd <- d %>% arrange(State, Year) %>% group_by(State) %>% mutate(h_diffs_l1 = lag(h_diffs, 1)) %>% ungroup()
hi_sens_hd <- bind_rows(
  get_r(RPS_binding ~ h_diffs_l1 * z_Base_Mfg + h_diffs_l1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year, d_hd, "h_diffs_l1:z_Base_Mfg", "C5a_RPS_HouseDiffs_Full50"),
  get_r(climate_irt ~ h_diffs_l1 * z_Base_Mfg + h_diffs_l1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year, d_hd, "h_diffs_l1:z_Base_Mfg", "C5a_CIRT_HouseDiffs_Full50"),
  get_r(Pol_MandateCount ~ h_diffs_l1 * z_Base_Mfg + h_diffs_l1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year, d_hd, "h_diffs_l1:z_Base_Mfg", "C5a_Mand_HouseDiffs_Full50"),
  get_r(GasTax ~ h_diffs_l1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year, d_hd, "h_diffs_l1:Base_Ideology", "C5c_GasTax_HouseDiffs_Full50")
)
hi_all <- bind_rows(hi_sens %>% filter(label != "C5a_RPS_HousePolOnly_Full50"), hi_sens_hd)
write.csv(hi_all, file.path(out_dir, "kill_c5_forensics_hawaii.csv"), row.names = FALSE)
print(as.data.frame(hi_all %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 4. CHECK Pol_MandateCount & EERS_target ROBUSTNESS FROM kill_c5_a_robustness.csv
cat("\n================================================================================\n")
cat("4. C5a ROBUSTNESS FOR Pol_MandateCount & EERS_target (from saved CSV)\n")
cat("================================================================================\n")
rob_a <- read.csv(file.path(out_dir, "kill_c5_a_robustness.csv"))
print(rob_a %>%
        filter(dv %in% c("Pol_MandateCount", "EERS_target"),
               block %in% c("Alt_Coding", "HorseRace_C3", "Drops", "LeadLag", "Nonlinear_Tertile", "Controls")) %>%
        select(block, dv, spec, sample, est, se, t, p) %>%
        mutate(across(c(est, se, t, p), ~round(.x, 4))), row.names = FALSE)

# 5. CHECK EXACT LOSO TOP/BOTTOM INFLUENCE STATES FOR C5a RPS & climate_irt
cat("\n================================================================================\n")
cat("5. C5a LOSO TOP-5 MOST INFLUENTIAL STATES (RPS_binding & climate_irt)\n")
cat("================================================================================\n")
loso_a <- read.csv(file.path(out_dir, "kill_c5_a_loso.csv"))
for (dv_i in c("RPS_binding", "climate_irt", "Pol_MandateCount", "EERS_target")) {
  cat("\nDV:", dv_i, "\n")
  print(loso_a %>% filter(dv == dv_i) %>% arrange(desc(abs(influence))) %>%
          select(dropped, est, se, p, b_full, influence) %>% head(6) %>%
          mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE)
}

# 6. CORRECTED sensemakr RV_q (alpha = 1) vs RV_qa (alpha = 0.05) FOR ALL 3 CLAIMS (CLUSTERED df = 49)
cat("\n================================================================================\n")
cat("6. EXACT sensemakr RV_q (q=1, alpha=1) & RV_qa (q=1, alpha=0.05) FROM CLUSTERED t\n")
cat("================================================================================\n")
sm_all <- bind_rows(
  read.csv(file.path(out_dir, "kill_c5_a_sensemakr.csv")),
  read.csv(file.path(out_dir, "kill_c5_b_sensemakr.csv")),
  read.csv(file.path(out_dir, "kill_c5_c_sensemakr.csv"))
) %>%
  rowwise() %>%
  mutate(
    rv_q_clust_exact  = as.numeric(robustness_value(t_statistic = t_cluster, dof = 49, q = 1, alpha = 1)),
    rv_qa_clust_exact = as.numeric(robustness_value(t_statistic = t_cluster, dof = 49, q = 1, alpha = 0.05))
  ) %>%
  ungroup() %>%
  select(label, n, est, se_cluster, t_cluster, p_cluster, r2_partial_ols, rv_q_ols, rv_qa_ols,
         r2_partial_clust_df49, rv_q_clust_exact, rv_qa_clust_exact)
write.csv(sm_all, file.path(out_dir, "kill_c5_sensemakr_exact.csv"), row.names = FALSE)
print(as.data.frame(sm_all %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)
