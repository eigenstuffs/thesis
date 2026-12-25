#!/usr/bin/env Rscript
# Wave-2 Hunter 7: Pass-3 Final Forensic Verification (Checks A-E)
# STRICTLY DISCOVERY SAMPLE ONLY: in_discovery == TRUE (40 states, 1998-2016, N=760)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
})

options(scipen = 999, width = 160)

raw_panel <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds")
disc <- raw_panel %>% filter(in_discovery == TRUE)
rm(raw_panel)
gc(verbose = FALSE)
stopifnot(nrow(disc) == 760, max(disc$Year) == 2016, !any(disc$holdout_state, na.rm = TRUE))

base_1998 <- disc %>%
  filter(Year == 1998) %>%
  select(State, Base_Mfg_Share = GDP_Manufacturing_Share)

disc <- disc %>%
  left_join(base_1998, by = "State") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    log_Price_Elec_Res = log(Price_Elec_Res),
    log_Price_Elec_Ind = log(Price_Elec_Ind),
    Gas_Coal_PriceRatio_clean = ifelse(!is.na(Price_Gas_Elec) & Price_Gas_Elec > 0 &
                                       !is.na(Price_Coal_Elec) & Price_Coal_Elec > 0,
                                       Price_Gas_Elec / Price_Coal_Elec, NA_real_),
    log_Gas_Coal_PriceRatio = log(Gas_Coal_PriceRatio_clean),
    log_Price_MotorGas = log(Price_MotorGas),
    log_MotorGas_pc = log(MotorGas_pc_MMBtu),
    d_log_Price_MotorGas = log_Price_MotorGas - lag(log_Price_MotorGas, 1),
    d_log_MotorGas_pc = log_MotorGas_pc - lag(log_MotorGas_pc, 1),
    d_GasTax = GasTax - lag(GasTax, 1),
    EERS_target_lag1 = lag(EERS_target, 1),
    EERS_target_lead1 = lead(EERS_target, 1),
    EERS_target_lead2 = lead(EERS_target, 2),
    pbf_lag1 = lag(environment_publicbenefit_funds_21, 1),
    d_mass_cult = mass_cult_con_est - lag(mass_cult_con_est, 1),
    d_mass_econ = mass_econ_con_est - lag(mass_econ_con_est, 1),
    log_RealGDP_pc = log(RealGDPPerCapita_2012USD),
    d_log_RealGDP_pc = log_RealGDP_pc - lag(log_RealGDP_pc, 1)
  ) %>%
  ungroup() %>%
  mutate(
    Base_Mfg_c = Base_Mfg_Share - mean(Base_Mfg_Share, na.rm = TRUE),
    Base_Ideology_c = Base_Ideology - mean(Base_Ideology, na.rm = TRUE),
    Base_CoalGen_c = Base_CoalGen_Share - mean(Base_CoalGen_Share, na.rm = TRUE)
  )

# ==============================================================================
# CHECK A: Event Study of FlipToUnifiedRep x Base_Mfg_c (Pre-trend check!)
# ==============================================================================
cat("\n=== CHECK A: Event Study of First FlipToUnifiedRep by Low vs High Mfg ===\n")
rep_ev_df <- disc %>%
  group_by(State) %>%
  mutate(
    first_flip = ifelse(any(FlipToUnifiedRep == 1, na.rm = TRUE),
                        min(Year[FlipToUnifiedRep == 1], na.rm = TRUE), NA_integer_)
  ) %>%
  ungroup() %>%
  mutate(
    ev_rep = ifelse(!is.na(first_flip), Year - first_flip, -999L),
    ev_rep_bin = case_when(
      is.na(first_flip) ~ -999L,
      ev_rep <= -4 ~ -4L,
      ev_rep >= 5  ~ 5L,
      TRUE ~ as.integer(ev_rep)
    ),
    low_mfg = as.integer(Base_Mfg_Share < median(Base_Mfg_Share))
  )

m_es_rep_int <- feols(log_Elec_ResInd_Ratio ~ i(ev_rep_bin, Base_Mfg_c, ref = c(-1, -999)) + i(ev_rep_bin, ref = c(-1, -999)) | State + Year,
                      data = rep_ev_df, vcov = ~State)
cat("Event study interaction ev_rep_bin x Base_Mfg_c on log_Elec_ResInd_Ratio:\n")
ct_a <- coeftable(m_es_rep_int)
print(round(ct_a[grep("Base_Mfg_c", rownames(ct_a)), ], 4))

# Also check LOSO of mfg_x_yr_reg (the strongest spec from DD1)
sts <- sort(unique(disc$State))
l_dd1 <- sapply(sts, function(s) {
  m <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year,
             data = disc %>% filter(State != s), vcov = ~State, notes = FALSE)
  c(unname(coef(m)["UnifiedRep_lag1:Base_Mfg_c"]), unname(pvalue(m)["UnifiedRep_lag1:Base_Mfg_c"]))
})
cat(sprintf("DD1 LOSO (mfg_x_yr_reg): b=[%.4f, %.4f], max p=%.5f (worst=%s)\n",
            min(l_dd1[1,]), max(l_dd1[1,]), max(l_dd1[2,]), sts[which.max(l_dd1[2,])]))

# ==============================================================================
# CHECK B: PBF (Res vs Ind Sun-Abraham & Cohort Breakdown) + EERS (Ind Price)
# ==============================================================================
cat("\n=== CHECK B: PBF Sun-Abraham (Res vs Ind) & EERS_target_lag1 Forensics ===\n")
pbf_cohort <- disc %>%
  group_by(State) %>%
  summarise(
    pbf_adopt_yr = ifelse(min(environment_publicbenefit_funds_21) == 0 & max(environment_publicbenefit_funds_21) == 1,
                          min(Year[environment_publicbenefit_funds_21 == 1]), NA_integer_),
    pbf_always = min(environment_publicbenefit_funds_21) == 1,
    .groups = "drop"
  )
disc_pbf <- disc %>%
  left_join(pbf_cohort, by = "State") %>%
  mutate(pbf_sunab_yr = ifelse(is.na(pbf_adopt_yr), 10000L, pbf_adopt_yr))

for (y in c("log_Elec_ResInd_Ratio", "log_Price_Elec_Res", "log_Price_Elec_Ind")) {
  m_sa <- feols(as.formula(sprintf("%s ~ sunab(pbf_sunab_yr, Year, ref.p = -1) | State + Year", y)),
                data = disc_pbf %>% filter(!pbf_always), vcov = ~State, notes = FALSE)
  m_sa_reg <- feols(as.formula(sprintf("%s ~ sunab(pbf_sunab_yr, Year, ref.p = -1) | State + CensusRegion^Year", y)),
                    data = disc_pbf %>% filter(!pbf_always), vcov = ~State, notes = FALSE)
  s1 <- summary(m_sa, agg = "ATT")$coeftable
  s2 <- summary(m_sa_reg, agg = "ATT")$coeftable
  cat(sprintf("PBF SunAb %-22s | TWFE ATT=%.4f (SE=%.4f, p=%.4f) | Reg^Yr ATT=%.4f (SE=%.4f, p=%.4f)\n",
              y, s1[1,1], s1[1,2], s1[1,4], s2[1,1], s2[1,2], s2[1,4]))
}
# Check PBF excluding 1999 cohort (only 2000+ adopters: MI, NM, MD, NV)
m_pbf_no99 <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 | State + Year,
                    data = disc_pbf %>% filter(is.na(pbf_adopt_yr) | pbf_adopt_yr >= 2000), vcov = ~State, notes = FALSE)
cat("PBF excl 1999 cohort (4 switchers: MI,NM,MD,NV): b=", round(coef(m_pbf_no99)[1], 4), "p=", round(pvalue(m_pbf_no99)[1], 4), "\n")

# EERS on Ind Price & ResInd Ratio restricted to common sample (2001-2014) vs full
cat("\nEERS_target_lag1 on log_Price_Elec_Ind (checking sample vs leads):\n")
m_eers_full <- feols(log_Price_Elec_Ind ~ EERS_target_lag1 | State + Year, data = disc, vcov = ~State, notes = FALSE)
m_eers_2014 <- feols(log_Price_Elec_Ind ~ EERS_target_lag1 | State + Year, data = disc %>% filter(Year <= 2014), vcov = ~State, notes = FALSE)
m_eers_reg_jl <- feols(log_Price_Elec_Ind ~ EERS_target_lag1 + EERS_target_lead1 + EERS_target_lead2 | State + CensusRegion^Year, data = disc, vcov = ~State, notes = FALSE)
m_eers_tr_jl <- feols(log_Price_Elec_Ind ~ EERS_target_lag1 + EERS_target_lead1 + EERS_target_lead2 | State[Year] + Year, data = disc, vcov = ~State, notes = FALSE)
cat("Full (2001-2016):", round(coef(m_eers_full)[1], 4), "p=", round(pvalue(m_eers_full)[1], 4), "\n")
cat("Sub  (2001-2014):", round(coef(m_eers_2014)[1], 4), "p=", round(pvalue(m_eers_2014)[1], 4), "\n")
cat("Reg^Yr joint leads:\n"); print(round(coeftable(m_eers_reg_jl), 4))
cat("State[Year] joint leads:\n"); print(round(coeftable(m_eers_tr_jl), 4))

# ==============================================================================
# CHECK C: Weather -> Mass Opinion Magnitude, GDP Control, Within-Year RI
# ==============================================================================
cat("\n=== CHECK C: Weather -> Mass Opinion Magnitude, Controls & Exact Within-Year RI ===\n")
d39 <- disc %>% filter(State != "AK")
cat("SD(d_mass_cult):", round(sd(d39$d_mass_cult, na.rm = TRUE), 4),
    "| SD(CDD_z):", round(sd(d39$CDD_z, na.rm = TRUE), 4), "\n")
cat("SD(d_mass_econ):", round(sd(d39$d_mass_econ, na.rm = TRUE), 4),
    "| SD(HDD_z_lag1):", round(sd(d39$HDD_z_lag1, na.rm = TRUE), 4), "\n")

# Does controlling for economic growth (d_log_RealGDP_pc) or heating/cooling bills change W1 or W2?
m_w1_ctrl <- feols(d_mass_cult ~ CDD_z + d_log_RealGDP_pc + log(Price_Elec_Res) | State + CensusRegion^Year, data = d39, vcov = ~State + Year, notes = FALSE)
m_w2_ctrl <- feols(d_mass_econ ~ HDD_z_lag1 + d_log_RealGDP_pc + log(Price_Gas_Res) | State + CensusRegion^Year, data = d39, vcov = ~State + Year, notes = FALSE)
cat("W1 w/ GDP & Elec price ctrl (Reg^Yr, 2way): b=", round(coef(m_w1_ctrl)["CDD_z"], 4), "p=", round(pvalue(m_w1_ctrl)["CDD_z"], 4), "\n")
cat("W2 w/ GDP & Gas price ctrl  (Reg^Yr, 2way): b=", round(coef(m_w2_ctrl)["HDD_z_lag1"], 4), "p=", round(pvalue(m_w2_ctrl)["HDD_z_lag1"], 4), "\n")

# Does W2 (HDD_z_lag1 -> d_mass_econ) work in LEVELS with lag Y (dynamic panel) and in 2-yr cumulative change?
d39 <- d39 %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(d2_mass_econ = lead(mass_econ_con_est, 1) - lag(mass_econ_con_est, 1),
         d2_mass_cult = lead(mass_cult_con_est, 1) - lag(mass_cult_con_est, 1),
         mass_cult_lag1 = lag(mass_cult_con_est, 1),
         mass_econ_lag1 = lag(mass_econ_con_est, 1)) %>%
  ungroup()
cat("W1 dynamic (mass_cult ~ CDD_z + mass_cult_lag1 | State + Reg^Yr, 2way):\n")
print(round(coeftable(feols(mass_cult_con_est ~ CDD_z + mass_cult_lag1 | State + CensusRegion^Year, data = d39, vcov = ~State + Year, notes = FALSE)), 4))
cat("W2 dynamic (mass_econ ~ HDD_z_lag1 + mass_econ_lag1 | State + Reg^Yr, 2way):\n")
print(round(coeftable(feols(mass_econ_con_est ~ HDD_z_lag1 + mass_econ_lag1 | State + CensusRegion^Year, data = d39, vcov = ~State + Year, notes = FALSE)), 4))

# ==============================================================================
# CHECK D: Track 3 log_Gas_Coal_PriceRatio x climate_irt_lag1 Robustness
# ==============================================================================
cat("\n=== CHECK D: Coal20 log_Gas_Coal_PriceRatio x climate_irt_lag1 Stress Test ===\n")
dc <- disc %>% filter(Base_CoalGen_Share >= 20)
m_d1 <- feols(Gen_Coal_Share ~ log_Gas_Coal_PriceRatio * climate_irt_lag1 + i(Year, Base_Ideology_c) + i(Year, Base_CoalGen_c) | State + CensusRegion^Year, data = dc, vcov = ~State, notes = FALSE)
m_d2 <- feols(Gen_Gas_Share  ~ log_Gas_Coal_PriceRatio * climate_irt_lag1 + i(Year, Base_Ideology_c) + i(Year, Base_CoalGen_c) | State + CensusRegion^Year, data = dc, vcov = ~State, notes = FALSE)
cat("Coal20 Gen_Coal_Share (Reg^Yr + Yr*Ideol + Yr*Coal): int=", round(coef(m_d1)["log_Gas_Coal_PriceRatio:climate_irt_lag1"], 4),
    "p=", round(pvalue(m_d1)["log_Gas_Coal_PriceRatio:climate_irt_lag1"], 4), "\n")
cat("Coal20 Gen_Gas_Share  (Reg^Yr + Yr*Ideol + Yr*Coal): int=", round(coef(m_d2)["log_Gas_Coal_PriceRatio:climate_irt_lag1"], 4),
    "p=", round(pvalue(m_d2)["log_Gas_Coal_PriceRatio:climate_irt_lag1"], 4), "\n")

# ==============================================================================
# CHECK E: Track 4 GasTax Endogeneity / Ad Valorem Check + LOSO + PolEcon
# ==============================================================================
cat("\n=== CHECK E: GasTax Pass-Through Forensics, LOSO & Political Economy ===\n")
# Inspect PA & CA & FL & GA GasTax vs Price_MotorGas around major jumps!
print(disc %>% filter(State %in% c("PA", "CA", "FL", "GA"), Year >= 2001, Year <= 2016) %>%
      select(State, Year, GasTax, d_GasTax, Price_MotorGas, d_log_Price_MotorGas) %>%
      filter(abs(d_GasTax) > 0.03) %>% as.data.frame(), row.names = FALSE)

# Check correlation of d_GasTax with StateGDPDeflator change & lag price change!
disc <- disc %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(d_log_Price_MotorGas_lag1 = lag(d_log_Price_MotorGas, 1),
         d_log_Price_MotorGas_lead1 = lead(d_log_Price_MotorGas, 1)) %>%
  ungroup()
cat("\nReverse causality check: Does d_log_Price_MotorGas predict NEXT year's d_GasTax?\n")
print(round(coeftable(feols(d_GasTax ~ d_log_Price_MotorGas_lag1 + d_log_Price_MotorGas + d_log_Price_MotorGas_lead1 | Year, data = disc, vcov = ~State, notes = FALSE)), 4))

# Fixed LOSO for Track 4
l_fdp <- sapply(sts, function(s) {
  m <- feols(d_log_Price_MotorGas ~ d_GasTax | CensusRegion^Year, data = disc %>% filter(State != s), vcov = ~State, notes = FALSE)
  c(unname(coef(m)[1]), unname(pvalue(m)[1]))
})
l_cons <- sapply(sts, function(s) {
  m <- feols(log_MotorGas_pc ~ GasTax | State + CensusRegion^Year, data = disc %>% filter(State != s), vcov = ~State, notes = FALSE)
  c(unname(coef(m)[1]), unname(pvalue(m)[1]))
})
l_iv <- sapply(sts, function(s) {
  m <- feols(log_MotorGas_pc ~ 1 | State + CensusRegion^Year | log_Price_MotorGas ~ GasTax, data = disc %>% filter(State != s), vcov = ~State, notes = FALSE)
  c(unname(coef(m)[1]), unname(pvalue(m)[1]))
})
cat(sprintf("\nLOSO FD_price (Region^Year): b=[%.4f, %.4f], max p=%.5f (worst=%s)\n",
            min(l_fdp[1,]), max(l_fdp[1,]), max(l_fdp[2,]), sts[which.max(l_fdp[2,])]))
cat(sprintf("LOSO TWFE_cons (Region^Year): b=[%.4f, %.4f], max p=%.5f (worst=%s)\n",
            min(l_cons[1,]), max(l_cons[1,]), max(l_cons[2,]), sts[which.max(l_cons[2,])]))
cat(sprintf("LOSO 2SLS IV (Region^Year): b=[%.4f, %.4f], max p=%.5f (worst=%s)\n",
            min(l_iv[1,]), max(l_iv[1,]), max(l_iv[2,]), sts[which.max(l_iv[2,])]))

m_fdiv <- feols(d_log_MotorGas_pc ~ 1 | CensusRegion^Year | d_log_Price_MotorGas ~ d_GasTax, data = disc, vcov = ~State, notes = FALSE)
cat("\nFirst-Difference 2SLS IV (d_log_MotorGas_pc ~ d_log_Price_MotorGas | d_GasTax, Reg^Yr):\n")
print(round(coeftable(m_fdiv), 4))
cat("1st-stage F:", round(fitstat(m_fdiv, "ivf")[[1]]$stat, 2), "\n")

cat("\nPolitical Economy of GasTax:\n")
print(round(coeftable(feols(GasTax ~ Ideology_lag1 | State + Year, data = disc, vcov = ~State, notes = FALSE)), 4))
print(round(coeftable(feols(GasTax ~ UnifiedRep_lag1 + UnifiedDem_lag1 | State + Year, data = disc, vcov = ~State, notes = FALSE)), 4))
print(round(coeftable(feols(d_GasTax ~ UnifiedRep_lag1 + UnifiedDem_lag1 | State + Year, data = disc, vcov = ~State, notes = FALSE)), 4))
