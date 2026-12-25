#!/usr/bin/env Rscript
# ==============================================================================
# AWH Wave-2 Hunter 10 - Pass 3: Deep Verification of Top Candidates & Confounds
# STRICT DISCOVERY SAMPLE ONLY: in_discovery == TRUE (40 states, 1998-2016, N=760)
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(fixest)
})

options(scipen = 999, width = 190)
setFixest_notes(FALSE)
out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/outputs"

df <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds") %>%
  filter(in_discovery == TRUE)
stopifnot(nrow(df) == 760, n_distinct(df$State) == 40, all(df$Year <= 2016), !any(df$holdout_state))

zscore <- function(x) {
  s <- sd(x, na.rm = TRUE)
  if (is.na(s) || s == 0) return(rep(NA_real_, length(x)))
  (x - mean(x, na.rm = TRUE)) / s
}

df <- df %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    log_GDPpc = log(RealGDP_M2012USD / Pop_Thousands),
    log_CompPerJob = log(Comp_PerJob_USD),
    Base_Union_Public = mean(Union_Public[Year <= 2000], na.rm = TRUE),
    Base_Union_Mfg    = mean(Union_Manufacturing[Year <= 2000], na.rm = TRUE),
    Base_MfgGDP       = mean(GDP_Manufacturing_Share[Year <= 2000], na.rm = TRUE),
    Base_GovComp      = mean(Comp_Gov_Share[Year <= 2000], na.rm = TRUE),
    Base_MassCult     = mean(mass_cult_con_est[Year <= 2000], na.rm = TRUE),

    d_Gen_Wind_MWh_pc       = Gen_Wind_MWh_pc - lag(Gen_Wind_MWh_pc, 1),
    d_Gen_Wind_MWh_pc_lead1 = lead(d_Gen_Wind_MWh_pc, 1),
    Gen_Wind_MWh_pc_lead1   = lead(Gen_Wind_MWh_pc, 1),
    Gen_Wind_MWh_pc_lag1    = lag(Gen_Wind_MWh_pc, 1),
    Dem_Skew_S_lead1        = lead(Dem_Skew_S, 1),
    Dem_Skew_S_lead2        = lead(Dem_Skew_S, 2),
    Dem_Skew_S_lag1         = lag(Dem_Skew_S, 1),
    Dem_Skew_S_lag2         = lag(Dem_Skew_S, 2),
    UnifiedRep_lead1        = lead(UnifiedRep, 1),
    UnifiedRep_lag1         = lag(UnifiedRep, 1)
  ) %>%
  ungroup() %>%
  mutate(
    Symbolic_Score          = zscore((zscore(climate_action_plan_21) + zscore(w_ghg_targets_21)) / 2),
    Binding_Score_RPSEERS   = zscore((zscore(RPS_binding) + zscore(EERS_target)) / 2),
    Utility_Incentive_Score = zscore((zscore(w4_electric_decoupling_21) + zscore(w4_gas_decoupling_21) +
                                      zscore(netmeter_yearadopted_21) + zscore(environment_publicbenefit_funds_21)) / 4),
    z_MassCult              = zscore(mass_cult_con_est),
    z_MassEcon              = zscore(mass_econ_con_est),
    z_Base_Union_Public     = zscore(Base_Union_Public),
    z_Base_Union_Mfg        = zscore(Base_Union_Mfg),
    z_Base_Ideology         = zscore(Base_Ideology),
    z_Base_MassCult         = zscore(Base_MassCult),
    z_Base_MfgGDP           = zscore(Base_MfgGDP),
    z_Base_CoalShare        = zscore(Base_CoalGen_Share),
    z_Base_GovComp          = zscore(Base_GovComp),
    SenateMajorityDem       = 1 - SenateMajorityRep
  )

wald_diff <- function(mod, t1, t2) {
  b <- coef(mod); V <- vcov(mod)
  d <- b[t1] - b[t2]
  se <- sqrt(V[t1, t1] + V[t2, t2] - 2 * V[t1, t2])
  df_deg <- degrees_freedom(mod, type = "t")
  p <- 2 * pt(-abs(d / se), df = df_deg)
  c(diff = as.numeric(d), se = as.numeric(se), p = as.numeric(p))
}

# ==============================================================================
# CHECK 1: PILLAR 2 — 40-STATE LOSO ON 2x2 DOUBLE-DIFFERENCE & UNIFIEDREP WEDGE
# ==============================================================================
cat("\n=== CHECK 1: PILLAR 2 — 40-STATE LOSO ON 2x2 STACKED DOUBLE-DIFFERENCE ===\n")
df_0016 <- df %>% filter(Year >= 2000)
stacked_2x2 <- bind_rows(
  df_0016 %>% select(State, Year, CensusRegion, CensusDivision, z_MassCult, z_MassEcon, Ideology, UnifiedRep, UnifiedRep_lead1, y = Symbolic_Score) %>% mutate(IsSymbolic = 1),
  df_0016 %>% select(State, Year, CensusRegion, CensusDivision, z_MassCult, z_MassEcon, Ideology, UnifiedRep, UnifiedRep_lead1, y = Binding_Score_RPSEERS) %>% mutate(IsSymbolic = 0)
)
stacked_su <- bind_rows(
  df_0016 %>% select(State, Year, CensusRegion, CensusDivision, z_MassCult, z_MassEcon, Ideology, UnifiedRep, UnifiedRep_lead1, y = Symbolic_Score) %>% mutate(IsSymbolic = 1),
  df_0016 %>% select(State, Year, CensusRegion, CensusDivision, z_MassCult, z_MassEcon, Ideology, UnifiedRep, UnifiedRep_lead1, y = Utility_Incentive_Score) %>% mutate(IsSymbolic = 0)
)

sts <- sort(unique(df_0016$State))
dd_loso_rows <- list()
for (sp_nm in c("State^IsSymbolic + Year^IsSymbolic",
                "State^IsSymbolic + CensusRegion^Year^IsSymbolic",
                "State^IsSymbolic + CensusDivision^Year^IsSymbolic",
                "State^IsSymbolic[Year] + Year^IsSymbolic")) {
  fml <- as.formula(paste0("y ~ (z_MassCult + z_MassEcon) * IsSymbolic | ", sp_nm))
  m0 <- feols(fml, data = stacked_2x2, vcov = ~State)
  w0 <- wald_diff(m0, "z_MassCult:IsSymbolic", "z_MassEcon:IsSymbolic")
  c0 <- coeftable(m0)["z_MassCult:IsSymbolic", ]
  loso_w <- lapply(sts, function(st) {
    m <- feols(fml, data = stacked_2x2 %>% filter(State != st), vcov = ~State)
    w <- wald_diff(m, "z_MassCult:IsSymbolic", "z_MassEcon:IsSymbolic")
    cm <- coeftable(m)["z_MassCult:IsSymbolic", ]
    tibble(st = st, dd = w["diff"], dd_p = w["p"], cult_sym = cm[1], cult_sym_p = cm[4])
  }) %>% bind_rows()
  dd_loso_rows[[length(dd_loso_rows)+1]] <- tibble(
    spec = sp_nm,
    cult_sym = c0[1], cult_sym_p = c0[4], cult_sym_loso_maxp = max(loso_w$cult_sym_p), cult_sym_pct05 = round(100*mean(loso_w$cult_sym_p < 0.05), 1),
    dd_est = w0["diff"], dd_se = w0["se"], dd_p = w0["p"],
    dd_loso_min = min(loso_w$dd), dd_loso_max = max(loso_w$dd),
    dd_loso_maxp = max(loso_w$dd_p), dd_worst_st = loso_w$st[which.max(loso_w$dd_p)],
    dd_pct05 = round(100*mean(loso_w$dd_p < 0.05), 1)
  )
}
dd_loso_df <- bind_rows(dd_loso_rows)
write.csv(dd_loso_df, file.path(out_dir, "hunt10_p3verify_2x2_loso.csv"), row.names = FALSE)
print(dd_loso_df)

# Check UnifiedRep x IsSymbolic (Symbolic vs Utility Incentive) across FE ladder + Lead1 + LOSO
cat("\n--- UnifiedRep x IsSymbolic (Symbolic vs Utility Incentives) ---\n")
for (sp_nm in c("State^IsSymbolic + Year^IsSymbolic",
                "State^IsSymbolic + CensusRegion^Year^IsSymbolic",
                "State^IsSymbolic[Year] + Year^IsSymbolic")) {
  m <- feols(as.formula(paste0("y ~ UnifiedRep * IsSymbolic | ", sp_nm)), data = stacked_su, vcov = ~State)
  ct <- coeftable(m)["UnifiedRep:IsSymbolic", ]
  mL <- feols(as.formula(paste0("y ~ (UnifiedRep + UnifiedRep_lead1) * IsSymbolic | ", sp_nm)), data = stacked_su, vcov = ~State)
  ctL <- coeftable(mL)["UnifiedRep_lead1:IsSymbolic", ]
  cat(sprintf("FE=%-45s | URep*Sym=%.3f(se=%.3f,p=%.4f) | LEAD1=%.3f(p=%.4f)\n",
              sp_nm, ct[1], ct[2], ct[4], ctL[1], ctL[4]))
}

# ==============================================================================
# CHECK 2: ANATOMY OF Dem_Skew_S (WHY IS IT SO STRONG?)
# ==============================================================================
cat("\n=== CHECK 2: ANATOMY OF Dem_Skew_S (MINORITY vs MAJORITY, LEVERAGE, DIVISION FE, LEAD2) ===\n")
# 2A. Split by SenateMajorityDem vs SenateMajorityRep
m_dsk_int <- feols(climate_irt ~ Dem_Skew_S * SenateMajorityDem + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State + CensusRegion^Year, data = df, vcov = ~State)
cat("Dem_Skew_S x SenateMajorityDem (S2 RegYr):\n")
print(coeftable(m_dsk_int)[c("Dem_Skew_S", "SenateMajorityDem", "Dem_Skew_S:SenateMajorityDem"), ])

# 2B. Separate subsamples: Dem Minority (SenateMajorityRep == 1) vs Dem Majority (SenateMajorityRep == 0)
m_dsk_min <- feols(climate_irt ~ Dem_Skew_S + sen_chamber + sen_rep + sen_dem | State + CensusRegion^Year, data = df %>% filter(SenateMajorityRep == 1), vcov = ~State)
m_dsk_maj <- feols(climate_irt ~ Dem_Skew_S + sen_chamber + sen_rep + sen_dem | State + CensusRegion^Year, data = df %>% filter(SenateMajorityRep == 0), vcov = ~State)
cat(sprintf("Dem MINORITY Senate (N=%d): b=%.3f (se=%.3f, p=%.4f)\n", nobs(m_dsk_min), coeftable(m_dsk_min)["Dem_Skew_S",1], coeftable(m_dsk_min)["Dem_Skew_S",2], coeftable(m_dsk_min)["Dem_Skew_S",4]))
cat(sprintf("Dem MAJORITY Senate (N=%d): b=%.3f (se=%.3f, p=%.4f)\n", nobs(m_dsk_maj), coeftable(m_dsk_maj)["Dem_Skew_S",1], coeftable(m_dsk_maj)["Dem_Skew_S",2], coeftable(m_dsk_maj)["Dem_Skew_S",4]))

# 2C. Division x Year FE + Lead2 placebo + Symbolic/Binding/RPS/EERS breakdown
for (y in c("climate_irt", "Symbolic_Score", "Binding_Score_RPSEERS", "RPS_binding", "EERS_target", "Utility_Incentive_Score", "Pol_MandateCount")) {
  m_div <- feols(as.formula(paste0(y, " ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State + CensusDivision^Year")), data = df, vcov = ~State)
  m_l2  <- feols(as.formula(paste0(y, " ~ Dem_Skew_S + Dem_Skew_S_lead2 + sen_chamber + sen_rep + sen_dem | State + CensusRegion^Year")), data = df, vcov = ~State)
  c1 <- coeftable(m_div)["Dem_Skew_S", ]
  c2 <- coeftable(m_l2)["Dem_Skew_S_lead2", ]
  cat(sprintf("%-24s | DivYr: b=%.3f(se=%.3f,p=%.4f) | LEAD2(S2): b=%.3f(p=%.4f)\n", y, c1[1], c1[2], c1[4], c2[1], c2[4]))
}

# 2D. Check correlation of Dem_Skew_S with caucus size / Year / DemSD / Ideology
cat("\nCorrelations with Dem_Skew_S (within-state demeaned):\n")
dsk_w <- df %>% group_by(State) %>%
  mutate(across(c(Dem_Skew_S, sen_dem, sen_dem_mean, sen_chamber, DemSD, s_diffs, SenateMajorityRep, mass_cult_con_est, mass_econ_con_est, climate_irt, Year),
                ~ .x - mean(.x, na.rm=T))) %>% ungroup()
print(round(cor(dsk_w$Dem_Skew_S, dsk_w %>% select(sen_dem, sen_dem_mean, sen_chamber, DemSD, s_diffs, SenateMajorityRep, mass_cult_con_est, mass_econ_con_est, climate_irt, Year), use = "pairwise.complete.obs"), 3))

# Inspect state-level contribution to Dem_Skew_S -> climate_irt (S2) via LOSO delta
m_dsk_full <- feols(climate_irt ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State + CensusRegion^Year, data = df, vcov = ~State)
b_full <- coef(m_dsk_full)["Dem_Skew_S"]
st_inf <- lapply(sort(unique(df$State)), function(st) {
  m <- feols(climate_irt ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State + CensusRegion^Year, data = df %>% filter(State != st), vcov = ~State)
  tibble(State = st, delta_b = b_full - coef(m)["Dem_Skew_S"], mean_skew = mean(df$Dem_Skew_S[df$State==st], na.rm=T),
         sd_skew = sd(df$Dem_Skew_S[df$State==st], na.rm=T), pct_SenRep = mean(df$SenateMajorityRep[df$State==st], na.rm=T))
}) %>% bind_rows() %>% arrange(desc(abs(delta_b)))
cat("\nTop 10 states by influence (delta_b) on Dem_Skew_S -> climate_irt:\n")
print(head(st_inf, 10))

# ==============================================================================
# CHECK 3: PILLAR 4A — WIND -> WAGES & CONSTRUCTION: AG/ETHANOL BOOM & LEAD PLACEBO!
# ==============================================================================
cat("\n=== CHECK 3: WIND -> WAGES & CONSTRUCTION (AG/ETHANOL BOOM + LEAD PLACEBOS + S3 TREND) ===\n")
df_no_shale <- df %>% filter(!(State %in% c("ND", "WY", "OK", "TX")))
df_no_plains <- df %>% filter(!(State %in% c("ND", "WY", "OK", "TX", "SD", "IA", "KS", "NE")))

w_specs <- list(
  list(name = "WindPC -> logComp (S2 + OilGas + Ethanol + Farm)", data = df,          fml = log_CompPerJob ~ Gen_Wind_MWh_pc + GDP_MiningOilGas_Share + Prod_Ethanol_pc + Emp_Farm_Share | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc"),
  list(name = "WindPC -> logComp (S2 + All + logGDPpc)",          data = df,          fml = log_CompPerJob ~ Gen_Wind_MWh_pc + GDP_MiningOilGas_Share + Prod_Ethanol_pc + Emp_Farm_Share + log_GDPpc | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc"),
  list(name = "WindPC -> logComp (LEAD1 Placebo, S2 + OilGas)",   data = df,          fml = log_CompPerJob ~ Gen_Wind_MWh_pc_lag1 + Gen_Wind_MWh_pc_lead1 + GDP_MiningOilGas_Share | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc_lead1"),
  list(name = "WindPC -> logComp (Drop 8 Plains/Shale, S2)",      data = df_no_plains,fml = log_CompPerJob ~ Gen_Wind_MWh_pc | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc"),
  list(name = "WindPC -> Construction (S2 + OilGas+Ethanol+Farm)",data = df,          fml = Comp_Construction_Share ~ Gen_Wind_MWh_pc + GDP_MiningOilGas_Share + Prod_Ethanol_pc + Emp_Farm_Share | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc"),
  list(name = "WindPC -> Construction (S3 Trend)",                data = df,          fml = Comp_Construction_Share ~ Gen_Wind_MWh_pc | State[Year] + Year, term = "Gen_Wind_MWh_pc"),
  list(name = "WindPC -> Construction (S3 Trend + OilGas)",       data = df,          fml = Comp_Construction_Share ~ Gen_Wind_MWh_pc + GDP_MiningOilGas_Share | State[Year] + Year, term = "Gen_Wind_MWh_pc"),
  list(name = "dWindPC -> Construction (S3 Trend)",               data = df,          fml = Comp_Construction_Share ~ d_Gen_Wind_MWh_pc | State[Year] + Year, term = "d_Gen_Wind_MWh_pc"),
  list(name = "LEAD1 WindPC -> Construction (S2 + OilGas)",       data = df,          fml = Comp_Construction_Share ~ Gen_Wind_MWh_pc_lag1 + Gen_Wind_MWh_pc_lead1 + GDP_MiningOilGas_Share | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc_lead1"),
  list(name = "LEAD1 dWindPC -> Construction (Drop Shale, S2)",   data = df_no_shale, fml = Comp_Construction_Share ~ d_Gen_Wind_MWh_pc + d_Gen_Wind_MWh_pc_lead1 | State + CensusRegion^Year, term = "d_Gen_Wind_MWh_pc_lead1"),
  list(name = "WindPC -> Construction (Drop 8 Plains/Shale, S2)", data = df_no_plains,fml = Comp_Construction_Share ~ Gen_Wind_MWh_pc | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc")
)
w_res <- lapply(w_specs, function(x) {
  m <- feols(x$fml, data = x$data, vcov = ~State)
  ct <- coeftable(m)[x$term, ]
  tibble(test = x$name, est = ct[1], se = ct[2], t = ct[3], p = ct[4], n = nobs(m))
}) %>% bind_rows()
write.csv(w_res, file.path(out_dir, "hunt10_p3verify_wind_confounds.csv"), row.names = FALSE)
print(w_res, n = 15)

# ==============================================================================
# CHECK 4: PILLAR 1B — UNIFIEDREP x BASE_UNIONS: DIVISION FE & SWITCHER ANATOMY
# ==============================================================================
cat("\n=== CHECK 4: UNIFIEDREP x BASE UNIONS (DIVISION FE + SWITCHING STATE ANATOMY) ===\n")
m_u_div <- feols(Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg +
                   UnifiedRep:z_Base_Ideology + UnifiedRep:z_Base_MassCult + UnifiedRep:z_Base_MfgGDP +
                   UnifiedRep:z_Base_CoalShare + UnifiedRep:z_Base_GovComp | State + CensusDivision^Year, data = df, vcov = ~State)
print(coeftable(m_u_div)[c("UnifiedRep:z_Base_Union_Public", "UnifiedRep:z_Base_Union_Mfg", "UnifiedRep:z_Base_Ideology", "UnifiedRep:z_Base_MassCult", "UnifiedRep:z_Base_MfgGDP"), ])

sw_urep <- df %>%
  filter(!is.na(UnifiedRep)) %>%
  group_by(State, CensusRegion) %>%
  summarise(n_URep = sum(UnifiedRep == 1), n_tot = n(),
            Base_Pub = first(Base_Union_Public), Base_Mfg = first(Base_Union_Mfg),
            Base_Ideo = first(Base_Ideology), .groups = "drop") %>%
  filter(n_URep > 0 & n_URep < n_tot) %>%
  arrange(desc(Base_Pub))
cat("\nStates switching UnifiedRep status (N =", nrow(sw_urep), "):\n")
print(as_tibble(sw_urep), n = 30)

cat("\n=== PASS 3 VERIFICATION COMPLETE ===\n")
