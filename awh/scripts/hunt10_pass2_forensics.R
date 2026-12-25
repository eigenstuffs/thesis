#!/usr/bin/env Rscript
# ==============================================================================
# AWH Wave-2 Hunter 10 - Pass 2: Ruthless Forensics, Placebos, Horse Races & LOSO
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
    log_Pop   = log(Pop_Thousands),
    log_CompPerJob = log(Comp_PerJob_USD),

    Base_Union_Public = mean(Union_Public[Year <= 2000], na.rm = TRUE),
    Base_Union_Private = mean(Union_Private[Year <= 2000], na.rm = TRUE),
    Base_Union_Mfg    = mean(Union_Manufacturing[Year <= 2000], na.rm = TRUE),
    Base_Union_Con    = mean(Union_Construction[Year <= 2000], na.rm = TRUE),
    Base_MfgGDP       = mean(GDP_Manufacturing_Share[Year <= 2000], na.rm = TRUE),
    Base_GovComp      = mean(Comp_Gov_Share[Year <= 2000], na.rm = TRUE),
    Base_MassCult     = mean(mass_cult_con_est[Year <= 2000], na.rm = TRUE),
    Base_MassEcon     = mean(mass_econ_con_est[Year <= 2000], na.rm = TRUE),

    # Leads & lags
    Union_Public_lag1  = lag(Union_Public, 1),
    Union_Public_lead1 = lead(Union_Public, 1),
    Union_Private_lead1 = lead(Union_Private, 1),
    Union_Mfg_lag1     = lag(Union_Manufacturing, 1),
    Union_Mfg_lead1    = lead(Union_Manufacturing, 1),
    Union_PubMinusPriv_lead1 = lead(Union_PubMinusPriv, 1),
    UnifiedRep_lead1   = lead(UnifiedRep, 1),
    UnifiedRep_lead2   = lead(UnifiedRep, 2),
    UnifiedDem_lead1   = lead(UnifiedDem, 1),

    mass_cult_lead1    = lead(mass_cult_con_est, 1),
    mass_cult_lead2    = lead(mass_cult_con_est, 2),
    mass_econ_lead1    = lead(mass_econ_con_est, 1),
    mass_econ_lead2    = lead(mass_econ_con_est, 2),
    Ideology_lead1     = lead(Ideology, 1),

    hou_chamber_lead1  = lead(hou_chamber, 1),
    sen_chamber_lead1  = lead(sen_chamber, 1),
    sen_chamber_lag2   = lag(sen_chamber, 2),
    HouseMajorityRep_lead1  = lead(HouseMajorityRep, 1),
    SenateMajorityRep_lead1 = lead(SenateMajorityRep, 1),
    Dem_Skew_S_lag1    = lag(Dem_Skew_S, 1),
    Dem_Skew_S_lead1   = lead(Dem_Skew_S, 1),
    Dem_Skew_S_lead2   = lead(Dem_Skew_S, 2),
    Rep_Skew_S_lead1   = lead(Rep_Skew_S, 1),

    d_Gen_Wind_MWh_pc       = Gen_Wind_MWh_pc - lag(Gen_Wind_MWh_pc, 1),
    d_Gen_Wind_MWh_pc_lead1 = lead(d_Gen_Wind_MWh_pc, 1),
    d_Gen_Wind_MWh_pc_lead2 = lead(d_Gen_Wind_MWh_pc, 2),
    Gen_Wind_MWh_pc_lead1   = lead(Gen_Wind_MWh_pc, 1),
    Gen_Solar_MWh_pc_lead1  = lead(Gen_Solar_MWh_pc, 1),
    Year_c                  = Year - 1998
  ) %>%
  ungroup() %>%
  mutate(
    z_cap     = zscore(climate_action_plan_21),
    z_ghgtarg = zscore(w_ghg_targets_21),
    z_rps     = zscore(RPS_binding),
    z_eers    = zscore(EERS_target),
    z_edec    = zscore(w4_electric_decoupling_21),
    z_gdec    = zscore(w4_gas_decoupling_21),
    z_netm    = zscore(netmeter_yearadopted_21),
    z_pbf     = zscore(environment_publicbenefit_funds_21),

    Symbolic_Score          = zscore((z_cap + z_ghgtarg) / 2),
    Binding_Score_RPSEERS   = zscore((z_rps + z_eers) / 2),
    Utility_Incentive_Score = zscore((z_edec + z_gdec + z_netm + z_pbf) / 4),
    climate_irt_z           = zscore(climate_irt),
    RPS_binding_z           = z_rps,
    EERS_target_z           = z_eers,

    z_MassCult      = zscore(mass_cult_con_est),
    z_MassEcon      = zscore(mass_econ_con_est),
    z_MassCult_lag1 = zscore(mass_cult_con_lag1),
    z_MassEcon_lag1 = zscore(mass_econ_con_lag1),
    z_MassCult_lead1= zscore(mass_cult_lead1),
    z_MassEcon_lead1= zscore(mass_econ_lead1),
    z_Ideology      = zscore(Ideology),
    z_Polarization  = zscore(Polarization),

    z_Base_Union_Public = zscore(Base_Union_Public),
    z_Base_Union_Mfg    = zscore(Base_Union_Mfg),
    z_Base_Union_Con    = zscore(Base_Union_Con),
    z_Base_Ideology     = zscore(Base_Ideology),
    z_Base_MassCult     = zscore(Base_MassCult),
    z_Base_MassEcon     = zscore(Base_MassEcon),
    z_Base_MfgGDP       = zscore(Base_MfgGDP),
    z_Base_CoalShare    = zscore(Base_CoalGen_Share),
    z_Base_GovComp      = zscore(Base_GovComp),

    ChamberRegime = factor(case_when(
      is.na(HouseMajorityRep) | is.na(SenateMajorityRep) ~ NA_character_,
      HouseMajorityRep == 0 & SenateMajorityRep == 0 ~ "BothDem",
      HouseMajorityRep == 1 & SenateMajorityRep == 0 ~ "HouseRep_SenDem",
      HouseMajorityRep == 0 & SenateMajorityRep == 1 ~ "HouseDem_SenRep",
      HouseMajorityRep == 1 & SenateMajorityRep == 1 ~ "BothRep"
    ), levels = c("BothDem", "HouseRep_SenDem", "HouseDem_SenRep", "BothRep"))
  ) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    Symbolic_lag1 = lag(Symbolic_Score, 1),
    Symbolic_lag2 = lag(Symbolic_Score, 2),
    Symbolic_lead1= lead(Symbolic_Score, 1),
    d_Symbolic    = Symbolic_Score - Symbolic_lag1,
    d_Symbolic_lag1 = lag(d_Symbolic, 1),
    Binding_lag1  = lag(Binding_Score_RPSEERS, 1),
    Binding_lag2  = lag(Binding_Score_RPSEERS, 2),
    Binding_lead1 = lead(Binding_Score_RPSEERS, 1),
    RPS_lag1      = lag(RPS_binding, 1),
    d_RPS         = RPS_binding - RPS_lag1,
    Util_lag1     = lag(Utility_Incentive_Score, 1),
    d_MassCult    = z_MassCult - lag(z_MassCult, 1),
    d_MassEcon    = z_MassEcon - lag(z_MassEcon, 1)
  ) %>%
  ungroup()

# Exact cluster-robust linear contrast test: b[t1] - b[t2] = 0
wald_diff <- function(mod, t1, t2) {
  b <- coef(mod)
  V <- vcov(mod)
  if (!(t1 %in% names(b)) || !(t2 %in% names(b))) return(c(diff = NA, se = NA, p = NA))
  d <- b[t1] - b[t2]
  se <- sqrt(V[t1, t1] + V[t2, t2] - 2 * V[t1, t2])
  df_deg <- degrees_freedom(mod, type = "t")
  p <- 2 * pt(-abs(d / se), df = df_deg)
  c(diff = as.numeric(d), se = as.numeric(se), p = as.numeric(p))
}

run_loso <- function(fml, data, term) {
  sts <- sort(unique(data$State))
  full_m <- feols(fml, data = data, vcov = ~State)
  ct0 <- coeftable(full_m)
  b0 <- ct0[term, 1]; se0 <- ct0[term, 2]; p0 <- ct0[term, 4]
  res <- lapply(sts, function(st) {
    m <- tryCatch(feols(fml, data = data %>% filter(State != st), vcov = ~State), error = function(e) NULL)
    if (is.null(m)) return(NULL)
    ct <- coeftable(m)
    if (!(term %in% rownames(ct))) return(NULL)
    tibble(dropped = st, est = ct[term, 1], se = ct[term, 2], p = ct[term, 4])
  }) %>% bind_rows()
  w_idx <- which.max(res$p)
  tibble(
    full_est = b0, full_se = se0, full_p = p0, n = nobs(full_m),
    loso_min = min(res$est), loso_max = max(res$est),
    loso_max_p = max(res$p), worst_st = res$dropped[w_idx],
    pct_p05 = round(100 * mean(res$p < 0.05), 1),
    pct_p10 = round(100 * mean(res$p < 0.10), 1),
    sign_flips = sum(sign(res$est) != sign(b0))
  )
}

# ==============================================================================
# FORENSICS 1: PILLAR 1 (LABOR SPLIT — DIRECT & UNIFIED-REP COALITION HORSE RACE)
# ==============================================================================
cat("\n==============================================================================\n")
cat("FORENSICS 1: LABOR SPLIT (DIRECT + UNIFIED-REP HORSE RACE + LOSO + PLACEBOS)\n")
cat("==============================================================================\n")

# 1A. Direct Union_Public vs Union_Private / Mfg across S1, S2, S3, S4 + Lead Placebo + LOSO
f1_direct_list <- list(
  list(name = "PubMinusPriv -> Symbolic (S1)",   fml = Symbolic_Score ~ Union_PubMinusPriv | State + Year, term = "Union_PubMinusPriv"),
  list(name = "PubMinusPriv -> Symbolic (S2)",   fml = Symbolic_Score ~ Union_PubMinusPriv | State + CensusRegion^Year, term = "Union_PubMinusPriv"),
  list(name = "PubMinusPriv -> Symbolic (S3)",   fml = Symbolic_Score ~ Union_PubMinusPriv | State[Year] + Year, term = "Union_PubMinusPriv"),
  list(name = "PubMinusPriv -> Symbolic (Ctrl)", fml = Symbolic_Score ~ Union_PubMinusPriv + Ideology + mass_cult_con_est + mass_econ_con_est + GDP_Manufacturing_Share + Comp_Gov_Share | State + CensusRegion^Year, term = "Union_PubMinusPriv"),
  list(name = "PubMinusPriv LEAD1 -> Symbolic",  fml = Symbolic_Score ~ Union_PubMinusPriv + Union_PubMinusPriv_lead1 | State + Year, term = "Union_PubMinusPriv_lead1"),
  list(name = "Union_Pub -> Symbolic (Joint S2)",fml = Symbolic_Score ~ Union_Public + Union_Private | State + CensusRegion^Year, term = "Union_Public"),
  list(name = "Union_Priv -> Symbolic (Joint S2)",fml = Symbolic_Score ~ Union_Public + Union_Private | State + CensusRegion^Year, term = "Union_Private"),
  list(name = "Union_Priv -> Symbolic (Joint S3)",fml = Symbolic_Score ~ Union_Public + Union_Private | State[Year] + Year, term = "Union_Private"),
  list(name = "PubMinusPriv -> Binding (S1)",    fml = Binding_Score_RPSEERS ~ Union_PubMinusPriv | State + Year, term = "Union_PubMinusPriv"),
  list(name = "PubMinusPriv -> Binding (S2)",    fml = Binding_Score_RPSEERS ~ Union_PubMinusPriv | State + CensusRegion^Year, term = "Union_PubMinusPriv"),
  list(name = "PubMinusPriv -> Binding (S3)",    fml = Binding_Score_RPSEERS ~ Union_PubMinusPriv | State[Year] + Year, term = "Union_PubMinusPriv")
)
f1a_tbl <- bind_rows(lapply(f1_direct_list, function(x) run_loso(x$fml, df, x$term) %>% mutate(test = x$name, .before = 1)))
print(f1a_tbl, n = 20)

# 1B. UnifiedRep x (Base_Union_Public vs Base_Union_Mfg) Horse Race!
cat("\n--- 1B. UnifiedRep x Baseline Unions: Horse Race with Base Ideology, MassCult, MfgGDP, CoalShare ---\n")
f1b_specs <- list(
  list(name = "URep x BasePub (NoHR S1)",    fml = Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Union_Con | State + Year, term = "UnifiedRep:z_Base_Union_Public"),
  list(name = "URep x BaseMfg (NoHR S1)",    fml = Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Union_Con | State + Year, term = "UnifiedRep:z_Base_Union_Mfg"),
  list(name = "URep x BasePub (NoHR S2)",    fml = Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Union_Con | State + CensusRegion^Year, term = "UnifiedRep:z_Base_Union_Public"),
  list(name = "URep x BaseMfg (NoHR S2)",    fml = Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Union_Con | State + CensusRegion^Year, term = "UnifiedRep:z_Base_Union_Mfg"),
  list(name = "URep x BasePub (NoHR S3)",    fml = Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Union_Con | State[Year] + Year, term = "UnifiedRep:z_Base_Union_Public"),
  list(name = "URep x BaseMfg (NoHR S3)",    fml = Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Union_Con | State[Year] + Year, term = "UnifiedRep:z_Base_Union_Mfg"),
  # Full Horse Race!
  list(name = "URep x BasePub (FullHR S1)",  fml = Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Ideology + UnifiedRep:z_Base_MassCult + UnifiedRep:z_Base_MfgGDP + UnifiedRep:z_Base_CoalShare + UnifiedRep:z_Base_GovComp | State + Year, term = "UnifiedRep:z_Base_Union_Public"),
  list(name = "URep x BaseMfg (FullHR S1)",  fml = Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Ideology + UnifiedRep:z_Base_MassCult + UnifiedRep:z_Base_MfgGDP + UnifiedRep:z_Base_CoalShare + UnifiedRep:z_Base_GovComp | State + Year, term = "UnifiedRep:z_Base_Union_Mfg"),
  list(name = "URep x BasePub (FullHR S2)",  fml = Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Ideology + UnifiedRep:z_Base_MassCult + UnifiedRep:z_Base_MfgGDP + UnifiedRep:z_Base_CoalShare + UnifiedRep:z_Base_GovComp | State + CensusRegion^Year, term = "UnifiedRep:z_Base_Union_Public"),
  list(name = "URep x BaseMfg (FullHR S2)",  fml = Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Ideology + UnifiedRep:z_Base_MassCult + UnifiedRep:z_Base_MfgGDP + UnifiedRep:z_Base_CoalShare + UnifiedRep:z_Base_GovComp | State + CensusRegion^Year, term = "UnifiedRep:z_Base_Union_Mfg"),
  list(name = "URep x BasePub (FullHR S3)",  fml = Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Ideology + UnifiedRep:z_Base_MassCult + UnifiedRep:z_Base_MfgGDP + UnifiedRep:z_Base_CoalShare + UnifiedRep:z_Base_GovComp | State[Year] + Year, term = "UnifiedRep:z_Base_Union_Public"),
  list(name = "URep x BaseMfg (FullHR S3)",  fml = Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Ideology + UnifiedRep:z_Base_MassCult + UnifiedRep:z_Base_MfgGDP + UnifiedRep:z_Base_CoalShare + UnifiedRep:z_Base_GovComp | State[Year] + Year, term = "UnifiedRep:z_Base_Union_Mfg"),
  # Lead placebo on UnifiedRep_lead1!
  list(name = "LEAD1 URep x BasePub (S2)",   fml = Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep_lead1 + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep_lead1:z_Base_Union_Public + UnifiedRep_lead1:z_Base_Union_Mfg | State + CensusRegion^Year, term = "UnifiedRep_lead1:z_Base_Union_Public"),
  list(name = "LEAD1 URep x BaseMfg (S2)",   fml = Binding_Score_RPSEERS ~ UnifiedRep + UnifiedRep_lead1 + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep_lead1:z_Base_Union_Public + UnifiedRep_lead1:z_Base_Union_Mfg | State + CensusRegion^Year, term = "UnifiedRep_lead1:z_Base_Union_Mfg"),
  # Same on RPS_binding & EERS_target (FullHR S2)
  list(name = "RPS: URep x BasePub (HR S2)", fml = RPS_binding ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Ideology + UnifiedRep:z_Base_MfgGDP + UnifiedRep:z_Base_CoalShare | State + CensusRegion^Year, term = "UnifiedRep:z_Base_Union_Public"),
  list(name = "RPS: URep x BaseMfg (HR S2)", fml = RPS_binding ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Ideology + UnifiedRep:z_Base_MfgGDP + UnifiedRep:z_Base_CoalShare | State + CensusRegion^Year, term = "UnifiedRep:z_Base_Union_Mfg"),
  list(name = "EERS: URep x BasePub (HR S2)",fml = EERS_target ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Ideology + UnifiedRep:z_Base_MfgGDP + UnifiedRep:z_Base_CoalShare | State + CensusRegion^Year, term = "UnifiedRep:z_Base_Union_Public"),
  list(name = "EERS: URep x BaseMfg (HR S2)",fml = EERS_target ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Ideology + UnifiedRep:z_Base_MfgGDP + UnifiedRep:z_Base_CoalShare | State + CensusRegion^Year, term = "UnifiedRep:z_Base_Union_Mfg")
)
f1b_tbl <- bind_rows(lapply(f1b_specs, function(x) run_loso(x$fml, df, x$term) %>% mutate(test = x$name, .before = 1)))
write.csv(bind_rows(f1a_tbl, f1b_tbl), file.path(out_dir, "hunt10_f1_labor_forensics.csv"), row.names = FALSE)
print(f1b_tbl, n = 25)

# ==============================================================================
# FORENSICS 2: PILLAR 2 (CULTURAL-SYMBOLIC vs ECONOMIC-BINDING + IRT AUDIT!)
# ==============================================================================
cat("\n==============================================================================\n")
cat("FORENSICS 2: SYMBOLIC (CULTURAL) vs BINDING (ECONOMIC) + IRT DISCRIMINATION AUDIT\n")
cat("==============================================================================\n")

df_0016 <- df %>% filter(Year >= 2000)

f2_specs <- list(
  # Cultural -> Symbolic across FE ladder
  list(name = "MassCult -> Symbolic (S1 TWFE)",     fml = Symbolic_Score ~ z_MassCult + z_MassEcon | State + Year, term = "z_MassCult"),
  list(name = "MassCult -> Symbolic (S2 RegYr)",    fml = Symbolic_Score ~ z_MassCult + z_MassEcon | State + CensusRegion^Year, term = "z_MassCult"),
  list(name = "MassCult -> Symbolic (S3 Trend)",    fml = Symbolic_Score ~ z_MassCult + z_MassEcon | State[Year] + Year, term = "z_MassCult"),
  list(name = "MassCult -> Symbolic (S4 DivYr)",    fml = Symbolic_Score ~ z_MassCult + z_MassEcon | State + CensusDivision^Year, term = "z_MassCult"),
  list(name = "MassCult -> Symbolic (S5 FullCtrl)", fml = Symbolic_Score ~ z_MassCult + z_MassEcon + z_Ideology + z_Polarization + log_GDPpc + GDP_Manufacturing_Share + GDP_MiningOilGas_Share + Union_Public + Union_Manufacturing | State + CensusRegion^Year, term = "z_MassCult"),
  # Economic -> Symbolic across FE ladder
  list(name = "MassEcon -> Symbolic (S1 TWFE)",     fml = Symbolic_Score ~ z_MassCult + z_MassEcon | State + Year, term = "z_MassEcon"),
  list(name = "MassEcon -> Symbolic (S2 RegYr)",    fml = Symbolic_Score ~ z_MassCult + z_MassEcon | State + CensusRegion^Year, term = "z_MassEcon"),
  list(name = "MassEcon -> Symbolic (S3 Trend)",    fml = Symbolic_Score ~ z_MassCult + z_MassEcon | State[Year] + Year, term = "z_MassEcon"),
  list(name = "MassEcon -> Symbolic (S4 DivYr)",    fml = Symbolic_Score ~ z_MassCult + z_MassEcon | State + CensusDivision^Year, term = "z_MassEcon"),
  # Cultural -> Binding_RPSEERS across FE ladder
  list(name = "MassCult -> Binding (S1 TWFE)",      fml = Binding_Score_RPSEERS ~ z_MassCult + z_MassEcon | State + Year, term = "z_MassCult"),
  list(name = "MassCult -> Binding (S2 RegYr)",     fml = Binding_Score_RPSEERS ~ z_MassCult + z_MassEcon | State + CensusRegion^Year, term = "z_MassCult"),
  list(name = "MassCult -> Binding (S3 Trend)",     fml = Binding_Score_RPSEERS ~ z_MassCult + z_MassEcon | State[Year] + Year, term = "z_MassCult"),
  list(name = "MassCult -> Binding (S4 DivYr)",     fml = Binding_Score_RPSEERS ~ z_MassCult + z_MassEcon | State + CensusDivision^Year, term = "z_MassCult"),
  # Economic -> Binding_RPSEERS across FE ladder
  list(name = "MassEcon -> Binding (S1 TWFE)",      fml = Binding_Score_RPSEERS ~ z_MassCult + z_MassEcon | State + Year, term = "z_MassEcon"),
  list(name = "MassEcon -> Binding (S2 RegYr)",     fml = Binding_Score_RPSEERS ~ z_MassCult + z_MassEcon | State + CensusRegion^Year, term = "z_MassEcon"),
  list(name = "MassEcon -> Binding (S3 Trend)",     fml = Binding_Score_RPSEERS ~ z_MassCult + z_MassEcon | State[Year] + Year, term = "z_MassEcon"),
  list(name = "MassEcon -> Binding (S4 DivYr)",     fml = Binding_Score_RPSEERS ~ z_MassCult + z_MassEcon | State + CensusDivision^Year, term = "z_MassEcon"),
  list(name = "MassEcon -> Binding (S5 FullCtrl)",  fml = Binding_Score_RPSEERS ~ z_MassCult + z_MassEcon + z_Ideology + z_Polarization + log_GDPpc + GDP_Manufacturing_Share + GDP_MiningOilGas_Share + Union_Public + Union_Manufacturing | State + CensusRegion^Year, term = "z_MassEcon"),
  # Economic -> RPS_binding & EERS_target separately across FE ladder
  list(name = "MassEcon -> RPS_z (S1 TWFE)",        fml = RPS_binding_z ~ z_MassCult + z_MassEcon | State + Year, term = "z_MassEcon"),
  list(name = "MassEcon -> RPS_z (S2 RegYr)",       fml = RPS_binding_z ~ z_MassCult + z_MassEcon | State + CensusRegion^Year, term = "z_MassEcon"),
  list(name = "MassEcon -> RPS_z (S3 Trend)",       fml = RPS_binding_z ~ z_MassCult + z_MassEcon | State[Year] + Year, term = "z_MassEcon"),
  list(name = "MassEcon -> RPS_z (S4 DivYr)",       fml = RPS_binding_z ~ z_MassCult + z_MassEcon | State + CensusDivision^Year, term = "z_MassEcon"),
  list(name = "MassEcon -> EERS_z (S1 TWFE)",       fml = EERS_target_z ~ z_MassCult + z_MassEcon | State + Year, term = "z_MassEcon"),
  list(name = "MassEcon -> EERS_z (S2 RegYr)",      fml = EERS_target_z ~ z_MassCult + z_MassEcon | State + CensusRegion^Year, term = "z_MassEcon"),
  list(name = "MassEcon -> EERS_z (S3 Trend)",      fml = EERS_target_z ~ z_MassCult + z_MassEcon | State[Year] + Year, term = "z_MassEcon"),
  # Compare with climate_irt_z
  list(name = "MassCult -> climate_irt_z (S1)",     fml = climate_irt_z ~ z_MassCult + z_MassEcon | State + Year, term = "z_MassCult"),
  list(name = "MassEcon -> climate_irt_z (S1)",     fml = climate_irt_z ~ z_MassCult + z_MassEcon | State + Year, term = "z_MassEcon"),
  list(name = "MassCult -> climate_irt_z (S2)",     fml = climate_irt_z ~ z_MassCult + z_MassEcon | State + CensusRegion^Year, term = "z_MassCult"),
  list(name = "MassEcon -> climate_irt_z (S2)",     fml = climate_irt_z ~ z_MassCult + z_MassEcon | State + CensusRegion^Year, term = "z_MassEcon"),
  list(name = "MassCult -> climate_irt_z (S3)",     fml = climate_irt_z ~ z_MassCult + z_MassEcon | State[Year] + Year, term = "z_MassCult"),
  list(name = "MassEcon -> climate_irt_z (S3)",     fml = climate_irt_z ~ z_MassCult + z_MassEcon | State[Year] + Year, term = "z_MassEcon"),
  # Lagged & Lead placebos (MassEcon_lag1 + MassEcon_lead1)
  list(name = "LAG1 MassEcon -> Binding (S2)",      fml = Binding_Score_RPSEERS ~ z_MassCult_lag1 + z_MassEcon_lag1 | State + CensusRegion^Year, term = "z_MassEcon_lag1"),
  list(name = "LEAD1 MassEcon -> Binding (S2)",     fml = Binding_Score_RPSEERS ~ z_MassEcon_lag1 + z_MassEcon_lead1 | State + CensusRegion^Year, term = "z_MassEcon_lead1"),
  list(name = "LAG1 MassCult -> Symbolic (S2)",     fml = Symbolic_Score ~ z_MassCult_lag1 + z_MassEcon_lag1 | State + CensusRegion^Year, term = "z_MassCult_lag1"),
  list(name = "LEAD1 MassCult -> Symbolic (S2)",    fml = Symbolic_Score ~ z_MassCult_lag1 + z_MassCult_lead1 | State + CensusRegion^Year, term = "z_MassCult_lead1")
)
f2_tbl <- bind_rows(lapply(f2_specs, function(x) run_loso(x$fml, df_0016, x$term) %>% mutate(test = x$name, .before = 1)))
write.csv(f2_tbl, file.path(out_dir, "hunt10_f2_symbolic_binding_loso.csv"), row.names = FALSE)
print(f2_tbl, n = 40)

# Formal Double-Difference Stacked Test: (MassCult vs MassEcon) x (Symbolic vs Binding_RPSEERS)
stacked_2x2 <- bind_rows(
  df_0016 %>% select(State, Year, CensusRegion, CensusDivision, z_MassCult, z_MassEcon, z_Ideology, y = Symbolic_Score) %>% mutate(IsSymbolic = 1),
  df_0016 %>% select(State, Year, CensusRegion, CensusDivision, z_MassCult, z_MassEcon, z_Ideology, y = Binding_Score_RPSEERS) %>% mutate(IsSymbolic = 0)
)
cat("\n--- 2x2 Stacked Wedge (Joint MassCult + MassEcon on Symbolic vs Binding) ---\n")
for (sp_nm in c("State^IsSymbolic + Year^IsSymbolic", "State^IsSymbolic + CensusRegion^Year^IsSymbolic", "State^IsSymbolic[Year] + Year^IsSymbolic")) {
  m_st <- feols(as.formula(paste0("y ~ (z_MassCult + z_MassEcon) * IsSymbolic | ", sp_nm)), data = stacked_2x2, vcov = ~State)
  wd <- wald_diff(m_st, "z_MassCult:IsSymbolic", "z_MassEcon:IsSymbolic")
  ct <- coeftable(m_st)
  cat(sprintf("FE=%s | Cult*Sym=%.3f(p=%.4f) | Econ*Sym=%.3f(p=%.4f) | DoubleDiff(Cult-Econ)*Sym=%.3f (se=%.3f, p=%.4f)\n",
              sp_nm, ct["z_MassCult:IsSymbolic",1], ct["z_MassCult:IsSymbolic",4],
              ct["z_MassEcon:IsSymbolic",1], ct["z_MassEcon:IsSymbolic",4], wd["diff"], wd["se"], wd["p"]))
}

# Item-level IRT Discrimination vs (MassCult vs MassEcon) Loading Audit!
cat("\n--- Item-Level IRT Discrimination vs Cultural/Economic Responsiveness ---\n")
disc <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication/policy_index_outputs/state_climate_policy_liberalism_discrimination.RDS") %>%
  ungroup() %>% mutate(ITEM = as.character(ITEM))

# Map panel columns to IRT item names
item_map <- tibble(
  col = c("climate_action_plan_21", "w_ghg_targets_21", "w4_environment_state_rps_21",
          "environment_ca_car_emissions_standards_21", "w4_electric_decoupling_21",
          "w4_gas_decoupling_21", "community_solar", "environment_ghg_cap_21",
          "netmeter_yearadopted_21", "environment_publicbenefit_funds_21",
          "w_low_income_ee_21", "ghg_standards_21", "EERS_target",
          "w_environment_solar_taxcredit_21", "RPS_binding"),
  ITEM = c("climate_action_plan_21", "w_ghg_targets_21", "w4_environment_state_rps_21",
           "environment_CA_car_emissions_standards_21", "w4_electric_decoupling_21",
           "w4_gas_decoupling_21", "community_solar", "environment_ghg_cap_21",
           "netmeter_yearadopted_21", "environment_publicbenefit_funds_21",
           "w_low_income_ee_21", "ghg_standards_21", "x_eers",
           "w_Environment_Solar_TaxCredit_21", "x_RPS_targets_bindingonly")
) %>% left_join(disc %>% select(ITEM, irt_disc = est), by = "ITEM")

item_rows <- list()
for (i in seq_len(nrow(item_map))) {
  col_nm <- item_map$col[i]
  if (!(col_nm %in% names(df_0016))) next
  tmp <- df_0016 %>% mutate(y_z = zscore(.data[[col_nm]]))
  m1 <- feols(y_z ~ z_MassCult + z_MassEcon | State + Year, data = tmp, vcov = ~State)
  m2 <- feols(y_z ~ z_MassCult + z_MassEcon | State + CensusRegion^Year, data = tmp, vcov = ~State)
  c1 <- coeftable(m1); c2 <- coeftable(m2)
  item_rows[[i]] <- tibble(
    col = col_nm, irt_disc = item_map$irt_disc[i], n = nobs(m1),
    b_cult_TWFE = c1["z_MassCult", 1], p_cult_TWFE = c1["z_MassCult", 4],
    b_econ_TWFE = c1["z_MassEcon", 1], p_econ_TWFE = c1["z_MassEcon", 4],
    b_cult_RegYr = c2["z_MassCult", 1], p_cult_RegYr = c2["z_MassCult", 4],
    b_econ_RegYr = c2["z_MassEcon", 1], p_econ_RegYr = c2["z_MassEcon", 4],
    cult_minus_econ_RegYr = abs(c2["z_MassCult", 1]) - abs(c2["z_MassEcon", 1])
  )
}
item_tbl <- bind_rows(item_rows) %>% arrange(desc(irt_disc))
write.csv(item_tbl, file.path(out_dir, "hunt10_f2_item_irt_vs_cult_econ.csv"), row.names = FALSE)
print(item_tbl %>% mutate(across(where(is.numeric), ~round(., 3))), n = 20)
cat("Cor(irt_disc, b_cult_RegYr):", round(cor(item_tbl$irt_disc, item_tbl$b_cult_RegYr, use="complete.obs"), 3),
    "| Cor(irt_disc, b_econ_RegYr):", round(cor(item_tbl$irt_disc, item_tbl$b_econ_RegYr, use="complete.obs"), 3),
    "| Cor(irt_disc, |b_cult|-|b_econ| RegYr):", round(cor(item_tbl$irt_disc, item_tbl$cult_minus_econ_RegYr, use="complete.obs"), 3), "\n")

# Sequencing forensics: SymL1 -> RPS (S1, S2, S3, d_RPS, Lead Placebo, LOSO)
cat("\n--- Pillar 2C Sequencing Forensics (Sym -> RPS vs RPS -> Sym, S3 Trend + Lead Placebo + LOSO) ---\n")
f2_seq_specs <- list(
  list(name = "SymL1 -> RPS (LDV S1)",        fml = RPS_binding ~ Symbolic_lag1 + RPS_lag1 + Ideology | State + Year, term = "Symbolic_lag1"),
  list(name = "SymL1 -> RPS (LDV S2)",        fml = RPS_binding ~ Symbolic_lag1 + RPS_lag1 + Ideology | State + CensusRegion^Year, term = "Symbolic_lag1"),
  list(name = "SymL1 -> RPS (LDV S3 Trend)",  fml = RPS_binding ~ Symbolic_lag1 + RPS_lag1 + Ideology | State[Year] + Year, term = "Symbolic_lag1"),
  list(name = "SymL1 -> d_RPS (S1)",          fml = d_RPS ~ Symbolic_lag1 + Ideology | State + Year, term = "Symbolic_lag1"),
  list(name = "SymL1 -> d_RPS (S2)",          fml = d_RPS ~ Symbolic_lag1 + Ideology | State + CensusRegion^Year, term = "Symbolic_lag1"),
  list(name = "SymL1 -> d_RPS (S3 Trend)",    fml = d_RPS ~ Symbolic_lag1 + Ideology | State[Year] + Year, term = "Symbolic_lag1"),
  list(name = "LEAD1 Sym -> d_RPS (Placebo)", fml = d_RPS ~ Symbolic_lag1 + Symbolic_lead1 + Ideology | State + CensusRegion^Year, term = "Symbolic_lead1"),
  list(name = "d_SymL1 -> d_RPS (FD S2)",     fml = d_RPS ~ d_Symbolic_lag1 + Ideology | State + CensusRegion^Year, term = "d_Symbolic_lag1"),
  list(name = "RPSL1 -> Sym (LDV S2)",        fml = Symbolic_Score ~ RPS_lag1 + Symbolic_lag1 + Ideology | State + CensusRegion^Year, term = "RPS_lag1"),
  list(name = "RPSL1 -> Sym (LDV S3 Trend)",  fml = Symbolic_Score ~ RPS_lag1 + Symbolic_lag1 + Ideology | State[Year] + Year, term = "RPS_lag1"),
  list(name = "RPSL1 -> d_Sym (S2)",          fml = d_Symbolic ~ RPS_lag1 + Ideology | State + CensusRegion^Year, term = "RPS_lag1")
)
f2_seq_tbl <- bind_rows(lapply(f2_seq_specs, function(x) run_loso(x$fml, df, x$term) %>% mutate(test = x$name, .before = 1)))
write.csv(f2_seq_tbl, file.path(out_dir, "hunt10_f2_sequencing_loso.csv"), row.names = FALSE)
print(f2_seq_tbl, n = 15)

# ==============================================================================
# FORENSICS 3: PILLAR 3 (HOUSE vs SENATE ASYMMETRY & Dem_Skew_S ANATOMY)
# ==============================================================================
cat("\n==============================================================================\n")
cat("FORENSICS 3: HOUSE VS. SENATE ASYMMETRY & Dem_Skew_S ANATOMY\n")
cat("==============================================================================\n")

# 3A. Exact Wald tests for House vs Senate
cat("--- 3A. Exact Cluster-Robust Wald Tests: House vs Senate ---\n")
for (y in c("climate_irt", "Symbolic_Score", "Binding_Score_RPSEERS", "RPS_binding", "Pol_MandateCount")) {
  for (sp in c("State + Year", "State + CensusRegion^Year", "State[Year] + Year")) {
    m_med <- feols(as.formula(paste0(y, " ~ hou_chamber + sen_chamber | ", sp)), data = df, vcov = ~State)
    w_med <- wald_diff(m_med, "hou_chamber", "sen_chamber")
    m_maj <- feols(as.formula(paste0(y, " ~ HouseMajorityRep + SenateMajorityRep | ", sp)), data = df, vcov = ~State)
    w_maj <- wald_diff(m_maj, "HouseMajorityRep", "SenateMajorityRep")
    cat(sprintf("%-22s | %-25s | Med(H=%.3f, S=%.3f, diff_p=%.4f) | Maj(H=%.3f, S=%.3f, diff_p=%.4f)\n",
                y, sp, coef(m_med)["hou_chamber"], coef(m_med)["sen_chamber"], w_med["p"],
                coef(m_maj)["HouseMajorityRep"], coef(m_maj)["SenateMajorityRep"], w_maj["p"]))
  }
}

# Check staggered Senate lag hypothesis + House lead placebo + LOSO
f3a_specs <- list(
  list(name = "hou_chamber -> climate_irt (S1)",   fml = climate_irt ~ hou_chamber + sen_chamber | State + Year, term = "hou_chamber"),
  list(name = "hou_chamber -> climate_irt (S2)",   fml = climate_irt ~ hou_chamber + sen_chamber | State + CensusRegion^Year, term = "hou_chamber"),
  list(name = "hou_chamber -> climate_irt (S3)",   fml = climate_irt ~ hou_chamber + sen_chamber | State[Year] + Year, term = "hou_chamber"),
  list(name = "hou_chamber + sen_lag2 (S1)",       fml = climate_irt ~ hou_chamber + sen_chamber + sen_chamber_lag2 | State + Year, term = "sen_chamber_lag2"),
  list(name = "LEAD1 hou_chamber -> irt (S1)",     fml = climate_irt ~ hou_chamber + hou_chamber_lead1 + sen_chamber | State + Year, term = "hou_chamber_lead1"),
  list(name = "HouseMajRep -> climate_irt (S1)",   fml = climate_irt ~ HouseMajorityRep + SenateMajorityRep | State + Year, term = "HouseMajorityRep"),
  list(name = "HouseMajRep -> climate_irt (S2)",   fml = climate_irt ~ HouseMajorityRep + SenateMajorityRep | State + CensusRegion^Year, term = "HouseMajorityRep"),
  list(name = "hou_chamber -> Symbolic (S2)",      fml = Symbolic_Score ~ hou_chamber + sen_chamber | State + CensusRegion^Year, term = "hou_chamber"),
  list(name = "hou_chamber -> Symbolic (S3)",      fml = Symbolic_Score ~ hou_chamber + sen_chamber | State[Year] + Year, term = "hou_chamber")
)
f3a_tbl <- bind_rows(lapply(f3a_specs, function(x) run_loso(x$fml, df, x$term) %>% mutate(test = x$name, .before = 1)))
print(f3a_tbl, n = 15)

# 3B. Dem_Skew_S Anatomy (Mean vs Median decomposition, S3 Trend, Lead Placebo, Controls, LOSO!)
cat("\n--- 3B. Dem_Skew_S Anatomy & Stress Tests ---\n")
f3b_specs <- list(
  list(name = "Dem_Skew_S -> climate_irt (S1)",     fml = climate_irt ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State + Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S -> climate_irt (S2)",     fml = climate_irt ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State + CensusRegion^Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S -> climate_irt (S3)",     fml = climate_irt ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State[Year] + Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S -> irt (NoCtrls S1)",     fml = climate_irt ~ Dem_Skew_S | State + Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S -> irt (NoCtrls S2)",     fml = climate_irt ~ Dem_Skew_S | State + CensusRegion^Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S -> irt (+DemSD+Mass S2)", fml = climate_irt ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem + DemSD + sen_chamber_error + mass_cult_con_est + mass_econ_con_est | State + CensusRegion^Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S_lag1 -> irt (S2)",        fml = climate_irt ~ Dem_Skew_S_lag1 + sen_chamber_lag1 + sen_dem | State + CensusRegion^Year, term = "Dem_Skew_S_lag1"),
  list(name = "LEAD1 Dem_Skew_S -> irt (S2)",       fml = climate_irt ~ Dem_Skew_S + Dem_Skew_S_lead1 + sen_chamber + sen_rep + sen_dem | State + CensusRegion^Year, term = "Dem_Skew_S_lead1"),
  list(name = "Dem_Skew_S -> Pol_Mandate (S2)",     fml = Pol_MandateCount ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State + CensusRegion^Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S -> Pol_Mandate (S3)",     fml = Pol_MandateCount ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State[Year] + Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S -> Utility_Inc (S2)",     fml = Utility_Incentive_Score ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State + CensusRegion^Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S -> Utility_Inc (S3)",     fml = Utility_Incentive_Score ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State[Year] + Year, term = "Dem_Skew_S"),
  # Direct Mean vs Median comparison
  list(name = "sen_dem_mean ALONE -> irt (S2)",     fml = climate_irt ~ sen_dem_mean + sen_chamber + sen_rep | State + CensusRegion^Year, term = "sen_dem_mean"),
  list(name = "sen_dem MEDIAN ALONE -> irt (S2)",   fml = climate_irt ~ sen_dem + sen_chamber + sen_rep | State + CensusRegion^Year, term = "sen_dem"),
  list(name = "BOTH: sen_dem_mean -> irt (S2)",     fml = climate_irt ~ sen_dem_mean + sen_dem + sen_chamber + sen_rep | State + CensusRegion^Year, term = "sen_dem_mean"),
  list(name = "BOTH: sen_dem MEDIAN -> irt (S2)",   fml = climate_irt ~ sen_dem_mean + sen_dem + sen_chamber + sen_rep | State + CensusRegion^Year, term = "sen_dem")
)
f3b_tbl <- bind_rows(lapply(f3b_specs, function(x) run_loso(x$fml, df, x$term) %>% mutate(test = x$name, .before = 1)))
write.csv(bind_rows(f3a_tbl, f3b_tbl), file.path(out_dir, "hunt10_f3_shormccarty_loso.csv"), row.names = FALSE)
print(f3b_tbl, n = 20)

# Inspect which states have the largest within-state SD in Dem_Skew_S
cat("\nTop 10 states by within-state SD of Dem_Skew_S:\n")
print(df %>% group_by(State) %>% summarise(sd_skew = sd(Dem_Skew_S, na.rm=T), min_s = min(Dem_Skew_S, na.rm=T), max_s = max(Dem_Skew_S, na.rm=T), d_irt = max(climate_irt, na.rm=T)-min(climate_irt, na.rm=T)) %>% arrange(desc(sd_skew)) %>% head(10))

# ==============================================================================
# FORENSICS 4: PILLAR 4 (BAKKEN SHALE CONFOUND CHECK & NREL TRANSMISSION)
# ==============================================================================
cat("\n==============================================================================\n")
cat("FORENSICS 4: LABOR REALLOCATION (BAKKEN CHECK!) & NREL TRANSMISSION\n")
cat("==============================================================================\n")

df_no_shale <- df %>% filter(!(State %in% c("ND", "WY", "OK", "TX")))
df_no_nvca  <- df %>% filter(!(State %in% c("NV", "CA")))

f4a_specs <- list(
  list(name = "WindPC -> logCompPerJob (S2)",           data = df,          fml = log_CompPerJob ~ Gen_Wind_MWh_pc | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc"),
  list(name = "WindPC -> logCompPerJob (S3 Trend)",     data = df,          fml = log_CompPerJob ~ Gen_Wind_MWh_pc | State[Year] + Year, term = "Gen_Wind_MWh_pc"),
  list(name = "WindPC -> logComp (+OilGasCtrl S2)",     data = df,          fml = log_CompPerJob ~ Gen_Wind_MWh_pc + GDP_MiningOilGas_Share + log_GDPpc | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc"),
  list(name = "WindPC -> logComp (Drop ND/WY/OK/TX)",   data = df_no_shale, fml = log_CompPerJob ~ Gen_Wind_MWh_pc | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc"),
  list(name = "dWindPC -> HeavyCivil (S2)",             data = df,          fml = Comp_HeavyCivil_Share ~ d_Gen_Wind_MWh_pc | State + CensusRegion^Year, term = "d_Gen_Wind_MWh_pc"),
  list(name = "dWindPC -> HeavyCivil (S3 Trend)",       data = df,          fml = Comp_HeavyCivil_Share ~ d_Gen_Wind_MWh_pc | State[Year] + Year, term = "d_Gen_Wind_MWh_pc"),
  list(name = "dWindPC -> HeavyCivil (+OilGasCtrl S2)", data = df,          fml = Comp_HeavyCivil_Share ~ d_Gen_Wind_MWh_pc + GDP_MiningOilGas_Share + Comp_Mining_Share | State + CensusRegion^Year, term = "d_Gen_Wind_MWh_pc"),
  list(name = "dWindPC -> HeavyCivil (Drop Shale S2)",  data = df_no_shale, fml = Comp_HeavyCivil_Share ~ d_Gen_Wind_MWh_pc | State + CensusRegion^Year, term = "d_Gen_Wind_MWh_pc"),
  list(name = "LEAD1 dWindPC -> HeavyCivil (S2)",       data = df,          fml = Comp_HeavyCivil_Share ~ d_Gen_Wind_MWh_pc + d_Gen_Wind_MWh_pc_lead1 | State + CensusRegion^Year, term = "d_Gen_Wind_MWh_pc_lead1"),
  list(name = "WindPC -> Construction (S2)",            data = df,          fml = Comp_Construction_Share ~ Gen_Wind_MWh_pc | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc"),
  list(name = "WindPC -> Construction (+OilGas S2)",    data = df,          fml = Comp_Construction_Share ~ Gen_Wind_MWh_pc + GDP_MiningOilGas_Share + Comp_Mining_Share | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc"),
  list(name = "WindPC -> Construction (Drop Shale)",    data = df_no_shale, fml = Comp_Construction_Share ~ Gen_Wind_MWh_pc | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc"),
  list(name = "dWindPC -> Construction (Drop Shale)",   data = df_no_shale, fml = Comp_Construction_Share ~ d_Gen_Wind_MWh_pc | State + CensusRegion^Year, term = "d_Gen_Wind_MWh_pc"),
  list(name = "SolarPC -> Construction (All S2)",       data = df,          fml = Comp_Construction_Share ~ Gen_Solar_MWh_pc | State + CensusRegion^Year, term = "Gen_Solar_MWh_pc"),
  list(name = "SolarPC -> Construction (Drop NV/CA)",   data = df_no_nvca,  fml = Comp_Construction_Share ~ Gen_Solar_MWh_pc | State + CensusRegion^Year, term = "Gen_Solar_MWh_pc"),
  list(name = "SolarPC -> HeavyCivil (Drop NV/CA)",     data = df_no_nvca,  fml = Comp_HeavyCivil_Share ~ Gen_Solar_MWh_pc | State + CensusRegion^Year, term = "Gen_Solar_MWh_pc")
)
f4a_tbl <- bind_rows(lapply(f4a_specs, function(x) run_loso(x$fml, x$data, x$term) %>% mutate(test = x$name, .before = 1)))
write.csv(f4a_tbl, file.path(out_dir, "hunt10_f4a_reallocation_forensics.csv"), row.names = FALSE)
print(f4a_tbl, n = 20)

# 4B. NREL Transmission check controlling for land/capacity & within high-wind states (CF >= 0.38)
cat("\n--- 4B. NREL Transmission Bottleneck Audit (Controlling for WindCapMW & Within High-Wind States) ---\n")
df_16 <- df %>% filter(Year == 2016, !is.na(NREL_Wind_MeanDistTrans_km)) %>%
  mutate(z_CF = zscore(NREL_Wind_MeanCF), z_Dist = zscore(NREL_Wind_MeanDistTrans_km),
         z_logDist = zscore(log(NREL_Wind_MeanDistTrans_km)), z_Cap = zscore(log(NREL_Wind_CapMW)),
         z_Pop = zscore(log(Pop_Thousands)))

m_n1 <- feols(Gen_Wind_Share ~ z_CF * z_Dist + z_Cap + z_Pop + RPS_binding + UtilityDereg, data = df_16, vcov = "hetero")
m_n2 <- feols(Gen_Wind_Share ~ z_CF * z_logDist + z_Cap + z_Pop + RPS_binding + UtilityDereg, data = df_16, vcov = "hetero")
df_hw <- df_16 %>% filter(NREL_Wind_MeanCF >= 0.38)
m_n3 <- feols(Gen_Wind_Share ~ NREL_Wind_MeanCF + log(NREL_Wind_MeanDistTrans_km) + log(NREL_Wind_CapMW) + RPS_binding, data = df_hw, vcov = "hetero")
m_n4 <- feols(Gen_Wind_MWh_pc ~ NREL_Wind_MeanCF + log(NREL_Wind_MeanDistTrans_km) + log(NREL_Wind_CapMW) + RPS_binding, data = df_hw, vcov = "hetero")

cat("All 39 states (with CapMW + Pop + RPS + Dereg):\n")
print(coeftable(m_n1))
cat("\nAll 39 states (log DistTrans):\n")
print(coeftable(m_n2))
cat("\nHigh-Wind States Only (CF >= 0.38, N =", nrow(df_hw), "):\n")
print(coeftable(m_n3))
print(coeftable(m_n4))

cat("\n=== PASS 2 FORENSICS COMPLETE ===\n")
