#!/usr/bin/env Rscript
# ==============================================================================
# AWH Wave-2 Hunter 10:
# Labor Coalitions, Symbolic vs. Binding Climate Policy, Legislative Architecture,
# Green-vs-Brown Labor Reallocation & NREL Transmission Bottlenecks
# STRICT DISCOVERY SAMPLE ONLY: in_discovery == TRUE (40 states, 1998-2016, N=760)
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(fixest)
  library(car)
})

options(scipen = 999, width = 180)
setFixest_notes(FALSE)

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/outputs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# ------------------------------------------------------------------------------
# 0. LOAD & STRICTLY LOCK TO DISCOVERY SAMPLE
# ------------------------------------------------------------------------------
df_raw <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds")
df <- df_raw %>% filter(in_discovery == TRUE)
rm(df_raw)

stopifnot(
  nrow(df) == 760,
  n_distinct(df$State) == 40,
  all(df$in_discovery == TRUE),
  all(df$Year >= 1998 & df$Year <= 2016),
  !any(df$holdout_state == TRUE, na.rm = TRUE)
)
cat("LOCKED DISCOVERY PANEL VERIFIED: N =", nrow(df), "| States =", n_distinct(df$State), "| Years = 1998-2016\n")

# Helper: z-score within discovery sample
zscore <- function(x) {
  s <- sd(x, na.rm = TRUE)
  if (is.na(s) || s == 0) return(rep(NA_real_, length(x)))
  (x - mean(x, na.rm = TRUE)) / s
}

# Build derived variables cleanly within discovery panel ONLY
df <- df %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    # Macro controls
    log_GDPpc = log(RealGDP_M2012USD / Pop_Thousands),
    log_Pop   = log(Pop_Thousands),
    log_CompPerJob = log(Comp_PerJob_USD),

    # Union lags & leads
    Union_Public_lag1        = lag(Union_Public, 1),
    Union_Public_lag2        = lag(Union_Public, 2),
    Union_Public_lead1       = lead(Union_Public, 1),
    Union_Private_lag1       = lag(Union_Private, 1),
    Union_Private_lead1      = lead(Union_Private, 1),
    Union_Manufacturing_lag1 = lag(Union_Manufacturing, 1),
    Union_Manufacturing_lag2 = lag(Union_Manufacturing, 2),
    Union_Manufacturing_lead1= lead(Union_Manufacturing, 1),
    Union_Construction_lag1  = lag(Union_Construction, 1),
    Union_Construction_lead1 = lead(Union_Construction, 1),
    Union_PubMinusPriv_lag1  = lag(Union_PubMinusPriv, 1),
    Union_PubMinusPriv_lead1 = lead(Union_PubMinusPriv, 1),

    # Predetermined 1998-2000 state baselines (strictly early-period, no leakage)
    Base_Union_Public = mean(Union_Public[Year <= 2000], na.rm = TRUE),
    Base_Union_Private = mean(Union_Private[Year <= 2000], na.rm = TRUE),
    Base_Union_Mfg    = mean(Union_Manufacturing[Year <= 2000], na.rm = TRUE),
    Base_Union_Con    = mean(Union_Construction[Year <= 2000], na.rm = TRUE),
    Base_Union_PubMinusPriv = mean(Union_PubMinusPriv[Year <= 2000], na.rm = TRUE),
    Base_MfgGDP       = mean(GDP_Manufacturing_Share[Year <= 2000], na.rm = TRUE),
    Base_GovComp      = mean(Comp_Gov_Share[Year <= 2000], na.rm = TRUE),
    Base_MassCult     = mean(mass_cult_con_est[Year <= 2000], na.rm = TRUE),

    # Chamber split indicators
    HouseMajorityDem  = 1 - HouseMajorityRep,
    SenateMajorityDem = 1 - SenateMajorityRep,
    Split_HRep_SDem   = as.numeric(HouseMajorityRep == 1 & SenateMajorityRep == 0),
    Split_HDem_SRep   = as.numeric(HouseMajorityRep == 0 & SenateMajorityRep == 1),
    ChamberRegime     = factor(case_when(
      is.na(HouseMajorityRep) | is.na(SenateMajorityRep) ~ NA_character_,
      HouseMajorityRep == 0 & SenateMajorityRep == 0 ~ "BothDem",
      HouseMajorityRep == 1 & SenateMajorityRep == 0 ~ "HouseRep_SenDem",
      HouseMajorityRep == 0 & SenateMajorityRep == 1 ~ "HouseDem_SenRep",
      HouseMajorityRep == 1 & SenateMajorityRep == 1 ~ "BothRep"
    ), levels = c("BothDem", "HouseRep_SenDem", "HouseDem_SenRep", "BothRep")),

    # Leads & lags of Shor-McCarty
    hou_chamber_lead1 = lead(hou_chamber, 1),
    sen_chamber_lead1 = lead(sen_chamber, 1),
    HouseMajorityRep_lag1  = lag(HouseMajorityRep, 1),
    SenateMajorityRep_lag1 = lag(SenateMajorityRep, 1),
    HouseMajorityRep_lead1  = lead(HouseMajorityRep, 1),
    SenateMajorityRep_lead1 = lead(SenateMajorityRep, 1),
    Rep_Skew_S_lag1   = lag(Rep_Skew_S, 1),
    Dem_Skew_S_lag1   = lag(Dem_Skew_S, 1),
    Rep_Skew_H_lead1  = lead(Rep_Skew_H, 1),
    Dem_Skew_H_lead1  = lead(Dem_Skew_H, 1),
    Rep_Skew_S_lead1  = lead(Rep_Skew_S, 1),
    Dem_Skew_S_lead1  = lead(Dem_Skew_S, 1),
    h_diffs_lead1     = lead(h_diffs, 1),
    s_diffs_lead1     = lead(s_diffs, 1),
    UnifiedDem_lead1  = lead(UnifiedDem, 1),
    UnifiedRep_lead1  = lead(UnifiedRep, 1),

    # Renewable buildout flows (annual additions) and lags/leads
    d_Gen_Wind_MWh_pc      = Gen_Wind_MWh_pc - lag(Gen_Wind_MWh_pc, 1),
    d_Gen_Solar_MWh_pc     = Gen_Solar_MWh_pc - lag(Gen_Solar_MWh_pc, 1),
    d_Gen_WindSolar_MWh_pc = Gen_WindSolar_MWh_pc - lag(Gen_WindSolar_MWh_pc, 1),
    d_Gen_Wind_Share       = Gen_Wind_Share - lag(Gen_Wind_Share, 1),
    Gen_Wind_MWh_pc_lag1   = lag(Gen_Wind_MWh_pc, 1),
    Gen_Wind_MWh_pc_lead1  = lead(Gen_Wind_MWh_pc, 1),
    d_Gen_Wind_MWh_pc_lead1= lead(d_Gen_Wind_MWh_pc, 1),
    Gen_Solar_MWh_pc_lag1  = lag(Gen_Solar_MWh_pc, 1),
    Gen_Solar_MWh_pc_lead1 = lead(Gen_Solar_MWh_pc, 1),
    RPS_binding_lag1       = lag(RPS_binding, 1),
    RPS_binding_lead1      = lead(RPS_binding, 1),
    climate_irt_lead1      = lead(climate_irt, 1),
    Post2008               = as.numeric(Year >= 2008),
    Year_c                 = Year - 1998
  ) %>%
  ungroup()

# Construct Symbolic, Binding Mandate, and Utility Incentive Sub-Indices
df <- df %>%
  mutate(
    # Individual z-scores
    z_cap     = zscore(climate_action_plan_21),
    z_ghgtarg = zscore(w_ghg_targets_21),
    z_nepa    = zscore(w_environment_state_nepas_21),
    z_rps     = zscore(RPS_binding),
    z_eers    = zscore(EERS_target),
    z_ghgcap  = zscore(environment_ghg_cap_21),
    z_cacar   = zscore(environment_ca_car_emissions_standards_21),
    z_edec    = zscore(w4_electric_decoupling_21),
    z_gdec    = zscore(w4_gas_decoupling_21),
    z_netm    = zscore(netmeter_yearadopted_21),
    z_pbf     = zscore(environment_publicbenefit_funds_21),

    # Prompt raw sums / clean standardized composites
    # Note: w_environment_state_nepas_21 is time-invariant in 1998-2016 (absorbed by State FE)
    Symbolic_Score_raw     = climate_action_plan_21 + w_ghg_targets_21 + w_environment_state_nepas_21,
    Symbolic_Score_tv      = climate_action_plan_21 + w_ghg_targets_21, # purely time-varying
    Symbolic_Score         = zscore((z_cap + z_ghgtarg) / 2), # clean z-scored time-varying symbolic index

    # Binding mandate composites:
    # (a) Full 4-item composite (available 2006-2016 where all 4 observed, N=440)
    Binding_Score_4item    = zscore((z_rps + z_eers + z_ghgcap + z_cacar) / 4),
    # (b) Available-item mean across 1998-2016 (always uses non-NA components; careful about composition shift!)
    Binding_Score_avail    = zscore(rowMeans(cbind(z_rps, z_eers, z_ghgcap, z_cacar), na.rm = TRUE)),
    # (c) Balanced 2-item quantitative mandate (RPS + EERS, 2000-2016, N=679)
    Binding_Score_RPSEERS  = zscore((z_rps + z_eers) / 2),
    # (d) Balanced 1998-2016 binding RPS + GHG standards + RPS ordinal (actually RPS_binding alone is cleanest 1998-2016!)
    RPS_binding_z          = z_rps,
    EERS_target_z          = z_eers,

    # Utility incentive composite (1998-2016, zero missing!)
    Utility_Incentive_raw  = w4_electric_decoupling_21 + w4_gas_decoupling_21 + netmeter_yearadopted_21 + environment_publicbenefit_funds_21,
    Utility_Incentive_Score = zscore((z_edec + z_gdec + z_netm + z_pbf) / 4),

    # Standardized climate_irt for direct cross-outcome SD comparability
    climate_irt_z          = zscore(climate_irt),
    Pol_MandateCount_z     = zscore(Pol_MandateCount),
    Pol_IncentiveEffCount_z= zscore(Pol_IncentiveEffCount),

    # Standardized baselines for clean interaction interpretation
    z_Base_Union_Public    = zscore(Base_Union_Public),
    z_Base_Union_Private   = zscore(Base_Union_Private),
    z_Base_Union_Mfg       = zscore(Base_Union_Mfg),
    z_Base_Union_Con       = zscore(Base_Union_Con),
    z_Base_Union_PubMinusPriv = zscore(Base_Union_PubMinusPriv),
    z_Base_Ideology        = zscore(Base_Ideology),
    z_Base_MfgGDP          = zscore(Base_MfgGDP),
    z_Base_CoalShare       = zscore(Base_CoalGen_Share),
    z_Base_GovComp         = zscore(Base_GovComp),
    z_Base_MassCult        = zscore(Base_MassCult),
    z_WindCF               = zscore(NREL_Wind_MeanCF),
    z_WindDist             = zscore(NREL_Wind_MeanDistTrans_km),
    log_WindDist           = log(NREL_Wind_MeanDistTrans_km),
    z_log_WindDist         = zscore(log(NREL_Wind_MeanDistTrans_km)),
    z_WindP10Dist          = zscore(NREL_Wind_P10DistTrans_km),
    z_SolarCF              = zscore(NREL_Solar_MeanCF),
    z_SolarDist            = zscore(NREL_Solar_MeanDistTrans_km)
  ) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    Symbolic_lag1 = lag(Symbolic_Score, 1),
    Symbolic_lag2 = lag(Symbolic_Score, 2),
    Symbolic_lag3 = lag(Symbolic_Score, 3),
    Symbolic_tv_lag1 = lag(Symbolic_Score_tv, 1),
    Symbolic_tv_lag2 = lag(Symbolic_Score_tv, 2),
    Symbolic_tv_lag3 = lag(Symbolic_Score_tv, 3),
    Binding_RPSEERS_lag1 = lag(Binding_Score_RPSEERS, 1),
    Binding_RPSEERS_lag2 = lag(Binding_Score_RPSEERS, 2),
    Binding_RPSEERS_lag3 = lag(Binding_Score_RPSEERS, 3),
    Binding_4_lag1 = lag(Binding_Score_4item, 1),
    Binding_4_lag2 = lag(Binding_Score_4item, 2),
    Binding_4_lag3 = lag(Binding_Score_4item, 3),
    RPS_lag1 = lag(RPS_binding, 1),
    RPS_lag2 = lag(RPS_binding, 2),
    RPS_lag3 = lag(RPS_binding, 3),
    EERS_lag1 = lag(EERS_target, 1),
    EERS_lag2 = lag(EERS_target, 2),
    EERS_lag3 = lag(EERS_target, 3),
    Util_lag1 = lag(Utility_Incentive_Score, 1),
    Util_lag2 = lag(Utility_Incentive_Score, 2),
    d_Symbolic = Symbolic_Score - Symbolic_lag1,
    d_Binding_RPSEERS = Binding_Score_RPSEERS - Binding_RPSEERS_lag1,
    d_RPS = RPS_binding - RPS_lag1,
    d_EERS = EERS_target - EERS_lag1,
    d_Util = Utility_Incentive_Score - Util_lag1,
    cap_lag1 = lag(climate_action_plan_21, 1),
    cap_lag2 = lag(climate_action_plan_21, 2),
    cap_lag3 = lag(climate_action_plan_21, 3),
    ghgtarg_lag1 = lag(w_ghg_targets_21, 1),
    ghgtarg_lag2 = lag(w_ghg_targets_21, 2),
    ghgtarg_lag3 = lag(w_ghg_targets_21, 3)
  ) %>%
  ungroup()

# Helper to extract coefficient row cleanly from feols
extract_term <- function(mod, term, label = "", spec = "", outcome = "") {
  ct <- coeftable(mod)
  if (!(term %in% rownames(ct))) {
    return(tibble(label = label, spec = spec, outcome = outcome, term = term,
                  est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_,
                  n = nobs(mod), r2w = tryCatch(fitstat(mod, "wr2")[[1]], error = function(e) NA_real_)))
  }
  tibble(
    label = label, spec = spec, outcome = outcome, term = term,
    est = ct[term, 1], se = ct[term, 2], t = ct[term, 3], p = ct[term, 4],
    n = nobs(mod),
    r2w = tryCatch(fitstat(mod, "wr2")[[1]], error = function(e) NA_real_)
  )
}

# Helper: 40-state LOSO for a given formula & term
run_loso <- function(fml, data, term, cluster_var = ~State) {
  sts <- sort(unique(data$State))
  res <- lapply(sts, function(st) {
    m <- tryCatch(feols(fml, data = data %>% filter(State != st), vcov = cluster_var), error = function(e) NULL)
    if (is.null(m)) return(tibble(dropped = st, est = NA_real_, se = NA_real_, p = NA_real_))
    ct <- coeftable(m)
    if (!(term %in% rownames(ct))) return(tibble(dropped = st, est = NA_real_, se = NA_real_, p = NA_real_))
    tibble(dropped = st, est = ct[term, 1], se = ct[term, 2], p = ct[term, 4])
  }) %>% bind_rows() %>% filter(!is.na(est))
  full_m <- feols(fml, data = data, vcov = cluster_var)
  full_b <- coeftable(full_m)[term, 1]
  full_p <- coeftable(full_m)[term, 4]
  worst_idx <- which.max(res$p)
  tibble(
    full_est = full_b, full_p = full_p,
    loso_min = min(res$est), loso_max = max(res$est),
    loso_max_p = max(res$p), loso_worst_state = res$dropped[worst_idx],
    loso_pct_p05 = mean(res$p < 0.05),
    loso_sign_flips = sum(sign(res$est) != sign(full_b))
  )
}

# ==============================================================================
# PILLAR 1: LABOR'S CLIMATE SPLIT (PUBLIC vs MFG vs CONSTRUCTION UNIONS)
# ==============================================================================
cat("\n==============================================================================\n")
cat("PILLAR 1: LABOR'S CLIMATE SPLIT (PUBLIC vs PRIVATE / MFG / CONSTRUCTION)\n")
cat("==============================================================================\n")

p1_outcomes <- c("climate_irt", "Pol_MandateCount", "RPS_binding", "EERS_target",
                 "Pol_IncentiveEffCount", "Symbolic_Score", "Binding_Score_RPSEERS", "Utility_Incentive_Score")

fe_specs <- list(
  S1_TWFE   = "State + Year",
  S2_RegYr  = "State + CensusRegion^Year",
  S3_Trend  = "State[Year] + Year"
)

# 1A. Direct within-state effects: Joint Public + Manufacturing + Construction (and Public + Private)
p1_direct <- list()
for (y in p1_outcomes) {
  for (sp in names(fe_specs)) {
    fe <- fe_specs[[sp]]
    # Model A: Joint Public + Manufacturing + Construction
    fA <- as.formula(paste0(y, " ~ Union_Public + Union_Manufacturing + Union_Construction | ", fe))
    mA <- feols(fA, data = df, vcov = ~State)
    for (tr in c("Union_Public", "Union_Manufacturing", "Union_Construction")) {
      p1_direct[[length(p1_direct)+1]] <- extract_term(mA, tr, "Joint_Pub_Mfg_Con", sp, y)
    }
    # Model B: Joint Public + Manufacturing + Construction + Controls (Ideology, GDP_Mfg, log_GDPpc, Comp_Gov)
    fB <- as.formula(paste0(y, " ~ Union_Public + Union_Manufacturing + Union_Construction + Ideology + mass_cult_con_est + GDP_Manufacturing_Share + Comp_Gov_Share + log_GDPpc | ", fe))
    mB <- feols(fB, data = df, vcov = ~State)
    for (tr in c("Union_Public", "Union_Manufacturing", "Union_Construction")) {
      p1_direct[[length(p1_direct)+1]] <- extract_term(mB, tr, "Joint_Pub_Mfg_Con_Ctrl", sp, y)
    }
    # Model C: Public vs Private directly + PubMinusPriv
    fC <- as.formula(paste0(y, " ~ Union_Public + Union_Private | ", fe))
    mC <- feols(fC, data = df, vcov = ~State)
    for (tr in c("Union_Public", "Union_Private")) {
      p1_direct[[length(p1_direct)+1]] <- extract_term(mC, tr, "Joint_Pub_Priv", sp, y)
    }
    fD <- as.formula(paste0(y, " ~ Union_PubMinusPriv | ", fe))
    mD <- feols(fD, data = df, vcov = ~State)
    p1_direct[[length(p1_direct)+1]] <- extract_term(mD, "Union_PubMinusPriv", "PubMinusPriv", sp, y)
    # Model E: Lagged unions (lag1)
    fE <- as.formula(paste0(y, " ~ Union_Public_lag1 + Union_Manufacturing_lag1 + Union_Construction_lag1 | ", fe))
    mE <- feols(fE, data = df, vcov = ~State)
    for (tr in c("Union_Public_lag1", "Union_Manufacturing_lag1", "Union_Construction_lag1")) {
      p1_direct[[length(p1_direct)+1]] <- extract_term(mE, tr, "Joint_Lag1", sp, y)
    }
  }
}
p1_direct_df <- bind_rows(p1_direct)
write.csv(p1_direct_df, file.path(out_dir, "hunt10_p1_labor_direct.csv"), row.names = FALSE)

cat("\n--- Pillar 1A: Direct Union Effects (p < 0.10 in S1_TWFE or S2_RegYr) ---\n")
print(p1_direct_df %>% filter(spec %in% c("S1_TWFE", "S2_RegYr"), p < 0.10) %>%
        arrange(p) %>% select(label, spec, outcome, term, est, se, t, p, n) %>% head(35), n = 35)

# 1B. Coalition Moderation: UnifiedDem x Union_Public vs UnifiedDem x Union_Manufacturing (Time-varying AND Baseline)
p1_mod <- list()
for (y in p1_outcomes) {
  for (sp in names(fe_specs)) {
    fe <- fe_specs[[sp]]
    # (1) Time-varying Union_Public & Union_Manufacturing x UnifiedDem (joint!)
    f1 <- as.formula(paste0(y, " ~ UnifiedDem * Union_Public + UnifiedDem * Union_Manufacturing + UnifiedDem * Union_Construction | ", fe))
    m1 <- feols(f1, data = df, vcov = ~State)
    for (tr in c("UnifiedDem", "UnifiedDem:Union_Public", "UnifiedDem:Union_Manufacturing", "UnifiedDem:Union_Construction")) {
      p1_mod[[length(p1_mod)+1]] <- extract_term(m1, tr, "TV_UDem_Joint3", sp, y)
    }
    # (2) Time-varying Union_Public & Union_Private x UnifiedDem
    f2 <- as.formula(paste0(y, " ~ UnifiedDem * Union_Public + UnifiedDem * Union_Private | ", fe))
    m2 <- feols(f2, data = df, vcov = ~State)
    for (tr in c("UnifiedDem", "UnifiedDem:Union_Public", "UnifiedDem:Union_Private")) {
      p1_mod[[length(p1_mod)+1]] <- extract_term(m2, tr, "TV_UDem_PubPriv", sp, y)
    }
    # (3) Predetermined Baseline (1998-2000) z_Base_Union_Public & z_Base_Union_Mfg x UnifiedDem (joint!)
    f3 <- as.formula(paste0(y, " ~ UnifiedDem + UnifiedDem:z_Base_Union_Public + UnifiedDem:z_Base_Union_Mfg + UnifiedDem:z_Base_Union_Con | ", fe))
    m3 <- feols(f3, data = df, vcov = ~State)
    for (tr in c("UnifiedDem", "UnifiedDem:z_Base_Union_Public", "UnifiedDem:z_Base_Union_Mfg", "UnifiedDem:z_Base_Union_Con")) {
      p1_mod[[length(p1_mod)+1]] <- extract_term(m3, tr, "Base_UDem_Joint3", sp, y)
    }
    # (4) Horse-race with Base_Ideology, Base_MfgGDP, Base_CoalShare, Base_GovComp!
    f4 <- as.formula(paste0(y, " ~ UnifiedDem + UnifiedDem:z_Base_Union_Public + UnifiedDem:z_Base_Union_Mfg + UnifiedDem:z_Base_Ideology + UnifiedDem:z_Base_MfgGDP + UnifiedDem:z_Base_CoalShare + UnifiedDem:z_Base_GovComp | ", fe))
    m4 <- feols(f4, data = df, vcov = ~State)
    for (tr in c("UnifiedDem:z_Base_Union_Public", "UnifiedDem:z_Base_Union_Mfg", "UnifiedDem:z_Base_Ideology", "UnifiedDem:z_Base_MfgGDP", "UnifiedDem:z_Base_CoalShare")) {
      p1_mod[[length(p1_mod)+1]] <- extract_term(m4, tr, "Base_UDem_HorseRace", sp, y)
    }
    # (5) UnifiedRep x Baseline Unions (asymmetry check!)
    f5 <- as.formula(paste0(y, " ~ UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + UnifiedRep:z_Base_Union_Con | ", fe))
    m5 <- feols(f5, data = df, vcov = ~State)
    for (tr in c("UnifiedRep", "UnifiedRep:z_Base_Union_Public", "UnifiedRep:z_Base_Union_Mfg", "UnifiedRep:z_Base_Union_Con")) {
      p1_mod[[length(p1_mod)+1]] <- extract_term(m5, tr, "Base_URep_Joint3", sp, y)
    }
    # (6) UnifiedDem_lag1 x Baseline Unions
    f6 <- as.formula(paste0(y, " ~ UnifiedDem_lag1 + UnifiedDem_lag1:z_Base_Union_Public + UnifiedDem_lag1:z_Base_Union_Mfg | ", fe))
    m6 <- feols(f6, data = df, vcov = ~State)
    for (tr in c("UnifiedDem_lag1:z_Base_Union_Public", "UnifiedDem_lag1:z_Base_Union_Mfg")) {
      p1_mod[[length(p1_mod)+1]] <- extract_term(m6, tr, "Base_UDemLag1", sp, y)
    }
  }
}
p1_mod_df <- bind_rows(p1_mod)
write.csv(p1_mod_df, file.path(out_dir, "hunt10_p1_labor_moderation.csv"), row.names = FALSE)

cat("\n--- Pillar 1B: Coalition Moderation (UnifiedDem/Rep x Unions, p < 0.05 in S1/S2) ---\n")
print(p1_mod_df %>% filter(spec %in% c("S1_TWFE", "S2_RegYr"), p < 0.05, grepl(":", term)) %>%
        arrange(p) %>% select(label, spec, outcome, term, est, se, t, p, n) %>% head(40), n = 40)

# ==============================================================================
# PILLAR 2: SYMBOLIC VS. SUBSTANTIVE CLIMATE POLICY & DYNAMIC SEQUENCING
# ==============================================================================
cat("\n==============================================================================\n")
cat("PILLAR 2: SYMBOLIC VS. SUBSTANTIVE CLIMATE POLICY & SEQUENCING\n")
cat("==============================================================================\n")

# 2A. Variance Decomposition of climate_irt into Symbolic vs Binding vs Utility Incentives
m_irt_all  <- feols(climate_irt_z ~ Symbolic_Score + Binding_Score_RPSEERS + Utility_Incentive_Score, data = df)
m_irt_fe   <- feols(climate_irt_z ~ Symbolic_Score + Binding_Score_RPSEERS + Utility_Incentive_Score | State + Year, data = df, vcov = ~State)
m_irt_sym  <- feols(climate_irt_z ~ Symbolic_Score | State + Year, data = df, vcov = ~State)
m_irt_bnd  <- feols(climate_irt_z ~ Binding_Score_RPSEERS | State + Year, data = df, vcov = ~State)
m_irt_utl  <- feols(climate_irt_z ~ Utility_Incentive_Score | State + Year, data = df, vcov = ~State)
m_irt_4all <- feols(climate_irt_z ~ Symbolic_Score + Binding_Score_4item + Utility_Incentive_Score | State + Year, data = df, vcov = ~State)

irt_decomp <- bind_rows(
  tibble(model = "Pooled_Joint", wr2 = r2(m_irt_all, "r2")[[1]],
         b_Sym = coef(m_irt_all)["Symbolic_Score"], b_Bind = coef(m_irt_all)["Binding_Score_RPSEERS"], b_Util = coef(m_irt_all)["Utility_Incentive_Score"], n = nobs(m_irt_all)),
  tibble(model = "TWFE_Joint_RPSEERS", wr2 = fitstat(m_irt_fe, "wr2")[[1]],
         b_Sym = coef(m_irt_fe)["Symbolic_Score"], b_Bind = coef(m_irt_fe)["Binding_Score_RPSEERS"], b_Util = coef(m_irt_fe)["Utility_Incentive_Score"], n = nobs(m_irt_fe)),
  tibble(model = "TWFE_Joint_4item_0616", wr2 = fitstat(m_irt_4all, "wr2")[[1]],
         b_Sym = coef(m_irt_4all)["Symbolic_Score"], b_Bind = coef(m_irt_4all)["Binding_Score_4item"], b_Util = coef(m_irt_4all)["Utility_Incentive_Score"], n = nobs(m_irt_4all)),
  tibble(model = "TWFE_SymOnly", wr2 = fitstat(m_irt_sym, "wr2")[[1]], b_Sym = coef(m_irt_sym)[1], b_Bind = NA, b_Util = NA, n = nobs(m_irt_sym)),
  tibble(model = "TWFE_BindOnly", wr2 = fitstat(m_irt_bnd, "wr2")[[1]], b_Sym = NA, b_Bind = coef(m_irt_bnd)[1], b_Util = NA, n = nobs(m_irt_bnd)),
  tibble(model = "TWFE_UtilOnly", wr2 = fitstat(m_irt_utl, "wr2")[[1]], b_Sym = NA, b_Bind = NA, b_Util = coef(m_irt_utl)[1], n = nobs(m_irt_utl))
)
write.csv(irt_decomp, file.path(out_dir, "hunt10_p2_irt_decomp.csv"), row.names = FALSE)
cat("\n--- Pillar 2A: How much of climate_irt (within-state) is Symbolic vs Binding vs Utility? ---\n")
print(irt_decomp)

# 2B. Differential Political Drivers across Policy Types (Common 2000-2016 sample for apples-to-apples!)
df_0016 <- df %>% filter(Year >= 2000) %>%
  mutate(
    z_Ideology     = zscore(Ideology),
    z_Polarization = zscore(Polarization),
    z_MassCult     = zscore(mass_cult_con_est),
    z_MassEcon     = zscore(mass_econ_con_est),
    z_UnionPub     = zscore(Union_Public),
    z_UnionMfg     = zscore(Union_Manufacturing)
  )

p2_outcomes <- c("climate_irt_z", "Symbolic_Score", "Binding_Score_RPSEERS", "RPS_binding_z",
                 "EERS_target_z", "Utility_Incentive_Score", "Binding_Score_4item",
                 "climate_action_plan_21", "w_ghg_targets_21")
p2_drivers <- c("z_Ideology", "z_Polarization", "UnifiedDem", "UnifiedRep",
                "z_MassCult", "z_MassEcon", "z_UnionPub", "z_UnionMfg")

p2_drv <- list()
for (x in p2_drivers) {
  for (y in p2_outcomes) {
    for (sp in names(fe_specs)) {
      fe <- fe_specs[[sp]]
      f <- as.formula(paste0(y, " ~ ", x, " | ", fe))
      m <- feols(f, data = df_0016, vcov = ~State)
      p2_drv[[length(p2_drv)+1]] <- extract_term(m, x, "SingleDriver", sp, y)
    }
  }
}
# Joint horse race of Ideology + Polarization + MassCult + MassEcon on each outcome
for (y in p2_outcomes) {
  for (sp in names(fe_specs)) {
    fe <- fe_specs[[sp]]
    f <- as.formula(paste0(y, " ~ z_Ideology + z_Polarization + z_MassCult + z_MassEcon | ", fe))
    m <- feols(f, data = df_0016, vcov = ~State)
    for (x in c("z_Ideology", "z_Polarization", "z_MassCult", "z_MassEcon")) {
      p2_drv[[length(p2_drv)+1]] <- extract_term(m, x, "JointPolMass", sp, y)
    }
  }
}
p2_drv_df <- bind_rows(p2_drv)
write.csv(p2_drv_df, file.path(out_dir, "hunt10_p2_symbolic_vs_binding_drivers.csv"), row.names = FALSE)

cat("\n--- Pillar 2B: Differential Political Drivers (S1_TWFE, JointPolMass + SingleDriver) ---\n")
print(p2_drv_df %>% filter(spec == "S1_TWFE", label == "SingleDriver",
                           outcome %in% c("climate_irt_z", "Symbolic_Score", "Binding_Score_RPSEERS", "RPS_binding_z", "EERS_target_z", "Utility_Incentive_Score")) %>%
        select(term, outcome, est, p) %>%
        mutate(val = sprintf("%.3f (p=%.3f)", est, p)) %>%
        select(term, outcome, val) %>%
        pivot_wider(names_from = outcome, values_from = val), n = 20)

cat("\n--- Pillar 2B (JointPolMass S1_TWFE & S2_RegYr): MassCult vs MassEcon vs Ideology vs Polarization ---\n")
print(p2_drv_df %>% filter(spec %in% c("S1_TWFE", "S2_RegYr"), label == "JointPolMass",
                           outcome %in% c("climate_irt_z", "Symbolic_Score", "Binding_Score_RPSEERS", "RPS_binding_z", "EERS_target_z", "Utility_Incentive_Score")) %>%
        select(spec, term, outcome, est, p) %>%
        mutate(val = sprintf("%.3f (%.3f)", est, p)) %>%
        select(spec, term, outcome, val) %>%
        pivot_wider(names_from = outcome, values_from = val), n = 20)

# Formal stacked test: Is beta_Symbolic != beta_Binding? (Clustered by State)
stacked_sb <- bind_rows(
  df_0016 %>% select(State, Year, CensusRegion, z_Ideology, z_Polarization, UnifiedDem, UnifiedRep, z_MassCult, z_MassEcon, y = Symbolic_Score) %>% mutate(IsSymbolic = 1),
  df_0016 %>% select(State, Year, CensusRegion, z_Ideology, z_Polarization, UnifiedDem, UnifiedRep, z_MassCult, z_MassEcon, y = Binding_Score_RPSEERS) %>% mutate(IsSymbolic = 0)
)
p2_diff <- list()
for (x in c("z_Ideology", "z_Polarization", "UnifiedDem", "UnifiedRep", "z_MassCult", "z_MassEcon")) {
  for (sp in c("S1_TWFE", "S2_RegYr")) {
    fe <- ifelse(sp == "S1_TWFE", "State^IsSymbolic + Year^IsSymbolic", "State^IsSymbolic + CensusRegion^Year^IsSymbolic")
    f <- as.formula(paste0("y ~ ", x, " * IsSymbolic | ", fe))
    m <- feols(f, data = stacked_sb, vcov = ~State)
    p2_diff[[length(p2_diff)+1]] <- extract_term(m, paste0(x, ":IsSymbolic"), "Diff_Sym_minus_Bind", sp, "Sym_vs_Bind_RPSEERS")
  }
}
# Also compare Symbolic vs Utility_Incentive_Score
stacked_su <- bind_rows(
  df_0016 %>% select(State, Year, CensusRegion, z_Ideology, z_Polarization, UnifiedDem, UnifiedRep, z_MassCult, z_MassEcon, y = Symbolic_Score) %>% mutate(IsSymbolic = 1),
  df_0016 %>% select(State, Year, CensusRegion, z_Ideology, z_Polarization, UnifiedDem, UnifiedRep, z_MassCult, z_MassEcon, y = Utility_Incentive_Score) %>% mutate(IsSymbolic = 0)
)
for (x in c("z_Ideology", "z_Polarization", "UnifiedDem", "UnifiedRep", "z_MassCult", "z_MassEcon")) {
  for (sp in c("S1_TWFE", "S2_RegYr")) {
    fe <- ifelse(sp == "S1_TWFE", "State^IsSymbolic + Year^IsSymbolic", "State^IsSymbolic + CensusRegion^Year^IsSymbolic")
    f <- as.formula(paste0("y ~ ", x, " * IsSymbolic | ", fe))
    m <- feols(f, data = stacked_su, vcov = ~State)
    p2_diff[[length(p2_diff)+1]] <- extract_term(m, paste0(x, ":IsSymbolic"), "Diff_Sym_minus_Util", sp, "Sym_vs_Util")
  }
}
p2_diff_df <- bind_rows(p2_diff)
write.csv(p2_diff_df, file.path(out_dir, "hunt10_p2_formal_wedge_tests.csv"), row.names = FALSE)
cat("\n--- Pillar 2B Formal Stacked Wedge Tests (Symbolic minus Binding / Utility) ---\n")
print(p2_diff_df %>% select(label, spec, term, est, se, t, p, n), n = 30)

# 2C. Dynamic Sequencing vs Substitution: Symbolic(t-1..3) -> Binding(t) vs Binding(t-1..3) -> Symbolic(t)
p2_seq <- list()
seq_specs <- list(
  # Forward: Symbolic -> Binding (controlling for lagged DV and partisan/ideology)
  list(lbl = "SymL1_to_Bind_LDV", y = "Binding_Score_RPSEERS", rhs = "Symbolic_lag1 + Binding_RPSEERS_lag1", term = "Symbolic_lag1"),
  list(lbl = "SymL2_to_Bind_LDV", y = "Binding_Score_RPSEERS", rhs = "Symbolic_lag2 + Binding_RPSEERS_lag2", term = "Symbolic_lag2"),
  list(lbl = "SymL3_to_Bind_LDV", y = "Binding_Score_RPSEERS", rhs = "Symbolic_lag3 + Binding_RPSEERS_lag3", term = "Symbolic_lag3"),
  list(lbl = "SymL1_to_dBind",    y = "d_Binding_RPSEERS",     rhs = "Symbolic_lag1 + Ideology + UnifiedDem", term = "Symbolic_lag1"),
  list(lbl = "SymL2_to_dBind",    y = "d_Binding_RPSEERS",     rhs = "Symbolic_lag2 + Ideology + UnifiedDem", term = "Symbolic_lag2"),
  list(lbl = "SymL1_to_RPS_LDV",  y = "RPS_binding",           rhs = "Symbolic_lag1 + RPS_lag1 + Ideology",   term = "Symbolic_lag1"),
  list(lbl = "SymL2_to_RPS_LDV",  y = "RPS_binding",           rhs = "Symbolic_lag2 + RPS_lag2 + Ideology",   term = "Symbolic_lag2"),
  list(lbl = "SymL3_to_RPS_LDV",  y = "RPS_binding",           rhs = "Symbolic_lag3 + RPS_lag3 + Ideology",   term = "Symbolic_lag3"),
  list(lbl = "SymL1_to_EERS_LDV", y = "EERS_target",           rhs = "Symbolic_lag1 + EERS_lag1 + Ideology",  term = "Symbolic_lag1"),
  list(lbl = "SymL2_to_EERS_LDV", y = "EERS_target",           rhs = "Symbolic_lag2 + EERS_lag2 + Ideology",  term = "Symbolic_lag2"),
  list(lbl = "CAPL1_to_RPS_LDV",  y = "RPS_binding",           rhs = "cap_lag1 + RPS_lag1 + Ideology",        term = "cap_lag1"),
  list(lbl = "GHGTL1_to_RPS_LDV", y = "RPS_binding",           rhs = "ghgtarg_lag1 + RPS_lag1 + Ideology",    term = "ghgtarg_lag1"),
  # Reverse: Binding -> Symbolic
  list(lbl = "BindL1_to_Sym_LDV", y = "Symbolic_Score",        rhs = "Binding_RPSEERS_lag1 + Symbolic_lag1",  term = "Binding_RPSEERS_lag1"),
  list(lbl = "BindL2_to_Sym_LDV", y = "Symbolic_Score",        rhs = "Binding_RPSEERS_lag2 + Symbolic_lag2",  term = "Binding_RPSEERS_lag2"),
  list(lbl = "BindL3_to_Sym_LDV", y = "Symbolic_Score",        rhs = "Binding_RPSEERS_lag3 + Symbolic_lag3",  term = "Binding_RPSEERS_lag3"),
  list(lbl = "BindL1_to_dSym",    y = "d_Symbolic",            rhs = "Binding_RPSEERS_lag1 + Ideology + UnifiedDem", term = "Binding_RPSEERS_lag1"),
  list(lbl = "RPSL1_to_Sym_LDV",  y = "Symbolic_Score",        rhs = "RPS_lag1 + Symbolic_lag1 + Ideology",   term = "RPS_lag1"),
  list(lbl = "RPSL2_to_Sym_LDV",  y = "Symbolic_Score",        rhs = "RPS_lag2 + Symbolic_lag2 + Ideology",   term = "RPS_lag2"),
  list(lbl = "EERSL1_to_Sym_LDV", y = "Symbolic_Score",        rhs = "EERS_lag1 + Symbolic_lag1 + Ideology",  term = "EERS_lag1"),
  # Also: Symbolic vs Binding vs Utility -> Real Decarbonization Outcomes!
  list(lbl = "Real_WindSolarShare_Sym",  y = "Gen_WindSolar_Share",  rhs = "Symbolic_lag1 + Binding_RPSEERS_lag1 + Util_lag1", term = "Symbolic_lag1"),
  list(lbl = "Real_WindSolarShare_Bind", y = "Gen_WindSolar_Share",  rhs = "Symbolic_lag1 + Binding_RPSEERS_lag1 + Util_lag1", term = "Binding_RPSEERS_lag1"),
  list(lbl = "Real_WindSolarShare_Util", y = "Gen_WindSolar_Share",  rhs = "Symbolic_lag1 + Binding_RPSEERS_lag1 + Util_lag1", term = "Util_lag1"),
  list(lbl = "Real_CoalCO2pc_Sym",       y = "Elec_CO2_Coal_pc",     rhs = "Symbolic_lag1 + Binding_RPSEERS_lag1 + Util_lag1", term = "Symbolic_lag1"),
  list(lbl = "Real_CoalCO2pc_Bind",      y = "Elec_CO2_Coal_pc",     rhs = "Symbolic_lag1 + Binding_RPSEERS_lag1 + Util_lag1", term = "Binding_RPSEERS_lag1"),
  list(lbl = "Real_CoalCO2pc_Util",      y = "Elec_CO2_Coal_pc",     rhs = "Symbolic_lag1 + Binding_RPSEERS_lag1 + Util_lag1", term = "Util_lag1")
)

for (s in seq_specs) {
  for (sp in c("S1_TWFE", "S2_RegYr", "S3_Trend")) {
    fe <- fe_specs[[sp]]
    f <- as.formula(paste0(s$y, " ~ ", s$rhs, " | ", fe))
    m <- feols(f, data = df, vcov = ~State)
    p2_seq[[length(p2_seq)+1]] <- extract_term(m, s$term, s$lbl, sp, s$y)
  }
}
p2_seq_df <- bind_rows(p2_seq)
write.csv(p2_seq_df, file.path(out_dir, "hunt10_p2_sequencing_and_outcomes.csv"), row.names = FALSE)
cat("\n--- Pillar 2C: Sequencing (Symbolic <-> Binding) & Real Generation/CO2 Outcomes (S1 & S2) ---\n")
print(p2_seq_df %>% filter(spec %in% c("S1_TWFE", "S2_RegYr")) %>%
        select(label, spec, est, se, t, p, n), n = 55)

# First-adoption chronological descriptive audit (which comes first: CAP/GHG target vs Binding RPS/EERS?)
first_adopt <- df %>%
  group_by(State) %>%
  summarise(
    yr_CAP  = suppressWarnings(min(Year[climate_action_plan_21 == 1], na.rm = TRUE)),
    yr_GHG  = suppressWarnings(min(Year[w_ghg_targets_21 > 0], na.rm = TRUE)),
    yr_RPS  = suppressWarnings(min(Year[RPS_binding > 0], na.rm = TRUE)),
    yr_EERS = suppressWarnings(min(Year[EERS_target > 0], na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  mutate(across(starts_with("yr_"), ~ ifelse(is.infinite(.x), NA_real_, .x)))
write.csv(first_adopt, file.path(out_dir, "hunt10_p2_first_adoption_years.csv"), row.names = FALSE)
cat("\n--- Pillar 2C: First-Adoption Chronology Across 40 Discovery States ---\n")
cat("CAP & RPS both adopted:", sum(!is.na(first_adopt$yr_CAP) & !is.na(first_adopt$yr_RPS)),
    "| CAP first:", sum(first_adopt$yr_CAP < first_adopt$yr_RPS, na.rm = TRUE),
    "| Same yr:", sum(first_adopt$yr_CAP == first_adopt$yr_RPS, na.rm = TRUE),
    "| RPS first:", sum(first_adopt$yr_CAP > first_adopt$yr_RPS, na.rm = TRUE), "\n")
cat("CAP only (never binding RPS):", sum(!is.na(first_adopt$yr_CAP) & is.na(first_adopt$yr_RPS)),
    "| RPS only (never CAP):", sum(is.na(first_adopt$yr_CAP) & !is.na(first_adopt$yr_RPS)), "\n")
cat("GHG target & RPS both adopted:", sum(!is.na(first_adopt$yr_GHG) & !is.na(first_adopt$yr_RPS)),
    "| GHG first:", sum(first_adopt$yr_GHG < first_adopt$yr_RPS, na.rm = TRUE),
    "| Same yr:", sum(first_adopt$yr_GHG == first_adopt$yr_RPS, na.rm = TRUE),
    "| RPS first:", sum(first_adopt$yr_GHG > first_adopt$yr_RPS, na.rm = TRUE), "\n")

# ==============================================================================
# PILLAR 3: SHOR-MCCARTY CHAMBER ASYMMETRY & INTRA-PARTY WING SKEWNESS
# ==============================================================================
cat("\n==============================================================================\n")
cat("PILLAR 3: SHOR-MCCARTY HOUSE VS. SENATE ASYMMETRY & WING SKEWNESS\n")
cat("==============================================================================\n")

p3_outcomes <- c("climate_irt", "Symbolic_Score", "Binding_Score_RPSEERS", "RPS_binding",
                 "EERS_target", "Pol_MandateCount", "Pol_IncentiveEffCount", "Utility_Incentive_Score")

# 3A. House vs Senate Ideology, Majority Control, Split Chambers, and Polarization
p3_cham <- list()
for (y in p3_outcomes) {
  for (sp in names(fe_specs)) {
    fe <- fe_specs[[sp]]
    # (1) Chamber medians jointly: hou_chamber + sen_chamber
    f1 <- as.formula(paste0(y, " ~ hou_chamber + sen_chamber | ", fe))
    m1 <- feols(f1, data = df, vcov = ~State)
    # Wald test hou_chamber == sen_chamber
    wp1 <- tryCatch(wald(m1, "hou_chamber - sen_chamber = 0", print = FALSE)$p, error = function(e) NA_real_)
    p3_cham[[length(p3_cham)+1]] <- extract_term(m1, "hou_chamber", "ChamberMed_Joint", sp, y) %>% mutate(wald_diff_p = wp1)
    p3_cham[[length(p3_cham)+1]] <- extract_term(m1, "sen_chamber", "ChamberMed_Joint", sp, y) %>% mutate(wald_diff_p = wp1)

    # (2) Lagged chamber medians jointly
    f1L <- as.formula(paste0(y, " ~ hou_chamber_lag1 + sen_chamber_lag1 | ", fe))
    m1L <- feols(f1L, data = df, vcov = ~State)
    wp1L <- tryCatch(wald(m1L, "hou_chamber_lag1 - sen_chamber_lag1 = 0", print = FALSE)$p, error = function(e) NA_real_)
    p3_cham[[length(p3_cham)+1]] <- extract_term(m1L, "hou_chamber_lag1", "ChamberMed_Lag1", sp, y) %>% mutate(wald_diff_p = wp1L)
    p3_cham[[length(p3_cham)+1]] <- extract_term(m1L, "sen_chamber_lag1", "ChamberMed_Lag1", sp, y) %>% mutate(wald_diff_p = wp1L)

    # (3) Chamber majority control: ChamberRegime (ref = BothDem)
    f2 <- as.formula(paste0(y, " ~ ChamberRegime | ", fe))
    m2 <- feols(f2, data = df, vcov = ~State)
    wp2 <- tryCatch(wald(m2, "ChamberRegimeHouseRep_SenDem - ChamberRegimeHouseDem_SenRep = 0", print = FALSE)$p, error = function(e) NA_real_)
    for (tr in c("ChamberRegimeHouseRep_SenDem", "ChamberRegimeHouseDem_SenRep", "ChamberRegimeBothRep")) {
      p3_cham[[length(p3_cham)+1]] <- extract_term(m2, tr, "ChamberRegime_vsBothDem", sp, y) %>% mutate(wald_diff_p = wp2)
    }

    # (4) Additive HouseMajorityRep + SenateMajorityRep (and lag1)
    f3 <- as.formula(paste0(y, " ~ HouseMajorityRep + SenateMajorityRep | ", fe))
    m3 <- feols(f3, data = df, vcov = ~State)
    wp3 <- tryCatch(wald(m3, "HouseMajorityRep - SenateMajorityRep = 0", print = FALSE)$p, error = function(e) NA_real_)
    p3_cham[[length(p3_cham)+1]] <- extract_term(m3, "HouseMajorityRep", "MajRep_Joint", sp, y) %>% mutate(wald_diff_p = wp3)
    p3_cham[[length(p3_cham)+1]] <- extract_term(m3, "SenateMajorityRep", "MajRep_Joint", sp, y) %>% mutate(wald_diff_p = wp3)

    f3L <- as.formula(paste0(y, " ~ HouseMajorityRep_lag1 + SenateMajorityRep_lag1 | ", fe))
    m3L <- feols(f3L, data = df, vcov = ~State)
    wp3L <- tryCatch(wald(m3L, "HouseMajorityRep_lag1 - SenateMajorityRep_lag1 = 0", print = FALSE)$p, error = function(e) NA_real_)
    p3_cham[[length(p3_cham)+1]] <- extract_term(m3L, "HouseMajorityRep_lag1", "MajRep_Lag1", sp, y) %>% mutate(wald_diff_p = wp3L)
    p3_cham[[length(p3_cham)+1]] <- extract_term(m3L, "SenateMajorityRep_lag1", "MajRep_Lag1", sp, y) %>% mutate(wald_diff_p = wp3L)

    # (5) Chamber Polarization: h_diffs + s_diffs
    f4 <- as.formula(paste0(y, " ~ h_diffs + s_diffs | ", fe))
    m4 <- feols(f4, data = df, vcov = ~State)
    wp4 <- tryCatch(wald(m4, "h_diffs - s_diffs = 0", print = FALSE)$p, error = function(e) NA_real_)
    p3_cham[[length(p3_cham)+1]] <- extract_term(m4, "h_diffs", "Polar_Joint", sp, y) %>% mutate(wald_diff_p = wp4)
    p3_cham[[length(p3_cham)+1]] <- extract_term(m4, "s_diffs", "Polar_Joint", sp, y) %>% mutate(wald_diff_p = wp4)
  }
}
p3_cham_df <- bind_rows(p3_cham)
write.csv(p3_cham_df, file.path(out_dir, "hunt10_p3_chamber_asymmetry.csv"), row.names = FALSE)

cat("\n--- Pillar 3A: House vs Senate Asymmetry (S1_TWFE & S2_RegYr) ---\n")
print(p3_cham_df %>% filter(spec %in% c("S1_TWFE", "S2_RegYr"),
                            label %in% c("ChamberMed_Joint", "ChamberRegime_vsBothDem", "MajRep_Joint", "Polar_Joint"),
                            outcome %in% c("climate_irt", "Symbolic_Score", "Binding_Score_RPSEERS", "RPS_binding", "Pol_MandateCount")) %>%
        select(label, spec, outcome, term, est, se, p, wald_diff_p), n = 60)

# 3B. Intra-Party Wing Skewness (Rep_Skew_H, Dem_Skew_H, Rep_Skew_S, Dem_Skew_S)
p3_skew <- list()
for (y in c(p3_outcomes, "h_diffs", "s_diffs", "d_climate_irt")) {
  for (sp in names(fe_specs)) {
    fe <- fe_specs[[sp]]
    # (1) House Skewness conditional on House medians & party medians
    f1 <- as.formula(paste0(y, " ~ Rep_Skew_H + Dem_Skew_H + hou_chamber + hou_rep + hou_dem | ", fe))
    m1 <- feols(f1, data = df, vcov = ~State)
    for (tr in c("Rep_Skew_H", "Dem_Skew_H")) {
      p3_skew[[length(p3_skew)+1]] <- extract_term(m1, tr, "HouseSkew_CtrlMed", sp, y)
    }
    # (2) Senate Skewness conditional on Senate medians
    f2 <- as.formula(paste0(y, " ~ Rep_Skew_S + Dem_Skew_S + sen_chamber + sen_rep + sen_dem | ", fe))
    m2 <- feols(f2, data = df, vcov = ~State)
    for (tr in c("Rep_Skew_S", "Dem_Skew_S")) {
      p3_skew[[length(p3_skew)+1]] <- extract_term(m2, tr, "SenateSkew_CtrlMed", sp, y)
    }
    # (3) Lagged House Skewness
    f3 <- as.formula(paste0(y, " ~ Rep_Skew_H_lag1 + Dem_Skew_H_lag1 + hou_chamber_lag1 | ", fe))
    m3 <- feols(f3, data = df, vcov = ~State)
    for (tr in c("Rep_Skew_H_lag1", "Dem_Skew_H_lag1")) {
      p3_skew[[length(p3_skew)+1]] <- extract_term(m3, tr, "HouseSkew_Lag1", sp, y)
    }
    # (4) Majority-party gatekeeping interaction: HouseMajorityRep * Rep_Skew_H + HouseMajorityDem * Dem_Skew_H
    if (!(y %in% c("h_diffs", "s_diffs"))) {
      f4 <- as.formula(paste0(y, " ~ HouseMajorityRep * Rep_Skew_H + HouseMajorityDem * Dem_Skew_H + hou_chamber | ", fe))
      m4 <- feols(f4, data = df, vcov = ~State)
      for (tr in c("Rep_Skew_H", "HouseMajorityRep:Rep_Skew_H", "Dem_Skew_H", "HouseMajorityDem:Dem_Skew_H")) {
        p3_skew[[length(p3_skew)+1]] <- extract_term(m4, tr, "HouseSkew_MajInt", sp, y)
      }
      f5 <- as.formula(paste0(y, " ~ SenateMajorityRep * Rep_Skew_S + SenateMajorityDem * Dem_Skew_S + sen_chamber | ", fe))
      m5 <- feols(f5, data = df, vcov = ~State)
      for (tr in c("Rep_Skew_S", "SenateMajorityRep:Rep_Skew_S", "Dem_Skew_S", "SenateMajorityDem:Dem_Skew_S")) {
        p3_skew[[length(p3_skew)+1]] <- extract_term(m5, tr, "SenateSkew_MajInt", sp, y)
      }
    }
  }
}
p3_skew_df <- bind_rows(p3_skew)
write.csv(p3_skew_df, file.path(out_dir, "hunt10_p3_wing_skewness.csv"), row.names = FALSE)

cat("\n--- Pillar 3B: Intra-Party Wing Skewness (p < 0.05 in S1/S2) ---\n")
print(p3_skew_df %>% filter(spec %in% c("S1_TWFE", "S2_RegYr"), p < 0.05) %>%
        arrange(p) %>% select(label, spec, outcome, term, est, se, t, p, n) %>% head(35), n = 35)

# ==============================================================================
# PILLAR 4A: GREEN-VS-BROWN LABOR REALLOCATION (BEA SAINC6N)
# ==============================================================================
cat("\n==============================================================================\n")
cat("PILLAR 4A: GREEN-VS-BROWN LABOR REALLOCATION (BEA SAINC6N)\n")
cat("==============================================================================\n")

p4a_outcomes <- c("Comp_HeavyCivil_Share", "Comp_Construction_Share", "Comp_CoalExOG_Share",
                  "Comp_OilGas_Share", "Comp_Mining_Share", "Comp_Utilities_Share",
                  "Comp_Manufacturing_Share", "log_CompPerJob")
p4a_preds <- c("Gen_Wind_MWh_pc", "d_Gen_Wind_MWh_pc", "Gen_Solar_MWh_pc", "d_Gen_Solar_MWh_pc",
               "Gen_WindSolar_MWh_pc", "Gen_Wind_Share", "RPS_binding", "climate_irt", "EERS_target")

p4a_res <- list()
for (y in p4a_outcomes) {
  for (x in p4a_preds) {
    for (sp in names(fe_specs)) {
      fe <- fe_specs[[sp]]
      f <- as.formula(paste0(y, " ~ ", x, " | ", fe))
      m <- feols(f, data = df, vcov = ~State)
      p4a_res[[length(p4a_res)+1]] <- extract_term(m, x, "Realloc_Bivar", sp, y)
    }
  }
}
p4a_df <- bind_rows(p4a_res)
write.csv(p4a_df, file.path(out_dir, "hunt10_p4a_labor_reallocation.csv"), row.names = FALSE)

cat("\n--- Pillar 4A: Labor Reallocation Hits (p < 0.05 in S1_TWFE or S2_RegYr) ---\n")
print(p4a_df %>% filter(spec %in% c("S1_TWFE", "S2_RegYr"), p < 0.05) %>%
        arrange(p) %>% select(spec, outcome, term, est, se, t, p, n) %>% head(40), n = 40)

# ==============================================================================
# PILLAR 4B: NREL TRANSMISSION BOTTLENECKS (39 CONTIGUOUS DISCOVERY STATES)
# ==============================================================================
cat("\n==============================================================================\n")
cat("PILLAR 4B: NREL TRANSMISSION BOTTLENECKS (WIND & SOLAR)\n")
cat("==============================================================================\n")

df_nrel <- df %>% filter(!is.na(NREL_Wind_MeanDistTrans_km))
df_2016 <- df_nrel %>% filter(Year == 2016)
df_2000 <- df_nrel %>% filter(Year == 2000) %>%
  select(State, WindShare_00 = Gen_Wind_Share, WindPC_00 = Gen_Wind_MWh_pc, SolarShare_00 = Gen_Solar_Share)
df_ld <- df_2016 %>% left_join(df_2000, by = "State") %>%
  mutate(
    d_WindShare = Gen_Wind_Share - WindShare_00,
    d_WindPC    = Gen_Wind_MWh_pc - WindPC_00,
    d_SolarShare= Gen_Solar_Share - SolarShare_00,
    log_WindPC16 = log1p(Gen_Wind_MWh_pc)
  )

p4b_res <- list()
# Cross-sectional / Long-Difference models (N=39, HC2/hetero SEs)
ld_specs <- list(
  list(lbl = "CS16_WindShare_Linear",  y = "Gen_Wind_Share", rhs = "z_WindCF * z_WindDist"),
  list(lbl = "CS16_WindShare_LogDist", y = "Gen_Wind_Share", rhs = "z_WindCF * z_log_WindDist"),
  list(lbl = "CS16_WindShare_P10Dist", y = "Gen_Wind_Share", rhs = "z_WindCF * z_WindP10Dist"),
  list(lbl = "CS16_WindShare_Ctrl",    y = "Gen_Wind_Share", rhs = "z_WindCF * z_WindDist + RPS_binding + UtilityDereg + log(NREL_Wind_CapMW)"),
  list(lbl = "CS16_WindShare_RegFE",   y = "Gen_Wind_Share", rhs = "z_WindCF * z_WindDist | CensusRegion"),
  list(lbl = "CS16_WindPC_Linear",     y = "Gen_Wind_MWh_pc", rhs = "z_WindCF * z_WindDist"),
  list(lbl = "CS16_WindPC_LogDist",    y = "Gen_Wind_MWh_pc", rhs = "z_WindCF * z_log_WindDist"),
  list(lbl = "CS16_WindPC_Ctrl",       y = "Gen_Wind_MWh_pc", rhs = "z_WindCF * z_WindDist + RPS_binding + UtilityDereg + log(NREL_Wind_CapMW)"),
  list(lbl = "CS16_logWindPC_Linear",  y = "log_WindPC16",    rhs = "z_WindCF * z_WindDist"),
  list(lbl = "LD_dWindShare_Linear",   y = "d_WindShare",     rhs = "z_WindCF * z_WindDist"),
  list(lbl = "LD_dWindShare_Ctrl",     y = "d_WindShare",     rhs = "z_WindCF * z_WindDist + RPS_binding + UtilityDereg + log(NREL_Wind_CapMW)"),
  list(lbl = "CS16_SolarShare_Linear", y = "Gen_Solar_Share", rhs = "z_SolarCF * z_SolarDist + RPS_binding")
)

for (s in ld_specs) {
  f <- as.formula(paste0(s$y, " ~ ", s$rhs))
  m <- feols(f, data = df_ld, vcov = "hetero")
  for (tr in rownames(coeftable(m))) {
    if (tr == "(Intercept)") next
    p4b_res[[length(p4b_res)+1]] <- extract_term(m, tr, s$lbl, "CrossSec_39st", s$y)
  }
}

# Panel models with State + Year FE and Region x Year FE (39 states x 19 yrs = 741)
panel_nrel_specs <- list(
  list(lbl = "Panel_Post08_CFxDist",    y = "Gen_Wind_Share",  rhs = "Post2008:z_WindCF + Post2008:z_WindDist + Post2008:z_WindCF:z_WindDist"),
  list(lbl = "Panel_Post08_CFxLogDist", y = "Gen_Wind_Share",  rhs = "Post2008:z_WindCF + Post2008:z_log_WindDist + Post2008:z_WindCF:z_log_WindDist"),
  list(lbl = "Panel_Year_CFxDist",      y = "Gen_Wind_Share",  rhs = "Year_c:z_WindCF + Year_c:z_WindDist + Year_c:z_WindCF:z_WindDist"),
  list(lbl = "Panel_Year_CFxLogDist",   y = "Gen_Wind_Share",  rhs = "Year_c:z_WindCF + Year_c:z_log_WindDist + Year_c:z_WindCF:z_log_WindDist"),
  list(lbl = "Panel_Year_WindPC",       y = "Gen_Wind_MWh_pc", rhs = "Year_c:z_WindCF + Year_c:z_WindDist + Year_c:z_WindCF:z_WindDist"),
  list(lbl = "Panel_RPSxDist",          y = "Gen_Wind_Share",  rhs = "RPS_binding + RPS_binding:z_WindDist + RPS_binding:z_WindCF"),
  list(lbl = "Panel_RPSxCFxDist",       y = "Gen_Wind_Share",  rhs = "RPS_binding * z_WindCF * z_WindDist - z_WindCF - z_WindDist - z_WindCF:z_WindDist"),
  list(lbl = "Panel_Year_Solar",        y = "Gen_Solar_Share", rhs = "Year_c:z_SolarCF + Year_c:z_SolarDist + Year_c:z_SolarCF:z_SolarDist")
)

for (s in panel_nrel_specs) {
  for (sp in c("S1_TWFE", "S2_RegYr")) {
    fe <- fe_specs[[sp]]
    f <- as.formula(paste0(s$y, " ~ ", s$rhs, " | ", fe))
    m <- feols(f, data = df_nrel, vcov = ~State)
    for (tr in rownames(coeftable(m))) {
      p4b_res[[length(p4b_res)+1]] <- extract_term(m, tr, s$lbl, sp, s$y)
    }
  }
}
p4b_df <- bind_rows(p4b_res)
write.csv(p4b_df, file.path(out_dir, "hunt10_p4b_transmission_bottlenecks.csv"), row.names = FALSE)

cat("\n--- Pillar 4B: NREL Transmission Bottlenecks Results ---\n")
print(p4b_df %>% filter(p < 0.15) %>% select(label, spec, outcome, term, est, se, t, p, n), n = 60)

cat("\n=== PASS 1 COMPLETE! All summary CSVs written to awh/outputs/hunt10_*.csv ===\n")
