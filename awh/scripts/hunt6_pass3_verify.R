#!/usr/bin/env Rscript
# ==============================================================================
# AWH Hunter 6 — Pass 3 Stress Tests on Top APSR Candidates
# STRICT HOLDOUT RULE: in_discovery == TRUE ONLY (40 states, 1998-2016, N=760)
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 165)

repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir   <- file.path(repo_root, "awh/outputs")

raw_panel <- readRDS(file.path(repo_root, "awh/data_cache/master_panel.rds"))
disc <- raw_panel %>%
  filter(in_discovery == TRUE) %>%
  arrange(State, Year)

stopifnot(nrow(disc) == 760, length(unique(disc$State)) == 40, max(disc$Year) == 2016, !any(disc$holdout_state))

# Add ideology tercile and transforms
ideo_terc <- disc %>%
  group_by(State) %>%
  summarise(Base_Ideology = first(Base_Ideology), .groups = "drop") %>%
  mutate(Ideo_Tercile = case_when(
    ntile(Base_Ideology, 3) == 1 ~ "1_Blue",
    ntile(Base_Ideology, 3) == 2 ~ "2_Purple",
    ntile(Base_Ideology, 3) == 3 ~ "3_Red"
  ))

disc <- disc %>%
  left_join(ideo_terc %>% select(State, Ideo_Tercile), by = "State") %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    log_EPC          = log(EmissionsPerCapita_tCO2),
    log_ElecCO2      = log(Elec_CO2_pc),
    log_ElecCI       = log(Elec_CarbonIntensity_t_per_MWh),
    log_RGDPpc       = log(RealGDPPerCapita_2012USD),
    log_ElecPrice    = log(ElecPrice_cents_kWh),
    log_JobsPC       = log(JobsPerCapita),
    log_WagesPW      = log(WagesPerWorker),
    ElecRetailCons_MWh = ElecRetailCons_BBtu * 293.07107,
    Gen_Total_MWh_pc   = Gen_Total_MWh / (Pop_Thousands * 1000),
    RetailCons_MWh_pc  = ElecRetailCons_MWh / (Pop_Thousands * 1000),
    log_GenPC          = log(Gen_Total_MWh_pc),
    log_GenToCons      = log(Gen_Total_MWh / ElecRetailCons_MWh),
    log_RetailPC       = log(RetailCons_MWh_pc),
    Base_ElecCO2       = Elec_CO2_pc[Year == 1998],
    Base_logElecCO2    = log(Base_ElecCO2),
    Pol_lead1          = lead(Polarization, 1),
    Pol_lead2          = lead(Polarization, 2),
    RPS_binding_lag1   = lag(RPS_binding, 1),
    IRT_neg            = pmin(climate_irt_lag1, 0),
    IRT_pos            = pmax(climate_irt_lag1, 0)
  ) %>%
  ungroup()

cat("==============================================================================\n")
cat("STRESS TEST 1: Polarization_lag1 x Base_Ideology ON CLIMATE POLICY\n")
cat("==============================================================================\n")

pol_stress <- map_dfr(c("climate_irt", "RPS_binding", "EERS_target", "GasTax", "log_ElecCO2", "log_EPC"), function(dv) {
  m_base <- feols(as.formula(paste(dv, "~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc | State + Year")), data = disc, vcov = ~State)
  m_reg  <- feols(as.formula(paste(dv, "~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc | State + CensusRegion^Year")), data = disc, vcov = ~State)
  # CRITICAL TEST: Control for Base_Ideology x Year FE (does blue-vs-red secular divergence explain it away?!)
  m_byr  <- feols(as.formula(paste(dv, "~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc + i(Year, Base_Ideology) | State + Year")), data = disc, vcov = ~State)
  m_tyr  <- feols(as.formula(paste(dv, "~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc | State + Ideo_Tercile^Year")), data = disc, vcov = ~State)
  m_noCACO <- feols(as.formula(paste(dv, "~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc | State + Year")), data = disc %>% filter(!State %in% c("CA", "CO")), vcov = ~State)
  # Distributed lead/lag check: include BOTH Pol_lag1*Base_Ideology and Pol_lead1*Base_Ideology
  m_lead <- feols(as.formula(paste(dv, "~ Polarization_lag1 * Base_Ideology + Pol_lead1 * Base_Ideology + Ideology_lag1 + log_RGDPpc | State + Year")), data = disc, vcov = ~State)

  # LOSO on base spec
  loso_p <- map_dbl(unique(disc$State), function(st) {
    mi <- feols(as.formula(paste(dv, "~ Polarization_lag1 * Base_Ideology + Ideology_lag1 + log_RGDPpc | State + Year")),
                data = disc %>% filter(State != st), vcov = ~State)
    pvalue(mi)["Polarization_lag1:Base_Ideology"]
  })

  trm <- "Polarization_lag1:Base_Ideology"
  tibble(
    dv = dv,
    b_base = round(coef(m_base)[trm], 3), p_base = round(pvalue(m_base)[trm], 4),
    loso_sig05 = sum(loso_p < 0.05),
    b_regyr = round(coef(m_reg)[trm], 3), p_regyr = round(pvalue(m_reg)[trm], 4),
    b_BaseIdeoXYr = round(coef(m_byr)[trm], 3), p_BaseIdeoXYr = round(pvalue(m_byr)[trm], 4),
    b_TercXYr = round(coef(m_tyr)[trm], 3), p_TercXYr = round(pvalue(m_tyr)[trm], 4),
    b_noCACO = round(coef(m_noCACO)[trm], 3), p_noCACO = round(pvalue(m_noCACO)[trm], 4),
    b_lag_joint = round(coef(m_lead)[trm], 3), p_lag_joint = round(pvalue(m_lead)[trm], 4),
    b_lead_joint = round(coef(m_lead)["Base_Ideology:Pol_lead1"], 3), p_lead_joint = round(pvalue(m_lead)["Base_Ideology:Pol_lead1"], 4)
  )
})
print(pol_stress, width = 165)

# Also check simple slopes within Blue, Purple, and Red terciles separately!
cat("\nSimple slopes of Polarization_lag1 within each Baseline Ideology Tercile (separate TWFE):\n")
for (dv in c("climate_irt", "RPS_binding", "EERS_target", "GasTax")) {
  cat("  DV:", dv, "\n")
  for (trc in c("1_Blue", "2_Purple", "3_Red")) {
    m <- feols(as.formula(paste(dv, "~ Polarization_lag1 + Ideology_lag1 + log_RGDPpc | State + Year")),
               data = disc %>% filter(Ideo_Tercile == trc), vcov = ~State)
    cat(sprintf("    %-10s (n=%d): b_Pol = %8.4f (se=%6.4f, p=%.4f) | b_Ideo = %8.4f (p=%.4f)\n",
                trc, nobs(m), coef(m)["Polarization_lag1"], se(m)["Polarization_lag1"], pvalue(m)["Polarization_lag1"],
                coef(m)["Ideology_lag1"], pvalue(m)["Ideology_lag1"]))
  }
}

write.csv(pol_stress, file.path(out_dir, "hunt6_polarization_interaction_stress.csv"), row.names = FALSE)

cat("\n==============================================================================\n")
cat("STRESS TEST 2: TONNAGE VS PERCENTAGE PARADOX & climate_irt -> log(Elec_CO2_pc)\n")
cat("==============================================================================\n")

# Raw tons/capita vs % cuts by Ideology Tercile and High-IRT status (1998-2016 and 2005-2016)
ton_pct <- disc %>%
  filter(Year %in% c(1998, 2005, 2016)) %>%
  group_by(State) %>%
  summarise(
    Ideo_Tercile = first(Ideo_Tercile),
    High_IRT_2016 = climate_irt[Year == 2016] >= 1.5,
    Elec_98 = Elec_CO2_pc[Year == 1998],
    Elec_05 = Elec_CO2_pc[Year == 2005],
    Elec_16 = Elec_CO2_pc[Year == 2016],
    EPC_98  = EmissionsPerCapita_tCO2[Year == 1998],
    EPC_05  = EmissionsPerCapita_tCO2[Year == 2005],
    EPC_16  = EmissionsPerCapita_tCO2[Year == 2016],
    Pop_98  = Pop_Thousands[Year == 1998],
    Pop_05  = Pop_Thousands[Year == 2005],
    Pop_16  = Pop_Thousands[Year == 2016],
    ElecMMT_98 = Elec_CO2_MMT[Year == 1998],
    ElecMMT_05 = Elec_CO2_MMT[Year == 2005],
    ElecMMT_16 = Elec_CO2_MMT[Year == 2016],
    TotMMT_98  = TotalCO2_SEDS_MMT[Year == 1998],
    TotMMT_05  = TotalCO2_SEDS_MMT[Year == 2005],
    TotMMT_16  = TotalCO2_SEDS_MMT[Year == 2016],
    d_Elec_tons_98_16 = Elec_16 - Elec_98,
    d_Elec_pct_98_16  = 100 * (Elec_16 / Elec_98 - 1),
    d_Elec_tons_05_16 = Elec_16 - Elec_05,
    d_Elec_pct_05_16  = 100 * (Elec_16 / Elec_05 - 1),
    d_EPC_tons_98_16  = EPC_16 - EPC_98,
    d_EPC_pct_98_16   = 100 * (EPC_16 / EPC_98 - 1),
    .groups = "drop"
  )

cat("2A. Tonnage vs Percentage Cuts in Electric CO2 & Total CO2 (1998-2016) by High-IRT (>=1.5, n=9) vs Rest (n=31):\n")
print(ton_pct %>% group_by(High_IRT_2016) %>%
        summarise(
          n = n(),
          Elec98_mean = round(mean(Elec_98), 2),
          Elec16_mean = round(mean(Elec_16), 2),
          d_Elec_tons_mn = round(mean(d_Elec_tons_98_16), 2),
          d_Elec_tons_md = round(median(d_Elec_tons_98_16), 2),
          d_Elec_pct_mn  = round(mean(d_Elec_pct_98_16), 1),
          d_Elec_pct_md  = round(median(d_Elec_pct_98_16), 1),
          agg_d_Elec_tpc = round(sum(ElecMMT_16)/sum(Pop_16)*1000 - sum(ElecMMT_98)/sum(Pop_98)*1000, 2),
          agg_d_Elec_pct = round(100 * ((sum(ElecMMT_16)/sum(Pop_16)) / (sum(ElecMMT_98)/sum(Pop_98)) - 1), 1),
          agg_d_EPC_tpc  = round(sum(TotMMT_16)/sum(Pop_16)*1000 - sum(TotMMT_98)/sum(Pop_98)*1000, 2),
          agg_d_EPC_pct  = round(100 * ((sum(TotMMT_16)/sum(Pop_16)) / (sum(TotMMT_98)/sum(Pop_98)) - 1), 1)
        ), width = 165)

cat("\n2B. Same Tonnage vs Percentage comparison by Baseline Ideology Tercile:\n")
print(ton_pct %>% group_by(Ideo_Tercile) %>%
        summarise(
          n = n(),
          Elec98_mean = round(mean(Elec_98), 2),
          d_Elec_tons_mn = round(mean(d_Elec_tons_98_16), 2),
          d_Elec_pct_md  = round(median(d_Elec_pct_98_16), 1),
          agg_Elec98_tpc = round(sum(ElecMMT_98)/sum(Pop_98)*1000, 2),
          agg_d_Elec_tpc = round(sum(ElecMMT_16)/sum(Pop_16)*1000 - sum(ElecMMT_98)/sum(Pop_98)*1000, 2),
          agg_d_Elec_pct = round(100 * ((sum(ElecMMT_16)/sum(Pop_16)) / (sum(ElecMMT_98)/sum(Pop_98)) - 1), 1),
          agg_d_EPC_tpc  = round(sum(TotMMT_16)/sum(Pop_16)*1000 - sum(TotMMT_98)/sum(Pop_98)*1000, 2),
          agg_d_EPC_pct  = round(100 * ((sum(TotMMT_16)/sum(Pop_16)) / (sum(TotMMT_98)/sum(Pop_98)) - 1), 1)
        ), width = 165)

cat("\n2C. Stress-testing climate_irt_lag1 -> log(Elec_CO2_pc) & log_ElecCI with Baseline x Year & State Trends:\n")
for (dv in c("log_ElecCO2", "log_ElecCI", "log_GenPC", "log_RetailPC", "Elec_CO2_pc")) {
  m0   <- feols(as.formula(paste(dv, "~ climate_irt_lag1 | State + Year")), data = disc, vcov = ~State)
  m_bi <- feols(as.formula(paste(dv, "~ climate_irt_lag1 + i(Year, Base_Ideology) | State + Year")), data = disc, vcov = ~State)
  m_be <- feols(as.formula(paste(dv, "~ climate_irt_lag1 + i(Year, Base_logElecCO2) | State + Year")), data = disc, vcov = ~State)
  m_tr <- feols(as.formula(paste(dv, "~ climate_irt_lag1 | State[Year] + Year")), data = disc, vcov = ~State)
  cat(sprintf("  %-13s | TWFE=%7.4f(p=%.4f) | +BaseIdeoXYr=%7.4f(p=%.4f) | +BaseElecXYr=%7.4f(p=%.4f) | +StateTrends=%7.4f(p=%.4f)\n",
              dv,
              coef(m0)[1], pvalue(m0)[1],
              coef(m_bi)[1], pvalue(m_bi)[1],
              coef(m_be)[1], pvalue(m_be)[1],
              coef(m_tr)[1], pvalue(m_tr)[1]))
}

cat("\n==============================================================================\n")
cat("STRESS TEST 3: EQUIVALENCE BOUNDS FOR ECONOMIC NULLS (NO-ND & FULL)\n")
cat("==============================================================================\n")

equiv_tbl <- map_dfr(c("log_RGDPpc", "JobsPerCapita", "log_JobsPC", "WagesPerWorker", "log_WagesPW",
                       "ElecPrice_cents_kWh", "log_ElecPrice", "Emp_Manufacturing_Share"), function(dv) {
  d_noND <- disc %>% filter(State != "ND")
  m_irt_all  <- feols(as.formula(paste(dv, "~ climate_irt_lag1 | State + Year")), data = disc, vcov = ~State)
  m_irt_noND <- feols(as.formula(paste(dv, "~ climate_irt_lag1 | State + Year")), data = d_noND, vcov = ~State)
  m_rps_all  <- feols(as.formula(paste(dv, "~ RPS_binding_lag1 | State + Year")), data = disc, vcov = ~State)

  sd_irt <- sd(disc$climate_irt_lag1, na.rm = TRUE)
  sd_rps <- sd(disc$RPS_binding_lag1, na.rm = TRUE)

  fmt <- function(m, xsd) {
    b <- unname(coef(m)[1]); s <- unname(se(m)[1]); p <- unname(pvalue(m)[1])
    tc <- qt(0.975, df = degrees_freedom(m, "t"))
    c(est = round(b * xsd, 4), lo = round((b - tc * s) * xsd, 4), hi = round((b + tc * s) * xsd, 4), p = round(p, 4))
  }
  r1 <- fmt(m_irt_all, sd_irt)
  r2 <- fmt(m_irt_noND, sd_irt)
  r3 <- fmt(m_rps_all, sd_rps)
  tibble(
    dv = dv,
    IRT_all_1sd  = sprintf("%.4f [%.4f, %.4f] p=%.3f", r1["est"], r1["lo"], r1["hi"], r1["p"]),
    IRT_noND_1sd = sprintf("%.4f [%.4f, %.4f] p=%.3f", r2["est"], r2["lo"], r2["hi"], r2["p"]),
    RPS_all_1sd  = sprintf("%.4f [%.4f, %.4f] p=%.3f", r3["est"], r3["lo"], r3["hi"], r3["p"])
  )
})
print(equiv_tbl, width = 165)

write.csv(equiv_tbl, file.path(out_dir, "hunt6_economic_equivalence_bounds.csv"), row.names = FALSE)

cat("\n==============================================================================\n")
cat("STRESS TEST 4: NEBRASKA & COLORADO & NORTH DAKOTA ANATOMY\n")
cat("==============================================================================\n")
cat("Why NE moves log_EPC ~ Polarization_lag1 from 0.0373 to 0.0058 (85% drop):\n")
print(disc %>% filter(State == "NE") %>%
        select(State, Year, Polarization, Ideology, EmissionsPerCapita_tCO2, Elec_CO2_pc, Gen_Coal_Share, Gen_Wind_Share) %>%
        filter(Year %in% c(1998, 2002, 2006, 2010, 2014, 2016)))

cat("\nWhy ND moves economic regressions on climate_irt_lag1 (Bakken boom 2006-2016):\n")
print(disc %>% filter(State == "ND") %>%
        select(State, Year, climate_irt, OilProd_pc_MMBtu, RealGDPPerCapita_2012USD, JobsPerCapita, WagesPerWorker, Emp_Mining_Share, NonElec_CO2_pc) %>%
        filter(Year %in% c(1999, 2005, 2008, 2011, 2014, 2016)))

cat("\nWhy CO drives 12.5% of Polarization & 10.4% of Ideology within-TWFE variance:\n")
print(disc %>% filter(State == "CO") %>%
        select(State, Year, Ideology, Polarization, LegControl, climate_irt, RPS_binding, Gen_Coal_Share, Gen_Wind_Share) %>%
        filter(Year %in% c(1998, 2002, 2005, 2008, 2011, 2014, 2016)))

cat("\n=== PASS 3 STRESS TESTS COMPLETE ===\n")
