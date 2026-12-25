#!/usr/bin/env Rscript
# ==============================================================================
# RED-TEAM R3 — TARGET 1: C2b (UTILITY-SCALE vs. ROOFTOP SOLAR BIFURCATION)
#
# Estimands & Design:
#   1. Descriptives & Positivity Audit (all 50 states, 1998-2020; SEDS thermal check;
#      policy & price overlap with Base_Ideology & SolarCF)
#   2. Within-State Paired-Outcome Bifurcation:
#      - Diff_UtilMinusRes_log1p  = log1p(Util_pc) - log1p(Res_pc)
#      - Diff_UtilMinusDist_log1p = log1p(Util_pc) - log1p(Dist_pc)
#      - Diff_UtilMinusRes_asinh  = asinh(Util_pc) - asinh(Res_pc)
#      - Diff_UtilMinusRes_asinh10= asinh(10*Util_pc) - asinh(10*Res_pc)
#      - Diff_LogMWh_vs_ResPV     = log1p(Gen_Solar_MWh_pc) - log1p(Res_PV_pc)
#      - Util_Share_Total         = Util_BBtu / (Util_BBtu + Dist_BBtu)  [scale-free!]
#      - Util_Share_UtilRes       = Util_BBtu / (Util_BBtu + Res_BBtu)   [scale-free!]
#      - Stacked PPML (fepois) with State^Year FE: exact multiplicative log-ratio!
#   3. Full Identification & Generalization Grid:
#      - Cross-sections (2016-2020 mean & change, 2020 level) on Full 48, Full 50,
#        Disc 39, Holdout A (9 contiguous + 10 w/ HI), Drop CA/HI/NV/AZ,
#        Drop CA/HI/NV/AZ/MA/NJ
#      - Panel DiD (Delta Wave17-20 vs 08-16, and Wave17-20 vs Pre08):
#        State+RegYr, State+Year, State+DivYr, 107 Border Pairs (PairID^Year+State),
#        Disc 39, Holdout A 9, Drop CA/HI/NV/AZ, Drop CA/HI/NV/AZ/MA/NJ
#      - 48/48 LOSO, 4/4 LORO, B=500 Permutation RI (Global & Within-Region)
#   4. Mechanism Horse-Race:
#      - Retail Electricity Price (ESRCD = Price_Elec_Res, & Res/Ind spread)
#      - Net Metering (netmeter_yearadopted_21), Solar Tax Credit
#        (w_environment_solar_taxcredit_21), PACE (pace_21), Community Solar,
#        RPS_binding, climate_irt, PctUrban_2010, NREL_Solar_CapMW
#      - vs. Base_Ideology & UnifiedRep
#   5. Placebo Wave Breaks (2004-2007 vs 1998-2003; 2012-2016 vs 2008-2011;
#      2017-2020 vs 2012-2016), Event Study, and sensemakr RV_q / RV_qa.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999, width = 180)
setFixest_notes(FALSE)
set.seed(20261225)

out_dir <- "awh/outputs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

raw <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds") %>%
  arrange(State, Year)
borders <- read_csv("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/state_borders.csv",
                    show_col_types = FALSE)

# Discovery-anchored standardization (2000 cross-section for time-invariant, discovery panel for TV)
disc_st <- raw %>% filter(in_discovery, Year == 2000L)
disc_pan <- raw %>% filter(in_discovery)
scale_ref <- function(x, ref) (x - mean(ref, na.rm = TRUE)) / sd(ref, na.rm = TRUE)

d <- raw %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    # Pre-PV thermal baseline (2000-2005 average of residential solar, which is solar water/pool thermal)
    Res_Thermal_Base0005  = mean(Solar_Res_pc_MMBtu[Year >= 2000 & Year <= 2005], na.rm = TRUE),
    Dist_Thermal_Base0005 = mean(Solar_Dist_pc_MMBtu[Year >= 2000 & Year <= 2005], na.rm = TRUE),
    Res_PV_pc             = pmax(0, Solar_Res_pc_MMBtu - Res_Thermal_Base0005),
    Dist_PV_pc            = pmax(0, Solar_Dist_pc_MMBtu - Dist_Thermal_Base0005),

    # Predetermined 2000-2005 baseline retail price & price spread & policies
    Base_Price_Res_0005   = mean(log(Price_Elec_Res)[Year >= 2000 & Year <= 2005], na.rm = TRUE),
    Base_Price_Ind_0005   = mean(log(Price_Elec_Ind)[Year >= 2000 & Year <= 2005], na.rm = TRUE),
    Base_Price_Spread0005 = mean(log(Price_Elec_Res / Price_Elec_Ind)[Year >= 2000 & Year <= 2005], na.rm = TRUE),
    Price_Res_2015        = log(Price_Elec_Res[Year == 2015][1]),
    Price_Res_2016        = log(Price_Elec_Res[Year == 2016][1]),
    NetMeter_2015         = netmeter_yearadopted_21[Year == 2015][1],
    SolarTax_2015         = as.integer(w_environment_solar_taxcredit_21[Year == 2015][1] > 0),
    SolarTax_any_15       = as.integer(w_environment_solar_taxcredit_21[Year == 2015][1] > 0),
    SolarTax_ord_2015     = w_environment_solar_taxcredit_21[Year == 2015][1],
    PACE_2015             = as.integer(pace_21[Year == 2015][1] > 0),
    CommSolar_2015        = ifelse(is.na(community_solar[Year == 2015][1]), 0L, as.integer(community_solar[Year == 2015][1] > 0)),
    RPS_2015              = RPS_binding[Year == 2015][1],
    UnifiedRep_2015       = UnifiedRep[Year == 2015][1],

    # Time-varying lagged covariates
    log_Price_Res_lag1    = lag(log(Price_Elec_Res), 1),
    log_Price_Ind_lag1    = lag(log(Price_Elec_Ind), 1),
    log_Price_Spread_lag1 = lag(log(Price_Elec_Res / Price_Elec_Ind), 1),
    NetMeter_lag1         = lag(netmeter_yearadopted_21, 1),
    SolarTax_any_lag1     = lag(as.integer(w_environment_solar_taxcredit_21 > 0), 1),
    SolarTax_ord_lag1     = lag(w_environment_solar_taxcredit_21, 1),
    PACE_lag1             = lag(as.integer(pace_21 > 0), 1),
    Decoupl_lag1          = lag(as.integer(w4_electric_decoupling_21 > 0), 1),
    RPS_binding_lag1      = lag(RPS_binding, 1),
    climate_irt_lag1      = lag(climate_irt, 1),
    UnifiedRep_lag1_c     = lag(UnifiedRep, 1)
  ) %>%
  ungroup() %>%
  mutate(
    # Outcomes
    Util_pc     = Solar_Util_pc_MMBtu,
    Res_pc      = Solar_Res_pc_MMBtu,
    Dist_pc     = Solar_Dist_pc_MMBtu,
    GenSol_pc   = pmax(0, Gen_Solar_MWh_pc),

    Util_log1p  = log1p(Util_pc),
    Res_log1p   = log1p(Res_pc),
    Dist_log1p  = log1p(Dist_pc),
    ResPV_log1p = log1p(Res_PV_pc),
    GenSol_log1p= log1p(GenSol_pc),

    # Paired within-state differences
    Diff_UtilRes_log1p    = log1p(Util_pc) - log1p(Res_pc),
    Diff_UtilDist_log1p   = log1p(Util_pc) - log1p(Dist_pc),
    Diff_UtilResPV_log1p  = log1p(Util_pc) - log1p(Res_PV_pc),
    Diff_UtilRes_asinh    = asinh(Util_pc) - asinh(Res_pc),
    Diff_UtilRes_asinh10  = asinh(10 * Util_pc) - asinh(10 * Res_pc),
    Diff_GenMWh_ResPV_log = log1p(GenSol_pc) - log1p(Res_PV_pc),
    # Scale-free within-state utility share of total solar (in [0, 1])
    Total_Solar_BBtu_clean = Solar_Util_BBtu + Solar_Dist_BBtu,
    Util_Share_Total       = ifelse(Total_Solar_BBtu_clean > 0, Solar_Util_BBtu / Total_Solar_BBtu_clean, NA_real_),
    Util_Share_UtilRes     = ifelse((Solar_Util_BBtu + Solar_Res_BBtu) > 0, Solar_Util_BBtu / (Solar_Util_BBtu + Solar_Res_BBtu), NA_real_),
    Util_Share_PV          = ifelse((Util_pc + Res_PV_pc) > 0.01, Util_pc / (Util_pc + Res_PV_pc), NA_real_),

    # Standardized covariates (Discovery-anchored)
    z_SolarCF    = scale_ref(NREL_Solar_MeanCF, disc_st$NREL_Solar_MeanCF),
    z_Base_Ideo  = scale_ref(Base_Ideology,     disc_st$Base_Ideology),
    z_PctUrban   = scale_ref(PctUrban_2010,     disc_st$PctUrban_2010),
    z_SolarCapMW = scale_ref(log(NREL_Solar_CapMW), log(disc_st$NREL_Solar_CapMW)),
    z_BasePrice  = scale_ref(Base_Price_Res_0005,   disc_pan %>% filter(Year == 2000) %>% pull(Price_Elec_Res) %>% log()),
    z_PriceRes_lag1 = scale_ref(log_Price_Res_lag1, log(disc_pan$Price_Elec_Res)),
    z_PriceSpd_lag1 = scale_ref(log_Price_Spread_lag1, log(disc_pan$Price_Elec_Res / disc_pan$Price_Elec_Ind)),
    SolarIdeo    = z_SolarCF * z_Base_Ideo,
    SolarUrb     = z_SolarCF * z_PctUrban,

    Post2008     = as.integer(Year >= 2008L),
    Post08_16    = as.integer(Year >= 2008L & Year <= 2016L),
    Wave17_20    = as.integer(Year >= 2017L),
    Wave12_16    = as.integer(Year >= 2012L & Year <= 2016L),
    Post2012     = as.integer(Year >= 2012L),
    log_RGDPpc   = log(RealGDPPerCapita_2012USD)
  )

# Compute state-level z-scores for 2015 predetermined mechanisms (discovery-anchored)
d15_disc <- d %>% filter(Year == 2015L, in_discovery)
d <- d %>%
  mutate(
    z_Price15 = scale_ref(Price_Res_2015, d15_disc$Price_Res_2015),
    z_RPS15   = scale_ref(RPS_2015,       d15_disc$RPS_2015)
  )

c48 <- d %>% filter(!is.na(NREL_Solar_MeanCF))
stopifnot(n_distinct(c48$State) == 48L, n_distinct(d$State) == 50L)

# ==============================================================================
# PART 1: DESCRIPTIVES & POSITIVITY AUDIT
# ==============================================================================
cat("==============================================================================\n")
cat("PART 1: C2b DESCRIPTIVES & POSITIVITY AUDIT\n")
cat("==============================================================================\n")

desc_20 <- d %>%
  filter(Year == 2020L) %>%
  select(State, holdout_state, CensusRegion, NREL_Solar_MeanCF, Base_Ideology, UnifiedRep,
         PctUrban_2010, Price_Elec_Res, Price_Elec_Ind, netmeter_yearadopted_21,
         w_environment_solar_taxcredit_21, pace_21, community_solar, RPS_binding,
         Util_pc, Res_pc, Res_PV_pc, Dist_pc, GenSol_pc,
         Diff_UtilRes_log1p, Util_Share_Total, Util_Share_UtilRes, Util_Share_PV)
write_csv(desc_20, file.path(out_dir, "redteam_r3_c2b_01_descriptives_2020.csv"))

# Correlation matrix among predictors in 2015-2020 (positivity / collinearity check!)
cs_1620 <- d %>%
  filter(Year >= 2016L, Year <= 2020L) %>%
  group_by(State, holdout_state, CensusRegion) %>%
  summarise(
    NREL_Solar_MeanCF = first(NREL_Solar_MeanCF),
    z_SolarCF         = first(z_SolarCF),
    z_Base_Ideo       = first(z_Base_Ideo),
    z_PctUrban        = first(z_PctUrban),
    z_SolarCapMW      = first(z_SolarCapMW),
    Base_Ideology     = first(Base_Ideology),
    z_Price15         = first(z_Price15),
    Price_Elec_Res_m  = mean(Price_Elec_Res, na.rm = TRUE),
    log_Price_Res_m   = mean(log(Price_Elec_Res), na.rm = TRUE),
    log_Spread_m      = mean(log(Price_Elec_Res / Price_Elec_Ind), na.rm = TRUE),
    NetMeter_m        = mean(netmeter_yearadopted_21, na.rm = TRUE),
    NetMeter_2015     = first(NetMeter_2015),
    SolarTax_any_15   = first(SolarTax_2015),
    SolarTax_ord_15   = first(SolarTax_ord_2015),
    PACE_15           = first(PACE_2015),
    CommSolar_15      = first(CommSolar_2015),
    UnifiedRep_m      = mean(UnifiedRep, na.rm = TRUE),
    RPS_15            = first(RPS_2015),
    z_RPS15           = first(z_RPS15),
    # 2016-2020 average levels
    Util_log1p_m      = mean(Util_log1p, na.rm = TRUE),
    Res_log1p_m       = mean(Res_log1p, na.rm = TRUE),
    ResPV_log1p_m     = mean(ResPV_log1p, na.rm = TRUE),
    Dist_log1p_m      = mean(Dist_log1p, na.rm = TRUE),
    Diff_UtilRes_m    = mean(Diff_UtilRes_log1p, na.rm = TRUE),
    Diff_UtilDist_m   = mean(Diff_UtilDist_log1p, na.rm = TRUE),
    Diff_UtilResPV_m  = mean(Diff_UtilResPV_log1p, na.rm = TRUE),
    Diff_asinh_m      = mean(Diff_UtilRes_asinh, na.rm = TRUE),
    Diff_asinh10_m    = mean(Diff_UtilRes_asinh10, na.rm = TRUE),
    Util_Share_Tot_m  = mean(Util_Share_Total, na.rm = TRUE),
    Util_Share_UR_m   = mean(Util_Share_UtilRes, na.rm = TRUE),
    Util_Share_PV_m   = mean(Util_Share_PV, na.rm = TRUE),
    # 2020 levels
    Util_Share_Tot_20 = Util_Share_Total[Year == 2020L],
    Util_Share_UR_20  = Util_Share_UtilRes[Year == 2020L],
    Util_Share_PV_20  = Util_Share_PV[Year == 2020L],
    Diff_UtilRes_20   = Diff_UtilRes_log1p[Year == 2020L],
    # 2016 -> 2020 changes
    d_Util_log1p      = Util_log1p[Year == 2020L] - Util_log1p[Year == 2016L],
    d_Res_log1p       = Res_log1p[Year == 2020L]  - Res_log1p[Year == 2016L],
    d_ResPV_log1p     = ResPV_log1p[Year == 2020L]- ResPV_log1p[Year == 2016L],
    d_Dist_log1p      = Dist_log1p[Year == 2020L] - Dist_log1p[Year == 2016L],
    d_Diff_UtilRes    = Diff_UtilRes_log1p[Year == 2020L] - Diff_UtilRes_log1p[Year == 2016L],
    d_Diff_UtilDist   = Diff_UtilDist_log1p[Year == 2020L] - Diff_UtilDist_log1p[Year == 2016L],
    d_Diff_UtilResPV  = Diff_UtilResPV_log1p[Year == 2020L] - Diff_UtilResPV_log1p[Year == 2016L],
    d_Diff_asinh      = Diff_UtilRes_asinh[Year == 2020L] - Diff_UtilRes_asinh[Year == 2016L],
    d_Util_Share_Tot  = Util_Share_Total[Year == 2020L] - Util_Share_Total[Year == 2016L],
    .groups = "drop"
  )

cat("\n--- Predictor Correlation Matrix (48 Contiguous States, 2016-2020) ---\n")
cor_mat <- cs_1620 %>%
  filter(!is.na(z_SolarCF)) %>%
  select(z_Base_Ideo, UnifiedRep_m, z_SolarCF, z_Price15, log_Spread_m, NetMeter_2015,
         SolarTax_any_15, z_RPS15, z_PctUrban, z_SolarCapMW, Util_Share_Tot_20, Diff_UtilRes_20) %>%
  cor(use = "pairwise.complete.obs")
print(round(cor_mat, 3))

cat("\n--- Policy Coverage in 2015 & 2020 (All 50 states) ---\n")
cat("NetMeter==1 in 2015:", sum(cs_1620$NetMeter_2015 == 1, na.rm=TRUE), "/ 50; in 2020:", sum(desc_20$netmeter_yearadopted_21 == 1, na.rm=TRUE), "/ 50\n")
cat("SolarTax>0  in 2015:", sum(cs_1620$SolarTax_any_15 == 1, na.rm=TRUE), "/ 50; in 2020:", sum(desc_20$w_environment_solar_taxcredit_21 > 0, na.rm=TRUE), "/ 50\n")
cat("PACE>0      in 2015:", sum(cs_1620$PACE_15 == 1, na.rm=TRUE), "/ 50; in 2020:", sum(desc_20$pace_21 > 0, na.rm=TRUE), "/ 50\n")
cat("CommSolar>0 in 2015:", sum(cs_1620$CommSolar_15 == 1, na.rm=TRUE), "/ 50; in 2020:", sum(desc_20$community_solar > 0, na.rm=TRUE), "/ 50\n")

# ==============================================================================
# PART 2: WITHIN-STATE PAIRED-OUTCOME BIFURCATION (CROSS-SECTION + PANEL + PPML)
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 2: WITHIN-STATE PAIRED-OUTCOME BIFURCATION (LEVELS, DIFFS, SHARES, PPML)\n")
cat("==============================================================================\n")

# 2A. Cross-Sectional Bifurcation in 2016-2020 (Util_Share & Diff_UtilMinusRes)
# Does Base_Ideology (Red = +) predict HIGHER Util_Share (more utility-scale, less rooftop)?
# Does Price_Elec_Res predict LOWER Util_Share (more rooftop, less utility)?
cs_specs <- list(
  list(nm = "Full50_NoCF",            dat = cs_1620,                                                       use_cf = FALSE),
  list(nm = "Full48_Contig",          dat = cs_1620 %>% filter(!is.na(z_SolarCF)),                         use_cf = TRUE),
  list(nm = "Disc39_Contig",          dat = cs_1620 %>% filter(!is.na(z_SolarCF), !holdout_state),         use_cf = TRUE),
  list(nm = "HoldoutA9_Contig",       dat = cs_1620 %>% filter(!is.na(z_SolarCF), holdout_state),          use_cf = TRUE),
  list(nm = "HoldoutA10_InclHI_NoCF", dat = cs_1620 %>% filter(holdout_state),                             use_cf = FALSE),
  list(nm = "Drop_CAHINVAZ",          dat = cs_1620 %>% filter(!is.na(z_SolarCF), !(State %in% c("CA","HI","NV","AZ"))), use_cf = TRUE),
  list(nm = "Drop_CAHINVAZMANJ",      dat = cs_1620 %>% filter(!is.na(z_SolarCF), !(State %in% c("CA","HI","NV","AZ","MA","NJ"))), use_cf = TRUE)
)

cs_dvs <- c("Util_Share_Tot_20", "Util_Share_Tot_m", "Util_Share_UR_20", "Util_Share_PV_20",
            "Diff_UtilRes_20", "Diff_UtilRes_m", "Diff_UtilDist_m", "Diff_UtilResPV_m",
            "Diff_asinh_m", "Diff_asinh10_m", "d_Diff_UtilRes", "d_Util_Share_Tot",
            "d_Util_log1p", "d_Res_log1p", "d_ResPV_log1p")

cs_rows <- list()
for (sp in cs_specs) {
  for (dv in cs_dvs) {
    # Model 1: Simple Ideology (+ SolarCF if contiguous)
    rhs1 <- if (sp$use_cf) "z_Base_Ideo + z_SolarCF" else "z_Base_Ideo"
    # Model 2: Ideology + SolarCF + PctUrban
    rhs2 <- if (sp$use_cf) "z_Base_Ideo + z_SolarCF + z_PctUrban" else "z_Base_Ideo + z_PctUrban"
    # Model 3: Full Mechanism Horse-Race (Ideology + Retail Price + NetMeter + SolarTax + SolarCF + PctUrban)
    rhs3 <- if (sp$use_cf) {
      "z_Base_Ideo + z_Price15 + NetMeter_2015 + SolarTax_any_15 + z_SolarCF + z_PctUrban"
    } else {
      "z_Base_Ideo + z_Price15 + NetMeter_2015 + SolarTax_any_15 + z_PctUrban"
    }
    for (mcfg in list(list(m="M1_Base", rhs=rhs1), list(m="M2_CtrlUrb", rhs=rhs2), list(m="M3_FullMech", rhs=rhs3))) {
      sub <- sp$dat %>% filter(!is.na(.data[[dv]]))
      if (nrow(sub) < 7) next
      # Skip M3 if too few df in HoldoutA9/10
      if (mcfg$m == "M3_FullMech" && nrow(sub) <= 10) next
      mod <- feols(as.formula(paste0(dv, " ~ ", mcfg$rhs)), data = sub, vcov = "HC1")
      ct <- coeftable(mod)
      for (rn in setdiff(rownames(ct), "(Intercept)")) {
        cs_rows[[length(cs_rows)+1]] <- tibble(
          sample = sp$nm, dv = dv, model = mcfg$m, term = rn,
          est = ct[rn,1], se = ct[rn,2], t = ct[rn,3], p = ct[rn,4],
          n = nobs(mod), r2 = as.numeric(r2(mod, "r2"))
        )
      }
    }
  }
}
df_cs <- bind_rows(cs_rows)
write_csv(df_cs, file.path(out_dir, "redteam_r3_c2b_02a_cross_section_paired.csv"))

cat("\n--- 2A. Cross-Section 2020 & 2016-2020: Base_Ideology on Util_Share_Tot_20 & Diff_UtilRes_20 ---\n")
print(as.data.frame(df_cs %>%
  filter(dv %in% c("Util_Share_Tot_20", "Util_Share_PV_20", "Diff_UtilRes_20", "Diff_asinh10_m", "d_Diff_UtilRes"),
         term %in% c("z_Base_Ideo", "z_Price15", "z_SolarCF", "z_PctUrban", "NetMeter_2015", "SolarTax_any_15"),
         sample %in% c("Full50_NoCF", "Full48_Contig", "HoldoutA9_Contig", "HoldoutA10_InclHI_NoCF", "Drop_CAHINVAZ", "Drop_CAHINVAZMANJ")) %>%
  select(sample, dv, model, term, est, se, p, n, r2) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 2B. Panel DiD on Paired Within-State Outcomes (1998-2020)
# Plus 107 Border Pairs!
pair_c48 <- bind_rows(
  borders %>% transmute(PairID, State = State1),
  borders %>% transmute(PairID, State = State2)
) %>% inner_join(c48, by = "State", relationship = "many-to-many")

panel_specs <- list(
  list(lbl = "Full48_RegYr",       dat = c48,                                                        fe = "State + CensusRegion^Year",   vc = ~State),
  list(lbl = "Full48_TWFE",        dat = c48,                                                        fe = "State + Year",                vc = ~State),
  list(lbl = "Full48_DivYr",       dat = c48,                                                        fe = "State + CensusDivision^Year", vc = ~State),
  list(lbl = "Disc39_RegYr",       dat = c48 %>% filter(!holdout_state),                             fe = "State + CensusRegion^Year",   vc = ~State),
  list(lbl = "HoldoutA9_TWFE",     dat = c48 %>% filter(holdout_state),                              fe = "State + Year",                vc = ~State),
  list(lbl = "HoldoutA10_TWFE_NoCF",dat = d %>% filter(holdout_state),                               fe = "State + Year",                vc = ~State, nocf = TRUE),
  list(lbl = "Drop_CAHINVAZ",      dat = c48 %>% filter(!(State %in% c("CA","HI","NV","AZ"))),       fe = "State + CensusRegion^Year",   vc = ~State),
  list(lbl = "Drop_CAHINVAZMANJ",  dat = c48 %>% filter(!(State %in% c("CA","HI","NV","AZ","MA","NJ"))), fe = "State + CensusRegion^Year", vc = ~State),
  list(lbl = "BorderPairs107",     dat = pair_c48,                                                   fe = "State + PairID^Year",         vc = ~State + PairID),
  list(lbl = "BP107_DropCANVAZ",   dat = pair_c48 %>% filter(!(State %in% c("CA","NV","AZ"))),       fe = "State + PairID^Year",         vc = ~State + PairID)
)

paired_dvs <- c("Util_log1p", "Res_log1p", "ResPV_log1p", "Dist_log1p", "GenSol_log1p",
                "Diff_UtilRes_log1p", "Diff_UtilDist_log1p", "Diff_UtilResPV_log1p",
                "Diff_UtilRes_asinh", "Diff_UtilRes_asinh10", "Diff_GenMWh_ResPV_log",
                "Util_Share_Total", "Util_Share_UtilRes")

pan_rows <- list()
for (sp in panel_specs) {
  nocf <- isTRUE(sp$nocf)
  rhs_del <- if (nocf) {
    "Post2008:z_Base_Ideo + Wave17_20:z_Base_Ideo + Post2008:z_PctUrban + Wave17_20:z_PctUrban"
  } else {
    paste0("Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:SolarIdeo + ",
           "Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:SolarIdeo + ",
           "Post2008:z_PctUrban + Post2008:SolarUrb + Wave17_20:z_PctUrban + Wave17_20:SolarUrb")
  }
  rhs_lvl <- if (nocf) {
    "Post08_16:z_Base_Ideo + Wave17_20:z_Base_Ideo + Post08_16:z_PctUrban + Wave17_20:z_PctUrban"
  } else {
    paste0("Post08_16:z_SolarCF + Post08_16:z_Base_Ideo + Post08_16:SolarIdeo + ",
           "Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:SolarIdeo + ",
           "Post08_16:z_PctUrban + Post08_16:SolarUrb + Wave17_20:z_PctUrban + Wave17_20:SolarUrb")
  }
  for (dv in paired_dvs) {
    sub <- sp$dat %>% filter(!is.na(.data[[dv]]))
    m_del <- tryCatch(feols(as.formula(paste0(dv, " ~ ", rhs_del, " | ", sp$fe)), data = sub, vcov = sp$vc), error = function(e) NULL)
    m_lvl <- tryCatch(feols(as.formula(paste0(dv, " ~ ", rhs_lvl, " | ", sp$fe)), data = sub, vcov = sp$vc), error = function(e) NULL)
    if (!is.null(m_del)) {
      ct <- coeftable(m_del)
      for (rn in rownames(ct)) {
        if (grepl("PctUrban|SolarUrb", rn)) next
        pan_rows[[length(pan_rows)+1]] <- tibble(
          spec = sp$lbl, test = "Delta_Wave17_vs_0816", dv = dv, term = rn,
          est = ct[rn,1], se = ct[rn,2], t = ct[rn,3], p = ct[rn,4], n = nobs(m_del)
        )
      }
    }
    if (!is.null(m_lvl)) {
      ct <- coeftable(m_lvl)
      for (rn in rownames(ct)) {
        if (grepl("PctUrban|SolarUrb", rn)) next
        if (!grepl("Wave17_20", rn)) next
        pan_rows[[length(pan_rows)+1]] <- tibble(
          spec = sp$lbl, test = "Level_Wave17_vs_Pre08", dv = dv, term = rn,
          est = ct[rn,1], se = ct[rn,2], t = ct[rn,3], p = ct[rn,4], n = nobs(m_lvl)
        )
      }
    }
  }
}
df_pan <- bind_rows(pan_rows)
write_csv(df_pan, file.path(out_dir, "redteam_r3_c2b_02b_panel_paired.csv"))

cat("\n--- 2B. Panel Paired Outcomes: Key Terms across Specs (Util_Share_Total, Diff_UtilRes_log1p, Diff_UtilResPV_log1p, Diff_asinh10) ---\n")
print(as.data.frame(df_pan %>%
  filter(dv %in% c("Util_Share_Total", "Diff_UtilRes_log1p", "Diff_UtilResPV_log1p", "Diff_UtilRes_asinh10", "Util_log1p", "ResPV_log1p"),
         spec %in% c("Full48_RegYr", "Disc39_RegYr", "HoldoutA9_TWFE", "HoldoutA10_TWFE_NoCF", "Drop_CAHINVAZ", "Drop_CAHINVAZMANJ", "BorderPairs107"),
         grepl("Wave17_20", term), !grepl("SolarIdeo", term)) %>%
  select(spec, test, dv, term, est, se, p, n) %>%
  arrange(test, dv, term, spec) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 2C. STACKED PPML (Poisson Pseudo-Maximum Likelihood) WITH STATE^YEAR FE!
# In PPML: E[Y_{s,t,k}] = exp(alpha_{s,t} + gamma_{s,k} + delta_{r,t,k} + beta * IsUtil_k * Wave17_20 * X_s)
# alpha_{s,t} (State^Year FE) absorbs EVERY state-year shock; beta is the exact log-ratio bifurcation!
cat("\n--- 2C. STACKED PPML (State^Year FE + State^Type + Reg^Year^Type): Exact Scale-Free Multiplicative Bifurcation ---\n")

make_stacked <- function(dat, res_col = "Res_pc") {
  bind_rows(
    dat %>% mutate(Type = "Util", IsUtil = 1L, Y_sol = Util_pc),
    dat %>% mutate(Type = "Res",  IsUtil = 0L, Y_sol = .data[[res_col]])
  )
}

ppml_rows <- list()
for (res_pair in list(list(lbl="Util_vs_ResRaw", col="Res_pc"),
                      list(lbl="Util_vs_ResPV",  col="Res_PV_pc"),
                      list(lbl="Util_vs_Dist",   col="Dist_pc"))) {
  # Cross-sectional PPML on 2016-2020 (State^Year FE absorbs state-year scale!)
  st_1620_48 <- make_stacked(c48 %>% filter(Year >= 2016L), res_pair$col)
  st_1620_50 <- make_stacked(d   %>% filter(Year >= 2016L), res_pair$col)

  ppml_cfgs <- list(
    list(sp = "PPML_1620_Full48",       dat = st_1620_48,                                                        fe = "State^Year + CensusRegion^Type", fml = "Y_sol ~ IsUtil:z_Base_Ideo + IsUtil:z_SolarCF + IsUtil:z_PctUrban"),
    list(sp = "PPML_1620_Full48_Mech",  dat = st_1620_48,                                                        fe = "State^Year + CensusRegion^Type", fml = "Y_sol ~ IsUtil:z_Base_Ideo + IsUtil:z_Price15 + IsUtil:NetMeter_2015 + IsUtil:SolarTax_any_15 + IsUtil:z_SolarCF + IsUtil:z_PctUrban"),
    list(sp = "PPML_1620_Full50_NoCF",  dat = st_1620_50,                                                        fe = "State^Year + CensusRegion^Type", fml = "Y_sol ~ IsUtil:z_Base_Ideo + IsUtil:z_PctUrban"),
    list(sp = "PPML_1620_Full50_Mech",  dat = st_1620_50,                                                        fe = "State^Year + CensusRegion^Type", fml = "Y_sol ~ IsUtil:z_Base_Ideo + IsUtil:z_Price15 + IsUtil:NetMeter_2015 + IsUtil:SolarTax_any_15 + IsUtil:z_PctUrban"),
    list(sp = "PPML_1620_Disc39",       dat = st_1620_48 %>% filter(!holdout_state),                             fe = "State^Year + CensusRegion^Type", fml = "Y_sol ~ IsUtil:z_Base_Ideo + IsUtil:z_SolarCF + IsUtil:z_PctUrban"),
    list(sp = "PPML_1620_HoldoutA9",    dat = st_1620_48 %>% filter(holdout_state),                              fe = "State^Year + Type",              fml = "Y_sol ~ IsUtil:z_Base_Ideo + IsUtil:z_SolarCF + IsUtil:z_PctUrban"),
    list(sp = "PPML_1620_HoldoutA10",   dat = st_1620_50 %>% filter(holdout_state),                              fe = "State^Year + Type",              fml = "Y_sol ~ IsUtil:z_Base_Ideo + IsUtil:z_PctUrban"),
    list(sp = "PPML_1620_DropCAHINVAZ", dat = st_1620_48 %>% filter(!(State %in% c("CA","HI","NV","AZ"))),       fe = "State^Year + CensusRegion^Type", fml = "Y_sol ~ IsUtil:z_Base_Ideo + IsUtil:z_SolarCF + IsUtil:z_PctUrban"),
    list(sp = "PPML_1620_Drop6Outliers",dat = st_1620_48 %>% filter(!(State %in% c("CA","HI","NV","AZ","MA","NJ"))), fe = "State^Year + CensusRegion^Type", fml = "Y_sol ~ IsUtil:z_Base_Ideo + IsUtil:z_SolarCF + IsUtil:z_PctUrban")
  )
  for (cfg in ppml_cfgs) {
    m <- tryCatch(fepois(as.formula(paste0(cfg$fml, " | ", cfg$fe)), data = cfg$dat, vcov = ~State), error = function(e) NULL)
    if (is.null(m)) next
    ct <- coeftable(m)
    for (rn in rownames(ct)) {
      ppml_rows[[length(ppml_rows)+1]] <- tibble(
        pair = res_pair$lbl, spec = cfg$sp, term = rn,
        est = ct[rn,1], se = ct[rn,2], z = ct[rn,3], p = ct[rn,4], n = nobs(m)
      )
    }
  }
}

# Also Dynamic Panel PPML (2008-2020, where both Util and Res are non-trivial):
# IsUtil * Wave17_20 * (z_Base_Ideo, z_SolarCF, z_Price15, z_PctUrban) | State^Year + State^Type + CensusRegion^Year^Type
st_0820_48 <- make_stacked(c48 %>% filter(Year >= 2008L), "Res_pc")
st_0820_pv <- make_stacked(c48 %>% filter(Year >= 2008L), "Res_PV_pc")
for (p_cfg in list(list(lbl="PanelPPML_0820_Raw", dat=st_0820_48), list(lbl="PanelPPML_0820_ResPV", dat=st_0820_pv))) {
  m1 <- tryCatch(fepois(Y_sol ~ IsUtil:Wave17_20:z_Base_Ideo + IsUtil:Wave17_20:z_SolarCF + IsUtil:Wave17_20:z_PctUrban | State^Year + State^Type + CensusRegion^Year^Type,
                        data = p_cfg$dat, vcov = ~State), error = function(e) NULL)
  m2 <- tryCatch(fepois(Y_sol ~ IsUtil:Wave17_20:z_Base_Ideo + IsUtil:Wave17_20:z_Price15 + IsUtil:Wave17_20:z_SolarCF + IsUtil:Wave17_20:z_PctUrban | State^Year + State^Type + CensusRegion^Year^Type,
                        data = p_cfg$dat, vcov = ~State), error = function(e) NULL)
  for (mm in list(list(s="Base", m=m1), list(s="AddPrice", m=m2))) {
    if (is.null(mm$m)) next
    ct <- coeftable(mm$m)
    for (rn in rownames(ct)) {
      ppml_rows[[length(ppml_rows)+1]] <- tibble(
        pair = p_cfg$lbl, spec = mm$s, term = rn,
        est = ct[rn,1], se = ct[rn,2], z = ct[rn,3], p = ct[rn,4], n = nobs(mm$m)
      )
    }
  }
}

df_ppml <- bind_rows(ppml_rows)
write_csv(df_ppml, file.path(out_dir, "redteam_r3_c2b_02c_ppml_bifurcation.csv"))
print(as.data.frame(df_ppml %>%
  filter(pair %in% c("Util_vs_ResRaw", "Util_vs_ResPV", "PanelPPML_0820_Raw", "PanelPPML_0820_ResPV")) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# PART 3: MECHANISM HORSE-RACE (RETAIL PRICE + NET METERING + SOLAR TAX CREDIT + RPS + URBAN vs IDEOLOGY / UNIFIEDREP)
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 3: MECHANISM HORSE-RACE — RETAIL PRICE, NET METERING, SOLAR TAX CREDIT vs PARTISANSHIP\n")
cat("==============================================================================\n")

mech_rows <- list()

# 3A. Panel Wave17-20 Mechanism Horse-Race (48 contiguous, State + Reg^Year)
# Test whether Wave17_20:z_Base_Ideo on Res_log1p, ResPV_log1p, Util_log1p, Diff_UtilRes_log1p, Util_Share_Total
# survives controlling for Wave17_20 x (Price_Elec_Res, NetMeter, SolarTax, RPS, PctUrban, SolarCF)!
for (dv in c("Util_log1p", "Res_log1p", "ResPV_log1p", "Dist_log1p", "Diff_UtilRes_log1p", "Diff_UtilResPV_log1p", "Util_Share_Total")) {
  sub <- c48 %>% filter(!is.na(.data[[dv]]))
  models <- list(
    M1_Ideo_Only   = paste0(dv, " ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_PctUrban + ",
                            "Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_PctUrban | State + CensusRegion^Year"),
    M2_Add_Price15 = paste0(dv, " ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_Price15 + Post2008:z_PctUrban + ",
                            "Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_Price15 + Wave17_20:z_PctUrban | State + CensusRegion^Year"),
    M3_Add_Pol15   = paste0(dv, " ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_Price15 + Post2008:NetMeter_2015 + Post2008:SolarTax_any_15 + Post2008:z_PctUrban + ",
                            "Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_Price15 + Wave17_20:NetMeter_2015 + Wave17_20:SolarTax_any_15 + Wave17_20:z_PctUrban | State + CensusRegion^Year"),
    M4_Add_RPS15   = paste0(dv, " ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_Price15 + Post2008:NetMeter_2015 + Post2008:SolarTax_any_15 + Post2008:z_RPS15 + Post2008:z_PctUrban + ",
                            "Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_Price15 + Wave17_20:NetMeter_2015 + Wave17_20:SolarTax_any_15 + Wave17_20:z_RPS15 + Wave17_20:z_PctUrban | State + CensusRegion^Year"),
    M5_TV_HorseRace= paste0(dv, " ~ UnifiedRep_lag1_c + z_PriceRes_lag1 + NetMeter_lag1 + SolarTax_any_lag1 + RPS_binding_lag1 + PACE_lag1 + Decoupl_lag1 + i(Year, z_SolarCF) + i(Year, z_PctUrban) | State + CensusRegion^Year"),
    M6_TV_Wave17   = paste0(dv, " ~ UnifiedRep_lag1_c * Wave17_20 + z_PriceRes_lag1 * Wave17_20 + NetMeter_lag1 * Wave17_20 + SolarTax_any_lag1 * Wave17_20 + RPS_binding_lag1 * Wave17_20 + i(Year, z_SolarCF) + i(Year, z_PctUrban) | State + CensusRegion^Year")
  )
  for (mnm in names(models)) {
    m <- tryCatch(feols(as.formula(models[[mnm]]), data = sub, vcov = ~State), error = function(e) NULL)
    if (is.null(m)) next
    ct <- coeftable(m)
    for (rn in rownames(ct)) {
      if (grepl("^Year::|^Post2008:", rn)) next
      mech_rows[[length(mech_rows)+1]] <- tibble(
        dv = dv, model = mnm, term = rn,
        est = ct[rn,1], se = ct[rn,2], t = ct[rn,3], p = ct[rn,4], n = nobs(m)
      )
    }
  }
}

# 3B. Same Mechanism Horse-Race in 107 Border Pairs!
for (dv in c("Util_log1p", "Res_log1p", "ResPV_log1p", "Diff_UtilRes_log1p", "Util_Share_Total")) {
  sub <- pair_c48 %>% filter(!is.na(.data[[dv]]))
  m_bp <- feols(as.formula(paste0(
    dv, " ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_Price15 + Post2008:NetMeter_2015 + Post2008:SolarTax_any_15 + Post2008:z_PctUrban + ",
    "Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_Price15 + Wave17_20:NetMeter_2015 + Wave17_20:SolarTax_any_15 + Wave17_20:z_PctUrban | State + PairID^Year"
  )), data = sub, vcov = ~State + PairID)
  ct <- coeftable(m_bp)
  for (rn in rownames(ct)) {
    if (!grepl("Wave17_20", rn)) next
    mech_rows[[length(mech_rows)+1]] <- tibble(
      dv = dv, model = "BP107_M3_FullMech", term = rn,
      est = ct[rn,1], se = ct[rn,2], t = ct[rn,3], p = ct[rn,4], n = nobs(m_bp)
    )
  }
}

df_mech <- bind_rows(mech_rows)
write_csv(df_mech, file.path(out_dir, "redteam_r3_c2b_03_mechanism_horserace.csv"))

cat("\n--- 3A. Mechanism Horse-Race on Res_log1p, ResPV_log1p, Util_log1p, Diff_UtilRes_log1p, Util_Share_Total ---\n")
print(as.data.frame(df_mech %>%
  filter(model %in% c("M1_Ideo_Only", "M2_Add_Price15", "M3_Add_Pol15", "M4_Add_RPS15", "BP107_M3_FullMech"),
         dv %in% c("Util_log1p", "Res_log1p", "ResPV_log1p", "Diff_UtilRes_log1p", "Util_Share_Total")) %>%
  select(dv, model, term, est, se, p) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# PART 4: PLACEBO WAVE BREAKS (2004-07, 2012-16 vs 2017-20), EVENT STUDY, LOSO/LORO, RI, SENSEMAKR
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 4: PLACEBO WAVE BREAKS, LOSO/LORO, B=500 RI, AND SENSEMAKR\n")
cat("==============================================================================\n")

# 4A. Placebo Wave Breaks
plac_rows <- list()
for (dv in c("Util_log1p", "Res_log1p", "ResPV_log1p", "Diff_UtilRes_log1p", "Diff_UtilResPV_log1p", "Util_Share_Total")) {
  # Window 1: 1998-2007 placebo break at 2004
  sub1 <- c48 %>% filter(Year <= 2007L, !is.na(.data[[dv]])) %>% mutate(Break = as.integer(Year >= 2004L))
  # Window 2: 2008-2016 placebo break at 2012 (2012-2016 vs 2008-2011)
  sub2 <- c48 %>% filter(Year >= 2008L, Year <= 2016L, !is.na(.data[[dv]])) %>% mutate(Break = as.integer(Year >= 2012L))
  # Window 3: 2012-2020 actual break at 2017 (2017-2020 vs 2012-2016)
  sub3 <- c48 %>% filter(Year >= 2012L, !is.na(.data[[dv]])) %>% mutate(Break = as.integer(Year >= 2017L))

  for (w in list(list(nm="Placebo_2004_vs_9803", dat=sub1),
                 list(nm="Placebo_2012_vs_0811", dat=sub2),
                 list(nm="Actual_2017_vs_1216",  dat=sub3))) {
    m <- tryCatch(feols(as.formula(paste0(
      dv, " ~ Break:z_SolarCF + Break:z_Base_Ideo + Break:z_Price15 + Break:z_PctUrban | State + CensusRegion^Year"
    )), data = w$dat, vcov = ~State), error = function(e) NULL)
    m_np <- tryCatch(feols(as.formula(paste0(
      dv, " ~ Break:z_SolarCF + Break:z_Base_Ideo + Break:z_PctUrban | State + CensusRegion^Year"
    )), data = w$dat, vcov = ~State), error = function(e) NULL)
    for (mm in list(list(tag="NoPrice", mod=m_np), list(tag="WithPrice", mod=m))) {
      if (is.null(mm$mod)) next
      ct <- coeftable(mm$mod)
      for (rn in rownames(ct)) {
        if (grepl("PctUrban", rn)) next
        plac_rows[[length(plac_rows)+1]] <- tibble(
          window = w$nm, spec = mm$tag, dv = dv, term = rn,
          est = ct[rn,1], se = ct[rn,2], t = ct[rn,3], p = ct[rn,4], n = nobs(mm$mod)
        )
      }
    }
  }
}
df_plac <- bind_rows(plac_rows)
write_csv(df_plac, file.path(out_dir, "redteam_r3_c2b_04a_placebo_waves.csv"))
print(as.data.frame(df_plac %>%
  filter(spec == "NoPrice", dv %in% c("Util_log1p", "Res_log1p", "ResPV_log1p", "Diff_UtilRes_log1p", "Util_Share_Total")) %>%
  select(dv, window, term, est, se, p) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 4B. 48/48 LOSO, 4/4 LORO, B=500 Permutation RI, and sensemakr on key C2b estimands
cat("\n--- 4B. 48/48 LOSO, 4/4 LORO, B=500 RI, and sensemakr ---\n")

# Define the exact primary C2b tests to stress-test:
# (1) Cross-section 2020 Util_Share_Total ~ z_Base_Ideo + z_SolarCF + z_PctUrban (Full 48)
# (2) Cross-section 2020 Util_Share_Total ~ z_Base_Ideo + z_Price15 + NetMeter_2015 + SolarTax_any_15 + z_SolarCF + z_PctUrban (Full 48)
# (3) Panel Delta Wave17: Diff_UtilRes_log1p ~ Wave17:z_SolarCF & Wave17:z_Base_Ideo (Full 48, RegYr)
# (4) Panel Delta Wave17: Util_Share_Total ~ Wave17:z_SolarCF & Wave17:z_Base_Ideo (Full 48, RegYr)
# (5) Panel Delta Wave17: Res_log1p ~ Wave17:z_Base_Ideo (NoPrice & WithPrice)
# (6) Panel Delta Wave17: ResPV_log1p ~ Wave17:z_Base_Ideo (NoPrice & WithPrice)

run_loso_loro <- function(fml_str, dat, term_pat, vcov_arg = ~State) {
  m0 <- feols(as.formula(fml_str), data = dat, vcov = vcov_arg)
  ct0 <- coeftable(m0)
  rn <- grep(term_pat, rownames(ct0), value = TRUE)[1]
  b0 <- ct0[rn, 1]; se0 <- ct0[rn, 2]; p0 <- ct0[rn, 4]
  dof0 <- tryCatch(degrees_freedom(m0, type = "t"), error = function(e) n_distinct(dat$State) - 1)

  # LOSO
  sts <- sort(unique(dat$State))
  loso <- map_dfr(sts, function(st) {
    m <- feols(as.formula(fml_str), data = dat %>% filter(State != st), vcov = vcov_arg)
    ct <- coeftable(m)
    tibble(st = st, est = ct[rn,1], p = ct[rn,4])
  })
  # LORO (4 Census Regions)
  regs <- sort(unique(dat$CensusRegion))
  loro <- map_dfr(regs, function(rg) {
    m <- feols(as.formula(fml_str), data = dat %>% filter(CensusRegion != rg), vcov = vcov_arg)
    ct <- coeftable(m)
    tibble(rg = rg, est = ct[rn,1], p = ct[rn,4])
  })

  # sensemakr
  tv <- b0 / se0
  rv_q  <- as.numeric(robustness_value(t_statistic = tv, dof = dof0, q = 1, alpha = 1))
  rv_qa <- as.numeric(robustness_value(t_statistic = tv, dof = dof0, q = 1, alpha = 0.05))
  pr2   <- as.numeric(partial_r2(t_statistic = tv, dof = dof0))

  tibble(
    term = rn, est = b0, se = se0, p = p0, n = nobs(m0), n_st = length(sts),
    loso_n_p05 = sum(loso$p < 0.05), loso_max_p = max(loso$p), loso_worst = loso$st[which.max(loso$p)],
    loso_min_b = min(loso$est), loso_max_b = max(loso$est),
    loro_n_p05 = sum(loro$p < 0.05), loro_max_p = max(loro$p), loro_worst = loro$rg[which.max(loro$p)],
    loro_min_b = min(loro$est), loro_max_b = max(loro$est),
    partial_r2 = pr2, RV_q = rv_q, RV_qa = rv_qa
  )
}

cs48 <- cs_1620 %>% filter(!is.na(z_SolarCF))

stress_cfgs <- list(
  list(id = "CS20_UtilShare_Ideo_Base",   dat = cs48, fml = "Util_Share_Tot_20 ~ z_Base_Ideo + z_SolarCF + z_PctUrban", vc = "HC1", pat = "^z_Base_Ideo$"),
  list(id = "CS20_UtilShare_CF_Base",     dat = cs48, fml = "Util_Share_Tot_20 ~ z_Base_Ideo + z_SolarCF + z_PctUrban", vc = "HC1", pat = "^z_SolarCF$"),
  list(id = "CS20_UtilShare_Ideo_Mech",   dat = cs48, fml = "Util_Share_Tot_20 ~ z_Base_Ideo + z_Price15 + NetMeter_2015 + SolarTax_any_15 + z_SolarCF + z_PctUrban", vc = "HC1", pat = "^z_Base_Ideo$"),
  list(id = "CS20_UtilShare_Price_Mech",  dat = cs48, fml = "Util_Share_Tot_20 ~ z_Base_Ideo + z_Price15 + NetMeter_2015 + SolarTax_any_15 + z_SolarCF + z_PctUrban", vc = "HC1", pat = "^z_Price15$"),
  list(id = "CS20_UtilShare_Urb_Mech",    dat = cs48, fml = "Util_Share_Tot_20 ~ z_Base_Ideo + z_Price15 + NetMeter_2015 + SolarTax_any_15 + z_SolarCF + z_PctUrban", vc = "HC1", pat = "^z_PctUrban$"),
  list(id = "Pan_DiffLog1p_W17_CF",       dat = c48,  fml = "Diff_UtilRes_log1p ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_PctUrban | State + CensusRegion^Year", vc = ~State, pat = "Wave17_20.*z_SolarCF|z_SolarCF.*Wave17_20"),
  list(id = "Pan_DiffLog1p_W17_Ideo",     dat = c48,  fml = "Diff_UtilRes_log1p ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_PctUrban | State + CensusRegion^Year", vc = ~State, pat = "Wave17_20.*z_Base_Ideo|z_Base_Ideo.*Wave17_20"),
  list(id = "Pan_UtilShare_W17_Ideo",     dat = c48 %>% filter(!is.na(Util_Share_Total)), fml = "Util_Share_Total ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_PctUrban | State + CensusRegion^Year", vc = ~State, pat = "Wave17_20.*z_Base_Ideo|z_Base_Ideo.*Wave17_20"),
  list(id = "Pan_UtilShare_W17_CF",       dat = c48 %>% filter(!is.na(Util_Share_Total)), fml = "Util_Share_Total ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_PctUrban | State + CensusRegion^Year", vc = ~State, pat = "Wave17_20.*z_SolarCF|z_SolarCF.*Wave17_20"),
  list(id = "Pan_UtilShare_W17_Price",    dat = c48 %>% filter(!is.na(Util_Share_Total)), fml = "Util_Share_Total ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_Price15 + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_Price15 + Wave17_20:z_PctUrban | State + CensusRegion^Year", vc = ~State, pat = "Wave17_20.*z_Price15|z_Price15.*Wave17_20"),
  list(id = "Pan_ResLog1p_W17_Ideo_NoP",  dat = c48,  fml = "Res_log1p ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_PctUrban | State + CensusRegion^Year", vc = ~State, pat = "Wave17_20.*z_Base_Ideo|z_Base_Ideo.*Wave17_20"),
  list(id = "Pan_ResLog1p_W17_Ideo_WPr",  dat = c48,  fml = "Res_log1p ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_Price15 + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_Price15 + Wave17_20:z_PctUrban | State + CensusRegion^Year", vc = ~State, pat = "Wave17_20.*z_Base_Ideo|z_Base_Ideo.*Wave17_20"),
  list(id = "Pan_ResLog1p_W17_Price",     dat = c48,  fml = "Res_log1p ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_Price15 + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_Price15 + Wave17_20:z_PctUrban | State + CensusRegion^Year", vc = ~State, pat = "Wave17_20.*z_Price15|z_Price15.*Wave17_20"),
  list(id = "Pan_ResPV_W17_Ideo_NoP",     dat = c48,  fml = "ResPV_log1p ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_PctUrban | State + CensusRegion^Year", vc = ~State, pat = "Wave17_20.*z_Base_Ideo|z_Base_Ideo.*Wave17_20"),
  list(id = "Pan_ResPV_W17_Ideo_WPr",     dat = c48,  fml = "ResPV_log1p ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_Price15 + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_Price15 + Wave17_20:z_PctUrban | State + CensusRegion^Year", vc = ~State, pat = "Wave17_20.*z_Base_Ideo|z_Base_Ideo.*Wave17_20"),
  list(id = "Pan_ResPV_W17_Price",        dat = c48,  fml = "ResPV_log1p ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_Price15 + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_Price15 + Wave17_20:z_PctUrban | State + CensusRegion^Year", vc = ~State, pat = "Wave17_20.*z_Price15|z_Price15.*Wave17_20")
)

df_stress <- map_dfr(stress_cfgs, function(cfg) {
  run_loso_loro(cfg$fml, cfg$dat, cfg$pat, cfg$vc) %>% mutate(test_id = cfg$id, .before = 1)
})
write_csv(df_stress, file.path(out_dir, "redteam_r3_c2b_04b_loso_loro_sensemakr.csv"))
print(as.data.frame(df_stress %>%
  select(test_id, est, se, p, loso_n_p05, loso_max_p, loso_worst, loro_n_p05, loro_max_p, loro_worst, RV_q, RV_qa) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 4C. B = 500 Permutation RI (Global & Within-Region) on Paired Outcomes & Mechanisms
cat("\n--- 4C. B = 500 Permutation RI (Global & Within-Region) ---\n")
B <- 500L
set.seed(20261225)
st48 <- c48 %>% distinct(State, CensusRegion, z_Base_Ideo, z_SolarCF, z_Price15)

shuf_ideo_g <- vector("list", B); shuf_ideo_r <- vector("list", B)
shuf_cf_g   <- vector("list", B); shuf_cf_r   <- vector("list", B)
shuf_pr_g   <- vector("list", B); shuf_pr_r   <- vector("list", B)
for (b in seq_len(B)) {
  shuf_ideo_g[[b]] <- setNames(sample(st48$z_Base_Ideo), st48$State)
  shuf_cf_g[[b]]   <- setNames(sample(st48$z_SolarCF),   st48$State)
  shuf_pr_g[[b]]   <- setNames(sample(st48$z_Price15),   st48$State)
  sr <- st48 %>% group_by(CensusRegion) %>%
    mutate(zi = sample(z_Base_Ideo), zc = sample(z_SolarCF), zp = sample(z_Price15)) %>% ungroup()
  shuf_ideo_r[[b]] <- setNames(sr$zi, sr$State)
  shuf_cf_r[[b]]   <- setNames(sr$zc, sr$State)
  shuf_pr_r[[b]]   <- setNames(sr$zp, sr$State)
}

run_ri_panel <- function(dat, fml_str, term_pat, var_shuf, sg, sr, label) {
  m0 <- feols(as.formula(fml_str), data = dat, vcov = ~State)
  ct0 <- coeftable(m0)
  rn <- grep(term_pat, rownames(ct0), value = TRUE)[1]
  b0 <- ct0[rn, 1]; p0 <- ct0[rn, 4]
  bg <- numeric(B); br <- numeric(B)
  dp <- dat
  for (b in seq_len(B)) {
    dp[[var_shuf]] <- unname(sg[[b]][dp$State])
    bg[b] <- coef(feols(as.formula(fml_str), data = dp))[rn]
    dp[[var_shuf]] <- unname(sr[[b]][dp$State])
    br[b] <- coef(feols(as.formula(fml_str), data = dp))[rn]
  }
  tibble(
    test = label, term = rn, obs_est = b0, obs_p_cl = p0, B = B,
    p_ri_global = (1 + sum(abs(bg) >= abs(b0))) / (B + 1),
    p_ri_region = (1 + sum(abs(br) >= abs(b0))) / (B + 1)
  )
}

run_ri_cs <- function(dat, fml_str, term_pat, var_shuf, sg, sr, label) {
  m0 <- feols(as.formula(fml_str), data = dat, vcov = "HC1")
  ct0 <- coeftable(m0)
  rn <- grep(term_pat, rownames(ct0), value = TRUE)[1]
  b0 <- ct0[rn, 1]; p0 <- ct0[rn, 4]
  bg <- numeric(B); br <- numeric(B)
  dp <- dat
  for (b in seq_len(B)) {
    dp[[var_shuf]] <- unname(sg[[b]][dp$State])
    bg[b] <- coef(feols(as.formula(fml_str), data = dp))[rn]
    dp[[var_shuf]] <- unname(sr[[b]][dp$State])
    br[b] <- coef(feols(as.formula(fml_str), data = dp))[rn]
  }
  tibble(
    test = label, term = rn, obs_est = b0, obs_p_cl = p0, B = B,
    p_ri_global = (1 + sum(abs(bg) >= abs(b0))) / (B + 1),
    p_ri_region = (1 + sum(abs(br) >= abs(b0))) / (B + 1)
  )
}

c48_us <- c48 %>% filter(!is.na(Util_Share_Total))
ri_df <- bind_rows(
  run_ri_cs(cs48, "Util_Share_Tot_20 ~ z_Base_Ideo + z_SolarCF + z_PctUrban", "^z_Base_Ideo$", "z_Base_Ideo", shuf_ideo_g, shuf_ideo_r, "CS20_UtilShare_Ideo_Base"),
  run_ri_cs(cs48, "Util_Share_Tot_20 ~ z_Base_Ideo + z_Price15 + NetMeter_2015 + SolarTax_any_15 + z_SolarCF + z_PctUrban", "^z_Base_Ideo$", "z_Base_Ideo", shuf_ideo_g, shuf_ideo_r, "CS20_UtilShare_Ideo_Mech"),
  run_ri_cs(cs48, "Util_Share_Tot_20 ~ z_Base_Ideo + z_Price15 + NetMeter_2015 + SolarTax_any_15 + z_SolarCF + z_PctUrban", "^z_Price15$", "z_Price15", shuf_pr_g, shuf_pr_r, "CS20_UtilShare_Price_Mech"),
  run_ri_panel(c48, "Diff_UtilRes_log1p ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_PctUrban | State + CensusRegion^Year",
               "Wave17_20.*z_SolarCF|z_SolarCF.*Wave17_20", "z_SolarCF", shuf_cf_g, shuf_cf_r, "Pan_DiffLog1p_W17_CF"),
  run_ri_panel(c48, "Diff_UtilRes_log1p ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_PctUrban | State + CensusRegion^Year",
               "Wave17_20.*z_Base_Ideo|z_Base_Ideo.*Wave17_20", "z_Base_Ideo", shuf_ideo_g, shuf_ideo_r, "Pan_DiffLog1p_W17_Ideo"),
  run_ri_panel(c48_us, "Util_Share_Total ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_PctUrban | State + CensusRegion^Year",
               "Wave17_20.*z_Base_Ideo|z_Base_Ideo.*Wave17_20", "z_Base_Ideo", shuf_ideo_g, shuf_ideo_r, "Pan_UtilShare_W17_Ideo"),
  run_ri_panel(c48_us, "Util_Share_Total ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_Price15 + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_Price15 + Wave17_20:z_PctUrban | State + CensusRegion^Year",
               "Wave17_20.*z_Price15|z_Price15.*Wave17_20", "z_Price15", shuf_pr_g, shuf_pr_r, "Pan_UtilShare_W17_Price"),
  run_ri_panel(c48, "Res_log1p ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_Price15 + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_Price15 + Wave17_20:z_PctUrban | State + CensusRegion^Year",
               "Wave17_20.*z_Price15|z_Price15.*Wave17_20", "z_Price15", shuf_pr_g, shuf_pr_r, "Pan_ResLog1p_W17_Price"),
  run_ri_panel(c48, "Res_log1p ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_Price15 + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_Price15 + Wave17_20:z_PctUrban | State + CensusRegion^Year",
               "Wave17_20.*z_Base_Ideo|z_Base_Ideo.*Wave17_20", "z_Base_Ideo", shuf_ideo_g, shuf_ideo_r, "Pan_ResLog1p_W17_Ideo_WPr"),
  run_ri_panel(c48, "ResPV_log1p ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_Price15 + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_Price15 + Wave17_20:z_PctUrban | State + CensusRegion^Year",
               "Wave17_20.*z_Price15|z_Price15.*Wave17_20", "z_Price15", shuf_pr_g, shuf_pr_r, "Pan_ResPV_W17_Price")
)
write_csv(ri_df, file.path(out_dir, "redteam_r3_c2b_04c_ri_B500.csv"))
print(as.data.frame(ri_df %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

cat("\n=== RED-TEAM R3 TARGET 1 (C2b) COMPLETE ===\n")
