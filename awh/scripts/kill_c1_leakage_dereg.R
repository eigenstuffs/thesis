#!/usr/bin/env Rscript
# ==============================================================================
# HOSTILE REVIEWER 2 — KILL-TEST BRANCH C1
# Importing Cleanliness & Institutional Gatekeeping:
#   C1a: Market Deregulation Breaks the RPS-to-Renewables Pipeline
#   C1b: Exact 3-Way Electric CO2 Decomposition & Hunter 4 vs Hunter 5 Reconciliation
#   C1c: Tonnage-vs-Percentage Paradox + B&W (2023) log(x + 1e-9) Reversal
#
# UNLOCKED HOLDOUTS:
#   - Holdout A: 10 unseen states (AZ, DE, HI, MS, NH, NY, OH, OR, SC, WI)
#   - Holdout B: Later waves (2017-2020)
#   - Full Sample: 50 states x 1998-2020 (N = 1,150)
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999, width = 160)
setFixest_notes(FALSE)
set.seed(20261225)

data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
out_dir   <- "awh/outputs"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# ==============================================================================
# 0. LOAD MASTER PANEL, CONSTRUCT ALL VARIABLES & DEFINE SPLITS
# ==============================================================================
raw <- readRDS(file.path(data_root, "master_panel.rds"))
stopifnot(nrow(raw) == 1150L, n_distinct(raw$State) == 50L, min(raw$Year) == 1998L, max(raw$Year) == 2020L)

# ISO/RTO wholesale market membership (FERC/EIA majority-state classification)
iso_rto_majority <- c(
  # ISO-NE
  "CT", "MA", "ME", "NH", "RI", "VT",
  # NYISO
  "NY",
  # PJM (majority load/gen)
  "DE", "MD", "NJ", "OH", "PA", "VA", "WV",
  # ERCOT
  "TX",
  # CAISO
  "CA",
  # MISO (North/Central + MISO South joined Dec 2013)
  "IA", "IL", "IN", "MI", "MN", "MO", "ND", "WI", "AR", "LA", "MS",
  # SPP (Integrated Marketplace Mar 2014)
  "KS", "NE", "OK", "SD"
)

iso_rto_early <- c(
  "CT", "MA", "ME", "NH", "RI", "VT",
  "NY",
  "DE", "MD", "NJ", "OH", "PA", "VA", "WV",
  "TX", "CA",
  "IA", "IL", "IN", "MI", "MN", "WI"
)

# Standardized NREL / Urban / Base_Ideology computed on FULL 50-state panel (and also disc-standardized check)
st_geo <- raw %>%
  distinct(State, NREL_Wind_MeanCF, NREL_Solar_MeanCF, PctUrban_2010, Base_Ideology) %>%
  mutate(
    WindCF_z_all   = as.numeric(scale(NREL_Wind_MeanCF)),
    SolarCF_z_all  = as.numeric(scale(NREL_Solar_MeanCF)),
    Urban_z_all    = as.numeric(scale(PctUrban_2010)),
    BaseIdeo_z_all = as.numeric(scale(Base_Ideology))
  )

# Compute state-level Ever_IPP_50 and Mean_IPP_Share
st_ipp <- raw %>%
  group_by(State) %>%
  summarise(
    Ever_IPP_50     = as.integer(any(Gen_IPP_Share > 50, na.rm = TRUE)),
    Mean_IPP_Share  = mean(Gen_IPP_Share, na.rm = TRUE),
    Base_ElecCO2_98 = Elec_CO2_pc[Year == 1998],
    Base_logElecCO2 = log(Elec_CO2_pc[Year == 1998]),
    .groups = "drop"
  )

panel <- raw %>%
  left_join(st_geo %>% select(State, ends_with("_z_all")), by = "State") %>%
  left_join(st_ipp, by = "State") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    # Core logs & exact 3-way Electric CO2 decomposition
    # 1 MWh = 3.4121416 MMBtu => 1 BBtu = 1000 / 3.4121416 MWh = 293.07107 MWh
    log_Total_CO2_pc      = log(EmissionsPerCapita_tCO2),
    log_Elec_CO2_pc       = log(Elec_CO2_pc),
    log_NonElec_CO2_pc    = log(NonElec_CO2_pc),
    log_RGDP_pc           = log(RealGDPPerCapita_2012USD),
    RetailSales_MWh       = ElecRetailCons_BBtu * (1000 / 3.4121416),
    Gen_Total_MWh_pc      = Gen_Total_MWh / (Pop_Thousands * 1e3),
    RetailSales_MWh_pc    = RetailSales_MWh / (Pop_Thousands * 1e3),
    Gen_to_Sales_Ratio    = Gen_Total_MWh / RetailSales_MWh,
    NetImport_Share_pct   = 100 * (1 - Gen_Total_MWh / RetailSales_MWh),

    comp1_log_CO2_per_MWh = log(Elec_CO2_mt / Gen_Total_MWh),
    comp2_log_GenToSales  = log(Gen_Total_MWh / RetailSales_MWh),
    comp3_log_Sales_pc    = log(RetailSales_MWh / (Pop_Thousands * 1e3)),
    identity_check        = log_Elec_CO2_pc - (comp1_log_CO2_per_MWh + comp2_log_GenToSales + comp3_log_Sales_pc),

    # Alternative renewable outcomes (clamped at 0 for tiny negative station-use in PPML)
    Gen_WindSolar_Share_pos  = pmax(Gen_WindSolar_Share, 0),
    Gen_WindSolar_MWh_pc_pos = pmax(Gen_WindSolar_MWh_pc, 0),
    asinh_WindSolar_Share    = asinh(Gen_WindSolar_Share),
    asinh_WindSolar_MWh_pc   = asinh(Gen_WindSolar_MWh_pc),

    # Alternative market structure indicators
    IPP_High_50     = as.integer(Gen_IPP_Share > 50),
    ISO_RTO_Maj     = as.integer(State %in% iso_rto_majority),
    ISO_RTO_Early   = as.integer(State %in% iso_rto_early),
    Market_Regime   = case_when(
      EverDeregulated == 1 ~ "Dereg_Retail_ISO",
      ISO_RTO_Maj == 1     ~ "Regulated_ISO",
      TRUE                 ~ "Regulated_NonISO"
    ),

    # Leads & lags across full timeline (note: for strict discovery-only runs we re-lag inside discovery when needed)
    climate_irt_lead3 = lead(climate_irt, 3),
    climate_irt_lead2 = lead(climate_irt, 2),
    climate_irt_lead1 = lead(climate_irt, 1),
    climate_irt_lag0  = climate_irt,
    climate_irt_lag4  = lag(climate_irt, 4),
    climate_irt_lag5  = lag(climate_irt, 5),

    RPS_binding_lead3 = lead(RPS_binding, 3),
    RPS_binding_lead2 = lead(RPS_binding, 2),
    RPS_binding_lead1 = lead(RPS_binding, 1),
    RPS_binding_lag0  = RPS_binding,
    RPS_binding_lag1  = lag(RPS_binding, 1),
    RPS_binding_lag2  = lag(RPS_binding, 2),
    RPS_binding_lag3  = lag(RPS_binding, 3),
    RPS_binding_lag4  = lag(RPS_binding, 4),
    RPS_binding_lag5  = lag(RPS_binding, 5),

    EERS_target_lag1  = lag(EERS_target, 1),
    ghg_cap_lead3     = lead(environment_ghg_cap_21, 3),
    ghg_cap_lead2     = lead(environment_ghg_cap_21, 2),
    ghg_cap_lead1     = lead(environment_ghg_cap_21, 1),
    ghg_cap_lag0      = environment_ghg_cap_21,
    ghg_cap_lag1      = lag(environment_ghg_cap_21, 1),
    ghg_cap_lag2      = lag(environment_ghg_cap_21, 2),
    ghg_cap_lag3      = lag(environment_ghg_cap_21, 3),
    ghg_cap_lag4      = lag(environment_ghg_cap_21, 4),
    ghg_cap_lag5      = lag(environment_ghg_cap_21, 5),
    log_FossilProd    = log1p(pmax(FossilProd_pc_MMBtu, 0))
  ) %>%
  ungroup()

cat("================================================================================\n")
cat("MODULE 0: DESCRIPTIVES, DATA COMPLETENESS & EXACT 3-WAY IDENTITY CHECK\n")
cat("================================================================================\n")
cat(sprintf("Max |log_Elec_CO2_pc - (comp1 + comp2 + comp3)| across all 50 states x 1999-2020: %.2e\n",
            max(abs(panel$identity_check), na.rm = TRUE)))

holdout_a_states <- sort(unique(panel$State[panel$holdout_state]))
cat("Holdout A states (10):", paste(holdout_a_states, collapse = ", "), "\n")
cat("Holdout A deregulated:", paste(sort(unique(panel$State[panel$holdout_state & panel$EverDeregulated == 1])), collapse = ", "), "\n")
cat("Holdout A regulated:  ", paste(sort(unique(panel$State[panel$holdout_state & panel$EverDeregulated == 0])), collapse = ", "), "\n")

# State-level descriptive profile of Holdout A
ha_desc <- panel %>%
  filter(holdout_state) %>%
  group_by(State, CensusRegion, EverDeregulated, ISO_RTO_Maj) %>%
  summarise(
    Dereg_Yrs     = sum(UtilityDereg == 1, na.rm = TRUE),
    WindCF        = round(first(NREL_Wind_MeanCF), 3),
    SolarCF       = round(first(NREL_Solar_MeanCF), 3),
    RPS_00        = round(RPS_binding[Year == 2000], 1),
    RPS_16        = round(RPS_binding[Year == 2016], 1),
    RPS_20        = round(RPS_binding[Year == 2020], 1),
    WS_98         = round(Gen_WindSolar_Share[Year == 1998], 2),
    WS_16         = round(Gen_WindSolar_Share[Year == 2016], 2),
    WS_20         = round(Gen_WindSolar_Share[Year == 2020], 2),
    G2S_99        = round(Gen_to_Sales_Ratio[Year == 1999], 2),
    G2S_16        = round(Gen_to_Sales_Ratio[Year == 2016], 2),
    G2S_20        = round(Gen_to_Sales_Ratio[Year == 2020], 2),
    IRT_00        = round(climate_irt[Year == 2000], 2),
    IRT_16        = round(climate_irt[Year == 2016], 2),
    IRT_20        = round(climate_irt[Year == 2020], 2),
    ElecCO2_98    = round(Elec_CO2_pc[Year == 1998], 2),
    ElecCO2_16    = round(Elec_CO2_pc[Year == 2016], 2),
    ElecCO2_20    = round(Elec_CO2_pc[Year == 2020], 2),
    Cap_Ever      = as.integer(any(environment_ghg_cap_21 > 0, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  arrange(desc(EverDeregulated), State)
print(as.data.frame(ha_desc), row.names = FALSE)
write_csv(ha_desc, file.path(out_dir, "kill_c1_00_holdout_a_descriptives.csv"))

# Which states change UtilityDereg or environment_ghg_cap_21 across 50 states?
cat("\nStates with environment_ghg_cap_21 > 0 (Cap-and-Trade) across all 50 states:\n")
cap_st <- panel %>%
  group_by(State, holdout_state, EverDeregulated) %>%
  filter(any(environment_ghg_cap_21 > 0, na.rm = TRUE)) %>%
  summarise(first_cap_yr = min(Year[environment_ghg_cap_21 > 0], na.rm = TRUE),
            last_cap_yr  = max(Year[environment_ghg_cap_21 > 0], na.rm = TRUE),
            n_cap_yrs    = sum(environment_ghg_cap_21 > 0, na.rm = TRUE),
            .groups = "drop")
print(as.data.frame(cap_st), row.names = FALSE)

# Define named sample splits
splits <- list(
  "1_Discovery_40st_98_16"  = panel %>% filter(in_discovery),
  "2_HoldoutA_10st_98_16"   = panel %>% filter(holdout_state, Year <= 2016L),
  "3_HoldoutA_10st_98_20"   = panel %>% filter(holdout_state),
  "4_HoldoutB_40st_17_20"   = panel %>% filter(!holdout_state, Year >= 2017L),
  "5_HoldoutB_50st_17_20"   = panel %>% filter(Year >= 2017L),
  "6_DiscPlusWave_40_98_20" = panel %>% filter(!holdout_state),
  "7_Full_50st_98_16"       = panel %>% filter(Year <= 2016L),
  "8_Full_50st_98_20"       = panel
)

# Helper to extract a specific coefficient safely
ext_coef <- function(m, term_exact) {
  if (is.null(m)) return(tibble(Est = NA_real_, SE = NA_real_, t = NA_real_, p = NA_real_, N = NA_integer_, G = NA_integer_))
  ct <- tryCatch(coeftable(m), error = function(e) NULL)
  if (is.null(ct) || !(term_exact %in% rownames(ct))) {
    return(tibble(Est = NA_real_, SE = NA_real_, t = NA_real_, p = NA_real_, N = as.integer(nobs(m)), G = NA_integer_))
  }
  r <- ct[term_exact, ]
  tibble(Est = unname(r[1]), SE = unname(r[2]), t = unname(r[3]), p = unname(r[4]),
         N = as.integer(nobs(m)), G = length(unique(m$fixef_id$State)))
}

# ==============================================================================
# MODULE 1: KILL-TEST CLAIM C1a — RPS_binding x EverDeregulated -> Wind+Solar
# ==============================================================================
cat("\n================================================================================\n")
cat("MODULE 1: KILL-TEST CLAIM C1a (RPS_binding x EverDeregulated -> Wind+Solar)\n")
cat("================================================================================\n")

# 1A. Split Comparison across specifications and functional forms
c1a_rows <- list()

for (sp_nm in names(splits)) {
  dat <- splits[[sp_nm]]
  # Re-scale geo vars inside split only for Discovery exact check? No — use consistent z_all so units are identical across splits,
  # AND also run exact Discovery-scaled spec for 100% reproduction check.
  d_geo <- dat %>% filter(!is.na(WindCF_z_all))

  spec_list <- list(
    list(spec = "S1_Base_SY",        dv = "Gen_WindSolar_Share",      fml = "Gen_WindSolar_Share ~ RPS_binding * EverDeregulated + log_RGDP_pc | State + Year", data = dat, fam = "ols"),
    list(spec = "S2_Base_RegYr",     dv = "Gen_WindSolar_Share",      fml = "Gen_WindSolar_Share ~ RPS_binding * EverDeregulated + log_RGDP_pc | State + CensusRegion^Year", data = dat, fam = "ols"),
    list(spec = "S3_Geo_SY",         dv = "Gen_WindSolar_Share",      fml = "Gen_WindSolar_Share ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + log_RGDP_pc | State + Year", data = d_geo, fam = "ols"),
    list(spec = "S4_Geo_RegYr",      dv = "Gen_WindSolar_Share",      fml = "Gen_WindSolar_Share ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + log_RGDP_pc | State + CensusRegion^Year", data = d_geo, fam = "ols"),
    list(spec = "S5_GeoIdeo_RegYr",  dv = "Gen_WindSolar_Share",      fml = "Gen_WindSolar_Share ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc | State + CensusRegion^Year", data = d_geo, fam = "ols"),
    list(spec = "S6_Lag1Geo_RegYr",  dv = "Gen_WindSolar_Share",      fml = "Gen_WindSolar_Share ~ RPS_binding_lag1 * EverDeregulated + RPS_binding_lag1:WindCF_z_all + RPS_binding_lag1:SolarCF_z_all + RPS_binding_lag1:Urban_z_all + log_RGDP_pc | State + CensusRegion^Year", data = d_geo, fam = "ols"),
    list(spec = "S7_WindOnly_RegYr", dv = "Gen_Wind_Share",           fml = "Gen_Wind_Share ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + log_RGDP_pc | State + CensusRegion^Year", data = d_geo, fam = "ols"),
    list(spec = "S8_SolarOnly_RegYr",dv = "Gen_Solar_Share",          fml = "Gen_Solar_Share ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + log_RGDP_pc | State + CensusRegion^Year", data = d_geo, fam = "ols"),
    list(spec = "S9_MWhPC_RegYr",    dv = "Gen_WindSolar_MWh_pc",     fml = "Gen_WindSolar_MWh_pc ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + log_RGDP_pc | State + CensusRegion^Year", data = d_geo, fam = "ols"),
    list(spec = "S10_asinhSh_RegYr", dv = "asinh_WindSolar_Share",    fml = "asinh_WindSolar_Share ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + log_RGDP_pc | State + CensusRegion^Year", data = d_geo, fam = "ols"),
    list(spec = "S11_asinhPC_RegYr", dv = "asinh_WindSolar_MWh_pc",   fml = "asinh_WindSolar_MWh_pc ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + log_RGDP_pc | State + CensusRegion^Year", data = d_geo, fam = "ols"),
    list(spec = "S12_PPMLSh_RegYr",  dv = "Gen_WindSolar_Share_pos",  fml = "Gen_WindSolar_Share_pos ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + log_RGDP_pc | State + CensusRegion^Year", data = d_geo, fam = "ppml"),
    list(spec = "S13_PPMLPC_RegYr",  dv = "Gen_WindSolar_MWh_pc_pos", fml = "Gen_WindSolar_MWh_pc_pos ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + log_RGDP_pc | State + CensusRegion^Year", data = d_geo, fam = "ppml")
  )

  for (s in spec_list) {
    m <- tryCatch({
      if (s$fam == "ols") feols(as.formula(s$fml), data = s$data, vcov = ~State)
      else feglm(as.formula(s$fml), data = s$data, family = poisson(), vcov = ~State)
    }, error = function(e) NULL)
    main_nm <- ifelse(grepl("lag1", s$spec, ignore.case = TRUE), "RPS_binding_lag1", "RPS_binding")
    int_nm  <- paste0(main_nm, ":EverDeregulated")
    r_m <- ext_coef(m, main_nm)
    r_i <- ext_coef(m, int_nm)
    # Also compute deregulated total slope = main + int and its SE via vcov
    dereg_est <- NA_real_; dereg_se <- NA_real_; dereg_p <- NA_real_
    if (!is.null(m) && all(c(main_nm, int_nm) %in% names(coef(m)))) {
      V <- vcov(m)
      b <- coef(m)
      dereg_est <- b[main_nm] + b[int_nm]
      dereg_se  <- sqrt(V[main_nm, main_nm] + V[int_nm, int_nm] + 2 * V[main_nm, int_nm])
      df_t <- degrees_freedom(m, "t")
      dereg_p   <- 2 * pt(-abs(dereg_est / dereg_se), df = df_t)
    }
    c1a_rows[[length(c1a_rows) + 1]] <- tibble(
      Split = sp_nm, Spec = s$spec, DV = s$dv,
      N = r_i$N, States = r_i$G,
      Reg_Est = r_m$Est, Reg_SE = r_m$SE, Reg_p = r_m$p,
      Int_Est = r_i$Est, Int_SE = r_i$SE, Int_p = r_i$p,
      Dereg_Total_Est = dereg_est, Dereg_Total_SE = dereg_se, Dereg_Total_p = dereg_p
    )
  }
}
c1a_splits <- bind_rows(c1a_rows)
write_csv(c1a_splits, file.path(out_dir, "kill_c1_1a_c1a_splits.csv"))

cat("\n--- C1a SPLIT COMPARISON (S1_Base_SY, S2_Base_RegYr, S4_Geo_RegYr, S5_GeoIdeo_RegYr, S10_asinhSh, S12_PPMLSh) ---\n")
print(as.data.frame(c1a_splits %>%
  filter(Spec %in% c("S1_Base_SY", "S2_Base_RegYr", "S4_Geo_RegYr", "S5_GeoIdeo_RegYr", "S9_MWhPC_RegYr", "S10_asinhSh_RegYr", "S12_PPMLSh_RegYr")) %>%
  mutate(across(where(is.numeric) & !c(N, States), ~round(.x, 4)))), row.names = FALSE)

# Holdout A Out-of-Sample Prediction Test (Long-Difference 1998->2016 and 1998->2020)
cat("\n--- C1a OUT-OF-SAMPLE PREDICTION ON HOLDOUT A (9 contiguous + 10 all states) ---\n")
# Fit S5_GeoIdeo_RegYr and S1_Base_SY on Discovery, predict within-state delta Gen_WindSolar_Share from delta RPS_binding!
m_disc_base <- feols(Gen_WindSolar_Share ~ RPS_binding * EverDeregulated + log_RGDP_pc | State + Year,
                     data = splits[["1_Discovery_40st_98_16"]], vcov = ~State)
m_disc_geo  <- feols(Gen_WindSolar_Share ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all +
                       RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc |
                       State + CensusRegion^Year,
                     data = splits[["1_Discovery_40st_98_16"]] %>% filter(!is.na(WindCF_z_all)), vcov = ~State)

b_geo <- coef(m_disc_geo)
oos_ha <- panel %>%
  filter(holdout_state, Year %in% c(1998L, 2016L, 2020L)) %>%
  group_by(State, EverDeregulated, WindCF_z_all, SolarCF_z_all, Urban_z_all, BaseIdeo_z_all) %>%
  summarise(
    d_WS_98_16  = Gen_WindSolar_Share[Year == 2016] - Gen_WindSolar_Share[Year == 1998],
    d_RPS_98_16 = RPS_binding[Year == 2016] - RPS_binding[Year == 1998],
    d_WS_98_20  = Gen_WindSolar_Share[Year == 2020] - Gen_WindSolar_Share[Year == 1998],
    d_RPS_98_20 = RPS_binding[Year == 2020] - RPS_binding[Year == 1998],
    .groups = "drop"
  ) %>%
  mutate(
    pred_slope_base = coef(m_disc_base)["RPS_binding"] + coef(m_disc_base)["RPS_binding:EverDeregulated"] * EverDeregulated,
    pred_dWS_base16 = pred_slope_base * d_RPS_98_16,
    pred_dWS_base20 = pred_slope_base * d_RPS_98_20,
    pred_slope_geo  = b_geo["RPS_binding"] + b_geo["RPS_binding:EverDeregulated"] * EverDeregulated +
                      b_geo["RPS_binding:WindCF_z_all"] * WindCF_z_all +
                      b_geo["RPS_binding:SolarCF_z_all"] * SolarCF_z_all +
                      b_geo["RPS_binding:Urban_z_all"] * Urban_z_all +
                      b_geo["RPS_binding:BaseIdeo_z_all"] * BaseIdeo_z_all,
    pred_dWS_geo16  = pred_slope_geo * d_RPS_98_16,
    pred_dWS_geo20  = pred_slope_geo * d_RPS_98_20,
    actual_ratio_16 = ifelse(d_RPS_98_16 > 0, d_WS_98_16 / d_RPS_98_16, NA_real_),
    actual_ratio_20 = ifelse(d_RPS_98_20 > 0, d_WS_98_20 / d_RPS_98_20, NA_real_)
  )
print(as.data.frame(oos_ha %>% select(State, EverDeregulated, d_RPS_98_16, d_WS_98_16, pred_dWS_geo16, d_RPS_98_20, d_WS_98_20, pred_dWS_geo20, actual_ratio_16, actual_ratio_20) %>%
  mutate(across(where(is.numeric), ~round(.x, 2)))), row.names = FALSE)
cat(sprintf("Holdout A OOS cor(actual, pred_geo) 98-16: r = %.3f (n=9) | 98-20: r = %.3f (n=9)\n",
            cor(oos_ha$d_WS_98_16, oos_ha$pred_dWS_geo16, use = "complete.obs"),
            cor(oos_ha$d_WS_98_20, oos_ha$pred_dWS_geo20, use = "complete.obs")))
cat(sprintf("Holdout A mean actual d_WS/d_RPS (RPS adopters): Regulated 98-16=%.2f, Dereg 98-16=%.2f | Regulated 98-20=%.2f, Dereg 98-20=%.2f\n",
            mean(oos_ha$actual_ratio_16[oos_ha$EverDeregulated == 0], na.rm = TRUE),
            mean(oos_ha$actual_ratio_16[oos_ha$EverDeregulated == 1], na.rm = TRUE),
            mean(oos_ha$actual_ratio_20[oos_ha$EverDeregulated == 0], na.rm = TRUE),
            mean(oos_ha$actual_ratio_20[oos_ha$EverDeregulated == 1], na.rm = TRUE)))
write_csv(oos_ha, file.path(out_dir, "kill_c1_1a_holdout_a_oos.csv"))

# 1B. Alternative FE & Clustering Battery (CRITICAL KILL TEST: EverDereg^Year, State[Year], i(Year, WindCF_z)!)
cat("\n--- C1a ALTERNATIVE FEs & CLUSTERING BATTERY (Discovery vs Full 50-state 98-20) ---\n")
fe_specs_c1a <- list(
  "FE1_State_Year"                = "RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc | State + Year",
  "FE2_State_CensusRegYr"         = "RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc | State + CensusRegion^Year",
  "FE3_State_BEARegYr"            = "RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc | State + BEARegion^Year",
  "FE4_State_CensusDivYr"         = "RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc | State + CensusDivision^Year",
  "FE5_State_DeregYr"             = "RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc | State + EverDeregulated^Year",
  "FE6_State_RegYr_DeregYr"       = "RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc | State + CensusRegion^Year + EverDeregulated^Year",
  "FE7_State_RegYr_WindCFxYr"     = "RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + i(Year, WindCF_z_all) + i(Year, SolarCF_z_all) + log_RGDP_pc | State + CensusRegion^Year + EverDeregulated^Year",
  "FE8_StateLinearTrends_Yr"      = "RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc | State[Year] + Year",
  "FE9_StateLinearTrends_RegYr"   = "RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc | State[Year] + CensusRegion^Year",
  "FE10_Base_NoGeo_DeregYr"       = "RPS_binding * EverDeregulated + log_RGDP_pc | State + CensusRegion^Year + EverDeregulated^Year",
  "FE11_Base_NoGeo_StateTrends"   = "RPS_binding * EverDeregulated + log_RGDP_pc | State[Year] + Year"
)

c1a_fe_rows <- list()
for (samp_nm in c("1_Discovery_40st_98_16", "7_Full_50st_98_16", "8_Full_50st_98_20")) {
  d_sub <- splits[[samp_nm]]
  for (fe_nm in names(fe_specs_c1a)) {
    rhs_fe <- fe_specs_c1a[[fe_nm]]
    d_use <- if (grepl("WindCF", rhs_fe)) d_sub %>% filter(!is.na(WindCF_z_all)) else d_sub
    fml <- as.formula(paste("Gen_WindSolar_Share ~", rhs_fe))
    m_st  <- tryCatch(feols(fml, data = d_use, vcov = ~State), error = function(e) NULL)
    if (is.null(m_st)) next
    m_tw  <- tryCatch(summary(m_st, vcov = ~State + Year), error = function(e) NULL)
    m_dk  <- tryCatch(summary(m_st, vcov = DK ~ Year), error = function(e) NULL)
    m_div <- tryCatch(summary(m_st, vcov = ~CensusDivision), error = function(e) NULL)

    get_p <- function(mod, trm) {
      if (is.null(mod)) return(c(NA_real_, NA_real_))
      ct <- coeftable(mod)
      if (!(trm %in% rownames(ct))) return(c(NA_real_, NA_real_))
      c(ct[trm, 2], ct[trm, 4])
    }
    trm <- "RPS_binding:EverDeregulated"
    r_m <- ext_coef(m_st, "RPS_binding")
    r_i <- ext_coef(m_st, trm)
    tw_i <- get_p(m_tw, trm)
    dk_i <- get_p(m_dk, trm)
    dv_i <- get_p(m_div, trm)
    c1a_fe_rows[[length(c1a_fe_rows) + 1]] <- tibble(
      Sample = samp_nm, FE_Spec = fe_nm, N = r_i$N, States = r_i$G,
      Reg_Est = r_m$Est, Reg_p_St = r_m$p,
      Int_Est = r_i$Est,
      SE_State = r_i$SE, p_State = r_i$p,
      SE_TW = tw_i[1], p_TW = tw_i[2],
      SE_DK = dk_i[1], p_DK = dk_i[2],
      SE_Div = dv_i[1], p_Div = dv_i[2]
    )
  }
}
c1a_fe_tbl <- bind_rows(c1a_fe_rows)
write_csv(c1a_fe_tbl, file.path(out_dir, "kill_c1_1b_c1a_fe_cluster.csv"))
print(as.data.frame(c1a_fe_tbl %>% filter(Sample %in% c("1_Discovery_40st_98_16", "8_Full_50st_98_20")) %>%
  mutate(across(where(is.numeric) & !c(N, States), ~round(.x, 4)))), row.names = FALSE)

# 1C. Alternative Deregulation Definitions (Time-varying UtilityDereg, IPP>50%, ISO/RTO!)
cat("\n--- C1a ALTERNATIVE MARKET STRUCTURE DEFINITIONS (Full 50-state 98-20 & Discovery) ---\n")
alt_dereg_vars <- c("EverDeregulated", "UtilityDereg", "IPP_High_50", "Ever_IPP_50", "ISO_RTO_Maj", "ISO_RTO_Early")
c1a_alt_rows <- list()
for (samp_nm in c("1_Discovery_40st_98_16", "8_Full_50st_98_20")) {
  d_use <- splits[[samp_nm]] %>% filter(!is.na(WindCF_z_all))
  for (mv in alt_dereg_vars) {
    for (fe in c("State + CensusRegion^Year", "State + CensusRegion^Year + EverDeregulated^Year", "State[Year] + Year")) {
      # Note: if mv is time-varying (UtilityDereg, IPP_High_50), main effect is included by `*`
      fe_use <- gsub("EverDeregulated", ifelse(mv %in% c("EverDeregulated", "Ever_IPP_50", "ISO_RTO_Maj", "ISO_RTO_Early"), mv, "EverDeregulated"), fe)
      fml <- as.formula(paste0(
        "Gen_WindSolar_Share ~ RPS_binding * ", mv,
        " + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc | ", fe_use
      ))
      m <- tryCatch(feols(fml, data = d_use, vcov = ~State), error = function(e) NULL)
      if (is.null(m)) next
      int_trm <- paste0("RPS_binding:", mv)
      r_m <- ext_coef(m, "RPS_binding")
      r_i <- ext_coef(m, int_trm)
      c1a_alt_rows[[length(c1a_alt_rows) + 1]] <- tibble(
        Sample = samp_nm, ModVar = mv, FE = fe, N = r_i$N,
        Main_Est = r_m$Est, Main_p = r_m$p,
        Int_Est = r_i$Est, Int_SE = r_i$SE, Int_p = r_i$p
      )
    }
  }
  # Also 3-way Market_Regime: Dereg_Retail_ISO vs Regulated_ISO vs Regulated_NonISO (ref = Regulated_NonISO)
  m_3way <- feols(Gen_WindSolar_Share ~ RPS_binding * i(Market_Regime, ref = "Regulated_NonISO") +
                    RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all +
                    RPS_binding:BaseIdeo_z_all + log_RGDP_pc | State + CensusRegion^Year,
                  data = d_use, vcov = ~State)
  ct3 <- coeftable(m_3way)
  for (rn in rownames(ct3)[grepl("RPS_binding", rownames(ct3)) & !grepl("WindCF|SolarCF|Urban|BaseIdeo", rownames(ct3))]) {
    c1a_alt_rows[[length(c1a_alt_rows) + 1]] <- tibble(
      Sample = samp_nm, ModVar = paste0("3Way_", rn), FE = "State + CensusRegion^Year", N = nobs(m_3way),
      Main_Est = NA_real_, Main_p = NA_real_,
      Int_Est = ct3[rn, 1], Int_SE = ct3[rn, 2], Int_p = ct3[rn, 4]
    )
  }
}
c1a_alt_tbl <- bind_rows(c1a_alt_rows)
write_csv(c1a_alt_tbl, file.path(out_dir, "kill_c1_1c_c1a_alt_dereg.csv"))
print(as.data.frame(c1a_alt_tbl %>% mutate(across(where(is.numeric) & !N, ~round(.x, 4)))), row.names = FALSE)

# 1D. Pre-Trends & Lead/Lag Dynamics for C1a (Full 50-state 98-20 & Discovery)
cat("\n--- C1a LEAD/LAG PRE-TREND CHECK (t+3..t+1, t, t-1..t-5) ---\n")
c1a_ll_rows <- list()
rps_lags <- c("RPS_binding_lead3", "RPS_binding_lead2", "RPS_binding_lead1",
              "RPS_binding_lag0", "RPS_binding_lag1", "RPS_binding_lag2",
              "RPS_binding_lag3", "RPS_binding_lag4", "RPS_binding_lag5")
for (samp_nm in c("1_Discovery_40st_98_16", "8_Full_50st_98_20")) {
  d_use <- splits[[samp_nm]] %>% filter(!is.na(WindCF_z_all))
  for (fe in c("State + CensusRegion^Year", "State + CensusRegion^Year + EverDeregulated^Year", "State[Year] + Year")) {
    for (xv in rps_lags) {
      fml <- as.formula(paste0(
        "Gen_WindSolar_Share ~ ", xv, " * EverDeregulated + ", xv, ":WindCF_z_all + ",
        xv, ":SolarCF_z_all + ", xv, ":Urban_z_all + ", xv, ":BaseIdeo_z_all + log_RGDP_pc | ", fe
      ))
      m <- tryCatch(feols(fml, data = d_use, vcov = ~State), error = function(e) NULL)
      r_m <- ext_coef(m, xv)
      r_i <- ext_coef(m, paste0(xv, ":EverDeregulated"))
      c1a_ll_rows[[length(c1a_ll_rows) + 1]] <- tibble(
        Sample = samp_nm, FE = fe, Shift = xv, N = r_i$N,
        Reg_Est = r_m$Est, Reg_p = r_m$p,
        Int_Est = r_i$Est, Int_SE = r_i$SE, Int_p = r_i$p
      )
    }
    # Joint simultaneous lead2 + lag0 + lag2 test
    fml_j <- as.formula(paste0(
      "Gen_WindSolar_Share ~ RPS_binding_lead2 * EverDeregulated + RPS_binding * EverDeregulated + RPS_binding_lag2 * EverDeregulated + ",
      "RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc | ", fe
    ))
    mj <- tryCatch(feols(fml_j, data = d_use, vcov = ~State), error = function(e) NULL)
    if (!is.null(mj)) {
      for (trm in c("RPS_binding_lead2:EverDeregulated", "EverDeregulated:RPS_binding", "RPS_binding:EverDeregulated", "EverDeregulated:RPS_binding_lag2", "RPS_binding_lag2:EverDeregulated")) {
        if (trm %in% names(coef(mj))) {
          rj <- ext_coef(mj, trm)
          c1a_ll_rows[[length(c1a_ll_rows) + 1]] <- tibble(
            Sample = samp_nm, FE = fe, Shift = paste0("JOINT_", trm), N = rj$N,
            Reg_Est = NA_real_, Reg_p = NA_real_,
            Int_Est = rj$Est, Int_SE = rj$SE, Int_p = rj$p
          )
        }
      }
    }
  }
}
c1a_ll_tbl <- bind_rows(c1a_ll_rows)
write_csv(c1a_ll_tbl, file.path(out_dir, "kill_c1_1d_c1a_leads_lags.csv"))
print(as.data.frame(c1a_ll_tbl %>% filter(Sample == "8_Full_50st_98_20") %>%
  mutate(across(where(is.numeric) & !N, ~round(.x, 4)))), row.names = FALSE)

# 1E. 50-State LOSO & Outlier Stress Test for C1a
cat("\n--- C1a 50-STATE LOSO & SIMULTANEOUS OUTLIER DROPS (Full 98-20) ---\n")
d_full_geo <- splits[["8_Full_50st_98_20"]] %>% filter(!is.na(WindCF_z_all)) # 48 states
d_full_all <- splits[["8_Full_50st_98_20"]] # 50 states

loso_c1a <- map_dfr(sort(unique(d_full_all$State)), function(st) {
  m_base <- feols(Gen_WindSolar_Share ~ RPS_binding * EverDeregulated + log_RGDP_pc | State + CensusRegion^Year,
                  data = d_full_all %>% filter(State != st), vcov = ~State)
  m_geo  <- feols(Gen_WindSolar_Share ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all +
                    RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc |
                    State + CensusRegion^Year,
                  data = d_full_geo %>% filter(State != st), vcov = ~State)
  m_dy   <- feols(Gen_WindSolar_Share ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all +
                    RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc |
                    State + CensusRegion^Year + EverDeregulated^Year,
                  data = d_full_geo %>% filter(State != st), vcov = ~State)
  rb <- ext_coef(m_base, "RPS_binding:EverDeregulated")
  rg <- ext_coef(m_geo,  "RPS_binding:EverDeregulated")
  rd <- ext_coef(m_dy,   "RPS_binding:EverDeregulated")
  tibble(Dropped = st,
         Base_Est = rb$Est, Base_p = rb$p,
         Geo_Est  = rg$Est, Geo_p  = rg$p,
         GeoDY_Est = rd$Est, GeoDY_p = rd$p)
})

# Simultaneous drop sets
drop_sets <- list(
  "Drop_All13_Listed" = c("VT", "ID", "ME", "IA", "CA", "TX", "NY", "HI", "DE", "OH", "WY", "ND", "WV"),
  "Drop_PlainsWind7"  = c("IA", "KS", "OK", "ND", "SD", "MN", "TX"),
  "Drop_TopWind5"     = c("IA", "KS", "OK", "SD", "MN"),
  "Drop_VT_ID_HI_AK"  = c("VT", "ID", "HI", "AK"),
  "Drop_CA_TX_NY_IA"  = c("CA", "TX", "NY", "IA")
)
sim_c1a <- map_dfr(names(drop_sets), function(nm) {
  dr <- drop_sets[[nm]]
  m_base <- feols(Gen_WindSolar_Share ~ RPS_binding * EverDeregulated + log_RGDP_pc | State + CensusRegion^Year,
                  data = d_full_all %>% filter(!State %in% dr), vcov = ~State)
  m_geo  <- feols(Gen_WindSolar_Share ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all +
                    RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc |
                    State + CensusRegion^Year,
                  data = d_full_geo %>% filter(!State %in% dr), vcov = ~State)
  m_dy   <- feols(Gen_WindSolar_Share ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all +
                    RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc |
                    State + CensusRegion^Year + EverDeregulated^Year,
                  data = d_full_geo %>% filter(!State %in% dr), vcov = ~State)
  rb <- ext_coef(m_base, "RPS_binding:EverDeregulated")
  rg <- ext_coef(m_geo,  "RPS_binding:EverDeregulated")
  rd <- ext_coef(m_dy,   "RPS_binding:EverDeregulated")
  tibble(Dropped = nm,
         Base_Est = rb$Est, Base_p = rb$p,
         Geo_Est  = rg$Est, Geo_p  = rg$p,
         GeoDY_Est = rd$Est, GeoDY_p = rd$p)
})
loso_c1a_all <- bind_rows(loso_c1a, sim_c1a)
write_csv(loso_c1a_all, file.path(out_dir, "kill_c1_1f_c1a_loso.csv"))

cat(sprintf("50-state LOSO (Geo RegYr): Est [%.4f, %.4f], p [%.4f, %.4f], pass p<0.05 = %d/50\n",
            min(loso_c1a$Geo_Est), max(loso_c1a$Geo_Est), min(loso_c1a$Geo_p), max(loso_c1a$Geo_p), sum(loso_c1a$Geo_p < 0.05)))
cat(sprintf("50-state LOSO (Geo RegYr+DeregYr): Est [%.4f, %.4f], p [%.4f, %.4f], pass p<0.05 = %d/50\n",
            min(loso_c1a$GeoDY_Est), max(loso_c1a$GeoDY_Est), min(loso_c1a$GeoDY_p), max(loso_c1a$GeoDY_p), sum(loso_c1a$GeoDY_p < 0.05)))
cat("Worst 5 single drops (Geo RegYr):\n")
print(as.data.frame(loso_c1a %>% arrange(desc(Geo_p)) %>% head(5) %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)
cat("Simultaneous Outlier Drops:\n")
print(as.data.frame(sim_c1a %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 1F. B = 500 State-Level Fisher Permutation Test for C1a (Full 50-state 98-20)
cat("\n--- C1a B = 500 STATE-LEVEL FISHER PERMUTATION INFERENCE (Full 98-20, 48 geo states) ---\n")
B_perm <- 500L
st_list48 <- sort(unique(d_full_geo$State))
st_dereg48 <- d_full_geo %>% distinct(State, EverDeregulated) %>% arrange(State) %>% pull(EverDeregulated)
rps_wide48 <- d_full_geo %>% select(State, Year, RPS_binding)

obs_m_geo <- feols(Gen_WindSolar_Share ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all +
                     RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc |
                     State + CensusRegion^Year, data = d_full_geo, vcov = ~State)
obs_b_geo <- coef(obs_m_geo)["RPS_binding:EverDeregulated"]
obs_t_geo <- coeftable(obs_m_geo)["RPS_binding:EverDeregulated", 3]

obs_m_dy <- feols(Gen_WindSolar_Share ~ RPS_binding * EverDeregulated + RPS_binding:WindCF_z_all +
                    RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc |
                    State + CensusRegion^Year + EverDeregulated^Year, data = d_full_geo, vcov = ~State)
obs_b_dy <- coef(obs_m_dy)["RPS_binding:EverDeregulated"]
obs_t_dy <- coeftable(obs_m_dy)["RPS_binding:EverDeregulated", 3]

perm_b_dereg_geo <- numeric(B_perm); perm_t_dereg_geo <- numeric(B_perm)
perm_b_dereg_dy  <- numeric(B_perm); perm_t_dereg_dy  <- numeric(B_perm)
perm_b_rps_geo   <- numeric(B_perm); perm_t_rps_geo   <- numeric(B_perm)

set.seed(20261225)
for (b in seq_len(B_perm)) {
  # Perm 1: permute EverDeregulated across states
  dmap <- setNames(sample(st_dereg48), st_list48)
  dp <- d_full_geo
  dp$EverDereg_p <- dmap[dp$State]
  m1 <- tryCatch(feols(Gen_WindSolar_Share ~ RPS_binding * EverDereg_p + RPS_binding:WindCF_z_all +
                         RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc |
                         State + CensusRegion^Year, data = dp, vcov = ~State), error = function(e) NULL)
  m2 <- tryCatch(feols(Gen_WindSolar_Share ~ RPS_binding * EverDereg_p + RPS_binding:WindCF_z_all +
                         RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc |
                         State + CensusRegion^Year + EverDereg_p^Year, data = dp, vcov = ~State), error = function(e) NULL)
  perm_b_dereg_geo[b] <- if (!is.null(m1)) coef(m1)["RPS_binding:EverDereg_p"] else NA_real_
  perm_t_dereg_geo[b] <- if (!is.null(m1)) coeftable(m1)["RPS_binding:EverDereg_p", 3] else NA_real_
  perm_b_dereg_dy[b]  <- if (!is.null(m2)) coef(m2)["RPS_binding:EverDereg_p"] else NA_real_
  perm_t_dereg_dy[b]  <- if (!is.null(m2)) coeftable(m2)["RPS_binding:EverDereg_p", 3] else NA_real_

  # Perm 2: permute whole RPS_binding state trajectories across states
  smap <- setNames(sample(st_list48), st_list48)
  rps_p <- rps_wide48 %>% mutate(State = unname(smap[State])) %>% rename(RPS_p = RPS_binding)
  dp2 <- d_full_geo %>% left_join(rps_p, by = c("State", "Year"))
  m3 <- tryCatch(feols(Gen_WindSolar_Share ~ RPS_p * EverDeregulated + RPS_p:WindCF_z_all +
                         RPS_p:SolarCF_z_all + RPS_p:Urban_z_all + RPS_p:BaseIdeo_z_all + log_RGDP_pc |
                         State + CensusRegion^Year, data = dp2, vcov = ~State), error = function(e) NULL)
  perm_b_rps_geo[b] <- if (!is.null(m3)) coef(m3)["RPS_p:EverDeregulated"] else NA_real_
  perm_t_rps_geo[b] <- if (!is.null(m3)) coeftable(m3)["RPS_p:EverDeregulated", 3] else NA_real_
}

perm_c1a <- tibble(
  Test = c("C1a_PermEverDereg_RegYr", "C1a_PermEverDereg_RegYrDeregYr", "C1a_PermRPSTraj_RegYr"),
  Obs_Est = c(obs_b_geo, obs_b_dy, obs_b_geo),
  Obs_t   = c(obs_t_geo, obs_t_dy, obs_t_geo),
  B_valid = c(sum(!is.na(perm_b_dereg_geo)), sum(!is.na(perm_b_dereg_dy)), sum(!is.na(perm_b_rps_geo))),
  RI_p_coef = c(
    mean(abs(perm_b_dereg_geo) >= abs(obs_b_geo), na.rm = TRUE),
    mean(abs(perm_b_dereg_dy)  >= abs(obs_b_dy),  na.rm = TRUE),
    mean(abs(perm_b_rps_geo)   >= abs(obs_b_geo), na.rm = TRUE)
  ),
  RI_p_tstat = c(
    mean(abs(perm_t_dereg_geo) >= abs(obs_t_geo), na.rm = TRUE),
    mean(abs(perm_t_dereg_dy)  >= abs(obs_t_dy),  na.rm = TRUE),
    mean(abs(perm_t_rps_geo)   >= abs(obs_t_geo), na.rm = TRUE)
  )
)
write_csv(perm_c1a, file.path(out_dir, "kill_c1_1e_c1a_perm.csv"))
print(as.data.frame(perm_c1a %>% mutate(across(where(is.numeric) & !B_valid, ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# MODULE 2: KILL-TEST CLAIM C1b — 3-WAY ELECTRIC CO2 DECOMPOSITION & RECONCILIATION
# ==============================================================================
cat("\n================================================================================\n")
cat("MODULE 2: KILL-TEST CLAIM C1b (3-WAY DECOMPOSITION & HUNTER 4 vs 5 RECONCILE)\n")
cat("================================================================================\n")

dvs_3way <- c("log_Elec_CO2_pc", "comp1_log_CO2_per_MWh", "comp2_log_GenToSales", "comp3_log_Sales_pc", "log_NonElec_CO2_pc", "Elec_CO2_pc")

# 2A. Split Comparison Table for climate_irt_lag1 (Unweighted, Pop-Weighted, NoVTID, xEverDereg) and Cap-and-Trade!
c1b_split_rows <- list()
for (sp_nm in names(splits)) {
  dat <- splits[[sp_nm]] %>% filter(!is.na(comp2_log_GenToSales))
  dat_novtid <- dat %>% filter(!State %in% c("VT", "ID"))

  run_block <- function(d_use, rhs, trm_keep, fe_str, lbl, wt = FALSE) {
    map_dfr(dvs_3way, function(dv) {
      fml <- as.formula(paste0(dv, " ~ ", rhs, " | ", fe_str))
      m <- tryCatch({
        if (wt) feols(fml, data = d_use, weights = ~Pop_Thousands, vcov = ~State)
        else feols(fml, data = d_use, vcov = ~State)
      }, error = function(e) NULL)
      r <- ext_coef(m, trm_keep)
      tibble(Split = sp_nm, Model = lbl, FE = fe_str, Term = trm_keep, DV = dv,
             N = r$N, States = r$G, Est = r$Est, SE = r$SE, p = r$p)
    })
  }

  # 1. Unweighted climate_irt_lag1
  c1b_split_rows[[length(c1b_split_rows) + 1]] <- run_block(dat, "climate_irt_lag1 + log_RGDP_pc", "climate_irt_lag1", "State + Year", "IRT_All_Unw_SY")
  c1b_split_rows[[length(c1b_split_rows) + 1]] <- run_block(dat, "climate_irt_lag1 + log_RGDP_pc", "climate_irt_lag1", "State + CensusRegion^Year", "IRT_All_Unw_RegYr")
  # 2. Pop-Weighted climate_irt_lag1
  c1b_split_rows[[length(c1b_split_rows) + 1]] <- run_block(dat, "climate_irt_lag1 + log_RGDP_pc", "climate_irt_lag1", "State + Year", "IRT_All_PopWt_SY", wt = TRUE)
  c1b_split_rows[[length(c1b_split_rows) + 1]] <- run_block(dat, "climate_irt_lag1 + log_RGDP_pc", "climate_irt_lag1", "State + CensusRegion^Year", "IRT_All_PopWt_RegYr", wt = TRUE)
  # 3. NoVTID Unweighted
  c1b_split_rows[[length(c1b_split_rows) + 1]] <- run_block(dat_novtid, "climate_irt_lag1 + log_RGDP_pc", "climate_irt_lag1", "State + CensusRegion^Year", "IRT_NoVTID_RegYr")
  # 4. climate_irt_lag1 x EverDeregulated (both All & NoVTID, RegYr & RegYr+DeregYr)
  c1b_split_rows[[length(c1b_split_rows) + 1]] <- run_block(dat, "climate_irt_lag1 * EverDeregulated + log_RGDP_pc", "climate_irt_lag1", "State + CensusRegion^Year", "IRT_xDereg_RegSlope_All")
  c1b_split_rows[[length(c1b_split_rows) + 1]] <- run_block(dat, "climate_irt_lag1 * EverDeregulated + log_RGDP_pc", "climate_irt_lag1:EverDeregulated", "State + CensusRegion^Year", "IRT_xDereg_Int_All")
  c1b_split_rows[[length(c1b_split_rows) + 1]] <- run_block(dat_novtid, "climate_irt_lag1 * EverDeregulated + log_RGDP_pc", "climate_irt_lag1:EverDeregulated", "State + CensusRegion^Year", "IRT_xDereg_Int_NoVTID")
  # Also Deregulated subgroup only (to compute exact % share of log_Elec_CO2_pc accounted for by comp2!)
  c1b_split_rows[[length(c1b_split_rows) + 1]] <- run_block(dat %>% filter(EverDeregulated == 1), "climate_irt_lag1 + log_RGDP_pc", "climate_irt_lag1", "State + CensusRegion^Year", "IRT_DeregOnly_RegYr")
  c1b_split_rows[[length(c1b_split_rows) + 1]] <- run_block(dat %>% filter(EverDeregulated == 0), "climate_irt_lag1 + log_RGDP_pc", "climate_irt_lag1", "State + CensusRegion^Year", "IRT_RegOnly_RegYr")
  # 5. Cap-and-trade (environment_ghg_cap_21_lag1 -> ghg_cap_lag1)
  c1b_split_rows[[length(c1b_split_rows) + 1]] <- run_block(dat_novtid, "ghg_cap_lag1 + log_RGDP_pc", "ghg_cap_lag1", "State + Year", "CapTrade_NoVTID_SY")
  c1b_split_rows[[length(c1b_split_rows) + 1]] <- run_block(dat_novtid, "ghg_cap_lag1 + log_RGDP_pc", "ghg_cap_lag1", "State + CensusRegion^Year", "CapTrade_NoVTID_RegYr")
  c1b_split_rows[[length(c1b_split_rows) + 1]] <- run_block(dat, "ghg_cap_lag1 + log_RGDP_pc", "ghg_cap_lag1", "State + CensusRegion^Year", "CapTrade_All_RegYr")
}
c1b_splits <- bind_rows(c1b_split_rows)
write_csv(c1b_splits, file.path(out_dir, "kill_c1_2a_c1b_splits.csv"))

# Print wide decomposition summary across key splits
cat("\n--- C1b SPLIT SUMMARY (Discovery | HoldoutA 98-16 | HoldoutA 98-20 | HoldoutB 17-20 | Full 98-20) ---\n")
c1b_wide <- c1b_splits %>%
  filter(Split %in% c("1_Discovery_40st_98_16", "2_HoldoutA_10st_98_16", "3_HoldoutA_10st_98_20", "5_HoldoutB_50st_17_20", "8_Full_50st_98_20"),
         Model %in% c("IRT_All_Unw_RegYr", "IRT_All_PopWt_RegYr", "IRT_xDereg_Int_All", "IRT_DeregOnly_RegYr", "IRT_RegOnly_RegYr", "CapTrade_NoVTID_RegYr", "CapTrade_All_RegYr"),
         DV %in% c("log_Elec_CO2_pc", "comp1_log_CO2_per_MWh", "comp2_log_GenToSales", "comp3_log_Sales_pc", "log_NonElec_CO2_pc")) %>%
  mutate(cell = sprintf("%.3f (p=%.3f)", Est, p)) %>%
  select(Model, Split, DV, cell) %>%
  pivot_wider(names_from = DV, values_from = cell)
print(as.data.frame(c1b_wide), row.names = FALSE)

# 2B. Alternative FEs & Clustering for C1b (Full 50-state 98-20 & Discovery)
cat("\n--- C1b ALTERNATIVE FEs & CLUSTERING (Full 50-state 98-20) ---\n")
fe_list_c1b <- c("State + Year", "State + CensusRegion^Year", "State + BEARegion^Year",
                 "State + CensusDivision^Year", "State + EverDeregulated^Year",
                 "State + CensusRegion^Year + EverDeregulated^Year",
                 "State[Year] + Year", "State[Year] + CensusRegion^Year")

c1b_fe_rows <- list()
for (samp_nm in c("1_Discovery_40st_98_16", "8_Full_50st_98_20")) {
  dat <- splits[[samp_nm]] %>% filter(!is.na(comp2_log_GenToSales))
  for (fe_str in fe_list_c1b) {
    for (mod_spec in list(
      list(nm = "IRT_Unw",      rhs = "climate_irt_lag1 + log_RGDP_pc",                  trm = "climate_irt_lag1",                  wt = FALSE, d = dat),
      list(nm = "IRT_PopWt",    rhs = "climate_irt_lag1 + log_RGDP_pc",                  trm = "climate_irt_lag1",                  wt = TRUE,  d = dat),
      list(nm = "IRT_xDereg",   rhs = "climate_irt_lag1 * EverDeregulated + log_RGDP_pc",trm = "climate_irt_lag1:EverDeregulated",  wt = FALSE, d = dat),
      list(nm = "CapTrade_All", rhs = "ghg_cap_lag1 + log_RGDP_pc",                      trm = "ghg_cap_lag1",                      wt = FALSE, d = dat),
      list(nm = "CapTrade_NoVTID", rhs = "ghg_cap_lag1 + log_RGDP_pc",                   trm = "ghg_cap_lag1",                      wt = FALSE, d = dat %>% filter(!State %in% c("VT", "ID")))
    )) {
      for (dv in c("log_Elec_CO2_pc", "comp1_log_CO2_per_MWh", "comp2_log_GenToSales", "comp3_log_Sales_pc")) {
        fml <- as.formula(paste0(dv, " ~ ", mod_spec$rhs, " | ", fe_str))
        m_st <- tryCatch({
          if (mod_spec$wt) feols(fml, data = mod_spec$d, weights = ~Pop_Thousands, vcov = ~State)
          else feols(fml, data = mod_spec$d, vcov = ~State)
        }, error = function(e) NULL)
        if (is.null(m_st)) next
        m_tw  <- tryCatch(summary(m_st, vcov = ~State + Year), error = function(e) NULL)
        m_dk  <- tryCatch(summary(m_st, vcov = DK ~ Year), error = function(e) NULL)
        m_div <- tryCatch(summary(m_st, vcov = ~CensusDivision), error = function(e) NULL)
        gp <- function(m) {
          if (is.null(m)) return(c(NA_real_, NA_real_))
          ct <- coeftable(m)
          if (!(mod_spec$trm %in% rownames(ct))) return(c(NA_real_, NA_real_))
          c(ct[mod_spec$trm, 2], ct[mod_spec$trm, 4])
        }
        r0 <- ext_coef(m_st, mod_spec$trm)
        tw <- gp(m_tw); dk <- gp(m_dk); dv_c <- gp(m_div)
        c1b_fe_rows[[length(c1b_fe_rows) + 1]] <- tibble(
          Sample = samp_nm, Model = mod_spec$nm, FE = fe_str, DV = dv, N = r0$N,
          Est = r0$Est, SE_St = r0$SE, p_St = r0$p,
          SE_TW = tw[1], p_TW = tw[2], SE_DK = dk[1], p_DK = dk[2], SE_Div = dv_c[1], p_Div = dv_c[2]
        )
      }
    }
  }
}
c1b_fe_tbl <- bind_rows(c1b_fe_rows)
write_csv(c1b_fe_tbl, file.path(out_dir, "kill_c1_2b_c1b_fe_cluster.csv"))
print(as.data.frame(c1b_fe_tbl %>%
  filter(Sample == "8_Full_50st_98_20", DV %in% c("comp1_log_CO2_per_MWh", "comp2_log_GenToSales", "comp3_log_Sales_pc")) %>%
  mutate(across(where(is.numeric) & !N, ~round(.x, 4)))), row.names = FALSE)

# 2C. CRITICAL RECONCILIATION TEST: HUNTER 4 vs HUNTER 5
# Leads -3,-2,-1, Lag 0, Lags 1,2,3,4,5 across comp1, comp2, comp3, log_Elec_CO2_pc
# under State+Year, State+RegYr, State[Year]+Year, State[Year]+RegYr
# overall (unweighted + pop-weighted), NoVTID, AND split by EverDeregulated == 0 vs 1!
cat("\n--- C1b CRITICAL RECONCILIATION: LEADS (-3..-1) & LAGS (0..5) ACROSS FEs & DEREG ---\n")
irt_shifts <- tibble(
  k = c(-3L, -2L, -1L, 0L, 1L, 2L, 3L, 4L, 5L),
  col = c("climate_irt_lead3", "climate_irt_lead2", "climate_irt_lead1",
          "climate_irt_lag0", "climate_irt_lag1", "climate_irt_lag2",
          "climate_irt_lag3", "climate_irt_lag4", "climate_irt_lag5")
)

rec_rows <- list()
for (samp_nm in c("1_Discovery_40st_98_16", "8_Full_50st_98_20")) {
  base_d <- splits[[samp_nm]] %>% filter(!is.na(comp2_log_GenToSales))
  # For strict Discovery, prevent leads from peeking into 2017-2020!
  if (samp_nm == "1_Discovery_40st_98_16") {
    base_d <- base_d %>%
      arrange(State, Year) %>%
      group_by(State) %>%
      mutate(
        climate_irt_lead1 = lead(climate_irt, 1),
        climate_irt_lead2 = lead(climate_irt, 2),
        climate_irt_lead3 = lead(climate_irt, 3),
        climate_irt_lag1  = lag(climate_irt, 1),
        climate_irt_lag2  = lag(climate_irt, 2),
        climate_irt_lag3  = lag(climate_irt, 3),
        climate_irt_lag4  = lag(climate_irt, 4),
        climate_irt_lag5  = lag(climate_irt, 5)
      ) %>%
      ungroup()
  }

  groups_rec <- list(
    list(g = "All_Unw",     d = base_d,                                  wt = FALSE),
    list(g = "All_PopWt",   d = base_d,                                  wt = TRUE),
    list(g = "NoVTID_Unw",  d = base_d %>% filter(!State %in% c("VT", "ID")), wt = FALSE),
    list(g = "Regulated",   d = base_d %>% filter(EverDeregulated == 0), wt = FALSE),
    list(g = "Deregulated", d = base_d %>% filter(EverDeregulated == 1), wt = FALSE)
  )

  for (gr in groups_rec) {
    for (fe_str in c("State + Year", "State + CensusRegion^Year", "State[Year] + Year", "State[Year] + CensusRegion^Year")) {
      for (i in seq_len(nrow(irt_shifts))) {
        xv <- irt_shifts$col[i]; kk <- irt_shifts$k[i]
        for (dv in c("log_Elec_CO2_pc", "comp1_log_CO2_per_MWh", "comp2_log_GenToSales", "comp3_log_Sales_pc")) {
          fml <- as.formula(paste0(dv, " ~ ", xv, " + log_RGDP_pc | ", fe_str))
          m <- tryCatch({
            if (gr$wt) feols(fml, data = gr$d, weights = ~Pop_Thousands, vcov = ~State)
            else feols(fml, data = gr$d, vcov = ~State)
          }, error = function(e) NULL)
          r <- ext_coef(m, xv)
          rec_rows[[length(rec_rows) + 1]] <- tibble(
            Sample = samp_nm, Group = gr$g, FE = fe_str, k = kk, DV = dv,
            N = r$N, Est = r$Est, SE = r$SE, p = r$p
          )
        }
      }
    }
  }
}
c1b_rec <- bind_rows(rec_rows)
write_csv(c1b_rec, file.path(out_dir, "kill_c1_2c_c1b_reconcile.csv"))

# Also run Lead/Lag check for Cap-and-Trade (ghg_cap) on Full 50-state & Discovery!
cap_shifts <- tibble(
  k = c(-3L, -2L, -1L, 0L, 1L, 2L, 3L, 4L, 5L),
  col = c("ghg_cap_lead3", "ghg_cap_lead2", "ghg_cap_lead1",
          "ghg_cap_lag0", "ghg_cap_lag1", "ghg_cap_lag2",
          "ghg_cap_lag3", "ghg_cap_lag4", "ghg_cap_lag5")
)
cap_ll_rows <- list()
for (samp_nm in c("1_Discovery_40st_98_16", "8_Full_50st_98_20")) {
  base_d <- splits[[samp_nm]] %>% filter(!is.na(comp2_log_GenToSales))
  if (samp_nm == "1_Discovery_40st_98_16") {
    base_d <- base_d %>% arrange(State, Year) %>% group_by(State) %>%
      mutate(ghg_cap_lead1 = lead(environment_ghg_cap_21, 1),
             ghg_cap_lead2 = lead(environment_ghg_cap_21, 2),
             ghg_cap_lead3 = lead(environment_ghg_cap_21, 3),
             ghg_cap_lag1  = lag(environment_ghg_cap_21, 1),
             ghg_cap_lag2  = lag(environment_ghg_cap_21, 2),
             ghg_cap_lag3  = lag(environment_ghg_cap_21, 3),
             ghg_cap_lag4  = lag(environment_ghg_cap_21, 4),
             ghg_cap_lag5  = lag(environment_ghg_cap_21, 5)) %>% ungroup()
  }
  for (fe_str in c("State + Year", "State + CensusRegion^Year", "State[Year] + Year")) {
    for (i in seq_len(nrow(cap_shifts))) {
      xv <- cap_shifts$col[i]; kk <- cap_shifts$k[i]
      for (dv in c("log_Elec_CO2_pc", "comp1_log_CO2_per_MWh", "comp2_log_GenToSales", "comp3_log_Sales_pc")) {
        m <- tryCatch(feols(as.formula(paste0(dv, " ~ ", xv, " + log_RGDP_pc | ", fe_str)),
                            data = base_d %>% filter(!State %in% c("VT", "ID")), vcov = ~State), error = function(e) NULL)
        r <- ext_coef(m, xv)
        cap_ll_rows[[length(cap_ll_rows) + 1]] <- tibble(
          Sample = samp_nm, FE = fe_str, k = kk, DV = dv, N = r$N, Est = r$Est, SE = r$SE, p = r$p
        )
      }
    }
  }
}
cap_ll_tbl <- bind_rows(cap_ll_rows)
write_csv(cap_ll_tbl, file.path(out_dir, "kill_c1_2c_captrade_leads_lags.csv"))

# Print concise Reconciliation summary for Full Sample (50 states, 98-20)
cat("\nRECONCILIATION TABLE — Full Sample (50 states, 1998-2020), climate_irt leads/lags:\n")
rec_print <- c1b_rec %>%
  filter(Sample == "8_Full_50st_98_20",
         Group %in% c("All_Unw", "All_PopWt", "Regulated", "Deregulated"),
         FE %in% c("State + CensusRegion^Year", "State[Year] + Year")) %>%
  mutate(cell = sprintf("%.3f(%.2f)", Est, p)) %>%
  select(Group, FE, k, DV, cell) %>%
  pivot_wider(names_from = DV, values_from = cell)
print(as.data.frame(rec_print), row.names = FALSE)

cat("\nCAP-AND-TRADE LEADS/LAGS (NoVTID, Full 50-state 98-20 vs Discovery):\n")
cap_print <- cap_ll_tbl %>%
  filter(FE %in% c("State + CensusRegion^Year", "State[Year] + Year")) %>%
  mutate(cell = sprintf("%.3f(%.2f)", Est, p)) %>%
  select(Sample, FE, k, DV, cell) %>%
  pivot_wider(names_from = DV, values_from = cell)
print(as.data.frame(cap_print), row.names = FALSE)

# 2D. 50-State LOSO & Outlier Drops for C1b (Full 50-state 98-20)
cat("\n--- C1b 50-STATE LOSO & OUTLIER DROPS (Full 98-20) ---\n")
d_full_c1b <- splits[["8_Full_50st_98_20"]] %>% filter(!is.na(comp2_log_GenToSales))
loso_c1b <- map_dfr(sort(unique(d_full_c1b$State)), function(st) {
  ds <- d_full_c1b %>% filter(State != st)
  m_pop  <- feols(comp2_log_GenToSales ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year, data = ds, weights = ~Pop_Thousands, vcov = ~State)
  m_xder <- feols(comp2_log_GenToSales ~ climate_irt_lag1 * EverDeregulated + log_RGDP_pc | State + CensusRegion^Year, data = ds, vcov = ~State)
  m_cap  <- feols(comp2_log_GenToSales ~ ghg_cap_lag1 + log_RGDP_pc | State + CensusRegion^Year, data = ds, vcov = ~State)
  m_c1tr <- feols(comp1_log_CO2_per_MWh ~ climate_irt_lag3 + log_RGDP_pc | State[Year] + Year, data = ds, vcov = ~State)
  m_c3   <- feols(comp3_log_Sales_pc ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year, data = ds, vcov = ~State)
  tibble(
    Dropped = st,
    Comp2_PopWt_Est = coef(m_pop)["climate_irt_lag1"],               Comp2_PopWt_p = pvalue(m_pop)["climate_irt_lag1"],
    Comp2_xDereg_Est = coef(m_xder)["climate_irt_lag1:EverDeregulated"], Comp2_xDereg_p = pvalue(m_xder)["climate_irt_lag1:EverDeregulated"],
    Comp2_Cap_Est   = coef(m_cap)["ghg_cap_lag1"],                   Comp2_Cap_p   = pvalue(m_cap)["ghg_cap_lag1"],
    Comp1_L3Tr_Est  = coef(m_c1tr)["climate_irt_lag3"],              Comp1_L3Tr_p  = pvalue(m_c1tr)["climate_irt_lag3"],
    Comp3_Dem_Est   = coef(m_c3)["climate_irt_lag1"],                Comp3_Dem_p   = pvalue(m_c3)["climate_irt_lag1"]
  )
})

sim_c1b_sets <- list(
  "Drop_All13_Listed" = c("VT", "ID", "ME", "IA", "CA", "TX", "NY", "HI", "DE", "OH", "WY", "ND", "WV"),
  "Drop_VT_ID"        = c("VT", "ID"),
  "Drop_CA_NY"        = c("CA", "NY"),
  "Drop_RGGI_NoCA"    = c("CT", "DE", "MA", "MD", "ME", "NH", "NJ", "NY", "RI", "VT"),
  "Drop_CA_Only"      = c("CA")
)
sim_c1b <- map_dfr(names(sim_c1b_sets), function(nm) {
  ds <- d_full_c1b %>% filter(!State %in% sim_c1b_sets[[nm]])
  m_pop  <- tryCatch(feols(comp2_log_GenToSales ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year, data = ds, weights = ~Pop_Thousands, vcov = ~State), error = function(e) NULL)
  m_xder <- tryCatch(feols(comp2_log_GenToSales ~ climate_irt_lag1 * EverDeregulated + log_RGDP_pc | State + CensusRegion^Year, data = ds, vcov = ~State), error = function(e) NULL)
  m_cap  <- tryCatch(feols(comp2_log_GenToSales ~ ghg_cap_lag1 + log_RGDP_pc | State + CensusRegion^Year, data = ds, vcov = ~State), error = function(e) NULL)
  m_c1tr <- tryCatch(feols(comp1_log_CO2_per_MWh ~ climate_irt_lag3 + log_RGDP_pc | State[Year] + Year, data = ds, vcov = ~State), error = function(e) NULL)
  m_c3   <- tryCatch(feols(comp3_log_Sales_pc ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year, data = ds, vcov = ~State), error = function(e) NULL)
  tibble(
    Dropped = nm,
    Comp2_PopWt_Est  = ext_coef(m_pop, "climate_irt_lag1")$Est,                  Comp2_PopWt_p  = ext_coef(m_pop, "climate_irt_lag1")$p,
    Comp2_xDereg_Est = ext_coef(m_xder, "climate_irt_lag1:EverDeregulated")$Est, Comp2_xDereg_p = ext_coef(m_xder, "climate_irt_lag1:EverDeregulated")$p,
    Comp2_Cap_Est    = ext_coef(m_cap, "ghg_cap_lag1")$Est,                      Comp2_Cap_p    = ext_coef(m_cap, "ghg_cap_lag1")$p,
    Comp1_L3Tr_Est   = ext_coef(m_c1tr, "climate_irt_lag3")$Est,                 Comp1_L3Tr_p   = ext_coef(m_c1tr, "climate_irt_lag3")$p,
    Comp3_Dem_Est    = ext_coef(m_c3, "climate_irt_lag1")$Est,                   Comp3_Dem_p    = ext_coef(m_c3, "climate_irt_lag1")$p
  )
})
write_csv(bind_rows(loso_c1b, sim_c1b), file.path(out_dir, "kill_c1_2d_c1b_loso.csv"))

cat(sprintf("C1b LOSO Summary (50 states, Full 98-20):\n"))
cat(sprintf("  Comp2 PopWt:    Est [%.4f, %.4f], p [%.4f, %.4f], pass<0.05=%d/50\n",
            min(loso_c1b$Comp2_PopWt_Est), max(loso_c1b$Comp2_PopWt_Est), min(loso_c1b$Comp2_PopWt_p), max(loso_c1b$Comp2_PopWt_p), sum(loso_c1b$Comp2_PopWt_p < 0.05)))
cat(sprintf("  Comp2 xDereg:   Est [%.4f, %.4f], p [%.4f, %.4f], pass<0.05=%d/50\n",
            min(loso_c1b$Comp2_xDereg_Est), max(loso_c1b$Comp2_xDereg_Est), min(loso_c1b$Comp2_xDereg_p), max(loso_c1b$Comp2_xDereg_p), sum(loso_c1b$Comp2_xDereg_p < 0.05)))
cat(sprintf("  Comp2 CapTrade: Est [%.4f, %.4f], p [%.4f, %.4f], pass<0.05=%d/50\n",
            min(loso_c1b$Comp2_Cap_Est), max(loso_c1b$Comp2_Cap_Est), min(loso_c1b$Comp2_Cap_p), max(loso_c1b$Comp2_Cap_p), sum(loso_c1b$Comp2_Cap_p < 0.05)))
cat(sprintf("  Comp1 L3 Trend: Est [%.4f, %.4f], p [%.4f, %.4f], pass<0.05=%d/50\n",
            min(loso_c1b$Comp1_L3Tr_Est), max(loso_c1b$Comp1_L3Tr_Est), min(loso_c1b$Comp1_L3Tr_p), max(loso_c1b$Comp1_L3Tr_p), sum(loso_c1b$Comp1_L3Tr_p < 0.05)))
cat(sprintf("  Comp3 Demand:   Est [%.4f, %.4f], p [%.4f, %.4f], pass<0.05=%d/50\n",
            min(loso_c1b$Comp3_Dem_Est), max(loso_c1b$Comp3_Dem_Est), min(loso_c1b$Comp3_Dem_p), max(loso_c1b$Comp3_Dem_p), sum(loso_c1b$Comp3_Dem_p < 0.05)))
print(as.data.frame(sim_c1b %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 2E. B = 500 State-Level Fisher Permutation Inference for C1b (Full 50-state 98-20)
cat("\n--- C1b B = 500 FISHER PERMUTATION INFERENCE (Full 50 states, 98-20) ---\n")
st_list50 <- sort(unique(d_full_c1b$State))
irt_wide50 <- d_full_c1b %>% select(State, Year, climate_irt_lag1, climate_irt_lag3, ghg_cap_lag1)

m_obs_pop  <- feols(comp2_log_GenToSales ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year, data = d_full_c1b, weights = ~Pop_Thousands, vcov = ~State)
m_obs_xder <- feols(comp2_log_GenToSales ~ climate_irt_lag1 * EverDeregulated + log_RGDP_pc | State + CensusRegion^Year, data = d_full_c1b, vcov = ~State)
m_obs_cap  <- feols(comp2_log_GenToSales ~ ghg_cap_lag1 + log_RGDP_pc | State + CensusRegion^Year, data = d_full_c1b, vcov = ~State)
m_obs_c1tr <- feols(comp1_log_CO2_per_MWh ~ climate_irt_lag3 + log_RGDP_pc | State[Year] + Year, data = d_full_c1b, vcov = ~State)
m_obs_c3   <- feols(comp3_log_Sales_pc ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year, data = d_full_c1b, vcov = ~State)

pb_pop <- numeric(B_perm); pt_pop <- numeric(B_perm)
pb_xdr <- numeric(B_perm); pt_xdr <- numeric(B_perm)
pb_cap <- numeric(B_perm); pt_cap <- numeric(B_perm)
pb_c1t <- numeric(B_perm); pt_c1t <- numeric(B_perm)
pb_c3  <- numeric(B_perm); pt_c3  <- numeric(B_perm)

set.seed(20261226)
for (b in seq_len(B_perm)) {
  smap <- setNames(sample(st_list50), st_list50)
  ip <- irt_wide50 %>% mutate(State = unname(smap[State])) %>%
    rename(irt1_p = climate_irt_lag1, irt3_p = climate_irt_lag3, cap1_p = ghg_cap_lag1)
  dp <- d_full_c1b %>% left_join(ip, by = c("State", "Year"))

  mp1 <- feols(comp2_log_GenToSales ~ irt1_p + log_RGDP_pc | State + CensusRegion^Year, data = dp, weights = ~Pop_Thousands, vcov = ~State)
  mp2 <- feols(comp2_log_GenToSales ~ irt1_p * EverDeregulated + log_RGDP_pc | State + CensusRegion^Year, data = dp, vcov = ~State)
  mp3 <- feols(comp2_log_GenToSales ~ cap1_p + log_RGDP_pc | State + CensusRegion^Year, data = dp, vcov = ~State)
  mp4 <- feols(comp1_log_CO2_per_MWh ~ irt3_p + log_RGDP_pc | State[Year] + Year, data = dp, vcov = ~State)
  mp5 <- feols(comp3_log_Sales_pc ~ irt1_p + log_RGDP_pc | State + CensusRegion^Year, data = dp, vcov = ~State)

  pb_pop[b] <- coef(mp1)["irt1_p"];                   pt_pop[b] <- coeftable(mp1)["irt1_p", 3]
  pb_xdr[b] <- coef(mp2)["irt1_p:EverDeregulated"];   pt_xdr[b] <- coeftable(mp2)["irt1_p:EverDeregulated", 3]
  pb_cap[b] <- coef(mp3)["cap1_p"];                   pt_cap[b] <- coeftable(mp3)["cap1_p", 3]
  pb_c1t[b] <- coef(mp4)["irt3_p"];                   pt_c1t[b] <- coeftable(mp4)["irt3_p", 3]
  pb_c3[b]  <- coef(mp5)["irt1_p"];                   pt_c3[b]  <- coeftable(mp5)["irt1_p", 3]
}

perm_c1b <- tibble(
  Test = c("Comp2_IRT1_PopWt_RegYr", "Comp2_IRT1xDereg_RegYr", "Comp2_CapTrade1_RegYr", "Comp1_IRT3_StateTrend", "Comp3_IRT1_Demand_RegYr"),
  Obs_Est = c(coef(m_obs_pop)[1], coef(m_obs_xder)["climate_irt_lag1:EverDeregulated"], coef(m_obs_cap)[1], coef(m_obs_c1tr)[1], coef(m_obs_c3)[1]),
  Obs_p_St = c(pvalue(m_obs_pop)[1], pvalue(m_obs_xder)["climate_irt_lag1:EverDeregulated"], pvalue(m_obs_cap)[1], pvalue(m_obs_c1tr)[1], pvalue(m_obs_c3)[1]),
  RI_p_coef = c(
    mean(abs(pb_pop) >= abs(coef(m_obs_pop)[1])),
    mean(abs(pb_xdr) >= abs(coef(m_obs_xder)["climate_irt_lag1:EverDeregulated"])),
    mean(abs(pb_cap) >= abs(coef(m_obs_cap)[1])),
    mean(abs(pb_c1t) >= abs(coef(m_obs_c1tr)[1])),
    mean(abs(pb_c3)  >= abs(coef(m_obs_c3)[1]))
  ),
  RI_p_tstat = c(
    mean(abs(pt_pop) >= abs(coeftable(m_obs_pop)[1, 3])),
    mean(abs(pt_xdr) >= abs(coeftable(m_obs_xder)["climate_irt_lag1:EverDeregulated", 3])),
    mean(abs(pt_cap) >= abs(coeftable(m_obs_cap)[1, 3])),
    mean(abs(pt_c1t) >= abs(coeftable(m_obs_c1tr)[1, 3])),
    mean(abs(pt_c3)  >= abs(coeftable(m_obs_c3)[1, 3]))
  )
)
write_csv(perm_c1b, file.path(out_dir, "kill_c1_2e_c1b_perm.csv"))
print(as.data.frame(perm_c1b %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# MODULE 3: KILL-TEST CLAIM C1c — TONNAGE-VS-PERCENTAGE PARADOX & B&W 1e-9 AUDIT
# ==============================================================================
cat("\n================================================================================\n")
cat("MODULE 3: KILL-TEST CLAIM C1c (TONNAGE-VS-PCT PARADOX + B&W log(x+1e-9) AUDIT)\n")
cat("================================================================================\n")

# 3A. Tonnage vs Percentage across all splits (Log OLS vs Level OLS vs PPML vs Base_ElecCO2 x Year!)
ton_rows <- list()
for (sp_nm in names(splits)) {
  dat <- splits[[sp_nm]] %>% filter(!is.na(climate_irt_lag1))
  specs_ton <- list(
    list(nm = "Log_OLS_SY",             fml = "log_Elec_CO2_pc ~ climate_irt_lag1 + log_RGDP_pc | State + Year",                                   fam = "ols", wt = FALSE),
    list(nm = "Log_OLS_RegYr",          fml = "log_Elec_CO2_pc ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year",                      fam = "ols", wt = FALSE),
    list(nm = "Log_OLS_PopWt_RegYr",    fml = "log_Elec_CO2_pc ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year",                      fam = "ols", wt = TRUE),
    list(nm = "Level_OLS_SY",           fml = "Elec_CO2_pc ~ climate_irt_lag1 + log_RGDP_pc | State + Year",                                       fam = "ols", wt = FALSE),
    list(nm = "Level_OLS_RegYr",        fml = "Elec_CO2_pc ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year",                          fam = "ols", wt = FALSE),
    list(nm = "Level_OLS_PopWt_RegYr",  fml = "Elec_CO2_pc ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year",                          fam = "ols", wt = TRUE),
    list(nm = "Level_OLS_BaseElecYr",   fml = "Elec_CO2_pc ~ climate_irt_lag1 + i(Year, Base_ElecCO2_98) + log_RGDP_pc | State + Year",            fam = "ols", wt = FALSE),
    list(nm = "PPML_Level_SY",          fml = "Elec_CO2_pc ~ climate_irt_lag1 + log_RGDP_pc | State + Year",                                       fam = "ppml", wt = FALSE),
    list(nm = "PPML_Level_RegYr",       fml = "Elec_CO2_pc ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year",                          fam = "ppml", wt = FALSE),
    list(nm = "PPML_Level_PopWt_RegYr", fml = "Elec_CO2_pc ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year",                          fam = "ppml", wt = TRUE),
    list(nm = "Total_Log_OLS_RegYr",    fml = "log_Total_CO2_pc ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year",                     fam = "ols", wt = FALSE),
    list(nm = "Total_Level_OLS_RegYr",  fml = "EmissionsPerCapita_tCO2 ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year",              fam = "ols", wt = FALSE),
    list(nm = "Total_PPML_RegYr",       fml = "EmissionsPerCapita_tCO2 ~ climate_irt_lag1 + log_RGDP_pc | State + CensusRegion^Year",              fam = "ppml", wt = FALSE)
  )
  for (s in specs_ton) {
    m <- tryCatch({
      if (s$fam == "ols") {
        if (s$wt) feols(as.formula(s$fml), data = dat, weights = ~Pop_Thousands, vcov = ~State)
        else feols(as.formula(s$fml), data = dat, vcov = ~State)
      } else {
        if (s$wt) feglm(as.formula(s$fml), data = dat, family = poisson(), weights = ~Pop_Thousands, vcov = ~State)
        else feglm(as.formula(s$fml), data = dat, family = poisson(), vcov = ~State)
      }
    }, error = function(e) NULL)
    r <- ext_coef(m, "climate_irt_lag1")
    ton_rows[[length(ton_rows) + 1]] <- tibble(Split = sp_nm, Spec = s$nm, N = r$N, States = r$G, Est = r$Est, SE = r$SE, p = r$p)
  }
}
c1c_ton <- bind_rows(ton_rows)
write_csv(c1c_ton, file.path(out_dir, "kill_c1_3a_c1c_tonnage.csv"))
print(as.data.frame(c1c_ton %>%
  filter(Split %in% c("1_Discovery_40st_98_16", "2_HoldoutA_10st_98_16", "3_HoldoutA_10st_98_20", "5_HoldoutB_50st_17_20", "8_Full_50st_98_20")) %>%
  mutate(cell = sprintf("%.3f (p=%.3f)", Est, p)) %>%
  select(Spec, Split, cell) %>%
  pivot_wider(names_from = Split, values_from = cell)), row.names = FALSE)

# Raw Tonnage vs Percentage cuts: Discovery vs Holdout A vs Full 50 states (1998-2016 and 1998-2020)
cat("\n--- RAW TONNAGE VS PERCENTAGE CUTS BY HIGH-IRT (>=1.5 in end year) ---\n")
raw_ton_fn <- function(dat, yr0, yr1, lbl) {
  dat %>%
    filter(Year %in% c(yr0, yr1)) %>%
    group_by(State) %>%
    summarise(
      High_IRT = climate_irt[Year == yr1] >= 1.5,
      Elec0 = Elec_CO2_pc[Year == yr0], Elec1 = Elec_CO2_pc[Year == yr1],
      Pop0  = Pop_Thousands[Year == yr0], Pop1 = Pop_Thousands[Year == yr1],
      MMT0  = Elec_CO2_MMT[Year == yr0], MMT1 = Elec_CO2_MMT[Year == yr1],
      d_tons = Elec1 - Elec0,
      d_pct  = 100 * (Elec1 / Elec0 - 1),
      .groups = "drop"
    ) %>%
    group_by(High_IRT) %>%
    summarise(
      Window = lbl, n_states = n(),
      Base_tpc_mean = round(mean(Elec0), 2),
      End_tpc_mean  = round(mean(Elec1), 2),
      d_tons_mean   = round(mean(d_tons), 2),
      d_tons_median = round(median(d_tons), 2),
      d_pct_mean    = round(mean(d_pct), 1),
      d_pct_median  = round(median(d_pct), 1),
      agg_d_tpc     = round(sum(MMT1)/sum(Pop1)*1000 - sum(MMT0)/sum(Pop0)*1000, 2),
      agg_d_pct     = round(100 * ((sum(MMT1)/sum(Pop1)) / (sum(MMT0)/sum(Pop0)) - 1), 1),
      .groups = "drop"
    )
}
raw_ton_tbl <- bind_rows(
  raw_ton_fn(splits[["1_Discovery_40st_98_16"]], 1998, 2016, "Discovery_98_16"),
  raw_ton_fn(splits[["2_HoldoutA_10st_98_16"]],  1998, 2016, "HoldoutA_98_16"),
  raw_ton_fn(splits[["3_HoldoutA_10st_98_20"]],  1998, 2020, "HoldoutA_98_20"),
  raw_ton_fn(splits[["7_Full_50st_98_16"]],      1998, 2016, "Full50_98_16"),
  raw_ton_fn(splits[["8_Full_50st_98_20"]],      1998, 2020, "Full50_98_20")
)
write_csv(raw_ton_tbl, file.path(out_dir, "kill_c1_3a_raw_tonnage_vs_pct.csv"))
print(as.data.frame(raw_ton_tbl), row.names = FALSE)

# 3B. Bergquist & Warshaw (2023) log(x + 1e-9) Audit across Discovery, Holdout A, Full 50-state (2000-2016 AND 2000-2020!)
cat("\n--- B&W (2023) log(x + 1e-9) AUDIT: DISCOVERY vs HOLDOUT A vs FULL 50 STATES (2000-16 & 2000-20) ---\n")
bw_env <- new.env()
load(file.path(data_root, "repo_data/replication/cleaned_data_for_analysis.Rda"), envir = bw_env)

bw_full <- bw_env$analysis2 %>%
  filter(abb %in% state.abb, year >= 2000L, year <= 2020L) %>%
  select(-any_of("State")) %>%
  rename(State = abb, Year = year) %>%
  left_join(panel %>% select(State, Year, holdout_state, CensusRegion,
                             Gen_Wind_MWh_pc, Gen_Solar_MWh_pc, Gen_Coal_MWh_pc, Gen_Gas_MWh_pc,
                             CoalProd_pc_MMBtu, GasProd_pc_MMBtu, Elec_CO2_pc, EmissionsPerCapita_tCO2),
            by = c("State", "Year")) %>%
  mutate(
    region_year          = paste(CensusRegion, Year, sep = "_"),
    windgen_clean_share  = pmax(replace_na(windgen_current, 0), 0),
    solargen_clean_share = pmax(replace_na(solargen_current, 0), 0),
    coalgen_clean_share  = pmax(replace_na(coalgen_current, 0), 0),
    coalprod_clean_share = pmax(coalprod_current, 0),
    gasprod_clean_share  = pmax(gasprod_current, 0),
    coalcons_clean_share = pmax(coalcons.enduse_current, 0),
    solarcons_clean_share= pmax(solarcons.enduse_current, 0),
    windcons_clean_share = pmax(windcons.enduse_current, 0)
  )

bw_splits <- list(
  "Disc_40st_00_16"     = bw_full %>% filter(!holdout_state, Year <= 2016L),
  "HoldoutA_10st_00_16" = bw_full %>% filter(holdout_state,  Year <= 2016L),
  "HoldoutA_10st_00_20" = bw_full %>% filter(holdout_state),
  "HoldoutB_50st_17_20" = bw_full %>% filter(Year >= 2017L),
  "Full_50st_00_16"     = bw_full %>% filter(Year <= 2016L),
  "Full_50st_00_20"     = bw_full
)

bw_vars <- tribble(
  ~Outcome,              ~bw_var,                   ~clean_var,             ~bw_1e9,
  "Coal elec. gen.",     "coalgen_current",         "coalgen_clean_share",  TRUE,
  "Wind elec. gen.",     "windgen_current",         "windgen_clean_share",  TRUE,
  "Solar elec. gen.",    "solargen_current",        "solargen_clean_share", FALSE,
  "Coal energy prod.",   "coalprod_current",        "coalprod_clean_share", TRUE,
  "Gas energy prod.",    "gasprod_current",         "gasprod_clean_share",  TRUE,
  "End-use coal cons.",  "coalcons.enduse_current", "coalcons_clean_share", TRUE,
  "End-use solar cons.", "solarcons.enduse_current","solarcons_clean_share",TRUE,
  "End-use wind cons.",  "windcons.enduse_current", "windcons_clean_share", TRUE
)

bw_rows <- list()
for (sp_nm in names(bw_splits)) {
  ds <- bw_splits[[sp_nm]] %>% mutate(clim_z = as.numeric(scale(climate_lag1)))
  for (i in seq_len(nrow(bw_vars))) {
    oc <- bw_vars$Outcome[i]; bv <- bw_vars$bw_var[i]; cv <- bw_vars$clean_var[i]; u1e9 <- bw_vars$bw_1e9[i]
    x_bw <- ds[[bv]]; x_cl <- ds[[cv]]

    # Check B&W exact dynamic rule `if (min(x, na.rm=T) == 0) log(x + 1e-9) else log(x)`
    y_bw_ex <- if (u1e9) log(x_bw + 1e-9) else suppressWarnings(log(x_bw))
    y_1e9_b <- log(x_cl + 1e-9)
    y_pos   <- ifelse(x_cl > 0, log(x_cl), NA_real_)
    y_ext   <- as.numeric(x_cl > 0)

    methods_bw <- list(
      list(m = "1_BW_Exact_1e9_or_log", y = y_bw_ex, fam = "ols"),
      list(m = "2_Balanced_log_1e9",    y = y_1e9_b, fam = "ols"),
      list(m = "3_Raw_Linear_Share",    y = x_cl,    fam = "ols"),
      list(m = "4_PPML_Share",          y = x_cl,    fam = "ppml"),
      list(m = "5_Extensive_LPM",       y = y_ext,   fam = "ols"),
      list(m = "6_Intensive_log_pos",   y = y_pos,   fam = "ols"),
      list(m = "7_asinh_Share",         y = asinh(x_cl), fam = "ols")
    )
    for (mt in methods_bw) {
      tmp <- ds %>% mutate(.y = mt$y) %>% filter(!is.na(.y), is.finite(.y), !is.na(clim_z))
      if (nrow(tmp) < 25 || sd(tmp$.y) == 0) next
      mod <- tryCatch({
        if (mt$fam == "ols") feols(.y ~ clim_z | State + region_year, data = tmp, vcov = ~State)
        else feglm(.y ~ clim_z | State + region_year, data = tmp, family = poisson(), vcov = ~State)
      }, error = function(e) NULL)
      if (is.null(mod)) next
      ct <- coeftable(mod)
      bw_rows[[length(bw_rows) + 1]] <- tibble(
        Split = sp_nm, Outcome = oc, Method = mt$m,
        N = nobs(mod), n_zeros_bw = sum(x_bw == 0, na.rm = TRUE), n_na_bw = sum(is.na(x_bw)),
        Est = ct[1, 1], SE = ct[1, 2], p = ct[1, 4]
      )
    }
  }
}
bw_kill_tbl <- bind_rows(bw_rows)
write_csv(bw_kill_tbl, file.path(out_dir, "kill_c1_3b_c1c_bw_audit.csv"))

cat("\nB&W Audit Key Comparison (Full 50 states 2000-2016 vs 2000-2020 vs Holdout A 00-16):\n")
print(as.data.frame(bw_kill_tbl %>%
  filter(Split %in% c("Disc_40st_00_16", "HoldoutA_10st_00_16", "Full_50st_00_16", "Full_50st_00_20"),
         Outcome %in% c("Coal elec. gen.", "Wind elec. gen.", "Solar elec. gen.", "End-use solar cons.", "End-use wind cons."),
         Method %in% c("1_BW_Exact_1e9_or_log", "2_Balanced_log_1e9", "3_Raw_Linear_Share", "4_PPML_Share", "5_Extensive_LPM", "6_Intensive_log_pos")) %>%
  mutate(cell = sprintf("%.3f (p=%.3f)", Est, p)) %>%
  select(Outcome, Method, Split, cell) %>%
  pivot_wider(names_from = Split, values_from = cell)), row.names = FALSE)

# Check Rhode Island zero-row sensitivity on Full 50-state B&W sample (2000-2016 and 2000-2020)
for (yr_end in c(2016L, 2020L)) {
  ds_f <- bw_full %>% filter(Year <= yr_end) %>% mutate(clim_z = as.numeric(scale(climate_lag1)))
  m_all <- feols(log(coalgen_current + 1e-9) ~ clim_z | State + region_year, data = ds_f, vcov = ~State)
  m_no0 <- feols(log(coalgen_current) ~ clim_z | State + region_year, data = ds_f %>% filter(coalgen_current > 0), vcov = ~State)
  m_noRI <- feols(log(coalgen_current + 1e-9) ~ clim_z | State + region_year, data = ds_f %>% filter(State != "RI"), vcov = ~State)
  cat(sprintf("Coal elec gen B&W Full 50st (2000-%d): All=%.3f (p=%.4f, N=%d) | Drop RI=%.3f (p=%.4f, N=%d) | Drop x==0=%.3f (p=%.4f, N=%d)\n",
              yr_end, coef(m_all)[1], pvalue(m_all)[1], nobs(m_all),
              coef(m_noRI)[1], pvalue(m_noRI)[1], nobs(m_noRI),
              coef(m_no0)[1], pvalue(m_no0)[1], nobs(m_no0)))
}

# ==============================================================================
# MODULE 4A: MEASUREMENT ERROR — B&W 200 POSTERIOR DRAWS (RUBIN'S RULES)
# ==============================================================================
cat("\n================================================================================\n")
cat("MODULE 4A: MEASUREMENT ERROR AUDIT (B&W 200 POSTERIOR DRAWS — RUBIN'S RULES)\n")
cat("================================================================================\n")

post <- readRDS(file.path(data_root, "repo_data/replication/policy_index_outputs/state_climate_policy_liberalism_posterior_sample.RDS")) %>%
  filter(abb %in% state.abb, year >= 1999L, year <= 2020L) %>%
  rename(State = abb, Year = year, draw = .draw, irt_draw = value) %>%
  arrange(draw, State, Year) %>%
  group_by(draw, State) %>%
  mutate(
    irt_draw_lag1 = lag(irt_draw, 1),
    irt_draw_lag3 = lag(irt_draw, 3)
  ) %>%
  ungroup()

draws_vec <- sort(unique(post$draw))
cat(sprintf("Loaded %d posterior draws covering %d states x %d years.\n",
            length(draws_vec), n_distinct(post$State), n_distinct(post$Year)))

# Prepare slim base panel for fast join inside loop
base_slim <- panel %>%
  select(State, Year, in_discovery, CensusRegion, EverDeregulated, Pop_Thousands, log_RGDP_pc,
         log_Elec_CO2_pc, comp1_log_CO2_per_MWh, comp2_log_GenToSales, comp3_log_Sales_pc, Elec_CO2_pc) %>%
  filter(!is.na(comp2_log_GenToSales))

# Pre-split post by draw for speed
post_split <- split(post %>% select(State, Year, irt_draw_lag1, irt_draw_lag3), post$draw)

post_specs <- tribble(
  ~Spec,                     ~DV,                     ~RHS,                                 ~FE,                       ~Term,                            ~Wt,   ~Sample,
  "P1_LogElec_Unw_Full",     "log_Elec_CO2_pc",       "irt_draw_lag1 + log_RGDP_pc",        "State + CensusRegion^Year", "irt_draw_lag1",                 FALSE, "Full",
  "P2_Comp1_Unw_Full",       "comp1_log_CO2_per_MWh", "irt_draw_lag1 + log_RGDP_pc",        "State + CensusRegion^Year", "irt_draw_lag1",                 FALSE, "Full",
  "P3_Comp2_Unw_Full",       "comp2_log_GenToSales",  "irt_draw_lag1 + log_RGDP_pc",        "State + CensusRegion^Year", "irt_draw_lag1",                 FALSE, "Full",
  "P4_Comp3_Unw_Full",       "comp3_log_Sales_pc",    "irt_draw_lag1 + log_RGDP_pc",        "State + CensusRegion^Year", "irt_draw_lag1",                 FALSE, "Full",
  "P5_Comp2_PopWt_Full",     "comp2_log_GenToSales",  "irt_draw_lag1 + log_RGDP_pc",        "State + CensusRegion^Year", "irt_draw_lag1",                 TRUE,  "Full",
  "P6_Comp2_xDereg_Full",    "comp2_log_GenToSales",  "irt_draw_lag1 * EverDeregulated + log_RGDP_pc", "State + CensusRegion^Year", "irt_draw_lag1:EverDeregulated", FALSE, "Full",
  "P7_Comp1_L3Trend_Full",   "comp1_log_CO2_per_MWh", "irt_draw_lag3 + log_RGDP_pc",        "State[Year] + Year",        "irt_draw_lag3",                 FALSE, "Full",
  "P8_LevelElec_Full",       "Elec_CO2_pc",           "irt_draw_lag1 + log_RGDP_pc",        "State + CensusRegion^Year", "irt_draw_lag1",                 FALSE, "Full",
  "P9_Comp2_PopWt_Disc",     "comp2_log_GenToSales",  "irt_draw_lag1 + log_RGDP_pc",        "State + CensusRegion^Year", "irt_draw_lag1",                 TRUE,  "Disc",
  "P10_Comp2_xDereg_Disc",   "comp2_log_GenToSales",  "irt_draw_lag1 * EverDeregulated + log_RGDP_pc", "State + CensusRegion^Year", "irt_draw_lag1:EverDeregulated", FALSE, "Disc"
)

# Run across all 200 draws
M_draws <- length(draws_vec)
est_mat <- matrix(NA_real_, nrow = M_draws, ncol = nrow(post_specs))
se_mat  <- matrix(NA_real_, nrow = M_draws, ncol = nrow(post_specs))

for (d_idx in seq_len(M_draws)) {
  dj <- base_slim %>% left_join(post_split[[d_idx]], by = c("State", "Year"))
  dj_disc <- dj %>% filter(in_discovery)
  for (j in seq_len(nrow(post_specs))) {
    dd <- if (post_specs$Sample[j] == "Full") dj else dj_disc
    fml <- as.formula(paste0(post_specs$DV[j], " ~ ", post_specs$RHS[j], " | ", post_specs$FE[j]))
    m <- if (post_specs$Wt[j]) feols(fml, data = dd, weights = ~Pop_Thousands, vcov = ~State) else feols(fml, data = dd, vcov = ~State)
    ct <- coeftable(m)
    est_mat[d_idx, j] <- ct[post_specs$Term[j], 1]
    se_mat[d_idx, j]  <- ct[post_specs$Term[j], 2]
  }
}

# Compare against point-estimate climate_irt
post_summary <- map_dfr(seq_len(nrow(post_specs)), function(j) {
  dd_pt <- if (post_specs$Sample[j] == "Full") panel %>% filter(!is.na(comp2_log_GenToSales)) else splits[["1_Discovery_40st_98_16"]] %>% filter(!is.na(comp2_log_GenToSales))
  rhs_pt <- gsub("irt_draw_lag1", "climate_irt_lag1", gsub("irt_draw_lag3", "climate_irt_lag3", post_specs$RHS[j]))
  trm_pt <- gsub("irt_draw_lag1", "climate_irt_lag1", gsub("irt_draw_lag3", "climate_irt_lag3", post_specs$Term[j]))
  fml_pt <- as.formula(paste0(post_specs$DV[j], " ~ ", rhs_pt, " | ", post_specs$FE[j]))
  m_pt <- if (post_specs$Wt[j]) feols(fml_pt, data = dd_pt, weights = ~Pop_Thousands, vcov = ~State) else feols(fml_pt, data = dd_pt, vcov = ~State)
  ct_pt <- coeftable(m_pt)
  pt_est <- ct_pt[trm_pt, 1]; pt_se <- ct_pt[trm_pt, 2]; pt_p <- ct_pt[trm_pt, 4]

  # Rubin's Rules
  Q_bar <- mean(est_mat[, j])
  U_bar <- mean(se_mat[, j]^2)
  B_var <- var(est_mat[, j])
  T_var <- U_bar + (1 + 1 / M_draws) * B_var
  T_se  <- sqrt(T_var)
  fmi   <- ((1 + 1 / M_draws) * B_var) / T_var
  df_old <- (M_draws - 1) / (fmi^2 + 1e-12)
  df_com <- ifelse(post_specs$Sample[j] == "Full", 49, 39)
  df_obs <- ((df_com + 1) / (df_com + 3)) * df_com * (1 - fmi)
  df_rub <- 1 / (1 / df_old + 1 / df_obs)
  rub_p  <- 2 * pt(-abs(Q_bar / T_se), df = df_rub)

  tibble(
    Spec = post_specs$Spec[j],
    Point_Est = pt_est, Point_SE = pt_se, Point_p = pt_p,
    Rubin_Est = Q_bar, Rubin_SE = T_se, Rubin_p = rub_p,
    Within_SE = sqrt(U_bar), Between_SD = sqrt(B_var),
    FMI_MeasErr = fmi, Atten_Ratio = Q_bar / pt_est,
    Pct_Draws_p05 = 100 * mean(2 * pt(-abs(est_mat[, j] / se_mat[, j]), df = df_com) < 0.05)
  )
})
write_csv(post_summary, file.path(out_dir, "kill_c1_4a_bw_posterior.csv"))
print(as.data.frame(post_summary %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# MODULE 4B: OMITTED VARIABLE SENSITIVITY (sensemakr)
# ==============================================================================
cat("\n================================================================================\n")
cat("MODULE 4B: OMITTED VARIABLE SENSITIVITY (sensemakr — OLS & CLUSTERED RV)\n")
cat("================================================================================\n")

run_sensemakr_audit <- function(dat, dv, trt, ctrls, fe_terms, bench_vars, label, wt = FALSE) {
  d_use <- dat %>%
    mutate(
      BaseIdeo_x_Yr = Base_Ideology * (Year - 2000),
      RegYr_fac     = interaction(CensusRegion, Year, drop = TRUE),
      DeregYr_fac   = interaction(EverDeregulated, Year, drop = TRUE)
    ) %>%
    select(all_of(unique(c(dv, trt, ctrls, bench_vars, "State", "Year", "RegYr_fac", "DeregYr_fac", "Pop_Thousands")))) %>%
    drop_na()

  # Build lm formula with explicit FEs for exact sensemakr benchmarking
  fe_rhs <- paste(fe_terms, collapse = " + ")
  all_x <- unique(c(trt, ctrls, bench_vars))
  fml_lm <- as.formula(paste0(dv, " ~ ", paste(all_x, collapse = " + "), " + ", fe_rhs))
  m_lm <- if (wt) lm(fml_lm, data = d_use, weights = Pop_Thousands) else lm(fml_lm, data = d_use)

  # Also get state-clustered t-stat and dof via feols
  fe_fixest <- paste(gsub("factor\\(([^)]+)\\)", "\\1", gsub("factor\\(State\\):Year", "State[Year]", fe_terms)), collapse = " + ")
  if (any(grepl("State\\):Year", fe_terms))) {
    fe_fixest <- "State[Year] + Year"
  }
  fml_fe <- as.formula(paste0(dv, " ~ ", paste(all_x, collapse = " + "), " | ", fe_fixest))
  m_fe <- if (wt) feols(fml_fe, data = d_use, weights = ~Pop_Thousands, vcov = ~State) else feols(fml_fe, data = d_use, vcov = ~State)
  ct_fe <- coeftable(m_fe)
  t_clust <- ct_fe[trt, 3]
  df_clust <- degrees_freedom(m_fe, "t")
  p_clust  <- ct_fe[trt, 4]

  # Run sensemakr on lm with benchmarks (kd = 1 so r2dz.x stays < 1)
  sm <- sensemakr(model = m_lm, treatment = trt, benchmark_covariates = bench_vars, kd = 1, alpha = 0.05)
  st_stats <- sm$sensitivity_stats
  b_tbl <- sm$bounds %>% filter(grepl("^1x ", bound_label))

  # Compute exact clustered RV_q=1 (alpha=1) and RV_qa (alpha=0.05) using sensemakr::robustness_value!
  rv_q1_clust <- robustness_value(t_statistic = t_clust, dof = df_clust, q = 1, alpha = 1)
  rv_qa_clust <- robustness_value(t_statistic = t_clust, dof = df_clust, q = 1, alpha = 0.05)

  tibble(
    Label = label, N = nrow(d_use), Treatment = trt,
    Est = ct_fe[trt, 1], SE_Clust = ct_fe[trt, 2], t_Clust = t_clust, p_Clust = p_clust,
    R2yd_x_OLS = st_stats$r2yd.x,
    RV_q1_OLS  = st_stats$rv_q,
    RV_qa_OLS  = st_stats$rv_qa,
    RV_q1_Clust = as.numeric(rv_q1_clust),
    RV_qa_Clust = as.numeric(rv_qa_clust),
    Bench1_Name = b_tbl$bound_label[1], Bench1_R2dz = b_tbl$r2dz.x[1], Bench1_R2yz = b_tbl$r2yz.dx[1], Bench1_AdjEst = b_tbl$adjusted_estimate[1],
    Bench2_Name = ifelse(nrow(b_tbl) >= 2, b_tbl$bound_label[2], NA_character_),
    Bench2_R2dz = ifelse(nrow(b_tbl) >= 2, b_tbl$r2dz.x[2], NA_real_),
    Bench2_R2yz = ifelse(nrow(b_tbl) >= 2, b_tbl$r2yz.dx[2], NA_real_),
    Bench3_Name = ifelse(nrow(b_tbl) >= 3, b_tbl$bound_label[3], NA_character_),
    Bench3_R2dz = ifelse(nrow(b_tbl) >= 3, b_tbl$r2dz.x[3], NA_real_),
    Bench3_R2yz = ifelse(nrow(b_tbl) >= 3, b_tbl$r2yz.dx[3], NA_real_)
  )
}

# Pre-build interaction columns needed as named single predictors for sensemakr
p_sm <- panel %>%
  mutate(
    RPS_x_Dereg   = RPS_binding * EverDeregulated,
    RPS_x_WindCF  = RPS_binding * WindCF_z_all,
    RPS_x_SolarCF = RPS_binding * SolarCF_z_all,
    RPS_x_Urban   = RPS_binding * Urban_z_all,
    RPS_x_BaseIdeo= RPS_binding * BaseIdeo_z_all,
    IRT1_x_Dereg  = climate_irt_lag1 * EverDeregulated,
    BaseIdeo_x_Yr = Base_Ideology * (Year - 2000)
  )

sm_results <- bind_rows(
  # 1. C1a Full Sample (RegYr)
  run_sensemakr_audit(
    dat = p_sm, dv = "Gen_WindSolar_Share", trt = "RPS_x_Dereg",
    ctrls = c("RPS_binding", "RPS_x_WindCF", "RPS_x_SolarCF", "RPS_x_Urban", "RPS_x_BaseIdeo"),
    fe_terms = c("factor(State)", "factor(RegYr_fac)"),
    bench_vars = c("log_RGDP_pc", "BaseIdeo_x_Yr", "log_FossilProd"),
    label = "C1a_Full50_RegYr"
  ),
  # 2. C1a Discovery (RegYr)
  run_sensemakr_audit(
    dat = p_sm %>% filter(in_discovery), dv = "Gen_WindSolar_Share", trt = "RPS_x_Dereg",
    ctrls = c("RPS_binding", "RPS_x_WindCF", "RPS_x_SolarCF", "RPS_x_Urban", "RPS_x_BaseIdeo"),
    fe_terms = c("factor(State)", "factor(RegYr_fac)"),
    bench_vars = c("log_RGDP_pc", "BaseIdeo_x_Yr", "log_FossilProd"),
    label = "C1a_Disc40_RegYr"
  ),
  # 3. C1a Full Sample (RegYr + DeregYr)
  run_sensemakr_audit(
    dat = p_sm, dv = "Gen_WindSolar_Share", trt = "RPS_x_Dereg",
    ctrls = c("RPS_binding", "RPS_x_WindCF", "RPS_x_SolarCF", "RPS_x_Urban", "RPS_x_BaseIdeo"),
    fe_terms = c("factor(State)", "factor(RegYr_fac)", "factor(DeregYr_fac)"),
    bench_vars = c("log_RGDP_pc", "BaseIdeo_x_Yr", "log_FossilProd"),
    label = "C1a_Full50_RegYr_DeregYr"
  ),
  # 4. C1b Comp2 PopWt Full Sample (RegYr)
  run_sensemakr_audit(
    dat = p_sm, dv = "comp2_log_GenToSales", trt = "climate_irt_lag1",
    ctrls = character(0),
    fe_terms = c("factor(State)", "factor(RegYr_fac)"),
    bench_vars = c("log_RGDP_pc", "BaseIdeo_x_Yr", "log_FossilProd"),
    label = "C1b_Comp2_PopWt_Full50", wt = TRUE
  ),
  # 5. C1b Comp2 xDereg Full Sample (RegYr)
  run_sensemakr_audit(
    dat = p_sm, dv = "comp2_log_GenToSales", trt = "IRT1_x_Dereg",
    ctrls = c("climate_irt_lag1"),
    fe_terms = c("factor(State)", "factor(RegYr_fac)"),
    bench_vars = c("log_RGDP_pc", "BaseIdeo_x_Yr", "log_FossilProd"),
    label = "C1b_Comp2_xDereg_Full50"
  ),
  # 6. C1b Comp2 Cap-and-Trade Full Sample (RegYr)
  run_sensemakr_audit(
    dat = p_sm, dv = "comp2_log_GenToSales", trt = "ghg_cap_lag1",
    ctrls = character(0),
    fe_terms = c("factor(State)", "factor(RegYr_fac)"),
    bench_vars = c("log_RGDP_pc", "BaseIdeo_x_Yr", "log_FossilProd"),
    label = "C1b_Comp2_CapTrade_Full50"
  ),
  # 7. C1b Comp3 Retail Demand Full Sample (RegYr)
  run_sensemakr_audit(
    dat = p_sm, dv = "comp3_log_Sales_pc", trt = "climate_irt_lag1",
    ctrls = character(0),
    fe_terms = c("factor(State)", "factor(RegYr_fac)"),
    bench_vars = c("log_RGDP_pc", "BaseIdeo_x_Yr", "log_FossilProd"),
    label = "C1b_Comp3_Demand_Full50"
  ),
  # 8. C1b Comp1 Lag3 State Trends Full Sample
  run_sensemakr_audit(
    dat = p_sm, dv = "comp1_log_CO2_per_MWh", trt = "climate_irt_lag3",
    ctrls = character(0),
    fe_terms = c("factor(State)", "factor(Year)", "factor(State):Year"),
    bench_vars = c("log_RGDP_pc", "log_FossilProd"),
    label = "C1b_Comp1_L3_StateTrend_Full50"
  )
)
write_csv(sm_results, file.path(out_dir, "kill_c1_4b_sensemakr.csv"))
print(as.data.frame(sm_results %>% select(Label, N, Est, p_Clust, R2yd_x_OLS, RV_q1_OLS, RV_qa_OLS, RV_q1_Clust, RV_qa_Clust, Bench1_R2dz, Bench1_R2yz, Bench2_R2dz, Bench2_R2yz) %>%
  mutate(across(where(is.numeric) & !N, ~round(.x, 4)))), row.names = FALSE)

cat("\n================================================================================\n")
cat("KILL-TEST BRANCH C1 COMPLETE. All CSVs written to awh/outputs/kill_c1_*.csv\n")
cat("================================================================================\n")
