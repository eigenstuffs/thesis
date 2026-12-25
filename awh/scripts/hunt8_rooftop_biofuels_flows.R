#!/usr/bin/env Rscript
# ==============================================================================
# AWH Wave-2 Hunter 8: Rooftop vs Utility Solar, Direct EIA Interstate Flows &
# Sectoral Consumption, Red-State Biofuels & Nuclear, and Transport Energy
#
# CRITICAL HOLDOUT GUARD:
#   Strictly in_discovery == TRUE (40 discovery states, 1998-2016, N = 760).
#   Zero access to holdout_state == TRUE or Year >= 2017.
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 140)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir   <- file.path(repo_root, "awh/outputs")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 0. LOAD & LOCK DISCOVERY SAMPLE
# ------------------------------------------------------------------------------
df_raw <- readRDS(file.path(repo_root, "awh/data_cache/master_panel_v2.rds"))
df <- df_raw %>%
  filter(in_discovery == TRUE) %>%
  arrange(State, Year)

rm(df_raw) # Ensure holdout data is not even in memory

stopifnot(
  nrow(df) == 760L,
  n_distinct(df$State) == 40L,
  min(df$Year) == 1998L,
  max(df$Year) == 2016L,
  all(!df$holdout_state),
  all(!df$holdout_wave)
)
cat("HOLDOUT GUARD PASSED: N =", nrow(df), "| States =", n_distinct(df$State),
    "| Years =", min(df$Year), "-", max(df$Year), "\n\n")

# Construct clean derived variables, logs, asinh, and strictly within-discovery lags/leads
df <- df %>%
  mutate(
    # Solar derived
    Solar_Com_pc_MMBtu   = Solar_Com_BBtu / Pop_Thousands,
    Solar_Ind_pc_MMBtu   = Solar_Ind_BBtu / Pop_Thousands,
    asinh_Solar_Res_pc   = asinh(Solar_Res_pc_MMBtu),
    asinh_Solar_Dist_pc  = asinh(Solar_Dist_pc_MMBtu),
    asinh_Solar_Com_pc   = asinh(Solar_Com_pc_MMBtu),
    asinh_Solar_Util_pc  = asinh(Solar_Util_pc_MMBtu),
    # Scale-check asinh (x100) to test sensitivity near zero
    asinh100_Solar_Res   = asinh(100 * Solar_Res_pc_MMBtu),
    asinh100_Solar_Util  = asinh(100 * Solar_Util_pc_MMBtu),
    # Interstate flows per capita
    NetElecFlow_pc_MMBtu = NetElecFlow_ELISB_BBtu / Pop_Thousands,
    # Sectoral logs
    log_Elec_Res_pc      = log(Elec_Res_pc_MMBtu),
    log_Elec_Ind_pc      = log(Elec_Ind_pc_MMBtu),
    log_Gas_Res_pc       = log(Gas_Res_pc_MMBtu),
    log_Gas_Ind_pc       = log(Gas_Ind_pc_MMBtu),
    log_Res_pc           = log(Res_pc_MMBtu),
    log_Com_pc           = log(Com_pc_MMBtu),
    log_Ind_pc           = log(Ind_pc_MMBtu),
    # Biofuels & Nuclear
    asinh_Ethanol_pc     = asinh(Prod_Ethanol_pc),
    Prod_Biofuels_pc     = Prod_Biofuels_BBtu / Pop_Thousands,
    asinh_Biofuels_pc    = asinh(Prod_Biofuels_pc),
    Gen_Nuclear_MWh_pc   = Gen_Nuclear_MWh / (Pop_Thousands * 1e3),
    log_Gen_Nuclear_MWh  = ifelse(Gen_Nuclear_MWh > 0, log(Gen_Nuclear_MWh), NA_real_),
    # Transport
    log_MotorGas_pc      = log(MotorGas_pc_MMBtu),
    log_Diesel_pc        = log(Diesel_pc_MMBtu),
    log_Trans_pc         = log(Trans_pc_MMBtu),
    # Prices & covariates
    log_Price_Elec_Res   = log(Price_Elec_Res),
    log_Price_Elec_Ind   = log(Price_Elec_Ind),
    log_Price_Elec_All   = log(Price_Elec_All),
    log_Price_Gas_Res    = log(Price_Gas_Res),
    log_Price_Gas_Ind    = ifelse(Price_Gas_Ind > 0, log(Price_Gas_Ind), NA_real_),
    log_Price_Gas_Elec   = ifelse(Price_Gas_Elec > 0, log(Price_Gas_Elec), NA_real_),
    log_Price_MotorGas   = log(Price_MotorGas),
    log_RealGDP_pc       = log(RealGDPPerCapita_2012USD),
    log_Pop              = log(Pop_Thousands),
    # Period indicators
    Post2007             = as.integer(Year >= 2007L),
    Post2009             = as.integer(Year >= 2009L),
    Post2010             = as.integer(Year >= 2010L),
    Yr_c                 = Year - 2007L
  ) %>%
  group_by(State) %>%
  mutate(
    # Pre-PV baseline (1998-2000) residential solar (captures FL/CA solar thermal pool heaters!)
    Base_Solar_Res_pc    = mean(Solar_Res_pc_MMBtu[Year <= 2000], na.rm = TRUE),
    Base_Farm_Share      = mean(Emp_Farm_Share[Year <= 2000], na.rm = TRUE),
    Base_Price_Elec_Res  = mean(Price_Elec_Res[Year <= 2000], na.rm = TRUE),
    EverNuclear          = as.integer(any(Gen_Nuclear_Share > 0, na.rm = TRUE)),
    # Strictly within-discovery lags & leads (lead in 2016 is NA!)
    across(
      c(netmeter_yearadopted_21, w_environment_solar_taxcredit_21, community_solar, pace_21,
        RPS_binding, w4_environment_state_rps_21, climate_irt, environment_ghg_cap_21,
        EERS_target, w4_electric_decoupling_21, w4_gas_decoupling_21, w_ee_21, ACEEE_Score,
        UtilityDereg, GasTax, environment_ca_car_emissions_standards_21, w_complete_streets_21,
        Price_Elec_Res, log_Price_Elec_Res, Price_Elec_Ind, log_Price_Elec_Ind,
        log_Elec_ResInd_Ratio, Price_Gas_Res, Price_Gas_Ind, Price_Gas_Elec, Gas_Coal_PriceRatio,
        Price_MotorGas, log_Price_MotorGas,
        mass_cult_con_est, mass_econ_con_est, Ideology, UnifiedRep, UnifiedDem,
        Solar_Res_pc_MMBtu, asinh_Solar_Res_pc, Solar_Dist_pc_MMBtu, Solar_Util_pc_MMBtu),
      list(
        L1 = ~lag(.x, 1),
        L2 = ~lag(.x, 2),
        F1 = ~lead(.x, 1),
        F2 = ~lead(.x, 2)
      ),
      .names = "{.col}_{.fn}"
    )
  ) %>%
  ungroup()

# ------------------------------------------------------------------------------
# HELPER: Standardized Stress-Test Battery for Panel Candidate (y ~ x)
# ------------------------------------------------------------------------------
extract_term <- function(mod, term) {
  if (is.null(mod)) return(c(b = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_, n = NA_integer_))
  ct <- tryCatch(coeftable(mod), error = function(e) NULL)
  if (is.null(ct) || !(term %in% rownames(ct))) {
    return(c(b = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_, n = nobs(mod)))
  }
  c(
    b  = unname(ct[term, 1]),
    se = unname(ct[term, 2]),
    t  = unname(ct[term, 3]),
    p  = unname(ct[term, 4]),
    n  = as.integer(nobs(mod))
  )
}

run_battery <- function(data, y, x, x_lead = NULL, controls = NULL,
                        family = c("ols", "ppml"), do_loso = TRUE, label = "") {
  family <- match.arg(family)
  rhs_main <- if (is.null(controls) || controls == "") x else paste(x, "+", controls)

  fit_fun <- function(fml_str, d) {
    fml <- as.formula(fml_str)
    tryCatch({
      if (family == "ols") {
        feols(fml, data = d, vcov = ~State, notes = FALSE)
      } else {
        fepois(fml, data = d, vcov = ~State, notes = FALSE)
      }
    }, error = function(e) NULL)
  }

  m1 <- fit_fun(sprintf("%s ~ %s | State + Year", y, rhs_main), data)
  m2 <- fit_fun(sprintf("%s ~ %s | State + CensusRegion^Year", y, rhs_main), data)
  m3 <- fit_fun(sprintf("%s ~ %s | State[Year] + Year", y, rhs_main), data)

  r1 <- extract_term(m1, x)
  r2 <- extract_term(m2, x)
  r3 <- extract_term(m3, x)

  # Lead placebo test (under Region x Year FE): y ~ x + x_lead + controls | State + CensusRegion^Year
  r_lead_x    <- c(b = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_, n = NA_integer_)
  r_lead_only <- c(b = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_, n = NA_integer_)
  if (!is.null(x_lead) && x_lead %in% names(data)) {
    rhs_lead <- if (is.null(controls) || controls == "") paste(x, "+", x_lead) else paste(x, "+", x_lead, "+", controls)
    ml <- fit_fun(sprintf("%s ~ %s | State + CensusRegion^Year", y, rhs_lead), data)
    r_lead_x    <- extract_term(ml, x)
    r_lead_only <- extract_term(ml, x_lead)
  }

  # 40-state LOSO on M2 (Region x Year) and M1 (TWFE)
  loso_max_p_m1 <- NA_real_; loso_min_b_m1 <- NA_real_; loso_max_b_m1 <- NA_real_; loso_worst_m1 <- NA_character_
  loso_max_p_m2 <- NA_real_; loso_min_b_m2 <- NA_real_; loso_max_b_m2 <- NA_real_; loso_worst_m2 <- NA_character_

  if (do_loso && !is.na(r1["p"]) && (!is.na(r2["p"])) && (min(r1["p"], r2["p"], na.rm = TRUE) < 0.15)) {
    sts <- sort(unique(data$State))
    res_l1 <- map_dfr(sts, function(s) {
      ml1 <- fit_fun(sprintf("%s ~ %s | State + Year", y, rhs_main), filter(data, State != s))
      v <- extract_term(ml1, x)
      tibble(State = s, b = v["b"], p = v["p"])
    })
    res_l2 <- map_dfr(sts, function(s) {
      ml2 <- fit_fun(sprintf("%s ~ %s | State + CensusRegion^Year", y, rhs_main), filter(data, State != s))
      v <- extract_term(ml2, x)
      tibble(State = s, b = v["b"], p = v["p"])
    })
    if (any(!is.na(res_l1$p))) {
      idx1 <- which.max(res_l1$p)
      loso_max_p_m1 <- res_l1$p[idx1]
      loso_worst_m1 <- res_l1$State[idx1]
      loso_min_b_m1 <- min(res_l1$b, na.rm = TRUE)
      loso_max_b_m1 <- max(res_l1$b, na.rm = TRUE)
    }
    if (any(!is.na(res_l2$p))) {
      idx2 <- which.max(res_l2$p)
      loso_max_p_m2 <- res_l2$p[idx2]
      loso_worst_m2 <- res_l2$State[idx2]
      loso_min_b_m2 <- min(res_l2$b, na.rm = TRUE)
      loso_max_b_m2 <- max(res_l2$b, na.rm = TRUE)
    }
  }

  tibble(
    label = label, family = family, y = y, x = x, controls = ifelse(is.null(controls), "", controls),
    n_m1 = r1["n"],
    b_twfe = r1["b"], se_twfe = r1["se"], p_twfe = r1["p"],
    b_regyr = r2["b"], se_regyr = r2["se"], p_regyr = r2["p"],
    b_trend = r3["b"], se_trend = r3["se"], p_trend = r3["p"],
    b_x_wLead = r_lead_x["b"], p_x_wLead = r_lead_x["p"],
    b_lead = r_lead_only["b"], p_lead = r_lead_only["p"],
    loso_m1_minb = loso_min_b_m1, loso_m1_maxb = loso_max_b_m1, loso_m1_maxp = loso_max_p_m1, loso_m1_worst = loso_worst_m1,
    loso_m2_minb = loso_min_b_m2, loso_m2_maxb = loso_max_b_m2, loso_m2_maxp = loso_max_p_m2, loso_m2_worst = loso_worst_m2
  )
}

# ==============================================================================
# DOMAIN 1: ROOFTOP / DISTRIBUTED SOLAR VS UTILITY-SCALE SOLAR
# ==============================================================================
cat("======================================================================\n")
cat("DOMAIN 1: ROOFTOP / DISTRIBUTED SOLAR VS UTILITY-SCALE SOLAR\n")
cat("======================================================================\n")

# 1.0 Inspect FL / early solar thermal artifact!
cat("--- 1.0 Early (1998-2000) vs Pre-Boom (2005-2007) vs Late (2014-2016) Solar_Res_pc_MMBtu ---\n")
solar_thermal_check <- df %>%
  group_by(State, CensusRegion) %>%
  summarise(
    res_98_00 = mean(Solar_Res_pc_MMBtu[Year <= 2000]),
    res_05_07 = mean(Solar_Res_pc_MMBtu[Year %in% 2005:2007]),
    res_14_16 = mean(Solar_Res_pc_MMBtu[Year >= 2014]),
    chg_06_16 = Solar_Res_pc_MMBtu[Year == 2016] - Solar_Res_pc_MMBtu[Year == 2006],
    util_05_07 = mean(Solar_Util_pc_MMBtu[Year %in% 2005:2007]),
    util_14_16 = mean(Solar_Util_pc_MMBtu[Year >= 2014]),
    util_chg_06_16 = Solar_Util_pc_MMBtu[Year == 2016] - Solar_Util_pc_MMBtu[Year == 2006],
    com_chg_06_16 = Solar_Com_pc_MMBtu[Year == 2016] - Solar_Com_pc_MMBtu[Year == 2006],
    .groups = "drop"
  ) %>%
  arrange(desc(res_98_00))
print(head(solar_thermal_check, 12))
write_csv(solar_thermal_check, file.path(out_dir, "hunt8_d1_solar_thermal_check.csv"))

# Check policy reversals (backlash?) in net metering & solar tax credits
cat("\n--- Check Policy Repeals / Reversals in Discovery (1998-2016) ---\n")
pol_rev <- df %>%
  group_by(State) %>%
  summarise(
    nm_adopt = sum(netmeter_yearadopted_21 == 1 & lag(netmeter_yearadopted_21) == 0, na.rm = TRUE),
    nm_repeal = sum(netmeter_yearadopted_21 == 0 & lag(netmeter_yearadopted_21) == 1, na.rm = TRUE),
    tc_up   = sum(w_environment_solar_taxcredit_21 > lag(w_environment_solar_taxcredit_21), na.rm = TRUE),
    tc_down = sum(w_environment_solar_taxcredit_21 < lag(w_environment_solar_taxcredit_21), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  summarise(across(-State, sum))
print(pol_rev)

# 1.1 Univariate panel battery: Rooftop (Solar_Res_pc, Solar_Dist_pc, Solar_Com_pc) vs Utility (Solar_Util_pc)
# Run on BOTH full sample (1998-2016) AND PV-boom era (2006-2016) + PPML!
d1_predictors <- tribble(
  ~x, ~x_lead,
  "netmeter_yearadopted_21", "netmeter_yearadopted_21_F1",
  "netmeter_yearadopted_21_L1", "netmeter_yearadopted_21_F1",
  "w_environment_solar_taxcredit_21", "w_environment_solar_taxcredit_21_F1",
  "w_environment_solar_taxcredit_21_L1", "w_environment_solar_taxcredit_21_F1",
  "community_solar", "community_solar_F1",
  "pace_21", "pace_21_F1",
  "RPS_binding", "RPS_binding_F1",
  "RPS_binding_L1", "RPS_binding_F1",
  "w4_environment_state_rps_21", "w4_environment_state_rps_21_F1",
  "climate_irt", "climate_irt_F1",
  "climate_irt_L1", "climate_irt_F1",
  "Price_Elec_Res", "Price_Elec_Res_F1",
  "log_Price_Elec_Res", "log_Price_Elec_Res_F1",
  "log_Price_Elec_Res_L1", "log_Price_Elec_Res_F1",
  "log_Elec_ResInd_Ratio", "log_Elec_ResInd_Ratio_F1",
  "UtilityDereg", "UtilityDereg_F1",
  "mass_cult_con_est", "mass_cult_con_est_F1",
  "mass_econ_con_est", "mass_econ_con_est_F1",
  "Ideology", "Ideology_F1",
  "UnifiedRep", "UnifiedRep_F1",
  "UnifiedDem", "UnifiedDem_F1"
)

d1_outcomes <- tribble(
  ~y, ~fam, ~sub_name,
  "asinh_Solar_Res_pc",  "ols",  "Full_98_16",
  "Solar_Res_pc_MMBtu",  "ols",  "Full_98_16",
  "Solar_Res_pc_MMBtu",  "ppml", "Full_98_16",
  "asinh_Solar_Dist_pc", "ols",  "Full_98_16",
  "Solar_Dist_pc_MMBtu", "ppml", "Full_98_16",
  "asinh_Solar_Com_pc",  "ols",  "Full_98_16",
  "asinh_Solar_Util_pc", "ols",  "Full_98_16",
  "Solar_Util_pc_MMBtu", "ols",  "Full_98_16",
  "Solar_Util_pc_MMBtu", "ppml", "Full_98_16",
  "asinh_Solar_Res_pc",  "ols",  "PVBoom_06_16",
  "Solar_Res_pc_MMBtu",  "ppml", "PVBoom_06_16",
  "asinh_Solar_Util_pc", "ols",  "PVBoom_06_16",
  "Solar_Util_pc_MMBtu", "ppml", "PVBoom_06_16"
)

d1_grid <- tidyr::crossing(d1_outcomes, d1_predictors)
d1_results <- pmap_dfr(d1_grid, function(y, fam, sub_name, x, x_lead) {
  dsub <- if (sub_name == "PVBoom_06_16") filter(df, Year >= 2006) else df
  run_battery(dsub, y = y, x = x, x_lead = x_lead, controls = "log_RealGDP_pc",
              family = fam, do_loso = TRUE, label = paste0("D1_", sub_name))
})

write_csv(d1_results, file.path(out_dir, "hunt8_d1_solar_panel_battery.csv"))

cat("\n--- D1 TOP PANEL HITS (p_regyr < 0.05 & same sign in TWFE & RegYr) ---\n")
d1_results %>%
  filter(!is.na(p_regyr), p_regyr < 0.05, sign(b_twfe) == sign(b_regyr)) %>%
  select(label, family, y, x, b_twfe, p_twfe, b_regyr, p_regyr, b_trend, p_trend, p_lead, loso_m2_maxp, loso_m2_worst) %>%
  arrange(p_regyr) %>%
  print(n = 40)

# 1.2 Two Political Economies: Direct Long-Difference (2006 -> 2016) & Cross-Sectional Horse Race (N = 39 contiguous states, excl AK for NREL)
cat("\n--- 1.2 Two Political Economies Horse Race: 2006->2016 Growth in Rooftop vs Utility Solar ---\n")
ld_solar <- df %>%
  filter(!is.na(NREL_Solar_MeanCF)) %>% # 39 contiguous discovery states (excl AK)
  group_by(State, CensusRegion) %>%
  summarise(
    d_Solar_Res_pc    = Solar_Res_pc_MMBtu[Year == 2016] - Solar_Res_pc_MMBtu[Year == 2006],
    d_Solar_Dist_pc   = Solar_Dist_pc_MMBtu[Year == 2016] - Solar_Dist_pc_MMBtu[Year == 2006],
    d_Solar_Com_pc    = Solar_Com_pc_MMBtu[Year == 2016] - Solar_Com_pc_MMBtu[Year == 2006],
    d_Solar_Util_pc   = Solar_Util_pc_MMBtu[Year == 2016] - Solar_Util_pc_MMBtu[Year == 2006],
    d_asinh_Res       = asinh(Solar_Res_pc_MMBtu[Year == 2016]) - asinh(Solar_Res_pc_MMBtu[Year == 2006]),
    d_asinh_Dist      = asinh(Solar_Dist_pc_MMBtu[Year == 2016]) - asinh(Solar_Dist_pc_MMBtu[Year == 2006]),
    d_asinh_Util      = asinh(Solar_Util_pc_MMBtu[Year == 2016]) - asinh(Solar_Util_pc_MMBtu[Year == 2006]),
    Solar_Res_2016    = Solar_Res_pc_MMBtu[Year == 2016],
    Solar_Dist_2016   = Solar_Dist_pc_MMBtu[Year == 2016],
    Solar_Util_2016   = Solar_Util_pc_MMBtu[Year == 2016],
    # Predictors: 2006-2015 averages (or 2010 mid-boom values)
    NREL_Solar_CF     = first(NREL_Solar_MeanCF),
    Price_Elec_Res_m  = mean(Price_Elec_Res[Year %in% 2006:2015]),
    ResInd_Ratio_m    = mean(log_Elec_ResInd_Ratio[Year %in% 2006:2015]),
    RPS_binding_m     = mean(RPS_binding[Year %in% 2006:2015], na.rm = TRUE),
    NetMeter_yrs      = mean(netmeter_yearadopted_21[Year %in% 2006:2015]),
    SolarTaxCr_m      = mean(w_environment_solar_taxcredit_21[Year %in% 2006:2015]),
    CommSolar_yrs     = mean(community_solar[Year %in% 2008:2015], na.rm = TRUE),
    ClimateIRT_m      = mean(climate_irt[Year %in% 2006:2015], na.rm = TRUE),
    MassCultCon_m     = mean(mass_cult_con_est[Year %in% 2006:2015]),
    MassEconCon_m     = mean(mass_econ_con_est[Year %in% 2006:2015]),
    Ideology_m        = mean(Ideology[Year %in% 2006:2015], na.rm = TRUE),
    Dereg_m           = mean(UtilityDereg[Year %in% 2006:2015]),
    log_GDP_m         = mean(log_RealGDP_pc[Year %in% 2006:2015]),
    .groups = "drop"
  ) %>%
  mutate(across(c(NREL_Solar_CF, Price_Elec_Res_m, ResInd_Ratio_m, RPS_binding_m,
                  NetMeter_yrs, SolarTaxCr_m, CommSolar_yrs, ClimateIRT_m,
                  MassCultCon_m, MassEconCon_m, Ideology_m, Dereg_m, log_GDP_m),
                ~ as.numeric(scale(.x)), .names = "z_{.col}"))

hr_outcomes <- c("d_Solar_Res_pc", "d_Solar_Dist_pc", "d_Solar_Util_pc",
                 "d_asinh_Res", "d_asinh_Dist", "d_asinh_Util")
hr_fml_rhs <- "z_NREL_Solar_CF + z_Price_Elec_Res_m + z_RPS_binding_m + z_NetMeter_yrs + z_SolarTaxCr_m + z_MassCultCon_m + z_MassEconCon_m"
hr_fml_rhs2 <- "z_NREL_Solar_CF + z_Price_Elec_Res_m + z_RPS_binding_m + z_ClimateIRT_m + z_MassCultCon_m"

hr_tbl <- bind_rows(
  map_dfr(hr_outcomes, function(yo) {
    m <- feols(as.formula(paste(yo, "~", hr_fml_rhs)), data = ld_solar, vcov = "HC1")
    ct <- coeftable(m)
    tibble(spec = "Full_7var", y = yo, term = rownames(ct), b = ct[,1], se = ct[,2], p = ct[,4], r2 = r2(m, "r2"))
  }),
  map_dfr(hr_outcomes, function(yo) {
    m <- feols(as.formula(paste(yo, "~", hr_fml_rhs2)), data = ld_solar, vcov = "HC1")
    ct <- coeftable(m)
    tibble(spec = "Core_5var", y = yo, term = rownames(ct), b = ct[,1], se = ct[,2], p = ct[,4], r2 = r2(m, "r2"))
  }),
  map_dfr(hr_outcomes, function(yo) {
    m <- feols(as.formula(paste(yo, "~", hr_fml_rhs2, "| CensusRegion")), data = ld_solar, vcov = "HC1")
    ct <- coeftable(m)
    tibble(spec = "Core_5var_RegFE", y = yo, term = rownames(ct), b = ct[,1], se = ct[,2], p = ct[,4], r2 = r2(m, "wr2"))
  })
)
write_csv(hr_tbl, file.path(out_dir, "hunt8_d1_two_economies_horserace.csv"))
print(hr_tbl %>% filter(spec == "Core_5var", y %in% c("d_asinh_Res", "d_asinh_Dist", "d_asinh_Util"), term != "(Intercept)"), n = 30)
print(hr_tbl %>% filter(spec == "Full_7var", y %in% c("d_asinh_Res", "d_asinh_Dist", "d_asinh_Util"), term != "(Intercept)"), n = 30)

# 1.3 Panel interaction test: Do high retail prices + cultural liberalism vs NREL sunlight + RPS diverge during solar cost crash (Post2010 / Year)?
cat("\n--- 1.3 Panel Interaction: Post2010 x (Sunlight vs Retail Price vs Culture vs RPS) ---\n")
df_c48 <- df %>%
  filter(!is.na(NREL_Solar_MeanCF)) %>%
  mutate(
    z_Sun    = as.numeric(scale(NREL_Solar_MeanCF)),
    z_PRes00 = as.numeric(scale(Base_Price_Elec_Res)),
    z_Cult00 = as.numeric(scale(Base_MassCultCon)),
    z_Econ00 = as.numeric(scale(Base_MassEconCon)),
    z_Ideo00 = as.numeric(scale(Base_Ideology))
  )

int_specs <- list(
  Res_asinh  = feols(asinh_Solar_Res_pc ~ Post2010:z_Sun + Post2010:z_PRes00 + Post2010:z_Cult00 + Post2010:z_Econ00 + RPS_binding_L1 + netmeter_yearadopted_21_L1 + w_environment_solar_taxcredit_21_L1 | State + CensusRegion^Year, data = df_c48, vcov = ~State),
  Dist_asinh = feols(asinh_Solar_Dist_pc ~ Post2010:z_Sun + Post2010:z_PRes00 + Post2010:z_Cult00 + Post2010:z_Econ00 + RPS_binding_L1 + netmeter_yearadopted_21_L1 + w_environment_solar_taxcredit_21_L1 | State + CensusRegion^Year, data = df_c48, vcov = ~State),
  Util_asinh = feols(asinh_Solar_Util_pc ~ Post2010:z_Sun + Post2010:z_PRes00 + Post2010:z_Cult00 + Post2010:z_Econ00 + RPS_binding_L1 + netmeter_yearadopted_21_L1 + w_environment_solar_taxcredit_21_L1 | State + CensusRegion^Year, data = df_c48, vcov = ~State),
  Res_ppml   = fepois(Solar_Res_pc_MMBtu ~ Post2010:z_Sun + Post2010:z_PRes00 + Post2010:z_Cult00 + Post2010:z_Econ00 + RPS_binding_L1 + netmeter_yearadopted_21_L1 + w_environment_solar_taxcredit_21_L1 | State + CensusRegion^Year, data = df_c48, vcov = ~State),
  Util_ppml  = fepois(Solar_Util_pc_MMBtu ~ Post2010:z_Sun + Post2010:z_PRes00 + Post2010:z_Cult00 + Post2010:z_Econ00 + RPS_binding_L1 + netmeter_yearadopted_21_L1 + w_environment_solar_taxcredit_21_L1 | State + CensusRegion^Year, data = df_c48, vcov = ~State)
)
int_tbl <- imap_dfr(int_specs, function(m, nm) {
  ct <- coeftable(m)
  tibble(model = nm, term = rownames(ct), b = ct[,1], se = ct[,2], t = ct[,3], p = ct[,4], n = nobs(m))
})
write_csv(int_tbl, file.path(out_dir, "hunt8_d1_post2010_interactions.csv"))
print(int_tbl, n = 40)

# 1.4 Feedback: Does Rooftop Solar cause Cost-Shifting (log_Elec_ResInd_Ratio, Price_Elec_Res) or Backlash?
cat("\n--- 1.4 Feedback: Rooftop Solar -> Cost-Shifting & Political Backlash ---\n")
fb_grid <- tribble(
  ~y, ~x, ~x_lead,
  "log_Elec_ResInd_Ratio", "Solar_Res_pc_MMBtu_L1",  "Solar_Res_pc_MMBtu_F1",
  "log_Elec_ResInd_Ratio", "asinh_Solar_Res_pc_L1",  "asinh_Solar_Res_pc_F1",
  "log_Elec_ResInd_Ratio", "Solar_Dist_pc_MMBtu_L1", "Solar_Dist_pc_MMBtu_F1",
  "log_Elec_ResInd_Ratio", "Solar_Util_pc_MMBtu_L1", "Solar_Util_pc_MMBtu_F1",
  "log_Price_Elec_Res",    "Solar_Res_pc_MMBtu_L1",  "Solar_Res_pc_MMBtu_F1",
  "log_Price_Elec_Res",    "asinh_Solar_Res_pc_L1",  "asinh_Solar_Res_pc_F1",
  "log_Price_Elec_Ind",    "Solar_Res_pc_MMBtu_L1",  "Solar_Res_pc_MMBtu_F1",
  "Ideology",              "Solar_Res_pc_MMBtu_L1",  "Solar_Res_pc_MMBtu_F1",
  "UnifiedRep",            "Solar_Res_pc_MMBtu_L1",  "Solar_Res_pc_MMBtu_F1",
  "climate_irt",           "Solar_Res_pc_MMBtu_L1",  "Solar_Res_pc_MMBtu_F1"
)
fb_res <- bind_rows(
  pmap_dfr(fb_grid, ~run_battery(df, y = ..1, x = ..2, x_lead = ..3, controls = "log_RealGDP_pc", family = "ols", do_loso = TRUE, label = "D1_Feedback_Full")),
  pmap_dfr(fb_grid, ~run_battery(filter(df, Year >= 2006), y = ..1, x = ..2, x_lead = ..3, controls = "log_RealGDP_pc", family = "ols", do_loso = TRUE, label = "D1_Feedback_06_16"))
)
write_csv(fb_res, file.path(out_dir, "hunt8_d1_feedback_costshift.csv"))
print(fb_res %>% select(label, y, x, b_twfe, p_twfe, b_regyr, p_regyr, b_trend, p_trend, p_lead, loso_m2_maxp, loso_m2_worst), n = 30)

# ==============================================================================
# DOMAIN 2: DIRECT EIA NET INTERSTATE ELECTRICITY FLOWS (ELISB) & SECTORAL DEMAND
# ==============================================================================
cat("\n======================================================================\n")
cat("DOMAIN 2: DIRECT EIA INTERSTATE ELECTRICITY FLOWS & SECTORAL DEMAND\n")
cat("======================================================================\n")

# 2A. ELISB Net Interstate Electricity Flows (all 40 states AND 39 contiguous excl. AK)
d2a_predictors <- tribble(
  ~x, ~x_lead,
  "climate_irt", "climate_irt_F1",
  "climate_irt_L1", "climate_irt_F1",
  "RPS_binding", "RPS_binding_F1",
  "RPS_binding_L1", "RPS_binding_F1",
  "environment_ghg_cap_21", "environment_ghg_cap_21_F1",
  "EERS_target", "EERS_target_F1",
  "w4_electric_decoupling_21", "w4_electric_decoupling_21_F1",
  "UtilityDereg", "UtilityDereg_F1",
  "Ideology", "Ideology_F1",
  "UnifiedRep", "UnifiedRep_F1",
  "UnifiedDem", "UnifiedDem_F1",
  "Gas_Coal_PriceRatio", "Gas_Coal_PriceRatio_F1",
  "log_Price_Elec_Res", "log_Price_Elec_Res_F1"
)
d2a_outcomes <- c("NetElecImport_Share_ELISB", "NetElecFlow_pc_MMBtu", "NetElecFlow_ELISB_BBtu")

d2a_res <- bind_rows(
  pmap_dfr(tidyr::crossing(y = d2a_outcomes, d2a_predictors),
           ~run_battery(df, y = ..1, x = ..2, x_lead = ..3, controls = "CDD_z + HDD_z + log_RealGDP_pc", family = "ols", do_loso = TRUE, label = "D2A_ELISB_40st")),
  pmap_dfr(tidyr::crossing(y = c("NetElecImport_Share_ELISB", "NetElecFlow_pc_MMBtu"), d2a_predictors),
           ~run_battery(filter(df, State != "AK"), y = ..1, x = ..2, x_lead = ..3, controls = "CDD_z + HDD_z + log_RealGDP_pc", family = "ols", do_loso = TRUE, label = "D2A_ELISB_39c48"))
)
write_csv(d2a_res, file.path(out_dir, "hunt8_d2a_elisb_flows.csv"))

cat("--- D2A ELISB TOP HITS (p_regyr < 0.10 or p_twfe < 0.05) ---\n")
d2a_res %>%
  filter(!is.na(p_regyr), (p_regyr < 0.10 | p_twfe < 0.05)) %>%
  select(label, y, x, b_twfe, p_twfe, b_regyr, p_regyr, b_trend, p_trend, p_lead, loso_m2_maxp, loso_m2_worst) %>%
  arrange(p_regyr) %>%
  print(n = 35)

# 2B. Sectoral Demand (Residential, Commercial, Industrial Electricity & Natural Gas & Total)
# vs Efficiency Policies + Climate Policy + Prices + Partisanship
d2b_outcomes <- c("log_Elec_Res_pc", "log_Elec_Ind_pc", "log_Gas_Res_pc", "log_Gas_Ind_pc",
                  "log_Res_pc", "log_Com_pc", "log_Ind_pc")
d2b_predictors <- tribble(
  ~x, ~x_lead,
  "EERS_target", "EERS_target_F1",
  "EERS_target_L1", "EERS_target_F1",
  "w4_electric_decoupling_21", "w4_electric_decoupling_21_F1",
  "w4_electric_decoupling_21_L1", "w4_electric_decoupling_21_F1",
  "w4_gas_decoupling_21", "w4_gas_decoupling_21_F1",
  "w_ee_21", "w_ee_21_F1",
  "ACEEE_Score", "ACEEE_Score_F1",
  "climate_irt", "climate_irt_F1",
  "climate_irt_L1", "climate_irt_F1",
  "RPS_binding", "RPS_binding_F1",
  "environment_ghg_cap_21", "environment_ghg_cap_21_F1",
  "UtilityDereg", "UtilityDereg_F1",
  "Ideology", "Ideology_F1",
  "UnifiedRep", "UnifiedRep_F1",
  "log_Price_Elec_Res", "log_Price_Elec_Res_F1",
  "log_Price_Elec_Ind", "log_Price_Elec_Ind_F1",
  "log_Price_Gas_Res", "log_Price_Gas_Res_F1",
  "log_Price_Gas_Ind", "log_Price_Gas_Ind_F1"
)

d2b_res <- pmap_dfr(tidyr::crossing(y = d2b_outcomes, d2b_predictors),
                    ~run_battery(df, y = ..1, x = ..2, x_lead = ..3,
                                 controls = "CDD_z + HDD_z + log_RealGDP_pc",
                                 family = "ols", do_loso = TRUE, label = "D2B_Sectoral"))
write_csv(d2b_res, file.path(out_dir, "hunt8_d2b_sectoral_demand.csv"))

cat("\n--- D2B SECTORAL DEMAND TOP HITS (p_regyr < 0.05 & same sign TWFE/RegYr) ---\n")
d2b_res %>%
  filter(!is.na(p_regyr), p_regyr < 0.05, sign(b_twfe) == sign(b_regyr)) %>%
  select(y, x, b_twfe, p_twfe, b_regyr, p_regyr, b_trend, p_trend, b_lead, p_lead, loso_m2_maxp, loso_m2_worst) %>%
  arrange(p_regyr) %>%
  print(n = 45)

# ==============================================================================
# DOMAIN 3: RED-STATE ETHANOL & BIOFUELS + NUCLEAR POWER
# ==============================================================================
cat("\n======================================================================\n")
cat("DOMAIN 3: ETHANOL / BIOFUELS & NUCLEAR POWER\n")
cat("======================================================================\n")

# 3A. Ethanol & Biofuels trajectories & partisan gradient of renewables WITH vs WITHOUT biofuels
cat("--- 3A.1 Ethanol/Biofuels vs Wind/Solar Partisan Correlation Over Time (Cross-State by Year) ---\n")
bio_ideo_yr <- df %>%
  group_by(Year) %>%
  summarise(
    r_EthProd_Ideo   = cor(Prod_Ethanol_pc, Ideology, use = "complete.obs"),
    r_BioProd_Ideo   = cor(Prod_Biofuels_pc, Ideology, use = "complete.obs"),
    r_EthShare_Ideo  = cor(Ethanol_Share_MotorFuel, Ideology, use = "complete.obs"),
    r_Wind_Ideo      = cor(Gen_Wind_MWh_pc, Ideology, use = "complete.obs"),
    r_SolRes_Ideo    = cor(Solar_Res_pc_MMBtu, Ideology, use = "complete.obs"),
    r_SolUtil_Ideo   = cor(Solar_Util_pc_MMBtu, Ideology, use = "complete.obs"),
    r_RenewTot_Ideo  = cor(Prod_Renew_BBtu / Pop_Thousands, Ideology, use = "complete.obs"),
    r_EthProd_Farm   = cor(Prod_Ethanol_pc, Emp_Farm_Share, use = "complete.obs"),
    mean_EthShare    = mean(Ethanol_Share_MotorFuel, na.rm = TRUE),
    sd_EthShare      = sd(Ethanol_Share_MotorFuel, na.rm = TRUE),
    .groups = "drop"
  )
print(bio_ideo_yr, n = 20)
write_csv(bio_ideo_yr, file.path(out_dir, "hunt8_d3a_biofuels_partisan_by_year.csv"))

# Panel tests for Ethanol & Biofuels
d3a_predictors <- tribble(
  ~x, ~x_lead,
  "Ideology", "Ideology_F1",
  "UnifiedRep", "UnifiedRep_F1",
  "UnifiedDem", "UnifiedDem_F1",
  "mass_cult_con_est", "mass_cult_con_est_F1",
  "mass_econ_con_est", "mass_econ_con_est_F1",
  "climate_irt", "climate_irt_F1",
  "RPS_binding", "RPS_binding_F1",
  "GasTax", "GasTax_F1",
  "log_Price_MotorGas", "log_Price_MotorGas_F1"
)
d3a_outcomes <- tribble(
  ~y, ~fam,
  "asinh_Ethanol_pc",        "ols",
  "Prod_Ethanol_pc",         "ppml",
  "asinh_Biofuels_pc",       "ols",
  "Ethanol_Share_MotorFuel", "ols"
)
d3a_res <- pmap_dfr(tidyr::crossing(d3a_outcomes, d3a_predictors),
                    ~run_battery(df, y = ..1, x = ..3, x_lead = ..4, controls = "log_RealGDP_pc",
                                 family = ..2, do_loso = TRUE, label = "D3A_Biofuels"))
write_csv(d3a_res, file.path(out_dir, "hunt8_d3a_biofuels_panel.csv"))

cat("\n--- D3A BIOFUELS PANEL TOP HITS (p_regyr < 0.10 or p_twfe < 0.05) ---\n")
d3a_res %>%
  filter(!is.na(p_regyr), (p_regyr < 0.10 | p_twfe < 0.05)) %>%
  select(family, y, x, b_twfe, p_twfe, b_regyr, p_regyr, b_trend, p_trend, p_lead, loso_m2_maxp, loso_m2_worst) %>%
  arrange(p_regyr) %>%
  print(n = 25)

# 3B. Nuclear Power — Positivity-respecting (24 Nuclear States) AND All 40 States
cat("\n--- 3B NUCLEAR POWER: 24 Nuclear States vs Deregulation + Shale Gas + Partisanship ---\n")
df_nuc <- df %>% filter(EverNuclear == 1L)
cat("Nuclear subsample: N =", nrow(df_nuc), "| States =", n_distinct(df_nuc$State), "\n")

d3b_predictors <- tribble(
  ~x, ~x_lead,
  "UtilityDereg", "UtilityDereg_F1",
  "Gas_Coal_PriceRatio", "Gas_Coal_PriceRatio_F1",
  "log_Price_Gas_Elec", "log_Price_Gas_Elec_F1",
  "Ideology", "Ideology_F1",
  "UnifiedRep", "UnifiedRep_F1",
  "UnifiedDem", "UnifiedDem_F1",
  "climate_irt", "climate_irt_F1",
  "RPS_binding", "RPS_binding_F1",
  "mass_cult_con_est", "mass_cult_con_est_F1"
)
d3b_outcomes <- c("Gen_Nuclear_Share", "Gen_Nuclear_MWh_pc", "Nuclear_Cons_BBtu", "log_Gen_Nuclear_MWh")

d3b_res <- bind_rows(
  pmap_dfr(tidyr::crossing(y = d3b_outcomes, d3b_predictors),
           ~run_battery(df_nuc, y = ..1, x = ..2, x_lead = ..3, controls = "log_RealGDP_pc",
                        family = "ols", do_loso = TRUE, label = "D3B_Nuc24")),
  pmap_dfr(tidyr::crossing(y = c("Gen_Nuclear_Share", "Gen_Nuclear_MWh_pc"), d3b_predictors),
           ~run_battery(df, y = ..1, x = ..2, x_lead = ..3, controls = "log_RealGDP_pc",
                        family = "ols", do_loso = TRUE, label = "D3B_All40"))
)
write_csv(d3b_res, file.path(out_dir, "hunt8_d3b_nuclear_panel.csv"))

cat("\n--- D3B NUCLEAR MAIN EFFECTS TOP HITS (p_regyr < 0.10 or p_twfe < 0.05) ---\n")
d3b_res %>%
  filter(!is.na(p_regyr), (p_regyr < 0.10 | p_twfe < 0.05)) %>%
  select(label, y, x, b_twfe, p_twfe, b_regyr, p_regyr, b_trend, p_trend, p_lead, loso_m2_maxp, loso_m2_worst) %>%
  arrange(p_regyr) %>%
  print(n = 30)

# Test the key mechanism: Deregulation x Cheap Shale Gas (Gas_Coal_PriceRatio / log_Price_Gas_Elec / Post2009)!
cat("\n--- 3B.2 Nuclear Deregulation x Shale Gas Interaction (24 Nuclear States, with/without VT) ---\n")
nuc_int_models <- list(
  Share_Dereg_GasCoal_TWFE  = feols(Gen_Nuclear_Share ~ UtilityDereg * Gas_Coal_PriceRatio + log_RealGDP_pc | State + Year, data = df_nuc, vcov = ~State),
  Share_Dereg_GasCoal_RegYr = feols(Gen_Nuclear_Share ~ UtilityDereg * Gas_Coal_PriceRatio + log_RealGDP_pc | State + CensusRegion^Year, data = df_nuc, vcov = ~State),
  Share_Dereg_GasP_RegYr    = feols(Gen_Nuclear_Share ~ UtilityDereg * log_Price_Gas_Elec + log_RealGDP_pc | State + CensusRegion^Year, data = df_nuc, vcov = ~State),
  MWhpc_Dereg_GasP_RegYr    = feols(Gen_Nuclear_MWh_pc ~ UtilityDereg * log_Price_Gas_Elec + log_RealGDP_pc | State + CensusRegion^Year, data = df_nuc, vcov = ~State),
  LogMWh_Dereg_GasP_RegYr   = feols(log_Gen_Nuclear_MWh ~ UtilityDereg * log_Price_Gas_Elec + log_RealGDP_pc | State + CensusRegion^Year, data = df_nuc, vcov = ~State),
  Share_EverDereg_Post09    = feols(Gen_Nuclear_Share ~ EverDeregulated:Post2009 + log_RealGDP_pc | State + CensusRegion^Year, data = df_nuc, vcov = ~State),
  MWhpc_EverDereg_Post09    = feols(Gen_Nuclear_MWh_pc ~ EverDeregulated:Post2009 + log_RealGDP_pc | State + CensusRegion^Year, data = df_nuc, vcov = ~State),
  Share_EverDereg_Post09_noVT = feols(Gen_Nuclear_Share ~ EverDeregulated:Post2009 + log_RealGDP_pc | State + CensusRegion^Year, data = filter(df_nuc, State != "VT"), vcov = ~State),
  MWhpc_EverDereg_Post09_noVT = feols(Gen_Nuclear_MWh_pc ~ EverDeregulated:Post2009 + log_RealGDP_pc | State + CensusRegion^Year, data = filter(df_nuc, State != "VT"), vcov = ~State)
)
nuc_int_tbl <- imap_dfr(nuc_int_models, function(m, nm) {
  ct <- coeftable(m)
  tibble(model = nm, term = rownames(ct), b = ct[,1], se = ct[,2], t = ct[,3], p = ct[,4], n = nobs(m))
})
write_csv(nuc_int_tbl, file.path(out_dir, "hunt8_d3b_nuclear_interactions.csv"))
print(nuc_int_tbl %>% filter(term != "log_RealGDP_pc"), n = 35)

# ==============================================================================
# DOMAIN 4: TRANSPORT ENERGY & GASOLINE
# ==============================================================================
cat("\n======================================================================\n")
cat("DOMAIN 4: TRANSPORT ENERGY & GASOLINE\n")
cat("======================================================================\n")

d4_outcomes <- c("log_MotorGas_pc", "MotorGas_pc_MMBtu", "log_Diesel_pc", "log_Trans_pc")
d4_predictors <- tribble(
  ~x, ~x_lead,
  "GasTax", "GasTax_F1",
  "GasTax_L1", "GasTax_F1",
  "Price_MotorGas", "Price_MotorGas_F1",
  "log_Price_MotorGas", "log_Price_MotorGas_F1",
  "log_Price_MotorGas_L1", "log_Price_MotorGas_F1",
  "environment_ca_car_emissions_standards_21", "environment_ca_car_emissions_standards_21_F1",
  "environment_ca_car_emissions_standards_21_L1", "environment_ca_car_emissions_standards_21_F1",
  "w_complete_streets_21", "w_complete_streets_21_F1",
  "climate_irt", "climate_irt_F1",
  "climate_irt_L1", "climate_irt_F1",
  "Ideology", "Ideology_F1",
  "UnifiedRep", "UnifiedRep_F1",
  "UnifiedDem", "UnifiedDem_F1",
  "mass_cult_con_est", "mass_cult_con_est_F1"
)

d4_res <- pmap_dfr(tidyr::crossing(y = d4_outcomes, d4_predictors),
                   ~run_battery(df, y = ..1, x = ..2, x_lead = ..3,
                                controls = "log_RealGDP_pc + CDD_z + HDD_z",
                                family = "ols", do_loso = TRUE, label = "D4_Transport"))
write_csv(d4_res, file.path(out_dir, "hunt8_d4_transport_panel.csv"))

cat("--- D4 TRANSPORT TOP HITS (p_regyr < 0.10 or p_twfe < 0.05) ---\n")
d4_res %>%
  filter(!is.na(p_regyr), (p_regyr < 0.10 | p_twfe < 0.05)) %>%
  select(y, x, b_twfe, p_twfe, b_regyr, p_regyr, b_trend, p_trend, b_lead, p_lead, loso_m2_maxp, loso_m2_worst) %>%
  arrange(p_regyr) %>%
  print(n = 35)

cat("\n=== PHASE 1 BATTERY COMPLETE ===\n")
