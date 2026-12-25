#!/usr/bin/env Rscript
# ==============================================================================
# AWH Wave-2 Hunter 8 - Phase 2: Deep Verification, Diagnostics & Mechanism Tests
# STRICTLY discovery sample only (in_discovery == TRUE: 40 states, 1998-2016, N=760)
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 140)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir   <- file.path(repo_root, "awh/outputs")

df <- readRDS(file.path(repo_root, "awh/data_cache/master_panel_v2.rds")) %>%
  filter(in_discovery == TRUE) %>%
  arrange(State, Year)

stopifnot(nrow(df) == 760L, n_distinct(df$State) == 40L, min(df$Year) == 1998L, max(df$Year) == 2016L)

df <- df %>%
  mutate(
    Solar_Com_pc_MMBtu   = Solar_Com_BBtu / Pop_Thousands,
    asinh_Solar_Res_pc   = asinh(Solar_Res_pc_MMBtu),
    asinh_Solar_Dist_pc  = asinh(Solar_Dist_pc_MMBtu),
    asinh_Solar_Util_pc  = asinh(Solar_Util_pc_MMBtu),
    NetElecFlow_pc_MMBtu = NetElecFlow_ELISB_BBtu / Pop_Thousands,
    log_Elec_Res_pc      = log(Elec_Res_pc_MMBtu),
    log_Elec_Ind_pc      = log(Elec_Ind_pc_MMBtu),
    log_Gas_Res_pc       = log(Gas_Res_pc_MMBtu),
    log_Gas_Ind_pc       = log(Gas_Ind_pc_MMBtu),
    log_Res_pc           = log(Res_pc_MMBtu),
    log_Com_pc           = log(Com_pc_MMBtu),
    log_Ind_pc           = log(Ind_pc_MMBtu),
    Prod_Biofuels_pc     = Prod_Biofuels_BBtu / Pop_Thousands,
    asinh_Ethanol_pc     = asinh(Prod_Ethanol_pc),
    asinh_Wind_pc        = asinh(Gen_Wind_MWh_pc),
    Gen_Nuclear_MWh_pc   = Gen_Nuclear_MWh / (Pop_Thousands * 1e3),
    log_Gen_Nuclear_MWh  = ifelse(Gen_Nuclear_MWh > 0, log(Gen_Nuclear_MWh), NA_real_),
    log_MotorGas_pc      = log(MotorGas_pc_MMBtu),
    log_Diesel_pc        = log(Diesel_pc_MMBtu),
    log_Trans_pc         = log(Trans_pc_MMBtu),
    log_Price_Elec_Res   = log(Price_Elec_Res),
    log_Price_Elec_Ind   = log(Price_Elec_Ind),
    log_Price_Gas_Res    = log(Price_Gas_Res),
    log_Price_Gas_Ind    = ifelse(Price_Gas_Ind > 0, log(Price_Gas_Ind), NA_real_),
    log_Price_Gas_Elec   = ifelse(Price_Gas_Elec > 0, log(Price_Gas_Elec), NA_real_),
    log_Price_Coal_Elec  = ifelse(Price_Coal_Elec > 0, log(Price_Coal_Elec), NA_real_),
    log_Price_MotorGas   = log(Price_MotorGas),
    log_RealGDP_pc       = log(RealGDPPerCapita_2012USD)
  ) %>%
  group_by(State) %>%
  mutate(
    Base_Solar_Res_pc    = mean(Solar_Res_pc_MMBtu[Year <= 2000], na.rm = TRUE),
    Base_EthShare_05     = mean(Ethanol_Share_MotorFuel[Year %in% 2004:2006], na.rm = TRUE),
    EverNuclear          = as.integer(any(Gen_Nuclear_Share > 0, na.rm = TRUE)),
    across(
      c(log_Price_Elec_Res, log_Price_Elec_Ind, log_Price_Gas_Res, log_Price_Gas_Ind,
        log_Price_Gas_Elec, log_Price_MotorGas, GasTax, Price_MotorGas,
        EERS_target, w4_electric_decoupling_21, w4_gas_decoupling_21, w_ee_21,
        climate_irt, RPS_binding, environment_ghg_cap_21, UtilityDereg,
        UnifiedDem, UnifiedRep, Ideology, mass_cult_con_est),
      list(L1 = ~lag(.x, 1), L2 = ~lag(.x, 2), F1 = ~lead(.x, 1), F2 = ~lead(.x, 2)),
      .names = "{.col}_{.fn}"
    )
  ) %>%
  ungroup()

# ==============================================================================
# PART 1: INSPECT EXACT PHASE 1 CSV TABLES (NO TRUNCATED NAMES!)
# ==============================================================================
cat("======================================================================\n")
cat("PART 1: FULL UNTRUNCATED REVIEW OF PHASE 1 KEY TABLES\n")
cat("======================================================================\n")

d1_p1 <- read_csv(file.path(out_dir, "hunt8_d1_solar_panel_battery.csv"), show_col_types = FALSE)
cat("--- 1A. D1 Solar Panel Hits (excluding separated netmeter PPML b>10) ---\n")
d1_p1 %>%
  filter(!is.na(p_regyr), p_regyr < 0.05, abs(b_regyr) < 10, sign(b_twfe) == sign(b_regyr)) %>%
  select(label, family, y, x, b_twfe, p_twfe, b_regyr, p_regyr, b_trend, p_trend, p_lead, loso_m2_maxp, loso_m2_worst) %>%
  arrange(p_regyr) %>%
  print(n = 40, width = 200)

cat("\n--- 1B. Check PPML separation for netmeter vs Solar_Util_pc_MMBtu ---\n")
print(table(NetMeter = df$netmeter_yearadopted_21, UtilSolar_Pos = df$Solar_Util_pc_MMBtu > 0))

d2a_p1 <- read_csv(file.path(out_dir, "hunt8_d2a_elisb_flows.csv"), show_col_types = FALSE)
cat("\n--- 1C. D2A ELISB Full Policy/Politics Results (NetElecImport_Share_ELISB, 39 contiguous states) ---\n")
d2a_p1 %>%
  filter(label == "D2A_ELISB_39c48", y == "NetElecImport_Share_ELISB") %>%
  select(x, b_twfe, se_twfe, p_twfe, b_regyr, se_regyr, p_regyr, b_trend, p_trend) %>%
  print(n = 20, width = 200)

d2b_p1 <- read_csv(file.path(out_dir, "hunt8_d2b_sectoral_demand.csv"), show_col_types = FALSE)
cat("\n--- 1D. D2B Efficiency Policies on Sectoral Demand (Full Table) ---\n")
d2b_p1 %>%
  filter(x %in% c("EERS_target", "EERS_target_L1", "w4_electric_decoupling_21", "w4_gas_decoupling_21",
                  "w_ee_21", "ACEEE_Score", "climate_irt", "climate_irt_L1", "RPS_binding", "environment_ghg_cap_21")) %>%
  filter(y %in% c("log_Elec_Res_pc", "log_Elec_Ind_pc", "log_Gas_Res_pc", "log_Res_pc", "log_Com_pc", "log_Ind_pc")) %>%
  select(y, x, b_twfe, se_twfe, p_twfe, b_regyr, se_regyr, p_regyr, b_trend, p_trend) %>%
  arrange(y, p_regyr) %>%
  print(n = 70, width = 200)

d4_p1 <- read_csv(file.path(out_dir, "hunt8_d4_transport_panel.csv"), show_col_types = FALSE)
cat("\n--- 1E. D4 Transport Full Table for log_MotorGas_pc ---\n")
d4_p1 %>%
  filter(y == "log_MotorGas_pc") %>%
  select(x, b_twfe, se_twfe, p_twfe, b_regyr, se_regyr, p_regyr, b_trend, p_trend, p_lead, loso_m2_maxp) %>%
  arrange(p_regyr) %>%
  print(n = 20, width = 200)

# ==============================================================================
# PART 2: DEEP DIVE 1 — FOUR-TECHNOLOGY CLEAN ENERGY SPECTRUM & STACKED TEST
# ==============================================================================
cat("\n======================================================================\n")
cat("PART 2: DEEP DIVE 1 — CLEAN ENERGY SPECTRUM (ROOFTOP vs UTILITY SOLAR vs WIND vs ETHANOL)\n")
cat("======================================================================\n")

# Build 39-state contiguous cross-section of 2006->2016 growth (and 2016 levels) across all 4 technologies
cs39 <- df %>%
  filter(!is.na(NREL_Solar_MeanCF)) %>% # 39 contiguous discovery states (excl AK)
  group_by(State, CensusRegion) %>%
  summarise(
    # 2006->2016 growth (asinh and levels)
    d_ResSolar_asinh  = asinh(Solar_Res_pc_MMBtu[Year == 2016]) - asinh(Solar_Res_pc_MMBtu[Year == 2006]),
    d_DistSolar_asinh = asinh(Solar_Dist_pc_MMBtu[Year == 2016]) - asinh(Solar_Dist_pc_MMBtu[Year == 2006]),
    d_UtilSolar_asinh = asinh(Solar_Util_pc_MMBtu[Year == 2016]) - asinh(Solar_Util_pc_MMBtu[Year == 2006]),
    d_Wind_asinh      = asinh(Gen_Wind_MWh_pc[Year == 2016]) - asinh(Gen_Wind_MWh_pc[Year == 2006]),
    d_Ethanol_asinh   = asinh(Prod_Ethanol_pc[Year == 2016]) - asinh(Prod_Ethanol_pc[Year == 2006]),
    # 2006->2016 levels
    d_ResSolar_lvl    = Solar_Res_pc_MMBtu[Year == 2016] - Solar_Res_pc_MMBtu[Year == 2006],
    d_DistSolar_lvl   = Solar_Dist_pc_MMBtu[Year == 2016] - Solar_Dist_pc_MMBtu[Year == 2006],
    d_UtilSolar_lvl   = Solar_Util_pc_MMBtu[Year == 2016] - Solar_Util_pc_MMBtu[Year == 2006],
    d_Wind_lvl        = Gen_Wind_MWh_pc[Year == 2016] - Gen_Wind_MWh_pc[Year == 2006],
    d_Ethanol_lvl     = Prod_Ethanol_pc[Year == 2016] - Prod_Ethanol_pc[Year == 2006],
    # 2016 composition
    DistShare_2016    = Solar_Dist_ShareOfSolar[Year == 2016],
    # Pre-boom / 2006-2015 predictors
    NREL_Solar_CF     = first(NREL_Solar_MeanCF),
    NREL_Wind_CF      = first(NREL_Wind_MeanCF),
    Farm_Share_00     = mean(Emp_Farm_Share[Year <= 2000], na.rm = TRUE),
    Price_Elec_Res_06 = mean(Price_Elec_Res[Year %in% 2004:2006]), # PRE-BOOM price (no reverse causality!)
    Price_Elec_Res_m  = mean(Price_Elec_Res[Year %in% 2006:2015]),
    RPS_binding_m     = mean(RPS_binding[Year %in% 2006:2015], na.rm = TRUE),
    NetMeter_yrs      = mean(netmeter_yearadopted_21[Year %in% 2006:2015]),
    SolarTaxCr_m      = mean(w_environment_solar_taxcredit_21[Year %in% 2006:2015]),
    ClimateIRT_06     = mean(climate_irt[Year %in% 2004:2006], na.rm = TRUE),
    ClimateIRT_m      = mean(climate_irt[Year %in% 2006:2015], na.rm = TRUE),
    MassCultCon_06    = mean(mass_cult_con_est[Year %in% 2004:2006]),
    MassCultCon_m     = mean(mass_cult_con_est[Year %in% 2006:2015]),
    MassEconCon_06    = mean(mass_econ_con_est[Year %in% 2004:2006]),
    Ideology_06       = mean(Ideology[Year %in% 2004:2006], na.rm = TRUE),
    Ideology_m        = mean(Ideology[Year %in% 2006:2015], na.rm = TRUE),
    Base_Solar_Res_00 = mean(Solar_Res_pc_MMBtu[Year <= 2000]),
    log_GDP_06        = mean(log_RealGDP_pc[Year %in% 2004:2006]),
    .groups = "drop"
  ) %>%
  mutate(
    across(c(d_ResSolar_asinh, d_DistSolar_asinh, d_UtilSolar_asinh, d_Wind_asinh, d_Ethanol_asinh,
             d_ResSolar_lvl, d_DistSolar_lvl, d_UtilSolar_lvl, d_Wind_lvl, d_Ethanol_lvl,
             NREL_Solar_CF, NREL_Wind_CF, Farm_Share_00, Price_Elec_Res_06, Price_Elec_Res_m,
             RPS_binding_m, NetMeter_yrs, SolarTaxCr_m, ClimateIRT_06, ClimateIRT_m,
             MassCultCon_06, MassCultCon_m, MassEconCon_06, Ideology_06, Ideology_m, log_GDP_06),
           ~as.numeric(scale(.x)), .names = "z_{.col}")
  )

# 2.1 Formal Stacked Difference-in-Slopes Test: Distributed Solar vs Utility Solar (using PRE-BOOM 2004-2006 predictors!)
stack_solar <- bind_rows(
  cs39 %>% transmute(State, CensusRegion, Type = "Distributed", IsDist = 1L,
                     y_z = z_d_DistSolar_asinh, y_lvl_z = z_d_DistSolar_lvl,
                     z_Sun = z_NREL_Solar_CF, z_PRes06 = z_Price_Elec_Res_06, z_PResM = z_Price_Elec_Res_m,
                     z_Cult06 = z_MassCultCon_06, z_Econ06 = z_MassEconCon_06, z_Ideo06 = z_Ideology_06,
                     z_CIRT06 = z_ClimateIRT_06, z_RPS = z_RPS_binding_m, z_NM = z_NetMeter_yrs, z_TC = z_SolarTaxCr_m),
  cs39 %>% transmute(State, CensusRegion, Type = "Utility", IsDist = 0L,
                     y_z = z_d_UtilSolar_asinh, y_lvl_z = z_d_UtilSolar_lvl,
                     z_Sun = z_NREL_Solar_CF, z_PRes06 = z_Price_Elec_Res_06, z_PResM = z_Price_Elec_Res_m,
                     z_Cult06 = z_MassCultCon_06, z_Econ06 = z_MassEconCon_06, z_Ideo06 = z_Ideology_06,
                     z_CIRT06 = z_ClimateIRT_06, z_RPS = z_RPS_binding_m, z_NM = z_NetMeter_yrs, z_TC = z_SolarTaxCr_m)
)

m_stack_pre <- feols(y_z ~ IsDist * (z_Sun + z_PRes06 + z_Cult06 + z_CIRT06), data = stack_solar, vcov = ~State)
m_stack_reg <- feols(y_z ~ IsDist * (z_Sun + z_PRes06 + z_Cult06 + z_CIRT06) | CensusRegion^IsDist, data = stack_solar, vcov = ~State)
m_stack_lvl <- feols(y_lvl_z ~ IsDist * (z_Sun + z_PRes06 + z_Cult06 + z_CIRT06), data = stack_solar, vcov = ~State)
m_stack_ideo <- feols(y_z ~ IsDist * (z_Sun + z_PRes06 + z_Ideo06 + z_RPS), data = stack_solar, vcov = ~State)

cat("--- 2.1 Stacked Difference-in-Slopes: Distributed (IsDist=1) vs Utility (IsDist=0) Solar Growth (2006->2016) ---\n")
stack_tbl <- bind_rows(
  as_tibble(coeftable(m_stack_pre), rownames = "term") %>% mutate(model = "PreBoom06_asinh"),
  as_tibble(coeftable(m_stack_reg), rownames = "term") %>% mutate(model = "PreBoom06_asinh_RegFE"),
  as_tibble(coeftable(m_stack_lvl), rownames = "term") %>% mutate(model = "PreBoom06_level"),
  as_tibble(coeftable(m_stack_ideo), rownames = "term") %>% mutate(model = "PreBoom06_Ideo_RPS")
)
colnames(stack_tbl)[2:5] <- c("b", "se", "t", "p")
print(stack_tbl %>% filter(grepl("IsDist:", term) | model == "PreBoom06_asinh") %>% select(model, term, b, se, t, p), n = 35)
write_csv(stack_tbl, file.path(out_dir, "hunt8_p2_solar_diff_in_slopes.csv"))

# 39-state LOSO on the key Difference-in-Slopes interactions (IsDist:z_Sun, IsDist:z_PRes06, IsDist:z_Cult06)!
loso_stack <- map_dfr(cs39$State, function(s) {
  ms <- feols(y_z ~ IsDist * (z_Sun + z_PRes06 + z_Cult06 + z_CIRT06), data = filter(stack_solar, State != s), vcov = ~State)
  ct <- coeftable(ms)
  tibble(
    dropped = s,
    b_dSun = ct["IsDist:z_Sun", 1], p_dSun = ct["IsDist:z_Sun", 4],
    b_dPRes = ct["IsDist:z_PRes06", 1], p_dPRes = ct["IsDist:z_PRes06", 4],
    b_dCult = ct["IsDist:z_Cult06", 1], p_dCult = ct["IsDist:z_Cult06", 4]
  )
})
cat("\n--- 2.1b 39-State LOSO on Solar Difference-in-Slopes (PreBoom06_asinh) ---\n")
loso_stack %>%
  summarise(
    dSun_minb = min(b_dSun), dSun_maxb = max(b_dSun), dSun_maxp = max(p_dSun), dSun_worst = dropped[which.max(p_dSun)],
    dPRes_minb = min(b_dPRes), dPRes_maxb = max(b_dPRes), dPRes_maxp = max(p_dPRes), dPRes_worst = dropped[which.max(p_dPRes)],
    dCult_minb = min(b_dCult), dCult_maxb = max(b_dCult), dCult_maxp = max(p_dCult), dCult_worst = dropped[which.max(p_dCult)]
  ) %>% print(width = 200)

# 2.2 Composition outcome: DistShare_2016 (Distributed Share of Total Solar in 2016)
cat("\n--- 2.2 Distributed Share of Total Solar in 2016 (Composition Test, N=39) ---\n")
m_comp1 <- feols(DistShare_2016 ~ z_NREL_Solar_CF + z_Price_Elec_Res_06 + z_MassCultCon_06 + z_RPS_binding_m, data = cs39, vcov = "HC1")
m_comp2 <- feols(DistShare_2016 ~ z_NREL_Solar_CF + z_Price_Elec_Res_06 + z_Ideology_06 + z_RPS_binding_m, data = cs39, vcov = "HC1")
print(etable(m_comp1, m_comp2))

# 2.3 Full 4-Technology Clean Energy Spectrum (2006->2016 Growth, Standardized!)
cat("\n--- 2.3 Four-Technology Clean Energy Spectrum (Standardized 2006->2016 Growth, N=39) ---\n")
spec4 <- list(
  DistSolar = feols(z_d_DistSolar_asinh ~ z_NREL_Solar_CF + z_NREL_Wind_CF + z_Farm_Share_00 + z_Price_Elec_Res_06 + z_MassCultCon_06 + z_Ideology_06 + z_ClimateIRT_06, data = cs39, vcov = "HC1"),
  UtilSolar = feols(z_d_UtilSolar_asinh ~ z_NREL_Solar_CF + z_NREL_Wind_CF + z_Farm_Share_00 + z_Price_Elec_Res_06 + z_MassCultCon_06 + z_Ideology_06 + z_ClimateIRT_06, data = cs39, vcov = "HC1"),
  Wind      = feols(z_d_Wind_asinh      ~ z_NREL_Solar_CF + z_NREL_Wind_CF + z_Farm_Share_00 + z_Price_Elec_Res_06 + z_MassCultCon_06 + z_Ideology_06 + z_ClimateIRT_06, data = cs39, vcov = "HC1"),
  Ethanol   = feols(z_d_Ethanol_asinh   ~ z_NREL_Solar_CF + z_NREL_Wind_CF + z_Farm_Share_00 + z_Price_Elec_Res_06 + z_MassCultCon_06 + z_Ideology_06 + z_ClimateIRT_06, data = cs39, vcov = "HC1")
)
print(etable(spec4))
spec4_tbl <- imap_dfr(spec4, function(m, nm) {
  ct <- coeftable(m)
  tibble(tech = nm, term = rownames(ct), b = ct[,1], se = ct[,2], p = ct[,4], r2 = r2(m, "r2"))
})
write_csv(spec4_tbl, file.path(out_dir, "hunt8_p2_four_tech_spectrum.csv"))

# 2.4 Check Rooftop Solar Panel Price Elasticity cleanly (L1 price + F1 lead, with/without FL, OLS vs PPML)
cat("\n--- 2.4 Rooftop/Dist Solar Panel Check on Retail Electricity Price (L1 vs F1, 2006-2016 & Full, w/o FL) ---\n")
m_sol_p1 <- fepois(Solar_Res_pc_MMBtu ~ log_Price_Elec_Res_L1 + log_RealGDP_pc | State + CensusRegion^Year, data = filter(df, Year >= 2006), vcov = ~State)
m_sol_p2 <- fepois(Solar_Res_pc_MMBtu ~ log_Price_Elec_Res_L1 + log_Price_Elec_Res_F1 + log_RealGDP_pc | State + CensusRegion^Year, data = filter(df, Year >= 2006), vcov = ~State)
m_sol_p3 <- fepois(Solar_Res_pc_MMBtu ~ log_Price_Elec_Res_L1 + log_RealGDP_pc | State + CensusRegion^Year, data = filter(df, Year >= 2006, State != "FL"), vcov = ~State)
m_sol_p4 <- fepois(Solar_Dist_pc_MMBtu ~ log_Price_Elec_Res_L1 + log_RealGDP_pc | State + CensusRegion^Year, data = filter(df, Year >= 2006, State != "FL"), vcov = ~State)
m_sol_p5 <- feols(asinh_Solar_Res_pc ~ log_Price_Elec_Res_L1 + log_RealGDP_pc | State + CensusRegion^Year, data = filter(df, Year >= 2006, State != "FL"), vcov = ~State)
m_sol_p6 <- feols(asinh_Solar_Dist_pc ~ log_Price_Elec_Res_L1 + log_RealGDP_pc | State + CensusRegion^Year, data = filter(df, Year >= 2006, State != "FL"), vcov = ~State)
print(etable(m_sol_p1, m_sol_p2, m_sol_p3, m_sol_p4, m_sol_p5, m_sol_p6))

# ==============================================================================
# PART 3: DEEP DIVE 2 — ELISB MECHANISMS + SECTORAL PRICE ELASTICITY VS DIVISION BIAS
# ==============================================================================
cat("\n======================================================================\n")
cat("PART 3: DEEP DIVE 2 — ELISB MECHANISMS & SECTORAL DEMAND (LAGGED PRICE + IV CHECK)\n")
cat("======================================================================\n")

# 3.1 What DOES move ELISB? Test Dereg x Climate Policy (leakage!) and Generation Mix!
df_c48 <- filter(df, State != "AK")
m_el1 <- feols(NetElecImport_Share_ELISB ~ climate_irt_L1 * UtilityDereg + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df_c48, vcov = ~State)
m_el2 <- feols(NetElecImport_Share_ELISB ~ RPS_binding_L1 * UtilityDereg + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df_c48, vcov = ~State)
m_el3 <- feols(NetElecImport_Share_ELISB ~ environment_ghg_cap_21 + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = filter(df_c48, Year >= 2006), vcov = ~State)
m_el4 <- feols(NetElecImport_Share_ELISB ~ Gen_Coal_Share + Gen_Nuclear_Share + Gen_WindSolar_Share + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df_c48, vcov = ~State)
m_el5 <- feols(NetElecFlow_pc_MMBtu ~ climate_irt_L1 * UtilityDereg + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df_c48, vcov = ~State)
cat("--- 3.1 ELISB Leakage Interactions & Generation Mix Mechanisms ---\n")
print(etable(m_el1, m_el2, m_el3, m_el4, m_el5))

# 3.2 CRITICAL ECONOMETRIC CHECK: Division Bias vs Genuine Price Elasticity in Residential Electricity & Industrial Gas!
cat("\n--- 3.2 Residential Electricity Demand: Contemporaneous vs Lagged Prices vs Input-Cost IV + Efficiency Horse Race ---\n")
m_er_t0  <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
m_er_l1  <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_L1 + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
m_er_l2  <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_L2 + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
m_er_ld  <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_L1 + log_Price_Elec_Res_F1 + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
m_er_tr  <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_L1 + CDD_z + HDD_z + log_RealGDP_pc | State[Year] + Year, data = df, vcov = ~State)
m_er_hr  <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_L1 + EERS_target_L1 + w4_electric_decoupling_21_L1 + w_ee_21_L1 + climate_irt_L1 + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
# Input-cost IV: instrument log_Price_Elec_Res with log_Price_Gas_Elec & log_Price_Coal_Elec!
m_er_iv  <- feols(log_Elec_Res_pc ~ CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year | log_Price_Elec_Res ~ log_Price_Gas_Elec + log_Price_Coal_Elec, data = df, vcov = ~State)
print(etable(m_er_t0, m_er_l1, m_er_l2, m_er_ld, m_er_tr, m_er_hr, m_er_iv))
cat("IV First-stage F-stat (Elec_Res):", tryCatch(fitstat(m_er_iv, "ivf")$ivf1$stat, error = function(e) NA), "\n")

cat("\n--- 3.3 Industrial Natural Gas Demand: Contemporaneous vs Lagged Price + Efficiency Horse Race ---\n")
m_gi_t0 <- feols(log_Gas_Ind_pc ~ log_Price_Gas_Ind + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
m_gi_l1 <- feols(log_Gas_Ind_pc ~ log_Price_Gas_Ind_L1 + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
m_gi_l2 <- feols(log_Gas_Ind_pc ~ log_Price_Gas_Ind_L2 + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
m_gi_ld <- feols(log_Gas_Ind_pc ~ log_Price_Gas_Ind_L1 + log_Price_Gas_Ind_F1 + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
m_gi_tr <- feols(log_Gas_Ind_pc ~ log_Price_Gas_Ind_L1 + CDD_z + HDD_z + log_RealGDP_pc | State[Year] + Year, data = df, vcov = ~State)
print(etable(m_gi_t0, m_gi_l1, m_gi_l2, m_gi_ld, m_gi_tr))

# LOSO for lagged Residential Electricity Price (L1) on log_Elec_Res_pc
loso_er_l1 <- map_dfr(unique(df$State), function(s) {
  m <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_L1 + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = filter(df, State != s), vcov = ~State)
  ct <- coeftable(m)
  tibble(dropped = s, b = ct["log_Price_Elec_Res_L1", 1], p = ct["log_Price_Elec_Res_L1", 4])
})
cat("LOSO log_Price_Elec_Res_L1 -> log_Elec_Res_pc (RegYr): min_b =", round(min(loso_er_l1$b), 4),
    "| max_b =", round(max(loso_er_l1$b), 4), "| max_p =", signif(max(loso_er_l1$p), 4),
    "| worst =", loso_er_l1$dropped[which.max(loso_er_l1$p)], "\n")

# ==============================================================================
# PART 4: DEEP DIVE 3 — ETHANOL SHARE MYSTERY (MTBE CATCH-UP x REDMAP CHECK!)
# ==============================================================================
cat("\n======================================================================\n")
cat("PART 4: DEEP DIVE 3 — ETHANOL SHARE MYSTERY DIAGNOSTIC\n")
cat("======================================================================\n")

# Check whether UnifiedDem -> Ethanol_Share_MotorFuel is driven by 2004-2006 MTBE adopters catching up with RFS2!
m_eth1 <- feols(Ethanol_Share_MotorFuel ~ UnifiedDem + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
m_eth2 <- feols(Ethanol_Share_MotorFuel ~ UnifiedDem + Base_EthShare_05:i(Year) + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
m_eth3 <- feols(Ethanol_Share_MotorFuel ~ UnifiedDem_L1 + UnifiedDem_F1 + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
m_eth4 <- feols(Ethanol_Share_MotorFuel ~ UnifiedDem + log_RealGDP_pc | State + CensusRegion^Year, data = filter(df, Year <= 2009), vcov = ~State)
m_eth5 <- feols(Ethanol_Share_MotorFuel ~ UnifiedDem + log_RealGDP_pc | State + CensusRegion^Year, data = filter(df, Year >= 2010), vcov = ~State)
m_eth6 <- feols(Ethanol_Share_MotorFuel ~ Ideology + Base_EthShare_05:i(Year) + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
m_eth7 <- feols(Ethanol_Share_MotorFuel ~ Ideology_L1 + Ideology_F1 + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
print(etable(m_eth1, m_eth2, m_eth3, m_eth4, m_eth5, m_eth6, m_eth7, keep = c("UnifiedDem", "Ideology")))

# Also check WHICH states drove UnifiedDem -> Ethanol_Share_MotorFuel!
cat("\nEthanol_Share_MotorFuel mean by UnifiedDem in 2005 vs 2008 vs 2012 vs 2016:\n")
df %>%
  filter(Year %in% c(2002, 2005, 2008, 2010, 2012, 2016), !is.na(UnifiedDem)) %>%
  group_by(Year, UnifiedDem) %>%
  summarise(n = n(), mean_EthShare = mean(Ethanol_Share_MotorFuel), sd_EthShare = sd(Ethanol_Share_MotorFuel), .groups = "drop") %>%
  print(n = 20)

# ==============================================================================
# PART 5: DEEP DIVE 4 — TRANSPORT GASOLINE: GASTAX -> PRICE -> CONSUMPTION (IV & HORSE RACE)
# ==============================================================================
cat("\n======================================================================\n")
cat("PART 5: DEEP DIVE 4 — GAS TAX, MOTOR GAS PRICE, AND TRANSPORT CONSUMPTION\n")
cat("======================================================================\n")

# Check GasTax units & dynamics over time
cat("--- 5.1 GasTax & Price_MotorGas over time ---\n")
df %>%
  group_by(Year) %>%
  summarise(
    mean_GasTax = mean(GasTax, na.rm = TRUE), sd_GasTax = sd(GasTax, na.rm = TRUE),
    mean_PriceMG = mean(Price_MotorGas, na.rm = TRUE), mean_MG_pc = mean(MotorGas_pc_MMBtu, na.rm = TRUE),
    .groups = "drop"
  ) %>% print(n = 20)

# First-stage: Does GasTax pass through into Price_MotorGas?
# Note: Price_MotorGas is in $/MMBtu (~19 $/MMBtu; 1 gal gasoline = 0.120 MMBtu, so $1/gal = $8.33/MMBtu!)
m_gt_fs1 <- feols(Price_MotorGas ~ GasTax + log_RealGDP_pc + CDD_z + HDD_z | State + Year, data = df, vcov = ~State)
m_gt_fs2 <- feols(Price_MotorGas ~ GasTax + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, data = df, vcov = ~State)
m_gt_fs3 <- feols(log_Price_MotorGas ~ GasTax + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, data = df, vcov = ~State)
m_gt_rf1 <- feols(log_MotorGas_pc ~ GasTax + log_RealGDP_pc + CDD_z + HDD_z | State + Year, data = df, vcov = ~State)
m_gt_rf2 <- feols(log_MotorGas_pc ~ GasTax + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, data = df, vcov = ~State)
m_gt_rf3 <- feols(log_MotorGas_pc ~ GasTax + log_RealGDP_pc + CDD_z + HDD_z | State[Year] + Year, data = df, vcov = ~State)
m_gt_noND <- feols(log_MotorGas_pc ~ GasTax + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, data = filter(df, !State %in% c("ND", "AK")), vcov = ~State)
m_gt_noCtrl <- feols(log_MotorGas_pc ~ GasTax | State + CensusRegion^Year, data = df, vcov = ~State)
m_gt_lead <- feols(log_MotorGas_pc ~ GasTax_L1 + GasTax + GasTax_F1 + GasTax_F2 + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, data = df, vcov = ~State)
m_gt_hr <- feols(log_MotorGas_pc ~ GasTax + environment_ca_car_emissions_standards_21 + w_complete_streets_21 + climate_irt + Ideology + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, data = df, vcov = ~State)
m_gt_iv <- feols(log_MotorGas_pc ~ log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year | log_Price_MotorGas ~ GasTax, data = df, vcov = ~State)

cat("\n--- 5.2 First Stage (GasTax -> Price_MotorGas) & Reduced Form + Horse Race + 2SLS IV ---\n")
print(etable(m_gt_fs1, m_gt_fs2, m_gt_fs3, m_gt_rf1, m_gt_rf2, m_gt_rf3, m_gt_noND, m_gt_noCtrl))
print(etable(m_gt_lead, m_gt_hr, m_gt_iv))
cat("GasTax IV First-Stage F-stat:", tryCatch(fitstat(m_gt_iv, "ivf")$ivf1$stat, error = function(e) NA), "\n")

# Check Price_MotorGas (lagged L1 to rule out division bias!) on log_MotorGas_pc
m_mp_l1 <- feols(log_MotorGas_pc ~ log_Price_MotorGas_L1 + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, data = df, vcov = ~State)
m_mp_l2 <- feols(log_MotorGas_pc ~ log_Price_MotorGas_L2 + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, data = df, vcov = ~State)
m_mp_hr <- feols(log_MotorGas_pc ~ log_Price_MotorGas_L1 + GasTax + environment_ca_car_emissions_standards_21 + w_complete_streets_21 + climate_irt + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, data = df, vcov = ~State)
cat("\n--- 5.3 Lagged MotorGas Price & Policy Horse Race ---\n")
print(etable(m_mp_l1, m_mp_l2, m_mp_hr))

# Save compact Phase 2 summary table of key verified models
p2_summary <- bind_rows(
  tibble(domain = "D1_Solar_DiffSlopes", model = stack_tbl$model, term = stack_tbl$term, b = stack_tbl$b, se = stack_tbl$se, p = stack_tbl$p),
  tibble(domain = "D2_ResElec_L1", model = "RegYr", term = "log_Price_Elec_Res_L1",
         b = coef(m_er_l1)["log_Price_Elec_Res_L1"], se = se(m_er_l1)["log_Price_Elec_Res_L1"], p = pvalue(m_er_l1)["log_Price_Elec_Res_L1"]),
  tibble(domain = "D2_ResElec_IV", model = "RegYr_IV", term = "fit_log_Price_Elec_Res",
         b = coef(m_er_iv)["fit_log_Price_Elec_Res"], se = se(m_er_iv)["fit_log_Price_Elec_Res"], p = pvalue(m_er_iv)["fit_log_Price_Elec_Res"]),
  tibble(domain = "D4_GasTax_FS", model = "RegYr", term = "GasTax_to_PriceMG",
         b = coef(m_gt_fs2)["GasTax"], se = se(m_gt_fs2)["GasTax"], p = pvalue(m_gt_fs2)["GasTax"]),
  tibble(domain = "D4_GasTax_RF", model = "RegYr", term = "GasTax_to_logMGpc",
         b = coef(m_gt_rf2)["GasTax"], se = se(m_gt_rf2)["GasTax"], p = pvalue(m_gt_rf2)["GasTax"]),
  tibble(domain = "D4_GasTax_IV", model = "RegYr_IV", term = "fit_log_Price_MotorGas",
         b = coef(m_gt_iv)["fit_log_Price_MotorGas"], se = se(m_gt_iv)["fit_log_Price_MotorGas"], p = pvalue(m_gt_iv)["fit_log_Price_MotorGas"])
)
write_csv(p2_summary, file.path(out_dir, "hunt8_p2_deepdive_summary.csv"))

cat("\n=== PHASE 2 DEEP DIVE COMPLETE ===\n")
