suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

# ==============================================================================
# STRICT State + Year Fixed Effects Audit (NO State[Year], NO Region^Year, NO State^Year)
# Tests the unified "Costless Because Barely Binding" thesis cleanly under
# conventional two-way fixed effects (| State + Year, vcov = ~State).
# ==============================================================================

d <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds")
out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/outputs"

# Construct clean lagged/lead variables and statutory measures
d <- d %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    RetailSales_MWh = ElecRetailCons_BBtu * 293.07107,
    WS_of_Retail_pct = 100 * Gen_WindSolar_MWh / RetailSales_MWh,
    NonHydroRenew_of_Retail_pct = 100 * (Gen_AllRenew_MWh - Gen_Hydro_MWh) / RetailSales_MWh,
    AllRenew_of_Retail_pct = 100 * Gen_AllRenew_MWh / RetailSales_MWh,
    Retail2000_MWh = RetailSales_MWh[Year == 2000][1],
    WindPot_Multiple = (NREL_Wind_CapMW * NREL_Wind_MeanCF * 8760) / Retail2000_MWh,
    VeryConstrained = as.integer(!is.na(WindPot_Multiple) & WindPot_Multiple < 1.0),

    # Statutory gas tax cumulative positive hikes (real >= 0.01/gal)
    d_GasTax = GasTax - lag(GasTax, 1),
    stat_hike = ifelse(!is.na(d_GasTax) & d_GasTax >= 0.01, d_GasTax, 0),
    cum_stat_hike = cumsum(stat_hike),
    cum_stat_hike_L1 = lag(cum_stat_hike, 1),
    GasTax_L1 = lag(GasTax, 1),
    GasTax_F2 = lead(GasTax, 2),

    # Cumulative EERS statutory savings target
    cum_EERS = cumsum(replace_na(EERS_target, 0)),
    cum_EERS_L1 = lag(cum_EERS, 1),
    cum_EERS_F2 = lead(cum_EERS, 2),
    EERS_L1 = lag(EERS_target, 1),
    EERS_F2 = lead(EERS_target, 2),
    EERS_any = as.integer(!is.na(EERS_target) & EERS_target > 0),
    EERS_first_yr = ifelse(any(EERS_any == 1), min(Year[EERS_any == 1]), 0L),

    # RPS lags/leads
    RPS_L1 = lag(RPS_binding, 1),
    RPS_F2 = lead(RPS_binding, 2),
    RPS_any = as.integer(!is.na(RPS_binding) & RPS_binding > 0),
    RPS_first_yr = ifelse(any(RPS_any == 1), min(Year[RPS_any == 1]), 0L),

    # Climate IRT lags/leads
    IRT_L1 = lag(climate_irt, 1),
    IRT_F2 = lead(climate_irt, 2),

    # Electricity prices
    log_P_Res = log(Price_Elec_Res),
    log_P_Ind = log(Price_Elec_Ind),
    log_P_All = log(Price_Elec_All),
    log_P_Res_L1 = lag(log_P_Res, 1),
    log_P_Res_F1 = lead(log_P_Res, 1),
    log_P_Ind_L1 = lag(log_P_Ind, 1),

    # Outcomes (pre-COVID 1998-2019 primary)
    log_EPC = log(EmissionsPerCapita_tCO2),
    log_ElecCO2 = log(pmax(Elec_CO2_pc, 0.01)),
    log_NonElecCO2 = log(pmax(NonElec_CO2_pc, 0.01)),
    log_ElecCI = log(pmax(Elec_CarbonIntensity_t_per_MWh, 0.001)),
    log_MotorGas = log(MotorGas_pc_MMBtu),
    log_ElecResPC = log(Elec_Res_pc_MMBtu),
    log_ElecIndPC = log(Elec_Ind_pc_MMBtu),
    log_RetailPC = log(ElecRetailCons_BBtu / Pop_Thousands),
    log_RGDPpc = log(RealGDPPerCapita_2012USD),
    log_JobsPC = log(JobsPerCapita),
    log_WagesPW = log(WagesPerWorker),
    log_CompPJ = log(Comp_PerJob_USD),
    log_EmpMfg = log(Emp_Manufacturing_Share)
  ) %>%
  ungroup()

d19 <- d %>% filter(Year >= 1999, Year <= 2019)
sd_rps <- sd(d19$RPS_binding, na.rm = TRUE)
sd_irt <- sd(d19$climate_irt, na.rm = TRUE)
sd_eers <- sd(d19$EERS_target, na.rm = TRUE)
sd_pres <- sd(d19$log_P_Res, na.rm = TRUE)
sd_gastax <- sd(d19$GasTax, na.rm = TRUE)

cat(sprintf("SDs (1999-2019): RPS=%.2f pp | IRT=%.3f | EERS=%.3f | log_P_Res=%.3f | GasTax=%.3f $/gal\n",
            sd_rps, sd_irt, sd_eers, sd_pres, sd_gastax))

# Helper for strict State + Year TWFE with optional Lead-2 check and TOST bound
run_twfe <- function(data, dv, xvar, x_scale = 1, f2var = NULL, label = "") {
  sub <- data %>% filter(!is.na(.data[[dv]]), !is.na(.data[[xvar]]))
  m <- feols(as.formula(paste0(dv, " ~ I(", xvar, "/", x_scale, ") | State + Year")),
             data = sub, vcov = ~State)
  ct <- coeftable(m)
  est <- unname(ct[1, 1]); se <- unname(ct[1, 2]); tval <- unname(ct[1, 3]); pval <- unname(ct[1, 4])
  # 90% CI for alpha = 0.05 TOST equivalence bound
  df_t <- degrees_freedom(m, "t")
  crit90 <- qt(0.95, df = df_t)
  tost_bound <- max(abs(est - crit90 * se), abs(est + crit90 * se))

  # Holdout A (10 unseen states)
  sub_ho <- sub %>% filter(holdout_state == TRUE)
  m_ho <- tryCatch(feols(as.formula(paste0(dv, " ~ I(", xvar, "/", x_scale, ") | State + Year")),
                         data = sub_ho, vcov = ~State), error = function(e) NULL)
  est_ho <- if (!is.null(m_ho)) unname(coeftable(m_ho)[1, 1]) else NA_real_
  p_ho   <- if (!is.null(m_ho)) unname(coeftable(m_ho)[1, 4]) else NA_real_

  # Joint Lead-2 pre-trend test
  est_l1_j <- NA_real_; p_l1_j <- NA_real_; est_f2 <- NA_real_; p_f2 <- NA_real_
  if (!is.null(f2var)) {
    sub_j <- sub %>% filter(!is.na(.data[[f2var]]))
    m_j <- tryCatch(feols(as.formula(paste0(dv, " ~ I(", xvar, "/", x_scale, ") + I(", f2var, "/", x_scale, ") | State + Year")),
                          data = sub_j, vcov = ~State), error = function(e) NULL)
    if (!is.null(m_j) && nrow(coeftable(m_j)) >= 2) {
      ctj <- coeftable(m_j)
      est_l1_j <- unname(ctj[1, 1]); p_l1_j <- unname(ctj[1, 4])
      est_f2   <- unname(ctj[2, 1]); p_f2   <- unname(ctj[2, 4])
    }
  }

  tibble(
    block = label, outcome = dv, predictor = xvar, N = nobs(m),
    est = est, se = se, t = tval, p = pval, tost_90 = tost_bound,
    hoA_est = est_ho, hoA_p = p_ho,
    joint_L1 = est_l1_j, joint_L1_p = p_l1_j,
    lead2_est = est_f2, lead2_p = p_f2
  )
}

# ==============================================================================
# BLOCK 1: ALL 23 B&W POLICIES UNDER STRICT State + Year FE (1999-2019)
# ==============================================================================
cat("\n=================================================================\n")
cat("BLOCK 1: ALL 23 B&W POLICIES — STRICT | State + Year (1999-2019)\n")
cat("=================================================================\n")

pol_cols <- c(
  "w_gg_rr_21", "w_low_income_ee_21", "w_ghg_targets_21", "w_ee_21",
  "w4_environment_state_rps_21", "x_eers", "x_rps_targets_bindingonly",
  "environment_ca_car_emissions_standards_21", "community_solar",
  "climate_action_plan_21", "environment_publicbenefit_funds_21",
  "w4_electric_decoupling_21", "environment_ghg_cap_21", "fgd_21",
  "w4_gas_decoupling_21", "pace_21", "public_building_standards",
  "w_complete_streets_21", "netmeter_yearadopted_21", "w_mgpo_21",
  "w_environment_solar_taxcredit_21", "ghg_standards_21", "z_gasoline_tax"
)

pol_res <- map_dfr(pol_cols, function(p) {
  sub <- d %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(x_raw = .data[[p]], x_L1 = lag(x_raw, 1), x_F2 = lead(x_raw, 2)) %>%
    ungroup() %>%
    filter(Year >= 1999, Year <= 2019)
  sx <- sd(sub$x_raw, na.rm = TRUE)
  if (is.na(sx) || sx == 0) return(NULL)
  sub <- sub %>% mutate(xz = x_raw / sx, xz_L1 = x_L1 / sx, xz_F2 = x_F2 / sx)

  m_irt  <- tryCatch(feols(climate_irt ~ xz | Year, data = sub, vcov = ~State), error = function(e) NULL)
  m_cult <- tryCatch(feols(xz ~ I(-Base_MassCultCon) | Year, data = sub, vcov = ~State), error = function(e) NULL)

  r_epc <- run_twfe(sub, "log_EPC", "xz_L1", 1, "xz_F2", "pol")
  r_elc <- run_twfe(sub, "log_ElecCO2", "xz_L1", 1, "xz_F2", "pol")
  r_nel <- run_twfe(sub, "log_NonElecCO2", "xz_L1", 1, "xz_F2", "pol")
  r_gas <- run_twfe(sub, "log_MotorGas", "xz_L1", 1, "xz_F2", "pol")
  r_res <- run_twfe(sub, "log_ElecResPC", "xz_L1", 1, "xz_F2", "pol")
  r_prs <- run_twfe(sub, "log_P_Res", "xz_L1", 1, "xz_F2", "pol")
  r_pin <- run_twfe(sub, "log_P_Ind", "xz_L1", 1, "xz_F2", "pol")
  r_ws  <- run_twfe(sub, "WS_of_Retail_pct", "xz_L1", 1, "xz_F2", "pol")

  tibble(
    policy = p,
    cor_irt = ifelse(is.null(m_irt), NA, unname(coef(m_irt)[1])),
    lib_cult = ifelse(is.null(m_cult), NA, unname(coef(m_cult)[1])),
    epc = r_epc$est, epc_p = r_epc$p, epc_F2p = r_epc$lead2_p,
    elc = r_elc$est, elc_p = r_elc$p, elc_F2p = r_elc$lead2_p,
    nel = r_nel$est, nel_p = r_nel$p,
    gas = r_gas$est, gas_p = r_gas$p,
    eres = r_res$est, eres_p = r_res$p,
    p_res = r_prs$est, p_res_p = r_prs$p, p_res_F2p = r_prs$lead2_p,
    p_ind = r_pin$est, p_ind_p = r_pin$p,
    ws_ret = r_ws$est, ws_ret_p = r_ws$p
  )
})

write_csv(pol_res, file.path(out_dir, "strict_twfe_01_23policies.csv"))
pol_res %>%
  arrange(desc(cor_irt)) %>%
  mutate(across(where(is.numeric), ~round(.x, 3))) %>%
  select(policy, cor_irt, epc, epc_p, elc, elc_p, elc_F2p, gas, gas_p, eres, eres_p, p_res, p_res_p, ws_ret, ws_ret_p) %>%
  print(n = 25, width = 200)

non_gas <- pol_res %>% filter(policy != "z_gasoline_tax")
cat("\nSTRICT State+Year Summary across 22 non-gas-tax policies (1999-2019):\n")
cat("  Sig negative on log_EPC (p<0.05):", sum(non_gas$epc_p < 0.05 & non_gas$epc < 0, na.rm=TRUE), "/ 22 | median =", round(median(non_gas$epc, na.rm=TRUE), 4), "\n")
cat("  Sig negative on log_ElecCO2 (p<0.05):", sum(non_gas$elc_p < 0.05 & non_gas$elc < 0, na.rm=TRUE), "/ 22 | median =", round(median(non_gas$elc, na.rm=TRUE), 4), "\n")
cat("  Sig negative on log_NonElecCO2 (p<0.05):", sum(non_gas$nel_p < 0.05 & non_gas$nel < 0, na.rm=TRUE), "/ 22 | median =", round(median(non_gas$nel, na.rm=TRUE), 4), "\n")
cat("  Sig positive on log_P_Res (p<0.05):", sum(non_gas$p_res_p < 0.05 & non_gas$p_res > 0, na.rm=TRUE), "/ 22 | median =", round(median(non_gas$p_res, na.rm=TRUE), 4), "\n")
cat("  Sig positive on WS_of_Retail_pct (p<0.05):", sum(non_gas$ws_ret_p < 0.05 & non_gas$ws_ret > 0, na.rm=TRUE), "/ 22 | median =", round(median(non_gas$ws_ret, na.rm=TRUE), 3), "pp\n")
cat("  cor(cor_irt, epc) =", round(cor(pol_res$cor_irt, pol_res$epc, use="complete.obs"), 3),
    "| cor(cor_irt, p_res) =", round(cor(pol_res$cor_irt, pol_res$p_res, use="complete.obs"), 3), "\n")

# ==============================================================================
# BLOCK 2: ECONOMIC & HOUSEHOLD-BILL EQUIVALENCE BOUNDS (STRICT | State + Year)
# ==============================================================================
cat("\n=================================================================\n")
cat("BLOCK 2: MACRO & ELECTRICITY PRICE BOUNDS — STRICT | State + Year\n")
cat("=================================================================\n")

d_macro <- d %>% filter(Year >= 1999, Year <= 2019)
d_macro_nond <- d_macro %>% filter(State != "ND")

macro_outcomes <- c("log_RGDPpc", "log_JobsPC", "log_WagesPW", "log_CompPJ", "log_P_Res", "log_P_Ind", "log_P_All", "log_EmpMfg")
res_macro <- bind_rows(
  map_dfr(macro_outcomes, ~run_twfe(d_macro_nond, .x, "RPS_L1", sd_rps, "RPS_F2", "RPS_NoND49")),
  map_dfr(macro_outcomes, ~run_twfe(d_macro_nond, .x, "IRT_L1", sd_irt, "IRT_F2", "IRT_NoND49")),
  map_dfr(c("log_RGDPpc", "log_JobsPC", "log_P_Res", "log_P_Ind"), ~run_twfe(d_macro, .x, "RPS_L1", sd_rps, "RPS_F2", "RPS_Full50")),
  map_dfr(c("log_RGDPpc", "log_JobsPC", "log_P_Res", "log_P_Ind"), ~run_twfe(d_macro, .x, "IRT_L1", sd_irt, "IRT_F2", "IRT_Full50"))
)
write_csv(res_macro, file.path(out_dir, "strict_twfe_02_macro_prices.csv"))
res_macro %>%
  mutate(across(where(is.numeric), ~round(.x, 4))) %>%
  select(block, outcome, est, se, p, tost_90, hoA_est, hoA_p, lead2_est, lead2_p) %>%
  print(n = 30, width = 180)

# ==============================================================================
# BLOCK 3: PRICES VS MANDATES UNDER STRICT | State + Year (1999-2019)
# ==============================================================================
cat("\n=================================================================\n")
cat("BLOCK 3: PRICES VS MANDATES — STRICT | State + Year (1999-2019)\n")
cat("=================================================================\n")

res_pvm <- bind_rows(
  # Transport: Motor Gasoline
  run_twfe(d19, "log_MotorGas", "GasTax_L1", 1, "GasTax_F2", "Gas_$/gal"),
  run_twfe(d19, "log_MotorGas", "cum_stat_hike_L1", 1, NULL, "Gas_StatHike_$/gal"),
  run_twfe(d19, "log_MotorGas", "IRT_L1", sd_irt, "IRT_F2", "Gas_IRT_1SD"),
  # Residential Electricity
  run_twfe(d19, "log_ElecResPC", "log_P_Res_L1", sd_pres, "log_P_Res_F1", "ElecRes_Price_1SD"),
  run_twfe(d19, "log_ElecResPC", "log_P_Res_L1", 1, "log_P_Res_F1", "ElecRes_Price_Elast"),
  run_twfe(d19, "log_ElecResPC", "EERS_L1", sd_eers, "EERS_F2", "ElecRes_EERS_1SD"),
  run_twfe(d19, "log_ElecResPC", "cum_EERS_L1", 10, "cum_EERS_F2", "ElecRes_CumEERS_10pp"),
  run_twfe(d19, "log_RetailPC",  "cum_EERS_L1", 10, "cum_EERS_F2", "Retail_CumEERS_10pp"),
  run_twfe(d19, "log_ElecResPC", "RPS_L1", sd_rps, "RPS_F2", "ElecRes_RPS_1SD"),
  run_twfe(d19, "log_ElecResPC", "IRT_L1", sd_irt, "IRT_F2", "ElecRes_IRT_1SD")
)
write_csv(res_pvm, file.path(out_dir, "strict_twfe_03_prices_vs_mandates.csv"))
res_pvm %>%
  mutate(across(where(is.numeric), ~round(.x, 4))) %>%
  select(block, outcome, est, se, t, p, tost_90, hoA_est, hoA_p, lead2_est, lead2_p) %>%
  print(n = 20, width = 180)

# Cross-sector Industrial Price IV under STRICT | State + Year
m_iv <- feols(log_ElecResPC ~ 1 | State + Year | log_P_Res_L1 ~ log_P_Ind_L1, data = d19, vcov = ~State)
cat(sprintf("Strict State+Year IV (log_P_Ind_L1 -> log_P_Res_L1 -> log_ElecResPC): est=%.4f (SE=%.4f, p=%.4f, F=%.1f)\n",
            coef(m_iv)[1], se(m_iv)[1], pvalue(m_iv)[1], fitstat(m_iv, "ivf")[[1]]$stat))

# ==============================================================================
# BLOCK 4: RPS IN RESOURCE-CONSTRAINED VS ABUNDANT STATES (STRICT | State + Year)
# ==============================================================================
cat("\n=================================================================\n")
cat("BLOCK 4: RPS (PER 10 PP) IN CONSTRAINED VS ABUNDANT — STRICT | State + Year\n")
cat("=================================================================\n")

d48 <- d19 %>% filter(!is.na(WindPot_Multiple))
rps_outcomes <- c("WS_of_Retail_pct", "Gen_Wind_Share", "Gen_Solar_Share",
                  "NetElecImport_Share_ELISB", "log_P_Res", "log_P_Ind", "log_ElecCO2", "log_EPC")
res_rps_split <- bind_rows(
  map_dfr(rps_outcomes, ~run_twfe(d48, .x, "RPS_L1", 10, "RPS_F2", "All48")),
  map_dfr(rps_outcomes, ~run_twfe(d48 %>% filter(VeryConstrained == 0), .x, "RPS_L1", 10, "RPS_F2", "Abundant42")),
  map_dfr(rps_outcomes, ~run_twfe(d48 %>% filter(VeryConstrained == 1), .x, "RPS_L1", 10, "RPS_F2", "Constrained6"))
)
write_csv(res_rps_split, file.path(out_dir, "strict_twfe_04_rps_constrained.csv"))
res_rps_split %>%
  mutate(across(where(is.numeric), ~round(.x, 4))) %>%
  select(block, outcome, N, est, se, p, lead2_est, lead2_p) %>%
  print(n = 30, width = 160)

# ==============================================================================
# BLOCK 5: EERS REGULATED VS DEREGULATED INDUSTRIAL RATE CARVE-OUT (STRICT | State + Year)
# ==============================================================================
cat("\n=================================================================\n")
cat("BLOCK 5: EERS REGULATED VS DEREGULATED — STRICT | State + Year (2000-2019)\n")
cat("=================================================================\n")
d_eers <- d %>% filter(Year >= 2000, Year <= 2019)
res_eers_reg <- bind_rows(
  map_dfr(c("log_P_Ind", "log_P_Res", "log_Elec_ResInd_Ratio", "log_RetailPC", "log_ElecResPC", "log_ElecIndPC"),
          ~run_twfe(d_eers %>% filter(EverDeregulated == 0), .x, "EERS_any", 1, NULL, "Regulated_EERSany")),
  map_dfr(c("log_P_Ind", "log_P_Res", "log_Elec_ResInd_Ratio", "log_RetailPC", "log_ElecResPC", "log_ElecIndPC"),
          ~run_twfe(d_eers %>% filter(EverDeregulated == 1), .x, "EERS_any", 1, NULL, "Deregulated_EERSany")),
  map_dfr(c("log_P_Ind", "log_P_Res", "log_Elec_ResInd_Ratio", "log_RetailPC"),
          ~run_twfe(d_eers %>% filter(EverDeregulated == 0), .x, "EERS_L1", 1, "EERS_F2", "Regulated_EERS_L1")),
  map_dfr(c("log_P_Ind", "log_P_Res", "log_Elec_ResInd_Ratio", "log_RetailPC"),
          ~run_twfe(d_eers %>% filter(EverDeregulated == 1), .x, "EERS_L1", 1, "EERS_F2", "Deregulated_EERS_L1"))
)
write_csv(res_eers_reg, file.path(out_dir, "strict_twfe_05_eers_regulated.csv"))
res_eers_reg %>%
  mutate(across(where(is.numeric), ~round(.x, 4))) %>%
  select(block, outcome, N, est, se, p, hoA_est, hoA_p, lead2_est, lead2_p) %>%
  print(n = 25, width = 160)

# sunab event study for EERS adoption in Regulated states under STRICT | State + Year
m_eers_sa_ind <- feols(log_P_Ind ~ sunab(EERS_first_yr, Year) | State + Year,
                       data = d_eers %>% filter(EverDeregulated == 0), vcov = ~State)
m_eers_sa_rat <- feols(log_Elec_ResInd_Ratio ~ sunab(EERS_first_yr, Year) | State + Year,
                       data = d_eers %>% filter(EverDeregulated == 0), vcov = ~State)
m_eers_sa_ret <- feols(log_RetailPC ~ sunab(EERS_first_yr, Year) | State + Year,
                       data = d_eers %>% filter(EverDeregulated == 0), vcov = ~State)
cat("\nStrict State+Year sunab ATT (EERS adoption in Regulated PUC states):\n")
cat(sprintf("  log_P_Ind:             ATT = %+.4f (SE=%.4f, p=%.4f)\n",
            summary(m_eers_sa_ind, agg = "att")$coeftable[1,1],
            summary(m_eers_sa_ind, agg = "att")$coeftable[1,2],
            summary(m_eers_sa_ind, agg = "att")$coeftable[1,4]))
cat(sprintf("  log_Elec_ResInd_Ratio: ATT = %+.4f (SE=%.4f, p=%.4f)\n",
            summary(m_eers_sa_rat, agg = "att")$coeftable[1,1],
            summary(m_eers_sa_rat, agg = "att")$coeftable[1,2],
            summary(m_eers_sa_rat, agg = "att")$coeftable[1,4]))
cat(sprintf("  log_RetailPC:          ATT = %+.4f (SE=%.4f, p=%.4f)\n",
            summary(m_eers_sa_ret, agg = "att")$coeftable[1,1],
            summary(m_eers_sa_ret, agg = "att")$coeftable[1,2],
            summary(m_eers_sa_ret, agg = "att")$coeftable[1,4]))

# ==============================================================================
# BLOCK 6: CHECK 1990-1998 HISTORICAL MANDATE BASE (SANITY CHECK ON AWH_05!)
# ==============================================================================
cat("\n=================================================================\n")
cat("BLOCK 6: SANITY CHECK ON 1990-1998 MANDATE COUNTS (AWH_05)\n")
cat("=================================================================\n")
hist_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/redteam_r2_c3a_02_four_regimes.csv"
if (file.exists(hist_path)) {
  cat("Reading saved historical four-regime table from Red-Team R2:\n")
  read_csv(hist_path, show_col_types = FALSE) %>% print(n = 30, width = 160)
}
# Also inspect policies_updated.csv directly if present in data_cache or raw archives
raw_pol_files <- list.files("/Users/bohrnsen/Documents/GitHub/thesis", pattern = "policies_updated", recursive = TRUE, full.names = TRUE)
cat("Found policies_updated files:", paste(raw_pol_files, collapse=", "), "\n")
