#!/usr/bin/env Rscript
# ==============================================================================
# HOSTILE REVIEWER 2 — KILL-TEST BRANCH C1: MODULE 4B (sensemakr) + FORENSICS
# Runs:
#   - Module 4B: sensemakr OVB sensitivity (OLS & Clustered RV_q=1, RV_qa)
#   - Forensic 1: Oregon (OR) Deregulation Coding Check (EverDereg_ISO vs EverDeregulated)
#   - Forensic 2: C1b State[Year]+RegYr Leads/Lags, Pooled xDereg w/ RegxDeregxYr, CapTrade Switches
#   - Forensic 3: Exact B&W (2023) 3climatepolicy_analysis.R dvs2 audit (50 states+DC, 2000-2020)
#   - Forensic 4: B&W Posterior Draws Within-TWFE Signal-to-Noise / Reliability Audit
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999, width = 160)
setFixest_notes(FALSE)

data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
out_dir   <- "awh/outputs"

raw <- readRDS(file.path(data_root, "master_panel.rds"))
iso_rto_majority <- c(
  "CT","MA","ME","NH","RI","VT","NY","DE","MD","NJ","OH","PA","VA","WV",
  "TX","CA","IA","IL","IN","MI","MN","MO","ND","WI","AR","LA","MS","KS","NE","OK","SD"
)

st_geo <- raw %>%
  distinct(State, NREL_Wind_MeanCF, NREL_Solar_MeanCF, PctUrban_2010, Base_Ideology) %>%
  mutate(
    WindCF_z_all   = as.numeric(scale(NREL_Wind_MeanCF)),
    SolarCF_z_all  = as.numeric(scale(NREL_Solar_MeanCF)),
    Urban_z_all    = as.numeric(scale(PctUrban_2010)),
    BaseIdeo_z_all = as.numeric(scale(Base_Ideology))
  )

panel <- raw %>%
  left_join(st_geo %>% select(State, ends_with("_z_all")), by = "State") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    log_Elec_CO2_pc       = log(Elec_CO2_pc),
    log_RGDP_pc           = log(RealGDPPerCapita_2012USD),
    RetailSales_MWh       = ElecRetailCons_BBtu * (1000 / 3.4121416),
    comp1_log_CO2_per_MWh = log(Elec_CO2_mt / Gen_Total_MWh),
    comp2_log_GenToSales  = log(Gen_Total_MWh / RetailSales_MWh),
    comp3_log_Sales_pc    = log(RetailSales_MWh / (Pop_Thousands * 1e3)),
    ISO_RTO_Maj           = as.integer(State %in% iso_rto_majority),
    EverDereg_ISO         = as.integer(EverDeregulated == 1 & ISO_RTO_Maj == 1),
    ghg_cap_lag1          = lag(environment_ghg_cap_21, 1),
    log_FossilProd        = log1p(pmax(FossilProd_pc_MMBtu, 0)),
    asinh_WindSolar_Share = asinh(Gen_WindSolar_Share),
    Gen_WindSolar_Share_pos = pmax(Gen_WindSolar_Share, 0)
  ) %>%
  ungroup()

ext_coef <- function(m, trm) {
  if (is.null(m)) return(tibble(Est = NA_real_, SE = NA_real_, p = NA_real_, N = NA_integer_))
  ct <- coeftable(m)
  if (!(trm %in% rownames(ct))) return(tibble(Est = NA_real_, SE = NA_real_, p = NA_real_, N = as.integer(nobs(m))))
  tibble(Est = ct[trm, 1], SE = ct[trm, 2], p = ct[trm, 4], N = as.integer(nobs(m)))
}

# ==============================================================================
# MODULE 4B: sensemakr OMITTED VARIABLE SENSITIVITY
# ==============================================================================
cat("================================================================================\n")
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

  fe_rhs <- paste(fe_terms, collapse = " + ")
  all_x <- unique(c(trt, ctrls, bench_vars))
  fml_lm <- as.formula(paste0(dv, " ~ ", paste(all_x, collapse = " + "), " + ", fe_rhs))
  m_lm <- if (wt) lm(fml_lm, data = d_use, weights = Pop_Thousands) else lm(fml_lm, data = d_use)

  fe_fixest <- paste(gsub("factor\\(([^)]+)\\)", "\\1", gsub("factor\\(State\\):Year", "State[Year]", fe_terms)), collapse = " + ")
  # Fix State + Year + State[Year] syntax cleanly
  if (any(grepl("State\\):Year", fe_terms))) {
    fe_fixest <- "State[Year] + Year"
  }
  fml_fe <- as.formula(paste0(dv, " ~ ", paste(all_x, collapse = " + "), " | ", fe_fixest))
  m_fe <- if (wt) feols(fml_fe, data = d_use, weights = ~Pop_Thousands, vcov = ~State) else feols(fml_fe, data = d_use, vcov = ~State)
  ct_fe <- coeftable(m_fe)
  t_clust  <- ct_fe[trt, 3]
  df_clust <- degrees_freedom(m_fe, "t")
  p_clust  <- ct_fe[trt, 4]

  sm <- sensemakr(model = m_lm, treatment = trt, benchmark_covariates = bench_vars, kd = 1, alpha = 0.05)
  st_stats <- sm$sensitivity_stats
  b_tbl <- sm$bounds %>% filter(grepl("^1x ", bound_label))

  rv_q1_clust <- robustness_value(t_statistic = t_clust, dof = df_clust, q = 1, alpha = 1)
  rv_qa_clust <- robustness_value(t_statistic = t_clust, dof = df_clust, q = 1, alpha = 0.05)

  tibble(
    Label = label, N = nrow(d_use), Treatment = trt,
    Est = ct_fe[trt, 1], SE_Clust = ct_fe[trt, 2], t_Clust = t_clust, p_Clust = p_clust,
    R2yd_x_OLS  = st_stats$r2yd.x,
    RV_q1_OLS   = st_stats$rv_q,
    RV_qa_OLS   = st_stats$rv_qa,
    RV_q1_Clust = as.numeric(rv_q1_clust),
    RV_qa_Clust = as.numeric(rv_qa_clust),
    Bench1 = b_tbl$bound_label[1], B1_R2dz = b_tbl$r2dz.x[1], B1_R2yz = b_tbl$r2yz.dx[1], B1_AdjEst = b_tbl$adjusted_estimate[1],
    Bench2 = ifelse(nrow(b_tbl) >= 2, b_tbl$bound_label[2], NA_character_),
    B2_R2dz = ifelse(nrow(b_tbl) >= 2, b_tbl$r2dz.x[2], NA_real_),
    B2_R2yz = ifelse(nrow(b_tbl) >= 2, b_tbl$r2yz.dx[2], NA_real_),
    B2_AdjEst = ifelse(nrow(b_tbl) >= 2, b_tbl$adjusted_estimate[2], NA_real_),
    Bench3 = ifelse(nrow(b_tbl) >= 3, b_tbl$bound_label[3], NA_character_),
    B3_R2dz = ifelse(nrow(b_tbl) >= 3, b_tbl$r2dz.x[3], NA_real_),
    B3_R2yz = ifelse(nrow(b_tbl) >= 3, b_tbl$r2yz.dx[3], NA_real_),
    B3_AdjEst = ifelse(nrow(b_tbl) >= 3, b_tbl$adjusted_estimate[3], NA_real_)
  )
}

p_sm <- panel %>%
  mutate(
    RPS_x_Dereg    = RPS_binding * EverDeregulated,
    RPS_x_DeregISO = RPS_binding * EverDereg_ISO,
    RPS_x_WindCF   = RPS_binding * WindCF_z_all,
    RPS_x_SolarCF  = RPS_binding * SolarCF_z_all,
    RPS_x_Urban    = RPS_binding * Urban_z_all,
    RPS_x_BaseIdeo = RPS_binding * BaseIdeo_z_all,
    IRT1_x_Dereg   = climate_irt_lag1 * EverDeregulated,
    BaseIdeo_x_Yr  = Base_Ideology * (Year - 2000)
  )

sm_results <- bind_rows(
  run_sensemakr_audit(p_sm, "Gen_WindSolar_Share", "RPS_x_Dereg",
    c("RPS_binding", "RPS_x_WindCF", "RPS_x_SolarCF", "RPS_x_Urban", "RPS_x_BaseIdeo"),
    c("factor(State)", "factor(RegYr_fac)"), c("log_RGDP_pc", "BaseIdeo_x_Yr", "log_FossilProd"),
    "C1a_Full50_RegYr"),
  run_sensemakr_audit(p_sm %>% filter(in_discovery), "Gen_WindSolar_Share", "RPS_x_Dereg",
    c("RPS_binding", "RPS_x_WindCF", "RPS_x_SolarCF", "RPS_x_Urban", "RPS_x_BaseIdeo"),
    c("factor(State)", "factor(RegYr_fac)"), c("log_RGDP_pc", "BaseIdeo_x_Yr", "log_FossilProd"),
    "C1a_Disc40_RegYr"),
  run_sensemakr_audit(p_sm, "Gen_WindSolar_Share", "RPS_x_Dereg",
    c("RPS_binding", "RPS_x_WindCF", "RPS_x_SolarCF", "RPS_x_Urban", "RPS_x_BaseIdeo"),
    c("factor(State)", "factor(RegYr_fac)", "factor(DeregYr_fac)"), c("log_RGDP_pc", "BaseIdeo_x_Yr", "log_FossilProd"),
    "C1a_Full50_RegYr_DeregYr"),
  run_sensemakr_audit(p_sm, "Gen_WindSolar_Share", "RPS_x_DeregISO",
    c("RPS_binding", "RPS_x_WindCF", "RPS_x_SolarCF", "RPS_x_Urban", "RPS_x_BaseIdeo"),
    c("factor(State)", "factor(RegYr_fac)"), c("log_RGDP_pc", "BaseIdeo_x_Yr", "log_FossilProd"),
    "C1a_Full50_EverDeregISO_RegYr"),
  run_sensemakr_audit(p_sm, "comp2_log_GenToSales", "climate_irt_lag1",
    character(0), c("factor(State)", "factor(RegYr_fac)"), c("log_RGDP_pc", "BaseIdeo_x_Yr", "log_FossilProd"),
    "C1b_Comp2_PopWt_Full50", wt = TRUE),
  run_sensemakr_audit(p_sm, "comp2_log_GenToSales", "IRT1_x_Dereg",
    c("climate_irt_lag1"), c("factor(State)", "factor(RegYr_fac)"), c("log_RGDP_pc", "BaseIdeo_x_Yr", "log_FossilProd"),
    "C1b_Comp2_xDereg_Full50"),
  run_sensemakr_audit(p_sm, "comp2_log_GenToSales", "ghg_cap_lag1",
    character(0), c("factor(State)", "factor(RegYr_fac)"), c("log_RGDP_pc", "BaseIdeo_x_Yr", "log_FossilProd"),
    "C1b_Comp2_CapTrade_Full50"),
  run_sensemakr_audit(p_sm, "comp3_log_Sales_pc", "climate_irt_lag1",
    character(0), c("factor(State)", "factor(RegYr_fac)"), c("log_RGDP_pc", "BaseIdeo_x_Yr", "log_FossilProd"),
    "C1b_Comp3_Demand_Full50"),
  run_sensemakr_audit(p_sm, "comp1_log_CO2_per_MWh", "climate_irt_lag3",
    character(0), c("factor(State)", "factor(Year)", "factor(State):Year"), c("log_RGDP_pc", "log_FossilProd"),
    "C1b_Comp1_L3_StateTrend_Full50")
)
write_csv(sm_results, file.path(out_dir, "kill_c1_4b_sensemakr.csv"))
print(as.data.frame(sm_results %>%
  select(Label, N, Est, p_Clust, R2yd_x_OLS, RV_q1_OLS, RV_qa_OLS, RV_q1_Clust, RV_qa_Clust, B1_R2dz, B1_R2yz, B2_R2dz, B2_R2yz) %>%
  mutate(across(where(is.numeric) & !N, ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# FORENSIC 1: OREGON (OR) MISCODING CHECK IN C1a
# ==============================================================================
cat("\n================================================================================\n")
cat("FORENSIC 1: WHICH STATES HAVE EverDeregulated==1 vs ISO_RTO_Maj==1 (OREGON CHECK)\n")
cat("================================================================================\n")
dereg_states <- panel %>% distinct(State, holdout_state, EverDeregulated, ISO_RTO_Maj, EverDereg_ISO) %>%
  filter(EverDeregulated == 1) %>% arrange(ISO_RTO_Maj, holdout_state, State)
print(as.data.frame(dereg_states), row.names = FALSE)

# Compare EverDeregulated vs EverDereg_ISO (reclassifies OR, MT, AR, NV, VA? Check above!) across splits & FEs
splits_f1 <- list(
  "Discovery_40st_98_16" = panel %>% filter(in_discovery),
  "HoldoutA_10st_98_16"  = panel %>% filter(holdout_state, Year <= 2016L),
  "HoldoutA_10st_98_20"  = panel %>% filter(holdout_state),
  "HoldoutA_NoOR_98_20"  = panel %>% filter(holdout_state, State != "OR"),
  "HoldoutB_50st_17_20"  = panel %>% filter(Year >= 2017L),
  "Full_50st_98_16"      = panel %>% filter(Year <= 2016L),
  "Full_50st_98_20"      = panel,
  "Full_NoOR_49st_98_20" = panel %>% filter(State != "OR")
)

f1_rows <- list()
for (sp_nm in names(splits_f1)) {
  ds <- splits_f1[[sp_nm]]
  d_geo <- ds %>% filter(!is.na(WindCF_z_all))
  for (mod_nm in c("EverDeregulated", "EverDereg_ISO")) {
    for (fe in c("State + CensusRegion^Year", paste0("State + CensusRegion^Year + ", mod_nm, "^Year"), "State[Year] + Year")) {
      fml_geo <- as.formula(paste0("Gen_WindSolar_Share ~ RPS_binding * ", mod_nm,
                                   " + RPS_binding:WindCF_z_all + RPS_binding:SolarCF_z_all + RPS_binding:Urban_z_all + RPS_binding:BaseIdeo_z_all + log_RGDP_pc | ", fe))
      m <- tryCatch(feols(fml_geo, data = d_geo, vcov = ~State), error = function(e) NULL)
      rm <- ext_coef(m, "RPS_binding")
      ri <- ext_coef(m, paste0("RPS_binding:", mod_nm))
      f1_rows[[length(f1_rows) + 1]] <- tibble(
        Split = sp_nm, Mod = mod_nm, FE = gsub(mod_nm, "MOD", fe), N = ri$N,
        Reg_Est = rm$Est, Reg_p = rm$p, Int_Est = ri$Est, Int_SE = ri$SE, Int_p = ri$p
      )
    }
  }
}
f1_tbl <- bind_rows(f1_rows)
write_csv(f1_tbl, file.path(out_dir, "kill_c1_f1_oregon_dereg_check.csv"))
print(as.data.frame(f1_tbl %>% mutate(across(where(is.numeric) & !N, ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# FORENSIC 2: C1b State[Year]+RegYr LEADS/LAGS, POOLED xDereg, & CAP-AND-TRADE SWITCHERS
# ==============================================================================
cat("\n================================================================================\n")
cat("FORENSIC 2: C1b State[Year]+RegYr LEADS/LAGS & CAP-AND-TRADE SWITCHER AUDIT\n")
cat("================================================================================\n")
rec_csv <- read_csv(file.path(out_dir, "kill_c1_2c_c1b_reconcile.csv"), show_col_types = FALSE)
cat("State[Year] + CensusRegion^Year Leads/Lags (Full 50-state 1998-2020):\n")
print(as.data.frame(rec_csv %>%
  filter(Sample == "8_Full_50st_98_20", FE == "State[Year] + CensusRegion^Year",
         Group %in% c("All_Unw", "All_PopWt", "Regulated", "Deregulated")) %>%
  mutate(cell = sprintf("%.3f(%.2f)", Est, p)) %>%
  select(Group, k, DV, cell) %>%
  pivot_wider(names_from = DV, values_from = cell)), row.names = FALSE)

# Pooled interaction with CensusRegion^EverDeregulated^Year FE (exact pooled test of Reg vs Dereg subgroups!)
cat("\nPooled IRT x EverDeregulated with State + CensusRegion^EverDeregulated^Year FE:\n")
for (sp_nm in c("Discovery_40st_98_16", "HoldoutA_10st_98_20", "Full_50st_98_16", "Full_50st_98_20")) {
  ds <- splits_f1[[sp_nm]] %>% filter(!is.na(comp2_log_GenToSales))
  for (dv in c("log_Elec_CO2_pc", "comp1_log_CO2_per_MWh", "comp2_log_GenToSales", "comp3_log_Sales_pc")) {
    m <- feols(as.formula(paste0(dv, " ~ climate_irt_lag1 * EverDeregulated + log_RGDP_pc | State + CensusRegion^EverDeregulated^Year")),
               data = ds, vcov = ~State)
    r <- ext_coef(m, "climate_irt_lag1:EverDeregulated")
    cat(sprintf("  %-22s %-22s Int=%.4f (SE=%.4f, p=%.4f, N=%d)\n", sp_nm, dv, r$Est, r$SE, r$p, r$N))
  }
}

# Exact Cap-and-Trade switchers in ghg_cap_lag1 (which state-years have within-state variation 2007-2016 vs 2007-2020!)
cat("\nExact within-state switchers in ghg_cap_lag1 (2007-2020):\n")
cap_sw <- panel %>%
  filter(!is.na(ghg_cap_lag1)) %>%
  group_by(State, holdout_state) %>%
  summarise(
    n_0_07_16 = sum(ghg_cap_lag1[Year <= 2016] == 0),
    n_1_07_16 = sum(ghg_cap_lag1[Year <= 2016] == 1),
    n_0_07_20 = sum(ghg_cap_lag1 == 0),
    n_1_07_20 = sum(ghg_cap_lag1 == 1),
    switches_98_16 = n_0_07_16 > 0 & n_1_07_16 > 0,
    switches_98_20 = n_0_07_20 > 0 & n_1_07_20 > 0,
    switches_17_20 = length(unique(ghg_cap_lag1[Year >= 2017])) > 1,
    .groups = "drop"
  ) %>%
  filter(n_1_07_20 > 0)
print(as.data.frame(cap_sw), row.names = FALSE)
write_csv(cap_sw, file.path(out_dir, "kill_c1_f2_captrade_switchers.csv"))

# ==============================================================================
# FORENSIC 3: EXACT B&W (2023) 3climatepolicy_analysis.R dvs2 VERIFICATION
# ==============================================================================
cat("\n================================================================================\n")
cat("FORENSIC 3: EXACT B&W (2023) dvs2 CLASSIFICATION & SOLAR/WIND/COAL REPLICATION\n")
cat("================================================================================\n")
bw_env <- new.env()
load(file.path(data_root, "repo_data/replication/cleaned_data_for_analysis.Rda"), envir = bw_env)
a2 <- bw_env$analysis2 %>% filter(year != 1999)
dvs <- names(a2 %>% select(-abb,-year,-climate,-std_err,-NAME,-pop,-climate_lag1,-State,-rps_target,-fips,-state,-census_region,-bearegion_year,-region_year,-bea_region,-bea_region_code))
bw_diag <- map_dfr(dvs, function(v) {
  x <- a2[[v]]
  tibble(
    var = v, n_obs = sum(!is.na(x)), n_na = sum(is.na(x)),
    n_zero = sum(x == 0, na.rm = TRUE), n_neg = sum(x < 0, na.rm = TRUE),
    min_val = min(x, na.rm = TRUE), max_val = max(x, na.rm = TRUE),
    in_bw_dvs2_1e9 = (min(x, na.rm = TRUE) == 0)
  )
})
print(as.data.frame(bw_diag %>% filter(n_zero > 0 | n_neg > 0 | n_na > 0) %>%
  mutate(across(c(min_val, max_val), ~round(.x, 6)))), row.names = FALSE)
write_csv(bw_diag, file.path(out_dir, "kill_c1_f3_bw_dvs2_exact.csv"))

# ==============================================================================
# FORENSIC 4: B&W POSTERIOR DRAWS WITHIN-TWFE RELIABILITY RATIO
# ==============================================================================
cat("\n================================================================================\n")
cat("FORENSIC 4: B&W POSTERIOR DRAWS WITHIN-TWFE SIGNAL-TO-NOISE RELIABILITY RATIO\n")
cat("================================================================================\n")
post <- readRDS(file.path(data_root, "repo_data/replication/policy_index_outputs/state_climate_policy_liberalism_posterior_sample.RDS")) %>%
  filter(abb %in% state.abb, year >= 2000L, year <= 2020L) %>%
  rename(State = abb, Year = year, draw = .draw) %>%
  left_join(panel %>% select(State, Year, CensusRegion, climate_irt_lag1), by = c("State", "Year"))

# Residualize point estimate and 20 draws under State+Year, State+RegYr, State[Year]+Year
p_mean <- panel %>% filter(Year >= 2000L, Year <= 2020L)
var_pm_raw <- var(p_mean$climate_irt_lag1, na.rm = TRUE)
var_pm_sy  <- var(resid(feols(climate_irt_lag1 ~ 1 | State + Year, data = p_mean)))
var_pm_sry <- var(resid(feols(climate_irt_lag1 ~ 1 | State + CensusRegion^Year, data = p_mean)))
var_pm_tr  <- var(resid(feols(climate_irt_lag1 ~ 1 | State[Year] + Year, data = p_mean)))

# Compute lag1 of draws cleanly
post_l1 <- readRDS(file.path(data_root, "repo_data/replication/policy_index_outputs/state_climate_policy_liberalism_posterior_sample.RDS")) %>%
  filter(abb %in% state.abb, year >= 1999L, year <= 2020L, .draw <= 50) %>%
  rename(State = abb, Year = year, draw = .draw) %>%
  arrange(draw, State, Year) %>% group_by(draw, State) %>%
  mutate(val_l1 = lag(value, 1)) %>% ungroup() %>%
  filter(Year >= 2000L) %>%
  left_join(panel %>% select(State, Year, CensusRegion), by = c("State", "Year"))

dr_vars <- map_dfr(unique(post_l1$draw), function(dd) {
  dsub <- post_l1 %>% filter(draw == dd)
  tibble(
    v_raw = var(dsub$val_l1),
    v_sy  = var(resid(feols(val_l1 ~ 1 | State + Year, data = dsub))),
    v_sry = var(resid(feols(val_l1 ~ 1 | State + CensusRegion^Year, data = dsub))),
    v_tr  = var(resid(feols(val_l1 ~ 1 | State[Year] + Year, data = dsub)))
  )
})
rel_tbl <- tibble(
  FE_Level = c("Raw_Pooled", "State + Year", "State + CensusRegion^Year", "State[Year] + Year"),
  Var_PostMean = c(var_pm_raw, var_pm_sy, var_pm_sry, var_pm_tr),
  Mean_Var_Draw = c(mean(dr_vars$v_raw), mean(dr_vars$v_sy), mean(dr_vars$v_sry), mean(dr_vars$v_tr)),
  Implied_Noise_Var = Mean_Var_Draw - Var_PostMean,
  Reliability_Ratio = Var_PostMean / Mean_Var_Draw
)
write_csv(rel_tbl, file.path(out_dir, "kill_c1_f4_posterior_reliability.csv"))
print(as.data.frame(rel_tbl %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)
