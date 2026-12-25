#!/usr/bin/env Rscript
# Wave-3 Hunter 14 - Angle D: NREL Elite-Site (P95) & Transmission-Accessible Potential vs State Mean
# STRICT DISCOVERY LOCK: 40 Discovery states ONLY (39 contiguous in NREL), Year <= 2016 ONLY.

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
cache_dir <- file.path(repo_root, "awh/data_cache")
out_dir   <- file.path(repo_root, "awh/outputs")

# 0. STRICT DISCOVERY LOCK
holdout <- read_csv(file.path(repo_root, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
disc_states <- holdout %>% filter(!holdout_state) %>% pull(State)
stopifnot(length(disc_states) == 40)

panel <- readRDS(file.path(cache_dir, "master_panel_v2.rds")) %>%
  filter(State %in% disc_states, Year <= 2016) %>%
  arrange(State, Year)
stopifnot(n_distinct(panel$State) == 40, max(panel$Year) == 2016)

nrel <- read_csv(file.path(out_dir, "hunt14_nrel_spatial_discovery.csv"), show_col_types = FALSE) %>%
  filter(State %in% disc_states, !is.na(Wind_N_Sites))
stopifnot(nrow(nrel) == 39) # 40 Discovery minus AK

# Merge into panel & build per-capita / normalized accessible GW metrics (using 2000 baseline pop/gen to avoid endogeneity)
base2000 <- panel %>%
  filter(Year == 2000) %>%
  select(State, Pop_2000 = Pop_Thousands, GenTotal_2000 = Gen_Total_MWh,
         WindShare_2000 = Gen_Wind_Share, SolarShare_2000 = Gen_Solar_Share,
         ElecCO2_pc_2000 = Elec_CO2_pc)

nrel_full <- nrel %>%
  left_join(base2000, by = "State") %>%
  mutate(
    log1p_Wind_GW_HighCF        = log1p(Wind_GW_HighCF),
    log1p_Wind_GW_HighCF_Near15 = log1p(Wind_GW_HighCF_Near15),
    log1p_Wind_GW_HighCF_Near10 = log1p(Wind_GW_HighCF_Near10),
    log1p_Wind_GW_Elite_Near15  = log1p(Wind_GW_EliteCF_Near15),
    Wind_GW_Near15_pc           = 1000 * Wind_GW_HighCF_Near15 / Pop_2000, # MW per thousand pop
    log1p_Wind_GW_Near15_pc     = log1p(Wind_GW_Near15_pc),
    log_Wind_DistTrans          = log(Wind_DistTrans_Mean),
    log_Wind_Elite_DistTrans    = log(Wind_Elite_DistTrans_Mean),
    log1p_Solar_GW_HighCF       = log1p(Solar_GW_HighCF),
    log1p_Solar_GW_HighCF_Near15= log1p(Solar_GW_HighCF_Near15),
    log1p_Solar_GW_MidCF_Near15 = log1p(Solar_GW_MidCF_Near15),
    log_Solar_Elite_DistTrans   = log(Solar_Elite_DistTrans_Mean)
  ) %>%
  mutate(
    across(c(Wind_CF_Mean, Wind_CF_MWWtd, Wind_CF_P95, Wind_CF_P99, Wind_CF_IQR, Wind_CF_Gini,
             Wind_DistTrans_Mean, Wind_Elite_DistTrans_Mean, log_Wind_Elite_DistTrans,
             log1p_Wind_GW_HighCF, log1p_Wind_GW_HighCF_Near15, log1p_Wind_GW_Elite_Near15, log1p_Wind_GW_Near15_pc,
             Solar_CF_Mean, Solar_CF_P95, Solar_CF_IQR, log1p_Solar_GW_HighCF, log1p_Solar_GW_HighCF_Near15, log1p_Solar_GW_MidCF_Near15),
           ~as.numeric(scale(.x)), .names = "z_{.col}")
  )

# ------------------------------------------------------------------------------
# 1. CROSS-SECTIONAL HORSE RACE (2016 Levels & 2000-2016 Change, N = 39 Discovery states)
# ------------------------------------------------------------------------------
cs2016 <- panel %>%
  filter(Year == 2016, State %in% nrel_full$State) %>%
  left_join(nrel_full, by = "State") %>%
  mutate(
    d_Wind_Share = Gen_Wind_Share - WindShare_2000,
    d_Solar_Share = Gen_Solar_Share - SolarShare_2000,
    d_log_ElecCO2_pc = log(Elec_CO2_pc) - log(ElecCO2_pc_2000),
    log1p_Wind_MWh_pc = log1p(Gen_Wind_MWh_pc),
    log1p_Solar_Util_pc = log1p(Solar_Util_pc_MMBtu),
    log1p_Solar_Dist_pc = log1p(Solar_Dist_pc_MMBtu)
  )

# Single-predictor R2 & Adj-R2 comparison for Wind
wind_metrics <- c("z_Wind_CF_Mean", "z_Wind_CF_MWWtd", "z_Wind_CF_P95", "z_Wind_CF_P99",
                  "z_Wind_CF_IQR", "z_Wind_CF_Gini", "z_log1p_Wind_GW_HighCF",
                  "z_log1p_Wind_GW_HighCF_Near15", "z_log1p_Wind_GW_Elite_Near15",
                  "z_log1p_Wind_GW_Near15_pc", "z_log_Wind_Elite_DistTrans")

wind_cs_tbl <- map_dfr(c("Gen_Wind_Share", "log1p_Wind_MWh_pc", "d_log_ElecCO2_pc"), function(y) {
  map_dfr(wind_metrics, function(x) {
    m <- lm(as.formula(paste0(y, " ~ ", x)), data = cs2016)
    s <- summary(m)
    tibble(outcome = y, predictor = x, beta = coef(m)[2], se = s$coefficients[2, 2],
           t_stat = s$coefficients[2, 3], p_val = s$coefficients[2, 4],
           r2 = s$r.squared, adj_r2 = s$adj.r.squared, aic = AIC(m))
  })
})

# Single-predictor R2 comparison for Solar
solar_metrics <- c("z_Solar_CF_Mean", "z_Solar_CF_P95", "z_Solar_CF_IQR",
                   "z_log1p_Solar_GW_HighCF", "z_log1p_Solar_GW_HighCF_Near15", "z_log1p_Solar_GW_MidCF_Near15")

solar_cs_tbl <- map_dfr(c("Gen_Solar_Share", "log1p_Solar_Util_pc", "log1p_Solar_Dist_pc"), function(y) {
  map_dfr(solar_metrics, function(x) {
    m <- lm(as.formula(paste0(y, " ~ ", x)), data = cs2016)
    s <- summary(m)
    tibble(outcome = y, predictor = x, beta = coef(m)[2], se = s$coefficients[2, 2],
           t_stat = s$coefficients[2, 3], p_val = s$coefficients[2, 4],
           r2 = s$r.squared, adj_r2 = s$adj.r.squared, aic = AIC(m))
  })
})

cat("=== 1A. WIND SPATIAL METRICS HORSE-RACE (2016 Cross-Section, N=39 Discovery states) ===\n")
print(wind_cs_tbl %>% filter(outcome == "Gen_Wind_Share") %>% arrange(desc(r2)), n = 15, width = 140)
cat("\n=== 1B. WIND SPATIAL METRICS ON log1p(Wind MWh/cap) ===\n")
print(wind_cs_tbl %>% filter(outcome == "log1p_Wind_MWh_pc") %>% arrange(desc(r2)), n = 15, width = 140)
cat("\n=== 1C. SOLAR SPATIAL METRICS HORSE-RACE (2016 Cross-Section, N=39) ===\n")
print(solar_cs_tbl %>% arrange(outcome, desc(r2)), n = 20, width = 140)

# Direct bivariate horserace: Mean CF vs P95 CF vs HighCF_Near15 vs Elite_DistTrans
m_hr_w1 <- lm(Gen_Wind_Share ~ z_Wind_CF_Mean + z_Wind_CF_P95, data = cs2016)
m_hr_w2 <- lm(Gen_Wind_Share ~ z_Wind_CF_Mean + z_log1p_Wind_GW_HighCF_Near15 + z_log_Wind_Elite_DistTrans, data = cs2016)
m_hr_w3 <- lm(Gen_Wind_Share ~ z_Wind_CF_Mean + z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_IQR + z_log_Wind_Elite_DistTrans, data = cs2016)
m_hr_w4 <- lm(log1p_Wind_MWh_pc ~ z_Wind_CF_Mean + z_log1p_Wind_GW_Near15_pc + z_log_Wind_Elite_DistTrans, data = cs2016)

cat("\n=== 2. MULTIVARIATE WIND HORSERACE (Mean vs P95 vs Near-Transmission GW vs Distance) ===\n")
cat("Model 1 (Mean vs P95):\n"); print(summary(m_hr_w1)$coefficients); cat("R2:", summary(m_hr_w1)$r.squared, "\n")
cat("Model 2 (Mean vs HighCF_Near15 vs Dist):\n"); print(summary(m_hr_w2)$coefficients); cat("R2:", summary(m_hr_w2)$r.squared, "\n")
cat("Model 3 (Mean vs Elite_Near15 vs IQR vs Dist):\n"); print(summary(m_hr_w3)$coefficients); cat("R2:", summary(m_hr_w3)$r.squared, "\n")
cat("Model 4 (log1p Wind MWh/cap: Mean vs Near15_pc vs Dist):\n"); print(summary(m_hr_w4)$coefficients); cat("R2:", summary(m_hr_w4)$r.squared, "\n")

# ------------------------------------------------------------------------------
# 3. WHY DID HIGH-WIND STATES STALL? RESIDUAL FORENSICS!
# ------------------------------------------------------------------------------
m_base_w <- lm(Gen_Wind_Share ~ Wind_CF_Mean, data = cs2016)
cs2016 <- cs2016 %>%
  mutate(
    pred_wind_from_meanCF = predict(m_base_w),
    resid_wind_stall = Gen_Wind_Share - pred_wind_from_meanCF
  )

cat("\n=== 3. HIGH-WIND STATES (Wind_CF_Mean >= 0.40): LEADERS vs STALLERS ===\n")
high_wind_tbl <- cs2016 %>%
  filter(Wind_CF_Mean >= 0.40) %>%
  arrange(resid_wind_stall) %>%
  select(State, CensusRegion, Gen_Wind_Share, Wind_CF_Mean, Wind_CF_P95, Wind_CF_IQR,
         Wind_GW_HighCF, Wind_GW_HighCF_Near15, Wind_Share_HighCF_Near15,
         Wind_DistTrans_Mean, Wind_Elite_DistTrans_Mean,
         EverDeregulated, RPS_binding, climate_irt, Price_Elec_All, resid_wind_stall)
print(high_wind_tbl, n = 25, width = 180)
write_csv(high_wind_tbl, file.path(out_dir, "hunt14_angleD_highwind_stallers.csv"))

# What predicts resid_wind_stall among high-wind states (or across all 39)?
m_stall1 <- lm(resid_wind_stall ~ log(Wind_Elite_DistTrans_Mean) + log1p(Wind_GW_HighCF_Near15) + Wind_CF_IQR + RPS_binding + EverDeregulated + Price_Elec_All, data = cs2016)
m_stall2 <- lm(resid_wind_stall ~ log(Wind_Elite_DistTrans_Mean) + Wind_Share_HighCF_Near15 + RPS_binding + EverDeregulated + Ideology, data = cs2016 %>% filter(Wind_CF_Mean >= 0.35))
cat("\nPredictors of Wind Stalling Residual (All 39 states):\n")
print(summary(m_stall1)$coefficients)
cat("\nPredictors of Wind Stalling Residual (High-wind states CF >= 0.35, N=", sum(cs2016$Wind_CF_Mean >= 0.35), "):\n", sep = "")
print(summary(m_stall2)$coefficients)

# ------------------------------------------------------------------------------
# 4. PANEL INTERACTION HORSE-RACE (1998-2016, 39 Discovery states):
#    Metric x Year (trend), Metric x climate_irt_lag1, Metric x RPS_binding, Metric x UtilityDereg
# ------------------------------------------------------------------------------
p_nrel <- panel %>%
  inner_join(nrel_full, by = "State") %>%
  mutate(
    Post2008 = as.integer(Year >= 2008),
    Year_t = (Year - 1998) / 10,
    log_Elec_CO2_pc = log(Elec_CO2_pc),
    log1p_Wind_MWh_pc = log1p(Gen_Wind_MWh_pc),
    log1p_Solar_Util_pc = log1p(Solar_Util_pc_MMBtu),
    RPS_bin = as.integer(!is.na(RPS_binding) & RPS_binding > 0)
  )

# Compare panel within-R2 and interaction coefficients: Mean CF vs P95 vs HighCF_Near15 vs EliteDistTrans
panel_models <- list(
  "WindShare: MeanCF x Post08"           = feols(Gen_Wind_Share ~ z_Wind_CF_Mean:Post2008 | State + Year, data = p_nrel, vcov = ~State),
  "WindShare: P95CF x Post08"            = feols(Gen_Wind_Share ~ z_Wind_CF_P95:Post2008 | State + Year, data = p_nrel, vcov = ~State),
  "WindShare: HighCF_Near15 x Post08"    = feols(Gen_Wind_Share ~ z_log1p_Wind_GW_HighCF_Near15:Post2008 | State + Year, data = p_nrel, vcov = ~State),
  "WindShare: Elite_Near15 x Post08"     = feols(Gen_Wind_Share ~ z_log1p_Wind_GW_Elite_Near15:Post2008 | State + Year, data = p_nrel, vcov = ~State),
  "WindShare: Near15_pc x Post08"        = feols(Gen_Wind_Share ~ z_log1p_Wind_GW_Near15_pc:Post2008 | State + Year, data = p_nrel, vcov = ~State),
  "WindShare: Horserace Post08 (StateYr)"= feols(Gen_Wind_Share ~ z_Wind_CF_Mean:Post2008 + z_Wind_CF_P95:Post2008 + z_log1p_Wind_GW_Near15_pc:Post2008 + z_log_Wind_Elite_DistTrans:Post2008 | State + Year, data = p_nrel, vcov = ~State),
  "WindShare: Horserace Post08 (RegYr)"  = feols(Gen_Wind_Share ~ z_Wind_CF_Mean:Post2008 + z_Wind_CF_P95:Post2008 + z_log1p_Wind_GW_Near15_pc:Post2008 + z_log_Wind_Elite_DistTrans:Post2008 | State + CensusRegion^Year, data = p_nrel, vcov = ~State),
  "WindShare: RPS x MeanCF vs Near15_pc" = feols(Gen_Wind_Share ~ RPS_bin + RPS_bin:z_Wind_CF_Mean + RPS_bin:z_log1p_Wind_GW_Near15_pc + RPS_bin:z_log_Wind_Elite_DistTrans | State + CensusRegion^Year, data = p_nrel, vcov = ~State),
  "WindShare: IRT x MeanCF vs Near15_pc" = feols(Gen_Wind_Share ~ climate_irt_lag1 + climate_irt_lag1:z_Wind_CF_Mean + climate_irt_lag1:z_log1p_Wind_GW_Near15_pc + climate_irt_lag1:z_log_Wind_Elite_DistTrans | State + CensusRegion^Year, data = p_nrel, vcov = ~State),
  "ElecCO2: Horserace Post08 (RegYr)"    = feols(log_Elec_CO2_pc ~ z_Wind_CF_Mean:Post2008 + z_Wind_CF_P95:Post2008 + z_log1p_Wind_GW_Near15_pc:Post2008 + z_log_Wind_Elite_DistTrans:Post2008 | State + CensusRegion^Year, data = p_nrel, vcov = ~State),
  "SolarUtil: Horserace Post08 (RegYr)"  = feols(log1p_Solar_Util_pc ~ z_Solar_CF_Mean:Post2008 + z_Solar_CF_P95:Post2008 + z_log1p_Solar_GW_HighCF_Near15:Post2008 | State + CensusRegion^Year, data = p_nrel, vcov = ~State)
)

panel_nrel_tbl <- imap_dfr(panel_models, function(m, nm) {
  ct <- as.data.frame(coeftable(m))
  ct$term <- rownames(ct)
  tibble(model = nm, n = nobs(m), wr2 = fitstat(m, "wr2")$wr2,
         term = ct$term, est = ct$Estimate, se = ct$`Std. Error`, t_stat = ct$`t value`, p_val = ct$`Pr(>|t|)`)
})

cat("\n=== 4. PANEL INTERACTION HORSE-RACE (Discovery 39 states, 1998-2016) ===\n")
print(panel_nrel_tbl, n = 45, width = 160)

write_csv(bind_rows(wind_cs_tbl, solar_cs_tbl), file.path(out_dir, "hunt14_angleD_cs_horserace.csv"))
write_csv(panel_nrel_tbl, file.path(out_dir, "hunt14_angleD_panel_horserace.csv"))
