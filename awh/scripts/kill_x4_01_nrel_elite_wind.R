#!/usr/bin/env Rscript
# Hostile Reviewer 2 Kill-Tester X4 - Target 1 (X4a):
# NREL Site-Level Elite Wind Potential (CF >= 0.40, Near Transmission) & Policy x Resource Interaction
# Full 48 Contiguous States (1998-2020), Discovery 39, Holdout A (9st & 35 BP), Holdout B (2017-2020), 107 BP.

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999)
set.seed(401)

wt_root   <- getwd()
data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
out_dir   <- file.path(wt_root, "awh/outputs")

holdout <- read_csv(file.path(wt_root, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
disc_states <- holdout %>% filter(!holdout_state) %>% pull(State)
hold_states <- holdout %>% filter(holdout_state) %>% pull(State)

nrel48 <- read_csv(file.path(out_dir, "kill_x4_nrel_48states.csv"), show_col_types = FALSE)
panel  <- readRDS(file.path(data_root, "master_panel_v2.rds")) %>%
  filter(State %in% nrel48$State) %>%
  arrange(State, Year)
borders <- read_csv(file.path(data_root, "state_borders.csv"), show_col_types = FALSE) %>%
  filter(State1 %in% nrel48$State, State2 %in% nrel48$State)

stopifnot(n_distinct(panel$State) == 48, nrow(borders) == 107)

# Baseline 2000 covariates & standardization (NOTE: standardize on Full 48 for consistent units across splits,
# AND also check Discovery-standardized z-scores for Holdout A strict OOS!)
base2000 <- panel %>%
  filter(Year == 2000) %>%
  select(State, Pop_2000 = Pop_Thousands, GenTotal_2000 = Gen_Total_MWh,
         WindShare_2000 = Gen_Wind_Share)

gp6_states   <- c("TX", "IA", "OK", "KS", "ND", "SD")
tiny5_states <- c("RI", "MA", "DE", "CT", "NJ")

nrel_m <- nrel48 %>%
  left_join(base2000, by = "State") %>%
  mutate(
    GP6 = as.integer(State %in% gp6_states),
    Tiny5 = as.integer(State %in% tiny5_states),
    log_Area_sqkm              = log(State_Area_sqkm),
    log_Pop_2000               = log(Pop_2000),
    log1p_Wind_GW_EliteCF      = log1p(Wind_GW_EliteCF),
    log1p_Wind_GW_Elite_Near15 = log1p(Wind_GW_EliteCF_Near15),
    log1p_Wind_GW_HighCF_Near15= log1p(Wind_GW_HighCF_Near15),
    log_Wind_Elite_DistTrans   = log(Wind_Elite_DistTrans_Mean)
  ) %>%
  mutate(across(c(Wind_CF_Mean, Wind_CF_P95, log_Area_sqkm, log_Pop_2000,
                  log1p_Wind_GW_EliteCF, log1p_Wind_GW_Elite_Near15,
                  log1p_Wind_GW_HighCF_Near15, log_Wind_Elite_DistTrans),
                ~as.numeric(scale(.x)), .names = "z_{.col}"))

p48 <- panel %>%
  select(-any_of("holdout_state")) %>%
  inner_join(nrel_m %>% select(-CensusRegion, -holdout_state), by = "State") %>%
  mutate(holdout_state = State %in% hold_states) %>%
  mutate(
    Post2008 = as.integer(Year >= 2008),
    Post2017 = as.integer(Year >= 2017),
    Year_num = Year - 1998,
    log1p_Wind_MWh_pc = log1p(Gen_Wind_MWh_pc),
    RPS_bin = as.integer(!is.na(RPS_binding) & RPS_binding > 0)
  ) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    RPS_binding_lag1  = lag(RPS_binding, 1),
    RPS_bin_lag1      = lag(RPS_bin, 1),
    climate_irt_lead1 = lead(climate_irt, 1),
    climate_irt_lead2 = lead(climate_irt, 2),
    RPS_binding_lead1 = lead(RPS_binding, 1),
    RPS_binding_lead2 = lead(RPS_binding, 2),
    RPS_bin_lead1     = lead(RPS_bin, 1),
    RPS_bin_lead2     = lead(RPS_bin, 2)
  ) %>%
  ungroup()

# Border pairs panel (107 total: 72 Disc-only, 35 touching >=1 Holdout A state)
borders <- borders %>%
  mutate(holdout_pair = (State1 %in% hold_states | State2 %in% hold_states))

bp107 <- bind_rows(
  borders %>% transmute(PairID, holdout_pair, State = State1),
  borders %>% transmute(PairID, holdout_pair, State = State2)
) %>%
  inner_join(p48, by = "State", relationship = "many-to-many")

# ==============================================================================
# PART 1A: CROSS-SECTIONAL HORSE-RACE & HOSTILE ATTACKS (2016 AND 2020)
# ==============================================================================
cat("=== PART 1A: CROSS-SECTIONAL HORSE-RACE & HOSTILE ATTACKS (2016 & 2020) ===\n")

run_cs_block <- function(yr, sample_label, d_cs) {
  specs <- list(
    "01_Biv_MeanCF"              = ~ z_Wind_CF_Mean,
    "02_Biv_EliteAll"            = ~ z_log1p_Wind_GW_EliteCF,
    "03_Biv_EliteNear15"         = ~ z_log1p_Wind_GW_Elite_Near15,
    "04_HR_Near15_MeanCF"        = ~ z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean,
    "05_HR_Near15_MeanCF_Pop"    = ~ z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean + z_log_Pop_2000,
    "06_HR_EliteAll_MeanCF_Pop"  = ~ z_log1p_Wind_GW_EliteCF + z_Wind_CF_Mean + z_log_Pop_2000,
    "07_HR_Near15_vs_EliteAll"   = ~ z_log1p_Wind_GW_Elite_Near15 + z_log1p_Wind_GW_EliteCF + z_log_Pop_2000,
    "08_Ctrl_Area"               = ~ z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean + z_log_Pop_2000 + z_log_Area_sqkm,
    "09_Ctrl_GP6"                = ~ z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean + z_log_Pop_2000 + GP6,
    "10_Ctrl_Area_GP6"           = ~ z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean + z_log_Pop_2000 + z_log_Area_sqkm + GP6,
    "11_Ctrl_RegionFE"           = ~ z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean + z_log_Pop_2000 + factor(CensusRegion),
    "12_Ctrl_BEARegionFE"        = ~ z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean + z_log_Pop_2000 + factor(BEARegion),
    "13_Ctrl_CensusDivFE"        = ~ z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean + z_log_Pop_2000 + factor(CensusDivision)
  )
  out <- list()
  for (dv in c("Gen_Wind_Share", "log1p_Wind_MWh_pc")) {
    for (nm in names(specs)) {
      if (nrow(d_cs) < 12 && nm %in% c("09_Ctrl_GP6", "10_Ctrl_Area_GP6", "11_Ctrl_RegionFE", "12_Ctrl_BEARegionFE", "13_Ctrl_CensusDivFE")) next
      f <- update(specs[[nm]], as.formula(paste0(dv, " ~ .")))
      m <- tryCatch(lm(f, data = d_cs), error = function(e) NULL)
      if (is.null(m)) next
      s <- summary(m)
      cf <- as.data.frame(s$coefficients) %>% rownames_to_column("term") %>%
        filter(term %in% c("z_Wind_CF_Mean", "z_log1p_Wind_GW_EliteCF", "z_log1p_Wind_GW_Elite_Near15",
                           "z_log_Pop_2000", "z_log_Area_sqkm", "GP6"))
      out[[length(out)+1]] <- tibble(
        year = yr, sample = sample_label, n = nrow(d_cs), outcome = dv, spec = nm,
        r2 = s$r.squared, adj_r2 = s$adj.r.squared,
        term = cf$term, est = cf$Estimate, se = cf$`Std. Error`, t_stat = cf$`t value`, p_val = cf$`Pr(>|t|)`
      )
    }
  }
  bind_rows(out)
}

cs_res <- bind_rows(
  run_cs_block(2016, "Disc39",          p48 %>% filter(Year == 2016, !holdout_state)),
  run_cs_block(2016, "HoldoutA_9",      p48 %>% filter(Year == 2016, holdout_state)),
  run_cs_block(2016, "Full48",          p48 %>% filter(Year == 2016)),
  run_cs_block(2020, "Disc39",          p48 %>% filter(Year == 2020, !holdout_state)),
  run_cs_block(2020, "HoldoutA_9",      p48 %>% filter(Year == 2020, holdout_state)),
  run_cs_block(2020, "Full48",          p48 %>% filter(Year == 2020)),
  run_cs_block(2020, "Full48_NoGP6",    p48 %>% filter(Year == 2020, GP6 == 0)),
  run_cs_block(2020, "Full48_NoTiny5",  p48 %>% filter(Year == 2020, Tiny5 == 0)),
  run_cs_block(2020, "Full48_NoGP6_NoTiny5", p48 %>% filter(Year == 2020, GP6 == 0, Tiny5 == 0))
)
write_csv(cs_res, file.path(out_dir, "kill_x4_1a_cs_horserace.csv"))

# Print Holdout A 9 states raw 2020 wind share vs NREL predictors!
cat("\nHoldout A 9 Contiguous States: 2016 & 2020 Wind Share vs NREL Elite Wind:\n")
print(p48 %>% filter(holdout_state, Year %in% c(2016, 2020)) %>%
        select(State, Year, Gen_Wind_Share, Gen_Wind_MWh_pc, Wind_CF_Mean, Wind_GW_EliteCF_Near15, State_Area_sqkm) %>%
        arrange(Year, desc(Gen_Wind_Share)), n = 20, width = 140)

cat("\nKey Cross-Sectional Results (2016 & 2020, Gen_Wind_Share, z_log1p_Wind_GW_Elite_Near15 & z_Wind_CF_Mean):\n")
print(cs_res %>% filter(outcome == "Gen_Wind_Share",
                        spec %in% c("01_Biv_MeanCF", "03_Biv_EliteNear15", "05_HR_Near15_MeanCF_Pop",
                                    "08_Ctrl_Area", "09_Ctrl_GP6", "10_Ctrl_Area_GP6", "12_Ctrl_BEARegionFE", "13_Ctrl_CensusDivFE"),
                        term %in% c("z_log1p_Wind_GW_Elite_Near15", "z_Wind_CF_Mean")) %>%
        select(year, sample, spec, r2, term, est, t_stat, p_val), n = 60, width = 150)

# Out-of-sample R^2: Fit on Discovery 39 (2016 & 2020), predict Holdout A 9!
oos_rows <- list()
for (yr in c(2016, 2020)) {
  tr <- p48 %>% filter(Year == yr, !holdout_state)
  te <- p48 %>% filter(Year == yr, holdout_state)
  for (dv in c("Gen_Wind_Share", "log1p_Wind_MWh_pc")) {
    for (mod_nm in c("MeanCF", "EliteNear15", "EliteAll", "MeanCF+Pop", "EliteNear15+Pop", "EliteNear15+MeanCF+Pop")) {
      rhs <- switch(mod_nm,
                    "MeanCF" = "z_Wind_CF_Mean",
                    "EliteNear15" = "z_log1p_Wind_GW_Elite_Near15",
                    "EliteAll" = "z_log1p_Wind_GW_EliteCF",
                    "MeanCF+Pop" = "z_Wind_CF_Mean + z_log_Pop_2000",
                    "EliteNear15+Pop" = "z_log1p_Wind_GW_Elite_Near15 + z_log_Pop_2000",
                    "EliteNear15+MeanCF+Pop" = "z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean + z_log_Pop_2000")
      m <- lm(as.formula(paste0(dv, " ~ ", rhs)), data = tr)
      pred <- predict(m, newdata = te)
      y <- te[[dv]]
      oos_r2 <- 1 - sum((y - pred)^2) / sum((y - mean(y))^2)
      oos_cor <- cor(y, pred)
      oos_rmse <- sqrt(mean((y - pred)^2))
      oos_rows[[length(oos_rows)+1]] <- tibble(year = yr, outcome = dv, model = mod_nm,
                                               train_r2 = summary(m)$r.squared, oos_r2 = oos_r2,
                                               oos_cor = oos_cor, oos_rmse = oos_rmse)
    }
  }
}
oos_tbl <- bind_rows(oos_rows)
cat("\n=== STRICT OOS PREDICTION: TRAIN ON DISCOVERY 39 -> PREDICT HOLDOUT A 9 ===\n")
print(oos_tbl, n = 25, width = 140)

# ==============================================================================
# PART 1B: PANEL MAIN EFFECT (EliteWind x Post2008) ACROSS SPLITS, BP & HOSTILE ATTACKS
# ==============================================================================
cat("\n=== PART 1B: PANEL MAIN EFFECT (EliteWind x Post2008) ===\n")
extract_fe <- function(mod, terms_keep, label_sample, outcome, spec_nm) {
  if (is.null(mod)) return(NULL)
  ct <- as.data.frame(coeftable(mod)) %>% rownames_to_column("term")
  ct <- ct %>% filter(term %in% terms_keep)
  if (nrow(ct) == 0) return(NULL)
  tibble(sample = label_sample, outcome = outcome, spec = spec_nm, n = nobs(mod),
         term = ct$term, est = ct$Estimate, se = ct$`Std. Error`, t_stat = ct$`t value`, p_val = ct$`Pr(>|t|)`)
}

panel_main_list <- list()
for (dv in c("Gen_Wind_Share", "log1p_Wind_MWh_pc")) {
  # Samples
  s_list <- list(
    "Disc39_98_16"      = list(d = p48 %>% filter(!holdout_state, Year <= 2016), vc = ~State, bp = FALSE),
    "HoldoutA9_98_16"   = list(d = p48 %>% filter(holdout_state, Year <= 2016),  vc = ~State, bp = FALSE),
    "HoldoutA9_98_20"   = list(d = p48 %>% filter(holdout_state),                vc = ~State, bp = FALSE),
    "HoldoutB_17_20vsPre"= list(d = p48,                                         vc = ~State, bp = FALSE, use_p17 = TRUE),
    "Full48_98_20"      = list(d = p48,                                          vc = ~State, bp = FALSE),
    "Full48_NoGP6"      = list(d = p48 %>% filter(GP6 == 0),                     vc = ~State, bp = FALSE),
    "Full48_NoTiny5"    = list(d = p48 %>% filter(Tiny5 == 0),                   vc = ~State, bp = FALSE),
    "Full48_NoGP6_NoT5" = list(d = p48 %>% filter(GP6 == 0, Tiny5 == 0),         vc = ~State, bp = FALSE),
    "BP35_HoldoutA_98_20"= list(d = bp107 %>% filter(holdout_pair),              vc = ~State + PairID, bp = TRUE),
    "BP107_Full_98_20"  = list(d = bp107,                                        vc = ~State + PairID, bp = TRUE)
  )

  for (snm in names(s_list)) {
    info <- s_list[[snm]]
    post_var <- if (!is.null(info$use_p17) && info$use_p17) "Post2017" else "Post2008"
    dcur <- info$d
    dcur$POST <- dcur[[post_var]]
    keep_t <- c("POST:z_log1p_Wind_GW_Elite_Near15", "z_log1p_Wind_GW_Elite_Near15:POST",
                "POST:z_Wind_CF_Mean", "z_Wind_CF_Mean:POST")

    if (!info$bp) {
      fe_base <- if (snm %in% c("HoldoutA9_98_16", "HoldoutA9_98_20")) "State + Year" else "State + CensusRegion^Year"
      m1 <- tryCatch(feols(as.formula(paste0(dv, " ~ z_log1p_Wind_GW_Elite_Near15:POST + z_Wind_CF_Mean:POST + z_log_Pop_2000:POST | ", fe_base)),
                           data = dcur, vcov = info$vc), error = function(e) NULL)
      panel_main_list[[length(panel_main_list)+1]] <- extract_fe(m1, keep_t, snm, dv, paste0("Horserace_", gsub(" ", "", fe_base)))

      if (snm == "Full48_98_20") {
        # Hostile FE & control attacks on Full 48
        m_area <- feols(as.formula(paste0(dv, " ~ z_log1p_Wind_GW_Elite_Near15:POST + z_Wind_CF_Mean:POST + z_log_Pop_2000:POST + z_log_Area_sqkm:POST | State + CensusRegion^Year")), data = dcur, vcov = ~State)
        m_gp6  <- feols(as.formula(paste0(dv, " ~ z_log1p_Wind_GW_Elite_Near15:POST + z_Wind_CF_Mean:POST + z_log_Pop_2000:POST | State + CensusRegion^Year + GP6^Year")), data = dcur, vcov = ~State)
        m_bea  <- feols(as.formula(paste0(dv, " ~ z_log1p_Wind_GW_Elite_Near15:POST + z_Wind_CF_Mean:POST + z_log_Pop_2000:POST | State + BEARegion^Year")), data = dcur, vcov = ~State)
        m_div  <- feols(as.formula(paste0(dv, " ~ z_log1p_Wind_GW_Elite_Near15:POST + z_Wind_CF_Mean:POST + z_log_Pop_2000:POST | State + CensusDivision^Year")), data = dcur, vcov = ~State)
        m_all  <- feols(as.formula(paste0(dv, " ~ z_log1p_Wind_GW_Elite_Near15:POST + z_Wind_CF_Mean:POST + z_log_Pop_2000:POST + z_log_Area_sqkm:POST | State + CensusDivision^Year + GP6^Year")), data = dcur, vcov = ~State)
        m_eall <- feols(as.formula(paste0(dv, " ~ z_log1p_Wind_GW_Elite_Near15:POST + z_log1p_Wind_GW_EliteCF:POST + z_Wind_CF_Mean:POST + z_log_Pop_2000:POST | State + CensusRegion^Year")), data = dcur, vcov = ~State)
        panel_main_list[[length(panel_main_list)+1]] <- extract_fe(m_area, keep_t, snm, dv, "Ctrl_AreaXPost")
        panel_main_list[[length(panel_main_list)+1]] <- extract_fe(m_gp6,  keep_t, snm, dv, "FE_GP6xYear")
        panel_main_list[[length(panel_main_list)+1]] <- extract_fe(m_bea,  keep_t, snm, dv, "FE_BEARegionxYear")
        panel_main_list[[length(panel_main_list)+1]] <- extract_fe(m_div,  keep_t, snm, dv, "FE_CensusDivxYear")
        panel_main_list[[length(panel_main_list)+1]] <- extract_fe(m_all,  keep_t, snm, dv, "KitchenSink_DivYr_GP6Yr_Area")
        panel_main_list[[length(panel_main_list)+1]] <- extract_fe(m_eall, c(keep_t, "POST:z_log1p_Wind_GW_EliteCF", "z_log1p_Wind_GW_EliteCF:POST"), snm, dv, "Horserace_Near15_vs_EliteAll")
      }
    } else {
      m_bp <- tryCatch(feols(as.formula(paste0(dv, " ~ z_log1p_Wind_GW_Elite_Near15:POST + z_Wind_CF_Mean:POST + z_log_Pop_2000:POST | State + PairID^Year")),
                             data = dcur, vcov = info$vc), error = function(e) NULL)
      panel_main_list[[length(panel_main_list)+1]] <- extract_fe(m_bp, keep_t, snm, dv, "BorderPairs_PairIDxYear")
      m_bp_a <- tryCatch(feols(as.formula(paste0(dv, " ~ z_log1p_Wind_GW_Elite_Near15:POST + z_Wind_CF_Mean:POST + z_log_Pop_2000:POST + z_log_Area_sqkm:POST | State + PairID^Year")),
                               data = dcur, vcov = info$vc), error = function(e) NULL)
      panel_main_list[[length(panel_main_list)+1]] <- extract_fe(m_bp_a, keep_t, snm, dv, "BorderPairs_CtrlArea")
    }
  }
}
panel_main_tbl <- bind_rows(panel_main_list)
write_csv(panel_main_tbl, file.path(out_dir, "kill_x4_1b_panel_main.csv"))
print(panel_main_tbl %>% filter(grepl("Elite_Near15", term)) %>% select(sample, outcome, spec, est, se, t_stat, p_val), n = 50, width = 150)

# ==============================================================================
# PART 1C: CRITICAL KILL-TEST OF POLICY x RESOURCE INTERACTION!
# climate_irt_lag1 x z_EliteWind AND RPS_binding_lag1 x z_EliteWind
# SIDE-BY-SIDE: WITHOUT vs WITH i(Year, z_EliteWind)!!
# Outcomes: Gen_Wind_Share, log1p_Wind_MWh_pc, AND PPML (Gen_Wind_MWh_pc, Gen_Wind_Share)!
# ==============================================================================
cat("\n=== PART 1C: POLICY x ELITE WIND INTERACTION (WITH vs WITHOUT Year x EliteWind!) ===\n")

run_policy_x_wind <- function(dcur, sample_nm, is_bp = FALSE, vc = ~State) {
  out <- list()
  fe_base <- if (is_bp) "State + PairID^Year" else if (grepl("HoldoutA9", sample_nm)) "State + Year" else "State + CensusRegion^Year"

  for (pol in c("climate_irt_lag1", "RPS_binding_lag1", "RPS_bin_lag1")) {
    for (dv in c("Gen_Wind_Share", "log1p_Wind_MWh_pc", "PPML_Wind_MWh_pc", "PPML_Wind_Share")) {
      is_ppml <- grepl("^PPML_", dv)
      yvar <- if (dv == "PPML_Wind_MWh_pc") "Gen_Wind_MWh_pc" else if (dv == "PPML_Wind_Share") "Gen_Wind_Share" else dv

      # Skip PPML on tiny 9-state Holdout A if convergence fails cleanly via tryCatch
      # Spec 1: Hunter 14's exact spec (NO Year x EliteWind!)
      f_no_yr <- as.formula(paste0(yvar, " ~ ", pol, " + ", pol, ":z_log1p_Wind_GW_Elite_Near15 + ",
                                   pol, ":z_Wind_CF_Mean + ", pol, ":z_log_Pop_2000 | ", fe_base))
      # Spec 2: ADD i(Year, z_log1p_Wind_GW_Elite_Near15) (CRITICAL CONFOUNDER CHECK!)
      f_yr_e  <- as.formula(paste0(yvar, " ~ ", pol, " + ", pol, ":z_log1p_Wind_GW_Elite_Near15 + ",
                                   pol, ":z_Wind_CF_Mean + ", pol, ":z_log_Pop_2000 + i(Year, z_log1p_Wind_GW_Elite_Near15) | ", fe_base))
      # Spec 3: ADD i(Year, z_Elite) + i(Year, z_MeanCF) + i(Year, z_Pop)
      f_yr_all<- as.formula(paste0(yvar, " ~ ", pol, " + ", pol, ":z_log1p_Wind_GW_Elite_Near15 + ",
                                   pol, ":z_Wind_CF_Mean + ", pol, ":z_log_Pop_2000 + i(Year, z_log1p_Wind_GW_Elite_Near15) + i(Year, z_Wind_CF_Mean) + i(Year, z_log_Pop_2000) | ", fe_base))

      specs_to_run <- list("NO_YearXElite" = f_no_yr, "WITH_YearXElite" = f_yr_e, "WITH_AllYearXGeo" = f_yr_all)

      # Extra hostile specs on Full48_98_20 OLS
      if (sample_nm == "Full48_98_20" && !is_ppml) {
        specs_to_run[["StateTrends_NO_YrXElite"]]   <- as.formula(paste0(yvar, " ~ ", pol, " + ", pol, ":z_log1p_Wind_GW_Elite_Near15 + ", pol, ":z_Wind_CF_Mean + ", pol, ":z_log_Pop_2000 | State[Year_num] + Year"))
        specs_to_run[["StateTrends_WITH_YrXElite"]] <- as.formula(paste0(yvar, " ~ ", pol, " + ", pol, ":z_log1p_Wind_GW_Elite_Near15 + ", pol, ":z_Wind_CF_Mean + ", pol, ":z_log_Pop_2000 + i(Year, z_log1p_Wind_GW_Elite_Near15) | State[Year_num] + Year"))
        specs_to_run[["GP6Yr_WITH_YrXElite"]]       <- as.formula(paste0(yvar, " ~ ", pol, " + ", pol, ":z_log1p_Wind_GW_Elite_Near15 + ", pol, ":z_Wind_CF_Mean + ", pol, ":z_log_Pop_2000 + i(Year, z_log1p_Wind_GW_Elite_Near15) | State + CensusRegion^Year + GP6^Year"))
        specs_to_run[["BEAYr_WITH_YrXElite"]]       <- as.formula(paste0(yvar, " ~ ", pol, " + ", pol, ":z_log1p_Wind_GW_Elite_Near15 + ", pol, ":z_Wind_CF_Mean + ", pol, ":z_log_Pop_2000 + i(Year, z_log1p_Wind_GW_Elite_Near15) | State + BEARegion^Year"))
        specs_to_run[["DivYr_WITH_YrXElite"]]       <- as.formula(paste0(yvar, " ~ ", pol, " + ", pol, ":z_log1p_Wind_GW_Elite_Near15 + ", pol, ":z_Wind_CF_Mean + ", pol, ":z_log_Pop_2000 + i(Year, z_log1p_Wind_GW_Elite_Near15) | State + CensusDivision^Year"))
        # Lead-1 & Lead-2 placebos (BOTH without and with Year x EliteWind!)
        l1 <- sub("_lag1$", "_lead1", pol)
        l2 <- sub("_lag1$", "_lead2", pol)
        specs_to_run[["Lead1_NO_YrXElite"]]   <- as.formula(paste0(yvar, " ~ ", pol, " + ", pol, ":z_log1p_Wind_GW_Elite_Near15 + ", l1, " + ", l1, ":z_log1p_Wind_GW_Elite_Near15 | ", fe_base))
        specs_to_run[["Lead1_WITH_YrXElite"]] <- as.formula(paste0(yvar, " ~ ", pol, " + ", pol, ":z_log1p_Wind_GW_Elite_Near15 + ", l1, " + ", l1, ":z_log1p_Wind_GW_Elite_Near15 + i(Year, z_log1p_Wind_GW_Elite_Near15) | ", fe_base))
        specs_to_run[["Lead2_WITH_YrXElite"]] <- as.formula(paste0(yvar, " ~ ", pol, " + ", pol, ":z_log1p_Wind_GW_Elite_Near15 + ", l2, " + ", l2, ":z_log1p_Wind_GW_Elite_Near15 + i(Year, z_log1p_Wind_GW_Elite_Near15) | ", fe_base))
      }

      for (sp in names(specs_to_run)) {
        m <- tryCatch({
          if (is_ppml) fepois(specs_to_run[[sp]], data = dcur, vcov = vc)
          else feols(specs_to_run[[sp]], data = dcur, vcov = vc)
        }, error = function(e) NULL)
        if (is.null(m)) next
        ct <- as.data.frame(coeftable(m)) %>% rownames_to_column("term")
        # Extract interaction term(s) — fixest uses 't value'/'Pr(>|t|)' for feols and 'z value'/'Pr(>|z|)' for fepois
        t_col <- intersect(c("t value", "z value"), names(ct))[1]
        p_col <- intersect(c("Pr(>|t|)", "Pr(>|z|)"), names(ct))[1]
        tgt <- ct %>% filter(grepl("z_log1p_Wind_GW_Elite_Near15", term), !grepl("^Year::", term))
        if (nrow(tgt) == 0) next
        out[[length(out)+1]] <- tibble(
          sample = sample_nm, policy = pol, outcome = dv, spec = sp, n = nobs(m),
          term = tgt$term, est = tgt$Estimate, se = tgt$`Std. Error`, t_stat = tgt[[t_col]], p_val = tgt[[p_col]]
        )
      }
    }
  }
  bind_rows(out)
}

pxw_res <- bind_rows(
  run_policy_x_wind(p48 %>% filter(!holdout_state, Year <= 2016), "Disc39_98_16",       FALSE, ~State),
  run_policy_x_wind(p48 %>% filter(holdout_state, Year <= 2016),  "HoldoutA9_98_16",    FALSE, ~State),
  run_policy_x_wind(p48 %>% filter(holdout_state),                "HoldoutA9_98_20",    FALSE, ~State),
  run_policy_x_wind(p48 %>% filter(Year >= 2015),                 "HoldoutB_15_20",     FALSE, ~State),
  run_policy_x_wind(p48 %>% filter(Year >= 2017),                 "HoldoutB_17_20",     FALSE, ~State),
  run_policy_x_wind(p48,                                          "Full48_98_20",       FALSE, ~State),
  run_policy_x_wind(p48 %>% filter(GP6 == 0),                     "Full48_NoGP6",       FALSE, ~State),
  run_policy_x_wind(p48 %>% filter(Tiny5 == 0),                   "Full48_NoTiny5",     FALSE, ~State),
  run_policy_x_wind(bp107 %>% filter(holdout_pair),               "BP35_HoldoutA_98_20",TRUE,  ~State + PairID),
  run_policy_x_wind(bp107,                                        "BP107_Full_98_20",   TRUE,  ~State + PairID)
)

write_csv(pxw_res, file.path(out_dir, "kill_x4_1c_policy_interaction.csv"))

cat("\nCRITICAL CONFOUNDER CHECK: climate_irt_lag1 x z_EliteNear15 (NO vs WITH Year x EliteWind!):\n")
print(pxw_res %>% filter(policy == "climate_irt_lag1",
                         outcome %in% c("Gen_Wind_Share", "log1p_Wind_MWh_pc", "PPML_Wind_MWh_pc"),
                         spec %in% c("NO_YearXElite", "WITH_YearXElite", "WITH_AllYearXGeo",
                                     "StateTrends_NO_YrXElite", "StateTrends_WITH_YrXElite",
                                     "GP6Yr_WITH_YrXElite", "DivYr_WITH_YrXElite")) %>%
        select(sample, outcome, spec, est, se, t_stat, p_val), n = 60, width = 150)

cat("\nRPS_binding_lag1 x z_EliteNear15 (NO vs WITH Year x EliteWind!):\n")
print(pxw_res %>% filter(policy == "RPS_binding_lag1",
                         outcome %in% c("Gen_Wind_Share", "log1p_Wind_MWh_pc", "PPML_Wind_MWh_pc"),
                         spec %in% c("NO_YearXElite", "WITH_YearXElite", "WITH_AllYearXGeo")) %>%
        select(sample, outcome, spec, est, se, t_stat, p_val), n = 40, width = 150)

# ==============================================================================
# PART 1D: 48/48 LOSO, 4/4 LORO, B=500 RI, AND SENSEMAKR (Full 48, 1998-2020)
# ==============================================================================
cat("\n=== PART 1D: 48/48 LOSO, 4/4 LORO, B=500 RI, SENSEMAKR ===\n")
states48 <- sort(unique(p48$State))
regions4 <- sort(unique(p48$CensusRegion))
cs20 <- p48 %>% filter(Year == 2020)

# Helper to pull first matching term from coeftable safely
get_ct <- function(mod, pat) {
  ct <- as.data.frame(coeftable(mod)) %>% rownames_to_column("term")
  r <- ct %>% filter(grepl(pat, term), !grepl("^Year::", term))
  t_col <- intersect(c("t value", "z value"), names(ct))[1]
  p_col <- intersect(c("Pr(>|t|)", "Pr(>|z|)"), names(ct))[1]
  list(est = as.numeric(r$Estimate[1]), se = as.numeric(r$`Std. Error`[1]),
       t = as.numeric(r[[t_col]][1]), p = as.numeric(r[[p_col]][1]))
}

# 1. 48/48 LOSO
loso_rows <- map_dfr(states48, function(st) {
  m_cs   <- lm(Gen_Wind_Share ~ z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean + z_log_Pop_2000 + z_log_Area_sqkm, data = cs20 %>% filter(State != st))
  m_pan  <- feols(Gen_Wind_Share ~ z_log1p_Wind_GW_Elite_Near15:Post2008 + z_Wind_CF_Mean:Post2008 + z_log_Pop_2000:Post2008 | State + CensusRegion^Year, data = p48 %>% filter(State != st), vcov = ~State, notes = FALSE)
  m_bp   <- feols(Gen_Wind_Share ~ z_log1p_Wind_GW_Elite_Near15:Post2008 + z_Wind_CF_Mean:Post2008 + z_log_Pop_2000:Post2008 | State + PairID^Year, data = bp107 %>% filter(State != st), vcov = ~State + PairID, notes = FALSE)
  m_int0 <- feols(Gen_Wind_Share ~ climate_irt_lag1 + climate_irt_lag1:z_log1p_Wind_GW_Elite_Near15 + climate_irt_lag1:z_Wind_CF_Mean + climate_irt_lag1:z_log_Pop_2000 | State + CensusRegion^Year, data = p48 %>% filter(State != st), vcov = ~State, notes = FALSE)
  m_int1 <- feols(Gen_Wind_Share ~ climate_irt_lag1 + climate_irt_lag1:z_log1p_Wind_GW_Elite_Near15 + climate_irt_lag1:z_Wind_CF_Mean + climate_irt_lag1:z_log_Pop_2000 + i(Year, z_log1p_Wind_GW_Elite_Near15) | State + CensusRegion^Year, data = p48 %>% filter(State != st), vcov = ~State, notes = FALSE)

  c_pan  <- get_ct(m_pan,  "z_log1p_Wind_GW_Elite_Near15")
  c_bp   <- get_ct(m_bp,   "z_log1p_Wind_GW_Elite_Near15")
  c_int0 <- get_ct(m_int0, "z_log1p_Wind_GW_Elite_Near15")
  c_int1 <- get_ct(m_int1, "z_log1p_Wind_GW_Elite_Near15")

  bind_rows(
    tibble(test = "LOSO48", spec = "CS2020_EliteNear15_CtrlArea", dropped = st,
           est = summary(m_cs)$coefficients["z_log1p_Wind_GW_Elite_Near15", 1],
           t_stat = summary(m_cs)$coefficients["z_log1p_Wind_GW_Elite_Near15", 3],
           p_val = summary(m_cs)$coefficients["z_log1p_Wind_GW_Elite_Near15", 4]),
    tibble(test = "LOSO48", spec = "Panel48_EliteNear15xPost08_RegYr", dropped = st, est = c_pan$est,  t_stat = c_pan$t,  p_val = c_pan$p),
    tibble(test = "LOSO48", spec = "BP107_EliteNear15xPost08",         dropped = st, est = c_bp$est,   t_stat = c_bp$t,   p_val = c_bp$p),
    tibble(test = "LOSO48", spec = "IRTxEliteNear15_NO_YrXElite",      dropped = st, est = c_int0$est, t_stat = c_int0$t, p_val = c_int0$p),
    tibble(test = "LOSO48", spec = "IRTxEliteNear15_WITH_YrXElite",    dropped = st, est = c_int1$est, t_stat = c_int1$t, p_val = c_int1$p)
  )
})

# 2. 4/4 LORO
loro_rows <- map_dfr(regions4, function(rg) {
  m_cs   <- lm(Gen_Wind_Share ~ z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean + z_log_Pop_2000 + z_log_Area_sqkm, data = cs20 %>% filter(CensusRegion != rg))
  m_pan  <- feols(Gen_Wind_Share ~ z_log1p_Wind_GW_Elite_Near15:Post2008 + z_Wind_CF_Mean:Post2008 + z_log_Pop_2000:Post2008 | State + CensusRegion^Year, data = p48 %>% filter(CensusRegion != rg), vcov = ~State, notes = FALSE)
  m_bp   <- feols(Gen_Wind_Share ~ z_log1p_Wind_GW_Elite_Near15:Post2008 + z_Wind_CF_Mean:Post2008 + z_log_Pop_2000:Post2008 | State + PairID^Year, data = bp107 %>% filter(CensusRegion != rg), vcov = ~State + PairID, notes = FALSE)
  m_int0 <- feols(Gen_Wind_Share ~ climate_irt_lag1 + climate_irt_lag1:z_log1p_Wind_GW_Elite_Near15 + climate_irt_lag1:z_Wind_CF_Mean + climate_irt_lag1:z_log_Pop_2000 | State + CensusRegion^Year, data = p48 %>% filter(CensusRegion != rg), vcov = ~State, notes = FALSE)
  m_int1 <- feols(Gen_Wind_Share ~ climate_irt_lag1 + climate_irt_lag1:z_log1p_Wind_GW_Elite_Near15 + climate_irt_lag1:z_Wind_CF_Mean + climate_irt_lag1:z_log_Pop_2000 + i(Year, z_log1p_Wind_GW_Elite_Near15) | State + CensusRegion^Year, data = p48 %>% filter(CensusRegion != rg), vcov = ~State, notes = FALSE)

  c_pan  <- get_ct(m_pan,  "z_log1p_Wind_GW_Elite_Near15")
  c_bp   <- get_ct(m_bp,   "z_log1p_Wind_GW_Elite_Near15")
  c_int0 <- get_ct(m_int0, "z_log1p_Wind_GW_Elite_Near15")
  c_int1 <- get_ct(m_int1, "z_log1p_Wind_GW_Elite_Near15")

  bind_rows(
    tibble(test = "LORO4", spec = "CS2020_EliteNear15_CtrlArea", dropped = rg,
           est = summary(m_cs)$coefficients["z_log1p_Wind_GW_Elite_Near15", 1],
           t_stat = summary(m_cs)$coefficients["z_log1p_Wind_GW_Elite_Near15", 3],
           p_val = summary(m_cs)$coefficients["z_log1p_Wind_GW_Elite_Near15", 4]),
    tibble(test = "LORO4", spec = "Panel48_EliteNear15xPost08_RegYr", dropped = rg, est = c_pan$est,  t_stat = c_pan$t,  p_val = c_pan$p),
    tibble(test = "LORO4", spec = "BP107_EliteNear15xPost08",         dropped = rg, est = c_bp$est,   t_stat = c_bp$t,   p_val = c_bp$p),
    tibble(test = "LORO4", spec = "IRTxEliteNear15_NO_YrXElite",      dropped = rg, est = c_int0$est, t_stat = c_int0$t, p_val = c_int0$p),
    tibble(test = "LORO4", spec = "IRTxEliteNear15_WITH_YrXElite",    dropped = rg, est = c_int1$est, t_stat = c_int1$t, p_val = c_int1$p)
  )
})

# 3. B=500 Randomization Inference
B <- 500
m_cs_obs   <- lm(Gen_Wind_Share ~ z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean + z_log_Pop_2000 + z_log_Area_sqkm, data = cs20)
obs_cs     <- summary(m_cs_obs)$coefficients["z_log1p_Wind_GW_Elite_Near15", 1]
se_cs      <- summary(m_cs_obs)$coefficients["z_log1p_Wind_GW_Elite_Near15", 2]
m_pan_obs  <- feols(Gen_Wind_Share ~ z_log1p_Wind_GW_Elite_Near15:Post2008 + z_Wind_CF_Mean:Post2008 + z_log_Pop_2000:Post2008 | State + CensusRegion^Year, data = p48, vcov = ~State, notes = FALSE)
c_pan_obs  <- get_ct(m_pan_obs, "z_log1p_Wind_GW_Elite_Near15")
m_int0_obs <- feols(Gen_Wind_Share ~ climate_irt_lag1 + climate_irt_lag1:z_log1p_Wind_GW_Elite_Near15 + climate_irt_lag1:z_Wind_CF_Mean + climate_irt_lag1:z_log_Pop_2000 | State + CensusRegion^Year, data = p48, vcov = ~State, notes = FALSE)
c_int0_obs <- get_ct(m_int0_obs, "z_log1p_Wind_GW_Elite_Near15")
m_int1_obs <- feols(Gen_Wind_Share ~ climate_irt_lag1 + climate_irt_lag1:z_log1p_Wind_GW_Elite_Near15 + climate_irt_lag1:z_Wind_CF_Mean + climate_irt_lag1:z_log_Pop_2000 + i(Year, z_log1p_Wind_GW_Elite_Near15) | State + CensusRegion^Year, data = p48, vcov = ~State, notes = FALSE)
c_int1_obs <- get_ct(m_int1_obs, "z_log1p_Wind_GW_Elite_Near15")
obs_pan <- c_pan_obs$est; obs_int0 <- c_int0_obs$est; obs_int1 <- c_int1_obs$est

irt_wide <- p48 %>% select(State, Year, climate_irt_lag1)
ri_cs <- numeric(B); ri_pan <- numeric(B); ri_int0 <- numeric(B); ri_int1 <- numeric(B)
st_map <- cs20$State
for (b in seq_len(B)) {
  perm_st <- sample(st_map)
  perm_df <- tibble(State = st_map, z_perm = cs20$z_log1p_Wind_GW_Elite_Near15[match(perm_st, st_map)])
  cs_b <- cs20 %>% left_join(perm_df, by = "State")
  ri_cs[b] <- coef(lm(Gen_Wind_Share ~ z_perm + z_Wind_CF_Mean + z_log_Pop_2000 + z_log_Area_sqkm, data = cs_b))["z_perm"]

  p_b <- p48 %>% left_join(perm_df, by = "State")
  cf_p <- coef(feols(Gen_Wind_Share ~ z_perm:Post2008 + z_Wind_CF_Mean:Post2008 + z_log_Pop_2000:Post2008 | State + CensusRegion^Year, data = p_b, notes = FALSE))
  ri_pan[b] <- cf_p[grep("z_perm", names(cf_p))[1]]

  perm_irt <- irt_wide %>% mutate(State = perm_st[match(State, st_map)]) %>% rename(irt_perm = climate_irt_lag1)
  p_i <- p48 %>% left_join(perm_irt, by = c("State", "Year"))
  cf0 <- coef(feols(Gen_Wind_Share ~ irt_perm + irt_perm:z_log1p_Wind_GW_Elite_Near15 + irt_perm:z_Wind_CF_Mean + irt_perm:z_log_Pop_2000 | State + CensusRegion^Year, data = p_i, notes = FALSE))
  ri_int0[b] <- cf0[grep("irt_perm:z_log1p_Wind_GW_Elite_Near15", names(cf0))[1]]
  cf1 <- coef(feols(Gen_Wind_Share ~ irt_perm + irt_perm:z_log1p_Wind_GW_Elite_Near15 + irt_perm:z_Wind_CF_Mean + irt_perm:z_log_Pop_2000 + i(Year, z_log1p_Wind_GW_Elite_Near15) | State + CensusRegion^Year, data = p_i, notes = FALSE))
  ri_int1[b] <- cf1[grep("irt_perm:z_log1p_Wind_GW_Elite_Near15", names(cf1))[1]]
}

ri_tbl <- tibble(
  spec = c("CS2020_EliteNear15_CtrlArea", "Panel48_EliteNear15xPost08_RegYr",
           "IRTxEliteNear15_NO_YrXElite", "IRTxEliteNear15_WITH_YrXElite"),
  obs_est = c(obs_cs, obs_pan, obs_int0, obs_int1),
  ri_p_2sided = c(
    (1 + sum(abs(ri_cs) >= abs(obs_cs))) / (B + 1),
    (1 + sum(abs(ri_pan) >= abs(obs_pan))) / (B + 1),
    (1 + sum(abs(ri_int0) >= abs(obs_int0))) / (B + 1),
    (1 + sum(abs(ri_int1) >= abs(obs_int1))) / (B + 1)
  ),
  B = B
)

sm_fn <- function(spec_nm, est, se, dof) {
  t_val <- est / se
  rv_q1 <- sensemakr::robustness_value(t_statistic = t_val, dof = dof, q = 1)
  rv_a  <- sensemakr::robustness_value(t_statistic = t_val, dof = dof, q = 1, alpha = 0.05)
  r2yd  <- sensemakr::partial_r2(t_statistic = t_val, dof = dof)
  tibble(spec = spec_nm, est = est, se = se, t_stat = t_val, dof = dof,
         partial_r2 = r2yd, RV_q1 = rv_q1, RV_qa05 = rv_a)
}

sm_tbl <- bind_rows(
  sm_fn("CS2020_EliteNear15_CtrlArea",      obs_cs,   se_cs,             df.residual(m_cs_obs)),
  sm_fn("Panel48_EliteNear15xPost08_RegYr", obs_pan,  c_pan_obs$se,   47),
  sm_fn("IRTxEliteNear15_NO_YrXElite",      obs_int0, c_int0_obs$se,  47),
  sm_fn("IRTxEliteNear15_WITH_YrXElite",    obs_int1, c_int1_obs$se,  47)
)

# Summarize LOSO & LORO and join with RI & sensemakr
stress_summ <- bind_rows(loso_rows, loro_rows) %>%
  group_by(test, spec) %>%
  summarise(
    min_est = min(est), max_est = max(est),
    min_t = min(t_stat), max_t = max(t_stat),
    max_p = max(p_val), worst_drop = dropped[which.max(p_val)],
    n_p05 = sum(p_val < 0.05), n_tot = n(),
    .groups = "drop"
  ) %>%
  left_join(ri_tbl, by = "spec") %>%
  left_join(sm_tbl %>% select(spec, partial_r2, RV_q1, RV_qa05), by = "spec")

write_csv(stress_summ, file.path(out_dir, "kill_x4_1d_stress_loso_loro_ri_sense.csv"))
write_csv(oos_tbl, file.path(out_dir, "kill_x4_1e_oos_prediction.csv"))

cat("\n=== STRESS SUMMARY (48/48 LOSO, 4/4 LORO, B=500 RI, SENSEMAKR) ===\n")
print(stress_summ, n = 20, width = 160)
cat("\n=== LORO DETAIL (DROP EACH OF 4 CENSUS REGIONS) ===\n")
print(loro_rows, n = 25, width = 140)
