#!/usr/bin/env Rscript
# ==============================================================================
# AWH Hunter 4 Deep Dive: Stress-Testing & Decomposing Top Candidate Findings
# STRICT DISCOVERY SAMPLE ONLY: in_discovery == TRUE (40 states, 1998-2016, N=760)
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(fixest)
})
setFixest_notes(FALSE)

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/outputs"

df <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel.rds") %>%
  filter(in_discovery == TRUE) %>%
  arrange(State, Year)

stopifnot(nrow(df) == 760L, length(unique(df$State)) == 40L, max(df$Year) == 2016L, all(!df$holdout_state))

state_meta <- read_csv(file.path(out_dir, "hunt4_00_state_transitions.csv"), show_col_types = FALSE)

df <- df %>%
  left_join(state_meta %>% select(State, ctrl98, first_rep_yr, first_dem_yr,
                                  clean_first_rep_yr, clean_first_dem_yr,
                                  always_rep, always_dem, dem_0514, flip2011, flip2011_persist),
            by = "State") %>%
  mutate(
    log_EPC     = log(EmissionsPerCapita_tCO2),
    log_ElecCO2 = log(Elec_CO2_pc),
    log_NonElec = log(NonElec_CO2_pc),
    log_CI      = log(CarbonIntensity_kg_per_MMBtu),
    log_EI      = log(EnergyIntensity_kBtu_per_2012USD),
    log_SO2     = log(Elec_SO2_pc + 1e-4),
    log_NOx     = log(Elec_NOx_pc + 1e-4),
    log_RGDPpc  = log(RealGDPPerCapita_2012USD),
    # Exact accounting decomposition of Elec_CO2_pc:
    # Elec_CO2_pc = (Gen_Total_MWh / (Pop_Thousands * 1000)) * Elec_CarbonIntensity_t_per_MWh
    Gen_Total_MWh_pc = Gen_Total_MWh / (Pop_Thousands * 1000),
    log_Gen_pc  = log(Gen_Total_MWh_pc),
    log_ElecCI  = log(Elec_CarbonIntensity_t_per_MWh),
    # Electricity retail consumption per capita (demand side vs generation side!)
    ElecCons_pc = ElecRetailCons_BBtu / Pop_Thousands,
    log_ElecCons_pc = log(ElecCons_pc),
    # Net electricity export ratio proxy: Gen / RetailCons
    Post2008    = as.integer(Year >= 2008L)
  ) %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    d_climate_irt = climate_irt - lag(climate_irt, 1),
    d_RPS         = RPS_binding - lag(RPS_binding, 1),
    d_EERS        = EERS_target - lag(EERS_target, 1),
    d_Mandate     = Pol_MandateCount - lag(Pol_MandateCount, 1),
    d_PolBin      = Pol_CleanBinaryCount_Balanced - lag(Pol_CleanBinaryCount_Balanced, 1),
    RPS_lag1      = lag(RPS_binding, 1),
    RPS_lag5      = lag(RPS_binding, 5),
    climate_irt_lag5 = lag(climate_irt, 5)
  ) %>%
  ungroup()

# ==============================================================================
# DEEP DIVE 1: CHECK EXACT SUNAB PRE-TRENDS & TEST POLICY RATCHET (FREEZE VS ROLLBACK)
# ==============================================================================
cat("\n================ DEEP DIVE 1: SUNAB PRE-TRENDS & POLICY RATCHET ================\n")

# Fix sunab pre-trend Wald test by inspecting actual coefficient names
df_rep_clean <- df %>% filter(State != "NE", is.na(ctrl98) | ctrl98 != "UnifiedRep") %>%
  mutate(cohort = ifelse(is.na(clean_first_rep_yr), 10000L, as.integer(clean_first_rep_yr)))
df_dem_all <- df %>% filter(State != "NE") %>%
  mutate(cohort = ifelse(is.na(first_dem_yr), 10000L, as.integer(first_dem_yr)))

m_test <- feols(climate_irt ~ sunab(cohort, Year, ref.p = -1) | State + Year, data = df_rep_clean, vcov = ~State)
cat("Actual sunab coef names (first 10):\n")
print(head(names(coef(m_test)), 10))

check_sunab_pre <- function(dat, y, label) {
  d <- dat %>% filter(!is.na(.data[[y]]))
  fit <- feols(as.formula(paste0(y, " ~ sunab(cohort, Year, ref.p = -1) | State + Year")), data = d, vcov = ~State)
  ct <- as.data.frame(coeftable(fit))
  ct$term <- rownames(ct)
  ct$k <- suppressWarnings(as.integer(gsub("^Year::", "", ct$term)))
  # Exact Wald test on k in -4, -3, -2
  keep_nms <- rownames(coeftable(fit))[ct$k %in% c(-4, -3, -2)]
  wt <- tryCatch(wald(fit, keep = paste0("^(", paste(gsub("([+\\-])", "\\\\\\1", keep_nms), collapse="|"), ")$"), print = FALSE),
                 error = function(e) NULL)
  pre_p <- if (is.list(wt)) wt$p else NA_real_
  att <- summary(fit, agg = "att")
  ac <- coeftable(att)
  get_k <- function(kk) { r <- ct %>% filter(k == kk); if(nrow(r)==1) r$Estimate else NA_real_ }
  tibble(spec = label, outcome = y,
         k_m4 = get_k(-4), k_m3 = get_k(-3), k_m2 = get_k(-2),
         pre_wald_p = pre_p,
         k_0 = get_k(0), k_1 = get_k(1), k_2 = get_k(2), k_3 = get_k(3), k_4 = get_k(4), k_5 = get_k(5),
         att = ac[1,1], att_se = ac[1,2], att_p = ac[1,4])
}

dd1_outcomes <- c("Ideology", "Polarization", "climate_irt", "Pol_CleanBinaryCount_Balanced",
                  "Pol_MandateCount", "RPS_binding", "EERS_target",
                  "log_EPC", "log_ElecCO2", "log_NonElec", "Elec_CarbonIntensity_t_per_MWh",
                  "Gen_Coal_Share", "Gen_Gas_Share", "Gen_WindSolar_Share")

dd1_rep <- map_dfr(dd1_outcomes, ~check_sunab_pre(df_rep_clean, .x, "RepFlip_Clean16_vsNeverRep"))
dd1_dem <- map_dfr(dd1_outcomes, ~check_sunab_pre(df_dem_all,   .x, "DemFlip_All12"))
dd1_tbl <- bind_rows(dd1_rep, dd1_dem)
write_csv(dd1_tbl, file.path(out_dir, "hunt4_dd1_sunab_pretrends.csv"))

cat("\n--- RepFlip_Clean16_vsNeverRep (with exact pre-trend k=-4,-3,-2 & Wald p) ---\n")
print(as.data.frame(dd1_rep %>% select(-spec) %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)
cat("\n--- DemFlip_All12 (with exact pre-trend k=-4,-3,-2 & Wald p) ---\n")
print(as.data.frame(dd1_dem %>% select(-spec) %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# Direct Policy Ratchet Test: annual policy changes (dY) in raw levels by regime!
cat("\n--- DIRECT POLICY RATCHET TEST: Raw Annual Policy Changes (dY) & % Negative Years ---\n")
ratchet_df <- df %>%
  filter(!is.na(LegControl)) %>%
  mutate(
    rel_rep = Year - first_rep_yr,
    rel_dem = Year - first_dem_yr,
    regime = case_when(
      !is.na(rel_rep) & rel_rep >= 0 & rel_rep <= 4 & UnifiedRep == 1 ~ "PostRepFlip(k=0..4,inRep)",
      !is.na(rel_dem) & rel_dem >= 0 & rel_dem <= 4 & UnifiedDem == 1 ~ "PostDemFlip(k=0..4,inDem)",
      always_rep ~ "AlwaysRep",
      always_dem ~ "AlwaysDem",
      UnifiedRep == 1 ~ "OtherUnifiedRep",
      UnifiedDem == 1 ~ "OtherUnifiedDem",
      TRUE ~ "Split"
    )
  )

ratchet_summ <- ratchet_df %>%
  group_by(regime) %>%
  summarise(
    n_obs = n(),
    mean_d_irt   = mean(d_climate_irt, na.rm = TRUE),
    pct_neg_irt  = mean(d_climate_irt < -0.05, na.rm = TRUE) * 100,
    pct_pos_irt  = mean(d_climate_irt > 0.05, na.rm = TRUE) * 100,
    mean_d_RPS   = mean(d_RPS, na.rm = TRUE),
    pct_neg_RPS  = mean(d_RPS < -0.1, na.rm = TRUE) * 100,
    pct_pos_RPS  = mean(d_RPS > 0.1, na.rm = TRUE) * 100,
    mean_d_EERS  = mean(d_EERS, na.rm = TRUE),
    mean_d_Mand  = mean(d_Mandate, na.rm = TRUE),
    mean_d_Bin   = mean(d_PolBin, na.rm = TRUE),
    .groups = "drop"
  )
write_csv(ratchet_summ, file.path(out_dir, "hunt4_dd1_policy_ratchet_raw.csv"))
print(as.data.frame(ratchet_summ %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# Also check BEFORE vs AFTER within the SAME flipping states!
cat("\n--- WITHIN-FLIPPER BEFORE vs AFTER ANNUAL CHANGE (d_climate_irt, d_RPS, d_EERS, d_Mandate) ---\n")
within_rep <- df %>%
  filter(!is.na(clean_first_rep_yr)) %>%
  mutate(k = Year - clean_first_rep_yr,
         win = case_when(k >= -4 & k <= -1 ~ "Pre(-4..-1)",
                         k >= 0  & k <= 4  ~ "Post(0..+4)",
                         TRUE ~ NA_character_)) %>%
  filter(!is.na(win)) %>%
  group_by(win) %>%
  summarise(n = n(), d_irt = mean(d_climate_irt, na.rm=TRUE),
            d_RPS = mean(d_RPS, na.rm=TRUE), d_EERS = mean(d_EERS, na.rm=TRUE),
            d_Mand = mean(d_Mandate, na.rm=TRUE), d_Bin = mean(d_PolBin, na.rm=TRUE),
            pct_drop_irt = mean(d_climate_irt < -0.05, na.rm=TRUE)*100,
            pct_drop_RPS = mean(d_RPS < -0.1, na.rm=TRUE)*100, .groups="drop") %>%
  mutate(flip_type = "CleanRepFlip16")

within_dem <- df %>%
  filter(!is.na(first_dem_yr)) %>%
  mutate(k = Year - first_dem_yr,
         win = case_when(k >= -4 & k <= -1 ~ "Pre(-4..-1)",
                         k >= 0  & k <= 4  ~ "Post(0..+4)",
                         TRUE ~ NA_character_)) %>%
  filter(!is.na(win)) %>%
  group_by(win) %>%
  summarise(n = n(), d_irt = mean(d_climate_irt, na.rm=TRUE),
            d_RPS = mean(d_RPS, na.rm=TRUE), d_EERS = mean(d_EERS, na.rm=TRUE),
            d_Mand = mean(d_Mandate, na.rm=TRUE), d_Bin = mean(d_PolBin, na.rm=TRUE),
            pct_drop_irt = mean(d_climate_irt < -0.05, na.rm=TRUE)*100,
            pct_drop_RPS = mean(d_RPS < -0.1, na.rm=TRUE)*100, .groups="drop") %>%
  mutate(flip_type = "DemFlip12")

print(as.data.frame(bind_rows(within_rep, within_dem) %>%
  select(flip_type, everything()) %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# ==============================================================================
# DEEP DIVE 2: DECOMPOSE THE POST-2008 STRUCTURAL BREAK (Base_Ideology * Post2008)
# ==============================================================================
cat("\n================ DEEP DIVE 2: POST-2008 SHALE/POLARIZATION DECOMPOSITION ================\n")

# Exact identity check: log_ElecCO2 = log_Gen_pc + log_ElecCI
decomp_outcomes <- c("climate_irt", "RPS_binding", "EERS_target",
                     "log_ElecCO2", "log_Gen_pc", "log_ElecCI", "log_ElecCons_pc", "Elec_CO2_pc",
                     "log_EPC", "EmissionsPerCapita_tCO2", "log_NonElec", "log_SO2", "Elec_SO2_pc",
                     "Gen_Coal_Share", "Gen_Gas_Share", "Gen_Wind_Share", "Gen_Solar_Share", "Gen_WindSolar_Share")

dd2_rows <- map_dfr(decomp_outcomes, function(y) {
  # Model 1: Base TWFE (Base_Ideology * Post2008 | State + Year)
  f1 <- feols(as.formula(paste0(y, " ~ Base_Ideology:Post2008 | State + Year")), data = df, vcov = ~State)
  # Model 2: + CensusRegion x Year FE
  f2 <- feols(as.formula(paste0(y, " ~ Base_Ideology:Post2008 | State + CensusRegion^Year")), data = df, vcov = ~State)
  # Model 3: + Base_CoalGen_Share:Post2008 + NREL_Wind_MeanCF:Post2008 + Base_FossilProd_pc:Post2008
  f3 <- feols(as.formula(paste0(y, " ~ Base_Ideology:Post2008 + Base_CoalGen_Share:Post2008 + NREL_Wind_MeanCF:Post2008 + Base_FossilProd_pc:Post2008 | State + Year")),
              data = df, vcov = ~State)
  # Model 4: Both Region^Year AND Geography/Resource controls!
  f4 <- feols(as.formula(paste0(y, " ~ Base_Ideology:Post2008 + Base_CoalGen_Share:Post2008 + NREL_Wind_MeanCF:Post2008 + Base_FossilProd_pc:Post2008 | State + CensusRegion^Year")),
              data = df, vcov = ~State)
  g <- function(f) { ct <- coeftable(f)["Base_Ideology:Post2008", ]; c(ct[1], ct[2], ct[4]) }
  r1 <- g(f1); r2 <- g(f2); r3 <- g(f3); r4 <- g(f4)
  tibble(outcome = y,
         m1_est = r1[1], m1_p = r1[3],
         m2_reg_est = r2[1], m2_reg_p = r2[3],
         m3_geo_est = r3[1], m3_geo_p = r3[3],
         m4_both_est = r4[1], m4_both_se = r4[2], m4_both_p = r4[3])
})
write_csv(dd2_rows, file.path(out_dir, "hunt4_dd2_post2008_decomposition.csv"))
print(as.data.frame(dd2_rows %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# Print year-by-year trajectory of Base_Ideology (ref = 2007) for key variables
cat("\n--- YEAR-BY-YEAR DIVERGENCE (Base_Ideology x Year, ref = 2007, State + Year FE) ---\n")
yby <- read_csv(file.path(out_dir, "hunt4_04_year_by_year_slopes.csv"), show_col_types = FALSE) %>%
  filter(model == "TWFE_BaseIdeology_ref2007",
         outcome %in% c("climate_irt", "RPS_binding", "Gen_Wind_Share", "Gen_Gas_Share", "Gen_Coal_Share", "log_ElecCO2", "log_SO2")) %>%
  select(outcome, Year, est) %>%
  pivot_wider(names_from = outcome, values_from = est) %>%
  arrange(Year)
print(as.data.frame(yby %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# ==============================================================================
# DEEP DIVE 3: STRESS-TEST climate_irt & RPS -> log_ElecCO2 (LONG LAGS / LONG DIFFS)
# ==============================================================================
cat("\n================ DEEP DIVE 3: STRESS-TEST climate_irt / RPS -> log_ElecCO2 ================\n")

dd3_specs <- list(
  list(nm = "TWFE_StateYear",       fml = "y ~ x | State + Year"),
  list(nm = "TWFE_RegionYear",      fml = "y ~ x | State + CensusRegion^Year"),
  list(nm = "TWFE_DivisionYear",    fml = "y ~ x | State + CensusDivision^Year"),
  list(nm = "TWFE_StateTrends",     fml = "y ~ x | State[Year] + Year"),
  list(nm = "TWFE_BaseIdeo_x_Yr",   fml = "y ~ x + i(Year, Base_Ideology) | State + Year"),
  list(nm = "TWFE_BaseCoal_x_Yr",   fml = "y ~ x + i(Year, Base_CoalGen_Share) + i(Year, NREL_Wind_MeanCF) | State + Year"),
  list(nm = "TWFE_Controls_RGDP",   fml = "y ~ x + log_RGDPpc + GDP_Manufacturing_Share + GDP_MiningOilGas_Share | State + Year")
)

dd3_rows <- list()
for (xcol in c("climate_irt_lag1", "climate_irt_lag3", "climate_irt_lag5", "RPS_lag1", "RPS_lag5")) {
  for (ycol in c("log_ElecCO2", "log_Gen_pc", "log_ElecCI", "log_ElecCons_pc", "log_EPC", "Gen_WindSolar_Share", "Gen_Coal_Share", "Gen_Gas_Share")) {
    d_tmp <- df %>% mutate(y = .data[[ycol]], x = .data[[xcol]]) %>% filter(!is.na(y), !is.na(x))
    for (sp in dd3_specs) {
      fit <- tryCatch(feols(as.formula(sp$fml), data = d_tmp, vcov = ~State), error = function(e) NULL)
      if (is.null(fit)) next
      ct <- coeftable(fit)["x", ]
      dd3_rows[[length(dd3_rows) + 1]] <- tibble(
        exposure = xcol, outcome = ycol, spec = sp$nm, n_obs = nobs(fit),
        est = ct[1], se = ct[2], pval = ct[4]
      )
    }
  }
}
dd3_df <- bind_rows(dd3_rows)
write_csv(dd3_df, file.path(out_dir, "hunt4_dd3_policy_emissions_stresstest.csv"))

print(as.data.frame(dd3_df %>%
  filter(exposure %in% c("climate_irt_lag1", "climate_irt_lag3", "RPS_lag5"),
         outcome %in% c("log_ElecCO2", "log_Gen_pc", "log_ElecCI", "log_ElecCons_pc", "log_EPC", "Gen_WindSolar_Share")) %>%
  select(exposure, outcome, spec, est, se, pval) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# DEEP DIVE 4: AUDIT MODULE 5 ASYMMETRIC FD (StateYearFE & Outliers)
# ==============================================================================
cat("\n================ DEEP DIVE 4: AUDIT ASYMMETRIC FIRST DIFFERENCES ================\n")
as5 <- read_csv(file.path(out_dir, "hunt4_05_asymmetric_changes.csv"), show_col_types = FALSE)

cat("--- Compare YearFE vs StateYearFE for d_Ideology -> Policy outcomes ---\n")
print(as.data.frame(as5 %>%
  filter(shock == "d_Ideology",
         outcome %in% c("climate_irt", "Pol_CleanBinaryCount_Balanced", "Pol_MandateCount", "RPS_binding", "EERS_target")) %>%
  select(outcome, horizon, fe_spec, b_pos, p_pos, b_neg_abs, p_neg_abs, asym_diff, asym_p) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

cat("\n--- Compare YearFE vs StateYearFE for d_Polarization & d_Reps -> Coal/Gas/SO2/NOx (horizon 3) ---\n")
print(as.data.frame(as5 %>%
  filter(shock %in% c("d_Polarization", "d_Reps"), horizon %in% c(0, 3),
         outcome %in% c("Gen_Coal_Share", "Gen_Gas_Share", "log_SO2", "log_NOx", "log_ElecCO2")) %>%
  select(shock, outcome, horizon, fe_spec, b_pos, p_pos, b_neg_abs, p_neg_abs, asym_diff, asym_p) %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

cat("\n--- Top 10 largest |d_Polarization| and |d_Reps| shocks (outlier check!) ---\n")
print(as.data.frame(df %>% arrange(desc(abs(d_Polarization))) %>%
  select(State, Year, LegControl, d_Ideology, d_Polarization, d_Reps, d_Dems, Gen_Coal_Share, Gen_Gas_Share) %>%
  head(12) %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)
