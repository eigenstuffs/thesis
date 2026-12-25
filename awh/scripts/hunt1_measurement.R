#!/usr/bin/env Rscript
# ==============================================================================
# AWH (APSR Win Hunt) - Hunter 1: Measurement & Coding Auditor
# STRICT HOLDOUT DISCIPLINE:
#   All statistical analyses run STRICTLY on in_discovery == TRUE
#   (40 discovery states, years 1998-2016, N = 760; B&W 2000-2016, N = 680).
#   Holdout states (AZ, DE, HI, MS, NH, NY, OH, OR, SC, WI) and Year >= 2017
#   are NEVER touched.
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(zoo)
})

options(scipen = 999, width = 150)

repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir   <- file.path(repo_root, "awh/outputs")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# ==============================================================================
# 0. LOAD DATA & ENFORCE STRICT HOLDOUT FILTER
# ==============================================================================
panel_all <- readRDS(file.path(repo_root, "awh/data_cache/master_panel.rds"))
disc <- panel_all %>%
  filter(in_discovery == TRUE) %>%
  arrange(State, Year)

# Hard assertions on holdout lock
stopifnot(nrow(disc) == 760L)
stopifnot(n_distinct(disc$State) == 40L)
stopifnot(min(disc$Year) == 1998L, max(disc$Year) == 2016L)
stopifnot(!any(disc$holdout_state))
stopifnot(!any(disc$holdout_wave))
disc_states <- sort(unique(disc$State))
rm(panel_all) # prevent any accidental use of holdout rows

# Compute additional lags for ChamberGap, RepSD, DemSD strictly within discovery states
# Also build thesis raw Score, CI_Score, EE_Score + balanced Mandate/Incentive counts
thesis_all_22 <- c(
  "climate_action_plan_21", "netmeter_yearadopted_21", "pace_21", "w_ee_21",
  "w_environment_solar_taxcredit_21", "w_low_income_ee_21", "public_building_standards",
  "w4_electric_decoupling_21", "w4_gas_decoupling_21", "w_gg_rr_21",
  "environment_ca_car_emissions_standards_21", "environment_preemption_naturalgasbans",
  "w4_environment_state_rps_21", "w_ghg_targets_21", "community_solar",
  "environment_ghg_cap_21", "environment_publicbenefit_funds_21", "fgd_21",
  "ghg_standards_21", "w_complete_streets_21", "w_environment_state_nepas_21", "w_mgpo_21"
)
thesis_ci_11 <- c(
  "community_solar", "fgd_21", "netmeter_yearadopted_21", "w_mgpo_21",
  "w4_environment_state_rps_21", "w_gg_rr_21", "w_environment_solar_taxcredit_21",
  "environment_ghg_cap_21", "w_ghg_targets_21", "environment_preemption_naturalgasbans",
  "ghg_standards_21"
)
thesis_ee_6 <- c(
  "public_building_standards", "w_complete_streets_21", "w_ee_21",
  "w_low_income_ee_21", "w4_electric_decoupling_21", "w4_gas_decoupling_21"
)
# Balanced (1998-2016 zero-NA) Mandate vs Incentive/Efficiency counts
mandate_bal <- c("w4_environment_state_rps_21", "ghg_standards_21", "w_ghg_targets_21",
                 "fgd_21", "w_mgpo_21", "w_gg_rr_21")
incentive_bal <- c("w_ee_21", "w4_electric_decoupling_21", "w4_gas_decoupling_21",
                   "w_complete_streets_21", "pace_21", "w_environment_solar_taxcredit_21",
                   "netmeter_yearadopted_21", "environment_publicbenefit_funds_21",
                   "climate_action_plan_21")

disc <- disc %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    ChamberGap_lag1 = lag(ChamberGap, 1),
    ChamberGap_lag2 = lag(ChamberGap, 2),
    RepSD_lag1      = lag(RepSD, 1),
    RepSD_lag2      = lag(RepSD, 2),
    DemSD_lag1      = lag(DemSD, 1),
    DemSD_lag2      = lag(DemSD, 2)
  ) %>%
  ungroup() %>%
  mutate(
    log_EPC     = log(EmissionsPerCapita_tCO2),
    log_CI      = log(CarbonIntensity_kg_per_MMBtu),
    log_EI      = log(EnergyIntensity_kBtu_per_2012USD),
    log_RGDPpc  = log(RealGDPPerCapita_2012USD),
    log_CGDPpc  = log(CurrentGDPPerCapita_USD),
    log_Defl    = log(StateGDPDeflator),
    log_ElecCO2 = log(Elec_CO2_pc),
    log_NonElec = ifelse(NonElec_CO2_pc > 0, log(NonElec_CO2_pc), NA_real_),
    kaya_real_diff = log_EPC - (log_CI + log_EI + log_RGDPpc),
    kaya_curr_diff = log_EPC - (log_CI + log_EI + log_CGDPpc),
    CI_denom_BBtu  = (TotalCO2_SEDS_MMT * 1e6) / CarbonIntensity_kg_per_MMBtu,
    elec_gen_retail_ratio = (Gen_Total_MWh * 3.41214 / 1000) / ElecRetailCons_BBtu,
    log_elec_gen_retail   = log(elec_gen_retail_ratio),
    # Thesis raw scores (matching replication_policy.qmd)
    Thesis_Score    = rowSums(across(all_of(thesis_all_22)), na.rm = TRUE),
    Thesis_CI_Score = rowSums(across(all_of(thesis_ci_11)), na.rm = TRUE),
    Thesis_EE_Score = rowSums(across(all_of(thesis_ee_6)), na.rm = TRUE),
    Pol_MandateCount_Bal      = rowSums(across(all_of(mandate_bal), ~as.integer(.x > 0))),
    Pol_IncentiveEffCount_Bal = rowSums(across(all_of(incentive_bal), ~as.integer(.x > 0)))
  )

cat("==============================================================================\n")
cat("HUNTER 1: MEASUREMENT & CODING AUDIT (DISCOVERY ONLY: 40 states, 1998-2016)\n")
cat("==============================================================================\n\n")

# ==============================================================================
# PART 1: KAYA IDENTITY & REAL vs CURRENT GDP AUDIT
# ==============================================================================
cat("------------------------------------------------------------------------------\n")
cat("PART 1: KAYA IDENTITY, INTERSTATE ELECTRICITY LEAKAGE, & GDP DEFLATOR AUDIT\n")
cat("------------------------------------------------------------------------------\n")

# 1A. Variance decomposition & exact mechanical diagnostics
kaya_diag <- disc %>%
  mutate(
    implied_cons_BBtu = EnergyIntensity_kBtu_per_2012USD * RealGDP_M2012USD / 1000,
    ratio_EI_Cons     = (EnergyIntensity_kBtu_per_2012USD * RealGDP_M2012USD) / Cons_Total_BBtu,
    ratio_CO2_CI_Cons = TotalCO2_SEDS_MMT / (CarbonIntensity_kg_per_MMBtu * Cons_Total_BBtu / 1e6)
  )

# Between vs Within SD of kaya_real_diff and log_Defl
decomp_var <- function(df, var) {
  x <- df[[var]]
  st_means <- ave(x, df$State, FUN = function(z) mean(z, na.rm = TRUE))
  yr_means <- ave(x, df$Year, FUN = function(z) mean(z, na.rm = TRUE))
  resid_tw <- resid(feols(as.formula(paste(var, "~ 1 | State + Year")), data = df))
  tibble(
    variable = var,
    mean = mean(x, na.rm = TRUE),
    sd_total = sd(x, na.rm = TRUE),
    sd_between_state = sd(tapply(x, df$State, mean, na.rm = TRUE), na.rm = TRUE),
    sd_within_state  = sd(x - st_means, na.rm = TRUE),
    sd_within_twfe   = sd(resid_tw, na.rm = TRUE),
    min = min(x, na.rm = TRUE),
    max = max(x, na.rm = TRUE)
  )
}

kaya_var_tbl <- bind_rows(
  decomp_var(kaya_diag, "kaya_real_diff"),
  decomp_var(kaya_diag, "kaya_curr_diff"),
  decomp_var(kaya_diag, "log_Defl"),
  decomp_var(kaya_diag, "log_EPC"),
  decomp_var(kaya_diag, "log_CI"),
  decomp_var(kaya_diag, "log_EI"),
  decomp_var(kaya_diag, "log_RGDPpc"),
  decomp_var(kaya_diag, "log_CGDPpc")
)
print(kaya_var_tbl, width = 140)
write.csv(kaya_var_tbl, file.path(out_dir, "hunt1_kaya_diagnostics.csv"), row.names = FALSE)

cat(sprintf("\nExact EI identity check: (EI * RealGDP) / Cons_Total_BBtu -> range [%.6f, %.6f], SD = %.6f\n",
            min(kaya_diag$ratio_EI_Cons, na.rm=T), max(kaya_diag$ratio_EI_Cons, na.rm=T),
            sd(kaya_diag$ratio_EI_Cons, na.rm=T)))
cat(sprintf("Production-vs-Consumption CO2/Energy gap: TotalCO2 / (CI * Cons_Total_BBtu) -> range [%.4f, %.4f], mean = %.4f\n",
            min(kaya_diag$ratio_CO2_CI_Cons, na.rm=T), max(kaya_diag$ratio_CO2_CI_Cons, na.rm=T),
            mean(kaya_diag$ratio_CO2_CI_Cons, na.rm=T)))
cat(sprintf("Correlation(ratio_CO2_CI_Cons, elec_gen_retail_ratio) = %.4f (in logs: %.4f)\n",
            cor(kaya_diag$ratio_CO2_CI_Cons, kaya_diag$elec_gen_retail_ratio, use="complete.obs"),
            cor(kaya_diag$kaya_real_diff, kaya_diag$log_elec_gen_retail, use="complete.obs")))

# Within-state correlation (TWFE demeaned) between kaya_real_diff and log_elec_gen_retail
m_leak_twfe <- feols(kaya_real_diff ~ log_elec_gen_retail | State + Year, data = kaya_diag, vcov = ~State)
cat(sprintf("TWFE (State+Year) kaya_real_diff ~ log(elec_gen/retail): beta = %.4f (SE = %.4f, p = %.2e, within-R2 = %.4f)\n",
            coef(m_leak_twfe)[1], se(m_leak_twfe)[1], pvalue(m_leak_twfe)[1], fitstat(m_leak_twfe, "wr2")$wr2))

# Check which states drive within-TWFE variation in StateGDPDeflator (commodity boom states!)
defl_resid <- kaya_diag %>%
  mutate(defl_tw = resid(feols(log_Defl ~ 1 | State + Year, data = kaya_diag))) %>%
  group_by(State) %>%
  summarise(
    sd_defl_tw = sd(defl_tw),
    min_defl_tw = min(defl_tw),
    max_defl_tw = max(defl_tw),
    mean_mining_gdp = mean(GDP_MiningOilGas_Share, na.rm = TRUE),
    mean_fossil_pc  = mean(FossilProd_pc_MMBtu, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(sd_defl_tw))
cat("\nTop 10 states by within-TWFE SD of StateGDPDeflator (commodity deflator distortion!):\n")
print(head(defl_resid, 10), width = 140)

# 1B. TWFE Regressions: Real GDP vs Current GDP vs No GDP vs RegionxYear FE
kaya_outcomes <- c("log_EPC", "log_CI", "log_EI", "log_ElecCO2", "log_NonElec", "kaya_real_diff", "log_Defl")

pol_specs <- list(
  "IdeoPol_L0" = c("Ideology", "Polarization"),
  "IdeoPol_L1" = c("Ideology_lag1", "Polarization_lag1"),
  "IdeoPol_L2" = c("Ideology_lag2", "Polarization_lag2"),
  "DemRepUR_L0" = c("Dems", "Reps", "UnifiedRep"),
  "DemRepUR_L1" = c("Dems_lag1", "Reps_lag1", "UnifiedRep_lag1"),
  "DemRepUR_L2" = c("Dems_lag2", "Reps_lag2", "UnifiedRep_lag2"),
  "DemRep_ThesisMixL1" = c("Dems_lag1", "Reps_lag1", "UnifiedRep"), # exact thesis spec in replication_models.qmd!
  "IdeoOnly_L1" = c("Ideology_lag1"),
  "PolOnly_L1"  = c("Polarization_lag1"),
  "RepsOnly_L1" = c("Reps_lag1"),
  "DemsOnly_L1" = c("Dems_lag1"),
  "UROnly_L1"   = c("UnifiedRep_lag1")
)

gdp_regimes <- list(
  "CurrentGDP_SY"   = list(ctrl = "log_CGDPpc", fe = "State + Year"),
  "RealGDP_SY"      = list(ctrl = "log_RGDPpc", fe = "State + Year"),
  "NoGDP_SY"        = list(ctrl = NULL,         fe = "State + Year"),
  "RealAndDefl_SY"  = list(ctrl = "log_RGDPpc + log_Defl", fe = "State + Year"),
  "NoGDP_SRY"       = list(ctrl = NULL,         fe = "State + CensusRegion^Year"),
  "RealGDP_SRY"     = list(ctrl = "log_RGDPpc", fe = "State + CensusRegion^Year")
)

run_kaya_cell <- function(dv, spec_name, rhs_vars, reg_name, reg_info, df) {
  # skip regressing log_Defl on log_Defl
  if (dv == "log_Defl" && !is.null(reg_info$ctrl) && grepl("Defl|CGDP", reg_info$ctrl)) return(NULL)
  rhs_str <- paste(c(rhs_vars, reg_info$ctrl), collapse = " + ")
  fml <- as.formula(paste(dv, "~", rhs_str, "|", reg_info$fe))
  m_st  <- tryCatch(feols(fml, data = df, vcov = ~State), error = function(e) NULL)
  if (is.null(m_st)) return(NULL)
  m_tw  <- feols(fml, data = df, vcov = ~State + Year)
  m_reg <- feols(fml, data = df, vcov = ~CensusRegion)
  ct_st  <- coeftable(m_st)
  ct_tw  <- coeftable(m_tw)
  ct_reg <- coeftable(m_reg)
  tibble(
    DV = dv,
    Spec = spec_name,
    Regime = reg_name,
    Term = rownames(ct_st),
    N = nobs(m_st),
    Est = ct_st[, 1],
    SE_State = ct_st[, 2],
    p_State  = ct_st[, 4],
    SE_TW    = ct_tw[, 2],
    p_TW     = ct_tw[, 4],
    SE_4Reg  = ct_reg[, 2],
    p_4Reg   = ct_reg[, 4],
    WithinR2 = as.numeric(fitstat(m_st, "wr2")$wr2)
  )
}

kaya_res <- expand_grid(
  dv = kaya_outcomes,
  spec = names(pol_specs),
  regime = names(gdp_regimes)
) %>%
  pmap_dfr(function(dv, spec, regime) {
    run_kaya_cell(dv, spec, pol_specs[[spec]], regime, gdp_regimes[[regime]], disc)
  })

write.csv(kaya_res, file.path(out_dir, "hunt1_kaya_twfe.csv"), row.names = FALSE)

cat("\n--- KAYA KEY COMPARISON: log_EPC, log_CI, log_EI across CurrentGDP vs RealGDP vs NoGDP (Lag 1, State-clustered) ---\n")
kaya_key <- kaya_res %>%
  filter(DV %in% c("log_EPC", "log_CI", "log_EI"),
         Spec %in% c("IdeoPol_L1", "DemRepUR_L1", "DemRep_ThesisMixL1"),
         Regime %in% c("CurrentGDP_SY", "RealGDP_SY", "NoGDP_SY", "RealGDP_SRY", "NoGDP_SRY"),
         !grepl("log_", Term)) %>%
  mutate(across(c(Est, SE_State, p_State, p_TW, p_4Reg), ~round(.x, 4)))
print(kaya_key %>% select(DV, Spec, Regime, Term, Est, SE_State, p_State, p_TW, p_4Reg), n = 90, width = 150)

cat("\n--- CHECK COEFFICIENT ON log_RGDPpc vs log_Defl IN RealAndDefl_SY ---\n")
print(kaya_res %>%
        filter(DV %in% c("log_EPC", "log_CI", "log_EI"),
               Spec == "IdeoPol_L1", Regime == "RealAndDefl_SY") %>%
        select(DV, Term, Est, SE_State, p_State, WithinR2) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), n = 20, width = 140)

cat("\n--- CHECK ALL KAYA RESULTS WITH p_State < 0.05 (political terms only) ---\n")
print(kaya_res %>%
        filter(!grepl("log_", Term), p_State < 0.05) %>%
        select(DV, Spec, Regime, Term, Est, SE_State, p_State, p_TW) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))) %>%
        arrange(DV, p_State), n = 60, width = 140)


# ==============================================================================
# PART 2: BERGQUIST & WARSHAW (2023) log(x + 1e-9) DISTORTION & NA-vs-ZERO AUDIT
# ==============================================================================
cat("\n------------------------------------------------------------------------------\n")
cat("PART 2: BERGQUIST & WARSHAW (2023) log(x + 1e-9) & NA-vs-ZERO AUDIT\n")
cat("------------------------------------------------------------------------------\n")

bw_env <- new.env()
load(file.path(repo_root, "awh/data_cache/repo_data/replication/cleaned_data_for_analysis.Rda"), envir = bw_env)

# STRICTLY filter B&W data to discovery states & 2000-2016 (matching B&W dropping 1999)
bw_disc <- bw_env$analysis2 %>%
  filter(year >= 2000L, year <= 2016L, abb %in% disc_states) %>%
  select(-any_of("State")) %>%
  rename(State = abb, Year = year) %>%
  left_join(
    disc %>% select(
      State, Year, CensusRegion,
      Gen_Total_MWh, Gen_Coal_MWh, Gen_Gas_MWh, Gen_Wind_MWh, Gen_Solar_MWh, Gen_WindSolar_MWh,
      Gen_Coal_Share, Gen_Gas_Share, Gen_Wind_Share, Gen_Solar_Share, Gen_WindSolar_Share,
      Gen_Wind_MWh_pc, Gen_Solar_MWh_pc, Gen_WindSolar_MWh_pc, Gen_Coal_MWh_pc, Gen_Gas_MWh_pc,
      Prod_Coal_BBtu, Prod_Gas_BBtu, CoalProd_pc_MMBtu, GasProd_pc_MMBtu,
      Elec_CO2_pc, EmissionsPerCapita_tCO2, Pop_Thousands
    ),
    by = c("State", "Year")
  ) %>%
  mutate(
    # Standardize climate_lag1 strictly within discovery sample (for clean 1-SD effect interpretation)
    climate_lag1_z = as.numeric(scale(climate_lag1)),
    region_year = paste(CensusRegion, Year, sep = "_"),
    # Clean zero-filled versions of B&W share variables (fixing EIA missing-row NAs!)
    # Note: clamp rare tiny negative net-generation station-use values (-1.3e-6%) to 0 for PPML/log/share comparisons
    windgen_clean_share  = pmax(replace_na(windgen_current, 0), 0),
    solargen_clean_share = pmax(replace_na(solargen_current, 0), 0),
    coalgen_clean_share  = pmax(replace_na(coalgen_current, 0), 0),
    gasgen_clean_share   = pmax(replace_na(gasgen_current, 0), 0),
    coalprod_clean_share = pmax(coalprod_current, 0),
    gasprod_clean_share  = pmax(gasprod_current, 0),
    coalcons_clean_share = pmax(coalcons.enduse_current, 0),
    solarcons_clean_share = pmax(solarcons.enduse_current, 0),
    windcons_clean_share  = pmax(windcons.enduse_current, 0),
    # Per-capita physical outcomes (clamped at 0 for tiny negative station-use)
    wind_mwh_pc  = pmax(Gen_Wind_MWh_pc, 0),
    solar_mwh_pc = pmax(Gen_Solar_MWh_pc, 0),
    coal_mwh_pc  = pmax(Gen_Coal_MWh_pc, 0),
    gas_mwh_pc   = pmax(Gen_Gas_MWh_pc, 0),
    coalprod_pc  = pmax(CoalProd_pc_MMBtu, 0),
    gasprod_pc   = pmax(GasProd_pc_MMBtu, 0)
  )

stopifnot(nrow(bw_disc) == 680L)
stopifnot(n_distinct(bw_disc$State) == 40L)

# Check which variables triggered B&W's exact `min(...) == 0` rule in discovery vs full B&W logic
bw_targets <- tribble(
  ~outcome_label,        ~bw_var,                   ~clean_share_var,        ~pc_level_var,            ~bw_used_1e9,
  "Wind elec. gen.",     "windgen_current",         "windgen_clean_share",   "wind_mwh_pc",            TRUE,
  "Solar elec. gen.",    "solargen_current",        "solargen_clean_share",  "solar_mwh_pc",           FALSE, # min < 0 in raw!
  "Coal elec. gen.",     "coalgen_current",         "coalgen_clean_share",   "coal_mwh_pc",            TRUE,
  "Gas elec. gen.",      "gasgen_current",          "gasgen_clean_share",    "gas_mwh_pc",             FALSE, # min < 0 in raw!
  "Coal energy prod.",   "coalprod_current",        "coalprod_clean_share",  "coalprod_pc",            TRUE,
  "Gas energy prod.",    "gasprod_current",         "gasprod_clean_share",   "gasprod_pc",             TRUE,
  "End-use coal cons.",  "coalcons.enduse_current", "coalcons_clean_share",  NA_character_,            TRUE,
  "End-use solar cons.", "solarcons.enduse_current","solarcons_clean_share", NA_character_,            TRUE,
  "End-use wind cons.",  "windcons.enduse_current", "windcons_clean_share",  NA_character_,            TRUE,
  "Ren. elec. gen.",     "renewgen_current",        "renewgen_current",      NA_character_,            FALSE,
  "Fossil fuel cons.",   "ffcons_current",          "ffcons_current",        NA_character_,            FALSE,
  "Ren. energy cons.",   "renewcons_current",       "renewcons_current",     NA_character_,            FALSE,
  "CO2 elec. pc",        "co2percapita_current",    "Elec_CO2_pc",           "Elec_CO2_pc",            FALSE,
  "CO2 total pc",        "co2totaleiapercapita_current", "EmissionsPerCapita_tCO2", "EmissionsPerCapita_tCO2", FALSE,
  "Electricity price",   "electricityprice_current","electricityprice_current", NA_character_,         FALSE,
  "GDP per capita",      "gdppercapita_current",    "gdppercapita_current",  NA_character_,            FALSE,
  "Jobs per capita",     "jobspercapita_current",   "jobspercapita_current", NA_character_,            FALSE,
  "Wages per worker",    "wagesperworker_current",  "wagesperworker_current",NA_character_,            FALSE
)

fit_bw_method <- function(df, y_vec, method, fe_spec, is_poisson = FALSE) {
  tmp <- df %>% mutate(.y = y_vec) %>% filter(!is.na(.y), is.finite(.y), !is.na(climate_lag1_z))
  if (nrow(tmp) < 30 || sd(tmp$.y) == 0) return(NULL)
  fml <- as.formula(paste(".y ~ climate_lag1_z |", fe_spec))
  m <- tryCatch({
    if (is_poisson) feglm(fml, data = tmp, family = poisson(), vcov = ~State)
    else feols(fml, data = tmp, vcov = ~State)
  }, error = function(e) NULL)
  if (is.null(m)) return(NULL)
  # Also compute two-way clustered SE matching B&W's vcov (~State + Year or ~State + region_year)
  tw_vcov <- if (grepl("region_year", fe_spec)) ~State + region_year else ~State + Year
  ct_st <- coeftable(m)
  ct_tw <- tryCatch(coeftable(m, vcov = tw_vcov), error = function(e) ct_st)
  tibble(
    Method = method,
    FE = fe_spec,
    N = nobs(m),
    Est = ct_st[1, 1],
    SE_State = ct_st[1, 2],
    t_State  = ct_st[1, 3],
    p_State  = ct_st[1, 4],
    SE_BW_TW = ct_tw[1, 2],
    p_BW_TW  = ct_tw[1, 4]
  )
}

bw_audit_res <- pmap_dfr(bw_targets, function(outcome_label, bw_var, clean_share_var, pc_level_var, bw_used_1e9) {
  x_bw    <- bw_disc[[bw_var]]
  x_clean <- bw_disc[[clean_share_var]]
  x_pc    <- if (!is.na(pc_level_var)) bw_disc[[pc_level_var]] else NULL

  out_list <- list()
  for (fe_spec in c("State + Year", "State + region_year")) {
    # 1. B&W exact transformation on B&W's exact column (preserving B&W's NAs!)
    y_bw_exact <- if (bw_used_1e9) log(x_bw + 1e-9) else suppressWarnings(log(x_bw))
    out_list[[length(out_list)+1]] <- fit_bw_method(bw_disc, y_bw_exact, "1_BW_exact_log_or_1e9", fe_spec)

    # 2. log(x_clean + 1e-9) on balanced zero-filled panel (only meaningful if zeros exist)
    if (any(x_clean == 0, na.rm = TRUE)) {
      out_list[[length(out_list)+1]] <- fit_bw_method(bw_disc, log(x_clean + 1e-9), "2_log_x_plus_1e9_balanced", fe_spec)
    }

    # 3. Raw share / level (Linear OLS)
    out_list[[length(out_list)+1]] <- fit_bw_method(bw_disc, x_clean, "3_Raw_Linear_OLS", fe_spec)

    # 4. Poisson PPML on share/level
    out_list[[length(out_list)+1]] <- fit_bw_method(bw_disc, x_clean, "4_PPML_Share", fe_spec, is_poisson = TRUE)

    # 5. Poisson PPML on per-capita physical MWh / MMBtu / tCO2
    if (!is.null(x_pc)) {
      out_list[[length(out_list)+1]] <- fit_bw_method(bw_disc, x_pc, "5_PPML_PerCapita_Level", fe_spec, is_poisson = TRUE)
    }

    # 6 & 7. Extensive margin (I(x > 0)) and Intensive margin (log(x) for x > 0)
    if (any(x_clean == 0, na.rm = TRUE)) {
      out_list[[length(out_list)+1]] <- fit_bw_method(bw_disc, as.numeric(x_clean > 0), "6_Extensive_Margin_LPM", fe_spec)
      out_list[[length(out_list)+1]] <- fit_bw_method(bw_disc, ifelse(x_clean > 0, log(x_clean), NA_real_), "7_Intensive_Margin_log_pos", fe_spec)
      # 8. log(x + 1)
      out_list[[length(out_list)+1]] <- fit_bw_method(bw_disc, log(x_clean + 1), "8_log_x_plus_1", fe_spec)
      # 9. asinh(x)
      out_list[[length(out_list)+1]] <- fit_bw_method(bw_disc, asinh(x_clean), "9_asinh_x", fe_spec)
    }
  }
  bind_rows(out_list) %>% mutate(Outcome = outcome_label, BW_var = bw_var, .before = 1)
})

write.csv(bw_audit_res, file.path(out_dir, "hunt1_bw_logzero_audit.csv"), row.names = FALSE)

cat("\n--- B&W AUDIT SUMMARY (State + region_year FE — B&W's headline spec!) ---\n")
print(bw_audit_res %>%
        filter(FE == "State + region_year",
               Outcome %in% c("Coal elec. gen.", "Wind elec. gen.", "Solar elec. gen.",
                              "Coal energy prod.", "Gas energy prod.",
                              "End-use coal cons.", "End-use solar cons.", "End-use wind cons.",
                              "CO2 elec. pc", "CO2 total pc")) %>%
        select(Outcome, Method, N, Est, SE_State, p_State, p_BW_TW) %>%
        mutate(across(c(Est, SE_State, p_State, p_BW_TW), ~round(.x, 4))),
      n = 100, width = 140)

cat("\n--- B&W AUDIT SUMMARY (State + Year FE) ---\n")
print(bw_audit_res %>%
        filter(FE == "State + Year",
               Outcome %in% c("Coal elec. gen.", "Wind elec. gen.", "Solar elec. gen.",
                              "Coal energy prod.", "Gas energy prod.",
                              "End-use coal cons.", "End-use solar cons.", "End-use wind cons.",
                              "CO2 elec. pc", "CO2 total pc")) %>%
        select(Outcome, Method, N, Est, SE_State, p_State, p_BW_TW) %>%
        mutate(across(c(Est, SE_State, p_State, p_BW_TW), ~round(.x, 4))),
      n = 100, width = 140)

# 2B. Smoking-gun sensitivity: How sensitive is B&W's `log(x + c)` to the arbitrary constant c?
# AND what happens to Coal elec. gen. if we drop JUST the 3 Rhode Island zero rows (RI 2014-2016)?
cat("\n--- SMOKING GUN: SENSITIVITY TO CONSTANT c IN log(x + c) AND DROPPING EXPLICIT ZERO ROWS ---\n")
sens_rows <- list()
for (v_info in list(
  list(lbl = "Coal elec. gen.",    var = "coalgen_current"),
  list(lbl = "Wind elec. gen.",    var = "windgen_current"),
  list(lbl = "Coal energy prod.",  var = "coalprod_current"),
  list(lbl = "Gas energy prod.",   var = "gasprod_current"),
  list(lbl = "End-use coal cons.", var = "coalcons.enduse_current"),
  list(lbl = "End-use wind cons.", var = "windcons.enduse_current"),
  list(lbl = "End-use solar cons.",var = "solarcons.enduse_current")
)) {
  x <- bw_disc[[v_info$var]]
  for (c_val in c(1e-12, 1e-9, 1e-6, 1e-3, 0.01, 0.1, 1)) {
    tmp <- bw_disc %>% mutate(.y = log(x + c_val)) %>% filter(is.finite(.y))
    m <- feols(.y ~ climate_lag1_z | State + region_year, data = tmp, vcov = ~State)
    ct <- coeftable(m)
    sens_rows[[length(sens_rows)+1]] <- tibble(
      Outcome = v_info$lbl, Constant_c = as.character(c_val), N = nobs(m),
      Est = ct[1,1], SE_State = ct[1,2], p_State = ct[1,4]
    )
  }
  # Also drop ONLY explicit zeros (x == 0) in B&W's column!
  tmp_no0 <- bw_disc %>% filter(!is.na(.data[[v_info$var]]), .data[[v_info$var]] > 0) %>%
    mutate(.y = log(.data[[v_info$var]]))
  if (nrow(tmp_no0) > 30) {
    m0 <- feols(.y ~ climate_lag1_z | State + region_year, data = tmp_no0, vcov = ~State)
    ct0 <- coeftable(m0)
    sens_rows[[length(sens_rows)+1]] <- tibble(
      Outcome = v_info$lbl, Constant_c = "DROP_ZEROS_ONLY", N = nobs(m0),
      Est = ct0[1,1], SE_State = ct0[1,2], p_State = ct0[1,4]
    )
  }
}
bw_sens <- bind_rows(sens_rows)
write.csv(bw_sens, file.path(out_dir, "hunt1_bw_sensitivity.csv"), row.names = FALSE)
print(bw_sens %>% mutate(across(c(Est, SE_State, p_State), ~round(.x, 4))), n = 70, width = 140)

# Specifically test dropping ONLY Rhode Island from Coal elec. gen.
m_coal_all <- feols(log(coalgen_current + 1e-9) ~ climate_lag1_z | State + region_year, data = bw_disc, vcov = ~State)
m_coal_noRI <- feols(log(coalgen_current + 1e-9) ~ climate_lag1_z | State + region_year,
                     data = bw_disc %>% filter(State != "RI"), vcov = ~State)
cat(sprintf("\nCOAL ELEC GEN (B&W log(x+1e-9), S+RY FE): Full discovery (N=%d) beta = %.4f (SE=%.4f, p=%.4f) | Dropping ONLY RI (N=%d) beta = %.4f (SE=%.4f, p=%.4f)\n",
            nobs(m_coal_all), coef(m_coal_all)[1], se(m_coal_all)[1], pvalue(m_coal_all)[1],
            nobs(m_coal_noRI), coef(m_coal_noRI)[1], se(m_coal_noRI)[1], pvalue(m_coal_noRI)[1]))


# ==============================================================================
# PART 3: POLICY CODING & NOCB AUDIT (Discovery: 40 states, 1998-2016)
# ==============================================================================
cat("\n------------------------------------------------------------------------------\n")
cat("PART 3: POLICY CODING AUDIT & NOCB BUG AUDIT (DISCOVERY ONLY)\n")
cat("------------------------------------------------------------------------------\n")

# 3A. Descriptives of all policy outcomes in discovery
pol_dvs <- c(
  "Thesis_Score", "Thesis_CI_Score", "Thesis_EE_Score",
  "Pol_CleanBinaryCount_Balanced", "Pol_CleanSum_Balanced",
  "Pol_MandateCount", "Pol_MandateCount_Bal",
  "Pol_IncentiveEffCount", "Pol_IncentiveEffCount_Bal",
  "climate_irt", "d_climate_irt", "ACEEE_Score",
  "RPS_binding", "EERS_target", "GasTax"
)

cat("Policy Outcome Descriptives (Discovery):\n")
pol_desc <- map_dfr(pol_dvs, function(v) {
  x <- disc[[v]]
  yrs <- disc$Year[!is.na(x)]
  tibble(
    Policy_DV = v,
    N = sum(!is.na(x)),
    Years = paste0(min(yrs), "-", max(yrs)),
    Mean = round(mean(x, na.rm=T), 3),
    SD   = round(sd(x, na.rm=T), 3),
    Min  = round(min(x, na.rm=T), 3),
    Max  = round(max(x, na.rm=T), 3),
    PctZero = round(100 * mean(x == 0, na.rm=T), 1)
  )
})
print(pol_desc, n = 20, width = 140)

# 3B. Systematic Policy x Political-Measure Grid (Lags 0, 1, 2; Univariate + Joint; OLS + PPML)
pol_predictors <- c(
  "Ideology", "Ideology_lag1", "Ideology_lag2",
  "Polarization", "Polarization_lag1", "Polarization_lag2",
  "Dems", "Dems_lag1", "Dems_lag2",
  "Reps", "Reps_lag1", "Reps_lag2",
  "UnifiedRep", "UnifiedRep_lag1", "UnifiedRep_lag2",
  "UnifiedDem", "UnifiedDem_lag1", "UnifiedDem_lag2",
  "SplitLegislature", "SplitLegislature_lag1", "SplitLegislature_lag2",
  "ChamberGap", "ChamberGap_lag1", "ChamberGap_lag2",
  "RepSD", "RepSD_lag1", "RepSD_lag2",
  "DemSD", "DemSD_lag1", "DemSD_lag2"
)

# Standardize predictor SDs on discovery so we can also compare standardized effect sizes!
pred_sds <- sapply(pol_predictors, function(v) sd(disc[[v]], na.rm = TRUE))

count_dvs <- c("Thesis_Score", "Pol_CleanBinaryCount_Balanced", "Pol_MandateCount",
               "Pol_MandateCount_Bal", "Pol_IncentiveEffCount", "Pol_IncentiveEffCount_Bal")

pol_grid <- expand_grid(dv = pol_dvs, iv = pol_predictors) %>%
  pmap_dfr(function(dv, iv) {
    # 1. Clean TWFE OLS (State + Year, no GDP)
    fml_sy <- as.formula(paste(dv, "~", iv, "| State + Year"))
    m_sy <- tryCatch(feols(fml_sy, data = disc, vcov = ~State), error = function(e) NULL)
    if (is.null(m_sy)) return(NULL)
    ct_sy <- coeftable(m_sy)
    ct_tw <- coeftable(m_sy, vcov = ~State + Year)

    # 2. Clean TWFE OLS + log(RealGDPpc)
    fml_gdp <- as.formula(paste(dv, "~", iv, "+ log_RGDPpc | State + Year"))
    m_gdp <- feols(fml_gdp, data = disc, vcov = ~State)
    ct_gdp <- coeftable(m_gdp)

    # 3. Clean State + RegionxYear FE
    fml_sry <- as.formula(paste(dv, "~", iv, "| State + CensusRegion^Year"))
    m_sry <- feols(fml_sry, data = disc, vcov = ~State)
    ct_sry <- coeftable(m_sry)

    # 4. PPML if count outcome
    est_ppml <- NA_real_; p_ppml <- NA_real_
    if (dv %in% count_dvs) {
      m_p <- tryCatch(feglm(fml_sy, data = disc, family = poisson(), vcov = ~State), error = function(e) NULL)
      if (!is.null(m_p)) {
        ct_p <- coeftable(m_p)
        est_ppml <- ct_p[1, 1]; p_ppml <- ct_p[1, 4]
      }
    }

    dv_sd <- sd(disc[[dv]], na.rm = TRUE)
    tibble(
      DV = dv, IV = iv, N = nobs(m_sy),
      Est_SY = ct_sy[1, 1], SE_SY = ct_sy[1, 2], p_SY = ct_sy[1, 4], p_TW = ct_tw[1, 4],
      StdBeta_SY = ct_sy[1, 1] * pred_sds[[iv]] / dv_sd,
      Est_GDP = ct_gdp[1, 1], p_GDP = ct_gdp[1, 4],
      Est_SRY = ct_sry[1, 1], p_SRY = ct_sry[1, 4],
      Est_PPML = est_ppml, p_PPML = p_ppml
    )
  })

# Also run joint multivariate policy regressions: (Ideology + Polarization) and (Dems + Reps + UnifiedRep) at lag 1
joint_pol_res <- map_dfr(pol_dvs, function(dv) {
  m1 <- feols(as.formula(paste(dv, "~ Ideology_lag1 + Polarization_lag1 | State + Year")), data = disc, vcov = ~State)
  m2 <- feols(as.formula(paste(dv, "~ Dems_lag1 + Reps_lag1 + UnifiedRep_lag1 | State + Year")), data = disc, vcov = ~State)
  m3 <- feols(as.formula(paste(dv, "~ Ideology_lag1 + Polarization_lag1 | State + CensusRegion^Year")), data = disc, vcov = ~State)
  m4 <- feols(as.formula(paste(dv, "~ Dems_lag1 + Reps_lag1 + UnifiedRep_lag1 | State + CensusRegion^Year")), data = disc, vcov = ~State)
  bind_rows(
    as_tibble(coeftable(m1), rownames = "Term") %>% mutate(DV = dv, Model = "Ideo+Pol_SY", N = nobs(m1)),
    as_tibble(coeftable(m2), rownames = "Term") %>% mutate(DV = dv, Model = "Dem+Rep+UR_SY", N = nobs(m2)),
    as_tibble(coeftable(m3), rownames = "Term") %>% mutate(DV = dv, Model = "Ideo+Pol_SRY", N = nobs(m3)),
    as_tibble(coeftable(m4), rownames = "Term") %>% mutate(DV = dv, Model = "Dem+Rep+UR_SRY", N = nobs(m4))
  )
}) %>%
  rename(Est = Estimate, SE_State = `Std. Error`, t_State = `t value`, p_State = `Pr(>|t|)`) %>%
  select(DV, Model, Term, N, Est, SE_State, t_State, p_State)

write.csv(pol_grid, file.path(out_dir, "hunt1_policy_grid.csv"), row.names = FALSE)
write.csv(joint_pol_res, file.path(out_dir, "hunt1_policy_joint.csv"), row.names = FALSE)

cat("\n--- POLICY CODING COMPARISON (Univariate TWFE, Lag 1, State-clustered) ---\n")
pol_l1_summary <- pol_grid %>%
  filter(IV %in% c("Ideology_lag1", "Polarization_lag1", "Dems_lag1", "Reps_lag1",
                   "UnifiedRep_lag1", "UnifiedDem_lag1", "SplitLegislature_lag1",
                   "ChamberGap_lag1", "RepSD_lag1", "DemSD_lag1"),
         DV %in% c("Thesis_Score", "Pol_CleanBinaryCount_Balanced", "Pol_MandateCount_Bal",
                   "Pol_IncentiveEffCount_Bal", "climate_irt", "d_climate_irt",
                   "ACEEE_Score", "RPS_binding", "EERS_target", "GasTax")) %>%
  select(DV, IV, N, Est_SY, SE_SY, p_SY, StdBeta_SY, p_SRY, p_PPML) %>%
  mutate(across(where(is.numeric) & !matches("^N$"), ~round(.x, 4)))

print(pol_l1_summary %>% filter(p_SY < 0.05) %>% arrange(DV, p_SY), n = 80, width = 150)

cat("\n--- JOINT MULTIVARIATE POLICY MODELS (Ideo+Pol and Dem+Rep+UR, Lag 1, State+Year FE) ---\n")
print(joint_pol_res %>%
        filter(Model %in% c("Ideo+Pol_SY", "Dem+Rep+UR_SY"),
               DV %in% c("Thesis_Score", "Pol_CleanBinaryCount_Balanced", "Pol_MandateCount_Bal",
                         "Pol_IncentiveEffCount_Bal", "climate_irt", "d_climate_irt",
                         "ACEEE_Score", "RPS_binding", "EERS_target", "GasTax")) %>%
        mutate(across(c(Est, SE_State, t_State, p_State), ~round(.x, 4))),
      n = 60, width = 140)

cat("\n--- MANDATES vs INCENTIVES/EFFICIENCY DIRECT COMPARISON (ALL POLITICAL MEASURES, LAG 1) ---\n")
mand_vs_inc <- pol_grid %>%
  filter(DV %in% c("Pol_MandateCount_Bal", "Pol_IncentiveEffCount_Bal", "Pol_MandateCount", "Pol_IncentiveEffCount"),
         grepl("_lag1$", IV)) %>%
  select(DV, IV, Est_SY, SE_SY, p_SY, StdBeta_SY, Est_SRY, p_SRY, Est_PPML, p_PPML) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))
print(mand_vs_inc %>% arrange(IV, DV), n = 50, width = 150)


# 3C. NOCB BUG AUDIT (replication_policy.qmd lines 126-127) vs CLEAN INDIVIDUAL-POLICY MODELS
cat("\n--- NOCB BUG AUDIT vs CLEAN INDIVIDUAL POLICY MODELS (DISCOVERY ONLY) ---\n")
indiv_pols <- c(
  "climate_action_plan_21", "community_solar", "environment_ca_car_emissions_standards_21",
  "environment_ghg_cap_21", "environment_publicbenefit_funds_21", "fgd_21",
  "ghg_standards_21", "netmeter_yearadopted_21", "pace_21", "public_building_standards",
  "w_complete_streets_21", "w_ee_21", "w_environment_solar_taxcredit_21",
  "w_environment_state_nepas_21", "w_gg_rr_21", "w_ghg_targets_21",
  "w_mgpo_21", "w4_electric_decoupling_21", "w4_environment_state_rps_21",
  "w4_gas_decoupling_21"
)

# Apply thesis's LOCF + NOCB strictly on discovery
disc_nocb <- disc %>%
  select(State, Year, Ideology, Ideology_lag1, Polarization_lag1, Dems_lag1, Reps_lag1, UnifiedRep_lag1, all_of(indiv_pols)) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(across(all_of(indiv_pols), ~na.locf(.x, na.rm = FALSE), .names = "{.col}_locfnocb")) %>%
  mutate(across(ends_with("_locfnocb"), ~na.locf(.x, fromLast = TRUE, na.rm = FALSE))) %>%
  ungroup()

nocb_audit <- map_dfr(indiv_pols, function(p) {
  y_raw  <- as.integer(disc_nocb[[p]] > 0)
  y_nocb <- as.integer(disc_nocb[[paste0(p, "_locfnocb")]] > 0)
  n_raw_obs   <- sum(!is.na(y_raw))
  n_backfilled <- sum(is.na(y_raw) & !is.na(y_nocb))
  n_backfill_1 <- sum(is.na(y_raw) & y_nocb == 1, na.rm = TRUE)

  df_p <- disc_nocb %>% mutate(.y_raw = y_raw, .y_nocb = y_nocb)

  # 1. Thesis pooled logit WITH NOCB (matching replication_policy.qmd: no FE!)
  m_pool_nocb <- tryCatch(feglm(.y_nocb ~ Ideology, data = df_p, family = "binomial", vcov = ~State), error = function(e) NULL)
  # 2. Clean pooled logit WITHOUT NOCB (observed years only, no FE)
  m_pool_clean <- tryCatch(feglm(.y_raw ~ Ideology, data = df_p, family = "binomial", vcov = ~State), error = function(e) NULL)
  # 3. Clean TWFE LPM (Ideology_lag1 | State + Year, vcov = ~State)
  m_twfe_lpm_ideo <- tryCatch(feols(.y_raw ~ Ideology_lag1 | State + Year, data = df_p, vcov = ~State), error = function(e) NULL)
  # 4. Clean TWFE LPM (Polarization_lag1)
  m_twfe_lpm_pol  <- tryCatch(feols(.y_raw ~ Polarization_lag1 | State + Year, data = df_p, vcov = ~State), error = function(e) NULL)
  # 5. Clean TWFE LPM (UnifiedRep_lag1)
  m_twfe_lpm_ur   <- tryCatch(feols(.y_raw ~ UnifiedRep_lag1 | State + Year, data = df_p, vcov = ~State), error = function(e) NULL)
  # 6. Clean TWFE Logit (Ideology_lag1 | State + Year, vcov = ~State) — note drops never/always adopters!
  m_twfe_logit <- tryCatch(feglm(.y_raw ~ Ideology_lag1 | State + Year, data = df_p, family = "binomial", vcov = ~State), error = function(e) NULL)

  get_est <- function(m, idx = 1) if (is.null(m)) NA_real_ else coeftable(m)[idx, 1]
  get_p   <- function(m, idx = 1) if (is.null(m)) NA_real_ else coeftable(m)[idx, 4]
  get_n   <- function(m) if (is.null(m)) NA_integer_ else as.integer(nobs(m))

  tibble(
    Policy = p,
    N_Obs_Clean = n_raw_obs,
    N_Backfilled_NOCB = n_backfilled,
    N_Backfilled_As1  = n_backfill_1,
    PoolLogit_NOCB_OR   = exp(get_est(m_pool_nocb, 2)),
    PoolLogit_NOCB_p    = get_p(m_pool_nocb, 2),
    PoolLogit_Clean_OR  = exp(get_est(m_pool_clean, 2)),
    PoolLogit_Clean_p   = get_p(m_pool_clean, 2),
    TWFE_LPM_Ideo_Est   = get_est(m_twfe_lpm_ideo, 1),
    TWFE_LPM_Ideo_p     = get_p(m_twfe_lpm_ideo, 1),
    TWFE_LPM_Pol_Est    = get_est(m_twfe_lpm_pol, 1),
    TWFE_LPM_Pol_p      = get_p(m_twfe_lpm_pol, 1),
    TWFE_LPM_UR_Est     = get_est(m_twfe_lpm_ur, 1),
    TWFE_LPM_UR_p       = get_p(m_twfe_lpm_ur, 1),
    TWFE_Logit_N        = get_n(m_twfe_logit),
    TWFE_Logit_Ideo_OR  = exp(get_est(m_twfe_logit, 1)),
    TWFE_Logit_Ideo_p   = get_p(m_twfe_logit, 1)
  )
})

write.csv(nocb_audit, file.path(out_dir, "hunt1_nocb_individual_policies.csv"), row.names = FALSE)
print(nocb_audit %>%
        mutate(across(where(is.numeric) & !starts_with("N_") & !ends_with("_N"), ~round(.x, 4))),
      n = 25, width = 160)

# ==============================================================================
# PART 4: DEEP-DIVE AUDITS OF DISCOVERED MECHANISMS & SIGN REVERSALS
# ==============================================================================
cat("\n------------------------------------------------------------------------------\n")
cat("PART 4: DEEP-DIVE AUDITS (POISSON SIGN FLIP, B&W EXACT DECOMP, LOSO)\n")
cat("------------------------------------------------------------------------------\n")

# 4A. Exact Additive vs Multiplicative (Poisson PPML) Sign Flip on Pol_MandateCount_Bal
st_base0 <- disc %>%
  filter(Year <= 2001L) %>%
  group_by(State) %>%
  summarise(b0 = mean(Pol_MandateCount_Bal) == 0, .groups = "drop") %>%
  filter(b0) %>% pull(State)

ppml_flip_tbl <- bind_rows(
  tibble(
    Sample = "All 40 discovery states",
    Estimator = c("TWFE_OLS", "TWFE_PPML", "TWFE_log_Y_plus_1"),
    IV = "Ideology_lag1",
    model = list(
      feols(Pol_MandateCount_Bal ~ Ideology_lag1 | State + Year, data = disc, vcov = ~State),
      feglm(Pol_MandateCount_Bal ~ Ideology_lag1 | State + Year, data = disc, family = poisson(), vcov = ~State),
      feols(log(Pol_MandateCount_Bal + 1) ~ Ideology_lag1 | State + Year, data = disc, vcov = ~State)
    )
  ),
  tibble(
    Sample = "All 40 discovery states",
    Estimator = c("TWFE_OLS", "TWFE_PPML", "TWFE_log_Y_plus_1"),
    IV = "UnifiedDem_lag1",
    model = list(
      feols(Pol_MandateCount_Bal ~ UnifiedDem_lag1 | State + Year, data = disc, vcov = ~State),
      feglm(Pol_MandateCount_Bal ~ UnifiedDem_lag1 | State + Year, data = disc, family = poisson(), vcov = ~State),
      feols(log(Pol_MandateCount_Bal + 1) ~ UnifiedDem_lag1 | State + Year, data = disc, vcov = ~State)
    )
  ),
  tibble(
    Sample = "Baseline > 0 states only (19 states)",
    Estimator = c("TWFE_OLS", "TWFE_PPML"),
    IV = "Ideology_lag1",
    model = list(
      feols(Pol_MandateCount_Bal ~ Ideology_lag1 | State + Year, data = disc %>% filter(!State %in% st_base0), vcov = ~State),
      feglm(Pol_MandateCount_Bal ~ Ideology_lag1 | State + Year, data = disc %>% filter(!State %in% st_base0), family = poisson(), vcov = ~State)
    )
  )
) %>%
  mutate(
    N = map_int(model, ~as.integer(nobs(.x))),
    Est = map_dbl(model, ~coef(.x)[1]),
    SE_State = map_dbl(model, ~se(.x)[1]),
    p_State  = map_dbl(model, ~pvalue(.x)[1])
  ) %>%
  select(-model)

write.csv(ppml_flip_tbl, file.path(out_dir, "hunt1_ppml_sign_flip.csv"), row.names = FALSE)
print(ppml_flip_tbl %>% mutate(across(c(Est, SE_State, p_State), ~round(.x, 4))), width = 140)

# 4B. Exact Accounting Decomposition of B&W climate_irt_lag1 Effect (Discovery 2000-2016)
d_bw_decomp <- disc %>%
  filter(Year >= 2000L) %>%
  mutate(
    clim_z = as.numeric(scale(climate_irt_lag1)),
    Gen_Total_MWh_pc = Gen_Total_MWh / (Pop_Thousands * 1e3),
    ElecRetail_pc    = ElecRetailCons_BBtu / Pop_Thousands,
    Cons_Total_pc    = Cons_Total_BBtu / Pop_Thousands,
    Gen_Oil_Share    = 100 * Gen_Oil_MWh / Gen_Total_MWh,
    region_year      = paste(CensusRegion, Year, sep = "_")
  )

decomp_formulas <- tribble(
  ~Group,                ~Outcome,                      ~Expr,
  "Elec_Identity",       "log(Elec_CO2_pc)",            "log(Elec_CO2_pc)",
  "Elec_Identity",       "log(Gen_Total_MWh_pc)",       "log(Gen_Total_MWh_pc)",
  "Elec_Identity",       "log(ElecRetail_pc)",          "log(ElecRetail_pc)",
  "Elec_Identity",       "log(elec_gen_retail_ratio)",  "log(elec_gen_retail_ratio)",
  "Elec_Identity",       "log(Elec_CI_t_per_MWh)",      "log(Elec_CarbonIntensity_t_per_MWh)",
  "Kaya_Identity",       "log(Total_CO2_pc)",           "log_EPC",
  "Kaya_Identity",       "log(SEDS_CI)",                "log_CI",
  "Kaya_Identity",       "log(SEDS_EI)",                "log_EI",
  "Kaya_Identity",       "log(RealGDPpc)",              "log_RGDPpc",
  "Kaya_Identity",       "kaya_real_diff (leakage)",    "kaya_real_diff",
  "Kaya_Identity",       "log(NonElec_CO2_pc)",         "log(NonElec_CO2_pc)",
  "Kaya_Identity",       "log(Cons_Total_pc)",          "log(Cons_Total_pc)",
  "Gen_Mix_Shares",      "Gen_Coal_Share (pp)",         "Gen_Coal_Share",
  "Gen_Mix_Shares",      "Gen_Gas_Share (pp)",          "Gen_Gas_Share",
  "Gen_Mix_Shares",      "Gen_Nuclear_Share (pp)",      "Gen_Nuclear_Share",
  "Gen_Mix_Shares",      "Gen_Hydro_Share (pp)",        "Gen_Hydro_Share",
  "Gen_Mix_Shares",      "Gen_WindSolar_Share (pp)",    "Gen_WindSolar_Share",
  "Gen_Mix_Shares",      "Gen_ZeroCarbon_Share (pp)",   "Gen_ZeroCarbon_Share",
  "Gen_Mix_Shares",      "Gen_Oil_Share (pp)",          "Gen_Oil_Share",
  "Prices",              "log(ElecPrice)",              "log(ElecPrice_cents_kWh)"
)

bw_decomp_tbl <- pmap_dfr(decomp_formulas, function(Group, Outcome, Expr) {
  m_sry <- feols(as.formula(paste(Expr, "~ clim_z | State + region_year")), data = d_bw_decomp, vcov = ~State)
  m_sy  <- feols(as.formula(paste(Expr, "~ clim_z | State + Year")),        data = d_bw_decomp, vcov = ~State)
  tibble(
    Group = Group, Outcome = Outcome, N = nobs(m_sry),
    Est_SRY = coef(m_sry)[1], SE_SRY = se(m_sry)[1], p_SRY = pvalue(m_sry)[1],
    Est_SY  = coef(m_sy)[1],  SE_SY  = se(m_sy)[1],  p_SY  = pvalue(m_sy)[1]
  )
})

write.csv(bw_decomp_tbl, file.path(out_dir, "hunt1_bw_exact_decomp.csv"), row.names = FALSE)
print(bw_decomp_tbl %>% mutate(across(c(Est_SRY, SE_SRY, p_SRY, Est_SY, SE_SY, p_SY), ~round(.x, 4))), n = 25, width = 140)

cat("\n==============================================================================\n")
cat("HUNTER 1 AUDIT COMPLETE. Outputs written to awh/outputs/hunt1_*.csv\n")
cat("==============================================================================\n")
