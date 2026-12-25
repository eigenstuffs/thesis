#!/usr/bin/env Rscript
# ==============================================================================
# RED-TEAM R2 — TARGET 1: C3a (Early-Era Cultural Sorting of Climate Mandates)
# Mission: Mercilessly try to BREAK or TIGHTEN TO LOW FRAGILITY without p-hacking.
#
# Tests:
#   1. Descriptives & Historical Audit (1970-2019) of policies_updated.csv & CW opinion
#   2. Pre-1998 Historical Out-of-Sample Test across 4 regimes:
#        1975-1989, 1990-1998, 1999-2007, 2008-2019 (TWFE, Cross-Section, Long Diff,
#        Individual Policies, General Policy Benchmarks, Formal Regime-Break Tests)
#   3. Contiguous Border-Pair Identification (107 pairs, PairID^Year + State FE,
#        clustered State + PairID, unweighted & 1/degree weighted, 1999-2019,
#        1999-2007 vs 2008-2019, and 1975-2019 historical regimes)
#   4. Cross-Validation vs Tausanovitch & Warshaw (TW_MRP_Ideology): cross-section,
#        long-differences, and TWFE with i(Year, z_TW_MRP)
#   5. Parametric Errors-in-Variables:
#        (a) Exact Rubin's-rules X-side propagation on Pol_MandateCount vs climate_irt
#        (b) Within-state SNR(rho) audit across AR(1) rho in {0, 0.5, 0.7, 0.85, 0.90, 0.95}
#        (c) Cook-Stefanski SIMEX (lambda = 0..2 -> -1) & Lag-2/Lag-3 IV on Pol_MandateCount
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(haven)
  library(fixest)
  library(sensemakr)
})

setFixest_notes(FALSE)
options(scipen = 999, width = 160)
set.seed(20261225)

cache_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
pol_path  <- file.path(cache_dir, "repo_data/replication/policies_updated.csv")
cw_path   <- file.path(cache_dir, "repo_data/replication/validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta")
v2_path   <- file.path(cache_dir, "master_panel_v2.rds")
bdr_path  <- file.path(cache_dir, "state_borders.csv")
out_dir   <- "awh/outputs"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# Helpers
feols_safe <- function(fml, data, vcov = ~State, weights = NULL) {
  f <- as.formula(fml)
  vars <- intersect(all.vars(f), names(data))
  sub <- data %>% filter(if_all(all_of(vars), ~ !is.na(.x)))
  if (nrow(sub) < 20) return(NULL)
  tryCatch({
    if (is.null(weights)) feols(f, data = sub, vcov = vcov)
    else feols(f, data = sub, vcov = vcov, weights = weights)
  }, error = function(e) NULL)
}

extract_fe <- function(mod, meta = list()) {
  if (is.null(mod)) return(tibble())
  ct <- as.data.frame(coeftable(mod))
  ct$term <- rownames(ct); rownames(ct) <- NULL
  names(ct) <- c("est", "se", "tstat", "pval", "term")
  out <- as_tibble(ct) %>%
    select(term, est, se, tstat, pval) %>%
    mutate(nobs = nobs(mod))
  for (nm in names(meta)) out[[nm]] <- meta[[nm]]
  out
}

scale_ref <- function(x, ref_vec) (x - mean(ref_vec, na.rm = TRUE)) / sd(ref_vec, na.rm = TRUE)

# ==============================================================================
# PART 0: LOAD & CONSTRUCT HISTORICAL 1970-2019 PANEL + v2 1998-2020 PANEL
# ==============================================================================
v2 <- readRDS(v2_path)
bdr <- read_csv(bdr_path, show_col_types = FALSE)

# Reference scaling (exact Discovery 40 states 1998-2016 from v2, matching kill_c3!)
d_disc_ref <- v2 %>% filter(in_discovery == TRUE)
m_cult_ref  <- mean(d_disc_ref$mass_cult_con_est, na.rm = TRUE)
sd_cult_ref <- sd(d_disc_ref$mass_cult_con_est, na.rm = TRUE)
m_econ_ref  <- mean(d_disc_ref$mass_econ_con_est, na.rm = TRUE)
sd_econ_ref <- sd(d_disc_ref$mass_econ_con_est, na.rm = TRUE)
m_pecon_ref <- mean(d_disc_ref$policy_updated_economic, na.rm = TRUE)
sd_pecon_ref <- sd(d_disc_ref$policy_updated_economic, na.rm = TRUE)
m_psoc_ref  <- mean(d_disc_ref$policy_updated_social, na.rm = TRUE)
sd_psoc_ref <- sd(d_disc_ref$policy_updated_social, na.rm = TRUE)

# Load 1970-2020 policies_updated & CW
pol_raw <- read_csv(pol_path, show_col_types = FALSE) %>%
  rename(State = abb, Year = year) %>%
  filter(State %in% state.abb, Year >= 1970, Year <= 2020)

cw_raw <- read_dta(cw_path) %>%
  rename(State = abb, Year = year) %>%
  mutate(Year = as.integer(Year)) %>%
  filter(State %in% state.abb, Year >= 1970, Year <= 2020)

state_meta <- v2 %>%
  distinct(State, CensusRegion, CensusDivision, BEARegion, holdout_state, TW_MRP_Ideology)
stopifnot(nrow(state_meta) == 50L, !any(duplicated(state_meta$State)))

# Define clean balanced policy bundles by historical start year
# 1) Observed cleanly from 1975-2019:
items_75 <- c("w_environment_state_nepas_21", "w_environment_solar_taxcredit_21",
              "pace_21", "w_complete_streets_21")
# 2) Observed cleanly from 1990-2019 (all 15 always-observed pro-climate items in 00_build_master_panel.R):
items_90 <- c("climate_action_plan_21", "fgd_21", "ghg_standards_21",
              "netmeter_yearadopted_21", "pace_21", "w_complete_streets_21",
              "w_ee_21", "w_environment_solar_taxcredit_21", "w_environment_state_nepas_21",
              "w_gg_rr_21", "w_ghg_targets_21", "w_mgpo_21",
              "w4_electric_decoupling_21", "w4_environment_state_rps_21", "w4_gas_decoupling_21")
# 3) Mandates observed cleanly from 1990-2019 (5 of 7 mandates; CA car & GHG cap start 2002/2006):
mand_90 <- c("w4_environment_state_rps_21", "fgd_21", "ghg_standards_21",
             "w_ghg_targets_21", "w_mgpo_21")
# 4) Exact Pol_MandateCount definition (from 00_build_master_panel.R):
mand_full <- c("w4_environment_state_rps_21", "environment_ghg_cap_21",
               "environment_ca_car_emissions_standards_21", "ghg_standards_21",
               "w_ghg_targets_21", "fgd_21", "w_mgpo_21")

hist_df <- cw_raw %>%
  left_join(pol_raw, by = c("State", "Year")) %>%
  left_join(state_meta, by = "State") %>%
  arrange(State, Year) %>%
  mutate(
    # Standardize opinion on Discovery 1998-2016 SD so units are identical across all regimes
    z_cult = (mass_cult_con_est - m_cult_ref) / sd_cult_ref,
    z_econ = (mass_econ_con_est - m_econ_ref) / sd_econ_ref,
    z_pol_econ = (policy_updated_economic - m_pecon_ref) / sd_pecon_ref,
    z_pol_soc  = (policy_updated_social - m_psoc_ref) / sd_psoc_ref,
    # Binary indicators for clean items
    bin_nepa   = as.integer(!is.na(w_environment_state_nepas_21) & w_environment_state_nepas_21 > 0),
    bin_solar  = as.integer(!is.na(w_environment_solar_taxcredit_21) & w_environment_solar_taxcredit_21 > 0),
    bin_netm   = as.integer(!is.na(netmeter_yearadopted_21) & netmeter_yearadopted_21 > 0),
    bin_rps    = as.integer(!is.na(w4_environment_state_rps_21) & w4_environment_state_rps_21 > 0),
    bin_fgd    = as.integer(!is.na(fgd_21) & fgd_21 > 0),
    bin_decoup = as.integer(!is.na(w4_electric_decoupling_21) & w4_electric_decoupling_21 > 0),
    # Clean composite counts (only non-NA when underlying items are observed!)
    Hist_EnvBin_75_19  = ifelse(Year >= 1975,
                                rowSums(across(all_of(items_75), ~as.integer(!is.na(.x) & .x > 0))), NA_real_),
    Hist_EnvOrd_75_19  = ifelse(Year >= 1975,
                                rowSums(across(all_of(items_75)), na.rm = TRUE), NA_real_),
    Hist_ClimBin_90_19 = ifelse(Year >= 1990,
                                rowSums(across(all_of(items_90), ~as.integer(!is.na(.x) & .x > 0))), NA_real_),
    Hist_ClimOrd_90_19 = ifelse(Year >= 1990,
                                rowSums(across(all_of(items_90)), na.rm = TRUE), NA_real_),
    Hist_MandBin_90_19 = ifelse(Year >= 1990,
                                rowSums(across(all_of(mand_90), ~as.integer(!is.na(.x) & .x > 0))), NA_real_),
    Pol_MandateCount   = rowSums(across(all_of(mand_full), ~as.integer(!is.na(.x) & .x > 0))),
    Regime = case_when(
      Year >= 1975 & Year <= 1989 ~ "1_1975_1989",
      Year >= 1990 & Year <= 1998 ~ "2_1990_1998",
      Year >= 1999 & Year <= 2007 ~ "3_1999_2007",
      Year >= 2008 & Year <= 2019 ~ "4_2008_2019",
      TRUE ~ NA_character_
    ),
    Year_num = as.numeric(Year)
  )
stopifnot(!any(duplicated(hist_df[, c("State", "Year")])))
cat("VERIFIED hist_df unique State-Year rows:", nrow(hist_df), "(expected 50 x 51 = 2550)\n")

# ==============================================================================
# PART 1: DESCRIPTIVES & SIGNAL-TO-NOISE AUDIT ACROSS 4 HISTORICAL REGIMES
# ==============================================================================
cat("================================================================================\n")
cat("PART 1: DESCRIPTIVES & WITHIN-REGIME OPINION/POLICY VARIANCE (1975-2019)\n")
cat("================================================================================\n")

regimes_list <- list(
  "1_1975_1989" = 1975:1989,
  "2_1990_1998" = 1990:1998,
  "3_1999_2007" = 1999:2007,
  "4_2008_2019" = 2008:2019
)

twfe_sd <- function(x, st, yr) {
  ok <- !is.na(x)
  if (sum(ok) < 20) return(NA_real_)
  m <- feols(val ~ 1 | st + yr, data = tibble(val = x[ok], st = st[ok], yr = yr[ok]))
  sd(resid(m))
}

desc_reg <- map_dfr(names(regimes_list), function(rnm) {
  sub <- hist_df %>% filter(Year %in% regimes_list[[rnm]])
  # Also compute within-regime standardized opinion correlation after TWFE
  mc <- feols(mass_cult_con_est ~ 1 | State + Year, data = sub)
  me <- feols(mass_econ_con_est ~ 1 | State + Year, data = sub)
  tibble(
    regime = rnm,
    n_rows = nrow(sub),
    cor_cult_econ_pooled = cor(sub$mass_cult_con_est, sub$mass_econ_con_est, use = "complete.obs"),
    cor_cult_econ_twfe   = cor(resid(mc), resid(me)),
    sd_cult_pooled = sd(sub$mass_cult_con_est, na.rm = TRUE),
    sd_cult_twfe   = sd(resid(mc)),
    mean_se_cult   = mean(sub$mass_cult_con_se, na.rm = TRUE),
    ratio_se_to_twfe_cult = mean(sub$mass_cult_con_se, na.rm = TRUE) / sd(resid(mc)),
    sd_econ_pooled = sd(sub$mass_econ_con_est, na.rm = TRUE),
    sd_econ_twfe   = sd(resid(me)),
    mean_se_econ   = mean(sub$mass_econ_con_se, na.rm = TRUE),
    ratio_se_to_twfe_econ = mean(sub$mass_econ_con_se, na.rm = TRUE) / sd(resid(me)),
    sd_pol_soc_twfe  = twfe_sd(sub$policy_updated_social, sub$State, sub$Year),
    sd_pol_econ_twfe = twfe_sd(sub$policy_updated_economic, sub$State, sub$Year),
    sd_env75_twfe    = twfe_sd(sub$Hist_EnvBin_75_19, sub$State, sub$Year),
    sd_clim90_twfe   = twfe_sd(sub$Hist_ClimBin_90_19, sub$State, sub$Year),
    sd_mand90_twfe   = twfe_sd(sub$Hist_MandBin_90_19, sub$State, sub$Year),
    sd_gastax_twfe   = twfe_sd(sub$z_gasoline_tax, sub$State, sub$Year),
    n_adopters_solar = sum(sub %>% group_by(State) %>% summarise(c = max(bin_solar) - min(bin_solar), .groups="drop") %>% pull(c) > 0),
    n_adopters_netm  = sum(sub %>% group_by(State) %>% summarise(c = max(bin_netm) - min(bin_netm), .groups="drop") %>% pull(c) > 0),
    n_adopters_rps   = sum(sub %>% group_by(State) %>% summarise(c = max(bin_rps) - min(bin_rps), .groups="drop") %>% pull(c) > 0),
    n_adopters_fgd   = sum(sub %>% group_by(State) %>% summarise(c = max(bin_fgd) - min(bin_fgd), .groups="drop") %>% pull(c) > 0)
  )
})
write_csv(desc_reg, file.path(out_dir, "redteam_r2_c3a_01_regime_descriptives.csv"))
print(desc_reg %>% mutate(across(where(is.numeric), ~round(.x, 3))) %>% as.data.frame(), row.names = FALSE)

# ==============================================================================
# PART 2: 4-REGIME HISTORICAL OUT-OF-SAMPLE TEST (1975-2019)
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 2: 4-REGIME HISTORICAL TEST (1975-1989, 1990-1998, 1999-2007, 2008-2019)\n")
cat("================================================================================\n")

# Run TWFE (State + Year), TWFE + GenPolicy Controls, and Pooled Cross-Section (Year FE)
# across all 4 regimes for BOTH climate/env policies AND general social/economic policy benchmarks!
dvs_all_regimes <- c(
  "policy_updated_social", "policy_updated_economic",
  "Hist_EnvBin_75_19", "Hist_EnvOrd_75_19",
  "w_environment_solar_taxcredit_21", "w_environment_state_nepas_21", "z_gasoline_tax",
  "Hist_ClimBin_90_19", "Hist_ClimOrd_90_19", "Hist_MandBin_90_19", "Pol_MandateCount",
  "netmeter_yearadopted_21", "w4_environment_state_rps_21", "fgd_21", "w4_electric_decoupling_21"
)

res_4reg <- map_dfr(names(regimes_list), function(rnm) {
  sub <- hist_df %>% filter(Year %in% regimes_list[[rnm]])
  map_dfr(dvs_all_regimes, function(dv) {
    if (sum(!is.na(sub[[dv]])) < 100) return(tibble())
    if (sd(sub[[dv]], na.rm = TRUE) < 1e-6) return(tibble())
    # Check within-state variation
    wsd <- twfe_sd(sub[[dv]], sub$State, sub$Year)
    # Standardize DV within-regime for comparable effect sizes too (keep raw & z_dv!)
    sub$y_raw <- sub[[dv]]
    sub$y_z   <- (sub[[dv]] - mean(sub[[dv]], na.rm = TRUE)) / sd(sub[[dv]], na.rm = TRUE)

    out_list <- list()
    # 1. Cross-sectional / Pooled with Year FE (raw & standardized)
    m_cs <- feols_safe("y_z ~ z_econ + z_cult | Year", sub, vcov = ~State)
    out_list[[1]] <- extract_fe(m_cs, list(regime = rnm, dv = dv, spec = "CrossSec_YearFE_zDV"))
    m_cs_r <- feols_safe("y_raw ~ z_econ + z_cult | Year", sub, vcov = ~State)
    out_list[[2]] <- extract_fe(m_cs_r, list(regime = rnm, dv = dv, spec = "CrossSec_YearFE_raw"))

    # 2. TWFE (State + Year FE) — only if there is within-state variation
    if (!is.na(wsd) && wsd > 1e-5) {
      m_tw <- feols_safe("y_z ~ z_econ + z_cult | State + Year", sub, vcov = ~State)
      out_list[[3]] <- extract_fe(m_tw, list(regime = rnm, dv = dv, spec = "TWFE_StYr_zDV"))
      m_tw_r <- feols_safe("y_raw ~ z_econ + z_cult | State + Year", sub, vcov = ~State)
      out_list[[4]] <- extract_fe(m_tw_r, list(regime = rnm, dv = dv, spec = "TWFE_StYr_raw"))
      # 3. TWFE + General Policy Controls (for non-benchmark DVs)
      if (!dv %in% c("policy_updated_social", "policy_updated_economic")) {
        m_tw_g <- feols_safe("y_z ~ z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year", sub, vcov = ~State)
        out_list[[5]] <- extract_fe(m_tw_g, list(regime = rnm, dv = dv, spec = "TWFE_CtrlGenPol_zDV"))
      }
    }
    bind_rows(out_list) %>% filter(term %in% c("z_cult", "z_econ"))
  })
})

# Also check 1970-1974 NEPA adoption wave specifically!
sub_7074 <- hist_df %>% filter(Year >= 1970, Year <= 1974)
nepa_7074 <- bind_rows(
  extract_fe(feols_safe("w_environment_state_nepas_21 ~ z_econ + z_cult | Year", sub_7074, vcov = ~State),
             list(regime = "0_1970_1974", dv = "w_environment_state_nepas_21", spec = "CrossSec_YearFE_raw")),
  extract_fe(feols_safe("w_environment_state_nepas_21 ~ z_econ + z_cult | State + Year", sub_7074, vcov = ~State),
             list(regime = "0_1970_1974", dv = "w_environment_state_nepas_21", spec = "TWFE_StYr_raw")),
  extract_fe(feols_safe("z_gasoline_tax ~ z_econ + z_cult | State + Year", sub_7074, vcov = ~State),
             list(regime = "0_1970_1974", dv = "z_gasoline_tax", spec = "TWFE_StYr_raw"))
) %>% filter(term %in% c("z_cult", "z_econ"))

# Formal Regime-Interaction Break Tests (Pooled across regimes with State + Year FE)
cat("--- Formal Regime-Interaction Break Tests (State + Year FE) ---\n")
break_tests <- bind_rows(
  # 1975-2019 (4 regimes)
  map_dfr(c("policy_updated_social", "policy_updated_economic", "Hist_EnvBin_75_19",
            "w_environment_solar_taxcredit_21", "z_gasoline_tax"), function(dv) {
    sub <- hist_df %>% filter(!is.na(Regime), !is.na(.data[[dv]])) %>%
      mutate(Regime = factor(Regime, levels = c("3_1999_2007", "1_1975_1989", "2_1990_1998", "4_2008_2019")))
    m <- feols_safe(paste0(dv, " ~ z_cult * Regime + z_econ * Regime | State + Year"), sub, vcov = ~State)
    extract_fe(m, list(window = "1975_2019", dv = dv, spec = "RegimeBreak_Ref9907_TWFE"))
  }),
  # 1990-2019 (3 regimes: 1990-98 vs 1999-07 vs 2008-19)
  map_dfr(c("Hist_ClimBin_90_19", "Hist_ClimOrd_90_19", "Hist_MandBin_90_19",
            "w4_environment_state_rps_21", "netmeter_yearadopted_21", "fgd_21"), function(dv) {
    sub <- hist_df %>% filter(Year >= 1990, Year <= 2019, !is.na(.data[[dv]])) %>%
      mutate(Regime = factor(Regime, levels = c("3_1999_2007", "2_1990_1998", "4_2008_2019")))
    m1 <- feols_safe(paste0(dv, " ~ z_cult * Regime + z_econ * Regime | State + Year"), sub, vcov = ~State)
    m2 <- feols_safe(paste0(dv, " ~ z_cult * Regime + z_econ * Regime + z_pol_econ + z_pol_soc | State + Year"), sub, vcov = ~State)
    bind_rows(
      extract_fe(m1, list(window = "1990_2019", dv = dv, spec = "RegimeBreak_Ref9907_TWFE")),
      extract_fe(m2, list(window = "1990_2019", dv = dv, spec = "RegimeBreak_Ref9907_CtrlGenPol"))
    )
  })
)

# Long-difference test within each regime (delta_Y on delta_z_cult + delta_z_econ)
ld_windows <- list(
  list(nm = "1975_to_1989", t0 = 1975, t1 = 1989, dvs = c("policy_updated_social", "policy_updated_economic", "Hist_EnvBin_75_19", "w_environment_solar_taxcredit_21", "z_gasoline_tax")),
  list(nm = "1990_to_1998", t0 = 1990, t1 = 1998, dvs = c("policy_updated_social", "policy_updated_economic", "Hist_ClimBin_90_19", "Hist_MandBin_90_19", "w4_environment_state_rps_21", "netmeter_yearadopted_21", "fgd_21", "z_gasoline_tax")),
  list(nm = "1999_to_2007", t0 = 1999, t1 = 2007, dvs = c("policy_updated_social", "policy_updated_economic", "Hist_ClimBin_90_19", "Hist_MandBin_90_19", "Pol_MandateCount", "w4_environment_state_rps_21", "netmeter_yearadopted_21", "z_gasoline_tax")),
  list(nm = "2008_to_2019", t0 = 2008, t1 = 2019, dvs = c("policy_updated_social", "policy_updated_economic", "Hist_ClimBin_90_19", "Hist_MandBin_90_19", "Pol_MandateCount", "w4_environment_state_rps_21", "netmeter_yearadopted_21", "z_gasoline_tax"))
)

res_ld <- map_dfr(ld_windows, function(w) {
  d0 <- hist_df %>% filter(Year == w$t0) %>% select(State, z_cult_0 = z_cult, z_econ_0 = z_econ, all_of(w$dvs))
  d1 <- hist_df %>% filter(Year == w$t1) %>% select(State, z_cult_1 = z_cult, z_econ_1 = z_econ, all_of(w$dvs))
  dw <- inner_join(d0, d1, by = "State", suffix = c("_0", "_1")) %>%
    mutate(d_cult = z_cult_1 - z_cult_0, d_econ = z_econ_1 - z_econ_0)
  map_dfr(w$dvs, function(dv) {
    dw$dy <- dw[[paste0(dv, "_1")]] - dw[[paste0(dv, "_0")]]
    if (sd(dw$dy, na.rm = TRUE) < 1e-6) return(tibble())
    # 1. Change-on-Change (dY ~ d_econ + d_cult)
    m_cc <- feols(dy ~ d_econ + d_cult, data = dw, vcov = "HC1")
    # 2. Change-on-Baseline-Level (dY ~ z_econ_0 + z_cult_0) -> Tests cross-sectional divergence!
    m_cl <- feols(dy ~ z_econ_0 + z_cult_0, data = dw, vcov = "HC1")
    # 3. Change-on-Both (dY ~ d_econ + d_cult + z_econ_0 + z_cult_0)
    m_cb <- feols(dy ~ d_econ + d_cult + z_econ_0 + z_cult_0, data = dw, vcov = "HC1")
    bind_rows(
      extract_fe(m_cc, list(window = w$nm, dv = dv, spec = "LD_ChangeOnChange")),
      extract_fe(m_cl, list(window = w$nm, dv = dv, spec = "LD_ChangeOnBaseLevel")),
      extract_fe(m_cb, list(window = w$nm, dv = dv, spec = "LD_ChangeOnBoth"))
    ) %>% filter(term != "(Intercept)")
  })
})

write_csv(bind_rows(res_4reg, nepa_7074), file.path(out_dir, "redteam_r2_c3a_02_four_regimes.csv"))
write_csv(break_tests, file.path(out_dir, "redteam_r2_c3a_02b_regime_breaks.csv"))
write_csv(res_ld, file.path(out_dir, "redteam_r2_c3a_02c_long_diffs.csv"))

cat("\nKey 4-Regime TWFE (Standardized DV) Comparison:\n")
res_4reg %>%
  filter(spec == "TWFE_StYr_zDV",
         dv %in% c("policy_updated_social", "policy_updated_economic", "Hist_EnvBin_75_19",
                   "w_environment_solar_taxcredit_21", "Hist_ClimBin_90_19", "Hist_MandBin_90_19",
                   "Pol_MandateCount", "w4_environment_state_rps_21", "netmeter_yearadopted_21", "z_gasoline_tax")) %>%
  select(dv, regime, term, est, pval, nobs) %>%
  pivot_wider(names_from = term, values_from = c(est, pval), names_sep = "_") %>%
  mutate(across(where(is.numeric), ~round(.x, 3))) %>%
  arrange(dv, regime) %>%
  as.data.frame() %>% print(row.names = FALSE)

cat("\nFormal Regime-Break Interaction Tests (Reference Regime = 1999-2007):\n")
break_tests %>%
  filter(grepl("z_cult", term)) %>%
  select(window, dv, spec, term, est, se, tstat, pval, nobs) %>%
  mutate(across(c(est, se, tstat, pval), ~round(.x, 3))) %>%
  as.data.frame() %>% print(row.names = FALSE)

cat("\nKey 4-Regime Cross-Sectional (Year FE, Standardized DV) Comparison:\n")
res_4reg %>%
  filter(spec == "CrossSec_YearFE_zDV",
         dv %in% c("policy_updated_social", "policy_updated_economic", "Hist_EnvBin_75_19",
                   "w_environment_solar_taxcredit_21", "Hist_ClimBin_90_19", "Hist_MandBin_90_19",
                   "Pol_MandateCount", "w4_environment_state_rps_21", "netmeter_yearadopted_21", "z_gasoline_tax")) %>%
  select(dv, regime, term, est, pval) %>%
  pivot_wider(names_from = term, values_from = c(est, pval), names_sep = "_") %>%
  mutate(across(where(is.numeric), ~round(.x, 3))) %>%
  arrange(dv, regime) %>%
  as.data.frame() %>% print(row.names = FALSE)

cat("\nKey Long-Difference Results (Change-on-Change vs Change-on-Baseline-Level):\n")
res_ld %>%
  filter(dv %in% c("policy_updated_social", "Hist_EnvBin_75_19", "Hist_ClimBin_90_19", "Hist_MandBin_90_19", "Pol_MandateCount", "w4_environment_state_rps_21"),
         spec %in% c("LD_ChangeOnChange", "LD_ChangeOnBaseLevel")) %>%
  mutate(across(where(is.numeric), ~round(.x, 3))) %>%
  as.data.frame() %>% print(row.names = FALSE)

# ==============================================================================
# PART 3: CONTIGUOUS BORDER-PAIR IDENTIFICATION (107 PAIRS, PairID^Year + State FE)
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 3: CONTIGUOUS BORDER-PAIR IDENTIFICATION (107 PAIRS, PairID^Year + State FE)\n")
cat("================================================================================\n")

# Stack 107 border pairs (214 pair-state rows per year)
pair_long <- bind_rows(
  bdr %>% select(PairID, State = State1),
  bdr %>% select(PairID, State = State2)
)
st_deg <- pair_long %>% count(State, name = "n_borders") %>% mutate(inv_deg = 1 / n_borders)
pair_long <- pair_long %>% left_join(st_deg, by = "State")

# Build v2 border panel (1999-2019)
v2_clean <- v2 %>%
  filter(Year >= 1999, Year <= 2019) %>%
  mutate(
    z_cult = (mass_cult_con_est - m_cult_ref) / sd_cult_ref,
    z_econ = (mass_econ_con_est - m_econ_ref) / sd_econ_ref,
    z_pol_econ = (policy_updated_economic - m_pecon_ref) / sd_pecon_ref,
    z_pol_soc  = (policy_updated_social - m_psoc_ref) / sd_psoc_ref,
    z_TW       = scale_ref(TW_MRP_Ideology, d_disc_ref$TW_MRP_Ideology),
    Year_num   = as.numeric(Year)
  )

bp_v2 <- pair_long %>%
  inner_join(v2_clean, by = "State", relationship = "many-to-many")

bp_windows <- list(
  "Full48_1999_2019"  = bp_v2,
  "Early48_1999_2007" = bp_v2 %>% filter(Year <= 2007),
  "Late48_2008_2019"  = bp_v2 %>% filter(Year >= 2008),
  "Disc40_1999_2016"  = bp_v2 %>% filter(Year <= 2016, in_discovery == TRUE)
)

res_bp_v2 <- map_dfr(names(bp_windows), function(wnm) {
  dat <- bp_windows[[wnm]]
  # Keep only pairs with both states present in that window-year
  dat <- dat %>% group_by(PairID, Year) %>% filter(n() == 2) %>% ungroup()
  map_dfr(c("Pol_MandateCount", "climate_irt", "RPS_binding"), function(dv) {
    m_unw  <- feols_safe(paste0(dv, " ~ z_econ + z_cult | State + PairID^Year"), dat, vcov = ~State + PairID)
    m_wgt  <- feols_safe(paste0(dv, " ~ z_econ + z_cult | State + PairID^Year"), dat, vcov = ~State + PairID, weights = ~inv_deg)
    m_ctrl <- feols_safe(paste0(dv, " ~ z_econ + z_cult + z_pol_econ + z_pol_soc | State + PairID^Year"), dat, vcov = ~State + PairID)
    m_c_wg <- feols_safe(paste0(dv, " ~ z_econ + z_cult + z_pol_econ + z_pol_soc | State + PairID^Year"), dat, vcov = ~State + PairID, weights = ~inv_deg)
    # Pure cross-sectional border-pair diff (PairID^Year only, no State FE)
    m_cs   <- feols_safe(paste0(dv, " ~ z_econ + z_cult | PairID^Year"), dat, vcov = ~State + PairID)
    bind_rows(
      extract_fe(m_unw,  list(window = wnm, dv = dv, spec = "BP_St_PairYr_Unw")),
      extract_fe(m_wgt,  list(window = wnm, dv = dv, spec = "BP_St_PairYr_InvDeg")),
      extract_fe(m_ctrl, list(window = wnm, dv = dv, spec = "BP_St_PairYr_CtrlGenPol")),
      extract_fe(m_c_wg, list(window = wnm, dv = dv, spec = "BP_St_PairYr_CtrlGenPol_InvDeg")),
      extract_fe(m_cs,   list(window = wnm, dv = dv, spec = "BP_CrossSec_PairYrOnly"))
    ) %>% filter(term %in% c("z_cult", "z_econ"))
  })
})

# Historical 4-regime Border-Pair test (1975-2019)!
bp_hist <- pair_long %>%
  inner_join(hist_df %>% filter(!is.na(Regime)), by = "State", relationship = "many-to-many")

res_bp_hist <- map_dfr(names(regimes_list), function(rnm) {
  dat <- bp_hist %>% filter(Regime == rnm)
  dvs_h <- if (rnm == "1_1975_1989") {
    c("policy_updated_social", "policy_updated_economic", "Hist_EnvBin_75_19", "w_environment_solar_taxcredit_21", "z_gasoline_tax")
  } else {
    c("policy_updated_social", "policy_updated_economic", "Hist_ClimBin_90_19", "Hist_MandBin_90_19", "w4_environment_state_rps_21", "netmeter_yearadopted_21", "z_gasoline_tax")
  }
  map_dfr(dvs_h, function(dv) {
    m1 <- feols_safe(paste0(dv, " ~ z_econ + z_cult | State + PairID^Year"), dat, vcov = ~State + PairID)
    m2 <- feols_safe(paste0(dv, " ~ z_econ + z_cult | PairID^Year"), dat, vcov = ~State + PairID)
    bind_rows(
      extract_fe(m1, list(regime = rnm, dv = dv, spec = "BP_St_PairYr")),
      extract_fe(m2, list(regime = rnm, dv = dv, spec = "BP_CrossSec_PairYrOnly"))
    ) %>% filter(term %in% c("z_cult", "z_econ"))
  })
})

write_csv(res_bp_v2, file.path(out_dir, "redteam_r2_c3a_03_border_pairs_v2.csv"))
write_csv(res_bp_hist, file.path(out_dir, "redteam_r2_c3a_03b_border_pairs_hist.csv"))

cat("\nBorder-Pair Results (1999-2019, 1999-2007, 2008-2019):\n")
res_bp_v2 %>%
  filter(spec %in% c("BP_St_PairYr_Unw", "BP_St_PairYr_InvDeg", "BP_St_PairYr_CtrlGenPol", "BP_CrossSec_PairYrOnly"),
         dv %in% c("Pol_MandateCount", "climate_irt")) %>%
  select(window, dv, spec, term, est, pval, nobs) %>%
  pivot_wider(names_from = term, values_from = c(est, pval), names_sep = "_") %>%
  mutate(across(where(is.numeric), ~round(.x, 3))) %>%
  as.data.frame() %>% print(row.names = FALSE)

cat("\nBorder-Pair Historical Regimes (State + PairID^Year FE):\n")
res_bp_hist %>%
  filter(spec == "BP_St_PairYr") %>%
  select(dv, regime, term, est, pval) %>%
  pivot_wider(names_from = term, values_from = c(est, pval), names_sep = "_") %>%
  mutate(across(where(is.numeric), ~round(.x, 3))) %>%
  arrange(dv, regime) %>%
  as.data.frame() %>% print(row.names = FALSE)

# ==============================================================================
# PART 4: CROSS-VALIDATION VS TAUSANOVITCH & WARSHAW (TW_MRP_Ideology)
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 4: TAUSANOVITCH & WARSHAW (TW_MRP_Ideology) CROSS-VALIDATION\n")
cat("================================================================================\n")

# Correlations by year
tw_cors <- map_dfr(c(1999, 2007, 2016, 2019), function(yr) {
  s <- v2_clean %>% filter(Year == yr)
  tibble(
    Year = yr,
    cor_TW_cult = cor(s$TW_MRP_Ideology, s$mass_cult_con_est, use = "complete.obs"),
    cor_TW_econ = cor(s$TW_MRP_Ideology, s$mass_econ_con_est, use = "complete.obs"),
    cor_cult_econ = cor(s$mass_cult_con_est, s$mass_econ_con_est, use = "complete.obs"),
    cor_TW_mand = cor(s$TW_MRP_Ideology, s$Pol_MandateCount, use = "complete.obs"),
    cor_cult_mand = cor(s$mass_cult_con_est, s$Pol_MandateCount, use = "complete.obs"),
    cor_econ_mand = cor(s$mass_econ_con_est, s$Pol_MandateCount, use = "complete.obs"),
    cor_TW_cirt = cor(s$TW_MRP_Ideology, s$climate_irt, use = "complete.obs"),
    cor_cult_cirt = cor(s$mass_cult_con_est, s$climate_irt, use = "complete.obs"),
    cor_econ_cirt = cor(s$mass_econ_con_est, s$climate_irt, use = "complete.obs")
  )
})
print(tw_cors %>% mutate(across(where(is.numeric), ~round(.x, 3))) %>% as.data.frame(), row.names = FALSE)

# Cross-sectional horse race (2000, 2007, 2016, 2019) + TWFE controlling for i(Year, z_TW)
tw_hr <- bind_rows(
  map_dfr(c(2000, 2007, 2016, 2019), function(yr) {
    s <- v2_clean %>% filter(Year == yr)
    map_dfr(c("Pol_MandateCount", "climate_irt"), function(dv) {
      m1 <- feols(as.formula(paste0(dv, " ~ z_TW")), data = s, vcov = "HC1")
      m2 <- feols(as.formula(paste0(dv, " ~ z_econ + z_cult")), data = s, vcov = "HC1")
      m3 <- feols(as.formula(paste0(dv, " ~ z_econ + z_cult + z_TW")), data = s, vcov = "HC1")
      bind_rows(
        extract_fe(m1, list(slice = paste0("CS_", yr), dv = dv, spec = "TW_only")),
        extract_fe(m2, list(slice = paste0("CS_", yr), dv = dv, spec = "Cult_Econ")),
        extract_fe(m3, list(slice = paste0("CS_", yr), dv = dv, spec = "Cult_Econ_plus_TW"))
      ) %>% filter(term != "(Intercept)")
    })
  }),
  # TWFE controlling for flexible year-specific sorting on TW_MRP_Ideology: i(Year, z_TW)
  map_dfr(list(
    list(nm = "TWFE_Full_1999_2019", dat = v2_clean),
    list(nm = "TWFE_Early_1999_2007", dat = v2_clean %>% filter(Year <= 2007)),
    list(nm = "TWFE_Late_2008_2019", dat = v2_clean %>% filter(Year >= 2008))
  ), function(cfg) {
    map_dfr(c("Pol_MandateCount", "climate_irt"), function(dv) {
      m_base <- feols_safe(paste0(dv, " ~ z_econ + z_cult | State + Year"), cfg$dat, vcov = ~State)
      m_twy  <- feols_safe(paste0(dv, " ~ z_econ + z_cult + i(Year, z_TW) | State + Year"), cfg$dat, vcov = ~State)
      m_twg  <- feols_safe(paste0(dv, " ~ z_econ + z_cult + z_pol_econ + z_pol_soc + i(Year, z_TW) | State + Year"), cfg$dat, vcov = ~State)
      bind_rows(
        extract_fe(m_base, list(slice = cfg$nm, dv = dv, spec = "TWFE_Base")),
        extract_fe(m_twy,  list(slice = cfg$nm, dv = dv, spec = "TWFE_Ctrl_Year_x_TW")),
        extract_fe(m_twg,  list(slice = cfg$nm, dv = dv, spec = "TWFE_Ctrl_Year_x_TW_plus_GenPol"))
      ) %>% filter(term %in% c("z_cult", "z_econ"))
    })
  })
)
write_csv(tw_cors, file.path(out_dir, "redteam_r2_c3a_04_tw_correlations.csv"))
write_csv(tw_hr, file.path(out_dir, "redteam_r2_c3a_04b_tw_horserace.csv"))

cat("\nTW_MRP Horse Race & TWFE + i(Year, z_TW) Control:\n")
tw_hr %>%
  filter(spec %in% c("Cult_Econ_plus_TW", "TWFE_Base", "TWFE_Ctrl_Year_x_TW", "TWFE_Ctrl_Year_x_TW_plus_GenPol")) %>%
  mutate(across(where(is.numeric), ~round(.x, 3))) %>%
  as.data.frame() %>% print(row.names = FALSE)

# ==============================================================================
# PART 5: PARAMETRIC EIV, SIMEX, RUBIN PROPAGATION & IV ON Pol_MandateCount
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 5: ERRORS-IN-VARIABLES, RUBIN PROPAGATION & SIMEX ON Pol_MandateCount\n")
cat("================================================================================\n")

gen_ar1_noise <- function(state_vec, se_vec, rho) {
  u <- numeric(length(state_vec))
  sts <- unique(state_vec)
  for (s in sts) {
    idx <- which(state_vec == s)
    n_t <- length(idx)
    z <- rnorm(n_t)
    if (rho == 0) {
      e <- z
    } else {
      e <- numeric(n_t)
      e[1] <- z[1]
      scale_innov <- sqrt(1 - rho^2)
      for (t in 2:n_t) e[t] <- rho * e[t - 1] + scale_innov * z[t]
    }
    u[idx] <- e * se_vec[idx]
  }
  u
}

# 5A. Exact Within-State Noise Variance vs Observed TWFE Variance as function of rho
snr_check <- map_dfr(list(
  list(nm = "Full_1999_2019", dat = v2_clean),
  list(nm = "Early_1999_2007", dat = v2_clean %>% filter(Year <= 2007)),
  list(nm = "Late_2008_2019", dat = v2_clean %>% filter(Year >= 2008))
), function(cfg) {
  dat <- cfg$dat %>% arrange(State, Year)
  var_obs_cult <- var(resid(feols(mass_cult_con_est ~ 1 | State + Year, data = dat)))
  var_obs_econ <- var(resid(feols(mass_econ_con_est ~ 1 | State + Year, data = dat)))
  map_dfr(c(0.00, 0.50, 0.70, 0.85, 0.90, 0.95), function(rho) {
    set.seed(101 + round(rho * 100))
    vc <- mean(replicate(80, {
      u <- gen_ar1_noise(dat$State, dat$mass_cult_con_se, rho)
      var(resid(feols(u ~ 1 | State + Year, data = mutate(dat, u = u))))
    }))
    ve <- mean(replicate(80, {
      u <- gen_ar1_noise(dat$State, dat$mass_econ_con_se, rho)
      var(resid(feols(u ~ 1 | State + Year, data = mutate(dat, u = u))))
    }))
    tibble(
      window = cfg$nm, rho = rho,
      var_twfe_cult = var_obs_cult, var_err_cult = vc,
      implied_reliability_cult = max(0, 1 - vc / var_obs_cult),
      ratio_err_to_obs_cult = vc / var_obs_cult,
      var_twfe_econ = var_obs_econ, var_err_econ = ve,
      implied_reliability_econ = max(0, 1 - ve / var_obs_econ),
      ratio_err_to_obs_econ = ve / var_obs_econ
    )
  })
})
write_csv(snr_check, file.path(out_dir, "redteam_r2_c3a_05a_eiv_snr_by_rho.csv"))
cat("\nWithin-State Reliability Audit (Var_TWFE_error(rho) vs Var_TWFE_obs):\n")
print(snr_check %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 5B. Exact Rubin's-Rules X-side Measurement Error Propagation + Cook-Stefanski SIMEX (lambda = 0, 0.5, 1, 1.5, 2 -> -1)
# on Pol_MandateCount (and climate_irt for direct benchmark)
rubin_agg <- function(ests, ses, base_est, base_se, base_p) {
  m_est <- mean(ests, na.rm = TRUE)
  w_var <- mean(ses^2, na.rm = TRUE)
  b_var <- var(ests, na.rm = TRUE)
  tot_se <- sqrt(w_var + (1 + 1 / length(ests)) * b_var)
  t_rubin <- m_est / tot_se
  p_rubin <- 2 * pnorm(-abs(t_rubin))
  tibble(
    point_est = base_est, point_se = base_se, point_p = base_p,
    mc_mean_est = m_est, mc_sd_est = sqrt(b_var),
    mc_within_se = sqrt(w_var), rubin_se = tot_se,
    rubin_t = t_rubin, rubin_p = p_rubin,
    pct_draws_p05 = 100 * mean(2 * pnorm(-abs(ests / ses)) < 0.05, na.rm = TRUE),
    pct_same_sign = 100 * mean(sign(ests) == sign(base_est), na.rm = TRUE),
    attenuation_ratio = m_est / base_est
  )
}

B_mc <- 250L
lambdas <- c(0.5, 1.0, 1.5, 2.0)

run_simex_rubin <- function(dat_in, wnm) {
  dat <- dat_in %>% filter(!is.na(mass_cult_con_est), !is.na(Pol_MandateCount), !is.na(climate_irt)) %>% arrange(State, Year)
  b_mand <- feols(Pol_MandateCount ~ z_econ + z_cult | State + Year, data = dat, vcov = ~State)
  b_m_ex <- feols(Pol_MandateCount ~ z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year, data = dat, vcov = ~State)
  b_cirt <- feols(climate_irt ~ z_econ + z_cult | State + Year, data = dat, vcov = ~State)

  rubin_rows <- list()
  simex_rows <- list()

  for (rho in c(0.00, 0.50, 0.85, 0.95)) {
    set.seed(20260501 + round(rho * 100))
    # Pre-draw B_mc base AR(1) unit-SE errors (so SIMEX lambda grid uses common random numbers!)
    Uc <- replicate(B_mc, gen_ar1_noise(dat$State, dat$mass_cult_con_se, rho))
    Ue <- replicate(B_mc, gen_ar1_noise(dat$State, dat$mass_econ_con_se, rho))

    # Track mean est at each lambda for SIMEX extrapolation
    lam_grid <- c(0, lambdas)
    est_mat_m  <- matrix(NA_real_, B_mc, length(lam_grid))
    est_mat_me <- matrix(NA_real_, B_mc, length(lam_grid))
    est_mat_c  <- matrix(NA_real_, B_mc, length(lam_grid))
    est_mat_m[, 1]  <- coef(b_mand)["z_cult"]
    est_mat_me[, 1] <- coef(b_m_ex)["z_cult"]
    est_mat_c[, 1]  <- coef(b_cirt)["z_cult"]

    se_l1_m <- se_l1_me <- se_l1_c <- numeric(B_mc)

    for (li in seq_along(lambdas)) {
      lam <- lambdas[li]
      sl  <- sqrt(lam)
      for (b in seq_len(B_mc)) {
        zc_b <- (dat$mass_cult_con_est + sl * Uc[, b] - m_cult_ref) / sd_cult_ref
        ze_b <- (dat$mass_econ_con_est + sl * Ue[, b] - m_econ_ref) / sd_econ_ref
        tmp <- dat; tmp$zc_b <- zc_b; tmp$ze_b <- ze_b
        mm  <- feols(Pol_MandateCount ~ ze_b + zc_b | State + Year, data = tmp, vcov = ~State)
        mme <- feols(Pol_MandateCount ~ ze_b + zc_b + z_pol_econ + z_pol_soc | State + Year, data = tmp, vcov = ~State)
        mc  <- feols(climate_irt ~ ze_b + zc_b | State + Year, data = tmp, vcov = ~State)
        est_mat_m[b, li + 1]  <- coef(mm)["zc_b"]
        est_mat_me[b, li + 1] <- coef(mme)["zc_b"]
        est_mat_c[b, li + 1]  <- coef(mc)["zc_b"]
        if (lam == 1.0) {
          se_l1_m[b]  <- se(mm)["zc_b"]
          se_l1_me[b] <- se(mme)["zc_b"]
          se_l1_c[b]  <- se(mc)["zc_b"]
        }
      }
    }

    # Rubin propagation at lambda = 1.0 (apples-to-apples with kill_c3_06)
    rubin_rows[[length(rubin_rows) + 1]] <- bind_rows(
      rubin_agg(est_mat_m[, 3],  se_l1_m,  coef(b_mand)["z_cult"], se(b_mand)["z_cult"], pvalue(b_mand)["z_cult"]) %>%
        mutate(window = wnm, rho = rho, model = "Pol_MandateCount"),
      rubin_agg(est_mat_me[, 3], se_l1_me, coef(b_m_ex)["z_cult"], se(b_m_ex)["z_cult"], pvalue(b_m_ex)["z_cult"]) %>%
        mutate(window = wnm, rho = rho, model = "Pol_MandateCount_CtrlGenPol"),
      rubin_agg(est_mat_c[, 3],  se_l1_c,  coef(b_cirt)["z_cult"], se(b_cirt)["z_cult"], pvalue(b_cirt)["z_cult"]) %>%
        mutate(window = wnm, rho = rho, model = "climate_irt")
    )

    # SIMEX quadratic & linear extrapolation back to lambda = -1
    fit_simex <- function(mat, nm_mod, base_est, base_se) {
      mu <- colMeans(mat)
      df_s <- tibble(lam = lam_grid, mu = mu)
      q_fit <- lm(mu ~ lam + I(lam^2), data = df_s)
      l_fit <- lm(mu ~ lam, data = df_s)
      pred_q <- as.numeric(predict(q_fit, newdata = tibble(lam = -1)))
      pred_l <- as.numeric(predict(l_fit, newdata = tibble(lam = -1)))
      tibble(
        window = wnm, rho = rho, model = nm_mod,
        naive_l0 = mu[1], l05 = mu[2], l10 = mu[3], l15 = mu[4], l20 = mu[5],
        simex_linear_m1 = pred_l, simex_quad_m1 = pred_q,
        naive_se = base_se
      )
    }
    simex_rows[[length(simex_rows) + 1]] <- bind_rows(
      fit_simex(est_mat_m,  "Pol_MandateCount", coef(b_mand)["z_cult"], se(b_mand)["z_cult"]),
      fit_simex(est_mat_me, "Pol_MandateCount_CtrlGenPol", coef(b_m_ex)["z_cult"], se(b_m_ex)["z_cult"]),
      fit_simex(est_mat_c,  "climate_irt", coef(b_cirt)["z_cult"], se(b_cirt)["z_cult"])
    )
  }
  list(rubin = bind_rows(rubin_rows), simex = bind_rows(simex_rows))
}

sr_full  <- run_simex_rubin(v2_clean, "Full50_1999_2019")
sr_early <- run_simex_rubin(v2_clean %>% filter(Year <= 2007), "Early50_1999_2007")
sr_late  <- run_simex_rubin(v2_clean %>% filter(Year >= 2008), "Late50_2008_2019")

res_rubin <- bind_rows(sr_full$rubin, sr_early$rubin, sr_late$rubin)
res_simex <- bind_rows(sr_full$simex, sr_early$simex, sr_late$simex)

write_csv(res_rubin, file.path(out_dir, "redteam_r2_c3a_05b_rubin_x_propagation.csv"))
write_csv(res_simex, file.path(out_dir, "redteam_r2_c3a_05c_simex_extrapolation.csv"))

cat("\nRubin's Rules X-Side Measurement Error Propagation (Pol_MandateCount vs climate_irt):\n")
res_rubin %>%
  select(window, model, rho, point_est, mc_mean_est, attenuation_ratio, point_se, rubin_se, rubin_p, pct_draws_p05) %>%
  mutate(across(where(is.numeric), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

cat("\nCook-Stefanski SIMEX Trajectory (lambda = 0 -> 2, extrapolated to -1):\n")
res_simex %>%
  mutate(across(where(is.numeric), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

  # 5C. Lag-2 and Lag-3 IV + Lead Placebos + State Linear Trends + Pre-1999 Baseline Sorting Horse Race
base_op <- hist_df %>%
  filter(Year == 1998) %>%
  select(State, z_cult_1998 = z_cult, z_econ_1998 = z_econ) %>%
  left_join(hist_df %>% filter(Year == 1990) %>% select(State, z_cult_1990 = z_cult, z_econ_1990 = z_econ), by = "State")

v2_iv <- hist_df %>%
  left_join(base_op, by = "State") %>%
  left_join(v2 %>% select(State, Year, climate_irt, RPS_binding, in_discovery), by = c("State", "Year")) %>%
  filter(Year >= 1995, Year <= 2019) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    z_cult_l1 = lag(z_cult, 1), z_cult_l2 = lag(z_cult, 2), z_cult_l3 = lag(z_cult, 3),
    z_econ_l1 = lag(z_econ, 1), z_econ_l2 = lag(z_econ, 2), z_econ_l3 = lag(z_econ, 3),
    z_cult_f1 = lead(z_cult, 1), z_cult_f2 = lead(z_cult, 2)
  ) %>%
  ungroup() %>%
  filter(Year >= 1999)
stopifnot(nrow(v2_iv) == 1050L, !any(duplicated(v2_iv[, c("State", "Year")])))

iv_lead_res <- map_dfr(list(
  list(nm = "Full50_1999_2019", dat = v2_iv),
  list(nm = "Early50_1999_2007", dat = v2_iv %>% filter(Year <= 2007)),
  list(nm = "Early_HoldA10_99_07", dat = v2_iv %>% filter(Year <= 2007, holdout_state == TRUE)),
  list(nm = "Early_Disc40_99_07",  dat = v2_iv %>% filter(Year <= 2007, holdout_state == FALSE)),
  list(nm = "Late50_2008_2019", dat = v2_iv %>% filter(Year >= 2008))
), function(cfg) {
  m_tw  <- feols_safe("Pol_MandateCount ~ z_econ + z_cult | State + Year", cfg$dat, vcov = ~State)
  m_b98 <- feols_safe("Pol_MandateCount ~ z_econ + z_cult + i(Year, z_cult_1998) + i(Year, z_econ_1998) | State + Year", cfg$dat, vcov = ~State)
  m_b90 <- feols_safe("Pol_MandateCount ~ z_econ + z_cult + i(Year, z_cult_1990) + i(Year, z_econ_1990) | State + Year", cfg$dat, vcov = ~State)
  m_iv2 <- feols_safe("Pol_MandateCount ~ 1 | State + Year | z_econ + z_cult ~ z_econ_l2 + z_cult_l2", cfg$dat, vcov = ~State)
  m_iv3 <- feols_safe("Pol_MandateCount ~ 1 | State + Year | z_econ + z_cult ~ z_econ_l3 + z_cult_l3", cfg$dat, vcov = ~State)
  m_ld1 <- feols_safe("Pol_MandateCount ~ z_econ + z_cult + z_cult_f1 | State + Year", cfg$dat, vcov = ~State)
  m_ld2 <- feols_safe("Pol_MandateCount ~ z_econ + z_cult + z_cult_f2 | State + Year", cfg$dat, vcov = ~State)
  m_trd <- feols_safe("Pol_MandateCount ~ z_econ + z_cult | State[Year_num] + Year", cfg$dat, vcov = ~State)
  m_c_b98 <- feols_safe("climate_irt ~ z_econ + z_cult + i(Year, z_cult_1998) + i(Year, z_econ_1998) | State + Year", cfg$dat, vcov = ~State)
  m_c_trd <- feols_safe("climate_irt ~ z_econ + z_cult | State[Year_num] + Year", cfg$dat, vcov = ~State)
  bind_rows(
    extract_fe(m_tw,  list(window = cfg$nm, dv = "Pol_MandateCount", spec = "TWFE_Base")),
    extract_fe(m_b98, list(window = cfg$nm, dv = "Pol_MandateCount", spec = "TWFE_Ctrl_Year_x_CultEcon1998")),
    extract_fe(m_b90, list(window = cfg$nm, dv = "Pol_MandateCount", spec = "TWFE_Ctrl_Year_x_CultEcon1990")),
    extract_fe(m_iv2, list(window = cfg$nm, dv = "Pol_MandateCount", spec = "IV_Lag2")),
    extract_fe(m_iv3, list(window = cfg$nm, dv = "Pol_MandateCount", spec = "IV_Lag3")),
    extract_fe(m_ld1, list(window = cfg$nm, dv = "Pol_MandateCount", spec = "Lead1_Joint")),
    extract_fe(m_ld2, list(window = cfg$nm, dv = "Pol_MandateCount", spec = "Lead2_Joint")),
    extract_fe(m_trd, list(window = cfg$nm, dv = "Pol_MandateCount", spec = "StateLinearTrends")),
    extract_fe(m_c_b98, list(window = cfg$nm, dv = "climate_irt", spec = "TWFE_Ctrl_Year_x_CultEcon1998")),
    extract_fe(m_c_trd, list(window = cfg$nm, dv = "climate_irt", spec = "StateLinearTrends"))
  ) %>% filter(term %in% c("z_cult", "z_econ", "fit_z_cult", "fit_z_econ", "z_cult_f1", "z_cult_f2"))
})
write_csv(iv_lead_res, file.path(out_dir, "redteam_r2_c3a_05d_iv_leads_trends.csv"))

cat("\nPol_MandateCount & climate_irt: Pre-1998 Baseline Sorting Horse Race, IV, Leads, and State Trends:\n")
print(iv_lead_res %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

cat("\n=== RED-TEAM R2 C3a SCRIPT COMPLETE ===\n")
