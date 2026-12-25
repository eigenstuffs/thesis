#!/usr/bin/env Rscript
# ==============================================================================
# HOSTILE REVIEWER 2 — KILL-TEST BRANCH C3
# Candidate 3: Polarized Cultural Representation Without Decarbonization
#   C3a: Culture-War Capture Above General Policy (z_cult vs z_econ)
#   C3b: Polarization Amplifies Cultural Responsiveness Specifically on Climate
#   C3c: Symbolic vs. Material Representation Decoupling
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(fixest)
  library(sensemakr)
})

setFixest_notes(FALSE)
options(scipen = 999, width = 160)

# Paths: read master data from shared cache, write outputs to THIS branch workspace
data_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel.rds"
post_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication/policy_index_outputs/state_climate_policy_liberalism_posterior_sample.RDS"
out_dir   <- "awh/outputs"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

cat("================================================================================\n")
cat("HOSTILE REVIEWER 2 KILL-TEST BATTERY: CANDIDATE 3 (CULTURAL POLARIZATION)\n")
cat("================================================================================\n\n")

df_raw <- readRDS(data_path)
post_raw <- readRDS(post_path)

# ==============================================================================
# 0. VARIABLE CONSTRUCTION (DISCOVERY-ANCHORED SCALING TO PREVENT HOLDOUT LEAKAGE)
# ==============================================================================
# Compute Base_Mfg_Share (1998-2000 mean, exact Hunter 3 definition) for all 50 states
base_extra <- df_raw %>%
  filter(Year %in% 1998:2000) %>%
  group_by(State) %>%
  summarise(
    Base_Mfg_Share = mean(GDP_Manufacturing_Share, na.rm = TRUE),
    Base_CoalProd_pc = mean(CoalProd_pc_MMBtu, na.rm = TRUE),
    .groups = "drop"
  )

# Compute Discovery mean & SD (1998-2016, in_discovery == TRUE) exactly matching Hunter 2
d_disc_ref <- df_raw %>%
  filter(in_discovery == TRUE) %>%
  left_join(base_extra, by = "State")

ref_stats <- function(x) c(m = mean(x, na.rm = TRUE), s = sd(x, na.rm = TRUE))

scale_ref <- function(x, ref_vec) {
  (x - mean(ref_vec, na.rm = TRUE)) / sd(ref_vec, na.rm = TRUE)
}

# Build full panel with exact Hunter 2 + Hunter 3 + Reviewer 2 diagnostic variables
df <- df_raw %>%
  left_join(base_extra, by = "State") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    # Lags & Leads (computed on FULL 1998-2020 panel per state)
    mass_econ_lag1  = lag(mass_econ_con_est, 1),
    mass_cult_lag1  = lag(mass_cult_con_est, 1),
    mass_econ_lag2  = lag(mass_econ_con_est, 2),
    mass_cult_lag2  = lag(mass_cult_con_est, 2),
    mass_econ_lag3  = lag(mass_econ_con_est, 3),
    mass_cult_lag3  = lag(mass_cult_con_est, 3),
    mass_econ_lag4  = lag(mass_econ_con_est, 4),
    mass_cult_lag4  = lag(mass_cult_con_est, 4),
    mass_econ_lag5  = lag(mass_econ_con_est, 5),
    mass_cult_lag5  = lag(mass_cult_con_est, 5),
    mass_econ_lead1 = lead(mass_econ_con_est, 1),
    mass_cult_lead1 = lead(mass_cult_con_est, 1),
    mass_econ_lead2 = lead(mass_econ_con_est, 2),
    mass_cult_lead2 = lead(mass_cult_con_est, 2),
    # 3-year centered/trailing rolling averages of opinion
    roll3_cult_trail = (mass_cult_con_est + lag(mass_cult_con_est, 1) + lag(mass_cult_con_est, 2)) / 3,
    roll3_econ_trail = (mass_econ_con_est + lag(mass_econ_con_est, 1) + lag(mass_econ_con_est, 2)) / 3,
    roll3_cult_cent  = (lag(mass_cult_con_est, 1) + mass_cult_con_est + lead(mass_cult_con_est, 1)) / 3,
    roll3_econ_cent  = (lag(mass_econ_con_est, 1) + mass_econ_con_est + lead(mass_econ_con_est, 1)) / 3,
    # Within / Between polarization on 1999-2016 and full 1999-2020
    pol_mean_full   = mean(Polarization[Year >= 1999], na.rm = TRUE),
    pol_within_full = Polarization - pol_mean_full,
    pol_mean_disc   = mean(Polarization[Year >= 1999 & Year <= 2016], na.rm = TRUE),
    pol_within_disc = Polarization - pol_mean_disc,
    # Policy lags
    climate_irt_l1  = lag(climate_irt, 1),
    climate_irt_l2  = lag(climate_irt, 2),
    climate_irt_l3  = lag(climate_irt, 3),
    climate_irt_l5  = lag(climate_irt, 5),
    Polarization_l1 = lag(Polarization, 1),
    d_cult          = mass_cult_con_est - lag(mass_cult_con_est, 1),
    d_econ          = mass_econ_con_est - lag(mass_econ_con_est, 1),
    d_clim          = climate_irt - lag(climate_irt, 1)
  ) %>%
  ungroup() %>%
  mutate(
    # Discovery-anchored z-scores (exact Hunter 2 scaling!)
    z_econ      = scale_ref(mass_econ_con_est, d_disc_ref$mass_econ_con_est),
    z_cult      = scale_ref(mass_cult_con_est, d_disc_ref$mass_cult_con_est),
    z_econ_l1   = scale_ref(mass_econ_lag1, d_disc_ref$mass_econ_con_lag1),
    z_cult_l1   = scale_ref(mass_cult_lag1, d_disc_ref$mass_cult_con_lag1),
    z_econ_l2   = scale_ref(mass_econ_lag2, d_disc_ref$mass_econ_con_est),
    z_cult_l2   = scale_ref(mass_cult_lag2, d_disc_ref$mass_cult_con_est),
    z_econ_l3   = scale_ref(mass_econ_lag3, d_disc_ref$mass_econ_con_est),
    z_cult_l3   = scale_ref(mass_cult_lag3, d_disc_ref$mass_cult_con_est),
    z_econ_l4   = scale_ref(mass_econ_lag4, d_disc_ref$mass_econ_con_est),
    z_cult_l4   = scale_ref(mass_cult_lag4, d_disc_ref$mass_cult_con_est),
    z_econ_l5   = scale_ref(mass_econ_lag5, d_disc_ref$mass_econ_con_est),
    z_cult_l5   = scale_ref(mass_cult_lag5, d_disc_ref$mass_cult_con_est),
    z_econ_lead1 = scale_ref(mass_econ_lead1, d_disc_ref$mass_econ_con_est),
    z_cult_lead1 = scale_ref(mass_cult_lead1, d_disc_ref$mass_cult_con_est),
    z_econ_lead2 = scale_ref(mass_econ_lead2, d_disc_ref$mass_econ_con_est),
    z_cult_lead2 = scale_ref(mass_cult_lead2, d_disc_ref$mass_cult_con_est),
    z_roll3_cult_trail = scale_ref(roll3_cult_trail, d_disc_ref$mass_cult_con_est),
    z_roll3_econ_trail = scale_ref(roll3_econ_trail, d_disc_ref$mass_econ_con_est),
    z_roll3_cult_cent  = scale_ref(roll3_cult_cent, d_disc_ref$mass_cult_con_est),
    z_roll3_econ_cent  = scale_ref(roll3_econ_cent, d_disc_ref$mass_econ_con_est),

    z_pol_econ  = scale_ref(policy_updated_economic, d_disc_ref$policy_updated_economic),
    z_pol_soc   = scale_ref(policy_updated_social, d_disc_ref$policy_updated_social),
    z_clim      = scale_ref(climate_irt, d_disc_ref$climate_irt),
    z_mand      = scale_ref(Pol_MandateCount, d_disc_ref$Pol_MandateCount),
    z_rps       = scale_ref(RPS_binding, d_disc_ref$RPS_binding),
    z_inc       = scale_ref(Pol_IncentiveEffCount, d_disc_ref$Pol_IncentiveEffCount),
    z_gastax    = scale_ref(GasTax, d_disc_ref$GasTax),

    z_ideo      = scale_ref(Ideology, d_disc_ref$Ideology),
    z_polar     = scale_ref(Polarization, d_disc_ref$Polarization),
    z_polar_l1  = scale_ref(Polarization_l1, d_disc_ref$Polarization_lag1),
    z_dems      = scale_ref(Dems, d_disc_ref$Dems),
    z_reps      = scale_ref(Reps, d_disc_ref$Reps),

    z_polar_between_disc = scale_ref(pol_mean_disc, d_disc_ref$Polarization),
    z_polar_within_disc  = pol_within_disc / sd(d_disc_ref$Polarization, na.rm = TRUE),
    z_polar_between_full = scale_ref(pol_mean_full, d_disc_ref$Polarization),
    z_polar_within_full  = pol_within_full / sd(d_disc_ref$Polarization, na.rm = TRUE),

    # Baseline cross-sectional moderators (standardized on Discovery)
    z_Base_Cult  = scale_ref(Base_MassCultCon, d_disc_ref$Base_MassCultCon),
    z_Base_Econ  = scale_ref(Base_MassEconCon, d_disc_ref$Base_MassEconCon),
    z_Base_Polar = scale_ref(Base_Polarization, d_disc_ref$Base_Polarization),
    z_Base_Mfg   = scale_ref(Base_Mfg_Share, d_disc_ref$Base_Mfg_Share),
    z_Base_Coal  = scale_ref(Base_CoalGen_Share, d_disc_ref$Base_CoalGen_Share),

    # Material outcomes & logs
    log_epc        = log(EmissionsPerCapita_tCO2),
    log_elec_pc    = log(pmax(Elec_CO2_pc, 0.01)),
    log_nonelec_pc = log(pmax(NonElec_CO2_pc, 0.01)),
    log_rgdp       = log(RealGDPPerCapita_2012USD),

    Year_num = as.numeric(Year),
    Year_c   = (Year - 2007.5) / 10,
    Post2008 = as.integer(Year >= 2008)
  )

# Standardize material outcomes on Discovery (Year >= 1999) for C3c apples-to-apples
d_disc99_ref <- df %>% filter(in_discovery == TRUE, Year >= 1999)
df <- df %>%
  mutate(
    z_log_epc     = scale_ref(log_epc, d_disc99_ref$log_epc),
    z_log_elec_pc = scale_ref(log_elec_pc, d_disc99_ref$log_elec_pc),
    z_log_nonelec = scale_ref(log_nonelec_pc, d_disc99_ref$log_nonelec_pc),
    z_coal        = scale_ref(Gen_Coal_Share, d_disc99_ref$Gen_Coal_Share),
    z_elec_ci     = scale_ref(Elec_CarbonIntensity_t_per_MWh, d_disc99_ref$Elec_CarbonIntensity_t_per_MWh),
    z_ci          = scale_ref(CarbonIntensity_kg_per_MMBtu, d_disc99_ref$CarbonIntensity_kg_per_MMBtu),
    z_windsolar   = scale_ref(Gen_WindSolar_Share, d_disc99_ref$Gen_WindSolar_Share),
    z_clim99      = scale_ref(climate_irt, d_disc99_ref$climate_irt),
    z_mand99      = scale_ref(Pol_MandateCount, d_disc99_ref$Pol_MandateCount),
    z_rps99       = scale_ref(RPS_binding, d_disc99_ref$RPS_binding)
  )

# Helper: drop rows with NA in any formula variable BEFORE feols() so fixest::i(Year, x)
# never hits the 21-vs-22-year dimension mismatch when Year==2020 has NA opinion.
feols_clean <- function(fml, data, vcov = ~State) {
  f <- as.formula(fml)
  vars <- intersect(all.vars(f), names(data))
  sub <- data %>% filter(if_all(all_of(vars), ~ !is.na(.x)))
  if (nrow(sub) < 10) return(NULL)
  feols(f, data = sub, vcov = vcov)
}

# Helper to extract feols coefficients safely
extract_fe <- function(mod, meta = list()) {
  ct <- as.data.frame(coeftable(mod))
  ct$term <- rownames(ct)
  rownames(ct) <- NULL
  names(ct) <- c("est", "se", "tstat", "pval", "term")
  wr2 <- tryCatch(as.numeric(fitstat(mod, "wr2")[[1]]), error = function(e) NA_real_)
  out <- as_tibble(ct) %>%
    select(term, est, se, tstat, pval) %>%
    mutate(nobs = nobs(mod), r2_within = wr2)
  for (nm in names(meta)) out[[nm]] <- meta[[nm]]
  out
}

# Construct ClimateExcess_resid (Discovery-fit projection applied cleanly out-of-sample, plus within-split)
m_exc_disc <- feols(z_clim ~ z_pol_econ + z_pol_soc | Year, data = df %>% filter(in_discovery == TRUE, Year >= 1999))
# Also compute pooled within-year residual on full 1999-2020 sample
m_exc_full <- feols(z_clim ~ z_pol_econ + z_pol_soc | Year, data = df %>% filter(Year >= 1999))
df$ClimateExcess_full <- NA_real_
df$ClimateExcess_full[df$Year >= 1999] <- resid(m_exc_full)
df$ClimateExcess_disc_only <- NA_real_
df$ClimateExcess_disc_only[df$in_discovery == TRUE & df$Year >= 1999] <- resid(m_exc_disc)

# Define splits cleanly
splits <- list(
  Discovery_40st_99_16 = df %>% filter(in_discovery == TRUE, Year >= 1999),
  HoldoutA_10st_99_16  = df %>% filter(holdout_state == TRUE, Year >= 1999, Year <= 2016),
  HoldoutA_10st_99_20  = df %>% filter(holdout_state == TRUE, Year >= 1999),
  HoldoutB_40st_17_20  = df %>% filter(holdout_state == FALSE, Year >= 2017),
  HoldoutB_50st_17_20  = df %>% filter(Year >= 2017),
  Full_50st_99_20      = df %>% filter(Year >= 1999)
)

# Verify posterior draws match master_panel climate_irt
post_mean <- post_raw %>%
  group_by(abb, year) %>%
  summarise(post_m = mean(value), post_sd = sd(value), .groups = "drop") %>%
  rename(State = abb, Year = year)

chk_post <- df %>% filter(Year >= 1999) %>% inner_join(post_mean, by = c("State", "Year"))
cat(sprintf("Posterior verification: N=%d, cor(climate_irt, post_mean)=%.6f, cor(climate_irt_se, post_sd)=%.6f, max_abs_diff=%.6f\n\n",
            nrow(chk_post),
            cor(chk_post$climate_irt, chk_post$post_m),
            cor(chk_post$climate_irt_se, chk_post$post_sd),
            max(abs(chk_post$climate_irt - chk_post$post_m))))

# ==============================================================================
# PART 0: DESCRIPTIVES, RELIABILITY / NOISE AUDIT, & BASELINE CONVERGENCE
# ==============================================================================
cat("================================================================================\n")
cat("PART 0: SIGNAL-TO-NOISE RELIABILITY & BASELINE CONVERGENCE DIAGNOSTICS\n")
cat("================================================================================\n")

rel_vars <- list(
  list(v = "mass_cult_con_est", se = "mass_cult_con_se"),
  list(v = "mass_econ_con_est", se = "mass_econ_con_se"),
  list(v = "climate_irt",       se = "climate_irt_se"),
  list(v = "policy_updated_economic", se = "policy_updated_economic_se"),
  list(v = "policy_updated_social",   se = "policy_updated_social_se"),
  list(v = "Polarization",      se = NA_character_)
)

rel_tbl <- map_dfr(c("Discovery_40st_99_16", "HoldoutA_10st_99_20", "HoldoutB_50st_17_20", "Full_50st_99_20"), function(sp_nm) {
  sub0 <- splits[[sp_nm]]
  map_dfr(rel_vars, function(rv) {
    sub <- sub0 %>% filter(!is.na(.data[[rv$v]]))
    x <- sub[[rv$v]]
    tw <- resid(feols(as.formula(paste0(rv$v, " ~ 1 | State + Year")), data = sub))
    st_m <- sub %>% group_by(State) %>% summarise(m = mean(.data[[rv$v]]), .groups = "drop") %>% pull(m)
    # First-difference SD
    sub_d <- sub %>% arrange(State, Year) %>% group_by(State) %>% mutate(dx = .data[[rv$v]] - lag(.data[[rv$v]])) %>% ungroup()
    sd_dx <- sd(sub_d$dx, na.rm = TRUE)
    mean_se <- if (!is.na(rv$se)) mean(sub[[rv$se]], na.rm = TRUE) else NA_real_
    rms_se  <- if (!is.na(rv$se)) sqrt(mean(sub[[rv$se]]^2, na.rm = TRUE)) else NA_real_
    # Naive IID reliability = 1 - E[se^2]/Var(twfe_resid)
    noise_to_twfe_sd <- if (!is.na(rms_se)) rms_se / sd(tw) else NA_real_
    rel_total <- if (!is.na(rms_se)) 1 - (rms_se^2 / var(x)) else NA_real_
    rel_twfe_iid <- if (!is.na(rms_se)) 1 - (rms_se^2 / var(tw)) else NA_real_
    tibble(
      split = sp_nm, var = rv$v, n = nrow(sub),
      sd_total = sd(x), sd_between = sd(st_m), sd_twfe = sd(tw),
      pct_twfe_var = 100 * var(tw) / var(x),
      sd_first_diff = sd_dx,
      mean_se = mean_se, rms_se = rms_se,
      se_over_twfe_sd = noise_to_twfe_sd,
      rel_total_iid = rel_total,
      rel_twfe_iid = rel_twfe_iid
    )
  })
})
write_csv(rel_tbl, file.path(out_dir, "kill_c3_00_descriptives_reliability.csv"))
print(rel_tbl %>% filter(split %in% c("Discovery_40st_99_16", "Full_50st_99_20")) %>%
        select(split, var, n, sd_total, sd_twfe, pct_twfe_var, sd_first_diff, mean_se, se_over_twfe_sd, rel_twfe_iid) %>%
        mutate(across(where(is.numeric), ~round(.x, 3))) %>% as.data.frame(), row.names = FALSE)

# Check Baseline Convergence Correlations across Discovery vs Holdout A vs Full 50 states
cat("\n--- Baseline Convergence Correlations (1999->2007, 2007->2016, 2016->2019, 1999->2019) ---\n")
conv_tbl <- map_dfr(list(
  list(nm = "Discovery_40", dat = df %>% filter(holdout_state == FALSE)),
  list(nm = "HoldoutA_10",  dat = df %>% filter(holdout_state == TRUE)),
  list(nm = "Full_50",      dat = df)
), function(grp) {
  w <- grp$dat %>%
    filter(Year %in% c(1999, 2007, 2016, 2019, 2020)) %>%
    select(State, Year, mass_cult_con_est, mass_econ_con_est, climate_irt, Polarization, Base_Mfg_Share) %>%
    pivot_wider(names_from = Year, values_from = c(mass_cult_con_est, mass_econ_con_est, climate_irt, Polarization, Base_Mfg_Share))
  tibble(
    sample = grp$nm,
    cor_cult99_dcult99_07 = cor(w$mass_cult_con_est_1999, w$mass_cult_con_est_2007 - w$mass_cult_con_est_1999),
    cor_cult07_dcult07_16 = cor(w$mass_cult_con_est_2007, w$mass_cult_con_est_2016 - w$mass_cult_con_est_2007),
    cor_cult16_dcult16_19 = cor(w$mass_cult_con_est_2016, w$mass_cult_con_est_2019 - w$mass_cult_con_est_2016),
    cor_cult99_dcult99_19 = cor(w$mass_cult_con_est_1999, w$mass_cult_con_est_2019 - w$mass_cult_con_est_1999),
    cor_cult99_dclim99_19 = cor(w$mass_cult_con_est_1999, w$climate_irt_2019 - w$climate_irt_1999),
    cor_pol99_dclim99_19  = cor(w$Polarization_1999, w$climate_irt_2019 - w$climate_irt_1999, use = "complete.obs"),
    cor_pol_mfg           = cor(w$Polarization_1999, w$Base_Mfg_Share_1999, use = "complete.obs"),
    cor_cult99_mfg        = cor(w$mass_cult_con_est_1999, w$Base_Mfg_Share_1999, use = "complete.obs")
  )
})
print(conv_tbl %>% mutate(across(where(is.numeric), ~round(.x, 3))) %>% as.data.frame(), row.names = FALSE)

# ==============================================================================
# PART 1: EXACT SPLIT COMPARISON — DISCOVERY | HOLDOUT A | HOLDOUT B | FULL SAMPLE
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 1A: CLAIM C3a ACROSS ALL SPLITS (DISCOVERY | HOLDOUT A | HOLDOUT B | FULL)\n")
cat("================================================================================\n")

c3a_specs <- list(
  list(name = "Clim_TWFE_StClust",       fml = "climate_irt ~ z_econ + z_cult | State + Year", vcov = ~State),
  list(name = "Clim_TWFE_2Way",          fml = "climate_irt ~ z_econ + z_cult | State + Year", vcov = ~State + Year),
  list(name = "Mand_TWFE_StClust",       fml = "Pol_MandateCount ~ z_econ + z_cult | State + Year", vcov = ~State),
  list(name = "RPS_TWFE_StClust",        fml = "RPS_binding ~ z_econ + z_cult | State + Year", vcov = ~State),
  list(name = "ClimExcess_DirectCtrl",   fml = "climate_irt ~ z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year", vcov = ~State),
  list(name = "ClimExcess_Resid_TWFE",   fml = "ClimateExcess_full ~ z_econ + z_cult + z_ideo + z_polar | State + Year", vcov = ~State),
  list(name = "Clim_Lag1_Thru2020",      fml = "climate_irt ~ z_econ_l1 + z_cult_l1 | State + Year", vcov = ~State),
  list(name = "Mand_Lag1_Thru2020",      fml = "Pol_MandateCount ~ z_econ_l1 + z_cult_l1 | State + Year", vcov = ~State),
  list(name = "Clim_YearFE_CS",          fml = "climate_irt ~ z_econ + z_cult | Year", vcov = ~State),
  list(name = "ClimExcess_YearFE_CS",    fml = "climate_irt ~ z_econ + z_cult + z_pol_econ + z_pol_soc | Year", vcov = ~State)
)

res_c3a_splits <- map_dfr(names(splits), function(sp_nm) {
  dat <- splits[[sp_nm]]
  map_dfr(c3a_specs, function(sp) {
    m <- tryCatch(feols_clean(sp$fml, data = dat, vcov = sp$vcov), error = function(e) NULL)
    if (is.null(m)) return(NULL)
    extract_fe(m, list(split = sp_nm, spec = sp$name))
  })
})

# Also add Holdout B Long-Difference (2016 -> 2019 for contemp opinion, 2016 -> 2020 for lag1 opinion!)
hb_ld <- map_dfr(list(
  list(nm = "HoldoutB_LD_40st_16_19", dat = df %>% filter(holdout_state == FALSE, Year %in% c(2016, 2019)), t1 = 2019),
  list(nm = "HoldoutB_LD_50st_16_19", dat = df %>% filter(Year %in% c(2016, 2019)), t1 = 2019),
  list(nm = "HoldoutB_LD_50st_16_20_lag1", dat = df %>% filter(Year %in% c(2016, 2020)), t1 = 2020)
), function(cfg) {
  w <- cfg$dat %>%
    select(State, Year, climate_irt, Pol_MandateCount, RPS_binding, z_econ, z_cult, z_econ_l1, z_cult_l1, z_pol_econ, z_pol_soc) %>%
    pivot_wider(names_from = Year, values_from = -c(State, Year))
  t1 <- as.character(cfg$t1)
  w <- w %>% mutate(
    d_clim = .data[[paste0("climate_irt_", t1)]] - climate_irt_2016,
    d_mand = .data[[paste0("Pol_MandateCount_", t1)]] - Pol_MandateCount_2016,
    d_pe   = .data[[paste0("z_pol_econ_", t1)]] - z_pol_econ_2016,
    d_ps   = .data[[paste0("z_pol_soc_", t1)]] - z_pol_soc_2016,
    dx_e   = if (cfg$t1 == 2019) .data[[paste0("z_econ_", t1)]] - z_econ_2016 else .data[[paste0("z_econ_l1_", t1)]] - z_econ_l1_2016,
    dx_c   = if (cfg$t1 == 2019) .data[[paste0("z_cult_", t1)]] - z_cult_2016 else .data[[paste0("z_cult_l1_", t1)]] - z_cult_l1_2016
  )
  m1 <- feols(d_clim ~ dx_e + dx_c, data = w, vcov = "HC1")
  m2 <- feols(d_mand ~ dx_e + dx_c, data = w, vcov = "HC1")
  m3 <- feols(d_clim ~ dx_e + dx_c + d_pe + d_ps, data = w, vcov = "HC1")
  bind_rows(
    extract_fe(m1, list(split = cfg$nm, spec = "LD_Clim")),
    extract_fe(m2, list(split = cfg$nm, spec = "LD_Mand")),
    extract_fe(m3, list(split = cfg$nm, spec = "LD_ClimExcess"))
  ) %>% filter(term != "(Intercept)")
})

# Subperiod evolution of z_cult vs z_econ on Full 50 states (1999-2007 vs 2008-2016 vs 2017-2019)
subper_50 <- map_dfr(list(
  list(nm = "Full50_1999_2007", dat = df %>% filter(Year >= 1999, Year <= 2007)),
  list(nm = "Full50_2008_2016", dat = df %>% filter(Year >= 2008, Year <= 2016)),
  list(nm = "Full50_2017_2019", dat = df %>% filter(Year >= 2017, Year <= 2019)),
  list(nm = "Full50_2008_2019", dat = df %>% filter(Year >= 2008, Year <= 2019))
), function(cfg) {
  m1 <- feols(climate_irt ~ z_econ + z_cult | State + Year, data = cfg$dat, vcov = ~State)
  m2 <- feols(Pol_MandateCount ~ z_econ + z_cult | State + Year, data = cfg$dat, vcov = ~State)
  m3 <- feols(climate_irt ~ z_econ + z_cult | Year, data = cfg$dat, vcov = ~State)
  bind_rows(
    extract_fe(m1, list(split = cfg$nm, spec = "Subper_Clim_TWFE")),
    extract_fe(m2, list(split = cfg$nm, spec = "Subper_Mand_TWFE")),
    extract_fe(m3, list(split = cfg$nm, spec = "Subper_Clim_YearFE"))
  )
})

res_c3a_all <- bind_rows(res_c3a_splits, hb_ld, subper_50)
write_csv(res_c3a_all, file.path(out_dir, "kill_c3_01_splits_c3a.csv"))

cat("--- C3a Key Split Comparison Table (z_cult & z_econ) ---\n")
res_c3a_splits %>%
  filter(spec %in% c("Clim_TWFE_StClust", "Mand_TWFE_StClust", "ClimExcess_DirectCtrl", "Clim_Lag1_Thru2020", "Clim_YearFE_CS"),
         term %in% c("z_cult", "z_econ", "z_cult_l1", "z_econ_l1")) %>%
  select(spec, split, term, est, se, pval, nobs) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

cat("\n--- Holdout B Long Differences (2016->2019 / 2016->2020) & Full-50 Subperiods ---\n")
bind_rows(hb_ld, subper_50) %>%
  filter(term %in% c("dx_c", "dx_e", "z_cult", "z_econ")) %>%
  select(spec, split, term, est, se, pval, nobs) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

# ==============================================================================
# PART 1B: CLAIM C3b ACROSS ALL SPLITS (z_cult * z_polar + i(Year, z_econ) + i(Year, z_cult))
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 1B: CLAIM C3b ACROSS ALL SPLITS (DISCOVERY | HOLDOUT A | HOLDOUT B | FULL)\n")
cat("================================================================================\n")

c3b_specs <- list(
  list(name = "z_clim_M3_StClust", fml = "z_clim ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", vcov = ~State),
  list(name = "z_clim_M3_2Way",    fml = "z_clim ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", vcov = ~State + Year),
  list(name = "z_mand_M3_StClust", fml = "z_mand ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", vcov = ~State),
  list(name = "z_rps_M3_StClust",  fml = "z_rps  ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", vcov = ~State),
  list(name = "z_clim_Lag1_Thru2020", fml = "z_clim ~ (z_econ_l1 + z_cult_l1) * z_polar_l1 + i(Year, z_econ_l1) + i(Year, z_cult_l1) | State + Year", vcov = ~State),
  list(name = "z_mand_Lag1_Thru2020", fml = "z_mand ~ (z_econ_l1 + z_cult_l1) * z_polar_l1 + i(Year, z_econ_l1) + i(Year, z_cult_l1) | State + Year", vcov = ~State),
  list(name = "z_rps_Lag1_Thru2020",  fml = "z_rps  ~ (z_econ_l1 + z_cult_l1) * z_polar_l1 + i(Year, z_econ_l1) + i(Year, z_cult_l1) | State + Year", vcov = ~State),
  list(name = "z_clim_DemsReps",   fml = "z_clim ~ (z_econ + z_cult) * (z_dems + z_reps) + i(Year, z_econ) + i(Year, z_cult) | State + Year", vcov = ~State),
  list(name = "z_mand_DemsReps",   fml = "z_mand ~ (z_econ + z_cult) * (z_dems + z_reps) + i(Year, z_econ) + i(Year, z_cult) | State + Year", vcov = ~State),
  list(name = "z_rps_DemsReps",    fml = "z_rps  ~ (z_econ + z_cult) * (z_dems + z_reps) + i(Year, z_econ) + i(Year, z_cult) | State + Year", vcov = ~State),
  list(name = "z_clim_NoYrSlopes_Base", fml = "z_clim ~ (z_econ + z_cult) * z_polar | State + Year", vcov = ~State),
  list(name = "z_clim_YearFE_CS",  fml = "z_clim ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | Year", vcov = ~State)
)

res_c3b_splits <- map_dfr(names(splits), function(sp_nm) {
  dat <- splits[[sp_nm]]
  map_dfr(c3b_specs, function(sp) {
    m <- tryCatch(feols_clean(sp$fml, data = dat, vcov = sp$vcov), error = function(e) NULL)
    if (is.null(m)) return(NULL)
    extract_fe(m, list(split = sp_nm, spec = sp$name)) %>%
      filter(!grepl("^Year::", term))
  })
})

# Also check Polarization Tercile Monotonicity on Discovery vs Full Sample
terc_res <- map_dfr(c("Discovery_40st_99_16", "Full_50st_99_20"), function(sp_nm) {
  dat <- splits[[sp_nm]] %>%
    filter(!is.na(Polarization), !is.na(z_cult)) %>%
    mutate(pol_terc = factor(ntile(Polarization, 3), labels = c("LowPol", "MidPol", "HighPol")))
  map_dfr(c("z_clim", "z_mand", "z_rps"), function(y) {
    m <- feols(as.formula(paste0(y, " ~ (z_econ + z_cult) * pol_terc + i(Year, z_econ) + i(Year, z_cult) | State + Year")),
               data = dat, vcov = ~State)
    extract_fe(m, list(split = sp_nm, spec = paste0(y, "_Terciles"))) %>%
      filter(!grepl("^Year::", term))
  })
})

res_c3b_all <- bind_rows(res_c3b_splits, terc_res)
write_csv(res_c3b_all, file.path(out_dir, "kill_c3_02_splits_c3b.csv"))

cat("--- C3b Key Split Comparison Table (z_cult:z_polar, z_cult_l1:z_polar_l1, z_cult:z_reps) ---\n")
res_c3b_splits %>%
  filter(spec %in% c("z_clim_M3_StClust", "z_clim_M3_2Way", "z_mand_M3_StClust", "z_rps_M3_StClust",
                     "z_clim_Lag1_Thru2020", "z_mand_Lag1_Thru2020", "z_rps_Lag1_Thru2020", "z_clim_DemsReps"),
         grepl("z_cult.*:z_polar|z_cult:z_reps|z_cult:z_dems|z_econ.*:z_polar", term)) %>%
  select(spec, split, term, est, se, pval, nobs) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

cat("\n--- C3b Polarization Tercile Monotonicity (Discovery vs Full Sample) ---\n")
terc_res %>%
  filter(grepl("z_cult:pol_terc", term)) %>%
  select(spec, split, term, est, se, pval) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

# ==============================================================================
# PART 1C: CLAIM C3c — SYMBOLIC VS MATERIAL DECOUPLING ACROSS SPLITS & 21-YR LD
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 1C: CLAIM C3c — SYMBOLIC VS MATERIAL DECOUPLING (TWFE LAGS 0-5 & LONG DIFFS)\n")
cat("================================================================================\n")

c3c_dvs <- c("z_clim99", "z_mand99", "z_rps99", "z_log_epc", "z_log_elec_pc", "z_log_nonelec",
             "z_coal", "z_elec_ci", "z_windsolar")

# TWFE Lags 0, 1, 2, 3, 5 on Discovery, Holdout A (99-20), and Full 50 (99-20)
c3c_twfe <- map_dfr(c("Discovery_40st_99_16", "HoldoutA_10st_99_20", "Full_50st_99_20"), function(sp_nm) {
  dat <- splits[[sp_nm]]
  map_dfr(c3c_dvs, function(y) {
    map_dfr(list(
      list(lag = "lag0", rhs = "z_econ + z_cult"),
      list(lag = "lag1", rhs = "z_econ_l1 + z_cult_l1"),
      list(lag = "lag2", rhs = "z_econ_l2 + z_cult_l2"),
      list(lag = "lag3", rhs = "z_econ_l3 + z_cult_l3"),
      list(lag = "lag5", rhs = "z_econ_l5 + z_cult_l5")
    ), function(lg) {
      m <- feols(as.formula(paste0(y, " ~ ", lg$rhs, " | State + Year")), data = dat, vcov = ~State)
      extract_fe(m, list(split = sp_nm, dv = y, spec = paste0("TWFE_", lg$lag)))
    })
  })
})

# Also test z_cult:z_polar on material outcomes in Full 50 states!
c3c_pol_mat <- map_dfr(c3c_dvs, function(y) {
  m <- feols_clean(paste0(y, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year"),
                   data = splits$Full_50st_99_20, vcov = ~State)
  extract_fe(m, list(split = "Full_50st_99_20", dv = y, spec = "TWFE_PolarInt")) %>%
    filter(term %in% c("z_cult:z_polar", "z_econ:z_polar"))
})

# Long differences: 17-yr (1999->2016) Discovery & Full50, 20-yr (1999->2019), 21-yr (1999->2020 using lag1 opinion & d_clim)
ld_configs <- list(
  list(nm = "LD17_Disc40_99_16", dat = df %>% filter(holdout_state == FALSE, Year %in% c(1999, 2016)), t1 = 2016, use_l1 = FALSE),
  list(nm = "LD17_Full50_99_16", dat = df %>% filter(Year %in% c(1999, 2016)), t1 = 2016, use_l1 = FALSE),
  list(nm = "LD20_Full50_99_19", dat = df %>% filter(Year %in% c(1999, 2019)), t1 = 2019, use_l1 = FALSE),
  list(nm = "LD21_Full50_99_20_lag1Op", dat = df %>% filter(Year %in% c(1999, 2020)), t1 = 2020, use_l1 = TRUE)
)

c3c_ld <- map_dfr(ld_configs, function(cfg) {
  w <- cfg$dat %>%
    select(State, Year, z_econ, z_cult, z_econ_l1, z_cult_l1, all_of(c3c_dvs)) %>%
    pivot_wider(names_from = Year, values_from = -c(State, Year))
  t1 <- as.character(cfg$t1)
  map_dfr(c3c_dvs, function(y) {
    tmp <- tibble(
      dy    = w[[paste0(y, "_", t1)]] - w[[paste0(y, "_1999")]],
      decon = if (!cfg$use_l1) w[[paste0("z_econ_", t1)]] - w$z_econ_1999 else w[[paste0("z_econ_l1_", t1)]] - w$z_econ_l1_1999,
      dcult = if (!cfg$use_l1) w[[paste0("z_cult_", t1)]] - w$z_cult_1999 else w[[paste0("z_cult_l1_", t1)]] - w$z_cult_l1_1999,
      dclim = w[[paste0("z_clim99_", t1)]] - w$z_clim99_1999,
      base_cult = w$z_cult_1999,
      base_econ = w$z_econ_1999
    )
    m_chg  <- feols(dy ~ decon + dcult, data = tmp, vcov = "HC1")
    m_clim <- feols(dy ~ dclim, data = tmp, vcov = "HC1")
    m_base <- feols(dy ~ base_econ + base_cult, data = tmp, vcov = "HC1")
    bind_rows(
      extract_fe(m_chg,  list(split = cfg$nm, dv = y, spec = "LD_ChangeOnChange")),
      extract_fe(m_clim, list(split = cfg$nm, dv = y, spec = "LD_On_dClim")),
      extract_fe(m_base, list(split = cfg$nm, dv = y, spec = "LD_On_Base1999"))
    ) %>% filter(term != "(Intercept)")
  })
})

res_c3c_all <- bind_rows(c3c_twfe, c3c_pol_mat, c3c_ld)
write_csv(res_c3c_all, file.path(out_dir, "kill_c3_03_splits_c3c.csv"))

cat("--- C3c Full-50 TWFE (lag0, lag3, lag5) & 20/21-yr Long Differences ---\n")
c3c_twfe %>%
  filter(split == "Full_50st_99_20", spec %in% c("TWFE_lag0", "TWFE_lag3", "TWFE_lag5"), grepl("z_cult", term)) %>%
  select(dv, spec, term, est, se, pval) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

cat("\n--- C3c Long Differences (LD20_Full50_99_19 & LD21_Full50_99_20_lag1Op) ---\n")
c3c_ld %>%
  filter(split %in% c("LD20_Full50_99_19", "LD21_Full50_99_20_lag1Op"),
         term %in% c("dcult", "dclim", "base_cult")) %>%
  select(split, spec, dv, term, est, se, pval) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

# ==============================================================================
# PART 2: THE KILLER CONFOUNDING BATTERY (CONVERGENCE, REGION/DIV FE, TRENDS, C5 HORSE RACE!)
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 2A: KILLER CONFOUNDING BATTERY FOR C3a (DISCOVERY vs FULL 50 STATES)\n")
cat("================================================================================\n")

c3a_conf_dvs <- c("climate_irt", "Pol_MandateCount", "RPS_binding")

run_c3a_conf <- function(dat, sample_lbl) {
  map_dfr(c3a_conf_dvs, function(y) {
    specs <- list(
      list(nm = "S0_Base_TWFE",            fml = paste0(y, " ~ z_econ + z_cult | State + Year")),
      list(nm = "S1_BaseCult_x_Yr",        fml = paste0(y, " ~ z_econ + z_cult + i(Year, z_Base_Cult) | State + Year")),
      list(nm = "S2_BaseAll_x_Yr",         fml = paste0(y, " ~ z_econ + z_cult + i(Year, z_Base_Cult) + i(Year, z_Base_Econ) + i(Year, z_Base_Polar) | State + Year")),
      list(nm = "S3_CensusRegion_x_Yr",    fml = paste0(y, " ~ z_econ + z_cult | State + CensusRegion^Year")),
      list(nm = "S4_BEARegion_x_Yr",       fml = paste0(y, " ~ z_econ + z_cult | State + BEARegion^Year")),
      list(nm = "S5_CensusDiv_x_Yr",       fml = paste0(y, " ~ z_econ + z_cult | State + CensusDivision^Year")),
      list(nm = "S6_StateLinTrend",        fml = paste0(y, " ~ z_econ + z_cult | State[Year_num] + Year")),
      list(nm = "S7_GenPol_TWFE",          fml = paste0(y, " ~ z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year")),
      list(nm = "S8_GenPol_BaseAll_x_Yr",  fml = paste0(y, " ~ z_econ + z_cult + z_pol_econ + z_pol_soc + i(Year, z_Base_Cult) + i(Year, z_Base_Econ) + i(Year, z_Base_Polar) | State + Year")),
      list(nm = "S9_GenPol_StateLinTrend", fml = paste0(y, " ~ z_econ + z_cult + z_pol_econ + z_pol_soc | State[Year_num] + Year")),
      list(nm = "S10_GenPol_CensusDiv",    fml = paste0(y, " ~ z_econ + z_cult + z_pol_econ + z_pol_soc | State + CensusDivision^Year")),
      list(nm = "S11_KitchenSink_Div_Base",fml = paste0(y, " ~ z_econ + z_cult + z_pol_econ + z_pol_soc + i(Year, z_Base_Cult) + i(Year, z_Base_Econ) + i(Year, z_Base_Polar) | State + CensusDivision^Year")),
      list(nm = "S12_Plus_C5_PolarMfg",    fml = paste0(y, " ~ z_econ + z_cult + z_polar + z_polar:z_Base_Mfg + i(Year, z_Base_Mfg) | State + Year"))
    )
    map_dfr(specs, function(sp) {
      m <- feols_clean(sp$fml, data = dat, vcov = ~State)
      extract_fe(m, list(sample = sample_lbl, dv = y, spec = sp$nm)) %>%
        filter(term %in% c("z_cult", "z_econ", "z_pol_econ", "z_pol_soc", "z_polar:z_Base_Mfg"))
    })
  })
}

res_conf_c3a <- bind_rows(
  run_c3a_conf(splits$Discovery_40st_99_16, "Discovery_40st_99_16"),
  run_c3a_conf(splits$Full_50st_99_20,      "Full_50st_99_20")
)
write_csv(res_conf_c3a, file.path(out_dir, "kill_c3_04_confounding_c3a.csv"))

cat("--- C3a Confounding Battery: z_cult & z_econ on climate_irt & Pol_MandateCount ---\n")
res_conf_c3a %>%
  filter(dv %in% c("climate_irt", "Pol_MandateCount"), term %in% c("z_cult", "z_econ")) %>%
  select(sample, dv, spec, term, est, se, pval) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

cat("\n================================================================================\n")
cat("PART 2B: KILLER CONFOUNDING BATTERY & C5 HORSE RACE FOR C3b (DISCOVERY vs FULL 50)\n")
cat("================================================================================\n")

c3b_conf_dvs <- c("z_clim", "z_mand", "z_rps")

run_c3b_conf <- function(dat, sample_lbl, is_full = FALSE) {
  dat2 <- dat %>%
    mutate(
      z_pb = if (is_full) z_polar_between_full else z_polar_between_disc,
      z_pw = if (is_full) z_polar_within_full  else z_polar_within_disc
    )
  map_dfr(c3b_conf_dvs, function(y) {
    specs <- list(
      list(nm = "P0_Base_M3",
           fml = paste0(y, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year")),
      list(nm = "P1_BaseCult_x_Yr",
           fml = paste0(y, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) + i(Year, z_Base_Cult) | State + Year")),
      list(nm = "P2_BasePolar_x_Yr",
           fml = paste0(y, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) + i(Year, z_Base_Polar) | State + Year")),
      list(nm = "P3_BaseAll_x_Yr",
           fml = paste0(y, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) + i(Year, z_Base_Cult) + i(Year, z_Base_Econ) + i(Year, z_Base_Polar) | State + Year")),
      list(nm = "P4_BaseCult_x_Polar",
           fml = paste0(y, " ~ (z_econ + z_cult) * z_polar + z_Base_Cult:z_polar + i(Year, z_econ) + i(Year, z_cult) + i(Year, z_Base_Cult) + i(Year, z_Base_Polar) | State + Year")),
      list(nm = "P5_CensusRegion_x_Yr",
           fml = paste0(y, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + CensusRegion^Year")),
      list(nm = "P6_BEARegion_x_Yr",
           fml = paste0(y, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + BEARegion^Year")),
      list(nm = "P7_CensusDiv_x_Yr",
           fml = paste0(y, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + CensusDivision^Year")),
      list(nm = "P8a_StateLinTrend_YrSlopes",
           fml = paste0(y, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State[Year_num] + Year")),
      list(nm = "P8b_StateLinTrend_LinSlope_H2M7",
           fml = paste0(y, " ~ (z_econ + z_cult) * z_polar + (z_econ + z_cult) * Year_c | State[Year_num] + Year")),
      list(nm = "P9a_HorseRace_C5_PolarMfg",
           fml = paste0(y, " ~ (z_econ + z_cult) * z_polar + z_polar:z_Base_Mfg + i(Year, z_econ) + i(Year, z_cult) | State + Year")),
      list(nm = "P9b_HorseRace_C5_PlusMfgYr",
           fml = paste0(y, " ~ (z_econ + z_cult) * z_polar + z_polar:z_Base_Mfg + i(Year, z_Base_Mfg) + i(Year, z_econ) + i(Year, z_cult) | State + Year")),
      list(nm = "P10_HorseRace_C5_PlusBaseAll",
           fml = paste0(y, " ~ (z_econ + z_cult) * z_polar + z_polar:z_Base_Mfg + i(Year, z_Base_Mfg) + i(Year, z_Base_Cult) + i(Year, z_Base_Econ) + i(Year, z_Base_Polar) + i(Year, z_econ) + i(Year, z_cult) | State + Year")),
      list(nm = "P11a_BetweenVsWithinPolar",
           fml = paste0(y, " ~ (z_econ + z_cult) * (z_pb + z_pw) + i(Year, z_econ) + i(Year, z_cult) | State + Year")),
      list(nm = "P11b_BetweenVsWithin_PlusBaseAll",
           fml = paste0(y, " ~ (z_econ + z_cult) * (z_pb + z_pw) + i(Year, z_econ) + i(Year, z_cult) + i(Year, z_Base_Cult) + i(Year, z_Base_Econ) + i(Year, z_Base_Polar) | State + Year")),
      list(nm = "P12_Quadratic_Check",
           fml = paste0(y, " ~ (z_econ + z_cult) * z_polar + I(z_cult^2) + I(z_polar^2) + I(z_econ^2) + i(Year, z_econ) + i(Year, z_cult) | State + Year")),
      list(nm = "P13_BaseAll_Plus_CensusDiv",
           fml = paste0(y, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) + i(Year, z_Base_Cult) + i(Year, z_Base_Econ) + i(Year, z_Base_Polar) | State + CensusDivision^Year"))
    )
    map_dfr(specs, function(sp) {
      m <- tryCatch(feols_clean(sp$fml, data = dat2, vcov = ~State), error = function(e) NULL)
      if (is.null(m)) return(NULL)
      extract_fe(m, list(sample = sample_lbl, dv = y, spec = sp$nm)) %>%
        filter(!grepl("^Year::", term))
    })
  })
}

res_conf_c3b <- bind_rows(
  run_c3b_conf(splits$Discovery_40st_99_16, "Discovery_40st_99_16", is_full = FALSE),
  run_c3b_conf(splits$Full_50st_99_20,      "Full_50st_99_20",      is_full = TRUE)
)
write_csv(res_conf_c3b, file.path(out_dir, "kill_c3_05_confounding_c3b.csv"))

cat("--- C3b Confounding Battery & Horse Race: z_cult:z_polar, z_polar:z_Base_Mfg, z_cult:z_pb, z_cult:z_pw ---\n")
res_conf_c3b %>%
  filter(term %in% c("z_cult:z_polar", "z_polar:z_Base_Mfg", "z_cult:z_pb", "z_cult:z_pw", "z_polar:z_Base_Cult")) %>%
  select(sample, dv, spec, term, est, se, pval) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

# ==============================================================================
# PART 3: ERRORS-IN-VARIABLES / IRT MEASUREMENT ERROR PROPAGATION (B = 200) & IV/ROLLING
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 3A: MONTE CARLO MEASUREMENT ERROR PROPAGATION (B = 200 DRAWS, RUBIN RULES)\n")
cat("================================================================================\n")

# Prepare posterior matrix joined to panel (Full 50 states 1999-2019 & Discovery 40 states 1999-2016)
post_wide <- post_raw %>%
  filter(abb %in% unique(df$State), year >= 1999, year <= 2020) %>%
  select(State = abb, Year = year, .draw, value) %>%
  pivot_wider(names_from = .draw, values_from = value, names_prefix = "draw_")

# Function to generate AR(1) correlated Gaussian noise per state with exact marginal SD = se_vec
gen_ar1_noise <- function(state_vec, se_vec, rho) {
  n <- length(state_vec)
  u <- numeric(n)
  sts <- unique(state_vec)
  for (st in sts) {
    idx <- which(state_vec == st)
    k <- length(idx)
    z <- numeric(k)
    z[1] <- rnorm(1)
    if (k > 1) {
      sd_innov <- sqrt(max(0, 1 - rho^2))
      for (t in 2:k) z[t] <- rho * z[t - 1] + sd_innov * rnorm(1)
    }
    u[idx] <- z * se_vec[idx]
  }
  u
}

# Rubin's Rules aggregator over B draws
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

set.seed(20260401)
draw_cols <- setdiff(names(post_wide), c("State", "Year"))
B_mc <- min(200L, length(draw_cols))
draw_cols <- draw_cols[seq_len(B_mc)]
sd_cult_ref <- sd(d_disc_ref$mass_cult_con_est, na.rm = TRUE)
m_cult_ref  <- mean(d_disc_ref$mass_cult_con_est, na.rm = TRUE)
sd_econ_ref <- sd(d_disc_ref$mass_econ_con_est, na.rm = TRUE)
m_econ_ref  <- mean(d_disc_ref$mass_econ_con_est, na.rm = TRUE)
sd_clim_ref <- sd(d_disc_ref$climate_irt, na.rm = TRUE)
m_clim_ref  <- mean(d_disc_ref$climate_irt, na.rm = TRUE)

run_me_mc <- function(dat_in, sample_lbl) {
  dat <- dat_in %>%
    filter(!is.na(mass_cult_con_est), !is.na(climate_irt), !is.na(Polarization)) %>%
    arrange(State, Year) %>%
    left_join(post_wide, by = c("State", "Year"))

  # Baseline point estimates
  b_c3a   <- feols(climate_irt ~ z_econ + z_cult | State + Year, data = dat, vcov = ~State)
  b_c3a_e <- feols(climate_irt ~ z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year, data = dat, vcov = ~State)
  b_c3b   <- feols(z_clim ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year, data = dat, vcov = ~State)

  # Modes:
  # 1) Y_posterior_only (exact B&W 200 draws)
  # 2) X_IID (rho=0) + Y_posterior
  # 3) X_AR1_rho05 (rho=0.5) + Y_posterior
  # 4) X_AR1_rho085 (rho=0.85) + Y_posterior
  # 5) X_AR1_rho095 (rho=0.95) + Y_posterior
  modes <- list(
    list(nm = "1_Y_Posterior_Only",    use_x = FALSE, rho = NA_real_),
    list(nm = "2_Joint_XY_IID_rho0",   use_x = TRUE,  rho = 0.00),
    list(nm = "3_Joint_XY_AR1_rho050", use_x = TRUE,  rho = 0.50),
    list(nm = "4_Joint_XY_AR1_rho085", use_x = TRUE,  rho = 0.85),
    list(nm = "5_Joint_XY_AR1_rho095", use_x = TRUE,  rho = 0.95)
  )

  map_dfr(modes, function(md) {
    est_a  <- se_a  <- numeric(B_mc)
    est_ae <- se_ae <- numeric(B_mc)
    est_b  <- se_b  <- numeric(B_mc)

    for (b in seq_len(B_mc)) {
      y_b <- dat[[draw_cols[b]]]
      zy_b <- (y_b - m_clim_ref) / sd_clim_ref
      if (md$use_x) {
        c_b <- dat$mass_cult_con_est + gen_ar1_noise(dat$State, dat$mass_cult_con_se, md$rho)
        e_b <- dat$mass_econ_con_est + gen_ar1_noise(dat$State, dat$mass_econ_con_se, md$rho)
        zc_b <- (c_b - m_cult_ref) / sd_cult_ref
        ze_b <- (e_b - m_econ_ref) / sd_econ_ref
      } else {
        zc_b <- dat$z_cult
        ze_b <- dat$z_econ
      }
      tmp <- dat
      tmp$y_b <- y_b; tmp$zy_b <- zy_b; tmp$zc_b <- zc_b; tmp$ze_b <- ze_b

      ma  <- feols(y_b ~ ze_b + zc_b | State + Year, data = tmp, vcov = ~State)
      mae <- feols(y_b ~ ze_b + zc_b + z_pol_econ + z_pol_soc | State + Year, data = tmp, vcov = ~State)
      mb  <- feols(zy_b ~ (ze_b + zc_b) * z_polar + i(Year, ze_b) + i(Year, zc_b) | State + Year, data = tmp, vcov = ~State)

      est_a[b]  <- coef(ma)["zc_b"];          se_a[b]  <- se(ma)["zc_b"]
      est_ae[b] <- coef(mae)["zc_b"];         se_ae[b] <- se(mae)["zc_b"]
      est_b[b]  <- coef(mb)["zc_b:z_polar"];  se_b[b]  <- se(mb)["zc_b:z_polar"]
    }

    bind_rows(
      rubin_agg(est_a,  se_a,  coef(b_c3a)["z_cult"],   se(b_c3a)["z_cult"],   pvalue(b_c3a)["z_cult"]) %>%
        mutate(sample = sample_lbl, mode = md$nm, model = "C3a_Clim_z_cult"),
      rubin_agg(est_ae, se_ae, coef(b_c3a_e)["z_cult"], se(b_c3a_e)["z_cult"], pvalue(b_c3a_e)["z_cult"]) %>%
        mutate(sample = sample_lbl, mode = md$nm, model = "C3a_ClimExcess_z_cult"),
      rubin_agg(est_b,  se_b,  coef(b_c3b)["z_cult:z_polar"], se(b_c3b)["z_cult:z_polar"], pvalue(b_c3b)["z_cult:z_polar"]) %>%
        mutate(sample = sample_lbl, mode = md$nm, model = "C3b_z_clim_cult_x_polar")
    )
  })
}

res_mc <- bind_rows(
  run_me_mc(splits$Discovery_40st_99_16, "Discovery_40st_99_16"),
  run_me_mc(splits$Full_50st_99_20,      "Full_50st_99_20")
)
write_csv(res_mc, file.path(out_dir, "kill_c3_06_measurement_error_mc.csv"))

cat("--- Measurement Error Propagation Summary (B = 200, Rubin's Rules) ---\n")
res_mc %>%
  select(sample, model, mode, point_est, mc_mean_est, attenuation_ratio, point_se, rubin_se, rubin_p, pct_draws_p05) %>%
  mutate(across(where(is.numeric), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

# PART 3B: IV (Lagged Opinion Instruments) & Rolling Averages / 3-Year Collapsed Panel
cat("\n================================================================================\n")
cat("PART 3B: IV (t-2 / t-3 INSTRUMENTING t-1) & ROLLING / 3-YEAR COLLAPSED PANEL\n")
cat("================================================================================\n")

run_iv_roll <- function(dat, sample_lbl) {
  # 1. IV: z_cult_l2 + z_econ_l2 instrumenting z_cult_l1 + z_econ_l1
  iv_c2 <- feols(climate_irt ~ 1 | State + Year | z_econ_l1 + z_cult_l1 ~ z_econ_l2 + z_cult_l2, data = dat, vcov = ~State)
  iv_m2 <- feols(Pol_MandateCount ~ 1 | State + Year | z_econ_l1 + z_cult_l1 ~ z_econ_l2 + z_cult_l2, data = dat, vcov = ~State)
  iv_c3 <- feols(climate_irt ~ 1 | State + Year | z_econ_l1 + z_cult_l1 ~ z_econ_l3 + z_cult_l3, data = dat, vcov = ~State)
  iv_ce <- feols(climate_irt ~ z_pol_econ + z_pol_soc | State + Year | z_econ_l1 + z_cult_l1 ~ z_econ_l2 + z_cult_l2, data = dat, vcov = ~State)
  # IV for C3b: instrument z_cult_l1 & z_cult_l1:z_polar_l1 with z_cult_l2 & z_cult_l2:z_polar_l1
  dat_ivb <- dat %>% mutate(
    cp_l1 = z_cult_l1 * z_polar_l1, ep_l1 = z_econ_l1 * z_polar_l1,
    cp_l2 = z_cult_l2 * z_polar_l1, ep_l2 = z_econ_l2 * z_polar_l1
  )
  iv_b2 <- feols_clean("z_clim ~ z_polar_l1 + i(Year, z_econ_l2) + i(Year, z_cult_l2) | State + Year | z_econ_l1 + z_cult_l1 + ep_l1 + cp_l1 ~ z_econ_l2 + z_cult_l2 + ep_l2 + cp_l2",
                       data = dat_ivb, vcov = ~State)

  # 2. 3-year rolling averages
  r_c_tr <- feols_clean("climate_irt ~ z_roll3_econ_trail + z_roll3_cult_trail | State + Year", data = dat, vcov = ~State)
  r_c_ct <- feols_clean("climate_irt ~ z_roll3_econ_cent  + z_roll3_cult_cent  | State + Year", data = dat, vcov = ~State)
  r_m_tr <- feols_clean("Pol_MandateCount ~ z_roll3_econ_trail + z_roll3_cult_trail | State + Year", data = dat, vcov = ~State)
  r_b_tr <- feols_clean("z_clim ~ (z_roll3_econ_trail + z_roll3_cult_trail) * z_polar + i(Year, z_roll3_econ_trail) + i(Year, z_roll3_cult_trail) | State + Year",
                        data = dat, vcov = ~State)
  r_b_ct <- feols_clean("z_clim ~ (z_roll3_econ_cent + z_roll3_cult_cent) * z_polar + i(Year, z_roll3_econ_cent) + i(Year, z_roll3_cult_cent) | State + Year",
                        data = dat, vcov = ~State)

  # 3. Non-overlapping 3-year period panel (1999-2001, 2002-2004, ..., 2017-2019)
  dat_3yr <- dat %>%
    filter(Year >= 1999, Year <= 2019) %>%
    mutate(Period3 = floor((Year - 1999) / 3)) %>%
    group_by(State, Period3) %>%
    summarise(
      climate_irt = mean(climate_irt, na.rm = TRUE),
      Pol_MandateCount = mean(Pol_MandateCount, na.rm = TRUE),
      z_clim = mean(z_clim, na.rm = TRUE),
      z_mand = mean(z_mand, na.rm = TRUE),
      z_rps  = mean(z_rps,  na.rm = TRUE),
      z_cult = mean(z_cult, na.rm = TRUE),
      z_econ = mean(z_econ, na.rm = TRUE),
      z_polar = mean(z_polar, na.rm = TRUE),
      z_pol_econ = mean(z_pol_econ, na.rm = TRUE),
      z_pol_soc  = mean(z_pol_soc,  na.rm = TRUE),
      .groups = "drop"
    )
  p3_c  <- feols(climate_irt ~ z_econ + z_cult | State + Period3, data = dat_3yr, vcov = ~State)
  p3_ce <- feols(climate_irt ~ z_econ + z_cult + z_pol_econ + z_pol_soc | State + Period3, data = dat_3yr, vcov = ~State)
  p3_b  <- feols(z_clim ~ (z_econ + z_cult) * z_polar + i(Period3, z_econ) + i(Period3, z_cult) | State + Period3, data = dat_3yr, vcov = ~State)
  p3_bm <- feols(z_mand ~ (z_econ + z_cult) * z_polar + i(Period3, z_econ) + i(Period3, z_cult) | State + Period3, data = dat_3yr, vcov = ~State)
  p3_br <- feols(z_rps  ~ (z_econ + z_cult) * z_polar + i(Period3, z_econ) + i(Period3, z_cult) | State + Period3, data = dat_3yr, vcov = ~State)

  # Extract first-stage F for IV
  fs_c2 <- tryCatch(as.numeric(fitstat(iv_c2, "ivf")[[1]]$stat), error = function(e) NA_real_)
  fs_c3 <- tryCatch(as.numeric(fitstat(iv_c3, "ivf")[[1]]$stat), error = function(e) NA_real_)
  fs_b2 <- tryCatch(as.numeric(fitstat(iv_b2, "ivf")[[1]]$stat), error = function(e) NA_real_)

  bind_rows(
    extract_fe(iv_c2, list(sample = sample_lbl, spec = "IV_t2_on_t1_Clim",    fs_F = fs_c2)),
    extract_fe(iv_m2, list(sample = sample_lbl, spec = "IV_t2_on_t1_Mand",    fs_F = fs_c2)),
    extract_fe(iv_c3, list(sample = sample_lbl, spec = "IV_t3_on_t1_Clim",    fs_F = fs_c3)),
    extract_fe(iv_ce, list(sample = sample_lbl, spec = "IV_t2_on_t1_ClimExc", fs_F = fs_c2)),
    extract_fe(iv_b2, list(sample = sample_lbl, spec = "IV_t2_on_t1_C3b",     fs_F = fs_b2)),
    extract_fe(r_c_tr, list(sample = sample_lbl, spec = "Roll3_Trail_Clim",   fs_F = NA_real_)),
    extract_fe(r_c_ct, list(sample = sample_lbl, spec = "Roll3_Cent_Clim",    fs_F = NA_real_)),
    extract_fe(r_m_tr, list(sample = sample_lbl, spec = "Roll3_Trail_Mand",   fs_F = NA_real_)),
    extract_fe(r_b_tr, list(sample = sample_lbl, spec = "Roll3_Trail_C3b",    fs_F = NA_real_)),
    extract_fe(r_b_ct, list(sample = sample_lbl, spec = "Roll3_Cent_C3b",     fs_F = NA_real_)),
    extract_fe(p3_c,  list(sample = sample_lbl, spec = "Period3yr_Clim",      fs_F = NA_real_)),
    extract_fe(p3_ce, list(sample = sample_lbl, spec = "Period3yr_ClimExc",   fs_F = NA_real_)),
    extract_fe(p3_b,  list(sample = sample_lbl, spec = "Period3yr_C3b_Clim",  fs_F = NA_real_)),
    extract_fe(p3_bm, list(sample = sample_lbl, spec = "Period3yr_C3b_Mand",  fs_F = NA_real_)),
    extract_fe(p3_br, list(sample = sample_lbl, spec = "Period3yr_C3b_RPS",   fs_F = NA_real_))
  ) %>% filter(!grepl("^Year::|^Period3::", term))
}

res_iv_roll <- bind_rows(
  run_iv_roll(splits$Discovery_40st_99_16, "Discovery_40st_99_16"),
  run_iv_roll(splits$Full_50st_99_20,      "Full_50st_99_20")
)
write_csv(res_iv_roll, file.path(out_dir, "kill_c3_07_iv_rolling.csv"))

cat("--- IV & 3-Year Rolling / Collapsed Panel Results ---\n")
res_iv_roll %>%
  filter(grepl("cult|cp_l1", term)) %>%
  select(sample, spec, term, est, se, pval, fs_F, nobs) %>%
  mutate(across(c(est, se, pval, fs_F), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

# ==============================================================================
# PART 4A: PRE-TRENDS / LEAD PLACEBOS, GRANGER REVERSE CAUSALITY, & PLACEBO OUTCOMES
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 4A: LEAD PLACEBOS, REVERSE CAUSALITY, & PLACEBO OUTCOMES\n")
cat("================================================================================\n")

run_leads_placebos <- function(dat, sample_lbl) {
  # 1. C3a Lead Placebos (climate_irt & Pol_MandateCount)
  l1_c  <- feols(climate_irt ~ z_econ + z_cult + z_cult_lead1 | State + Year, data = dat, vcov = ~State)
  l2_c  <- feols(climate_irt ~ z_econ + z_cult + z_cult_lead2 | State + Year, data = dat, vcov = ~State)
  l12_c <- feols(climate_irt ~ z_econ + z_cult + z_cult_lead1 + z_cult_lead2 | State + Year, data = dat, vcov = ~State)
  l_only <- feols(climate_irt ~ z_econ_lead1 + z_cult_lead1 | State + Year, data = dat, vcov = ~State)
  l_lag_lead <- feols(climate_irt ~ z_cult_l1 + z_cult + z_cult_lead1 + z_econ_l1 + z_econ + z_econ_lead1 | State + Year, data = dat, vcov = ~State)
  l1_m  <- feols(Pol_MandateCount ~ z_econ + z_cult + z_cult_lead1 | State + Year, data = dat, vcov = ~State)
  l2_m  <- feols(Pol_MandateCount ~ z_econ + z_cult + z_cult_lead2 | State + Year, data = dat, vcov = ~State)

  # 2. C3b Lead Placebos (z_cult_lead1 * z_polar, z_cult_lead2 * z_polar)
  lb1_c <- feols_clean("z_clim ~ (z_econ + z_cult) * z_polar + z_cult_lead1 * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", data = dat, vcov = ~State)
  lb2_c <- feols_clean("z_clim ~ (z_econ + z_cult) * z_polar + z_cult_lead2 * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", data = dat, vcov = ~State)
  lb_only <- feols_clean("z_clim ~ (z_econ_lead1 + z_cult_lead1) * z_polar + i(Year, z_econ_lead1) + i(Year, z_cult_lead1) | State + Year", data = dat, vcov = ~State)
  lb1_r <- feols_clean("z_rps ~ (z_econ + z_cult) * z_polar + z_cult_lead1 * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", data = dat, vcov = ~State)

  # 3. Granger reverse causality: does climate_irt_l1 predict z_cult conditional on z_cult_l1?
  rev_1 <- feols_clean("z_cult ~ z_cult_l1 + climate_irt_l1 | State + Year", data = dat, vcov = ~State)
  rev_2 <- feols_clean("d_cult ~ climate_irt_l1 + z_cult_l1 | State + Year", data = dat, vcov = ~State)
  rev_3 <- feols_clean("z_cult ~ z_cult_l1 + climate_irt_l1 * z_polar_l1 | State + Year", data = dat, vcov = ~State)

  # 4. Placebo Outcomes (policy_updated_economic, policy_updated_social, GasTax) for C3a & C3b
  pl_dvs <- c("z_pol_econ", "z_pol_soc", "z_gastax")
  pl_res <- map_dfr(pl_dvs, function(py) {
    pa <- feols_clean(paste0(py, " ~ z_econ + z_cult | State + Year"), data = dat, vcov = ~State)
    pb <- feols_clean(paste0(py, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year"), data = dat, vcov = ~State)
    bind_rows(
      extract_fe(pa, list(sample = sample_lbl, spec = paste0("Placebo_C3a_", py))),
      extract_fe(pb, list(sample = sample_lbl, spec = paste0("Placebo_C3b_", py)))
    ) %>% filter(!grepl("^Year::", term))
  })

  bind_rows(
    extract_fe(l1_c,  list(sample = sample_lbl, spec = "Lead1_C3a_Clim")),
    extract_fe(l2_c,  list(sample = sample_lbl, spec = "Lead2_C3a_Clim")),
    extract_fe(l12_c, list(sample = sample_lbl, spec = "Lead12_C3a_Clim")),
    extract_fe(l_only, list(sample = sample_lbl, spec = "Lead1Only_C3a_Clim")),
    extract_fe(l_lag_lead, list(sample = sample_lbl, spec = "Lag_Contemp_Lead_C3a_Clim")),
    extract_fe(l1_m,  list(sample = sample_lbl, spec = "Lead1_C3a_Mand")),
    extract_fe(l2_m,  list(sample = sample_lbl, spec = "Lead2_C3a_Mand")),
    extract_fe(lb1_c, list(sample = sample_lbl, spec = "Lead1_C3b_Clim")),
    extract_fe(lb2_c, list(sample = sample_lbl, spec = "Lead2_C3b_Clim")),
    extract_fe(lb_only, list(sample = sample_lbl, spec = "Lead1Only_C3b_Clim")),
    extract_fe(lb1_r, list(sample = sample_lbl, spec = "Lead1_C3b_RPS")),
    extract_fe(rev_1, list(sample = sample_lbl, spec = "GrangerRev_z_cult_on_ClimL1")),
    extract_fe(rev_2, list(sample = sample_lbl, spec = "GrangerRev_d_cult_on_ClimL1")),
    extract_fe(rev_3, list(sample = sample_lbl, spec = "GrangerRev_z_cult_on_ClimL1xPolar")),
    pl_res
  ) %>% filter(!grepl("^Year::", term))
}

res_leads_pl <- bind_rows(
  run_leads_placebos(splits$Discovery_40st_99_16, "Discovery_40st_99_16"),
  run_leads_placebos(splits$Full_50st_99_20,      "Full_50st_99_20")
)
write_csv(res_leads_pl, file.path(out_dir, "kill_c3_08_leads_placebos.csv"))

cat("--- Lead Placebos, Reverse Causality, & Placebo Outcomes (Full 50 States) ---\n")
res_leads_pl %>%
  filter(sample == "Full_50st_99_20",
         grepl("z_cult|climate_irt_l1|z_econ", term)) %>%
  select(spec, term, est, se, pval, nobs) %>%
  mutate(across(c(est, se, pval), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

# ==============================================================================
# PART 4B: 50-STATE LOSO JACKKNIFE & DROP TOP-5 CLIMATE LEADERS (CA, CO, MA, NY, VT)
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 4B: 50-STATE LOSO JACKKNIFE & DROP-5 CLIMATE LEADERS (CA, CO, MA, NY, VT)\n")
cat("================================================================================\n")

dat_full <- splits$Full_50st_99_20
sts_50 <- sort(unique(dat_full$State))

loso_specs <- list(
  list(nm = "C3a_Clim",      fml = "climate_irt ~ z_econ + z_cult | State + Year", term = "z_cult"),
  list(nm = "C3a_Mand",      fml = "Pol_MandateCount ~ z_econ + z_cult | State + Year", term = "z_cult"),
  list(nm = "C3a_ClimExc",   fml = "climate_irt ~ z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year", term = "z_cult"),
  list(nm = "C3b_z_clim",    fml = "z_clim ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", term = "z_cult:z_polar"),
  list(nm = "C3b_z_mand",    fml = "z_mand ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", term = "z_cult:z_polar"),
  list(nm = "C3b_z_rps",     fml = "z_rps  ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", term = "z_cult:z_polar")
)

loso_res <- map_dfr(loso_specs, function(sp) {
  m_all <- feols_clean(sp$fml, data = dat_full, vcov = ~State)
  m_no5 <- feols_clean(sp$fml, data = dat_full %>% filter(!State %in% c("CA", "CO", "MA", "NY", "VT")), vcov = ~State)
  m_noext <- feols_clean(sp$fml, data = dat_full %>% filter(!State %in% c("WY", "ND", "AK", "WV", "LA")), vcov = ~State)
  jk <- map_dfr(sts_50, function(st) {
    mj <- feols_clean(sp$fml, data = dat_full %>% filter(State != st), vcov = ~State)
    tibble(dropped = st, est = coef(mj)[sp$term], pval = pvalue(mj)[sp$term])
  })
  tibble(
    spec = sp$nm, term = sp$term,
    full_est = coef(m_all)[sp$term], full_se = se(m_all)[sp$term], full_p = pvalue(m_all)[sp$term],
    loso_min_est = min(jk$est), loso_max_est = max(jk$est),
    loso_worst_state = jk$dropped[which.max(jk$pval)],
    loso_max_p = max(jk$pval),
    loso_n_p05 = sum(jk$pval < 0.05),
    loso_n_total = nrow(jk),
    drop5_leaders_est = coef(m_no5)[sp$term], drop5_leaders_se = se(m_no5)[sp$term], drop5_leaders_p = pvalue(m_no5)[sp$term],
    drop5_extract_est = coef(m_noext)[sp$term], drop5_extract_se = se(m_noext)[sp$term], drop5_extract_p = pvalue(m_noext)[sp$term]
  )
})
write_csv(loso_res, file.path(out_dir, "kill_c3_09_loso_drop5.csv"))
print(loso_res %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# ==============================================================================
# PART 4C: STATE-LEVEL CLUSTER PERMUTATION TEST (B = 500) ON FULL 50 STATES
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 4C: STATE-LEVEL BLOCK PERMUTATION TEST (B = 500) ON FULL 50 STATES\n")
cat("================================================================================\n")

set.seed(20260402)
B_perm <- 500L
dat_p <- dat_full %>% filter(!is.na(z_cult), !is.na(z_econ), !is.na(climate_irt), !is.na(z_polar)) %>% arrange(State, Year)
st_list <- sort(unique(dat_p$State))
cat(sprintf("Permutation panel: N=%d rows, %d states, years %d-%d\n",
            nrow(dat_p), length(st_list), min(dat_p$Year), max(dat_p$Year)))

# Observed estimates & t-stats
obs_a_cl <- feols_clean("climate_irt ~ z_econ + z_cult | State + Year", data = dat_p, vcov = ~State)
obs_a_mn <- feols_clean("Pol_MandateCount ~ z_econ + z_cult | State + Year", data = dat_p, vcov = ~State)
obs_a_ex <- feols_clean("climate_irt ~ z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year", data = dat_p, vcov = ~State)
obs_b_cl <- feols_clean("z_clim ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", data = dat_p, vcov = ~State)
obs_b_mn <- feols_clean("z_mand ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", data = dat_p, vcov = ~State)
obs_b_rp <- feols_clean("z_rps  ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", data = dat_p, vcov = ~State)

# Pre-build complete (State x Year) lookup matrices for fast exact year-aligned block permutation
yrs_p <- sort(unique(dat_p$Year))
st_idx <- match(dat_p$State, st_list)
yr_idx <- match(dat_p$Year, yrs_p)
mat_cult <- mat_econ <- mat_polar <- matrix(NA_real_, nrow = length(st_list), ncol = length(yrs_p))
for (i in seq_len(nrow(dat_p))) {
  mat_cult[st_idx[i], yr_idx[i]]  <- dat_p$z_cult[i]
  mat_econ[st_idx[i], yr_idx[i]]  <- dat_p$z_econ[i]
  mat_polar[st_idx[i], yr_idx[i]] <- dat_p$z_polar[i]
}

perm_mat_est <- matrix(NA_real_, nrow = B_perm, ncol = 6)
perm_mat_t   <- matrix(NA_real_, nrow = B_perm, ncol = 6)
colnames(perm_mat_est) <- colnames(perm_mat_t) <- c(
  "C3a_Clim", "C3a_Mand", "C3a_ClimExc",
  "C3b_Clim_PermPol", "C3b_Mand_PermPol", "C3b_RPS_PermPol"
)

perm_b_op_est <- matrix(NA_real_, nrow = B_perm, ncol = 3)
perm_b_op_t   <- matrix(NA_real_, nrow = B_perm, ncol = 3)
colnames(perm_b_op_est) <- colnames(perm_b_op_t) <- c("C3b_Clim_PermOp", "C3b_Mand_PermOp", "C3b_RPS_PermOp")

n_st <- length(st_list)
for (b in seq_len(B_perm)) {
  # 1. Permute (z_cult, z_econ) state trajectories across states (year-aligned!)
  p_ord <- sample.int(n_st)
  tmp_op <- dat_p
  tmp_op$z_cult <- mat_cult[cbind(p_ord[st_idx], yr_idx)]
  tmp_op$z_econ <- mat_econ[cbind(p_ord[st_idx], yr_idx)]

  m1 <- feols_clean("climate_irt ~ z_econ + z_cult | State + Year", data = tmp_op, vcov = ~State)
  m2 <- feols_clean("Pol_MandateCount ~ z_econ + z_cult | State + Year", data = tmp_op, vcov = ~State)
  m3 <- feols_clean("climate_irt ~ z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year", data = tmp_op, vcov = ~State)

  perm_mat_est[b, 1] <- coef(m1)["z_cult"]; perm_mat_t[b, 1] <- tstat(m1)["z_cult"]
  perm_mat_est[b, 2] <- coef(m2)["z_cult"]; perm_mat_t[b, 2] <- tstat(m2)["z_cult"]
  perm_mat_est[b, 3] <- coef(m3)["z_cult"]; perm_mat_t[b, 3] <- tstat(m3)["z_cult"]

  mb_op1 <- feols_clean("z_clim ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", data = tmp_op, vcov = ~State)
  mb_op2 <- feols_clean("z_mand ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", data = tmp_op, vcov = ~State)
  mb_op3 <- feols_clean("z_rps  ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", data = tmp_op, vcov = ~State)
  perm_b_op_est[b, 1] <- coef(mb_op1)["z_cult:z_polar"]; perm_b_op_t[b, 1] <- tstat(mb_op1)["z_cult:z_polar"]
  perm_b_op_est[b, 2] <- coef(mb_op2)["z_cult:z_polar"]; perm_b_op_t[b, 2] <- tstat(mb_op2)["z_cult:z_polar"]
  perm_b_op_est[b, 3] <- coef(mb_op3)["z_cult:z_polar"]; perm_b_op_t[b, 3] <- tstat(mb_op3)["z_cult:z_polar"]

  # 2. Permute z_polar state trajectories across states (year-aligned!)
  p_ord2 <- sample.int(n_st)
  tmp_pol <- dat_p
  tmp_pol$z_polar <- mat_polar[cbind(p_ord2[st_idx], yr_idx)]

  m4 <- feols_clean("z_clim ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", data = tmp_pol, vcov = ~State)
  m5 <- feols_clean("z_mand ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", data = tmp_pol, vcov = ~State)
  m6 <- feols_clean("z_rps  ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", data = tmp_pol, vcov = ~State)

  perm_mat_est[b, 4] <- coef(m4)["z_cult:z_polar"]; perm_mat_t[b, 4] <- tstat(m4)["z_cult:z_polar"]
  perm_mat_est[b, 5] <- coef(m5)["z_cult:z_polar"]; perm_mat_t[b, 5] <- tstat(m5)["z_cult:z_polar"]
  perm_mat_est[b, 6] <- coef(m6)["z_cult:z_polar"]; perm_mat_t[b, 6] <- tstat(m6)["z_cult:z_polar"]
}

obs_est_vec <- c(coef(obs_a_cl)["z_cult"], coef(obs_a_mn)["z_cult"], coef(obs_a_ex)["z_cult"],
                 coef(obs_b_cl)["z_cult:z_polar"], coef(obs_b_mn)["z_cult:z_polar"], coef(obs_b_rp)["z_cult:z_polar"])
obs_t_vec   <- c(tstat(obs_a_cl)["z_cult"], tstat(obs_a_mn)["z_cult"], tstat(obs_a_ex)["z_cult"],
                 tstat(obs_b_cl)["z_cult:z_polar"], tstat(obs_b_mn)["z_cult:z_polar"], tstat(obs_b_rp)["z_cult:z_polar"])
obs_p_vec   <- c(pvalue(obs_a_cl)["z_cult"], pvalue(obs_a_mn)["z_cult"], pvalue(obs_a_ex)["z_cult"],
                 pvalue(obs_b_cl)["z_cult:z_polar"], pvalue(obs_b_mn)["z_cult:z_polar"], pvalue(obs_b_rp)["z_cult:z_polar"])

ri_res1 <- tibble(
  test = colnames(perm_mat_est),
  obs_est = obs_est_vec, obs_t = obs_t_vec, analytic_p = obs_p_vec,
  ri_p_coef = sapply(1:6, function(j) (1 + sum(abs(perm_mat_est[, j]) >= abs(obs_est_vec[j]))) / (B_perm + 1)),
  ri_p_tstat = sapply(1:6, function(j) (1 + sum(abs(perm_mat_t[, j]) >= abs(obs_t_vec[j]))) / (B_perm + 1)),
  perm_sd_coef = apply(perm_mat_est, 2, sd)
)

ri_res2 <- tibble(
  test = colnames(perm_b_op_est),
  obs_est = obs_est_vec[4:6], obs_t = obs_t_vec[4:6], analytic_p = obs_p_vec[4:6],
  ri_p_coef = sapply(1:3, function(j) (1 + sum(abs(perm_b_op_est[, j]) >= abs(obs_est_vec[3 + j]))) / (B_perm + 1)),
  ri_p_tstat = sapply(1:3, function(j) (1 + sum(abs(perm_b_op_t[, j]) >= abs(obs_t_vec[3 + j]))) / (B_perm + 1)),
  perm_sd_coef = apply(perm_b_op_est, 2, sd)
)

ri_all <- bind_rows(ri_res1, ri_res2)
write_csv(ri_all, file.path(out_dir, "kill_c3_10_permutation_ri.csv"))
print(ri_all %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# ==============================================================================
# PART 4D: SENSEMAKR SENSITIVITY ANALYSIS (RV_q, RV_qa) WITH CLUSTER-CORRECTED SEs
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 4D: SENSEMAKR UNOBSERVED CONFOUNDING SENSITIVITY (RV_q, RV_qa)\n")
cat("================================================================================\n")

# Note: sensemakr takes lm() or exact (estimate, se, dof). Passing State-clustered t-stat / SE and
# state-cluster dof (G - 1) to sensemakr::ovb_stats is EXACT for clustered panel models!
# We also compute partial_r2 using clustered t^2 / (t^2 + dof) and compare with lm-FWL benchmark!
run_sensemakr_suite <- function(dat, sample_lbl) {
  n_states <- length(unique(dat$State))
  dof_cl <- n_states - 1L

  models_sm <- list(
    list(nm = "C3a_Clim",    fml = "climate_irt ~ z_econ + z_cult | State + Year", term = "z_cult"),
    list(nm = "C3a_Mand",    fml = "Pol_MandateCount ~ z_econ + z_cult | State + Year", term = "z_cult"),
    list(nm = "C3a_ClimExc", fml = "climate_irt ~ z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year", term = "z_cult"),
    list(nm = "C3b_z_clim",  fml = "z_clim ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", term = "z_cult:z_polar"),
    list(nm = "C3b_z_mand",  fml = "z_mand ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", term = "z_cult:z_polar"),
    list(nm = "C3b_z_rps",   fml = "z_rps  ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", term = "z_cult:z_polar")
  )

  map_dfr(models_sm, function(ms) {
    m <- feols_clean(ms$fml, data = dat, vcov = ~State)
    est <- as.numeric(coef(m)[ms$term])
    s_e <- as.numeric(se(m)[ms$term])
    t_v <- est / s_e
    p_v <- as.numeric(pvalue(m)[ms$term])
    # Exact sensemakr formulas with state-clustered t and G-1 dof
    # Note: alpha = 1 gives RV_q (point estimate to 0); alpha = 0.05 gives RV_qa (significance to 0.05)
    pr2   <- partial_r2(t_statistic = t_v, dof = dof_cl)
    rv_q  <- robustness_value(t_statistic = t_v, dof = dof_cl, q = 1, alpha = 1)
    rv_qa <- robustness_value(t_statistic = t_v, dof = dof_cl, q = 1, alpha = 0.05)
    # Also compute with obs-level dof (N - K) just for comparison
    dof_obs <- degrees_freedom(m, "resid")
    rv_q_obs  <- robustness_value(t_statistic = t_v, dof = dof_obs, q = 1, alpha = 1)
    rv_qa_obs <- robustness_value(t_statistic = t_v, dof = dof_obs, q = 1, alpha = 0.05)

    tibble(
      sample = sample_lbl, spec = ms$nm, term = ms$term,
      est = est, se_cluster = s_e, t_cluster = t_v, p_cluster = p_v,
      dof_cluster = dof_cl,
      partial_r2_cl = as.numeric(pr2),
      RV_q_cl = as.numeric(rv_q),
      RV_qa_cl = as.numeric(rv_qa),
      RV_q_obsdof = as.numeric(rv_q_obs),
      RV_qa_obsdof = as.numeric(rv_qa_obs)
    )
  })
}

res_sm <- bind_rows(
  run_sensemakr_suite(splits$Discovery_40st_99_16, "Discovery_40st_99_16"),
  run_sensemakr_suite(splits$Full_50st_99_20,      "Full_50st_99_20")
)
write_csv(res_sm, file.path(out_dir, "kill_c3_11_sensemakr.csv"))
print(res_sm %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

cat("\n================================================================================\n")
cat("ALL KILL-TESTS COMPLETE! CSVs SAVED TO awh/outputs/kill_c3_*.csv\n")
cat("================================================================================\n")
