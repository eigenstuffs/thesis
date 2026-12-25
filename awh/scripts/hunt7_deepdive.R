#!/usr/bin/env Rscript
# Wave-2 Hunter 7: Pass-2 Deep-Dive & Torture-Test Verification
# STRICTLY DISCOVERY SAMPLE ONLY: in_discovery == TRUE (40 states, 1998-2016, N=760)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
})

options(scipen = 999, width = 160)
set.seed(20261225)

raw_panel <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds")
disc <- raw_panel %>% filter(in_discovery == TRUE)
rm(raw_panel)
gc(verbose = FALSE)

stopifnot(
  nrow(disc) == 760,
  n_distinct(disc$State) == 40,
  min(disc$Year) == 1998,
  max(disc$Year) == 2016,
  !any(disc$holdout_state == TRUE, na.rm = TRUE),
  !any(disc$Year >= 2017, na.rm = TRUE)
)

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/outputs"

base_1998 <- disc %>%
  filter(Year == 1998) %>%
  select(
    State,
    Base_Mfg_Share = GDP_Manufacturing_Share,
    Base_EmpMfg_Share = Emp_Manufacturing_Share,
    Base_CompMfg_Share = Comp_Manufacturing_Share,
    Base_CoalProd_pc = CoalProd_pc_MMBtu,
    Base_GasProd_pc = GasProd_pc_MMBtu
  )

disc <- disc %>%
  left_join(base_1998, by = "State") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    log_Price_Elec_Res = log(Price_Elec_Res),
    log_Price_Elec_Ind = log(Price_Elec_Ind),
    log_Gas_ResInd_Ratio_clean = ifelse(Price_Gas_Ind > 0 & Price_Gas_Res > 0,
                                        log(Price_Gas_Res) - log(Price_Gas_Ind), NA_real_),
    Gas_Coal_PriceRatio_clean = ifelse(!is.na(Price_Gas_Elec) & Price_Gas_Elec > 0 &
                                       !is.na(Price_Coal_Elec) & Price_Coal_Elec > 0,
                                       Price_Gas_Elec / Price_Coal_Elec, NA_real_),
    log_Gas_Coal_PriceRatio = log(Gas_Coal_PriceRatio_clean),
    log_Gas_Coal_PriceRatio_lag1 = lag(log_Gas_Coal_PriceRatio, 1),
    log_Price_MotorGas = log(Price_MotorGas),
    Price_MotorGas_gal_real = (Price_MotorGas / StateGDPDeflator) * 0.124,
    log_MotorGas_pc = log(MotorGas_pc_MMBtu),
    log_NonElec_CO2_pc = log(pmax(NonElec_CO2_pc, 0.1)),
    d_log_Price_MotorGas = log_Price_MotorGas - lag(log_Price_MotorGas, 1),
    d_Price_MotorGas_gal_real = Price_MotorGas_gal_real - lag(Price_MotorGas_gal_real, 1),
    d_log_MotorGas_pc = log_MotorGas_pc - lag(log_MotorGas_pc, 1),
    d_GasTax = GasTax - lag(GasTax, 1),
    d_GasTax_lag1 = lag(d_GasTax, 1),
    d_GasTax_lag2 = lag(d_GasTax, 2),
    d_GasTax_lead1 = lead(d_GasTax, 1),
    d_GasTax_lead2 = lead(d_GasTax, 2),
    GasTax_lead1 = lead(GasTax, 1),
    GasTax_lead2 = lead(GasTax, 2),
    EERS_target_lag1 = lag(EERS_target, 1),
    EERS_target_lead1 = lead(EERS_target, 1),
    EERS_target_lead2 = lead(EERS_target, 2),
    pbf_lag1 = lag(environment_publicbenefit_funds_21, 1),
    pbf_lead1 = lead(environment_publicbenefit_funds_21, 1),
    pbf_lead2 = lead(environment_publicbenefit_funds_21, 2),
    UnifiedRep_lead1 = lead(UnifiedRep, 1),
    UnifiedRep_lead2 = lead(UnifiedRep, 2),
    d_mass_cult = mass_cult_con_est - lag(mass_cult_con_est, 1),
    d_mass_econ = mass_econ_con_est - lag(mass_econ_con_est, 1),
    CDD_z_lead1 = lead(CDD_z, 1),
    CDD_z_lead2 = lead(CDD_z, 2),
    CDD_z_lag2  = lag(CDD_z, 2),
    HDD_z_lead1 = lead(HDD_z, 1),
    HDD_z_lead2 = lead(HDD_z, 2),
    HDD_z_lag2  = lag(HDD_z, 2)
  ) %>%
  ungroup() %>%
  mutate(
    Base_Mfg_c = Base_Mfg_Share - mean(Base_Mfg_Share, na.rm = TRUE),
    Base_EmpMfg_c = Base_EmpMfg_Share - mean(Base_EmpMfg_Share, na.rm = TRUE),
    Base_CompMfg_c = Base_CompMfg_Share - mean(Base_CompMfg_Share, na.rm = TRUE),
    Base_Ideology_c = Base_Ideology - mean(Base_Ideology, na.rm = TRUE),
    Base_CoalGen_c = Base_CoalGen_Share - mean(Base_CoalGen_Share, na.rm = TRUE),
    Base_Mining_c = Base_MiningGDP_Share - mean(Base_MiningGDP_Share, na.rm = TRUE),
    Post2009 = as.integer(Year >= 2009)
  )

# ==============================================================================
# DEEP-DIVE 1: UnifiedRep_lag1 x Base_Mfg_Share -> log_Elec_ResInd_Ratio & Ind Price
# ==============================================================================
cat("\n====================================================================\n")
cat("DEEP-DIVE 1: UnifiedRep_lag1 x Base_Mfg_Share -> Elec Cost Shifting\n")
cat("====================================================================\n")

# 1a. Which states switch UnifiedRep_lag1? Show their Base_Mfg_Share!
rep_sw <- disc %>%
  group_by(State) %>%
  summarise(
    n_yrs_rep = sum(UnifiedRep_lag1 == 1, na.rm = TRUE),
    n_yrs_nonrep = sum(UnifiedRep_lag1 == 0, na.rm = TRUE),
    switches = n_yrs_rep > 0 & n_yrs_nonrep > 0,
    Base_Mfg_Share = first(Base_Mfg_Share),
    Base_CoalGen_Share = first(Base_CoalGen_Share),
    EverDeregulated = first(EverDeregulated),
    CensusRegion = first(CensusRegion),
    .groups = "drop"
  ) %>%
  filter(switches) %>%
  arrange(desc(Base_Mfg_Share))
cat("States switching UnifiedRep_lag1 (N=", nrow(rep_sw), "):\n", sep = "")
print(as.data.frame(rep_sw), row.names = FALSE)

# 1b. Torture battery on UnifiedRep_lag1 * Base_Mfg_c
dd1_specs <- list(
  twfe_base        = feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c | State + Year, data = disc, vcov = ~State),
  twfe_twoway      = feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c | State + Year, data = disc, vcov = ~State + Year),
  reg_yr           = feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c | State + CensusRegion^Year, data = disc, vcov = ~State),
  mfg_x_year_fe    = feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + Year, data = disc, vcov = ~State),
  mfg_x_yr_reg     = feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year, data = disc, vcov = ~State),
  emp_mfg_measure  = feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_EmpMfg_c + i(Year, Base_EmpMfg_c) | State + Year, data = disc, vcov = ~State),
  comp_mfg_measure = feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_CompMfg_c + i(Year, Base_CompMfg_c) | State + Year, data = disc, vcov = ~State),
  horserace_mods   = feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * (Base_Mfg_c + Base_CoalGen_c + Base_Mining_c + EverDeregulated + Base_Ideology_c) | State + CensusRegion^Year, data = disc, vcov = ~State),
  joint_lead1      = feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 * Base_Mfg_c + UnifiedRep_lead1 * Base_Mfg_c | State + Year, data = disc, vcov = ~State),
  lead1_only       = feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lead1 * Base_Mfg_c | State + Year, data = disc, vcov = ~State),
  lead2_only       = feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lead2 * Base_Mfg_c | State + Year, data = disc, vcov = ~State),
  ind_mfg_x_year   = feols(log_Price_Elec_Ind ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year, data = disc, vcov = ~State),
  res_mfg_x_year   = feols(log_Price_Elec_Res ~ UnifiedRep_lag1 * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year, data = disc, vcov = ~State)
)

cat("\n--- Deep-Dive 1 Summary Table ---\n")
dd1_tbl <- lapply(names(dd1_specs), function(nm) {
  ct <- coeftable(dd1_specs[[nm]])
  keep <- grep("UnifiedRep", rownames(ct), value = TRUE)
  tibble(spec = nm, term = keep, b = ct[keep, 1], se = ct[keep, 2], p = ct[keep, 4], n = nobs(dd1_specs[[nm]]))
}) %>% bind_rows()
write_csv(dd1_tbl, file.path(out_dir, "hunt7_dd1_unifiedrep_mfg.csv"))
print(as.data.frame(dd1_tbl %>% mutate(across(c(b, se, p), ~round(.x, 4)))), row.names = FALSE)

# Split-sample marginal effects by Base_Mfg_Share tertile
disc_m <- disc %>% mutate(mfg_tertile = ntile(Base_Mfg_Share, 3))
cat("\n--- Marginal effect of UnifiedRep_lag1 by Base_Mfg_Share tertile ---\n")
for (tt in 1:3) {
  dsub <- disc_m %>% filter(mfg_tertile == tt)
  m_r <- feols(log_Elec_ResInd_Ratio ~ UnifiedRep_lag1 | State + Year, data = dsub, vcov = ~State, notes = FALSE)
  m_i <- feols(log_Price_Elec_Ind ~ UnifiedRep_lag1 | State + Year, data = dsub, vcov = ~State, notes = FALSE)
  m_h <- feols(log_Price_Elec_Res ~ UnifiedRep_lag1 | State + Year, data = dsub, vcov = ~State, notes = FALSE)
  cat(sprintf("Tertile %d (Mfg %.1f-%.1f%%): ResInd=%.4f (p=%.3f) | Ind=%.4f (p=%.3f) | Res=%.4f (p=%.3f)\n",
              tt, min(dsub$Base_Mfg_Share), max(dsub$Base_Mfg_Share),
              coef(m_r)[1], pvalue(m_r)[1], coef(m_i)[1], pvalue(m_i)[1], coef(m_h)[1], pvalue(m_h)[1]))
}

# ==============================================================================
# DEEP-DIVE 2: Public Benefit Funds (PBF) & EERS -> log_Elec_ResInd_Ratio
# ==============================================================================
cat("\n====================================================================\n")
cat("DEEP-DIVE 2: Public Benefit Funds & EERS -> Elec Cost Shifting\n")
cat("====================================================================\n")

pbf_sw <- disc %>%
  group_by(State) %>%
  summarise(
    min_pbf = min(environment_publicbenefit_funds_21),
    max_pbf = max(environment_publicbenefit_funds_21),
    first_yr = ifelse(any(environment_publicbenefit_funds_21 == 1), min(Year[environment_publicbenefit_funds_21 == 1]), NA_integer_),
    last_0   = ifelse(any(environment_publicbenefit_funds_21 == 0), max(Year[environment_publicbenefit_funds_21 == 0]), NA_integer_),
    EverDeregulated = first(EverDeregulated),
    CensusRegion = first(CensusRegion),
    .groups = "drop"
  ) %>%
  filter(max_pbf > min_pbf) %>%
  arrange(first_yr)
cat("PBF switchers in discovery (N=", nrow(pbf_sw), "):\n", sep = "")
print(as.data.frame(pbf_sw), row.names = FALSE)

# Build event time for PBF (always-treated & never-treated get Inf)
pbf_cohort <- disc %>%
  group_by(State) %>%
  summarise(
    pbf_adopt_yr = ifelse(min(environment_publicbenefit_funds_21) == 0 & max(environment_publicbenefit_funds_21) == 1,
                          min(Year[environment_publicbenefit_funds_21 == 1]), NA_integer_),
    pbf_always = min(environment_publicbenefit_funds_21) == 1,
    .groups = "drop"
  )

disc_pbf <- disc %>%
  left_join(pbf_cohort, by = "State") %>%
  mutate(
    pbf_ev = ifelse(!is.na(pbf_adopt_yr), Year - pbf_adopt_yr, -999L),
    pbf_ev_bin = case_when(
      is.na(pbf_adopt_yr) ~ -999L,
      pbf_ev <= -4 ~ -4L,
      pbf_ev >= 6  ~ 6L,
      TRUE ~ as.integer(pbf_ev)
    ),
    pbf_sunab_yr = ifelse(is.na(pbf_adopt_yr), 10000L, pbf_adopt_yr)
  )

# Event study excluding always-treated (clean DiD control group = never-treated + not-yet-treated)
m_pbf_es <- feols(log_Elec_ResInd_Ratio ~ i(pbf_ev_bin, ref = c(-1, -999)) | State + Year,
                  data = disc_pbf %>% filter(!pbf_always), vcov = ~State)
m_pbf_sunab <- feols(log_Elec_ResInd_Ratio ~ sunab(pbf_sunab_yr, Year, ref.p = -1) | State + Year,
                     data = disc_pbf %>% filter(!pbf_always), vcov = ~State)
cat("\n--- PBF Event Study (excl always-treated) ---\n")
print(coeftable(m_pbf_es))
cat("\n--- PBF Sun-Abraham ATT ---\n")
print(summary(m_pbf_sunab, agg = "ATT"))

# Joint lead/lag checks for PBF and EERS
m_pbf_jl <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 + pbf_lead1 + pbf_lead2 | State + Year, data = disc, vcov = ~State)
m_pbf_tw <- feols(log_Elec_ResInd_Ratio ~ pbf_lag1 | State + Year, data = disc, vcov = ~State + Year)
m_eers_jl <- feols(log_Elec_ResInd_Ratio ~ EERS_target_lag1 + EERS_target_lead1 + EERS_target_lead2 | State + Year, data = disc, vcov = ~State)
m_eers_ind_jl <- feols(log_Price_Elec_Ind ~ EERS_target_lag1 + EERS_target_lead1 + EERS_target_lead2 | State + Year, data = disc, vcov = ~State)
cat("\n--- PBF joint leads ---\n"); print(coeftable(m_pbf_jl))
cat("--- PBF two-way cluster (~State + Year) ---\n"); print(coeftable(m_pbf_tw))
cat("--- EERS joint leads (ResInd Ratio) ---\n"); print(coeftable(m_eers_jl))
cat("--- EERS joint leads (Ind Price) ---\n"); print(coeftable(m_eers_ind_jl))

# ==============================================================================
# DEEP-DIVE 3: WEATHER SHOCKS TORTURE TEST (2-way cluster, LOYO, Ideol x Year, RI)
# ==============================================================================
cat("\n====================================================================\n")
cat("DEEP-DIVE 3: WEATHER SHOCKS TORTURE TEST (NoAK39)\n")
cat("====================================================================\n")

d39 <- disc %>% filter(State != "AK")

# 3a. Verify the Ideol x Year trap on climate_irt ~ CDD_z * Base_Ideology_c
cat("\n--- 3a. Confirming Year x Base_Ideology confounder on climate_irt ~ CDD_z * Base_Ideology ---\n")
m_trap1 <- feols(climate_irt ~ CDD_z * Base_Ideology_c | State + Year, data = d39, vcov = ~State)
m_trap2 <- feols(climate_irt ~ CDD_z * Base_Ideology_c + i(Year, Base_Ideology_c) | State + Year, data = d39, vcov = ~State)
m_trap3 <- feols(Pol_MandateCount ~ CDD_z * Base_Ideology_c + i(Year, Base_Ideology_c) | State + Year, data = d39, vcov = ~State)
cat("climate_irt ~ CDD_z:Base_Ideol (TWFE only):", round(coef(m_trap1)["CDD_z:Base_Ideology_c"], 4), "p=", round(pvalue(m_trap1)["CDD_z:Base_Ideology_c"], 4), "\n")
cat("climate_irt ~ CDD_z:Base_Ideol (+ Year*Base_Ideol):", round(coef(m_trap2)["CDD_z:Base_Ideology_c"], 4), "p=", round(pvalue(m_trap2)["CDD_z:Base_Ideology_c"], 4), "\n")
cat("Pol_Mandate ~ CDD_z:Base_Ideol (+ Year*Base_Ideol):", round(coef(m_trap3)["CDD_z:Base_Ideology_c"], 4), "p=", round(pvalue(m_trap3)["CDD_z:Base_Ideology_c"], 4), "\n")

# 3b. Torture-test the 3 surviving weather -> mass opinion candidates!
# Candidate W1: d_mass_cult ~ CDD_z
# Candidate W2: d_mass_econ ~ HDD_z_lag1
# Candidate W3: d_mass_cult ~ HDD_z * Base_Ideology_c (and * UnifiedDem_lag1)
# Candidate W4: climate_action_plan_21 ~ HDD_z_3yr * UnifiedRep_lag1

weather_tests <- list(
  W1_twfe_st   = feols(d_mass_cult ~ CDD_z | State + Year, data = d39, vcov = ~State),
  W1_twfe_2way = feols(d_mass_cult ~ CDD_z | State + Year, data = d39, vcov = ~State + Year),
  W1_reg_2way  = feols(d_mass_cult ~ CDD_z | State + CensusRegion^Year, data = d39, vcov = ~State + Year),
  W1_trnd_2way = feols(d_mass_cult ~ CDD_z | State[Year] + Year, data = d39, vcov = ~State + Year),
  W1_distlag   = feols(d_mass_cult ~ CDD_z_lead1 + CDD_z + CDD_z_lag1 + CDD_z_lag2 | State + Year, data = d39, vcov = ~State + Year),
  W2_twfe_st   = feols(d_mass_econ ~ HDD_z_lag1 | State + Year, data = d39, vcov = ~State),
  W2_twfe_2way = feols(d_mass_econ ~ HDD_z_lag1 | State + Year, data = d39, vcov = ~State + Year),
  W2_reg_2way  = feols(d_mass_econ ~ HDD_z_lag1 | State + CensusRegion^Year, data = d39, vcov = ~State + Year),
  W2_trnd_2way = feols(d_mass_econ ~ HDD_z_lag1 | State[Year] + Year, data = d39, vcov = ~State + Year),
  W2_distlag   = feols(d_mass_econ ~ HDD_z_lead1 + HDD_z + HDD_z_lag1 + HDD_z_lag2 | State + Year, data = d39, vcov = ~State + Year),
  W3_twfe_2way = feols(d_mass_cult ~ HDD_z * Base_Ideology_c | State + Year, data = d39, vcov = ~State + Year),
  W3_id_x_yr   = feols(d_mass_cult ~ HDD_z * Base_Ideology_c + i(Year, Base_Ideology_c) | State + Year, data = d39, vcov = ~State + Year),
  W3_reg_idyr  = feols(d_mass_cult ~ HDD_z * Base_Ideology_c + i(Year, Base_Ideology_c) | State + CensusRegion^Year, data = d39, vcov = ~State + Year),
  W3_dem_idyr  = feols(d_mass_cult ~ HDD_z * UnifiedDem_lag1 + i(Year, Base_Ideology_c) | State + Year, data = d39, vcov = ~State + Year),
  W4_cap_rep   = feols(climate_action_plan_21 ~ HDD_z_3yr * UnifiedRep_lag1 + i(Year, Base_Ideology_c) | State + CensusRegion^Year, data = d39, vcov = ~State + Year)
)

dd3_tbl <- lapply(names(weather_tests), function(nm) {
  ct <- coeftable(weather_tests[[nm]])
  keep <- grep("CDD|HDD", rownames(ct), value = TRUE)
  tibble(spec = nm, term = keep, b = ct[keep, 1], se = ct[keep, 2], p = ct[keep, 4], n = nobs(weather_tests[[nm]]))
}) %>% bind_rows()
write_csv(dd3_tbl, file.path(out_dir, "hunt7_dd3_weather_torture.csv"))
cat("\n--- 3b. Weather Torture-Test Table ---\n")
print(as.data.frame(dd3_tbl %>% mutate(across(c(b, se, p), ~round(.x, 4)))), row.names = FALSE)

# 3c. Leave-One-Year-Out (LOYO) & Within-Year Permutation RI (500 perms) for W1, W2, W3
cat("\n--- 3c. Leave-One-Year-Out (LOYO) for W1, W2, W3 ---\n")
yrs <- sort(unique(d39$Year))
loyo_check <- function(fml, term, df) {
  res <- sapply(yrs, function(yr) {
    m <- tryCatch(feols(fml, data = df %>% filter(Year != yr), vcov = ~State + Year, notes = FALSE), error = function(e) NULL)
    if (is.null(m)) return(c(b = NA, p = NA))
    ct <- coeftable(m)
    if (!(term %in% rownames(ct))) return(c(b = NA, p = NA))
    c(b = ct[term, 1], p = ct[term, 4])
  })
  tibble(
    term = term,
    min_b = min(res["b", ], na.rm = TRUE),
    max_b = max(res["b", ], na.rm = TRUE),
    max_p = max(res["p", ], na.rm = TRUE),
    worst_yr = yrs[which.max(res["p", ])]
  )
}
loyo_df <- bind_rows(
  loyo_check(d_mass_cult ~ CDD_z | State + Year, "CDD_z", d39) %>% mutate(cand = "W1_d_mass_cult_CDD"),
  loyo_check(d_mass_econ ~ HDD_z_lag1 | State + Year, "HDD_z_lag1", d39) %>% mutate(cand = "W2_d_mass_econ_HDDlag1"),
  loyo_check(d_mass_cult ~ HDD_z * Base_Ideology_c + i(Year, Base_Ideology_c) | State + Year, "HDD_z:Base_Ideology_c", d39) %>% mutate(cand = "W3_d_mass_cult_HDDxIdeol_idyr")
)
print(as.data.frame(loyo_df %>% mutate(across(c(min_b, max_b, max_p), ~round(.x, 4)))), row.names = FALSE)

# Within-year permutation RI (1000 perms): permute state weather vectors across states (preserves spatial? Wait: permuting state labels across states preserves temporal correlation; permuting across states within year tests sharp null against spatial/cross-state alignment!)
cat("\n--- 3d. Randomization Inference (1000 permutations of state labels) ---\n")
ri_state_perm <- function(df, fml, term, B = 1000) {
  obs_b <- coef(feols(fml, data = df, notes = FALSE))[term]
  sts <- sort(unique(df$State))
  # Extract weather vars by State-Year
  w_mat <- df %>% select(State, Year, CDD_z, HDD_z, HDD_z_lag1)
  base_df <- df %>% select(-CDD_z, -HDD_z, -HDD_z_lag1)
  perm_b <- numeric(B)
  for (b in seq_len(B)) {
    map_st <- setNames(sample(sts), sts)
    wp <- w_mat %>% mutate(State = unname(map_st[State]))
    dp <- base_df %>% left_join(wp, by = c("State", "Year"))
    perm_b[b] <- coef(feols(fml, data = dp, notes = FALSE))[term]
  }
  c(obs_b = obs_b, ri_p = mean(abs(perm_b) >= abs(obs_b)))
}
r_w1 <- ri_state_perm(d39, d_mass_cult ~ CDD_z | State + Year, "CDD_z", B = 1000)
r_w2 <- ri_state_perm(d39, d_mass_econ ~ HDD_z_lag1 | State + Year, "HDD_z_lag1", B = 1000)
r_w3 <- ri_state_perm(d39, d_mass_cult ~ HDD_z * Base_Ideology_c + i(Year, Base_Ideology_c) | State + Year, "HDD_z:Base_Ideology_c", B = 1000)
cat(sprintf("W1 (d_mass_cult ~ CDD_z): b=%.5f | RI p (1000 state-label perms)=%.4f\n", r_w1["obs_b"], r_w1["ri_p"]))
cat(sprintf("W2 (d_mass_econ ~ HDD_z_lag1): b=%.5f | RI p (1000 state-label perms)=%.4f\n", r_w2["obs_b"], r_w2["ri_p"]))
cat(sprintf("W3 (d_mass_cult ~ HDD_z*Ideol + Year*Ideol): b=%.5f | RI p=%.4f\n", r_w3["obs_b"], r_w3["ri_p"]))

# ==============================================================================
# DEEP-DIVE 4: COAL-TO-GAS POLITICAL ECONOMY (National Shale Shock + Long Diffs)
# ==============================================================================
cat("\n====================================================================\n")
cat("DEEP-DIVE 4: COAL-TO-GAS POLITICAL ECONOMY (National Shock + Long Diff)\n")
cat("====================================================================\n")

# Compute national mean log_Gas_Coal_PriceRatio by Year (strictly within discovery)
nat_gcr <- disc %>%
  group_by(Year) %>%
  summarise(Nat_log_GCR = mean(log_Gas_Coal_PriceRatio, na.rm = TRUE),
            Nat_GCR = mean(Gas_Coal_PriceRatio_clean, na.rm = TRUE), .groups = "drop")

disc_c <- disc %>%
  left_join(nat_gcr, by = "Year") %>%
  filter(Base_CoalGen_Share >= 20)

# Test Post2009 & Nat_log_GCR interactions, ALWAYS controlling for Base_CoalGen_c x Year!
c4_specs <- list(
  dereg_post09_raw  = feols(Gen_Coal_Share ~ Post2009:EverDeregulated | State + Year, data = disc_c, vcov = ~State),
  dereg_post09_ctrl = feols(Gen_Coal_Share ~ Post2009:EverDeregulated + i(Year, Base_CoalGen_c) | State + Year, data = disc_c, vcov = ~State),
  dereg_post09_reg  = feols(Gen_Coal_Share ~ Post2009:EverDeregulated + i(Year, Base_CoalGen_c) | State + CensusRegion^Year, data = disc_c, vcov = ~State),
  dereg_natgcr_ctrl = feols(Gen_Coal_Share ~ Nat_log_GCR:EverDeregulated + i(Year, Base_CoalGen_c) | State + Year, data = disc_c, vcov = ~State),
  ideol_post09_ctrl = feols(Gen_Coal_Share ~ Post2009:Base_Ideology_c + i(Year, Base_CoalGen_c) | State + Year, data = disc_c, vcov = ~State),
  ideol_post09_reg  = feols(Gen_Coal_Share ~ Post2009:Base_Ideology_c + i(Year, Base_CoalGen_c) | State + CensusRegion^Year, data = disc_c, vcov = ~State),
  ideol_natgcr_ctrl = feols(Gen_Coal_Share ~ Nat_log_GCR:Base_Ideology_c + i(Year, Base_CoalGen_c) | State + Year, data = disc_c, vcov = ~State),
  coalprod_post09   = feols(Gen_Coal_Share ~ Post2009:log(Base_CoalProd_pc + 1) + i(Year, Base_CoalGen_c) | State + Year, data = disc_c, vcov = ~State),
  coalprod_reg      = feols(Gen_Coal_Share ~ Post2009:log(Base_CoalProd_pc + 1) + i(Year, Base_CoalGen_c) | State + CensusRegion^Year, data = disc_c, vcov = ~State),
  coalprod_natgcr   = feols(Gen_Coal_Share ~ Nat_log_GCR:log(Base_CoalProd_pc + 1) + i(Year, Base_CoalGen_c) | State + Year, data = disc_c, vcov = ~State),
  joint_post09      = feols(Gen_Coal_Share ~ Post2009:(EverDeregulated + Base_Ideology_c + log(Base_CoalProd_pc + 1) + log(Base_GasProd_pc + 1)) + i(Year, Base_CoalGen_c) | State + Year, data = disc_c, vcov = ~State),
  joint_post09_reg  = feols(Gen_Coal_Share ~ Post2009:(EverDeregulated + Base_Ideology_c + log(Base_CoalProd_pc + 1) + log(Base_GasProd_pc + 1)) + i(Year, Base_CoalGen_c) | State + CensusRegion^Year, data = disc_c, vcov = ~State),
  # Also check state-level log_Gas_Coal_PriceRatio x climate_irt_lag1 WITH Year x Base_Ideology_c!
  st_gcr_cirt_ctrl  = feols(Gen_Coal_Share ~ log_Gas_Coal_PriceRatio * climate_irt_lag1 + i(Year, Base_Ideology_c) + i(Year, Base_CoalGen_c) | State + Year, data = disc_c, vcov = ~State),
  st_gcr_gas_cirt   = feols(Gen_Gas_Share  ~ log_Gas_Coal_PriceRatio * climate_irt_lag1 + i(Year, Base_Ideology_c) + i(Year, Base_CoalGen_c) | State + Year, data = disc_c, vcov = ~State)
)

dd4_tbl <- lapply(names(c4_specs), function(nm) {
  ct <- coeftable(c4_specs[[nm]])
  keep <- grep("Post2009|Nat_log_GCR|log_Gas_Coal_PriceRatio", rownames(ct), value = TRUE)
  tibble(spec = nm, term = keep, b = ct[keep, 1], se = ct[keep, 2], p = ct[keep, 4], n = nobs(c4_specs[[nm]]))
}) %>% bind_rows()
write_csv(dd4_tbl, file.path(out_dir, "hunt7_dd4_coal_shale_polecon.csv"))
print(as.data.frame(dd4_tbl %>% mutate(across(c(b, se, p), ~round(.x, 4)))), row.names = FALSE)

# Cross-state 1998-2016 Long-Difference of Coal Retirement (31 coal-exposed discovery states)
ld_coal <- disc_c %>%
  group_by(State) %>%
  summarise(
    d_CoalShare_98_16 = Gen_Coal_Share[Year == 2016] - Gen_Coal_Share[Year == 1998],
    d_GasShare_98_16  = Gen_Gas_Share[Year == 2016] - Gen_Gas_Share[Year == 1998],
    d_logGCR_98_16    = log_Gas_Coal_PriceRatio[Year == 2016] - log_Gas_Coal_PriceRatio[Year == 1998],
    d_logGCR_08_16    = log_Gas_Coal_PriceRatio[Year == 2016] - log_Gas_Coal_PriceRatio[Year == 2008],
    d_CoalShare_08_16 = Gen_Coal_Share[Year == 2016] - Gen_Coal_Share[Year == 2008],
    EverDeregulated   = first(EverDeregulated),
    Base_CoalGen      = first(Base_CoalGen_Share),
    log_CoalProd      = log(first(Base_CoalProd_pc) + 1),
    Base_Ideology     = first(Base_Ideology),
    d_climate_irt     = climate_irt[Year == 2015] - climate_irt[Year == 1998],
    d_RPS             = RPS_binding[Year == 2016] - RPS_binding[Year == 1998],
    .groups = "drop"
  )
cat("\n--- 1998-2016 Long-Difference Coal Retirement Regressions (N=31 coal states, HC1) ---\n")
m_ld1 <- feols(d_CoalShare_98_16 ~ EverDeregulated + Base_CoalGen + log_CoalProd + Base_Ideology + d_RPS + d_logGCR_98_16, data = ld_coal, vcov = "HC1")
print(coeftable(m_ld1))
cat("\n--- 2008-2016 Shale-Era Coal Retirement Regressions (N=31 coal states, HC1) ---\n")
m_ld2 <- feols(d_CoalShare_08_16 ~ EverDeregulated + Base_CoalGen + log_CoalProd + Base_Ideology + d_RPS + d_logGCR_08_16, data = ld_coal, vcov = "HC1")
print(coeftable(m_ld2))

# ==============================================================================
# DEEP-DIVE 5: GAS TAX PASS-THROUGH (First Differences, Joint Leads, Discrete Hikes)
# ==============================================================================
cat("\n====================================================================\n")
cat("DEEP-DIVE 5: GAS TAX PASS-THROUGH & CONSUMPTION ELASTICITY\n")
cat("====================================================================\n")

# Inspect sample GasTax trajectories & discrete hikes
cat("Sample GasTax values for PA, FL, GA, CA, TX (1998, 2005, 2010, 2014, 2016):\n")
print(disc %>% filter(State %in% c("PA", "FL", "GA", "CA", "TX"), Year %in% c(1998, 2005, 2010, 2014, 2016)) %>%
      select(State, Year, GasTax, Price_MotorGas, Price_MotorGas_gal_real, MotorGas_pc_MMBtu) %>%
      pivot_wider(names_from = Year, values_from = GasTax, id_cols = State) %>% as.data.frame(), row.names = FALSE)

cat("\nDistribution of d_GasTax (year-over-year change):\n")
print(summary(disc$d_GasTax))
cat("Count of discrete hikes (d_GasTax > 0.025):", sum(disc$d_GasTax > 0.025, na.rm = TRUE),
    "across", n_distinct(disc$State[!is.na(disc$d_GasTax) & disc$d_GasTax > 0.025]), "states\n")
print(disc %>% filter(d_GasTax > 0.025) %>% select(State, Year, GasTax, d_GasTax, d_log_Price_MotorGas, d_log_MotorGas_pc) %>%
      arrange(desc(d_GasTax)) %>% head(15) %>% as.data.frame(), row.names = FALSE)

# First-Difference & Joint-Lead Tests (TRUE placebo test for persistent stock vars!)
gt_specs <- list(
  FD_price_base    = feols(d_log_Price_MotorGas ~ d_GasTax | Year, data = disc, vcov = ~State),
  FD_price_reg     = feols(d_log_Price_MotorGas ~ d_GasTax | CensusRegion^Year, data = disc, vcov = ~State),
  FD_price_st      = feols(d_log_Price_MotorGas ~ d_GasTax | State + CensusRegion^Year, data = disc, vcov = ~State),
  FD_price_2way    = feols(d_log_Price_MotorGas ~ d_GasTax | State + CensusRegion^Year, data = disc, vcov = ~State + Year),
  FD_price_distlag = feols(d_log_Price_MotorGas ~ d_GasTax_lead2 + d_GasTax_lead1 + d_GasTax + d_GasTax_lag1 + d_GasTax_lag2 | Year, data = disc, vcov = ~State),
  FD_realgal_dl    = feols(d_Price_MotorGas_gal_real ~ d_GasTax_lead1 + d_GasTax + d_GasTax_lag1 | Year, data = disc, vcov = ~State),
  TWFE_price_jlead = feols(log_Price_MotorGas ~ GasTax + GasTax_lead1 + GasTax_lead2 | State + Year, data = disc, vcov = ~State),
  FD_cons_base     = feols(d_log_MotorGas_pc ~ d_GasTax | Year, data = disc, vcov = ~State),
  FD_cons_reg      = feols(d_log_MotorGas_pc ~ d_GasTax | CensusRegion^Year, data = disc, vcov = ~State),
  FD_cons_distlag  = feols(d_log_MotorGas_pc ~ d_GasTax_lead1 + d_GasTax + d_GasTax_lag1 + d_GasTax_lag2 | CensusRegion^Year, data = disc, vcov = ~State),
  TWFE_cons_jlead  = feols(log_MotorGas_pc ~ GasTax + GasTax_lead1 + GasTax_lead2 | State + CensusRegion^Year, data = disc, vcov = ~State),
  TWFE_cons_reg2w  = feols(log_MotorGas_pc ~ GasTax | State + CensusRegion^Year, data = disc, vcov = ~State + Year),
  TWFE_co2_reg     = feols(log_NonElec_CO2_pc ~ GasTax | State + CensusRegion^Year, data = disc, vcov = ~State)
)

dd5_tbl <- lapply(names(gt_specs), function(nm) {
  ct <- coeftable(gt_specs[[nm]])
  tibble(spec = nm, term = rownames(ct), b = ct[, 1], se = ct[, 2], p = ct[, 4], n = nobs(gt_specs[[nm]]))
}) %>% bind_rows()
write_csv(dd5_tbl, file.path(out_dir, "hunt7_dd5_gastax_deepdive.csv"))
cat("\n--- Deep-Dive 5 Gas Tax First-Difference & Joint-Lead Table ---\n")
print(as.data.frame(dd5_tbl %>% mutate(across(c(b, se, p), ~round(.x, 4)))), row.names = FALSE)

# LOSO for FD_price_reg and TWFE_cons_reg and 2SLS_reg!
sts <- sort(unique(disc$State))
l_fdp <- sapply(sts, function(s) {
  m <- feols(d_log_Price_MotorGas ~ d_GasTax | CensusRegion^Year, data = disc %>% filter(State != s), vcov = ~State, notes = FALSE)
  c(b = coef(m)[1], p = pvalue(m)[1])
})
l_cons <- sapply(sts, function(s) {
  m <- feols(log_MotorGas_pc ~ GasTax | State + CensusRegion^Year, data = disc %>% filter(State != s), vcov = ~State, notes = FALSE)
  c(b = coef(m)[1], p = pvalue(m)[1])
})
l_iv <- sapply(sts, function(s) {
  m <- feols(log_MotorGas_pc ~ 1 | State + CensusRegion^Year | log_Price_MotorGas ~ GasTax, data = disc %>% filter(State != s), vcov = ~State, notes = FALSE)
  c(b = coef(m)[1], p = pvalue(m)[1])
})
cat(sprintf("\nLOSO FD_price (Region^Year): b=[%.4f, %.4f], max p=%.5f (worst=%s)\n",
            min(l_fdp["b",]), max(l_fdp["b",]), max(l_fdp["p",]), sts[which.max(l_fdp["p",])]))
cat(sprintf("LOSO TWFE_cons (Region^Year): b=[%.4f, %.4f], max p=%.5f (worst=%s)\n",
            min(l_cons["b",]), max(l_cons["b",]), max(l_cons["p",]), sts[which.max(l_cons["p",])]))
cat(sprintf("LOSO 2SLS IV (Region^Year): b=[%.4f, %.4f], max p=%.5f (worst=%s)\n",
            min(l_iv["b",]), max(l_iv["b",]), max(l_iv["p",]), sts[which.max(l_iv["p",])]))

# Also check First-Difference 2SLS IV!
m_fdiv <- feols(d_log_MotorGas_pc ~ 1 | CensusRegion^Year | d_log_Price_MotorGas ~ d_GasTax, data = disc, vcov = ~State)
cat("\n--- First-Difference 2SLS IV (d_log_MotorGas_pc ~ d_log_Price_MotorGas | d_GasTax) ---\n")
print(coeftable(m_fdiv))
cat("1st-stage F:", round(fitstat(m_fdiv, "ivf")[[1]]$stat, 2), "\n")

# Political economy check: does partisanship predict GasTax changes?
cat("\n--- Political Economy of GasTax (Does partisanship predict GasTax / d_GasTax?) ---\n")
print(coeftable(feols(GasTax ~ Ideology_lag1 | State + Year, data = disc, vcov = ~State)))
print(coeftable(feols(GasTax ~ UnifiedRep_lag1 + UnifiedDem_lag1 | State + Year, data = disc, vcov = ~State)))
print(coeftable(feols(d_GasTax ~ UnifiedRep_lag1 + UnifiedDem_lag1 | State + Year, data = disc, vcov = ~State)))
