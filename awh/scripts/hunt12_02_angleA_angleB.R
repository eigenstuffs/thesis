#!/usr/bin/env Rscript
# Hunt 12 - Step 2: Angle A (50-Year Ideological Carbon Realignment & 1973 Oil-Shock Path Dependence)
#                   Angle B (1990 Clean Air Act Title IV Acid Rain Shock: Federal Cap-and-Trade vs State Climate Policy)
# STRICT DISCOVERY LOCK: 40 Discovery states, Year <= 2016 ONLY.

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(broom)
})

options(scipen = 999, width = 150)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir   <- file.path(repo_root, "awh/outputs")

panel <- readRDS(file.path(out_dir, "hunt12_panel_1970_2016_disc.rds"))
borders <- read_csv(file.path(repo_root, "awh/data_cache/state_borders.csv"), show_col_types = FALSE)
disc_states <- unique(panel$State)
stopifnot(length(disc_states) == 40, max(panel$Year) == 2016)

disc_borders <- borders %>% filter(State1 %in% disc_states, State2 %in% disc_states)
cat("Discovery-only border pairs:", nrow(disc_borders), "\n")
stopifnot(nrow(disc_borders) == 72)

# Fix Gross Primary Energy (subtracting negative ELISB exports so combustion intensity is physically bounded)
panel <- panel %>%
  mutate(
    TETCB_Gross = TETCB - ELISB, # Primary energy consumed inside state before subtracting net electricity exports
    CarbonIntensity_Gross = CO2_MMT / (TETCB_Gross / 1000),
    log_CI_Gross = log(CarbonIntensity_Gross),
    Coal_Share_Gross = CLTCB / TETCB_Gross,
    Oil_Share_Gross  = PATCB / TETCB_Gross,
    Gas_Share_Gross  = NGTCB / TETCB_Gross,
    Nuc_Share_Gross  = replace_na(NUETB, 0) / TETCB_Gross,
    Hydro_Share_Gross = replace_na(HYTCB, 0) / TETCB_Gross,
    Ren_Share_Gross  = replace_na(RETCB, 0) / TETCB_Gross,
    log_PR_ESTCD = ifelse(PR_ESTCD > 0, log(PR_ESTCD), NA_real_),
    log_PR_ESICD = ifelse(PR_ESICD > 0, log(PR_ESICD), NA_real_)
  )

cat("\nCheck CarbonIntensity_Gross bounds (MMT CO2 / TBtu):\n")
print(summary(panel$CarbonIntensity_Gross))
cat("Check Coal_Share_Gross bounds:\n")
print(summary(panel$Coal_Share_Gross))

# ==============================================================================
# ANGLE A1: Year-by-year Cross-Sectional Ideological Gradient (1970-2016)
# ==============================================================================
cat("\n================ ANGLE A1: 50-Year Cross-Sectional Gradient ================\n")
# Note on CW coding: higher policy_updated / mass_cult_con_est / mass_econ_con_est = MORE CONSERVATIVE
a1_outcomes <- c("CarbonIntensity_Gross", "CarbonIntensity", "log_CO2",
                 "Coal_Share_Elec", "Oil_Share_Elec", "Gas_Share_Elec",
                 "Nuc_Share_Elec", "Hydro_Share_Elec", "Coal_Share_Gross",
                 "log_PR_ESTCD", "NetElecImport_Share")
a1_xvars <- c("policy_updated", "mass_cult_con_est", "mass_econ_con_est")

a1_rows <- list()
for (yr in 1970:2016) {
  sub <- panel %>% filter(Year == yr)
  for (xv in a1_xvars) {
    x <- sub[[xv]]
    x_z <- (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
    for (yv in a1_outcomes) {
      y <- sub[[yv]]
      if (sum(!is.na(x) & !is.na(y)) >= 20 && sd(y, na.rm = TRUE) > 0) {
        r_val <- cor(x, y, use = "complete.obs")
        fit <- lm(y ~ x_z)
        cf <- summary(fit)$coefficients
        # Also region-controlled cross-section
        fit_reg <- lm(y ~ x_z + factor(CensusRegion), data = sub)
        cf_reg <- summary(fit_reg)$coefficients
        a1_rows[[length(a1_rows) + 1]] <- tibble(
          Year = yr, xvar = xv, outcome = yv,
          cor_r = r_val,
          beta_1sd = cf["x_z", "Estimate"], se = cf["x_z", "Std. Error"], p = cf["x_z", "Pr(>|t|)"],
          beta_regFE = cf_reg["x_z", "Estimate"], se_regFE = cf_reg["x_z", "Std. Error"], p_regFE = cf_reg["x_z", "Pr(>|t|)"]
        )
      }
    }
  }
}
a1_df <- bind_rows(a1_rows)
write_csv(a1_df, file.path(out_dir, "hunt12_angleA1_yearly_gradients.csv"))

cat("Cross-sectional correlation r(policy_updated [conservative], outcome) by benchmark year:\n")
print(a1_df %>%
        filter(xvar == "policy_updated", Year %in% c(1970, 1975, 1980, 1985, 1990, 1995, 2000, 2005, 2010, 2016),
               outcome %in% c("CarbonIntensity_Gross", "Coal_Share_Elec", "Oil_Share_Elec", "Gas_Share_Elec", "Nuc_Share_Elec", "log_PR_ESTCD", "log_CO2")) %>%
        select(Year, outcome, cor_r) %>%
        pivot_wider(names_from = outcome, values_from = cor_r) %>%
        mutate(across(-Year, ~round(., 3))), n = 20)

cat("\nSame WITH CensusRegion FE (beta per 1 SD conservative policy_updated):\n")
print(a1_df %>%
        filter(xvar == "policy_updated", Year %in% c(1970, 1975, 1980, 1985, 1990, 1995, 2000, 2005, 2010, 2016),
               outcome %in% c("CarbonIntensity_Gross", "Coal_Share_Elec", "Oil_Share_Elec", "Gas_Share_Elec", "Nuc_Share_Elec", "log_PR_ESTCD")) %>%
        select(Year, outcome, beta_regFE) %>%
        pivot_wider(names_from = outcome, values_from = beta_regFE) %>%
        mutate(across(-Year, ~round(., 4))), n = 20)

cat("\nCross-sectional r(mass_cult_con_est, outcome) by benchmark year:\n")
print(a1_df %>%
        filter(xvar == "mass_cult_con_est", Year %in% c(1970, 1975, 1980, 1985, 1990, 1995, 2000, 2005, 2010, 2016),
               outcome %in% c("CarbonIntensity_Gross", "Coal_Share_Elec", "Oil_Share_Elec", "Nuc_Share_Elec", "log_PR_ESTCD")) %>%
        select(Year, outcome, cor_r) %>%
        pivot_wider(names_from = outcome, values_from = cor_r) %>%
        mutate(across(-Year, ~round(., 3))), n = 20)

# ==============================================================================
# ANGLE A2: Within-State TWFE Ideology -> Carbon / Fuels Across 50 Years (1970-2016)
# ==============================================================================
cat("\n================ ANGLE A2: Within-State TWFE (1970-2016) ================\n")
eras <- list(
  full_1970_2016 = 1970:2016,
  oilshock_1970_1989 = 1970:1989,
  transition_1990_2016 = 1990:2016,
  climate_2000_2016 = 2000:2016
)
a2_rows <- list()
for (en in names(eras)) {
  sub <- panel %>% filter(Year %in% eras[[en]])
  for (yv in c("log_CI_Gross", "log_CO2", "Coal_Share_Elec", "Oil_Share_Elec", "Nuc_Share_Elec", "Gas_Share_Elec", "log_PR_ESTCD")) {
    for (xv in c("policy_updated", "mass_cult_con_est", "mass_econ_con_est")) {
      m1 <- feols(as.formula(paste0(yv, " ~ ", xv, " | State + Year")), data = sub, cluster = ~State)
      m2 <- feols(as.formula(paste0(yv, " ~ ", xv, " | State + CensusRegion^Year")), data = sub, cluster = ~State)
      a2_rows[[length(a2_rows) + 1]] <- tibble(
        era = en, outcome = yv, xvar = xv,
        b_twfe = coef(m1)[1], se_twfe = se(m1)[1], p_twfe = pvalue(m1)[1],
        b_regyr = coef(m2)[1], se_regyr = se(m2)[1], p_regyr = pvalue(m2)[1]
      )
    }
  }
}
a2_df <- bind_rows(a2_rows)
write_csv(a2_df, file.path(out_dir, "hunt12_angleA2_twfe_eras.csv"))
print(a2_df %>% filter(p_twfe < 0.05 | p_regyr < 0.05) %>% mutate(across(where(is.double), ~round(., 4))), n = 40)

# ==============================================================================
# ANGLE A3: 1973 Oil-Shock Infrastructure Fork -> Modern Climate Politics (Path Dependence!)
# ==============================================================================
cat("\n================ ANGLE A3: 1970 Oil-Shock Path Dependence ================\n")
cs70 <- panel %>%
  filter(Year == 1970) %>%
  select(State, CensusRegion,
         Oil_Elec_70 = Oil_Share_Elec, Coal_Elec_70 = Coal_Share_Elec,
         Gas_Elec_70 = Gas_Share_Elec, Nuc_Elec_70 = Nuc_Share_Elec,
         Hydro_Elec_70 = Hydro_Share_Elec, CI_Gross_70 = CarbonIntensity_Gross,
         Oil_Tot_70 = Oil_Share_Gross, Coal_Tot_70 = Coal_Share_Gross,
         CoalProd_70 = CoalProd_Share_Cons, FossilProd_70 = FossilProd_Share_Cons,
         PR_ESTCD_70 = PR_ESTCD,
         pol_70 = policy_updated, pol_econ_70 = policy_updated_economic, pol_soc_70 = policy_updated_social,
         cult_70 = mass_cult_con_est, econ_70 = mass_econ_con_est)

cs85 <- panel %>%
  filter(Year == 1985) %>%
  select(State, Nuc_Elec_85 = Nuc_Share_Elec, Coal_Elec_85 = Coal_Share_Elec,
         Oil_Elec_85 = Oil_Share_Elec, Gas_Elec_85 = Gas_Share_Elec,
         CI_Gross_85 = CarbonIntensity_Gross, PR_ESTCD_85 = PR_ESTCD,
         pol_85 = policy_updated)

cs90 <- panel %>%
  filter(Year == 1990) %>%
  select(State, Nuc_Elec_90 = Nuc_Share_Elec, Coal_Elec_90 = Coal_Share_Elec,
         Oil_Elec_90 = Oil_Share_Elec, Gas_Elec_90 = Gas_Share_Elec,
         CI_Gross_90 = CarbonIntensity_Gross, PR_ESTCD_90 = PR_ESTCD,
         pol_90 = policy_updated, cult_90 = mass_cult_con_est, econ_90 = mass_econ_con_est,
         SO2_90 = Elec_SO2_mt_90, SO2_CoalBTU_90 = SO2_per_CoalBTU)

cs00 <- panel %>%
  filter(Year == 2000) %>%
  select(State, pol_00 = policy_updated, pol_econ_00 = policy_updated_economic, pol_soc_00 = policy_updated_social,
         cult_00 = mass_cult_con_est, econ_00 = mass_econ_con_est,
         Coal_Elec_00 = Coal_Share_Elec, Nuc_Elec_00 = Nuc_Share_Elec, PR_ESTCD_00 = PR_ESTCD)

cs_mod <- panel %>%
  filter(Year >= 2000, Year <= 2016) %>%
  group_by(State) %>%
  summarise(
    climate_irt_mean = mean(climate_irt, na.rm = TRUE),
    climate_irt_2015 = mean(climate_irt[Year %in% 2014:2016], na.rm = TRUE),
    RPS_2015 = mean(RPS_binding[Year %in% 2014:2016], na.rm = TRUE),
    Mandate_2015 = mean(Pol_MandateCount[Year %in% 2014:2016], na.rm = TRUE),
    CleanCount_2015 = mean(Pol_CleanBinaryCount_Balanced[Year %in% 2014:2016], na.rm = TRUE),
    EverDereg = max(EverDeregulated, na.rm = TRUE),
    pol_2015 = mean(policy_updated[Year %in% 2014:2016], na.rm = TRUE),
    pol_soc_2015 = mean(policy_updated_social[Year %in% 2014:2016], na.rm = TRUE),
    pol_econ_2015 = mean(policy_updated_economic[Year %in% 2014:2016], na.rm = TRUE),
    cult_2015 = mean(mass_cult_con_est[Year %in% 2014:2016], na.rm = TRUE),
    econ_2015 = mean(mass_econ_con_est[Year %in% 2014:2016], na.rm = TRUE),
    CI_Gross_2015 = mean(CarbonIntensity_Gross[Year %in% 2014:2016], na.rm = TRUE),
    .groups = "drop"
  )

cs <- cs70 %>%
  left_join(cs85, by = "State") %>%
  left_join(cs90, by = "State") %>%
  left_join(cs00, by = "State") %>%
  left_join(cs_mod, by = "State") %>%
  mutate(
    d_Nuc_70_90 = Nuc_Elec_90 - Nuc_Elec_70,
    d_Nuc_70_85 = Nuc_Elec_85 - Nuc_Elec_70,
    d_Coal_70_90 = Coal_Elec_90 - Coal_Elec_70,
    d_Oil_70_90  = Oil_Elec_90 - Oil_Elec_70,
    d_Gas_70_90  = Gas_Elec_90 - Gas_Elec_70,
    d_CI_70_90   = CI_Gross_90 - CI_Gross_70,
    d_PR_70_90   = log(PR_ESTCD_90) - log(PR_ESTCD_70),
    d_pol_70_15  = pol_2015 - pol_70,
    has_CoalProd_70 = as.integer(CoalProd_70 > 0.01)
  )

write_csv(cs, file.path(out_dir, "hunt12_angleA3_cross_section_40states.csv"))

# Run structured path-dependence models (40 Discovery states, HC2/HC1 robust SEs via feols heteroskedastic-robust)
run_cs_spec <- function(df, yvar, xvar, ctrls, spec_name) {
  rhs <- paste(c(xvar, ctrls), collapse = " + ")
  fml <- as.formula(paste0(yvar, " ~ ", rhs))
  m <- feols(fml, data = df, vcov = "HC1")
  tibble(
    spec = spec_name, outcome = yvar, predictor = xvar,
    beta = coef(m)[xvar], se = se(m)[xvar], t = tstat(m)[xvar], p = pvalue(m)[xvar],
    r2 = fitstat(m, "r2")[[1]], adj_r2 = fitstat(m, "ar2")[[1]], n = nobs(m)
  )
}

a3_results <- list()
# First stage: 1970 Oil_Elec_70 -> 1970-1990 infrastructure fork
for (yv in c("d_Nuc_70_90", "Nuc_Elec_90", "d_Coal_70_90", "Coal_Elec_90", "d_CI_70_90", "d_PR_70_90", "EverDereg")) {
  a3_results[[length(a3_results) + 1]] <- run_cs_spec(cs, yv, "Oil_Elec_70", c(), "1_Bivariate")
  a3_results[[length(a3_results) + 1]] <- run_cs_spec(cs, yv, "Oil_Elec_70", c("pol_70", "cult_70", "econ_70"), "2_Ctrl_1970_Ideol")
  a3_results[[length(a3_results) + 1]] <- run_cs_spec(cs, yv, "Oil_Elec_70", c("pol_70", "cult_70", "econ_70", "factor(CensusRegion)"), "3_Ctrl_1970_Ideol_RegFE")
}

# Reduced form & Mechanisms -> Modern Climate Policy (2000-2016) + Placebos (pol_2015, pol_soc_2015)
preds_a3 <- c("Oil_Elec_70", "d_Nuc_70_90", "d_Coal_70_90", "Coal_Elec_90", "CI_Gross_90")
outs_a3  <- c("climate_irt_mean", "climate_irt_2015", "RPS_2015", "Mandate_2015", "EverDereg",
              "pol_2015", "pol_soc_2015", "pol_econ_2015", "CI_Gross_2015")

for (xv in preds_a3) {
  for (yv in outs_a3) {
    a3_results[[length(a3_results) + 1]] <- run_cs_spec(cs, yv, xv, c(), "1_Bivariate")
    a3_results[[length(a3_results) + 1]] <- run_cs_spec(cs, yv, xv, c("pol_70", "cult_70", "econ_70"), "2_Ctrl_1970_Ideol")
    a3_results[[length(a3_results) + 1]] <- run_cs_spec(cs, yv, xv, c("pol_70", "pol_00", "cult_00", "econ_00"), "3_Ctrl_70and00_Ideol")
    a3_results[[length(a3_results) + 1]] <- run_cs_spec(cs, yv, xv, c("pol_70", "pol_00", "cult_00", "econ_00", "factor(CensusRegion)"), "4_Ctrl_70and00_Ideol_RegFE")
    if (!(yv %in% c("pol_2015", "pol_soc_2015", "pol_econ_2015"))) {
      a3_results[[length(a3_results) + 1]] <- run_cs_spec(cs, yv, xv, c("pol_70", "pol_2015", "cult_2015", "econ_2015", "factor(CensusRegion)", "CoalProd_70"), "5_Strict_2015Ideol_RegFE_CoalProd")
    }
  }
}

a3_df <- bind_rows(a3_results)
write_csv(a3_df, file.path(out_dir, "hunt12_angleA3_path_dependence.csv"))

cat("\n--- First Stage: Oil_Elec_70 -> 1970-1990 Fork ---\n")
print(a3_df %>% filter(predictor == "Oil_Elec_70", outcome %in% c("d_Nuc_70_90", "d_Coal_70_90", "Coal_Elec_90", "d_CI_70_90", "d_PR_70_90", "EverDereg")) %>%
        mutate(across(where(is.double), ~round(., 4))), n = 30)

cat("\n--- Reduced Form & Mechanisms -> climate_irt_mean & Mandate_2015 & RPS_2015 ---\n")
print(a3_df %>% filter(outcome %in% c("climate_irt_mean", "Mandate_2015", "RPS_2015", "pol_2015", "pol_soc_2015"),
                       spec %in% c("1_Bivariate", "3_Ctrl_70and00_Ideol", "4_Ctrl_70and00_Ideol_RegFE", "5_Strict_2015Ideol_RegFE_CoalProd")) %>%
        mutate(across(where(is.double), ~round(., 4))), n = 80)

# ==============================================================================
# ANGLE B: 1990 Clean Air Act Title IV Acid Rain Shock (1990-2016)
# ==============================================================================
cat("\n================ ANGLE B: 1990 Clean Air Act Acid Rain Shock ================\n")
p90 <- panel %>%
  filter(Year >= 1990, Year <= 2016) %>%
  left_join(cs90 %>% select(State, pol_90, cult_90, econ_90, SO2_90, SO2_CoalBTU_90, Coal_Elec_90), by = "State") %>%
  mutate(
    # Standardize 1990 ideology and 1990 sulfur exposure across 40 states
    pol_90_z = (pol_90 - mean(pol_90[Year == 1990])) / sd(pol_90[Year == 1990]),
    cult_90_z = (cult_90 - mean(cult_90[Year == 1990])) / sd(cult_90[Year == 1990]),
    cons_90 = as.integer(pol_90 > median(pol_90[Year == 1990])),
    post_95 = as.integer(Year >= 1995), # Title IV Phase I
    post_00 = as.integer(Year >= 2000), # Title IV Phase II
    yr_since_90 = Year - 1990,
    log_SO2_per_MWh = ifelse(!is.na(SO2_per_MWh) & SO2_per_MWh > 0, log(SO2_per_MWh), NA_real_),
    log_NOx_per_MWh = ifelse(!is.na(NOx_per_MWh) & NOx_per_MWh > 0, log(NOx_per_MWh), NA_real_),
    log_CO2_per_MWh = ifelse(!is.na(CO2_per_MWh) & CO2_per_MWh > 0, log(CO2_per_MWh), NA_real_),
    log_SO2_CoalBTU = ifelse(!is.na(SO2_per_CoalBTU) & SO2_per_CoalBTU > 0, log(SO2_per_CoalBTU), NA_real_),
    log_NOx_CoalBTU = ifelse(!is.na(NOx_per_CoalBTU) & NOx_per_CoalBTU > 0, log(NOx_per_CoalBTU), NA_real_),
    log_CO2_pc_90 = log(CO2_pc_90)
  )

# B1. Raw group means: Conservative vs Liberal half (1990 policy_updated) in 1990, 1995, 2000, 2005, 2010, 2016
b1_means <- p90 %>%
  filter(Year %in% c(1990, 1995, 2000, 2005, 2010, 2016)) %>%
  group_by(cons_90, Year) %>%
  summarise(
    SO2_tot_kmt = sum(Elec_SO2_mt_90, na.rm = TRUE) / 1000,
    NOx_tot_kmt = sum(Elec_NOx_mt_90, na.rm = TRUE) / 1000,
    CO2_tot_MMT = sum(Elec_CO2_mt_90, na.rm = TRUE) / 1e6,
    mean_SO2_CoalBTU = mean(SO2_per_CoalBTU, na.rm = TRUE),
    mean_NOx_CoalBTU = mean(NOx_per_CoalBTU, na.rm = TRUE),
    mean_CO2_MWh = mean(CO2_per_MWh, na.rm = TRUE),
    mean_CI_Gross = mean(CarbonIntensity_Gross, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(cons_90) %>%
  mutate(
    SO2_idx90 = 100 * SO2_tot_kmt / SO2_tot_kmt[Year == 1990],
    NOx_idx90 = 100 * NOx_tot_kmt / NOx_tot_kmt[Year == 1990],
    CO2_idx90 = 100 * CO2_tot_MMT / CO2_tot_MMT[Year == 1990]
  ) %>%
  ungroup()

write_csv(b1_means, file.path(out_dir, "hunt12_angleB1_acidrain_vs_co2_groupmeans.csv"))
cat("\n--- B1. Conservative (1) vs Liberal (0) Group Totals (Indexed 1990=100) ---\n")
print(b1_means %>% select(cons_90, Year, SO2_idx90, NOx_idx90, CO2_idx90, mean_SO2_CoalBTU, mean_CO2_MWh) %>%
        mutate(across(where(is.double), ~round(., 2))), n = 20)

# B1 formal regressions: Did 1990 conservative ideology predict differential change in SO2/NOx vs CO2?
# Test in 1990-2005 (Title IV window) and 1990-2016 (full window)
b1_regs <- list()
for (win_name in c("1990_2005", "1990_2016", "2000_2016")) {
  yrs <- switch(win_name, "1990_2005" = 1990:2005, "1990_2016" = 1990:2016, "2000_2016" = 2000:2016)
  sub <- p90 %>% filter(Year %in% yrs) %>% mutate(t_dec = (Year - min(yrs)) / 10)
  for (yv in c("log_SO2", "log_NOx", "log_Elec_CO2", "log_SO2_CoalBTU", "log_NOx_CoalBTU", "log_CO2_per_MWh", "log_CI_Gross", "log_CO2_pc_90")) {
    m_twfe <- feols(as.formula(paste0(yv, " ~ pol_90_z:t_dec | State + Year")), data = sub, cluster = ~State)
    m_reg  <- feols(as.formula(paste0(yv, " ~ pol_90_z:t_dec | State + CensusRegion^Year")), data = sub, cluster = ~State)
    # Also control for 1990 Coal_Share_Elec * t_dec!
    m_coal <- feols(as.formula(paste0(yv, " ~ pol_90_z:t_dec + Coal_Elec_90:t_dec | State + Year")), data = sub, cluster = ~State)
    b1_regs[[length(b1_regs) + 1]] <- tibble(
      window = win_name, outcome = yv,
      b_twfe = coef(m_twfe)["pol_90_z:t_dec"], se_twfe = se(m_twfe)["pol_90_z:t_dec"], p_twfe = pvalue(m_twfe)["pol_90_z:t_dec"],
      b_reg = coef(m_reg)["pol_90_z:t_dec"], se_reg = se(m_reg)["pol_90_z:t_dec"], p_reg = pvalue(m_reg)["pol_90_z:t_dec"],
      b_coalctrl = coef(m_coal)["pol_90_z:t_dec"], se_coalctrl = se(m_coal)["pol_90_z:t_dec"], p_coalctrl = pvalue(m_coal)["pol_90_z:t_dec"]
    )
  }
}
b1_regs_df <- bind_rows(b1_regs)
write_csv(b1_regs_df, file.path(out_dir, "hunt12_angleB1_partisan_divergence_SO2_vs_CO2.csv"))
cat("\n--- B1. Partisan Divergence per Decade (pol_90_z x decade): SO2/NOx vs CO2 ---\n")
print(b1_regs_df %>% mutate(across(where(is.double), ~round(., 4))), n = 30)

# B2. Acid Rain Title IV Exposure -> Subsequent Climate Policy Backlash / Resistance
# Compute 1990-2000 SO2 reduction and 1990 High-Sulfur Coal Intensity (among coal-using states and all states)
b2_cs <- p90 %>%
  filter(Year %in% c(1990, 2000, 2005)) %>%
  group_by(State) %>%
  summarise(
    SO2_90_b2 = Elec_SO2_mt_90[Year == 1990],
    SO2_00_b2 = Elec_SO2_mt_90[Year == 2000],
    SO2_05_b2 = Elec_SO2_mt_90[Year == 2005],
    SO2_CoalBTU_90_b2 = SO2_per_CoalBTU[Year == 1990],
    SO2_CoalBTU_00_b2 = SO2_per_CoalBTU[Year == 2000],
    SO2_CoalBTU_05_b2 = SO2_per_CoalBTU[Year == 2005],
    .groups = "drop"
  ) %>%
  left_join(cs, by = "State") %>%
  mutate(
    log_SO2_90 = log(SO2_90_b2 + 1),
    d_log_SO2_90_00 = log(SO2_00_b2 + 1) - log(SO2_90_b2 + 1),
    d_log_SO2_90_05 = log(SO2_05_b2 + 1) - log(SO2_90_b2 + 1),
    d_SO2_CoalBTU_90_05 = SO2_CoalBTU_05_b2 - SO2_CoalBTU_90_b2,
    d_pol_90_15 = pol_2015 - pol_90,
    d_cult_90_15 = cult_2015 - cult_90
  )

b2_rows <- list()
for (xv in c("SO2_CoalBTU_90_b2", "d_SO2_CoalBTU_90_05", "d_log_SO2_90_05")) {
  for (yv in c("climate_irt_2015", "Mandate_2015", "RPS_2015", "d_pol_90_15", "d_cult_90_15")) {
    sub <- b2_cs %>% filter(!is.na(.data[[xv]]), !is.na(.data[[yv]]))
    b2_rows[[length(b2_rows) + 1]] <- run_cs_spec(sub, yv, xv, c(), "1_Bivariate")
    b2_rows[[length(b2_rows) + 1]] <- run_cs_spec(sub, yv, xv, c("Coal_Elec_90", "pol_90", "cult_90"), "2_Ctrl_Coal90_Ideol90")
    b2_rows[[length(b2_rows) + 1]] <- run_cs_spec(sub, yv, xv, c("Coal_Elec_90", "pol_90", "cult_90", "factor(CensusRegion)"), "3_Ctrl_Coal90_Ideol90_RegFE")
  }
}
b2_df <- bind_rows(b2_rows)
write_csv(b2_df, file.path(out_dir, "hunt12_angleB2_acidrain_backlash.csv"))
cat("\n--- B2. Acid Rain Title IV Exposure -> Modern Climate Policy / Ideological Shift ---\n")
print(b2_df %>% filter(spec != "1_Bivariate") %>% mutate(across(where(is.double), ~round(., 4))), n = 40)
