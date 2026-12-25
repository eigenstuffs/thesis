#!/usr/bin/env Rscript
# ==============================================================================
# HOSTILE REVIEWER 2 — TARGETED SUPPLEMENTAL FORENSICS FOR BRANCH C3
# 1. Exact sensemakr RV_q (alpha=1) vs RV_qa (alpha=0.05) (overwrites kill_c3_11_sensemakr.csv)
# 2. 2020 COVID lockdown artifact check on C3c (1999-2019 vs 1999-2020 vs 2019-2020)
# 3. Stress-test of within-state polarization interaction (z_cult:z_pw) & C3b permutation diagnosis
# 4. Exact C3a 1999-2007 vs 2008-2019 breakdown on Pol_MandateCount, ClimateExcess, & C3b subperiods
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

data_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel.rds"
out_dir   <- "awh/outputs"
df_raw <- readRDS(data_path)

d_disc_ref <- df_raw %>% filter(in_discovery == TRUE)
scale_ref <- function(x, ref_vec) (x - mean(ref_vec, na.rm = TRUE)) / sd(ref_vec, na.rm = TRUE)

df <- df_raw %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    mass_econ_lag1  = lag(mass_econ_con_est, 1),
    mass_cult_lag1  = lag(mass_cult_con_est, 1),
    mass_cult_lead1 = lead(mass_cult_con_est, 1),
    pol_mean_full   = mean(Polarization[Year >= 1999], na.rm = TRUE),
    pol_within_full = Polarization - pol_mean_full
  ) %>%
  ungroup() %>%
  mutate(
    z_econ      = scale_ref(mass_econ_con_est, d_disc_ref$mass_econ_con_est),
    z_cult      = scale_ref(mass_cult_con_est, d_disc_ref$mass_cult_con_est),
    z_cult_lead1 = scale_ref(mass_cult_lead1, d_disc_ref$mass_cult_con_est),
    z_pol_econ  = scale_ref(policy_updated_economic, d_disc_ref$policy_updated_economic),
    z_pol_soc   = scale_ref(policy_updated_social, d_disc_ref$policy_updated_social),
    z_clim      = scale_ref(climate_irt, d_disc_ref$climate_irt),
    z_mand      = scale_ref(Pol_MandateCount, d_disc_ref$Pol_MandateCount),
    z_rps       = scale_ref(RPS_binding, d_disc_ref$RPS_binding),
    z_polar     = scale_ref(Polarization, d_disc_ref$Polarization),
    z_pb        = scale_ref(pol_mean_full, d_disc_ref$Polarization),
    z_pw        = pol_within_full / sd(d_disc_ref$Polarization, na.rm = TRUE),
    z_Base_Cult  = scale_ref(Base_MassCultCon, d_disc_ref$Base_MassCultCon),
    z_Base_Econ  = scale_ref(Base_MassEconCon, d_disc_ref$Base_MassEconCon),
    z_Base_Polar = scale_ref(Base_Polarization, d_disc_ref$Base_Polarization),
    log_epc        = log(EmissionsPerCapita_tCO2),
    log_elec_pc    = log(pmax(Elec_CO2_pc, 0.01)),
    log_nonelec_pc = log(pmax(NonElec_CO2_pc, 0.01)),
    Year_num = as.numeric(Year)
  )

feols_clean <- function(fml, data, vcov = ~State) {
  f <- as.formula(fml)
  vars <- intersect(all.vars(f), names(data))
  sub <- data %>% filter(if_all(all_of(vars), ~ !is.na(.x)))
  feols(f, data = sub, vcov = vcov)
}

extract_fe <- function(mod, meta = list()) {
  ct <- as.data.frame(coeftable(mod))
  ct$term <- rownames(ct); rownames(ct) <- NULL
  names(ct) <- c("est", "se", "tstat", "pval", "term")
  out <- as_tibble(ct) %>% select(term, est, se, tstat, pval) %>% mutate(nobs = nobs(mod))
  for (nm in names(meta)) out[[nm]] <- meta[[nm]]
  out
}

d_disc <- df %>% filter(in_discovery == TRUE, Year >= 1999)
d_full <- df %>% filter(Year >= 1999)

# 1. EXACT SENSEMAKR RV_q (alpha=1) vs RV_qa (alpha=0.05)
cat("=== 1. EXACT SENSEMAKR (RV_q vs RV_qa) ===\n")
run_sm <- function(dat, sample_lbl) {
  dof_cl <- length(unique(dat$State)) - 1L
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
    dof_obs <- degrees_freedom(m, "resid")
    tibble(
      sample = sample_lbl, spec = ms$nm, term = ms$term,
      est = est, se_cluster = s_e, t_cluster = t_v, p_cluster = p_v,
      dof_cluster = dof_cl,
      partial_r2_cl = as.numeric(partial_r2(t_statistic = t_v, dof = dof_cl)),
      RV_q_cl  = as.numeric(robustness_value(t_statistic = t_v, dof = dof_cl, q = 1, alpha = 1)),
      RV_qa_cl = as.numeric(robustness_value(t_statistic = t_v, dof = dof_cl, q = 1, alpha = 0.05)),
      RV_q_obsdof  = as.numeric(robustness_value(t_statistic = t_v, dof = dof_obs, q = 1, alpha = 1)),
      RV_qa_obsdof = as.numeric(robustness_value(t_statistic = t_v, dof = dof_obs, q = 1, alpha = 0.05))
    )
  })
}

res_sm <- bind_rows(run_sm(d_disc, "Discovery_40st_99_16"), run_sm(d_full, "Full_50st_99_20"))
write_csv(res_sm, file.path(out_dir, "kill_c3_11_sensemakr.csv"))
print(res_sm %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 2. 2020 COVID LOCKDOWN ARTIFACT CHECK ON C3c
cat("\n=== 2. 2020 COVID LOCKDOWN CHECK ON C3c (2019 -> 2020 DROP vs BLUE-STATE CLIMATE POLICY) ===\n")
w_cov <- df %>%
  filter(Year %in% c(2019, 2020)) %>%
  select(State, Year, climate_irt, z_cult, log_epc, log_elec_pc, log_nonelec_pc, Gen_Coal_Share, Elec_CarbonIntensity_t_per_MWh) %>%
  pivot_wider(names_from = Year, values_from = -c(State, Year)) %>%
  mutate(
    d_log_epc     = log_epc_2020 - log_epc_2019,
    d_log_elec    = log_elec_pc_2020 - log_elec_pc_2019,
    d_log_nonelec = log_nonelec_pc_2020 - log_nonelec_pc_2019,
    d_coal        = Gen_Coal_Share_2020 - Gen_Coal_Share_2019
  )

cov_res <- map_dfr(c("d_log_epc", "d_log_elec", "d_log_nonelec", "d_coal"), function(y) {
  m1 <- feols(as.formula(paste0(y, " ~ climate_irt_2019")), data = w_cov, vcov = "HC1")
  m2 <- feols(as.formula(paste0(y, " ~ z_cult_2019")), data = w_cov, vcov = "HC1")
  bind_rows(
    extract_fe(m1, list(outcome = y, spec = "COVID_2019_2020_on_Clim2019")),
    extract_fe(m2, list(outcome = y, spec = "COVID_2019_2020_on_Cult2019"))
  ) %>% filter(term != "(Intercept)")
})
print(cov_res %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 3. STRESS-TEST WITHIN-STATE POLARIZATION INTERACTION (z_cult:z_pw) & C3b SUBPERIODS
cat("\n=== 3. STRESS-TEST OF WITHIN-STATE POLARIZATION INTERACTION (z_cult:z_pw) & C3b SUBPERIODS ===\n")
pw_res <- map_dfr(c("z_clim", "z_mand", "z_rps"), function(y) {
  m_ha  <- feols_clean(paste0(y, " ~ (z_econ + z_cult) * (z_pb + z_pw) + i(Year, z_econ) + i(Year, z_cult) | State + Year"),
                       data = df %>% filter(holdout_state == TRUE, Year >= 1999), vcov = ~State)
  m_st  <- feols_clean(paste0(y, " ~ (z_econ + z_cult) * (z_pb + z_pw) + i(Year, z_econ) + i(Year, z_cult) | State[Year_num] + Year"),
                       data = d_full, vcov = ~State)
  m_ld1 <- feols_clean(paste0(y, " ~ (z_econ + z_cult) * (z_pb + z_pw) + z_cult_lead1 * z_pw + i(Year, z_econ) + i(Year, z_cult) | State + Year"),
                       data = d_full, vcov = ~State)
  m_e   <- feols_clean(paste0(y, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year"),
                       data = d_full %>% filter(Year <= 2007), vcov = ~State)
  m_l   <- feols_clean(paste0(y, " ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year"),
                       data = d_full %>% filter(Year >= 2008), vcov = ~State)
  bind_rows(
    extract_fe(m_ha,  list(dv = y, spec = "HoldoutA_BetweenWithin")) %>% filter(term %in% c("z_cult:z_pb", "z_cult:z_pw")),
    extract_fe(m_st,  list(dv = y, spec = "Full50_StateTrend_BetweenWithin")) %>% filter(term %in% c("z_cult:z_pb", "z_cult:z_pw")),
    extract_fe(m_ld1, list(dv = y, spec = "Full50_Lead1_Within")) %>% filter(term %in% c("z_cult:z_pw", "z_pw:z_cult_lead1")),
    extract_fe(m_e,   list(dv = y, spec = "Full50_Early_1999_2007")) %>% filter(term == "z_cult:z_polar"),
    extract_fe(m_l,   list(dv = y, spec = "Full50_Late_2008_2019")) %>% filter(term == "z_cult:z_polar")
  )
})
print(pw_res %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 4. CHECK C3a CLIMATE EXCESS SUBPERIODS (1999-2007 vs 2008-2019)
cat("\n=== 4. C3a CLIMATE EXCESS SUBPERIODS (Full 50 States) ===\n")
ce_sub <- map_dfr(list(
  list(nm = "1999_2007", dat = d_full %>% filter(Year <= 2007)),
  list(nm = "2008_2016", dat = d_full %>% filter(Year >= 2008, Year <= 2016)),
  list(nm = "2008_2019", dat = d_full %>% filter(Year >= 2008)),
  list(nm = "2017_2019", dat = d_full %>% filter(Year >= 2017))
), function(cfg) {
  m1 <- feols_clean("climate_irt ~ z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year", data = cfg$dat, vcov = ~State)
  m2 <- feols_clean("Pol_MandateCount ~ z_econ + z_cult + z_pol_econ + z_pol_soc | State + Year", data = cfg$dat, vcov = ~State)
  bind_rows(
    extract_fe(m1, list(window = cfg$nm, dv = "ClimExcess_Clim")) %>% filter(term %in% c("z_cult", "z_econ")),
    extract_fe(m2, list(window = cfg$nm, dv = "ClimExcess_Mand")) %>% filter(term %in% c("z_cult", "z_econ"))
  )
})
print(ce_sub %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 5. DIAGNOSE PERM_OP MEAN SHIFT ON C3b (Why was PermOp ri_p = 0.77?)
cat("\n=== 5. DIAGNOSE C3b PermOp NULL DISTRIBUTION CENTER ===\n")
set.seed(123)
dat_p <- d_full %>% filter(!is.na(z_cult), !is.na(z_econ), !is.na(climate_irt), !is.na(z_polar)) %>% arrange(State, Year)
st_list <- sort(unique(dat_p$State)); yrs_p <- sort(unique(dat_p$Year))
st_idx <- match(dat_p$State, st_list); yr_idx <- match(dat_p$Year, yrs_p)
mat_cult <- mat_econ <- matrix(NA_real_, length(st_list), length(yrs_p))
for (i in seq_len(nrow(dat_p))) { mat_cult[st_idx[i], yr_idx[i]] <- dat_p$z_cult[i]; mat_econ[st_idx[i], yr_idx[i]] <- dat_p$z_econ[i] }
vals <- replicate(50, {
  p_ord <- sample.int(length(st_list))
  tmp <- dat_p
  tmp$z_cult <- mat_cult[cbind(p_ord[st_idx], yr_idx)]
  tmp$z_econ <- mat_econ[cbind(p_ord[st_idx], yr_idx)]
  coef(feols_clean("z_clim ~ (z_econ + z_cult) * z_polar + i(Year, z_econ) + i(Year, z_cult) | State + Year", data = tmp, vcov = ~State))["z_cult:z_polar"]
})
cat(sprintf("PermOp z_cult:z_polar (50 draws): mean=%.4f, sd=%.4f, min=%.4f, max=%.4f (obs=-0.0778)\n",
            mean(vals), sd(vals), min(vals), max(vals)))

write_csv(bind_rows(
  cov_res %>% mutate(section = "COVID_2020_Check"),
  pw_res  %>% mutate(section = "WithinPolar_Subperiod_Check"),
  ce_sub  %>% mutate(section = "ClimExcess_Subperiod_Check")
), file.path(out_dir, "kill_c3_12_supplement_forensics.csv"))
cat("\nSUPPLEMENT COMPLETE.\n")
