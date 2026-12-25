#!/usr/bin/env Rscript
# ==============================================================================
# HOSTILE REVIEWER 2 — SURGICAL FORENSICS FOLLOW-UP FOR BRANCH W4
#   1. W4a: Decompose Lead-1/Lead-2 2x2 DD failure + 2000-2009 vs 2010-2019 +
#           Partisan UnifiedRep separate outcomes & pre-2010 regime shift check
#   2. W4b: Test statutory ratchet confound (d_Binding, d_RPS, d_EERS, new adoption,
#           pre-2010 vs post-2010, Holdout B switchers)
#   3. W4c: Border-Pairs dropping Always-Rep / Red-Supermajority / Dem-Majority only
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(fixest)
})

options(scipen = 999, width = 190)
setFixest_notes(FALSE)

df_raw  <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds")
borders <- read_csv("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/state_borders.csv", show_col_types = FALSE)
out_dir <- "awh/outputs"

scale_ref <- function(x, ref) (x - mean(ref, na.rm = TRUE)) / sd(ref, na.rm = TRUE)

df_pre <- df_raw %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    Base_Union_Public = mean(Union_Public[Year <= 2000], na.rm = TRUE),
    Base_Union_Mfg    = mean(Union_Manufacturing[Year <= 2000], na.rm = TRUE),
    Base_Union_Con    = mean(Union_Construction[Year <= 2000], na.rm = TRUE),
    Base_MfgGDP       = mean(GDP_Manufacturing_Share[Year <= 2000], na.rm = TRUE),
    Base_GovComp      = mean(Comp_Gov_Share[Year <= 2000], na.rm = TRUE),
    Base_MassCult     = mean(mass_cult_con_est[Year <= 2000], na.rm = TRUE),
    mass_cult_lag1    = lag(mass_cult_con_est, 1),
    mass_cult_lead1   = lead(mass_cult_con_est, 1),
    mass_cult_lead2   = lead(mass_cult_con_est, 2),
    mass_econ_lag1    = lag(mass_econ_con_est, 1),
    mass_econ_lead1   = lead(mass_econ_con_est, 1),
    mass_econ_lead2   = lead(mass_econ_con_est, 2),
    UnifiedRep_lag1   = lag(UnifiedRep, 1),
    UnifiedRep_lead1  = lead(UnifiedRep, 1),
    UnifiedRep_lead2  = lead(UnifiedRep, 2),
    d_RPS_binding     = RPS_binding - lag(RPS_binding, 1),
    d_EERS_target     = EERS_target - lag(EERS_target, 1),
    has_RPS           = as.integer(RPS_binding > 0),
    has_EERS          = as.integer(EERS_target > 0),
    Year_num          = as.numeric(Year)
  ) %>%
  ungroup()

d_ref <- df_pre %>% filter(in_discovery == TRUE)
ref_sym  <- (scale_ref(d_ref$climate_action_plan_21, d_ref$climate_action_plan_21) + scale_ref(d_ref$w_ghg_targets_21, d_ref$w_ghg_targets_21)) / 2
ref_bind <- (scale_ref(d_ref$RPS_binding, d_ref$RPS_binding) + scale_ref(d_ref$EERS_target, d_ref$EERS_target)) / 2
ref_util <- (scale_ref(d_ref$w4_electric_decoupling_21, d_ref$w4_electric_decoupling_21) +
             scale_ref(d_ref$w4_gas_decoupling_21, d_ref$w4_gas_decoupling_21) +
             scale_ref(d_ref$netmeter_yearadopted_21, d_ref$netmeter_yearadopted_21) +
             scale_ref(d_ref$environment_publicbenefit_funds_21, d_ref$environment_publicbenefit_funds_21)) / 4

df <- df_pre %>%
  mutate(
    Symbolic_Score          = scale_ref((scale_ref(climate_action_plan_21, d_ref$climate_action_plan_21) + scale_ref(w_ghg_targets_21, d_ref$w_ghg_targets_21)) / 2, ref_sym),
    Binding_Score_RPSEERS   = scale_ref((scale_ref(RPS_binding, d_ref$RPS_binding) + scale_ref(EERS_target, d_ref$EERS_target)) / 2, ref_bind),
    Utility_Incentive_Score = scale_ref((scale_ref(w4_electric_decoupling_21, d_ref$w4_electric_decoupling_21) +
                                         scale_ref(w4_gas_decoupling_21, d_ref$w4_gas_decoupling_21) +
                                         scale_ref(netmeter_yearadopted_21, d_ref$netmeter_yearadopted_21) +
                                         scale_ref(environment_publicbenefit_funds_21, d_ref$environment_publicbenefit_funds_21)) / 4, ref_util),
    z_MassCult       = scale_ref(mass_cult_con_est, d_ref$mass_cult_con_est),
    z_MassEcon       = scale_ref(mass_econ_con_est, d_ref$mass_econ_con_est),
    z_MassCult_lag1  = scale_ref(mass_cult_lag1,    d_ref$mass_cult_con_est),
    z_MassEcon_lag1  = scale_ref(mass_econ_lag1,    d_ref$mass_econ_con_est),
    z_MassCult_lead1 = scale_ref(mass_cult_lead1,   d_ref$mass_cult_con_est),
    z_MassEcon_lead1 = scale_ref(mass_econ_lead1,   d_ref$mass_econ_con_est),
    z_MassCult_lead2 = scale_ref(mass_cult_lead2,   d_ref$mass_cult_con_est),
    z_MassEcon_lead2 = scale_ref(mass_econ_lead2,   d_ref$mass_econ_con_est),
    z_Base_Union_Public = scale_ref(Base_Union_Public, d_ref$Base_Union_Public),
    z_Base_Union_Mfg    = scale_ref(Base_Union_Mfg,    d_ref$Base_Union_Mfg),
    z_Base_Ideology     = scale_ref(Base_Ideology,     d_ref$Base_Ideology),
    z_Base_MassCult     = scale_ref(Base_MassCult,     d_ref$Base_MassCult),
    z_Base_MfgGDP       = scale_ref(Base_MfgGDP,       d_ref$Base_MfgGDP),
    z_Base_CoalShare    = scale_ref(Base_CoalGen_Share,d_ref$Base_CoalGen_Share),
    z_Base_GovComp      = scale_ref(Base_GovComp,      d_ref$Base_GovComp)
  ) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    d_Binding  = Binding_Score_RPSEERS - lag(Binding_Score_RPSEERS, 1),
    d_Symbolic = Symbolic_Score - lag(Symbolic_Score, 1),
    d_has_RPS  = has_RPS - lag(has_RPS, 1),
    d_has_EERS = has_EERS - lag(has_EERS, 1),
    Binding_2008 = Binding_Score_RPSEERS[Year == 2008][1]
  ) %>%
  ungroup()

# ==============================================================================
# 1. W4a LEAD DECOMPOSITION & PARTISAN REGIME-SHIFT FORENSICS
# ==============================================================================
cat("=== 1A. W4a LEAD-1 & LEAD-2 DECOMPOSITION (Symbolic vs Binding separately, Full 50 2000-2019) ===\n")
d0019 <- df %>% filter(Year >= 2000, Year <= 2019)
lead_decomp <- map_dfr(c("Symbolic_Score", "Binding_Score_RPSEERS"), function(y) {
  map_dfr(list(
    list(sp = "S1_TWFE",  fe = "State + Year"),
    list(sp = "S2_RegYr", fe = "State + CensusRegion^Year"),
    list(sp = "S4_Trend", fe = "State[Year_num] + Year")
  ), function(f) {
    m1 <- feols(as.formula(paste0(y, " ~ z_MassCult_lag1 + z_MassCult_lead1 + z_MassEcon_lag1 + z_MassEcon_lead1 | ", f$fe)), data = d0019, vcov = ~State)
    ct <- coeftable(m1)
    tibble(outcome = y, spec = f$sp, term = rownames(ct), est = ct[,1], se = ct[,2], p = ct[,4])
  })
})
print(lead_decomp %>% mutate(across(c(est, se, p), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

cat("\n=== 1B. W4a SEPARATE FIRST-DIFFERENCE / CHANGE-ON-CHANGE (d_Symbolic & d_Binding on d_MassCult + d_MassEcon) ===\n")
d0019_fd <- d0019 %>% arrange(State, Year) %>% group_by(State) %>%
  mutate(d_Cult = z_MassCult - lag(z_MassCult, 1), d_Econ = z_MassEcon - lag(z_MassEcon, 1)) %>% ungroup()
for (y in c("d_Symbolic", "d_Binding")) {
  for (fe in c("State + Year", "State + CensusRegion^Year")) {
    m <- feols(as.formula(paste0(y, " ~ d_Cult + d_Econ | ", fe)), data = d0019_fd, vcov = ~State)
    ct <- coeftable(m)
    cat(sprintf("%-12s | %-25s | d_Cult=%.3f(p=%.4f) | d_Econ=%.3f(p=%.4f)\n",
                y, fe, ct["d_Cult",1], ct["d_Cult",4], ct["d_Econ",1], ct["d_Econ",4]))
  }
}

cat("\n=== 1C. W4a-Partisan: UnifiedRep on Symbolic vs Utility SEPARATELY (Full 50 2000-2020, 00-07, 08-20) ===\n")
for (lbl in c("Full50_00_20", "Sub_00_07", "Sub_08_20")) {
  sub <- if (lbl == "Full50_00_20") df %>% filter(Year >= 2000) else if (lbl == "Sub_00_07") df %>% filter(Year >= 2000, Year <= 2007) else df %>% filter(Year >= 2008)
  for (y in c("Symbolic_Score", "Utility_Incentive_Score", "Binding_Score_RPSEERS")) {
    m1 <- feols(as.formula(paste0(y, " ~ UnifiedRep | State + Year")), data = sub, vcov = ~State)
    m2 <- feols(as.formula(paste0(y, " ~ UnifiedRep | State + CensusRegion^Year")), data = sub, vcov = ~State)
    mL <- feols(as.formula(paste0(y, " ~ UnifiedRep + UnifiedRep_lead1 | State + Year")), data = sub, vcov = ~State)
    cat(sprintf("%-13s | %-24s | TWFE=%.3f(p=%.4f) | RegYr=%.3f(p=%.4f) | Lead1(TWFE)=%.3f(p=%.4f)\n",
                lbl, y, coef(m1)["UnifiedRep"], pvalue(m1)["UnifiedRep"],
                coef(m2)["UnifiedRep"], pvalue(m2)["UnifiedRep"],
                coef(mL)["UnifiedRep_lead1"], pvalue(mL)["UnifiedRep_lead1"]))
  }
}

# ==============================================================================
# 2. W4b STATUTORY RATCHET & SWITCHER FORENSICS
# ==============================================================================
cat("\n=== 2. W4b STATUTORY RATCHET TEST (d_Binding, d_RPS, d_EERS, has_RPS, has_EERS, Control for Base_Bind x Year) ===\n")
df0020 <- df %>% filter(Year >= 2000)
rhs_fullhr <- paste0("UnifiedRep + UnifiedRep:z_Base_Union_Public + UnifiedRep:z_Base_Union_Mfg + ",
                     "UnifiedRep:z_Base_Ideology + UnifiedRep:z_Base_MassCult + UnifiedRep:z_Base_MfgGDP + ",
                     "UnifiedRep:z_Base_CoalShare + UnifiedRep:z_Base_GovComp")

w4b_for_rows <- list()
for (y in c("Binding_Score_RPSEERS", "d_Binding", "d_RPS_binding", "d_EERS_target", "has_RPS", "has_EERS", "d_has_RPS", "d_has_EERS")) {
  for (fe_nm in c("S1_TWFE", "S2_RegYr")) {
    fe <- ifelse(fe_nm == "S1_TWFE", "State + Year", "State + CensusRegion^Year")
    m <- feols(as.formula(paste0(y, " ~ ", rhs_fullhr, " | ", fe)), data = df0020, vcov = ~State)
    ct <- coeftable(m)
    w4b_for_rows[[length(w4b_for_rows) + 1]] <- tibble(
      outcome = y, spec = fe_nm, n = nobs(m),
      pub_est = ct["UnifiedRep:z_Base_Union_Public", 1], pub_p = ct["UnifiedRep:z_Base_Union_Public", 4],
      mfg_est = ct["UnifiedRep:z_Base_Union_Mfg", 1],    mfg_p = ct["UnifiedRep:z_Base_Union_Mfg", 4]
    )
  }
}
# Test controlling for pre-2010 Binding_2008 * Year_num (statutory ratchet control!)
for (fe_nm in c("S1_TWFE", "S2_RegYr")) {
  fe <- ifelse(fe_nm == "S1_TWFE", "State + Year", "State + CensusRegion^Year")
  m <- feols(as.formula(paste0("Binding_Score_RPSEERS ~ ", rhs_fullhr, " + i(Year, Binding_2008) | ", fe)), data = df0020, vcov = ~State)
  ct <- coeftable(m)
  w4b_for_rows[[length(w4b_for_rows) + 1]] <- tibble(
    outcome = "Bind_Ctrl_Bind2008xYr", spec = fe_nm, n = nobs(m),
    pub_est = ct["UnifiedRep:z_Base_Union_Public", 1], pub_p = ct["UnifiedRep:z_Base_Union_Public", 4],
    mfg_est = ct["UnifiedRep:z_Base_Union_Mfg", 1],    mfg_p = ct["UnifiedRep:z_Base_Union_Mfg", 4]
  )
}
# Test UnifiedRep x Base_Union_Public in 2000-2009 vs 2010-2020
for (sub_nm in c("Sub_00_09", "Sub_10_20")) {
  sub <- if (sub_nm == "Sub_00_09") df0020 %>% filter(Year <= 2009) else df0020 %>% filter(Year >= 2010)
  for (fe_nm in c("S1_TWFE", "S2_RegYr")) {
    fe <- ifelse(fe_nm == "S1_TWFE", "State + Year", "State + CensusRegion^Year")
    m <- feols(as.formula(paste0("Binding_Score_RPSEERS ~ ", rhs_fullhr, " | ", fe)), data = sub, vcov = ~State)
    ct <- coeftable(m)
    w4b_for_rows[[length(w4b_for_rows) + 1]] <- tibble(
      outcome = paste0("Bind_", sub_nm), spec = fe_nm, n = nobs(m),
      pub_est = ct["UnifiedRep:z_Base_Union_Public", 1], pub_p = ct["UnifiedRep:z_Base_Union_Public", 4],
      mfg_est = ct["UnifiedRep:z_Base_Union_Mfg", 1],    mfg_p = ct["UnifiedRep:z_Base_Union_Mfg", 4]
    )
  }
}
w4b_for_df <- bind_rows(w4b_for_rows)
write_csv(w4b_for_df, file.path(out_dir, "kill_w4_2e_ratchet_forensics.csv"))
print(w4b_for_df %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# Check UnifiedRep switchers in Holdout B (2017-2020)
cat("\nStates switching UnifiedRep in 2017-2020:\n")
sw_1720 <- df %>% filter(Year >= 2017, !is.na(UnifiedRep)) %>% group_by(State, holdout_state) %>%
  summarise(n_urep = sum(UnifiedRep == 1), n_tot = n(), Base_Pub = first(Base_Union_Public), Base_Mfg = first(Base_Union_Mfg), .groups = "drop") %>%
  filter(n_urep > 0 & n_urep < n_tot)
print(as.data.frame(sw_1720), row.names = FALSE)

# ==============================================================================
# 3. W4c BORDER-PAIRS WITHOUT RED-SUPERMAJORITY / ALWAYS-REP STATES
# ==============================================================================
cat("\n=== 3. W4c BORDER-PAIRS (107 PAIRS) TINY-CAUCUS / RED-SUPERMAJORITY KILL TEST ===\n")
df9920 <- df %>% filter(Year >= 1999)
st_diag <- df9920 %>% group_by(State) %>%
  summarise(pct_SenRep = 100 * mean(SenateMajorityRep == 1, na.rm = TRUE),
            mean_sen_ch = mean(sen_chamber, na.rm = TRUE), .groups = "drop")
always_rep <- st_diag %>% filter(pct_SenRep == 100) %>% pull(State)
red_super  <- st_diag %>% filter(pct_SenRep >= 80, mean_sen_ch > 0.35) %>% pull(State)

make_bp <- function(dat) {
  bind_rows(
    borders %>% select(PairID, State = State1) %>% inner_join(dat, by = "State", relationship = "many-to-many"),
    borders %>% select(PairID, State = State2) %>% inner_join(dat, by = "State", relationship = "many-to-many")
  )
}
bp_all <- make_bp(df9920)
rhs_sk <- "Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem"

w4c_bp_rows <- map_dfr(list(
  list(nm = "BP107_All50",             dat = bp_all),
  list(nm = "BP107_Drop_AlwaysRep14",  dat = bp_all %>% filter(!(State %in% always_rep))),
  list(nm = "BP107_Drop_RedSuper17",   dat = bp_all %>% filter(!(State %in% red_super))),
  list(nm = "BP107_Dem_MAJORITY_Only", dat = bp_all %>% filter(SenateMajorityRep == 0)),
  list(nm = "BP107_Dem_MINORITY_Only", dat = bp_all %>% filter(SenateMajorityRep == 1)),
  list(nm = "BP107_Trim_AbsSkew_010",  dat = bp_all %>% filter(abs(Dem_Skew_S) < 0.10))
), function(cfg) {
  m <- feols(as.formula(paste0("climate_irt ~ ", rhs_sk, " | PairID^State + PairID^Year")), data = cfg$dat, vcov = ~State + PairID)
  ct <- coeftable(m)["Dem_Skew_S", ]
  tibble(test = cfg$nm, est = ct[1], se = ct[2], t = ct[3], p = ct[4], n = nobs(m))
})
write_csv(w4c_bp_rows, file.path(out_dir, "kill_w4_3e_bp_tinycaucus.csv"))
print(w4c_bp_rows %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)
