#!/usr/bin/env Rscript
# Hunt 12 - Step 5: Deep Forensics & Stress-Testing of Angle B (1990 Clean Air Act Acid Rain Shock)
#                   + Final Forensics & Verification of Angles C (CHP) and D (Untouched SEDS)
# STRICT DISCOVERY LOCK: 40 Discovery states, Year <= 2016 ONLY.

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 150)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir   <- file.path(repo_root, "awh/outputs")

panel <- readRDS(file.path(out_dir, "hunt12_panel_1970_2016_disc.rds"))
borders <- read_csv(file.path(repo_root, "awh/data_cache/state_borders.csv"), show_col_types = FALSE)
disc_states <- unique(panel$State)
stopifnot(length(disc_states) == 40, max(panel$Year) == 2016)
disc_borders <- borders %>% filter(State1 %in% disc_states, State2 %in% disc_states)
stopifnot(nrow(disc_borders) == 72)

panel <- panel %>%
  mutate(
    TETCB_Gross = TETCB - ELISB,
    CarbonIntensity_Gross = CO2_MMT / (TETCB_Gross / 1000),
    log_CI_Gross = log(CarbonIntensity_Gross),
    log_PR_ESICD = ifelse(PR_ESICD > 0, log(PR_ESICD), NA_real_),
    log_PR_NGICD = ifelse(PR_NGICD > 0, log(PR_NGICD), NA_real_),
    Ind_ElecGas_Spread = ifelse(PR_ESICD > 0 & PR_NGICD > 0, log(PR_ESICD) - log(PR_NGICD), NA_real_),
    log_CHP_Ind = log(pmax(Gen_CHP_Ind_MWh, 0) + 1),
    log_CHP_Ind_Gas  = log(pmax(CHP_Ind_Gas_MWh, 0) + 1),
    log_CHP_Ind_Coal = log(pmax(CHP_Ind_Coal_MWh, 0) + 1),
    log_SO2_CoalBTU = ifelse(!is.na(SO2_per_CoalBTU) & SO2_per_CoalBTU > 0, log(SO2_per_CoalBTU), NA_real_),
    log_NOx_CoalBTU = ifelse(!is.na(NOx_per_CoalBTU) & NOx_per_CoalBTU > 0, log(NOx_per_CoalBTU), NA_real_),
    log_CO2_per_MWh = ifelse(!is.na(CO2_per_MWh) & CO2_per_MWh > 0, log(CO2_per_MWh), NA_real_)
  ) %>%
  arrange(State, Year)

# ==============================================================================
# PART 1: ANGLE B1 - Federal Cap-and-Trade Partisan Neutrality (Title IV Triple-Diff & Event Study)
# ==============================================================================
cat("\n================ B1 DEEP DIVE: Title IV Federal Cap-and-Trade vs Partisan Alignment ================\n")
b90 <- panel %>%
  filter(Year == 1990) %>%
  select(State, CensusRegion,
         pol_90 = policy_updated, cult_90 = mass_cult_con_est,
         Coal_Elec_90 = Coal_Share_Elec, CoalProd_90 = CoalProd_Share_Cons,
         SO2_90 = Elec_SO2_mt_90, NOx_90 = Elec_NOx_mt_90, CO2_90 = Elec_CO2_mt_90,
         SO2_CoalBTU_90 = SO2_per_CoalBTU, NOx_CoalBTU_90 = NOx_per_CoalBTU,
         CO2_MWh_90 = CO2_per_MWh) %>%
  mutate(
    pol_90_z = (pol_90 - mean(pol_90)) / sd(pol_90),
    cult_90_z = (cult_90 - mean(cult_90)) / sd(cult_90),
    cons_90 = as.integer(pol_90 > median(pol_90)),
    high_sulfur_90 = as.integer(SO2_CoalBTU_90 > median(SO2_CoalBTU_90, na.rm = TRUE))
  )

p90 <- panel %>%
  filter(Year >= 1990, Year <= 2016) %>%
  left_join(b90 %>% select(-CensusRegion), by = "State") %>%
  mutate(
    t_dec = (Year - 1990) / 10,
    post_95 = as.integer(Year >= 1995), # Phase I
    post_00 = as.integer(Year >= 2000), # Phase II
    post_05 = as.integer(Year >= 2005), # CAIR/MATS era
    era_caa = case_when(
      Year <= 1994 ~ "0_Pre_90_94",
      Year <= 1999 ~ "1_PhaseI_95_99",
      Year <= 2004 ~ "2_PhaseII_00_04",
      Year <= 2009 ~ "3_CAIR_05_09",
      TRUE         ~ "4_MATS_10_16"
    )
  )

# Test 1A: Does partisan slope on SO2/NOx vanish once controlling for initial 1990 Sulfur Intensity (SO2_CoalBTU_90)?
b1_ctrl_rows <- list()
for (win_name in c("1990_2005", "1990_2016")) {
  yrs <- if (win_name == "1990_2005") 1990:2005 else 1990:2016
  sub <- p90 %>% filter(Year %in% yrs) %>% mutate(t_dec = (Year - 1990) / 10)
  for (yv in c("log_SO2", "log_NOx", "log_SO2_CoalBTU", "log_NOx_CoalBTU", "log_Elec_CO2", "log_CO2_per_MWh", "log_CI_Gross")) {
    m_base <- feols(as.formula(paste0(yv, " ~ pol_90_z:t_dec | State + Year")), data = sub, cluster = ~State)
    m_s90  <- feols(as.formula(paste0(yv, " ~ pol_90_z:t_dec + SO2_CoalBTU_90:t_dec + Coal_Elec_90:t_dec | State + Year")), data = sub, cluster = ~State)
    m_reg  <- feols(as.formula(paste0(yv, " ~ pol_90_z:t_dec + SO2_CoalBTU_90:t_dec + Coal_Elec_90:t_dec | State + CensusRegion^Year")), data = sub, cluster = ~State)
    b1_ctrl_rows[[length(b1_ctrl_rows) + 1]] <- tibble(
      window = win_name, outcome = yv,
      b_base = coef(m_base)["pol_90_z:t_dec"], p_base = pvalue(m_base)["pol_90_z:t_dec"],
      b_ctrlS90 = coef(m_s90)["pol_90_z:t_dec"], se_ctrlS90 = se(m_s90)["pol_90_z:t_dec"], p_ctrlS90 = pvalue(m_s90)["pol_90_z:t_dec"],
      b_S90_effect = coef(m_s90)["SO2_CoalBTU_90:t_dec"], p_S90_effect = pvalue(m_s90)["SO2_CoalBTU_90:t_dec"],
      b_regS90 = coef(m_reg)["pol_90_z:t_dec"], se_regS90 = se(m_reg)["pol_90_z:t_dec"], p_regS90 = pvalue(m_reg)["pol_90_z:t_dec"]
    )
  }
}
b1_ctrl_df <- bind_rows(b1_ctrl_rows)
write_csv(b1_ctrl_df, file.path(out_dir, "hunt12_angleB1_neutrality_ctrlSulfur90.csv"))
cat("\n--- B1: Partisan Slope BEFORE vs AFTER Controlling for Initial 1990 Sulfur Intensity ---\n")
print(b1_ctrl_df %>% mutate(across(where(is.double), ~round(., 4))), n = 20)

# Test 1B: Title IV Triple-Diff (SO2_CoalBTU_90 x Era x Cons_90) — Did Title IV cut high-sulfur coal equally in Red and Blue states?
m_td_so2 <- feols(log_SO2_CoalBTU ~ i(era_caa, SO2_CoalBTU_90, ref = "0_Pre_90_94") +
                    i(era_caa, SO2_CoalBTU_90 * cons_90, ref = "0_Pre_90_94") +
                    i(era_caa, cons_90, ref = "0_Pre_90_94") | State + Year,
                  data = p90 %>% filter(!is.na(SO2_CoalBTU_90)), cluster = ~State)
m_td_nox <- feols(log_NOx_CoalBTU ~ i(era_caa, SO2_CoalBTU_90, ref = "0_Pre_90_94") +
                    i(era_caa, SO2_CoalBTU_90 * cons_90, ref = "0_Pre_90_94") +
                    i(era_caa, cons_90, ref = "0_Pre_90_94") | State + Year,
                  data = p90 %>% filter(!is.na(SO2_CoalBTU_90)), cluster = ~State)
m_td_co2 <- feols(log_CO2_per_MWh ~ i(era_caa, SO2_CoalBTU_90, ref = "0_Pre_90_94") +
                    i(era_caa, SO2_CoalBTU_90 * cons_90, ref = "0_Pre_90_94") +
                    i(era_caa, cons_90, ref = "0_Pre_90_94") | State + Year,
                  data = p90 %>% filter(!is.na(SO2_CoalBTU_90)), cluster = ~State)

td_tbl <- bind_rows(
  tibble(outcome = "log_SO2_CoalBTU", term = names(coef(m_td_so2)), beta = as.numeric(coef(m_td_so2)), se = as.numeric(se(m_td_so2)), p = as.numeric(pvalue(m_td_so2))),
  tibble(outcome = "log_NOx_CoalBTU", term = names(coef(m_td_nox)), beta = as.numeric(coef(m_td_nox)), se = as.numeric(se(m_td_nox)), p = as.numeric(pvalue(m_td_nox))),
  tibble(outcome = "log_CO2_per_MWh", term = names(coef(m_td_co2)), beta = as.numeric(coef(m_td_co2)), se = as.numeric(se(m_td_co2)), p = as.numeric(pvalue(m_td_co2)))
)
write_csv(td_tbl, file.path(out_dir, "hunt12_angleB1_titleIV_triplediff.csv"))
cat("\n--- B1: Title IV Triple-Diff (HighSulfur_90 x Era x Conservative_90) ---\n")
print(td_tbl %>% mutate(across(where(is.double), ~round(., 4))), n = 40)

# Test 1C: Direct comparison of percentage collapse in SO2, NOx vs CO2 across ALL 40 Discovery states (1990->2005 and 1990->2016)
# Plus 72 Discovery Border Pairs test of partisan symmetry!
b_p90 <- disc_borders %>%
  inner_join(p90 %>% select(State, Year, log_SO2, log_NOx, log_SO2_CoalBTU, log_Elec_CO2, log_CI_Gross, pol_90_z, SO2_CoalBTU_90, Coal_Elec_90, t_dec),
             by = c("State1" = "State"), relationship = "many-to-many") %>%
  inner_join(p90 %>% select(State, Year, log_SO2, log_NOx, log_SO2_CoalBTU, log_Elec_CO2, log_CI_Gross, pol_90_z, SO2_CoalBTU_90, Coal_Elec_90),
             by = c("State2" = "State", "Year" = "Year"), suffix = c("_1", "_2")) %>%
  mutate(
    d_log_SO2 = log_SO2_1 - log_SO2_2,
    d_log_NOx = log_NOx_1 - log_NOx_2,
    d_log_SO2_Coal = log_SO2_CoalBTU_1 - log_SO2_CoalBTU_2,
    d_log_Elec_CO2 = log_Elec_CO2_1 - log_Elec_CO2_2,
    d_log_CI = log_CI_Gross_1 - log_CI_Gross_2,
    d_pol90 = pol_90_z_1 - pol_90_z_2,
    d_S90   = SO2_CoalBTU_90_1 - SO2_CoalBTU_90_2,
    d_C90   = Coal_Elec_90_1 - Coal_Elec_90_2
  )

b1_bdr <- map_dfr(c("d_log_SO2", "d_log_NOx", "d_log_SO2_Coal", "d_log_Elec_CO2", "d_log_CI"), function(yv) {
  m1 <- feols(as.formula(paste0(yv, " ~ d_pol90:t_dec + d_S90:t_dec + d_C90:t_dec | PairID + Year")),
              data = b_p90 %>% filter(Year <= 2005), cluster = ~State1 + State2)
  m2 <- feols(as.formula(paste0(yv, " ~ d_pol90:t_dec + d_S90:t_dec + d_C90:t_dec | PairID + Year")),
              data = b_p90, cluster = ~State1 + State2)
  tibble(
    outcome = yv,
    b_pol_90_05 = coef(m1)["d_pol90:t_dec"], se_pol_90_05 = se(m1)["d_pol90:t_dec"], p_pol_90_05 = pvalue(m1)["d_pol90:t_dec"],
    b_S90_90_05 = coef(m1)["d_S90:t_dec"],   p_S90_90_05  = pvalue(m1)["d_S90:t_dec"],
    b_pol_90_16 = coef(m2)["d_pol90:t_dec"], se_pol_90_16 = se(m2)["d_pol90:t_dec"], p_pol_90_16 = pvalue(m2)["d_pol90:t_dec"],
    b_S90_90_16 = coef(m2)["d_S90:t_dec"],   p_S90_90_16  = pvalue(m2)["d_S90:t_dec"]
  )
})
write_csv(b1_bdr, file.path(out_dir, "hunt12_angleB1_borderpairs.csv"))
cat("\n--- B1: 72 Discovery Border-Pair Test (Title IV Sulfur Exposure vs Partisan Trend) ---\n")
print(b1_bdr %>% mutate(across(where(is.double), ~round(., 4))))

# ==============================================================================
# PART 2: ANGLE B2 - Stress-Test Acid Rain Backlash (SO2_CoalBTU_90 -> Mandate_2015)
# ==============================================================================
cat("\n================ B2 STRESS-TEST: Acid Rain Exposure -> Climate Mandates ================\n")
cs_b2 <- read_csv(file.path(out_dir, "hunt12_angleA3_cross_section_40states.csv"), show_col_types = FALSE) %>%
  left_join(b90 %>% select(State, CoalProd_90), by = "State") %>%
  left_join(
    p90 %>% filter(Year == 2005) %>% select(State, SO2_CoalBTU_05 = SO2_per_CoalBTU),
    by = "State"
  ) %>%
  mutate(
    d_SO2_CoalBTU_90_05 = SO2_CoalBTU_05 - SO2_CoalBTU_90,
    d_pol_90_15 = pol_2015 - pol_90
  )

# Inspect the 37 coal-using states ranked by SO2_CoalBTU_90!
cat("Top 12 High-Sulfur Coal States (1990) vs Bottom 10 Low-Sulfur Coal States:\n")
print(cs_b2 %>% filter(!is.na(SO2_CoalBTU_90)) %>% arrange(desc(SO2_CoalBTU_90)) %>%
        select(State, CensusRegion, SO2_CoalBTU_90, d_SO2_CoalBTU_90_05, Coal_Elec_90, CoalProd_90, pol_90, pol_2015, Mandate_2015, climate_irt_2015) %>%
        mutate(across(where(is.double), ~round(., 3))) %>% slice(c(1:12, (n()-9):n())), n = 25)

b2_stress_specs <- list(
  "1_Base_Coal90_Ideol90"          = "Mandate_2015 ~ SO2_CoalBTU_90 + Coal_Elec_90 + pol_90 + cult_90",
  "2_Plus_RegionFE"                = "Mandate_2015 ~ SO2_CoalBTU_90 + Coal_Elec_90 + pol_90 + cult_90 + factor(CensusRegion)",
  "3_Plus_CoalProd90"              = "Mandate_2015 ~ SO2_CoalBTU_90 + Coal_Elec_90 + pol_90 + cult_90 + CoalProd_90 + factor(CensusRegion)",
  "4_Plus_2000Ideol"               = "Mandate_2015 ~ SO2_CoalBTU_90 + Coal_Elec_90 + pol_90 + pol_00 + cult_00 + CoalProd_90 + factor(CensusRegion)",
  "5_Plus_2015Ideol"               = "Mandate_2015 ~ SO2_CoalBTU_90 + Coal_Elec_90 + pol_90 + pol_2015 + cult_2015 + CoalProd_90 + factor(CensusRegion)",
  "6_dSO2_Plus_CoalProd90_RegFE"   = "Mandate_2015 ~ d_SO2_CoalBTU_90_05 + Coal_Elec_90 + pol_90 + cult_90 + CoalProd_90 + factor(CensusRegion)",
  "7_dSO2_Plus_2015Ideol"          = "Mandate_2015 ~ d_SO2_CoalBTU_90_05 + Coal_Elec_90 + pol_90 + pol_2015 + cult_2015 + CoalProd_90 + factor(CensusRegion)"
)

b2_stress_df <- map_dfr(names(b2_stress_specs), function(sn) {
  xv <- ifelse(grepl("dSO2", sn), "d_SO2_CoalBTU_90_05", "SO2_CoalBTU_90")
  m <- feols(as.formula(b2_stress_specs[[sn]]), data = cs_b2 %>% filter(!is.na(SO2_CoalBTU_90)), vcov = "HC1")
  tibble(spec = sn, x = xv, beta = coef(m)[xv], se = se(m)[xv], t = tstat(m)[xv], p = pvalue(m)[xv], r2 = fitstat(m, "r2")[[1]], n = nobs(m))
})
write_csv(b2_stress_df, file.path(out_dir, "hunt12_angleB2_stress.csv"))
cat("\n--- B2 Stress-Test Battery ---\n")
print(b2_stress_df %>% mutate(across(where(is.double), ~round(., 4))))

# B2 LOSO (drop each of 37 coal states on Spec 2 & Spec 3)
coal37 <- cs_b2 %>% filter(!is.na(SO2_CoalBTU_90)) %>% pull(State)
b2_loso <- map_dfr(coal37, function(st) {
  m2 <- feols(Mandate_2015 ~ SO2_CoalBTU_90 + Coal_Elec_90 + pol_90 + cult_90 + factor(CensusRegion),
              data = cs_b2 %>% filter(!is.na(SO2_CoalBTU_90), State != st), vcov = "HC1")
  m5 <- feols(Mandate_2015 ~ SO2_CoalBTU_90 + Coal_Elec_90 + pol_90 + pol_2015 + cult_2015 + CoalProd_90 + factor(CensusRegion),
              data = cs_b2 %>% filter(!is.na(SO2_CoalBTU_90), State != st), vcov = "HC1")
  tibble(dropped = st, b_spec2 = coef(m2)["SO2_CoalBTU_90"], p_spec2 = pvalue(m2)["SO2_CoalBTU_90"],
         b_spec5 = coef(m5)["SO2_CoalBTU_90"], p_spec5 = pvalue(m5)["SO2_CoalBTU_90"])
})
write_csv(b2_loso, file.path(out_dir, "hunt12_angleB2_loso.csv"))
cat("B2 LOSO Spec2: min_b=", round(min(b2_loso$b_spec2), 3), "max_b=", round(max(b2_loso$b_spec2), 3),
    "pct p<0.05:", round(100*mean(b2_loso$p_spec2 < 0.05), 1), "% worst:", b2_loso$dropped[which.max(b2_loso$p_spec2)],
    "(p=", round(max(b2_loso$p_spec2), 4), ")\n")
cat("B2 LOSO Spec5: min_b=", round(min(b2_loso$b_spec5), 3), "max_b=", round(max(b2_loso$b_spec5), 3),
    "pct p<0.05:", round(100*mean(b2_loso$p_spec5 < 0.05), 1), "% worst:", b2_loso$dropped[which.max(b2_loso$p_spec5)],
    "(p=", round(max(b2_loso$p_spec5), 4), ")\n")

# B2 Border Pairs (cross-border SO2_CoalBTU_90 -> Mandate_2015)
b_b2 <- disc_borders %>%
  left_join(cs_b2, by = c("State1" = "State")) %>%
  left_join(cs_b2, by = c("State2" = "State"), suffix = c("_1", "_2")) %>%
  filter(!is.na(SO2_CoalBTU_90_1), !is.na(SO2_CoalBTU_90_2)) %>%
  mutate(
    d_Mand = Mandate_2015_1 - Mandate_2015_2,
    d_Clim = climate_irt_2015_1 - climate_irt_2015_2,
    d_S90  = SO2_CoalBTU_90_1 - SO2_CoalBTU_90_2,
    d_C90  = Coal_Elec_90_1 - Coal_Elec_90_2,
    d_pol90 = pol_90_1 - pol_90_2,
    d_pol15 = pol_2015_1 - pol_2015_2,
    d_cp90 = CoalProd_90_1 - CoalProd_90_2
  )
m_b2_bdr1 <- feols(d_Mand ~ d_S90 + d_C90 + d_pol90, data = b_b2, cluster = ~State1 + State2)
m_b2_bdr2 <- feols(d_Mand ~ d_S90 + d_C90 + d_pol90 + d_pol15 + d_cp90, data = b_b2, cluster = ~State1 + State2)
m_b2_bdr3 <- feols(d_Clim ~ d_S90 + d_C90 + d_pol90 + d_pol15 + d_cp90, data = b_b2, cluster = ~State1 + State2)
cat("B2 Border Pairs (N=", nrow(b_b2), "):\n",
    "  d_Mand (ctrl C90, pol90): b=", round(coef(m_b2_bdr1)["d_S90"], 4), "se=", round(se(m_b2_bdr1)["d_S90"], 4), "p=", round(pvalue(m_b2_bdr1)["d_S90"], 4), "\n",
    "  d_Mand (+ pol15, cp90):   b=", round(coef(m_b2_bdr2)["d_S90"], 4), "se=", round(se(m_b2_bdr2)["d_S90"], 4), "p=", round(pvalue(m_b2_bdr2)["d_S90"], 4), "\n",
    "  d_Clim (+ pol15, cp90):   b=", round(coef(m_b2_bdr3)["d_S90"], 4), "se=", round(se(m_b2_bdr3)["d_S90"], 4), "p=", round(pvalue(m_b2_bdr3)["d_S90"], 4), "\n")

# ==============================================================================
# PART 3: FINAL FORENSICS ON ANGLES C (CHP) & D (UNTOUCHED SEDS)
# ==============================================================================
cat("\n================ C & D FINAL VERIFICATION ================\n")
p98 <- panel %>%
  filter(Year >= 1998, Year <= 2016) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    dereg_lead1 = lead(UtilityDereg, 1),
    dereg_lead2 = lead(UtilityDereg, 2),
    rps_lead1   = lead(RPS_binding, 1),
    mand_lead1  = lead(Pol_MandateCount, 1),
    clim_lead1  = lead(climate_irt, 1),
    spread_lead1 = lead(Ind_ElecGas_Spread, 1)
  ) %>%
  ungroup()

# C1: Border pairs for CHP_Ind_Share and log_CHP_Ind (1998-2016)
b98 <- disc_borders %>%
  inner_join(p98 %>% select(State, Year, CHP_Ind_Share, log_CHP_Ind, log_CHP_Ind_Coal, log_CHP_Ind_Gas,
                            climate_irt, RPS_binding, Pol_MandateCount, UtilityDereg, log_PR_ESICD, Ind_ElecGas_Spread,
                            IndCoal_Share_Ind),
             by = c("State1" = "State"), relationship = "many-to-many") %>%
  inner_join(p98 %>% select(State, Year, CHP_Ind_Share, log_CHP_Ind, log_CHP_Ind_Coal, log_CHP_Ind_Gas,
                            climate_irt, RPS_binding, Pol_MandateCount, UtilityDereg, log_PR_ESICD, Ind_ElecGas_Spread,
                            IndCoal_Share_Ind),
             by = c("State2" = "State", "Year" = "Year"), suffix = c("_1", "_2")) %>%
  mutate(
    d_chp_sh   = CHP_Ind_Share_1 - CHP_Ind_Share_2,
    d_log_chp  = log_CHP_Ind_1 - log_CHP_Ind_2,
    d_chp_coal = log_CHP_Ind_Coal_1 - log_CHP_Ind_Coal_2,
    d_chp_gas  = log_CHP_Ind_Gas_1 - log_CHP_Ind_Gas_2,
    d_clim     = climate_irt_1 - climate_irt_2,
    d_rps      = RPS_binding_1 - RPS_binding_2,
    d_mand     = Pol_MandateCount_1 - Pol_MandateCount_2,
    d_dereg    = UtilityDereg_1 - UtilityDereg_2,
    d_pr       = log_PR_ESICD_1 - log_PR_ESICD_2,
    d_spr      = Ind_ElecGas_Spread_1 - Ind_ElecGas_Spread_2,
    d_indcoal  = IndCoal_Share_Ind_1 - IndCoal_Share_Ind_2
  )

cd_verif <- bind_rows(
  # CHP Border Pairs
  map_dfr(c("d_clim", "d_rps", "d_mand", "d_dereg", "d_pr", "d_spr"), function(xv) {
    m <- feols(as.formula(paste0("d_chp_sh ~ ", xv, " | PairID + Year")), data = b98, cluster = ~State1 + State2)
    tibble(check = "C_BorderPairs_CHP_Ind_Share", predictor = xv, beta = coef(m)[1], se = se(m)[1], p = pvalue(m)[1])
  }),
  # UtilityDereg -> CHP_Ind_Coal & CHP_Ind_Gas Lead-1 check
  {
    m_c <- feols(log_CHP_Ind_Coal ~ UtilityDereg + dereg_lead1 | State + Year, data = p98, cluster = ~State)
    m_g <- feols(log_CHP_Ind_Gas  ~ UtilityDereg + dereg_lead1 | State + Year, data = p98, cluster = ~State)
    m_cb <- feols(d_chp_coal ~ d_dereg | PairID + Year, data = b98, cluster = ~State1 + State2)
    m_gb <- feols(d_chp_gas  ~ d_dereg | PairID + Year, data = b98, cluster = ~State1 + State2)
    tibble(
      check = c("C_Dereg_CHPCoal_curr", "C_Dereg_CHPCoal_lead1", "C_Dereg_CHPCoal_BDR",
                "C_Dereg_CHPGas_curr", "C_Dereg_CHPGas_lead1", "C_Dereg_CHPGas_BDR"),
      predictor = "UtilityDereg",
      beta = c(coef(m_c)[1], coef(m_c)[2], coef(m_cb)[1], coef(m_g)[1], coef(m_g)[2], coef(m_gb)[1]),
      se   = c(se(m_c)[1], se(m_c)[2], se(m_cb)[1], se(m_g)[1], se(m_g)[2], se(m_gb)[1]),
      p    = c(pvalue(m_c)[1], pvalue(m_c)[2], pvalue(m_cb)[1], pvalue(m_g)[1], pvalue(m_g)[2], pvalue(m_gb)[1])
    )
  },
  # Angle D: IndCoal_Share_Ind Lead-1 & Border Pairs check (floor effect check!)
  {
    m_r <- feols(IndCoal_Share_Ind ~ RPS_binding + rps_lead1 | State + Year, data = p98, cluster = ~State)
    m_m <- feols(IndCoal_Share_Ind ~ Pol_MandateCount + mand_lead1 | State + Year, data = p98, cluster = ~State)
    m_rb <- feols(d_indcoal ~ d_rps | PairID + Year, data = b98, cluster = ~State1 + State2)
    m_mb <- feols(d_indcoal ~ d_mand | PairID + Year, data = b98, cluster = ~State1 + State2)
    tibble(
      check = c("D_IndCoal_RPS_curr", "D_IndCoal_RPS_lead1", "D_IndCoal_RPS_BDR",
                "D_IndCoal_Mand_curr", "D_IndCoal_Mand_lead1", "D_IndCoal_Mand_BDR"),
      predictor = c(rep("RPS_binding", 3), rep("Pol_MandateCount", 3)),
      beta = c(coef(m_r)[1], coef(m_r)[2], coef(m_rb)[1], coef(m_m)[1], coef(m_m)[2], coef(m_mb)[1]),
      se   = c(se(m_r)[1], se(m_r)[2], se(m_rb)[1], se(m_m)[1], se(m_m)[2], se(m_mb)[1]),
      p    = c(pvalue(m_r)[1], pvalue(m_r)[2], pvalue(m_rb)[1], pvalue(m_m)[1], pvalue(m_m)[2], pvalue(m_mb)[1])
    )
  }
)

write_csv(cd_verif, file.path(out_dir, "hunt12_angleCD_verification.csv"))
print(cd_verif %>% mutate(across(where(is.double), ~round(., 4))), n = 25)

# Quick check of WoodRes_Share_Res sign reversal (1970 vs 2000 top states)
cat("\nWoodRes_Share_Res Top 8 States in 1970 vs 2000:\n")
print(panel %>% filter(Year == 1970) %>% arrange(desc(WoodRes_Share_Res)) %>% select(State, CensusRegion, WoodRes_Share_Res, policy_updated) %>% head(8))
print(panel %>% filter(Year == 2000) %>% arrange(desc(WoodRes_Share_Res)) %>% select(State, CensusRegion, WoodRes_Share_Res, policy_updated) %>% head(8))
