#!/usr/bin/env Rscript
# ==============================================================================
# RED-TEAM R4 — DEEP FORENSICS:
#   PART A: Final Kill-Stress Battery on W2a-1 (Regulated PUC EERS -> Ind Price)
#           - State-by-state & clean-pair audit of Regulated EERS switchers
#           - Hydro / Nuclear / Oil / Wind / RPS / Decoupling / State[Year] trends
#           - Regulated-only State Panel (TWFE, RegYr, BEAYr, SunAb, LP-DiD)
#           - Exact SunAb & LP-DiD on Res, Com, Ind, ResInd_Ratio in Both_Regulated
#           - Holdout A Regulated-only deep check + Formal Rambachan-Roth M_bar
#           - Why Deregulated states are ZERO / POSITIVE (mechanism check!)
#   PART B: Final Autopsy Confirmation on W2c (Joint leads+lags, Gas_Elec ctrl, NV/AK/CO)
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999, width = 160)
setFixest_notes(FALSE)
set.seed(20261225)

data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
out_dir   <- "awh/outputs"

extract_term <- function(mod, term, extra = list()) {
  if (is.null(mod)) return(tibble())
  ct <- tryCatch(coeftable(mod), error = function(e) NULL)
  if (is.null(ct) || !(term %in% rownames(ct))) return(tibble())
  out <- tibble(term = term, est = unname(ct[term,1]), se = unname(ct[term,2]),
                t = unname(ct[term,3]), p = unname(ct[term,4]), n = nobs(mod))
  for (nm in names(extra)) out[[nm]] <- extra[[nm]]
  out
}

raw <- readRDS(file.path(data_root, "master_panel_v2.rds"))
borders_all <- read.csv(file.path(data_root, "state_borders.csv"), stringsAsFactors = FALSE)

panel <- raw %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    log_Price_Elec_Ind   = log(Price_Elec_Ind),
    log_Price_Elec_Res   = log(Price_Elec_Res),
    log_Price_Elec_Com   = log(Price_Elec_Com),
    log_RGDPpc           = log(RealGDPPerCapita_2012USD),
    log_Price_Gas_Ind    = if_else(Price_Gas_Ind > 0, log(Price_Gas_Ind), NA_real_),
    log_Price_Gas_Elec   = if_else(Price_Gas_Elec > 0, log(Price_Gas_Elec), NA_real_),
    log_Price_Coal_Elec  = if_else(Price_Coal_Elec > 0, log(Price_Coal_Elec), NA_real_),
    Base_GasShare_98     = first(Gen_Gas_Share[Year == 1998]),
    Base_CoalShare_98    = first(Gen_Coal_Share[Year == 1998]),
    Base_HydroShare_98   = first(Gen_Hydro_Share[Year == 1998]),
    Base_NuclearShare_98 = first(Gen_Nuclear_Share[Year == 1998]),
    Base_OilShare_98     = first(100 * Gen_Oil_MWh[Year == 1998] / Gen_Total_MWh[Year == 1998]),
    Base_Mfg_Share       = first(GDP_Manufacturing_Share[Year == 1998]),
    EERS_bin             = if_else(is.na(EERS_target), NA_integer_, as.integer(EERS_target > 0)),
    EERS_bin_lag1        = lag(EERS_bin, 1),
    EERS_target_lag1     = lag(EERS_target, 1),
    pbf                  = environment_publicbenefit_funds_21,
    UnifiedAny           = case_when(is.na(SplitLegislature) ~ NA_integer_, TRUE ~ as.integer(SplitLegislature == 0L)),
    UnifiedAny_lag1      = lag(UnifiedAny, 1),
    UnifiedAny_lag2      = lag(UnifiedAny, 2),
    UnifiedAny_lead1     = lead(UnifiedAny, 1),
    UnifiedAny_lead2     = lead(UnifiedAny, 2)
  ) %>%
  ungroup() %>%
  group_by(Year) %>%
  mutate(
    NA_Gas_Elec             = as.integer(is.na(log_Price_Gas_Elec)),
    NA_Coal_Elec            = as.integer(is.na(log_Price_Coal_Elec)),
    log_Price_Gas_Elec_imp  = if_else(is.na(log_Price_Gas_Elec),  median(log_Price_Gas_Elec,  na.rm = TRUE), log_Price_Gas_Elec),
    log_Price_Coal_Elec_imp = if_else(is.na(log_Price_Coal_Elec), median(log_Price_Coal_Elec, na.rm = TRUE), log_Price_Coal_Elec)
  ) %>%
  ungroup() %>%
  mutate(
    Base_Gas_c     = Base_GasShare_98     - mean(Base_GasShare_98,     na.rm = TRUE),
    Base_Coal_c    = Base_CoalShare_98    - mean(Base_CoalShare_98,    na.rm = TRUE),
    Base_Hydro_c   = Base_HydroShare_98   - mean(Base_HydroShare_98,   na.rm = TRUE),
    Base_Nuclear_c = Base_NuclearShare_98 - mean(Base_NuclearShare_98, na.rm = TRUE),
    Base_Oil_c     = Base_OilShare_98     - mean(Base_OilShare_98,     na.rm = TRUE),
    Base_Mfg_c     = Base_Mfg_Share       - mean(Base_Mfg_Share,       na.rm = TRUE)
  )

eers_cohort <- panel %>%
  group_by(State) %>%
  summarise(
    eers_first_yr = if (any(EERS_bin == 1, na.rm = TRUE)) min(Year[EERS_bin == 1], na.rm = TRUE) else NA_integer_,
    eers_always   = !is.na(eers_first_yr) & eers_first_yr <= 2000L,
    .groups = "drop"
  ) %>%
  mutate(eers_sunab_yr = if_else(is.na(eers_first_yr) | eers_always, 10000L, eers_first_yr))

panel <- panel %>% left_join(eers_cohort, by = "State")
state_meta <- panel %>% distinct(State, CensusRegion, BEARegion, EverDeregulated, holdout_state)

adj <- bind_rows(
  borders_all %>% transmute(PairID, State = State1, Partner = State2),
  borders_all %>% transmute(PairID, State = State2, Partner = State1)
)
deg <- adj %>% count(State, name = "n_nbrs")
ps107 <- adj %>%
  left_join(deg, by = "State") %>%
  mutate(w_invdeg = 1 / n_nbrs) %>%
  inner_join(panel, by = "State", relationship = "many-to-many") %>%
  left_join(state_meta %>% rename(PartnerRegion = CensusRegion, PartnerDereg = EverDeregulated, PartnerHoldout = holdout_state),
            by = c("Partner" = "State")) %>%
  mutate(
    pair_regime = case_when(
      EverDeregulated == 0 & PartnerDereg == 0 ~ "Both_Regulated",
      EverDeregulated == 1 & PartnerDereg == 1 ~ "Both_Deregulated",
      TRUE ~ "Cross_Regime"
    ),
    pair_ha = as.integer(holdout_state | PartnerHoldout)
  )

ps_reg <- ps107 %>% filter(pair_regime == "Both_Regulated")
p_reg  <- panel %>% filter(EverDeregulated == 0)

# ==============================================================================
# PART A: DEEP KILL-STRESS ON W2a-1 (REGULATED PUC EERS -> IND PRICE)
# ==============================================================================
cat("================================================================================\n")
cat("PART A1: EVERY CLEAN REGULATED-TO-REGULATED BORDER PAIR (TREATED vs NEVER-EERS)\n")
cat("================================================================================\n")

reg_tr_st   <- eers_cohort %>% left_join(state_meta, by = "State") %>% filter(EverDeregulated == 0, !is.na(eers_first_yr), !eers_always)
reg_never   <- eers_cohort %>% left_join(state_meta, by = "State") %>% filter(EverDeregulated == 0, is.na(eers_first_yr)) %>% pull(State)

clean_reg_pairs <- adj %>%
  inner_join(reg_tr_st, by = "State") %>%
  filter(Partner %in% reg_never) %>%
  mutate(touches_ha = holdout_state | (Partner %in% unique(panel$State[panel$holdout_state])))

pair_did_reg <- clean_reg_pairs %>%
  pmap_dfr(function(PairID, State, Partner, eers_first_yr, touches_ha, ...) {
    d1 <- panel %>% filter(State == !!State)   %>% select(Year, i1 = log_Price_Elec_Ind, r1 = log_Price_Elec_Res, rat1 = log_Elec_ResInd_Ratio, w1 = Gen_WindSolar_Share)
    d2 <- panel %>% filter(State == !!Partner) %>% select(Year, i2 = log_Price_Elec_Ind, r2 = log_Price_Elec_Res, rat2 = log_Elec_ResInd_Ratio, w2 = Gen_WindSolar_Share)
    dd <- inner_join(d1, d2, by = "Year") %>%
      filter(Year >= eers_first_yr - 4, Year <= eers_first_yr + 5) %>%
      mutate(post = Year >= eers_first_yr, di = i1 - i2, dr = r1 - r2, drat = rat1 - rat2, dw = w1 - w2)
    tibble(
      PairID, Treated = State, Control = Partner, eers_yr = eers_first_yr, touches_ha,
      DiD_Ind = mean(dd$di[dd$post]) - mean(dd$di[!dd$post]),
      DiD_Res = mean(dd$dr[dd$post]) - mean(dd$dr[!dd$post]),
      DiD_ResInd = mean(dd$drat[dd$post]) - mean(dd$drat[!dd$post]),
      DiD_WindSolar_pp = mean(dd$dw[dd$post]) - mean(dd$dw[!dd$post])
    )
  }) %>%
  arrange(Treated, Control)

write_csv(pair_did_reg, file.path(out_dir, "redteam_r4_w2a1_clean_reg_pairs.csv"))
print(as.data.frame(pair_did_reg %>% mutate(across(starts_with("DiD_"), ~round(.x, 4)))), row.names = FALSE)
cat(sprintf("\nClean Regulated Pairs Summary (N=%d pairs across %d treated states): Ind<0 = %d/%d (%.1f%%), median=%.4f | ResInd>0 = %d/%d, median=%.4f\n",
            nrow(pair_did_reg), n_distinct(pair_did_reg$Treated),
            sum(pair_did_reg$DiD_Ind < 0), nrow(pair_did_reg), 100*mean(pair_did_reg$DiD_Ind < 0), median(pair_did_reg$DiD_Ind),
            sum(pair_did_reg$DiD_ResInd > 0), nrow(pair_did_reg), median(pair_did_reg$DiD_ResInd)))

cat("\n================================================================================\n")
cat("PART A2: BRUTAL ROBUSTNESS BATTERY INSIDE REGULATED PUC STATES (PAIRS & STATE PANEL)\n")
cat("================================================================================\n")

base_c  <- "UtilityDereg + log_RGDPpc + CDD_z + HDD_z"
fmix_c  <- "i(Year, Base_Gas_c) + i(Year, Base_Coal_c)"
allm_c  <- "i(Year, Base_Gas_c) + i(Year, Base_Coal_c) + i(Year, Base_Hydro_c) + i(Year, Base_Nuclear_c) + i(Year, Base_Oil_c)"
fuel_c  <- "log_Price_Gas_Ind + log_Price_Gas_Elec_imp + NA_Gas_Elec + log_Price_Coal_Elec_imp + NA_Coal_Elec"
pol_c   <- "RPS_binding + pbf + w4_electric_decoupling_21 + Gen_WindSolar_Share"

reg_stress <- bind_rows(
  # 59 Both_Regulated Border Pairs
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "| PairID^State + PairID^Year")),
                     data = ps_reg, weights = ~w_invdeg, cluster = ~State + PairID), "EERS_bin_lag1", list(sample="BothReg59", spec="1_Base")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "+", fmix_c, "| PairID^State + PairID^Year")),
                     data = ps_reg, weights = ~w_invdeg, cluster = ~State + PairID), "EERS_bin_lag1", list(sample="BothReg59", spec="2_GasCoalYr")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "+", allm_c, "| PairID^State + PairID^Year")),
                     data = ps_reg, weights = ~w_invdeg, cluster = ~State + PairID), "EERS_bin_lag1", list(sample="BothReg59", spec="3_All5GenMixYr_inclHydroNucOil")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "+", allm_c, "+", fuel_c, "+", pol_c, "| PairID^State + PairID^Year")),
                     data = ps_reg, weights = ~w_invdeg, cluster = ~State + PairID), "EERS_bin_lag1", list(sample="BothReg59", spec="4_KitchenSink_AllMix_FuelPr_RPS_Wind_Decoup")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "| PairID^State + PairID^Year + State[Year]")),
                     data = ps_reg, weights = ~w_invdeg, cluster = ~State + PairID), "EERS_bin_lag1", list(sample="BothReg59", spec="5_StateLinearTrends_Base")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "+", fmix_c, "+", fuel_c, "| PairID^State + PairID^Year + State[Year]")),
                     data = ps_reg, weights = ~w_invdeg, cluster = ~State + PairID), "EERS_bin_lag1", list(sample="BothReg59", spec="6_StateLinearTrends_GasCoal_FuelPr")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "+", fmix_c, "| PairID^State + PairID^Year")),
                     data = ps_reg %>% filter(State != "WA", Partner != "WA"), weights = ~w_invdeg, cluster = ~State + PairID), "EERS_bin_lag1", list(sample="BothReg_DropWA", spec="7_DropWA")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "+", fmix_c, "| PairID^State + PairID^Year")),
                     data = ps_reg %>% filter(!State %in% c("WA", "CA", "IN"), !Partner %in% c("WA", "CA", "IN")), weights = ~w_invdeg, cluster = ~State + PairID), "EERS_bin_lag1", list(sample="BothReg_DropWACAIN", spec="8_DropWA_CA_IN")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "+", fmix_c, "| PairID^State + PairID^Year")),
                     data = ps_reg %>% filter(!State %in% c("IA", "MN", "CO", "NM"), !Partner %in% c("IA", "MN", "CO", "NM")), weights = ~w_invdeg, cluster = ~State + PairID), "EERS_bin_lag1", list(sample="BothReg_DropWindBelt4", spec="9_DropWindBelt_IAMNCONM")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "+", fmix_c, "| PairID^State + PairID^Year")),
                     data = ps_reg %>% filter(pair_ha == 1), weights = ~w_invdeg, cluster = ~State + PairID), "EERS_bin_lag1", list(sample="HoldoutA_BothReg", spec="10_HoldoutA_BothReg_GasCoalYr")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "+", fmix_c, "+", fuel_c, "| PairID^State + PairID^Year")),
                     data = ps_reg %>% filter(pair_ha == 1), weights = ~w_invdeg, cluster = ~State + PairID), "EERS_bin_lag1", list(sample="HoldoutA_BothReg", spec="11_HoldoutA_BothReg_GasCoal_FuelPr")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "+", fmix_c, "| PairID^State + PairID^Year")),
                     data = ps_reg %>% filter(pair_ha == 0, Year <= 2016), weights = ~w_invdeg, cluster = ~State + PairID), "EERS_bin_lag1", list(sample="Disc_BothReg_98_16", spec="12_Disc_BothReg_GasCoalYr")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "+", fmix_c, "| PairID^State + PairID^Year")),
                     data = ps_reg, cluster = ~State + PairID), "EERS_bin_lag1", list(sample="BothReg59", spec="13_Unweighted_GasCoalYr")),

  # Regulated 33 State Panel (TWFE, CensusRegion^Year, BEARegion^Year, KitchenSink)
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "| State + CensusRegion^Year")),
                     data = p_reg, cluster = ~State), "EERS_bin_lag1", list(sample="State_Reg33", spec="14_CensusRegYr_Base")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "+", fmix_c, "+", fuel_c, "| State + CensusRegion^Year")),
                     data = p_reg, cluster = ~State), "EERS_bin_lag1", list(sample="State_Reg33", spec="15_CensusRegYr_GasCoal_FuelPr")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "+", allm_c, "+", fuel_c, "+", pol_c, "| State + CensusRegion^Year")),
                     data = p_reg, cluster = ~State), "EERS_bin_lag1", list(sample="State_Reg33", spec="16_CensusRegYr_KitchenSink")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "+", fmix_c, "| State + BEARegion^Year")),
                     data = p_reg, cluster = ~State), "EERS_bin_lag1", list(sample="State_Reg33", spec="17_BEARegYr_GasCoalYr")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "| State + Year")),
                     data = p_reg %>% filter(holdout_state), cluster = ~State), "EERS_bin_lag1", list(sample="HoldoutA_Reg5_State", spec="18_HoldoutA_Reg5_TWFE")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 +", base_c, "| State + Year")),
                     data = p_reg %>% filter(holdout_state, State != "HI"), cluster = ~State), "EERS_bin_lag1", list(sample="HoldoutA_Reg4_NoHI", spec="19_HoldoutA_Reg4_NoHI_TWFE")),

  # Intensive margin dose-response inside Regulated EERS == 1 ONLY!
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_target_lag1 +", base_c, "| State + Year")),
                     data = p_reg %>% filter(EERS_bin_lag1 == 1), cluster = ~State), "EERS_target_lag1", list(sample="Reg_EERS1_Only", spec="20_IntensiveMargin_Target_StateTWFE")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 + EERS_target_lag1 +", base_c, "+", fmix_c, "| PairID^State + PairID^Year")),
                     data = ps_reg, weights = ~w_invdeg, cluster = ~State + PairID), "EERS_target_lag1", list(sample="BothReg59_HorseRace", spec="21_Target_ConditionalOnBin")),
  extract_term(feols(as.formula(paste("log_Price_Elec_Ind ~ EERS_bin_lag1 + EERS_target_lag1 +", base_c, "+", fmix_c, "| PairID^State + PairID^Year")),
                     data = ps_reg, weights = ~w_invdeg, cluster = ~State + PairID), "EERS_bin_lag1", list(sample="BothReg59_HorseRace", spec="22_Bin_ConditionalOnTarget"))
)
write_csv(reg_stress, file.path(out_dir, "redteam_r4_w2a1_reg_stress.csv"))
print(as.data.frame(reg_stress %>% select(sample, spec, est, se, t, p, n) %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))), row.names = FALSE)

cat("\n================================================================================\n")
cat("PART A3: SUN-ABRAHAM EVENT STUDIES INSIDE Both_Regulated (IND, RES, COM, RES/IND)\n")
cat("         + Regulated State Panel (CensusRegion^Year) + sensemakr\n")
cat("================================================================================\n")

ps_reg_sa <- ps_reg %>% filter(Year >= 2000, !eers_always, Partner != "VT")
p_reg_sa  <- p_reg  %>% filter(Year >= 2000, !eers_always)

extract_sa <- function(mod, label, y) {
  ct <- coeftable(mod)
  att <- summary(mod, agg = "ATT")$coeftable
  ev <- grep("^Year::", rownames(ct), value = TRUE)
  bind_rows(
    tibble(label = label, y = y, horizon = as.integer(sub("^Year::", "", ev)),
           est = ct[ev,1], se = ct[ev,2], p = ct[ev,4], n = nobs(mod)) %>% filter(horizon >= -5 & horizon <= 6),
    tibble(label = label, y = y, horizon = 999L, est = att[1,1], se = att[1,2], p = att[1,4], n = nobs(mod))
  )
}

reg_sa_tbl <- bind_rows(
  extract_sa(feols(log_Price_Elec_Ind ~ sunab(eers_sunab_yr, Year, ref.p=-1) + UtilityDereg + log_RGDPpc + CDD_z + HDD_z + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year,
                   data = ps_reg_sa, weights = ~w_invdeg, cluster = ~State + PairID), "BothReg59_GasCoalYr", "log_Price_Elec_Ind"),
  extract_sa(feols(log_Price_Elec_Res ~ sunab(eers_sunab_yr, Year, ref.p=-1) + UtilityDereg + log_RGDPpc + CDD_z + HDD_z + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year,
                   data = ps_reg_sa, weights = ~w_invdeg, cluster = ~State + PairID), "BothReg59_GasCoalYr", "log_Price_Elec_Res"),
  extract_sa(feols(log_Price_Elec_Com ~ sunab(eers_sunab_yr, Year, ref.p=-1) + UtilityDereg + log_RGDPpc + CDD_z + HDD_z + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year,
                   data = ps_reg_sa, weights = ~w_invdeg, cluster = ~State + PairID), "BothReg59_GasCoalYr", "log_Price_Elec_Com"),
  extract_sa(feols(log_Elec_ResInd_Ratio ~ sunab(eers_sunab_yr, Year, ref.p=-1) + UtilityDereg + log_RGDPpc + CDD_z + HDD_z + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year,
                   data = ps_reg_sa, weights = ~w_invdeg, cluster = ~State + PairID), "BothReg59_GasCoalYr", "log_Elec_ResInd_Ratio"),
  extract_sa(feols(log_Price_Elec_Ind ~ sunab(eers_sunab_yr, Year, ref.p=-1) + UtilityDereg + log_RGDPpc + CDD_z + HDD_z + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | State + CensusRegion^Year,
                   data = p_reg_sa, cluster = ~State), "State_Reg33_CensusRegYr_GasCoalYr", "log_Price_Elec_Ind")
)
write_csv(reg_sa_tbl, file.path(out_dir, "redteam_r4_w2a1_bothreg_sunab_allsectors.csv"))
print(as.data.frame(reg_sa_tbl %>% mutate(across(c(est, se, p), ~round(.x, 4)))), row.names = FALSE)

# Formal sensemakr on Both_Regulated pair-differenced lm!
b_reg <- borders_all %>%
  left_join(state_meta %>% select(State1 = State, d1 = EverDeregulated), by = "State1") %>%
  left_join(state_meta %>% select(State2 = State, d2 = EverDeregulated), by = "State2") %>%
  filter(d1 == 0, d2 == 0)
vcols <- c("log_Price_Elec_Ind", "log_Elec_ResInd_Ratio", "EERS_bin_lag1", "log_RGDPpc", "CDD_z", "HDD_z",
           "log_Price_Gas_Ind", "log_Price_Gas_Elec_imp", "log_Price_Coal_Elec_imp", "Base_Gas_c", "Base_Coal_c")
pd_reg <- b_reg %>%
  inner_join(panel %>% select(State, Year, all_of(vcols)), by = c("State1" = "State"), relationship = "many-to-many") %>%
  inner_join(panel %>% select(State, Year, all_of(vcols)), by = c("State2" = "State", "Year" = "Year"), suffix = c("_1", "_2"))
for (v in vcols) pd_reg[[paste0("d_", v)]] <- pd_reg[[paste0(v, "_1")]] - pd_reg[[paste0(v, "_2")]]
m_sm_reg <- lm(d_log_Price_Elec_Ind ~ d_EERS_bin_lag1 + d_log_RGDPpc + d_CDD_z + d_HDD_z + d_log_Price_Gas_Ind + d_log_Price_Gas_Elec_imp + d_log_Price_Coal_Elec_imp + factor(Year):d_Base_Gas_c + factor(Year):d_Base_Coal_c + factor(PairID),
               data = pd_reg)
sm_reg <- sensemakr(m_sm_reg, treatment = "d_EERS_bin_lag1", benchmark_covariates = c("d_log_Price_Gas_Ind", "d_log_RGDPpc"), kd = 1)
cat("\nSensemakr on Both_Regulated 59 Pairs (Pair-Differenced with Gas/Coal x Year + Fuel Prices):\n")
print(sm_reg$sensitivity_stats)

# ==============================================================================
# PART B: FINAL AUTOPSY ON W2c (JOINT LEADS+LAGS, GAS_ELEC CONTROL, NV/AK/CO AUDIT)
# ==============================================================================
cat("\n================================================================================\n")
cat("PART B: W2c FINAL AUTOPSY (JOINT LEADS+LAGS, GAS_ELEC CONTROL, Q1 SWITCHERS)\n")
cat("================================================================================\n")

# 1. Joint Leads + Lags in Regulated 33!
m_jl_ind <- feols(log_Price_Elec_Ind ~ (UnifiedAny_lead2 + UnifiedAny_lead1 + UnifiedAny + UnifiedAny_lag1 + UnifiedAny_lag2) * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year,
                  data = p_reg, cluster = ~State)
m_jl_rat <- feols(log_Elec_ResInd_Ratio ~ (UnifiedAny_lead2 + UnifiedAny_lead1 + UnifiedAny + UnifiedAny_lag1 + UnifiedAny_lag2) * Base_Mfg_c + i(Year, Base_Mfg_c) | State + CensusRegion^Year,
                  data = p_reg, cluster = ~State)

jl_tbl <- bind_rows(
  as_tibble(coeftable(m_jl_ind), rownames = "term") %>% filter(grepl("Base_Mfg_c", term), grepl("UnifiedAny", term)) %>% mutate(y = "log_Price_Elec_Ind"),
  as_tibble(coeftable(m_jl_rat), rownames = "term") %>% filter(grepl("Base_Mfg_c", term), grepl("UnifiedAny", term)) %>% mutate(y = "log_Elec_ResInd_Ratio")
)
write_csv(jl_tbl, file.path(out_dir, "redteam_r4_w2c_joint_leads_lags.csv"))
cat("\nJoint Leads + Lags (Regulated 33, MfgYr + RegYr):\n")
print(as.data.frame(jl_tbl %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 2. Control directly for log_Price_Gas_Elec & log_Price_Gas_Ind in Regulated 33!
m_gas1 <- feols(log_Price_Elec_Ind ~ UnifiedAny_lag1 * Base_Mfg_c + log_Price_Gas_Elec_imp + NA_Gas_Elec + log_Price_Gas_Ind + log_Price_Coal_Elec_imp + NA_Coal_Elec + i(Year, Base_Mfg_c) | State + CensusRegion^Year,
                data = p_reg, cluster = ~State)
m_gas2 <- feols(log_Price_Elec_Ind ~ UnifiedAny_lag1 * Base_Mfg_c + log_Price_Gas_Elec_imp + NA_Gas_Elec + log_Price_Gas_Ind + i(Year, Base_Mfg_c) | State + CensusRegion^Year,
                data = p_reg %>% filter(!State %in% c("AK", "HI", "NV", "WY", "ND", "WV", "MT")), cluster = ~State)
cat(sprintf("\nReg33 + Fuel Prices:          b=%.4f (SE=%.4f, t=%.2f, p=%.4f)\n",
            coef(m_gas1)["UnifiedAny_lag1:Base_Mfg_c"], se(m_gas1)["UnifiedAny_lag1:Base_Mfg_c"],
            tstat(m_gas1)["UnifiedAny_lag1:Base_Mfg_c"], pvalue(m_gas1)["UnifiedAny_lag1:Base_Mfg_c"]))
cat(sprintf("Reg_DropExt7 + Fuel Prices:   b=%.4f (SE=%.4f, t=%.2f, p=%.4f)\n",
            coef(m_gas2)["UnifiedAny_lag1:Base_Mfg_c"], se(m_gas2)["UnifiedAny_lag1:Base_Mfg_c"],
            tstat(m_gas2)["UnifiedAny_lag1:Base_Mfg_c"], pvalue(m_gas2)["UnifiedAny_lag1:Base_Mfg_c"]))

# 3. Inspect NV, AK, CO (the ONLY 3 Q1 Regulated UnifiedAny switchers!)
cat("\nAudit of the 3 Q1 Low-Mfg Regulated Switchers (NV, AK, CO):\n")
q1_audit <- p_reg %>%
  filter(State %in% c("NV", "AK", "CO"), !is.na(UnifiedAny_lag1)) %>%
  group_by(State, Base_Mfg_Share, UnifiedAny_lag1) %>%
  summarise(
    n_yrs = n(),
    yrs   = paste(range(Year), collapse = "-"),
    mean_P_Ind  = round(mean(Price_Elec_Ind), 2),
    mean_P_Res  = round(mean(Price_Elec_Res), 2),
    mean_GasElc = round(mean(Price_Gas_Elec, na.rm = TRUE), 2),
    .groups = "drop"
  )
print(as.data.frame(q1_audit), row.names = FALSE)

cat("\nDEEP FORENSICS COMPLETE.\n")
