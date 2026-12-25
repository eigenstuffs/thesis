#!/usr/bin/env Rscript
# ==============================================================================
# kill_x2_05_forensics_and_fixes.R
# Targeted Forensic Deep-Dives on 6 Crucial Reviewer 2 Questions:
#   1. Target 1 (X2a): sensemakr (RegPUC & BP59), exact SunAb & LP-DiD pre-trends,
#      EERS vs RPS simultaneous horse-race, BP59 LOSO/LORO/B=500 RI, and
#      Holdout A 5-state vs BP13_HA state-by-state forensic anatomy!
#   2. Target 2 (X2b): Why did d_comp_real jump in Holdout B (2017-2020)? COVID-2020 check!
#   3. Target 3B: ProfSci_sh -> Pol_MandateCount sensemakr + Holdout B variance + Mining horse-race.
#   4. Target 3C: RPS_bin SunAb -> EITE5_EMP (-6.27%, p=0.0005) — Pre-trend or Real?
# ==============================================================================
suppressPackageStartupMessages({
  library(data.table)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999, width = 160)
setFixest_notes(FALSE)
set.seed(20261225)

data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
out_dir   <- "awh/outputs"
panel     <- readRDS("awh/data_cache/kill_x2_full50_panel.rds")
borders   <- fread(file.path(data_root, "state_borders.csv"))

p20 <- copy(panel[Year >= 2000])
p20[, `:=`(
  coh_eers = fifelse(yr_EERS == 0 | eers_always, 10000L, yr_EERS),
  coh_rps  = fifelse(yr_RPS == 0  | rps_always,  10000L, yr_RPS)
)]
st_meta <- unique(p20[, .(State, CensusRegion, EverDeregulated, holdout_state, yr_EERS, eers_always, yr_RPS, rps_always)])
adj <- rbindlist(list(
  borders[, .(PairID, State = State1, Partner = State2)],
  borders[, .(PairID, State = State2, Partner = State1)]
))
bp_full <- merge(adj, panel, by = "State", allow.cartesian = TRUE)
bp_full <- merge(bp_full, st_meta[, .(Partner = State, PartnerDereg = EverDeregulated, PartnerHA = holdout_state,
                                      PartnerEERSAlways = eers_always, PartnerRPSAlways = rps_always, PartnerEERSYr = yr_EERS)],
                 by = "Partner", all.x = TRUE)
bp_full[, `:=`(
  pair_regime = fifelse(EverDeregulated == 0 & PartnerDereg == 0, "Both_Regulated",
                fifelse(EverDeregulated == 1 & PartnerDereg == 1, "Both_Deregulated", "Cross_Regime")),
  touches_HA  = (holdout_state | PartnerHA),
  coh_eers    = fifelse(yr_EERS == 0 | eers_always, 10000L, yr_EERS),
  coh_rps     = fifelse(yr_RPS == 0  | rps_always,  10000L, yr_RPS)
)]
bp20 <- bp_full[Year >= 2000]
p_clean  <- p20[eers_always == FALSE]
bp_clean <- bp20[eers_always == FALSE & PartnerEERSAlways == FALSE]

get_coef <- function(mod, term) {
  if (is.null(mod)) return(list(b = NA_real_, se = NA_real_, p = NA_real_))
  ct <- tryCatch(coeftable(mod), error = function(e) NULL)
  if (is.null(ct) || !(term %in% rownames(ct))) return(list(b = NA_real_, se = NA_real_, p = NA_real_))
  list(b = unname(ct[term, 1]), se = unname(ct[term, 2]), p = unname(ct[term, 4]))
}

# ==============================================================================
# 1. TARGET 1 (X2a) FORENSICS: PRE-TRENDS, EERS vs RPS HORSE RACE, BP59 LOSO/LORO/RI,
#    SENSEMAKR, AND HOLDOUT A 5-STATE vs BP13_HA ANATOMY
# ==============================================================================
cat("================================================================================\n")
cat("1A. EERS EVENT-STUDY PRE-TRENDS (Full50_Reg & BP59_BothReg: SunAb & LP-DiD)\n")
cat("================================================================================\n")
es <- fread(file.path(out_dir, "kill_x2_02_eers_event_studies.csv"))
print(es[outcome %in% c("log_Util_CapSurplus_Real_pc", "Util_Labor_Share") &
         spec %in% c("Full50_Reg", "BP59_BothReg") & h >= -4 & h <= 6,
         .(spec, out = ifelse(outcome == "Util_Labor_Share", "Util_LS", "CapSurp_Real"), method, h,
           b = round(b, 4), se = round(se, 4), p = round(p, 4))], nrows = 90)

cat("\n================================================================================\n")
cat("1B. SIMULTANEOUS HORSE-RACE: EERS vs RPS (Full50_Reg & BP59_BothReg, 2000-2020)\n")
cat("================================================================================\n")
hr_rows <- list(); k <- 1
for (sp_nm in c("Full50_Reg", "BP59_BothReg", "Full50_All", "BP107_All")) {
  dt_u <- switch(sp_nm,
                 "Full50_Reg"   = p_clean[EverDeregulated == 0],
                 "BP59_BothReg" = bp_clean[pair_regime == "Both_Regulated"],
                 "Full50_All"   = p_clean,
                 "BP107_All"    = bp_clean)
  fe_s <- if (grepl("^BP", sp_nm)) "PairID^State + PairID^Year" else "State + Year"
  cl_s <- if (grepl("^BP", sp_nm)) ~State + PairID else ~State
  for (y in c("log_Util_CapSurplus_Real_pc", "Util_Labor_Share")) {
    m_eers_only <- feols(as.formula(paste0(y, " ~ EERS_bin | ", fe_s)), data = dt_u, cluster = cl_s)
    m_rps_only  <- feols(as.formula(paste0(y, " ~ RPS_bin  | ", fe_s)), data = dt_u, cluster = cl_s)
    m_both_bin  <- feols(as.formula(paste0(y, " ~ EERS_bin + RPS_bin | ", fe_s)), data = dt_u, cluster = cl_s)
    m_both_sa   <- feols(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) + RPS_bin | ", fe_s)), data = dt_u, cluster = cl_s)
    m_rps_sa_e  <- feols(as.formula(paste0(y, " ~ sunab(coh_rps, Year, ref.p = -1) + EERS_bin | ", fe_s)), data = dt_u[rps_always == FALSE], cluster = cl_s)
    
    re0 <- get_coef(m_eers_only, "EERS_bin"); rr0 <- get_coef(m_rps_only, "RPS_bin")
    reb <- get_coef(m_both_bin, "EERS_bin");  rrb <- get_coef(m_both_bin, "RPS_bin")
    sa_e <- summary(m_both_sa, agg = "att")$coeftable
    sa_r <- summary(m_rps_sa_e, agg = "att")$coeftable
    hr_rows[[k]] <- data.table(
      sample = sp_nm, outcome = y,
      EERS_only_b = re0$b, EERS_only_p = re0$p,
      RPS_only_b  = rr0$b, RPS_only_p  = rr0$p,
      HORSE_EERS_b = reb$b, HORSE_EERS_p = reb$p,
      HORSE_RPS_b  = rrb$b, HORSE_RPS_p  = rrb$p,
      SunAb_EERS_ctrlRPS_b = sa_e[1,1], SunAb_EERS_ctrlRPS_p = sa_e[1,4],
      SunAb_RPS_ctrlEERS_b = sa_r[1,1], SunAb_RPS_ctrlEERS_p = sa_r[1,4]
    )
    k <- k + 1
  }
}
hr_dt <- rbindlist(hr_rows)
fwrite(hr_dt, file.path(out_dir, "kill_x2_05_eers_vs_rps_horserace.csv"))
print(hr_dt[, .(sample, out = ifelse(outcome == "Util_Labor_Share", "Util_LS", "CapSurp_Real"),
                E_only = round(EERS_only_b, 4), Ep = round(EERS_only_p, 4),
                R_only = round(RPS_only_b, 4),  Rp = round(RPS_only_p, 4),
                HR_E = round(HORSE_EERS_b, 4), HR_Ep = round(HORSE_EERS_p, 4),
                HR_R = round(HORSE_RPS_b, 4),  HR_Rp = round(HORSE_RPS_p, 4),
                SA_E_cR = round(SunAb_EERS_ctrlRPS_b, 4), SA_Ep = round(SunAb_EERS_ctrlRPS_p, 4),
                SA_R_cE = round(SunAb_RPS_ctrlEERS_b, 4), SA_Rp = round(SunAb_RPS_ctrlEERS_p, 4))])

cat("\n================================================================================\n")
cat("1C. BP59_BothReg DIAGNOSTICS: 30/30 LOSO, 4/4 LORO, B=500 STATE-BLOCK RI, SENSEMAKR\n")
cat("================================================================================\n")
bp59 <- bp_clean[pair_regime == "Both_Regulated"]
st_bp59 <- sort(unique(bp59$State))
rg_bp59 <- sort(unique(bp59$CensusRegion))

bp59_loso <- rbindlist(lapply(c("log_Util_CapSurplus_Real_pc", "Util_Labor_Share"), function(y) {
  l_st <- rbindlist(lapply(st_bp59, function(s) {
    m <- feols(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | PairID^State + PairID^Year")),
               data = bp59[State != s & Partner != s], cluster = ~State + PairID)
    a <- summary(m, agg = "att")$coeftable
    data.table(type = "BP59_LOSO_30", outcome = y, dropped = s, b = a[1,1], se = a[1,2], p = a[1,4])
  }))
  l_rg <- rbindlist(lapply(rg_bp59, function(rg) {
    m <- tryCatch(feols(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | PairID^State + PairID^Year")),
                        data = bp59[CensusRegion != rg], cluster = ~State + PairID), error = function(e) NULL)
    a <- if (!is.null(m)) summary(m, agg = "att")$coeftable else NULL
    data.table(type = "BP59_LORO", outcome = y, dropped = rg,
               b = if (!is.null(a)) a[1,1] else NA_real_,
               se = if (!is.null(a)) a[1,2] else NA_real_,
               p = if (!is.null(a)) a[1,4] else NA_real_)
  }))
  rbindlist(list(l_st, l_rg))
}))
fwrite(bp59_loso, file.path(out_dir, "kill_x2_05_bp59_loso_loro.csv"))
print(bp59_loso[, .(n = .N, n_p05 = sum(p < 0.05, na.rm=TRUE),
                    min_b = round(min(b, na.rm=TRUE), 4), max_b = round(max(b, na.rm=TRUE), 4),
                    max_p = round(max(p, na.rm=TRUE), 4), worst = dropped[which.max(p)]), by = .(type, outcome)])

# B=500 State-Block RI on BP59_BothReg (TWFE & SunAb)
B <- 500L
st_coh59 <- unique(bp59[, .(State, coh_eers)])
st_l59 <- st_coh59$State; coh_v59 <- st_coh59$coh_eers
bp59_ri <- rbindlist(lapply(c("log_Util_CapSurplus_Real_pc", "Util_Labor_Share"), function(y) {
  obs_tw <- get_coef(feols(as.formula(paste0(y, " ~ EERS_bin | PairID^State + PairID^Year")), data = bp59, cluster = ~State + PairID), "EERS_bin")$b
  obs_sa <- summary(feols(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | PairID^State + PairID^Year")), data = bp59, cluster = ~State + PairID), agg = "att")$coeftable[1,1]
  perm_tw <- numeric(B); perm_sa <- numeric(B)
  base_b <- bp59[, .(PairID, State, Year, yv = get(y))]
  for (b_i in seq_len(B)) {
    p_coh <- sample(coh_v59, length(coh_v59), replace = FALSE)
    mp <- data.table(State = st_l59, p_coh = p_coh)
    tmp <- merge(base_b, mp, by = "State")
    tmp[, p_bin := as.integer(p_coh < 10000L & Year >= p_coh)]
    perm_tw[b_i] <- unname(coef(feols(yv ~ p_bin | PairID^State + PairID^Year, data = tmp))["p_bin"])
    msa <- tryCatch(feols(yv ~ sunab(p_coh, Year, ref.p = -1) | PairID^State + PairID^Year, data = tmp), error = function(e) NULL)
    perm_sa[b_i] <- if (!is.null(msa)) summary(msa, agg = "att")$coeftable[1,1] else NA_real_
  }
  data.table(outcome = y, B = B,
             obs_bp59_sunab = obs_sa, ri_p_bp59_sunab = (1 + sum(abs(perm_sa) >= abs(obs_sa), na.rm=TRUE)) / (1 + sum(!is.na(perm_sa))),
             obs_bp59_twfe  = obs_tw, ri_p_bp59_twfe  = (1 + sum(abs(perm_tw) >= abs(obs_tw), na.rm=TRUE)) / (1 + sum(!is.na(perm_tw))))
}))
fwrite(bp59_ri, file.path(out_dir, "kill_x2_05_bp59_ri_B500.csv"))
print(bp59_ri)

# sensemakr for RegPUC Full 50 AND BP59_BothReg
sm_rows <- list(); k <- 1
for (y in c("log_Util_CapSurplus_Real_pc", "Util_Labor_Share")) {
  df_r <- as.data.frame(p_clean[EverDeregulated == 0 & !is.na(get(y)) & !is.na(EERS_bin) & !is.na(log_RealGDP_pc) & !is.na(log_Price_Gas_Elec_imp)])
  lm_r <- lm(as.formula(paste0(y, " ~ EERS_bin + log_RealGDP_pc + log_Price_Gas_Elec_imp + RPS_binding + factor(State) + factor(Year)")), data = df_r)
  sm_r <- sensemakr(model = lm_r, treatment = "EERS_bin", benchmark_covariates = c("log_RealGDP_pc", "log_Price_Gas_Elec_imp"), kd = 1:2)
  ss <- sm_r$sensitivity_stats
  sm_rows[[k]] <- data.table(sample = "RegPUC_32", outcome = y, est = ss$estimate, se = ss$se, t = ss$t_statistic,
                             r2yd_x = ss$r2yd.x, rv_q = ss$rv_q, rv_qa = ss$rv_qa); k <- k + 1
  
  # Pair-demeaned within-pair-year OLS for BP59 sensemakr!
  bp_d <- copy(bp59[!is.na(get(y)) & !is.na(EERS_bin) & !is.na(log_RealGDP_pc) & !is.na(log_Price_Gas_Elec_imp)])
  bp_d[, ps_id := paste0(PairID, "_", State)]
  bp_d[, py_id := paste0(PairID, "_", Year)]
  # Residualize all vars on PairID^State + PairID^Year via fixest::demean
  vars_d <- c(y, "EERS_bin", "log_RealGDP_pc", "log_Price_Gas_Elec_imp", "RPS_binding")
  dm <- demean(bp_d[, ..vars_d], bp_d[, .(ps_id, py_id)])
  lm_b <- lm(as.formula(paste0(y, " ~ EERS_bin + log_RealGDP_pc + log_Price_Gas_Elec_imp + RPS_binding - 1")), data = as.data.frame(dm))
  sm_b <- sensemakr(model = lm_b, treatment = "EERS_bin", benchmark_covariates = c("log_RealGDP_pc", "log_Price_Gas_Elec_imp"), kd = 1:2)
  ssb <- sm_b$sensitivity_stats
  sm_rows[[k]] <- data.table(sample = "BP59_BothReg_Demeaned", outcome = y, est = ssb$estimate, se = ssb$se, t = ssb$t_statistic,
                             r2yd_x = ssb$r2yd.x, rv_q = ssb$rv_q, rv_qa = ssb$rv_qa); k <- k + 1
}
sm_dt <- rbindlist(sm_rows)
fwrite(sm_dt, file.path(out_dir, "kill_x2_02_eers_sensemakr.csv"))
print(sm_dt)

cat("\n================================================================================\n")
cat("1D. HOLDOUT A ANATOMY: WHY DOES 5-ST HoldoutA_Reg = +0.034 WHILE BP13_HA = -0.228?\n")
cat("================================================================================\n")
# Inspect each of the 5 Holdout A Regulated states (AZ, HI, WI vs MS, SC) AND the 13 BP13_HA pairs!
ha_reg_st <- p_clean[holdout_state == TRUE & EverDeregulated == 0, .(
  yr_EERS = yr_EERS[1],
  cap_00_03 = round(mean(log_Util_CapSurplus_Real_pc[Year %in% 2000:2003], na.rm=TRUE), 3),
  cap_07_09 = round(mean(log_Util_CapSurplus_Real_pc[Year %in% 2007:2009], na.rm=TRUE), 3),
  cap_11_16 = round(mean(log_Util_CapSurplus_Real_pc[Year %in% 2011:2016], na.rm=TRUE), 3),
  cap_17_20 = round(mean(log_Util_CapSurplus_Real_pc[Year %in% 2017:2020], na.rm=TRUE), 3),
  d_cap_post = round(mean(log_Util_CapSurplus_Real_pc[Year %in% 2011:2020], na.rm=TRUE) - mean(log_Util_CapSurplus_Real_pc[Year %in% 2000:2009], na.rm=TRUE), 3),
  d_ls_post  = round(mean(Util_Labor_Share[Year %in% 2011:2020], na.rm=TRUE) - mean(Util_Labor_Share[Year %in% 2000:2009], na.rm=TRUE), 4)
), by = State]
print(ha_reg_st)
cat("\nExact 13 pairs in BP13_HA_00_20_BothReg:\n")
print(unique(bp_clean[touches_HA == TRUE & pair_regime == "Both_Regulated",
                      .(PairID, State, yr_EERS, HA = holdout_state, Partner, PartnerEERSYr, PartnerHA)])[State < Partner][order(PairID)])

# Check HoldoutA_Reg WITHOUT HI (4 mainland regulated states: AZ, WI vs MS, SC)!
m_noHI_sa <- feols(log_Util_CapSurplus_Real_pc ~ sunab(coh_eers, Year, ref.p = -1) | State + Year,
                   data = p_clean[holdout_state == TRUE & EverDeregulated == 0 & State != "HI"], cluster = ~State)
cat(sprintf("HoldoutA_Reg excl. HI (AZ, WI vs MS, SC): SunAb ATT = %.4f (p=%.4f)\n",
            summary(m_noHI_sa, agg="att")$coeftable[1,1], summary(m_noHI_sa, agg="att")$coeftable[1,4]))

# ==============================================================================
# 2. TARGET 2 (X2b) FORENSICS: WHY DID d_comp_real JUMP IN HOLDOUT B (2017-2020)?
# ==============================================================================
cat("\n================================================================================\n")
cat("2. TARGET 2 (X2b) FORENSICS: HOLDOUT B (2017-2019 vs 2020 COVID YEAR)\n")
cat("================================================================================\n")
setorder(panel, State, Year)
panel[, `:=`(
  d_p_real    = log_Price_Elec_All_Real - shift(log_Price_Elec_All_Real, 1),
  d_cap_real  = log_Util_CapSurplus_Real_pc - shift(log_Util_CapSurplus_Real_pc, 1),
  d_comp_real = log_Util_Comp_Real_per_Job - shift(log_Util_Comp_Real_per_Job, 1),
  d_jobs      = log_Util_Jobs_pc - shift(log_Util_Jobs_pc, 1),
  d_ls        = Util_Labor_Share - shift(Util_Labor_Share, 1),
  d_gas_real  = log_Price_Gas_Elec_Real_imp - shift(log_Price_Gas_Elec_Real_imp, 1),
  d_coal_real = log_Price_Coal_Elec_Real_imp - shift(log_Price_Coal_Elec_Real_imp, 1),
  d_gen       = log_Gen_Total_pc - shift(log_Gen_Total_pc, 1),
  d_rgdp      = log_RealGDP_pc - shift(log_RealGDP_pc, 1),
  d_cdd       = CDD_z - shift(CDD_z, 1),
  d_hdd       = HDD_z - shift(HDD_z, 1)
), by = State]
fd_ctrls <- "+ d_gas_real + NA_Gas_Elec + d_coal_real + NA_Coal_Elec + d_gen + d_cdd + d_hdd + d_rgdp"
for (yr_lbl in c("1999_2016", "2017_2019_NoCovid", "2020_Only", "2017_2020_All")) {
  sub <- switch(yr_lbl,
                "1999_2016"         = panel[Year <= 2016],
                "2017_2019_NoCovid" = panel[Year %in% 2017:2019],
                "2020_Only"         = panel[Year == 2020],
                "2017_2020_All"     = panel[Year >= 2017])
  mc <- get_coef(feols(as.formula(paste0("d_cap_real  ~ d_p_real ", fd_ctrls, " | Year")), data = sub, cluster = ~State), "d_p_real")
  mw <- get_coef(feols(as.formula(paste0("d_comp_real ~ d_p_real ", fd_ctrls, " | Year")), data = sub, cluster = ~State), "d_p_real")
  mj <- get_coef(feols(as.formula(paste0("d_jobs      ~ d_p_real ", fd_ctrls, " | Year")), data = sub, cluster = ~State), "d_p_real")
  ml <- get_coef(feols(as.formula(paste0("d_ls        ~ d_p_real ", fd_ctrls, " | Year")), data = sub, cluster = ~State), "d_p_real")
  cat(sprintf("%-18s: d_cap=%.3f (p=%.4f) | d_ls=%.3f (p=%.4f) | d_comp=%.3f (p=%.4f) | d_jobs=%.3f (p=%.4f)\n",
              yr_lbl, mc$b, mc$p, ml$b, ml$p, mw$b, mw$p, mj$b, mj$p))
}

# ==============================================================================
# 3. TARGET 3B FORENSICS: ProfSci_sh -> Pol_MandateCount (SENSEMAKR + HOLDOUT B VARIANCE)
# ==============================================================================
cat("\n================================================================================\n")
cat("3. TARGET 3B FORENSICS: ProfSci_sh -> Pol_MandateCount & Holdout B Variance\n")
cat("================================================================================\n")
panel[, d_mand := Pol_MandateCount - shift(Pol_MandateCount, 1), by = State]
cat("Mandate additions (d_mand != 0): 1999-2016 =", sum(panel[Year <= 2016, d_mand != 0], na.rm=TRUE),
    "| 2017-2020 =", sum(panel[Year >= 2017, d_mand != 0], na.rm=TRUE), "\n")
panel[, `:=`(
  ProfSci_sh_z = shift(GDPShare_ProfSciTech, 1) / sd(shift(GDPShare_ProfSciTech, 1), na.rm=TRUE),
  MiningTot_sh_z = shift(GDPShare_MiningTot, 1) / sd(shift(GDPShare_MiningTot, 1), na.rm=TRUE)
), by = State]
# Pooled SD correction!
panel[, `:=`(
  ProfSci_sh_l1 = shift(GDPShare_ProfSciTech, 1),
  MiningTot_sh_l1 = shift(GDPShare_MiningTot, 1)
), by = State]
panel[, `:=`(
  ProfSci_sh_z = ProfSci_sh_l1 / sd(ProfSci_sh_l1, na.rm = TRUE),
  MiningTot_sh_z = MiningTot_sh_l1 / sd(MiningTot_sh_l1, na.rm = TRUE)
)]
m_hr_pm <- feols(Pol_MandateCount ~ ProfSci_sh_z + MiningTot_sh_z + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | State + CensusRegion^Year, data = panel, cluster = ~State)
print(coeftable(m_hr_pm)[c("ProfSci_sh_z", "MiningTot_sh_z"), ])
df_ps <- as.data.frame(panel[!is.na(Pol_MandateCount) & !is.na(ProfSci_sh_z) & !is.na(UnifiedRep_lag1) & !is.na(Ideology_lag1) & !is.na(mass_econ_con_lag1) & !is.na(log_RealGDP_pc)])
lm_ps <- lm(Pol_MandateCount ~ ProfSci_sh_z + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 + log_RealGDP_pc + factor(State) + factor(Year), data = df_ps)
sm_ps <- sensemakr(model = lm_ps, treatment = "ProfSci_sh_z", benchmark_covariates = c("Ideology_lag1", "log_RealGDP_pc"), kd = 1:3)
print(sm_ps$sensitivity_stats)

# ==============================================================================
# 4. TARGET 3C FORENSICS: IS RPS_bin SunAb -> EITE5_EMP (-6.27%, p=0.0005) A PRE-TREND?!
# ==============================================================================
cat("\n================================================================================\n")
cat("4. TARGET 3C FORENSICS: RPS_bin -> EITE5_EMP & EITE5_GDP EVENT STUDY PRE-TRENDS\n")
cat("================================================================================\n")
eite_es_rows <- list(); k <- 1
for (sp_nm in c("Full48_State", "BP107_Full48")) {
  is_bp <- (sp_nm == "BP107_Full48")
  dt_u <- if (!is_bp) panel[rps_always == FALSE & !(State %in% c("AK", "HI"))] else bp_full[rps_always == FALSE & PartnerRPSAlways == FALSE]
  dt_u[, coh_rps := fifelse(yr_RPS == 0, 10000L, yr_RPS)]
  fe_s <- if (is_bp) "PairID^State + PairID^Year" else "State + Year"
  cl_s <- if (is_bp) ~State + PairID else ~State
  for (y in c("log_EMPpc_EITE5_strict", "log_RealGDPpc_EITE5_strict")) {
    m <- feols(as.formula(paste0(y, " ~ sunab(coh_rps, Year, ref.p = -1) | ", fe_s)), data = dt_u, cluster = cl_s)
    ct <- as.data.table(coeftable(m), keep.rownames = "term")
    ct[, h := suppressWarnings(as.integer(gsub("Year::", "", term)))]
    ct <- ct[!is.na(h) & h >= -6 & h <= 8]
    ct[, `:=`(spec = sp_nm, outcome = y)]
    setnames(ct, c("Estimate", "Std. Error", "Pr(>|t|)"), c("b", "se", "p"))
    eite_es_rows[[k]] <- ct[, .(spec, outcome, h, b, se, p)]; k <- k + 1
  }
}
eite_es <- rbindlist(eite_es_rows)
fwrite(eite_es, file.path(out_dir, "kill_x2_05_rps_eite5_pretrends.csv"))
print(eite_es[spec == "BP107_Full48" & h >= -5 & h <= 6, .(spec, out = ifelse(grepl("EMP", outcome), "EITE5_EMP", "EITE5_GDP"),
                                                           h, b_pct = round(100*b, 2), se_pct = round(100*se, 2), p = round(p, 4))], nrows = 30)

cat("\nDONE: kill_x2_05_forensics_and_fixes.R completed cleanly.\n")
