#!/usr/bin/env Rscript
# ==============================================================================
# kill_x2_04_target3_partisan_extractive_eite.R
# Hostile Reviewer 2 Kill-Tester X2 — TARGET 3 (X2c):
#   3A. UnifiedDem -> Util_Labor_Share (Partisan Utility Labor-Share)
#   3B. Extractive Boom (MiningTot, OilGasExt, MiningSupport) & ProfSciTech /
#       StateLocalGov -> Pol_MandateCount / climate_irt
#   3C. 5-Industry EITE Costless-Transition Formal TOST Equivalence Bounds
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

stopifnot(nrow(panel) == 1150L, uniqueN(panel$State) == 50L, nrow(borders) == 107L)

# Helper functions
get_coef <- function(mod, term) {
  if (is.null(mod)) return(list(b = NA_real_, se = NA_real_, p = NA_real_, n = NA_integer_))
  ct <- tryCatch(coeftable(mod), error = function(e) NULL)
  if (is.null(ct) || !(term %in% rownames(ct))) return(list(b = NA_real_, se = NA_real_, p = NA_real_, n = nobs(mod)))
  list(b = unname(ct[term, 1]), se = unname(ct[term, 2]), p = unname(ct[term, 4]), n = nobs(mod))
}

tost_stats <- function(b, se, df = 47) {
  t95 <- qt(0.95, df = max(df, 5))
  lo90 <- b - t95 * se
  hi90 <- b + t95 * se
  min_eq <- max(abs(lo90), abs(hi90))
  p_eq <- function(delta) {
    t_lo <- (b - (-delta)) / se
    t_hi <- (delta - b) / se
    max(pt(t_lo, df = max(df, 5), lower.tail = FALSE), pt(t_hi, df = max(df, 5), lower.tail = FALSE))
  }
  list(ci90_lo = lo90, ci90_hi = hi90, min_eq_margin = min_eq,
       p_tost_02 = p_eq(0.02), p_tost_03 = p_eq(0.03), p_tost_05 = p_eq(0.05), p_tost_10 = p_eq(0.10))
}

# Build lagged & standardized predictors (POOLED Full-50 SD so coefficients are strictly comparable across splits!)
setorder(panel, State, Year)
panel[, `:=`(
  d_UDem       = UnifiedDem - shift(UnifiedDem, 1),
  flip_in_UDem = as.integer((UnifiedDem - shift(UnifiedDem, 1)) == 1),
  flip_out_UDem= as.integer((UnifiedDem - shift(UnifiedDem, 1)) == -1),
  # Lagged structural predictors
  MiningTot_sh_l1    = shift(GDPShare_MiningTot, 1, type = "lag"),
  MiningTot_lvl_l1   = shift(log_RealGDPpc_MiningTot, 1, type = "lag"),
  OilGas_sh_l1       = shift(GDPShare_OilGasExt, 1, type = "lag"),
  OilGas_lvl_l1      = shift(log_RealGDPpc_OilGasExt, 1, type = "lag"),
  MiningSup_sh_l1    = shift(GDPShare_MiningSupport, 1, type = "lag"),
  MiningSup_lvl_l1   = shift(log_RealGDPpc_MiningSupport, 1, type = "lag"),
  MiningSup_emp_l1   = shift(EMPShare_MiningSupport, 1, type = "lag"),
  ProfSci_sh_l1      = shift(GDPShare_ProfSciTech, 1, type = "lag"),
  ProfSci_lvl_l1     = shift(log_RealGDPpc_ProfSciTech, 1, type = "lag"),
  ProfSci_emp_l1     = shift(EMPShare_ProfSciTech, 1, type = "lag"),
  SLGov_sh_l1        = shift(GDPShare_StateLocalGov, 1, type = "lag"),
  SLGov_lvl_l1       = shift(log_RealGDPpc_StateLocalGov, 1, type = "lag"),
  GovTot_sh_l1       = shift(GDPShare_GovTot, 1, type = "lag"),
  GovTot_lvl_l1      = shift(log_RealGDPpc_GovTot, 1, type = "lag"),
  # Lead1 & Lead2 (future X_{t+1}, X_{t+2}) for placebo tests
  MiningTot_sh_f1    = shift(GDPShare_MiningTot, 1, type = "lead"),
  MiningTot_sh_f2    = shift(GDPShare_MiningTot, 2, type = "lead"),
  OilGas_lvl_f1      = shift(log_RealGDPpc_OilGasExt, 1, type = "lead"),
  OilGas_lvl_f2      = shift(log_RealGDPpc_OilGasExt, 2, type = "lead"),
  OilGas_sh_f1       = shift(GDPShare_OilGasExt, 1, type = "lead"),
  OilGas_sh_f2       = shift(GDPShare_OilGasExt, 2, type = "lead"),
  MiningSup_sh_f1    = shift(GDPShare_MiningSupport, 1, type = "lead"),
  MiningSup_sh_f2    = shift(GDPShare_MiningSupport, 2, type = "lead"),
  MiningSup_emp_f1   = shift(EMPShare_MiningSupport, 1, type = "lead"),
  MiningSup_emp_f2   = shift(EMPShare_MiningSupport, 2, type = "lead"),
  ProfSci_sh_f1      = shift(GDPShare_ProfSciTech, 1, type = "lead"),
  ProfSci_sh_f2      = shift(GDPShare_ProfSciTech, 2, type = "lead"),
  ProfSci_lvl_f1     = shift(log_RealGDPpc_ProfSciTech, 1, type = "lead"),
  ProfSci_lvl_f2     = shift(log_RealGDPpc_ProfSciTech, 2, type = "lead"),
  SLGov_lvl_f1       = shift(log_RealGDPpc_StateLocalGov, 1, type = "lead"),
  SLGov_lvl_f2       = shift(log_RealGDPpc_StateLocalGov, 2, type = "lead"),
  SLGov_sh_f1        = shift(GDPShare_StateLocalGov, 1, type = "lead"),
  SLGov_sh_f2        = shift(GDPShare_StateLocalGov, 2, type = "lead"),
  # Policy lags for EITE5 TOST
  RPS_binding_l1     = shift(RPS_binding, 1, type = "lag"),
  climate_irt_l1     = shift(climate_irt, 1, type = "lag")
), by = State]

# Standardize structural predictors by FULL-50 pooled SD (and save exact SDs for reporting)
struct_cols <- c("MiningTot_sh", "MiningTot_lvl", "OilGas_sh", "OilGas_lvl",
                 "MiningSup_sh", "MiningSup_lvl", "MiningSup_emp",
                 "ProfSci_sh", "ProfSci_lvl", "ProfSci_emp",
                 "SLGov_sh", "SLGov_lvl", "GovTot_sh", "GovTot_lvl")
for (sc in struct_cols) {
  l1 <- paste0(sc, "_l1")
  sd_val <- sd(panel[[l1]], na.rm = TRUE)
  panel[, paste0(sc, "_z") := get(l1) / sd_val]
  f1 <- paste0(sc, "_f1"); f2 <- paste0(sc, "_f2")
  if (f1 %in% names(panel)) panel[, paste0(sc, "_f1_z") := get(f1) / sd_val]
  if (f2 %in% names(panel)) panel[, paste0(sc, "_f2_z") := get(f2) / sd_val]
}

# Standardize RPS_binding_l1 & climate_irt_l1 by Full-50 SD for +1 SD TOST interpretation!
sd_rps_l1 <- sd(panel$RPS_binding_l1, na.rm = TRUE)
sd_irt_l1 <- sd(panel$climate_irt_l1, na.rm = TRUE)
panel[, `:=`(
  RPS_binding_l1_z = RPS_binding_l1 / sd_rps_l1,
  climate_irt_l1_z = climate_irt_l1 / sd_irt_l1,
  coh_rps = fifelse(yr_RPS == 0 | rps_always, 10000L, yr_RPS)
)]
cat(sprintf("Full-50 SDs for EITE5 TOST: SD(RPS_binding_lag1) = %.4f, SD(climate_irt_lag1) = %.4f\n", sd_rps_l1, sd_irt_l1))

# Build 107 border-pair panel
st_meta <- unique(panel[, .(State, EverDeregulated, holdout_state, rps_always)])
adj <- rbindlist(list(
  borders[, .(PairID, State = State1, Partner = State2)],
  borders[, .(PairID, State = State2, Partner = State1)]
))
bp_panel <- merge(adj, panel, by = "State", allow.cartesian = TRUE)
bp_panel <- merge(bp_panel, st_meta[, .(Partner = State, PartnerDereg = EverDeregulated, PartnerHA = holdout_state, PartnerRPSAlways = rps_always)],
                  by = "Partner", all.x = TRUE)
bp_panel[, `:=`(
  pair_regime = fifelse(EverDeregulated == 0 & PartnerDereg == 0, "Both_Regulated",
                fifelse(EverDeregulated == 1 & PartnerDereg == 1, "Both_Deregulated", "Cross_Regime")),
  touches_HA  = (holdout_state | PartnerHA)
)]
setorder(bp_panel, PairID, State, Year)

# ==============================================================================
# TARGET 3A: UnifiedDem -> Util_Labor_Share (PARTISAN UTILITY LABOR-SHARE)
# ==============================================================================
cat("\n================================================================================\n")
cat("TARGET 3A (X2c-1): UnifiedDem -> Util_Labor_Share KILL-TESTS\n")
cat("================================================================================\n")

# Exclude NE (nonpartisan unicameral, UnifiedDem is NA)
p49  <- panel[State != "NE"]
bp99 <- bp_panel[State != "NE" & Partner != "NE"]

ud_splits <- list(
  list(nm = "Disc39_98_16",        dt = p49[holdout_state == FALSE & Year <= 2016], bp = FALSE),
  list(nm = "HoldoutA_10st_98_20", dt = p49[holdout_state == TRUE], bp = FALSE),
  list(nm = "HoldoutA_10st_98_16", dt = p49[holdout_state == TRUE & Year <= 2016], bp = FALSE),
  list(nm = "HoldoutB_17_20_All49",dt = p49[Year >= 2017], bp = FALSE),
  list(nm = "Full49_98_20",        dt = p49, bp = FALSE),
  list(nm = "Full49_98_20_NoWATN", dt = p49[!(State %in% c("WA", "TN"))], bp = FALSE),
  list(nm = "Full49_RegPUC",       dt = p49[EverDeregulated == 0], bp = FALSE),
  list(nm = "Full49_Dereg",        dt = p49[EverDeregulated == 1], bp = FALSE),
  list(nm = "HoldoutA_RegPUC",     dt = p49[holdout_state == TRUE & EverDeregulated == 0], bp = FALSE),
  list(nm = "HoldoutA_Dereg",      dt = p49[holdout_state == TRUE & EverDeregulated == 1], bp = FALSE),
  list(nm = "BP35_HA_98_20",       dt = bp99[touches_HA == TRUE], bp = TRUE),
  list(nm = "BP99_All_98_20",      dt = bp99, bp = TRUE),
  list(nm = "BP_BothReg_98_20",    dt = bp99[pair_regime == "Both_Regulated"], bp = TRUE),
  list(nm = "BP_BothDereg_98_20",  dt = bp99[pair_regime == "Both_Deregulated"], bp = TRUE)
)

ud_rows <- list(); k <- 1
for (sp in ud_splits) {
  if (!sp$bp) {
    m1 <- tryCatch(feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep | State + Year, data = sp$dt, cluster = ~State), error = function(e) NULL)
    m2 <- tryCatch(feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep | State + CensusRegion^Year, data = sp$dt, cluster = ~State), error = function(e) NULL)
    m3 <- tryCatch(feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep | State[Year] + Year, data = sp$dt, cluster = ~State), error = function(e) NULL)
    m4 <- tryCatch(feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep + log_Price_Elec_All_Real + log_Price_Gas_Elec_Real_imp + log_Price_Coal_Elec_Real_imp + log_RealGDP_pc + Gen_Coal_Share + UtilityDereg | State + Year, data = sp$dt, cluster = ~State), error = function(e) NULL)
    r1 <- get_coef(m1, "UnifiedDem"); r2 <- get_coef(m2, "UnifiedDem"); r3 <- get_coef(m3, "UnifiedDem"); r4 <- get_coef(m4, "UnifiedDem")
    r1_rep <- get_coef(m1, "UnifiedRep")
    ud_rows[[k]] <- data.table(
      split = sp$nm, n = r1$n, n_st = uniqueN(sp$dt$State),
      b_twfe = r1$b, se_twfe = r1$se, p_twfe = r1$p,
      b_regyr = r2$b, p_regyr = r2$p,
      b_trend = r3$b, se_trend = r3$se, p_trend = r3$p,
      b_ctrl = r4$b, se_ctrl = r4$se, p_ctrl = r4$p,
      b_URep_twfe = r1_rep$b, p_URep_twfe = r1_rep$p
    )
    k <- k + 1
  } else {
    m1 <- tryCatch(feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep | PairID^State + PairID^Year, data = sp$dt, cluster = ~State + PairID), error = function(e) NULL)
    m3 <- tryCatch(feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep | PairID^State + PairID^Year + State[Year], data = sp$dt, cluster = ~State + PairID), error = function(e) NULL)
    m4 <- tryCatch(feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep + log_Price_Elec_All_Real + log_Price_Gas_Elec_Real_imp + log_Price_Coal_Elec_Real_imp + log_RealGDP_pc | PairID^State + PairID^Year, data = sp$dt, cluster = ~State + PairID), error = function(e) NULL)
    r1 <- get_coef(m1, "UnifiedDem"); r3 <- get_coef(m3, "UnifiedDem"); r4 <- get_coef(m4, "UnifiedDem")
    r1_rep <- get_coef(m1, "UnifiedRep")
    ud_rows[[k]] <- data.table(
      split = sp$nm, n = r1$n, n_st = uniqueN(sp$dt$State),
      b_twfe = r1$b, se_twfe = r1$se, p_twfe = r1$p,
      b_regyr = NA_real_, p_regyr = NA_real_,
      b_trend = r3$b, se_trend = r3$se, p_trend = r3$p,
      b_ctrl = r4$b, se_ctrl = r4$se, p_ctrl = r4$p,
      b_URep_twfe = r1_rep$b, p_URep_twfe = r1_rep$p
    )
    k <- k + 1
  }
}
ud_dt <- rbindlist(ud_rows)
fwrite(ud_dt, file.path(out_dir, "kill_x2_04_udem_util_ls_splits.csv"))
print(ud_dt[, .(split, n, n_st, b_tw = round(b_twfe, 4), se_tw = round(se_twfe, 4), p_tw = round(p_twfe, 4),
                b_tr = round(b_trend, 4), p_tr = round(p_trend, 4),
                b_ct = round(b_ctrl, 4), p_ct = round(p_ctrl, 4),
                b_Rep = round(b_URep_twfe, 4), p_Rep = round(p_URep_twfe, 4))], nrows = 20)

# Formal Pooling Interactions for UnifiedDem -> Util_Labor_Share
p49[, `:=`(holdout_A = as.integer(holdout_state), holdout_B = as.integer(Year >= 2017))]
m_ud_ha <- feols(Util_Labor_Share ~ UnifiedDem * holdout_A + UnifiedRep * holdout_A | State + Year, data = p49, cluster = ~State)
m_ud_hb <- feols(Util_Labor_Share ~ UnifiedDem * holdout_B + UnifiedRep * holdout_B | State + Year, data = p49, cluster = ~State)
m_ud_rd <- feols(Util_Labor_Share ~ UnifiedDem * EverDeregulated + UnifiedRep * EverDeregulated | State + Year, data = p49, cluster = ~State)
cat(sprintf("Formal Pooling Tests (Full49): UDem*HoldoutA = %.4f (p=%.4f) | UDem*HoldoutB = %.4f (p=%.4f) | UDem*EverDereg = %.4f (p=%.4f)\n",
            coeftable(m_ud_ha)["UnifiedDem:holdout_A", 1], coeftable(m_ud_ha)["UnifiedDem:holdout_A", 4],
            coeftable(m_ud_hb)["UnifiedDem:holdout_B", 1], coeftable(m_ud_hb)["UnifiedDem:holdout_B", 4],
            coeftable(m_ud_rd)["UnifiedDem:EverDeregulated", 1], coeftable(m_ud_rd)["UnifiedDem:EverDeregulated", 4]))

# Symmetric Flip-In vs Flip-Out Clean-Control LP-DiD (h = -3..+4) on Full 49, Disc39, HoldoutA
cat("\n--- 3A-2. SYMMETRIC FLIP-IN vs FLIP-OUT CLEAN-CONTROL LP-DiD (Full 49 & Splits) ---\n")
lp_ud_rows <- list(); k <- 1
for (sp_nm in c("Full49_98_20", "Disc39_98_16", "HoldoutA_10st_98_20", "Full49_RegPUC", "Full49_Dereg")) {
  dt_u <- switch(sp_nm,
                 "Full49_98_20"        = copy(p49),
                 "Disc39_98_16"        = copy(p49[holdout_state == FALSE & Year <= 2016]),
                 "HoldoutA_10st_98_20" = copy(p49[holdout_state == TRUE]),
                 "Full49_RegPUC"       = copy(p49[EverDeregulated == 0]),
                 "Full49_Dereg"        = copy(p49[EverDeregulated == 1]))
  setorder(dt_u, State, Year)
  for (h in c(-3, -2, 0, 1, 2, 3, 4)) {
    tmp <- copy(dt_u)
    tmp[, y_m1 := shift(Util_Labor_Share, 1, type = "lag"), by = State]
    tmp[, y_h  := if (h >= 0) shift(Util_Labor_Share, h, type = "lead") else shift(Util_Labor_Share, abs(h), type = "lag"), by = State]
    tmp[, dy := y_h - y_m1]
    # Clean controls for Flip-IN: no switch at t..t+h (or keep standard joint Flip-IN + Flip-OUT in LP AND separate clean-control LP!)
    # 1. Joint LP (both Flip-IN and Flip-OUT)
    m_j <- tryCatch(feols(dy ~ flip_in_UDem + flip_out_UDem | Year, data = tmp, cluster = ~State), error = function(e) NULL)
    ri <- get_coef(m_j, "flip_in_UDem"); ro <- get_coef(m_j, "flip_out_UDem")
    # 2. Clean-control Flip-IN (compare flip_in_UDem==1 vs observations with UnifiedDem==0 throughout t-1..t+max(h,0))
    if (h >= 0) {
      tmp[, any_dem_win := Reduce(`+`, lapply(0:h, function(hh) shift(UnifiedDem, hh, type = "lead"))), by = State]
      tmp_in  <- tmp[flip_in_UDem == 1 | (shift(UnifiedDem, 1) == 0 & any_dem_win == 0)]
      tmp_out <- tmp[flip_out_UDem == 1 | (shift(UnifiedDem, 1) == 1 & any_dem_win == (h + 1))]
    } else {
      tmp_in  <- tmp[flip_in_UDem == 1 | (UnifiedDem == 0 & shift(UnifiedDem, 1) == 0)]
      tmp_out <- tmp[flip_out_UDem == 1 | (UnifiedDem == 1 & shift(UnifiedDem, 1) == 1)]
    }
    m_cin  <- tryCatch(feols(dy ~ flip_in_UDem  | Year, data = tmp_in,  cluster = ~State), error = function(e) NULL)
    m_cout <- tryCatch(feols(dy ~ flip_out_UDem | Year, data = tmp_out, cluster = ~State), error = function(e) NULL)
    rci <- get_coef(m_cin, "flip_in_UDem"); rco <- get_coef(m_cout, "flip_out_UDem")
    
    lp_ud_rows[[k]] <- data.table(
      split = sp_nm, h = h,
      n_in = sum(tmp$flip_in_UDem == 1 & !is.na(tmp$dy), na.rm = TRUE),
      n_out = sum(tmp$flip_out_UDem == 1 & !is.na(tmp$dy), na.rm = TRUE),
      b_in_joint = ri$b, se_in_joint = ri$se, p_in_joint = ri$p,
      b_out_joint = ro$b, se_out_joint = ro$se, p_out_joint = ro$p,
      b_in_clean = rci$b, se_in_clean = rci$se, p_in_clean = rci$p,
      b_out_clean = rco$b, se_out_clean = rco$se, p_out_clean = rco$p
    )
    k <- k + 1
  }
}
lp_ud_dt <- rbindlist(lp_ud_rows)
fwrite(lp_ud_dt, file.path(out_dir, "kill_x2_04_udem_flip_lpdid.csv"))
print(lp_ud_dt[split %in% c("Full49_98_20", "HoldoutA_10st_98_20"), .(
  split, h, n_in, n_out,
  in_j = round(b_in_joint, 4), p_inj = round(p_in_joint, 3),
  out_j = round(b_out_joint, 4), p_outj = round(p_out_joint, 3),
  in_c = round(b_in_clean, 4), p_inc = round(p_in_clean, 3),
  out_c = round(b_out_clean, 4), p_outc = round(p_out_clean, 3)
)], nrows = 20)

# All 12 BEA Sectors Placebo on Full 49 (TWFE, State[Year], BP99)
cat("\n--- 3A-3. ALL 12 BEA SECTORS PLACEBO (Full 49, 1998-2020) ---\n")
ls_12 <- c("Util_Labor_Share", "LaborShare_MfgTot", "LaborShare_MiningTot", "LaborShare_Construction",
           "LaborShare_FinanceIns", "LaborShare_ProfSciTech", "LaborShare_HealthCare", "LaborShare_TransWare",
           "LaborShare_Information", "LaborShare_Retail", "LaborShare_Wholesale", "SAGDP1_LaborShare")
ls_12 <- intersect(ls_12, names(p49))

sec12_dt <- rbindlist(lapply(ls_12, function(y) {
  r1 <- get_coef(feols(as.formula(paste0(y, " ~ UnifiedDem + UnifiedRep | State + Year")), data = p49, cluster = ~State), "UnifiedDem")
  r2 <- get_coef(feols(as.formula(paste0(y, " ~ UnifiedDem + UnifiedRep | State[Year] + Year")), data = p49, cluster = ~State), "UnifiedDem")
  r3 <- get_coef(feols(as.formula(paste0(y, " ~ UnifiedDem + UnifiedRep | PairID^State + PairID^Year")), data = bp99, cluster = ~State + PairID), "UnifiedDem")
  data.table(sector = y, n = r1$n, b_twfe = r1$b, se_twfe = r1$se, p_twfe = r1$p,
             b_trend = r2$b, p_trend = r2$p, b_bp99 = r3$b, p_bp99 = r3$p)
}))
fwrite(sec12_dt, file.path(out_dir, "kill_x2_04_udem_12sectors_placebo.csv"))
print(sec12_dt[, .(sector, b_twfe = round(b_twfe, 4), se = round(se_twfe, 4), p_twfe = round(p_twfe, 4),
                   b_trend = round(b_trend, 4), p_trend = round(p_trend, 4),
                   b_bp99 = round(b_bp99, 4), p_bp99 = round(p_bp99, 4))])

# 49/49 LOSO, 4/4 LORO, B=500 RI, sensemakr for UnifiedDem -> Util_Labor_Share (Full 49)
cat("\n--- 3A-4. DIAGNOSTICS: 49/49 LOSO, 4/4 LORO, B=500 RI, SENSEMAKR (Full 49) ---\n")
st49 <- sort(unique(p49$State))
rg4  <- sort(unique(p49$CensusRegion))
ud_loso <- rbindlist(c(
  lapply(st49, function(s) {
    r1 <- get_coef(feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep | State + Year, data = p49[State != s], cluster = ~State), "UnifiedDem")
    r2 <- get_coef(feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep | State[Year] + Year, data = p49[State != s], cluster = ~State), "UnifiedDem")
    data.table(type = "LOSO_49", dropped = s, b_twfe = r1$b, p_twfe = r1$p, b_trend = r2$b, p_trend = r2$p)
  }),
  lapply(rg4, function(rg) {
    r1 <- get_coef(feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep | State + Year, data = p49[CensusRegion != rg], cluster = ~State), "UnifiedDem")
    r2 <- get_coef(feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep | State[Year] + Year, data = p49[CensusRegion != rg], cluster = ~State), "UnifiedDem")
    data.table(type = "LORO_4", dropped = rg, b_twfe = r1$b, p_twfe = r1$p, b_trend = r2$b, p_trend = r2$p)
  })
))
fwrite(ud_loso, file.path(out_dir, "kill_x2_04_udem_loso_loro.csv"))
print(ud_loso[, .(n = .N, n_tw_p05 = sum(p_twfe < 0.05), min_b_tw = round(min(b_twfe), 4), max_b_tw = round(max(b_twfe), 4),
                  max_p_tw = round(max(p_twfe), 4), worst_tw = dropped[which.max(p_twfe)],
                  n_tr_p05 = sum(p_trend < 0.05), max_p_tr = round(max(p_trend), 4), worst_tr = dropped[which.max(p_trend)]), by = type])

# B=500 State-block RI for UnifiedDem -> Util_Labor_Share (permute whole state partisan trajectories!)
B <- 500L
ud_mat <- dcast(p49, Year ~ State, value.var = "UnifiedDem")
ur_mat <- dcast(p49, Year ~ State, value.var = "UnifiedRep")
obs_ud_tw <- get_coef(feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep | State + Year, data = p49, cluster = ~State), "UnifiedDem")$b
obs_ud_tr <- get_coef(feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep | State[Year] + Year, data = p49, cluster = ~State), "UnifiedDem")$b
perm_tw <- numeric(B); perm_tr <- numeric(B)
base_u  <- p49[, .(State, Year, Util_Labor_Share)]
for (b_i in seq_len(B)) {
  pst <- sample(st49, length(st49), replace = FALSE)
  m1 <- copy(ud_mat); setnames(m1, st49, pst)
  m2 <- copy(ur_mat); setnames(m2, st49, pst)
  l1 <- melt(m1, id.vars = "Year", variable.name = "State", value.name = "p_UD", variable.factor = FALSE)
  l2 <- melt(m2, id.vars = "Year", variable.name = "State", value.name = "p_UR", variable.factor = FALSE)
  tmp <- merge(base_u, l1, by = c("State", "Year"))
  tmp <- merge(tmp, l2, by = c("State", "Year"))
  perm_tw[b_i] <- unname(coef(feols(Util_Labor_Share ~ p_UD + p_UR | State + Year, data = tmp))["p_UD"])
  perm_tr[b_i] <- unname(coef(feols(Util_Labor_Share ~ p_UD + p_UR | State[Year] + Year, data = tmp))["p_UD"])
}
ri_ud_tw <- (1 + sum(abs(perm_tw) >= abs(obs_ud_tw))) / (1 + B)
ri_ud_tr <- (1 + sum(abs(perm_tr) >= abs(obs_ud_tr))) / (1 + B)

# sensemakr for UnifiedDem -> Util_Labor_Share (Full 49)
df_sm_u <- as.data.frame(p49[!is.na(Util_Labor_Share) & !is.na(UnifiedDem) & !is.na(UnifiedRep) & !is.na(log_Price_Elec_All_Real) & !is.na(log_RealGDP_pc)])
lm_u <- lm(Util_Labor_Share ~ UnifiedDem + UnifiedRep + log_Price_Elec_All_Real + log_RealGDP_pc + factor(State) + factor(Year), data = df_sm_u)
sm_u <- sensemakr(model = lm_u, treatment = "UnifiedDem", benchmark_covariates = c("log_Price_Elec_All_Real", "log_RealGDP_pc"), kd = 1:3)
ss_u <- sm_u$sensitivity_stats
ud_diag <- data.table(
  obs_twfe = obs_ud_tw, ri_p_twfe = ri_ud_tw,
  obs_trend = obs_ud_tr, ri_p_trend = ri_ud_tr,
  sm_est = ss_u$estimate, sm_se = ss_u$se, sm_t = ss_u$t_statistic,
  sm_r2yd_x = ss_u$r2yd.x, sm_rv_q = ss_u$rv_q, sm_rv_qa = ss_u$rv_qa
)
fwrite(ud_diag, file.path(out_dir, "kill_x2_04_udem_ri_sensemakr.csv"))
print(ud_diag)

# ==============================================================================
# TARGET 3B: EXTRACTIVE BOOM (MiningTot, OilGasExt, MiningSupport) & ProfSciTech /
#            StateLocalGov -> Pol_MandateCount & climate_irt
# ==============================================================================
cat("\n================================================================================\n")
cat("TARGET 3B (X2c-2): EXTRACTIVE BOOM & TECH / GOV -> CLIMATE POLICY KILL-TESTS\n")
cat("================================================================================\n")

pol_ctrls <- "+ UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 + log_RealGDP_pc"

cd_targets <- list(
  list(nm = "MiningTot_sh -> climate_irt",    y = "climate_irt",      x = "MiningTot_sh_z",   f1 = "MiningTot_sh_f1_z",  f2 = "MiningTot_sh_f2_z"),
  list(nm = "MiningTot_sh -> Mandates",       y = "Pol_MandateCount", x = "MiningTot_sh_z",   f1 = "MiningTot_sh_f1_z",  f2 = "MiningTot_sh_f2_z"),
  list(nm = "MiningTot_lvl -> Mandates",      y = "Pol_MandateCount", x = "MiningTot_lvl_z",  f1 = NA,                   f2 = NA),
  list(nm = "OilGas_lvl -> Mandates",         y = "Pol_MandateCount", x = "OilGas_lvl_z",     f1 = "OilGas_lvl_f1_z",    f2 = "OilGas_lvl_f2_z"),
  list(nm = "OilGas_lvl -> climate_irt",      y = "climate_irt",      x = "OilGas_lvl_z",     f1 = "OilGas_lvl_f1_z",    f2 = "OilGas_lvl_f2_z"),
  list(nm = "OilGas_sh -> climate_irt",       y = "climate_irt",      x = "OilGas_sh_z",      f1 = "OilGas_sh_f1_z",     f2 = "OilGas_sh_f2_z"),
  list(nm = "MiningSup_sh -> climate_irt",    y = "climate_irt",      x = "MiningSup_sh_z",   f1 = "MiningSup_sh_f1_z",  f2 = "MiningSup_sh_f2_z"),
  list(nm = "MiningSup_emp -> climate_irt",   y = "climate_irt",      x = "MiningSup_emp_z",  f1 = "MiningSup_emp_f1_z", f2 = "MiningSup_emp_f2_z"),
  list(nm = "MiningSup_emp -> Mandates",      y = "Pol_MandateCount", x = "MiningSup_emp_z",  f1 = "MiningSup_emp_f1_z", f2 = "MiningSup_emp_f2_z"),
  list(nm = "ProfSci_sh -> Mandates",         y = "Pol_MandateCount", x = "ProfSci_sh_z",     f1 = "ProfSci_sh_f1_z",    f2 = "ProfSci_sh_f2_z"),
  list(nm = "ProfSci_lvl -> Mandates",        y = "Pol_MandateCount", x = "ProfSci_lvl_z",    f1 = "ProfSci_lvl_f1_z",   f2 = "ProfSci_lvl_f2_z"),
  list(nm = "ProfSci_sh -> climate_irt",      y = "climate_irt",      x = "ProfSci_sh_z",     f1 = "ProfSci_sh_f1_z",    f2 = "ProfSci_sh_f2_z"),
  list(nm = "SLGov_lvl -> climate_irt",       y = "climate_irt",      x = "SLGov_lvl_z",      f1 = "SLGov_lvl_f1_z",     f2 = "SLGov_lvl_f2_z"),
  list(nm = "SLGov_sh -> climate_irt",        y = "climate_irt",      x = "SLGov_sh_z",       f1 = "SLGov_sh_f1_z",      f2 = "SLGov_sh_f2_z"),
  list(nm = "SLGov_lvl -> Mandates",          y = "Pol_MandateCount", x = "SLGov_lvl_z",      f1 = "SLGov_lvl_f1_z",     f2 = "SLGov_lvl_f2_z")
)

cd_splits <- list(
  list(nm = "Disc40_98_16",        dt = panel[holdout_state == FALSE & Year <= 2016], bp = FALSE),
  list(nm = "HoldoutA_10st_98_20", dt = panel[holdout_state == TRUE], bp = FALSE),
  list(nm = "HoldoutB_17_20_All50",dt = panel[Year >= 2017], bp = FALSE),
  list(nm = "Full50_98_20",        dt = panel, bp = FALSE),
  list(nm = "BP35_HA_98_20",       dt = bp_panel[touches_HA == TRUE], bp = TRUE),
  list(nm = "BP107_All_98_20",     dt = bp_panel, bp = TRUE)
)

cd_rows <- list(); k <- 1
for (tg in cd_targets) {
  for (sp in cd_splits) {
    if (!sp$bp) {
      m_raw  <- tryCatch(feols(as.formula(paste0(tg$y, " ~ ", tg$x, " | State + Year")), data = sp$dt, cluster = ~State), error = function(e) NULL)
      m_ctrl <- tryCatch(feols(as.formula(paste0(tg$y, " ~ ", tg$x, " ", pol_ctrls, " | State + Year")), data = sp$dt, cluster = ~State), error = function(e) NULL)
      m_reg  <- tryCatch(feols(as.formula(paste0(tg$y, " ~ ", tg$x, " ", pol_ctrls, " | State + CensusRegion^Year")), data = sp$dt, cluster = ~State), error = function(e) NULL)
      m_tr   <- tryCatch(feols(as.formula(paste0(tg$y, " ~ ", tg$x, " ", pol_ctrls, " | State[Year] + Year")), data = sp$dt, cluster = ~State), error = function(e) NULL)
      
      r_raw <- get_coef(m_raw, tg$x); r_ctrl <- get_coef(m_ctrl, tg$x)
      r_reg <- get_coef(m_reg, tg$x); r_tr   <- get_coef(m_tr, tg$x)
      
      # Lead-1 & Lead-2 placebos on Full50
      p_f1 <- NA_real_; p_f2 <- NA_real_; b_f1 <- NA_real_; b_f2 <- NA_real_
      if (sp$nm == "Full50_98_20" && !is.na(tg$f1)) {
        mf1 <- tryCatch(feols(as.formula(paste0(tg$y, " ~ ", tg$x, " + ", tg$f1, " ", pol_ctrls, " | State + Year")), data = sp$dt, cluster = ~State), error = function(e) NULL)
        mf2 <- tryCatch(feols(as.formula(paste0(tg$y, " ~ ", tg$x, " + ", tg$f2, " ", pol_ctrls, " | State + Year")), data = sp$dt, cluster = ~State), error = function(e) NULL)
        rf1 <- get_coef(mf1, tg$f1); rf2 <- get_coef(mf2, tg$f2)
        b_f1 <- rf1$b; p_f1 <- rf1$p; b_f2 <- rf2$b; p_f2 <- rf2$p
      }
      
      cd_rows[[k]] <- data.table(
        target = tg$nm, split = sp$nm, n = r_ctrl$n,
        b_raw = r_raw$b, p_raw = r_raw$p,
        b_ctrl = r_ctrl$b, se_ctrl = r_ctrl$se, p_ctrl = r_ctrl$p,
        b_regyr = r_reg$b, p_regyr = r_reg$p,
        b_trend = r_tr$b, p_trend = r_tr$p,
        b_lead1 = b_f1, p_lead1 = p_f1, b_lead2 = b_f2, p_lead2 = p_f2
      )
      k <- k + 1
    } else {
      m_raw  <- tryCatch(feols(as.formula(paste0(tg$y, " ~ ", tg$x, " | PairID^State + PairID^Year")), data = sp$dt, cluster = ~State + PairID), error = function(e) NULL)
      m_ctrl <- tryCatch(feols(as.formula(paste0(tg$y, " ~ ", tg$x, " ", pol_ctrls, " | PairID^State + PairID^Year")), data = sp$dt, cluster = ~State + PairID), error = function(e) NULL)
      m_tr   <- tryCatch(feols(as.formula(paste0(tg$y, " ~ ", tg$x, " ", pol_ctrls, " | PairID^State + PairID^Year + State[Year]")), data = sp$dt, cluster = ~State + PairID), error = function(e) NULL)
      r_raw <- get_coef(m_raw, tg$x); r_ctrl <- get_coef(m_ctrl, tg$x); r_tr <- get_coef(m_tr, tg$x)
      cd_rows[[k]] <- data.table(
        target = tg$nm, split = sp$nm, n = r_ctrl$n,
        b_raw = r_raw$b, p_raw = r_raw$p,
        b_ctrl = r_ctrl$b, se_ctrl = r_ctrl$se, p_ctrl = r_ctrl$p,
        b_regyr = NA_real_, p_regyr = NA_real_,
        b_trend = r_tr$b, p_trend = r_tr$p,
        b_lead1 = NA_real_, p_lead1 = NA_real_, b_lead2 = NA_real_, p_lead2 = NA_real_
      )
      k <- k + 1
    }
  }
}
cd_dt <- rbindlist(cd_rows)
fwrite(cd_dt, file.path(out_dir, "kill_x2_04_extractive_tech_gov_splits.csv"))

cat("\n--- 3B SUMMARY ACROSS SPLITS (With Controls: Partisanship + Opinion + RealGDP) ---\n")
print(cd_dt[, .(target, split, b_ctrl = round(b_ctrl, 3), p_ctrl = round(p_ctrl, 4),
                b_tr = round(b_trend, 3), p_tr = round(p_trend, 4),
                p_l1 = round(p_lead1, 3), p_l2 = round(p_lead2, 3))], nrows = 95)

# Diagnostics (50/50 LOSO, 4/4 LORO, B=500 RI) for the 6 main structural candidates on Full 50!
cat("\n--- 3B DIAGNOSTICS (Full 50: 50/50 LOSO, 4/4 LORO, B=500 State-Block RI) ---\n")
main_cd <- list(
  list(nm = "MiningTot_sh -> climate_irt",   y = "climate_irt",      x = "MiningTot_sh_z"),
  list(nm = "MiningTot_sh -> Mandates",      y = "Pol_MandateCount", x = "MiningTot_sh_z"),
  list(nm = "OilGas_lvl -> Mandates",        y = "Pol_MandateCount", x = "OilGas_lvl_z"),
  list(nm = "MiningSup_emp -> climate_irt",  y = "climate_irt",      x = "MiningSup_emp_z"),
  list(nm = "ProfSci_sh -> Mandates",        y = "Pol_MandateCount", x = "ProfSci_sh_z"),
  list(nm = "SLGov_lvl -> climate_irt",      y = "climate_irt",      x = "SLGov_lvl_z")
)

st50 <- sort(unique(panel$State))
cd_diag_rows <- list(); k <- 1
for (mc in main_cd) {
  fml_c <- as.formula(paste0(mc$y, " ~ ", mc$x, " ", pol_ctrls, " | State + Year"))
  fml_t <- as.formula(paste0(mc$y, " ~ ", mc$x, " ", pol_ctrls, " | State[Year] + Year"))
  obs_c <- get_coef(feols(fml_c, data = panel, cluster = ~State), mc$x)
  obs_t <- get_coef(feols(fml_t, data = panel, cluster = ~State), mc$x)
  
  loso_c <- sapply(st50, function(s) get_coef(tryCatch(feols(fml_c, data = panel[State != s], cluster = ~State), error = function(e) NULL), mc$x)$p)
  loro_c <- sapply(rg4,  function(r) get_coef(tryCatch(feols(fml_c, data = panel[CensusRegion != r], cluster = ~State), error = function(e) NULL), mc$x)$p)
  loso_t <- sapply(st50, function(s) get_coef(tryCatch(feols(fml_t, data = panel[State != s], cluster = ~State), error = function(e) NULL), mc$x)$p)
  
  # B=500 state-block RI (permute x time-series across states!)
  x_mat <- dcast(panel, Year ~ State, value.var = mc$x)
  base_cd <- panel[, c("State", "Year", mc$y, "UnifiedRep_lag1", "UnifiedDem_lag1", "Ideology_lag1",
                       "mass_econ_con_lag1", "mass_cult_con_lag1", "log_RealGDP_pc"), with = FALSE]
  perm_c <- numeric(B)
  for (b_i in seq_len(B)) {
    pst <- sample(st50, length(st50), replace = FALSE)
    xm <- copy(x_mat); setnames(xm, st50, pst)
    xl <- melt(xm, id.vars = "Year", variable.name = "State", value.name = "x_perm", variable.factor = FALSE)
    tmp <- merge(base_cd, xl, by = c("State", "Year"))
    m <- tryCatch(feols(as.formula(paste0(mc$y, " ~ x_perm ", pol_ctrls, " | State + Year")), data = tmp), error = function(e) NULL)
    perm_c[b_i] <- if (!is.null(m) && "x_perm" %in% names(coef(m))) unname(coef(m)["x_perm"]) else NA_real_
  }
  ri_p <- (1 + sum(abs(perm_c) >= abs(obs_c$b), na.rm = TRUE)) / (1 + sum(!is.na(perm_c)))
  
  cd_diag_rows[[k]] <- data.table(
    target = mc$nm,
    b_ctrl = obs_c$b, se_ctrl = obs_c$se, p_ctrl = obs_c$p,
    loso_n_p05 = sum(loso_c < 0.05, na.rm = TRUE), loso_max_p = max(loso_c, na.rm = TRUE), loso_worst = st50[which.max(loso_c)],
    loro_n_p05 = sum(loro_c < 0.05, na.rm = TRUE), loro_max_p = max(loro_c, na.rm = TRUE), loro_worst = rg4[which.max(loro_c)],
    b_trend = obs_t$b, p_trend = obs_t$p, loso_tr_max_p = max(loso_t, na.rm = TRUE),
    ri_p_ctrl = ri_p
  )
  k <- k + 1
}
cd_diag_dt <- rbindlist(cd_diag_rows)
fwrite(cd_diag_dt, file.path(out_dir, "kill_x2_04_extractive_tech_gov_diag.csv"))
print(cd_diag_dt[, .(target, b = round(b_ctrl, 3), p = round(p_ctrl, 4),
                     loso_p05 = loso_n_p05, loso_maxp = round(loso_max_p, 4), w = loso_worst,
                     loro_p05 = loro_n_p05, b_tr = round(b_trend, 3), p_tr = round(p_trend, 4),
                     ri_p = round(ri_p_ctrl, 4))])

# ==============================================================================
# TARGET 3C: 5-INDUSTRY EITE COSTLESS-TRANSITION FORMAL TOST EQUIVALENCE BOUNDS
# ==============================================================================
cat("\n================================================================================\n")
cat("TARGET 3C (X2c-3): 5-INDUSTRY EITE COSTLESS-TRANSITION FORMAL TOST BOUNDS\n")
cat("================================================================================\n")

# Samples: Full 50 (contiguous 48 for BP107 since AK/HI have no land borders!) AND No-ND (49 / 47 contiguous)
# Note: For BP107, AK & HI are automatically absent -> Full 48 contiguous states! No-ND = 47 contiguous states!
eite_samples <- list(
  list(nm = "Full50_StatePanel",     dt = panel,                          bp = FALSE),
  list(nm = "Full48_Contig_State",   dt = panel[!(State %in% c("AK","HI"))], bp = FALSE),
  list(nm = "NoND_47_Contig_State",  dt = panel[!(State %in% c("AK","HI","ND"))], bp = FALSE),
  list(nm = "BP107_Full48",          dt = bp_panel,                       bp = TRUE),
  list(nm = "BP104_NoND_Full47",     dt = bp_panel[State != "ND" & Partner != "ND"], bp = TRUE)
)

eite_outs <- c("log_RealGDPpc_EITE5_strict", "log_EMPpc_EITE5_strict",
               "log_RealGDPpc_EITE5_avail",  "log_RealGDPpc_MfgTot", "log_EMPpc_MfgTot")
eite_treats <- c("RPS_binding_l1_z", "climate_irt_l1_z")

tost_rows <- list(); k <- 1
for (sp in eite_samples) {
  for (y in eite_outs) {
    for (x in eite_treats) {
      if (!sp$bp) {
        specs <- list(
          list(sn = "TWFE",        fe = "State + Year",              cl = ~State),
          list(sn = "RegYr",       fe = "State + CensusRegion^Year", cl = ~State),
          list(sn = "State_Trend", fe = "State[Year] + Year",        cl = ~State)
        )
      } else {
        specs <- list(
          list(sn = "BP_PairYr",         fe = "PairID^State + PairID^Year",              cl = ~State + PairID),
          list(sn = "BP_PairYr_StTrend", fe = "PairID^State + PairID^Year + State[Year]",cl = ~State + PairID)
        )
      }
      for (sf in specs) {
        m <- tryCatch(feols(as.formula(paste0(y, " ~ ", x, " | ", sf$fe)), data = sp$dt, cluster = sf$cl), error = function(e) NULL)
        r <- get_coef(m, x)
        n_st <- uniqueN(sp$dt[!is.na(get(y)) & !is.na(get(x)), State])
        ts <- tost_stats(r$b, r$se, df = n_st - 1)
        tost_rows[[k]] <- data.table(
          sample = sp$nm, spec = sf$sn, outcome = y, treatment_1SD = x,
          n = r$n, n_states = n_st,
          b = r$b, se = r$se, p_null = r$p,
          ci90_lo = ts$ci90_lo, ci90_hi = ts$ci90_hi,
          tost_min_pct = round(100 * ts$min_eq_margin, 2),
          p_tost_2pct  = ts$p_tost_02,
          p_tost_3pct  = ts$p_tost_03,
          p_tost_5pct  = ts$p_tost_05,
          p_tost_10pct = ts$p_tost_10
        )
        k <- k + 1
      }
    }
  }
}

# Also add SunAb ATT for RPS binary adoption on EITE5 (Full 48 & No-ND, State & BP107)
for (sp_nm in c("Full48_State_SunAb", "NoND_State_SunAb", "BP107_Full48_SunAb", "BP104_NoND_SunAb")) {
  is_bp <- grepl("^BP", sp_nm)
  no_nd <- grepl("NoND", sp_nm)
  dt_u <- if (!is_bp) {
    d <- panel[rps_always == FALSE & !(State %in% c("AK", "HI"))]
    if (no_nd) d[State != "ND"] else d
  } else {
    d <- bp_panel[rps_always == FALSE & PartnerRPSAlways == FALSE]
    if (no_nd) d[State != "ND" & Partner != "ND"] else d
  }
  fe_s <- if (is_bp) "PairID^State + PairID^Year" else "State + Year"
  cl_s <- if (is_bp) ~State + PairID else ~State
  for (y in c("log_RealGDPpc_EITE5_strict", "log_EMPpc_EITE5_strict")) {
    m <- tryCatch(feols(as.formula(paste0(y, " ~ sunab(coh_rps, Year, ref.p = -1) | ", fe_s)), data = dt_u, cluster = cl_s), error = function(e) NULL)
    att <- if (!is.null(m)) summary(m, agg = "att")$coeftable else NULL
    b <- if (!is.null(att)) att[1, 1] else NA_real_
    se <- if (!is.null(att)) att[1, 2] else NA_real_
    p <- if (!is.null(att)) att[1, 4] else NA_real_
    n_st <- uniqueN(dt_u[!is.na(get(y)), State])
    ts <- tost_stats(b, se, df = n_st - 1)
    tost_rows[[k]] <- data.table(
      sample = sp_nm, spec = "SunAb_ATT", outcome = y, treatment_1SD = "RPS_bin_SunAb",
      n = if (!is.null(m)) nobs(m) else NA_integer_, n_states = n_st,
      b = b, se = se, p_null = p,
      ci90_lo = ts$ci90_lo, ci90_hi = ts$ci90_hi,
      tost_min_pct = round(100 * ts$min_eq_margin, 2),
      p_tost_2pct = ts$p_tost_02, p_tost_3pct = ts$p_tost_03, p_tost_5pct = ts$p_tost_05, p_tost_10pct = ts$p_tost_10
    )
    k <- k + 1
  }
}

tost_dt <- rbindlist(tost_rows)
fwrite(tost_dt, file.path(out_dir, "kill_x2_04_eite5_tost_bounds.csv"))

cat("\n--- 3C CORE EITE5 STRICT TOST BOUNDS (per +1 SD of RPS_binding_lag1 & climate_irt_lag1) ---\n")
print(tost_dt[outcome %in% c("log_RealGDPpc_EITE5_strict", "log_EMPpc_EITE5_strict") &
              sample %in% c("Full48_Contig_State", "NoND_47_Contig_State", "BP107_Full48", "BP104_NoND_Full47",
                            "Full48_State_SunAb", "NoND_State_SunAb", "BP107_Full48_SunAb", "BP104_NoND_SunAb"), .(
  sample, spec, out = ifelse(grepl("GDP", outcome), "EITE5_GDP", "EITE5_EMP"),
  treat = gsub("_l1_z|_SunAb", "", treatment_1SD), n_st = n_states,
  b_pct = round(100 * b, 2), se_pct = round(100 * se, 2), p_null = round(p_null, 4),
  ci90_pct = sprintf("[%.2f%%, %.2f%%]", 100 * ci90_lo, 100 * ci90_hi),
  min_TOST = paste0("+-", tost_min_pct, "%"),
  p_T5 = round(p_tost_5pct, 4)
)], nrows = 50)

cat("\nDONE: kill_x2_04_target3_partisan_extractive_eite.R completed cleanly.\n")
