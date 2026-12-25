# hunt13_05_stress_angleA_utilities.R
# Deep Stress-Testing of Angle A (Regulated Utility Rents, Partisan Control, Prices, Decoupling, EERS, RPS)
# STRICT DISCOVERY LOCK: 40 Discovery states, Year <= 2016 ONLY!
suppressPackageStartupMessages({
  library(data.table)
  library(fixest)
})
setFixest_notes(FALSE)

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
panel <- readRDS(file.path(base_dir, "awh/outputs/hunt13_disc_panel.rds"))
stopifnot(uniqueN(panel$State) == 40, max(panel$Year) <= 2016)

borders <- fread(file.path(base_dir, "awh/data_cache/state_borders.csv"))
disc_states <- unique(panel$State)
disc_borders <- borders[State1 %in% disc_states & State2 %in% disc_states]

# Add helper variables
setorder(panel, State, Year)
panel[, `:=`(
  ElecDecoup_any = as.numeric(ElecDecoup > 0),
  ElecDecoup_3 = as.numeric(ElecDecoup == 3),
  log_Util_CapSurplus_pc = ifelse(Util_CapSurplus_MUSD > 0, log((Util_CapSurplus_MUSD * 1e6) / (Pop_Thousands * 1000)), NA_real_),
  log_State_Comp_per_Job = log(State_Comp_per_Job),
  log_Price_Gas_Elec = ifelse(!is.na(Price_Gas_Elec) & Price_Gas_Elec > 0, log(Price_Gas_Elec), NA_real_),
  log_Price_Coal_Elec = ifelse(!is.na(Price_Coal_Elec) & Price_Coal_Elec > 0, log(Price_Coal_Elec), NA_real_),
  log_Gen_Total_pc = ifelse(!is.na(Gen_Total_MWh) & Gen_Total_MWh > 0, log(Gen_Total_MWh / Pop_Thousands), NA_real_),
  yr_ElecDecoup_any = ifelse(any(ElecDecoup > 0, na.rm=TRUE), min(Year[ElecDecoup > 0], na.rm=TRUE), 0L),
  yr_ElecDecoup_3 = ifelse(any(ElecDecoup == 3, na.rm=TRUE), min(Year[ElecDecoup == 3], na.rm=TRUE), 0L)
), by = State]

# Also check SAGDP1 state-level GOS share and Labor Share as placebos
panel[, `:=`(
  SAGDP1_LaborShare = SAGDP1_Comp / SAGDP1_CurrGDP,
  SAGDP1_GOSShare = SAGDP1_GOS / SAGDP1_CurrGDP
)]

bp1 <- merge(disc_borders[, .(PairID, State = State1)], panel, by = "State", allow.cartesian = TRUE)
bp2 <- merge(disc_borders[, .(PairID, State = State2)], panel, by = "State", allow.cartesian = TRUE)
bp_panel <- rbindlist(list(bp1, bp2))

extract_coef <- function(mod, term) {
  if (is.null(mod)) return(list(b = NA_real_, se = NA_real_, p = NA_real_, n = NA_integer_))
  ct <- coeftable(mod)
  if (!(term %in% rownames(ct))) return(list(b = NA_real_, se = NA_real_, p = NA_real_, n = nobs(mod)))
  list(b = ct[term, 1], se = ct[term, 2], p = ct[term, 4], n = nobs(mod))
}

# ==============================================================================
# 1. PARTISAN CONTROL (UnifiedDem / UnifiedRep vs SplitLegislature) -> UTILITY RENTS
# ==============================================================================
cat("=== 1. PARTISAN CONTROL (3-WAY: UnifiedDem & UnifiedRep vs SplitLeg) -> UTILITY OUTCOMES ===\n")
util_outs <- c("Util_Labor_Share", "log_Util_GDP_per_Job", "log_Util_Jobs_pc", "log_Util_Comp_per_Job",
               "log_Util_GDP_pc", "log_Util_CapSurplus_pc", "SAGDP1_LaborShare", "State_Labor_Share")

part_res <- list(); k <- 1
for (y in util_outs) {
  m_twfe <- feols(as.formula(paste0(y, " ~ UnifiedDem + UnifiedRep | State + Year")), data = panel, cluster = ~State)
  m_regyr <- feols(as.formula(paste0(y, " ~ UnifiedDem + UnifiedRep | State + CensusRegion^Year")), data = panel, cluster = ~State)
  m_trend <- feols(as.formula(paste0(y, " ~ UnifiedDem + UnifiedRep | State[Year] + Year")), data = panel, cluster = ~State)
  m_bp <- feols(as.formula(paste0(y, " ~ UnifiedDem + UnifiedRep | PairID^Year + State")), data = bp_panel, cluster = ~State + PairID)
  # Controlling for elec prices, state labor share, log real GDP pc, dereg, climate_irt
  m_ctrl <- feols(as.formula(paste0(y, " ~ UnifiedDem + UnifiedRep + log_Price_Elec_All + log_RealGDP_pc + Gen_Coal_Share + UtilityDereg + climate_irt | State + Year")),
                  data = panel, cluster = ~State)
  # Excluding NE (100% public power) and WA/TN
  m_noNE <- feols(as.formula(paste0(y, " ~ UnifiedDem + UnifiedRep | State + Year")), data = panel[State != "NE"], cluster = ~State)
  m_noPub <- feols(as.formula(paste0(y, " ~ UnifiedDem + UnifiedRep | State + Year")), data = panel[!(State %in% c("NE", "WA", "TN"))], cluster = ~State)
  
  for (trm in c("UnifiedDem", "UnifiedRep")) {
    r1 <- extract_coef(m_twfe, trm); r2 <- extract_coef(m_regyr, trm); r3 <- extract_coef(m_trend, trm)
    r4 <- extract_coef(m_bp, trm); r5 <- extract_coef(m_ctrl, trm); r6 <- extract_coef(m_noNE, trm); r7 <- extract_coef(m_noPub, trm)
    part_res[[k]] <- data.table(
      outcome = y, term = trm,
      b_twfe = r1$b, p_twfe = r1$p,
      b_regyr = r2$b, p_regyr = r2$p,
      b_trend = r3$b, p_trend = r3$p,
      b_bp = r4$b, p_bp = r4$p,
      b_ctrl = r5$b, p_ctrl = r5$p,
      b_noNE = r6$b, p_noNE = r6$p,
      b_noPub = r7$b, p_noPub = r7$p
    )
    k <- k + 1
  }
}
part_dt <- rbindlist(part_res)
fwrite(part_dt, file.path(base_dir, "awh/outputs/hunt13_05_partisan_utilities.csv"))
print(part_dt[, .(outcome, term,
                  b_twfe = round(b_twfe, 4), p_twfe = round(p_twfe, 4),
                  b_trend = round(b_trend, 4), p_trend = round(p_trend, 4),
                  b_bp = round(b_bp, 4), p_bp = round(p_bp, 4),
                  b_ctrl = round(b_ctrl, 4), p_ctrl = round(p_ctrl, 4),
                  b_noNE = round(b_noNE, 4), p_noNE = round(p_noNE, 4))])

# Check DYNAMIC EVENT STUDY (Distributed lag / LP-style) around FlipToUnifiedDem & FlipToUnifiedRep!
cat("\n=== 1B. DYNAMIC LEADS & LAGS OF UnifiedDem -> Util_Labor_Share & UnifiedRep -> log_Util_GDP_per_Job ===\n")
setorder(panel, State, Year)
panel[, `:=`(
  d_UDem = UnifiedDem - shift(UnifiedDem, 1),
  d_URep = UnifiedRep - shift(UnifiedRep, 1)
), by = State]

# Distributed lag of d_UDem (k = -3..+3) on Util_Labor_Share (equivalent to event study with multiple switches!)
for (k_i in -3:3) {
  nm <- ifelse(k_i < 0, paste0("dUD_m", abs(k_i)), paste0("dUD_p", k_i))
  panel[, (nm) := shift(d_UDem, k_i, type = "lag"), by = State]
  nm2 <- ifelse(k_i < 0, paste0("dUR_m", abs(k_i)), paste0("dUR_p", k_i))
  panel[, (nm2) := shift(d_URep, k_i, type = "lag"), by = State]
}
# Cumulative LP: Y_{t+h} - Y_{t-1} ~ d_UDem_t | Year (clean local projection for h = -3..+4)
lp_partisan <- function(dt, y, d_treat, label) {
  out <- list()
  for (h in c(-3, -2, 0, 1, 2, 3, 4)) {
    tmp <- copy(dt)
    setorder(tmp, State, Year)
    tmp[, y_base := shift(get(y), 1, type = "lag"), by = State]
    if (h >= 0) {
      tmp[, y_h := shift(get(y), h, type = "lead"), by = State]
    } else {
      tmp[, y_h := shift(get(y), abs(h), type = "lag"), by = State]
    }
    tmp[, dy := y_h - y_base]
    m <- feols(as.formula(paste0("dy ~ ", d_treat, " | Year")), data = tmp, cluster = ~State)
    r <- extract_coef(m, d_treat)
    out[[as.character(h)]] <- data.table(spec = label, h = h, n = r$n, b = r$b, se = r$se, p = r$p)
  }
  rbindlist(out)
}

lp_all <- rbindlist(list(
  lp_partisan(panel, "Util_Labor_Share", "d_UDem", "d_UDem -> Util_Labor_Share (All40)"),
  lp_partisan(panel[State != "NE"], "Util_Labor_Share", "d_UDem", "d_UDem -> Util_Labor_Share (NoNE)"),
  lp_partisan(panel, "log_Util_GDP_per_Job", "d_URep", "d_URep -> log_Util_GDP_per_Job (All40)"),
  lp_partisan(panel[State != "NE"], "log_Util_GDP_per_Job", "d_URep", "d_URep -> log_Util_GDP_per_Job (NoNE)"),
  lp_partisan(panel, "log_Util_Jobs_pc", "d_UDem", "d_UDem -> log_Util_Jobs_pc (All40)")
))
fwrite(lp_all, file.path(base_dir, "awh/outputs/hunt13_05_partisan_LP_eventstudy.csv"))
print(lp_all[, .(spec, h, n, b = round(b, 4), se = round(se, 4), p = round(p, 4))])

# LOSO for UnifiedDem -> Util_Labor_Share and UnifiedRep_lag1 -> log_Util_GDP_per_Job
run_loso <- function(dt, fml, term, label) {
  sts <- sort(unique(dt$State))
  res <- rbindlist(lapply(sts, function(s) {
    m <- feols(fml, data = dt[State != s], cluster = ~State)
    r <- extract_coef(m, term)
    data.table(spec = label, dropped = s, b = r$b, se = r$se, p = r$p)
  }))
  cat(sprintf("LOSO [%s]: b in [%.4f, %.4f], max_p=%.4f (drop %s), min_p=%.4f (drop %s)\n",
              label, min(res$b), max(res$b), max(res$p), res[which.max(p), dropped],
              min(res$p), res[which.min(p), dropped]))
  res
}

cat("\n=== 1C. LOSO CHECKS FOR PARTISAN UTILITY HITS ===\n")
loso_A <- rbindlist(list(
  run_loso(panel, Util_Labor_Share ~ UnifiedDem | State + Year, "UnifiedDem", "UDem->Util_LS (TWFE)"),
  run_loso(panel, Util_Labor_Share ~ UnifiedDem | State[Year] + Year, "UnifiedDem", "UDem->Util_LS (Trend)"),
  run_loso(panel, log_Util_GDP_per_Job ~ UnifiedRep_lag1 | State + Year, "UnifiedRep_lag1", "URepL1->Util_GDPJob (TWFE)"),
  run_loso(panel, log_Util_GDP_per_Job ~ UnifiedRep_lag1 | State[Year] + Year, "UnifiedRep_lag1", "URepL1->Util_GDPJob (Trend)")
))

# ==============================================================================
# 2. ELECTRICITY PRICES -> UTILITY CAPITAL SURPLUS vs WORKER PAY (RATE-BASE RENT CAPTURE!)
# Check with fuel price controls, generation volume controls, AND Regulated vs Deregulated interaction!
# ==============================================================================
cat("\n=== 2. ELECTRICITY PRICES -> UTILITY CAP SURPLUS vs WORKER PAY (WITH FUEL CONTROLS & DEREG INTERACTION) ===\n")
price_outs <- c("log_Util_CapSurplus_pc", "log_Util_GDP_pc", "log_Util_GDP_per_Job",
                "Util_Labor_Share", "log_Util_Comp_per_Job", "log_Util_Jobs_pc", "log_Util_Rel_Comp_per_Job")

price_res <- list(); k <- 1
for (y in price_outs) {
  m1 <- feols(as.formula(paste0(y, " ~ log_Price_Elec_All | State + Year")), data = panel, cluster = ~State)
  # Control for input fuel costs (Gas & Coal prices to electric sector), generation volume, weather, GDP
  m2 <- feols(as.formula(paste0(y, " ~ log_Price_Elec_All + log_Price_Gas_Elec + log_Price_Coal_Elec + log_Gen_Total_pc + CDD_z + HDD_z + log_RealGDP_pc | State + Year")),
              data = panel, cluster = ~State)
  m3 <- feols(as.formula(paste0(y, " ~ log_Price_Elec_All + log_Price_Gas_Elec + log_Price_Coal_Elec + log_Gen_Total_pc + log_RealGDP_pc | State[Year] + Year")),
              data = panel, cluster = ~State)
  m4 <- feols(as.formula(paste0(y, " ~ log_Price_Elec_All + log_Price_Gas_Elec + log_Price_Coal_Elec + log_Gen_Total_pc + log_RealGDP_pc | PairID^Year + State")),
              data = bp_panel, cluster = ~State + PairID)
  # Interaction with EverDeregulated (Regulated vs Deregulated!)
  m5 <- feols(as.formula(paste0(y, " ~ log_Price_Elec_All * EverDeregulated + log_Price_Gas_Elec + log_Price_Coal_Elec + log_Gen_Total_pc + log_RealGDP_pc | State + Year")),
              data = panel, cluster = ~State)
  # Excluding NE
  m6 <- feols(as.formula(paste0(y, " ~ log_Price_Elec_All + log_Price_Gas_Elec + log_Price_Coal_Elec + log_Gen_Total_pc + log_RealGDP_pc | State + Year")),
              data = panel[State != "NE"], cluster = ~State)
  
  r1 <- extract_coef(m1, "log_Price_Elec_All")
  r2 <- extract_coef(m2, "log_Price_Elec_All")
  r3 <- extract_coef(m3, "log_Price_Elec_All")
  r4 <- extract_coef(m4, "log_Price_Elec_All")
  r5_main <- extract_coef(m5, "log_Price_Elec_All")
  r5_int <- extract_coef(m5, "log_Price_Elec_All:EverDeregulated")
  r6 <- extract_coef(m6, "log_Price_Elec_All")
  
  price_res[[k]] <- data.table(
    outcome = y,
    b_twfe = r1$b, p_twfe = r1$p,
    b_fuelctrl = r2$b, se_fuelctrl = r2$se, p_fuelctrl = r2$p,
    b_trend_fc = r3$b, p_trend_fc = r3$p,
    b_bp_fc = r4$b, p_bp_fc = r4$p,
    b_reg_only = r5_main$b, p_reg_only = r5_main$p,
    b_dereg_diff = r5_int$b, p_dereg_diff = r5_int$p,
    b_noNE_fc = r6$b, p_noNE_fc = r6$p
  )
  k <- k + 1
}
price_dt <- rbindlist(price_res)
fwrite(price_dt, file.path(base_dir, "awh/outputs/hunt13_05_elecprice_utility_rents.csv"))
print(price_dt[, .(outcome,
                   b_fc = round(b_fuelctrl, 3), p_fc = round(p_fuelctrl, 4),
                   b_tr = round(b_trend_fc, 3), p_tr = round(p_trend_fc, 4),
                   b_bp = round(b_bp_fc, 3), p_bp = round(p_bp_fc, 4),
                   b_reg = round(b_reg_only, 3), b_dereg_d = round(b_dereg_diff, 3), p_dd = round(p_dereg_diff, 4))])

# Check First-Difference (annual change) of Price -> Utility Cap Surplus vs Comp (rules out slow trends completely!)
cat("\n=== 2B. FIRST-DIFFERENCE (ANNUAL DELTA) CHECK: d_log_Price_Elec -> d_Util ===\n")
setorder(panel, State, Year)
panel[, `:=`(
  d_log_Price_Elec_All = log_Price_Elec_All - shift(log_Price_Elec_All, 1),
  d_log_Price_Gas_Elec = log_Price_Gas_Elec - shift(log_Price_Gas_Elec, 1),
  d_log_Price_Coal_Elec = log_Price_Coal_Elec - shift(log_Price_Coal_Elec, 1),
  d_log_Gen_pc = log_Gen_Total_pc - shift(log_Gen_Total_pc, 1)
), by = State]

fd_res <- rbindlist(lapply(price_outs, function(y) {
  tmp <- copy(panel)
  setorder(tmp, State, Year)
  tmp[, dy := get(y) - shift(get(y), 1), by = State]
  m1 <- feols(dy ~ d_log_Price_Elec_All + d_log_Price_Gas_Elec + d_log_Price_Coal_Elec + d_log_Gen_pc | Year, data = tmp, cluster = ~State)
  r1 <- extract_coef(m1, "d_log_Price_Elec_All")
  # Also check lead of d_log_Price_Elec_All!
  tmp[, d_p_lead1 := shift(d_log_Price_Elec_All, 1, type = "lead"), by = State]
  m2 <- feols(dy ~ d_log_Price_Elec_All + d_p_lead1 + d_log_Price_Gas_Elec + d_log_Price_Coal_Elec + d_log_Gen_pc | Year, data = tmp, cluster = ~State)
  r2 <- extract_coef(m2, "d_log_Price_Elec_All")
  rl <- extract_coef(m2, "d_p_lead1")
  data.table(outcome = y, b_fd = round(r1$b, 4), se_fd = round(r1$se, 4), p_fd = round(r1$p, 5),
             b_fd_wL = round(r2$b, 4), p_fd_wL = round(r2$p, 5), b_lead1 = round(rl$b, 4), p_lead1 = round(rl$p, 4))
}))
print(fd_res)
fwrite(fd_res, file.path(base_dir, "awh/outputs/hunt13_05_elecprice_firstdiff.csv"))

# ==============================================================================
# 3. ELECTRIC DECOUPLING DENOMINATOR AUDIT & SUNAB EVENT STUDIES (Decoupling, EERS, RPS)
# ==============================================================================
cat("\n=== 3. DECOUPLING DENOMINATOR AUDIT: Util_Comp vs State_Comp vs Rel_Comp ===\n")
dec_outs <- c("log_Util_Rel_Comp_per_Job", "log_Util_Comp_per_Job", "log_State_Comp_per_Job",
              "Util_Labor_Share", "log_Util_GDP_per_Job", "log_Util_CapSurplus_pc")
dec_audit <- rbindlist(lapply(dec_outs, function(y) {
  m1 <- feols(as.formula(paste0(y, " ~ ElecDecoup_any | State + Year")), data = panel, cluster = ~State)
  m2 <- feols(as.formula(paste0(y, " ~ ElecDecoup_any | State + CensusRegion^Year")), data = panel, cluster = ~State)
  m3 <- feols(as.formula(paste0(y, " ~ ElecDecoup_any | State[Year] + Year")), data = panel, cluster = ~State)
  m4 <- feols(as.formula(paste0(y, " ~ ElecDecoup_any | PairID^Year + State")), data = bp_panel, cluster = ~State + PairID)
  r1 <- extract_coef(m1, "ElecDecoup_any"); r2 <- extract_coef(m2, "ElecDecoup_any")
  r3 <- extract_coef(m3, "ElecDecoup_any"); r4 <- extract_coef(m4, "ElecDecoup_any")
  data.table(outcome = y,
             b_twfe = round(r1$b, 4), p_twfe = round(r1$p, 4),
             b_regyr = round(r2$b, 4), p_regyr = round(r2$p, 4),
             b_trend = round(r3$b, 4), p_trend = round(r3$p, 4),
             b_bp = round(r4$b, 4), p_bp = round(r4$p, 4))
}))
print(dec_audit)
fwrite(dec_audit, file.path(base_dir, "awh/outputs/hunt13_05_decoupling_audit.csv"))

# Sun & Abraham staggered event studies (exclude always-treated yr==1998 for clean staggered DiD!)
run_sunab <- function(dt, y, cohort_col, label) {
  sub <- dt[get(cohort_col) == 0 | get(cohort_col) > 1998]
  # fixest sunab uses 10000 or Inf for never-treated
  sub[, coh := ifelse(get(cohort_col) == 0, 10000L, get(cohort_col))]
  m <- tryCatch(feols(as.formula(paste0(y, " ~ sunab(coh, Year, ref.p = -1) | State + Year")), data = sub, cluster = ~State),
                error = function(e) NULL)
  if (is.null(m)) return(NULL)
  att <- summary(m, agg = "att")$coeftable
  ct <- as.data.table(coeftable(m), keep.rownames = "term")
  ct[, rel_yr := suppressWarnings(as.integer(gsub("Year::", "", term)))]
  ct <- ct[rel_yr >= -4 & rel_yr <= 5]
  ct[, `:=`(spec = label, att_b = att[1,1], att_se = att[1,2], att_p = att[1,4])]
  setnames(ct, c("Estimate", "Std. Error", "t value", "Pr(>|t|)"), c("b", "se", "t", "p"))
  ct[, .(spec, rel_yr, b, se, p, att_b, att_se, att_p)]
}

cat("\n=== 3B. SUN & ABRAHAM EVENT STUDIES (Decoupling, EERS, RPS -> Utilities) ===\n")
sunab_A <- rbindlist(list(
  run_sunab(panel, "log_Util_Rel_Comp_per_Job", "yr_ElecDecoup_any", "ElecDecoup_any -> Rel_Comp"),
  run_sunab(panel, "log_Util_Comp_per_Job", "yr_ElecDecoup_any", "ElecDecoup_any -> Util_Comp"),
  run_sunab(panel, "log_State_Comp_per_Job", "yr_ElecDecoup_any", "ElecDecoup_any -> State_Comp"),
  run_sunab(panel, "Util_Labor_Share", "yr_ElecDecoup_any", "ElecDecoup_any -> Util_LS"),
  run_sunab(panel, "Util_Labor_Share", "yr_EERS", "EERS -> Util_LS"),
  run_sunab(panel, "log_Util_CapSurplus_pc", "yr_EERS", "EERS -> Util_CapSurplus"),
  run_sunab(panel, "Util_Labor_Share", "yr_RPS", "RPS -> Util_LS"),
  run_sunab(panel, "log_Util_CapSurplus_pc", "yr_RPS", "RPS -> Util_CapSurplus")
))
fwrite(sunab_A, file.path(base_dir, "awh/outputs/hunt13_05_sunab_utilities.csv"))
print(unique(sunab_A[, .(spec, att_b = round(att_b, 4), att_se = round(att_se, 4), att_p = round(att_p, 4))]))
cat("\nPre-trends (rel_yr = -4..-2) & post (0..4) for top sunab specs:\n")
print(sunab_A[spec %in% c("ElecDecoup_any -> Rel_Comp", "ElecDecoup_any -> State_Comp", "EERS -> Util_LS", "EERS -> Util_CapSurplus"),
              .(spec, rel_yr, b = round(b, 4), p = round(p, 3))], nrows = 45)

# Also run LOSO for ElecDecoup_any -> Rel_Comp and ElecPrice -> CapSurplus & Util_LS
loso_A2 <- rbindlist(list(
  run_loso(panel, log_Util_Rel_Comp_per_Job ~ ElecDecoup_any | State + Year, "ElecDecoup_any", "ElecDecoup->Rel_Comp"),
  run_loso(panel, log_Util_CapSurplus_pc ~ log_Price_Elec_All + log_Price_Gas_Elec + log_Price_Coal_Elec + log_Gen_Total_pc + log_RealGDP_pc | State + Year,
           "log_Price_Elec_All", "ElecPrice->CapSurplus (FC)"),
  run_loso(panel, Util_Labor_Share ~ log_Price_Elec_All + log_Price_Gas_Elec + log_Price_Coal_Elec + log_Gen_Total_pc + log_RealGDP_pc | State + Year,
           "log_Price_Elec_All", "ElecPrice->Util_LS (FC)")
))
fwrite(rbindlist(list(loso_A, loso_A2)), file.path(base_dir, "awh/outputs/hunt13_05_angleA_loso.csv"))
