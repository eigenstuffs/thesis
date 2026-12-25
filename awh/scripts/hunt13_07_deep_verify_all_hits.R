# hunt13_07_deep_verify_all_hits.R
# Deep Mechanism & Stress-Test Verification of ALL Top Candidates (Strictly 40 Discovery States, Year <= 2016!)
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
stopifnot(nrow(disc_borders) == 72)

safe_log <- function(x) ifelse(!is.na(x) & x > 0, log(x), NA_real_)
setorder(panel, State, Year)

# Derived variables (NO by=State when computing pooled SDs!)
panel[, `:=`(
  ElecDecoup_any = as.numeric(ElecDecoup > 0),
  ElecDecoup_3 = as.numeric(ElecDecoup == 3),
  log_Util_CapSurplus_pc = safe_log((Util_CapSurplus_MUSD * 1e6) / (Pop_Thousands * 1000)),
  log_Util_CapSurplus_Real_pc = safe_log(((Util_CapSurplus_MUSD / Deflator) * 1e6) / (Pop_Thousands * 1000)),
  log_Price_Elec_All_Real = safe_log(Price_Elec_All / Deflator),
  log_Price_Gas_Elec = safe_log(Price_Gas_Elec),
  log_Price_Coal_Elec = safe_log(Price_Coal_Elec),
  log_Gen_Total_pc = safe_log(Gen_Total_MWh / Pop_Thousands),
  log_ElecRetailCons_pc = safe_log(ElecRetailCons_BBtu / Pop_Thousands),
  log_State_Comp_per_Job = safe_log(State_Comp_per_Job),
  SAGDP1_LaborShare = SAGDP1_Comp / SAGDP1_CurrGDP,
  log_RealGDPpc_GovTot = safe_log(((GDP_GovTot / Deflator) * 1e6) / (Pop_Thousands * 1000)),
  log_RealGDPpc_StateLocalGov = safe_log(((GDP_StateLocalGov / Deflator) * 1e6) / (Pop_Thousands * 1000)),
  log_RealGDPpc_FedCiv = safe_log(((GDP_FedCiv / Deflator) * 1e6) / (Pop_Thousands * 1000))
)]

# Clean lagged variables by State FIRST, then divide by POOLED SD!
panel[, `:=`(
  RailSh_l1 = shift(GDPShare_RailTrans, 1, type="lag"),
  RailGDP_l1 = shift(log_RealGDPpc_RailTrans, 1, type="lag"),
  MiningTot_l1 = shift(GDPShare_MiningTot, 1, type="lag"),
  OilGas_l1 = shift(GDPShare_OilGasExt, 1, type="lag"),
  OilGasGDP_l1 = shift(log_RealGDPpc_OilGasExt, 1, type="lag"),
  DrilSh_l1 = shift(GDPShare_MiningSupport, 1, type="lag"),
  DrilEMP_l1 = shift(EMPShare_MiningSupport, 1, type="lag"),
  GovSh_l1 = shift(GDPShare_GovTot, 1, type="lag"),
  GovGDP_l1 = shift(log_RealGDPpc_GovTot, 1, type="lag"),
  SLGovGDP_l1 = shift(log_RealGDPpc_StateLocalGov, 1, type="lag"),
  FedCivGDP_l1 = shift(log_RealGDPpc_FedCiv, 1, type="lag"),
  ProfSh_l1 = shift(GDPShare_ProfSciTech, 1, type="lag"),
  ProfEMP_l1 = shift(EMPShare_ProfSciTech, 1, type="lag"),
  TruckPay_l1 = shift(log_CompPerJob_TruckTrans, 1, type="lag"),
  CoalPay_l1 = shift(log_CompPerJob_MiningExOG, 1, type="lag"),
  CoalEMP_l1 = shift(log_EMPpc_MiningExOG, 1, type="lag"),
  StatePay_l1 = shift(log_State_Comp_per_Job, 1, type="lag"),
  RealGDP_l1 = shift(log_RealGDP_pc, 1, type="lag")
), by = State]

# Pooled SD scaling!
scale_pool <- function(x) x / sd(x, na.rm = TRUE)
for (col in c("RailSh_l1", "RailGDP_l1", "MiningTot_l1", "OilGas_l1", "OilGasGDP_l1",
              "DrilSh_l1", "DrilEMP_l1", "GovSh_l1", "GovGDP_l1", "SLGovGDP_l1", "FedCivGDP_l1",
              "ProfSh_l1", "ProfEMP_l1", "TruckPay_l1", "CoalPay_l1", "CoalEMP_l1")) {
  panel[, paste0(col, "_z") := scale_pool(get(col))]
}

# Build border-pair panel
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
# DEEP CHECK 1: EERS -> UTILITY CAPITAL SURPLUS (-12.5%) & UTILITY LABOR SHARE (+2.3 pp)
# ==============================================================================
cat("======================================================================\n")
cat("DEEP CHECK 1: EERS -> UTILITY CAPITAL SURPLUS & UTILITY LABOR SHARE\n")
cat("======================================================================\n")
cat("Checking exact years of x_eers non-NA:", range(panel[!is.na(x_eers), Year]), "\n")
cat("States with yr_EERS == 2000 (always treated in 2000-2016):", paste(panel[Year==2016 & yr_EERS==2000, State], collapse=", "), "\n")
cat("Switching EERS states (yr_EERS > 2000):", paste(panel[Year==2016 & yr_EERS>2000, paste0(State,"(",yr_EERS,")")], collapse=", "), "\n")

# Restrict cleanly to non-always-treated EERS sample (exclude TX, VT which are already 1 in 2000!)
eers_sub <- copy(panel[yr_EERS == 0 | yr_EERS > 2000])
eers_sub[, coh_eers := ifelse(yr_EERS == 0, 10000L, yr_EERS)]
eers_bp <- copy(bp_panel[yr_EERS == 0 | yr_EERS > 2000])
eers_bp[, coh_eers := ifelse(yr_EERS == 0, 10000L, yr_EERS)]

# 1A. Full Channel Decomposition under Sun & Abraham (TWFE, RegYr, BorderPairs, Controls, NoNE)
eers_outs <- c("log_Util_CapSurplus_pc", "log_Util_CapSurplus_Real_pc", "log_Util_GDP_pc", "log_Util_GDP_per_Job",
               "Util_Labor_Share", "log_Util_Comp_per_Job", "log_Util_Jobs_pc",
               "log_ElecRetailCons_pc", "log_Price_Elec_All", "SAGDP1_LaborShare")

get_sunab_att <- function(fml, dt, cl) {
  m <- tryCatch(feols(fml, data = dt, cluster = cl), error = function(e) NULL)
  if (is.null(m)) return(list(b = NA_real_, se = NA_real_, p = NA_real_))
  a <- summary(m, agg = "att")$coeftable
  list(b = a[1,1], se = a[1,2], p = a[1,4])
}

eers_table <- rbindlist(lapply(eers_outs, function(y) {
  a_twfe <- get_sunab_att(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + Year")), eers_sub, ~State)
  a_reg  <- get_sunab_att(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + CensusRegion^Year")), eers_sub, ~State)
  a_ctrl <- get_sunab_att(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) + log_Price_Elec_All + log_RealGDP_pc + UnifiedDem + UnifiedRep + RPS_bin | State + Year")), eers_sub, ~State)
  a_bp   <- get_sunab_att(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | PairID^Year + State")), eers_bp, ~State + PairID)
  a_noNE <- get_sunab_att(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + Year")), eers_sub[State != "NE"], ~State)
  a_all40 <- get_sunab_att(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + Year")),
                           panel[, .(State, Year, coh_eers = ifelse(yr_EERS == 0, 10000L, yr_EERS), yval = get(y))][, setnames(.SD, "yval", y)], ~State)
  data.table(
    outcome = y,
    att_twfe = round(a_twfe$b, 4), p_twfe = round(a_twfe$p, 4),
    att_regyr = round(a_reg$b, 4), p_regyr = round(a_reg$p, 4),
    att_ctrl = round(a_ctrl$b, 4), p_ctrl = round(a_ctrl$p, 4),
    att_bp = round(a_bp$b, 4), p_bp = round(a_bp$p, 4),
    att_noNE = round(a_noNE$b, 4), p_noNE = round(a_noNE$p, 4)
  )
}))
print(eers_table)
fwrite(eers_table, file.path(base_dir, "awh/outputs/hunt13_07_eers_utility_channels.csv"))

# 1B. Print full event-study coefficients (rel_yr = -5..+6) for Util_CapSurplus_pc & Util_Labor_Share (excluding TX, VT!)
cat("\n=== 1B. CLEAN SUNAB EVENT STUDY (EXCL. ALWAYS-TREATED TX, VT): EERS -> CapSurplus & LaborShare ===\n")
es_list <- list()
for (y in c("log_Util_CapSurplus_pc", "Util_Labor_Share", "log_ElecRetailCons_pc")) {
  for (sp in c("TWFE", "RegYr", "BorderPairs")) {
    m <- if (sp == "TWFE") feols(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + Year")), data = eers_sub, cluster = ~State)
    else if (sp == "RegYr") feols(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + CensusRegion^Year")), data = eers_sub, cluster = ~State)
    else feols(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | PairID^Year + State")), data = eers_bp, cluster = ~State + PairID)
    ct <- as.data.table(coeftable(m), keep.rownames = "term")
    ct[, rel_yr := suppressWarnings(as.integer(gsub("Year::", "", term)))]
    ct <- ct[rel_yr >= -5 & rel_yr <= 6]
    setnames(ct, c("Estimate", "Std. Error", "t value", "Pr(>|t|)"), c("b", "se", "t", "p"))
    ct[, `:=`(outcome = y, spec = sp)]
    es_list[[paste(y, sp)]] <- ct[, .(outcome, spec, rel_yr, b, se, p)]
  }
}
es_eers <- rbindlist(es_list)
fwrite(es_eers, file.path(base_dir, "awh/outputs/hunt13_07_eers_sunab_eventstudy.csv"))
print(es_eers[spec %in% c("TWFE", "BorderPairs") & outcome %in% c("log_Util_CapSurplus_pc", "Util_Labor_Share"),
              .(outcome, spec, rel_yr, b = round(b, 4), se = round(se, 4), p = round(p, 4))], nrows = 50)

# 1C. LOSO on EERS sunab ATT (all 38 non-always-treated states!)
cat("\n=== 1C. LOSO ON EERS SUNAB ATT (38 STATES, EXCL TX/VT) ===\n")
eers_loso <- rbindlist(lapply(c("log_Util_CapSurplus_pc", "Util_Labor_Share"), function(y) {
  sts <- sort(unique(eers_sub$State))
  res <- rbindlist(lapply(sts, function(s) {
    a <- get_sunab_att(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + Year")), eers_sub[State != s], ~State)
    data.table(outcome = y, dropped = s, att_b = a$b, att_se = a$se, att_p = a$p)
  }))
  cat(sprintf("LOSO EERS sunab [%s]: ATT in [%.4f, %.4f], max_p=%.4f (drop %s), min_p=%.4f (drop %s)\n",
              y, min(res$att_b), max(res$att_b), max(res$att_p), res[which.max(att_p), dropped],
              min(res$att_p), res[which.min(att_p), dropped]))
  res
}))
fwrite(eers_loso, file.path(base_dir, "awh/outputs/hunt13_07_eers_sunab_loso.csv"))

# 1D. MECHANISM TEST: Does Electric Decoupling or Deregulation moderate EERS -> Util_CapSurplus & Util_Labor_Share?!
cat("\n=== 1D. MECHANISM TEST: EERS x ELECTRIC DECOUPLING & EERS x DEREGULATION ===\n")
# Check EERS adopters WITH full decoupling (ElecDecoup==3 by adoption or any decoupling) vs WITHOUT!
eers_sub[, ever_full_decoup := as.numeric(any(ElecDecoup == 3)), by = State]
eers_sub[, decoup_at_adopt := as.numeric(any(ElecDecoup > 0 & Year <= yr_EERS)), by = State]
cat("EERS adopters by decoupling status:\n")
print(eers_sub[Year == 2016 & yr_EERS > 2000, .(State, yr_EERS, ever_full_decoup, decoup_at_adopt, EverDeregulated)][order(yr_EERS)])

for (y in c("log_Util_CapSurplus_pc", "Util_Labor_Share")) {
  m_int1 <- feols(as.formula(paste0(y, " ~ EERS_bin * ElecDecoup_any | State + Year")), data = eers_sub, cluster = ~State)
  m_int2 <- feols(as.formula(paste0(y, " ~ EERS_bin * ElecDecoup_3 | State + Year")), data = eers_sub, cluster = ~State)
  m_int3 <- feols(as.formula(paste0(y, " ~ EERS_bin * EverDeregulated | State + Year")), data = eers_sub, cluster = ~State)
  # Separate sunab for Regulated vs Deregulated states!
  a_reg_st <- get_sunab_att(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + Year")), eers_sub[EverDeregulated == 0], ~State)
  a_dereg_st <- get_sunab_att(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + Year")), eers_sub[EverDeregulated == 1], ~State)
  cat(sprintf("\n[%s]:\n", y))
  cat(sprintf("  TWFE EERS*Decoup_any: EERS=%.4f (p=%.3f), Int=%.4f (p=%.3f)\n",
              coeftable(m_int1)["EERS_bin",1], coeftable(m_int1)["EERS_bin",4],
              coeftable(m_int1)["EERS_bin:ElecDecoup_any",1], coeftable(m_int1)["EERS_bin:ElecDecoup_any",4]))
  cat(sprintf("  TWFE EERS*Decoup_3  : EERS=%.4f (p=%.3f), Int=%.4f (p=%.3f)\n",
              coeftable(m_int2)["EERS_bin",1], coeftable(m_int2)["EERS_bin",4],
              coeftable(m_int2)["EERS_bin:ElecDecoup_3",1], coeftable(m_int2)["EERS_bin:ElecDecoup_3",4]))
  cat(sprintf("  TWFE EERS*EverDereg : EERS=%.4f (p=%.3f), Int=%.4f (p=%.3f)\n",
              coeftable(m_int3)["EERS_bin",1], coeftable(m_int3)["EERS_bin",4],
              coeftable(m_int3)["EERS_bin:EverDeregulated",1], coeftable(m_int3)["EERS_bin:EverDeregulated",4]))
  cat(sprintf("  sunab Regulated states only  : ATT=%.4f (SE=%.4f, p=%.4f)\n", a_reg_st$b, a_reg_st$se, a_reg_st$p))
  cat(sprintf("  sunab Deregulated states only: ATT=%.4f (SE=%.4f, p=%.4f)\n", a_dereg_st$b, a_dereg_st$se, a_dereg_st$p))
}

# ==============================================================================
# DEEP CHECK 2: UnifiedDem -> Util_Labor_Share SECTORAL PLACEBO & REGULATED vs DEREGULATED!
# ==============================================================================
cat("\n======================================================================\n")
cat("DEEP CHECK 2: UnifiedDem -> LABOR SHARE ACROSS ALL MAJOR BEA SECTORS (PLACEBO!)\n")
cat("======================================================================\n")
ls_sectors <- c("Util_Labor_Share", "LaborShare_MfgTot", "LaborShare_MiningTot", "LaborShare_Construction",
                "LaborShare_FinanceIns", "LaborShare_ProfSciTech", "LaborShare_HealthCare", "LaborShare_TransWare",
                "LaborShare_Information", "LaborShare_Retail", "LaborShare_Wholesale", "SAGDP1_LaborShare")
ls_sectors <- intersect(ls_sectors, names(panel))

sec_placebo <- rbindlist(lapply(ls_sectors, function(y) {
  m1 <- feols(as.formula(paste0(y, " ~ UnifiedDem + UnifiedRep | State + Year")), data = panel, cluster = ~State)
  m2 <- feols(as.formula(paste0(y, " ~ UnifiedDem + UnifiedRep | State[Year] + Year")), data = panel, cluster = ~State)
  m3 <- feols(as.formula(paste0(y, " ~ UnifiedDem + UnifiedRep | PairID^Year + State")), data = bp_panel, cluster = ~State + PairID)
  r1 <- extract_coef(m1, "UnifiedDem"); r2 <- extract_coef(m2, "UnifiedDem"); r3 <- extract_coef(m3, "UnifiedDem")
  data.table(sector_LS = y,
             b_twfe = round(r1$b, 4), p_twfe = round(r1$p, 4),
             b_trend = round(r2$b, 4), p_trend = round(r2$p, 4),
             b_bp = round(r3$b, 4), p_bp = round(r3$p, 4))
}))
print(sec_placebo)
fwrite(sec_placebo, file.path(base_dir, "awh/outputs/hunt13_07_partisan_LS_sector_placebo.csv"))

# Check Regulated vs Deregulated for UnifiedDem -> Util_Labor_Share AND Flip-In vs Flip-Out!
cat("\nUnifiedDem -> Util_Labor_Share in Regulated vs Deregulated states:\n")
m_reg_ud <- feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep | State + Year, data = panel[EverDeregulated == 0], cluster = ~State)
m_dereg_ud <- feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep | State + Year, data = panel[EverDeregulated == 1], cluster = ~State)
m_int_ud <- feols(Util_Labor_Share ~ UnifiedDem * EverDeregulated + UnifiedRep * EverDeregulated | State + Year, data = panel, cluster = ~State)
cat(sprintf("  Regulated (N=%d)  : UnifiedDem = %.4f (SE=%.4f, p=%.4f)\n", nobs(m_reg_ud), coeftable(m_reg_ud)["UnifiedDem",1], coeftable(m_reg_ud)["UnifiedDem",2], coeftable(m_reg_ud)["UnifiedDem",4]))
cat(sprintf("  Deregulated (N=%d): UnifiedDem = %.4f (SE=%.4f, p=%.4f)\n", nobs(m_dereg_ud), coeftable(m_dereg_ud)["UnifiedDem",1], coeftable(m_dereg_ud)["UnifiedDem",2], coeftable(m_dereg_ud)["UnifiedDem",4]))
cat(sprintf("  Interaction p=%.4f (diff=%.4f)\n", coeftable(m_int_ud)["UnifiedDem:EverDeregulated",4], coeftable(m_int_ud)["UnifiedDem:EverDeregulated",1]))

# ==============================================================================
# DEEP CHECK 3: REAL ELECTRICITY PRICE -> REAL UTILITY CAP SURPLUS vs REAL WORKER PAY (FD LOSO)
# ==============================================================================
cat("\n======================================================================\n")
cat("DEEP CHECK 3: REAL ELEC PRICE -> REAL UTILITY CAP SURPLUS vs REAL WORKER PAY\n")
cat("======================================================================\n")
setorder(panel, State, Year)
panel[, `:=`(
  d_p_real = log_Price_Elec_All_Real - shift(log_Price_Elec_All_Real, 1),
  d_cap_real = log_Util_CapSurplus_Real_pc - shift(log_Util_CapSurplus_Real_pc, 1),
  d_comp_real = log_Util_Comp_Real_per_Job - shift(log_Util_Comp_Real_per_Job, 1),
  d_ls = Util_Labor_Share - shift(Util_Labor_Share, 1),
  d_gas = log_Price_Gas_Elec - shift(log_Price_Gas_Elec, 1),
  d_coal = log_Price_Coal_Elec - shift(log_Price_Coal_Elec, 1),
  d_gen = log_Gen_Total_pc - shift(log_Gen_Total_pc, 1)
), by = State]

for (dy in c("d_cap_real", "d_comp_real", "d_ls")) {
  m <- feols(as.formula(paste0(dy, " ~ d_p_real + d_gas + d_coal + d_gen | Year")), data = panel, cluster = ~State)
  ct <- coeftable(m)["d_p_real", ]
  # LOSO
  loso_p <- sapply(disc_states, function(s) {
    mm <- feols(as.formula(paste0(dy, " ~ d_p_real + d_gas + d_coal + d_gen | Year")), data = panel[State != s], cluster = ~State)
    coeftable(mm)["d_p_real", 4]
  })
  cat(sprintf("FD Real [%s ~ d_p_real]: b=%.4f (SE=%.4f, p=%.2e), LOSO max_p=%.2e\n", dy, ct[1], ct[2], ct[4], max(loso_p)))
}

# ==============================================================================
# DEEP CHECK 4: CORRECTED POOLED-SD LOSO & ROBUSTNESS FOR ANGLE C & D HITS!
# ==============================================================================
cat("\n======================================================================\n")
cat("DEEP CHECK 4: CORRECTED POOLED-SD VERIFICATION FOR ANGLE C & ANGLE D HITS\n")
cat("======================================================================\n")

verify_cd <- function(y, x, ctrls_str, label) {
  f1 <- as.formula(paste0(y, " ~ ", x, ctrls_str, " | State + Year"))
  f2 <- as.formula(paste0(y, " ~ ", x, ctrls_str, " | State + CensusRegion^Year"))
  f3 <- as.formula(paste0(y, " ~ ", x, ctrls_str, " | State[Year] + Year"))
  f4 <- as.formula(paste0(y, " ~ ", x, ctrls_str, " | PairID^Year + State"))
  
  m1 <- feols(f1, data = panel, cluster = ~State)
  m2 <- feols(f2, data = panel, cluster = ~State)
  m3 <- feols(f3, data = panel, cluster = ~State)
  m4 <- feols(f4, data = bp_panel, cluster = ~State + PairID)
  
  # Lead-1 placebo (unlagged X_{t+1}, i.e., shift(X_l1, 2, type="lead")!)
  dt_l <- copy(panel)
  setorder(dt_l, State, Year)
  dt_l[, x_lead1 := shift(get(x), 2, type = "lead"), by = State]
  ml <- feols(as.formula(paste0(y, " ~ ", x, " + x_lead1", ctrls_str, " | State + Year")), data = dt_l, cluster = ~State)
  
  # LOSO on TWFE and Trend
  sts <- sort(unique(panel$State))
  l_twfe <- rbindlist(lapply(sts, function(s) {
    mm <- tryCatch(feols(f1, data = panel[State != s], cluster = ~State), error = function(e) NULL)
    r <- extract_coef(mm, x)
    data.table(s = s, b = r$b, p = r$p)
  }))
  l_tr <- rbindlist(lapply(sts, function(s) {
    mm <- tryCatch(feols(f3, data = panel[State != s], cluster = ~State), error = function(e) NULL)
    r <- extract_coef(mm, x)
    data.table(s = s, b = r$b, p = r$p)
  }))
  
  r1 <- extract_coef(m1, x); r2 <- extract_coef(m2, x); r3 <- extract_coef(m3, x); r4 <- extract_coef(m4, x)
  rl <- extract_coef(ml, "x_lead1")
  
  data.table(
    label = label, n = r1$n,
    b_twfe = round(r1$b, 4), p_twfe = round(r1$p, 4),
    b_regyr = round(r2$b, 4), p_regyr = round(r2$p, 4),
    b_trend = round(r3$b, 4), p_trend = round(r3$p, 4),
    b_bp = round(r4$b, 4), p_bp = round(r4$p, 4),
    p_lead1 = round(rl$p, 3),
    loso_twfe_maxp = round(max(l_twfe$p, na.rm=TRUE), 4),
    loso_twfe_drop = l_twfe[which.max(p), s],
    loso_tr_maxp = round(max(l_tr$p, na.rm=TRUE), 4),
    loso_tr_drop = l_tr[which.max(p), s]
  )
}

pol_ctrls <- " + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 + log_RealGDP_pc"
pay_ctrls <- " + StatePay_l1 + RealGDP_l1"

cd_verify <- rbindlist(list(
  verify_cd("Polarization", "RailSh_l1_z", "", "RailSh -> Polarization"),
  verify_cd("Polarization", "RailGDP_l1_z", "", "RailRealGDPpc -> Polarization"),
  verify_cd("Polarization", "RailSh_l1_z", " + MiningTot_l1_z + log_RealGDP_pc", "RailSh -> Polarization (+Mining+GDP)"),
  verify_cd("Dems", "RailSh_l1_z", "", "RailSh -> Dems"),
  verify_cd("climate_irt", "MiningTot_l1_z", pol_ctrls, "MiningTotSh -> climate_irt (+Ctrl)"),
  verify_cd("Pol_MandateCount", "MiningTot_l1_z", pol_ctrls, "MiningTotSh -> Mandates (+Ctrl)"),
  verify_cd("climate_irt", "OilGas_l1_z", pol_ctrls, "OilGasSh -> climate_irt (+Ctrl)"),
  verify_cd("Pol_MandateCount", "OilGasGDP_l1_z", pol_ctrls, "OilGasRealGDPpc -> Mandates (+Ctrl)"),
  verify_cd("climate_irt", "DrilSh_l1_z", pol_ctrls, "MiningSupportSh -> climate_irt (+Ctrl)"),
  verify_cd("climate_irt", "DrilEMP_l1_z", pol_ctrls, "MiningSupportEMPSh -> climate_irt (+Ctrl)"),
  verify_cd("Pol_MandateCount", "DrilEMP_l1_z", pol_ctrls, "MiningSupportEMPSh -> Mandates (+Ctrl)"),
  verify_cd("climate_irt", "GovSh_l1_z", pol_ctrls, "GovTotSh -> climate_irt (+Ctrl)"),
  verify_cd("climate_irt", "GovGDP_l1_z", pol_ctrls, "GovTotRealGDPpc -> climate_irt (+Ctrl)"),
  verify_cd("climate_irt", "SLGovGDP_l1_z", pol_ctrls, "StateLocalGovGDPpc -> climate_irt (+Ctrl)"),
  verify_cd("climate_irt", "FedCivGDP_l1_z", pol_ctrls, "FedCivGDPpc -> climate_irt (+Ctrl)"),
  verify_cd("Pol_MandateCount", "ProfSh_l1_z", pol_ctrls, "ProfSciTechSh -> Mandates (+Ctrl)"),
  verify_cd("Pol_MandateCount", "ProfEMP_l1_z", pol_ctrls, "ProfSciTechEMPSh -> Mandates (+Ctrl)"),
  verify_cd("mass_econ_con_est", "TruckPay_l1_z", pay_ctrls, "TruckPay -> MassEconCon (+StatePay)"),
  verify_cd("mass_econ_con_est", "CoalPay_l1_z", pay_ctrls, "MiningExOG_Pay -> MassEconCon (+StatePay)"),
  verify_cd("mass_econ_con_est", "CoalEMP_l1_z", pay_ctrls, "MiningExOG_EMPpc -> MassEconCon (+StatePay)")
))
fwrite(cd_verify, file.path(base_dir, "awh/outputs/hunt13_07_angleCD_verified_loso.csv"))
print(cd_verify, nrows = 30)
