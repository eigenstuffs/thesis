# hunt13_06_stress_angleBCD.R
# Deep Stress-Testing of Angle B (EITE vs Light), Angle C (Structural Transformation & Denominator Audit), Angle D (Rail/Drilling/Coal Shocks)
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

# Add extra BEA lines from SAGDP2N for Angle C denominator audit (Educ=69, ProfSciTech=60, CompSys=62, DataProc=49, Gov=83, FedCiv=84, Arts=76)
st_map <- data.table(GeoName = state.name, State = state.abb)
gdp_raw <- fread(file.path(base_dir, "awh/data_cache/repo_data/replication/outcome_data/StateGDP/SAGDP2N__ALL_AREAS_1997_2021.csv"),
                 colClasses = "character", fill = TRUE)
gdp_raw <- merge(gdp_raw, st_map, by = "GeoName")[State %in% disc_states]
gdp_raw[, LineCode := as.integer(LineCode)]
keep_cols <- c("State", "LineCode", as.character(1998:2016))
extra_l <- melt(gdp_raw[LineCode %in% c(49, 62, 69, 76, 83, 84), ..keep_cols],
                id.vars = c("State", "LineCode"), variable.name = "Year", value.name = "val", variable.factor = FALSE)
extra_l[, `:=`(Year = as.integer(Year), val = suppressWarnings(as.numeric(trimws(val))))]
extra_w <- dcast(extra_l, State + Year ~ LineCode, value.var = "val")
setnames(extra_w, c("49", "62", "69", "76", "83", "84"),
         c("GDP_DataProc2", "GDP_CompSys2", "GDP_Educ2", "GDP_Arts2", "GDP_Gov2", "GDP_FedCiv2"))
panel <- merge(panel, extra_w, by = c("State", "Year"), all.x = TRUE)
setorder(panel, State, Year)

safe_log <- function(x) ifelse(!is.na(x) & x > 0, log(x), NA_real_)
panel[, `:=`(
  GDPShare_CompSys = GDP_CompSys2 / GDP_AllInd,
  log_RealGDPpc_CompSys = safe_log(((GDP_CompSys2 / Deflator) * 1e6) / (Pop_Thousands * 1000)),
  GDPShare_DataProc = GDP_DataProc2 / GDP_AllInd,
  log_RealGDPpc_DataProc = safe_log(((GDP_DataProc2 / Deflator) * 1e6) / (Pop_Thousands * 1000)),
  log_RealGDPpc_Education = safe_log(((GDP_Educ2 / Deflator) * 1e6) / (Pop_Thousands * 1000)),
  log_RealGDPpc_ProfSciTech = safe_log(((GDP_ProfSciTech / Deflator) * 1e6) / (Pop_Thousands * 1000)),
  log_RealGDPpc_GovTot = safe_log(((GDP_Gov2 / Deflator) * 1e6) / (Pop_Thousands * 1000)),
  log_RealGDPpc_FedCiv = safe_log(((GDP_FedCiv2 / Deflator) * 1e6) / (Pop_Thousands * 1000)),
  log_RealGDPpc_ArtsEnt = safe_log(((GDP_Arts2 / Deflator) * 1e6) / (Pop_Thousands * 1000)),
  log_RealGDPpc_Knowledge = safe_log((((GDP_Information + GDP_FinanceIns + GDP_ProfSciTech) / Deflator) * 1e6) / (Pop_Thousands * 1000)),
  log_State_Comp_per_Job = safe_log(State_Comp_per_Job)
)]

# Build border-pair stacked panel
bp1 <- merge(disc_borders[, .(PairID, State = State1)], panel, by = "State", allow.cartesian = TRUE)
bp2 <- merge(disc_borders[, .(PairID, State = State2)], panel, by = "State", allow.cartesian = TRUE)
bp_panel <- rbindlist(list(bp1, bp2))

extract_coef <- function(mod, term) {
  if (is.null(mod)) return(list(b = NA_real_, se = NA_real_, p = NA_real_, n = NA_integer_))
  ct <- coeftable(mod)
  if (!(term %in% rownames(ct))) return(list(b = NA_real_, se = NA_real_, p = NA_real_, n = nobs(mod)))
  list(b = ct[term, 1], se = ct[term, 2], p = ct[term, 4], n = nobs(mod))
}

run_loso <- function(dt, fml, term, label) {
  sts <- sort(unique(dt$State))
  res <- rbindlist(lapply(sts, function(s) {
    m <- tryCatch(feols(fml, data = dt[State != s], cluster = ~State), error = function(e) NULL)
    r <- extract_coef(m, term)
    data.table(spec = label, dropped = s, b = r$b, se = r$se, p = r$p)
  }))
  cat(sprintf("LOSO [%s]: b in [%.4f, %.4f], max_p=%.4f (drop %s), min_p=%.4f (drop %s)\n",
              label, min(res$b, na.rm=TRUE), max(res$b, na.rm=TRUE),
              max(res$p, na.rm=TRUE), res[which.max(p), dropped],
              min(res$p, na.rm=TRUE), res[which.min(p), dropped]))
  res
}

# ==============================================================================
# PART 1: ANGLE B1 — SUN & ABRAHAM EVENT STUDIES ON EITE vs LIGHT MFG + BORDER-PAIR RPS CHECK
# ==============================================================================
cat("=== PART 1: ANGLE B1 SUNAB EVENT STUDIES (RPS & EERS -> EITE vs LIGHT MFG) ===\n")
run_sunab <- function(dt, y, cohort_col, label) {
  sub <- dt[get(cohort_col) == 0 | get(cohort_col) > 1998]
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

eite_sunab_targets <- c("log_RealGDPpc_EITE5_strict", "log_RealGDPpc_Light4_strict", "log_RealGDPpc_MfgTot",
                        "log_RealGDPpc_PrimaryMetals", "log_RealGDPpc_Chemicals", "log_RealGDPpc_Paper",
                        "log_RealGDPpc_PetroCoal", "log_RealGDPpc_NonmetMinerals",
                        "log_EMPpc_EITE5_strict", "log_EMPpc_MfgTot")
sunab_B <- rbindlist(c(
  lapply(eite_sunab_targets, function(y) run_sunab(panel, y, "yr_RPS", paste0("RPS -> ", y))),
  lapply(eite_sunab_targets, function(y) run_sunab(panel, y, "yr_EERS", paste0("EERS -> ", y)))
))
fwrite(sunab_B, file.path(base_dir, "awh/outputs/hunt13_06_sunab_EITE.csv"))
print(unique(sunab_B[, .(spec, att_b = round(att_b, 4), att_se = round(att_se, 4), att_p = round(att_p, 4))]))

# Check Border-Pair Lead-1 / Lead-2 placebo for RPS_binding -> EITE5 GDP & EMP (to see if bp p=0.01 is pre-trend!)
cat("\n=== BORDER-PAIR PRE-TREND CHECK FOR RPS_binding -> EITE5 ===\n")
setorder(bp_panel, PairID, State, Year)
bp_panel[, `:=`(
  RPS_binding_lead1 = shift(RPS_binding, 1, type = "lead"),
  RPS_binding_lead2 = shift(RPS_binding, 2, type = "lead")
), by = .(PairID, State)]
for (y in c("log_RealGDPpc_EITE5_strict", "log_EMPpc_EITE5_strict", "log_EMPpc_MfgTot")) {
  m_base <- feols(as.formula(paste0(y, " ~ RPS_binding | PairID^Year + State")), data = bp_panel, cluster = ~State + PairID)
  m_l1 <- feols(as.formula(paste0(y, " ~ RPS_binding + RPS_binding_lead1 | PairID^Year + State")), data = bp_panel, cluster = ~State + PairID)
  m_tr <- feols(as.formula(paste0(y, " ~ RPS_binding | PairID^Year + State[Year]")), data = bp_panel, cluster = ~State + PairID)
  cat(sprintf("%s: BP=%.4f (p=%.4f) | w/Lead1: RPS=%.4f (p=%.3f), Lead1=%.4f (p=%.3f) | BP+State[Yr]=%.4f (p=%.3f)\n",
              y,
              coeftable(m_base)["RPS_binding",1], coeftable(m_base)["RPS_binding",4],
              coeftable(m_l1)["RPS_binding",1], coeftable(m_l1)["RPS_binding",4],
              coeftable(m_l1)["RPS_binding_lead1",1], coeftable(m_l1)["RPS_binding_lead1",4],
              coeftable(m_tr)["RPS_binding",1], coeftable(m_tr)["RPS_binding",4]))
}

# ==============================================================================
# PART 2: ANGLE C DENOMINATOR AUDIT — GDP SHARE vs REAL GDP PER CAPITA vs EMP SHARE
# Controlling for GDPShare_MiningTot + Partisanship + Mass Opinion + log_RealGDP_pc
# ==============================================================================
cat("\n=== PART 2: ANGLE C DENOMINATOR AUDIT (GDP SHARE vs REAL GDP PC vs EMP SHARE -> climate_irt & Pol_MandateCount) ===\n")
audit_pairs <- list(
  list(name = "MiningTot", sh = "GDPShare_MiningTot", lvl = "log_RealGDPpc_MiningTot", emp = "EMPShare_MiningTot"),
  list(name = "OilGasExt", sh = "GDPShare_OilGasExt", lvl = "log_RealGDPpc_OilGasExt", emp = "EMPShare_OilGasExt"),
  list(name = "MiningSupport", sh = "GDPShare_MiningSupport", lvl = "log_RealGDPpc_MiningSupport", emp = "EMPShare_MiningSupport"),
  list(name = "MiningExOG", sh = "GDPShare_MiningExOG", lvl = "log_RealGDPpc_MiningExOG", emp = "EMPShare_MiningExOG"),
  list(name = "Paper", sh = "GDPShare_Paper", lvl = "log_RealGDPpc_Paper", emp = "EMPShare_Paper"),
  list(name = "ProfSciTech", sh = "GDPShare_ProfSciTech", lvl = "log_RealGDPpc_ProfSciTech", emp = "EMPShare_ProfSciTech"),
  list(name = "CompSysDesign", sh = "GDPShare_CompSys", lvl = "log_RealGDPpc_CompSys", emp = NA),
  list(name = "DataProc", sh = "GDPShare_DataProc", lvl = "log_RealGDPpc_DataProc", emp = NA),
  list(name = "Education", sh = "GDPShare_Education", lvl = "log_RealGDPpc_Education", emp = "EMPShare_Education"),
  list(name = "GovTot", sh = "GDPShare_GovTot", lvl = "log_RealGDPpc_GovTot", emp = "EMPShare_GovTot"),
  list(name = "Knowledge", sh = "GDPShare_Knowledge", lvl = "log_RealGDPpc_Knowledge", emp = "EMPShare_Knowledge"),
  list(name = "EITE5", sh = "GDPShare_EITE5_avail", lvl = "log_RealGDPpc_EITE5_strict", emp = "EMPShare_EITE5_strict")
)

audit_res <- list(); k <- 1
for (ap in audit_pairs) {
  for (measure_type in c("sh", "lvl", "emp")) {
    col <- ap[[measure_type]]
    if (is.na(col) || !(col %in% names(panel))) next
    dt_tmp <- copy(panel)
    setorder(dt_tmp, State, Year)
    dt_tmp[, `:=`(x_l1 = shift(get(col), 1, type="lag"),
                  m_l1 = shift(GDPShare_MiningTot, 1, type="lag")), by = State]
    sdx <- sd(dt_tmp$x_l1, na.rm=TRUE)
    dt_tmp[, x_z := x_l1 / sdx]
    
    bp_tmp <- copy(bp_panel)
    setorder(bp_tmp, PairID, State, Year)
    bp_tmp[, `:=`(x_z = shift(get(col), 1, type="lag") / sdx,
                  m_l1 = shift(GDPShare_MiningTot, 1, type="lag")), by = .(PairID, State)]
    
    for (y in c("climate_irt", "Pol_MandateCount")) {
      # With controls (partisanship, opinion, GDP pc)
      m_ctrl <- feols(as.formula(paste0(y, " ~ x_z + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | State + Year")),
                      data = dt_tmp, cluster = ~State)
      # Also controlling for Mining share (for non-mining sectors!)
      f_min <- if (ap$name %in% c("MiningTot", "OilGasExt", "MiningSupport", "MiningExOG")) {
        paste0(y, " ~ x_z + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | State + CensusRegion^Year")
      } else {
        paste0(y, " ~ x_z + m_l1 + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | State + CensusRegion^Year")
      }
      m_min <- feols(as.formula(f_min), data = dt_tmp, cluster = ~State)
      m_tr <- feols(as.formula(paste0(y, " ~ x_z + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 | State[Year] + Year")),
                    data = dt_tmp, cluster = ~State)
      m_bp <- feols(as.formula(paste0(y, " ~ x_z + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | PairID^Year + State")),
                    data = bp_tmp, cluster = ~State + PairID)
      
      r1 <- extract_coef(m_ctrl, "x_z"); r2 <- extract_coef(m_min, "x_z")
      r3 <- extract_coef(m_tr, "x_z"); r4 <- extract_coef(m_bp, "x_z")
      audit_res[[k]] <- data.table(
        outcome = y, sector = ap$name, measure = measure_type, n = r1$n,
        b_ctrl = r1$b, p_ctrl = r1$p,
        b_regyr_min = r2$b, p_regyr_min = r2$p,
        b_trend = r3$b, p_trend = r3$p,
        b_bp = r4$b, p_bp = r4$p
      )
      k <- k + 1
    }
  }
}
audit_dt <- rbindlist(audit_res)
fwrite(audit_dt, file.path(base_dir, "awh/outputs/hunt13_06_angleC_denominator_audit.csv"))
print(audit_dt[, .(outcome, sector, measure, n,
                   b_ctrl = round(b_ctrl, 3), p_ctrl = round(p_ctrl, 4),
                   b_rgm = round(b_regyr_min, 3), p_rgm = round(p_regyr_min, 4),
                   b_tr = round(b_trend, 3), p_tr = round(p_trend, 4),
                   b_bp = round(b_bp, 3), p_bp = round(p_bp, 4))], nrows = 75)

# ==============================================================================
# PART 3: ANGLE D DEEP AUDIT — RAIL -> POLARIZATION, OIL/GAS/DRILLING -> CLIMATE POLICY, COAL/TRUCK -> MASS ECON CON
# ==============================================================================
cat("\n=== PART 3A: RAIL -> POLARIZATION DEEP AUDIT ===\n")
# Which states have the biggest swings in GDPShare_RailTrans?
rail_sw <- panel[, .(mean_sh = mean(GDPShare_RailTrans), sd_sh = sd(GDPShare_RailTrans),
                     sh_98 = GDPShare_RailTrans[Year==1998], sh_16 = GDPShare_RailTrans[Year==2016],
                     max_sh = max(GDPShare_RailTrans), d_pol = Polarization[Year==2016] - Polarization[Year==1998]),
                 by = State][order(-sd_sh)]
print(rail_sw[1:12])

setorder(panel, State, Year)
panel[, `:=`(
  RailSh_lag1_z = shift(GDPShare_RailTrans, 1, type="lag") / sd(GDPShare_RailTrans, na.rm=TRUE),
  RailGDP_lag1_z = shift(log_RealGDPpc_RailTrans, 1, type="lag") / sd(log_RealGDPpc_RailTrans, na.rm=TRUE),
  MiningTot_lag1_z = shift(GDPShare_MiningTot, 1, type="lag") / sd(GDPShare_MiningTot, na.rm=TRUE),
  OilGas_lag1_z = shift(GDPShare_OilGasExt, 1, type="lag") / sd(GDPShare_OilGasExt, na.rm=TRUE),
  OilGasGDP_lag1_z = shift(log_RealGDPpc_OilGasExt, 1, type="lag") / sd(log_RealGDPpc_OilGasExt, na.rm=TRUE),
  DrilSh_lag1_z = shift(GDPShare_MiningSupport, 1, type="lag") / sd(GDPShare_MiningSupport, na.rm=TRUE),
  DrilGDP_lag1_z = shift(log_RealGDPpc_MiningSupport, 1, type="lag") / sd(log_RealGDPpc_MiningSupport, na.rm=TRUE),
  DrilEMP_lag1_z = shift(EMPShare_MiningSupport, 1, type="lag") / sd(EMPShare_MiningSupport, na.rm=TRUE),
  CoalEx_lag1_z = shift(GDPShare_MiningExOG, 1, type="lag") / sd(GDPShare_MiningExOG, na.rm=TRUE),
  TruckPay_lag1_z = shift(log_CompPerJob_TruckTrans, 1, type="lag") / sd(log_CompPerJob_TruckTrans, na.rm=TRUE),
  CoalPay_lag1_z = shift(log_CompPerJob_MiningExOG, 1, type="lag") / sd(log_CompPerJob_MiningExOG, na.rm=TRUE),
  CoalEMP_lag1_z = shift(log_EMPpc_MiningExOG, 1, type="lag") / sd(log_EMPpc_MiningExOG, na.rm=TRUE),
  CoalProd_lag1 = shift(log(CoalProd_pc_MMBtu + 1), 1, type="lag"),
  GasProd_lag1 = shift(log(GasProd_pc_MMBtu + 1), 1, type="lag")
), by = State]

# Compare GDPShare_RailTrans vs log_RealGDPpc_RailTrans on Polarization, Polarization_BothChambersOnly, Reps, Dems, Ideology!
rail_outs <- c("Polarization", "Polarization_BothChambersOnly", "Reps", "Dems", "Ideology", "mass_econ_con_est")
rail_audit <- rbindlist(lapply(rail_outs, function(y) {
  rbindlist(lapply(c("RailSh_lag1_z", "RailGDP_lag1_z"), function(x) {
    m1 <- feols(as.formula(paste0(y, " ~ ", x, " | State + Year")), data = panel, cluster = ~State)
    m2 <- feols(as.formula(paste0(y, " ~ ", x, " + MiningTot_lag1_z + log_RealGDP_pc | State + CensusRegion^Year")), data = panel, cluster = ~State)
    m3 <- feols(as.formula(paste0(y, " ~ ", x, " + MiningTot_lag1_z | State[Year] + Year")), data = panel, cluster = ~State)
    m4 <- feols(as.formula(paste0(y, " ~ ", x, " | State + Year")), data = panel[!(State %in% c("WY", "NE", "MT", "ND"))], cluster = ~State)
    r1 <- extract_coef(m1, x); r2 <- extract_coef(m2, x); r3 <- extract_coef(m3, x); r4 <- extract_coef(m4, x)
    data.table(outcome = y, pred = x,
               b_twfe = round(r1$b, 4), p_twfe = round(r1$p, 4),
               b_rg_ctrl = round(r2$b, 4), p_rg_ctrl = round(r2$p, 4),
               b_trend = round(r3$b, 4), p_trend = round(r3$p, 4),
               b_noCoalRail4 = round(r4$b, 4), p_noCoalRail4 = round(r4$p, 4))
  }))
}))
print(rail_audit)
fwrite(rail_audit, file.path(base_dir, "awh/outputs/hunt13_06_rail_audit.csv"))

# Check TruckPay & CoalPay & CoalEMP -> mass_econ_con_est controlling for State_Comp_per_Job & log_RealGDP_pc!
cat("\n=== PART 3B: TRUCK PAY & COAL/MINING PAY/JOBS -> MASS ECON CONSERVATISM (CONTROLLING FOR STATE AVG PAY!) ===\n")
panel[, StatePay_lag1 := shift(log_State_Comp_per_Job, 1, type="lag"), by = State]
panel[, RealGDP_lag1 := shift(log_RealGDP_pc, 1, type="lag"), by = State]
pay_audit <- rbindlist(lapply(c("TruckPay_lag1_z", "CoalPay_lag1_z", "CoalEMP_lag1_z"), function(x) {
  m1 <- feols(as.formula(paste0("mass_econ_con_est ~ ", x, " | State + Year")), data = panel, cluster = ~State)
  m2 <- feols(as.formula(paste0("mass_econ_con_est ~ ", x, " + StatePay_lag1 + RealGDP_lag1 | State + Year")), data = panel, cluster = ~State)
  m3 <- feols(as.formula(paste0("mass_econ_con_est ~ ", x, " + StatePay_lag1 + RealGDP_lag1 | State + CensusRegion^Year")), data = panel, cluster = ~State)
  m4 <- feols(as.formula(paste0("mass_econ_con_est ~ ", x, " + StatePay_lag1 + RealGDP_lag1 | State[Year] + Year")), data = panel, cluster = ~State)
  r1 <- extract_coef(m1, x); r2 <- extract_coef(m2, x); r3 <- extract_coef(m3, x); r4 <- extract_coef(m4, x)
  data.table(pred = x,
             b_twfe = round(r1$b, 4), p_twfe = round(r1$p, 4),
             b_payctrl = round(r2$b, 4), p_payctrl = round(r2$p, 4),
             b_regyr_pc = round(r3$b, 4), p_regyr_pc = round(r3$p, 4),
             b_trend_pc = round(r4$b, 4), p_trend_pc = round(r4$p, 4))
}))
print(pay_audit)
fwrite(pay_audit, file.path(base_dir, "awh/outputs/hunt13_06_pay_masscon_audit.csv"))

# ==============================================================================
# PART 4: LOSO CHECKS ACROSS ALL PROMISING ANGLE B/C/D HITS!
# ==============================================================================
cat("\n=== PART 4: LOSO CHECKS FOR ANGLE B, C, D HITS ===\n")
loso_BCD <- rbindlist(list(
  run_loso(panel, Polarization ~ RailSh_lag1_z | State + Year, "RailSh_lag1_z", "RailSh->Polar (TWFE)"),
  run_loso(panel, Polarization ~ RailSh_lag1_z | State[Year] + Year, "RailSh_lag1_z", "RailSh->Polar (Trend)"),
  run_loso(panel, Polarization ~ RailGDP_lag1_z | State + Year, "RailGDP_lag1_z", "RailGDP->Polar (TWFE)"),
  run_loso(panel, climate_irt ~ MiningTot_lag1_z + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | State + Year,
           "MiningTot_lag1_z", "MiningSh->climate_irt (Ctrl)"),
  run_loso(panel, climate_irt ~ MiningTot_lag1_z + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 | State[Year] + Year,
           "MiningTot_lag1_z", "MiningSh->climate_irt (Trend)"),
  run_loso(panel, climate_irt ~ OilGas_lag1_z + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | State + Year,
           "OilGas_lag1_z", "OilGasSh->climate_irt (Ctrl)"),
  run_loso(panel, climate_irt ~ DrilSh_lag1_z + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | State + Year,
           "DrilSh_lag1_z", "MiningSupportSh->climate_irt (Ctrl)"),
  run_loso(panel, Pol_MandateCount ~ MiningTot_lag1_z + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 | State[Year] + Year,
           "MiningTot_lag1_z", "MiningSh->Mandates (Trend)"),
  run_loso(panel, Pol_MandateCount ~ shift(GDPShare_ProfSciTech, 1) + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | State + CensusRegion^Year,
           "shift(GDPShare_ProfSciTech, 1)", "ProfSciTechSh->Mandates (RegYr)"),
  run_loso(panel, mass_econ_con_est ~ TruckPay_lag1_z + StatePay_lag1 + RealGDP_lag1 | State + Year,
           "TruckPay_lag1_z", "TruckPay->MassEconCon (PayCtrl)"),
  run_loso(panel, mass_econ_con_est ~ CoalEMP_lag1_z + StatePay_lag1 + RealGDP_lag1 | State + Year,
           "CoalEMP_lag1_z", "MiningExOG_EMP->MassEconCon (PayCtrl)")
))
fwrite(loso_BCD, file.path(base_dir, "awh/outputs/hunt13_06_angleBCD_loso.csv"))

# Also check Cross-sectional EITE vs Non-EITE horse race LOSO (40 states)
cat("\n=== PART 4B: CROSS-SECTIONAL HORSE RACE (d_climate_irt ~ b_EITE + b_NonEITE) LOSO ===\n")
base98 <- panel[Year %in% 1998:2000, .(
  b_EITE = mean(GDPShare_EITE5_avail, na.rm=TRUE),
  b_NonEITE = mean(GDPShare_MfgTot - GDPShare_EITE5_avail, na.rm=TRUE),
  b_Mining = mean(GDPShare_MiningTot, na.rm=TRUE),
  b_Knowledge = mean(GDPShare_Knowledge, na.rm=TRUE),
  b_Ideology = mean(Ideology, na.rm=TRUE),
  b_MassEcon = mean(mass_econ_con_est, na.rm=TRUE),
  b_climate_irt = mean(climate_irt, na.rm=TRUE),
  CensusRegion = CensusRegion[1]
), by = State]
end16 <- panel[Year %in% 2014:2016, .(
  e_climate_irt = mean(climate_irt, na.rm=TRUE),
  e_EITE = mean(GDPShare_EITE5_avail, na.rm=TRUE),
  e_Mining = mean(GDPShare_MiningTot, na.rm=TRUE),
  e_Knowledge = mean(GDPShare_Knowledge, na.rm=TRUE),
  e_ProfSciTech = mean(GDPShare_ProfSciTech, na.rm=TRUE),
  e_Ideology = mean(Ideology, na.rm=TRUE),
  e_MassEcon = mean(mass_econ_con_est, na.rm=TRUE)
), by = State]
cs <- merge(base98, end16, by = "State")
cs[, `:=`(
  d_climate_irt = e_climate_irt - b_climate_irt,
  d_EITE = e_EITE - b_EITE,
  d_Mining = e_Mining - b_Mining,
  d_Knowledge = e_Knowledge - b_Knowledge,
  d_Ideology = e_Ideology - b_Ideology,
  d_MassEcon = e_MassEcon - b_MassEcon
)]

# Long-difference regression (1998-2000 -> 2014-2016)
cat("Long-difference d_climate_irt on 1998->2016 structural shifts:\n")
m_ld <- lm(d_climate_irt ~ scale(d_Mining) + scale(d_EITE) + scale(d_Knowledge) + scale(d_Ideology) + scale(d_MassEcon) + factor(CensusRegion), data = cs)
print(round(summary(m_ld)$coefficients, 4))

# LOSO on baseline EITE vs NonEITE horse race
cs_loso <- rbindlist(lapply(cs$State, function(s) {
  m <- lm(d_climate_irt ~ scale(b_EITE) + scale(b_NonEITE) + scale(b_Mining) + scale(b_Knowledge) + scale(b_Ideology) + scale(b_MassEcon),
          data = cs[State != s])
  co <- summary(m)$coefficients
  data.table(dropped = s, b_EITE = co["scale(b_EITE)", 1], p_EITE = co["scale(b_EITE)", 4],
             b_NonEITE = co["scale(b_NonEITE)", 1], p_NonEITE = co["scale(b_NonEITE)", 4])
}))
cat(sprintf("CS Horse-race LOSO b_EITE: [%.3f, %.3f], p in [%.4f, %.4f] (max p when drop %s)\n",
            min(cs_loso$b_EITE), max(cs_loso$b_EITE), min(cs_loso$p_EITE), max(cs_loso$p_EITE), cs_loso[which.max(p_EITE), dropped]))
fwrite(cs_loso, file.path(base_dir, "awh/outputs/hunt13_06_cs_EITE_loso.csv"))
