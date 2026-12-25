# hunt13_03_angleB_EITE.R
# Angle B: EITE Manufacturing vs. Light/Tech Manufacturing
# Test 1: Policy Effects (Costless Transition Stress-Test)
# Test 2: Political Obstruction (Who Blocks Climate Policy / Wins Industrial Rate Carve-Outs?)
# STRICT DISCOVERY LOCK: 40 Discovery states, Year <= 2016 ONLY!
suppressPackageStartupMessages({
  library(data.table)
  library(fixest)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
panel <- readRDS(file.path(base_dir, "awh/outputs/hunt13_disc_panel.rds"))
stopifnot(uniqueN(panel$State) == 40, max(panel$Year) <= 2016)

borders <- fread(file.path(base_dir, "awh/data_cache/state_borders.csv"))
disc_states <- unique(panel$State)
disc_borders <- borders[State1 %in% disc_states & State2 %in% disc_states]
bp1 <- merge(disc_borders[, .(PairID, State = State1)], panel, by = "State", allow.cartesian = TRUE)
bp2 <- merge(disc_borders[, .(PairID, State = State2)], panel, by = "State", allow.cartesian = TRUE)
bp_panel <- rbindlist(list(bp1, bp2))

extract_coef <- function(mod, term) {
  if (is.null(mod)) return(list(b = NA_real_, se = NA_real_, p = NA_real_, n = NA_integer_))
  ct <- coeftable(mod)
  if (!(term %in% rownames(ct))) return(list(b = NA_real_, se = NA_real_, p = NA_real_, n = nobs(mod)))
  list(b = ct[term, 1], se = ct[term, 2], p = ct[term, 4], n = nobs(mod))
}

# Construct clean real-GDP-pc and share outcomes for EITE (summed & separately) vs Light/Tech vs Aggregate Mfg
# Note: GDP has 99.5-100% coverage; EMP has more (D) suppressions, so test both GDPpc and EMPpc (and GDPShare)!
eite_outcomes <- c(
  # Aggregate & Composites
  "log_RealGDPpc_MfgTot", "log_RealGDPpc_EITE5_strict", "log_RealGDPpc_Light4_strict", "log_RealGDPpc_NonEITE_Mfg_strict",
  "GDPShare_MfgTot", "GDPShare_EITE5_strict", "GDPShare_Light4_strict", "GDPShare_NonEITE_Mfg_strict",
  # Individual EITE subsectors (GDP)
  "log_RealGDPpc_PrimaryMetals", "log_RealGDPpc_Chemicals", "log_RealGDPpc_Paper",
  "log_RealGDPpc_PetroCoal", "log_RealGDPpc_NonmetMinerals",
  # Individual Light/Tech subsectors (GDP)
  "log_RealGDPpc_CompElec", "log_RealGDPpc_Machinery", "log_RealGDPpc_FoodBev", "log_RealGDPpc_MotorVeh",
  # Employment & Pay where well-covered
  "log_EMPpc_MfgTot", "log_EMPpc_EITE5_strict", "log_EMPpc_Chemicals", "log_EMPpc_PrimaryMetals",
  "log_EMPpc_Paper", "log_EMPpc_NonmetMinerals", "log_EMPpc_CompElec", "log_EMPpc_Machinery",
  "log_CompPerJob_MfgTot", "log_CompPerJob_Chemicals", "log_CompPerJob_PrimaryMetals", "log_CompPerJob_CompElec"
)

policy_treatments <- c(
  "RPS_bin", "RPS_binding", "EERS_bin", "EERS_target",
  "climate_irt", "climate_irt_lag1", "Pol_MandateCount",
  "log_Price_Elec_Ind", "log_Price_Elec_Ind_lag1", "log_Price_Elec_All"
)

# TEST 1: Policy Effects on EITE vs Light/Tech Manufacturing
run_scan <- function(dt, bp_dt, outcomes, treatments) {
  res <- list(); k <- 1
  for (y in outcomes) {
    for (x in treatments) {
      dt_tmp <- copy(dt)
      setorder(dt_tmp, State, Year)
      dt_tmp[, `:=`(x_lead1 = shift(get(x), 1, type="lead"), x_lead2 = shift(get(x), 2, type="lead")), by = State]
      
      m1 <- tryCatch(feols(as.formula(paste0(y, " ~ ", x, " | State + Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
      m2 <- tryCatch(feols(as.formula(paste0(y, " ~ ", x, " | State + CensusRegion^Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
      m3 <- tryCatch(feols(as.formula(paste0(y, " ~ ", x, " | State[Year] + Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
      m4 <- tryCatch(feols(as.formula(paste0(y, " ~ ", x, " | PairID^Year + State")), data = bp_dt, cluster = ~State + PairID), error = function(e) NULL)
      ml1 <- tryCatch(feols(as.formula(paste0(y, " ~ ", x, " + x_lead1 | State + Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
      ml2 <- tryCatch(feols(as.formula(paste0(y, " ~ ", x, " + x_lead2 | State + Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
      
      r1 <- extract_coef(m1, x); r2 <- extract_coef(m2, x); r3 <- extract_coef(m3, x); r4 <- extract_coef(m4, x)
      rl1 <- extract_coef(ml1, "x_lead1"); rl2 <- extract_coef(ml2, "x_lead2"); rx1 <- extract_coef(ml1, x)
      res[[k]] <- data.table(
        outcome = y, treatment = x, n = r1$n,
        b_twfe = r1$b, se_twfe = r1$se, p_twfe = r1$p,
        b_regyr = r2$b, se_regyr = r2$se, p_regyr = r2$p,
        b_trend = r3$b, se_trend = r3$se, p_trend = r3$p,
        b_bp = r4$b, se_bp = r4$se, p_bp = r4$p,
        b_wLead1 = rx1$b, p_wLead1 = rx1$p,
        b_lead1 = rl1$b, p_lead1 = rl1$p,
        b_lead2 = rl2$b, p_lead2 = rl2$p
      )
      k <- k + 1
    }
  }
  rbindlist(res)
}

res_B1 <- run_scan(panel, bp_panel, eite_outcomes, policy_treatments)
fwrite(res_B1, file.path(base_dir, "awh/outputs/hunt13_03_angleB1_policy_on_EITE.csv"))

cat("=== ANGLE B TEST 1: POLICY / ELEC PRICE EFFECTS ON EITE vs LIGHT MFG (p_twfe < 0.05 or p_trend < 0.05) ===\n")
print(res_B1[p_twfe < 0.05 | p_trend < 0.05 | p_bp < 0.05][order(p_trend, p_twfe)][, .(
  outcome, treatment, n,
  b_twfe = round(b_twfe, 4), p_twfe = round(p_twfe, 4),
  b_regyr = round(b_regyr, 4), p_regyr = round(p_regyr, 4),
  b_trend = round(b_trend, 4), p_trend = round(p_trend, 4),
  b_bp = round(b_bp, 4), p_bp = round(p_bp, 4),
  p_lead1 = round(p_lead1, 3), p_lead2 = round(p_lead2, 3)
)], nrows = 60)

# Summary comparison table specifically for EITE5 vs Light4 vs MfgTot across the 5 core treatments
cat("\n=== DIRECT COMPARISON: EITE5 vs LIGHT4 vs AGGREGATE MFG ===\n")
print(res_B1[outcome %in% c("log_RealGDPpc_MfgTot", "log_RealGDPpc_EITE5_strict", "log_RealGDPpc_Light4_strict", "log_RealGDPpc_NonEITE_Mfg_strict",
                            "log_EMPpc_MfgTot", "log_EMPpc_EITE5_strict") &
             treatment %in% c("RPS_bin", "RPS_binding", "EERS_bin", "climate_irt", "log_Price_Elec_Ind")][, .(
  outcome, treatment,
  b_twfe = round(b_twfe, 4), p_twfe = round(p_twfe, 4),
  b_regyr = round(b_regyr, 4), p_regyr = round(p_regyr, 4),
  b_trend = round(b_trend, 4), p_trend = round(p_trend, 4),
  b_bp = round(b_bp, 4), p_bp = round(p_bp, 4),
  p_lead1 = round(p_lead1, 3)
)], nrows = 40)

# TEST 2: Political Obstruction — Does EITE share (or Fossil + EITE vs Tech/Knowledge) drive climate policy opposition, polarization, or industrial rate carve-outs?
# Check BOTH (a) cross-sectional / baseline (1998-2000) predicting 1998->2016 trajectory & levels, AND (b) panel within-state & border-pair effects!
cat("\n=== ANGLE B TEST 2A: BASELINE (1998-2000) SECTORAL STRUCTURE -> 2016 OUTCOMES & 1998-2016 CHANGES ===\n")
base98 <- panel[Year %in% 1998:2000, .(
  b_Mfg = mean(GDPShare_MfgTot, na.rm=TRUE),
  b_EITE = mean(GDPShare_EITE5_avail, na.rm=TRUE),
  b_Light = mean(GDPShare_Light4_avail, na.rm=TRUE),
  b_NonEITE = mean(GDPShare_MfgTot - GDPShare_EITE5_avail, na.rm=TRUE),
  b_Mining = mean(GDPShare_MiningTot, na.rm=TRUE),
  b_FossilEITE = mean(GDPShare_MiningTot + GDPShare_EITE5_avail, na.rm=TRUE),
  b_Knowledge = mean(GDPShare_Knowledge, na.rm=TRUE),
  b_TechMfgServ = mean(GDPShare_TechMfgAndServ, na.rm=TRUE),
  b_PrimaryMetals = mean(GDPShare_PrimaryMetals, na.rm=TRUE),
  b_Chemicals = mean(GDPShare_Chemicals, na.rm=TRUE),
  b_PetroCoal = mean(GDPShare_PetroCoal, na.rm=TRUE),
  b_Paper = mean(GDPShare_Paper, na.rm=TRUE),
  b_Ideology = mean(Ideology, na.rm=TRUE),
  b_MassEcon = mean(mass_econ_con_est, na.rm=TRUE),
  b_climate_irt = mean(climate_irt, na.rm=TRUE),
  b_ResInd = mean(log_Elec_ResInd_Ratio, na.rm=TRUE),
  b_Polar = mean(Polarization, na.rm=TRUE),
  CensusRegion = CensusRegion[1]
), by = State]

end16 <- panel[Year %in% 2014:2016, .(
  e_climate_irt = mean(climate_irt, na.rm=TRUE),
  e_Mandates = mean(Pol_MandateCount, na.rm=TRUE),
  e_RPS = mean(RPS_binding, na.rm=TRUE),
  e_EERS = mean(EERS_target, na.rm=TRUE),
  e_ResInd = mean(log_Elec_ResInd_Ratio, na.rm=TRUE),
  e_Polar = mean(Polarization, na.rm=TRUE),
  e_Ideology = mean(Ideology, na.rm=TRUE),
  e_MassEcon = mean(mass_econ_con_est, na.rm=TRUE)
), by = State]

cs <- merge(base98, end16, by = "State")
cs[, `:=`(
  d_climate_irt = e_climate_irt - b_climate_irt,
  d_ResInd = e_ResInd - b_ResInd,
  d_Polar = e_Polar - b_Polar,
  d_Ideology = e_Ideology - b_Ideology
)]

# Standardize predictors for clean comparison of horse races
cs_preds <- c("b_Mfg", "b_EITE", "b_Light", "b_NonEITE", "b_Mining", "b_FossilEITE", "b_Knowledge", "b_TechMfgServ",
              "b_PrimaryMetals", "b_Chemicals", "b_PetroCoal", "b_Paper")
cs_outs <- c("e_climate_irt", "d_climate_irt", "e_Mandates", "e_RPS", "e_ResInd", "d_ResInd", "e_Polar", "d_Polar")

cs_res <- rbindlist(lapply(cs_outs, function(y) {
  rbindlist(lapply(cs_preds, function(x) {
    # Raw bivariate + controlled for baseline Ideology & MassEcon + Region FE
    x_sd <- sd(cs[[x]], na.rm=TRUE)
    m_raw <- lm(as.formula(paste0(y, " ~ I(", x, "/", x_sd, ")")), data = cs)
    m_ctrl <- lm(as.formula(paste0(y, " ~ I(", x, "/", x_sd, ") + b_Ideology + b_MassEcon + factor(CensusRegion)")), data = cs)
    s1 <- summary(m_raw)$coefficients
    s2 <- summary(m_ctrl)$coefficients
    data.table(
      outcome = y, predictor_1sd = x,
      b_raw = s1[2,1], p_raw = s1[2,4], r2_raw = summary(m_raw)$r.squared,
      b_ctrl = s2[2,1], p_ctrl = s2[2,4], r2_ctrl = summary(m_ctrl)$r.squared
    )
  }))
}))
fwrite(cs_res, file.path(base_dir, "awh/outputs/hunt13_03_angleB2_crosssection_obstruction.csv"))
print(cs_res[p_ctrl < 0.10 | p_raw < 0.05][order(outcome, p_ctrl)][, .(
  outcome, predictor_1sd,
  b_raw = round(b_raw, 3), p_raw = round(p_raw, 4), r2_raw = round(r2_raw, 3),
  b_ctrl = round(b_ctrl, 3), p_ctrl = round(p_ctrl, 4)
)], nrows = 55)

# Horse-race regressions: EITE vs Non-EITE Mfg vs Mining vs Knowledge predicting e_climate_irt, d_climate_irt, e_ResInd, d_ResInd
cat("\n=== HORSE RACE: EITE vs NON-EITE MFG vs MINING vs KNOWLEDGE ===\n")
for (y in c("e_climate_irt", "d_climate_irt", "e_ResInd", "d_ResInd", "e_Polar", "d_Polar")) {
  cat("\n--- Outcome:", y, "---\n")
  m <- lm(as.formula(paste0(y, " ~ scale(b_EITE) + scale(b_NonEITE) + scale(b_Mining) + scale(b_Knowledge) + scale(b_Ideology) + scale(b_MassEcon)")), data = cs)
  print(round(summary(m)$coefficients, 4))
}

# TEST 2B: Panel within-state & border-pair: Do lagged EITE / Light / Knowledge / Fossil+EITE shares predict climate_irt, Res-Ind ratio, Polarization?
pol_outcomes <- c("climate_irt", "Pol_MandateCount", "RPS_binding", "EERS_target", "log_Elec_ResInd_Ratio", "Polarization", "Ideology")
struct_preds <- c("GDPShare_MfgTot", "GDPShare_EITE5_avail", "GDPShare_Light4_avail", "GDPShare_NonEITE_Mfg_strict",
                  "GDPShare_MiningTot", "GDPShare_FossilPlusEITE", "GDPShare_Knowledge", "GDPShare_TechMfgAndServ",
                  "GDPShare_PrimaryMetals", "GDPShare_Chemicals", "GDPShare_PetroCoal", "GDPShare_Paper", "GDPShare_CompElec")

res_B2_panel <- list(); k <- 1
for (y in pol_outcomes) {
  for (x in struct_preds) {
    dt_tmp <- copy(panel)
    setorder(dt_tmp, State, Year)
    dt_tmp[, x_lag1 := shift(get(x), 1, type="lag"), by = State]
    bp_tmp <- copy(bp_panel)
    setorder(bp_tmp, PairID, State, Year)
    bp_tmp[, x_lag1 := shift(get(x), 1, type="lag"), by = .(PairID, State)]
    
    # Standardize x_lag1 by its full discovery SD so coefficients are per-1SD
    sdx <- sd(dt_tmp$x_lag1, na.rm=TRUE)
    dt_tmp[, x_lag1_z := x_lag1 / sdx]
    bp_tmp[, x_lag1_z := x_lag1 / sdx]
    
    m1 <- tryCatch(feols(as.formula(paste0(y, " ~ x_lag1_z | State + Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
    m2 <- tryCatch(feols(as.formula(paste0(y, " ~ x_lag1_z + UnifiedRep_lag1 + UnifiedDem_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 | State + Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
    m3 <- tryCatch(feols(as.formula(paste0(y, " ~ x_lag1_z + UnifiedRep_lag1 + UnifiedDem_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 | State + CensusRegion^Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
    m4 <- tryCatch(feols(as.formula(paste0(y, " ~ x_lag1_z | State[Year] + Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
    m5 <- tryCatch(feols(as.formula(paste0(y, " ~ x_lag1_z + UnifiedRep_lag1 + UnifiedDem_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 | PairID^Year + State")), data = bp_tmp, cluster = ~State + PairID), error = function(e) NULL)
    
    r1 <- extract_coef(m1, "x_lag1_z"); r2 <- extract_coef(m2, "x_lag1_z")
    r3 <- extract_coef(m3, "x_lag1_z"); r4 <- extract_coef(m4, "x_lag1_z"); r5 <- extract_coef(m5, "x_lag1_z")
    res_B2_panel[[k]] <- data.table(
      outcome = y, pred_lag1 = x,
      b_twfe = r1$b, p_twfe = r1$p,
      b_ctrl = r2$b, p_ctrl = r2$p,
      b_regyr = r3$b, p_regyr = r3$p,
      b_trend = r4$b, p_trend = r4$p,
      b_bp = r5$b, p_bp = r5$p
    )
    k <- k + 1
  }
}
res_B2_dt <- rbindlist(res_B2_panel)
fwrite(res_B2_dt, file.path(base_dir, "awh/outputs/hunt13_03_angleB2_panel_obstruction.csv"))

cat("\n=== ANGLE B TEST 2B: PANEL (WITHIN-STATE) SECTOR SHARE -> POLITICS & CARVE-OUTS (p_ctrl < 0.05 or p_bp < 0.05) ===\n")
print(res_B2_dt[p_ctrl < 0.05 | p_regyr < 0.05 | p_bp < 0.05][order(outcome, p_ctrl)][, .(
  outcome, pred_lag1,
  b_twfe = round(b_twfe, 4), p_twfe = round(p_twfe, 4),
  b_ctrl = round(b_ctrl, 4), p_ctrl = round(p_ctrl, 4),
  b_regyr = round(b_regyr, 4), p_regyr = round(p_regyr, 4),
  b_trend = round(b_trend, 4), p_trend = round(p_trend, 4),
  b_bp = round(b_bp, 4), p_bp = round(p_bp, 4)
)], nrows = 60)
