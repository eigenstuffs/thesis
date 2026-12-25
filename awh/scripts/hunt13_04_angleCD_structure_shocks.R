# hunt13_04_angleCD_structure_shocks.R
# Angle C: Full Sectoral Structural Transformation (1998-2016) -> Climate Politics
# Angle D: Energy/Fracking/Coal-by-Rail Sectoral Shocks (MiningSupport, Pipeline, Rail, Truck, OilGasExt, MiningExOG) -> Legislatures, Polarization, Climate Policy
# STRICT DISCOVERY LOCK: 40 Discovery states, Year <= 2016 ONLY!
suppressPackageStartupMessages({
  library(data.table)
  library(fixest)
})
setFixest_notes(FALSE)

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
panel <- readRDS(file.path(base_dir, "awh/outputs/hunt13_disc_panel.rds"))
stopifnot(uniqueN(panel$State) == 40, max(panel$Year) <= 2016)

# Also pull ALL 92 SAGDP2N industries (current-dollar GDP shares) for a full-economy Angle C scan!
holdout <- fread(file.path(base_dir, "awh/logs/holdout_split.csv"))
disc_states <- sort(holdout[holdout_state == FALSE, State])
st_map <- data.table(GeoName = state.name, State = state.abb)
disc_years <- as.character(1998:2016)

gdp_raw <- fread(file.path(base_dir, "awh/data_cache/repo_data/replication/outcome_data/StateGDP/SAGDP2N__ALL_AREAS_1997_2021.csv"),
                 colClasses = "character", fill = TRUE)
gdp_raw <- merge(gdp_raw, st_map, by = "GeoName")[State %in% disc_states]
gdp_raw[, LineCode := as.integer(LineCode)]
keep_cols <- c("State", "LineCode", "Description", intersect(disc_years, names(gdp_raw)))
gdp_all_long <- melt(gdp_raw[, ..keep_cols], id.vars = c("State", "LineCode", "Description"),
                     variable.name = "Year", value.name = "raw_val", variable.factor = FALSE)
gdp_all_long[, Year := as.integer(Year)]
gdp_all_long[, val := suppressWarnings(as.numeric(trimws(raw_val)))]

# Compute GDP share for every single SAGDP2N line (LineCode 3..86)
tot_gdp <- gdp_all_long[LineCode == 1, .(State, Year, AllInd_GDP = val)]
gdp_all_long <- merge(gdp_all_long, tot_gdp, by = c("State", "Year"))
gdp_all_long[, gdp_share := val / AllInd_GDP]

# Load 72 Discovery border pairs
borders <- fread(file.path(base_dir, "awh/data_cache/state_borders.csv"))
disc_borders <- borders[State1 %in% disc_states & State2 %in% disc_states]
stopifnot(nrow(disc_borders) == 72)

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
# ANGLE C: ALL ~80 BEA INDUSTRIES STRUCTURAL SHIFT -> CLIMATE POLICY
# Controlling for Partisanship (UnifiedRep, UnifiedDem, Ideology) + Mass Opinion (mass_econ, mass_cult)
# ==============================================================================
cat("=== ANGLE C: FULL BEA INDUSTRY SCAN -> CLIMATE POLICY ===\n")

# Restrict to lines with >= 700 non-NA obs in discovery (almost all of SAGDP2N!)
line_info <- gdp_all_long[LineCode >= 3 & LineCode <= 86, .(
  n_ok = sum(!is.na(gdp_share)),
  mean_sh = mean(gdp_share, na.rm=TRUE),
  sd_sh = sd(gdp_share, na.rm=TRUE),
  Description = Description[1]
), by = LineCode][n_ok >= 700 & sd_sh > 0]

cat("Scanning", nrow(line_info), "BEA GDP industries across climate_irt, RPS_binding, EERS_target, Pol_MandateCount...\n")

angleC_outs <- c("climate_irt", "RPS_binding", "EERS_target", "Pol_MandateCount")
c_res_list <- list(); idx <- 1

for (i in seq_len(nrow(line_info))) {
  lc <- line_info$LineCode[i]
  desc <- line_info$Description[i]
  sh_dt <- gdp_all_long[LineCode == lc, .(State, Year, sh = gdp_share)]
  setorder(sh_dt, State, Year)
  sh_dt[, sh_lag1 := shift(sh, 1, type = "lag"), by = State]
  sh_dt[, sh_lead1 := shift(sh, 1, type = "lead"), by = State]
  sh_dt[, sh_lead2 := shift(sh, 2, type = "lead"), by = State]
  sd_sh <- sd(sh_dt$sh_lag1, na.rm = TRUE)
  sh_dt[, `:=`(x_z = sh_lag1 / sd_sh, x_lead1_z = sh_lead1 / sd_sh, x_lead2_z = sh_lead2 / sd_sh)]
  
  dt_m <- merge(panel[, .(State, Year, CensusRegion, climate_irt, RPS_binding, EERS_target, Pol_MandateCount,
                          UnifiedRep_lag1, UnifiedDem_lag1, Ideology_lag1, mass_econ_con_lag1, mass_cult_con_lag1,
                          log_RealGDP_pc)],
                sh_dt, by = c("State", "Year"))
  
  bp_m1 <- merge(disc_borders[, .(PairID, State = State1)], dt_m, by = "State", allow.cartesian = TRUE)
  bp_m2 <- merge(disc_borders[, .(PairID, State = State2)], dt_m, by = "State", allow.cartesian = TRUE)
  bp_m <- rbindlist(list(bp_m1, bp_m2))
  
  for (y in angleC_outs) {
    m_twfe <- tryCatch(feols(as.formula(paste0(y, " ~ x_z | State + Year")), data = dt_m, cluster = ~State), error = function(e) NULL)
    m_ctrl <- tryCatch(feols(as.formula(paste0(y, " ~ x_z + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | State + Year")),
                             data = dt_m, cluster = ~State), error = function(e) NULL)
    m_regyr <- tryCatch(feols(as.formula(paste0(y, " ~ x_z + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | State + CensusRegion^Year")),
                              data = dt_m, cluster = ~State), error = function(e) NULL)
    m_trend <- tryCatch(feols(as.formula(paste0(y, " ~ x_z + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 | State[Year] + Year")),
                              data = dt_m, cluster = ~State), error = function(e) NULL)
    m_bp <- tryCatch(feols(as.formula(paste0(y, " ~ x_z + UnifiedRep_lag1 + UnifiedDem_lag1 + Ideology_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 + log_RealGDP_pc | PairID^Year + State")),
                           data = bp_m, cluster = ~State + PairID), error = function(e) NULL)
    m_lead <- tryCatch(feols(as.formula(paste0(y, " ~ x_z + x_lead1_z + UnifiedRep_lag1 + UnifiedDem_lag1 + mass_econ_con_lag1 + mass_cult_con_lag1 | State + Year")),
                             data = dt_m, cluster = ~State), error = function(e) NULL)
    
    r1 <- extract_coef(m_twfe, "x_z")
    r2 <- extract_coef(m_ctrl, "x_z")
    r3 <- extract_coef(m_regyr, "x_z")
    r4 <- extract_coef(m_trend, "x_z")
    r5 <- extract_coef(m_bp, "x_z")
    rl <- extract_coef(m_lead, "x_lead1_z")
    
    c_res_list[[idx]] <- data.table(
      outcome = y, LineCode = lc, Industry = desc,
      mean_share = round(line_info$mean_sh[i], 4),
      b_twfe = r1$b, p_twfe = r1$p,
      b_ctrl = r2$b, se_ctrl = r2$se, p_ctrl = r2$p,
      b_regyr = r3$b, p_regyr = r3$p,
      b_trend = r4$b, p_trend = r4$p,
      b_bp = r5$b, p_bp = r5$p,
      b_lead1 = rl$b, p_lead1 = rl$p
    )
    idx <- idx + 1
  }
}

res_C <- rbindlist(c_res_list)
fwrite(res_C, file.path(base_dir, "awh/outputs/hunt13_04_angleC_full_industry_scan.csv"))

# Also test Long-Difference (1998-2000 -> 2014-2016) structural shift across all 80 industries!
cat("\n=== ANGLE C TOP HITS (p_ctrl < 0.05 AND p_bp < 0.05, sorted by p_ctrl) ===\n")
print(res_C[p_ctrl < 0.05 & p_bp < 0.05][order(outcome, p_ctrl)][, .(
  outcome, LineCode, Ind = substr(Industry, 1, 35),
  b_ctrl = round(b_ctrl, 3), p_ctrl = round(p_ctrl, 4),
  b_regyr = round(b_regyr, 3), p_regyr = round(p_regyr, 4),
  b_trend = round(b_trend, 3), p_trend = round(p_trend, 4),
  b_bp = round(b_bp, 3), p_bp = round(p_bp, 4),
  p_lead1 = round(p_lead1, 3)
)], nrows = 60)

cat("\n=== ANGLE C STRONGEST ON CLIMATE_IRT (top 20 by |t_ctrl|) ===\n")
print(res_C[outcome == "climate_irt"][order(p_ctrl)][1:20, .(
  LineCode, Ind = substr(Industry, 1, 38),
  b_twfe = round(b_twfe, 3), p_twfe = round(p_twfe, 4),
  b_ctrl = round(b_ctrl, 3), p_ctrl = round(p_ctrl, 4),
  b_regyr = round(b_regyr, 3), p_regyr = round(p_regyr, 4),
  b_trend = round(b_trend, 3), p_trend = round(p_trend, 4),
  b_bp = round(b_bp, 3), p_bp = round(p_bp, 4),
  p_lead1 = round(p_lead1, 3)
)])

# ==============================================================================
# ANGLE D: SECTORAL PAY & EMPLOYMENT & GDP SHOCKS FROM ENERGY / FRACKING / RAIL
# MiningSupport (fracking/drilling), OilGasExt, MiningExOG (coal/metals), PipelineTrans, RailTrans, TruckTrans
# Test BOTH: (D1) Energy prices / Coal & Gas production -> Sectoral GDP/Jobs/Wages
#            (D2) Sectoral GDP/Jobs/Wage Shocks -> State Legislatures, Polarization, Ideology, Climate Policy!
# ==============================================================================
cat("\n=== ANGLE D: FOSSIL / DRILLING / PIPELINE / RAIL / TRUCK POLITICAL-ECONOMY FEEDBACKS ===\n")

d_sectors <- c("MiningSupport", "OilGasExt", "MiningExOG", "PipelineTrans", "RailTrans", "TruckTrans", "AirTrans")
d_metrics <- c("GDPShare_", "log_RealGDPpc_", "EMPShare_", "log_EMPpc_", "log_CompPerJob_", "LaborShare_")
d_preds <- intersect(as.vector(outer(d_metrics, d_sectors, paste0)), names(panel))

d_pol_outs <- c("Polarization", "Ideology", "Reps", "Dems", "UnifiedRep", "UnifiedDem",
                "climate_irt", "Pol_MandateCount", "RPS_binding", "log_Elec_ResInd_Ratio", "mass_econ_con_est")

d_res_list <- list(); idx <- 1
for (y in d_pol_outs) {
  for (x in d_preds) {
    dt_tmp <- copy(panel)
    setorder(dt_tmp, State, Year)
    dt_tmp[, `:=`(
      x_lag1 = shift(get(x), 1, type = "lag"),
      x_lead1 = shift(get(x), 1, type = "lead"),
      x_lead2 = shift(get(x), 2, type = "lead")
    ), by = State]
    if (sum(!is.na(dt_tmp$x_lag1) & !is.na(dt_tmp[[y]])) < 350) next
    sdx <- sd(dt_tmp$x_lag1, na.rm = TRUE)
    if (is.na(sdx) || sdx == 0) next
    dt_tmp[, `:=`(x_z = x_lag1 / sdx, xl1_z = x_lead1 / sdx, xl2_z = x_lead2 / sdx)]
    
    bp_tmp <- copy(bp_panel)
    setorder(bp_tmp, PairID, State, Year)
    bp_tmp[, x_z := shift(get(x), 1, type = "lag") / sdx, by = .(PairID, State)]
    
    m1 <- tryCatch(feols(as.formula(paste0(y, " ~ x_z | State + Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
    m2 <- tryCatch(feols(as.formula(paste0(y, " ~ x_z | State + CensusRegion^Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
    m3 <- tryCatch(feols(as.formula(paste0(y, " ~ x_z | State[Year] + Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
    m4 <- tryCatch(feols(as.formula(paste0(y, " ~ x_z | PairID^Year + State")), data = bp_tmp, cluster = ~State + PairID), error = function(e) NULL)
    ml1 <- tryCatch(feols(as.formula(paste0(y, " ~ x_z + xl1_z | State + Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
    ml2 <- tryCatch(feols(as.formula(paste0(y, " ~ x_z + xl2_z | State + Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
    
    r1 <- extract_coef(m1, "x_z"); r2 <- extract_coef(m2, "x_z"); r3 <- extract_coef(m3, "x_z"); r4 <- extract_coef(m4, "x_z")
    rl1 <- extract_coef(ml1, "xl1_z"); rl2 <- extract_coef(ml2, "xl2_z"); rx1 <- extract_coef(ml1, "x_z")
    
    d_res_list[[idx]] <- data.table(
      outcome = y, predictor_lag1 = x, n = r1$n,
      b_twfe = r1$b, se_twfe = r1$se, p_twfe = r1$p,
      b_regyr = r2$b, p_regyr = r2$p,
      b_trend = r3$b, p_trend = r3$p,
      b_bp = r4$b, p_bp = r4$p,
      b_wLead1 = rx1$b, p_wLead1 = rx1$p,
      b_lead1 = rl1$b, p_lead1 = rl1$p,
      b_lead2 = rl2$b, p_lead2 = rl2$p
    )
    idx <- idx + 1
  }
}

res_D <- rbindlist(d_res_list)
fwrite(res_D, file.path(base_dir, "awh/outputs/hunt13_04_angleD_sector_shocks_to_politics.csv"))

cat("\n=== ANGLE D TOP HITS (p_twfe < 0.05 AND (p_regyr < 0.05 OR p_trend < 0.05 OR p_bp < 0.05)) ===\n")
print(res_D[p_twfe < 0.05 & (p_regyr < 0.05 | p_trend < 0.05 | p_bp < 0.05)][order(p_trend, p_twfe)][, .(
  outcome, predictor_lag1, n,
  b_twfe = round(b_twfe, 4), p_twfe = round(p_twfe, 4),
  b_regyr = round(b_regyr, 4), p_regyr = round(p_regyr, 4),
  b_trend = round(b_trend, 4), p_trend = round(p_trend, 4),
  b_bp = round(b_bp, 4), p_bp = round(p_bp, 4),
  p_lead1 = round(p_lead1, 3), p_lead2 = round(p_lead2, 3)
)], nrows = 65)

# Also check D1: Energy/Fossil production shocks (log CoalProd, log GasProd, log OilProd, Gas_Coal_PriceRatio) -> MiningSupport, Pipeline, Rail wages/GDP/jobs!
cat("\n=== ANGLE D1: ENERGY/FOSSIL PRODUCTION & PRICES -> DRILLING/PIPELINE/RAIL/TRUCK ===\n")
panel[, `:=`(
  log_CoalProd = log(CoalProd_pc_MMBtu + 1),
  log_GasProd = log(GasProd_pc_MMBtu + 1),
  log_OilProd = log(OilProd_pc_MMBtu + 1),
  log_GasCoalRatio = log(Gas_Coal_PriceRatio),
  log_MotorGas = log(Price_MotorGas)
)]
d1_treats <- c("log_CoalProd", "log_GasProd", "log_OilProd", "log_GasCoalRatio", "log_MotorGas", "Gen_Coal_Share")
d1_outs <- intersect(c(paste0("log_RealGDPpc_", d_sectors), paste0("log_EMPpc_", d_sectors), paste0("log_CompPerJob_", d_sectors)), names(panel))
d1_list <- list(); idx <- 1
for (y in d1_outs) {
  for (x in d1_treats) {
    m1 <- tryCatch(feols(as.formula(paste0(y, " ~ ", x, " | State + Year")), data = panel, cluster = ~State), error = function(e) NULL)
    m2 <- tryCatch(feols(as.formula(paste0(y, " ~ ", x, " | State + CensusRegion^Year")), data = panel, cluster = ~State), error = function(e) NULL)
    m3 <- tryCatch(feols(as.formula(paste0(y, " ~ ", x, " | State[Year] + Year")), data = panel, cluster = ~State), error = function(e) NULL)
    r1 <- extract_coef(m1, x); r2 <- extract_coef(m2, x); r3 <- extract_coef(m3, x)
    d1_list[[idx]] <- data.table(outcome = y, treatment = x, n = r1$n,
                                 b_twfe = r1$b, p_twfe = r1$p, b_regyr = r2$b, p_regyr = r2$p, b_trend = r3$b, p_trend = r3$p)
    idx <- idx + 1
  }
}
res_D1 <- rbindlist(d1_list)
fwrite(res_D1, file.path(base_dir, "awh/outputs/hunt13_04_angleD1_energy_on_sectors.csv"))
print(res_D1[p_twfe < 0.01 & p_trend < 0.05][order(p_trend)][, .(
  outcome, treatment, n,
  b_twfe = round(b_twfe, 4), p_twfe = round(p_twfe, 4),
  b_regyr = round(b_regyr, 4), p_regyr = round(p_regyr, 4),
  b_trend = round(b_trend, 4), p_trend = round(p_trend, 4)
)], nrows = 35)
