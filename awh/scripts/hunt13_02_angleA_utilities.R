# hunt13_02_angleA_utilities.R
# Angle A: The Political Economy of Regulated Utility Rents
# STRICT DISCOVERY LOCK: 40 Discovery states, Year <= 2016 ONLY!
suppressPackageStartupMessages({
  library(data.table)
  library(fixest)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
panel <- readRDS(file.path(base_dir, "awh/outputs/hunt13_disc_panel.rds"))
stopifnot(uniqueN(panel$State) == 40, max(panel$Year) <= 2016)

# First inspect exact values of UtilityDereg, ElecDecoup, GasDecoup, EERS, RPS
cat("=== EXACT VALUES OF POLICY VARIABLES ===\n")
cat("UtilityDereg switches:\n")
print(panel[, .(yr_min = min(Year), yr_max = max(Year), min_d = min(UtilityDereg), max_d = max(UtilityDereg),
                yr_on = ifelse(any(UtilityDereg==1), min(Year[UtilityDereg==1]), NA_integer_),
                yr_off = ifelse(any(UtilityDereg==1) & any(UtilityDereg==0 & Year > min(Year[UtilityDereg==1])),
                                min(Year[UtilityDereg==0 & Year > min(Year[UtilityDereg==1])]), NA_integer_)),
            by = State][max_d == 1])

cat("\nElecDecoup value counts:\n")
print(table(panel$ElecDecoup, useNA = "ifany"))
cat("\nGasDecoup value counts:\n")
print(table(panel$GasDecoup, useNA = "ifany"))
cat("\nRPS_w4 value counts:\n")
print(table(panel$RPS_w4, useNA = "ifany"))

# Create binary & ordinal versions of decoupling and clean lags/leads
setorder(panel, State, Year)
panel[, `:=`(
  ElecDecoup_any = as.numeric(ElecDecoup > 0),
  ElecDecoup_full = as.numeric(ElecDecoup >= 2), # check what 1,2,3 are!
  ElecDecoup_3 = as.numeric(ElecDecoup == 3),
  GasDecoup_any = as.numeric(GasDecoup > 0),
  GasDecoup_full = as.numeric(GasDecoup >= 2),
  GasDecoup_3 = as.numeric(GasDecoup == 3),
  log_Util_CapSurplus_pc = ifelse(Util_CapSurplus_MUSD > 0, log((Util_CapSurplus_MUSD * 1e6) / (Pop_Thousands * 1000)), NA_real_),
  log_Util_GDP_Share = log(Util_GDP_Share),
  log_Util_Jobs_Share = log(Util_Jobs_Share)
)]

# Check transitions of ElecDecoup values (0 -> 1 -> 2 -> 3?)
cat("\nElecDecoup transitions (State-level max and unique values):\n")
print(panel[ElecDecoup > 0, .(vals = paste(sort(unique(ElecDecoup)), collapse=","),
                              first_pos = min(Year), first_3 = ifelse(any(ElecDecoup==3), min(Year[ElecDecoup==3]), NA_integer_)),
            by = State][order(first_pos)], nrows = 35)

# Load 72 discovery border pairs and build stacked pair-panel
borders <- fread(file.path(base_dir, "awh/data_cache/state_borders.csv"))
disc_states <- unique(panel$State)
disc_borders <- borders[State1 %in% disc_states & State2 %in% disc_states]
stopifnot(nrow(disc_borders) == 72)

bp1 <- merge(disc_borders[, .(PairID, State = State1)], panel, by = "State", allow.cartesian = TRUE)
bp2 <- merge(disc_borders[, .(PairID, State = State2)], panel, by = "State", allow.cartesian = TRUE)
bp_panel <- rbindlist(list(bp1, bp2))
setorder(bp_panel, PairID, State, Year)

# Outcomes for Utilities
outcomes <- c(
  "log_Util_GDP_pc",
  "log_Util_Jobs_pc",
  "log_Util_Comp_per_Job",
  "log_Util_GDP_per_Job",
  "Util_Labor_Share",
  "log_Util_Rel_Comp_per_Job",
  "log_Util_CapSurplus_pc",
  "Util_GDP_Share",
  "Util_Jobs_Share"
)

# Treatments to scan (contemporaneous and lag1 where appropriate)
# Note: EverDeregulated is time-invariant, so test EverDeregulated x Post / Year interaction AND time-varying UtilityDereg
treatments <- c(
  "UtilityDereg",
  "UtilityDereg_lag1",
  "ElecDecoup",
  "ElecDecoup_any",
  "ElecDecoup_3",
  "GasDecoup",
  "GasDecoup_any",
  "EERS_bin",
  "EERS_target",
  "RPS_bin",
  "RPS_binding",
  "climate_irt",
  "UnifiedRep",
  "UnifiedDem",
  "UnifiedRep_lag1",
  "UnifiedDem_lag1",
  "log_Price_Elec_All",
  "log_Price_Elec_Res",
  "log_Price_Elec_Ind",
  "log_Elec_ResInd_Ratio"
)

# Helper to extract coefficient safely
extract_coef <- function(mod, term) {
  if (is.null(mod)) return(list(b = NA_real_, se = NA_real_, p = NA_real_, n = NA_integer_))
  ct <- coeftable(mod)
  if (!(term %in% rownames(ct))) return(list(b = NA_real_, se = NA_real_, p = NA_real_, n = nobs(mod)))
  list(b = ct[term, 1], se = ct[term, 2], p = ct[term, 4], n = nobs(mod))
}

run_battery <- function(dt, bp_dt, y, x) {
  # Build lead1 and lead2 of x dynamically
  dt_tmp <- copy(dt)
  setorder(dt_tmp, State, Year)
  dt_tmp[, `:=`(
    x_lead1 = shift(get(x), 1, type = "lead"),
    x_lead2 = shift(get(x), 2, type = "lead")
  ), by = State]
  
  f_twfe <- as.formula(paste0(y, " ~ ", x, " | State + Year"))
  f_regyr <- as.formula(paste0(y, " ~ ", x, " | State + CensusRegion^Year"))
  f_trend <- as.formula(paste0(y, " ~ ", x, " | State[Year] + Year"))
  f_bp <- as.formula(paste0(y, " ~ ", x, " | PairID^Year + State"))
  f_lead1 <- as.formula(paste0(y, " ~ ", x, " + x_lead1 | State + Year"))
  f_lead2 <- as.formula(paste0(y, " ~ ", x, " + x_lead2 | State + Year"))
  # Also pure placebo: Y_t ~ X_{t+1} | State + Year (for states/years before switch? Wait: standard joint test Y ~ X + X_lead1 AND marginal Y ~ X_lead1)
  
  m_twfe <- tryCatch(feols(f_twfe, data = dt_tmp, cluster = ~State), error = function(e) NULL)
  m_regyr <- tryCatch(feols(f_regyr, data = dt_tmp, cluster = ~State), error = function(e) NULL)
  m_trend <- tryCatch(feols(f_trend, data = dt_tmp, cluster = ~State), error = function(e) NULL)
  m_bp <- tryCatch(feols(f_bp, data = bp_dt, cluster = ~State + PairID), error = function(e) NULL)
  m_l1 <- tryCatch(feols(f_lead1, data = dt_tmp, cluster = ~State), error = function(e) NULL)
  m_l2 <- tryCatch(feols(f_lead2, data = dt_tmp, cluster = ~State), error = function(e) NULL)
  
  r_twfe <- extract_coef(m_twfe, x)
  r_regyr <- extract_coef(m_regyr, x)
  r_trend <- extract_coef(m_trend, x)
  r_bp <- extract_coef(m_bp, x)
  r_l1_x <- extract_coef(m_l1, x)
  r_l1_p <- extract_coef(m_l1, "x_lead1")
  r_l2_p <- extract_coef(m_l2, "x_lead2")
  
  data.table(
    outcome = y, treatment = x, n = r_twfe$n,
    b_twfe = r_twfe$b, se_twfe = r_twfe$se, p_twfe = r_twfe$p,
    b_regyr = r_regyr$b, se_regyr = r_regyr$se, p_regyr = r_regyr$p,
    b_trend = r_trend$b, se_trend = r_trend$se, p_trend = r_trend$p,
    b_bp = r_bp$b, se_bp = r_bp$se, p_bp = r_bp$p,
    b_wLead1 = r_l1_x$b, p_wLead1 = r_l1_x$p,
    b_lead1 = r_l1_p$b, p_lead1 = r_l1_p$p,
    b_lead2 = r_l2_p$b, p_lead2 = r_l2_p$p
  )
}

res_list <- list()
idx <- 1
for (y in outcomes) {
  for (x in treatments) {
    res_list[[idx]] <- run_battery(panel, bp_panel, y, x)
    idx <- idx + 1
  }
}
res_A <- rbindlist(res_list)
fwrite(res_A, file.path(base_dir, "awh/outputs/hunt13_02_angleA_utilities_scan.csv"))

# Print top hits (p_twfe < 0.05 OR p_regyr < 0.05 OR p_trend < 0.05)
hits_A <- res_A[p_twfe < 0.05 | p_regyr < 0.05 | p_trend < 0.05 | p_bp < 0.05][order(p_twfe)]
cat("\n=== ANGLE A TOP HITS (p < 0.05 in any spec, sorted by p_twfe) ===\n")
print(hits_A[, .(
  outcome, treatment,
  b_twfe = round(b_twfe, 4), p_twfe = round(p_twfe, 4),
  b_regyr = round(b_regyr, 4), p_regyr = round(p_regyr, 4),
  b_trend = round(b_trend, 4), p_trend = round(p_trend, 4),
  b_bp = round(b_bp, 4), p_bp = round(p_bp, 4),
  p_lead1 = round(p_lead1, 3), p_lead2 = round(p_lead2, 3)
)], nrows = 60)

# Also check EverDeregulated x Year trend (did deregulated states diverge over 1998-2016 in Util outcomes?)
cat("\n=== EVER DEREGULATED x LINEAR TIME TREND (1998-2016) ===\n")
panel[, t_yr := Year - 1998]
ed_res <- rbindlist(lapply(outcomes, function(y) {
  m1 <- feols(as.formula(paste0(y, " ~ EverDeregulated:t_yr | State + Year")), data = panel, cluster = ~State)
  m2 <- feols(as.formula(paste0(y, " ~ EverDeregulated:t_yr | State + CensusRegion^Year")), data = panel, cluster = ~State)
  r1 <- extract_coef(m1, "EverDeregulated:t_yr")
  r2 <- extract_coef(m2, "EverDeregulated:t_yr")
  data.table(outcome = y, b_twfe = round(r1$b, 5), p_twfe = round(r1$p, 4),
             b_regyr = round(r2$b, 5), p_regyr = round(r2$p, 4))
}))
print(ed_res)
fwrite(ed_res, file.path(base_dir, "awh/outputs/hunt13_02_everdereg_trends.csv"))

# Also check reverse direction: Do Utility Rents / Labor Share / GDP Share predict Climate Policy / Decoupling / Res-Ind Ratio?
cat("\n=== REVERSE CHECK: DO UTILITY RENTS / LABOR SHARE PREDICT CLIMATE POLICY & CARVE-OUTS? ===\n")
pol_outs <- c("climate_irt", "ElecDecoup", "RPS_binding", "EERS_target", "Pol_MandateCount", "log_Elec_ResInd_Ratio", "log_Price_Elec_Res", "log_Price_Elec_Ind")
util_preds <- c("Util_Labor_Share", "log_Util_GDP_per_Job", "log_Util_Comp_per_Job", "Util_GDP_Share", "Util_Jobs_Share", "log_Util_GDP_pc")
rev_list <- list()
k <- 1
for (py in pol_outs) {
  for (ux in util_preds) {
    # lag ux by 1
    dt_tmp <- copy(panel)
    setorder(dt_tmp, State, Year)
    dt_tmp[, ux_lag1 := shift(get(ux), 1, type = "lag"), by = State]
    bp_tmp <- copy(bp_panel)
    setorder(bp_tmp, PairID, State, Year)
    bp_tmp[, ux_lag1 := shift(get(ux), 1, type = "lag"), by = .(PairID, State)]
    
    m1 <- tryCatch(feols(as.formula(paste0(py, " ~ ux_lag1 | State + Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
    m2 <- tryCatch(feols(as.formula(paste0(py, " ~ ux_lag1 | State + CensusRegion^Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
    m3 <- tryCatch(feols(as.formula(paste0(py, " ~ ux_lag1 | State[Year] + Year")), data = dt_tmp, cluster = ~State), error = function(e) NULL)
    m4 <- tryCatch(feols(as.formula(paste0(py, " ~ ux_lag1 | PairID^Year + State")), data = bp_tmp, cluster = ~State + PairID), error = function(e) NULL)
    r1 <- extract_coef(m1, "ux_lag1"); r2 <- extract_coef(m2, "ux_lag1")
    r3 <- extract_coef(m3, "ux_lag1"); r4 <- extract_coef(m4, "ux_lag1")
    rev_list[[k]] <- data.table(
      pol_out = py, util_pred_lag1 = ux,
      b_twfe = r1$b, p_twfe = r1$p,
      b_regyr = r2$b, p_regyr = r2$p,
      b_trend = r3$b, p_trend = r3$p,
      b_bp = r4$b, p_bp = r4$p
    )
    k <- k + 1
  }
}
rev_dt <- rbindlist(rev_list)
fwrite(rev_dt, file.path(base_dir, "awh/outputs/hunt13_02_angleA_reverse_util_to_policy.csv"))
print(rev_dt[p_twfe < 0.05 | p_regyr < 0.05 | p_trend < 0.05][order(p_twfe)][, .(
  pol_out, util_pred_lag1,
  b_twfe = round(b_twfe, 4), p_twfe = round(p_twfe, 4),
  b_regyr = round(b_regyr, 4), p_regyr = round(p_regyr, 4),
  b_trend = round(b_trend, 4), p_trend = round(p_trend, 4),
  b_bp = round(b_bp, 4), p_bp = round(p_bp, 4)
)], nrows = 35)
