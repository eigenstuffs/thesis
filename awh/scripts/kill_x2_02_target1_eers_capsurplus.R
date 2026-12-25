#!/usr/bin/env Rscript
# ==============================================================================
# kill_x2_02_target1_eers_capsurplus.R
# Hostile Reviewer 2 Kill-Tester X2 — TARGET 1 (X2a):
# Asymmetric Regulated-Utility Capital Surplus Incidence
# (EERS Crushes Util_CapSurplus_pc & Raises Util_Labor_Share in Regulated PUC
# States Only, While RPS Does Nothing)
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

# Clean EERS sample: 2000-2020 (since EERS_target is observed 2000-2020)
# Always-treated EERS states: TX (2000), VT (2000)
p20 <- copy(panel[Year >= 2000])
p20[, coh_eers := fifelse(yr_EERS == 0 | eers_always, 10000L, yr_EERS)]
p20[, coh_rps  := fifelse(yr_RPS == 0  | rps_always,  10000L, yr_RPS)]
p20[, holdout_B := as.integer(Year >= 2017)]
p20[, holdout_A := as.integer(holdout_state)]

# Build 107 border-pair stacked panel (2000-2020)
st_meta <- unique(p20[, .(State, CensusRegion, EverDeregulated, holdout_state, yr_EERS, eers_always, yr_RPS, rps_always)])
build_bp <- function(dt, b_dt) {
  adj <- rbindlist(list(
    b_dt[, .(PairID, State = State1, Partner = State2)],
    b_dt[, .(PairID, State = State2, Partner = State1)]
  ))
  m <- merge(adj, dt, by = "State", allow.cartesian = TRUE)
  pm <- st_meta[, .(Partner = State, PartnerDereg = EverDeregulated, PartnerHA = holdout_state,
                    PartnerEERSAlways = eers_always, PartnerRPSAlways = rps_always)]
  m <- merge(m, pm, by = "Partner", all.x = TRUE)
  m[, `:=`(
    pair_regime = fifelse(EverDeregulated == 0 & PartnerDereg == 0, "Both_Regulated",
                  fifelse(EverDeregulated == 1 & PartnerDereg == 1, "Both_Deregulated", "Cross_Regime")),
    touches_HA  = (holdout_state | PartnerHA)
  )]
  setorder(m, PairID, State, Year)
  m
}

bp20 <- build_bp(p20, borders)

# Helpers
get_sunab <- function(fml, dt, cl) {
  m <- tryCatch(feols(fml, data = dt, cluster = cl), error = function(e) NULL)
  if (is.null(m)) return(list(b = NA_real_, se = NA_real_, p = NA_real_, n = NA_integer_, pre_max_p = NA_real_, pre_joint_p = NA_real_))
  att <- tryCatch(summary(m, agg = "att")$coeftable, error = function(e) NULL)
  if (is.null(att) || nrow(att) == 0) return(list(b = NA_real_, se = NA_real_, p = NA_real_, n = nobs(m), pre_max_p = NA_real_, pre_joint_p = NA_real_))
  ct <- as.data.table(coeftable(m), keep.rownames = "term")
  ct[, rel := suppressWarnings(as.integer(gsub("Year::", "", term)))]
  pre <- ct[!is.na(rel) & rel >= -4 & rel <= -2]
  pre_min_p <- if (nrow(pre) > 0) min(pre$`Pr(>|t|)`, na.rm = TRUE) else NA_real_
  pre_terms <- pre$term
  pre_jp <- NA_real_
  if (length(pre_terms) >= 2) {
    w <- tryCatch(wald(m, keep = paste0("^Year::(", paste(pre$rel, collapse = "|"), ")$"), print = FALSE), error = function(e) NULL)
    if (!is.null(w)) {
      if (is.list(w) && !is.null(w$p)) pre_jp <- as.numeric(w$p)
      else if (is.atomic(w) && "p" %in% names(w)) pre_jp <- as.numeric(w["p"])
    }
  }
  list(b = att[1, 1], se = att[1, 2], p = att[1, 4], n = nobs(m), pre_min_p = pre_min_p, pre_joint_p = pre_jp)
}

get_coef <- function(mod, term) {
  if (is.null(mod)) return(list(b = NA_real_, se = NA_real_, p = NA_real_, n = NA_integer_))
  ct <- tryCatch(coeftable(mod), error = function(e) NULL)
  if (is.null(ct) || !(term %in% rownames(ct))) return(list(b = NA_real_, se = NA_real_, p = NA_real_, n = nobs(mod)))
  list(b = unname(ct[term, 1]), se = unname(ct[term, 2]), p = unname(ct[term, 4]), n = nobs(mod))
}

# Clean-control LP-DiD (Dube et al. 2025):
# Treatment event = first adoption (Year == yr_treat, yr_treat > min_yr);
# Clean controls for horizon h: never treated OR yr_treat > t + h (not yet treated at t + h).
# Pooled post-window average (h = 0..4) minus y_{t-1}: compares adopters' 5-yr post mean to clean controls not treated through t+4.
run_lpdid <- function(dt, y, yr_col, is_bp = FALSE, h_vec = c(-3, -2, 0, 1, 2, 3, 4, 5), max_post_avg = 4L) {
  d <- copy(dt)
  id_cols <- if (is_bp) c("PairID", "State") else "State"
  setorderv(d, c(id_cols, "Year"))
  d[, `:=`(
    y_m1   = shift(get(y), 1, type = "lag"),
    yr_tr  = get(yr_col)
  ), by = id_cols]
  d[, d_event := as.integer(yr_tr > 0 & Year == yr_tr)]
  
  # Horizon-by-horizon LP-DiD
  es_out <- rbindlist(lapply(h_vec, function(h) {
    tmp <- copy(d)
    if (h >= 0) {
      tmp[, y_h := shift(get(y), h, type = "lead"), by = id_cols]
      # Clean sample: switcher at t OR not yet treated by t+h (yr_tr == 0 | yr_tr > Year + h)
      # Note: for repealers like IN (repealed 2015), keep as switcher at 2010 (ITT) or flag; we test no-IN separately too.
      tmp <- tmp[d_event == 1 | yr_tr == 0 | yr_tr > (Year + h)]
    } else {
      tmp[, y_h := shift(get(y), abs(h), type = "lag"), by = id_cols]
      tmp <- tmp[d_event == 1 | yr_tr == 0 | yr_tr > Year]
    }
    tmp[, dy := y_h - y_m1]
    fml <- if (is_bp) dy ~ d_event | PairID^Year else dy ~ d_event | Year
    cl  <- if (is_bp) ~State + PairID else ~State
    m <- tryCatch(feols(fml, data = tmp, cluster = cl), error = function(e) NULL)
    r <- get_coef(m, "d_event")
    data.table(h = h, b = r$b, se = r$se, p = r$p, n = r$n,
               n_ev = sum(tmp$d_event == 1 & !is.na(tmp$dy)))
  }))
  
  # Pooled post average h = 0..max_post_avg
  tmp_p <- copy(d)
  for (hh in 0:max_post_avg) {
    tmp_p[, paste0("yh_", hh) := shift(get(y), hh, type = "lead"), by = id_cols]
  }
  yh_cols <- paste0("yh_", 0:max_post_avg)
  tmp_p[, y_post_mean := rowMeans(.SD, na.rm = TRUE), .SDcols = yh_cols]
  tmp_p[is.nan(y_post_mean), y_post_mean := NA_real_]
  tmp_p <- tmp_p[d_event == 1 | yr_tr == 0 | yr_tr > (Year + max_post_avg)]
  tmp_p[, dy_post := y_post_mean - y_m1]
  fml_p <- if (is_bp) dy_post ~ d_event | PairID^Year else dy_post ~ d_event | Year
  cl_p  <- if (is_bp) ~State + PairID else ~State
  mp <- tryCatch(feols(fml_p, data = tmp_p, cluster = cl_p), error = function(e) NULL)
  rp <- get_coef(mp, "d_event")
  
  list(es = es_out, pooled_b = rp$b, pooled_se = rp$se, pooled_p = rp$p, pooled_n = rp$n,
       n_ev = sum(tmp_p$d_event == 1 & !is.na(tmp_p$dy_post)))
}

# ==============================================================================
# 1. OUT-OF-SAMPLE & REGIME-SPLIT MATRIX: SUNAB + CLEAN-CONTROL LP-DiD + TWFE
# ==============================================================================
cat("================================================================================\n")
cat("1. TARGET 1 (X2a): OUT-OF-SAMPLE & REGIME-SPLIT MATRIX (EERS, 2000-2020)\n")
cat("================================================================================\n")

# Clean non-always-treated datasets (exclude TX, VT which adopted <= 2000)
p_clean  <- p20[eers_always == FALSE]
bp_clean <- bp20[eers_always == FALSE & PartnerEERSAlways == FALSE]

splits <- list(
  list(nm = "Disc40_00_16_All",       dt = p_clean[holdout_state == FALSE & Year <= 2016], bp = FALSE),
  list(nm = "Disc40_00_16_Reg",       dt = p_clean[holdout_state == FALSE & Year <= 2016 & EverDeregulated == 0], bp = FALSE),
  list(nm = "Disc40_00_16_Dereg",     dt = p_clean[holdout_state == FALSE & Year <= 2016 & EverDeregulated == 1], bp = FALSE),
  list(nm = "HoldoutA_10st_00_20_All",   dt = p_clean[holdout_state == TRUE], bp = FALSE),
  list(nm = "HoldoutA_10st_00_20_Reg",   dt = p_clean[holdout_state == TRUE & EverDeregulated == 0], bp = FALSE),
  list(nm = "HoldoutA_10st_00_20_Dereg", dt = p_clean[holdout_state == TRUE & EverDeregulated == 1], bp = FALSE),
  list(nm = "HoldoutA_10st_00_16_Reg",   dt = p_clean[holdout_state == TRUE & Year <= 2016 & EverDeregulated == 0], bp = FALSE),
  list(nm = "Full50_00_20_All",       dt = p_clean, bp = FALSE),
  list(nm = "Full50_00_20_Reg",       dt = p_clean[EverDeregulated == 0], bp = FALSE),
  list(nm = "Full50_00_20_Dereg",     dt = p_clean[EverDeregulated == 1], bp = FALSE),
  list(nm = "BP107_00_20_All",        dt = bp_clean, bp = TRUE),
  list(nm = "BP59_00_20_BothReg",     dt = bp_clean[pair_regime == "Both_Regulated"], bp = TRUE),
  list(nm = "BP17_00_20_BothDereg",   dt = bp_clean[pair_regime == "Both_Deregulated"], bp = TRUE),
  list(nm = "BP31_00_20_CrossRegime", dt = bp_clean[pair_regime == "Cross_Regime"], bp = TRUE),
  list(nm = "BP35_HA_00_20_All",      dt = bp_clean[touches_HA == TRUE], bp = TRUE),
  list(nm = "BP13_HA_00_20_BothReg",  dt = bp_clean[touches_HA == TRUE & pair_regime == "Both_Regulated"], bp = TRUE),
  list(nm = "BP11_HA_00_20_BothDereg",dt = bp_clean[touches_HA == TRUE & pair_regime == "Both_Deregulated"], bp = TRUE)
)

core_outcomes <- c("log_Util_CapSurplus_pc", "log_Util_CapSurplus_Real_pc", "Util_Labor_Share",
                   "log_Util_Comp_per_Job", "log_Util_Comp_Real_per_Job", "log_Util_Jobs_pc",
                   "SAGDP1_LaborShare")

split_res <- list(); k <- 1
for (sp in splits) {
  for (y in core_outcomes) {
    fe_s <- if (sp$bp) "PairID^State + PairID^Year" else "State + Year"
    cl_s <- if (sp$bp) ~State + PairID else ~State
    sa <- get_sunab(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | ", fe_s)), sp$dt, cl_s)
    lp <- run_lpdid(sp$dt, y, "yr_EERS", is_bp = sp$bp)
    mt <- tryCatch(feols(as.formula(paste0(y, " ~ EERS_bin | ", fe_s)), data = sp$dt, cluster = cl_s), error = function(e) NULL)
    rt <- get_coef(mt, "EERS_bin")
    split_res[[k]] <- data.table(
      split = sp$nm, outcome = y, n = sa$n,
      n_states = uniqueN(sp$dt$State),
      n_treated_st = uniqueN(sp$dt[yr_EERS > 0, State]),
      sunab_att = sa$b, sunab_se = sa$se, sunab_p = sa$p, pre_joint_p = sa$pre_joint_p,
      lpdid_b = lp$pooled_b, lpdid_se = lp$pooled_se, lpdid_p = lp$pooled_p, lpdid_nev = lp$n_ev,
      twfe_b = rt$b, twfe_se = rt$se, twfe_p = rt$p
    )
    k <- k + 1
  }
}
split_dt <- rbindlist(split_res)
fwrite(split_dt, file.path(out_dir, "kill_x2_02_eers_splits_sunab_lpdid.csv"))

cat("\n--- CORE OUTCOMES SUMMARY: log_Util_CapSurplus_Real_pc & Util_Labor_Share ---\n")
print(split_dt[outcome %in% c("log_Util_CapSurplus_Real_pc", "Util_Labor_Share"), .(
  split, out = ifelse(outcome == "Util_Labor_Share", "Util_LS", "CapSurp_Real"),
  n_st = n_states, n_tr = n_treated_st,
  sa_b = round(sunab_att, 4), sa_p = round(sunab_p, 4), pre_p = round(pre_joint_p, 3),
  lp_b = round(lpdid_b, 4), lp_p = round(lpdid_p, 4),
  tw_b = round(twfe_b, 4), tw_p = round(twfe_p, 4)
)], nrows = 40)

cat("\n--- PLACEBOS & OTHER CHANNELS IN FULL 50 REG vs DEREG & BP59 BOTH-REG ---\n")
print(split_dt[split %in% c("Full50_00_20_Reg", "Full50_00_20_Dereg", "BP59_00_20_BothReg", "BP17_00_20_BothDereg"), .(
  split, outcome,
  sa_b = round(sunab_att, 4), sa_se = round(sunab_se, 4), sa_p = round(sunab_p, 4),
  lp_b = round(lpdid_b, 4), lp_p = round(lpdid_p, 4),
  tw_b = round(twfe_b, 4), tw_p = round(twfe_p, 4)
)], nrows = 35)

# Detailed Event Studies (SunAb & LP-DiD) for Regulated PUC Full 50 & BP59 Both-Regulated
es_rows <- list(); idx <- 1
for (y in c("log_Util_CapSurplus_Real_pc", "log_Util_CapSurplus_pc", "Util_Labor_Share", "log_Util_Comp_Real_per_Job", "log_Util_Jobs_pc", "SAGDP1_LaborShare")) {
  for (sp_nm in c("Full50_Reg", "Full50_Dereg", "BP59_BothReg")) {
    dt_use <- if (sp_nm == "Full50_Reg") p_clean[EverDeregulated == 0] else if (sp_nm == "Full50_Dereg") p_clean[EverDeregulated == 1] else bp_clean[pair_regime == "Both_Regulated"]
    is_bp <- (sp_nm == "BP59_BothReg")
    fe_s <- if (is_bp) "PairID^State + PairID^Year" else "State + Year"
    cl_s <- if (is_bp) ~State + PairID else ~State
    m <- feols(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | ", fe_s)), data = dt_use, cluster = cl_s)
    ct <- as.data.table(coeftable(m), keep.rownames = "term")
    ct[, h := suppressWarnings(as.integer(gsub("Year::", "", term)))]
    ct <- ct[!is.na(h) & h >= -5 & h <= 8]
    ct[, `:=`(spec = sp_nm, outcome = y, method = "SunAb")]
    setnames(ct, c("Estimate", "Std. Error", "Pr(>|t|)"), c("b", "se", "p"))
    es_rows[[idx]] <- ct[, .(spec, outcome, method, h, b, se, p)]; idx <- idx + 1
    
    lp <- run_lpdid(dt_use, y, "yr_EERS", is_bp = is_bp, h_vec = c(-4, -3, -2, 0, 1, 2, 3, 4, 5, 6))
    lp_dt <- lp$es[, .(spec = sp_nm, outcome = y, method = "LP-DiD", h, b, se, p)]
    es_rows[[idx]] <- lp_dt; idx <- idx + 1
  }
}
es_all <- rbindlist(es_rows)
fwrite(es_all, file.path(out_dir, "kill_x2_02_eers_event_studies.csv"))

# ==============================================================================
# 2. FORMAL POOLING & INTERACTION TESTS (Reg vs Dereg, Disc vs Holdout A, 00-16 vs Holdout B 17-20)
# ==============================================================================
cat("\n================================================================================\n")
cat("2. FORMAL POOLING & INTERACTION TESTS\n")
cat("================================================================================\n")

pool_rows <- list(); k <- 1
for (y in c("log_Util_CapSurplus_Real_pc", "log_Util_CapSurplus_pc", "Util_Labor_Share")) {
  # 2A. Regulated vs Deregulated interaction (Full 50, 2000-2020)
  m_rd <- feols(as.formula(paste0(y, " ~ EERS_bin * EverDeregulated | State + Year^EverDeregulated")), data = p_clean, cluster = ~State)
  r_main <- get_coef(m_rd, "EERS_bin"); r_int <- get_coef(m_rd, "EERS_bin:EverDeregulated")
  pool_rows[[k]] <- data.table(outcome = y, test = "Reg_vs_Dereg (Full50, Yr*Dereg FE)", base_b = r_main$b, base_p = r_main$p, diff_b = r_int$b, diff_se = r_int$se, diff_p = r_int$p); k <- k + 1
  
  # 2B. Discovery vs Holdout A interaction (Regulated PUC only, 2000-2020)
  m_ha <- feols(as.formula(paste0(y, " ~ EERS_bin * holdout_A | State + Year")), data = p_clean[EverDeregulated == 0], cluster = ~State)
  r_main <- get_coef(m_ha, "EERS_bin"); r_int <- get_coef(m_ha, "EERS_bin:holdout_A")
  pool_rows[[k]] <- data.table(outcome = y, test = "Disc_vs_HoldoutA (RegPUC, 00-20)", base_b = r_main$b, base_p = r_main$p, diff_b = r_int$b, diff_se = r_int$se, diff_p = r_int$p); k <- k + 1
  
  # 2C. 2000-2016 vs Holdout B (2017-2020) interaction (Regulated PUC, 2000-2020)
  m_hb <- feols(as.formula(paste0(y, " ~ EERS_bin * holdout_B | State + Year")), data = p_clean[EverDeregulated == 0], cluster = ~State)
  r_main <- get_coef(m_hb, "EERS_bin"); r_int <- get_coef(m_hb, "EERS_bin:holdout_B")
  pool_rows[[k]] <- data.table(outcome = y, test = "00_16_vs_HoldoutB_17_20 (RegPUC)", base_b = r_main$b, base_p = r_main$p, diff_b = r_int$b, diff_se = r_int$se, diff_p = r_int$p); k <- k + 1
  
  # 2D. 2000-2016 vs Holdout B (2017-2020) in 59 Both-Regulated Border Pairs!
  m_hb_bp <- feols(as.formula(paste0(y, " ~ EERS_bin * holdout_B | PairID^State + PairID^Year")), data = bp_clean[pair_regime == "Both_Regulated"], cluster = ~State + PairID)
  r_main <- get_coef(m_hb_bp, "EERS_bin"); r_int <- get_coef(m_hb_bp, "EERS_bin:holdout_B")
  pool_rows[[k]] <- data.table(outcome = y, test = "00_16_vs_HoldoutB_17_20 (BP59_BothReg)", base_b = r_main$b, base_p = r_main$p, diff_b = r_int$b, diff_se = r_int$se, diff_p = r_int$p); k <- k + 1
  
  # 2E. Both-Regulated vs Both-Deregulated in Border Pairs!
  bp_rd <- bp_clean[pair_regime %in% c("Both_Regulated", "Both_Deregulated")]
  bp_rd[, is_dereg_pair := as.integer(pair_regime == "Both_Deregulated")]
  m_bprd <- feols(as.formula(paste0(y, " ~ EERS_bin * is_dereg_pair | PairID^State + PairID^Year")), data = bp_rd, cluster = ~State + PairID)
  r_main <- get_coef(m_bprd, "EERS_bin"); r_int <- get_coef(m_bprd, "EERS_bin:is_dereg_pair")
  pool_rows[[k]] <- data.table(outcome = y, test = "BP59_BothReg_vs_BP17_BothDereg", base_b = r_main$b, base_p = r_main$p, diff_b = r_int$b, diff_se = r_int$se, diff_p = r_int$p); k <- k + 1
  
  # 2F. Holdout B ONLY (2017-2020) cross-sectional / baseline-differenced check: (mean 2017-2020 - mean 2000-2003) on EERS adopter (Regulated PUC)!
  ld <- p_clean[EverDeregulated == 0, .(
    y_pre  = mean(get(y)[Year %in% 2000:2003], na.rm = TRUE),
    y_hb   = mean(get(y)[Year %in% 2017:2020], na.rm = TRUE),
    y_disc = mean(get(y)[Year %in% 2013:2016], na.rm = TRUE),
    eers   = as.integer(yr_EERS[1] > 0)
  ), by = State]
  ld[, `:=`(dy_hb = y_hb - y_pre, dy_disc = y_disc - y_pre, dy_17_20_vs_13_16 = y_hb - y_disc)]
  m_ld_hb <- feols(dy_hb ~ eers, data = ld, vcov = "HC1")
  m_ld_d  <- feols(dy_disc ~ eers, data = ld, vcov = "HC1")
  r_hb <- get_coef(m_ld_hb, "eers"); r_d <- get_coef(m_ld_d, "eers")
  pool_rows[[k]] <- data.table(outcome = y, test = "LongDiff_00_03_to_17_20_vs_13_16 (RegPUC)", base_b = r_d$b, base_p = r_d$p, diff_b = r_hb$b, diff_se = r_hb$se, diff_p = r_hb$p); k <- k + 1
}
pool_dt <- rbindlist(pool_rows)
fwrite(pool_dt, file.path(out_dir, "kill_x2_02_eers_pooling_tests.csv"))
print(pool_dt[, .(outcome, test, base_b = round(base_b, 4), base_p = round(base_p, 4),
                  diff_b = round(diff_b, 4), diff_se = round(diff_se, 4), diff_p = round(diff_p, 4))], nrows = 30)

# ==============================================================================
# 3. HOSTILE CONFOUNDER BATTERY (5 GEN-MIX x YR + FUEL PRICES + POLICIES + STATE[YEAR])
# ==============================================================================
cat("\n================================================================================\n")
cat("3. HOSTILE CONFOUNDER BATTERY (Regulated PUC Full 50 & 59 Both-Regulated BP)\n")
cat("================================================================================\n")

gen5_xyr <- "i(Year, Base_GasShare_98) + i(Year, Base_CoalShare_98) + i(Year, Base_HydroShare_98) + i(Year, Base_NuclearShare_98) + i(Year, Base_OilShare_98)"
fuel_rhs <- "log_Price_Gas_Elec_imp + NA_Gas_Elec + log_Price_Coal_Elec_imp + NA_Coal_Elec + log_Price_Gas_Ind"
pol_rhs  <- "RPS_binding + pbf + ElecDecoup_any"
econ_rhs <- "log_RealGDP_pc + CDD_z + HDD_z"

conf_specs <- list(
  list(nm = "C0_Base",             extra = "",                                                fe_st = "State + Year",              fe_bp = "PairID^State + PairID^Year"),
  list(nm = "C1_RegYr",            extra = "",                                                fe_st = "State + CensusRegion^Year", fe_bp = "PairID^State + PairID^Year"),
  list(nm = "C2_GenMix5xYr",       extra = paste("+", gen5_xyr),                              fe_st = "State + Year",              fe_bp = "PairID^State + PairID^Year"),
  list(nm = "C3_GenMix5_Fuel",     extra = paste("+", gen5_xyr, "+", fuel_rhs),               fe_st = "State + Year",              fe_bp = "PairID^State + PairID^Year"),
  list(nm = "C4_GenMix5_Fuel_Pol", extra = paste("+", gen5_xyr, "+", fuel_rhs, "+", pol_rhs), fe_st = "State + Year",              fe_bp = "PairID^State + PairID^Year"),
  list(nm = "C5_StateTrends_Only", extra = "",                                                fe_st = "State[Year] + Year",        fe_bp = "PairID^State + PairID^Year + State[Year]"),
  list(nm = "C6_FullKitchenSink",  extra = paste("+", gen5_xyr, "+", fuel_rhs, "+", pol_rhs, "+", econ_rhs),
       fe_st = "State[Year] + Year", fe_bp = "PairID^State + PairID^Year + State[Year]"),
  list(nm = "C7_KitchenSink_NoTrend", extra = paste("+", gen5_xyr, "+", fuel_rhs, "+", pol_rhs, "+", econ_rhs),
       fe_st = "State + CensusRegion^Year", fe_bp = "PairID^State + PairID^Year")
)

conf_rows <- list(); k <- 1
for (y in c("log_Util_CapSurplus_Real_pc", "log_Util_CapSurplus_pc", "Util_Labor_Share")) {
  for (sp in conf_specs) {
    # Regulated PUC Full 50 (SunAb + TWFE)
    dt_r <- p_clean[EverDeregulated == 0]
    sa_r <- get_sunab(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) ", sp$extra, " | ", sp$fe_st)), dt_r, ~State)
    tw_r <- get_coef(tryCatch(feols(as.formula(paste0(y, " ~ EERS_bin ", sp$extra, " | ", sp$fe_st)), data = dt_r, cluster = ~State), error = function(e) NULL), "EERS_bin")
    # 59 Both-Regulated Border Pairs (SunAb + TWFE)
    dt_b <- bp_clean[pair_regime == "Both_Regulated"]
    sa_b <- get_sunab(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) ", sp$extra, " | ", sp$fe_bp)), dt_b, ~State + PairID)
    tw_b <- get_coef(tryCatch(feols(as.formula(paste0(y, " ~ EERS_bin ", sp$extra, " | ", sp$fe_bp)), data = dt_b, cluster = ~State + PairID), error = function(e) NULL), "EERS_bin")
    
    conf_rows[[k]] <- data.table(
      outcome = y, spec = sp$nm,
      reg50_sunab_b = sa_r$b, reg50_sunab_se = sa_r$se, reg50_sunab_p = sa_r$p,
      reg50_twfe_b  = tw_r$b, reg50_twfe_p   = tw_r$p,
      bp59_sunab_b  = sa_b$b, bp59_sunab_se  = sa_b$se, bp59_sunab_p  = sa_b$p,
      bp59_twfe_b   = tw_b$b, bp59_twfe_p    = tw_b$p
    )
    k <- k + 1
  }
}
conf_dt <- rbindlist(conf_rows)
fwrite(conf_dt, file.path(out_dir, "kill_x2_02_eers_confounder_battery.csv"))
print(conf_dt[outcome != "log_Util_CapSurplus_pc", .(
  out = ifelse(outcome == "Util_Labor_Share", "Util_LS", "CapSurp_Real"), spec,
  r50_sa = round(reg50_sunab_b, 4), r50_p = round(reg50_sunab_p, 4),
  r50_tw = round(reg50_twfe_b, 4),  r50_tp = round(reg50_twfe_p, 4),
  bp59_sa = round(bp59_sunab_b, 4), bp59_p = round(bp59_sunab_p, 4),
  bp59_tw = round(bp59_twfe_b, 4),  bp59_tp = round(bp59_twfe_p, 4)
)], nrows = 30)

# ==============================================================================
# 4. DECOUPLING BUFFERING (EERS x ElecDecoup_any & ElecDecoup_3) OUT OF SAMPLE
# ==============================================================================
cat("\n================================================================================\n")
cat("4. DECOUPLING BUFFERING (EERS x ElecDecoup_any & ElecDecoup_3)\n")
cat("================================================================================\n")

dec_rows <- list(); k <- 1
dec_samples <- list(
  list(nm = "Disc40_Reg_00_16",  dt = p_clean[holdout_state == FALSE & Year <= 2016 & EverDeregulated == 0], bp = FALSE),
  list(nm = "Full50_All_00_20",  dt = p_clean, bp = FALSE),
  list(nm = "Full50_Reg_00_20",  dt = p_clean[EverDeregulated == 0], bp = FALSE),
  list(nm = "BP59_BothReg_00_20",dt = bp_clean[pair_regime == "Both_Regulated"], bp = TRUE),
  list(nm = "HoldoutA_Reg_00_20",dt = p_clean[holdout_state == TRUE & EverDeregulated == 0], bp = FALSE)
)

for (s in dec_samples) {
  fe_s <- if (s$bp) "PairID^State + PairID^Year" else "State + Year"
  cl_s <- if (s$bp) ~State + PairID else ~State
  for (dec_v in c("ElecDecoup_any", "ElecDecoup_3")) {
    for (y in c("log_Util_CapSurplus_Real_pc", "Util_Labor_Share")) {
      m <- tryCatch(feols(as.formula(paste0(y, " ~ EERS_bin * ", dec_v, " | ", fe_s)), data = s$dt, cluster = cl_s), error = function(e) NULL)
      r_e <- get_coef(m, "EERS_bin")
      r_d <- get_coef(m, dec_v)
      r_i <- get_coef(m, paste0("EERS_bin:", dec_v))
      dec_rows[[k]] <- data.table(
        sample = s$nm, dec_var = dec_v, outcome = y,
        b_EERS = r_e$b, p_EERS = r_e$p,
        b_Dec  = r_d$b, p_Dec  = r_d$p,
        b_Int  = r_i$b, se_Int = r_i$se, p_Int = r_i$p,
        net_EERS_wDec = r_e$b + r_i$b
      )
      k <- k + 1
    }
  }
}
dec_dt <- rbindlist(dec_rows)
fwrite(dec_dt, file.path(out_dir, "kill_x2_02_eers_decoupling_buffer.csv"))
print(dec_dt[, .(sample, dec_var, out = ifelse(outcome == "Util_Labor_Share", "Util_LS", "CapSurp_Real"),
                 b_EERS = round(b_EERS, 4), p_EERS = round(p_EERS, 4),
                 b_Int = round(b_Int, 4), p_Int = round(p_Int, 4),
                 net = round(net_EERS_wDec, 4))], nrows = 30)

# ==============================================================================
# 5. MEDIATION / CONNECTION TO W2a-1 (INDUSTRIAL & RETAIL RATE DROP vs VOLUME)
# ==============================================================================
cat("\n================================================================================\n")
cat("5. MEDIATION ANALYSIS: HOW MUCH OF CAP SURPLUS DROP IS MEDIATED BY W2a-1 PRICES?\n")
cat("================================================================================\n")

med_specs <- list(
  list(nm = "M0_Total_NoMediators", rhs = ""),
  list(nm = "M1_+IndPrice_Real",    rhs = "+ log_Price_Elec_Ind_Real"),
  list(nm = "M2_+AllPrice_Real",    rhs = "+ log_Price_Elec_All_Real"),
  list(nm = "M3_+All3Prices_Nom",   rhs = "+ log_Price_Elec_Ind + log_Price_Elec_Res + log_Price_Elec_Com"),
  list(nm = "M4_+RetailVol_GenVol", rhs = "+ log_ElecRetailCons_pc + log_Gen_Total_pc"),
  list(nm = "M5_+IndPrice_and_Vol", rhs = "+ log_Price_Elec_Ind_Real + log_ElecRetailCons_pc + log_Gen_Total_pc"),
  list(nm = "M6_+AllPrices_and_Vol",rhs = "+ log_Price_Elec_All_Real + log_Price_Elec_Ind_Real + log_ElecRetailCons_pc + log_Gen_Total_pc")
)

med_rows <- list(); k <- 1
for (sp_nm in c("Full50_Reg", "BP59_BothReg")) {
  dt_use <- if (sp_nm == "Full50_Reg") p_clean[EverDeregulated == 0] else bp_clean[pair_regime == "Both_Regulated"]
  fe_s   <- if (sp_nm == "Full50_Reg") "State + Year" else "PairID^State + PairID^Year"
  cl_s   <- if (sp_nm == "Full50_Reg") ~State else ~State + PairID
  
  # First show EERS effect on the mediators themselves!
  for (mv in c("log_Price_Elec_Ind_Real", "log_Price_Elec_All_Real", "log_Price_Elec_Res_Real", "log_ElecRetailCons_pc", "log_Elec_Ind_pc", "log_Gen_Total_pc")) {
    sa_m <- get_sunab(as.formula(paste0(mv, " ~ sunab(coh_eers, Year, ref.p = -1) | ", fe_s)), dt_use, cl_s)
    tw_m <- get_coef(feols(as.formula(paste0(mv, " ~ EERS_bin | ", fe_s)), data = dt_use, cluster = cl_s), "EERS_bin")
    med_rows[[k]] <- data.table(sample = sp_nm, outcome = mv, spec = "FIRST_STAGE_MEDIATOR",
                                sunab_b = sa_m$b, sunab_se = sa_m$se, sunab_p = sa_m$p,
                                twfe_b = tw_m$b, twfe_p = tw_m$p, pct_mediated_sunab = NA_real_, pct_mediated_twfe = NA_real_)
    k <- k + 1
  }
  
  for (y in c("log_Util_CapSurplus_Real_pc", "Util_Labor_Share")) {
    base_sa <- NA_real_; base_tw <- NA_real_
    for (ms in med_specs) {
      sa_y <- get_sunab(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) ", ms$rhs, " | ", fe_s)), dt_use, cl_s)
      tw_y <- get_coef(feols(as.formula(paste0(y, " ~ EERS_bin ", ms$rhs, " | ", fe_s)), data = dt_use, cluster = cl_s), "EERS_bin")
      if (ms$nm == "M0_Total_NoMediators") { base_sa <- sa_y$b; base_tw <- tw_y$b }
      med_rows[[k]] <- data.table(
        sample = sp_nm, outcome = y, spec = ms$nm,
        sunab_b = sa_y$b, sunab_se = sa_y$se, sunab_p = sa_y$p,
        twfe_b = tw_y$b, twfe_p = tw_y$p,
        pct_mediated_sunab = round(100 * (1 - sa_y$b / base_sa), 1),
        pct_mediated_twfe  = round(100 * (1 - tw_y$b / base_tw), 1)
      )
      k <- k + 1
    }
  }
}
med_dt <- rbindlist(med_rows)
fwrite(med_dt, file.path(out_dir, "kill_x2_02_eers_mediation_w2a1.csv"))
print(med_dt[, .(sample, outcome, spec, sa_b = round(sunab_b, 4), sa_p = round(sunab_p, 4),
                 tw_b = round(twfe_b, 4), tw_p = round(twfe_p, 4),
                 pct_med_sa = pct_mediated_sunab, pct_med_tw = pct_mediated_twfe)], nrows = 50)

# ==============================================================================
# 6. CONTRAST WITH RPS (SunAb & Clean-Control LP-DiD in Full 50 & BP59 Both-Regulated)
# ==============================================================================
cat("\n================================================================================\n")
cat("6. CONTRAST WITH RPS (CLEAN NULL CHECK: Full 50, Reg, Dereg, BP59 Both-Reg)\n")
cat("================================================================================\n")

# RPS clean sample: 1998-2020 (exclude always-treated IA where yr_RPS == 1998)
p_rps  <- copy(panel[rps_always == FALSE])
p_rps[, coh_rps := fifelse(yr_RPS == 0, 10000L, yr_RPS)]
bp_rps <- build_bp(panel, borders)[rps_always == FALSE & PartnerRPSAlways == FALSE]
bp_rps[, coh_rps := fifelse(yr_RPS == 0, 10000L, yr_RPS)]

rps_splits <- list(
  list(nm = "Full50_98_20_All",    dt = p_rps, bp = FALSE),
  list(nm = "Full50_98_20_Reg",    dt = p_rps[EverDeregulated == 0], bp = FALSE),
  list(nm = "Full50_98_20_Dereg",  dt = p_rps[EverDeregulated == 1], bp = FALSE),
  list(nm = "BP107_98_20_All",     dt = bp_rps, bp = TRUE),
  list(nm = "BP59_98_20_BothReg",  dt = bp_rps[pair_regime == "Both_Regulated"], bp = TRUE),
  list(nm = "BP17_98_20_BothDereg",dt = bp_rps[pair_regime == "Both_Deregulated"], bp = TRUE)
)

rps_rows <- list(); k <- 1
for (sp in rps_splits) {
  fe_s <- if (sp$bp) "PairID^State + PairID^Year" else "State + Year"
  cl_s <- if (sp$bp) ~State + PairID else ~State
  for (y in c("log_Util_CapSurplus_pc", "log_Util_CapSurplus_Real_pc", "Util_Labor_Share", "log_Util_Comp_Real_per_Job", "log_Util_Jobs_pc")) {
    sa <- get_sunab(as.formula(paste0(y, " ~ sunab(coh_rps, Year, ref.p = -1) | ", fe_s)), sp$dt, cl_s)
    lp <- run_lpdid(sp$dt, y, "yr_RPS", is_bp = sp$bp)
    tw <- get_coef(feols(as.formula(paste0(y, " ~ RPS_bin | ", fe_s)), data = sp$dt, cluster = cl_s), "RPS_bin")
    rps_rows[[k]] <- data.table(
      split = sp$nm, outcome = y, n = sa$n,
      sunab_att = sa$b, sunab_se = sa$se, sunab_p = sa$p,
      lpdid_b = lp$pooled_b, lpdid_se = lp$pooled_se, lpdid_p = lp$pooled_p,
      twfe_b = tw$b, twfe_se = tw$se, twfe_p = tw$p
    )
    k <- k + 1
  }
}
rps_dt <- rbindlist(rps_rows)
fwrite(rps_dt, file.path(out_dir, "kill_x2_02_rps_contrast_null.csv"))
print(rps_dt[outcome %in% c("log_Util_CapSurplus_Real_pc", "Util_Labor_Share"), .(
  split, out = ifelse(outcome == "Util_Labor_Share", "Util_LS", "CapSurp_Real"),
  sa_b = round(sunab_att, 4), sa_se = round(sunab_se, 4), sa_p = round(sunab_p, 4),
  lp_b = round(lpdid_b, 4), lp_p = round(lpdid_p, 4),
  tw_b = round(twfe_b, 4), tw_p = round(twfe_p, 4)
)], nrows = 20)

# ==============================================================================
# 7. DIAGNOSTICS: OUTLIER DROPS, LOSO (50/50 & 32/32 REG), LORO (4/4), RI (B=500), SENSEMAKR
# ==============================================================================
cat("\n================================================================================\n")
cat("7. DIAGNOSTICS: OUTLIER DROPS, LOSO, LORO, B=500 RI, SENSEMAKR\n")
cat("================================================================================\n")

# 7A. Outlier drops (Excl NE/WA/TN, Excl IN repealer, Excl HI, Excl All5)
drop_sets <- list(
  "Baseline_All"      = character(0),
  "Excl_NE"           = "NE",
  "Excl_NE_WA_TN"     = c("NE", "WA", "TN"),
  "Excl_IN_repealer"  = "IN",
  "Excl_HI"           = "HI",
  "Excl_NE_WA_TN_IN_HI" = c("NE", "WA", "TN", "IN", "HI")
)

drop_rows <- list(); k <- 1
for (dn in names(drop_sets)) {
  ds <- drop_sets[[dn]]
  for (y in c("log_Util_CapSurplus_Real_pc", "Util_Labor_Share")) {
    sa_r <- get_sunab(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + Year")),
                      p_clean[EverDeregulated == 0 & !(State %in% ds)], ~State)
    sa_b <- get_sunab(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | PairID^State + PairID^Year")),
                      bp_clean[pair_regime == "Both_Regulated" & !(State %in% ds) & !(Partner %in% ds)], ~State + PairID)
    drop_rows[[k]] <- data.table(drop = dn, outcome = y,
                                 reg_sa_b = sa_r$b, reg_sa_se = sa_r$se, reg_sa_p = sa_r$p,
                                 bp59_sa_b = sa_b$b, bp59_sa_se = sa_b$se, bp59_sa_p = sa_b$p)
    k <- k + 1
  }
}
drop_dt <- rbindlist(drop_rows)
fwrite(drop_dt, file.path(out_dir, "kill_x2_02_eers_outlier_drops.csv"))
print(drop_dt[, .(drop, out = ifelse(outcome == "Util_Labor_Share", "Util_LS", "CapSurp_Real"),
                  reg_b = round(reg_sa_b, 4), reg_p = round(reg_sa_p, 4),
                  bp59_b = round(bp59_sa_b, 4), bp59_p = round(bp59_sa_p, 4))])

# 7B. LOSO (All 48 non-always-treated states AND all 32 Regulated PUC states) + 4/4 LORO
loso_rows <- list(); k <- 1
reg_states <- sort(unique(p_clean[EverDeregulated == 0, State]))
all_states <- sort(unique(p_clean$State))

for (y in c("log_Util_CapSurplus_Real_pc", "Util_Labor_Share")) {
  # 32/32 Regulated PUC LOSO (SunAb)
  r_loso <- rbindlist(lapply(reg_states, function(s) {
    sa <- get_sunab(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + Year")),
                    p_clean[EverDeregulated == 0 & State != s], ~State)
    data.table(sample = "RegPUC_32_SunAb", outcome = y, dropped = s, b = sa$b, se = sa$se, p = sa$p)
  }))
  # 48/48 Full50 LOSO (SunAb)
  a_loso <- rbindlist(lapply(all_states, function(s) {
    sa <- get_sunab(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + Year")),
                    p_clean[State != s], ~State)
    data.table(sample = "Full48_SunAb", outcome = y, dropped = s, b = sa$b, se = sa$se, p = sa$p)
  }))
  # 4/4 LORO (Regulated PUC SunAb)
  regs <- sort(unique(p_clean[EverDeregulated == 0, CensusRegion]))
  r_loro <- rbindlist(lapply(regs, function(rg) {
    sa <- get_sunab(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + Year")),
                    p_clean[EverDeregulated == 0 & CensusRegion != rg], ~State)
    data.table(sample = "RegPUC_LORO_4", outcome = y, dropped = rg, b = sa$b, se = sa$se, p = sa$p)
  }))
  loso_rows[[k]] <- rbindlist(list(r_loso, a_loso, r_loro)); k <- k + 1
}
loso_dt <- rbindlist(loso_rows)
fwrite(loso_dt, file.path(out_dir, "kill_x2_02_eers_loso_loro.csv"))

cat("\n--- LOSO & LORO SUMMARY ---\n")
print(loso_dt[, .(
  n_drops = .N,
  n_p05   = sum(p < 0.05, na.rm = TRUE),
  min_b   = round(min(b, na.rm = TRUE), 4),
  max_b   = round(max(b, na.rm = TRUE), 4),
  max_p   = round(max(p, na.rm = TRUE), 4),
  worst_drop = dropped[which.max(p)]
), by = .(sample, outcome)])

# 7C. B = 500 State-Block Randomization Inference (RI) on Regulated PUC Full 50 (SunAb ATT & TWFE)
cat("\n--- RUNNING B=500 STATE-BLOCK RI (Regulated PUC 32 states) ---\n")
B <- 500L
reg_dt <- copy(p_clean[EverDeregulated == 0])
st_tr  <- unique(reg_dt[, .(State, coh_eers)])
st_list <- st_tr$State
coh_vec <- st_tr$coh_eers

ri_rows <- list(); k <- 1
for (y in c("log_Util_CapSurplus_Real_pc", "Util_Labor_Share")) {
  obs_sa <- get_sunab(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + Year")), reg_dt, ~State)$b
  obs_tw <- get_coef(feols(as.formula(paste0(y, " ~ EERS_bin | State + Year")), data = reg_dt, cluster = ~State), "EERS_bin")$b
  
  perm_sa <- numeric(B)
  perm_tw <- numeric(B)
  for (b_i in seq_len(B)) {
    p_coh <- sample(coh_vec, length(coh_vec), replace = FALSE)
    map_p <- data.table(State = st_list, p_coh = p_coh)
    tmp <- merge(reg_dt[, .(State, Year, yv = get(y))], map_p, by = "State")
    tmp[, p_bin := as.integer(p_coh < 10000L & Year >= p_coh)]
    m_tw <- feols(yv ~ p_bin | State + Year, data = tmp)
    perm_tw[b_i] <- unname(coef(m_tw)["p_bin"])
    m_sa <- tryCatch(feols(yv ~ sunab(p_coh, Year, ref.p = -1) | State + Year, data = tmp), error = function(e) NULL)
    perm_sa[b_i] <- if (!is.null(m_sa)) summary(m_sa, agg = "att")$coeftable[1, 1] else NA_real_
  }
  ri_p_sa <- (1 + sum(abs(perm_sa) >= abs(obs_sa), na.rm = TRUE)) / (1 + sum(!is.na(perm_sa)))
  ri_p_tw <- (1 + sum(abs(perm_tw) >= abs(obs_tw), na.rm = TRUE)) / (1 + sum(!is.na(perm_tw)))
  ri_rows[[k]] <- data.table(outcome = y, B = B, obs_sunab = obs_sa, ri_p_sunab = ri_p_sa,
                             obs_twfe = obs_tw, ri_p_twfe = ri_p_tw)
  k <- k + 1
}
ri_dt <- rbindlist(ri_rows)
fwrite(ri_dt, file.path(out_dir, "kill_x2_02_eers_ri_B500.csv"))
print(ri_dt)

# 7D. sensemakr (Regulated PUC Full 50, OLS with State & Year FE + covariates)
cat("\n--- SENSEMAKR SENSITIVITY (Regulated PUC Full 50, 2000-2020) ---\n")
sm_rows <- list(); k <- 1
for (y in c("log_Util_CapSurplus_Real_pc", "Util_Labor_Share")) {
  df_sm <- as.data.frame(p_clean[EverDeregulated == 0 & !is.na(get(y)) & !is.na(EERS_bin) &
                                   !is.na(log_RealGDP_pc) & !is.na(RPS_binding) & !is.na(log_Price_Gas_Elec_imp)])
  lm_m <- lm(as.formula(paste0(y, " ~ EERS_bin + log_RealGDP_pc + RPS_binding + log_Price_Gas_Elec_imp + factor(State) + factor(Year)")), data = df_sm)
  sm <- sensemakr(model = lm_m, treatment = "EERS_bin",
                  benchmark_covariates = c("log_RealGDP_pc", "log_Price_Gas_Elec_imp"), kd = 1:2)
  ss <- sm$sensitivity_stats
  sm_rows[[k]] <- data.table(
    outcome = y, estimate = ss$estimate, se = ss$se, t_stat = ss$t_statistic,
    r2yd_x = ss$r2yd.x, rv_q = ss$rv_q, rv_qa = ss$rv_qa
  )
  k <- k + 1
}
sm_dt <- rbindlist(sm_rows)
fwrite(sm_dt, file.path(out_dir, "kill_x2_02_eers_sensemakr.csv"))
print(sm_dt)

cat("\nDONE: kill_x2_02_target1_eers_capsurplus.R completed cleanly.\n")
