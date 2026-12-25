#!/usr/bin/env Rscript
# ==============================================================================
# kill_x2_03_target2_rate_rents.R
# Hostile Reviewer 2 Kill-Tester X2 — TARGET 2 (X2b):
# Electricity Rate Hikes = 100% Utility Capital Rent Extraction
# (Zero Pass-Through to Utility Workers)
#
# Critical Hostile Accounting-Tautology Attack:
# Utility GDP = Revenue - Intermediate Fuel Costs. Holding fuel prices & kWh
# constant, higher P mechanically raises Utility GDP (P*Q - Fuel).
# Is d_cap ~ d_p just an accounting identity, OR is the ZERO pass-through to
# utility worker pay (Comp_per_Job TOST bound) & ZERO jobs pass-through the
# real economic finding (testing rent-sharing between utility shareholders vs.
# unionized utility workers)?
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

# Construct Real Annual First Differences + Lags/Leads + Union & Dereg indicators
setorder(panel, State, Year)
panel[, `:=`(
  d_p_real     = log_Price_Elec_All_Real - shift(log_Price_Elec_All_Real, 1),
  d_p_nom      = log_Price_Elec_All      - shift(log_Price_Elec_All, 1),
  d_p_ind_real = log_Price_Elec_Ind_Real - shift(log_Price_Elec_Ind_Real, 1),
  d_p_res_real = log_Price_Elec_Res_Real - shift(log_Price_Elec_Res_Real, 1),
  d_cap_real   = log_Util_CapSurplus_Real_pc - shift(log_Util_CapSurplus_Real_pc, 1),
  d_cap_nom    = log_Util_CapSurplus_pc      - shift(log_Util_CapSurplus_pc, 1),
  d_gdp_real   = log_Util_GDP_Real_pc        - shift(log_Util_GDP_Real_pc, 1),
  d_comp_real  = log_Util_Comp_Real_per_Job  - shift(log_Util_Comp_Real_per_Job, 1),
  d_comp_tot_real = log(Util_Comp_Real_MUSD / Pop_Thousands) - shift(log(Util_Comp_Real_MUSD / Pop_Thousands), 1),
  d_jobs       = log_Util_Jobs_pc            - shift(log_Util_Jobs_pc, 1),
  d_ls         = Util_Labor_Share            - shift(Util_Labor_Share, 1),
  d_gas_real   = log_Price_Gas_Elec_Real_imp  - shift(log_Price_Gas_Elec_Real_imp, 1),
  d_coal_real  = log_Price_Coal_Elec_Real_imp - shift(log_Price_Coal_Elec_Real_imp, 1),
  d_gas_nom    = log_Price_Gas_Elec_imp       - shift(log_Price_Gas_Elec_imp, 1),
  d_coal_nom   = log_Price_Coal_Elec_imp      - shift(log_Price_Coal_Elec_imp, 1),
  d_gen        = log_Gen_Total_pc             - shift(log_Gen_Total_pc, 1),
  d_retcons    = log_ElecRetailCons_pc        - shift(log_ElecRetailCons_pc, 1),
  d_rgdp       = log_RealGDP_pc               - shift(log_RealGDP_pc, 1),
  d_cdd        = CDD_z                        - shift(CDD_z, 1),
  d_hdd        = HDD_z                        - shift(HDD_z, 1),
  # Exact dollar-level real per-capita changes (to decompose d_Util_GDP_Real_pc = d_Util_CapSurplus_Real_pc + d_Util_Comp_Real_pc!)
  d_Util_GDP_Real_pc_USD  = Util_GDP_Real_pc - shift(Util_GDP_Real_pc, 1),
  d_Util_Cap_Real_pc_USD  = Util_CapSurplus_Real_pc - shift(Util_CapSurplus_Real_pc, 1),
  d_Util_Comp_Real_pc_USD = ((Util_Comp_Real_MUSD * 1e6) / (Pop_Thousands * 1000)) -
                            shift((Util_Comp_Real_MUSD * 1e6) / (Pop_Thousands * 1000), 1)
), by = State]

# Leads & Lags of d_p_real
panel[, `:=`(
  d_p_real_lead2 = shift(d_p_real, 2, type = "lead"),
  d_p_real_lead1 = shift(d_p_real, 1, type = "lead"),
  d_p_real_lag1  = shift(d_p_real, 1, type = "lag"),
  d_p_real_lag2  = shift(d_p_real, 2, type = "lag"),
  d_p_real_lag3  = shift(d_p_real, 3, type = "lag")
), by = State]

# High-Union indicator (median split on Baseline Private Union density & Total Union density)
med_u_priv <- median(unique(panel[, .(State, Base_Union_Private)])$Base_Union_Private, na.rm = TRUE)
med_u_tot  <- median(unique(panel[, .(State, Base_Union_Total)])$Base_Union_Total, na.rm = TRUE)
q75_u_priv <- quantile(unique(panel[, .(State, Base_Union_Private)])$Base_Union_Private, 0.75, na.rm = TRUE)
panel[, `:=`(
  HighUnion_Priv = as.integer(Base_Union_Private >= med_u_priv),
  HighUnion_Tot  = as.integer(Base_Union_Total   >= med_u_tot),
  TopQ_UnionPriv = as.integer(Base_Union_Private >= q75_u_priv),
  Base_Union_Priv_z = (Base_Union_Private - mean(Base_Union_Private, na.rm = TRUE)) / sd(Base_Union_Private, na.rm = TRUE)
)]

# Build 107 border-pair panel
st_meta <- unique(panel[, .(State, EverDeregulated, holdout_state)])
adj <- rbindlist(list(
  borders[, .(PairID, State = State1, Partner = State2)],
  borders[, .(PairID, State = State2, Partner = State1)]
))
bp_panel <- merge(adj, panel, by = "State", allow.cartesian = TRUE)
bp_panel <- merge(bp_panel, st_meta[, .(Partner = State, PartnerHA = holdout_state)], by = "Partner", all.x = TRUE)
bp_panel[, touches_HA := (holdout_state | PartnerHA)]
setorder(bp_panel, PairID, State, Year)

get_coef <- function(mod, term) {
  if (is.null(mod)) return(list(b = NA_real_, se = NA_real_, p = NA_real_, n = NA_integer_))
  ct <- tryCatch(coeftable(mod), error = function(e) NULL)
  if (is.null(ct) || !(term %in% rownames(ct))) return(list(b = NA_real_, se = NA_real_, p = NA_real_, n = nobs(mod)))
  list(b = unname(ct[term, 1]), se = unname(ct[term, 2]), p = unname(ct[term, 4]), n = nobs(mod))
}

# TOST helper: compute 90% CI [ci90_lo, ci90_hi], min equivalence margin M_tost = max(|ci90_lo|, |ci90_hi|),
# and p_tost at margins 0.05, 0.10, 0.15, 0.20 (elasticity units!)
tost_stats <- function(b, se, df = 49) {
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
       p_tost_05 = p_eq(0.05), p_tost_10 = p_eq(0.10), p_tost_15 = p_eq(0.15), p_tost_20 = p_eq(0.20))
}

# ==============================================================================
# 1. LEVELS & REAL ANNUAL FIRST DIFFERENCES ACROSS ALL SPLITS
# ==============================================================================
cat("================================================================================\n")
cat("1. TARGET 2 (X2b): LEVELS & REAL FIRST DIFFERENCES ACROSS ALL SPLITS\n")
cat("================================================================================\n")

lvl_ctrls <- "+ log_Price_Gas_Elec_Real_imp + NA_Gas_Elec + log_Price_Coal_Elec_Real_imp + NA_Coal_Elec + log_Gen_Total_pc + CDD_z + HDD_z + log_RealGDP_pc"
fd_ctrls  <- "+ d_gas_real + NA_Gas_Elec + d_coal_real + NA_Coal_Elec + d_gen + d_cdd + d_hdd + d_rgdp"

splits_lvl <- list(
  list(nm = "Disc40_98_16",  dt = panel[holdout_state == FALSE & Year <= 2016], bp = FALSE),
  list(nm = "HoldoutA_10st", dt = panel[holdout_state == TRUE], bp = FALSE),
  list(nm = "HoldoutB_17_20",dt = panel[Year >= 2017], bp = FALSE),
  list(nm = "Full50_98_20",  dt = panel, bp = FALSE),
  list(nm = "Full50_NoPub",  dt = panel[!(State %in% c("NE", "WA", "TN"))], bp = FALSE),
  list(nm = "BP35_HA_98_20", dt = bp_panel[touches_HA == TRUE], bp = TRUE),
  list(nm = "BP107_98_20",   dt = bp_panel, bp = TRUE)
)

# 1A. Levels table (TWFE, RegYr, State[Year], BP)
lvl_outs <- c("log_Util_CapSurplus_Real_pc", "log_Util_GDP_Real_pc", "Util_Labor_Share",
              "log_Util_Comp_Real_per_Job", "log_Util_Jobs_pc")

lvl_rows <- list(); k <- 1
for (sp in splits_lvl) {
  for (y in lvl_outs) {
    if (!sp$bp) {
      m1 <- tryCatch(feols(as.formula(paste0(y, " ~ log_Price_Elec_All_Real ", lvl_ctrls, " | State + Year")), data = sp$dt, cluster = ~State), error = function(e) NULL)
      m2 <- tryCatch(feols(as.formula(paste0(y, " ~ log_Price_Elec_All_Real ", lvl_ctrls, " | State + CensusRegion^Year")), data = sp$dt, cluster = ~State), error = function(e) NULL)
      m3 <- tryCatch(feols(as.formula(paste0(y, " ~ log_Price_Elec_All_Real ", lvl_ctrls, " | State[Year] + Year")), data = sp$dt, cluster = ~State), error = function(e) NULL)
      r1 <- get_coef(m1, "log_Price_Elec_All_Real")
      r2 <- get_coef(m2, "log_Price_Elec_All_Real")
      r3 <- get_coef(m3, "log_Price_Elec_All_Real")
      lvl_rows[[k]] <- data.table(split = sp$nm, outcome = y, n = r1$n,
                                  b_twfe = r1$b, se_twfe = r1$se, p_twfe = r1$p,
                                  b_regyr = r2$b, p_regyr = r2$p,
                                  b_trend = r3$b, se_trend = r3$se, p_trend = r3$p)
      k <- k + 1
    } else {
      m1 <- tryCatch(feols(as.formula(paste0(y, " ~ log_Price_Elec_All_Real ", lvl_ctrls, " | PairID^State + PairID^Year")), data = sp$dt, cluster = ~State + PairID), error = function(e) NULL)
      r1 <- get_coef(m1, "log_Price_Elec_All_Real")
      lvl_rows[[k]] <- data.table(split = sp$nm, outcome = y, n = r1$n,
                                  b_twfe = r1$b, se_twfe = r1$se, p_twfe = r1$p,
                                  b_regyr = NA_real_, p_regyr = NA_real_,
                                  b_trend = NA_real_, se_trend = NA_real_, p_trend = NA_real_)
      k <- k + 1
    }
  }
}
lvl_dt <- rbindlist(lvl_rows)
fwrite(lvl_dt, file.path(out_dir, "kill_x2_03_rate_rents_levels.csv"))
print(lvl_dt[, .(split, outcome, n, b_twfe = round(b_twfe, 4), se = round(se_twfe, 4), p_twfe = round(p_twfe, 4),
                 b_trend = round(b_trend, 4), p_trend = round(p_trend, 4))], nrows = 40)

# 1B. Real Annual First Differences + TOST Bounds across ALL Splits
cat("\n=== 1B. REAL ANNUAL FIRST DIFFERENCES (d_y ~ d_p_real + fuel/gen/weather/GDP) + TOST ===\n")
fd_outs <- c("d_cap_real", "d_gdp_real", "d_ls", "d_comp_real", "d_comp_tot_real", "d_jobs")

fd_rows <- list(); k <- 1
for (sp in splits_lvl) {
  fe_s <- if (sp$bp) "PairID^Year" else "Year"
  cl_s <- if (sp$bp) ~State + PairID else ~State
  n_cl <- uniqueN(sp$dt$State)
  for (dy in fd_outs) {
    m <- tryCatch(feols(as.formula(paste0(dy, " ~ d_p_real ", fd_ctrls, " | ", fe_s)), data = sp$dt, cluster = cl_s), error = function(e) NULL)
    r <- get_coef(m, "d_p_real")
    ts <- tost_stats(r$b, r$se, df = n_cl - 1)
    fd_rows[[k]] <- data.table(
      split = sp$nm, outcome = dy, n = r$n, n_states = n_cl,
      b = r$b, se = r$se, p = r$p,
      ci90_lo = ts$ci90_lo, ci90_hi = ts$ci90_hi,
      tost_min_margin = ts$min_eq_margin,
      p_tost_05 = ts$p_tost_05, p_tost_10 = ts$p_tost_10, p_tost_15 = ts$p_tost_15, p_tost_20 = ts$p_tost_20
    )
    k <- k + 1
  }
}
fd_dt <- rbindlist(fd_rows)
fwrite(fd_dt, file.path(out_dir, "kill_x2_03_rate_rents_fd_tost.csv"))
print(fd_dt[, .(split, outcome, n, b = round(b, 4), se = round(se, 4), p = round(p, 5),
                ci90 = sprintf("[%.3f, %.3f]", ci90_lo, ci90_hi),
                min_M = round(tost_min_margin, 3), p_T10 = round(p_tost_10, 4))], nrows = 45)

# ==============================================================================
# 2. HOSTILE ACCOUNTING-TAUTOLOGY DECOMPOSITION & RENT-SHARING TESTS
# ==============================================================================
cat("\n================================================================================\n")
cat("2. HOSTILE ACCOUNTING-TAUTOLOGY AUDIT: EXACT DOLLAR & SHARE DECOMPOSITION\n")
cat("================================================================================\n")
# Accounting identity: Util_GDP_Real_pc == Util_CapSurplus_Real_pc + Util_Comp_Real_pc
# So for ANY shock d_p_real:
#   beta(d_Util_GDP_Real_pc_USD) == beta(d_Util_Cap_Real_pc_USD) + beta(d_Util_Comp_Real_pc_USD) !
# Exact share captured by Capital vs Workers = beta_Cap / beta_GDP vs beta_Comp / beta_GDP !
# Also check: given mean Labor Share s_L ≈ 0.272, if d_Comp = 0 mechanically, then
#   d_log_Cap = (1 / (1 - s_L)) * d_log_GDP ≈ 1.374 * d_log_GDP,
#   and d_LS = -s_L * d_log_GDP !
mean_LS <- mean(panel$Util_Labor_Share, na.rm = TRUE)
cat(sprintf("Full-50 mean Util_Labor_Share = %.4f => Theoretical zero-labor-passthrough multiplier 1/(1-s_L) = %.3f\n",
            mean_LS, 1 / (1 - mean_LS)))

decomp_rows <- list(); k <- 1
for (sp_nm in c("Full50_98_20", "Full50_Reg", "Full50_Dereg", "Full50_HighUnionPriv", "Full50_LowUnionPriv", "Full50_NoPub")) {
  dt_u <- switch(sp_nm,
                 "Full50_98_20"        = panel,
                 "Full50_Reg"          = panel[EverDeregulated == 0],
                 "Full50_Dereg"        = panel[EverDeregulated == 1],
                 "Full50_HighUnionPriv"= panel[HighUnion_Priv == 1],
                 "Full50_LowUnionPriv" = panel[HighUnion_Priv == 0],
                 "Full50_NoPub"        = panel[!(State %in% c("NE", "WA", "TN"))])
  m_gdp_usd  <- feols(as.formula(paste0("d_Util_GDP_Real_pc_USD  ~ d_p_real ", fd_ctrls, " | Year")), data = dt_u, cluster = ~State)
  m_cap_usd  <- feols(as.formula(paste0("d_Util_Cap_Real_pc_USD  ~ d_p_real ", fd_ctrls, " | Year")), data = dt_u, cluster = ~State)
  m_comp_usd <- feols(as.formula(paste0("d_Util_Comp_Real_pc_USD ~ d_p_real ", fd_ctrls, " | Year")), data = dt_u, cluster = ~State)
  m_log_gdp  <- feols(as.formula(paste0("d_gdp_real  ~ d_p_real ", fd_ctrls, " | Year")), data = dt_u, cluster = ~State)
  m_log_cap  <- feols(as.formula(paste0("d_cap_real  ~ d_p_real ", fd_ctrls, " | Year")), data = dt_u, cluster = ~State)
  m_log_cmp  <- feols(as.formula(paste0("d_comp_real ~ d_p_real ", fd_ctrls, " | Year")), data = dt_u, cluster = ~State)
  m_log_job  <- feols(as.formula(paste0("d_jobs      ~ d_p_real ", fd_ctrls, " | Year")), data = dt_u, cluster = ~State)
  m_ls       <- feols(as.formula(paste0("d_ls        ~ d_p_real ", fd_ctrls, " | Year")), data = dt_u, cluster = ~State)
  
  rg <- get_coef(m_gdp_usd, "d_p_real"); rc <- get_coef(m_cap_usd, "d_p_real"); rl <- get_coef(m_comp_usd, "d_p_real")
  rlg <- get_coef(m_log_gdp, "d_p_real"); rlc <- get_coef(m_log_cap, "d_p_real")
  rlw <- get_coef(m_log_cmp, "d_p_real"); rlj <- get_coef(m_log_job, "d_p_real"); rls <- get_coef(m_ls, "d_p_real")
  sL  <- mean(dt_u$Util_Labor_Share, na.rm = TRUE)
  
  decomp_rows[[k]] <- data.table(
    subgroup = sp_nm, n_st = uniqueN(dt_u$State), mean_LS = round(sL, 4),
    usd_dGDP = rg$b, usd_dCap = rc$b, usd_dComp = rl$b, usd_dComp_p = rl$p,
    pct_to_Capital = round(100 * rc$b / rg$b, 1),
    pct_to_Workers = round(100 * rl$b / rg$b, 1),
    elast_GDP = rlg$b, elast_Cap = rlc$b,
    pred_elast_Cap_zeroLabor = rlg$b / (1 - sL),
    elast_CompJob = rlw$b, elast_CompJob_se = rlw$se, elast_CompJob_p = rlw$p,
    elast_Jobs = rlj$b, elast_Jobs_se = rlj$se, elast_Jobs_p = rlj$p,
    b_dLS = rls$b, pred_dLS_zeroLabor = -sL * rlg$b
  )
  k <- k + 1
}
decomp_dt <- rbindlist(decomp_rows)
fwrite(decomp_dt, file.path(out_dir, "kill_x2_03_accounting_decomp_subgroups.csv"))
print(decomp_dt[, .(subgroup, n_st, usd_dGDP = round(usd_dGDP, 1), usd_dCap = round(usd_dCap, 1),
                    usd_dComp = round(usd_dComp, 1), pct_Cap = pct_to_Capital, pct_Work = pct_to_Workers,
                    e_Cap = round(elast_Cap, 3), pred_eCap = round(pred_elast_Cap_zeroLabor, 3),
                    e_Wage = round(elast_CompJob, 3), p_Wage = round(elast_CompJob_p, 3),
                    e_Jobs = round(elast_Jobs, 3), p_Jobs = round(elast_Jobs_p, 3))])

# Formal Interaction Tests: Unionized vs Non-Unionized AND Regulated vs Deregulated
cat("\n=== 2B. FORMAL INTERACTION TESTS: d_p_real x Union & d_p_real x EverDeregulated ===\n")
int_rows <- list(); k <- 1
for (dy in c("d_cap_real", "d_comp_real", "d_jobs", "d_ls")) {
  for (mod_v in c("EverDeregulated", "HighUnion_Priv", "HighUnion_Tot", "TopQ_UnionPriv", "Base_Union_Priv_z")) {
    m <- feols(as.formula(paste0(dy, " ~ d_p_real * ", mod_v, " ", fd_ctrls, " | Year")), data = panel, cluster = ~State)
    r0 <- get_coef(m, "d_p_real")
    ri <- get_coef(m, paste0("d_p_real:", mod_v))
    int_rows[[k]] <- data.table(outcome = dy, moderator = mod_v,
                                b_base = r0$b, p_base = r0$p,
                                b_int = ri$b, se_int = ri$se, p_int = ri$p)
    k <- k + 1
  }
}
int_dt <- rbindlist(int_rows)
fwrite(int_dt, file.path(out_dir, "kill_x2_03_union_dereg_interactions.csv"))
print(int_dt[, .(outcome, moderator, b_base = round(b_base, 4), p_base = round(p_base, 4),
                 b_int = round(b_int, 4), se_int = round(se_int, 4), p_int = round(p_int, 4))])

# ==============================================================================
# 3. DYNAMIC LEAD-1 / LAG-1 / LAG-2 / LAG-3 (DO WORKERS GET A DELAYED RAISE?!)
# ==============================================================================
cat("\n================================================================================\n")
cat("3. DYNAMIC LEAD/LAG DISTRIBUTED LAG & CUMULATIVE LP (t-1 to t+3)\n")
cat("================================================================================\n")

# 3A. Distributed lag: d_y_t ~ d_p_{t+1} + d_p_t + d_p_{t-1} + d_p_{t-2} + d_p_{t-3}
dl_rows <- list(); k <- 1
for (dy in c("d_cap_real", "d_gdp_real", "d_ls", "d_comp_real", "d_comp_tot_real", "d_jobs")) {
  m <- feols(as.formula(paste0(dy, " ~ d_p_real_lead1 + d_p_real + d_p_real_lag1 + d_p_real_lag2 + d_p_real_lag3 ", fd_ctrls, " | Year")),
             data = panel, cluster = ~State)
  trms <- c("d_p_real_lead1", "d_p_real", "d_p_real_lag1", "d_p_real_lag2", "d_p_real_lag3")
  for (tr in trms) {
    r <- get_coef(m, tr)
    dl_rows[[k]] <- data.table(outcome = dy, term = tr, b = r$b, se = r$se, p = r$p, n = r$n)
    k <- k + 1
  }
  # Also compute cumulative sum of lag0 + lag1 + lag2 + lag3 via delta method (vcov)!
  V <- vcov(m)[c("d_p_real", "d_p_real_lag1", "d_p_real_lag2", "d_p_real_lag3"),
               c("d_p_real", "d_p_real_lag1", "d_p_real_lag2", "d_p_real_lag3")]
  b_sum <- sum(coef(m)[c("d_p_real", "d_p_real_lag1", "d_p_real_lag2", "d_p_real_lag3")])
  se_sum <- sqrt(sum(V))
  p_sum <- 2 * pt(abs(b_sum / se_sum), df = 49, lower.tail = FALSE)
  ts_sum <- tost_stats(b_sum, se_sum, df = 49)
  dl_rows[[k]] <- data.table(outcome = dy, term = "CUM_lag0_to_3", b = b_sum, se = se_sum, p = p_sum, n = nobs(m))
  k <- k + 1
}
dl_dt <- rbindlist(dl_rows)
fwrite(dl_dt, file.path(out_dir, "kill_x2_03_rate_rents_distributed_lag.csv"))
print(dl_dt[, .(outcome, term, b = round(b, 4), se = round(se, 4), p = round(p, 4))], nrows = 40)

# 3B. Direct Cumulative Local Projections: (y_{t+h} - y_{t-1}) ~ d_p_real_t + controls | Year for h = -2, 0, 1, 2, 3
# (Check BOTH All 50 states AND High-Union states separately!)
lp_rows <- list(); k <- 1
for (sub_nm in c("Full50", "HighUnion_Priv", "Regulated_PUC")) {
  dt_u <- if (sub_nm == "Full50") copy(panel) else if (sub_nm == "HighUnion_Priv") copy(panel[HighUnion_Priv == 1]) else copy(panel[EverDeregulated == 0])
  n_cl <- uniqueN(dt_u$State)
  for (y_lvl in c("log_Util_CapSurplus_Real_pc", "Util_Labor_Share", "log_Util_Comp_Real_per_Job", "log_Util_Jobs_pc")) {
    for (h in c(-2, 0, 1, 2, 3)) {
      tmp <- copy(dt_u)
      setorder(tmp, State, Year)
      tmp[, y_m1 := shift(get(y_lvl), 1, type = "lag"), by = State]
      tmp[, y_h  := if (h >= 0) shift(get(y_lvl), h, type = "lead") else shift(get(y_lvl), abs(h), type = "lag"), by = State]
      tmp[, dy_h := y_h - y_m1]
      m <- feols(as.formula(paste0("dy_h ~ d_p_real ", fd_ctrls, " | Year")), data = tmp, cluster = ~State)
      r <- get_coef(m, "d_p_real")
      ts <- tost_stats(r$b, r$se, df = n_cl - 1)
      lp_rows[[k]] <- data.table(sample = sub_nm, outcome = y_lvl, h = h, n = r$n,
                                 b = r$b, se = r$se, p = r$p,
                                 ci90_lo = ts$ci90_lo, ci90_hi = ts$ci90_hi, tost_min_M = ts$min_eq_margin)
      k <- k + 1
    }
  }
}
lp_dt <- rbindlist(lp_rows)
fwrite(lp_dt, file.path(out_dir, "kill_x2_03_rate_rents_cumulative_lp.csv"))
print(lp_dt[sample %in% c("Full50", "HighUnion_Priv"), .(sample, out = gsub("log_Util_|_Real|_pc|_per_Job", "", outcome),
                                                         h, b = round(b, 4), se = round(se, 4), p = round(p, 4),
                                                         ci90 = sprintf("[%.3f, %.3f]", ci90_lo, ci90_hi))], nrows = 45)

# ==============================================================================
# 4. DIAGNOSTICS: 50/50 LOSO, 4/4 LORO, B=500 STATE-BLOCK RI, SENSEMAKR
# ==============================================================================
cat("\n================================================================================\n")
cat("4. DIAGNOSTICS (Full 50 FD: 50/50 LOSO, 4/4 LORO, B=500 RI, SENSEMAKR)\n")
cat("================================================================================\n")

all_st <- sort(unique(panel$State))
all_rg <- sort(unique(panel$CensusRegion))

diag_loso <- rbindlist(lapply(c("d_cap_real", "d_ls", "d_comp_real", "d_jobs"), function(dy) {
  fml <- as.formula(paste0(dy, " ~ d_p_real ", fd_ctrls, " | Year"))
  l_st <- rbindlist(lapply(all_st, function(s) {
    r <- get_coef(feols(fml, data = panel[State != s], cluster = ~State), "d_p_real")
    data.table(type = "LOSO_50", outcome = dy, dropped = s, b = r$b, se = r$se, p = r$p)
  }))
  l_rg <- rbindlist(lapply(all_rg, function(rg) {
    r <- get_coef(feols(fml, data = panel[CensusRegion != rg], cluster = ~State), "d_p_real")
    data.table(type = "LORO_4", outcome = dy, dropped = rg, b = r$b, se = r$se, p = r$p)
  }))
  rbindlist(list(l_st, l_rg))
}))
fwrite(diag_loso, file.path(out_dir, "kill_x2_03_rate_rents_loso_loro.csv"))
print(diag_loso[, .(n_drops = .N, min_b = round(min(b), 4), max_b = round(max(b), 4),
                    min_p = round(min(p), 5), max_p = round(max(p), 5),
                    worst_drop = dropped[which.max(p)]), by = .(type, outcome)])

# B=500 state-block RI (permute d_p_real time series across states!)
B <- 500L
p_mat <- dcast(panel, Year ~ State, value.var = "d_p_real")
ri_rows <- list(); k <- 1
for (dy in c("d_cap_real", "d_ls", "d_comp_real", "d_jobs")) {
  fml <- as.formula(paste0(dy, " ~ d_p_real ", fd_ctrls, " | Year"))
  obs_b <- get_coef(feols(fml, data = panel, cluster = ~State), "d_p_real")$b
  perm_b <- numeric(B)
  base_d <- panel[, c("State", "Year", dy, "d_gas_real", "NA_Gas_Elec", "d_coal_real", "NA_Coal_Elec", "d_gen", "d_cdd", "d_hdd", "d_rgdp"), with = FALSE]
  for (b_i in seq_len(B)) {
    perm_st <- sample(all_st, length(all_st), replace = FALSE)
    pm <- copy(p_mat)
    setnames(pm, all_st, perm_st)
    pl <- melt(pm, id.vars = "Year", variable.name = "State", value.name = "d_p_perm", variable.factor = FALSE)
    tmp <- merge(base_d, pl, by = c("State", "Year"))
    m <- feols(as.formula(paste0(dy, " ~ d_p_perm ", fd_ctrls, " | Year")), data = tmp)
    perm_b[b_i] <- unname(coef(m)["d_p_perm"])
  }
  ri_p <- (1 + sum(abs(perm_b) >= abs(obs_b))) / (1 + B)
  ri_rows[[k]] <- data.table(outcome = dy, B = B, obs_b = obs_b, ri_p = ri_p)
  k <- k + 1
}
ri_dt <- rbindlist(ri_rows)
fwrite(ri_dt, file.path(out_dir, "kill_x2_03_rate_rents_ri_B500.csv"))
print(ri_dt)

# sensemakr for d_cap_real & d_ls
sm_rows <- list(); k <- 1
for (dy in c("d_cap_real", "d_ls")) {
  df_sm <- as.data.frame(panel[!is.na(get(dy)) & !is.na(d_p_real) & !is.na(d_gas_real) & !is.na(d_gen) & !is.na(d_rgdp)])
  lm_m <- lm(as.formula(paste0(dy, " ~ d_p_real + d_gas_real + d_coal_real + d_gen + d_cdd + d_hdd + d_rgdp + factor(Year)")), data = df_sm)
  sm <- sensemakr(model = lm_m, treatment = "d_p_real", benchmark_covariates = c("d_gas_real", "d_gen", "d_rgdp"), kd = 1:3)
  ss <- sm$sensitivity_stats
  sm_rows[[k]] <- data.table(outcome = dy, estimate = ss$estimate, se = ss$se, t_stat = ss$t_statistic,
                             r2yd_x = ss$r2yd.x, rv_q = ss$rv_q, rv_qa = ss$rv_qa)
  k <- k + 1
}
sm_dt <- rbindlist(sm_rows)
fwrite(sm_dt, file.path(out_dir, "kill_x2_03_rate_rents_sensemakr.csv"))
print(sm_dt)

cat("\nDONE: kill_x2_03_target2_rate_rents.R completed cleanly.\n")
