#!/usr/bin/env Rscript
# ==============================================================================
# RED-TEAM R1 — TARGET 3: C2c (Costless-Transition TOST Null)
# Tests:
#   1. Sectoral Electricity Prices Attack: Residential vs Industrial vs Commercial
#      vs Res/Ind Ratio across State+Year, Region^Year, State[Year]+Year, AND
#      107 Contiguous Border-Pairs (PairID^Year + State FE, State+PairID CL)
#      + Price-scale illusion (i(Year, log(Price_1998))), EverDeregulated^Year,
#      Leads/Lags pre-trend audit, & 50-state LOSO
#   2. 107 Contiguous Border-Pairs TOST Equivalence Bounds on Macro & BEA SAINC6N:
#      log(RealGDPPerCapita_2012USD), log(JobsPerCapita), log(WagesPerWorker),
#      log(Comp_PerJob_USD), Comp_Manufacturing_Share (+ log), Comp_CoalExOG_Share,
#      Comp_HeavyCivil_Share (All 48 contiguous AND No-ND 47 contiguous)
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(fixest)
})
setFixest_notes(FALSE)
options(scipen = 999, width = 170)

out_dir <- "awh/outputs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

raw <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds") %>%
  arrange(State, Year)
borders <- read_csv("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/state_borders.csv",
                    show_col_types = FALSE)

p98 <- raw %>%
  filter(Year == 1998L) %>%
  select(State,
         P98_Res = Price_Elec_Res,
         P98_Ind = Price_Elec_Ind,
         P98_Com = Price_Elec_Com,
         P98_All = Price_Elec_All)

d <- raw %>%
  left_join(p98, by = "State") %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    RPS_binding_lead2 = lead(RPS_binding, 2),
    RPS_binding_lead1 = lead(RPS_binding, 1),
    RPS_binding_lag1  = lag(RPS_binding, 1),
    RPS_binding_lag2  = lag(RPS_binding, 2),
    RPS_binding_lag3  = lag(RPS_binding, 3),
    climate_irt_lead2 = lead(climate_irt, 2),
    climate_irt_lead1 = lead(climate_irt, 1),
    climate_irt_lag1  = lag(climate_irt, 1),
    climate_irt_lag2  = lag(climate_irt, 2),
    climate_irt_lag3  = lag(climate_irt, 3)
  ) %>%
  ungroup() %>%
  mutate(
    log_P_Res   = log(Price_Elec_Res),
    log_P_Ind   = log(Price_Elec_Ind),
    log_P_Com   = log(Price_Elec_Com),
    log_P_All   = log(Price_Elec_All),
    log_RGDPpc  = log(RealGDPPerCapita_2012USD),
    log_JobsPC  = log(JobsPerCapita),
    log_WagesPW = log(WagesPerWorker),
    log_CompPJ  = log(Comp_PerJob_USD),
    log_CompMfg = log(Comp_Manufacturing_Share),
    log_CompHvy = log(Comp_HeavyCivil_Share),
    log1p_CompCoal = log1p(Comp_CoalExOG_Share),
    Wave17_20   = as.integer(Year >= 2017L)
  )

# Full-sample SDs (matching kill_c2_two_transitions.R)
sd_cirt <- sd(d$climate_irt_lag1, na.rm = TRUE)
sd_rps  <- sd(d$RPS_binding_lag1, na.rm = TRUE)
cat(sprintf("Treatment SDs (Full 50): climate_irt_lag1 = %.4f | RPS_binding_lag1 = %.4f (note: +1 SD RPS = %.2f pp)\n",
            sd_cirt, sd_rps, sd_rps))

# Build 48-state contiguous & 107-pair stacked panels
d48 <- d %>% filter(!(State %in% c("AK", "HI")))
pair_all <- bind_rows(
  borders %>% transmute(PairID, State = State1, Neighbor = State2),
  borders %>% transmute(PairID, State = State2, Neighbor = State1)
) %>%
  left_join(d48, by = "State")

pair_nond <- pair_all %>% filter(State != "ND", Neighbor != "ND")
cat(sprintf("Border-pair panels: All48 = %d pairs (%d rows) | NoND47 = %d pairs (%d rows)\n\n",
            n_distinct(pair_all$PairID), nrow(pair_all),
            n_distinct(pair_nond$PairID), nrow(pair_nond)))

# Exact TOST helper
tost_row <- function(mod, xvar, xsd, meta_list) {
  ct <- coeftable(mod)
  if (!xvar %in% rownames(ct)) return(NULL)
  b_raw  <- unname(ct[xvar, 1])
  se_raw <- unname(ct[xvar, 2])
  b  <- b_raw * xsd
  se <- se_raw * xsd
  p_nhst <- unname(ct[xvar, 4])
  df_t <- tryCatch(as.numeric(degrees_freedom(mod, "t")), error = function(e) 45)
  t90 <- qt(0.95, df = df_t)
  t95 <- qt(0.975, df = df_t)
  lo90 <- b - t90 * se; hi90 <- b + t90 * se
  lo95 <- b - t95 * se; hi95 <- b + t95 * se
  p_tost <- function(D) {
    max(pt((b + D) / se, df = df_t, lower.tail = FALSE),
        pt((D - b) / se, df = df_t, lower.tail = FALSE))
  }
  bind_cols(
    as_tibble(meta_list),
    tibble(
      est_raw = b_raw, se_raw = se_raw,
      est_1sd = b, se_1sd = se, p_nhst = p_nhst, df = df_t, n = nobs(mod),
      lo90 = lo90, hi90 = hi90, lo95 = lo95, hi95 = hi95,
      delta_min05 = max(abs(lo90), abs(hi90)),
      p_tost_1pct = p_tost(0.01),
      p_tost_2pct = p_tost(0.02),
      p_tost_3pct = p_tost(0.03),
      p_tost_5pct = p_tost(0.05)
    )
  )
}

# ==============================================================================
# PART 1: SECTORAL ELECTRICITY PRICES ATTACK (RES vs IND vs COM vs RES/IND RATIO)
# ==============================================================================
cat("==============================================================================\n")
cat("PART 1: SECTORAL ELECTRICITY PRICES ATTACK (RES vs IND vs COM vs RES/IND)\n")
cat("==============================================================================\n")

price_dvs <- c("log_P_Res", "log_P_Ind", "log_P_Com", "log_P_All", "log_Elec_ResInd_Ratio",
               "Price_Elec_Res", "Price_Elec_Ind", "Elec_ResInd_Ratio")

price_specs <- list(
  list(lbl = "Full50_TWFE",       dat = d,                        fe = "State + Year",              vc = ~State,          extra = ""),
  list(lbl = "Full50_RegYr",      dat = d,                        fe = "State + CensusRegion^Year", vc = ~State,          extra = ""),
  list(lbl = "Full50_StateTrd",   dat = d,                        fe = "State[Year] + Year",        vc = ~State,          extra = ""),
  list(lbl = "Full48_TWFE",       dat = d48,                      fe = "State + Year",              vc = ~State,          extra = ""),
  list(lbl = "Full48_RegYr",      dat = d48,                      fe = "State + CensusRegion^Year", vc = ~State,          extra = ""),
  list(lbl = "Full48_StateTrd",   dat = d48,                      fe = "State[Year] + Year",        vc = ~State,          extra = ""),
  list(lbl = "BorderPairs107",    dat = pair_all,                 fe = "State + PairID^Year",       vc = ~State + PairID, extra = ""),
  list(lbl = "BorderPairs_NoND",  dat = pair_nond,                fe = "State + PairID^Year",       vc = ~State + PairID, extra = ""),
  list(lbl = "Full48_DeregYr",    dat = d48,                      fe = "State + CensusRegion^Year + EverDeregulated^Year", vc = ~State, extra = ""),
  list(lbl = "BP107_PlusP98Yr",   dat = pair_all,                 fe = "State + PairID^Year",       vc = ~State + PairID, extra = " + i(Year, log(P98_All))")
)

p_rows <- list()
for (sp in price_specs) {
  for (tr_info in list(list("RPS_binding_lag1", sd_rps), list("climate_irt_lag1", sd_cirt))) {
    tr <- tr_info[[1]]; xsd <- tr_info[[2]]
    for (dv in price_dvs) {
      # For P98 control on specific price series, match exact 1998 price
      extra_use <- sp$extra
      if (nzchar(extra_use)) {
        p98_col <- case_when(
          grepl("Res$", dv) ~ "log(P98_Res)",
          grepl("Ind$", dv) ~ "log(P98_Ind)",
          grepl("Com$", dv) ~ "log(P98_Com)",
          grepl("ResInd", dv) ~ "log(P98_Res/P98_Ind)",
          TRUE ~ "log(P98_All)"
        )
        extra_use <- paste0(" + i(Year, ", p98_col, ")")
      }
      m <- tryCatch(feols(as.formula(paste0(dv, " ~ ", tr, extra_use, " | ", sp$fe)),
                          data = sp$dat, vcov = sp$vc), error = function(e) NULL)
      if (!is.null(m)) {
        p_rows[[length(p_rows)+1]] <- tost_row(m, tr, xsd, list(spec = sp$lbl, tr = tr, dv = dv))
      }
    }
  }
}
df_prices <- bind_rows(p_rows)
write_csv(df_prices, file.path(out_dir, "redteam_r1_c2c_1_sectoral_prices.csv"))

cat("\n--- 1A. Sectoral Electricity Prices (+1 SD Policy Shock) across FEs & 107 Border-Pairs ---\n")
print(as.data.frame(df_prices %>%
  filter(dv %in% c("log_P_Res", "log_P_Ind", "log_P_Com", "log_P_All", "log_Elec_ResInd_Ratio"),
         spec %in% c("Full50_TWFE", "Full50_RegYr", "Full50_StateTrd", "BorderPairs107", "BorderPairs_NoND", "BP107_PlusP98Yr")) %>%
  select(tr, dv, spec, est_1sd, se_1sd, p_nhst, delta_min05, p_tost_2pct, p_tost_3pct, p_tost_5pct) %>%
  arrange(tr, dv, spec) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 1B. Lead/Lag Pre-Trend Forensics on Sectoral Prices (TWFE & BorderPairs107)
p_ll_rows <- list()
for (sp in list(list("Full48_TWFE", d48, "State + Year", ~State),
                list("BorderPairs107", pair_all, "State + PairID^Year", ~State + PairID))) {
  for (dv in c("log_P_Res", "log_P_Ind", "log_P_Com", "log_Elec_ResInd_Ratio")) {
    for (tr_base in list(list("RPS_binding", sd_rps), list("climate_irt", sd_cirt))) {
      for (suf in c("_lead2", "_lead1", "", "_lag1", "_lag2", "_lag3")) {
        tr <- paste0(tr_base[[1]], suf)
        m <- feols(as.formula(paste0(dv, " ~ ", tr, " | ", sp[[3]])), data = sp[[2]], vcov = sp[[4]])
        p_ll_rows[[length(p_ll_rows)+1]] <- tost_row(m, tr, tr_base[[2]],
          list(spec = sp[[1]], dv = dv, tr_base = tr_base[[1]], timing = ifelse(suf == "", "lag0", sub("^_", "", suf))))
      }
    }
  }
}
df_p_ll <- bind_rows(p_ll_rows)
write_csv(df_p_ll, file.path(out_dir, "redteam_r1_c2c_1b_prices_leadlag.csv"))

cat("\n--- 1B. Sectoral Price Pre-Trend Check (Leads 2,1 vs Lags 0,1,2,3; BorderPairs107) ---\n")
print(as.data.frame(df_p_ll %>%
  filter(spec == "BorderPairs107", dv %in% c("log_P_Res", "log_P_Ind", "log_Elec_ResInd_Ratio")) %>%
  select(tr_base, dv, timing, est_1sd, se_1sd, p_nhst) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# PART 2: 107 CONTIGUOUS BORDER-PAIRS TOST ON MACRO + BEA SAINC6N COMPENSATION
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 2: MACRO & BEA SAINC6N COMPENSATION TOST (TWFE, REGYR, TRENDS, BORDER-PAIRS)\n")
cat("==============================================================================\n")

macro_dvs <- c("log_RGDPpc", "log_JobsPC", "log_WagesPW", "log_CompPJ",
               "Comp_Manufacturing_Share", "log_CompMfg",
               "Comp_CoalExOG_Share", "log1p_CompCoal",
               "Comp_HeavyCivil_Share", "log_CompHvy",
               "log_P_Res", "log_P_Ind", "log_P_Com", "log_Elec_ResInd_Ratio")

macro_specs <- list(
  list(lbl = "All48_TWFE",         dat = d48,                              fe = "State + Year",              vc = ~State),
  list(lbl = "All48_RegYr",        dat = d48,                              fe = "State + CensusRegion^Year", vc = ~State),
  list(lbl = "All48_StateTrd",     dat = d48,                              fe = "State[Year] + Year",        vc = ~State),
  list(lbl = "All48_BorderPairs",  dat = pair_all,                         fe = "State + PairID^Year",       vc = ~State + PairID),
  list(lbl = "NoND47_TWFE",        dat = d48 %>% filter(State != "ND"),    fe = "State + Year",              vc = ~State),
  list(lbl = "NoND47_RegYr",       dat = d48 %>% filter(State != "ND"),    fe = "State + CensusRegion^Year", vc = ~State),
  list(lbl = "NoND47_StateTrd",    dat = d48 %>% filter(State != "ND"),    fe = "State[Year] + Year",        vc = ~State),
  list(lbl = "NoND47_BorderPairs", dat = pair_nond,                        fe = "State + PairID^Year",       vc = ~State + PairID)
)

m_rows <- list()
for (sp in macro_specs) {
  for (tr_info in list(list("climate_irt_lag1", sd_cirt), list("RPS_binding_lag1", sd_rps))) {
    tr <- tr_info[[1]]; xsd <- tr_info[[2]]
    for (dv in macro_dvs) {
      m <- tryCatch(feols(as.formula(paste0(dv, " ~ ", tr, " | ", sp$fe)),
                          data = sp$dat, vcov = sp$vc), error = function(e) NULL)
      if (!is.null(m)) {
        m_rows[[length(m_rows)+1]] <- tost_row(m, tr, xsd, list(spec = sp$lbl, tr = tr, dv = dv))
      }
    }
  }
}
df_macro <- bind_rows(m_rows)
write_csv(df_macro, file.path(out_dir, "redteam_r1_c2c_2_macro_sainc6n_borderpairs_tost.csv"))

cat("\n--- 2A. Macro & BEA SAINC6N TOST: All48 vs NoND47 Border-Pairs vs State+Year ---\n")
print(as.data.frame(df_macro %>%
  filter(spec %in% c("All48_TWFE", "All48_BorderPairs", "NoND47_TWFE", "NoND47_BorderPairs"),
         dv %in% c("log_RGDPpc", "log_JobsPC", "log_WagesPW", "log_CompPJ",
                   "Comp_Manufacturing_Share", "log_CompMfg",
                   "Comp_CoalExOG_Share", "Comp_HeavyCivil_Share", "log_CompHvy")) %>%
  select(tr, dv, spec, est_1sd, se_1sd, p_nhst, delta_min05, p_tost_1pct, p_tost_2pct, p_tost_3pct) %>%
  arrange(tr, dv, spec) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 2B. Lead/Lag Pre-Trend Check on ANY Sectoral Compensation or Price Outcome under Border-Pairs!
s_ll_rows <- list()
for (dv in c("log_RGDPpc", "log_CompPJ", "Comp_Manufacturing_Share", "log_CompMfg", "Comp_CoalExOG_Share", "Comp_HeavyCivil_Share")) {
  for (tr_base in list(list("climate_irt", sd_cirt), list("RPS_binding", sd_rps))) {
    for (suf in c("_lead2", "_lead1", "", "_lag1", "_lag2", "_lag3")) {
      tr <- paste0(tr_base[[1]], suf)
      m <- feols(as.formula(paste0(dv, " ~ ", tr, " | State + PairID^Year")),
                 data = pair_nond, vcov = ~State + PairID)
      s_ll_rows[[length(s_ll_rows)+1]] <- tost_row(m, tr, tr_base[[2]],
        list(spec = "NoND47_BorderPairs", dv = dv, tr_base = tr_base[[1]], timing = ifelse(suf == "", "lag0", sub("^_", "", suf))))
    }
  }
}
df_s_ll <- bind_rows(s_ll_rows)
write_csv(df_s_ll, file.path(out_dir, "redteam_r1_c2c_2b_sainc6n_borderpairs_leadlag.csv"))

cat("\n--- 2B. Pre-Trend Audit (Leads 2,1 vs Lags 0..3) on BEA SAINC6N under NoND47 Border-Pairs ---\n")
print(as.data.frame(df_s_ll %>%
  filter(dv %in% c("Comp_Manufacturing_Share", "log_CompMfg", "Comp_CoalExOG_Share", "Comp_HeavyCivil_Share")) %>%
  select(tr_base, dv, timing, est_1sd, se_1sd, p_nhst) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 2C. 48-State LOSO Jackknife on Border-Pair Price & Compensation Results (check outlier sensitivity!)
loso_bp_rows <- list()
sts48 <- sort(unique(d48$State))
for (dv in c("log_P_Res", "log_P_Ind", "log_Elec_ResInd_Ratio", "log_RGDPpc", "log_CompPJ", "log_CompMfg", "Comp_CoalExOG_Share")) {
  for (tr_info in list(list("RPS_binding_lag1", sd_rps), list("climate_irt_lag1", sd_cirt))) {
    tr <- tr_info[[1]]; xsd <- tr_info[[2]]
    m0 <- feols(as.formula(paste0(dv, " ~ ", tr, " | State + PairID^Year")),
                data = pair_all, vcov = ~State + PairID)
    b0 <- unname(coef(m0)[tr]) * xsd
    p0 <- unname(coeftable(m0)[tr, 4])
    li <- map_dfr(sts48, function(st) {
      mi <- feols(as.formula(paste0(dv, " ~ ", tr, " | State + PairID^Year")),
                  data = pair_all %>% filter(State != st, Neighbor != st), vcov = ~State + PairID)
      ct <- coeftable(mi)
      tibble(dropped = st, est = ct[tr,1]*xsd, p = ct[tr,4])
    })
    loso_bp_rows[[length(loso_bp_rows)+1]] <- tibble(
      dv = dv, tr = tr, full_est_1sd = b0, full_p = p0,
      min_est = min(li$est), max_est = max(li$est),
      min_p = min(li$p), min_p_st = li$dropped[which.min(li$p)],
      max_p = max(li$p), max_p_st = li$dropped[which.max(li$p)],
      n_sig05 = sum(li$p < 0.05)
    )
  }
}
df_loso_bp <- bind_rows(loso_bp_rows)
write_csv(df_loso_bp, file.path(out_dir, "redteam_r1_c2c_3_borderpairs_loso48.csv"))

cat("\n--- 2C. 48-State LOSO Jackknife under 107 Border-Pairs (Prices + Macro + SAINC6N) ---\n")
print(as.data.frame(df_loso_bp %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

cat("\n=== RED-TEAM R1 TARGET 3 (C2c COSTLESS-TRANSITION NULL) COMPLETE ===\n")
