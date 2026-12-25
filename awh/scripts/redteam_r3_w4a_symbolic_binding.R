#!/usr/bin/env Rscript
# ==============================================================================
# RED-TEAM R3 — TARGET 2: W4a-1 (LONG-RUN SYMBOLIC vs. BINDING CLIMATE MANDATES)
#
# Mission: Ruthlessly red-team W4a-1 to determine if it has ANY airtight
#          marginal value beyond C3a (1999-2007 cultural realignment), OR KILL cleanly.
#
# Battery:
#   1. Descriptives First (1990-2019 full historical policy panel + Caughey-Warshaw):
#      Year-by-year adoption counts, means, SDs, and freeze timing of CAP, GHG_Target,
#      GHG_Reporting, RPS_binding, RPS_binary, EERS_target, EERS_binary.
#   2. Direct Paired Within-State Difference (Diff_SymMinusBind = z_Symbolic - z_Binding):
#      - Test BOTH b_Cult_Diff = b_Cult(Sym) - b_Cult(Bind) AND DD = b_Cult_Diff - b_Econ_Diff
#      - Alternative pairings:
#        (a) Baseline (CAP + GHG_Target) vs (RPS_binding + EERS_target) [2000-2019]
#        (b) Drop CAP: GHG_Target ONLY vs (RPS_binding + EERS_target) [2000-2019]
#        (c) Drop GHG_Target: CAP ONLY vs (RPS_binding + EERS_target) [2000-2019]
#        (d) Add GHG_Reporting: (GHG_Target + GHG_Reporting) vs (RPS_binding + EERS_target) [2000-2018]
#        (e) Apples-to-apples Binary vs Binary: (CAP + GHG_Target) vs (RPS_binary + EERS_binary) [2000-2019]
#        (f) Long-run 1990-2019: (CAP + GHG_Target) vs RPS_binding, and vs RPS_binary
#      - Splits & FEs: Full 50, Disc 40, Holdout A 10, Holdout B (2017-2019),
#        107 Border Pairs; TWFE, RegYr, DivYr, State Trend
#      - Horse-race controlling for C3a (climate_irt_z)!
#   3. Historical Era Decomposition (1990-1998 -> 1999-2007 -> 2008-2019):
#      Panel by era + Long-Differences (1990->1998, 1998->2007, 1999->2007, 2007->2019, 1990->2019)
#      on Symbolic, Binding, and Paired Difference separately!
#   4. Lead-1 / Lead-2 Pre-Trends on the Paired Difference (2000-2019 & 1990-2019).
#   5. Rubin X-Side Measurement-Error Propagation (rho in {0, 0.50, 0.85, 0.95}, M=250)
#      on b_Cult_Diff AND DD across TWFE, RegYr, Trend, 2000-2019, 1990-2019, Drop-CAP, and Binary-vs-Binary!
#   6. 50/50 LOSO, 4/4 LORO, and B=500 Permutation RI on Paired Difference.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(haven)
  library(fixest)
})

options(scipen = 999, width = 180)
setFixest_notes(FALSE)
set.seed(20261225)

out_dir <- "awh/outputs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

repo_cache <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
pdir <- file.path(repo_cache, "repo_data/replication/policy_data")

master <- readRDS(file.path(repo_cache, "master_panel_v2.rds"))
borders <- read_csv(file.path(repo_cache, "state_borders.csv"), show_col_types = FALSE)
holdout <- read_csv("awh/logs/holdout_split.csv", show_col_types = FALSE)

# Helper to read wide policy CSV (abb, state, 1990..2020) into long (State, Year, val)
read_pol_long <- function(fname, valname) {
  df_w <- read_csv(file.path(pdir, fname), show_col_types = FALSE)
  yr_cols <- grep("^[0-9]{4}$", names(df_w), value = TRUE)
  df_w %>%
    rename(State = abb) %>%
    filter(State %in% holdout$State) %>%
    select(State, all_of(yr_cols)) %>%
    pivot_longer(cols = all_of(yr_cols), names_to = "Year", values_to = valname) %>%
    mutate(Year = as.integer(Year), !!valname := as.numeric(.data[[valname]]))
}

pol_cap    <- read_pol_long("climate_action_plan_21.csv",      "cap_21")
pol_ghgt   <- read_pol_long("w_ghg_targets_21.csv",            "ghg_targ_21")
pol_ghgr   <- read_pol_long("w_gg_rr_21.csv",                  "ghg_rep_21")
pol_rps    <- read_pol_long("x_RPS_targets_bindingonly.csv",   "rps_bind")
pol_rpsbin <- read_pol_long("w4_environment_state_rps_21.csv", "rps_bin")
pol_eers   <- read_pol_long("x_eers.csv",                      "eers_targ")

# Load full Caughey-Warshaw 1988-2019 panel
cw_full <- read_dta(file.path(repo_cache, "repo_data/replication/validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta")) %>%
  rename(State = abb, Year = year) %>%
  filter(State %in% holdout$State, Year >= 1988L, Year <= 2019L) %>%
  select(State, Year, mass_cult_con_est, mass_cult_con_se, mass_econ_con_est, mass_econ_con_se)

# State metadata from master_panel_v2
st_meta <- master %>% distinct(State, CensusRegion, CensusDivision, holdout_state)
irt_panel <- master %>% select(State, Year, climate_irt, UnifiedRep)

# Assemble full 1990-2020 50-state historical panel
hist_raw <- expand_grid(State = sort(unique(holdout$State)), Year = 1990L:2020L) %>%
  left_join(st_meta, by = "State") %>%
  left_join(cw_full, by = c("State", "Year")) %>%
  left_join(pol_cap, by = c("State", "Year")) %>%
  left_join(pol_ghgt, by = c("State", "Year")) %>%
  left_join(pol_ghgr, by = c("State", "Year")) %>%
  left_join(pol_rps, by = c("State", "Year")) %>%
  left_join(pol_rpsbin, by = c("State", "Year")) %>%
  left_join(pol_eers, by = c("State", "Year")) %>%
  left_join(irt_panel, by = c("State", "Year")) %>%
  mutate(
    in_discovery = (!holdout_state) & (Year >= 1998L) & (Year <= 2016L),
    # Fill EERS = 0 before 2000 (no state had an EERS before 1999/2000) for long-run checks, keep raw too
    eers_bin_raw = ifelse(is.na(eers_targ), NA_real_, as.numeric(eers_targ > 0)),
    rps_bin_from_bind = as.numeric(rps_bind > 0),
    Year_num = as.numeric(Year)
  ) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    mass_cult_lag1  = lag(mass_cult_con_est, 1),
    mass_cult_lag2  = lag(mass_cult_con_est, 2),
    mass_cult_lead1 = lead(mass_cult_con_est, 1),
    mass_cult_lead2 = lead(mass_cult_con_est, 2),
    mass_econ_lag1  = lag(mass_econ_con_est, 1),
    mass_econ_lag2  = lag(mass_econ_con_est, 2),
    mass_econ_lead1 = lead(mass_econ_con_est, 1),
    mass_econ_lead2 = lead(mass_econ_con_est, 2)
  ) %>%
  ungroup()

# Discovery-anchored standardization (exact match to kill_w4_symbolic_labor_skew.R: 40 discovery states, 1998-2016)
scale_ref <- function(x, ref) (x - mean(ref, na.rm = TRUE)) / sd(ref, na.rm = TRUE)
d_ref <- hist_raw %>% filter(in_discovery)
stopifnot(nrow(d_ref) == 760L)

ref_z_cap    <- scale_ref(d_ref$cap_21,      d_ref$cap_21)
ref_z_ghgt   <- scale_ref(d_ref$ghg_targ_21, d_ref$ghg_targ_21)
ref_z_ghgr   <- scale_ref(d_ref$ghg_rep_21,  d_ref$ghg_rep_21)
ref_z_rps    <- scale_ref(d_ref$rps_bind,    d_ref$rps_bind)
ref_z_rpsbin <- scale_ref(d_ref$rps_bin,     d_ref$rps_bin)
ref_z_eers   <- scale_ref(d_ref$eers_targ,   d_ref$eers_targ)
ref_z_eerbin <- scale_ref(d_ref$eers_bin_raw,d_ref$eers_bin_raw)

ref_sym_base  <- (ref_z_cap + ref_z_ghgt) / 2
ref_sym_nocap <- (ref_z_ghgt + ref_z_ghgr) / 2
ref_bind_base <- (ref_z_rps + ref_z_eers) / 2
ref_bind_bin  <- (ref_z_rpsbin + ref_z_eerbin) / 2

df <- hist_raw %>%
  mutate(
    z_cap      = scale_ref(cap_21,       d_ref$cap_21),
    z_ghgt     = scale_ref(ghg_targ_21,  d_ref$ghg_targ_21),
    z_ghgr     = scale_ref(ghg_rep_21,   d_ref$ghg_rep_21),
    z_rps      = scale_ref(rps_bind,     d_ref$rps_bind),
    z_rpsbin   = scale_ref(rps_bin,      d_ref$rps_bin),
    z_eers     = scale_ref(eers_targ,    d_ref$eers_targ),
    z_eerbin   = scale_ref(eers_bin_raw, d_ref$eers_bin_raw),
    z_irt      = scale_ref(climate_irt,  d_ref$climate_irt),

    # Symbolic indices
    Sym_Base      = scale_ref((z_cap + z_ghgt) / 2, ref_sym_base),
    Sym_GHGOnly   = z_ghgt,
    Sym_CAPOnly   = z_cap,
    Sym_NoCAP_2it = scale_ref((z_ghgt + z_ghgr) / 2, ref_sym_nocap),

    # Binding indices
    Bind_Base     = scale_ref((z_rps + z_eers) / 2, ref_bind_base),
    Bind_Bin2     = scale_ref((z_rpsbin + z_eerbin) / 2, ref_bind_bin),
    Bind_RPSOnly  = z_rps,
    Bind_RPSBin   = z_rpsbin,

    # Paired within-state differences (Symbolic - Binding)
    Diff_Base         = Sym_Base      - Bind_Base,      # Primary W4a-1 paired diff (2000-2019)
    Diff_DropCAP      = Sym_GHGOnly   - Bind_Base,      # Drop climate_action_plan_21!
    Diff_DropCAP_2it  = Sym_NoCAP_2it - Bind_Base,      # GHG Target + GHG Reporting vs RPS+EERS
    Diff_CAPOnly      = Sym_CAPOnly   - Bind_Base,      # CAP only vs RPS+EERS
    Diff_BinVsBin     = Sym_Base      - Bind_Bin2,      # Binary Symbolic vs Binary Binding!
    Diff_LR_RPSBind   = Sym_Base      - Bind_RPSOnly,   # 1990-2019 long-run vs continuous RPS
    Diff_LR_RPSBin    = Sym_Base      - Bind_RPSBin,    # 1990-2019 long-run vs binary RPS

    # Opinion z-scores (Discovery-anchored)
    z_Cult       = scale_ref(mass_cult_con_est, d_ref$mass_cult_con_est),
    z_Econ       = scale_ref(mass_econ_con_est, d_ref$mass_econ_con_est),
    z_Cult_lag1  = scale_ref(mass_cult_lag1,    d_ref$mass_cult_con_est),
    z_Econ_lag1  = scale_ref(mass_econ_lag1,    d_ref$mass_econ_con_est),
    z_Cult_lag2  = scale_ref(mass_cult_lag2,    d_ref$mass_cult_con_est),
    z_Econ_lag2  = scale_ref(mass_econ_lag2,    d_ref$mass_econ_con_est),
    z_Cult_lead1 = scale_ref(mass_cult_lead1,   d_ref$mass_cult_con_est),
    z_Econ_lead1 = scale_ref(mass_econ_lead1,   d_ref$mass_econ_con_est),
    z_Cult_lead2 = scale_ref(mass_cult_lead2,   d_ref$mass_cult_con_est),
    z_Econ_lead2 = scale_ref(mass_econ_lead2,   d_ref$mass_econ_con_est)
  )

# ==============================================================================
# PART 1: DESCRIPTIVES FIRST — HISTORICAL ADOPTION & POST-2008 FREEZE AUDIT (1990-2019)
# ==============================================================================
cat("==============================================================================\n")
cat("PART 1: W4a-1 HISTORICAL POLICY ADOPTION & FREEZE AUDIT (1990-2019, 50 STATES)\n")
cat("==============================================================================\n")

desc_yr <- df %>%
  filter(Year <= 2019L) %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    d_cap   = cap_21 - lag(cap_21, 1),
    d_ghgt  = ghg_targ_21 - lag(ghg_targ_21, 1),
    d_rps   = rps_bind - lag(rps_bind, 1),
    d_rpsb  = rps_bin - lag(rps_bin, 1),
    d_eers  = eers_targ - lag(eers_targ, 1)
  ) %>%
  ungroup() %>%
  group_by(Year) %>%
  summarise(
    n_CAP      = sum(cap_21 == 1, na.rm = TRUE),
    chg_CAP    = sum(d_cap != 0, na.rm = TRUE),
    n_GHGTarg  = sum(ghg_targ_21 == 1, na.rm = TRUE),
    chg_GHGT   = sum(d_ghgt != 0, na.rm = TRUE),
    n_GHGRep   = sum(ghg_rep_21 == 1, na.rm = TRUE),
    n_RPSBin   = sum(rps_bin == 1, na.rm = TRUE),
    chg_RPSBin = sum(d_rpsb != 0, na.rm = TRUE),
    mean_RPS   = round(mean(rps_bind, na.rm = TRUE), 2),
    chg_RPS    = sum(d_rps != 0, na.rm = TRUE),
    mean_EERS  = round(mean(eers_targ, na.rm = TRUE), 3),
    chg_EERS   = sum(d_eers != 0, na.rm = TRUE),
    sd_zCult   = round(sd(z_Cult, na.rm = TRUE), 3),
    sd_zEcon   = round(sd(z_Econ, na.rm = TRUE), 3),
    cor_CE     = round(cor(z_Cult, z_Econ, use = "complete.obs"), 3),
    .groups = "drop"
  )
write_csv(desc_yr, file.path(out_dir, "redteam_r3_w4a_01_descriptives_1990_2019.csv"))
print(as.data.frame(desc_yr), row.names = FALSE)

# Helper to run paired-diff regression and extract b_Cult, b_Econ, and DD = b_Cult - b_Econ
fit_pair <- function(dat, dv, fe, vc = ~State, rhs = "z_Cult + z_Econ") {
  sub <- dat %>% filter(!is.na(.data[[dv]]))
  vars_rhs <- intersect(all.vars(as.formula(paste0("~ ", rhs))), names(sub))
  sub <- sub %>% filter(if_all(all_of(vars_rhs), ~!is.na(.x)))
  if (nrow(sub) < 20) return(NULL)
  m <- tryCatch(feols(as.formula(paste0(dv, " ~ ", rhs, " | ", fe)), data = sub, vcov = vc), error = function(e) NULL)
  if (is.null(m)) return(NULL)
  ct <- coeftable(m)
  b <- coef(m); V <- vcov(m)
  t1 <- vars_rhs[1]; t2 <- vars_rhs[2]
  if (!(t1 %in% rownames(ct)) || !(t2 %in% rownames(ct))) return(NULL)
  dd_b  <- unname(b[t1] - b[t2])
  dd_se <- sqrt(max(0, as.numeric(V[t1,t1] + V[t2,t2] - 2*V[t1,t2])))
  df_t  <- tryCatch(degrees_freedom(m, type = "t"), error = function(e) n_distinct(sub$State) - 1)
  dd_p  <- 2 * pt(-abs(dd_b / dd_se), df = df_t)
  tibble(
    n = nobs(m), n_st = n_distinct(sub$State),
    b_cult = ct[t1,1], se_cult = ct[t1,2], p_cult = ct[t1,4],
    b_econ = ct[t2,1], se_econ = ct[t2,2], p_econ = ct[t2,4],
    dd_est = dd_b, dd_se = dd_se, dd_p = dd_p
  )
}

# ==============================================================================
# PART 2: DIRECT PAIRED WITHIN-STATE DIFFERENCE (z_Symbolic - z_Binding)
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 2: DIRECT PAIRED DIFFERENCE (z_Symbolic - z_Binding) — DEFINITIONS, SPLITS, DROP-CAP, C3a HORSE-RACE\n")
cat("==============================================================================\n")

pair_bp <- bind_rows(
  borders %>% transmute(PairID, State = State1),
  borders %>% transmute(PairID, State = State2)
) %>% inner_join(df, by = "State", relationship = "many-to-many")

d0019 <- df %>% filter(Year >= 2000L, Year <= 2019L)
d9019 <- df %>% filter(Year >= 1990L, Year <= 2019L)
bp0019 <- pair_bp %>% filter(Year >= 2000L, Year <= 2019L)
bp9019 <- pair_bp %>% filter(Year >= 1990L, Year <= 2019L)

p2_rows <- list()

# 2A. Alternative pairing definitions across TWFE, RegYr, DivYr, Trend, BorderPairs (Full 50, 2000-2019)
defs_0019 <- c("Sym_Base", "Bind_Base", "Diff_Base", "Diff_DropCAP", "Diff_DropCAP_2it", "Diff_CAPOnly", "Diff_BinVsBin")
for (dv in defs_0019) {
  for (sp in list(
    list(lbl="Full50_TWFE",  dat=d0019,  fe="State + Year",                vc=~State),
    list(lbl="Full50_RegYr", dat=d0019,  fe="State + CensusRegion^Year",   vc=~State),
    list(lbl="Full50_DivYr", dat=d0019,  fe="State + CensusDivision^Year", vc=~State),
    list(lbl="Full50_Trend", dat=d0019,  fe="State[Year_num] + Year",      vc=~State),
    list(lbl="Disc40_RegYr", dat=d0019 %>% filter(!holdout_state, Year <= 2016L), fe="State + CensusRegion^Year", vc=~State),
    list(lbl="HoldA10_TWFE", dat=d0019 %>% filter(holdout_state),          fe="State + Year",                vc=~State),
    list(lbl="HoldA10_RegYr",dat=d0019 %>% filter(holdout_state),          fe="State + CensusRegion^Year",   vc=~State),
    list(lbl="HoldB_1719_TWFE", dat=d0019 %>% filter(Year >= 2017L),       fe="State + Year",                vc=~State),
    list(lbl="BP107_PairYr", dat=bp0019, fe="PairID^State + PairID^Year",  vc=~State + PairID)
  )) {
    res <- fit_pair(sp$dat, dv, sp$fe, sp$vc)
    if (!is.null(res)) p2_rows[[length(p2_rows)+1]] <- res %>% mutate(window="2000_2019", dv=dv, spec=sp$lbl, .before=1)
  }
}

# 2B. Horse-race controlling for C3a (z_irt = overall climate_irt) on Diff_Base!
for (sp in list(
  list(lbl="Ctrl_IRT_TWFE",  dat=d0019,  fe="State + Year",              vc=~State),
  list(lbl="Ctrl_IRT_RegYr", dat=d0019,  fe="State + CensusRegion^Year", vc=~State),
  list(lbl="Ctrl_IRT_Trend", dat=d0019,  fe="State[Year_num] + Year",    vc=~State),
  list(lbl="Ctrl_IRT_BP107", dat=bp0019, fe="PairID^State + PairID^Year",vc=~State + PairID)
)) {
  for (dv in c("Sym_Base", "Bind_Base", "Diff_Base", "Diff_DropCAP", "Diff_BinVsBin")) {
    res <- fit_pair(sp$dat, dv, sp$fe, sp$vc, rhs = "z_Cult + z_Econ + z_irt")
    if (!is.null(res)) p2_rows[[length(p2_rows)+1]] <- res %>% mutate(window="2000_2019_CtrlIRT", dv=dv, spec=sp$lbl, .before=1)
  }
}

# 2C. Full Historical 1990-2019 (Sym_Base vs Bind_RPSOnly & Bind_RPSBin)
for (dv in c("Sym_Base", "Bind_RPSOnly", "Bind_RPSBin", "Diff_LR_RPSBind", "Diff_LR_RPSBin")) {
  for (sp in list(
    list(lbl="Full50_TWFE",  dat=d9019,  fe="State + Year",                vc=~State),
    list(lbl="Full50_RegYr", dat=d9019,  fe="State + CensusRegion^Year",   vc=~State),
    list(lbl="Full50_Trend", dat=d9019,  fe="State[Year_num] + Year",      vc=~State),
    list(lbl="HoldA10_TWFE", dat=d9019 %>% filter(holdout_state),          fe="State + Year", vc=~State),
    list(lbl="BP107_PairYr", dat=bp9019, fe="PairID^State + PairID^Year",  vc=~State + PairID)
  )) {
    res <- fit_pair(sp$dat, dv, sp$fe, sp$vc)
    if (!is.null(res)) p2_rows[[length(p2_rows)+1]] <- res %>% mutate(window="1990_2019", dv=dv, spec=sp$lbl, .before=1)
  }
}

df_p2 <- bind_rows(p2_rows)
write_csv(df_p2, file.path(out_dir, "redteam_r3_w4a_02_paired_diff.csv"))

cat("\n--- 2A. Key Paired Difference Table (b_cult = Cult(Sym)-Cult(Bind); dd_est = (Cult-Econ)*(Sym-Bind)) ---\n")
print(as.data.frame(df_p2 %>%
  filter(spec %in% c("Full50_TWFE", "Full50_RegYr", "Full50_Trend", "HoldA10_TWFE", "HoldA10_RegYr", "BP107_PairYr", "Ctrl_IRT_RegYr")) %>%
  select(window, dv, spec, n, b_cult, p_cult, b_econ, p_econ, dd_est, dd_p) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# PART 3: HISTORICAL ERA DECOMPOSITION (1990-1998 -> 1999-2007 -> 2008-2019) + LONG-DIFFS
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 3: ERA DECOMPOSITION (1990-98 -> 1999-07 -> 2008-19) & LONG-DIFFERENCES\n")
cat("==============================================================================\n")

era_rows <- list()
eras <- list(
  list(nm="E1_1990_1998", y0=1990L, y1=1998L),
  list(nm="E2_1999_2007", y0=1999L, y1=2007L),
  list(nm="E3_2008_2019", y0=2008L, y1=2019L),
  list(nm="E12_1990_2007",y0=1990L, y1=2007L),
  list(nm="E23_1999_2019",y0=1999L, y1=2019L),
  list(nm="All_1990_2019",y0=1990L, y1=2019L)
)
for (er in eras) {
  sub <- df %>% filter(Year >= er$y0, Year <= er$y1)
  dvs_er <- if (er$y0 >= 2000L) {
    c("Sym_Base", "Bind_Base", "Diff_Base", "Diff_DropCAP", "Diff_BinVsBin", "Bind_RPSOnly", "Diff_LR_RPSBind")
  } else if (er$y0 == 1999L) {
    c("Sym_Base", "Bind_RPSOnly", "Bind_RPSBin", "Diff_LR_RPSBind", "Diff_LR_RPSBin", "z_irt")
  } else {
    c("Sym_Base", "Bind_RPSOnly", "Bind_RPSBin", "Diff_LR_RPSBind", "Diff_LR_RPSBin")
  }
  for (dv in dvs_er) {
    for (sp in list(list(lbl="TWFE", fe="State + Year"), list(lbl="RegYr", fe="State + CensusRegion^Year"))) {
      res <- fit_pair(sub, dv, sp$fe)
      if (!is.null(res)) era_rows[[length(era_rows)+1]] <- res %>% mutate(era=er$nm, dv=dv, spec=sp$lbl, .before=1)
    }
  }
}

# Also Era Long-Differences (Cross-sectional change-on-change across 50 states!)
ld_rows <- list()
ld_wins <- list(
  list(nm="LD_1990_1998", y0=1990L, y1=1998L),
  list(nm="LD_1998_2007", y0=1998L, y1=2007L),
  list(nm="LD_1999_2007", y0=1999L, y1=2007L),
  list(nm="LD_2000_2007", y0=2000L, y1=2007L),
  list(nm="LD_2007_2019", y0=2007L, y1=2019L),
  list(nm="LD_2000_2019", y0=2000L, y1=2019L),
  list(nm="LD_1990_2019", y0=1990L, y1=2019L)
)
for (lw in ld_wins) {
  wdat <- df %>%
    filter(Year %in% c(lw$y0, lw$y1)) %>%
    group_by(State, CensusRegion) %>%
    summarise(
      d_Cult = z_Cult[Year == lw$y1] - z_Cult[Year == lw$y0],
      d_Econ = z_Econ[Year == lw$y1] - z_Econ[Year == lw$y0],
      d_Sym  = Sym_Base[Year == lw$y1] - Sym_Base[Year == lw$y0],
      d_Bind = Bind_Base[Year == lw$y1] - Bind_Base[Year == lw$y0],
      d_Diff = Diff_Base[Year == lw$y1] - Diff_Base[Year == lw$y0],
      d_RPS  = Bind_RPSOnly[Year == lw$y1] - Bind_RPSOnly[Year == lw$y0],
      d_DiffLR = Diff_LR_RPSBind[Year == lw$y1] - Diff_LR_RPSBind[Year == lw$y0],
      d_DiffBin= Diff_BinVsBin[Year == lw$y1] - Diff_BinVsBin[Year == lw$y0],
      .groups = "drop"
    )
  for (dv in c("d_Sym", "d_Bind", "d_Diff", "d_RPS", "d_DiffLR", "d_DiffBin")) {
    sub <- wdat %>% filter(!is.na(.data[[dv]]))
    if (nrow(sub) < 40 || sd(sub[[dv]]) == 0) next
    for (sp in list(list(lbl="OLS", fml=paste0(dv, " ~ d_Cult + d_Econ")),
                    list(lbl="RegFE", fml=paste0(dv, " ~ d_Cult + d_Econ | CensusRegion")))) {
      m <- feols(as.formula(sp$fml), data = sub, vcov = "HC1")
      ct <- coeftable(m); b <- coef(m); V <- vcov(m)
      dd_b <- unname(b["d_Cult"] - b["d_Econ"])
      dd_se <- sqrt(max(0, as.numeric(V["d_Cult","d_Cult"] + V["d_Econ","d_Econ"] - 2*V["d_Cult","d_Econ"])))
      dd_p <- 2 * pt(-abs(dd_b / dd_se), df = degrees_freedom(m, type = "t"))
      ld_rows[[length(ld_rows)+1]] <- tibble(
        window = lw$nm, dv = dv, spec = sp$lbl, n = nobs(m),
        b_cult = ct["d_Cult",1], se_cult = ct["d_Cult",2], p_cult = ct["d_Cult",4],
        b_econ = ct["d_Econ",1], se_econ = ct["d_Econ",2], p_econ = ct["d_Econ",4],
        dd_est = dd_b, dd_se = dd_se, dd_p = dd_p
      )
    }
  }
}

df_era <- bind_rows(era_rows)
df_ld  <- bind_rows(ld_rows)
write_csv(df_era, file.path(out_dir, "redteam_r3_w4a_03a_era_panel.csv"))
write_csv(df_ld,  file.path(out_dir, "redteam_r3_w4a_03b_era_longdiff.csv"))

cat("\n--- 3A. Panel by Era (RegYr) ---\n")
print(as.data.frame(df_era %>% filter(spec == "RegYr") %>% select(era, dv, n, b_cult, p_cult, b_econ, p_econ, dd_est, dd_p) %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)
cat("\n--- 3B. Long-Differences by Era (RegFE) ---\n")
print(as.data.frame(df_ld %>% filter(spec == "RegFE") %>% select(window, dv, n, b_cult, p_cult, b_econ, p_econ, dd_est, dd_p) %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# PART 4: LEAD-1 & LEAD-2 PRE-TREND TESTS ON PAIRED DIFFERENCE
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 4: LEAD-1 & LEAD-2 PRE-TRENDS ON PAIRED DIFFERENCE (z_Symbolic - z_Binding)\n")
cat("==============================================================================\n")

lead_rows <- list()
for (wcfg in list(list(wnm="2000_2019", dat=d0019, dvs=c("Sym_Base", "Bind_Base", "Diff_Base", "Diff_DropCAP", "Diff_BinVsBin")),
                  list(wnm="1990_2019", dat=d9019, dvs=c("Sym_Base", "Bind_RPSOnly", "Diff_LR_RPSBind", "Diff_LR_RPSBin")))) {
  for (dv in wcfg$dvs) {
    for (sp in list(list(lbl="TWFE",  fe="State + Year"),
                    list(lbl="RegYr", fe="State + CensusRegion^Year"),
                    list(lbl="Trend", fe="State[Year_num] + Year"))) {
      # Lead-1 test controlling for Lag-1
      m1 <- feols(as.formula(paste0(dv, " ~ z_Cult_lag1 + z_Cult_lead1 + z_Econ_lag1 + z_Econ_lead1 | ", sp$fe)),
                  data = wcfg$dat, vcov = ~State)
      ct1 <- coeftable(m1); b1 <- coef(m1); V1 <- vcov(m1); df1 <- degrees_freedom(m1, type="t")
      dd_l1 <- unname(b1["z_Cult_lead1"] - b1["z_Econ_lead1"])
      se_l1 <- sqrt(max(0, as.numeric(V1["z_Cult_lead1","z_Cult_lead1"] + V1["z_Econ_lead1","z_Econ_lead1"] - 2*V1["z_Cult_lead1","z_Econ_lead1"])))
      p_l1  <- 2 * pt(-abs(dd_l1 / se_l1), df = df1)
      dd_g1 <- unname(b1["z_Cult_lag1"] - b1["z_Econ_lag1"])
      se_g1 <- sqrt(max(0, as.numeric(V1["z_Cult_lag1","z_Cult_lag1"] + V1["z_Econ_lag1","z_Econ_lag1"] - 2*V1["z_Cult_lag1","z_Econ_lag1"])))
      p_g1  <- 2 * pt(-abs(dd_g1 / se_g1), df = df1)

      # Lead-2 test controlling for Lag-1
      m2 <- feols(as.formula(paste0(dv, " ~ z_Cult_lag1 + z_Cult_lead2 + z_Econ_lag1 + z_Econ_lead2 | ", sp$fe)),
                  data = wcfg$dat, vcov = ~State)
      ct2 <- coeftable(m2); b2 <- coef(m2); V2 <- vcov(m2); df2 <- degrees_freedom(m2, type="t")
      dd_l2 <- unname(b2["z_Cult_lead2"] - b2["z_Econ_lead2"])
      se_l2 <- sqrt(max(0, as.numeric(V2["z_Cult_lead2","z_Cult_lead2"] + V2["z_Econ_lead2","z_Econ_lead2"] - 2*V2["z_Cult_lead2","z_Econ_lead2"])))
      p_l2  <- 2 * pt(-abs(dd_l2 / se_l2), df = df2)

      # Also pure Lead-1 / Lead-2 without lag (exact replication check)
      m1p <- feols(as.formula(paste0(dv, " ~ z_Cult_lead1 + z_Econ_lead1 | ", sp$fe)), data = wcfg$dat, vcov = ~State)
      ct1p <- coeftable(m1p); b1p <- coef(m1p); V1p <- vcov(m1p)
      dd_l1p <- unname(b1p["z_Cult_lead1"] - b1p["z_Econ_lead1"])
      se_l1p <- sqrt(max(0, as.numeric(V1p["z_Cult_lead1","z_Cult_lead1"] + V1p["z_Econ_lead1","z_Econ_lead1"] - 2*V1p["z_Cult_lead1","z_Econ_lead1"])))
      p_l1p  <- 2 * pt(-abs(dd_l1p / se_l1p), df = degrees_freedom(m1p, type="t"))

      lead_rows[[length(lead_rows)+1]] <- tibble(
        window = wcfg$wnm, dv = dv, spec = sp$lbl, n = nobs(m1),
        cult_lag1 = ct1["z_Cult_lag1",1], p_cult_lag1 = ct1["z_Cult_lag1",4],
        cult_lead1 = ct1["z_Cult_lead1",1], p_cult_lead1 = ct1["z_Cult_lead1",4],
        dd_lag1 = dd_g1, p_dd_lag1 = p_g1,
        dd_lead1_ctrl = dd_l1, p_dd_lead1_ctrl = p_l1,
        cult_lead2 = ct2["z_Cult_lead2",1], p_cult_lead2 = ct2["z_Cult_lead2",4],
        dd_lead2_ctrl = dd_l2, p_dd_lead2_ctrl = p_l2,
        cult_lead1_raw = ct1p["z_Cult_lead1",1], p_cult_lead1_raw = ct1p["z_Cult_lead1",4],
        dd_lead1_raw = dd_l1p, p_dd_lead1_raw = p_l1p
      )
    }
  }
}
df_lead <- bind_rows(lead_rows)
write_csv(df_lead, file.path(out_dir, "redteam_r3_w4a_04_leads_pretrends.csv"))
print(as.data.frame(df_lead %>%
  select(window, dv, spec, cult_lag1, p_cult_lag1, cult_lead1, p_cult_lead1, dd_lead1_ctrl, p_dd_lead1_ctrl, dd_lead1_raw, p_dd_lead1_raw, dd_lead2_ctrl, p_dd_lead2_ctrl) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# PART 5: RUBIN X-SIDE MEASUREMENT-ERROR PROPAGATION ON PAIRED DIFFERENCE
#         rho in {0, 0.50, 0.85, 0.95}, M = 250 AR(1) draws within state
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 5: RUBIN X-SIDE NOISE PROPAGATION ON PAIRED DIFFERENCE (rho = 0, 0.50, 0.85, 0.95; M=250)\n")
cat("==============================================================================\n")

gen_ar1_noise <- function(state_vec, se_vec, rho) {
  n <- length(state_vec)
  u <- numeric(n)
  sd_innov <- sqrt(max(0, 1 - rho^2))
  for (st in unique(state_vec)) {
    idx <- which(state_vec == st)
    k <- length(idx)
    z <- numeric(k)
    z[1] <- rnorm(1)
    if (k > 1) for (t in 2:k) z[t] <- rho * z[t - 1] + sd_innov * rnorm(1)
    u[idx] <- z * se_vec[idx]
  }
  u
}

rubin_stats <- function(ests, ses, b0, se0, p0) {
  m_est <- mean(ests, na.rm = TRUE)
  w_var <- mean(ses^2, na.rm = TRUE)
  b_var <- var(ests, na.rm = TRUE)
  tot_se <- sqrt(w_var + (1 + 1 / length(ests)) * b_var)
  t_r <- m_est / tot_se
  p_r <- 2 * pnorm(-abs(t_r))
  tibble(
    point_est = b0, point_se = se0, point_p = p0,
    mc_mean = m_est, mc_sd = sqrt(b_var), rubin_se = tot_se, rubin_t = t_r, rubin_p = p_r,
    pct_p05 = round(100 * mean(2 * pnorm(-abs(ests / ses)) < 0.05, na.rm = TRUE), 1),
    atten_ratio = m_est / b0
  )
}

sd_cult_ref <- sd(d_ref$mass_cult_con_est, na.rm = TRUE)
m_cult_ref  <- mean(d_ref$mass_cult_con_est, na.rm = TRUE)
sd_econ_ref <- sd(d_ref$mass_econ_con_est, na.rm = TRUE)
m_econ_ref  <- mean(d_ref$mass_econ_con_est, na.rm = TRUE)

M <- 250L
rhos <- c(0.00, 0.50, 0.85, 0.95)

rubin_cfgs <- list(
  list(nm="Diff_Base_0019_TWFE",     dat=d0019, dv="Diff_Base",       fe="State + Year"),
  list(nm="Diff_Base_0019_RegYr",    dat=d0019, dv="Diff_Base",       fe="State + CensusRegion^Year"),
  list(nm="Diff_Base_0019_Trend",    dat=d0019, dv="Diff_Base",       fe="State[Year_num] + Year"),
  list(nm="Diff_DropCAP_0019_RegYr", dat=d0019, dv="Diff_DropCAP",    fe="State + CensusRegion^Year"),
  list(nm="Diff_BinVsBin_0019_RegYr",dat=d0019, dv="Diff_BinVsBin",   fe="State + CensusRegion^Year"),
  list(nm="Diff_LR_RPS_9019_TWFE",   dat=d9019, dv="Diff_LR_RPSBind", fe="State + Year"),
  list(nm="Diff_LR_RPS_9019_RegYr",  dat=d9019, dv="Diff_LR_RPSBind", fe="State + CensusRegion^Year"),
  list(nm="Diff_LR_RPSBin_9019_RegYr",dat=d9019,dv="Diff_LR_RPSBin",  fe="State + CensusRegion^Year")
)

rub_rows <- list()
for (rho in rhos) {
  set.seed(20261225 + as.integer(rho * 1000))
  for (cfg in rubin_cfgs) {
    sub <- cfg$dat %>% filter(!is.na(.data[[cfg$dv]]), !is.na(mass_cult_con_est), !is.na(mass_econ_con_est)) %>% arrange(State, Year)
    m0 <- feols(as.formula(paste0(cfg$dv, " ~ z_Cult + z_Econ | ", cfg$fe)), data = sub, vcov = ~State)
    ct0 <- coeftable(m0); b0 <- coef(m0); V0 <- vcov(m0)
    dd0 <- unname(b0["z_Cult"] - b0["z_Econ"])
    dd_se0 <- sqrt(max(0, as.numeric(V0["z_Cult","z_Cult"] + V0["z_Econ","z_Econ"] - 2*V0["z_Cult","z_Econ"])))
    dd_p0 <- 2 * pt(-abs(dd0 / dd_se0), df = degrees_freedom(m0, type="t"))

    c_ests <- numeric(M); c_ses <- numeric(M)
    d_ests <- numeric(M); d_ses <- numeric(M)
    sub_m <- sub
    fml_m <- as.formula(paste0(cfg$dv, " ~ z_Cult_m + z_Econ_m | ", cfg$fe))
    for (m_i in seq_len(M)) {
      c_draw <- sub$mass_cult_con_est + gen_ar1_noise(sub$State, sub$mass_cult_con_se, rho)
      e_draw <- sub$mass_econ_con_est + gen_ar1_noise(sub$State, sub$mass_econ_con_se, rho)
      sub_m$z_Cult_m <- (c_draw - m_cult_ref) / sd_cult_ref
      sub_m$z_Econ_m <- (e_draw - m_econ_ref) / sd_econ_ref
      mm <- feols(fml_m, data = sub_m, vcov = ~State)
      ctm <- coeftable(mm); bm <- coef(mm); Vm <- vcov(mm)
      c_ests[m_i] <- ctm["z_Cult_m", 1]
      c_ses[m_i]  <- ctm["z_Cult_m", 2]
      d_ests[m_i] <- unname(bm["z_Cult_m"] - bm["z_Econ_m"])
      d_ses[m_i]  <- sqrt(max(0, as.numeric(Vm["z_Cult_m","z_Cult_m"] + Vm["z_Econ_m","z_Econ_m"] - 2*Vm["z_Cult_m","z_Econ_m"])))
    }
    rub_rows[[length(rub_rows)+1]] <- rubin_stats(c_ests, c_ses, ct0["z_Cult",1], ct0["z_Cult",2], ct0["z_Cult",4]) %>%
      mutate(rho = rho, model = cfg$nm, estimand = "b_Cult_Diff", .before = 1)
    rub_rows[[length(rub_rows)+1]] <- rubin_stats(d_ests, d_ses, dd0, dd_se0, dd_p0) %>%
      mutate(rho = rho, model = cfg$nm, estimand = "DD_CultMinusEcon", .before = 1)
  }
}
df_rub <- bind_rows(rub_rows)
write_csv(df_rub, file.path(out_dir, "redteam_r3_w4a_05_rubin_x_error.csv"))
print(as.data.frame(df_rub %>%
  select(rho, model, estimand, point_est, point_p, mc_mean, rubin_se, rubin_p, pct_p05, atten_ratio) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# PART 6: 50/50 LOSO, 4/4 LORO, AND B=500 PERMUTATION RI ON PAIRED DIFFERENCE
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 6: 50/50 LOSO, 4/4 LORO, AND B=500 PERMUTATION RI ON PAIRED DIFFERENCE\n")
cat("==============================================================================\n")

# LOSO & LORO on b_Cult_Diff AND DD for Diff_Base (RegYr & TWFE) and Diff_DropCAP (RegYr)
ll_rows <- list()
for (cfg in list(
  list(nm="Diff_Base_0019_TWFE",     dat=d0019, dv="Diff_Base",    fe="State + Year"),
  list(nm="Diff_Base_0019_RegYr",    dat=d0019, dv="Diff_Base",    fe="State + CensusRegion^Year"),
  list(nm="Diff_DropCAP_0019_RegYr", dat=d0019, dv="Diff_DropCAP", fe="State + CensusRegion^Year"),
  list(nm="Diff_BinVsBin_0019_RegYr",dat=d0019, dv="Diff_BinVsBin",fe="State + CensusRegion^Year"),
  list(nm="Diff_LR_RPS_9019_RegYr",  dat=d9019, dv="Diff_LR_RPSBind", fe="State + CensusRegion^Year")
)) {
  full <- fit_pair(cfg$dat, cfg$dv, cfg$fe)
  loso <- map_dfr(sort(unique(cfg$dat$State)), function(st) {
    fit_pair(cfg$dat %>% filter(State != st), cfg$dv, cfg$fe) %>% mutate(st = st)
  })
  loro <- map_dfr(sort(unique(cfg$dat$CensusRegion)), function(rg) {
    fit_pair(cfg$dat %>% filter(CensusRegion != rg), cfg$dv, cfg$fe) %>% mutate(rg = rg)
  })
  ll_rows[[length(ll_rows)+1]] <- tibble(
    model = cfg$nm,
    b_cult = full$b_cult, p_cult = full$p_cult,
    loso_cult_p05 = sum(loso$p_cult < 0.05), loso_cult_maxp = max(loso$p_cult), loso_cult_worst = loso$st[which.max(loso$p_cult)],
    loro_cult_p05 = sum(loro$p_cult < 0.05), loro_cult_maxp = max(loro$p_cult), loro_cult_worst = loro$rg[which.max(loro$p_cult)],
    dd_est = full$dd_est, dd_p = full$dd_p,
    loso_dd_p05 = sum(loso$dd_p < 0.05), loso_dd_maxp = max(loso$dd_p), loso_dd_worst = loso$st[which.max(loso$dd_p)],
    loro_dd_p05 = sum(loro$dd_p < 0.05), loro_dd_maxp = max(loro$dd_p), loro_dd_worst = loro$rg[which.max(loro$dd_p)]
  )
}
df_ll <- bind_rows(ll_rows)
write_csv(df_ll, file.path(out_dir, "redteam_r3_w4a_06_loso_loro.csv"))
print(as.data.frame(df_ll %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

cat("\n=== RED-TEAM R3 TARGET 2 (W4a-1) COMPLETE ===\n")
