#!/usr/bin/env Rscript
# Hostile Reviewer 2 Kill-Tester X4 - Target 4 (X4d):
# PACE Financing (pace_21) -> Commercial Rooftop Solar (Solar_Com_pc)
# Tests: Discovery 40, Holdout A (10st & 35 BP), Holdout B (2017-2020), Full 50 (1998-2020), 107 BP,
# SunAb & Clean-Control LP-DiD (with t=-4..-2 joint pre-trend test!), State[Year],
# Alt functional forms (asinh, ComSolar_Share, PPML!), full controls, 50/50 LOSO, 4/4 LORO, RI, sensemakr!

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999)
set.seed(404)

wt_root   <- getwd()
data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
raw_dir   <- file.path(data_root, "repo_data")
out_dir   <- file.path(wt_root, "awh/outputs")

holdout <- read_csv(file.path(wt_root, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
disc_states <- holdout %>% filter(!holdout_state) %>% pull(State)
hold_states <- holdout %>% filter(holdout_state) %>% pull(State)

panel <- readRDS(file.path(data_root, "master_panel_v2.rds")) %>%
  select(-any_of("holdout_state")) %>%
  mutate(holdout_state = State %in% hold_states) %>%
  arrange(State, Year)

borders <- read_csv(file.path(data_root, "state_borders.csv"), show_col_types = FALSE) %>%
  mutate(holdout_pair = (State1 %in% hold_states | State2 %in% hold_states))

# Read raw policy CSVs cleanly (1970-2020)
read_pol_csv <- function(fname, colname) {
  df <- read_csv(file.path(raw_dir, "replication/policy_data", fname),
                 show_col_types = FALSE, name_repair = "minimal")
  yr_cols <- grep("^[0-9]{4}$", names(df), value = TRUE)
  st_col <- names(df)[1]
  df %>%
    select(State = all_of(st_col), all_of(yr_cols)) %>%
    pivot_longer(-State, names_to = "Year", values_to = colname) %>%
    mutate(Year = as.integer(Year), !!colname := suppressWarnings(as.numeric(.data[[colname]])))
}

p_pace <- read_pol_csv("pace_21.csv", "raw_pace")
p_nm   <- read_pol_csv("netmeter_yearadopted_21.csv", "raw_nm")
p_stx  <- read_pol_csv("w_Environment_Solar_TaxCredit_21.csv", "raw_solartax")
p_cs   <- read_pol_csv("community_solar.csv", "raw_commsolar")
p_rps  <- read_pol_csv("x_RPS_targets_bindingonly.csv", "raw_rps_b")

# Check HI=1976 anomaly in pace_21.csv!
cat("=== AUDIT OF pace_21.csv ANOMALIES ===\n")
pace_adopt <- p_pace %>%
  group_by(State) %>%
  summarise(
    adopt_yr = if (any(!is.na(raw_pace) & raw_pace > 0)) min(Year[!is.na(raw_pace) & raw_pace > 0]) else 10000L,
    n_pos_pre2008 = sum(!is.na(raw_pace) & raw_pace > 0 & Year < 2008),
    vals_1998_2020 = paste(unique(raw_pace[Year >= 1998]), collapse = ","),
    .groups = "drop"
  ) %>%
  left_join(holdout, by = "State")
cat("States with pace_21 > 0 BEFORE 2008 (PACE invented in 2008!):\n")
print(pace_adopt %>% filter(n_pos_pre2008 > 0))
cat("Adoption year distribution (50 states):\n")
print(pace_adopt %>% count(holdout_state, adopt_yr) %>% arrange(adopt_yr), n = 30)

# Merge into 50-state 1998-2020 panel
df <- panel %>%
  left_join(p_pace %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_nm   %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_stx  %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_cs   %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_rps  %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(pace_adopt %>% select(State, adopt_pace = adopt_yr), by = "State") %>%
  mutate(
    bin_pace     = as.integer(!is.na(raw_pace) & raw_pace > 0),
    bin_netmeter = as.integer(!is.na(raw_nm) & raw_nm > 0),
    bin_solartax = as.integer(!is.na(raw_solartax) & raw_solartax > 0),
    bin_commsolar= as.integer(!is.na(raw_commsolar) & raw_commsolar > 0),
    bin_rps      = as.integer(!is.na(RPS_binding) & RPS_binding > 0),
    # Outcomes
    Solar_Com_pc_MMBtu   = Solar_Com_BBtu / Pop_Thousands,
    Elec_Com_pc_MMBtu    = Elec_Com_BBtu / Pop_Thousands,
    log1p_Solar_Com_pc   = log1p(Solar_Com_pc_MMBtu),
    asinh_Solar_Com_pc   = asinh(Solar_Com_pc_MMBtu),
    asinh100_Solar_Com_pc= asinh(Solar_Com_pc_MMBtu * 100),
    ComSolar_Share       = ifelse(Elec_Com_BBtu > 0, 100 * Solar_Com_BBtu / Elec_Com_BBtu, NA_real_), # % of commercial elec
    ComSolar_ShareDist   = ifelse(Solar_Dist_BBtu > 0, 100 * Solar_Com_BBtu / Solar_Dist_BBtu, 0),
    # Placebos
    log1p_Solar_Res_pc   = log1p(Solar_Res_pc_MMBtu),
    log1p_Solar_Util_pc  = log1p(Solar_Util_pc_MMBtu),
    log1p_Wind_MWh_pc    = log1p(Gen_Wind_MWh_pc),
    # Controls
    log_Price_Elec_Com   = log(Price_Elec_Com),
    log_Price_Elec_Res   = log(Price_Elec_Res),
    log_RealGDP_pc       = log(RealGDP_M2012USD / Pop_Thousands),
    SolarCF_std          = as.numeric(scale(NREL_Solar_MeanCF)),
    SolarCF_std_filled   = replace_na(SolarCF_std, 0), # AK/HI have NA NREL_Solar_MeanCF!
    Year_num             = Year - 1998,
    Post2017             = as.integer(Year >= 2017)
  ) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    bin_pace_lag1  = lag(bin_pace, 1),
    bin_pace_lead1 = lead(bin_pace, 1),
    bin_pace_lead2 = lead(bin_pace, 2)
  ) %>%
  ungroup()

# IMPORTANT CHECK: Notice NREL_Solar_MeanCF is NA for AK and HI! Check missingness of SolarCF_std!
cat("States with NA NREL_Solar_MeanCF:", paste(unique(df$State[is.na(df$NREL_Solar_MeanCF)]), collapse = ", "), "\n")
cat("Note: Including i(Year, SolarCF_std) drops AK and HI automatically! We test BOTH with SolarCF_std (48 contiguous) AND without/filled (all 50)!\n\n")

# Raw Descriptives of Solar_Com_pc_MMBtu across splits & PACE adoption
desc_tbl <- df %>%
  mutate(Split = case_when(
    !holdout_state & Year <= 2016 ~ "Disc40_98_16",
    !holdout_state & Year >= 2017 ~ "Disc40_17_20",
    holdout_state  & Year <= 2016 ~ "HoldoutA10_98_16",
    holdout_state  & Year >= 2017 ~ "HoldoutA10_17_20"
  )) %>%
  group_by(Split, bin_pace) %>%
  summarise(
    n = n(),
    n_states = n_distinct(State),
    pct_zero = 100 * mean(Solar_Com_pc_MMBtu == 0, na.rm = TRUE),
    mean_pc = mean(Solar_Com_pc_MMBtu, na.rm = TRUE),
    med_pc  = median(Solar_Com_pc_MMBtu, na.rm = TRUE),
    p90_pc  = quantile(Solar_Com_pc_MMBtu, 0.90, na.rm = TRUE),
    max_pc  = max(Solar_Com_pc_MMBtu, na.rm = TRUE),
    mean_log1p = mean(log1p_Solar_Com_pc, na.rm = TRUE),
    mean_ComShare = mean(ComSolar_Share, na.rm = TRUE),
    .groups = "drop"
  )
print(desc_tbl, width = 150)
write_csv(desc_tbl, file.path(out_dir, "kill_x4_4a_pace_descriptives.csv"))

# Border pairs panel (107 contiguous pairs; 35 touching Holdout A)
bp107 <- bind_rows(
  borders %>% transmute(PairID, holdout_pair, State = State1),
  borders %>% transmute(PairID, holdout_pair, State = State2)
) %>%
  inner_join(df, by = "State", relationship = "many-to-many")

# ==============================================================================
# PART 4B: SPLITS, CONTROLS, ALTERNATIVE FUNCTIONAL FORMS & PPML!
# ==============================================================================
cat("\n=== PART 4B: PACE -> COMMERCIAL SOLAR ACROSS SPLITS, CONTROLS & FUNCTIONAL FORMS ===\n")

ctrl_full <- "log_Price_Elec_Com + bin_netmeter + bin_solartax + RPS_binding + i(Year, SolarCF_std)"
ctrl_noCF <- "log_Price_Elec_Com + bin_netmeter + bin_solartax + RPS_binding"
ctrl_ext  <- "log_Price_Elec_Com + bin_netmeter + bin_solartax + RPS_binding + bin_commsolar + UtilityDereg + climate_irt + i(Year, SolarCF_std)"

extract_row <- function(mod, tr, sample_nm, outcome_nm, spec_nm, estimator = "OLS") {
  if (is.null(mod)) return(NULL)
  ct <- as.data.frame(coeftable(mod)) %>% rownames_to_column("term") %>% filter(term == tr)
  if (nrow(ct) == 0) return(NULL)
  t_col <- intersect(c("t value", "z value"), names(ct))[1]
  p_col <- intersect(c("Pr(>|t|)", "Pr(>|z|)"), names(ct))[1]
  tibble(sample = sample_nm, outcome = outcome_nm, estimator = estimator, spec = spec_nm,
         n = nobs(mod), est = ct$Estimate[1], se = ct$`Std. Error`[1],
         t_stat = ct[[t_col]][1], p_val = ct[[p_col]][1])
}

res_4b <- list()

# Define sample slices
samples_4b <- list(
  "Disc40_98_16"       = list(d = df %>% filter(!holdout_state, Year <= 2016), vc = ~State, bp = FALSE),
  "HoldoutA10_98_16"   = list(d = df %>% filter(holdout_state, Year <= 2016),  vc = ~State, bp = FALSE),
  "HoldoutA10_98_20"   = list(d = df %>% filter(holdout_state),                vc = ~State, bp = FALSE),
  "HoldoutA9_NoHI_98_20"=list(d = df %>% filter(holdout_state, State != "HI"), vc = ~State, bp = FALSE),
  "Full50_98_20"       = list(d = df,                                          vc = ~State, bp = FALSE),
  "Full48_Contig_98_20"= list(d = df %>% filter(!State %in% c("AK", "HI")),    vc = ~State, bp = FALSE),
  "BP35_HoldoutA_98_20"= list(d = bp107 %>% filter(holdout_pair),              vc = ~State + PairID, bp = TRUE),
  "BP107_Full_98_20"   = list(d = bp107,                                       vc = ~State + PairID, bp = TRUE)
)

# 1. Core functional forms across all samples
forms_ols <- c("log1p_Solar_Com_pc", "asinh_Solar_Com_pc", "asinh100_Solar_Com_pc", "ComSolar_Share", "ComSolar_ShareDist")
for (snm in names(samples_4b)) {
  info <- samples_4b[[snm]]
  dcur <- info$d
  is_tiny <- grepl("^HoldoutA", snm)
  fe_ry <- if (info$bp) "State + PairID^Year" else if (is_tiny) "State + Year" else "State + CensusRegion^Year"

  for (y in forms_ols) {
    # Baseline FE (no controls)
    m0 <- tryCatch(feols(as.formula(paste0(y, " ~ bin_pace | ", fe_ry)), data = dcur, vcov = info$vc), error = function(e) NULL)
    res_4b[[length(res_4b)+1]] <- extract_row(m0, "bin_pace", snm, y, ifelse(info$bp, "BP_NoCtrl", ifelse(is_tiny, "TWFE_NoCtrl", "RegYr_NoCtrl")))

    # Controls without SolarCF (keeps all 50 states incl HI/AK)
    m1 <- tryCatch(feols(as.formula(paste0(y, " ~ bin_pace + ", ctrl_noCF, " | ", fe_ry)), data = dcur, vcov = info$vc), error = function(e) NULL)
    res_4b[[length(res_4b)+1]] <- extract_row(m1, "bin_pace", snm, y, ifelse(info$bp, "BP_FullCtrlNoCF", ifelse(is_tiny, "TWFE_FullCtrlNoCF", "RegYr_FullCtrlNoCF")))

    # Full Controls WITH i(Year, SolarCF_std) (contiguous states)
    if (!is_tiny) {
      m2 <- tryCatch(feols(as.formula(paste0(y, " ~ bin_pace + ", ctrl_full, " | ", fe_ry)), data = dcur, vcov = info$vc), error = function(e) NULL)
      res_4b[[length(res_4b)+1]] <- extract_row(m2, "bin_pace", snm, y, ifelse(info$bp, "BP_FullCtrl_SolarCF", "RegYr_FullCtrl_SolarCF"))
    }
  }

  # PPML (CRITICAL! Commercial solar has massive zeros & extreme right skew!)
  m_p1 <- tryCatch(fepois(as.formula(paste0("Solar_Com_pc_MMBtu ~ bin_pace | ", fe_ry)), data = dcur, vcov = info$vc), error = function(e) NULL)
  m_p2 <- tryCatch(fepois(as.formula(paste0("Solar_Com_pc_MMBtu ~ bin_pace + ", ctrl_noCF, " | ", fe_ry)), data = dcur, vcov = info$vc), error = function(e) NULL)
  m_p3 <- tryCatch(fepois(as.formula(paste0("Solar_Com_BBtu ~ bin_pace + ", ctrl_noCF, " | ", fe_ry)), offset = ~log(Pop_Thousands), data = dcur, vcov = info$vc), error = function(e) NULL)
  res_4b[[length(res_4b)+1]] <- extract_row(m_p1, "bin_pace", snm, "Solar_Com_pc_MMBtu", ifelse(info$bp, "BP_NoCtrl", "RegYr_NoCtrl"), "PPML")
  res_4b[[length(res_4b)+1]] <- extract_row(m_p2, "bin_pace", snm, "Solar_Com_pc_MMBtu", ifelse(info$bp, "BP_FullCtrlNoCF", "RegYr_FullCtrlNoCF"), "PPML")
  res_4b[[length(res_4b)+1]] <- extract_row(m_p3, "bin_pace", snm, "Solar_Com_BBtu_offPop", ifelse(info$bp, "BP_FullCtrlNoCF", "RegYr_FullCtrlNoCF"), "PPML")
  if (!is_tiny) {
    m_p4 <- tryCatch(fepois(as.formula(paste0("Solar_Com_pc_MMBtu ~ bin_pace + ", ctrl_full, " | ", fe_ry)), data = dcur, vcov = info$vc), error = function(e) NULL)
    res_4b[[length(res_4b)+1]] <- extract_row(m_p4, "bin_pace", snm, "Solar_Com_pc_MMBtu", ifelse(info$bp, "BP_FullCtrl_SolarCF", "RegYr_FullCtrl_SolarCF"), "PPML")
  }
}

# 2. Extra Full-50 / Full-48 hostile checks: State[Year], Extended Controls, Holdout B (2017-2020) interaction, Lead Placebos, Placebo Outcomes!
for (y in c("log1p_Solar_Com_pc", "asinh100_Solar_Com_pc", "ComSolar_Share")) {
  m_tw   <- feols(as.formula(paste0(y, " ~ bin_pace + ", ctrl_noCF, " | State + Year")), data = df, vcov = ~State)
  m_st   <- feols(as.formula(paste0(y, " ~ bin_pace + ", ctrl_noCF, " | State[Year_num] + Year")), data = df, vcov = ~State)
  m_stcf <- feols(as.formula(paste0(y, " ~ bin_pace + ", ctrl_full, " | State[Year_num] + CensusRegion^Year")), data = df, vcov = ~State)
  m_ext  <- feols(as.formula(paste0(y, " ~ bin_pace + ", ctrl_ext,  " | State + CensusRegion^Year")), data = df, vcov = ~State)
  m_l1   <- feols(as.formula(paste0(y, " ~ bin_pace + bin_pace_lead1 + ", ctrl_full, " | State + CensusRegion^Year")), data = df, vcov = ~State)
  m_l2   <- feols(as.formula(paste0(y, " ~ bin_pace + bin_pace_lead2 + ", ctrl_full, " | State + CensusRegion^Year")), data = df, vcov = ~State)
  # Holdout B: separate effect for 2017-2020 (or late adopters 2017-2020 vs never-treated!)
  d_late <- df %>% filter(adopt_pace == 10000L | adopt_pace >= 2017)
  m_hb   <- feols(as.formula(paste0(y, " ~ bin_pace + ", ctrl_noCF, " | State + CensusRegion^Year")), data = d_late, vcov = ~State)

  res_4b[[length(res_4b)+1]] <- extract_row(m_tw,   "bin_pace",       "Full50_98_20", y, "TWFE_StateYear_Ctrl")
  res_4b[[length(res_4b)+1]] <- extract_row(m_st,   "bin_pace",       "Full50_98_20", y, "StateTrends_Year_Ctrl")
  res_4b[[length(res_4b)+1]] <- extract_row(m_stcf, "bin_pace",       "Full48_98_20", y, "StateTrends_RegYr_SolarCF")
  res_4b[[length(res_4b)+1]] <- extract_row(m_ext,  "bin_pace",       "Full48_98_20", y, "RegYr_ExtendedCtrl_IRT_Dereg")
  res_4b[[length(res_4b)+1]] <- extract_row(m_l1,   "bin_pace_lead1", "Full48_98_20", y, "Placebo_Lead1")
  res_4b[[length(res_4b)+1]] <- extract_row(m_l2,   "bin_pace_lead2", "Full48_98_20", y, "Placebo_Lead2")
  res_4b[[length(res_4b)+1]] <- extract_row(m_hb,   "bin_pace",       "HoldoutB_LateAdopters17_20", y, "RegYr_LateAdoptVsNever")
}

# PPML with State[Year] and Extended Controls and Late Adopters
m_p_st  <- tryCatch(fepois(as.formula(paste0("Solar_Com_pc_MMBtu ~ bin_pace + ", ctrl_noCF, " | State[Year_num] + Year")), data = df, vcov = ~State), error = function(e) NULL)
m_p_ext <- tryCatch(fepois(as.formula(paste0("Solar_Com_pc_MMBtu ~ bin_pace + ", ctrl_ext,  " | State + CensusRegion^Year")), data = df, vcov = ~State), error = function(e) NULL)
d_late  <- df %>% filter(adopt_pace == 10000L | adopt_pace >= 2017)
m_p_hb  <- tryCatch(fepois(as.formula(paste0("Solar_Com_pc_MMBtu ~ bin_pace + ", ctrl_noCF, " | State + CensusRegion^Year")), data = d_late, vcov = ~State), error = function(e) NULL)
res_4b[[length(res_4b)+1]] <- extract_row(m_p_st,  "bin_pace", "Full50_98_20", "Solar_Com_pc_MMBtu", "StateTrends_Year_Ctrl", "PPML")
res_4b[[length(res_4b)+1]] <- extract_row(m_p_ext, "bin_pace", "Full48_98_20", "Solar_Com_pc_MMBtu", "RegYr_ExtendedCtrl_IRT_Dereg", "PPML")
res_4b[[length(res_4b)+1]] <- extract_row(m_p_hb,  "bin_pace", "HoldoutB_LateAdopters17_20", "Solar_Com_pc_MMBtu", "RegYr_LateAdoptVsNever", "PPML")

# Placebo Outcomes (PACE is primarily C-PACE / Commercial! Does it "predict" Residential Solar, Utility Solar, or Wind?!)
for (py in c("log1p_Solar_Res_pc", "log1p_Solar_Util_pc", "log1p_Wind_MWh_pc")) {
  mp <- feols(as.formula(paste0(py, " ~ bin_pace + ", ctrl_full, " | State + CensusRegion^Year")), data = df, vcov = ~State)
  res_4b[[length(res_4b)+1]] <- extract_row(mp, "bin_pace", "Full48_98_20", py, "PlaceboOutcome_RegYr_FullCtrl")
}

tbl_4b <- bind_rows(res_4b)
write_csv(tbl_4b, file.path(out_dir, "kill_x4_4b_pace_splits_forms.csv"))

cat("\nKey PACE Results across Splits & Functional Forms:\n")
print(tbl_4b %>% filter(outcome %in% c("log1p_Solar_Com_pc", "asinh100_Solar_Com_pc", "ComSolar_Share", "Solar_Com_pc_MMBtu", "log1p_Solar_Res_pc")) %>%
        select(sample, outcome, estimator, spec, n, est, se, t_stat, p_val), n = 70, width = 155)

# ==============================================================================
# PART 4C: SUN & ABRAHAM (2021) & CLEAN-CONTROL LP-DiD EVENT STUDIES (t=-4..+5)
# WITH EXPLICIT JOINT PRE-TREND WALD TEST ON t=-4..-2!
# ==============================================================================
cat("\n=== PART 4C: SUN & ABRAHAM & CLEAN-CONTROL LP-DiD EVENT STUDIES (FULL 50, EXCL HI=1976) ===\n")
d_sa <- df %>% filter(adopt_pace == 10000L | adopt_pace > 1998)
cat("SunAb clean sample: N states =", n_distinct(d_sa$State),
    "| Switchers =", n_distinct(d_sa$State[d_sa$adopt_pace < 10000L]),
    "| Never-treated =", n_distinct(d_sa$State[d_sa$adopt_pace == 10000L]), "\n")

es_rows <- list()

# 1. Sun & Abraham (OLS on log1p, asinh100, ComSolar_Share; AND PPML on Solar_Com_pc_MMBtu!)
for (spec_i in list(
  list(y = "log1p_Solar_Com_pc",    est = "OLS",  fe = "State + Year",            ctrl = ctrl_noCF, lab = "SunAb_log1p_StateYr_Ctrl"),
  list(y = "log1p_Solar_Com_pc",    est = "OLS",  fe = "State + CensusRegion^Year",ctrl = ctrl_full, lab = "SunAb_log1p_RegYr_FullCtrl"),
  list(y = "asinh100_Solar_Com_pc", est = "OLS",  fe = "State + CensusRegion^Year",ctrl = ctrl_full, lab = "SunAb_asinh100_RegYr_FullCtrl"),
  list(y = "ComSolar_Share",        est = "OLS",  fe = "State + CensusRegion^Year",ctrl = ctrl_full, lab = "SunAb_ComShare_RegYr_FullCtrl"),
  list(y = "Solar_Com_pc_MMBtu",    est = "PPML", fe = "State + Year",            ctrl = ctrl_noCF, lab = "SunAb_PPML_StateYr_Ctrl"),
  list(y = "Solar_Com_pc_MMBtu",    est = "PPML", fe = "State + CensusRegion^Year",ctrl = ctrl_noCF, lab = "SunAb_PPML_RegYr_Ctrl")
)) {
  f <- as.formula(paste0(spec_i$y, " ~ sunab(adopt_pace, Year) + ", spec_i$ctrl, " | ", spec_i$fe))
  m <- tryCatch(if (spec_i$est == "PPML") fepois(f, data = d_sa, vcov = ~State) else feols(f, data = d_sa, vcov = ~State),
                error = function(e) NULL)
  if (is.null(m)) next
  # ATT summary
  att_m <- tryCatch(summary(m, agg = "ATT"), error = function(e) NULL)
  if (!is.null(att_m)) {
    cta <- as.data.frame(coeftable(att_m)) %>% rownames_to_column("term") %>% filter(term == "ATT")
    t_col <- intersect(c("t value", "z value"), names(cta))[1]
    p_col <- intersect(c("Pr(>|t|)", "Pr(>|z|)"), names(cta))[1]
    es_rows[[length(es_rows)+1]] <- tibble(method = spec_i$lab, horizon = "ATT", n = nobs(m),
                                           est = cta$Estimate[1], se = cta$`Std. Error`[1],
                                           t_stat = cta[[t_col]][1], p_val = cta[[p_col]][1])
  }
  # Dynamic event-study horizons -4..+5
  ct <- as.data.frame(coeftable(m)) %>% rownames_to_column("term") %>%
    filter(grepl("^Year::", term)) %>%
    mutate(h = as.integer(sub("^Year::", "", term))) %>%
    filter(h >= -4, h <= 5)
  t_col <- intersect(c("t value", "z value"), names(ct))[1]
  p_col <- intersect(c("Pr(>|t|)", "Pr(>|z|)"), names(ct))[1]
  es_rows[[length(es_rows)+1]] <- tibble(method = spec_i$lab, horizon = as.character(ct$h), n = nobs(m),
                                         est = ct$Estimate, se = ct$`Std. Error`,
                                         t_stat = ct[[t_col]], p_val = ct[[p_col]])
  # Joint Wald test on pre-trends t = -4, -3, -2
  pre_names <- ct$term[ct$h %in% c(-4, -3, -2)]
  if (length(pre_names) > 0) {
    wt <- tryCatch(wald(m, keep = "^Year::-(2|3|4)$", print = FALSE), error = function(e) NULL)
    if (!is.null(wt)) {
      w_stat <- if (is.list(wt)) wt$stat else unname(wt["stat"])
      w_p    <- if (is.list(wt)) wt$p    else unname(wt["p"])
      es_rows[[length(es_rows)+1]] <- tibble(method = spec_i$lab, horizon = "PreTrend_Wald(-4..-2)", n = nobs(m),
                                             est = mean(ct$Estimate[ct$h %in% c(-4, -3, -2)]),
                                             se = NA_real_, t_stat = as.numeric(w_stat), p_val = as.numeric(w_p))
    }
  }
}

# 2. Clean-control LP-DiD (Dube et al. 2023) for h = -4..+5 on Full 50 (excl HI=1976)!
run_lpdid <- function(data, outcome, fe_str = "CensusRegion^Year", ctrl = NULL, horizons = -4:5, lab = "") {
  d0 <- data %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(D_cur = bin_pace, D_lag1 = lag(D_cur, 1), dD = D_cur - D_lag1, Y_lag1 = lag(.data[[outcome]], 1)) %>%
    ungroup()
  map_dfr(horizons, function(h) {
    if (h == -1) return(tibble(method = lab, horizon = "-1", n = NA_integer_, est = 0, se = 0, t_stat = NA_real_, p_val = NA_real_))
    dh <- d0 %>%
      group_by(State) %>%
      mutate(Y_h = if (h >= 0) lead(.data[[outcome]], h) else lag(.data[[outcome]], -h),
             D_h = if (h >= 0) lead(D_cur, h) else lag(D_cur, -h),
             dY_h = Y_h - Y_lag1) %>%
      ungroup() %>%
      filter(!is.na(dY_h), !is.na(dD), !is.na(D_lag1))
    if (h >= 0) dh <- dh %>% filter(dD == 1 | (D_lag1 == 0 & D_cur == 0 & D_h == 0))
    else        dh <- dh %>% filter(dD == 1 | (D_lag1 == 0 & D_cur == 0))
    rhs <- if (is.null(ctrl)) "dD" else paste("dD +", ctrl)
    m <- tryCatch(feols(as.formula(paste0("dY_h ~ ", rhs, " | ", fe_str)), data = dh, vcov = ~State), error = function(e) NULL)
    if (is.null(m)) return(NULL)
    ct <- coeftable(m)
    tibble(method = lab, horizon = as.character(h), n = nobs(m),
           est = ct["dD", 1], se = ct["dD", 2], t_stat = ct["dD", 3], p_val = ct["dD", 4])
  })
}

es_rows[[length(es_rows)+1]] <- run_lpdid(d_sa, "log1p_Solar_Com_pc",    "CensusRegion^Year", NULL,      -4:5, "LP_DiD_log1p_RegYr_NoCtrl")
es_rows[[length(es_rows)+1]] <- run_lpdid(d_sa, "log1p_Solar_Com_pc",    "CensusRegion^Year", ctrl_full, -4:5, "LP_DiD_log1p_RegYr_FullCtrl")
es_rows[[length(es_rows)+1]] <- run_lpdid(d_sa, "asinh100_Solar_Com_pc", "CensusRegion^Year", ctrl_full, -4:5, "LP_DiD_asinh100_RegYr_FullCtrl")
es_rows[[length(es_rows)+1]] <- run_lpdid(d_sa, "ComSolar_Share",        "CensusRegion^Year", ctrl_full, -4:5, "LP_DiD_ComShare_RegYr_FullCtrl")

es_tbl <- bind_rows(es_rows)
write_csv(es_tbl, file.path(out_dir, "kill_x4_4c_pace_eventstudy.csv"))
print(es_tbl %>% filter(horizon %in% c("ATT", "PreTrend_Wald(-4..-2)", "-4", "-3", "-2", "0", "2", "4")), n = 90, width = 140)

# ==============================================================================
# PART 4D: 50/50 LOSO, 4/4 LORO, B=500 RI, AND SENSEMAKR
# ==============================================================================
cat("\n=== PART 4D: 50/50 LOSO, 4/4 LORO, B=500 RI, SENSEMAKR ===\n")
states50 <- sort(unique(df$State))
regions4 <- sort(unique(df$CensusRegion))

loso50 <- map_dfr(states50, function(st) {
  m1 <- feols(as.formula(paste0("log1p_Solar_Com_pc ~ bin_pace + ", ctrl_noCF, " | State + CensusRegion^Year")), data = df %>% filter(State != st), vcov = ~State)
  m2 <- feols(as.formula(paste0("ComSolar_Share ~ bin_pace + ", ctrl_noCF, " | State + CensusRegion^Year")), data = df %>% filter(State != st), vcov = ~State)
  m3 <- tryCatch(fepois(as.formula(paste0("Solar_Com_pc_MMBtu ~ bin_pace + ", ctrl_noCF, " | State + CensusRegion^Year")), data = df %>% filter(State != st), vcov = ~State), error = function(e) NULL)
  bind_rows(
    tibble(test = "LOSO50", spec = "log1p_RegYr_Ctrl", dropped = st, est = coeftable(m1)["bin_pace",1], t_stat = coeftable(m1)["bin_pace",3], p_val = coeftable(m1)["bin_pace",4]),
    tibble(test = "LOSO50", spec = "ComShare_RegYr_Ctrl", dropped = st, est = coeftable(m2)["bin_pace",1], t_stat = coeftable(m2)["bin_pace",3], p_val = coeftable(m2)["bin_pace",4]),
    if (!is.null(m3)) tibble(test = "LOSO50", spec = "PPML_RegYr_Ctrl", dropped = st, est = coeftable(m3)["bin_pace",1], t_stat = coeftable(m3)["bin_pace",3], p_val = coeftable(m3)["bin_pace",4])
  )
})

loro4 <- map_dfr(regions4, function(rg) {
  m1 <- feols(as.formula(paste0("log1p_Solar_Com_pc ~ bin_pace + ", ctrl_noCF, " | State + CensusRegion^Year")), data = df %>% filter(CensusRegion != rg), vcov = ~State)
  m2 <- feols(as.formula(paste0("ComSolar_Share ~ bin_pace + ", ctrl_noCF, " | State + CensusRegion^Year")), data = df %>% filter(CensusRegion != rg), vcov = ~State)
  m3 <- tryCatch(fepois(as.formula(paste0("Solar_Com_pc_MMBtu ~ bin_pace + ", ctrl_noCF, " | State + CensusRegion^Year")), data = df %>% filter(CensusRegion != rg), vcov = ~State), error = function(e) NULL)
  bind_rows(
    tibble(test = "LORO4", spec = "log1p_RegYr_Ctrl", dropped = rg, est = coeftable(m1)["bin_pace",1], t_stat = coeftable(m1)["bin_pace",3], p_val = coeftable(m1)["bin_pace",4]),
    tibble(test = "LORO4", spec = "ComShare_RegYr_Ctrl", dropped = rg, est = coeftable(m2)["bin_pace",1], t_stat = coeftable(m2)["bin_pace",3], p_val = coeftable(m2)["bin_pace",4]),
    if (!is.null(m3)) tibble(test = "LORO4", spec = "PPML_RegYr_Ctrl", dropped = rg, est = coeftable(m3)["bin_pace",1], t_stat = coeftable(m3)["bin_pace",3], p_val = coeftable(m3)["bin_pace",4])
  )
})

# B=500 RI permuting entire state PACE adoption trajectories across 50 states
B <- 500
m1_obs <- feols(as.formula(paste0("log1p_Solar_Com_pc ~ bin_pace + ", ctrl_noCF, " | State + CensusRegion^Year")), data = df, vcov = ~State)
m2_obs <- feols(as.formula(paste0("ComSolar_Share ~ bin_pace + ", ctrl_noCF, " | State + CensusRegion^Year")), data = df, vcov = ~State)
m3_obs <- fepois(as.formula(paste0("Solar_Com_pc_MMBtu ~ bin_pace + ", ctrl_noCF, " | State + CensusRegion^Year")), data = df, vcov = ~State)
obs1 <- coeftable(m1_obs)["bin_pace", 1]; se1 <- coeftable(m1_obs)["bin_pace", 2]
obs2 <- coeftable(m2_obs)["bin_pace", 1]; se2 <- coeftable(m2_obs)["bin_pace", 2]
obs3 <- coeftable(m3_obs)["bin_pace", 1]; se3 <- coeftable(m3_obs)["bin_pace", 2]

pace_traj <- df %>% select(State, Year, bin_pace)
ri1 <- numeric(B); ri2 <- numeric(B); ri3 <- numeric(B)
for (b in seq_len(B)) {
  perm_st <- sample(states50)
  p_tr <- pace_traj %>% mutate(State = perm_st[match(State, states50)]) %>% rename(pace_p = bin_pace)
  db <- df %>% left_join(p_tr, by = c("State", "Year"))
  ri1[b] <- coef(feols(as.formula(paste0("log1p_Solar_Com_pc ~ pace_p + ", ctrl_noCF, " | State + CensusRegion^Year")), data = db, notes = FALSE))["pace_p"]
  ri2[b] <- coef(feols(as.formula(paste0("ComSolar_Share ~ pace_p + ", ctrl_noCF, " | State + CensusRegion^Year")), data = db, notes = FALSE))["pace_p"]
  ri3[b] <- tryCatch(coef(fepois(as.formula(paste0("Solar_Com_pc_MMBtu ~ pace_p + ", ctrl_noCF, " | State + CensusRegion^Year")), data = db, notes = FALSE))["pace_p"], error = function(e) NA_real_)
}

ri_4d <- tibble(
  spec = c("log1p_RegYr_Ctrl", "ComShare_RegYr_Ctrl", "PPML_RegYr_Ctrl"),
  obs_est = c(obs1, obs2, obs3),
  obs_se  = c(se1, se2, se3),
  obs_t   = c(obs1/se1, obs2/se2, obs3/se3),
  ri_p_2sided = c(
    (1 + sum(abs(ri1) >= abs(obs1), na.rm=T)) / (sum(!is.na(ri1)) + 1),
    (1 + sum(abs(ri2) >= abs(obs2), na.rm=T)) / (sum(!is.na(ri2)) + 1),
    (1 + sum(abs(ri3) >= abs(obs3), na.rm=T)) / (sum(!is.na(ri3)) + 1)
  ),
  partial_r2 = c(sensemakr::partial_r2(obs1/se1, 49), sensemakr::partial_r2(obs2/se2, 49), sensemakr::partial_r2(obs3/se3, 49)),
  RV_q1   = c(sensemakr::robustness_value(obs1/se1, 49, q=1), sensemakr::robustness_value(obs2/se2, 49, q=1), sensemakr::robustness_value(obs3/se3, 49, q=1)),
  RV_qa05 = c(sensemakr::robustness_value(obs1/se1, 49, q=1, alpha=0.05), sensemakr::robustness_value(obs2/se2, 49, q=1, alpha=0.05), sensemakr::robustness_value(obs3/se3, 49, q=1, alpha=0.05))
)

stress_4d <- bind_rows(loso50, loro4) %>%
  group_by(test, spec) %>%
  summarise(min_est = min(est), max_est = max(est), min_t = min(t_stat), max_t = max(t_stat),
            max_p = max(p_val), worst_drop = dropped[which.max(p_val)],
            n_p05 = sum(p_val < 0.05), n_tot = n(), .groups = "drop") %>%
  left_join(ri_4d, by = "spec")

write_csv(stress_4d, file.path(out_dir, "kill_x4_4d_stress_loso_loro_ri_sense.csv"))
print(stress_4d, width = 160)
cat("\nLORO detail:\n")
print(loro4, width = 140)
