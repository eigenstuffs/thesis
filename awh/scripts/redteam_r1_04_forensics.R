#!/usr/bin/env Rscript
# ==============================================================================
# RED-TEAM R1 — TARGETED FORENSIC FOLLOW-UPS (C4a-ii, C2b, C2c)
#   F1. C4a-ii: Full k=-6..+5 dynamic path + Election-Night Discrete Jump
#       (d_Dems, d_Reps, d_PolBoth at Flip_t vs lead2 vs DemFlip) + NonSouth12 Perm
#   F2. C2b: Formal Utility-vs-Rooftop Stacked Differential Test + GenSol comparison
#       + Pre-2008 Placebo check
#   F3. C2c: State[Year] + PairID^Year trend-adjusted TOST on log_CompMfg,
#       log_P_Ind, log_P_Res, log_Elec_ResInd_Ratio, and Macro/SAINC6N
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
set.seed(20261225)

out_dir <- "awh/outputs"
raw <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds") %>%
  arrange(State, Year)
borders <- read_csv("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/state_borders.csv",
                    show_col_types = FALSE)

south12 <- c("AL", "AR", "GA", "LA", "MS", "NC", "OK", "SC", "TN", "TX", "VA", "WV")

# ==============================================================================
# F1: C4a-ii DYNAMIC PATH (k=-6..+5) & ELECTION-NIGHT DISCRETE JUMP TEST
# ==============================================================================
cat("==============================================================================\n")
cat("F1: C4a-ii DYNAMIC PATH (k=-6..+5) & ELECTION-NIGHT DISCRETE JUMP (d_y)\n")
cat("==============================================================================\n")

d49 <- raw %>%
  filter(State != "NE") %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    d_Dems    = Dems - lag(Dems, 1),
    d_Reps    = Reps - lag(Reps, 1),
    d_PolBoth = Polarization_BothChambersOnly - lag(Polarization_BothChambersOnly, 1),
    d_hou_dem = hou_dem - lag(hou_dem, 1),
    d_sen_dem = sen_dem - lag(sen_dem, 1),
    FlipRep_lead2 = lead(FlipToUnifiedRep, 2),
    FlipRep_lead1 = lead(FlipToUnifiedRep, 1),
    FlipRep_lag1  = lag(FlipToUnifiedRep, 1),
    FlipRep_lag2  = lag(FlipToUnifiedRep, 2),
    FlipDem_lead2 = lead(FlipToUnifiedDem, 2)
  ) %>%
  ungroup()

ctrl98 <- d49 %>% filter(Year == 1998L) %>% select(State, ctrl_init = LegControl)
first_rep <- d49 %>% filter(FlipToUnifiedRep == 1L) %>% group_by(State) %>%
  summarise(first_rep_yr = min(Year), .groups = "drop")
d49 <- d49 %>% left_join(ctrl98, by = "State") %>% left_join(first_rep, by = "State") %>%
  mutate(clean_first_rep_yr = ifelse(!is.na(first_rep_yr) & (is.na(ctrl_init) | ctrl_init != "UnifiedRep"), first_rep_yr, NA_integer_))

# 1A: Print full k = -6..+5 event-study path for RepFlip_Clean (Full_49 & NonSouth12)
es_path_rows <- list()
for (sp in list(list("Full_49", d49), list("NonSouth12", d49 %>% filter(!(State %in% south12))))) {
  dc <- sp[[2]] %>% filter(is.na(ctrl_init) | ctrl_init != "UnifiedRep") %>%
    mutate(cohort = ifelse(is.na(clean_first_rep_yr), 10000L, as.integer(clean_first_rep_yr)))
  for (y in c("Polarization_BothChambersOnly", "Dems", "Reps")) {
    fit <- feols(as.formula(paste0(y, " ~ sunab(cohort, Year, ref.p = -1) | State + Year")), data = dc, vcov = ~State)
    ct <- as.data.frame(coeftable(fit)); ct$term <- rownames(ct)
    ct$k <- suppressWarnings(as.integer(gsub("^Year::(-?[0-9]+)$", "\\1", ct$term)))
    ct <- ct %>% filter(!is.na(k), k >= -6, k <= 5) %>%
      transmute(sample = sp[[1]], outcome = y, k, est = Estimate, se = `Std. Error`, p = `Pr(>|t|)`)
    es_path_rows[[length(es_path_rows)+1]] <- ct
  }
}
df_es_path <- bind_rows(es_path_rows)
write_csv(df_es_path, file.path(out_dir, "redteam_r1_f1a_c4_dynamic_path.csv"))

cat("\n--- F1A. Full Event-Study Path (k = -6..+5, ref = -1) for RepFlip_Clean ---\n")
print(as.data.frame(df_es_path %>%
  mutate(val = sprintf("%+.3f(%.3f)", est, p)) %>%
  select(sample, k, outcome, val) %>%
  pivot_wider(names_from = outcome, values_from = val) %>%
  arrange(sample, k)), row.names = FALSE)

# 1B: Election-Night Discrete Jump Test (First Differences: d_y ~ FlipRep_lead2 + FlipToUnifiedRep + FlipRep_lag2 + FlipToUnifiedDem)
pair49 <- bind_rows(
  borders %>% transmute(PairID, State = State1, Neighbor = State2),
  borders %>% transmute(PairID, State = State2, Neighbor = State1)
) %>%
  filter(State != "NE", Neighbor != "NE") %>%
  left_join(d49, by = "State", relationship = "many-to-many")

jump_rows <- list()
for (sp in list(
  list("Full_49_TWFE",     d49,                                              "State + Year",        ~State),
  list("NonSouth12_TWFE",  d49 %>% filter(!(State %in% south12)),            "State + Year",        ~State),
  list("South12_TWFE",     d49 %>% filter(State %in% south12),               "State + Year",        ~State),
  list("AllPairs_PairYr",  pair49,                                           "State + PairID^Year", ~State + PairID),
  list("NonSouth12_PairYr",pair49 %>% filter(!(State %in% south12), !(Neighbor %in% south12)), "State + PairID^Year", ~State + PairID)
)) {
  for (y in c("d_PolBoth", "d_Dems", "d_Reps", "d_hou_dem", "d_sen_dem")) {
    fit <- feols(as.formula(paste0(y, " ~ FlipRep_lead2 + FlipToUnifiedRep + FlipRep_lag2 + FlipToUnifiedDem | ", sp[[3]])),
                 data = sp[[2]], vcov = sp[[4]])
    ct <- coeftable(fit)
    for (rn in rownames(ct)) {
      jump_rows[[length(jump_rows)+1]] <- tibble(
        sample = sp[[1]], dv = y, term = rn,
        est = ct[rn,1], se = ct[rn,2], p = ct[rn,4], n = nobs(fit)
      )
    }
  }
}
df_jump <- bind_rows(jump_rows)
write_csv(df_jump, file.path(out_dir, "redteam_r1_f1b_c4_discrete_jump.csv"))

cat("\n--- F1B. Election-Night Discrete Jump (Annual First-Diffs: FlipRep_lead2 vs FlipToUnifiedRep vs FlipToUnifiedDem) ---\n")
print(as.data.frame(df_jump %>%
  filter(dv %in% c("d_PolBoth", "d_Dems", "d_Reps"),
         term %in% c("FlipRep_lead2", "FlipToUnifiedRep", "FlipToUnifiedDem")) %>%
  mutate(val = sprintf("%+.4f(p=%.3f)", est, p)) %>%
  select(sample, dv, term, val) %>%
  pivot_wider(names_from = term, values_from = val) %>%
  arrange(dv, sample)), row.names = FALSE)

# 1C: B=500 State-Block Permutation Test for NonSouth12 RepFlip_Clean (Dems & Polarization_BothChambersOnly)
cat("\n--- F1C. B=500 Permutation Test for NonSouth12 RepFlip_Clean (n_tr=6, n_ctrl=12) ---\n")
dc_ns <- d49 %>% filter(!(State %in% south12), is.na(ctrl_init) | ctrl_init != "UnifiedRep") %>%
  mutate(cohort = ifelse(is.na(clean_first_rep_yr), 10000L, as.integer(clean_first_rep_yr)))
st_coh_ns <- dc_ns %>% distinct(State, cohort) %>% arrange(State)
perm_ns_rows <- list()
for (y in c("Dems", "Polarization_BothChambersOnly", "Reps", "climate_irt")) {
  d_y <- dc_ns %>% filter(!is.na(.data[[y]]))
  f0 <- feols(as.formula(paste0(y, " ~ sunab(cohort, Year, ref.p = -1) | State + Year")), data = d_y, vcov = ~State)
  att0 <- coeftable(summary(f0, agg = "att"))[1, 1]
  p0   <- coeftable(summary(f0, agg = "att"))[1, 4]
  B <- 500L
  p_atts <- numeric(B)
  for (b in seq_len(B)) {
    mp <- setNames(sample(st_coh_ns$cohort), st_coh_ns$State)
    d_y$coh_p <- unname(mp[d_y$State])
    fb <- tryCatch(feols(as.formula(paste0(y, " ~ sunab(coh_p, Year, ref.p = -1) | State + Year")), data = d_y), error = function(e) NULL)
    p_atts[b] <- if (!is.null(fb)) tryCatch(coeftable(summary(fb, agg = "att"))[1, 1], error = function(e) NA_real_) else NA_real_
  }
  p_atts <- p_atts[!is.na(p_atts)]
  perm_ns_rows[[length(perm_ns_rows)+1]] <- tibble(
    sample = "NonSouth12_RepFlip_Clean", outcome = y, obs_att = att0, obs_p_cl = p0,
    B_valid = length(p_atts), ri_p_twosided = (1 + sum(abs(p_atts) >= abs(att0))) / (1 + length(p_atts))
  )
}
df_perm_ns <- bind_rows(perm_ns_rows)
write_csv(df_perm_ns, file.path(out_dir, "redteam_r1_f1c_nonsouth_perm500.csv"))
print(as.data.frame(df_perm_ns %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# F2: C2b UTILITY-vs-ROOFTOP DIFFERENTIAL TEST & PRE-2008 PLACEBO
# ==============================================================================
cat("\n==============================================================================\n")
cat("F2: C2b UTILITY-vs-ROOFTOP DIFFERENTIAL TEST & PRE-2008 PLACEBO\n")
cat("==============================================================================\n")

disc_st <- raw %>% filter(in_discovery, Year == 2000L)
scale_disc <- function(x, ref) (x - mean(ref, na.rm = TRUE)) / sd(ref, na.rm = TRUE)

c48 <- raw %>%
  filter(!is.na(NREL_Solar_MeanCF)) %>%
  mutate(
    Util_log1p = log1p(Solar_Util_pc_MMBtu),
    Res_log1p  = log1p(Solar_Res_pc_MMBtu),
    Dist_log1p = log1p(Solar_Dist_pc_MMBtu),
    GenSol_log1p = log1p(pmax(Gen_Solar_Share, 0)),
    Diff_UtilMinusRes_log1p = Util_log1p - Res_log1p,
    Diff_UtilMinusDist_log1p = Util_log1p - Dist_log1p,
    z_SolarCF   = scale_disc(NREL_Solar_MeanCF, disc_st$NREL_Solar_MeanCF),
    z_Base_Ideo = scale_disc(Base_Ideology,     disc_st$Base_Ideology),
    z_PctUrban  = scale_disc(PctUrban_2010,     disc_st$PctUrban_2010),
    SolarIdeo   = z_SolarCF * z_Base_Ideo,
    SolarUrb    = z_SolarCF * z_PctUrban,
    Post2008    = as.integer(Year >= 2008L),
    Wave17_20   = as.integer(Year >= 2017L),
    Post2004    = as.integer(Year >= 2004L)
  )

# Print GenSol_log1p vs Util_log1p vs Res_log1p vs Diff_UtilMinusRes_log1p
f2_rows <- list()
for (dv in c("GenSol_log1p", "Util_log1p", "Res_log1p", "Dist_log1p", "Diff_UtilMinusRes_log1p", "Diff_UtilMinusDist_log1p")) {
  m <- feols(as.formula(paste0(
    dv, " ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:SolarIdeo + ",
    "Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:SolarIdeo + ",
    "Post2008:z_PctUrban + Post2008:SolarUrb + Wave17_20:z_PctUrban + Wave17_20:SolarUrb | State + CensusRegion^Year"
  )), data = c48, vcov = ~State)
  ct <- coeftable(m)
  for (rn in rownames(ct)) {
    if (grepl("PctUrban|SolarUrb", rn)) next
    f2_rows[[length(f2_rows)+1]] <- tibble(test = "Full48_RegYr_Delta", dv = dv, term = rn,
                                           est = ct[rn,1], se = ct[rn,2], p = ct[rn,4])
  }
}
# Pre-2008 Placebo (1998-2007, Post2004)
c48_pre <- c48 %>% filter(Year <= 2007L)
for (dv in c("Util_log1p", "Res_log1p", "Dist_log1p")) {
  mp <- feols(as.formula(paste0(
    dv, " ~ Post2004:z_SolarCF + Post2004:z_Base_Ideo + Post2004:SolarIdeo + ",
    "Post2004:z_PctUrban + Post2004:SolarUrb | State + CensusRegion^Year"
  )), data = c48_pre, vcov = ~State)
  ct <- coeftable(mp)
  for (rn in rownames(ct)) {
    if (grepl("PctUrban|SolarUrb", rn)) next
    f2_rows[[length(f2_rows)+1]] <- tibble(test = "Pre08_Placebo2004", dv = dv, term = rn,
                                           est = ct[rn,1], se = ct[rn,2], p = ct[rn,4])
  }
}
df_f2 <- bind_rows(f2_rows)
write_csv(df_f2, file.path(out_dir, "redteam_r1_f2_c2b_util_vs_res_diff.csv"))

print(as.data.frame(df_f2 %>%
  filter(grepl("Wave17_20|Post2008:SolarIdeo|SolarIdeo:Post2008|Post2004", term)) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# F3: C2c TREND-ADJUSTED BORDER-PAIR TOST (State[Year] + PairID^Year)
# ==============================================================================
cat("\n==============================================================================\n")
cat("F3: C2c TREND-ADJUSTED BORDER-PAIR TOST (State[Year] + PairID^Year, NoND47 & All48)\n")
cat("==============================================================================\n")

d48 <- raw %>%
  filter(!(State %in% c("AK", "HI"))) %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    RPS_binding_lag1 = lag(RPS_binding, 1),
    RPS_binding_lag3 = lag(RPS_binding, 3),
    climate_irt_lag1 = lag(climate_irt, 1),
    climate_irt_lag3 = lag(climate_irt, 3)
  ) %>%
  ungroup() %>%
  mutate(
    log_P_Res   = log(Price_Elec_Res),
    log_P_Ind   = log(Price_Elec_Ind),
    log_P_All   = log(Price_Elec_All),
    log_RGDPpc  = log(RealGDPPerCapita_2012USD),
    log_JobsPC  = log(JobsPerCapita),
    log_WagesPW = log(WagesPerWorker),
    log_CompPJ  = log(Comp_PerJob_USD),
    log_CompMfg = log(Comp_Manufacturing_Share),
    log_CompHvy = log(Comp_HeavyCivil_Share)
  )

sd_cirt <- sd(raw$climate_irt_lag1, na.rm = TRUE)
sd_rps  <- sd(lag(raw$RPS_binding, 1), na.rm = TRUE)
# Exact Full-50 SDs matching redteam_r1_c2c
sd_rps_exact <- raw %>% group_by(State) %>% arrange(Year, .by_group = TRUE) %>%
  mutate(x = lag(RPS_binding, 1)) %>% ungroup() %>% pull(x) %>% sd(na.rm = TRUE)

pair_all <- bind_rows(
  borders %>% transmute(PairID, State = State1, Neighbor = State2),
  borders %>% transmute(PairID, State = State2, Neighbor = State1)
) %>% left_join(d48, by = "State", relationship = "many-to-many")
pair_nond <- pair_all %>% filter(State != "ND", Neighbor != "ND")

tost_row <- function(mod, xvar, xsd, meta_list) {
  ct <- coeftable(mod)
  b <- unname(ct[xvar, 1]) * xsd
  se <- unname(ct[xvar, 2]) * xsd
  p_nhst <- unname(ct[xvar, 4])
  df_t <- tryCatch(as.numeric(degrees_freedom(mod, "t")), error = function(e) 45)
  t90 <- qt(0.95, df = df_t)
  p_tost <- function(D) max(pt((b + D) / se, df = df_t, lower.tail = FALSE),
                            pt((D - b) / se, df = df_t, lower.tail = FALSE))
  bind_cols(as_tibble(meta_list), tibble(
    est_1sd = b, se_1sd = se, p_nhst = p_nhst,
    delta_min05 = max(abs(b - t90*se), abs(b + t90*se)),
    p_tost_2pct = p_tost(0.02), p_tost_3pct = p_tost(0.03), p_tost_5pct = p_tost(0.05)
  ))
}

f3_rows <- list()
for (dv in c("log_RGDPpc", "log_JobsPC", "log_WagesPW", "log_CompPJ",
             "log_P_Res", "log_P_Ind", "log_Elec_ResInd_Ratio",
             "log_CompMfg", "Comp_Manufacturing_Share", "Comp_CoalExOG_Share", "log_CompHvy")) {
  for (tr_info in list(list("RPS_binding_lag1", sd_rps_exact),
                       list("RPS_binding_lag3", sd_rps_exact),
                       list("climate_irt_lag1", sd_cirt))) {
    tr <- tr_info[[1]]; xsd <- tr_info[[2]]
    m1 <- feols(as.formula(paste0(dv, " ~ ", tr, " | State[Year] + PairID^Year")),
                data = pair_nond, vcov = ~State + PairID)
    f3_rows[[length(f3_rows)+1]] <- tost_row(m1, tr, xsd, list(spec = "NoND47_BP_StateTrd", tr = tr, dv = dv))
  }
}
df_f3 <- bind_rows(f3_rows)
write_csv(df_f3, file.path(out_dir, "redteam_r1_f3_c2c_bp_statetrends.csv"))

print(as.data.frame(df_f3 %>%
  filter(tr != "RPS_binding_lag3" | dv %in% c("log_P_Res", "log_P_Ind", "log_Elec_ResInd_Ratio", "log_CompMfg", "Comp_CoalExOG_Share")) %>%
  arrange(tr, dv) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

cat("\n=== FORENSIC FOLLOW-UPS COMPLETE ===\n")
