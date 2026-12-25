#!/usr/bin/env Rscript
# Kill-Tester X1 - Step 4: Target 2 (X1b) - 1990 Clean Air Act Title IV Federal Cap-and-Trade
# vs. State Climate Federalism (1990-2020)
# 1. Exact 1995 Phase I & 2000 Phase II Cliff Event Studies (log_SO2_CoalBTU, log_SO2, log_NOx; Coal_Elec_90 >= 5%, excl AK)
#    across Discovery 40, Holdout A (OH, WI, DE, AZ, MS, SC, NH, NY), Full 50, Contig 48, Region x Year, 107 Border Pairs!
# 2. Partisan Neutrality of Federal Cap-and-Trade (SO2/NOx) vs Divergence of State Climate Federalism (Elec CO2) through 2019/2020
#    (Group reductions, Stacked Pollutant Triple-Diff, TOST equivalence, LOSO, LORO, RI B=500, sensemakr, 107 Border Pairs).
# 3. HOSTILE ATTACK: Powder River Basin (PRB) Western Low-Sulfur Coal / Staggers Rail Act (1980) Secular Trend vs Exact 1995/2000 Cliffs!

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999, width = 160)
set.seed(20261227)

work_root <- getwd()
data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
out_dir   <- file.path(work_root, "awh/outputs")
cache_dir <- file.path(work_root, "awh/data_cache")

panel   <- readRDS(file.path(cache_dir, "kill_x1_panel_50st_1970_2020.rds"))
borders <- read_csv(file.path(data_root, "state_borders.csv"), show_col_types = FALSE)
stopifnot(nrow(panel) == 2550, nrow(borders) == 107)

regions <- sort(unique(panel$CensusRegion))

# Build 1990 baselines on Full 50 states
b90 <- panel %>%
  filter(Year == 1990) %>%
  select(State, CensusRegion, holdout_state, contiguous_48,
         pol_90 = policy_updated, cult_90 = mass_cult_con_est,
         Coal_Elec_90 = Coal_Share_Elec, CoalProd_90 = CoalProd_Share_Cons,
         SO2_90 = Elec_SO2_mt_90, NOx_90 = Elec_NOx_mt_90, CO2_90 = Elec_CO2_mt_90,
         SO2_CoalBTU_90 = SO2_per_CoalBTU, NOx_CoalBTU_90 = NOx_per_CoalBTU,
         CO2_MWh_90 = CO2_per_MWh) %>%
  mutate(
    pol_90_z      = (pol_90 - mean(pol_90)) / sd(pol_90),
    cult_90_z     = (cult_90 - mean(cult_90)) / sd(cult_90),
    cons_90_full  = as.integer(pol_90 > median(pol_90)),
    cons_90_disc  = as.integer(pol_90 > median(pol_90[!holdout_state])),
    coal_ge5      = !is.na(Coal_Elec_90) & Coal_Elec_90 >= 0.05
  )

cat("1990 Conservative split check: Full50 median =", round(median(b90$pol_90), 4),
    "| Disc40 median =", round(median(b90$pol_90[!b90$holdout_state]), 4),
    "| States differing:", sum(b90$cons_90_full != b90$cons_90_disc), "\n")
cat("Holdout A Coal>=5% states (N=8):\n")
print(b90 %>% filter(holdout_state, coal_ge5) %>%
        select(State, CensusRegion, Coal_Elec_90, SO2_CoalBTU_90, SO2_90, pol_90, cons_90_full) %>%
        arrange(desc(SO2_CoalBTU_90)) %>% mutate(across(where(is.double), ~round(., 3))))

p90 <- panel %>%
  filter(Year >= 1990, Year <= 2020) %>%
  left_join(b90 %>% select(-CensusRegion, -holdout_state, -contiguous_48), by = "State") %>%
  mutate(
    t_dec = (Year - 1990) / 10,
    t_yr  = Year - 1990,
    era_caa = case_when(
      Year <= 1994 ~ "0_Pre_90_94",
      Year <= 1999 ~ "1_PhaseI_95_99",
      Year <= 2004 ~ "2_PhaseII_00_04",
      Year <= 2009 ~ "3_CAIR_05_09",
      Year <= 2016 ~ "4_MATS_10_16",
      TRUE         ~ "5_HoldoutB_17_20"
    )
  )

# ==============================================================================
# PART 1: EXACT 1995 PHASE I & 2000 PHASE II CLIFF EVENT STUDIES (1990-2020, ref=1994)
# ==============================================================================
cat("\n================ PART 1: 1995 Phase I & 2000 Phase II Event Studies ================\n")

# Coal>=5% excl AK = 42 states (all contiguous! 34 Discovery + 8 Holdout A)
p90_coal42 <- p90 %>% filter(coal_ge5, State != "AK")
stopifnot(length(unique(p90_coal42$State)) == 42)

# Build coal border pairs (both states have Coal_Elec_90 >= 5%, excl AK)
b_coal_diff <- borders %>%
  inner_join(p90_coal42 %>% select(State, Year, era_caa, CensusRegion, holdout_state,
                                   SO2_CoalBTU_90, Coal_Elec_90, pol_90_z, cons_90_full,
                                   log_SO2_CoalBTU, log_NOx_CoalBTU, log_SO2, log_NOx, log_Elec_CO2, log_CI_Gross),
             by = c("State1" = "State"), relationship = "many-to-many") %>%
  inner_join(p90_coal42 %>% select(State, Year, CensusRegion, holdout_state,
                                   SO2_CoalBTU_90, Coal_Elec_90, pol_90_z, cons_90_full,
                                   log_SO2_CoalBTU, log_NOx_CoalBTU, log_SO2, log_NOx, log_Elec_CO2, log_CI_Gross),
             by = c("State2" = "State", "Year" = "Year"), suffix = c("_1", "_2")) %>%
  mutate(
    d_S90           = SO2_CoalBTU_90_1 - SO2_CoalBTU_90_2,
    d_C90           = Coal_Elec_90_1 - Coal_Elec_90_2,
    d_pol90         = pol_90_z_1 - pol_90_z_2,
    log_SO2_CoalBTU = log_SO2_CoalBTU_1 - log_SO2_CoalBTU_2,
    log_NOx_CoalBTU = log_NOx_CoalBTU_1 - log_NOx_CoalBTU_2,
    log_SO2         = log_SO2_1 - log_SO2_2,
    log_NOx         = log_NOx_1 - log_NOx_2,
    log_Elec_CO2    = log_Elec_CO2_1 - log_Elec_CO2_2,
    log_CI_Gross    = log_CI_Gross_1 - log_CI_Gross_2,
    t_dec           = (Year - 1990) / 10
  )
cat("Coal>=5% Border Pairs (both states coal>=5%):", length(unique(b_coal_diff$PairID)), "\n")

# Also build ALL 107 Border Pairs (1990-2020) for total log_SO2, log_NOx, log_Elec_CO2, log_CI_Gross
b_all107 <- borders %>%
  inner_join(p90 %>% select(State, Year, era_caa, CensusRegion, holdout_state,
                            SO2_CoalBTU_90, Coal_Elec_90, pol_90_z,
                            log_SO2, log_NOx, log_Elec_CO2, log_CO2_per_MWh, log_CI_Gross, log_SO2_CoalBTU),
             by = c("State1" = "State"), relationship = "many-to-many") %>%
  inner_join(p90 %>% select(State, Year, CensusRegion, holdout_state,
                            SO2_CoalBTU_90, Coal_Elec_90, pol_90_z,
                            log_SO2, log_NOx, log_Elec_CO2, log_CO2_per_MWh, log_CI_Gross, log_SO2_CoalBTU),
             by = c("State2" = "State", "Year" = "Year"), suffix = c("_1", "_2")) %>%
  mutate(
    d_S90           = SO2_CoalBTU_90_1 - SO2_CoalBTU_90_2,
    d_C90           = Coal_Elec_90_1 - Coal_Elec_90_2,
    d_pol90         = pol_90_z_1 - pol_90_z_2,
    d_log_SO2       = log_SO2_1 - log_SO2_2,
    d_log_NOx       = log_NOx_1 - log_NOx_2,
    d_log_Elec_CO2  = log_Elec_CO2_1 - log_Elec_CO2_2,
    d_log_CO2_MWh   = log_CO2_per_MWh_1 - log_CO2_per_MWh_2,
    d_log_CI_Gross  = log_CI_Gross_1 - log_CI_Gross_2,
    d_log_SO2_Coal  = log_SO2_CoalBTU_1 - log_SO2_CoalBTU_2,
    t_dec           = (Year - 1990) / 10
  )

# 1A. Yearly Event Study (1990-2005 & through 2020, ref = 1994) on log_SO2_CoalBTU, log_SO2, log_NOx
run_caa_es <- function(df, yv, fe_str, clust_fml, xvar = "SO2_CoalBTU_90", label = "") {
  m <- feols(as.formula(paste0(yv, " ~ i(Year, ", xvar, ", ref = 1994) | ", fe_str)),
             data = df, cluster = clust_fml)
  tibble(
    spec = label, outcome = yv,
    Year = as.integer(sub(paste0("Year::([0-9]+):", xvar), "\\1", names(coef(m)))),
    beta = as.numeric(coef(m)), se = as.numeric(se(m)), p = as.numeric(pvalue(m)),
    n_obs = nobs(m)
  )
}

caa_yearly_rows <- list()
for (yv in c("log_SO2_CoalBTU", "log_SO2", "log_NOx", "log_NOx_CoalBTU")) {
  caa_yearly_rows[[length(caa_yearly_rows) + 1]] <- bind_rows(
    run_caa_es(p90_coal42 %>% filter(!holdout_state, Year <= 2016), yv, "State + Year", ~State, label = "1_Disc34_Pooled"),
    run_caa_es(p90_coal42 %>% filter(holdout_state),                yv, "State + Year", ~State, label = "2_HoldoutA8_Pooled"),
    run_caa_es(p90_coal42,                                          yv, "State + Year", ~State, label = "3_Full42_Pooled"),
    run_caa_es(p90_coal42,                                          yv, "State + CensusRegion^Year", ~State, label = "4_Full42_RegYr"),
    run_caa_es(p90 %>% filter(coal_ge5),                            yv, "State + Year", ~State, label = "5_Full43_withAK"),
    run_caa_es(p90_coal42 %>% filter(cons_90_full == 1),            yv, "State + Year", ~State, label = "6_Full42_Conservative"),
    run_caa_es(p90_coal42 %>% filter(cons_90_full == 0),            yv, "State + Year", ~State, label = "7_Full42_Liberal"),
    run_caa_es(p90_coal42 %>% filter(!holdout_state, cons_90_full == 1), yv, "State + Year", ~State, label = "8_Disc34_Conservative"),
    run_caa_es(p90_coal42 %>% filter(!holdout_state, cons_90_full == 0), yv, "State + Year", ~State, label = "9_Disc34_Liberal"),
    run_caa_es(b_coal_diff,                                         yv, "PairID", ~State1 + State2, xvar = "d_S90", label = "10_CoalBorderPairs_82")
  )
}
caa_yearly_df <- bind_rows(caa_yearly_rows)
write_csv(caa_yearly_df, file.path(out_dir, "kill_x1_04_caa_yearly_eventstudy.csv"))

cat("\n--- 1995 Phase I & 2000 Phase II Cliff Audit: log_SO2_CoalBTU (1990-2004, 2010, 2019, ref=1994) ---\n")
print(caa_yearly_df %>%
        filter(outcome == "log_SO2_CoalBTU",
               Year %in% c(1990, 1991, 1992, 1993, 1995, 1996, 1999, 2000, 2001, 2002, 2010, 2019),
               spec %in% c("1_Disc34_Pooled", "2_HoldoutA8_Pooled", "3_Full42_Pooled", "4_Full42_RegYr", "6_Full42_Conservative", "7_Full42_Liberal", "10_CoalBorderPairs_82")) %>%
        select(spec, Year, beta, p) %>%
        pivot_wider(names_from = Year, values_from = beta) %>%
        mutate(across(where(is.double), ~round(., 3))), n = 20)

cat("\n--- Exact p-values for 1995, 2000, 2001, 2019 (log_SO2_CoalBTU, log_SO2, log_NOx) ---\n")
print(caa_yearly_df %>%
        filter(outcome %in% c("log_SO2_CoalBTU", "log_SO2", "log_NOx"),
               Year %in% c(1990, 1993, 1995, 1999, 2000, 2001, 2019),
               spec %in% c("2_HoldoutA8_Pooled", "3_Full42_Pooled", "4_Full42_RegYr", "6_Full42_Conservative", "7_Full42_Liberal", "10_CoalBorderPairs_82")) %>%
        select(outcome, spec, Year, beta, se, p) %>%
        mutate(across(where(is.double), ~round(., 4))), n = 90)

# 1B. Era-Binned Title IV Triple-Diff (SO2_CoalBTU_90 x Era x Cons_90) through Holdout B (2017-2020)
td_samples <- list(
  "1_Disc34_Coal5_noAK" = p90_coal42 %>% filter(!holdout_state, Year <= 2016),
  "2_HoldoutA8_Coal5"   = p90_coal42 %>% filter(holdout_state),
  "3_Full42_Coal5_noAK" = p90_coal42,
  "4_Full42_RegYr"      = p90_coal42,
  "5_Full43_withAK"     = p90 %>% filter(coal_ge5)
)
td_rows <- map_dfr(names(td_samples), function(sn) {
  df_s <- td_samples[[sn]]
  fe_s <- if (sn == "4_Full42_RegYr") "State + CensusRegion^Year" else "State + Year"
  m <- feols(as.formula(paste0(
    "log_SO2_CoalBTU ~ i(era_caa, SO2_CoalBTU_90, ref = '0_Pre_90_94') + ",
    "i(era_caa, SO2_CoalBTU_90 * cons_90_full, ref = '0_Pre_90_94') + ",
    "i(era_caa, cons_90_full, ref = '0_Pre_90_94') | ", fe_s)),
    data = df_s, cluster = ~State)
  tibble(sample = sn, term = names(coef(m)), beta = as.numeric(coef(m)), se = as.numeric(se(m)), p = as.numeric(pvalue(m)), n = nobs(m))
})
write_csv(td_rows, file.path(out_dir, "kill_x1_04_titleIV_triplediff_eras.csv"))
cat("\n--- Title IV Triple-Diff (HighSulfur_90 x Era x Conservative_90) through 2017-2020 ---\n")
print(td_rows %>% filter(grepl("SO2_CoalBTU_90", term), sample %in% c("1_Disc34_Coal5_noAK", "3_Full42_Coal5_noAK", "4_Full42_RegYr")) %>%
        mutate(across(where(is.double), ~round(., 4))), n = 40)

# ==============================================================================
# PART 2: PARTISAN NEUTRALITY (SO2/NOx) vs STATE CLIMATE DIVERGENCE (CO2) THROUGH 2020
# ==============================================================================
cat("\n================ PART 2: Partisan Neutrality (SO2/NOx) vs Divergence (CO2) ================\n")

# 2A. Group Totals & Indexed Reductions (1990=100) through 2019 & 2020
grp_splits <- list(
  "1_Discovery_40" = p90 %>% filter(!holdout_state),
  "2_HoldoutA_10"  = p90 %>% filter(holdout_state),
  "3_Full_50"      = p90,
  "4_Contig_48"    = p90 %>% filter(contiguous_48)
)

grp_means <- map_dfr(names(grp_splits), function(sn) {
  grp_splits[[sn]] %>%
    filter(Year %in% c(1990, 1995, 2000, 2005, 2010, 2016, 2019, 2020)) %>%
    group_by(cons_90_full, Year) %>%
    summarise(
      n_states = n_distinct(State),
      SO2_kmt = sum(Elec_SO2_mt_90, na.rm = TRUE) / 1000,
      NOx_kmt = sum(Elec_NOx_mt_90, na.rm = TRUE) / 1000,
      CO2_MMT = sum(Elec_CO2_mt_90, na.rm = TRUE) / 1e6,
      mean_SO2_CoalBTU = mean(SO2_per_CoalBTU[coal_ge5 & State != "AK"], na.rm = TRUE),
      mean_CO2_MWh     = mean(CO2_per_MWh, na.rm = TRUE),
      mean_CI_Gross    = mean(CarbonIntensity_Gross, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    group_by(cons_90_full) %>%
    mutate(
      sample = sn,
      SO2_idx90 = 100 * SO2_kmt / SO2_kmt[Year == 1990],
      NOx_idx90 = 100 * NOx_kmt / NOx_kmt[Year == 1990],
      CO2_idx90 = 100 * CO2_MMT / CO2_MMT[Year == 1990],
      SO2_pct_chg = SO2_idx90 - 100,
      NOx_pct_chg = NOx_idx90 - 100,
      CO2_pct_chg = CO2_idx90 - 100
    ) %>%
    ungroup()
})
write_csv(grp_means, file.path(out_dir, "kill_x1_04_group_reductions_SO2_NOx_CO2.csv"))
cat("\n--- Indexed Aggregate Emissions (1990=100): Conservative (1) vs Liberal (0) ---\n")
print(grp_means %>% filter(Year %in% c(1990, 2000, 2005, 2016, 2019, 2020)) %>%
        select(sample, cons_90_full, Year, n_states, SO2_idx90, NOx_idx90, CO2_idx90, mean_SO2_CoalBTU, mean_CO2_MWh) %>%
        mutate(across(where(is.double), ~round(., 2))), n = 55)

# 2B. Partisan Slope Tests (pol_90_z x decade) + TOST Equivalence Bounds!
tost_p <- function(est, se, df, delta) {
  # Two One-Sided Tests for H0: |beta| >= delta vs H1: |beta| < delta
  t_upper <- (est - delta) / se   # want < 0 (reject est >= delta)
  t_lower <- (est + delta) / se   # want > 0 (reject est <= -delta)
  p1 <- pt(t_upper, df = df, lower.tail = TRUE)
  p2 <- pt(t_lower, df = df, lower.tail = FALSE)
  max(p1, p2)
}

part_rows <- list()
windows <- list(
  "1990_2005" = 1990:2005,
  "1990_2016" = 1990:2016,
  "1990_2019" = 1990:2019,
  "1990_2020" = 1990:2020
)
sample_defs_p <- list(
  "1_Disc40_noAK_coal" = p90 %>% filter(!holdout_state, State != "AK"),
  "2_HoldoutA_10"      = p90 %>% filter(holdout_state),
  "3_HoldoutA_9_noHI"  = p90 %>% filter(holdout_state, State != "HI"),
  "4_Full50_noAK"      = p90 %>% filter(State != "AK"),
  "5_Contig48"         = p90 %>% filter(contiguous_48),
  "6_Coal42_noAK"      = p90_coal42
)

for (wn in names(windows)) {
  yrs <- windows[[wn]]
  for (sn in names(sample_defs_p)) {
    sub <- sample_defs_p[[sn]] %>% filter(Year %in% yrs) %>% mutate(t_dec = (Year - 1990) / 10)
    for (yv in c("log_SO2", "log_NOx", "log_SO2_CoalBTU", "log_NOx_CoalBTU", "log_Elec_CO2", "log_CO2_per_MWh", "log_CI_Gross")) {
      # For CoalBTU outcomes, require non-NA SO2_CoalBTU_90 and coal_ge5 in Full/Disc
      d_use <- if (grepl("CoalBTU", yv)) sub %>% filter(coal_ge5, !is.na(SO2_CoalBTU_90)) else sub %>% filter(!is.na(.data[[yv]]))
      if (length(unique(d_use$State)) < 6) next

      m_base <- feols(as.formula(paste0(yv, " ~ pol_90_z:t_dec | State + Year")), data = d_use, cluster = ~State)
      # Control for 1990 sulfur intensity (replace NA with 0 for non-coal states when all-state) & 1990 coal share
      d_ctrl <- d_use %>% mutate(S90_clean = replace_na(SO2_CoalBTU_90, 0))
      m_ctrl <- feols(as.formula(paste0(yv, " ~ pol_90_z:t_dec + S90_clean:t_dec + Coal_Elec_90:t_dec | State + Year")),
                      data = d_ctrl, cluster = ~State)
      has_reg <- length(unique(d_ctrl$CensusRegion)) >= 2 && length(unique(d_ctrl$State)) >= 15
      m_reg <- if (has_reg) feols(as.formula(paste0(yv, " ~ pol_90_z:t_dec + S90_clean:t_dec + Coal_Elec_90:t_dec | State + CensusRegion^Year")),
                                  data = d_ctrl, cluster = ~State) else NULL

      b_c <- coef(m_ctrl)["pol_90_z:t_dec"]; se_c <- se(m_ctrl)["pol_90_z:t_dec"]; p_c <- pvalue(m_ctrl)["pol_90_z:t_dec"]
      df_c <- length(unique(d_ctrl$State)) - 1
      ci90_lo <- b_c - qt(0.95, df_c) * se_c
      ci90_hi <- b_c + qt(0.95, df_c) * se_c

      part_rows[[length(part_rows) + 1]] <- tibble(
        window = wn, sample = sn, outcome = yv, n_states = length(unique(d_ctrl$State)),
        b_base = coef(m_base)["pol_90_z:t_dec"], p_base = pvalue(m_base)["pol_90_z:t_dec"],
        b_ctrl = b_c, se_ctrl = se_c, p_ctrl = p_c,
        ci90_lo = ci90_lo, ci90_hi = ci90_hi,
        tost_p_010 = tost_p(b_c, se_c, df_c, 0.10),
        tost_p_015 = tost_p(b_c, se_c, df_c, 0.15),
        tost_p_020 = tost_p(b_c, se_c, df_c, 0.20),
        b_reg = if (!is.null(m_reg)) coef(m_reg)["pol_90_z:t_dec"] else NA_real_,
        se_reg = if (!is.null(m_reg)) se(m_reg)["pol_90_z:t_dec"] else NA_real_,
        p_reg = if (!is.null(m_reg)) pvalue(m_reg)["pol_90_z:t_dec"] else NA_real_
      )
    }
  }
}
part_df <- bind_rows(part_rows)
write_csv(part_df, file.path(out_dir, "kill_x1_04_partisan_neutrality_tost.csv"))

cat("\n--- Partisan Slope (pol_90_z x decade, ctrl S90 & Coal90) + TOST Bounds (1990-2005 & 1990-2019 & 1990-2020) ---\n")
print(part_df %>%
        filter(window %in% c("1990_2005", "1990_2019", "1990_2020"),
               sample %in% c("2_HoldoutA_10", "5_Contig48", "6_Coal42_noAK")) %>%
        select(window, sample, outcome, n_states, b_base, b_ctrl, se_ctrl, p_ctrl, ci90_lo, ci90_hi, tost_p_015, tost_p_020, b_reg, p_reg) %>%
        mutate(across(where(is.double), ~round(., 4))), n = 65)

# 2C. Direct Difference-in-Reductions (Stacked Pollutant Triple-Diff: Elec CO2 vs SO2 and Elec CO2 vs NOx!)
# Tests formally whether partisan divergence in CO2 is significantly larger than in SO2 or NOx!
cat("\n--- Formal Difference-in-Reductions: Stacked Pollutant Triple-Diff (CO2 vs SO2 & CO2 vs NOx) ---\n")
stack_diff_rows <- list()
for (wn in c("1990_2005", "1990_2016", "1990_2019", "1990_2020")) {
  yrs <- windows[[wn]]
  for (sn in c("1_Disc40", "2_HoldoutA10", "3_Contig48", "4_Full50", "5_Coal42")) {
    d_base <- switch(sn,
      "1_Disc40"     = p90 %>% filter(!holdout_state, Year %in% yrs),
      "2_HoldoutA10" = p90 %>% filter(holdout_state, Year %in% yrs),
      "3_Contig48"   = p90 %>% filter(contiguous_48, Year %in% yrs),
      "4_Full50"     = p90 %>% filter(Year %in% yrs),
      "5_Coal42"     = p90_coal42 %>% filter(Year %in% yrs)
    ) %>% mutate(t_dec = (Year - 1990) / 10, S90_clean = replace_na(SO2_CoalBTU_90, 0))

    for (comp_pol in c("SO2", "NOx", "SO2_CoalBTU")) {
      if (comp_pol == "SO2_CoalBTU" && !(sn %in% c("5_Coal42"))) next
      y_fed <- switch(comp_pol, "SO2" = "log_SO2", "NOx" = "log_NOx", "SO2_CoalBTU" = "log_SO2_CoalBTU")
      st_long <- bind_rows(
        d_base %>% transmute(State, Year, t_dec, pol_90_z, S90_clean, Coal_Elec_90, is_CO2 = 0L, y = .data[[y_fed]]),
        d_base %>% transmute(State, Year, t_dec, pol_90_z, S90_clean, Coal_Elec_90, is_CO2 = 1L, y = log_Elec_CO2)
      ) %>% filter(!is.na(y))
      # State^Pollutant FE + Year^Pollutant FE + pollutant-specific S90/Coal90 trends!
      m_raw  <- feols(y ~ is_CO2:pol_90_z:t_dec + pol_90_z:t_dec | State^is_CO2 + Year^is_CO2, data = st_long, cluster = ~State)
      m_ctrl <- feols(y ~ is_CO2:pol_90_z:t_dec + pol_90_z:t_dec + is_CO2:S90_clean:t_dec + S90_clean:t_dec +
                        is_CO2:Coal_Elec_90:t_dec + Coal_Elec_90:t_dec | State^is_CO2 + Year^is_CO2, data = st_long, cluster = ~State)
      stack_diff_rows[[length(stack_diff_rows) + 1]] <- tibble(
        window = wn, sample = sn, comparison = paste0("ElecCO2_minus_", comp_pol),
        b_diff_raw = coef(m_raw)["is_CO2:pol_90_z:t_dec"], se_raw = se(m_raw)["is_CO2:pol_90_z:t_dec"], p_raw = pvalue(m_raw)["is_CO2:pol_90_z:t_dec"],
        b_diff_ctrl = coef(m_ctrl)["is_CO2:pol_90_z:t_dec"], se_ctrl = se(m_ctrl)["is_CO2:pol_90_z:t_dec"], p_ctrl = pvalue(m_ctrl)["is_CO2:pol_90_z:t_dec"],
        b_fed_ctrl  = coef(m_ctrl)["pol_90_z:t_dec"], p_fed_ctrl = pvalue(m_ctrl)["pol_90_z:t_dec"]
      )
    }
  }
}
stack_diff_df <- bind_rows(stack_diff_rows)
write_csv(stack_diff_df, file.path(out_dir, "kill_x1_04_stacked_diff_CO2_vs_SO2_NOx.csv"))
print(stack_diff_df %>% filter(window %in% c("1990_2005", "1990_2019", "1990_2020")) %>%
        mutate(across(where(is.double), ~round(., 4))), n = 45)

# 2D. 107 Contiguous Border Pairs Test (1990-2005, 1990-2016, 1990-2019, 1990-2020)
bdr_caa_rows <- list()
for (wn in names(windows)) {
  yrs <- windows[[wn]]
  sub_b <- b_all107 %>% filter(Year %in% yrs) %>% mutate(d_S90_clean = replace_na(d_S90, 0))
  for (yv in c("d_log_SO2", "d_log_NOx", "d_log_Elec_CO2", "d_log_CO2_MWh", "d_log_CI_Gross")) {
    m1 <- feols(as.formula(paste0(yv, " ~ d_pol90:t_dec + d_S90_clean:t_dec + d_C90:t_dec | PairID")), data = sub_b, cluster = ~State1 + State2)
    bdr_caa_rows[[length(bdr_caa_rows) + 1]] <- tibble(
      window = wn, pair_set = "All_107", outcome = yv,
      b_pol = coef(m1)[grep("d_pol90", names(coef(m1)))][1],
      se_pol = se(m1)[grep("d_pol90", names(coef(m1)))][1],
      p_pol = pvalue(m1)[grep("d_pol90", names(coef(m1)))][1],
      b_S90 = coef(m1)[grep("d_S90_clean", names(coef(m1)))][1],
      se_S90 = se(m1)[grep("d_S90_clean", names(coef(m1)))][1],
      p_S90 = pvalue(m1)[grep("d_S90_clean", names(coef(m1)))][1],
      n_pairs = length(unique(sub_b$PairID))
    )
  }
  # Coal>=5% pairs for d_log_SO2_CoalBTU
  sub_c <- b_coal_diff %>% filter(Year %in% yrs)
  m2 <- feols(log_SO2_CoalBTU ~ d_pol90:t_dec + d_S90:t_dec + d_C90:t_dec | PairID, data = sub_c, cluster = ~State1 + State2)
  bdr_caa_rows[[length(bdr_caa_rows) + 1]] <- tibble(
    window = wn, pair_set = paste0("Coal_", length(unique(sub_c$PairID))), outcome = "d_log_SO2_CoalBTU",
    b_pol = coef(m2)[grep("d_pol90", names(coef(m2)))][1],
    se_pol = se(m2)[grep("d_pol90", names(coef(m2)))][1],
    p_pol = pvalue(m2)[grep("d_pol90", names(coef(m2)))][1],
    b_S90 = coef(m2)[grep("d_S90", names(coef(m2)))][1],
    se_S90 = se(m2)[grep("d_S90", names(coef(m2)))][1],
    p_S90 = pvalue(m2)[grep("d_S90", names(coef(m2)))][1],
    n_pairs = length(unique(sub_c$PairID))
  )
}
bdr_caa_df <- bind_rows(bdr_caa_rows)
write_csv(bdr_caa_df, file.path(out_dir, "kill_x1_04_borderpairs_107_SO2_vs_CO2.csv"))
cat("\n--- 107 Border Pairs: Title IV Sulfur Effect (b_S90) vs Partisan Divergence (b_pol) ---\n")
print(bdr_caa_df %>% filter(window %in% c("1990_2005", "1990_2019", "1990_2020")) %>%
        mutate(across(where(is.double), ~round(., 4))), n = 25)

# ==============================================================================
# PART 3: HOSTILE ATTACK - PRB WESTERN COAL / STAGGERS RAIL ACT (1980) CONFOUND!
# ==============================================================================
cat("\n================ PART 3: HOSTILE ATTACK - PRB Rail Deregulation vs Exact 1995/2000 Cliffs ================\n")

# 3A. Single-Year First Differences (Delta_t log_SO2_CoalBTU, Delta_t log_SO2, Delta_t log_NOx_CoalBTU) on SO2_CoalBTU_90!
# If PRB rail deregulation drove a smooth secular trend, 1995 shouldn't stand out from 1991-1994!
p90_fd <- p90_coal42 %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    d1_log_SO2_Coal = log_SO2_CoalBTU - lag(log_SO2_CoalBTU, 1),
    d1_log_SO2      = log_SO2 - lag(log_SO2, 1),
    d1_log_NOx_Coal = log_NOx_CoalBTU - lag(log_NOx_CoalBTU, 1)
  ) %>%
  ungroup()

fd_rows <- list()
for (yr in 1991:2005) {
  for (grp_name in c("All_42", "Conservative", "Liberal", "HoldoutA_8")) {
    sub <- switch(grp_name,
      "All_42"       = p90_fd %>% filter(Year == yr),
      "Conservative" = p90_fd %>% filter(Year == yr, cons_90_full == 1),
      "Liberal"      = p90_fd %>% filter(Year == yr, cons_90_full == 0),
      "HoldoutA_8"   = p90_fd %>% filter(Year == yr, holdout_state)
    )
    for (yv in c("d1_log_SO2_Coal", "d1_log_SO2", "d1_log_NOx_Coal")) {
      sub_y <- sub %>% filter(!is.na(.data[[yv]]))
      if (nrow(sub_y) < 5) next
      m <- feols(as.formula(paste0(yv, " ~ SO2_CoalBTU_90")), data = sub_y, vcov = "HC1")
      fd_rows[[length(fd_rows) + 1]] <- tibble(
        group = grp_name, outcome = yv, Year = yr,
        beta = coef(m)["SO2_CoalBTU_90"], se = se(m)["SO2_CoalBTU_90"], p = pvalue(m)["SO2_CoalBTU_90"],
        mean_y = mean(sub_y[[yv]]), n = nrow(sub_y)
      )
    }
  }
}
fd_df <- bind_rows(fd_rows)
write_csv(fd_df, file.path(out_dir, "kill_x1_04_hostile_PRB_annual_jumps.csv"))

cat("\n--- Single-Year Jump Regressions: Delta_t log_SO2_CoalBTU ~ SO2_CoalBTU_90 (1991-2004) ---\n")
print(fd_df %>% filter(outcome == "d1_log_SO2_Coal", Year <= 2004) %>%
        select(group, Year, beta, p) %>%
        pivot_wider(names_from = group, values_from = c(beta, p)) %>%
        select(Year, beta_All_42, p_All_42, beta_Conservative, p_Conservative, beta_Liberal, p_Liberal, beta_HoldoutA_8) %>%
        mutate(across(where(is.double), ~round(., 4))), n = 20)

# 3B. Formal Interrupted Time Series (ITS) Controlling for Linear PRB Secular Trend!
# log_SO2_CoalBTU ~ SO2_CoalBTU_90:t_yr + SO2_CoalBTU_90:post95 + SO2_CoalBTU_90:post00 | State + Year
# Plus Placebo step at 1993! Plus Separate Region check (Northeast+South far from Wyoming PRB vs Midwest/West)!
p90_its <- p90_coal42 %>%
  filter(Year <= 2005) %>%
  mutate(
    post93 = as.integer(Year >= 1993),
    post95 = as.integer(Year >= 1995),
    post00 = as.integer(Year >= 2000),
    post01 = as.integer(Year >= 2001),
    far_from_PRB = CensusRegion %in% c("Northeast", "South")
  )

its_specs <- list(
  list(name = "1_All42_ITS_LinearTrend_TWFE",   df = p90_its, fe = "State + Year"),
  list(name = "2_All42_ITS_LinearTrend_RegYr",  df = p90_its, fe = "State + CensusRegion^Year"),
  list(name = "3_Conservative_ITS_LinearTrend", df = p90_its %>% filter(cons_90_full == 1), fe = "State + Year"),
  list(name = "4_Liberal_ITS_LinearTrend",      df = p90_its %>% filter(cons_90_full == 0), fe = "State + Year"),
  list(name = "5_FarFromPRB_NE_South_ITS",      df = p90_its %>% filter(far_from_PRB), fe = "State + Year"),
  list(name = "6_NearPRB_MW_West_ITS",          df = p90_its %>% filter(!far_from_PRB), fe = "State + Year"),
  list(name = "7_HoldoutA8_ITS_LinearTrend",    df = p90_its %>% filter(holdout_state), fe = "State + Year")
)

its_rows <- map_dfr(its_specs, function(sp) {
  m_main <- feols(as.formula(paste0("log_SO2_CoalBTU ~ SO2_CoalBTU_90:t_yr + SO2_CoalBTU_90:post95 + SO2_CoalBTU_90:post00 | ", sp$fe)),
                  data = sp$df, cluster = ~State)
  m_plac <- feols(as.formula(paste0("log_SO2_CoalBTU ~ SO2_CoalBTU_90:t_yr + SO2_CoalBTU_90:post93 + SO2_CoalBTU_90:post95 + SO2_CoalBTU_90:post00 | ", sp$fe)),
                  data = sp$df, cluster = ~State)
  # Pre-trend 1990-1994 only slope!
  m_pre  <- feols(as.formula(paste0("log_SO2_CoalBTU ~ SO2_CoalBTU_90:t_yr | ", sp$fe)),
                  data = sp$df %>% filter(Year <= 1994), cluster = ~State)
  tibble(
    spec = sp$name, n_states = length(unique(sp$df$State)),
    b_pre90_94_yr  = coef(m_pre)["SO2_CoalBTU_90:t_yr"],    p_pre90_94  = pvalue(m_pre)["SO2_CoalBTU_90:t_yr"],
    b_linear_yr    = coef(m_main)["SO2_CoalBTU_90:t_yr"],   p_linear_yr = pvalue(m_main)["SO2_CoalBTU_90:t_yr"],
    b_jump95       = coef(m_main)["SO2_CoalBTU_90:post95"], se_jump95 = se(m_main)["SO2_CoalBTU_90:post95"], p_jump95 = pvalue(m_main)["SO2_CoalBTU_90:post95"],
    b_jump00       = coef(m_main)["SO2_CoalBTU_90:post00"], se_jump00 = se(m_main)["SO2_CoalBTU_90:post00"], p_jump00 = pvalue(m_main)["SO2_CoalBTU_90:post00"],
    b_placebo93    = coef(m_plac)["SO2_CoalBTU_90:post93"], p_placebo93 = pvalue(m_plac)["SO2_CoalBTU_90:post93"],
    b_jump95_wPlac = coef(m_plac)["SO2_CoalBTU_90:post95"], p_jump95_wPlac = pvalue(m_plac)["SO2_CoalBTU_90:post95"]
  )
})
write_csv(its_rows, file.path(out_dir, "kill_x1_04_hostile_PRB_ITS_cliffs.csv"))
cat("\n--- Formal ITS Controlling for Linear PRB Trend + Placebo 1993 Cliff + Far-from-PRB Check ---\n")
print(its_rows %>% mutate(across(where(is.double), ~round(., 4))), n = 15)

# ==============================================================================
# PART 4: LOSO, LORO, B=500 RI, & sensemakr FOR TARGET 2 CORE RESULTS
# ==============================================================================
cat("\n================ PART 4: Target 2 LOSO, LORO, B=500 RI, & sensemakr ================\n")
B <- 500
coal42_states <- sort(unique(p90_coal42$State))
c48_states    <- sort(unique(p90$State[p90$contiguous_48]))

# Target 2 robustness targets:
# 1. Exact 1995 Phase I Cliff (ITS jump95 controlling for linear PRB trend, All 42 coal states)
# 2. Exact 1995 Phase I Cliff in Conservative coal states
# 3. Exact 2000 Phase II Cliff in Liberal coal states
# 4. Stacked Pollutant Triple-Diff: CO2 minus SO2 partisan divergence (1990-2019, Contig 48, ctrl S90 & Coal90)
# 5. Stacked Pollutant Triple-Diff: CO2 minus NOx partisan divergence (1990-2019, Contig 48, ctrl S90 & Coal90)
# 6. Partisan Divergence on Elec CO2 (1990-2019, Contig 48, ctrl S90 & Coal90)
# 7. Partisan Neutrality on SO2 (1990-2019, Contig 48, ctrl S90 & Coal90)

run_t2_rob <- function(label, df_use, fml_str, term_name, perm_var, unit_col = "State", is_stacked = FALSE) {
  fml <- as.formula(fml_str)
  sts <- sort(unique(df_use[[unit_col]]))
  m0 <- feols(fml, data = df_use, cluster = as.formula(paste0("~", unit_col)))
  b0 <- coef(m0)[term_name]; se0 <- se(m0)[term_name]; p0 <- pvalue(m0)[term_name]

  loso_v <- map_dfr(sts, function(st) {
    m <- feols(fml, data = df_use %>% filter(.data[[unit_col]] != st), cluster = as.formula(paste0("~", unit_col)))
    tibble(st = st, b = coef(m)[term_name], p = pvalue(m)[term_name])
  })
  loro_v <- map_dfr(regions, function(rg) {
    sub_r <- df_use %>% filter(CensusRegion != rg)
    if (length(unique(sub_r[[unit_col]])) < 8) return(tibble(rg = rg, b = NA_real_, p = NA_real_))
    m <- feols(fml, data = sub_r, cluster = as.formula(paste0("~", unit_col)))
    tibble(rg = rg, b = coef(m)[term_name], p = pvalue(m)[term_name])
  })

  # State-level permutation RI (B=500)
  st_vals <- df_use %>% distinct(.data[[unit_col]], .data[[perm_var]])
  ri_bs <- numeric(B)
  for (b in seq_len(B)) {
    perm_map <- setNames(sample(st_vals[[perm_var]]), st_vals[[unit_col]])
    df_p <- df_use
    df_p[[perm_var]] <- unname(perm_map[df_p[[unit_col]]])
    ri_bs[b] <- coef(feols(fml, data = df_p, warn = FALSE, notes = FALSE))[term_name]
  }
  ri_p <- (1 + sum(abs(ri_bs) >= abs(b0))) / (B + 1)

  tibble(
    target = label, term = term_name, n_states = length(sts),
    beta = b0, se = se0, p = p0,
    loso_min_b = min(loso_v$b), loso_max_b = max(loso_v$b),
    loso_pct_p05 = 100 * mean(loso_v$p < 0.05), loso_worst = loso_v$st[which.max(loso_v$p)], loso_max_p = max(loso_v$p),
    loro_min_b = min(loro_v$b, na.rm = TRUE), loro_max_b = max(loro_v$b, na.rm = TRUE),
    loro_pct_p05 = 100 * mean(loro_v$p < 0.05, na.rm = TRUE),
    loro_worst = loro_v$rg[which.max(loro_v$p)], loro_max_p = max(loro_v$p, na.rm = TRUE),
    ri_p_500 = ri_p
  )
}

# Prepare datasets for Target 2 robustness
d_c48_19 <- p90 %>% filter(contiguous_48, Year <= 2019) %>% mutate(t_dec = (Year - 1990)/10, S90_clean = replace_na(SO2_CoalBTU_90, 0))
st_co2_so2 <- bind_rows(
  d_c48_19 %>% transmute(State, CensusRegion, Year, t_dec, pol_90_z, S90_clean, Coal_Elec_90, is_CO2 = 0L, y = log_SO2),
  d_c48_19 %>% transmute(State, CensusRegion, Year, t_dec, pol_90_z, S90_clean, Coal_Elec_90, is_CO2 = 1L, y = log_Elec_CO2)
)
st_co2_nox <- bind_rows(
  d_c48_19 %>% transmute(State, CensusRegion, Year, t_dec, pol_90_z, S90_clean, Coal_Elec_90, is_CO2 = 0L, y = log_NOx),
  d_c48_19 %>% transmute(State, CensusRegion, Year, t_dec, pol_90_z, S90_clean, Coal_Elec_90, is_CO2 = 1L, y = log_Elec_CO2)
)

t2_rob <- bind_rows(
  run_t2_rob("T2_ITS_Jump95_All42",          p90_its,                                "log_SO2_CoalBTU ~ SO2_CoalBTU_90:t_yr + SO2_CoalBTU_90:post95 + SO2_CoalBTU_90:post00 | State + Year", "SO2_CoalBTU_90:post95", "SO2_CoalBTU_90"),
  run_t2_rob("T2_ITS_Jump95_Conservative",   p90_its %>% filter(cons_90_full == 1),  "log_SO2_CoalBTU ~ SO2_CoalBTU_90:t_yr + SO2_CoalBTU_90:post95 + SO2_CoalBTU_90:post00 | State + Year", "SO2_CoalBTU_90:post95", "SO2_CoalBTU_90"),
  run_t2_rob("T2_ITS_Jump00_Liberal",        p90_its %>% filter(cons_90_full == 0),  "log_SO2_CoalBTU ~ SO2_CoalBTU_90:t_yr + SO2_CoalBTU_90:post95 + SO2_CoalBTU_90:post00 | State + Year", "SO2_CoalBTU_90:post00", "SO2_CoalBTU_90"),
  run_t2_rob("T2_DiffRed_CO2_minus_SO2_C48", st_co2_so2, "y ~ is_CO2:pol_90_z:t_dec + pol_90_z:t_dec + is_CO2:S90_clean:t_dec + S90_clean:t_dec + is_CO2:Coal_Elec_90:t_dec + Coal_Elec_90:t_dec | State^is_CO2 + Year^is_CO2", "is_CO2:pol_90_z:t_dec", "pol_90_z"),
  run_t2_rob("T2_DiffRed_CO2_minus_NOx_C48", st_co2_nox, "y ~ is_CO2:pol_90_z:t_dec + pol_90_z:t_dec + is_CO2:S90_clean:t_dec + S90_clean:t_dec + is_CO2:Coal_Elec_90:t_dec + Coal_Elec_90:t_dec | State^is_CO2 + Year^is_CO2", "is_CO2:pol_90_z:t_dec", "pol_90_z"),
  run_t2_rob("T2_ElecCO2_Partisan_C48_19",   d_c48_19,   "log_Elec_CO2 ~ pol_90_z:t_dec + S90_clean:t_dec + Coal_Elec_90:t_dec | State + Year", "pol_90_z:t_dec", "pol_90_z"),
  run_t2_rob("T2_SO2_Partisan_C48_19",       d_c48_19,   "log_SO2 ~ pol_90_z:t_dec + S90_clean:t_dec + Coal_Elec_90:t_dec | State + Year", "pol_90_z:t_dec", "pol_90_z")
)

# Add sensemakr on long-difference equivalents (1990->1995/2000 for cliffs; 1990->2019 for CO2-SO2 gap)
ld_90_19 <- p90 %>%
  filter(contiguous_48, Year %in% c(1990, 1994, 1995, 2001, 2019)) %>%
  select(State, CensusRegion, pol_90_z, SO2_CoalBTU_90, Coal_Elec_90, coal_ge5, Year,
         log_SO2, log_NOx, log_Elec_CO2, log_SO2_CoalBTU) %>%
  pivot_wider(names_from = Year, values_from = c(log_SO2, log_NOx, log_Elec_CO2, log_SO2_CoalBTU)) %>%
  mutate(
    S90_clean = replace_na(SO2_CoalBTU_90, 0),
    d_jump_94_95   = log_SO2_CoalBTU_1995 - log_SO2_CoalBTU_1994,
    d_CO2_minus_SO2_90_19 = (log_Elec_CO2_2019 - log_Elec_CO2_1990) - (log_SO2_2019 - log_SO2_1990),
    d_CO2_minus_NOx_90_19 = (log_Elec_CO2_2019 - log_Elec_CO2_1990) - (log_NOx_2019 - log_NOx_1990),
    d_ElecCO2_90_19 = log_Elec_CO2_2019 - log_Elec_CO2_1990
  )

sm_jump95 <- sensemakr(lm(d_jump_94_95 ~ SO2_CoalBTU_90 + Coal_Elec_90 + pol_90_z, data = ld_90_19 %>% filter(coal_ge5)),
                       treatment = "SO2_CoalBTU_90", benchmark_covariates = "Coal_Elec_90", kd = 1)
sm_co2_so2 <- sensemakr(lm(d_CO2_minus_SO2_90_19 ~ pol_90_z + S90_clean + Coal_Elec_90, data = ld_90_19),
                        treatment = "pol_90_z", benchmark_covariates = "Coal_Elec_90", kd = 1)
sm_co2_nox <- sensemakr(lm(d_CO2_minus_NOx_90_19 ~ pol_90_z + S90_clean + Coal_Elec_90, data = ld_90_19),
                        treatment = "pol_90_z", benchmark_covariates = "Coal_Elec_90", kd = 1)
sm_co2     <- sensemakr(lm(d_ElecCO2_90_19 ~ pol_90_z + S90_clean + Coal_Elec_90, data = ld_90_19),
                        treatment = "pol_90_z", benchmark_covariates = "Coal_Elec_90", kd = 1)

sm_t2_df <- tibble(
  longdiff_test = c("LD_Jump94_95_SO2CoalBTU", "LD_CO2_minus_SO2_90_19", "LD_CO2_minus_NOx_90_19", "LD_ElecCO2_90_19"),
  beta = c(sm_jump95$sensitivity_stats$estimate, sm_co2_so2$sensitivity_stats$estimate, sm_co2_nox$sensitivity_stats$estimate, sm_co2$sensitivity_stats$estimate),
  se   = c(sm_jump95$sensitivity_stats$se, sm_co2_so2$sensitivity_stats$se, sm_co2_nox$sensitivity_stats$se, sm_co2$sensitivity_stats$se),
  t    = c(sm_jump95$sensitivity_stats$t_statistic, sm_co2_so2$sensitivity_stats$t_statistic, sm_co2_nox$sensitivity_stats$t_statistic, sm_co2$sensitivity_stats$t_statistic),
  partial_r2 = c(sm_jump95$sensitivity_stats$r2yd.x, sm_co2_so2$sensitivity_stats$r2yd.x, sm_co2_nox$sensitivity_stats$r2yd.x, sm_co2$sensitivity_stats$r2yd.x),
  rv_q1      = c(sm_jump95$sensitivity_stats$rv_q, sm_co2_so2$sensitivity_stats$rv_q, sm_co2_nox$sensitivity_stats$rv_q, sm_co2$sensitivity_stats$rv_q),
  rv_q1_a05  = c(sm_jump95$sensitivity_stats$rv_qa, sm_co2_so2$sensitivity_stats$rv_qa, sm_co2_nox$sensitivity_stats$rv_qa, sm_co2$sensitivity_stats$rv_qa)
)

write_csv(t2_rob, file.path(out_dir, "kill_x1_04_target2_loso_loro_ri.csv"))
write_csv(sm_t2_df, file.path(out_dir, "kill_x1_04_target2_sensemakr.csv"))

print(t2_rob %>% mutate(across(where(is.double), ~round(., 4))), n = 15)
cat("\n--- Target 2 Long-Difference sensemakr ---\n")
print(sm_t2_df %>% mutate(across(where(is.double), ~round(., 4))))
