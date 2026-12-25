#!/usr/bin/env Rscript
# Kill-Tester X1 - Step 2: Target 1 (X1a) Parts 1 & 2
# 1. 50-Year Carbon Realignment & 2x2 Shift-Share Decomposition (1970 -> 2000 -> 2019/2020)
#    across Discovery 40, Holdout A (10st & 9st excl HI), Full 50, Contiguous 48, Region FE, 107 Border Pairs,
#    with 50/50 LOSO, 4/4 LORO, and B=500 Permutation RI.
# 2. 1973 OPEC Oil-Shock Event Study (Oil_Elec_70 x Year, ref = 1972) through 2020
#    across Discovery 40, Holdout A (10st & 9st excl HI), Full 50, Contig 48, Region x Year, 107 Border Pairs (PairID^Year),
#    with yearly pre-trends (1970-1985), 50-year eras through 2017-2020, LOSO, LORO, and B=500 RI.

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 160)
set.seed(20261225)

work_root <- getwd()
data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
out_dir   <- file.path(work_root, "awh/outputs")
cache_dir <- file.path(work_root, "awh/data_cache")

panel   <- readRDS(file.path(cache_dir, "kill_x1_panel_50st_1970_2020.rds"))
borders <- read_csv(file.path(data_root, "state_borders.csv"), show_col_types = FALSE)
stopifnot(nrow(panel) == 2550, nrow(borders) == 107)

all_states  <- sort(unique(panel$State))
disc_states <- sort(unique(panel$State[!panel$holdout_state]))
hold_states <- sort(unique(panel$State[panel$holdout_state]))
c48_states  <- sort(unique(panel$State[panel$contiguous_48]))
regions     <- sort(unique(panel$CensusRegion))

# Attach 1970 and 1990 baselines
base70 <- panel %>%
  filter(Year == 1970) %>%
  select(State,
         pol_70 = policy_updated, cult_70 = mass_cult_con_est, econ_70 = mass_econ_con_est,
         CI_70 = CarbonIntensity_Gross, Coal_Elec_70 = Coal_Share_Elec,
         Oil_Elec_70 = Oil_Share_Elec, Gas_Elec_70 = Gas_Share_Elec,
         Nuc_Elec_70 = Nuc_Share_Elec, PR_70 = log_PR_ESTCD)

base90 <- panel %>%
  filter(Year == 1990) %>%
  select(State,
         pol_90 = policy_updated, cult_90 = mass_cult_con_est, econ_90 = mass_econ_con_est,
         CI_90 = CarbonIntensity_Gross, Coal_Elec_90 = Coal_Share_Elec,
         Oil_Elec_90 = Oil_Share_Elec, Gas_Elec_90 = Gas_Share_Elec,
         Nuc_Elec_90 = Nuc_Share_Elec, PR_90 = log_PR_ESTCD)

p <- panel %>%
  left_join(base70, by = "State") %>%
  left_join(base90, by = "State")

# ==============================================================================
# PART 1: 50-YEAR REALIGNMENT & 2x2 SHIFT-SHARE DECOMPOSITION (1970-2020)
# ==============================================================================
cat("\n================ PART 1: 50-Year Carbon Realignment & 2x2 Shift-Share ================\n")

resid_cor <- function(x, y, grp) {
  ok <- !is.na(x) & !is.na(y)
  if (sum(ok) < 8) return(NA_real_)
  rx <- resid(lm(x[ok] ~ factor(grp[ok])))
  ry <- resid(lm(y[ok] ~ factor(grp[ok])))
  if (sd(rx) == 0 || sd(ry) == 0) return(NA_real_)
  cor(rx, ry)
}

compute_decomp_for_sample <- function(df_sub, sample_label, bdr_sub = NULL) {
  ideols <- tribble(
    ~xvar,               ~x70,
    "mass_cult_con_est", "cult_70",
    "policy_updated",    "pol_70"
  )
  outcomes <- tribble(
    ~yvar,                   ~y70,           ~y90,
    "CarbonIntensity_Gross", "CI_70",        "CI_90",
    "Coal_Share_Elec",       "Coal_Elec_70", "Coal_Elec_90",
    "Oil_Share_Elec",        "Oil_Elec_70",  "Oil_Elec_90",
    "Nuc_Share_Elec",        "Nuc_Elec_70",  "Nuc_Elec_90",
    "log_PR_ESTCD",          "PR_70",        "PR_90"
  )
  rows <- list()
  for (yr in 1970:2020) {
    sub <- df_sub %>% filter(Year == yr)
    if (!is.null(bdr_sub)) {
      b_sub <- bdr_sub %>%
        inner_join(sub, by = c("State1" = "State")) %>%
        inner_join(sub, by = c("State2" = "State"), suffix = c("_1", "_2"))
    }
    for (i in seq_len(nrow(ideols))) {
      xv <- ideols$xvar[i]; x70 <- ideols$x70[i]
      if (all(is.na(sub[[xv]]))) next
      for (j in seq_len(nrow(outcomes))) {
        yv <- outcomes$yvar[j]; y70 <- outcomes$y70[j]; y90 <- outcomes$y90[j]
        if (is.null(bdr_sub)) {
          r_act   <- cor(sub[[xv]],  sub[[yv]],  use = "complete.obs")
          r_infra <- cor(sub[[x70]], sub[[yv]],  use = "complete.obs")
          r_pol70 <- cor(sub[[xv]],  sub[[y70]], use = "complete.obs")
          r_pol90 <- cor(sub[[xv]],  sub[[y90]], use = "complete.obs")
          r_reg_act   <- if (length(unique(sub$CensusRegion)) >= 2 && nrow(sub) >= 15) resid_cor(sub[[xv]], sub[[yv]], sub$CensusRegion) else NA_real_
          r_reg_infra <- if (length(unique(sub$CensusRegion)) >= 2 && nrow(sub) >= 15) resid_cor(sub[[x70]], sub[[yv]], sub$CensusRegion) else NA_real_
          r_reg_pol70 <- if (length(unique(sub$CensusRegion)) >= 2 && nrow(sub) >= 15) resid_cor(sub[[xv]], sub[[y70]], sub$CensusRegion) else NA_real_
          n_u <- sum(!is.na(sub[[xv]]) & !is.na(sub[[yv]]))
        } else {
          dx_act <- b_sub[[paste0(xv, "_1")]]  - b_sub[[paste0(xv, "_2")]]
          dx_70  <- b_sub[[paste0(x70, "_1")]] - b_sub[[paste0(x70, "_2")]]
          dy_act <- b_sub[[paste0(yv, "_1")]]  - b_sub[[paste0(yv, "_2")]]
          dy_70  <- b_sub[[paste0(y70, "_1")]] - b_sub[[paste0(y70, "_2")]]
          dy_90  <- b_sub[[paste0(y90, "_1")]] - b_sub[[paste0(y90, "_2")]]
          r_act   <- cor(dx_act, dy_act, use = "complete.obs")
          r_infra <- cor(dx_70,  dy_act, use = "complete.obs")
          r_pol70 <- cor(dx_act, dy_70,  use = "complete.obs")
          r_pol90 <- cor(dx_act, dy_90,  use = "complete.obs")
          r_reg_act <- r_reg_infra <- r_reg_pol70 <- NA_real_
          n_u <- sum(!is.na(dx_act) & !is.na(dy_act))
        }
        rows[[length(rows) + 1]] <- tibble(
          sample = sample_label, Year = yr, ideol = xv, outcome = yv, n = n_u,
          r_actual = r_act, r_infra_only = r_infra, r_pol_on_70 = r_pol70, r_pol_on_90 = r_pol90,
          diff_infra_minus_pol70 = r_infra - r_pol70,
          r_reg_actual = r_reg_act, r_reg_infra = r_reg_infra, r_reg_pol70 = r_reg_pol70
        )
      }
    }
  }
  bind_rows(rows)
}

decomp_all <- bind_rows(
  compute_decomp_for_sample(p %>% filter(!holdout_state), "1_Discovery_40"),
  compute_decomp_for_sample(p %>% filter(holdout_state),  "2_HoldoutA_10"),
  compute_decomp_for_sample(p %>% filter(holdout_state, State != "HI"), "3_HoldoutA_9_noHI"),
  compute_decomp_for_sample(p, "4_Full_50"),
  compute_decomp_for_sample(p %>% filter(contiguous_48), "5_Contig_48"),
  compute_decomp_for_sample(p, "6_BorderPairs_107", bdr_sub = borders)
)
write_csv(decomp_all, file.path(out_dir, "kill_x1_02_realignment_2x2_decomp.csv"))

cat("\n--- 50-Year Carbon Realignment: r(mass_cult_con_est, CI_Gross) & 2x2 Shift-Share ---\n")
print(decomp_all %>%
        filter(ideol == "mass_cult_con_est", outcome == "CarbonIntensity_Gross",
               Year %in% c(1970, 1973, 1980, 1990, 2000, 2010, 2016, 2019)) %>%
        select(sample, Year, n, r_actual, r_infra_only, r_pol_on_70, r_pol_on_90, diff_infra_minus_pol70, r_reg_actual) %>%
        mutate(across(where(is.double), ~round(., 3))), n = 60)

cat("\n--- 50-Year Carbon Realignment: r(policy_updated, CI_Gross) through 2020 ---\n")
print(decomp_all %>%
        filter(ideol == "policy_updated", outcome == "CarbonIntensity_Gross",
               Year %in% c(1970, 1980, 1990, 2000, 2010, 2016, 2019, 2020)) %>%
        select(sample, Year, n, r_actual, r_infra_only, r_pol_on_70, r_pol_on_90, diff_infra_minus_pol70) %>%
        mutate(across(where(is.double), ~round(., 3))), n = 60)

# LOSO (50/50), LORO (4/4), and B=500 Permutation RI on 2x2 Shift-Share (Full 50 & Contig 48, 1970->2000 and 1970->2019)
cat("\n--- 50/50 LOSO, 4/4 LORO, and B=500 RI for 2x2 Shift-Share ---\n")
ss_wide <- p %>%
  filter(Year %in% c(1970, 2000, 2019, 2020)) %>%
  select(State, CensusRegion, contiguous_48, holdout_state, Year,
         CI = CarbonIntensity_Gross, Coal = Coal_Share_Elec, PR = log_PR_ESTCD,
         cult = mass_cult_con_est, pol = policy_updated) %>%
  pivot_wider(names_from = Year, values_from = c(CI, Coal, PR, cult, pol))

eval_ss_metrics <- function(df) {
  tibble(
    r_cult70_CI70 = cor(df$cult_1970, df$CI_1970, use = "complete.obs"),
    r_cult00_CI00 = cor(df$cult_2000, df$CI_2000, use = "complete.obs"),
    r_cult19_CI19 = cor(df$cult_2019, df$CI_2019, use = "complete.obs"),
    r_infra_00    = cor(df$cult_1970, df$CI_2000, use = "complete.obs"),
    r_pol70_00    = cor(df$cult_2000, df$CI_1970, use = "complete.obs"),
    r_infra_19    = cor(df$cult_1970, df$CI_2019, use = "complete.obs"),
    r_pol70_19    = cor(df$cult_2019, df$CI_1970, use = "complete.obs"),
    d_act_70_00   = r_cult00_CI00 - r_cult70_CI70,
    d_act_70_19   = r_cult19_CI19 - r_cult70_CI70,
    gap_infra_pol_00 = r_infra_00 - r_pol70_00,
    gap_infra_pol_19 = r_infra_19 - r_pol70_19,
    r_pol70_CI70  = cor(df$pol_1970, df$CI_1970, use = "complete.obs"),
    r_pol20_CI20  = cor(df$pol_2020, df$CI_2020, use = "complete.obs"),
    r_pinfra_20   = cor(df$pol_1970, df$CI_2020, use = "complete.obs"),
    r_ppol70_20   = cor(df$pol_2020, df$CI_1970, use = "complete.obs"),
    gap_p_infra_pol_20 = r_pinfra_20 - r_ppol70_20
  )
}

ss_obs <- eval_ss_metrics(ss_wide)
ss_obs_c48 <- eval_ss_metrics(ss_wide %>% filter(contiguous_48))

# 50/50 LOSO
ss_loso <- map_dfr(all_states, function(st) {
  eval_ss_metrics(ss_wide %>% filter(State != st)) %>% mutate(dropped = st)
})
# 4/4 LORO
ss_loro <- map_dfr(regions, function(rg) {
  eval_ss_metrics(ss_wide %>% filter(CensusRegion != rg)) %>% mutate(dropped = rg)
})

# B=500 Permutation RI: permute state labels of energy vectors relative to ideology vectors
B <- 500
n_st <- nrow(ss_wide)
ri_mat <- matrix(NA_real_, nrow = B, ncol = ncol(ss_obs))
colnames(ri_mat) <- names(ss_obs)
for (b in seq_len(B)) {
  perm <- sample.int(n_st)
  df_p <- ss_wide
  df_p$CI_1970 <- df_p$CI_1970[perm]
  df_p$CI_2000 <- df_p$CI_2000[perm]
  df_p$CI_2019 <- df_p$CI_2019[perm]
  df_p$CI_2020 <- df_p$CI_2020[perm]
  ri_mat[b, ] <- as.numeric(eval_ss_metrics(df_p)[1, ])
}

ss_robust <- map_dfr(names(ss_obs), function(m) {
  obs_v <- ss_obs[[m]]
  ri_p  <- (1 + sum(abs(ri_mat[, m]) >= abs(obs_v))) / (B + 1)
  tibble(
    metric = m,
    full50 = obs_v,
    contig48 = ss_obs_c48[[m]],
    loso_min = min(ss_loso[[m]]),
    loso_max = max(ss_loso[[m]]),
    loso_worst = ss_loso$dropped[which.min(abs(ss_loso[[m]]))],
    loro_min = min(ss_loro[[m]]),
    loro_max = max(ss_loro[[m]]),
    loro_worst = ss_loro$dropped[which.min(abs(ss_loro[[m]]))],
    ri_p_500 = ri_p
  )
})
write_csv(ss_robust, file.path(out_dir, "kill_x1_02_shiftshare_loso_loro_ri.csv"))
print(ss_robust %>% mutate(across(where(is.double), ~round(., 4))), n = 25)

# ==============================================================================
# PART 2: 1973 OPEC OIL-SHOCK EVENT STUDY (Oil_Elec_70 x Year, ref = 1972)
# ==============================================================================
cat("\n================ PART 2: 1973 OPEC Oil-Shock Event Study (1970-2020) ================\n")

p_es <- p %>%
  mutate(
    era_bin = case_when(
      Year <= 1972 ~ "00_1970_72_Pre",
      Year <= 1975 ~ "01_1973_75_OPEC1",
      Year <= 1980 ~ "02_1976_80_OPEC2",
      Year <= 1985 ~ "03_1981_85_Fork",
      Year <= 1990 ~ "04_1986_90_LockIn",
      Year <= 1995 ~ "05_1991_95_PreDereg",
      Year <= 2000 ~ "06_1996_00_Dereg",
      Year <= 2005 ~ "07_2001_05_EarlyClim",
      Year <= 2010 ~ "08_2006_10_PeakClim",
      Year <= 2016 ~ "09_2011_16_LateDisc",
      TRUE         ~ "10_2017_20_HoldoutB"
    )
  )

# Build stacked 107 border-pair panel for PairID^Year FE!
# Each PairID has 2 rows per Year (State1 and State2) -> PairID^Year absorbs all common border-pair-year shocks!
bdr_stacked <- bind_rows(
  borders %>% mutate(side = 1L) %>% select(PairID, State = State1, Partner = State2, side),
  borders %>% mutate(side = 2L) %>% select(PairID, State = State2, Partner = State1, side)
) %>%
  inner_join(p_es %>% select(State, Year, era_bin, CensusRegion, Oil_Elec_70,
                             log_PR_ESTCD, Gas_Share_Elec, Oil_Share_Elec,
                             Nuc_Share_Elec, Coal_Share_Elec, CarbonIntensity_Gross,
                             policy_updated, mass_cult_con_est),
             by = "State", relationship = "many-to-many")

# Also build differenced 107 border-pair panel (State1 - State2) for two-way State1 + State2 clustering!
bdr_diff <- borders %>%
  inner_join(p_es %>% select(State, Year, era_bin, Oil_Elec_70,
                             log_PR_ESTCD, Gas_Share_Elec, Oil_Share_Elec,
                             Nuc_Share_Elec, Coal_Share_Elec, CarbonIntensity_Gross,
                             policy_updated, mass_cult_con_est),
             by = c("State1" = "State"), relationship = "many-to-many") %>%
  inner_join(p_es %>% select(State, Year, Oil_Elec_70,
                             log_PR_ESTCD, Gas_Share_Elec, Oil_Share_Elec,
                             Nuc_Share_Elec, Coal_Share_Elec, CarbonIntensity_Gross,
                             policy_updated, mass_cult_con_est),
             by = c("State2" = "State", "Year" = "Year"), suffix = c("_1", "_2")) %>%
  mutate(
    d_Oil_Elec_70         = Oil_Elec_70_1 - Oil_Elec_70_2,
    log_PR_ESTCD          = log_PR_ESTCD_1 - log_PR_ESTCD_2,
    Gas_Share_Elec        = Gas_Share_Elec_1 - Gas_Share_Elec_2,
    Oil_Share_Elec        = Oil_Share_Elec_1 - Oil_Share_Elec_2,
    Nuc_Share_Elec        = Nuc_Share_Elec_1 - Nuc_Share_Elec_2,
    Coal_Share_Elec       = Coal_Share_Elec_1 - Coal_Share_Elec_2,
    CarbonIntensity_Gross = CarbonIntensity_Gross_1 - CarbonIntensity_Gross_2,
    policy_updated        = policy_updated_1 - policy_updated_2,
    mass_cult_con_est     = mass_cult_con_est_1 - mass_cult_con_est_2
  )

es_outcomes <- c("log_PR_ESTCD", "Gas_Share_Elec", "Oil_Share_Elec",
                 "Nuc_Share_Elec", "Coal_Share_Elec", "CarbonIntensity_Gross",
                 "policy_updated", "mass_cult_con_est")

# 2A. Yearly Pre-Trends & Instant 1974 Jump (1970-1985, ref = 1972)
run_yearly_es <- function(df, yv, fe_str, clust_fml, xvar = "Oil_Elec_70", label = "") {
  m <- feols(as.formula(paste0(yv, " ~ i(Year, ", xvar, ", ref = 1972) | ", fe_str)),
             data = df %>% filter(Year >= 1970, Year <= 1985), cluster = clust_fml)
  tibble(
    spec = label, outcome = yv,
    Year = as.integer(sub(paste0("Year::([0-9]+):", xvar), "\\1", names(coef(m)))),
    beta = as.numeric(coef(m)), se = as.numeric(se(m)), p = as.numeric(pvalue(m)),
    n_obs = nobs(m)
  )
}

yearly_es <- map_dfr(es_outcomes[1:6], function(yv) {
  bind_rows(
    run_yearly_es(p_es %>% filter(!holdout_state), yv, "State + Year", ~State, label = "1_Disc40_TWFE"),
    run_yearly_es(p_es %>% filter(holdout_state),  yv, "State + Year", ~State, label = "2_HoldoutA10_TWFE"),
    run_yearly_es(p_es %>% filter(holdout_state, State != "HI"), yv, "State + Year", ~State, label = "3_HoldoutA9_noHI_TWFE"),
    run_yearly_es(p_es, yv, "State + Year", ~State, label = "4_Full50_TWFE"),
    run_yearly_es(p_es, yv, "State + CensusRegion^Year", ~State, label = "5_Full50_RegYr"),
    run_yearly_es(p_es %>% filter(contiguous_48), yv, "State + Year", ~State, label = "6_Contig48_TWFE"),
    run_yearly_es(p_es %>% filter(contiguous_48), yv, "State + CensusRegion^Year", ~State, label = "7_Contig48_RegYr"),
    run_yearly_es(bdr_stacked, yv, "State + PairID^Year", ~State, label = "8_Border107_PairYr_Stacked"),
    run_yearly_es(bdr_diff, yv, "PairID", ~State1 + State2, xvar = "d_Oil_Elec_70", label = "9_Border107_Diff_2WayClust")
  )
})
write_csv(yearly_es, file.path(out_dir, "kill_x1_02_oilshock_yearly_1970_85.csv"))

cat("\n--- 1973 Oil-Shock Yearly Pre-Trends (1970, 1971, 1973) & Instant 1974 Jump: log_PR_ESTCD ---\n")
print(yearly_es %>%
        filter(outcome == "log_PR_ESTCD", Year %in% c(1970, 1971, 1973, 1974, 1975, 1980, 1985)) %>%
        select(spec, Year, beta, se, p) %>%
        pivot_wider(names_from = Year, values_from = c(beta, p)) %>%
        select(spec, beta_1970, p_1970, beta_1971, beta_1973, beta_1974, p_1974, beta_1975, beta_1980, beta_1985) %>%
        mutate(across(where(is.double), ~round(., 3))), n = 20)

cat("\n--- 1973 Oil-Shock Yearly Event Study: Oil_Share_Elec & Nuc_Share_Elec & CI_Gross (1970, 1974, 1980, 1985) ---\n")
print(yearly_es %>%
        filter(outcome %in% c("Oil_Share_Elec", "Nuc_Share_Elec", "Coal_Share_Elec", "Gas_Share_Elec", "CarbonIntensity_Gross"),
               Year %in% c(1970, 1973, 1974, 1980, 1985),
               spec %in% c("1_Disc40_TWFE", "2_HoldoutA10_TWFE", "3_HoldoutA9_noHI_TWFE", "4_Full50_TWFE", "6_Contig48_TWFE", "7_Contig48_RegYr", "9_Border107_Diff_2WayClust")) %>%
        select(outcome, spec, Year, beta, p) %>%
        pivot_wider(names_from = Year, values_from = c(beta, p)) %>%
        select(outcome, spec, beta_1970, beta_1973, beta_1974, p_1974, beta_1980, beta_1985, p_1985) %>%
        mutate(across(where(is.double), ~round(., 3))), n = 45)

# 2B. Era-Binned 50-Year Event Study through 2020 (including Holdout B 2017-2020!)
run_era_es <- function(df, yv, fe_str, clust_fml, xvar = "Oil_Elec_70", label = "") {
  m <- feols(as.formula(paste0(yv, " ~ i(era_bin, ", xvar, ", ref = '00_1970_72_Pre') | ", fe_str)),
             data = df, cluster = clust_fml)
  tibble(
    spec = label, outcome = yv,
    era = sub(paste0("era_bin::(.*):", xvar), "\\1", names(coef(m))),
    beta = as.numeric(coef(m)), se = as.numeric(se(m)), p = as.numeric(pvalue(m)),
    n_obs = nobs(m)
  )
}

era_es <- map_dfr(es_outcomes, function(yv) {
  bind_rows(
    run_era_es(p_es %>% filter(!holdout_state, Year <= 2016), yv, "State + Year", ~State, label = "1_Disc40_70_16_TWFE"),
    run_era_es(p_es %>% filter(holdout_state),  yv, "State + Year", ~State, label = "2_HoldoutA10_TWFE"),
    run_era_es(p_es %>% filter(holdout_state, State != "HI"), yv, "State + Year", ~State, label = "3_HoldoutA9_noHI_TWFE"),
    run_era_es(p_es, yv, "State + Year", ~State, label = "4_Full50_TWFE"),
    run_era_es(p_es, yv, "State + CensusRegion^Year", ~State, label = "5_Full50_RegYr"),
    run_era_es(p_es %>% filter(contiguous_48), yv, "State + Year", ~State, label = "6_Contig48_TWFE"),
    run_era_es(p_es %>% filter(contiguous_48), yv, "State + CensusRegion^Year", ~State, label = "7_Contig48_RegYr"),
    run_era_es(bdr_stacked, yv, "State + PairID^Year", ~State, label = "8_Border107_PairYr_Stacked"),
    run_era_es(bdr_diff, yv, "PairID", ~State1 + State2, xvar = "d_Oil_Elec_70", label = "9_Border107_Diff_2WayClust")
  )
})
write_csv(era_es, file.path(out_dir, "kill_x1_02_oilshock_eras_1970_2020.csv"))

cat("\n--- 50-Year Era-Binned Event Study Summary (1973-75, 1986-90 LockIn, 2006-10, 2017-20 Holdout B) ---\n")
print(era_es %>%
        filter(era %in% c("01_1973_75_OPEC1", "04_1986_90_LockIn", "08_2006_10_PeakClim", "10_2017_20_HoldoutB"),
               spec %in% c("1_Disc40_70_16_TWFE", "2_HoldoutA10_TWFE", "3_HoldoutA9_noHI_TWFE", "4_Full50_TWFE", "5_Full50_RegYr", "6_Contig48_TWFE", "7_Contig48_RegYr", "9_Border107_Diff_2WayClust")) %>%
        select(outcome, spec, era, beta, p) %>%
        pivot_wider(names_from = era, values_from = c(beta, p)) %>%
        select(outcome, spec,
               b_73_75 = `beta_01_1973_75_OPEC1`, p_73_75 = `p_01_1973_75_OPEC1`,
               b_86_90 = `beta_04_1986_90_LockIn`, p_86_90 = `p_04_1986_90_LockIn`,
               b_06_10 = `beta_08_2006_10_PeakClim`, p_06_10 = `p_08_2006_10_PeakClim`,
               b_17_20 = `beta_10_2017_20_HoldoutB`, p_17_20 = `p_10_2017_20_HoldoutB`) %>%
        mutate(across(where(is.double), ~round(., 3))), n = 70)

# 2C. LOSO (50/50 & 48/48), LORO (4/4), and B=500 RI on Key Oil-Shock Event-Study Coefficients (Full 50 & Contig 48)
cat("\n--- LOSO / LORO / B=500 RI on Key 1973 Oil-Shock Event-Study Estimates ---\n")
es_targets <- tribble(
  ~name, ~outcome, ~era_term, ~sample_flag,
  "Price_1973_75_Full50",    "log_PR_ESTCD",          "era_bin::01_1973_75_OPEC1:Oil_Elec_70", "Full50",
  "Price_1986_90_Full50",    "log_PR_ESTCD",          "era_bin::04_1986_90_LockIn:Oil_Elec_70", "Full50",
  "Price_2017_20_Full50",    "log_PR_ESTCD",          "era_bin::10_2017_20_HoldoutB:Oil_Elec_70", "Full50",
  "Oil_2017_20_Full50",      "Oil_Share_Elec",        "era_bin::10_2017_20_HoldoutB:Oil_Elec_70", "Full50",
  "Oil_2017_20_Contig48",    "Oil_Share_Elec",        "era_bin::10_2017_20_HoldoutB:Oil_Elec_70", "Contig48",
  "Gas_2017_20_Full50",      "Gas_Share_Elec",        "era_bin::10_2017_20_HoldoutB:Oil_Elec_70", "Full50",
  "Gas_2017_20_Contig48",    "Gas_Share_Elec",        "era_bin::10_2017_20_HoldoutB:Oil_Elec_70", "Contig48",
  "Nuc_1986_90_Full50",      "Nuc_Share_Elec",        "era_bin::04_1986_90_LockIn:Oil_Elec_70", "Full50",
  "Nuc_1986_90_Contig48",    "Nuc_Share_Elec",        "era_bin::04_1986_90_LockIn:Oil_Elec_70", "Contig48",
  "CI_1986_90_Full50",       "CarbonIntensity_Gross", "era_bin::04_1986_90_LockIn:Oil_Elec_70", "Full50",
  "CI_2017_20_Full50",       "CarbonIntensity_Gross", "era_bin::10_2017_20_HoldoutB:Oil_Elec_70", "Full50",
  "CI_2017_20_Contig48",     "CarbonIntensity_Gross", "era_bin::10_2017_20_HoldoutB:Oil_Elec_70", "Contig48"
)

es_rob_rows <- list()
for (k in seq_len(nrow(es_targets))) {
  tg <- es_targets[k, ]
  df_k <- if (tg$sample_flag == "Full50") p_es else p_es %>% filter(contiguous_48)
  st_k <- sort(unique(df_k$State))
  fml_k <- as.formula(paste0(tg$outcome, " ~ i(era_bin, Oil_Elec_70, ref = '00_1970_72_Pre') | State + Year"))
  m0 <- feols(fml_k, data = df_k, cluster = ~State)
  b0 <- coef(m0)[tg$era_term]; se0 <- se(m0)[tg$era_term]; p0 <- pvalue(m0)[tg$era_term]

  # LOSO
  loso_v <- map_dfr(st_k, function(st) {
    m <- feols(fml_k, data = df_k %>% filter(State != st), cluster = ~State)
    tibble(st = st, b = coef(m)[tg$era_term], p = pvalue(m)[tg$era_term])
  })
  # LORO
  loro_v <- map_dfr(regions, function(rg) {
    m <- feols(fml_k, data = df_k %>% filter(CensusRegion != rg), cluster = ~State)
    tibble(rg = rg, b = coef(m)[tg$era_term], p = pvalue(m)[tg$era_term])
  })
  # B=500 RI (permute Oil_Elec_70 across states once per draw; fast via demeaned era means!)
  # Exact equivalent of TWFE era_bin x Oil_Elec_70: state change (era_mean - pre_mean) regressed on Oil_Elec_70!
  era_val <- sub("era_bin::(.*):Oil_Elec_70", "\\1", tg$era_term)
  st_diff <- df_k %>%
    filter(era_bin %in% c("00_1970_72_Pre", era_val)) %>%
    group_by(State, Oil_Elec_70, era_bin) %>%
    summarise(y = mean(.data[[tg$outcome]], na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = era_bin, values_from = y) %>%
    mutate(dy = .data[[era_val]] - `00_1970_72_Pre`)
  x_vec <- st_diff$Oil_Elec_70 - mean(st_diff$Oil_Elec_70)
  y_vec <- st_diff$dy - mean(st_diff$dy)
  obs_b_chk <- sum(x_vec * y_vec) / sum(x_vec^2)
  # Verify exact match with TWFE!
  if (abs(obs_b_chk - b0) > 1e-6) {
    cat("NOTE: era-diff beta check for", tg$name, "diff =", abs(obs_b_chk - b0), "\n")
  }
  denom <- sum(x_vec^2)
  ri_bs <- replicate(B, sum(sample(x_vec) * y_vec) / denom)
  ri_p <- (1 + sum(abs(ri_bs) >= abs(obs_b_chk))) / (B + 1)

  es_rob_rows[[k]] <- tibble(
    target = tg$name, beta = b0, se = se0, p = p0,
    loso_min_b = min(loso_v$b), loso_max_b = max(loso_v$b),
    loso_pct_p05 = 100 * mean(loso_v$p < 0.05), loso_worst = loso_v$st[which.max(loso_v$p)], loso_max_p = max(loso_v$p),
    loro_min_b = min(loro_v$b), loro_max_b = max(loro_v$b),
    loro_pct_p05 = 100 * mean(loro_v$p < 0.05), loro_worst = loro_v$rg[which.max(loro_v$p)], loro_max_p = max(loro_v$p),
    ri_p_500 = ri_p
  )
}
es_rob_df <- bind_rows(es_rob_rows)
write_csv(es_rob_df, file.path(out_dir, "kill_x1_02_oilshock_loso_loro_ri.csv"))
print(es_rob_df %>% mutate(across(where(is.double), ~round(., 4))), n = 20)
