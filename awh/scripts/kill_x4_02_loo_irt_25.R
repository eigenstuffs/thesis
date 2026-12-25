#!/usr/bin/env Rscript
# Hostile Reviewer 2 Kill-Tester X4 - Target 2 (X4b):
# 25 Leave-One-Policy-Out IRT Posterior Audit on Full 50 States (2000-2020 & 2000-2019 pre-COVID)
# Runs B&W's exact 100-draw MOC bootstrap across ALL 25 LOO posteriors + BASELINE_FULL:
#   - State + Region^Year (BOTH vcov=~State AND B&W exact vcov=~State+Region^Year)
#   - State + Year        (BOTH vcov=~State AND B&W exact vcov=~State+Year)
#   - 107 Border Pairs    (State + PairID^Year, vcov=~State+PairID: Posterior Mean AND 100-draw MOC!)
#   - Outcomes: log_Elec_CO2_pc, log_Total_CO2_pc, log_Gen_Coal_eps, Gen_Coal_Share, Gen_WindSolar_Share,
#               log_Gen_Wind_eps, log_Gen_Solar_eps, plus B&W's exact cleaned_data_for_analysis.Rda check!

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(parallel)
})
setFixest_nthreads(1) # avoid nested OpenMP contention inside mclapply!

options(scipen = 999)
set.seed(402)

wt_root   <- getwd()
data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
raw_dir   <- file.path(data_root, "repo_data")
out_dir   <- file.path(wt_root, "awh/outputs")

holdout <- read_csv(file.path(wt_root, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
disc_states <- holdout %>% filter(!holdout_state) %>% pull(State)
hold_states <- holdout %>% filter(holdout_state) %>% pull(State)

panel <- readRDS(file.path(data_root, "master_panel_v2.rds")) %>%
  arrange(State, Year) %>%
  mutate(
    log_Elec_CO2_pc    = log(Elec_CO2_pc),
    log_Total_CO2_pc   = log(EmissionsPerCapita_tCO2),
    log_Gen_Coal_eps   = log(Gen_Coal_MWh + 1e-9),
    log_Gen_Wind_eps   = log(Gen_Wind_MWh + 1e-9),
    log_Gen_Solar_eps  = log(Gen_Solar_MWh + 1e-9),
    log_Price_Elec     = log(Price_Elec_All),
    RegionYear         = paste0(CensusRegion, "_", Year)
  )

borders <- read_csv(file.path(data_root, "state_borders.csv"), show_col_types = FALSE)
stopifnot(nrow(borders) == 107)

# Also load B&W exact analysis2 dataset (50 states, exclude DC if present) to verify exact replication!
load(file.path(raw_dir, "replication/cleaned_data_for_analysis.Rda"))
bw_df <- analysis2 %>%
  filter(year != "1999", abb %in% holdout$State) %>%
  mutate(
    State = abb,
    Year  = as.integer(as.character(year)),
    bw_Elec_CO2_pc  = log(co2percapita_current),
    bw_Total_CO2_pc = log(co2totaleiapercapita_current),
    bw_CoalGen      = log(coalgen_current + 1e-9),
    bw_WindGen      = log(windgen_current + 1e-9),
    bw_SolarGen     = log(solargen_current + 1e-9),
    bw_region_year  = as.character(region_year)
  ) %>%
  select(State, Year, bw_Elec_CO2_pc, bw_Total_CO2_pc, bw_CoalGen, bw_WindGen, bw_SolarGen, bw_region_year)

panel <- panel %>% left_join(bw_df, by = c("State", "Year"))

cat("Verify master_panel_v2 vs B&W cleaned_data_for_analysis correlations (Full 50, 2000-2020):\n")
p0020 <- panel %>% filter(Year >= 2000, Year <= 2020)
cat(sprintf("  Elec_CO2_pc cor = %.5f | Total_CO2_pc cor = %.5f | CoalGen cor = %.5f\n",
            cor(p0020$log_Elec_CO2_pc, p0020$bw_Elec_CO2_pc, use="complete.obs"),
            cor(p0020$log_Total_CO2_pc, p0020$bw_Total_CO2_pc, use="complete.obs"),
            cor(p0020$log_Gen_Coal_eps, p0020$bw_CoalGen, use="complete.obs")))

# Collect Baseline + all 25 LOO RDS files
full_rds <- file.path(raw_dir, "replication/policy_index_outputs/state_climate_policy_liberalism_posterior_sample.RDS")
loo_files <- sort(list.files(file.path(raw_dir, "replication/robustness_checks"),
                             pattern = "^state_climate_policy_liberalism_posterior_sample_drop_.*\\.RDS$",
                             full.names = TRUE))
stopifnot(length(loo_files) == 25)

all_rds <- c("BASELINE_FULL" = full_rds)
for (f in loo_files) {
  nm <- sub("^state_climate_policy_liberalism_posterior_sample_drop_", "", basename(f))
  nm <- sub("\\.RDS$", "", nm)
  all_rds[nm] <- f
}

# Pre-build border-pair lookup tables (107 pairs)
bp_keys <- bind_rows(
  borders %>% transmute(PairID, State = State1),
  borders %>% transmute(PairID, State = State2)
)

# Pre-build datasets for 3 windows:
# 1. Full50_2000_2020
# 2. Full50_2000_2019 (pre-COVID)
# 3. Disc40_2000_2016 (to compare directly with Hunter 14!)
d_full20 <- panel %>% filter(Year >= 2000, Year <= 2020)
d_full19 <- panel %>% filter(Year >= 2000, Year <= 2019)
d_disc16 <- panel %>% filter(State %in% disc_states, Year >= 2000, Year <= 2016)
bp_full20_base <- bp_keys %>% inner_join(d_full20, by = "State", relationship = "many-to-many")
bp_full19_base <- bp_keys %>% inner_join(d_full19, by = "State", relationship = "many-to-many")

# Fast MOC runner for a single posterior RDS file across all windows & FE/cluster specs!
# Uses exact B&W 100-draw MOC: sample 100 posterior iterations, lag 1 year, scale(irt_lag1),
# run feols, draw b ~ N(Estimate, SE) per iteration, take mean(b) and sd(b).
# Fixed deterministic seed inside each RDS so draw indices are strictly identical across all 26 models!
run_one_rds <- function(rds_path, label) {
  post <- readRDS(rds_path) %>%
    filter(abb %in% holdout$State) %>%
    transmute(State = abb, Year = as.integer(year), iter = .iteration, val = value)

  iters <- sort(unique(post$iter))
  set.seed(1234)
  draw_ids <- sample(iters, 100, replace = FALSE)

  # Pre-compute lag1 inside each of the 100 selected iterations!
  post100 <- post %>%
    filter(iter %in% draw_ids) %>%
    arrange(iter, State, Year) %>%
    group_by(iter, State) %>%
    mutate(irt_lag1 = lag(val, 1)) %>%
    ungroup() %>%
    filter(!is.na(irt_lag1))

  # Posterior mean (all iterations)
  pmean <- post %>%
    group_by(State, Year) %>%
    summarise(irt_mean = mean(val, na.rm = TRUE), .groups = "drop") %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(irt_lag1 = lag(irt_mean, 1)) %>%
    ungroup() %>%
    filter(!is.na(irt_lag1))

  out_rows <- list()

  # Helper for 100-draw MOC on a panel dataset (State + RegYr & State + Year)
  moc_panel <- function(base_df, win_nm, do_bw_vcov = TRUE) {
    # Split post100 by iter once
    by_iter <- split(post100, post100$iter)
    set.seed(2026)
    draws <- vector("list", length(by_iter))
    for (k in seq_along(by_iter)) {
      dk <- base_df %>% inner_join(by_iter[[k]] %>% select(State, Year, irt_lag1), by = c("State", "Year"))
      dk$z_irt <- as.numeric(scale(dk$irt_lag1))

      m_ry <- feols(c(log_Elec_CO2_pc, log_Total_CO2_pc, log_Gen_Coal_eps, Gen_Coal_Share,
                      Gen_WindSolar_Share, log_Gen_Wind_eps, log_Gen_Solar_eps,
                      bw_Elec_CO2_pc, bw_Total_CO2_pc) ~ z_irt | State + RegionYear,
                    data = dk, vcov = ~State, notes = FALSE)
      c_ry_st <- as.data.frame(coeftable(m_ry)) %>%
        transmute(spec = "RegYr_vcovState", dv = lhs,
                  b_draw = rnorm(n(), Estimate, `Std. Error`))

      m_sy <- feols(c(log_Elec_CO2_pc, log_Total_CO2_pc, log_Gen_Coal_eps, Gen_Coal_Share,
                      Gen_WindSolar_Share, log_Gen_Wind_eps, log_Gen_Solar_eps,
                      bw_Elec_CO2_pc, bw_Total_CO2_pc) ~ z_irt | State + Year,
                    data = dk, vcov = ~State, notes = FALSE)
      c_sy_st <- as.data.frame(coeftable(m_sy)) %>%
        transmute(spec = "StateYr_vcovState", dv = lhs,
                  b_draw = rnorm(n(), Estimate, `Std. Error`))

      if (do_bw_vcov) {
        c_ry_bw <- as.data.frame(coeftable(m_ry, vcov = ~State + RegionYear)) %>%
          transmute(spec = "RegYr_vcovBW2way", dv = lhs,
                    b_draw = rnorm(n(), Estimate, `Std. Error`))
        c_sy_bw <- as.data.frame(coeftable(m_sy, vcov = ~State + Year)) %>%
          transmute(spec = "StateYr_vcovBW2way", dv = lhs,
                    b_draw = rnorm(n(), Estimate, `Std. Error`))
        draws[[k]] <- bind_rows(c_ry_st, c_ry_bw, c_sy_st, c_sy_bw)
      } else {
        draws[[k]] <- bind_rows(c_ry_st, c_sy_st)
      }
    }
    bind_rows(draws) %>%
      group_by(spec, dv) %>%
      summarise(est = mean(b_draw), se = sd(b_draw), t_stat = est / se,
                p_val = 2 * pnorm(-abs(t_stat)), .groups = "drop") %>%
      mutate(dropped_policy = label, window = win_nm, method = "MOC_100draws")
  }

  # Helper for 107 Border Pairs (BOTH Posterior Mean AND 100-draw MOC!)
  moc_bp <- function(bp_base, win_nm) {
    # 1. Posterior mean
    dbp <- bp_base %>% inner_join(pmean %>% select(State, Year, irt_lag1), by = c("State", "Year"))
    dbp$z_irt <- as.numeric(scale(dbp$irt_lag1))
    m_pm <- feols(c(log_Elec_CO2_pc, log_Total_CO2_pc, log_Gen_Coal_eps, Gen_Coal_Share,
                    Gen_WindSolar_Share, log_Gen_Wind_eps, log_Gen_Solar_eps,
                    bw_Elec_CO2_pc, bw_Total_CO2_pc) ~ z_irt | State + PairID^Year,
                  data = dbp, vcov = ~State + PairID, notes = FALSE)
    pm_res <- as.data.frame(coeftable(m_pm)) %>%
      transmute(dropped_policy = label, window = win_nm, method = "PostMean",
                spec = "BP107_vcovStPair", dv = lhs,
                est = Estimate, se = `Std. Error`, t_stat = `t value`, p_val = `Pr(>|t|)`)

    # 2. 100-draw MOC on 107 Border Pairs!
    by_iter <- split(post100, post100$iter)
    set.seed(2027)
    draws <- vector("list", length(by_iter))
    for (k in seq_along(by_iter)) {
      dk <- bp_base %>% inner_join(by_iter[[k]] %>% select(State, Year, irt_lag1), by = c("State", "Year"))
      dk$z_irt <- as.numeric(scale(dk$irt_lag1))
      mk <- feols(c(log_Elec_CO2_pc, log_Total_CO2_pc, log_Gen_Coal_eps, Gen_Coal_Share,
                    Gen_WindSolar_Share, log_Gen_Wind_eps, log_Gen_Solar_eps, bw_Elec_CO2_pc, bw_Total_CO2_pc) ~ z_irt | State + PairID^Year,
                  data = dk, vcov = ~State + PairID, notes = FALSE)
      draws[[k]] <- as.data.frame(coeftable(mk)) %>%
        transmute(spec = "BP107_vcovStPair", dv = lhs,
                  b_draw = rnorm(n(), Estimate, `Std. Error`))
    }
    moc_res <- bind_rows(draws) %>%
      group_by(spec, dv) %>%
      summarise(est = mean(b_draw), se = sd(b_draw), t_stat = est / se,
                p_val = 2 * pnorm(-abs(t_stat)), .groups = "drop") %>%
      mutate(dropped_policy = label, window = win_nm, method = "MOC_100draws")

    bind_rows(pm_res, moc_res)
  }

  # Also Posterior Mean for RegYr on Full50_2000_2020 & Full50_2000_2019 (unadjusted benchmark)
  d_pm20 <- d_full20 %>% inner_join(pmean %>% select(State, Year, irt_lag1), by = c("State", "Year")) %>%
    mutate(z_irt = as.numeric(scale(irt_lag1)))
  m_pm20 <- feols(c(log_Elec_CO2_pc, log_Total_CO2_pc, log_Gen_Coal_eps, Gen_Coal_Share,
                    Gen_WindSolar_Share, bw_Elec_CO2_pc, bw_Total_CO2_pc) ~ z_irt | State + RegionYear,
                  data = d_pm20, vcov = ~State, notes = FALSE)
  pm20_res <- as.data.frame(coeftable(m_pm20)) %>%
    transmute(dropped_policy = label, window = "Full50_2000_2020", method = "PostMean",
              spec = "RegYr_vcovState", dv = lhs,
              est = Estimate, se = `Std. Error`, t_stat = `t value`, p_val = `Pr(>|t|)`)

  bind_rows(
    moc_panel(d_full20, "Full50_2000_2020", TRUE),
    moc_panel(d_full19, "Full50_2000_2019", TRUE),
    moc_panel(d_disc16, "Disc40_2000_2016", FALSE),
    moc_bp(bp_full20_base, "Full50_2000_2020"),
    moc_bp(bp_full19_base, "Full50_2000_2019"),
    pm20_res
  )
}

ncores <- max(1L, min(8L, parallel::detectCores() - 2L))
cat(sprintf("\nRunning ALL 26 IRT posteriors (BASELINE_FULL + 25 LOO) x 100-draw MOC in parallel (%d cores)...\n", ncores))
t0 <- Sys.time()
all_res <- parallel::mclapply(seq_along(all_rds), function(i) {
  nm <- names(all_rds)[i]
  run_one_rds(all_rds[[i]], nm)
}, mc.cores = ncores)
cat(sprintf("Completed all 26 RDS files in %.1f sec!\n", as.numeric(difftime(Sys.time(), t0, units = "secs"))))

loo_tbl <- bind_rows(all_res)

# Merge baseline for flip detection
base_ref <- loo_tbl %>%
  filter(dropped_policy == "BASELINE_FULL") %>%
  select(window, method, spec, dv, base_est = est, base_se = se, base_t = t_stat, base_p = p_val)

loo_full <- loo_tbl %>%
  left_join(base_ref, by = c("window", "method", "spec", "dv")) %>%
  mutate(
    pct_change  = 100 * (est - base_est) / abs(base_est),
    sig_flip_05 = (p_val < 0.05) != (base_p < 0.05),
    sig_flip_10 = (p_val < 0.10) != (base_p < 0.10),
    lost_sig_05 = (base_p < 0.05) & (p_val >= 0.05),
    lost_sig_10 = (base_p < 0.10) & (p_val >= 0.10)
  )

write_csv(loo_full, file.path(out_dir, "kill_x4_2a_loo25_full50_moc.csv"))

# Summary across all 25 LOO runs
summ_25 <- loo_full %>%
  filter(dropped_policy != "BASELINE_FULL") %>%
  group_by(window, method, spec, dv, base_est, base_se, base_t, base_p) %>%
  summarise(
    min_est = min(est), max_est = max(est),
    min_t = min(t_stat), max_t = max(t_stat),
    min_abs_t = min(abs(t_stat)), max_abs_t = max(abs(t_stat)),
    weakest_drop = dropped_policy[which.min(abs(t_stat))],
    strongest_drop = dropped_policy[which.max(abs(t_stat))],
    n_p_lt_05 = sum(p_val < 0.05),
    n_p_lt_10 = sum(p_val < 0.10),
    n_lost_sig05 = sum(lost_sig_05),
    n_lost_sig10 = sum(lost_sig_10),
    n_flip_05 = sum(sig_flip_05),
    .groups = "drop"
  ) %>%
  arrange(window, method, dv, spec)

write_csv(summ_25, file.path(out_dir, "kill_x4_2b_loo25_summary.csv"))

cat("\n=== SUMMARY ACROSS ALL 25 LOO POSTERIORS: CORE FLAGSHIP OUTCOMES ===\n")
print(summ_25 %>% filter(dv %in% c("log_Elec_CO2_pc", "bw_Elec_CO2_pc", "log_Total_CO2_pc", "log_Gen_Coal_eps", "Gen_WindSolar_Share"),
                         method == "MOC_100draws") %>%
        select(window, spec, dv, base_est, base_t, base_p, min_abs_t, weakest_drop, n_p_lt_05, n_p_lt_10, n_flip_05),
      n = 60, width = 165)

cat("\n=== THE 5 SUSPECT DROPPED ITEMS ON FULL 50 (2000-2020 & 2000-2019), log_Elec_CO2_pc & bw_Elec_CO2_pc ===\n")
suspects <- c("BASELINE_FULL", "x_RPS_targets_bindingonly", "x_eers", "climate_action_plan_21", "pace_21", "z_gasoline_tax")
print(loo_full %>% filter(dropped_policy %in% suspects,
                          dv %in% c("log_Elec_CO2_pc", "bw_Elec_CO2_pc", "log_Total_CO2_pc"),
                          method == "MOC_100draws",
                          spec %in% c("RegYr_vcovState", "RegYr_vcovBW2way", "StateYr_vcovState", "BP107_vcovStPair")) %>%
        select(window, spec, dv, dropped_policy, est, se, t_stat, p_val, sig_flip_05) %>%
        arrange(window, dv, spec, desc(abs(t_stat))),
      n = 80, width = 160)
