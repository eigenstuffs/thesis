#!/usr/bin/env Rscript
# Hostile Reviewer 2 Precision Check for Target 2 (X4b):
# Exact Analytical Rubin's Rules (ZERO rnorm Monte Carlo jitter!) across ALL posterior draws
# for BASELINE_FULL + all 25 LOO IRT posteriors on Full 50 (2000-2020 & 2000-2019 pre-COVID) + Disc 40 (2000-2016)!
# Separates TRUE item-removal fragility from B&W's M=100 rnorm() Monte Carlo noise!

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(parallel)
})
setFixest_nthreads(1)
options(scipen = 999)

wt_root   <- getwd()
data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
raw_dir   <- file.path(data_root, "repo_data")
out_dir   <- file.path(wt_root, "awh/outputs")

holdout <- read_csv(file.path(wt_root, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
disc_states <- holdout %>% filter(!holdout_state) %>% pull(State)

panel <- readRDS(file.path(data_root, "master_panel_v2.rds")) %>%
  arrange(State, Year) %>%
  mutate(
    log_Elec_CO2_pc  = log(Elec_CO2_pc),
    log_Total_CO2_pc = log(EmissionsPerCapita_tCO2),
    log_Gen_Coal_eps = log(Gen_Coal_MWh + 1e-9),
    RegionYear       = paste0(CensusRegion, "_", Year)
  )

borders <- read_csv(file.path(data_root, "state_borders.csv"), show_col_types = FALSE)
bp_keys <- bind_rows(
  borders %>% transmute(PairID, State = State1),
  borders %>% transmute(PairID, State = State2)
)

d_full20 <- panel %>% filter(Year >= 2000, Year <= 2020)
d_full19 <- panel %>% filter(Year >= 2000, Year <= 2019)
d_disc16 <- panel %>% filter(State %in% disc_states, Year >= 2000, Year <= 2016)
bp_full20 <- bp_keys %>% inner_join(d_full20, by = "State", relationship = "many-to-many")
bp_full19 <- bp_keys %>% inner_join(d_full19, by = "State", relationship = "many-to-many")

full_rds <- file.path(raw_dir, "replication/policy_index_outputs/state_climate_policy_liberalism_posterior_sample.RDS")
loo_files <- sort(list.files(file.path(raw_dir, "replication/robustness_checks"),
                             pattern = "^state_climate_policy_liberalism_posterior_sample_drop_.*\\.RDS$",
                             full.names = TRUE))
all_rds <- c("BASELINE_FULL" = full_rds)
for (f in loo_files) {
  nm <- sub("^state_climate_policy_liberalism_posterior_sample_drop_", "", basename(f))
  nm <- sub("\\.RDS$", "", nm)
  all_rds[nm] <- f
}

# Check iteration count in full_rds
p0 <- readRDS(full_rds)
n_iters_avail <- n_distinct(p0$.iteration)
cat("Total posterior draws available per RDS:", n_iters_avail, "\n")

# Analytical Rubin's Rules over M draws (use ALL draws if <= 200, else 200 evenly spaced draws — zero rnorm noise!)
rubin_one_rds <- function(rds_path, label) {
  post <- readRDS(rds_path) %>%
    filter(abb %in% holdout$State) %>%
    transmute(State = abb, Year = as.integer(year), iter = .iteration, val = value)

  iters <- sort(unique(post$iter))
  # Use ALL draws if <= 250, else 200 evenly spaced
  use_iters <- if (length(iters) <= 250) iters else iters[round(seq(1, length(iters), length.out = 200))]
  M <- length(use_iters)

  post_m <- post %>%
    filter(iter %in% use_iters) %>%
    arrange(iter, State, Year) %>%
    group_by(iter, State) %>%
    mutate(irt_lag1 = lag(val, 1)) %>%
    ungroup() %>%
    filter(!is.na(irt_lag1))
  by_iter <- split(post_m, post_m$iter)

  eval_rubin <- function(base_df, win_nm, is_bp = FALSE) {
    res_k <- vector("list", M)
    for (k in seq_len(M)) {
      dk <- base_df %>% inner_join(by_iter[[k]] %>% select(State, Year, irt_lag1), by = c("State", "Year"))
      dk$z_irt <- as.numeric(scale(dk$irt_lag1))
      if (!is_bp) {
        m_ry <- feols(c(log_Elec_CO2_pc, log_Total_CO2_pc, log_Gen_Coal_eps, Gen_Coal_Share, Gen_WindSolar_Share) ~ z_irt | State + RegionYear,
                      data = dk, vcov = ~State, notes = FALSE)
        m_sy <- feols(c(log_Elec_CO2_pc, log_Total_CO2_pc, log_Gen_Coal_eps, Gen_Coal_Share, Gen_WindSolar_Share) ~ z_irt | State + Year,
                      data = dk, vcov = ~State, notes = FALSE)
        r1 <- as.data.frame(coeftable(m_ry)) %>% transmute(spec = "RegYr_vcovState", dv = lhs, b = Estimate, se = `Std. Error`)
        r2 <- as.data.frame(coeftable(m_ry, vcov = ~State + RegionYear)) %>% transmute(spec = "RegYr_vcovBW2way", dv = lhs, b = Estimate, se = `Std. Error`)
        r3 <- as.data.frame(coeftable(m_sy)) %>% transmute(spec = "StateYr_vcovState", dv = lhs, b = Estimate, se = `Std. Error`)
        r4 <- as.data.frame(coeftable(m_sy, vcov = ~State + Year)) %>% transmute(spec = "StateYr_vcovBW2way", dv = lhs, b = Estimate, se = `Std. Error`)
        res_k[[k]] <- bind_rows(r1, r2, r3, r4)
      } else {
        m_bp <- feols(c(log_Elec_CO2_pc, log_Total_CO2_pc, log_Gen_Coal_eps, Gen_WindSolar_Share) ~ z_irt | State + PairID^Year,
                      data = dk, vcov = ~State + PairID, notes = FALSE)
        res_k[[k]] <- as.data.frame(coeftable(m_bp)) %>% transmute(spec = "BP107_vcovStPair", dv = lhs, b = Estimate, se = `Std. Error`)
      }
    }
    bind_rows(res_k) %>%
      group_by(spec, dv) %>%
      summarise(
        M_draws = n(),
        est     = mean(b),
        within_var  = mean(se^2),
        between_var = var(b),
        tot_se  = sqrt(within_var + (1 + 1 / M_draws) * between_var),
        t_stat  = est / tot_se,
        p_val   = 2 * pnorm(-abs(t_stat)),
        frac_between = ((1 + 1 / M_draws) * between_var) / (tot_se^2),
        .groups = "drop"
      ) %>%
      mutate(dropped_policy = label, window = win_nm)
  }

  bind_rows(
    eval_rubin(d_full20,  "Full50_2000_2020", FALSE),
    eval_rubin(d_full19,  "Full50_2000_2019", FALSE),
    eval_rubin(d_disc16,  "Disc40_2000_2016", FALSE),
    eval_rubin(bp_full20, "Full50_2000_2020", TRUE),
    eval_rubin(bp_full19, "Full50_2000_2019", TRUE)
  )
}

ncores <- max(1L, min(8L, parallel::detectCores() - 2L))
t0 <- Sys.time()
rub_all <- bind_rows(parallel::mclapply(seq_along(all_rds), function(i) {
  rubin_one_rds(all_rds[[i]], names(all_rds)[i])
}, mc.cores = ncores))
cat(sprintf("Exact Rubin's Rules across all 26 RDS files finished in %.1f sec!\n", as.numeric(difftime(Sys.time(), t0, units = "secs"))))

base_r <- rub_all %>%
  filter(dropped_policy == "BASELINE_FULL") %>%
  select(window, spec, dv, base_est = est, base_se = tot_se, base_t = t_stat, base_p = p_val)

rub_full <- rub_all %>%
  left_join(base_r, by = c("window", "spec", "dv")) %>%
  mutate(
    pct_change  = 100 * (est - base_est) / abs(base_est),
    sig_flip_05 = (p_val < 0.05) != (base_p < 0.05),
    lost_sig_05 = (base_p < 0.05) & (p_val >= 0.05)
  )

write_csv(rub_full, file.path(out_dir, "kill_x4_2c_loo25_rubin_exact.csv"))

rub_summ <- rub_full %>%
  filter(dropped_policy != "BASELINE_FULL") %>%
  group_by(window, spec, dv, base_est, base_se, base_t, base_p) %>%
  summarise(
    min_est = min(est), max_est = max(est),
    min_abs_t = min(abs(t_stat)), max_abs_t = max(abs(t_stat)),
    weakest_drop = dropped_policy[which.min(abs(t_stat))],
    strongest_drop = dropped_policy[which.max(abs(t_stat))],
    n_p_lt_05 = sum(p_val < 0.05),
    n_p_lt_10 = sum(p_val < 0.10),
    n_lost_sig05 = sum(lost_sig_05),
    flips_list = paste(dropped_policy[lost_sig_05], collapse = "; "),
    .groups = "drop"
  ) %>%
  arrange(window, dv, spec)
write_csv(rub_summ, file.path(out_dir, "kill_x4_2d_loo25_rubin_summary.csv"))

cat("\n=== EXACT ZERO-JITTER RUBIN'S RULES SUMMARY (ALL 25 LOO POSTERIORS) ===\n")
print(rub_summ %>% filter(dv %in% c("log_Elec_CO2_pc", "log_Total_CO2_pc", "log_Gen_Coal_eps", "Gen_WindSolar_Share")) %>%
        select(window, spec, dv, base_est, base_t, base_p, min_abs_t, weakest_drop, n_p_lt_05, n_lost_sig05, flips_list),
      n = 60, width = 175)

cat("\n=== EXACT RUBIN'S RULES: FULL 50 2000-2020 log_Elec_CO2_pc (ALL 26 MODELS, RegYr_vcovState & RegYr_vcovBW2way & BP107) ===\n")
print(rub_full %>% filter(window == "Full50_2000_2020", dv == "log_Elec_CO2_pc",
                          spec %in% c("RegYr_vcovState", "RegYr_vcovBW2way", "BP107_vcovStPair")) %>%
        select(spec, dropped_policy, est, tot_se, t_stat, p_val, pct_change, sig_flip_05) %>%
        arrange(spec, desc(abs(t_stat))),
      n = 90, width = 155)
