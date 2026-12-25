#!/usr/bin/env Rscript
# Wave-3 Hunter 14 - Angle C: 25 Leave-One-Policy-Out IRT Posterior Audit
# STRICT DISCOVERY LOCK: 40 Discovery states ONLY, Year <= 2016 ONLY.

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
cache_dir <- file.path(repo_root, "awh/data_cache")
raw_dir   <- file.path(cache_dir, "repo_data")
out_dir   <- file.path(repo_root, "awh/outputs")

# 0. STRICT DISCOVERY LOCK
holdout <- read_csv(file.path(repo_root, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
disc_states <- holdout %>% filter(!holdout_state) %>% pull(State)
stopifnot(length(disc_states) == 40)

panel <- readRDS(file.path(cache_dir, "master_panel_v2.rds")) %>%
  filter(State %in% disc_states, Year <= 2016) %>%
  arrange(State, Year) %>%
  mutate(
    log_Elec_CO2_pc  = log(Elec_CO2_pc),
    log_Total_CO2_pc = log(EmissionsPerCapita_tCO2),
    log_Gen_Coal_eps = log(Gen_Coal_MWh + 1e-9),
    log_Price_Elec   = log(Price_Elec_All),
    log_EnergyInt    = log(EnergyIntensity_kBtu_per_2012USD)
  )
stopifnot(n_distinct(panel$State) == 40, max(panel$Year) == 2016)

# 1. Inspect Discrimination Parameters (all 26 items)
disc_rds <- readRDS(file.path(raw_dir, "replication/policy_index_outputs/state_climate_policy_liberalism_discrimination.RDS")) %>%
  ungroup() %>%
  arrange(desc(est))
cat("=== IRT ITEM DISCRIMINATION PARAMETERS (ALL 26) ===\n")
print(disc_rds, n = 30)
write_csv(disc_rds, file.path(out_dir, "hunt14_angleC_irt_discrimination.csv"))

# Helper to summarize a posterior RDS strictly on Discovery states & Year <= 2016
summarize_posterior <- function(rds_path) {
  post <- readRDS(rds_path) %>%
    filter(abb %in% disc_states, year <= 2016)
  post %>%
    group_by(State = abb, Year = as.integer(year)) %>%
    summarise(
      irt_mean = mean(value, na.rm = TRUE),
      irt_sd   = sd(value, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(
      irt_lag1 = lag(irt_mean, 1),
      d_irt    = irt_mean - lag(irt_mean, 1)
    ) %>%
    ungroup()
}

# Baseline Full IRT posterior (recomputed strictly from full posterior RDS on Discovery <= 2016)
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

# Run flagship B&W regressions across Baseline + all 25 LOO IRT posteriors
# Note: B&W analysis starts in 2000 (since IRT starts 1999, lag1 starts 2000). We match that cleanly on Discovery 2000-2016!
run_suite <- function(irt_df, label) {
  d <- panel %>%
    inner_join(irt_df, by = c("State", "Year")) %>%
    mutate(
      z_irt = as.numeric(scale(irt_mean)),
      z_irt_lag1 = as.numeric(scale(irt_lag1))
    )

  # Outcome models (B&W flagship: State + Region^Year and State + Year)
  d_lag <- d %>% filter(!is.na(z_irt_lag1), Year >= 2000, Year <= 2016)

  specs <- list(
    list(spec = "ElecCO2_pc ~ IRT_lag1 (RegYr)",     f = log_Elec_CO2_pc ~ z_irt_lag1 | State + CensusRegion^Year, dat = d_lag, tr = "z_irt_lag1"),
    list(spec = "ElecCO2_pc ~ IRT_lag1 (StateYr)",   f = log_Elec_CO2_pc ~ z_irt_lag1 | State + Year,              dat = d_lag, tr = "z_irt_lag1"),
    list(spec = "TotalCO2_pc ~ IRT_lag1 (RegYr)",    f = log_Total_CO2_pc ~ z_irt_lag1 | State + CensusRegion^Year,dat = d_lag, tr = "z_irt_lag1"),
    list(spec = "TotalCO2_pc ~ IRT_lag1 (StateYr)",  f = log_Total_CO2_pc ~ z_irt_lag1 | State + Year,             dat = d_lag, tr = "z_irt_lag1"),
    list(spec = "CoalGen_eps ~ IRT_lag1 (RegYr)",    f = log_Gen_Coal_eps ~ z_irt_lag1 | State + CensusRegion^Year,dat = d_lag, tr = "z_irt_lag1"),
    list(spec = "WindSolarSh ~ IRT_lag1 (RegYr)",    f = Gen_WindSolar_Share ~ z_irt_lag1 | State + CensusRegion^Year, dat = d_lag, tr = "z_irt_lag1"),
    list(spec = "ElecPrice ~ IRT_lag1 (RegYr)",      f = log_Price_Elec ~ z_irt_lag1 | State + CensusRegion^Year,  dat = d_lag, tr = "z_irt_lag1"),
    list(spec = "EnergyInt ~ IRT_lag1 (RegYr)",      f = log_EnergyInt ~ z_irt_lag1 | State + CensusRegion^Year,   dat = d_lag, tr = "z_irt_lag1"),
    # Politics -> IRT regressions (standardized z_irt so scale is strictly comparable across all 25 LOO runs!)
    list(spec = "z_IRT ~ UnifiedDem_lag1 (RegYr)",   f = z_irt ~ UnifiedDem_lag1 | State + CensusRegion^Year,      dat = d,     tr = "UnifiedDem_lag1"),
    list(spec = "z_IRT ~ UnifiedRep_lag1 (RegYr)",   f = z_irt ~ UnifiedRep_lag1 | State + CensusRegion^Year,      dat = d,     tr = "UnifiedRep_lag1"),
    list(spec = "z_IRT ~ Ideology_lag1 (RegYr)",     f = z_irt ~ Ideology_lag1 | State + CensusRegion^Year,        dat = d,     tr = "Ideology_lag1"),
    list(spec = "z_IRT ~ Ideology_lag1 (StateYr)",   f = z_irt ~ Ideology_lag1 | State + Year,                     dat = d,     tr = "Ideology_lag1"),
    list(spec = "d_IRT ~ UnifiedDem_lag1 (RegYr)",   f = d_irt ~ UnifiedDem_lag1 | State + CensusRegion^Year,      dat = d_lag, tr = "UnifiedDem_lag1"),
    list(spec = "d_IRT ~ Ideology_lag1 (RegYr)",     f = d_irt ~ Ideology_lag1 | State + CensusRegion^Year,        dat = d_lag, tr = "Ideology_lag1")
  )

  map_dfr(specs, function(s) {
    m <- feols(s$f, data = s$dat, vcov = ~State)
    ct <- coeftable(m)
    tibble(
      dropped_policy = label,
      spec = s$spec,
      n = nobs(m),
      est = ct[s$tr, "Estimate"],
      se  = ct[s$tr, "Std. Error"],
      t_stat = ct[s$tr, "t value"],
      p_val = ct[s$tr, "Pr(>|t|)"],
      mean_irt_sd = mean(d$irt_sd, na.rm = TRUE)
    )
  })
}

cat("\nRunning 26 IRT suites (Baseline + 25 Leave-One-Policy-Out) strictly on 40 Discovery states <= 2016...\n")
full_irt <- summarize_posterior(all_rds[["BASELINE_FULL"]])

# Also compute correlation of each LOO IRT with full IRT (overall & within-state!)
corr_list <- list()
loo_results <- list()

for (nm in names(all_rds)) {
  irt_cur <- if (nm == "BASELINE_FULL") full_irt else summarize_posterior(all_rds[[nm]])
  # correlation with full
  m_c <- inner_join(full_irt %>% select(State, Year, full = irt_mean),
                    irt_cur %>% select(State, Year, cur = irt_mean),
                    by = c("State", "Year")) %>%
    group_by(State) %>%
    mutate(full_w = full - mean(full), cur_w = cur - mean(cur)) %>%
    ungroup()
  corr_list[[nm]] <- tibble(
    dropped_policy = nm,
    cor_overall = cor(m_c$full, m_c$cur, use = "complete.obs"),
    cor_within  = cor(m_c$full_w, m_c$cur_w, use = "complete.obs"),
    mean_post_sd = mean(irt_cur$irt_sd, na.rm = TRUE)
  )
  loo_results[[nm]] <- run_suite(irt_cur, nm)
}

corr_tbl <- bind_rows(corr_list) %>% arrange(cor_within)
res_tbl  <- bind_rows(loo_results)

# Compare every LOO against BASELINE_FULL
base_tbl <- res_tbl %>%
  filter(dropped_policy == "BASELINE_FULL") %>%
  select(spec, base_est = est, base_se = se, base_t = t_stat, base_p = p_val)

comp_tbl <- res_tbl %>%
  left_join(base_tbl, by = "spec") %>%
  left_join(corr_tbl, by = "dropped_policy") %>%
  mutate(
    abs_diff = est - base_est,
    pct_change = 100 * (est - base_est) / abs(base_est),
    sig_flip_05 = (p_val < 0.05) != (base_p < 0.05),
    sig_flip_10 = (p_val < 0.10) != (base_p < 0.10)
  )

write_csv(comp_tbl, file.path(out_dir, "hunt14_angleC_irt_loo_audit.csv"))
write_csv(corr_tbl, file.path(out_dir, "hunt14_angleC_irt_loo_correlations.csv"))

cat("\n=== BASELINE FULL IRT RESULTS (Discovery 40 states <= 2016) ===\n")
print(base_tbl, n = 20, width = 140)

cat("\n=== LOO CORRELATIONS WITH FULL IRT (LOWEST WITHIN-STATE CORRELATIONS FIRST) ===\n")
print(corr_tbl, n = 26, width = 140)

cat("\n=== BIGGEST LOO SHIFTS (|pct_change| >= 15% OR sig_flip_05) ===\n")
print(comp_tbl %>%
        filter(dropped_policy != "BASELINE_FULL", abs(pct_change) >= 15 | sig_flip_05) %>%
        arrange(desc(abs(pct_change))) %>%
        select(spec, dropped_policy, base_est, est, pct_change, base_t, t_stat, sig_flip_05),
      n = 60, width = 160)

# Summary range across all 25 LOO models per specification
range_tbl <- comp_tbl %>%
  filter(dropped_policy != "BASELINE_FULL") %>%
  group_by(spec, base_est, base_t, base_p) %>%
  summarise(
    min_est = min(est),
    max_est = max(est),
    min_pol = dropped_policy[which.min(est)],
    max_pol = dropped_policy[which.max(est)],
    max_abs_pct_shift = max(abs(pct_change)),
    n_sig05_flips = sum(sig_flip_05),
    .groups = "drop"
  ) %>%
  arrange(desc(max_abs_pct_shift))
cat("\n=== RANGE SUMMARY ACROSS ALL 25 LOO SCORES ===\n")
print(range_tbl, n = 20, width = 160)
write_csv(range_tbl, file.path(out_dir, "hunt14_angleC_irt_loo_summary.csv"))
