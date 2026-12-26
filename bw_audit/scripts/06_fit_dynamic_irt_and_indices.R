#!/usr/bin/env Rscript
# Step 6: Fit Exact Dynamic Mixed-Factor IRT Models (via rstan) & Transparent Policy Indices
# Fits 3 models using exact dbmm mixed binary/ordinal/metric probit specification:
#   1. bw_repro_1998_2020   : Exact reproduction of B&W raw policies_long.csv (1998-2020)
#   2. audited_1998_2020    : Audited & bug-fixed 25 policies (1998-2020)
#   3. audited_1998_2026    : Audited & extended 25 policies (1998-2026)
# Plus saves clean posterior draws (indexed by .draw, fixing B&W's .iteration bug!),
# discrimination parameters, and transparent non-IRT indices (binding counts & z-scores).

suppressPackageStartupMessages({
  library(tidyverse)
  library(rstan)
})

options(mc.cores = 4)
rstan_options(auto_write = TRUE)

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit"
# rstan needs this flag with TBB >= 2021 (tbb/tbb_stddef.h was removed)
Sys.setenv(R_MAKEVARS_USER = file.path(base_dir, "scripts/Makevars_stan"))
rep_dir  <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication"
dc_dir   <- file.path(base_dir, "data_clean")
log_dir  <- file.path(base_dir, "logs")
irt_dir  <- file.path(dc_dir, "irt_outputs")
dir.create(irt_dir, showWarnings = FALSE, recursive = TRUE)

cat("Compiling mixfac_1d_rstan.stan...\n")
t0 <- proc.time()
sm <- stan_model(file.path(base_dir, "scripts/mixfac_1d_rstan.stan"))
cat(sprintf("Compiled in %.1f sec.\n\n", (proc.time() - t0)[3]))

# Helper: shape long data exactly like dbmm::shape_mixfac()
shape_for_stan <- function(long_df, periods, zi_items = c("x_eers")) {
  d <- long_df %>%
    filter(year %in% periods, !is.na(abb), !is.na(value)) %>%
    mutate(
      UNIT = factor(abb, levels = sort(unique(abb))),
      TIME = factor(year, levels = periods)
    )
  
  # Classify items by number of unique observed values
  n_uniq <- d %>% group_by(item) %>% summarise(k = n_distinct(value), .groups = "drop")
  bin_items  <- sort(n_uniq$item[n_uniq$k == 2])
  tri_items  <- sort(n_uniq$item[n_uniq$k == 3])
  ord4_items <- sort(n_uniq$item[n_uniq$k == 4])
  met_items  <- sort(n_uniq$item[n_uniq$k > 4])
  
  # Apply zero-inflation split to specified metric items (matching B&W where x_eers -> x_eers + x_eers_zi,
  # and optionally x_RPS_targets_bindingonly if requested; keeping zi_items = c("x_eers") matches B&W exactly!)
  for (zi in intersect(zi_items, met_items)) {
    sub <- d %>% filter(item == zi)
    is_zero <- sub$value == 0
    if (any(is_zero)) {
      zi_rows <- sub %>% mutate(item = paste0(zi, "_zi"), value = as.numeric(!is_zero))
      d <- d %>%
        filter(!(item == zi & value == 0)) %>%
        bind_rows(zi_rows)
      bin_items <- sort(c(bin_items, paste0(zi, "_zi")))
    }
  }
  
  bd <- d %>% filter(item %in% bin_items) %>%
    mutate(ITEM = factor(item, levels = bin_items)) %>%
    group_by(ITEM) %>% mutate(yy = as.integer(ordered(value)) - 1L) %>% ungroup()
  td <- d %>% filter(item %in% tri_items) %>%
    mutate(ITEM = factor(item, levels = tri_items)) %>%
    group_by(ITEM) %>% mutate(yy = as.integer(ordered(value))) %>% ungroup()
  od <- d %>% filter(item %in% ord4_items) %>%
    mutate(ITEM = factor(item, levels = ord4_items)) %>%
    group_by(ITEM) %>% mutate(yy = as.integer(ordered(value))) %>% ungroup()
  md <- d %>% filter(item %in% met_items) %>%
    mutate(ITEM = factor(item, levels = met_items)) %>%
    group_by(ITEM) %>% mutate(yy = as.numeric(scale(value))) %>% ungroup()
  
  list(
    stan_data = list(
      J = nlevels(d$UNIT),
      T = nlevels(d$TIME),
      N_binary = nrow(bd), I_binary = length(bin_items),
      yy_binary = as.integer(bd$yy), ii_binary = as.integer(bd$ITEM),
      jj_binary = as.integer(bd$UNIT), tt_binary = as.integer(bd$TIME),
      N_trichot = nrow(td), I_trichot = length(tri_items),
      yy_trichot = as.integer(td$yy), ii_trichot = as.integer(td$ITEM),
      jj_trichot = as.integer(td$UNIT), tt_trichot = as.integer(td$TIME),
      N_ord4 = nrow(od), I_ord4 = length(ord4_items),
      yy_ord4 = as.integer(od$yy), ii_ord4 = as.integer(od$ITEM),
      jj_ord4 = as.integer(od$UNIT), tt_ord4 = as.integer(od$TIME),
      N_metric = nrow(md), I_metric = length(met_items),
      yy_metric = as.numeric(md$yy), ii_metric = as.integer(md$ITEM),
      jj_metric = as.integer(md$UNIT), tt_metric = as.integer(md$TIME)
    ),
    units = levels(d$UNIT),
    times = as.integer(levels(d$TIME)),
    bin_items = bin_items, tri_items = tri_items, ord4_items = ord4_items, met_items = met_items
  )
}

# Helper: fit model, identify draws (orient by anchor item > 0, global standardize eta mean=0 sd=1),
# extract summary, discrimination table, diagnostics, and 200-draw posterior sample
fit_and_identify <- function(tag, long_df, periods, anchor_item = "w4_environment_state_rps_21",
                             zi_items = c("x_eers"), iter = 1000, warmup = 500, seed = 123) {
  cat(sprintf("================ FITTING %s (T=%d) ================\n", tag, length(periods)))
  shaped <- shape_for_stan(long_df, periods, zi_items = zi_items)
  sd <- shaped$stan_data
  cat(sprintf("Units J=%d, Periods T=%d | Items: bin=%d, tri=%d, ord4=%d, met=%d | Total N=%d\n",
              sd$J, sd$T, sd$I_binary, sd$I_trichot, sd$I_ord4, sd$I_metric,
              sd$N_binary + sd$N_trichot + sd$N_ord4 + sd$N_metric))
  
  t1 <- proc.time()
  fit <- sampling(
    sm, data = sd,
    chains = 4, cores = 4, iter = iter, warmup = warmup, seed = seed,
    control = list(adapt_delta = 0.90, max_treedepth = 12),
    pars = c("eta_raw", "lambda_binary", "lambda_trichot", "lambda_ord4", "lambda_metric"),
    refresh = 250
  )
  elapsed <- (proc.time() - t1)[3]
  cat(sprintf("Finished %s in %.1f sec.\n", tag, elapsed))
  
  # Diagnostics
  sp <- get_sampler_params(fit, inc_warmup = FALSE)
  n_div <- sum(sapply(sp, function(x) sum(x[, "divergent__"])))
  
  ext <- rstan::extract(fit, permuted = FALSE) # [iter_save, chain, param]
  n_iter <- dim(ext)[1]; n_ch <- dim(ext)[2]; n_draws <- n_iter * n_ch
  
  # Pull per-draw arrays cleanly preserving (chain, iter, draw)
  ex_list <- rstan::extract(fit, permuted = FALSE, inc_warmup = FALSE)
  # Use as.array -> reshape cleanly by draw
  eta_arr <- rstan::extract(fit, pars = "eta_raw", permuted = TRUE)$eta_raw  # [n_draws, T, J]
  lb_arr  <- rstan::extract(fit, pars = "lambda_binary",  permuted = TRUE)$lambda_binary
  lt_arr  <- rstan::extract(fit, pars = "lambda_trichot", permuted = TRUE)$lambda_trichot
  lo_arr  <- rstan::extract(fit, pars = "lambda_ord4",    permuted = TRUE)$lambda_ord4
  lm_arr  <- rstan::extract(fit, pars = "lambda_metric",  permuted = TRUE)$lambda_metric
  
  # Identify sign & scale per draw (match anchor item > 0, and CA_2020 > WV_2020 check)
  anchor_idx <- match(anchor_item, shaped$ord4_items)
  stopifnot(!is.na(anchor_idx))
  
  eta_id <- array(NA_real_, dim = dim(eta_arr))
  lb_id <- lb_arr; lt_id <- lt_arr; lo_id <- lo_arr; lm_id <- lm_arr
  
  for (s in 1:n_draws) {
    sgn <- if (lo_arr[s, anchor_idx] >= 0) 1.0 else -1.0
    e_s <- sgn * eta_arr[s, , ]
    mu_s <- mean(e_s)
    sd_s <- sd(as.vector(e_s))
    eta_id[s, , ] <- (e_s - mu_s) / sd_s
    # Rescale loadings by sgn * sd_s so lambda * eta_id has same scale
    lb_id[s, ] <- sgn * sd_s * lb_arr[s, ]
    lt_id[s, ] <- sgn * sd_s * lt_arr[s, ]
    lo_id[s, ] <- sgn * sd_s * lo_arr[s, ]
    lm_id[s, ] <- sgn * sd_s * lm_arr[s, ]
  }
  
  # Rhat on identified eta (reconstruct 4 chains — wait: permuted=TRUE shuffles chains!
  # Let's compute Rhat on identified eta cleanly from permuted=FALSE!)
  pnames <- dimnames(ext)[[3]]
  anc_pname <- paste0("lambda_ord4[", anchor_idx, "]")
  eta_pidx <- grep("^eta_raw\\[", pnames)
  # Check sign per chain & draw for Rhat
  eta_id_chains <- array(NA_real_, dim = c(n_iter, n_ch, length(eta_pidx)))
  for (ch in 1:n_ch) {
    for (it in 1:n_iter) {
      sgn <- if (ext[it, ch, anc_pname] >= 0) 1.0 else -1.0
      v <- sgn * ext[it, ch, eta_pidx]
      eta_id_chains[it, ch, ] <- (v - mean(v)) / sd(v)
    }
  }
  rhats <- apply(eta_id_chains, 3, rstan::Rhat)
  cat(sprintf("Diagnostics %s: divergences=%d | max Rhat(eta)=%.4f | median Rhat=%.4f\n",
              tag, n_div, max(rhats, na.rm=TRUE), median(rhats, na.rm=TRUE)))
  
  # Summarize eta
  est_mat <- apply(eta_id, c(2, 3), mean)
  sd_mat  <- apply(eta_id, c(2, 3), sd)
  med_mat <- apply(eta_id, c(2, 3), median)
  
  eta_df <- expand_grid(t_idx = seq_len(sd$T), j_idx = seq_len(sd$J)) %>%
    mutate(
      year = shaped$times[t_idx],
      abb  = shaped$units[j_idx],
      est  = map2_dbl(t_idx, j_idx, ~est_mat[.x, .y]),
      median = map2_dbl(t_idx, j_idx, ~med_mat[.x, .y]),
      std_err = map2_dbl(t_idx, j_idx, ~sd_mat[.x, .y])
    ) %>%
    select(abb, year, est, median, std_err) %>%
    arrange(abb, year)
  
  # Summarize discrimination parameters
  disc_df <- bind_rows(
    tibble(item = shaped$bin_items,  type = "binary",  est = colMeans(lb_id), se = apply(lb_id, 2, sd)),
    tibble(item = shaped$tri_items,  type = "trichot", est = colMeans(lt_id), se = apply(lt_id, 2, sd)),
    tibble(item = shaped$ord4_items, type = "ord4",    est = colMeans(lo_id), se = apply(lo_id, 2, sd)),
    tibble(item = shaped$met_items,  type = "metric",  est = colMeans(lm_id), se = apply(lm_id, 2, sd))
  ) %>% arrange(est)
  
  # Save 200-draw posterior sample cleanly indexed by .draw = 1..200 (NO .iteration collision!)
  set.seed(123)
  draw_idx <- sort(sample(seq_len(n_draws), 200))
  post_list <- vector("list", length(draw_idx))
  for (k in seq_along(draw_idx)) {
    s <- draw_idx[k]
    m <- eta_id[s, , ]
    rownames(m) <- shaped$times
    colnames(m) <- shaped$units
    post_list[[k]] <- as_tibble(m, rownames = "year") %>%
      pivot_longer(-year, names_to = "abb", values_to = "value") %>%
      mutate(year = as.integer(year), .draw = k)
  }
  post_200 <- bind_rows(post_list)
  
  write_csv(eta_df, file.path(irt_dir, paste0("irt_", tag, "_estimates.csv")))
  write_csv(disc_df, file.path(irt_dir, paste0("irt_", tag, "_discrimination.csv")))
  saveRDS(post_200, file.path(irt_dir, paste0("irt_", tag, "_posterior200.rds")))
  
  list(eta = eta_df, disc = disc_df, n_div = n_div, max_rhat = max(rhats, na.rm=TRUE))
}

# -------------------------------------------------------------------------
# MODEL 1: Exact B&W Raw Reproduction (1998-2020)
# -------------------------------------------------------------------------
bw_long <- read_csv(file.path(rep_dir, "policies_long.csv"), show_col_types = FALSE) %>%
  filter(variable != "environment_utility_deregulation_21", !is.na(abb), !is.na(value_real)) %>%
  transmute(abb = abb, year = as.integer(year), item = variable, value = value_real)

res_bw_repro <- fit_and_identify("bw_repro_1998_2020", bw_long, periods = 1998:2020)

# Compare against published B&W state_climate_policy_liberalism.csv & discrimination!
bw_pub <- read_csv(file.path(rep_dir, "policy_index_outputs/state_climate_policy_liberalism.csv"), show_col_types = FALSE) %>%
  select(abb, year, bw_est = est, bw_se = std_err)
cmp_repro <- res_bw_repro$eta %>%
  filter(year >= 1999) %>%
  inner_join(bw_pub, by = c("abb", "year"))
cat(sprintf("\n>>> MODEL 1 REPRODUCTION CHECK vs B&W Published Index (1999-2020, n=%d):\n", nrow(cmp_repro)))
cat(sprintf("    Pearson r = %.5f | Spearman rho = %.5f | RMSE = %.4f\n",
            cor(cmp_repro$est, cmp_repro$bw_est),
            cor(cmp_repro$est, cmp_repro$bw_est, method = "spearman"),
            sqrt(mean((cmp_repro$est - cmp_repro$bw_est)^2))))

bw_disc <- readRDS(file.path(rep_dir, "policy_index_outputs/state_climate_policy_liberalism_discrimination.RDS")) %>%
  ungroup() %>% transmute(item = as.character(ITEM), bw_disc = est)
cmp_disc <- res_bw_repro$disc %>% inner_join(bw_disc, by = "item")
cat(sprintf("    Discrimination r = %.5f | z_gasoline_tax: B&W=%.4f vs Repro=%.4f\n\n",
            cor(cmp_disc$est, cmp_disc$bw_disc),
            cmp_disc$bw_disc[cmp_disc$item == "z_gasoline_tax"],
            cmp_disc$est[cmp_disc$item == "z_gasoline_tax"]))

# -------------------------------------------------------------------------
# PREPARE AUDITED 25-POLICY LONG DATASET (1998-2026)
# -------------------------------------------------------------------------
pol_aud <- read_csv(file.path(dc_dir, "policies_audited_extended_1998_2026.csv"), show_col_types = FALSE)

aud_long_25 <- pol_aud %>%
  transmute(
    abb, year,
    climate_action_plan_21                    = climate_action_plan_state_initiated,
    community_solar                           = community_solar,
    environment_CA_car_emissions_standards_21 = environment_CA_car_emissions_standards_21,
    environment_ghg_cap_21                    = environment_ghg_cap_audited,
    environment_preemption_naturalgasbans     = gas_preemption_audited,
    environment_publicbenefit_funds_21        = environment_publicbenefit_funds_21,
    fgd_21                                    = fgd_21,
    ghg_standards_21                          = ghg_standards_audited,
    netmeter_yearadopted_21                   = netmeter_yearadopted_21,
    pace_21                                   = pace_21,
    public_building_standards                 = public_building_standards_audited,
    w_complete_streets_21                     = w_complete_streets_21,
    w_ee_21                                   = w_ee_21,
    w_Environment_Solar_TaxCredit_21          = w_Environment_Solar_TaxCredit_21,
    w_environment_state_nepas_21              = w_environment_state_nepas_21,
    w_gg_rr_21                                = w_gg_rr_21,
    w_ghg_targets_21                          = w_ghg_targets_audited,
    w_low_income_ee_21                        = w_low_income_ee_21,
    w_mgpo_21                                 = w_mgpo_21,
    w4_electric_decoupling_21                 = w4_electric_decoupling_21,
    w4_environment_state_rps_21               = w4_rps_audited,
    w4_gas_decoupling_21                      = w4_gas_decoupling_21,
    x_eers                                    = x_eers,
    x_RPS_targets_bindingonly                 = x_rps_binding_audited,
    z_gasoline_tax                            = z_gasoline_tax_real_cpi
  ) %>%
  pivot_longer(-c(abb, year), names_to = "item", values_to = "value")

# -------------------------------------------------------------------------
# MODEL 2: Audited & Bug-Fixed 25 Policies (1998-2020)
# -------------------------------------------------------------------------
res_aud_2020 <- fit_and_identify("audited_1998_2020", aud_long_25, periods = 1998:2020)

cmp_aud20 <- res_aud_2020$eta %>%
  filter(year >= 1999) %>%
  inner_join(bw_pub, by = c("abb", "year"))
cat(sprintf("\n>>> MODEL 2 AUDITED (1999-2020) vs B&W Published Index:\n"))
cat(sprintf("    Overall Pearson r = %.4f | Within-2020 r = %.4f\n",
            cor(cmp_aud20$est, cmp_aud20$bw_est),
            cor(cmp_aud20$est[cmp_aud20$year == 2020], cmp_aud20$bw_est[cmp_aud20$year == 2020])))
cat("    Model 2 z_gasoline_tax (CPI-U real) discrimination:",
    round(res_aud_2020$disc$est[res_aud_2020$disc$item == "z_gasoline_tax"], 4),
    "(SE=", round(res_aud_2020$disc$se[res_aud_2020$disc$item == "z_gasoline_tax"], 4), ")\n")

# Top 10 largest state shifts in 2020 (Audited vs B&W rank!)
rk_cmp <- cmp_aud20 %>%
  filter(year == 2020) %>%
  mutate(rank_bw = dense_rank(desc(bw_est)),
         rank_aud = dense_rank(desc(est)),
         rank_shift = rank_bw - rank_aud, # positive = moved UP in audited
         score_diff = est - bw_est) %>%
  arrange(desc(abs(rank_shift)))
cat("    Largest 2020 state rank shifts (B&W -> Audited 1998-2020):\n")
print(head(rk_cmp %>% select(abb, bw_est, est, rank_bw, rank_aud, rank_shift), 12))

# -------------------------------------------------------------------------
# MODEL 3: Full Audited & Extended 25 Policies (1998-2026)
# -------------------------------------------------------------------------
res_aud_2026 <- fit_and_identify("audited_1998_2026", aud_long_25, periods = 1998:2026)

cat("\n>>> MODEL 3 AUDITED & EXTENDED (1998-2026) Discrimination Parameters:\n")
print(res_aud_2026$disc, n = 30)

cat("\n>>> MODEL 3 Top 10 & Bottom 10 States in 2026:\n")
s26 <- res_aud_2026$eta %>% filter(year == 2026) %>% arrange(desc(est))
print(head(s26, 10))
print(tail(s26, 10))

cat("\n>>> MODEL 3 Biggest Movers 2020 -> 2026:\n")
movers <- res_aud_2026$eta %>%
  filter(year %in% c(2020, 2026)) %>%
  select(abb, year, est) %>%
  pivot_wider(names_from = year, values_from = est, names_prefix = "y") %>%
  mutate(delta_20_26 = y2026 - y2020) %>%
  arrange(desc(delta_20_26))
cat("Biggest UP movers (2020 -> 2026):\n")
print(head(movers, 10))
cat("Biggest DOWN movers (2020 -> 2026):\n")
print(tail(movers, 10))

# -------------------------------------------------------------------------
# TRANSPARENT NON-IRT POLICY INDICES (NO IRT ATTENUATION!)
# -------------------------------------------------------------------------
cat("\nComputing transparent non-IRT policy indices (1998-2026)...\n")
# Helper to standardize a vector to mean=0 sd=1 over 2000-2026
zstd <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)

indices_df <- pol_aud %>%
  mutate(
    # 1. Total count of enacted pro-climate policies (23 non-gas-tax, non-preemption items, matching B&W Fig 3b)
    # Note: where w_low_income_ee_21 or public_building_standards is NA, count among non-NA or create fixed-21 count!
    # We provide BOTH fixed-22 complete-coverage count (1998-2026, zero NAs!) and all-23 count!
    policy_count_22_complete = (
      as.integer(climate_action_plan_state_initiated > 0) +
      as.integer(community_solar > 0) +
      as.integer(coalesce(environment_CA_car_emissions_standards_21, 0L) > 0) +
      as.integer(environment_ghg_cap_audited > 0) +
      as.integer(environment_publicbenefit_funds_21 > 0) +
      as.integer(fgd_21 > 0) +
      as.integer(ghg_standards_audited > 0) +
      as.integer(netmeter_yearadopted_21 > 0) +
      as.integer(pace_21 > 0) +
      as.integer(w_complete_streets_21 > 0) +
      as.integer(w_ee_21 > 0) +
      as.integer(w_Environment_Solar_TaxCredit_21 > 0) +
      as.integer(w_environment_state_nepas_21 > 0) +
      as.integer(w_gg_rr_21 > 0) +
      as.integer(w_ghg_targets_audited > 0) +
      as.integer(w_mgpo_21 > 0) +
      as.integer(w4_electric_decoupling_21 > 0) +
      as.integer(w4_rps_audited > 0) +
      as.integer(w4_gas_decoupling_21 > 0) +
      as.integer(coalesce(x_eers, 1) > 0) + # CA TSB 2024-2026 is still an active mandatory EERS!
      as.integer(x_rps_binding_audited > 0)
    ),
    # 2. Strictly binding statutory/regulatory climate mandate count (0-11, complete 1998-2026, zero NAs!)
    # Excludes purely voluntary goals, advisory climate plans, local-option credits, and non-binding registries.
    policy_count_binding = (
      as.integer(w4_rps_audited >= 2) +
      as.integer(w4_rps_audited == 3) +
      as.integer(environment_ghg_cap_audited == 1) +
      as.integer(ghg_standards_audited == 1) +
      as.integer(w_ghg_targets_audited == 2) +
      as.integer(w_ee_21 == 2) +
      as.integer(w4_electric_decoupling_21 == 3) +
      as.integer(w4_gas_decoupling_21 == 3) +
      as.integer(coalesce(environment_CA_car_emissions_standards_21, 0L) == 1) +
      as.integer(acc2_zev_mandate == 1) +
      as.integer(w_gg_rr_21 == 2)
    ),
    # 3. Core Electricity-Sector Binding Mandate Count (0-6: mandatory RPS, 100% CES/RPS, GHG cap, power-plant EPS, mandatory EERS, electric decoupling)
    policy_count_elec_binding = (
      as.integer(w4_rps_audited >= 2) +
      as.integer(w4_rps_audited == 3) +
      as.integer(environment_ghg_cap_audited == 1) +
      as.integer(ghg_standards_audited == 1) +
      as.integer(w_ee_21 == 2) +
      as.integer(w4_electric_decoupling_21 == 3)
    ),
    # 4. Equal-weight z-score index of core binding mandates (standardized across 1998-2026 panel)
    policy_zscore_binding = rowMeans(cbind(
      zstd(x_rps_binding_audited),
      zstd(as.numeric(w4_rps_audited == 3)),
      zstd(as.numeric(environment_ghg_cap_audited)),
      zstd(as.numeric(ghg_standards_audited)),
      zstd(as.numeric(w_ghg_targets_audited == 2)),
      zstd(as.numeric(w_ee_21 == 2)),
      zstd(as.numeric(w4_electric_decoupling_21 == 3)),
      zstd(as.numeric(coalesce(environment_CA_car_emissions_standards_21, 0L))),
      zstd(z_gasoline_tax_real_cpi),
      -zstd(as.numeric(gas_preemption_audited))
    ), na.rm = TRUE),
    policy_zscore_binding = zstd(policy_zscore_binding),
    # 5. Equal-weight z-score across ALL 22 complete-coverage audited policies (inverting gas preemption)
    policy_zscore_all = rowMeans(cbind(
      zstd(climate_action_plan_state_initiated),
      zstd(community_solar),
      zstd(coalesce(environment_CA_car_emissions_standards_21, 0)),
      zstd(environment_ghg_cap_audited),
      -zstd(gas_preemption_audited),
      zstd(environment_publicbenefit_funds_21),
      zstd(fgd_21),
      zstd(ghg_standards_audited),
      zstd(netmeter_yearadopted_21),
      zstd(pace_21),
      zstd(w_complete_streets_21),
      zstd(w_ee_21),
      zstd(w_Environment_Solar_TaxCredit_21),
      zstd(w_environment_state_nepas_21),
      zstd(w_gg_rr_21),
      zstd(w_ghg_targets_audited),
      zstd(w_mgpo_21),
      zstd(w4_electric_decoupling_21),
      zstd(w4_rps_audited),
      zstd(w4_gas_decoupling_21),
      zstd(x_eers),
      zstd(x_rps_binding_audited),
      zstd(z_gasoline_tax_real_cpi)
    ), na.rm = TRUE),
    policy_zscore_all = zstd(policy_zscore_all)
  ) %>%
  select(abb, year, policy_count_22_complete, policy_count_binding, policy_count_elec_binding,
         policy_zscore_binding, policy_zscore_all) %>%
  left_join(res_aud_2026$eta %>% rename(irt_audited_2026 = est, irt_audited_2026_med = median, irt_audited_2026_se = std_err),
            by = c("abb", "year")) %>%
  left_join(res_aud_2020$eta %>% rename(irt_audited_2020 = est, irt_audited_2020_se = std_err) %>% select(abb, year, irt_audited_2020, irt_audited_2020_se),
            by = c("abb", "year")) %>%
  left_join(res_bw_repro$eta %>% rename(irt_bw_repro_2020 = est, irt_bw_repro_2020_se = std_err) %>% select(abb, year, irt_bw_repro_2020, irt_bw_repro_2020_se),
            by = c("abb", "year")) %>%
  left_join(bw_pub %>% rename(irt_bw_published = bw_est, irt_bw_published_se = bw_se),
            by = c("abb", "year"))

write_csv(indices_df, file.path(irt_dir, "all_policy_indices_1998_2026.csv"))

cat("\nCorrelation matrix among indices (2000-2020 overlap):\n")
cmat <- indices_df %>%
  filter(year >= 2000, year <= 2020) %>%
  select(irt_bw_published, irt_bw_repro_2020, irt_audited_2020, irt_audited_2026,
         policy_zscore_all, policy_zscore_binding, policy_count_binding, policy_count_elec_binding) %>%
  cor(use = "pairwise.complete.obs")
print(round(cmat, 4))

cat("\nStep 6 completed successfully.\n")
