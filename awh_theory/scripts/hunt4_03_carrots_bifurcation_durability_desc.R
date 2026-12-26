#!/usr/bin/env Rscript
# hunt4_03_carrots_bifurcation_durability_desc.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery")
# Territories 2, 3, and 4: Carrots vs Sticks, 1998-2026 Bifurcation, and Complete 29-Year Durability Audit

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
})

panel_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds"
out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs"

df <- readRDS(panel_path) %>%
  filter(split == "discovery")

# HARD QUARANTINE ASSERTIONS
stopifnot(
  all(df$split == "discovery"),
  n_distinct(df$abb) == 35,
  !"DC" %in% df$abb,
  nrow(df) == 35 * 29
)

# ==============================================================================
# TERRITORY 2: CARROTS VS STICKS (IRA CPRG 2024 vs GAS PREEMPTION)
# ==============================================================================
cat("======================================================================\n")
cat("TERRITORY 2: CARROTS VS STICKS (IRA CPRG vs GAS PREEMPTION, DISC 35)\n")
cat("======================================================================\n")

# Inspect year-by-year trajectory of climate_action_plan_* variables
cap_yr <- df %>%
  filter(year >= 2018) %>%
  group_by(year) %>%
  summarise(
    cap_21 = sum(climate_action_plan_21 == 1, na.rm = TRUE),
    cap_state_init = sum(climate_action_plan_state_initiated == 1, na.rm = TRUE),
    cap_incl_cprg = sum(climate_action_plan_incl_cprg == 1, na.rm = TRUE),
    cprg_only = sum(climate_action_plan_incl_cprg == 1 & climate_action_plan_state_initiated == 0, na.rm = TRUE),
    .groups = "drop"
  )
cat("--- CAP & CPRG COUNTS 2018-2026 (Discovery 35) ---\n")
print(cap_yr)

# State-level classification in 2024-2026
cprg_df <- df %>%
  filter(year == 2024) %>%
  select(abb, state_name, census_region, CensusDivision,
         cap_state_24 = climate_action_plan_state_initiated,
         cap_cprg_24 = climate_action_plan_incl_cprg,
         pre21_Ideology, Base_Ideology, pre21_UnifiedRep, pre21_UnifiedDem,
         pre21_MassCultCon, pre21_MassEconCon, pre21_Polarization, pre21_PolicyLib,
         PctUrban_2020, EverDeregulated,
         res_gas_share_24 = res_gas_share,
         sh_mining_og_24 = sh_realgdp_mining_og,
         gdp_pc_24 = gdp_real2017_percapita_usd,
         pop_24 = pop,
         elec_price_res_24 = electricityprice_res_real2024,
         co2_elec_pc_24 = co2_elec_percapita_mt,
         co2_tot_pc_24 = co2totaleia_percapita_mt) %>%
  left_join(
    df %>%
      group_by(abb) %>%
      summarise(
        ever_preempt = as.integer(any(gas_preemption_audited == 1)),
        preempt_yr = ifelse(any(gas_preemption_audited == 1), min(year[gas_preemption_audited == 1]), NA_real_),
        cap_state_26 = climate_action_plan_state_initiated[year == 2026],
        cap_cprg_26 = climate_action_plan_incl_cprg[year == 2026],
        irt_2020 = irt_audited_2026[year == 2020],
        irt_2026 = irt_audited_2026[year == 2026],
        pre21_policy_social = mean(policy_updated_social[year %in% 2018:2020], na.rm = TRUE),
        pre21_policy_econ = mean(policy_updated_economic[year %in% 2018:2020], na.rm = TRUE),
        res_gas_19 = res_gas_share[year == 2019],
        sh_mining_19 = sh_realgdp_mining_og[year == 2019],
        .groups = "drop"
      ),
    by = "abb"
  ) %>%
  mutate(
    cprg_group = case_when(
      cap_state_24 == 1 ~ "1_StateInit_CAP",
      cap_cprg_24 == 1 & cap_state_24 == 0 ~ "2_CPRG_Only_Taker",
      cap_cprg_24 == 0 ~ "3_CPRG_Refuser",
      TRUE ~ "Other"
    ),
    cprg_2x2 = paste0(cprg_group, "__Preempt=", ever_preempt),
    pre21_UnifiedRep_inclNE = ifelse(abb == "NE", 1, pre21_UnifiedRep)
  )

# Check if 2024 vs 2026 differs for cap_cprg
cat("\nCheck any 2024 vs 2026 changes in CAP/CPRG:\n")
print(cprg_df %>% filter(cap_state_24 != cap_state_26 | cap_cprg_24 != cap_cprg_26) %>%
        select(abb, cap_state_24, cap_state_26, cap_cprg_24, cap_cprg_26))

cat("\n--- 3x2 TABLE: CAP/CPRG STATUS vs GAS PREEMPTION (Discovery 35) ---\n")
print(table(CAP_CPRG = cprg_df$cprg_group, Preempt = cprg_df$ever_preempt))

cat("\n--- 2x2 TABLE AMONG NON-STATE-INITIATED CAP STATES: TOOK CPRG vs REFUSED CPRG x PREEMPT ---\n")
no_init <- cprg_df %>% filter(cap_state_24 == 0)
print(table(Took_CPRG = no_init$cap_cprg_24, Preempt = no_init$ever_preempt))

cat("\n--- COMPLETE STATE LIST BY CELL ---\n")
for (g in sort(unique(cprg_df$cprg_2x2))) {
  sub <- cprg_df %>% filter(cprg_2x2 == g) %>% arrange(desc(pre21_Ideology))
  cat(sprintf("\n[%s] (n=%d): %s\n", g, nrow(sub), paste(sub$abb, collapse = ", ")))
  print(sub %>% select(abb, preempt_yr, pre21_UnifiedRep, pre21_Ideology, pre21_MassCultCon,
                       pre21_MassEconCon, pre21_Polarization, sh_mining_19, gdp_pc_24, pop_24, irt_2020),
        n = 20, width = 160)
}

# Compare CPRG Refusers vs "Take Carrot + Preempt" (Dual Federalists)
dual_vs_ref <- cprg_df %>%
  filter((cprg_group == "2_CPRG_Only_Taker" & ever_preempt == 1) | cprg_group == "3_CPRG_Refuser") %>%
  mutate(refused = as.integer(cprg_group == "3_CPRG_Refuser"))

comp_vars <- c("pre21_Ideology", "Base_Ideology", "pre21_MassCultCon", "pre21_MassEconCon",
               "pre21_Polarization", "pre21_PolicyLib", "pre21_policy_social", "pre21_policy_econ",
               "sh_mining_19", "res_gas_19", "PctUrban_2020", "gdp_pc_24", "pop_24",
               "elec_price_res_24", "co2_tot_pc_24", "irt_2020", "preempt_yr")

cat("\n--- COMPARISON: CPRG REFUSERS vs TAKE-CARROT+PREEMPT STATES ---\n")
comp_tbl <- lapply(comp_vars, function(v) {
  x1 <- dual_vs_ref[[v]][dual_vs_ref$refused == 1]
  x0 <- dual_vs_ref[[v]][dual_vs_ref$refused == 0]
  x1 <- x1[!is.na(x1)]; x0 <- x0[!is.na(x0)]
  p_w <- if (length(x1) >= 2 && length(x0) >= 2) suppressWarnings(wilcox.test(x1, x0)$p.value) else NA_real_
  p_t <- if (length(x1) >= 2 && length(x0) >= 2 && (sd(x1) > 0 || sd(x0) > 0)) suppressWarnings(t.test(x1, x0)$p.value) else NA_real_
  tibble(
    var = v,
    n_refuse = length(x1),
    mean_refuse = mean(x1),
    median_refuse = median(x1),
    n_dual = length(x0),
    mean_dual = mean(x0),
    median_dual = median(x0),
    diff = mean(x1) - mean(x0),
    p_wilcox = p_w,
    p_welch = p_t
  )
}) %>% bind_rows()
print(comp_tbl %>% arrange(p_wilcox), n = 30, width = 160)

write_csv(cprg_df, file.path(out_dir, "hunt4_carrots_vs_sticks_states_discovery35.csv"))
write_csv(comp_tbl, file.path(out_dir, "hunt4_carrots_vs_sticks_comparison.csv"))

# ==============================================================================
# TERRITORY 3: 1998-2026 BIFURCATION OF AMERICAN CLIMATE FEDERALISM
# ==============================================================================
cat("\n======================================================================\n")
cat("TERRITORY 3: 1998-2026 BIFURCATION & CONVERGENCE VS TWO CLUBS (DISC 35)\n")
cat("======================================================================\n")

# Helper functions: Sarle's bimodality coefficient, 1D 2-component GMM EM, Ashman's D
sarle_bc <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 4 || sd(x) == 0) return(NA_real_)
  m <- mean(x); s <- sd(x)
  # Sample skewness (g1) and excess kurtosis (g2)
  m3 <- mean((x - m)^3)
  m4 <- mean((x - m)^4)
  g1 <- m3 / (s^3) * (n^2 / ((n - 1) * (n - 2))) # adjusted Fisher-Pearson
  # Standard sample excess kurtosis G2
  k_excess <- (n * (n + 1) / ((n - 1) * (n - 2) * (n - 3))) * sum(((x - m) / s)^4) -
    (3 * (n - 1)^2 / ((n - 2) * (n - 3)))
  denom <- k_excess + (3 * (n - 1)^2 / ((n - 2) * (n - 3)))
  (g1^2 + 1) / denom
}

skew_val <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) < 3 || sd(x) == 0) return(NA_real_)
  mean(((x - mean(x)) / sd(x))^3)
}

# Clean 1D 2-component Gaussian mixture via EM (multiple starts) -> BIC_1 - BIC_2 & Ashman's D
gmm2_test <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 10 || sd(x) == 0) return(c(bic_diff = NA_real_, ashman_d = NA_real_, mu_gap = NA_real_, pi1 = NA_real_))
  # 1-component Gaussian
  ll1 <- sum(dnorm(x, mean(x), sqrt(mean((x - mean(x))^2)), log = TRUE))
  bic1 <- -2 * ll1 + 2 * log(n)
  
  best_ll2 <- -Inf
  best_par <- NULL
  qs <- quantile(x, c(0.2, 0.35, 0.65, 0.8))
  starts <- list(c(qs[1], qs[4]), c(qs[2], qs[3]), c(min(x) + 0.2 * diff(range(x)), max(x) - 0.2 * diff(range(x))))
  for (st in starts) {
    mu <- sort(as.numeric(st))
    sd_v <- rep(sd(x) * 0.5, 2)
    pi_v <- c(0.5, 0.5)
    for (iter in 1:150) {
      d1 <- pi_v[1] * dnorm(x, mu[1], pmax(sd_v[1], 1e-3))
      d2 <- pi_v[2] * dnorm(x, mu[2], pmax(sd_v[2], 1e-3))
      tot <- d1 + d2 + 1e-300
      r1 <- d1 / tot; r2 <- d2 / tot
      n1 <- sum(r1); n2 <- sum(r2)
      if (n1 < 2 || n2 < 2) break
      pi_v <- c(n1 / n, n2 / n)
      mu <- c(sum(r1 * x) / n1, sum(r2 * x) / n2)
      sd_v <- c(sqrt(sum(r1 * (x - mu[1])^2) / n1 + 1e-4),
                sqrt(sum(r2 * (x - mu[2])^2) / n2 + 1e-4))
    }
    ll2 <- sum(log(pi_v[1] * dnorm(x, mu[1], pmax(sd_v[1], 1e-3)) +
                     pi_v[2] * dnorm(x, mu[2], pmax(sd_v[2], 1e-3)) + 1e-300))
    if (ll2 > best_ll2) {
      best_ll2 <- ll2
      best_par <- list(mu = mu, sd = sd_v, pi = pi_v)
    }
  }
  bic2 <- -2 * best_ll2 + 5 * log(n)
  ord <- order(best_par$mu)
  mu <- best_par$mu[ord]; sd_v <- best_par$sd[ord]; pi_v <- best_par$pi[ord]
  ashman_d <- sqrt(2) * abs(mu[2] - mu[1]) / sqrt(sd_v[1]^2 + sd_v[2]^2)
  c(bic_diff = bic1 - bic2, ashman_d = ashman_d, mu_gap = mu[2] - mu[1], pi1 = pi_v[1])
}

# Assign partisan terciles on Discovery 35 (fixed across 1998-2026)
st_terc <- df %>%
  filter(year == 2020) %>%
  mutate(
    base_ideo_terc = ntile(Base_Ideology, 3),   # 1=Blue, 2=Mid, 3=Red
    pre21_ideo_terc = ntile(pre21_Ideology, 3)  # 1=Blue, 2=Mid, 3=Red
  ) %>%
  select(abb, base_ideo_terc, pre21_ideo_terc)

df_t <- df %>% left_join(st_terc, by = "abb")

dist_vars <- c(
  "irt_audited_2026",
  "policy_count_binding",
  "policy_count_elec_binding",
  "x_rps_binding_audited",
  "lbnl_rps_effective_target_pct",
  "ln_co2_elec_pc",
  "ln_co2_total_pc",
  "wind_plus_solar_pct",
  "coalgen_pct"
)

dist_rows <- lapply(dist_vars, function(v) {
  lapply(1998:2026, function(yr) {
    sub <- df_t %>% filter(year == yr, !is.na(.data[[v]]))
    if (nrow(sub) < 20) return(NULL)
    x <- sub[[v]]
    gm <- gmm2_test(x)
    # Red-Blue gaps
    gap_base <- mean(x[sub$base_ideo_terc == 1]) - mean(x[sub$base_ideo_terc == 3]) # Blue minus Red
    gap_pre21 <- mean(x[sub$pre21_ideo_terc == 1]) - mean(x[sub$pre21_ideo_terc == 3])
    sd_blue_pre21 <- sd(x[sub$pre21_ideo_terc == 1])
    sd_red_pre21  <- sd(x[sub$pre21_ideo_terc == 3])
    mean_blue_pre21 <- mean(x[sub$pre21_ideo_terc == 1])
    mean_red_pre21  <- mean(x[sub$pre21_ideo_terc == 3])
    r2_base <- if (sd(x) > 0) summary(lm(x ~ sub$Base_Ideology))$r.squared else NA_real_
    r2_pre21 <- if (sd(x) > 0) summary(lm(x ~ sub$pre21_Ideology))$r.squared else NA_real_
    slope_pre21 <- if (sd(x) > 0) coef(lm(x ~ sub$pre21_Ideology))[2] else NA_real_
    
    tibble(
      var = v, year = yr, n = nrow(sub),
      mean = mean(x), median = median(x), sd = sd(x),
      iqr = IQR(x),
      p90_p10 = as.numeric(quantile(x, 0.9) - quantile(x, 0.1)),
      skew = skew_val(x),
      sarle_bc = sarle_bc(x),
      gmm_bic1_minus_bic2 = gm["bic_diff"],
      ashman_d = gm["ashman_d"],
      gmm_mu_gap = gm["mu_gap"],
      blue_minus_red_base = gap_base,
      blue_minus_red_pre21 = gap_pre21,
      mean_blue_pre21 = mean_blue_pre21,
      mean_red_pre21 = mean_red_pre21,
      sd_blue_pre21 = sd_blue_pre21,
      sd_red_pre21 = sd_red_pre21,
      r2_base_ideo = r2_base,
      r2_pre21_ideo = r2_pre21,
      slope_pre21_ideo = slope_pre21
    )
  }) %>% bind_rows()
}) %>% bind_rows()

write_csv(dist_rows, file.path(out_dir, "hunt4_bifurcation_yearly_discovery35.csv"))

cat("\n--- irt_audited_2026 DISTRIBUTIONAL DYNAMICS (1998-2026, Discovery 35) ---\n")
print(dist_rows %>%
        filter(var == "irt_audited_2026") %>%
        select(year, mean, sd, iqr, p90_p10, sarle_bc, gmm_bic1_minus_bic2, ashman_d,
               blue_minus_red_pre21, mean_blue_pre21, mean_red_pre21, sd_blue_pre21, sd_red_pre21, r2_pre21_ideo, r2_base_ideo),
      n = 30, width = 180)

cat("\n--- MILESTONE YEARS ACROSS ALL BIFURCATION VARIABLES (1998/2000, 2008, 2014, 2020, 2024/2026) ---\n")
print(dist_rows %>%
        filter(year %in% c(1998, 2000, 2008, 2014, 2020, 2024, 2026)) %>%
        select(var, year, mean, sd, p90_p10, sarle_bc, ashman_d, blue_minus_red_pre21, r2_pre21_ideo),
      n = 70, width = 160)

# ==============================================================================
# TERRITORY 4: COMPLETE 29-YEAR POLICY DURABILITY & RETRENCHMENT AUDIT (ALL 25 POLICIES)
# ==============================================================================
cat("\n======================================================================\n")
cat("TERRITORY 4: COMPLETE 29-YEAR TRANSITION AUDIT (ALL 25 POLICIES + FLAGS)\n")
cat("======================================================================\n")

# Exact list of all 25 audited policies + companion indicators
# Note: we check BOTH primary policy variables and companion flags transparently!
audit_policies <- c(
  "w4_rps_audited",
  "x_rps_binding_audited",
  "lbnl_rps_effective_target_pct",
  "environment_ghg_cap_audited",
  "ghg_standards_audited",
  "w_ghg_targets_audited",
  "w_ee_21",
  "x_eers",
  "w_low_income_ee_21",
  "w4_electric_decoupling_21",
  "w4_gas_decoupling_21",
  "community_solar",
  "netmeter_yearadopted_21",
  "net_billing_shifted",
  "pace_21",
  "w_Environment_Solar_TaxCredit_21",
  "w_mgpo_21",
  "environment_CA_car_emissions_standards_21",
  "acc2_zev_mandate",
  "acc2_state_pause_2526",
  "gas_preemption_audited",
  "gas_preemption_incl_wa_i2066",
  "z_gasoline_tax_nominal",
  "z_gasoline_tax_real_cpi",
  "w_complete_streets_21",
  "public_building_standards_audited",
  "climate_action_plan_state_initiated",
  "climate_action_plan_incl_cprg",
  "environment_publicbenefit_funds_21",
  "fgd_21",
  "w_gg_rr_21",
  "w_environment_state_nepas_21"
)

trans_summary <- list()
down_log <- list()
up_log <- list()

for (p in audit_policies) {
  sub <- df %>%
    select(abb, year, val = all_of(p), pre21_Ideology, UnifiedRep, Ideology) %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(
      prev_val = dplyr::lag(val, 1),
      prev_yr  = dplyr::lag(year, 1),
      diff_val = val - prev_val
    ) %>%
    ungroup() %>%
    filter(!is.na(val), !is.na(prev_val), year == prev_yr + 1)
  
  # For continuous policies (gas tax, x_rps, x_eers, lbnl), use small tolerance 1e-6
  eps <- 1e-6
  ups <- sub %>% filter(diff_val > eps)
  downs <- sub %>% filter(diff_val < -eps)
  
  # Ever active states & active policy-state-years (where lagged val > 0, i.e., at risk of downward transition)
  at_risk <- sub %>% filter(prev_val > eps)
  ever_act_states <- df %>%
    group_by(abb) %>%
    summarise(ever = any(!is.na(.data[[p]]) & .data[[p]] > eps), .groups = "drop") %>%
    summarise(n = sum(ever)) %>% pull(n)
  
  states_with_down <- n_distinct(downs$abb)
  states_full_repeal <- n_distinct(downs$abb[downs$val <= eps])
  
  trans_summary[[p]] <- tibble(
    policy = p,
    min_yr = min(sub$prev_yr),
    max_yr = max(sub$year),
    n_ever_active_states = ever_act_states,
    at_risk_state_yrs = nrow(at_risk),
    n_up_events = nrow(ups),
    n_down_events = nrow(downs),
    n_full_repeal_events = sum(downs$val <= eps),
    n_states_any_down = states_with_down,
    n_states_full_repeal = states_full_repeal,
    down_per_100_active_yrs = ifelse(nrow(at_risk) > 0, round(100 * nrow(downs) / nrow(at_risk), 2), NA_real_),
    pct_ever_states_down = ifelse(ever_act_states > 0, round(100 * states_with_down / ever_act_states, 1), NA_real_)
  )
  
  # Log discrete downward transitions (skip z_gasoline_tax_real_cpi annual inflation erosion from line-by-line dump; summarize separately)
  if (nrow(downs) > 0 && p != "z_gasoline_tax_real_cpi") {
    down_log[[p]] <- downs %>%
      transmute(policy = p, abb, year, prev_val = round(prev_val, 4), new_val = round(val, 4),
                diff = round(diff_val, 4), full_repeal = as.integer(val <= eps),
                UnifiedRep, pre21_Ideology = round(pre21_Ideology, 2))
  }
  if (nrow(ups) > 0 && !(p %in% c("z_gasoline_tax_real_cpi", "x_rps_binding_audited", "lbnl_rps_effective_target_pct"))) {
    up_log[[p]] <- ups %>%
      transmute(policy = p, abb, year, prev_val = round(prev_val, 4), new_val = round(val, 4),
                diff = round(diff_val, 4), pre21_Ideology = round(pre21_Ideology, 2))
  }
}

trans_tbl <- bind_rows(trans_summary)
down_tbl <- bind_rows(down_log)
up_tbl <- bind_rows(up_log)

cat("\n--- COMPLETE TRANSITION AUDIT TABLE (ALL 25 POLICIES + FLAGS, Discovery 35) ---\n")
print(trans_tbl, n = 40, width = 170)

cat("\n--- LINE-BY-LINE LOG OF ALL DISCRETE/NON-INFLATION DOWNWARD TRANSITIONS (Discovery 35) ---\n")
# Exclude lbnl_rps_effective_target_pct minor rounding/load-share wiggles from print; inspect separately
print(down_tbl %>% filter(!policy %in% c("lbnl_rps_effective_target_pct", "x_rps_binding_audited", "z_gasoline_tax_nominal")),
      n = 120, width = 150)

cat("\n--- DOWNWARD TRANSITIONS IN x_rps_binding_audited & z_gasoline_tax_nominal ---\n")
print(down_tbl %>% filter(policy %in% c("x_rps_binding_audited", "z_gasoline_tax_nominal")), n = 80, width = 150)

cat("\n--- ALSO CHECK POSITIVE EVENTS IN RETRENCHMENT FLAGS: net_billing_shifted & acc2_state_pause_2526 ---\n")
print(up_tbl %>% filter(policy %in% c("net_billing_shifted", "acc2_state_pause_2526")), n = 50, width = 150)

write_csv(trans_tbl, file.path(out_dir, "hunt4_durability_transitions_summary_discovery35.csv"))
write_csv(down_tbl, file.path(out_dir, "hunt4_durability_downward_log_discovery35.csv"))
write_csv(up_tbl, file.path(out_dir, "hunt4_durability_upward_log_discovery35.csv"))

cat("\nDONE hunt4_03_carrots_bifurcation_durability_desc.R\n")
