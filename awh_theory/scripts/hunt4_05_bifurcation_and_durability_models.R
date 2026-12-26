#!/usr/bin/env Rscript
# hunt4_05_bifurcation_and_durability_models.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery")
# Formal State+Year FE Bifurcation Models (Territory 3) & Policy Durability Theory Tests (Territory 4)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(lmtest)
  library(survival)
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
# TERRITORY 3A: FORMAL STATE + YEAR FE BIFURCATION EVENT STUDIES (POLICY vs OUTCOMES)
# ==============================================================================
cat("======================================================================\n")
cat("TERRITORY 3A: STATE + YEAR FE EVENT STUDIES (POLICY vs OUTCOMES)\n")
cat("======================================================================\n")

# Standardize Base_Ideology and pre21_Ideology across the 35 states (1 SD unit)
st_base <- df %>%
  filter(year == 2020) %>%
  transmute(
    abb,
    z_base_ideo = as.numeric(scale(Base_Ideology)),
    z_pre21_ideo = as.numeric(scale(pre21_Ideology)),
    base_terc = ntile(Base_Ideology, 3),    # 1=Blue, 2=Mid, 3=Red
    pre21_terc = ntile(pre21_Ideology, 3),  # 1=Blue, 2=Mid, 3=Red
    pre21_club = factor(ntile(pre21_Ideology, 3), levels = c(1, 2, 3), labels = c("Blue", "Purple", "Red")),
    base_club  = factor(ntile(Base_Ideology, 3),  levels = c(1, 2, 3), labels = c("Blue", "Purple", "Red"))
  )

dfp <- df %>%
  left_join(st_base, by = "abb") %>%
  mutate(
    era = case_when(
      year <= 2008 ~ "1_1998_2008",
      year <= 2014 ~ "2_2009_2014",
      year <= 2020 ~ "3_2015_2020",
      TRUE         ~ "4_2021_2026"
    ),
    era = factor(era, levels = c("1_1998_2008", "2_2009_2014", "3_2015_2020", "4_2021_2026"))
  )

# Estimand for every model below:
# Change in the cross-state slope of outcome Y on 1-SD conservative ideology (z_pre21_ideo or z_base_ideo)
# relative to reference era (1998-2008) or reference year (2000), absorbing state + year fixed effects
# and clustering SEs strictly by state (~abb).

outcomes_bif <- c(
  "irt_audited_2026",
  "policy_count_binding",
  "policy_count_elec_binding",
  "x_rps_binding_audited",
  "lbnl_rps_effective_target_pct",
  "wind_plus_solar_pct",
  "coalgen_pct",
  "ln_co2_elec_pc",
  "ln_co2_total_pc",
  "ln_co2_nonelec_pc",
  "ln_p_elec_res"
)

era_results <- list()
for (y in outcomes_bif) {
  for (idv in c("z_pre21_ideo", "z_base_ideo")) {
    sub <- dfp %>% filter(!is.na(.data[[y]]), !is.na(.data[[idv]]))
    fml <- as.formula(paste0(y, " ~ i(era, ", idv, ", ref = '1_1998_2008') | abb + year"))
    fit <- feols(fml, data = sub, cluster = ~abb)
    ct <- coeftest(fit)
    era_results[[paste(y, idv, sep = "__")]] <- tibble(
      outcome = y,
      ideo_var = idv,
      n_obs = fit$nobs,
      term = rownames(ct),
      estimate = ct[, 1],
      se = ct[, 2],
      t_stat = ct[, 3],
      p_val = ct[, 4]
    )
  }
}
era_tbl <- bind_rows(era_results)
write_csv(era_tbl, file.path(out_dir, "hunt4_bifurcation_era_twfe_discovery35.csv"))

cat("--- STATE + YEAR FE ERA INTERACTIONS: POLICY vs REAL OUTCOMES (z_pre21_ideo, ref=1998-2008) ---\n")
print(era_tbl %>%
        filter(ideo_var == "z_pre21_ideo") %>%
        mutate(era = gsub("era::(.*):z_pre21_ideo", "\\1", term)) %>%
        select(outcome, era, n_obs, estimate, se, p_val) %>%
        mutate(across(c(estimate, se, p_val), ~ round(.x, 4))),
      n = 50, width = 140)

cat("\n--- ROBUSTNESS WITH PREDETERMINED 1998-2000 Base_Ideology (z_base_ideo, ref=1998-2008) ---\n")
print(era_tbl %>%
        filter(ideo_var == "z_base_ideo") %>%
        mutate(era = gsub("era::(.*):z_base_ideo", "\\1", term)) %>%
        select(outcome, era, n_obs, estimate, se, p_val) %>%
        mutate(across(c(estimate, se, p_val), ~ round(.x, 4))),
      n = 50, width = 140)

# Year-by-year TWFE event study for key contrasts (2000 ref -> 2008, 2014, 2020, 2024/2026)
es_rows <- list()
for (y in c("irt_audited_2026", "policy_count_binding", "lbnl_rps_effective_target_pct",
            "wind_plus_solar_pct", "coalgen_pct", "ln_co2_elec_pc", "ln_co2_total_pc")) {
  sub <- dfp %>% filter(!is.na(.data[[y]]))
  fit <- feols(as.formula(paste0(y, " ~ i(year, z_pre21_ideo, ref = 2000) | abb + year")),
               data = sub, cluster = ~abb)
  ct <- coeftest(fit)
  es_rows[[y]] <- tibble(
    outcome = y,
    year = as.numeric(gsub("year::([0-9]+):z_pre21_ideo", "\\1", rownames(ct))),
    estimate = ct[, 1], se = ct[, 2], p_val = ct[, 4]
  )
}
es_tbl <- bind_rows(es_rows)
write_csv(es_tbl, file.path(out_dir, "hunt4_bifurcation_eventstudy_twfe_discovery35.csv"))

cat("\n--- YEAR-BY-YEAR TWFE SLOPE CHANGE vs YEAR 2000 (z_pre21_ideo, MILESTONE YEARS) ---\n")
print(es_tbl %>% filter(year %in% c(1998, 2004, 2008, 2012, 2014, 2018, 2020, 2022, 2024, 2026)) %>%
        mutate(across(c(estimate, se, p_val), ~ round(.x, 4))),
      n = 80, width = 140)

# ==============================================================================
# TERRITORY 3B: ONE-WAY RATCHET (1998-2019) vs BIDIRECTIONAL DIVERGENCE (2020-2026)
# ==============================================================================
cat("\n======================================================================\n")
cat("TERRITORY 3B: ADDITIONS vs REPEALS/PREEMPTIONS BY ERA & PARTISAN CLUB\n")
cat("======================================================================\n")

# Count exact discrete pro-climate additions, pro-climate retrenchments, and anti-climate preemptions across the 4 eras
# Use the 21 discrete pro-climate policy indicators (excluding continuous inflation-eroding gas tax & denominator-wiggling LBNL)
pro_discrete_cols <- c(
  "w4_rps_audited", "environment_ghg_cap_audited", "ghg_standards_audited",
  "w_ghg_targets_audited", "w_ee_21", "w4_electric_decoupling_21",
  "w4_gas_decoupling_21", "community_solar", "netmeter_yearadopted_21",
  "pace_21", "w_Environment_Solar_TaxCredit_21", "w_mgpo_21",
  "environment_CA_car_emissions_standards_21", "acc2_zev_mandate",
  "w_complete_streets_21", "public_building_standards_audited",
  "climate_action_plan_state_initiated", "environment_publicbenefit_funds_21",
  "fgd_21", "w_gg_rr_21", "w_environment_state_nepas_21"
)

# Compute state-year counts of discrete pro-climate UP transitions, DOWN transitions,
# plus anti-climate preemption UP, net-billing shifts UP, and ACC2 pauses UP
sy_moves <- dfp %>%
  arrange(abb, year) %>%
  select(abb, year, era, pre21_club, base_club, z_pre21_ideo, z_base_ideo, d_irt, d_policy_count_binding,
         all_of(pro_discrete_cols), gas_preemption_audited, net_billing_shifted, acc2_state_pause_2526)

# Compute rowwise UP/DOWN across the 21 discrete pro-climate indicators
up_mat <- matrix(0L, nrow = nrow(sy_moves), ncol = length(pro_discrete_cols))
dn_mat <- matrix(0L, nrow = nrow(sy_moves), ncol = length(pro_discrete_cols))
for (j in seq_along(pro_discrete_cols)) {
  col <- pro_discrete_cols[j]
  v <- sy_moves[[col]]
  lag_v <- ave(v, sy_moves$abb, FUN = function(x) c(NA, x[-length(x)]))
  up_mat[, j] <- as.integer(!is.na(v) & !is.na(lag_v) & (v > lag_v))
  dn_mat[, j] <- as.integer(!is.na(v) & !is.na(lag_v) & (v < lag_v))
}

sy_moves <- sy_moves %>%
  group_by(abb) %>%
  mutate(
    pro_up_21 = rowSums(up_mat[cur_group_rows(), , drop = FALSE]),
    pro_dn_21 = rowSums(dn_mat[cur_group_rows(), , drop = FALSE]),
    preempt_up = as.integer(gas_preemption_audited == 1 & dplyr::lag(gas_preemption_audited, default = 0) == 0),
    netbill_up = as.integer(net_billing_shifted == 1 & dplyr::lag(net_billing_shifted, default = 0) == 0),
    acc2_pause_up = as.integer(acc2_state_pause_2526 == 1 & dplyr::lag(acc2_state_pause_2526, default = 0) == 0),
    all_anti_or_retrench = pro_dn_21 + preempt_up + netbill_up + acc2_pause_up
  ) %>%
  ungroup() %>%
  filter(year >= 1999) # transitions start in 1999 (1998->1999)

era_club_pre21 <- sy_moves %>%
  group_by(era, pre21_club) %>%
  summarise(
    n_state_yrs = n(),
    pro_additions = sum(pro_up_21),
    pro_repeals_downgrades = sum(pro_dn_21),
    gas_preemptions = sum(preempt_up),
    net_billing_shifts = sum(netbill_up),
    acc2_pauses = sum(acc2_pause_up),
    total_backlash_events = sum(all_anti_or_retrench),
    net_pro_minus_backlash = pro_additions - total_backlash_events,
    mean_d_irt = round(mean(d_irt, na.rm = TRUE), 4),
    sum_d_irt = round(sum(d_irt, na.rm = TRUE), 2),
    .groups = "drop"
  )

cat("--- 4-ERA POLICY ADDITIONS vs REPEALS/PREEMPTIONS BY pre21_Ideology CLUB ---\n")
print(era_club_pre21, n = 20, width = 180)
write_csv(era_club_pre21, file.path(out_dir, "hunt4_ratchet_vs_bidirectional_pre21club.csv"))

era_club_base <- sy_moves %>%
  group_by(era, base_club) %>%
  summarise(
    n_state_yrs = n(),
    pro_additions = sum(pro_up_21),
    pro_repeals_downgrades = sum(pro_dn_21),
    gas_preemptions = sum(preempt_up),
    net_billing_shifts = sum(netbill_up),
    acc2_pauses = sum(acc2_pause_up),
    total_backlash_events = sum(all_anti_or_retrench),
    net_pro_minus_backlash = pro_additions - total_backlash_events,
    mean_d_irt = round(mean(d_irt, na.rm = TRUE), 4),
    .groups = "drop"
  )
cat("\n--- ROBUSTNESS: 4-ERA BY PREDETERMINED 1998-2000 Base_Ideology CLUB ---\n")
print(era_club_base, n = 20, width = 180)
write_csv(era_club_base, file.path(out_dir, "hunt4_ratchet_vs_bidirectional_baseclub.csv"))

# Formal test: Did Red-club net policy direction flip from positive (1998-2014) to negative (2021-2026)?
red_moves <- sy_moves %>% filter(pre21_club == "Red")
blue_moves <- sy_moves %>% filter(pre21_club == "Blue")
cat("\n--- FORMAL TEST OF RED-CLUB REVERSAL (d_irt & net_pro_minus_backlash per state-year, clustered by state) ---\n")
f_red_irt <- feols(d_irt ~ 0 + era, data = red_moves, cluster = ~abb)
cat("[Red Club mean annual d_irt by era (SE clustered by state)]\n")
print(coeftest(f_red_irt))

f_red_net <- feols(I(pro_up_21 - all_anti_or_retrench) ~ 0 + era, data = red_moves, cluster = ~abb)
cat("[Red Club mean annual (pro_up - all_backlash) by era (SE clustered by state)]\n")
print(coeftest(f_red_net))

f_blue_irt <- feols(d_irt ~ 0 + era, data = blue_moves, cluster = ~abb)
cat("[Blue Club mean annual d_irt by era (SE clustered by state)]\n")
print(coeftest(f_blue_irt))

# Exact 1D Hartigan Dip Statistic (classic algorithm) + Uniform Monte Carlo p-value
# Implementation of Hartigan & Hartigan (1985) dip via greatest convex minorant / least concave majorant
compute_dip <- function(x) {
  x <- sort(x[!is.na(x)])
  n <- length(x)
  if (n < 4 || x[1] == x[n]) return(0)
  # Empirical CDF at sorted points
  F_emp <- (1:n) / n
  # Fast exact unimodal distance: min over mode m in 1:n of max deviation from unimodal CDF
  # A CDF G is unimodal with mode at x[m] iff G is convex on [1, m] and concave on [m, n].
  # By Pool-Adjacent-Violators / convex hull, best sup-norm distance to a unimodal CDF with mode x[m]
  # equals 0.5 * max(max_left_deviation_from_GCM, max_right_deviation_from_LCM).
  # Let's compute exact GCM on [1..m] and exact LCM on [m..n] for every m!
  # Lower/upper envelope for empirical step function: left step is (i-1)/n, right step is i/n
  gcm_max_dev <- function(xs, ys_low, ys_high) {
    k <- length(xs)
    if (k <= 2) return(0)
    # Greatest convex minorant of ys_high on xs
    hull <- c(1L, 2L)
    for (i in 3:k) {
      while (length(hull) >= 2) {
        j2 <- hull[length(hull)]
        j1 <- hull[length(hull) - 1]
        s1 <- (ys_high[j2] - ys_high[j1]) / max(xs[j2] - xs[j1], 1e-12)
        s2 <- (ys_high[i] - ys_high[j2]) / max(xs[i] - xs[j2], 1e-12)
        if (s2 <= s1) hull <- hull[-length(hull)] else break
      }
      hull <- c(hull, i)
    }
    # Linear interpolation of GCM at all xs
    gcm <- approx(xs[hull], ys_high[hull], xout = xs, ties = "ordered")$y
    max(pmax(0, ys_low - gcm))
  }
  lcm_max_dev <- function(xs, ys_low, ys_high) {
    k <- length(xs)
    if (k <= 2) return(0)
    # Least concave majorant of ys_low on xs
    hull <- c(1L, 2L)
    for (i in 3:k) {
      while (length(hull) >= 2) {
        j2 <- hull[length(hull)]
        j1 <- hull[length(hull) - 1]
        s1 <- (ys_low[j2] - ys_low[j1]) / max(xs[j2] - xs[j1], 1e-12)
        s2 <- (ys_low[i] - ys_low[j2]) / max(xs[i] - xs[j2], 1e-12)
        if (s2 >= s1) hull <- hull[-length(hull)] else break
      }
      hull <- c(hull, i)
    }
    lcm <- approx(xs[hull], ys_low[hull], xout = xs, ties = "ordered")$y
    max(pmax(0, lcm - ys_high))
  }
  y_hi <- (1:n) / n
  y_lo <- (0:(n - 1)) / n
  best <- Inf
  for (m in 1:n) {
    dL <- gcm_max_dev(x[1:m], y_lo[1:m], y_hi[1:m])
    dR <- lcm_max_dev(x[m:n], y_lo[m:n], y_hi[m:n])
    d_m <- 0.5 * max(dL, dR)
    if (d_m < best) best <- d_m
  }
  best
}

set.seed(42)
n_boot <- 1000
unif_dips <- replicate(n_boot, compute_dip(runif(35)))

cat("\n--- EXACT HARTIGAN-STYLE DIP TEST ON irt_audited_2026 (N = 35, 1000 uniform null reps) ---\n")
dip_yrs <- c(1998, 2004, 2008, 2012, 2014, 2018, 2020, 2021, 2023, 2024, 2026)
dip_tbl <- lapply(dip_yrs, function(yr) {
  x <- df$irt_audited_2026[df$year == yr]
  d_obs <- compute_dip(x)
  p_dip <- mean(unif_dips >= d_obs)
  tibble(year = yr, dip_stat = round(d_obs, 4), p_unif_null = round(p_dip, 4))
}) %>% bind_rows()
print(dip_tbl, n = 15)

# ==============================================================================
# TERRITORY 4: GENERAL THEORY OF POLICY DURABILITY & RETRENCHMENT
# ==============================================================================
cat("\n======================================================================\n")
cat("TERRITORY 4: GENERAL THEORY OF POLICY DURABILITY (ALL 25 POLICIES)\n")
cat("======================================================================\n")

# First verify exact coding of key ordinal policy values (especially GHG targets 1 vs 2, RPS 1 vs 2 vs 3, EERS 1 vs 2)
cat("--- VERIFYING EXACT CODING OF ORDINAL POLICIES IN RETRENCHMENT CASES ---\n")
cat("w_ghg_targets_audited values in 2020 (Discovery 35):\n")
print(df %>% filter(year == 2020, w_ghg_targets_audited > 0) %>%
        select(abb, w_ghg_targets_audited, irt_audited_2026) %>% arrange(desc(w_ghg_targets_audited), abb), n = 20)

cat("\nw4_rps_audited values in 2020 & 2026 (Discovery 35):\n")
print(df %>% filter(year %in% c(2014, 2020, 2026)) %>%
        count(year, w4_rps_audited) %>% pivot_wider(names_from = year, values_from = n, values_fill = 0))

cat("\nOHIO RPS & EERS trajectory (2010-2026):\n")
print(df %>% filter(abb == "OH", year >= 2010) %>%
        select(year, w4_rps_audited, x_rps_binding_audited, lbnl_rps_effective_target_pct, w_ee_21, x_eers, environment_publicbenefit_funds_21), n = 20)

cat("\nACC2 ZEV ADOPTERS (9 states) — WHO PAUSED vs WHO HELD FIRM?\n")
acc2_states <- df %>%
  group_by(abb) %>%
  filter(any(acc2_zev_mandate == 1)) %>%
  summarise(
    acc2_yr = min(year[acc2_zev_mandate == 1]),
    full_2035 = max(acc2_full_2035),
    paused_2526 = max(acc2_state_pause_2526),
    pause_yr = ifelse(any(acc2_state_pause_2526 == 1), min(year[acc2_state_pause_2526 == 1]), NA_real_),
    pre21_Ideology = first(pre21_Ideology),
    irt_2024 = irt_audited_2026[year == 2024],
    elec_price_24 = electricityprice_res_real2024[year == 2024],
    gdp_pc_24 = gdp_real2017_percapita_usd[year == 2024],
    PctUrban_2020 = first(PctUrban_2020),
    .groups = "drop"
  ) %>%
  arrange(paused_2526, pre21_Ideology)
print(acc2_states, n = 15, width = 160)

# Build clean Policy-State-Year At-Risk Panel across ALL 25 DISTINCT POLICIES
# For policies with explicit retrenchment flags (Net Metering -> net_billing_shifted; ACC2 -> acc2_state_pause_2526;
# Gas Tax -> real erosion > 15% over 5 yrs or nominal cut), we track BOTH full/explicit retrenchment AND discrete repeal!
# Let's construct a super clean, transparent 25-policy taxonomy!
# Note on w_ghg_targets_audited: value 1 = Executive/Non-binding target, value 2 = Statutory target.
# We can test them BOTH pooled (25 policies) AND split (Executive GHG target vs Statutory GHG target)!

pol_meta <- tribble(
  ~policy_id, ~col, ~retrench_mode, ~venue, ~cost_incidence, ~sector, ~label,
  "P01_RPS_Binding",      "w4_rps_audited",                   "drop_from_ge2", "Statutory",        "Buried_Utility",  "Power",     "Binding RPS/CES",
  "P02_GHG_Cap",          "environment_ghg_cap_audited",      "drop_any",      "Mixed_ExecStat",   "Buried_Utility",  "Power",     "GHG Cap-and-Trade (RGGI/WCI)",
  "P03_GHG_PowerStd",     "ghg_standards_audited",            "drop_any",      "Statutory",        "Buried_Utility",  "Power",     "GHG Power Plant Standards",
  "P04_GHG_Target_Exec",  "w_ghg_targets_audited",            "drop_from_eq1", "Executive_Admin",  "Voluntary_Plan",  "Cross",     "GHG Target (Executive/Non-Stat)",
  "P04b_GHG_Target_Stat", "w_ghg_targets_audited",            "drop_from_eq2", "Statutory",        "Buried_Utility",  "Cross",     "GHG Target (Statutory)",
  "P05_EERS_Binding",     "w_ee_21",                          "drop_from_eq2", "Statutory",        "Buried_Utility",  "Power",     "Binding EERS",
  "P06_Elec_Decoup",      "w4_electric_decoupling_21",        "drop_any",      "PUC_Admin",        "Buried_Utility",  "Power",     "Electric Utility Decoupling",
  "P07_Gas_Decoup",       "w4_gas_decoupling_21",             "drop_any",      "PUC_Admin",        "Buried_Utility",  "Buildings", "Gas Utility Decoupling",
  "P08_Comm_Solar",       "community_solar",                  "drop_any",      "Statutory",        "Subsidy_OptIn",   "Power",     "Community Solar",
  "P09_NetMeter_Retail",  "netmeter_yearadopted_21",          "netbill_shift", "PUC_Admin",        "Salient_Voter",   "Power",     "Retail Net Metering (vs Net Billing)",
  "P10_PACE",             "pace_21",                          "drop_any",      "Statutory",        "Subsidy_OptIn",   "Buildings", "PACE Financing",
  "P11_Solar_TaxCred",    "w_Environment_Solar_TaxCredit_21", "drop_any",      "Fiscal_Sunset",    "Subsidy_OptIn",   "Power",     "Solar Tax Credit",
  "P12_MGPO",             "w_mgpo_21",                        "drop_any",      "Statutory",        "Subsidy_OptIn",   "Power",     "Mandatory Green Power Option",
  "P13_CA_Cars_Sec177",   "environment_CA_car_emissions_standards_21", "drop_any", "Executive_Admin", "Salient_Voter", "Transport", "CA Clean Cars (Sec 177)",
  "P14_ACC2_ZEV",         "acc2_zev_mandate",                 "acc2_pause",    "Executive_Admin",  "Salient_Voter",   "Transport", "ACC2 ZEV Mandate (2025-26 Pause)",
  "P15_Gas_Preempt",      "gas_preemption_audited",           "drop_any",      "Statutory",        "Preemption",      "Buildings", "Gas-Ban Preemption",
  "P16_GasTax_Real",      "z_gasoline_tax_real_cpi",          "real_erode_10pct","Fiscal_Sunset",  "Salient_Voter",   "Transport", "Real Gas Tax (Unindexed Erosion)",
  "P17_Complete_St",      "w_complete_streets_21",            "drop_any",      "Mixed_ExecStat",   "Subsidy_OptIn",   "Transport", "Complete Streets",
  "P18_Pub_Bldg_Std",     "public_building_standards_audited","drop_any",      "Statutory",        "Subsidy_OptIn",   "Buildings", "Public Building Standards",
  "P19_CAP_StateInit",    "climate_action_plan_state_initiated","drop_any",    "Executive_Admin",  "Voluntary_Plan",  "Cross",     "Climate Action Plan (State-Init)",
  "P20_PBF",              "environment_publicbenefit_funds_21","drop_any",     "Statutory",        "Buried_Utility",  "Power",     "Public Benefit Funds",
  "P21_FGD",              "fgd_21",                           "drop_any",      "Statutory",        "Subsidy_OptIn",   "Power",     "Fuel Generation Disclosure",
  "P22_GHG_Registry",     "w_gg_rr_21",                       "drop_any",      "Mixed_ExecStat",   "Voluntary_Plan",  "Cross",     "GHG Reporting/Registry",
  "P23_State_NEPA",       "w_environment_state_nepas_21",     "drop_any",      "Statutory",        "Buried_Utility",  "Cross",     "State NEPA"
)

# Build exact at-risk state-year panel for all policies except continuous P16 (analyze P16 separately too)
psy_list <- list()
for (i in seq_len(nrow(pol_meta))) {
  r <- pol_meta[i, ]
  if (r$policy_id == "P16_GasTax_Real") next
  sub <- dfp %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(
      v = .data[[r$col]],
      v_lag = dplyr::lag(v, 1),
      yr_lag = dplyr::lag(year, 1),
      nb_lag = dplyr::lag(net_billing_shifted, 1),
      ap_lag = dplyr::lag(acc2_state_pause_2526, 1)
    ) %>%
    ungroup() %>%
    filter(!is.na(v), !is.na(v_lag), year == yr_lag + 1)
  
  if (r$retrench_mode == "drop_any") {
    ar <- sub %>% filter(v_lag > 0) %>% mutate(retrench = as.integer(v < v_lag))
  } else if (r$retrench_mode == "drop_from_ge2") {
    ar <- sub %>% filter(v_lag >= 2) %>% mutate(retrench = as.integer(v < 2))
  } else if (r$retrench_mode == "drop_from_eq1") {
    ar <- sub %>% filter(v_lag == 1) %>% mutate(retrench = as.integer(v < 1))
  } else if (r$retrench_mode == "drop_from_eq2") {
    ar <- sub %>% filter(v_lag == 2) %>% mutate(retrench = as.integer(v < 2))
  } else if (r$retrench_mode == "netbill_shift") {
    # Active retail NEM state-year: netmeter active & NOT yet shifted to net billing in t-1
    ar <- sub %>% filter(v_lag == 1, nb_lag == 0) %>%
      mutate(retrench = as.integer(net_billing_shifted == 1 | v == 0))
  } else if (r$retrench_mode == "acc2_pause") {
    ar <- sub %>% filter(v_lag == 1, ap_lag == 0) %>%
      mutate(retrench = as.integer(acc2_state_pause_2526 == 1 | v == 0))
  }
  
  psy_list[[r$policy_id]] <- ar %>%
    transmute(
      policy_id = r$policy_id,
      label = r$label,
      venue = r$venue,
      cost_incidence = r$cost_incidence,
      sector = r$sector,
      abb, year, era,
      retrench,
      UnifiedRep, UnifiedDem, FlipToUnifiedRep, Ideology,
      pre21_Ideology, z_pre21_ideo, pre21_club,
      ln_p_elec_res, electricityprice_res_real2024
    )
}

psy <- bind_rows(psy_list)

# Summary table by policy
pol_dur <- psy %>%
  group_by(policy_id, label, venue, cost_incidence, sector) %>%
  summarise(
    ever_states = n_distinct(abb),
    at_risk_yrs = n(),
    n_retrench = sum(retrench),
    states_retrench = n_distinct(abb[retrench == 1]),
    pct_states_retrench = round(100 * states_retrench / ever_states, 1),
    rate_per_100_yrs = round(100 * n_retrench / at_risk_yrs, 2),
    .groups = "drop"
  ) %>%
  arrange(desc(rate_per_100_yrs))

cat("\n--- POLICY DURABILITY SCORECARD (23 DISCRETE POLICY-REGIMES, DISCOVERY 35) ---\n")
print(pol_dur, n = 30, width = 180)
write_csv(pol_dur, file.path(out_dir, "hunt4_durability_scorecard_discovery35.csv"))

# Aggregate by institutional dimensions (excluding Gas Preemption so we compare pro-climate durability cleanly!)
psy_pro <- psy %>% filter(policy_id != "P15_Gas_Preempt")

cat("\n--- PRO-CLIMATE RETRENCHMENT RATE BY INSTITUTIONAL VENUE ---\n")
v_sum <- psy_pro %>%
  group_by(venue) %>%
  summarise(
    n_policies = n_distinct(policy_id),
    at_risk_yrs = n(),
    n_retrench = sum(retrench),
    rate_per_100_yrs = round(100 * n_retrench / at_risk_yrs, 2),
    pct_of_active_spells_retrenched = round(100 * n_distinct(paste(policy_id, abb)[retrench == 1]) / n_distinct(paste(policy_id, abb)), 1),
    .groups = "drop"
  ) %>% arrange(desc(rate_per_100_yrs))
print(v_sum, width = 150)

cat("\n--- PRO-CLIMATE RETRENCHMENT RATE BY COST INCIDENCE ---\n")
c_sum <- psy_pro %>%
  group_by(cost_incidence) %>%
  summarise(
    n_policies = n_distinct(policy_id),
    at_risk_yrs = n(),
    n_retrench = sum(retrench),
    rate_per_100_yrs = round(100 * n_retrench / at_risk_yrs, 2),
    pct_of_active_spells_retrenched = round(100 * n_distinct(paste(policy_id, abb)[retrench == 1]) / n_distinct(paste(policy_id, abb)), 1),
    .groups = "drop"
  ) %>% arrange(desc(rate_per_100_yrs))
print(c_sum, width = 150)

cat("\n--- PRO-CLIMATE RETRENCHMENT RATE BY SECTOR ---\n")
s_sum <- psy_pro %>%
  group_by(sector) %>%
  summarise(
    n_policies = n_distinct(policy_id),
    at_risk_yrs = n(),
    n_retrench = sum(retrench),
    rate_per_100_yrs = round(100 * n_retrench / at_risk_yrs, 2),
    pct_of_active_spells_retrenched = round(100 * n_distinct(paste(policy_id, abb)[retrench == 1]) / n_distinct(paste(policy_id, abb)), 1),
    .groups = "drop"
  ) %>% arrange(desc(rate_per_100_yrs))
print(s_sum, width = 150)

# Formal State+Year FE & Pooled Hazard Tests of Durability Theory
# Estimand: Difference in annual retrenchment hazard (percentage points per policy-state-year) across
# institutional venues and cost-incidence classes, within the same state and year (State + Year FE, clustered by state).
psy_pro <- psy_pro %>%
  mutate(
    is_exec_or_puc = as.integer(venue %in% c("Executive_Admin", "PUC_Admin")),
    is_statutory = as.integer(venue == "Statutory"),
    is_salient_voter = as.integer(cost_incidence == "Salient_Voter"),
    is_buried_util = as.integer(cost_incidence == "Buried_Utility"),
    retrench_100 = 100 * retrench # percentage points per active policy-state-year
  )

cat("\n--- FORMAL STATE + YEAR FE DURABILITY REGRESSIONS (retrench_100 = pp/yr, cluster=~abb) ---\n")
d_m1 <- feols(retrench_100 ~ i(venue, ref = "Statutory") | abb + year, data = psy_pro, cluster = ~abb)
cat("[Model D1: Venue vs Statutory (State + Year FE)]\n")
print(coeftest(d_m1))

d_m2 <- feols(retrench_100 ~ i(cost_incidence, ref = "Buried_Utility") | abb + year, data = psy_pro, cluster = ~abb)
cat("[Model D2: Cost Incidence vs Buried Utility (State + Year FE)]\n")
print(coeftest(d_m2))

d_m3 <- feols(retrench_100 ~ is_exec_or_puc + is_salient_voter + i(sector, ref = "Power") | abb + year,
              data = psy_pro, cluster = ~abb)
cat("[Model D3: Joint Horse Race — Exec/PUC + Salient Voter + Sector (State + Year FE)]\n")
print(coeftest(d_m3))

# Robustness: EXCLUDE ACC2 pauses (to check if results hold even without the 2025-26 federal-waiver shock!)
d_m3_noacc2 <- feols(retrench_100 ~ is_exec_or_puc + is_salient_voter + i(sector, ref = "Power") | abb + year,
                     data = psy_pro %>% filter(policy_id != "P14_ACC2_ZEV"), cluster = ~abb)
cat("[Model D3b: Joint Horse Race EXCLUDING ACC2 ZEV (State + Year FE)]\n")
print(coeftest(d_m3_noacc2))

# ==============================================================================
# PARTISAN STRESS-TEST: WHAT SURVIVES UNIFIED REPUBLICAN CONTROL vs COLLAPSES?
# ==============================================================================
cat("\n--- PARTISAN STRESS-TEST (1998-2020 where UnifiedRep observed, AND full 1998-2026 by pre21_club) ---\n")
stress_rep <- psy_pro %>%
  filter(!is.na(UnifiedRep)) %>%
  group_by(UnifiedRep, venue) %>%
  summarise(
    at_risk_yrs = n(),
    n_retrench = sum(retrench),
    rate_per_100_yrs = round(100 * n_retrench / at_risk_yrs, 2),
    .groups = "drop"
  )
print(stress_rep)

stress_club_cost <- psy_pro %>%
  group_by(pre21_club, cost_incidence) %>%
  summarise(
    at_risk_yrs = n(),
    n_retrench = sum(retrench),
    rate_per_100_yrs = round(100 * n_retrench / at_risk_yrs, 2),
    .groups = "drop"
  )
cat("\n--- RETRENCHMENT RATE BY PARTISAN CLUB x COST INCIDENCE (FULL 1998-2026) ---\n")
print(stress_club_cost, n = 20)

# Exact test of political trigger (UnifiedRep) in State + Year FE
d_pol1 <- feols(retrench_100 ~ UnifiedRep | abb + year, data = psy_pro %>% filter(!is.na(UnifiedRep)), cluster = ~abb)
d_pol2 <- feols(retrench_100 ~ UnifiedRep * is_salient_voter + UnifiedRep * is_exec_or_puc | abb + year,
                data = psy_pro %>% filter(!is.na(UnifiedRep)), cluster = ~abb)
cat("\n[Model D4: Does UnifiedRep trigger retrenchment? (1998-2020, State + Year FE)]\n")
print(coeftest(d_pol1))
cat("\n[Model D5: UnifiedRep x Institutional Design (1998-2020, State + Year FE)]\n")
print(coeftest(d_pol2))

# ==============================================================================
# SPECIAL MECHANISM TEST: WHAT DRIVES RETAIL NET-METERING RETRENCHMENT (NEM -> NET BILLING)?
# ==============================================================================
cat("\n======================================================================\n")
cat("MECHANISM TEST: WHAT DRIVES NET-BILLING RETRENCHMENT (SOLAR PENETRATION + RATES)?\n")
cat("======================================================================\n")

nem_panel <- dfp %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    nem_active_lag = dplyr::lag(netmeter_yearadopted_21, 1),
    nb_lag = dplyr::lag(net_billing_shifted, 1),
    nb_event = as.integer(net_billing_shifted == 1 & nb_lag == 0),
    solar_res_lag = dplyr::lag(solar_res_share_res_elec, 1),
    solar_dist_lag = dplyr::lag(solar_dist_share_tot_elec, 1),
    ln_p_res_lag = dplyr::lag(ln_p_elec_res, 1),
    res_ind_lag = dplyr::lag(res_ind_price_ratio, 1)
  ) %>%
  ungroup() %>%
  filter(nem_active_lag == 1, nb_lag == 0, year >= 2000, year <= 2025)

cat(sprintf("NEM at-risk state-years (2000-2025): %d across %d states | Net-billing shift events: %d\n",
            nrow(nem_panel), n_distinct(nem_panel$abb), sum(nem_panel$nb_event)))

# Inspect exact solar penetration & prices in the year BEFORE each net-billing shift!
cat("\n--- EVENT-YEAR-MINUS-1 PROFILE OF EVERY NET-BILLING SHIFT (Discovery 35) ---\n")
print(nem_panel %>% filter(nb_event == 1) %>%
        select(abb, year, pre21_club, pre21_Ideology, solar_res_lag, solar_dist_lag,
               electricityprice_res_real2024, res_ind_lag) %>%
        arrange(pre21_club, year), n = 20, width = 140)

# Compare solar_res_lag in shift events vs non-events within Blue vs Red
cat("\n--- SOLAR PENETRATION & ELEC PRICE AT SHIFT vs NON-SHIFT BY CLUB ---\n")
print(nem_panel %>%
        group_by(pre21_club, nb_event) %>%
        summarise(
          n = n(),
          mean_solar_res_lag = round(mean(solar_res_lag, na.rm = TRUE), 3),
          med_solar_res_lag  = round(median(solar_res_lag, na.rm = TRUE), 3),
          mean_p_res = round(mean(electricityprice_res_real2024, na.rm = TRUE), 2),
          .groups = "drop"
        ))

# Clean State + Year FE model of net-billing shift hazard
nem_m1 <- feols(I(100 * nb_event) ~ solar_res_lag + ln_p_res_lag | abb + year,
                data = nem_panel, cluster = ~abb)
cat("\n[Net-Billing Shift TWFE (All NEM states, State + Year FE, cluster=~abb)]\n")
print(coeftest(nem_m1))

# Also Cox PH time-varying hazard (no FE saturation issue for absorbing event!)
nem_cox <- coxph(Surv(year - 1, year, nb_event) ~ solar_res_lag + ln_p_res_lag + z_pre21_ideo + cluster(abb),
                 data = nem_panel)
cat("\n[Net-Billing Shift Time-Varying Cox PH (clustered by state)]\n")
print(round(summary(nem_cox)$coefficients, 4))

nem_cox_int <- coxph(Surv(year - 1, year, nb_event) ~ solar_res_lag * z_pre21_ideo + ln_p_res_lag + cluster(abb),
                     data = nem_panel)
cat("\n[Net-Billing Shift Time-Varying Cox PH with Solar x Ideology Interaction]\n")
print(round(summary(nem_cox_int)$coefficients, 4))

# ==============================================================================
# REAL GASOLINE TAX SILENT DRIFT AUDIT (1998-2026)
# ==============================================================================
cat("\n======================================================================\n")
cat("REAL GASOLINE TAX DRIFT AUDIT (1998-2026, Discovery 35)\n")
cat("======================================================================\n")

gastax_drift <- dfp %>%
  filter(year %in% c(1998, 2008, 2014, 2020, 2026)) %>%
  group_by(year) %>%
  summarise(
    mean_nom = round(mean(z_gasoline_tax_nominal), 3),
    mean_real = round(mean(z_gasoline_tax_real_cpi), 3),
    med_real = round(median(z_gasoline_tax_real_cpi), 3),
    sd_real = round(sd(z_gasoline_tax_real_cpi), 3),
    .groups = "drop"
  )
print(gastax_drift)

gt_chg <- dfp %>%
  filter(year %in% c(1998, 2026)) %>%
  select(abb, year, pre21_club, z_gasoline_tax_real_cpi, z_gasoline_tax_nominal) %>%
  pivot_wider(names_from = year, values_from = c(z_gasoline_tax_real_cpi, z_gasoline_tax_nominal)) %>%
  mutate(
    real_pct_chg = 100 * (z_gasoline_tax_real_cpi_2026 - z_gasoline_tax_real_cpi_1998) / z_gasoline_tax_real_cpi_1998,
    eroded = as.integer(real_pct_chg < 0)
  )
cat(sprintf("States with LOWER real gasoline tax in 2026 than 1998: %d / 35 (%.1f%%), median change = %.1f%%\n",
            sum(gt_chg$eroded), 100 * mean(gt_chg$eroded), median(gt_chg$real_pct_chg)))
print(gt_chg %>% group_by(pre21_club) %>%
        summarise(n = n(), n_eroded = sum(eroded), pct_eroded = round(100 * mean(eroded), 1),
                  med_real_chg_pct = round(median(real_pct_chg), 1), .groups = "drop"))

write_csv(v_sum, file.path(out_dir, "hunt4_durability_by_venue.csv"))
write_csv(c_sum, file.path(out_dir, "hunt4_durability_by_cost_incidence.csv"))
write_csv(s_sum, file.path(out_dir, "hunt4_durability_by_sector.csv"))

cat("\nDONE hunt4_05_bifurcation_and_durability_models.R\n")
