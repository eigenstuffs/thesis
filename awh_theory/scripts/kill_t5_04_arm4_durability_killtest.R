#!/usr/bin/env Rscript
# kill_t5_04_arm4_durability_killtest.R
# Hostile Reviewer 2 Kill-Test for Candidate Theory 5, Arm 4:
#   - Venue-Visibility Law of Policy Durability across Discovery 35, Holdout 15, and Full 50
#   - All-22 pro-climate + Binding-Only 11, WITH & WITHOUT ACC2 ZEV
#   - State-clustered (~abb) AND Two-Way State+Policy clustered (~abb + policy_id) SEs!
#   - Within-Blue-State Salient vs Buried (Poisson RR + State+Year FE, with/without ACC2)
#   - Within-GHG-Targets Exec vs Stat Fisher test; Binding RPS survival under Unified Rep
#   - Net-Billing Shift solar-penetration mechanism test (TWFE + Cox PH)
#   - open_judgment_calls.csv sensitivity battery (individual + worst-case adversarial combo!)
#   - Target-cut sensitivity (adding continuous RPS/EERS target cuts in CT, NH, AZ, OH)
#   - 50-state LOSO, 4-region LORO, 22-policy LOPO, 1000-perm RI (Policy-cluster & Within-state), sensemakr

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(lmtest)
  library(survival)
  library(sensemakr)
})

panel_path <- "awh_theory/data/theory_panel_1998_2026.rds"
out_dir <- "awh_theory/outputs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

df50 <- readRDS(panel_path) %>% filter(split != "dc_special")
stopifnot(n_distinct(df50$abb) == 50, nrow(df50) == 50 * 29)

# Assign sample-specific pre21_club (Blue/Purple/Red tercile) AND Full-50 fixed club
add_clubs <- function(dat) {
  sb <- dat %>%
    filter(year == 2020) %>%
    transmute(
      abb,
      z_pre21_ideo = as.numeric(scale(pre21_Ideology)),
      pre21_club = factor(ntile(pre21_Ideology, 3), levels = c(1, 2, 3), labels = c("Blue", "Purple", "Red"))
    )
  dat %>% left_join(sb, by = "abb")
}

s_d35 <- add_clubs(df50 %>% filter(split == "discovery"))
s_h15 <- add_clubs(df50 %>% filter(split == "holdout"))
s_f50 <- add_clubs(df50)

# Exact 23-regime taxonomy matching hunt4_05
pol_meta <- tribble(
  ~policy_id, ~col, ~retrench_mode, ~venue, ~cost_incidence, ~sector, ~binding_11, ~label,
  "P01_RPS_Binding",      "w4_rps_audited",                   "drop_from_ge2", "Statutory",        "Buried_Utility",  "Power",     TRUE,  "Binding RPS/CES",
  "P02_GHG_Cap",          "environment_ghg_cap_audited",      "drop_any",      "Mixed_ExecStat",   "Buried_Utility",  "Power",     TRUE,  "GHG Cap-and-Trade (RGGI/WCI)",
  "P03_GHG_PowerStd",     "ghg_standards_audited",            "drop_any",      "Statutory",        "Buried_Utility",  "Power",     TRUE,  "GHG Power Plant Standards",
  "P04_GHG_Target_Exec",  "w_ghg_targets_audited",            "drop_from_eq1", "Executive_Admin",  "Voluntary_Plan",  "Cross",     FALSE, "GHG Target (Executive/Non-Stat)",
  "P04b_GHG_Target_Stat", "w_ghg_targets_audited",            "drop_from_eq2", "Statutory",        "Buried_Utility",  "Cross",     TRUE,  "GHG Target (Statutory)",
  "P05_EERS_Binding",     "w_ee_21",                          "drop_from_eq2", "Statutory",        "Buried_Utility",  "Power",     TRUE,  "Binding EERS",
  "P06_Elec_Decoup",      "w4_electric_decoupling_21",        "drop_any",      "PUC_Admin",        "Buried_Utility",  "Power",     TRUE,  "Electric Utility Decoupling",
  "P07_Gas_Decoup",       "w4_gas_decoupling_21",             "drop_any",      "PUC_Admin",        "Buried_Utility",  "Buildings", TRUE,  "Gas Utility Decoupling",
  "P08_Comm_Solar",       "community_solar",                  "drop_any",      "Statutory",        "Subsidy_OptIn",   "Power",     FALSE, "Community Solar",
  "P09_NetMeter_Retail",  "netmeter_yearadopted_21",          "netbill_shift", "PUC_Admin",        "Salient_Voter",   "Power",     TRUE,  "Retail Net Metering (vs Net Billing)",
  "P10_PACE",             "pace_21",                          "drop_any",      "Statutory",        "Subsidy_OptIn",   "Buildings", FALSE, "PACE Financing",
  "P11_Solar_TaxCred",    "w_Environment_Solar_TaxCredit_21", "drop_any",      "Fiscal_Sunset",    "Subsidy_OptIn",   "Power",     FALSE, "Solar Tax Credit",
  "P12_MGPO",             "w_mgpo_21",                        "drop_any",      "Statutory",        "Subsidy_OptIn",   "Power",     FALSE, "Mandatory Green Power Option",
  "P13_CA_Cars_Sec177",   "environment_CA_car_emissions_standards_21", "drop_any", "Executive_Admin", "Salient_Voter", "Transport", TRUE,  "CA Clean Cars (Sec 177)",
  "P14_ACC2_ZEV",         "acc2_zev_mandate",                 "acc2_pause",    "Executive_Admin",  "Salient_Voter",   "Transport", TRUE,  "ACC2 ZEV Mandate (2025-26 Pause)",
  "P15_Gas_Preempt",      "gas_preemption_audited",           "drop_any",      "Statutory",        "Preemption",      "Buildings", FALSE, "Gas-Ban Preemption",
  "P17_Complete_St",      "w_complete_streets_21",            "drop_any",      "Mixed_ExecStat",   "Subsidy_OptIn",   "Transport", FALSE, "Complete Streets",
  "P18_Pub_Bldg_Std",     "public_building_standards_audited","drop_any",      "Statutory",        "Subsidy_OptIn",   "Buildings", FALSE, "Public Building Standards",
  "P19_CAP_StateInit",    "climate_action_plan_state_initiated","drop_any",    "Executive_Admin",  "Voluntary_Plan",  "Cross",     FALSE, "Climate Action Plan (State-Init)",
  "P20_PBF",              "environment_publicbenefit_funds_21","drop_any",     "Statutory",        "Buried_Utility",  "Power",     TRUE,  "Public Benefit Funds",
  "P21_FGD",              "fgd_21",                           "drop_any",      "Statutory",        "Subsidy_OptIn",   "Power",     FALSE, "Fuel Generation Disclosure",
  "P22_GHG_Registry",     "w_gg_rr_21",                       "drop_any",      "Mixed_ExecStat",   "Voluntary_Plan",  "Cross",     FALSE, "GHG Reporting/Registry",
  "P23_State_NEPA",       "w_environment_state_nepas_21",     "drop_any",      "Statutory",        "Buried_Utility",  "Cross",     FALSE, "State NEPA"
)

build_psy <- function(dfp) {
  psy_list <- list()
  for (i in seq_len(nrow(pol_meta))) {
    r <- pol_meta[i, ]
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
      ar <- sub %>% filter(v_lag == 1, nb_lag == 0) %>%
        mutate(retrench = as.integer(net_billing_shifted == 1 | v == 0))
    } else if (r$retrench_mode == "acc2_pause") {
      ar <- sub %>% filter(v_lag == 1, ap_lag == 0) %>%
        mutate(retrench = as.integer(acc2_state_pause_2526 == 1 | v == 0))
    }

    psy_list[[r$policy_id]] <- ar %>%
      transmute(
        policy_id = r$policy_id, label = r$label,
        venue = r$venue, cost_incidence = r$cost_incidence,
        sector = r$sector, binding_11 = r$binding_11,
        abb, year, split, census_region,
        retrench, retrench_100 = 100 * retrench,
        UnifiedRep, pre21_Ideology, z_pre21_ideo, pre21_club,
        is_exec_or_puc = as.integer(r$venue %in% c("Executive_Admin", "PUC_Admin")),
        is_exec = as.integer(r$venue == "Executive_Admin"),
        is_puc = as.integer(r$venue == "PUC_Admin"),
        is_statutory = as.integer(r$venue == "Statutory"),
        is_salient_voter = as.integer(r$cost_incidence == "Salient_Voter"),
        is_buried_util = as.integer(r$cost_incidence == "Buried_Utility")
      )
  }
  bind_rows(psy_list)
}

psy_d35 <- build_psy(s_d35) %>% filter(policy_id != "P15_Gas_Preempt")
psy_h15 <- build_psy(s_h15) %>% filter(policy_id != "P15_Gas_Preempt")
psy_f50 <- build_psy(s_f50) %>% filter(policy_id != "P15_Gas_Preempt")

# Also check Holdout 15 using FULL-50 Blue/Purple/Red club cutoffs (so Holdout Blue states are true national Blue states!)
club50_map <- s_f50 %>% filter(year == 2020) %>% select(abb, club50 = pre21_club)
psy_h15 <- psy_h15 %>% left_join(club50_map, by = "abb")
psy_d35 <- psy_d35 %>% left_join(club50_map, by = "abb")
psy_f50 <- psy_f50 %>% left_join(club50_map, by = "abb")

# ==============================================================================
# 4A. DESCRIPTIVES & RATE SCORECARD ACROSS DISCOVERY 35, HOLDOUT 15, FULL 50
# ==============================================================================
cat("======================================================================\n")
cat("4A. DURABILITY DESCRIPTIVES: DISCOVERY 35, HOLDOUT 15, FULL 50\n")
cat("======================================================================\n")

for (pair in list(list("Discovery_35", psy_d35), list("Holdout_15", psy_h15), list("Full_50", psy_f50))) {
  p <- pair[[2]]
  cat(sprintf("\n[%s] Active policy-state-yrs = %d | Total retrenchments = %d (%.2f /100 yrs)\n",
              pair[[1]], nrow(p), sum(p$retrench), 100 * mean(p$retrench)))
  cat("  By Venue:\n")
  print(p %>% group_by(venue) %>%
          summarise(n_pol = n_distinct(policy_id), yrs = n(), ev = sum(retrench),
                    rate = round(100 * ev / yrs, 2), .groups = "drop") %>% arrange(desc(rate)))
  cat("  By Cost Incidence:\n")
  print(p %>% group_by(cost_incidence) %>%
          summarise(n_pol = n_distinct(policy_id), yrs = n(), ev = sum(retrench),
                    rate = round(100 * ev / yrs, 2), .groups = "drop") %>% arrange(desc(rate)))
}

# Full 50 policy-by-policy scorecard
pol_score50 <- psy_f50 %>%
  group_by(policy_id, label, venue, cost_incidence, sector, binding_11) %>%
  summarise(
    ever_states = n_distinct(abb), at_risk_yrs = n(), n_retrench = sum(retrench),
    states_retrench = n_distinct(abb[retrench == 1]),
    pct_states_retrench = round(100 * states_retrench / ever_states, 1),
    rate_per_100 = round(100 * n_retrench / at_risk_yrs, 2),
    .groups = "drop"
  ) %>% arrange(desc(rate_per_100))
write_csv(pol_score50, file.path(out_dir, "kill_t5_arm4_scorecard_full50.csv"))

# ==============================================================================
# 4B. CORE REGRESSION BATTERY: STATE-CLUSTERED vs TWO-WAY STATE+POLICY CLUSTERED!
# ==============================================================================
cat("\n======================================================================\n")
cat("4B. STATE + YEAR FE MODELS: ~abb vs TWO-WAY ~abb + policy_id CLUSTERING\n")
cat("======================================================================\n")

run_arm4_models <- function(psy_in, sample_lab) {
  specs <- list(
    list("All22_Venue",        psy_in,                                               retrench_100 ~ i(venue, ref = "Statutory") | abb + year),
    list("All22_CostInc",      psy_in,                                               retrench_100 ~ i(cost_incidence, ref = "Buried_Utility") | abb + year),
    list("All22_Joint",        psy_in,                                               retrench_100 ~ is_exec_or_puc + is_salient_voter + i(sector, ref = "Power") | abb + year),
    list("All22_NoACC2_Venue", psy_in %>% filter(policy_id != "P14_ACC2_ZEV"),       retrench_100 ~ i(venue, ref = "Statutory") | abb + year),
    list("All22_NoACC2_Joint", psy_in %>% filter(policy_id != "P14_ACC2_ZEV"),       retrench_100 ~ is_exec_or_puc + is_salient_voter + i(sector, ref = "Power") | abb + year),
    list("Bind11_ExecPUC",     psy_in %>% filter(binding_11),                        retrench_100 ~ is_exec_or_puc | abb + year),
    list("Bind11_Salient",     psy_in %>% filter(binding_11),                        retrench_100 ~ is_salient_voter | abb + year),
    list("Bind11_Joint",       psy_in %>% filter(binding_11),                        retrench_100 ~ is_exec_or_puc + is_salient_voter | abb + year),
    list("Bind11_NoACC2_EP",   psy_in %>% filter(binding_11, policy_id != "P14_ACC2_ZEV"), retrench_100 ~ is_exec_or_puc | abb + year),
    list("Bind11_NoACC2_Sal",  psy_in %>% filter(binding_11, policy_id != "P14_ACC2_ZEV"), retrench_100 ~ is_salient_voter | abb + year),
    list("Bind11_NoACC2_Jnt",  psy_in %>% filter(binding_11, policy_id != "P14_ACC2_ZEV"), retrench_100 ~ is_exec_or_puc + is_salient_voter | abb + year),
    list("Blue_Sal_vs_Bur",    psy_in %>% filter(club50 == "Blue", cost_incidence %in% c("Salient_Voter","Buried_Utility")),
                                                                                     retrench_100 ~ is_salient_voter | abb + year),
    list("Blue_NoACC2_SalBur", psy_in %>% filter(club50 == "Blue", policy_id != "P14_ACC2_ZEV", cost_incidence %in% c("Salient_Voter","Buried_Utility")),
                                                                                     retrench_100 ~ is_salient_voter | abb + year)
  )

  rows <- list()
  for (sp in specs) {
    nm <- sp[[1]]; dat <- sp[[2]]; fml <- sp[[3]]
    f_st <- feols(fml, data = dat, cluster = ~abb)
    f_tw <- feols(fml, data = dat, cluster = ~abb + policy_id)
    ct_st <- coeftest(f_st)
    ct_tw <- coeftest(f_tw)
    rows[[nm]] <- tibble(
      sample = sample_lab, model = nm, n_obs = f_st$nobs, n_events = sum(dat$retrench),
      term = rownames(ct_st),
      est = ct_st[, 1],
      se_state = ct_st[, 2], p_state = ct_st[, 4],
      se_twoway = ct_tw[, 2], p_twoway = ct_tw[, 4]
    )
  }
  bind_rows(rows)
}

m4_all <- bind_rows(
  run_arm4_models(psy_d35, "Discovery_35"),
  run_arm4_models(psy_h15, "Holdout_15"),
  run_arm4_models(psy_f50, "Full_50")
)
write_csv(m4_all, file.path(out_dir, "kill_t5_arm4_models_all.csv"))

cat("--- KEY COEFFICIENTS: DISCOVERY 35 vs HOLDOUT 15 vs FULL 50 (~abb vs ~abb+policy_id) ---\n")
print(m4_all %>%
        filter(model %in% c("All22_Venue", "All22_CostInc", "All22_Joint", "All22_NoACC2_Joint",
                            "Bind11_ExecPUC", "Bind11_Salient", "Bind11_NoACC2_EP", "Bind11_NoACC2_Sal",
                            "Blue_Sal_vs_Bur", "Blue_NoACC2_SalBur"),
               !grepl("sector::|Subsidy|Voluntary|Mixed", term)) %>%
        select(model, term, sample, n_obs, n_events, est, se_state, p_state, se_twoway, p_twoway) %>%
        arrange(model, term, sample) %>%
        mutate(across(c(est, se_state, p_state, se_twoway, p_twoway), ~ round(.x, 4))),
      n = 90, width = 175)

# ==============================================================================
# 4C. EXACT POISSON RATE RATIOS, WITHIN-BLUE, WITHIN-GHG-TARGETS & RPS SURVIVAL
# ==============================================================================
cat("\n======================================================================\n")
cat("4C. EXACT RATE RATIOS: VENUE, BLUE SALIENT TRAP, GHG TARGETS, RPS SURVIVAL\n")
cat("======================================================================\n")

rr_rows <- list()
for (pair in list(list("Discovery_35", psy_d35), list("Holdout_15", psy_h15), list("Full_50", psy_f50))) {
  lab <- pair[[1]]; p <- pair[[2]]
  # 1. Exec vs Stat (All 22)
  e_ex <- sum(p$retrench[p$venue == "Executive_Admin"]); y_ex <- sum(p$venue == "Executive_Admin")
  e_pu <- sum(p$retrench[p$venue == "PUC_Admin"]);       y_pu <- sum(p$venue == "PUC_Admin")
  e_st <- sum(p$retrench[p$venue == "Statutory"]);       y_st <- sum(p$venue == "Statutory")
  pt_ex <- poisson.test(c(e_ex, e_st), c(y_ex, y_st))
  pt_pu <- poisson.test(c(e_pu, e_st), c(y_pu, y_st))

  # 2. Binding-Only Exec/PUC vs Stat
  pb <- p %>% filter(binding_11)
  b_ep <- sum(pb$retrench[pb$is_exec_or_puc == 1]); yb_ep <- sum(pb$is_exec_or_puc == 1)
  b_st <- sum(pb$retrench[pb$venue == "Statutory"]); yb_st <- sum(pb$venue == "Statutory")
  pt_b <- poisson.test(c(b_ep, b_st), c(yb_ep, yb_st))

  # 3. Binding-Only EXCLUDING ACC2: Exec/PUC vs Stat
  pbn <- pb %>% filter(policy_id != "P14_ACC2_ZEV")
  bn_ep <- sum(pbn$retrench[pbn$is_exec_or_puc == 1]); ybn_ep <- sum(pbn$is_exec_or_puc == 1)
  bn_st <- sum(pbn$retrench[pbn$venue == "Statutory"]); ybn_st <- sum(pbn$venue == "Statutory")
  pt_bn <- poisson.test(c(bn_ep, bn_st), c(ybn_ep, ybn_st))

  # 4. Within-Blue (club50 == "Blue"): Salient Voter vs Buried Utility (WITH & WITHOUT ACC2)
  pbl <- p %>% filter(club50 == "Blue")
  bl_s <- sum(pbl$retrench[pbl$cost_incidence == "Salient_Voter"]);  ybl_s <- sum(pbl$cost_incidence == "Salient_Voter")
  bl_b <- sum(pbl$retrench[pbl$cost_incidence == "Buried_Utility"]); ybl_b <- sum(pbl$cost_incidence == "Buried_Utility")
  pt_bl <- poisson.test(c(bl_s, bl_b), c(ybl_s, ybl_b))

  pbln <- pbl %>% filter(policy_id != "P14_ACC2_ZEV")
  bln_s <- sum(pbln$retrench[pbln$cost_incidence == "Salient_Voter"]);  ybln_s <- sum(pbln$cost_incidence == "Salient_Voter")
  bln_b <- sum(pbln$retrench[pbln$cost_incidence == "Buried_Utility"]); ybln_b <- sum(pbln$cost_incidence == "Buried_Utility")
  pt_bln <- poisson.test(c(bln_s, bln_b), c(ybln_s, ybln_b))

  # 5. Within-GHG-Targets: Exec vs Statutory spell-level Fisher test
  g_ex <- p %>% filter(policy_id == "P04_GHG_Target_Exec") %>%
    group_by(abb) %>% summarise(ret = max(retrench), .groups = "drop")
  g_st <- p %>% filter(policy_id == "P04b_GHG_Target_Stat") %>%
    group_by(abb) %>% summarise(ret = max(retrench), .groups = "drop")
  ft_g <- fisher.test(matrix(c(sum(g_ex$ret), nrow(g_ex) - sum(g_ex$ret),
                               sum(g_st$ret), nrow(g_st) - sum(g_st$ret)), nrow = 2, byrow = TRUE))

  rr_rows[[lab]] <- tibble(
    sample = lab,
    test = c("Exec_vs_Stat_All22", "PUC_vs_Stat_All22", "Bind11_ExecPUC_vs_Stat",
             "Bind11_NoACC2_ExecPUC_vs_Stat", "Blue_Salient_vs_Buried",
             "Blue_NoACC2_Salient_vs_Buried", "Within_GHG_Exec_vs_Stat_Fisher"),
    ev1 = c(e_ex, e_pu, b_ep, bn_ep, bl_s, bln_s, sum(g_ex$ret)),
    den1 = c(y_ex, y_pu, yb_ep, ybn_ep, ybl_s, ybln_s, nrow(g_ex)),
    ev2 = c(e_st, e_st, b_st, bn_st, bl_b, bln_b, sum(g_st$ret)),
    den2 = c(y_st, y_st, yb_st, ybn_st, ybl_b, ybln_b, nrow(g_st)),
    rate1_pct = round(100 * c(e_ex/y_ex, e_pu/y_pu, b_ep/yb_ep, bn_ep/ybn_ep, bl_s/ybl_s, bln_s/ybln_s, sum(g_ex$ret)/nrow(g_ex)), 2),
    rate2_pct = round(100 * c(e_st/y_st, e_st/y_st, b_st/yb_st, bn_st/ybn_st, bl_b/ybl_b, bln_b/ybln_b, sum(g_st$ret)/nrow(g_st)), 2),
    ratio = round(c(pt_ex$estimate, pt_pu$estimate, pt_b$estimate, pt_bn$estimate, pt_bl$estimate, pt_bln$estimate, NA), 2),
    p_val = c(pt_ex$p.value, pt_pu$p.value, pt_b$p.value, pt_bn$p.value, pt_bl$p.value, pt_bln$p.value, ft_g$p.value)
  )
}
rr_tbl <- bind_rows(rr_rows)
print(rr_tbl %>% mutate(p_val = signif(p_val, 4)), n = 30, width = 160)
write_csv(rr_tbl, file.path(out_dir, "kill_t5_arm4_rate_ratios.csv"))

# Binding RPS Survival under Unified Republican Control (Full 50, separated by split!)
cat("\n--- BINDING RPS SURVIVAL UNDER UNIFIED REPUBLICAN CONTROL (FULL 50) ---\n")
rps_stress50 <- s_f50 %>%
  group_by(abb, split) %>%
  filter(any(w4_rps_audited >= 2)) %>%
  summarise(
    rps_first_yr = min(year[w4_rps_audited >= 2]),
    rps_2026 = w4_rps_audited[year == 2026],
    rps_target_2026 = x_rps_binding_audited[year == 2026],
    ever_dropped_below_2 = as.integer(any(year > rps_first_yr & w4_rps_audited < 2)),
    repealed_by_2026 = as.integer(rps_2026 < 2),
    drop_yr = ifelse(ever_dropped_below_2 == 1, min(year[year > rps_first_yr & w4_rps_audited < 2]), NA_real_),
    yrs_unified_rep_post_rps = sum(year >= rps_first_yr & UnifiedRep == 1, na.rm = TRUE),
    pre21_UnifiedRep = first(pre21_UnifiedRep),
    .groups = "drop"
  ) %>%
  filter(yrs_unified_rep_post_rps > 0 | pre21_UnifiedRep == 1) %>%
  arrange(split, desc(repealed_by_2026), desc(ever_dropped_below_2), desc(yrs_unified_rep_post_rps))

print(rps_stress50, n = 25, width = 160)
for (sp in c("discovery", "holdout", "all")) {
  sub <- if (sp == "all") rps_stress50 else rps_stress50 %>% filter(split == sp)
  cat(sprintf("  %-10s: Intact in 2026 = %d/%d (%.1f%%) | Never dropped below 2 = %d/%d (%.1f%%)\n",
              sp, sum(1 - sub$repealed_by_2026), nrow(sub), 100 * mean(1 - sub$repealed_by_2026),
              sum(1 - sub$ever_dropped_below_2), nrow(sub), 100 * mean(1 - sub$ever_dropped_below_2)))
}
write_csv(rps_stress50, file.path(out_dir, "kill_t5_arm4_rps_unified_rep_50.csv"))

# ==============================================================================
# 4D. NET-BILLING SHIFT MECHANISM TEST (HOLDOUT 15 & FULL 50)
# ==============================================================================
cat("\n======================================================================\n")
cat("4D. NET-BILLING SHIFT MECHANISM TEST (SOLAR PENETRATION + ELEC PRICE)\n")
cat("======================================================================\n")

build_nem <- function(dat) {
  dat %>%
    left_join(club50_map, by = "abb") %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(
      nem_active_lag = dplyr::lag(netmeter_yearadopted_21, 1),
      nb_lag = dplyr::lag(net_billing_shifted, 1),
      nb_event = as.integer(net_billing_shifted == 1 & nb_lag == 0),
      solar_res_lag = dplyr::lag(solar_res_share_res_elec, 1),
      ln_p_res_lag = dplyr::lag(ln_p_elec_res, 1)
    ) %>%
    ungroup() %>%
    filter(nem_active_lag == 1, nb_lag == 0, year >= 2000, year <= 2025)
}

nem_rows <- list()
for (cfg in list(
  list("Disc35_All",       build_nem(s_d35)),
  list("Holdout15_All",    build_nem(s_h15)),
  list("Full50_All",       build_nem(s_f50)),
  list("Full50_Blue",      build_nem(s_f50) %>% filter(club50 == "Blue")),
  list("Full50_Red",       build_nem(s_f50) %>% filter(club50 == "Red")),
  list("Full50_No_HI_CA",  build_nem(s_f50) %>% filter(!abb %in% c("HI","CA")))
)) {
  nm <- cfg[[1]]; d <- cfg[[2]]
  ft <- feols(I(100 * nb_event) ~ solar_res_lag + ln_p_res_lag | abb + year, data = d, cluster = ~abb)
  ct <- coeftest(ft)
  cx <- tryCatch(coxph(Surv(year - 1, year, nb_event) ~ solar_res_lag + ln_p_res_lag + cluster(abb), data = d),
                 error = function(e) NULL)
  cx_cf <- if (!is.null(cx)) summary(cx)$coefficients else NULL
  nem_rows[[nm]] <- tibble(
    spec = nm, n_obs = nrow(d), n_events = sum(d$nb_event),
    twfe_solar_est = round(ct["solar_res_lag", 1], 4), twfe_solar_p = round(ct["solar_res_lag", 4], 4),
    twfe_price_est = round(ct["ln_p_res_lag", 1], 4),  twfe_price_p = round(ct["ln_p_res_lag", 4], 4),
    cox_solar_est = if (!is.null(cx_cf)) round(cx_cf["solar_res_lag", 1], 4) else NA_real_,
    cox_solar_p   = if (!is.null(cx_cf)) round(cx_cf["solar_res_lag", 6], 4) else NA_real_
  )
}
nem_tbl <- bind_rows(nem_rows)
print(nem_tbl, width = 160)
write_csv(nem_tbl, file.path(out_dir, "kill_t5_arm4_netbilling_mechanism.csv"))

# ==============================================================================
# 4E. open_judgment_calls.csv SENSITIVITY BATTERY & TARGET-CUT SENSITIVITY (FULL 50)
# ==============================================================================
cat("\n======================================================================\n")
cat("4E. open_judgment_calls.csv SENSITIVITY BATTERY (FULL 50)\n")
cat("======================================================================\n")

# Construct modified panels testing each judgment call individually AND worst-case adversarial combo
make_jc_panel <- function(jc_name) {
  d <- s_f50
  if (jc_name == "JC1_GHGTarget_NoUnrescindedLapse") {
    # Uniform NM rule: keep AZ (2010-2026), IL (2009-2026), MI (2011-2018) at 1 (no executive rescission found)
    d <- d %>% mutate(w_ghg_targets_audited = case_when(
      abb == "AZ" & year >= 2010 ~ 1,
      abb == "IL" & year >= 2009 ~ 1,
      abb == "MI" & year >= 2011 & year <= 2018 ~ 1,
      TRUE ~ w_ghg_targets_audited
    ))
  } else if (jc_name == "JC2a_Sec177_OnBooks_VA1") {
    d <- d %>% mutate(environment_CA_car_emissions_standards_21 = ifelse(abb == "VA" & year >= 2025, 1, environment_CA_car_emissions_standards_21))
  } else if (jc_name == "JC2b_Sec177_InForce_NV0") {
    d <- d %>% mutate(environment_CA_car_emissions_standards_21 = ifelse(abb == "NV" & year == 2026, 0, environment_CA_car_emissions_standards_21))
  } else if (jc_name == "JC3_ElecDecoup_MI3_CO2020") {
    d <- d %>% mutate(w4_electric_decoupling_21 = case_when(
      abb == "MI" & year >= 2012 ~ 3,
      abb == "CO" & year %in% 2017:2019 ~ 1,
      TRUE ~ w4_electric_decoupling_21
    ))
  } else if (jc_name == "JC4_EERS_IA2") {
    d <- d %>% mutate(w_ee_21 = ifelse(abb == "IA" & year >= 2024, 2, w_ee_21))
  } else if (jc_name == "JC5_PubBldg_AL1_Solar_UT2") {
    d <- d %>% mutate(
      public_building_standards_audited = ifelse(abb == "AL" & year >= 2016 & year <= 2024, 1, public_building_standards_audited),
      w_Environment_Solar_TaxCredit_21 = ifelse(abb == "UT" & year >= 2024, 2, w_Environment_Solar_TaxCredit_21)
    )
  } else if (jc_name == "JC_ADVERSARIAL_WORST_CASE") {
    # Simultaneously remove EVERY judgment-call retrenchment in Executive/PUC/Fiscal venues
    # while KEEPING all statutory retrenchments (IA, OH, KS, MT, TX, etc.)!
    d <- d %>% mutate(
      w_ghg_targets_audited = case_when(
        abb == "AZ" & year >= 2010 ~ 1,
        abb == "IL" & year >= 2009 ~ 1,
        abb == "MI" & year >= 2011 & year <= 2018 ~ 1,
        TRUE ~ w_ghg_targets_audited
      ),
      environment_CA_car_emissions_standards_21 = ifelse(abb == "VA" & year >= 2025, 1, environment_CA_car_emissions_standards_21),
      w4_electric_decoupling_21 = case_when(
        abb == "MI" & year >= 2012 ~ 3,
        abb == "CO" & year %in% 2017:2019 ~ 1,
        TRUE ~ w4_electric_decoupling_21
      ),
      w_Environment_Solar_TaxCredit_21 = ifelse(abb == "UT" & year >= 2024, 2, w_Environment_Solar_TaxCredit_21)
    )
  }
  p <- build_psy(d) %>% filter(policy_id != "P15_Gas_Preempt") %>% left_join(club50_map, by = "abb")

  if (jc_name == "JC6_Add_Continuous_Target_Cuts") {
    # Hostile Reviewer 2 test: Add major statutory/PUC target cuts in RPS & EERS
    # (CT 2026 RPS 34->29, NH 2026 RPS 22.2->19.2, OH 2015 RPS freeze/cut & 2019 cut, AZ 2023 EERS 2.5->1.3, CT 2023 EERS 1.1->0.7, NH 2023 EERS 1.3->0.78)
    p <- p %>% mutate(
      retrench = case_when(
        policy_id == "P01_RPS_Binding" & ((abb == "CT" & year == 2026) | (abb == "NH" & year == 2026) | (abb == "OH" & year %in% c(2015, 2020))) ~ 1L,
        policy_id == "P05_EERS_Binding" & ((abb == "AZ" & year == 2023) | (abb == "CT" & year == 2023) | (abb == "NH" & year == 2023)) ~ 1L,
        TRUE ~ retrench
      ),
      retrench_100 = 100 * retrench
    )
  }
  p
}

jc_list <- c("Baseline_Full50", "JC1_GHGTarget_NoUnrescindedLapse", "JC2a_Sec177_OnBooks_VA1",
             "JC2b_Sec177_InForce_NV0", "JC3_ElecDecoup_MI3_CO2020", "JC4_EERS_IA2",
             "JC5_PubBldg_AL1_Solar_UT2", "JC6_Add_Continuous_Target_Cuts", "JC_ADVERSARIAL_WORST_CASE")

jc_rows <- lapply(jc_list, function(jc) {
  p <- if (jc == "Baseline_Full50") psy_f50 else make_jc_panel(jc)
  # 1. All-22 Venue (Exec & PUC vs Stat)
  f_v <- feols(retrench_100 ~ i(venue, ref = "Statutory") | abb + year, data = p, cluster = ~abb)
  f_v_tw <- feols(retrench_100 ~ i(venue, ref = "Statutory") | abb + year, data = p, cluster = ~abb + policy_id)
  ct_v <- coeftest(f_v); ct_v_tw <- coeftest(f_v_tw)

  # 2. Bind-11 Exec/PUC vs Stat (with & without ACC2)
  pb <- p %>% filter(binding_11)
  f_b <- feols(retrench_100 ~ is_exec_or_puc | abb + year, data = pb, cluster = ~abb)
  f_b_tw <- feols(retrench_100 ~ is_exec_or_puc | abb + year, data = pb, cluster = ~abb + policy_id)
  ct_b <- coeftest(f_b); ct_b_tw <- coeftest(f_b_tw)

  # 3. Within-Blue Salient vs Buried (with & without ACC2)
  pbl <- p %>% filter(club50 == "Blue")
  bl_s <- sum(pbl$retrench[pbl$cost_incidence == "Salient_Voter"]);  ybl_s <- sum(pbl$cost_incidence == "Salient_Voter")
  bl_b <- sum(pbl$retrench[pbl$cost_incidence == "Buried_Utility"]); ybl_b <- sum(pbl$cost_incidence == "Buried_Utility")
  pt_bl <- poisson.test(c(bl_s, bl_b), c(ybl_s, ybl_b))

  pbln <- pbl %>% filter(policy_id != "P14_ACC2_ZEV")
  bln_s <- sum(pbln$retrench[pbln$cost_incidence == "Salient_Voter"]);  ybln_s <- sum(pbln$cost_incidence == "Salient_Voter")
  bln_b <- sum(pbln$retrench[pbln$cost_incidence == "Buried_Utility"]); ybln_b <- sum(pbln$cost_incidence == "Buried_Utility")
  pt_bln <- poisson.test(c(bln_s, bln_b), c(ybln_s, ybln_b))

  tibble(
    sensitivity = jc,
    tot_events = sum(p$retrench),
    exec_est = round(ct_v["venue::Executive_Admin", 1], 3),
    exec_p_st = round(ct_v["venue::Executive_Admin", 4], 4),
    exec_p_tw = round(ct_v_tw["venue::Executive_Admin", 4], 4),
    puc_est = round(ct_v["venue::PUC_Admin", 1], 3),
    puc_p_st = round(ct_v["venue::PUC_Admin", 4], 4),
    puc_p_tw = round(ct_v_tw["venue::PUC_Admin", 4], 4),
    bind_ep_est = round(ct_b["is_exec_or_puc", 1], 3),
    bind_ep_p_st = round(ct_b["is_exec_or_puc", 4], 4),
    bind_ep_p_tw = round(ct_b_tw["is_exec_or_puc", 4], 4),
    blue_rr = round(pt_bl$estimate, 2),
    blue_p = signif(pt_bl$p.value, 3),
    blue_noacc_rr = round(pt_bln$estimate, 2),
    blue_noacc_p = signif(pt_bln$p.value, 3)
  )
}) %>% bind_rows()

print(jc_rows, n = 15, width = 185)
write_csv(jc_rows, file.path(out_dir, "kill_t5_arm4_judgment_calls_sensitivity.csv"))

# ==============================================================================
# 4F. FULL 50 STRESS TESTS: 50-STATE LOSO, 4-REGION LORO, 22-POLICY LOPO, 1000-PERM RI, SENSEMAKR
# ==============================================================================
cat("\n======================================================================\n")
cat("4F. FULL 50 STRESS TESTS: LOSO-50, LORO-4, LOPO-22, 1000-PERM RI, SENSEMAKR\n")
cat("======================================================================\n")

# 1. 50-state LOSO
loso50 <- lapply(sort(unique(psy_f50$abb)), function(st) {
  sub <- psy_f50 %>% filter(abb != st)
  f_v <- feols(retrench_100 ~ is_exec_or_puc | abb + year, data = sub, cluster = ~abb)
  f_s <- feols(retrench_100 ~ is_salient_voter | abb + year, data = sub %>% filter(cost_incidence %in% c("Salient_Voter","Buried_Utility")), cluster = ~abb)
  f_bl <- feols(retrench_100 ~ is_salient_voter | abb + year, data = sub %>% filter(club50 == "Blue", cost_incidence %in% c("Salient_Voter","Buried_Utility")), cluster = ~abb)
  tibble(
    dropped = st,
    ep_est = coeftest(f_v)[1,1], ep_p = coeftest(f_v)[1,4],
    sal_est = coeftest(f_s)[1,1], sal_p = coeftest(f_s)[1,4],
    blue_sal_est = coeftest(f_bl)[1,1], blue_sal_p = coeftest(f_bl)[1,4]
  )
}) %>% bind_rows()
cat("50-State LOSO (State-clustered):\n")
cat(sprintf("  All22 Exec/PUC vs Rest: est [%.3f, %.3f], max p = %.4f\n", min(loso50$ep_est), max(loso50$ep_est), max(loso50$ep_p)))
cat(sprintf("  Salient vs Buried (All): est [%.3f, %.3f], max p = %.4f\n", min(loso50$sal_est), max(loso50$sal_est), max(loso50$sal_p)))
cat(sprintf("  Salient vs Buried (Blue): est [%.3f, %.3f], max p = %.4f\n", min(loso50$blue_sal_est), max(loso50$blue_sal_est), max(loso50$blue_sal_p)))
write_csv(loso50, file.path(out_dir, "kill_t5_arm4_loso50.csv"))

# 2. 4-Region LORO
loro4 <- lapply(sort(unique(psy_f50$census_region)), function(rg) {
  sub <- psy_f50 %>% filter(census_region != rg)
  f_v <- feols(retrench_100 ~ i(venue, ref = "Statutory") | abb + year, data = sub, cluster = ~abb)
  f_bl <- feols(retrench_100 ~ is_salient_voter | abb + year, data = sub %>% filter(club50 == "Blue", cost_incidence %in% c("Salient_Voter","Buried_Utility")), cluster = ~abb)
  ct_v <- coeftest(f_v); ct_bl <- coeftest(f_bl)
  tibble(
    dropped_region = rg,
    exec_est = round(ct_v["venue::Executive_Admin", 1], 3), exec_p = round(ct_v["venue::Executive_Admin", 4], 4),
    puc_est = round(ct_v["venue::PUC_Admin", 1], 3), puc_p = round(ct_v["venue::PUC_Admin", 4], 4),
    blue_sal_est = round(ct_bl[1, 1], 3), blue_sal_p = round(ct_bl[1, 4], 4)
  )
}) %>% bind_rows()
cat("\n4-Region LORO:\n")
print(loro4)
write_csv(loro4, file.path(out_dir, "kill_t5_arm4_loro4.csv"))

# 3. 22-Policy LOPO (Leave-One-Policy-Out!)
lopo22 <- lapply(sort(unique(psy_f50$policy_id)), function(dp) {
  sub <- psy_f50 %>% filter(policy_id != dp)
  f_v <- feols(retrench_100 ~ i(venue, ref = "Statutory") | abb + year, data = sub, cluster = ~abb)
  f_v_tw <- feols(retrench_100 ~ i(venue, ref = "Statutory") | abb + year, data = sub, cluster = ~abb + policy_id)
  ct_v <- coeftest(f_v); ct_tw <- coeftest(f_v_tw)

  # Blue Salient vs Buried (check if still both groups exist)
  pbl <- sub %>% filter(club50 == "Blue", cost_incidence %in% c("Salient_Voter","Buried_Utility"))
  f_bl <- feols(retrench_100 ~ is_salient_voter | abb + year, data = pbl, cluster = ~abb)
  ct_bl <- coeftest(f_bl)

  # Binding-only Exec/PUC
  pb <- sub %>% filter(binding_11)
  f_b <- feols(retrench_100 ~ is_exec_or_puc | abb + year, data = pb, cluster = ~abb)
  ct_b <- coeftest(f_b)

  tibble(
    dropped_policy = dp,
    exec_est = round(ct_v["venue::Executive_Admin", 1], 3),
    exec_p_st = round(ct_v["venue::Executive_Admin", 4], 4),
    exec_p_tw = round(ct_tw["venue::Executive_Admin", 4], 4),
    puc_est = round(ct_v["venue::PUC_Admin", 1], 3),
    puc_p_st = round(ct_v["venue::PUC_Admin", 4], 4),
    bind_ep_est = round(ct_b[1, 1], 3),
    bind_ep_p_st = round(ct_b[1, 4], 4),
    blue_sal_est = round(ct_bl[1, 1], 3),
    blue_sal_p_st = round(ct_bl[1, 4], 4)
  )
}) %>% bind_rows()
cat("\n22-Policy LOPO (Leave-One-Policy-Out on Full 50):\n")
print(lopo22, n = 25, width = 165)
write_csv(lopo22, file.path(out_dir, "kill_t5_arm4_lopo22.csv"))

# 4. 1,000-Permutation Randomization Inference:
#    RI-A: Permute policy-level venue & cost_incidence labels across the 22 policies! (Exact cluster-level RI!)
#    RI-B: Permute retrenchment indicator within each state across active policy-years! (State-level RI!)
set.seed(20260504)
B <- 1000

# Pre-aggregate to policy-level for ultra-fast exact policy-cluster RI AND policy-state-year demeaned stats
# Actually, let's compute exact TWFE coefficients on demeaned retrench_100 (or direct feols on 22-policy summaries)!
# Wait: with State + Year FE, let's residualize retrench_100 on abb + year ONCE, wait—the regressors also need residualizing on abb + year!
# Better: run exact weighted policy-level difference AND exact feols for B=1000? Let's time 1000 feols calls vs fast FWL!
# Even cleaner: precompute policy-level exposure-weighted mean retrenchment AND also run exact feols inside 1000 perms (fixest takes ~0.5ms per call -> 1000 calls ~ 2 seconds!).
pol_key <- psy_f50 %>% distinct(policy_id, venue, cost_incidence, is_exec_or_puc, is_salient_voter, binding_11)
pol_key_noacc <- pol_key %>% filter(policy_id != "P14_ACC2_ZEV")

obs_ep_all <- coef(feols(retrench_100 ~ is_exec_or_puc | abb + year, data = psy_f50))["is_exec_or_puc"]
obs_ep_noacc <- coef(feols(retrench_100 ~ is_exec_or_puc | abb + year, data = psy_f50 %>% filter(policy_id != "P14_ACC2_ZEV")))["is_exec_or_puc"]
obs_sal_all <- coef(feols(retrench_100 ~ is_salient_voter | abb + year, data = psy_f50))["is_salient_voter"]
obs_sal_blue <- coef(feols(retrench_100 ~ is_salient_voter | abb + year, data = psy_f50 %>% filter(club50 == "Blue")))["is_salient_voter"]
obs_sal_blue_noacc <- coef(feols(retrench_100 ~ is_salient_voter | abb + year,
                                 data = psy_f50 %>% filter(club50 == "Blue", policy_id != "P14_ACC2_ZEV")))["is_salient_voter"]

# Precompute within-abb+year demeaned retrench_100 and policy indicator matrix (N x 22) for instant exact FWL!
# That gives EXACT identical coefficients to feols(y ~ x | abb + year) in 1/100th the time!
demean_fe <- function(dat) {
  # Demean y and every policy dummy by abb + year using fixest::demean
  P_mat <- model.matrix(~ 0 + policy_id, data = dat)
  colnames(P_mat) <- sub("^policy_id", "", colnames(P_mat))
  dm <- fixest::demean(cbind(y = dat$retrench_100, P_mat), f = dat[, c("abb", "year")])
  list(y = dm[, 1], P = dm[, -1, drop = FALSE], pols = colnames(P_mat))
}

dm_all <- demean_fe(psy_f50)
dm_noacc <- demean_fe(psy_f50 %>% filter(policy_id != "P14_ACC2_ZEV"))
dm_blue <- demean_fe(psy_f50 %>% filter(club50 == "Blue"))
dm_blue_noacc <- demean_fe(psy_f50 %>% filter(club50 == "Blue", policy_id != "P14_ACC2_ZEV"))

fwl_beta <- function(dm_obj, w_vec) {
  x <- as.vector(dm_obj$P %*% w_vec)
  sum(x * dm_obj$y) / sum(x * x)
}

# Verify FWL matches feols to 1e-8!
w_ep_all <- as.numeric(pol_key$is_exec_or_puc[match(dm_all$pols, pol_key$policy_id)])
stopifnot(abs(fwl_beta(dm_all, w_ep_all) - obs_ep_all) < 1e-6)

w_ep_noacc <- as.numeric(pol_key_noacc$is_exec_or_puc[match(dm_noacc$pols, pol_key_noacc$policy_id)])
w_sal_all <- as.numeric(pol_key$is_salient_voter[match(dm_all$pols, pol_key$policy_id)])
w_sal_blue <- as.numeric(pol_key$is_salient_voter[match(dm_blue$pols, pol_key$policy_id)])
w_sal_blue_noacc <- as.numeric(pol_key_noacc$is_salient_voter[match(dm_blue_noacc$pols, pol_key_noacc$policy_id)])

ri_pol <- matrix(NA_real_, B, 5)
for (b in 1:B) {
  ri_pol[b, 1] <- fwl_beta(dm_all, sample(w_ep_all))
  ri_pol[b, 2] <- fwl_beta(dm_noacc, sample(w_ep_noacc))
  ri_pol[b, 3] <- fwl_beta(dm_all, sample(w_sal_all))
  ri_pol[b, 4] <- fwl_beta(dm_blue, sample(w_sal_blue))
  ri_pol[b, 5] <- fwl_beta(dm_blue_noacc, sample(w_sal_blue_noacc))
}

# RI-B: Within-state permutation of retrenchment events across active policy-years (preserving each state's total retrenchments!)
obs_vec <- c(obs_ep_all, obs_ep_noacc, obs_sal_all, obs_sal_blue, obs_sal_blue_noacc)
# Precompute residualized x vectors
x_ep_all <- as.vector(dm_all$P %*% w_ep_all); denom_1 <- sum(x_ep_all^2)
x_ep_noacc <- as.vector(dm_noacc$P %*% w_ep_noacc); denom_2 <- sum(x_ep_noacc^2)
x_sal_all <- as.vector(dm_all$P %*% w_sal_all); denom_3 <- sum(x_sal_all^2)
x_sal_blue <- as.vector(dm_blue$P %*% w_sal_blue); denom_4 <- sum(x_sal_blue^2)
x_sal_blue_noacc <- as.vector(dm_blue_noacc$P %*% w_sal_blue_noacc); denom_5 <- sum(x_sal_blue_noacc^2)

# Note: sum(x_dm * y_dm) = sum(x_dm * y_raw) because x_dm is already orthogonal to state + year FE!
idx_all_by_st <- split(seq_len(nrow(psy_f50)), psy_f50$abb)
y_all_raw <- psy_f50$retrench_100
idx_noacc <- which(psy_f50$policy_id != "P14_ACC2_ZEV")
psy_noacc <- psy_f50[idx_noacc, ]; idx_noacc_by_st <- split(seq_len(nrow(psy_noacc)), psy_noacc$abb); y_noacc_raw <- psy_noacc$retrench_100
psy_bl <- psy_f50 %>% filter(club50 == "Blue"); idx_bl_by_st <- split(seq_len(nrow(psy_bl)), psy_bl$abb); y_bl_raw <- psy_bl$retrench_100
psy_bln <- psy_f50 %>% filter(club50 == "Blue", policy_id != "P14_ACC2_ZEV"); idx_bln_by_st <- split(seq_len(nrow(psy_bln)), psy_bln$abb); y_bln_raw <- psy_bln$retrench_100

perm_within <- function(y_raw, grp_idx) {
  yp <- y_raw
  for (ix in grp_idx) if (length(ix) > 1 && any(y_raw[ix] != 0)) yp[ix] <- sample(y_raw[ix])
  yp
}

ri_st <- matrix(NA_real_, B, 5)
for (b in 1:B) {
  yp1 <- perm_within(y_all_raw, idx_all_by_st)
  ri_st[b, 1] <- sum(x_ep_all * yp1) / denom_1
  ri_st[b, 3] <- sum(x_sal_all * yp1) / denom_3
  yp2 <- perm_within(y_noacc_raw, idx_noacc_by_st)
  ri_st[b, 2] <- sum(x_ep_noacc * yp2) / denom_2
  yp4 <- perm_within(y_bl_raw, idx_bl_by_st)
  ri_st[b, 4] <- sum(x_sal_blue * yp4) / denom_4
  yp5 <- perm_within(y_bln_raw, idx_bln_by_st)
  ri_st[b, 5] <- sum(x_sal_blue_noacc * yp5) / denom_5
}

ri4_tbl <- tibble(
  test = c("All22_ExecPUC", "All22_NoACC2_ExecPUC", "All22_SalientVoter", "Blue_SalientVoter", "Blue_NoACC2_SalientVoter"),
  obs_est_pp_yr = round(obs_vec, 4),
  ri_policy_cluster_p_2s = round(sapply(1:5, function(k) (sum(abs(ri_pol[, k]) >= abs(obs_vec[k])) + 1) / (B + 1)), 4),
  ri_policy_cluster_p_1s = round(sapply(1:5, function(k) (sum(ri_pol[, k] >= obs_vec[k]) + 1) / (B + 1)), 4),
  ri_within_state_p_2s   = round(sapply(1:5, function(k) (sum(abs(ri_st[, k]) >= abs(obs_vec[k])) + 1) / (B + 1)), 4)
)
cat("\n1,000-Permutation RI (Exact Policy-Cluster Label RI vs Within-State RI):\n")
print(ri4_tbl, width = 150)
write_csv(ri4_tbl, file.path(out_dir, "kill_t5_arm4_ri1000.csv"))

# 5. sensemakr on Full 50 FWL-demeaned (State + Year FE) durability regressions
# Use lm with abb + year factor FE directly on psy_f50 (N ~ 11,000, fast!)
psy_sm <- psy_f50 %>%
  mutate(
    is_transport = as.integer(sector == "Transport"),
    is_buildings = as.integer(sector == "Buildings"),
    is_cross = as.integer(sector == "Cross"),
    abb_f = factor(abb), year_f = factor(year)
  )
fit_sm_ep <- lm(retrench_100 ~ is_exec_or_puc + is_salient_voter + is_transport + is_buildings + is_cross + abb_f + year_f, data = psy_sm)
sm_ep <- sensemakr(fit_sm_ep, treatment = "is_exec_or_puc", benchmark_covariates = c("is_transport", "is_buildings"), kd = 1:3)
sm_sal <- sensemakr(fit_sm_ep, treatment = "is_salient_voter", benchmark_covariates = c("is_buildings", "is_cross"), kd = 1:3)

# Also policy-level collapsed sensemakr (N = 22 policies, conservative cluster-level OVB!)
pol_agg <- psy_f50 %>%
  group_by(policy_id, is_exec_or_puc, is_salient_voter, sector, binding_11) %>%
  summarise(rate_100 = 100 * mean(retrench), yrs = n(), .groups = "drop") %>%
  mutate(is_transport = as.integer(sector == "Transport"), is_binding = as.integer(binding_11))
fit_pol_ep <- lm(rate_100 ~ is_exec_or_puc + is_salient_voter + is_binding, data = pol_agg, weights = yrs)
sm_pol_ep <- sensemakr(fit_pol_ep, treatment = "is_exec_or_puc", benchmark_covariates = c("is_binding"), kd = 1:2)
sm_pol_sal <- sensemakr(fit_pol_ep, treatment = "is_salient_voter", benchmark_covariates = c("is_binding"), kd = 1:2)

sm4_out <- tibble(
  level = c("PSY_FE_ExecPUC", "PSY_FE_SalientVoter", "Policy22_WLS_ExecPUC", "Policy22_WLS_SalientVoter"),
  est = round(c(sm_ep$sensitivity_stats$estimate, sm_sal$sensitivity_stats$estimate,
                sm_pol_ep$sensitivity_stats$estimate, sm_pol_sal$sensitivity_stats$estimate), 4),
  se = round(c(sm_ep$sensitivity_stats$se, sm_sal$sensitivity_stats$se,
               sm_pol_ep$sensitivity_stats$se, sm_pol_sal$sensitivity_stats$se), 4),
  t_stat = round(c(sm_ep$sensitivity_stats$t_statistic, sm_sal$sensitivity_stats$t_statistic,
                   sm_pol_ep$sensitivity_stats$t_statistic, sm_pol_sal$sensitivity_stats$t_statistic), 3),
  rv_q = round(c(sm_ep$sensitivity_stats$rv_q, sm_sal$sensitivity_stats$rv_q,
                 sm_pol_ep$sensitivity_stats$rv_q, sm_pol_sal$sensitivity_stats$rv_q), 4),
  rv_qa = round(c(sm_ep$sensitivity_stats$rv_qa, sm_sal$sensitivity_stats$rv_qa,
                  sm_pol_ep$sensitivity_stats$rv_qa, sm_pol_sal$sensitivity_stats$rv_qa), 4)
)
cat("\nsensemakr (Policy-State-Year FE & Conservative 22-Policy WLS):\n")
print(sm4_out)
write_csv(sm4_out, file.path(out_dir, "kill_t5_arm4_sensemakr.csv"))

# 6. UNCONFOUNDED 2x2 VENUE x VISIBILITY SEPARATION CHECK (POSIIVITY / OVERLAP AUDIT)
cat("\n======================================================================\n")
cat("4G. POSITIVITY AUDIT: VENUE x COST_INCIDENCE 2x2 CELL COUNTS & UNCONFOUNDED TESTS\n")
cat("======================================================================\n")
cell_2x2 <- psy_f50 %>%
  group_by(venue, cost_incidence) %>%
  summarise(n_pol = n_distinct(policy_id), yrs = n(), ev = sum(retrench),
            rate_100 = round(100 * ev / yrs, 2), .groups = "drop")
print(cell_2x2, n = 20, width = 120)

# Pure Venue (holding Cost Incidence == Buried_Utility): PUC_Admin vs Statutory
bur_sub <- psy_f50 %>% filter(cost_incidence == "Buried_Utility", venue %in% c("PUC_Admin", "Statutory"))
f_pure_ven_st <- feols(retrench_100 ~ is_puc | abb + year, data = bur_sub, cluster = ~abb)
f_pure_ven_tw <- feols(retrench_100 ~ is_puc | abb + year, data = bur_sub, cluster = ~abb + policy_id)
pt_pure_ven <- poisson.test(c(sum(bur_sub$retrench[bur_sub$is_puc == 1]), sum(bur_sub$retrench[bur_sub$is_puc == 0])),
                            c(sum(bur_sub$is_puc == 1), sum(bur_sub$is_puc == 0)))

# Pure Visibility (holding Venue %in% c(Exec, PUC), excluding voluntary plans): Salient_Voter vs Buried_Utility
ep_sub <- psy_f50 %>% filter(venue %in% c("Executive_Admin", "PUC_Admin"), cost_incidence %in% c("Salient_Voter", "Buried_Utility"))
f_pure_vis_st <- feols(retrench_100 ~ is_salient_voter | abb + year, data = ep_sub, cluster = ~abb)
f_pure_vis_tw <- feols(retrench_100 ~ is_salient_voter | abb + year, data = ep_sub, cluster = ~abb + policy_id)
pt_pure_vis <- poisson.test(c(sum(ep_sub$retrench[ep_sub$is_salient_voter == 1]), sum(ep_sub$retrench[ep_sub$is_salient_voter == 0])),
                            c(sum(ep_sub$is_salient_voter == 1), sum(ep_sub$is_salient_voter == 0)))

# Pure Visibility EXCLUDING ACC2 (within Exec/PUC): Salient_Voter (NEM + Sec 177) vs Buried_Utility (Elec + Gas Decoup)
ep_noacc <- ep_sub %>% filter(policy_id != "P14_ACC2_ZEV")
f_pv_na_st <- feols(retrench_100 ~ is_salient_voter | abb + year, data = ep_noacc, cluster = ~abb)
f_pv_na_tw <- feols(retrench_100 ~ is_salient_voter | abb + year, data = ep_noacc, cluster = ~abb + policy_id)
pt_pv_na <- poisson.test(c(sum(ep_noacc$retrench[ep_noacc$is_salient_voter == 1]), sum(ep_noacc$retrench[ep_noacc$is_salient_voter == 0])),
                         c(sum(ep_noacc$is_salient_voter == 1), sum(ep_noacc$is_salient_voter == 0)))

# Pure Visibility WITHIN PUC_Admin ONLY (Retail NEM vs Elec+Gas Decoupling — same venue!)
puc_sub <- psy_f50 %>% filter(venue == "PUC_Admin")
f_puc_vis_st <- feols(retrench_100 ~ is_salient_voter | abb + year, data = puc_sub, cluster = ~abb)
pt_puc_vis <- poisson.test(c(sum(puc_sub$retrench[puc_sub$is_salient_voter == 1]), sum(puc_sub$retrench[puc_sub$is_salient_voter == 0])),
                           c(sum(puc_sub$is_salient_voter == 1), sum(puc_sub$is_salient_voter == 0)))

# Within-GHG-Target Fisher test under JC1 (removing AZ, IL, MI un-rescinded lapses)
p_jc1 <- make_jc_panel("JC1_GHGTarget_NoUnrescindedLapse")
g_ex_jc1 <- p_jc1 %>% filter(policy_id == "P04_GHG_Target_Exec") %>% group_by(abb) %>% summarise(ret = max(retrench), .groups = "drop")
g_st_jc1 <- p_jc1 %>% filter(policy_id == "P04b_GHG_Target_Stat") %>% group_by(abb) %>% summarise(ret = max(retrench), .groups = "drop")
ft_ghg_jc1 <- fisher.test(matrix(c(sum(g_ex_jc1$ret), nrow(g_ex_jc1) - sum(g_ex_jc1$ret),
                                   sum(g_st_jc1$ret), nrow(g_st_jc1) - sum(g_st_jc1$ret)), nrow = 2, byrow = TRUE))

sep_tbl <- tibble(
  test = c("Pure_Venue_BuriedOnly_PUC_vs_Stat",
           "Pure_Vis_ExecPUC_Sal_vs_Bur",
           "Pure_Vis_ExecPUC_NoACC2_Sal_vs_Bur",
           "Pure_Vis_PUCOnly_NEM_vs_Decoup",
           "Within_GHGTarget_JC1_NoUnrescinded"),
  fe_est = round(c(coeftest(f_pure_ven_st)[1,1], coeftest(f_pure_vis_st)[1,1],
                   coeftest(f_pv_na_st)[1,1], coeftest(f_puc_vis_st)[1,1], NA), 3),
  p_state = round(c(coeftest(f_pure_ven_st)[1,4], coeftest(f_pure_vis_st)[1,4],
                    coeftest(f_pv_na_st)[1,4], coeftest(f_puc_vis_st)[1,4], NA), 4),
  p_twoway = round(c(coeftest(f_pure_ven_tw)[1,4], coeftest(f_pure_vis_tw)[1,4],
                     coeftest(f_pv_na_tw)[1,4], NA, NA), 4),
  poisson_rr = round(c(pt_pure_ven$estimate, pt_pure_vis$estimate, pt_pv_na$estimate, pt_puc_vis$estimate, NA), 2),
  exact_p = signif(c(pt_pure_ven$p.value, pt_pure_vis$p.value, pt_pv_na$p.value, pt_puc_vis$p.value, ft_ghg_jc1$p.value), 4),
  counts = c(
    sprintf("%d/%d vs %d/%d", sum(bur_sub$retrench[bur_sub$is_puc == 1]), sum(bur_sub$is_puc == 1),
            sum(bur_sub$retrench[bur_sub$is_puc == 0]), sum(bur_sub$is_puc == 0)),
    sprintf("%d/%d vs %d/%d", sum(ep_sub$retrench[ep_sub$is_salient_voter == 1]), sum(ep_sub$is_salient_voter == 1),
            sum(ep_sub$retrench[ep_sub$is_salient_voter == 0]), sum(ep_sub$is_salient_voter == 0)),
    sprintf("%d/%d vs %d/%d", sum(ep_noacc$retrench[ep_noacc$is_salient_voter == 1]), sum(ep_noacc$is_salient_voter == 1),
            sum(ep_noacc$retrench[ep_noacc$is_salient_voter == 0]), sum(ep_noacc$is_salient_voter == 0)),
    sprintf("%d/%d vs %d/%d", sum(puc_sub$retrench[puc_sub$is_salient_voter == 1]), sum(puc_sub$is_salient_voter == 1),
            sum(puc_sub$retrench[puc_sub$is_salient_voter == 0]), sum(puc_sub$is_salient_voter == 0)),
    sprintf("%d/%d vs %d/%d", sum(g_ex_jc1$ret), nrow(g_ex_jc1), sum(g_st_jc1$ret), nrow(g_st_jc1))
  )
)
print(sep_tbl, width = 160)
write_csv(sep_tbl, file.path(out_dir, "kill_t5_arm4_venue_vis_separation.csv"))

cat("\nDONE kill_t5_04_arm4_durability_killtest.R\n")
