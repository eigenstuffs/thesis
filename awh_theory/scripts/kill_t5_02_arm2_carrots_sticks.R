#!/usr/bin/env Rscript
# kill_t5_02_arm2_carrots_sticks.R
# Hostile Reviewer 2 Kill-Test for Candidate Theory 5, Arm 2:
#   - Carrots-vs-Sticks Dual Federalism (IRA CPRG 2024 vs Gas Preemption)
#   - Expose FL, IA, KY conflation between pre-2011 legacy CAP and actual EPA CPRG participation!
#   - Exact counts & binomial/Fisher tests across Discovery 35, Holdout 15, and Full 50
#   - Profile ALL 5 actual CPRG refusers (FL, IA, KY, SD, WY) vs 22 gas-preempting CPRG takers

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
})

panel_path <- "awh_theory/data/theory_panel_1998_2026.rds"
out_dir <- "awh_theory/outputs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

df <- readRDS(panel_path) %>%
  filter(split != "dc_special")

stopifnot(n_distinct(df$abb) == 50, nrow(df) == 50 * 29)

# Verified from bw_audit/memos/BW_AUDIT_AND_2026_EXTENSION.md & build_policy_group_E.py:
# Under IRA Sec. 60114, exactly 45 states + DC submitted EPA CPRG Priority Climate Action Plans;
# the exact 5 states that REFUSED state EPA CPRG planning grants were: FL, IA, KY, SD, WY.
# FL (2008), IA (2008), KY (2011) appear as 1 in climate_action_plan_incl_cprg ONLY because
# they had un-rescinded pre-2011 legacy state CAPs (climate_action_plan_state_initiated == 1)!
actual_cprg_refusers <- c("FL", "IA", "KY", "SD", "WY")

st50 <- df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  summarise(
    split = first(split),
    state_name = first(state_name),
    census_region = first(census_region),
    ever_preempt = as.integer(any(gas_preemption_audited == 1)),
    preempt_yr = ifelse(any(gas_preemption_audited == 1), min(year[gas_preemption_audited == 1]), NA_real_),
    cap_state_first_yr = ifelse(any(climate_action_plan_state_initiated == 1),
                                min(year[climate_action_plan_state_initiated == 1]), NA_real_),
    cap_state_24 = climate_action_plan_state_initiated[year == 2024],
    cap_incl_cprg_24 = climate_action_plan_incl_cprg[year == 2024],
    took_cprg_actual = as.integer(!(first(abb) %in% actual_cprg_refusers)),
    pre21_UnifiedRep = first(pre21_UnifiedRep),
    pre21_UnifiedRep_inclNE = ifelse(first(abb) == "NE", 1, first(pre21_UnifiedRep)),
    pre21_Ideology = first(pre21_Ideology),
    pre21_MassEconCon = first(pre21_MassEconCon),
    pre21_MassCultCon = first(pre21_MassCultCon),
    pre21_Polarization = first(pre21_Polarization),
    sh_mining_19 = sh_realgdp_mining_og[year == 2019],
    res_gas_19 = res_gas_share[year == 2019],
    PctUrban_2020 = first(PctUrban_2020),
    pop_24 = pop[year == 2024],
    gdp_pc_24 = gdp_real2017_percapita_usd[year == 2024],
    co2_tot_pc_24 = co2totaleia_percapita_mt[year == 2024],
    irt_2020 = irt_audited_2026[year == 2020],
    .groups = "drop"
  ) %>%
  mutate(
    # Open judgment call check: MO had 2002 DNR report (coded 0 in audit, 1 in B&W)
    cap_state_24_mo1 = ifelse(abb == "MO", 1L, cap_state_24),
    cprg_conflated_legacy_refuser = as.integer(cap_state_24 == 1 & took_cprg_actual == 0)
  )

cat("======================================================================\n")
cat("2A. EXPOSING THE LEGACY-CAP CONFLATION (FL, IA, KY, SD, WY)\n")
cat("======================================================================\n")
print(st50 %>% filter(abb %in% actual_cprg_refusers) %>%
        select(abb, split, ever_preempt, preempt_yr, cap_state_first_yr, cap_state_24,
               cap_incl_cprg_24, took_cprg_actual, pre21_Ideology, pre21_MassEconCon,
               sh_mining_19, pop_24, co2_tot_pc_24), width = 160)

cat("\nALL 27 GAS-PREEMPTING STATES: LEGACY CAP vs ACTUAL EPA CPRG STATUS\n")
print(st50 %>% filter(ever_preempt == 1) %>%
        arrange(took_cprg_actual, cap_state_24, split, abb) %>%
        select(abb, split, preempt_yr, cap_state_first_yr, cap_state_24, cap_incl_cprg_24,
               took_cprg_actual, pre21_Ideology, pre21_MassEconCon, sh_mining_19, pop_24),
      n = 30, width = 160)

# Summary exact binomial & Fisher tests across Discovery 35, Holdout 15, Full 50
eval_arm2 <- function(sub, label) {
  # 1. Original Hunt4 metric: Non-CAP gas-preempting states (cap_state_24 == 0 & ever_preempt == 1)
  nc_pre <- sub %>% filter(cap_state_24 == 0, ever_preempt == 1)
  k1 <- sum(nc_pre$cap_incl_cprg_24 == 1); n1 <- nrow(nc_pre)
  bt1 <- if (n1 > 0) binom.test(k1, n1, p = 0.5)$p.value else NA_real_

  # 1b. Same with MO judgment-call sensitivity (cap_state_24_mo1 == 0 & ever_preempt == 1)
  nc_pre_mo <- sub %>% filter(cap_state_24_mo1 == 0, ever_preempt == 1)
  k1b <- sum(nc_pre_mo$cap_incl_cprg_24 == 1); n1b <- nrow(nc_pre_mo)
  bt1b <- if (n1b > 0) binom.test(k1b, n1b, p = 0.5)$p.value else NA_real_

  # 2. TRUE EPA CPRG metric: ALL gas-preempting states (ever_preempt == 1)
  all_pre <- sub %>% filter(ever_preempt == 1)
  k2 <- sum(all_pre$took_cprg_actual == 1); n2 <- nrow(all_pre)
  bt2 <- if (n2 > 0) binom.test(k2, n2, p = 0.5)$p.value else NA_real_

  # 3. TRUE EPA CPRG metric: ALL Unified-Rep (+NE) states
  all_rep <- sub %>% filter(pre21_UnifiedRep_inclNE == 1)
  k3 <- sum(all_rep$took_cprg_actual == 1); n3 <- nrow(all_rep)
  bt3 <- if (n3 > 0) binom.test(k3, n3, p = 0.5)$p.value else NA_real_

  # 4. Non-preempting states TRUE EPA CPRG uptake + Fisher's exact test (Preempt vs Non-Preempt)
  non_pre <- sub %>% filter(ever_preempt == 0)
  k4 <- sum(non_pre$took_cprg_actual == 1); n4 <- nrow(non_pre)
  mat_f <- matrix(c(k2, n2 - k2, k4, n4 - k4), nrow = 2, byrow = TRUE)
  ft_p <- fisher.test(mat_f)$p.value

  # 5. Among gas-preempting states WITH legacy pre-2011 CAP (cap_state_24 == 1 & ever_preempt == 1), how many actually took CPRG?
  leg_pre <- sub %>% filter(cap_state_24 == 1, ever_preempt == 1)
  k5 <- sum(leg_pre$took_cprg_actual == 1); n5 <- nrow(leg_pre)

  tibble(
    sample = label,
    nonCAP_preempt_k = k1, nonCAP_preempt_n = n1, nonCAP_preempt_pct = round(100 * k1 / n1, 1), p_binom_nonCAP = round(bt1, 5),
    nonCAP_preempt_MO1_k = k1b, nonCAP_preempt_MO1_n = n1b, p_binom_nonCAP_MO1 = round(bt1b, 5),
    legacyCAP_preempt_actual_k = k5, legacyCAP_preempt_actual_n = n5, legacyCAP_actual_pct = round(100 * k5 / n5, 1),
    ALL_preempt_actual_k = k2, ALL_preempt_actual_n = n2, ALL_preempt_actual_pct = round(100 * k2 / n2, 1), p_binom_ALL_preempt = round(bt2, 5),
    nonPreempt_actual_k = k4, nonPreempt_actual_n = n4, nonPreempt_actual_pct = round(100 * k4 / n4, 1),
    p_fisher_preempt_vs_non = round(ft_p, 5),
    ALL_UnifiedRep_actual_k = k3, ALL_UnifiedRep_actual_n = n3, ALL_UnifiedRep_pct = round(100 * k3 / n3, 1), p_binom_Rep = round(bt3, 5)
  )
}

arm2_tbl <- bind_rows(
  eval_arm2(st50 %>% filter(split == "discovery"), "Discovery_35"),
  eval_arm2(st50 %>% filter(split == "holdout"), "Holdout_15"),
  eval_arm2(st50, "Full_50")
)

cat("\n======================================================================\n")
cat("2B. CARROTS-VS-STICKS EXACT TESTS (DISCOVERY 35, HOLDOUT 15, FULL 50)\n")
cat("======================================================================\n")
print(t(arm2_tbl))
write_csv(arm2_tbl, file.path(out_dir, "kill_t5_arm2_cprg_tests.csv"))
write_csv(st50, file.path(out_dir, "kill_t5_arm2_cprg_states50.csv"))

# ==============================================================================
# 2C. PROFILE ALL 5 ACTUAL CPRG REFUSERS (FL, IA, KY, SD, WY) vs 22 PREEMPT-TAKERS
# ==============================================================================
cat("\n======================================================================\n")
cat("2C. ACTUAL CPRG REFUSERS (n=5: FL,IA,KY,SD,WY) vs PREEMPT-TAKERS (n=22)\n")
cat("======================================================================\n")
pre27 <- st50 %>% filter(ever_preempt == 1) %>% mutate(refused = 1L - took_cprg_actual)
prof_vars <- c("pre21_Ideology", "pre21_MassEconCon", "pre21_MassCultCon", "pre21_Polarization",
               "sh_mining_19", "res_gas_19", "PctUrban_2020", "pop_24", "gdp_pc_24",
               "co2_tot_pc_24", "irt_2020", "preempt_yr")
prof_tbl <- lapply(prof_vars, function(v) {
  x1 <- pre27[[v]][pre27$refused == 1]
  x0 <- pre27[[v]][pre27$refused == 0]
  tibble(
    var = v,
    mean_refuse5 = round(mean(x1, na.rm = TRUE), 3),
    med_refuse5 = round(median(x1, na.rm = TRUE), 3),
    mean_take22 = round(mean(x0, na.rm = TRUE), 3),
    med_take22 = round(median(x0, na.rm = TRUE), 3),
    p_wilcox = round(suppressWarnings(wilcox.test(x1, x0)$p.value), 4),
    p_welch = round(suppressWarnings(t.test(x1, x0)$p.value), 4)
  )
}) %>% bind_rows()
print(prof_tbl %>% arrange(p_wilcox), n = 20, width = 140)
write_csv(prof_tbl, file.path(out_dir, "kill_t5_arm2_refusers5_vs_takers22.csv"))

cat("\nDONE kill_t5_02_arm2_carrots_sticks.R\n")
