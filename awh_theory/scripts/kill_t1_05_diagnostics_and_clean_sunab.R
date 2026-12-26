#!/usr/bin/env Rscript
# Kill Test 5: Forensic Autopsy & Clean Diagnostics
#   1. Clean formatted summary of all 11 alternative policy codings (incl. open_judgment_calls.csv)
#   2. Clean sunab (ATT only + exact cluster-robust joint Wald pre-trend p-value k=-5..-2)
#      for both x_rps_binding_audited and lbnl_rps_effective_target_pct
#   3. Forensic autopsy of Holdout 15 (why coal/intensity/elec-CO2/trans-CO2 failed in H15)
#   4. LBNL Macro Capacity Additions (2000-2025) WITH and WITHOUT Texas (ERCOT)
#   5. Two-Club Policy Bifurcation check across Discovery 35, Holdout 15, and Full 50
#   6. Exact Dollar/Percent Ratepayer Burden Accounting (RPS compliance cost vs total real price change)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(tibble)
  library(fixest)
})

ws_dir  <- getwd()
out_dir <- file.path(ws_dir, "awh_theory", "outputs")
raw_panel <- readRDS(file.path(ws_dir, "awh_theory", "data", "theory_panel_1998_2026.rds"))
lbnl_raw  <- read_csv(file.path(ws_dir, "bw_audit", "data_clean", "lbnl_capacity_additions_2000_2025.csv"), show_col_types = FALSE)

# 1. CLEAN SUMMARY OF ALL 11 ALTERNATIVE POLICY CODINGS (FROM SCRIPT 2 OUTPUT)
cat("=== 1. ALL 11 ALTERNATIVE POLICY CODINGS (FULL 48 CONUS, 2021-2025, BaseCoal+Geo) ===\n")
alt_df <- read_csv(file.path(out_dir, "kill_t1_02_alt_policy_codings.csv"), show_col_types = FALSE)
print(alt_df %>%
        filter(sample == "Full_48_CONUS", spec == "BaseCoal_Geo", era_lbl == "2021-2025") %>%
        mutate(cell = sprintf("%+.3f (%.3f)%s", est, se, ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))))) %>%
        select(policy, outcome, cell) %>%
        pivot_wider(names_from = outcome, values_from = cell),
      n = 15, width = 240)

cat("\n=== 1B. ALL 11 ALTERNATIVE POLICY CODINGS (HOLDOUT 15 CONUS, 2021-2025, BaseCoal+Geo) ===\n")
print(alt_df %>%
        filter(sample == "Holdout_15_CONUS", spec == "BaseCoal_Geo", era_lbl == "2021-2025") %>%
        mutate(cell = sprintf("%+.3f (%.3f)%s", est, se, ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))))) %>%
        select(policy, outcome, cell) %>%
        pivot_wider(names_from = outcome, values_from = cell),
      n = 15, width = 240)

# 2. CLEAN SUNAB + EXACT JOINT PRE-TREND WALD TEST (k = -5..-2)
cat("\n=== 2. CLEAN SUNAB (CONUS 48 EX-ALWAYS-TREATED) WITH EXACT JOINT PRE-TREND WALD p ===\n")
panel <- raw_panel %>%
  filter(year >= 1998 & year <= 2025, split != "dc_special") %>%
  mutate(
    ln_wind_cap  = log1p(NREL_Wind_CapMW),
    ln_solar_cap = log1p(NREL_Solar_CapMW),
    era = factor(case_when(
      year <= 2008 ~ "1998-2008", year <= 2014 ~ "2009-2014",
      year <= 2020 ~ "2015-2020", TRUE ~ "2021-2025"
    ), levels = c("1998-2008", "2009-2014", "2015-2020", "2021-2025"))
  )

st_z48 <- panel %>% filter(year == 2020) %>%
  select(abb, NREL_Wind_MeanCF, ln_wind_cap, NREL_Solar_MeanCF, ln_solar_cap, Base_CoalGen_Share, Base_Ideology, pre21_Ideology) %>%
  mutate(
    z_wind_cf = as.numeric(scale(NREL_Wind_MeanCF)),
    z_ln_windcap = as.numeric(scale(ln_wind_cap)),
    z_solar_cf = as.numeric(scale(NREL_Solar_MeanCF)),
    z_ln_solcap = as.numeric(scale(ln_solar_cap)),
    z_base_coal = as.numeric(scale(Base_CoalGen_Share)),
    z_base_ideo = as.numeric(scale(Base_Ideology)),
    z_pre21_ideo = as.numeric(scale(pre21_Ideology))
  ) %>% select(abb, starts_with("z_"))

panel <- panel %>% left_join(st_z48, by = "abb")

rps_adopt <- panel %>%
  group_by(abb) %>%
  summarise(
    first_aud  = ifelse(any(x_rps_binding_audited > 0, na.rm = TRUE), min(year[x_rps_binding_audited > 0], na.rm = TRUE), 10000L),
    first_lbnl = ifelse(any(lbnl_rps_effective_target_pct > 0, na.rm = TRUE), min(year[lbnl_rps_effective_target_pct > 0], na.rm = TRUE), 10000L),
    .groups = "drop"
  )

c48 <- panel %>% filter(!is.na(z_wind_cf)) %>% left_join(rps_adopt, by = "abb")

es_outcomes <- c("coalgen_pct", "co2_elec_intensity_mt_per_mwh", "ln_co2_elec_pc",
                 "solargen_pct", "windgen_pct", "solar_dist_share_tot_elec", "ln_co2_trans_pc")

sunab_clean_rows <- list()
for (treat_def in c("first_aud", "first_lbnl")) {
  df_t <- c48 %>% filter(.data[[treat_def]] > 1998) %>% mutate(cohort = .data[[treat_def]])
  if (treat_def == "first_lbnl") df_t <- df_t %>% filter(year >= 2000)

  for (ycol in es_outcomes) {
    sub <- df_t %>% filter(!is.na(.data[[ycol]]))
    for (cond in c("Unconditional", "Plus_BaseCoal_Geo_x_Era")) {
      fml <- if (cond == "Unconditional") {
        as.formula(paste0(ycol, " ~ sunab(cohort, year, ref.p = -1) | abb + year"))
      } else {
        as.formula(paste0(
          ycol, " ~ sunab(cohort, year, ref.p = -1) + i(era, z_base_coal, ref='1998-2008') + ",
          "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
          "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') | abb + year"
        ))
      }
      m <- feols(fml, data = sub, cluster = ~abb, notes = FALSE)

      # Exact cluster-robust Wald test on pre-trends k in -5:-2
      b_all <- coef(m); V_all <- vcov(m)
      pre_nm <- intersect(paste0("year::", c(-5, -4, -3, -2)), names(b_all))
      pre_wald_p <- tryCatch({
        b_p <- b_all[pre_nm]
        V_p <- V_all[pre_nm, pre_nm, drop = FALSE]
        k_df <- length(pre_nm)
        F_stat <- as.numeric(t(b_p) %*% solve(V_p, b_p)) / k_df
        G_cl <- n_distinct(sub$abb)
        pf(F_stat, df1 = k_df, df2 = G_cl - 1, lower.tail = FALSE)
      }, error = function(e) NA_real_)

      # Exact ATT row ONLY
      ct_att <- as.data.frame(coeftable(summary(m, agg = "att"))) %>%
        rownames_to_column("term") %>% as_tibble() %>%
        filter(term == "ATT")
      ct_dyn <- as.data.frame(coeftable(m)) %>%
        rownames_to_column("term") %>% as_tibble() %>%
        filter(term %in% paste0("year::", c(-5, -3, 0, 4, 8, 12, 15)))

      get_h <- function(df_x, trm) {
        r <- df_x %>% filter(term == trm)
        if (nrow(r) == 0) return(NA_character_)
        sprintf("%+.3f (%.3f)%s", r$Estimate, r$`Std. Error`,
                ifelse(r$`Pr(>|t|)` < 0.01, "***", ifelse(r$`Pr(>|t|)` < 0.05, "**", ifelse(r$`Pr(>|t|)` < 0.10, "*", ""))))
      }

      sunab_clean_rows[[length(sunab_clean_rows) + 1]] <- tibble(
        treat_def = treat_def, outcome = ycol, spec = cond,
        n_states = n_distinct(sub$abb),
        n_treated = n_distinct(sub$abb[sub$cohort < 10000]),
        pre_wald_p = round(pre_wald_p, 4),
        att_est = round(ct_att$Estimate, 4),
        att_se  = round(ct_att$`Std. Error`, 4),
        att_p   = round(ct_att$`Pr(>|t|)`, 4),
        h_m5 = get_h(ct_dyn, "year::-5"),
        h_m3 = get_h(ct_dyn, "year::-3"),
        h_4  = get_h(ct_dyn, "year::4"),
        h_8  = get_h(ct_dyn, "year::8"),
        h_12 = get_h(ct_dyn, "year::12"),
        h_15 = get_h(ct_dyn, "year::15")
      )
    }
  }
}
sunab_clean <- bind_rows(sunab_clean_rows)
write_csv(sunab_clean, file.path(out_dir, "kill_t1_05_sunab_clean.csv"))
print(sunab_clean %>% filter(treat_def == "first_aud") %>%
        select(outcome, spec, pre_wald_p, att_est, att_se, att_p, h_m5, h_4, h_8, h_12, h_15),
      n = 20, width = 230)

# 3. FORENSIC AUTOPSY OF HOLDOUT 15 (2005 -> 2024/2025 STATE-BY-STATE!)
cat("\n=== 3. HOLDOUT 15 STATE-BY-STATE FORENSIC AUTOPSY ===\n")
h15_autopsy <- panel %>%
  filter(split == "holdout", year == 2005) %>%
  select(abb, irt05 = irt_audited_2026, coal05 = coalgen_pct, int05 = co2_elec_intensity_mt_per_mwh,
         lnelec05 = ln_co2_elec_pc, lntrans05 = ln_co2_trans_pc, solar05 = solargen_pct, dg05 = solar_dist_share_tot_elec) %>%
  left_join(panel %>% filter(split == "holdout", year == 2024) %>%
              select(abb, lntrans24 = ln_co2_trans_pc, dg24 = solar_dist_share_tot_elec, lnnonelec24 = ln_co2_nonelec_pc), by = "abb") %>%
  left_join(panel %>% filter(split == "holdout", year == 2005) %>%
              select(abb, lnnonelec05 = ln_co2_nonelec_pc), by = "abb") %>%
  left_join(panel %>% filter(split == "holdout", year == 2025) %>%
              select(abb, irt25 = irt_audited_2026, coal25 = coalgen_pct, int25 = co2_elec_intensity_mt_per_mwh,
                     lnelec25 = ln_co2_elec_pc, solar25 = solargen_pct, wind25 = windgen_pct,
                     Base_CoalGen_Share, pre21_Ideology, NREL_Solar_MeanCF), by = "abb") %>%
  mutate(
    d_irt = round(irt25 - irt05, 2),
    d_coal = round(coal25 - coal05, 1),
    d_int = round(int25 - int05, 3),
    d_lnelec = round(lnelec25 - lnelec05, 3),
    d_lntrans = round(lntrans24 - lntrans05, 3),
    d_lnnonelec = round(lnnonelec24 - lnnonelec05, 3),
    d_solar = round(solar25 - solar05, 1),
    d_dg = round(dg24 - dg05, 2),
    Base_Coal = round(Base_CoalGen_Share, 1),
    irt25 = round(irt25, 2),
    coal05 = round(coal05, 1),
    coal25 = round(coal25, 1)
  ) %>%
  arrange(desc(irt25))
write_csv(h15_autopsy, file.path(out_dir, "kill_t1_05_holdout15_autopsy.csv"))
print(h15_autopsy %>% select(abb, irt25, d_irt, Base_Coal, coal05, coal25, d_coal, d_int, d_lnelec, d_lntrans, d_solar, d_dg),
      n = 15, width = 200)

# 4. LBNL MACRO CAPACITY ADDITIONS (2000-2025): ALL US vs EXCLUDING TEXAS!
cat("\n=== 4. LBNL MACRO CAPACITY ADDITIONS: ALL US vs EXCLUDING TEXAS (ERCOT) ===\n")
lbnl <- lbnl_raw %>%
  filter(year_label != "pre-2000") %>%
  mutate(
    year = as.integer(year_label),
    era = factor(case_when(
      year <= 2010 ~ "2000-2010", year <= 2015 ~ "2011-2015",
      year <= 2020 ~ "2016-2020", TRUE ~ "2021-2025"
    ), levels = c("2000-2010", "2011-2015", "2016-2020", "2021-2025")),
    tech_grp = case_when(
      technology == "Wind" ~ "Wind",
      technology == "Utility Scale Solar" ~ "Utility Solar",
      technology == "DG Solar" ~ "DG Solar",
      TRUE ~ "Other"
    )
  )

cat("LBNL regions:", paste(sort(unique(lbnl$region)), collapse = ", "), "\n")
lbnl_comp <- bind_rows(
  lbnl %>% mutate(scope = "All_US"),
  lbnl %>% filter(region != "Texas") %>% mutate(scope = "US_Ex_Texas")
) %>%
  filter(tech_grp %in% c("Wind", "Utility Solar", "DG Solar")) %>%
  group_by(scope, tech_grp, era, rps_status) %>%
  summarise(gw = sum(mw_ac, na.rm = TRUE) / 1000, .groups = "drop") %>%
  pivot_wider(names_from = rps_status, values_from = gw, values_fill = 0) %>%
  mutate(
    total_gw = round(RPS + `Non-RPS`, 2),
    non_rps_gw = round(`Non-RPS`, 2),
    pct_non_rps = round(100 * `Non-RPS` / (RPS + `Non-RPS`), 1)
  )
write_csv(lbnl_comp, file.path(out_dir, "kill_t1_05_lbnl_ex_texas.csv"))
print(lbnl_comp %>% select(tech_grp, era, scope, total_gw, non_rps_gw, pct_non_rps) %>%
        arrange(tech_grp, era, scope), n = 30, width = 180)

# 5. TWO-CLUB POLICY BIFURCATION ACROSS SPLITS (2000, 2010, 2020, 2025)
cat("\n=== 5. TWO-CLUB POLICY BIFURCATION (IRT SD, IQR, BIMODALITY, CORR WITH IDEOLOGY) ===\n")
bif_rows <- list()
for (sn in c("Discovery_35", "Holdout_15", "Full_50")) {
  sub_s <- if (sn == "Discovery_35") panel %>% filter(split == "discovery") else
    if (sn == "Holdout_15") panel %>% filter(split == "holdout") else panel
  for (yr in c(2000, 2005, 2010, 2015, 2020, 2025)) {
    sy <- sub_s %>% filter(year == yr)
    x <- sy$irt_audited_2026
    bif_rows[[length(bif_rows) + 1]] <- tibble(
      sample = sn, year = yr, n = nrow(sy),
      irt_mean = round(mean(x), 3), irt_sd = round(sd(x), 3),
      irt_p90_p10 = round(quantile(x, 0.90) - quantile(x, 0.10), 3),
      r_irt_pre21ideo = round(cor(x, sy$pre21_Ideology), 3),
      r_irt_baseideo  = round(cor(x, sy$Base_Ideology), 3),
      mean_irt_blue = round(mean(x[sy$pre21_Ideology < 0]), 3),
      mean_irt_red  = round(mean(x[sy$pre21_Ideology > 0]), 3),
      blue_minus_red_irt = round(mean(x[sy$pre21_Ideology < 0]) - mean(x[sy$pre21_Ideology > 0]), 3)
    )
  }
}
bif_df <- bind_rows(bif_rows)
write_csv(bif_df, file.path(out_dir, "kill_t1_05_policy_bifurcation.csv"))
print(bif_df %>% filter(year %in% c(2000, 2010, 2020, 2025)), n = 15, width = 200)

# 6. EXACT DOLLAR/PERCENT RATEPAYER ACCOUNTING (2015->2025)
cat("\n=== 6. RATEPAYER BURDEN ACCOUNTING: RPS COMPLIANCE COST vs TOTAL REAL RATE GROWTH (2015->2025) ===\n")
cost50 <- read_csv(file.path(out_dir, "kill_t1_04_rps_cost_by_state50.csv"), show_col_types = FALSE)
# Check change in LBNL RPS cost from 2015 to 2021-2025 vs change in real residential price from 2015 to 2025
rps_c15 <- panel %>% filter(year == 2015) %>% select(abb, rps_cost_2015 = lbnl_rps_cost_pct_bill)
acct <- cost50 %>%
  left_join(rps_c15, by = "abb") %>%
  mutate(
    d_rps_cost_pct = round(mean_cost_pct - rps_cost_2015, 2),
    est_rps_cents_21_25 = round(mean_p_res_21_25 * mean_cost_pct / 100, 2),
    d_p_res_cents = round(p_res_2025 - p_res_2015, 2),
    d_p_res_pct   = pct_p_res_15_25
  ) %>%
  arrange(desc(mean_cost_pct))
write_csv(acct, file.path(out_dir, "kill_t1_05_ratepayer_accounting.csv"))
print(acct %>% select(abb, split, census_region, rps_cost_2015, mean_cost_pct, d_rps_cost_pct,
                      est_rps_cents_21_25, p_res_2015, p_res_2025, d_p_res_cents, d_p_res_pct),
      n = 25, width = 220)

cat("\nTop-6 High-Cost RPS States (MA, NJ, VA, MD, RI, CT) vs Mid/West RPS States (CO, IL, MI, MO, OH, TX, WA, OR):\n")
cat("  Top-6 mean RPS cost 2021-25:", round(mean(acct$mean_cost_pct[1:6]), 2), "% of bill (~",
    round(mean(acct$est_rps_cents_21_25[1:6]), 2), "c/kWh); mean real rate 2015->2025:",
    round(mean(acct$p_res_2015[1:6]), 2), "->", round(mean(acct$p_res_2025[1:6]), 2),
    "c/kWh (", round(mean(acct$d_p_res_cents[1:6]), 2), "c/kWh,", round(mean(acct$d_p_res_pct[1:6]), 1), "%)\n")
low_r <- acct %>% filter(abb %in% c("CO", "IL", "MI", "MO", "OH", "TX", "WA", "OR"))
cat("  Interior/West RPS (N=8) mean RPS cost 2021-25:", round(mean(low_r$mean_cost_pct), 2), "% of bill (~",
    round(mean(low_r$est_rps_cents_21_25), 2), "c/kWh); mean real rate 2015->2025:",
    round(mean(low_r$p_res_2015), 2), "->", round(mean(low_r$p_res_2025), 2),
    "c/kWh (", round(mean(low_r$d_p_res_cents), 2), "c/kWh,", round(mean(low_r$d_p_res_pct), 1), "%)\n")
cat("  Cost Ratio (Top-6 vs Interior/West):", round(mean(acct$mean_cost_pct[1:6]) / mean(low_r$mean_cost_pct), 1), "x!\n")
cat("  Check CA (missing LBNL RPS cost in 2021-25!):", "\n")
print(panel %>% filter(abb == "CA", year %in% c(2015, 2020, 2024, 2025)) %>%
        select(abb, year, electricityprice_res_real2024, lbnl_rps_cost_pct_bill, lbnl_rps_effective_target_pct))

cat("\nScript 5 completed cleanly.\n")
