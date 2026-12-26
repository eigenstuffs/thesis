#!/usr/bin/env Rscript
# Kill Test 6:
#   1. Formal Discovery 33 vs Holdout 15 Replication-Failure Test (Wald test of beta_D33 == beta_H15)
#   2. Exact cluster-robust joint Wald pre-trend p-values (k = -5..-2) for sunab
#   3. Stock vs Flow Utility Solar TWFE (solargen_pct level vs annual d_solargen_pct flow)
#   4. Holdout 15 Transport CO2 dropping NY check + Gas-price / Coal-to-Gas check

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
  select(abb, NREL_Wind_MeanCF, ln_wind_cap, NREL_Solar_MeanCF, ln_solar_cap, Base_CoalGen_Share) %>%
  mutate(
    z_wind_cf = as.numeric(scale(NREL_Wind_MeanCF)),
    z_ln_windcap = as.numeric(scale(ln_wind_cap)),
    z_solar_cf = as.numeric(scale(NREL_Solar_MeanCF)),
    z_ln_solcap = as.numeric(scale(ln_solar_cap)),
    z_base_coal = as.numeric(scale(Base_CoalGen_Share))
  ) %>% select(abb, starts_with("z_"))

c48 <- panel %>% left_join(st_z48, by = "abb") %>% filter(!is.na(z_wind_cf)) %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    d_solar_pct = solargen_pct - dplyr::lag(solargen_pct, 1),
    d_wind_pct  = windgen_pct  - dplyr::lag(windgen_pct, 1),
    d_dg_pct    = solar_dist_share_tot_elec - dplyr::lag(solar_dist_share_tot_elec, 1),
    d_coal_pct  = coalgen_pct  - dplyr::lag(coalgen_pct, 1)
  ) %>%
  ungroup()

# 1. FORMAL D33 vs H15 HETEROGENEITY TEST (Exact 2-sample Welch/Wald z-test using independent cluster SEs)
cat("=== 1. FORMAL DISCOVERY 33 vs HOLDOUT 15 REPLICATION DIFFERENCE TEST (2021-2025, BaseCoal+Geo) ===\n")
rec <- read_csv(file.path(out_dir, "kill_t1_02_reconciliation_splits.csv"), show_col_types = FALSE)
d_vs_h <- rec %>%
  filter(spec == "3_Plus_BaseCoal_Geo", era_lbl == "2021-2025",
         sample %in% c("Discovery_33_CONUS", "Holdout_15_CONUS")) %>%
  select(outcome, sample, est, se, pval) %>%
  pivot_wider(names_from = sample, values_from = c(est, se, pval)) %>%
  mutate(
    diff_H15_minus_D33 = round(est_Holdout_15_CONUS - est_Discovery_33_CONUS, 4),
    se_diff = round(sqrt(se_Holdout_15_CONUS^2 + se_Discovery_33_CONUS^2), 4),
    z_diff = round(diff_H15_minus_D33 / se_diff, 3),
    p_diff = round(2 * pnorm(-abs(z_diff)), 4),
    est_D33 = round(est_Discovery_33_CONUS, 4),
    p_D33 = round(pval_Discovery_33_CONUS, 4),
    est_H15 = round(est_Holdout_15_CONUS, 4),
    p_H15 = round(pval_Holdout_15_CONUS, 4)
  ) %>%
  select(outcome, est_D33, p_D33, est_H15, p_H15, diff_H15_minus_D33, se_diff, z_diff, p_diff)
write_csv(d_vs_h, file.path(out_dir, "kill_t1_06_d33_vs_h15_test.csv"))
print(d_vs_h, width = 200)

# 2. EXACT JOINT PRE-TREND WALD p-VALUES (k = -5..-2) FOR SUNAB (CONUS 48)
cat("\n=== 2. EXACT JOINT PRE-TREND WALD F-TESTS (k = -5..-2) FOR SUNAB (CONUS 48) ===\n")
rps_adopt <- panel %>%
  group_by(abb) %>%
  summarise(
    first_aud  = ifelse(any(x_rps_binding_audited > 0, na.rm = TRUE), min(year[x_rps_binding_audited > 0], na.rm = TRUE), 10000L),
    first_lbnl = ifelse(any(lbnl_rps_effective_target_pct > 0, na.rm = TRUE), min(year[lbnl_rps_effective_target_pct > 0], na.rm = TRUE), 10000L),
    .groups = "drop"
  )
c48_es <- c48 %>% left_join(rps_adopt, by = "abb")

es_outcomes <- c("coalgen_pct", "co2_elec_intensity_mt_per_mwh", "ln_co2_elec_pc",
                 "solargen_pct", "windgen_pct", "solar_dist_share_tot_elec", "ln_co2_trans_pc")

wald_rows <- list()
for (treat_def in c("first_aud", "first_lbnl")) {
  df_t <- c48_es %>% filter(.data[[treat_def]] > 1998) %>% mutate(cohort = .data[[treat_def]])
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
      # Use summary(m)$cov.scaled & coeftable (already aggregated by period for sunab!)
      ms <- summary(m)
      b_p <- ms$coeftable[, 1]
      V_p <- ms$cov.scaled
      pre_nm <- intersect(paste0("year::", c(-5, -4, -3, -2)), names(b_p))
      w_res <- tryCatch({
        bp <- b_p[pre_nm]
        Vp <- V_p[pre_nm, pre_nm, drop = FALSE]
        k_df <- length(pre_nm)
        F_st <- as.numeric(t(bp) %*% solve(Vp, bp)) / k_df
        G_cl <- n_distinct(sub$abb)
        c(F = F_st, p = pf(F_st, df1 = k_df, df2 = G_cl - 1, lower.tail = FALSE))
      }, error = function(e) c(F = NA_real_, p = NA_real_))

      ct_att <- as.data.frame(coeftable(summary(m, agg = "att"))) %>%
        rownames_to_column("term") %>% filter(term == "ATT")

      wald_rows[[length(wald_rows) + 1]] <- tibble(
        treat_def = treat_def, outcome = ycol, spec = cond,
        att_est = round(ct_att$Estimate, 4), att_se = round(ct_att$`Std. Error`, 4),
        att_p = round(ct_att$`Pr(>|t|)`, 4),
        pre_F = round(w_res["F"], 3), pre_wald_p = round(w_res["p"], 4)
      )
    }
  }
}
wald_df <- bind_rows(wald_rows)
write_csv(wald_df, file.path(out_dir, "kill_t1_06_sunab_pretrend_wald.csv"))
print(wald_df, n = 30, width = 200)

# 3. FLOW vs STOCK UTILITY SOLAR & WIND & DG SOLAR IN TWFE (CONUS 48)
cat("\n=== 3. STOCK vs ANNUAL FLOW TWFE (CONUS 48, BaseCoal+Geo | abb + year) ===\n")
flow_rows <- list()
for (dv in c("solargen_pct", "d_solar_pct", "windgen_pct", "d_wind_pct", "solar_dist_share_tot_elec", "d_dg_pct", "coalgen_pct", "d_coal_pct")) {
  sub <- c48 %>% filter(!is.na(.data[[dv]]), !is.na(irt_audited_2026))
  m <- feols(as.formula(paste0(
    dv, " ~ i(era, irt_audited_2026) + i(era, z_base_coal, ref='1998-2008') + ",
    "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
    "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') | abb + year"
  )), data = sub, cluster = ~abb, notes = FALSE)
  ct <- as.data.frame(coeftable(m)) %>% rownames_to_column("term") %>% as_tibble() %>%
    filter(grepl("irt_audited_2026", term)) %>%
    mutate(outcome = dv, era_lbl = str_extract(term, "\\d{4}-\\d{4}"),
           cell = sprintf("%+.3f (%.3f)%s", Estimate, `Std. Error`,
                          ifelse(`Pr(>|t|)` < 0.01, "***", ifelse(`Pr(>|t|)` < 0.05, "**", ifelse(`Pr(>|t|)` < 0.10, "*", "")))))
  flow_rows[[length(flow_rows) + 1]] <- ct
}
flow_df <- bind_rows(flow_rows)
write_csv(flow_df, file.path(out_dir, "kill_t1_06_stock_vs_flow_twfe.csv"))
print(flow_df %>% select(outcome, era_lbl, cell) %>% pivot_wider(names_from = era_lbl, values_from = cell), width = 200)

# 4. HOLDOUT 15 TRANSPORT CO2 DROPPING NY CHECK
cat("\n=== 4. HOLDOUT 15 TRANSPORT CO2: FULL H15 vs DROP NY ===\n")
h15_tr <- c48 %>% filter(split == "holdout", year <= 2024)
for (dr in c("NONE", "NY", "NY+TX")) {
  sub <- if (dr == "NONE") h15_tr else if (dr == "NY") h15_tr %>% filter(abb != "NY") else h15_tr %>% filter(!(abb %in% c("NY", "TX")))
  m1 <- feols(ln_co2_trans_pc ~ i(era, irt_audited_2026) | abb + year, data = sub, cluster = ~abb, notes = FALSE)
  m2 <- feols(ln_co2_trans_pc ~ i(era, irt_audited_2026) + i(era, z_base_coal, ref='1998-2008') +
                i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') +
                i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') | abb + year,
              data = sub, cluster = ~abb, notes = FALSE)
  c1 <- coeftable(m1)["era::2021-2025:irt_audited_2026", ]
  c2 <- coeftable(m2)["era::2021-2025:irt_audited_2026", ]
  cat(sprintf("  H15 Drop %-5s | Uncond = %+.3f (%.3f, p=%.3f) | BaseCoal+Geo = %+.3f (%.3f, p=%.3f)\n",
              dr, c1[1], c1[2], c1[4], c2[1], c2[2], c2[4]))
}

cat("\nScript 6 completed cleanly.\n")
