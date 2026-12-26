#!/usr/bin/env Rscript
# Kill Test 2: Coal-Floor + Geography Reconciliation across Splits, Alternative Policy Codings
# (incl. open_judgment_calls.csv alternatives), Pre-Trends, Lead Placebos, Ideology Confounding,
# and Clean sunab / LP-DiD with Baseline Controls (Full 50 / CONUS 48).
# Strict FE Discipline: ONLY | abb + year, cluster = ~abb. No State[Year], no Region x Year.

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
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

raw_panel <- readRDS(file.path(ws_dir, "awh_theory", "data", "theory_panel_1998_2026.rds"))

panel <- raw_panel %>%
  mutate(
    ln_wind_cap  = log1p(NREL_Wind_CapMW),
    ln_solar_cap = log1p(NREL_Solar_CapMW),
    era = factor(case_when(
      year >= 1998 & year <= 2008 ~ "1998-2008",
      year >= 2009 & year <= 2014 ~ "2009-2014",
      year >= 2015 & year <= 2020 ~ "2015-2020",
      year >= 2021 & year <= 2025 ~ "2021-2025",
      TRUE ~ NA_character_
    ), levels = c("1998-2008", "2009-2014", "2015-2020", "2021-2025")),
    rps_eff_10       = lbnl_rps_effective_target_pct / 10,
    rps_ces_eff_10   = lbnl_rps_plus_ces_effective_pct / 10,
    rps_bind_aud_10  = x_rps_binding_audited / 10,
    rps_full_tier_10 = x_rps_binding_full_tiers / 10,
    rps_bw_raw_10    = x_RPS_targets_bindingonly / 10
  )

# Construct explicit open_judgment_calls.csv alternative RPS series (x_rps_open_judgment_alt)
# Applies EVERY flagged RPS judgment call from bw_audit/logs/open_judgment_calls.csv
panel <- panel %>%
  mutate(
    x_rps_ojc_alt = x_rps_binding_audited,
    # CA 2007-2009: 15.85, 16.85, 17.85
    x_rps_ojc_alt = case_when(
      abb == "CA" & year == 2007 ~ 15.85,
      abb == "CA" & year == 2008 ~ 16.85,
      abb == "CA" & year == 2009 ~ 17.85,
      # CO 2007-2026: LBNL weighted total instead of IOU headline
      abb == "CO" & year >= 2007 & year <= 2026 & !is.na(lbnl_rps_target_pct) ~ lbnl_rps_target_pct,
      # CT 2001-2003: 6.25, 6.5, 6.75
      abb == "CT" & year == 2001 ~ 6.25,
      abb == "CT" & year == 2002 ~ 6.50,
      abb == "CT" & year == 2003 ~ 6.75,
      # KS 2011-2014: sales-converted 7.04, 7.21, 7.43, 7.26
      abb == "KS" & year == 2011 ~ 7.04,
      abb == "KS" & year == 2012 ~ 7.21,
      abb == "KS" & year == 2013 ~ 7.43,
      abb == "KS" & year == 2014 ~ 7.26,
      # MA 2009-2026: include existing-resource tier (LBNL / full tiers)
      abb == "MA" & year >= 2009 & year <= 2026 & !is.na(x_rps_binding_full_tiers) ~ x_rps_binding_full_tiers,
      # NM 2009-2010: LBNL = 6
      abb == "NM" & year %in% c(2009, 2010) ~ 6.0,
      # NY 2006-2016: LBNL covered sales; NY 2025-2026: NA (no legal annual percentage)
      abb == "NY" & year >= 2006 & year <= 2016 & !is.na(lbnl_rps_target_pct) ~ lbnl_rps_target_pct,
      abb == "NY" & year %in% c(2025, 2026) ~ NA_real_,
      # TX 2023: 4.84 (un-prorated LBNL); TX 2025: 0.2 (consistent pro-rating)
      abb == "TX" & year == 2023 ~ 4.84,
      abb == "TX" & year == 2025 ~ 0.20,
      # VA 2021-2026: share of all utility sales (incl. nuclear)
      abb == "VA" & year == 2021 ~ 8.95,
      abb == "VA" & year == 2022 ~ 10.78,
      abb == "VA" & year == 2023 ~ 12.89,
      abb == "VA" & year == 2024 ~ 15.27,
      abb == "VA" & year == 2025 ~ 17.91,
      abb == "VA" & year == 2026 ~ 20.25,
      TRUE ~ x_rps_ojc_alt
    ),
    rps_ojc_alt_10 = x_rps_ojc_alt / 10
  )

# Standardize time-invariant covariates cleanly within each sample when running split regressions,
# AND keep a CONUS-48 global z-score so magnitudes are apples-to-apples across splits!
st_z48 <- panel %>%
  filter(year == 2020, split != "dc_special") %>%
  select(abb, NREL_Wind_MeanCF, ln_wind_cap, NREL_Solar_MeanCF, ln_solar_cap,
         PctUrban_2020, Base_CoalGen_Share, Base_Ideology, pre21_Ideology, EverDeregulated) %>%
  mutate(
    z_wind_cf    = as.numeric(scale(NREL_Wind_MeanCF)),
    z_ln_windcap = as.numeric(scale(ln_wind_cap)),
    z_solar_cf   = as.numeric(scale(NREL_Solar_MeanCF)),
    z_ln_solcap  = as.numeric(scale(ln_solar_cap)),
    z_urban      = as.numeric(scale(PctUrban_2020)),
    z_base_coal  = as.numeric(scale(Base_CoalGen_Share)),
    z_base_ideo  = as.numeric(scale(Base_Ideology)),
    z_pre21_ideo = as.numeric(scale(pre21_Ideology))
  ) %>%
  select(abb, starts_with("z_"))

panel <- panel %>% left_join(st_z48, by = "abb")

# =========================================================================
# PART 1: COAL-FLOOR + GEOGRAPHY RECONCILIATION LADDER ACROSS SPLITS
# Discovery 33 vs Holdout 15 vs Full 48 CONUS (plus Full 50 & Full 51 Uncond)
# =========================================================================
cat("=== PART 1: COAL-FLOOR + GEOGRAPHY RECONCILIATION ACROSS SPLITS ===\n")

p98_25 <- panel %>% filter(year >= 1998 & year <= 2025)

split_defs <- list(
  "Discovery_33_CONUS" = p98_25 %>% filter(split == "discovery", !is.na(z_wind_cf)),
  "Holdout_15_CONUS"   = p98_25 %>% filter(split == "holdout",   !is.na(z_wind_cf)),
  "Full_48_CONUS"      = p98_25 %>% filter(split != "dc_special", !is.na(z_wind_cf)),
  "Full_50_All"        = p98_25 %>% filter(split != "dc_special"),
  "Full_51_InclDC"     = p98_25
)

outcomes_rec <- c("coalgen_pct", "co2_elec_intensity_mt_per_mwh", "ln_co2_elec_pc",
                  "solargen_pct", "windgen_pct", "solar_dist_share_tot_elec",
                  "ln_co2_trans_pc", "ln_co2_nonelec_pc")

rec_rows <- list()
for (sname in names(split_defs)) {
  df_s <- split_defs[[sname]]
  is_conus <- grepl("CONUS", sname)

  for (ycol in outcomes_rec) {
    sub_y <- df_s %>% filter(!is.na(.data[[ycol]]), !is.na(irt_audited_2026))
    specs <- list(
      "1_Unconditional" = paste0(ycol, " ~ i(era, irt_audited_2026) | abb + year")
    )
    if (sname != "Full_51_InclDC") {
      specs[["2_Plus_BaseCoal"]] <- paste0(
        ycol, " ~ i(era, irt_audited_2026) + i(era, z_base_coal, ref='1998-2008') | abb + year"
      )
    }
    if (is_conus) {
      specs[["3_Plus_BaseCoal_Geo"]] <- paste0(
        ycol, " ~ i(era, irt_audited_2026) + i(era, z_base_coal, ref='1998-2008') + ",
        "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
        "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') | abb + year"
      )
      specs[["4_Plus_BaseCoal_Geo_UrbDereg"]] <- paste0(
        ycol, " ~ i(era, irt_audited_2026) + i(era, z_base_coal, ref='1998-2008') + ",
        "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
        "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') + ",
        "i(era, z_urban, ref='1998-2008') + i(era, EverDeregulated, ref='1998-2008') | abb + year"
      )
      specs[["5_Plus_BaseCoal_Geo_BaseIdeo"]] <- paste0(
        ycol, " ~ i(era, irt_audited_2026) + i(era, z_base_coal, ref='1998-2008') + ",
        "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
        "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') + ",
        "i(era, z_base_ideo, ref='1998-2008') | abb + year"
      )
      specs[["6_Plus_BaseCoal_Geo_Pre21Ideo"]] <- paste0(
        ycol, " ~ i(era, irt_audited_2026) + i(era, z_base_coal, ref='1998-2008') + ",
        "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
        "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') + ",
        "i(era, z_pre21_ideo, ref='1998-2008') | abb + year"
      )
    }

    for (sp_nm in names(specs)) {
      m <- feols(as.formula(specs[[sp_nm]]), data = sub_y, cluster = ~abb)
      ct <- as.data.frame(coeftable(m)) %>% rownames_to_column("term") %>% as_tibble() %>%
        filter(grepl("irt_audited_2026", term)) %>%
        rename(est = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`) %>%
        mutate(
          sample = sname, outcome = ycol, spec = sp_nm,
          era_lbl = str_extract(term, "\\d{4}-\\d{4}"),
          n_obs = nobs(m), n_states = n_distinct(sub_y$abb),
          wr2 = round(r2(m, "wr2"), 4)
        )
      rec_rows[[length(rec_rows) + 1]] <- ct
    }
  }
}
rec_df <- bind_rows(rec_rows)
write_csv(rec_df, file.path(out_dir, "kill_t1_02_reconciliation_splits.csv"))

cat("\n--- 2021-2025 IRT COEFFICIENT ACROSS SPLITS & CONTROL LADDER ---\n")
print(rec_df %>%
        filter(era_lbl == "2021-2025", sample %in% c("Discovery_33_CONUS", "Holdout_15_CONUS", "Full_48_CONUS", "Full_51_InclDC")) %>%
        mutate(cell = sprintf("%+.3f (%.3f)%s", est, se, ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))))) %>%
        select(outcome, spec, sample, cell) %>%
        pivot_wider(names_from = sample, values_from = cell) %>%
        arrange(outcome, spec), n = 50, width = 220)

# =========================================================================
# PART 2: ALTERNATIVE POLICY CODINGS + OPEN JUDGMENT CALLS STRESS TEST
# Full 48 CONUS & Holdout 15 CONUS (Unconditional vs BaseCoal + Geo)
# =========================================================================
cat("\n=== PART 2: ALTERNATIVE POLICY CODINGS & OPEN JUDGMENT CALLS (FULL 48 CONUS) ===\n")

pol_list <- list(
  "irt_audited_2026"       = list(var = "irt_audited_2026", yrs = 1998:2025),
  "irt_audited_2026_lag1"  = list(var = "irt_audited_2026_lag1", yrs = 1999:2025),
  "rps_eff_10_lbnl"        = list(var = "rps_eff_10", yrs = 2000:2025),
  "rps_ces_eff_10_lbnl"    = list(var = "rps_ces_eff_10", yrs = 2000:2025),
  "rps_bind_aud_10"        = list(var = "rps_bind_aud_10", yrs = 1998:2025),
  "rps_ojc_alt_10"         = list(var = "rps_ojc_alt_10", yrs = 1998:2025),
  "rps_full_tier_10"       = list(var = "rps_full_tier_10", yrs = 1998:2025),
  "rps_bw_raw_10"          = list(var = "rps_bw_raw_10", yrs = 1998:2025),
  "policy_zscore_binding"  = list(var = "policy_zscore_binding", yrs = 1998:2025),
  "policy_count_elec_bind" = list(var = "policy_count_elec_binding", yrs = 1998:2025),
  "policy_count_binding"   = list(var = "policy_count_binding", yrs = 1998:2025)
)

alt_rows <- list()
for (sname in c("Full_48_CONUS", "Holdout_15_CONUS")) {
  df_s <- split_defs[[sname]]
  for (pname in names(pol_list)) {
    pvar <- pol_list[[pname]]$var
    pyrs <- pol_list[[pname]]$yrs
    for (ycol in c("coalgen_pct", "co2_elec_intensity_mt_per_mwh", "ln_co2_elec_pc",
                   "solargen_pct", "windgen_pct", "solar_dist_share_tot_elec", "ln_co2_trans_pc")) {
      sub <- df_s %>% filter(year %in% pyrs, !is.na(.data[[ycol]]), !is.na(.data[[pvar]]))
      if (nrow(sub) < 50) next
      ref_era <- as.character(sort(unique(sub$era))[1])
      for (cond in c("Unconditional", "BaseCoal_Geo")) {
        fml <- if (cond == "Unconditional") {
          as.formula(paste0(ycol, " ~ i(era, ", pvar, ") | abb + year"))
        } else {
          as.formula(paste0(
            ycol, " ~ i(era, ", pvar, ") + i(era, z_base_coal, ref='", ref_era, "') + ",
            "i(era, z_wind_cf, ref='", ref_era, "') + i(era, z_ln_windcap, ref='", ref_era, "') + ",
            "i(era, z_solar_cf, ref='", ref_era, "') + i(era, z_ln_solcap, ref='", ref_era, "') | abb + year"
          ))
        }
        m <- feols(fml, data = sub, cluster = ~abb)
        ct <- as.data.frame(coeftable(m)) %>% rownames_to_column("term") %>% as_tibble() %>%
          filter(grepl(pvar, term, fixed = TRUE)) %>%
          rename(est = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`) %>%
          mutate(sample = sname, policy = pname, outcome = ycol, spec = cond,
                 era_lbl = str_extract(term, "\\d{4}-\\d{4}"), n_obs = nobs(m))
        alt_rows[[length(alt_rows) + 1]] <- ct
      }
    }
  }
}
alt_df <- bind_rows(alt_rows)
write_csv(alt_df, file.path(out_dir, "kill_t1_02_alt_policy_codings.csv"))

print(alt_df %>%
        filter(sample == "Full_48_CONUS", spec == "BaseCoal_Geo", era_lbl == "2021-2025") %>%
        mutate(cell = sprintf("%+.3f (%.3f)%s", est, se, ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))))) %>%
        select(policy, outcome, cell) %>%
        pivot_wider(names_from = outcome, values_from = cell),
      n = 15, width = 220)

# =========================================================================
# PART 3: PRE-TREND & LEAD PLACEBO ATTACKS (CONUS 48)
# Test 3A: Future Lead Placebo in Conditional TWFE (does lead(IRT, 3) or lead(IRT, 5)
#          predict outcomes conditional on current IRT + BaseCoal x Era + Geo x Era?)
# Test 3B: Pre-Period Placebo (1998-2008 ONLY): Does future 2020/2025 IRT predict
#          outcome shifts from 1998-2003 -> 2004-2008 conditional on BaseCoal + Geo?
# Test 3C: Year-by-year dynamic slope of fixed 2015 IRT (ref = 2005) conditional on
#          i(year, z_base_coal) + i(year, Geo) to see exact pre-trend vs post-trend!
# =========================================================================
cat("\n=== PART 3: LEAD PLACEBOS & PRE-TREND ATTACKS (CONUS 48) ===\n")

c48 <- split_defs[["Full_48_CONUS"]] %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    irt_lead3 = dplyr::lead(irt_audited_2026, 3),
    irt_lead5 = dplyr::lead(irt_audited_2026, 5),
    rps_lead3 = dplyr::lead(rps_eff_10, 3),
    rps_lead5 = dplyr::lead(rps_eff_10, 5)
  ) %>%
  ungroup() %>%
  left_join(
    panel %>% filter(year == 2020) %>% select(abb, irt_2020 = irt_audited_2026),
    by = "abb"
  ) %>%
  left_join(
    panel %>% filter(year == 2025) %>% select(abb, irt_2025 = irt_audited_2026),
    by = "abb"
  )

lead_rows <- list()
for (ycol in c("coalgen_pct", "co2_elec_intensity_mt_per_mwh", "ln_co2_elec_pc",
               "solargen_pct", "windgen_pct", "solar_dist_share_tot_elec",
               "ln_co2_trans_pc", "ln_co2_nonelec_pc")) {
  # 3A-1: Contemporaneous + Lead3 (pooled 1998-2022) conditional on BaseCoal x Era + Geo x Era
  sub3 <- c48 %>% filter(!is.na(.data[[ycol]]), !is.na(irt_audited_2026), !is.na(irt_lead3))
  m_l3 <- feols(as.formula(paste0(
    ycol, " ~ irt_audited_2026 + irt_lead3 + i(era, z_base_coal, ref='1998-2008') + ",
    "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
    "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') | abb + year"
  )), data = sub3, cluster = ~abb)

  # 3A-2: Contemporaneous + Lead5 (pooled 1998-2020) conditional on BaseCoal x Era + Geo x Era
  sub5 <- c48 %>% filter(!is.na(.data[[ycol]]), !is.na(irt_audited_2026), !is.na(irt_lead5))
  m_l5 <- feols(as.formula(paste0(
    ycol, " ~ irt_audited_2026 + irt_lead5 + i(era, z_base_coal, ref='1998-2008') + ",
    "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
    "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') | abb + year"
  )), data = sub5, cluster = ~abb)

  # 3B: Pre-period (1998-2008) placebo: does future 2025 IRT predict 2004-2008 vs 1998-2003 shift
  # conditional on BaseCoal & Geo?
  sub_pre <- c48 %>% filter(year >= 1998 & year <= 2008, !is.na(.data[[ycol]])) %>%
    mutate(post04 = as.integer(year >= 2004))
  m_pre <- feols(as.formula(paste0(
    ycol, " ~ post04:irt_2025 + post04:z_base_coal + post04:z_wind_cf + post04:z_ln_windcap + ",
    "post04:z_solar_cf + post04:z_ln_solcap | abb + year"
  )), data = sub_pre, cluster = ~abb)

  # 3B-2: Pre-period linear time trend (year - 1998) x irt_2025 in 1998-2008 conditional on BaseCoal & Geo
  sub_pre <- sub_pre %>% mutate(t_idx = (year - 1998) / 10)
  m_pre_tr <- feols(as.formula(paste0(
    ycol, " ~ t_idx:irt_2025 + t_idx:z_base_coal + t_idx:z_wind_cf + t_idx:z_ln_windcap + ",
    "t_idx:z_solar_cf + t_idx:z_ln_solcap | abb + year"
  )), data = sub_pre, cluster = ~abb)

  for (info in list(
    list(m = m_l3, nm = "Lead3_Pooled", keep = c("irt_audited_2026", "irt_lead3")),
    list(m = m_l5, nm = "Lead5_Pooled", keep = c("irt_audited_2026", "irt_lead5")),
    list(m = m_pre, nm = "Pre1998_2008_Post04_x_IRT2025", keep = c("post04:irt_2025")),
    list(m = m_pre_tr, nm = "Pre1998_2008_DecadeTrend_x_IRT2025", keep = c("t_idx:irt_2025"))
  )) {
    ct <- as.data.frame(coeftable(info$m)) %>% rownames_to_column("term") %>% as_tibble() %>%
      filter(term %in% info$keep) %>%
      rename(est = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`) %>%
      mutate(outcome = ycol, test = info$nm, n_obs = nobs(info$m))
    lead_rows[[length(lead_rows) + 1]] <- ct
  }
}
lead_df <- bind_rows(lead_rows)
write_csv(lead_df, file.path(out_dir, "kill_t1_02_pretrends_and_leads.csv"))

print(lead_df %>%
        mutate(cell = sprintf("%+.3f (%.3f)%s [p=%.3f]", est, se,
                              ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))), pval)) %>%
        select(outcome, test, term, cell),
      n = 60, width = 200)

# =========================================================================
# PART 4: CLEAN sunab & LP-DiD FOR BINDING RPS ADOPTION (FULL 50 & CONUS 48)
# BOTH Unconditional AND Conditional on BaseCoal + NREL Geo!
# =========================================================================
cat("\n=== PART 4: CLEAN sunab & LP-DiD FOR BINDING RPS ADOPTION (FULL 50 & CONUS 48) ===\n")

rps_adopt50 <- p98_25 %>%
  filter(split != "dc_special") %>%
  group_by(abb) %>%
  summarise(
    first_rps_aud  = ifelse(any(x_rps_binding_audited > 0, na.rm = TRUE), min(year[x_rps_binding_audited > 0], na.rm = TRUE), 10000L),
    first_rps_lbnl = ifelse(any(lbnl_rps_effective_target_pct > 0, na.rm = TRUE), min(year[lbnl_rps_effective_target_pct > 0], na.rm = TRUE), 10000L),
    .groups = "drop"
  )

cat("Always-treated (first_rps_aud <= 1998):", paste(rps_adopt50$abb[rps_adopt50$first_rps_aud <= 1998], collapse = ", "), "\n")
cat("Staggered treated (1999-2025):", sum(rps_adopt50$first_rps_aud > 1998 & rps_adopt50$first_rps_aud < 10000), "\n")
cat("Never-treated:", sum(rps_adopt50$first_rps_aud == 10000), "\n")

p_es48 <- p98_25 %>%
  filter(split != "dc_special", !is.na(z_wind_cf)) %>%
  left_join(rps_adopt50, by = "abb") %>%
  filter(first_rps_aud > 1998) %>%
  mutate(cohort = first_rps_aud)

es_outcomes <- c("coalgen_pct", "co2_elec_intensity_mt_per_mwh", "ln_co2_elec_pc",
                 "solargen_pct", "windgen_pct", "solar_dist_share_tot_elec", "ln_co2_trans_pc")

sunab_rows <- list()
for (ycol in es_outcomes) {
  sub <- p_es48 %>% filter(!is.na(.data[[ycol]]))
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
    m <- feols(fml, data = sub, cluster = ~abb)

    # Joint Wald F-test of pre-trends k in -5:-2
    pre_terms <- grep("^year::-(5|4|3|2)$", names(coef(m)), value = TRUE)
    pre_p <- tryCatch(wald(m, keep = "^year::-(5|4|3|2)$")$p, error = function(e) NA_real_)

    att_all <- summary(m, agg = "att")
    ct_att <- as.data.frame(coeftable(att_all)) %>% rownames_to_column("term") %>% as_tibble() %>%
      mutate(horizon = "ATT_overall")
    ct_dyn <- as.data.frame(coeftable(m)) %>% rownames_to_column("term") %>% as_tibble() %>%
      filter(grepl("^year::", term)) %>%
      mutate(horizon = str_extract(term, "-?\\d+"))

    sunab_rows[[length(sunab_rows) + 1]] <- bind_rows(ct_att, ct_dyn) %>%
      rename(est = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`) %>%
      mutate(outcome = ycol, spec = cond, n_obs = nobs(m), n_states = n_distinct(sub$abb),
             pre_wald_p = round(pre_p, 4)) %>%
      select(outcome, spec, horizon, est, se, tstat, pval, pre_wald_p, n_obs, n_states)
  }
}
sunab_df <- bind_rows(sunab_rows)
write_csv(sunab_df, file.path(out_dir, "kill_t1_02_sunab_full50.csv"))

cat("\n--- SUNAB (CONUS 48 ex-always-treated): UNCONDITIONAL vs BASECOAL+GEO ---\n")
print(sunab_df %>%
        filter(horizon %in% c("-5", "-3", "0", "4", "8", "12", "15", "ATT_overall")) %>%
        mutate(cell = sprintf("%+.2f (%.2f)%s", est, se, ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))))) %>%
        select(outcome, spec, pre_wald_p, horizon, cell) %>%
        pivot_wider(names_from = horizon, values_from = cell) %>%
        select(outcome, spec, pre_wald_p, `-5`, `-3`, `0`, `4`, `8`, `12`, `15`, ATT_overall),
      n = 20, width = 220)

# Clean LP-DiD (Dube et al. 2023) on CONUS 48: Unconditional vs Conditional on BaseCoal + Geo
p_lp48 <- p98_25 %>%
  filter(split != "dc_special", !is.na(z_wind_cf)) %>%
  left_join(rps_adopt50, by = "abb") %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    D_it = as.integer(year >= first_rps_aud),
    d_D  = D_it - dplyr::lag(D_it, 1)
  ) %>%
  ungroup()

lp_rows <- list()
horizons <- c(-4, -3, -2, 0, 2, 4, 6, 8, 10, 12, 15)
for (ycol in es_outcomes) {
  for (h in horizons) {
    df_h <- p_lp48 %>%
      arrange(abb, year) %>%
      group_by(abb) %>%
      mutate(
        y_base = dplyr::lag(.data[[ycol]], 1),
        y_h    = if (h >= 0) dplyr::lead(.data[[ycol]], h) else dplyr::lag(.data[[ycol]], abs(h)),
        dy_h   = y_h - y_base,
        clean_sample = (d_D == 1) | (first_rps_aud > (year + max(h, 0)))
      ) %>%
      ungroup() %>%
      filter(clean_sample, !is.na(dy_h), !is.na(d_D))
    if (sum(df_h$d_D == 1) < 5) next

    for (cond in c("Unconditional", "Plus_BaseCoal_Geo")) {
      fml <- if (cond == "Unconditional") {
        dy_h ~ d_D | year
      } else {
        dy_h ~ d_D + z_base_coal + z_wind_cf + z_ln_windcap + z_solar_cf + z_ln_solcap | year
      }
      m_h <- feols(fml, data = df_h, cluster = ~abb)
      ct_h <- coeftable(m_h)["d_D", ]
      lp_rows[[length(lp_rows) + 1]] <- tibble(
        outcome = ycol, spec = cond, h = h, n_obs = nobs(m_h), n_tr_events = sum(df_h$d_D == 1),
        est = round(ct_h[1], 3), se = round(ct_h[2], 3), pval = round(ct_h[4], 4)
      )
    }
  }
}
lp_df <- bind_rows(lp_rows)
write_csv(lp_df, file.path(out_dir, "kill_t1_02_lpdid_full50.csv"))

cat("\n--- LP-DiD (CONUS 48): UNCONDITIONAL vs BASECOAL+GEO ---\n")
print(lp_df %>%
        filter(h %in% c(-4, -2, 0, 4, 8, 12, 15)) %>%
        mutate(cell = sprintf("%+.2f (%.2f)%s", est, se, ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))))) %>%
        select(outcome, spec, h, cell) %>%
        pivot_wider(names_from = h, values_from = cell),
      n = 20, width = 220)

cat("\nScript 2 completed cleanly.\n")
