#!/usr/bin/env Rscript
# Kill Test 1: Geographic-Ideological Mismatch, Staggered Tech-Politics Inversion,
# and Pre-Parity Scope Condition across Discovery 35, Holdout 15, Full 50, and Outlier Drops.
# Hostile Reviewer 2 + Senior APSR Editor Audit of Candidate Theory 1.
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
cat("Workspace:", ws_dir, "\n")
cat("Panel loaded:", nrow(raw_panel), "rows,", ncol(raw_panel), "cols\n")

# Verify splits
stopifnot(
  n_distinct(raw_panel$abb[raw_panel$split == "discovery"]) == 35,
  n_distinct(raw_panel$abb[raw_panel$split == "holdout"]) == 15,
  n_distinct(raw_panel$abb[raw_panel$split == "dc_special"]) == 1
)

# Check missingness of key time-invariant covariates across all 51 jurisdictions
meta51 <- raw_panel %>%
  filter(year == 2020) %>%
  select(abb, split, census_region, NREL_Wind_MeanCF, NREL_Wind_CapMW,
         NREL_Solar_MeanCF, NREL_Solar_CapMW, PctUrban_2020, Base_CoalGen_Share,
         Base_Ideology, pre21_Ideology, EverDeregulated)

cat("\n=== MISSINGNESS CHECK (51 JURISDICTIONS) ===\n")
for (v in c("NREL_Wind_MeanCF", "NREL_Solar_MeanCF", "Base_CoalGen_Share", "Base_Ideology", "pre21_Ideology", "PctUrban_2020")) {
  miss <- meta51$abb[is.na(meta51[[v]])]
  cat(sprintf("  %-22s missing (%d): %s\n", v, length(miss), paste(miss, collapse = ", ")))
}

# Helper: exact Shapley R2 for 3 blocks (Policy, Geography, Market)
shapley_3blocks <- function(df, y_col, blk_A, blk_B, blk_C) {
  vars_all <- unique(c(y_col, blk_A, blk_B, blk_C))
  sub <- df %>% select(all_of(vars_all)) %>% drop_na()
  if (nrow(sub) < length(vars_all) + 2 || sd(sub[[y_col]]) < 1e-8) {
    return(tibble(n = nrow(sub), r2_total = NA_real_, r2_A = NA_real_, r2_B = NA_real_, r2_C = NA_real_,
                  sh_A = NA_real_, sh_B = NA_real_, sh_C = NA_real_))
  }
  get_r2 <- function(cols) {
    if (length(cols) == 0) return(0)
    f <- as.formula(paste(y_col, "~", paste(cols, collapse = " + ")))
    summary(lm(f, data = sub))$r.squared
  }
  r0   <- 0
  rA   <- get_r2(blk_A)
  rB   <- get_r2(blk_B)
  rC   <- get_r2(blk_C)
  rAB  <- get_r2(c(blk_A, blk_B))
  rAC  <- get_r2(c(blk_A, blk_C))
  rBC  <- get_r2(c(blk_B, blk_C))
  rABC <- get_r2(c(blk_A, blk_B, blk_C))

  phi_A <- (1/3)*(rA - r0) + (1/6)*(rAB - rB) + (1/6)*(rAC - rC) + (1/3)*(rABC - rBC)
  phi_B <- (1/3)*(rB - r0) + (1/6)*(rAB - rA) + (1/6)*(rBC - rC) + (1/3)*(rABC - rAC)
  phi_C <- (1/3)*(rC - r0) + (1/6)*(rAC - rA) + (1/6)*(rBC - rB) + (1/3)*(rABC - rAB)

  tibble(
    n = nrow(sub),
    r2_total = round(rABC, 4),
    r2_A = round(phi_A, 4),
    r2_B = round(phi_B, 4),
    r2_C = round(phi_C, 4),
    sh_A = ifelse(rABC > 0, round(100 * phi_A / rABC, 1), NA_real_),
    sh_B = ifelse(rABC > 0, round(100 * phi_B / rABC, 1), NA_real_),
    sh_C = ifelse(rABC > 0, round(100 * phi_C / rABC, 1), NA_real_)
  )
}

# Helper: exact Shapley R2 for 2 blocks (Policy vs Geography — equal-parameter-count check!)
shapley_2blocks <- function(df, y_col, blk_A, blk_B) {
  vars_all <- unique(c(y_col, blk_A, blk_B))
  sub <- df %>% select(all_of(vars_all)) %>% drop_na()
  if (nrow(sub) < length(vars_all) + 2 || sd(sub[[y_col]]) < 1e-8) {
    return(tibble(n = nrow(sub), r2_total = NA_real_, r2_A = NA_real_, r2_B = NA_real_,
                  sh_A = NA_real_, sh_B = NA_real_))
  }
  get_r2 <- function(cols) {
    if (length(cols) == 0) return(0)
    f <- as.formula(paste(y_col, "~", paste(cols, collapse = " + ")))
    summary(lm(f, data = sub))$r.squared
  }
  rA  <- get_r2(blk_A)
  rB  <- get_r2(blk_B)
  rAB <- get_r2(c(blk_A, blk_B))
  phi_A <- 0.5 * rA + 0.5 * (rAB - rB)
  phi_B <- 0.5 * rB + 0.5 * (rAB - rA)
  tibble(
    n = nrow(sub),
    r2_total = round(rAB, 4),
    r2_A = round(phi_A, 4),
    r2_B = round(phi_B, 4),
    sh_A = ifelse(rAB > 0, round(100 * phi_A / rAB, 1), NA_real_),
    sh_B = ifelse(rAB > 0, round(100 * phi_B / rAB, 1), NA_real_)
  )
}

# Prepare full 50-state (and 51-jurisdiction) base panel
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
    ), levels = c("1998-2008", "2009-2014", "2015-2020", "2021-2025"))
  )

# Compute CONUS-48 z-scores for consistent scaling across splits
st_z48 <- panel %>%
  filter(year == 2020, split != "dc_special") %>%
  select(abb, NREL_Wind_MeanCF, ln_wind_cap, NREL_Solar_MeanCF, ln_solar_cap,
         PctUrban_2020, Base_CoalGen_Share, Base_Ideology, pre21_Ideology, totalgen_mwh, pop) %>%
  mutate(
    z_wind_cf    = as.numeric(scale(NREL_Wind_MeanCF)),
    z_ln_windcap = as.numeric(scale(ln_wind_cap)),
    z_solar_cf   = as.numeric(scale(NREL_Solar_MeanCF)),
    z_ln_solcap  = as.numeric(scale(ln_solar_cap)),
    z_urban      = as.numeric(scale(PctUrban_2020)),
    z_base_coal  = as.numeric(scale(Base_CoalGen_Share)),
    z_wind_endow  = as.numeric(scale(z_wind_cf + z_ln_windcap)),
    z_solar_endow = as.numeric(scale(z_solar_cf + z_ln_solcap)),
    z_base_ideo   = as.numeric(scale(Base_Ideology)),
    z_pre21_ideo  = as.numeric(scale(pre21_Ideology)),
    gen_wt_2020   = totalgen_mwh / mean(totalgen_mwh, na.rm = TRUE)
  ) %>%
  select(abb, starts_with("z_"), gen_wt_2020)

panel <- panel %>% left_join(st_z48, by = "abb")

# =========================================================================
# PART 1: CLAIM 1 — GEOGRAPHIC-IDEOLOGICAL MISMATCH (D35 vs H15 vs FULL 50)
# =========================================================================
cat("\n=== PART 1: GEOGRAPHIC-IDEOLOGICAL MISMATCH (D35 vs H15 vs FULL 50) ===\n")

build_cs <- function(df_sub) {
  df_sub %>%
    filter(year %in% c(2005, 2010, 2015, 2020, 2025)) %>%
    select(abb, year, irt_audited_2026, lbnl_rps_effective_target_pct, x_rps_binding_audited, policy_zscore_binding) %>%
    pivot_wider(names_from = year, values_from = -c(abb, year)) %>%
    left_join(
      df_sub %>% filter(year == 2020) %>%
        select(abb, NREL_Wind_MeanCF, ln_wind_cap, NREL_Solar_MeanCF, ln_solar_cap,
               PctUrban_2020, Base_CoalGen_Share, Base_Ideology, pre21_Ideology, EverDeregulated),
      by = "abb"
    )
}

splits_list <- list(
  "Discovery_35" = panel %>% filter(split == "discovery"),
  "Holdout_15"   = panel %>% filter(split == "holdout"),
  "Full_50"      = panel %>% filter(split != "dc_special"),
  "Full_49_NoTX" = panel %>% filter(split != "dc_special", abb != "TX")
)

geo_vars <- c("NREL_Wind_MeanCF", "ln_wind_cap", "NREL_Solar_MeanCF", "ln_solar_cap",
              "PctUrban_2020", "Base_CoalGen_Share")
pol_vars <- c("Base_Ideology", "pre21_Ideology", "irt_audited_2026_2005", "irt_audited_2026_2015",
              "irt_audited_2026_2025", "lbnl_rps_effective_target_pct_2020",
              "lbnl_rps_effective_target_pct_2025", "x_rps_binding_audited_2025",
              "policy_zscore_binding_2025", "EverDeregulated")

mismatch_rows <- list()
for (sname in names(splits_list)) {
  cs <- build_cs(splits_list[[sname]])
  for (gv in geo_vars) {
    for (pv in pol_vars) {
      ok <- !is.na(cs[[gv]]) & !is.na(cs[[pv]])
      if (sum(ok) < 5) next
      ct_p <- cor.test(cs[[gv]][ok], cs[[pv]][ok], method = "pearson")
      ct_s <- suppressWarnings(cor.test(cs[[gv]][ok], cs[[pv]][ok], method = "spearman"))
      mismatch_rows[[length(mismatch_rows) + 1]] <- tibble(
        sample = sname, geo_var = gv, pol_var = pv, n = sum(ok),
        pearson_r = round(unname(ct_p$estimate), 3),
        pearson_p = round(ct_p$p.value, 4),
        spearman_rho = round(unname(ct_s$estimate), 3),
        spearman_p = round(ct_s$p.value, 4)
      )
    }
  }
}
mismatch_df <- bind_rows(mismatch_rows)
write_csv(mismatch_df, file.path(out_dir, "kill_t1_01_mismatch.csv"))

print(mismatch_df %>%
        filter(pol_var %in% c("Base_Ideology", "pre21_Ideology", "irt_audited_2026_2025", "lbnl_rps_effective_target_pct_2025"),
               sample %in% c("Discovery_35", "Holdout_15", "Full_50")) %>%
        mutate(cell = sprintf("%+.2f (p=%.3f)", pearson_r, pearson_p)) %>%
        select(geo_var, pol_var, sample, cell) %>%
        pivot_wider(names_from = sample, values_from = cell) %>%
        arrange(pol_var, geo_var), n = 30, width = 200)

# Positivity / Overlap 2x2 check in Full 48 CONUS
cat("\n=== POSITIVITY / 2x2 OVERLAP IN FULL 48 CONUS (2015 IRT vs NREL ENDOWMENTS) ===\n")
c48 <- panel %>% filter(year == 2025, split != "dc_special", !is.na(NREL_Wind_MeanCF)) %>%
  left_join(panel %>% filter(year == 2015) %>% select(abb, irt15 = irt_audited_2026), by = "abb") %>%
  mutate(
    pol_grp   = ifelse(irt15 >= median(irt15), "High_Policy_15", "Low_Policy_15"),
    wind_grp  = ifelse(z_wind_endow >= median(z_wind_endow), "High_Wind_Endow", "Low_Wind_Endow"),
    solar_grp = ifelse(z_solar_endow >= median(z_solar_endow), "High_Solar_Endow", "Low_Solar_Endow")
  )
print(c48 %>% group_by(pol_grp, wind_grp) %>%
        summarise(n = n(), mean_wind25 = round(mean(windgen_pct), 1), states = paste(sort(abb), collapse = ","), .groups = "drop"),
      width = 200)
print(c48 %>% group_by(pol_grp, solar_grp) %>%
        summarise(n = n(), mean_solar25 = round(mean(solargen_pct), 1), states = paste(sort(abb), collapse = ","), .groups = "drop"),
      width = 200)

# =========================================================================
# PART 2: CLAIM 2A — SHAPLEY R2 INVERSION (D35 vs H15 vs FULL 50 vs DROPS)
# Includes BOTH Hunt-3 3-block Shapley AND balanced 2-var vs 2-var Shapley!
# =========================================================================
cat("\n=== PART 2: SHAPLEY R2 INVERSION (HUNT3 3-BLOCK & BALANCED 2-vs-2) ===\n")

shap_samples <- list(
  "Discovery_33"       = panel %>% filter(split == "discovery", !is.na(NREL_Wind_MeanCF)),
  "Holdout_15"         = panel %>% filter(split == "holdout", !is.na(NREL_Wind_MeanCF)),
  "Full_48"            = panel %>% filter(split != "dc_special", !is.na(NREL_Wind_MeanCF)),
  "Full_47_NoTX"       = panel %>% filter(split != "dc_special", !is.na(NREL_Wind_MeanCF), abb != "TX"),
  "Full_46_NoTXCA"     = panel %>% filter(split != "dc_special", !is.na(NREL_Wind_MeanCF), !(abb %in% c("TX", "CA"))),
  "Full_45_NoTXCAFL"   = panel %>% filter(split != "dc_special", !is.na(NREL_Wind_MeanCF), !(abb %in% c("TX", "CA", "FL")))
)

shap_rows <- list()
for (sname in names(shap_samples)) {
  df_s <- shap_samples[[sname]]
  for (yr in c(2005, 2010, 2012, 2014, 2016, 2018, 2020, 2022, 2024, 2025)) {
    sub <- df_s %>% filter(year == yr)
    for (ycol in c("windgen_pct", "solargen_pct", "solar_dist_share_tot_elec", "wind_plus_solar_pct")) {
      if (all(is.na(sub[[ycol]])) || sd(sub[[ycol]], na.rm = TRUE) < 1e-8) next
      geo_3 <- if (ycol == "windgen_pct") {
        c("z_wind_cf", "z_ln_windcap", "z_urban")
      } else if (ycol %in% c("solargen_pct", "solar_dist_share_tot_elec")) {
        c("z_solar_cf", "z_ln_solcap", "z_urban")
      } else {
        c("z_wind_cf", "z_ln_windcap", "z_solar_cf", "z_ln_solcap", "z_urban")
      }
      geo_2 <- if (ycol == "windgen_pct") {
        c("z_wind_cf", "z_ln_windcap")
      } else if (ycol %in% c("solargen_pct", "solar_dist_share_tot_elec")) {
        c("z_solar_cf", "z_ln_solcap")
      } else {
        c("z_wind_endow", "z_solar_endow")
      }
      geo_1 <- if (ycol == "windgen_pct") "z_wind_endow" else if (ycol %in% c("solargen_pct", "solar_dist_share_tot_elec")) "z_solar_endow" else "z_wind_endow"

      # Hunt 3 exact 3-block Shapley
      s3 <- shapley_3blocks(sub, ycol,
                            blk_A = c("irt_audited_2026", "lbnl_rps_effective_target_pct"),
                            blk_B = geo_3,
                            blk_C = c("EverDeregulated"))
      # Balanced 2-var vs 2-var Shapley (no PctUrban advantage, no Market)
      s2 <- shapley_2blocks(sub, ycol,
                            blk_A = c("irt_audited_2026", "lbnl_rps_effective_target_pct"),
                            blk_B = geo_2)
      # Strict 1-var vs 1-var Shapley (IRT vs single resource endowment)
      s1 <- shapley_2blocks(sub, ycol, blk_A = c("irt_audited_2026"), blk_B = c(geo_1))

      # Raw bivariate correlations too
      ok_irt <- !is.na(sub[[ycol]]) & !is.na(sub$irt_audited_2026)
      r_irt <- cor(sub[[ycol]][ok_irt], sub$irt_audited_2026[ok_irt])
      p_irt <- cor.test(sub[[ycol]][ok_irt], sub$irt_audited_2026[ok_irt])$p.value
      r_geo <- cor(sub[[ycol]][ok_irt], sub[[geo_1]][ok_irt])
      p_geo <- cor.test(sub[[ycol]][ok_irt], sub[[geo_1]][ok_irt])$p.value

      shap_rows[[length(shap_rows) + 1]] <- tibble(
        sample = sname, year = yr, outcome = ycol, n = s3$n,
        r_irt = round(r_irt, 3), p_irt = round(p_irt, 4),
        r_geo = round(r_geo, 3), p_geo = round(p_geo, 4),
        r2_tot_3blk = s3$r2_total, sh3_pol = s3$sh_A, sh3_geo = s3$sh_B, sh3_mkt = s3$sh_C,
        r2_tot_2v2  = s2$r2_total, sh2_pol = s2$sh_A, sh2_geo = s2$sh_B,
        r2_tot_1v1  = s1$r2_total, sh1_pol = s1$sh_A, sh1_geo = s1$sh_B
      )
    }
  }
}
shap_df <- bind_rows(shap_rows)
write_csv(shap_df, file.path(out_dir, "kill_t1_01_shapley_inversion.csv"))

for (ycol in c("windgen_pct", "solargen_pct", "solar_dist_share_tot_elec")) {
  cat("\n--- SHAPLEY & CORR TRAJECTORY:", ycol, "(2014, 2018, 2020, 2022, 2024, 2025) ---\n")
  print(shap_df %>%
          filter(outcome == ycol, year %in% c(2014, 2018, 2020, 2022, 2024, 2025),
                 sample %in% c("Discovery_33", "Holdout_15", "Full_48", "Full_47_NoTX", "Full_45_NoTXCAFL")) %>%
          select(sample, year, r_irt, r_geo, r2_tot_3blk, sh3_pol, sh3_geo, sh2_pol, sh2_geo, sh1_pol, sh1_geo),
        n = 40, width = 200)
}

# =========================================================================
# PART 3: CLAIM 2A — UTILITY SOLAR & WIND TWh ADDITIONS & GROWTH INVERSION
# Across D35, H15 (with & without TX), Full 50 (with & without TX, CA, FL, NY)
# =========================================================================
cat("\n=== PART 3: UTILITY SOLAR & WIND TWh ADDITIONS & GROWTH CORRELATIONS ===\n")

twh_samples <- list(
  "Discovery_35"       = panel %>% filter(split == "discovery"),
  "Holdout_15"         = panel %>% filter(split == "holdout"),
  "Holdout_14_NoTX"    = panel %>% filter(split == "holdout", abb != "TX"),
  "Full_50"            = panel %>% filter(split != "dc_special"),
  "Full_49_NoTX"       = panel %>% filter(split != "dc_special", abb != "TX"),
  "Full_49_NoCA"       = panel %>% filter(split != "dc_special", abb != "CA"),
  "Full_49_NoFL"       = panel %>% filter(split != "dc_special", abb != "FL"),
  "Full_48_NoTXCA"     = panel %>% filter(split != "dc_special", !(abb %in% c("TX", "CA"))),
  "Full_47_NoTXCAFL"   = panel %>% filter(split != "dc_special", !(abb %in% c("TX", "CA", "FL"))),
  "Full_47_NoTXCANY"   = panel %>% filter(split != "dc_special", !(abb %in% c("TX", "CA", "NY")))
)

win_list <- list("2010->2015" = c(2010, 2015), "2015->2020" = c(2015, 2020),
                 "2020->2025" = c(2020, 2025), "2022->2025" = c(2022, 2025))

growth_rows <- list()
for (sname in names(twh_samples)) {
  df_s <- twh_samples[[sname]]
  for (wn in names(win_list)) {
    y0 <- win_list[[wn]][1]; y1 <- win_list[[wn]][2]
    wdf <- df_s %>% filter(year == y0) %>%
      select(abb, s0 = solargen_pct, w0 = windgen_pct, sm0 = solargen_mwh, wm0 = windgen_mwh,
             irt0 = irt_audited_2026, rps0 = lbnl_rps_effective_target_pct) %>%
      left_join(df_s %>% filter(year == y1) %>%
                  select(abb, s1 = solargen_pct, w1 = windgen_pct, sm1 = solargen_mwh, wm1 = windgen_mwh,
                         irt1 = irt_audited_2026, rps1 = lbnl_rps_effective_target_pct,
                         rps_aud1 = x_rps_binding_audited,
                         pre21_Ideology, Base_Ideology, NREL_Solar_MeanCF, NREL_Wind_MeanCF,
                         z_solar_endow, z_wind_endow, gen_wt_2020), by = "abb") %>%
      mutate(
        d_solar_pct = s1 - s0,
        d_wind_pct  = w1 - w0,
        d_solar_twh = (sm1 - sm0) / 1e6,
        d_wind_twh  = (wm1 - wm0) / 1e6,
        is_red      = pre21_Ideology > 0,
        is_norps_lbnl = (rps1 == 0),
        is_norps_aud  = (rps_aud1 == 0),
        # Also test strict "Never-RPS / No-RPS at start" (excludes TX which had 5.4% RPS in 2020)
        is_norps_start = (rps0 == 0)
      )

    for (tech in c("solar", "wind")) {
      dy_pct <- if (tech == "solar") "d_solar_pct" else "d_wind_pct"
      dy_twh <- if (tech == "solar") "d_solar_twh" else "d_wind_twh"
      cf_col <- if (tech == "solar") "NREL_Solar_MeanCF" else "NREL_Wind_MeanCF"
      en_col <- if (tech == "solar") "z_solar_endow" else "z_wind_endow"

      tot_twh <- sum(wdf[[dy_twh]], na.rm = TRUE)
      pct_red <- round(100 * sum(wdf[[dy_twh]][wdf$is_red], na.rm = TRUE) / tot_twh, 1)
      pct_norps_end <- round(100 * sum(wdf[[dy_twh]][wdf$is_norps_lbnl], na.rm = TRUE) / tot_twh, 1)
      pct_norps_start <- round(100 * sum(wdf[[dy_twh]][wdf$is_norps_start], na.rm = TRUE) / tot_twh, 1)

      conus <- wdf %>% filter(!is.na(.data[[cf_col]]))
      ct_irt <- cor.test(conus[[dy_pct]], conus$irt0)
      ct_cf  <- cor.test(conus[[dy_pct]], conus[[cf_col]])
      ct_en  <- cor.test(conus[[dy_pct]], conus[[en_col]])
      ct_id  <- cor.test(conus[[dy_pct]], conus$pre21_Ideology)

      # Gen-weighted OLS on standardized predictors
      conus <- conus %>% mutate(z_i0 = as.numeric(scale(irt0)), z_cf = as.numeric(scale(.data[[cf_col]])), z_id = as.numeric(scale(pre21_Ideology)))
      mw_i  <- feols(as.formula(paste(dy_pct, "~ z_i0")), data = conus, weights = ~gen_wt_2020, vcov = "HC1")
      mw_cf <- feols(as.formula(paste(dy_pct, "~ z_cf")), data = conus, weights = ~gen_wt_2020, vcov = "HC1")

      growth_rows[[length(growth_rows) + 1]] <- tibble(
        sample = sname, tech = tech, window = wn, n_all = nrow(wdf), n_conus = nrow(conus),
        tot_d_twh = round(tot_twh, 2),
        pct_twh_red = pct_red,
        pct_twh_norps_end = pct_norps_end,
        pct_twh_norps_start = pct_norps_start,
        r_irt0 = round(unname(ct_irt$estimate), 3), p_irt0 = round(ct_irt$p.value, 4),
        r_cf   = round(unname(ct_cf$estimate), 3),  p_cf   = round(ct_cf$p.value, 4),
        r_endow = round(unname(ct_en$estimate), 3), p_endow = round(ct_en$p.value, 4),
        r_ideo = round(unname(ct_id$estimate), 3),  p_ideo = round(ct_id$p.value, 4),
        b_irt0_genwt = round(coeftable(mw_i)[2, 1], 2), p_irt0_genwt = round(coeftable(mw_i)[2, 4], 4),
        b_cf_genwt   = round(coeftable(mw_cf)[2, 1], 2), p_cf_genwt = round(coeftable(mw_cf)[2, 4], 4)
      )
    }
  }
}
growth_df <- bind_rows(growth_rows)
write_csv(growth_df, file.path(out_dir, "kill_t1_01_growth_twh_inversion.csv"))

cat("\n--- UTILITY SOLAR INVERSION ACROSS SPLITS & OUTLIER DROPS ---\n")
print(growth_df %>% filter(tech == "solar", window %in% c("2010->2015", "2015->2020", "2020->2025", "2022->2025")) %>%
        select(sample, window, tot_d_twh, pct_twh_red, pct_twh_norps_end, pct_twh_norps_start, r_irt0, p_irt0, r_cf, p_cf, r_ideo),
      n = 50, width = 220)

cat("\n--- WIND INVERSION ACROSS SPLITS (2015->2020 & 2020->2025) ---\n")
print(growth_df %>% filter(tech == "wind", window %in% c("2015->2020", "2020->2025")) %>%
        select(sample, window, tot_d_twh, pct_twh_red, pct_twh_norps_end, r_irt0, p_irt0, r_cf, p_cf, r_endow),
      n = 25, width = 220)

# Top-state concentration of 2020->2025 Utility Solar & Wind TWh additions (Full 50)
st_add <- panel %>% filter(split != "dc_special", year == 2020) %>%
  select(abb, split, s20 = solargen_pct, w20 = windgen_pct, sm20 = solargen_mwh, wm20 = windgen_mwh, irt20 = irt_audited_2026, rps20 = lbnl_rps_effective_target_pct) %>%
  left_join(panel %>% filter(split != "dc_special", year == 2025) %>%
              select(abb, s25 = solargen_pct, w25 = windgen_pct, sm25 = solargen_mwh, wm25 = windgen_mwh,
                     irt25 = irt_audited_2026, rps25 = lbnl_rps_effective_target_pct,
                     pre21_Ideology, NREL_Solar_MeanCF, NREL_Wind_MeanCF), by = "abb") %>%
  mutate(
    d_solar_twh = round((sm25 - sm20)/1e6, 2),
    d_solar_pp  = round(s25 - s20, 2),
    d_wind_twh  = round((wm25 - wm20)/1e6, 2),
    d_wind_pp   = round(w25 - w20, 2),
    share_us_solar_add = round(100 * d_solar_twh / sum(d_solar_twh), 1),
    share_us_wind_add  = round(100 * d_wind_twh / sum(d_wind_twh), 1),
    is_red = pre21_Ideology > 0
  ) %>%
  arrange(desc(d_solar_twh))
write_csv(st_add, file.path(out_dir, "kill_t1_01_state_solar_wind_additions.csv"))

cat("\n--- TOP 15 STATES BY UTILITY SOLAR TWh ADDITIONS (2020->2025, FULL 50) ---\n")
print(st_add %>% select(abb, split, is_red, irt20, rps20, rps25, d_solar_twh, share_us_solar_add, d_solar_pp, NREL_Solar_MeanCF) %>% head(15), n = 15, width = 200)

# =========================================================================
# PART 4: CLAIM 2B — BUILT-IN SCOPE CONDITION (PRE-PARITY SECTORS)
# DG Solar (through 2024), Transport CO2, Non-Electric CO2, Buildings, Industry
# Check Discovery 35, Holdout 15, Full 50, Full 51 + Urban/Ideology controls!
# =========================================================================
cat("\n=== PART 4: BUILT-IN SCOPE CONDITION (DG SOLAR & NON-ELECTRIC CO2) ===\n")

scope_samples <- list(
  "Discovery_35"    = panel %>% filter(split == "discovery", year >= 1998, year <= 2024),
  "Holdout_15"      = panel %>% filter(split == "holdout", year >= 1998, year <= 2024),
  "Full_50"         = panel %>% filter(split != "dc_special", year >= 1998, year <= 2024),
  "Full_51"         = panel %>% filter(year >= 1998, year <= 2024),
  "Full_48_NoHICA"  = panel %>% filter(split != "dc_special", !(abb %in% c("HI", "CA")), year >= 1998, year <= 2024)
)

scope_outcomes <- c("solar_dist_share_tot_elec", "ln_co2_trans_pc", "ln_co2_nonelec_pc",
                    "ln_co2_bldg_pc", "ln_co2_ind_pc", "ln_co2_total_pc", "ln_co2_elec_pc")

scope_rows <- list()
for (sname in names(scope_samples)) {
  df_s <- scope_samples[[sname]]
  # Cross-sectional correlations in 2005, 2015, 2024
  for (ycol in scope_outcomes) {
    # Unconditional TWFE IRT x Era | abb + year
    sub_y <- df_s %>% filter(!is.na(.data[[ycol]]), !is.na(irt_audited_2026))
    m_unc <- feols(as.formula(paste0(ycol, " ~ i(era, irt_audited_2026) | abb + year")),
                   data = sub_y, cluster = ~abb)
    ct_unc <- as.data.frame(coeftable(m_unc)) %>% rownames_to_column("term") %>% as_tibble() %>%
      mutate(sample = sname, outcome = ycol, spec = "Unconditional_TWFE",
             era_lbl = str_extract(term, "\\d{4}-\\d{4}"), n_states = n_distinct(sub_y$abb))

    # Hostile check: add PctUrban_2020 x Era + Base_Ideology x Era (for non-DC samples)
    ct_ctrl <- NULL
    if (sname != "Full_51") {
      sub_c <- sub_y %>% filter(!is.na(z_urban), !is.na(z_base_ideo))
      m_urb <- feols(as.formula(paste0(ycol, " ~ i(era, irt_audited_2026) + i(era, z_urban, ref='1998-2008') | abb + year")),
                     data = sub_c, cluster = ~abb)
      ct_urb <- as.data.frame(coeftable(m_urb)) %>% rownames_to_column("term") %>% as_tibble() %>%
        filter(grepl("irt_audited_2026", term)) %>%
        mutate(sample = sname, outcome = ycol, spec = "Plus_Urban_x_Era",
               era_lbl = str_extract(term, "\\d{4}-\\d{4}"), n_states = n_distinct(sub_c$abb))

      m_id <- feols(as.formula(paste0(ycol, " ~ i(era, irt_audited_2026) + i(era, z_urban, ref='1998-2008') + i(era, z_base_ideo, ref='1998-2008') | abb + year")),
                    data = sub_c, cluster = ~abb)
      ct_id <- as.data.frame(coeftable(m_id)) %>% rownames_to_column("term") %>% as_tibble() %>%
        filter(grepl("irt_audited_2026", term)) %>%
        mutate(sample = sname, outcome = ycol, spec = "Plus_Urban_and_BaseIdeo_x_Era",
               era_lbl = str_extract(term, "\\d{4}-\\d{4}"), n_states = n_distinct(sub_c$abb))
      ct_ctrl <- bind_rows(ct_urb, ct_id)
    }

    # Add 2005, 2015, 2024 cross-sectional r(IRT)
    r_vals <- sapply(c(2005, 2015, 2024), function(yr) {
      ss <- sub_y %>% filter(year == yr)
      if (nrow(ss) < 5 || sd(ss[[ycol]], na.rm = TRUE) < 1e-8) return(NA_real_)
      round(cor(ss[[ycol]], ss$irt_audited_2026), 3)
    })
    names(r_vals) <- c("r_2005", "r_2015", "r_2024")

    res_all <- bind_rows(ct_unc, ct_ctrl) %>%
      rename(est = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`) %>%
      mutate(r_2005 = r_vals["r_2005"], r_2015 = r_vals["r_2015"], r_2024 = r_vals["r_2024"])
    scope_rows[[length(scope_rows) + 1]] <- res_all
  }
}
scope_df <- bind_rows(scope_rows)
write_csv(scope_df, file.path(out_dir, "kill_t1_01_scope_condition.csv"))

cat("\n--- PRE-PARITY SCOPE CONDITION: TWFE IRT x ERA (Uncond vs +Urban vs +Urban+BaseIdeo) ---\n")
print(scope_df %>%
        filter(outcome %in% c("solar_dist_share_tot_elec", "ln_co2_trans_pc", "ln_co2_nonelec_pc"),
               sample %in% c("Discovery_35", "Holdout_15", "Full_50", "Full_48_NoHICA")) %>%
        mutate(cell = sprintf("%+.3f (%.3f)%s", est, se, ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))))) %>%
        select(outcome, sample, spec, r_2005, r_2024, era_lbl, cell) %>%
        pivot_wider(names_from = era_lbl, values_from = cell),
      n = 45, width = 220)

cat("\nScript 1 completed cleanly.\n")
