#!/usr/bin/env Rscript
# Hunt 3: Script 03 - Core Technology-Politics Inversion Tests on Discovery 35
# Strict Quarantine: split == "discovery" ONLY (N = 35 states; CONUS NREL N = 33 states)
# Strict FE Discipline: ONLY abb + year FE, clustered by abb. No state trends, no region*year.
suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs"
raw_panel <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds")
d35 <- raw_panel %>% filter(split == "discovery")
rm(raw_panel)
stopifnot(n_distinct(d35$abb) == 35, all(d35$split == "discovery"))

# Helper: exact Shapley R2 decomposition for 3 predictor blocks (Policy, Geography, Market)
# For 3 blocks (A, B, C), Shapley value of block i is average marginal R2 over all 3! = 6 permutations
shapley_3blocks <- function(df, y_col, blk_A, blk_B, blk_C) {
  vars_all <- c(y_col, blk_A, blk_B, blk_C)
  sub <- df %>% select(all_of(vars_all)) %>% drop_na()
  if (nrow(sub) < length(vars_all) + 2) {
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

  # Exact Shapley formula for 3 players:
  # phi_A = (1/3)*(rA - r0) + (1/6)*(rAB - rB) + (1/6)*(rAC - rC) + (1/3)*(rABC - rBC)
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

# Build clean state-level time-invariant geographic & baseline features (standardized across CONUS 33)
d35 <- d35 %>%
  mutate(
    ln_wind_cap = log1p(NREL_Wind_CapMW),
    ln_solar_cap = log1p(NREL_Solar_CapMW),
    era = case_when(
      year >= 1998 & year <= 2008 ~ "1998-2008",
      year >= 2009 & year <= 2014 ~ "2009-2014",
      year >= 2015 & year <= 2020 ~ "2015-2020",
      year >= 2021 & year <= 2025 ~ "2021-2025",
      TRUE ~ NA_character_
    ),
    era = factor(era, levels = c("1998-2008", "2009-2014", "2015-2020", "2021-2025"))
  )

# Compute state-level z-scores for time-invariant geography (on CONUS 33 so 1 SD = 1 cross-state SD)
st_z <- d35 %>%
  filter(year == 2020) %>%
  select(abb, NREL_Wind_MeanCF, ln_wind_cap, NREL_Solar_MeanCF, ln_solar_cap, PctUrban_2020,
         Base_Ideology, pre21_Ideology, EverDeregulated) %>%
  mutate(
    z_wind_cf    = as.numeric(scale(NREL_Wind_MeanCF)),
    z_ln_windcap = as.numeric(scale(ln_wind_cap)),
    z_solar_cf   = as.numeric(scale(NREL_Solar_MeanCF)),
    z_ln_solcap  = as.numeric(scale(ln_solar_cap)),
    z_urban      = as.numeric(scale(PctUrban_2020)),
    # Composite resource endowments (quality + land scale)
    z_wind_endow  = as.numeric(scale(z_wind_cf + z_ln_windcap)),
    z_solar_endow = as.numeric(scale(z_solar_cf + z_ln_solcap)),
    z_base_ideo   = as.numeric(scale(Base_Ideology)),
    z_pre21_ideo  = as.numeric(scale(pre21_Ideology))
  ) %>%
  select(abb, starts_with("z_"))

# Baseline 2005 Gen_IPP_Share
ipp_base <- d35 %>%
  filter(year == 2005) %>%
  select(abb, Gen_IPP_Share_2005 = Gen_IPP_Share) %>%
  mutate(z_ipp_2005 = as.numeric(scale(Gen_IPP_Share_2005)))

d35 <- d35 %>%
  left_join(st_z, by = "abb") %>%
  left_join(ipp_base, by = "abb")

# =========================================================================
# PART 1: YEAR-BY-YEAR CROSS-SECTIONAL INVERSION (2000-2025)
# Estimand: Cross-state association (standardized beta per 1-SD predictor,
# and Shapley R2 share) between outcome Y_it and Policy / Geography / Dereg
# in each calendar year t.
# =========================================================================
outcomes_cs <- c("windgen_pct", "solargen_pct", "solar_dist_share_tot_elec",
                 "wind_plus_solar_pct", "coalgen_pct", "gasgen_pct",
                 "co2_elec_intensity_mt_per_mwh", "ln_co2_elec_pc")

# 1A. Bivariate year-by-year correlations & slopes (standardized X -> natural Y units)
biv_rows <- list()
for (yr in 2000:2025) {
  sub_all <- d35 %>% filter(year == yr)
  for (ycol in outcomes_cs) {
    if (all(is.na(sub_all[[ycol]]))) next
    if (sd(sub_all[[ycol]], na.rm = TRUE) < 1e-8) next

    preds <- c("irt_audited_2026", "lbnl_rps_effective_target_pct", "x_rps_binding_audited",
               "policy_count_elec_binding", "z_wind_cf", "z_ln_windcap", "z_wind_endow",
               "z_solar_cf", "z_ln_solcap", "z_solar_endow", "z_urban",
               "EverDeregulated", "z_pre21_ideo")
    for (pcol in preds) {
      sub <- sub_all %>% select(y = all_of(ycol), x = all_of(pcol)) %>% drop_na()
      if (nrow(sub) < 15 || sd(sub$x) < 1e-8) next
      # Standardize x inside year for policy variables (for z_* already SD=1, for EverDereg keep 0/1 AND also store r)
      x_std <- if (pcol == "EverDeregulated") sub$x else as.numeric(scale(sub$x))
      fit <- lm(sub$y ~ x_std)
      sm <- summary(fit)
      ct <- cor.test(sub$y, sub$x)
      biv_rows[[length(biv_rows) + 1]] <- tibble(
        year = yr, outcome = ycol, predictor = pcol, n = nrow(sub),
        beta_1sd = round(coef(fit)[2], 4),
        se = round(sm$coefficients[2, 2], 4),
        p_val = round(sm$coefficients[2, 4], 4),
        r = round(unname(ct$estimate), 3),
        r2 = round(sm$r.squared, 4)
      )
    }
  }
}
biv_df <- bind_rows(biv_rows)
write_csv(biv_df, file.path(out_dir, "hunt3_cs_yearly_bivariate.csv"))

cat("=== 1A. YEAR-BY-YEAR CROSS-SECTIONAL CORRELATION (r) WITH POLICY (IRT & EFF RPS) & GEOGRAPHY ===\n")
for (ycol in c("windgen_pct", "solargen_pct", "solar_dist_share_tot_elec", "wind_plus_solar_pct", "co2_elec_intensity_mt_per_mwh")) {
  cat("\n--- Outcome:", ycol, "---\n")
  geo_main <- case_when(
    ycol == "windgen_pct" ~ "z_wind_endow",
    ycol %in% c("solargen_pct", "solar_dist_share_tot_elec") ~ "z_solar_endow",
    TRUE ~ "z_wind_endow"
  )
  tbl <- biv_df %>%
    filter(outcome == ycol, year %in% c(2005, 2008, 2010, 2012, 2014, 2016, 2018, 2020, 2022, 2024, 2025),
           predictor %in% c("irt_audited_2026", "lbnl_rps_effective_target_pct", geo_main, "z_wind_cf", "z_solar_cf", "z_urban", "EverDeregulated", "z_pre21_ideo")) %>%
    mutate(cell = sprintf("%+.2f%s", r, ifelse(p_val < 0.01, "***", ifelse(p_val < 0.05, "**", ifelse(p_val < 0.10, "*", ""))))) %>%
    select(year, predictor, cell) %>%
    pivot_wider(names_from = predictor, values_from = cell)
  print(tbl, n = 15, width = 200)
}

# 1B. MULTIVARIATE HORSERACE & SHAPLEY R2 DECOMPOSITION BY YEAR (CONUS 33)
# Blocks:
#   Policy    = irt_audited_2026 + lbnl_rps_effective_target_pct (also run IRT-only and RPS-only!)
#   Geography = NREL_Wind_MeanCF + ln_wind_cap + PctUrban_2020 (for wind); NREL_Solar_MeanCF + ln_solar_cap + PctUrban_2020 (for solar); all 5 for combined/emissions
#   Market    = EverDeregulated
shap_rows <- list()
for (yr in c(2005, 2008, 2010, 2012, 2014, 2015, 2016, 2018, 2020, 2022, 2024, 2025)) {
  sub <- d35 %>% filter(year == yr, !is.na(NREL_Wind_MeanCF))
  for (ycol in c("windgen_pct", "solargen_pct", "solar_dist_share_tot_elec", "wind_plus_solar_pct", "coalgen_pct", "co2_elec_intensity_mt_per_mwh")) {
    if (all(is.na(sub[[ycol]])) || sd(sub[[ycol]], na.rm = TRUE) < 1e-8) next
    geo_blk <- if (ycol == "windgen_pct") {
      c("z_wind_cf", "z_ln_windcap", "z_urban")
    } else if (ycol %in% c("solargen_pct", "solar_dist_share_tot_elec")) {
      c("z_solar_cf", "z_ln_solcap", "z_urban")
    } else {
      c("z_wind_cf", "z_ln_windcap", "z_solar_cf", "z_ln_solcap", "z_urban")
    }
    res <- shapley_3blocks(sub, ycol,
                           blk_A = c("irt_audited_2026", "lbnl_rps_effective_target_pct"),
                           blk_B = geo_blk,
                           blk_C = c("EverDeregulated"))
    shap_rows[[length(shap_rows) + 1]] <- res %>%
      mutate(year = yr, outcome = ycol) %>%
      select(year, outcome, n, r2_total,
             r2_policy = r2_A, r2_geo = r2_B, r2_market = r2_C,
             sh_policy_pct = sh_A, sh_geo_pct = sh_B, sh_market_pct = sh_C)
  }
}
shap_df <- bind_rows(shap_rows)
write_csv(shap_df, file.path(out_dir, "hunt3_cs_yearly_shapley_r2.csv"))

cat("\n=== 1B. SHAPLEY R2 DECOMPOSITION: POLICY vs GEOGRAPHY vs MARKET (CONUS N=33) ===\n")
for (ycol in c("windgen_pct", "solargen_pct", "solar_dist_share_tot_elec", "wind_plus_solar_pct", "co2_elec_intensity_mt_per_mwh")) {
  cat("\n--- Outcome:", ycol, "---\n")
  print(shap_df %>% filter(outcome == ycol), n = 15, width = 180)
}

# =========================================================================
# PART 2: STRICT STATE + YEAR FE ERA-INTERACTED PANEL MODELS (1998-2025)
# Strict FE Discipline: ONLY | abb + year, cluster = ~abb
# =========================================================================
p98_25 <- d35 %>%
  filter(year >= 1998 & year <= 2025) %>%
  mutate(
    # Scale RPS by 10 pp so coefficients are readable ("per +10 pp RPS target")
    rps_eff_10 = lbnl_rps_effective_target_pct / 10,
    rps_bind_10 = x_rps_binding_audited / 10,
    rps_eff_10_lag1 = lbnl_rps_effective_target_pct_lag1 / 10
  )

# 2A. Unconditional Policy x Era (N = 35 Discovery states)
# Estimand: Within-state association between policy measure and outcome in each era,
# absorbing state FE and national year FE.
fe_pol_rows <- list()
pol_specs <- list(
  irt       = list(var = "irt_audited_2026", yrs = 1998:2025),
  irt_lag1  = list(var = "irt_audited_2026_lag1", yrs = 1999:2025),
  rps_eff10 = list(var = "rps_eff_10", yrs = 2000:2025),
  rps_bind10 = list(var = "rps_bind_10", yrs = 1998:2025),
  pol_elec  = list(var = "policy_count_elec_binding", yrs = 1998:2025)
)

for (pname in names(pol_specs)) {
  pvar <- pol_specs[[pname]]$var
  pyrs <- pol_specs[[pname]]$yrs
  sub_p <- p98_25 %>% filter(year %in% pyrs, !is.na(.data[[pvar]]))
  for (ycol in outcomes_cs) {
    sub_y <- sub_p %>% filter(!is.na(.data[[ycol]]))
    fml <- as.formula(paste0(ycol, " ~ i(era, ", pvar, ") | abb + year"))
    m <- feols(fml, data = sub_y, cluster = ~abb)
    ct <- as.data.frame(coeftable(m))
    ct$term <- rownames(ct)

    # Wald test: E4 (2021-2025) vs E2 (2009-2014), and E4 vs E1 (1998-2008)
    nm_e1 <- paste0("era::1998-2008:", pvar)
    nm_e2 <- paste0("era::2009-2014:", pvar)
    nm_e4 <- paste0("era::2021-2025:", pvar)
    p_e4_vs_e2 <- tryCatch({
      b <- coef(m); V <- vcov(m)
      diff <- b[nm_e4] - b[nm_e2]
      se_d <- sqrt(V[nm_e4, nm_e4] + V[nm_e2, nm_e2] - 2 * V[nm_e4, nm_e2])
      2 * pt(-abs(diff / se_d), df = 34)
    }, error = function(e) NA_real_)
    p_e4_vs_e1 <- tryCatch({
      b <- coef(m); V <- vcov(m)
      diff <- b[nm_e4] - b[nm_e1]
      se_d <- sqrt(V[nm_e4, nm_e4] + V[nm_e1, nm_e1] - 2 * V[nm_e4, nm_e1])
      2 * pt(-abs(diff / se_d), df = 34)
    }, error = function(e) NA_real_)

    fe_pol_rows[[length(fe_pol_rows) + 1]] <- ct %>%
      as_tibble() %>%
      rename(est = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`) %>%
      mutate(
        spec = pname, outcome = ycol, n_obs = nobs(m), n_states = length(unique(sub_y$abb)),
        era_lbl = str_extract(term, "\\d{4}-\\d{4}"),
        p_diff_E4_vs_E2 = round(p_e4_vs_e2, 4),
        p_diff_E4_vs_E1 = round(p_e4_vs_e1, 4)
      ) %>%
      select(spec, outcome, era_lbl, est, se, tstat, pval, n_obs, n_states, p_diff_E4_vs_E2, p_diff_E4_vs_E1)
  }
}
fe_pol_df <- bind_rows(fe_pol_rows)
write_csv(fe_pol_df, file.path(out_dir, "hunt3_twfe_policy_by_era.csv"))

cat("\n=== 2A. STRICT STATE + YEAR FE: POLICY x ERA (N=35 DISCOVERY, CLUSTER=STATE) ===\n")
for (pname in c("irt", "rps_eff10", "pol_elec")) {
  cat("\n--- Policy Measure:", pname, "---\n")
  tbl <- fe_pol_df %>%
    filter(spec == pname, outcome %in% c("windgen_pct", "solargen_pct", "solar_dist_share_tot_elec", "wind_plus_solar_pct", "coalgen_pct", "co2_elec_intensity_mt_per_mwh", "ln_co2_elec_pc")) %>%
    mutate(cell = sprintf("%+.3f (%.3f)%s", est, se, ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))))) %>%
    select(outcome, era_lbl, cell, p_diff_E4_vs_E2, p_diff_E4_vs_E1) %>%
    pivot_wider(names_from = era_lbl, values_from = cell)
  print(tbl, n = 10, width = 220)
}

# 2B. GEOGRAPHY & MARKET STRUCTURE x ERA (CONUS N=33, STRICT abb + year FE)
# Estimand: Differential within-state trajectory across eras per +1 SD of fixed
# NREL geographic endowment or Deregulation, relative to baseline era 1998-2008.
p98_25_conus <- p98_25 %>% filter(!is.na(z_wind_cf))
fe_geo_rows <- list()
fe_joint_rows <- list()

for (ycol in c("windgen_pct", "solargen_pct", "solar_dist_share_tot_elec", "wind_plus_solar_pct", "coalgen_pct", "co2_elec_intensity_mt_per_mwh", "ln_co2_elec_pc")) {
  sub_y <- p98_25_conus %>% filter(!is.na(.data[[ycol]]))

  # Geography + Dereg x Era (ref = 1998-2008)
  fml_g <- as.formula(paste0(
    ycol, " ~ i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
    "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') + ",
    "i(era, z_urban, ref='1998-2008') + i(era, EverDeregulated, ref='1998-2008') | abb + year"
  ))
  mg <- feols(fml_g, data = sub_y, cluster = ~abb)
  ctg <- as.data.frame(coeftable(mg)) %>% rownames_to_column("term") %>% as_tibble() %>%
    rename(est = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`) %>%
    mutate(outcome = ycol, model = "Geo_Market_Only", n_obs = nobs(mg), r2_within = round(r2(mg, "wr2"), 4))
  fe_geo_rows[[length(fe_geo_rows) + 1]] <- ctg

  # JOINT MODEL: Policy (IRT x Era) + Geography x Era + Dereg x Era | abb + year
  fml_j_irt <- as.formula(paste0(
    ycol, " ~ i(era, irt_audited_2026) + ",
    "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
    "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') + ",
    "i(era, z_urban, ref='1998-2008') + i(era, EverDeregulated, ref='1998-2008') | abb + year"
  ))
  mj_irt <- feols(fml_j_irt, data = sub_y, cluster = ~abb)
  ctj_irt <- as.data.frame(coeftable(mj_irt)) %>% rownames_to_column("term") %>% as_tibble() %>%
    rename(est = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`) %>%
    mutate(outcome = ycol, model = "Joint_IRT_Geo_Market", n_obs = nobs(mj_irt), r2_within = round(r2(mj_irt, "wr2"), 4))

  # JOINT MODEL with Effective RPS (2000-2025)
  sub_yrps <- sub_y %>% filter(year >= 2000, !is.na(rps_eff_10))
  fml_j_rps <- as.formula(paste0(
    ycol, " ~ i(era, rps_eff_10) + ",
    "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
    "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') + ",
    "i(era, z_urban, ref='1998-2008') + i(era, EverDeregulated, ref='1998-2008') | abb + year"
  ))
  mj_rps <- feols(fml_j_rps, data = sub_yrps, cluster = ~abb)
  ctj_rps <- as.data.frame(coeftable(mj_rps)) %>% rownames_to_column("term") %>% as_tibble() %>%
    rename(est = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`) %>%
    mutate(outcome = ycol, model = "Joint_EffRPS_Geo_Market", n_obs = nobs(mj_rps), r2_within = round(r2(mj_rps, "wr2"), 4))

  fe_joint_rows[[length(fe_joint_rows) + 1]] <- bind_rows(ctj_irt, ctj_rps)
}
fe_geo_df <- bind_rows(fe_geo_rows)
fe_joint_df <- bind_rows(fe_joint_rows)
write_csv(fe_geo_df, file.path(out_dir, "hunt3_twfe_geo_market_by_era.csv"))
write_csv(fe_joint_df, file.path(out_dir, "hunt3_twfe_joint_policy_geo_era.csv"))

cat("\n=== 2B. JOINT TWFE (abb + year FE, CONUS N=33): POLICY COEFFS CONTROLLING FOR TIME-VARYING GEOGRAPHY & MARKET ===\n")
print(fe_joint_df %>%
        filter(grepl("irt_audited_2026|rps_eff_10", term)) %>%
        mutate(era_lbl = str_extract(term, "\\d{4}-\\d{4}"),
               cell = sprintf("%+.3f (%.3f)%s", est, se, ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))))) %>%
        select(model, outcome, era_lbl, cell, r2_within) %>%
        pivot_wider(names_from = era_lbl, values_from = cell),
      n = 20, width = 220)

cat("\n=== 2C. GEOGRAPHY & MARKET RETURNS IN 2021-2025 vs 1998-2008 (FROM JOINT IRT MODEL, CONUS N=33) ===\n")
print(fe_joint_df %>%
        filter(model == "Joint_IRT_Geo_Market", grepl("2021-2025", term), !grepl("irt_audited", term)) %>%
        mutate(var = sub("^era::2021-2025:", "", term),
               cell = sprintf("%+.3f (%.3f)%s", est, se, ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))))) %>%
        select(outcome, var, cell) %>%
        pivot_wider(names_from = var, values_from = cell),
      n = 15, width = 220)

# =========================================================================
# PART 3: LONG-DIFFERENCE DECOMPOSITIONS (2000->2012, 2012->2025, 2015->2025, 2020->2025)
# Estimand: Cross-state determinants of cumulative outcome changes Delta Y_i
# across distinct technological cost eras (CONUS N=33).
# =========================================================================
windows <- list(
  "2000_2012" = c(2000, 2012),
  "2012_2025" = c(2012, 2025),
  "2015_2025" = c(2015, 2025),
  "2020_2025" = c(2020, 2025)
)

ld_coef_rows <- list()
ld_shap_rows <- list()

for (wname in names(windows)) {
  y0 <- windows[[wname]][1]
  y1 <- windows[[wname]][2]
  # For solar_dist_share_tot_elec, max year is 2024
  y1_dg <- min(y1, 2024)

  d0 <- d35 %>% filter(year == y0) %>%
    select(abb, irt0 = irt_audited_2026, rps0 = lbnl_rps_effective_target_pct,
           wind0 = windgen_pct, solar0 = solargen_pct, dg0 = solar_dist_share_tot_elec,
           ws0 = wind_plus_solar_pct, coal0 = coalgen_pct, gas0 = gasgen_pct,
           co2int0 = co2_elec_intensity_mt_per_mwh, lnco2pc0 = ln_co2_elec_pc)
  d1 <- d35 %>% filter(year == y1) %>%
    select(abb, irt1 = irt_audited_2026, rps1 = lbnl_rps_effective_target_pct,
           wind1 = windgen_pct, solar1 = solargen_pct,
           ws1 = wind_plus_solar_pct, coal1 = coalgen_pct, gas1 = gasgen_pct,
           co2int1 = co2_elec_intensity_mt_per_mwh, lnco2pc1 = ln_co2_elec_pc)
  d1_dg <- d35 %>% filter(year == y1_dg) %>% select(abb, dg1 = solar_dist_share_tot_elec)

  ld <- d0 %>%
    left_join(d1, by = "abb") %>%
    left_join(d1_dg, by = "abb") %>%
    left_join(st_z, by = "abb") %>%
    left_join(d35 %>% filter(year == 2020) %>% select(abb, EverDeregulated), by = "abb") %>%
    filter(!is.na(z_wind_cf)) %>%
    mutate(
      d_wind   = wind1 - wind0,
      d_solar  = solar1 - solar0,
      d_dg     = dg1 - dg0,
      d_ws     = ws1 - ws0,
      d_coal   = coal1 - coal0,
      d_gas    = gas1 - gas0,
      d_co2int = co2int1 - co2int0,
      d_lnco2  = lnco2pc1 - lnco2pc0,
      z_irt0   = as.numeric(scale(irt0)),
      z_d_irt  = as.numeric(scale(irt1 - irt0)),
      z_rps0   = as.numeric(scale(rps0)),
      z_d_rps  = as.numeric(scale(rps1 - rps0)),
      z_irt_end = as.numeric(scale(irt1)),
      z_rps_end = as.numeric(scale(rps1))
    )

  for (dy in c("d_wind", "d_solar", "d_dg", "d_ws", "d_coal", "d_co2int", "d_lnco2")) {
    if (sd(ld[[dy]], na.rm = TRUE) < 1e-8) next
    geo_blk <- if (dy == "d_wind") {
      c("z_wind_cf", "z_ln_windcap", "z_urban")
    } else if (dy %in% c("d_solar", "d_dg")) {
      c("z_solar_cf", "z_ln_solcap", "z_urban")
    } else {
      c("z_wind_cf", "z_ln_windcap", "z_solar_cf", "z_ln_solcap", "z_urban")
    }
    pol_blk <- c("z_irt0", "z_d_irt", "z_d_rps")

    # Shapley R2
    sh <- shapley_3blocks(ld, dy, pol_blk, geo_blk, c("EverDeregulated"))
    ld_shap_rows[[length(ld_shap_rows) + 1]] <- sh %>%
      mutate(window = wname, outcome = dy) %>%
      select(window, outcome, n, r2_total,
             r2_policy = r2_A, r2_geo = r2_B, r2_market = r2_C,
             sh_policy_pct = sh_A, sh_geo_pct = sh_B, sh_market_pct = sh_C)

    # Full OLS with HC3/HC1 robust SE (via fixest)
    fml_ld <- as.formula(paste0(dy, " ~ ", paste(c(pol_blk, geo_blk, "EverDeregulated"), collapse = " + ")))
    m_ld <- feols(fml_ld, data = ld, vcov = "HC1")
    ct_ld <- as.data.frame(coeftable(m_ld)) %>% rownames_to_column("term") %>% as_tibble() %>%
      rename(est = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`) %>%
      mutate(window = wname, outcome = dy, n = nobs(m_ld), r2 = round(r2(m_ld, "r2"), 4))
    ld_coef_rows[[length(ld_coef_rows) + 1]] <- ct_ld
  }
}

ld_shap_df <- bind_rows(ld_shap_rows)
ld_coef_df <- bind_rows(ld_coef_rows)
write_csv(ld_shap_df, file.path(out_dir, "hunt3_longdiff_shapley.csv"))
write_csv(ld_coef_df, file.path(out_dir, "hunt3_longdiff_coefs.csv"))

cat("\n=== 3A. LONG-DIFFERENCE SHAPLEY R2: POLICY vs GEOGRAPHY vs MARKET (CONUS N=33) ===\n")
print(ld_shap_df %>% arrange(outcome, window), n = 35, width = 180)

cat("\n=== 3B. LONG-DIFFERENCE KEY COEFFICIENTS (HC1 SEs, CONUS N=33) ===\n")
for (dy in c("d_wind", "d_solar", "d_dg", "d_ws", "d_co2int")) {
  cat("\n--- Long-Diff Outcome:", dy, "---\n")
  print(ld_coef_df %>%
          filter(outcome == dy, term != "(Intercept)") %>%
          mutate(cell = sprintf("%+.2f (%.2f)%s", est, se, ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))))) %>%
          select(term, window, cell) %>%
          pivot_wider(names_from = window, values_from = cell),
        n = 15, width = 200)
}
