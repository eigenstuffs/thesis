#!/usr/bin/env Rscript
# Hunt 3: Script 05 - Deep Mechanism & Robustness Checks on Discovery 35
#   1. Utility Solar 2020->2025 Inversion: Unweighted vs Pop/Gen-Weighted & Per-Capita MWh
#   2. Coal Floor & Baseline Confounding Decomposition (Base_CoalGen_Share x Era + Geo x Era | abb + year)
#   3. Clean LP-DiD & Early-Cohort sunab Event Study (abb + year FE)
#   4. Cross-Sector Falsification Test: Electric (Wind / Utility Solar / DG Solar) vs Non-Electric (Transport / Buildings / Industry CO2)
#   5. RPS Compliance Cost & Rate Dynamics in Discovery 35 (Learning-Curve Federalism Stage 1 vs Stage 2)
# Strict Quarantine: split == "discovery" ONLY (N = 35; CONUS NREL N = 33)
# Strict FE Discipline: ONLY | abb + year, cluster = ~abb.
suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs"
raw_panel <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds")
d35 <- raw_panel %>% filter(split == "discovery")
rm(raw_panel)
stopifnot(n_distinct(d35$abb) == 35, all(d35$split == "discovery"))

# Derived per-capita generation & standardized baseline variables
d35 <- d35 %>%
  mutate(
    wind_mwh_pc  = windgen_mwh / pop,
    solar_mwh_pc = solargen_mwh / pop,
    ws_mwh_pc    = (windgen_mwh + solargen_mwh) / pop,
    ln_wind_cap  = log1p(NREL_Wind_CapMW),
    ln_solar_cap = log1p(NREL_Solar_CapMW),
    era = case_when(
      year >= 1998 & year <= 2008 ~ "1998-2008",
      year >= 2009 & year <= 2014 ~ "2009-2014",
      year >= 2015 & year <= 2020 ~ "2015-2020",
      year >= 2021 & year <= 2025 ~ "2021-2025",
      TRUE ~ NA_character_
    ),
    era = factor(era, levels = c("1998-2008", "2009-2014", "2015-2020", "2021-2025")),
    rps_eff_10 = lbnl_rps_effective_target_pct / 10
  )

st_z <- d35 %>%
  filter(year == 2020) %>%
  select(abb, NREL_Wind_MeanCF, ln_wind_cap, NREL_Solar_MeanCF, ln_solar_cap, PctUrban_2020,
         Base_CoalGen_Share, Base_Ideology, pre21_Ideology, EverDeregulated, totalgen_mwh, pop) %>%
  mutate(
    z_wind_cf    = as.numeric(scale(NREL_Wind_MeanCF)),
    z_ln_windcap = as.numeric(scale(ln_wind_cap)),
    z_solar_cf   = as.numeric(scale(NREL_Solar_MeanCF)),
    z_ln_solcap  = as.numeric(scale(ln_solar_cap)),
    z_urban      = as.numeric(scale(PctUrban_2020)),
    z_base_coal  = as.numeric(scale(Base_CoalGen_Share)),
    z_wind_endow  = as.numeric(scale(z_wind_cf + z_ln_windcap)),
    z_solar_endow = as.numeric(scale(z_solar_cf + z_ln_solcap)),
    z_pre21_ideo  = as.numeric(scale(pre21_Ideology)),
    gen_wt_2020   = totalgen_mwh / mean(totalgen_mwh),
    pop_wt_2020   = pop / mean(pop)
  ) %>%
  select(abb, starts_with("z_"), gen_wt_2020, pop_wt_2020)

d35 <- d35 %>% left_join(st_z, by = "abb")

# =========================================================================
# CHECK 1: UTILITY SOLAR & WIND INVERSION BY ERA-GROWTH (UNWEIGHTED vs GEN-WEIGHTED & MWh/CAPITA)
# =========================================================================
cat("=== 1A. UTILITY SOLAR & WIND ADDITIONS BY ERA (2010->2015, 2015->2020, 2020->2025, 2022->2025) ===\n")
cat("Comparing Unweighted % Share, Gen-Weighted % Share, and Per-Capita MWh (CONUS N=33)\n\n")

win_list <- list("2010->2015" = c(2010, 2015), "2015->2020" = c(2015, 2020),
                 "2020->2025" = c(2020, 2025), "2022->2025" = c(2022, 2025))
sol_inv_rows <- list()

for (wn in names(win_list)) {
  y0 <- win_list[[wn]][1]; y1 <- win_list[[wn]][2]
  dfw <- d35 %>% filter(year == y0) %>%
    select(abb, s0 = solargen_pct, w0 = windgen_pct, sm0 = solar_mwh_pc, wm0 = wind_mwh_pc,
           smwh0 = solargen_mwh, wmwh0 = windgen_mwh, irt0 = irt_audited_2026, rps0 = lbnl_rps_effective_target_pct) %>%
    left_join(d35 %>% filter(year == y1) %>%
                select(abb, s1 = solargen_pct, w1 = windgen_pct, sm1 = solar_mwh_pc, wm1 = wind_mwh_pc,
                       smwh1 = solargen_mwh, wmwh1 = windgen_mwh, irt1 = irt_audited_2026, rps1 = lbnl_rps_effective_target_pct),
              by = "abb") %>%
    left_join(st_z, by = "abb") %>%
    filter(!is.na(z_solar_cf)) %>%
    mutate(
      d_solar_pct = s1 - s0,
      d_wind_pct  = w1 - w0,
      d_solar_pc  = sm1 - sm0,
      d_wind_pc   = wm1 - wm0,
      d_solar_twh = (smwh1 - smwh0) / 1e6,
      d_wind_twh  = (wmwh1 - wmwh0) / 1e6,
      z_irt0 = as.numeric(scale(irt0)),
      z_rps0 = as.numeric(scale(rps0)),
      z_irt1 = as.numeric(scale(irt1)),
      z_rps1 = as.numeric(scale(rps1))
    )

  # Bivariate correlations (unweighted and gen-weighted) for solar growth & wind growth
  for (tech in c("solar", "wind")) {
    dy_pct <- if (tech == "solar") "d_solar_pct" else "d_wind_pct"
    dy_pc  <- if (tech == "solar") "d_solar_pc"  else "d_wind_pc"
    geo_cf <- if (tech == "solar") "z_solar_cf"  else "z_wind_cf"
    geo_en <- if (tech == "solar") "z_solar_endow" else "z_wind_endow"

    # Unweighted bivariate OLS on z_irt0, z_rps1, geo_cf, geo_en, z_pre21_ideo
    m_irt_uw <- feols(as.formula(paste(dy_pct, "~ z_irt0")), data = dfw, vcov = "HC1")
    m_rps_uw <- feols(as.formula(paste(dy_pct, "~ z_rps1")), data = dfw, vcov = "HC1")
    m_geo_uw <- feols(as.formula(paste(dy_pct, "~", geo_cf)), data = dfw, vcov = "HC1")
    m_end_uw <- feols(as.formula(paste(dy_pct, "~", geo_en)), data = dfw, vcov = "HC1")
    m_id_uw  <- feols(as.formula(paste(dy_pct, "~ z_pre21_ideo")), data = dfw, vcov = "HC1")

    # Gen-weighted bivariate OLS (physical decarbonization weight!)
    m_irt_wt <- feols(as.formula(paste(dy_pct, "~ z_irt0")), data = dfw, weights = ~gen_wt_2020, vcov = "HC1")
    m_rps_wt <- feols(as.formula(paste(dy_pct, "~ z_rps1")), data = dfw, weights = ~gen_wt_2020, vcov = "HC1")
    m_geo_wt <- feols(as.formula(paste(dy_pct, "~", geo_cf)), data = dfw, weights = ~gen_wt_2020, vcov = "HC1")
    m_id_wt  <- feols(as.formula(paste(dy_pct, "~ z_pre21_ideo")), data = dfw, weights = ~gen_wt_2020, vcov = "HC1")

    # Per-capita MWh growth (unweighted)
    m_irt_pc <- feols(as.formula(paste(dy_pc, "~ z_irt0")), data = dfw, vcov = "HC1")
    m_geo_pc <- feols(as.formula(paste(dy_pc, "~", geo_en)), data = dfw, vcov = "HC1")

    # Share of total TWh additions in Discovery 35 coming from No-RPS (rps1 == 0) and Conservative (pre21_Ideology > 0) states
    d_twh_col <- if (tech == "solar") dfw$d_solar_twh else dfw$d_wind_twh
    tot_twh <- sum(d_twh_col, na.rm = TRUE)
    pct_twh_norps <- round(100 * sum(d_twh_col[dfw$rps1 == 0], na.rm = TRUE) / tot_twh, 1)
    pct_twh_red   <- round(100 * sum(d_twh_col[dfw$z_pre21_ideo > 0], na.rm = TRUE) / tot_twh, 1)

    sol_inv_rows[[length(sol_inv_rows) + 1]] <- tibble(
      tech = tech, window = wn, tot_d_twh = round(tot_twh, 1),
      pct_twh_norps = pct_twh_norps, pct_twh_red = pct_twh_red,
      r_irt0_uw = round(cor(dfw[[dy_pct]], dfw$z_irt0), 3),
      p_irt0_uw = round(coeftable(m_irt_uw)[2, 4], 4),
      r_rps1_uw = round(cor(dfw[[dy_pct]], dfw$z_rps1), 3),
      p_rps1_uw = round(coeftable(m_rps_uw)[2, 4], 4),
      r_cf_uw   = round(cor(dfw[[dy_pct]], dfw[[geo_cf]]), 3),
      p_cf_uw   = round(coeftable(m_geo_uw)[2, 4], 4),
      r_end_uw  = round(cor(dfw[[dy_pct]], dfw[[geo_en]]), 3),
      r_ideo_uw = round(cor(dfw[[dy_pct]], dfw$z_pre21_ideo), 3),
      b_irt0_genwt = round(coeftable(m_irt_wt)[2, 1], 2),
      p_irt0_genwt = round(coeftable(m_irt_wt)[2, 4], 4),
      b_cf_genwt   = round(coeftable(m_geo_wt)[2, 1], 2),
      p_cf_genwt   = round(coeftable(m_geo_wt)[2, 4], 4),
      b_ideo_genwt = round(coeftable(m_id_wt)[2, 1], 2),
      p_ideo_genwt = round(coeftable(m_id_wt)[2, 4], 4),
      b_irt0_pc    = round(coeftable(m_irt_pc)[2, 1], 3),
      p_irt0_pc    = round(coeftable(m_irt_pc)[2, 4], 4),
      b_end_pc     = round(coeftable(m_geo_pc)[2, 1], 3),
      p_end_pc     = round(coeftable(m_geo_pc)[2, 4], 4)
    )
  }
}
sol_inv_df <- bind_rows(sol_inv_rows)
write_csv(sol_inv_df, file.path(out_dir, "hunt3_solar_wind_growth_inversion.csv"))

print(sol_inv_df %>% select(tech, window, tot_d_twh, pct_twh_norps, pct_twh_red,
                            r_irt0_uw, p_irt0_uw, r_cf_uw, p_cf_uw, r_ideo_uw), width = 200)
cat("\nGen-weighted & Per-Capita MWh slopes:\n")
print(sol_inv_df %>% select(tech, window, b_irt0_genwt, p_irt0_genwt, b_cf_genwt, p_cf_genwt,
                            b_ideo_genwt, p_ideo_genwt, b_irt0_pc, p_irt0_pc, b_end_pc, p_end_pc), width = 200)

# Also compute ALL Discovery 35 (incl AK, HI) TWh share from Non-RPS & Red states in 2010->2015, 2015->2020, 2020->2025
cat("\n=== 1B. PHYSICAL TWh ADDITIONS IN ALL DISCOVERY 35 (N=35): NON-RPS & RED STATE SHARES ===\n")
twh35_rows <- list()
for (wn in names(win_list)) {
  y0 <- win_list[[wn]][1]; y1 <- win_list[[wn]][2]
  sub <- d35 %>% filter(year == y0) %>%
    select(abb, sm0 = solargen_mwh, wm0 = windgen_mwh) %>%
    left_join(d35 %>% filter(year == y1) %>%
                select(abb, sm1 = solargen_mwh, wm1 = windgen_mwh, rps1 = lbnl_rps_effective_target_pct,
                       irt1 = irt_audited_2026, pre21_Ideology), by = "abb") %>%
    mutate(
      d_sol_twh = (sm1 - sm0) / 1e6,
      d_wnd_twh = (wm1 - wm0) / 1e6,
      d_ws_twh  = d_sol_twh + d_wnd_twh,
      is_norps  = rps1 == 0,
      is_red    = pre21_Ideology > 0
    )
  twh35_rows[[length(twh35_rows) + 1]] <- tibble(
    window = wn,
    d_wind_twh = round(sum(sub$d_wnd_twh), 1),
    wind_pct_norps = round(100 * sum(sub$d_wnd_twh[sub$is_norps]) / sum(sub$d_wnd_twh), 1),
    wind_pct_red   = round(100 * sum(sub$d_wnd_twh[sub$is_red]) / sum(sub$d_wnd_twh), 1),
    d_solar_twh = round(sum(sub$d_sol_twh), 1),
    solar_pct_norps = round(100 * sum(sub$d_sol_twh[sub$is_norps]) / sum(sub$d_sol_twh), 1),
    solar_pct_red   = round(100 * sum(sub$d_sol_twh[sub$is_red]) / sum(sub$d_sol_twh), 1),
    d_ws_twh = round(sum(sub$d_ws_twh), 1),
    ws_pct_norps = round(100 * sum(sub$d_ws_twh[sub$is_norps]) / sum(sub$d_ws_twh), 1),
    ws_pct_red   = round(100 * sum(sub$d_ws_twh[sub$is_red]) / sum(sub$d_ws_twh), 1)
  )
}
twh35_df <- bind_rows(twh35_rows)
print(twh35_df, width = 200)
write_csv(twh35_df, file.path(out_dir, "hunt3_d35_twh_additions_shares.csv"))

# =========================================================================
# CHECK 2: COAL FLOOR DECOMPOSITION IN STRICT abb + year FE (N=35 & CONUS 33)
# Does controlling for i(era, z_base_coal) resolve the apparent positive policy
# coefficient on coalgen_pct & co2_elec_intensity?
# =========================================================================
cat("\n=== 2. COAL-FLOOR & GEOGRAPHY DECOMPOSITION IN STRICT abb + year FE (1998-2025) ===\n")
p_coal <- d35 %>% filter(year >= 1998 & year <= 2025, !is.na(z_wind_cf))
coal_dec_rows <- list()

for (ycol in c("coalgen_pct", "co2_elec_intensity_mt_per_mwh", "ln_co2_elec_pc", "windgen_pct", "solargen_pct")) {
  # Model 1: Pure Policy x Era | abb + year (CONUS 33 for exact comparison)
  m1 <- feols(as.formula(paste0(ycol, " ~ i(era, irt_audited_2026) | abb + year")), data = p_coal, cluster = ~abb)
  # Model 2: Policy x Era + Base_Coal x Era | abb + year
  m2 <- feols(as.formula(paste0(ycol, " ~ i(era, irt_audited_2026) + i(era, z_base_coal, ref='1998-2008') | abb + year")),
              data = p_coal, cluster = ~abb)
  # Model 3: Policy x Era + Base_Coal x Era + NREL Geo x Era | abb + year
  m3 <- feols(as.formula(paste0(
    ycol, " ~ i(era, irt_audited_2026) + i(era, z_base_coal, ref='1998-2008') + ",
    "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
    "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') | abb + year"
  )), data = p_coal, cluster = ~abb)

  for (m_info in list(list(m = m1, nm = "1_Unconditional"),
                      list(m = m2, nm = "2_Plus_BaseCoal_x_Era"),
                      list(m = m3, nm = "3_Plus_BaseCoal_and_Geo_x_Era"))) {
    ct <- as.data.frame(coeftable(m_info$m)) %>% rownames_to_column("term") %>% as_tibble() %>%
      filter(grepl("irt_audited_2026", term)) %>%
      rename(est = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`) %>%
      mutate(outcome = ycol, spec = m_info$nm, era_lbl = str_extract(term, "\\d{4}-\\d{4}"),
             wr2 = round(r2(m_info$m, "wr2"), 4))
    coal_dec_rows[[length(coal_dec_rows) + 1]] <- ct
  }
}
coal_dec_df <- bind_rows(coal_dec_rows)
write_csv(coal_dec_df, file.path(out_dir, "hunt3_twfe_coal_floor_decomposition.csv"))

print(coal_dec_df %>%
        mutate(cell = sprintf("%+.3f (%.3f)%s", est, se, ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))))) %>%
        select(outcome, spec, wr2, era_lbl, cell) %>%
        pivot_wider(names_from = era_lbl, values_from = cell),
      n = 20, width = 220)

# =========================================================================
# CHECK 3: CLEAN LP-DiD (Dube et al. 2023) FOR BINDING RPS ADOPTION (DISCOVERY 35)
# Estimand: Dynamic clean-control ATT of adopting a binding RPS (first yr x_rps_binding_audited > 0)
# on Delta_{t+h} Y_i = Y_{i,t+h} - Y_{i,t-1}, restricting controls to not-yet-treated through t+h.
# Strict FE: year FE only on first-differenced outcomes (equivalent to abb + year FE in levels!).
# =========================================================================
cat("\n=== 3. CLEAN LP-DiD (Dube et al. 2023) FOR BINDING RPS ADOPTION (DISCOVERY 35) ===\n")
rps_first <- d35 %>%
  filter(year >= 1998 & year <= 2025) %>%
  group_by(abb) %>%
  summarise(first_rps = ifelse(any(x_rps_binding_audited > 0), min(year[x_rps_binding_audited > 0]), 9999L),
            .groups = "drop")

p_lp <- d35 %>%
  filter(year >= 1998 & year <= 2025) %>%
  left_join(rps_first, by = "abb") %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    D_it = as.integer(year >= first_rps),
    d_D  = D_it - dplyr::lag(D_it, 1)
  ) %>%
  ungroup()

lp_rows <- list()
horizons <- c(-4, -3, -2, 0, 2, 4, 6, 8, 10, 12, 15)
lp_outcomes <- c("windgen_pct", "solargen_pct", "solar_dist_share_tot_elec", "coalgen_pct", "co2_elec_intensity_mt_per_mwh", "ln_co2_elec_pc")

for (ycol in lp_outcomes) {
  for (h in horizons) {
    df_h <- p_lp %>%
      arrange(abb, year) %>%
      group_by(abb) %>%
      mutate(
        y_base = dplyr::lag(.data[[ycol]], 1),
        y_h    = if (h >= 0) dplyr::lead(.data[[ycol]], h) else dplyr::lag(.data[[ycol]], abs(h)),
        dy_h   = y_h - y_base,
        # Clean control condition (Dube et al. 2023): either newly treated at t (d_D == 1)
        # OR never treated up through t + max(h, 0) (first_rps > year + max(h, 0))
        clean_sample = (d_D == 1) | (first_rps > (year + max(h, 0)))
      ) %>%
      ungroup() %>%
      filter(clean_sample, !is.na(dy_h), !is.na(d_D))

    if (sum(df_h$d_D == 1) < 5) next
    m_h <- feols(dy_h ~ d_D | year, data = df_h, cluster = ~abb)
    ct_h <- coeftable(m_h)[1, ]
    lp_rows[[length(lp_rows) + 1]] <- tibble(
      outcome = ycol, h = h, n_obs = nobs(m_h), n_tr_events = sum(df_h$d_D == 1),
      est = round(ct_h[1], 3), se = round(ct_h[2], 3), pval = round(ct_h[4], 4)
    )
  }
}
lp_df <- bind_rows(lp_rows)
write_csv(lp_df, file.path(out_dir, "hunt3_lpdid_rps.csv"))

print(lp_df %>%
        filter(h %in% c(-4, -2, 0, 4, 8, 10, 12, 15)) %>%
        mutate(cell = sprintf("%+.2f (%.2f)%s", est, se, ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))))) %>%
        select(outcome, h, cell) %>%
        pivot_wider(names_from = h, values_from = cell),
      n = 15, width = 220)

# =========================================================================
# CHECK 4: CROSS-SECTOR FALSIFICATION TEST (ELECTRIC vs NON-ELECTRIC SECTORS, 1998-2024)
# Theory prediction: Inversion occurs ONLY where clean tech crossed grid parity (Wind, then Utility Solar).
# In sectors WITHOUT unsubsidized parity (DG solar, Transport CO2, Building CO2, Industry CO2),
# policy & ideology should NOT invert (either stay policy-driven or show persistent divergence/null).
# =========================================================================
cat("\n=== 4. CROSS-SECTOR FALSIFICATION: ELECTRIC vs TRANSPORT / BUILDINGS / INDUSTRY CO2 (1998-2024, N=35) ===\n")
p_sec <- d35 %>% filter(year >= 1998 & year <= 2024)
sec_outcomes <- c("ln_co2_elec_pc", "ln_co2_trans_pc", "ln_co2_bldg_pc", "ln_co2_ind_pc", "ln_co2_nonelec_pc", "ln_co2_total_pc")

# 4A. Cross-sectional correlation with IRT & Ideology in 2005, 2015, 2024
sec_cs_rows <- list()
for (yr in c(2005, 2015, 2024)) {
  sub <- p_sec %>% filter(year == yr)
  for (ycol in sec_outcomes) {
    ct1 <- cor.test(sub[[ycol]], sub$irt_audited_2026)
    ct2 <- cor.test(sub[[ycol]], sub$pre21_Ideology)
    sec_cs_rows[[length(sec_cs_rows) + 1]] <- tibble(
      year = yr, outcome = ycol,
      r_irt = round(unname(ct1$estimate), 3), p_irt = round(ct1$p.value, 4),
      r_ideo = round(unname(ct2$estimate), 3), p_ideo = round(ct2$p.value, 4)
    )
  }
}
sec_cs_df <- bind_rows(sec_cs_rows)
write_csv(sec_cs_df, file.path(out_dir, "hunt3_sector_falsification_cs.csv"))
print(sec_cs_df %>%
        mutate(cell = sprintf("IRT:%+.2f%s | Ideo:%+.2f%s",
                              r_irt, ifelse(p_irt < 0.01, "***", ifelse(p_irt < 0.05, "**", ifelse(p_irt < 0.1, "*", ""))),
                              r_ideo, ifelse(p_ideo < 0.01, "***", ifelse(p_ideo < 0.05, "**", ifelse(p_ideo < 0.1, "*", ""))))) %>%
        select(outcome, year, cell) %>%
        pivot_wider(names_from = year, values_from = cell),
      width = 200)

# 4B. Strict abb + year FE: Policy (IRT) x Era on Sectoral Log CO2 per Capita (1998-2024, N=35)
sec_fe_rows <- list()
for (ycol in sec_outcomes) {
  m <- feols(as.formula(paste0(ycol, " ~ i(era, irt_audited_2026) | abb + year")), data = p_sec, cluster = ~abb)
  ct <- as.data.frame(coeftable(m)) %>% rownames_to_column("term") %>% as_tibble() %>%
    rename(est = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`) %>%
    mutate(outcome = ycol, era_lbl = str_extract(term, "\\d{4}-\\d{4}"))
  sec_fe_rows[[length(sec_fe_rows) + 1]] <- ct
}
sec_fe_df <- bind_rows(sec_fe_rows)
write_csv(sec_fe_df, file.path(out_dir, "hunt3_sector_falsification_twfe.csv"))

cat("\nStrict abb + year FE: IRT x Era on Sectoral Log CO2 per Capita (1998-2024, N=35):\n")
print(sec_fe_df %>%
        mutate(cell = sprintf("%+.3f (%.3f)%s", est, se, ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))))) %>%
        select(outcome, era_lbl, cell) %>%
        pivot_wider(names_from = era_lbl, values_from = cell),
      width = 200)

# 4C. Sectoral CO2 Accounting 2005->2015 vs 2015->2024 by 2010 Policy Tertiles (MMT & %)
grp10 <- d35 %>% filter(year == 2010) %>%
  mutate(pol10 = factor(ntile(irt_audited_2026, 3), levels = 1:3, labels = c("Low_Pol10", "Mid_Pol10", "High_Pol10"))) %>%
  select(abb, pol10)

sec_acc <- d35 %>%
  filter(year %in% c(2005, 2015, 2024)) %>%
  left_join(grp10, by = "abb") %>%
  group_by(pol10, year) %>%
  summarise(
    elec_mmt  = round(sum(co2seds_TEEIE, na.rm = TRUE), 1),
    trans_mmt = round(sum(co2seds_TEACE, na.rm = TRUE), 1),
    bldg_mmt  = round(sum(co2seds_TERCE + co2seds_TECCE, na.rm = TRUE), 1),
    ind_mmt   = round(sum(co2seds_TEICE, na.rm = TRUE), 1),
    tot_mmt   = round(sum(co2seds_TETCE, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = year, values_from = c(elec_mmt, trans_mmt, bldg_mmt, ind_mmt, tot_mmt)) %>%
  mutate(
    pct_elec_05_24  = round(100 * (elec_mmt_2024 - elec_mmt_2005) / elec_mmt_2005, 1),
    pct_trans_05_24 = round(100 * (trans_mmt_2024 - trans_mmt_2005) / trans_mmt_2005, 1),
    pct_bldg_05_24  = round(100 * (bldg_mmt_2024 - bldg_mmt_2005) / bldg_mmt_2005, 1),
    pct_ind_05_24   = round(100 * (ind_mmt_2024 - ind_mmt_2005) / ind_mmt_2005, 1),
    pct_tot_05_24   = round(100 * (tot_mmt_2024 - tot_mmt_2005) / tot_mmt_2005, 1),
    pct_trans_15_24 = round(100 * (trans_mmt_2024 - trans_mmt_2015) / trans_mmt_2015, 1),
    pct_elec_15_24  = round(100 * (elec_mmt_2024 - elec_mmt_2015) / elec_mmt_2015, 1)
  )
cat("\nSectoral SEDS CO2 % Change (2005->2024 & 2015->2024) by 2010 Policy Tertile (Discovery 35):\n")
print(sec_acc %>% select(pol10, pct_elec_05_24, pct_elec_15_24, pct_trans_05_24, pct_trans_15_24, pct_bldg_05_24, pct_ind_05_24, pct_tot_05_24), width = 200)
write_csv(sec_acc, file.path(out_dir, "hunt3_sector_co2_accounting.csv"))

# =========================================================================
# CHECK 5: LEARNING-CURVE FEDERALISM COST SIDE — RPS COMPLIANCE COSTS & REAL ELECTRICITY PRICES (D35)
# =========================================================================
cat("\n=== 5. RPS COMPLIANCE COSTS (% OF RETAIL BILL) & REAL ELECTRICITY PRICES BY ERA (DISCOVERY 35) ===\n")
cost_era <- d35 %>%
  filter(!is.na(lbnl_rps_cost_pct_bill), year >= 2007 & year <= 2025) %>%
  mutate(era_c = case_when(year <= 2012 ~ "2007-2012", year <= 2016 ~ "2013-2016",
                           year <= 2020 ~ "2017-2020", TRUE ~ "2021-2025")) %>%
  group_by(era_c) %>%
  summarise(
    n_obs = n(), n_states = n_distinct(abb),
    mean_cost_pct = round(mean(lbnl_rps_cost_pct_bill), 2),
    med_cost_pct  = round(median(lbnl_rps_cost_pct_bill), 2),
    p75_cost_pct  = round(quantile(lbnl_rps_cost_pct_bill, 0.75), 2),
    max_cost_pct  = round(max(lbnl_rps_cost_pct_bill), 2),
    .groups = "drop"
  )
print(cost_era)

# Real residential electricity prices by 2010 policy tertile (2005, 2015, 2025)
price_era <- d35 %>%
  filter(year %in% c(2005, 2010, 2015, 2020, 2025)) %>%
  left_join(grp10, by = "abb") %>%
  group_by(pol10, year) %>%
  summarise(
    p_res_real24 = round(mean(electricityprice_res_real2024, na.rm = TRUE), 2),
    p_all_real24 = round(mean(electricityprice_real2024, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = year, values_from = c(p_res_real24, p_all_real24))
cat("\nReal Electricity Prices (2024 cents/kWh) by 2010 Policy Tertile:\n")
print(price_era, width = 200)
write_csv(price_era, file.path(out_dir, "hunt3_price_divergence_d35.csv"))
