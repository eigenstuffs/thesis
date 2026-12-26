#!/usr/bin/env Rscript
# Hunt 3: Script 04 - Coal Retirement & Emissions Reduction Accounting (2005-2025),
# Deregulation/Merchant Interaction, and Staggered RPS Event Studies (sunab) on Discovery 35.
# Strict Quarantine: split == "discovery" ONLY (N = 35 states; CONUS NREL N = 33 states)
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

# =========================================================================
# PART 1: COAL RETIREMENT & EMISSIONS REDUCTION ACCOUNTING (2005->2015 vs 2015->2025)
# =========================================================================
# Assign Discovery 35 states to groups by:
#   (A) 2010 IRT tertiles (pre-2015 policy regime, clean ex-ante grouping)
#   (B) 2015 IRT tertiles
#   (C) Pre-2015 Binding RPS (lbnl_rps_effective_target_pct in 2014 > 0 vs == 0)
#   (D) pre21_Ideology tertiles (Blue / Purple / Red)
grp_meta <- d35 %>%
  filter(year == 2010) %>%
  select(abb, irt_2010 = irt_audited_2026) %>%
  left_join(d35 %>% filter(year == 2014) %>% select(abb, rps_2014 = lbnl_rps_effective_target_pct), by = "abb") %>%
  left_join(d35 %>% filter(year == 2015) %>% select(abb, irt_2015 = irt_audited_2026), by = "abb") %>%
  left_join(d35 %>% filter(year == 2020) %>% select(abb, pre21_Ideology, EverDeregulated, Base_CoalGen_Share), by = "abb") %>%
  mutate(
    irt10_tertile = factor(ntile(irt_2010, 3), levels = 1:3, labels = c("Low_Policy_2010", "Mid_Policy_2010", "High_Policy_2010")),
    irt15_tertile = factor(ntile(irt_2015, 3), levels = 1:3, labels = c("Low_Policy_2015", "Mid_Policy_2015", "High_Policy_2015")),
    rps14_grp     = ifelse(rps_2014 > 0, "Binding_RPS_2014", "No_RPS_2014"),
    ideo_tertile  = factor(ntile(pre21_Ideology, 3), levels = 1:3, labels = c("Blue_Liberal", "Purple_Mid", "Red_Conservative"))
  )

cat("=== 1A. GROUP MEMBERSHIP CHECK ON DISCOVERY 35 ===\n")
for (gcol in c("irt10_tertile", "irt15_tertile", "rps14_grp", "ideo_tertile")) {
  cat("\nGrouping:", gcol, "\n")
  print(grp_meta %>% group_by(.data[[gcol]]) %>% summarise(n = n(), states = paste(sort(abb), collapse=","), .groups="drop"))
}

# Build accounting table helper for any state grouping and two benchmark years (y0 -> y1)
run_accounting <- function(df_panel, meta_df, grp_col, y0, y1, label) {
  s0 <- df_panel %>% filter(year == y0) %>%
    select(abb, co2_0 = co2_elec_mt, gen_0 = totalgen_mwh, coal_0 = coalgen_pct, gas_0 = gasgen_pct,
           wind_0 = windgen_pct, solar_0 = solargen_pct, ws_0 = wind_plus_solar_pct,
           int_0 = co2_elec_intensity_mt_per_mwh, lnco2pc_0 = ln_co2_elec_pc,
           lnsales_0 = ln_sales_pc, lngts_0 = ln_gen_to_sales, lnint_0 = ln_co2_per_mwh,
           co2tot_0 = co2totaleia_mmt, pop_0 = pop)
  # Note: co2totaleia_mmt ends in 2024; handle gracefully if y1 == 2025
  s1 <- df_panel %>% filter(year == y1) %>%
    select(abb, co2_1 = co2_elec_mt, gen_1 = totalgen_mwh, coal_1 = coalgen_pct, gas_1 = gasgen_pct,
           wind_1 = windgen_pct, solar_1 = solargen_pct, ws_1 = wind_plus_solar_pct,
           int_1 = co2_elec_intensity_mt_per_mwh, lnco2pc_1 = ln_co2_elec_pc,
           lnsales_1 = ln_sales_pc, lngts_1 = ln_gen_to_sales, lnint_1 = ln_co2_per_mwh,
           pop_1 = pop)
  s1_tot <- df_panel %>% filter(year == min(y1, 2024)) %>% select(abb, co2tot_1 = co2totaleia_mmt)

  acc <- meta_df %>%
    left_join(s0, by = "abb") %>%
    left_join(s1, by = "abb") %>%
    left_join(s1_tot, by = "abb") %>%
    mutate(
      d_co2_mmt = (co2_1 - co2_0) / 1e6,
      pct_co2_st = 100 * (co2_1 - co2_0) / co2_0,
      d_coal = coal_1 - coal_0,
      d_gas  = gas_1 - gas_0,
      d_wind = wind_1 - wind_0,
      d_solar = solar_1 - solar_0,
      d_ws   = ws_1 - ws_0,
      d_int  = int_1 - int_0,
      pct_int = 100 * (int_1 - int_0) / int_0,
      d_lnco2pc = lnco2pc_1 - lnco2pc_0,
      d_lnsales = lnsales_1 - lnsales_0,
      d_lngts   = lngts_1 - lngts_0,
      d_lnint   = lnint_1 - lnint_0,
      d_co2tot_mmt = co2tot_1 - co2tot_0
    )

  tot_d_co2 <- sum(acc$d_co2_mmt, na.rm = TRUE)
  tot_d_co2tot <- sum(acc$d_co2tot_mmt, na.rm = TRUE)

  acc %>%
    group_by(group = as.character(.data[[grp_col]])) %>%
    summarise(
      grouping = grp_col,
      window = label,
      n_states = n(),
      co2_start_mmt = round(sum(co2_0)/1e6, 1),
      co2_end_mmt   = round(sum(co2_1)/1e6, 1),
      d_co2_mmt     = round(sum(d_co2_mmt), 1),
      share_of_d35_cut_pct = round(100 * sum(d_co2_mmt) / tot_d_co2, 1),
      agg_pct_co2_cut = round(100 * (sum(co2_1) - sum(co2_0)) / sum(co2_0), 1),
      mean_st_pct_co2_cut = round(mean(pct_co2_st), 1),
      mean_d_coal_pp  = round(mean(d_coal), 1),
      mean_d_gas_pp   = round(mean(d_gas), 1),
      mean_d_wind_pp  = round(mean(d_wind), 1),
      mean_d_solar_pp = round(mean(d_solar), 1),
      mean_d_ws_pp    = round(mean(d_ws), 1),
      mean_d_int_t_mwh = round(mean(d_int), 3),
      agg_int_start   = round(sum(co2_0) / sum(gen_0), 3),
      agg_int_end     = round(sum(co2_1) / sum(gen_1), 3),
      mean_d_lnco2pc  = round(mean(d_lnco2pc), 3),
      mean_d_lnsales  = round(mean(d_lnsales), 3),
      mean_d_lngts    = round(mean(d_lngts), 3),
      mean_d_lnint    = round(mean(d_lnint), 3),
      d_allsec_co2_mmt = round(sum(d_co2tot_mmt), 1),
      agg_pct_allsec_cut = round(100 * sum(d_co2tot_mmt) / sum(co2tot_0), 1),
      .groups = "drop"
    )
}

acc_all <- bind_rows(
  lapply(c("irt10_tertile", "irt15_tertile", "rps14_grp", "ideo_tertile"), function(g) {
    bind_rows(
      run_accounting(d35, grp_meta, g, 2005, 2015, "2005->2015"),
      run_accounting(d35, grp_meta, g, 2015, 2025, "2015->2025"),
      run_accounting(d35, grp_meta, g, 2005, 2025, "2005->2025")
    )
  })
)
write_csv(acc_all, file.path(out_dir, "hunt3_coal_emissions_accounting.csv"))

cat("\n=== 1B. ELECTRIC CO2 & GENERATION MIX ACCOUNTING BY 2010 POLICY TERTILES (DISCOVERY 35) ===\n")
print(acc_all %>% filter(grouping == "irt10_tertile") %>%
        select(window, group, n_states, co2_start_mmt, d_co2_mmt, share_of_d35_cut_pct, agg_pct_co2_cut,
               mean_d_coal_pp, mean_d_gas_pp, mean_d_wind_pp, mean_d_solar_pp, mean_d_ws_pp, mean_d_int_t_mwh),
      n = 15, width = 220)

cat("\n=== 1C. KAYA-TRADE DECOMPOSITION & ALL-SECTOR CO2 BY 2010 POLICY TERTILES ===\n")
print(acc_all %>% filter(grouping == "irt10_tertile") %>%
        select(window, group, mean_d_lnco2pc, mean_d_lnsales, mean_d_lngts, mean_d_lnint, d_allsec_co2_mmt, agg_pct_allsec_cut),
      n = 15, width = 200)

cat("\n=== 1D. ELECTRIC CO2 & GENERATION MIX ACCOUNTING BY 2015 POLICY TERTILES ===\n")
print(acc_all %>% filter(grouping == "irt15_tertile") %>%
        select(window, group, n_states, co2_start_mmt, d_co2_mmt, share_of_d35_cut_pct, agg_pct_co2_cut,
               mean_d_coal_pp, mean_d_gas_pp, mean_d_wind_pp, mean_d_solar_pp, mean_d_ws_pp, mean_d_int_t_mwh),
      n = 15, width = 220)

cat("\n=== 1E. ELECTRIC CO2 & GENERATION MIX ACCOUNTING BY PRE-2015 BINDING RPS (YES vs NO) ===\n")
print(acc_all %>% filter(grouping == "rps14_grp") %>%
        select(window, group, n_states, co2_start_mmt, d_co2_mmt, share_of_d35_cut_pct, agg_pct_co2_cut,
               mean_d_coal_pp, mean_d_gas_pp, mean_d_wind_pp, mean_d_solar_pp, mean_d_ws_pp, mean_d_int_t_mwh),
      n = 15, width = 220)

cat("\n=== 1F. ELECTRIC CO2 & GENERATION MIX ACCOUNTING BY STATE IDEOLOGY (BLUE / PURPLE / RED) ===\n")
print(acc_all %>% filter(grouping == "ideo_tertile") %>%
        select(window, group, n_states, co2_start_mmt, d_co2_mmt, share_of_d35_cut_pct, agg_pct_co2_cut,
               mean_d_coal_pp, mean_d_gas_pp, mean_d_wind_pp, mean_d_solar_pp, mean_d_ws_pp, mean_d_int_t_mwh),
      n = 15, width = 220)

# Statistical test: Does state-level CO2 cut or intensity drop correlate with 2010 IRT in 2005->2015 vs 2015->2025?
cat("\n=== 1G. CONTINUOUS REGRESSION TESTS: DELTA OUTCOME ON 2010 IRT & 2014 RPS (2005->2015 vs 2015->2025, N=35) ===\n")
reg_acc_rows <- list()
for (w in list(c(2005, 2015), c(2015, 2025), c(2005, 2025))) {
  y0 <- w[1]; y1 <- w[2]
  df_w <- d35 %>% filter(year == y0) %>%
    select(abb, co2_0 = co2_elec_mt, coal_0 = coalgen_pct, ws_0 = wind_plus_solar_pct,
           wind_0 = windgen_pct, solar_0 = solargen_pct, int_0 = co2_elec_intensity_mt_per_mwh,
           lnco2pc_0 = ln_co2_elec_pc) %>%
    left_join(d35 %>% filter(year == y1) %>%
                select(abb, co2_1 = co2_elec_mt, coal_1 = coalgen_pct, ws_1 = wind_plus_solar_pct,
                       wind_1 = windgen_pct, solar_1 = solargen_pct, int_1 = co2_elec_intensity_mt_per_mwh,
                       lnco2pc_1 = ln_co2_elec_pc), by = "abb") %>%
    left_join(grp_meta, by = "abb") %>%
    mutate(
      pct_co2 = 100 * (co2_1 - co2_0) / co2_0,
      d_co2_mmt = (co2_1 - co2_0) / 1e6,
      d_coal = coal_1 - coal_0,
      d_ws   = ws_1 - ws_0,
      d_wind = wind_1 - wind_0,
      d_solar = solar_1 - solar_0,
      d_int  = int_1 - int_0,
      d_lnco2pc = lnco2pc_1 - lnco2pc_0,
      z_irt10 = as.numeric(scale(irt_2010)),
      z_ideo  = as.numeric(scale(pre21_Ideology))
    )
  for (dv in c("pct_co2", "d_co2_mmt", "d_lnco2pc", "d_int", "d_coal", "d_ws", "d_wind", "d_solar")) {
    m1 <- feols(as.formula(paste(dv, "~ z_irt10")), data = df_w, vcov = "HC1")
    m2 <- feols(as.formula(paste(dv, "~ z_ideo")), data = df_w, vcov = "HC1")
    ct1 <- coeftable(m1)[2, ]
    ct2 <- coeftable(m2)[2, ]
    reg_acc_rows[[length(reg_acc_rows) + 1]] <- tibble(
      window = paste0(y0, "->", y1), outcome = dv,
      beta_z_irt10 = round(ct1[1], 3), se_irt10 = round(ct1[2], 3), p_irt10 = round(ct1[4], 4),
      beta_z_ideo  = round(ct2[1], 3), se_ideo  = round(ct2[2], 3), p_ideo  = round(ct2[4], 4)
    )
  }
}
reg_acc_df <- bind_rows(reg_acc_rows)
print(reg_acc_df, n = 30, width = 180)
write_csv(reg_acc_df, file.path(out_dir, "hunt3_accounting_continuous_tests.csv"))

# =========================================================================
# PART 2: BONUS TEST - DEREGULATION / MERCHANT MARKET ACCESS x GEOGRAPHY x ERA
# =========================================================================
cat("\n=== 2A. POSITIVITY / OVERLAP CHECK FOR DEREGULATION & IPP SHARE IN DISCOVERY 35 ===\n")
dereg_chk <- d35 %>%
  filter(year == 2020) %>%
  select(abb, EverDeregulated, pre21_Dereg, Gen_IPP_Share, lbnl_rps_effective_target_pct,
         irt_audited_2026, NREL_Wind_MeanCF, NREL_Wind_CapMW, NREL_Solar_MeanCF, NREL_Solar_CapMW,
         windgen_pct, solargen_pct) %>%
  left_join(d35 %>% filter(year == 2025) %>% select(abb, wind_25 = windgen_pct, solar_25 = solargen_pct, ws_25 = wind_plus_solar_pct), by = "abb") %>%
  left_join(d35 %>% filter(year == 2005) %>% select(abb, ipp_05 = Gen_IPP_Share), by = "abb")

cat("Cross-tab EverDeregulated x Binding RPS (2020):\n")
print(table(EverDereg = dereg_chk$EverDeregulated, HasRPS2020 = dereg_chk$lbnl_rps_effective_target_pct > 0))
cat("Non-RPS & EverDeregulated==1 states:", paste(dereg_chk$abb[dereg_chk$EverDeregulated == 1 & dereg_chk$lbnl_rps_effective_target_pct == 0], collapse=", "), "\n")
cat("Non-RPS & High IPP (>20% in 2020) states:", paste(dereg_chk$abb[dereg_chk$lbnl_rps_effective_target_pct == 0 & dereg_chk$Gen_IPP_Share > 20], collapse=", "), "\n")
cat("Non-RPS & Low IPP (<=20% in 2020) states:", paste(dereg_chk$abb[dereg_chk$lbnl_rps_effective_target_pct == 0 & dereg_chk$Gen_IPP_Share <= 20], collapse=", "), "\n")

# Compare Non-RPS states with High vs Low IPP share (2005 baseline and 2020)
cat("\nNon-RPS States (N=17) breakdown by 2020 IPP Share (>20% vs <=20%):\n")
print(dereg_chk %>%
        filter(lbnl_rps_effective_target_pct == 0) %>%
        mutate(ipp_grp = ifelse(Gen_IPP_Share > 20, "High_IPP (>20%)", "Low_IPP (<=20%)")) %>%
        group_by(ipp_grp) %>%
        summarise(n = n(), states = paste(sort(abb), collapse=","),
                  mean_ipp05 = round(mean(ipp_05), 1), mean_ipp20 = round(mean(Gen_IPP_Share), 1),
                  mean_wind25 = round(mean(wind_25), 1), mean_solar25 = round(mean(solar_25), 1),
                  mean_ws25 = round(mean(ws_25), 1),
                  mean_wind_cf = round(mean(NREL_Wind_MeanCF, na.rm=TRUE), 3),
                  mean_solar_cf = round(mean(NREL_Solar_MeanCF, na.rm=TRUE), 3),
                  .groups = "drop"), width = 200)

# Panel interaction tests (strict abb + year FE, CONUS N=33):
# Test 1: EverDeregulated x Geography x Post2015 (and Era)
# Test 2: Continuous baseline 2005 IPP Share (z_ipp_05) x Geography x Post2015
# Test 3: Within Non-RPS states ONLY (never-RPS, N=16 CONUS): Geography x Post2015 & z_ipp_05 x Geography x Post2015
p_dereg <- d35 %>%
  filter(year >= 1998 & year <= 2025, !is.na(NREL_Wind_MeanCF)) %>%
  left_join(dereg_chk %>% select(abb, ipp_05), by = "abb") %>%
  left_join(grp_meta %>% select(abb, rps_2014), by = "abb") %>%
  mutate(
    ln_wind_cap = log1p(NREL_Wind_CapMW),
    ln_solar_cap = log1p(NREL_Solar_CapMW),
    post15 = as.integer(year >= 2015),
    post20 = as.integer(year >= 2020),
    z_wind_cf = as.numeric(scale(NREL_Wind_MeanCF)),
    z_ln_wcap = as.numeric(scale(ln_wind_cap)),
    z_wind_endow = as.numeric(scale(z_wind_cf + z_ln_wcap)),
    z_solar_cf = as.numeric(scale(NREL_Solar_MeanCF)),
    z_ln_scap = as.numeric(scale(ln_solar_cap)),
    z_solar_endow = as.numeric(scale(z_solar_cf + z_ln_scap)),
    z_ipp05 = as.numeric(scale(ipp_05)),
    no_rps14 = as.integer(rps_2014 == 0)
  )

cat("\n=== 2B. DEREGULATION & IPP MARKET-ACCESS INTERACTION WITH GEOGRAPHY (STRICT abb + year FE, CONUS N=33) ===\n")
m_dw <- feols(windgen_pct ~ post15:z_wind_endow + post15:EverDeregulated + post15:z_wind_endow:EverDeregulated +
                lbnl_rps_effective_target_pct | abb + year, data = p_dereg %>% filter(year >= 2000), cluster = ~abb)
m_ds <- feols(solargen_pct ~ post20:z_solar_endow + post20:EverDeregulated + post20:z_solar_endow:EverDeregulated +
                lbnl_rps_effective_target_pct | abb + year, data = p_dereg %>% filter(year >= 2000), cluster = ~abb)
m_iw <- feols(windgen_pct ~ post15:z_wind_endow + post15:z_ipp05 + post15:z_wind_endow:z_ipp05 +
                lbnl_rps_effective_target_pct | abb + year, data = p_dereg %>% filter(year >= 2000), cluster = ~abb)
m_is <- feols(solargen_pct ~ post20:z_solar_endow + post20:z_ipp05 + post20:z_solar_endow:z_ipp05 +
                lbnl_rps_effective_target_pct | abb + year, data = p_dereg %>% filter(year >= 2000), cluster = ~abb)

# Also time-varying Gen_IPP_Share (1998-2020)
p_dereg_tv <- p_dereg %>% filter(year >= 2000 & year <= 2020)
m_tv_w <- feols(windgen_pct ~ Gen_IPP_Share + Gen_IPP_Share:z_wind_endow + post15:z_wind_endow +
                  lbnl_rps_effective_target_pct | abb + year, data = p_dereg_tv, cluster = ~abb)
m_tv_s <- feols(solargen_pct ~ Gen_IPP_Share + Gen_IPP_Share:z_solar_endow + post15:z_solar_endow +
                  lbnl_rps_effective_target_pct | abb + year, data = p_dereg_tv, cluster = ~abb)

dereg_tbl <- bind_rows(
  as.data.frame(coeftable(m_dw)) %>% rownames_to_column("term") %>% mutate(model = "Wind_EverDereg_x_Geo"),
  as.data.frame(coeftable(m_ds)) %>% rownames_to_column("term") %>% mutate(model = "Solar_EverDereg_x_Geo"),
  as.data.frame(coeftable(m_iw)) %>% rownames_to_column("term") %>% mutate(model = "Wind_IPP05_x_Geo"),
  as.data.frame(coeftable(m_is)) %>% rownames_to_column("term") %>% mutate(model = "Solar_IPP05_x_Geo"),
  as.data.frame(coeftable(m_tv_w)) %>% rownames_to_column("term") %>% mutate(model = "Wind_TV_IPP_2000_2020"),
  as.data.frame(coeftable(m_tv_s)) %>% rownames_to_column("term") %>% mutate(model = "Solar_TV_IPP_2000_2020")
) %>% as_tibble() %>%
  rename(est = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`) %>%
  mutate(est = round(est, 4), se = round(se, 4), pval = round(pval, 4))
print(dereg_tbl, n = 40, width = 180)
write_csv(dereg_tbl, file.path(out_dir, "hunt3_dereg_ipp_interactions.csv"))

# =========================================================================
# PART 3: CLEAN STAGGERED RPS EVENT STUDY (sunab with abb + year FE, N=35)
# Estimand: Dynamic cohort-weighted ATT of adopting a binding state RPS
# (first year x_rps_binding_audited > 0) vs never-adopting states.
# =========================================================================
cat("\n=== 3A. STAGGERED RPS COHORT TIMING IN DISCOVERY 35 ===\n")
rps_adopt <- d35 %>%
  filter(year >= 1998 & year <= 2025) %>%
  group_by(abb) %>%
  summarise(
    first_rps_yr = ifelse(any(x_rps_binding_audited > 0), min(year[x_rps_binding_audited > 0]), 10000L),
    first_lbnl_yr = ifelse(any(lbnl_rps_effective_target_pct > 0, na.rm = TRUE),
                           min(year[lbnl_rps_effective_target_pct > 0], na.rm = TRUE), 10000L),
    .groups = "drop"
  )
cat("First binding RPS year (x_rps_binding_audited > 0) distribution:\n")
print(rps_adopt %>% group_by(first_rps_yr) %>% summarise(n = n(), states = paste(sort(abb), collapse=","), .groups="drop"), n = 30)

# Clean sunab sample: drop always-treated (adopted <= 1998, i.e., IA/MA/ME? check!) so pre-trends are clean
always_tr <- rps_adopt$abb[rps_adopt$first_rps_yr <= 1998]
cat("Always-treated (first_rps_yr <= 1998) excluded from sunab:", paste(always_tr, collapse=", "), "\n")

p_es <- d35 %>%
  filter(year >= 1998 & year <= 2025) %>%
  left_join(rps_adopt, by = "abb") %>%
  filter(!(abb %in% always_tr)) %>%
  mutate(
    cohort = first_rps_yr,
    rel_yr = ifelse(cohort < 10000, year - cohort, -1000L)
  )

cat("sunab sample states:", n_distinct(p_es$abb),
    "(Treated:", sum(rps_adopt$first_rps_yr > 1998 & rps_adopt$first_rps_yr < 10000),
    ", Never-treated:", sum(rps_adopt$first_rps_yr == 10000), ")\n")

es_outcomes <- c("windgen_pct", "solargen_pct", "solar_dist_share_tot_elec",
                 "wind_plus_solar_pct", "coalgen_pct", "co2_elec_intensity_mt_per_mwh", "ln_co2_elec_pc")
es_rows <- list()

for (ycol in es_outcomes) {
  sub_es <- p_es %>% filter(!is.na(.data[[ycol]]))
  m_sa <- feols(as.formula(paste0(ycol, " ~ sunab(cohort, year, ref.p = -1) | abb + year")),
                data = sub_es, cluster = ~abb)
  # Aggregate ATT overall + dynamic horizons
  att_all <- summary(m_sa, agg = "att")
  ct_att <- as.data.frame(coeftable(att_all)) %>% rownames_to_column("term") %>% as_tibble() %>%
    mutate(outcome = ycol, horizon = "ATT_overall")
  ct_dyn <- as.data.frame(coeftable(m_sa)) %>% rownames_to_column("term") %>% as_tibble() %>%
    mutate(outcome = ycol, horizon = str_extract(term, "-?\\d+"))
  es_rows[[length(es_rows) + 1]] <- bind_rows(ct_att, ct_dyn) %>%
    rename(est = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`) %>%
    select(outcome, horizon, est, se, tstat, pval)
}
es_df <- bind_rows(es_rows)
write_csv(es_df, file.path(out_dir, "hunt3_sunab_rps_event_study.csv"))

cat("\n=== 3B. SUNAB EVENT STUDY SUMMARY (KEY HORIZONS: k = -5, -3, 0, +3, +6, +10, +15, ATT) ===\n")
print(es_df %>%
        filter(horizon %in% c("-5", "-3", "0", "3", "6", "10", "15", "ATT_overall")) %>%
        mutate(cell = sprintf("%+.2f (%.2f)%s", est, se, ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))))) %>%
        select(outcome, horizon, cell) %>%
        pivot_wider(names_from = horizon, values_from = cell) %>%
        select(outcome, `-5`, `-3`, `0`, `3`, `6`, `10`, `15`, ATT_overall),
      n = 15, width = 220)
