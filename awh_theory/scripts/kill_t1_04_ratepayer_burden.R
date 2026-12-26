#!/usr/bin/env Rscript
# Kill Test 4: The Asymmetric Ratepayer Burden Trap (Cost-Escalation Paradox)
#   1. LBNL RPS compliance cost (% of retail bill) vs NREL Wind/Solar endowments, Urbanization,
#      Deregulation, and RPS stringency across Discovery 35, Holdout 15, and Full 50!
#   2. Hostile check: Raw cost vs Cost-per-10pp-RPS-target (is Northeast costly just because targets are high,
#      or ALSO per percentage point of target because of land scarcity/geography?)
#   3. Residential & Industrial Electricity Price Divergence (2005->2015->2025) across Discovery 35,
#      Holdout 15, Full 50, and dropping CA/HI/NE!
#   4. Hostile Dollar/Percent Accounting: How much of the 2015->2025 High-Policy vs Low-Policy
#      residential price gap can LBNL RPS compliance costs ACTUALLY explain vs wildfire/T&D/gas constraints?
#   5. Strict State + Year FE models on electricity prices (Unconditional & BaseCoal + Geo + Dereg).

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
  filter(year >= 1998 & year <= 2025, split != "dc_special") %>%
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
    rps_eff_10 = lbnl_rps_effective_target_pct / 10
  )

st_z48 <- panel %>%
  filter(year == 2020) %>%
  select(abb, NREL_Wind_MeanCF, ln_wind_cap, NREL_Solar_MeanCF, ln_solar_cap,
         PctUrban_2020, Base_CoalGen_Share, Base_Ideology, pre21_Ideology) %>%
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
# PART 1: LBNL RPS COMPLIANCE COST (% OF BILL) vs GEOGRAPHY (2021-2025)
# Across Discovery 35, Holdout 15, Full 50 (all non-NA RPS states)
# =========================================================================
cat("=== PART 1: LBNL RPS COMPLIANCE COST (2021-2025) BY STATE & SPLIT ===\n")

cost_st50 <- panel %>%
  filter(year %in% 2021:2025, !is.na(lbnl_rps_cost_pct_bill)) %>%
  group_by(abb, split, census_region) %>%
  summarise(
    n_yrs = n(),
    mean_cost_pct = round(mean(lbnl_rps_cost_pct_bill), 3),
    max_cost_pct  = round(max(lbnl_rps_cost_pct_bill), 3),
    mean_rps_eff  = round(mean(lbnl_rps_effective_target_pct, na.rm = TRUE), 2),
    mean_rps_aud  = round(mean(x_rps_binding_audited, na.rm = TRUE), 2),
    # Normalized cost per 10 pp of effective RPS target (guard against 0 target like TX 2024-25)
    cost_per_10pp = ifelse(mean(lbnl_rps_effective_target_pct, na.rm = TRUE) > 1,
                           round(mean(lbnl_rps_cost_pct_bill) / (mean(lbnl_rps_effective_target_pct, na.rm = TRUE) / 10), 3),
                           NA_real_),
    mean_p_res_21_25 = round(mean(electricityprice_res_real2024, na.rm = TRUE), 2),
    ln_wind_cap  = first(ln_wind_cap),
    ln_solar_cap = first(ln_solar_cap),
    NREL_Wind_MeanCF  = first(NREL_Wind_MeanCF),
    NREL_Solar_MeanCF = first(NREL_Solar_MeanCF),
    PctUrban_2020     = first(PctUrban_2020),
    EverDeregulated   = first(EverDeregulated),
    irt_2024          = mean(irt_audited_2026[year == 2024], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_cost_pct))

# Join 2015->2025 real residential price change for dollar/percent accounting check
p_chg <- panel %>%
  filter(year %in% c(2015, 2025)) %>%
  select(abb, year, p_res = electricityprice_res_real2024) %>%
  pivot_wider(names_from = year, values_from = p_res, names_prefix = "p_res_") %>%
  mutate(
    d_p_res_15_25_cents = round(p_res_2025 - p_res_2015, 2),
    pct_p_res_15_25     = round(100 * (p_res_2025 - p_res_2015) / p_res_2015, 1)
  )

cost_st50 <- cost_st50 %>% left_join(p_chg, by = "abb")
write_csv(cost_st50, file.path(out_dir, "kill_t1_04_rps_cost_by_state50.csv"))
print(cost_st50 %>% select(abb, split, census_region, mean_cost_pct, mean_rps_eff, cost_per_10pp,
                           p_res_2015, p_res_2025, pct_p_res_15_25, ln_wind_cap, ln_solar_cap, EverDeregulated),
      n = 30, width = 220)

# Correlations of mean_cost_pct AND cost_per_10pp with Geography across Discovery, Holdout, Full 50
geo_cost_vars <- c("ln_wind_cap", "ln_solar_cap", "NREL_Wind_MeanCF", "NREL_Solar_MeanCF",
                   "PctUrban_2020", "EverDeregulated", "mean_rps_eff", "mean_p_res_21_25")

cost_corr_rows <- list()
for (sp in c("Discovery_35", "Holdout_15", "Full_50", "Full_50_NoTX")) {
  sub <- if (sp == "Discovery_35") cost_st50 %>% filter(split == "discovery") else
    if (sp == "Holdout_15") cost_st50 %>% filter(split == "holdout") else
      if (sp == "Full_50_NoTX") cost_st50 %>% filter(abb != "TX") else cost_st50

  for (dv in c("mean_cost_pct", "cost_per_10pp")) {
    for (gv in geo_cost_vars) {
      ok <- !is.na(sub[[dv]]) & !is.na(sub[[gv]])
      if (sum(ok) < 5) next
      ct_p <- cor.test(sub[[dv]][ok], sub[[gv]][ok], method = "pearson")
      ct_s <- suppressWarnings(cor.test(sub[[dv]][ok], sub[[gv]][ok], method = "spearman"))
      cost_corr_rows[[length(cost_corr_rows) + 1]] <- tibble(
        sample = sp, outcome = dv, predictor = gv, n = sum(ok),
        pearson_r = round(unname(ct_p$estimate), 3), pearson_p = round(ct_p$p.value, 4),
        spearman_rho = round(unname(ct_s$estimate), 3), spearman_p = round(ct_s$p.value, 4)
      )
    }
  }
}
cost_corr_df <- bind_rows(cost_corr_rows)
write_csv(cost_corr_df, file.path(out_dir, "kill_t1_04_rps_cost_geography.csv"))

cat("\n=== RPS COMPLIANCE COST vs GEOGRAPHY CORRELATIONS (D35 vs H15 vs FULL 50) ===\n")
print(cost_corr_df %>%
        filter(sample %in% c("Discovery_35", "Holdout_15", "Full_50")) %>%
        mutate(cell = sprintf("%+.2f (p=%.3f) [N=%d]", pearson_r, pearson_p, n)) %>%
        select(outcome, predictor, sample, cell) %>%
        pivot_wider(names_from = sample, values_from = cell) %>%
        arrange(outcome, predictor), n = 25, width = 200)

# Multivariate check on Full 50: Does ln_wind_cap / ln_solar_cap / Dereg predict cost_pct CONTROLLING for mean_rps_eff?
cat("\n=== MULTIVARIATE CHECK (FULL 50 RPS STATES): COST_PCT ON GEOGRAPHY CONTROLLING FOR RPS TARGET ===\n")
m_c1 <- feols(mean_cost_pct ~ scale(ln_wind_cap) + scale(mean_rps_eff), data = cost_st50, vcov = "HC1")
m_c2 <- feols(mean_cost_pct ~ scale(ln_solar_cap) + scale(mean_rps_eff), data = cost_st50, vcov = "HC1")
m_c3 <- feols(mean_cost_pct ~ scale(ln_wind_cap) + scale(ln_solar_cap) + EverDeregulated + scale(mean_rps_eff), data = cost_st50, vcov = "HC1")
m_c4 <- feols(mean_cost_pct ~ scale(ln_wind_cap) + EverDeregulated + I(census_region == "Northeast") + scale(mean_rps_eff), data = cost_st50, vcov = "HC1")
print(etable(m_c1, m_c2, m_c3, m_c4))

# =========================================================================
# PART 2: ELECTRICITY PRICE DIVERGENCE (2005, 2010, 2015, 2020, 2025)
# Across Discovery 35, Holdout 15, Full 50, Full 50 No-CA-HI, Full 50 No-NE-CA-HI
# =========================================================================
cat("\n=== PART 2: REAL ELECTRICITY PRICE DIVERGENCE BY 2010 POLICY TERTILE ===\n")

# Define global 2010 IRT tertiles across all 50 states so groups are comparable across splits
grp50 <- panel %>%
  filter(year == 2010) %>%
  mutate(
    pol10_global = factor(ntile(irt_audited_2026, 3), levels = 1:3,
                          labels = c("Low_Pol10", "Mid_Pol10", "High_Pol10"))
  ) %>%
  select(abb, pol10_global)

p_price <- panel %>% left_join(grp50, by = "abb")

price_samples <- list(
  "Discovery_35"       = p_price %>% filter(split == "discovery"),
  "Holdout_15"         = p_price %>% filter(split == "holdout"),
  "Full_50"            = p_price,
  "Full_48_NoCAHI"     = p_price %>% filter(!(abb %in% c("CA", "HI"))),
  "Full_39_NoNE_CA_HI" = p_price %>% filter(census_region != "Northeast", !(abb %in% c("CA", "HI")))
)

div_rows <- list()
for (sn in names(price_samples)) {
  sub <- price_samples[[sn]] %>% filter(year %in% c(2005, 2010, 2015, 2020, 2025))
  tbl <- sub %>%
    group_by(pol10_global, year) %>%
    summarise(
      n_st = n_distinct(abb),
      p_res = round(mean(electricityprice_res_real2024, na.rm = TRUE), 2),
      p_ind = round(mean(electricityprice_ind_real2024, na.rm = TRUE), 2),
      p_all = round(mean(electricityprice_real2024, na.rm = TRUE), 2),
      rps_cost = round(mean(lbnl_rps_cost_pct_bill, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    pivot_wider(names_from = year, values_from = c(p_res, p_ind, p_all, rps_cost)) %>%
    mutate(
      sample = sn,
      d_res_05_15 = round(p_res_2015 - p_res_2005, 2),
      d_res_15_25 = round(p_res_2025 - p_res_2015, 2),
      pct_res_15_25 = round(100 * (p_res_2025 - p_res_2015) / p_res_2015, 1),
      d_ind_15_25 = round(p_ind_2025 - p_ind_2015, 2),
      pct_ind_15_25 = round(100 * (p_ind_2025 - p_ind_2015) / p_ind_2015, 1)
    )
  div_rows[[length(div_rows) + 1]] <- tbl
}
div_df <- bind_rows(div_rows)
write_csv(div_df, file.path(out_dir, "kill_t1_04_price_divergence.csv"))

print(div_df %>% select(sample, pol10_global, n_st, p_res_2005, p_res_2015, p_res_2025, d_res_15_25, pct_res_15_25, p_ind_2015, p_ind_2025, pct_ind_15_25),
      n = 25, width = 220)

# =========================================================================
# PART 3: STRICT STATE + YEAR FE MODELS ON ELECTRICITY PRICES (1998-2025)
# Across Discovery 33, Holdout 15, Full 48, Full 46 (No CA/HI), Full 39 (No NE/CA/HI)
# =========================================================================
cat("\n=== PART 3: STRICT STATE + YEAR FE PRICE MODELS (2021-2025 IRT & EFF RPS) ===\n")

twfe_price_samples <- list(
  "Discovery_33_CONUS" = panel %>% filter(split == "discovery", !is.na(z_wind_cf)),
  "Holdout_15_CONUS"   = panel %>% filter(split == "holdout",   !is.na(z_wind_cf)),
  "Full_48_CONUS"      = panel %>% filter(!is.na(z_wind_cf)),
  "Full_47_NoCA"       = panel %>% filter(!is.na(z_wind_cf), abb != "CA"),
  "Full_39_NoNE_CA"    = panel %>% filter(!is.na(z_wind_cf), census_region != "Northeast", abb != "CA")
)

ptwfe_rows <- list()
for (sn in names(twfe_price_samples)) {
  df_s <- twfe_price_samples[[sn]]
  for (ycol in c("electricityprice_res_real2024", "ln_p_elec_res", "electricityprice_ind_real2024", "ln_res_ind_ratio")) {
    for (pvar in c("irt_audited_2026", "rps_eff_10")) {
      sub <- df_s %>% filter(!is.na(.data[[ycol]]), !is.na(.data[[pvar]]))
      if (pvar == "rps_eff_10") sub <- sub %>% filter(year >= 2000)
      for (spec_nm in c("Unconditional", "BaseCoal_Geo", "BaseCoal_Geo_Dereg")) {
        fml <- if (spec_nm == "Unconditional") {
          as.formula(paste0(ycol, " ~ i(era, ", pvar, ") | abb + year"))
        } else if (spec_nm == "BaseCoal_Geo") {
          as.formula(paste0(
            ycol, " ~ i(era, ", pvar, ") + i(era, z_base_coal, ref='1998-2008') + ",
            "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
            "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') | abb + year"
          ))
        } else {
          as.formula(paste0(
            ycol, " ~ i(era, ", pvar, ") + i(era, z_base_coal, ref='1998-2008') + ",
            "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
            "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') + ",
            "i(era, EverDeregulated, ref='1998-2008') | abb + year"
          ))
        }
        m <- feols(fml, data = sub, cluster = ~abb, notes = FALSE)
        ct <- as.data.frame(coeftable(m)) %>% rownames_to_column("term") %>% as_tibble() %>%
          filter(grepl(pvar, term, fixed = TRUE)) %>%
          rename(est = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`) %>%
          mutate(sample = sn, outcome = ycol, policy = pvar, spec = spec_nm,
                 era_lbl = str_extract(term, "\\d{4}-\\d{4}"), n_obs = nobs(m))
        ptwfe_rows[[length(ptwfe_rows) + 1]] <- ct
      }
    }
  }
}
ptwfe_df <- bind_rows(ptwfe_rows)
write_csv(ptwfe_df, file.path(out_dir, "kill_t1_04_price_twfe.csv"))

print(ptwfe_df %>%
        filter(policy == "irt_audited_2026", era_lbl == "2021-2025",
               outcome %in% c("electricityprice_res_real2024", "ln_p_elec_res", "ln_res_ind_ratio")) %>%
        mutate(cell = sprintf("%+.3f (%.3f)%s", est, se, ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.10, "*", ""))))) %>%
        select(outcome, spec, sample, cell) %>%
        pivot_wider(names_from = sample, values_from = cell) %>%
        arrange(outcome, spec), n = 20, width = 220)

cat("\nScript 4 completed cleanly.\n")
