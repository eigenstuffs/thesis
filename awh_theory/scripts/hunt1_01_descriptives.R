#!/usr/bin/env Rscript
# hunt1_01_descriptives.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery")
# Inspects schema, sample sizes, missingness, outliers, time paths, overlap/positivity,
# exact Kaya identities, and Discovery-Discovery border pairs BEFORE any regressions.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir  <- file.path(base_dir, "awh_theory/outputs")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# 1. LOAD AND IMMEDIATELY QUARANTINE TO DISCOVERY 35
raw_panel <- readRDS(file.path(base_dir, "awh_theory/data/theory_panel_1998_2026.rds"))
df <- raw_panel %>% filter(split == "discovery")
rm(raw_panel); gc()

disc_states <- sort(unique(df$abb))
stopifnot(length(disc_states) == 35, all(df$split == "discovery"), !("DC" %in% disc_states))

cat("=================================================================\n")
cat("QUARANTINE VERIFIED: ", length(disc_states), " Discovery states ONLY\n")
cat("States:", paste(disc_states, collapse = ", "), "\n")
cat("Years:", min(df$year), "to", max(df$year), " | Rows:", nrow(df), "\n")
cat("=================================================================\n\n")

# 2. INSPECT COLUMN INVENTORY
cat("--- RELEVANT COLUMN NAMES ---\n")
all_cols <- names(df)
pat <- "(irt|policy|rps|ces|ghg|cap|eers|decoup|car|gas|tax|co2|sales|gen|elisb|elnib|seds_|price|dereg|census|division|coal|wind|solar|nuc|hydro|pop|gdp|tetcb|hdd|cdd|ideol|polar)"
cat(paste(grep(pat, all_cols, value = TRUE, ignore.case = TRUE), collapse = ", "), "\n\n")

# 3. YEAR COVERAGE & MISSINGNESS FOR KEY OUTCOMES AND POLICIES
key_vars <- c(
  "ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh",
  "elisb_net_import_share", "ELISB", "ELNIB",
  "ln_co2_total_pc", "ln_realgdp_pc", "ln_energy_per_gdp", "ln_co2_per_btu",
  "ln_co2_trans_pc", "ln_co2_res_pc", "ln_co2_com_pc", "ln_co2_ind_pc",
  "ln_co2_nonelec_pc", "ln_co2_bldg_pc", "ln_motorgas_pc",
  "seds_NGRCB", "seds_ESRCB", "seds_ESICB", "co2seds_TEEIE", "co2_elec_mt",
  "irt_audited_2026", "irt_audited_2026_lag1",
  "policy_zscore_binding", "policy_zscore_binding_lag1",
  "policy_count_elec_binding", "policy_count_elec_binding_lag1",
  "x_rps_binding_audited", "x_rps_binding_audited_lag1",
  "lbnl_rps_effective_target_pct", "lbnl_rps_effective_target_pct_lag1",
  "lbnl_rps_plus_ces_effective_pct",
  "environment_ghg_cap_audited", "environment_ghg_cap_audited_lag1",
  "environment_ghg_cap_audited_enactment",
  "x_eers", "x_eers_lag1",
  "w4_electric_decoupling_21", "w4_gas_decoupling_21",
  "ghg_standards_audited", "environment_CA_car_emissions_standards_21",
  "z_gasoline_tax_real_cpi", "z_gasoline_tax_real_cpi_lag1",
  "ln_p_elec_all", "ln_p_elec_res", "ln_p_elec_ind",
  "EverDeregulated", "UtilityDereg", "CensusDivision"
)

present_vars <- intersect(key_vars, names(df))
missing_from_panel <- setdiff(key_vars, names(df))
cat("Missing expected columns:", paste(missing_from_panel, collapse = ", "), "\n\n")

cov_tbl <- lapply(present_vars, function(v) {
  x <- df[[v]]
  non_na <- !is.na(x)
  yrs <- df$year[non_na]
  tibble(
    var = v,
    n_non_na = sum(non_na),
    n_states = n_distinct(df$abb[non_na]),
    min_yr = ifelse(length(yrs) > 0, min(yrs), NA_real_),
    max_yr = ifelse(length(yrs) > 0, max(yrs), NA_real_),
    n_na_1998_2024 = sum(is.na(x[df$year >= 1998 & df$year <= 2024])),
    n_na_1998_2025 = sum(is.na(x[df$year >= 1998 & df$year <= 2025])),
    mean = ifelse(is.numeric(x), mean(x, na.rm = TRUE), NA_real_),
    sd   = ifelse(is.numeric(x), sd(x, na.rm = TRUE), NA_real_),
    min  = ifelse(is.numeric(x), min(x, na.rm = TRUE), NA_real_),
    p10  = ifelse(is.numeric(x), quantile(x, 0.10, na.rm = TRUE), NA_real_),
    p50  = ifelse(is.numeric(x), median(x, na.rm = TRUE), NA_real_),
    p90  = ifelse(is.numeric(x), quantile(x, 0.90, na.rm = TRUE), NA_real_),
    max  = ifelse(is.numeric(x), max(x, na.rm = TRUE), NA_real_)
  )
}) %>% bind_rows()

write_csv(cov_tbl, file.path(out_dir, "hunt1_desc_coverage_summary.csv"))
cat("--- COVERAGE & SUMMARY STATS (Selected key vars) ---\n")
print(cov_tbl %>% select(var, n_non_na, min_yr, max_yr, n_na_1998_2025, mean, sd, min, p50, max), n = 60, width = 140)

# 4. CHECK EXACT KAYA IDENTITIES ON DISCOVERY 35
cat("\n--- EXACT KAYA IDENTITIES ON DISCOVERY 35 ---\n")
k1 <- df %>%
  filter(year >= 1998, year <= 2025,
         !is.na(ln_co2_elec_pc), !is.na(ln_sales_pc), !is.na(ln_gen_to_sales), !is.na(ln_co2_per_mwh)) %>%
  mutate(err = abs(ln_co2_elec_pc - (ln_sales_pc + ln_gen_to_sales + ln_co2_per_mwh)))
cat(sprintf("Electric Kaya-Trade (1998-2025): N=%d state-years (%d states), max abs err=%.2e\n",
            nrow(k1), n_distinct(k1$abb), max(k1$err)))

k2 <- df %>%
  filter(year >= 1998, year <= 2024,
         !is.na(ln_co2_total_pc), !is.na(ln_realgdp_pc), !is.na(ln_energy_per_gdp), !is.na(ln_co2_per_btu)) %>%
  mutate(err = abs(ln_co2_total_pc - (ln_realgdp_pc + ln_energy_per_gdp + ln_co2_per_btu)))
cat(sprintf("Total CO2 Kaya (1998-2024): N=%d state-years (%d states), max abs err=%.2e\n",
            nrow(k2), n_distinct(k2$abb), max(k2$err)))

# Compare EIA co2_elec_mt vs SEDS co2seds_TEEIE
co2_cmp <- df %>%
  filter(year >= 1998, year <= 2024, !is.na(co2_elec_mt), !is.na(co2seds_TEEIE), co2_elec_mt > 0, co2seds_TEEIE > 0) %>%
  mutate(ln_eia = log(co2_elec_mt / pop),
         ln_seds = log(co2seds_TEEIE * 1e6 / pop),
         diff = ln_eia - ln_seds)
cat(sprintf("EIA vs SEDS electric CO2/pc (1998-2024): N=%d, cor=%.5f, median diff=%.4f, max abs diff=%.4f\n",
            nrow(co2_cmp), cor(co2_cmp$ln_eia, co2_cmp$ln_seds), median(co2_cmp$diff), max(abs(co2_cmp$diff))))
cat("Top 10 largest EIA vs SEDS ln_co2_elec_pc discrepancies:\n")
print(co2_cmp %>% arrange(desc(abs(diff))) %>% select(abb, year, co2_elec_mt, co2seds_TEEIE, diff) %>% head(10))

# Cross-check ln_gen_to_sales vs elisb_net_import_share and ELISB/pop
tr_cmp <- df %>%
  filter(year >= 1998, year <= 2024, !is.na(ln_gen_to_sales), !is.na(elisb_net_import_share)) %>%
  mutate(elisb_pc = ELISB / pop)
cat(sprintf("\nTrade cross-check (1998-2024, N=%d):\n", nrow(tr_cmp)))
cat(sprintf("  cor(ln_gen_to_sales, elisb_net_import_share) = %.4f\n", cor(tr_cmp$ln_gen_to_sales, tr_cmp$elisb_net_import_share)))
cat(sprintf("  cor(gen_to_sales, 1 - elisb_net_import_share) = %.4f\n", cor(tr_cmp$gen_to_sales, 1 - tr_cmp$elisb_net_import_share)))
cat(sprintf("  cor(ln_gen_to_sales, elisb_pc) = %.4f\n", cor(tr_cmp$ln_gen_to_sales, tr_cmp$elisb_pc)))
# Check within-state correlation!
tr_within <- tr_cmp %>%
  group_by(abb) %>%
  mutate(d_gts = ln_gen_to_sales - mean(ln_gen_to_sales),
         d_elisb_sh = elisb_net_import_share - mean(elisb_net_import_share),
         d_elisb_pc = elisb_pc - mean(elisb_pc)) %>%
  ungroup()
cat(sprintf("  WITHIN-STATE cor(ln_gen_to_sales, elisb_net_import_share) = %.4f\n",
            cor(tr_within$d_gts, tr_within$d_elisb_sh)))
cat(sprintf("  WITHIN-STATE cor(ln_gen_to_sales, elisb_pc) = %.4f\n",
            cor(tr_within$d_gts, tr_within$d_elisb_pc)))

# 5. OUTLIER & STATE-BY-STATE INSPECTION ON DISCOVERY 35
cat("\n--- OUTLIERS IN ln_gen_to_sales, ln_co2_per_mwh, ln_co2_elec_pc (1998-2025) ---\n")
state_summary <- df %>%
  filter(year >= 1998, year <= 2025) %>%
  group_by(abb) %>%
  summarise(
    div = first(CensusDivision),
    dereg = max(EverDeregulated, na.rm = TRUE),
    irt_2000 = first(irt_audited_2026[year == 2000]),
    irt_2025 = first(irt_audited_2026[year == 2025]),
    ghg_cap_first_yr = ifelse(any(environment_ghg_cap_audited > 0, na.rm = TRUE),
                              min(year[environment_ghg_cap_audited > 0], na.rm = TRUE), NA_real_),
    ghg_cap_enact_yr = ifelse(any(environment_ghg_cap_audited_enactment > 0, na.rm = TRUE),
                              min(year[environment_ghg_cap_audited_enactment > 0], na.rm = TRUE), NA_real_),
    rps_first_yr = ifelse(any(x_rps_binding_audited > 0, na.rm = TRUE),
                          min(year[x_rps_binding_audited > 0], na.rm = TRUE), NA_real_),
    rps_2025 = first(x_rps_binding_audited[year == 2025]),
    lbnl_eff_2024 = first(lbnl_rps_effective_target_pct[year == 2024]),
    eers_first_yr = ifelse(any(x_eers > 0, na.rm = TRUE),
                           min(year[x_eers > 0], na.rm = TRUE), NA_real_),
    ca_car_first_yr = ifelse(any(environment_CA_car_emissions_standards_21 > 0, na.rm = TRUE),
                             min(year[environment_CA_car_emissions_standards_21 > 0], na.rm = TRUE), NA_real_),
    decoup_first_yr = ifelse(any(w4_electric_decoupling_21 > 0, na.rm = TRUE),
                             min(year[w4_electric_decoupling_21 > 0], na.rm = TRUE), NA_real_),
    gts_2000 = first(gen_to_sales[year == 2000]),
    gts_2025 = first(gen_to_sales[year == 2025]),
    d_ln_co2_elec = first(ln_co2_elec_pc[year == 2025]) - first(ln_co2_elec_pc[year == 2000]),
    d_ln_sales    = first(ln_sales_pc[year == 2025]) - first(ln_sales_pc[year == 2000]),
    d_ln_gts      = first(ln_gen_to_sales[year == 2025]) - first(ln_gen_to_sales[year == 2000]),
    d_ln_ci       = first(ln_co2_per_mwh[year == 2025]) - first(ln_co2_per_mwh[year == 2000]),
    min_gts       = min(gen_to_sales, na.rm = TRUE),
    max_gts       = max(gen_to_sales, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(irt_2025))

write_csv(state_summary, file.path(out_dir, "hunt1_desc_state_summary_35.csv"))
print(state_summary %>% select(abb, div, dereg, irt_2025, ghg_cap_first_yr, rps_first_yr, rps_2025, lbnl_eff_2024, gts_2000, gts_2025, d_ln_co2_elec, d_ln_sales, d_ln_gts, d_ln_ci),
      n = 35, width = 160)

cat("\nExtreme ln_gen_to_sales or ln_co2_per_mwh observations (top/bottom 10):\n")
print(df %>% filter(year >= 1998, year <= 2025) %>% arrange(ln_gen_to_sales) %>%
        select(abb, year, gen_to_sales, ln_gen_to_sales, ln_co2_per_mwh, ln_co2_elec_pc, elisb_net_import_share) %>% head(10))
print(df %>% filter(year >= 1998, year <= 2025) %>% arrange(desc(ln_gen_to_sales)) %>%
        select(abb, year, gen_to_sales, ln_gen_to_sales, ln_co2_per_mwh, ln_co2_elec_pc, elisb_net_import_share) %>% head(10))
print(df %>% filter(year >= 1998, year <= 2025) %>% arrange(ln_co2_per_mwh) %>%
        select(abb, year, gen_to_sales, ln_gen_to_sales, ln_co2_per_mwh, ln_co2_elec_pc, co2_elec_mt, totalgen_mwh) %>% head(10))

# 6. TIME PATHS (1998-2025): HIGH vs LOW POLICY & POLICY REGIMES
cat("\n--- TIME PATHS OF KAYA-TRADE COMPONENTS BY POLICY REGIME (DISCOVERY 35) ---\n")
state_groups <- state_summary %>%
  mutate(
    policy_tier = case_when(
      !is.na(ghg_cap_first_yr) ~ "1_CapAndTrade",
      !is.na(rps_first_yr)     ~ "2_RPS_NoCap",
      TRUE                     ~ "3_NoRPS_NoCap"
    ),
    irt_high = ifelse(irt_2025 >= median(irt_2025, na.rm = TRUE), "High_IRT", "Low_IRT")
  ) %>%
  select(abb, policy_tier, irt_high)

cat("Group sizes:\n")
print(table(state_groups$policy_tier))
print(table(state_groups$irt_high))

df_g <- df %>%
  filter(year >= 1998, year <= 2025) %>%
  left_join(state_groups, by = "abb")

# Compute mean change from 2000 baseline by group at benchmark years
base2000 <- df_g %>%
  filter(year == 2000) %>%
  select(abb, b_co2 = ln_co2_elec_pc, b_sales = ln_sales_pc, b_gts = ln_gen_to_sales, b_ci = ln_co2_per_mwh,
         b_elisb_sh = elisb_net_import_share)

paths_tier <- df_g %>%
  left_join(base2000, by = "abb") %>%
  mutate(
    d_co2   = ln_co2_elec_pc - b_co2,
    d_sales = ln_sales_pc - b_sales,
    d_gts   = ln_gen_to_sales - b_gts,
    d_ci    = ln_co2_per_mwh - b_ci,
    d_elisb = elisb_net_import_share - b_elisb_sh
  ) %>%
  group_by(policy_tier, year) %>%
  summarise(
    n = n(),
    mean_co2_lvl = mean(ln_co2_elec_pc, na.rm = TRUE),
    d_co2   = mean(d_co2, na.rm = TRUE),
    d_sales = mean(d_sales, na.rm = TRUE),
    d_gts   = mean(d_gts, na.rm = TRUE),
    d_ci    = mean(d_ci, na.rm = TRUE),
    d_elisb = mean(d_elisb, na.rm = TRUE),
    .groups = "drop"
  )
write_csv(paths_tier, file.path(out_dir, "hunt1_desc_kaya_paths_by_tier.csv"))

cat("\nBenchmark years (1998, 2000, 2005, 2010, 2015, 2020, 2024, 2025) mean log changes from 2000:\n")
print(paths_tier %>% filter(year %in% c(1998, 2000, 2005, 2010, 2015, 2020, 2024, 2025)), n = 30, width = 140)

paths_irt <- df_g %>%
  left_join(base2000, by = "abb") %>%
  mutate(
    d_co2   = ln_co2_elec_pc - b_co2,
    d_sales = ln_sales_pc - b_sales,
    d_gts   = ln_gen_to_sales - b_gts,
    d_ci    = ln_co2_per_mwh - b_ci
  ) %>%
  group_by(irt_high, year) %>%
  summarise(n = n(), d_co2 = mean(d_co2, na.rm = TRUE), d_sales = mean(d_sales, na.rm = TRUE),
            d_gts = mean(d_gts, na.rm = TRUE), d_ci = mean(d_ci, na.rm = TRUE), .groups = "drop")
write_csv(paths_irt, file.path(out_dir, "hunt1_desc_kaya_paths_by_irt.csv"))
cat("\nHigh vs Low IRT (2025 median split) benchmark years:\n")
print(paths_irt %>% filter(year %in% c(1998, 2000, 2005, 2010, 2015, 2020, 2024, 2025)), n = 20, width = 140)

# 7. POLICY OVERLAP / POSITIVITY / CORRELATIONS (2000-2025)
cat("\n--- POLICY CO-OCCURRENCE & WITHIN-STATE CORRELATIONS (2000-2025, Discovery 35) ---\n")
pol_vars <- c("irt_audited_2026", "policy_zscore_binding", "policy_count_elec_binding",
              "x_rps_binding_audited", "lbnl_rps_effective_target_pct",
              "environment_ghg_cap_audited", "x_eers", "w4_electric_decoupling_21",
              "ghg_standards_audited", "environment_CA_car_emissions_standards_21",
              "z_gasoline_tax_real_cpi", "w4_gas_decoupling_21")
pol_present <- intersect(pol_vars, names(df))

df_p <- df %>% filter(year >= 2000, year <= 2025) %>% select(abb, year, all_of(pol_present))
cor_pooled <- cor(df_p %>% select(all_of(pol_present)), use = "pairwise.complete.obs")
cat("Pooled correlations:\n")
print(round(cor_pooled, 2), width = 160)

# Within-state (TWFE demeaned approximately: subtract state mean and year mean)
df_pw <- df_p %>%
  mutate(across(all_of(pol_present), ~ {
    v <- .x
    if (all(is.na(v))) return(v)
    m <- lm(v ~ factor(abb) + factor(year), na.action = na.exclude)
    resid(m)
  }))
cor_twfe <- cor(df_pw %>% select(all_of(pol_present)), use = "pairwise.complete.obs")
cat("\nTWFE-residualized (within State + Year FE) correlations:\n")
print(round(cor_twfe, 2), width = 160)

# Baseline covariate balance across Policy Tiers
cat("\n--- BASELINE COVARIATE BALANCE (Year 2000) BY POLICY TIER ---\n")
bal <- df %>%
  filter(year == 2000) %>%
  left_join(state_groups, by = "abb") %>%
  group_by(policy_tier) %>%
  summarise(
    n = n(),
    dereg_share = mean(EverDeregulated, na.rm = TRUE),
    coal_share_2000 = mean(Base_CoalGen_Share, na.rm = TRUE),
    gts_2000 = mean(gen_to_sales, na.rm = TRUE),
    co2_elec_pc_2000 = mean(co2_elec_mt / pop, na.rm = TRUE),
    gdp_pc_2000 = mean(gdp_real2017_percapita_usd, na.rm = TRUE),
    ideol_2000 = mean(Base_Ideology, na.rm = TRUE),
    .groups = "drop"
  )
print(bal, width = 140)

# 8. BORDER PAIRS DESCRIPTIVES (STRICTLY DISCOVERY-DISCOVERY ONLY!)
cat("\n--- CONTIGUOUS BORDER PAIRS (STRICTLY DISCOVERY-DISCOVERY ONLY) ---\n")
borders_raw <- read_csv(file.path(base_dir, "awh/data_cache/state_borders.csv"), show_col_types = FALSE)
borders_disc <- borders_raw %>%
  filter(State1 %in% disc_states & State2 %in% disc_states)
rm(borders_raw)

cat(sprintf("Discovery-Discovery undirected border pairs: %d\n", nrow(borders_disc)))
cat(sprintf("Discovery states with >=1 Discovery neighbor: %d / 35\n",
            n_distinct(c(borders_disc$State1, borders_disc$State2))))
isolated <- setdiff(disc_states, unique(c(borders_disc$State1, borders_disc$State2)))
cat("Discovery states with NO Discovery neighbor:", paste(isolated, collapse = ", "), "\n")

# Directed pairs (focal state i, neighbor state j)
dir_pairs <- bind_rows(
  borders_disc %>% select(abb = State1, nbr = State2, PairID),
  borders_disc %>% select(abb = State2, nbr = State1, PairID)
)

cap_states <- state_summary %>% filter(!is.na(ghg_cap_first_yr)) %>% select(abb, ghg_cap_first_yr, ghg_cap_enact_yr)
cat("\nDiscovery states with GHG Cap:\n")
print(cap_states, n = 20)

cap_border_exposure <- dir_pairs %>%
  left_join(cap_states %>% rename(self_cap_yr = ghg_cap_first_yr, self_enact_yr = ghg_cap_enact_yr), by = "abb") %>%
  left_join(cap_states %>% rename(nbr = abb, nbr_cap_yr = ghg_cap_first_yr, nbr_enact_yr = ghg_cap_enact_yr), by = "nbr") %>%
  filter(!is.na(nbr_cap_yr))

cat("\nDirected pairs where neighbor j adopts a GHG Cap (showing focal state i's own cap status):\n")
print(cap_border_exposure %>% arrange(abb, nbr_cap_yr), n = 40, width = 140)

# Also check RPS neighbors
rps_states <- state_summary %>% select(abb, rps_first_yr, rps_2025, lbnl_eff_2024)
rps_border_summary <- dir_pairs %>%
  left_join(rps_states %>% rename(self_rps_yr = rps_first_yr, self_rps25 = rps_2025), by = "abb") %>%
  left_join(rps_states %>% rename(nbr = abb, nbr_rps_yr = rps_first_yr, nbr_rps25 = rps_2025), by = "nbr") %>%
  group_by(abb) %>%
  summarise(
    n_disc_nbrs = n(),
    self_rps25 = first(self_rps25),
    max_nbr_rps25 = max(nbr_rps25, na.rm = TRUE),
    mean_nbr_rps25 = mean(nbr_rps25, na.rm = TRUE),
    any_nbr_cap = any(nbr %in% cap_states$abb),
    self_cap = first(abb) %in% cap_states$abb,
    .groups = "drop"
  )
write_csv(rps_border_summary, file.path(out_dir, "hunt1_desc_border_exposure_35.csv"))
cat("\nNon-capped Discovery states bordering a Capped Discovery state:\n")
print(rps_border_summary %>% filter(!self_cap & any_nbr_cap), n = 20)

cat("\nDONE hunt1_01_descriptives.R\n")
