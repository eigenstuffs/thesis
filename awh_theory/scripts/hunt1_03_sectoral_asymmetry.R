#!/usr/bin/env Rscript
# hunt1_03_sectoral_asymmetry.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery")
# Part 2: Sectoral Asymmetry ("Concentrated Grids vs. Diffuse Consumers", 1998-2024)
# Compares ALL FIVE SEDS CO2 sectors + aggregates + end-use fuels + direct consumer price elasticities.
# STRICT FE DISCIPLINE: State + Year FE ONLY (abb + year), clustered by abb.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir  <- file.path(base_dir, "awh_theory/outputs")

# 1. LOAD & STRICTLY QUARANTINE TO DISCOVERY 35
raw_panel <- readRDS(file.path(base_dir, "awh_theory/data/theory_panel_1998_2026.rds"))
df <- raw_panel %>% filter(split == "discovery")
rm(raw_panel); gc()
stopifnot(n_distinct(df$abb) == 35, all(df$split == "discovery"), !("DC" %in% df$abb))

# 2. DERIVE SECTORAL VARIABLES, IMPLIED CPI DEFLATOR, REAL FUEL PRICES, AND LAGS
sd_irt <- sd(df$irt_audited_2026[df$year >= 1998 & df$year <= 2025], na.rm = TRUE)
sd_pz  <- sd(df$policy_zscore_binding[df$year >= 1998 & df$year <= 2025], na.rm = TRUE)

df <- df %>%
  arrange(abb, year) %>%
  mutate(
    # Exact implied CPI deflator to 2024$ from electricity price nominal vs real2024
    cpi_factor_2024 = ifelse(!is.na(electricityprice_nominal) & electricityprice_nominal > 0,
                             electricityprice_real2024 / electricityprice_nominal, NA_real_),
    # Real fuel prices (2024 $/MMBtu)
    p_motorgas_real = seds_MGACD * cpi_factor_2024,
    p_gas_res_real  = seds_NGRCD * cpi_factor_2024,
    p_gas_ind_real  = seds_NGICD * cpi_factor_2024,
    ln_p_motorgas_real = ifelse(p_motorgas_real > 0, log(p_motorgas_real), NA_real_),
    ln_p_gas_res_real  = ifelse(p_gas_res_real > 0, log(p_gas_res_real), NA_real_),
    ln_gastax_real     = ifelse(z_gasoline_tax_real_cpi > 0, log(z_gasoline_tax_real_cpi), NA_real_),

    # SEDS electric CO2 per capita (for exact apples-to-apples 5-sector SEDS comparison)
    co2_elec_seds_pc    = ifelse(co2seds_TEEIE > 0, co2seds_TEEIE * 1e6 / pop, NA_real_),
    ln_co2_elec_seds_pc = ifelse(co2_elec_seds_pc > 0, log(co2_elec_seds_pc), NA_real_),

    # End-use energy per capita (BBtu / pop -> log)
    ln_res_gas_pc  = ifelse(seds_NGRCB > 0, log(seds_NGRCB / pop), NA_real_),
    ln_com_gas_pc  = ifelse(seds_NGCCB > 0, log(seds_NGCCB / pop), NA_real_),
    ln_ind_gas_pc  = ifelse(seds_NGICB > 0, log(seds_NGICB / pop), NA_real_),
    ln_res_elec_pc = ifelse(seds_ESRCB > 0, log(seds_ESRCB / pop), NA_real_),
    ln_com_elec_pc = ifelse(seds_ESCCB > 0, log(seds_ESCCB / pop), NA_real_),
    ln_ind_elec_pc = ifelse(seds_ESICB > 0, log(seds_ESICB / pop), NA_real_),
    ln_distillate_trans_pc = ifelse(seds_DFACB > 0, log(seds_DFACB / pop), NA_real_),

    # Sector shares of total SEDS CO2
    sh_co2_elec  = 100 * co2seds_TEEIE / co2seds_TETCE,
    sh_co2_trans = 100 * co2seds_TEACE / co2seds_TETCE,
    sh_co2_res   = 100 * co2seds_TERCE / co2seds_TETCE,
    sh_co2_com   = 100 * co2seds_TECCE / co2seds_TETCE,
    sh_co2_ind   = 100 * co2seds_TEICE / co2seds_TETCE,

    # Scaled policy instruments
    p_irt_sd          = irt_audited_2026 / sd_irt,
    p_pz_bind_sd      = policy_zscore_binding / sd_pz,
    p_ghg_cap         = environment_ghg_cap_audited,
    p_ghg_cap_econwide= as.integer(environment_ghg_cap_audited == 1 & abb %in% c("CA", "WA")),
    p_ghg_cap_rggi    = as.integer(environment_ghg_cap_audited == 1 & !(abb %in% c("CA", "WA", "HI"))),
    p_rps_lbnl_10pp   = lbnl_rps_effective_target_pct / 10,
    p_eers            = x_eers,
    p_decoup_elec     = w4_electric_decoupling_21,
    p_decoup_gas      = w4_gas_decoupling_21,
    p_decoup_gas_bin  = as.integer(w4_gas_decoupling_21 > 0),
    p_ca_car          = environment_CA_car_emissions_standards_21,
    p_ghg_std         = ghg_standards_audited,
    p_gastax_10c      = z_gasoline_tax_real_cpi * 10
  ) %>%
  group_by(abb) %>%
  mutate(
    across(
      c(p_irt_sd, p_pz_bind_sd, p_ghg_cap, p_ghg_cap_econwide, p_ghg_cap_rggi,
        p_rps_lbnl_10pp, p_eers, p_decoup_elec, p_decoup_gas, p_decoup_gas_bin,
        p_ca_car, p_ghg_std, p_gastax_10c, ln_gastax_real,
        ln_p_motorgas_real, ln_p_elec_all, ln_p_elec_res, ln_p_elec_ind, ln_p_gas_res_real),
      list(l1 = ~dplyr::lag(.x, 1), l3 = ~dplyr::lag(.x, 3)),
      .names = "{.col}_{.fn}"
    )
  ) %>%
  ungroup()

# 3. DESCRIPTIVES FIRST: SECTOR SHARES, OUTLIERS, AND 2000->2024 CHANGES
cat("=== PART 2 DESCRIPTIVES FIRST: 5-SECTOR CO2 STRUCTURE (DISCOVERY 35, 1998-2024) ===\n")

sec_shares <- df %>%
  filter(year %in% c(2000, 2010, 2020, 2024)) %>%
  group_by(year) %>%
  summarise(
    n = n(),
    elec_pct  = mean(sh_co2_elec, na.rm = TRUE),
    trans_pct = mean(sh_co2_trans, na.rm = TRUE),
    res_pct   = mean(sh_co2_res, na.rm = TRUE),
    com_pct   = mean(sh_co2_com, na.rm = TRUE),
    ind_pct   = mean(sh_co2_ind, na.rm = TRUE),
    tot_pc_mt = mean(co2seds_TETCE * 1e6 / pop, na.rm = TRUE),
    .groups = "drop"
  )
cat("Mean state-level sector shares of total CO2 (%):\n")
print(sec_shares, width = 140)

# Check outliers in ln_co2_res_pc and ln_co2_com_pc
cat("\nLowest 10 states in 2024 residential CO2/pc (checking near-zero heating outliers like HI/FL):\n")
print(
  df %>% filter(year == 2024) %>%
    arrange(co2_res_pc) %>%
    select(abb, co2_res_pc, ln_co2_res_pc, co2_com_pc, ln_co2_com_pc, co2_trans_pc, co2_ind_pc, co2_elec_seds_pc) %>%
    head(10),
  width = 140
)

# 2000->2024 log changes by 2024 IRT split & Policy Tier
tier_df <- df %>%
  filter(year <= 2024) %>%
  group_by(abb) %>%
  summarise(
    has_cap = any(environment_ghg_cap_audited > 0, na.rm = TRUE),
    has_rps = any(x_rps_binding_audited > 0, na.rm = TRUE),
    has_car = any(environment_CA_car_emissions_standards_21 > 0, na.rm = TRUE),
    irt_24  = first(irt_audited_2026[year == 2024]),
    .groups = "drop"
  ) %>%
  mutate(
    policy_tier = case_when(has_cap ~ "1_CapAndTrade", has_rps ~ "2_RPS_NoCap", TRUE ~ "3_NoRPS_NoCap"),
    irt_high = ifelse(irt_24 >= median(irt_24, na.rm = TRUE), "High_IRT", "Low_IRT")
  )

sec_changes <- df %>%
  filter(year %in% c(2000, 2024)) %>%
  select(abb, year, ln_co2_total_pc, ln_co2_elec_seds_pc, ln_co2_nonelec_pc,
         ln_co2_trans_pc, ln_motorgas_pc, ln_co2_res_pc, ln_co2_com_pc, ln_co2_bldg_pc, ln_co2_ind_pc,
         ln_res_gas_pc, ln_res_elec_pc, ln_ind_elec_pc) %>%
  pivot_longer(-c(abb, year), names_to = "var", values_to = "val") %>%
  pivot_wider(names_from = year, values_from = val, names_prefix = "y") %>%
  mutate(d_2000_2024 = y2024 - y2000) %>%
  left_join(tier_df, by = "abb")

sec_chg_tier <- sec_changes %>%
  group_by(policy_tier, var) %>%
  summarise(mean_d = mean(d_2000_2024, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = policy_tier, values_from = mean_d) %>%
  mutate(Cap_minus_NoRPS = `1_CapAndTrade` - `3_NoRPS_NoCap`,
         RPS_minus_NoRPS = `2_RPS_NoCap` - `3_NoRPS_NoCap`)
write_csv(sec_chg_tier, file.path(out_dir, "hunt1_desc_sectoral_changes_2000_2024.csv"))

cat("\nRaw 2000-2024 Mean Log Changes Across Sectors by Policy Tier (Discovery 35):\n")
print(sec_chg_tier, n = 20, width = 140)

# Check which Discovery states adopted CA car standards and gas decoupling
cat("\nAdoption counts (1998-2024) in Discovery 35:\n")
cat("  CA Car Standards (since 2002):", sum(tier_df$has_car), "states ->",
    paste(sort(tier_df$abb[tier_df$has_car]), collapse = ", "), "\n")
gas_dec_states <- df %>% filter(year <= 2024) %>% group_by(abb) %>%
  summarise(ever = any(w4_gas_decoupling_21 > 0, na.rm = TRUE), .groups = "drop")
cat("  Gas Decoupling:", sum(gas_dec_states$ever), "states\n")
cat("  Real gasoline tax range (1998-2024): min=",
    round(min(df$z_gasoline_tax_real_cpi[df$year <= 2024]), 3),
    "max=", round(max(df$z_gasoline_tax_real_cpi[df$year <= 2024]), 3),
    "within-state SD=", round(sd(resid(lm(z_gasoline_tax_real_cpi ~ factor(abb) + factor(year), data = df %>% filter(year <= 2024)))), 4), "\n\n")

# 4. MAIN SECTORAL ASYMMETRY MATRIX (TWFE: State + Year FE, clustered by abb)
sec_outcomes <- c(
  "ln_co2_total_pc", "ln_co2_elec_seds_pc", "ln_co2_nonelec_pc",
  "ln_co2_trans_pc", "ln_motorgas_pc", "ln_distillate_trans_pc",
  "ln_co2_res_pc", "ln_co2_com_pc", "ln_co2_bldg_pc", "ln_co2_ind_pc",
  "ln_res_gas_pc", "ln_res_elec_pc", "ln_com_elec_pc", "ln_ind_elec_pc"
)

sec_policies_l1 <- c(
  "p_irt_sd_l1", "p_pz_bind_sd_l1", "p_ghg_cap_l1",
  "p_ghg_cap_econwide_l1", "p_ghg_cap_rggi_l1",
  "p_rps_lbnl_10pp_l1", "p_eers_l1", "p_decoup_elec_l1",
  "p_decoup_gas_l1", "p_decoup_gas_bin_l1",
  "p_ca_car_l1", "p_ghg_std_l1",
  "p_gastax_10c_l1", "ln_gastax_real_l1",
  "ln_p_motorgas_real_l1", "ln_p_elec_all_l1", "ln_p_elec_res_l1", "ln_p_elec_ind_l1", "ln_p_gas_res_real_l1"
)
sec_policies_l3 <- sub("_l1$", "_l3", sec_policies_l1)

# Contemporaneous prices too (price demand response is often fast/same-year!)
price_contemp <- c("p_gastax_10c", "ln_gastax_real", "ln_p_motorgas_real", "ln_p_elec_all", "ln_p_elec_res", "ln_p_elec_ind", "ln_p_gas_res_real")

run_fe_one <- function(data, y, x, add_weather = FALSE) {
  d <- data %>% filter(!is.na(.data[[y]]), !is.na(.data[[x]]))
  if (add_weather) d <- d %>% filter(!is.na(CDD), !is.na(HDD))
  if (nrow(d) < 50 || sd(d[[x]]) == 0) return(NULL)
  rhs <- if (add_weather) paste0(x, " + CDD + HDD") else x
  fml <- as.formula(paste0(y, " ~ ", rhs, " | abb + year"))
  m <- feols(fml, data = d, cluster = ~abb)
  ct <- coeftable(m)
  tibble(
    outcome = y, policy = x,
    beta = ct[1, 1], se = ct[1, 2], tstat = ct[1, 3], pval = ct[1, 4],
    n = nobs(m), n_states = n_distinct(d$abb),
    yr_min = min(d$year), yr_max = max(d$year)
  )
}

sec_res <- list()
idx <- 1
for (spec in list(
  list(name = "2000_2024_all35_l1", d = df %>% filter(year >= 2000, year <= 2024), pvec = sec_policies_l1, w = FALSE),
  list(name = "1998_2024_all35_l1", d = df %>% filter(year >= 1998, year <= 2024), pvec = sec_policies_l1, w = FALSE),
  list(name = "2000_2024_all35_l3", d = df %>% filter(year >= 2000, year <= 2024), pvec = sec_policies_l3, w = FALSE),
  list(name = "2000_2024_all35_t0price", d = df %>% filter(year >= 2000, year <= 2024), pvec = price_contemp, w = FALSE),
  list(name = "2000_2024_noHI_noVT_l1", d = df %>% filter(year >= 2000, year <= 2024, !(abb %in% c("HI", "VT"))), pvec = sec_policies_l1, w = FALSE),
  list(name = "2000_2020_weather_l1", d = df %>% filter(year >= 2000, year <= 2020), pvec = sec_policies_l1, w = TRUE)
)) {
  for (p in spec$pvec) {
    for (y in sec_outcomes) {
      r <- run_fe_one(spec$d, y, p, add_weather = spec$w)
      if (!is.null(r)) {
        r$spec <- spec$name
        sec_res[[idx]] <- r
        idx <- idx + 1
      }
    }
  }
}
sec_df <- bind_rows(sec_res)
write_csv(sec_df, file.path(out_dir, "hunt1_sectoral_asymmetry_twfe.csv"))

# Print clean matrix: rows = policy/price, cols = 6 core CO2 outcomes (2000-2024, lag 1)
cat("\n=== SECTORAL ASYMMETRY MATRIX: 2000-2024, ALL 35 DISCOVERY STATES (LAG 1, State + Year FE) ===\n")
core_y <- c("ln_co2_total_pc", "ln_co2_elec_seds_pc", "ln_co2_nonelec_pc",
            "ln_co2_trans_pc", "ln_co2_bldg_pc", "ln_co2_ind_pc")
print(
  sec_df %>%
    filter(spec == "2000_2024_all35_l1", outcome %in% core_y) %>%
    mutate(cell = sprintf("%.3f (%.3f)%s", beta, se,
                          ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.1, "*", ""))))) %>%
    select(policy, outcome, cell) %>%
    pivot_wider(names_from = outcome, values_from = cell) %>%
    select(policy, all_of(core_y)),
  n = 25, width = 190
)

cat("\n=== SUB-SECTOR & END-USE MATRIX: 2000-2024, ALL 35 DISCOVERY STATES (LAG 1) ===\n")
sub_y <- c("ln_motorgas_pc", "ln_co2_res_pc", "ln_co2_com_pc", "ln_res_gas_pc", "ln_res_elec_pc", "ln_ind_elec_pc")
print(
  sec_df %>%
    filter(spec == "2000_2024_all35_l1", outcome %in% sub_y) %>%
    mutate(cell = sprintf("%.3f (%.3f)%s", beta, se,
                          ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.1, "*", ""))))) %>%
    select(policy, outcome, cell) %>%
    pivot_wider(names_from = outcome, values_from = cell) %>%
    select(policy, all_of(sub_y)),
  n = 25, width = 190
)

cat("\n=== CONTEMPORANEOUS (t=0) DIRECT CONSUMER PRICE ELASTICITIES (2000-2024, State + Year FE) ===\n")
print(
  sec_df %>%
    filter(spec == "2000_2024_all35_t0price",
           outcome %in% c("ln_co2_total_pc", "ln_co2_elec_seds_pc", "ln_co2_trans_pc", "ln_motorgas_pc",
                          "ln_co2_bldg_pc", "ln_res_gas_pc", "ln_res_elec_pc", "ln_ind_elec_pc")) %>%
    mutate(cell = sprintf("%.3f (%.3f)%s", beta, se,
                          ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.1, "*", ""))))) %>%
    select(policy, outcome, cell) %>%
    pivot_wider(names_from = outcome, values_from = cell),
  n = 15, width = 190
)

cat("\n=== ROBUSTNESS: LAG 3 (2000-2024) CORE 6 SECTORS ===\n")
print(
  sec_df %>%
    filter(spec == "2000_2024_all35_l3", outcome %in% core_y) %>%
    mutate(cell = sprintf("%.3f (%.3f)%s", beta, se,
                          ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.1, "*", ""))))) %>%
    select(policy, outcome, cell) %>%
    pivot_wider(names_from = outcome, values_from = cell) %>%
    select(policy, all_of(core_y)),
  n = 25, width = 190
)

cat("\n=== ROBUSTNESS: WEATHER CONTROLS (CDD+HDD, 2000-2020) CORE 6 SECTORS ===\n")
print(
  sec_df %>%
    filter(spec == "2000_2020_weather_l1",
           policy %in% c("p_irt_sd_l1", "p_ghg_cap_l1", "p_rps_lbnl_10pp_l1", "p_eers_l1",
                         "p_decoup_gas_l1", "p_ca_car_l1", "p_gastax_10c_l1", "ln_p_elec_all_l1", "ln_p_gas_res_real_l1"),
           outcome %in% core_y) %>%
    mutate(cell = sprintf("%.3f (%.3f)%s", beta, se,
                          ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.1, "*", ""))))) %>%
    select(policy, outcome, cell) %>%
    pivot_wider(names_from = outcome, values_from = cell) %>%
    select(policy, all_of(core_y)),
  n = 15, width = 190
)

# 5. HORSE RACE: GASOLINE TAX vs CA CAR STANDARDS ON TRANSPORT CO2 & MOTOR GASOLINE
cat("\n=== TRANSPORT HORSE RACE: GASOLINE TAX vs CA CAR STANDARDS vs CAP (2002-2024, State + Year FE) ===\n")
d_tr <- df %>% filter(year >= 2002, year <= 2024)
for (y in c("ln_co2_trans_pc", "ln_motorgas_pc", "ln_co2_nonelec_pc", "ln_co2_total_pc")) {
  m1 <- feols(as.formula(paste0(y, " ~ p_gastax_10c_l1 + p_ca_car_l1 + p_ghg_cap_l1 + p_irt_sd_l1 | abb + year")),
              data = d_tr, cluster = ~abb)
  cat(sprintf("\nOutcome: %s (N=%d)\n", y, nobs(m1)))
  print(coeftable(m1))
}

# 6. STAGGERED EVENT STUDIES FOR SECTORAL POLICIES (CA CAR, GAS DECOUPLING, CAP ON NON-ELEC, REAL GAS TAX HIKES)
cat("\n=== SECTORAL EVENT STUDIES (sunab & LP-DiD, State + Year FE) ===\n")
sec_cohorts <- df %>%
  filter(year >= 1998, year <= 2024) %>%
  group_by(abb) %>%
  summarise(
    g_ca_car    = ifelse(any(environment_CA_car_emissions_standards_21 > 0, na.rm = TRUE),
                         min(year[environment_CA_car_emissions_standards_21 > 0], na.rm = TRUE), 10000),
    g_gas_dec   = ifelse(any(w4_gas_decoupling_21 > 0, na.rm = TRUE),
                         min(year[w4_gas_decoupling_21 > 0], na.rm = TRUE), 10000),
    g_cap_eff   = ifelse(any(environment_ghg_cap_audited > 0, na.rm = TRUE),
                         min(year[environment_ghg_cap_audited > 0], na.rm = TRUE), 10000),
    # First large real gas tax jump (>= $0.04/gal real YoY increase)
    g_gastax_hi = ifelse(any(d_gastax_real >= 0.04, na.rm = TRUE),
                         min(year[d_gastax_real >= 0.04], na.rm = TRUE), 10000),
    .groups = "drop"
  )

cat("Sectoral event-study cohorts:\n")
for (gcol in setdiff(names(sec_cohorts), "abb")) {
  v <- sec_cohorts[[gcol]]
  cat(sprintf("  %-12s: always(<=2002/1998)=%d, switchers=%d, never=%d | years: %s\n",
              gcol, sum(v <= 1998), sum(v > 1998 & v < 10000), sum(v == 10000),
              paste(sort(unique(v[v > 1998 & v < 10000])), collapse = ",")))
}

df_sec_es <- df %>% filter(year >= 1998, year <= 2024) %>% left_join(sec_cohorts, by = "abb")

es_pairs <- list(
  list(g = "g_ca_car",    ymin = 2002, outs = c("ln_co2_trans_pc", "ln_motorgas_pc", "ln_co2_nonelec_pc")),
  list(g = "g_gas_dec",   ymin = 1998, outs = c("ln_co2_res_pc", "ln_co2_bldg_pc", "ln_res_gas_pc")),
  list(g = "g_cap_eff",   ymin = 1998, outs = c("ln_co2_elec_seds_pc", "ln_co2_nonelec_pc", "ln_co2_trans_pc", "ln_co2_bldg_pc", "ln_co2_ind_pc", "ln_co2_total_pc")),
  list(g = "g_gastax_hi", ymin = 1998, outs = c("ln_co2_trans_pc", "ln_motorgas_pc", "ln_co2_nonelec_pc", "ln_co2_total_pc", "z_gasoline_tax_real_cpi"))
)

sec_es_diag <- list()
sec_es_full <- list()
for (ep in es_pairs) {
  dsub <- df_sec_es %>% filter(year >= ep$ymin, .data[[ep$g]] > ep$ymin)
  for (y in ep$outs) {
    d2 <- dsub %>% filter(!is.na(.data[[y]]))
    fml <- as.formula(paste0(y, " ~ sunab(", ep$g, ", year, ref.p = -1) | abb + year"))
    m <- tryCatch(feols(fml, data = d2, cluster = ~abb), error = function(e) NULL)
    if (is.null(m)) next
    ct <- as.data.frame(coeftable(m))
    ct$term <- rownames(ct)
    ct <- ct %>%
      mutate(rel_t = suppressWarnings(as.integer(sub("^year::", "", term))),
             shock = ep$g, outcome = y, n = nobs(m)) %>%
      filter(!is.na(rel_t), rel_t >= -5, rel_t <= 8) %>%
      rename(beta = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`)
    sec_es_full[[length(sec_es_full) + 1]] <- as_tibble(ct)

    pre_p <- NA_real_
    wt <- tryCatch(wald(m, keep = "^year::-(2|3|4|5)$", print = FALSE), error = function(e) NULL)
    if (!is.null(wt)) pre_p <- as.numeric(wt["p"])

    att_post <- tryCatch({
      s_att <- summary(m, agg = "att")
      c(est = s_att$coeftable[1, 1], se = s_att$coeftable[1, 2], p = s_att$coeftable[1, 4])
    }, error = function(e) c(est = NA_real_, se = NA_real_, p = NA_real_))

    sec_es_diag[[length(sec_es_diag) + 1]] <- tibble(
      shock = ep$g, outcome = y,
      att = att_post["est"], att_se = att_post["se"], att_p = att_post["p"],
      pre_wald_p = pre_p,
      b_m4 = ifelse(any(ct$rel_t == -4), ct$beta[ct$rel_t == -4], NA_real_),
      b_m2 = ifelse(any(ct$rel_t == -2), ct$beta[ct$rel_t == -2], NA_real_),
      b_p0 = ifelse(any(ct$rel_t == 0),  ct$beta[ct$rel_t == 0],  NA_real_),
      b_p2 = ifelse(any(ct$rel_t == 2),  ct$beta[ct$rel_t == 2],  NA_real_),
      b_p4 = ifelse(any(ct$rel_t == 4),  ct$beta[ct$rel_t == 4],  NA_real_),
      b_p6 = ifelse(any(ct$rel_t == 6),  ct$beta[ct$rel_t == 6],  NA_real_),
      n = nobs(m)
    )
  }
}

sec_es_diag_df <- bind_rows(sec_es_diag)
sec_es_full_df <- bind_rows(sec_es_full)
write_csv(sec_es_diag_df, file.path(out_dir, "hunt1_sectoral_sunab_summary.csv"))
write_csv(sec_es_full_df, file.path(out_dir, "hunt1_sectoral_sunab_full.csv"))

print(
  sec_es_diag_df %>%
    mutate(att_str = sprintf("%.3f (%.3f)%s", att, att_se,
                             ifelse(att_p < 0.01, "***", ifelse(att_p < 0.05, "**", ifelse(att_p < 0.1, "*", ""))))) %>%
    select(shock, outcome, att_str, pre_wald_p, b_m4, b_m2, b_p0, b_p2, b_p4, b_p6, n),
  n = 30, width = 180
)

cat("\nDONE hunt1_03_sectoral_asymmetry.R\n")
