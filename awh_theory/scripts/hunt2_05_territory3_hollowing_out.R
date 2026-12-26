#!/usr/bin/env Rscript
# hunt2_05_territory3_hollowing_out.R
# STRICTLY Discovery 35 (split == "discovery").
# Territory 3: The "Hollowing-Out / Exemption Gradient" Theory
#   3A) Clean audit & decomposition of statutory hollowing-out across all 20 RPS-adopting Discovery states
#       (separating KS capacity-based artifact and PA phase-in from true load exemptions & EE/legacy carve-outs)
#   3B) Cross-sectional & adoption-year determinants (OLS + Spearman + exact permutation p-values)
#   3C) Panel test (State + Year FE): Does effective target drive decarbonization/cost while the
#       hollowed-out wedge (rps_headline_minus_eff) is inert?!

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
})

options(width = 160)

panel_raw <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds")
df <- panel_raw %>% filter(split == "discovery", abb != "DC")
rm(panel_raw)
stopifnot(n_distinct(df$abb) == 35, all(df$split == "discovery"), !("DC" %in% df$abb))

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs"

df <- df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    pure_rec_market = as.integer(abb %in% c("IL", "MA", "MD", "ME", "NJ", "OH", "PA", "RI")),
    base_gen_to_sales = mean(gen_to_sales[year %in% 1998:2006], na.rm = TRUE),
    base_net_import = 1 - base_gen_to_sales,
    base_nuclear_pct = mean(nucleargen_pct[year %in% 1998:2005], na.rm = TRUE),
    base_hydro_pct = mean(hydrogen_pct[year %in% 1998:2005], na.rm = TRUE),
    base_mfg_gdp = mean(sh_realgdp_mfg[year %in% 1998:2005], na.rm = TRUE),
    base_util_gdp = mean(sh_realgdp_utilities[year %in% 1998:2005], na.rm = TRUE),
    # Clean exempt load share: ONLY when lbnl_rps_applicable_sales_gwh > 0 (fixes KS capacity-RPS artifact!)
    exempt_load_clean = ifelse(lbnl_rps_target_pct > 0 & lbnl_rps_applicable_sales_gwh > 0,
                               1 - lbnl_rps_applicable_share, NA_real_),
    # Fraction of headline target hollowed out: (x_rps - lbnl_eff) / x_rps (truncated at 0 or raw)
    hollow_frac_raw = ifelse(x_rps_binding_audited > 0 & !is.na(lbnl_rps_effective_target_pct),
                             (x_rps_binding_audited - lbnl_rps_effective_target_pct) / x_rps_binding_audited, NA_real_),
    hollow_frac_pos = pmax(0, hollow_frac_raw),
    nonload_wedge = ifelse(x_rps_binding_audited > 0 & !is.na(lbnl_rps_target_pct),
                           (x_rps_binding_audited - lbnl_rps_target_pct) / x_rps_binding_audited, NA_real_)
  ) %>%
  ungroup()

cat("================================================================================\n")
cat("3A. CLEAN STATE-BY-STATE HOLLOWING-OUT PROFILE (20 RPS STATES, DISCOVERY 35)\n")
cat("================================================================================\n")

rps_st <- df %>%
  group_by(abb) %>%
  filter(any(x_rps_binding_audited > 0, na.rm = TRUE)) %>%
  mutate(first_rps_yr = min(year[x_rps_binding_audited > 0], na.rm = TRUE)) %>%
  summarise(
    first_rps_yr = first(first_rps_yr),
    # Ideology AT adoption year (or 1998 for IA; 2020 for VA since Ideology ends 2020)
    ideo_at_adopt = {
      yr_ref <- min(2020, max(1998, first(first_rps_yr)))
      Ideology[year == yr_ref][1]
    },
    base_ideo = first(Base_Ideology),
    pre21_ideo = first(pre21_Ideology),
    ever_dereg = first(EverDeregulated),
    pure_rec = first(pure_rec_market),
    # Mature-phase exempt load share (years >= first_rps_yr + 2, with applicable_sales_gwh > 0; or all active if <3 yrs)
    exempt_mature = {
      m <- exempt_load_clean[year >= first(first_rps_yr) + 2 & !is.na(exempt_load_clean)]
      if (length(m) > 0) mean(m) else mean(exempt_load_clean, na.rm = TRUE)
    },
    exempt_all = mean(exempt_load_clean, na.rm = TRUE),
    # Hollowing fraction (mature phase)
    hollow_frac_raw_mat = {
      m <- hollow_frac_raw[year >= first(first_rps_yr) + 2 & !is.na(hollow_frac_raw)]
      if (length(m) > 0) mean(m) else mean(hollow_frac_raw, na.rm = TRUE)
    },
    hollow_frac_pos_mat = {
      m <- hollow_frac_pos[year >= first(first_rps_yr) + 2 & !is.na(hollow_frac_pos)]
      if (length(m) > 0) mean(m) else mean(hollow_frac_pos, na.rm = TRUE)
    },
    mean_hl_minus_eff = mean(rps_headline_minus_eff[x_rps_binding_audited > 0], na.rm = TRUE),
    max_rps_2026 = x_rps_binding_audited[year == 2026][1],
    repealed_rps = as.integer(max(x_rps_binding_audited, na.rm = TRUE) >= 5 & x_rps_binding_audited[year == 2026][1] == 0),
    legacy_hydro = max(x_rps_legacy_hydro_flag, na.rm = TRUE),
    w4_rps_max = max(w4_rps_audited, na.rm = TRUE),
    ces_flag = max(w4_rps_ces_flag, na.rm = TRUE),
    ren100_flag = max(w4_rps_100_renewables_only_flag, na.rm = TRUE),
    base_coal = first(Base_CoalGen_Share),
    base_fossil_pc = first(Base_FossilProd_pc),
    base_mining = first(Base_MiningGDP_Share),
    base_nuclear = first(base_nuclear_pct),
    base_hydro = first(base_hydro_pct),
    base_mfg = first(base_mfg_gdp),
    urban_2020 = first(PctUrban_2020),
    wind_cf = first(NREL_Wind_MeanCF),
    solar_cf = first(NREL_Solar_MeanCF),
    base_net_import = first(base_net_import),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.x) | is.infinite(.x), NA_real_, .x))) %>%
  arrange(desc(exempt_mature))

write_csv(rps_st, file.path(out_dir, "hunt2_territory3_rps_hollowing_states.csv"))
print(rps_st %>% select(abb, first_rps_yr, exempt_mature, hollow_frac_raw_mat, hollow_frac_pos_mat, mean_hl_minus_eff,
                        legacy_hydro, ces_flag, ren100_flag, ideo_at_adopt, pre21_ideo, ever_dereg, base_coal, base_nuclear), n = 25)

cat("\n================================================================================\n")
cat("3B. DETERMINANTS OF HOLLOWING-OUT (N = 19-20 RPS STATES; OLS + SPEARMAN + PERM)\n")
cat("================================================================================\n")

set.seed(2026)
perm_cor_p <- function(x, y, B = 5000) {
  ok <- !is.na(x) & !is.na(y)
  x <- x[ok]; y <- y[ok]
  if (length(x) < 5) return(NA_real_)
  obs <- abs(cor(x, y))
  sims <- replicate(B, abs(cor(x, sample(y))))
  mean(sims >= obs)
}

outcomes_t3 <- c("exempt_mature", "hollow_frac_raw_mat", "hollow_frac_pos_mat", "mean_hl_minus_eff", "legacy_hydro")
preds_t3 <- c("ideo_at_adopt", "base_ideo", "pre21_ideo", "base_coal", "base_fossil_pc", "base_mining",
              "ever_dereg", "pure_rec", "base_nuclear", "base_hydro", "base_mfg", "urban_2020", "wind_cf", "solar_cf", "base_net_import")

cor_rows <- list()
for (y in outcomes_t3) {
  for (x in preds_t3) {
    sub <- rps_st %>% filter(!is.na(.data[[y]]), !is.na(.data[[x]]))
    ct_p <- cor.test(sub[[x]], sub[[y]])
    ct_s <- suppressWarnings(cor.test(sub[[x]], sub[[y]], method = "spearman"))
    p_perm <- perm_cor_p(sub[[x]], sub[[y]], B = 3000)
    cor_rows[[length(cor_rows) + 1]] <- tibble(
      outcome = y, predictor = x, n = nrow(sub),
      pearson_r = unname(ct_p$estimate), pearson_p = ct_p$p.value,
      spearman_rho = unname(ct_s$estimate), spearman_p = ct_s$p.value,
      perm_p = p_perm
    )
  }
}
cor_tbl <- bind_rows(cor_rows)
write_csv(cor_tbl, file.path(out_dir, "hunt2_territory3_bivariate_correlations.csv"))

cat("--- Strongest Correlations (p_perm < 0.15 or |spearman_rho| > 0.35) ---\n")
print(cor_tbl %>% filter(perm_p < 0.15 | abs(spearman_rho) > 0.35) %>% arrange(outcome, perm_p), n = 60)

# Multivariate cross-sectional OLS on exempt_mature (N=19, excluding KS artifact) & hollow_frac_pos_mat (N=20)
cat("\n--- Multivariate OLS on Mature Exempt Load Share (N=19 non-KS RPS states) ---\n")
print(summary(lm(exempt_mature ~ pre21_ideo + ever_dereg + base_coal + urban_2020, data = rps_st))$coefficients)
print(summary(lm(exempt_mature ~ ideo_at_adopt + pure_rec + base_mfg + urban_2020, data = rps_st))$coefficients)

cat("\n--- Multivariate OLS on Hollowing Fraction (positive, N=20 RPS states) ---\n")
print(summary(lm(hollow_frac_pos_mat ~ pre21_ideo + ever_dereg + base_coal + urban_2020, data = rps_st))$coefficients)
print(summary(lm(hollow_frac_pos_mat ~ ideo_at_adopt + pure_rec + urban_2020 + base_nuclear, data = rps_st))$coefficients)

# CES (allows nuclear/clean) vs 100% Renewables-Only among the 11 states with 100% targets (w4_rps_max == 3)!
cat("\n--- Among 11 States with 100% Clean/Renewable Mandates (w4_rps_audited == 3): CES vs 100%-Renewables-Only ---\n")
ces11 <- rps_st %>% filter(w4_rps_max == 3)
print(ces11 %>% select(abb, ces_flag, ren100_flag, pre21_ideo, base_nuclear, base_hydro, base_coal, urban_2020, exempt_mature) %>% arrange(desc(ren100_flag), desc(base_nuclear)))
for (v in c("base_nuclear", "pre21_ideo", "base_coal", "urban_2020", "exempt_mature", "base_mfg")) {
  wt <- suppressWarnings(wilcox.test(ces11[[v]] ~ ces11$ces_flag))
  cat(sprintf("CES(N=8) vs 100%%Ren(N=3) on %-14s: med_CES=%.3f vs med_Ren=%.3f | Wilcoxon p=%.4f\n",
              v, median(ces11[[v]][ces11$ces_flag == 1], na.rm = TRUE),
              median(ces11[[v]][ces11$ces_flag == 0], na.rm = TRUE), wt$p.value))
}

# Also compare ALL 35 states: Never-RPS (15) vs Repealed/Weak-RPS vs High-Exempt RPS vs Tight-RPS!
cat("\n--- FULL 35-STATE SPECTRUM: Never-RPS vs Repealed vs High-Exempt (>10%) vs Tight-RPS (<=10%) ---\n")
df %>%
  group_by(abb) %>%
  summarise(
    max_rps = max(x_rps_binding_audited, na.rm = TRUE),
    rps_26 = x_rps_binding_audited[year == 2026][1],
    exempt_m = mean(exempt_load_clean[x_rps_binding_audited > 0], na.rm = TRUE),
    pre21_ideo = first(pre21_Ideology),
    base_coal = first(Base_CoalGen_Share),
    base_mining = first(Base_MiningGDP_Share),
    urban = first(PctUrban_2020),
    ever_dereg = first(EverDeregulated),
    .groups = "drop"
  ) %>%
  mutate(
    tier = case_when(
      max_rps == 0 ~ "1_Never_RPS",
      rps_26 == 0 & max_rps > 0 ~ "2_Repealed_RPS",
      !is.na(exempt_m) & exempt_m > 0.10 ~ "3_HighExempt_RPS(>10%)",
      TRUE ~ "4_Tight_RPS(<=10%)"
    )
  ) %>%
  group_by(tier) %>%
  summarise(
    n = n(),
    mean_ideo = mean(pre21_ideo),
    mean_coal = mean(base_coal),
    mean_mining = mean(base_mining),
    mean_urban = mean(urban),
    share_dereg = mean(ever_dereg),
    states = paste(abb, collapse = ","),
    .groups = "drop"
  ) %>% print()

cat("\n================================================================================\n")
cat("3C. PANEL TEST (State + Year FE): DOES EFFECTIVE TARGET WORK WHILE THE\n")
cat("    HOLLOWED-OUT WEDGE (rps_headline_minus_eff) IS INERT?!\n")
cat("    Decomposition identity: x_rps_binding_audited = lbnl_rps_effective_target_pct + rps_headline_minus_eff\n")
cat("================================================================================\n")

# Restrict to 2000-2025 (where lbnl_rps_effective_target_pct & EIA generation/CO2 are both non-NA)
p_t3 <- df %>%
  filter(year >= 2000, year <= 2025, !is.na(lbnl_rps_effective_target_pct)) %>%
  mutate(
    eff_tgt = lbnl_rps_effective_target_pct,
    wedge = rps_headline_minus_eff,
    # Separate non-legacy-hydro effective target vs legacy-hydro effective target!
    eff_new_renew = ifelse(x_rps_legacy_hydro_flag == 0, eff_tgt, 0),
    eff_leg_hydro = ifelse(x_rps_legacy_hydro_flag == 1, eff_tgt, 0)
  )

extract_fe <- function(mod, label) {
  ct <- coeftable(mod)
  tibble(model = label, term = rownames(ct), est = ct[, 1], se = ct[, 2],
         t_stat = ct[, 3], p_val = ct[, 4], n = mod$nobs,
         r2_within = tryCatch(fitstat(mod, "wr2")[[1]], error = function(e) NA_real_))
}

t3_mods <- list(
  # Non-hydro renewables share (%)
  list(name = "T3_NonHydroRen_Decomp_35st", f = nonhydro_renewgen_pct ~ eff_tgt + wedge | abb + year, d = p_t3),
  list(name = "T3_NonHydroRen_LegHydro_35st", f = nonhydro_renewgen_pct ~ eff_new_renew + eff_leg_hydro + wedge | abb + year, d = p_t3),
  list(name = "T3_WindSolar_Decomp_35st", f = wind_plus_solar_pct ~ eff_tgt + wedge | abb + year, d = p_t3),
  list(name = "T3_WindSolar_LegHydro_35st", f = wind_plus_solar_pct ~ eff_new_renew + eff_leg_hydro + wedge | abb + year, d = p_t3),
  # Electric CO2 per capita (log)
  list(name = "T3_lnCO2Elec_Decomp_35st", f = ln_co2_elec_pc ~ eff_tgt + wedge | abb + year, d = p_t3),
  list(name = "T3_lnCO2Elec_LegHydro_35st", f = ln_co2_elec_pc ~ eff_new_renew + eff_leg_hydro + wedge | abb + year, d = p_t3),
  # Carbon intensity log(CO2/MWh)
  list(name = "T3_lnCO2perMWh_Decomp_35st", f = ln_co2_per_mwh ~ eff_tgt + wedge | abb + year, d = p_t3),
  list(name = "T3_lnCO2perMWh_LegHydro_35st", f = ln_co2_per_mwh ~ eff_new_renew + eff_leg_hydro + wedge | abb + year, d = p_t3),
  # Compliance cost (17 cost-reporting states!)
  list(name = "T3_Cost_Decomp_17st", f = lbnl_rps_cost_pct_bill ~ eff_tgt + wedge | abb + year, d = filter(p_t3, !is.na(lbnl_rps_cost_pct_bill))),
  list(name = "T3_Cost_LegHydro_17st", f = lbnl_rps_cost_pct_bill ~ eff_new_renew + eff_leg_hydro + wedge | abb + year, d = filter(p_t3, !is.na(lbnl_rps_cost_pct_bill))),
  # Same excluding VA (check VA's huge wedge=11 and cost=20!)
  list(name = "T3_Cost_Decomp_16st_noVA", f = lbnl_rps_cost_pct_bill ~ eff_tgt + wedge | abb + year, d = filter(p_t3, !is.na(lbnl_rps_cost_pct_bill), abb != "VA")),
  list(name = "T3_NonHydroRen_20RPSst", f = nonhydro_renewgen_pct ~ eff_new_renew + eff_leg_hydro + wedge | abb + year,
       d = filter(p_t3, abb %in% rps_st$abb)),
  list(name = "T3_lnCO2perMWh_20RPSst", f = ln_co2_per_mwh ~ eff_new_renew + eff_leg_hydro + wedge | abb + year,
       d = filter(p_t3, abb %in% rps_st$abb))
)

t3_tbl <- lapply(t3_mods, function(sp) {
  m <- feols(sp$f, data = sp$d, cluster = ~abb)
  extract_fe(m, sp$name)
}) %>% bind_rows()
write_csv(t3_tbl, file.path(out_dir, "hunt2_territory3_panel_wedge_tests.csv"))
print(t3_tbl, n = 60)

cat("\nDONE hunt2_05_territory3_hollowing_out.R\n")
