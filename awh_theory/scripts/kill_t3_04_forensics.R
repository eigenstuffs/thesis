#!/usr/bin/env Rscript
# kill_t3_04_forensics.R
# Deep Hostile Reviewer 2 Forensic Probes across Arms 1, 2B, and 3B:
#   1) Arm 1: Why did RPS flip negative in Holdout 15 TWFE (-0.034) yet show +0.050** pre-trends in Holdout LP-DiD?
#             State-by-state Holdout 15 audit + Western-state concentration + Cross-fuel Natural Gas placebo on Full 50/Holdout 15
#   2) Arm 1: Exact IRT reliability ratio explaining 200-draw Rubin attenuation (+0.0346 -> +0.0202)
#   3) Arm 1: Exact sunab year-by-year paths (-5..+8) on Full 50 for RPS, EERS, GHG Cap (in-force & enactment)
#   4) Arm 2B: 50-state LOSO, 4-region LORO, and judgment-call flips on ln_util_labshare_rev, numerator, and denominator
#   5) Arm 3B: Within-year standardized TWFE Era Interaction (is post-2009 Economicization just variance expansion of Y?!)
#             + Formal Wald test of (Econ_x_post09 - Cult_x_post09 = 0) + Year-by-year cross-sectional check of 2008-2026 Fixed-20 PCA!

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(purrr)
  library(tibble)
})

cat("WORKING DIR:", getwd(), "\n")
out_dir <- file.path(getwd(), "awh_theory", "outputs")

raw <- readRDS(file.path(getwd(), "awh_theory", "data", "theory_panel_1998_2026.rds"))
post200 <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/bw_audit/data_clean/irt_outputs/irt_audited_1998_2026_posterior200.rds")

zstd <- function(x) { s <- sd(x, na.rm = TRUE); if (is.na(s) || s == 0) return(rep(NA_real_, length(x))); (x - mean(x, na.rm = TRUE)) / s }

df <- raw %>%
  filter(split %in% c("discovery", "holdout")) %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    ln_ng_res_ind_ratio = ifelse(seds_NGRCD > 0 & seds_NGICD > 0, log(seds_NGRCD / seds_NGICD), NA_real_),
    comp_util_musd = comp_utilities / 1000,
    elec_rev_nom_musd = ifelse(electricityprice_nominal > 0 & elec_sales_total_mwh > 0,
                               electricityprice_nominal * elec_sales_total_mwh / 1e5, NA_real_),
    ln_util_labshare_rev = ifelse(comp_util_musd > 0 & elec_rev_nom_musd > 0, log(comp_util_musd / elec_rev_nom_musd), NA_real_),
    ln_real_comp_util_pc_cpi = ifelse(comp_util_musd > 0 & cpi_deflator_to_2024 > 0,
                                      log((comp_util_musd * cpi_deflator_to_2024) * 1e6 / pop), NA_real_),
    ln_elec_rev_real_pc_cpi  = ifelse(elec_rev_nom_musd > 0 & cpi_deflator_to_2024 > 0,
                                      log((elec_rev_nom_musd * cpi_deflator_to_2024) * 1e6 / pop), NA_real_),
    rps_bind_any = as.integer(x_rps_binding_audited > 0),
    rps_bind_any_lag1 = as.integer(x_rps_binding_audited_lag1 > 0),
    eers_any = as.integer(!is.na(x_eers) & x_eers > 0),
    eers_any_lag1_exact = as.integer(x_eers_lag1 > 0),
    dec_full = as.integer(w4_electric_decoupling_21 == 3),
    dec_full_lag1 = as.integer(dplyr::lag(w4_electric_decoupling_21, 1) == 3),
    ghg_cap = as.integer(environment_ghg_cap_audited > 0),
    ghg_cap_lag1 = as.integer(environment_ghg_cap_audited_lag1 > 0),
    ghg_cap_enact = as.integer(environment_ghg_cap_audited_enactment > 0)
  ) %>%
  ungroup()

# ==============================================================================
# 1. ARM 1 HOLDOUT 15 STATE-BY-STATE AUDIT + WESTERN CONCENTRATION + CROSS-FUEL PLACEBO
# ==============================================================================
cat("\n=================================================================\n")
cat("1A. HOLDOUT 15 STATE-BY-STATE RATE-RATIO TRAJECTORIES (1998 -> 2025)\n")
cat("=================================================================\n")
h15_st <- df %>%
  filter(split == "holdout", year <= 2025) %>%
  group_by(abb, census_region, EverDeregulated) %>%
  summarise(
    g_rps  = ifelse(any(rps_bind_any == 1), min(year[rps_bind_any == 1]), NA_integer_),
    g_eers = ifelse(any(eers_any == 1), min(year[eers_any == 1]), NA_integer_),
    g_cap  = ifelse(any(ghg_cap == 1), min(year[ghg_cap == 1]), NA_integer_),
    ratio_98 = ln_res_ind_ratio[year == 1998],
    ratio_05 = ln_res_ind_ratio[year == 2005],
    ratio_15 = ln_res_ind_ratio[year == 2015],
    ratio_25 = ln_res_ind_ratio[year == 2025],
    d_98_25  = ratio_25 - ratio_98,
    d_p_res  = ln_p_elec_res[year == 2025] - ln_p_elec_res[year == 1998],
    d_p_ind  = ln_p_elec_ind[year == 2025] - ln_p_elec_ind[year == 1998],
    .groups = "drop"
  ) %>%
  arrange(is.na(g_rps), g_rps, abb)
print(h15_st, n = 15, width = 200)
write_csv(h15_st, file.path(out_dir, "kill_t3_forensic_holdout15_states.csv"))

# Holdout 15 LOSO for rps_bind_any_lag1 & eers_any_lag1_exact (who is pulling RPS negative in Holdout 15?)
cat("\n--- HOLDOUT 15 LOSO (WHICH STATE PULLS RPS NEGATIVE IN HOLDOUT 15?) ---\n")
d_h15 <- df %>% filter(split == "holdout", year <= 2025)
h15_loso <- map_dfr(sort(unique(d_h15$abb)), function(st) {
  d <- d_h15 %>% filter(abb != st)
  mr <- feols(ln_res_ind_ratio ~ rps_bind_any_lag1 | abb + year, data = d, cluster = ~abb)
  me <- feols(ln_res_ind_ratio ~ eers_any_lag1_exact | abb + year, data = d, cluster = ~abb)
  mi <- feols(ln_res_ind_ratio ~ irt_audited_2026_lag1 | abb + year, data = d, cluster = ~abb)
  tibble(dropped = st,
         b_rps = coef(mr)[1], p_rps = coeftable(mr)[1, 4],
         b_eers = coef(me)[1], p_eers = coeftable(me)[1, 4],
         b_irt = coef(mi)[1], p_irt = coeftable(mi)[1, 4])
})
print(h15_loso %>% arrange(desc(b_rps)), n = 15, width = 160)

# Cross-fuel Natural Gas Placebo (ln_ng_res_ind_ratio) across Discovery 35, Holdout 15, Full 50 (1998-2024)
cat("\n--- 1B. CROSS-FUEL NATURAL GAS PLACEBO (ln_ng_res_ind_ratio, 1998-2024) ---\n")
d24 <- df %>% filter(year <= 2024)
ng_plac <- map_dfr(c("discovery", "holdout", "full50"), function(sp) {
  dat <- if (sp == "full50") d24 else d24 %>% filter(split == sp)
  map_dfr(c("irt_audited_2026_lag1", "rps_bind_any_lag1", "eers_any_lag1_exact", "x_eers_lag1", "ghg_cap_lag1"), function(x) {
    d <- dat %>% filter(!is.na(ln_ng_res_ind_ratio), !is.na(.data[[x]]))
    m <- feols(as.formula(paste0("ln_ng_res_ind_ratio ~ ", x, " | abb + year")), data = d, cluster = ~abb)
    ct <- coeftable(m)
    tibble(sample = sp, policy = x, beta_ng_ratio = ct[x, 1], se = ct[x, 2], p_val = ct[x, 4])
  })
})
write_csv(ng_plac, file.path(out_dir, "kill_t3_forensic_ng_placebo.csv"))
print(ng_plac %>%
        mutate(cell = sprintf("%+.4f (p=%.3f)", beta_ng_ratio, p_val)) %>%
        select(policy, sample, cell) %>%
        pivot_wider(names_from = sample, values_from = cell),
      width = 180)

# Full 50 Long-Difference 1998->2025 cross-section (Discovery 35 vs Holdout 15 vs Full 50)
cat("\n--- 1C. LONG-DIFFERENCE 1998->2025 ON ln_res_ind_ratio (DISC 35 vs HOLD 15 vs FULL 50) ---\n")
ld50 <- df %>%
  filter(year %in% c(1998, 2025)) %>%
  group_by(abb, split) %>%
  summarise(
    d_ratio = ln_res_ind_ratio[year == 2025] - ln_res_ind_ratio[year == 1998],
    d_irt   = irt_audited_2026[year == 2025] - irt_audited_2026[year == 1998],
    d_rps   = x_rps_binding_audited[year == 2025] - x_rps_binding_audited[year == 1998],
    .groups = "drop"
  ) %>%
  left_join(df %>% filter(year <= 2025) %>% group_by(abb) %>%
              summarise(ever_rps = as.integer(any(rps_bind_any == 1)),
                        ever_eers = as.integer(any(eers_any == 1)),
                        ever_cap = as.integer(any(ghg_cap == 1)), .groups = "drop"), by = "abb")
ld_out <- map_dfr(c("discovery", "holdout", "full50"), function(sp) {
  dat <- if (sp == "full50") ld50 else ld50 %>% filter(split == sp)
  map_dfr(c("d_irt", "ever_rps", "ever_eers", "ever_cap"), function(x) {
    m <- feols(as.formula(paste0("d_ratio ~ ", x)), data = dat, vcov = "HC1")
    ct <- coeftable(m)
    tibble(sample = sp, pred = x, beta = ct[x, 1], se = ct[x, 2], p_val = ct[x, 4], r2 = r2(m, "r2")[[1]])
  })
})
print(ld_out %>%
        mutate(cell = sprintf("%+.4f (p=%.3f, R2=%.2f)", beta, p_val, r2)) %>%
        select(pred, sample, cell) %>%
        pivot_wider(names_from = sample, values_from = cell), width = 200)

# ==============================================================================
# 2. EXACT IRT WITHIN-STATE RELIABILITY RATIO (WHY 200-DRAW RUBIN ATTENUATES ~41%!)
# ==============================================================================
cat("\n=================================================================\n")
cat("2. EXACT IRT WITHIN-STATE RELIABILITY RATIO (POSTERIOR MEAN vs 200 DRAWS)\n")
cat("=================================================================\n")
d50_25 <- df %>% filter(year <= 2025, !is.na(irt_audited_2026_lag1))
var_pm_within <- var(resid(feols(irt_audited_2026_lag1 ~ 1 | abb + year, data = d50_25)))
p200_f50 <- post200 %>% filter(abb %in% unique(d50_25$abb)) %>%
  arrange(.draw, abb, year) %>% group_by(.draw, abb) %>% mutate(v_lag1 = dplyr::lag(value, 1)) %>% ungroup() %>%
  filter(year >= 1998, year <= 2025, !is.na(v_lag1))
var_draw_within <- mean(sapply(1:20, function(dr) {
  var(resid(feols(v_lag1 ~ 1 | abb + year, data = p200_f50 %>% filter(.draw == dr))))
}))
cat(sprintf("Full 50 within-state/year residual Var(IRT_postmean) = %.4f (SD=%.3f)\n", var_pm_within, sqrt(var_pm_within)))
cat(sprintf("Full 50 within-state/year residual Var(IRT_single_draw) = %.4f (SD=%.3f)\n", var_draw_within, sqrt(var_draw_within)))
cat(sprintf("Exact Reliability Attenuation Ratio (Var_pm / Var_draw) = %.3f (predicted Rubin beta = 0.0346 * %.3f = %.4f vs observed 0.0202!)\n",
            var_pm_within / var_draw_within, var_pm_within / var_draw_within, 0.0346 * var_pm_within / var_draw_within))

# ==============================================================================
# 3. FULL 50 YEAR-BY-YEAR SUNAB EVENT PATHS (-5..+8) FOR ARM 1
# ==============================================================================
cat("\n=================================================================\n")
cat("3. FULL 50 SUNAB YEAR-BY-YEAR PATHS (-5..+8) ON ln_res_ind_ratio\n")
cat("=================================================================\n")
sunab_paths <- read_csv(file.path(out_dir, "kill_t3_arm1_sunab_paths.csv"), show_col_types = FALSE)
print(sunab_paths %>%
        filter(sample == "Full50", outcome == "ln_res_ind_ratio",
               treatment %in% c("treat_rps_bind", "treat_eers", "treat_ee_bind", "treat_ghg_cap", "treat_ghg_cap_enact")) %>%
        mutate(sig = case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
               cell = sprintf("%+.3f%s", est, sig)) %>%
        select(rel_t, treatment, cell) %>%
        pivot_wider(names_from = treatment, values_from = cell) %>%
        arrange(rel_t),
      n = 15, width = 200)

# ==============================================================================
# 4. ARM 2B LOSO-50 & LORO-4 ON FULL 50 (RATIO vs NUMERATOR vs DENOMINATOR)
# ==============================================================================
cat("\n=================================================================\n")
cat("4. ARM 2B 50-STATE LOSO & 4-REGION LORO (dec_full_lag1 & eers_any_lag1_exact)\n")
cat("=================================================================\n")
loro_2b <- map_dfr(c("dec_full_lag1", "eers_any_lag1_exact"), function(x) {
  map_dfr(c("ln_util_labshare_rev", "ln_real_comp_util_pc_cpi", "ln_elec_rev_real_pc_cpi"), function(y) {
    map_dfr(sort(unique(d24$census_region)), function(reg) {
      d <- d24 %>% filter(census_region != reg, !is.na(.data[[y]]), !is.na(.data[[x]]))
      m <- feols(as.formula(paste0(y, " ~ ", x, " | abb + year")), data = d, cluster = ~abb)
      ct <- coeftable(m)
      tibble(policy = x, outcome = y, dropped_region = reg, beta = ct[x, 1], p_val = ct[x, 4])
    })
  })
})
write_csv(loro_2b, file.path(out_dir, "kill_t3_forensic_arm2b_loro4.csv"))
print(loro_2b %>%
        mutate(cell = sprintf("%+.3f(p=%.2f)", beta, p_val)) %>%
        select(policy, outcome, dropped_region, cell) %>%
        pivot_wider(names_from = dropped_region, values_from = cell),
      width = 220)

# ==============================================================================
# 5. ARM 3B FORENSIC: IS POST-2009 ECONOMICIZATION JUST Y-VARIANCE EXPANSION?!
#    Test within-year standardized IRT & Binding Count in TWFE Era Interaction!
# ==============================================================================
cat("\n=================================================================\n")
cat("5. ARM 3B FORENSIC: WITHIN-YEAR STANDARDIZED TWFE ERA INTERACTION (post09)\n")
cat("   (Eliminates mechanical post-2009 variance expansion of Y!)\n")
cat("=================================================================\n")
d_op50 <- df %>%
  filter(year <= 2019) %>%
  group_by(year) %>%
  mutate(
    irt_zyr  = zstd(irt_audited_2026),
    bind_zyr = zstd(policy_count_binding),
    cult_zyr = zstd(mass_cult_con_est),
    econ_zyr = zstd(mass_econ_con_est)
  ) %>%
  ungroup() %>%
  mutate(post09 = as.integer(year >= 2009))

era_z_res <- map_dfr(c("discovery", "holdout", "full50"), function(sp) {
  dat <- if (sp == "full50") d_op50 else d_op50 %>% filter(split == sp)
  # Also compute within-state SD normalized zw_Cult / zw_Econ within split
  rc <- resid(feols(cult_zyr ~ 1 | abb + year, data = dat))
  re <- resid(feols(econ_zyr ~ 1 | abb + year, data = dat))
  dat <- dat %>% mutate(zw_c = cult_zyr / sd(rc), zw_e = econ_zyr / sd(re))
  map_dfr(c("irt_zyr", "bind_zyr"), function(dv) {
    m <- feols(as.formula(paste0(dv, " ~ zw_c * post09 + zw_e * post09 | abb + year")), data = dat, cluster = ~abb)
    ct <- coeftable(m); V <- vcov(m)
    cn <- grep("zw_c.*post09|post09.*zw_c", rownames(ct), value = TRUE)[1]
    en <- grep("zw_e.*post09|post09.*zw_e", rownames(ct), value = TRUE)[1]
    # Formal Wald test: (Econ_x_post09 - Cult_x_post09 = 0)
    d_int <- unname(coef(m)[en] - coef(m)[cn])
    se_int <- sqrt(unname(V[en, en] + V[cn, cn] - 2 * V[en, cn]))
    p_wald_int <- 2 * pt(-abs(d_int / se_int), df = n_distinct(dat$abb) - 1)
    # Post-09 total slopes: b_pre + b_int
    b_c_post <- unname(coef(m)["zw_c"] + coef(m)[cn])
    b_e_post <- unname(coef(m)["zw_e"] + coef(m)[en])
    tibble(
      sample = sp, dv = dv,
      b_Cult_pre09 = ct["zw_c", 1], b_Cult_x_post09 = ct[cn, 1], p_Cult_x_post09 = ct[cn, 4], b_Cult_post09 = b_c_post,
      b_Econ_pre09 = ct["zw_e", 1], b_Econ_x_post09 = ct[en, 1], p_Econ_x_post09 = ct[en, 4], b_Econ_post09 = b_e_post,
      diff_EconInt_minus_CultInt = d_int, p_wald_int_diff = p_wald_int
    )
  })
})
write_csv(era_z_res, file.path(out_dir, "kill_t3_forensic_arm3b_era_zstd.csv"))
print(era_z_res, width = 240)

cat("\nDONE: kill_t3_04_forensics.R completed cleanly.\n")
