#!/usr/bin/env Rscript
# hunt5_07_final_verification.R
# Final falsification & robustness suite for Hunt 5:
#   1) Check policy x z_b_mine outlier sensitivity (dropping NM, MT, WY)
#   2) sunab event studies for ln_es_ind_pc, ln_real_comp_mfg_pc, ln_realgdp_prof_pc (pre-trend vs post-break?)
#   3) Does Part 1 ln_res_ind_ratio survive controlling for structural deindustrialization (ln_es_ind_pc, sh_realgdp_prof) + Ideology?
#   4) LP-DiD & sunab(ref.p=-2) for Utility Labor Share (ln_util_labshare_rev & ln_real_comp_util_pc), All 35 & Reg24
#   5) Part 3C within-state coalition predictors controlling for Ideology + UnifiedDem (1998-2020)
#   6) Jackknife & multivariate check for b_union -> ever_dec_plus_eers AND b_sh_mfg/b_sh_util -> d_ln_ratio_98_25
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery")
# STRICT FE DISCIPLINE: ONLY State + Year FE (| abb + year, cluster = ~abb)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(purrr)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory"
out_dir  <- file.path(base_dir, "outputs")

df <- readRDS(file.path(base_dir, "data/theory_panel_1998_2026.rds")) %>%
  filter(split == "discovery") %>%
  arrange(abb, year)
stopifnot(length(unique(df$abb)) == 35, all(df$split == "discovery"), !("DC" %in% df$abb))

df <- df %>%
  group_by(abb) %>%
  mutate(
    ln_es_ind_pc = ifelse(seds_ESICB > 0, log(seds_ESICB / pop), NA_real_),
    sh_elec_ind  = ifelse(seds_ESTCB > 0, 100 * seds_ESICB / seds_ESTCB, NA_real_),
    comp_util_musd = comp_utilities / 1000,
    comp_mfg_musd  = comp_manufacturing / 1000,
    elec_rev_nom_musd = ifelse(electricityprice_nominal > 0 & elec_sales_total_mwh > 0,
                               electricityprice_nominal * elec_sales_total_mwh / 1e5, NA_real_),
    ln_real_comp_util_pc = ifelse(comp_util_musd > 0 & gdp_deflator_2017 > 0,
                                  log((comp_util_musd / (gdp_deflator_2017 / 100)) * 1e6 / pop), NA_real_),
    ln_real_comp_mfg_pc  = ifelse(comp_mfg_musd > 0 & gdp_deflator_2017 > 0,
                                  log((comp_mfg_musd / (gdp_deflator_2017 / 100)) * 1e6 / pop), NA_real_),
    ln_util_labshare_rev = ifelse(comp_util_musd > 0 & elec_rev_nom_musd > 0, log(comp_util_musd / elec_rev_nom_musd), NA_real_),
    ln_realgdp_prof_pc   = ifelse(realgdp_prof_sci_tech > 0, log(realgdp_prof_sci_tech * 1e6 / pop), NA_real_),

    rps_bind_any_lag1 = as.integer(x_rps_binding_audited_lag1 > 0),
    eers_any_lag1     = as.integer(x_eers_lag1 > 0),
    elec_decoupl_full_lag1 = as.integer(dplyr::lag(w4_electric_decoupling_21, 1) == 3),
    treat_rps_bind = as.integer(x_rps_binding_audited > 0),
    treat_eers     = as.integer(!is.na(x_eers) & x_eers > 0),
    treat_ghg_cap  = as.integer(environment_ghg_cap_audited > 0),
    treat_dec_full = as.integer(w4_electric_decoupling_21 == 3),

    sh_prof_lag1     = dplyr::lag(sh_realgdp_prof, 1),
    sh_elec_ind_lag1 = dplyr::lag(sh_elec_ind, 1),
    union_lag1       = dplyr::lag(unionizationrate_pct, 1),
    union_pub_lag1   = dplyr::lag(Union_Public, 1),
    union_mfg_lag1   = dplyr::lag(Union_Manufacturing, 1),
    union_const_lag1 = dplyr::lag(Union_Construction, 1),
    ipp_share_lag1   = dplyr::lag(Gen_IPP_Share, 1),
    ideology_lag1    = dplyr::lag(Ideology, 1),
    unified_dem_lag1 = dplyr::lag(UnifiedDem, 1),
    dec_full         = as.integer(w4_electric_decoupling_21 == 3),
    dec_lram         = as.integer(w4_electric_decoupling_21 == 2),
    dec3_plus_eers   = as.integer(w4_electric_decoupling_21 == 3 & !is.na(x_eers) & x_eers > 0),
    rps_bind_any     = as.integer(x_rps_binding_audited > 0),
    eers_any         = as.integer(!is.na(x_eers) & x_eers > 0),
    ghg_cap          = as.integer(environment_ghg_cap_audited > 0)
  ) %>%
  ungroup()

base_st <- df %>%
  filter(year %in% 1998:2002) %>%
  group_by(abb) %>%
  summarise(
    b_sh_mine = mean(sh_realgdp_mining_og, na.rm = TRUE),
    b_sh_mfg  = mean(sh_realgdp_mfg, na.rm = TRUE),
    b_sh_util = mean(sh_realgdp_utilities, na.rm = TRUE),
    b_union   = mean(unionizationrate_pct, na.rm = TRUE),
    TW_MRP_Ideo = first(TW_MRP_Ideology),
    EverDereg   = first(EverDeregulated),
    .groups = "drop"
  ) %>%
  mutate(z_b_mine = as.numeric(scale(b_sh_mine)))

d98_25 <- df %>% filter(year >= 1998, year <= 2025) %>% left_join(base_st, by = "abb")
d98_24 <- df %>% filter(year >= 1998, year <= 2024) %>% left_join(base_st, by = "abb")
d98_20 <- df %>% filter(year >= 1998, year <= 2020) %>% left_join(base_st, by = "abb")

# ==============================================================================
# 1. OUTLIER TEST FOR policy * z_b_mine (DROP NM, MT, WY!)
# ==============================================================================
cat("=================================================================\n")
cat("1. OUTLIER CHECK ON policy x z_b_mine (ALL 35 vs DROP NM vs DROP NM+MT)\n")
cat("=================================================================\n")
for (p in c("rps_bind_any_lag1", "x_eers_lag1", "eers_any_lag1")) {
  m_all <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", p, " + ", p, ":z_b_mine | abb + year")), data = d98_25, cluster = ~abb)
  m_noNM <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", p, " + ", p, ":z_b_mine | abb + year")),
                  data = d98_25 %>% filter(abb != "NM"), cluster = ~abb)
  m_noNMMT <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", p, " + ", p, ":z_b_mine | abb + year")),
                    data = d98_25 %>% filter(!(abb %in% c("NM", "MT"))), cluster = ~abb)
  iname <- paste0(p, ":z_b_mine")
  cat(sprintf("  %-20s | All35 int=%.3f (p=%.4f) | No NM int=%.3f (p=%.4f) | No NM,MT int=%.3f (p=%.4f)\n",
              p,
              coeftable(m_all)[iname, 1], coeftable(m_all)[iname, 4],
              coeftable(m_noNM)[iname, 1], coeftable(m_noNM)[iname, 4],
              coeftable(m_noNMMT)[iname, 1], coeftable(m_noNMMT)[iname, 4]))
}

# ==============================================================================
# 2. SUNAB EVENT STUDIES: DEINDUSTRIALIZATION PRE-TRENDS vs POST-ADOPTION BREAKS
# ==============================================================================
get_sunab_path <- function(data, yvar, treat_var, ref_p = -1) {
  cohorts <- data %>%
    group_by(abb) %>%
    summarise(g = ifelse(any(.data[[treat_var]] == 1, na.rm = TRUE),
                         min(year[.data[[treat_var]] == 1], na.rm = TRUE), 10000), .groups = "drop")
  d <- data %>% left_join(cohorts, by = "abb") %>% filter(g > min(data$year), !is.na(.data[[yvar]]))
  m <- feols(as.formula(paste0(yvar, " ~ sunab(g, year, ref.p = ", ref_p, ") | abb + year")), data = d, cluster = ~abb)
  ct <- as.data.frame(coeftable(summary(m, agg = "period")))
  ct$term <- rownames(ct)
  s_att <- coeftable(summary(m, agg = "ATT"))
  es <- ct %>%
    filter(grepl("^year::", term)) %>%
    mutate(rel_t = as.numeric(sub("^year::", "", term))) %>%
    filter(rel_t >= -5, rel_t <= 8) %>%
    transmute(outcome = yvar, treatment = treat_var, rel_t = rel_t,
              est = Estimate, se = `Std. Error`, p_val = `Pr(>|t|)`)
  bind_rows(es, tibble(outcome = yvar, treatment = treat_var, rel_t = 999,
                       est = s_att["ATT", 1], se = s_att["ATT", 2], p_val = s_att["ATT", 4]))
}

cat("\n=================================================================\n")
cat("2. SUNAB EVENT PATHS: INDUSTRIAL kWh (ln_es_ind_pc), MFG COMP (ln_real_comp_mfg_pc), PROF GDP\n")
cat("=================================================================\n")
es_deind <- bind_rows(
  get_sunab_path(d98_24, "ln_es_ind_pc", "treat_rps_bind"),
  get_sunab_path(d98_24, "ln_es_ind_pc", "treat_eers"),
  get_sunab_path(d98_24, "ln_es_ind_pc", "treat_ghg_cap"),
  get_sunab_path(d98_24, "ln_real_comp_mfg_pc", "treat_rps_bind"),
  get_sunab_path(d98_24, "ln_real_comp_mfg_pc", "treat_eers"),
  get_sunab_path(d98_24, "ln_real_comp_mfg_pc", "treat_ghg_cap"),
  get_sunab_path(d98_24, "ln_realgdp_prof_pc", "treat_rps_bind"),
  get_sunab_path(d98_24, "ln_realgdp_prof_pc", "treat_eers")
)
write_csv(es_deind, file.path(out_dir, "hunt5_07_sunab_deind.csv"))
print(es_deind %>%
        mutate(col = paste0(gsub("treat_", "", treatment), "_", gsub("ln_", "", outcome)),
               cell = sprintf("%.3f%s", est, case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""))) %>%
        select(rel_t, col, cell) %>%
        pivot_wider(names_from = col, values_from = cell) %>%
        arrange(rel_t),
      n = 20, width = 260)

# ==============================================================================
# 3. DOES PART 1 ln_res_ind_ratio SURVIVE CONTROLLING FOR DEINDUSTRIALIZATION + IDEOLOGY?
# ==============================================================================
cat("\n=================================================================\n")
cat("3. PART 1 ROBUSTNESS: CONTROLLING FOR ln_es_ind_pc + sh_realgdp_prof (1998-2024) & IDEOLOGY (1998-2020)\n")
cat("=================================================================\n")
rob_p1 <- map_dfr(c("irt_audited_2026_lag1", "policy_zscore_binding_lag1", "rps_bind_any_lag1", "x_eers_lag1", "eers_any_lag1"), function(x) {
  m_base <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", x, " | abb + year")), data = d98_24, cluster = ~abb)
  m_str  <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", x, " + ln_es_ind_pc + sh_realgdp_prof | abb + year")), data = d98_24, cluster = ~abb)
  m_ideo <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", x, " + ln_es_ind_pc + sh_realgdp_prof + ideology_lag1 + unified_dem_lag1 | abb + year")),
                  data = d98_20, cluster = ~abb)
  tibble(
    policy = x,
    b_base = coef(m_base)[x], p_base = coeftable(m_base)[x, 4],
    b_ctrl_struct = coef(m_str)[x], p_ctrl_struct = coeftable(m_str)[x, 4],
    b_ctrl_struct_ideo20 = coef(m_ideo)[x], p_ctrl_struct_ideo20 = coeftable(m_ideo)[x, 4]
  )
})
write_csv(rob_p1, file.path(out_dir, "hunt5_07_part1_struct_robustness.csv"))
print(rob_p1, width = 200)

# ==============================================================================
# 4. UTILITY LABOR SHARE: LP-DiD & SUNAB(ref.p=-2) FOR DEC_FULL & EERS (ALL 35 & REG 24)
# ==============================================================================
run_lpdid <- function(data, yvar, treat_var, label, horizons = c(-4, -3, -2, 0, 1, 2, 3, 4, 5, 6, 7, 8)) {
  d <- data %>% arrange(abb, year) %>% group_by(abb) %>%
    mutate(D = .data[[treat_var]], dD = D - dplyr::lag(D, 1), Y = .data[[yvar]], Y_tm1 = dplyr::lag(Y, 1)) %>% ungroup()
  map_dfr(horizons, function(h) {
    dh <- d %>% group_by(abb) %>%
      mutate(Y_th = if (h >= 0) dplyr::lead(Y, h) else dplyr::lag(Y, abs(h)),
             D_th = if (h >= 0) dplyr::lead(D, h) else dplyr::lag(D, abs(h)),
             is_new = (dD == 1),
             is_ctrl = if (h >= 0) (D == 0 & dplyr::lag(D, 1) == 0 & D_th == 0) else (D == 0 & dplyr::lag(D, 1) == 0)) %>%
      ungroup() %>% filter(is_new | is_ctrl) %>% mutate(dy = Y_th - Y_tm1) %>% filter(!is.na(dy), !is.na(dD))
    if (sum(dh$is_new) < 3 || nrow(dh) < 30) return(NULL)
    m <- tryCatch(feols(dy ~ dD | year, data = dh, cluster = ~abb), error = function(e) NULL)
    if (is.null(m)) return(NULL)
    ct <- coeftable(m)
    tibble(sample = label, outcome = yvar, treatment = treat_var, horizon = h,
           n_ev = sum(dh$is_new), est = ct["dD", 1], se = ct["dD", 2], p_val = ct["dD", 4])
  })
}

cat("\n=================================================================\n")
cat("4. UTILITY LABOR SHARE LP-DiD (ln_util_labshare_rev & ln_real_comp_util_pc)\n")
cat("=================================================================\n")
lp_util <- bind_rows(
  run_lpdid(d98_24, "ln_util_labshare_rev", "treat_dec_full", "All35"),
  run_lpdid(d98_24, "ln_real_comp_util_pc", "treat_dec_full", "All35"),
  run_lpdid(d98_24 %>% filter(EverDeregulated == 0), "ln_util_labshare_rev", "treat_dec_full", "Reg24"),
  run_lpdid(d98_24, "ln_util_labshare_rev", "treat_eers", "All35"),
  run_lpdid(d98_24, "ln_real_comp_util_pc", "treat_eers", "All35")
)
write_csv(lp_util, file.path(out_dir, "hunt5_07_lpdid_util_labshare.csv"))
print(lp_util %>%
        mutate(col = paste0(sample, "_", gsub("treat_", "", treatment), "_", gsub("ln_", "", outcome)),
               cell = sprintf("%.3f%s (p=%.2f)", est, case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""), p_val)) %>%
        select(horizon, col, cell) %>%
        pivot_wider(names_from = col, values_from = cell) %>%
        arrange(horizon),
      n = 15, width = 260)

# ==============================================================================
# 5. PART 3C WITHIN-STATE COALITIONS CONTROLLING FOR IDEOLOGY + UNIFIED DEM (1998-2020)
# ==============================================================================
cat("\n=================================================================\n")
cat("5. WITHIN-STATE PANEL COALITIONS CONTROLLING FOR ideology_lag1 + unified_dem_lag1 (1998-2020)\n")
cat("=================================================================\n")
p3c_ctrl <- map_dfr(c("irt_audited_2026", "rps_bind_any", "ghg_cap", "eers_any", "dec_full", "dec_lram", "dec3_plus_eers"), function(y) {
  map_dfr(c("sh_prof_lag1", "sh_elec_ind_lag1", "union_pub_lag1", "union_mfg_lag1", "union_const_lag1", "ipp_share_lag1"), function(x) {
    d <- d98_20 %>% filter(!is.na(.data[[y]]), !is.na(.data[[x]]), !is.na(ideology_lag1), !is.na(unified_dem_lag1))
    m <- feols(as.formula(paste0(y, " ~ ", x, " + ideology_lag1 + unified_dem_lag1 | abb + year")), data = d, cluster = ~abb)
    ct <- coeftable(m)
    tibble(outcome = y, predictor = x, beta = ct[x, 1], se = ct[x, 2], p_val = ct[x, 4])
  })
})
write_csv(p3c_ctrl, file.path(out_dir, "hunt5_07_panel_coalitions_ctrl_ideo.csv"))
print(p3c_ctrl %>%
        mutate(cell = sprintf("%.4f%s (p=%.3f)", beta,
                              case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""), p_val)) %>%
        select(predictor, outcome, cell) %>%
        pivot_wider(names_from = outcome, values_from = cell),
      width = 250)

# ==============================================================================
# 6. JACKKNIFE ON CROSS-SECTIONAL COALITION FINDINGS (N = 35)
#    (a) b_union -> ever_dec_plus_eers (controlling for TW_MRP_Ideo)
#    (b) b_sh_mfg & b_sh_util -> d_ln_ratio_98_25 (controlling for TW_MRP_Ideo)
# ==============================================================================
cat("\n=================================================================\n")
cat("6. JACKKNIFE ON CROSS-SECTIONAL COALITION RESULTS (N = 35)\n")
cat("=================================================================\n")
cs <- read_csv(file.path(out_dir, "hunt5_05_state_coalitions_cs.csv"), show_col_types = FALSE)

# Multivariate long-run rate-shifting model
m_lr <- feols(d_ln_ratio_98_25 ~ b_sh_mfg + b_sh_util + EverDereg + TW_MRP_Ideo, data = cs, vcov = "HC1")
print(summary(m_lr))

jk_cs <- map_dfr(cs$abb, function(st) {
  d <- cs %>% filter(abb != st)
  m1 <- feols(ever_dec_plus_eers ~ b_union + TW_MRP_Ideo, data = d, vcov = "HC1")
  m2 <- feols(d_ln_ratio_98_25 ~ b_sh_mfg + TW_MRP_Ideo, data = d, vcov = "HC1")
  m3 <- feols(d_ln_ratio_98_25 ~ b_sh_util + TW_MRP_Ideo, data = d, vcov = "HC1")
  tibble(
    dropped = st,
    b_union_dec = coeftable(m1)["b_union", 1], p_union_dec = coeftable(m1)["b_union", 4],
    b_mfg_ratio = coeftable(m2)["b_sh_mfg", 1], p_mfg_ratio = coeftable(m2)["b_sh_mfg", 4],
    b_util_ratio = coeftable(m3)["b_sh_util", 1], p_util_ratio = coeftable(m3)["b_sh_util", 4]
  )
})
cat(sprintf("b_union -> ever_dec_plus_eers | beta range [%.4f, %.4f], max p = %.4f (drop %s), %% p<0.05 = %.1f%%\n",
            min(jk_cs$b_union_dec), max(jk_cs$b_union_dec), max(jk_cs$p_union_dec),
            jk_cs$dropped[which.max(jk_cs$p_union_dec)], 100 * mean(jk_cs$p_union_dec < 0.05)))
cat(sprintf("b_sh_mfg -> d_ln_ratio_98_25  | beta range [%.4f, %.4f], max p = %.4f (drop %s), %% p<0.05 = %.1f%%\n",
            min(jk_cs$b_mfg_ratio), max(jk_cs$b_mfg_ratio), max(jk_cs$p_mfg_ratio),
            jk_cs$dropped[which.max(jk_cs$p_mfg_ratio)], 100 * mean(jk_cs$p_mfg_ratio < 0.05)))
cat(sprintf("b_sh_util -> d_ln_ratio_98_25 | beta range [%.4f, %.4f], max p = %.4f (drop %s), %% p<0.05 = %.1f%%\n",
            min(jk_cs$b_util_ratio), max(jk_cs$b_util_ratio), max(jk_cs$p_util_ratio),
            jk_cs$dropped[which.max(jk_cs$p_util_ratio)], 100 * mean(jk_cs$p_util_ratio < 0.05)))
write_csv(jk_cs, file.path(out_dir, "hunt5_07_cs_jackknife.csv"))
