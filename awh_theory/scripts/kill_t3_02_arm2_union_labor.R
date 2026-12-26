#!/usr/bin/env Rscript
# kill_t3_02_arm2_union_labor.R
# Hostile Reviewer 2 Kill Tests for Candidate Theory 3, Arm 2:
#   Arm 2A: Baseline Union Density -> Full Decoupling + EERS (controlling for ideology & structural shares)
#   Arm 2B: EERS / Full Decoupling -> Utility Labor Share of Retail Electricity Revenue (Numerator vs Denominator Kill Test!)
# STRICT FE DISCIPLINE: ONLY State + Year FE (| abb + year, cluster = ~abb), clean sunab, clean LP-DiD, pure cross-section.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(purrr)
  library(sensemakr)
  library(lmtest)
  library(sandwich)
  library(tibble)
})

cat("WORKING DIR:", getwd(), "\n")
out_dir <- file.path(getwd(), "awh_theory", "outputs")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

raw <- readRDS(file.path(getwd(), "awh_theory", "data", "theory_panel_1998_2026.rds"))

df <- raw %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    is_holdout = as.integer(split == "holdout"),
    sh_elec_ind = ifelse(seds_ESTCB > 0, 100 * seds_ESICB / seds_ESTCB, NA_real_),

    # EXACT ALGEBRAIC DECOMPOSITION OF UTILITY LABOR SHARE OF RETAIL ELECTRICITY REVENUE
    # Identity (using CPI deflator for BOTH numerator and denominator so ln(ratio) = ln(num) - ln(denom) EXACTLY!):
    #   comp_util_musd = comp_utilities / 1000   ($M nominal)
    #   elec_rev_nom_musd = electricityprice_nominal * elec_sales_total_mwh / 1e5 ($M nominal, cor=0.9999995 with elec_revenue_total_kusd/1000)
    #   ln(comp_util_musd / elec_rev_nom_musd)
    #     == ln(real_comp_util_cpi / pop) - ln(real_elec_rev_cpi / pop)
    #     == ln(real_comp_util_cpi / pop) - ln(electricityprice_real2024) - ln(elec_sales_total_mwh / pop) + const
    comp_util_musd = comp_utilities / 1000,
    elec_rev_nom_musd = ifelse(electricityprice_nominal > 0 & elec_sales_total_mwh > 0,
                               electricityprice_nominal * elec_sales_total_mwh / 1e5, NA_real_),
    elec_rev_dir_musd = ifelse(elec_revenue_total_kusd > 0, elec_revenue_total_kusd / 1000, NA_real_),

    # Outcome & exact additive components (CPI-deflated):
    ln_util_labshare_rev = ifelse(comp_util_musd > 0 & elec_rev_nom_musd > 0, log(comp_util_musd / elec_rev_nom_musd), NA_real_),
    ln_util_labshare_dir = ifelse(comp_util_musd > 0 & elec_rev_dir_musd > 0, log(comp_util_musd / elec_rev_dir_musd), NA_real_),
    ln_real_comp_util_pc_cpi = ifelse(comp_util_musd > 0 & cpi_deflator_to_2024 > 0,
                                      log((comp_util_musd * cpi_deflator_to_2024) * 1e6 / pop), NA_real_),
    ln_elec_rev_real_pc_cpi  = ifelse(elec_rev_nom_musd > 0 & cpi_deflator_to_2024 > 0,
                                      log((elec_rev_nom_musd * cpi_deflator_to_2024) * 1e6 / pop), NA_real_),
    # GDP-deflated numerator & utility GDP labor share
    ln_real_comp_util_pc_gdpdef = ifelse(comp_util_musd > 0 & gdp_deflator_2017 > 0,
                                         log((comp_util_musd / (gdp_deflator_2017 / 100)) * 1e6 / pop), NA_real_),
    ln_elec_rev_real_pc_gdpdef  = ifelse(elec_rev_nom_musd > 0 & gdp_deflator_2017 > 0,
                                         log((elec_rev_nom_musd / (gdp_deflator_2017 / 100)) * 1e6 / pop), NA_real_),
    ln_realgdp_util_pc = ifelse(realgdp_utilities > 0, log(realgdp_utilities * 1e6 / pop), NA_real_),
    ln_util_labshare_gdpdef = ifelse(comp_util_musd > 0 & realgdp_utilities > 0 & gdp_deflator_2017 > 0,
                                     log(comp_util_musd / (realgdp_utilities * gdp_deflator_2017 / 100)), NA_real_),
    # Price & volume breakdown of denominator:
    ln_p_elec_all_cpi = ifelse(electricityprice_nominal > 0 & cpi_deflator_to_2024 > 0,
                               log(electricityprice_nominal * cpi_deflator_to_2024), NA_real_),
    ln_elec_sales_pc  = ifelse(elec_sales_total_mwh > 0, log(elec_sales_total_mwh / pop), NA_real_),

    # Natural gas price control (for testing whether cheap gas shrank elec_rev!)
    ln_p_ng_elec = ifelse(seds_NGEID > 0, log(seds_NGEID * cpi_deflator_to_2024), NA_real_),
    ln_p_ng_ind  = ifelse(seds_NGICD > 0, log(seds_NGICD * cpi_deflator_to_2024), NA_real_),

    # Policy indicators & lags
    rps_bind_any      = as.integer(x_rps_binding_audited > 0),
    rps_bind_any_lag1 = as.integer(x_rps_binding_audited_lag1 > 0),
    eers_any          = as.integer(!is.na(x_eers) & x_eers > 0),
    eers_any_lag1_exact = as.integer(x_eers_lag1 > 0),
    ee_bind_bin       = as.integer(w_ee_21 == 2),
    ee_bind_bin_lag1  = as.integer(dplyr::lag(w_ee_21, 1) == 2),
    dec_full          = as.integer(w4_electric_decoupling_21 == 3),
    dec_full_lag1     = as.integer(dplyr::lag(w4_electric_decoupling_21, 1) == 3),
    dec_ge2           = as.integer(w4_electric_decoupling_21 >= 2),
    dec_ge2_lag1      = as.integer(dplyr::lag(w4_electric_decoupling_21, 1) >= 2),
    dec3_plus_eers    = as.integer(w4_electric_decoupling_21 == 3 & !is.na(x_eers) & x_eers > 0),
    dec3_plus_eers_lag1 = dplyr::lag(dec3_plus_eers, 1),
    ghg_cap           = as.integer(environment_ghg_cap_audited > 0),
    ghg_cap_lag1      = as.integer(environment_ghg_cap_audited_lag1 > 0)
  ) %>%
  ungroup()

# Sanity-check exact algebraic identity!
chk_id <- df %>%
  filter(year <= 2024, split != "dc_special", !is.na(ln_util_labshare_rev)) %>%
  mutate(
    diff_num_den = abs(ln_util_labshare_rev - (ln_real_comp_util_pc_cpi - ln_elec_rev_real_pc_cpi)),
    diff_den_pv  = abs(ln_elec_rev_real_pc_cpi - (ln_p_elec_all_cpi + ln_elec_sales_pc + log(10)))
  )
cat(sprintf("EXACT IDENTITY CHECK: max|ln_labshare - (ln_comp - ln_rev)| = %.2e | max|ln_rev - (ln_p + ln_q + ln10)| = %.2e\n",
            max(chk_id$diff_num_den, na.rm = TRUE), max(chk_id$diff_den_pv, na.rm = TRUE)))

# ==============================================================================
# PART A: ARM 2A — UNION DENSITY -> FULL DECOUPLING + EERS (CROSS-SECTIONAL)
# ==============================================================================
cat("\n=================================================================\n")
cat("ARM 2A: BASELINE UNION DENSITY -> EVER_DEC_PLUS_EERS (DISC 35 vs HOLD 15 vs FULL 50)\n")
cat("=================================================================\n")

build_cs <- function(dat) {
  dat %>%
    filter(year <= 2025, split %in% c("discovery", "holdout")) %>%
    group_by(abb, split, census_region) %>%
    summarise(
      is_holdout     = first(is_holdout),
      b_union        = mean(unionizationrate_pct[year %in% 1998:2002], na.rm = TRUE),
      b_union_pub    = mean(Union_Public[year %in% 1998:2002], na.rm = TRUE),
      b_union_priv   = mean(Union_Private[year %in% 1998:2002], na.rm = TRUE),
      b_union_const  = mean(Union_Construction[year %in% 1998:2002], na.rm = TRUE),
      b_union_mfg    = mean(Union_Manufacturing[year %in% 1998:2002], na.rm = TRUE),
      b_sh_mine      = mean(sh_realgdp_mining_og[year %in% 1998:2002], na.rm = TRUE),
      b_sh_mfg       = mean(sh_realgdp_mfg[year %in% 1998:2002], na.rm = TRUE),
      b_sh_util      = mean(sh_realgdp_utilities[year %in% 1998:2002], na.rm = TRUE),
      b_sh_prof      = mean(sh_realgdp_prof[year %in% 1998:2002], na.rm = TRUE),
      b_ln_gdp_pc    = mean(ln_realgdp_pc[year %in% 1998:2002], na.rm = TRUE),
      PctUrban_2010  = first(PctUrban_2010),
      EverDereg      = first(EverDeregulated),
      TW_MRP_Ideo    = first(TW_MRP_Ideology),
      Base_Ideology  = first(Base_Ideology),
      pre21_Ideo     = first(pre21_Ideology),

      irt_2025           = irt_audited_2026[year == 2025][1],
      ever_ghg_cap       = as.integer(any(environment_ghg_cap_audited > 0, na.rm = TRUE)),
      ever_eers          = as.integer(any(!is.na(x_eers) & x_eers > 0)),
      ever_ee_bind       = as.integer(any(w_ee_21 == 2, na.rm = TRUE)),
      ever_dec_full      = as.integer(any(w4_electric_decoupling_21 == 3, na.rm = TRUE)),
      ever_dec_lram      = as.integer(any(w4_electric_decoupling_21 == 2, na.rm = TRUE)),
      ever_dec_ge2       = as.integer(any(w4_electric_decoupling_21 >= 2, na.rm = TRUE)),
      ever_dec_plus_eers = as.integer(any(w4_electric_decoupling_21 == 3 & !is.na(x_eers) & x_eers > 0)),
      ever_dec_ge2_eers  = as.integer(any(w4_electric_decoupling_21 >= 2 & !is.na(x_eers) & x_eers > 0)),
      ever_dec3_plus_ee2 = as.integer(any(w4_electric_decoupling_21 == 3 & w_ee_21 == 2, na.rm = TRUE)),
      dec3_plus_eers_2025 = as.integer(w4_electric_decoupling_21[year == 2025][1] == 3 &
                                         (!is.na(x_eers[year == 2025][1]) & x_eers[year == 2025][1] > 0 |
                                            w_ee_21[year == 2025][1] == 2)),
      years_dec3_eers    = sum(w4_electric_decoupling_21 == 3 & !is.na(x_eers) & x_eers > 0, na.rm = TRUE),
      .groups = "drop"
    )
}

cs50 <- build_cs(df)
write_csv(cs50, file.path(out_dir, "kill_t3_arm2a_cs50_data.csv"))

cat("Holdout 15 states with ever_dec_plus_eers == 1 (N=", sum(cs50$ever_dec_plus_eers[cs50$split == "holdout"]), "/15):\n", sep = "")
print(cs50 %>% filter(split == "holdout") %>%
        select(abb, census_region, ever_dec_plus_eers, ever_dec_full, ever_eers, dec3_plus_eers_2025,
               years_dec3_eers, b_union, TW_MRP_Ideo, EverDereg) %>%
        arrange(desc(ever_dec_plus_eers), desc(b_union)), n = 15, width = 180)

# Run bivariate, +Ideology, and 6-variable horse-race across Discovery 35, Holdout 15, Full 50!
cs_splits <- list(
  Discovery35 = cs50 %>% filter(split == "discovery"),
  Holdout15   = cs50 %>% filter(split == "holdout"),
  Full50      = cs50
)
arm2a_outcomes <- c("ever_dec_plus_eers", "ever_dec_full", "ever_eers", "ever_dec_ge2_eers",
                    "ever_dec3_plus_ee2", "dec3_plus_eers_2025", "years_dec3_eers",
                    "irt_2025", "ever_ghg_cap", "ever_dec_lram")

arm2a_regs <- imap_dfr(cs_splits, function(dat, sname) {
  sd_u <- sd(dat$b_union, na.rm = TRUE)
  map_dfr(arm2a_outcomes, function(y) {
    m0 <- lm(as.formula(paste0(y, " ~ b_union")), data = dat)
    m1 <- lm(as.formula(paste0(y, " ~ b_union + TW_MRP_Ideo")), data = dat)
    m6 <- lm(as.formula(paste0(y, " ~ b_union + b_sh_mine + b_sh_mfg + b_sh_util + EverDereg + TW_MRP_Ideo")), data = dat)
    c0 <- coeftest(m0, vcov = vcovHC(m0, type = "HC1"))
    c1_hc1 <- coeftest(m1, vcov = vcovHC(m1, type = "HC1"))
    c1_hc3 <- coeftest(m1, vcov = vcovHC(m1, type = "HC3"))
    c6_hc1 <- coeftest(m6, vcov = vcovHC(m6, type = "HC1"))
    c6_hc3 <- coeftest(m6, vcov = vcovHC(m6, type = "HC3"))
    tibble(
      sample = sname, outcome = y, n = nrow(dat), sd_union = sd_u,
      b_biv_1sd = c0["b_union", 1] * sd_u, p_biv = c0["b_union", 4],
      b_ideo_raw = c1_hc1["b_union", 1], b_ideo_1sd = c1_hc1["b_union", 1] * sd_u,
      se_ideo_hc1 = c1_hc1["b_union", 2], p_ideo_hc1 = c1_hc1["b_union", 4],
      p_ideo_hc3 = c1_hc3["b_union", 4],
      b_6var_raw = c6_hc1["b_union", 1], b_6var_1sd = c6_hc1["b_union", 1] * sd_u,
      se_6var_hc1 = c6_hc1["b_union", 2], p_6var_hc1 = c6_hc1["b_union", 4],
      p_6var_hc3 = c6_hc3["b_union", 4],
      r2_ideo = summary(m1)$r.squared, r2_6var = summary(m6)$r.squared
    )
  })
})
write_csv(arm2a_regs, file.path(out_dir, "kill_t3_arm2a_union_splits.csv"))

cat("\n--- 2A.1 UNION DENSITY REGRESSIONS (1-SD EFFECT, HC1 & HC3 p-values) ---\n")
print(arm2a_regs %>%
        select(outcome, sample, b_ideo_1sd, p_ideo_hc1, p_ideo_hc3, b_6var_1sd, p_6var_hc1, p_6var_hc3) %>%
        arrange(outcome, sample),
      n = 35, width = 200)

# Formal Holdout x b_union pooling + Logit check + Regional/Urban/GDP/Public-vs-Private confounder attack!
cat("\n--- 2A.2 FORMAL HOLDOUT POOLING, LOGIT, REGION FE, URBAN/GDP, & UNION SUBSECTOR ATTACKS (FULL 50) ---\n")
m_pool1 <- lm(ever_dec_plus_eers ~ b_union * is_holdout + TW_MRP_Ideo, data = cs50)
m_pool2 <- lm(ever_dec_plus_eers ~ b_union * is_holdout + TW_MRP_Ideo * is_holdout, data = cs50)
m_logit <- glm(ever_dec_plus_eers ~ b_union + TW_MRP_Ideo, data = cs50, family = binomial())
m_regfe <- lm(ever_dec_plus_eers ~ b_union + TW_MRP_Ideo + factor(census_region), data = cs50)
m_urb   <- lm(ever_dec_plus_eers ~ b_union + TW_MRP_Ideo + PctUrban_2010 + b_ln_gdp_pc, data = cs50)
m_allc  <- lm(ever_dec_plus_eers ~ b_union + TW_MRP_Ideo + factor(census_region) + PctUrban_2010 + b_ln_gdp_pc + b_sh_mine + b_sh_mfg + b_sh_util + EverDereg, data = cs50)
m_sub_u <- lm(ever_dec_plus_eers ~ b_union_pub + b_union_priv + TW_MRP_Ideo, data = cs50)
m_sub_cm <- lm(ever_dec_plus_eers ~ b_union_const + b_union_mfg + TW_MRP_Ideo, data = cs50)

extra_2a <- bind_rows(
  tibble(spec = "Pooling_b_union_x_Holdout", term = "b_union:is_holdout",
         est = coeftest(m_pool1, vcovHC(m_pool1, "HC1"))["b_union:is_holdout", 1],
         se  = coeftest(m_pool1, vcovHC(m_pool1, "HC1"))["b_union:is_holdout", 2],
         p_hc1 = coeftest(m_pool1, vcovHC(m_pool1, "HC1"))["b_union:is_holdout", 4],
         p_hc3 = coeftest(m_pool1, vcovHC(m_pool1, "HC3"))["b_union:is_holdout", 4]),
  tibble(spec = "Pooling_FullInt_b_union_x_Holdout", term = "b_union:is_holdout",
         est = coeftest(m_pool2, vcovHC(m_pool2, "HC1"))["b_union:is_holdout", 1],
         se  = coeftest(m_pool2, vcovHC(m_pool2, "HC1"))["b_union:is_holdout", 2],
         p_hc1 = coeftest(m_pool2, vcovHC(m_pool2, "HC1"))["b_union:is_holdout", 4],
         p_hc3 = coeftest(m_pool2, vcovHC(m_pool2, "HC3"))["b_union:is_holdout", 4]),
  tibble(spec = "Logit_Full50", term = "b_union",
         est = coef(summary(m_logit))["b_union", 1],
         se  = coef(summary(m_logit))["b_union", 2],
         p_hc1 = coef(summary(m_logit))["b_union", 4], p_hc3 = NA_real_),
  tibble(spec = "Ctrl_CensusRegionFE", term = "b_union",
         est = coeftest(m_regfe, vcovHC(m_regfe, "HC1"))["b_union", 1],
         se  = coeftest(m_regfe, vcovHC(m_regfe, "HC1"))["b_union", 2],
         p_hc1 = coeftest(m_regfe, vcovHC(m_regfe, "HC1"))["b_union", 4],
         p_hc3 = coeftest(m_regfe, vcovHC(m_regfe, "HC3"))["b_union", 4]),
  tibble(spec = "Ctrl_Urban_GDP", term = "b_union",
         est = coeftest(m_urb, vcovHC(m_urb, "HC1"))["b_union", 1],
         se  = coeftest(m_urb, vcovHC(m_urb, "HC1"))["b_union", 2],
         p_hc1 = coeftest(m_urb, vcovHC(m_urb, "HC1"))["b_union", 4],
         p_hc3 = coeftest(m_urb, vcovHC(m_urb, "HC3"))["b_union", 4]),
  tibble(spec = "Ctrl_Region_Urban_GDP_6var", term = "b_union",
         est = coeftest(m_allc, vcovHC(m_allc, "HC1"))["b_union", 1],
         se  = coeftest(m_allc, vcovHC(m_allc, "HC1"))["b_union", 2],
         p_hc1 = coeftest(m_allc, vcovHC(m_allc, "HC1"))["b_union", 4],
         p_hc3 = coeftest(m_allc, vcovHC(m_allc, "HC3"))["b_union", 4]),
  tibble(spec = "Subsector_PubVsPriv", term = "b_union_pub",
         est = coeftest(m_sub_u, vcovHC(m_sub_u, "HC1"))["b_union_pub", 1],
         se  = coeftest(m_sub_u, vcovHC(m_sub_u, "HC1"))["b_union_pub", 2],
         p_hc1 = coeftest(m_sub_u, vcovHC(m_sub_u, "HC1"))["b_union_pub", 4],
         p_hc3 = coeftest(m_sub_u, vcovHC(m_sub_u, "HC3"))["b_union_pub", 4]),
  tibble(spec = "Subsector_PubVsPriv", term = "b_union_priv",
         est = coeftest(m_sub_u, vcovHC(m_sub_u, "HC1"))["b_union_priv", 1],
         se  = coeftest(m_sub_u, vcovHC(m_sub_u, "HC1"))["b_union_priv", 2],
         p_hc1 = coeftest(m_sub_u, vcovHC(m_sub_u, "HC1"))["b_union_priv", 4],
         p_hc3 = coeftest(m_sub_u, vcovHC(m_sub_u, "HC3"))["b_union_priv", 4]),
  tibble(spec = "Subsector_ConstVsMfg", term = "b_union_const",
         est = coeftest(m_sub_cm, vcovHC(m_sub_cm, "HC1"))["b_union_const", 1],
         se  = coeftest(m_sub_cm, vcovHC(m_sub_cm, "HC1"))["b_union_const", 2],
         p_hc1 = coeftest(m_sub_cm, vcovHC(m_sub_cm, "HC1"))["b_union_const", 4],
         p_hc3 = coeftest(m_sub_cm, vcovHC(m_sub_cm, "HC3"))["b_union_const", 4]),
  tibble(spec = "Subsector_ConstVsMfg", term = "b_union_mfg",
         est = coeftest(m_sub_cm, vcovHC(m_sub_cm, "HC1"))["b_union_mfg", 1],
         se  = coeftest(m_sub_cm, vcovHC(m_sub_cm, "HC1"))["b_union_mfg", 2],
         p_hc1 = coeftest(m_sub_cm, vcovHC(m_sub_cm, "HC1"))["b_union_mfg", 4],
         p_hc3 = coeftest(m_sub_cm, vcovHC(m_sub_cm, "HC3"))["b_union_mfg", 4])
)
write_csv(extra_2a, file.path(out_dir, "kill_t3_arm2a_confounders_extra.csv"))
print(extra_2a, n = 15, width = 180)

# Open judgment calls sensitivity on w4_electric_decoupling_21 (AL, MI, NJ, WV, CO, LA, MA) & w_ee_21 (HI, IA, DC)
cat("\n--- 2A.3 OPEN JUDGMENT CALLS SENSITIVITY ON FULL 50 (ever_dec_plus_eers & alternatives) ---\n")
# Recall from open_judgment_calls.csv:
#   NJ (2020-2026): 3 -> 2 (ACEEE 2025 says LRAM) => FLIPS NJ ever_dec_plus_eers from 1 to 0!
#   MI (2012-2026): 1 -> 3 (I&M RDM; MI already 3 in 2009-2011; flips dec3_plus_eers_2025 from 0 to 1, years from 3 to 18)
#   MI (strict active >= 5 yrs / drop brief 2009-2011 pilot): flips MI ever_dec_plus_eers from 1 to 0!
#   CO (2017-2019): 3 -> 1 (pilot effective Apr 2020; CO still 3 in 2020-2023; flips years from 7 to 4; what if CO pilot excluded -> 0)
#   AL (1998-2026): 0 -> 2 (Rate RSE -> affects dec_ge2, not dec_full; AL has no EERS anyway)
#   LA (2011-2012): 0 -> 2 (already 2 in 2013-2026; LA has no EERS)
#   MA (2008): 3 -> 1 (still 3 in 2009-2026)
#   WV (2024-2026): 1 -> 0 (never 3, no EERS)
#   HI (2004-2008): w_ee_21 2->0, x_eers 1->0 (HI dec3 starts 2010, so HI still 1 for ever_dec_plus_eers!)
#   IA (2024-2026): w_ee_21 1->2 or 0 (IA never dec3)
cs_jc <- cs50 %>%
  mutate(
    dv_base           = ever_dec_plus_eers,
    dv_flip_NJ_to_2   = ifelse(abb == "NJ", 0L, ever_dec_plus_eers),
    dv_drop_MI_brief  = ifelse(abb == "MI", 0L, ever_dec_plus_eers),
    dv_drop_CO_pilot  = ifelse(abb == "CO", 0L, ever_dec_plus_eers),
    dv_flip_NJ_MI_CO  = ifelse(abb %in% c("NJ", "MI", "CO"), 0L, ever_dec_plus_eers),
    dv_2025_MI_as_3   = ifelse(abb == "MI", 1L, dec3_plus_eers_2025),
    dv_2025_NJ_as_2   = ifelse(abb == "NJ", 0L, dec3_plus_eers_2025),
    dv_2025_MI3_NJ2   = case_when(abb == "MI" ~ 1L, abb == "NJ" ~ 0L, TRUE ~ dec3_plus_eers_2025),
    dv_dec_ge2_eers_AL_LA = ever_dec_ge2_eers # AL & LA have no EERS, so unchanged!
  )
jc_dvs <- c("dv_base", "dv_flip_NJ_to_2", "dv_drop_MI_brief", "dv_drop_CO_pilot",
            "dv_flip_NJ_MI_CO", "dec3_plus_eers_2025", "dv_2025_MI_as_3", "dv_2025_NJ_as_2", "dv_2025_MI3_NJ2",
            "ever_dec_ge2_eers")
sd_u50 <- sd(cs50$b_union)
jc_2a_res <- map_dfr(jc_dvs, function(dv) {
  m1 <- lm(as.formula(paste0(dv, " ~ b_union + TW_MRP_Ideo")), data = cs_jc)
  m6 <- lm(as.formula(paste0(dv, " ~ b_union + b_sh_mine + b_sh_mfg + b_sh_util + EverDereg + TW_MRP_Ideo")), data = cs_jc)
  c1 <- coeftest(m1, vcovHC(m1, "HC1")); c1_3 <- coeftest(m1, vcovHC(m1, "HC3"))
  c6 <- coeftest(m6, vcovHC(m6, "HC1")); c6_3 <- coeftest(m6, vcovHC(m6, "HC3"))
  tibble(
    dv = dv, n_ones = sum(cs_jc[[dv]]),
    b_ideo_1sd = c1["b_union", 1] * sd_u50, p_ideo_hc1 = c1["b_union", 4], p_ideo_hc3 = c1_3["b_union", 4],
    b_6var_1sd = c6["b_union", 1] * sd_u50, p_6var_hc1 = c6["b_union", 4], p_6var_hc3 = c6_3["b_union", 4]
  )
})
write_csv(jc_2a_res, file.path(out_dir, "kill_t3_arm2a_judgment_flips.csv"))
print(jc_2a_res, n = 15, width = 200)

# 50-state LOSO, 4-region LORO, 1,000-perm RI (Freedman-Lane), & sensemakr on Full 50!
cat("\n--- 2A.4 50-STATE LOSO, 4-REGION LORO, 1,000-PERM RI & SENSEMAKR (FULL 50) ---\n")
loso_2a <- map_dfr(cs50$abb, function(st) {
  d <- cs50 %>% filter(abb != st)
  m1 <- lm(ever_dec_plus_eers ~ b_union + TW_MRP_Ideo, data = d)
  m6 <- lm(ever_dec_plus_eers ~ b_union + b_sh_mine + b_sh_mfg + b_sh_util + EverDereg + TW_MRP_Ideo, data = d)
  c1 <- coeftest(m1, vcovHC(m1, "HC1")); c6 <- coeftest(m6, vcovHC(m6, "HC1"))
  tibble(dropped = st,
         b_ideo = c1["b_union", 1] * sd(d$b_union), p_ideo = c1["b_union", 4],
         b_6var = c6["b_union", 1] * sd(d$b_union), p_6var = c6["b_union", 4])
})
write_csv(loso_2a, file.path(out_dir, "kill_t3_arm2a_loso50.csv"))
cat(sprintf("LOSO-50 (+Ideo): b_1sd in [%.3f, %.3f], max p = %.4f (drop %s), %d/50 p<0.05\n",
            min(loso_2a$b_ideo), max(loso_2a$b_ideo), max(loso_2a$p_ideo),
            loso_2a$dropped[which.max(loso_2a$p_ideo)], sum(loso_2a$p_ideo < 0.05)))
cat(sprintf("LOSO-50 (6-var): b_1sd in [%.3f, %.3f], max p = %.4f (drop %s), %d/50 p<0.05\n",
            min(loso_2a$b_6var), max(loso_2a$b_6var), max(loso_2a$p_6var),
            loso_2a$dropped[which.max(loso_2a$p_6var)], sum(loso_2a$p_6var < 0.05)))

loro_2a <- map_dfr(sort(unique(cs50$census_region)), function(reg) {
  d <- cs50 %>% filter(census_region != reg)
  m1 <- lm(ever_dec_plus_eers ~ b_union + TW_MRP_Ideo, data = d)
  m6 <- lm(ever_dec_plus_eers ~ b_union + b_sh_mine + b_sh_mfg + b_sh_util + EverDereg + TW_MRP_Ideo, data = d)
  c1 <- coeftest(m1, vcovHC(m1, "HC1")); c6 <- coeftest(m6, vcovHC(m6, "HC1"))
  tibble(dropped_region = reg, n = nrow(d),
         b_ideo_1sd = c1["b_union", 1] * sd(d$b_union), p_ideo_hc1 = c1["b_union", 4],
         b_6var_1sd = c6["b_union", 1] * sd(d$b_union), p_6var_hc1 = c6["b_union", 4])
})
write_csv(loro_2a, file.path(out_dir, "kill_t3_arm2a_loro4.csv"))
print(loro_2a, width = 180)

# Freedman-Lane 1,000-perm RI for b_union controlling for TW_MRP_Ideo AND controlling for 6-var covariates
set.seed(20260412)
B_perm <- 1000
run_fl_ri <- function(dat, fml_full, fml_red, term = "b_union", B = 1000) {
  m_full <- lm(as.formula(fml_full), data = dat)
  m_red  <- lm(as.formula(fml_red),  data = dat)
  t_obs  <- coef(summary(m_full))[term, "t value"]
  b_obs  <- coef(m_full)[term]
  yhat_r <- fitted(m_red)
  res_r  <- resid(m_red)
  t_perm <- numeric(B)
  y_name <- all.vars(as.formula(fml_full))[1]
  for (b in seq_len(B)) {
    dp <- dat
    dp[[y_name]] <- yhat_r + sample(res_r)
    mp <- lm(as.formula(fml_full), data = dp)
    t_perm[b] <- coef(summary(mp))[term, "t value"]
  }
  tibble(spec = fml_full, b_obs = b_obs, t_obs = t_obs,
         p_ri_two = (1 + sum(abs(t_perm) >= abs(t_obs))) / (B + 1),
         p_ri_one = (1 + sum(t_perm >= t_obs)) / (B + 1))
}

ri_2a <- bind_rows(
  run_fl_ri(cs50, "ever_dec_plus_eers ~ b_union + TW_MRP_Ideo", "ever_dec_plus_eers ~ TW_MRP_Ideo", "b_union", B_perm),
  run_fl_ri(cs50, "ever_dec_plus_eers ~ b_union + b_sh_mine + b_sh_mfg + b_sh_util + EverDereg + TW_MRP_Ideo",
            "ever_dec_plus_eers ~ b_sh_mine + b_sh_mfg + b_sh_util + EverDereg + TW_MRP_Ideo", "b_union", B_perm)
)
write_csv(ri_2a, file.path(out_dir, "kill_t3_arm2a_ri1000.csv"))
print(ri_2a, width = 180)

# sensemakr on Full 50 (benchmarked against TW_MRP_Ideo at kd = 0.5, 1!)
m_sm1 <- lm(ever_dec_plus_eers ~ b_union + TW_MRP_Ideo, data = cs50)
m_sm6 <- lm(ever_dec_plus_eers ~ b_union + b_sh_mine + b_sh_mfg + b_sh_util + EverDereg + TW_MRP_Ideo, data = cs50)
sm1 <- sensemakr(model = m_sm1, treatment = "b_union", benchmark_covariates = "TW_MRP_Ideo", kd = c(0.5, 1))
sm6 <- sensemakr(model = m_sm6, treatment = "b_union", benchmark_covariates = "TW_MRP_Ideo", kd = c(0.5, 1))
sm_2a <- bind_rows(
  as_tibble(sm1$sensitivity_stats) %>% mutate(model = "Full50_b_union_plus_Ideo"),
  as_tibble(sm6$sensitivity_stats) %>% mutate(model = "Full50_6var_horserace")
)
write_csv(sm_2a, file.path(out_dir, "kill_t3_arm2a_sensemakr.csv"))
print(sm_2a, width = 200)
cat("\nBenchmark bounds (0.5x & 1x TW_MRP_Ideo) on Full 50 (+Ideo):\n")
print(sm1$bounds)
cat("\nBenchmark bounds (0.5x & 1x TW_MRP_Ideo) on Full 50 (6-var):\n")
print(sm6$bounds)

# ==============================================================================
# PART B: ARM 2B — UTILITY LABOR SHARE (NUMERATOR vs DENOMINATOR KILL TEST!)
# ==============================================================================
cat("\n=================================================================\n")
cat("ARM 2B: UTILITY LABOR SHARE — NUMERATOR (REAL PAYROLL) vs DENOMINATOR (ELEC REV = P x Q)!\n")
cat("=================================================================\n")
d98_24 <- df %>% filter(year >= 1998, year <= 2024)
splits24 <- list(
  Discovery35 = d98_24 %>% filter(split == "discovery"),
  Holdout15   = d98_24 %>% filter(split == "holdout"),
  Full50      = d98_24 %>% filter(split %in% c("discovery", "holdout")),
  Full51_DC   = d98_24,
  Full50_RegPUC = d98_24 %>% filter(split %in% c("discovery", "holdout"), EverDeregulated == 0),
  Full50_Restr  = d98_24 %>% filter(split %in% c("discovery", "holdout"), EverDeregulated == 1)
)

# Exact 3-way decomposition outcomes + GDP-based benchmarks!
decomp_ys <- c(
  "ln_util_labshare_rev",        # = ln_real_comp_util_pc_cpi - ln_elec_rev_real_pc_cpi
  "ln_real_comp_util_pc_cpi",    # NUMERATOR: Real utility compensation per capita (CPI)
  "ln_elec_rev_real_pc_cpi",     # DENOMINATOR: Real retail electricity revenue per capita (CPI)
  "ln_p_elec_all_cpi",           # DENOM PART 1: Real average electricity price (CPI)
  "ln_elec_sales_pc",            # DENOM PART 2: Total electricity sales MWh per capita
  "ln_real_comp_util_pc_gdpdef", # NUMERATOR (GDP deflator)
  "ln_util_labshare_gdpdef",     # Utility comp / utility nominal GDP
  "ln_realgdp_util_pc",          # Real utility GDP per capita
  "ln_util_labshare_dir"         # Direct EIA elec_revenue_total_kusd denominator check
)
arm2b_pols <- c("eers_any_lag1_exact", "x_eers_lag1", "dec_full_lag1", "dec3_plus_eers_lag1",
                "irt_audited_2026_lag1", "rps_bind_any_lag1", "ghg_cap_lag1")

twfe_2b <- imap_dfr(splits24, function(dat, sname) {
  map_dfr(decomp_ys, function(y) {
    map_dfr(arm2b_pols, function(x) {
      d <- dat %>% filter(!is.na(.data[[y]]), !is.na(.data[[x]]))
      if (nrow(d) < 30 || length(unique(d[[x]])) < 2) return(NULL)
      m <- tryCatch(feols(as.formula(paste0(y, " ~ ", x, " | abb + year")), data = d, cluster = ~abb), error = function(e) NULL)
      if (is.null(m)) return(NULL)
      ct <- coeftable(m)
      tibble(sample = sname, outcome = y, policy = x, n_obs = nobs(m), n_states = n_distinct(d$abb),
             beta = ct[x, 1], se = ct[x, 2], p_val = ct[x, 4])
    })
  })
})
write_csv(twfe_2b, file.path(out_dir, "kill_t3_arm2b_twfe_decomp.csv"))

cat("\n--- 2B.1 EXACT ADDITIVE TWFE DECOMPOSITION: RATIO = NUMERATOR (PAYROLL) - DENOM (PRICE + SALES) ---\n")
for (p in c("eers_any_lag1_exact", "x_eers_lag1", "dec_full_lag1", "dec3_plus_eers_lag1", "irt_audited_2026_lag1")) {
  cat(sprintf("\nPolicy: %s\n", p))
  print(twfe_2b %>%
          filter(policy == p, outcome %in% c("ln_util_labshare_rev", "ln_real_comp_util_pc_cpi",
                                             "ln_elec_rev_real_pc_cpi", "ln_p_elec_all_cpi",
                                             "ln_elec_sales_pc", "ln_util_labshare_gdpdef")) %>%
          mutate(sig = case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
                 cell = sprintf("%+.4f%s(%.2f)", beta, sig, p_val)) %>%
          select(sample, outcome, cell) %>%
          pivot_wider(names_from = outcome, values_from = cell),
        width = 240)
}

# Formal Holdout pooling & Natural Gas Price Control on Arm 2B (Full 50)!
cat("\n--- 2B.2 HOLDOUT POOLING & GAS-PRICE CONTROL ON FULL 50 (RATIO vs NUMERATOR vs DENOMINATOR) ---\n")
d50_24 <- splits24$Full50
ng_ctrl_2b <- map_dfr(c("eers_any_lag1_exact", "x_eers_lag1", "dec_full_lag1", "dec3_plus_eers_lag1"), function(x) {
  map_dfr(c("ln_util_labshare_rev", "ln_real_comp_util_pc_cpi", "ln_elec_rev_real_pc_cpi", "ln_p_elec_all_cpi", "ln_elec_sales_pc"), function(y) {
    d <- d50_24 %>% filter(!is.na(.data[[y]]), !is.na(.data[[x]]), !is.na(ln_p_ng_elec), !is.na(ln_p_ng_ind))
    m0 <- feols(as.formula(paste0(y, " ~ ", x, " | abb + year")), data = d, cluster = ~abb)
    m1 <- feols(as.formula(paste0(y, " ~ ", x, " + ln_p_ng_elec + ln_p_ng_ind | abb + year")), data = d, cluster = ~abb)
    mp <- feols(as.formula(paste0(y, " ~ ", x, " + ", x, ":is_holdout | abb + year")), data = d, cluster = ~abb)
    inm <- paste0(x, ":is_holdout")
    tibble(
      policy = x, outcome = y,
      b_base = coef(m0)[x], p_base = coeftable(m0)[x, 4],
      b_ctrl_ng = coef(m1)[x], p_ctrl_ng = coeftable(m1)[x, 4],
      b_hold_int = coef(mp)[inm], p_hold_int = coeftable(mp)[inm, 4]
    )
  })
})
write_csv(ng_ctrl_2b, file.path(out_dir, "kill_t3_arm2b_gas_and_pooling.csv"))
print(ng_ctrl_2b, n = 25, width = 200)

# SUNAB & CLEAN LP-DiD DECOMPOSITION (RATIO vs NUMERATOR vs DENOMINATOR = PRICE + VOLUME)!
run_sunab_2b <- function(data, yvar, treat_var, label) {
  cohorts <- data %>%
    group_by(abb) %>%
    summarise(g = ifelse(any(.data[[treat_var]] == 1, na.rm = TRUE),
                         min(year[.data[[treat_var]] == 1], na.rm = TRUE), 10000), .groups = "drop")
  d <- data %>% left_join(cohorts, by = "abb") %>% filter(g > min(data$year), !is.na(.data[[yvar]]))
  n_tr <- n_distinct(d$abb[d$g < 10000]); n_ct <- n_distinct(d$abb[d$g == 10000])
  if (n_tr < 2 || n_ct < 2) return(NULL)
  m <- tryCatch(feols(as.formula(paste0(yvar, " ~ sunab(g, year, ref.p = -1) | abb + year")), data = d, cluster = ~abb),
                error = function(e) NULL)
  if (is.null(m)) return(NULL)
  d_tr <- d %>% filter(g < 10000) %>% mutate(rel_t = year - g)
  b_raw <- m$coefficients
  V_raw <- tryCatch(vcov(m), error = function(e) NULL)
  get_period_vcov <- function(ks) {
    if (is.null(V_raw)) return(NULL)
    wts <- d_tr %>% filter(rel_t %in% ks) %>% count(rel_t, g) %>%
      mutate(cname = paste0("year::", rel_t, ":cohort::", g)) %>%
      filter(cname %in% names(b_raw)) %>%
      group_by(rel_t) %>% mutate(w = n / sum(n)) %>% ungroup()
    ks_ok <- sort(unique(wts$rel_t))
    if (length(ks_ok) == 0) return(NULL)
    A <- matrix(0, nrow = length(ks_ok), ncol = length(b_raw),
                dimnames = list(paste0("year::", ks_ok), names(b_raw)))
    for (i in seq_along(ks_ok)) {
      sub <- wts %>% filter(rel_t == ks_ok[i])
      A[i, sub$cname] <- sub$w
    }
    list(b = setNames(as.numeric(A %*% b_raw), rownames(A)), V = A %*% V_raw %*% t(A))
  }
  get_lc <- function(ks) {
    pv <- get_period_vcov(ks)
    if (is.null(pv)) return(c(est = NA_real_, p = NA_real_))
    w <- rep(1 / length(pv$b), length(pv$b))
    b <- sum(w * pv$b)
    se <- sqrt(as.numeric(t(w) %*% pv$V %*% w))
    c(est = b, p = 2 * pt(-abs(b / se), df = n_distinct(d$abb) - 1))
  }
  pre <- get_lc(-5:-2); post <- get_lc(0:8)
  s_att <- tryCatch(coeftable(summary(m, agg = "ATT")), error = function(e) NULL)
  pre_wald_p <- tryCatch({
    pv <- get_period_vcov(-5:-2)
    if (!is.null(pv) && length(pv$b) >= 2) {
      pf(as.numeric(t(pv$b) %*% solve(pv$V) %*% pv$b) / length(pv$b),
         df1 = length(pv$b), df2 = n_distinct(d$abb) - 1, lower.tail = FALSE)
    } else NA_real_
  }, error = function(e) NA_real_)
  tibble(sample = label, treatment = treat_var, outcome = yvar, n_treat = n_tr, n_ctrl = n_ct,
         pre_est = pre["est"], pre_p = pre["p"], pre_wald_p = pre_wald_p,
         post08_est = post["est"], post08_p = post["p"],
         att_est = if (!is.null(s_att)) s_att["ATT", 1] else NA_real_,
         att_se  = if (!is.null(s_att)) s_att["ATT", 2] else NA_real_,
         att_p   = if (!is.null(s_att)) s_att["ATT", 4] else NA_real_)
}

sunab_2b <- imap_dfr(splits24[c("Discovery35", "Holdout15", "Full50", "Full51_DC", "Full50_RegPUC")], function(dat, sname) {
  map_dfr(c("eers_any", "dec_full", "dec3_plus_eers"), function(tr) {
    map_dfr(c("ln_util_labshare_rev", "ln_real_comp_util_pc_cpi", "ln_elec_rev_real_pc_cpi",
              "ln_p_elec_all_cpi", "ln_elec_sales_pc", "ln_util_labshare_gdpdef"), function(y) {
      run_sunab_2b(dat, y, tr, sname)
    })
  })
})
write_csv(sunab_2b, file.path(out_dir, "kill_t3_arm2b_sunab_decomp.csv"))

cat("\n--- 2B.3 SUNAB EVENT-STUDY DECOMPOSITION (PRE-TRENDS vs ATT: NUMERATOR vs DENOMINATOR!) ---\n")
print(sunab_2b %>%
        filter(sample %in% c("Discovery35", "Holdout15", "Full50", "Full50_RegPUC"),
               treatment %in% c("eers_any", "dec_full")) %>%
        select(treatment, sample, outcome, n_treat, pre_est, pre_p, pre_wald_p, post08_est, post08_p, att_est, att_p) %>%
        arrange(treatment, sample, outcome),
      n = 60, width = 220)

# Clean LP-DiD Decomposition on Discovery 35, Holdout 15, Full 50, Full 50 RegPUC
run_lpdid_2b <- function(data, yvar, treat_var, label, horizons = c(-3, -2, 0, 2, 4, 6, 8)) {
  d <- data %>% arrange(abb, year) %>% group_by(abb) %>%
    mutate(D = .data[[treat_var]], dD = D - dplyr::lag(D, 1), Y = .data[[yvar]], Y_tm1 = dplyr::lag(Y, 1)) %>% ungroup()
  map_dfr(horizons, function(h) {
    dh <- d %>% group_by(abb) %>%
      mutate(Y_th = if (h >= 0) dplyr::lead(Y, h) else dplyr::lag(Y, abs(h)),
             D_th = if (h >= 0) dplyr::lead(D, h) else dplyr::lag(D, abs(h)),
             is_new = (dD == 1),
             is_ctrl = if (h >= 0) (D == 0 & dplyr::lag(D, 1) == 0 & D_th == 0) else (D == 0 & dplyr::lag(D, 1) == 0)) %>%
      ungroup() %>% filter(is_new | is_ctrl) %>% mutate(dy = Y_th - Y_tm1) %>% filter(!is.na(dy), !is.na(dD))
    if (sum(dh$is_new) < 2 || nrow(dh) < 25) return(NULL)
    m <- tryCatch(feols(dy ~ dD | year, data = dh, cluster = ~abb), error = function(e) NULL)
    if (is.null(m)) return(NULL)
    ct <- coeftable(m)
    tibble(sample = label, treatment = treat_var, outcome = yvar, horizon = h,
           n_events = sum(dh$is_new), est = ct["dD", 1], se = ct["dD", 2], p_val = ct["dD", 4])
  })
}

lpdid_2b <- imap_dfr(splits24[c("Discovery35", "Holdout15", "Full50", "Full50_RegPUC")], function(dat, sname) {
  map_dfr(c("eers_any", "dec_full"), function(tr) {
    map_dfr(c("ln_util_labshare_rev", "ln_real_comp_util_pc_cpi", "ln_elec_rev_real_pc_cpi",
              "ln_p_elec_all_cpi", "ln_elec_sales_pc"), function(y) {
      run_lpdid_2b(dat, y, tr, sname)
    })
  })
})
write_csv(lpdid_2b, file.path(out_dir, "kill_t3_arm2b_lpdid_decomp.csv"))

cat("\n--- 2B.4 CLEAN LP-DiD DECOMPOSITION ON FULL 50 (RATIO = NUMERATOR - DENOM_REV) ---\n")
print(lpdid_2b %>%
        filter(sample == "Full50") %>%
        mutate(sig = case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
               cell = sprintf("%+.3f%s", est, sig)) %>%
        select(treatment, outcome, horizon, cell) %>%
        pivot_wider(names_from = horizon, values_from = cell, names_prefix = "h") %>%
        arrange(treatment, outcome),
      n = 20, width = 200)

cat("\n--- 2B.5 CLEAN LP-DiD DECOMPOSITION ON HOLDOUT 15 ---\n")
print(lpdid_2b %>%
        filter(sample == "Holdout15") %>%
        mutate(sig = case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""),
               cell = sprintf("%+.3f%s(n=%d)", est, sig, n_events)) %>%
        select(treatment, outcome, horizon, cell) %>%
        pivot_wider(names_from = horizon, values_from = cell, names_prefix = "h") %>%
        arrange(treatment, outcome),
      n = 20, width = 200)

cat("\nDONE: kill_t3_02_arm2_union_labor.R completed cleanly.\n")
