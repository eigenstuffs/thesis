#!/usr/bin/env Rscript
# hunt5_05_coalitions_instrument_choice.R
# PART 3: Distributive Coalitions -> Instrument Choice (1998-2025)
# Tests how organized labor (total & sectoral unionization), utility regulation/ownership,
# manufacturing/fossil/professional industry shares, and nuclear capacity predict:
#   (a) 100% CES vs 100% Renewables-only vs Moderate RPS vs No RPS
#   (b) Utility-compensating (Decoupling + EERS) vs Carbon Caps vs RPS-only
#   (c) Rate-shifting (ln_res_ind_ratio) and Olson Industrial-Stake Moderation
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery")
# STRICT FE DISCIPLINE: Clean cross-sectional baselines + Clean State + Year FE (| abb + year, cluster = ~abb)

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

# Build clean sectoral electricity sales shares and lagged coalition predictors
df <- df %>%
  group_by(abb) %>%
  mutate(
    sh_elec_ind = ifelse(seds_ESTCB > 0, 100 * seds_ESICB / seds_ESTCB, NA_real_),
    sh_elec_res = ifelse(seds_ESTCB > 0, 100 * seds_ESRCB / seds_ESTCB, NA_real_),
    sh_elec_com = ifelse(seds_ESTCB > 0, 100 * seds_ESCCB / seds_ESTCB, NA_real_),

    # Policy indicators
    rps_bind_any = as.integer(x_rps_binding_audited > 0),
    eers_any     = as.integer(!is.na(x_eers) & x_eers > 0),
    dec_full     = as.integer(w4_electric_decoupling_21 == 3),
    dec_lram     = as.integer(w4_electric_decoupling_21 == 2),
    dec_ge2      = as.integer(w4_electric_decoupling_21 >= 2),
    dec_plus_eers = as.integer(w4_electric_decoupling_21 >= 2 & !is.na(x_eers) & x_eers > 0),
    dec3_plus_eers = as.integer(w4_electric_decoupling_21 == 3 & !is.na(x_eers) & x_eers > 0),
    ghg_cap      = as.integer(environment_ghg_cap_audited > 0),
    pbf          = as.integer(environment_publicbenefit_funds_21 > 0),

    # Lagged predictors for within-state panel models
    union_lag1        = dplyr::lag(unionizationrate_pct, 1),
    union_const_lag1  = dplyr::lag(Union_Construction, 1),
    union_mfg_lag1    = dplyr::lag(Union_Manufacturing, 1),
    union_priv_lag1   = dplyr::lag(Union_Private, 1),
    union_pub_lag1    = dplyr::lag(Union_Public, 1),
    sh_mine_lag1      = dplyr::lag(sh_realgdp_mining_og, 1),
    sh_mfg_lag1       = dplyr::lag(sh_realgdp_mfg, 1),
    sh_util_lag1      = dplyr::lag(sh_realgdp_utilities, 1),
    sh_prof_lag1      = dplyr::lag(sh_realgdp_prof, 1),
    sh_elec_ind_lag1  = dplyr::lag(sh_elec_ind, 1),
    util_dereg_lag1   = dplyr::lag(UtilityDereg, 1),
    ipp_share_lag1    = dplyr::lag(Gen_IPP_Share, 1),
    ideology_lag1     = dplyr::lag(Ideology, 1),
    unified_dem_lag1  = dplyr::lag(UnifiedDem, 1),
    unified_rep_lag1  = dplyr::lag(UnifiedRep, 1)
  ) %>%
  ungroup()

# ==============================================================================
# 1. CROSS-SECTIONAL STATE-LEVEL DATASET (N = 35 DISCOVERY STATES)
#    Baseline 1998-2002 coalition structure -> 2025 policy portfolio & instrument mix
# ==============================================================================
base_cs <- df %>%
  filter(year <= 2025) %>%
  group_by(abb) %>%
  summarise(
    # Baseline 1998-2002 economic & coalition structure (predetermined!)
    b_sh_mine      = mean(sh_realgdp_mining_og[year %in% 1998:2002], na.rm = TRUE),
    b_sh_mfg       = mean(sh_realgdp_mfg[year %in% 1998:2002], na.rm = TRUE),
    b_sh_util      = mean(sh_realgdp_utilities[year %in% 1998:2002], na.rm = TRUE),
    b_sh_prof      = mean(sh_realgdp_prof[year %in% 1998:2002], na.rm = TRUE),
    b_sh_elec_ind  = mean(sh_elec_ind[year %in% 1998:2002], na.rm = TRUE),
    b_union        = mean(unionizationrate_pct[year %in% 1998:2002], na.rm = TRUE),
    b_union_const  = mean(Union_Construction[year %in% 1998:2002], na.rm = TRUE),
    b_union_mfg    = mean(Union_Manufacturing[year %in% 1998:2002], na.rm = TRUE),
    b_union_priv   = mean(Union_Private[year %in% 1998:2002], na.rm = TRUE),
    b_union_pub    = mean(Union_Public[year %in% 1998:2002], na.rm = TRUE),
    b_nuclear_pct  = mean(nucleargen_pct[year %in% 1998:2002], na.rm = TRUE),
    has_nuclear_15 = as.integer(mean(nucleargen_pct[year %in% 2015:2018], na.rm = TRUE) > 1),
    b_coal_pct     = mean(coalgen_pct[year %in% 1998:2002], na.rm = TRUE),
    b_ipp_share    = mean(Gen_IPP_Share[year %in% 1998:2002], na.rm = TRUE),
    EverDereg      = first(EverDeregulated),
    Base_Ideology  = first(Base_Ideology),
    TW_MRP_Ideo    = first(TW_MRP_Ideology),
    pre21_Ideo     = first(pre21_Ideology),
    pre21_union    = mean(unionizationrate_pct[year %in% 2018:2020], na.rm = TRUE),
    pre21_sh_mfg   = mean(sh_realgdp_mfg[year %in% 2018:2020], na.rm = TRUE),
    pre21_sh_mine  = mean(sh_realgdp_mining_og[year %in% 2018:2020], na.rm = TRUE),
    pre21_sh_util  = mean(sh_realgdp_utilities[year %in% 2018:2020], na.rm = TRUE),
    pre21_sh_prof  = mean(sh_realgdp_prof[year %in% 2018:2020], na.rm = TRUE),

    # Outcomes: Policy Portfolio by 2025
    irt_2025         = irt_audited_2026[year == 2025][1],
    polz_2025        = policy_zscore_binding[year == 2025][1],
    ever_rps_bind    = as.integer(any(x_rps_binding_audited > 0, na.rm = TRUE)),
    ever_100_target  = as.integer(any(is_100_ces == 1, na.rm = TRUE)),
    ever_100_ces_nuc = as.integer(any(w4_rps_ces_flag == 1, na.rm = TRUE)),
    ever_100_re_only = as.integer(any(w4_rps_100_renewables_only_flag == 1, na.rm = TRUE)),
    ever_ghg_cap     = as.integer(any(environment_ghg_cap_audited > 0, na.rm = TRUE)),
    ever_eers        = as.integer(any(x_eers > 0, na.rm = TRUE)),
    ever_dec_full    = as.integer(any(w4_electric_decoupling_21 == 3, na.rm = TRUE)),
    ever_dec_lram    = as.integer(any(w4_electric_decoupling_21 == 2, na.rm = TRUE)),
    ever_dec_plus_eers = as.integer(any(w4_electric_decoupling_21 == 3 & !is.na(x_eers) & x_eers > 0)),
    ever_pbf         = as.integer(any(environment_publicbenefit_funds_21 > 0, na.rm = TRUE)),
    rps_exempt_mean  = mean(rps_exempt_load_share[year >= 2005], na.rm = TRUE),

    # Rate-shifting outcomes
    ln_ratio_1998    = ln_res_ind_ratio[year == 1998][1],
    ln_ratio_2025    = ln_res_ind_ratio[year == 2025][1],
    d_ln_ratio_98_25 = ln_ratio_2025 - ln_ratio_1998,
    mean_ln_ratio_15_25 = mean(ln_res_ind_ratio[year %in% 2015:2025], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    # Policy regime classification (mutually exclusive)
    rps_regime = case_when(
      ever_100_ces_nuc == 1 ~ "1_100pct_CES_TechNeutral",
      ever_100_re_only == 1 ~ "2_100pct_RE_Only",
      ever_rps_bind == 1    ~ "3_Moderate_Binding_RPS",
      TRUE                  ~ "4_No_Binding_RPS"
    ),
    # Instrument architecture among climate adopters (ever_rps_bind == 1 | ever_eers == 1 | ever_ghg_cap == 1)
    inst_arch = case_when(
      ever_ghg_cap == 1 & ever_dec_plus_eers == 1 ~ "A_Cap_Plus_UtilityComp",
      ever_ghg_cap == 1 & ever_dec_plus_eers == 0 ~ "B_Cap_Only",
      ever_ghg_cap == 0 & ever_dec_plus_eers == 1 ~ "C_UtilityComp_NoCap",
      ever_rps_bind == 1 | ever_eers == 1         ~ "D_Mandate_NoCap_NoFullDec",
      TRUE                                        ~ "E_No_Major_Elec_Mandate"
    )
  )

write_csv(base_cs, file.path(out_dir, "hunt5_05_state_coalitions_cs.csv"))

cat("=================================================================\n")
cat("PART 3A. DESCRIPTIVES: COALITION PROFILE BY RPS / CES REGIME (N = 35)\n")
cat("=================================================================\n")
print(base_cs %>%
        group_by(rps_regime) %>%
        summarise(
          n = n(),
          states = paste(abb, collapse = ","),
          dereg_pct = 100 * mean(EverDereg),
          nuc15_pct = 100 * mean(has_nuclear_15),
          b_nuc = mean(b_nuclear_pct),
          b_union = mean(b_union),
          b_u_const = mean(b_union_const),
          b_u_mfg = mean(b_union_mfg),
          b_sh_mine = mean(b_sh_mine),
          b_sh_mfg = mean(b_sh_mfg),
          b_sh_util = mean(b_sh_util),
          b_sh_prof = mean(b_sh_prof),
          TW_Ideo = mean(TW_MRP_Ideo, na.rm = TRUE),
          .groups = "drop"
        ),
      width = 240)

cat("\n--- DETAIL ON THE 11 STATES WITH 100% TARGETS: 100% CES (N=8) vs 100% RE-ONLY (N=3) ---\n")
print(base_cs %>%
        filter(ever_100_target == 1) %>%
        select(abb, rps_regime, EverDereg, has_nuclear_15, b_nuclear_pct, pre21_union, b_union_const,
               pre21_sh_mfg, pre21_sh_util, pre21_sh_prof, TW_MRP_Ideo, ever_ghg_cap, ever_dec_full) %>%
        arrange(rps_regime, desc(b_nuclear_pct)),
      width = 220)

cat("\n--- COALITION PROFILE BY INSTRUMENT ARCHITECTURE (CAP vs UTILITY-COMPENSATING vs NONE) ---\n")
print(base_cs %>%
        group_by(inst_arch) %>%
        summarise(
          n = n(),
          states = paste(abb, collapse = ","),
          dereg_pct = 100 * mean(EverDereg),
          b_union = mean(b_union),
          b_u_const = mean(b_union_const),
          b_sh_mine = mean(b_sh_mine),
          b_sh_mfg = mean(b_sh_mfg),
          b_sh_util = mean(b_sh_util),
          b_sh_prof = mean(b_sh_prof),
          b_sh_elec_ind = mean(b_sh_elec_ind),
          TW_Ideo = mean(TW_MRP_Ideo, na.rm = TRUE),
          d_ln_ratio = mean(d_ln_ratio_98_25, na.rm = TRUE),
          .groups = "drop"
        ),
      width = 240)

# ==============================================================================
# 2. CROSS-SECTIONAL REGRESSIONS: COALITION PREDICTORS OF INSTRUMENT CHOICE
#    BOTH BIVARIATE AND CONTROLLING FOR STATE IDEOLOGY (TW_MRP_Ideo)!
# ==============================================================================
cs_outcomes <- c("irt_2025", "ever_rps_bind", "ever_100_target", "ever_100_ces_nuc",
                 "ever_100_re_only", "ever_ghg_cap", "ever_eers", "ever_dec_full",
                 "ever_dec_lram", "ever_dec_plus_eers", "ever_pbf",
                 "ln_ratio_2025", "d_ln_ratio_98_25")
cs_preds <- c("b_union", "b_union_const", "b_union_mfg", "b_union_priv", "b_union_pub",
              "b_sh_mine", "b_sh_mfg", "b_sh_util", "b_sh_prof", "b_sh_elec_ind",
              "EverDereg", "has_nuclear_15", "b_coal_pct")

cs_res <- map_dfr(cs_outcomes, function(y) {
  map_dfr(cs_preds, function(x) {
    d <- base_cs %>% filter(!is.na(.data[[y]]), !is.na(.data[[x]]), !is.na(TW_MRP_Ideo))
    m0 <- feols(as.formula(paste0(y, " ~ ", x)), data = d, vcov = "HC1")
    m1 <- feols(as.formula(paste0(y, " ~ ", x, " + TW_MRP_Ideo")), data = d, vcov = "HC1")
    ct0 <- coeftable(m0); ct1 <- coeftable(m1)
    sdx <- sd(d[[x]], na.rm = TRUE)
    tibble(
      outcome = y, predictor = x, n = nrow(d),
      b_biv = ct0[x, 1], p_biv = ct0[x, 4], b_biv_1sd = ct0[x, 1] * sdx,
      b_ctrl_ideo = ct1[x, 1], se_ctrl_ideo = ct1[x, 2], p_ctrl_ideo = ct1[x, 4], b_ctrl_1sd = ct1[x, 1] * sdx,
      p_ideo = ct1["TW_MRP_Ideo", 4], r2_ctrl = r2(m1, "r2")[[1]]
    )
  })
})
write_csv(cs_res, file.path(out_dir, "hunt5_05_coalition_cs_regs.csv"))

cat("\n=================================================================\n")
cat("PART 3B. CROSS-SECTIONAL PREDICTORS OF INSTRUMENT CHOICE (CONTROLLING FOR TW_MRP_Ideology!)\n")
cat("   (Showing standardized 1-SD effects and p-values, HC1 SEs, N = 35)\n")
cat("=================================================================\n")
print(cs_res %>%
        filter(outcome %in% c("irt_2025", "ever_100_ces_nuc", "ever_100_re_only", "ever_ghg_cap",
                              "ever_dec_plus_eers", "ever_dec_lram", "ever_pbf", "d_ln_ratio_98_25")) %>%
        mutate(cell = sprintf("%.3f%s (p=%.3f)", b_ctrl_1sd,
                              case_when(p_ctrl_ideo < 0.01 ~ "***", p_ctrl_ideo < 0.05 ~ "**", p_ctrl_ideo < 0.10 ~ "*", TRUE ~ ""),
                              p_ctrl_ideo)) %>%
        select(predictor, outcome, cell) %>%
        pivot_wider(names_from = outcome, values_from = cell),
      n = 20, width = 260)

# Multivariate horse-race for instrument choice controlling for Ideology
cat("\n--- MULTIVARIATE HORSE-RACE FOR INSTRUMENT CHOICE (HC1, N = 35) ---\n")
m_irt  <- feols(irt_2025 ~ b_union + b_sh_mine + b_sh_mfg + b_sh_util + EverDereg + TW_MRP_Ideo, data = base_cs, vcov = "HC1")
m_cap  <- feols(ever_ghg_cap ~ b_union + b_sh_mine + b_sh_mfg + b_sh_util + EverDereg + TW_MRP_Ideo, data = base_cs, vcov = "HC1")
m_dece <- feols(ever_dec_plus_eers ~ b_union + b_sh_mine + b_sh_mfg + b_sh_util + EverDereg + TW_MRP_Ideo, data = base_cs, vcov = "HC1")
m_lram <- feols(ever_dec_lram ~ b_union + b_sh_mine + b_sh_mfg + b_sh_util + EverDereg + TW_MRP_Ideo, data = base_cs, vcov = "HC1")
m_ces  <- feols(ever_100_ces_nuc ~ b_union + has_nuclear_15 + b_sh_mine + b_sh_mfg + EverDereg + TW_MRP_Ideo, data = base_cs, vcov = "HC1")
m_re   <- feols(ever_100_re_only ~ b_union + has_nuclear_15 + b_sh_mine + b_sh_mfg + EverDereg + TW_MRP_Ideo, data = base_cs, vcov = "HC1")
print(etable(m_irt, m_cap, m_dece, m_lram, m_ces, m_re,
             headers = c("IRT25", "GHG_Cap", "Dec3+EERS", "LRAM(2)", "100_CES", "100_RE")))

# Among the 11 states with 100% targets: what predicts CES vs RE-only?
cat("\n--- AMONG 11 STATES WITH 100% TARGETS: CES (N=8) vs RE-ONLY (N=3) ---\n")
d11 <- base_cs %>% filter(ever_100_target == 1)
for (v in c("has_nuclear_15", "b_nuclear_pct", "b_union", "b_union_const", "b_sh_mfg", "b_sh_util", "b_sh_elec_ind", "EverDereg", "TW_MRP_Ideo")) {
  g1 <- d11[[v]][d11$ever_100_ces_nuc == 1]
  g0 <- d11[[v]][d11$ever_100_ces_nuc == 0]
  cat(sprintf("  %-16s | CES(8) mean=%.2f | RE-only(3) mean=%.2f | diff=%.2f\n",
              v, mean(g1, na.rm = TRUE), mean(g0, na.rm = TRUE), mean(g1, na.rm = TRUE) - mean(g0, na.rm = TRUE)))
}

# ==============================================================================
# 3. WITHIN-STATE PANEL MODELS (CLEAN State + Year FE, 1998-2025 & 1998-2020)
#    Do within-state shifts in unionization, industry shares, or deregulation predict policy & rate-shifting?
# ==============================================================================
d98_25 <- df %>% filter(year >= 1998, year <= 2025)
d98_20 <- df %>% filter(year >= 1998, year <= 2020)

panel_ys <- c("irt_audited_2026", "rps_bind_any", "ghg_cap", "eers_any", "dec_full", "dec_lram", "dec3_plus_eers", "ln_res_ind_ratio")
panel_xs_25 <- c("union_lag1", "sh_mine_lag1", "sh_mfg_lag1", "sh_util_lag1", "sh_prof_lag1", "sh_elec_ind_lag1")
panel_xs_20 <- c("union_lag1", "union_const_lag1", "union_mfg_lag1", "union_priv_lag1", "union_pub_lag1",
                 "util_dereg_lag1", "ipp_share_lag1", "ideology_lag1", "unified_dem_lag1")

panel_res <- bind_rows(
  map_dfr(panel_ys, function(y) {
    map_dfr(panel_xs_25, function(x) {
      d <- d98_25 %>% filter(!is.na(.data[[y]]), !is.na(.data[[x]]))
      m <- feols(as.formula(paste0(y, " ~ ", x, " | abb + year")), data = d, cluster = ~abb)
      ct <- coeftable(m)
      tibble(sample = "98_25", outcome = y, predictor = x, n_obs = nobs(m),
             beta = ct[x, 1], se = ct[x, 2], p_val = ct[x, 4])
    })
  }),
  map_dfr(panel_ys, function(y) {
    map_dfr(panel_xs_20, function(x) {
      d <- d98_20 %>% filter(!is.na(.data[[y]]), !is.na(.data[[x]]))
      m <- feols(as.formula(paste0(y, " ~ ", x, " | abb + year")), data = d, cluster = ~abb)
      ct <- coeftable(m)
      tibble(sample = "98_20", outcome = y, predictor = x, n_obs = nobs(m),
             beta = ct[x, 1], se = ct[x, 2], p_val = ct[x, 4])
    })
  })
)
write_csv(panel_res, file.path(out_dir, "hunt5_05_coalition_panel_twfe.csv"))

cat("\n=================================================================\n")
cat("PART 3C. WITHIN-STATE PANEL FE (1998-2025): COALITION SHIFTS -> POLICY & RATE-SHIFTING\n")
cat("=================================================================\n")
print(panel_res %>%
        filter(sample == "98_25") %>%
        mutate(cell = sprintf("%.4f%s (p=%.3f)", beta,
                              case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""), p_val)) %>%
        select(predictor, outcome, cell) %>%
        pivot_wider(names_from = outcome, values_from = cell),
      width = 260)

cat("\n--- WITHIN-STATE PANEL FE (1998-2020): SECTORAL UNIONS, DEREG, IPP, IDEOLOGY -> POLICY & RATE-SHIFTING ---\n")
print(panel_res %>%
        filter(sample == "98_20") %>%
        mutate(cell = sprintf("%.4f%s (p=%.3f)", beta,
                              case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ ""), p_val)) %>%
        select(predictor, outcome, cell) %>%
        pivot_wider(names_from = outcome, values_from = cell),
      width = 260)

# ==============================================================================
# 4. DIRECT OLSON STAKE INTERACTION TEST:
#    Do states with LARGER baseline manufacturing / industrial electricity share
#    shift MORE of climate policy costs onto residential rates (ln_res_ind_ratio)?
# ==============================================================================
cat("\n=================================================================\n")
cat("PART 3D. OLSON INDUSTRIAL-STAKE INTERACTION: POLICY x BASELINE MFG / IND-ELEC SHARE -> ln_res_ind_ratio\n")
cat("=================================================================\n")
d_olson <- d98_25 %>%
  left_join(base_cs %>% select(abb, b_sh_mfg, b_sh_elec_ind, b_union, b_sh_mine), by = "abb") %>%
  mutate(
    z_b_mfg      = as.numeric(scale(b_sh_mfg)),
    z_b_elec_ind = as.numeric(scale(b_sh_elec_ind)),
    z_b_union    = as.numeric(scale(b_union)),
    z_b_mine     = as.numeric(scale(b_sh_mine)),
    rps_bind_any_lag1 = as.integer(x_rps_binding_audited_lag1 > 0),
    eers_any_lag1     = as.integer(x_eers_lag1 > 0)
  )

olson_inter <- map_dfr(c("irt_audited_2026_lag1", "rps_bind_any_lag1", "x_eers_lag1", "eers_any_lag1", "environment_ghg_cap_audited_lag1"), function(p) {
  map_dfr(c("z_b_mfg", "z_b_elec_ind", "z_b_union", "z_b_mine"), function(z) {
    d <- d_olson %>% filter(!is.na(ln_res_ind_ratio), !is.na(.data[[p]]), !is.na(.data[[z]]))
    m <- feols(as.formula(paste0("ln_res_ind_ratio ~ ", p, " + ", p, ":", z, " | abb + year")), data = d, cluster = ~abb)
    ct <- coeftable(m)
    iname <- paste0(p, ":", z)
    tibble(policy = p, moderator = z,
           b_main = ct[p, 1], p_main = ct[p, 4],
           b_inter = ct[iname, 1], se_inter = ct[iname, 2], p_inter = ct[iname, 4])
  })
})
write_csv(olson_inter, file.path(out_dir, "hunt5_05_olson_stake_interactions.csv"))
print(olson_inter %>%
        mutate(sig = case_when(p_inter < 0.01 ~ "***", p_inter < 0.05 ~ "**", p_inter < 0.10 ~ "*", TRUE ~ ""),
               cell = sprintf("main=%.3f (p=%.3f) | int=%.3f%s (p=%.3f)", b_main, p_main, b_inter, sig, p_inter)) %>%
        select(policy, moderator, cell) %>%
        pivot_wider(names_from = moderator, values_from = cell),
      width = 260)
