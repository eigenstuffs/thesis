#!/usr/bin/env Rscript
# ==============================================================================
# RED-TEAM R2 — TARGET 2: C5a (Industrial Polarization Scope Condition)
# Mission: Fix Hawaii 2017 bug + cleaner manufacturing measures, then run
#          merciless identification, holdout, border-pair, lead, specificity,
#          permutation, and sensemakr kill tests!
#
# Tests:
#   1. Descriptives & Uncontaminated Polarization / Manufacturing Measure Audit
#   2. Clean Polarization (Polarization_BothOnly_lag1, h_diffs_lag1, s_diffs_lag1)
#      x Clean Manufacturing (GDP_Mfg, Comp_Mfg SAINC6N, Emp_Mfg, Union_Mfg)
#      across ALL Splits: Discovery 40, Holdout A (10st & ex-HI 9st),
#      Holdout B (2017-2020), Full 50, Full 49 ex-HI, + State[Year] Trends
#   3. Contiguous Border-Pairs (107 pairs, PairID^Year + State FE, State+PairID clust)
#   4. Lead-1 & Lead-2 Placebos with clean h_diffs & Polarization_BothOnly
#   5. Specificity Kill Test: General Social & Economic Policy Conservatism,
#      Residualized Climate Policy controlling for policy_updated_economic +
#      policy_updated_social + UnifiedRep_lag1*Mfg + Ideology_lag1*Mfg, + Midwest Drop
#   6. Permutation Inference (B = 500) & Exact sensemakr (clustered df)
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(fixest)
  library(sensemakr)
})

setFixest_notes(FALSE)
options(scipen = 999, width = 160)
set.seed(20261225)

cache_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
v2_path   <- file.path(cache_dir, "master_panel_v2.rds")
bdr_path  <- file.path(cache_dir, "state_borders.csv")
out_dir   <- "awh/outputs"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

feols_safe <- function(fml, data, vcov = ~State, weights = NULL) {
  f <- as.formula(fml)
  vars <- intersect(all.vars(f), names(data))
  sub <- data %>% filter(if_all(all_of(vars), ~ !is.na(.x)))
  if (nrow(sub) < 25) return(NULL)
  tryCatch({
    if (is.null(weights)) feols(f, data = sub, vcov = vcov)
    else feols(f, data = sub, vcov = vcov, weights = weights)
  }, error = function(e) NULL)
}

extract_term <- function(mod, pat, meta = list()) {
  if (is.null(mod)) return(tibble())
  ct <- as.data.frame(coeftable(mod))
  ct$term <- rownames(ct); rownames(ct) <- NULL
  idx <- grep(pat, ct$term)
  if (length(idx) == 0) return(tibble())
  out <- as_tibble(ct[idx, , drop = FALSE])
  names(out) <- c("est", "se", "tstat", "pval", "term")
  out <- out %>% select(term, est, se, tstat, pval) %>% mutate(nobs = nobs(mod))
  for (nm in names(meta)) out[[nm]] <- meta[[nm]]
  out
}

z_ref <- function(x, ref) (x - mean(ref, na.rm = TRUE)) / sd(ref, na.rm = TRUE)

# ==============================================================================
# PART 0: LOAD & PREPARE CLEAN UNCONTAMINATED PANEL
# ==============================================================================
raw <- readRDS(v2_path) %>% arrange(State, Year)
bdr <- read_csv(bdr_path, show_col_types = FALSE)

# Compute 1998-2000 baseline manufacturing & union shares cleanly
base_st <- raw %>%
  filter(Year %in% 1998:2000) %>%
  group_by(State) %>%
  summarise(
    Base_GDP_Mfg   = mean(GDP_Manufacturing_Share, na.rm = TRUE),
    Base_Comp_Mfg  = mean(Comp_Manufacturing_Share, na.rm = TRUE),
    Base_Emp_Mfg   = mean(Emp_Manufacturing_Share, na.rm = TRUE),
    Base_Union_Mfg = mean(Union_Manufacturing, na.rm = TRUE),
    .groups = "drop"
  )

df <- raw %>%
  left_join(base_st, by = "State") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    # Clean leads for lead placebos
    h_diffs_lead1 = lead(h_diffs, 1),
    h_diffs_lead2 = lead(h_diffs, 2),
    s_diffs_lead1 = lead(s_diffs, 1),
    pol_both_lead1 = lead(Polarization_BothChambersOnly, 1),
    pol_both_lead2 = lead(Polarization_BothChambersOnly, 2),
    Year_num = as.numeric(Year)
  ) %>%
  ungroup()

disc_ref <- df %>% filter(in_discovery == TRUE)

df <- df %>%
  mutate(
    z_Base_GDP_Mfg   = z_ref(Base_GDP_Mfg,   disc_ref$Base_GDP_Mfg),
    z_Base_Comp_Mfg  = z_ref(Base_Comp_Mfg,  disc_ref$Base_Comp_Mfg),
    z_Base_Emp_Mfg   = z_ref(Base_Emp_Mfg,   disc_ref$Base_Emp_Mfg),
    z_Base_Union_Mfg = z_ref(Base_Union_Mfg, disc_ref$Base_Union_Mfg),
    z_Base_Ideo      = z_ref(Base_Ideology,  disc_ref$Base_Ideology),
    z_pol_econ       = z_ref(policy_updated_economic, disc_ref$policy_updated_economic),
    z_pol_soc        = z_ref(policy_updated_social,   disc_ref$policy_updated_social),
    z_pol_all        = z_ref(policy_updated,          disc_ref$policy_updated),
    # Standardized climate DVs for direct comparison with general social/economic policy!
    z_RPS            = z_ref(RPS_binding,      disc_ref$RPS_binding),
    z_CIRT           = z_ref(climate_irt,      disc_ref$climate_irt),
    z_Mand           = z_ref(Pol_MandateCount, disc_ref$Pol_MandateCount),
    z_EERS           = z_ref(EERS_target,      disc_ref$EERS_target)
  )

# ==============================================================================
# PART 1: DESCRIPTIVES & UNCONTAMINATED MEASURE AUDIT
# ==============================================================================
cat("================================================================================\n")
cat("PART 1: UNCONTAMINATED POLARIZATION & MANUFACTURING MEASURE AUDIT\n")
cat("================================================================================\n")

# Check Hawaii and Holdout A coverage for each polarization measure
hi_check <- df %>%
  filter(State == "HI", Year >= 2014) %>%
  select(State, Year, h_diffs, s_diffs, Polarization_lag1, Polarization_BothOnly_lag1, h_diffs_lag1, s_diffs_lag1, RPS_binding)
cat("Hawaii 2014-2020 Polarization Measures:\n")
print(as.data.frame(hi_check %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# Correlations among baseline manufacturing measures & ideology (50 states)
st50 <- df %>% distinct(State, holdout_state, CensusRegion, Base_GDP_Mfg, Base_Comp_Mfg, Base_Emp_Mfg, Base_Union_Mfg, Base_Ideology)
cat("\n50-State Correlation Matrix (Baseline Manufacturing, Union, Ideology):\n")
print(round(cor(st50 %>% select(Base_GDP_Mfg, Base_Comp_Mfg, Base_Emp_Mfg, Base_Union_Mfg, Base_Ideology), use = "complete.obs"), 3))

# Check missingness of each polarization lag by split
pol_cov <- map_dfr(c("Polarization_lag1", "Polarization_BothOnly_lag1", "h_diffs_lag1", "s_diffs_lag1"), function(pv) {
  tibble(
    pol_var = pv,
    n_full = sum(!is.na(df[[pv]])),
    n_states_full = n_distinct(df$State[!is.na(df[[pv]])]),
    n_disc = sum(!is.na(df[[pv]][df$in_discovery])),
    n_holdA = sum(!is.na(df[[pv]][df$holdout_state])),
    n_holdA_states = n_distinct(df$State[df$holdout_state & !is.na(df[[pv]])]),
    n_holdB = sum(!is.na(df[[pv]][df$Year >= 2017])),
    max_abs_dpol = max(abs(df %>% arrange(State, Year) %>% group_by(State) %>% mutate(d = .data[[pv]] - lag(.data[[pv]], 1)) %>% pull(d)), na.rm = TRUE)
  )
})
write_csv(pol_cov, file.path(out_dir, "redteam_r2_c5a_01_measure_audit.csv"))
cat("\nPolarization Measure Coverage & Max 1-Year Jump:\n")
print(as.data.frame(pol_cov %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# ==============================================================================
# PART 2: CLEAN MEASUREMENT x ALL HOLDOUT SPLITS & STATE TRENDS
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 2: CLEAN POLARIZATION x CLEAN MANUFACTURING ACROSS ALL SPLITS\n")
cat("================================================================================\n")

pol_vars <- c("Polarization_BothOnly_lag1", "h_diffs_lag1", "s_diffs_lag1")
mfg_vars <- c("z_Base_GDP_Mfg", "z_Base_Comp_Mfg", "z_Base_Emp_Mfg", "z_Base_Union_Mfg")
dvs_c5a  <- c("RPS_binding", "climate_irt", "Pol_MandateCount", "EERS_target")

splits <- list(
  list(nm = "1_Disc40_98_16",     dat = df %>% filter(in_discovery == TRUE),              fe = "State + CensusRegion^Year"),
  list(nm = "2_HoldA_10st_StYr",  dat = df %>% filter(holdout_state == TRUE),             fe = "State + Year"),
  list(nm = "3_HoldA_ExHI_9st",   dat = df %>% filter(holdout_state == TRUE, State!="HI"),fe = "State + Year"),
  list(nm = "4_HoldA_10st_RegYr", dat = df %>% filter(holdout_state == TRUE),             fe = "State + CensusRegion^Year"),
  list(nm = "5_HoldB_17_20",      dat = df %>% filter(Year >= 2017),                      fe = "State + CensusRegion^Year"),
  list(nm = "6_Full50_98_20",     dat = df,                                               fe = "State + CensusRegion^Year"),
  list(nm = "7_Full49_ExHI",      dat = df %>% filter(State != "HI"),                     fe = "State + CensusRegion^Year"),
  list(nm = "8_Full50_StYr",      dat = df,                                               fe = "State + Year"),
  list(nm = "9_Full50_StTrends",  dat = df,                                               fe = "State[Year_num] + Year"),
  list(nm = "10_Full50_StTr_Reg", dat = df,                                               fe = "State[Year_num] + CensusRegion^Year")
)

res_splits <- map_dfr(pol_vars, function(pv) {
  map_dfr(mfg_vars, function(mv) {
    map_dfr(dvs_c5a, function(dv) {
      map_dfr(splits, function(sp) {
        # For Holdout B (4 years), check State + Year as well as Region^Year
        fml <- sprintf("%s ~ %s * %s + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | %s",
                       dv, pv, mv, pv, mv, sp$fe)
        m <- feols_safe(fml, sp$dat, vcov = ~State)
        extract_term(m, paste0(pv, ":", mv), list(pol = pv, mfg = mv, dv = dv, split = sp$nm))
      })
    })
  })
})

# Formal Pooling Test: Does Discovery 40 == Holdout A 10 for clean h_diffs_lag1 & BothOnly?
pool_tests <- map_dfr(c("Polarization_BothOnly_lag1", "h_diffs_lag1"), function(pv) {
  map_dfr(c("z_Base_GDP_Mfg", "z_Base_Comp_Mfg"), function(mv) {
    map_dfr(dvs_c5a, function(dv) {
      sub <- df %>% mutate(is_holdA = as.integer(holdout_state))
      fml <- sprintf("%s ~ %s * %s * is_holdA + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State + Year",
                     dv, pv, mv, pv, mv)
      m <- feols_safe(fml, sub, vcov = ~State)
      extract_term(m, paste0(pv, ":", mv, ":is_holdA"), list(pol = pv, mfg = mv, dv = dv, spec = "FormalPoolTest_HoldAvsDisc_StYr"))
    })
  })
})

write_csv(res_splits, file.path(out_dir, "redteam_r2_c5a_02_clean_splits.csv"))
write_csv(pool_tests, file.path(out_dir, "redteam_r2_c5a_02b_pooling_tests.csv"))

cat("\nSummary: Clean Polarization (h_diffs_lag1 & BothOnly) x GDP_Mfg & Comp_Mfg across Splits (RPS & Mandates & CIRT):\n")
res_splits %>%
  filter(pol %in% c("Polarization_BothOnly_lag1", "h_diffs_lag1"),
         mfg %in% c("z_Base_GDP_Mfg", "z_Base_Comp_Mfg", "z_Base_Union_Mfg"),
         dv %in% c("RPS_binding", "climate_irt", "Pol_MandateCount"),
         split %in% c("1_Disc40_98_16", "2_HoldA_10st_StYr", "3_HoldA_ExHI_9st", "5_HoldB_17_20", "6_Full50_98_20", "9_Full50_StTrends")) %>%
  select(pol, mfg, dv, split, est, se, pval, nobs) %>%
  mutate(across(c(est, se, pval), ~round(.x, 3))) %>%
  as.data.frame() %>% print(row.names = FALSE)

cat("\nFormal Pooling Tests (Holdout A vs Discovery difference, triple-interaction p-val):\n")
print(pool_tests %>% mutate(across(c(est, se, tstat, pval), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# ==============================================================================
# PART 3: CONTIGUOUS BORDER-PAIRS (107 PAIRS, PairID^Year + State FE)
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 3: CONTIGUOUS BORDER-PAIR IDENTIFICATION (107 PAIRS, PairID^Year + State FE)\n")
cat("================================================================================\n")

pair_long <- bind_rows(
  bdr %>% select(PairID, State = State1),
  bdr %>% select(PairID, State = State2)
)
st_deg <- pair_long %>% count(State, name = "n_borders") %>% mutate(inv_deg = 1 / n_borders)
pair_long <- pair_long %>% left_join(st_deg, by = "State")

bp_df <- pair_long %>% inner_join(df, by = "State", relationship = "many-to-many")

res_bp <- map_dfr(c("h_diffs_lag1", "Polarization_BothOnly_lag1", "s_diffs_lag1"), function(pv) {
  map_dfr(c("z_Base_GDP_Mfg", "z_Base_Comp_Mfg", "z_Base_Union_Mfg"), function(mv) {
    map_dfr(dvs_c5a, function(dv) {
      # Keep pairs with both states non-NA in year
      sub <- bp_df %>% filter(!is.na(.data[[dv]]), !is.na(.data[[pv]]), !is.na(.data[[mv]])) %>%
        group_by(PairID, Year) %>% filter(n() == 2) %>% ungroup()
      fml <- sprintf("%s ~ %s * %s + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State + PairID^Year",
                     dv, pv, mv, pv, mv)
      m_unw <- feols_safe(fml, sub, vcov = ~State + PairID)
      m_wgt <- feols_safe(fml, sub, vcov = ~State + PairID, weights = ~inv_deg)
      # Also with State linear trends + PairID^Year!
      fml_tr <- sprintf("%s ~ %s * %s + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State[Year_num] + PairID^Year",
                        dv, pv, mv, pv, mv)
      m_tr  <- feols_safe(fml_tr, sub, vcov = ~State + PairID)
      bind_rows(
        extract_term(m_unw, paste0(pv, ":", mv), list(pol = pv, mfg = mv, dv = dv, spec = "BP_St_PairYr_Unw")),
        extract_term(m_wgt, paste0(pv, ":", mv), list(pol = pv, mfg = mv, dv = dv, spec = "BP_St_PairYr_InvDeg")),
        extract_term(m_tr,  paste0(pv, ":", mv), list(pol = pv, mfg = mv, dv = dv, spec = "BP_StTrends_PairYr"))
      )
    })
  })
})
write_csv(res_bp, file.path(out_dir, "redteam_r2_c5a_03_border_pairs.csv"))

cat("\nBorder-Pair Results (h_diffs_lag1 & BothOnly x GDP_Mfg & Comp_Mfg):\n")
res_bp %>%
  filter(pol %in% c("h_diffs_lag1", "Polarization_BothOnly_lag1"),
         mfg %in% c("z_Base_GDP_Mfg", "z_Base_Comp_Mfg")) %>%
  mutate(across(c(est, se, tstat, pval), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

# ==============================================================================
# PART 4: LEAD-1 AND LEAD-2 PLACEBOS (CLEAN h_diffs & Polarization_BothOnly)
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 4: LEAD-1 & LEAD-2 PLACEBOS (CLEAN h_diffs & Polarization_BothOnly)\n")
cat("================================================================================\n")

lead_cfgs <- list(
  list(nm = "h_diffs",  lag1 = "h_diffs_lag1",               ld1 = "h_diffs_lead1",  ld2 = "h_diffs_lead2"),
  list(nm = "BothOnly", lag1 = "Polarization_BothOnly_lag1", ld1 = "pol_both_lead1", ld2 = "pol_both_lead2")
)

res_leads <- map_dfr(lead_cfgs, function(lc) {
  map_dfr(c("z_Base_GDP_Mfg", "z_Base_Comp_Mfg"), function(mv) {
    map_dfr(dvs_c5a, function(dv) {
      # 1. Lag1 alone (baseline on lead1 non-NA sample for exact comparability)
      sub1 <- df %>% filter(!is.na(.data[[lc$lag1]]), !is.na(.data[[lc$ld1]]), !is.na(.data[[dv]]))
      m_l1_only  <- feols_safe(sprintf("%s ~ %s * %s + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                                       dv, lc$lag1, mv, lc$lag1, mv), sub1, vcov = ~State)
      m_f1_only  <- feols_safe(sprintf("%s ~ %s * %s + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                                       dv, lc$ld1, mv, lc$ld1, mv), sub1, vcov = ~State)
      m_joint1   <- feols_safe(sprintf("%s ~ %s * %s + %s * %s + %s:z_Base_Ideo + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                                       dv, lc$lag1, mv, lc$ld1, mv, lc$lag1, lc$ld1, mv), sub1, vcov = ~State)

      sub2 <- df %>% filter(!is.na(.data[[lc$lag1]]), !is.na(.data[[lc$ld2]]), !is.na(.data[[dv]]))
      m_f2_only  <- feols_safe(sprintf("%s ~ %s * %s + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                                       dv, lc$ld2, mv, lc$ld2, mv), sub2, vcov = ~State)
      m_joint2   <- feols_safe(sprintf("%s ~ %s * %s + %s * %s + %s:z_Base_Ideo + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                                       dv, lc$lag1, mv, lc$ld2, mv, lc$lag1, lc$ld2, mv), sub2, vcov = ~State)

      bind_rows(
        extract_term(m_l1_only, paste0(lc$lag1, ":", mv, "|", mv, ":", lc$lag1), list(pol = lc$nm, mfg = mv, dv = dv, spec = "Lag1_Alone_SameSample")),
        extract_term(m_f1_only, paste0(lc$ld1,  ":", mv, "|", mv, ":", lc$ld1),  list(pol = lc$nm, mfg = mv, dv = dv, spec = "Lead1_Alone")),
        extract_term(m_joint1,  paste0("(", lc$lag1, "|", lc$ld1, "):", mv, "|", mv, ":(", lc$lag1, "|", lc$ld1, ")"), list(pol = lc$nm, mfg = mv, dv = dv, spec = "Joint_Lag1_Lead1")),
        extract_term(m_f2_only, paste0(lc$ld2,  ":", mv, "|", mv, ":", lc$ld2),  list(pol = lc$nm, mfg = mv, dv = dv, spec = "Lead2_Alone")),
        extract_term(m_joint2,  paste0("(", lc$lag1, "|", lc$ld2, "):", mv, "|", mv, ":(", lc$lag1, "|", lc$ld2, ")"), list(pol = lc$nm, mfg = mv, dv = dv, spec = "Joint_Lag1_Lead2"))
      )
    })
  })
})
write_csv(res_leads, file.path(out_dir, "redteam_r2_c5a_04_leads.csv"))

cat("\nLead Placebos (h_diffs & BothOnly x GDP_Mfg):\n")
res_leads %>%
  filter(mfg == "z_Base_GDP_Mfg") %>%
  mutate(across(c(est, se, tstat, pval), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

# ==============================================================================
# PART 5: SPECIFICITY KILL TEST (GENERAL POLICY REALIGNMENT & PARTISAN CONTROL)
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 5: SPECIFICITY KILL TEST (GENERAL POLICY, RESIDUALIZED CLIMATE, MIDWEST)\n")
cat("================================================================================\n")

# 5A. Standardized comparison: Climate DVs vs General Social & Economic Policy Conservatism
# Note polarity: higher policy_updated_social / _economic = MORE CONSERVATIVE; higher climate DVs = MORE LIBERAL.
# So negative on climate DVs corresponds to POSITIVE on policy_updated_social / _economic!
res_spec <- map_dfr(c("h_diffs_lag1", "Polarization_BothOnly_lag1"), function(pv) {
  map_dfr(c("z_Base_GDP_Mfg", "z_Base_Comp_Mfg"), function(mv) {
    # 1. General Policy Outcomes (standardized & raw)
    gen_rows <- map_dfr(c("z_pol_soc", "z_pol_econ", "z_pol_all", "z_RPS", "z_CIRT", "z_Mand", "z_EERS"), function(dv) {
      m <- feols_safe(sprintf("%s ~ %s * %s + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                              dv, pv, mv, pv, mv), df, vcov = ~State)
      extract_term(m, paste0(pv, ":", mv), list(pol = pv, mfg = mv, dv = dv, spec = "Standardized_Outcome_Comparison"))
    })

    # 2. Climate DVs controlling for general policy conservatism + partisan control x Mfg + Midwest drop
    ctrl_rows <- map_dfr(dvs_c5a, function(dv) {
      m_base <- feols_safe(sprintf("%s ~ %s * %s + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                                   dv, pv, mv, pv, mv), df, vcov = ~State)
      m_gen  <- feols_safe(sprintf("%s ~ %s * %s + %s:z_Base_Ideo + z_pol_econ + z_pol_soc + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                                   dv, pv, mv, pv, mv), df, vcov = ~State)
      m_genI <- feols_safe(sprintf("%s ~ %s * %s + %s:z_Base_Ideo + z_pol_econ * %s + z_pol_soc * %s + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                                   dv, pv, mv, pv, mv, mv, mv), df, vcov = ~State)
      m_part <- feols_safe(sprintf("%s ~ %s * %s + %s:z_Base_Ideo + UnifiedRep_lag1 * %s + Ideology_lag1 * %s + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                                   dv, pv, mv, pv, mv, mv, mv), df, vcov = ~State)
      m_all  <- feols_safe(sprintf("%s ~ %s * %s + %s:z_Base_Ideo + z_pol_econ + z_pol_soc + UnifiedRep_lag1 * %s + Ideology_lag1 * %s + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                                   dv, pv, mv, pv, mv, mv, mv), df, vcov = ~State)
      m_nomw <- feols_safe(sprintf("%s ~ %s * %s + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                                   dv, pv, mv, pv, mv), df %>% filter(CensusRegion != "Midwest"), vcov = ~State)
      m_mw   <- feols_safe(sprintf("%s ~ %s * %s + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State + Year",
                                   dv, pv, mv, pv, mv), df %>% filter(CensusRegion == "Midwest"), vcov = ~State)
      bind_rows(
        extract_term(m_base, paste0(pv, ":", mv), list(pol = pv, mfg = mv, dv = dv, spec = "0_Baseline_RegYr")),
        extract_term(m_gen,  paste0(pv, ":", mv), list(pol = pv, mfg = mv, dv = dv, spec = "1_Ctrl_GenPol_EconSoc")),
        extract_term(m_genI, paste0(pv, ":", mv), list(pol = pv, mfg = mv, dv = dv, spec = "2_Ctrl_GenPol_x_Mfg")),
        extract_term(m_part, paste0(pv, ":", mv), list(pol = pv, mfg = mv, dv = dv, spec = "3_Ctrl_UnifRep_Ideo_x_Mfg")),
        extract_term(m_all,  paste0(pv, ":", mv), list(pol = pv, mfg = mv, dv = dv, spec = "4_Ctrl_GenPol_AND_Partisan")),
        extract_term(m_nomw, paste0(pv, ":", mv), list(pol = pv, mfg = mv, dv = dv, spec = "5_Drop_Midwest_38st")),
        extract_term(m_mw,   paste0(pv, ":", mv), list(pol = pv, mfg = mv, dv = dv, spec = "6_Midwest_Only_12st"))
      )
    })
    bind_rows(gen_rows, ctrl_rows)
  })
})
write_csv(res_spec, file.path(out_dir, "redteam_r2_c5a_05_specificity.csv"))

cat("\nSpecificity Comparison (Standardized Outcomes: General Social/Econ Policy vs Climate DVs):\n")
res_spec %>%
  filter(spec == "Standardized_Outcome_Comparison", mfg == "z_Base_GDP_Mfg") %>%
  mutate(across(c(est, se, tstat, pval), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

cat("\nSpecificity Controls (Residual Climate Effect after GenPolicy, Partisan Takeover, Midwest Drop):\n")
res_spec %>%
  filter(spec != "Standardized_Outcome_Comparison", mfg == "z_Base_GDP_Mfg",
         dv %in% c("RPS_binding", "climate_irt", "Pol_MandateCount")) %>%
  mutate(across(c(est, se, tstat, pval), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

# ==============================================================================
# PART 6: PERMUTATION INFERENCE (B = 500) & EXACT SENSEMAKR ON CLEANEST SPECS
# ==============================================================================
cat("\n================================================================================\n")
cat("PART 6: PERMUTATION INFERENCE (B = 500) & EXACT SENSEMAKR (CLEANEST SPECS)\n")
cat("================================================================================\n")

B_perm <- 500L
perm_configs <- list(
  list(nm = "h_diffs_GDP_RPS",      pv = "h_diffs_lag1",               mv = "z_Base_GDP_Mfg",  dv = "RPS_binding"),
  list(nm = "h_diffs_GDP_CIRT",     pv = "h_diffs_lag1",               mv = "z_Base_GDP_Mfg",  dv = "climate_irt"),
  list(nm = "h_diffs_GDP_Mand",     pv = "h_diffs_lag1",               mv = "z_Base_GDP_Mfg",  dv = "Pol_MandateCount"),
  list(nm = "BothOnly_GDP_RPS",     pv = "Polarization_BothOnly_lag1", mv = "z_Base_GDP_Mfg",  dv = "RPS_binding"),
  list(nm = "BothOnly_GDP_CIRT",    pv = "Polarization_BothOnly_lag1", mv = "z_Base_GDP_Mfg",  dv = "climate_irt"),
  list(nm = "BothOnly_GDP_Mand",    pv = "Polarization_BothOnly_lag1", mv = "z_Base_GDP_Mfg",  dv = "Pol_MandateCount"),
  list(nm = "h_diffs_Comp_RPS",     pv = "h_diffs_lag1",               mv = "z_Base_Comp_Mfg", dv = "RPS_binding"),
  list(nm = "BothOnly_Comp_RPS",    pv = "Polarization_BothOnly_lag1", mv = "z_Base_Comp_Mfg", dv = "RPS_binding"),
  list(nm = "BothOnly_GDP_RPS_Gen", pv = "Polarization_BothOnly_lag1", mv = "z_Base_GDP_Mfg",  dv = "RPS_binding", ctrl_gen = TRUE)
)

res_perm_sm <- map_dfr(perm_configs, function(cfg) {
  ctrl_str <- if (isTRUE(cfg$ctrl_gen)) " + z_pol_econ + z_pol_soc" else ""
  fml_str <- sprintf("%s ~ %s * %s + %s:z_Base_Ideo%s + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                     cfg$dv, cfg$pv, cfg$mv, cfg$pv, ctrl_str, cfg$mv)
  vars <- intersect(all.vars(as.formula(fml_str)), names(df))
  sub <- df %>% filter(if_all(all_of(vars), ~ !is.na(.x)))
  m_obs <- feols(as.formula(fml_str), data = sub, vcov = ~State)
  term_nm <- paste0(cfg$pv, ":", cfg$mv)
  b_obs <- as.numeric(coef(m_obs)[term_nm])
  se_obs <- as.numeric(se(m_obs)[term_nm])
  t_obs <- b_obs / se_obs
  p_obs <- as.numeric(pvalue(m_obs)[term_nm])
  n_st <- n_distinct(sub$State)
  dof_cl <- n_st - 1L

  # sensemakr (clustered df)
  rv_q  <- as.numeric(robustness_value(t_statistic = t_obs, dof = dof_cl, q = 1, alpha = 1))
  rv_qa <- as.numeric(robustness_value(t_statistic = t_obs, dof = dof_cl, q = 1, alpha = 0.05))
  pr2   <- as.numeric(partial_r2(t_statistic = t_obs, dof = dof_cl))

  # Permutation 1: Permute Base_Mfg across states (holding Region, Ideology, Polarization fixed)
  st_tbl <- sub %>% distinct(State, mfg_val = .data[[cfg$mv]])
  st_idx <- match(sub$State, st_tbl$State)
  set.seed(20261225)
  b_perm_mfg <- numeric(B_perm)
  tmp <- sub
  for (b in seq_len(B_perm)) {
    perm_vals <- sample(st_tbl$mfg_val)
    tmp[[cfg$mv]] <- perm_vals[st_idx]
    mb <- feols(as.formula(fml_str), data = tmp, vcov = ~State)
    b_perm_mfg[b] <- as.numeric(coef(mb)[term_nm])
  }
  ri_p_mfg <- (1 + sum(abs(b_perm_mfg) >= abs(b_obs))) / (B_perm + 1)

  # Permutation 2: Permute Base_Mfg WITHIN CensusRegion across states
  reg_groups <- split(seq_len(nrow(st_tbl)), sub$CensusRegion[match(st_tbl$State, sub$State)])
  set.seed(20261226)
  b_perm_reg <- numeric(B_perm)
  for (b in seq_len(B_perm)) {
    perm_vals <- st_tbl$mfg_val
    for (g in reg_groups) {
      if (length(g) > 1) perm_vals[g] <- sample(perm_vals[g])
    }
    tmp[[cfg$mv]] <- perm_vals[st_idx]
    mb <- feols(as.formula(fml_str), data = tmp, vcov = ~State)
    b_perm_reg[b] <- as.numeric(coef(mb)[term_nm])
  }
  ri_p_reg <- (1 + sum(abs(b_perm_reg) >= abs(b_obs))) / (B_perm + 1)

  tibble(
    spec = cfg$nm, pol = cfg$pv, mfg = cfg$mv, dv = cfg$dv,
    nobs = nobs(m_obs), n_states = n_st,
    est = b_obs, se = se_obs, t_cl = t_obs, p_cl = p_obs,
    ri_p_mfg_global = ri_p_mfg, ri_p_mfg_withinReg = ri_p_reg,
    perm_mean = mean(b_perm_mfg), perm_sd = sd(b_perm_mfg),
    partial_r2_cl = pr2, RV_q_cl = rv_q, RV_qa_cl = rv_qa
  )
})
write_csv(res_perm_sm, file.path(out_dir, "redteam_r2_c5a_06_perm_sensemakr.csv"))

cat("\nPermutation Inference (B = 500) & Exact sensemakr:\n")
print(res_perm_sm %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

cat("\n=== RED-TEAM R2 C5a SCRIPT COMPLETE ===\n")
