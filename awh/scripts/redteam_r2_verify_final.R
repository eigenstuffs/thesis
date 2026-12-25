#!/usr/bin/env Rscript
# ==============================================================================
# RED-TEAM R2 — FINAL TARGETED VERIFICATION
# 1. Regenerate redteam_r2_c5a_04_leads.csv cleanly with BOTH lag1 & lead1/lead2 terms
# 2. Test C3a 1990-1998 -> 1999-2007 historical regime break in:
#    - Discovery 40 vs Holdout A 10 (untouched pre-1999 + Holdout A!)
#    - Border-Pairs (PairID^Year + State FE) + Border-Pairs + Year x Base1998 / TW / State[Year]
#    - Permutation Inference (B = 500) on the 1990-98 -> 1999-07 regime break!
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(haven)
  library(fixest)
})

setFixest_notes(FALSE)
options(scipen = 999, width = 160)
set.seed(20261225)

cache_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
v2_path   <- file.path(cache_dir, "master_panel_v2.rds")
bdr_path  <- file.path(cache_dir, "state_borders.csv")
pol_path  <- file.path(cache_dir, "repo_data/replication/policies_updated.csv")
cw_path   <- file.path(cache_dir, "repo_data/replication/validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta")
out_dir   <- "awh/outputs"

raw <- readRDS(v2_path) %>% arrange(State, Year)
bdr <- read_csv(bdr_path, show_col_types = FALSE)

z_ref <- function(x, ref) (x - mean(ref, na.rm = TRUE)) / sd(ref, na.rm = TRUE)

feols_safe <- function(fml, data, vcov = ~State) {
  f <- as.formula(fml)
  vars <- intersect(all.vars(f), names(data))
  sub <- data %>% filter(if_all(all_of(vars), ~ !is.na(.x)))
  if (nrow(sub) < 20) return(NULL)
  tryCatch(feols(f, data = sub, vcov = vcov), error = function(e) NULL)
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

# ==============================================================================
# PART A: REGENERATE C5a JOINT LEADS CSV WITH BOTH LAG1 AND LEAD1/LEAD2 TERMS
# ==============================================================================
cat("=== PART A: C5a COMPLETE JOINT LAG+LEAD PLACEBO TABLE ===\n")
base_st <- raw %>%
  filter(Year %in% 1998:2000) %>%
  group_by(State) %>%
  summarise(
    Base_GDP_Mfg   = mean(GDP_Manufacturing_Share, na.rm = TRUE),
    Base_Comp_Mfg  = mean(Comp_Manufacturing_Share, na.rm = TRUE),
    .groups = "drop"
  )
df5 <- raw %>%
  left_join(base_st, by = "State") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    h_diffs_lead1  = lead(h_diffs, 1),
    h_diffs_lead2  = lead(h_diffs, 2),
    pol_both_lead1 = lead(Polarization_BothChambersOnly, 1),
    pol_both_lead2 = lead(Polarization_BothChambersOnly, 2)
  ) %>%
  ungroup()
disc5 <- df5 %>% filter(in_discovery == TRUE)
df5 <- df5 %>% mutate(
  z_Base_GDP_Mfg  = z_ref(Base_GDP_Mfg,  disc5$Base_GDP_Mfg),
  z_Base_Comp_Mfg = z_ref(Base_Comp_Mfg, disc5$Base_Comp_Mfg),
  z_Base_Ideo     = z_ref(Base_Ideology, disc5$Base_Ideology)
)

lead_cfgs <- list(
  list(nm = "h_diffs",  lag1 = "h_diffs_lag1",               ld1 = "h_diffs_lead1",  ld2 = "h_diffs_lead2"),
  list(nm = "BothOnly", lag1 = "Polarization_BothOnly_lag1", ld1 = "pol_both_lead1", ld2 = "pol_both_lead2")
)
dvs_c5a <- c("RPS_binding", "climate_irt", "Pol_MandateCount", "EERS_target")

res_leads <- map_dfr(lead_cfgs, function(lc) {
  map_dfr(c("z_Base_GDP_Mfg", "z_Base_Comp_Mfg"), function(mv) {
    map_dfr(dvs_c5a, function(dv) {
      sub1 <- df5 %>% filter(!is.na(.data[[lc$lag1]]), !is.na(.data[[lc$ld1]]), !is.na(.data[[dv]]))
      m_l1_only <- feols_safe(sprintf("%s ~ %s * %s + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                                      dv, lc$lag1, mv, lc$lag1, mv), sub1, vcov = ~State)
      m_f1_only <- feols_safe(sprintf("%s ~ %s * %s + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                                      dv, lc$ld1, mv, lc$ld1, mv), sub1, vcov = ~State)
      m_joint1  <- feols_safe(sprintf("%s ~ %s * %s + %s * %s + %s:z_Base_Ideo + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                                      dv, lc$lag1, mv, lc$ld1, mv, lc$lag1, lc$ld1, mv), sub1, vcov = ~State)

      sub2 <- df5 %>% filter(!is.na(.data[[lc$lag1]]), !is.na(.data[[lc$ld2]]), !is.na(.data[[dv]]))
      m_f2_only <- feols_safe(sprintf("%s ~ %s * %s + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
                                      dv, lc$ld2, mv, lc$ld2, mv), sub2, vcov = ~State)
      m_joint2  <- feols_safe(sprintf("%s ~ %s * %s + %s * %s + %s:z_Base_Ideo + %s:z_Base_Ideo + i(Year, %s) + i(Year, z_Base_Ideo) | State + CensusRegion^Year",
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

res_leads %>%
  filter(mfg == "z_Base_GDP_Mfg", spec %in% c("Joint_Lag1_Lead1", "Joint_Lag1_Lead2")) %>%
  mutate(across(c(est, se, tstat, pval), ~round(.x, 4))) %>%
  as.data.frame() %>% print(row.names = FALSE)

# ==============================================================================
# PART B: C3a DEEP STRESS OF 1990-1998 -> 1999-2007 BREAK & BORDER-PAIR CONTROLS
# ==============================================================================
cat("\n=== PART B: C3a REGIME-BREAK HOLDOUT A, BORDER-PAIR STRESS, & RI (B=500) ===\n")
d_disc_ref <- raw %>% filter(in_discovery == TRUE)
m_cult_ref  <- mean(d_disc_ref$mass_cult_con_est, na.rm = TRUE)
sd_cult_ref <- sd(d_disc_ref$mass_cult_con_est, na.rm = TRUE)
m_econ_ref  <- mean(d_disc_ref$mass_econ_con_est, na.rm = TRUE)
sd_econ_ref <- sd(d_disc_ref$mass_econ_con_est, na.rm = TRUE)
m_pecon_ref <- mean(d_disc_ref$policy_updated_economic, na.rm = TRUE)
sd_pecon_ref <- sd(d_disc_ref$policy_updated_economic, na.rm = TRUE)
m_psoc_ref  <- mean(d_disc_ref$policy_updated_social, na.rm = TRUE)
sd_psoc_ref <- sd(d_disc_ref$policy_updated_social, na.rm = TRUE)

state_meta <- raw %>% distinct(State, CensusRegion, holdout_state, TW_MRP_Ideology)
stopifnot(nrow(state_meta) == 50L)

pol_raw <- read_csv(pol_path, show_col_types = FALSE) %>%
  rename(State = abb, Year = year) %>% filter(State %in% state.abb, Year >= 1990, Year <= 2019)
cw_raw <- read_dta(cw_path) %>%
  rename(State = abb, Year = year) %>% mutate(Year = as.integer(Year)) %>% filter(State %in% state.abb, Year >= 1990, Year <= 2019)

items_90 <- c("climate_action_plan_21", "fgd_21", "ghg_standards_21",
              "netmeter_yearadopted_21", "pace_21", "w_complete_streets_21",
              "w_ee_21", "w_environment_solar_taxcredit_21", "w_environment_state_nepas_21",
              "w_gg_rr_21", "w_ghg_targets_21", "w_mgpo_21",
              "w4_electric_decoupling_21", "w4_environment_state_rps_21", "w4_gas_decoupling_21")
mand_90 <- c("w4_environment_state_rps_21", "fgd_21", "ghg_standards_21", "w_ghg_targets_21", "w_mgpo_21")
mand_full <- c("w4_environment_state_rps_21", "environment_ghg_cap_21",
               "environment_ca_car_emissions_standards_21", "ghg_standards_21",
               "w_ghg_targets_21", "fgd_21", "w_mgpo_21")

h90 <- cw_raw %>%
  left_join(pol_raw, by = c("State", "Year")) %>%
  left_join(state_meta, by = "State") %>%
  left_join(raw %>% select(State, Year, climate_irt), by = c("State", "Year")) %>%
  mutate(
    z_cult     = (mass_cult_con_est - m_cult_ref) / sd_cult_ref,
    z_econ     = (mass_econ_con_est - m_econ_ref) / sd_econ_ref,
    z_pol_econ = (policy_updated_economic - m_pecon_ref) / sd_pecon_ref,
    z_pol_soc  = (policy_updated_social - m_psoc_ref) / sd_psoc_ref,
    z_TW       = z_ref(TW_MRP_Ideology, d_disc_ref$TW_MRP_Ideology),
    Hist_ClimBin_90_19 = rowSums(across(all_of(items_90), ~as.integer(!is.na(.x) & .x > 0))),
    Hist_MandBin_90_19 = rowSums(across(all_of(mand_90), ~as.integer(!is.na(.x) & .x > 0))),
    Pol_MandateCount   = rowSums(across(all_of(mand_full), ~as.integer(!is.na(.x) & .x > 0))),
    Regime = factor(case_when(
      Year <= 1998 ~ "2_1990_1998",
      Year <= 2007 ~ "3_1999_2007",
      TRUE         ~ "4_2008_2019"
    ), levels = c("3_1999_2007", "2_1990_1998", "4_2008_2019")),
    Year_num = as.numeric(Year)
  )
base98 <- h90 %>% filter(Year == 1998) %>% select(State, z_cult_1998 = z_cult, z_econ_1998 = z_econ)
h90 <- h90 %>% left_join(base98, by = "State")
stopifnot(nrow(h90) == 1500L)

# 1. Regime break in Discovery 40 vs Holdout A 10 vs Full 50 vs Border-Pairs!
pair_long <- bind_rows(bdr %>% select(PairID, State = State1), bdr %>% select(PairID, State = State2))
bp90 <- pair_long %>% inner_join(h90, by = "State", relationship = "many-to-many")

brk_checks <- map_dfr(c("Hist_ClimBin_90_19", "Hist_MandBin_90_19", "w4_environment_state_rps_21"), function(dv) {
  m_f50 <- feols_safe(paste0(dv, " ~ z_cult * Regime + z_econ * Regime + z_pol_econ + z_pol_soc | State + Year"), h90, vcov = ~State)
  m_d40 <- feols_safe(paste0(dv, " ~ z_cult * Regime + z_econ * Regime + z_pol_econ + z_pol_soc | State + Year"), filter(h90, !holdout_state), vcov = ~State)
  m_h10 <- feols_safe(paste0(dv, " ~ z_cult * Regime + z_econ * Regime + z_pol_econ + z_pol_soc | State + Year"), filter(h90, holdout_state), vcov = ~State)
  m_bp  <- feols_safe(paste0(dv, " ~ z_cult * Regime + z_econ * Regime + z_pol_econ + z_pol_soc | State + PairID^Year"), bp90, vcov = ~State + PairID)
  bind_rows(
    extract_term(m_f50, "z_cult", list(dv = dv, sample = "Full50_CtrlGenPol")),
    extract_term(m_d40, "z_cult", list(dv = dv, sample = "Disc40_CtrlGenPol")),
    extract_term(m_h10, "z_cult", list(dv = dv, sample = "HoldA10_CtrlGenPol")),
    extract_term(m_bp,  "z_cult", list(dv = dv, sample = "BorderPairs48_CtrlGenPol"))
  )
})
cat("\nRegime Break (1990-98 vs 1999-07 vs 2008-19) across Full50, Disc40, HoldA10, and Border-Pairs:\n")
print(brk_checks %>% mutate(across(c(est, se, tstat, pval), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 2. Border-Pairs (1999-2019 & 1999-2007) with HARD controls: i(Year, z_cult_1998), i(Year, z_TW), State[Year]!
bp99 <- bp90 %>% filter(Year >= 1999)
bp_hard <- map_dfr(list(
  list(nm = "Full48_1999_2019", dat = bp99),
  list(nm = "Early48_1999_2007", dat = filter(bp99, Year <= 2007))
), function(cfg) {
  map_dfr(c("Pol_MandateCount", "climate_irt"), function(dv) {
    m1 <- feols_safe(paste0(dv, " ~ z_econ + z_cult + i(Year, z_cult_1998) + i(Year, z_econ_1998) | State + PairID^Year"), cfg$dat, vcov = ~State + PairID)
    m2 <- feols_safe(paste0(dv, " ~ z_econ + z_cult + i(Year, z_TW) + z_pol_econ + z_pol_soc | State + PairID^Year"), cfg$dat, vcov = ~State + PairID)
    m3 <- feols_safe(paste0(dv, " ~ z_econ + z_cult | State[Year_num] + PairID^Year"), cfg$dat, vcov = ~State + PairID)
    bind_rows(
      extract_term(m1, "^z_cult$|^z_econ$", list(window = cfg$nm, dv = dv, spec = "BP_Ctrl_Year_x_CultEcon1998")),
      extract_term(m2, "^z_cult$|^z_econ$", list(window = cfg$nm, dv = dv, spec = "BP_Ctrl_Year_x_TW_GenPol")),
      extract_term(m3, "^z_cult$|^z_econ$", list(window = cfg$nm, dv = dv, spec = "BP_StateLinearTrends"))
    )
  })
})
cat("\nBorder-Pairs Hard Controls (Year x Base98, Year x TW, State Linear Trends):\n")
print(bp_hard %>% mutate(across(c(est, se, tstat, pval), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

# 3. Permutation Inference (B = 500) on 1990-98 -> 1999-07 Regime Break (Permuting state opinion trajectories!)
B_perm <- 500L
sts <- sort(unique(h90$State)); yrs <- sort(unique(h90$Year))
st_i <- match(h90$State, sts); yr_i <- match(h90$Year, yrs)
mat_c <- mat_e <- matrix(NA_real_, length(sts), length(yrs))
for (k in seq_len(nrow(h90))) { mat_c[st_i[k], yr_i[k]] <- h90$z_cult[k]; mat_e[st_i[k], yr_i[k]] <- h90$z_econ[k] }

perm_brk <- map_dfr(c("Hist_ClimBin_90_19", "Hist_MandBin_90_19", "w4_environment_state_rps_21"), function(dv) {
  fml <- as.formula(paste0(dv, " ~ z_cult * Regime + z_econ * Regime + z_pol_econ + z_pol_soc | State + Year"))
  m_obs <- feols(fml, data = h90, vcov = ~State)
  b_obs <- as.numeric(coef(m_obs)["z_cult:Regime2_1990_1998"])
  se_obs <- as.numeric(se(m_obs)["z_cult:Regime2_1990_1998"])
  p_obs <- as.numeric(pvalue(m_obs)["z_cult:Regime2_1990_1998"])
  set.seed(20261225)
  b_perm <- numeric(B_perm)
  tmp <- h90
  for (b in seq_len(B_perm)) {
    p_ord <- sample.int(length(sts))
    tmp$z_cult <- mat_c[cbind(p_ord[st_i], yr_i)]
    tmp$z_econ <- mat_e[cbind(p_ord[st_i], yr_i)]
    mb <- feols(fml, data = tmp, vcov = ~State)
    b_perm[b] <- as.numeric(coef(mb)["z_cult:Regime2_1990_1998"])
  }
  tibble(
    dv = dv, term = "z_cult:Regime2_1990_1998_vs_9907",
    est = b_obs, se = se_obs, p_cl = p_obs,
    perm_mean = mean(b_perm), perm_sd = sd(b_perm),
    ri_p_B500 = (1 + sum(abs(b_perm) >= abs(b_obs))) / (B_perm + 1)
  )
})
cat("\nPermutation Inference (B = 500) on 1990-98 vs 1999-07 Regime Break:\n")
print(perm_brk %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% as.data.frame(), row.names = FALSE)

write_csv(brk_checks, file.path(out_dir, "redteam_r2_c3a_06a_regime_break_holdout_bp.csv"))
write_csv(bp_hard,    file.path(out_dir, "redteam_r2_c3a_06b_bp_hard_controls.csv"))
write_csv(perm_brk,   file.path(out_dir, "redteam_r2_c3a_06c_regime_break_perm.csv"))
cat("\n=== VERIFICATION COMPLETE ===\n")
