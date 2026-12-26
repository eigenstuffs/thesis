#!/usr/bin/env Rscript
# hunt4_02_preemption_and_diffusion.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery")
# Territory 1: The 27-state Gas-Ban Preemption Wave (Horse Race + Diffusion Velocity)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(pROC)
  library(sandwich)
  library(lmtest)
  library(survival)
})

panel_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds"
out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs"

df <- readRDS(panel_path) %>%
  filter(split == "discovery")

# HARD QUARANTINE ASSERTIONS
stopifnot(
  all(df$split == "discovery"),
  n_distinct(df$abb) == 35,
  !"DC" %in% df$abb,
  nrow(df) == 35 * 29
)

# ==============================================================================
# PART 1A: COMPLETE DESCRIPTIVE AUDIT OF GAS PREEMPTION ON DISCOVERY 35
# ==============================================================================
cat("======================================================================\n")
cat("PART 1A: GAS PREEMPTION ADOPTION LIST & TIMING (DISCOVERY 35)\n")
cat("======================================================================\n")

# Check any differences between gas_preemption_audited and gas_preemption_incl_wa_i2066
wa_diff <- df %>%
  filter(gas_preemption_audited != gas_preemption_incl_wa_i2066) %>%
  select(abb, year, gas_preemption_audited, gas_preemption_incl_wa_i2066)
cat("Differences between gas_preemption_audited and gas_preemption_incl_wa_i2066:\n")
print(wa_diff, n = 20)

# Year-by-year count in Discovery 35
preempt_by_yr <- df %>%
  filter(year >= 2019) %>%
  group_by(year) %>%
  summarise(
    n_audited = sum(gas_preemption_audited == 1, na.rm = TRUE),
    n_incl_wa = sum(gas_preemption_incl_wa_i2066 == 1, na.rm = TRUE),
    new_audited = sum(gas_preemption_audited == 1 & dplyr::lag(gas_preemption_audited, default = 0) == 0), # placeholder fixed below
    .groups = "drop"
  )

# Compute exact state-level adoption year and check for any repeals
preempt_states <- df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  summarise(
    state_name = first(state_name),
    census_region = first(census_region),
    CensusDivision = first(CensusDivision),
    ever_preempt = as.integer(any(gas_preemption_audited == 1)),
    adopt_yr = ifelse(any(gas_preemption_audited == 1), min(year[gas_preemption_audited == 1]), NA_real_),
    still_active_2026 = gas_preemption_audited[year == 2026],
    n_down_preempt = sum(diff(gas_preemption_audited) < 0),
    ever_preempt_incl_wa = as.integer(any(gas_preemption_incl_wa_i2066 == 1)),
    adopt_yr_incl_wa = ifelse(any(gas_preemption_incl_wa_i2066 == 1), min(year[gas_preemption_incl_wa_i2066 == 1]), NA_real_),
    .groups = "drop"
  )

# Pre-wave baseline covariates (2018-2020 political, 2019 energy/economic)
pol_1820 <- df %>%
  filter(year %in% 2018:2020) %>%
  group_by(abb) %>%
  summarise(
    pre21_policy_social = mean(policy_updated_social, na.rm = TRUE),
    pre21_policy_econ   = mean(policy_updated_economic, na.rm = TRUE),
    pre21_policy_all    = mean(policy_updated, na.rm = TRUE),
    pre21_PartyDistance = mean(PartyDistance, na.rm = TRUE),
    pre21_MajorityMed   = mean(MajorityMed, na.rm = TRUE),
    .groups = "drop"
  )

ever_flip_rep <- df %>%
  filter(year %in% 2010:2020) %>%
  group_by(abb) %>%
  summarise(
    ever_flip_rep_1020 = as.integer(any(FlipToUnifiedRep == 1, na.rm = TRUE)),
    yrs_unified_rep_1120 = sum(UnifiedRep == 1 & year >= 2011, na.rm = TRUE),
    .groups = "drop"
  )

base19 <- df %>%
  filter(year == 2019) %>%
  transmute(
    abb,
    pop_2019 = pop,
    ln_pop_2019 = log(pop),
    res_gas_share_2019 = res_gas_share,
    gascons_enduse_2019 = gascons_enduse_pct,
    ngmpb_pc_2019 = NGMPB / (pop / 1e6), # BBTU per million residents
    ln_ngmpb_pc_2019 = log1p(NGMPB / (pop / 1e6)),
    gasprod_pct_2019 = gasprod_pct,
    sh_mining_og_2019 = sh_realgdp_mining_og,
    sh_utilities_2019 = sh_realgdp_utilities,
    sh_mfg_2019 = sh_realgdp_mfg,
    gas_decoup_2019 = w4_gas_decoupling_21,
    gas_decoup_any_2019 = as.integer(w4_gas_decoupling_21 > 0),
    EverDeregulated = EverDeregulated,
    RegulatedPUC = 1 - EverDeregulated,
    PctUrban_2020 = PctUrban_2020,
    pre21_Ideology = pre21_Ideology,
    Base_Ideology = Base_Ideology,
    pre21_UnifiedRep = pre21_UnifiedRep,
    pre21_UnifiedDem = pre21_UnifiedDem,
    pre21_UnifiedRep_inclNE = ifelse(abb == "NE", 1, pre21_UnifiedRep),
    pre21_MassCultCon = pre21_MassCultCon,
    pre21_MassEconCon = pre21_MassEconCon,
    pre21_Polarization = pre21_Polarization,
    pre21_PolicyLib = pre21_PolicyLib,
    TW_MRP_Ideology = TW_MRP_Ideology,
    irt_2019 = irt_audited_2026,
    gdp_pc_2019 = gdp_real2017_percapita_usd,
    ln_gdp_pc_2019 = log(gdp_real2017_percapita_usd),
    elec_price_res_2019 = electricityprice_res_real2024,
    union_2019 = unionizationrate_pct,
    hdd_2019 = HDD,
    Base_CoalGen_Share = Base_CoalGen_Share,
    Base_FossilProd_pc = Base_FossilProd_pc,
    Base_MiningGDP_Share = Base_MiningGDP_Share
  )

irt20 <- df %>%
  filter(year == 2020) %>%
  select(abb, irt_2020 = irt_audited_2026, irt_2020_orig = irt_audited_2020,
         policy_count_binding_2020 = policy_count_binding)

# Contiguous US state adjacency (standard Census adjacency, RESTRICTED STRICTLY to Discovery 35 neighbors!)
# We NEVER inspect or merge holdout states' data; we only look at neighbors within Discovery 35.
adj_list <- list(
  AK = character(0),
  AR = c("LA","MO","MS","OK","TN","TX"),
  CA = c("AZ","NV","OR"),
  FL = c("AL","GA"),
  GA = c("AL","FL","NC","SC","TN"),
  HI = character(0),
  IA = c("IL","MN","MO","NE","SD","WI"),
  ID = c("MT","NV","OR","UT","WA","WY"),
  IL = c("IA","IN","KY","MO","WI"),
  IN = c("IL","KY","MI","OH"),
  KS = c("CO","MO","NE","OK"),
  KY = c("IL","IN","MO","OH","TN","VA","WV"),
  MA = c("CT","NH","NY","RI","VT"),
  MD = c("DE","PA","VA","WV"),
  ME = c("NH"),
  MS = c("AL","AR","LA","TN"),
  MT = c("ID","ND","SD","WY"),
  NC = c("GA","SC","TN","VA"),
  ND = c("MN","MT","SD"),
  NE = c("CO","IA","KS","MO","SD","WY"),
  NJ = c("DE","NY","PA"),
  NM = c("AZ","CO","OK","TX","UT"),
  OH = c("IN","KY","MI","PA","WV"),
  OK = c("AR","CO","KS","MO","NM","TX"),
  OR = c("CA","ID","NV","WA"),
  PA = c("DE","MD","NJ","NY","OH","WV"),
  RI = c("CT","MA"),
  SC = c("GA","NC"),
  UT = c("AZ","CO","ID","NM","NV","WY"),
  VA = c("KY","MD","NC","TN","WV"),
  VT = c("MA","NH","NY"),
  WA = c("ID","OR"),
  WI = c("IA","IL","MI","MN"),
  WV = c("KY","MD","OH","PA","VA"),
  WY = c("CO","ID","MT","NE","SD","UT")
)

disc_set <- preempt_states$abb
irt20_vec <- setNames(irt20$irt_2020, irt20$abb)
adopt_yr_vec <- setNames(preempt_states$adopt_yr, preempt_states$abb)

nbr_stats <- lapply(disc_set, function(st) {
  d_nbrs <- intersect(adj_list[[st]], disc_set)
  n_d <- length(d_nbrs)
  if (n_d == 0) {
    tibble(
      abb = st,
      n_disc_nbrs = 0L,
      nbr_max_irt2020 = NA_real_,
      nbr_mean_irt2020 = NA_real_,
      nbr_any_high_irt = 0L,
      nbr_preempt_by2020 = 0L
    )
  } else {
    nb_irts <- irt20_vec[d_nbrs]
    nb_ayrs <- adopt_yr_vec[d_nbrs]
    tibble(
      abb = st,
      n_disc_nbrs = n_d,
      nbr_max_irt2020 = max(nb_irts, na.rm = TRUE),
      nbr_mean_irt2020 = mean(nb_irts, na.rm = TRUE),
      nbr_any_high_irt = as.integer(any(nb_irts > 1.0, na.rm = TRUE)),
      nbr_preempt_by2020 = as.integer(any(!is.na(nb_ayrs) & nb_ayrs == 2020))
    )
  }
}) %>% bind_rows()

cs <- preempt_states %>%
  left_join(base19, by = "abb") %>%
  left_join(pol_1820, by = "abb") %>%
  left_join(ever_flip_rep, by = "abb") %>%
  left_join(irt20, by = "abb") %>%
  left_join(nbr_stats, by = "abb") %>%
  mutate(
    # Speed metric: 0 if never adopted, else (2027 - adopt_yr) so higher = faster adoption
    # Also years_to_adopt (1 for 2020, 2 for 2021, ..., 7 for 2026; censored at 7 if never)
    time_to_adopt = ifelse(ever_preempt == 1, adopt_yr - 2019, 7),
    adopt_yr_num = adopt_yr
  )

cat("\n--- ADOPTERS OF gas_preemption_audited (Discovery 35) ---\n")
adopters <- cs %>%
  filter(ever_preempt == 1) %>%
  arrange(adopt_yr, abb) %>%
  select(abb, state_name, adopt_yr, still_active_2026, pre21_UnifiedRep,
         pre21_Ideology, res_gas_share_2019, sh_mining_og_2019, PctUrban_2020, irt_2020)
print(adopters, n = 35, width = 150)

cat("\n--- NON-ADOPTERS OF gas_preemption_audited (Discovery 35) ---\n")
non_adopters <- cs %>%
  filter(ever_preempt == 0) %>%
  arrange(desc(pre21_Ideology), abb) %>%
  select(abb, state_name, pre21_UnifiedRep, pre21_UnifiedDem,
         pre21_Ideology, res_gas_share_2019, sh_mining_og_2019, PctUrban_2020, irt_2020)
print(non_adopters, n = 35, width = 150)

cat("\n--- ADOPTION YEAR DISTRIBUTION (Discovery 35) ---\n")
yr_tab <- cs %>%
  filter(ever_preempt == 1) %>%
  count(adopt_yr, name = "n_new") %>%
  mutate(cum_n = cumsum(n_new), pct_of_adopters = round(100 * cum_n / sum(n_new), 1))
print(yr_tab)

cat("\n--- POSITIVITY / OVERLAP CHECK: pre21_UnifiedRep x ever_preempt ---\n")
print(table(UnifiedRep = cs$pre21_UnifiedRep, Preempt = cs$ever_preempt, useNA = "ifany"))
print(table(UnifiedRep_inclNE = cs$pre21_UnifiedRep_inclNE, Preempt = cs$ever_preempt, useNA = "ifany"))
print(table(UnifiedDem = cs$pre21_UnifiedDem, Preempt = cs$ever_preempt, useNA = "ifany"))

cat("\n--- CONSERVATIVE / REPUBLICAN NON-ADOPTERS vs ADOPTERS ---\n")
rep_sub <- cs %>%
  filter(pre21_UnifiedRep_inclNE == 1 | pre21_Ideology > 0) %>%
  arrange(ever_preempt, adopt_yr, abb) %>%
  select(abb, ever_preempt, adopt_yr, pre21_UnifiedRep, pre21_Ideology,
         pre21_MassCultCon, pre21_MassEconCon, pre21_policy_social, pre21_policy_econ,
         res_gas_share_2019, ln_ngmpb_pc_2019, sh_mining_og_2019, PctUrban_2020,
         RegulatedPUC, gas_decoup_2019, irt_2020)
print(rep_sub, n = 30, width = 160)

write_csv(cs, file.path(out_dir, "hunt4_preemption_cross_section_discovery35.csv"))

# ==============================================================================
# PART 1B: BIVARIATE SCREENING (ALL 35 STATES AND WITHIN REPUBLICAN/CONSERVATIVE)
# ==============================================================================
cat("\n======================================================================\n")
cat("PART 1B: BIVARIATE PREDICTORS OF GAS PREEMPTION (ALL 35 & WITHIN-REP)\n")
cat("======================================================================\n")

cand_vars <- c(
  # Theory A: Material Incumbent / Energy Economy
  "res_gas_share_2019", "gascons_enduse_2019", "ln_ngmpb_pc_2019", "gasprod_pct_2019",
  "sh_mining_og_2019", "sh_utilities_2019", "gas_decoup_2019", "gas_decoup_any_2019",
  "RegulatedPUC", "Base_CoalGen_Share", "Base_MiningGDP_Share", "hdd_2019",
  # Theory B: Urban-Rural Threat / Defensive Vertical Federalism
  "PctUrban_2020", "ln_pop_2019", "nbr_max_irt2020", "nbr_mean_irt2020",
  "nbr_any_high_irt", "nbr_preempt_by2020",
  # Theory C: Partisan/Cultural Polarization & Symbolic Counter-Mobilization
  "pre21_Ideology", "Base_Ideology", "pre21_UnifiedRep", "pre21_UnifiedRep_inclNE",
  "pre21_MassCultCon", "pre21_MassEconCon", "pre21_Polarization", "pre21_PartyDistance",
  "pre21_PolicyLib", "pre21_policy_social", "pre21_policy_econ",
  "TW_MRP_Ideology", "irt_2020", "policy_count_binding_2020",
  "yrs_unified_rep_1120", "union_2019", "ln_gdp_pc_2019", "elec_price_res_2019"
)

theory_map <- c(
  res_gas_share_2019 = "A_Material", gascons_enduse_2019 = "A_Material",
  ln_ngmpb_pc_2019 = "A_Material", gasprod_pct_2019 = "A_Material",
  sh_mining_og_2019 = "A_Material", sh_utilities_2019 = "A_Material",
  gas_decoup_2019 = "A_Material", gas_decoup_any_2019 = "A_Material",
  RegulatedPUC = "A_Material", Base_CoalGen_Share = "A_Material",
  Base_MiningGDP_Share = "A_Material", hdd_2019 = "A_Material",
  PctUrban_2020 = "B_UrbanThreat", ln_pop_2019 = "B_UrbanThreat",
  nbr_max_irt2020 = "B_UrbanThreat", nbr_mean_irt2020 = "B_UrbanThreat",
  nbr_any_high_irt = "B_UrbanThreat", nbr_preempt_by2020 = "B_UrbanThreat",
  pre21_Ideology = "C_PartisanCult", Base_Ideology = "C_PartisanCult",
  pre21_UnifiedRep = "C_PartisanCult", pre21_UnifiedRep_inclNE = "C_PartisanCult",
  pre21_MassCultCon = "C_PartisanCult", pre21_MassEconCon = "C_PartisanCult",
  pre21_Polarization = "C_PartisanCult", pre21_PartyDistance = "C_PartisanCult",
  pre21_PolicyLib = "C_PartisanCult", pre21_policy_social = "C_PartisanCult",
  pre21_policy_econ = "C_PartisanCult", TW_MRP_Ideology = "C_PartisanCult",
  irt_2020 = "C_PartisanCult", policy_count_binding_2020 = "C_PartisanCult",
  yrs_unified_rep_1120 = "C_PartisanCult", union_2019 = "Control",
  ln_gdp_pc_2019 = "Control", elec_price_res_2019 = "Control"
)

run_biv <- function(dat, yvar, vars, label) {
  lapply(vars, function(v) {
    sub <- dat %>% filter(!is.na(.data[[v]]), !is.na(.data[[yvar]]))
    if (nrow(sub) < 6 || sd(sub[[v]]) == 0 || sd(sub[[yvar]]) == 0) return(NULL)
    x_z <- as.numeric(scale(sub[[v]]))
    y <- sub[[yvar]]
    fit <- lm(y ~ x_z)
    vc <- sandwich::vcovHC(fit, type = "HC3")
    ct <- lmtest::coeftest(fit, vcov. = vc)
    r <- cor(sub[[v]], y)
    auc_val <- if (length(unique(y)) == 2) as.numeric(pROC::auc(y, sub[[v]], quiet = TRUE)) else NA_real_
    mw_p <- if (length(unique(y)) == 2) suppressWarnings(wilcox.test(sub[[v]] ~ y)$p.value) else NA_real_
    tibble(
      sample = label,
      outcome = yvar,
      theory = unname(theory_map[v]),
      var = v,
      n = nrow(sub),
      mean_y1 = if (length(unique(y)) == 2) mean(sub[[v]][y == 1]) else NA_real_,
      mean_y0 = if (length(unique(y)) == 2) mean(sub[[v]][y == 0]) else NA_real_,
      beta_1sd = ct[2, 1],
      se_hc3 = ct[2, 2],
      p_hc3 = ct[2, 4],
      r = r,
      r2 = summary(fit)$r.squared,
      auc = auc_val,
      p_wilcox = mw_p
    )
  }) %>% bind_rows()
}

biv_all <- run_biv(cs, "ever_preempt", cand_vars, "All_35")
biv_rep <- run_biv(cs %>% filter(pre21_UnifiedRep_inclNE == 1), "ever_preempt", cand_vars, "UnifiedRep_inclNE_22")
biv_timing_adopters <- run_biv(cs %>% filter(ever_preempt == 1), "adopt_yr_num", cand_vars, "Adopters_Only_Timing")

cat("\n--- TOP BIVARIATE PREDICTORS: ALL 35 STATES (sorted by R2) ---\n")
print(biv_all %>% arrange(desc(r2)) %>% select(theory, var, n, beta_1sd, se_hc3, p_hc3, r, r2, auc), n = 40, width = 150)

cat("\n--- TOP BIVARIATE PREDICTORS: WITHIN UNIFIED REP + NE (sorted by R2) ---\n")
print(biv_rep %>% arrange(desc(r2)) %>% select(theory, var, n, beta_1sd, se_hc3, p_hc3, r, r2, auc, p_wilcox), n = 40, width = 150)

cat("\n--- TOP BIVARIATE PREDICTORS OF ADOPTION YEAR AMONG ADOPTERS (negative beta = EARLIER) ---\n")
print(biv_timing_adopters %>% arrange(desc(r2)) %>% select(theory, var, n, beta_1sd, se_hc3, p_hc3, r, r2), n = 40, width = 150)

write_csv(bind_rows(biv_all, biv_rep, biv_timing_adopters),
          file.path(out_dir, "hunt4_preemption_bivariate_discovery35.csv"))

# ==============================================================================
# PART 1C: FORMAL HORSE RACE MODELS (THEORIES A vs B vs C vs COMBINED)
# ==============================================================================
cat("\n======================================================================\n")
cat("PART 1C: FORMAL HORSE RACE (LPM + COX PH + LOOCV BRIER/AUC)\n")
cat("======================================================================\n")

# Standardize predictors on all 35 states for clean standardized effect sizes
cs_std <- cs %>%
  mutate(
    z_res_gas = as.numeric(scale(res_gas_share_2019)),
    z_ngmpb_pc = as.numeric(scale(ln_ngmpb_pc_2019)),
    z_mining = as.numeric(scale(sh_mining_og_2019)),
    z_decoup = as.numeric(scale(gas_decoup_2019)),
    z_urban = as.numeric(scale(PctUrban_2020)),
    z_ideo = as.numeric(scale(pre21_Ideology)),
    z_cult = as.numeric(scale(pre21_MassCultCon)),
    z_econ = as.numeric(scale(pre21_MassEconCon)),
    z_polar = as.numeric(scale(pre21_Polarization)),
    z_irt20 = as.numeric(scale(irt_2020)),
    z_pol_soc = as.numeric(scale(pre21_policy_social)),
    z_pol_econ = as.numeric(scale(pre21_policy_econ)),
    z_urban_x_ideo = z_urban * z_ideo
  )

# Helper for LOOCV Brier & AUC of LPM and Ridge/Logit
loocv_eval <- function(formula_obj, dat, yname = "ever_preempt") {
  n <- nrow(dat)
  preds <- numeric(n)
  for (i in seq_len(n)) {
    fit_i <- lm(formula_obj, data = dat[-i, ])
    preds[i] <- predict(fit_i, newdata = dat[i, ])
  }
  y <- dat[[yname]]
  brier <- mean((y - pmin(pmax(preds, 0), 1))^2)
  auc_cv <- as.numeric(pROC::auc(y, preds, quiet = TRUE))
  fit_full <- lm(formula_obj, data = dat)
  tibble(
    r2 = summary(fit_full)$r.squared,
    adj_r2 = summary(fit_full)$adj.r.squared,
    aic = AIC(fit_full),
    bic = BIC(fit_full),
    loocv_brier = brier,
    loocv_auc = auc_cv
  )
}

models_hr <- list(
  "A1_Material_Core"     = ever_preempt ~ z_res_gas + z_ngmpb_pc + z_mining + z_decoup + RegulatedPUC,
  "A2_Material_Parsim"   = ever_preempt ~ z_res_gas + z_mining + RegulatedPUC,
  "B1_Urban_Alone"       = ever_preempt ~ z_urban,
  "B2_Urban_x_Ideo"      = ever_preempt ~ z_urban + z_ideo + z_urban_x_ideo,
  "B3_Urban_Nbr"         = ever_preempt ~ z_urban + nbr_any_high_irt + nbr_preempt_by2020,
  "C1_Ideo_Alone"        = ever_preempt ~ z_ideo,
  "C2_UnifiedRep_inclNE" = ever_preempt ~ pre21_UnifiedRep_inclNE,
  "C3_Cult_vs_Econ"      = ever_preempt ~ z_cult + z_econ + z_polar,
  "C4_SocPol_vs_EconPol" = ever_preempt ~ z_pol_soc + z_pol_econ,
  "C5_IRT2020_Alone"     = ever_preempt ~ z_irt20,
  "C6_Partisan_Full"     = ever_preempt ~ z_ideo + pre21_UnifiedRep_inclNE + z_cult + z_econ + z_polar,
  "ABC_HorseRace_Ideo"   = ever_preempt ~ z_ideo + z_res_gas + z_mining + RegulatedPUC + z_urban + z_urban_x_ideo,
  "ABC_HorseRace_Rep"    = ever_preempt ~ pre21_UnifiedRep_inclNE + z_ideo + z_res_gas + z_mining + RegulatedPUC + z_urban,
  "ABC_HorseRace_Cult"   = ever_preempt ~ pre21_UnifiedRep_inclNE + z_cult + z_econ + z_res_gas + z_mining + z_urban
)

hr_summary <- lapply(names(models_hr), function(nm) {
  ev <- loocv_eval(models_hr[[nm]], cs_std)
  bind_cols(tibble(model = nm, n = nrow(cs_std)), ev)
}) %>% bind_rows()

cat("\n--- HORSE RACE MODEL COMPARISON (N = 35 Discovery States) ---\n")
print(hr_summary %>% arrange(loocv_brier), n = 20, width = 140)
write_csv(hr_summary, file.path(out_dir, "hunt4_preemption_horserace_fit.csv"))

cat("\n--- DETAILED COEFFICIENTS (HC3 SEs) FOR KEY HORSE RACE MODELS ---\n")
key_mods <- c("A1_Material_Core", "B2_Urban_x_Ideo", "C3_Cult_vs_Econ", "C4_SocPol_vs_EconPol",
              "ABC_HorseRace_Ideo", "ABC_HorseRace_Rep", "ABC_HorseRace_Cult")
coef_rows <- list()
for (nm in key_mods) {
  fit <- lm(models_hr[[nm]], data = cs_std)
  ct <- lmtest::coeftest(fit, vcov. = sandwich::vcovHC(fit, type = "HC3"))
  cat(sprintf("\n[%s] R2=%.3f, AdjR2=%.3f\n", nm, summary(fit)$r.squared, summary(fit)$adj.r.squared))
  print(round(ct, 4))
  coef_rows[[nm]] <- tibble(
    model = nm,
    term = rownames(ct),
    estimate = ct[, 1],
    se_hc3 = ct[, 2],
    t_stat = ct[, 3],
    p_hc3 = ct[, 4]
  )
}
write_csv(bind_rows(coef_rows), file.path(out_dir, "hunt4_preemption_horserace_coefs.csv"))

# Cox PH survival model for adoption timing (2020-2026) on Discovery 35
cat("\n--- COX PH TIMING MODELS (2020-2026, Discovery 35, event = gas preemption adoption) ---\n")
cox_A <- coxph(Surv(time_to_adopt, ever_preempt) ~ z_res_gas + z_mining + RegulatedPUC, data = cs_std)
cox_B <- coxph(Surv(time_to_adopt, ever_preempt) ~ z_urban + z_ideo + z_urban_x_ideo, data = cs_std)
cox_C <- coxph(Surv(time_to_adopt, ever_preempt) ~ z_ideo + z_cult + z_econ + z_polar, data = cs_std)
cox_ABC <- coxph(Surv(time_to_adopt, ever_preempt) ~ z_ideo + z_res_gas + z_mining + RegulatedPUC + z_urban, data = cs_std)

for (pair in list(list("Cox_A_Material", cox_A), list("Cox_B_UrbanIdeo", cox_B),
                  list("Cox_C_PartisanCult", cox_C), list("Cox_ABC_Combined", cox_ABC))) {
  cat(sprintf("\n[%s] Concordance=%.3f, LogLik=%.2f, AIC=%.2f\n",
              pair[[1]], summary(pair[[2]])$concordance[1], pair[[2]]$loglik[2], AIC(pair[[2]])))
  print(round(summary(pair[[2]])$coefficients, 4))
}

# Also test within-UnifiedRep Cox PH and OLS horse race
cs_rep <- cs_std %>% filter(pre21_UnifiedRep_inclNE == 1)
cat(sprintf("\n--- WITHIN UNIFIED REP + NE (N = %d; %d adopters, %d non-adopters) ---\n",
            nrow(cs_rep), sum(cs_rep$ever_preempt), sum(1 - cs_rep$ever_preempt)))
fit_rep_abc <- lm(ever_preempt ~ z_ideo + z_res_gas + z_mining + z_urban + RegulatedPUC, data = cs_rep)
cat("[Within-Rep LPM: ABC]\n")
print(round(lmtest::coeftest(fit_rep_abc, vcov. = sandwich::vcovHC(fit_rep_abc, type = "HC3")), 4))

cox_rep_abc <- coxph(Surv(time_to_adopt, ever_preempt) ~ z_ideo + z_res_gas + z_mining + z_urban + RegulatedPUC, data = cs_rep)
cat("[Within-Rep Cox PH: ABC]\n")
print(round(summary(cox_rep_abc)$coefficients, 4))

# ==============================================================================
# PART 1D: THEORY D — DIFFUSION VELOCITY ACROSS ALL 25 POLICIES (1998-2026)
# ==============================================================================
cat("\n======================================================================\n")
cat("PART 1D: DIFFUSION VELOCITY COMPARISON ACROSS ALL 25 POLICIES (DISC 35)\n")
cat("======================================================================\n")

# Define clean binary adoption indicators for all 25 policies + major thresholds
pol_defs <- list(
  "Gas Preemption (Audited)"          = function(d) as.integer(d$gas_preemption_audited == 1),
  "Gas Preemption (incl WA I-2066)"   = function(d) as.integer(d$gas_preemption_incl_wa_i2066 == 1),
  "RPS Any (Voluntary or Binding)"    = function(d) as.integer(d$w4_rps_audited >= 1),
  "RPS Binding (>=2)"                 = function(d) as.integer(d$w4_rps_audited >= 2),
  "RPS 100% Clean/CES (==3)"          = function(d) as.integer(d$w4_rps_audited == 3),
  "GHG Cap-and-Trade (Effective)"     = function(d) as.integer(d$environment_ghg_cap_audited == 1),
  "GHG Cap-and-Trade (Enactment)"     = function(d) as.integer(d$environment_ghg_cap_audited_enactment == 1),
  "GHG Power Plant Standards"         = function(d) as.integer(d$ghg_standards_audited == 1),
  "GHG Targets (Any >=1)"             = function(d) as.integer(d$w_ghg_targets_audited >= 1),
  "GHG Targets (Statutory ==2)"       = function(d) as.integer(d$w_ghg_targets_audited == 2),
  "EERS Any (>=1)"                    = function(d) as.integer(d$w_ee_21 >= 1),
  "EERS Binding (==2)"                = function(d) as.integer(d$w_ee_21 == 2),
  "Electric Decoupling (Any >=1)"     = function(d) as.integer(d$w4_electric_decoupling_21 >= 1),
  "Electric Decoupling (Full ==3)"    = function(d) as.integer(d$w4_electric_decoupling_21 == 3),
  "Gas Decoupling (Any >=1)"          = function(d) as.integer(d$w4_gas_decoupling_21 >= 1),
  "Community Solar"                   = function(d) as.integer(d$community_solar == 1),
  "Net Metering (Any Adopted)"        = function(d) as.integer(d$netmeter_yearadopted_21 == 1),
  "Net Billing Shift (NEM Retrench)"  = function(d) as.integer(d$net_billing_shifted == 1),
  "PACE Financing"                    = function(d) as.integer(d$pace_21 == 1),
  "Solar Tax Credit (Any >=1)"        = function(d) as.integer(d$w_Environment_Solar_TaxCredit_21 >= 1),
  "MGPO Green Power Option (>=1)"     = function(d) as.integer(d$w_mgpo_21 >= 1),
  "CA Clean Cars (Sec 177)"           = function(d) as.integer(!is.na(d$environment_CA_car_emissions_standards_21) & d$environment_CA_car_emissions_standards_21 == 1),
  "ACC2 ZEV Mandate"                  = function(d) as.integer(d$acc2_zev_mandate == 1),
  "ACC2 Full 2035"                    = function(d) as.integer(d$acc2_full_2035 == 1),
  "Complete Streets (Any >=1)"        = function(d) as.integer(d$w_complete_streets_21 >= 1),
  "Public Building Standards"         = function(d) as.integer(!is.na(d$public_building_standards_audited) & d$public_building_standards_audited == 1),
  "Climate Action Plan (State-Init)"  = function(d) as.integer(d$climate_action_plan_state_initiated == 1),
  "Climate Action Plan (incl CPRG)"   = function(d) as.integer(d$climate_action_plan_incl_cprg == 1),
  "Public Benefit Funds"              = function(d) as.integer(d$environment_publicbenefit_funds_21 == 1),
  "Fuel Gen Disclosure"               = function(d) as.integer(d$fgd_21 == 1),
  "GHG Reporting/Registry (>=1)"      = function(d) as.integer(d$w_gg_rr_21 >= 1),
  "State NEPA (>=1)"                  = function(d) as.integer(d$w_environment_state_nepas_21 >= 1)
)

ideo_map <- cs %>% select(abb, pre21_Ideology, Base_Ideology)

diff_rows <- lapply(names(pol_defs), function(pname) {
  d_pol <- df %>%
    mutate(active = pol_defs[[pname]](.)) %>%
    arrange(abb, year)
  
  st_adopt <- d_pol %>%
    group_by(abb) %>%
    summarise(
      active_1998 = active[year == 1998],
      ever_active = as.integer(any(active == 1, na.rm = TRUE)),
      first_yr = ifelse(any(active == 1, na.rm = TRUE), min(year[active == 1], na.rm = TRUE), NA_real_),
      active_2026 = active[year == max(year)],
      .groups = "drop"
    ) %>%
    left_join(ideo_map, by = "abb")
  
  n_1998 <- sum(st_adopt$active_1998 == 1, na.rm = TRUE)
  n_ever <- sum(st_adopt$ever_active == 1, na.rm = TRUE)
  post98 <- st_adopt %>% filter(ever_active == 1, first_yr > 1998)
  n_post98 <- nrow(post98)
  
  if (n_post98 >= 2) {
    yrs_sorted <- sort(post98$first_yr)
    yr_first <- yrs_sorted[1]
    yr_p25 <- quantile(yrs_sorted, 0.25, type = 1)
    yr_p50 <- quantile(yrs_sorted, 0.50, type = 1)
    yr_p75 <- quantile(yrs_sorted, 0.75, type = 1)
    yr_last <- max(yrs_sorted)
    
    # Peak 1-year and 2-year burst among post-1998 adopters
    yr_counts <- table(factor(yrs_sorted, levels = 1999:2026))
    peak_1yr <- max(yr_counts)
    peak_1yr_year <- as.numeric(names(yr_counts)[which.max(yr_counts)])
    yr_c_vec <- as.numeric(yr_counts)
    roll2 <- yr_c_vec[-length(yr_c_vec)] + yr_c_vec[-1]
    peak_2yr <- max(roll2)
    peak_2yr_start <- (1999:2025)[which.max(roll2)]
    
    t_first_to_50 <- as.numeric(yr_p50 - yr_first)
    iqr_yrs <- as.numeric(yr_p75 - yr_p25)
    # Velocity: post-98 adopters per year between first_yr and yr_p75 (or span+1)
    span_50 <- max(1, t_first_to_50 + 1)
    vel_to_50 <- (0.5 * n_post98) / span_50
    pct_in_peak1 <- round(100 * peak_1yr / n_post98, 1)
    pct_in_peak2 <- round(100 * peak_2yr / n_post98, 1)
  } else {
    yr_first <- ifelse(n_post98 == 1, post98$first_yr[1], NA_real_)
    yr_p50 <- NA_real_; yr_last <- NA_real_
    peak_1yr <- n_post98; peak_1yr_year <- yr_first
    peak_2yr <- n_post98; peak_2yr_start <- yr_first
    t_first_to_50 <- NA_real_; iqr_yrs <- NA_real_; vel_to_50 <- NA_real_
    pct_in_peak1 <- NA_real_; pct_in_peak2 <- NA_real_
  }
  
  # Partisan sorting of eventual adopters
  ideo_diff <- if (n_ever > 0 && n_ever < 35) {
    mean(st_adopt$pre21_Ideology[st_adopt$ever_active == 1]) - mean(st_adopt$pre21_Ideology[st_adopt$ever_active == 0])
  } else NA_real_
  auc_ideo <- if (n_ever > 0 && n_ever < 35) {
    as.numeric(pROC::auc(st_adopt$ever_active, st_adopt$pre21_Ideology, quiet = TRUE))
  } else NA_real_
  
  tibble(
    policy = pname,
    n_1998 = n_1998,
    n_ever = n_ever,
    n_post98 = n_post98,
    first_post98_yr = yr_first,
    median_post98_yr = as.numeric(yr_p50),
    t_1st_to_50pct_yrs = t_first_to_50,
    iqr_yrs_25_75 = iqr_yrs,
    peak_1yr_n = as.integer(peak_1yr),
    peak_1yr_yr = peak_1yr_year,
    pct_in_peak1 = pct_in_peak1,
    peak_2yr_n = as.integer(peak_2yr),
    peak_2yr_start = peak_2yr_start,
    pct_in_peak2 = pct_in_peak2,
    ideo_diff_adopt_vs_non = round(ideo_diff, 3),
    auc_pre21_ideo = round(auc_ideo, 3)
  )
}) %>% bind_rows()

cat("\n--- DIFFUSION VELOCITY TABLE (sorted by peak_2yr_n desc, then t_1st_to_50pct_yrs) ---\n")
print(diff_rows %>% arrange(desc(peak_2yr_n), t_1st_to_50pct_yrs), n = 40, width = 180)
write_csv(diff_rows, file.path(out_dir, "hunt4_diffusion_velocity_all25_discovery35.csv"))

cat("\nDONE hunt4_02_preemption_and_diffusion.R\n")
