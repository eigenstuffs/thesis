#!/usr/bin/env Rscript
# hunt4_04_preemption_and_carrots_deep.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery")
# Deep mechanism tests for Territory 1 (Gas Preemption) & Territory 2 (Carrots vs Sticks)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(sandwich)
  library(lmtest)
  library(pROC)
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

cs <- read_csv(file.path(out_dir, "hunt4_preemption_cross_section_discovery35.csv"), show_col_types = FALSE)

# Add SEDS electricity vs natural gas price ratio (spark spread / residential price ratio) in 2019
seds19 <- df %>%
  filter(year == 2019) %>%
  transmute(
    abb,
    seds_ESRCD_19 = seds_ESRCD, # $/MMBtu residential electricity
    seds_NGRCD_19 = seds_NGRCD, # $/MMBtu residential natural gas
    elec_to_gas_price_19 = seds_ESRCD / seds_NGRCD,
    seds_ESICD_19 = seds_ESICD,
    elec_price_res_nom_19 = electricityprice_res_nominal,
    elec_price_ind_nom_19 = electricityprice_ind_nominal,
    res_ind_ratio_19 = res_ind_price_ratio,
    coalgen_pct_19 = coalgen_pct,
    gasgen_pct_19 = gasgen_pct,
    wind_solar_19 = wind_plus_solar_pct,
    co2_tot_pc_19 = co2totaleia_percapita_mt
  )

cs <- cs %>% left_join(seds19, by = "abb")

# ==============================================================================
# 1. SOLVE THE 4 REPUBLICAN NON-ADOPTERS + MAINE + ELECTRICITY PRICE MYSTERY
# ==============================================================================
cat("======================================================================\n")
cat("1. INSPECTING THE 4 REP NON-ADOPTERS (AK, PA, SC, WI) & MAINE (2025)\n")
cat("======================================================================\n")

rep22 <- cs %>%
  filter(pre21_UnifiedRep_inclNE == 1) %>%
  arrange(ever_preempt, desc(elec_price_res_2019)) %>%
  select(abb, ever_preempt, adopt_yr, elec_price_res_2019, seds_ESRCD_19, seds_NGRCD_19,
         elec_to_gas_price_19, pre21_Ideology, TW_MRP_Ideology, pre21_MassEconCon,
         pre21_MassCultCon, Base_CoalGen_Share, coalgen_pct_19, res_gas_share_2019,
         sh_mining_og_2019, irt_2020, EverDeregulated)

cat("--- ALL 22 UNIFIED-REP (+NE) STATES ORDERED BY PREEMPT & 2019 RES ELEC PRICE ---\n")
print(rep22, n = 25, width = 180)

cat("\n--- SUMMARY OF ELEC PRICE & SPARK SPREAD WITHIN REP-22 ---\n")
print(rep22 %>% group_by(ever_preempt) %>%
        summarise(
          n = n(),
          min_ep = min(elec_price_res_2019), max_ep = max(elec_price_res_2019), mean_ep = mean(elec_price_res_2019),
          mean_ng_p = mean(seds_NGRCD_19), mean_ep_ng_ratio = mean(elec_to_gas_price_19),
          mean_ideo = mean(pre21_Ideology), mean_tw_mrp = mean(TW_MRP_Ideology),
          mean_coal = mean(coalgen_pct_19),
          .groups = "drop"
        ))

cat("\n--- INSPECT MAINE (ME) FULL PROFILE & POLICY CHANGES 2019-2026 ---\n")
me_df <- df %>%
  filter(abb == "ME", year >= 2019) %>%
  select(abb, year, gas_preemption_audited, irt_audited_2026, policy_count_binding,
         w4_rps_audited, acc2_zev_mandate, netmeter_retail_vs_netbilling,
         pre21_Ideology, pre21_UnifiedDem, electricityprice_res_real2024, res_gas_share)
print(me_df, n = 10, width = 150)

# Test spark spread / elec price vs ideology within Rep-22 and across All-35
cat("\n--- TESTING ELEC PRICE / SPARK SPREAD CONTROLLING FOR IDEOLOGY & COAL ---\n")
cs_z <- cs %>%
  mutate(
    z_ideo = as.numeric(scale(pre21_Ideology)),
    z_tw = as.numeric(scale(TW_MRP_Ideology)),
    z_econ = as.numeric(scale(pre21_MassEconCon)),
    z_cult = as.numeric(scale(pre21_MassCultCon)),
    z_ep = as.numeric(scale(elec_price_res_2019)),
    z_ngp = as.numeric(scale(seds_NGRCD_19)),
    z_e2g = as.numeric(scale(elec_to_gas_price_19)),
    z_coal = as.numeric(scale(Base_CoalGen_Share)),
    z_res_gas = as.numeric(scale(res_gas_share_2019)),
    z_ngmpb_pc = as.numeric(scale(ln_ngmpb_pc_2019)),
    z_mining = as.numeric(scale(sh_mining_og_2019)),
    z_decoup = as.numeric(scale(gas_decoup_2019)),
    z_urban = as.numeric(scale(PctUrban_2020)),
    z_urban_x_ideo = z_urban * z_ideo,
    z_pol_soc = as.numeric(scale(pre21_policy_social)),
    z_pol_econ = as.numeric(scale(pre21_policy_econ)),
    z_polar = as.numeric(scale(pre21_Polarization))
  )

f_ep_all <- lm(ever_preempt ~ z_ideo + z_ep + z_e2g + z_coal, data = cs_z)
cat("[All 35: Ideo + ElecPrice + Elec/Gas Ratio + Coal]\n")
print(round(coeftest(f_ep_all, vcov. = vcovHC(f_ep_all, type = "HC3")), 4))

f_ep_rep <- lm(ever_preempt ~ z_ideo + z_ep + z_e2g + z_coal, data = cs_z %>% filter(pre21_UnifiedRep_inclNE == 1))
cat("[Rep-22: Ideo + ElecPrice + Elec/Gas Ratio + Coal]\n")
print(round(coeftest(f_ep_rep, vcov. = vcovHC(f_ep_rep, type = "HC3")), 4))

# ==============================================================================
# 2. FORMAL NESTED F-TESTS, FIRTH-STYLE PENALIZED LOGIT & SENSITIVITY (DROP ME)
# ==============================================================================
cat("\n======================================================================\n")
cat("2. NESTED F-TESTS, CORRELATIONS, PENALIZED LOGIT & LEAVE-ME-OUT CHECK\n")
cat("======================================================================\n")

# Correlation matrix among core predictors
cor_vars <- c("pre21_Ideology", "TW_MRP_Ideology", "pre21_MassEconCon", "pre21_MassCultCon",
              "pre21_policy_econ", "pre21_policy_social", "pre21_Polarization",
              "res_gas_share_2019", "ln_ngmpb_pc_2019", "sh_mining_og_2019", "RegulatedPUC",
              "PctUrban_2020", "elec_price_res_2019", "ever_preempt")
cmat <- round(cor(cs[, cor_vars], use = "pairwise.complete.obs"), 3)
cat("--- CORRELATION MATRIX (Discovery 35) ---\n")
print(cmat)

# Nested F-tests:
# Test 1: Does Theory A (Material: 5 vars) add anything on top of Theory C (z_ideo)?
m_C <- lm(ever_preempt ~ z_ideo, data = cs_z)
m_CA <- lm(ever_preempt ~ z_ideo + z_res_gas + z_ngmpb_pc + z_mining + z_decoup + RegulatedPUC, data = cs_z)
m_A <- lm(ever_preempt ~ z_res_gas + z_ngmpb_pc + z_mining + z_decoup + RegulatedPUC, data = cs_z)
cat("\n--- NESTED F-TEST 1a: Adding Theory A (5 Material vars) to Theory C (Ideology) ---\n")
print(anova(m_C, m_CA))
cat("\n--- NESTED F-TEST 1b: Adding Theory C (1 Ideology var) to Theory A (5 Material vars) ---\n")
print(anova(m_A, m_CA))

# Test 2: Does Theory B (Urban + Urban x Ideo) add anything on top of Theory C (Ideology)?
m_CB <- lm(ever_preempt ~ z_ideo + z_urban + z_urban_x_ideo, data = cs_z)
m_B <- lm(ever_preempt ~ z_urban, data = cs_z)
cat("\n--- NESTED F-TEST 2a: Adding Theory B (Urban + Urban x Ideo) to Theory C (Ideology) ---\n")
print(anova(m_C, m_CB))

# Test 3: Cultural vs Economic Conservatism nested tests
m_econ <- lm(ever_preempt ~ z_econ, data = cs_z)
m_cult <- lm(ever_preempt ~ z_cult, data = cs_z)
m_ec <- lm(ever_preempt ~ z_econ + z_cult, data = cs_z)
cat("\n--- NESTED F-TEST 3a: Adding Cultural Cons to Economic Cons ---\n")
print(anova(m_econ, m_ec))
cat("\n--- NESTED F-TEST 3b: Adding Economic Cons to Cultural Cons ---\n")
print(anova(m_cult, m_ec))

# Exact Firth / Jeffreys-penalized Logistic Regression (Newton-Raphson implementation)
firth_logit <- function(formula_obj, data, maxit = 100, tol = 1e-8) {
  mf <- model.frame(formula_obj, data = data)
  y <- model.response(mf)
  X <- model.matrix(formula_obj, data = mf)
  n <- nrow(X); p <- ncol(X)
  beta <- rep(0, p)
  for (it in 1:maxit) {
    eta <- as.vector(X %*% beta)
    pi_v <- 1 / (1 + exp(-eta))
    w <- pmax(pi_v * (1 - pi_v), 1e-10)
    W <- diag(w, n)
    I_mat <- t(X) %*% W %*% X
    I_inv <- solve(I_mat)
    H_diag <- rowSums((X %*% I_inv) * X) * w
    # Firth modified score: U* = X'(y - pi + h*(0.5 - pi))
    U_star <- as.vector(t(X) %*% (y - pi_v + H_diag * (0.5 - pi_v)))
    step <- as.vector(I_inv %*% U_star)
    # Step halving if huge
    if (max(abs(step)) > 5) step <- step * (5 / max(abs(step)))
    beta_new <- beta + step
    if (max(abs(beta_new - beta)) < tol) {
      beta <- beta_new
      break
    }
    beta <- beta_new
  }
  eta <- as.vector(X %*% beta)
  pi_v <- 1 / (1 + exp(-eta))
  w <- pmax(pi_v * (1 - pi_v), 1e-10)
  I_mat <- t(X) %*% diag(w, n) %*% X
  se <- sqrt(diag(solve(I_mat)))
  z <- beta / se
  pval <- 2 * pnorm(-abs(z))
  ll <- sum(y * log(pmax(pi_v, 1e-15)) + (1 - y) * log(pmax(1 - pi_v, 1e-15)))
  pen_ll <- ll + 0.5 * as.numeric(determinant(I_mat, logarithm = TRUE)$modulus)
  tibble(term = colnames(X), estimate = beta, se = se, z = z, p_val = pval, pen_ll = pen_ll)
}

cat("\n--- FIRTH (JEFFREYS-PENALIZED) LOGIT HORSE RACE (N = 35 Discovery States) ---\n")
fl_A <- firth_logit(ever_preempt ~ z_res_gas + z_ngmpb_pc + z_mining + z_decoup + RegulatedPUC, cs_z)
fl_B <- firth_logit(ever_preempt ~ z_urban + z_ideo + z_urban_x_ideo, cs_z)
fl_C_ec <- firth_logit(ever_preempt ~ z_cult + z_econ + z_polar, cs_z)
fl_ABC <- firth_logit(ever_preempt ~ z_ideo + z_res_gas + z_mining + RegulatedPUC + z_urban, cs_z)
fl_ABC_noME <- firth_logit(ever_preempt ~ z_ideo + z_res_gas + z_mining + RegulatedPUC + z_urban, cs_z %>% filter(abb != "ME"))

for (pair in list(list("Firth_A_Material", fl_A), list("Firth_B_UrbanIdeo", fl_B),
                  list("Firth_C_CultEcon", fl_C_ec), list("Firth_ABC_All35", fl_ABC),
                  list("Firth_ABC_DropME_N34", fl_ABC_noME))) {
  cat(sprintf("\n[%s]\n", pair[[1]]))
  print(pair[[2]] %>% mutate(across(where(is.numeric), ~ round(.x, 4))))
}

# Leave-ME-out sensitivity for LPM horse race & C3_Cult_vs_Econ
cat("\n--- LEAVE-MAINE-OUT (N = 34) LPM SENSITIVITY ---\n")
cs_noME <- cs_z %>% filter(abb != "ME")
for (pair in list(
  list("NoME_Ideo_Alone", lm(ever_preempt ~ z_ideo, data = cs_noME)),
  list("NoME_UnifiedRep", lm(ever_preempt ~ pre21_UnifiedRep_inclNE, data = cs_noME)),
  list("NoME_Cult_vs_Econ", lm(ever_preempt ~ z_cult + z_econ + z_polar, data = cs_noME)),
  list("NoME_ABC_Ideo", lm(ever_preempt ~ z_ideo + z_res_gas + z_mining + RegulatedPUC + z_urban + z_urban_x_ideo, data = cs_noME))
)) {
  cat(sprintf("\n[%s] R2 = %.3f, AdjR2 = %.3f\n", pair[[1]], summary(pair[[2]])$r.squared, summary(pair[[2]])$adj.r.squared))
  print(round(coeftest(pair[[2]], vcov. = vcovHC(pair[[2]], type = "HC3")), 4))
}

# ==============================================================================
# 3. FORMAL DIFFUSION VELOCITY COMPARISON (MODULAR vs BESPOKE MANDATES)
# ==============================================================================
cat("\n======================================================================\n")
cat("3. FORMAL DIFFUSION VELOCITY COMPARISON: PREEMPTION / MODULAR vs BESPOKE\n")
cat("======================================================================\n")

diff_df <- read_csv(file.path(out_dir, "hunt4_diffusion_velocity_all25_discovery35.csv"), show_col_types = FALSE)

# Classify distinct primary policies (no double-counting nested variants of the same policy!)
primary_diff <- diff_df %>%
  filter(policy %in% c(
    "Gas Preemption (Audited)",
    # Bespoke state-specific statutory/PUC binding climate mandates
    "RPS Binding (>=2)", "RPS 100% Clean/CES (==3)", "EERS Binding (==2)",
    "GHG Power Plant Standards", "Electric Decoupling (Full ==3)",
    "Gas Decoupling (Any >=1)", "Community Solar", "Net Metering (Any Adopted)",
    "Public Benefit Funds", "Solar Tax Credit (Any >=1)",
    # Modular / copy-paste / interstate compact / model-bill / planning policies
    "ACC2 ZEV Mandate", "CA Clean Cars (Sec 177)", "GHG Cap-and-Trade (Enactment)",
    "GHG Reporting/Registry (>=1)", "PACE Financing",
    "Climate Action Plan (State-Init)", "Public Building Standards", "Complete Streets (Any >=1)"
  )) %>%
  mutate(
    diff_class = case_when(
      policy == "Gas Preemption (Audited)" ~ "1_Preemptive_ModelBill",
      policy %in% c("ACC2 ZEV Mandate", "CA Clean Cars (Sec 177)", "GHG Cap-and-Trade (Enactment)",
                    "GHG Reporting/Registry (>=1)", "PACE Financing") ~ "2_ProClimate_Modular_Template",
      policy %in% c("RPS Binding (>=2)", "RPS 100% Clean/CES (==3)", "EERS Binding (==2)",
                    "GHG Power Plant Standards", "Electric Decoupling (Full ==3)",
                    "Gas Decoupling (Any >=1)", "Community Solar", "Net Metering (Any Adopted)",
                    "Public Benefit Funds", "Solar Tax Credit (Any >=1)") ~ "3_ProClimate_Bespoke_Regulatory",
      TRUE ~ "4_ProClimate_Planning_Other"
    )
  )

cat("--- DIFFUSION VELOCITY BY POLICY ARCHITECTURE CLASS ---\n")
class_sum <- primary_diff %>%
  group_by(diff_class) %>%
  summarise(
    n_policies = n(),
    mean_n_post98 = round(mean(n_post98, na.rm = TRUE), 1),
    med_t_to_50pct = median(t_1st_to_50pct_yrs, na.rm = TRUE),
    mean_t_to_50pct = round(mean(t_1st_to_50pct_yrs, na.rm = TRUE), 2),
    med_iqr_yrs = median(iqr_yrs_25_75, na.rm = TRUE),
    mean_pct_peak1 = round(mean(pct_in_peak1, na.rm = TRUE), 1),
    mean_pct_peak2 = round(mean(pct_in_peak2, na.rm = TRUE), 1),
    max_peak1_states = max(peak_1yr_n, na.rm = TRUE),
    mean_auc_ideo = round(mean(auc_pre21_ideo, na.rm = TRUE), 3),
    .groups = "drop"
  )
print(class_sum, width = 160)

# Exact Mann-Whitney test: Modular/Model-Bill (Classes 1+2) vs Bespoke Regulatory (Class 3)
mod_set <- primary_diff %>% filter(diff_class %in% c("1_Preemptive_ModelBill", "2_ProClimate_Modular_Template"))
besp_set <- primary_diff %>% filter(diff_class == "3_ProClimate_Bespoke_Regulatory")
cat(sprintf("\nMann-Whitney test (Modular/Template [n=%d] vs Bespoke Regulatory [n=%d]):\n", nrow(mod_set), nrow(besp_set)))
cat(sprintf("  t_1st_to_50pct_yrs: med %.1f vs %.1f yrs, Wilcox p = %.4f\n",
            median(mod_set$t_1st_to_50pct_yrs), median(besp_set$t_1st_to_50pct_yrs),
            suppressWarnings(wilcox.test(mod_set$t_1st_to_50pct_yrs, besp_set$t_1st_to_50pct_yrs)$p.value)))
cat(sprintf("  pct_in_peak1: mean %.1f%% vs %.1f%%, Wilcox p = %.4f\n",
            mean(mod_set$pct_in_peak1), mean(besp_set$pct_in_peak1),
            suppressWarnings(wilcox.test(mod_set$pct_in_peak1, besp_set$pct_in_peak1)$p.value)))
cat(sprintf("  pct_in_peak2: mean %.1f%% vs %.1f%%, Wilcox p = %.4f\n",
            mean(mod_set$pct_in_peak2), mean(besp_set$pct_in_peak2),
            suppressWarnings(wilcox.test(mod_set$pct_in_peak2, besp_set$pct_in_peak2)$p.value)))

# Also exact comparison of Gas Preemption vs the 7 major pro-climate binding mandates
major_pro <- primary_diff %>%
  filter(policy %in% c("RPS Binding (>=2)", "RPS 100% Clean/CES (==3)", "EERS Binding (==2)",
                       "GHG Cap-and-Trade (Enactment)", "CA Clean Cars (Sec 177)",
                       "Net Metering (Any Adopted)", "Community Solar"))
cat("\n--- GAS PREEMPTION vs 7 MAJOR PRO-CLIMATE MANDATES ---\n")
print(primary_diff %>%
        filter(policy %in% c("Gas Preemption (Audited)", major_pro$policy)) %>%
        select(policy, n_post98, first_post98_yr, median_post98_yr, t_1st_to_50pct_yrs,
               peak_1yr_n, pct_in_peak1, peak_2yr_n, pct_in_peak2, auc_pre21_ideo),
      width = 160)

write_csv(primary_diff, file.path(out_dir, "hunt4_diffusion_velocity_classified.csv"))

# ==============================================================================
# 4. TERRITORY 2 DEEP CHECK: CARROTS VS STICKS (LEGACY CAP DATES & WYOMING RANKS)
# ==============================================================================
cat("\n======================================================================\n")
cat("4. CARROTS VS STICKS: LEGACY CAP YEARS, BINOMIAL TESTS & WYOMING RANKS\n")
cat("======================================================================\n")

# When did the 7 gas-preempting states with state-initiated CAPs adopt their CAP?
cap_dates <- df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  summarise(
    cap_first_yr = ifelse(any(climate_action_plan_state_initiated == 1), min(year[climate_action_plan_state_initiated == 1]), NA_real_),
    cap_state_24 = climate_action_plan_state_initiated[year == 2024],
    cap_cprg_24  = climate_action_plan_incl_cprg[year == 2024],
    ever_preempt = as.integer(any(gas_preemption_audited == 1)),
    preempt_yr   = ifelse(any(gas_preemption_audited == 1), min(year[gas_preemption_audited == 1]), NA_real_),
    .groups = "drop"
  )

cat("--- THE 7 GAS-PREEMPTING STATES WITH PRE-EXISTING STATE-INITIATED CAPs ---\n")
print(cap_dates %>% filter(ever_preempt == 1, cap_state_24 == 1) %>% arrange(cap_first_yr))

# Exact binomial test: Among non-CAP gas-preempting states (n=12), 11 took CPRG
bt1 <- binom.test(11, 12, p = 0.5)
bt2 <- binom.test(12, 13, p = 0.5)
cat(sprintf("\nExact binomial test (CPRG uptake among gas-preempting non-CAP states): 11/12 = %.1f%%, p = %.5f\n",
            100 * 11 / 12, bt1$p.value))
cat(sprintf("Exact binomial test (CPRG uptake among ALL non-CAP states): 12/13 = %.1f%%, p = %.5f\n",
            100 * 12 / 13, bt2$p.value))

# Wyoming's exact rank across all 35 Discovery states
cprg_df <- read_csv(file.path(out_dir, "hunt4_carrots_vs_sticks_states_discovery35.csv"), show_col_types = FALSE)
wy_ranks <- lapply(c("pre21_MassEconCon", "co2_tot_pc_24", "sh_mining_19", "pop_24",
                     "pre21_Ideology", "pre21_MassCultCon", "gdp_pc_24", "irt_2020"), function(v) {
  vals <- cprg_df[[v]]
  wy_v <- cprg_df[[v]][cprg_df$abb == "WY"]
  rk_desc <- rank(-vals, ties.method = "min")[cprg_df$abb == "WY"]
  tibble(var = v, wy_val = round(wy_v, 3), rank_of_35_highest = rk_desc,
         disc35_median = round(median(vals, na.rm = TRUE), 3))
}) %>% bind_rows()
cat("\n--- WYOMING (SOLE CPRG REFUSER IN DISCOVERY 35): EXACT RANKS OUT OF 35 ---\n")
print(wy_ranks)

cat("\nDONE hunt4_04_preemption_and_carrots_deep.R\n")
