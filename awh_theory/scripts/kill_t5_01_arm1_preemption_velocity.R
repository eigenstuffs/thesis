#!/usr/bin/env Rscript
# kill_t5_01_arm1_preemption_velocity.R
# Hostile Reviewer 2 Kill-Test for Candidate Theory 5, Arm 1:
#   - Strict Out-of-Sample (OOS) prediction from Discovery 35 -> Holdout 15
#   - Full 4-Theory Horse Race (LPM, Firth Logit, Cox PH) on Discovery 35, Holdout 15, Full 50
#   - Sensitivities: WA I-2066, Drop ME & NH, 50-state LOSO, 4-region LORO, 1000-perm RI, sensemakr
#   - Hostile Audit of Modularity Taxonomy (Objective Coding, Right-Censoring Adjustment, LOPO)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(pROC)
  library(sandwich)
  library(lmtest)
  library(survival)
  library(sensemakr)
})

panel_path <- "awh_theory/data/theory_panel_1998_2026.rds"
out_dir <- "awh_theory/outputs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

df_all <- readRDS(panel_path) %>%
  filter(split != "dc_special")

stopifnot(n_distinct(df_all$abb) == 50, nrow(df_all) == 50 * 29)

cat("Workspace:", getwd(), "\n")
cat("Total states:", n_distinct(df_all$abb),
    "| Discovery:", n_distinct(df_all$abb[df_all$split == "discovery"]),
    "| Holdout:", n_distinct(df_all$abb[df_all$split == "holdout"]), "\n\n")

# Full 50-state Census contiguous adjacency list
adj_50 <- list(
  AL = c("FL","GA","MS","TN"),
  AK = character(0),
  AZ = c("CA","CO","NM","NV","UT"),
  AR = c("LA","MO","MS","OK","TN","TX"),
  CA = c("AZ","NV","OR"),
  CO = c("AZ","KS","NE","NM","OK","UT","WY"),
  CT = c("MA","NY","RI"),
  DE = c("MD","NJ","PA"),
  FL = c("AL","GA"),
  GA = c("AL","FL","NC","SC","TN"),
  HI = character(0),
  ID = c("MT","NV","OR","UT","WA","WY"),
  IL = c("IA","IN","KY","MO","WI"),
  IN = c("IL","KY","MI","OH"),
  IA = c("IL","MN","MO","NE","SD","WI"),
  KS = c("CO","MO","NE","OK"),
  KY = c("IL","IN","MO","OH","TN","VA","WV"),
  LA = c("AR","MS","TX"),
  ME = c("NH"),
  MD = c("DE","PA","VA","WV"),
  MA = c("CT","NH","NY","RI","VT"),
  MI = c("IN","OH","WI"),
  MN = c("IA","ND","SD","WI"),
  MS = c("AL","AR","LA","TN"),
  MO = c("AR","IA","IL","KS","KY","NE","OK","TN"),
  MT = c("ID","ND","SD","WY"),
  NE = c("CO","IA","KS","MO","SD","WY"),
  NV = c("AZ","CA","ID","OR","UT"),
  NH = c("MA","ME","VT"),
  NJ = c("DE","NY","PA"),
  NM = c("AZ","CO","OK","TX","UT"),
  NY = c("CT","MA","NJ","PA","VT"),
  NC = c("GA","SC","TN","VA"),
  ND = c("MN","MT","SD"),
  OH = c("IN","KY","MI","PA","WV"),
  OK = c("AR","CO","KS","MO","NM","TX"),
  OR = c("CA","ID","NV","WA"),
  PA = c("DE","MD","NJ","NY","OH","WV"),
  RI = c("CT","MA"),
  SC = c("GA","NC"),
  SD = c("IA","MN","MT","ND","NE","WY"),
  TN = c("AL","AR","GA","KY","MO","MS","NC","VA"),
  TX = c("AR","LA","NM","OK"),
  UT = c("AZ","CO","ID","NM","NV","WY"),
  VT = c("MA","NH","NY"),
  VA = c("KY","MD","NC","TN","WV"),
  WA = c("ID","OR"),
  WV = c("KY","MD","OH","PA","VA"),
  WI = c("IA","IL","MI","MN"),
  WY = c("CO","ID","MT","NE","SD","UT")
)

# Build 50-state cross-section matching hunt4_02 exact definitions
build_cs <- function(df) {
  preempt_states <- df %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    summarise(
      split = first(split),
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

  pol_1820 <- df %>%
    filter(year %in% 2018:2020) %>%
    group_by(abb) %>%
    summarise(
      pre21_policy_social = mean(policy_updated_social, na.rm = TRUE),
      pre21_policy_econ   = mean(policy_updated_economic, na.rm = TRUE),
      pre21_policy_all    = mean(policy_updated, na.rm = TRUE),
      pre21_PartyDistance = mean(PartyDistance, na.rm = TRUE),
      .groups = "drop"
    )

  base19 <- df %>%
    filter(year == 2019) %>%
    transmute(
      abb,
      pop_2019 = pop,
      res_gas_share_2019 = res_gas_share,
      gascons_enduse_2019 = gascons_enduse_pct,
      ln_ngmpb_pc_2019 = log1p(NGMPB / (pop / 1e6)),
      sh_mining_og_2019 = sh_realgdp_mining_og,
      gas_decoup_2019 = w4_gas_decoupling_21,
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
      elec_price_res_2019 = electricityprice_res_real2024,
      Base_CoalGen_Share = Base_CoalGen_Share
    )

  irt20 <- df %>%
    filter(year == 2020) %>%
    select(abb, irt_2020 = irt_audited_2026)

  st_set <- preempt_states$abb
  irt20_vec <- setNames(irt20$irt_2020, irt20$abb)
  ayr_vec <- setNames(preempt_states$adopt_yr, preempt_states$abb)

  nbr <- lapply(st_set, function(st) {
    nb <- intersect(adj_50[[st]], st_set)
    if (length(nb) == 0) {
      tibble(abb = st, nbr_max_irt2020 = NA_real_, nbr_mean_irt2020 = NA_real_,
             nbr_any_high_irt = 0L, nbr_preempt_by2020 = 0L)
    } else {
      tibble(
        abb = st,
        nbr_max_irt2020 = max(irt20_vec[nb], na.rm = TRUE),
        nbr_mean_irt2020 = mean(irt20_vec[nb], na.rm = TRUE),
        nbr_any_high_irt = as.integer(any(irt20_vec[nb] > 1.0, na.rm = TRUE)),
        nbr_preempt_by2020 = as.integer(any(!is.na(ayr_vec[nb]) & ayr_vec[nb] == 2020))
      )
    }
  }) %>% bind_rows()

  preempt_states %>%
    left_join(base19, by = "abb") %>%
    left_join(pol_1820, by = "abb") %>%
    left_join(irt20, by = "abb") %>%
    left_join(nbr, by = "abb") %>%
    mutate(
      time_to_adopt = ifelse(ever_preempt == 1, adopt_yr - 2019, 7),
      time_to_adopt_wa = ifelse(ever_preempt_incl_wa == 1, adopt_yr_incl_wa - 2019, 7)
    )
}

cs50 <- build_cs(df_all)
cs35 <- cs50 %>% filter(split == "discovery")
cs15 <- cs50 %>% filter(split == "holdout")

cat("======================================================================\n")
cat("1A. DESCRIPTIVES: GAS PREEMPTION IN DISCOVERY 35, HOLDOUT 15, FULL 50\n")
cat("======================================================================\n")
cat(sprintf("Discovery 35: %d / 35 preempted (%.1f%%); repeals = %d\n",
            sum(cs35$ever_preempt), 100 * mean(cs35$ever_preempt), sum(cs35$n_down_preempt)))
cat(sprintf("Holdout 15:   %d / 15 preempted (%.1f%%); repeals = %d\n",
            sum(cs15$ever_preempt), 100 * mean(cs15$ever_preempt), sum(cs15$n_down_preempt)))
cat(sprintf("Full 50:      %d / 50 preempted (%.1f%%); repeals = %d (incl WA I-2066: %d/50)\n",
            sum(cs50$ever_preempt), 100 * mean(cs50$ever_preempt), sum(cs50$n_down_preempt),
            sum(cs50$ever_preempt_incl_wa)))

cat("\nHoldout 15 state-by-state breakdown:\n")
print(cs15 %>% arrange(desc(ever_preempt), adopt_yr, desc(pre21_Ideology)) %>%
        select(abb, ever_preempt, adopt_yr, pre21_UnifiedRep, pre21_Ideology,
               pre21_MassEconCon, pre21_MassCultCon, res_gas_share_2019, sh_mining_og_2019,
               PctUrban_2020, RegulatedPUC, irt_2020), n = 15, width = 160)

cat("\nFull 50 positivity table (pre21_UnifiedRep_inclNE x ever_preempt):\n")
print(table(UnifiedRep_inclNE = cs50$pre21_UnifiedRep_inclNE, Preempt = cs50$ever_preempt))
cat("Non-UnifiedRep preemptors nationally:", paste(cs50$abb[cs50$pre21_UnifiedRep_inclNE == 0 & cs50$ever_preempt == 1], collapse = ", "), "\n")
cat("UnifiedRep non-preemptors nationally:", paste(cs50$abb[cs50$pre21_UnifiedRep_inclNE == 1 & cs50$ever_preempt == 0], collapse = ", "), "\n")

# ==============================================================================
# 1B. STRICT OUT-OF-SAMPLE (OOS) PREDICTION: TRAIN ONLY ON DISC 35 -> SCORE HOLDOUT 15
# ==============================================================================
cat("\n======================================================================\n")
cat("1B. STRICT OUT-OF-SAMPLE PREDICTION (DISCOVERY 35 -> UNSEEN HOLDOUT 15)\n")
cat("======================================================================\n")

# Standardize using STRICTLY Discovery 35 mean & SD (zero holdout leakage!)
std_vars <- c("res_gas_share_2019", "ln_ngmpb_pc_2019", "sh_mining_og_2019",
              "gas_decoup_2019", "PctUrban_2020", "pre21_Ideology",
              "pre21_MassCultCon", "pre21_MassEconCon", "pre21_Polarization",
              "irt_2020", "pre21_policy_social", "pre21_policy_econ")
z_names  <- c("z_res_gas", "z_ngmpb_pc", "z_mining", "z_decoup", "z_urban",
              "z_ideo", "z_cult", "z_econ", "z_polar", "z_irt20", "z_pol_soc", "z_pol_econ")

apply_std <- function(dat, ref_dat) {
  out <- dat
  for (i in seq_along(std_vars)) {
    mu <- mean(ref_dat[[std_vars[i]]], na.rm = TRUE)
    sdv <- sd(ref_dat[[std_vars[i]]], na.rm = TRUE)
    out[[z_names[i]]] <- (out[[std_vars[i]]] - mu) / sdv
  }
  out$z_urban_x_ideo <- out$z_urban * out$z_ideo
  out
}

d35_oos <- apply_std(cs35, cs35)
h15_oos <- apply_std(cs15, cs35) # STRICTLY Discovery 35 scaling!

models_hr <- list(
  "A1_Material_Core"     = ever_preempt ~ z_res_gas + z_ngmpb_pc + z_mining + z_decoup + RegulatedPUC,
  "A2_Material_Parsim"   = ever_preempt ~ z_res_gas + z_mining + RegulatedPUC,
  "B1_Urban_Alone"       = ever_preempt ~ z_urban,
  "B2_Urban_x_Ideo"      = ever_preempt ~ z_urban + z_ideo + z_urban_x_ideo,
  "C1_Ideo_Alone"        = ever_preempt ~ z_ideo,
  "C2_UnifiedRep_inclNE" = ever_preempt ~ pre21_UnifiedRep_inclNE,
  "C3_Cult_vs_Econ"      = ever_preempt ~ z_cult + z_econ + z_polar,
  "C3b_Econ_Alone"       = ever_preempt ~ z_econ,
  "C3c_Cult_Alone"       = ever_preempt ~ z_cult,
  "C4_SocPol_vs_EconPol" = ever_preempt ~ z_pol_soc + z_pol_econ,
  "C5_IRT2020_Alone"     = ever_preempt ~ z_irt20,
  "ABC_HorseRace_Ideo"   = ever_preempt ~ z_ideo + z_res_gas + z_mining + RegulatedPUC + z_urban + z_urban_x_ideo,
  "ABC_HorseRace_Rep"    = ever_preempt ~ pre21_UnifiedRep_inclNE + z_ideo + z_res_gas + z_mining + RegulatedPUC + z_urban,
  "ABC_HorseRace_Cult"   = ever_preempt ~ pre21_UnifiedRep_inclNE + z_cult + z_econ + z_res_gas + z_mining + z_urban
)

oos_rows <- lapply(names(models_hr), function(nm) {
  fit <- lm(models_hr[[nm]], data = d35_oos)
  pred_raw <- as.numeric(predict(fit, newdata = h15_oos))
  pred_clip <- pmin(pmax(pred_raw, 0), 1)
  y_h <- h15_oos$ever_preempt
  sse <- sum((y_h - pred_raw)^2)
  sst <- sum((y_h - mean(y_h))^2)
  # Also SST around Discovery mean (Campbell-Thompson OOS R2)
  sst_d35 <- sum((y_h - mean(d35_oos$ever_preempt))^2)
  oos_r2_raw <- 1 - sse / sst
  oos_r2_clip <- 1 - sum((y_h - pred_clip)^2) / sst
  oos_r2_ct <- 1 - sse / sst_d35
  brier_clip <- mean((y_h - pred_clip)^2)
  brier_raw <- mean((y_h - pred_raw)^2)
  # Direction-aware AUC (using raw linear predictor, higher = predicted preempt)
  roc_obj <- pROC::roc(y_h, pred_raw, direction = "<", quiet = TRUE)
  auc_dir <- as.numeric(pROC::auc(roc_obj))
  acc_05 <- mean((pred_clip >= 0.5) == (y_h == 1))
  tibble(
    model = nm,
    disc35_r2 = round(summary(fit)$r.squared, 3),
    oos15_auc = round(auc_dir, 3),
    oos15_brier_clip = round(brier_clip, 4),
    oos15_r2_raw = round(oos_r2_raw, 3),
    oos15_r2_clip = round(oos_r2_clip, 3),
    oos15_r2_ct = round(oos_r2_ct, 3),
    oos15_acc_05 = round(acc_05, 3)
  )
}) %>% bind_rows()

print(oos_rows %>% arrange(oos15_brier_clip), n = 20, width = 160)
write_csv(oos_rows, file.path(out_dir, "kill_t5_arm1_oos_holdout15.csv"))

# State-by-state OOS predictions for key models
fit_c1 <- lm(models_hr$C1_Ideo_Alone, data = d35_oos)
fit_c3 <- lm(models_hr$C3_Cult_vs_Econ, data = d35_oos)
fit_a1 <- lm(models_hr$A1_Material_Core, data = d35_oos)
fit_b1 <- lm(models_hr$B1_Urban_Alone, data = d35_oos)
oos_preds <- h15_oos %>%
  transmute(
    abb, ever_preempt, adopt_yr, pre21_UnifiedRep, pre21_Ideology = round(pre21_Ideology, 3),
    pred_C1_Ideo = round(predict(fit_c1, newdata = h15_oos), 3),
    pred_C3_CultEcon = round(predict(fit_c3, newdata = h15_oos), 3),
    pred_A1_Material = round(predict(fit_a1, newdata = h15_oos), 3),
    pred_B1_Urban = round(predict(fit_b1, newdata = h15_oos), 3)
  ) %>% arrange(desc(ever_preempt), desc(pred_C1_Ideo))
cat("\n--- HOLDOUT 15 STATE-BY-STATE OOS PREDICTIONS (TRAINED ON DISC 35) ---\n")
print(oos_preds, n = 15, width = 140)
write_csv(oos_preds, file.path(out_dir, "kill_t5_arm1_oos_state_preds.csv"))

# ==============================================================================
# 1C. FULL 4-THEORY HORSE RACE ON DISCOVERY 35, HOLDOUT 15, AND FULL 50
#     (LPM + Firth Penalized Logit + Cox PH + Nested F-tests + Neighbor Exposure)
# ==============================================================================
cat("\n======================================================================\n")
cat("1C. HORSE RACE ACROSS DISCOVERY 35, HOLDOUT 15, AND FULL 50\n")
cat("======================================================================\n")

firth_logit <- function(formula_obj, data, maxit = 120, tol = 1e-8) {
  mf <- model.frame(formula_obj, data = data)
  y <- model.response(mf)
  X <- model.matrix(formula_obj, data = mf)
  n <- nrow(X); p <- ncol(X)
  beta <- rep(0, p)
  for (it in 1:maxit) {
    eta <- as.vector(X %*% beta)
    pi_v <- 1 / (1 + exp(-eta))
    w <- pmax(pi_v * (1 - pi_v), 1e-10)
    I_mat <- t(X) %*% (X * w)
    I_inv <- tryCatch(solve(I_mat), error = function(e) solve(I_mat + diag(1e-6, p)))
    H_diag <- rowSums((X %*% I_inv) * X) * w
    U_star <- as.vector(t(X) %*% (y - pi_v + H_diag * (0.5 - pi_v)))
    step <- as.vector(I_inv %*% U_star)
    if (max(abs(step)) > 4) step <- step * (4 / max(abs(step)))
    beta_new <- beta + step
    if (max(abs(beta_new - beta)) < tol) { beta <- beta_new; break }
    beta <- beta_new
  }
  eta <- as.vector(X %*% beta)
  pi_v <- 1 / (1 + exp(-eta))
  w <- pmax(pi_v * (1 - pi_v), 1e-10)
  I_mat <- t(X) %*% (X * w)
  se <- sqrt(diag(tryCatch(solve(I_mat), error = function(e) solve(I_mat + diag(1e-6, p)))))
  z <- beta / se
  pval <- 2 * pnorm(-abs(z))
  tibble(term = colnames(X), estimate = beta, se = se, z = z, p_val = pval)
}

run_sample_battery <- function(cs_sub, label, ycol = "ever_preempt", tcol = "time_to_adopt") {
  d <- apply_std(cs_sub, cs_sub)
  d$Y <- d[[ycol]]
  d$T_adopt <- d[[tcol]]
  cat(sprintf("\n--- [%s] N=%d (preempt=%d) ---\n", label, nrow(d), sum(d$Y)))

  # Neighbor exposure correlation
  r_nbr <- cor(d$nbr_mean_irt2020, d$Y, use = "complete.obs")
  cat(sprintf("Neighbor mean 2020 IRT corr with preemption: r = %.3f\n", r_nbr))

  # LPM fits & Nested F-tests
  m_C1 <- lm(Y ~ z_ideo, data = d)
  m_A1 <- lm(Y ~ z_res_gas + z_ngmpb_pc + z_mining + z_decoup + RegulatedPUC, data = d)
  m_CA <- lm(Y ~ z_ideo + z_res_gas + z_ngmpb_pc + z_mining + z_decoup + RegulatedPUC, data = d)
  m_B1 <- lm(Y ~ z_urban, data = d)
  m_CB <- lm(Y ~ z_ideo + z_urban + z_urban_x_ideo, data = d)
  m_C3 <- lm(Y ~ z_cult + z_econ + z_polar, data = d)
  m_econ <- lm(Y ~ z_econ, data = d)
  m_cult <- lm(Y ~ z_cult, data = d)
  m_ec <- lm(Y ~ z_econ + z_cult, data = d)
  m_ABC <- lm(Y ~ z_ideo + z_res_gas + z_mining + RegulatedPUC + z_urban + z_urban_x_ideo, data = d)

  an_CA <- anova(m_C1, m_CA)
  an_AC <- anova(m_A1, m_CA)
  an_CB <- anova(m_C1, m_CB)
  an_e_ec <- anova(m_econ, m_ec)
  an_c_ec <- anova(m_cult, m_ec)

  cat(sprintf("C1_Ideo_Alone: R2=%.3f | AUC=%.3f\n",
              summary(m_C1)$r.squared, as.numeric(pROC::auc(d$Y, d$z_ideo, quiet = TRUE))))
  cat(sprintf("A1_Material_Core alone: R2=%.3f\n", summary(m_A1)$r.squared))
  cat(sprintf("Nested F (Add 5 Material vars to Ideo): F=%.3f, p=%.4f\n", an_CA$F[2], an_CA$`Pr(>F)`[2]))
  cat(sprintf("Nested F (Add Ideo to 5 Material vars): F=%.3f, p=%.4f\n", an_AC$F[2], an_AC$`Pr(>F)`[2]))
  cat(sprintf("Nested F (Add Urban + Urban*Ideo to Ideo): F=%.3f, p=%.4f\n", an_CB$F[2], an_CB$`Pr(>F)`[2]))
  cat(sprintf("Nested F (Add Cult to Econ): F=%.3f, p=%.4f | (Add Econ to Cult): F=%.3f, p=%.4f\n",
              an_e_ec$F[2], an_e_ec$`Pr(>F)`[2], an_c_ec$F[2], an_c_ec$`Pr(>F)`[2]))

  ct_list <- list()
  for (pair in list(
    list("LPM_C1_Ideo", m_C1), list("LPM_C3_CultEcon", m_C3),
    list("LPM_B2_UrbanIdeo", m_CB), list("LPM_ABC", m_ABC)
  )) {
    ct <- coeftest(pair[[2]], vcov. = vcovHC(pair[[2]], type = "HC3"))
    ct_list[[pair[[1]]]] <- tibble(
      sample = label, method = "LPM_HC3", model = pair[[1]],
      term = rownames(ct), est = ct[,1], se = ct[,2], stat = ct[,3], p = ct[,4],
      r2 = summary(pair[[2]])$r.squared
    )
  }

  # Firth Logit
  for (pair in list(
    list("Firth_C1_Ideo", Y ~ z_ideo),
    list("Firth_C3_CultEcon", Y ~ z_cult + z_econ + z_polar),
    list("Firth_B2_UrbanIdeo", Y ~ z_urban + z_ideo + z_urban_x_ideo),
    list("Firth_ABC", Y ~ z_ideo + z_res_gas + z_mining + RegulatedPUC + z_urban)
  )) {
    fl <- firth_logit(pair[[2]], d)
    ct_list[[pair[[1]]]] <- tibble(
      sample = label, method = "Firth_Logit", model = pair[[1]],
      term = fl$term, est = fl$estimate, se = fl$se, stat = fl$z, p = fl$p_val, r2 = NA_real_
    )
  }

  # Cox PH
  for (pair in list(
    list("Cox_C1_Ideo", Surv(T_adopt, Y) ~ z_ideo),
    list("Cox_C3_CultEcon", Surv(T_adopt, Y) ~ z_cult + z_econ + z_polar),
    list("Cox_B2_UrbanIdeo", Surv(T_adopt, Y) ~ z_urban + z_ideo + z_urban_x_ideo),
    list("Cox_ABC", Surv(T_adopt, Y) ~ z_ideo + z_res_gas + z_mining + RegulatedPUC + z_urban)
  )) {
    cx <- suppressWarnings(coxph(pair[[2]], data = d))
    cf <- summary(cx)$coefficients
    ct_list[[pair[[1]]]] <- tibble(
      sample = label, method = "Cox_PH", model = pair[[1]],
      term = rownames(cf), est = cf[,1], se = cf[,3], stat = cf[,4], p = cf[,5],
      r2 = summary(cx)$concordance[1]
    )
  }

  summary_row <- tibble(
    sample = label, n = nrow(d), n_preempt = sum(d$Y),
    r2_ideo = summary(m_C1)$r.squared,
    auc_ideo = as.numeric(pROC::auc(d$Y, d$z_ideo, quiet = TRUE)),
    r2_econ = summary(m_econ)$r.squared,
    r2_cult = summary(m_cult)$r.squared,
    r2_material = summary(m_A1)$r.squared,
    r2_urban = summary(m_B1)$r.squared,
    F_mat_given_ideo = an_CA$F[2], p_mat_given_ideo = an_CA$`Pr(>F)`[2],
    F_ideo_given_mat = an_AC$F[2], p_ideo_given_mat = an_AC$`Pr(>F)`[2],
    F_urb_given_ideo = an_CB$F[2], p_urb_given_ideo = an_CB$`Pr(>F)`[2],
    F_cult_given_econ = an_e_ec$F[2], p_cult_given_econ = an_e_ec$`Pr(>F)`[2],
    F_econ_given_cult = an_c_ec$F[2], p_econ_given_cult = an_c_ec$`Pr(>F)`[2],
    r_nbr_irt20 = r_nbr
  )

  list(coefs = bind_rows(ct_list), summary = summary_row)
}

res_d35 <- run_sample_battery(cs35, "Discovery_35")
res_h15 <- run_sample_battery(cs15, "Holdout_15")
res_f50 <- run_sample_battery(cs50, "Full_50")
res_wa  <- run_sample_battery(cs50, "Full_50_incl_WA_I2066", "ever_preempt_incl_wa", "time_to_adopt_wa")
res_noMENH <- run_sample_battery(cs50 %>% filter(!abb %in% c("ME","NH")), "Full_48_Drop_ME_NH")

hr_all_sum <- bind_rows(res_d35$summary, res_h15$summary, res_f50$summary, res_wa$summary, res_noMENH$summary)
hr_all_coefs <- bind_rows(res_d35$coefs, res_h15$coefs, res_f50$coefs, res_wa$coefs, res_noMENH$coefs)

cat("\n--- SUMMARY TABLE ACROSS ALL 5 SAMPLES ---\n")
print(hr_all_sum %>% mutate(across(where(is.numeric) & !matches("^n"), ~ round(.x, 4))), width = 180)

cat("\n--- KEY COEFFICIENTS ACROSS DISCOVERY 35, HOLDOUT 15, FULL 50 ---\n")
print(hr_all_coefs %>%
        filter(sample %in% c("Discovery_35", "Holdout_15", "Full_50", "Full_50_incl_WA_I2066", "Full_48_Drop_ME_NH"),
               term != "(Intercept)") %>%
        mutate(across(c(est, se, stat, p, r2), ~ round(.x, 4))), n = 120, width = 160)

write_csv(hr_all_sum, file.path(out_dir, "kill_t5_arm1_horserace_summary.csv"))
write_csv(hr_all_coefs, file.path(out_dir, "kill_t5_arm1_horserace_coefs.csv"))

# ==============================================================================
# 1D. STRESS TESTS ON FULL 50: 50-STATE LOSO, 4-REGION LORO, 1000-PERM RI, SENSEMAKR
# ==============================================================================
cat("\n======================================================================\n")
cat("1D. FULL 50 STRESS TESTS: LOSO, LORO, 1000-PERM RI, SENSEMAKR\n")
cat("======================================================================\n")

d50 <- apply_std(cs50, cs50)

# 50-state LOSO
loso_50 <- lapply(d50$abb, function(st) {
  sub <- d50 %>% filter(abb != st)
  f_c1 <- lm(ever_preempt ~ z_ideo, data = sub)
  f_ca <- lm(ever_preempt ~ z_ideo + z_res_gas + z_ngmpb_pc + z_mining + z_decoup + RegulatedPUC, data = sub)
  f_c3 <- lm(ever_preempt ~ z_cult + z_econ + z_polar, data = sub)
  f_abc <- lm(ever_preempt ~ z_ideo + z_res_gas + z_mining + RegulatedPUC + z_urban + z_urban_x_ideo, data = sub)
  ct_c1 <- coeftest(f_c1, vcov. = vcovHC(f_c1, type = "HC3"))
  ct_c3 <- coeftest(f_c3, vcov. = vcovHC(f_c3, type = "HC3"))
  ct_abc <- coeftest(f_abc, vcov. = vcovHC(f_abc, type = "HC3"))
  an <- anova(f_c1, f_ca)
  tibble(
    dropped = st,
    beta_ideo_c1 = ct_c1["z_ideo", 1], p_ideo_c1 = ct_c1["z_ideo", 4], r2_c1 = summary(f_c1)$r.squared,
    beta_ideo_abc = ct_abc["z_ideo", 1], p_ideo_abc = ct_abc["z_ideo", 4],
    beta_econ_c3 = ct_c3["z_econ", 1], p_econ_c3 = ct_c3["z_econ", 4],
    beta_cult_c3 = ct_c3["z_cult", 1], p_cult_c3 = ct_c3["z_cult", 4],
    F_mat = an$F[2], p_mat = an$`Pr(>F)`[2]
  )
}) %>% bind_rows()

cat("50-state LOSO range:\n")
cat(sprintf("  C1 z_ideo: beta [%.3f, %.3f], max p = %.2e, R2 [%.3f, %.3f]\n",
            min(loso_50$beta_ideo_c1), max(loso_50$beta_ideo_c1), max(loso_50$p_ideo_c1),
            min(loso_50$r2_c1), max(loso_50$r2_c1)))
cat(sprintf("  ABC z_ideo: beta [%.3f, %.3f], max p = %.2e\n",
            min(loso_50$beta_ideo_abc), max(loso_50$beta_ideo_abc), max(loso_50$p_ideo_abc)))
cat(sprintf("  C3 z_econ: beta [%.3f, %.3f], max p = %.2e | z_cult: beta [%.3f, %.3f], min p = %.4f\n",
            min(loso_50$beta_econ_c3), max(loso_50$beta_econ_c3), max(loso_50$p_econ_c3),
            min(loso_50$beta_cult_c3), max(loso_50$beta_cult_c3), min(loso_50$p_cult_c3)))
cat(sprintf("  Material F-test (given Ideo): F [%.3f, %.3f], min p = %.4f\n",
            min(loso_50$F_mat), max(loso_50$F_mat), min(loso_50$p_mat)))
write_csv(loso_50, file.path(out_dir, "kill_t5_arm1_loso50.csv"))

# 4-region LORO
regions <- sort(unique(d50$census_region))
loro_4 <- lapply(regions, function(rg) {
  sub <- d50 %>% filter(census_region != rg)
  f_c1 <- lm(ever_preempt ~ z_ideo, data = sub)
  f_ca <- lm(ever_preempt ~ z_ideo + z_res_gas + z_ngmpb_pc + z_mining + z_decoup + RegulatedPUC, data = sub)
  f_c3 <- lm(ever_preempt ~ z_cult + z_econ + z_polar, data = sub)
  f_abc <- lm(ever_preempt ~ z_ideo + z_res_gas + z_mining + RegulatedPUC + z_urban + z_urban_x_ideo, data = sub)
  ct_c1 <- coeftest(f_c1, vcov. = vcovHC(f_c1, type = "HC3"))
  ct_c3 <- coeftest(f_c3, vcov. = vcovHC(f_c3, type = "HC3"))
  ct_abc <- coeftest(f_abc, vcov. = vcovHC(f_abc, type = "HC3"))
  an <- anova(f_c1, f_ca)
  tibble(
    dropped_region = rg, n = nrow(sub),
    beta_ideo_c1 = round(ct_c1["z_ideo", 1], 4), p_ideo_c1 = ct_c1["z_ideo", 4], r2_c1 = round(summary(f_c1)$r.squared, 3),
    beta_ideo_abc = round(ct_abc["z_ideo", 1], 4), p_ideo_abc = ct_abc["z_ideo", 4],
    beta_econ_c3 = round(ct_c3["z_econ", 1], 4), p_econ_c3 = ct_c3["z_econ", 4],
    beta_cult_c3 = round(ct_c3["z_cult", 1], 4), p_cult_c3 = ct_c3["z_cult", 4],
    F_mat = round(an$F[2], 3), p_mat = round(an$`Pr(>F)`[2], 4)
  )
}) %>% bind_rows()
cat("\n4-Region LORO:\n")
print(loro_4, width = 160)
write_csv(loro_4, file.path(out_dir, "kill_t5_arm1_loro4.csv"))

# 1,000-permutation Randomization Inference (Full 50)
set.seed(20260501)
B <- 1000
obs_c1 <- coef(lm(ever_preempt ~ z_ideo, data = d50))["z_ideo"]
obs_abc <- coef(lm(ever_preempt ~ z_ideo + z_res_gas + z_mining + RegulatedPUC + z_urban + z_urban_x_ideo, data = d50))["z_ideo"]
obs_econ <- coef(lm(ever_preempt ~ z_cult + z_econ + z_polar, data = d50))["z_econ"]
obs_Fmat <- anova(lm(ever_preempt ~ z_ideo, data = d50),
                  lm(ever_preempt ~ z_ideo + z_res_gas + z_ngmpb_pc + z_mining + z_decoup + RegulatedPUC, data = d50))$F[2]

ri_c1 <- numeric(B); ri_abc <- numeric(B); ri_econ <- numeric(B); ri_Fmat <- numeric(B)
for (b in seq_len(B)) {
  d_perm <- d50
  d_perm$ever_preempt <- sample(d50$ever_preempt)
  ri_c1[b] <- coef(lm(ever_preempt ~ z_ideo, data = d_perm))["z_ideo"]
  ri_abc[b] <- coef(lm(ever_preempt ~ z_ideo + z_res_gas + z_mining + RegulatedPUC + z_urban + z_urban_x_ideo, data = d_perm))["z_ideo"]
  ri_econ[b] <- coef(lm(ever_preempt ~ z_cult + z_econ + z_polar, data = d_perm))["z_econ"]
  ri_Fmat[b] <- anova(lm(ever_preempt ~ z_ideo, data = d_perm),
                      lm(ever_preempt ~ z_ideo + z_res_gas + z_ngmpb_pc + z_mining + z_decoup + RegulatedPUC, data = d_perm))$F[2]
}
ri_tbl <- tibble(
  test = c("C1_z_ideo", "ABC_z_ideo", "C3_z_econ", "Material_5var_F_given_Ideo"),
  obs_stat = c(obs_c1, obs_abc, obs_econ, obs_Fmat),
  ri_p_twosided = c(
    (sum(abs(ri_c1) >= abs(obs_c1)) + 1) / (B + 1),
    (sum(abs(ri_abc) >= abs(obs_abc)) + 1) / (B + 1),
    (sum(abs(ri_econ) >= abs(obs_econ)) + 1) / (B + 1),
    (sum(ri_Fmat >= obs_Fmat) + 1) / (B + 1)
  )
)
cat("\n1,000-Permutation RI (Full 50):\n")
print(ri_tbl)
write_csv(ri_tbl, file.path(out_dir, "kill_t5_arm1_ri1000.csv"))

# sensemakr on Full 50 ABC Horse Race (treatment = z_ideo; benchmarks = z_res_gas, z_mining, RegulatedPUC, z_urban)
fit_sm_ideo <- lm(ever_preempt ~ z_ideo + z_res_gas + z_ngmpb_pc + z_mining + z_decoup + RegulatedPUC + z_urban, data = d50)
sm_ideo <- sensemakr(model = fit_sm_ideo, treatment = "z_ideo",
                     benchmark_covariates = c("z_res_gas", "z_mining", "RegulatedPUC", "z_urban"), kd = 1:3)
cat("\nsensemakr (Full 50, z_ideo with full Material + Urban controls):\n")
print(summary(sm_ideo))

fit_sm_econ <- lm(ever_preempt ~ z_econ + z_cult + z_polar + z_res_gas + z_mining + RegulatedPUC + z_urban, data = d50)
sm_econ <- sensemakr(model = fit_sm_econ, treatment = "z_econ",
                     benchmark_covariates = c("z_res_gas", "z_mining", "RegulatedPUC", "z_urban"), kd = 1:3)
cat("\nsensemakr (Full 50, z_econ controlling for z_cult + Material + Urban):\n")
print(summary(sm_econ))

sm_out <- tibble(
  model = c("ABC_z_ideo", "CultEconMat_z_econ"),
  estimate = c(sm_ideo$sensitivity_stats$estimate, sm_econ$sensitivity_stats$estimate),
  se = c(sm_ideo$sensitivity_stats$se, sm_econ$sensitivity_stats$se),
  t_stat = c(sm_ideo$sensitivity_stats$t_statistic, sm_econ$sensitivity_stats$t_statistic),
  r2yd_x = c(sm_ideo$sensitivity_stats$r2yd.x, sm_econ$sensitivity_stats$r2yd.x),
  rv_q = c(sm_ideo$sensitivity_stats$rv_q, sm_econ$sensitivity_stats$rv_q),
  rv_qa = c(sm_ideo$sensitivity_stats$rv_qa, sm_econ$sensitivity_stats$rv_qa)
)
write_csv(sm_out, file.path(out_dir, "kill_t5_arm1_sensemakr.csv"))

# ==============================================================================
# 1E. HOSTILE AUDIT OF THE MODULARITY VELOCITY TAXONOMY (FULL 50 + RIGHT-CENSORING + LOPO)
# ==============================================================================
cat("\n======================================================================\n")
cat("1E. HOSTILE AUDIT OF MODULAR vs BESPOKE DIFFUSION VELOCITY (FULL 50)\n")
cat("======================================================================\n")

pol_defs <- list(
  "Gas Preemption (Audited)"          = function(d) as.integer(d$gas_preemption_audited == 1),
  "RPS Binding (>=2)"                 = function(d) as.integer(d$w4_rps_audited >= 2),
  "RPS 100% Clean/CES (==3)"          = function(d) as.integer(d$w4_rps_audited == 3),
  "GHG Cap-and-Trade (Enactment)"     = function(d) as.integer(d$environment_ghg_cap_audited_enactment == 1),
  "GHG Power Plant Standards"         = function(d) as.integer(d$ghg_standards_audited == 1),
  "GHG Targets (Statutory ==2)"       = function(d) as.integer(d$w_ghg_targets_audited == 2),
  "EERS Binding (==2)"                = function(d) as.integer(d$w_ee_21 == 2),
  "Electric Decoupling (Full ==3)"    = function(d) as.integer(d$w4_electric_decoupling_21 == 3),
  "Gas Decoupling (Any >=1)"          = function(d) as.integer(d$w4_gas_decoupling_21 >= 1),
  "Community Solar"                   = function(d) as.integer(d$community_solar == 1),
  "Net Metering (Any Adopted)"        = function(d) as.integer(d$netmeter_yearadopted_21 == 1),
  "PACE Financing"                    = function(d) as.integer(d$pace_21 == 1),
  "Solar Tax Credit (Any >=1)"        = function(d) as.integer(d$w_Environment_Solar_TaxCredit_21 >= 1),
  "MGPO Green Power Option (>=1)"     = function(d) as.integer(d$w_mgpo_21 >= 1),
  "CA Clean Cars (Sec 177)"           = function(d) as.integer(!is.na(d$environment_CA_car_emissions_standards_21) & d$environment_CA_car_emissions_standards_21 == 1),
  "ACC2 ZEV Mandate"                  = function(d) as.integer(d$acc2_zev_mandate == 1),
  "Complete Streets (Any >=1)"        = function(d) as.integer(d$w_complete_streets_21 >= 1),
  "Public Building Standards"         = function(d) as.integer(!is.na(d$public_building_standards_audited) & d$public_building_standards_audited == 1),
  "Climate Action Plan (State-Init)"  = function(d) as.integer(d$climate_action_plan_state_initiated == 1),
  "Public Benefit Funds"              = function(d) as.integer(d$environment_publicbenefit_funds_21 == 1),
  "Fuel Gen Disclosure"               = function(d) as.integer(d$fgd_21 == 1),
  "GHG Reporting/Registry (>=1)"      = function(d) as.integer(d$w_gg_rr_21 >= 1)
)

compute_velocity <- function(df_in, label) {
  ideo_map <- df_in %>% filter(year == 2020) %>% select(abb, pre21_Ideology)
  lapply(names(pol_defs), function(pname) {
    d_pol <- df_in %>% mutate(active = pol_defs[[pname]](.)) %>% arrange(abb, year)
    st_adopt <- d_pol %>%
      group_by(abb) %>%
      summarise(
        active_1998 = active[year == 1998],
        ever_active = as.integer(any(active == 1, na.rm = TRUE)),
        first_yr = ifelse(any(active == 1, na.rm = TRUE), min(year[active == 1], na.rm = TRUE), NA_real_),
        .groups = "drop"
      ) %>% left_join(ideo_map, by = "abb")

    post98 <- st_adopt %>% filter(ever_active == 1, first_yr > 1998)
    n_post98 <- nrow(post98)
    yrs_sorted <- sort(post98$first_yr)
    yr_first <- yrs_sorted[1]
    yr_p50 <- as.numeric(quantile(yrs_sorted, 0.50, type = 1))
    yr_p25 <- as.numeric(quantile(yrs_sorted, 0.25, type = 1))
    yr_p75 <- as.numeric(quantile(yrs_sorted, 0.75, type = 1))
    yr_counts <- table(factor(yrs_sorted, levels = 1999:2026))
    peak_1yr <- max(yr_counts)
    yr_c_vec <- as.numeric(yr_counts)
    peak_2yr <- max(yr_c_vec[-length(yr_c_vec)] + yr_c_vec[-1])

    # RIGHT-CENSORING-IMMUNE METRICS:
    # 1. Exact absolute states adopted within first 2, 3, 5 years of wave start (including yr_first)
    n_within_2yrs <- sum(yrs_sorted <= (yr_first + 1))
    n_within_3yrs <- sum(yrs_sorted <= (yr_first + 2))
    n_within_5yrs <- sum(yrs_sorted <= (yr_first + 4))
    # 2. Truncated 6-year horizon t_to_50pct (using ONLY adopters within [yr_first, yr_first+6])
    yrs_trunc6 <- yrs_sorted[yrs_sorted <= (yr_first + 6)]
    t_to_50_trunc6 <- as.numeric(quantile(yrs_trunc6, 0.50, type = 1)) - yr_first
    # 3. Observable window length (2026 - yr_first)
    obs_window <- 2026 - yr_first

    tibble(
      sample = label, policy = pname, n_1998 = sum(st_adopt$active_1998 == 1, na.rm = TRUE),
      n_ever = sum(st_adopt$ever_active == 1, na.rm = TRUE), n_post98 = n_post98,
      first_yr = yr_first, obs_window = obs_window,
      t_1st_to_50pct = yr_p50 - yr_first,
      t_1st_to_50pct_trunc6 = t_to_50_trunc6,
      iqr_yrs = yr_p75 - yr_p25,
      peak_1yr_n = as.integer(peak_1yr),
      peak_2yr_n = as.integer(peak_2yr),
      pct_in_peak1 = round(100 * peak_1yr / n_post98, 1),
      pct_in_peak2 = round(100 * peak_2yr / n_post98, 1),
      n_within_2yrs = n_within_2yrs,
      n_within_3yrs = n_within_3yrs,
      n_within_5yrs = n_within_5yrs
    )
  }) %>% bind_rows()
}

vel35 <- compute_velocity(df_all %>% filter(split == "discovery"), "Discovery_35")
vel50 <- compute_velocity(df_all, "Full_50")

# Compare 3 classification schemes on Full 50:
# Scheme 1: Hunt4 original (Modular = Gas Preempt, ACC2, Sec 177, GHG Cap, GHG Registry, PACE vs 10 Bespoke)
# Scheme 2: Objective Pre-Specified Institutional Coding (External Template / Model Bill / Interstate Compact / Sec 177 Incorporation vs State-Specific Utility/Rate/Portfolio Statute — includes ALL 22 policies, excluding only non-binding planning CAP/CompleteSt/PubBldg or testing all 22!)
#   Strict External Template (5): Gas Preemption (model bill), ACC2 ZEV (CARB Sec 177), CA Clean Cars (CARB Sec 177), GHG Cap-and-Trade (RGGI/WCI interstate compact), GHG Registry (TCR multi-state compact) -> NOTE: PACE moved OUT because PACE is a state local-tax-lien enabling statute!
# Scheme 3: Binding-Only External Template (4: Gas Preempt, ACC2, Sec 177, GHG Cap) vs Binding-Only State-Specific Mandates (9: RPS Binding, 100% CES, GHG Power Std, GHG Target Stat, EERS Binding, Elec Decoup, Gas Decoup, Net Metering, PBF)

classify_vel <- function(vdf) {
  vdf %>%
    mutate(
      scheme1_hunt4 = case_when(
        policy %in% c("Gas Preemption (Audited)", "ACC2 ZEV Mandate", "CA Clean Cars (Sec 177)",
                      "GHG Cap-and-Trade (Enactment)", "GHG Reporting/Registry (>=1)", "PACE Financing") ~ "Modular",
        policy %in% c("RPS Binding (>=2)", "RPS 100% Clean/CES (==3)", "EERS Binding (==2)",
                      "GHG Power Plant Standards", "Electric Decoupling (Full ==3)",
                      "Gas Decoupling (Any >=1)", "Community Solar", "Net Metering (Any Adopted)",
                      "Public Benefit Funds", "Solar Tax Credit (Any >=1)") ~ "Bespoke",
        TRUE ~ NA_character_
      ),
      scheme2_obj_all22 = case_when(
        policy %in% c("Gas Preemption (Audited)", "ACC2 ZEV Mandate", "CA Clean Cars (Sec 177)",
                      "GHG Cap-and-Trade (Enactment)", "GHG Reporting/Registry (>=1)") ~ "Modular",
        TRUE ~ "Bespoke"
      ),
      scheme3_obj_binding = case_when(
        policy %in% c("Gas Preemption (Audited)", "ACC2 ZEV Mandate", "CA Clean Cars (Sec 177)",
                      "GHG Cap-and-Trade (Enactment)") ~ "Modular",
        policy %in% c("RPS Binding (>=2)", "RPS 100% Clean/CES (==3)", "GHG Power Plant Standards",
                      "GHG Targets (Statutory ==2)", "EERS Binding (==2)", "Electric Decoupling (Full ==3)",
                      "Gas Decoupling (Any >=1)", "Net Metering (Any Adopted)", "Public Benefit Funds") ~ "Bespoke",
        TRUE ~ NA_character_
      ),
      # Scheme 4: Hostile check — EXCLUDE right-censored 2020+ waves (Gas Preempt & ACC2) to see if pre-2020 Modular was faster!
      scheme4_pre2020_only = case_when(
        policy %in% c("CA Clean Cars (Sec 177)", "GHG Cap-and-Trade (Enactment)", "GHG Reporting/Registry (>=1)") ~ "Modular",
        policy %in% c("RPS Binding (>=2)", "EERS Binding (==2)", "GHG Power Plant Standards",
                      "Electric Decoupling (Full ==3)", "Gas Decoupling (Any >=1)",
                      "Community Solar", "Net Metering (Any Adopted)", "Public Benefit Funds",
                      "Solar Tax Credit (Any >=1)", "PACE Financing") ~ "Bespoke",
        TRUE ~ NA_character_
      )
    )
}

vel50_c <- classify_vel(vel50)
vel35_c <- classify_vel(vel35)

cat("\n--- FULL 50 DIFFUSION VELOCITY TABLE (INCL. RIGHT-CENSORING-IMMUNE METRICS) ---\n")
print(vel50_c %>% arrange(desc(peak_2yr_n), t_1st_to_50pct) %>%
        select(policy, n_post98, first_yr, obs_window, t_1st_to_50pct, t_1st_to_50pct_trunc6,
               peak_1yr_n, peak_2yr_n, pct_in_peak2, n_within_3yrs, n_within_5yrs, scheme1_hunt4, scheme2_obj_all22),
      n = 25, width = 180)

test_schemes <- function(vdf, sample_lab) {
  schemes <- c("scheme1_hunt4", "scheme2_obj_all22", "scheme3_obj_binding", "scheme4_pre2020_only")
  metrics <- c("t_1st_to_50pct", "t_1st_to_50pct_trunc6", "pct_in_peak1", "pct_in_peak2", "peak_2yr_n", "n_within_3yrs")
  rows <- list()
  for (sc in schemes) {
    sub <- vdf %>% filter(!is.na(.data[[sc]]))
    m_sub <- sub %>% filter(.data[[sc]] == "Modular")
    b_sub <- sub %>% filter(.data[[sc]] == "Bespoke")
    for (mt in metrics) {
      wt <- suppressWarnings(wilcox.test(m_sub[[mt]], b_sub[[mt]]))
      rows[[paste(sc, mt, sep = "__")]] <- tibble(
        sample = sample_lab, scheme = sc, metric = mt,
        n_mod = nrow(m_sub), n_besp = nrow(b_sub),
        med_mod = round(median(m_sub[[mt]]), 2), med_besp = round(median(b_sub[[mt]]), 2),
        mean_mod = round(mean(m_sub[[mt]]), 2), mean_besp = round(mean(b_sub[[mt]]), 2),
        wilcox_p = round(wt$p.value, 4)
      )
    }
  }
  bind_rows(rows)
}

vel_tests <- bind_rows(test_schemes(vel35_c, "Discovery_35"), test_schemes(vel50_c, "Full_50"))
cat("\n--- MODULAR vs BESPOKE TAXONOMY KILL-TEST (4 SCHEMES x 6 METRICS) ---\n")
print(vel_tests, n = 60, width = 160)

# Leave-One-Policy-Out (LOPO) on Full 50 for Scheme 1 & Scheme 2 on t_1st_to_50pct & t_1st_to_50pct_trunc6 & peak_2yr_n
lopo_vel <- lapply(vel50_c$policy, function(dp) {
  sub <- vel50_c %>% filter(policy != dp)
  s1 <- sub %>% filter(!is.na(scheme1_hunt4))
  s2 <- sub %>% filter(!is.na(scheme2_obj_all22))
  tibble(
    dropped_policy = dp,
    s1_p_t50 = round(suppressWarnings(wilcox.test(t_1st_to_50pct ~ scheme1_hunt4, data = s1)$p.value), 4),
    s1_p_t50_trunc6 = round(suppressWarnings(wilcox.test(t_1st_to_50pct_trunc6 ~ scheme1_hunt4, data = s1)$p.value), 4),
    s1_p_peak2n = round(suppressWarnings(wilcox.test(peak_2yr_n ~ scheme1_hunt4, data = s1)$p.value), 4),
    s2_p_t50 = round(suppressWarnings(wilcox.test(t_1st_to_50pct ~ scheme2_obj_all22, data = s2)$p.value), 4),
    s2_p_t50_trunc6 = round(suppressWarnings(wilcox.test(t_1st_to_50pct_trunc6 ~ scheme2_obj_all22, data = s2)$p.value), 4),
    s2_p_peak2n = round(suppressWarnings(wilcox.test(peak_2yr_n ~ scheme2_obj_all22, data = s2)$p.value), 4)
  )
}) %>% bind_rows()

cat("\n--- FULL 50 LEAVE-ONE-POLICY-OUT (LOPO) ON MODULAR VELOCITY ---\n")
print(lopo_vel, n = 25, width = 150)

write_csv(vel50_c, file.path(out_dir, "kill_t5_arm1_velocity_full50.csv"))
write_csv(vel_tests, file.path(out_dir, "kill_t5_arm1_velocity_schemes.csv"))
write_csv(lopo_vel, file.path(out_dir, "kill_t5_arm1_velocity_lopo.csv"))

cat("\nDONE kill_t5_01_arm1_preemption_velocity.R\n")
