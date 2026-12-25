#!/usr/bin/env Rscript
# Kill-Tester X1 - Step 3: Target 1 (X1a) Part 3 & Hostile Tautology Attacks
# 1. 1990 Infrastructure Lock-In R^2 Horse-Race, Nested F-Tests, & True Out-of-Sample (Disc40 -> HoldoutA)
#    predicting 2015, 2019 (pre-COVID), and 2020 CI_Gross, Coal_Elec, log_PR_ESTCD.
# 2. 107 Contiguous Border Pairs Lock-In & Oil_Elec_70 -> log_PR_90 / EverDereg (Disc72, HoldoutPairs35, Full107),
#    with 50/50 LOSO, 4/4 LORO, B=500 RI, and sensemakr.
# 3. HOSTILE ATTACKS:
#    (A) Residualized Delta_CI (1990 -> 2019 & 1990 -> 2020) and Delta_Coal (1990 -> 2019): Does Climate Policy drive post-1990 change?
#    (B) Non-tautological 1973-Shock Identification: Does 1970->1990 fork (Oil_Elec_70, d_Oil_70_90, d_Nuc_70_90, d_CI_70_90)
#        predict 2019 & 2020 CI_Gross controlling for 1970 CI_Gross (and 1970/2019 ideology, Region, Climate Policy)?

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999, width = 160)
set.seed(20261226)

work_root <- getwd()
data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
out_dir   <- file.path(work_root, "awh/outputs")
cache_dir <- file.path(work_root, "awh/data_cache")

panel   <- readRDS(file.path(cache_dir, "kill_x1_panel_50st_1970_2020.rds"))
borders <- read_csv(file.path(data_root, "state_borders.csv"), show_col_types = FALSE)
stopifnot(nrow(panel) == 2550, nrow(borders) == 107)

all_states  <- sort(unique(panel$State))
disc_states <- sort(unique(panel$State[!panel$holdout_state]))
hold_states <- sort(unique(panel$State[panel$holdout_state]))
c48_states  <- sort(unique(panel$State[panel$contiguous_48]))
regions     <- sort(unique(panel$CensusRegion))

# Build 50-state Cross-Sectional Master Dataset (1970, 1990, 1999, 2000, 2015, 2019, 2020)
cs70 <- panel %>%
  filter(Year == 1970) %>%
  select(State, CensusRegion, holdout_state, contiguous_48,
         Oil_Elec_70 = Oil_Share_Elec, Coal_Elec_70 = Coal_Share_Elec,
         Gas_Elec_70 = Gas_Share_Elec, Nuc_Elec_70 = Nuc_Share_Elec,
         Hydro_Elec_70 = Hydro_Share_Elec, CI_Gross_70 = CarbonIntensity_Gross,
         CoalProd_70 = CoalProd_Share_Cons, log_PR_70 = log_PR_ESTCD,
         pol_70 = policy_updated, cult_70 = mass_cult_con_est, econ_70 = mass_econ_con_est)

cs90 <- panel %>%
  filter(Year == 1990) %>%
  select(State,
         Oil_Elec_90 = Oil_Share_Elec, Coal_Elec_90 = Coal_Share_Elec,
         Gas_Elec_90 = Gas_Share_Elec, Nuc_Elec_90 = Nuc_Share_Elec,
         Hydro_Elec_90 = Hydro_Share_Elec, CI_Gross_90 = CarbonIntensity_Gross,
         log_PR_90 = log_PR_ESTCD,
         pol_90 = policy_updated, cult_90 = mass_cult_con_est, econ_90 = mass_econ_con_est)

cs99 <- panel %>%
  filter(Year == 1999) %>%
  select(State, climate_irt_1999 = climate_irt, Mandate_1999 = Pol_MandateCount, RPS_1999 = RPS_binding)

cs00 <- panel %>%
  filter(Year == 2000) %>%
  select(State, pol_00 = policy_updated, cult_00 = mass_cult_con_est, econ_00 = mass_econ_con_est)

cs15 <- panel %>%
  filter(Year %in% 2014:2016) %>%
  group_by(State) %>%
  summarise(
    CI_Gross_2015    = mean(CarbonIntensity_Gross, na.rm = TRUE),
    Coal_Elec_2015   = mean(Coal_Share_Elec, na.rm = TRUE),
    log_PR_2015      = mean(log_PR_ESTCD, na.rm = TRUE),
    climate_irt_2015 = mean(climate_irt, na.rm = TRUE),
    Mandate_2015     = mean(Pol_MandateCount, na.rm = TRUE),
    RPS_2015         = mean(RPS_binding, na.rm = TRUE),
    pol_2015         = mean(policy_updated, na.rm = TRUE),
    cult_2015        = mean(mass_cult_con_est, na.rm = TRUE),
    econ_2015        = mean(mass_econ_con_est, na.rm = TRUE),
    .groups = "drop"
  )

cs19 <- panel %>%
  filter(Year == 2019) %>%
  select(State,
         CI_Gross_2019 = CarbonIntensity_Gross, Coal_Elec_2019 = Coal_Share_Elec,
         log_PR_2019 = log_PR_ESTCD,
         climate_irt_2019 = climate_irt, Mandate_2019 = Pol_MandateCount, RPS_2019 = RPS_binding,
         pol_2019 = policy_updated, cult_2019 = mass_cult_con_est, econ_2019 = mass_econ_con_est)

cs20 <- panel %>%
  filter(Year == 2020) %>%
  select(State,
         CI_Gross_2020 = CarbonIntensity_Gross, Coal_Elec_2020 = Coal_Share_Elec,
         log_PR_2020 = log_PR_ESTCD,
         climate_irt_2020 = climate_irt, Mandate_2020 = Pol_MandateCount, RPS_2020 = RPS_binding,
         pol_2020 = policy_updated)

cs_dereg <- panel %>%
  filter(Year >= 1998, Year <= 2020) %>%
  group_by(State) %>%
  summarise(
    EverDereg        = max(EverDeregulated, na.rm = TRUE),
    climate_irt_mean = mean(climate_irt, na.rm = TRUE),
    .groups = "drop"
  )

cs <- cs70 %>%
  left_join(cs90, by = "State") %>%
  left_join(cs99, by = "State") %>%
  left_join(cs00, by = "State") %>%
  left_join(cs15, by = "State") %>%
  left_join(cs19, by = "State") %>%
  left_join(cs20, by = "State") %>%
  left_join(cs_dereg, by = "State") %>%
  mutate(
    d_Oil_70_90  = Oil_Elec_90 - Oil_Elec_70,
    d_Nuc_70_90  = Nuc_Elec_90 - Nuc_Elec_70,
    d_Coal_70_90 = Coal_Elec_90 - Coal_Elec_70,
    d_CI_70_90   = CI_Gross_90 - CI_Gross_70,
    d_PR_70_90   = log_PR_90 - log_PR_70,
    Delta_CI_90_15   = CI_Gross_2015 - CI_Gross_90,
    Delta_CI_90_19   = CI_Gross_2019 - CI_Gross_90,
    Delta_CI_90_20   = CI_Gross_2020 - CI_Gross_90,
    Delta_Coal_90_19 = Coal_Elec_2019 - Coal_Elec_90,
    Delta_Coal_90_20 = Coal_Elec_2020 - Coal_Elec_90,
    d_clim_99_19     = climate_irt_2019 - climate_irt_1999,
    d_Mand_99_19     = Mandate_2019 - Mandate_1999,
    d_RPS_99_19      = RPS_2019 - RPS_1999
  )

stopifnot(nrow(cs) == 50)
write_csv(cs, file.path(out_dir, "kill_x1_03_cross_section_50states.csv"))

# ==============================================================================
# PART 1: R^2 HORSE-RACE, NESTED F-TESTS, & OUT-OF-SAMPLE PREDICTION (2015, 2019, 2020)
# ==============================================================================
cat("\n================ PART 1: 1990 Lock-In R^2 Horse-Race & Nested F-Tests ================\n")

samples_cs <- list(
  "1_Discovery_40"    = cs %>% filter(!holdout_state),
  "2_HoldoutA_10"     = cs %>% filter(holdout_state),
  "3_HoldoutA_9_noHI" = cs %>% filter(holdout_state, State != "HI"),
  "4_Full_50"         = cs,
  "5_Contig_48"       = cs %>% filter(contiguous_48)
)

hr_rows <- list()
ft_rows <- list()

for (yr_tag in c("2015", "2019", "2020")) {
  clim_rhs <- paste0("climate_irt_", yr_tag, " + Mandate_", yr_tag, " + RPS_", yr_tag)
  ideol_rhs <- if (yr_tag == "2020") "pol_2020 + cult_2019 + econ_2019" else paste0("pol_", yr_tag, " + cult_", yr_tag, " + econ_", yr_tag)
  pol_yr <- paste0("pol_", yr_tag)

  specs <- list(
    "1_Infra_1970"          = "Oil_Elec_70 + Coal_Elec_70 + Nuc_Elec_70 + Hydro_Elec_70",
    "2_Infra_1990"          = "Coal_Elec_90 + Nuc_Elec_90 + Oil_Elec_90 + CI_Gross_90",
    "3_ClimPolicy_t"        = clim_rhs,
    "4_Ideology_t"          = ideol_rhs,
    "5_Region"              = "factor(CensusRegion)",
    "6_Infra90_plus_Clim"   = paste0("Coal_Elec_90 + Nuc_Elec_90 + Oil_Elec_90 + CI_Gross_90 + ", clim_rhs),
    "7_Infra90_plus_AllPol" = paste0("Coal_Elec_90 + Nuc_Elec_90 + Oil_Elec_90 + CI_Gross_90 + climate_irt_", yr_tag, " + ", pol_yr, " + factor(CensusRegion)")
  )

  for (out_base in c("CI_Gross", "Coal_Elec", "log_PR")) {
    yv <- paste0(out_base, "_", yr_tag)
    for (sp_name in names(samples_cs)) {
      df_s <- samples_cs[[sp_name]]
      for (sn in names(specs)) {
        m <- lm(as.formula(paste0(yv, " ~ ", specs[[sn]])), data = df_s)
        s <- summary(m)
        hr_rows[[length(hr_rows) + 1]] <- tibble(
          year = yr_tag, outcome = out_base, sample = sp_name, spec = sn,
          r2 = s$r.squared, adj_r2 = s$adj.r.squared, rmse_in = sqrt(mean(resid(m)^2)), n = nobs(m)
        )
      }
      # Nested F-tests (skip if df_resid <= 0)
      m_90   <- lm(as.formula(paste0(yv, " ~ ", specs[["2_Infra_1990"]])), data = df_s)
      m_clim <- lm(as.formula(paste0(yv, " ~ ", specs[["3_ClimPolicy_t"]])), data = df_s)
      m_both <- lm(as.formula(paste0(yv, " ~ ", specs[["6_Infra90_plus_Clim"]])), data = df_s)
      a_add_clim <- anova(m_90, m_both)
      a_add_90   <- anova(m_clim, m_both)
      ft_rows[[length(ft_rows) + 1]] <- tibble(
        year = yr_tag, outcome = out_base, sample = sp_name, n = nrow(df_s),
        r2_infra90 = summary(m_90)$r.squared,
        r2_clim    = summary(m_clim)$r.squared,
        r2_both    = summary(m_both)$r.squared,
        dR2_add_clim = summary(m_both)$r.squared - summary(m_90)$r.squared,
        F_add_clim = a_add_clim$F[2], p_add_clim = a_add_clim$`Pr(>F)`[2],
        dR2_add_90 = summary(m_both)$r.squared - summary(m_clim)$r.squared,
        F_add_90   = a_add_90$F[2], p_add_90 = a_add_90$`Pr(>F)`[2]
      )
    }
  }
}

hr_df <- bind_rows(hr_rows)
ft_df <- bind_rows(ft_rows)
write_csv(hr_df, file.path(out_dir, "kill_x1_03_r2_horserace.csv"))
write_csv(ft_df, file.path(out_dir, "kill_x1_03_nested_ftests.csv"))

cat("\n--- Nested F-Tests & R^2 Horse-Race: 1990 Infra vs Climate Policy (2015, 2019, 2020) ---\n")
print(ft_df %>% filter(outcome %in% c("CI_Gross", "Coal_Elec")) %>%
        mutate(across(where(is.double), ~round(., 4))), n = 35)

# TRUE Out-of-Sample Cross-Validation: Train on Discovery 40 -> Predict Holdout A 10 & Holdout A 9 (excl HI)
cat("\n--- TRUE Out-of-Sample Prediction: Trained on Discovery 40 -> Predicted on Holdout A ---\n")
oos_rows <- list()
for (yr_tag in c("2015", "2019", "2020")) {
  clim_rhs <- paste0("climate_irt_", yr_tag, " + Mandate_", yr_tag, " + RPS_", yr_tag)
  specs_oos <- list(
    "1_Infra_1970"        = "Oil_Elec_70 + Coal_Elec_70 + Nuc_Elec_70 + Hydro_Elec_70",
    "2_Infra_1990"        = "Coal_Elec_90 + Nuc_Elec_90 + Oil_Elec_90 + CI_Gross_90",
    "3_ClimPolicy_t"      = clim_rhs,
    "4_Infra90_plus_Clim" = paste0("Coal_Elec_90 + Nuc_Elec_90 + Oil_Elec_90 + CI_Gross_90 + ", clim_rhs)
  )
  train_df <- cs %>% filter(!holdout_state)
  for (out_base in c("CI_Gross", "Coal_Elec", "log_PR")) {
    yv <- paste0(out_base, "_", yr_tag)
    for (sn in names(specs_oos)) {
      m <- lm(as.formula(paste0(yv, " ~ ", specs_oos[[sn]])), data = train_df)
      for (tset in c("HoldoutA_10", "HoldoutA_9_noHI")) {
        test_df <- if (tset == "HoldoutA_10") cs %>% filter(holdout_state) else cs %>% filter(holdout_state, State != "HI")
        pred <- predict(m, newdata = test_df)
        y_true <- test_df[[yv]]
        sse <- sum((y_true - pred)^2)
        sst <- sum((y_true - mean(y_true))^2)
        oos_r2 <- 1 - sse / sst
        oos_cor <- cor(y_true, pred)
        oos_rmse <- sqrt(mean((y_true - pred)^2))
        oos_rows[[length(oos_rows) + 1]] <- tibble(
          year = yr_tag, outcome = out_base, test_set = tset, model = sn,
          oos_r2 = oos_r2, oos_cor = oos_cor, oos_rmse = oos_rmse
        )
      }
    }
  }
}
oos_df <- bind_rows(oos_rows)
write_csv(oos_df, file.path(out_dir, "kill_x1_03_oos_disc40_to_holdoutA.csv"))
print(oos_df %>% filter(outcome %in% c("CI_Gross", "Coal_Elec"), year %in% c("2015", "2019", "2020")) %>%
        mutate(across(where(is.double), ~round(., 4))), n = 50)

# ==============================================================================
# PART 2: 107 CONTIGUOUS BORDER PAIRS + OIL_70 -> PR_90 & EVERDEREG (ALL SAMPLES)
# ==============================================================================
cat("\n================ PART 2: 107 Border Pairs & Oil_70 -> PR_90 / EverDereg ================\n")

b_cs <- borders %>%
  left_join(cs, by = c("State1" = "State")) %>%
  left_join(cs, by = c("State2" = "State"), suffix = c("_1", "_2")) %>%
  mutate(
    pair_type = ifelse(!holdout_state_1 & !holdout_state_2, "Disc_Only_72", "Involves_HoldoutA_35"),
    d_Oil_70      = Oil_Elec_70_1 - Oil_Elec_70_2,
    d_Coal_70     = Coal_Elec_70_1 - Coal_Elec_70_2,
    d_CI_70       = CI_Gross_70_1 - CI_Gross_70_2,
    d_dOil_70_90  = d_Oil_70_90_1 - d_Oil_70_90_2,
    d_dNuc_70_90  = d_Nuc_70_90_1 - d_Nuc_70_90_2,
    d_dCI_70_90   = d_CI_70_90_1 - d_CI_70_90_2,
    d_Coal_90     = Coal_Elec_90_1 - Coal_Elec_90_2,
    d_CI_90       = CI_Gross_90_1 - CI_Gross_90_2,
    d_PR_90       = log_PR_90_1 - log_PR_90_2,
    d_PR_70       = log_PR_70_1 - log_PR_70_2,
    d_CI_2015     = CI_Gross_2015_1 - CI_Gross_2015_2,
    d_CI_2019     = CI_Gross_2019_1 - CI_Gross_2019_2,
    d_CI_2020     = CI_Gross_2020_1 - CI_Gross_2020_2,
    d_Coal_2019   = Coal_Elec_2019_1 - Coal_Elec_2019_2,
    d_Delta_CI_19 = Delta_CI_90_19_1 - Delta_CI_90_19_2,
    d_Delta_CI_20 = Delta_CI_90_20_1 - Delta_CI_90_20_2,
    d_Delta_Coal_19 = Delta_Coal_90_19_1 - Delta_Coal_90_19_2,
    d_clim_2015   = climate_irt_2015_1 - climate_irt_2015_2,
    d_clim_2019   = climate_irt_2019_1 - climate_irt_2019_2,
    d_clim_2020   = climate_irt_2020_1 - climate_irt_2020_2,
    d_dclim_99_19 = d_clim_99_19_1 - d_clim_99_19_2,
    d_Mand_2019   = Mandate_2019_1 - Mandate_2019_2,
    d_RPS_2019    = RPS_2019_1 - RPS_2019_2,
    d_EverDereg   = EverDereg_1 - EverDereg_2,
    d_pol_70      = pol_70_1 - pol_70_2,
    d_cult_70     = cult_70_1 - cult_70_2,
    d_pol_2015    = pol_2015_1 - pol_2015_2,
    d_pol_2019    = pol_2019_1 - pol_2019_2,
    d_pol_2020    = pol_2020_1 - pol_2020_2,
    d_CoalProd_70 = CoalProd_70_1 - CoalProd_70_2
  )

bdr_specs <- list(
  list(name = "BDR_CI90_to_CI2019_ctrlAll",     fml = "d_CI_2019 ~ d_CI_90 + d_clim_2019 + d_pol_2019 + d_CoalProd_70", x = "d_CI_90"),
  list(name = "BDR_Clim19_to_CI2019_ctrlCI90",  fml = "d_CI_2019 ~ d_CI_90 + d_clim_2019 + d_pol_2019 + d_CoalProd_70", x = "d_clim_2019"),
  list(name = "BDR_CI90_to_CI2020_ctrlAll",     fml = "d_CI_2020 ~ d_CI_90 + d_clim_2020 + d_pol_2020 + d_CoalProd_70", x = "d_CI_90"),
  list(name = "BDR_Clim20_to_CI2020_ctrlCI90",  fml = "d_CI_2020 ~ d_CI_90 + d_clim_2020 + d_pol_2020 + d_CoalProd_70", x = "d_clim_2020"),
  list(name = "BDR_dNuc7090_to_CI2019_ctrlAll", fml = "d_CI_2019 ~ d_dNuc_70_90 + d_clim_2019 + d_pol_2019 + d_CoalProd_70", x = "d_dNuc_70_90"),
  list(name = "BDR_dNuc7090_to_CI2019_ctrlCI70",fml = "d_CI_2019 ~ d_dNuc_70_90 + d_CI_70 + d_clim_2019 + d_pol_2019 + d_CoalProd_70", x = "d_dNuc_70_90"),
  list(name = "BDR_Oil70_to_CI2019_ctrlCI70",   fml = "d_CI_2019 ~ d_Oil_70 + d_CI_70 + d_pol_70 + d_cult_70", x = "d_Oil_70"),
  list(name = "BDR_dCI7090_to_CI2019_ctrlCI70", fml = "d_CI_2019 ~ d_dCI_70_90 + d_CI_70 + d_clim_2019 + d_pol_2019 + d_CoalProd_70", x = "d_dCI_70_90"),
  list(name = "BDR_Oil70_to_PR90_ctrl70",       fml = "d_PR_90 ~ d_Oil_70 + d_pol_70 + d_cult_70", x = "d_Oil_70"),
  list(name = "BDR_Oil70_to_EverDereg_ctrl70",  fml = "d_EverDereg ~ d_Oil_70 + d_pol_70 + d_cult_70", x = "d_Oil_70"),
  list(name = "BDR_Clim19_to_DeltaCI_90_19",    fml = "d_Delta_CI_19 ~ d_clim_2019 + d_pol_2019", x = "d_clim_2019"),
  list(name = "BDR_Clim19_to_DeltaCI_ctrlCI90", fml = "d_Delta_CI_19 ~ d_clim_2019 + d_CI_90 + d_pol_2019 + d_CoalProd_70", x = "d_clim_2019"),
  list(name = "BDR_dClim9919_to_DeltaCI_90_19", fml = "d_Delta_CI_19 ~ d_dclim_99_19 + d_CI_90 + d_pol_2019", x = "d_dclim_99_19"),
  list(name = "BDR_Clim19_to_DeltaCoal_90_19",  fml = "d_Delta_Coal_19 ~ d_clim_2019 + d_Coal_90 + d_pol_2019", x = "d_clim_2019")
)

bdr_subsets <- list(
  "1_Disc72"        = b_cs %>% filter(pair_type == "Disc_Only_72"),
  "2_HoldoutPairs35"= b_cs %>% filter(pair_type == "Involves_HoldoutA_35"),
  "3_Full107"       = b_cs
)

bdr_out <- map_dfr(names(bdr_subsets), function(sn) {
  df_b <- bdr_subsets[[sn]]
  map_dfr(bdr_specs, function(sp) {
    m <- feols(as.formula(sp$fml), data = df_b, cluster = ~State1 + State2)
    tibble(
      pair_sample = sn, test = sp$name, term = sp$x,
      beta = coef(m)[sp$x], se = se(m)[sp$x], t = tstat(m)[sp$x], p = pvalue(m)[sp$x],
      r2 = fitstat(m, "r2")[[1]], n_pairs = nobs(m)
    )
  })
})
write_csv(bdr_out, file.path(out_dir, "kill_x1_03_borderpairs_107_lockin.csv"))
cat("\n--- Border-Pair Tests (Disc 72 vs Holdout-Touching 35 vs Full 107) ---\n")
print(bdr_out %>% filter(pair_sample %in% c("2_HoldoutPairs35", "3_Full107")) %>%
        mutate(across(where(is.double), ~round(., 4))), n = 40)

# Cross-sectional Oil_Elec_70 -> log_PR_90 & EverDereg across all 5 state samples!
oil_mech_rows <- list()
for (sp_name in names(samples_cs)) {
  df_s <- samples_cs[[sp_name]]
  for (yv in c("log_PR_90", "d_PR_70_90", "EverDereg", "d_Nuc_70_90", "d_CI_70_90", "climate_irt_2019")) {
    m1 <- feols(as.formula(paste0(yv, " ~ Oil_Elec_70")), data = df_s, vcov = "HC1")
    m2 <- feols(as.formula(paste0(yv, " ~ Oil_Elec_70 + pol_70 + cult_70")), data = df_s, vcov = "HC1")
    has_reg <- length(unique(df_s$CensusRegion)) >= 2 && nrow(df_s) >= 15
    m3 <- if (has_reg) feols(as.formula(paste0(yv, " ~ Oil_Elec_70 + pol_70 + cult_70 + factor(CensusRegion)")), data = df_s, vcov = "HC1") else NULL
    oil_mech_rows[[length(oil_mech_rows) + 1]] <- tibble(
      sample = sp_name, outcome = yv, n = nrow(df_s),
      b_biv = coef(m1)["Oil_Elec_70"], se_biv = se(m1)["Oil_Elec_70"], p_biv = pvalue(m1)["Oil_Elec_70"], r2_biv = fitstat(m1, "r2")[[1]],
      b_ctrl70 = coef(m2)["Oil_Elec_70"], se_ctrl70 = se(m2)["Oil_Elec_70"], p_ctrl70 = pvalue(m2)["Oil_Elec_70"],
      b_reg = if (!is.null(m3)) coef(m3)["Oil_Elec_70"] else NA_real_,
      se_reg = if (!is.null(m3)) se(m3)["Oil_Elec_70"] else NA_real_,
      p_reg = if (!is.null(m3)) pvalue(m3)["Oil_Elec_70"] else NA_real_
    )
  }
}
oil_mech_df <- bind_rows(oil_mech_rows)
write_csv(oil_mech_df, file.path(out_dir, "kill_x1_03_oil70_mechanisms_all_samples.csv"))
cat("\n--- Oil_Elec_70 -> log_PR_90, d_PR_70_90, EverDereg, d_Nuc_70_90, d_CI_70_90, climate_irt_2019 ---\n")
print(oil_mech_df %>% mutate(across(where(is.double), ~round(., 4))), n = 35)

# ==============================================================================
# PART 3: HOSTILE ATTACKS (TAUTOLOGY vs NON-TAUTOLOGICAL 1973-SHOCK IDENTIFICATION)
# ==============================================================================
cat("\n================ PART 3: Hostile Tautology & 1973-Shock Identification Attacks ================\n")

# Attack 3A: Residualized Delta_CI (1990 -> 2019 & 1990 -> 2020) and Delta_Coal (1990 -> 2019)
# Does Modern Climate Policy actually predict DECARBONIZATION SINCE 1990?
attackA_specs <- list(
  list(name = "A1_DeltaCI19_on_Clim19_biv",         fml = "Delta_CI_90_19 ~ climate_irt_2019", x = "climate_irt_2019"),
  list(name = "A2_DeltaCI19_on_Clim19_ctrlCI90",    fml = "Delta_CI_90_19 ~ climate_irt_2019 + CI_Gross_90", x = "climate_irt_2019"),
  list(name = "A3_DeltaCI19_on_Clim19_ctrlFull",    fml = "Delta_CI_90_19 ~ climate_irt_2019 + CI_Gross_90 + pol_2019 + factor(CensusRegion)", x = "climate_irt_2019"),
  list(name = "A4_DeltaCI19_on_dClim9919_ctrlCI90", fml = "Delta_CI_90_19 ~ d_clim_99_19 + CI_Gross_90", x = "d_clim_99_19"),
  list(name = "A5_DeltaCI20_on_Clim20_ctrlCI90",    fml = "Delta_CI_90_20 ~ climate_irt_2020 + CI_Gross_90", x = "climate_irt_2020"),
  list(name = "A6_DeltaCoal19_on_Clim19_biv",       fml = "Delta_Coal_90_19 ~ climate_irt_2019", x = "climate_irt_2019"),
  list(name = "A7_DeltaCoal19_on_Clim19_ctrlCoal90",fml = "Delta_Coal_90_19 ~ climate_irt_2019 + Coal_Elec_90", x = "climate_irt_2019"),
  list(name = "A8_DeltaCoal19_on_Clim19_ctrlFull",  fml = "Delta_Coal_90_19 ~ climate_irt_2019 + Coal_Elec_90 + pol_2019 + factor(CensusRegion)", x = "climate_irt_2019"),
  list(name = "A9_DeltaCI19_on_RPS19_ctrlCI90",     fml = "Delta_CI_90_19 ~ RPS_2019 + CI_Gross_90", x = "RPS_2019"),
  list(name = "A10_DeltaCI19_on_Mand19_ctrlCI90",   fml = "Delta_CI_90_19 ~ Mandate_2019 + CI_Gross_90", x = "Mandate_2019")
)

# Attack 3B: Non-Tautological 1973-Shock Identification (1970->1990 shock -> 2019/2020 CI controlling for 1970 CI!)
attackB_specs <- list(
  list(name = "B1_CI19_on_Oil70_ctrlCI70",            fml = "CI_Gross_2019 ~ Oil_Elec_70 + CI_Gross_70", x = "Oil_Elec_70"),
  list(name = "B2_CI19_on_Oil70_ctrlCI70_Ideol70",    fml = "CI_Gross_2019 ~ Oil_Elec_70 + CI_Gross_70 + pol_70 + cult_70", x = "Oil_Elec_70"),
  list(name = "B3_CI19_on_Oil70_ctrlCI70_Reg_Clim19", fml = "CI_Gross_2019 ~ Oil_Elec_70 + CI_Gross_70 + climate_irt_2019 + pol_2019 + factor(CensusRegion)", x = "Oil_Elec_70"),
  list(name = "B4_CI19_on_dNuc7090_ctrlCI70",         fml = "CI_Gross_2019 ~ d_Nuc_70_90 + CI_Gross_70", x = "d_Nuc_70_90"),
  list(name = "B5_CI19_on_dNuc7090_ctrlCI70_RegClim", fml = "CI_Gross_2019 ~ d_Nuc_70_90 + CI_Gross_70 + climate_irt_2019 + pol_2019 + factor(CensusRegion)", x = "d_Nuc_70_90"),
  list(name = "B6_CI19_on_dOil7090_ctrlCI70",         fml = "CI_Gross_2019 ~ d_Oil_70_90 + CI_Gross_70", x = "d_Oil_70_90"),
  list(name = "B7_CI19_on_dOil_dNuc_ctrlCI70_dNuc",   fml = "CI_Gross_2019 ~ d_Oil_70_90 + d_Nuc_70_90 + CI_Gross_70 + pol_70 + cult_70", x = "d_Nuc_70_90"),
  list(name = "B8_CI19_on_dCI7090_ctrlCI70",          fml = "CI_Gross_2019 ~ d_CI_70_90 + CI_Gross_70", x = "d_CI_70_90"),
  list(name = "B9_CI19_on_dCI7090_ctrlCI70_RegClim",  fml = "CI_Gross_2019 ~ d_CI_70_90 + CI_Gross_70 + climate_irt_2019 + pol_2019 + factor(CensusRegion)", x = "d_CI_70_90"),
  list(name = "B10_CI20_on_dCI7090_ctrlCI70_RegClim", fml = "CI_Gross_2020 ~ d_CI_70_90 + CI_Gross_70 + climate_irt_2020 + pol_2020 + factor(CensusRegion)", x = "d_CI_70_90"),
  list(name = "B11_CI20_on_dNuc7090_ctrlCI70_RegClim",fml = "CI_Gross_2020 ~ d_Nuc_70_90 + CI_Gross_70 + climate_irt_2020 + pol_2020 + factor(CensusRegion)", x = "d_Nuc_70_90")
)

run_attack_battery <- function(spec_list) {
  map_dfr(names(samples_cs), function(sp_name) {
    df_s <- samples_cs[[sp_name]]
    map_dfr(spec_list, function(sp) {
      # Skip Region FE for Holdout A small N if df tight
      if (grepl("CensusRegion", sp$fml) && nrow(df_s) <= 10) return(NULL)
      m <- feols(as.formula(sp$fml), data = df_s, vcov = "HC1")
      tibble(
        sample = sp_name, test = sp$name, term = sp$x,
        beta = coef(m)[sp$x], se = se(m)[sp$x], t = tstat(m)[sp$x], p = pvalue(m)[sp$x],
        r2 = fitstat(m, "r2")[[1]], n = nobs(m)
      )
    })
  })
}

attackA_df <- run_attack_battery(attackA_specs)
attackB_df <- run_attack_battery(attackB_specs)
write_csv(attackA_df, file.path(out_dir, "kill_x1_03_hostile_attackA_deltaCI.csv"))
write_csv(attackB_df, file.path(out_dir, "kill_x1_03_hostile_attackB_1973shock_ctrlCI70.csv"))

cat("\n--- HOSTILE ATTACK A: Residualized Post-1990 Decarbonization (Delta_CI_90_19 & Delta_Coal_90_19) ---\n")
print(attackA_df %>% filter(sample %in% c("1_Discovery_40", "2_HoldoutA_10", "3_HoldoutA_9_noHI", "4_Full_50", "5_Contig_48")) %>%
        mutate(across(where(is.double), ~round(., 4))), n = 50)

cat("\n--- HOSTILE ATTACK B: Non-Tautological 1973-Shock Identification (Controlling for 1970 CI!) ---\n")
print(attackB_df %>% filter(sample %in% c("1_Discovery_40", "2_HoldoutA_10", "3_HoldoutA_9_noHI", "4_Full_50", "5_Contig_48")) %>%
        mutate(across(where(is.double), ~round(., 4))), n = 55)

# ==============================================================================
# PART 4: FULL ROBUSTNESS BATTERY (50/50 LOSO, 4/4 LORO, B=500 RI, & sensemakr!)
# ==============================================================================
cat("\n================ PART 4: 50/50 LOSO, 4/4 LORO, B=500 RI, & sensemakr ================\n")

B <- 500

rob_specs <- list(
  list(name = "CS_CI90_to_CI2019_Full50",       df = "Full50",   fml = "CI_Gross_2019 ~ CI_Gross_90 + climate_irt_2019 + pol_2019 + factor(CensusRegion) + CoalProd_70", x = "CI_Gross_90",    bench = "pol_2019"),
  list(name = "CS_Clim19_to_CI2019_Full50",     df = "Full50",   fml = "CI_Gross_2019 ~ CI_Gross_90 + climate_irt_2019 + pol_2019 + factor(CensusRegion) + CoalProd_70", x = "climate_irt_2019", bench = "pol_2019"),
  list(name = "CS_CI90_to_CI2020_Full50",       df = "Full50",   fml = "CI_Gross_2020 ~ CI_Gross_90 + climate_irt_2020 + pol_2020 + factor(CensusRegion) + CoalProd_70", x = "CI_Gross_90",    bench = "pol_2020"),
  list(name = "CS_dCI7090_to_CI2019_ctrlCI70",  df = "Full50",   fml = "CI_Gross_2019 ~ d_CI_70_90 + CI_Gross_70 + climate_irt_2019 + pol_2019 + factor(CensusRegion)",  x = "d_CI_70_90",     bench = "CI_Gross_70"),
  list(name = "CS_dNuc7090_to_CI2019_ctrlCI70", df = "Full50",   fml = "CI_Gross_2019 ~ d_Nuc_70_90 + CI_Gross_70 + climate_irt_2019 + pol_2019 + factor(CensusRegion)", x = "d_Nuc_70_90",    bench = "CI_Gross_70"),
  list(name = "CS_Oil70_to_CI2019_ctrlCI70_C48",df = "Contig48", fml = "CI_Gross_2019 ~ Oil_Elec_70 + CI_Gross_70 + pol_70 + cult_70",                                    x = "Oil_Elec_70",    bench = "CI_Gross_70"),
  list(name = "CS_Oil70_to_PR90_Full50",        df = "Full50",   fml = "log_PR_90 ~ Oil_Elec_70 + pol_70 + cult_70",                                                      x = "Oil_Elec_70",    bench = "pol_70"),
  list(name = "CS_Oil70_to_EverDereg_Full50",   df = "Full50",   fml = "EverDereg ~ Oil_Elec_70 + pol_70 + cult_70",                                                      x = "Oil_Elec_70",    bench = "pol_70"),
  list(name = "CS_Oil70_to_EverDereg_Contig48", df = "Contig48", fml = "EverDereg ~ Oil_Elec_70 + pol_70 + cult_70",                                                      x = "Oil_Elec_70",    bench = "pol_70")
)

rob_out <- map_dfr(rob_specs, function(sp) {
  df_use <- if (sp$df == "Full50") cs else cs %>% filter(contiguous_48)
  sts <- sort(unique(df_use$State))
  fml <- as.formula(sp$fml)

  m_hc <- feols(fml, data = df_use, vcov = "HC1")
  b0 <- coef(m_hc)[sp$x]; se0 <- se(m_hc)[sp$x]; p0 <- pvalue(m_hc)[sp$x]

  # LOSO
  loso_v <- map_dfr(sts, function(st) {
    m <- feols(fml, data = df_use %>% filter(State != st), vcov = "HC1")
    tibble(st = st, b = coef(m)[sp$x], p = pvalue(m)[sp$x])
  })
  # LORO (remove Region FE if present when dropping a region - factor handles it automatically!)
  loro_v <- map_dfr(regions, function(rg) {
    m <- feols(fml, data = df_use %>% filter(CensusRegion != rg), vcov = "HC1")
    tibble(rg = rg, b = coef(m)[sp$x], p = pvalue(m)[sp$x])
  })
  # B=500 Freedman-Lane / residual permutation RI (permute treatment residual / raw treatment)
  # Use standard exact treatment permutation across states!
  ri_bs <- numeric(B)
  for (b in seq_len(B)) {
    df_p <- df_use
    df_p[[sp$x]] <- sample(df_p[[sp$x]])
    ri_bs[b] <- coef(lm(fml, data = df_p))[sp$x]
  }
  ri_p <- (1 + sum(abs(ri_bs) >= abs(b0))) / (B + 1)

  # sensemakr
  m_lm <- lm(fml, data = df_use)
  sm <- tryCatch(
    sensemakr(model = m_lm, treatment = sp$x, benchmark_covariates = sp$bench, kd = 1),
    error = function(e) NULL
  )
  rv_q  <- if (!is.null(sm)) as.numeric(sm$sensitivity_stats$rv_q) else NA_real_
  rv_qa <- if (!is.null(sm)) as.numeric(sm$sensitivity_stats$rv_qa) else NA_real_
  r2yd  <- if (!is.null(sm)) as.numeric(sm$sensitivity_stats$r2yd.x) else NA_real_

  tibble(
    spec = sp$name, term = sp$x, n = nrow(df_use),
    beta = b0, se = se0, p = p0,
    loso_min_b = min(loso_v$b), loso_max_b = max(loso_v$b),
    loso_pct_p05 = 100 * mean(loso_v$p < 0.05), loso_worst = loso_v$st[which.max(loso_v$p)], loso_max_p = max(loso_v$p),
    loro_min_b = min(loro_v$b), loro_max_b = max(loro_v$b),
    loro_pct_p05 = 100 * mean(loro_v$p < 0.05), loro_worst = loro_v$rg[which.max(loro_v$p)], loro_max_p = max(loro_v$p),
    ri_p_500 = ri_p, partial_r2 = r2yd, rv_q1 = rv_q, rv_q1_a05 = rv_qa
  )
})

# Add Border-Pair 107 LOSO (48 states), LORO (4 regions), RI (B=500 state-level permutation!), and sensemakr!
bdr_rob_specs <- list(
  list(name = "BDR107_CI90_to_CI2019",       fml = "d_CI_2019 ~ d_CI_90 + d_clim_2019 + d_pol_2019 + d_CoalProd_70", x = "d_CI_90",      st_x = "CI_Gross_90", bench = "d_pol_2019"),
  list(name = "BDR107_dCI7090_to_CI2019",    fml = "d_CI_2019 ~ d_dCI_70_90 + d_CI_70 + d_clim_2019 + d_pol_2019 + d_CoalProd_70", x = "d_dCI_70_90", st_x = "d_CI_70_90", bench = "d_CI_70"),
  list(name = "BDR107_dNuc7090_to_CI2019",   fml = "d_CI_2019 ~ d_dNuc_70_90 + d_CI_70 + d_clim_2019 + d_pol_2019 + d_CoalProd_70", x = "d_dNuc_70_90", st_x = "d_Nuc_70_90", bench = "d_CI_70"),
  list(name = "BDR107_Oil70_to_PR90",        fml = "d_PR_90 ~ d_Oil_70 + d_pol_70 + d_cult_70",                      x = "d_Oil_70",     st_x = "Oil_Elec_70", bench = "d_pol_70"),
  list(name = "BDR107_Oil70_to_EverDereg",   fml = "d_EverDereg ~ d_Oil_70 + d_pol_70 + d_cult_70",                  x = "d_Oil_70",     st_x = "Oil_Elec_70", bench = "d_pol_70")
)

cs48 <- cs %>% filter(contiguous_48)
idx1 <- match(borders$State1, cs48$State)
idx2 <- match(borders$State2, cs48$State)

bdr_rob_out <- map_dfr(bdr_rob_specs, function(sp) {
  fml <- as.formula(sp$fml)
  m0 <- feols(fml, data = b_cs, cluster = ~State1 + State2)
  b0 <- coef(m0)[sp$x]; se0 <- se(m0)[sp$x]; p0 <- pvalue(m0)[sp$x]

  loso_v <- map_dfr(c48_states, function(st) {
    m <- feols(fml, data = b_cs %>% filter(State1 != st, State2 != st), cluster = ~State1 + State2)
    tibble(st = st, b = coef(m)[sp$x], p = pvalue(m)[sp$x])
  })
  loro_v <- map_dfr(regions, function(rg) {
    m <- feols(fml, data = b_cs %>% filter(CensusRegion_1 != rg, CensusRegion_2 != rg), cluster = ~State1 + State2)
    tibble(rg = rg, b = coef(m)[sp$x], p = pvalue(m)[sp$x])
  })
  # State-level permutation RI (preserves border graph structure!)
  x_st <- cs48[[sp$st_x]]
  ri_bs <- numeric(B)
  for (b in seq_len(B)) {
    xp <- sample(x_st)
    df_p <- b_cs
    df_p[[sp$x]] <- xp[idx1] - xp[idx2]
    ri_bs[b] <- coef(lm(fml, data = df_p))[sp$x]
  }
  ri_p <- (1 + sum(abs(ri_bs) >= abs(b0))) / (B + 1)

  m_lm <- lm(fml, data = b_cs)
  sm <- tryCatch(sensemakr(model = m_lm, treatment = sp$x, benchmark_covariates = sp$bench, kd = 1), error = function(e) NULL)
  rv_q  <- if (!is.null(sm)) as.numeric(sm$sensitivity_stats$rv_q) else NA_real_
  rv_qa <- if (!is.null(sm)) as.numeric(sm$sensitivity_stats$rv_qa) else NA_real_
  r2yd  <- if (!is.null(sm)) as.numeric(sm$sensitivity_stats$r2yd.x) else NA_real_

  tibble(
    spec = sp$name, term = sp$x, n = nrow(b_cs),
    beta = b0, se = se0, p = p0,
    loso_min_b = min(loso_v$b), loso_max_b = max(loso_v$b),
    loso_pct_p05 = 100 * mean(loso_v$p < 0.05), loso_worst = loso_v$st[which.max(loso_v$p)], loso_max_p = max(loso_v$p),
    loro_min_b = min(loro_v$b), loro_max_b = max(loro_v$b),
    loro_pct_p05 = 100 * mean(loro_v$p < 0.05), loro_worst = loro_v$rg[which.max(loro_v$p)], loro_max_p = max(loro_v$p),
    ri_p_500 = ri_p, partial_r2 = r2yd, rv_q1 = rv_q, rv_q1_a05 = rv_qa
  )
})

rob_all <- bind_rows(rob_out, bdr_rob_out)
write_csv(rob_all, file.path(out_dir, "kill_x1_03_lockin_loso_loro_ri_sensemakr.csv"))
print(rob_all %>% mutate(across(where(is.double), ~round(., 4))), n = 20)
