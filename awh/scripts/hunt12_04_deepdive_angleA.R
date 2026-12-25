#!/usr/bin/env Rscript
# Hunt 12 - Step 4: Deep Forensics & Stress-Testing of Angle A
# 1. 2x2 Shift-Share / Counterfactual Decomposition of the 50-Year Carbon & Price Realignment (1970-2016)
#    (Overall, Within-Region, and across 72 Discovery Border Pairs!)
# 2. 1973 OPEC Oil-Shock Event Study (Oil_Elec_70 x Year, ref = 1972) on Fuels, Carbon, Prices, Ideology
# 3. 1970-1990 Infrastructure Lock-In -> 2000-2016 Climate Policy, Deregulation, & Carbon Intensity
#    (Cross-section, 72 Discovery Border Pairs, LOSO, and Explanatory Power R^2 Horse-Race!)
# 4. Stress-test of 1970-1989 TWFE (mass_econ_con_est -> Coal_Share_Elec): Leads, Lags, Trends, Borders, LOSO.
# STRICT DISCOVERY LOCK: 40 Discovery states, Year <= 2016 ONLY.

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 150)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir   <- file.path(repo_root, "awh/outputs")

panel <- readRDS(file.path(out_dir, "hunt12_panel_1970_2016_disc.rds"))
borders <- read_csv(file.path(repo_root, "awh/data_cache/state_borders.csv"), show_col_types = FALSE)
disc_states <- unique(panel$State)
stopifnot(length(disc_states) == 40, max(panel$Year) == 2016)
disc_borders <- borders %>% filter(State1 %in% disc_states, State2 %in% disc_states)
stopifnot(nrow(disc_borders) == 72)

panel <- panel %>%
  mutate(
    TETCB_Gross = TETCB - ELISB,
    CarbonIntensity_Gross = CO2_MMT / (TETCB_Gross / 1000),
    log_CI_Gross = log(CarbonIntensity_Gross),
    Coal_Share_Gross = CLTCB / TETCB_Gross,
    log_PR_ESTCD = ifelse(PR_ESTCD > 0, log(PR_ESTCD), NA_real_),
    log_PR_ESICD = ifelse(PR_ESICD > 0, log(PR_ESICD), NA_real_)
  ) %>%
  arrange(State, Year)

# Attach 1970 and 1990 fixed baselines to every year
base70 <- panel %>%
  filter(Year == 1970) %>%
  select(State,
         pol_70 = policy_updated, cult_70 = mass_cult_con_est, econ_70 = mass_econ_con_est,
         CI_70 = CarbonIntensity_Gross, Coal_Elec_70 = Coal_Share_Elec,
         Oil_Elec_70 = Oil_Share_Elec, Gas_Elec_70 = Gas_Share_Elec,
         Nuc_Elec_70 = Nuc_Share_Elec, PR_70 = log_PR_ESTCD,
         IndCoal_70 = IndCoal_Share_Ind, NetImp_70 = NetElecImport_Share,
         CoalProd_70 = CoalProd_Share_Cons, FossilProd_70 = FossilProd_Share_Cons)

base90 <- panel %>%
  filter(Year == 1990) %>%
  select(State,
         pol_90 = policy_updated, cult_90 = mass_cult_con_est, econ_90 = mass_econ_con_est,
         CI_90 = CarbonIntensity_Gross, Coal_Elec_90 = Coal_Share_Elec,
         Oil_Elec_90 = Oil_Share_Elec, Gas_Elec_90 = Gas_Share_Elec,
         Nuc_Elec_90 = Nuc_Share_Elec, PR_90 = log_PR_ESTCD,
         IndCoal_90 = IndCoal_Share_Ind, NetImp_90 = NetElecImport_Share)

p <- panel %>%
  left_join(base70, by = "State") %>%
  left_join(base90, by = "State")

# ==============================================================================
# PART 1: 2x2 SHIFT-SHARE DECOMPOSITION (Infrastructure Divergence vs Political Realignment)
# ==============================================================================
cat("\n================ A-DECOMP: Infrastructure vs Political Realignment (1970-2016) ================\n")
decomp_vars <- tribble(
  ~yvar,                  ~y70,          ~y90,
  "CarbonIntensity_Gross","CI_70",       "CI_90",
  "Coal_Share_Elec",      "Coal_Elec_70","Coal_Elec_90",
  "Oil_Share_Elec",       "Oil_Elec_70", "Oil_Elec_90",
  "Nuc_Share_Elec",       "Nuc_Elec_70", "Nuc_Elec_90",
  "Gas_Share_Elec",       "Gas_Elec_70", "Gas_Elec_90",
  "log_PR_ESTCD",         "PR_70",       "PR_90",
  "IndCoal_Share_Ind",    "IndCoal_70",  "IndCoal_90",
  "NetElecImport_Share",  "NetImp_70",   "NetImp_90"
)

ideol_vars <- tribble(
  ~xvar,              ~x70,      ~x90,
  "policy_updated",   "pol_70",  "pol_90",
  "mass_cult_con_est","cult_70", "cult_90",
  "mass_econ_con_est","econ_70", "econ_90"
)

# Helper for within-region residualized correlation
resid_cor <- function(x, y, reg) {
  ok <- !is.na(x) & !is.na(y)
  if (sum(ok) < 15) return(NA_real_)
  rx <- resid(lm(x[ok] ~ factor(reg[ok])))
  ry <- resid(lm(y[ok] ~ factor(reg[ok])))
  if (sd(rx) == 0 || sd(ry) == 0) return(NA_real_)
  cor(rx, ry)
}

decomp_rows <- list()
for (yr in 1970:2016) {
  sub <- p %>% filter(Year == yr)
  # Build 72 border-pair differences for this year
  b_sub <- disc_borders %>%
    left_join(sub, by = c("State1" = "State")) %>%
    left_join(sub, by = c("State2" = "State"), suffix = c("_1", "_2"))

  for (i in seq_len(nrow(ideol_vars))) {
    xv <- ideol_vars$xvar[i]; x70 <- ideol_vars$x70[i]
    for (j in seq_len(nrow(decomp_vars))) {
      yv <- decomp_vars$yvar[j]; y70 <- decomp_vars$y70[j]; y90 <- decomp_vars$y90[j]

      r_act     <- cor(sub[[xv]],  sub[[yv]],  use = "complete.obs")
      r_infra   <- cor(sub[[x70]], sub[[yv]],  use = "complete.obs")  # Fix 1970 ideology, move energy
      r_pol70   <- cor(sub[[xv]],  sub[[y70]], use = "complete.obs")  # Fix 1970 energy, move ideology
      r_pol90   <- cor(sub[[xv]],  sub[[y90]], use = "complete.obs")  # Fix 1990 energy, move ideology

      r_act_reg   <- resid_cor(sub[[xv]],  sub[[yv]],  sub$CensusRegion)
      r_infra_reg <- resid_cor(sub[[x70]], sub[[yv]],  sub$CensusRegion)
      r_pol70_reg <- resid_cor(sub[[xv]],  sub[[y70]], sub$CensusRegion)
      r_pol90_reg <- resid_cor(sub[[xv]],  sub[[y90]], sub$CensusRegion)

      # 72 Border-pair difference correlations
      dx_act <- b_sub[[paste0(xv, "_1")]]  - b_sub[[paste0(xv, "_2")]]
      dx_70  <- b_sub[[paste0(x70, "_1")]] - b_sub[[paste0(x70, "_2")]]
      dy_act <- b_sub[[paste0(yv, "_1")]]  - b_sub[[paste0(yv, "_2")]]
      dy_70  <- b_sub[[paste0(y70, "_1")]] - b_sub[[paste0(y70, "_2")]]
      dy_90  <- b_sub[[paste0(y90, "_1")]] - b_sub[[paste0(y90, "_2")]]

      r_b_act   <- cor(dx_act, dy_act, use = "complete.obs")
      r_b_infra <- cor(dx_70,  dy_act, use = "complete.obs")
      r_b_pol70 <- cor(dx_act, dy_70,  use = "complete.obs")
      r_b_pol90 <- cor(dx_act, dy_90,  use = "complete.obs")

      decomp_rows[[length(decomp_rows) + 1]] <- tibble(
        Year = yr, ideol = xv, outcome = yv,
        r_actual = r_act, r_infra_only = r_infra, r_pol_on_70 = r_pol70, r_pol_on_90 = r_pol90,
        r_reg_actual = r_act_reg, r_reg_infra = r_infra_reg, r_reg_pol70 = r_pol70_reg, r_reg_pol90 = r_pol90_reg,
        r_bdr_actual = r_b_act, r_bdr_infra = r_b_infra, r_bdr_pol70 = r_b_pol70, r_bdr_pol90 = r_b_pol90
      )
    }
  }
}

decomp_df <- bind_rows(decomp_rows)
write_csv(decomp_df, file.path(out_dir, "hunt12_angleA_decomp_full.csv"))

for (iv in c("policy_updated", "mass_cult_con_est")) {
  cat("\n--- 2x2 Decomposition for", iv, "(Benchmark Years) ---\n")
  print(decomp_df %>%
          filter(ideol == iv, Year %in% c(1970, 1980, 1990, 2000, 2010, 2016),
                 outcome %in% c("CarbonIntensity_Gross", "Coal_Share_Elec", "log_PR_ESTCD")) %>%
          select(outcome, Year, r_actual, r_infra_only, r_pol_on_70, r_pol_on_90, r_reg_actual, r_bdr_actual) %>%
          arrange(outcome, Year) %>%
          mutate(across(where(is.double), ~round(., 3))), n = 30)
}

# ==============================================================================
# PART 2: 1973 OPEC OIL-SHOCK EVENT STUDY (Oil_Elec_70 x Year, ref = 1972)
# ==============================================================================
cat("\n================ A-EVENT: 1973 Oil-Shock Exposure (Oil_Elec_70) x Year (ref=1972) ================\n")
# Test both State + Year FE and State + Region x Year FE!
# Also bin into 5-year periods (1970-72 ref, 1973-75, 1976-80, 1981-85, 1986-90, 1991-95, 1996-00, 2001-05, 2006-10, 2011-16)
p_es <- p %>%
  mutate(
    era_bin = case_when(
      Year <= 1972 ~ "0_1970_72_Pre",
      Year <= 1975 ~ "1_1973_75_OPEC1",
      Year <= 1980 ~ "2_1976_80_OPEC2",
      Year <= 1985 ~ "3_1981_85_Fork",
      Year <= 1990 ~ "4_1986_90_LockIn",
      Year <= 1995 ~ "5_1991_95_PreDereg",
      Year <= 2000 ~ "6_1996_00_Dereg",
      Year <= 2005 ~ "7_2001_05_EarlyClim",
      Year <= 2010 ~ "8_2006_10_PeakClim",
      TRUE         ~ "9_2011_16_LateClim"
    )
  )

es_outcomes <- c("Oil_Share_Elec", "Nuc_Share_Elec", "Coal_Share_Elec", "Gas_Share_Elec",
                 "CarbonIntensity_Gross", "log_PR_ESTCD", "NetElecImport_Share",
                 "policy_updated", "policy_updated_economic", "policy_updated_social",
                 "mass_cult_con_est", "mass_econ_con_est")

es_rows <- list()
for (yv in es_outcomes) {
  m1 <- feols(as.formula(paste0(yv, " ~ i(era_bin, Oil_Elec_70, ref = '0_1970_72_Pre') | State + Year")),
              data = p_es, cluster = ~State)
  m2 <- feols(as.formula(paste0(yv, " ~ i(era_bin, Oil_Elec_70, ref = '0_1970_72_Pre') | State + CensusRegion^Year")),
              data = p_es, cluster = ~State)
  t1 <- tibble(term = names(coef(m1)), b_twfe = as.numeric(coef(m1)), se_twfe = as.numeric(se(m1)), p_twfe = as.numeric(pvalue(m1)))
  t2 <- tibble(term = names(coef(m2)), b_regyr = as.numeric(coef(m2)), se_regyr = as.numeric(se(m2)), p_regyr = as.numeric(pvalue(m2)))
  es_rows[[length(es_rows) + 1]] <- left_join(t1, t2, by = "term") %>%
    mutate(outcome = yv, era = sub("era_bin::(.*):Oil_Elec_70", "\\1", term)) %>%
    select(outcome, era, b_twfe, se_twfe, p_twfe, b_regyr, se_regyr, p_regyr)
}
es_df <- bind_rows(es_rows)
write_csv(es_df, file.path(out_dir, "hunt12_angleA_oilshock_eventstudy.csv"))

cat("1973 Oil-Shock Event Study (Key Eras: 1981-85, 1986-90, 1996-00, 2011-16):\n")
print(es_df %>%
        filter(era %in% c("1_1973_75_OPEC1", "3_1981_85_Fork", "4_1986_90_LockIn", "6_1996_00_Dereg", "9_2011_16_LateClim")) %>%
        mutate(across(where(is.double), ~round(., 4))), n = 65)

# ==============================================================================
# PART 3: R^2 HORSE-RACE & BORDER-PAIR + LOSO LOCK-IN TESTS (1970/1990 -> 2015)
# ==============================================================================
cat("\n================ A-LOCKIN: Variance Decomposition, Border Pairs, & LOSO ================\n")
cs <- read_csv(file.path(out_dir, "hunt12_angleA3_cross_section_40states.csv"), show_col_types = FALSE) %>%
  mutate(
    log_PR_70 = log(PR_ESTCD_70),
    log_PR_90 = log(PR_ESTCD_90),
    log_PR_00 = log(PR_ESTCD_00)
  )

# Add 2015 electricity price & 2015 coal share
cs15_extra <- panel %>%
  filter(Year %in% 2014:2016) %>%
  group_by(State) %>%
  summarise(
    Coal_Elec_2015 = mean(Coal_Share_Elec, na.rm = TRUE),
    Nuc_Elec_2015  = mean(Nuc_Share_Elec, na.rm = TRUE),
    log_PR_2015    = mean(log_PR_ESTCD, na.rm = TRUE),
    .groups = "drop"
  )
cs <- cs %>% left_join(cs15_extra, by = "State")

# Horse race: What explains 2015 CarbonIntensity_Gross & 2015 Coal_Share_Elec & 2015 Price?
# Compare R^2 of: (a) 1970 infra, (b) 1990 infra (post-oil-shock), (c) 2015 climate_irt + Mandates + RPS, (d) 2015 ideology, (e) 1990 infra + 2015 climate policy!
hr_specs <- list(
  "1_Infra_1970_only"        = "Oil_Elec_70 + Coal_Elec_70 + Nuc_Elec_70 + Hydro_Elec_70",
  "2_Infra_1990_only"        = "Coal_Elec_90 + Nuc_Elec_90 + Oil_Elec_90 + CI_Gross_90",
  "3_ClimatePolicy_2015_only"= "climate_irt_2015 + Mandate_2015 + RPS_2015",
  "4_Ideology_2015_only"     = "pol_2015 + cult_2015 + econ_2015",
  "5_Region_only"            = "factor(CensusRegion)",
  "6_Infra1990_plus_ClimPol" = "Coal_Elec_90 + Nuc_Elec_90 + Oil_Elec_90 + CI_Gross_90 + climate_irt_2015 + Mandate_2015 + RPS_2015",
  "7_Infra1990_plus_AllPol"  = "Coal_Elec_90 + Nuc_Elec_90 + Oil_Elec_90 + CI_Gross_90 + climate_irt_2015 + pol_2015 + factor(CensusRegion)"
)

hr_rows <- list()
for (yv in c("CI_Gross_2015", "Coal_Elec_2015", "log_PR_2015")) {
  for (sn in names(hr_specs)) {
    m <- lm(as.formula(paste0(yv, " ~ ", hr_specs[[sn]])), data = cs)
    s <- summary(m)
    hr_rows[[length(hr_rows) + 1]] <- tibble(
      outcome = yv, spec = sn, r2 = s$r.squared, adj_r2 = s$adj.r.squared, n = nobs(m)
    )
  }
}
hr_df <- bind_rows(hr_rows)
write_csv(hr_df, file.path(out_dir, "hunt12_angleA_r2_horserace.csv"))
cat("\n--- R^2 Horse-Race: 1990 Post-Oil-Shock Lock-In vs Modern Climate Policy ---\n")
print(hr_df %>% mutate(across(where(is.double), ~round(., 4))), n = 30)

# Border-pair cross-sectional tests (72 Discovery border pairs, two-way clustered on State1 + State2!)
b_cs <- disc_borders %>%
  left_join(cs, by = c("State1" = "State")) %>%
  left_join(cs, by = c("State2" = "State"), suffix = c("_1", "_2")) %>%
  mutate(
    d_Oil_70      = Oil_Elec_70_1 - Oil_Elec_70_2,
    d_dNuc_70_90  = d_Nuc_70_90_1 - d_Nuc_70_90_2,
    d_Coal_90     = Coal_Elec_90_1 - Coal_Elec_90_2,
    d_CI_90       = CI_Gross_90_1 - CI_Gross_90_2,
    d_CI_2015     = CI_Gross_2015_1 - CI_Gross_2015_2,
    d_Coal_2015   = Coal_Elec_2015_1 - Coal_Elec_2015_2,
    d_PR_90       = log_PR_90_1 - log_PR_90_2,
    d_PR_2015     = log_PR_2015_1 - log_PR_2015_2,
    d_clim_mean   = climate_irt_mean_1 - climate_irt_mean_2,
    d_clim_2015   = climate_irt_2015_1 - climate_irt_2015_2,
    d_EverDereg   = EverDereg_1 - EverDereg_2,
    d_pol_70      = pol_70_1 - pol_70_2,
    d_pol_00      = pol_00_1 - pol_00_2,
    d_pol_2015    = pol_2015_1 - pol_2015_2,
    d_cult_70     = cult_70_1 - cult_70_2,
    d_cult_00     = cult_00_1 - cult_00_2,
    d_cult_2015   = cult_2015_1 - cult_2015_2,
    d_CoalProd_70 = CoalProd_70_1 - CoalProd_70_2
  )

bdr_tests <- list(
  list(name = "BDR_CI90_to_CI2015_ctrlAll",       fml = "d_CI_2015 ~ d_CI_90 + d_clim_2015 + d_pol_2015 + d_CoalProd_70", x = "d_CI_90"),
  list(name = "BDR_Clim2015_to_CI2015_ctrlCI90",  fml = "d_CI_2015 ~ d_CI_90 + d_clim_2015 + d_pol_2015 + d_CoalProd_70", x = "d_clim_2015"),
  list(name = "BDR_Coal90_to_CI2015_ctrlAll",     fml = "d_CI_2015 ~ d_Coal_90 + d_clim_2015 + d_pol_2015 + d_CoalProd_70", x = "d_Coal_90"),
  list(name = "BDR_dNuc7090_to_CI2015_ctrlAll",   fml = "d_CI_2015 ~ d_dNuc_70_90 + d_clim_2015 + d_pol_2015 + d_CoalProd_70", x = "d_dNuc_70_90"),
  list(name = "BDR_Oil70_to_ClimMean_ctrl70",     fml = "d_clim_mean ~ d_Oil_70 + d_pol_70 + d_cult_70", x = "d_Oil_70"),
  list(name = "BDR_Oil70_to_ClimMean_ctrl70_00",  fml = "d_clim_mean ~ d_Oil_70 + d_pol_70 + d_pol_00 + d_cult_00", x = "d_Oil_70"),
  list(name = "BDR_Oil70_to_EverDereg_ctrl70",    fml = "d_EverDereg ~ d_Oil_70 + d_pol_70 + d_cult_70", x = "d_Oil_70"),
  list(name = "BDR_Oil70_to_PR90_ctrl70",         fml = "d_PR_90 ~ d_Oil_70 + d_pol_70 + d_cult_70", x = "d_Oil_70"),
  list(name = "BDR_PR90_to_PR2015_ctrlClimPol",   fml = "d_PR_2015 ~ d_PR_90 + d_clim_2015 + d_pol_2015", x = "d_PR_90")
)

bdr_rows <- map_dfr(bdr_tests, function(tt) {
  m <- feols(as.formula(tt$fml), data = b_cs, cluster = ~State1 + State2)
  tibble(
    test = tt$name, term = tt$x,
    beta = coef(m)[tt$x], se = se(m)[tt$x], t = tstat(m)[tt$x], p = pvalue(m)[tt$x],
    r2 = fitstat(m, "r2")[[1]], n_pairs = nobs(m)
  )
})
write_csv(bdr_rows, file.path(out_dir, "hunt12_angleA_borderpairs_lockin.csv"))
cat("\n--- 72 Discovery Border-Pair Tests of 1970/1990 Lock-In ---\n")
print(bdr_rows %>% mutate(across(where(is.double), ~round(., 4))), n = 20)

# LOSO for key Angle A results (40 Discovery states)
loso_specs <- list(
  list(name = "CI90_to_CI2015_strict", fml = "CI_Gross_2015 ~ CI_Gross_90 + climate_irt_2015 + pol_2015 + factor(CensusRegion) + CoalProd_70", x = "CI_Gross_90"),
  list(name = "Clim2015_to_CI2015_ctrlCI90", fml = "CI_Gross_2015 ~ CI_Gross_90 + climate_irt_2015 + pol_2015 + factor(CensusRegion) + CoalProd_70", x = "climate_irt_2015"),
  list(name = "dNuc7090_to_CI2015_strict", fml = "CI_Gross_2015 ~ d_Nuc_70_90 + pol_70 + pol_00 + cult_00 + econ_00 + factor(CensusRegion)", x = "d_Nuc_70_90"),
  list(name = "Oil70_to_EverDereg_ctrl70", fml = "EverDereg ~ Oil_Elec_70 + pol_70 + cult_70 + econ_70", x = "Oil_Elec_70"),
  list(name = "Oil70_to_ClimMean_ctrl70", fml = "climate_irt_mean ~ Oil_Elec_70 + pol_70 + cult_70 + econ_70", x = "Oil_Elec_70")
)

loso_rows <- map_dfr(loso_specs, function(sp) {
  vals <- map_dfr(disc_states, function(st) {
    m <- feols(as.formula(sp$fml), data = cs %>% filter(State != st), vcov = "HC1")
    tibble(dropped = st, beta = coef(m)[sp$x], p = pvalue(m)[sp$x])
  })
  tibble(
    spec = sp$name,
    min_beta = min(vals$beta), max_beta = max(vals$beta),
    max_p = max(vals$p), pct_p05 = mean(vals$p < 0.05) * 100,
    worst_state = vals$dropped[which.max(vals$p)]
  )
})
write_csv(loso_rows, file.path(out_dir, "hunt12_angleA_loso.csv"))
cat("\n--- Angle A LOSO Summary (40 Discovery States) ---\n")
print(loso_rows %>% mutate(across(where(is.double), ~round(., 4))))

# ==============================================================================
# PART 4: STRESS-TEST OF 1970-1989 TWFE (mass_econ_con_est -> Coal_Share_Elec & log_CO2)
# ==============================================================================
cat("\n================ A4: Stress-Test 1970-1989 mass_econ_con_est -> Coal_Share_Elec ================\n")
p70_89 <- p %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    econ_lead1 = lead(mass_econ_con_est, 1),
    econ_lead2 = lead(mass_econ_con_est, 2),
    econ_lag1  = lag(mass_econ_con_est, 1),
    econ_lag2  = lag(mass_econ_con_est, 2)
  ) %>%
  ungroup() %>%
  filter(Year >= 1970, Year <= 1989)

m_twfe  <- feols(Coal_Share_Elec ~ mass_econ_con_est | State + Year, data = p70_89, cluster = ~State)
m_regyr <- feols(Coal_Share_Elec ~ mass_econ_con_est | State + CensusRegion^Year, data = p70_89, cluster = ~State)
m_trend <- feols(Coal_Share_Elec ~ mass_econ_con_est | State[Year] + Year, data = p70_89, cluster = ~State)
m_lead1 <- feols(Coal_Share_Elec ~ mass_econ_con_est + econ_lead1 | State + Year, data = p70_89, cluster = ~State)
m_lead2 <- feols(Coal_Share_Elec ~ mass_econ_con_est + econ_lead2 | State + Year, data = p70_89, cluster = ~State)
m_rev   <- feols(mass_econ_con_est ~ Coal_Share_Elec | State + Year, data = p70_89, cluster = ~State)

# 72 border pairs 1970-1989
b70_89 <- disc_borders %>%
  inner_join(p70_89 %>% select(State, Year, Coal_Share_Elec, mass_econ_con_est), by = c("State1" = "State"), relationship = "many-to-many") %>%
  inner_join(p70_89 %>% select(State, Year, Coal_Share_Elec, mass_econ_con_est), by = c("State2" = "State", "Year" = "Year"), suffix = c("_1", "_2")) %>%
  mutate(d_coal = Coal_Share_Elec_1 - Coal_Share_Elec_2, d_econ = mass_econ_con_est_1 - mass_econ_con_est_2)
m_bdr <- feols(d_coal ~ d_econ | PairID + Year, data = b70_89, cluster = ~State1 + State2)

a4_tbl <- tibble(
  spec = c("TWFE", "Region_x_Year", "State_Trend", "Lead1_curr", "Lead1_lead", "Lead2_curr", "Lead2_lead", "BorderPairs_72"),
  beta = c(coef(m_twfe)[1], coef(m_regyr)[1], coef(m_trend)[1],
           coef(m_lead1)["mass_econ_con_est"], coef(m_lead1)["econ_lead1"],
           coef(m_lead2)["mass_econ_con_est"], coef(m_lead2)["econ_lead2"], coef(m_bdr)[1]),
  se   = c(se(m_twfe)[1], se(m_regyr)[1], se(m_trend)[1],
           se(m_lead1)["mass_econ_con_est"], se(m_lead1)["econ_lead1"],
           se(m_lead2)["mass_econ_con_est"], se(m_lead2)["econ_lead2"], se(m_bdr)[1]),
  p    = c(pvalue(m_twfe)[1], pvalue(m_regyr)[1], pvalue(m_trend)[1],
           pvalue(m_lead1)["mass_econ_con_est"], pvalue(m_lead1)["econ_lead1"],
           pvalue(m_lead2)["mass_econ_con_est"], pvalue(m_lead2)["econ_lead2"], pvalue(m_bdr)[1])
)
write_csv(a4_tbl, file.path(out_dir, "hunt12_angleA4_econ_coal_1970_89_stress.csv"))
print(a4_tbl %>% mutate(across(where(is.double), ~round(., 4))))
