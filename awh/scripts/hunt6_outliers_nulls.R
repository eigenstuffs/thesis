#!/usr/bin/env Rscript
# ==============================================================================
# AWH (APSR Win Hunt) - Hunter 6: Outliers, Distributions, & Surprising Nulls
# STRICT HOLDOUT RULE: in_discovery == TRUE ONLY (40 states, 1998-2016, N=760)
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(splines)
})

options(scipen = 999, width = 160)

repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir   <- file.path(repo_root, "awh/outputs")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

raw_panel <- readRDS(file.path(repo_root, "awh/data_cache/master_panel.rds"))

# STRICT HOLDOUT FILTER
disc <- raw_panel %>%
  filter(in_discovery == TRUE) %>%
  arrange(State, Year)

stopifnot(
  nrow(disc) == 760,
  length(unique(disc$State)) == 40,
  min(disc$Year) == 1998,
  max(disc$Year) == 2016,
  !any(disc$holdout_state, na.rm = TRUE),
  !any(disc$holdout_wave, na.rm = TRUE)
)

# Add derived transforms and 1-year lags for policy variables (computed strictly within discovery!)
disc <- disc %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    log_EPC          = log(EmissionsPerCapita_tCO2),
    log_CI           = log(CarbonIntensity_kg_per_MMBtu),
    log_EI           = log(EnergyIntensity_kBtu_per_2012USD),
    log_ElecCO2      = log(Elec_CO2_pc),
    log_NonElecCO2   = log(NonElec_CO2_pc),
    log_RGDPpc       = log(RealGDPPerCapita_2012USD),
    log_ElecPrice    = log(ElecPrice_cents_kWh),
    log_JobsPC       = log(JobsPerCapita),
    log_WagesPW      = log(WagesPerWorker),
    RPS_binding_lag1 = lag(RPS_binding, 1),
    RPS_binding_lag2 = lag(RPS_binding, 2),
    EERS_target_lag1 = lag(EERS_target, 1),
    GasTax_lag1      = lag(GasTax, 1),
    Pol_Mandate_lag1 = lag(Pol_MandateCount, 1),
    Pol_Clean_lag1   = lag(Pol_CleanBinaryCount_Balanced, 1),
    ElecPrice_lag1   = lag(ElecPrice_cents_kWh, 1)
  ) %>%
  ungroup()

cat("==============================================================================\n")
cat("HUNTER 6: OUTLIERS, DISTRIBUTIONS, & SURPRISING NULLS (DISCOVERY: 40x19=760)\n")
cat("==============================================================================\n\n")

# ==============================================================================
# SECTION 0: DESCRIPTIVES FIRST — MISSINGNESS YEARS & EXTREME STATE ANATOMY
# ==============================================================================
cat("--- SECTION 0: MISSINGNESS PATTERN & EXTREME STATE ANATOMY ---\n")

check_miss_vars <- c("Ideology", "Polarization", "UnifiedRep", "climate_irt", "climate_irt_lag1",
                     "RPS_binding", "EERS_target", "GasTax", "ElecPrice_cents_kWh",
                     "JobsPerCapita", "WagesPerWorker", "Emp_Mining_Share",
                     "Emp_Utilities_Share", "Emp_Manufacturing_Share", "GDP_OilGas_Share")

miss_summary <- map_dfr(check_miss_vars, function(v) {
  na_rows <- disc %>% filter(is.na(.data[[v]]))
  tibble(
    var = v,
    n_na = nrow(na_rows),
    na_years = paste(sort(unique(na_rows$Year)), collapse = ","),
    na_states = if (length(unique(na_rows$State)) <= 10) paste(sort(unique(na_rows$State)), collapse = ",") else paste0(length(unique(na_rows$State)), " states")
  )
})
print(miss_summary, n = 30)

cat("\nExtreme states on key outcomes & treatments (discovery means & within-state SD):\n")
state_anatomy <- disc %>%
  group_by(State) %>%
  summarise(
    Base_Ideo   = first(Base_Ideology),
    mean_Ideo   = mean(Ideology, na.rm = TRUE),
    sd_Ideo     = sd(Ideology, na.rm = TRUE),
    mean_Pol    = mean(Polarization, na.rm = TRUE),
    sd_Pol      = sd(Polarization, na.rm = TRUE),
    mean_IRT    = mean(climate_irt, na.rm = TRUE),
    sd_IRT      = sd(climate_irt, na.rm = TRUE),
    max_RPS     = max(RPS_binding, na.rm = TRUE),
    mean_EPC    = mean(EmissionsPerCapita_tCO2),
    min_ElecCO2 = min(Elec_CO2_pc),
    max_ElecCO2 = max(Elec_CO2_pc),
    sd_logElec  = sd(log_ElecCO2),
    mean_Coal   = mean(Gen_Coal_Share),
    max_Wind    = max(Gen_Wind_Share),
    max_Solar   = max(Gen_Solar_Share),
    mean_Price  = mean(ElecPrice_cents_kWh, na.rm = TRUE),
    mean_MinGDP = mean(GDP_MiningOilGas_Share),
    .groups = "drop"
  )

cat("\nTop 8 states by within-state SD of log(Elec_CO2_pc):\n")
print(state_anatomy %>% arrange(desc(sd_logElec)) %>% select(State, min_ElecCO2, max_ElecCO2, sd_logElec, mean_Coal, max_Wind, mean_IRT) %>% head(8))

cat("\nTop 8 states by within-state SD of Polarization:\n")
print(state_anatomy %>% arrange(desc(sd_Pol)) %>% select(State, mean_Pol, sd_Pol, mean_Ideo, sd_Ideo, mean_EPC) %>% head(8))

cat("\nTop 8 states by within-state SD of climate_irt:\n")
print(state_anatomy %>% arrange(desc(sd_IRT)) %>% select(State, mean_IRT, sd_IRT, max_RPS, Base_Ideo, mean_Price) %>% head(8))

write.csv(state_anatomy, file.path(out_dir, "hunt6_state_anatomy.csv"), row.names = FALSE)

# ==============================================================================
# SECTION 1: LEAVE-ONE-STATE-OUT (LOSO) & LEVERAGE ANATOMY OF CORE CLAIMS
# ==============================================================================
cat("\n--- SECTION 1: LOSO & LEVERAGE ANATOMY OF CORE TWFE CLAIMS ---\n")

run_loso <- function(data, dv, rhs, term, label_spec) {
  f <- as.formula(paste(dv, "~", rhs, "| State + Year"))
  m_full <- tryCatch(feols(f, data = data, vcov = ~State), error = function(e) NULL)
  if (is.null(m_full) || !(term %in% names(coef(m_full)))) return(NULL)
  ct_full <- coeftable(m_full)
  b_full  <- ct_full[term, 1]
  se_full <- ct_full[term, 2]
  t_full  <- ct_full[term, 3]
  p_full  <- ct_full[term, 4]
  n_full  <- nobs(m_full)

  states <- sort(unique(data$State))
  loso_rows <- map_dfr(states, function(st) {
    m_i <- tryCatch(feols(f, data = data %>% filter(State != st), vcov = ~State), error = function(e) NULL)
    if (is.null(m_i) || !(term %in% names(coef(m_i)))) {
      return(tibble(dropped = st, b = NA_real_, se = NA_real_, p = NA_real_))
    }
    ct_i <- coeftable(m_i)
    tibble(dropped = st, b = ct_i[term, 1], se = ct_i[term, 2], p = ct_i[term, 4])
  }) %>% filter(!is.na(b))

  # Influence = b_full - b_minus_i (positive means state pulls b_full UP)
  loso_rows <- loso_rows %>%
    mutate(
      influence = b_full - b,
      pct_change = ifelse(abs(b_full) > 1e-8, 100 * (b - b_full) / abs(b_full), NA_real_),
      sign_flip = sign(b) != sign(b_full),
      sig05 = p < 0.05
    )

  # Top pullers
  most_up   <- loso_rows %>% slice_max(influence, n = 1, with_ties = FALSE)
  most_down <- loso_rows %>% slice_min(influence, n = 1, with_ties = FALSE)
  max_abs   <- loso_rows %>% slice_max(abs(influence), n = 1, with_ties = FALSE)

  # Summary row
  sum_row <- tibble(
    spec        = label_spec,
    dv          = dv,
    term        = term,
    n_obs       = n_full,
    b_full      = round(b_full, 5),
    se_full     = round(se_full, 5),
    t_full      = round(t_full, 3),
    p_full      = round(p_full, 4),
    loso_min    = round(min(loso_rows$b), 5),
    loso_max    = round(max(loso_rows$b), 5),
    loso_med    = round(median(loso_rows$b), 5),
    max_abs_st  = max_abs$dropped,
    b_no_maxst  = round(max_abs$b, 5),
    p_no_maxst  = round(max_abs$p, 4),
    pct_shift_max = round(100 * (max_abs$b - b_full) / abs(b_full), 1),
    pull_up_st  = paste0(most_up$dropped, " (", round(most_up$b, 4), ")"),
    pull_dn_st  = paste0(most_down$dropped, " (", round(most_down$b, 4), ")"),
    n_sign_flip = sum(loso_rows$sign_flip),
    n_sig05     = sum(loso_rows$sig05),
    n_loso      = nrow(loso_rows)
  )

  detail_rows <- loso_rows %>%
    mutate(spec = label_spec, dv = dv, term = term, b_full = b_full, p_full = p_full)

  list(summary = sum_row, detail = detail_rows)
}

# 1A: Polarization_lag1 & Ideology_lag1 (joint, bare TWFE and +log_RGDPpc)
pol_dvs <- c("log_EPC", "log_CI", "log_EI", "log_ElecCO2", "log_NonElecCO2",
             "climate_irt", "RPS_binding", "EERS_target", "GasTax")

loso_1a_list <- list()
for (dv in pol_dvs) {
  for (trm in c("Polarization_lag1", "Ideology_lag1")) {
    loso_1a_list[[paste(dv, trm, "bare", sep = "_")]] <-
      run_loso(disc, dv, "Ideology_lag1 + Polarization_lag1", trm, "PolIdeo_TWFE")
    loso_1a_list[[paste(dv, trm, "gdp", sep = "_")]] <-
      run_loso(disc, dv, "Ideology_lag1 + Polarization_lag1 + log_RGDPpc", trm, "PolIdeo_TWFE_GDP")
  }
}

# 1B: climate_irt_lag1 -> outcomes (bare TWFE and +log_RGDPpc when dv != log_RGDPpc)
irt_dvs <- c("log_ElecCO2", "Elec_CO2_pc", "Elec_CarbonIntensity_t_per_MWh",
             "log_NonElecCO2", "log_EPC", "log_CI", "log_EI",
             "Gen_Coal_Share", "Gen_Wind_Share", "Gen_Solar_Share", "Gen_Gas_Share",
             "ElecPrice_cents_kWh", "log_ElecPrice",
             "log_RGDPpc", "JobsPerCapita", "WagesPerWorker")

loso_1b_list <- list()
for (dv in irt_dvs) {
  loso_1b_list[[paste(dv, "bare", sep = "_")]] <-
    run_loso(disc, dv, "climate_irt_lag1", "climate_irt_lag1", "IRT_TWFE")
  if (dv != "log_RGDPpc") {
    loso_1b_list[[paste(dv, "gdp", sep = "_")]] <-
      run_loso(disc, dv, "climate_irt_lag1 + log_RGDPpc", "climate_irt_lag1", "IRT_TWFE_GDP")
  }
}

loso_all <- c(loso_1a_list, loso_1b_list)
loso_summary <- bind_rows(map(loso_all, "summary"))
loso_detail  <- bind_rows(map(loso_all, "detail"))

cat("\n1A. LOSO Summary — Polarization_lag1 & Ideology_lag1 (bare TWFE):\n")
print(loso_summary %>% filter(spec == "PolIdeo_TWFE") %>%
        select(dv, term, b_full, se_full, p_full, loso_min, loso_max, max_abs_st, b_no_maxst, p_no_maxst, n_sign_flip, n_sig05),
      n = 30, width = 160)

cat("\n1A-GDP. LOSO Summary — Polarization_lag1 & Ideology_lag1 (+log_RGDPpc):\n")
print(loso_summary %>% filter(spec == "PolIdeo_TWFE_GDP") %>%
        select(dv, term, b_full, se_full, p_full, loso_min, loso_max, max_abs_st, b_no_maxst, p_no_maxst, n_sign_flip, n_sig05),
      n = 30, width = 160)

cat("\n1B. LOSO Summary — climate_irt_lag1 (bare TWFE):\n")
print(loso_summary %>% filter(spec == "IRT_TWFE") %>%
        select(dv, b_full, se_full, p_full, loso_min, loso_max, max_abs_st, b_no_maxst, p_no_maxst, n_sign_flip, n_sig05),
      n = 30, width = 160)

# Identify which states appear most often as top-influence outlier across all core specs
cat("\nMost frequent #1 leverage/influence states across bare TWFE models:\n")
print(loso_summary %>% filter(spec %in% c("PolIdeo_TWFE", "IRT_TWFE")) %>%
        count(max_abs_st, sort = TRUE) %>% head(15))

# Deep dive on within-TWFE residualized X variance share (leverage share by state)
cat("\nWithin-TWFE X-variation share (which states drive TWFE identification of each X?):\n")
get_x_leverage <- function(data, xvar) {
  d_sub <- data %>% filter(!is.na(.data[[xvar]]))
  m <- feols(as.formula(paste(xvar, "~ 1 | State + Year")), data = d_sub)
  d_sub$x_tilde <- resid(m)
  d_sub %>%
    group_by(State) %>%
    summarise(
      ss_x = sum(x_tilde^2),
      .groups = "drop"
    ) %>%
    mutate(share_pct = round(100 * ss_x / sum(ss_x), 2)) %>%
    arrange(desc(share_pct))
}

for (xv in c("Polarization_lag1", "Ideology_lag1", "climate_irt_lag1", "RPS_binding", "EERS_target", "GasTax")) {
  lev <- get_x_leverage(disc, xv)
  cat(sprintf("  %-20s Top 6 states (%% of within-TWFE var): %s\n",
              xv,
              paste0(lev$State[1:6], "=", lev$share_pct[1:6], "%", collapse = ", ")))
}

write.csv(loso_summary, file.path(out_dir, "hunt6_loso_summary.csv"), row.names = FALSE)
write.csv(loso_detail,  file.path(out_dir, "hunt6_loso_detail.csv"),  row.names = FALSE)

# ==============================================================================
# SECTION 2: RAW TRAJECTORY COMPARISON — "BLUE POLICY VS RED WIND / DECARB PARADOX"
# ==============================================================================
cat("\n--- SECTION 2: RAW TRAJECTORY COMPARISON (1998-2016 & 2005-2016) ---\n")

# Define state partisan/ideology groups transparently
state_groups <- disc %>%
  group_by(State) %>%
  summarise(
    Base_Ideology = first(Base_Ideology),
    n_years_leg   = sum(!is.na(LegControl)),
    pct_UR        = mean(UnifiedRep == 1, na.rm = TRUE),
    pct_UD        = mean(UnifiedDem == 1, na.rm = TRUE),
    pct_Split     = mean(SplitLegislature == 1, na.rm = TRUE),
    Pop_1998      = Pop_Thousands[Year == 1998],
    Pop_2005      = Pop_Thousands[Year == 2005],
    Pop_2016      = Pop_Thousands[Year == 2016],
    .groups = "drop"
  ) %>%
  mutate(
    # Terciles of Base_Ideology (negative = liberal/Blue, positive = conservative/Red)
    Ideo_Tercile = case_when(
      ntile(Base_Ideology, 3) == 1 ~ "1_Blue_Lib",
      ntile(Base_Ideology, 3) == 2 ~ "2_Purple_Mod",
      ntile(Base_Ideology, 3) == 3 ~ "3_Red_Con"
    ),
    # Partisan control classification across 1998-2016
    Partisan_Group = case_when(
      is.na(pct_UR) | n_years_leg == 0 ~ "NE_Unicameral",
      pct_UD >= 0.85 ~ "Always_Dem",
      pct_UR >= 0.85 ~ "Always_Rep",
      TRUE ~ "Switcher_Split"
    )
  )

cat("\nIdeology Tercile Membership (40 discovery states):\n")
for (g in sort(unique(state_groups$Ideo_Tercile))) {
  sts <- state_groups %>% filter(Ideo_Tercile == g) %>% arrange(Base_Ideology)
  cat(sprintf("  %-14s (n=%2d, Base_Ideo [%.2f, %.2f]): %s\n",
              g, nrow(sts), min(sts$Base_Ideology), max(sts$Base_Ideology),
              paste(sts$State, collapse = ", ")))
}

cat("\nPartisan Control Group Membership (40 discovery states, >=85% threshold):\n")
for (g in sort(unique(state_groups$Partisan_Group))) {
  sts <- state_groups %>% filter(Partisan_Group == g) %>% arrange(State)
  cat(sprintf("  %-15s (n=%2d): %s\n", g, nrow(sts), paste(sts$State, collapse = ", ")))
}

# Check exact first and last non-NA years for climate_irt and ElecPrice
irt_yrs <- disc %>% filter(!is.na(climate_irt)) %>% pull(Year) %>% range()
prc_yrs <- disc %>% filter(!is.na(ElecPrice_cents_kWh)) %>% pull(Year) %>% range()
cat(sprintf("\nAvailable year spans in discovery: climate_irt = %d-%d; ElecPrice = %d-%d\n",
            irt_yrs[1], irt_yrs[2], prc_yrs[1], prc_yrs[2]))

# Compute state-level raw changes for 1998->2016 and 2005->2016
compute_state_changes <- function(data, y0, y1) {
  y0_irt <- max(y0, irt_yrs[1]); y1_irt <- min(y1, irt_yrs[2])
  y0_prc <- max(y0, prc_yrs[1]); y1_prc <- min(y1, prc_yrs[2])

  data %>%
    group_by(State) %>%
    summarise(
      window = paste0(y0, "_", y1),
      pop_start = Pop_Thousands[Year == y0],
      pop_end   = Pop_Thousands[Year == y1],
      # Policy changes
      d_climate_irt = climate_irt[Year == y1_irt] - climate_irt[Year == y0_irt],
      irt_end       = climate_irt[Year == y1_irt],
      d_RPS         = RPS_binding[Year == y1] - RPS_binding[Year == y0],
      RPS_end       = RPS_binding[Year == y1],
      d_PolClean    = Pol_CleanBinaryCount_Balanced[Year == y1] - Pol_CleanBinaryCount_Balanced[Year == y0],
      # Fuel mix (pp changes)
      d_Wind_Sh     = Gen_Wind_Share[Year == y1] - Gen_Wind_Share[Year == y0],
      d_Solar_Sh    = Gen_Solar_Share[Year == y1] - Gen_Solar_Share[Year == y0],
      d_WS_Sh       = Gen_WindSolar_Share[Year == y1] - Gen_WindSolar_Share[Year == y0],
      d_Coal_Sh     = Gen_Coal_Share[Year == y1] - Gen_Coal_Share[Year == y0],
      d_Gas_Sh      = Gen_Gas_Share[Year == y1] - Gen_Gas_Share[Year == y0],
      d_ZeroC_Sh    = Gen_ZeroCarbon_Share[Year == y1] - Gen_ZeroCarbon_Share[Year == y0],
      d_Wind_MWh_pc = Gen_Wind_MWh_pc[Year == y1] - Gen_Wind_MWh_pc[Year == y0],
      d_Solar_MWh_pc= Gen_Solar_MWh_pc[Year == y1] - Gen_Solar_MWh_pc[Year == y0],
      Coal_start    = Gen_Coal_Share[Year == y0],
      Coal_end      = Gen_Coal_Share[Year == y1],
      Wind_end      = Gen_Wind_Share[Year == y1],
      Solar_end     = Gen_Solar_Share[Year == y1],
      # Emissions & intensity (% changes and level changes)
      EPC_start     = EmissionsPerCapita_tCO2[Year == y0],
      EPC_end       = EmissionsPerCapita_tCO2[Year == y1],
      pct_EPC       = 100 * (EPC_end / EPC_start - 1),
      d_EPC         = EPC_end - EPC_start,
      ElecCO2_start = Elec_CO2_pc[Year == y0],
      ElecCO2_end   = Elec_CO2_pc[Year == y1],
      pct_ElecCO2   = 100 * (ElecCO2_end / ElecCO2_start - 1),
      d_ElecCO2     = ElecCO2_end - ElecCO2_start,
      NonElec_start = NonElec_CO2_pc[Year == y0],
      NonElec_end   = NonElec_CO2_pc[Year == y1],
      pct_NonElec   = 100 * (NonElec_end / NonElec_start - 1),
      d_NonElec     = NonElec_end - NonElec_start,
      pct_CI        = 100 * (CarbonIntensity_kg_per_MMBtu[Year == y1] / CarbonIntensity_kg_per_MMBtu[Year == y0] - 1),
      pct_EI        = 100 * (EnergyIntensity_kBtu_per_2012USD[Year == y1] / EnergyIntensity_kBtu_per_2012USD[Year == y0] - 1),
      d_ElecCI      = Elec_CarbonIntensity_t_per_MWh[Year == y1] - Elec_CarbonIntensity_t_per_MWh[Year == y0],
      # Electricity price (% and cents/kWh change)
      Price_start   = ElecPrice_cents_kWh[Year == y0_prc],
      Price_end     = ElecPrice_cents_kWh[Year == y1_prc],
      d_Price       = Price_end - Price_start,
      pct_Price     = 100 * (Price_end / Price_start - 1),
      # Total CO2 & Wind MWh for aggregate pop-weighted stats
      TotalCO2_start = TotalCO2_SEDS_MMT[Year == y0],
      TotalCO2_end   = TotalCO2_SEDS_MMT[Year == y1],
      ElecCO2_MMT_start = Elec_CO2_MMT[Year == y0],
      ElecCO2_MMT_end   = Elec_CO2_MMT[Year == y1],
      NonElec_MMT_start = NonElec_CO2_raw_MMT[Year == y0],
      NonElec_MMT_end   = NonElec_CO2_raw_MMT[Year == y1],
      Wind_MWh_start = Gen_Wind_MWh[Year == y0],
      Wind_MWh_end   = Gen_Wind_MWh[Year == y1],
      Solar_MWh_start= Gen_Solar_MWh[Year == y0],
      Solar_MWh_end  = Gen_Solar_MWh[Year == y1],
      Gen_Tot_start  = Gen_Total_MWh[Year == y0],
      Gen_Tot_end    = Gen_Total_MWh[Year == y1],
      Coal_MWh_start = Gen_Coal_MWh[Year == y0],
      Coal_MWh_end   = Gen_Coal_MWh[Year == y1],
      .groups = "drop"
    ) %>%
    left_join(state_groups, by = "State")
}

chg_98_16 <- compute_state_changes(disc, 1998, 2016)
chg_05_16 <- compute_state_changes(disc, 2005, 2016)
chg_all   <- bind_rows(chg_98_16, chg_05_16)

summarise_group_changes <- function(df, grp_var) {
  df %>%
    group_by(window, Group = .data[[grp_var]]) %>%
    summarise(
      n = n(),
      # Unweighted means
      d_IRT       = round(mean(d_climate_irt, na.rm = TRUE), 2),
      d_RPS       = round(mean(d_RPS, na.rm = TRUE), 1),
      d_Wind_Sh   = round(mean(d_Wind_Sh, na.rm = TRUE), 2),
      d_Wind_pc   = round(mean(d_Wind_MWh_pc, na.rm = TRUE), 2),
      d_Solar_Sh  = round(mean(d_Solar_Sh, na.rm = TRUE), 2),
      d_Coal_Sh   = round(mean(d_Coal_Sh, na.rm = TRUE), 1),
      d_Gas_Sh    = round(mean(d_Gas_Sh, na.rm = TRUE), 1),
      pct_EPC_mn  = round(mean(pct_EPC, na.rm = TRUE), 1),
      pct_EPC_md  = round(median(pct_EPC, na.rm = TRUE), 1),
      pct_Elec_mn = round(mean(pct_ElecCO2, na.rm = TRUE), 1),
      pct_Elec_md = round(median(pct_ElecCO2, na.rm = TRUE), 1),
      d_Elec_tpc  = round(mean(d_ElecCO2, na.rm = TRUE), 2),
      pct_NonE_mn = round(mean(pct_NonElec, na.rm = TRUE), 1),
      pct_NonE_md = round(median(pct_NonElec, na.rm = TRUE), 1),
      pct_CI_mn   = round(mean(pct_CI, na.rm = TRUE), 1),
      pct_EI_mn   = round(mean(pct_EI, na.rm = TRUE), 1),
      d_Price_c   = round(mean(d_Price, na.rm = TRUE), 2),
      pct_Price   = round(mean(pct_Price, na.rm = TRUE), 1),
      # Aggregate (population / generation weighted) group totals!
      agg_pct_TotCO2  = round(100 * (sum(TotalCO2_end) / sum(TotalCO2_start) - 1), 1),
      agg_pct_EPC     = round(100 * ((sum(TotalCO2_end)/sum(pop_end)) / (sum(TotalCO2_start)/sum(pop_start)) - 1), 1),
      agg_pct_ElecPC  = round(100 * ((sum(ElecCO2_MMT_end)/sum(pop_end)) / (sum(ElecCO2_MMT_start)/sum(pop_start)) - 1), 1),
      agg_pct_NonEPC  = round(100 * ((sum(NonElec_MMT_end)/sum(pop_end)) / (sum(NonElec_MMT_start)/sum(pop_start)) - 1), 1),
      agg_d_Wind_Sh   = round(100 * (sum(Wind_MWh_end)/sum(Gen_Tot_end) - sum(Wind_MWh_start)/sum(Gen_Tot_start)), 2),
      agg_d_Solar_Sh  = round(100 * (sum(Solar_MWh_end)/sum(Gen_Tot_end) - sum(Solar_MWh_start)/sum(Gen_Tot_start)), 2),
      agg_d_Coal_Sh   = round(100 * (sum(Coal_MWh_end)/sum(Gen_Tot_end) - sum(Coal_MWh_start)/sum(Gen_Tot_start)), 1),
      agg_Wind_TWh_end= round(sum(Wind_MWh_end) / 1e6, 1),
      .groups = "drop"
    )
}

raw_by_ideo <- summarise_group_changes(chg_all, "Ideo_Tercile")
raw_by_part <- summarise_group_changes(chg_all, "Partisan_Group")

cat("\n2A. Raw Changes by Baseline Ideology Tercile (Unweighted means/medians):\n")
print(raw_by_ideo %>% select(window, Group, n, d_IRT, d_RPS, d_Wind_Sh, d_Wind_pc, d_Solar_Sh, d_Coal_Sh, d_Gas_Sh,
                              pct_EPC_mn, pct_Elec_md, pct_NonE_mn, pct_CI_mn, pct_EI_mn, d_Price_c, pct_Price),
      n = 20, width = 170)

cat("\n2B. Raw Changes by Baseline Ideology Tercile (Population / Generation-Weighted Aggregate Totals):\n")
print(raw_by_ideo %>% select(window, Group, n, agg_pct_TotCO2, agg_pct_EPC, agg_pct_ElecPC, agg_pct_NonEPC,
                              agg_d_Wind_Sh, agg_d_Solar_Sh, agg_d_Coal_Sh, agg_Wind_TWh_end),
      n = 20, width = 160)

cat("\n2C. Raw Changes by Partisan Control Group (Unweighted & Aggregate):\n")
print(raw_by_part %>% select(window, Group, n, d_IRT, d_RPS, d_Wind_Sh, d_Wind_pc, d_Solar_Sh, d_Coal_Sh,
                              pct_EPC_mn, agg_pct_EPC, agg_pct_ElecPC, agg_pct_NonEPC, d_Price_c, agg_Wind_TWh_end),
      n = 20, width = 170)

cat("\n2D. State Leaderboard (1998-2016) — Top 10 Wind Share Gainers:\n")
print(chg_98_16 %>% arrange(desc(d_Wind_Sh)) %>%
        select(State, Ideo_Tercile, Partisan_Group, d_Wind_Sh, d_Wind_MWh_pc, d_RPS, d_climate_irt, d_Coal_Sh, pct_EPC, d_Price) %>% head(12))

cat("\n2E. State Leaderboard (1998-2016) — Biggest % Cutters in EmissionsPerCapita:\n")
print(chg_98_16 %>% arrange(pct_EPC) %>%
        select(State, Ideo_Tercile, Partisan_Group, EPC_start, EPC_end, pct_EPC, pct_ElecCO2, pct_NonElec, d_Coal_Sh, d_Wind_Sh, d_climate_irt) %>% head(12))

cat("\n2F. State Leaderboard (1998-2016) — Worst Performers (Smallest Cut / Increase in EmissionsPerCapita):\n")
print(chg_98_16 %>% arrange(desc(pct_EPC)) %>%
        select(State, Ideo_Tercile, Partisan_Group, EPC_start, EPC_end, pct_EPC, pct_ElecCO2, pct_NonElec, d_Coal_Sh, d_Wind_Sh, d_climate_irt) %>% head(10))

write.csv(chg_all,     file.path(out_dir, "hunt6_raw_state_changes.csv"), row.names = FALSE)
write.csv(raw_by_ideo, file.path(out_dir, "hunt6_raw_by_ideology_tercile.csv"), row.names = FALSE)
write.csv(raw_by_part, file.path(out_dir, "hunt6_raw_by_partisan_group.csv"), row.names = FALSE)

# ==============================================================================
# SECTION 3: NONLINEARITIES, THRESHOLDS, AND DISTRIBUTIONAL EFFECTS
# ==============================================================================
cat("\n--- SECTION 3: NONLINEARITIES & THRESHOLDS ---\n")

# Construct bins / thresholds cleanly and check within-state switching counts
disc_nl <- disc %>%
  mutate(
    # Quartiles of Ideology_lag1, Polarization_lag1, climate_irt_lag1
    Ideo_Q = factor(ntile(Ideology_lag1, 4), labels = c("Q1_MostLib", "Q2_ModLib", "Q3_ModCon", "Q4_MostCon")),
    Pol_Q  = factor(ntile(Polarization_lag1, 4), labels = c("Q1_LowPol", "Q2_MedLow", "Q3_MedHigh", "Q4_HighPol")),
    IRT_Q  = factor(ntile(climate_irt_lag1, 4), labels = c("Q1_LowestIRT", "Q2_LowMid", "Q3_HighMid", "Q4_HighestIRT")),
    # Policy stringency thresholds
    RPS_bin = factor(case_when(
      is.na(RPS_binding_lag1) ~ NA_character_,
      RPS_binding_lag1 == 0   ~ "0_None",
      RPS_binding_lag1 <= 5   ~ "1_Low_0to5",
      RPS_binding_lag1 <= 10  ~ "2_Mod_5to10",
      RPS_binding_lag1 <= 15  ~ "3_High_10to15",
      TRUE                    ~ "4_Strict_gt15"
    ), levels = c("0_None", "1_Low_0to5", "2_Mod_5to10", "3_High_10to15", "4_Strict_gt15")),
    IRT_thresh = factor(case_when(
      is.na(climate_irt_lag1) ~ NA_character_,
      climate_irt_lag1 < -0.5 ~ "0_Low_lt_m0.5",
      climate_irt_lag1 < 0.25 ~ "1_MidLow",
      climate_irt_lag1 < 1.0  ~ "2_MidHigh",
      climate_irt_lag1 < 1.5  ~ "3_High_1to1.5",
      TRUE                    ~ "4_Extreme_gt1.5"
    ), levels = c("0_Low_lt_m0.5", "1_MidLow", "2_MidHigh", "3_High_1to1.5", "4_Extreme_gt1.5")),
    EERS_bin = factor(case_when(
      is.na(EERS_target_lag1) ~ NA_character_,
      EERS_target_lag1 == 0   ~ "0_None",
      EERS_target_lag1 <= 1.0 ~ "1_Mod_0to1",
      TRUE                    ~ "2_Strict_gt1"
    ), levels = c("0_None", "1_Mod_0to1", "2_Strict_gt1")),
    # Piecewise at 0 for Ideology_lag1
    Ideo_neg = pmin(Ideology_lag1, 0),
    Ideo_pos = pmax(Ideology_lag1, 0),
    # Piecewise at 0 for climate_irt_lag1
    IRT_neg  = pmin(climate_irt_lag1, 0),
    IRT_pos  = pmax(climate_irt_lag1, 0)
  )

cat("\nWithin-state support (n_obs and n_states EVER entering each bin):\n")
for (bvar in c("RPS_bin", "IRT_thresh", "EERS_bin", "Ideo_Q", "Pol_Q", "IRT_Q")) {
  cat("  Variable:", bvar, "\n")
  tab <- disc_nl %>%
    filter(!is.na(.data[[bvar]])) %>%
    group_by(bin = .data[[bvar]]) %>%
    summarise(
      n_obs = n(),
      n_states = n_distinct(State),
      states_list = if (n_distinct(State) <= 10) paste(sort(unique(State)), collapse = ",") else paste0(n_distinct(State), " states"),
      .groups = "drop"
    )
  print(tab, n = 10)
}

# Helper to test quadratic, piecewise, and binned TWFE models
run_nl_suite <- function(data, dv, x_cont, x_bin, x_neg = NULL, x_pos = NULL, add_gdp = TRUE) {
  ctrl <- if (add_gdp && dv != "log_RGDPpc") " + log_RGDPpc" else ""
  # 1. Quadratic
  f_q <- as.formula(paste0(dv, " ~ ", x_cont, " + I(", x_cont, "^2)", ctrl, " | State + Year"))
  mq  <- feols(f_q, data = data, vcov = ~State)
  ctq <- coeftable(mq)
  q_rows <- tibble(
    dv = dv, predictor = x_cont, model = "Quadratic",
    term = rownames(ctq), est = round(ctq[,1], 4), se = round(ctq[,2], 4), p = round(ctq[,4], 4),
    n_obs = nobs(mq)
  ) %>% filter(!grepl("log_RGDPpc", term))

  # 2. Binned
  f_b <- as.formula(paste0(dv, " ~ ", x_bin, ctrl, " | State + Year"))
  mb  <- feols(f_b, data = data, vcov = ~State)
  ctb <- coeftable(mb)
  b_rows <- tibble(
    dv = dv, predictor = x_bin, model = "Binned",
    term = rownames(ctb), est = round(ctb[,1], 4), se = round(ctb[,2], 4), p = round(ctb[,4], 4),
    n_obs = nobs(mb)
  ) %>% filter(!grepl("log_RGDPpc", term))

  # 3. Piecewise at 0 (if provided)
  pw_rows <- tibble()
  if (!is.null(x_neg) && !is.null(x_pos)) {
    f_p <- as.formula(paste0(dv, " ~ ", x_neg, " + ", x_pos, ctrl, " | State + Year"))
    mp  <- feols(f_p, data = data, vcov = ~State)
    ctp <- coeftable(mp)
    # Also test H0: slope_neg == slope_pos
    diff_est <- ctp[x_pos, 1] - ctp[x_neg, 1]
    V <- vcov(mp)[c(x_neg, x_pos), c(x_neg, x_pos)]
    diff_se <- sqrt(V[1,1] + V[2,2] - 2*V[1,2])
    diff_p  <- 2 * pt(-abs(diff_est / diff_se), df = degrees_freedom(mp, "t"))
    pw_rows <- bind_rows(
      tibble(
        dv = dv, predictor = x_cont, model = "Piecewise_at_0",
        term = rownames(ctp), est = round(ctp[,1], 4), se = round(ctp[,2], 4), p = round(ctp[,4], 4),
        n_obs = nobs(mp)
      ) %>% filter(!grepl("log_RGDPpc", term)),
      tibble(
        dv = dv, predictor = x_cont, model = "Piecewise_at_0",
        term = "Diff(pos - neg)", est = round(diff_est, 4), se = round(diff_se, 4), p = round(diff_p, 4),
        n_obs = nobs(mp)
      )
    )
  }
  bind_rows(q_rows, b_rows, pw_rows)
}

nl_dvs_policy <- c("log_EPC", "log_ElecCO2", "Elec_CarbonIntensity_t_per_MWh", "log_NonElecCO2",
                   "log_CI", "log_EI", "Gen_Coal_Share", "Gen_Wind_Share", "Gen_Solar_Share",
                   "Gen_Gas_Share", "ElecPrice_cents_kWh")

nl_irt <- map_dfr(nl_dvs_policy, ~run_nl_suite(disc_nl, .x, "climate_irt_lag1", "IRT_thresh", "IRT_neg", "IRT_pos"))
nl_rps <- map_dfr(nl_dvs_policy, ~run_nl_suite(disc_nl, .x, "RPS_binding_lag1", "RPS_bin"))
nl_eers <- map_dfr(c("log_EPC", "log_EI", "log_ElecCO2", "ElecPrice_cents_kWh"), ~run_nl_suite(disc_nl, .x, "EERS_target_lag1", "EERS_bin"))

nl_dvs_pol <- c("climate_irt", "RPS_binding", "EERS_target", "GasTax", "log_EPC", "log_CI", "log_EI",
                "log_ElecCO2", "Gen_Coal_Share", "Gen_Wind_Share", "Gen_Solar_Share", "ElecPrice_cents_kWh")
nl_ideo <- map_dfr(nl_dvs_pol, ~run_nl_suite(disc_nl, .x, "Ideology_lag1", "Ideo_Q", "Ideo_neg", "Ideo_pos"))
nl_pol  <- map_dfr(nl_dvs_pol, ~run_nl_suite(disc_nl, .x, "Polarization_lag1", "Pol_Q"))

nl_all <- bind_rows(nl_irt, nl_rps, nl_eers, nl_ideo, nl_pol)

cat("\n3A. Nonlinearity Highlights — climate_irt_lag1 (Piecewise at 0 & Thresholds):\n")
print(nl_irt %>% filter(model %in% c("Piecewise_at_0", "Binned"),
                        dv %in% c("log_EPC", "log_ElecCO2", "Elec_CarbonIntensity_t_per_MWh", "log_NonElecCO2",
                                  "Gen_Coal_Share", "Gen_Wind_Share", "Gen_Solar_Share", "ElecPrice_cents_kWh")),
      n = 80, width = 160)

cat("\n3B. Nonlinearity Highlights — RPS_binding_lag1 Thresholds:\n")
print(nl_rps %>% filter(model == "Binned",
                        dv %in% c("log_EPC", "log_ElecCO2", "Elec_CarbonIntensity_t_per_MWh",
                                  "Gen_Coal_Share", "Gen_Wind_Share", "Gen_Solar_Share", "ElecPrice_cents_kWh")),
      n = 50, width = 160)

cat("\n3C. Nonlinearity Highlights — Ideology_lag1 Piecewise at 0 (Liberal vs Conservative slope):\n")
print(nl_ideo %>% filter(model == "Piecewise_at_0"), n = 50, width = 160)

cat("\n3D. Nonlinearity Highlights — Polarization_lag1 Quadratic & Quartiles (p < 0.10 or policy DVs):\n")
print(nl_pol %>% filter(p < 0.10 | dv %in% c("climate_irt", "RPS_binding", "GasTax", "log_EPC", "log_CI")),
      n = 60, width = 160)

write.csv(nl_all, file.path(out_dir, "hunt6_nonlinearities.csv"), row.names = FALSE)

# ==============================================================================
# SECTION 4: ECONOMIC & DISTRIBUTIONAL EFFECTS (PRICES, JOBS, WAGES, SECTORS)
# ==============================================================================
cat("\n--- SECTION 4: ECONOMIC & DISTRIBUTIONAL EFFECTS (REAL EFFECTS + TIGHT NULLS) ---\n")

econ_dvs <- c(
  "ElecPrice_cents_kWh", "log_ElecPrice",
  "Emp_Mining_Share", "Emp_Utilities_Share", "Emp_Manufacturing_Share", "Emp_Construction_Share",
  "GDP_MiningOilGas_Share", "GDP_OilGas_Share", "GDP_MiningExOG_Share",
  "GDP_Utilities_Share", "GDP_Manufacturing_Share",
  "JobsPerCapita", "log_JobsPC", "WagesPerWorker", "log_WagesPW", "log_RGDPpc"
)

econ_treats <- c("climate_irt_lag1", "RPS_binding_lag1", "EERS_target_lag1", "GasTax_lag1",
                 "UnifiedRep_lag1", "Ideology_lag1", "Polarization_lag1")

run_econ_grid <- function(data, dvs, treats) {
  results <- list()
  for (dv in dvs) {
    y_mean <- mean(data[[dv]], na.rm = TRUE)
    y_sd   <- sd(data[[dv]], na.rm = TRUE)
    for (tr in treats) {
      x_sd <- sd(data[[tr]], na.rm = TRUE)
      # Spec 1: Standard TWFE (State + Year)
      f1 <- as.formula(paste(dv, "~", tr, "| State + Year"))
      m1 <- tryCatch(feols(f1, data = data, vcov = ~State), error = function(e) NULL)
      # Spec 2: Region x Year FE (State + CensusRegion^Year)
      f2 <- as.formula(paste(dv, "~", tr, "| State + CensusRegion^Year"))
      m2 <- tryCatch(feols(f2, data = data, vcov = ~State), error = function(e) NULL)
      if (is.null(m1)) next
      ct1 <- coeftable(m1)
      b1  <- ct1[tr, 1]; se1 <- ct1[tr, 2]; p1 <- ct1[tr, 4]
      df1 <- degrees_freedom(m1, "t")
      tcrit <- qt(0.975, df = df1)
      ci_lo <- b1 - tcrit * se1
      ci_hi <- b1 + tcrit * se1

      b2 <- se2 <- p2 <- NA_real_
      if (!is.null(m2) && tr %in% names(coef(m2))) {
        ct2 <- coeftable(m2)
        b2 <- ct2[tr, 1]; se2 <- ct2[tr, 2]; p2 <- ct2[tr, 4]
      }

      results[[paste(dv, tr, sep = "__")]] <- tibble(
        dv = dv,
        treat = tr,
        n_obs = nobs(m1),
        y_mean = round(y_mean, 3),
        y_sd = round(y_sd, 3),
        x_sd = round(x_sd, 3),
        b_twfe = round(b1, 5),
        se_twfe = round(se1, 5),
        p_twfe = round(p1, 4),
        ci95_lo = round(ci_lo, 5),
        ci95_hi = round(ci_hi, 5),
        # Standardized effect per 1 SD of treatment (in units of Y, and in SDs of Y)
        eff_1sd_Y = round(b1 * x_sd, 4),
        ci_lo_1sd_Y = round(ci_lo * x_sd, 4),
        ci_hi_1sd_Y = round(ci_hi * x_sd, 4),
        eff_1sd_in_Ysd = round((b1 * x_sd) / y_sd, 3),
        se_1sd_in_Ysd  = round((se1 * x_sd) / y_sd, 3),
        b_regyr = round(b2, 5),
        se_regyr = round(se2, 5),
        p_regyr = round(p2, 4)
      )
    }
  }
  bind_rows(results)
}

econ_res <- run_econ_grid(disc, econ_dvs, econ_treats)

cat("\n4A. ALL Economic/Distributional Effects with p_twfe < 0.10:\n")
print(econ_res %>% filter(p_twfe < 0.10) %>%
        select(dv, treat, n_obs, b_twfe, se_twfe, p_twfe, eff_1sd_Y, eff_1sd_in_Ysd, b_regyr, p_regyr) %>%
        arrange(p_twfe),
      n = 60, width = 160)

cat("\n4B. Tightest Nulls (climate_irt_lag1 & RPS_binding_lag1 across all economic outcomes):\n")
print(econ_res %>% filter(treat %in% c("climate_irt_lag1", "RPS_binding_lag1")) %>%
        select(dv, treat, b_twfe, se_twfe, p_twfe, eff_1sd_Y, ci_lo_1sd_Y, ci_hi_1sd_Y, eff_1sd_in_Ysd, se_1sd_in_Ysd, p_regyr),
      n = 40, width = 170)

# Run LOSO on all significant economic effects (p_twfe < 0.05) to check if outlier-driven!
sig_econ <- econ_res %>% filter(p_twfe < 0.05)
cat("\n4C. LOSO Check on ALL Significant Economic Effects (p_twfe < 0.05):\n")
econ_loso <- map_dfr(seq_len(nrow(sig_econ)), function(i) {
  res <- run_loso(disc, sig_econ$dv[i], sig_econ$treat[i], sig_econ$treat[i], "Econ_LOSO")
  if (is.null(res)) return(NULL)
  res$summary
})
if (nrow(econ_loso) > 0) {
  print(econ_loso %>% select(dv, term, b_full, p_full, loso_min, loso_max, max_abs_st, b_no_maxst, p_no_maxst, n_sign_flip, n_sig05),
        n = 50, width = 160)
}

write.csv(econ_res,  file.path(out_dir, "hunt6_economic_effects.csv"), row.names = FALSE)
write.csv(econ_loso, file.path(out_dir, "hunt6_economic_loso.csv"),    row.names = FALSE)

cat("\n=== HUNTER 6 PASS 1 COMPLETE ===\n")
