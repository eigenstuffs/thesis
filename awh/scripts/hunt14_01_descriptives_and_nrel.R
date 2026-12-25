#!/usr/bin/env Rscript
# Wave-3 Hunter 14 - Step 1: Raw Data Audit, Descriptives, and NREL Site-Level Geometry
# STRICT DISCOVERY LOCK: 40 Discovery states ONLY, Year <= 2016 ONLY.

suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
  library(usmapdata)
})

options(scipen = 999)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
cache_dir <- file.path(repo_root, "awh/data_cache")
raw_dir   <- file.path(cache_dir, "repo_data")
out_dir   <- file.path(repo_root, "awh/outputs")

# ------------------------------------------------------------------------------
# 0. STRICT DISCOVERY LOCK
# ------------------------------------------------------------------------------
holdout <- read_csv(file.path(repo_root, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
disc_states <- holdout %>% filter(!holdout_state) %>% pull(State)
hold_states <- holdout %>% filter(holdout_state) %>% pull(State)
stopifnot(length(disc_states) == 40, length(hold_states) == 10)
cat("DISCOVERY LOCK ACTIVE: 40 Discovery states, Year <= 2016.\n")
cat("Excluded Holdout A states:", paste(sort(hold_states), collapse = ", "), "\n\n")

panel_v2 <- readRDS(file.path(cache_dir, "master_panel_v2.rds")) %>%
  filter(State %in% disc_states, Year <= 2016)
stopifnot(n_distinct(panel_v2$State) == 40, max(panel_v2$Year) == 2016)

cat("Discovery panel_v2 dimensions:", nrow(panel_v2), "rows x", ncol(panel_v2), "cols\n")
cat("Year range:", min(panel_v2$Year), "-", max(panel_v2$Year), "\n")
cat("Checking key columns present in master_panel_v2:\n")
key_cols <- grep("Solar|Gas_|Elec_|ACEEE|Price_|HDD|CDD|climate|Unified|Ideol|Dereg|SO2|NOx|CO2|EnergyInt|Polariz|hou_|sen_|Union|Comp_",
                 names(panel_v2), value = TRUE)
cat(paste(key_cols, collapse = ", "), "\n\n")

# Verify Discovery-only border pairs
borders <- read_csv(file.path(cache_dir, "state_borders.csv"), show_col_types = FALSE)
disc_borders <- borders %>% filter(State1 %in% disc_states, State2 %in% disc_states)
cat("Discovery-only border pairs:", nrow(disc_borders), "out of", nrow(borders), "total pairs\n\n")

# ------------------------------------------------------------------------------
# 1. ACEEE SCORECARD RAW AUDIT (Discovery, <= 2016)
# ------------------------------------------------------------------------------
aceee_raw <- read_csv(file.path(raw_dir, "replication/validation_data/aceee_scores.csv"), show_col_types = FALSE) %>%
  rename(State = abb) %>%
  filter(State %in% disc_states) %>%
  pivot_longer(starts_with("aceee_"), names_to = "yr2", values_to = "ACEEE_Score") %>%
  mutate(Year = 2000L + as.integer(sub("aceee_", "", yr2))) %>%
  filter(Year <= 2016) %>%
  select(State, Year, ACEEE_Score)

aceee_by_year <- aceee_raw %>%
  group_by(Year) %>%
  summarise(
    n_obs = sum(!is.na(ACEEE_Score)),
    n_na  = sum(is.na(ACEEE_Score)),
    mean  = mean(ACEEE_Score, na.rm = TRUE),
    sd    = sd(ACEEE_Score, na.rm = TRUE),
    min   = min(ACEEE_Score, na.rm = TRUE),
    p25   = quantile(ACEEE_Score, 0.25, na.rm = TRUE),
    med   = median(ACEEE_Score, na.rm = TRUE),
    p75   = quantile(ACEEE_Score, 0.75, na.rm = TRUE),
    max   = max(ACEEE_Score, na.rm = TRUE),
    .groups = "drop"
  )

aceee_within <- aceee_raw %>%
  group_by(State) %>%
  mutate(within_dev = ACEEE_Score - mean(ACEEE_Score, na.rm = TRUE)) %>%
  ungroup()

cat("=== 1. ACEEE SCORECARD AUDIT (40 Discovery states, <= 2016) ===\n")
print(aceee_by_year, n = 20)
cat(sprintf("Overall SD = %.3f | Within-state SD = %.3f | Years covered: %s\n\n",
            sd(aceee_raw$ACEEE_Score, na.rm = TRUE),
            sd(aceee_within$within_dev, na.rm = TRUE),
            paste(sort(unique(aceee_raw$Year)), collapse = ", ")))
write_csv(aceee_by_year, file.path(out_dir, "hunt14_aceee_descriptives.csv"))

# ------------------------------------------------------------------------------
# 2. ALL 26 INDIVIDUAL POLICY CSVs vs policies_updated.csv (Discovery, <= 2016)
# ------------------------------------------------------------------------------
pol_dir <- file.path(raw_dir, "replication/policy_data")
pol_files <- sort(list.files(pol_dir, pattern = "\\.csv$", full.names = TRUE))

pol_updated <- read_csv(file.path(raw_dir, "replication/policies_updated.csv"), show_col_types = FALSE) %>%
  rename(State = abb, Year = year) %>%
  filter(State %in% disc_states, Year <= 2016)

cat("=== 2. INDIVIDUAL POLICY CSVs AUDIT (40 Discovery states, <= 2016) ===\n")
pol_audit_list <- list()
pol_long_raw_list <- list()

for (f in pol_files) {
  pname <- sub("\\.csv$", "", basename(f))
  df <- read.csv(f, stringsAsFactors = FALSE, check.names = FALSE)
  # identify state column (abb) and year columns (4-digit years)
  yr_cols <- grep("^[0-9]{4}$", names(df), value = TRUE)
  st_col <- intersect(c("abb", "State", "state", "st"), names(df))[1]
  d_long <- df %>%
    select(State = all_of(st_col), all_of(yr_cols)) %>%
    filter(State %in% disc_states) %>%
    pivot_longer(-State, names_to = "Year", values_to = "val") %>%
    mutate(Year = as.integer(Year), val = suppressWarnings(as.numeric(val))) %>%
    filter(Year <= 2016) %>%
    arrange(State, Year)

  # Check 1998-2016 window & full <= 2016 window
  d98 <- d_long %>% filter(Year >= 1998, Year <= 2016)
  # Check NOCB / discrepancy vs policies_updated.csv
  pu_col <- tolower(pname)
  if (pu_col %in% names(pol_updated)) {
    comp <- d98 %>%
      left_join(pol_updated %>% select(State, Year, pu_val = all_of(pu_col)), by = c("State", "Year"))
    n_diff_pu <- sum((is.na(comp$val) != is.na(comp$pu_val)) |
                       (!is.na(comp$val) & !is.na(comp$pu_val) & abs(comp$val - comp$pu_val) > 1e-6))
    n_na_raw98 <- sum(is.na(comp$val))
    n_na_pu98  <- sum(is.na(comp$pu_val))
  } else {
    n_diff_pu <- NA_integer_
    n_na_raw98 <- sum(is.na(d98$val))
    n_na_pu98 <- NA_integer_
  }

  # Compute adoption & switcher stats (binary > 0)
  sw_full <- d_long %>%
    group_by(State) %>%
    summarise(
      ever_pos = any(!is.na(val) & val > 0),
      always_pos_98 = all(!is.na(val[Year >= 1998]) & val[Year >= 1998] > 0) && sum(Year >= 1998) > 0,
      first_yr_pos = if (any(!is.na(val) & val > 0)) min(Year[!is.na(val) & val > 0]) else NA_integer_,
      any_reversal = {
        v <- val[!is.na(val)]
        if (length(v) >= 2) any(diff(v) < 0) else FALSE
      },
      any_change_98_16 = {
        v <- val[Year >= 1998 & !is.na(val)]
        if (length(v) >= 2) (max(v) != min(v)) else FALSE
      },
      .groups = "drop"
    )

  pol_audit_list[[pname]] <- tibble(
    policy = pname,
    min_yr = min(d_long$Year),
    max_yr = max(d_long$Year),
    n_unique_vals = n_distinct(d_long$val[!is.na(d_long$val)]),
    min_val = min(d_long$val, na.rm = TRUE),
    max_val = max(d_long$val, na.rm = TRUE),
    na_raw_98_16 = n_na_raw98,
    na_pu_98_16 = n_na_pu98,
    diff_raw_vs_pu_98_16 = n_diff_pu,
    n_ever_adopted_by2016 = sum(sw_full$ever_pos),
    n_adopted_pre1998 = sum(!is.na(sw_full$first_yr_pos) & sw_full$first_yr_pos < 1998),
    n_adopted_1998_2016 = sum(!is.na(sw_full$first_yr_pos) & sw_full$first_yr_pos >= 1998 & sw_full$first_yr_pos <= 2016),
    n_any_change_98_16 = sum(sw_full$any_change_98_16),
    n_states_with_reversal = sum(sw_full$any_reversal),
    med_adopt_yr = median(sw_full$first_yr_pos, na.rm = TRUE)
  )

  pol_long_raw_list[[pname]] <- d_long %>% mutate(policy = pname)
}

pol_audit <- bind_rows(pol_audit_list)
print(pol_audit, n = 30, width = 160)
write_csv(pol_audit, file.path(out_dir, "hunt14_policy_descriptives.csv"))

# ------------------------------------------------------------------------------
# 3. IRT DISCRIMINATION & LOO POSTERIOR STRUCTURE CHECK
# ------------------------------------------------------------------------------
disc_rds <- readRDS(file.path(raw_dir, "replication/policy_index_outputs/state_climate_policy_liberalism_discrimination.RDS"))
cat("\n=== 3. IRT DISCRIMINATION PARAMETERS ===\n")
cat("Class:", class(disc_rds), "Dim:", paste(dim(disc_rds), collapse = "x"), "\n")
print(head(disc_rds, 30))

loo_files <- sort(list.files(file.path(raw_dir, "replication/robustness_checks"),
                             pattern = "^state_climate_policy_liberalism_posterior_sample_drop_.*\\.RDS$",
                             full.names = TRUE))
cat("Number of LOO posterior RDS files:", length(loo_files), "\n")
sample_loo <- readRDS(loo_files[1])
cat("Sample LOO structure:", basename(loo_files[1]), "\n")
cat("Columns:", paste(names(sample_loo), collapse = ", "), "\n")
cat("Rows:", nrow(sample_loo), "| Iterations:", n_distinct(sample_loo$.iteration),
    "| Years:", min(sample_loo$year), "-", max(sample_loo$year),
    "| States:", n_distinct(sample_loo$abb), "\n\n")

# ------------------------------------------------------------------------------
# 4. NREL SITE-LEVEL GEOSPATIAL AUDIT (57,123 Wind + 51,172 Solar -> Discovery)
# ------------------------------------------------------------------------------
cat("=== 4. NREL SITE-LEVEL GEOSPATIAL AUDIT ===\n")
us_states_sf <- usmapdata::us_map("states") %>%
  filter(!abbr %in% c("AK", "HI", "DC")) %>%
  st_transform(4326) %>%
  st_make_valid()

gini_fn <- function(x) {
  x <- x[!is.na(x) & is.finite(x) & x >= 0]
  n <- length(x)
  if (n < 2 || sum(x) == 0) return(NA_real_)
  x <- sort(x)
  (2 * sum(seq_len(n) * x) / (n * sum(x))) - (n + 1) / n
}

wind_raw <- read_csv(file.path(raw_dir, "data/Reference_Access_Siting_Regime_ATB_Mid_Turbine.csv"), show_col_types = FALSE)
cat("Wind CSV rows:", nrow(wind_raw), "| Cols:", paste(names(wind_raw), collapse = ", "), "\n")
wind_sf <- wind_raw %>% st_as_sf(coords = c("longitude", "latitude"), crs = 4326)
wind_joined <- st_join(wind_sf, us_states_sf %>% select(State = abbr), join = st_within) %>%
  st_drop_geometry() %>%
  filter(!is.na(State), State %in% disc_states)
cat("Wind sites matched to Discovery contiguous states:", nrow(wind_joined),
    "| Unique Discovery states:", n_distinct(wind_joined$State), "\n")

wind_state <- wind_joined %>%
  group_by(State) %>%
  summarise(
    Wind_N_Sites = n(),
    Wind_Total_MW = sum(capacity_mw, na.rm = TRUE),
    Wind_Total_GW = Wind_Total_MW / 1000,
    Wind_Total_Area_sqkm = sum(area_sq_km, na.rm = TRUE),
    Wind_CF_Mean = mean(capacity_factor, na.rm = TRUE),
    Wind_CF_MWWtd = weighted.mean(capacity_factor, capacity_mw, na.rm = TRUE),
    Wind_CF_Med = median(capacity_factor, na.rm = TRUE),
    Wind_CF_P90 = quantile(capacity_factor, 0.90, na.rm = TRUE),
    Wind_CF_P95 = quantile(capacity_factor, 0.95, na.rm = TRUE),
    Wind_CF_P99 = quantile(capacity_factor, 0.99, na.rm = TRUE),
    Wind_CF_IQR = IQR(capacity_factor, na.rm = TRUE),
    Wind_CF_SD  = sd(capacity_factor, na.rm = TRUE),
    Wind_CF_Gini = gini_fn(capacity_factor),
    Wind_Speed_P95 = quantile(wind_speed_120meters, 0.95, na.rm = TRUE),
    Wind_DistTrans_Mean = mean(distance_to_transmission_km, na.rm = TRUE),
    Wind_DistTrans_Med  = median(distance_to_transmission_km, na.rm = TRUE),
    Wind_Elite_DistTrans_Mean = mean(distance_to_transmission_km[capacity_factor >= quantile(capacity_factor, 0.90, na.rm = TRUE)], na.rm = TRUE),
    Wind_GW_HighCF = sum(capacity_mw[capacity_factor >= 0.35], na.rm = TRUE) / 1000,
    Wind_GW_EliteCF = sum(capacity_mw[capacity_factor >= 0.40], na.rm = TRUE) / 1000,
    Wind_GW_HighCF_Near15 = sum(capacity_mw[capacity_factor >= 0.35 & distance_to_transmission_km <= 15], na.rm = TRUE) / 1000,
    Wind_GW_HighCF_Near10 = sum(capacity_mw[capacity_factor >= 0.35 & distance_to_transmission_km <= 10], na.rm = TRUE) / 1000,
    Wind_GW_EliteCF_Near15 = sum(capacity_mw[capacity_factor >= 0.40 & distance_to_transmission_km <= 15], na.rm = TRUE) / 1000,
    Wind_Share_HighCF = mean(capacity_factor >= 0.35, na.rm = TRUE),
    Wind_Share_HighCF_Near15 = ifelse(Wind_GW_HighCF > 0, Wind_GW_HighCF_Near15 / Wind_GW_HighCF, 0),
    .groups = "drop"
  )

pv_raw <- read_csv(file.path(raw_dir, "data/pv_reference_2020.csv"), show_col_types = FALSE)
cat("Solar CSV rows:", nrow(pv_raw), "| Cols:", paste(names(pv_raw), collapse = ", "), "\n")
pv_sf <- pv_raw %>% st_as_sf(coords = c("longitude", "latitude"), crs = 4326)
pv_joined <- st_join(pv_sf, us_states_sf %>% select(State = abbr), join = st_within) %>%
  st_drop_geometry() %>%
  filter(!is.na(State), State %in% disc_states)
cat("Solar sites matched to Discovery contiguous states:", nrow(pv_joined),
    "| Unique Discovery states:", n_distinct(pv_joined$State), "\n")

pv_state <- pv_joined %>%
  group_by(State) %>%
  summarise(
    Solar_N_Sites = n(),
    Solar_Total_GW = sum(capacity_mw, na.rm = TRUE) / 1000,
    Solar_CF_Mean = mean(capacity_factor, na.rm = TRUE),
    Solar_CF_MWWtd = weighted.mean(capacity_factor, capacity_mw, na.rm = TRUE),
    Solar_CF_Med = median(capacity_factor, na.rm = TRUE),
    Solar_CF_P90 = quantile(capacity_factor, 0.90, na.rm = TRUE),
    Solar_CF_P95 = quantile(capacity_factor, 0.95, na.rm = TRUE),
    Solar_CF_IQR = IQR(capacity_factor, na.rm = TRUE),
    Solar_CF_Gini = gini_fn(capacity_factor),
    Solar_GHI_P95 = quantile(global_horizontal_irradiance, 0.95, na.rm = TRUE),
    Solar_DistTrans_Mean = mean(distance_to_transmission_km, na.rm = TRUE),
    Solar_Elite_DistTrans_Mean = mean(distance_to_transmission_km[capacity_factor >= quantile(capacity_factor, 0.90, na.rm = TRUE)], na.rm = TRUE),
    Solar_GW_HighCF = sum(capacity_mw[capacity_factor >= 0.20], na.rm = TRUE) / 1000,
    Solar_GW_HighCF_Near15 = sum(capacity_mw[capacity_factor >= 0.20 & distance_to_transmission_km <= 15], na.rm = TRUE) / 1000,
    Solar_GW_MidCF_Near15 = sum(capacity_mw[capacity_factor >= 0.17 & distance_to_transmission_km <= 15], na.rm = TRUE) / 1000,
    .groups = "drop"
  )

nrel_state <- tibble(State = disc_states) %>%
  left_join(wind_state, by = "State") %>%
  left_join(pv_state, by = "State")

cat("Missing states in NREL wind:", paste(nrel_state$State[is.na(nrel_state$Wind_N_Sites)], collapse = ", "), "\n")
cat("Missing states in NREL solar:", paste(nrel_state$State[is.na(nrel_state$Solar_N_Sites)], collapse = ", "), "\n")

write_csv(nrel_state, file.path(out_dir, "hunt14_nrel_spatial_discovery.csv"))

# Summary stats of NREL metrics across Discovery states
cat("\nNREL Spatial Summary (Discovery states with NREL data):\n")
nrel_summ <- nrel_state %>%
  filter(!is.na(Wind_N_Sites)) %>%
  summarise(across(c(Wind_CF_Mean, Wind_CF_P95, Wind_CF_IQR, Wind_GW_HighCF, Wind_GW_HighCF_Near15,
                     Wind_DistTrans_Mean, Wind_Elite_DistTrans_Mean,
                     Solar_CF_Mean, Solar_CF_P95, Solar_CF_IQR, Solar_GW_HighCF, Solar_GW_HighCF_Near15),
                   list(mean = ~mean(.x, na.rm=T), sd = ~sd(.x, na.rm=T),
                        min = ~min(.x, na.rm=T), med = ~median(.x, na.rm=T), max = ~max(.x, na.rm=T)))) %>%
  pivot_longer(everything(), names_to = c("var", "stat"), names_pattern = "^(.*)_(mean|sd|min|med|max)$") %>%
  pivot_wider(names_from = stat, values_from = value)
print(nrel_summ, n = 20)

# Quick raw check of rooftop solar, gas consumption, SO2, NOx in Discovery <= 2016
cat("\n=== 5. OUTCOME DISTRIBUTIONS (Discovery <= 2016) ===\n")
out_check <- panel_v2 %>%
  mutate(
    Solar_Com_pc_MMBtu = Solar_Com_BBtu / Pop_Thousands,
    Gas_Com_pc_MMBtu = Gas_Com_BBtu / Pop_Thousands,
    Elec_Com_pc_MMBtu = Elec_Com_BBtu / Pop_Thousands
  ) %>%
  summarise(across(c(Solar_Res_pc_MMBtu, Solar_Com_pc_MMBtu, Solar_Dist_pc_MMBtu, Solar_Util_pc_MMBtu,
                     Gas_Res_pc_MMBtu, Gas_Com_pc_MMBtu, Elec_Res_pc_MMBtu, Elec_Com_pc_MMBtu,
                     EnergyIntensity_kBtu_per_2012USD, Elec_CO2_pc, Elec_SO2_pc, Elec_NOx_pc),
                   list(n_ok = ~sum(!is.na(.x)),
                        pct_zero = ~100*mean(.x == 0, na.rm=T),
                        mean = ~mean(.x, na.rm=T),
                        med = ~median(.x, na.rm=T),
                        max = ~max(.x, na.rm=T)))) %>%
  pivot_longer(everything(), names_to = c("var", "stat"), names_pattern = "^(.*)_(n_ok|pct_zero|mean|med|max)$") %>%
  pivot_wider(names_from = stat, values_from = value)
print(out_check, n = 20)
