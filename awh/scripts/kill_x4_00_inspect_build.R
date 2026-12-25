#!/usr/bin/env Rscript
# Kill-Tester X4 - Step 0: Full 50-State Data Audit, NREL 48-State Build & Package Check

suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
  library(usmapdata)
  library(fixest)
})

options(scipen = 999)
wt_root   <- getwd()
data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
raw_dir   <- file.path(data_root, "repo_data")
out_dir   <- file.path(wt_root, "awh/outputs")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cat("Worktree root:", wt_root, "\n")
cat("Packages available - sensemakr:", requireNamespace("sensemakr", quietly = TRUE),
    "| fixest:", as.character(packageVersion("fixest")), "\n\n")

# 1. Load holdout split & master_panel_v2
holdout <- read_csv(file.path(wt_root, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
disc_states <- holdout %>% filter(!holdout_state) %>% pull(State)
hold_states <- holdout %>% filter(holdout_state) %>% pull(State)
cat("Discovery states (40):", paste(sort(disc_states), collapse = ", "), "\n")
cat("Holdout A states (10):", paste(sort(hold_states), collapse = ", "), "\n\n")

panel <- readRDS(file.path(data_root, "master_panel_v2.rds"))
cat("master_panel_v2 dim:", nrow(panel), "x", ncol(panel), "\n")
cat("States:", n_distinct(panel$State), "| Years:", min(panel$Year), "-", max(panel$Year), "\n")
cat("Region / Division / Area / Solar / Wind / Policy cols:\n")
interesting <- grep("Region|Div|BEA|Area|Wind|Solar|RPS|EERS|pace|PACE|NetMeter|climate|CO2|Coal|Price_Elec|Pop|GDP|Ideol|Unified|Dereg",
                    names(panel), value = TRUE, ignore.case = TRUE)
cat(paste(interesting, collapse = ", "), "\n\n")

# Check state borders
borders <- read_csv(file.path(data_root, "state_borders.csv"), show_col_types = FALSE)
cat("Total border pairs:", nrow(borders), "\n")
cat("Discovery-only pairs:", sum(borders$State1 %in% disc_states & borders$State2 %in% disc_states), "\n")
cat("Pairs touching >=1 Holdout A state:", sum(borders$State1 %in% hold_states | borders$State2 %in% hold_states), "\n")
cat("Holdout-A-only pairs (both in Holdout A):", sum(borders$State1 %in% hold_states & borders$State2 %in% hold_states), "\n\n")

# Check cleaned_data_for_analysis.Rda
load(file.path(raw_dir, "replication/cleaned_data_for_analysis.Rda"))
cat("B&W cleaned_data_for_analysis (analysis2) dim:", nrow(analysis2), "x", ncol(analysis2), "\n")
cat("analysis2 years:", min(analysis2$year), "-", max(analysis2$year), "| states:", n_distinct(analysis2$abb), "\n")
cat("analysis2 cols:", paste(names(analysis2), collapse = ", "), "\n\n")

# 2. Build FULL 48-state NREL spatial dataset (plus state polygon land area in sq km!)
us_states_sf <- usmapdata::us_map("states") %>%
  filter(!abbr %in% c("AK", "HI", "DC")) %>%
  st_transform(5070) %>% # NAD83 / Conus Albers Equal Area for exact sq km area!
  st_make_valid() %>%
  mutate(State_Area_sqkm = as.numeric(st_area(geom)) / 1e6)

us_states_4326 <- us_states_sf %>% st_transform(4326) %>% select(State = abbr, State_Area_sqkm)

gini_fn <- function(x) {
  x <- x[!is.na(x) & is.finite(x) & x >= 0]
  n <- length(x)
  if (n < 2 || sum(x) == 0) return(NA_real_)
  x <- sort(x)
  (2 * sum(seq_len(n) * x) / (n * sum(x))) - (n + 1) / n
}

wind_raw <- read_csv(file.path(raw_dir, "data/Reference_Access_Siting_Regime_ATB_Mid_Turbine.csv"), show_col_types = FALSE)
wind_sf  <- wind_raw %>% st_as_sf(coords = c("longitude", "latitude"), crs = 4326)
wind_joined <- st_join(wind_sf, us_states_4326, join = st_within) %>%
  st_drop_geometry() %>%
  filter(!is.na(State))

cat("Wind sites matched across 48 contiguous states:", nrow(wind_joined),
    "| Unique states:", n_distinct(wind_joined$State), "\n")

wind_state48 <- wind_joined %>%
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
    Wind_DistTrans_Mean = mean(distance_to_transmission_km, na.rm = TRUE),
    Wind_Elite_DistTrans_Mean = mean(distance_to_transmission_km[capacity_factor >= quantile(capacity_factor, 0.90, na.rm = TRUE)], na.rm = TRUE),
    Wind_GW_HighCF = sum(capacity_mw[capacity_factor >= 0.35], na.rm = TRUE) / 1000,
    Wind_GW_EliteCF = sum(capacity_mw[capacity_factor >= 0.40], na.rm = TRUE) / 1000,
    Wind_GW_HighCF_Near15 = sum(capacity_mw[capacity_factor >= 0.35 & distance_to_transmission_km <= 15], na.rm = TRUE) / 1000,
    Wind_GW_EliteCF_Near15 = sum(capacity_mw[capacity_factor >= 0.40 & distance_to_transmission_km <= 15], na.rm = TRUE) / 1000,
    Wind_Share_EliteCF = mean(capacity_factor >= 0.40, na.rm = TRUE),
    Wind_Share_HighCF_Near15 = ifelse(Wind_GW_HighCF > 0, Wind_GW_HighCF_Near15 / Wind_GW_HighCF, 0),
    .groups = "drop"
  )

pv_raw <- read_csv(file.path(raw_dir, "data/pv_reference_2020.csv"), show_col_types = FALSE)
pv_sf  <- pv_raw %>% st_as_sf(coords = c("longitude", "latitude"), crs = 4326)
pv_joined <- st_join(pv_sf, us_states_4326, join = st_within) %>%
  st_drop_geometry() %>%
  filter(!is.na(State))

pv_state48 <- pv_joined %>%
  group_by(State) %>%
  summarise(
    Solar_N_Sites = n(),
    Solar_Total_GW = sum(capacity_mw, na.rm = TRUE) / 1000,
    Solar_CF_Mean = mean(capacity_factor, na.rm = TRUE),
    Solar_CF_P95 = quantile(capacity_factor, 0.95, na.rm = TRUE),
    Solar_GW_HighCF = sum(capacity_mw[capacity_factor >= 0.20], na.rm = TRUE) / 1000,
    Solar_GW_HighCF_Near15 = sum(capacity_mw[capacity_factor >= 0.20 & distance_to_transmission_km <= 15], na.rm = TRUE) / 1000,
    .groups = "drop"
  )

area_tbl <- us_states_4326 %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  group_by(State) %>%
  summarise(State_Area_sqkm = sum(State_Area_sqkm, na.rm = TRUE), .groups = "drop")
cat("area_tbl rows:", nrow(area_tbl), "| states not in holdout:", paste(setdiff(area_tbl$State, holdout$State), collapse=","), "\n")
area_tbl <- area_tbl %>% filter(State %in% holdout$State)
nrel48 <- area_tbl %>%
  left_join(wind_state48, by = "State") %>%
  left_join(pv_state48, by = "State") %>%
  left_join(holdout, by = "State") %>%
  arrange(State)

stopifnot(nrow(nrel48) == 48, sum(nrel48$holdout_state) == 9, sum(!nrel48$holdout_state) == 39)
write_csv(nrel48, file.path(out_dir, "kill_x4_nrel_48states.csv"))

cat("\nHoldout A 9 Contiguous States NREL summary:\n")
print(nrel48 %>% filter(holdout_state) %>%
        select(State, CensusRegion, State_Area_sqkm, Wind_CF_Mean, Wind_CF_P95,
               Wind_GW_EliteCF, Wind_GW_EliteCF_Near15, Wind_DistTrans_Mean),
      width = 160)

# Quick correlation matrix of Wind_GW_EliteCF_Near15, Wind_GW_EliteCF, Wind_CF_Mean, State_Area_sqkm across 48 states
cor_mat <- nrel48 %>%
  transmute(
    log1p_EliteNear15 = log1p(Wind_GW_EliteCF_Near15),
    log1p_EliteAll = log1p(Wind_GW_EliteCF),
    Wind_CF_Mean = Wind_CF_Mean,
    Wind_CF_P95 = Wind_CF_P95,
    log_Area = log(State_Area_sqkm),
    log1p_WindArea = log1p(Wind_Total_Area_sqkm)
  ) %>% cor(use = "complete.obs")
cat("\nNREL 48-state Correlation Matrix:\n")
print(round(cor_mat, 3))

# Check PACE adoption across all 50 states & Holdout A states specifically
pace_raw <- read_csv(file.path(raw_dir, "replication/policy_data/pace_21.csv"), show_col_types = FALSE, name_repair = "minimal")
yr_cols <- grep("^[0-9]{4}$", names(pace_raw), value = TRUE)
st_col <- names(pace_raw)[1]
pace_long <- pace_raw %>%
  select(State = all_of(st_col), all_of(yr_cols)) %>%
  pivot_longer(-State, names_to = "Year", values_to = "pace") %>%
  mutate(Year = as.integer(Year), pace = suppressWarnings(as.numeric(pace)))

pace_adopt <- pace_long %>%
  group_by(State) %>%
  summarise(
    adopt_yr = if (any(!is.na(pace) & pace > 0)) min(Year[!is.na(pace) & pace > 0]) else NA_integer_,
    max_yr_avail = max(Year[!is.na(pace)]),
    any_rev = {v <- pace[!is.na(pace)]; if (length(v) >= 2) any(diff(v) < 0) else FALSE},
    .groups = "drop"
  ) %>%
  left_join(holdout, by = "State")

cat("\nPACE Adoption Summary (50 states):\n")
cat("Total ever adopted by 2020:", sum(!is.na(pace_adopt$adopt_yr) & pace_adopt$adopt_yr <= 2020), "\n")
cat("Discovery (40) adopted <=2016:", sum(!is.na(pace_adopt$adopt_yr) & !pace_adopt$holdout_state & pace_adopt$adopt_yr <= 2016),
    "| 2017-2020:", sum(!is.na(pace_adopt$adopt_yr) & !pace_adopt$holdout_state & pace_adopt$adopt_yr >= 2017 & pace_adopt$adopt_yr <= 2020), "\n")
cat("Holdout A (10) adopted <=2016:", sum(!is.na(pace_adopt$adopt_yr) & pace_adopt$holdout_state & pace_adopt$adopt_yr <= 2016),
    "| 2017-2020:", sum(!is.na(pace_adopt$adopt_yr) & pace_adopt$holdout_state & pace_adopt$adopt_yr >= 2017 & pace_adopt$adopt_yr <= 2020), "\n")
cat("Holdout A PACE adoption years:\n")
print(pace_adopt %>% filter(holdout_state) %>% arrange(adopt_yr))
cat("Any PACE reversals?", sum(pace_adopt$any_rev), "\n")
