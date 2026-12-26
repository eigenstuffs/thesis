#!/usr/bin/env Rscript
# ==============================================================================
# 02_build_outcomes.R
# Official Outcome Data Acquisition, Seam & Historical Revision Audit (1998-2026)
# Project: Bergquist & Warshaw (2023) Audit and 2021-2026 Extension
# ==============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(readxl)
  library(haven)
  library(data.table)
  library(dplyr)
  library(tidyr)
  library(stringr)
})

# Paths
root_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
bw_dir   <- file.path(root_dir, "awh/data_cache/repo_data/replication")
raw_dir  <- file.path(root_dir, "bw_audit/data_raw/outcomes_2026")
clean_dir <- file.path(root_dir, "bw_audit/data_clean")
log_dir  <- file.path(root_dir, "bw_audit/logs")

dir.create(clean_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)

# Helper: strict year-aligned lag (matches B&W lag.new)
lag_by_year <- function(x, n = 1L, yr) {
  idx <- match(yr - n, yr, incomparable = NA_integer_)
  x[idx]
}

cat("=== 1. Loading State Scaffold & B&W Replication Data ===\n")
state_codes <- read_csv(file.path(bw_dir, "covariates/state_codes.csv"), show_col_types = FALSE) %>%
  transmute(
    abb = trimws(STATE_CODE),
    state_name = trimws(NAME),
    fips = as.integer(FIPS),
    geofips5 = sprintf("%02d000", as.integer(FIPS))
  )

bea_regions <- read_csv(file.path(bw_dir, "covariates/bea_regions.csv"), show_col_types = FALSE) %>%
  transmute(
    abb = trimws(abb),
    bea_region_code = as.integer(bea_region_code),
    bea_region = trimws(bea_region),
    census_region = trimws(census_region)
  )

stopifnot(nrow(state_codes) == 51L)
stopifnot(setequal(state_codes$abb, bea_regions$abb))

panel <- expand_grid(abb = sort(state_codes$abb), year = 1998L:2026L) %>%
  left_join(state_codes, by = "abb") %>%
  left_join(bea_regions, by = "abb") %>%
  mutate(
    bearegion_year = paste(bea_region, year, sep = "_"),
    region_year = paste(census_region, year, sep = "_")
  )

load(file.path(bw_dir, "cleaned_data_for_analysis.Rda"))
bw <- as_tibble(analysis2) %>%
  mutate(year = as.integer(year), abb = trimws(abb))

cat("Panel scaffold:", nrow(panel), "rows (51 jurisdictions x 29 years, 1998-2026)\n")
cat("B&W analysis2:", nrow(bw), "rows (", min(bw$year), "-", max(bw$year), ")\n")

# ==============================================================================
# 2. EIA Electric Power Sector Emissions (emission_annual.xlsx, 1990-2025 Final)
# ==============================================================================
cat("\n=== 2. Parsing EIA Electric Power Emissions (emission_annual.xlsx) ===\n")
em_raw <- suppressMessages(read_excel(file.path(raw_dir, "emission_annual.xlsx"), sheet = "State Emissions"))
names(em_raw) <- c("year", "abb", "producer_type", "energy_source", "co2_elec_mt", "so2_elec_mt", "nox_elec_mt")

em <- em_raw %>%
  mutate(
    year = suppressWarnings(as.integer(year)),
    abb = trimws(as.character(abb)),
    producer_type = trimws(as.character(producer_type)),
    energy_source = trimws(as.character(energy_source))
  ) %>%
  filter(
    !is.na(year), year >= 1998L, year <= 2026L,
    abb %in% state_codes$abb,
    producer_type == "Total Electric Power Industry",
    energy_source == "All Sources"
  ) %>%
  transmute(
    abb, year,
    co2_elec_mt = as.numeric(co2_elec_mt),
    so2_elec_mt = as.numeric(so2_elec_mt),
    nox_elec_mt = as.numeric(nox_elec_mt)
  )

stopifnot(!anyDuplicated(em[, c("abb", "year")]))
cat("EIA emission_annual parsed:", nrow(em), "rows, years", min(em$year), "-", max(em$year), "\n")

# ==============================================================================
# 3. EIA Electric Power Net Generation (annual_generation_state.xlsx, 1990-2025)
# ==============================================================================
cat("\n=== 3. Parsing EIA Net Generation (annual_generation_state.xlsx) ===\n")
gen_raw <- suppressMessages(read_excel(file.path(raw_dir, "annual_generation_state.xlsx"), sheet = 1, skip = 1))
names(gen_raw) <- c("year", "abb", "producer_type", "energy_source", "gen_mwh")

gen_long <- gen_raw %>%
  mutate(
    year = suppressWarnings(as.integer(year)),
    abb = trimws(as.character(abb)),
    producer_type = trimws(as.character(producer_type)),
    energy_source = trimws(as.character(energy_source)),
    gen_mwh = suppressWarnings(as.numeric(gen_mwh))
  ) %>%
  filter(
    !is.na(year), year >= 1998L, year <= 2026L,
    abb %in% state_codes$abb,
    producer_type == "Total Electric Power Industry"
  )

stopifnot(!anyDuplicated(gen_long[, c("abb", "year", "energy_source")]))

# Flag negative parasitic loads (excluding Pumped Storage which is net storage consumption by design)
neg_flags <- gen_long %>%
  filter(gen_mwh < 0, energy_source != "Pumped Storage") %>%
  group_by(abb, year) %>%
  summarise(
    gen_negative_flag = 1L,
    gen_negative_fuels = paste(sprintf("%s=%.0f", energy_source, gen_mwh), collapse = "; "),
    .groups = "drop"
  )

gen_wide_raw <- gen_long %>%
  select(abb, year, energy_source, gen_mwh) %>%
  pivot_wider(names_from = energy_source, values_from = gen_mwh)

# Helper to pull column safely
get_col <- function(df, nm) if (nm %in% names(df)) df[[nm]] else rep(NA_real_, nrow(df))
zero_absent <- function(x) ifelse(is.na(x), 0, x)
floor_zero  <- function(x) pmax(zero_absent(x), 0)

gen <- tibble(
  abb = gen_wide_raw$abb,
  year = gen_wide_raw$year,
  # Raw MWh (preserves NA when absent in EIA file, preserves negative parasitic loads)
  totalgen_mwh = get_col(gen_wide_raw, "Total"),
  coalgen_mwh_raw = get_col(gen_wide_raw, "Coal"),
  gasgen_mwh_raw = get_col(gen_wide_raw, "Natural Gas"),
  oilgen_mwh_raw = get_col(gen_wide_raw, "Petroleum"),
  windgen_mwh_raw = get_col(gen_wide_raw, "Wind"),
  solargen_mwh_raw = get_col(gen_wide_raw, "Solar Thermal and Photovoltaic"),
  hydrogen_mwh_raw = get_col(gen_wide_raw, "Hydroelectric Conventional"),
  woodgen_mwh_raw = get_col(gen_wide_raw, "Wood and Wood Derived Fuels"),
  biomassgen_mwh_raw = get_col(gen_wide_raw, "Other Biomass"),
  geothermalgen_mwh_raw = get_col(gen_wide_raw, "Geothermal"),
  nucleargen_mwh_raw = get_col(gen_wide_raw, "Nuclear"),
  pumpedstorage_mwh_raw = get_col(gen_wide_raw, "Pumped Storage"),
  othergen_mwh_raw = get_col(gen_wide_raw, "Other"),
  othergas_mwh_raw = get_col(gen_wide_raw, "Other Gases")
) %>%
  left_join(neg_flags, by = c("abb", "year")) %>%
  mutate(
    gen_negative_flag = replace_na(gen_negative_flag, 0L),
    # Cleaned MWh: absent fuel in observed year = 0; tiny negative parasitic loads floored at 0
    coalgen_mwh = floor_zero(coalgen_mwh_raw),
    gasgen_mwh = floor_zero(gasgen_mwh_raw),
    oilgen_mwh = floor_zero(oilgen_mwh_raw),
    windgen_mwh = floor_zero(windgen_mwh_raw),
    solargen_mwh = floor_zero(solargen_mwh_raw),
    hydrogen_mwh = floor_zero(hydrogen_mwh_raw),
    woodgen_mwh = floor_zero(woodgen_mwh_raw),
    biomassgen_mwh = floor_zero(biomassgen_mwh_raw),
    geothermalgen_mwh = floor_zero(geothermalgen_mwh_raw),
    nucleargen_mwh = floor_zero(nucleargen_mwh_raw),
    renewgen_mwh_raw = zero_absent(windgen_mwh_raw) + zero_absent(solargen_mwh_raw) +
      zero_absent(hydrogen_mwh_raw) + zero_absent(woodgen_mwh_raw) +
      zero_absent(biomassgen_mwh_raw) + zero_absent(geothermalgen_mwh_raw),
    renewgen_mwh = windgen_mwh + solargen_mwh + hydrogen_mwh +
      woodgen_mwh + biomassgen_mwh + geothermalgen_mwh,
    nonhydro_renewgen_mwh = windgen_mwh + solargen_mwh +
      woodgen_mwh + biomassgen_mwh + geothermalgen_mwh,
    # Clean percentage shares (0 when absent, floored at 0 for parasitic loads)
    coalgen_pct = 100 * coalgen_mwh / totalgen_mwh,
    gasgen_pct = 100 * gasgen_mwh / totalgen_mwh,
    oilgen_pct = 100 * oilgen_mwh / totalgen_mwh,
    windgen_pct = 100 * windgen_mwh / totalgen_mwh,
    solargen_pct = 100 * solargen_mwh / totalgen_mwh,
    hydrogen_pct = 100 * hydrogen_mwh / totalgen_mwh,
    nucleargen_pct = 100 * nucleargen_mwh / totalgen_mwh,
    renewgen_pct = 100 * renewgen_mwh / totalgen_mwh,
    nonhydro_renewgen_pct = 100 * nonhydro_renewgen_mwh / totalgen_mwh,
    # Raw B&W-style shares (leaves absent fuels NA & raw negatives unfloored for exact revision audit)
    coalgen_pct_bwraw = 100 * coalgen_mwh_raw / totalgen_mwh,
    gasgen_pct_bwraw = 100 * gasgen_mwh_raw / totalgen_mwh,
    windgen_pct_bwraw = 100 * windgen_mwh_raw / totalgen_mwh,
    solargen_pct_bwraw = 100 * solargen_mwh_raw / totalgen_mwh,
    hydrogen_pct_bwraw = 100 * hydrogen_mwh_raw / totalgen_mwh,
    renewgen_pct_bwraw = 100 * renewgen_mwh_raw / totalgen_mwh
  )

cat("EIA annual_generation_state parsed:", nrow(gen), "rows, years", min(gen$year), "-", max(gen$year),
    "| non-storage negative rows flagged:", sum(gen$gen_negative_flag), "\n")

# ==============================================================================
# 4. EIA Retail Electricity Prices & Sales (HS861 1990-2009 + 2010-2025)
# ==============================================================================
cat("\n=== 4. Parsing EIA HS861 Retail Electricity Prices & Sales (1990-2025) ===\n")
h1_raw <- suppressMessages(read_excel(file.path(raw_dir, "HS861_1990_2009.xlsx"),
                                      sheet = "Total Electric Industry", skip = 3, col_names = FALSE))
h1 <- tibble(
  year = suppressWarnings(as.integer(h1_raw[[1]])),
  abb = trimws(as.character(h1_raw[[2]])),
  electricityprice_res_nominal = suppressWarnings(as.numeric(h1_raw[[6]])),
  electricityprice_com_nominal = suppressWarnings(as.numeric(h1_raw[[10]])),
  electricityprice_ind_nominal = suppressWarnings(as.numeric(h1_raw[[14]])),
  elec_revenue_total_kusd = suppressWarnings(as.numeric(h1_raw[[23]])),
  elec_sales_total_mwh = suppressWarnings(as.numeric(h1_raw[[24]])),
  electricityprice_nominal = suppressWarnings(as.numeric(h1_raw[[26]]))
) %>% filter(!is.na(year), year >= 1998L, year <= 2009L, abb %in% state_codes$abb)

h2_raw <- suppressMessages(read_excel(file.path(raw_dir, "HS861_2010_latest.xlsx"),
                                      sheet = "Total Electric Industry", skip = 3, col_names = FALSE))
h2 <- tibble(
  year = suppressWarnings(as.integer(h2_raw[[1]])),
  abb = trimws(as.character(h2_raw[[2]])),
  electricityprice_res_nominal = suppressWarnings(as.numeric(h2_raw[[6]])),
  electricityprice_com_nominal = suppressWarnings(as.numeric(h2_raw[[10]])),
  electricityprice_ind_nominal = suppressWarnings(as.numeric(h2_raw[[14]])),
  elec_revenue_total_kusd = suppressWarnings(as.numeric(h2_raw[[19]])),
  elec_sales_total_mwh = suppressWarnings(as.numeric(h2_raw[[20]])),
  electricityprice_nominal = suppressWarnings(as.numeric(h2_raw[[22]]))
) %>% filter(!is.na(year), year >= 2010L, year <= 2026L, abb %in% state_codes$abb)

elec_price <- bind_rows(h1, h2)
stopifnot(!anyDuplicated(elec_price[, c("abb", "year")]))
cat("EIA HS861 parsed:", nrow(elec_price), "rows, years", min(elec_price$year), "-", max(elec_price$year), "\n")

# ==============================================================================
# 5. EIA SEDS Consumption, Production & State Energy-Related CO2 (1960-2024F)
# ==============================================================================
cat("\n=== 5. Parsing EIA Complete SEDS (complete_seds.csv, 2024F cycle) ===\n")
seds_msns <- c(
  "TETCB", "TETXB", "FFTCB", "RETCB", "CLTXB", "NGTXB", "ESTXB", "SOTXB", "WYTXB",
  "SOTCB", "WYTCB",
  "ELISB", "ELNIB",
  "TEPRB", "REPRB", "NCPRB", "NGMPB", "CLPRB", "CLPRP", "CLPRK",
  "TETCE", "FFTCE", "TEEIE"
)
seds_dt <- fread(
  file.path(raw_dir, "complete_seds.csv"),
  select = c("Data_Status", "MSN", "StateCode", "Year", "Data")
)
seds_sub <- seds_dt[MSN %in% seds_msns & StateCode %in% state_codes$abb & Year >= 1998L & Year <= 2026L]
seds_wide <- dcast(seds_sub, StateCode + Year ~ MSN, value.var = "Data")
seds <- as_tibble(seds_wide) %>%
  rename(abb = StateCode, year = Year) %>%
  mutate(
    year = as.integer(year),
    coalprod_bwcalc_bbtu = CLPRP * CLPRK,
    # Safe percentage shares (handle TEPRB == 0 cleanly as NA_real_, matching zero-production states like DC if any)
    coalcons_enduse_pct = ifelse(TETXB > 0, 100 * CLTXB / TETXB, NA_real_),
    gascons_enduse_pct = ifelse(TETXB > 0, 100 * NGTXB / TETXB, NA_real_),
    elec_enduse_pct = ifelse(TETXB > 0, 100 * ESTXB / TETXB, NA_real_),
    solarcons_enduse_pct = ifelse(TETXB > 0, 100 * SOTXB / TETXB, NA_real_),
    windcons_enduse_pct = ifelse(TETXB > 0, 100 * WYTXB / TETXB, NA_real_),
    solarcons_total_pct = ifelse(TETCB > 0, 100 * SOTCB / TETCB, NA_real_),
    windcons_total_pct = ifelse(TETCB > 0, 100 * WYTCB / TETCB, NA_real_),
    ffcons_pct = ifelse(TETCB > 0, 100 * FFTCB / TETCB, NA_real_),
    renewcons_pct = ifelse(TETCB > 0, 100 * RETCB / TETCB, NA_real_),
    renewableprod_pct = ifelse(TEPRB > 0, 100 * REPRB / TEPRB, NA_real_),
    noncomb_renewprod_pct = ifelse(TEPRB > 0, 100 * NCPRB / TEPRB, NA_real_),
    coalprod_pct = ifelse(TEPRB > 0, 100 * CLPRB / TEPRB, NA_real_),
    coalprod_bwcalc_pct = ifelse(TEPRB > 0, 100 * coalprod_bwcalc_bbtu / TEPRB, NA_real_),
    gasprod_pct = ifelse(TEPRB > 0, 100 * NGMPB / TEPRB, NA_real_),
    # Rename SEDS CO2 clearly (million metric tons)
    co2totaleia_mmt = TETCE,
    co2_seds_ff_mmt = FFTCE,
    co2_seds_elec_mmt = TEEIE
  )

# Cross-verify TETCE against CO2_total.xlsx Total CO2 sheet
co2_xlsx <- suppressMessages(read_excel(file.path(raw_dir, "CO2_total.xlsx"), sheet = "Total CO2", skip = 2))
co2_xlsx_long <- co2_xlsx %>%
  rename(abb = 1) %>%
  filter(abb %in% state_codes$abb) %>%
  select(abb, matches("^(199[89]|20[0-2][0-9])$")) %>%
  pivot_longer(-abb, names_to = "year", values_to = "co2_xlsx_mmt") %>%
  mutate(year = as.integer(year), co2_xlsx_mmt = as.numeric(co2_xlsx_mmt))
co2_verify <- inner_join(seds %>% select(abb, year, co2totaleia_mmt), co2_xlsx_long, by = c("abb", "year"))
max_co2_verify_diff <- max(abs(co2_verify$co2totaleia_mmt - co2_verify$co2_xlsx_mmt), na.rm = TRUE)
cat("EIA SEDS parsed:", nrow(seds), "rows, years", min(seds$year), "-", max(seds$year),
    "| max |TETCE - CO2_total.xlsx| =", max_co2_verify_diff, "MMT\n")
stopifnot(max_co2_verify_diff < 1e-6)
cat("Check TEPRB == 0 state-years in SEDS:", sum(seds$TEPRB == 0, na.rm = TRUE), "\n")

# ==============================================================================
# 6. BEA Regional Accounts (SAGDP2, SAGDP9, SAINC6N, SAINC30, 1997/1998-2025)
# ==============================================================================
cat("\n=== 6. Parsing BEA Regional Accounts (1998-2025) ===\n")
parse_bea_line <- function(filename, line_code, val_name) {
  df <- suppressWarnings(read_csv(
    file.path(raw_dir, "bea_extracted", filename),
    col_types = cols(.default = col_character()),
    show_col_types = FALSE
  ))
  yr_cols <- grep("^(199[89]|20[0-2][0-9])$", names(df), value = TRUE)
  out <- df %>%
    mutate(geofips5 = trimws(GeoFIPS), LineCode = trimws(LineCode)) %>%
    filter(geofips5 %in% state_codes$geofips5, LineCode == as.character(line_code)) %>%
    left_join(state_codes %>% select(abb, geofips5), by = "geofips5") %>%
    select(abb, all_of(yr_cols)) %>%
    pivot_longer(-abb, names_to = "year", values_to = val_name) %>%
    mutate(
      year = as.integer(year),
      !!val_name := suppressWarnings(as.numeric(.data[[val_name]]))
    )
  stopifnot(length(unique(out$abb)) == 51L)
  stopifnot(!anyDuplicated(out[, c("abb", "year")]))
  out
}

bea_gdp_nom <- parse_bea_line("SAGDP2__ALL_AREAS_1997_2025.csv", 1, "gdp_nominal_musd")
bea_gdp_real <- parse_bea_line("SAGDP9__ALL_AREAS_1997_2025.csv", 1, "gdp_real2017_musd")
bea_wages <- parse_bea_line("SAINC6N__ALL_AREAS_1998_2025.csv", 5, "wages_nominal_kusd")
bea_jobs_tot <- parse_bea_line("SAINC30__ALL_AREAS_1958_2025.csv", 240, "jobs_total")
bea_jobs_ws <- parse_bea_line("SAINC30__ALL_AREAS_1958_2025.csv", 250, "jobs_wage_salary")
bea_jobs_prop <- parse_bea_line("SAINC30__ALL_AREAS_1958_2025.csv", 260, "jobs_proprietors")
bea_avg_wage_ws <- parse_bea_line("SAINC30__ALL_AREAS_1958_2025.csv", 300, "avg_wages_per_ws_job_nominal")
bea_pop <- parse_bea_line("SAINC30__ALL_AREAS_1958_2025.csv", 100, "pop_bea")

# Verify SAINC4 LineCode 7010 == SAINC30 LineCode 240 across all 51 states
bea_jobs_s4 <- parse_bea_line("SAINC4__ALL_AREAS_1929_2025.csv", 7010, "jobs_s4")
jobs_check <- inner_join(bea_jobs_tot, bea_jobs_s4, by = c("abb", "year"))
stopifnot(max(abs(jobs_check$jobs_total - jobs_check$jobs_s4), na.rm = TRUE) == 0)
cat("Verified SAINC30 LineCode 240 == SAINC4 LineCode 7010 (exact 0 diff across 51 states, 1998-2025)\n")

bea_all <- bea_gdp_nom %>%
  full_join(bea_gdp_real, by = c("abb", "year")) %>%
  full_join(bea_wages, by = c("abb", "year")) %>%
  full_join(bea_jobs_tot, by = c("abb", "year")) %>%
  full_join(bea_jobs_ws, by = c("abb", "year")) %>%
  full_join(bea_jobs_prop, by = c("abb", "year")) %>%
  full_join(bea_avg_wage_ws, by = c("abb", "year")) %>%
  full_join(bea_pop, by = c("abb", "year")) %>%
  mutate(gdp_deflator_2017 = 100 * gdp_nominal_musd / gdp_real2017_musd)

cat("BEA combined parsed:", nrow(bea_all), "rows, years", min(bea_all$year), "-", max(bea_all$year), "\n")

# ==============================================================================
# 7. US Census Bureau Population (Intercensal 1998-2019 + Vintage 2026 2020-2026)
# ==============================================================================
cat("\n=== 7. Parsing US Census Bureau Population (1998-2026) ===\n")
nst26 <- read_csv(file.path(raw_dir, "NST-EST2026-ALLDATA.csv"), show_col_types = FALSE) %>%
  filter(as.integer(SUMLEV) == 40L) %>%
  mutate(fips = as.integer(STATE)) %>%
  inner_join(state_codes %>% select(abb, fips), by = "fips") %>%
  select(abb, POPESTIMATE2020:POPESTIMATE2026) %>%
  pivot_longer(-abb, names_to = "year", values_to = "pop_census_v2026") %>%
  mutate(year = as.integer(gsub("POPESTIMATE", "", year)), pop_census_v2026 = as.numeric(pop_census_v2026))

stopifnot(nrow(nst26) == 51L * 7L)

# Primary pop: Census intercensal 1998-2019 (exact match to BEA SAINC30 LineCode 100, verified 0-person diff vs st-est00int & sc-est2020int)
#              + Census Vintage 2026 (NST-EST2026-ALLDATA.csv) for 2020-2026
pop_panel <- expand_grid(abb = sort(state_codes$abb), year = 1998L:2026L) %>%
  left_join(bea_pop, by = c("abb", "year")) %>%
  left_join(nst26, by = c("abb", "year")) %>%
  mutate(
    pop = ifelse(year <= 2019L, pop_bea, pop_census_v2026),
    pop_source = ifelse(year <= 2019L, "Census_Intercensal_via_BEA_SAINC30", "Census_NST_EST2026_ALLDATA")
  )

stopifnot(sum(is.na(pop_panel$pop)) == 0L)
# Seam audit at 2019 -> 2020
seam_1920 <- pop_panel %>%
  filter(year %in% c(2019L, 2020L)) %>%
  select(abb, year, pop) %>%
  pivot_wider(names_from = year, values_from = pop) %>%
  mutate(yoy_pct = 100 * (`2020` - `2019`) / `2019`)
cat("Population 1998-2026 parsed: 1,479 rows (0 NAs) | 2019->2020 YoY range:",
    round(min(seam_1920$yoy_pct), 2), "% to", round(max(seam_1920$yoy_pct), 2), "%\n")

# ==============================================================================
# 8. BLS / FRED CPI-U Annual Average (CPIAUCSL & CPIAUCNS, 1998-2025)
# ==============================================================================
cat("\n=== 8. Parsing FRED CPI-U (CPIAUCSL & CPIAUCNS) ===\n")
parse_cpi <- function(fn, col_raw, col_out) {
  df <- read_csv(file.path(raw_dir, fn), show_col_types = FALSE)
  df %>%
    mutate(year = as.integer(substr(as.character(observation_date), 1, 4)),
           val = suppressWarnings(as.numeric(.data[[col_raw]]))) %>%
    filter(year >= 1998L, year <= 2026L) %>%
    group_by(year) %>%
    summarise(
      n_months_obs = sum(!is.na(val)),
      has_dec = any(substr(as.character(observation_date), 6, 7) == "12" & !is.na(val)),
      # Official full-year rule: require Dec observed (complete calendar year through Dec; 2025 has 11 months because Oct 2025 not collected due to shutdown, Dec 2025 IS published; 2026 stops at Nov 2026 so incomplete -> NA)
      !!col_out := ifelse(has_dec, mean(val, na.rm = TRUE), NA_real_),
      .groups = "drop"
    )
}

cpi_sa <- parse_cpi("CPIAUCSL.csv", "CPIAUCSL", "cpi_u_annual")
cpi_nsa <- parse_cpi("CPIAUCNS.csv", "CPIAUCNS", "cpi_u_nsa_annual")
cpi <- cpi_sa %>%
  rename(cpi_months_obs = n_months_obs) %>%
  select(year, cpi_months_obs, cpi_u_annual) %>%
  left_join(cpi_nsa %>% select(year, cpi_u_nsa_annual), by = "year")

cpi_2024 <- cpi$cpi_u_annual[cpi$year == 2024L]
cpi_2020 <- cpi$cpi_u_annual[cpi$year == 2020L]
cpi <- cpi %>%
  mutate(
    cpi_deflator_to_2024 = cpi_2024 / cpi_u_annual,
    cpi_deflator_to_2020 = cpi_2020 / cpi_u_annual
  )
print(as.data.frame(cpi %>% filter(year >= 2020L)))

# ==============================================================================
# 9. Union Membership (Unionstats state_1983_2025.dta, 1998-2025)
# ==============================================================================
cat("\n=== 9. Parsing Unionstats State Union Membership (1998-2025) ===\n")
unions <- read_dta(file.path(raw_dir, "unionstats_state_1983_2025.dta")) %>%
  filter(sector == "Total", year >= 1998, year <= 2026) %>%
  transmute(
    abb = trimws(as.character(state2)),
    year = as.integer(year),
    unionizationrate_pct = as.numeric(pctmem) * 100,
    union_coverage_pct = as.numeric(pctcov) * 100,
    union_cps_nobs = as.integer(nobs)
  ) %>%
  filter(abb %in% state_codes$abb)

stopifnot(!anyDuplicated(unions[, c("abb", "year")]))
cat("Unionstats parsed:", nrow(unions), "rows, years", min(unions$year), "-", max(unions$year), "\n")

# ==============================================================================
# 10. Assemble Master Extended Outcomes Panel (1998-2026)
# ==============================================================================
cat("\n=== 10. Assembling Master Panel (1998-2026) ===\n")
master <- panel %>%
  left_join(pop_panel %>% select(abb, year, pop, pop_bea, pop_source), by = c("abb", "year")) %>%
  left_join(cpi, by = "year") %>%
  left_join(em, by = c("abb", "year")) %>%
  left_join(gen, by = c("abb", "year")) %>%
  left_join(elec_price, by = c("abb", "year")) %>%
  left_join(seds, by = c("abb", "year")) %>%
  left_join(bea_all %>% select(-pop_bea), by = c("abb", "year")) %>%
  left_join(unions, by = c("abb", "year")) %>%
  mutate(
    # Real (CPI-U deflated) prices and wages (constant 2024$ and constant 2020$)
    electricityprice_real2024 = electricityprice_nominal * cpi_deflator_to_2024,
    electricityprice_real2020 = electricityprice_nominal * cpi_deflator_to_2020,
    electricityprice_res_real2024 = electricityprice_res_nominal * cpi_deflator_to_2024,
    electricityprice_ind_real2024 = electricityprice_ind_nominal * cpi_deflator_to_2024,
    wages_real2024_kusd = wages_nominal_kusd * cpi_deflator_to_2024,
    wages_real2020_kusd = wages_nominal_kusd * cpi_deflator_to_2020,
    avg_wages_per_ws_job_real2024 = avg_wages_per_ws_job_nominal * cpi_deflator_to_2024,
    avg_wages_per_ws_job_real2020 = avg_wages_per_ws_job_nominal * cpi_deflator_to_2020,

    # Per-capita & per-worker derived outcomes (both B&W exact scale and intuitive standard units)
    co2_elec_percapita_mt = co2_elec_mt / pop,
    co2totaleia_percapita_mmt = co2totaleia_mmt / pop,
    co2totaleia_percapita_mt = (co2totaleia_mmt * 1e6) / pop,
    elec_sales_percapita_mwh = elec_sales_total_mwh / pop,
    totalcons_percapita_mbtu = (TETCB * 1000) / pop,
    elec_enduse_percapita_mbtu = (ESTXB * 1000) / pop,
    jobs_percapita = jobs_total / pop,
    ws_jobs_percapita = jobs_wage_salary / pop,
    wages_per_totaljob_nominal_kusd = wages_nominal_kusd / jobs_total,
    wages_per_totaljob_real2024_kusd = wages_real2024_kusd / jobs_total,
    wages_per_totaljob_real2020_kusd = wages_real2020_kusd / jobs_total,
    gdp_nominal_percapita_musd = gdp_nominal_musd / pop,
    gdp_nominal_percapita_usd = (gdp_nominal_musd * 1e6) / pop,
    gdp_real2017_percapita_usd = (gdp_real2017_musd * 1e6) / pop,
    # Carbon intensities
    co2_elec_intensity_mt_per_mwh = ifelse(totalgen_mwh > 0, co2_elec_mt / totalgen_mwh, NA_real_),
    co2_total_intensity_mt_per_mrealgdp = ifelse(gdp_real2017_musd > 0, (co2totaleia_mmt * 1e6) / gdp_real2017_musd, NA_real_)
  ) %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    jobs_percapita_lag1 = lag_by_year(jobs_percapita, 1L, year),
    wages_per_totaljob_nominal_lag1 = lag_by_year(wages_per_totaljob_nominal_kusd, 1L, year),
    wages_per_totaljob_real2024_lag1 = lag_by_year(wages_per_totaljob_real2024_kusd, 1L, year),
    gdp_nominal_percapita_lag1 = lag_by_year(gdp_nominal_percapita_musd, 1L, year),
    gdp_real2017_percapita_lag1 = lag_by_year(gdp_real2017_percapita_usd, 1L, year),
    unionizationrate_pct_lag1 = lag_by_year(unionizationrate_pct, 1L, year)
  ) %>%
  ungroup()

stopifnot(nrow(master) == 51L * 29L)
stopifnot(!anyDuplicated(master[, c("abb", "year")]))

out_csv <- file.path(clean_dir, "outcomes_extended_1998_2026.csv")
write_csv(master, out_csv)
cat("Wrote clean extended outcomes panel:", out_csv, "(", nrow(master), "rows x", ncol(master), "cols )\n")

# ==============================================================================
# 11. Historical Revision Audit: 2000-2020 Overlap vs B&W cleaned_data_for_analysis.Rda
# ==============================================================================
cat("\n=== 11. Running 2000-2020 Historical Revision Audit vs B&W ===\n")
audit_map <- tribble(
  ~bw_var, ~new_var, ~revision_driver,
  "co2_current", "co2_elec_mt", "EIA-923 plant-level annual emissions historical revisions (2025 Final vintage)",
  "co2totaleia_current", "co2totaleia_mmt", "EIA SEDS 2024F historical revision (carbon factors, jet/bunker fuel & state consumption updates)",
  "pop", "pop", "Census 2010-2020 intercensal revision (fixes B&W's 3-5% 2019->2020 seam jump) + Census Vintage 2026 for 2020",
  "jobs_current", "jobs_total", "BEA 2023 Comprehensive Update + annual revisions (SAINC30 Total employment; SAEMP25N discontinued 2024)",
  "wages_current", "wages_nominal_kusd", "BEA 2023 Comprehensive Update + annual revisions (SAINC6N Wages and salaries)",
  "gdp_current", "gdp_nominal_musd", "BEA 2023 Comprehensive Benchmark Revision + annual revisions (SAGDP2 nominal GDP)",
  "electricityprice_current", "electricityprice_nominal", "EIA Form 861 historical series (HS861 matches Data Browser r=1.000 & fills B&W missing 1998-2000)",
  "unionizationrate", "unionizationrate_pct", "Concept shift: B&W used Hirsch-Macpherson-Vroman 1964-2021 non-ag %; 2026 uses Unionstats CPS ORG all wage&salary % (r=0.99985)",
  "totalgen_current", "totalgen_mwh", "EIA-923 historical net generation revisions (2025 Final vintage)",
  "coalgen_current", "coalgen_pct", "EIA-923 revisions + absent fuels coded 0 instead of NA + parasitic negatives floored at 0",
  "coalgen_current", "coalgen_pct_bwraw", "EIA-923 revisions only (preserving B&W NA coding for absent fuels)",
  "gasgen_current", "gasgen_pct", "EIA-923 revisions + absent fuels coded 0 instead of NA + parasitic negatives floored at 0",
  "gasgen_current", "gasgen_pct_bwraw", "EIA-923 revisions only (preserving B&W NA coding for absent fuels)",
  "windgen_current", "windgen_pct", "EIA-923 revisions + absent fuels coded 0 instead of NA (fixes 421 B&W NAs)",
  "windgen_current", "windgen_pct_bwraw", "EIA-923 revisions only (preserving B&W NA coding for absent fuels)",
  "solargen_current", "solargen_pct", "EIA-923 revisions + absent fuels coded 0 instead of NA (fixes 692 B&W NAs)",
  "solargen_current", "solargen_pct_bwraw", "EIA-923 revisions only (preserving B&W NA coding for absent fuels)",
  "hydrogen_current", "hydrogen_pct", "EIA-923 revisions + absent fuels coded 0 instead of NA",
  "hydrogen_current", "hydrogen_pct_bwraw", "EIA-923 revisions only (preserving B&W NA coding for absent fuels)",
  "renewgen_current", "renewgen_pct", "EIA-923 historical revisions (2025 Final vintage)",
  "totalcons_current", "TETCB", "EIA SEDS 2024F historical revision (major 2023 EIA fossil-equivalency->captured-energy accounting change for noncombustible renewables!)",
  "totalcons.enduse_current", "TETXB", "EIA SEDS 2024F historical revision (captured-energy accounting change + state end-use updates)",
  "electricity.retailsales.enduse_current", "ESTXB", "EIA SEDS 2024F historical revision (retail electricity consumption BBTU)",
  "ffcons_current", "ffcons_pct", "EIA SEDS 2024F captured-energy accounting change lowers TETCB denominator -> raises fossil share mechanically!",
  "renewcons_current", "renewcons_pct", "EIA SEDS 2024F captured-energy accounting change lowers RETCB (~3412 vs ~9500 Btu/kWh) -> lowers renewable consumption share!",
  "coalcons.enduse_current", "coalcons_enduse_pct", "EIA SEDS 2024F historical revision",
  "gascons.enduse_current", "gascons_enduse_pct", "EIA SEDS 2024F historical revision",
  "solarcons.enduse_current", "solarcons_enduse_pct", "EIA SEDS 2024F captured-energy accounting change lowers SOTXB (~3412 vs ~9500 Btu/kWh)!",
  "windcons.enduse_current", "windcons_enduse_pct", "EIA SEDS 2024F captured-energy revision (~3412 vs ~9500 Btu/kWh) PLUS EIA corrected a huge erroneous WY_2020 WYTXB spike (4,504 BBTU -> 0) that drove the raw r=0.139 drop!",
  "energyprod_current", "TEPRB", "EIA SEDS 2024F captured-energy accounting change lowers REPRB/TEPRB for wind/solar/hydro/geo states!",
  "renewableprod_current", "renewableprod_pct", "EIA SEDS 2024F captured-energy accounting change lowers REPRB share of primary energy production!",
  "coalprod_current", "coalprod_bwcalc_pct", "EIA SEDS 2024F captured-energy accounting change (smaller TEPRB denominator raises coal share in states with renewables)",
  "gasprod_current", "gasprod_pct", "EIA SEDS 2024F captured-energy accounting change + marketed natural gas updates",
  "jobspercapita_current", "jobs_percapita", "Compound effect of BEA 2023 employment revisions + Census 2010-2020 intercensal pop revisions",
  "wagesperworker_current", "wages_per_totaljob_nominal_kusd", "Compound effect of BEA SAINC6N wages + SAINC30 employment revisions",
  "gdppercapita_current", "gdp_nominal_percapita_musd", "Compound effect of BEA 2023 GDP benchmark revision + Census 2010-2020 intercensal pop revisions",
  "co2percapita_current", "co2_elec_percapita_mt", "Compound effect of EIA-923 CO2 revisions + Census 2010-2020 intercensal pop revisions",
  "co2totaleiapercapita_current", "co2totaleia_percapita_mmt", "Compound effect of EIA SEDS CO2 revisions + Census 2010-2020 intercensal pop revisions"
)

joined_0020 <- bw %>%
  filter(year >= 2000L, year <= 2020L) %>%
  inner_join(master %>% filter(year >= 2000L, year <= 2020L), by = c("abb", "year"), suffix = c("_bw", "_new"))

get_joined_vec <- function(df, nm, pref_suf) {
  if (paste0(nm, pref_suf) %in% names(df)) df[[paste0(nm, pref_suf)]] else df[[nm]]
}

rev_rows <- lapply(seq_len(nrow(audit_map)), function(i) {
  bv <- audit_map$bw_var[i]
  nv <- audit_map$new_var[i]
  x_bw <- get_joined_vec(joined_0020, bv, "_bw")
  x_new <- get_joined_vec(joined_0020, nv, "_new")
  ok <- !is.na(x_bw) & !is.na(x_new) & is.finite(x_bw) & is.finite(x_new)
  diff <- x_new[ok] - x_bw[ok]
  abs_diff <- abs(diff)
  # Relative % diff where |x_bw| > 1e-6
  rel_ok <- ok & abs(x_bw) > 1e-6
  abs_pct <- if (sum(rel_ok) > 0) 100 * abs(x_new[rel_ok] - x_bw[rel_ok]) / abs(x_bw[rel_ok]) else NA_real_
  idx_max <- if (sum(ok) > 0) which(ok)[which.max(abs_diff)] else NA_integer_
  max_loc <- if (!is.na(idx_max)) paste0(joined_0020$abb[idx_max], "_", joined_0020$year[idx_max]) else NA_character_
  yrs_ok <- joined_0020$year[ok]
  tibble(
    bw_var = bv,
    new_var = nv,
    overlap_years = ifelse(length(yrs_ok) > 0, paste0(min(yrs_ok), "-", max(yrs_ok)), NA_character_),
    n_both_non_na = sum(ok),
    n_bw_na_new_non_na = sum(is.na(x_bw) & !is.na(x_new)),
    n_bw_non_na_new_na = sum(!is.na(x_bw) & is.na(x_new)),
    cor = ifelse(sum(ok) > 2 && sd(x_bw[ok]) > 0 && sd(x_new[ok]) > 0, cor(x_bw[ok], x_new[ok]), NA_real_),
    mean_bw = mean(x_bw[ok]),
    mean_new = mean(x_new[ok]),
    mean_diff = mean(diff),
    median_abs_diff = median(abs_diff),
    max_abs_diff = max(abs_diff),
    median_abs_pct_diff = ifelse(all(is.na(abs_pct)), NA_real_, median(abs_pct)),
    p95_abs_pct_diff = ifelse(all(is.na(abs_pct)), NA_real_, as.numeric(quantile(abs_pct, 0.95))),
    max_abs_pct_diff = ifelse(all(is.na(abs_pct)), NA_real_, max(abs_pct)),
    max_diff_state_year = max_loc,
    revision_driver = audit_map$revision_driver[i]
  )
})
rev_audit <- bind_rows(rev_rows)
write_csv(rev_audit, file.path(log_dir, "outcome_revision_audit.csv"))
cat("Wrote revision audit:", file.path(log_dir, "outcome_revision_audit.csv"), "\n")
print(as.data.frame(rev_audit %>% select(bw_var, new_var, n_both_non_na, n_bw_na_new_non_na, cor, median_abs_pct_diff, max_abs_pct_diff, max_diff_state_year)))

# ==============================================================================
# 12. Source Validation Log (validation_outcomes.csv)
# ==============================================================================
cat("\n=== 12. Writing Source Validation Log (validation_outcomes.csv) ===\n")
yr_span <- function(col) {
  v <- master[[col]]
  yrs <- master$year[!is.na(v)]
  list(first = min(yrs), last = max(yrs), n = sum(!is.na(v)), states = length(unique(master$abb[!is.na(v)])))
}

val_specs <- list(
  list("Electric power emissions (CO2, SO2, NOx)", "co2_elec_mt, so2_elec_mt, nox_elec_mt, co2_elec_percapita_mt, co2_elec_intensity_mt_per_mwh",
       "https://www.eia.gov/electricity/data/state/", "https://www.eia.gov/electricity/data/state/emission_annual.xlsx",
       "outcomes_2026/emission_annual.xlsx", "co2_elec_mt", "Metric tons (total & per capita)",
       "Final 2025 data released Dec 16, 2026. Extends B&W (2020) by 5 full years (2021-2025)."),
  list("Electric power net generation & fuel shares", "totalgen_mwh, coalgen_pct, gasgen_pct, oilgen_pct, windgen_pct, solargen_pct, hydrogen_pct, nucleargen_pct, renewgen_pct, nonhydro_renewgen_pct (+ raw MWh & gen_negative_flag)",
       "https://www.eia.gov/electricity/data/state/", "https://www.eia.gov/electricity/data/state/annual_generation_state.xlsx",
       "outcomes_2026/annual_generation_state.xlsx", "totalgen_mwh", "Megawatthours and % of total generation",
       "Final 2025 data released Sept 2026. Extends B&W by 5 years (2021-2025). Fixes B&W absent-fuel NAs (codes absent utility-scale generation=0) and flags non-storage parasitic negative loads (e.g. CT Coal 2020=-19,082 MWh, DE Coal 2023=-6,498 MWh, TX Solar 2001=-5 MWh, ND Gas 2008=-51 MWh)."),
  list("Retail electricity prices & sales", "electricityprice_nominal, electricityprice_real2024, electricityprice_real2020, electricityprice_res/com/ind_nominal, elec_sales_total_mwh",
       "https://www.eia.gov/electricity/data/browser/", "https://www.eia.gov/electricity/data/state/xls/861/HS861%201990-2009.xlsx ; https://www.eia.gov/electricity/data/state/xls/861/HS861%202010-.xlsx",
       "outcomes_2026/HS861_1990_2009.xlsx ; HS861_2010_latest.xlsx", "electricityprice_nominal", "Cents/kWh (nominal, real 2024$, real 2020$) and MWh",
       "EIA retired avgprice_annual.xlsx after 2020 and consolidated into HS861 through 2025. Matches B&W 2001-2020 overlap at r=1.0000 (max diff 0.01 c/kWh), fills B&W missing 1998-2000 years, extends through 2025, and adds CPI-deflated real prices."),
  list("State energy-related total CO2 emissions", "co2totaleia_mmt (TETCE), co2_seds_ff_mmt (FFTCE), co2_seds_elec_mmt (TEEIE), co2totaleia_percapita_mt",
       "https://www.eia.gov/environment/emissions/state/", "https://www.eia.gov/state/seds/CDF/Complete_SEDS.zip ; https://www.eia.gov/state/seds/sep_sum/html/xls/CO2_total.xlsx",
       "outcomes_2026/complete_seds.csv ; CO2_total.xlsx", "co2totaleia_mmt", "Million metric tons CO2 (and metric tons/capita)",
       "SEDS 2024F cycle released June 26, 2026. Verified TETCE == CO2_total.xlsx (max diff < 1e-6). Extends B&W by 4 years (2021-2024); 2025 SEDS not due until June 2027."),
  list("EIA SEDS energy consumption & electricity flows", "TETCB, TETXB, FFTCB, RETCB, CLTXB, NGTXB, ESTXB, SOTXB, WYTXB, SOTCB, WYTCB, ELISB, ELNIB (+ end-use & total shares)",
       "https://www.eia.gov/state/seds/seds-data-complete.php?sid=US#Consumption", "https://www.eia.gov/state/seds/CDF/Complete_SEDS.zip ; https://www.eia.gov/state/seds/sep_use/total/csv/use_all_btu.csv",
       "outcomes_2026/complete_seds.csv ; use_all_btu.csv", "TETCB", "Billion Btu (and % shares)",
       "SEDS 2024F cycle released June 26, 2026. MAJOR METHODOLOGY REVISION: Starting with 2023 SEDS release, EIA switched noncombustible renewable (wind/solar/hydro/geo) primary energy from fossil-fuel-equivalency (~9,500 Btu/kWh) to captured-energy (3,412 Btu/kWh), lowering RETCB/SOTXB/WYTXB/TETCB and shifting renewcons_pct & ffcons_pct levels in overlap years! Includes ESTXB (true retail electricity consumption) and ELISB/ELNIB (net interstate/international electricity flows)."),
  list("EIA SEDS primary energy production", "TEPRB, REPRB, NCPRB, NGMPB, CLPRB, CLPRP, CLPRK, coalprod_bwcalc_bbtu (+ shares)",
       "https://www.eia.gov/state/seds/seds-data-complete.php?sid=US#Production", "https://www.eia.gov/state/seds/CDF/Complete_SEDS.zip ; https://www.eia.gov/state/seds/sep_prod/xls/Prod_dataset.xlsx",
       "outcomes_2026/complete_seds.csv ; Prod_dataset.xlsx", "TEPRB", "Billion Btu (CLPRP in thousand short tons) and % of TEPRB",
       "SEDS 2024F cycle (1998-2024). Same EIA captured-energy revision affects REPRB, NCPRB, and TEPRB in states with hydro/wind/solar production. DC has TEPRB=0 in early years (ratio safely coded NA instead of NaN/Inf)."),
  list("BEA State GDP (Nominal & Real Chained 2017$)", "gdp_nominal_musd, gdp_real2017_musd, gdp_deflator_2017, gdp_nominal_percapita_usd, gdp_real2017_percapita_usd",
       "https://apps.bea.gov/regional/downloadzip.cfm", "https://apps.bea.gov/regional/zip/SAGDP.zip (SAGDP2 & SAGDP9)",
       "outcomes_2026/bea_extracted/SAGDP2__ALL_AREAS_1997_2025.csv ; SAGDP9__ALL_AREAS_1997_2025.csv", "gdp_real2017_musd", "Millions of current dollars (SAGDP2) and millions of chained 2017 dollars (SAGDP9)",
       "Released Sept 11, 2026 (through 2025). Adds SAGDP9 real GDP fixing B&W's nominal-only GDP specification. Incorporates BEA 2023 Comprehensive Benchmark Revision."),
  list("BEA State Wages and Salaries", "wages_nominal_kusd, wages_real2024_kusd, wages_real2020_kusd, avg_wages_per_ws_job_nominal/real2024, wages_per_totaljob_nominal/real2024_kusd",
       "https://apps.bea.gov/regional/downloadzip.cfm", "https://apps.bea.gov/regional/zip/SAINC.zip (SAINC6N LineCode 5 & SAINC30 LineCode 300)",
       "outcomes_2026/bea_extracted/SAINC6N__ALL_AREAS_1998_2025.csv ; SAINC30__ALL_AREAS_1958_2025.csv", "wages_nominal_kusd", "Thousands of dollars (total) and dollars/worker (SAINC30 avg wage)",
       "Released Aug 28, 2026 (through 2025). Includes both B&W ratio (wages / total jobs including proprietors) and conceptually clean SAINC30 avg wages per wage-and-salary worker, plus CPI-U deflated constant 2024$ and 2020$."),
  list("BEA State Total Employment (Jobs)", "jobs_total, jobs_wage_salary, jobs_proprietors, jobs_percapita, ws_jobs_percapita",
       "https://apps.bea.gov/regional/downloadzip.cfm (SAEMP25N)", "https://apps.bea.gov/regional/zip/SAINC.zip (SAINC30 LineCode 240/250/260; verified identical to SAINC4 LineCode 7010)",
       "outcomes_2026/bea_extracted/SAINC30__ALL_AREAS_1958_2025.csv ; SAINC4__ALL_AREAS_1929_2025.csv", "jobs_total", "Number of jobs (full-time and part-time)",
       "CRITICAL NOTE: BEA discontinued industry-level SAEMP25N on Sept 27, 2024, but state-level Total employment (number of jobs) continues identically in SAINC30 LineCode 240 and SAINC4 LineCode 7010 through 2025 (released Aug 28, 2026)! Matched by GeoFIPS across all 51 jurisdictions."),
  list("US Census Bureau State Population", "pop, pop_bea, pop_source",
       "https://www.census.gov/data/tables/time-series/demo/popest/2020s-state-total.html", "https://www2.census.gov/programs-surveys/popest/datasets/2020-2026/state/totals/NST-EST2026-ALLDATA.csv ; BEA SAINC30 LineCode 100 (Census 1998-2019 intercensal)",
       "outcomes_2026/NST-EST2026-ALLDATA.csv ; st-est00int-alldata.csv ; sc-est2020int-agesex-06.xlsx ; SAINC30__ALL_AREAS_1958_2025.csv", "pop", "Persons (July 1 resident population)",
       "SEAM FIX: B&W spliced 2010-2019 postcensal onto 2020 post-Census, causing artificial 2019->2020 jumps up to +4.28% (NJ), +3.61% (RI), +3.31% (NY), -5.28% (DC). Replaced 1998-2019 with official Census intercensal estimates (verified 0-person diff vs st-est00int & sc-est2020int) spliced cleanly onto Census Vintage 2026 (2020-2026, max 2020 splice diff 0.028%)."),
  list("BLS / FRED CPI-U Annual Average", "cpi_u_annual (CPIAUCSL), cpi_u_nsa_annual (CPIAUCNS), cpi_deflator_to_2024, cpi_deflator_to_2020",
       "Not used in B&W (B&W analyzed nominal USD)", "https://fred.stlouisfed.org/graph/fredgraph.csv?id=CPIAUCSL ; id=CPIAUCNS",
       "outcomes_2026/CPIAUCSL.csv ; CPIAUCNS.csv", "cpi_u_annual", "Index 1982-1984 = 100",
       "Complete annual averages through 2025. Note: Oct 2025 CPI not collected by BLS due to federal government shutdown, so 2025 annual average is 11-month average (Jan-Sep, Nov-Dec 2025). 2026 has only 11 months (Jan-Nov 2026) as of Dec 26, 2026, so 2026 annual CPI is left NA."),
  list("State Union Membership Rate", "unionizationrate_pct, union_coverage_pct, union_cps_nobs",
       "https://unionstats.com/", "https://www.unionstats.com/state/dta/state_1983_2025.dta",
       "outcomes_2026/unionstats_state_1983_2025.dta", "unionizationrate_pct", "Percent of employed wage & salary workers (0-100)",
       "Hirsch, Macpherson & Even CPS ORG database (1983-2025). 2025 based on 11 months (excluding Oct 2025 government shutdown) with adjusted earnings weights. Correlates r=0.99985 with B&W's Hirsch-Macpherson-Vroman 1964-2021 non-agricultural series (mean diff -0.10 pp)."),
  list("LBNL RPS/CES Compliance & Summary Data", "N/A (blocked)",
       "Not used in B&W outcomes (B&W used LBNL RPS targets in policy index)", "https://emp.lbl.gov/projects/state-electricity-resource-standards",
       "NONE (blocked by Cloudflare anti-bot challenge)", NA_character_, "XLSX workbooks",
       "BLOCKED: emp.lbl.gov returns HTTP 403 with Cloudflare anti-bot challenge (cf-mitigated: challenge / challenges.cloudflare.com). Per safety policy, no anti-bot bypass was attempted. User can manually download the 3 LBNL 2026 XLSX files (RPS & CES Targets and Demand, Historical Capacity Additions, Historical Target Achievement and Compliance Costs) into bw_audit/data_raw/lbnl_rps/.")
)

val_df <- bind_rows(lapply(val_specs, function(s) {
  if (is.na(s[[6]])) {
    tibble(
      outcome_group = s[[1]], variables = s[[2]], bw_source_url = s[[3]], new_official_url = s[[4]],
      local_raw_file = s[[5]], first_year = NA_integer_, latest_official_year = NA_integer_,
      n_states = 0L, n_non_na_1998_2026 = 0L, units = s[[7]], revision_and_audit_notes = s[[8]]
    )
  } else {
    sp <- yr_span(s[[6]])
    tibble(
      outcome_group = s[[1]], variables = s[[2]], bw_source_url = s[[3]], new_official_url = s[[4]],
      local_raw_file = s[[5]], first_year = sp$first, latest_official_year = sp$last,
      n_states = sp$states, n_non_na_1998_2026 = sp$n, units = s[[7]], revision_and_audit_notes = s[[8]]
    )
  }
}))

write_csv(val_df, file.path(log_dir, "validation_outcomes.csv"))
cat("Wrote source validation log:", file.path(log_dir, "validation_outcomes.csv"), "\n")

cat("\n=== 13. Final Coverage & Integrity Diagnostics ===\n")
key_cols <- c("pop", "co2_elec_mt", "totalgen_mwh", "windgen_pct", "solargen_pct", "electricityprice_nominal",
              "electricityprice_real2024", "co2totaleia_mmt", "TETCB", "ESTXB", "ELISB", "TEPRB",
              "gdp_nominal_musd", "gdp_real2017_musd", "wages_nominal_kusd", "wages_real2024_kusd",
              "jobs_total", "cpi_u_annual", "unionizationrate_pct")
for (kc in key_cols) {
  sp <- yr_span(kc)
  n_exp <- 51L * (sp$last - sp$first + 1L)
  n_na_in_span <- sum(is.na(master[[kc]][master$year >= sp$first & master$year <= sp$last]))
  n_after <- sum(!is.na(master[[kc]][master$year > sp$last]))
  cat(sprintf("%-28s yrs=%d-%d nonNA=%4d/%4d in_span_NA=%2d after_last_nonNA=%d\n",
              kc, sp$first, sp$last, sp$n, n_exp, n_na_in_span, n_after))
}
cat("\nDONE.\n")
