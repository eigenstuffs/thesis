#!/usr/bin/env Rscript
# Hunt 12 - Step 0: Strictly Discovery-locked schema & raw descriptives inspection
# NEVER touches Holdout A (10 states) or Holdout B (Year >= 2017).

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
  library(readxl)
})

options(scipen = 999, width = 140)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
raw_dir   <- file.path(repo_root, "awh/data_cache/repo_data/replication")
out_dir   <- file.path(repo_root, "awh/outputs")

holdout <- read_csv(file.path(repo_root, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
disc_states <- holdout %>% filter(!holdout_state) %>% pull(State)
state_map <- tibble(StateName = state.name, State = state.abb)
disc_names <- state_map %>% filter(State %in% disc_states) %>% pull(StateName)

cat("Discovery states N =", length(disc_states), "\n")
stopifnot(length(disc_states) == 40)

# 1. EIA_energy.csv (CO2 1970-2016)
cat("\n=== 1. EIA_energy.csv ===\n")
eia_co2_raw <- read_csv(file.path(raw_dir, "outcome_data/EIA_energy.csv"), show_col_types = FALSE)
cat("Cols:", paste(head(names(eia_co2_raw), 15), collapse = ", "), "... total:", ncol(eia_co2_raw), "\n")
cat("First col sample:", paste(head(eia_co2_raw[[1]], 8), collapse = " | "), "\n")

# 2. EIA_StateEnergyProduction.xlsx
cat("\n=== 2. EIA_StateEnergyProduction.xlsx ===\n")
prod_path <- file.path(raw_dir, "outcome_data/EIA_StateEnergyProduction.xlsx")
prod_sheets <- excel_sheets(prod_path)
cat("Sheets:", paste(prod_sheets, collapse = ", "), "\n")
for (sh in prod_sheets) {
  df_sh <- suppressMessages(read_excel(prod_path, sheet = sh, n_max = 8))
  cat("Sheet [", sh, "] cols:", ncol(df_sh), " | first 6 names:", paste(head(names(df_sh), 6), collapse = ", "), "\n")
  cat("  Row 1-4 col1:", paste(df_sh[[1]][1:min(4, nrow(df_sh))], collapse = " | "), "\n")
}

# 3. EIA_annual_totalconsumption_state.csv (SEDS 1960-2016)
cat("\n=== 3. EIA_annual_totalconsumption_state.csv ===\n")
seds_raw <- read_csv(file.path(raw_dir, "outcome_data/EIA_annual_totalconsumption_state.csv"), show_col_types = FALSE)
cat("Cols:", paste(head(names(seds_raw), 10), collapse = ", "), "...", paste(tail(names(seds_raw), 6), collapse = ", "), "\n")
seds_disc <- seds_raw %>% filter(State %in% disc_states)
cat("Unique MSNs in SEDS (Discovery):", n_distinct(seds_disc$MSN), "\n")
key_msns <- c("TETCB","TEICB","TERCB","TECCB","TEACB","TEEIB",
              "CLTCB","CLEIB","CLICB","CLCCB","CLRCB",
              "NGTCB","NGEIB","NGICB","NGRCB","NGCCB",
              "PATCB","PAEIB","PAICB","PAACB","PARCB","DFTCB","DFEIB","RFEIB","MGACB","JFACB","LGACB",
              "NUETB","HYTCB","HYEGB","WYTCB","SOTCB","WDTCB","WDRCB","WDICB","BMTCB",
              "ELISB","LOTCB","RETCB")
present_msns <- intersect(key_msns, unique(seds_disc$MSN))
missing_msns <- setdiff(key_msns, unique(seds_disc$MSN))
cat("Present key MSNs:", paste(present_msns, collapse = ", "), "\n")
cat("Missing key MSNs:", paste(missing_msns, collapse = ", "), "\n")

# Check petroleum electric MSN names in MSN_codes
msn_codes <- read_csv(file.path(raw_dir, "outcome_data/MSN_codes.csv"), show_col_types = FALSE)
cat("Electric-sector (..EIB / ..EGB) MSNs in SEDS:\n")
elec_msns <- tibble(MSN = unique(seds_disc$MSN)) %>%
  filter(grepl("(EIB|EGB|ETB|ISB|TCB)$", MSN)) %>%
  left_join(msn_codes %>% select(MSN, Description, Unit), by = "MSN")
print(elec_msns %>% filter(grepl("EIB|EGB|NUETB|ELISB|LOTCB|TETCB|CLTCB|NGTCB|PATCB|JFACB|LGACB|WDRCB|WDICB|CLICB", MSN)), n = 60)

# 4. Caughey & Warshaw (1932-2016)
cat("\n=== 4. CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta ===\n")
cw_raw <- read_dta(file.path(raw_dir, "validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta"))
cat("Cols:", paste(names(cw_raw), collapse = ", "), "\n")
cw_disc <- cw_raw %>% filter(abb %in% disc_states, year >= 1970, year <= 2016)
cat("CW Discovery 1970-2016 rows:", nrow(cw_disc), "years:", min(cw_disc$year), "-", max(cw_disc$year), "\n")
cw_na <- cw_disc %>% summarise(across(everything(), ~sum(is.na(.))))
print(cw_na)

# 5. EIA_annual_generation_state.csv (1990-2016)
cat("\n=== 5. EIA_annual_generation_state.csv ===\n")
gen_raw <- read_csv(file.path(raw_dir, "outcome_data/EIA_annual_generation_state.csv"), show_col_types = FALSE, skip = 1)
cat("Cols (skip=1):", paste(names(gen_raw), collapse = ", "), "\n")
if (!("YEAR" %in% names(gen_raw) | "Year" %in% names(gen_raw))) {
  gen_raw <- read_csv(file.path(raw_dir, "outcome_data/EIA_annual_generation_state.csv"), show_col_types = FALSE)
  cat("Cols (skip=0):", paste(names(gen_raw), collapse = ", "), "\n")
}
print(head(gen_raw, 4))

# 6. EIA_emission_annual_1990-2020.csv (1990-2016)
cat("\n=== 6. EIA_emission_annual_1990-2020.csv ===\n")
em_raw <- read_csv(file.path(raw_dir, "outcome_data/EIA_emission_annual_1990-2020.csv"), show_col_types = FALSE)
cat("Cols:", paste(names(em_raw), collapse = ", "), "\n")
print(head(em_raw, 4))

# 7. master_panel_v2.rds (Discovery <= 2016)
cat("\n=== 7. master_panel_v2.rds ===\n")
mp <- readRDS(file.path(repo_root, "awh/data_cache/master_panel_v2.rds")) %>%
  filter(State %in% disc_states, Year <= 2016)
cat("master_panel_v2 Discovery rows:", nrow(mp), "years:", min(mp$Year), "-", max(mp$Year), "\n")
cat("Cols matching policy/irt/rps/price/dereg/coal:",
    paste(grep("climate|irt|RPS|EERS|Mandate|Pol_|Price|dereg|coal|CO2|pop|ideol|mass_|policy_", names(mp), ignore.case = TRUE, value = TRUE), collapse = ", "), "\n")

# 8. Population files
cat("\n=== 8. Population files ===\n")
pop90 <- read_csv(file.path(raw_dir, "population/state_population_estimates_9099.csv"), show_col_types = FALSE)
cat("pop90 cols:", paste(names(pop90), collapse = ", "), "\n")
cat("raw_prices.csv check (1970-2016):\n")
pr_head <- read.csv(file.path(repo_root, "awh/data_cache/repo_data/extra_history/raw_prices.csv"), nrows = 5)
cat("raw_prices cols:", paste(head(names(pr_head), 10), collapse = ", "), "...", paste(tail(names(pr_head), 6), collapse = ", "), "\n")
