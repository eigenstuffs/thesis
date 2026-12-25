# hunt13_00_inspect.R
# Strictly Discovery states (40) and Year <= 2016!
suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(tidyr)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
holdout <- fread(file.path(base_dir, "awh/logs/holdout_split.csv"))
disc_states <- holdout[holdout_state == FALSE, State]
stopifnot(length(disc_states) == 40)
cat("Discovery states (", length(disc_states), "):", paste(sort(disc_states), collapse=", "), "\n")

# Borders
borders <- fread(file.path(base_dir, "awh/data_cache/state_borders.csv"))
disc_borders <- borders[State1 %in% disc_states & State2 %in% disc_states]
cat("Discovery-only border pairs:", nrow(disc_borders), "\n")

# Master panel v2
mp <- readRDS(file.path(base_dir, "awh/data_cache/master_panel_v2.rds"))
mp <- as.data.table(mp)
cat("Master panel columns (", ncol(mp), "):\n")
print(names(mp))
# Check state identifier column
state_col <- intersect(c("State", "state", "StateAbbr", "st"), names(mp))
year_col <- intersect(c("Year", "year"), names(mp))
cat("State col:", state_col, "Year col:", year_col, "\n")

mp_disc <- mp[get(state_col[1]) %in% disc_states & get(year_col[1]) <= 2016]
cat("Master panel discovery rows:", nrow(mp_disc), "Year range:", range(mp_disc[[year_col[1]]], na.rm=TRUE), "\n")

# Check key policy / political / energy variables in mp_disc
key_patterns <- c("dereg", "decoupl", "eers", "rps", "irt", "unified", "dem", "rep", "price", "elec", "mandate", "pol_", "pop", "gdp", "mfg", "fossil", "coal", "gas", "oil", "opinion", "polar", "shor", "mccarty", "leg", "gov", "w4_")
matched_cols <- unique(unlist(lapply(key_patterns, function(p) grep(p, names(mp_disc), ignore.case=TRUE, value=TRUE))))
cat("\nMatched policy/political/energy cols (", length(matched_cols), "):\n")
print(sort(matched_cols))

# Inspect BEA files
bea_gdp_path <- file.path(base_dir, "awh/data_cache/repo_data/replication/outcome_data/StateGDP/SAGDP2N__ALL_AREAS_1997_2021.csv")
bea_gdp1_path <- file.path(base_dir, "awh/data_cache/repo_data/replication/outcome_data/StateGDP/SAGDP1__ALL_AREAS_1997_2021.csv")
bea_emp_path <- file.path(base_dir, "awh/data_cache/repo_data/replication/outcome_data/StateEmployment/SAEMP25N__ALL_AREAS_1998_2020.csv")
bea_inc_path <- file.path(base_dir, "awh/data_cache/repo_data/replication/outcome_data/StateEmployment/SAINC6N__ALL_AREAS_1998_2021.csv")

inspect_bea <- function(path, label) {
  df <- fread(path, fill=TRUE)
  cat("\n===", label, "===\n")
  cat("Cols:", paste(names(df), collapse=", "), "\n")
  cat("Unique units:", paste(unique(df$Unit), collapse="; "), "\n")
  # Map state names to abbr
  st_map <- data.table(GeoName = state.name, State = state.abb)
  df_st <- merge(df, st_map, by = "GeoName")
  df_st <- df_st[State %in% disc_states]
  cat("Matched discovery states:", uniqueN(df_st$State), "\n")
  lines <- unique(df_st[, .(LineCode, IndustryClassification, Description, Unit)])
  lines <- lines[order(as.numeric(LineCode))]
  print(lines, nrows=120)
}

inspect_bea(bea_gdp_path, "SAGDP2N (Current-Dollar GDP by Industry)")
inspect_bea(bea_gdp1_path, "SAGDP1 (Summary GDP)")
inspect_bea(bea_emp_path, "SAEMP25N (Total Employment by Industry)")
inspect_bea(bea_inc_path, "SAINC6N (Compensation by Industry)")
