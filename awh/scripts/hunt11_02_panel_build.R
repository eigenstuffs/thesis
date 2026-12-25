# ==============================================================================
# Wave-3 Hunter 11: Step 2 — Build Discovery-Locked 1993-2016 Panel & Check Coverage
# STRICT DISCOVERY LOCK: 40 Discovery States ONLY, Year <= 2016 ONLY
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(haven)
  library(tibble)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir  <- file.path(base_dir, "awh/outputs")

# 1. Enforce Discovery Lock
split_df <- read_csv(file.path(base_dir, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
disc_states <- split_df %>% filter(holdout_state == FALSE) %>% pull(State)
stopifnot(length(disc_states) == 40)

# 2. Inspect state_climate_policy_liberalism.csv & cleaned_data_for_analysis.Rda (strictly filtered)
clim_irt_raw <- read_csv(file.path(base_dir, "awh/data_cache/repo_data/replication/policy_index_outputs/state_climate_policy_liberalism.csv"), show_col_types = FALSE)
cat("state_climate_policy_liberalism cols:", paste(names(clim_irt_raw), collapse=", "), "\n")
st_col <- intersect(names(clim_irt_raw), c("abb", "st", "state", "State"))[1]
yr_col <- intersect(names(clim_irt_raw), c("year", "Year"))[1]
clim_irt_disc <- clim_irt_raw %>%
  rename(State = all_of(st_col), Year = all_of(yr_col)) %>%
  mutate(State = as.character(State), Year = as.integer(Year)) %>%
  filter(State %in% disc_states, Year <= 2016)
cat("clim_irt_disc rows:", nrow(clim_irt_disc), "| Years:", min(clim_irt_disc$Year), "to", max(clim_irt_disc$Year), "\n")

env_clean <- new.env()
load(file.path(base_dir, "awh/data_cache/repo_data/replication/cleaned_data_for_analysis.Rda"), envir = env_clean)
cat("Objects in cleaned_data_for_analysis.Rda:", paste(ls(env_clean), collapse=", "), "\n")
for (nm in ls(env_clean)) {
  obj <- env_clean[[nm]]
  if (is.data.frame(obj)) {
    cat("  DF", nm, "dim:", nrow(obj), "x", ncol(obj), "\n")
    cat("  Cols:", paste(names(obj), collapse=", "), "\n")
  }
}

# 3. Check master_panel_v2.rds columns for governor/elections/Caughey-Warshaw
mp_disc <- readRDS(file.path(base_dir, "awh/data_cache/master_panel_v2.rds")) %>%
  filter(State %in% disc_states, Year <= 2016)
gov_cols <- grep("gov|exec|trifecta|elec|party|pres|dem_share|rep_share|cw_|policy_updated", names(mp_disc), ignore.case = TRUE, value = TRUE)
cat("\nMaster panel gov/party/policy cols:\n", paste(gov_cols, collapse=", "), "\n")

# Check all 354 column names in master_panel_v2.rds briefly to ensure we didn't miss governor data
cat("\nAny column containing 'gov' or 'dem' or 'rep' or 'split':\n")
cat(paste(grep("gov|dem|rep|split|trif|leg|chamber|maj|min", names(mp_disc), ignore.case=TRUE, value=TRUE), collapse=", "), "\n")

# 4. Check raw_shormccarty missingness details (which states in 1993-2016)
sm_disc <- read_dta(file.path(base_dir, "awh/data_cache/repo_data/data/raw_shormccarty.dta")) %>%
  rename(State = st, Year = year) %>%
  mutate(State = as.character(State), Year = as.integer(Year)) %>%
  filter(State %in% disc_states, Year <= 2016)

cat("\nStates available in 1993-1995 in Shor-McCarty (Discovery):\n")
sm_disc %>%
  filter(Year %in% 1993:1997, !is.na(hou_chamber) | !is.na(sen_chamber)) %>%
  group_by(Year) %>%
  summarise(n = n(), states = paste(sort(State), collapse=","), .groups = "drop") %>%
  print(n = 10, width = 200)

cat("\nMissing state-years in Shor-McCarty during 1998-2016 (excluding NE hou):\n")
sm_disc %>%
  filter(Year >= 1998, Year <= 2016) %>%
  filter(is.na(sen_chamber) | (State != "NE" & is.na(hou_chamber))) %>%
  select(State, Year, hou_chamber, sen_chamber, hou_majority, sen_majority) %>%
  print(n = 50)

# 5. Check Caughey-Warshaw availability back to 1993 from cleaned_data_for_analysis.Rda or elsewhere
# Inspect repo_data for any other .csv / .dta / .rds with Caughey-Warshaw
cw_files <- list.files(file.path(base_dir, "awh/data_cache/repo_data"), pattern = "caughey|warshaw|policy|mass|gov|part", recursive = TRUE, ignore.case = TRUE, full.names = TRUE)
cat("\nFiles matching caughey/warshaw/policy/mass/gov/part in repo_data:\n")
cat(paste(cw_files, collapse = "\n"), "\n")

# Check cleaned_data_for_analysis.Rda year range for Discovery states
for (nm in ls(env_clean)) {
  obj <- env_clean[[nm]]
  if (is.data.frame(obj)) {
    st_c <- intersect(names(obj), c("abb", "st", "state", "State"))
    yr_c <- intersect(names(obj), c("year", "Year"))
    if (length(st_c) > 0 && length(yr_c) > 0) {
      sub <- obj %>%
        filter(.data[[st_c[1]]] %in% disc_states, .data[[yr_c[1]]] <= 2016)
      cat("\nIn", nm, "(Discovery, <=2016): rows=", nrow(sub),
          "Years:", min(sub[[yr_c[1]]], na.rm=TRUE), "to", max(sub[[yr_c[1]]], na.rm=TRUE), "\n")
    }
  }
}
