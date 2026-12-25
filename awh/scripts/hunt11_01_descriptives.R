# ==============================================================================
# Wave-3 Hunter 11: Step 1 — Raw Data Descriptives & Discovery Panel Audit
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
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# 1. Load Holdout Split & Enforce Discovery Lock IMMEDIATELY
split_df <- read_csv(file.path(base_dir, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
disc_states <- split_df %>% filter(holdout_state == FALSE) %>% pull(State)
holdout_states <- split_df %>% filter(holdout_state == TRUE) %>% pull(State)
stopifnot(length(disc_states) == 40, length(holdout_states) == 10)
cat("Discovery states (", length(disc_states), "): ", paste(sort(disc_states), collapse=", "), "\n")
cat("EXCLUDED Holdout A states: ", paste(sort(holdout_states), collapse=", "), "\n\n")

# 2. Check Border Pairs (Discovery-only)
borders <- read_csv(file.path(base_dir, "awh/data_cache/state_borders.csv"), show_col_types = FALSE)
borders_disc <- borders %>% filter(State1 %in% disc_states & State2 %in% disc_states)
cat("Total border pairs:", nrow(borders), "| Discovery-only border pairs:", nrow(borders_disc), "\n\n")

# 3. Load and IMMEDIATELY filter raw_shormccarty.dta
sm_raw <- read_dta(file.path(base_dir, "awh/data_cache/repo_data/data/raw_shormccarty.dta"))
cat("=== raw_shormccarty.dta columns (", ncol(sm_raw), ") ===\n")
cat(paste(names(sm_raw), collapse = ", "), "\n")
# Check state/year column names
state_col_sm <- intersect(names(sm_raw), c("st", "state", "State", "abb", "state_abb"))
year_col_sm  <- intersect(names(sm_raw), c("year", "Year"))
cat("SM state col:", state_col_sm, "| year col:", year_col_sm, "\n")

sm_disc <- sm_raw %>%
  rename(State = all_of(state_col_sm[1]), Year = all_of(year_col_sm[1])) %>%
  mutate(State = as.character(State), Year = as.integer(Year)) %>%
  filter(State %in% disc_states, Year <= 2016)

cat("SM discovery rows:", nrow(sm_disc), "| Years:", min(sm_disc$Year), "to", max(sm_disc$Year),
    "| Unique states:", n_distinct(sm_disc$State), "\n\n")

# 4. Load and IMMEDIATELY filter policies_updated.csv
pol_raw <- read_csv(file.path(base_dir, "awh/data_cache/repo_data/replication/policies_updated.csv"), show_col_types = FALSE)
cat("=== policies_updated.csv columns (", ncol(pol_raw), ") ===\n")
cat(paste(names(pol_raw), collapse = ", "), "\n")
state_col_pol <- intersect(names(pol_raw), c("st", "state", "State", "abb", "state_abb", "state_po", "State_Abb"))
year_col_pol  <- intersect(names(pol_raw), c("year", "Year"))
cat("POL state col:", state_col_pol, "| year col:", year_col_pol, "\n")
cat("Sample POL state values:", paste(head(unique(pol_raw[[state_col_pol[1]]]), 10), collapse=", "), "\n")

# Handle state name vs abbreviation if needed
pol_states_sample <- unique(pol_raw[[state_col_pol[1]]])
if (!all(disc_states %in% pol_states_sample)) {
  # Map state.name -> state.abb
  name_to_abb <- setNames(state.abb, state.name)
  pol_raw <- pol_raw %>%
    mutate(State = ifelse(.data[[state_col_pol[1]]] %in% state.abb,
                          .data[[state_col_pol[1]]],
                          name_to_abb[.data[[state_col_pol[1]]]]))
} else {
  pol_raw <- pol_raw %>% rename(State = all_of(state_col_pol[1]))
}
pol_disc <- pol_raw %>%
  rename(Year = all_of(year_col_pol[1])) %>%
  mutate(State = as.character(State), Year = as.integer(Year)) %>%
  filter(State %in% disc_states, Year <= 2016)

cat("POL discovery rows:", nrow(pol_disc), "| Years:", min(pol_disc$Year), "to", max(pol_disc$Year),
    "| Unique states:", n_distinct(pol_disc$State), "\n\n")

# 5. Load and IMMEDIATELY filter master_panel_v2.rds
mp_raw <- readRDS(file.path(base_dir, "awh/data_cache/master_panel_v2.rds"))
mp_disc <- mp_raw %>%
  filter(State %in% disc_states, Year <= 2016)
cat("=== master_panel_v2.rds discovery ===\n")
cat("Rows:", nrow(mp_disc), "| Cols:", ncol(mp_disc), "| Years:", min(mp_disc$Year), "to", max(mp_disc$Year),
    "| Unique states:", n_distinct(mp_disc$State), "\n")
cat("Key columns matching leg/pol/irt/econ/soc/gov/rep/dem/rps/eers/polar:\n")
key_mp_cols <- grep("irt|RPS|EERS|Pol_|policy|Leg|Gov|Rep|Dem|Polar|Split|Control|Trifecta|Chamber|Maj|Min|Region|CO2|Carbon|Mass|Opinion|Cap|Tax|GHG|EE",
                    names(mp_disc), ignore.case = TRUE, value = TRUE)
cat(paste(key_mp_cols, collapse = ", "), "\n\n")

# 6. Detailed Descriptives of Shor-McCarty columns (1993-2016, 40 Discovery states)
sm_num_cols <- sm_disc %>% select(-State, -Year) %>% select(where(is.numeric)) %>% names()

calc_panel_stats <- function(df, vars) {
  bind_rows(lapply(vars, function(v) {
    x <- df[[v]]
    n_tot <- length(x)
    n_ok  <- sum(!is.na(x))
    n_na  <- sum(is.na(x))
    if (n_ok == 0) {
      return(tibble(var = v, n_tot = n_tot, n_ok = 0, n_na = n_na, pct_na = 100,
                    mean = NA_real_, sd_total = NA_real_, sd_between = NA_real_, sd_within = NA_real_,
                    min = NA_real_, p10 = NA_real_, median = NA_real_, p90 = NA_real_, max = NA_real_,
                    n_states_present = 0, first_yr = NA_integer_, last_yr = NA_integer_))
    }
    tmp <- df %>% select(State, Year, val = all_of(v)) %>% filter(!is.na(val))
    st_means <- tmp %>% group_by(State) %>% summarise(m = mean(val), .groups = "drop")
    tmp2 <- tmp %>% left_join(st_means, by = "State") %>% mutate(w = val - m)
    tibble(
      var = v, n_tot = n_tot, n_ok = n_ok, n_na = n_na, pct_na = round(100 * n_na / n_tot, 2),
      mean = mean(tmp$val), sd_total = sd(tmp$val),
      sd_between = sd(st_means$m), sd_within = sd(tmp2$w),
      min = min(tmp$val), p10 = quantile(tmp$val, 0.10), median = median(tmp$val),
      p90 = quantile(tmp$val, 0.90), max = max(tmp$val),
      n_states_present = n_distinct(tmp$State),
      first_yr = min(tmp$Year), last_yr = max(tmp$Year)
    )
  }))
}

sm_stats <- calc_panel_stats(sm_disc, sm_num_cols)
write_csv(sm_stats, file.path(out_dir, "hunt11_01_shormccarty_descriptives.csv"))
cat("=== Shor-McCarty Key Descriptives (Discovery 1993-2016) ===\n")
print(sm_stats %>% select(var, n_ok, pct_na, mean, sd_total, sd_between, sd_within, min, max, n_states_present, first_yr, last_yr), n = 40)

# Check missingness by year and by state in Shor-McCarty
sm_miss_yr <- sm_disc %>%
  group_by(Year) %>%
  summarise(
    n_rows = n(),
    hou_chamber_ok = sum(!is.na(hou_chamber)),
    sen_chamber_ok = sum(!is.na(sen_chamber)),
    hou_maj_ok = sum(!is.na(hou_majority)),
    sen_maj_ok = sum(!is.na(sen_majority)),
    hou_min_ok = sum(!is.na(hou_minority)),
    sen_min_ok = sum(!is.na(sen_minority)),
    h_dist_ok = sum(!is.na(h_distance)),
    s_dist_ok = sum(!is.na(s_distance)),
    h_rep_sd_ok = sum(!is.na(h_rep_sd)),
    h_dem_sd_ok = sum(!is.na(h_dem_sd)),
    .groups = "drop"
  )
write_csv(sm_miss_yr, file.path(out_dir, "hunt11_01_shormccarty_missing_by_year.csv"))
cat("\n=== Shor-McCarty Non-Missing Counts by Year (Discovery) ===\n")
print(sm_miss_yr, n = 30)

sm_miss_st <- sm_disc %>%
  group_by(State) %>%
  summarise(
    n_yrs = n(),
    min_yr = min(Year), max_yr = max(Year),
    hou_chamber_na = sum(is.na(hou_chamber)),
    sen_chamber_na = sum(is.na(sen_chamber)),
    hou_maj_na = sum(is.na(hou_majority)),
    sen_maj_na = sum(is.na(sen_majority)),
    h_dist_na = sum(is.na(h_distance)),
    s_dist_na = sum(is.na(s_distance)),
    .groups = "drop"
  ) %>%
  filter(hou_chamber_na > 0 | sen_chamber_na > 0 | hou_maj_na > 0 | sen_maj_na > 0)
cat("\n=== States with ANY Missingness in Core Shor-McCarty Vars (1993-2016) ===\n")
print(sm_miss_st, n = 40)

# 7. Ordinal Policy Distributions in policies_updated.csv (1993-2016 and 1998-2016 in Discovery)
pol_num_cols <- pol_disc %>% select(-State, -Year) %>% select(where(is.numeric)) %>% names()
pol_dist_list <- lapply(pol_num_cols, function(v) {
  sub93 <- pol_disc %>% filter(Year >= 1993, Year <= 2016)
  vals <- sub93[[v]]
  tab <- table(vals, useNA = "ifany")
  # Also count state-year transitions (0->1, 0->2, 1->2, 2->1, 2->0, 1->0, etc.)
  tr <- sub93 %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(prev = lag(.data[[v]]), curr = .data[[v]]) %>%
    ungroup() %>%
    filter(!is.na(prev), !is.na(curr), prev != curr) %>%
    mutate(trans = paste0(prev, "->", curr)) %>%
    count(trans)
  trans_str <- if (nrow(tr) == 0) "none" else paste0(tr$trans, ":", tr$n, collapse = "; ")
  tibble(
    policy = v,
    n_obs_93_16 = sum(!is.na(vals)),
    n_na_93_16 = sum(is.na(vals)),
    unique_vals = paste(sort(unique(na.omit(vals))), collapse = ","),
    n_eq0 = sum(vals == 0, na.rm = TRUE),
    n_eq1 = sum(vals == 1, na.rm = TRUE),
    n_eq2 = sum(vals == 2, na.rm = TRUE),
    n_eq3 = sum(vals == 3, na.rm = TRUE),
    n_gt0_states = n_distinct(sub93$State[!is.na(vals) & vals > 0]),
    n_eq1_states = n_distinct(sub93$State[!is.na(vals) & vals == 1]),
    n_ge2_states = n_distinct(sub93$State[!is.na(vals) & vals >= 2]),
    transitions_93_16 = trans_str
  )
})
pol_dist <- bind_rows(pol_dist_list)
write_csv(pol_dist, file.path(out_dir, "hunt11_01_policies_ordinal_descriptives.csv"))
cat("\n=== policies_updated.csv Ordinal Breakdown (Discovery 1993-2016) ===\n")
print(pol_dist, n = 40, width = 200)

# 8. Check correlation & divergence between ChamberMedian and MajorityMedian in Discovery 1993-2016
sm_derived <- sm_disc %>%
  mutate(
    ChamberMedian  = rowMeans(cbind(hou_chamber, sen_chamber), na.rm = TRUE),
    MajorityMedian = rowMeans(cbind(hou_majority, sen_majority), na.rm = TRUE),
    MinorityMedian = rowMeans(cbind(hou_minority, sen_minority), na.rm = TRUE),
    MajDist        = rowMeans(cbind(h_distance, s_distance), na.rm = TRUE),
    ChambSD        = rowMeans(cbind(h_chamber_sd, s_chamber_sd), na.rm = TRUE),
    RepSD          = rowMeans(cbind(h_rep_sd, s_rep_sd), na.rm = TRUE),
    DemSD          = rowMeans(cbind(h_dem_sd, s_dem_sd), na.rm = TRUE),
    # Clean two-chamber version (strictly non-missing both chambers, excludes NE unicameral)
    BothChambers_ok = !is.na(hou_chamber) & !is.na(sen_chamber) & !is.na(hou_majority) & !is.na(sen_majority)
  ) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    d_Chamb = ChamberMedian - lag(ChamberMedian),
    d_Maj   = MajorityMedian - lag(MajorityMedian),
    d_h_chamb = hou_chamber - lag(hou_chamber),
    d_h_maj   = hou_majority - lag(hou_majority),
    d_s_chamb = sen_chamber - lag(sen_chamber),
    d_s_maj   = sen_majority - lag(sen_majority)
  ) %>%
  ungroup()

cat("\n=== Chamber vs Majority Median Correlations & Jump Structure (Discovery 1993-2016) ===\n")
cat("Level cor(ChamberMedian, MajorityMedian):", cor(sm_derived$ChamberMedian, sm_derived$MajorityMedian, use = "complete.obs"), "\n")
cat("First-diff cor(d_Chamb, d_Maj):", cor(sm_derived$d_Chamb, sm_derived$d_Maj, use = "complete.obs"), "\n")
cat("House level cor:", cor(sm_derived$hou_chamber, sm_derived$hou_majority, use = "complete.obs"),
    "| FD cor:", cor(sm_derived$d_h_chamb, sm_derived$d_h_maj, use = "complete.obs"), "\n")
cat("Senate level cor:", cor(sm_derived$sen_chamber, sm_derived$sen_majority, use = "complete.obs"),
    "| FD cor:", cor(sm_derived$d_s_chamb, sm_derived$d_s_maj, use = "complete.obs"), "\n")

# Count narrow-flip natural experiments: |d_Maj| > 0.5 while |d_Chamb| < 0.2
cat("\nNarrow-flip counts (avg chambers): |d_Maj|>0.5 & |d_Chamb|<0.2 :",
    sum(abs(sm_derived$d_Maj) > 0.5 & abs(sm_derived$d_Chamb) < 0.2, na.rm = TRUE), "\n")
cat("Narrow-flip counts (House): |d_h_maj|>0.5 & |d_h_chamb|<0.2 :",
    sum(abs(sm_derived$d_h_maj) > 0.5 & abs(sm_derived$d_h_chamb) < 0.2, na.rm = TRUE), "\n")
cat("Narrow-flip counts (Senate): |d_s_maj|>0.5 & |d_s_chamb|<0.2 :",
    sum(abs(sm_derived$d_s_maj) > 0.5 & abs(sm_derived$d_s_chamb) < 0.2, na.rm = TRUE), "\n")
cat("Narrow-flip counts (House): |d_h_maj|>0.5 & |d_h_chamb|<0.3 :",
    sum(abs(sm_derived$d_h_maj) > 0.5 & abs(sm_derived$d_h_chamb) < 0.3, na.rm = TRUE), "\n")
cat("Narrow-flip counts (Senate): |d_s_maj|>0.5 & |d_s_chamb|<0.3 :",
    sum(abs(sm_derived$d_s_maj) > 0.5 & abs(sm_derived$d_s_chamb) < 0.3, na.rm = TRUE), "\n")

# Inspect big Majority jumps vs Chamber jumps
big_jumps <- sm_derived %>%
  filter(abs(d_h_maj) > 0.5 | abs(d_s_maj) > 0.5) %>%
  select(State, Year, d_h_maj, d_h_chamb, d_s_maj, d_s_chamb, d_Maj, d_Chamb)
write_csv(big_jumps, file.path(out_dir, "hunt11_01_majority_jumps.csv"))
cat("Total state-years with |d_h_maj|>0.5 or |d_s_maj|>0.5:", nrow(big_jumps), "\n")
print(head(big_jumps, 25))
