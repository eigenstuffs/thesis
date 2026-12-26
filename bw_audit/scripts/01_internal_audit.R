#!/usr/bin/env Rscript
# Phase 1: Comprehensive Internal Audit of Bergquist & Warshaw (2023)
# Audits every raw policy file, policies_updated.csv, policies_long.csv,
# IRT outputs, posterior samples, outcome_data, population, covariates,
# cleaned_data_for_analysis.Rda, and all 4 replication scripts.

suppressPackageStartupMessages({
  library(tidyverse)
  library(readxl)
  library(fixest)
})

rep_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication"
out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit/logs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cat("=================================================================\n")
cat("PHASE 1: INTERNAL AUDIT OF BERGQUIST & WARSHAW (2023)\n")
cat("=================================================================\n\n")

# -------------------------------------------------------------------------
# 1. AUDIT ALL RAW POLICY FILES vs policies_long.csv vs policies_updated.csv
# -------------------------------------------------------------------------
cat("--- 1. RAW POLICY FILES INVENTORY & INTEGRITY ---\n")
pol_files <- list.files(file.path(rep_dir, "policy_data"), pattern = "\\.csv$", full.names = TRUE)
pol_long <- read_csv(file.path(rep_dir, "policies_long.csv"), show_col_types = FALSE)
pol_wide <- read_csv(file.path(rep_dir, "policies_updated.csv"), show_col_types = FALSE)
codebook_pol <- read_csv(file.path(rep_dir, "codebooks/codebook_policies_withlinks.csv"), show_col_types = FALSE)

cat("policies_long.csv rows:", nrow(pol_long), "| unique variables:", length(unique(pol_long$variable)), "\n")
cat("policies_long.csv variables:\n")
print(sort(unique(pol_long$variable)))
cat("policies_long.csv drop column values:\n")
print(table(pol_long$drop, useNA = "always"))
cat("policies_long.csv abbs (n=", length(unique(pol_long$abb)), "):\n")
print(sort(unique(pol_long$abb), na.last = TRUE))

cat("\npolicies_updated.csv rows:", nrow(pol_wide), "| cols:", ncol(pol_wide), "\n")
cat("policies_updated.csv years:", min(pol_wide$year, na.rm=TRUE), "to", max(pol_wide$year, na.rm=TRUE), "\n")
cat("policies_updated.csv abbs (n=", length(unique(pol_wide$abb)), "):\n")
print(sort(unique(pol_wide$abb), na.last = TRUE))

# Check value vs value_real in policies_long
diff_val_real <- pol_long %>%
  filter(!is.na(value) & !is.na(value_real) & abs(value - value_real) > 1e-8)
cat("\nVariables where value != value_real in policies_long.csv:\n")
print(diff_val_real %>% count(variable))

na_mismatch <- pol_long %>%
  filter(is.na(value) != is.na(value_real))
cat("Rows where is.na(value) != is.na(value_real):", nrow(na_mismatch), "\n")
if (nrow(na_mismatch) > 0) print(na_mismatch %>% count(variable))

# Check gas tax deflation ratio across years
gt_ratios <- pol_long %>%
  filter(variable == "z_gasoline_tax", !is.na(value), value > 0) %>%
  mutate(ratio = value_real / value) %>%
  group_by(year) %>%
  summarise(
    n = n(),
    min_ratio = min(ratio, na.rm=TRUE),
    max_ratio = max(ratio, na.rm=TRUE),
    spread = max_ratio - min_ratio,
    mean_nom = mean(value, na.rm=TRUE),
    mean_real = mean(value_real, na.rm=TRUE),
    .groups = "drop"
  )
cat("\nz_gasoline_tax value_real/value ratio (1998-2020):\n")
print(gt_ratios %>% filter(year >= 1998), n = 30)
cat("Any year with non-constant deflation ratio across states (spread > 1e-4)?\n")
print(gt_ratios %>% filter(spread > 1e-4), n = 30)

# Detailed audit of each raw policy file
raw_audit_list <- list()
raw_vs_long_diffs <- list()
anomalies_list <- list()

for (f in pol_files) {
  vname <- tools::file_path_sans_ext(basename(f))
  df <- read_csv(f, show_col_types = FALSE)
  # Strip BOM if present
  names(df) <- sub("^\ufeff", "", names(df))
  yr_cols <- names(df)[grepl("^[0-9]{4}$", names(df))]
  non_yr_cols <- setdiff(names(df), yr_cols)
  
  # Pivot longer
  abb_col <- intersect(c("abb", "state_abb", "st"), names(df))[1]
  df_long <- df %>%
    pivot_longer(all_of(yr_cols), names_to = "year", values_to = "raw_val",
                 values_transform = list(raw_val = as.character)) %>%
    mutate(year = as.integer(year),
           raw_num = suppressWarnings(as.numeric(raw_val)))
  
  non_num <- df_long %>% filter(!is.na(raw_val) & raw_val != "" & is.na(raw_num))
  
  # Check 1998-2020 stats
  d98 <- df_long %>% filter(year >= 1998, year <= 2020)
  
  # Check reversals (decreases over time within state in 1998-2020)
  reversals <- df_long %>%
    arrange(.data[[abb_col]], year) %>%
    group_by(.data[[abb_col]]) %>%
    mutate(prev_val = lag(raw_num), prev_yr = lag(year)) %>%
    filter(!is.na(raw_num) & !is.na(prev_val) & raw_num < prev_val) %>%
    ungroup()
  
  # Check last year with any change across states
  yr_changes <- df_long %>%
    arrange(.data[[abb_col]], year) %>%
    group_by(.data[[abb_col]]) %>%
    mutate(changed = !is.na(raw_num) & !is.na(lag(raw_num)) & raw_num != lag(raw_num)) %>%
    ungroup() %>%
    group_by(year) %>%
    summarise(n_changes = sum(changed, na.rm=TRUE),
              n_non_na = sum(!is.na(raw_num)),
              n_nonzero = sum(!is.na(raw_num) & raw_num != 0),
              .groups = "drop")
  last_change_yr <- if (any(yr_changes$n_changes > 0)) max(yr_changes$year[yr_changes$n_changes > 0]) else NA_integer_
  first_nonzero_yr <- if (any(yr_changes$n_nonzero > 0)) min(yr_changes$year[yr_changes$n_nonzero > 0]) else NA_integer_
  
  # Check exact match with policies_long.csv
  pl_sub <- pol_long %>%
    filter(tolower(variable) == tolower(vname)) %>%
    select(abb, year, long_val = value, long_real = value_real)
  
  cmp <- df_long %>%
    select(abb = all_of(abb_col), year, raw_num) %>%
    full_join(pl_sub, by = c("abb", "year")) %>%
    filter(
      (is.na(raw_num) != is.na(long_val)) |
      (!is.na(raw_num) & !is.na(long_val) & abs(raw_num - long_val) > 1e-6)
    )
  
  # Check exact match with policies_updated.csv
  pw_col <- names(pol_wide)[tolower(names(pol_wide)) == tolower(vname)]
  n_wide_diff <- NA_integer_
  if (length(pw_col) == 1) {
    pw_sub <- pol_wide %>% select(abb, year, wide_val = all_of(pw_col))
    cmp_w <- pl_sub %>%
      filter(year >= 1998) %>%
      full_join(pw_sub %>% filter(year >= 1998), by = c("abb", "year")) %>%
      filter(
        (is.na(long_real) != is.na(wide_val)) |
        (!is.na(long_real) & !is.na(wide_val) & abs(long_real - wide_val) > 1e-5)
      )
    n_wide_diff <- nrow(cmp_w)
  }
  
  raw_audit_list[[vname]] <- tibble(
    variable = vname,
    n_states = length(unique(df[[abb_col]])),
    has_DC = "DC" %in% df[[abb_col]],
    min_yr = min(as.integer(yr_cols)),
    max_yr = max(as.integer(yr_cols)),
    first_nonzero_yr = first_nonzero_yr,
    last_change_yr = last_change_yr,
    n_98_20_na = sum(is.na(d98$raw_num)),
    min_val_98_20 = min(d98$raw_num, na.rm=TRUE),
    max_val_98_20 = max(d98$raw_num, na.rm=TRUE),
    unique_vals_98_20 = if (length(unique(na.omit(d98$raw_num))) <= 8) paste(sort(unique(na.omit(d98$raw_num))), collapse=",") else paste0("continuous (n=", length(unique(na.omit(d98$raw_num))), ")"),
    n_non_numeric = nrow(non_num),
    n_reversals_all = nrow(reversals),
    n_reversals_98_20 = sum(reversals$year >= 1998),
    n_diff_raw_vs_long = nrow(cmp),
    n_diff_long_vs_wide_98_20 = n_wide_diff,
    extra_cols = paste(non_yr_cols, collapse=";")
  )
  
  if (nrow(cmp) > 0) {
    raw_vs_long_diffs[[vname]] <- cmp %>% mutate(variable = vname)
  }
  if (nrow(reversals) > 0) {
    anomalies_list[[paste0(vname, "_rev")]] <- reversals %>%
      select(abb = all_of(abb_col), year, prev_yr, prev_val, new_val = raw_num) %>%
      mutate(variable = vname, type = "reversal")
  }
  if (nrow(non_num) > 0) {
    anomalies_list[[paste0(vname, "_nonnum")]] <- non_num %>%
      select(abb = all_of(abb_col), year, raw_val) %>%
      mutate(variable = vname, type = "non_numeric")
  }
}

raw_audit <- bind_rows(raw_audit_list)
write_csv(raw_audit, file.path(out_dir, "audit_policy_raw_summary.csv"))
print(raw_audit %>% select(variable, n_states, has_DC, min_yr, max_yr, first_nonzero_yr, last_change_yr, n_98_20_na, min_val_98_20, max_val_98_20, n_reversals_98_20, n_diff_raw_vs_long, n_diff_long_vs_wide_98_20), n = 30, width = 200)

cat("\n--- Detailed raw vs policies_long discrepancies ---\n")
if (length(raw_vs_long_diffs) > 0) {
  all_diffs <- bind_rows(raw_vs_long_diffs)
  write_csv(all_diffs, file.path(out_dir, "audit_raw_vs_long_diffs.csv"))
  print(all_diffs %>% count(variable, year_98_plus = year >= 1998, raw_na = is.na(raw_num), long_na = is.na(long_val)), n = 50)
  cat("Sample 1998+ raw vs long diffs:\n")
  print(all_diffs %>% filter(year >= 1998) %>% head(40), n = 40)
}

cat("\n--- Detailed policy reversals (non-gas-tax) ---\n")
all_anom <- bind_rows(anomalies_list)
if (nrow(all_anom) > 0) {
  write_csv(all_anom, file.path(out_dir, "audit_policy_reversals_nonnum.csv"))
  print(all_anom %>% filter(type == "reversal", variable != "z_gasoline_tax", year >= 1990), n = 100)
}

# Check earliest adopters for EVERY policy (to catch typos like pace_21 HI=1976!)
cat("\n--- Earliest adoption years per policy (check for impossible years!) ---\n")
early_adopt <- pol_long %>%
  filter(!is.na(value), value != 0, variable != "z_gasoline_tax") %>%
  group_by(variable, abb) %>%
  summarise(first_yr = min(year), first_val = value[which.min(year)], .groups = "drop") %>%
  group_by(variable) %>%
  arrange(first_yr, abb) %>%
  slice_head(n = 6) %>%
  ungroup()
write_csv(early_adopt, file.path(out_dir, "audit_earliest_adopters.csv"))
print(early_adopt, n = 160)

# Check policies_long missingness by year (1998-2020) for each policy
cat("\n--- Missingness & non-zero count in policies_long (1998-2020) ---\n")
miss_98_20 <- pol_long %>%
  filter(year >= 1998, year <= 2020, variable != "environment_utility_deregulation_21") %>%
  group_by(variable) %>%
  summarise(
    n_rows = n(),
    n_states = n_distinct(abb),
    min_yr = min(year),
    max_yr = max(year),
    n_na_val_real = sum(is.na(value_real)),
    yr_first_non_na = min(year[!is.na(value_real)]),
    yr_last_non_na = max(year[!is.na(value_real)]),
    n_states_2020_non_na = sum(year == 2020 & !is.na(value_real)),
    n_states_2020_nonzero = sum(year == 2020 & !is.na(value_real) & value_real != 0),
    .groups = "drop"
  )
print(miss_98_20, n = 30, width = 200)

# Check where values are NA in 1998-2020
cat("\n--- Specific NA cells in policies_long (1998-2020, non-deregulation) ---\n")
na_cells <- pol_long %>%
  filter(year >= 1998, year <= 2020, variable != "environment_utility_deregulation_21", is.na(value_real)) %>%
  group_by(variable, abb) %>%
  summarise(na_years = paste0(min(year), "-", max(year), " (n=", n(), ")"), .groups = "drop")
print(na_cells, n = 100)

# Check specific weird files: pace_21 HI, environment_preemption_naturalgasbans, w_low_income_ee_21, x_eers, x_RPS_targets_bindingonly
cat("\n--- Deep checks on key raw policy files ---\n")
pace_df <- read_csv(file.path(rep_dir, "policy_data/pace_21.csv"), show_col_types = FALSE)
cat("pace_21 HI row (1975-2020):\n")
print(pace_df %>% filter(abb == "HI") %>% pivot_longer(-c(abb, state)) %>% filter(value != 0) %>% head(10))
cat("pace_21 earliest non-zero states:\n")
print(pace_df %>% pivot_longer(-c(abb, state), names_to="yr", values_to="v") %>% filter(v != 0) %>% group_by(abb) %>% summarise(min_yr = min(as.integer(yr))) %>% arrange(min_yr) %>% head(10))

preempt_df <- read_csv(file.path(rep_dir, "policy_data/environment_preemption_naturalgasbans.csv"), show_col_types = FALSE)
cat("\nenvironment_preemption_naturalgasbans (nonzero rows):\n")
print(preempt_df %>% pivot_longer(-c(abb, state), names_to="yr", values_to="v") %>% filter(!is.na(v) & v != 0))
cat("environment_preemption_naturalgasbans year range:", paste(range(as.integer(names(preempt_df)[-(1:2)])), collapse="-"), "\n")

liee_df <- read_csv(file.path(rep_dir, "policy_data/w_low_income_ee_21.csv"), show_col_types = FALSE)
cat("\nw_low_income_ee_21 columns:", paste(names(liee_df), collapse=", "), "\n")

rps_bind <- read_csv(file.path(rep_dir, "policy_data/x_RPS_targets_bindingonly.csv"), show_col_types = FALSE)
cat("\nx_RPS_targets_bindingonly 2020 nonzero values:\n")
print(rps_bind %>% select(abb, `2000`, `2010`, `2015`, `2019`, `2020`) %>% filter(`2020` > 0 | `2015` > 0), n = 40)

eers_df <- read_csv(file.path(rep_dir, "policy_data/x_eers.csv"), show_col_types = FALSE)
cat("\nx_eers 2010-2020 nonzero values:\n")
print(eers_df %>% select(abb, `2010`, `2015`, `2018`, `2019`, `2020`) %>% filter(`2020` > 0 | `2015` > 0 | `2010` > 0), n = 40)

# -------------------------------------------------------------------------
# 2. AUDIT IRT DISCRIMINATION & POSTERIOR SAMPLE (.iteration BUG CHECK!)
# -------------------------------------------------------------------------
cat("\n--- 2. AUDIT IRT OUTPUTS & POSTERIOR SAMPLE ---\n")
disc <- readRDS(file.path(rep_dir, "policy_index_outputs/state_climate_policy_liberalism_discrimination.RDS"))
cat("Discrimination parameters (all items, sorted):\n")
print(disc, n = 40)
write_csv(disc, file.path(out_dir, "audit_irt_discrimination.csv"))

idx <- read_csv(file.path(rep_dir, "policy_index_outputs/state_climate_policy_liberalism.csv"), show_col_types = FALSE)
cat("\nIndex summary: rows=", nrow(idx), "| states=", n_distinct(idx$abb), "| years=", min(idx$year), "-", max(idx$year), "\n")
cat("Does index include DC?", "DC" %in% idx$abb, "\n")

post <- readRDS(file.path(rep_dir, "policy_index_outputs/state_climate_policy_liberalism_posterior_sample.RDS"))
cat("\nPosterior sample columns:", paste(names(post), collapse=", "), "\n")
cat("Total rows:", nrow(post), "| unique .draw:", n_distinct(post$.draw),
    "| unique .iteration:", n_distinct(post$.iteration),
    "| unique .chain:", n_distinct(post$.chain), "\n")
iter_chain_counts <- post %>%
  distinct(.chain, .iteration, .draw) %>%
  count(.iteration, name = "n_chains_for_iter")
cat("Distribution of how many chains share the same .iteration in the 200-draw sample:\n")
print(table(iter_chain_counts$n_chains_for_iter))
cat("Proportion of unique .iteration values that duplicate rows when joined by .iteration:",
    mean(iter_chain_counts$n_chains_for_iter > 1), "\n")

# Check leave-one-out posterior files too
loo_files <- list.files(file.path(rep_dir, "robustness_checks"), pattern = "\\.RDS$", full.names = TRUE)
loo_iter_dups <- map_dfr(loo_files, function(f) {
  p <- readRDS(f)
  ic <- p %>% distinct(.chain, .iteration, .draw) %>% count(.iteration)
  tibble(file = basename(f), n_draws = n_distinct(p$.draw), n_unique_iter = nrow(ic),
         pct_iters_multi_chain = mean(ic$n > 1), max_chains_per_iter = max(ic$n))
})
cat("Leave-one-out posterior .iteration collision summary (first 5):\n")
print(head(loo_iter_dups, 5))
cat("Range of pct_iters_multi_chain across all 25 LOO files:",
    paste(round(range(loo_iter_dups$pct_iters_multi_chain), 3), collapse=" to "), "\n")

# -------------------------------------------------------------------------
# 3. AUDIT cleaned_data_for_analysis.Rda & OUTCOME DATA
# -------------------------------------------------------------------------
cat("\n--- 3. AUDIT cleaned_data_for_analysis.Rda & OUTCOMES ---\n")
load(file.path(rep_dir, "cleaned_data_for_analysis.Rda"))
cat("analysis2 dims:", nrow(analysis2), "x", ncol(analysis2), "\n")
cat("analysis2 years:", min(analysis2$year), "-", max(analysis2$year), "| states:", n_distinct(analysis2$abb), "| has DC:", "DC" %in% analysis2$abb, "\n")
cat("analysis2 columns:\n")
print(names(analysis2))

# Check duplicates on (abb, year)
cat("Duplicate (abb, year) rows in analysis2:", sum(duplicated(analysis2[, c("abb", "year")])), "\n")

# Summarize EVERY numeric variable in analysis2 (for year >= 2000, the regression sample!)
a2000 <- analysis2 %>% filter(year != 1999)
num_cols <- names(a2000)[sapply(a2000, is.numeric)]

dv_audit <- map_dfr(num_cols, function(col) {
  v <- a2000[[col]]
  n_tot <- length(v)
  n_na <- sum(is.na(v))
  n_neg <- sum(!is.na(v) & v < 0)
  n_zero <- sum(!is.na(v) & v == 0)
  n_pos <- sum(!is.na(v) & v > 0)
  mn <- if (all(is.na(v))) NA_real_ else min(v, na.rm=TRUE)
  mx <- if (all(is.na(v))) NA_real_ else max(v, na.rm=TRUE)
  md <- if (all(is.na(v))) NA_real_ else median(v, na.rm=TRUE)
  # Check what B&W's 3climatepolicy_analysis.R does:
  bw_rule <- if (is.na(mn)) "NA" else if (mn == 0) "log(x + 1e-9)" else if (mn < 0) "log(x) -> NaN on neg & -Inf on 0!" else "log(x)"
  n_dropped_by_log <- if (!is.na(mn) && mn < 0) n_na + n_neg + n_zero else n_na
  tibble(
    variable = col, n_tot = n_tot, n_na = n_na, n_neg = n_neg, n_zero = n_zero, n_pos = n_pos,
    pct_zero_or_neg = round(100 * (n_zero + n_neg) / n_tot, 1),
    min = mn, median = md, max = mx,
    bw_transform = bw_rule,
    n_lost_in_bw_feols = n_dropped_by_log,
    pct_lost_in_bw_feols = round(100 * n_dropped_by_log / n_tot, 1)
  )
})
write_csv(dv_audit, file.path(out_dir, "audit_outcomes_summary.csv"))
print(dv_audit %>% select(variable, n_na, n_neg, n_zero, pct_zero_or_neg, min, max, bw_transform, pct_lost_in_bw_feols), n = 60, width = 200)

# Inspect ALL negative values in analysis2 (including 1999)
cat("\n--- ALL negative values in non-climate outcome variables (1999-2020) ---\n")
for (col in setdiff(num_cols, c("climate", "climate_lag1", "year", "std_err", "fips"))) {
  neg_rows <- analysis2 %>% filter(!is.na(.data[[col]]) & .data[[col]] < 0) %>% select(abb, year, all_of(col))
  if (nrow(neg_rows) > 0) {
    cat("Negative values in", col, ":\n")
    print(neg_rows, n = 30)
  }
}

# Check missingness by variable and year in a2000
cat("\n--- Outcome variables with ANY NAs in 2000-2020 ---\n")
for (col in num_cols) {
  na_rows <- a2000 %>% filter(is.na(.data[[col]]))
  if (nrow(na_rows) > 0) {
    cat(sprintf("  %-38s: %4d NAs | years: %s | states (n=%d): %s\n",
                col, nrow(na_rows),
                paste(range(na_rows$year), collapse="-"),
                n_distinct(na_rows$abb),
                paste(head(sort(unique(na_rows$abb)), 10), collapse=",")))
  }
}

# Check EIA_annual_generation_state.csv raw values for negatives & NAs
cat("\n--- Checking raw EIA_annual_generation_state.csv ---\n")
gen_raw <- read_csv(file.path(rep_dir, "outcome_data/EIA_annual_generation_state.csv"), show_col_types = FALSE) %>%
  filter(`TYPE OF PRODUCER` == "Total Electric Power Industry")
cat("Negative generation rows in EIA_annual_generation_state.csv (1999-2020):\n")
print(gen_raw %>% filter(YEAR >= 1999, YEAR <= 2020, `GENERATION (Megawatthours)` < 0) %>%
        count(`ENERGY SOURCE`, sort = TRUE), n = 20)
cat("Negative Solar rows:\n")
print(gen_raw %>% filter(`ENERGY SOURCE` == "Solar Thermal and Photovoltaic", `GENERATION (Megawatthours)` < 0))
cat("Negative Wind rows:\n")
print(gen_raw %>% filter(`ENERGY SOURCE` == "Wind", `GENERATION (Megawatthours)` < 0))
cat("Negative Coal/Gas/Hydro rows (1999-2020):\n")
print(gen_raw %>% filter(YEAR >= 1999, YEAR <= 2020,
                         `ENERGY SOURCE` %in% c("Coal", "Natural Gas", "Hydroelectric Conventional"),
                         `GENERATION (Megawatthours)` < 0))

# Check EIA_StateEnergyProduction.xlsx: CLPRP * CLPRK vs CLPRB (is CLPRB even in the file?)
cat("\n--- Checking EIA_StateEnergyProduction.xlsx ---\n")
prod_raw <- read_excel(file.path(rep_dir, "outcome_data/EIA_StateEnergyProduction.xlsx"), sheet = 1)
cat("MSNs in EIA_StateEnergyProduction.xlsx:\n")
print(sort(unique(prod_raw$MSN)))
# Check if coalprod + gasprod + renewprod + ... matches TEPRB
if ("CLPRB" %in% prod_raw$MSN) {
  p_chk <- prod_raw %>%
    filter(MSN %in% c("CLPRP", "CLPRK", "CLPRB")) %>%
    select(StateCode, MSN, `2000`:`2020`) %>%
    pivot_longer(`2000`:`2020`, names_to="year", values_to="val") %>%
    pivot_wider(names_from="MSN", values_from="val") %>%
    mutate(calc = CLPRP * CLPRK, diff = abs(calc - CLPRB))
  cat("Max abs diff between CLPRP*CLPRK and CLPRB:", max(p_chk$diff, na.rm=TRUE), "\n")
} else {
  cat("CLPRB is NOT in EIA_StateEnergyProduction.xlsx (only CLPRP and CLPRK).\n")
}
# Check renewableprod_current > 100% or energyprod_current == 0
cat("States/years where energyprod_current == 0 or coal/gas/renew prod share > 100%:\n")
print(a2000 %>% filter(energyprod_current == 0 | renewableprod_current > 100 | coalprod_current > 100 | gasprod_current > 100) %>%
        select(abb, year, energyprod_current, renewableprod_current, coalprod_current, gasprod_current), n = 30)

# Check BEA GDP and Wages nominal vs real (inspect file headers!)
cat("\n--- Checking BEA GDP/Wages/Jobs raw file headers ---\n")
cat("SAGDP2N_CA header:\n")
cat(paste(readLines(file.path(rep_dir, "outcome_data/StateGDP/SAGDP2N_CA_1997_2021.csv"), n = 6), collapse = "\n"), "\n\n")
cat("SAINC6N_CA header:\n")
cat(paste(readLines(file.path(rep_dir, "outcome_data/StateEmployment/SAINC6N_CA_1998_2021.csv"), n = 6), collapse = "\n"), "\n\n")
cat("EIA_electricity_price.csv header:\n")
cat(paste(readLines(file.path(rep_dir, "outcome_data/EIA_electricity_price.csv"), n = 6), collapse = "\n"), "\n\n")

# Check population series discontinuities (1999->2000, 2009->2010)
cat("--- Checking Population continuity (1999-2020) ---\n")
pop_jumps <- analysis2 %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(pct_chg = 100 * (pop - lag(pop)) / lag(pop)) %>%
  ungroup() %>%
  filter(abs(pct_chg) > 5)
cat("Population year-over-year jumps > 5%:\n")
print(pop_jumps %>% select(abb, year, pop, pct_chg), n = 30)
cat("Check population file name in population/ folder:\n")
print(list.files(file.path(rep_dir, "population")))

# Check union_membership.csv join & coverage
cat("\n--- Checking union_membership.csv & bea_regions.csv ---\n")
unions <- read_csv(file.path(rep_dir, "covariates/union_membership.csv"), show_col_types = FALSE)
bea_reg <- read_csv(file.path(rep_dir, "covariates/bea_regions.csv"), show_col_types = FALSE)
cat("bea_regions states (n=", nrow(bea_reg), "), has DC:", "DC" %in% bea_reg$abb, "\n")
cat("union_membership states (n=", nrow(unions), "), has DC:", "DC" %in% unions$abb, "\n")
cat("In analysis2, unionizationrate NAs:", sum(is.na(a2000$unionizationrate)),
    "| unionizationrate_lag1 NAs:", sum(is.na(a2000$unionizationrate_lag1)), "\n")
cat("Check state name mismatch between bea_regions and unions:\n")
print(anti_join(bea_reg %>% select(abb, state), unions %>% select(abb, state), by = c("abb", "state")))

# Check EIA_energy.csv vs EIA_emission_annual_1990-2020.csv (units & coverage)
cat("\n--- Checking CO2 variables units & ratios ---\n")
co2_chk <- a2000 %>%
  filter(year == 2020) %>%
  mutate(elec_mmt = co2_current / 1e6,
         ratio_elec_to_total = elec_mmt / co2totaleia_current) %>%
  select(abb, co2_current, elec_mmt, co2totaleia_current, ratio_elec_to_total) %>%
  arrange(desc(ratio_elec_to_total))
cat("Top 10 states by elec_mmt / co2totaleia_current in 2020:\n")
print(head(co2_chk, 10))
cat("Bottom 5 states by elec_mmt / co2totaleia_current in 2020:\n")
print(tail(co2_chk, 5))

# -------------------------------------------------------------------------
# 4. QUANTIFY IMPACT OF CODE BUGS IN 3climatepolicy_analysis.R
# -------------------------------------------------------------------------
cat("\n--- 4. QUANTIFYING IMPACT OF SCRIPT BUGS IN 3climatepolicy_analysis.R ---\n")

# 4a. Check Figure 4b co2.delta bug (2000-2019 vs 2000-2020)
lag.new <- function(x, n = 1L, along_with){
  index <- match(along_with - n, along_with, incomparable = NA)
  out <- x[index]
  attributes(out) <- attributes(x)
  out
}
deltas_fig4 <- a2000 %>%
  mutate(year = as.numeric(year)) %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(co2percapita_lag1 = lag.new(co2percapita_current, along_with = year)) %>%
  ungroup() %>%
  filter(year %in% c(2000, 2019, 2020)) %>%
  select(year, abb, co2percapita_current, co2percapita_lag1, climate) %>%
  pivot_wider(names_from = year, values_from = c(co2percapita_current, co2percapita_lag1, climate)) %>%
  mutate(
    co2.delta_bw_bug = 100 * (co2percapita_lag1_2020 - co2percapita_current_2000) / co2percapita_current_2000,
    co2.delta_actual_2020 = 100 * (co2percapita_current_2020 - co2percapita_current_2000) / co2percapita_current_2000,
    policy.delta = climate_2019 - climate_2000
  )
cat("Fig 4b correlation (B&W code using lag1_2020 = 2019!):", round(cor(deltas_fig4$co2.delta_bw_bug, deltas_fig4$policy.delta), 4), "\n")
cat("Fig 4b correlation (actual 2000-2020 change):         ", round(cor(deltas_fig4$co2.delta_actual_2020, deltas_fig4$policy.delta), 4), "\n")

# 4b. Compare B&W's MOC loop (.iteration join bug) vs correct .draw join
a_reg <- a2000 %>% select(-bea_region, -bea_region_code)
dvs <- a_reg %>% select(-abb,-year,-climate,-std_err,-NAME,-pop,-climate_lag1,-State,-rps_target,-fips,-state,-census_region,-bearegion_year,-region_year) %>% names()
dvs2 <- dvs[sapply(dvs, function(d) min(a_reg[[d]], na.rm=TRUE) == 0)]
dvs1 <- setdiff(dvs, dvs2)
cat("\ndvs1 (log(x)):", paste(dvs1, collapse=", "), "\n")
cat("dvs2 (log(x + 1e-9)):", paste(dvs2, collapse=", "), "\n")
cat("Notice controls that got logged in dvs1:", paste(intersect(dvs1, c("gdppercapita_lag1","jobspercapita_lag1","wagesperworker_lag1","unionizationrate","unionizationrate_lag1")), collapse=", "), "\n")

a_log <- a_reg %>%
  select(-contains("rps"), -State) %>%
  mutate(across(all_of(dvs1), ~log(.)),
         across(all_of(dvs2), ~log(. + 1e-9)))

# Check actual sample sizes in B&W feols across all 28 DVs
dv_list <- c("co2percapita_current","co2totaleiapercapita_current","co2_current","co2totaleia_current",
             "coalgen_current","coalprod_current","energyprod_current","gasprod_current","renewableprod_current",
             "solargen_current","gasgen_current","hydrogen_current","renewgen_current","totalgen_current","windgen_current",
             "coalcons.enduse_current","electricity.retailsales.enduse_current","ffcons_current",
             "gascons.enduse_current","renewcons_current","solarcons.enduse_current","totalcons_current",
             "totalcons.enduse_current","windcons.enduse_current","electricityprice_current",
             "gdppercapita_current","wagesperworker_current","jobspercapita_current")

bw_nobs <- map_dfr(dv_list, function(dv) {
  m_sry <- feols(as.formula(paste0(dv, " ~ scale(climate_lag1) | abb + region_year")),
                 vcov = ~abb + region_year, data = a_log)
  m_sy  <- feols(as.formula(paste0(dv, " ~ scale(climate_lag1) | abb + year")),
                 vcov = ~abb + year, data = a_log)
  ct_sry <- coeftable(m_sry)
  ct_sy  <- coeftable(m_sy)
  tibble(
    dv = dv,
    nobs = m_sry$nobs,
    pct_of_1050 = round(100 * m_sry$nobs / 1050, 1),
    est_sry = round(ct_sry[1, 1], 4), se_sry = round(ct_sry[1, 2], 4), t_sry = round(ct_sry[1, 3], 2),
    est_sy  = round(ct_sy[1, 1], 4),  se_sy  = round(ct_sy[1, 2], 4),  t_sy  = round(ct_sy[1, 3], 2)
  )
})
write_csv(bw_nobs, file.path(out_dir, "audit_bw_feols_nobs_and_coefs.csv"))
cat("\nB&W unadjusted regression sample sizes & estimates (SRY FE vs SY FE):\n")
print(bw_nobs, n = 35, width = 200)

# Test the .iteration collision join bug in MOC loop!
set.seed(1234)
post_clean <- post %>% select(abb, year, value, .iteration, .draw, .chain) %>% rename(policy = value)
bug_rows <- integer(100)
bug_est <- numeric(100); bug_se <- numeric(100)
fix_est <- numeric(100); fix_se <- numeric(100)
for (p in 1:100) {
  # B&W's exact buggy code (join by .iteration)
  iter.s <- sample(unique(post_clean$.iteration), 1)
  pp_bug <- filter(post_clean, .iteration == iter.s) %>%
    group_by(abb) %>%
    mutate(policy_lag1 = lag.new(policy, n = 1, along_with = year)) %>%
    ungroup()
  ab_bug <- a_log %>% mutate(year = as.numeric(year)) %>% left_join(pp_bug, by = c("abb", "year"), relationship = "many-to-many")
  bug_rows[p] <- nrow(ab_bug)
  mb <- feols(co2percapita_current ~ scale(policy_lag1) | abb + region_year, vcov = ~abb + region_year, data = ab_bug)
  bug_est[p] <- coeftable(mb)[1, 1]; bug_se[p] <- coeftable(mb)[1, 2]
  
  # Fixed code (join by .draw)
  draw.s <- sample(unique(post_clean$.draw), 1)
  pp_fix <- filter(post_clean, .draw == draw.s) %>%
    group_by(abb) %>%
    mutate(policy_lag1 = lag.new(policy, n = 1, along_with = year)) %>%
    ungroup()
  ab_fix <- a_log %>% mutate(year = as.numeric(year)) %>% left_join(pp_fix, by = c("abb", "year"))
  mf <- feols(co2percapita_current ~ scale(policy_lag1) | abb + region_year, vcov = ~abb + region_year, data = ab_fix)
  fix_est[p] <- coeftable(mf)[1, 1]; fix_se[p] <- coeftable(mf)[1, 2]
}
cat("\n--- MOC .iteration Bug Verification (100 draws, co2percapita_current, SRY FE) ---\n")
cat("Row count distribution in B&W buggy join (should be 1050):\n")
print(table(bug_rows))
cat(sprintf("B&W buggy MOC: mean est = %.4f, mean SE = %.4f, total MOC SD = %.4f, t = %.2f\n",
            mean(bug_est), mean(bug_se), sd(rnorm(100, bug_est, bug_se)),
            mean(bug_est) / sd(rnorm(100, bug_est, bug_se))))
# Exact Rubin's rules comparison (no MC noise from single rnorm draw)
bug_total_se <- sqrt(mean(bug_se^2) + var(bug_est))
fix_total_se <- sqrt(mean(fix_se^2) + var(fix_est))
cat(sprintf("B&W buggy MOC (exact Rubin): est = %.4f, SE = %.4f, t = %.2f\n", mean(bug_est), bug_total_se, mean(bug_est)/bug_total_se))
cat(sprintf("Fixed .draw MOC (exact Rubin): est = %.4f, SE = %.4f, t = %.2f\n", mean(fix_est), fix_total_se, mean(fix_est)/fix_total_se))

# Also test what lag.new(policy, n=1, along_with=year) does when pp_bug has MULTIPLE chains per abb!!
cat("\nCheck what lag.new() does inside pp_bug when 2 chains share the same .iteration!\n")
dup_iter <- iter_chain_counts$.iteration[iter_chain_counts$n_chains_for_iter >= 2][1]
pp_demo <- filter(post_clean, .iteration == dup_iter, abb == "CA") %>%
  arrange(.chain, year) %>%
  mutate(policy_lag1 = lag.new(policy, n = 1, along_with = year))
print(pp_demo %>% filter(year %in% c(2018, 2019, 2020)))
cat("Notice! match(along_with - 1, along_with) ALWAYS matches the FIRST chain's value for BOTH chains!\n")

# 4c. Test triangular double-accumulation bug in sryfe.robust.econ (lines 506-508)
cat("\n--- Triangular accumulation bug in sryfe.robust.all (lines 506-508) ---\n")
cat("In 100 iterations, iteration p=1 of econ-with-controls is appended 100 times, p=2 99 times, ..., p=100 1 time -> 5,050 rows instead of 100 per DV!\n")
cat("Effective sample size of posterior draws for econ-with-controls (weights w_p = 101-p): ESS =",
    round((sum(100:1)^2) / sum((100:1)^2), 1), "out of 100, heavily biased toward early random draws!\n")

cat("\nAudit script 01 completed successfully.\n")
