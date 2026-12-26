#!/usr/bin/env Rscript
# 00_inventory_and_holdout.R
# Full data inventory, descriptive audit, and pre-registered holdout split lock
# Workspace: /Users/bohrnsen/Documents/GitHub/thesis/awh_theory/

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir  <- file.path(base_dir, "awh_theory", "outputs")
data_dir <- file.path(base_dir, "awh_theory", "data")

cat("=== 1. CHECK INSTALLED R PACKAGES ===\n")
pkgs <- c("fixest", "did", "sensemakr", "ggplot2", "scales", "ragg", "svglite",
          "data.table", "broom", "sandwich", "lmtest", "MASS", "mgcv", "lfe",
          "fwildclusterboot", "Matrix", "stringr", "purrr", "readxl", "haven",
          "ggrepel", "viridis")
pkg_status <- tibble(package = pkgs, installed = sapply(pkgs, requireNamespace, quietly = TRUE))
print(pkg_status, n = 50)

cat("\n=== 2. LOAD PRIMARY VERIFIED DATASETS ===\n")
bw <- readRDS(file.path(base_dir, "bw_audit/data_clean/bw_audited_extended_1998_2026.rds"))
lbnl_cap <- read_csv(file.path(base_dir, "bw_audit/data_clean/lbnl_capacity_additions_2000_2025.csv"), show_col_types = FALSE)
lbnl_rps <- read_csv(file.path(base_dir, "bw_audit/data_clean/lbnl_rps_ces_panel_1998_2026.csv"), show_col_types = FALSE)
mp2 <- readRDS(file.path(base_dir, "awh/data_cache/master_panel_v2.rds"))
borders <- read_csv(file.path(base_dir, "awh/data_cache/state_borders.csv"), show_col_types = FALSE)
irt_post <- readRDS(file.path(base_dir, "bw_audit/data_clean/irt_outputs/irt_audited_1998_2026_posterior200.rds"))

cat(sprintf("bw_audited_extended_1998_2026: %d rows x %d cols | years %d-%d | units=%d\n",
            nrow(bw), ncol(bw), min(bw$year, na.rm=TRUE), max(bw$year, na.rm=TRUE), length(unique(bw$abb))))
cat(sprintf("lbnl_capacity_additions_2000_2025: %d rows x %d cols\n", nrow(lbnl_cap), ncol(lbnl_cap)))
cat(sprintf("lbnl_rps_ces_panel_1998_2026: %d rows x %d cols\n", nrow(lbnl_rps), ncol(lbnl_rps)))
yr_col_mp2 <- intersect(c("year", "Year"), names(mp2))[1]
st_col_mp2 <- intersect(c("abb", "State", "state", "state_abb"), names(mp2))[1]
cat(sprintf("master_panel_v2: %d rows x %d cols | years %s-%s | state_col=%s | yr_col=%s\n",
            nrow(mp2), ncol(mp2),
            as.character(min(mp2[[yr_col_mp2]], na.rm=TRUE)),
            as.character(max(mp2[[yr_col_mp2]], na.rm=TRUE)),
            st_col_mp2, yr_col_mp2))
cat(sprintf("irt_post200: %d rows x %d cols | cols: %s\n",
            nrow(irt_post), ncol(irt_post), paste(names(irt_post), collapse=", ")))

summarize_cols <- function(df, df_name) {
  ycol <- intersect(c("year", "Year"), names(df))
  has_y <- length(ycol) > 0
  yv <- if (has_y) df[[ycol[1]]] else NULL
  tibble(
    dataset = df_name,
    col = names(df),
    type = sapply(df, function(x) paste(class(x), collapse = "/")),
    n_non_na = sapply(df, function(x) sum(!is.na(x))),
    pct_non_na = round(100 * sapply(df, function(x) mean(!is.na(x))), 1),
    n_unique = sapply(df, function(x) length(unique(na.omit(x)))),
    min_yr = if (has_y) sapply(df, function(x) {
      yrs <- yv[!is.na(x)]
      if (length(yrs) == 0) NA_real_ else min(as.numeric(yrs))
    }) else NA_real_,
    max_yr = if (has_y) sapply(df, function(x) {
      yrs <- yv[!is.na(x)]
      if (length(yrs) == 0) NA_real_ else max(as.numeric(yrs))
    }) else NA_real_
  )
}

inv_bw <- summarize_cols(bw, "bw_audited_1998_2026")
inv_mp2 <- summarize_cols(mp2, "master_panel_v2")
inv_lbnl_cap <- summarize_cols(lbnl_cap, "lbnl_capacity_additions")
inv_lbnl_rps <- summarize_cols(lbnl_rps, "lbnl_rps_ces_panel")

write_csv(inv_bw, file.path(out_dir, "inventory_bw_audited_1998_2026.csv"))
write_csv(inv_mp2, file.path(out_dir, "inventory_master_panel_v2.csv"))
write_csv(inv_lbnl_cap, file.path(out_dir, "inventory_lbnl_cap.csv"))
write_csv(inv_lbnl_rps, file.path(out_dir, "inventory_lbnl_rps.csv"))

cat("\n--- BW AUDITED COLUMNS ---\n")
print(inv_bw, n = 300)

cat("\n--- LBNL CAPACITY COLUMNS & HEAD ---\n")
print(inv_lbnl_cap, n = 50)
print(head(lbnl_cap, 10))

cat("\n--- LBNL RPS PANEL COLUMNS ---\n")
print(inv_lbnl_rps, n = 50)

cat("\n--- MASTER PANEL V2 COLUMNS NOT IN BW ---\n")
mp2_extra <- inv_mp2 %>% filter(!(col %in% names(bw)))
print(mp2_extra, n = 300)

cat("\n=== 3. LOCK PRE-REGISTERED STRATIFIED HOLDOUT SPLIT (BEFORE ANY EXPLORATION) ===\n")
# Assign 15 holdout states (30%) and 35 discovery states (70%) stratified by Census Region
# Use census_region from bw so labels match cleanly
state_meta <- bw %>%
  filter(year == 2000, abb %in% state.abb) %>%
  select(abb, state_name, region = census_region, irt_2000 = irt_audited_2026) %>%
  arrange(region, desc(irt_2000), abb)

# Northeast (9 -> 3 holdout), Midwest (12 -> 4 holdout), South (16 -> 5 holdout), West (13 -> 3 holdout) => 15 holdout, 35 discovery
set.seed(20261226)
holdout_counts <- c(Northeast = 3, Midwest = 4, South = 5, West = 3)

# Within each region, stratify by median 2000 IRT so holdout spans both early adopters and non-adopters
state_strat <- state_meta %>%
  group_by(region) %>%
  mutate(irt_high_2000 = as.integer(irt_2000 > median(irt_2000, na.rm = TRUE))) %>%
  ungroup()

holdout_list <- list()
for (reg in names(holdout_counts)) {
  sub <- state_strat %>% filter(region == reg)
  n_h <- holdout_counts[[reg]]
  hi <- sub %>% filter(irt_high_2000 == 1) %>% pull(abb)
  lo <- sub %>% filter(irt_high_2000 == 0) %>% pull(abb)
  n_hi <- floor(n_h / 2)
  n_lo <- n_h - n_hi
  chosen <- c(sample(hi, n_hi), sample(lo, n_lo))
  holdout_list[[reg]] <- chosen
}
holdout_states <- sort(unlist(holdout_list))

split_df <- state_strat %>%
  mutate(
    split = ifelse(abb %in% holdout_states, "holdout", "discovery")
  ) %>%
  bind_rows(tibble(abb = "DC", state_name = "District of Columbia", region = "DC",
                   irt_2000 = bw$irt_audited_2026[bw$abb == "DC" & bw$year == 2000][1],
                   irt_high_2000 = NA_integer_, split = "dc_special"))

write_csv(split_df, file.path(data_dir, "locked_holdout_split.csv"))

cat("Locked Holdout Split (35 discovery / 15 holdout / DC special):\n")
print(table(split_df$region, split_df$split))
cat("Holdout states (15): ", paste(holdout_states, collapse = ", "), "\n")
cat("Discovery states (35): ", paste(sort(setdiff(state.abb, holdout_states)), collapse = ", "), "\n")
