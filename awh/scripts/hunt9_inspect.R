#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
})
options(scipen = 999, width = 160)

repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
cache_dir <- file.path(repo_root, "awh/data_cache")
holdout <- read.csv(file.path(repo_root, "awh/logs/holdout_split.csv"), stringsAsFactors = FALSE)
disc_states <- holdout$State[!holdout$holdout_state]

# 1. All columns of master_panel_v2
p <- readRDS(file.path(cache_dir, "master_panel_v2.rds"))
cat("=== master_panel_v2 columns (90-354) ===\n")
print(names(p)[90:ncol(p)])

# 2. policies_updated.csv
pol <- read_csv(file.path(cache_dir, "repo_data/replication/policies_updated.csv"), show_col_types = FALSE)
cat("\n=== policies_updated.csv ===\n")
cat("Year range:", min(pol$year, na.rm=TRUE), "-", max(pol$year, na.rm=TRUE), "| Unique abb:", length(unique(pol$abb)), "\n")
pol_disc <- pol %>% filter(abb %in% disc_states, year <= 2016)
pol_cols <- setdiff(names(pol), c("abb", "year", "...1"))
pol_sum <- map_dfr(pol_cols, function(col) {
  v_num <- suppressWarnings(as.numeric(pol_disc[[col]]))
  pos_df <- pol_disc %>% filter(!is.na(.data[[col]]) & suppressWarnings(as.numeric(.data[[col]])) > 0)
  tibble(
    var = col,
    n_nonNA = sum(!is.na(v_num)),
    min = min(v_num, na.rm = TRUE),
    max = max(v_num, na.rm = TRUE),
    n_uniq = length(unique(na.omit(v_num))),
    first_yr_pos = ifelse(nrow(pos_df) > 0, min(pos_df$year), NA_integer_),
    n_states_pos = ifelse(nrow(pos_df) > 0, n_distinct(pos_df$abb), 0L),
    n_pos_1990 = n_distinct(pos_df$abb[pos_df$year <= 1990]),
    n_pos_2000 = n_distinct(pos_df$abb[pos_df$year <= 2000]),
    n_pos_2008 = n_distinct(pos_df$abb[pos_df$year <= 2008]),
    n_pos_2016 = n_distinct(pos_df$abb[pos_df$year <= 2016])
  )
})
print(as.data.frame(pol_sum))

# 3. state_climate_policy_liberalism.csv (IRT index year coverage!)
irt <- read_csv(file.path(cache_dir, "repo_data/replication/policy_index_outputs/state_climate_policy_liberalism.csv"), show_col_types = FALSE)
cat("\n=== state_climate_policy_liberalism.csv ===\n")
cat("Dim:", nrow(irt), "x", ncol(irt), "\n")
print(names(irt))
cat("Year range:", min(irt$year, na.rm=TRUE), "-", max(irt$year, na.rm=TRUE), "\n")
print(head(irt, 5))

# 4. Caughey-Warshaw
cw <- read_dta(file.path(cache_dir, "repo_data/replication/validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta"))
cat("\n=== CaugheyWarshaw ===\n")
cat("Dim:", nrow(cw), "x", ncol(cw), "\n")
print(names(cw))
cat("Year range:", min(cw$year, na.rm=TRUE), "-", max(cw$year, na.rm=TRUE), "\n")
cw_disc <- cw %>% filter(abb %in% disc_states, year >= 1970, year <= 2016)
cat("CW non-NA counts (Discovery states, 1970-2016):\n")
print(sapply(cw_disc, function(x) sum(!is.na(x))))

# 5. Check raw_shormccarty.dta year range
sm <- read_dta(file.path(cache_dir, "repo_data/data/raw_shormccarty.dta"))
cat("\n=== raw_shormccarty ===\n")
cat("Year range:", min(sm$year, na.rm=TRUE), "-", max(sm$year, na.rm=TRUE), "\n")

# 6. Check extra_history or covariates for 1970-2016 GDP/Pop/Partisanship!
cat("\n=== extra_history & covariates ===\n")
print(list.files(file.path(cache_dir, "repo_data/extra_history")))
print(list.files(file.path(cache_dir, "repo_data/replication/covariates")))
print(list.files(file.path(cache_dir, "repo_data/replication/population")))
