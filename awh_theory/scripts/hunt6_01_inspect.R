#!/usr/bin/env Rscript
# hunt6_01_inspect.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery").
# Inspects schema, policy variable definitions, coverage, missingness, transitions,
# and available R packages for Hunt 6 (Latent Dimensionality, Instrument Choice & Representation).

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory"
out_dir  <- file.path(base_dir, "outputs")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# STRICT QUARANTINE LOAD
raw_panel <- readRDS(file.path(base_dir, "data/theory_panel_1998_2026.rds"))
df <- raw_panel %>% filter(split == "discovery")
rm(raw_panel)

stopifnot(
  n_distinct(df$abb) == 35,
  all(df$split == "discovery"),
  !("DC" %in% df$abb)
)

cat(sprintf("QUARANTINE VERIFIED: %d rows, %d states, years %d-%d\n",
            nrow(df), n_distinct(df$abb), min(df$year), max(df$year)))
cat("Discovery 35 states:", paste(sort(unique(df$abb)), collapse = ", "), "\n\n")

# Check installed packages
pkgs <- c("psych", "GPArotation", "fixest", "mirt", "lavaan", "broom",
          "lmtest", "sandwich", "did", "Matrix", "MASS", "corrplot")
avail <- sapply(pkgs, function(p) requireNamespace(p, quietly = TRUE))
cat("Available packages:\n")
print(avail)
cat("\n")

# Full column inventory on Discovery 35 ONLY
col_inv <- tibble(
  col = names(df),
  class = sapply(df, function(x) paste(class(x), collapse = "/")),
  n_non_na = sapply(df, function(x) sum(!is.na(x))),
  pct_non_na = round(100 * n_non_na / nrow(df), 1),
  n_unique = sapply(df, function(x) n_distinct(x, na.rm = TRUE)),
  min_year = sapply(df, function(x) {
    yrs <- df$year[!is.na(x)]
    if (length(yrs) == 0) NA_real_ else min(yrs)
  }),
  max_year = sapply(df, function(x) {
    yrs <- df$year[!is.na(x)]
    if (length(yrs) == 0) NA_real_ else max(yrs)
  }),
  mean_val = sapply(df, function(x) if (is.numeric(x) || is.logical(x)) round(mean(x, na.rm = TRUE), 4) else NA_real_),
  sd_val   = sapply(df, function(x) if (is.numeric(x) || is.logical(x)) round(sd(x, na.rm = TRUE), 4) else NA_real_),
  min_val  = sapply(df, function(x) if (is.numeric(x) || is.logical(x)) round(min(x, na.rm = TRUE), 4) else NA_real_),
  max_val  = sapply(df, function(x) if (is.numeric(x) || is.logical(x)) round(max(x, na.rm = TRUE), 4) else NA_real_)
)

write_csv(col_inv, file.path(out_dir, "hunt6_01_column_inventory.csv"))
cat(sprintf("Total columns: %d. Written to hunt6_01_column_inventory.csv\n\n", nrow(col_inv)))

# Print policy-related columns and key political / outcome columns
pol_pattern <- "^(w_|w[0-9]|x_|y_|z_|environment_|climate_|complete_|public_|netmeter|net_billing|gas_preempt|acc2_|irt_|policy_count|is_100|lbnl_|solar_tax|pace|decoupl|pbf|rps|eers|ghg|cap|community|green|appliance|building|energy|clean|ev_|zev|carbon)"
pol_cols <- col_inv %>% filter(grepl(pol_pattern, col, ignore.case = TRUE))
cat("=== POLICY / IRT / ENERGY-POLICY COLUMNS ===\n")
print(pol_cols, n = 200, width = 160)

cat("\n=== POLITICAL / OPINION / GEOGRAPHY / OUTCOME COLUMNS ===\n")
other_pattern <- "(Ideology|Polar|Party|Dem|Rep|Leg|mass_|policy_updated|Dereg|Union|NREL|Base_|pre21_|co2|ln_co2|solargen|windgen|ln_sales|ln_p_elec|realgdp|sh_realgdp|ACEEE|pop|Urban|Division|CDD|HDD|net_import|elisb)"
other_cols <- col_inv %>% filter(grepl(other_pattern, col, ignore.case = TRUE))
print(other_cols, n = 200, width = 160)

# Also check any remaining columns we might have missed!
missed <- col_inv %>% filter(!col %in% c(pol_cols$col, other_cols$col))
cat("\n=== REMAINING COLUMNS ===\n")
print(missed, n = 200, width = 160)
