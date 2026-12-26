#!/usr/bin/env Rscript
# Hunt 3: Step 0 - Strict Discovery 35 Schema & Descriptives Inspection
suppressPackageStartupMessages({
  library(tidyverse)
})

# Load panel and IMMEDIATELY quarantine to Discovery 35
raw_panel <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds")
d35 <- raw_panel %>% filter(split == "discovery")
rm(raw_panel) # Ensure holdout/DC are never in memory

cat("=== QUARANTINE CHECK ===\n")
cat("Unique split values:", paste(unique(d35$split), collapse = ", "), "\n")
cat("N states:", n_distinct(d35$abb), "\n")
cat("States:", paste(sort(unique(d35$abb)), collapse = ", "), "\n")
cat("Years:", min(d35$year), "to", max(d35$year), "(N =", n_distinct(d35$year), ")\n")
cat("Rows:", nrow(d35), "\n\n")

cat("=== ALL COLUMNS IN THEORY PANEL ===\n")
col_info <- tibble(
  col = names(d35),
  class = map_chr(d35, ~paste(class(.x), collapse = "/")),
  n_nonmiss = map_int(d35, ~sum(!is.na(.x))),
  pct_nonmiss = round(100 * n_nonmiss / nrow(d35), 1),
  yr_min = map_int(d35, ~{ idx <- !is.na(.x); if(any(idx)) min(d35$year[idx]) else NA_integer_ }),
  yr_max = map_int(d35, ~{ idx <- !is.na(.x); if(any(idx)) max(d35$year[idx]) else NA_integer_ })
)
print(col_info, n = 300)

write_csv(col_info, "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/hunt3_schema_d35.csv")

# Also inspect LBNL capacity additions CSV structure
lbnl <- read_csv("/Users/bohrnsen/Documents/GitHub/thesis/bw_audit/data_clean/lbnl_capacity_additions_2000_2025.csv", show_col_types = FALSE)
cat("\n=== LBNL CAPACITY ADDITIONS STRUCTURE ===\n")
cat("Rows:", nrow(lbnl), "Cols:", ncol(lbnl), "\n")
glimpse(lbnl)
for (nm in names(lbnl)) {
  if (is.character(lbnl[[nm]]) || is.factor(lbnl[[nm]])) {
    cat("\nUnique values of", nm, ":\n")
    print(table(lbnl[[nm]], useNA = "ifany"))
  }
}
cat("\nYear range in LBNL:\n")
print(range(lbnl$year, na.rm = TRUE))
