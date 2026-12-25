#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(tidyverse)
})
options(width = 160)

data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
raw <- readRDS(file.path(data_root, "master_panel_v2.rds"))
cat("=== master_panel_v2.rds ===\n")
cat("Dims:", dim(raw), "\n")
cat("Years:", range(raw$Year), "\n")
cat("Columns matching Price/Gas/Coal/Dereg/EERS/Unified/Gov/Leg/Mfg/GDP/Gen/Elec/PUC/Share/Base:\n")
print(grep("Price|Gas|Coal|Dereg|EERS|Unified|Gov|Leg|Divid|Mfg|Manuf|GDP|Gen|Elec|PUC|Base_|Share|EITE|Util|Chem|Metal", names(raw), value = TRUE, ignore.case = TRUE))

cat("\n=== Political columns in master_panel_v2.rds ===\n")
print(grep("Rep|Dem|Gov|Leg|Sen|House|Part|Trifect|Unified|Divid|Ideol|Vote|Control", names(raw), value = TRUE, ignore.case = TRUE))

cat("\n=== EIA_electricity_price.csv ===\n")
eia_p <- read.csv(file.path(data_root, "repo_data/replication/outcome_data/EIA_electricity_price.csv"), stringsAsFactors = FALSE)
cat("Dims:", dim(eia_p), "\n")
print(names(eia_p))
print(table(eia_p$Industry.Sector.Category, useNA = "ifany"))
cat("Year range:", range(eia_p$Year, na.rm = TRUE), "\n")
print(head(eia_p, 5))

cat("\n=== EIA_annual_generation_state.csv ===\n")
eia_g <- read.csv(file.path(data_root, "repo_data/replication/outcome_data/EIA_annual_generation_state.csv"), stringsAsFactors = FALSE)
cat("Dims:", dim(eia_g), "\n")
print(names(eia_g))
print(table(eia_g$TYPE.OF.PRODUCER, useNA = "ifany"))
print(table(eia_g$ENERGY.SOURCE, useNA = "ifany"))

cat("\n=== raw_prices.csv ===\n")
rp <- read.csv(file.path(data_root, "repo_data/extra_history/raw_prices.csv"), stringsAsFactors = FALSE)
cat("Dims:", dim(rp), "\n")
print(names(rp))
print(head(rp, 5))
if ("MSN" %in% names(rp)) print(table(rp$MSN))
