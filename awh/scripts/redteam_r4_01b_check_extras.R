#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(tidyverse)
})
options(width = 160)
data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"

# Check SAGDP2N line codes from OH file
oh <- read.csv(file.path(data_root, "repo_data/replication/outcome_data/StateGDP/SAGDP2N_OH_1997_2021.csv"), stringsAsFactors = FALSE)
cat("=== SAGDP2N Manufacturing & Utilities LineCodes ===\n")
print(oh %>% filter(LineCode %in% c(1, 10, 12:33)) %>% select(LineCode, IndustryClassification, Description))

# Check if Governor / Trifecta exists in cleaned_data_for_analysis.Rda or repo_data/data/.RData
e1 <- new.env()
load(file.path(data_root, "repo_data/replication/cleaned_data_for_analysis.Rda"), envir = e1)
cat("\n=== Objects in cleaned_data_for_analysis.Rda ===\n")
for (nm in ls(e1)) {
  obj <- get(nm, envir = e1)
  if (is.data.frame(obj)) {
    hits <- grep("gov|trifec|part|leg|split|unif", names(obj), value = TRUE, ignore.case = TRUE)
    if (length(hits) > 0) cat(nm, ":", paste(hits, collapse = ", "), "\n")
  }
}

# Check raw_shormccarty.dta columns
sm <- haven::read_dta(file.path(data_root, "repo_data/data/raw_shormccarty.dta"))
cat("\n=== raw_shormccarty.dta columns ===\n")
print(names(sm))

# Check raw_prices.csv MSN codes for electricity/gas/coal
msn <- read.csv(file.path(data_root, "repo_data/replication/outcome_data/MSN_codes.csv"), stringsAsFactors = FALSE)
cat("\n=== Relevant MSN codes in raw_prices.csv ===\n")
print(msn %>% filter(MSN %in% c("ESICD", "ESRCD", "ESCCD", "ESTCD", "NGICD", "NGEID", "NGRCD", "CLEID", "CLICD", "DFICD", "RFICD", "MGACD")) %>% select(MSN, Description, Unit))
