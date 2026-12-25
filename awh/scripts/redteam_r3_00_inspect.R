#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})
options(width = 180)

raw <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds")
cat("master_panel_v2 dims:", nrow(raw), "x", ncol(raw), "\n")
cat("Years:", paste(sort(unique(raw$Year)), collapse = ", "), "\n")
cat("States:", length(unique(raw$State)), "\n")

cat("\n--- Solar / Elec Price / Policy columns ---\n")
cols <- names(raw)
print(grep("Solar|SOEG|SORC|SODC|Price|ESRCD|netmeter|TaxCredit|PACE|pace|comm|climate|ghg|RPS|EERS|decoupl|mass_|cult|econ|Unified|Ideo|NREL|Pop", cols, ignore.case = TRUE, value = TRUE))

cat("\n--- Missingness & summary of key Solar vars (Contiguous 48 vs All 50) ---\n")
c48 <- raw %>% filter(!is.na(NREL_Solar_MeanCF))
cat("Missing NREL_Solar_MeanCF states:", paste(unique(raw$State[is.na(raw$NREL_Solar_MeanCF)]), collapse = ", "), "\n")

sol_vars <- grep("Solar|Price_Elec|netmeter|TaxCredit|RPS_binding|climate_action|w_ghg|EERS|mass_cult|mass_econ", cols, ignore.case = TRUE, value = TRUE)
for (v in sol_vars) {
  x <- raw[[v]]
  if (is.numeric(x)) {
    yr_ok <- raw$Year[!is.na(x)]
    cat(sprintf("%-38s | n_ok=%4d | yrs=%d-%d | min=%9.3f | med=%9.3f | max=%9.3f | pct0=%.1f%%\n",
                v, sum(!is.na(x)), min(yr_ok), max(yr_ok),
                min(x, na.rm=TRUE), median(x, na.rm=TRUE), max(x, na.rm=TRUE),
                100*mean(x == 0, na.rm=TRUE)))
  }
}

cat("\n--- Check policy CSVs in repo_data/replication/policy_data/ ---\n")
pdir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication/policy_data"
for (f in c("netmeter_yearadopted_21.csv", "community_solar.csv", "w_Environment_Solar_TaxCredit_21.csv",
            "pace_21.csv", "climate_action_plan_21.csv", "w_ghg_targets_21.csv", "w_gg_rr_21.csv",
            "x_RPS_targets_bindingonly.csv", "x_eers.csv", "w4_electric_decoupling_21.csv")) {
  fp <- file.path(pdir, f)
  if (file.exists(fp)) {
    df_f <- read_csv(fp, show_col_types = FALSE)
    cat(sprintf("%-40s | %d x %d | cols: %s\n", f, nrow(df_f), ncol(df_f), paste(head(names(df_f), 8), collapse=", ")))
  }
}
