#!/usr/bin/env Rscript
# Red-Team R2: Step 0 - Inspect raw data for C3a (1970-2020) and C5a (v2 panel + borders)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(haven)
})

options(scipen = 999, width = 160)

cache_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
pol_path  <- file.path(cache_dir, "repo_data/replication/policies_updated.csv")
cw_path   <- file.path(cache_dir, "repo_data/replication/validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta")
v2_path   <- file.path(cache_dir, "master_panel_v2.rds")
bdr_path  <- file.path(cache_dir, "state_borders.csv")

cat("=== 1. policies_updated.csv ===\n")
pol <- read_csv(pol_path, show_col_types = FALSE)
cat("Dim:", nrow(pol), "x", ncol(pol), "\n")
cat("Year range:", min(pol$year, na.rm=T), "to", max(pol$year, na.rm=T), "\n")
cat("Columns:\n")
print(names(pol))

# Identify state column
st_col <- intersect(names(pol), c("state", "abb", "st", "State", "state_abb"))
cat("State cols:", paste(st_col, collapse=", "), "\n")
if (length(st_col) > 0) {
  cat("Unique states:", length(unique(pol[[st_col[1]]])), "Sample:", paste(head(unique(pol[[st_col[1]]]), 10), collapse=", "), "\n")
}

# Check policy variation across regimes: 1970-1974, 1975-1989, 1990-1998, 1999-2007, 2008-2019
pol_vars <- setdiff(names(pol), c("...1", "X", "state", "abb", "st", "State", "year", "Year", "state_abb", "stname"))
regimes <- list(
  "1970_1974" = 1970:1974,
  "1975_1989" = 1975:1989,
  "1990_1998" = 1990:1998,
  "1999_2007" = 1999:2007,
  "2008_2019" = 2008:2019
)

cat("\nPolicy item variation (n_nonNA, n_states_with_change, mean, sd, min, max) by regime:\n")
pol_st <- pol %>% rename(State = all_of(st_col[1]), Year = year) %>% filter(State %in% state.abb)
diag_list <- list()
for (v in pol_vars) {
  x <- pol_st[[v]]
  if (!is.numeric(x)) next
  row_out <- tibble(var = v)
  for (rnm in names(regimes)) {
    sub <- pol_st %>% filter(Year %in% regimes[[rnm]])
    xv <- sub[[v]]
    n_ok <- sum(!is.na(xv))
    n_pos <- sum(xv > 0, na.rm = TRUE)
    st_chg <- sub %>% group_by(State) %>%
      summarise(rng = ifelse(sum(!is.na(.data[[v]])) >= 2, max(.data[[v]], na.rm=T) - min(.data[[v]], na.rm=T), 0), .groups="drop") %>%
      summarise(n_chg = sum(rng > 0, na.rm=T)) %>% pull(n_chg)
    row_out[[paste0("ok_", rnm)]] <- n_ok
    row_out[[paste0("chg_", rnm)]] <- st_chg
    row_out[[paste0("sd_", rnm)]] <- round(sd(xv, na.rm=T), 3)
  }
  diag_list[[v]] <- row_out
}
pol_diag <- bind_rows(diag_list)
print(as.data.frame(pol_diag), row.names = FALSE)

cat("\n=== 2. Caughey-Warshaw .dta ===\n")
cw <- read_dta(cw_path)
cat("Dim:", nrow(cw), "x", ncol(cw), "\n")
cat("Columns:\n")
print(names(cw))
cat("Year range:", min(cw$year, na.rm=T), "to", max(cw$year, na.rm=T), "\n")
cw_sub <- cw %>% filter(abb %in% state.abb, year >= 1970, year <= 2020)
cat("1970-2020 50-state rows:", nrow(cw_sub), "\n")
for (rnm in names(regimes)) {
  s <- cw_sub %>% filter(year %in% regimes[[rnm]])
  cat(sprintf("Regime %s: n=%d | cult_ok=%d (mean_se=%.3f) | econ_ok=%d (mean_se=%.3f) | pol_soc_ok=%d | pol_econ_ok=%d\n",
              rnm, nrow(s),
              sum(!is.na(s$mass_cult_con_est)), mean(s$mass_cult_con_se, na.rm=T),
              sum(!is.na(s$mass_econ_con_est)), mean(s$mass_econ_con_se, na.rm=T),
              sum(!is.na(s$policy_updated_social)), sum(!is.na(s$policy_updated_economic))))
}

cat("\n=== 3. master_panel_v2.rds ===\n")
v2 <- readRDS(v2_path)
cat("Dim:", nrow(v2), "x", ncol(v2), "\n")
check_cols <- c("State", "Year", "in_discovery", "holdout_state", "CensusRegion",
                "mass_cult_con_est", "mass_cult_con_se", "mass_econ_con_est", "mass_econ_con_se",
                "TW_MRP_Ideology", "climate_irt", "Pol_MandateCount", "RPS_binding", "EERS_target",
                "policy_updated_economic", "policy_updated_social",
                "Polarization", "Polarization_lag1", "Polarization_BothChambersOnly", "Polarization_BothOnly_lag1",
                "h_diffs", "s_diffs", "h_diffs_lag1", "s_diffs_lag1",
                "GDP_Manufacturing_Share", "Emp_Manufacturing_Share", "Comp_Manufacturing_Share",
                "Union_Manufacturing", "Union_Private", "Union_Public", "Base_Ideology")
present <- check_cols[check_cols %in% names(v2)]
missing <- setdiff(check_cols, names(v2))
cat("Missing expected cols:", paste(missing, collapse=", "), "\n")
print(sapply(v2[present], function(x) if(is.numeric(x)) c(n_ok=sum(!is.na(x)), mean=round(mean(x,na.rm=T),3), sd=round(sd(x,na.rm=T),3)) else c(n_ok=sum(!is.na(x)), mean=NA, sd=NA)))

cat("\nCheck Polarization_BothOnly_lag1 vs h_diffs_lag1 vs s_diffs_lag1 NAs in v2 (1998-2020):\n")
na_pol <- v2 %>% filter(is.na(Polarization_BothOnly_lag1) | is.na(h_diffs_lag1) | is.na(s_diffs_lag1)) %>%
  select(State, Year, holdout_state, h_diffs, s_diffs, Polarization_lag1, Polarization_BothOnly_lag1, h_diffs_lag1, s_diffs_lag1)
cat("Total NA rows:", nrow(na_pol), "\n")
print(na_pol %>% count(State, holdout_state))

cat("\n=== 4. state_borders.csv ===\n")
bdr <- read_csv(bdr_path, show_col_types = FALSE)
cat("Dim:", nrow(bdr), "x", ncol(bdr), "\n")
print(head(bdr, 10))
