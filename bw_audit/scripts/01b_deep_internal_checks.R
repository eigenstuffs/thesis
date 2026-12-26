#!/usr/bin/env Rscript
# Phase 1b: Deep forensic checks on specific anomalies discovered in 01_internal_audit.R

suppressPackageStartupMessages({
  library(tidyverse)
  library(readxl)
  library(magrittr)
})

rep_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication"
out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit/logs"

load(file.path(rep_dir, "cleaned_data_for_analysis.Rda"))
a2000 <- analysis2 %>% filter(year != 1999)

cat("=== 1. WHY ARE totalcons_current (TETCB) AND totalcons.enduse_current (TETXB) IDENTICAL? ===\n")
cat("Max abs diff between totalcons_current and totalcons.enduse_current:",
    max(abs(a2000$totalcons_current - a2000$totalcons.enduse_current), na.rm=TRUE), "\n")
cons_raw <- read_csv(file.path(rep_dir, "outcome_data/EIA_annual_totalconsumption_state.csv"), show_col_types = FALSE)
msn_raw <- read_csv(file.path(rep_dir, "outcome_data/MSN_codes.csv"), show_col_types = FALSE)
cat("MSN descriptions for TETCB, TETXB, FFTCB, ESTXB, CLTXB, NGTXB, RETCB, SOTXB, WYTXB:\n")
print(msn_raw %>% filter(MSN %in% c("TETCB","TETXB","FFTCB","ESTXB","CLTXB","NGTXB","RETCB","SOTXB","WYTXB")), n = 20)

c_chk <- cons_raw %>%
  filter(MSN %in% c("TETCB", "TETXB", "FFTCB"), State %in% c("CA", "WY", "WV", "DC", "TX")) %>%
  select(State, MSN, `2000`, `2010`, `2020`)
print(c_chk, n = 20)

cat("\n=== 2. WHY IS ffcons_current > 100% (UP TO 186%)? ===\n")
ff_gt100 <- a2000 %>%
  filter(ffcons_current > 100) %>%
  select(abb, year, ffcons_current, totalcons_current, renewcons_current) %>%
  arrange(desc(ffcons_current))
cat("Rows with ffcons_current > 100%:", nrow(ff_gt100), "across states:", paste(sort(unique(ff_gt100$abb)), collapse=", "), "\n")
print(head(ff_gt100, 15))
# Check ELISB and ELNIB in cons_raw for WV and WY in 2020
print(cons_raw %>% filter(State %in% c("WV", "WY", "ND", "DC"), MSN %in% c("TETCB", "TETXB", "FFTCB", "ELISB", "ELNIB", "RETCB", "NUETB")) %>%
        select(State, MSN, `2000`, `2010`, `2020`), n = 30)

cat("\n=== 3. HOW WAS z_gasoline_tax value_real COMPUTED? ===\n")
pol_long <- read_csv(file.path(rep_dir, "policies_long.csv"), show_col_types = FALSE)
gt <- pol_long %>%
  filter(variable == "z_gasoline_tax", year %in% c(2000, 2010, 2020)) %>%
  mutate(ratio = value_real / value) %>%
  select(abb, year, value, value_real, ratio) %>%
  pivot_wider(names_from = year, values_from = c(value, value_real, ratio))
print(gt %>% arrange(ratio_2020) %>% head(10))
print(gt %>% arrange(desc(ratio_2020)) %>% head(10))
cat("Ratio of 2020 ratio to 2000 ratio across states (is time inflation constant across states, multiplied by a state cost-of-living deflator?):\n")
gt <- gt %>% mutate(time_ratio_20_00 = ratio_2020 / ratio_2000, time_ratio_20_10 = ratio_2020 / ratio_2010)
print(summary(gt$time_ratio_20_00))
print(summary(gt$time_ratio_20_10))
cat("Correlation between state ratio_2020 and ratio_2000:", cor(gt$ratio_2020, gt$ratio_2000, use="complete.obs"), "\n")

cat("\n=== 4. CHECK EXACT REPRODUCIBILITY OF 1climatepolicy_dataprep.R ===\n")
# Run the core of 1climatepolicy_dataprep.R cleanly (fixing %<>% and population filename)
lag.new <- function(x, n = 1L, along_with){
  index <- match(along_with - n, along_with, incomparable = NA)
  out <- x[index]
  attributes(out) <- attributes(x)
  out
}
statecodes <- read_csv(file.path(rep_dir, "covariates/state_codes.csv"), show_col_types = FALSE) %>% select(STATE_CODE, NAME)
results <- read_csv(file.path(rep_dir, "policy_index_outputs/state_climate_policy_liberalism.csv"), show_col_types = FALSE) %>%
  select(-`...1`) %>% rename(climate = est)
emissions <- read_csv(file.path(rep_dir, "outcome_data/EIA_emission_annual_1990-2020.csv"), show_col_types = FALSE) %>%
  filter(`Producer Type` == "Total Electric Power Industry", `Energy Source` == "All Sources")
names(emissions) <- tolower(names(emissions))
emissions <- emissions %>%
  select(-`so2\n(metric tons)`, -`nox\n(metric tons)`) %>%
  rename(abb = state, co2_current = `co2\n(metric tons)`)

pop0 <- read_csv(file.path(rep_dir, "population/state_population_estimates_9099.csv"), show_col_types = FALSE) %>%
  select(state, `1999`) %>% left_join(statecodes, by = c("state" = "NAME")) %>% mutate(year = "1999") %>% rename(pop = `1999`)
pop1 <- read_csv(file.path(rep_dir, "population/state_population_estimates_2000_2010.csv"), show_col_types = FALSE) %>%
  filter(NAME != "United States", SEX == 0, AGE == 999) %>%
  select(NAME, STATE, contains("POPESTIMATE")) %>%
  pivot_longer(-c(NAME, STATE), names_to = "year", values_to = "pop") %>%
  mutate(year = gsub("POPESTIMATE", "", year)) %>%
  group_by(year, NAME, STATE) %>% summarise(pop = sum(pop), .groups = "drop") %>%
  left_join(statecodes, by = "NAME") %>% select(-STATE) %>% filter(year != "2010")
pop2 <- read_csv(file.path(rep_dir, "population/state_population_2010_2022.csv"), show_col_types = FALSE) %>%
  filter(!state %in% c("United States", "Northeast", "Midwest", "South", "West")) %>%
  pivot_longer(-state, names_to = "year", values_to = "pop") %>%
  left_join(statecodes, by = c("state" = "NAME"))
pop <- full_join(pop1, pop2, by = c("NAME" = "state", "year", "pop", "STATE_CODE")) %>%
  full_join(pop0, by = c("NAME" = "state", "year", "pop", "STATE_CODE")) %>%
  mutate(year = as.integer(year))

repro <- left_join(results, emissions, by = c("abb", "year")) %>%
  left_join(pop, by = c("abb" = "STATE_CODE", "year"))
# Compare co2_current and pop against analysis2
cmp_repro <- repro %>%
  select(abb, year, climate_r = climate, co2_r = co2_current, pop_r = pop) %>%
  left_join(analysis2 %>% select(abb, year, climate, co2_current, pop), by = c("abb", "year"))
cat("Max diff climate:", max(abs(cmp_repro$climate_r - cmp_repro$climate), na.rm=TRUE), "\n")
cat("Max diff co2_current:", max(abs(cmp_repro$co2_r - cmp_repro$co2_current), na.rm=TRUE), "\n")
cat("Max diff pop:", max(abs(cmp_repro$pop_r - cmp_repro$pop), na.rm=TRUE), "\n")
cat("Pop diffs > 0 count:", sum(abs(cmp_repro$pop_r - cmp_repro$pop) > 0, na.rm=TRUE), "\n")

cat("\n=== 5. INSPECT EIA_energy.csv & population/state_population_2010_2022.csv YEARS ===\n")
eia_e <- read_csv(file.path(rep_dir, "outcome_data/EIA_energy.csv"), show_col_types = FALSE)
cat("EIA_energy.csv cols:", paste(names(eia_e)[1:5], collapse=", "), "...", paste(tail(names(eia_e), 5), collapse=", "), "\n")
cat("EIA_emission_annual years:", paste(range(emissions$year), collapse="-"), "\n")
eia_g <- read_csv(file.path(rep_dir, "outcome_data/EIA_annual_generation_state.csv"), show_col_types = FALSE)
cat("EIA_annual_generation_state years:", paste(range(eia_g$YEAR, na.rm=TRUE), collapse="-"), "\n")
cat("pop2 years:", paste(sort(unique(pop2$year)), collapse=", "), "\n")

cat("\n=== 6. CHECK ALL 25 POLICIES 2020 STATE CODINGS (AND KEY ANOMALIES) ===\n")
pol_wide <- read_csv(file.path(rep_dir, "policies_updated.csv"), show_col_types = FALSE) %>% select(-`...1`)
p2020 <- pol_wide %>% filter(year == 2020, !is.na(abb))
for (col in setdiff(names(p2020), c("abb", "year", "z_gasoline_tax"))) {
  vals <- p2020[[col]]
  cat(sprintf("\nPolicy: %s (non-NA=%d, NA=%d)\n", col, sum(!is.na(vals)), sum(is.na(vals))))
  if (length(unique(na.omit(vals))) <= 5) {
    for (u in sort(unique(na.omit(vals)))) {
      if (u != 0) {
        sts <- sort(p2020$abb[!is.na(vals) & vals == u])
        cat(sprintf("  val=%s (n=%d): %s\n", u, length(sts), paste(sts, collapse=", ")))
      }
    }
  } else {
    nz <- p2020 %>% filter(!is.na(.data[[col]]) & .data[[col]] != 0) %>% arrange(desc(.data[[col]]))
    cat(sprintf("  nonzero n=%d, range=[%.2f, %.2f], top5: %s\n",
                nrow(nz), min(nz[[col]]), max(nz[[col]]),
                paste0(head(nz$abb, 5), "=", round(head(nz[[col]], 5), 2), collapse=", ")))
  }
}

cat("\n=== 7. CHECK WHICH STATES HAVE NA IN policies_updated.csv (1998-2020) ===\n")
p98 <- pol_wide %>% filter(year >= 1998, year <= 2020)
cat("Rows with is.na(abb) in policies_updated.csv (1998-2020):", sum(is.na(p98$abb)), "\n")
print(p98 %>% filter(is.na(abb)) %>% select(abb, year, community_solar, environment_ghg_cap_21, environment_preemption_naturalgasbans))

cat("\n=== 8. CHECK DC IN ALL POLICIES (2020) ===\n")
dc20 <- p2020 %>% filter(abb == "DC") %>% pivot_longer(-c(abb, year), names_to="policy", values_to="val_2020")
print(dc20, n = 30)

cat("\n=== 9. CHECK IF DROPPING DC CHANGES B&W MAIN ESTIMATES ===\n")
a_reg <- a2000 %>% select(-bea_region, -bea_region_code)
dvs <- a_reg %>% select(-abb,-year,-climate,-std_err,-NAME,-pop,-climate_lag1,-State,-rps_target,-fips,-state,-census_region,-bearegion_year,-region_year) %>% names()
dvs2 <- dvs[sapply(dvs, function(d) min(a_reg[[d]], na.rm=TRUE) == 0)]
dvs1 <- setdiff(dvs, dvs2)
a_log <- a_reg %>% select(-contains("rps"), -State) %>%
  mutate(across(all_of(dvs1), ~log(.)), across(all_of(dvs2), ~log(. + 1e-9)))

for (dv in c("co2percapita_current", "co2totaleiapercapita_current", "electricityprice_current", "gdppercapita_current", "jobspercapita_current")) {
  m_all_sry <- fixest::feols(as.formula(paste0(dv, " ~ scale(climate_lag1) | abb + region_year")), vcov = ~abb + region_year, data = a_log)
  m_50_sry  <- fixest::feols(as.formula(paste0(dv, " ~ scale(climate_lag1) | abb + region_year")), vcov = ~abb + region_year, data = filter(a_log, abb != "DC"))
  m_all_sy  <- fixest::feols(as.formula(paste0(dv, " ~ scale(climate_lag1) | abb + year")), vcov = ~abb + year, data = a_log)
  m_50_sy   <- fixest::feols(as.formula(paste0(dv, " ~ scale(climate_lag1) | abb + year")), vcov = ~abb + year, data = filter(a_log, abb != "DC"))
  cat(sprintf("%-30s | SRY 51: %7.4f (t=%5.2f) | SRY 50: %7.4f (t=%5.2f) | SY 51: %7.4f (t=%5.2f) | SY 50: %7.4f (t=%5.2f)\n",
              dv,
              fixest::coeftable(m_all_sry)[1,1], fixest::coeftable(m_all_sry)[1,3],
              fixest::coeftable(m_50_sry)[1,1],  fixest::coeftable(m_50_sry)[1,3],
              fixest::coeftable(m_all_sy)[1,1],  fixest::coeftable(m_all_sy)[1,3],
              fixest::coeftable(m_50_sy)[1,1],   fixest::coeftable(m_50_sy)[1,3]))
}
