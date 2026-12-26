#!/usr/bin/env Rscript
# Step 8: Parse LBNL June 2026 RPS & CES Workbooks, Reconcile Against B&W & Audited RPS,
# Merge Into Master Panel (bw_audited_extended_1998_2026.rds & .csv), and Run Compliance Diagnostics.

suppressPackageStartupMessages({
  library(readxl)
  library(tidyverse)
  library(fixest)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit"
lbnl_dir <- file.path(base_dir, "data_raw/lbnl_rps")
dc_dir   <- file.path(base_dir, "data_clean")
log_dir  <- file.path(base_dir, "logs")

f_td  <- file.path(lbnl_dir, "RPS & CES Targets and Demand_June 2026.xlsx")
f_cc  <- file.path(lbnl_dir, "Historical RPS & CES Target Achievement and Compliance Costs_June 2026.xlsx")
f_cap <- file.path(lbnl_dir, "Historical RPS & CES Capacity Additions_June 2026.xlsx")

valid_abbs <- c(state.abb, "DC")

cat("=================================================================\n")
cat("STEP 8: LBNL JUNE 2026 RPS & CES INTEGRATION & AUDIT\n")
cat("=================================================================\n\n")

# -------------------------------------------------------------------------
# 1. Parse Statewide Sales & RPS-Applicable Sales (1998-2026)
# -------------------------------------------------------------------------
parse_sales_sheet <- function(path, sheet_name, val_name) {
  raw <- suppressMessages(read_excel(path, sheet = sheet_name, col_names = FALSE))
  # Find header row where col 1 == "State"
  hr <- which(as.character(raw[[1]]) == "State")[1]
  hdr <- as.character(unlist(raw[hr, ]))
  df <- raw[(hr + 1):nrow(raw), ]
  names(df) <- make.unique(hdr)
  yr_cols <- intersect(as.character(1998:2026), names(df))
  df %>%
    filter(State %in% valid_abbs) %>%
    select(abb = State, all_of(yr_cols)) %>%
    pivot_longer(-abb, names_to = "year", values_to = val_name,
                 values_transform = as.character) %>%
    mutate(year = as.integer(year),
           !!val_name := suppressWarnings(as.numeric(.data[[val_name]])))
}

sw_sales  <- parse_sales_sheet(f_td, "Statewide Sales", "lbnl_statewide_sales_gwh")
rps_sales <- parse_sales_sheet(f_td, "RPS-Applicable Sales", "lbnl_rps_applicable_sales_gwh")
cat("Parsed Statewide Sales:", nrow(sw_sales), "rows | RPS-Applicable Sales:", nrow(rps_sales), "rows\n")

# -------------------------------------------------------------------------
# 2. Parse RPS & CES Targets (%) (2000-2026; 1998-1999 = NA/0)
# -------------------------------------------------------------------------
raw_tgt <- suppressMessages(read_excel(f_td, sheet = "RPS & CES Targets (%)", col_names = FALSE))
hr_tgt <- which(as.character(raw_tgt[[1]]) == "State")[1]
hdr_tgt <- as.character(unlist(raw_tgt[hr_tgt, ]))
df_tgt <- raw_tgt[(hr_tgt + 1):nrow(raw_tgt), ]
names(df_tgt) <- make.unique(hdr_tgt)
df_tgt <- df_tgt %>%
  rename(abb = State, notes = `Special Notes`, tier = `RPS Tier or Carve Out`) %>%
  fill(abb, .direction = "down") %>%
  filter(abb %in% valid_abbs, !is.na(tier))

cat("\nUnique tier labels in LBNL RPS & CES Targets (%):\n")
print(df_tgt %>% count(tier, sort = TRUE), n = 30)

yr_cols_tgt <- intersect(as.character(2000:2026), names(df_tgt))
tgt_long <- df_tgt %>%
  select(abb, tier, all_of(yr_cols_tgt)) %>%
  pivot_longer(-c(abb, tier), names_to = "year", values_to = "val_raw",
               values_transform = list(val_raw = as.character)) %>%
  mutate(year = as.integer(year),
         val_pct = suppressWarnings(as.numeric(val_raw)) * 100)

# Extract Total RPS (matching "Total RPS" or "Total RPS (Wtd. Avg.)") and Total CES (matching "^Total CES")
lbnl_rps_tgt <- tgt_long %>%
  filter(grepl("^Total RPS", tier)) %>%
  group_by(abb, year) %>%
  summarise(lbnl_rps_target_pct = first(val_pct), .groups = "drop")

lbnl_ces_tgt <- tgt_long %>%
  filter(grepl("^Total CES", tier)) %>%
  group_by(abb, year) %>%
  summarise(lbnl_ces_target_pct = first(val_pct), .groups = "drop")

cat("LBNL Total RPS states (n=", n_distinct(lbnl_rps_tgt$abb), "):", paste(sort(unique(lbnl_rps_tgt$abb)), collapse=", "), "\n")
cat("LBNL Total CES states (n=", n_distinct(lbnl_ces_tgt$abb), "):", paste(sort(unique(lbnl_ces_tgt$abb)), collapse=", "), "\n")

# -------------------------------------------------------------------------
# 3. Parse RPS & CES Demand (GWh) (2000-2026)
# -------------------------------------------------------------------------
raw_dem <- suppressMessages(read_excel(f_td, sheet = "RPS & CES Demand (GWh)", col_names = FALSE))
hr_dem <- which(as.character(raw_dem[[1]]) == "State")[1]
hdr_dem <- as.character(unlist(raw_dem[hr_dem, ]))
df_dem <- raw_dem[(hr_dem + 1):nrow(raw_dem), ]
names(df_dem) <- make.unique(hdr_dem)
df_dem <- df_dem %>%
  rename(abb = State, notes = `Special Notes`, tier = `RPS Tier or Carve Out`) %>%
  fill(abb, .direction = "down")

# Print national Total rows at bottom of Demand sheet!
cat("\nLBNL National RPS/CES Demand Totals (GWh, 2010, 2015, 2020, 2024, 2025, 2026):\n")
print(df_dem %>% filter(abb == "Total") %>% select(tier, `2010`, `2015`, `2020`, `2024`, `2025`, `2026`))

yr_cols_dem <- intersect(as.character(2000:2026), names(df_dem))
dem_long <- df_dem %>%
  filter(abb %in% valid_abbs, !is.na(tier)) %>%
  select(abb, tier, all_of(yr_cols_dem)) %>%
  pivot_longer(-c(abb, tier), names_to = "year", values_to = "gwh_raw",
               values_transform = list(gwh_raw = as.character)) %>%
  mutate(year = as.integer(year),
         gwh = suppressWarnings(as.numeric(gwh_raw)))

lbnl_rps_dem <- dem_long %>%
  filter(grepl("^Total RPS", tier)) %>%
  group_by(abb, year) %>%
  summarise(lbnl_rps_demand_gwh = first(gwh), .groups = "drop")

lbnl_ces_dem <- dem_long %>%
  filter(grepl("^CES", tier)) %>%
  group_by(abb, year) %>%
  summarise(lbnl_ces_incremental_demand_gwh = first(gwh), .groups = "drop")

# -------------------------------------------------------------------------
# 4. Parse Target Achievement (%) (1999-2025)
# -------------------------------------------------------------------------
raw_ach <- suppressMessages(read_excel(f_cc, sheet = "Target Achievement", col_names = FALSE))
hr_ach <- which(as.character(raw_ach[[1]]) == "RPS States")[1]
hdr_ach <- as.character(unlist(raw_ach[hr_ach, ]))
df_ach <- raw_ach[(hr_ach + 1):nrow(raw_ach), ]
names(df_ach) <- make.unique(hdr_ach)
df_ach <- df_ach %>%
  rename(abb = `RPS States`, tier = `Total RPS or Tier`) %>%
  fill(abb, .direction = "down") %>%
  filter(abb %in% valid_abbs, !is.na(tier))

yr_cols_ach <- intersect(as.character(1999:2026), names(df_ach))
ach_long <- df_ach %>%
  filter(grepl("^Total RPS", tier)) %>%
  select(abb, all_of(yr_cols_ach)) %>%
  pivot_longer(-abb, names_to = "year", values_to = "ach_raw",
               values_transform = list(ach_raw = as.character)) %>%
  mutate(year = as.integer(year),
         lbnl_rps_achievement_pct = suppressWarnings(as.numeric(ach_raw)) * 100) %>%
  select(abb, year, lbnl_rps_achievement_pct)

cat("\nTarget Achievement Summary (non-NA state-years =", sum(!is.na(ach_long$lbnl_rps_achievement_pct)), "):\n")
ach_summ <- ach_long %>%
  filter(!is.na(lbnl_rps_achievement_pct)) %>%
  summarise(
    n_obs = n(),
    n_states = n_distinct(abb),
    min_yr = min(year), max_yr = max(year),
    mean_ach = round(mean(lbnl_rps_achievement_pct), 2),
    median_ach = round(median(lbnl_rps_achievement_pct), 2),
    pct_ge_95 = round(100 * mean(lbnl_rps_achievement_pct >= 95), 1),
    pct_lt_80 = round(100 * mean(lbnl_rps_achievement_pct < 80), 1),
    min_ach = round(min(lbnl_rps_achievement_pct), 1),
    max_ach = round(max(lbnl_rps_achievement_pct), 1)
  )
print(ach_summ)

# Check latest years of Target Achievement
cat("Target Achievement non-NA count by year (2018-2025):\n")
print(ach_long %>% filter(year >= 2018) %>% group_by(year) %>%
        summarise(n_reported = sum(!is.na(lbnl_rps_achievement_pct)),
                  mean_ach = round(mean(lbnl_rps_achievement_pct, na.rm=TRUE), 2),
                  median_ach = round(median(lbnl_rps_achievement_pct, na.rm=TRUE), 2), .groups="drop"))

# -------------------------------------------------------------------------
# 5. Parse Compliance Costs (% of Average Retail Electricity Bill, 2007-2025)
# -------------------------------------------------------------------------
raw_cc <- suppressMessages(read_excel(f_cc, sheet = "Compliance Costs", col_names = FALSE))
# Check if there are multiple tables in Compliance Costs!
tbl_hdrs <- which(grepl("Compliance Costs|States", as.character(raw_cc[[1]]), ignore.case = TRUE))
cat("\nCompliance Costs structural header rows:\n")
for (r in tbl_hdrs) cat(sprintf("  Row %3d: %s\n", r, paste(na.omit(as.character(unlist(raw_cc[r, 1:6]))), collapse=" | ")))

hr_cc <- which(as.character(raw_cc[[1]]) == "States")[1]
hdr_cc <- as.character(unlist(raw_cc[hr_cc, ]))
# Find end of table 1 (or end of sheet)
df_cc <- raw_cc[(hr_cc + 1):nrow(raw_cc), ]
names(df_cc) <- make.unique(hdr_cc)
df_cc <- df_cc %>%
  rename(abb = States, tier = `Total RPS or Tier`) %>%
  fill(abb, .direction = "down") %>%
  filter(abb %in% valid_abbs, !is.na(tier))

yr_cols_cc <- intersect(as.character(2007:2026), names(df_cc))
cc_long <- df_cc %>%
  filter(grepl("^Total RPS", tier)) %>%
  select(abb, all_of(yr_cols_cc)) %>%
  pivot_longer(-abb, names_to = "year", values_to = "cc_raw",
               values_transform = list(cc_raw = as.character)) %>%
  mutate(year = as.integer(year),
         lbnl_rps_cost_pct_bill = suppressWarnings(as.numeric(cc_raw)) * 100) %>%
  select(abb, year, lbnl_rps_cost_pct_bill)

# Also check if there's a CES compliance cost row!
cc_ces_rows <- df_cc %>% filter(grepl("CES", tier, ignore.case = TRUE))
if (nrow(cc_ces_rows) > 0) {
  cat("CES rows in Compliance Costs:", paste(unique(paste0(cc_ces_rows$abb, ":", cc_ces_rows$tier)), collapse=", "), "\n")
}

cat("\nCompliance Costs (% of Average Retail Bill) Summary:\n")
cc_summ <- cc_long %>%
  filter(!is.na(lbnl_rps_cost_pct_bill)) %>%
  summarise(
    n_obs = n(),
    n_states = n_distinct(abb),
    min_yr = min(year), max_yr = max(year),
    mean_pct_bill = round(mean(lbnl_rps_cost_pct_bill), 2),
    median_pct_bill = round(median(lbnl_rps_cost_pct_bill), 2),
    p25 = round(quantile(lbnl_rps_cost_pct_bill, 0.25), 2),
    p75 = round(quantile(lbnl_rps_cost_pct_bill, 0.75), 2),
    min_pct_bill = round(min(lbnl_rps_cost_pct_bill), 2),
    max_pct_bill = round(max(lbnl_rps_cost_pct_bill), 2)
  )
print(cc_summ)

cat("Compliance Costs by year (2015-2025):\n")
print(cc_long %>% filter(year >= 2015) %>% group_by(year) %>%
        summarise(n_states = sum(!is.na(lbnl_rps_cost_pct_bill)),
                  mean_pct = round(mean(lbnl_rps_cost_pct_bill, na.rm=TRUE), 2),
                  median_pct = round(median(lbnl_rps_cost_pct_bill, na.rm=TRUE), 2),
                  max_pct = round(max(lbnl_rps_cost_pct_bill, na.rm=TRUE), 2),
                  max_st = if (any(!is.na(lbnl_rps_cost_pct_bill))) abb[which.max(lbnl_rps_cost_pct_bill)] else NA_character_,
                  .groups = "drop"))

cat("\nCompliance Costs by State (mean & latest year):\n")
cc_by_st <- cc_long %>%
  filter(!is.na(lbnl_rps_cost_pct_bill)) %>%
  group_by(abb) %>%
  summarise(
    n_yrs = n(),
    yr_range = paste0(min(year), "-", max(year)),
    mean_pct = round(mean(lbnl_rps_cost_pct_bill), 2),
    latest_pct = round(lbnl_rps_cost_pct_bill[which.max(year)], 2),
    max_pct = round(max(lbnl_rps_cost_pct_bill), 2),
    .groups = "drop"
  ) %>% arrange(desc(latest_pct))
print(cc_by_st, n = 35)
write_csv(cc_by_st, file.path(log_dir, "lbnl_compliance_costs_by_state.csv"))

# -------------------------------------------------------------------------
# 6. Parse Historical RPS & CES Capacity Additions (MW-AC, 2000-2025)
# -------------------------------------------------------------------------
raw_cap <- suppressMessages(read_excel(f_cap, sheet = "RPS & CES Capacity Additions", col_names = FALSE))
hr_cap <- which(as.character(raw_cap[[1]]) == "Region")[1]
hdr_cap <- as.character(unlist(raw_cap[hr_cap, ]))
df_cap <- raw_cap[(hr_cap + 1):nrow(raw_cap), ]
names(df_cap) <- make.unique(hdr_cap)
yr_cols_cap <- intersect(c("pre-2000", as.character(2000:2025)), names(df_cap))

cap_long <- df_cap %>%
  filter(!is.na(Region), !is.na(Technology), !is.na(`RPS Status`)) %>%
  select(region = Region, technology = Technology, offtaker = Offtaker,
         rps_status = `RPS Status`, all_of(yr_cols_cap)) %>%
  pivot_longer(-c(region, technology, offtaker, rps_status),
               names_to = "year_label", values_to = "mw_ac",
               values_transform = list(mw_ac = as.character)) %>%
  mutate(mw_ac = suppressWarnings(as.numeric(mw_ac)))

write_csv(cap_long, file.path(dc_dir, "lbnl_capacity_additions_2000_2025.csv"))

cat("\n=== LBNL CAPACITY ADDITIONS (MW-AC): RPS vs NON-RPS SHARE ===\n")
cap_2000_2025 <- cap_long %>%
  filter(year_label != "pre-2000") %>%
  mutate(year = as.integer(year_label),
         period = case_when(year <= 2010 ~ "2000-2010",
                            year <= 2020 ~ "2011-2020",
                            TRUE         ~ "2021-2025"))

cat("By Period (All Technologies):\n")
print(cap_2000_2025 %>%
        group_by(period, rps_status) %>%
        summarise(gw_ac = sum(mw_ac, na.rm=TRUE) / 1000, .groups="drop") %>%
        pivot_wider(names_from = rps_status, values_from = gw_ac) %>%
        mutate(total_gw = RPS + `Non-RPS`, rps_share_pct = round(100 * RPS / total_gw, 1)))

cat("\nBy Technology (2000-2025 total & 2021-2025 recent):\n")
print(cap_2000_2025 %>%
        group_by(technology, rps_status) %>%
        summarise(gw_all = sum(mw_ac, na.rm=TRUE) / 1000,
                  gw_21_25 = sum(mw_ac[year >= 2021], na.rm=TRUE) / 1000, .groups="drop") %>%
        pivot_wider(names_from = rps_status, values_from = c(gw_all, gw_21_25)) %>%
        mutate(rps_share_all_pct = round(100 * gw_all_RPS / (gw_all_RPS + `gw_all_Non-RPS`), 1),
               rps_share_21_25_pct = round(100 * gw_21_25_RPS / (gw_21_25_RPS + `gw_21_25_Non-RPS`), 1)))

cat("\nBy Region (2000-2025 total & 2021-2025 recent):\n")
print(cap_2000_2025 %>%
        group_by(region, rps_status) %>%
        summarise(gw_all = sum(mw_ac, na.rm=TRUE) / 1000,
                  gw_21_25 = sum(mw_ac[year >= 2021], na.rm=TRUE) / 1000, .groups="drop") %>%
        pivot_wider(names_from = rps_status, values_from = c(gw_all, gw_21_25)) %>%
        mutate(rps_share_all_pct = round(100 * gw_all_RPS / (gw_all_RPS + `gw_all_Non-RPS`), 1),
               rps_share_21_25_pct = round(100 * gw_21_25_RPS / (gw_21_25_RPS + `gw_21_25_Non-RPS`), 1)))

# -------------------------------------------------------------------------
# 7. Assemble Complete 51 x 29 LBNL State-Year Panel (1998-2026)
# -------------------------------------------------------------------------
lbnl_panel <- expand_grid(abb = sort(valid_abbs), year = 1998:2026) %>%
  left_join(sw_sales,  by = c("abb", "year")) %>%
  left_join(rps_sales, by = c("abb", "year")) %>%
  left_join(lbnl_rps_tgt, by = c("abb", "year")) %>%
  left_join(lbnl_ces_tgt, by = c("abb", "year")) %>%
  left_join(lbnl_rps_dem, by = c("abb", "year")) %>%
  left_join(lbnl_ces_dem, by = c("abb", "year")) %>%
  left_join(ach_long, by = c("abb", "year")) %>%
  left_join(cc_long,  by = c("abb", "year")) %>%
  mutate(
    # For 2000-2026, states not in LBNL's RPS/CES tables have 0% binding RPS/CES target & 0 GWh demand
    lbnl_rps_target_pct = if_else(year >= 2000 & is.na(lbnl_rps_target_pct), 0, lbnl_rps_target_pct),
    lbnl_ces_target_pct = if_else(year >= 2000 & is.na(lbnl_ces_target_pct), 0, lbnl_ces_target_pct),
    lbnl_rps_demand_gwh = if_else(year >= 2000 & is.na(lbnl_rps_demand_gwh), 0, lbnl_rps_demand_gwh),
    lbnl_ces_incremental_demand_gwh = if_else(year >= 2000 & is.na(lbnl_ces_incremental_demand_gwh), 0, lbnl_ces_incremental_demand_gwh),
    lbnl_rps_applicable_share = if_else(!is.na(lbnl_statewide_sales_gwh) & lbnl_statewide_sales_gwh > 0,
                                        lbnl_rps_applicable_sales_gwh / lbnl_statewide_sales_gwh, NA_real_),
    lbnl_rps_effective_target_pct = if_else(year >= 2000 & !is.na(lbnl_statewide_sales_gwh) & lbnl_statewide_sales_gwh > 0,
                                            100 * lbnl_rps_demand_gwh / lbnl_statewide_sales_gwh, NA_real_),
    lbnl_rps_plus_ces_effective_pct = if_else(year >= 2000 & !is.na(lbnl_statewide_sales_gwh) & lbnl_statewide_sales_gwh > 0,
                                              100 * (lbnl_rps_demand_gwh + lbnl_ces_incremental_demand_gwh) / lbnl_statewide_sales_gwh, NA_real_)
  )

write_csv(lbnl_panel, file.path(dc_dir, "lbnl_rps_ces_panel_1998_2026.csv"))

# -------------------------------------------------------------------------
# 8. Reconcile LBNL June 2026 vs B&W Original & Group A Audited RPS Targets!
# -------------------------------------------------------------------------
master <- readRDS(file.path(dc_dir, "bw_audited_extended_1998_2026.rds"))
recon <- master %>%
  select(abb, year, x_RPS_targets_bindingonly, x_rps_binding_audited, x_rps_binding_full_tiers,
         w4_environment_state_rps_21, w4_rps_audited, w4_rps_ces_flag) %>%
  left_join(lbnl_panel, by = c("abb", "year"))

cat("\n=== RECONCILIATION: LBNL JUNE 2026 vs B&W & GROUP A AUDITED RPS TARGETS ===\n")
r20 <- recon %>% filter(year >= 2000, year <= 2020)
r26 <- recon %>% filter(year >= 2000, year <= 2026)
cat(sprintf("2000-2020 overlap correlations (n=%d):\n", nrow(r20)))
cat(sprintf("  cor(LBNL Total RPS, B&W raw x_RPS)       = %.4f\n", cor(r20$lbnl_rps_target_pct, r20$x_RPS_targets_bindingonly, use="complete.obs")))
cat(sprintf("  cor(LBNL Total RPS, Group A audited RPS) = %.4f\n", cor(r20$lbnl_rps_target_pct, r20$x_rps_binding_audited, use="complete.obs")))
cat(sprintf("  cor(LBNL Total RPS, Group A full tiers)  = %.4f\n", cor(r20$lbnl_rps_target_pct, r20$x_rps_binding_full_tiers, use="complete.obs")))
cat(sprintf("2000-2026 full overlap correlations (n=%d):\n", nrow(r26)))
cat(sprintf("  cor(LBNL Total RPS, Group A audited RPS) = %.4f\n", cor(r26$lbnl_rps_target_pct, r26$x_rps_binding_audited, use="complete.obs")))
cat(sprintf("  cor(LBNL Total RPS, Group A full tiers)  = %.4f\n", cor(r26$lbnl_rps_target_pct, r26$x_rps_binding_full_tiers, use="complete.obs")))
cat(sprintf("  cor(LBNL Effective RPS, Group A audited) = %.4f\n", cor(r26$lbnl_rps_effective_target_pct, r26$x_rps_binding_audited, use="complete.obs")))

# State-by-state 2020 & 2026 comparison table!
st_cmp <- recon %>%
  filter(year %in% c(2020, 2026)) %>%
  select(abb, year, bw_rps = x_RPS_targets_bindingonly, aud_rps = x_rps_binding_audited,
         aud_full = x_rps_binding_full_tiers, lbnl_rps = lbnl_rps_target_pct,
         lbnl_eff = lbnl_rps_effective_target_pct, lbnl_app_sh = lbnl_rps_applicable_share,
         lbnl_ces = lbnl_ces_target_pct) %>%
  filter(bw_rps > 0 | aud_rps > 0 | lbnl_rps > 0 | lbnl_ces > 0) %>%
  mutate(diff_aud_lbnl = round(aud_rps - lbnl_rps, 2),
         diff_full_lbnl = round(aud_full - lbnl_rps, 2),
         across(c(bw_rps, aud_rps, aud_full, lbnl_rps, lbnl_eff, lbnl_ces), ~round(., 2)),
         lbnl_app_sh = round(100 * lbnl_app_sh, 1))

write_csv(st_cmp, file.path(log_dir, "lbnl_vs_bw_rps_reconciliation.csv"))
cat("\nState-by-state 2026 comparison (Audited Nominal vs Audited Full-Tiers vs LBNL Total RPS vs LBNL Effective RPS vs Applicable %):\n")
print(st_cmp %>% filter(year == 2026) %>% arrange(desc(lbnl_rps)), n = 40, width = 160)

cat("\nKey 2020 differences (B&W vs Audited vs LBNL June 2026):\n")
print(st_cmp %>% filter(year == 2020, abs(bw_rps - lbnl_rps) > 1.5 | abs(aud_rps - lbnl_rps) > 2) %>% arrange(desc(abs(bw_rps - lbnl_rps))), n = 30, width = 160)

# -------------------------------------------------------------------------
# 9. Merge LBNL Panel Into Master Panel + Add Lagged LBNL Measures & Save!
# -------------------------------------------------------------------------
lag_by_year <- function(x, n = 1L, yr) {
  idx <- match(yr - n, yr, incomparable = NA)
  out <- x[idx]
  attributes(out) <- attributes(x)
  out
}

# Remove any existing lbnl_ cols if re-running
master_clean <- master %>%
  select(-starts_with("lbnl_")) %>%
  left_join(lbnl_panel, by = c("abb", "year")) %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    lbnl_rps_target_pct_lag1            = lag_by_year(lbnl_rps_target_pct, 1L, year),
    lbnl_rps_effective_target_pct_lag1  = lag_by_year(lbnl_rps_effective_target_pct, 1L, year),
    lbnl_rps_plus_ces_effective_pct_lag1 = lag_by_year(lbnl_rps_plus_ces_effective_pct, 1L, year),
    lbnl_rps_cost_pct_bill_lag1         = lag_by_year(lbnl_rps_cost_pct_bill, 1L, year)
  ) %>%
  ungroup()

stopifnot(nrow(master_clean) == 1479L)
stopifnot(sum(duplicated(master_clean[, c("abb", "year")])) == 0L)

saveRDS(master_clean, file.path(dc_dir, "bw_audited_extended_1998_2026.rds"))
write_csv(master_clean, file.path(dc_dir, "bw_audited_extended_1998_2026.csv"))
cat(sprintf("\nUpdated master panel with LBNL June 2026 data: %d rows x %d cols.\n", nrow(master_clean), ncol(master_clean)))

# -------------------------------------------------------------------------
# 10. LBNL Empirical Diagnostics (Effective RPS vs Nominal RPS; Compliance Costs vs Retail Prices!)
# -------------------------------------------------------------------------
cat("\n=== LBNL EMPIRICAL DIAGNOSTICS (50 States, 2000-2025) ===\n")
d50 <- master_clean %>%
  filter(abb != "DC", year >= 2000, year <= 2025) %>%
  mutate(
    ln_co2_elec_pc = log(co2_elec_percapita_mt),
    ln_co2_total_pc = log(co2totaleia_percapita_mt),
    ln_elec_price_real = log(electricityprice_real2024),
    lbnl_nom_10pp = lbnl_rps_target_pct_lag1 / 10,
    lbnl_eff_10pp = lbnl_rps_effective_target_pct_lag1 / 10,
    lbnl_ces_eff_10pp = lbnl_rps_plus_ces_effective_pct_lag1 / 10
  )

lbnl_diags <- list()
for (fe in c("abb + region_year", "abb + year")) {
  vc <- if (grepl("region_year", fe)) ~abb + region_year else ~abb + year
  for (dv in c("ln_co2_elec_pc", "ln_co2_total_pc", "solargen_pct", "windgen_pct", "coalgen_pct", "ln_elec_price_real")) {
    for (rhs in c("lbnl_nom_10pp", "lbnl_eff_10pp", "lbnl_ces_eff_10pp")) {
      m <- feols(as.formula(paste0(dv, " ~ ", rhs, " | ", fe)), vcov = vc, data = d50)
      ct <- coeftable(m)
      lbnl_diags[[length(lbnl_diags)+1]] <- tibble(
        fe = fe, dv = dv, rhs = rhs, nobs = m$nobs,
        est = round(ct[1,1], 4), se = round(ct[1,2], 4), t_stat = round(ct[1,3], 2), p_val = round(ct[1,4], 4)
      )
    }
  }
  # Also check actual LBNL compliance cost (% of retail bill) vs log real retail electricity price!
  m_cc <- feols(as.formula(paste0("ln_elec_price_real ~ lbnl_rps_cost_pct_bill | ", fe)), vcov = vc, data = d50)
  ct_cc <- coeftable(m_cc)
  lbnl_diags[[length(lbnl_diags)+1]] <- tibble(
    fe = fe, dv = "ln_elec_price_real", rhs = "lbnl_rps_cost_pct_bill (1pp)", nobs = m_cc$nobs,
    est = round(ct_cc[1,1], 4), se = round(ct_cc[1,2], 4), t_stat = round(ct_cc[1,3], 2), p_val = round(ct_cc[1,4], 4)
  )
}
lbnl_diag_df <- bind_rows(lbnl_diags)
write_csv(lbnl_diag_df, file.path(log_dir, "lbnl_fe_diagnostics.csv"))
print(lbnl_diag_df, n = 50, width = 140)

# Update validation_outcomes.csv and source_validation_log.csv to reflect LBNL June 2026 UNBLOCKED & INTEGRATED!
vo <- read_csv(file.path(log_dir, "validation_outcomes.csv"), show_col_types = FALSE, col_types = cols(.default = col_character()))
vo <- vo %>%
  mutate(
    variables = if_else(grepl("LBNL", outcome_group),
                        "lbnl_rps_target_pct, lbnl_ces_target_pct, lbnl_rps_effective_target_pct, lbnl_rps_applicable_share, lbnl_rps_demand_gwh, lbnl_ces_incremental_demand_gwh, lbnl_rps_achievement_pct, lbnl_rps_cost_pct_bill (+ regional MW-AC capacity additions)",
                        variables),
    local_raw_file = if_else(grepl("LBNL", outcome_group),
                             "lbnl_rps/RPS & CES Targets and Demand_June 2026.xlsx ; Historical RPS & CES Target Achievement and Compliance Costs_June 2026.xlsx ; Historical RPS & CES Capacity Additions_June 2026.xlsx",
                             local_raw_file),
    first_year = if_else(grepl("LBNL", outcome_group), "1998 (sales) / 2000 (targets/demand/capacity) / 2007 (costs)", first_year),
    latest_official_year = if_else(grepl("LBNL", outcome_group), "2025 (costs/achievement/capacity) / 2026+ (targets/demand)", latest_official_year),
    n_states = if_else(grepl("LBNL", outcome_group), "51 (sales/targets) / 30 RPS states (achievement/costs)", n_states),
    n_non_na_1998_2026 = if_else(grepl("LBNL", outcome_group),
                                 paste0("1377 targets/demand; ", sum(!is.na(ach_long$lbnl_rps_achievement_pct)), " achievement; ", sum(!is.na(cc_long$lbnl_rps_cost_pct_bill)), " compliance-cost obs"),
                                 n_non_na_1998_2026),
    units = if_else(grepl("LBNL", outcome_group), "% of applicable/statewide sales, GWh, % achievement, % of average retail electricity bill, MW-AC", units),
    revision_and_audit_notes = if_else(grepl("LBNL", outcome_group),
                                       "User-downloaded LBNL June 2026 official workbooks (Galen Barbose) fully parsed and merged into master panel. Confirms IA ~1% (refuting B&W 10.8%), confirms DC solar non-double-counting, adds effective statewide RPS % accounting for muni/coop exemptions, target achievement (median ~100%), actual compliance costs (% of retail bill), and RPS vs Non-RPS MW-AC capacity additions (2000-2025).",
                                       revision_and_audit_notes)
  )
write_csv(vo, file.path(log_dir, "validation_outcomes.csv"))

sv <- read_csv(file.path(log_dir, "source_validation_log.csv"), show_col_types = FALSE, col_types = cols(.default = col_character()))
sv <- sv %>%
  mutate(
    variable = if_else(grepl("^LBNL", variable),
                       "LBNL RPS/CES Targets, Demand, Achievement, Compliance Costs & Capacity Additions [lbnl_rps_target_pct, lbnl_rps_effective_target_pct, lbnl_rps_achievement_pct, lbnl_rps_cost_pct_bill]",
                       variable),
    validation_status = if_else(grepl("^LBNL", variable), "verified_and_integrated_june_2026", validation_status),
    last_verified_year_2026 = if_else(grepl("^LBNL", variable), "2025 (actuals) / 2026 (targets)", last_verified_year_2026),
    historical_discrepancies_1998_2020 = if_else(grepl("^LBNL", variable),
                                                 "User-downloaded LBNL June 2026 official workbooks (Galen Barbose) fully parsed, reconciled against B&W & Group A RPS targets, and merged into master panel.",
                                                 historical_discrepancies_1998_2020),
    definitional_notes = if_else(grepl("^LBNL", variable),
                                 paste0("Units: % sales, GWh, % achievement, % average retail bill, MW-AC; ", sum(!is.na(ach_long$lbnl_rps_achievement_pct)), " achievement obs, ", sum(!is.na(cc_long$lbnl_rps_cost_pct_bill)), " compliance-cost obs."),
                                 definitional_notes)
  )
write_csv(sv, file.path(log_dir, "source_validation_log.csv"))
cat("\nUpdated validation_outcomes.csv and source_validation_log.csv with LBNL June 2026!\n")
cat("Step 8 completed successfully.\n")
