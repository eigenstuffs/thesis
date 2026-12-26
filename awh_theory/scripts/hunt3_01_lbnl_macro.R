#!/usr/bin/env Rscript
# Hunt 3: Script 01 - Macro Structural Anatomy of LBNL Capacity Additions (2000-2025)
suppressPackageStartupMessages({
  library(tidyverse)
})

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs"
lbnl_raw <- read_csv("/Users/bohrnsen/Documents/GitHub/thesis/bw_audit/data_clean/lbnl_capacity_additions_2000_2025.csv",
                     show_col_types = FALSE)

# Clean year and define eras
lbnl <- lbnl_raw %>%
  mutate(
    is_pre2000 = year_label == "pre-2000",
    year = suppressWarnings(as.integer(year_label)),
    era = case_when(
      is_pre2000 ~ "pre-2000",
      year >= 2000 & year <= 2010 ~ "2000-2010",
      year >= 2011 & year <= 2015 ~ "2011-2015",
      year >= 2016 & year <= 2020 ~ "2016-2020",
      year >= 2021 & year <= 2025 ~ "2021-2025",
      TRUE ~ NA_character_
    ),
    era = factor(era, levels = c("pre-2000", "2000-2010", "2011-2015", "2016-2020", "2021-2025")),
    tech_grp = case_when(
      technology == "Wind" ~ "Wind",
      technology == "Utility Scale Solar" ~ "Utility Solar",
      technology == "DG Solar" ~ "DG Solar",
      TRUE ~ "Geothermal/Biomass"
    )
  )

cat("=== 0. DATA INTEGRITY CHECK ===\n")
cat("Total rows:", nrow(lbnl), "\n")
cat("Missing mw_ac:", sum(is.na(lbnl$mw_ac)), "\n")
cat("Negative mw_ac:", sum(lbnl$mw_ac < 0, na.rm = TRUE), "\n")
cat("Total MW-AC (2000-2025):", round(sum(lbnl$mw_ac[!lbnl$is_pre2000], na.rm = TRUE), 1), "\n")
cat("Total GW-AC (2000-2025):", round(sum(lbnl$mw_ac[!lbnl$is_pre2000], na.rm = TRUE)/1000, 2), "\n\n")

lbnl_00_25 <- lbnl %>% filter(!is_pre2000)

# 1. YEAR-BY-YEAR: ALL RENEWABLES & BY TECHNOLOGY (RPS vs Non-RPS)
yr_all <- lbnl_00_25 %>%
  group_by(year, rps_status) %>%
  summarise(mw = sum(mw_ac, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = rps_status, values_from = mw, values_fill = 0) %>%
  mutate(
    total_mw = RPS + `Non-RPS`,
    pct_rps = round(100 * RPS / total_mw, 1),
    pct_non_rps = round(100 * `Non-RPS` / total_mw, 1)
  )

cat("=== 1. YEAR-BY-YEAR ALL RENEWABLES (MW-AC, 2000-2025) ===\n")
print(yr_all, n = 30)
write_csv(yr_all, file.path(out_dir, "hunt3_lbnl_yearly_all.csv"))

yr_tech <- lbnl_00_25 %>%
  group_by(year, tech_grp, rps_status) %>%
  summarise(mw = sum(mw_ac, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = rps_status, values_from = mw, values_fill = 0) %>%
  mutate(
    total_mw = RPS + `Non-RPS`,
    pct_non_rps = ifelse(total_mw > 0, round(100 * `Non-RPS` / total_mw, 1), NA_real_)
  )
write_csv(yr_tech, file.path(out_dir, "hunt3_lbnl_yearly_by_tech.csv"))

cat("\n=== 2. YEAR-BY-YEAR % NON-RPS SHARE BY TECHNOLOGY (2000-2025) ===\n")
yr_tech_wide <- yr_tech %>%
  select(year, tech_grp, total_mw, pct_non_rps) %>%
  pivot_wider(names_from = tech_grp, values_from = c(total_mw, pct_non_rps))
print(yr_tech_wide %>% select(year, starts_with("pct_non_rps")), n = 30)

cat("\n=== 2b. YEAR-BY-YEAR TOTAL MW-AC BY TECHNOLOGY (2000-2025) ===\n")
print(yr_tech_wide %>% select(year, starts_with("total_mw")), n = 30)

# 2. ERA-BY-ERA SUMMARY BY TECHNOLOGY
era_tech <- lbnl_00_25 %>%
  group_by(era, tech_grp, rps_status) %>%
  summarise(mw = sum(mw_ac, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = rps_status, values_from = mw, values_fill = 0) %>%
  mutate(
    total_mw = RPS + `Non-RPS`,
    total_gw = round(total_mw / 1000, 2),
    rps_gw = round(RPS / 1000, 2),
    non_rps_gw = round(`Non-RPS` / 1000, 2),
    pct_non_rps = round(100 * `Non-RPS` / total_mw, 1)
  )

era_all <- lbnl_00_25 %>%
  group_by(era, rps_status) %>%
  summarise(mw = sum(mw_ac, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = rps_status, values_from = mw, values_fill = 0) %>%
  mutate(
    tech_grp = "ALL RENEWABLES",
    total_mw = RPS + `Non-RPS`,
    total_gw = round(total_mw / 1000, 2),
    rps_gw = round(RPS / 1000, 2),
    non_rps_gw = round(`Non-RPS` / 1000, 2),
    pct_non_rps = round(100 * `Non-RPS` / total_mw, 1)
  )

era_tech_full <- bind_rows(era_all, era_tech) %>%
  arrange(tech_grp, era)
cat("\n=== 3. ERA-BY-ERA BREAKDOWN BY TECHNOLOGY (GW-AC & % NON-RPS) ===\n")
print(era_tech_full %>% select(tech_grp, era, total_gw, rps_gw, non_rps_gw, pct_non_rps), n = 30)
write_csv(era_tech_full, file.path(out_dir, "hunt3_lbnl_era_by_tech.csv"))

# 3. ERA-BY-ERA BY REGION (ALL TECH, AND WIND vs UTILITY SOLAR vs DG SOLAR)
era_reg <- lbnl_00_25 %>%
  group_by(era, region, rps_status) %>%
  summarise(mw = sum(mw_ac, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = rps_status, values_from = mw, values_fill = 0) %>%
  mutate(
    total_gw = round((RPS + `Non-RPS`)/1000, 2),
    rps_gw = round(RPS/1000, 2),
    non_rps_gw = round(`Non-RPS`/1000, 2),
    pct_non_rps = round(100 * `Non-RPS` / (RPS + `Non-RPS`), 1)
  ) %>%
  group_by(era) %>%
  mutate(share_of_us_additions_pct = round(100 * total_gw / sum(total_gw), 1)) %>%
  ungroup()

cat("\n=== 4. ERA-BY-ERA BY REGION (ALL RENEWABLES: GW-AC, SHARE OF US, % NON-RPS) ===\n")
print(era_reg %>% arrange(region, era) %>% select(region, era, total_gw, share_of_us_additions_pct, rps_gw, non_rps_gw, pct_non_rps), n = 40)
write_csv(era_reg, file.path(out_dir, "hunt3_lbnl_era_by_region.csv"))

# Region x Tech x Era
era_reg_tech <- lbnl_00_25 %>%
  filter(tech_grp %in% c("Wind", "Utility Solar", "DG Solar")) %>%
  group_by(era, tech_grp, region, rps_status) %>%
  summarise(mw = sum(mw_ac, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = rps_status, values_from = mw, values_fill = 0) %>%
  mutate(
    total_gw = round((RPS + `Non-RPS`)/1000, 2),
    pct_non_rps = ifelse((RPS + `Non-RPS`) > 0, round(100 * `Non-RPS` / (RPS + `Non-RPS`), 1), NA_real_)
  ) %>%
  group_by(era, tech_grp) %>%
  mutate(reg_share_tech_pct = round(100 * total_gw / sum(total_gw), 1)) %>%
  ungroup()
write_csv(era_reg_tech, file.path(out_dir, "hunt3_lbnl_era_region_tech.csv"))

cat("\n=== 4b. 2021-2025 BY REGION x TECHNOLOGY (GW-AC, REGIONAL SHARE, % NON-RPS) ===\n")
print(era_reg_tech %>% filter(era == "2021-2025") %>% arrange(tech_grp, desc(total_gw)), n = 30)

# 4. OFFTAKER ANATOMY: ERA x OFFTAKER x RPS_STATUS (AND YEARLY)
era_offtaker <- lbnl_00_25 %>%
  group_by(era, offtaker, rps_status) %>%
  summarise(mw = sum(mw_ac, na.rm = TRUE), .groups = "drop") %>%
  group_by(era) %>%
  mutate(
    era_total_mw = sum(mw),
    share_of_era_pct = round(100 * mw / era_total_mw, 1),
    gw = round(mw / 1000, 2)
  ) %>%
  ungroup()

cat("\n=== 5. ERA-BY-ERA OFFTAKER x RPS STATUS (GW-AC & % OF ERA TOTAL) ===\n")
print(era_offtaker %>% arrange(era, desc(mw)) %>% select(era, offtaker, rps_status, gw, share_of_era_pct), n = 70)
write_csv(era_offtaker, file.path(out_dir, "hunt3_lbnl_era_offtaker_rps.csv"))

# Offtaker collapsed across RPS_status + % Non-RPS within each offtaker
era_off_summary <- lbnl_00_25 %>%
  group_by(era, offtaker, rps_status) %>%
  summarise(mw = sum(mw_ac, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = rps_status, values_from = mw, values_fill = 0) %>%
  mutate(total_mw = RPS + `Non-RPS`) %>%
  group_by(era) %>%
  mutate(
    total_gw = round(total_mw / 1000, 2),
    share_of_era_pct = round(100 * total_mw / sum(total_mw), 1),
    pct_non_rps = ifelse(total_mw > 0, round(100 * `Non-RPS` / total_mw, 1), NA_real_)
  ) %>%
  ungroup()
cat("\n=== 5b. ERA-BY-ERA OFFTAKER SUMMARY (% OF ERA TOTAL & % NON-RPS WITHIN OFFTAKER) ===\n")
print(era_off_summary %>% arrange(offtaker, era) %>% select(offtaker, era, total_gw, share_of_era_pct, pct_non_rps), n = 40)

# Offtaker x Tech x Era (Wind vs Utility Solar vs DG Solar)
era_off_tech <- lbnl_00_25 %>%
  filter(tech_grp %in% c("Wind", "Utility Solar", "DG Solar")) %>%
  group_by(era, tech_grp, offtaker, rps_status) %>%
  summarise(mw = sum(mw_ac, na.rm = TRUE), .groups = "drop") %>%
  group_by(era, tech_grp) %>%
  mutate(
    share_pct = round(100 * mw / sum(mw), 1),
    gw = round(mw / 1000, 2)
  ) %>%
  ungroup()
write_csv(era_off_tech, file.path(out_dir, "hunt3_lbnl_era_offtaker_tech.csv"))

cat("\n=== 5c. OFFTAKER x RPS SHIFT FOR WIND AND UTILITY SOLAR (2000-2010 vs 2021-2025) ===\n")
print(era_off_tech %>%
        filter(tech_grp %in% c("Wind", "Utility Solar"), era %in% c("2000-2010", "2011-2015", "2016-2020", "2021-2025"), share_pct >= 3) %>%
        arrange(tech_grp, era, desc(share_pct)) %>%
        select(tech_grp, era, offtaker, rps_status, gw, share_pct), n = 80)

# Yearly offtaker channel trajectories (RPS-IOU vs Non-RPS-IOU vs Merchant vs Power Marketer vs On-Site/CommSolar vs POU)
yr_channels <- lbnl_00_25 %>%
  mutate(channel = case_when(
    offtaker == "IOU" & rps_status == "RPS" ~ "IOU_RPS",
    offtaker == "IOU" & rps_status == "Non-RPS" ~ "IOU_NonRPS",
    offtaker == "Merchant/Quasi-Merchant" ~ "Merchant",
    offtaker == "Power Marketer" ~ "PowerMarketer_Corp",
    offtaker %in% c("On-Site", "Community Solar") ~ "OnSite_CommSolar",
    offtaker == "POU" ~ "POU",
    TRUE ~ "Retail_Other"
  )) %>%
  group_by(year, channel) %>%
  summarise(mw = sum(mw_ac, na.rm = TRUE), .groups = "drop") %>%
  group_by(year) %>%
  mutate(pct = round(100 * mw / sum(mw), 1)) %>%
  ungroup()

yr_channels_wide <- yr_channels %>%
  select(year, channel, pct) %>%
  pivot_wider(names_from = channel, values_from = pct, values_fill = 0)
cat("\n=== 6. YEAR-BY-YEAR CHANNEL SHARE (% OF ALL ANNUAL MW-AC ADDITIONS) ===\n")
print(yr_channels_wide, n = 30)
write_csv(yr_channels_wide, file.path(out_dir, "hunt3_lbnl_yearly_channels.csv"))

# Also split Merchant & Power Marketer by RPS vs Non-RPS across years
yr_non_iou <- lbnl_00_25 %>%
  filter(offtaker %in% c("Merchant/Quasi-Merchant", "Power Marketer", "IOU")) %>%
  group_by(year, offtaker, rps_status) %>%
  summarise(mw = sum(mw_ac, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = rps_status, values_from = mw, values_fill = 0) %>%
  mutate(total_mw = RPS + `Non-RPS`, pct_non_rps = ifelse(total_mw > 0, round(100*`Non-RPS`/total_mw, 1), NA_real_))
write_csv(yr_non_iou, file.path(out_dir, "hunt3_lbnl_yearly_major_offtakers.csv"))

# Regional blocs: Coastal/Blue RPS Core (CA + NE + Mid-Atlantic) vs Interior/South Market Core (TX + Midwest + Southeast + Non-CA West)
era_bloc <- lbnl_00_25 %>%
  mutate(bloc = ifelse(region %in% c("California", "Northeast", "Mid-Atlantic"),
                       "Coastal_RPS_Core (CA/NE/MidAtl)",
                       "Interior_South (TX/MW/SE/NonCA-W)")) %>%
  group_by(era, bloc, rps_status) %>%
  summarise(mw = sum(mw_ac, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = rps_status, values_from = mw, values_fill = 0) %>%
  mutate(total_gw = round((RPS + `Non-RPS`)/1000, 2),
         pct_non_rps = round(100 * `Non-RPS` / (RPS + `Non-RPS`), 1)) %>%
  group_by(era) %>%
  mutate(us_share_pct = round(100 * total_gw / sum(total_gw), 1)) %>%
  ungroup()

cat("\n=== 7. MACRO REGIONAL BLOCS BY ERA ===\n")
print(era_bloc, n = 20)
write_csv(era_bloc, file.path(out_dir, "hunt3_lbnl_era_blocs.csv"))
