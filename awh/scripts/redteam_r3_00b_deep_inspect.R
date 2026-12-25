#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})
options(width = 180)

# 1. Check repo_data/data and extra_history
cat("=== repo_data/data files ===\n")
print(list.files("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/data", recursive = TRUE))

cat("\n=== extra_history/panel_with_counts.csv ===\n")
pwc <- read_csv("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/extra_history/panel_with_counts.csv", show_col_types = FALSE)
cat("dims:", nrow(pwc), "x", ncol(pwc), "\n")
cat("cols:", paste(names(pwc), collapse = ", "), "\n")
if ("year" %in% names(pwc)) cat("years:", range(pwc$year, na.rm=TRUE), "\n")
if ("Year" %in% names(pwc)) cat("Years:", range(pwc$Year, na.rm=TRUE), "\n")

cat("\n=== cleaned_data_for_analysis.Rda ===\n")
e <- new.env()
load("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication/cleaned_data_for_analysis.Rda", envir = e)
for (nm in ls(e)) {
  obj <- e[[nm]]
  cat("Object:", nm, "| class:", paste(class(obj), collapse=","), "| dim:", paste(dim(obj), collapse="x"), "\n")
  if (is.data.frame(obj)) {
    cat("  cols:", paste(head(names(obj), 30), collapse=", "), "\n")
    yr_col <- intersect(c("year", "Year"), names(obj))
    if (length(yr_col) > 0) {
      cat("  year range:", range(obj[[yr_col[1]]], na.rm=TRUE), "\n")
      for (mc in grep("cult|econ|mass", names(obj), ignore.case=TRUE, value=TRUE)) {
        ok <- obj[[yr_col[1]]][!is.na(obj[[mc]])]
        if (length(ok) > 0) cat(sprintf("    %-30s n=%d yrs=%d-%d\n", mc, length(ok), min(ok), max(ok)))
      }
    }
  }
}

# 2. Descriptives of Solar variables in master_panel_v2.rds by Year
raw <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds")
cat("\n=== Solar descriptives by Year (48 contiguous states) ===\n")
c48 <- raw %>% filter(!is.na(NREL_Solar_MeanCF))
c48 %>%
  group_by(Year) %>%
  summarise(
    Util_pos = sum(Solar_Util_pc_MMBtu > 0, na.rm=TRUE),
    Util_med = round(median(Solar_Util_pc_MMBtu, na.rm=TRUE), 4),
    Util_mean = round(mean(Solar_Util_pc_MMBtu, na.rm=TRUE), 4),
    Util_max = round(max(Solar_Util_pc_MMBtu, na.rm=TRUE), 3),
    Res_pos = sum(Solar_Res_pc_MMBtu > 0, na.rm=TRUE),
    Res_med = round(median(Solar_Res_pc_MMBtu, na.rm=TRUE), 4),
    Res_mean = round(mean(Solar_Res_pc_MMBtu, na.rm=TRUE), 4),
    Res_max = round(max(Solar_Res_pc_MMBtu, na.rm=TRUE), 3),
    Dist_mean = round(mean(Solar_Dist_pc_MMBtu, na.rm=TRUE), 4),
    GenSol_pos = sum(Gen_Solar_MWh_pc > 0, na.rm=TRUE),
    .groups = "drop"
  ) %>%
  as.data.frame() %>%
  print(row.names = FALSE)

cat("\n=== Top 12 states in 2020 for Util_pc vs Res_pc vs Util_Share ===\n")
raw %>%
  filter(Year == 2020) %>%
  mutate(
    Util_Share = Solar_Util_BBtu / pmax(Solar_Util_BBtu + Solar_Dist_BBtu, 1e-9),
    Util_Share_Res = Solar_Util_BBtu / pmax(Solar_Util_BBtu + Solar_Res_BBtu, 1e-9)
  ) %>%
  select(State, holdout_state, CensusRegion, NREL_Solar_MeanCF, Base_Ideology, Price_Elec_Res,
         netmeter_yearadopted_21, w_environment_solar_taxcredit_21,
         Solar_Util_pc_MMBtu, Solar_Res_pc_MMBtu, Solar_Dist_pc_MMBtu, Util_Share) %>%
  arrange(desc(Solar_Util_pc_MMBtu)) %>%
  head(15) %>%
  mutate(across(where(is.numeric), ~round(.x, 3))) %>%
  as.data.frame() %>%
  print(row.names = FALSE)

cat("\n=== Top 12 states in 2020 for Res_pc ===\n")
raw %>%
  filter(Year == 2020) %>%
  mutate(Util_Share = Solar_Util_BBtu / pmax(Solar_Util_BBtu + Solar_Dist_BBtu, 1e-9)) %>%
  select(State, holdout_state, CensusRegion, NREL_Solar_MeanCF, Base_Ideology, Price_Elec_Res,
         netmeter_yearadopted_21, w_environment_solar_taxcredit_21,
         Solar_Util_pc_MMBtu, Solar_Res_pc_MMBtu, Solar_Dist_pc_MMBtu, Util_Share) %>%
  arrange(desc(Solar_Res_pc_MMBtu)) %>%
  head(15) %>%
  mutate(across(where(is.numeric), ~round(.x, 3))) %>%
  as.data.frame() %>%
  print(row.names = FALSE)
