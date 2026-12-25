#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
})
options(width = 160)
data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
cw <- read_dta(file.path(data_root, "repo_data/replication/validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta"))
cat("Caughey-Warshaw dims:", dim(cw), "\n")
print(names(cw))

raw <- readRDS(file.path(data_root, "master_panel_v2.rds"))
cat("\n=== CHECK W2c SWITCHERS (UnifiedRep, UnifiedDem, SplitLegislature, UnifiedAny) ===\n")
raw2 <- raw %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    Base_Mfg_Share = first(GDP_Manufacturing_Share[Year == 1998]),
    UnifiedAny     = case_when(is.na(SplitLegislature) ~ NA_integer_, TRUE ~ as.integer(SplitLegislature == 0L)),
    UnifiedAny_lag1 = lag(UnifiedAny, 1),
    FlipToUnifiedAny = as.integer(UnifiedAny == 1L & lag(UnifiedAny, 1) == 0L),
    FlipToDivided    = as.integer(UnifiedAny == 0L & lag(UnifiedAny, 1) == 1L)
  ) %>%
  ungroup()

cat("NA counts for SplitLegislature / UnifiedAny / UnifiedRep / UnifiedDem:\n")
print(colSums(is.na(raw2[, c("UnifiedRep", "UnifiedDem", "SplitLegislature", "UnifiedAny", "UnifiedAny_lag1")])))

cat("\nStates with ANY missing SplitLegislature:\n")
print(raw2 %>% filter(is.na(SplitLegislature)) %>% count(State))

sw_any <- raw2 %>%
  group_by(State, CensusRegion, holdout_state, EverDeregulated) %>%
  summarise(
    Base_Mfg_98 = round(first(Base_Mfg_Share), 2),
    n_unif_rep  = sum(UnifiedRep_lag1 == 1, na.rm = TRUE),
    n_unif_dem  = sum(UnifiedDem_lag1 == 1, na.rm = TRUE),
    n_split     = sum(SplitLegislature_lag1 == 1, na.rm = TRUE),
    n_flip_to_unif = sum(FlipToUnifiedAny == 1, na.rm = TRUE),
    n_flip_to_div  = sum(FlipToDivided == 1, na.rm = TRUE),
    is_any_switcher = (sum(UnifiedAny_lag1 == 1, na.rm = TRUE) > 0 & sum(UnifiedAny_lag1 == 0, na.rm = TRUE) > 0),
    .groups = "drop"
  )
cat("\nAll UnifiedAny (Unified vs Split Legislature) switchers:\n")
print(as.data.frame(sw_any %>% filter(is_any_switcher) %>% arrange(holdout_state, EverDeregulated, Base_Mfg_98)), row.names = FALSE)

cat("\nHoldout A ALL 10 states political breakdown:\n")
print(as.data.frame(sw_any %>% filter(holdout_state) %>% arrange(EverDeregulated, Base_Mfg_98)), row.names = FALSE)

cat("\n=== CHECK W2a-1 DESCRIPTIVES: EERS vs DEREGULATION & FUEL MIX ===\n")
raw_eers <- raw2 %>%
  group_by(State) %>%
  mutate(
    Base_GasShare_98  = first(Gen_Gas_Share[Year == 1998]),
    Base_CoalShare_98 = first(Gen_Coal_Share[Year == 1998]),
    EERS_bin = if_else(is.na(EERS_target), NA_integer_, as.integer(EERS_target > 0))
  ) %>%
  summarise(
    holdout_state = first(holdout_state),
    CensusRegion = first(CensusRegion),
    EverDeregulated = first(EverDeregulated),
    dereg_yr = if (any(UtilityDereg == 1, na.rm = TRUE)) min(Year[UtilityDereg == 1], na.rm = TRUE) else NA_integer_,
    eers_first_yr = if (any(EERS_bin == 1, na.rm = TRUE)) min(Year[EERS_bin == 1], na.rm = TRUE) else NA_integer_,
    Base_GasShare_98 = round(first(Base_GasShare_98), 3),
    Base_CoalShare_98 = round(first(Base_CoalShare_98), 3),
    mean_P_Ind_pre08  = round(mean(Price_Elec_Ind[Year <= 2007], na.rm = TRUE), 2),
    mean_P_Ind_post10 = round(mean(Price_Elec_Ind[Year >= 2010], na.rm = TRUE), 2),
    pct_chg_Ind       = round(100 * (mean_P_Ind_post10 / mean_P_Ind_pre08 - 1), 1),
    .groups = "drop"
  )
cat("\nEERS adoption vs EverDeregulated cross-tab:\n")
print(table(EERS_adopted = !is.na(raw_eers$eers_first_yr), EverDeregulated = raw_eers$EverDeregulated))
cat("\nGroup means by (EERS_adopted x EverDeregulated):\n")
print(as.data.frame(
  raw_eers %>%
    group_by(EverDeregulated, EERS_adopted = !is.na(eers_first_yr)) %>%
    summarise(
      n = n(),
      mean_BaseGas98  = round(mean(Base_GasShare_98), 3),
      mean_BaseCoal98 = round(mean(Base_CoalShare_98), 3),
      mean_pct_chg_Ind = round(mean(pct_chg_Ind), 1),
      med_pct_chg_Ind  = round(median(pct_chg_Ind), 1),
      .groups = "drop"
    )
), row.names = FALSE)
