#!/usr/bin/env Rscript
# ==============================================================================
# W1 Forensic Check: Missingness, Extreme Values, and IRT Negative-Weight Irony
# ==============================================================================
suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 160)
panel_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds"
pol_path   <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication/policies_updated.csv"
irt_path   <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication/policy_index_outputs/state_climate_policy_liberalism_discrimination.RDS"

df <- readRDS(panel_path)

cat("=== 1. MISSING VALUES IN KEY VARIABLES ===\n")
cat("GasTax NA rows:\n")
print(df %>% filter(is.na(GasTax)) %>% select(State, Year, GasTax, Price_MotorGas))
cat("climate_irt NA years:\n")
print(table(df$Year[is.na(df$climate_irt)]))
cat("EERS_target NA years:\n")
print(table(df$Year[is.na(df$EERS_target)]))
cat("CA car standards NA years:\n")
print(table(df$Year[is.na(df$environment_ca_car_emissions_standards_21)]))
cat("Price_Gas_Ind <= 0 rows:\n")
print(df %>% filter(is.na(Price_Gas_Ind) | Price_Gas_Ind <= 0) %>% select(State, Year, Price_Gas_Ind, Gas_Ind_pc_MMBtu))
cat("Extreme CDD_z (> 6):\n")
print(df %>% filter(abs(CDD_z) > 6) %>% select(State, Year, CDD, CDD_z, HDD, HDD_z) %>% head(20))

cat("\n=== 2. IRT NEGATIVE-WEIGHT FORENSICS FOR z_gasoline_tax ===\n")
irt_d <- readRDS(irt_path)
cat("IRT discrimination for z_gasoline_tax:\n")
print(irt_d %>% filter(ITEM == "z_gasoline_tax"))

# Check pooled, cross-sectional (within-year), and within-state correlations between GasTax and climate_irt / Ideology
d_cc <- df %>% filter(!is.na(GasTax), !is.na(climate_irt))
cat(sprintf("Master panel (1998-2020, N=%d):\n", nrow(d_cc)))
cat(sprintf("  Pooled cor(GasTax, climate_irt)      = %.4f\n", cor(d_cc$GasTax, d_cc$climate_irt)))
cat(sprintf("  Pooled cor(GasTax, Ideology)         = %.4f (higher Ideology = more conservative)\n", cor(d_cc$GasTax, d_cc$Ideology, use="complete.obs")))

by_yr <- d_cc %>%
  group_by(Year) %>%
  summarise(
    r_irt = cor(GasTax, climate_irt),
    r_ideo = cor(GasTax, Ideology, use = "complete.obs"),
    mean_gt = mean(GasTax),
    mean_irt = mean(climate_irt),
    .groups = "drop"
  )
cat("\nCross-sectional cor(GasTax, climate_irt) & means by year (1999-2020):\n")
print(as.data.frame(by_yr %>% mutate(across(-Year, ~round(.x, 4)))), row.names = FALSE)

# Within-state correlation (demeaned by state) & TWFE correlation (demeaned by state + year)
m_st   <- feols(GasTax ~ climate_irt | State, data = d_cc, vcov = ~State)
m_twfe <- feols(GasTax ~ climate_irt | State + Year, data = d_cc, vcov = ~State)
m_yr   <- feols(GasTax ~ climate_irt | Year, data = d_cc, vcov = ~State)
cat("\nGasTax ~ climate_irt regressions:\n")
cat(sprintf("  Year FE only (cross-sectional avg): b = %.4f (SE = %.4f, t = %.2f, p = %.4f)\n",
            coef(m_yr)[1], se(m_yr)[1], coeftable(m_yr)[1,3], pvalue(m_yr)[1]))
cat(sprintf("  State FE only (within-state over time): b = %.4f (SE = %.4f, t = %.2f, p = %.4f)\n",
            coef(m_st)[1], se(m_st)[1], coeftable(m_st)[1,3], pvalue(m_st)[1]))
cat(sprintf("  State + Year FE (TWFE): b = %.4f (SE = %.4f, t = %.2f, p = %.4f)\n",
            coef(m_twfe)[1], se(m_twfe)[1], coeftable(m_twfe)[1,3], pvalue(m_twfe)[1]))

# Also check full 1970-2020 in policies_updated.csv!
if (file.exists(pol_path)) {
  pol <- read_csv(pol_path, show_col_types = FALSE) %>% rename(State = abb, Year = year)
  cat("\n=== 3. FULL 1970-2020 GAS TAX TREND IN policies_updated.csv ===\n")
  if ("z_gasoline_tax" %in% names(pol)) {
    p_tr <- pol %>%
      filter(Year %in% c(1970, 1975, 1980, 1985, 1990, 1995, 2000, 2005, 2010, 2015, 2019, 2020)) %>%
      group_by(Year) %>%
      summarise(
        n = sum(!is.na(z_gasoline_tax)),
        mean_gt = round(mean(z_gasoline_tax, na.rm = TRUE), 4),
        sd_gt = round(sd(z_gasoline_tax, na.rm = TRUE), 4),
        mean_rps = round(mean(w4_environment_state_rps_21 > 0, na.rm = TRUE), 3),
        mean_cap = round(mean(climate_action_plan_21 > 0, na.rm = TRUE), 3),
        .groups = "drop"
      )
    print(as.data.frame(p_tr), row.names = FALSE)
  }
}

# Check top 10 & bottom 10 states by GasTax in 2016 vs climate_irt
cat("\nTop 10 & Bottom 10 States by GasTax in 2016:\n")
d16 <- df %>% filter(Year == 2016) %>% select(State, GasTax, climate_irt, Ideology, holdout_state) %>% arrange(desc(GasTax))
cat("Top 10:\n"); print(as.data.frame(head(d16, 10)), row.names = FALSE)
cat("Bottom 10:\n"); print(as.data.frame(tail(d16, 10)), row.names = FALSE)
