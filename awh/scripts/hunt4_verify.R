#!/usr/bin/env Rscript
# ==============================================================================
# AWH Hunter 4 Verification: Lead/Lag Placebos, RPS Long-Horizon Event Study,
# and Interstate Electricity Leakage Check
# STRICT DISCOVERY SAMPLE ONLY: in_discovery == TRUE (40 states, 1998-2016, N=760)
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(purrr); library(readr); library(fixest)
})
setFixest_notes(FALSE)

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/outputs"
df <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel.rds") %>%
  filter(in_discovery == TRUE) %>%
  arrange(State, Year)
stopifnot(nrow(df) == 760L, length(unique(df$State)) == 40L, max(df$Year) == 2016L, all(!df$holdout_state))

df <- df %>%
  mutate(
    log_EPC     = log(EmissionsPerCapita_tCO2),
    log_ElecCO2 = log(Elec_CO2_pc),
    log_Gen_pc  = log(Gen_Total_MWh / (Pop_Thousands * 1000)),
    log_ElecCI  = log(Elec_CarbonIntensity_t_per_MWh),
    log_ElecCons_pc = log(ElecRetailCons_BBtu / Pop_Thousands),
    log_NetGenRatio = log_Gen_pc - log_ElecCons_pc,
    Post2008    = as.integer(Year >= 2008L)
  ) %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    irt_lead3 = lead(climate_irt, 3), irt_lead2 = lead(climate_irt, 2), irt_lead1 = lead(climate_irt, 1),
    irt_lag0  = climate_irt,
    irt_lag1  = lag(climate_irt, 1), irt_lag2 = lag(climate_irt, 2), irt_lag3 = lag(climate_irt, 3),
    irt_lag4  = lag(climate_irt, 4), irt_lag5 = lag(climate_irt, 5),
    rps_lead3 = lead(RPS_binding, 3), rps_lead2 = lead(RPS_binding, 2), rps_lead1 = lead(RPS_binding, 1),
    rps_lag0  = RPS_binding,
    rps_lag1  = lag(RPS_binding, 1), rps_lag2 = lag(RPS_binding, 2), rps_lag3 = lag(RPS_binding, 3),
    rps_lag4  = lag(RPS_binding, 4), rps_lag5 = lag(RPS_binding, 5),
    rps_adopt_yr = ifelse(any(RPS_binding > 0, na.rm=TRUE), min(Year[RPS_binding > 0], na.rm=TRUE), NA_integer_)
  ) %>%
  ungroup()

# 1. Save Lead-Lag Placebo Table (climate_irt & RPS_binding)
ll_list <- list()
for (grp in list(
  list(x = "climate_irt", vars = c("irt_lead3","irt_lead2","irt_lead1","irt_lag0","irt_lag1","irt_lag2","irt_lag3","irt_lag4","irt_lag5")),
  list(x = "RPS_binding", vars = c("rps_lead3","rps_lead2","rps_lead1","rps_lag0","rps_lag1","rps_lag2","rps_lag3","rps_lag4","rps_lag5"))
)) {
  for (y in c("log_EPC", "log_ElecCO2", "log_ElecCI", "log_Gen_pc", "log_ElecCons_pc")) {
    for (xv in grp$vars) {
      f1 <- feols(as.formula(paste0(y, " ~ ", xv, " | State + Year")), data = df, vcov = ~State)
      f2 <- feols(as.formula(paste0(y, " ~ ", xv, " | State[Year] + Year")), data = df, vcov = ~State)
      ll_list[[length(ll_list) + 1]] <- tibble(
        exposure = grp$x, outcome = y, term = xv,
        twfe_est = coeftable(f1)[1,1], twfe_se = coeftable(f1)[1,2], twfe_p = coeftable(f1)[1,4],
        trend_est = coeftable(f2)[1,1], trend_se = coeftable(f2)[1,2], trend_p = coeftable(f2)[1,4]
      )
    }
  }
}
write_csv(bind_rows(ll_list), file.path(out_dir, "hunt4_06_lead_lag_placebos.csv"))

# 2. Full RPS Event Study k = -4..+10
rps_98 <- df %>% filter(Year == 1998, RPS_binding > 0) %>% pull(State)
d_rps <- df %>% filter(!(State %in% rps_98)) %>%
  mutate(rps_cohort = ifelse(is.na(rps_adopt_yr), 10000L, as.integer(rps_adopt_yr)))

rps_es_list <- list()
for (y in c("RPS_binding", "log_EPC", "log_ElecCO2", "log_ElecCI", "log_Gen_pc", "log_ElecCons_pc", "Gen_WindSolar_Share", "Gen_Coal_Share", "Gen_Gas_Share")) {
  fit <- feols(as.formula(paste0(y, " ~ sunab(rps_cohort, Year, ref.p = -1) | State + Year")), data = d_rps, vcov = ~State)
  ct <- as.data.frame(coeftable(fit))
  ct$term <- rownames(ct)
  ct <- ct %>%
    mutate(k = suppressWarnings(as.integer(gsub("^Year::", "", term))), outcome = y) %>%
    filter(!is.na(k), k >= -4, k <= 10) %>%
    rename(est = Estimate, se = `Std. Error`, tval = `t value`, pval = `Pr(>|t|)`)
  rps_es_list[[length(rps_es_list) + 1]] <- ct
}
rps_es_df <- bind_rows(rps_es_list)
write_csv(rps_es_df, file.path(out_dir, "hunt4_06_rps_event_study_long.csv"))

cat("=== RPS EVENT STUDY LONG HORIZON (k = -4..+10) FOR log_ElecCI & log_ElecCO2 & log_EPC ===\n")
print(as.data.frame(rps_es_df %>%
  filter(outcome %in% c("RPS_binding", "log_ElecCI", "log_ElecCO2", "log_EPC", "Gen_WindSolar_Share")) %>%
  select(outcome, k, est, pval) %>%
  mutate(cell = sprintf("%.3f(p=%.2f)", est, pval)) %>%
  select(outcome, k, cell) %>%
  pivot_wider(names_from = outcome, values_from = cell) %>%
  arrange(k)), row.names = FALSE)

# 3. Also check RPS_binding sunab WITH Region x Year FE!
cat("\n=== RPS SUNAB ATT SENSITIVITY (State+Year vs Region x Year) ===\n")
for (y in c("log_EPC", "log_ElecCO2", "log_ElecCI", "log_ElecCons_pc", "Gen_WindSolar_Share")) {
  f1 <- feols(as.formula(paste0(y, " ~ sunab(rps_cohort, Year, ref.p = -1) | State + Year")), data = d_rps, vcov = ~State)
  f2 <- feols(as.formula(paste0(y, " ~ sunab(rps_cohort, Year, ref.p = -1) | State + CensusRegion^Year")), data = d_rps, vcov = ~State)
  a1 <- coeftable(summary(f1, agg="att"))
  a2 <- coeftable(summary(f2, agg="att"))
  cat(sprintf("%-20s | State+Yr ATT=%.3f (SE=%.3f, p=%.3f) | RegxYr ATT=%.3f (SE=%.3f, p=%.3f)\n",
      y, a1[1,1], a1[1,2], a1[1,4], a2[1,1], a2[1,2], a2[1,4]))
}
