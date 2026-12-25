#!/usr/bin/env Rscript
# Wave-2 Hunter 7: Step 1b - Deep Data Forensics (Outliers, Zeros, Missingness, Positivity)
# STRICTLY discovery sample only: in_discovery == TRUE (40 states, 1998-2016)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
})

disc <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds") %>%
  filter(in_discovery == TRUE)
stopifnot(nrow(disc) == 760, max(disc$Year) <= 2016, !any(disc$holdout_state, na.rm = TRUE))

cat("=== 1. CHECK ALL POTENTIAL MANUFACTURING / BASELINE / RPS COLUMNS ===\n")
cat("Mfg cols:", paste(grep("mfg|manuf", names(disc), ignore.case = TRUE, value = TRUE), collapse = ", "), "\n")
cat("Base cols:", paste(grep("^Base_", names(disc), value = TRUE), collapse = ", "), "\n")
cat("RPS/EERS/policy cols:", paste(grep("rps|eers|decoup|netmeter|ghg|publicbenefit|climate|pol_", names(disc), ignore.case = TRUE, value = TRUE), collapse = ", "), "\n")
cat("Price cols:", paste(grep("price|ratio|tax|elec|gas|coal", names(disc), ignore.case = TRUE, value = TRUE), collapse = ", "), "\n\n")

cat("=== 2. ZERO / INF / MISSINGNESS AUDIT ON PRICES ===\n")
cat("Price_Gas_Ind == 0 or NA:\n")
print(disc %>% filter(is.na(Price_Gas_Ind) | Price_Gas_Ind <= 0) %>% select(State, Year, Price_Gas_Res, Price_Gas_Ind, log_Gas_ResInd_Ratio))

cat("\nPrice_Elec_Res / Ind == 0 or NA:\n")
print(disc %>% filter(is.na(Price_Elec_Res) | Price_Elec_Res <= 0 | is.na(Price_Elec_Ind) | Price_Elec_Ind <= 0) %>%
      select(State, Year, Price_Elec_Res, Price_Elec_Ind, log_Elec_ResInd_Ratio))

cat("\nGas_Coal_PriceRatio NA or <= 0 or > 8:\n")
print(disc %>% filter(is.na(Gas_Coal_PriceRatio) | Gas_Coal_PriceRatio <= 0 | Gas_Coal_PriceRatio > 8) %>%
      select(State, Year, Price_Gas_Elec, Price_Coal_Elec, Gas_Coal_PriceRatio, Gen_Coal_Share, Gen_Gas_Share) %>%
      as.data.frame(), row.names = FALSE)

cat("\nSummary of Gas_Coal_PriceRatio by state (N non-NA, N positive, mean, sd):\n")
gcr_st <- disc %>%
  group_by(State, EverDeregulated) %>%
  summarise(
    n_nonmiss = sum(!is.na(Gas_Coal_PriceRatio)),
    n_pos = sum(!is.na(Gas_Coal_PriceRatio) & Gas_Coal_PriceRatio > 0),
    n_zero = sum(!is.na(Gas_Coal_PriceRatio) & Gas_Coal_PriceRatio == 0),
    mean_gcr = round(mean(Gas_Coal_PriceRatio[Gas_Coal_PriceRatio > 0], na.rm = TRUE), 2),
    mean_coal_sh = round(mean(Gen_Coal_Share, na.rm = TRUE), 1),
    coal_98 = round(Gen_Coal_Share[Year == 1998][1], 1),
    coal_16 = round(Gen_Coal_Share[Year == 2016][1], 1),
    .groups = "drop"
  ) %>%
  arrange(desc(coal_98))
print(as.data.frame(gcr_st), row.names = FALSE)

cat("\n=== 3. WEATHER SHOCKS (CDD_z, HDD_z) OUTLIERS & AUTOCORRELATION ===\n")
cat("Top 15 CDD_z values:\n")
print(disc %>% arrange(desc(CDD_z)) %>% select(State, Year, CDD, CDD_anom, CDD_z, HDD, HDD_z) %>% head(15) %>% as.data.frame(), row.names = FALSE)

cat("\nBottom 10 HDD_z values:\n")
print(disc %>% arrange(HDD_z) %>% select(State, Year, CDD, CDD_z, HDD, HDD_anom, HDD_z) %>% head(10) %>% as.data.frame(), row.names = FALSE)

cat("\nCDD_z & HDD_z AR(1) autocorrelation (within-state demeaned and TWFE residualized):\n")
disc_w <- disc %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(CDD_z_l1 = lag(CDD_z, 1), HDD_z_l1 = lag(HDD_z, 1)) %>%
  ungroup()
cat("Raw corr(CDD_z, CDD_z_l1):", round(cor(disc_w$CDD_z, disc_w$CDD_z_l1, use = "complete.obs"), 4), "\n")
cat("Raw corr(CDD_z, CDD_z_l1) excl AK:", round(cor(disc_w$CDD_z[disc_w$State != "AK"], disc_w$CDD_z_l1[disc_w$State != "AK"], use = "complete.obs"), 4), "\n")
cat("Raw corr(HDD_z, HDD_z_l1):", round(cor(disc_w$HDD_z, disc_w$HDD_z_l1, use = "complete.obs"), 4), "\n")

# TWFE residualized AR(1)
suppressPackageStartupMessages(library(fixest))
m_ar_cdd <- feols(CDD_z ~ CDD_z_l1 | State + Year, data = disc_w, vcov = ~State)
m_ar_cdd_noak <- feols(CDD_z ~ CDD_z_l1 | State + Year, data = disc_w %>% filter(State != "AK"), vcov = ~State)
m_ar_hdd <- feols(HDD_z ~ HDD_z_l1 | State + Year, data = disc_w, vcov = ~State)
cat("TWFE AR(1) CDD_z:", round(coef(m_ar_cdd), 4), "(SE", round(se(m_ar_cdd), 4), ")\n")
cat("TWFE AR(1) CDD_z excl AK:", round(coef(m_ar_cdd_noak), 4), "(SE", round(se(m_ar_cdd_noak), 4), ")\n")
cat("TWFE AR(1) HDD_z:", round(coef(m_ar_hdd), 4), "(SE", round(se(m_ar_hdd), 4), ")\n")

cat("\n=== 4. CHECK log_Elec_ResInd_Ratio BY STATE & YEAR ===\n")
cat("Mean log_Elec_ResInd_Ratio by Year:\n")
print(disc %>% group_by(Year) %>% summarise(
  mean_log_ratio = round(mean(log_Elec_ResInd_Ratio, na.rm = TRUE), 4),
  sd_log_ratio = round(sd(log_Elec_ResInd_Ratio, na.rm = TRUE), 4),
  mean_Res = round(mean(Price_Elec_Res, na.rm = TRUE), 2),
  mean_Ind = round(mean(Price_Elec_Ind, na.rm = TRUE), 2),
  mean_GCR = round(mean(Gas_Coal_PriceRatio[Gas_Coal_PriceRatio > 0], na.rm = TRUE), 2),
  .groups = "drop"
) %>% as.data.frame(), row.names = FALSE)

cat("\n=== 5. POSITIVITY / OVERLAP CHECKS ===\n")
cat("EverDeregulated x CensusRegion (states):\n")
print(table(disc$CensusRegion[disc$Year == 1998], disc$EverDeregulated[disc$Year == 1998]))

cat("\nEverDeregulated states in discovery:\n")
print(disc %>% filter(Year == 1998, EverDeregulated == 1) %>% pull(State) %>% sort())

cat("\nUtilityDereg transitions in discovery (1998-2016):\n")
print(disc %>% group_by(State) %>% filter(n_distinct(UtilityDereg) > 1) %>%
      summarise(first_1 = min(Year[UtilityDereg == 1]), last_0 = max(Year[UtilityDereg == 0]),
                ever_back_0 = any(UtilityDereg[Year > min(Year[UtilityDereg == 1])] == 0), .groups = "drop"))

cat("\nEverDeregulated x Base_CoalGen_Share (1998):\n")
print(disc %>% filter(Year == 1998) %>% group_by(EverDeregulated) %>%
      summarise(n = n(), mean_coal = round(mean(Gen_Coal_Share), 1),
                n_coal_gt20 = sum(Gen_Coal_Share > 20),
                n_coal_gt40 = sum(Gen_Coal_Share > 40),
                mean_mfg_gdp = round(mean(GDP_Manufacturing_Share, na.rm = TRUE), 1),
                mean_ideol = round(mean(Base_Ideology, na.rm = TRUE), 2), .groups = "drop"))

cat("\nCheck which states have RPS_binding > 0, EERS_target > 0, decoupling, netmeter, ghg_cap, pbf:\n")
pol_vars <- c("RPS_binding", "EERS_target", "w4_electric_decoupling_21", "netmeter_yearadopted_21",
              "environment_ghg_cap_21", "environment_publicbenefit_funds_21",
              "climate_action_plan_21", "w_ghg_targets_21")
pol_cov <- lapply(pol_vars, function(v) {
  x <- disc[[v]]
  st_sw <- disc %>% group_by(State) %>% summarise(v_rng = diff(range(.data[[v]], na.rm = TRUE)), .groups = "drop")
  data.frame(
    var = v,
    n_nonmiss = sum(!is.na(x)),
    yrs_covered = paste(range(disc$Year[!is.na(x)]), collapse = "-"),
    n_states_ever_pos = n_distinct(disc$State[!is.na(x) & x > 0]),
    n_states_switch = sum(is.finite(st_sw$v_rng) & st_sw$v_rng > 0),
    vals = paste(head(sort(unique(x[!is.na(x)])), 6), collapse = ",")
  )
}) %>% bind_rows()
print(pol_cov, row.names = FALSE)

cat("\nCheck GasTax variation & states with biggest GasTax changes:\n")
gt_st <- disc %>% group_by(State) %>%
  summarise(gt_98 = GasTax[Year == 1998], gt_16 = GasTax[Year == 2016],
            d_gt = gt_16 - gt_98, n_changes = sum(diff(GasTax) != 0, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(abs(d_gt)))
print(head(as.data.frame(gt_st), 15), row.names = FALSE)
cat("Total state-year nonzero GasTax changes:", sum(disc %>% arrange(State, Year) %>% group_by(State) %>% mutate(d = GasTax - lag(GasTax)) %>% pull(d) != 0, na.rm = TRUE), "\n")
