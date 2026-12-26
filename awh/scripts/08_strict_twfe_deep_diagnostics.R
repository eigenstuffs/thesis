suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

d <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds")
out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/outputs"

d <- d %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    RetailSales_MWh = ElecRetailCons_BBtu * 293.07107,
    WS_of_Retail_pct = 100 * Gen_WindSolar_MWh / RetailSales_MWh,
    Gen_Total_pc = Gen_Total_MWh / Pop_Thousands,
    log_Gen_Total_pc = log(pmax(Gen_Total_pc, 0.001)),
    log_ElecCO2 = log(pmax(Elec_CO2_pc, 0.01)),
    log_ElecCI = log(pmax(Elec_CarbonIntensity_t_per_MWh, 0.001)),
    log_EPC = log(EmissionsPerCapita_tCO2),
    log_NonElecCO2 = log(pmax(NonElec_CO2_pc, 0.01)),
    log_MotorGas = log(MotorGas_pc_MMBtu),
    log_P_Res = log(Price_Elec_Res),
    RPS_L1 = lag(RPS_binding, 1),
    RPS_any = as.integer(!is.na(RPS_binding) & RPS_binding > 0),
    RPS_first_yr = ifelse(any(RPS_any == 1), min(Year[RPS_any == 1]), 0L),
    IRT_L1 = lag(climate_irt, 1),
    GasTax_L1 = lag(GasTax, 1),
    d_GasTax = GasTax - lag(GasTax, 1),
    stat_hike_ev = as.integer(!is.na(d_GasTax) & d_GasTax >= 0.03),
    cum_stat_hike = cumsum(ifelse(!is.na(d_GasTax) & d_GasTax >= 0.01, d_GasTax, 0)),
    cum_stat_hike_L1 = lag(cum_stat_hike, 1)
  ) %>%
  ungroup()

d19 <- d %>% filter(Year >= 1999, Year <= 2019)

cat("=================================================================\n")
cat("PUZZLE 1: WHY IS RPS_L1 -> log_ElecCO2 = -8.2% UNDER State + Year?\n")
cat("=================================================================\n")

# 1A. Decompose log_ElecCO2 = log(Gen_Total_pc) + log(Elec_CI) + check Coal/Gas/Wind/Solar/Nuclear/Hydro shares
decomp_vars <- c("log_ElecCO2", "log_Gen_Total_pc", "log_ElecCI",
                 "Gen_Coal_Share", "Gen_Gas_Share", "Gen_Nuclear_Share",
                 "Gen_Hydro_Share", "Gen_Wind_Share", "Gen_Solar_Share",
                 "WS_of_Retail_pct", "NetElecImport_Share_ELISB", "log_EPC", "log_NonElecCO2")
cat("--- 1A. Strict | State + Year Decomposition (per +10 pp RPS_L1, 1999-2019, All 50) ---\n")
decomp_tbl <- map_dfr(decomp_vars, function(y) {
  sub <- d19 %>% filter(!is.na(.data[[y]]), !is.na(RPS_L1))
  m_all <- feols(as.formula(paste0(y, " ~ I(RPS_L1/10) | State + Year")), data = sub, vcov = ~State)
  m_dis <- feols(as.formula(paste0(y, " ~ I(RPS_L1/10) | State + Year")), data = sub %>% filter(holdout_state == FALSE), vcov = ~State)
  m_hoA <- feols(as.formula(paste0(y, " ~ I(RPS_L1/10) | State + Year")), data = sub %>% filter(holdout_state == TRUE), vcov = ~State)
  tibble(
    outcome = y,
    all50 = unname(coef(m_all)[1]), all50_p = unname(pvalue(m_all)[1]),
    disc40 = unname(coef(m_dis)[1]), disc40_p = unname(pvalue(m_dis)[1]),
    hoA10 = unname(coef(m_hoA)[1]), hoA10_p = unname(pvalue(m_hoA)[1])
  )
})
decomp_tbl %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% print(n = 20, width = 160)
write_csv(decomp_tbl, file.path(out_dir, "strict_twfe_06_rps_elecco2_decomp.csv"))

# 1B. Check PPML on Elec_CO2_pc (levels) and LOSO on log_ElecCO2 (is VT/ID/ME/RI driving log_ElecCO2?)
m_ppml <- fepois(Elec_CO2_pc ~ I(RPS_L1/10) | State + Year, data = d19 %>% filter(!is.na(RPS_L1)), vcov = ~State)
m_lvl  <- feols(Elec_CO2_pc ~ I(RPS_L1/10) | State + Year, data = d19 %>% filter(!is.na(RPS_L1)), vcov = ~State)
m_popw <- feols(log_ElecCO2 ~ I(RPS_L1/10) | State + Year, data = d19 %>% filter(!is.na(RPS_L1)), weights = ~Pop_Thousands, vcov = ~State)
cat(sprintf("\nPPML Elec_CO2_pc (per 10pp RPS):   est = %+.4f (SE=%.4f, p=%.4f)\n", coef(m_ppml)[1], se(m_ppml)[1], pvalue(m_ppml)[1]))
cat(sprintf("OLS  Elec_CO2_pc (t/pc per 10pp):  est = %+.4f (SE=%.4f, p=%.4f)\n", coef(m_lvl)[1], se(m_lvl)[1], pvalue(m_lvl)[1]))
cat(sprintf("Pop-Weighted log_ElecCO2 (10pp):   est = %+.4f (SE=%.4f, p=%.4f)\n", coef(m_popw)[1], se(m_popw)[1], pvalue(m_popw)[1]))

# 50-state LOSO on log_ElecCO2 ~ RPS_L1/10 | State + Year
loso_rps <- map_dfr(unique(d19$State), function(st) {
  m <- feols(log_ElecCO2 ~ I(RPS_L1/10) | State + Year, data = d19 %>% filter(State != st, !is.na(RPS_L1)), vcov = ~State)
  tibble(dropped = st, est = unname(coef(m)[1]), p = unname(pvalue(m)[1]))
})
cat("\nLOSO on log_ElecCO2 ~ RPS_L1/10 | State + Year:\n")
cat("  Sig p<0.05:", sum(loso_rps$p < 0.05), "/ 50 | min est =", round(min(loso_rps$est), 4),
    "| max est =", round(max(loso_rps$est), 4), "| max p =", round(max(loso_rps$p), 4), "\n")
cat("  5 most influential states (dropping moves est closest to 0):\n")
loso_rps %>% arrange(desc(est)) %>% slice(1:5) %>% print()

# Drop tiny-denominator VT (near-zero Elec_CO2_pc after nuclear + hydro) and check!
m_novt <- feols(log_ElecCO2 ~ I(RPS_L1/10) | State + Year, data = d19 %>% filter(State != "VT", !is.na(RPS_L1)), vcov = ~State)
cat(sprintf("Drop VT only: log_ElecCO2 = %+.4f (SE=%.4f, p=%.4f)\n", coef(m_novt)[1], se(m_novt)[1], pvalue(m_novt)[1]))

# Check sunab event study on RPS_first_yr -> log_ElecCO2, log_Gen_Total_pc, log_ElecCI, WS_of_Retail_pct, log_EPC
cat("\n--- 1C. Strict | State + Year sunab Event Study (RPS First Adoption) ---\n")
d_sa <- d19 %>% filter(RPS_first_yr == 0 | RPS_first_yr >= 2001)
for (y in c("log_ElecCO2", "log_Gen_Total_pc", "log_ElecCI", "WS_of_Retail_pct", "Gen_Coal_Share", "log_P_Res", "log_EPC")) {
  m <- feols(as.formula(paste0(y, " ~ sunab(RPS_first_yr, Year) | State + Year")), data = d_sa, vcov = ~State)
  att <- summary(m, agg = "att")$coeftable
  # Pre-trend average k = -5..-2
  ct <- coeftable(m)
  pre_idx <- grep("^Year::-[2-5]$", rownames(ct))
  pre_mean <- if (length(pre_idx) > 0) mean(ct[pre_idx, 1]) else NA_real_
  cat(sprintf("  %-18s | ATT = %+7.4f (SE=%.4f, p=%.4f) | mean pre(-5..-2) = %+7.4f\n",
              y, att[1,1], att[1,2], att[1,4], pre_mean))
}

cat("\n=================================================================\n")
cat("PUZZLE 2: STRICT | State + Year LP-DiD FOR STATUTORY GAS TAX HIKES & IRT->GAS\n")
cat("=================================================================\n")
# Strict State + Year LP-DiD for discrete statutory gas tax hikes (>= $0.03/gal)
# Clean controls: no hike in [t-3, t+h]
d_lp <- d %>%
  filter(Year >= 1998, Year <= 2019) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    # Check any hike in recent 3 years
    prior_hike = (lag(stat_hike_ev, 1, 0) + lag(stat_hike_ev, 2, 0) + lag(stat_hike_ev, 3, 0)) > 0
  ) %>%
  ungroup()

lp_res <- map_dfr(-4:4, function(h) {
  sub <- d_lp %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(
      y_h = if (h >= 0) lead(log_MotorGas, h) - lag(log_MotorGas, 1)
            else lag(log_MotorGas, abs(h)) - lag(log_MotorGas, 1)
    ) %>%
    ungroup() %>%
    filter(!is.na(y_h), !is.na(stat_hike_ev))
  if (h == -1) return(tibble(h = -1, est = 0, se = 0, p = NA_real_, N = nrow(sub)))
  m <- feols(y_h ~ stat_hike_ev | State + Year, data = sub, vcov = ~State)
  ct <- coeftable(m)
  tibble(h = h, est = unname(ct[1,1]), se = unname(ct[1,2]), p = unname(ct[1,4]), N = nobs(m))
})
cat("--- Strict | State + Year LP-DiD: Discrete Statutory Gas Tax Hike (>= $0.03/gal) -> log(MotorGas_pc) ---\n")
lp_res %>% mutate(across(where(is.numeric), ~round(.x, 4))) %>% print(n = 10)
write_csv(lp_res, file.path(out_dir, "strict_twfe_07_gastax_lpdid.csv"))

# Check why IRT_L1 -> log_MotorGas was -0.0296 (p=0.009) under State+Year: is it GasTax, Urbanization, or Price_MotorGas?
m_irt_g1 <- feols(log_MotorGas ~ IRT_L1 | State + Year, data = d19, vcov = ~State)
m_irt_g2 <- feols(log_MotorGas ~ IRT_L1 + GasTax_L1 | State + Year, data = d19, vcov = ~State)
m_irt_g3 <- feols(log_MotorGas ~ IRT_L1 + cum_stat_hike_L1 + log(Price_MotorGas) | State + Year, data = d19, vcov = ~State)
m_irt_g4 <- feols(log_MotorGas ~ IRT_L1 + log(RealGDPPerCapita_2012USD) | State + Year, data = d19, vcov = ~State)
cat("\nIRT_L1 -> log_MotorGas under Strict | State + Year (horse race):\n")
print(etable(m_irt_g1, m_irt_g2, m_irt_g3, m_irt_g4, digits = 4))

cat("\n=================================================================\n")
cat("PUZZLE 3: 1990-1998 HISTORICAL MANDATE COUNTS IN policies_updated.csv\n")
cat("=================================================================\n")
pol_hist <- read_csv("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication/policies_updated.csv", show_col_types = FALSE)
cat("policies_updated.csv dims:", nrow(pol_hist), "x", ncol(pol_hist), "\n")
# Find climate/energy mandate columns in policies_updated.csv
clim_cols <- grep("rps|eers|solar|wind|green|ghg|climate|carbon|netmeter|decoup|energy|car_emiss|publicbenefit|efficiency",
                  names(pol_hist), ignore.case = TRUE, value = TRUE)
cat("Climate/energy columns in policies_updated.csv:\n")
print(clim_cols)

# Check how many states have non-zero values in 1990, 1994, 1998, 2002, 2007!
yr_col <- intersect(c("year", "Year"), names(pol_hist))[1]
st_col <- intersect(c("st", "state", "State", "abb"), names(pol_hist))[1]
cat("Year col:", yr_col, "| State col:", st_col, "\n")

pol_hist %>%
  filter(.data[[yr_col]] %in% c(1985, 1990, 1994, 1998, 2002, 2007, 2016)) %>%
  group_by(Year = .data[[yr_col]]) %>%
  summarise(across(all_of(clim_cols), ~sum(.x > 0, na.rm = TRUE)), .groups = "drop") %>%
  print(width = 200)
