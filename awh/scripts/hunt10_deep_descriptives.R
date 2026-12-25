# Hunt 10 - Deep Descriptives, Coverage, Correlations, Overlap & IRT Discrimination
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
})

df <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds") %>%
  filter(in_discovery == TRUE)
stopifnot(nrow(df) == 760, n_distinct(df$State) == 40, all(df$Year <= 2016), !any(df$holdout_state))

cat("=== 1. POLICY YEAR COVERAGE & MISSINGNESS ===\n")
pol_vars <- c("climate_irt", "climate_action_plan_21", "w_ghg_targets_21", "w_environment_state_nepas_21",
              "RPS_binding", "EERS_target", "environment_ghg_cap_21", "environment_ca_car_emissions_standards_21",
              "w4_electric_decoupling_21", "w4_gas_decoupling_21", "netmeter_yearadopted_21",
              "environment_publicbenefit_funds_21", "w4_environment_state_rps_21", "ghg_standards_21",
              "Pol_MandateCount", "Pol_IncentiveEffCount", "Pol_CleanSum_Balanced", "Pol_CleanBinaryCount_Balanced")

cov_tbl <- lapply(pol_vars, function(v) {
  sub <- df %>% filter(!is.na(.data[[v]]))
  yrs <- sort(unique(sub$Year))
  vals <- sort(unique(sub[[v]]))
  data.frame(
    var = v,
    n = nrow(sub),
    min_yr = min(yrs),
    max_yr = max(yrs),
    n_yrs = length(yrs),
    n_unique = length(vals),
    sample_vals = paste(head(round(vals, 2), 6), collapse = ","),
    stringsAsFactors = FALSE
  )
}) %>% bind_rows()
print(as_tibble(cov_tbl), n = 30)

cat("\n=== 2. IRT DISCRIMINATION PARAMETERS ===\n")
disc <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication/policy_index_outputs/state_climate_policy_liberalism_discrimination.RDS")
print(str(disc))
if (is.data.frame(disc)) {
  print(as_tibble(disc) %>% arrange(desc(across(where(is.numeric), ~.x)[[1]])), n = 50)
} else {
  print(disc)
}

cat("\n=== 3. UNION CORRELATIONS (POOLED & WITHIN-STATE) ===\n")
u_vars <- c("Union_Total", "Union_Public", "Union_Private", "Union_Manufacturing", "Union_Construction",
            "Union_PubMinusPriv", "Ideology", "UnifiedDem", "UnifiedRep", "mass_cult_con_est",
            "mass_econ_con_est", "GDP_Manufacturing_Share", "climate_irt", "Pol_MandateCount",
            "RPS_binding", "EERS_target", "Pol_IncentiveEffCount")

u_sub <- df %>% select(State, Year, all_of(u_vars))
cat("\n--- Pooled Correlations (Union rows x Key cols) ---\n")
c_pool <- cor(u_sub %>% select(-State, -Year), use = "pairwise.complete.obs")
print(round(c_pool[1:6, ], 3))

# Within-state demeaned (and two-way demeaned via residuals)
u_wth <- u_sub %>%
  group_by(State) %>%
  mutate(across(-Year, ~ .x - mean(.x, na.rm = TRUE))) %>%
  ungroup()
c_wth <- cor(u_wth %>% select(-State, -Year), use = "pairwise.complete.obs")
cat("\n--- Within-State Demeaned Correlations ---\n")
print(round(c_wth[1:6, ], 3))

# Check positivity: UnifiedDem x Union_Public & Union_Manufacturing quartiles
cat("\n=== 4. POSITIVITY: UnifiedDem OVERLAP ACROSS UNION QUARTILES ===\n")
df_u <- df %>%
  filter(!is.na(UnifiedDem)) %>%
  mutate(
    q_Pub = ntile(Union_Public, 4),
    q_Mfg = ntile(Union_Manufacturing, 4),
    q_Con = ntile(Union_Construction, 4),
    q_Priv = ntile(Union_Private, 4)
  )
cat("UnifiedDem mean & N by Union_Public quartile:\n")
print(df_u %>% group_by(q_Pub) %>% summarise(n = n(), n_st = n_distinct(State), u_min = min(Union_Public), u_max = max(Union_Public), p_UDem = mean(UnifiedDem), p_URep = mean(UnifiedRep)))
cat("UnifiedDem mean & N by Union_Manufacturing quartile:\n")
print(df_u %>% group_by(q_Mfg) %>% summarise(n = n(), n_st = n_distinct(State), u_min = min(Union_Manufacturing), u_max = max(Union_Manufacturing), p_UDem = mean(UnifiedDem), p_URep = mean(UnifiedRep)))

# Check within-state switches in UnifiedDem by baseline Union_Public / Union_Manufacturing
st_base <- df %>%
  filter(Year <= 2000) %>%
  group_by(State) %>%
  summarise(
    Base_Union_Public = mean(Union_Public, na.rm = TRUE),
    Base_Union_Mfg = mean(Union_Manufacturing, na.rm = TRUE),
    Base_Union_Con = mean(Union_Construction, na.rm = TRUE),
    Base_Union_Priv = mean(Union_Private, na.rm = TRUE),
    .groups = "drop"
  )
st_sw <- df %>%
  filter(!is.na(UnifiedDem)) %>%
  group_by(State) %>%
  summarise(
    n_UDem = sum(UnifiedDem == 1),
    n_URep = sum(UnifiedRep == 1),
    ever_switch_UDem = (n_UDem > 0 & n_UDem < n()),
    .groups = "drop"
  ) %>%
  left_join(st_base, by = "State")
cat("\nStates that switch UnifiedDem status (N=", sum(st_sw$ever_switch_UDem), ") vs Always/Never:\n", sep = "")
print(st_sw %>% group_by(ever_switch_UDem) %>% summarise(n_st = n(), pub_mean = mean(Base_Union_Public), pub_sd = sd(Base_Union_Public), mfg_mean = mean(Base_Union_Mfg), mfg_sd = sd(Base_Union_Mfg)))

cat("\n=== 5. SHOR-MCCARTY CHAMBER SPLIT & SKEWNESS CHECK ===\n")
sm_chk <- df %>%
  mutate(
    ChamberRegime = case_when(
      is.na(HouseMajorityRep) | is.na(SenateMajorityRep) ~ "Missing/Unicameral",
      HouseMajorityRep == 1 & SenateMajorityRep == 1 ~ "BothRep",
      HouseMajorityRep == 0 & SenateMajorityRep == 0 ~ "BothDem",
      HouseMajorityRep == 1 & SenateMajorityRep == 0 ~ "HouseRep_SenDem",
      HouseMajorityRep == 0 & SenateMajorityRep == 1 ~ "HouseDem_SenRep"
    )
  )
print(sm_chk %>% count(ChamberRegime) %>% mutate(pct = round(100 * n / sum(n), 1)))
cat("Unique states ever in each ChamberRegime:\n")
print(sm_chk %>% group_by(ChamberRegime) %>% summarise(n_states = n_distinct(State), states = paste(sort(unique(State)), collapse = ",")))
cat("Missing Shor-McCarty observations by state:\n")
print(df %>% filter(is.na(hou_chamber) | is.na(sen_chamber)) %>% count(State, is_h_na = is.na(hou_chamber), is_s_na = is.na(sen_chamber)))

cat("\n=== 6. BEA SAINC6N SUPPRESSION AUDIT ===\n")
bea_na <- df %>%
  group_by(State) %>%
  summarise(
    na_OilGas = sum(is.na(Comp_OilGas_Share)),
    na_CoalExOG = sum(is.na(Comp_CoalExOG_Share)),
    na_Util = sum(is.na(Comp_Utilities_Share)),
    na_Heavy = sum(is.na(Comp_HeavyCivil_Share)),
    na_Constr = sum(is.na(Comp_Construction_Share)),
    na_Mfg = sum(is.na(Comp_Manufacturing_Share)),
    .groups = "drop"
  ) %>%
  filter(na_OilGas + na_CoalExOG + na_Util + na_Heavy + na_Constr + na_Mfg > 0)
print(as_tibble(bea_na), n = 45)

cat("\n=== 7. NREL WIND CF vs DIST TO TRANSMISSION (39 STATES) ===\n")
nrel_st <- df %>%
  filter(Year == 2016, !is.na(NREL_Wind_MeanCF)) %>%
  select(State, CensusRegion, NREL_Wind_MeanCF, NREL_Wind_MeanDistTrans_km, NREL_Wind_P10DistTrans_km,
         NREL_Solar_MeanCF, NREL_Solar_MeanDistTrans_km, Gen_Wind_Share, Gen_Wind_MWh_pc, RPS_binding)
cat("Cor(WindCF, WindDistTrans):", round(cor(nrel_st$NREL_Wind_MeanCF, nrel_st$NREL_Wind_MeanDistTrans_km), 3), "\n")
cat("Cor(WindCF, WindP10Dist):", round(cor(nrel_st$NREL_Wind_MeanCF, nrel_st$NREL_Wind_P10DistTrans_km), 3), "\n")
cat("Cor(SolarCF, SolarDistTrans):", round(cor(nrel_st$NREL_Solar_MeanCF, nrel_st$NREL_Solar_MeanDistTrans_km), 3), "\n")
cat("Top 12 Wind CF states with DistTrans and 2016 Wind Share:\n")
print(as_tibble(nrel_st %>% arrange(desc(NREL_Wind_MeanCF)) %>% head(15)))
