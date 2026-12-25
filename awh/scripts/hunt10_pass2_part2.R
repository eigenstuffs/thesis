#!/usr/bin/env Rscript
# ==============================================================================
# AWH Wave-2 Hunter 10 - Pass 2 Part 2:
# Item-level IRT audit, Sequencing, Chamber Asymmetry, Dem_Skew_S, Bakken & NREL
# STRICT DISCOVERY SAMPLE ONLY: in_discovery == TRUE (40 states, 1998-2016, N=760)
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(fixest)
})

options(scipen = 999, width = 190)
setFixest_notes(FALSE)
out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/outputs"

df <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds") %>%
  filter(in_discovery == TRUE)
stopifnot(nrow(df) == 760, n_distinct(df$State) == 40, all(df$Year <= 2016), !any(df$holdout_state))

zscore <- function(x) {
  s <- sd(x, na.rm = TRUE)
  if (is.na(s) || s == 0) return(rep(NA_real_, length(x)))
  (x - mean(x, na.rm = TRUE)) / s
}

df <- df %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    log_GDPpc = log(RealGDP_M2012USD / Pop_Thousands),
    log_CompPerJob = log(Comp_PerJob_USD),
    hou_chamber_lead1 = lead(hou_chamber, 1),
    sen_chamber_lead1 = lead(sen_chamber, 1),
    sen_chamber_lag2  = lag(sen_chamber, 2),
    HouseMajorityRep_lead1  = lead(HouseMajorityRep, 1),
    SenateMajorityRep_lead1 = lead(SenateMajorityRep, 1),
    Dem_Skew_S_lag1   = lag(Dem_Skew_S, 1),
    Dem_Skew_S_lead1  = lead(Dem_Skew_S, 1),
    d_Gen_Wind_MWh_pc       = Gen_Wind_MWh_pc - lag(Gen_Wind_MWh_pc, 1),
    d_Gen_Wind_MWh_pc_lead1 = lead(d_Gen_Wind_MWh_pc, 1),
    Gen_Wind_MWh_pc_lead1   = lead(Gen_Wind_MWh_pc, 1)
  ) %>%
  ungroup() %>%
  mutate(
    z_cap     = zscore(climate_action_plan_21),
    z_ghgtarg = zscore(w_ghg_targets_21),
    z_rps     = zscore(RPS_binding),
    z_eers    = zscore(EERS_target),
    z_edec    = zscore(w4_electric_decoupling_21),
    z_gdec    = zscore(w4_gas_decoupling_21),
    z_netm    = zscore(netmeter_yearadopted_21),
    z_pbf     = zscore(environment_publicbenefit_funds_21),

    Symbolic_Score          = zscore((z_cap + z_ghgtarg) / 2),
    Binding_Score_RPSEERS   = zscore((z_rps + z_eers) / 2),
    Utility_Incentive_Score = zscore((z_edec + z_gdec + z_netm + z_pbf) / 4),
    z_MassCult              = zscore(mass_cult_con_est),
    z_MassEcon              = zscore(mass_econ_con_est)
  ) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    Symbolic_lag1   = lag(Symbolic_Score, 1),
    Symbolic_lead1  = lead(Symbolic_Score, 1),
    d_Symbolic      = Symbolic_Score - Symbolic_lag1,
    d_Symbolic_lag1 = lag(d_Symbolic, 1),
    RPS_lag1        = lag(RPS_binding, 1),
    d_RPS           = RPS_binding - RPS_lag1
  ) %>%
  ungroup()

wald_diff <- function(mod, t1, t2) {
  b <- coef(mod); V <- vcov(mod)
  if (!(t1 %in% names(b)) || !(t2 %in% names(b))) return(c(diff = NA, se = NA, p = NA))
  d <- b[t1] - b[t2]
  se <- sqrt(V[t1, t1] + V[t2, t2] - 2 * V[t1, t2])
  df_deg <- degrees_freedom(mod, type = "t")
  p <- 2 * pt(-abs(d / se), df = df_deg)
  c(diff = as.numeric(d), se = as.numeric(se), p = as.numeric(p))
}

run_loso <- function(fml, data, term) {
  sts <- sort(unique(data$State))
  full_m <- feols(fml, data = data, vcov = ~State)
  ct0 <- coeftable(full_m)
  b0 <- ct0[term, 1]; se0 <- ct0[term, 2]; p0 <- ct0[term, 4]
  res <- lapply(sts, function(st) {
    m <- tryCatch(feols(fml, data = data %>% filter(State != st), vcov = ~State), error = function(e) NULL)
    if (is.null(m)) return(NULL)
    ct <- coeftable(m)
    if (!(term %in% rownames(ct))) return(NULL)
    tibble(dropped = st, est = ct[term, 1], se = ct[term, 2], p = ct[term, 4])
  }) %>% bind_rows()
  w_idx <- which.max(res$p)
  tibble(
    full_est = b0, full_se = se0, full_p = p0, n = nobs(full_m),
    loso_min = min(res$est), loso_max = max(res$est),
    loso_max_p = max(res$p), worst_st = res$dropped[w_idx],
    pct_p05 = round(100 * mean(res$p < 0.05), 1),
    pct_p10 = round(100 * mean(res$p < 0.10), 1),
    sign_flips = sum(sign(res$est) != sign(b0))
  )
}

# ==============================================================================
# 2D. ITEM-LEVEL IRT DISCRIMINATION vs CULTURAL/ECONOMIC LOADING
# ==============================================================================
cat("\n=== 2D. ITEM-LEVEL IRT DISCRIMINATION vs MASS CULT / MASS ECON ===\n")
df_0016 <- df %>% filter(Year >= 2000)
disc <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication/policy_index_outputs/state_climate_policy_liberalism_discrimination.RDS") %>%
  ungroup() %>% mutate(ITEM = as.character(ITEM))

item_map <- tibble(
  col = c("climate_action_plan_21", "w_ghg_targets_21", "w4_environment_state_rps_21",
          "environment_ca_car_emissions_standards_21", "w4_electric_decoupling_21",
          "w4_gas_decoupling_21", "community_solar", "environment_ghg_cap_21",
          "netmeter_yearadopted_21", "environment_publicbenefit_funds_21",
          "w_low_income_ee_21", "ghg_standards_21", "EERS_target",
          "w_environment_solar_taxcredit_21", "RPS_binding", "w_ee_21", "w_gg_rr_21",
          "pace_21", "public_building_standards", "fgd_21", "w_complete_streets_21", "w_mgpo_21"),
  ITEM = c("climate_action_plan_21", "w_ghg_targets_21", "w4_environment_state_rps_21",
           "environment_CA_car_emissions_standards_21", "w4_electric_decoupling_21",
           "w4_gas_decoupling_21", "community_solar", "environment_ghg_cap_21",
           "netmeter_yearadopted_21", "environment_publicbenefit_funds_21",
           "w_low_income_ee_21", "ghg_standards_21", "x_eers",
           "w_Environment_Solar_TaxCredit_21", "x_RPS_targets_bindingonly", "w_ee_21", "w_gg_rr_21",
           "pace_21", "public_building_standards", "fgd_21", "w_complete_streets_21", "w_mgpo_21")
) %>% left_join(disc %>% select(ITEM, irt_disc = est), by = "ITEM")

item_rows <- list()
for (i in seq_len(nrow(item_map))) {
  col_nm <- item_map$col[i]
  if (!(col_nm %in% names(df_0016))) next
  vals <- df_0016[[col_nm]]
  if (all(is.na(vals)) || sd(vals, na.rm = TRUE) == 0) next
  tmp <- df_0016 %>% mutate(y_z = zscore(.data[[col_nm]]))
  m1 <- tryCatch(feols(y_z ~ z_MassCult + z_MassEcon | State + Year, data = tmp, vcov = ~State), error = function(e) NULL)
  m2 <- tryCatch(feols(y_z ~ z_MassCult + z_MassEcon | State + CensusRegion^Year, data = tmp, vcov = ~State), error = function(e) NULL)
  m3 <- tryCatch(feols(y_z ~ z_MassCult + z_MassEcon | State[Year] + Year, data = tmp, vcov = ~State), error = function(e) NULL)
  if (is.null(m1) || is.null(m2)) next
  c1 <- coeftable(m1); c2 <- coeftable(m2); c3 <- coeftable(m3)
  item_rows[[length(item_rows)+1]] <- tibble(
    col = col_nm, irt_disc = item_map$irt_disc[i], n = nobs(m1),
    b_cult_TWFE = c1["z_MassCult", 1], p_cult_TWFE = c1["z_MassCult", 4],
    b_econ_TWFE = c1["z_MassEcon", 1], p_econ_TWFE = c1["z_MassEcon", 4],
    b_cult_RegYr = c2["z_MassCult", 1], p_cult_RegYr = c2["z_MassCult", 4],
    b_econ_RegYr = c2["z_MassEcon", 1], p_econ_RegYr = c2["z_MassEcon", 4],
    b_cult_Trend = c3["z_MassCult", 1], p_cult_Trend = c3["z_MassCult", 4],
    b_econ_Trend = c3["z_MassEcon", 1], p_econ_Trend = c3["z_MassEcon", 4]
  )
}
item_tbl <- bind_rows(item_rows) %>% arrange(desc(irt_disc))
write.csv(item_tbl, file.path(out_dir, "hunt10_f2_item_irt_vs_cult_econ.csv"), row.names = FALSE)
print(item_tbl %>% mutate(across(where(is.numeric), ~round(., 3))), n = 25)
cat(sprintf("N items = %d | Cor(irt_disc, b_cult_TWFE)=%.3f | Cor(irt_disc, b_cult_RegYr)=%.3f | Cor(irt_disc, b_cult_Trend)=%.3f | Cor(irt_disc, b_econ_RegYr)=%.3f\n",
            nrow(item_tbl),
            cor(item_tbl$irt_disc, item_tbl$b_cult_TWFE),
            cor(item_tbl$irt_disc, item_tbl$b_cult_RegYr),
            cor(item_tbl$irt_disc, item_tbl$b_cult_Trend),
            cor(item_tbl$irt_disc, item_tbl$b_econ_RegYr)))

# ==============================================================================
# 2E. SEQUENCING FORENSICS
# ==============================================================================
cat("\n=== 2E. SEQUENCING FORENSICS (Sym <-> RPS, S3 Trend + Lead Placebo + LOSO) ===\n")
f2_seq_specs <- list(
  list(name = "SymL1 -> RPS (LDV S1)",        fml = RPS_binding ~ Symbolic_lag1 + RPS_lag1 + Ideology | State + Year, term = "Symbolic_lag1"),
  list(name = "SymL1 -> RPS (LDV S2)",        fml = RPS_binding ~ Symbolic_lag1 + RPS_lag1 + Ideology | State + CensusRegion^Year, term = "Symbolic_lag1"),
  list(name = "SymL1 -> RPS (LDV S3 Trend)",  fml = RPS_binding ~ Symbolic_lag1 + RPS_lag1 + Ideology | State[Year] + Year, term = "Symbolic_lag1"),
  list(name = "SymL1 -> d_RPS (S1)",          fml = d_RPS ~ Symbolic_lag1 + Ideology | State + Year, term = "Symbolic_lag1"),
  list(name = "SymL1 -> d_RPS (S2)",          fml = d_RPS ~ Symbolic_lag1 + Ideology | State + CensusRegion^Year, term = "Symbolic_lag1"),
  list(name = "SymL1 -> d_RPS (S3 Trend)",    fml = d_RPS ~ Symbolic_lag1 + Ideology | State[Year] + Year, term = "Symbolic_lag1"),
  list(name = "LEAD1 Sym -> d_RPS (Placebo)", fml = d_RPS ~ Symbolic_lag1 + Symbolic_lead1 + Ideology | State + CensusRegion^Year, term = "Symbolic_lead1"),
  list(name = "d_SymL1 -> d_RPS (FD S2)",     fml = d_RPS ~ d_Symbolic_lag1 + Ideology | State + CensusRegion^Year, term = "d_Symbolic_lag1"),
  list(name = "RPSL1 -> Sym (LDV S2)",        fml = Symbolic_Score ~ RPS_lag1 + Symbolic_lag1 + Ideology | State + CensusRegion^Year, term = "RPS_lag1"),
  list(name = "RPSL1 -> Sym (LDV S3 Trend)",  fml = Symbolic_Score ~ RPS_lag1 + Symbolic_lag1 + Ideology | State[Year] + Year, term = "RPS_lag1"),
  list(name = "RPSL1 -> d_Sym (S2)",          fml = d_Symbolic ~ RPS_lag1 + Ideology | State + CensusRegion^Year, term = "RPS_lag1")
)
f2_seq_tbl <- bind_rows(lapply(f2_seq_specs, function(x) run_loso(x$fml, df, x$term) %>% mutate(test = x$name, .before = 1)))
write.csv(f2_seq_tbl, file.path(out_dir, "hunt10_f2_sequencing_loso.csv"), row.names = FALSE)
print(f2_seq_tbl, n = 15)

# ==============================================================================
# 3. HOUSE vs SENATE ASYMMETRY & Dem_Skew_S ANATOMY
# ==============================================================================
cat("\n=== 3A. EXACT WALD TESTS: HOUSE vs SENATE ===\n")
for (y in c("climate_irt", "Symbolic_Score", "Binding_Score_RPSEERS", "RPS_binding", "Pol_MandateCount")) {
  for (sp in c("State + Year", "State + CensusRegion^Year", "State[Year] + Year")) {
    m_med <- feols(as.formula(paste0(y, " ~ hou_chamber + sen_chamber | ", sp)), data = df, vcov = ~State)
    w_med <- wald_diff(m_med, "hou_chamber", "sen_chamber")
    m_maj <- feols(as.formula(paste0(y, " ~ HouseMajorityRep + SenateMajorityRep | ", sp)), data = df, vcov = ~State)
    w_maj <- wald_diff(m_maj, "HouseMajorityRep", "SenateMajorityRep")
    cat(sprintf("%-22s | %-25s | Med(H=%.3f, S=%.3f, diff_p=%.4f) | Maj(H=%.3f, S=%.3f, diff_p=%.4f)\n",
                y, sp, coef(m_med)["hou_chamber"], coef(m_med)["sen_chamber"], w_med["p"],
                coef(m_maj)["HouseMajorityRep"], coef(m_maj)["SenateMajorityRep"], w_maj["p"]))
  }
}

f3a_specs <- list(
  list(name = "hou_chamber -> climate_irt (S1)",   fml = climate_irt ~ hou_chamber + sen_chamber | State + Year, term = "hou_chamber"),
  list(name = "hou_chamber -> climate_irt (S2)",   fml = climate_irt ~ hou_chamber + sen_chamber | State + CensusRegion^Year, term = "hou_chamber"),
  list(name = "hou_chamber -> climate_irt (S3)",   fml = climate_irt ~ hou_chamber + sen_chamber | State[Year] + Year, term = "hou_chamber"),
  list(name = "hou_chamber + sen_lag2 (S1)",       fml = climate_irt ~ hou_chamber + sen_chamber + sen_chamber_lag2 | State + Year, term = "sen_chamber_lag2"),
  list(name = "LEAD1 hou_chamber -> irt (S1)",     fml = climate_irt ~ hou_chamber + hou_chamber_lead1 + sen_chamber | State + Year, term = "hou_chamber_lead1"),
  list(name = "HouseMajRep -> climate_irt (S1)",   fml = climate_irt ~ HouseMajorityRep + SenateMajorityRep | State + Year, term = "HouseMajorityRep"),
  list(name = "HouseMajRep -> climate_irt (S2)",   fml = climate_irt ~ HouseMajorityRep + SenateMajorityRep | State + CensusRegion^Year, term = "HouseMajorityRep"),
  list(name = "hou_chamber -> Symbolic (S2)",      fml = Symbolic_Score ~ hou_chamber + sen_chamber | State + CensusRegion^Year, term = "hou_chamber"),
  list(name = "hou_chamber -> Symbolic (S3)",      fml = Symbolic_Score ~ hou_chamber + sen_chamber | State[Year] + Year, term = "hou_chamber")
)
f3a_tbl <- bind_rows(lapply(f3a_specs, function(x) run_loso(x$fml, df, x$term) %>% mutate(test = x$name, .before = 1)))
print(f3a_tbl, n = 15)

cat("\n=== 3B. Dem_Skew_S ANATOMY & STRESS TESTS ===\n")
f3b_specs <- list(
  list(name = "Dem_Skew_S -> climate_irt (S1)",     fml = climate_irt ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State + Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S -> climate_irt (S2)",     fml = climate_irt ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State + CensusRegion^Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S -> climate_irt (S3)",     fml = climate_irt ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State[Year] + Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S -> irt (NoCtrls S1)",     fml = climate_irt ~ Dem_Skew_S | State + Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S -> irt (NoCtrls S2)",     fml = climate_irt ~ Dem_Skew_S | State + CensusRegion^Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S -> irt (+DemSD+Mass S2)", fml = climate_irt ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem + DemSD + sen_chamber_error + mass_cult_con_est + mass_econ_con_est | State + CensusRegion^Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S_lag1 -> irt (S2)",        fml = climate_irt ~ Dem_Skew_S_lag1 + sen_chamber_lag1 + sen_dem | State + CensusRegion^Year, term = "Dem_Skew_S_lag1"),
  list(name = "LEAD1 Dem_Skew_S -> irt (S2)",       fml = climate_irt ~ Dem_Skew_S + Dem_Skew_S_lead1 + sen_chamber + sen_rep + sen_dem | State + CensusRegion^Year, term = "Dem_Skew_S_lead1"),
  list(name = "Dem_Skew_S -> Pol_Mandate (S2)",     fml = Pol_MandateCount ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State + CensusRegion^Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S -> Pol_Mandate (S3)",     fml = Pol_MandateCount ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State[Year] + Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S -> Utility_Inc (S2)",     fml = Utility_Incentive_Score ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State + CensusRegion^Year, term = "Dem_Skew_S"),
  list(name = "Dem_Skew_S -> Utility_Inc (S3)",     fml = Utility_Incentive_Score ~ Dem_Skew_S + Rep_Skew_S + sen_chamber + sen_rep + sen_dem | State[Year] + Year, term = "Dem_Skew_S"),
  list(name = "sen_dem_mean ALONE -> irt (S2)",     fml = climate_irt ~ sen_dem_mean + sen_chamber + sen_rep | State + CensusRegion^Year, term = "sen_dem_mean"),
  list(name = "sen_dem MEDIAN ALONE -> irt (S2)",   fml = climate_irt ~ sen_dem + sen_chamber + sen_rep | State + CensusRegion^Year, term = "sen_dem"),
  list(name = "BOTH: sen_dem_mean -> irt (S2)",     fml = climate_irt ~ sen_dem_mean + sen_dem + sen_chamber + sen_rep | State + CensusRegion^Year, term = "sen_dem_mean"),
  list(name = "BOTH: sen_dem MEDIAN -> irt (S2)",   fml = climate_irt ~ sen_dem_mean + sen_dem + sen_chamber + sen_rep | State + CensusRegion^Year, term = "sen_dem")
)
f3b_tbl <- bind_rows(lapply(f3b_specs, function(x) run_loso(x$fml, df, x$term) %>% mutate(test = x$name, .before = 1)))
write.csv(bind_rows(f3a_tbl, f3b_tbl), file.path(out_dir, "hunt10_f3_shormccarty_loso.csv"), row.names = FALSE)
print(f3b_tbl, n = 20)

cat("\nTop 10 states by within-state SD of Dem_Skew_S:\n")
print(df %>% group_by(State) %>% summarise(sd_skew = sd(Dem_Skew_S, na.rm=T), min_s = min(Dem_Skew_S, na.rm=T), max_s = max(Dem_Skew_S, na.rm=T), d_irt = max(climate_irt, na.rm=T)-min(climate_irt, na.rm=T)) %>% arrange(desc(sd_skew)) %>% head(10))

# ==============================================================================
# 4. BAKKEN SHALE CONFOUND CHECK & NREL TRANSMISSION
# ==============================================================================
cat("\n=== 4A. LABOR REALLOCATION: BAKKEN/SHALE & NV/CA HOUSING CONFOUND CHECK ===\n")
df_no_shale <- df %>% filter(!(State %in% c("ND", "WY", "OK", "TX")))
df_no_nvca  <- df %>% filter(!(State %in% c("NV", "CA")))

f4a_specs <- list(
  list(name = "WindPC -> logCompPerJob (S2)",           data = df,          fml = log_CompPerJob ~ Gen_Wind_MWh_pc | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc"),
  list(name = "WindPC -> logCompPerJob (S3 Trend)",     data = df,          fml = log_CompPerJob ~ Gen_Wind_MWh_pc | State[Year] + Year, term = "Gen_Wind_MWh_pc"),
  list(name = "WindPC -> logComp (+OilGasCtrl S2)",     data = df,          fml = log_CompPerJob ~ Gen_Wind_MWh_pc + GDP_MiningOilGas_Share + log_GDPpc | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc"),
  list(name = "WindPC -> logComp (Drop ND/WY/OK/TX)",   data = df_no_shale, fml = log_CompPerJob ~ Gen_Wind_MWh_pc | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc"),
  list(name = "dWindPC -> HeavyCivil (S2)",             data = df,          fml = Comp_HeavyCivil_Share ~ d_Gen_Wind_MWh_pc | State + CensusRegion^Year, term = "d_Gen_Wind_MWh_pc"),
  list(name = "dWindPC -> HeavyCivil (S3 Trend)",       data = df,          fml = Comp_HeavyCivil_Share ~ d_Gen_Wind_MWh_pc | State[Year] + Year, term = "d_Gen_Wind_MWh_pc"),
  list(name = "dWindPC -> HeavyCivil (+OilGasCtrl S2)", data = df,          fml = Comp_HeavyCivil_Share ~ d_Gen_Wind_MWh_pc + GDP_MiningOilGas_Share + Comp_Mining_Share | State + CensusRegion^Year, term = "d_Gen_Wind_MWh_pc"),
  list(name = "dWindPC -> HeavyCivil (Drop Shale S2)",  data = df_no_shale, fml = Comp_HeavyCivil_Share ~ d_Gen_Wind_MWh_pc | State + CensusRegion^Year, term = "d_Gen_Wind_MWh_pc"),
  list(name = "LEAD1 dWindPC -> HeavyCivil (S2)",       data = df,          fml = Comp_HeavyCivil_Share ~ d_Gen_Wind_MWh_pc + d_Gen_Wind_MWh_pc_lead1 | State + CensusRegion^Year, term = "d_Gen_Wind_MWh_pc_lead1"),
  list(name = "WindPC -> Construction (S2)",            data = df,          fml = Comp_Construction_Share ~ Gen_Wind_MWh_pc | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc"),
  list(name = "WindPC -> Construction (+OilGas S2)",    data = df,          fml = Comp_Construction_Share ~ Gen_Wind_MWh_pc + GDP_MiningOilGas_Share + Comp_Mining_Share | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc"),
  list(name = "WindPC -> Construction (Drop Shale)",    data = df_no_shale, fml = Comp_Construction_Share ~ Gen_Wind_MWh_pc | State + CensusRegion^Year, term = "Gen_Wind_MWh_pc"),
  list(name = "dWindPC -> Construction (Drop Shale)",   data = df_no_shale, fml = Comp_Construction_Share ~ d_Gen_Wind_MWh_pc | State + CensusRegion^Year, term = "d_Gen_Wind_MWh_pc"),
  list(name = "SolarPC -> Construction (All S2)",       data = df,          fml = Comp_Construction_Share ~ Gen_Solar_MWh_pc | State + CensusRegion^Year, term = "Gen_Solar_MWh_pc"),
  list(name = "SolarPC -> Construction (Drop NV/CA)",   data = df_no_nvca,  fml = Comp_Construction_Share ~ Gen_Solar_MWh_pc | State + CensusRegion^Year, term = "Gen_Solar_MWh_pc"),
  list(name = "SolarPC -> HeavyCivil (Drop NV/CA)",     data = df_no_nvca,  fml = Comp_HeavyCivil_Share ~ Gen_Solar_MWh_pc | State + CensusRegion^Year, term = "Gen_Solar_MWh_pc")
)
f4a_tbl <- bind_rows(lapply(f4a_specs, function(x) run_loso(x$fml, x$data, x$term) %>% mutate(test = x$name, .before = 1)))
write.csv(f4a_tbl, file.path(out_dir, "hunt10_f4a_reallocation_forensics.csv"), row.names = FALSE)
print(f4a_tbl, n = 20)

cat("\n=== 4B. NREL TRANSMISSION BOTTLENECK AUDIT ===\n")
df_16 <- df %>% filter(Year == 2016, !is.na(NREL_Wind_MeanDistTrans_km)) %>%
  mutate(z_CF = zscore(NREL_Wind_MeanCF), z_Dist = zscore(NREL_Wind_MeanDistTrans_km),
         z_logDist = zscore(log(NREL_Wind_MeanDistTrans_km)), z_Cap = zscore(log(NREL_Wind_CapMW)),
         z_Pop = zscore(log(Pop_Thousands)))

m_n1 <- feols(Gen_Wind_Share ~ z_CF * z_Dist + z_Cap + z_Pop + RPS_binding + UtilityDereg, data = df_16, vcov = "hetero")
m_n2 <- feols(Gen_Wind_Share ~ z_CF * z_logDist + z_Cap + z_Pop + RPS_binding + UtilityDereg, data = df_16, vcov = "hetero")
df_hw <- df_16 %>% filter(NREL_Wind_MeanCF >= 0.38)
m_n3 <- feols(Gen_Wind_Share ~ NREL_Wind_MeanCF + log(NREL_Wind_MeanDistTrans_km) + log(NREL_Wind_CapMW) + RPS_binding, data = df_hw, vcov = "hetero")
m_n4 <- feols(Gen_Wind_MWh_pc ~ NREL_Wind_MeanCF + log(NREL_Wind_MeanDistTrans_km) + log(NREL_Wind_CapMW) + RPS_binding, data = df_hw, vcov = "hetero")

cat("All 39 states (with CapMW + Pop + RPS + Dereg):\n"); print(coeftable(m_n1))
cat("\nAll 39 states (log DistTrans):\n"); print(coeftable(m_n2))
cat("\nHigh-Wind States Only (CF >= 0.38, N =", nrow(df_hw), "):\n"); print(coeftable(m_n3)); print(coeftable(m_n4))
cat("\n=== PASS 2 PART 2 COMPLETE ===\n")
