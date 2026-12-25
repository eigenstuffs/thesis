#!/usr/bin/env Rscript
# AWH Wave 2 - Build Extended Master Panel v2 with ALL Untouched Data Sources
# Preserves the exact locked holdout split (awh/logs/holdout_split.csv).

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
  library(readxl)
  library(sf)
  library(usmapdata)
})

options(scipen = 999)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
cache_dir <- file.path(repo_root, "awh/data_cache")
raw_dir   <- file.path(cache_dir, "repo_data")

panel <- readRDS(file.path(cache_dir, "master_panel.rds"))
state_map <- tibble(StateName = state.name, State = state.abb)

# ==============================================================================
# 1. UNTOUCHED: raw_prices.csv (Sectoral Prices + Weather CDD/HDD 1970-2020!)
# ==============================================================================
pr_raw <- read.csv(file.path(raw_dir, "extra_history/raw_prices.csv"), stringsAsFactors = FALSE)
pr_msns <- c("ESRCD", "ESCCD", "ESICD", "ESTCD",
             "NGRCD", "NGCCD", "NGICD", "NGEID",
             "CLEID", "MGACD", "TERCD", "TEICD", "TEACD",
             "ZWCDP", "ZWHDP")

pr_long <- pr_raw %>%
  filter(State %in% state.abb, MSN %in% pr_msns) %>%
  select(State, MSN, starts_with("X")) %>%
  pivot_longer(starts_with("X"), names_to = "Year", values_to = "val") %>%
  mutate(Year = as.integer(sub("^X", "", Year)), val = suppressWarnings(as.numeric(val)))

# Pre-sample 1970-1997 climatology for exogenous weather shocks!
clim_70_97 <- pr_long %>%
  filter(MSN %in% c("ZWCDP", "ZWHDP"), Year >= 1970, Year <= 1997) %>%
  group_by(State, MSN) %>%
  summarise(clim_mean = mean(val, na.rm = TRUE), clim_sd = sd(val, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = MSN, values_from = c(clim_mean, clim_sd))

pr_wide <- pr_long %>%
  filter(Year >= 1998, Year <= 2020) %>%
  pivot_wider(names_from = MSN, values_from = val) %>%
  left_join(clim_70_97, by = "State") %>%
  transmute(
    State, Year,
    Price_Elec_Res = ESRCD,
    Price_Elec_Com = ESCCD,
    Price_Elec_Ind = ESICD,
    Price_Elec_All = ESTCD,
    Elec_ResInd_Ratio = ESRCD / ESICD,
    log_Elec_ResInd_Ratio = log(ESRCD) - log(ESICD),
    Price_Gas_Res = NGRCD,
    Price_Gas_Com = NGCCD,
    Price_Gas_Ind = NGICD,
    Price_Gas_Elec = NGEID,
    Price_Coal_Elec = CLEID,
    Gas_Coal_PriceRatio = ifelse(!is.na(CLEID) & CLEID > 0, NGEID / CLEID, NA_real_),
    Gas_ResInd_Ratio = NGRCD / NGICD,
    log_Gas_ResInd_Ratio = log(NGRCD) - log(NGICD),
    Price_MotorGas = MGACD,
    Price_Energy_Res = TERCD,
    Price_Energy_Ind = TEICD,
    Price_Energy_Trans = TEACD,
    CDD = ZWCDP,
    HDD = ZWHDP,
    CDD_anom = ZWCDP - clim_mean_ZWCDP,
    HDD_anom = ZWHDP - clim_mean_ZWHDP,
    CDD_z = ifelse(clim_sd_ZWCDP > 0, (ZWCDP - clim_mean_ZWCDP) / clim_sd_ZWCDP, NA_real_),
    HDD_z = ifelse(clim_sd_ZWHDP > 0, (ZWHDP - clim_mean_ZWHDP) / clim_sd_ZWHDP, NA_real_)
  ) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    CDD_z_lag1 = lag(CDD_z, 1),
    HDD_z_lag1 = lag(HDD_z, 1),
    CDD_z_3yr  = zoo::rollmean(CDD_z, k = 3, fill = NA, align = "right"),
    HDD_z_3yr  = zoo::rollmean(HDD_z, k = 3, fill = NA, align = "right")
  ) %>%
  ungroup()

# ==============================================================================
# 2. UNTOUCHED: EIA_annual_totalconsumption_state.csv (Rooftop vs Utility Solar,
#    Direct Interstate Electricity Flow ELISB, Sectoral Elec/Gas/Transport!)
# ==============================================================================
cons_raw <- read_csv(file.path(raw_dir, "replication/outcome_data/EIA_annual_totalconsumption_state.csv"), show_col_types = FALSE)
cons_msns <- c("SORCB", "SOCCB", "SOICB", "SOEGB", "SOTCB",
               "ELISB", "TEEIB",
               "ESRCB", "ESCCB", "ESICB", "ESACB",
               "NGRCB", "NGCCB", "NGICB", "NGEIB",
               "MGACB", "DFACB", "EMACB", "BDACB", "BFTCB",
               "TEACB", "TEAPB", "TERCB", "TERPB", "TECCB", "TECPB", "TEICB", "TEIPB",
               "CLEIB", "CLICB", "NUETB", "HYEGB", "WYEGB")

cons_wide <- cons_raw %>%
  filter(State %in% state.abb, MSN %in% cons_msns) %>%
  select(State, MSN, `1998`:`2020`) %>%
  mutate(across(`1998`:`2020`, as.numeric)) %>%
  pivot_longer(`1998`:`2020`, names_to = "Year", values_to = "val") %>%
  mutate(Year = as.integer(Year)) %>%
  pivot_wider(names_from = MSN, values_from = val) %>%
  transmute(
    State, Year,
    Solar_Res_BBtu = replace_na(SORCB, 0),
    Solar_Com_BBtu = replace_na(SOCCB, 0),
    Solar_Ind_BBtu = replace_na(SOICB, 0),
    Solar_Util_BBtu = replace_na(SOEGB, 0),
    Solar_Total_BBtu = replace_na(SOTCB, 0),
    Solar_Dist_BBtu = Solar_Res_BBtu + Solar_Com_BBtu + Solar_Ind_BBtu,
    NetElecFlow_ELISB_BBtu = ELISB,
    ElecSector_TotalInput_BBtu = TEEIB,
    NetElecImport_Share_ELISB = ifelse(!is.na(TEEIB) & TEEIB > 0, ELISB / (TEEIB + pmax(ELISB, 0)), NA_real_),
    Elec_Res_BBtu = ESRCB,
    Elec_Com_BBtu = ESCCB,
    Elec_Ind_BBtu = ESICB,
    Elec_Trans_BBtu = replace_na(ESACB, 0),
    Gas_Res_BBtu = NGRCB,
    Gas_Com_BBtu = NGCCB,
    Gas_Ind_BBtu = NGICB,
    Gas_Elec_BBtu = NGEIB,
    MotorGas_Trans_BBtu = MGACB,
    Diesel_Trans_BBtu = DFACB,
    Ethanol_Trans_BBtu = replace_na(EMACB, 0),
    Biodiesel_Trans_BBtu = replace_na(BDACB, 0),
    Biofuels_Total_BBtu = replace_na(BFTCB, 0),
    Trans_Total_BBtu = TEACB,
    Trans_pc_MMBtu = TEAPB,
    Res_Total_BBtu = TERCB,
    Res_pc_MMBtu = TERPB,
    Com_Total_BBtu = TECCB,
    Com_pc_MMBtu = TECPB,
    Ind_Total_BBtu = TEICB,
    Ind_pc_MMBtu = TEIPB,
    Coal_Elec_BBtu = replace_na(CLEIB, 0),
    Coal_Ind_BBtu = replace_na(CLICB, 0),
    Nuclear_Cons_BBtu = replace_na(NUETB, 0)
  )

# ==============================================================================
# 3. UNTOUCHED: EIA_StateEnergyProduction.xlsx (Ethanol, Biofuels, Biodiesel, Wood)
# ==============================================================================
prod_bio <- read_excel(file.path(raw_dir, "replication/outcome_data/EIA_StateEnergyProduction.xlsx"), sheet = 1) %>%
  filter(StateCode %in% state.abb, MSN %in% c("ENPRP", "BFPRP", "BDPRP", "WDPRB")) %>%
  select(State = StateCode, MSN, `1998`:`2020`) %>%
  pivot_longer(`1998`:`2020`, names_to = "Year", values_to = "val") %>%
  mutate(Year = as.integer(Year), val = as.numeric(val)) %>%
  pivot_wider(names_from = MSN, values_from = val, values_fill = 0) %>%
  transmute(
    State, Year,
    Prod_Ethanol_kbbl = ENPRP,
    Prod_Biofuels_BBtu = BFPRP,
    Prod_Biodiesel_kbbl = BDPRP,
    Prod_Wood_BBtu = WDPRB
  )

# ==============================================================================
# 4. UNTOUCHED: EIA Fuel-Specific Electric CO2/SO2/NOx (Coal vs Gas vs Oil)
# ==============================================================================
em_fuel <- read_csv(file.path(raw_dir, "replication/outcome_data/EIA_emission_annual_1990-2020.csv"), show_col_types = FALSE) %>%
  filter(`Producer Type` == "Total Electric Power Industry",
         `Energy Source` %in% c("Coal", "Natural Gas", "Petroleum"),
         Year >= 1998, Year <= 2020, State %in% state.abb) %>%
  transmute(
    State, Year = as.integer(Year),
    Source = recode(`Energy Source`, "Coal" = "Coal", "Natural Gas" = "Gas", "Petroleum" = "Oil"),
    CO2 = `CO2\n(Metric Tons)`,
    SO2 = `SO2\n(Metric Tons)`,
    NOx = `NOx\n(Metric Tons)`
  ) %>%
  pivot_wider(names_from = Source, values_from = c(CO2, SO2, NOx), values_fill = 0) %>%
  rename_with(~paste0("Elec_", .x, "_mt"), -c(State, Year))

# ==============================================================================
# 5. UNTOUCHED: BEA SAINC6N (Employee Compensation by Industry, 1998-2020)
# ==============================================================================
read_sainc6n_state <- function(st) {
  f <- file.path(raw_dir, sprintf("replication/outcome_data/StateEmployment/SAINC6N_%s_1998_2021.csv", st))
  if (!file.exists(f)) return(NULL)
  suppressWarnings(read_csv(f, show_col_types = FALSE)) %>%
    filter(LineCode %in% c(1, 9, 200, 201, 202, 300, 400, 402, 500, 2000)) %>%
    select(LineCode, `1998`:`2020`) %>%
    mutate(across(-LineCode, as.character)) %>%
    pivot_longer(-LineCode, names_to = "Year", values_to = "val") %>%
    mutate(State = st, Year = as.integer(Year), val = suppressWarnings(as.numeric(val))) %>%
    pivot_wider(names_from = LineCode, values_from = val, names_prefix = "COMP_L")
}
sainc6n <- bind_rows(lapply(state.abb, read_sainc6n_state)) %>%
  transmute(
    State, Year,
    Comp_Total_kUSD = COMP_L1,
    Comp_PerJob_USD = COMP_L9,
    Comp_Mining_Share = 100 * COMP_L200 / COMP_L1,
    Comp_OilGas_Share = 100 * COMP_L201 / COMP_L1,
    Comp_CoalExOG_Share = 100 * COMP_L202 / COMP_L1,
    Comp_Utilities_Share = 100 * COMP_L300 / COMP_L1,
    Comp_Construction_Share = 100 * COMP_L400 / COMP_L1,
    Comp_HeavyCivil_Share = 100 * COMP_L402 / COMP_L1,
    Comp_Manufacturing_Share = 100 * COMP_L500 / COMP_L1,
    Comp_Gov_Share = 100 * COMP_L2000 / COMP_L1
  )

# ==============================================================================
# 6. UNTOUCHED: data/raw_union.csv (Sectoral Union Density: Public vs Private vs Mfg vs Constr)
# ==============================================================================
un_raw <- read.csv(file.path(raw_dir, "data/raw_union.csv"), skip = 2, stringsAsFactors = FALSE) %>%
  mutate(
    Year = suppressWarnings(as.integer(Year)),
    MemRate = suppressWarnings(as.numeric(gsub("%", "", Membership.Rate)))
  ) %>%
  filter(!is.na(Year), Year >= 1998, Year <= 2020) %>%
  left_join(state_map, by = c("State" = "StateName")) %>%
  filter(!is.na(State.y)) %>%
  transmute(
    State = State.y, Year,
    Sector = recode(trimws(Sector),
                    "Total" = "Total", "Private" = "Private", "Public" = "Public",
                    "Priv. Construction" = "Construction", "Priv. Manufacturing" = "Manufacturing"),
    MemRate
  ) %>%
  filter(Sector %in% c("Total", "Private", "Public", "Construction", "Manufacturing")) %>%
  pivot_wider(names_from = Sector, values_from = MemRate, names_prefix = "Union_") %>%
  mutate(Union_PubMinusPriv = Union_Public - Union_Private)

# ==============================================================================
# 7. UNTOUCHED: Shor-McCarty Extra Structure (Skewness, Chamber-specific, Clean Pol)
# ==============================================================================
sm_extra <- read_dta(file.path(raw_dir, "data/raw_shormccarty.dta")) %>%
  rename(State = st, Year = year) %>%
  mutate(
    Year = as.integer(Year),
    Rep_Skew_H = hou_rep_mean - hou_rep,
    Dem_Skew_H = hou_dem_mean - hou_dem,
    Rep_Skew_S = sen_rep_mean - sen_rep,
    Dem_Skew_S = sen_dem_mean - sen_dem,
    # Clean Polarization that avoids Hawaii 2017-2018 single-chamber drop artifact:
    # Require both chambers when state is bicameral (or track House-only h_diffs cleanly)
    Polarization_BothChambersOnly = ifelse(!is.na(h_diffs) & !is.na(s_diffs), (h_diffs + s_diffs) / 2, NA_real_)
  ) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    h_diffs_lag1 = lag(h_diffs, 1),
    s_diffs_lag1 = lag(s_diffs, 1),
    hou_chamber_lag1 = lag(hou_chamber, 1),
    sen_chamber_lag1 = lag(sen_chamber, 1),
    Rep_Skew_H_lag1 = lag(Rep_Skew_H, 1),
    Dem_Skew_H_lag1 = lag(Dem_Skew_H, 1),
    Polarization_BothOnly_lag1 = lag(Polarization_BothChambersOnly, 1)
  ) %>%
  ungroup() %>%
  filter(Year >= 1998, Year <= 2020) %>%
  select(State, Year, hou_dem_mean, hou_rep_mean, sen_dem_mean, sen_rep_mean,
         hou_chamber_error, sen_chamber_error,
         Rep_Skew_H, Dem_Skew_H, Rep_Skew_S, Dem_Skew_S,
         Polarization_BothChambersOnly, Polarization_BothOnly_lag1,
         h_diffs_lag1, s_diffs_lag1, hou_chamber_lag1, sen_chamber_lag1,
         Rep_Skew_H_lag1, Dem_Skew_H_lag1)

# ==============================================================================
# 8. UNTOUCHED: Tausanovitch & Warshaw + NREL Distance to Transmission
# ==============================================================================
tw <- read.csv(file.path(raw_dir, "replication/validation_data/tw_states_ideology.csv")) %>%
  filter(abb %in% state.abb) %>%
  select(State = abb, TW_MRP_Ideology = mrp_estimate)

us_states_sf <- usmapdata::us_map("states") %>%
  filter(!abbr %in% c("AK", "HI", "DC")) %>%
  st_transform(4326) %>%
  st_make_valid()

pv_pts <- read_csv(file.path(raw_dir, "data/pv_reference_2020.csv"), show_col_types = FALSE) %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326)
pv_tx <- st_join(pv_pts, us_states_sf %>% select(State = abbr), join = st_within) %>%
  st_drop_geometry() %>%
  filter(!is.na(State)) %>%
  group_by(State) %>%
  summarise(
    NREL_Solar_MeanDistTrans_km = mean(distance_to_transmission_km, na.rm = TRUE),
    NREL_Solar_P10DistTrans_km  = quantile(distance_to_transmission_km, 0.10, na.rm = TRUE),
    .groups = "drop"
  )

wind_pts <- read_csv(file.path(raw_dir, "data/Reference_Access_Siting_Regime_ATB_Mid_Turbine.csv"), show_col_types = FALSE) %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326)
wind_tx <- st_join(wind_pts, us_states_sf %>% select(State = abbr), join = st_within) %>%
  st_drop_geometry() %>%
  filter(!is.na(State)) %>%
  group_by(State) %>%
  summarise(
    NREL_Wind_MeanDistTrans_km = mean(distance_to_transmission_km, na.rm = TRUE),
    NREL_Wind_P10DistTrans_km  = quantile(distance_to_transmission_km, 0.10, na.rm = TRUE),
    .groups = "drop"
  )

# ==============================================================================
# 9. CONTIGUOUS BORDER-STATE PAIRS (from sf::st_touches on 48 contiguous states!)
# ==============================================================================
adj_mat <- st_touches(us_states_sf, sparse = FALSE)
st_names <- us_states_sf$abbr
border_pairs <- tibble()
for (i in seq_len(nrow(adj_mat) - 1)) {
  for (j in (i + 1):ncol(adj_mat)) {
    if (adj_mat[i, j]) {
      pair_st <- sort(c(st_names[i], st_names[j]))
      border_pairs <- bind_rows(border_pairs, tibble(
        PairID = paste(pair_st[1], pair_st[2], sep = "-"),
        State1 = pair_st[1],
        State2 = pair_st[2]
      ))
    }
  }
}
border_pairs <- border_pairs %>% distinct() %>% arrange(PairID)
write.csv(border_pairs, file.path(cache_dir, "state_borders.csv"), row.names = FALSE)
write.csv(border_pairs, file.path(repo_root, "awh/outputs/04_state_border_pairs.csv"), row.names = FALSE)

# ==============================================================================
# 10. MERGE ALL INTO master_panel_v2.rds & Compute Per-Capita / Share Derivatives
# ==============================================================================
panel_v2 <- panel %>%
  left_join(pr_wide, by = c("State", "Year")) %>%
  left_join(cons_wide, by = c("State", "Year")) %>%
  left_join(prod_bio, by = c("State", "Year")) %>%
  left_join(em_fuel, by = c("State", "Year")) %>%
  left_join(sainc6n, by = c("State", "Year")) %>%
  left_join(un_raw, by = c("State", "Year")) %>%
  left_join(sm_extra, by = c("State", "Year")) %>%
  left_join(tw, by = "State") %>%
  left_join(pv_tx, by = "State") %>%
  left_join(wind_tx, by = "State") %>%
  mutate(
    Solar_Res_pc_MMBtu  = Solar_Res_BBtu / Pop_Thousands,
    Solar_Dist_pc_MMBtu = Solar_Dist_BBtu / Pop_Thousands,
    Solar_Util_pc_MMBtu = Solar_Util_BBtu / Pop_Thousands,
    Solar_Dist_ShareOfSolar = ifelse(Solar_Total_BBtu > 0, 100 * Solar_Dist_BBtu / Solar_Total_BBtu, NA_real_),
    MotorGas_pc_MMBtu   = MotorGas_Trans_BBtu / Pop_Thousands,
    Diesel_pc_MMBtu     = Diesel_Trans_BBtu / Pop_Thousands,
    Ethanol_Share_MotorFuel = 100 * Ethanol_Trans_BBtu / (MotorGas_Trans_BBtu + Ethanol_Trans_BBtu),
    Elec_Res_pc_MMBtu   = Elec_Res_BBtu / Pop_Thousands,
    Elec_Ind_pc_MMBtu   = Elec_Ind_BBtu / Pop_Thousands,
    Gas_Res_pc_MMBtu    = Gas_Res_BBtu / Pop_Thousands,
    Gas_Ind_pc_MMBtu    = Gas_Ind_BBtu / Pop_Thousands,
    Prod_Ethanol_pc     = Prod_Ethanol_kbbl / Pop_Thousands,
    Elec_CO2_Coal_pc    = Elec_CO2_Coal_mt / (Pop_Thousands * 1e3),
    Elec_CO2_Gas_pc     = Elec_CO2_Gas_mt / (Pop_Thousands * 1e3)
  )

saveRDS(panel_v2, file.path(cache_dir, "master_panel_v2.rds"))
write.csv(panel_v2, file.path(cache_dir, "master_panel_v2.csv"), row.names = FALSE)

cat("SUCCESS: Extended master_panel_v2 built!\n")
cat("Dimensions:", nrow(panel_v2), "rows x", ncol(panel_v2), "cols\n")
cat("Contiguous state-border pairs:", nrow(border_pairs), "\n")
cat("Quick NA check on key new vars (Full 1150):\n")
new_vars <- c("Price_Elec_Res", "Price_Elec_Ind", "log_Elec_ResInd_Ratio", "Gas_Coal_PriceRatio",
              "CDD_z", "HDD_z", "Solar_Res_BBtu", "Solar_Util_BBtu", "NetElecFlow_ELISB_BBtu",
              "MotorGas_pc_MMBtu", "Ethanol_Share_MotorFuel", "Prod_Ethanol_pc",
              "Comp_OilGas_Share", "Comp_CoalExOG_Share", "Comp_HeavyCivil_Share",
              "Union_Public", "Union_Private", "Union_Construction", "Union_Manufacturing",
              "Rep_Skew_H", "Dem_Skew_H", "NREL_Wind_MeanDistTrans_km")
print(sapply(panel_v2[new_vars], function(x) c(n_ok = sum(!is.na(x)), mean = round(mean(x, na.rm=T), 3), sd = round(sd(x, na.rm=T), 3))))
