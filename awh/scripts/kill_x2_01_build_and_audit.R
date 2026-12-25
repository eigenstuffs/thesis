#!/usr/bin/env Rscript
# ==============================================================================
# kill_x2_01_build_and_audit.R
# Hostile Reviewer 2 Kill-Tester X2:
# Build FULL 50-state (1998-2020) BEA 97-industry + master_panel_v2 dataset
# and run full forensic descriptives, BEA (D) suppression audit, outlier check
# (NE, WA, TN + Holdout A states HI, NY, OH, OR, AZ, DE, MS, NH, SC, WI + ND),
# policy timing/repeal audit, and border-pair regime breakdown BEFORE modeling.
# ==============================================================================
suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(tidyr)
})

options(scipen = 999, width = 160)

data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
out_dir   <- "awh/outputs"
cache_dir <- "awh/data_cache"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)

st_map <- data.table(GeoName = state.name, State = state.abb)
all_years <- as.character(1998:2020)

parse_bea_full <- function(path, line_codes) {
  df <- fread(path, colClasses = "character", fill = TRUE)
  df <- merge(df, st_map, by = "GeoName")
  df[, LineCode := as.integer(LineCode)]
  df <- df[LineCode %in% line_codes]
  keep_cols <- c("State", "LineCode", "Description", "Unit", intersect(all_years, names(df)))
  df <- df[, ..keep_cols]
  long <- melt(df, id.vars = c("State", "LineCode", "Description", "Unit"),
               variable.name = "Year", value.name = "raw_val", variable.factor = FALSE)
  long[, Year := as.integer(Year)]
  long[, raw_trim := trimws(raw_val)]
  long[, flag := fifelse(raw_trim %in% c("(D)", "(L)", "(NA)", "(NM)", ""), raw_trim, "OK")]
  long[, val := suppressWarnings(as.numeric(raw_trim))]
  long
}

ind_map <- data.table(
  ind_key = c(
    "AllInd", "AgForest", "Farms",
    "MiningTot", "OilGasExt", "MiningExOG", "MiningSupport",
    "Utilities", "Construction",
    "MfgTot", "MfgDurable", "MfgNondurable",
    # EITE 5 Manufacturing
    "PrimaryMetals", "Chemicals", "Paper", "PetroCoal", "NonmetMinerals",
    # Light / Tech / Other Manufacturing
    "CompElec", "Machinery", "MotorVeh", "FabMetals", "ElecEquip", "OtherTransEq", "PlasticsRubber", "Wood", "FoodBev",
    # Trade & Transport
    "Wholesale", "Retail", "TransWare",
    "AirTrans", "RailTrans", "WaterTrans", "TruckTrans", "PipelineTrans", "Warehousing",
    # Services & Knowledge Economy
    "Information", "FinanceIns", "RealEstate", "ProfSciTech", "MgmtCos", "AdminWaste",
    "Education", "HealthCare", "ArtsEnt", "AccommFood", "OtherServ",
    # Government
    "GovTot", "FedCiv", "Military", "StateLocalGov"
  ),
  gdp_line = c(
    1, 3, 4,
    6, 7, 8, 9,
    10, 11,
    12, 13, 25,
    16, 32, 29, 31, 15,
    19, 18, 21, 17, 20, 22, 33, 14, 26,
    34, 35, 36,
    37, 38, 39, 40, 42, 44,
    45, 51, 56, 60, 64, 65,
    69, 70, 76, 79, 82,
    83, 84, 85, 86
  ),
  emp_line = c(
    10, NA, 70,
    200, 201, 202, 203,
    300, 400,
    500, 510, 530,
    513, 541, 537, 539, 512,
    516, 515, 518, 514, 517, 519, 542, 511, NA,
    600, 700, 800,
    801, 802, 803, 804, 806, 811,
    900, 1000, 1100, 1200, 1300, 1400,
    1500, 1600, 1700, 1800, 1900,
    2000, 2001, 2002, 2010
  ),
  inc_line = c(
    1, NA, 81,
    200, 201, 202, 203,
    300, 400,
    500, 510, 530,
    513, 541, 537, 539, 512,
    516, 515, 518, 514, 517, 519, 542, 511, NA,
    600, 700, 800,
    801, 802, 803, 804, 806, 811,
    900, 1000, 1100, 1200, 1300, 1400,
    1500, 1600, 1700, 1800, 1900,
    2000, 2001, 2002, 2010
  )
)

gdp_lines_all <- unique(c(na.omit(ind_map$gdp_line), 49, 61, 62, 63, 67))
emp_lines_all <- unique(c(na.omit(ind_map$emp_line), 20, 40, 100, 531, 532, 906, 1402))
inc_lines_all <- unique(c(na.omit(ind_map$inc_line), 6, 100, 531, 532, 906, 1402))

bea_gdp_path  <- file.path(data_root, "repo_data/replication/outcome_data/StateGDP/SAGDP2N__ALL_AREAS_1997_2021.csv")
bea_gdp1_path <- file.path(data_root, "repo_data/replication/outcome_data/StateGDP/SAGDP1__ALL_AREAS_1997_2021.csv")
bea_emp_path  <- file.path(data_root, "repo_data/replication/outcome_data/StateEmployment/SAEMP25N__ALL_AREAS_1998_2020.csv")
bea_inc_path  <- file.path(data_root, "repo_data/replication/outcome_data/StateEmployment/SAINC6N__ALL_AREAS_1998_2021.csv")

gdp_long  <- parse_bea_full(bea_gdp_path, gdp_lines_all)
emp_long  <- parse_bea_full(bea_emp_path, emp_lines_all)
inc_long  <- parse_bea_full(bea_inc_path, inc_lines_all)
gdp1_long <- parse_bea_full(bea_gdp1_path, c(1, 3, 4, 5, 6, 7, 8))

# ------------------------------------------------------------------------------
# 1. BEA (D) / (L) / NEGATIVE SUPPRESSION AUDIT ACROSS FULL 50 STATES (1998-2020)
# ------------------------------------------------------------------------------
flag_summary <- function(dt, label) {
  s <- dt[, .(
    n_obs = .N,
    n_ok = sum(!is.na(val)),
    n_D = sum(flag == "(D)"),
    n_L = sum(flag == "(L)"),
    n_NA_other = sum(is.na(val) & !(flag %in% c("(D)", "(L)"))),
    n_neg = sum(val < 0, na.rm = TRUE),
    n_zero = sum(val == 0, na.rm = TRUE),
    states_with_D = paste(sort(unique(State[flag == "(D)"])), collapse = ","),
    min_val = suppressWarnings(min(val, na.rm = TRUE)),
    med_val = median(val, na.rm = TRUE),
    max_val = suppressWarnings(max(val, na.rm = TRUE))
  ), by = .(LineCode, Description)]
  s[, Source := label]
  s
}

fs_all <- rbindlist(list(
  flag_summary(gdp_long, "SAGDP2N_MUSD"),
  flag_summary(emp_long, "SAEMP25N_Jobs"),
  flag_summary(inc_long, "SAINC6N_kUSD"),
  flag_summary(gdp1_long, "SAGDP1")
))
fwrite(fs_all, file.path(out_dir, "kill_x2_01_bea_suppression_full50.csv"))

cat("================================================================================\n")
cat("1. BEA (D) / (L) / NEGATIVE AUDIT: FULL 50 STATES, 1998-2020 (N = 1,150)\n")
cat("================================================================================\n")
key_lines <- c(1, 6, 7, 8, 9, 10, 11, 12, 15, 16, 18, 19, 21, 26, 29, 31, 32, 34, 35, 36, 38, 45, 51, 60, 70, 83, 86,
               200, 201, 202, 203, 300, 400, 500, 512, 513, 515, 516, 518, 531, 532, 537, 539, 541, 600, 700, 800, 900, 1000, 1200, 1600, 2000, 2010)
print(fs_all[LineCode %in% key_lines & (n_D > 0 | n_L > 0 | n_neg > 0 | LineCode %in% c(10, 300, 6, 7, 9, 60, 86, 15, 16, 29, 31, 32, 512, 513, 537, 539, 541))][
  order(Source, LineCode), .(Source, LineCode, Desc = substr(Description, 1, 32), n_ok, n_D, n_L, n_neg, states_with_D = substr(states_with_D, 1, 30))
], nrows = 100)

# ------------------------------------------------------------------------------
# 2. BUILD WIDE FULL-50 PANEL (1998-2020)
# ------------------------------------------------------------------------------
make_wide <- function(long_dt, mapping_dt, line_col, prefix) {
  m <- mapping_dt[!is.na(get(line_col)), .(ind_key, LineCode = get(line_col))]
  dt <- merge(long_dt[, .(State, Year, LineCode, val)], m, by = "LineCode", allow.cartesian = TRUE)
  w <- dcast(dt, State + Year ~ ind_key, value.var = "val")
  setnames(w, setdiff(names(w), c("State", "Year")), paste0(prefix, "_", setdiff(names(w), c("State", "Year"))))
  w
}

gdp_w <- make_wide(gdp_long, ind_map, "gdp_line", "GDP")
emp_w <- make_wide(emp_long, ind_map, "emp_line", "EMP")
inc_w <- make_wide(inc_long, ind_map, "inc_line", "INC")

add_sum_line <- function(long_dt, l1, l2, colname) {
  d1 <- long_dt[LineCode == l1, .(State, Year, v1 = val)]
  d2 <- long_dt[LineCode == l2, .(State, Year, v2 = val)]
  m <- merge(d1, d2, by = c("State", "Year"), all = TRUE)
  m[, (colname) := v1 + v2]
  m[, c("State", "Year", colname), with = FALSE]
}

emp_w <- merge(emp_w, add_sum_line(emp_long, 531, 532, "EMP_FoodBev"), by = c("State", "Year"), all.x = TRUE)
inc_w <- merge(inc_w, add_sum_line(inc_long, 531, 532, "INC_FoodBev"), by = c("State", "Year"), all.x = TRUE)
emp_w <- merge(emp_w, add_sum_line(emp_long, 70, 100, "EMP_AgForest"), by = c("State", "Year"), all.x = TRUE)
inc_w <- merge(inc_w, add_sum_line(inc_long, 81, 100, "INC_AgForest"), by = c("State", "Year"), all.x = TRUE)

extra_gdp <- dcast(gdp_long[LineCode %in% c(49, 61, 62, 67)], State + Year ~ LineCode, value.var = "val")
setnames(extra_gdp, c("49", "61", "62", "67"), c("GDP_DataProc", "GDP_Legal", "GDP_CompSysDesign", "GDP_WasteMgmt"))
gdp_w <- merge(gdp_w, extra_gdp, by = c("State", "Year"), all.x = TRUE)

gdp1_w <- dcast(gdp1_long[LineCode %in% c(1, 3, 4, 5, 6, 7, 8)], State + Year ~ LineCode, value.var = "val")
setnames(gdp1_w, c("1", "3", "4", "5", "6", "7", "8"),
         c("SAGDP1_RealGDP", "SAGDP1_CurrGDP", "SAGDP1_Comp", "SAGDP1_GOS", "SAGDP1_TOPI_net", "SAGDP1_TOPI", "SAGDP1_Subsidies"))

mp <- as.data.table(readRDS(file.path(data_root, "master_panel_v2.rds")))
stopifnot(nrow(mp) == 1150L, uniqueN(mp$State) == 50L, min(mp$Year) == 1998L, max(mp$Year) == 2020L)

# Also merge EIA producer-type shares (Utility vs IPP) just like R4
eia_g <- fread(file.path(data_root, "repo_data/replication/outcome_data/EIA_annual_generation_state.csv"))
setnames(eia_g, make.names(names(eia_g)))
eia_g <- eia_g[ENERGY.SOURCE == "Total" & STATE %in% unique(mp$State) & YEAR >= 1998 & YEAR <= 2020]
eia_g[, gen := suppressWarnings(as.numeric(gsub(",", "", GENERATION..Megawatthours.)))]
eia_w <- dcast(eia_g, STATE + YEAR ~ TYPE.OF.PRODUCER, value.var = "gen", fun.aggregate = sum)
setnames(eia_w, c("STATE", "YEAR"), c("State", "Year"))
eia_w[, `:=`(
  Gen_Util_Share_EIA   = 100 * `Electric Generators, Electric Utilities` / `Total Electric Power Industry`,
  Gen_IPP_Share_EIA    = 100 * `Electric Generators, Independent Power Producers` / `Total Electric Power Industry`,
  Gen_CHPInd_Share_EIA = 100 * `Combined Heat and Power, Industrial Power` / `Total Electric Power Industry`
)]
eia_w <- eia_w[, .(State, Year, Gen_Util_Share_EIA, Gen_IPP_Share_EIA, Gen_CHPInd_Share_EIA)]

panel <- Reduce(function(x, y) merge(x, y, by = c("State", "Year"), all.x = TRUE),
                list(mp, gdp_w, emp_w, inc_w, gdp1_w, eia_w))
setorder(panel, State, Year)

# Derived variables
defl_scale <- if (median(panel$StateGDPDeflator, na.rm = TRUE) > 10) panel$StateGDPDeflator / 100 else panel$StateGDPDeflator
panel[, Deflator := defl_scale]

safe_log <- function(x) ifelse(!is.na(x) & x > 0, log(x), NA_real_)

panel[, `:=`(
  Util_GDP_MUSD          = GDP_Utilities,
  Util_GDP_Real_MUSD     = GDP_Utilities / Deflator,
  Util_Jobs              = EMP_Utilities,
  Util_Comp_MUSD         = INC_Utilities / 1000,
  Util_Comp_Real_MUSD    = (INC_Utilities / 1000) / Deflator,
  Util_GDP_pc            = (GDP_Utilities * 1e6) / (Pop_Thousands * 1000),
  Util_GDP_Real_pc       = ((GDP_Utilities / Deflator) * 1e6) / (Pop_Thousands * 1000),
  Util_Jobs_pc           = EMP_Utilities / Pop_Thousands,
  Util_Comp_per_Job      = (INC_Utilities * 1000) / EMP_Utilities,
  Util_Comp_Real_per_Job = ((INC_Utilities * 1000) / EMP_Utilities) / Deflator,
  Util_GDP_per_Job       = (GDP_Utilities * 1e6) / EMP_Utilities,
  Util_GDP_Real_per_Job  = ((GDP_Utilities * 1e6) / EMP_Utilities) / Deflator,
  Util_Labor_Share       = (INC_Utilities / 1000) / GDP_Utilities,
  Util_CapSurplus_MUSD   = GDP_Utilities - (INC_Utilities / 1000),
  Util_CapSurplus_Real_MUSD = (GDP_Utilities - (INC_Utilities / 1000)) / Deflator,
  Util_GDP_Share         = GDP_Utilities / GDP_AllInd,
  Util_Jobs_Share        = EMP_Utilities / EMP_AllInd,
  Util_Comp_Share        = INC_Utilities / INC_AllInd,
  State_Comp_per_Job     = (INC_AllInd * 1000) / EMP_AllInd,
  State_Labor_Share      = (INC_AllInd / 1000) / GDP_AllInd,
  SAGDP1_LaborShare      = SAGDP1_Comp / SAGDP1_CurrGDP,
  SAGDP1_GOSShare        = SAGDP1_GOS / SAGDP1_CurrGDP
)]

panel[, `:=`(
  Util_CapSurplus_pc          = (Util_CapSurplus_MUSD * 1e6) / (Pop_Thousands * 1000),
  Util_CapSurplus_Real_pc     = (Util_CapSurplus_Real_MUSD * 1e6) / (Pop_Thousands * 1000),
  Util_CapSurplus_per_Job     = (Util_CapSurplus_MUSD * 1e6) / EMP_Utilities,
  Util_Rel_Comp_per_Job       = Util_Comp_per_Job / State_Comp_per_Job,
  Util_Rel_Labor_Share        = Util_Labor_Share - State_Labor_Share,
  log_Util_GDP_pc             = safe_log(Util_GDP_pc),
  log_Util_GDP_Real_pc        = safe_log(Util_GDP_Real_pc),
  log_Util_Jobs_pc            = safe_log(Util_Jobs_pc),
  log_Util_Comp_per_Job       = safe_log(Util_Comp_per_Job),
  log_Util_Comp_Real_per_Job  = safe_log(Util_Comp_Real_per_Job),
  log_Util_GDP_per_Job        = safe_log(Util_GDP_per_Job),
  log_Util_GDP_Real_per_Job   = safe_log(Util_GDP_Real_per_Job),
  log_Util_Rel_Comp_per_Job   = safe_log(Util_Comp_per_Job / State_Comp_per_Job),
  log_Util_CapSurplus_pc      = safe_log((Util_CapSurplus_MUSD * 1e6) / (Pop_Thousands * 1000)),
  log_Util_CapSurplus_Real_pc = safe_log((Util_CapSurplus_Real_MUSD * 1e6) / (Pop_Thousands * 1000)),
  log_State_Comp_per_Job      = safe_log(State_Comp_per_Job),
  log_Price_Elec_Ind          = safe_log(Price_Elec_Ind),
  log_Price_Elec_Res          = safe_log(Price_Elec_Res),
  log_Price_Elec_Com          = safe_log(Price_Elec_Com),
  log_Price_Elec_All          = safe_log(Price_Elec_All),
  log_Price_Elec_All_Real     = safe_log(Price_Elec_All / Deflator),
  log_Price_Elec_Ind_Real     = safe_log(Price_Elec_Ind / Deflator),
  log_Price_Elec_Res_Real     = safe_log(Price_Elec_Res / Deflator),
  log_Price_Gas_Elec          = safe_log(Price_Gas_Elec),
  log_Price_Coal_Elec         = safe_log(Price_Coal_Elec),
  log_Price_Gas_Ind           = safe_log(Price_Gas_Ind),
  log_Price_Gas_Elec_Real     = safe_log(Price_Gas_Elec / Deflator),
  log_Price_Coal_Elec_Real    = safe_log(Price_Coal_Elec / Deflator),
  log_Gen_Total_pc            = safe_log(Gen_Total_MWh / Pop_Thousands),
  log_ElecRetailCons_pc       = safe_log(ElecRetailCons_BBtu / Pop_Thousands),
  log_Elec_Ind_pc             = safe_log(Elec_Ind_pc_MMBtu),
  log_Elec_Res_pc             = safe_log(Elec_Res_pc_MMBtu),
  log_RealGDP_pc              = safe_log(RealGDPPerCapita_2012USD)
)]

# EITE5 & Light4 strict/avail
eite_keys  <- c("PrimaryMetals", "Chemicals", "Paper", "PetroCoal", "NonmetMinerals")
light_keys <- c("CompElec", "Machinery", "FoodBev", "MotorVeh")

sum_with_count <- function(dt, prefix, keys) {
  cols <- paste0(prefix, "_", keys)
  mat <- as.matrix(dt[, ..cols])
  n_obs <- rowSums(!is.na(mat))
  s_strict <- ifelse(n_obs == length(keys), rowSums(mat, na.rm = FALSE), NA_real_)
  s_avail  <- ifelse(n_obs > 0, rowSums(mat, na.rm = TRUE), NA_real_)
  list(strict = s_strict, avail = s_avail, n_obs = n_obs)
}

for (pref in c("GDP", "EMP", "INC")) {
  e5 <- sum_with_count(panel, pref, eite_keys)
  panel[, paste0(pref, "_EITE5_strict") := e5$strict]
  panel[, paste0(pref, "_EITE5_avail")  := e5$avail]
  panel[, paste0(pref, "_EITE5_nobs")   := e5$n_obs]
  l4 <- sum_with_count(panel, pref, light_keys)
  panel[, paste0(pref, "_Light4_strict") := l4$strict]
  panel[, paste0(pref, "_Light4_avail")  := l4$avail]
  panel[, paste0(pref, "_Light4_nobs")   := l4$n_obs]
  panel[, paste0(pref, "_NonEITE_Mfg_strict") := get(paste0(pref, "_MfgTot")) - get(paste0(pref, "_EITE5_strict"))]
}

# Sector shares, real GDP pc, EMP pc, Labor Shares for all sectors
all_sector_keys <- c(
  "Utilities", "MiningTot", "OilGasExt", "MiningExOG", "MiningSupport",
  "MfgTot", "EITE5_strict", "EITE5_avail", "Light4_strict", "Light4_avail", "NonEITE_Mfg_strict",
  "PrimaryMetals", "Chemicals", "Paper", "PetroCoal", "NonmetMinerals",
  "CompElec", "Machinery", "FoodBev", "MotorVeh",
  "Construction", "AgForest", "Farms",
  "AirTrans", "RailTrans", "TruckTrans", "PipelineTrans", "TransWare",
  "Information", "FinanceIns", "RealEstate", "ProfSciTech", "MgmtCos", "AdminWaste",
  "Education", "HealthCare", "ArtsEnt", "AccommFood", "Wholesale", "Retail", "StateLocalGov", "GovTot", "FedCiv"
)

for (k in all_sector_keys) {
  gc <- paste0("GDP_", k)
  ec <- paste0("EMP_", k)
  ic <- paste0("INC_", k)
  if (gc %in% names(panel)) {
    panel[, paste0("GDPShare_", k)      := get(gc) / GDP_AllInd]
    panel[, paste0("log_GDPpc_", k)     := safe_log((get(gc) * 1e6) / (Pop_Thousands * 1000))]
    panel[, paste0("log_RealGDPpc_", k) := safe_log(((get(gc) / Deflator) * 1e6) / (Pop_Thousands * 1000))]
  }
  if (ec %in% names(panel)) {
    panel[, paste0("EMPShare_", k)  := get(ec) / EMP_AllInd]
    panel[, paste0("log_EMPpc_", k) := safe_log(get(ec) / Pop_Thousands)]
  }
  if (ic %in% names(panel) && ec %in% names(panel)) {
    panel[, paste0("CompPerJob_", k)     := (get(ic) * 1000) / get(ec)]
    panel[, paste0("log_CompPerJob_", k) := safe_log((get(ic) * 1000) / get(ec))]
  }
  if (ic %in% names(panel) && gc %in% names(panel)) {
    panel[, paste0("LaborShare_", k) := (get(ic) / 1000) / get(gc)]
  }
}

# Baseline 5 Gen-Mix Shares (1998 and 1998-2000 avg) + Baseline Fuel/Union/Price
panel[, Gen_Oil_Share := 100 * Gen_Oil_MWh / Gen_Total_MWh]
base98 <- panel[Year == 1998, .(
  Base_GasShare_98     = Gen_Gas_Share,
  Base_CoalShare_98    = Gen_Coal_Share,
  Base_HydroShare_98   = Gen_Hydro_Share,
  Base_NuclearShare_98 = Gen_Nuclear_Share,
  Base_OilShare_98     = Gen_Oil_Share,
  Base_PriceElec_98    = log_Price_Elec_All
), by = State]
base_union <- panel[Year %in% 1998:2002, .(
  Base_Union_Private = mean(Union_Private, na.rm = TRUE),
  Base_Union_Public  = mean(Union_Public, na.rm = TRUE),
  Base_Union_Total   = mean(Union_Total, na.rm = TRUE),
  Base_Union_BW      = mean(UnionRate_BW, na.rm = TRUE)
), by = State]
panel <- merge(panel, base98, by = "State", all.x = TRUE)
panel <- merge(panel, base_union, by = "State", all.x = TRUE)

# Impute missing fuel prices with year median + NA flags (as in Red-Team R4)
panel[, `:=`(
  NA_Gas_Elec  = as.integer(is.na(log_Price_Gas_Elec)),
  NA_Coal_Elec = as.integer(is.na(log_Price_Coal_Elec)),
  log_Price_Gas_Elec_imp  = ifelse(is.na(log_Price_Gas_Elec),  median(log_Price_Gas_Elec,  na.rm = TRUE), log_Price_Gas_Elec),
  log_Price_Coal_Elec_imp = ifelse(is.na(log_Price_Coal_Elec), median(log_Price_Coal_Elec, na.rm = TRUE), log_Price_Coal_Elec),
  log_Price_Gas_Elec_Real_imp  = ifelse(is.na(log_Price_Gas_Elec_Real),  median(log_Price_Gas_Elec_Real,  na.rm = TRUE), log_Price_Gas_Elec_Real),
  log_Price_Coal_Elec_Real_imp = ifelse(is.na(log_Price_Coal_Elec_Real), median(log_Price_Coal_Elec_Real, na.rm = TRUE), log_Price_Coal_Elec_Real)
), by = Year]

# Policy variables & adoption timing across FULL 1998-2020
setorder(panel, State, Year)
panel[, `:=`(
  ElecDecoup     = as.numeric(w4_electric_decoupling_21),
  ElecDecoup_any = as.numeric(w4_electric_decoupling_21 > 0),
  ElecDecoup_3   = as.numeric(w4_electric_decoupling_21 == 3),
  GasDecoup      = as.numeric(w4_gas_decoupling_21),
  pbf            = as.numeric(environment_publicbenefit_funds_21),
  EERS_bin       = ifelse(is.na(EERS_target), NA_integer_, as.integer(EERS_target > 0)),
  EERS_bin_x     = ifelse(is.na(x_eers), NA_integer_, as.integer(x_eers > 0)),
  RPS_bin        = ifelse(is.na(RPS_binding), NA_integer_, as.integer(RPS_binding > 0))
)]

panel[, `:=`(
  EERS_bin_lag1    = shift(EERS_bin, 1, type = "lag"),
  EERS_target_lag1 = shift(EERS_target, 1, type = "lag"),
  RPS_bin_lag1     = shift(RPS_bin, 1, type = "lag"),
  RPS_binding_lag1 = shift(RPS_binding, 1, type = "lag"),
  pbf_lag1         = shift(pbf, 1, type = "lag"),
  ElecDecoup_lag1  = shift(ElecDecoup, 1, type = "lag"),
  ElecDecoup_any_lag1 = shift(ElecDecoup_any, 1, type = "lag"),
  UtilityDereg_lag1 = shift(UtilityDereg, 1, type = "lag")
), by = State]

# Check exact EERS_bin vs EERS_bin_x agreement
cat("\n=== CHECK EERS_target>0 vs x_eers>0 AGREEMENT ===\n")
print(table(EERS_target_pos = panel$EERS_bin, x_eers_pos = panel$EERS_bin_x, useNA = "ifany"))

# Compute EERS & RPS adoption cohorts across 1998-2020
get_cohort_info <- function(yr, bin) {
  idx <- which(!is.na(bin) & bin == 1)
  if (length(idx) == 0) return(list(first = 0L, repeal = FALSE, repeal_yr = NA_integer_))
  fy <- min(yr[idx])
  post0 <- which(!is.na(bin) & bin == 0 & yr > fy)
  list(first = fy, repeal = length(post0) > 0, repeal_yr = if (length(post0) > 0) min(yr[post0]) else NA_integer_)
}

eers_coh <- panel[, {
  ci <- get_cohort_info(Year, EERS_bin)
  .(yr_EERS = ci$first, eers_always = (ci$first > 0 & ci$first <= 2000L),
    eers_repeal = ci$repeal, eers_repeal_yr = ci$repeal_yr)
}, by = State]

rps_coh <- panel[, {
  ci <- get_cohort_info(Year, RPS_bin)
  .(yr_RPS = ci$first, rps_always = (ci$first > 0 & ci$first <= 1998L),
    rps_repeal = ci$repeal, rps_repeal_yr = ci$repeal_yr)
}, by = State]

panel <- merge(panel, eers_coh, by = "State", all.x = TRUE)
panel <- merge(panel, rps_coh, by = "State", all.x = TRUE)
setorder(panel, State, Year)

# Save full 50-state panel cache (gitignored)
saveRDS(panel, file.path(cache_dir, "kill_x2_full50_panel.rds"))

# ------------------------------------------------------------------------------
# 3. OUTLIER AUDIT: PUBLIC POWER (NE, WA, TN) + ALL 10 HOLDOUT A STATES + EITE5
# ------------------------------------------------------------------------------
cat("\n================================================================================\n")
cat("2. UTILITY ACCOUNTS STATE-BY-STATE AUDIT (FULL 50 STATES, 1998-2020)\n")
cat("================================================================================\n")
util_st <- panel[, .(
  holdout = holdout_state[1],
  Region = CensusRegion[1],
  EverDereg = EverDeregulated[1],
  yr_EERS = yr_EERS[1],
  eers_repeal = eers_repeal[1],
  eers_repeal_yr = eers_repeal_yr[1],
  yr_RPS = yr_RPS[1],
  n_GDP = sum(!is.na(GDP_Utilities)),
  n_EMP = sum(!is.na(EMP_Utilities)),
  n_INC = sum(!is.na(INC_Utilities)),
  n_neg_CapSurp = sum(Util_CapSurplus_MUSD <= 0, na.rm = TRUE),
  mean_LS = round(mean(Util_Labor_Share, na.rm = TRUE), 3),
  min_LS  = round(min(Util_Labor_Share, na.rm = TRUE), 3),
  max_LS  = round(max(Util_Labor_Share, na.rm = TRUE), 3),
  mean_CapSurp_pc = round(mean(Util_CapSurplus_pc, na.rm = TRUE), 0),
  mean_Comp_Job   = round(mean(Util_Comp_per_Job, na.rm = TRUE), 0),
  mean_Jobs_pc    = round(mean(Util_Jobs_pc, na.rm = TRUE), 2),
  mean_Union_Priv = round(mean(Union_Private, na.rm = TRUE), 1)
), by = State][order(-mean_LS)]

fwrite(util_st, file.path(out_dir, "kill_x2_01_state_utility_audit.csv"))
print(util_st, nrows = 55)

cat("\n=== EXTREME UTILITY OBSERVATIONS (LS > 0.65 OR LS < 0.12 OR CapSurplus <= 0 OR Missing) ===\n")
print(panel[Util_Labor_Share > 0.65 | Util_Labor_Share < 0.12 | Util_CapSurplus_MUSD <= 0 | is.na(Util_Labor_Share),
            .(State, Year, holdout = holdout_state, EverDereg = EverDeregulated,
              Util_GDP = GDP_Utilities, Util_Comp = round(Util_Comp_MUSD, 1),
              Util_CapSurp = round(Util_CapSurplus_MUSD, 1),
              Util_LS = round(Util_Labor_Share, 3), Util_Jobs = EMP_Utilities)], nrows = 60)

cat("\n=== HOLDOUT A (10 STATES) DETAILED SUMMARY ===\n")
print(util_st[holdout == TRUE][order(EverDereg, State)])

cat("\n=== EERS ADOPTERS & REPEALERS BY REGIME & HOLDOUT ===\n")
print(util_st[yr_EERS > 0][order(EverDereg, holdout, yr_EERS),
                           .(State, holdout, Region, EverDereg, yr_EERS, eers_repeal, eers_repeal_yr, mean_LS, mean_CapSurp_pc)], nrows = 40)

# ------------------------------------------------------------------------------
# 4. EITE5 STRICT MISSINGNESS & ND OUTLIER AUDIT (FULL 50 STATES, 1998-2020)
# ------------------------------------------------------------------------------
cat("\n================================================================================\n")
cat("3. EITE5 STRICT COVERAGE & OUTLIER AUDIT (FULL 50 STATES, 1998-2020)\n")
cat("================================================================================\n")
eite_st <- panel[, .(
  holdout = holdout_state[1],
  n_GDP_EITE5_strict = sum(!is.na(GDP_EITE5_strict)),
  n_EMP_EITE5_strict = sum(!is.na(EMP_EITE5_strict)),
  n_GDP_EITE5_avail  = sum(!is.na(GDP_EITE5_avail)),
  miss_GDP_sub = paste(c(
    if (any(is.na(GDP_PrimaryMetals))) "PM",
    if (any(is.na(GDP_Chemicals))) "Ch",
    if (any(is.na(GDP_Paper))) "Pa",
    if (any(is.na(GDP_PetroCoal))) "PC",
    if (any(is.na(GDP_NonmetMinerals))) "NM"
  ), collapse = ","),
  miss_EMP_sub = paste(c(
    if (any(is.na(EMP_PrimaryMetals))) "PM",
    if (any(is.na(EMP_Chemicals))) "Ch",
    if (any(is.na(EMP_Paper))) "Pa",
    if (any(is.na(EMP_PetroCoal))) "PC",
    if (any(is.na(EMP_NonmetMinerals))) "NM"
  ), collapse = ","),
  mean_GDPpc_EITE5 = round(mean(((GDP_EITE5_strict / Deflator) * 1e6) / (Pop_Thousands * 1000), na.rm = TRUE), 0),
  sd_log_GDPpc_EITE5 = round(sd(log_RealGDPpc_EITE5_strict, na.rm = TRUE), 3),
  sd_log_EMPpc_EITE5 = round(sd(log_EMPpc_EITE5_strict, na.rm = TRUE), 3)
), by = State][order(n_GDP_EITE5_strict, n_EMP_EITE5_strict, -sd_log_GDPpc_EITE5)]

fwrite(eite_st, file.path(out_dir, "kill_x2_01_eite5_audit.csv"))
print(eite_st[n_GDP_EITE5_strict < 23 | n_EMP_EITE5_strict < 23 | sd_log_GDPpc_EITE5 > 0.25 | State %in% c("ND", "HI", "AK", "DE", "WY")], nrows = 55)
cat("Total states with ANY non-NA log_RealGDPpc_EITE5_strict:", sum(eite_st$n_GDP_EITE5_strict > 0),
    "| Full 23 yrs:", sum(eite_st$n_GDP_EITE5_strict == 23), "\n")
cat("Total states with ANY non-NA log_EMPpc_EITE5_strict:", sum(eite_st$n_EMP_EITE5_strict > 0),
    "| Full 23 yrs:", sum(eite_st$n_EMP_EITE5_strict == 23), "\n")

# ------------------------------------------------------------------------------
# 5. BORDER PAIRS (107 PAIRS) REGIME & HOLDOUT A BREAKDOWN + PARTISAN SWITCHES
# ------------------------------------------------------------------------------
cat("\n================================================================================\n")
cat("4. BORDER PAIRS (107) & PARTISAN SWITCHES AUDIT\n")
cat("================================================================================\n")
borders <- fread(file.path(data_root, "state_borders.csv"))
st_meta <- unique(panel[, .(State, CensusRegion, EverDeregulated, holdout_state, yr_EERS, eers_always)])
b_m <- merge(borders, st_meta, by.x = "State1", by.y = "State")
setnames(b_m, c("CensusRegion", "EverDeregulated", "holdout_state", "yr_EERS", "eers_always"),
         c("Reg1", "Dereg1", "HA1", "EERS1", "Always1"))
b_m <- merge(b_m, st_meta, by.x = "State2", by.y = "State")
setnames(b_m, c("CensusRegion", "EverDeregulated", "holdout_state", "yr_EERS", "eers_always"),
         c("Reg2", "Dereg2", "HA2", "EERS2", "Always2"))
b_m[, `:=`(
  pair_regime = fifelse(Dereg1 == 0 & Dereg2 == 0, "Both_Regulated",
                fifelse(Dereg1 == 1 & Dereg2 == 1, "Both_Deregulated", "Cross_Regime")),
  pair_split = fifelse(!HA1 & !HA2, "Disc_Only_72",
               fifelse(HA1 & HA2, "Both_HA", "Cross_HA")),
  touches_HA = (HA1 | HA2),
  has_EERS_diff = (EERS1 != EERS2)
)]

cat("107 Border Pairs by Regime x Holdout A:\n")
print(b_m[, .N, by = .(pair_regime, touches_HA)][order(pair_regime, touches_HA)])
cat("107 Border Pairs total by Regime:\n")
print(b_m[, .(N_pairs = .N, N_EERS_diff = sum(has_EERS_diff)), by = pair_regime])
cat("Holdout A touching pairs (35) by Regime:\n")
print(b_m[touches_HA == TRUE, .(N_pairs = .N, N_EERS_diff = sum(has_EERS_diff)), by = pair_regime])

# Check UnifiedDem switches across Discovery 40 (98-16), Holdout A (98-20), Holdout B (17-20), Full 49
setorder(panel, State, Year)
panel[, d_UDem := UnifiedDem - shift(UnifiedDem, 1), by = State]
cat("\n=== UnifiedDem SWITCHES BY SPLIT ===\n")
cat("Discovery 40 (98-16, excl NE=39): Flip-IN =", sum(panel[!holdout_state & Year <= 2016 & d_UDem == 1, .N]),
    "Flip-OUT =", sum(panel[!holdout_state & Year <= 2016 & d_UDem == -1, .N]), "\n")
cat("Holdout A 10st (98-20):           Flip-IN =", sum(panel[holdout_state & d_UDem == 1, .N]),
    "Flip-OUT =", sum(panel[holdout_state & d_UDem == -1, .N]), "\n")
cat("Holdout B (17-20, all 49):        Flip-IN =", sum(panel[Year >= 2017 & d_UDem == 1, .N]),
    "Flip-OUT =", sum(panel[Year >= 2017 & d_UDem == -1, .N]), "\n")
cat("Full 49 (98-20):                  Flip-IN =", sum(panel[d_UDem == 1, .N]),
    "Flip-OUT =", sum(panel[d_UDem == -1, .N]), "\n")

cat("\nHoldout A UnifiedDem states & years:\n")
print(panel[holdout_state == TRUE, .(
  n_UDem = sum(UnifiedDem == 1, na.rm = TRUE),
  n_URep = sum(UnifiedRep == 1, na.rm = TRUE),
  n_Split = sum(SplitLegislature == 1, na.rm = TRUE),
  flips_in = sum(d_UDem == 1, na.rm = TRUE),
  flips_out = sum(d_UDem == -1, na.rm = TRUE)
), by = State])

cat("\n=== EXTRACTIVE BOOM CHECK IN HOLDOUT A (OH UTICA SHALE + NY/OR/WI/AZ) ===\n")
print(panel[holdout_state == TRUE, .(
  min_Mining = round(min(GDPShare_MiningTot, na.rm=TRUE)*100, 2),
  max_Mining = round(max(GDPShare_MiningTot, na.rm=TRUE)*100, 2),
  sd_Mining  = round(sd(GDPShare_MiningTot, na.rm=TRUE)*100, 3),
  min_OG     = round(min(GDPShare_OilGasExt, na.rm=TRUE)*100, 2),
  max_OG     = round(max(GDPShare_OilGasExt, na.rm=TRUE)*100, 2),
  sd_Prof    = round(sd(GDPShare_ProfSciTech, na.rm=TRUE)*100, 3),
  d_irt_98_20 = round(climate_irt[Year==2020] - climate_irt[Year==1998], 2),
  d_mand_98_20 = Pol_MandateCount[Year==2020] - Pol_MandateCount[Year==1998]
), by = State])

cat("\nDONE: kill_x2_01_build_and_audit.R completed cleanly.\n")
