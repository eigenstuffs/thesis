# hunt13_01_build_and_descriptives.R
# STRICT DISCOVERY LOCK: 40 Discovery states, Year <= 2016 ONLY!
suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(tidyr)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
dir.create(file.path(base_dir, "awh/outputs"), showWarnings = FALSE, recursive = TRUE)

holdout <- fread(file.path(base_dir, "awh/logs/holdout_split.csv"))
disc_states <- sort(holdout[holdout_state == FALSE, State])
stopifnot(length(disc_states) == 40)

st_map <- data.table(GeoName = state.name, State = state.abb)
disc_years <- as.character(1998:2016)

# Helper to parse BEA wide CSV into long numeric + raw flag table (DISCOVERY ONLY)
parse_bea <- function(path, line_codes, prefix) {
  df <- fread(path, colClasses = "character", fill = TRUE)
  df <- merge(df, st_map, by = "GeoName")
  df <- df[State %in% disc_states]
  df[, LineCode := as.integer(LineCode)]
  df <- df[LineCode %in% line_codes]
  
  keep_cols <- c("State", "LineCode", "Description", "Unit", intersect(disc_years, names(df)))
  df <- df[, ..keep_cols]
  
  long <- melt(df, id.vars = c("State", "LineCode", "Description", "Unit"),
               variable.name = "Year", value.name = "raw_val", variable.factor = FALSE)
  long[, Year := as.integer(Year)]
  long[, raw_trim := trimws(raw_val)]
  long[, flag := fifelse(raw_trim %in% c("(D)", "(L)", "(NA)", "(NM)", ""), raw_trim, "OK")]
  long[, val := suppressWarnings(as.numeric(raw_trim))]
  # Check if any "(L)" (less than 10 jobs or $50k) exists
  long
}

# 1. Define target industries across GDP (SAGDP2N), EMP (SAEMP25N), COMP (SAINC6N)
# Map common short names to line codes
ind_map <- data.table(
  ind_key = c(
    "AllInd", "AgForest", "Farms",
    "MiningTot", "OilGasExt", "MiningExOG", "MiningSupport",
    "Utilities", "Construction",
    "MfgTot", "MfgDurable", "MfgNondurable",
    # EITE Manufacturing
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

# Also add extra sub-lines we need: Food (531) + BevTob (532) for EMP/INC, AgForest = Farms + Forestry(100), and GDP-only tech lines (62 = Computer systems design, 49 = Data processing)
gdp_lines_all <- unique(c(na.omit(ind_map$gdp_line), 49, 61, 62, 63, 67))
emp_lines_all <- unique(c(na.omit(ind_map$emp_line), 20, 40, 100, 531, 532, 906, 1402))
inc_lines_all <- unique(c(na.omit(ind_map$inc_line), 6, 100, 531, 532, 906, 1402))

bea_gdp_path <- file.path(base_dir, "awh/data_cache/repo_data/replication/outcome_data/StateGDP/SAGDP2N__ALL_AREAS_1997_2021.csv")
bea_gdp1_path <- file.path(base_dir, "awh/data_cache/repo_data/replication/outcome_data/StateGDP/SAGDP1__ALL_AREAS_1997_2021.csv")
bea_emp_path <- file.path(base_dir, "awh/data_cache/repo_data/replication/outcome_data/StateEmployment/SAEMP25N__ALL_AREAS_1998_2020.csv")
bea_inc_path <- file.path(base_dir, "awh/data_cache/repo_data/replication/outcome_data/StateEmployment/SAINC6N__ALL_AREAS_1998_2021.csv")

gdp_long <- parse_bea(bea_gdp_path, gdp_lines_all, "GDP")
emp_long <- parse_bea(bea_emp_path, emp_lines_all, "EMP")
inc_long <- parse_bea(bea_inc_path, inc_lines_all, "INC")
gdp1_long <- parse_bea(bea_gdp1_path, c(1, 3, 4, 5, 6, 7, 8), "GDP1")

# Check missingness / flags across all parsed lines!
flag_summary <- function(dt, label) {
  s <- dt[, .(
    n_obs = .N,
    n_ok = sum(!is.na(val)),
    n_D = sum(flag == "(D)"),
    n_L = sum(flag == "(L)"),
    n_NA_other = sum(is.na(val) & !(flag %in% c("(D)", "(L)"))),
    n_neg = sum(val < 0, na.rm = TRUE),
    n_zero = sum(val == 0, na.rm = TRUE),
    mean_val = mean(val, na.rm = TRUE),
    med_val = median(val, na.rm = TRUE),
    sd_val = sd(val, na.rm = TRUE),
    min_val = suppressWarnings(min(val, na.rm = TRUE)),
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
fwrite(fs_all, file.path(base_dir, "awh/outputs/hunt13_01_raw_bea_flags.csv"))

cat("=== BEA SUPPRESSION CHECK FOR KEY INDUSTRIES ===\n")
print(fs_all[Source %in% c("SAGDP2N_MUSD", "SAEMP25N_Jobs", "SAINC6N_kUSD") &
             (n_D > 0 | n_L > 0 | n_neg > 0 | LineCode %in% c(10, 300, 16, 513, 32, 541, 29, 537, 31, 539, 15, 512, 7, 8, 9, 201, 202, 203, 38, 42, 802, 806))][
               order(Source, LineCode), .(Source, LineCode, Desc = substr(Description, 1, 38), n_ok, n_D, n_L, n_neg, med_val = round(med_val, 1), max_val = round(max_val, 1))],
      nrows = 120)

# Build wide tables for GDP, EMP, INC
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

# Add FoodBev for EMP and INC (531 + 532), and AgForest for EMP/INC (Farms + Forestry 100)
add_sum_line <- function(long_dt, l1, l2, colname) {
  d1 <- long_dt[LineCode == l1, .(State, Year, v1 = val)]
  d2 <- long_dt[LineCode == l2, .(State, Year, v2 = val)]
  m <- merge(d1, d2, by = c("State", "Year"), all = TRUE)
  m[, (colname) := v1 + v2] # strict sum: NA if either suppressed
  m[, c("State", "Year", colname), with = FALSE]
}

emp_w <- merge(emp_w, add_sum_line(emp_long, 531, 532, "EMP_FoodBev"), by = c("State", "Year"), all.x = TRUE)
inc_w <- merge(inc_w, add_sum_line(inc_long, 531, 532, "INC_FoodBev"), by = c("State", "Year"), all.x = TRUE)
emp_w <- merge(emp_w, add_sum_line(emp_long, 70, 100, "EMP_AgForest"), by = c("State", "Year"), all.x = TRUE)
inc_w <- merge(inc_w, add_sum_line(inc_long, 81, 100, "INC_AgForest"), by = c("State", "Year"), all.x = TRUE)

# Add GDP extra tech lines (CompSysDesign = 62, DataProc = 49, Legal = 61, Waste = 67)
extra_gdp <- dcast(gdp_long[LineCode %in% c(49, 61, 62, 67)], State + Year ~ LineCode, value.var = "val")
setnames(extra_gdp, c("49", "61", "62", "67"), c("GDP_DataProc", "GDP_Legal", "GDP_CompSysDesign", "GDP_WasteMgmt"))
gdp_w <- merge(gdp_w, extra_gdp, by = c("State", "Year"), all.x = TRUE)

# Add SAGDP1 state-level GOS, Comp, TOPI, Subsidies
gdp1_w <- dcast(gdp1_long[LineCode %in% c(1, 3, 4, 5, 6, 7, 8)], State + Year ~ LineCode, value.var = "val")
setnames(gdp1_w, c("1", "3", "4", "5", "6", "7", "8"),
         c("SAGDP1_RealGDP", "SAGDP1_CurrGDP", "SAGDP1_Comp", "SAGDP1_GOS", "SAGDP1_TOPI_net", "SAGDP1_TOPI", "SAGDP1_Subsidies"))

# Load master_panel_v2 and strictly filter to Discovery states & Year <= 2016
mp <- as.data.table(readRDS(file.path(base_dir, "awh/data_cache/master_panel_v2.rds")))
mp <- mp[State %in% disc_states & Year <= 2016]
stopifnot(nrow(mp) == 40 * 19, uniqueN(mp$State) == 40, max(mp$Year) <= 2016)

panel <- Reduce(function(x, y) merge(x, y, by = c("State", "Year"), all.x = TRUE),
                list(mp, gdp_w, emp_w, inc_w, gdp1_w))
setorder(panel, State, Year)

# Check units & StateGDPDeflator
cat("\n=== CHECKING UNITS & DEFLATOR ===\n")
cat("StateGDPDeflator summary:\n")
print(summary(panel$StateGDPDeflator))
cat("CurrentGDP_MUSD vs GDP_AllInd max abs diff:", max(abs(panel$CurrentGDP_MUSD - panel$GDP_AllInd), na.rm=TRUE), "\n")
cat("Comp_Total_kUSD vs INC_AllInd max abs diff:", max(abs(panel$Comp_Total_kUSD - panel$INC_AllInd), na.rm=TRUE), "\n")
cat("Emp_Total vs EMP_AllInd max abs diff:", max(abs(panel$Emp_Total - panel$EMP_AllInd), na.rm=TRUE), "\n")

# Construct key derived variables
# Deflator normalized to 2012 = 1.0 (check if it's around 100 or 1)
defl_scale <- if (median(panel$StateGDPDeflator, na.rm=TRUE) > 10) panel$StateGDPDeflator / 100 else panel$StateGDPDeflator
panel[, Deflator := defl_scale]

# 1. Utilities variables
# GDP is Millions of current USD; INC is Thousands of current USD; EMP is Jobs; Pop_Thousands is thousands of people
panel[, Util_GDP_MUSD := GDP_Utilities]
panel[, Util_GDP_Real_MUSD := GDP_Utilities / Deflator]
panel[, Util_Jobs := EMP_Utilities]
panel[, Util_Comp_MUSD := INC_Utilities / 1000]
panel[, Util_Comp_Real_MUSD := Util_Comp_MUSD / Deflator]

panel[, Util_GDP_pc := (GDP_Utilities * 1e6) / (Pop_Thousands * 1000)] # current $ per capita
panel[, Util_GDP_Real_pc := Util_GDP_pc / Deflator]
panel[, Util_Jobs_pc := EMP_Utilities / Pop_Thousands] # jobs per 1,000 pop
panel[, Util_Comp_per_Job := (INC_Utilities * 1000) / EMP_Utilities] # current $ per job
panel[, Util_Comp_Real_per_Job := Util_Comp_per_Job / Deflator]
panel[, Util_GDP_per_Job := (GDP_Utilities * 1e6) / EMP_Utilities] # current $ value added per job
panel[, Util_GDP_Real_per_Job := Util_GDP_per_Job / Deflator]
panel[, Util_Labor_Share := Util_Comp_MUSD / GDP_Utilities] # Comp / GDP (both current $)
panel[, Util_CapSurplus_MUSD := GDP_Utilities - Util_Comp_MUSD] # GDP - Comp (approx GOS + TOPI)
panel[, Util_CapSurplus_per_Job := (Util_CapSurplus_MUSD * 1e6) / EMP_Utilities]
panel[, Util_GDP_Share := GDP_Utilities / GDP_AllInd]
panel[, Util_Jobs_Share := EMP_Utilities / EMP_AllInd]
panel[, Util_Comp_Share := INC_Utilities / INC_AllInd]
# Relative pay (Utilities comp/job relative to state average comp/job)
panel[, State_Comp_per_Job := (INC_AllInd * 1000) / EMP_AllInd]
panel[, Util_Rel_Comp_per_Job := Util_Comp_per_Job / State_Comp_per_Job]
panel[, State_Labor_Share := (INC_AllInd / 1000) / GDP_AllInd]
panel[, Util_Rel_Labor_Share := Util_Labor_Share - State_Labor_Share]

# Logs (safe for positive values)
safe_log <- function(x) ifelse(!is.na(x) & x > 0, log(x), NA_real_)
panel[, `:=`(
  log_Util_GDP_pc = safe_log(Util_GDP_pc),
  log_Util_GDP_Real_pc = safe_log(Util_GDP_Real_pc),
  log_Util_Jobs_pc = safe_log(Util_Jobs_pc),
  log_Util_Comp_per_Job = safe_log(Util_Comp_per_Job),
  log_Util_Comp_Real_per_Job = safe_log(Util_Comp_Real_per_Job),
  log_Util_GDP_per_Job = safe_log(Util_GDP_per_Job),
  log_Util_GDP_Real_per_Job = safe_log(Util_GDP_Real_per_Job),
  log_Util_Rel_Comp_per_Job = safe_log(Util_Rel_Comp_per_Job),
  log_Util_CapSurplus_per_Job = safe_log(Util_CapSurplus_per_Job),
  log_Price_Elec_Ind = safe_log(Price_Elec_Ind),
  log_Price_Elec_Res = safe_log(Price_Elec_Res),
  log_Price_Elec_All = safe_log(Price_Elec_All),
  log_RealGDP_pc = safe_log(RealGDPPerCapita_2012USD)
)]

# 2. EITE vs Light/Tech Manufacturing
# Check exact missingness of each of the 5 EITE sectors BEFORE summing!
eite_keys <- c("PrimaryMetals", "Chemicals", "Paper", "PetroCoal", "NonmetMinerals")
light_keys <- c("CompElec", "Machinery", "FoodBev", "MotorVeh")

# Strict sum (NA if any component missing) AND observed sum (tracking how many of 5 are observed, and also core-4 or core-3 EITE without PetroCoal which is heavily suppressed)
sum_with_count <- function(dt, prefix, keys) {
  cols <- paste0(prefix, "_", keys)
  mat <- as.matrix(dt[, ..cols])
  n_obs <- rowSums(!is.na(mat))
  s_strict <- ifelse(n_obs == length(keys), rowSums(mat, na.rm = FALSE), NA_real_)
  s_avail <- ifelse(n_obs > 0, rowSums(mat, na.rm = TRUE), NA_real_)
  list(strict = s_strict, avail = s_avail, n_obs = n_obs)
}

for (pref in c("GDP", "EMP", "INC")) {
  e5 <- sum_with_count(panel, pref, eite_keys)
  panel[, paste0(pref, "_EITE5_strict") := e5$strict]
  panel[, paste0(pref, "_EITE5_avail") := e5$avail]
  panel[, paste0(pref, "_EITE5_nobs") := e5$n_obs]
  
  # Core 3 EITE (Chemicals + NonmetMinerals + Paper/PrimaryMetals? Let's check which have least suppression!)
  l4 <- sum_with_count(panel, pref, light_keys)
  panel[, paste0(pref, "_Light4_strict") := l4$strict]
  panel[, paste0(pref, "_Light4_avail") := l4$avail]
  panel[, paste0(pref, "_Light4_nobs") := l4$n_obs]
  
  # Non-EITE Manufacturing = MfgTot - EITE5_avail (only clean when EITE5 is complete, or MfgTot - EITE5_strict)
  panel[, paste0(pref, "_NonEITE_Mfg_strict") := get(paste0(pref, "_MfgTot")) - get(paste0(pref, "_EITE5_strict"))]
}

# Build shares & per-capita & logs for major sectors and subsectors
all_sector_keys <- c(
  "Utilities", "MiningTot", "OilGasExt", "MiningExOG", "MiningSupport",
  "MfgTot", "EITE5_strict", "EITE5_avail", "Light4_strict", "Light4_avail", "NonEITE_Mfg_strict",
  "PrimaryMetals", "Chemicals", "Paper", "PetroCoal", "NonmetMinerals",
  "CompElec", "Machinery", "FoodBev", "MotorVeh", "FabMetals", "ElecEquip",
  "Construction", "AgForest", "Farms",
  "AirTrans", "RailTrans", "TruckTrans", "PipelineTrans", "TransWare",
  "Information", "FinanceIns", "RealEstate", "ProfSciTech", "MgmtCos", "AdminWaste",
  "Education", "HealthCare", "ArtsEnt", "AccommFood", "Wholesale", "Retail", "StateLocalGov", "GovTot"
)

for (k in all_sector_keys) {
  gc <- paste0("GDP_", k)
  ec <- paste0("EMP_", k)
  ic <- paste0("INC_", k)
  if (gc %in% names(panel)) {
    panel[, paste0("GDPShare_", k) := get(gc) / GDP_AllInd]
    panel[, paste0("log_GDPpc_", k) := safe_log((get(gc) * 1e6) / (Pop_Thousands * 1000))]
    panel[, paste0("log_RealGDPpc_", k) := safe_log(((get(gc) / Deflator) * 1e6) / (Pop_Thousands * 1000))]
  }
  if (ec %in% names(panel)) {
    panel[, paste0("EMPShare_", k) := get(ec) / EMP_AllInd]
    panel[, paste0("log_EMPpc_", k) := safe_log(get(ec) / Pop_Thousands)]
  }
  if (ic %in% names(panel) && ec %in% names(panel)) {
    panel[, paste0("CompPerJob_", k) := (get(ic) * 1000) / get(ec)]
    panel[, paste0("log_CompPerJob_", k) := safe_log((get(ic) * 1000) / get(ec))]
  }
  if (ic %in% names(panel) && gc %in% names(panel)) {
    panel[, paste0("LaborShare_", k) := (get(ic) / 1000) / get(gc)]
  }
}

# Knowledge/Tech composite = Information + FinanceIns + ProfSciTech
panel[, GDPShare_Knowledge := (GDP_Information + GDP_FinanceIns + GDP_ProfSciTech) / GDP_AllInd]
panel[, EMPShare_Knowledge := (EMP_Information + EMP_FinanceIns + EMP_ProfSciTech) / EMP_AllInd]
panel[, GDPShare_FIRE := (GDP_FinanceIns + GDP_RealEstate) / GDP_AllInd]
panel[, GDPShare_Extractive := (GDP_AgForest + GDP_MiningTot) / GDP_AllInd]
panel[, GDPShare_FossilPlusEITE := (GDP_MiningTot + GDP_EITE5_avail) / GDP_AllInd]
panel[, GDPShare_TechMfgAndServ := (GDP_CompElec + GDP_Information + GDP_ProfSciTech) / GDP_AllInd]

# Create policy lag / lead / first-adoption year variables inside Discovery panel
setorder(panel, State, Year)
panel[, `:=`(
  UtilityDereg_lag1 = shift(UtilityDereg, 1, type = "lag"),
  UtilityDereg_lead1 = shift(UtilityDereg, 1, type = "lead"),
  UtilityDereg_lead2 = shift(UtilityDereg, 2, type = "lead"),
  ElecDecoup = as.numeric(w4_electric_decoupling_21),
  GasDecoup = as.numeric(w4_gas_decoupling_21),
  RPS_w4 = as.numeric(w4_environment_state_rps_21),
  EERS_bin = as.numeric(x_eers > 0),
  RPS_bin = as.numeric(RPS_binding > 0)
), by = State]

panel[, `:=`(
  ElecDecoup_lag1 = shift(ElecDecoup, 1, type = "lag"),
  ElecDecoup_lead1 = shift(ElecDecoup, 1, type = "lead"),
  ElecDecoup_lead2 = shift(ElecDecoup, 2, type = "lead"),
  GasDecoup_lag1 = shift(GasDecoup, 1, type = "lag"),
  EERS_bin_lag1 = shift(EERS_bin, 1, type = "lag"),
  EERS_target_lag1 = shift(EERS_target, 1, type = "lag"),
  RPS_binding_lag1 = shift(RPS_binding, 1, type = "lag"),
  RPS_bin_lag1 = shift(RPS_bin, 1, type = "lag"),
  Pol_MandateCount_lag1 = shift(Pol_MandateCount, 1, type = "lag"),
  log_Price_Elec_Ind_lag1 = shift(log_Price_Elec_Ind, 1, type = "lag")
), by = State]

# Compute adoption years (within 1998-2016) for staggered DiD checks
get_adopt_yr <- function(yr, x) {
  idx <- which(!is.na(x) & x > 0)
  if (length(idx) == 0) return(0L) # never treated in discovery window
  min(yr[idx])
}

panel[, `:=`(
  yr_UtilityDereg = get_adopt_yr(Year, UtilityDereg),
  yr_ElecDecoup = get_adopt_yr(Year, ElecDecoup),
  yr_GasDecoup = get_adopt_yr(Year, GasDecoup),
  yr_EERS = get_adopt_yr(Year, EERS_bin),
  yr_RPS = get_adopt_yr(Year, RPS_bin)
), by = State]

# Save clean discovery panel
saveRDS(panel, file.path(base_dir, "awh/outputs/hunt13_disc_panel.rds"))

# Detailed Descriptives Table for all key variables
desc_vars <- c(
  "Util_GDP_MUSD", "Util_GDP_pc", "Util_Jobs", "Util_Jobs_pc",
  "Util_Comp_per_Job", "Util_GDP_per_Job", "Util_Labor_Share", "Util_Rel_Comp_per_Job",
  "Util_GDP_Share", "Util_Jobs_Share",
  "GDPShare_MfgTot", "GDPShare_EITE5_strict", "GDPShare_EITE5_avail", "GDPShare_Light4_strict", "GDPShare_Light4_avail",
  "GDPShare_PrimaryMetals", "GDPShare_Chemicals", "GDPShare_Paper", "GDPShare_PetroCoal", "GDPShare_NonmetMinerals",
  "GDPShare_CompElec", "GDPShare_Machinery", "GDPShare_FoodBev", "GDPShare_MotorVeh",
  "GDPShare_MiningTot", "GDPShare_OilGasExt", "GDPShare_MiningExOG", "GDPShare_MiningSupport",
  "GDPShare_RailTrans", "GDPShare_TruckTrans", "GDPShare_AirTrans", "GDPShare_PipelineTrans",
  "GDPShare_Construction", "GDPShare_FinanceIns", "GDPShare_RealEstate", "GDPShare_ProfSciTech",
  "GDPShare_Information", "GDPShare_StateLocalGov", "GDPShare_Knowledge",
  "EMPShare_Utilities", "EMPShare_EITE5_strict", "EMPShare_Light4_strict", "EMPShare_MiningSupport", "EMPShare_RailTrans", "EMPShare_PipelineTrans",
  "LaborShare_MfgTot", "LaborShare_PrimaryMetals", "LaborShare_Chemicals", "LaborShare_MiningSupport", "LaborShare_RailTrans", "LaborShare_PipelineTrans"
)

desc_list <- lapply(desc_vars, function(v) {
  x <- panel[[v]]
  ok <- !is.na(x)
  n_st_any <- panel[ok, uniqueN(State)]
  n_st_full <- panel[, .(all_ok = all(!is.na(get(v)))), by = State][all_ok == TRUE, .N]
  # Top 3 states by mean
  top3 <- panel[ok, .(m = mean(get(v))), by = State][order(-m)][1:min(3, .N), paste0(State, "=", round(m, 3))]
  bot3 <- panel[ok, .(m = mean(get(v))), by = State][order(m)][1:min(3, .N), paste0(State, "=", round(m, 3))]
  data.table(
    var = v,
    n_obs = sum(ok),
    pct_miss = round(100 * mean(!ok), 1),
    n_states_any = n_st_any,
    n_states_full19 = n_st_full,
    mean = round(mean(x, na.rm=TRUE), 4),
    sd = round(sd(x, na.rm=TRUE), 4),
    p05 = round(quantile(x, 0.05, na.rm=TRUE), 4),
    median = round(median(x, na.rm=TRUE), 4),
    p95 = round(quantile(x, 0.95, na.rm=TRUE), 4),
    min = round(min(x, na.rm=TRUE), 4),
    max = round(max(x, na.rm=TRUE), 4),
    top3_states = paste(top3, collapse = "; "),
    bot3_states = paste(bot3, collapse = "; ")
  )
})
desc_dt <- rbindlist(desc_list)
fwrite(desc_dt, file.path(base_dir, "awh/outputs/hunt13_01_descriptives.csv"))

cat("\n=== KEY DESCRIPTIVES (40 DISCOVERY STATES, 1998-2016, N=760) ===\n")
print(desc_dt[, .(var, n_obs, pct_miss, n_st_full = n_states_full19, mean, sd, median, min, max)], nrows = 60)

# Print Policy Variation & Adoption Timing in Discovery Sample
pol_vars <- c("UtilityDereg", "EverDeregulated", "ElecDecoup", "GasDecoup", "EERS_bin", "EERS_target", "RPS_bin", "RPS_binding", "RPS_w4", "climate_irt", "Pol_MandateCount", "UnifiedRep", "UnifiedDem", "Price_Elec_Ind", "Elec_ResInd_Ratio")
pol_desc <- rbindlist(lapply(pol_vars, function(v) {
  x <- panel[[v]]
  # count switches within state
  sw <- panel[, .(chg = sum(diff(get(v)) != 0, na.rm=TRUE), ever1 = any(get(v) > 0, na.rm=TRUE), always1 = all(get(v) > 0, na.rm=TRUE)), by = State]
  data.table(
    var = v,
    n_obs = sum(!is.na(x)),
    mean = round(mean(x, na.rm=TRUE), 4),
    sd = round(sd(x, na.rm=TRUE), 4),
    min = round(min(x, na.rm=TRUE), 4),
    max = round(max(x, na.rm=TRUE), 4),
    states_ever_pos = sum(sw$ever1),
    states_always_pos = sum(sw$always1),
    states_switching = sum(sw$chg > 0),
    total_switches = sum(sw$chg)
  )
}))
fwrite(pol_desc, file.path(base_dir, "awh/outputs/hunt13_01_policy_timing.csv"))
cat("\n=== POLICY & TREATMENT VARIATION (40 DISCOVERY STATES, 1998-2016) ===\n")
print(pol_desc)

# Inspect exact adoption cohorts for staggered policies
for (col in c("yr_UtilityDereg", "yr_ElecDecoup", "yr_GasDecoup", "yr_EERS", "yr_RPS")) {
  tab <- panel[Year == 2016, .(states = paste(State, collapse=",")), by = col][order(get(col))]
  cat("\nCohort timing for", col, ":\n")
  print(tab)
}

# Check Utilities outliers specifically (especially Labor_Share > 1 or extreme GDP/Job!)
cat("\n=== UTILITIES OUTLIER CHECK ===\n")
print(panel[Util_Labor_Share > 0.6 | Util_Labor_Share < 0.15 | Util_GDP_per_Job > 800000,
            .(State, Year, Util_GDP_MUSD, Util_Jobs, Util_Comp_per_Job = round(Util_Comp_per_Job), Util_GDP_per_Job = round(Util_GDP_per_Job), Util_Labor_Share = round(Util_Labor_Share, 3))])
cat("\nUtilities Labor Share distribution by state (mean 1998-2016):\n")
print(panel[, .(mean_LS = round(mean(Util_Labor_Share, na.rm=TRUE), 3),
                sd_LS = round(sd(Util_Labor_Share, na.rm=TRUE), 3),
                mean_CompJob = round(mean(Util_Comp_per_Job, na.rm=TRUE)),
                mean_GDPJob = round(mean(Util_GDP_per_Job, na.rm=TRUE)),
                n_miss_GDP = sum(is.na(GDP_Utilities)),
                n_miss_EMP = sum(is.na(EMP_Utilities)),
                n_miss_INC = sum(is.na(INC_Utilities))), by = State][order(-mean_LS)], nrows = 45)
