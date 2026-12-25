# hunt13_08_eers_gas_check.R
# Critical Confound Check: Is EERS -> Util_CapSurplus (-13.9%) & Util_Labor_Share (+2.5 pp)
# confounded by the 2009-2010 Shale Gas Boom / Gas Generation Share, OR does it survive fuel-mix & gas-price controls?
# Also check UnifiedDem -> Util_Labor_Share symmetry & fuel-price controls!
# STRICT DISCOVERY LOCK: 40 Discovery states, Year <= 2016 ONLY!
suppressPackageStartupMessages({
  library(data.table)
  library(fixest)
})
setFixest_notes(FALSE)

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
panel <- readRDS(file.path(base_dir, "awh/outputs/hunt13_disc_panel.rds"))
stopifnot(uniqueN(panel$State) == 40, max(panel$Year) <= 2016)

safe_log <- function(x) ifelse(!is.na(x) & x > 0, log(x), NA_real_)
setorder(panel, State, Year)
panel[, `:=`(
  log_Util_CapSurplus_pc = safe_log((Util_CapSurplus_MUSD * 1e6) / (Pop_Thousands * 1000)),
  log_Price_Gas_Elec = safe_log(Price_Gas_Elec),
  log_Price_Coal_Elec = safe_log(Price_Coal_Elec),
  log_Gen_Total_pc = safe_log(Gen_Total_MWh / Pop_Thousands),
  ElecDecoup_any = as.numeric(ElecDecoup > 0)
)]
# Baseline gas generation share (1998-2000) & baseline elec price (1998-2000)
base_gen <- panel[Year %in% 1998:2000, .(
  Base_GasGen_Share = mean(Gen_Gas_Share, na.rm=TRUE),
  Base_Price_Elec = mean(log_Price_Elec_All, na.rm=TRUE)
), by = State]
panel <- merge(panel, base_gen, by = "State", all.x = TRUE)
setorder(panel, State, Year)

eers_sub <- copy(panel[yr_EERS == 0 | yr_EERS > 2000])
eers_sub[, coh_eers := ifelse(yr_EERS == 0, 10000L, yr_EERS)]

cat("=== 1. DO EERS ADOPTERS DIFFER IN BASELINE GAS SHARE OR COAL SHARE? ===\n")
print(eers_sub[Year == 2016, .(
  n = .N,
  mean_Base_GasGen = round(mean(Base_GasGen_Share, na.rm=TRUE), 3),
  mean_Base_CoalGen = round(mean(Base_CoalGen_Share, na.rm=TRUE), 3),
  mean_Base_PriceElec = round(mean(exp(Base_Price_Elec), na.rm=TRUE), 2),
  pct_Dereg = round(mean(EverDeregulated), 3)
), by = .(EERS_adopter = yr_EERS > 0)])

cat("\n=== 2. EVENT STUDY OF EERS -> log_Price_Elec_All & log_Price_Gas_Elec ===\n")
for (y in c("log_Price_Elec_All", "log_Price_Gas_Elec", "Gen_Gas_Share")) {
  m <- feols(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + Year")), data = eers_sub, cluster = ~State)
  att <- summary(m, agg = "att")$coeftable
  ct <- as.data.table(coeftable(m), keep.rownames = "term")
  ct[, rel_yr := suppressWarnings(as.integer(gsub("Year::", "", term)))]
  ct <- ct[rel_yr >= -4 & rel_yr <= 5]
  cat(sprintf("\n[%s] ATT = %.4f (SE=%.4f, p=%.4f):\n", y, att[1,1], att[1,2], att[1,4]))
  print(ct[, .(rel_yr, b = round(Estimate, 4), p = round(`Pr(>|t|)`, 3))])
}

cat("\n=== 3. STRESS-TESTING EERS -> CapSurplus & Util_LS WITH SHALE-GAS & FUEL-MIX x YEAR CONTROLS ===\n")
specs <- list(
  "1. Baseline sunab (State + Year)" = "sunab(coh_eers, Year, ref.p = -1) | State + Year",
  "2. + Gas & Coal Fuel Prices" = "sunab(coh_eers, Year, ref.p = -1) + log_Price_Gas_Elec + log_Price_Coal_Elec + log_Gen_Total_pc | State + Year",
  "3. + Base_GasGen_Share x Year" = "sunab(coh_eers, Year, ref.p = -1) + i(Year, Base_GasGen_Share) | State + Year",
  "4. + Base_CoalGen_Share x Year" = "sunab(coh_eers, Year, ref.p = -1) + i(Year, Base_CoalGen_Share) | State + Year",
  "5. + Base_Price_Elec x Year" = "sunab(coh_eers, Year, ref.p = -1) + i(Year, Base_Price_Elec) | State + Year",
  "6. + EverDereg x Year + Region x Year" = "sunab(coh_eers, Year, ref.p = -1) + i(Year, EverDeregulated) | State + CensusRegion^Year",
  "7. + Retail Elec Price + Fuel Prices" = "sunab(coh_eers, Year, ref.p = -1) + log_Price_Elec_All + log_Price_Gas_Elec + log_Price_Coal_Elec | State + Year",
  "8. + ALL (GasGen*Yr + BasePrice*Yr + Reg*Yr)" = "sunab(coh_eers, Year, ref.p = -1) + i(Year, Base_GasGen_Share) + i(Year, Base_Price_Elec) | State + CensusRegion^Year",
  "9. + State[Year] linear trends (TWFE sunab)" = "sunab(coh_eers, Year, ref.p = -1) | State[Year] + Year"
)

chk_res <- list(); k <- 1
for (y in c("log_Util_CapSurplus_pc", "Util_Labor_Share", "log_Price_Elec_All")) {
  for (nm in names(specs)) {
    if (y == "log_Price_Elec_All" && grepl("Retail Elec Price", nm)) next
    m <- tryCatch(feols(as.formula(paste0(y, " ~ ", specs[[nm]])), data = eers_sub, cluster = ~State), error = function(e) NULL)
    if (is.null(m)) next
    a <- summary(m, agg = "att")$coeftable
    chk_res[[k]] <- data.table(outcome = y, spec = nm, att = round(a[1,1], 4), se = round(a[1,2], 4), p = round(a[1,4], 4))
    k <- k + 1
  }
}
chk_dt <- rbindlist(chk_res)
print(chk_dt, nrows = 40)
fwrite(chk_dt, file.path(base_dir, "awh/outputs/hunt13_08_eers_shale_gas_confound_check.csv"))

# Also check early EERS cohorts (2004-2008: CA, WA, CT, IL) vs late (2009-2011) separately!
cat("\n=== 4. EARLY (2004-2008) vs LATE (2009-2011) EERS COHORTS SEPARATELY ===\n")
for (y in c("log_Util_CapSurplus_pc", "Util_Labor_Share", "log_Price_Elec_All")) {
  m_early <- feols(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + Year")),
                   data = eers_sub[coh_eers %in% c(10000L, 2004L, 2006L, 2007L, 2008L)], cluster = ~State)
  m_late <- feols(as.formula(paste0(y, " ~ sunab(coh_eers, Year, ref.p = -1) | State + Year")),
                  data = eers_sub[coh_eers %in% c(10000L, 2009L, 2010L, 2011L)], cluster = ~State)
  ae <- summary(m_early, agg="att")$coeftable
  al <- summary(m_late, agg="att")$coeftable
  cat(sprintf("[%s] Early(04-08, 4st): %.4f (p=%.4f) | Late(09-11, 12st): %.4f (p=%.4f)\n",
              y, ae[1,1], ae[1,4], al[1,1], al[1,4]))
}

# 5. Check UnifiedDem -> Util_Labor_Share with ALL fuel/gas/elec controls + Flip-In vs Flip-Out symmetry!
cat("\n=== 5. UnifiedDem -> Util_Labor_Share ROBUSTNESS & FLIP-IN vs FLIP-OUT ===\n")
m_ud1 <- feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep + log_Price_Elec_All + log_Price_Gas_Elec + log_Price_Coal_Elec + i(Year, Base_GasGen_Share) | State + Year, data = panel, cluster = ~State)
m_ud2 <- feols(Util_Labor_Share ~ UnifiedDem + UnifiedRep + log_Price_Elec_All + log_Price_Gas_Elec + log_Price_Coal_Elec | State[Year] + Year, data = panel, cluster = ~State)
cat(sprintf("UDem w/ Fuel+GasGen*Yr (TWFE): b=%.4f (SE=%.4f, p=%.4f)\n", coeftable(m_ud1)["UnifiedDem",1], coeftable(m_ud1)["UnifiedDem",2], coeftable(m_ud1)["UnifiedDem",4]))
cat(sprintf("UDem w/ Fuel+ElecPrice (Trend): b=%.4f (SE=%.4f, p=%.4f)\n", coeftable(m_ud2)["UnifiedDem",1], coeftable(m_ud2)["UnifiedDem",2], coeftable(m_ud2)["UnifiedDem",4]))

# Check Flip-In (+1) vs Flip-Out (-1) in LP at h=0,1,2,3
panel[, `:=`(
  d_UDem = UnifiedDem - shift(UnifiedDem, 1),
  flip_in_UDem = as.numeric((UnifiedDem - shift(UnifiedDem, 1)) == 1),
  flip_out_UDem = as.numeric((UnifiedDem - shift(UnifiedDem, 1)) == -1)
), by = State]
cat("Counts of switches in 40 discovery states: Flip-IN to UnifiedDem =", sum(panel$flip_in_UDem, na.rm=TRUE),
    ", Flip-OUT of UnifiedDem =", sum(panel$flip_out_UDem, na.rm=TRUE), "\n")
for (h in c(-2, 0, 1, 2, 3)) {
  tmp <- copy(panel)
  setorder(tmp, State, Year)
  tmp[, y_base := shift(Util_Labor_Share, 1, type = "lag"), by = State]
  tmp[, y_h := if (h >= 0) shift(Util_Labor_Share, h, type = "lead") else shift(Util_Labor_Share, abs(h), type = "lag"), by = State]
  tmp[, dy := y_h - y_base]
  m <- feols(dy ~ flip_in_UDem + flip_out_UDem | Year, data = tmp, cluster = ~State)
  cat(sprintf("h=%+d: Flip-IN=%.4f (p=%.3f) | Flip-OUT=%.4f (p=%.3f)\n",
              h, coeftable(m)["flip_in_UDem",1], coeftable(m)["flip_in_UDem",4],
              coeftable(m)["flip_out_UDem",1], coeftable(m)["flip_out_UDem",4]))
}
