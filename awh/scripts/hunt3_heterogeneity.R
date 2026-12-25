# ==============================================================================
# AWH (APSR Win Hunt) - Hunter 3: Market Structure & Political Economy
# Script: /Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/hunt3_heterogeneity.R
# STRICT HOLDOUT RULE: Discovery sample ONLY (in_discovery == TRUE; 40 states, 1998-2016, N=760)
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(fixest)
})

setFixest_notes(FALSE)

root_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh"
out_dir  <- file.path(root_dir, "outputs")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# 1. Load data & STRICT discovery filter ---------------------------------------
d_raw <- readRDS(file.path(root_dir, "data_cache/master_panel.rds"))
d <- d_raw %>% filter(in_discovery == TRUE)

stopifnot(
  "Discovery panel must have 760 rows" = nrow(d) == 760,
  "Zero holdout states permitted"      = sum(d$holdout_state == TRUE, na.rm = TRUE) == 0,
  "Zero post-2016 years permitted"     = sum(d$Year >= 2017, na.rm = TRUE) == 0,
  "Must contain 40 discovery states"   = n_distinct(d$State) == 40
)

# 2. Construct baseline moderators & lags (strictly within discovery sample) ---
base_st <- d %>%
  filter(Year %in% 1998:2000) %>%
  group_by(State) %>%
  summarise(
    Base_CoalProd_pc = mean(CoalProd_pc_MMBtu, na.rm = TRUE),
    Base_GasProd_pc  = mean(GasProd_pc_MMBtu, na.rm = TRUE),
    Base_OilProd_pc  = mean(OilProd_pc_MMBtu, na.rm = TRUE),
    Base_OGProd_pc   = mean(GasProd_pc_MMBtu + OilProd_pc_MMBtu, na.rm = TRUE),
    Base_ExpRatio    = mean(EnergyExporterRatio, na.rm = TRUE),
    Base_IPP_Share   = mean(Gen_IPP_Share, na.rm = TRUE),
    Base_Union       = mean(UnionRate_BW, na.rm = TRUE),
    Base_Mfg_Share   = mean(GDP_Manufacturing_Share, na.rm = TRUE),
    Base_Pop         = mean(Pop_Thousands, na.rm = TRUE),
    .groups = "drop"
  )

st_2016 <- d %>%
  filter(Year == 2016) %>%
  transmute(
    State,
    IPP_2016 = Gen_IPP_Share,
    High_IPP_2016 = as.integer(Gen_IPP_Share > 50)
  )

d <- d %>%
  left_join(base_st, by = "State") %>%
  left_join(st_2016, by = "State") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    RPS_lag1           = lag(RPS_binding, 1),
    EERS_lag1          = lag(EERS_target, 1),
    UtilityDereg_lag1  = lag(UtilityDereg, 1),
    Gen_IPP_Share_lag1 = lag(Gen_IPP_Share, 1),
    NetMeter_lag1      = lag(netmeter_yearadopted_21, 1),
    SolarTax_lag1      = lag(w_environment_solar_taxcredit_21, 1),
    UnifiedRep_lead1   = lead(UnifiedRep, 1),
    Polarization_lead1 = lead(Polarization, 1),
    Ideology_lead1     = lead(Ideology, 1),
    d_Wind             = Gen_Wind_Share - lag(Gen_Wind_Share, 1),
    d_RPS              = RPS_binding - lag(RPS_binding, 1),
    d_cirt             = climate_irt - lag(climate_irt, 1)
  ) %>%
  ungroup() %>%
  mutate(
    log_Base_Fossil = log1p(Base_FossilProd_pc),
    log_Base_Coal   = log1p(Base_CoalProd_pc),
    log_Base_OG     = log1p(Base_OGProd_pc),
    log_Base_Mining = log1p(Base_MiningGDP_Share),
    z_Base_Fossil   = as.numeric(scale(log_Base_Fossil)),
    z_Base_Coal     = as.numeric(scale(log_Base_Coal)),
    z_Base_OG       = as.numeric(scale(log_Base_OG)),
    z_Base_Mining   = as.numeric(scale(log_Base_Mining)),
    z_Base_Ideo     = as.numeric(scale(Base_Ideology)),
    z_Base_Union    = as.numeric(scale(Base_Union)),
    z_Base_Mfg      = as.numeric(scale(Base_Mfg_Share)),
    z_PctUrban      = as.numeric(scale(PctUrban_2010)),
    z_WindCF        = as.numeric(scale(NREL_Wind_MeanCF)),
    z_SolarCF       = as.numeric(scale(NREL_Solar_MeanCF)),
    z_WindCapPC     = as.numeric(scale(log1p(NREL_Wind_CapMW / Base_Pop))),
    z_SolarCapPC    = as.numeric(scale(log1p(NREL_Solar_CapMW / Base_Pop))),
    WindIdeo        = z_WindCF * z_Base_Ideo,
    SolarIdeo       = z_SolarCF * z_Base_Ideo,
    SolarUrb        = z_SolarCF * z_PctUrban,
    log_Elec_CO2_pc    = log1p(Elec_CO2_pc),
    log_NonElec_CO2_pc = log1p(NonElec_CO2_pc),
    log_EPC            = log(EmissionsPerCapita_tCO2),
    log_ElecPrice      = log(ElecPrice_cents_kWh),
    log_Wind_Share     = log1p(Gen_Wind_Share),
    log_Solar_Share    = log1p(Gen_Solar_Share),
    log_Wind_MWh_pc    = log1p(Gen_Wind_MWh_pc),
    log_Solar_MWh_pc   = log1p(Gen_Solar_MWh_pc),
    Post2008           = as.integer(Year >= 2008),
    Coal_Grp = case_when(
      Base_CoalProd_pc == 0   ~ "0_ZeroCoal",
      Base_CoalProd_pc <= 100 ~ "1_LowCoal",
      TRUE                    ~ "2_MajorCoal"
    ),
    Fossil_Type = case_when(
      Base_CoalProd_pc > 50 & Base_OGProd_pc <= 50 ~ "Coal_Only",
      Base_OGProd_pc > 50   & Base_CoalProd_pc <= 50 ~ "OG_Only",
      Base_CoalProd_pc > 50 & Base_OGProd_pc > 50  ~ "Coal_and_OG",
      TRUE                                         ~ "Low_Fossil"
    )
  )

mfg_cuts <- quantile(unique(d$Base_Mfg_Share), probs = c(0, 1/3, 2/3, 1))
d <- d %>%
  mutate(Mfg_Tert = cut(Base_Mfg_Share, breaks = mfg_cuts, include.lowest = TRUE,
                        labels = c("Low_Mfg", "Mid_Mfg", "High_Mfg")))

d39 <- d %>% filter(!is.na(NREL_Wind_MeanCF)) # Contiguous 39 discovery states (AK NA)

# Helper: extract coefficient row cleanly
get_term <- function(mod, pattern, label = NULL) {
  ct <- coeftable(mod)
  idx <- grep(pattern, rownames(ct))
  if (length(idx) == 0) {
    return(data.frame(term = ifelse(is.null(label), pattern, label),
                      est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_,
                      n = nobs(mod), stringsAsFactors = FALSE))
  }
  idx <- idx[1]
  data.frame(
    term = ifelse(is.null(label), rownames(ct)[idx], label),
    est = unname(ct[idx, 1]),
    se  = unname(ct[idx, 2]),
    t   = unname(ct[idx, 3]),
    p   = unname(ct[idx, 4]),
    n   = nobs(mod),
    stringsAsFactors = FALSE
  )
}

# Helper: Leave-One-State-Out jackknife summary
run_loso <- function(df, fml, pattern) {
  sts <- sort(unique(df$State))
  res <- lapply(sts, function(st) {
    m <- feols(fml, data = filter(df, State != st), vcov = ~State)
    r <- get_term(m, pattern)
    r$dropped <- st
    r
  })
  out <- bind_rows(res)
  data.frame(
    loso_n_states  = nrow(out),
    loso_min_est   = min(out$est, na.rm = TRUE),
    loso_max_est   = max(out$est, na.rm = TRUE),
    loso_min_p     = min(out$p, na.rm = TRUE),
    loso_max_p     = max(out$p, na.rm = TRUE),
    loso_worst_st  = out$dropped[which.max(out$p)],
    loso_pct_p05   = mean(out$p < 0.05, na.rm = TRUE) * 100,
    stringsAsFactors = FALSE
  )
}

# ==============================================================================
# PART 0: DESCRIPTIVES & OVERLAP (STRICTLY BEFORE MODELING)
# ==============================================================================
desc_dereg <- d %>%
  group_by(group = paste0("EverDeregulated=", EverDeregulated)) %>%
  summarise(
    domain = "1_Deregulation",
    n_obs = n(),
    n_states = n_distinct(State),
    mean_Base_Ideo = mean(Base_Ideology, na.rm = TRUE),
    sd_Base_Ideo   = sd(Base_Ideology, na.rm = TRUE),
    pct_UnifiedRep = mean(UnifiedRep, na.rm = TRUE) * 100,
    mean_Pol       = mean(Polarization, na.rm = TRUE),
    mean_cirt      = mean(climate_irt, na.rm = TRUE),
    mean_RPS       = mean(RPS_binding, na.rm = TRUE),
    mean_CoalSh    = mean(Gen_Coal_Share, na.rm = TRUE),
    mean_WindSh    = mean(Gen_Wind_Share, na.rm = TRUE),
    mean_SolarSh   = mean(Gen_Solar_Share, na.rm = TRUE),
    mean_ElecCI    = mean(Elec_CarbonIntensity_t_per_MWh, na.rm = TRUE),
    .groups = "drop"
  )

desc_coal <- d %>%
  group_by(group = paste0("CoalGrp=", Coal_Grp)) %>%
  summarise(
    domain = "2_Fossil_Coal",
    n_obs = n(),
    n_states = n_distinct(State),
    mean_Base_Ideo = mean(Base_Ideology, na.rm = TRUE),
    sd_Base_Ideo   = sd(Base_Ideology, na.rm = TRUE),
    pct_UnifiedRep = mean(UnifiedRep, na.rm = TRUE) * 100,
    mean_Pol       = mean(Polarization, na.rm = TRUE),
    mean_cirt      = mean(climate_irt, na.rm = TRUE),
    mean_RPS       = mean(RPS_binding, na.rm = TRUE),
    mean_CoalSh    = mean(Gen_Coal_Share, na.rm = TRUE),
    mean_WindSh    = mean(Gen_Wind_Share, na.rm = TRUE),
    mean_SolarSh   = mean(Gen_Solar_Share, na.rm = TRUE),
    mean_ElecCI    = mean(Elec_CarbonIntensity_t_per_MWh, na.rm = TRUE),
    .groups = "drop"
  )

desc_mfg <- d %>%
  group_by(group = paste0("MfgTert=", Mfg_Tert)) %>%
  summarise(
    domain = "4_Manufacturing",
    n_obs = n(),
    n_states = n_distinct(State),
    mean_Base_Ideo = mean(Base_Ideology, na.rm = TRUE),
    sd_Base_Ideo   = sd(Base_Ideology, na.rm = TRUE),
    pct_UnifiedRep = mean(UnifiedRep, na.rm = TRUE) * 100,
    mean_Pol       = mean(Polarization, na.rm = TRUE),
    mean_cirt      = mean(climate_irt, na.rm = TRUE),
    mean_RPS       = mean(RPS_binding, na.rm = TRUE),
    mean_CoalSh    = mean(Gen_Coal_Share, na.rm = TRUE),
    mean_WindSh    = mean(Gen_Wind_Share, na.rm = TRUE),
    mean_SolarSh   = mean(Gen_Solar_Share, na.rm = TRUE),
    mean_ElecCI    = mean(Elec_CarbonIntensity_t_per_MWh, na.rm = TRUE),
    .groups = "drop"
  )

d2016 <- d39 %>% filter(Year == 2016) %>%
  mutate(
    Wind_Half  = ifelse(NREL_Wind_MeanCF >= median(NREL_Wind_MeanCF), "HighWindCF", "LowWindCF"),
    Solar_Half = ifelse(NREL_Solar_MeanCF >= median(NREL_Solar_MeanCF), "HighSolarCF", "LowSolarCF"),
    Ideo_Half  = ifelse(Base_Ideology >= median(Base_Ideology), "Red", "Blue")
  )

desc_wind2016 <- d2016 %>%
  group_by(group = paste0("2016_", Wind_Half, "_", Ideo_Half)) %>%
  summarise(
    domain = "3_NREL_Wind_2016",
    n_obs = n(),
    n_states = n_distinct(State),
    mean_Base_Ideo = mean(Base_Ideology), sd_Base_Ideo = sd(Base_Ideology),
    pct_UnifiedRep = mean(UnifiedRep, na.rm = TRUE) * 100,
    mean_Pol = mean(Polarization, na.rm = TRUE),
    mean_cirt = mean(climate_irt, na.rm = TRUE),
    mean_RPS = mean(RPS_binding, na.rm = TRUE),
    mean_CoalSh = mean(Gen_Coal_Share), mean_WindSh = mean(Gen_Wind_Share),
    mean_SolarSh = mean(Gen_Solar_Share), mean_ElecCI = mean(Elec_CarbonIntensity_t_per_MWh),
    .groups = "drop"
  )

desc_solar2016 <- d2016 %>%
  group_by(group = paste0("2016_", Solar_Half, "_", Ideo_Half)) %>%
  summarise(
    domain = "3_NREL_Solar_2016",
    n_obs = n(),
    n_states = n_distinct(State),
    mean_Base_Ideo = mean(Base_Ideology), sd_Base_Ideo = sd(Base_Ideology),
    pct_UnifiedRep = mean(UnifiedRep, na.rm = TRUE) * 100,
    mean_Pol = mean(Polarization, na.rm = TRUE),
    mean_cirt = mean(climate_irt, na.rm = TRUE),
    mean_RPS = mean(RPS_binding, na.rm = TRUE),
    mean_CoalSh = mean(Gen_Coal_Share), mean_WindSh = mean(Gen_Wind_Share),
    mean_SolarSh = mean(Gen_Solar_Share), mean_ElecCI = mean(Elec_CarbonIntensity_t_per_MWh),
    .groups = "drop"
  )

desc_all <- bind_rows(desc_dereg, desc_coal, desc_wind2016, desc_solar2016, desc_mfg) %>%
  select(domain, everything())
write.csv(desc_all, file.path(out_dir, "hunt3_descriptives_overlap.csv"), row.names = FALSE)

# ==============================================================================
# PART 1: ELECTRICITY MARKET RESTRUCTURING (DEREGULATION & IPP)
# ==============================================================================
res1 <- list()

# 1A. Direct UtilityDereg effects (and drop VA/MT sensitivity)
for (dv in c("log_Elec_CO2_pc", "Elec_CarbonIntensity_t_per_MWh", "Gen_Coal_Share",
             "Gen_Gas_Share", "Gen_WindSolar_Share", "Elec_SO2_pc", "log_ElecPrice")) {
  for (fe in c("State + Year", "State + CensusRegion^Year")) {
    m <- feols(as.formula(paste0(dv, " ~ UtilityDereg | ", fe)), data = d, vcov = ~State)
    r <- get_term(m, "^UtilityDereg$")
    res1[[length(res1)+1]] <- mutate(r, block = "1A_Direct_Dereg", dv = dv, spec = fe, sample = "All40")
  }
  m_no <- feols(as.formula(paste0(dv, " ~ UtilityDereg | State + Year")),
                data = filter(d, !State %in% c("VA", "MT")), vcov = ~State)
  r_no <- get_term(m_no, "^UtilityDereg$")
  res1[[length(res1)+1]] <- mutate(r_no, block = "1A_Direct_Dereg", dv = dv, spec = "State + Year", sample = "Drop_VA_MT")
}

# 1B. Partisan insulation: UnifiedRep_lag1 * EverDeregulated
for (dv in c("Gen_Wind_Share", "d_Wind", "Gen_Gas_Share", "RPS_binding", "EERS_target", "climate_irt")) {
  for (sp in list(
    c("TWFE", "State + Year"),
    c("DeregYr", "State + EverDeregulated^Year"),
    c("RegYr+DeregYr", "State + CensusRegion^Year + EverDeregulated^Year")
  )) {
    fml <- as.formula(paste0(dv, " ~ UnifiedRep_lag1 * EverDeregulated | ", sp[2]))
    m <- feols(fml, data = d, vcov = ~State)
    r_main <- get_term(m, "^UnifiedRep_lag1$", "UnifiedRep_lag1 (Regulated)")
    r_int  <- get_term(m, "UnifiedRep_lag1:EverDeregulated", "UnifiedRep_lag1:EverDeregulated")
    res1[[length(res1)+1]] <- mutate(r_main, block = "1B_Partisan_Insulation", dv = dv, spec = sp[1], sample = "All40")
    res1[[length(res1)+1]] <- mutate(r_int,  block = "1B_Partisan_Insulation", dv = dv, spec = sp[1], sample = "All40")
  }
}

# Lead-lag diagnostic for UnifiedRep * EverDeregulated -> Gen_Wind_Share
m_ur_lead <- feols(Gen_Wind_Share ~ UnifiedRep_lag1 * EverDeregulated + UnifiedRep_lead1 * EverDeregulated |
                     State + CensusRegion^Year + EverDeregulated^Year, data = d, vcov = ~State)
res1[[length(res1)+1]] <- mutate(get_term(m_ur_lead, "UnifiedRep_lag1:EverDeregulated"),
                                 block = "1B_LeadLag", dv = "Gen_Wind_Share", spec = "RegYr+DeregYr+Lead1", sample = "All40")
res1[[length(res1)+1]] <- mutate(get_term(m_ur_lead, "EverDeregulated:UnifiedRep_lead1"),
                                 block = "1B_LeadLag", dv = "Gen_Wind_Share", spec = "RegYr+DeregYr+Lead1", sample = "All40")

# 1C. Policy moderation: RPS_lag1 * EverDeregulated & RPS_lag1 * High_IPP_2016
for (pair in list(
  c("Gen_WindSolar_Share", "EverDeregulated"),
  c("Gen_Solar_Share",     "EverDeregulated"),
  c("Gen_Coal_Share",      "High_IPP_2016"),
  c("Elec_CarbonIntensity_t_per_MWh", "High_IPP_2016")
)) {
  dv <- pair[1]; mv <- pair[2]
  for (sp in list(
    c("TWFE", "State + Year"),
    c("ModYr", paste0("State + ", mv, "^Year")),
    c("RegYr+ModYr", paste0("State + CensusRegion^Year + ", mv, "^Year"))
  )) {
    m <- feols(as.formula(paste0(dv, " ~ RPS_lag1 * ", mv, " | ", sp[2])), data = d, vcov = ~State)
    res1[[length(res1)+1]] <- mutate(get_term(m, "^RPS_lag1$", paste0("RPS_lag1 (", mv, "=0)")),
                                     block = "1C_RPS_Moderation", dv = dv, spec = sp[1], sample = "All40")
    res1[[length(res1)+1]] <- mutate(get_term(m, paste0("RPS_lag1:", mv)),
                                     block = "1C_RPS_Moderation", dv = dv, spec = sp[1], sample = "All40")
  }
}

# Confounder check: RPS * EverDeregulated controlling for RPS * z_SolarCF
m_sol_conf <- feols(Gen_Solar_Share ~ RPS_lag1 * EverDeregulated + RPS_lag1:z_SolarCF + i(Year, z_SolarCF) |
                      State + CensusRegion^Year + EverDeregulated^Year, data = d39, vcov = ~State)
res1[[length(res1)+1]] <- mutate(get_term(m_sol_conf, "RPS_lag1:EverDeregulated"),
                                 block = "1C_Confounder_Check", dv = "Gen_Solar_Share", spec = "RegYr+DeregYr+RPS*SolarCF", sample = "N39")
res1[[length(res1)+1]] <- mutate(get_term(m_sol_conf, "RPS_lag1:z_SolarCF"),
                                 block = "1C_Confounder_Check", dv = "Gen_Solar_Share", spec = "RegYr+DeregYr+RPS*SolarCF", sample = "N39")

df_res1 <- bind_rows(res1) %>% select(block, dv, spec, sample, term, est, se, t, p, n)
write.csv(df_res1, file.path(out_dir, "hunt3_deregulation_results.csv"), row.names = FALSE)

# ==============================================================================
# PART 2: FOSSIL ENDOWMENTS & COAL VS. OIL/GAS POLITICAL ECONOMY
# ==============================================================================
res2 <- list()

# 2A. Coal vs Oil/Gas moderating Ideology_lag1 on policy adoption
for (dv in c("climate_irt", "Pol_CleanBinaryCount_Balanced", "Pol_MandateCount", "RPS_binding", "EERS_target", "GasTax")) {
  # Main spec: Ideology * z_Base_Coal with Coal*Year + Region^Year
  m1 <- feols(as.formula(paste0(dv, " ~ Ideology_lag1 * z_Base_Coal | State + Year")), data = d, vcov = ~State)
  m2 <- feols(as.formula(paste0(dv, " ~ Ideology_lag1 * z_Base_Coal + i(Year, z_Base_Coal) | State + CensusRegion^Year")), data = d, vcov = ~State)
  m3 <- feols(as.formula(paste0(dv, " ~ Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year")), data = d, vcov = ~State)
  # Coal vs OG horse-race
  m4 <- feols(as.formula(paste0(dv, " ~ Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_OG + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) + i(Year, z_Base_OG) | State + CensusRegion^Year")), data = d, vcov = ~State)

  res2[[length(res2)+1]] <- mutate(get_term(m1, "Ideology_lag1:z_Base_Coal"), block = "2A_Coal_x_Ideo", dv = dv, spec = "TWFE", sample = "All40")
  res2[[length(res2)+1]] <- mutate(get_term(m2, "Ideology_lag1:z_Base_Coal"), block = "2A_Coal_x_Ideo", dv = dv, spec = "RegYr+CoalYr", sample = "All40")
  res2[[length(res2)+1]] <- mutate(get_term(m3, "Ideology_lag1:z_Base_Coal"), block = "2A_Coal_x_Ideo", dv = dv, spec = "RegYr+CoalYr+IdeoInt", sample = "All40")
  res2[[length(res2)+1]] <- mutate(get_term(m4, "Ideology_lag1:z_Base_Coal"), block = "2A_Coal_vs_OG",  dv = dv, spec = "HorseRace_Coal_OG_Ideo", sample = "All40")
  res2[[length(res2)+1]] <- mutate(get_term(m4, "Ideology_lag1:z_Base_OG"),   block = "2A_Coal_vs_OG",  dv = dv, spec = "HorseRace_Coal_OG_Ideo", sample = "All40")
}

# 2B. Outlier sensitivity (dropping WY, WV, ND, KY, MT) + subgroup slopes + lead-lag on climate_irt
for (drops in list(list("Drop_WY", c("WY")), list("Drop_WY_WV", c("WY","WV")), list("Drop_Top5_Coal", c("WY","WV","ND","KY","MT")))) {
  m <- feols(climate_irt ~ Ideology_lag1 * z_Base_Coal + i(Year, z_Base_Coal) | State + CensusRegion^Year,
             data = filter(d, !State %in% drops[[2]]), vcov = ~State)
  res2[[length(res2)+1]] <- mutate(get_term(m, "Ideology_lag1:z_Base_Coal"),
                                   block = "2B_Coal_Outliers", dv = "climate_irt", spec = "RegYr+CoalYr", sample = drops[[1]])
}

for (g in sort(unique(d$Coal_Grp))) {
  sub <- filter(d, Coal_Grp == g)
  m <- feols(climate_irt ~ Ideology_lag1 | State + Year, data = sub, vcov = ~State)
  res2[[length(res2)+1]] <- mutate(get_term(m, "^Ideology_lag1$", paste0("Ideology_lag1 (", g, ")")),
                                   block = "2C_Coal_Subgroups", dv = "climate_irt", spec = "State + Year", sample = g)
}

m_coal_lead <- feols(climate_irt ~ Ideology_lag1 * z_Base_Coal + Ideology_lead1 * z_Base_Coal +
                       Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year, data = d, vcov = ~State)
res2[[length(res2)+1]] <- mutate(get_term(m_coal_lead, "Ideology_lag1:z_Base_Coal"),
                                 block = "2D_LeadLag", dv = "climate_irt", spec = "RegYr+CoalYr+Lead1", sample = "All40")
res2[[length(res2)+1]] <- mutate(get_term(m_coal_lead, "z_Base_Coal:Ideology_lead1"),
                                 block = "2D_LeadLag", dv = "climate_irt", spec = "RegYr+CoalYr+Lead1", sample = "All40")

# 2E. Within-state production booms (Coal, Gas, Oil) -> policy & real outcomes
for (dv in c("climate_irt", "RPS_binding", "Gen_Coal_Share", "Gen_Gas_Share", "Gen_Wind_Share",
             "Elec_CarbonIntensity_t_per_MWh", "log_Elec_CO2_pc", "log_NonElec_CO2_pc")) {
  m <- feols(as.formula(paste0(dv, " ~ log1p(CoalProd_pc_MMBtu) + log1p(GasProd_pc_MMBtu) + log1p(OilProd_pc_MMBtu) | State + CensusRegion^Year")),
             data = d, vcov = ~State)
  res2[[length(res2)+1]] <- mutate(get_term(m, "CoalProd_pc_MMBtu"), block = "2E_WithinState_Prod", dv = dv, spec = "RegYr", sample = "All40")
  res2[[length(res2)+1]] <- mutate(get_term(m, "GasProd_pc_MMBtu"),  block = "2E_WithinState_Prod", dv = dv, spec = "RegYr", sample = "All40")
  res2[[length(res2)+1]] <- mutate(get_term(m, "OilProd_pc_MMBtu"),  block = "2E_WithinState_Prod", dv = dv, spec = "RegYr", sample = "All40")
}

df_res2 <- bind_rows(res2) %>% select(block, dv, spec, sample, term, est, se, t, p, n)
write.csv(df_res2, file.path(out_dir, "hunt3_fossil_coal_results.csv"), row.names = FALSE)

# ==============================================================================
# PART 3: NREL WIND & SOLAR GEOGRAPHY VS. IDEOLOGY/POLICY (DOUBLE DISSOCIATION)
# ==============================================================================
res3 <- list()

# 3A. Long-difference (1998-2000 -> 2014-2016), N=39 contiguous discovery states
ld39 <- d39 %>%
  mutate(per = ifelse(Year <= 2000, "early", ifelse(Year >= 2014, "late", NA))) %>%
  filter(!is.na(per)) %>%
  group_by(State, per) %>%
  summarise(
    WindSh = mean(Gen_Wind_Share), SolarSh = mean(Gen_Solar_Share),
    cirt = mean(climate_irt, na.rm = TRUE), rps = mean(RPS_binding, na.rm = TRUE),
    Base_Ideo = first(Base_Ideology), WindCF = first(NREL_Wind_MeanCF), SolarCF = first(NREL_Solar_MeanCF),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = per, values_from = c(WindSh, SolarSh, cirt, rps)) %>%
  mutate(
    d_WindSh   = WindSh_late - WindSh_early,
    d_SolarSh  = SolarSh_late - SolarSh_early,
    log_Wind16 = log1p(WindSh_late),
    log_Sol16  = log1p(SolarSh_late),
    d_rps      = rps_late - rps_early,
    z_WindCF   = as.numeric(scale(WindCF)),
    z_SolarCF  = as.numeric(scale(SolarCF)),
    z_BaseIdeo = as.numeric(scale(Base_Ideo)),
    z_cirtLate = as.numeric(scale(cirt_late))
  )

add_lm <- function(mod, block, dv, spec, sample = "N39") {
  ct <- summary(mod)$coefficients
  lapply(seq_len(nrow(ct)), function(i) {
    if (rownames(ct)[i] == "(Intercept)") return(NULL)
    data.frame(block = block, dv = dv, spec = spec, sample = sample, term = rownames(ct)[i],
               est = ct[i,1], se = ct[i,2], t = ct[i,3], p = ct[i,4], n = nobs(mod), stringsAsFactors = FALSE)
  }) %>% bind_rows()
}

res3[[length(res3)+1]] <- add_lm(lm(d_WindSh ~ z_WindCF * z_BaseIdeo, data = ld39),   "3A_LongDiff", "d_WindSh",   "WindCF * BaseIdeo")
res3[[length(res3)+1]] <- add_lm(lm(d_WindSh ~ z_WindCF * d_rps, data = ld39),        "3A_LongDiff", "d_WindSh",   "WindCF * d_RPS")
res3[[length(res3)+1]] <- add_lm(lm(log_Wind16 ~ z_WindCF * z_cirtLate, data = ld39), "3A_LongDiff", "log_Wind16", "WindCF * cirt_late")
res3[[length(res3)+1]] <- add_lm(lm(d_SolarSh ~ z_SolarCF * z_BaseIdeo, data = ld39), "3A_LongDiff", "d_SolarSh",  "SolarCF * BaseIdeo")
res3[[length(res3)+1]] <- add_lm(lm(d_SolarSh ~ z_SolarCF * d_rps, data = ld39),      "3A_LongDiff", "d_SolarSh",  "SolarCF * d_RPS")
res3[[length(res3)+1]] <- add_lm(lm(log_Sol16 ~ z_SolarCF * z_cirtLate, data = ld39), "3A_LongDiff", "log_Sol16",  "SolarCF * cirt_late")

# 3B. Panel Triple-Diff (Post2008 * Resource * Base_Ideology), with & without Urban controls & CA/NV drops
specs_3b <- list(
  list("log_Wind_MWh_pc", "z_WindCF",    "RegYr",       "All39",   d39, FALSE),
  list("log_Wind_MWh_pc", "z_WindCF",    "RegYr+Urban", "All39",   d39, TRUE),
  list("Gen_Wind_Share",  "z_WindCF",    "RegYr",       "All39",   d39, FALSE),
  list("Gen_Wind_Share",  "z_WindCF",    "RegYr+Urban", "All39",   d39, TRUE),
  list("log_Wind_MWh_pc", "z_WindCapPC", "RegYr",       "All39",   d39, FALSE),
  list("Gen_Solar_Share", "z_SolarCF",   "RegYr",       "All39",   d39, FALSE),
  list("Gen_Solar_Share", "z_SolarCF",   "RegYr+Urban", "All39",   d39, TRUE),
  list("log_Solar_Share", "z_SolarCF",   "RegYr+Urban", "All39",   d39, TRUE),
  list("log_Solar_Share", "z_SolarCF",   "RegYr+Urban", "NoCA",    filter(d39, State != "CA"), TRUE),
  list("log_Solar_Share", "z_SolarCF",   "RegYr+Urban", "NoCA_NV", filter(d39, !State %in% c("CA","NV")), TRUE),
  list("log_Solar_MWh_pc","z_SolarCF",   "RegYr+Urban", "NoCA_NV", filter(d39, !State %in% c("CA","NV")), TRUE)
)

for (s in specs_3b) {
  dv <- s[[1]]; rvar <- s[[2]]; sp_nm <- s[[3]]; samp_nm <- s[[4]]; df_s <- s[[5]]; add_urb <- s[[6]]
  rhs <- paste0("Post2008:", rvar, " + Post2008:z_Base_Ideo + Post2008:", rvar, ":z_Base_Ideo")
  if (add_urb) rhs <- paste0(rhs, " + Post2008:z_PctUrban + Post2008:", rvar, ":z_PctUrban")
  m <- feols(as.formula(paste0(dv, " ~ ", rhs, " | State + CensusRegion^Year")), data = df_s, vcov = ~State)
  ct <- coeftable(m)
  for (rn in rownames(ct)) {
    res3[[length(res3)+1]] <- data.frame(
      block = "3B_Panel_TripleDiff", dv = dv, spec = sp_nm, sample = samp_nm, term = rn,
      est = ct[rn,1], se = ct[rn,2], t = ct[rn,3], p = ct[rn,4], n = nobs(m), stringsAsFactors = FALSE
    )
  }
}

# 3C. Within-state Policy * Resource (comparing naive TWFE vs + Resource*Year FE!)
for (pair in list(
  c("Gen_Wind_Share",  "climate_irt_lag1", "z_WindCF"),
  c("log_Wind_MWh_pc", "climate_irt_lag1", "z_WindCapPC"),
  c("Gen_Wind_Share",  "RPS_lag1",         "z_WindCF"),
  c("Gen_Solar_Share", "RPS_lag1",         "z_SolarCF"),
  c("log_Solar_Share", "RPS_lag1",         "z_SolarCF"),
  c("Gen_Solar_Share", "climate_irt_lag1", "z_SolarCF")
)) {
  dv <- pair[1]; x <- pair[2]; rvar <- pair[3]
  m1 <- feols(as.formula(paste0(dv, " ~ ", x, " * ", rvar, " | State + Year")), data = d39, vcov = ~State)
  m2 <- feols(as.formula(paste0(dv, " ~ ", x, " * ", rvar, " + i(Year, ", rvar, ") | State + CensusRegion^Year")), data = d39, vcov = ~State)
  res3[[length(res3)+1]] <- mutate(get_term(m1, paste0(x, ":", rvar)), block = "3C_Policy_x_Resource", dv = dv, spec = "TWFE_Naive", sample = "All39")
  res3[[length(res3)+1]] <- mutate(get_term(m2, paste0(x, ":", rvar)), block = "3C_Policy_x_Resource", dv = dv, spec = "RegYr+ResYr", sample = "All39")
}

# 3D. Event-study trajectories (Year x Resource*Base_Ideology, ref=2000)
mw_es <- feols(log_Wind_MWh_pc ~ i(Year, z_WindCF, ref = 2000) + i(Year, z_Base_Ideo, ref = 2000) +
                 i(Year, WindIdeo, ref = 2000) | State + CensusRegion^Year, data = d39, vcov = ~State)
ms_es <- feols(log_Solar_Share ~ i(Year, z_SolarCF, ref = 2000) + i(Year, z_Base_Ideo, ref = 2000) +
                 i(Year, SolarIdeo, ref = 2000) + i(Year, z_PctUrban, ref = 2000) +
                 i(Year, SolarUrb, ref = 2000) | State + CensusRegion^Year, data = d39, vcov = ~State)

for (info in list(list(mw_es, "log_Wind_MWh_pc", "WindIdeo"), list(ms_es, "log_Solar_Share", "SolarIdeo"))) {
  ct <- coeftable(info[[1]])
  rows <- grep(info[[3]], rownames(ct))
  for (i in rows) {
    res3[[length(res3)+1]] <- data.frame(
      block = "3D_EventStudy", dv = info[[2]], spec = "RegYr_ref2000", sample = "All39",
      term = rownames(ct)[i], est = ct[i,1], se = ct[i,2], t = ct[i,3], p = ct[i,4], n = nobs(info[[1]]),
      stringsAsFactors = FALSE
    )
  }
}

df_res3 <- bind_rows(res3) %>% select(block, dv, spec, sample, term, est, se, t, p, n)
write.csv(df_res3, file.path(out_dir, "hunt3_nrel_wind_solar_results.csv"), row.names = FALSE)

# ==============================================================================
# PART 4: MANUFACTURING & LABOR UNIONS MODERATING POLARIZATION
# ==============================================================================
res4 <- list()

# 4A. Polarization * Mfg vs Polarization * Union across progressive FE + Base_Ideology controls
for (dv in c("climate_irt", "RPS_binding", "Pol_CleanBinaryCount_Balanced", "Pol_MandateCount", "EERS_target", "GasTax")) {
  # Manufacturing
  m_m1 <- feols(as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Mfg | State + Year")), data = d, vcov = ~State)
  m_m2 <- feols(as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Mfg + i(Year, z_Base_Mfg) | State + CensusRegion^Year")), data = d, vcov = ~State)
  m_m3 <- feols(as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year")), data = d, vcov = ~State)
  # Unions (dead-end audit!)
  m_u1 <- feols(as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Union | State + Year")), data = d, vcov = ~State)
  m_u3 <- feols(as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Union + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Union) + i(Year, z_Base_Ideo) | State + CensusRegion^Year")), data = d, vcov = ~State)

  res4[[length(res4)+1]] <- mutate(get_term(m_m1, "Polarization_lag1:z_Base_Mfg"),   block = "4A_Pol_x_Mfg",   dv = dv, spec = "TWFE",                  sample = "All40")
  res4[[length(res4)+1]] <- mutate(get_term(m_m2, "Polarization_lag1:z_Base_Mfg"),   block = "4A_Pol_x_Mfg",   dv = dv, spec = "RegYr+MfgYr",           sample = "All40")
  res4[[length(res4)+1]] <- mutate(get_term(m_m3, "Polarization_lag1:z_Base_Mfg"),   block = "4A_Pol_x_Mfg",   dv = dv, spec = "RegYr+MfgYr+IdeoIntYr", sample = "All40")
  res4[[length(res4)+1]] <- mutate(get_term(m_u1, "Polarization_lag1:z_Base_Union"), block = "4A_Pol_x_Union", dv = dv, spec = "TWFE",                  sample = "All40")
  res4[[length(res4)+1]] <- mutate(get_term(m_u3, "Polarization_lag1:z_Base_Union"), block = "4A_Pol_x_Union", dv = dv, spec = "RegYr+UnionYr+IdeoIntYr", sample = "All40")
}

# 4B. 6-way simultaneous horse-race
for (dv in c("climate_irt", "RPS_binding", "Pol_CleanBinaryCount_Balanced", "Pol_MandateCount")) {
  m_hr <- feols(as.formula(paste0(
    dv, " ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + Polarization_lag1:z_Base_Coal + ",
    "Polarization_lag1:z_Base_Union + Polarization_lag1:z_PctUrban + Polarization_lag1:EverDeregulated + ",
    "i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) + i(Year, z_Base_Coal) | State + CensusRegion^Year"
  )), data = d, vcov = ~State)
  ct <- coeftable(m_hr)
  for (rn in grep("Polarization_lag1:", rownames(ct), value = TRUE)) {
    res4[[length(res4)+1]] <- data.frame(
      block = "4B_6Way_HorseRace", dv = dv, spec = "6Way_RegYr_Trends", sample = "All40",
      term = rn, est = ct[rn,1], se = ct[rn,2], t = ct[rn,3], p = ct[rn,4], n = nobs(m_hr),
      stringsAsFactors = FALSE
    )
  }
}

# 4C. Subgroup slopes by Mfg Tertile & Lead-lag & Real outcomes check
for (dv in c("climate_irt", "RPS_binding", "EERS_target", "Pol_MandateCount", "Pol_CleanBinaryCount_Balanced")) {
  for (g in levels(d$Mfg_Tert)) {
    m <- feols(as.formula(paste0(dv, " ~ Polarization_lag1 | State + Year")), data = filter(d, Mfg_Tert == g), vcov = ~State)
    res4[[length(res4)+1]] <- mutate(get_term(m, "^Polarization_lag1$", paste0("Polarization_lag1 (", g, ")")),
                                     block = "4C_Mfg_Tertiles", dv = dv, spec = "State + Year", sample = g)
  }
}

for (dv in c("climate_irt", "RPS_binding")) {
  m_ll <- feols(as.formula(paste0(dv, " ~ Polarization_lag1*z_Base_Mfg + Polarization_lead1*z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year")),
                data = d, vcov = ~State)
  res4[[length(res4)+1]] <- mutate(get_term(m_ll, "Polarization_lag1:z_Base_Mfg"), block = "4D_LeadLag", dv = dv, spec = "RegYr+Trends+Lead1", sample = "All40")
  res4[[length(res4)+1]] <- mutate(get_term(m_ll, "z_Base_Mfg:Polarization_lead1"), block = "4D_LeadLag", dv = dv, spec = "RegYr+Trends+Lead1", sample = "All40")
}

for (dv in c("log_EPC", "log_Elec_CO2_pc", "log_NonElec_CO2_pc", "EnergyIntensity_kBtu_per_2012USD",
             "Elec_CarbonIntensity_t_per_MWh", "Gen_Coal_Share", "Gen_WindSolar_Share")) {
  m_ro <- feols(as.formula(paste0(dv, " ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year")),
                data = d, vcov = ~State)
  res4[[length(res4)+1]] <- mutate(get_term(m_ro, "Polarization_lag1:z_Base_Mfg"), block = "4E_Real_Outcomes", dv = dv, spec = "RegYr+MfgYr+IdeoIntYr", sample = "All40")
}

df_res4 <- bind_rows(res4) %>% select(block, dv, spec, sample, term, est, se, t, p, n)
write.csv(df_res4, file.path(out_dir, "hunt3_labor_mfg_results.csv"), row.names = FALSE)

# ==============================================================================
# PART 5: MASTER CANDIDATES SUMMARY + 40-STATE LOSO AUDIT
# ==============================================================================
loso_specs <- list(
  list("C1_Mfg_Polarization_RPS",
       "Polarization x Manufacturing -> RPS_binding",
       d, RPS_binding ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
       "Polarization_lag1:z_Base_Mfg"),
  list("C1_Mfg_Polarization_CIRT",
       "Polarization x Manufacturing -> climate_irt",
       d, climate_irt ~ Polarization_lag1 * z_Base_Mfg + Polarization_lag1:z_Base_Ideo + i(Year, z_Base_Mfg) + i(Year, z_Base_Ideo) | State + CensusRegion^Year,
       "Polarization_lag1:z_Base_Mfg"),
  list("C2_Wind_RedState_Post2008",
       "Post2008 x WindCF x Base_Ideology -> log(1+Wind_MWh_pc)",
       d39, log_Wind_MWh_pc ~ Post2008:z_WindCF + Post2008:z_Base_Ideo + Post2008:z_WindCF:z_Base_Ideo | State + CensusRegion^Year,
       "z_WindCF:z_Base_Ideo"),
  list("C2_Solar_BlueState_Post2008_UrbanCtrl",
       "Post2008 x SolarCF x Base_Ideology (+Urban ctrl) -> Gen_Solar_Share",
       d39, Gen_Solar_Share ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_SolarCF:z_Base_Ideo + Post2008:z_PctUrban + Post2008:z_SolarCF:z_PctUrban | State + CensusRegion^Year,
       "z_SolarCF:z_Base_Ideo"),
  list("C2_Solar_BlueState_LogShare_NoCANV",
       "Post2008 x SolarCF x Base_Ideology (Drop CA,NV) -> log(1+Solar_Share)",
       filter(d39, !State %in% c("CA","NV")), log_Solar_Share ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_SolarCF:z_Base_Ideo + Post2008:z_PctUrban + Post2008:z_SolarCF:z_PctUrban | State + CensusRegion^Year,
       "z_SolarCF:z_Base_Ideo"),
  list("C3_Coal_Ideology_CIRT",
       "Ideology x Coal Endowment -> climate_irt",
       d, climate_irt ~ Ideology_lag1 * z_Base_Coal + Ideology_lag1:z_Base_Ideo + i(Year, z_Base_Coal) | State + CensusRegion^Year,
       "Ideology_lag1:z_Base_Coal"),
  list("C4_Dereg_Insulates_Wind",
       "UnifiedRep x EverDeregulated -> Gen_Wind_Share",
       d, Gen_Wind_Share ~ UnifiedRep_lag1 * EverDeregulated | State + CensusRegion^Year + EverDeregulated^Year,
       "UnifiedRep_lag1:EverDeregulated"),
  list("C4_HighIPP_RPS_Coal",
       "RPS x High_IPP_2016 -> Gen_Coal_Share",
       d, Gen_Coal_Share ~ RPS_lag1 * High_IPP_2016 | State + CensusRegion^Year + High_IPP_2016^Year,
       "RPS_lag1:High_IPP_2016")
)

cand_rows <- lapply(loso_specs, function(sp) {
  m_full <- feols(sp[[4]], data = sp[[3]], vcov = ~State)
  r_full <- get_term(m_full, sp[[5]])
  l_res  <- run_loso(sp[[3]], sp[[4]], sp[[5]])
  cbind(data.frame(candidate_id = sp[[1]], description = sp[[2]], stringsAsFactors = FALSE),
        r_full[, c("est", "se", "t", "p", "n")], l_res)
})
df_cands <- bind_rows(cand_rows)
write.csv(df_cands, file.path(out_dir, "hunt3_candidates_summary.csv"), row.names = FALSE)

cat("\n=== HUNT 3 MASTER CANDIDATES SUMMARY (DISCOVERY ONLY, N=40 STATES, 1998-2016) ===\n")
print(df_cands %>% mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE)
cat("\nSaved 6 CSV files to:", out_dir, "\n")
