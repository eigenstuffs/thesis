#!/usr/bin/env Rscript
# ==============================================================================
# AWH Wave-2 Hunter 8 - Phase 3: Referee-Grade Stress Audits on Top Candidates
# STRICTLY discovery sample only (in_discovery == TRUE: 40 states, 1998-2016, N=760)
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 140)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir   <- file.path(repo_root, "awh/outputs")

df <- readRDS(file.path(repo_root, "awh/data_cache/master_panel_v2.rds")) %>%
  filter(in_discovery == TRUE) %>%
  arrange(State, Year)

stopifnot(nrow(df) == 760L, n_distinct(df$State) == 40L, min(df$Year) == 1998L, max(df$Year) == 2016L)

df <- df %>%
  mutate(
    Solar_Com_pc_MMBtu   = Solar_Com_BBtu / Pop_Thousands,
    asinh_Solar_Res_pc   = asinh(Solar_Res_pc_MMBtu),
    asinh_Solar_Dist_pc  = asinh(Solar_Dist_pc_MMBtu),
    asinh_Solar_Util_pc  = asinh(Solar_Util_pc_MMBtu),
    NetElecFlow_pc_MMBtu = NetElecFlow_ELISB_BBtu / Pop_Thousands,
    log_Elec_Res_pc      = log(Elec_Res_pc_MMBtu),
    log_Elec_Ind_pc      = log(Elec_Ind_pc_MMBtu),
    log_Gas_Res_pc       = log(Gas_Res_pc_MMBtu),
    log_Gas_Ind_pc       = log(Gas_Ind_pc_MMBtu),
    log_Res_pc           = log(Res_pc_MMBtu),
    log_MotorGas_pc      = log(MotorGas_pc_MMBtu),
    log_Diesel_pc        = log(Diesel_pc_MMBtu),
    log_Price_Elec_Res   = log(Price_Elec_Res),
    log_Price_Gas_Ind    = ifelse(Price_Gas_Ind > 0, log(Price_Gas_Ind), NA_real_),
    log_Price_MotorGas   = log(Price_MotorGas),
    log_RealGDP_pc       = log(RealGDPPerCapita_2012USD),
    Post2011             = as.integer(Year >= 2011L)
  ) %>%
  group_by(State) %>%
  mutate(
    Base_GasTax_98       = mean(GasTax[Year <= 1999], na.rm = TRUE),
    Base_Solar_Res_00    = mean(Solar_Res_pc_MMBtu[Year <= 2000], na.rm = TRUE),
    Base_PRes_06         = mean(Price_Elec_Res[Year %in% 2004:2006], na.rm = TRUE),
    Base_Cult_06         = mean(mass_cult_con_est[Year %in% 2004:2006], na.rm = TRUE),
    Base_Econ_06         = mean(mass_econ_con_est[Year %in% 2004:2006], na.rm = TRUE),
    Base_Ideo_06         = mean(Ideology[Year %in% 2004:2006], na.rm = TRUE),
    Base_CIRT_06         = mean(climate_irt[Year %in% 2004:2006], na.rm = TRUE),
    d_GasTax             = GasTax - lag(GasTax, 1),
    d_log_MotorGas_pc    = log_MotorGas_pc - lag(log_MotorGas_pc, 1),
    d_log_Price_MG       = log_Price_MotorGas - lag(log_Price_MotorGas, 1),
    d_log_GDP_pc         = log_RealGDP_pc - lag(log_RealGDP_pc, 1),
    d_CDD_z              = CDD_z - lag(CDD_z, 1),
    d_HDD_z              = HDD_z - lag(HDD_z, 1),
    GasTax_Hike          = as.integer(!is.na(d_GasTax) & d_GasTax > 0.02),
    across(
      c(GasTax, log_Price_Elec_Res, log_Price_Gas_Ind, log_Price_MotorGas,
        w4_electric_decoupling_21, EERS_target, w_ee_21, climate_irt, RPS_binding),
      list(L1 = ~lag(.x, 1), L2 = ~lag(.x, 2), L3 = ~lag(.x, 3),
           F1 = ~lead(.x, 1), F2 = ~lead(.x, 2)),
      .names = "{.col}_{.fn}"
    )
  ) %>%
  ungroup()

# ==============================================================================
# AUDIT 1: GASTAX REAL-EROSION TRAP, DISCRETE HIKES, FIRST-DIFFS, & 2SLS IV LOSO
# ==============================================================================
cat("======================================================================\n")
cat("AUDIT 1: GAS TAX REAL-EROSION TRAP, DISCRETE HIKES, FD, AND IV LOSO\n")
cat("======================================================================\n")

# Inspect large GasTax jumps (legislated hikes!)
cat("--- 1.1 Legislated GasTax jumps (d_GasTax > 0.02) in discovery ---\n")
hikes <- df %>% filter(d_GasTax > 0.02) %>% select(State, Year, GasTax, d_GasTax, Price_MotorGas, d_log_Price_MG, d_log_MotorGas_pc)
print(hikes, n = 40)
cat("Total legislated hikes > +$0.02:", nrow(hikes), "across", n_distinct(hikes$State), "states.\n")

# Test whether GasTax survives Base_GasTax_98:i(Year) (kills CPI erosion artifact!),
# first differences, discrete hikes, and Ethanol_Share control!
m_gt_base     <- feols(log_MotorGas_pc ~ GasTax + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, data = df, vcov = ~State)
m_gt_cpi      <- feols(log_MotorGas_pc ~ GasTax + Base_GasTax_98:i(Year) + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, data = df, vcov = ~State)
m_gt_eth      <- feols(log_MotorGas_pc ~ GasTax + Ethanol_Share_MotorFuel + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year, data = df, vcov = ~State)
m_gt_fd       <- feols(d_log_MotorGas_pc ~ d_GasTax + d_log_GDP_pc + d_CDD_z + d_HDD_z | CensusRegion^Year, data = df, vcov = ~State)
m_gt_fd_fs    <- feols(d_log_Price_MG ~ d_GasTax + d_log_GDP_pc + d_CDD_z + d_HDD_z | CensusRegion^Year, data = df, vcov = ~State)
m_gt_fd_l1    <- feols(d_log_MotorGas_pc ~ d_GasTax + lag(d_GasTax, 1) + d_log_GDP_pc + d_CDD_z + d_HDD_z | CensusRegion^Year, data = df %>% group_by(State) %>% mutate(d_GasTax_L1 = lag(d_GasTax, 1)) %>% ungroup(), vcov = ~State)
# Check cumulative 2-year difference
df_2yr <- df %>%
  group_by(State) %>%
  mutate(
    d2_log_MG = log_MotorGas_pc - lag(log_MotorGas_pc, 2),
    d2_GasTax = GasTax - lag(GasTax, 2),
    d2_log_GDP = log_RealGDP_pc - lag(log_RealGDP_pc, 2)
  ) %>% ungroup()
m_gt_d2 <- feols(d2_log_MG ~ d2_GasTax + d2_log_GDP | CensusRegion^Year, data = df_2yr, vcov = ~State)
m_gt_d2_st <- feols(d2_log_MG ~ d2_GasTax + d2_log_GDP | State + CensusRegion^Year, data = df_2yr, vcov = ~State)

cat("\n--- 1.2 GasTax Anti-CPI-Erosion & First-Difference Checks ---\n")
print(etable(m_gt_base, m_gt_cpi, m_gt_eth, m_gt_fd, m_gt_fd_fs, m_gt_d2, m_gt_d2_st,
             keep = c("GasTax", "d_GasTax", "d2_GasTax", "Ethanol")))

# Test 2SLS IV across FE specs + Base_GasTax_98:i(Year) + 40-state LOSO!
m_iv_twfe  <- feols(log_MotorGas_pc ~ log_RealGDP_pc + CDD_z + HDD_z | State + Year | log_Price_MotorGas ~ GasTax, data = df, vcov = ~State)
m_iv_regyr <- feols(log_MotorGas_pc ~ log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year | log_Price_MotorGas ~ GasTax, data = df, vcov = ~State)
m_iv_cpi   <- feols(log_MotorGas_pc ~ Base_GasTax_98:i(Year) + log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year | log_Price_MotorGas ~ GasTax, data = df, vcov = ~State)
m_iv_trend <- feols(log_MotorGas_pc ~ log_RealGDP_pc + CDD_z + HDD_z | State[Year] + Year | log_Price_MotorGas ~ GasTax, data = df, vcov = ~State)
cat("\n--- 1.3 GasTax 2SLS IV Across Specs ---\n")
print(etable(m_iv_twfe, m_iv_regyr, m_iv_cpi, m_iv_trend, keep = "log_Price_MotorGas"))
cat("First-stage F stats: TWFE =", round(fitstat(m_iv_twfe, "ivf")$ivf1$stat, 1),
    "| RegYr =", round(fitstat(m_iv_regyr, "ivf")$ivf1$stat, 1),
    "| RegYr+BaseCPI =", round(fitstat(m_iv_cpi, "ivf")$ivf1$stat, 1),
    "| StTrend =", round(fitstat(m_iv_trend, "ivf")$ivf1$stat, 1), "\n")

loso_iv <- map_dfr(unique(df$State), function(s) {
  m <- feols(log_MotorGas_pc ~ log_RealGDP_pc + CDD_z + HDD_z | State + CensusRegion^Year | log_Price_MotorGas ~ GasTax,
             data = filter(df, State != s), vcov = ~State)
  ct <- coeftable(m)
  tibble(dropped = s, b = ct["fit_log_Price_MotorGas", 1], se = ct["fit_log_Price_MotorGas", 2],
         p = ct["fit_log_Price_MotorGas", 4], fstat = fitstat(m, "ivf")$ivf1$stat)
})
cat("40-State LOSO on GasTax 2SLS IV (RegYr): b in [", round(min(loso_iv$b), 3), ",", round(max(loso_iv$b), 3),
    "] | max_p =", signif(max(loso_iv$p), 4), "(worst =", loso_iv$dropped[which.max(loso_iv$p)],
    ") | min_F =", round(min(loso_iv$fstat), 1), "\n")
write_csv(loso_iv, file.path(out_dir, "hunt8_p3_gastax_iv_loso.csv"))

# ==============================================================================
# AUDIT 2: RESIDENTIAL ELECTRICITY DEMAND (DYNAMIC PROFILE & EQUIVALENCE BOUNDS)
# ==============================================================================
cat("\n======================================================================\n")
cat("AUDIT 2: RESIDENTIAL ELECTRICITY PRICE DYNAMIC PROFILE & EFFICIENCY MDEs\n")
cat("======================================================================\n")

m_er_dyn <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_L2 + log_Price_Elec_Res_L1 + log_Price_Elec_Res + log_Price_Elec_Res_F1 + log_Price_Elec_Res_F2 + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
m_er_noc <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_L1 | State + CensusRegion^Year, data = df, vcov = ~State)
m_er_reg <- feols(log_Elec_Res_pc ~ log_Price_Elec_Res_L1 * EverDeregulated + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
# Check that odd electric_decoupling -> log_Gas_Res_pc finding with lead-lag!
m_gd_dyn <- feols(log_Gas_Res_pc ~ w4_electric_decoupling_21_L2 + w4_electric_decoupling_21_L1 + w4_electric_decoupling_21 + w4_electric_decoupling_21_F1 + w4_electric_decoupling_21_F2 + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df, vcov = ~State)
print(etable(m_er_dyn, m_er_noc, m_er_reg, m_gd_dyn))

# Clean side-by-side table of Standardized & Natural-Unit Effects + 95% CIs (Prices vs Mandates)
std_vars <- c("log_Price_Elec_Res_L1", "EERS_target_L1", "w4_electric_decoupling_21_L1",
              "w_ee_21_L1", "climate_irt_L1", "RPS_binding_L1")
pm_tbl <- map_dfr(std_vars, function(v) {
  sd_v <- sd(df[[v]], na.rm = TRUE)
  m_ry <- feols(as.formula(sprintf("log_Elec_Res_pc ~ %s + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year", v)), data = df, vcov = ~State)
  m_tr <- feols(as.formula(sprintf("log_Elec_Res_pc ~ %s + CDD_z + HDD_z + log_RealGDP_pc | State[Year] + Year", v)), data = df, vcov = ~State)
  b1 <- coef(m_ry)[v]; se1 <- se(m_ry)[v]; p1 <- pvalue(m_ry)[v]
  b2 <- coef(m_tr)[v]; se2 <- se(m_tr)[v]; p2 <- pvalue(m_tr)[v]
  tibble(
    predictor = v, sd_x = round(sd_v, 4),
    b_regyr = b1, se_regyr = se1, p_regyr = p1,
    pct_per_1sd_regyr = 100 * b1 * sd_v,
    ci_lo_1sd_regyr = 100 * (b1 - 1.96 * se1) * sd_v,
    ci_hi_1sd_regyr = 100 * (b1 + 1.96 * se1) * sd_v,
    pct_per_1sd_trend = 100 * b2 * sd_v,
    p_trend = p2
  )
})
cat("\n--- 2.2 Standardized 1-SD Effects & 95% CIs on Residential Electricity (log_Elec_Res_pc) ---\n")
print(pm_tbl, width = 200)
write_csv(pm_tbl, file.path(out_dir, "hunt8_p3_prices_vs_mandates_elec.csv"))

# ==============================================================================
# AUDIT 3: PANEL TRIPLE-DIFF FOR TWO POLITICAL ECONOMIES OF SOLAR + YEAR-BY-YEAR SLOPES
# ==============================================================================
cat("\n======================================================================\n")
cat("AUDIT 3: PANEL TRIPLE-DIFF (DISTRIBUTED VS UTILITY SOLAR) & YEAR-BY-YEAR SLOPES\n")
cat("======================================================================\n")

# Restrict to 39 contiguous states (non-NA NREL)
df39 <- df %>%
  filter(!is.na(NREL_Solar_MeanCF)) %>%
  mutate(
    z_Sun    = as.numeric(scale(NREL_Solar_MeanCF)),
    z_PRes06 = as.numeric(scale(Base_PRes_06)),
    z_Cult06 = as.numeric(scale(Base_Cult_06)),
    z_Econ06 = as.numeric(scale(Base_Econ_06)),
    z_Ideo06 = as.numeric(scale(Base_Ideo_06)),
    z_CIRT06 = as.numeric(scale(Base_CIRT_06)),
    # Normalize each solar series by its 2016 cross-state SD (so levels/asinh are directly comparable!)
    asinh_Dist_std = asinh_Solar_Dist_pc / sd(asinh_Solar_Dist_pc[Year == 2016]),
    asinh_Res_std  = asinh_Solar_Res_pc  / sd(asinh_Solar_Res_pc[Year == 2016]),
    asinh_Util_std = asinh_Solar_Util_pc / sd(asinh_Solar_Util_pc[Year == 2016])
  )

# Panel stacked 2006-2016 (PV boom era, avoids 1998-2005 FL solar thermal decline!)
stack_panel_06 <- bind_rows(
  df39 %>% filter(Year >= 2006) %>% mutate(Type = "Dist", IsDist = 1L, y_std = asinh_Dist_std),
  df39 %>% filter(Year >= 2006) %>% mutate(Type = "Util", IsDist = 0L, y_std = asinh_Util_std)
) %>%
  mutate(StateType = paste(State, Type, sep = "_"))

# Triple-Diff: State^Type FE + Year^Type FE (and CensusRegion^Year^Type FE!)
m_ddd1 <- feols(y_std ~ Post2011:z_Sun + Post2011:z_PRes06 + Post2011:z_Cult06 + Post2011:z_CIRT06 +
                  IsDist:Post2011:z_Sun + IsDist:Post2011:z_PRes06 + IsDist:Post2011:z_Cult06 + IsDist:Post2011:z_CIRT06
                | StateType + Year^Type, data = stack_panel_06, vcov = ~State)

m_ddd2 <- feols(y_std ~ Post2011:z_Sun + Post2011:z_PRes06 + Post2011:z_Cult06 + Post2011:z_CIRT06 +
                  IsDist:Post2011:z_Sun + IsDist:Post2011:z_PRes06 + IsDist:Post2011:z_Cult06 + IsDist:Post2011:z_CIRT06
                | StateType + CensusRegion^Year^Type, data = stack_panel_06, vcov = ~State)

m_ddd3 <- feols(y_std ~ Post2011:z_Sun + Post2011:z_PRes06 + Post2011:z_Ideo06 +
                  IsDist:Post2011:z_Sun + IsDist:Post2011:z_PRes06 + IsDist:Post2011:z_Ideo06
                | StateType + Year^Type, data = stack_panel_06, vcov = ~State)

# Placebo pre-trend check: 1998-2007 with fake cutoff Post2003!
stack_panel_pre <- bind_rows(
  df39 %>% filter(Year <= 2007) %>% mutate(Type = "Dist", IsDist = 1L, y_std = asinh_Dist_std, PostFake = as.integer(Year >= 2003L)),
  df39 %>% filter(Year <= 2007) %>% mutate(Type = "Util", IsDist = 0L, y_std = asinh_Util_std, PostFake = as.integer(Year >= 2003L))
) %>%
  mutate(StateType = paste(State, Type, sep = "_"))

m_ddd_placebo <- feols(y_std ~ PostFake:z_Sun + PostFake:z_PRes06 + PostFake:z_Cult06 + PostFake:z_CIRT06 +
                         IsDist:PostFake:z_Sun + IsDist:PostFake:z_PRes06 + IsDist:PostFake:z_Cult06 + IsDist:PostFake:z_CIRT06
                       | StateType + Year^Type, data = stack_panel_pre, vcov = ~State)

cat("--- 3.1 Panel Triple-Diff (2006-2016 PV Crash vs 1998-2007 Pre-Boom Placebo) ---\n")
print(etable(m_ddd1, m_ddd2, m_ddd3, m_ddd_placebo))

# 39-state LOSO on Triple-Diff (m_ddd1)
loso_ddd <- map_dfr(unique(df39$State), function(s) {
  ms <- feols(y_std ~ Post2011:z_Sun + Post2011:z_PRes06 + Post2011:z_Cult06 + Post2011:z_CIRT06 +
                IsDist:Post2011:z_Sun + IsDist:Post2011:z_PRes06 + IsDist:Post2011:z_Cult06 + IsDist:Post2011:z_CIRT06
              | StateType + Year^Type, data = filter(stack_panel_06, State != s), vcov = ~State)
  ct <- coeftable(ms)
  tibble(
    dropped = s,
    b_Sun = ct["Post2011:z_Sun:IsDist", 1], p_Sun = ct["Post2011:z_Sun:IsDist", 4],
    b_PRes = ct["Post2011:z_PRes06:IsDist", 1], p_PRes = ct["Post2011:z_PRes06:IsDist", 4],
    b_Cult = ct["Post2011:z_Cult06:IsDist", 1], p_Cult = ct["Post2011:z_Cult06:IsDist", 4]
  )
})
cat("\n--- 3.2 39-State LOSO on Panel Triple-Diff (m_ddd1) ---\n")
loso_ddd %>%
  summarise(
    Sun_minb = min(b_Sun), Sun_maxb = max(b_Sun), Sun_maxp = max(p_Sun), Sun_worst = dropped[which.max(p_Sun)],
    PRes_minb = min(b_PRes), PRes_maxb = max(b_PRes), PRes_maxp = max(p_PRes), PRes_worst = dropped[which.max(p_PRes)],
    Cult_minb = min(b_Cult), Cult_maxb = max(b_Cult), Cult_maxp = max(p_Cult), Cult_worst = dropped[which.max(p_Cult)]
  ) %>% print(width = 200)
write_csv(loso_ddd, file.path(out_dir, "hunt8_p3_solar_ddd_loso.csv"))

# Year-by-year partial slopes (relative to 2006) for Distributed vs Utility Solar!
m_es_dist <- feols(asinh_Dist_std ~ i(Year, z_Sun, ref = 2006) + i(Year, z_PRes06, ref = 2006) + i(Year, z_Cult06, ref = 2006) | State + Year, data = df39, vcov = ~State)
m_es_util <- feols(asinh_Util_std ~ i(Year, z_Sun, ref = 2006) + i(Year, z_PRes06, ref = 2006) + i(Year, z_Cult06, ref = 2006) | State + Year, data = df39, vcov = ~State)

es_tbl <- bind_rows(
  as_tibble(coeftable(m_es_dist), rownames = "term") %>% mutate(tech = "Distributed"),
  as_tibble(coeftable(m_es_util), rownames = "term") %>% mutate(tech = "Utility")
)
colnames(es_tbl)[2:5] <- c("b", "se", "t", "p")
es_tbl <- es_tbl %>%
  mutate(
    Year = as.integer(str_extract(term, "\\d{4}")),
    pred = str_extract(term, "z_[A-Za-z0-9]+")
  )
write_csv(es_tbl, file.path(out_dir, "hunt8_p3_solar_event_slopes.csv"))

cat("\n--- 3.3 Year-by-Year Event Slopes (ref = 2006) for 2000, 2004, 2008, 2010, 2012, 2014, 2016 ---\n")
es_tbl %>%
  filter(Year %in% c(2000, 2004, 2008, 2010, 2012, 2014, 2016)) %>%
  select(tech, pred, Year, b, se, p) %>%
  pivot_wider(names_from = tech, values_from = c(b, p)) %>%
  arrange(pred, Year) %>%
  print(n = 30)

# ==============================================================================
# AUDIT 4: ELISB x EverDeregulated CHECK (DOES LEAKAGE ONLY HAPPEN IN DEREGULATED STATES?)
# ==============================================================================
cat("\n======================================================================\n")
cat("AUDIT 4: ELISB x EverDeregulated INTERACTION CHECK (39 CONTIGUOUS STATES)\n")
cat("======================================================================\n")
df_c48 <- filter(df, State != "AK")
m_el_ed1 <- feols(NetElecImport_Share_ELISB ~ climate_irt_L1 * EverDeregulated + CDD_z + HDD_z + log_RealGDP_pc | State + Year, data = df_c48, vcov = ~State)
m_el_ed2 <- feols(NetElecImport_Share_ELISB ~ climate_irt_L1 * EverDeregulated + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df_c48, vcov = ~State)
m_el_ed3 <- feols(NetElecImport_Share_ELISB ~ climate_irt_L1 * EverDeregulated + CDD_z + HDD_z + log_RealGDP_pc | State[Year] + Year, data = df_c48, vcov = ~State)
m_el_ed4 <- feols(NetElecFlow_pc_MMBtu ~ climate_irt_L1 * EverDeregulated + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df_c48, vcov = ~State)
m_el_ed5 <- feols(NetElecImport_Share_ELISB ~ RPS_binding_L1 * EverDeregulated + CDD_z + HDD_z + log_RealGDP_pc | State + CensusRegion^Year, data = df_c48, vcov = ~State)
print(etable(m_el_ed1, m_el_ed2, m_el_ed3, m_el_ed4, m_el_ed5))

cat("\n=== PHASE 3 AUDIT COMPLETE ===\n")
