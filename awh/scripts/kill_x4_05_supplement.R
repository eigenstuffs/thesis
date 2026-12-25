#!/usr/bin/env Rscript
# Kill-Tester X4 - Supplementary Checks:
# 1. Exact 48/48 LOSO, 4/4 LORO, B=500 RI, sensemakr for X4a Main Effect on log1p_Wind_MWh_pc (with Area control!)
# 2. Exact joint Wald F-test for PACE SunAb pre-trends (t = -4, -3, -2) across log1p, asinh100, ComShare, PPML!

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999)
set.seed(405)

wt_root   <- getwd()
data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
raw_dir   <- file.path(data_root, "repo_data")
out_dir   <- file.path(wt_root, "awh/outputs")

holdout <- read_csv(file.path(wt_root, "awh/logs/holdout_split.csv"), show_col_types = FALSE)
hold_states <- holdout %>% filter(holdout_state) %>% pull(State)
nrel48  <- read_csv(file.path(out_dir, "kill_x4_nrel_48states.csv"), show_col_types = FALSE)
borders <- read_csv(file.path(data_root, "state_borders.csv"), show_col_types = FALSE)
panel   <- readRDS(file.path(data_root, "master_panel_v2.rds")) %>%
  select(-any_of("holdout_state")) %>%
  mutate(holdout_state = State %in% hold_states) %>%
  arrange(State, Year)

# ------------------------------------------------------------------------------
# 1. X4a Main Effect Stress Battery on log1p_Wind_MWh_pc (Full 48, 1998-2020)
# ------------------------------------------------------------------------------
base2000 <- panel %>% filter(Year == 2000) %>% select(State, Pop_2000 = Pop_Thousands)
nrel_m <- nrel48 %>%
  left_join(base2000, by = "State") %>%
  mutate(
    log_Area_sqkm              = log(State_Area_sqkm),
    log_Pop_2000               = log(Pop_2000),
    log1p_Wind_GW_EliteCF      = log1p(Wind_GW_EliteCF),
    log1p_Wind_GW_Elite_Near15 = log1p(Wind_GW_EliteCF_Near15)
  ) %>%
  mutate(across(c(Wind_CF_Mean, log_Area_sqkm, log_Pop_2000, log1p_Wind_GW_EliteCF, log1p_Wind_GW_Elite_Near15),
                ~as.numeric(scale(.x)), .names = "z_{.col}"))

p48 <- panel %>%
  inner_join(nrel_m %>% select(-CensusRegion, -holdout_state), by = "State") %>%
  mutate(Post2008 = as.integer(Year >= 2008), log1p_Wind_MWh_pc = log1p(Gen_Wind_MWh_pc))

bp107 <- bind_rows(
  borders %>% transmute(PairID, State = State1),
  borders %>% transmute(PairID, State = State2)
) %>% inner_join(p48, by = "State", relationship = "many-to-many")

cs20 <- p48 %>% filter(Year == 2020)
states48 <- sort(unique(p48$State))
regions4 <- sort(unique(p48$CensusRegion))

get_ct <- function(mod, pat) {
  ct <- as.data.frame(coeftable(mod)) %>% rownames_to_column("term")
  r <- ct %>% filter(grepl(pat, term))
  list(est = as.numeric(r$Estimate[1]), se = as.numeric(r$`Std. Error`[1]),
       t = as.numeric(r$`t value`[1]), p = as.numeric(r$`Pr(>|t|)`[1]))
}

loso_mwh <- map_dfr(states48, function(st) {
  m_cs   <- lm(log1p_Wind_MWh_pc ~ z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean + z_log_Pop_2000 + z_log_Area_sqkm, data = cs20 %>% filter(State != st))
  m_pan  <- feols(log1p_Wind_MWh_pc ~ z_log1p_Wind_GW_Elite_Near15:Post2008 + z_Wind_CF_Mean:Post2008 + z_log_Pop_2000:Post2008 + z_log_Area_sqkm:Post2008 | State + CensusRegion^Year, data = p48 %>% filter(State != st), vcov = ~State, notes = FALSE)
  m_bp   <- feols(log1p_Wind_MWh_pc ~ z_log1p_Wind_GW_Elite_Near15:Post2008 + z_Wind_CF_Mean:Post2008 + z_log_Pop_2000:Post2008 + z_log_Area_sqkm:Post2008 | State + PairID^Year, data = bp107 %>% filter(State != st), vcov = ~State + PairID, notes = FALSE)
  c_pan <- get_ct(m_pan, "z_log1p_Wind_GW_Elite_Near15")
  c_bp  <- get_ct(m_bp,  "z_log1p_Wind_GW_Elite_Near15")
  bind_rows(
    tibble(test="LOSO48", spec="CS2020_MWhpc_CtrlArea", dropped=st,
           est=summary(m_cs)$coefficients["z_log1p_Wind_GW_Elite_Near15",1],
           t_stat=summary(m_cs)$coefficients["z_log1p_Wind_GW_Elite_Near15",3],
           p_val=summary(m_cs)$coefficients["z_log1p_Wind_GW_Elite_Near15",4]),
    tibble(test="LOSO48", spec="Panel48_MWhpc_CtrlArea", dropped=st, est=c_pan$est, t_stat=c_pan$t, p_val=c_pan$p),
    tibble(test="LOSO48", spec="BP107_MWhpc_CtrlArea",   dropped=st, est=c_bp$est,  t_stat=c_bp$t,  p_val=c_bp$p)
  )
})

loro_mwh <- map_dfr(regions4, function(rg) {
  m_cs   <- lm(log1p_Wind_MWh_pc ~ z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean + z_log_Pop_2000 + z_log_Area_sqkm, data = cs20 %>% filter(CensusRegion != rg))
  m_pan  <- feols(log1p_Wind_MWh_pc ~ z_log1p_Wind_GW_Elite_Near15:Post2008 + z_Wind_CF_Mean:Post2008 + z_log_Pop_2000:Post2008 + z_log_Area_sqkm:Post2008 | State + CensusRegion^Year, data = p48 %>% filter(CensusRegion != rg), vcov = ~State, notes = FALSE)
  m_bp   <- feols(log1p_Wind_MWh_pc ~ z_log1p_Wind_GW_Elite_Near15:Post2008 + z_Wind_CF_Mean:Post2008 + z_log_Pop_2000:Post2008 + z_log_Area_sqkm:Post2008 | State + PairID^Year, data = bp107 %>% filter(CensusRegion != rg), vcov = ~State + PairID, notes = FALSE)
  c_pan <- get_ct(m_pan, "z_log1p_Wind_GW_Elite_Near15")
  c_bp  <- get_ct(m_bp,  "z_log1p_Wind_GW_Elite_Near15")
  bind_rows(
    tibble(test="LORO4", spec="CS2020_MWhpc_CtrlArea", dropped=rg,
           est=summary(m_cs)$coefficients["z_log1p_Wind_GW_Elite_Near15",1],
           t_stat=summary(m_cs)$coefficients["z_log1p_Wind_GW_Elite_Near15",3],
           p_val=summary(m_cs)$coefficients["z_log1p_Wind_GW_Elite_Near15",4]),
    tibble(test="LORO4", spec="Panel48_MWhpc_CtrlArea", dropped=rg, est=c_pan$est, t_stat=c_pan$t, p_val=c_pan$p),
    tibble(test="LORO4", spec="BP107_MWhpc_CtrlArea",   dropped=rg, est=c_bp$est,  t_stat=c_bp$t,  p_val=c_bp$p)
  )
})

# B=500 RI + sensemakr
B <- 500
m_cs0  <- lm(log1p_Wind_MWh_pc ~ z_log1p_Wind_GW_Elite_Near15 + z_Wind_CF_Mean + z_log_Pop_2000 + z_log_Area_sqkm, data = cs20)
m_pan0 <- feols(log1p_Wind_MWh_pc ~ z_log1p_Wind_GW_Elite_Near15:Post2008 + z_Wind_CF_Mean:Post2008 + z_log_Pop_2000:Post2008 + z_log_Area_sqkm:Post2008 | State + CensusRegion^Year, data = p48, vcov = ~State, notes = FALSE)
m_bp0  <- feols(log1p_Wind_MWh_pc ~ z_log1p_Wind_GW_Elite_Near15:Post2008 + z_Wind_CF_Mean:Post2008 + z_log_Pop_2000:Post2008 + z_log_Area_sqkm:Post2008 | State + PairID^Year, data = bp107, vcov = ~State + PairID, notes = FALSE)

c_cs0  <- list(est = summary(m_cs0)$coefficients["z_log1p_Wind_GW_Elite_Near15",1],
               se  = summary(m_cs0)$coefficients["z_log1p_Wind_GW_Elite_Near15",2])
c_pan0 <- get_ct(m_pan0, "z_log1p_Wind_GW_Elite_Near15")
c_bp0  <- get_ct(m_bp0,  "z_log1p_Wind_GW_Elite_Near15")

ri_cs <- numeric(B); ri_pan <- numeric(B)
st_map <- cs20$State
for (b in seq_len(B)) {
  perm_st <- sample(st_map)
  perm_df <- tibble(State = st_map, z_perm = cs20$z_log1p_Wind_GW_Elite_Near15[match(perm_st, st_map)])
  ri_cs[b] <- coef(lm(log1p_Wind_MWh_pc ~ z_perm + z_Wind_CF_Mean + z_log_Pop_2000 + z_log_Area_sqkm, data = cs20 %>% left_join(perm_df, by="State")))["z_perm"]
  cfp <- coef(feols(log1p_Wind_MWh_pc ~ z_perm:Post2008 + z_Wind_CF_Mean:Post2008 + z_log_Pop_2000:Post2008 + z_log_Area_sqkm:Post2008 | State + CensusRegion^Year, data = p48 %>% left_join(perm_df, by="State"), notes = FALSE))
  ri_pan[b] <- cfp[grep("z_perm", names(cfp))[1]]
}

ri_sm <- tibble(
  spec = c("CS2020_MWhpc_CtrlArea", "Panel48_MWhpc_CtrlArea", "BP107_MWhpc_CtrlArea"),
  obs_est = c(c_cs0$est, c_pan0$est, c_bp0$est),
  obs_se  = c(c_cs0$se,  c_pan0$se,  c_bp0$se),
  obs_t   = c(c_cs0$est/c_cs0$se, c_pan0$est/c_pan0$se, c_bp0$est/c_bp0$se),
  ri_p_2sided = c((1 + sum(abs(ri_cs) >= abs(c_cs0$est)))/(B+1),
                  (1 + sum(abs(ri_pan) >= abs(c_pan0$est)))/(B+1), NA_real_),
  RV_q1   = c(sensemakr::robustness_value(c_cs0$est/c_cs0$se, 43, q=1),
              sensemakr::robustness_value(c_pan0$est/c_pan0$se, 47, q=1),
              sensemakr::robustness_value(c_bp0$est/c_bp0$se, 47, q=1)),
  RV_qa05 = c(sensemakr::robustness_value(c_cs0$est/c_cs0$se, 43, q=1, alpha=0.05),
              sensemakr::robustness_value(c_pan0$est/c_pan0$se, 47, q=1, alpha=0.05),
              sensemakr::robustness_value(c_bp0$est/c_bp0$se, 47, q=1, alpha=0.05))
)

mwh_stress <- bind_rows(loso_mwh, loro_mwh) %>%
  group_by(test, spec) %>%
  summarise(min_est=min(est), max_est=max(est), min_t=min(t_stat), max_t=max(t_stat),
            max_p=max(p_val), worst_drop=dropped[which.max(p_val)],
            n_p05=sum(p_val<0.05), n_tot=n(), .groups="drop") %>%
  left_join(ri_sm, by="spec")
write_csv(mwh_stress, file.path(out_dir, "kill_x4_1f_wind_mwhpc_stress.csv"))
cat("=== 1. X4a MAIN EFFECT ON log1p_Wind_MWh_pc (CONTROLLING FOR AREA!) ===\n")
print(mwh_stress, width = 160)
cat("\nLORO detail (log1p_Wind_MWh_pc + CtrlArea):\n")
print(loro_mwh, width = 140)

# ------------------------------------------------------------------------------
# 2. Exact Joint Pre-Trend Wald Test (t = -4, -3, -2) for PACE SunAb!
# ------------------------------------------------------------------------------
read_pol_csv <- function(fname, colname) {
  df <- read_csv(file.path(raw_dir, "replication/policy_data", fname), show_col_types = FALSE, name_repair = "minimal")
  yr_cols <- grep("^[0-9]{4}$", names(df), value = TRUE)
  st_col <- names(df)[1]
  df %>% select(State = all_of(st_col), all_of(yr_cols)) %>%
    pivot_longer(-State, names_to = "Year", values_to = colname) %>%
    mutate(Year = as.integer(Year), !!colname := suppressWarnings(as.numeric(.data[[colname]])))
}
p_pace <- read_pol_csv("pace_21.csv", "raw_pace")
p_nm   <- read_pol_csv("netmeter_yearadopted_21.csv", "raw_nm")
p_stx  <- read_pol_csv("w_Environment_Solar_TaxCredit_21.csv", "raw_solartax")
pace_adopt <- p_pace %>% group_by(State) %>%
  summarise(adopt_pace = if (any(!is.na(raw_pace) & raw_pace > 0)) min(Year[!is.na(raw_pace) & raw_pace > 0]) else 10000L, .groups="drop")

df_p <- panel %>%
  left_join(p_pace %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_nm   %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(p_stx  %>% filter(Year >= 1998), by = c("State", "Year")) %>%
  left_join(pace_adopt, by = "State") %>%
  mutate(
    bin_netmeter = as.integer(!is.na(raw_nm) & raw_nm > 0),
    bin_solartax = as.integer(!is.na(raw_solartax) & raw_solartax > 0),
    Solar_Com_pc_MMBtu    = Solar_Com_BBtu / Pop_Thousands,
    log1p_Solar_Com_pc    = log1p(Solar_Com_pc_MMBtu),
    asinh100_Solar_Com_pc = asinh(Solar_Com_pc_MMBtu * 100),
    ComSolar_Share        = ifelse(Elec_Com_BBtu > 0, 100 * Solar_Com_BBtu / Elec_Com_BBtu, NA_real_),
    log_Price_Elec_Com    = log(Price_Elec_Com),
    SolarCF_std           = as.numeric(scale(NREL_Solar_MeanCF))
  ) %>%
  filter(adopt_pace == 10000L | adopt_pace > 1998)

# Exact quadratic-form Wald test b' V^{-1} b for Year::-4, -3, -2
joint_pretrend <- function(mod, lab) {
  cf <- coef(mod)
  V  <- vcov(mod)
  idx <- grep("^Year::-(2|3|4)$", names(cf))
  b <- cf[idx]
  W <- as.numeric(t(b) %*% solve(V[idx, idx]) %*% b)
  df1 <- length(idx)
  p_chi2 <- pchisq(W, df = df1, lower.tail = FALSE)
  tibble(method = lab, n_pre = df1, mean_pre = mean(b), wald_chi2 = W, p_chi2 = p_chi2)
}

ctrl_full <- "log_Price_Elec_Com + bin_netmeter + bin_solartax + RPS_binding + i(Year, SolarCF_std)"
ctrl_noCF <- "log_Price_Elec_Com + bin_netmeter + bin_solartax + RPS_binding"

wald_tbl <- bind_rows(
  joint_pretrend(feols(as.formula(paste0("log1p_Solar_Com_pc ~ sunab(adopt_pace, Year) + ", ctrl_noCF, " | State + Year")), data = df_p, vcov = ~State, notes = FALSE), "SunAb_log1p_StateYr_Ctrl"),
  joint_pretrend(feols(as.formula(paste0("log1p_Solar_Com_pc ~ sunab(adopt_pace, Year) + ", ctrl_full, " | State + CensusRegion^Year")), data = df_p, vcov = ~State, notes = FALSE), "SunAb_log1p_RegYr_FullCtrl"),
  joint_pretrend(feols(as.formula(paste0("asinh100_Solar_Com_pc ~ sunab(adopt_pace, Year) + ", ctrl_full, " | State + CensusRegion^Year")), data = df_p, vcov = ~State, notes = FALSE), "SunAb_asinh100_RegYr_FullCtrl"),
  joint_pretrend(feols(as.formula(paste0("ComSolar_Share ~ sunab(adopt_pace, Year) + ", ctrl_full, " | State + CensusRegion^Year")), data = df_p, vcov = ~State, notes = FALSE), "SunAb_ComShare_RegYr_FullCtrl"),
  joint_pretrend(fepois(as.formula(paste0("Solar_Com_pc_MMBtu ~ sunab(adopt_pace, Year) + ", ctrl_noCF, " | State + Year")), data = df_p, vcov = ~State, notes = FALSE), "SunAb_PPML_StateYr_Ctrl"),
  joint_pretrend(fepois(as.formula(paste0("Solar_Com_pc_MMBtu ~ sunab(adopt_pace, Year) + ", ctrl_noCF, " | State + CensusRegion^Year")), data = df_p, vcov = ~State, notes = FALSE), "SunAb_PPML_RegYr_Ctrl")
)
write_csv(wald_tbl, file.path(out_dir, "kill_x4_4e_pace_pretrend_wald.csv"))
cat("\n=== 2. PACE SUN & ABRAHAM EXACT JOINT PRE-TREND WALD TEST (t = -4, -3, -2) ===\n")
print(wald_tbl, width = 130)
