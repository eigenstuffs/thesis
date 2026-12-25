#!/usr/bin/env Rscript
# Final 10-second sanity check on W2a-1 (Regulated PUC EERS -> Ind Price):
#   1. Drop NV + WA + CA + IN simultaneously inside Both_Regulated (59 pairs) & State_Reg33!
#   2. Clean-control LP-DiD (Dube et al. 2023) inside Both_Regulated for Ind Price & ResInd Ratio!
#   3. Exact pre-trend joint Wald F-test on BothReg59 SunAb (t-5..t-2)!

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})
options(scipen = 999, width = 160)
setFixest_notes(FALSE)

data_root <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
out_dir   <- "awh/outputs"

raw <- readRDS(file.path(data_root, "master_panel_v2.rds"))
borders_all <- read.csv(file.path(data_root, "state_borders.csv"), stringsAsFactors = FALSE)

panel <- raw %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    log_Price_Elec_Ind   = log(Price_Elec_Ind),
    log_Price_Elec_Res   = log(Price_Elec_Res),
    log_RGDPpc           = log(RealGDPPerCapita_2012USD),
    log_Price_Gas_Ind    = if_else(Price_Gas_Ind > 0, log(Price_Gas_Ind), NA_real_),
    log_Price_Gas_Elec   = if_else(Price_Gas_Elec > 0, log(Price_Gas_Elec), NA_real_),
    log_Price_Coal_Elec  = if_else(Price_Coal_Elec > 0, log(Price_Coal_Elec), NA_real_),
    Base_GasShare_98     = first(Gen_Gas_Share[Year == 1998]),
    Base_CoalShare_98    = first(Gen_Coal_Share[Year == 1998]),
    EERS_bin             = if_else(is.na(EERS_target), NA_integer_, as.integer(EERS_target > 0)),
    EERS_bin_lag1        = lag(EERS_bin, 1)
  ) %>%
  ungroup() %>%
  group_by(Year) %>%
  mutate(
    NA_Gas_Elec             = as.integer(is.na(log_Price_Gas_Elec)),
    NA_Coal_Elec            = as.integer(is.na(log_Price_Coal_Elec)),
    log_Price_Gas_Elec_imp  = if_else(is.na(log_Price_Gas_Elec),  median(log_Price_Gas_Elec,  na.rm = TRUE), log_Price_Gas_Elec),
    log_Price_Coal_Elec_imp = if_else(is.na(log_Price_Coal_Elec), median(log_Price_Coal_Elec, na.rm = TRUE), log_Price_Coal_Elec)
  ) %>%
  ungroup() %>%
  mutate(
    Base_Gas_c  = Base_GasShare_98  - mean(Base_GasShare_98,  na.rm = TRUE),
    Base_Coal_c = Base_CoalShare_98 - mean(Base_CoalShare_98, na.rm = TRUE)
  )

eers_cohort <- panel %>%
  group_by(State) %>%
  summarise(
    eers_first_yr = if (any(EERS_bin == 1, na.rm = TRUE)) min(Year[EERS_bin == 1], na.rm = TRUE) else NA_integer_,
    eers_always   = !is.na(eers_first_yr) & eers_first_yr <= 2000L,
    .groups = "drop"
  ) %>%
  mutate(eers_sunab_yr = if_else(is.na(eers_first_yr) | eers_always, 10000L, eers_first_yr))

panel <- panel %>% left_join(eers_cohort, by = "State")
state_meta <- panel %>% distinct(State, CensusRegion, EverDeregulated, holdout_state)

adj <- bind_rows(
  borders_all %>% transmute(PairID, State = State1, Partner = State2),
  borders_all %>% transmute(PairID, State = State2, Partner = State1)
)
deg <- adj %>% count(State, name = "n_nbrs")
ps_reg <- adj %>%
  left_join(deg, by = "State") %>%
  mutate(w_invdeg = 1 / n_nbrs) %>%
  inner_join(panel, by = "State", relationship = "many-to-many") %>%
  left_join(state_meta %>% rename(PartnerDereg = EverDeregulated), by = c("Partner" = "State")) %>%
  filter(EverDeregulated == 0, PartnerDereg == 0)

p_reg <- panel %>% filter(EverDeregulated == 0)

# 1. Drop NV, Drop NV+WA, Drop NV+WA+CA+IN
cat("=== 1. EXTREME OUTLIER DROPS INSIDE REGULATED PUC STATES ===\n")
drops <- list(
  list("Full_BothReg59",       character(0)),
  list("Drop_NV",              c("NV")),
  list("Drop_NV_WA",           c("NV", "WA")),
  list("Drop_NV_WA_CA_IN",     c("NV", "WA", "CA", "IN")),
  list("Drop_NV_ID",           c("NV", "ID")),
  list("Drop_NV_WA_ID",        c("NV", "WA", "ID"))
)
drop_tbl <- map_dfr(drops, function(dd) {
  sub_bp <- ps_reg %>% filter(!(State %in% dd[[2]]), !(Partner %in% dd[[2]]))
  sub_st <- p_reg  %>% filter(!(State %in% dd[[2]]))
  m_bp <- feols(log_Price_Elec_Ind ~ EERS_bin_lag1 + UtilityDereg + log_RGDPpc + CDD_z + HDD_z + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year,
                data = sub_bp, weights = ~w_invdeg, cluster = ~State + PairID)
  m_bp_r <- feols(log_Elec_ResInd_Ratio ~ EERS_bin_lag1 + UtilityDereg + log_RGDPpc + CDD_z + HDD_z + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year,
                  data = sub_bp, weights = ~w_invdeg, cluster = ~State + PairID)
  m_st <- feols(log_Price_Elec_Ind ~ EERS_bin_lag1 + UtilityDereg + log_RGDPpc + CDD_z + HDD_z + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | State + CensusRegion^Year,
                data = sub_st, cluster = ~State)
  tibble(
    sample = dd[[1]],
    bp_Ind_b = coef(m_bp)["EERS_bin_lag1"], bp_Ind_p = pvalue(m_bp)["EERS_bin_lag1"], bp_n = nobs(m_bp),
    bp_Ratio_b = coef(m_bp_r)["EERS_bin_lag1"], bp_Ratio_p = pvalue(m_bp_r)["EERS_bin_lag1"],
    st_RegYr_Ind_b = coef(m_st)["EERS_bin_lag1"], st_RegYr_Ind_p = pvalue(m_st)["EERS_bin_lag1"]
  )
})
write_csv(drop_tbl, file.path(out_dir, "redteam_r4_w2a1_outlier_drops.csv"))
print(as.data.frame(drop_tbl %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# 2. Clean-Control LP-DiD inside Both_Regulated (horizons -4..-2, 0..5)
cat("\n=== 2. CLEAN-CONTROL LP-DiD INSIDE Both_Regulated (IND PRICE & RES/IND RATIO) ===\n")
run_lpdid_bp <- function(df_bp, y_col, horizons = c(-4, -3, -2, 0, 1, 2, 3, 4, 5)) {
  st_df <- df_bp %>%
    select(-PairID, -Partner, -w_invdeg, -n_nbrs, -PartnerDereg) %>%
    distinct(State, Year, .keep_all = TRUE) %>%
    filter(Year >= 2000) %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(D_curr = EERS_bin, D_lag1 = lag(D_curr, 1), dD = D_curr - D_lag1, Y_lag1 = lag(.data[[y_col]], 1)) %>%
    ungroup()
  pairs_only <- df_bp %>% distinct(PairID, State, Partner, w_invdeg)
  map_dfr(horizons, function(h) {
    st_h <- st_df %>%
      arrange(State, Year) %>%
      group_by(State) %>%
      mutate(
        Y_h = if (h >= 0) lead(.data[[y_col]], h) else lag(.data[[y_col]], -h),
        D_end = if (h >= 0) lead(D_curr, h) else D_curr,
        dY_h = Y_h - Y_lag1,
        is_tr  = (dD == 1 & D_lag1 == 0 & (if (h >= 0) D_end == 1 else TRUE)),
        is_ctl = (dD == 0 & D_lag1 == 0 & D_curr == 0 & D_end == 0)
      ) %>%
      ungroup()
    sub <- pairs_only %>%
      inner_join(st_h, by = "State", relationship = "many-to-many") %>%
      left_join(st_h %>% select(Partner = State, Year, p_tr = is_tr, p_ctl = is_ctl), by = c("Partner", "Year")) %>%
      filter(!is.na(dY_h), !is.na(dD)) %>%
      filter((is_tr & p_ctl) | (is_ctl & (p_tr | p_ctl)))
    m <- feols(dY_h ~ dD + log_RGDPpc + CDD_z + HDD_z | PairID^Year,
               data = sub, weights = ~w_invdeg, cluster = ~State + PairID)
    ct <- coeftable(m)
    tibble(y = y_col, horizon = h, est = ct["dD", 1], se = ct["dD", 2], t = ct["dD", 3], p = ct["dD", 4],
           n = nobs(m), n_tr_rows = sum(sub$is_tr))
  })
}

lp_reg <- bind_rows(
  run_lpdid_bp(ps_reg, "log_Price_Elec_Ind"),
  run_lpdid_bp(ps_reg, "log_Elec_ResInd_Ratio")
)
write_csv(lp_reg, file.path(out_dir, "redteam_r4_w2a1_bothreg_lpdid.csv"))
print(as.data.frame(lp_reg %>% mutate(across(c(est, se, t, p), ~round(.x, 4)))), row.names = FALSE)

# 3. Joint Wald Pre-Trend Test on BothReg59 SunAb (t-5..t-2)
cat("\n=== 3. JOINT WALD PRE-TREND F-TEST (t=-5,-4,-3,-2) ON BothReg59 SunAb ===\n")
ps_reg_sa <- ps_reg %>% filter(Year >= 2000, !eers_always, Partner != "VT")
for (y in c("log_Price_Elec_Ind", "log_Elec_ResInd_Ratio", "log_Price_Elec_Res")) {
  m <- feols(as.formula(paste0(y, " ~ sunab(eers_sunab_yr, Year, ref.p=-1) + log_RGDPpc + CDD_z + HDD_z + i(Year, Base_Gas_c) + i(Year, Base_Coal_c) | PairID^State + PairID^Year")),
             data = ps_reg_sa, weights = ~w_invdeg, cluster = ~State + PairID)
  pre_terms <- intersect(c("Year::-5", "Year::-4", "Year::-3", "Year::-2"), names(coef(m)))
  w <- wald(m, keep = paste(pre_terms, collapse = "|"))
  cat(sprintf("%-22s | Joint pre-trend F=%.3f, p=%.4f\n", y, w$stat, w$p))
}
