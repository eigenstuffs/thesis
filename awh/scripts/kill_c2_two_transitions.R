#!/usr/bin/env Rscript
# ==============================================================================
# HOSTILE REVIEWER 2 — KILL-TEST BRANCH C2
# Candidate 2: Two Clean Energy Transitions (Red-State Wind Geography vs.
#              Blue-State Solar Policy) & Costless-Transition Tight Null
#
# UNLOCKED HOLDOUTS:
#   - Discovery:      40 states (39 contiguous w/ NREL), 1998-2016
#   - Holdout A:      10 unseen states (AZ,DE,HI,MS,NH,NY,OH,OR,SC,WI; 9 w/ NREL)
#   - Holdout B:      Later wave 2017-2020 (40 disc states & all 50 states)
#   - Full Sample:    50 states (48 contiguous w/ NREL), 1998-2020
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(sensemakr)
})

options(scipen = 999, width = 165)
setFixest_notes(FALSE)
set.seed(20261225)

# Paths (write outputs to branch workspace awh/outputs/)
master_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel.rds"
out_dir     <- "awh/outputs"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# ==============================================================================
# 0. LOAD DATA & CONSTRUCT CLEAN VARIABLES (DISCOVERY-ANCHORED SCALING)
# ==============================================================================
raw <- readRDS(master_path) %>%
  arrange(State, Year)

stopifnot(
  nrow(raw) == 1150,
  n_distinct(raw$State) == 50,
  min(raw$Year) == 1998,
  max(raw$Year) == 2020,
  identical(sort(unique(raw$State[raw$holdout_state])),
            c("AZ", "DE", "HI", "MS", "NH", "NY", "OH", "OR", "SC", "WI"))
)

# Baseline 1998-2000 state-level covariates
base_extra <- raw %>%
  filter(Year %in% 1998:2000) %>%
  group_by(State) %>%
  summarise(
    Base_Pop = mean(Pop_Thousands, na.rm = TRUE),
    .groups = "drop"
  )

price_2001 <- raw %>%
  filter(Year == 2001) %>%
  select(State, Price_2001 = ElecPrice_cents_kWh)

# Build full panel with within-state lags/leads
d <- raw %>%
  left_join(base_extra, by = "State") %>%
  left_join(price_2001, by = "State") %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    # Lags 1..5 and leads 1..2 for climate_irt & RPS_binding
    climate_irt_lag1 = lag(climate_irt, 1),
    climate_irt_lag2 = lag(climate_irt, 2),
    climate_irt_lag3 = lag(climate_irt, 3),
    climate_irt_lag4 = lag(climate_irt, 4),
    climate_irt_lag5 = lag(climate_irt, 5),
    climate_irt_lead1 = lead(climate_irt, 1),
    climate_irt_lead2 = lead(climate_irt, 2),
    RPS_binding_lag1 = lag(RPS_binding, 1),
    RPS_binding_lag2 = lag(RPS_binding, 2),
    RPS_binding_lag3 = lag(RPS_binding, 3),
    RPS_binding_lag4 = lag(RPS_binding, 4),
    RPS_binding_lag5 = lag(RPS_binding, 5),
    RPS_binding_lead1 = lead(RPS_binding, 1),
    RPS_binding_lead2 = lead(RPS_binding, 2),
    EERS_target_lag1  = lag(EERS_target, 1)
  ) %>%
  ungroup() %>%
  mutate(
    # Functional transforms for Wind & Solar
    Gen_Solar_Share_pos  = pmax(Gen_Solar_Share, 0),
    Gen_Solar_MWh_pc_pos = pmax(Gen_Solar_MWh_pc, 0),
    log1p_Wind_Share  = log1p(Gen_Wind_Share),
    asinh_Wind_Share  = asinh(Gen_Wind_Share),
    log1p_Wind_MWh_pc = log1p(Gen_Wind_MWh_pc),
    asinh_Wind_MWh_pc = asinh(Gen_Wind_MWh_pc),
    log1p_Solar_Share  = log1p(pmax(Gen_Solar_Share, 0)),
    asinh_Solar_Share  = asinh(Gen_Solar_Share),
    log1p_Solar_MWh_pc = log1p(pmax(Gen_Solar_MWh_pc, 0)),
    asinh_Solar_MWh_pc = asinh(Gen_Solar_MWh_pc),
    # Resource capacity per capita
    Wind_CapMW_pc  = NREL_Wind_CapMW / Base_Pop,
    Solar_CapMW_pc = NREL_Solar_CapMW / Base_Pop,
    log1p_Wind_CapPC  = log1p(Wind_CapMW_pc),
    log1p_Solar_CapPC = log1p(Solar_CapMW_pc),
    log1p_Base_Fossil = log1p(Base_FossilProd_pc),
    # Economic transforms
    log_RGDPpc    = log(RealGDPPerCapita_2012USD),
    log_JobsPC    = log(JobsPerCapita),
    log_WagesPW   = log(WagesPerWorker),
    log_ElecPrice = log(ElecPrice_cents_kWh),
    log_EmpMfg    = log(Emp_Manufacturing_Share),
    log_GDPMfg    = log(GDP_Manufacturing_Share),
    # Period dummies
    Post2008  = as.integer(Year >= 2008L),
    Post08_16 = as.integer(Year >= 2008L & Year <= 2016L),
    Wave17_20 = as.integer(Year >= 2017L),
    Post2003  = as.integer(Year >= 2003L),
    Post2004  = as.integer(Year >= 2004L),
    # RPS bins (exact hunter 6 coding)
    RPS_gt15 = as.integer(!is.na(RPS_binding_lag1) & RPS_binding_lag1 > 15),
    RPS_bin  = factor(case_when(
      is.na(RPS_binding_lag1) ~ NA_character_,
      RPS_binding_lag1 == 0   ~ "0_None",
      RPS_binding_lag1 <= 5   ~ "1_Low_0to5",
      RPS_binding_lag1 <= 10  ~ "2_Mod_5to10",
      RPS_binding_lag1 <= 15  ~ "3_High_10to15",
      TRUE                    ~ "4_Strict_gt15"
    ), levels = c("0_None", "1_Low_0to5", "2_Mod_5to10", "3_High_10to15", "4_Strict_gt15")),
    # Regional / Market dummies for Wind confounder torture tests
    GreatPlains6 = as.integer(State %in% c("TX", "IA", "OK", "KS", "ND", "SD")),
    GreatPlains7 = as.integer(State %in% c("TX", "IA", "OK", "KS", "ND", "SD", "WY")),
    ERCOT        = as.integer(State == "TX"),
    PlainsMW     = as.integer(State %in% c("TX", "IA", "OK", "KS", "ND", "SD", "NE", "MN", "WY", "CO", "NM")),
    Bakken_ND    = as.integer(State == "ND"),
    Bakken3      = as.integer(State %in% c("ND", "WY", "AK")),
    SolarBig4    = as.integer(State %in% c("CA", "NV", "AZ", "HI"))
  )

# Compute Discovery-anchored mean & SD at the STATE level (for time-invariant vars)
# and observation level (for panel treatment vars) so units are IDENTICAL across all splits!
disc_st <- d %>% filter(in_discovery, Year == 2000)
scale_disc <- function(x, ref) (x - mean(ref, na.rm = TRUE)) / sd(ref, na.rm = TRUE)

d <- d %>%
  mutate(
    z_WindCF       = scale_disc(NREL_Wind_MeanCF,   disc_st$NREL_Wind_MeanCF),
    z_WindP90      = scale_disc(NREL_Wind_P90CF,    disc_st$NREL_Wind_P90CF),
    z_WindCapPC    = scale_disc(log1p_Wind_CapPC,   disc_st$log1p_Wind_CapPC),
    z_SolarCF      = scale_disc(NREL_Solar_MeanCF,  disc_st$NREL_Solar_MeanCF),
    z_SolarP90     = scale_disc(NREL_Solar_P90CF,   disc_st$NREL_Solar_P90CF),
    z_SolarCapPC   = scale_disc(log1p_Solar_CapPC,  disc_st$log1p_Solar_CapPC),
    z_Base_Ideo    = scale_disc(Base_Ideology,      disc_st$Base_Ideology),
    z_PctUrban     = scale_disc(PctUrban_2010,      disc_st$PctUrban_2010),
    z_Base_Coal    = scale_disc(Base_CoalGen_Share, disc_st$Base_CoalGen_Share),
    z_Base_Fossil  = scale_disc(log1p_Base_Fossil,  disc_st$log1p_Base_Fossil),
    WindIdeo       = z_WindCF * z_Base_Ideo,
    SolarIdeo      = z_SolarCF * z_Base_Ideo,
    SolarUrb       = z_SolarCF * z_PctUrban
  )

# Ideology terciles based on Discovery cutoffs (for exact apples-to-apples subgroup checks)
ideo_cuts_disc <- quantile(disc_st$Base_Ideology, probs = c(1/3, 2/3))
d <- d %>%
  mutate(
    Ideo_Terc = case_when(
      Base_Ideology <= ideo_cuts_disc[1] ~ "1_Blue",
      Base_Ideology <= ideo_cuts_disc[2] ~ "2_Purple",
      TRUE                               ~ "3_Red"
    )
  )

# Define exact sample subsets
d_disc     <- d %>% filter(in_discovery)                       # 40 states, 1998-2016
d_holdA_16 <- d %>% filter(holdout_state, Year <= 2016)        # 10 states, 1998-2016
d_holdA_20 <- d %>% filter(holdout_state)                      # 10 states, 1998-2020
d_holdB_40 <- d %>% filter(!holdout_state)                     # 40 states, 1998-2020
d_full_16  <- d %>% filter(Year <= 2016)                       # 50 states, 1998-2016
d_full_20  <- d                                                # 50 states, 1998-2020

# Contiguous subsets (non-NA NREL; excludes AK in Discovery and HI in Holdout A)
c_disc     <- d_disc     %>% filter(!is.na(NREL_Wind_MeanCF))  # 39 states, 1998-2016
c_holdA_16 <- d_holdA_16 %>% filter(!is.na(NREL_Wind_MeanCF))  #  9 states, 1998-2016
c_holdA_20 <- d_holdA_20 %>% filter(!is.na(NREL_Wind_MeanCF))  #  9 states, 1998-2020
c_holdB_40 <- d_holdB_40 %>% filter(!is.na(NREL_Wind_MeanCF))  # 39 states, 1998-2020
c_full_16  <- d_full_16  %>% filter(!is.na(NREL_Wind_MeanCF))  # 48 states, 1998-2016
c_full_20  <- d_full_20  %>% filter(!is.na(NREL_Wind_MeanCF))  # 48 states, 1998-2020

# Helper: extract coefficient row cleanly from fixest model
extract_term <- function(mod, pattern, label = NULL) {
  ct <- coeftable(mod)
  idx <- grep(pattern, rownames(ct))
  if (length(idx) == 0) {
    return(tibble(term = ifelse(is.null(label), pattern, label),
                  est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_,
                  n = nobs(mod), n_clusters = NA_integer_))
  }
  idx <- idx[1]
  n_cl <- tryCatch(length(unique(mod$fixef_id$State)), error = function(e) NA_integer_)
  tibble(
    term = ifelse(is.null(label), rownames(ct)[idx], label),
    est  = unname(ct[idx, 1]),
    se   = unname(ct[idx, 2]),
    t    = unname(ct[idx, 3]),
    p    = unname(ct[idx, 4]),
    n    = nobs(mod),
    n_clusters = n_cl
  )
}

cat("==============================================================================\n")
cat("SECTION 0: DESCRIPTIVES & SAMPLE SPLIT AUDIT (ALL 50 STATES, 1998-2020)\n")
cat("==============================================================================\n")

# State-level changes across 3 windows: 1998-2016, 1998-2020, 2016-2020
make_chg <- function(df, y0, y1, wlabel) {
  df %>%
    filter(Year %in% c(y0, y1)) %>%
    group_by(State) %>%
    summarise(
      window = wlabel,
      holdout_state = first(holdout_state),
      CensusRegion  = first(CensusRegion),
      Ideo_Terc     = first(Ideo_Terc),
      Base_Ideology = first(Base_Ideology),
      z_Base_Ideo   = first(z_Base_Ideo),
      NREL_Wind_MeanCF  = first(NREL_Wind_MeanCF),
      NREL_Solar_MeanCF = first(NREL_Solar_MeanCF),
      z_WindCF      = first(z_WindCF),
      z_SolarCF     = first(z_SolarCF),
      PctUrban_2010 = first(PctUrban_2010),
      z_PctUrban    = first(z_PctUrban),
      EverDeregulated = first(EverDeregulated),
      Base_CoalGen_Share = first(Base_CoalGen_Share),
      GreatPlains6  = first(GreatPlains6),
      Wind_start    = Gen_Wind_Share[Year == y0],
      Wind_end      = Gen_Wind_Share[Year == y1],
      d_Wind_Sh     = Wind_end - Wind_start,
      Wind_pc_start = Gen_Wind_MWh_pc[Year == y0],
      Wind_pc_end   = Gen_Wind_MWh_pc[Year == y1],
      d_Wind_MWh_pc = Wind_pc_end - Wind_pc_start,
      d_log1p_Wind_pc = log1p(Wind_pc_end) - log1p(Wind_pc_start),
      Solar_start   = Gen_Solar_Share[Year == y0],
      Solar_end     = Gen_Solar_Share[Year == y1],
      d_Solar_Sh    = Solar_end - Solar_start,
      d_log1p_Solar_Sh = log1p(Solar_end) - log1p(Solar_start),
      Solar_pc_start = Gen_Solar_MWh_pc[Year == y0],
      Solar_pc_end   = Gen_Solar_MWh_pc[Year == y1],
      d_Solar_MWh_pc = Solar_pc_end - Solar_pc_start,
      d_log1p_Solar_pc = log1p(Solar_pc_end) - log1p(Solar_pc_start),
      RPS_start     = RPS_binding[Year == y0],
      RPS_end       = RPS_binding[Year == y1],
      d_RPS         = RPS_end - RPS_start,
      ZeroRPS_end   = as.integer(RPS_end == 0),
      cirt_start    = climate_irt[Year == y0],
      cirt_end      = climate_irt[Year == y1],
      d_cirt        = cirt_end - cirt_start,
      .groups = "drop"
    )
}

# Fix cirt_start cleanly for 1998-2016 and 1998-2020 (since climate_irt starts in 1999)
cirt_99 <- d %>% filter(Year == 1999) %>% select(State, cirt_1999 = climate_irt)
chg_9816 <- make_chg(d, 1998, 2016, "1998_2016") %>%
  left_join(cirt_99, by = "State") %>% mutate(cirt_start = cirt_1999, d_cirt = cirt_end - cirt_1999) %>% select(-cirt_1999)
chg_9820 <- make_chg(d, 1998, 2020, "1998_2020") %>%
  left_join(cirt_99, by = "State") %>% mutate(cirt_start = cirt_1999, d_cirt = cirt_end - cirt_1999) %>% select(-cirt_1999)
chg_1620 <- make_chg(d, 2016, 2020, "2016_2020")
chg_all  <- bind_rows(chg_9816, chg_9820, chg_1620)

# Descriptive summary by Ideology Tercile across windows & splits
desc_terc <- bind_rows(
  chg_all %>% filter(!holdout_state) %>% mutate(split = "Discovery_40"),
  chg_all %>% filter(holdout_state)  %>% mutate(split = "HoldoutA_10"),
  chg_all %>% mutate(split = "Full_50")
) %>%
  group_by(split, window, Ideo_Terc) %>%
  summarise(
    n = n(),
    mean_RPS_end    = mean(RPS_end, na.rm = TRUE),
    pct_ZeroRPS     = mean(ZeroRPS_end, na.rm = TRUE) * 100,
    mean_d_Wind_Sh  = mean(d_Wind_Sh, na.rm = TRUE),
    mean_d_Wind_pc  = mean(d_Wind_MWh_pc, na.rm = TRUE),
    mean_d_Solar_Sh = mean(d_Solar_Sh, na.rm = TRUE),
    med_d_Solar_Sh  = median(d_Solar_Sh, na.rm = TRUE),
    mean_d_Solar_pc = mean(d_Solar_MWh_pc, na.rm = TRUE),
    mean_WindCF     = mean(NREL_Wind_MeanCF, na.rm = TRUE),
    mean_SolarCF    = mean(NREL_Solar_MeanCF, na.rm = TRUE),
    .groups = "drop"
  )

print(desc_terc %>% mutate(across(where(is.numeric), ~round(.x, 2))), n = 30, width = 165)
write.csv(desc_terc, file.path(out_dir, "kill_c2_descriptives_splits.csv"), row.names = FALSE)
write.csv(chg_all,   file.path(out_dir, "kill_c2_state_changes_all.csv"), row.names = FALSE)

# Check Positivity / Support: 2x2 table of High/Low Resource x Red/Blue in Discovery vs Holdout A vs Full
cat("\nPositivity / 2x2 Quadrant Means (Contiguous states, 2016 vs 2020):\n")
med_wcf <- median(disc_st$NREL_Wind_MeanCF, na.rm = TRUE)
med_scf <- median(disc_st$NREL_Solar_MeanCF, na.rm = TRUE)
med_id  <- median(disc_st$Base_Ideology, na.rm = TRUE)

quad_tbl <- bind_rows(
  chg_all %>% filter(!is.na(NREL_Solar_MeanCF), !holdout_state) %>% mutate(split = "Discovery_39"),
  chg_all %>% filter(!is.na(NREL_Solar_MeanCF),  holdout_state) %>% mutate(split = "HoldoutA_9"),
  chg_all %>% filter(!is.na(NREL_Solar_MeanCF))                 %>% mutate(split = "Full_48")
) %>%
  mutate(
    Wind_Q  = paste0(ifelse(NREL_Wind_MeanCF >= med_wcf, "HighWind", "LowWind"), "_",
                     ifelse(Base_Ideology >= med_id, "Red", "Blue")),
    Solar_Q = paste0(ifelse(NREL_Solar_MeanCF >= med_scf, "HighSolar", "LowSolar"), "_",
                     ifelse(Base_Ideology >= med_id, "Red", "Blue"))
  )

quad_wind <- quad_tbl %>%
  group_by(split, window, quad = Wind_Q) %>%
  summarise(resource = "Wind", n = n(), d_Sh = mean(d_Wind_Sh), d_pc = mean(d_Wind_MWh_pc),
            RPS_end = mean(RPS_end, na.rm = TRUE), .groups = "drop")
quad_solar <- quad_tbl %>%
  group_by(split, window, quad = Solar_Q) %>%
  summarise(resource = "Solar", n = n(), d_Sh = mean(d_Solar_Sh), d_pc = mean(d_Solar_MWh_pc),
            RPS_end = mean(RPS_end, na.rm = TRUE), .groups = "drop")
quad_sum <- bind_rows(quad_wind, quad_solar)
print(quad_sum %>% filter(split == "Full_48") %>% mutate(across(where(is.numeric), ~round(.x, 2))), n = 30)
write.csv(quad_sum, file.path(out_dir, "kill_c2_quadrant_positivity.csv"), row.names = FALSE)

# ==============================================================================
# SECTION 1: CLAIM C2a — DOUBLE DISSOCIATION ACROSS ALL 4 SPLITS
# ==============================================================================
cat("\n==============================================================================\n")
cat("SECTION 1: CLAIM C2a — DOUBLE DISSOCIATION (DISCOVERY | HOLDOUT A | B | FULL)\n")
cat("==============================================================================\n")

# 1A. Cross-State R^2 Horse Race across Discovery (39), Holdout A (9), Full (48) & 3 Windows
r2_race_fn <- function(df, y, x1, x2, split_nm, win_nm) {
  sub <- df %>% filter(!is.na(.data[[y]]), !is.na(.data[[x1]]), !is.na(.data[[x2]]))
  m1 <- lm(as.formula(paste(y, "~", x1)), data = sub)
  m2 <- lm(as.formula(paste(y, "~", x2)), data = sub)
  m3 <- lm(as.formula(paste(y, "~", x1, "+", x2)), data = sub)
  m4 <- lm(as.formula(paste(y, "~", x1, "*", x2)), data = sub)
  ct3 <- summary(m3)$coefficients
  ct4 <- summary(m4)$coefficients
  tibble(
    split = split_nm, window = win_nm, outcome = y, n = nrow(sub),
    x1 = x1, x2 = x2,
    r2_x1 = summary(m1)$r.squared, p_x1_uni = summary(m1)$coefficients[2, 4],
    r2_x2 = summary(m2)$r.squared, p_x2_uni = summary(m2)$coefficients[2, 4],
    r2_add = summary(m3)$r.squared,
    b_x1_add = ct3[2, 1], p_x1_add = ct3[2, 4],
    b_x2_add = ct3[3, 1], p_x2_add = ct3[3, 4],
    r2_int = summary(m4)$r.squared,
    b_int = ifelse(nrow(ct4) >= 4, ct4[4, 1], NA_real_),
    p_int = ifelse(nrow(ct4) >= 4, ct4[4, 4], NA_real_)
  )
}

race_rows <- list()
for (win_nm in c("1998_2016", "1998_2020", "2016_2020")) {
  sub_all <- chg_all %>% filter(window == win_nm)
  splits_r2 <- list(
    list("Discovery_39", sub_all %>% filter(!holdout_state)),
    list("HoldoutA_9",   sub_all %>% filter( holdout_state)),
    list("Full_48",      sub_all)
  )
  for (sp in splits_r2) {
    race_rows[[length(race_rows)+1]] <- r2_race_fn(sp[[2]], "d_Wind_Sh",     "z_WindCF",  "RPS_end",     sp[[1]], win_nm)
    race_rows[[length(race_rows)+1]] <- r2_race_fn(sp[[2]], "d_Wind_Sh",     "z_WindCF",  "z_Base_Ideo", sp[[1]], win_nm)
    race_rows[[length(race_rows)+1]] <- r2_race_fn(sp[[2]], "d_Wind_MWh_pc", "z_WindCF",  "RPS_end",     sp[[1]], win_nm)
    race_rows[[length(race_rows)+1]] <- r2_race_fn(sp[[2]], "d_Wind_MWh_pc", "z_WindCF",  "z_Base_Ideo", sp[[1]], win_nm)
    race_rows[[length(race_rows)+1]] <- r2_race_fn(sp[[2]], "d_Solar_Sh",    "z_SolarCF", "RPS_end",     sp[[1]], win_nm)
    race_rows[[length(race_rows)+1]] <- r2_race_fn(sp[[2]], "d_Solar_Sh",    "z_SolarCF", "z_Base_Ideo", sp[[1]], win_nm)
    race_rows[[length(race_rows)+1]] <- r2_race_fn(sp[[2]], "d_log1p_Solar_Sh", "z_SolarCF", "z_Base_Ideo", sp[[1]], win_nm)
    race_rows[[length(race_rows)+1]] <- r2_race_fn(sp[[2]], "d_Solar_Sh",    "z_SolarCF", "d_cirt",      sp[[1]], win_nm)
  }
}
df_race <- bind_rows(race_rows)
write.csv(df_race, file.path(out_dir, "kill_c2_r2_horse_race.csv"), row.names = FALSE)
cat("\n1A. Cross-State R^2 Horse Race (Full 48 & Holdout A 9, 1998-2016 vs 1998-2020 vs 2016-2020):\n")
print(df_race %>% filter(x2 %in% c("RPS_end", "z_Base_Ideo"), outcome %in% c("d_Wind_Sh", "d_Solar_Sh", "d_log1p_Solar_Sh")) %>%
        select(split, window, outcome, x2, r2_x1, r2_x2, r2_add, r2_int, b_int, p_int) %>%
        mutate(across(where(is.numeric), ~round(.x, 3))), n = 60, width = 165)

# 1B. Panel Triple-Diff & Policy x Resource across ALL 4 Splits
# Side-by-side table: Discovery | Holdout A (98-16) | Holdout A (98-20) | Holdout B (40, 98-20) | Full (50, 98-20)
split_list_c <- list(
  list("Discovery_39_9816", c_disc,     "State + CensusRegion^Year", "State + Year"),
  list("HoldoutA_9_9816",   c_holdA_16, "State + Year",              "State + CensusRegion^Year"),
  list("HoldoutA_9_9820",   c_holdA_20, "State + Year",              "State + CensusRegion^Year"),
  list("HoldoutB_39_9820",  c_holdB_40, "State + CensusRegion^Year", "State + Year"),
  list("Full_48_9816",      c_full_16,  "State + CensusRegion^Year", "State + Year"),
  list("Full_48_9820",      c_full_20,  "State + CensusRegion^Year", "State + Year")
)

td_rows <- list()
for (sp in split_list_c) {
  sp_nm <- sp[[1]]; df_s <- sp[[2]]
  for (fe_s in c("State + Year", "State + CensusRegion^Year")) {
    # Wind models
    for (dv in c("Gen_Wind_Share", "log1p_Wind_MWh_pc")) {
      m_w <- feols(as.formula(paste0(dv, " ~ Post2008:z_WindCF + Post2008:z_Base_Ideo + Post2008:z_WindCF:z_Base_Ideo | ", fe_s)),
                   data = df_s, vcov = ~State)
      for (tr in c("Post2008:z_WindCF$", "Post2008:z_Base_Ideo$", "Post2008:z_WindCF:z_Base_Ideo")) {
        td_rows[[length(td_rows)+1]] <- extract_term(m_w, tr) %>%
          mutate(model = "Wind_TripleDiff", split = sp_nm, fe = fe_s, dv = dv)
      }
      # Wind Policy incremental test (controlling for WindCF x Year!)
      m_wrps <- feols(as.formula(paste0(dv, " ~ RPS_binding_lag1 + i(Year, z_WindCF) | ", fe_s)),
                      data = df_s, vcov = ~State)
      m_wirt <- feols(as.formula(paste0(dv, " ~ climate_irt_lag1 + i(Year, z_WindCF) | ", fe_s)),
                      data = df_s, vcov = ~State)
      td_rows[[length(td_rows)+1]] <- extract_term(m_wrps, "^RPS_binding_lag1$") %>%
        mutate(model = "Wind_Policy_CtrlWindCFYr", split = sp_nm, fe = fe_s, dv = dv)
      td_rows[[length(td_rows)+1]] <- extract_term(m_wirt, "^climate_irt_lag1$") %>%
        mutate(model = "Wind_Policy_CtrlWindCFYr", split = sp_nm, fe = fe_s, dv = dv)
    }
    # Solar models (bare & +Urban controls)
    for (dv in c("Gen_Solar_Share", "log1p_Solar_Share", "log1p_Solar_MWh_pc")) {
      m_s0 <- feols(as.formula(paste0(dv, " ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_SolarCF:z_Base_Ideo | ", fe_s)),
                    data = df_s, vcov = ~State)
      m_su <- feols(as.formula(paste0(dv, " ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_SolarCF:z_Base_Ideo + Post2008:z_PctUrban + Post2008:z_SolarCF:z_PctUrban | ", fe_s)),
                    data = df_s, vcov = ~State)
      for (tr in c("Post2008:z_SolarCF$", "Post2008:z_Base_Ideo$", "Post2008:z_SolarCF:z_Base_Ideo")) {
        td_rows[[length(td_rows)+1]] <- extract_term(m_s0, tr) %>%
          mutate(model = "Solar_TripleDiff_Bare", split = sp_nm, fe = fe_s, dv = dv)
        td_rows[[length(td_rows)+1]] <- extract_term(m_su, tr) %>%
          mutate(model = "Solar_TripleDiff_UrbCtrl", split = sp_nm, fe = fe_s, dv = dv)
      }
      # Solar Policy incremental test (controlling for SolarCF x Year!)
      m_srps <- feols(as.formula(paste0(dv, " ~ RPS_binding_lag1 + i(Year, z_SolarCF) | ", fe_s)),
                      data = df_s, vcov = ~State)
      m_sirt <- feols(as.formula(paste0(dv, " ~ climate_irt_lag1 + i(Year, z_SolarCF) | ", fe_s)),
                      data = df_s, vcov = ~State)
      m_srps_int <- feols(as.formula(paste0(dv, " ~ RPS_binding_lag1 * z_SolarCF + i(Year, z_SolarCF) | ", fe_s)),
                          data = df_s, vcov = ~State)
      td_rows[[length(td_rows)+1]] <- extract_term(m_srps, "^RPS_binding_lag1$") %>%
        mutate(model = "Solar_Policy_CtrlSolarCFYr", split = sp_nm, fe = fe_s, dv = dv)
      td_rows[[length(td_rows)+1]] <- extract_term(m_sirt, "^climate_irt_lag1$") %>%
        mutate(model = "Solar_Policy_CtrlSolarCFYr", split = sp_nm, fe = fe_s, dv = dv)
      td_rows[[length(td_rows)+1]] <- extract_term(m_srps_int, "RPS_binding_lag1:z_SolarCF") %>%
        mutate(model = "Solar_RPSxSolarCF_CtrlYr", split = sp_nm, fe = fe_s, dv = dv)
    }
  }
}

# Also test RPS > 15% threshold (includes AK & HI since no NREL needed, AND with SolarCF x Year!)
split_list_all <- list(
  list("Discovery_40_9816", d_disc),
  list("HoldoutA_10_9816",  d_holdA_16),
  list("HoldoutA_10_9820",  d_holdA_20),
  list("HoldoutB_40_9820",  d_holdB_40),
  list("Full_50_9816",      d_full_16),
  list("Full_50_9820",      d_full_20)
)
for (sp in split_list_all) {
  sp_nm <- sp[[1]]; df_s <- sp[[2]]
  for (fe_s in c("State + Year", "State + CensusRegion^Year")) {
    for (dv in c("Gen_Solar_Share", "log1p_Solar_Share")) {
      m_bin <- feols(as.formula(paste0(dv, " ~ RPS_bin + log_RGDPpc | ", fe_s)), data = df_s, vcov = ~State)
      td_rows[[length(td_rows)+1]] <- extract_term(m_bin, "RPS_bin4_Strict_gt15", "RPS_gt15_vs_0") %>%
        mutate(model = "Solar_RPS_Thresh_NoNREL", split = sp_nm, fe = fe_s, dv = dv)
      m_bin_sc <- feols(as.formula(paste0(dv, " ~ RPS_bin + log_RGDPpc + i(Year, z_SolarCF) | ", fe_s)),
                        data = df_s %>% filter(!is.na(z_SolarCF)), vcov = ~State)
      td_rows[[length(td_rows)+1]] <- extract_term(m_bin_sc, "RPS_bin4_Strict_gt15", "RPS_gt15_vs_0") %>%
        mutate(model = "Solar_RPS_Thresh_CtrlSolarCFYr", split = sp_nm, fe = fe_s, dv = dv)
    }
  }
}

df_td <- bind_rows(td_rows) %>% select(model, split, fe, dv, term, est, se, t, p, n, n_clusters)
write.csv(df_td, file.path(out_dir, "kill_c2_splits_double_dissociation.csv"), row.names = FALSE)

cat("\n1B. Key Side-by-Side Split Comparison (State + CensusRegion^Year; HoldoutA also shown w/ State+Year):\n")
print(df_td %>%
        filter(
          (model == "Wind_TripleDiff" & dv == "log1p_Wind_MWh_pc" & grepl("z_WindCF:z_Base_Ideo", term)) |
          (model == "Solar_TripleDiff_UrbCtrl" & dv %in% c("Gen_Solar_Share", "log1p_Solar_Share") & grepl("z_SolarCF:z_Base_Ideo", term)) |
          (model == "Solar_RPS_Thresh_NoNREL" & dv == "Gen_Solar_Share")
        ) %>%
        filter((grepl("HoldoutA", split) & fe == "State + Year") | (!grepl("HoldoutA", split) & fe == "State + CensusRegion^Year")) %>%
        select(model, split, fe, dv, est, se, p, n) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), n = 40, width = 165)

# ==============================================================================
# SECTION 2: CLAIM C2b — 2017-2020 HOLDOUT WAVE & GRID-PARITY SHIFT IN SOLAR!
# ==============================================================================
cat("\n==============================================================================\n")
cat("SECTION 2: CLAIM C2b — 1998-2020 EVENT STUDY & 2017-2020 GRID-PARITY SHIFT\n")
cat("==============================================================================\n")

# 2A. Full 1998-2020 Year-by-Year Event Study (ref = 2000)
# Run on Discovery-40 states (39 cont), Full-50 states (48 cont), and HoldoutA (9 cont, State+Year)
es_rows <- list()

run_es <- function(df_s, sp_nm, fe_s) {
  # Wind ES
  for (dv in c("Gen_Wind_Share", "log1p_Wind_MWh_pc")) {
    mw <- feols(as.formula(paste0(
      dv, " ~ i(Year, z_WindCF, ref = 2000) + i(Year, z_Base_Ideo, ref = 2000) + i(Year, WindIdeo, ref = 2000) | ", fe_s
    )), data = df_s, vcov = ~State)
    ct <- coeftable(mw)
    for (rn in rownames(ct)) {
      yr <- as.integer(sub(".*Year::([0-9]{4}):.*", "\\1", rn))
      comp <- case_when(
        grepl("WindIdeo", rn) ~ "WindCF_x_BaseIdeo",
        grepl("z_WindCF", rn) ~ "WindCF_Main",
        grepl("z_Base_Ideo", rn) ~ "BaseIdeo_Main",
        TRUE ~ "Other"
      )
      es_rows[[length(es_rows)+1]] <<- tibble(
        domain = "Wind", split = sp_nm, fe = fe_s, dv = dv, component = comp,
        Year = yr, est = ct[rn,1], se = ct[rn,2], t = ct[rn,3], p = ct[rn,4], n = nobs(mw)
      )
    }
  }
  # Solar ES (with Urban controls, and bare)
  for (dv in c("Gen_Solar_Share", "log1p_Solar_Share", "log1p_Solar_MWh_pc")) {
    ms_u <- feols(as.formula(paste0(
      dv, " ~ i(Year, z_SolarCF, ref = 2000) + i(Year, z_Base_Ideo, ref = 2000) + i(Year, SolarIdeo, ref = 2000) + ",
      "i(Year, z_PctUrban, ref = 2000) + i(Year, SolarUrb, ref = 2000) | ", fe_s
    )), data = df_s, vcov = ~State)
    ct <- coeftable(ms_u)
    for (rn in rownames(ct)) {
      if (grepl("PctUrban|SolarUrb", rn)) next
      yr <- as.integer(sub(".*Year::([0-9]{4}):.*", "\\1", rn))
      comp <- case_when(
        grepl("SolarIdeo", rn) ~ "SolarCF_x_BaseIdeo",
        grepl("z_SolarCF", rn) ~ "SolarCF_Main",
        grepl("z_Base_Ideo", rn) ~ "BaseIdeo_Main",
        TRUE ~ "Other"
      )
      es_rows[[length(es_rows)+1]] <<- tibble(
        domain = "Solar_UrbCtrl", split = sp_nm, fe = fe_s, dv = dv, component = comp,
        Year = yr, est = ct[rn,1], se = ct[rn,2], t = ct[rn,3], p = ct[rn,4], n = nobs(ms_u)
      )
    }
  }
}

run_es(c_holdB_40, "Disc39_1998_2020", "State + CensusRegion^Year")
run_es(c_full_20,  "Full48_1998_2020", "State + CensusRegion^Year")
run_es(c_holdA_20, "HoldoutA9_1998_2020", "State + Year")

df_es <- bind_rows(es_rows)
write.csv(df_es, file.path(out_dir, "kill_c2_event_study_1998_2020.csv"), row.names = FALSE)

cat("\n2A. Event Study Trajectory (Full 48 states, 2006-2020) — Wind & Solar Triple Interactions:\n")
es_wide <- df_es %>%
  filter(split == "Full48_1998_2020", Year >= 2006,
         (domain == "Wind" & dv == "log1p_Wind_MWh_pc" & component %in% c("WindCF_Main", "WindCF_x_BaseIdeo")) |
         (domain == "Solar_UrbCtrl" & dv %in% c("Gen_Solar_Share", "log1p_Solar_Share") & component %in% c("SolarCF_Main", "BaseIdeo_Main", "SolarCF_x_BaseIdeo"))) %>%
  mutate(col = paste0(dv, "__", component),
         val = sprintf("%+.3f(p=%.3f)", est, p)) %>%
  select(Year, col, val) %>%
  pivot_wider(names_from = col, values_from = val)
print(es_wide, n = 20, width = 180)

# 2B. Direct Formal Test of 2017-2020 Grid-Parity Shift!
# Split Post into Post08_16 (2008-2016) vs Wave17_20 (2017-2020), AND direct 2016->2020 incremental regressions
gp_rows <- list()
for (sp_pair in list(
  list("Disc39_9820", c_holdB_40, "State + CensusRegion^Year"),
  list("Full48_9820", c_full_20,  "State + CensusRegion^Year"),
  list("Full48_NoCANVAZ", c_full_20 %>% filter(!State %in% c("CA", "NV", "AZ")), "State + CensusRegion^Year"),
  list("HoldoutA9_9820", c_holdA_20, "State + Year")
)) {
  sp_nm <- sp_pair[[1]]; df_s <- sp_pair[[2]]; fe_s <- sp_pair[[3]]
  for (dv in c("Gen_Solar_Share", "log1p_Solar_Share", "log1p_Solar_MWh_pc")) {
    m_gp <- feols(as.formula(paste0(
      dv, " ~ Post08_16:z_SolarCF + Post08_16:z_Base_Ideo + Post08_16:SolarIdeo + ",
      "Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:SolarIdeo + ",
      "Post08_16:z_PctUrban + Post08_16:SolarUrb + Wave17_20:z_PctUrban + Wave17_20:SolarUrb | ", fe_s
    )), data = df_s, vcov = ~State)
    # Also test incremental shift: Wave17_20 vs Post08_16 directly by rewriting as Post2008 + Wave17_20!
    m_inc <- feols(as.formula(paste0(
      dv, " ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:SolarIdeo + ",
      "Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:SolarIdeo + ",
      "Post2008:z_PctUrban + Post2008:SolarUrb + Wave17_20:z_PctUrban + Wave17_20:SolarUrb | ", fe_s
    )), data = df_s, vcov = ~State)
    for (tr in c("^(Post08_16:z_SolarCF|z_SolarCF:Post08_16)$",
                 "^(Post08_16:z_Base_Ideo|z_Base_Ideo:Post08_16)$",
                 "^(Post08_16:SolarIdeo|SolarIdeo:Post08_16)$",
                 "^(Wave17_20:z_SolarCF|z_SolarCF:Wave17_20)$",
                 "^(Wave17_20:z_Base_Ideo|z_Base_Ideo:Wave17_20)$",
                 "^(Wave17_20:SolarIdeo|SolarIdeo:Wave17_20)$")) {
      lbl <- sub("\\^\\(([^|]+)\\|.*", "\\1", tr)
      gp_rows[[length(gp_rows)+1]] <- extract_term(m_gp, tr, lbl) %>%
        mutate(test = "Period_vs_Pre08", split = sp_nm, dv = dv)
    }
    for (tr in c("^(Wave17_20:z_SolarCF|z_SolarCF:Wave17_20)$",
                 "^(Wave17_20:z_Base_Ideo|z_Base_Ideo:Wave17_20)$",
                 "^(Wave17_20:SolarIdeo|SolarIdeo:Wave17_20)$")) {
      lbl <- sub("\\^\\(([^|]+)\\|.*", "\\1", tr)
      gp_rows[[length(gp_rows)+1]] <- extract_term(m_inc, tr, lbl) %>%
        mutate(test = "Delta_Wave1720_minus_0816", split = sp_nm, dv = dv)
    }
  }
}

# Also run direct 2016->2020 cross-state incremental solar growth regression (48 states, and 45 excl CA/NV/AZ)
for (sub_nm in c("Full48", "Disc39", "HoldoutA9", "Full45_NoCANVAZ", "ZeroRPS_Only")) {
  df_inc <- chg_1620 %>% filter(!is.na(z_SolarCF))
  if (sub_nm == "Disc39") df_inc <- df_inc %>% filter(!holdout_state)
  if (sub_nm == "HoldoutA9") df_inc <- df_inc %>% filter(holdout_state)
  if (sub_nm == "Full45_NoCANVAZ") df_inc <- df_inc %>% filter(!State %in% c("CA", "NV", "AZ"))
  if (sub_nm == "ZeroRPS_Only") df_inc <- df_inc %>% filter(RPS_start == 0) # 0% RPS in 2016!
  for (dv in c("d_Solar_Sh", "d_log1p_Solar_Sh", "d_Solar_MWh_pc")) {
    if (sub_nm == "ZeroRPS_Only") {
      m <- lm(as.formula(paste0(dv, " ~ z_SolarCF + z_Base_Ideo")), data = df_inc)
    } else {
      m <- lm(as.formula(paste0(dv, " ~ z_SolarCF * z_Base_Ideo + z_PctUrban")), data = df_inc)
    }
    ct <- summary(m)$coefficients
    for (rn in setdiff(rownames(ct), "(Intercept)")) {
      gp_rows[[length(gp_rows)+1]] <- tibble(
        test = "CrossSec_Delta_2016_2020", split = sub_nm, dv = dv, term = rn,
        est = ct[rn,1], se = ct[rn,2], t = ct[rn,3], p = ct[rn,4], n = nobs(m), n_clusters = nobs(m)
      )
    }
  }
}

df_gp <- bind_rows(gp_rows)
write.csv(df_gp, file.path(out_dir, "kill_c2_grid_parity_2017_2020.csv"), row.names = FALSE)

cat("\n2B. Formal Test of 2017-2020 Grid-Parity Shift in Solar (Full 48 & Zero-RPS states):\n")
print(df_gp %>%
        filter((test %in% c("Period_vs_Pre08", "Delta_Wave1720_minus_0816") & split %in% c("Full48_9820", "Full48_NoCANVAZ") & dv %in% c("Gen_Solar_Share", "log1p_Solar_Share")) |
               (test == "CrossSec_Delta_2016_2020" & split %in% c("Full48", "Full45_NoCANVAZ", "ZeroRPS_Only") & dv %in% c("d_Solar_Sh", "d_log1p_Solar_Sh"))) %>%
        select(test, split, dv, term, est, se, p, n) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), n = 60, width = 165)

# ==============================================================================
# SECTION 3: ALTERNATIVE CODINGS, FUNCTIONAL FORMS, CONFOUNDERS & SPATIAL FE
# ==============================================================================
cat("\n==============================================================================\n")
cat("SECTION 3: ALTERNATIVE CODINGS, FUNCTIONAL FORMS, CONFOUNDERS & SPATIAL FE\n")
cat("==============================================================================\n")

alt_rows <- list()

# 3A. Functional Forms (Linear Share, Linear MWh_pc, log1p, asinh, PPML fepois) on Full 48 (1998-2020) & Disc 39 (1998-2016)
for (sp_info in list(list("Disc39_9816", c_disc), list("Full48_9820", c_full_20))) {
  sp_nm <- sp_info[[1]]; df_s <- sp_info[[2]]
  # Wind functional forms
  for (dv in c("Gen_Wind_Share", "Gen_Wind_MWh_pc", "log1p_Wind_Share", "asinh_Wind_Share", "log1p_Wind_MWh_pc", "asinh_Wind_MWh_pc")) {
    m <- feols(as.formula(paste0(dv, " ~ Post2008:z_WindCF + Post2008:z_Base_Ideo + Post2008:WindIdeo | State + CensusRegion^Year")),
               data = df_s, vcov = ~State)
    alt_rows[[length(alt_rows)+1]] <- extract_term(m, "Post2008:WindIdeo", "Post2008:WindCF:BaseIdeo") %>%
      mutate(block = "3A_FuncForm_Wind", split = sp_nm, dv = dv, spec = "OLS_RegYr")
    alt_rows[[length(alt_rows)+1]] <- extract_term(m, "Post2008:z_WindCF$", "Post2008:WindCF") %>%
      mutate(block = "3A_FuncForm_Wind", split = sp_nm, dv = dv, spec = "OLS_RegYr")
  }
  # Wind PPML
  for (dv in c("Gen_Wind_Share", "Gen_Wind_MWh_pc")) {
    mp <- tryCatch(
      fepois(as.formula(paste0(dv, " ~ Post2008:z_WindCF + Post2008:z_Base_Ideo + Post2008:WindIdeo | State + CensusRegion^Year")),
             data = df_s, vcov = ~State),
      error = function(e) NULL
    )
    if (!is.null(mp)) {
      alt_rows[[length(alt_rows)+1]] <- extract_term(mp, "Post2008:WindIdeo", "Post2008:WindCF:BaseIdeo") %>%
        mutate(block = "3A_FuncForm_Wind", split = sp_nm, dv = dv, spec = "PPML_RegYr")
    }
  }
  # Solar functional forms (with Urban ctrl)
  for (dv in c("Gen_Solar_Share", "Gen_Solar_MWh_pc", "log1p_Solar_Share", "asinh_Solar_Share", "log1p_Solar_MWh_pc", "asinh_Solar_MWh_pc")) {
    m <- feols(as.formula(paste0(dv, " ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:SolarIdeo + Post2008:z_PctUrban + Post2008:SolarUrb | State + CensusRegion^Year")),
               data = df_s, vcov = ~State)
    alt_rows[[length(alt_rows)+1]] <- extract_term(m, "Post2008:SolarIdeo", "Post2008:SolarCF:BaseIdeo") %>%
      mutate(block = "3A_FuncForm_Solar", split = sp_nm, dv = dv, spec = "OLS_RegYr_Urb")
    alt_rows[[length(alt_rows)+1]] <- extract_term(m, "Post2008:z_SolarCF$", "Post2008:SolarCF") %>%
      mutate(block = "3A_FuncForm_Solar", split = sp_nm, dv = dv, spec = "OLS_RegYr_Urb")
  }
  # Solar PPML (clamping tiny negative EIA net-generation rows to 0; audit logged in Section 7G)
  for (dv in c("Gen_Solar_Share_pos", "Gen_Solar_MWh_pc_pos")) {
    mp <- tryCatch(
      fepois(as.formula(paste0(dv, " ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:SolarIdeo + Post2008:z_PctUrban + Post2008:SolarUrb | State + CensusRegion^Year")),
             data = df_s, vcov = ~State),
      error = function(e) { message("Solar PPML RegYr error (", sp_nm, ", ", dv, "): ", e$message); NULL }
    )
    if (!is.null(mp)) {
      alt_rows[[length(alt_rows)+1]] <- extract_term(mp, "(Post2008:SolarIdeo|SolarIdeo:Post2008)", "Post2008:SolarCF:BaseIdeo") %>%
        mutate(block = "3A_FuncForm_Solar", split = sp_nm, dv = sub("_pos$", "", dv), spec = "PPML_RegYr_Urb")
    }
    mp2 <- tryCatch(
      fepois(as.formula(paste0(dv, " ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:SolarIdeo + Post2008:z_PctUrban + Post2008:SolarUrb | State + Year")),
             data = df_s, vcov = ~State),
      error = function(e) { message("Solar PPML TWFE error (", sp_nm, ", ", dv, "): ", e$message); NULL }
    )
    if (!is.null(mp2)) {
      alt_rows[[length(alt_rows)+1]] <- extract_term(mp2, "(Post2008:SolarIdeo|SolarIdeo:Post2008)", "Post2008:SolarCF:BaseIdeo") %>%
        mutate(block = "3A_FuncForm_Solar", split = sp_nm, dv = sub("_pos$", "", dv), spec = "PPML_TWFE_Urb")
    }
  }
}

# 3B. Alternative NREL Resource Codings (MeanCF, P90CF, CapMW/Pop) on Full 48 (1998-2020)
for (wvar in c("z_WindCF", "z_WindP90", "z_WindCapPC")) {
  for (dv in c("Gen_Wind_Share", "log1p_Wind_MWh_pc")) {
    m <- feols(as.formula(paste0(dv, " ~ Post2008:", wvar, " + Post2008:z_Base_Ideo + Post2008:", wvar, ":z_Base_Ideo | State + CensusRegion^Year")),
               data = c_full_20, vcov = ~State)
    alt_rows[[length(alt_rows)+1]] <- extract_term(m, paste0(wvar, ":z_Base_Ideo"), paste0("Post2008:", wvar, ":BaseIdeo")) %>%
      mutate(block = "3B_AltResource_Wind", split = "Full48_9820", dv = dv, spec = wvar)
  }
}
for (svar in c("z_SolarCF", "z_SolarP90", "z_SolarCapPC")) {
  for (dv in c("Gen_Solar_Share", "log1p_Solar_Share")) {
    m <- feols(as.formula(paste0(dv, " ~ Post2008:", svar, " + Post2008:z_Base_Ideo + Post2008:", svar, ":z_Base_Ideo + Post2008:z_PctUrban + Post2008:", svar, ":z_PctUrban | State + CensusRegion^Year")),
               data = c_full_20, vcov = ~State)
    alt_rows[[length(alt_rows)+1]] <- extract_term(m, paste0(svar, ":z_Base_Ideo"), paste0("Post2008:", svar, ":BaseIdeo")) %>%
      mutate(block = "3B_AltResource_Solar", split = "Full48_9820", dv = dv, spec = svar)
  }
}

# 3C. Confounder & Spatial FE Torture Battery (Full 48 1998-2020 & Disc 39 1998-2016)
fe_specs <- list(
  list("1_TWFE",               "State + Year",                          ""),
  list("2_CensusRegionYr",     "State + CensusRegion^Year",             ""),
  list("3_BEARegionYr",        "State + BEARegion^Year",                ""),
  list("4_CensusDivisionYr",   "State + CensusDivision^Year",           ""),
  list("5_RegYr_AllConf",      "State + CensusRegion^Year",             "+ Post2008:z_PctUrban + Post2008:EverDeregulated + Post2008:z_Base_Coal + Post2008:z_Base_Fossil"),
  list("6_RegYr_GreatPlains6", "State + CensusRegion^Year + GreatPlains6^Year", ""),
  list("7_RegYr_PlainsMW",     "State + CensusRegion^Year + PlainsMW^Year",     ""),
  list("8_RegYr_ERCOT",        "State + CensusRegion^Year + ERCOT^Year",        ""),
  list("9_DivYr_AllConf_GP6",  "State + CensusDivision^Year + GreatPlains6^Year", "+ Post2008:z_PctUrban + Post2008:EverDeregulated + Post2008:z_Base_Coal + Post2008:z_Base_Fossil")
)

for (sp_info in list(list("Disc39_9816", c_disc), list("Full48_9820", c_full_20))) {
  sp_nm <- sp_info[[1]]; df_s <- sp_info[[2]]
  for (fs in fe_specs) {
    # Wind
    for (dv in c("Gen_Wind_Share", "log1p_Wind_MWh_pc")) {
      m <- feols(as.formula(paste0(dv, " ~ Post2008:z_WindCF + Post2008:z_Base_Ideo + Post2008:WindIdeo ", fs[[3]], " | ", fs[[2]])),
                 data = df_s, vcov = ~State)
      alt_rows[[length(alt_rows)+1]] <- extract_term(m, "Post2008:WindIdeo", "Post2008:WindCF:BaseIdeo") %>%
        mutate(block = "3C_Confounders_Wind", split = sp_nm, dv = dv, spec = fs[[1]])
      alt_rows[[length(alt_rows)+1]] <- extract_term(m, "Post2008:z_WindCF$", "Post2008:WindCF") %>%
        mutate(block = "3C_Confounders_Wind", split = sp_nm, dv = dv, spec = fs[[1]])
    }
    # Solar (keep SolarUrb interaction in all specs to match C2a claim)
    for (dv in c("Gen_Solar_Share", "log1p_Solar_Share")) {
      extra_c <- if (grepl("z_PctUrban", fs[[3]])) paste0(fs[[3]], " + Post2008:SolarUrb") else paste0(fs[[3]], " + Post2008:z_PctUrban + Post2008:SolarUrb")
      m <- feols(as.formula(paste0(dv, " ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:SolarIdeo ", extra_c, " | ", fs[[2]])),
                 data = df_s, vcov = ~State)
      alt_rows[[length(alt_rows)+1]] <- extract_term(m, "Post2008:SolarIdeo", "Post2008:SolarCF:BaseIdeo") %>%
        mutate(block = "3C_Confounders_Solar", split = sp_nm, dv = dv, spec = fs[[1]])
    }
  }
}

df_alt <- bind_rows(alt_rows) %>% select(block, split, dv, spec, term, est, se, t, p, n, n_clusters)
write.csv(df_alt, file.path(out_dir, "kill_c2_alt_codings_confounders.csv"), row.names = FALSE)

cat("\n3A-3C. Functional Forms & Confounder/FE Torture Battery (Full 48, 1998-2020):\n")
print(df_alt %>%
        filter(split == "Full48_9820", grepl("BaseIdeo", term)) %>%
        select(block, dv, spec, est, se, p) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), n = 60, width = 165)

# ==============================================================================
# SECTION 4: OUTLIERS & 50-STATE LOSO JACKKNIFE (WIND & SOLAR)
# ==============================================================================
cat("\n==============================================================================\n")
cat("SECTION 4: OUTLIERS & 50-STATE LOSO JACKKNIFE (WIND & SOLAR)\n")
cat("==============================================================================\n")

loso_all_rows <- list()
drop_grp_rows <- list()

run_loso_full <- function(df_s, fml, pattern, label) {
  m0 <- feols(fml, data = df_s, vcov = ~State)
  r0 <- extract_term(m0, pattern)
  sts <- sort(unique(df_s$State))
  res <- map_dfr(sts, function(st) {
    mi <- feols(fml, data = filter(df_s, State != st), vcov = ~State)
    extract_term(mi, pattern) %>% mutate(dropped_state = st)
  })
  res %>% mutate(model = label, full_est = r0$est, full_p = r0$p)
}

# LOSO on Full 48 (1998-2020) and Full 50 (for RPS > 15%)
loso_specs <- list(
  list("Wind_Share_TripleDiff_Full48", c_full_20,
       Gen_Wind_Share ~ Post2008:z_WindCF + Post2008:z_Base_Ideo + Post2008:WindIdeo | State + CensusRegion^Year, "Post2008:WindIdeo"),
  list("Wind_logMWhPC_TripleDiff_Full48", c_full_20,
       log1p_Wind_MWh_pc ~ Post2008:z_WindCF + Post2008:z_Base_Ideo + Post2008:WindIdeo | State + CensusRegion^Year, "Post2008:WindIdeo"),
  list("Solar_Share_TripleDiff_Full48", c_full_20,
       Gen_Solar_Share ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:SolarIdeo + Post2008:z_PctUrban + Post2008:SolarUrb | State + CensusRegion^Year, "Post2008:SolarIdeo"),
  list("Solar_logShare_TripleDiff_Full48", c_full_20,
       log1p_Solar_Share ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:SolarIdeo + Post2008:z_PctUrban + Post2008:SolarUrb | State + CensusRegion^Year, "Post2008:SolarIdeo"),
  list("Solar_RPSgt15_Full50", d_full_20,
       Gen_Solar_Share ~ RPS_bin + log_RGDPpc | State + CensusRegion^Year, "RPS_bin4_Strict_gt15"),
  list("Solar_RPSgt15_TWFE_Full50", d_full_20,
       Gen_Solar_Share ~ RPS_bin + log_RGDPpc | State + Year, "RPS_bin4_Strict_gt15")
)

for (ls in loso_specs) {
  loso_all_rows[[length(loso_all_rows)+1]] <- run_loso_full(ls[[2]], ls[[3]], ls[[4]], ls[[1]])
}
df_loso <- bind_rows(loso_all_rows)
write.csv(df_loso, file.path(out_dir, "kill_c2_loso_wind_solar.csv"), row.names = FALSE)

loso_summary <- df_loso %>%
  group_by(model) %>%
  summarise(
    full_est = first(full_est), full_p = first(full_p),
    min_est = min(est), max_est = max(est),
    min_p = min(p), max_p = max(p),
    worst_state = dropped_state[which.max(p)],
    worst_est   = est[which.max(p)],
    n_sig05 = sum(p < 0.05), n_states = n(),
    .groups = "drop"
  )
cat("\n4A. 48/50-State LOSO Jackknife Summary (Full Sample 1998-2020):\n")
print(loso_summary %>% mutate(across(where(is.numeric), ~round(.x, 4))), width = 165)

# Targeted group drops (Great Plains 6, Solar Big 4, individual influential states)
wind_drops <- list(
  list("All_48", character(0)),
  list("Drop_TX", "TX"), list("Drop_IA", "IA"), list("Drop_OK", "OK"),
  list("Drop_KS", "KS"), list("Drop_ND", "ND"), list("Drop_SD", "SD"), list("Drop_WY", "WY"),
  list("Drop_GreatPlains6", c("TX", "IA", "OK", "KS", "ND", "SD")),
  list("Drop_GreatPlains7_WY", c("TX", "IA", "OK", "KS", "ND", "SD", "WY")),
  list("Drop_GreatPlains8_WYNE", c("TX", "IA", "OK", "KS", "ND", "SD", "WY", "NE"))
)
for (wd in wind_drops) {
  for (dv in c("Gen_Wind_Share", "log1p_Wind_MWh_pc")) {
    m <- feols(as.formula(paste0(dv, " ~ Post2008:z_WindCF + Post2008:z_Base_Ideo + Post2008:WindIdeo | State + CensusRegion^Year")),
               data = c_full_20 %>% filter(!State %in% wd[[2]]), vcov = ~State)
    drop_grp_rows[[length(drop_grp_rows)+1]] <- extract_term(m, "Post2008:WindIdeo") %>%
      mutate(domain = "Wind_Full48", dv = dv, drop_set = wd[[1]])
    drop_grp_rows[[length(drop_grp_rows)+1]] <- extract_term(m, "Post2008:z_WindCF$") %>%
      mutate(domain = "Wind_Full48_MainCF", dv = dv, drop_set = wd[[1]])
  }
}

solar_drops <- list(
  list("All_48", character(0)),
  list("Drop_CA", "CA"), list("Drop_NV", "NV"), list("Drop_AZ", "AZ"),
  list("Drop_MA", "MA"), list("Drop_NJ", "NJ"), list("Drop_NC", "NC"), list("Drop_VT", "VT"),
  list("Drop_CA_NV", c("CA", "NV")),
  list("Drop_CA_NV_AZ_HI", c("CA", "NV", "AZ", "HI")),
  list("Drop_CA_NV_AZ_HI_MA_VT", c("CA", "NV", "AZ", "HI", "MA", "VT"))
)
for (sd_i in solar_drops) {
  for (dv in c("Gen_Solar_Share", "log1p_Solar_Share", "log1p_Solar_MWh_pc")) {
    m <- feols(as.formula(paste0(dv, " ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:SolarIdeo + Post2008:z_PctUrban + Post2008:SolarUrb | State + CensusRegion^Year")),
               data = c_full_20 %>% filter(!State %in% sd_i[[2]]), vcov = ~State)
    drop_grp_rows[[length(drop_grp_rows)+1]] <- extract_term(m, "Post2008:SolarIdeo") %>%
      mutate(domain = "Solar_Full48", dv = dv, drop_set = sd_i[[1]])
  }
  # Also RPS > 15% dropping Solar outliers (50-state sample)
  m_r <- feols(Gen_Solar_Share ~ RPS_bin + log_RGDPpc | State + Year,
               data = d_full_20 %>% filter(!State %in% sd_i[[2]]), vcov = ~State)
  drop_grp_rows[[length(drop_grp_rows)+1]] <- extract_term(m_r, "RPS_bin4_Strict_gt15", "RPS_gt15_vs_0") %>%
    mutate(domain = "Solar_RPSgt15_TWFE", dv = "Gen_Solar_Share", drop_set = sd_i[[1]])
  m_r2 <- feols(Gen_Solar_Share ~ RPS_bin + log_RGDPpc | State + CensusRegion^Year,
                data = d_full_20 %>% filter(!State %in% sd_i[[2]]), vcov = ~State)
  drop_grp_rows[[length(drop_grp_rows)+1]] <- extract_term(m_r2, "RPS_bin4_Strict_gt15", "RPS_gt15_vs_0") %>%
    mutate(domain = "Solar_RPSgt15_RegYr", dv = "Gen_Solar_Share", drop_set = sd_i[[1]])
}

df_drops <- bind_rows(drop_grp_rows) %>% select(domain, dv, drop_set, term, est, se, t, p, n, n_clusters)
write.csv(df_drops, file.path(out_dir, "kill_c2_outlier_group_drops.csv"), row.names = FALSE)

cat("\n4B. Group Drop Torture Tests (Great Plains 6 & Solar Big 4):\n")
print(df_drops %>%
        filter(drop_set %in% c("All_48", "Drop_TX", "Drop_IA", "Drop_GreatPlains6", "Drop_GreatPlains7_WY",
                               "Drop_CA", "Drop_NV", "Drop_AZ", "Drop_CA_NV", "Drop_CA_NV_AZ_HI", "Drop_CA_NV_AZ_HI_MA_VT"),
               dv %in% c("Gen_Wind_Share", "log1p_Wind_MWh_pc", "Gen_Solar_Share", "log1p_Solar_Share")) %>%
        select(domain, dv, drop_set, est, se, p, n_clusters) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), n = 50, width = 165)

# ==============================================================================
# SECTION 5: CLAIM C2c — COSTLESS-TRANSITION TIGHT NULL & TOST EQUIVALENCE
# ==============================================================================
cat("\n==============================================================================\n")
cat("SECTION 5: CLAIM C2c — COSTLESS-TRANSITION TIGHT NULL, TOST, BAKKEN & PRICES\n")
cat("==============================================================================\n")

# Discovery SDs for exact standardized +1 SD effect sizes across splits
sd_cirt_disc <- sd(d_disc$climate_irt_lag1, na.rm = TRUE)
sd_rps_disc  <- sd(d_disc$RPS_binding_lag1, na.rm = TRUE)
sd_cirt_full <- sd(d_full_20$climate_irt_lag1, na.rm = TRUE)
sd_rps_full  <- sd(d_full_20$RPS_binding_lag1, na.rm = TRUE)
cat(sprintf("Treatment SDs: climate_irt_lag1 (Disc=%.4f, Full=%.4f) | RPS_binding_lag1 (Disc=%.4f, Full=%.4f)\n",
            sd_cirt_disc, sd_cirt_full, sd_rps_disc, sd_rps_full))

# Helper: compute TOST equivalence stats for a +1 SD shock (using cluster t-df)
tost_row <- function(mod, xvar, xsd, meta_list) {
  ct <- coeftable(mod)
  if (!xvar %in% rownames(ct)) return(NULL)
  b  <- unname(ct[xvar, 1]) * xsd
  se <- unname(ct[xvar, 2]) * xsd
  p_nhst <- unname(ct[xvar, 4])
  df_t <- tryCatch(degrees_freedom(mod, "t"), error = function(e) 39)
  t90 <- qt(0.95, df = df_t)
  t95 <- qt(0.975, df = df_t)
  lo90 <- b - t90 * se; hi90 <- b + t90 * se
  lo95 <- b - t95 * se; hi95 <- b + t95 * se
  # TOST p-value for symmetric bound [-D, +D]: max(p_lower, p_upper)
  p_tost <- function(D) {
    t_lo <- (b - (-D)) / se  # H0: b <= -D  -> upper tail
    t_hi <- (D - b) / se     # H0: b >= +D  -> upper tail
    max(pt(t_lo, df = df_t, lower.tail = FALSE), pt(t_hi, df = df_t, lower.tail = FALSE))
  }
  delta_min05 <- max(abs(lo90), abs(hi90))
  bind_cols(
    as_tibble(meta_list),
    tibble(
      est_1sd = b, se_1sd = se, p_nhst = p_nhst, df = df_t, n = nobs(mod),
      lo90 = lo90, hi90 = hi90, lo95 = lo95, hi95 = hi95,
      delta_min05 = delta_min05,
      p_tost_1pct = p_tost(0.01),
      p_tost_2pct = p_tost(0.02),
      p_tost_3pct = p_tost(0.03),
      p_tost_5pct = p_tost(0.05)
    )
  )
}

econ_dvs <- c("log_RGDPpc", "log_JobsPC", "log_WagesPW", "log_EmpMfg", "Emp_Manufacturing_Share",
              "log_ElecPrice", "ElecPrice_cents_kWh")

# 5A. Core Split Comparison (Discovery | Holdout A | Holdout B 40 | Full 50), Lag 1, All vs No-ND vs No-ND/WY/AK
econ_rows <- list()
for (sp_info in list(
  list("Discovery_40_9816", d_disc),
  list("HoldoutA_10_9820",  d_holdA_20),
  list("HoldoutB_40_9820",  d_holdB_40),
  list("Full_50_9820",      d_full_20)
)) {
  sp_nm <- sp_info[[1]]; df_base <- sp_info[[2]]
  for (bak in list(
    list("All", character(0)),
    list("No_ND", "ND"),
    list("No_ND_WY_AK", c("ND", "WY", "AK"))
  )) {
    df_s <- df_base %>% filter(!State %in% bak[[2]])
    for (tr_info in list(list("climate_irt_lag1", sd_cirt_full), list("RPS_binding_lag1", sd_rps_full))) {
      tr <- tr_info[[1]]; xsd <- tr_info[[2]]
      for (dv in econ_dvs) {
        # TWFE
        m1 <- feols(as.formula(paste0(dv, " ~ ", tr, " | State + Year")), data = df_s, vcov = ~State)
        econ_rows[[length(econ_rows)+1]] <- tost_row(m1, tr, xsd,
          list(block = "5A_Splits_Bakken", split = sp_nm, sample = bak[[1]], fe = "State+Year", wt = "Unwt", tr = tr, dv = dv))
        # Region x Year (skip for Holdout A due to tiny region cells, still run for Full/Disc/HoldoutB)
        if (sp_nm != "HoldoutA_10_9820") {
          m2 <- feols(as.formula(paste0(dv, " ~ ", tr, " | State + CensusRegion^Year")), data = df_s, vcov = ~State)
          econ_rows[[length(econ_rows)+1]] <- tost_row(m2, tr, xsd,
            list(block = "5A_Splits_Bakken", split = sp_nm, sample = bak[[1]], fe = "RegYr", wt = "Unwt", tr = tr, dv = dv))
          m3 <- feols(as.formula(paste0(dv, " ~ ", tr, " | State[Year] + Year")), data = df_s, vcov = ~State)
          econ_rows[[length(econ_rows)+1]] <- tost_row(m3, tr, xsd,
            list(block = "5A_Splits_Bakken", split = sp_nm, sample = bak[[1]], fe = "StateTrends", wt = "Unwt", tr = tr, dv = dv))
          m4 <- feols(as.formula(paste0(dv, " ~ ", tr, " | State + Year")), data = df_s, weights = ~Pop_Thousands, vcov = ~State)
          econ_rows[[length(econ_rows)+1]] <- tost_row(m4, tr, xsd,
            list(block = "5A_Splits_Bakken", split = sp_nm, sample = bak[[1]], fe = "State+Year", wt = "PopWt", tr = tr, dv = dv))
        }
      }
    }
  }
}

# 5B. Lag Profile (Lags 1, 2, 3, 4, 5) on Full 50 (All vs No_ND vs No_ND_WY_AK) & Discovery
for (sp_info in list(list("Full_50_9820", d_full_20), list("Full_NoND_9820", d_full_20 %>% filter(State != "ND")),
                     list("Full_NoBak3_9820", d_full_20 %>% filter(!State %in% c("ND", "WY", "AK"))))) {
  sp_nm <- sp_info[[1]]; df_s <- sp_info[[2]]
  for (lg in 1:5) {
    for (tr_base in list(list("climate_irt", sd_cirt_full), list("RPS_binding", sd_rps_full))) {
      tr <- paste0(tr_base[[1]], "_lag", lg); xsd <- tr_base[[2]]
      for (dv in c("log_RGDPpc", "log_JobsPC", "log_WagesPW", "log_EmpMfg", "log_ElecPrice")) {
        m <- feols(as.formula(paste0(dv, " ~ ", tr, " | State + Year")), data = df_s, vcov = ~State)
        econ_rows[[length(econ_rows)+1]] <- tost_row(m, tr, xsd,
          list(block = "5B_LagProfile", split = sp_nm, sample = paste0("Lag", lg), fe = "State+Year", wt = "Unwt", tr = tr_base[[1]], dv = dv))
      }
    }
  }
}

df_econ <- bind_rows(econ_rows)
write.csv(df_econ, file.path(out_dir, "kill_c2_economic_null_tost.csv"), row.names = FALSE)

cat("\n5A. Economic Tight Null & TOST Summary (Full 50 vs No-ND vs No-ND/WY/AK, State+Year & RegYr & PopWt):\n")
print(df_econ %>%
        filter(block == "5A_Splits_Bakken", split == "Full_50_9820",
               dv %in% c("log_RGDPpc", "log_JobsPC", "log_WagesPW", "log_EmpMfg", "log_ElecPrice", "ElecPrice_cents_kWh"),
               (fe == "State+Year" & wt == "Unwt") | (sample == "No_ND" & fe %in% c("RegYr", "StateTrends")) | (sample == "No_ND" & wt == "PopWt")) %>%
        select(tr, dv, sample, fe, wt, est_1sd, se_1sd, p_nhst, delta_min05, p_tost_2pct, p_tost_3pct) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), n = 70, width = 165)

# 5C. Hostile Attack on Electricity Prices & 2017-2020 Wave & RPS x EverDeregulated!
cat("\n5C. Hostile Attack on Electricity Prices (Price-Scale Illusion, 2017-2020 Wave, RPS x EverDeregulated, LOSO):\n")
prc_rows <- list()

# Price-scale illusion check on Full 50 (1998-2020) vs Discovery
for (sp_info in list(list("Discovery_40", d_disc), list("Full_50", d_full_20), list("Full_NoHI_AK", d_full_20 %>% filter(!State %in% c("HI", "AK"))))) {
  sp_nm <- sp_info[[1]]; df_s <- sp_info[[2]] %>% filter(!is.na(ElecPrice_cents_kWh))
  for (tr in c("climate_irt_lag1", "RPS_binding_lag1")) {
    m_lvl <- feols(as.formula(paste0("ElecPrice_cents_kWh ~ ", tr, " | State + Year")), data = df_s, vcov = ~State)
    m_log <- feols(as.formula(paste0("log_ElecPrice ~ ", tr, " | State + Year")), data = df_s, vcov = ~State)
    m_lbp <- feols(as.formula(paste0("log_ElecPrice ~ ", tr, " + i(Year, log(Price_2001)) | State + Year")), data = df_s, vcov = ~State)
    m_reg <- feols(as.formula(paste0("log_ElecPrice ~ ", tr, " | State + CensusRegion^Year")), data = df_s, vcov = ~State)
    m_trd <- feols(as.formula(paste0("log_ElecPrice ~ ", tr, " | State[Year] + Year")), data = df_s, vcov = ~State)
    # 2017-2020 wave interaction!
    m_w17 <- feols(as.formula(paste0("log_ElecPrice ~ ", tr, " * Wave17_20 | State + Year")), data = df_s, vcov = ~State)
    # RPS/IRT x EverDeregulated!
    m_drg <- feols(as.formula(paste0("log_ElecPrice ~ ", tr, " * EverDeregulated | State + Year")), data = df_s, vcov = ~State)
    m_drg2 <- feols(as.formula(paste0("log_ElecPrice ~ ", tr, " * EverDeregulated | State + EverDeregulated^Year")), data = df_s, vcov = ~State)
    m_drg3 <- feols(as.formula(paste0("log_ElecPrice ~ ", tr, " * EverDeregulated | State + CensusRegion^Year + EverDeregulated^Year")), data = df_s, vcov = ~State)

    prc_rows[[length(prc_rows)+1]] <- extract_term(m_lvl, paste0("^", tr, "$")) %>% mutate(split = sp_nm, tr = tr, spec = "Levels_TWFE")
    prc_rows[[length(prc_rows)+1]] <- extract_term(m_log, paste0("^", tr, "$")) %>% mutate(split = sp_nm, tr = tr, spec = "Log_TWFE")
    prc_rows[[length(prc_rows)+1]] <- extract_term(m_lbp, paste0("^", tr, "$")) %>% mutate(split = sp_nm, tr = tr, spec = "Log_PlusLogP01xYr")
    prc_rows[[length(prc_rows)+1]] <- extract_term(m_reg, paste0("^", tr, "$")) %>% mutate(split = sp_nm, tr = tr, spec = "Log_RegYr")
    prc_rows[[length(prc_rows)+1]] <- extract_term(m_trd, paste0("^", tr, "$")) %>% mutate(split = sp_nm, tr = tr, spec = "Log_StateTrends")
    if (sp_nm != "Discovery_40") {
      prc_rows[[length(prc_rows)+1]] <- extract_term(m_w17, paste0(tr, ":Wave17_20")) %>% mutate(split = sp_nm, tr = tr, spec = "Log_Wave1720_Interaction")
    }
    prc_rows[[length(prc_rows)+1]] <- extract_term(m_drg, paste0(tr, ":EverDeregulated")) %>% mutate(split = sp_nm, tr = tr, spec = "Log_xDereg_TWFE")
    prc_rows[[length(prc_rows)+1]] <- extract_term(m_drg2, paste0(tr, ":EverDeregulated")) %>% mutate(split = sp_nm, tr = tr, spec = "Log_xDereg_DeregYr")
    prc_rows[[length(prc_rows)+1]] <- extract_term(m_drg3, paste0(tr, ":EverDeregulated")) %>% mutate(split = sp_nm, tr = tr, spec = "Log_xDereg_RegYr+DeregYr")
  }
}
df_prc <- bind_rows(prc_rows) %>% select(split, tr, spec, term, est, se, t, p, n)
write.csv(df_prc, file.path(out_dir, "kill_c2_elec_price_attacks.csv"), row.names = FALSE)
print(df_prc %>% filter(split == "Full_50") %>% mutate(across(where(is.numeric), ~round(.x, 4))), n = 30, width = 165)

# 5D. Check if ANY wave (2017-2020) or ANY single state in 50-state LOSO breaks the Economic Tight Null!
econ_wave_rows <- list()
for (dv in c("log_RGDPpc", "log_JobsPC", "log_WagesPW", "log_EmpMfg", "log_ElecPrice")) {
  for (tr in c("climate_irt_lag1", "RPS_binding_lag1")) {
    m_w <- feols(as.formula(paste0(dv, " ~ ", tr, " * Wave17_20 | State + Year")),
                 data = d_full_20 %>% filter(State != "ND"), vcov = ~State)
    econ_wave_rows[[length(econ_wave_rows)+1]] <- extract_term(m_w, paste0("^", tr, "$")) %>%
      mutate(dv = dv, tr = tr, which = "Pre2017_Slope")
    econ_wave_rows[[length(econ_wave_rows)+1]] <- extract_term(m_w, paste0(tr, ":Wave17_20")) %>%
      mutate(dv = dv, tr = tr, which = "Delta_2017_2020")
  }
}
df_econ_wave <- bind_rows(econ_wave_rows)
write.csv(df_econ_wave, file.path(out_dir, "kill_c2_econ_wave1720_check.csv"), row.names = FALSE)
cat("\n5D. Does 2017-2020 Wave break the Economic Null (Full 49 excl ND)?\n")
print(df_econ_wave %>% select(dv, tr, which, est, se, p) %>% mutate(across(where(is.numeric), ~round(.x, 4))), n = 30)

# 50-State LOSO on Economic Null (Full 50, State+Year)
econ_loso_rows <- list()
for (dv in c("log_RGDPpc", "log_JobsPC", "log_WagesPW", "log_EmpMfg", "log_ElecPrice")) {
  for (tr in c("climate_irt_lag1", "RPS_binding_lag1")) {
    m0 <- feols(as.formula(paste0(dv, " ~ ", tr, " | State + Year")), data = d_full_20, vcov = ~State)
    sts <- sort(unique(d_full_20$State))
    li <- map_dfr(sts, function(st) {
      mi <- feols(as.formula(paste0(dv, " ~ ", tr, " | State + Year")),
                  data = d_full_20 %>% filter(State != st), vcov = ~State)
      extract_term(mi, paste0("^", tr, "$")) %>% mutate(dropped = st)
    })
    econ_loso_rows[[length(econ_loso_rows)+1]] <- tibble(
      dv = dv, tr = tr,
      full_est = unname(coef(m0)[1]), full_p = unname(pvalue(m0)[1]),
      min_est = min(li$est), max_est = max(li$est),
      min_p = min(li$p), min_p_st = li$dropped[which.min(li$p)],
      max_pull_st = li$dropped[which.max(abs(li$est - unname(coef(m0)[1])))],
      n_sig05 = sum(li$p < 0.05)
    )
  }
}
df_econ_loso <- bind_rows(econ_loso_rows)
write.csv(df_econ_loso, file.path(out_dir, "kill_c2_econ_loso50.csv"), row.names = FALSE)
cat("\n5E. 50-State LOSO on Economic Null (Full 50, 1998-2020):\n")
print(df_econ_loso %>% mutate(across(where(is.numeric), ~round(.x, 4))), width = 165)

# ==============================================================================
# SECTION 6: PLACEBOS, PERMUTATION INFERENCE (B = 500), & SENSEMAKR SENSITIVITY
# ==============================================================================
cat("\n==============================================================================\n")
cat("SECTION 6: PLACEBOS, PERMUTATION INFERENCE (B=500), & SENSEMAKR SENSITIVITY\n")
cat("==============================================================================\n")

# 6A. Pre-2008 Placebo Break Tests (1998-2007, fake break at 2003 and 2004) + Lead Placebos
plac_rows <- list()
c_pre08 <- c_full_20 %>% filter(Year <= 2007)
c_pre08_disc <- c_disc %>% filter(Year <= 2007)

for (sp_info in list(list("Disc39_Pre08", c_pre08_disc), list("Full48_Pre08", c_pre08))) {
  sp_nm <- sp_info[[1]]; df_s <- sp_info[[2]]
  for (pb in c("Post2003", "Post2004")) {
    # Wind placebo
    for (dv in c("Gen_Wind_Share", "log1p_Wind_MWh_pc")) {
      m <- feols(as.formula(paste0(dv, " ~ ", pb, ":z_WindCF + ", pb, ":z_Base_Ideo + ", pb, ":WindIdeo | State + CensusRegion^Year")),
                 data = df_s, vcov = ~State)
      plac_rows[[length(plac_rows)+1]] <- extract_term(m, paste0(pb, ":WindIdeo")) %>%
        mutate(test = "Pre08_PlaceboBreak", split = sp_nm, dv = dv, break_yr = pb)
    }
    # Solar placebo
    for (dv in c("Gen_Solar_Share", "log1p_Solar_Share")) {
      m <- feols(as.formula(paste0(dv, " ~ ", pb, ":z_SolarCF + ", pb, ":z_Base_Ideo + ", pb, ":SolarIdeo + ", pb, ":z_PctUrban + ", pb, ":SolarUrb | State + CensusRegion^Year")),
                 data = df_s, vcov = ~State)
      plac_rows[[length(plac_rows)+1]] <- extract_term(m, paste0(pb, ":SolarIdeo")) %>%
        mutate(test = "Pre08_PlaceboBreak", split = sp_nm, dv = dv, break_yr = pb)
    }
  }
}

# Lead-2 placebo for Policy -> Solar & Policy -> Econ (Full 50 & NoND)
for (dv in c("Gen_Solar_Share", "log1p_Solar_Share", "log_RGDPpc", "log_ElecPrice", "log_EmpMfg", "Emp_Manufacturing_Share", "GDP_Manufacturing_Share")) {
  for (tr in c("climate_irt_lead2", "RPS_binding_lead2")) {
    m <- feols(as.formula(paste0(dv, " ~ ", tr, " | State + Year")), data = d_full_20 %>% filter(State != "ND"), vcov = ~State)
    plac_rows[[length(plac_rows)+1]] <- extract_term(m, paste0("^", tr, "$")) %>%
      mutate(test = "Lead2_Placebo", split = "Full49_NoND", dv = dv, break_yr = tr)
  }
}
df_plac <- bind_rows(plac_rows)
write.csv(df_plac, file.path(out_dir, "kill_c2_placebo_tests.csv"), row.names = FALSE)
cat("\n6A. Pre-2008 Fake Break (2003, 2004) & Lead-2 Placebos:\n")
print(df_plac %>% select(test, split, dv, break_yr, est, se, p) %>% mutate(across(where(is.numeric), ~round(.x, 4))), n = 30, width = 165)

# 6B. State-Level Permutation Inference (B = 500)
# Shuffle state-level Base_Ideology across the 48 contiguous states (globally & within CensusRegion!)
B <- 500L
set.seed(20261225)
cat(sprintf("\n6B. Running State-Level Permutation Inference (B = %d)...\n", B))

st_meta48 <- c_full_20 %>% distinct(State, CensusRegion, z_Base_Ideo, z_WindCF, z_SolarCF, z_PctUrban)

# Pre-fit observed models
obs_models <- list(
  Wind_Share_Full48 = list(
    df = c_full_20,
    fml = Gen_Wind_Share ~ Post2008:z_WindCF + Post2008:z_Base_Ideo + Post2008:WindIdeo | State + CensusRegion^Year,
    term = "Post2008:WindIdeo", rvar = "z_WindCF", type = "IdeoShuffle"
  ),
  Wind_logMWhPC_Full48 = list(
    df = c_full_20,
    fml = log1p_Wind_MWh_pc ~ Post2008:z_WindCF + Post2008:z_Base_Ideo + Post2008:WindIdeo | State + CensusRegion^Year,
    term = "Post2008:WindIdeo", rvar = "z_WindCF", type = "IdeoShuffle"
  ),
  Solar_Share_Full48 = list(
    df = c_full_20,
    fml = Gen_Solar_Share ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:SolarIdeo + Post2008:z_PctUrban + Post2008:SolarUrb | State + CensusRegion^Year,
    term = "Post2008:SolarIdeo", rvar = "z_SolarCF", type = "IdeoShuffle"
  ),
  Solar_logShare_Full48 = list(
    df = c_full_20,
    fml = log1p_Solar_Share ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:SolarIdeo + Post2008:z_PctUrban + Post2008:SolarUrb | State + CensusRegion^Year,
    term = "Post2008:SolarIdeo", rvar = "z_SolarCF", type = "IdeoShuffle"
  ),
  Solar_logShare_NoBig4 = list(
    df = c_full_20 %>% filter(!State %in% c("CA", "NV", "AZ", "HI")),
    fml = log1p_Solar_Share ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:SolarIdeo + Post2008:z_PctUrban + Post2008:SolarUrb | State + CensusRegion^Year,
    term = "Post2008:SolarIdeo", rvar = "z_SolarCF", type = "IdeoShuffle"
  ),
  Solar_RPSgt15_Full50 = list(
    df = d_full_20,
    fml = Gen_Solar_Share ~ RPS_gt15 + log_RGDPpc | State + Year,
    term = "RPS_gt15", rvar = NULL, type = "TrajShuffle"
  )
)

perm_results <- list()
for (nm in names(obs_models)) {
  spec <- obs_models[[nm]]
  m_obs <- feols(spec$fml, data = spec$df, vcov = ~State)
  b_obs <- unname(coef(m_obs)[spec$term])
  t_obs <- unname(coeftable(m_obs)[spec$term, 3])
  p_obs <- unname(coeftable(m_obs)[spec$term, 4])

  if (spec$type == "IdeoShuffle") {
    # Fast permutation via FWL or feols (with 48 states, 500 feols takes ~3 seconds each!)
    sts <- sort(unique(spec$df$State))
    st_df <- spec$df %>% distinct(State, CensusRegion, z_Base_Ideo)
    # Two randomization schemes: Global shuffle & Within-Region shuffle
    b_glob <- numeric(B); b_reg <- numeric(B)
    for (b in seq_len(B)) {
      # Global shuffle of z_Base_Ideo across states
      map_g <- setNames(sample(st_df$z_Base_Ideo), st_df$State)
      df_p <- spec$df
      df_p$z_Base_Ideo <- unname(map_g[df_p$State])
      df_p$WindIdeo  <- df_p$z_WindCF * df_p$z_Base_Ideo
      df_p$SolarIdeo <- df_p$z_SolarCF * df_p$z_Base_Ideo
      mp_g <- feols(spec$fml, data = df_p)
      b_glob[b] <- unname(coef(mp_g)[spec$term])

      # Within-CensusRegion shuffle of z_Base_Ideo
      st_r <- st_df %>% group_by(CensusRegion) %>% mutate(z_p = sample(z_Base_Ideo)) %>% ungroup()
      map_r <- setNames(st_r$z_p, st_r$State)
      df_p$z_Base_Ideo <- unname(map_r[df_p$State])
      df_p$WindIdeo  <- df_p$z_WindCF * df_p$z_Base_Ideo
      df_p$SolarIdeo <- df_p$z_SolarCF * df_p$z_Base_Ideo
      mp_r <- feols(spec$fml, data = df_p)
      b_reg[b] <- unname(coef(mp_r)[spec$term])
    }
    p_perm_glob <- (1 + sum(abs(b_glob) >= abs(b_obs), na.rm = TRUE)) / (B + 1)
    p_perm_reg  <- (1 + sum(abs(b_reg)  >= abs(b_obs), na.rm = TRUE)) / (B + 1)
    perm_results[[length(perm_results)+1]] <- tibble(
      model = nm, obs_est = b_obs, obs_t = t_obs, obs_p_cluster = p_obs,
      B = B, p_perm_global = p_perm_glob, p_perm_within_region = p_perm_reg,
      perm_sd_global = sd(b_glob, na.rm = TRUE), perm_sd_reg = sd(b_reg, na.rm = TRUE)
    )
  } else {
    # Trajectory shuffle of RPS_gt15 across the 50 states (preserving serial correlation!)
    sts <- sort(unique(spec$df$State))
    traj_mat <- spec$df %>% select(State, Year, RPS_gt15) %>% pivot_wider(names_from = Year, values_from = RPS_gt15)
    b_glob <- numeric(B)
    for (b in seq_len(B)) {
      shuf_sts <- sample(traj_mat$State)
      perm_tbl <- traj_mat %>% mutate(State = shuf_sts) %>%
        pivot_longer(-State, names_to = "Year", values_to = "RPS_gt15_p") %>%
        mutate(Year = as.integer(Year))
      df_p <- spec$df %>% select(-RPS_gt15) %>% left_join(perm_tbl, by = c("State", "Year")) %>% rename(RPS_gt15 = RPS_gt15_p)
      mp <- feols(spec$fml, data = df_p)
      b_glob[b] <- unname(coef(mp)[spec$term])
    }
    p_perm_glob <- (1 + sum(abs(b_glob) >= abs(b_obs), na.rm = TRUE)) / (B + 1)
    perm_results[[length(perm_results)+1]] <- tibble(
      model = nm, obs_est = b_obs, obs_t = t_obs, obs_p_cluster = p_obs,
      B = B, p_perm_global = p_perm_glob, p_perm_within_region = NA_real_,
      perm_sd_global = sd(b_glob, na.rm = TRUE), perm_sd_reg = NA_real_
    )
  }
}
df_perm <- bind_rows(perm_results)
write.csv(df_perm, file.path(out_dir, "kill_c2_permutation_B500.csv"), row.names = FALSE)
print(df_perm %>% mutate(across(where(is.numeric), ~round(.x, 4))), width = 165)

# 6C. sensemakr Sensitivity Analysis (RV_q, RV_qa) on State-Level Long-Differences (N=48 independent states!)
# AND on Panel FWL-residualized models (explicitly noting IID vs cluster caveat!)
cat("\n6C. sensemakr Sensitivity Analysis (Long-Diff 1998-2020, N=48 independent states):\n")
ld48 <- chg_9820 %>%
  filter(!is.na(z_WindCF)) %>%
  mutate(
    WindIdeo  = z_WindCF * z_Base_Ideo,
    SolarIdeo = z_SolarCF * z_Base_Ideo,
    SolarUrb  = z_SolarCF * z_PctUrban
  )

sens_specs <- list(
  list("Wind_LD_dShare_WindCF_Main",
       lm(d_Wind_Sh ~ z_WindCF + z_Base_Ideo + WindIdeo + z_PctUrban + EverDeregulated + Base_CoalGen_Share + CensusRegion, data = ld48),
       "z_WindCF", c("z_PctUrban", "Base_CoalGen_Share")),
  list("Wind_LD_dShare_WindIdeo",
       lm(d_Wind_Sh ~ z_WindCF + z_Base_Ideo + WindIdeo + z_PctUrban + EverDeregulated + Base_CoalGen_Share + CensusRegion, data = ld48),
       "WindIdeo", c("z_PctUrban", "Base_CoalGen_Share")),
  list("Wind_LD_dLogMWhPC_WindIdeo",
       lm(d_log1p_Wind_pc ~ z_WindCF + z_Base_Ideo + WindIdeo + z_PctUrban + EverDeregulated + Base_CoalGen_Share + CensusRegion, data = ld48),
       "WindIdeo", c("z_PctUrban", "Base_CoalGen_Share")),
  list("Wind_LD_dLogMWhPC_WindIdeo_PlusGP6",
       lm(d_log1p_Wind_pc ~ z_WindCF + z_Base_Ideo + WindIdeo + GreatPlains6 + z_PctUrban + EverDeregulated + CensusRegion, data = ld48),
       "WindIdeo", c("GreatPlains6", "z_PctUrban")),
  list("Solar_LD_dShare_SolarIdeo",
       lm(d_Solar_Sh ~ z_SolarCF + z_Base_Ideo + SolarIdeo + z_PctUrban + SolarUrb + EverDeregulated + CensusRegion, data = ld48),
       "SolarIdeo", c("z_PctUrban", "EverDeregulated")),
  list("Solar_LD_dLogShare_SolarIdeo",
       lm(d_log1p_Solar_Sh ~ z_SolarCF + z_Base_Ideo + SolarIdeo + z_PctUrban + SolarUrb + EverDeregulated + CensusRegion, data = ld48),
       "SolarIdeo", c("z_PctUrban", "EverDeregulated")),
  list("Solar_LD_dLogShare_SolarIdeo_NoBig3",
       lm(d_log1p_Solar_Sh ~ z_SolarCF + z_Base_Ideo + SolarIdeo + z_PctUrban + SolarUrb + EverDeregulated + CensusRegion,
          data = ld48 %>% filter(!State %in% c("CA", "NV", "AZ"))),
       "SolarIdeo", c("z_PctUrban", "EverDeregulated")),
  list("Solar_LD_dShare_RPS2020",
       lm(d_Solar_Sh ~ RPS_end + z_SolarCF + z_PctUrban + EverDeregulated + CensusRegion, data = ld48),
       "RPS_end", c("z_SolarCF", "z_PctUrban"))
)

sens_rows <- map_dfr(sens_specs, function(ss) {
  sm <- sensemakr(model = ss[[2]], treatment = ss[[3]], benchmark_covariates = ss[[4]], kd = 1, alpha = 0.05)
  st <- sm$sensitivity_stats
  tibble(
    model = ss[[1]], treatment = ss[[3]],
    est = st$estimate, se = st$se, t = st$t_statistic,
    r2yd_x = st$r2yd.x, rv_q = st$rv_q, rv_qa = st$rv_qa,
    df = st$dof
  )
})
write.csv(sens_rows, file.path(out_dir, "kill_c2_sensemakr_sensitivity.csv"), row.names = FALSE)
print(sens_rows %>% mutate(across(where(is.numeric), ~round(.x, 4))), width = 165)

# ==============================================================================
# SECTION 7: FORENSIC ADDENDUM (POLICY INCREMENTAL, HOLDOUT A ANATOMY, LAG 1-5, MFG PRE-TRENDS)
# ==============================================================================
cat("\n==============================================================================\n")
cat("SECTION 7: FORENSIC ADDENDUM — POLICY INCREMENTAL, HOLDOUT A, LAGS 1-5, MFG\n")
cat("==============================================================================\n")

cat("\n7A. Wind & Solar Policy Incremental Effects (Controlling for Resource x Year FE):\n")
print(df_td %>%
        filter(model %in% c("Wind_Policy_CtrlWindCFYr", "Solar_Policy_CtrlSolarCFYr", "Solar_RPSxSolarCF_CtrlYr"),
               dv %in% c("Gen_Wind_Share", "log1p_Wind_MWh_pc", "Gen_Solar_Share", "log1p_Solar_Share"),
               (grepl("HoldoutA", split) & fe == "State + Year") | (!grepl("HoldoutA", split) & fe == "State + CensusRegion^Year")) %>%
        select(model, split, dv, term, est, se, p, n) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), n = 70, width = 165)

cat("\n7B. Holdout A (10 Unseen States) State-by-State Anatomy (1998-2016 & 2016-2020):\n")
ha_anat <- chg_9820 %>%
  filter(holdout_state) %>%
  left_join(chg_9816 %>% select(State, Wind_2016 = Wind_end, Solar_2016 = Solar_end, RPS_2016 = RPS_end), by = "State") %>%
  select(State, CensusRegion, Base_Ideology, NREL_Wind_MeanCF, NREL_Solar_MeanCF,
         RPS_2016, RPS_2020 = RPS_end, Wind_2016, Wind_2020 = Wind_end,
         Solar_2016, Solar_2020 = Solar_end) %>%
  arrange(desc(Wind_2020))
print(ha_anat %>% mutate(across(where(is.numeric), ~round(.x, 3))), n = 15, width = 165)
write.csv(ha_anat, file.path(out_dir, "kill_c2_holdoutA_anatomy.csv"), row.names = FALSE)

cat("\n7C. Red/Zero-RPS vs Blue/High-RPS Wind Deployment (Exact Claim C2a Check across Splits):\n")
rps_wind_chk <- bind_rows(
  chg_9816 %>% filter(!holdout_state) %>% mutate(split = "Disc40_9816"),
  chg_9816 %>% filter( holdout_state) %>% mutate(split = "HoldA10_9816"),
  chg_9816 %>% mutate(split = "Full50_9816"),
  chg_9820 %>% mutate(split = "Full50_9820")
) %>%
  mutate(RPS_Grp = ifelse(RPS_end == 0, "ZeroRPS", "PositiveRPS")) %>%
  group_by(split, RPS_Grp) %>%
  summarise(n = n(), mean_RPS = mean(RPS_end, na.rm = TRUE), mean_Ideo = mean(Base_Ideology),
            mean_d_Wind_Sh = mean(d_Wind_Sh), mean_d_Wind_pc = mean(d_Wind_MWh_pc),
            mean_d_Solar_Sh = mean(d_Solar_Sh), .groups = "drop")
print(rps_wind_chk %>% mutate(across(where(is.numeric), ~round(.x, 2))), n = 20, width = 165)
write.csv(rps_wind_chk, file.path(out_dir, "kill_c2_zerorps_wind_check.csv"), row.names = FALSE)

cat("\n7D. Economic Tight Null Side-by-Side Across All 4 Splits (No_ND, State+Year, Lag 1):\n")
print(df_econ %>%
        filter(block == "5A_Splits_Bakken", sample == "No_ND", fe == "State+Year", wt == "Unwt",
               dv %in% c("log_RGDPpc", "log_JobsPC", "log_WagesPW", "log_EmpMfg", "Emp_Manufacturing_Share", "log_ElecPrice")) %>%
        select(tr, dv, split, est_1sd, se_1sd, p_nhst, delta_min05, p_tost_2pct, p_tost_3pct) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), n = 60, width = 165)

cat("\n7E. Economic Null Lag Profile (Lags 1-5, Full 50 excl ND, State+Year):\n")
print(df_econ %>%
        filter(block == "5B_LagProfile", split == "Full_NoND_9820") %>%
        select(tr, dv, lag = sample, est_1sd, se_1sd, p_nhst, delta_min05, p_tost_2pct, p_tost_3pct) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), n = 60, width = 165)

cat("\n7F. Manufacturing Share Forensic Pre-Trend Audit (Leads 1-2 vs Lags 1-3, Full 49 No-ND):\n")
mfg_rows <- list()
for (dv in c("log_EmpMfg", "Emp_Manufacturing_Share", "GDP_Manufacturing_Share")) {
  for (tr in c("climate_irt_lead2", "climate_irt_lead1", "climate_irt", "climate_irt_lag1", "climate_irt_lag2", "climate_irt_lag3",
               "RPS_binding_lead2", "RPS_binding_lead1", "RPS_binding", "RPS_binding_lag1", "RPS_binding_lag2", "RPS_binding_lag3")) {
    m1 <- feols(as.formula(paste0(dv, " ~ ", tr, " | State + Year")), data = d_full_20 %>% filter(State != "ND"), vcov = ~State)
    m2 <- feols(as.formula(paste0(dv, " ~ ", tr, " | State[Year] + Year")), data = d_full_20 %>% filter(State != "ND"), vcov = ~State)
    mfg_rows[[length(mfg_rows)+1]] <- extract_term(m1, paste0("^", tr, "$")) %>% mutate(dv = dv, fe = "State+Year")
    mfg_rows[[length(mfg_rows)+1]] <- extract_term(m2, paste0("^", tr, "$")) %>% mutate(dv = dv, fe = "StateTrends")
  }
}
df_mfg <- bind_rows(mfg_rows)
write.csv(df_mfg, file.path(out_dir, "kill_c2_mfg_pretrend_audit.csv"), row.names = FALSE)
print(df_mfg %>% filter(dv %in% c("log_EmpMfg", "Emp_Manufacturing_Share")) %>%
        select(dv, fe, term, est, se, p) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), n = 60, width = 165)

cat("\n7G. Solar & Wind PPML Summary + Negative EIA Solar Rows Audit:\n")
neg_sol <- d_full_20 %>% filter(Gen_Solar_Share < 0 | Gen_Solar_MWh_pc < 0) %>%
  select(State, Year, Gen_Solar_MWh, Gen_Solar_Share, Gen_Solar_MWh_pc)
cat("Negative EIA Solar rows:", nrow(neg_sol), "\n")
if (nrow(neg_sol) > 0) print(neg_sol, n = 20)
print(df_alt %>% filter(grepl("PPML", spec)) %>% select(block, split, dv, spec, est, se, p, n) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), n = 20, width = 165)

cat("\n=== ALL HOSTILE REVIEWER 2 KILL TESTS FOR BRANCH C2 COMPLETE ===\n")
