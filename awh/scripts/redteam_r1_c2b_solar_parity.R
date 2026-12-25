#!/usr/bin/env Rscript
# ==============================================================================
# RED-TEAM R1 — TARGET 2: C2b (2017-2020 Solar Grid-Parity Shift)
# UTILITY-SCALE vs. ROOFTOP RESIDENTIAL vs. DISTRIBUTED SOLAR KILL/TIGHTEN TEST
#
# Tests:
#   1. 1998-2020 Year-by-Year Event Study (Year x SolarCF x Base_Ideology,
#      controlling for PctUrban & SolarCF x PctUrban, State + CensusRegion^Year)
#   2. 2x2 Quadrants (1998-2016 vs 2016-2020) for Utility vs Rooftop vs Dist
#   3. Zero-RPS Cross-Section (2016-2020) & Full48 / NoCANVAZ cross-sections
#   4. Formal Panel Wave17_20 - Wave08_16 Wald Test (State+RegYr, State+Year,
#      State+DivYr, NoCANVAZ, Disc39, HoldoutA9)
#   5. Contiguous Border-Pairs (107 pairs, PairID^Year + State, State+PairID CL)
#   6. Permutation Inference (B = 500, Global & Within-Region Ideology Shuffle)
#   7. Policy & Electricity-Price Gating Mechanism Check (Utility vs Rooftop)
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(fixest)
})
setFixest_notes(FALSE)
options(scipen = 999, width = 170)
set.seed(20261225)

out_dir <- "awh/outputs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

raw <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds") %>%
  arrange(State, Year)
borders <- read_csv("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/state_borders.csv",
                    show_col_types = FALSE)

# Discovery-anchored standardization (exact match to kill_c2_two_transitions.R)
disc_st <- raw %>% filter(in_discovery, Year == 2000L)
scale_disc <- function(x, ref) (x - mean(ref, na.rm = TRUE)) / sd(ref, na.rm = TRUE)

d <- raw %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    RPS_binding_lag1 = lag(RPS_binding, 1),
    climate_irt_lag1 = lag(climate_irt, 1),
    log_Price_Elec_Res_lag1 = lag(log(Price_Elec_Res), 1),
    log_Price_Elec_Ind_lag1 = lag(log(Price_Elec_Ind), 1)
  ) %>%
  ungroup() %>%
  mutate(
    # Solar outcomes: Utility-Scale, Rooftop Residential, Distributed Total, + Benchmark Gen_Solar_Share
    Util_lin   = Solar_Util_pc_MMBtu,
    Util_log1p = log1p(Solar_Util_pc_MMBtu),
    Util_asinh = asinh(Solar_Util_pc_MMBtu),
    Res_lin    = Solar_Res_pc_MMBtu,
    Res_log1p  = log1p(Solar_Res_pc_MMBtu),
    Res_asinh  = asinh(Solar_Res_pc_MMBtu),
    Dist_lin   = Solar_Dist_pc_MMBtu,
    Dist_log1p = log1p(Solar_Dist_pc_MMBtu),
    Dist_asinh = asinh(Solar_Dist_pc_MMBtu),
    GenSol_lin   = Gen_Solar_Share,
    GenSol_log1p = log1p(pmax(Gen_Solar_Share, 0)),
    # Standardized covariates (Discovery-anchored)
    z_SolarCF   = scale_disc(NREL_Solar_MeanCF, disc_st$NREL_Solar_MeanCF),
    z_Base_Ideo = scale_disc(Base_Ideology,     disc_st$Base_Ideology),
    z_PctUrban  = scale_disc(PctUrban_2010,     disc_st$PctUrban_2010),
    SolarIdeo   = z_SolarCF * z_Base_Ideo,
    SolarUrb    = z_SolarCF * z_PctUrban,
    Post2008    = as.integer(Year >= 2008L),
    Post08_16   = as.integer(Year >= 2008L & Year <= 2016L),
    Wave17_20   = as.integer(Year >= 2017L),
    log_RGDPpc  = log(RealGDPPerCapita_2012USD)
  )

# Contiguous 48 states with NREL Solar CF
c48 <- d %>% filter(!is.na(NREL_Solar_MeanCF))
stopifnot(n_distinct(c48$State) == 48L)

extract_term <- function(mod, pattern, label = NULL) {
  ct <- coeftable(mod)
  idx <- grep(pattern, rownames(ct))
  if (length(idx) == 0L) {
    return(tibble(term = ifelse(is.null(label), pattern, label),
                  est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_, n = nobs(mod)))
  }
  idx <- idx[1]
  tibble(term = ifelse(is.null(label), rownames(ct)[idx], label),
         est = unname(ct[idx, 1]), se = unname(ct[idx, 2]),
         t = unname(ct[idx, 3]), p = unname(ct[idx, 4]), n = nobs(mod))
}

solar_dvs <- c("Util_lin", "Util_log1p", "Util_asinh",
               "Res_lin",  "Res_log1p",  "Res_asinh",
               "Dist_lin", "Dist_log1p", "Dist_asinh",
               "GenSol_lin", "GenSol_log1p")

# ==============================================================================
# PART 1: 1998-2020 YEAR-BY-YEAR EVENT STUDY (UTILITY vs ROOFTOP vs DISTRIBUTED)
# ==============================================================================
cat("==============================================================================\n")
cat("PART 1: 1998-2020 EVENT STUDY — UTILITY-SCALE vs ROOFTOP vs DISTRIBUTED SOLAR\n")
cat("==============================================================================\n")

es_rows <- list()
for (dv in solar_dvs) {
  m <- feols(as.formula(paste0(
    dv, " ~ i(Year, z_SolarCF, ref = 2000) + i(Year, z_Base_Ideo, ref = 2000) + i(Year, SolarIdeo, ref = 2000) + ",
    "i(Year, z_PctUrban, ref = 2000) + i(Year, SolarUrb, ref = 2000) | State + CensusRegion^Year"
  )), data = c48, vcov = ~State)
  ct <- coeftable(m)
  for (rn in rownames(ct)) {
    if (grepl("PctUrban|SolarUrb", rn)) next
    yr <- as.integer(sub(".*Year::([0-9]{4}):.*", "\\1", rn))
    comp <- case_when(
      grepl("SolarIdeo", rn)   ~ "SolarCF_x_BaseIdeo",
      grepl("z_SolarCF", rn)   ~ "SolarCF_Main",
      grepl("z_Base_Ideo", rn) ~ "BaseIdeo_Main",
      TRUE ~ "Other"
    )
    es_rows[[length(es_rows)+1]] <- tibble(
      dv = dv, component = comp, Year = yr,
      est = ct[rn,1], se = ct[rn,2], t = ct[rn,3], p = ct[rn,4], n = nobs(m)
    )
  }
}
df_es <- bind_rows(es_rows)
write_csv(df_es, file.path(out_dir, "redteam_r1_c2b_1_event_study.csv"))

cat("\n--- Event Study (2008-2020): SolarCF_Main & SolarCF_x_BaseIdeo (log1p Utility vs Rooftop vs Dist) ---\n")
es_tab <- df_es %>%
  filter(Year >= 2008, dv %in% c("Util_log1p", "Res_log1p", "Dist_log1p"),
         component %in% c("SolarCF_Main", "SolarCF_x_BaseIdeo")) %>%
  mutate(col = paste0(dv, "_", ifelse(component == "SolarCF_Main", "CF", "CFxIdeo")),
         val = sprintf("%+.3f(%.3f)", est, p)) %>%
  select(Year, col, val) %>%
  pivot_wider(names_from = col, values_from = val)
print(as.data.frame(es_tab), row.names = FALSE)

# ==============================================================================
# PART 2: 2x2 QUADRANTS (1998-2016 vs 2016-2020) — UTILITY vs ROOFTOP vs DIST
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 2: 2x2 QUADRANTS (1998-2016 vs 2016-2020) — UTILITY vs ROOFTOP vs DIST\n")
cat("==============================================================================\n")

med_scf <- median(disc_st$NREL_Solar_MeanCF, na.rm = TRUE)
med_id  <- median(disc_st$Base_Ideology, na.rm = TRUE)

make_win <- function(dat, y0, y1, wlbl) {
  dat %>%
    filter(Year %in% c(y0, y1)) %>%
    group_by(State) %>%
    summarise(
      window = wlbl,
      holdout_state = first(holdout_state),
      CensusRegion  = first(CensusRegion),
      z_SolarCF     = first(z_SolarCF),
      z_Base_Ideo   = first(z_Base_Ideo),
      z_PctUrban    = first(z_PctUrban),
      NREL_Solar_MeanCF = first(NREL_Solar_MeanCF),
      Base_Ideology = first(Base_Ideology),
      RPS_start     = RPS_binding[Year == y0],
      RPS_end       = RPS_binding[Year == y1],
      d_Util_lin    = Util_lin[Year == y1]   - Util_lin[Year == y0],
      d_Util_log1p  = Util_log1p[Year == y1] - Util_log1p[Year == y0],
      d_Util_asinh  = Util_asinh[Year == y1] - Util_asinh[Year == y0],
      d_Res_lin     = Res_lin[Year == y1]    - Res_lin[Year == y0],
      d_Res_log1p   = Res_log1p[Year == y1]  - Res_log1p[Year == y0],
      d_Res_asinh   = Res_asinh[Year == y1]  - Res_asinh[Year == y0],
      d_Dist_lin    = Dist_lin[Year == y1]   - Dist_lin[Year == y0],
      d_Dist_log1p  = Dist_log1p[Year == y1] - Dist_log1p[Year == y0],
      d_Dist_asinh  = Dist_asinh[Year == y1] - Dist_asinh[Year == y0],
      .groups = "drop"
    ) %>%
    mutate(
      Solar_Q = paste0(ifelse(NREL_Solar_MeanCF >= med_scf, "HighSolar", "LowSolar"), "_",
                       ifelse(Base_Ideology >= med_id, "Red", "Blue"))
    )
}

chg_9816 <- make_win(c48, 1998L, 2016L, "1998_2016")
chg_1620 <- make_win(c48, 2016L, 2020L, "2016_2020")
chg_9820 <- make_win(c48, 1998L, 2020L, "1998_2020")
chg_all  <- bind_rows(chg_9816, chg_1620, chg_9820)

quad_tbl <- chg_all %>%
  group_by(window, Solar_Q) %>%
  summarise(
    n = n(),
    Util_lin   = mean(d_Util_lin),   Util_log1p = mean(d_Util_log1p),
    Res_lin    = mean(d_Res_lin),    Res_log1p  = mean(d_Res_log1p),
    Dist_lin   = mean(d_Dist_lin),   Dist_log1p = mean(d_Dist_log1p),
    mean_RPS_end = mean(RPS_end, na.rm = TRUE),
    .groups = "drop"
  )
write_csv(quad_tbl, file.path(out_dir, "redteam_r1_c2b_2_quadrants.csv"))
print(as.data.frame(quad_tbl %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

# ==============================================================================
# PART 3: ZERO-RPS CROSS-SECTION (2016-2020) & FULL48 / NOCANVAZ CROSS-SECTIONS
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 3: 2016-2020 CROSS-SECTIONS (ZERO-RPS ONLY, FULL 48, NO CA/NV/AZ)\n")
cat("==============================================================================\n")

cs_rows <- list()
for (sub_nm in c("ZeroRPS_2016", "ZeroRPS_2020", "Full48", "Full45_NoCANVAZ", "Disc39", "HoldoutA9")) {
  sub <- chg_1620
  if (sub_nm == "ZeroRPS_2016")    sub <- sub %>% filter(RPS_start == 0)
  if (sub_nm == "ZeroRPS_2020")    sub <- sub %>% filter(RPS_end == 0)
  if (sub_nm == "Full45_NoCANVAZ") sub <- sub %>% filter(!(State %in% c("CA", "NV", "AZ")))
  if (sub_nm == "Disc39")          sub <- sub %>% filter(!holdout_state)
  if (sub_nm == "HoldoutA9")       sub <- sub %>% filter(holdout_state)

  for (dv in c("d_Util_lin", "d_Util_log1p", "d_Util_asinh",
               "d_Res_lin",  "d_Res_log1p",  "d_Res_asinh",
               "d_Dist_lin", "d_Dist_log1p", "d_Dist_asinh")) {
    fml <- if (grepl("^ZeroRPS", sub_nm)) {
      as.formula(paste0(dv, " ~ z_SolarCF + z_Base_Ideo"))
    } else {
      as.formula(paste0(dv, " ~ z_SolarCF * z_Base_Ideo + z_PctUrban"))
    }
    m <- lm(fml, data = sub)
    ct <- summary(m)$coefficients
    r2 <- summary(m)$r.squared
    for (rn in setdiff(rownames(ct), "(Intercept)")) {
      cs_rows[[length(cs_rows)+1]] <- tibble(
        subset = sub_nm, dv = dv, term = rn,
        est = ct[rn,1], se = ct[rn,2], t = ct[rn,3], p = ct[rn,4],
        r2 = r2, n = nobs(m)
      )
    }
  }
}
df_cs <- bind_rows(cs_rows)
write_csv(df_cs, file.path(out_dir, "redteam_r1_c2b_3_cross_section_1620.csv"))

print(as.data.frame(df_cs %>%
  filter(subset %in% c("ZeroRPS_2016", "Full48", "Full45_NoCANVAZ"),
         dv %in% c("d_Util_lin", "d_Util_log1p", "d_Res_lin", "d_Res_log1p", "d_Dist_log1p"),
         term %in% c("z_SolarCF", "z_Base_Ideo", "z_SolarCF:z_Base_Ideo")) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# PART 4: FORMAL PANEL Wave17_20 - Wave08_16 WALD TEST (ALL FEs & SAMPLES)
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 4: FORMAL PANEL Wave17_20 - Wave08_16 WALD TEST\n")
cat("==============================================================================\n")

# Build border-pair panel for 48 contiguous states (107 pairs)
pair_sol <- bind_rows(
  borders %>% transmute(PairID, State = State1),
  borders %>% transmute(PairID, State = State2)
) %>%
  left_join(c48, by = "State")

gp_specs <- list(
  list(lbl = "Full48_RegYr",         dat = c48,                                             fe = "State + CensusRegion^Year",   vc = ~State),
  list(lbl = "Full48_TWFE",          dat = c48,                                             fe = "State + Year",                vc = ~State),
  list(lbl = "Full48_DivYr",         dat = c48,                                             fe = "State + CensusDivision^Year", vc = ~State),
  list(lbl = "Full45_NoCANVAZ_RegYr",dat = c48 %>% filter(!(State %in% c("CA","NV","AZ"))), fe = "State + CensusRegion^Year",   vc = ~State),
  list(lbl = "Disc39_RegYr",         dat = c48 %>% filter(!holdout_state),                  fe = "State + CensusRegion^Year",   vc = ~State),
  list(lbl = "HoldoutA9_TWFE",       dat = c48 %>% filter(holdout_state),                   fe = "State + Year",                vc = ~State),
  list(lbl = "BorderPairs107",       dat = pair_sol,                                        fe = "State + PairID^Year",         vc = ~State + PairID),
  list(lbl = "BorderPairs_NoCANVAZ", dat = pair_sol %>% filter(!(State %in% c("CA","NV","AZ"))), fe = "State + PairID^Year",    vc = ~State + PairID)
)

gp_rows <- list()
for (sp in gp_specs) {
  for (dv in solar_dvs) {
    # Levels vs Pre-2008
    m_lvl <- feols(as.formula(paste0(
      dv, " ~ Post08_16:z_SolarCF + Post08_16:z_Base_Ideo + Post08_16:SolarIdeo + ",
      "Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:SolarIdeo + ",
      "Post08_16:z_PctUrban + Post08_16:SolarUrb + Wave17_20:z_PctUrban + Wave17_20:SolarUrb | ", sp$fe
    )), data = sp$dat, vcov = sp$vc)
    # Exact Delta = Wave17_20 - Post08_16 (via Post2008 + Wave17_20!)
    m_del <- feols(as.formula(paste0(
      dv, " ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:SolarIdeo + ",
      "Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:SolarIdeo + ",
      "Post2008:z_PctUrban + Post2008:SolarUrb + Wave17_20:z_PctUrban + Wave17_20:SolarUrb | ", sp$fe
    )), data = sp$dat, vcov = sp$vc)

    for (tr in c("^(Post08_16:z_SolarCF|z_SolarCF:Post08_16)$",
                 "^(Post08_16:z_Base_Ideo|z_Base_Ideo:Post08_16)$",
                 "^(Post08_16:SolarIdeo|SolarIdeo:Post08_16)$",
                 "^(Wave17_20:z_SolarCF|z_SolarCF:Wave17_20)$",
                 "^(Wave17_20:z_Base_Ideo|z_Base_Ideo:Wave17_20)$",
                 "^(Wave17_20:SolarIdeo|SolarIdeo:Wave17_20)$")) {
      lbl <- sub("\\^\\(([^|]+)\\|.*", "\\1", tr)
      gp_rows[[length(gp_rows)+1]] <- extract_term(m_lvl, tr, lbl) %>%
        mutate(test = "Period_vs_Pre08", spec = sp$lbl, dv = dv)
    }
    for (tr in c("^(Wave17_20:z_SolarCF|z_SolarCF:Wave17_20)$",
                 "^(Wave17_20:z_Base_Ideo|z_Base_Ideo:Wave17_20)$",
                 "^(Wave17_20:SolarIdeo|SolarIdeo:Wave17_20)$")) {
      lbl <- sub("\\^\\(([^|]+)\\|.*", "\\1", tr)
      gp_rows[[length(gp_rows)+1]] <- extract_term(m_del, tr, lbl) %>%
        mutate(test = "Delta_Wave1720_minus_0816", spec = sp$lbl, dv = dv)
    }
  }
}
df_gp <- bind_rows(gp_rows)
write_csv(df_gp, file.path(out_dir, "redteam_r1_c2b_4_wave_wald_and_borderpairs.csv"))

cat("\n--- 4A. Period_vs_Pre08 & Delta_Wave1720_minus_0816 (Full48_RegYr & BorderPairs107) ---\n")
print(as.data.frame(df_gp %>%
  filter(spec %in% c("Full48_RegYr", "Full45_NoCANVAZ_RegYr", "BorderPairs107"),
         dv %in% c("Util_lin", "Util_log1p", "Util_asinh", "Res_lin", "Res_log1p", "Res_asinh", "Dist_log1p")) %>%
  select(spec, test, dv, term, est, se, p) %>%
  arrange(spec, dv, test, term) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# PART 5: PERMUTATION INFERENCE (B = 500) ON UTILITY vs ROOFTOP vs DISTRIBUTED
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 5: PERMUTATION INFERENCE (B = 500, GLOBAL & WITHIN-REGION IDEO SHUFFLE)\n")
cat("==============================================================================\n")

B <- 500L
set.seed(20261225)
st_df48 <- c48 %>% distinct(State, CensusRegion, z_Base_Ideo, z_SolarCF)

perm_dvs <- c("Util_lin", "Util_log1p", "Util_asinh",
              "Res_lin",  "Res_log1p",  "Res_asinh",
              "Dist_log1p")

# Pre-generate the 500 global & within-region ideology shuffles once (common random numbers!)
shuf_glob <- vector("list", B)
shuf_reg  <- vector("list", B)
shuf_cf_g <- vector("list", B)
shuf_cf_r <- vector("list", B)
for (b in seq_len(B)) {
  shuf_glob[[b]] <- setNames(sample(st_df48$z_Base_Ideo), st_df48$State)
  sr <- st_df48 %>% group_by(CensusRegion) %>% mutate(zp = sample(z_Base_Ideo), zc = sample(z_SolarCF)) %>% ungroup()
  shuf_reg[[b]]  <- setNames(sr$zp, sr$State)
  shuf_cf_g[[b]] <- setNames(sample(st_df48$z_SolarCF), st_df48$State)
  shuf_cf_r[[b]] <- setNames(sr$zc, sr$State)
}

perm_rows <- list()
match_term <- function(nms, pat) {
  idx <- grep(pat, nms)
  if (length(idx) == 0L) stop("Term not found: ", pat, " in ", paste(nms, collapse = ", "))
  nms[idx[1]]
}

for (dv in perm_dvs) {
  fml <- as.formula(paste0(
    dv, " ~ Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:SolarIdeo + ",
    "Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:SolarIdeo + ",
    "Post2008:z_PctUrban + Post2008:SolarUrb + Wave17_20:z_PctUrban + Wave17_20:SolarUrb | State + CensusRegion^Year"
  ))
  m0 <- feols(fml, data = c48, vcov = ~State)
  ct0 <- coeftable(m0)
  rn0 <- rownames(ct0)
  t_post_si  <- match_term(rn0, "^(Post2008:SolarIdeo|SolarIdeo:Post2008)$")
  t_w17_si   <- match_term(rn0, "^(Wave17_20:SolarIdeo|SolarIdeo:Wave17_20)$")
  t_w17_ideo <- match_term(rn0, "^(Wave17_20:z_Base_Ideo|z_Base_Ideo:Wave17_20)$")
  t_w17_cf   <- match_term(rn0, "^(Wave17_20:z_SolarCF|z_SolarCF:Wave17_20)$")
  terms_chk  <- c(t_post_si, t_w17_si, t_w17_ideo, t_w17_cf)
  lbls_chk   <- c("Post2008:SolarIdeo", "Delta_Wave17:SolarIdeo", "Delta_Wave17:z_Base_Ideo", "Delta_Wave17:z_SolarCF")
  obs_b <- setNames(sapply(terms_chk, function(t) ct0[t, 1]), lbls_chk)
  obs_p <- setNames(sapply(terms_chk, function(t) ct0[t, 4]), lbls_chk)

  mat_g <- matrix(NA_real_, nrow = B, ncol = length(terms_chk), dimnames = list(NULL, lbls_chk))
  mat_r <- matrix(NA_real_, nrow = B, ncol = length(terms_chk), dimnames = list(NULL, lbls_chk))
  df_p <- c48
  for (b in seq_len(B)) {
    # Shuffle Ideology globally (tests SolarIdeo & Base_Ideo)
    df_p$z_Base_Ideo <- unname(shuf_glob[[b]][df_p$State])
    df_p$SolarIdeo   <- df_p$z_SolarCF * df_p$z_Base_Ideo
    mg <- feols(fml, data = df_p)
    mat_g[b, 1:3] <- unname(coef(mg)[terms_chk[1:3]])

    # Shuffle Ideology within CensusRegion
    df_p$z_Base_Ideo <- unname(shuf_reg[[b]][df_p$State])
    df_p$SolarIdeo   <- df_p$z_SolarCF * df_p$z_Base_Ideo
    mr <- feols(fml, data = df_p)
    mat_r[b, 1:3] <- unname(coef(mr)[terms_chk[1:3]])

    # Also shuffle z_SolarCF globally and within-region (tests Delta_Wave17:z_SolarCF!)
    df_pc <- c48
    df_pc$z_SolarCF <- unname(shuf_cf_g[[b]][df_pc$State])
    df_pc$SolarIdeo <- df_pc$z_SolarCF * df_pc$z_Base_Ideo
    df_pc$SolarUrb  <- df_pc$z_SolarCF * df_pc$z_PctUrban
    mgc <- feols(fml, data = df_pc)
    mat_g[b, 4] <- unname(coef(mgc)[terms_chk[4]])

    df_pc$z_SolarCF <- unname(shuf_cf_r[[b]][df_pc$State])
    df_pc$SolarIdeo <- df_pc$z_SolarCF * df_pc$z_Base_Ideo
    df_pc$SolarUrb  <- df_pc$z_SolarCF * df_pc$z_PctUrban
    mrc <- feols(fml, data = df_pc)
    mat_r[b, 4] <- unname(coef(mrc)[terms_chk[4]])
  }
  for (tr in lbls_chk) {
    perm_rows[[length(perm_rows)+1]] <- tibble(
      dv = dv, term = tr,
      obs_est = obs_b[tr], obs_p_cluster = obs_p[tr],
      B = B,
      p_perm_global = (1 + sum(abs(mat_g[, tr]) >= abs(obs_b[tr]), na.rm = TRUE)) / (B + 1),
      p_perm_within_reg = (1 + sum(abs(mat_r[, tr]) >= abs(obs_b[tr]), na.rm = TRUE)) / (B + 1)
    )
  }
}
df_perm <- bind_rows(perm_rows)
write_csv(df_perm, file.path(out_dir, "redteam_r1_c2b_5_permutation_B500.csv"))
print(as.data.frame(df_perm %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ==============================================================================
# PART 6: MECHANISM CHECK — POLICY (RPS/IRT) & RETAIL PRICE GATING (UTIL vs RES)
# ==============================================================================
cat("\n==============================================================================\n")
cat("PART 6: MECHANISM CHECK — RPS, CLIMATE IRT, & RESIDENTIAL PRICE GATING\n")
cat("==============================================================================\n")

mech_rows <- list()
for (dv in c("Util_log1p", "Res_log1p", "Dist_log1p", "Util_lin", "Res_lin")) {
  # RPS_binding_lag1 x Wave17_20 (controlling for SolarCF x Year)
  m1 <- feols(as.formula(paste0(dv, " ~ RPS_binding_lag1 * Wave17_20 + i(Year, z_SolarCF) | State + CensusRegion^Year")),
              data = c48, vcov = ~State)
  m2 <- feols(as.formula(paste0(dv, " ~ climate_irt_lag1 * Wave17_20 + i(Year, z_SolarCF) | State + CensusRegion^Year")),
              data = c48, vcov = ~State)
  m3 <- feols(as.formula(paste0(dv, " ~ log_Price_Elec_Res_lag1 * Wave17_20 + i(Year, z_SolarCF) | State + CensusRegion^Year")),
              data = c48, vcov = ~State)
  m4 <- feols(as.formula(paste0(dv, " ~ RPS_binding_lag1 + climate_irt_lag1 + log_Price_Elec_Res_lag1 + i(Year, z_SolarCF) | State + CensusRegion^Year")),
              data = c48, vcov = ~State)
  for (tr in c("^RPS_binding_lag1$", "RPS_binding_lag1:Wave17_20")) {
    mech_rows[[length(mech_rows)+1]] <- extract_term(m1, tr) %>% mutate(dv = dv, model = "RPS_x_Wave17")
  }
  for (tr in c("^climate_irt_lag1$", "climate_irt_lag1:Wave17_20")) {
    mech_rows[[length(mech_rows)+1]] <- extract_term(m2, tr) %>% mutate(dv = dv, model = "IRT_x_Wave17")
  }
  for (tr in c("^log_Price_Elec_Res_lag1$", "log_Price_Elec_Res_lag1:Wave17_20")) {
    mech_rows[[length(mech_rows)+1]] <- extract_term(m3, tr) %>% mutate(dv = dv, model = "ResPrice_x_Wave17")
  }
  for (tr in c("^RPS_binding_lag1$", "^climate_irt_lag1$", "^log_Price_Elec_Res_lag1$")) {
    mech_rows[[length(mech_rows)+1]] <- extract_term(m4, tr) %>% mutate(dv = dv, model = "HorseRace_All3")
  }
}
df_mech <- bind_rows(mech_rows)
write_csv(df_mech, file.path(out_dir, "redteam_r1_c2b_6_policy_price_mechanism.csv"))
print(as.data.frame(df_mech %>%
  filter(dv %in% c("Util_log1p", "Res_log1p", "Dist_log1p")) %>%
  select(model, dv, term, est, se, p) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

cat("\n=== RED-TEAM R1 TARGET 2 (C2b SOLAR PARITY) COMPLETE ===\n")
