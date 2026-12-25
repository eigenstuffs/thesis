# ==============================================================================
# Wave-3 Hunter 11: Angles C & D
# Angle C: Early 1993-1998 Shor-McCarty Polarization & Pre-Climate Decoupling
# Angle D: Intra-Party Dispersion & Extremism (h_dem_sd, h_rep_sd, h_chamber_sd, mean-median skew)
# STRICT DISCOVERY LOCK: 40 Discovery States ONLY, Year <= 2016 ONLY
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(tibble)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir  <- file.path(base_dir, "awh/outputs")

panel <- readRDS(file.path(out_dir, "hunt11_discovery_panel.rds"))
stopifnot(n_distinct(panel$State) == 40, max(panel$Year) <= 2016)

borders <- read_csv(file.path(base_dir, "awh/data_cache/state_borders.csv"), show_col_types = FALSE) %>%
  filter(State1 %in% unique(panel$State), State2 %in% unique(panel$State))
stopifnot(nrow(borders) == 72)

bp_df <- bind_rows(
  borders %>% select(PairID, State = State1),
  borders %>% select(PairID, State = State2)
) %>%
  left_join(panel, by = "State", relationship = "many-to-many")

extract_fe <- function(mod, label_list) {
  ct <- coeftable(mod)
  if (is.null(ct) || nrow(ct) == 0) return(tibble())
  tibble(
    term = rownames(ct),
    est  = ct[, 1],
    se   = ct[, 2],
    t    = ct[, 3],
    p    = ct[, 4],
    n    = nobs(mod),
    r2_within = tryCatch(fitstat(mod, "wr2")[[1]], error = function(e) NA_real_)
  ) %>% bind_cols(as_tibble(label_list))
}

# ==============================================================================
# ANGLE C: 1993-1998 vs 1999-2016 — When Did Climate Policy Decouple from Economic Policy?
# ==============================================================================
# First, standardize outcomes (z-scores across Discovery 1993-2016) so cross-outcome slopes are directly comparable!
# Note: Flip Caughey-Warshaw economic & social so HIGHER = MORE LIBERAL (matching ClimSum_93_16 & Statutory_6)
panel_c <- panel %>%
  mutate(
    EconLib_std    = as.numeric(scale(-policy_updated_economic)),
    SocLib_std     = as.numeric(scale(-policy_updated_social)),
    ClimSum_std    = as.numeric(scale(ClimSum_93_16)),
    Stat6_std      = as.numeric(scale(Statutory_6)),
    VolExec6_std   = as.numeric(scale(VolExec_6)),
    ClimMinusEcon  = ClimSum_std - EconLib_std,
    StatMinusEcon  = Stat6_std - EconLib_std,
    Era = case_when(
      Year <= 1998 ~ "1993_1998",
      Year <= 2004 ~ "1999_2004",
      Year <= 2010 ~ "2005_2010",
      TRUE         ~ "2011_2016"
    ),
    Post98 = as.integer(Year >= 1999),
    Post06 = as.integer(Year >= 2007)
  )

# 1. Cross-sectional year-by-year correlations & slopes (1996-2016, where >=36 Discovery states have Shor-McCarty!)
# Also include 1993-1995 pooled for completeness (remember N=8..13 states in 1993-1995!)
c1_yr <- list()
for (yr in 1996:2016) {
  sub <- panel_c %>% filter(Year == yr, BothChambers)
  for (y in c("ClimSum_std", "Stat6_std", "VolExec6_std", "EconLib_std", "SocLib_std", "ClimMinusEcon")) {
    # Univariate correlations and OLS slopes on ChamberMedian and MajorityMedian, plus horse-race
    m_ch <- lm(as.formula(paste0(y, " ~ ChamberMedian")), data = sub)
    m_mj <- lm(as.formula(paste0(y, " ~ MajorityMedian")), data = sub)
    m_hr <- lm(as.formula(paste0(y, " ~ ChamberMedian + MajorityMedian")), data = sub)
    m_pd <- lm(as.formula(paste0(y, " ~ PartyDiffs")), data = sub)
    c1_yr[[length(c1_yr) + 1]] <- tibble(
      Year = yr, outcome = y, n = nrow(sub),
      cor_Chamb = cor(sub[[y]], sub$ChamberMedian, use = "complete.obs"),
      cor_Maj   = cor(sub[[y]], sub$MajorityMedian, use = "complete.obs"),
      cor_Polar = cor(sub[[y]], sub$PartyDiffs, use = "complete.obs"),
      cor_WithEcon = cor(sub[[y]], sub$EconLib_std, use = "complete.obs"),
      cor_WithSoc  = cor(sub[[y]], sub$SocLib_std, use = "complete.obs"),
      b_Chamb_uni = coef(m_ch)["ChamberMedian"],
      b_Maj_uni   = coef(m_mj)["MajorityMedian"],
      b_Chamb_hr  = coef(m_hr)["ChamberMedian"],
      b_Maj_hr    = coef(m_hr)["MajorityMedian"],
      b_Polar_uni = coef(m_pd)["PartyDiffs"]
    )
  }
}
c1_yr_df <- bind_rows(c1_yr)
write_csv(c1_yr_df, file.path(out_dir, "hunt11_angleC1_yearly_evolution_1996_2016.csv"))

cat("=== ANGLE C1: Year-by-Year Cross-Sectional Alignment (1996-2016): Climate vs Econ vs Social ===\n")
c1_yr_df %>%
  filter(outcome %in% c("ClimSum_std", "Stat6_std", "EconLib_std", "SocLib_std")) %>%
  select(Year, outcome, n, cor_Chamb, cor_Maj, cor_WithEcon, cor_WithSoc) %>%
  pivot_wider(names_from = outcome, values_from = c(cor_Chamb, cor_WithEcon)) %>%
  select(Year, n, starts_with("cor_Chamb_"), cor_WithEcon_ClimSum_std, cor_WithEcon_Stat6_std) %>%
  print(n = 25, width = 160)

# 2. Era-Specific Within-State TWFE (1993-1998 vs 1999-2004 vs 2005-2010 vs 2011-2016)
# AND Formal Era Interaction Test (Post98 and Post06)
c2_era <- list()
for (y in c("ClimSum_std", "Stat6_std", "VolExec6_std", "EconLib_std", "SocLib_std", "ClimMinusEcon", "StatMinusEcon")) {
  sub <- panel_c %>% filter(!is.na(.data[[y]]), BothChambers)
  # Interaction with Post98 (1993-1998 vs 1999-2016) and Era dummies
  m_p98_ch <- feols(as.formula(paste0(y, " ~ ChamberMedian * Post98 | State + Year")), data = sub, cluster = ~State)
  m_p98_mj <- feols(as.formula(paste0(y, " ~ MajorityMedian * Post98 | State + Year")), data = sub, cluster = ~State)
  m_p98_hr <- feols(as.formula(paste0(y, " ~ (ChamberMedian + MajorityMedian) * Post98 | State + Year")), data = sub, cluster = ~State)
  m_era_ch <- feols(as.formula(paste0(y, " ~ i(Era, ChamberMedian) | State + Year")), data = sub, cluster = ~State)
  m_era_mj <- feols(as.formula(paste0(y, " ~ i(Era, MajorityMedian) | State + Year")), data = sub, cluster = ~State)

  c2_era[[length(c2_era) + 1]] <- extract_fe(m_p98_ch, list(outcome = y, model = "Chamb_x_Post98"))
  c2_era[[length(c2_era) + 1]] <- extract_fe(m_p98_mj, list(outcome = y, model = "Maj_x_Post98"))
  c2_era[[length(c2_era) + 1]] <- extract_fe(m_p98_hr, list(outcome = y, model = "HR_x_Post98"))
  c2_era[[length(c2_era) + 1]] <- extract_fe(m_era_ch, list(outcome = y, model = "Chamb_by_Era"))
  c2_era[[length(c2_era) + 1]] <- extract_fe(m_era_mj, list(outcome = y, model = "Maj_by_Era"))
}
c2_era_df <- bind_rows(c2_era)
write_csv(c2_era_df, file.path(out_dir, "hunt11_angleC2_era_decoupling.csv"))

cat("\n=== ANGLE C2: Within-State Era Slopes (1993-98 vs 1999-04 vs 2005-10 vs 2011-16) ===\n")
c2_era_df %>%
  filter(model %in% c("Chamb_by_Era", "Chamb_x_Post98")) %>%
  select(outcome, model, term, est, se, t, p) %>%
  print(n = 60, width = 140)

# 3. Pre-1998 Baseline Polarization Predicting Subsequent 1999-2016 Policy Trajectory (Long-Diff / Cohort Check)
# Using 1996-1998 average Shor-McCarty (available for 38-39 Discovery states!)
base9698 <- panel_c %>%
  filter(Year %in% 1996:1998, BothChambers) %>%
  group_by(State) %>%
  summarise(
    Base9698_Chamb = mean(ChamberMedian, na.rm = TRUE),
    Base9698_Maj   = mean(MajorityMedian, na.rm = TRUE),
    Base9698_Polar = mean(PartyDiffs, na.rm = TRUE),
    Base9698_Dist  = mean(PartyDistance, na.rm = TRUE),
    Base9698_RepSD = mean(RepSD, na.rm = TRUE),
    Base9698_DemSD = mean(DemSD, na.rm = TRUE),
    Base9698_Econ  = mean(EconLib_std, na.rm = TRUE),
    Base9698_Clim  = mean(ClimSum_93_16, na.rm = TRUE),
    .groups = "drop"
  )

end1416 <- panel_c %>%
  filter(Year %in% 2014:2016) %>%
  group_by(State) %>%
  summarise(
    End1416_Clim  = mean(ClimSum_93_16, na.rm = TRUE),
    End1416_Stat6 = mean(Statutory_6, na.rm = TRUE),
    End1416_Vol6  = mean(VolExec_6, na.rm = TRUE),
    End1416_IRT   = mean(climate_irt, na.rm = TRUE),
    End1416_Econ  = mean(EconLib_std, na.rm = TRUE),
    .groups = "drop"
  )

ld_96_16 <- base9698 %>%
  inner_join(end1416, by = "State") %>%
  mutate(
    dClim_96_16 = End1416_Clim - Base9698_Clim,
    dEcon_96_16 = End1416_Econ - Base9698_Econ
  )
cat("\n=== ANGLE C3: Does 1996-1998 Baseline Polarization Predict 1998->2016 Climate Growth? (N=", nrow(ld_96_16), ") ===\n")
c3_res <- bind_rows(
  extract_fe(feols(dClim_96_16 ~ Base9698_Polar + Base9698_Chamb + Base9698_Econ, data = ld_96_16, vcov = "HC1"), list(dv = "dClim_96_16")),
  extract_fe(feols(End1416_IRT ~ Base9698_Polar + Base9698_Chamb + Base9698_Econ, data = ld_96_16, vcov = "HC1"), list(dv = "End1416_IRT")),
  extract_fe(feols(End1416_Stat6 ~ Base9698_Polar + Base9698_Chamb + Base9698_Econ, data = ld_96_16, vcov = "HC1"), list(dv = "End1416_Stat6")),
  extract_fe(feols(End1416_Vol6 ~ Base9698_Polar + Base9698_Chamb + Base9698_Econ, data = ld_96_16, vcov = "HC1"), list(dv = "End1416_Vol6")),
  extract_fe(feols(dEcon_96_16 ~ Base9698_Polar + Base9698_Chamb + Base9698_Econ, data = ld_96_16, vcov = "HC1"), list(dv = "dEcon_96_16"))
)
write_csv(c3_res, file.path(out_dir, "hunt11_angleC3_baseline9698_longdiff.csv"))
print(c3_res %>% select(dv, term, est, se, t, p, n), n = 30)

# ==============================================================================
# ANGLE D: Intra-Party Dispersion & Extremism (DemSD, RepSD, ChamberSD, Skewness)
# ==============================================================================
# Test direct effects on policy levels, policy gridlock (|d_climate_irt|, total new adoptions),
# and partisan ratchet interactions (RepSD * UnifiedRep_SM, DemSD * UnifiedDem_SM, RepSkew * UnifiedRep_SM)
panel_d <- panel %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    AbsChange_Clim = abs(ClimSum_93_16 - lag(ClimSum_93_16)),
    AnyAdopt_6     = Adopt_VolExec_Count + Adopt_Stat_Count,
    PosChange_IRT  = pmax(0, climate_irt - lag(climate_irt)),
    NegChange_IRT  = pmax(0, -(climate_irt - lag(climate_irt)))
  ) %>%
  ungroup()

d_outcomes <- c("climate_irt", "Statutory_6", "VolExec_6", "ClimSum_93_16",
                "x_rps_targets_bindingonly", "policy_updated_economic", "policy_updated_social",
                "AbsChange_Clim", "AnyAdopt_6", "Adopt_Stat_Count", "Adopt_VolExec_Count")

d_results <- list()
for (y in d_outcomes) {
  sub <- panel_d %>% filter(!is.na(.data[[y]]), BothChambers)
  bp_sub <- bp_df %>%
    arrange(PairID, State, Year) %>%
    group_by(PairID, State) %>%
    mutate(AbsChange_Clim = abs(ClimSum_93_16 - lag(ClimSum_93_16)),
           AnyAdopt_6 = Adopt_VolExec_Count + Adopt_Stat_Count) %>%
    ungroup() %>%
    filter(!is.na(.data[[y]]), BothChambers)

  for (sp in c("TWFE", "RegionYear", "StateTrend", "BorderPair72")) {
    run_d <- function(rhs, mlabel) {
      if (sp == "BorderPair72") {
        mod <- feols(as.formula(paste0(y, " ~ ", rhs, " | State + PairID^Year")), data = bp_sub, cluster = ~State + PairID)
      } else {
        fe_rhs <- switch(sp, TWFE = "State + Year", RegionYear = "State + CensusRegion^Year", StateTrend = "State + Year + State[Year]")
        mod <- feols(as.formula(paste0(y, " ~ ", rhs, " | ", fe_rhs)), data = sub, cluster = ~State)
      }
      extract_fe(mod, list(outcome = y, model = mlabel, spec = sp))
    }

    # D1: Intra-party SDs controlling for ChamberMedian + PartyDiffs
    d_results[[length(d_results) + 1]] <- run_d("DemSD + RepSD + ChamberMedian + PartyDiffs", "D1_PartySDs")
    # D2: ChamberSD controlling for ChamberMedian
    d_results[[length(d_results) + 1]] <- run_d("ChamberSD + ChamberMedian", "D2_ChamberSD")
    # D3: Intra-party skewness (mean - median) controlling for ChamberMedian
    d_results[[length(d_results) + 1]] <- run_d("DemSkew + RepSkew + ChamberMedian", "D3_PartySkew")
    # D4: Partisan control x own-party SD (does homogeneous Rep majority block more?)
    d_results[[length(d_results) + 1]] <- run_d("UnifiedRep_SM * RepSD + UnifiedDem_SM * DemSD + ChamberMedian", "D4_Control_x_SD")
    # D5: Partisan control x own-party Skew (does right-skewed Rep wing block more?)
    d_results[[length(d_results) + 1]] <- run_d("UnifiedRep_SM * RepSkew + UnifiedDem_SM * DemSkew + ChamberMedian", "D5_Control_x_Skew")
  }
}

d_df <- bind_rows(d_results)
write_csv(d_df, file.path(out_dir, "hunt11_angleD_dispersion_extremism.csv"))

cat("\n=== ANGLE D: Significant Dispersion / Extremism Hits (p < 0.05 in TWFE or RegionYear) ===\n")
d_df %>%
  filter(spec %in% c("TWFE", "RegionYear"),
         !term %in% c("ChamberMedian", "PartyDiffs", "UnifiedRep_SM", "UnifiedDem_SM"),
         p < 0.05) %>%
  select(outcome, model, spec, term, est, se, t, p, n) %>%
  arrange(p) %>%
  print(n = 80, width = 160)
