# ==============================================================================
# Wave-3 Hunter 11: Final Targeted Forensics & Verification Checks
# 1. Angle A: Binned ChamberMedian S-curve + VIF + Narrow-Flip LOSO on d2_econ
# 2. Angle B: Stacked Hazard Difference-in-Slopes (0->1 vs 0->2) + LOSO + BorderPair72,
#    Balanced-Window (0..5) Sun-Abraham & LP-DiD (TWFE + RegionYear) for RepTakeover & SplitLeg
# 3. Angle C: 1996-98 Baseline Polarization x Ideology interaction + Era test for VolExec reversal
# 4. Angle D: Complete audit of all Angle D hits (incl. gridlock) + Lead/LOSO check on DemSkew/RepSD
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
    n    = nobs(mod)
  ) %>% bind_cols(as_tibble(label_list))
}

# ==============================================================================
# CHECK 1: Angle A — Binned ChamberMedian Shape + Exact VIF + Narrow-Flip d2_econ LOSO
# ==============================================================================
sub_a <- panel %>%
  filter(BothChambers) %>%
  mutate(
    ChambBin = cut(ChamberMedian,
                   breaks = c(-Inf, -0.6, -0.2, 0.2, 0.6, Inf),
                   labels = c("1_DeepDem(<-0.6)", "2_ModDem(-0.6,-0.2)", "3_Center(-0.2,0.2)",
                              "4_ModRep(0.2,0.6)", "5_DeepRep(>0.6)")),
    ChambBin = relevel(ChambBin, ref = "3_Center(-0.2,0.2)")
  )

cat("=== CHECK 1A: Observations per ChamberMedian Bin (Discovery 1993-2016) ===\n")
print(table(sub_a$ChambBin, sub_a$UnifiedRep_SM))

m_vif <- feols(MajorityMedian ~ ChamberMedian | State + Year, data = sub_a)
wr2_vif <- fitstat(m_vif, "wr2")[[1]]
cat(sprintf("\nExact Within-State-Year R2(MajorityMedian ~ ChamberMedian) = %.4f | VIF = %.2f\n",
            wr2_vif, 1 / (1 - wr2_vif)))

bin_res <- list()
for (y in c("climate_irt", "Statutory_6", "x_rps_targets_bindingonly", "policy_updated_economic", "policy_updated_social")) {
  d_y <- sub_a %>% filter(!is.na(.data[[y]]))
  bin_res[[length(bin_res) + 1]] <- extract_fe(
    feols(as.formula(paste0(y, " ~ ChambBin + MajorityMedian | State + Year")), data = d_y, cluster = ~State),
    list(outcome = y, spec = "TWFE_Binned_Plus_Maj"))
  bin_res[[length(bin_res) + 1]] <- extract_fe(
    feols(as.formula(paste0(y, " ~ ChambBin + UnifiedRep_SM + SplitLeg_SM | State + Year")), data = d_y, cluster = ~State),
    list(outcome = y, spec = "TWFE_Binned_Plus_Ctrl"))
}
bin_df <- bind_rows(bin_res)
write_csv(bin_df, file.path(out_dir, "hunt11_08_angleA_binned_scurve.csv"))
cat("\n=== CHECK 1B: Binned ChamberMedian S-Curve (Ref = Center [-0.2, +0.2]) ===\n")
print(bin_df %>% filter(spec == "TWFE_Binned_Plus_Maj") %>% select(outcome, term, est, se, t, p), n = 40, width = 140)

# Check Narrow-Flip d2_econ LOSO (and list the exact narrow-flip state-years!)
panel_flips <- panel %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    d2_econ = lead(policy_updated_economic, 1) - lag(policy_updated_economic, 1),
    d2_stat6 = lead(Statutory_6, 1) - lag(Statutory_6, 1),
    d2_irt = lead(climate_irt, 1) - lag(climate_irt, 1),
    SignedFlip_Narrow = ifelse(abs(d_MajorityMedian) > 0.5 & abs(d_ChamberMedian) < 0.30, sign(d_MajorityMedian), 0),
    SignedFlip_Broad  = ifelse(abs(d_MajorityMedian) > 0.5 & abs(d_ChamberMedian) >= 0.30, sign(d_MajorityMedian), 0)
  ) %>%
  ungroup()

cat("\nExact Narrow-Flip State-Years (|d_Maj|>0.5 & |d_Chamb|<0.30):\n")
nf_list <- panel_flips %>% filter(SignedFlip_Narrow != 0) %>%
  select(State, Year, d_MajorityMedian, d_ChamberMedian, SignedFlip_Narrow, d2_econ, d2_stat6, d2_irt)
write_csv(nf_list, file.path(out_dir, "hunt11_08_narrow_flip_events.csv"))
print(nf_list, n = 40, width = 140)

# ==============================================================================
# CHECK 2: Angle B — Stacked Hazard Difference-in-Slopes (0->1 vs 0->2) + LOSO + LP-DiD
# ==============================================================================
ord6 <- c("w_ghg_targets_21", "w_ee_21", "w4_environment_state_rps_21",
          "w_gg_rr_21", "w_mgpo_21", "w_complete_streets_21")

haz0_long <- bind_rows(lapply(ord6, function(item) {
  panel %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(prev = lag(.data[[item]]), curr = .data[[item]]) %>%
    ungroup() %>%
    filter(BothChambers, !is.na(prev), !is.na(curr), prev == 0) %>%
    mutate(item = item, go_vol = as.integer(curr == 1), go_stat = as.integer(curr >= 2)) %>%
    select(State, Year, CensusRegion, item, UnifiedRep_SM, SplitLeg_SM, ChamberMedian, MajorityMedian, PartyDiffs, go_vol, go_stat)
}))

# Stack go_vol (is_Stat = 0) and go_stat (is_Stat = 1) to test the EXACT formal difference-in-slopes!
haz0_stacked <- bind_rows(
  haz0_long %>% mutate(is_Stat = 0L, adopt = go_vol),
  haz0_long %>% mutate(is_Stat = 1L, adopt = go_stat)
)

# Border-pair version of stacked hazard
haz0_bp <- bind_rows(
  borders %>% select(PairID, State = State1),
  borders %>% select(PairID, State = State2)
) %>%
  left_join(haz0_stacked, by = "State", relationship = "many-to-many")

haz_wedge <- bind_rows(
  extract_fe(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + Year^is_Stat + item^is_Stat,
                   data = haz0_stacked, cluster = ~State),
             list(spec = "TWFE_StackedHazard")),
  extract_fe(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat,
                   data = haz0_stacked, cluster = ~State),
             list(spec = "RegionYear_StackedHazard")),
  extract_fe(feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + PairID^Year^is_Stat + item^is_Stat,
                   data = haz0_bp, cluster = ~State + PairID),
             list(spec = "BorderPair72_StackedHazard")),
  extract_fe(feols(adopt ~ is_Stat * (ChamberMedian + MajorityMedian) | State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat,
                   data = haz0_stacked, cluster = ~State),
             list(spec = "RegionYear_HR_StackedHazard"))
)
write_csv(haz_wedge, file.path(out_dir, "hunt11_08_angleB_stacked_hazard_wedge.csv"))

cat("\n=== CHECK 2A: Formal Stacked Hazard Difference-in-Slopes (Adopt Statutory vs Adopt Voluntary from 0) ===\n")
print(haz_wedge %>% select(spec, term, est, se, t, p, n), n = 30, width = 150)

# LOSO on RegionYear Stacked Hazard Difference-in-Slopes (all 39 Discovery states)
states_39 <- sort(unique(haz0_stacked$State))
loso_haz <- bind_rows(lapply(states_39, function(st_drop) {
  m <- feols(adopt ~ is_Stat * (UnifiedRep_SM + SplitLeg_SM) | State^is_Stat + CensusRegion^Year^is_Stat + item^is_Stat,
             data = haz0_stacked %>% filter(State != st_drop), cluster = ~State)
  tibble(
    dropped = st_drop,
    b_Stat_x_Rep = coef(m)["is_Stat:UnifiedRep_SM"], p_Stat_x_Rep = pvalue(m)["is_Stat:UnifiedRep_SM"],
    b_Stat_x_Split = coef(m)["is_Stat:SplitLeg_SM"], p_Stat_x_Split = pvalue(m)["is_Stat:SplitLeg_SM"]
  )
}))
write_csv(loso_haz, file.path(out_dir, "hunt11_08_angleB_hazard_loso.csv"))
cat(sprintf("Stacked Hazard LOSO (RegionYear, 39 states): Stat*UnifRep range [%.4f, %.4f], max_p=%.6f (%.0f%% p<.05) | Stat*SplitLeg range [%.4f, %.4f], max_p=%.6f (%.0f%% p<.05)\n",
            min(loso_haz$b_Stat_x_Rep), max(loso_haz$b_Stat_x_Rep), max(loso_haz$p_Stat_x_Rep), 100*mean(loso_haz$p_Stat_x_Rep < .05),
            min(loso_haz$b_Stat_x_Split), max(loso_haz$b_Stat_x_Split), max(loso_haz$p_Stat_x_Split), 100*mean(loso_haz$p_Stat_x_Split < .05)))

# ==============================================================================
# CHECK 2B: Clean LP-DiD (h = -3..+5) for Rep Takeover (0->1) AND Divided Leg (0->1)
# (Avoids sparse rel_t >= 12 tails and enforces clean-control condition!)
# ==============================================================================
# LP-DiD following Dube, Girardi, Jorda, Taylor (2023):
# Treatment event: D_it = 1 if UnifiedRep_SM switches 0 -> 1 at t (first switch since 1998)
# Clean controls for horizon h >= 0: states with UnifiedRep_SM == 0 for all s in [t-1, t+h]
# Outcome: y_{i,t+h} - y_{i,t-1}
p98 <- panel %>% filter(Year >= 1998, BothChambers) %>% arrange(State, Year)

run_lpdid <- function(df, treat_var, y_vars, horizons = c(-3, -2, 0, 1, 2, 3, 4, 5), fe_type = "RegionYear") {
  # Mark first transition 0 -> 1
  df2 <- df %>%
    group_by(State) %>%
    mutate(
      tr = .data[[treat_var]],
      tr_prev = lag(tr, 1),
      sw = as.integer(!is.na(tr) & !is.na(tr_prev) & tr == 1 & tr_prev == 0)
    ) %>%
    ungroup()

  out <- list()
  for (y in y_vars) {
    for (h in horizons) {
      # Build horizon dataset
      dh <- df2 %>%
        group_by(State) %>%
        mutate(
          y_base = lag(.data[[y]], 1),
          y_h    = if (h >= 0) lead(.data[[y]], h) else lag(.data[[y]], abs(h)),
          dy     = y_h - y_base,
          # Clean control: tr == 0 at t-1 and never treated in [t, t+max(h,0)]
          future_tr = if (h >= 0) {
            sapply(seq_along(tr), function(idx) {
              end_i <- min(length(tr), idx + h)
              any(tr[idx:end_i] == 1, na.rm = TRUE)
            })
          } else {
            tr == 1
          },
          is_clean_ctrl = (!is.na(tr_prev) & tr_prev == 0 & !future_tr),
          is_treated    = (sw == 1)
        ) %>%
        ungroup() %>%
        filter((is_treated | is_clean_ctrl), !is.na(dy))

      if (sum(dh$is_treated) < 5) next
      fe_rhs <- ifelse(fe_type == "RegionYear", "CensusRegion^Year", "Year")
      mod <- feols(as.formula(paste0("dy ~ is_treated | ", fe_rhs)), data = dh, cluster = ~State)
      out[[length(out) + 1]] <- extract_fe(mod, list(treat = treat_var, outcome = y, h = h, spec = fe_type,
                                                     n_treated = sum(dh$is_treated)))
    }
  }
  bind_rows(out)
}

lpdid_rep_ry <- run_lpdid(p98, "UnifiedRep_SM", c("VolExec_6", "Statutory_6", "VolExec_Diff6", "climate_irt"), fe_type = "RegionYear")
lpdid_rep_tw <- run_lpdid(p98, "UnifiedRep_SM", c("VolExec_6", "Statutory_6", "VolExec_Diff6", "climate_irt"), fe_type = "Year")
lpdid_spl_ry <- run_lpdid(p98, "SplitLeg_SM",   c("VolExec_6", "Statutory_6", "VolExec_Diff6", "climate_irt"), fe_type = "RegionYear")

lpdid_all <- bind_rows(lpdid_rep_ry, lpdid_rep_tw, lpdid_spl_ry)
write_csv(lpdid_all, file.path(out_dir, "hunt11_08_angleB_lpdid.csv"))

cat("\n=== CHECK 2B: LP-DiD Event Study (Clean Controls, h = -3..+5, Region x Year FE) ===\n")
lpdid_all %>%
  filter(spec == "RegionYear") %>%
  select(treat, outcome, h, est, se, t, p, n_treated, n) %>%
  print(n = 80, width = 140)

# Also compute balanced-window (rel_t in 0..5) Sun-Abraham ATT with Region x Year + 39-state LOSO!
always_rep <- p98 %>% group_by(State) %>% summarise(first_rep = first(UnifiedRep_SM[order(Year)]), .groups="drop") %>%
  filter(first_rep == 1) %>% pull(State)
first_rep_yr <- p98 %>% filter(!(State %in% always_rep)) %>% group_by(State) %>%
  summarise(cohort_rep = ifelse(any(UnifiedRep_SM == 1), min(Year[UnifiedRep_SM == 1]), 10000L), .groups = "drop")
es_df <- p98 %>% filter(!(State %in% always_rep)) %>% left_join(first_rep_yr, by = "State")

# Window 0..5 average ATT via sunab bin.rel
for (y in c("VolExec_6", "Statutory_6", "VolExec_Diff6")) {
  m_ry <- feols(as.formula(paste0(y, " ~ sunab(cohort_rep, Year, ref.p = -1, bin.rel = list('post05' = 0:5)) | State + CensusRegion^Year")), data = es_df, cluster = ~State)
  ct   <- coeftable(m_ry)
  idx  <- grep("post05", rownames(ct))[1]
  cat(sprintf("Balanced-Window (h=0..5) SunAb RegionYear [%s]: est = %.3f (SE=%.3f, t=%.2f, p=%.5f)\n",
              y, ct[idx, 1], ct[idx, 2], ct[idx, 3], ct[idx, 4]))
}

# ==============================================================================
# CHECK 3: Angle C — Baseline 1996-98 Polarization x Ideology Interaction
# ==============================================================================
base9698 <- panel %>%
  filter(Year %in% 1996:1998, BothChambers) %>%
  group_by(State) %>%
  summarise(
    Base9698_Chamb = mean(ChamberMedian, na.rm = TRUE),
    Base9698_Polar = mean(PartyDiffs, na.rm = TRUE),
    Base9698_Econ  = mean(-policy_updated_economic, na.rm = TRUE),
    Base9698_Clim  = mean(ClimSum_93_16, na.rm = TRUE),
    .groups = "drop"
  )
end1416 <- panel %>%
  filter(Year %in% 2014:2016) %>%
  group_by(State) %>%
  summarise(
    End1416_Clim  = mean(ClimSum_93_16, na.rm = TRUE),
    End1416_Stat6 = mean(Statutory_6, na.rm = TRUE),
    End1416_IRT   = mean(climate_irt, na.rm = TRUE),
    .groups = "drop"
  )
ld <- inner_join(base9698, end1416, by = "State") %>% mutate(dClim_96_16 = End1416_Clim - Base9698_Clim)
c3_int <- bind_rows(
  extract_fe(feols(dClim_96_16 ~ Base9698_Polar * Base9698_Chamb + Base9698_Econ, data = ld, vcov = "HC1"), list(dv = "dClim_96_16")),
  extract_fe(feols(End1416_Stat6 ~ Base9698_Polar * Base9698_Chamb + Base9698_Econ, data = ld, vcov = "HC1"), list(dv = "End1416_Stat6")),
  extract_fe(feols(End1416_IRT ~ Base9698_Polar * Base9698_Chamb + Base9698_Econ, data = ld, vcov = "HC1"), list(dv = "End1416_IRT"))
)
write_csv(c3_int, file.path(out_dir, "hunt11_08_angleC_polar_x_chamb_9698.csv"))
cat("\n=== CHECK 3: 1996-98 Baseline Polarization x Ideology Interaction -> 2014-16 Climate Policy ===\n")
print(c3_int %>% select(dv, term, est, se, t, p, n), n = 20)

# ==============================================================================
# CHECK 4: Angle D — Complete Multi-Spec Audit (Which terms pass >=3 of 4 specs?)
# ==============================================================================
d_all <- read_csv(file.path(out_dir, "hunt11_angleD_dispersion_extremism.csv"), show_col_types = FALSE)
d_audit <- d_all %>%
  filter(!term %in% c("ChamberMedian", "PartyDiffs", "UnifiedRep_SM", "UnifiedDem_SM")) %>%
  group_by(outcome, model, term) %>%
  summarise(
    n_specs = n(),
    n_p05   = sum(p < 0.05, na.rm = TRUE),
    n_p10   = sum(p < 0.10, na.rm = TRUE),
    same_sign = (all(est > 0) | all(est < 0)),
    est_twfe = est[spec == "TWFE"][1], p_twfe = p[spec == "TWFE"][1],
    est_ry   = est[spec == "RegionYear"][1], p_ry = p[spec == "RegionYear"][1],
    est_tr   = est[spec == "StateTrend"][1], p_tr = p[spec == "StateTrend"][1],
    est_bp   = est[spec == "BorderPair72"][1], p_bp = p[spec == "BorderPair72"][1],
    .groups = "drop"
  ) %>%
  filter(n_p05 >= 2) %>%
  arrange(desc(n_p05), p_ry)
write_csv(d_audit, file.path(out_dir, "hunt11_08_angleD_multispec_audit.csv"))

cat("\n=== CHECK 4: Angle D Multi-Spec Audit (All dispersion/skew terms with >=2/4 specs at p < 0.05) ===\n")
print(d_audit, n = 40, width = 180)
