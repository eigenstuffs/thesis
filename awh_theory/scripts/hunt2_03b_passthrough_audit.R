#!/usr/bin/env Rscript
# hunt2_03b_passthrough_audit.R
# STRICTLY Discovery 35 (split == "discovery").
# Deep audit of Territory 1 findings:
#   1) Grid-import amplification check (base_net_import values, REC vs Reg subgroups, long-difference)
#   2) Ruthless audit of sunab(first_cost3) pass-through & rate-incidence finding:
#      - Controlling for log(seds_NGEID) (state electric natural gas price)
#      - LOSO on sunab ATT (Res, Ind, Ratio)
#      - Clean LP-DiD (Dube et al. 2023) for h = -4..+6
#      - Cohort-by-cohort inspection of price trajectories around first_cost3

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
})

options(width = 160)

panel_raw <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds")
df <- panel_raw %>% filter(split == "discovery", abb != "DC")
rm(panel_raw)
stopifnot(n_distinct(df$abb) == 35, all(df$split == "discovery"), !("DC" %in% df$abb))

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs"

df <- df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    pure_rec_market = as.integer(abb %in% c("IL", "MA", "MD", "ME", "NJ", "OH", "PA", "RI")),
    base_gen_to_sales = mean(gen_to_sales[year %in% 1998:2006], na.rm = TRUE),
    base_net_import = 1 - base_gen_to_sales,
    eff_tgt = lbnl_rps_effective_target_pct,
    ln_ng_elec = ifelse(!is.na(seds_NGEID) & seds_NGEID > 0, log(seds_NGEID), NA_real_)
  ) %>%
  ungroup()

cat("================================================================================\n")
cat("1. AUDIT OF GRID-IMPORT AMPLIFICATION (17 COST-REPORTING STATES)\n")
cat("================================================================================\n")
cost_df <- df %>% filter(!is.na(lbnl_rps_cost_pct_bill))

# Print state-level base_net_import, pure_rec_market, min/max eff_tgt, min/max cost, and within-state slope
st_slopes <- cost_df %>%
  group_by(abb) %>%
  summarise(
    n = n(),
    pure_rec = first(pure_rec_market),
    ever_dereg = first(EverDeregulated),
    base_gen_sales = first(base_gen_to_sales),
    base_net_import = first(base_net_import),
    eff_min = min(eff_tgt), eff_max = max(eff_tgt), eff_span = eff_max - eff_min,
    cost_min = min(lbnl_rps_cost_pct_bill), cost_max = max(lbnl_rps_cost_pct_bill),
    within_slope = if (n() >= 3 && sd(eff_tgt) > 0.1) coef(lm(lbnl_rps_cost_pct_bill ~ eff_tgt))[2] else NA_real_,
    .groups = "drop"
  ) %>%
  arrange(desc(base_net_import))
print(st_slopes, n = 20)
write_csv(st_slopes, file.path(out_dir, "hunt2_cost_state_slopes.csv"))

cat("\nCross-sectional correlation of within-state marginal cost slope with base_net_import (excluding HI n=1):\n")
st_valid <- st_slopes %>% filter(!is.na(within_slope))
cat("All 16 states:  Pearson r =", cor(st_valid$within_slope, st_valid$base_net_import),
    "| Spearman rho =", cor(st_valid$within_slope, st_valid$base_net_import, method = "spearman"),
    "| p(Spearman) =", cor.test(st_valid$within_slope, st_valid$base_net_import, method = "spearman")$p.value, "\n")
st_nova <- st_valid %>% filter(abb != "VA")
cat("Excl. VA (15):  Pearson r =", cor(st_nova$within_slope, st_nova$base_net_import),
    "| Spearman rho =", cor(st_nova$within_slope, st_nova$base_net_import, method = "spearman"),
    "| p(Spearman) =", cor.test(st_nova$within_slope, st_nova$base_net_import, method = "spearman")$p.value, "\n")

cat("\nSubgroup TWFE: eff_tgt * base_net_import SEPARATELY in pure_rec_market == 1 vs 0:\n")
m_rec1 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, data = filter(cost_df, pure_rec_market == 1), cluster = ~abb)
m_rec0 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, data = filter(cost_df, pure_rec_market == 0), cluster = ~abb)
m_rec0_nova <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, data = filter(cost_df, pure_rec_market == 0, abb != "VA"), cluster = ~abb)
cat("Pure REC markets (8 states, N=", m_rec1$nobs, "):\n"); print(coeftable(m_rec1))
cat("Non-REC / Regulated (8 states, N=", m_rec0$nobs, "):\n"); print(coeftable(m_rec0))
cat("Non-REC excl. VA (7 states, N=", m_rec0_nova$nobs, "):\n"); print(coeftable(m_rec0_nova))

# Check also using elisb_net_import_share (EIA interstate electricity flow / total electric input)
df <- df %>%
  group_by(abb) %>%
  mutate(base_elisb_imp = mean(elisb_net_import_share[year %in% 1998:2006], na.rm = TRUE)) %>%
  ungroup()
m_elisb <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * base_elisb_imp | abb + year,
                 data = filter(df, !is.na(lbnl_rps_cost_pct_bill)), cluster = ~abb)
cat("\nAlternative import measure (EIA SEDS ELISB net import share 1998-2006):\n")
print(coeftable(m_elisb))

cat("\n================================================================================\n")
cat("2. RUTHLESS AUDIT OF PASS-THROUGH EVENT STUDY (first_cost3 >= 3%)\n")
cat("================================================================================\n")
cost_cohort <- df %>%
  group_by(abb) %>%
  summarise(
    first_cost3 = suppressWarnings(min(year[!is.na(lbnl_rps_cost_pct_bill) & lbnl_rps_cost_pct_bill >= 3])),
    .groups = "drop"
  ) %>%
  mutate(first_cost3 = ifelse(is.infinite(first_cost3), 10000, first_cost3))

es_df <- df %>%
  left_join(cost_cohort, by = "abb") %>%
  filter(year >= 2000, year <= 2025)

# 2A. Control for natural gas electric price (1998-2024)
es_ng <- es_df %>% filter(year <= 2024, !is.na(ln_ng_elec))
m_ng_res <- feols(ln_p_elec_res ~ sunab(first_cost3, year, ref.p = -1) + ln_ng_elec | abb + year, data = es_ng, cluster = ~abb)
m_ng_ind <- feols(ln_p_elec_ind ~ sunab(first_cost3, year, ref.p = -1) + ln_ng_elec | abb + year, data = es_ng, cluster = ~abb)
m_ng_rat <- feols(ln_res_ind_ratio ~ sunab(first_cost3, year, ref.p = -1) + ln_ng_elec | abb + year, data = es_ng, cluster = ~abb)

cat("Sun-Abraham ATT CONTROLLING FOR log(electric natural gas price) (2000-2024):\n")
cat("Res:  "); print(coeftable(summary(m_ng_res, agg = "ATT")))
cat("Ind:  "); print(coeftable(summary(m_ng_ind, agg = "ATT")))
cat("Ratio:"); print(coeftable(summary(m_ng_rat, agg = "ATT")))

# 2B. LOSO on sunab(first_cost3) dropping each of the 10 treated states one by one!
treated10 <- cost_cohort %>% filter(first_cost3 < 10000) %>% pull(abb) %>% sort()
loso_es <- lapply(treated10, function(st) {
  sub <- filter(es_df, abb != st)
  mr <- summary(feols(ln_p_elec_res ~ sunab(first_cost3, year, ref.p = -1) | abb + year, data = sub, cluster = ~abb), agg = "ATT")
  mi <- summary(feols(ln_p_elec_ind ~ sunab(first_cost3, year, ref.p = -1) | abb + year, data = sub, cluster = ~abb), agg = "ATT")
  mt <- summary(feols(ln_res_ind_ratio ~ sunab(first_cost3, year, ref.p = -1) | abb + year, data = sub, cluster = ~abb), agg = "ATT")
  tibble(
    dropped = st,
    res_att = coeftable(mr)["ATT", 1], res_p = coeftable(mr)["ATT", 4],
    ind_att = coeftable(mi)["ATT", 1], ind_p = coeftable(mi)["ATT", 4],
    rat_att = coeftable(mt)["ATT", 1], rat_p = coeftable(mt)["ATT", 4]
  )
}) %>% bind_rows()
cat("\nLOSO on Sun-Abraham ATT (dropping each of 10 treated states):\n")
print(loso_es, n = 15)

# 2C. Clean LP-DiD (Dube et al. 2023) for crossing >= 3% RPS cost (horizons h = -4 to +6)
# Clean controls: not-yet-treated through t+h (first_cost3 > year + max(0, h)) or never-treated (first_cost3 == 10000)
# Treated: D_it = 1 iff year == first_cost3
cat("\n--- Clean LP-DiD (Dube et al. 2023): Crossing >= 3% RPS Cost ---\n")
lpdid_df <- es_df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    treat_event = as.integer(year == first_cost3),
    treated_yet = as.integer(year >= first_cost3)
  ) %>%
  ungroup()

run_lpdid <- function(data, yvar, horizons = -4:6) {
  out <- lapply(horizons, function(h) {
    if (h == -1) return(tibble(outcome = yvar, h = -1, est = 0, se = 0, p_val = NA_real_, n = NA_integer_, n_tr = NA_integer_))
    tmp <- data %>%
      arrange(abb, year) %>%
      group_by(abb) %>%
      mutate(
        y_base = lag(.data[[yvar]], 1),
        y_h = if (h >= 0) lead(.data[[yvar]], h) else lag(.data[[yvar]], -h),
        dy = y_h - y_base
      ) %>%
      ungroup() %>%
      # Clean control condition: either newly treated at t (treat_event == 1),
      # OR clean control (not yet treated at max(t, t+h))
      filter(
        !is.na(dy),
        treat_event == 1 | (first_cost3 > year + max(0, h))
      )
    n_tr <- sum(tmp$treat_event == 1)
    if (n_tr < 3) return(tibble(outcome = yvar, h = h, est = NA_real_, se = NA_real_, p_val = NA_real_, n = nrow(tmp), n_tr = n_tr))
    m <- feols(dy ~ treat_event | year, data = tmp, cluster = ~abb)
    ct <- coeftable(m)
    tibble(outcome = yvar, h = h, est = ct["treat_event", 1], se = ct["treat_event", 2],
           p_val = ct["treat_event", 4], n = m$nobs, n_tr = n_tr)
  })
  bind_rows(out)
}

lp_all <- bind_rows(
  run_lpdid(lpdid_df, "ln_p_elec_res"),
  run_lpdid(lpdid_df, "ln_p_elec_ind"),
  run_lpdid(lpdid_df, "ln_res_ind_ratio")
)
write_csv(lp_all, file.path(out_dir, "hunt2_territory1_lpdid_cost3.csv"))
print(lp_all, n = 40)

# Also LP-DiD controlling for change in natural gas price (d_ln_ng_elec = ln_ng(t+h) - ln_ng(t-1))!
cat("\n--- Clean LP-DiD Controlling for Electric Natural Gas Price Change ---\n")
run_lpdid_ng <- function(data, yvar, horizons = c(-3, -2, 0, 1, 2, 3, 4, 5)) {
  lapply(horizons, function(h) {
    tmp <- data %>%
      arrange(abb, year) %>%
      group_by(abb) %>%
      mutate(
        dy = (if (h >= 0) lead(.data[[yvar]], h) else lag(.data[[yvar]], -h)) - lag(.data[[yvar]], 1),
        dng = (if (h >= 0) lead(ln_ng_elec, h) else lag(ln_ng_elec, -h)) - lag(ln_ng_elec, 1)
      ) %>%
      ungroup() %>%
      filter(!is.na(dy), !is.na(dng), treat_event == 1 | (first_cost3 > year + max(0, h)))
    m <- feols(dy ~ treat_event + dng | year, data = tmp, cluster = ~abb)
    ct <- coeftable(m)
    tibble(outcome = yvar, h = h, est = ct["treat_event", 1], se = ct["treat_event", 2],
           p_val = ct["treat_event", 4], n = m$nobs, n_tr = sum(tmp$treat_event == 1))
  }) %>% bind_rows()
}
lp_ng <- bind_rows(
  run_lpdid_ng(lpdid_df, "ln_p_elec_res"),
  run_lpdid_ng(lpdid_df, "ln_p_elec_ind"),
  run_lpdid_ng(lpdid_df, "ln_res_ind_ratio")
)
print(lp_ng, n = 30)

# Inspect state-by-state raw price changes around first_cost3 (-1 to +3)
cat("\n--- Raw State-by-State Price Changes (t-1 to t+3) for the 10 States Crossing >=3% Cost ---\n")
es_df %>%
  filter(first_cost3 < 10000) %>%
  group_by(abb, first_cost3) %>%
  summarise(
    p_res_m1 = electricityprice_res_real2024[year == first_cost3 - 1][1],
    p_res_p3 = electricityprice_res_real2024[year == min(2025, first_cost3 + 3)][1],
    d_ln_res = log(p_res_p3 / p_res_m1),
    p_ind_m1 = electricityprice_ind_real2024[year == first_cost3 - 1][1],
    p_ind_p3 = electricityprice_ind_real2024[year == min(2025, first_cost3 + 3)][1],
    d_ln_ind = log(p_ind_p3 / p_ind_m1),
    d_ln_rat = d_ln_res - d_ln_ind,
    .groups = "drop"
  ) %>%
  arrange(first_cost3) %>%
  print(n = 15)

cat("\nDONE hunt2_03b_passthrough_audit.R\n")
