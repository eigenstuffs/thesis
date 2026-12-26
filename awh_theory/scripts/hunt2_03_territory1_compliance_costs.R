#!/usr/bin/env Rscript
# hunt2_03_territory1_compliance_costs.R
# STRICTLY Discovery 35 (split == "discovery").
# Territory 1: Deep Anatomy & Causal/Panel Modeling of:
#   1A) Convexity & Drivers of LBNL RPS Compliance Costs (lbnl_rps_cost_pct_bill)
#   1B) Drivers of RPS Shortfalls (rps_shortfall_pct) & Cost-vs-Shortfall Tradeoff
#   1C) Pass-through of Compliance Costs to EIA Retail Electricity Prices (Res, Ind, Ratio)
#   1D) Leave-One-State-Out (LOSO) Robustness & Event Study (LP-DiD) around High-Cost Thresholds
# STRICT FE DISCIPLINE: ONLY State + Year FE (| abb + year, cluster = ~abb). NO trends, NO region*year.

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

# Construct clean time-invariant baselines and lagged variables for Discovery 35
df <- df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    # Pure restructured REC-market indicator (excluding VA which re-regulated Dominion in 2007 and OR which only deregulated >1MW C&I)
    pure_rec_market = as.integer(abb %in% c("IL", "MA", "MD", "ME", "NJ", "OH", "PA", "RI")),
    # Baseline grid import reliance (1998-2006 pre-cost-period mean)
    base_gen_to_sales = mean(gen_to_sales[year %in% 1998:2006], na.rm = TRUE),
    base_net_import = 1 - base_gen_to_sales,
    # Lagged time-varying import reliance
    lag_gen_to_sales = lag(gen_to_sales, 1),
    lag_net_import = 1 - lag_gen_to_sales,
    # Best renewable capacity factor (standardized composite of wind and solar CF)
    # Note HI & AK have NA for NREL_Wind_MeanCF/Solar_MeanCF
    eff_tgt = lbnl_rps_effective_target_pct,
    eff_tgt_sq = eff_tgt^2,
    hl_tgt = x_rps_binding_audited,
    hl_tgt_sq = hl_tgt^2,
    # Target bins for nonparametric convexity check
    eff_bin = cut(eff_tgt, breaks = c(-0.01, 5, 10, 15, 20, 30, 100),
                  labels = c("0-5%", "5-10%", "10-15%", "15-20%", "20-30%", "30%+")),
    # Full-panel RPS cost (0 when no binding RPS; NA if state has binding RPS but missing LBNL cost)
    rps_cost_full = case_when(
      !is.na(lbnl_rps_cost_pct_bill) ~ lbnl_rps_cost_pct_bill,
      x_rps_binding_audited == 0 & (is.na(lbnl_rps_target_pct) | lbnl_rps_target_pct == 0) ~ 0,
      TRUE ~ NA_real_
    ),
    rps_cost_full_lag1 = lag(rps_cost_full, 1),
    # Cost cap / shortfall flags
    shortfall_gt5 = as.integer(rps_shortfall_pct > 5),
    shortfall_gt10 = as.integer(rps_shortfall_pct > 10),
    # Real price levels & logs
    p_res = electricityprice_res_real2024,
    p_ind = electricityprice_ind_real2024,
    p_all = electricityprice_real2024
  ) %>%
  ungroup()

# Standardize continuous moderators across the 17 cost-reporting states (or 33 NREL states) for clean interaction interpretability
cost_df <- df %>% filter(!is.na(lbnl_rps_cost_pct_bill))
ach_df  <- df %>% filter(!is.na(lbnl_rps_achievement_pct))

cat("================================================================================\n")
cat("1A. NONPARAMETRIC CONVEXITY CHECK: COMPLIANCE COST BY EFFECTIVE TARGET BIN\n")
cat("================================================================================\n")
cat(sprintf("Cost sample: N = %d state-years, %d states, years %d-%d\n",
            nrow(cost_df), n_distinct(cost_df$abb), min(cost_df$year), max(cost_df$year)))

bin_summary <- cost_df %>%
  group_by(eff_bin) %>%
  summarise(
    n = n(),
    n_st = n_distinct(abb),
    mean_cost = mean(lbnl_rps_cost_pct_bill),
    med_cost = median(lbnl_rps_cost_pct_bill),
    sd_cost = sd(lbnl_rps_cost_pct_bill),
    p90_cost = quantile(lbnl_rps_cost_pct_bill, 0.90),
    mean_cost_dereg = mean(lbnl_rps_cost_pct_bill[pre21_Dereg == 1]),
    mean_cost_reg = mean(lbnl_rps_cost_pct_bill[pre21_Dereg == 0]),
    mean_cost_rec = mean(lbnl_rps_cost_pct_bill[pure_rec_market == 1]),
    mean_cost_nonrec = mean(lbnl_rps_cost_pct_bill[pure_rec_market == 0]),
    states = paste(sort(unique(abb)), collapse = ","),
    .groups = "drop"
  )
print(bin_summary, n = 10)
write_csv(bin_summary, file.path(out_dir, "hunt2_cost_by_target_bin.csv"))

# Same bin summary EXCLUDING VA (check whether VA 15-20% at 10-15% eff target distorts the bin!)
cat("\n--- Bin Summary EXCLUDING VA ---\n")
cost_df %>%
  filter(abb != "VA") %>%
  group_by(eff_bin) %>%
  summarise(
    n = n(),
    n_st = n_distinct(abb),
    mean_cost = mean(lbnl_rps_cost_pct_bill),
    med_cost = median(lbnl_rps_cost_pct_bill),
    mean_cost_rec = mean(lbnl_rps_cost_pct_bill[pure_rec_market == 1]),
    mean_cost_nonrec = mean(lbnl_rps_cost_pct_bill[pure_rec_market == 0]),
    .groups = "drop"
  ) %>% print(n = 10)

# Also check VT (legacy hydro 55-63% target at 1.2% cost!) and ME (legacy hydro 30-63% target!)
cat("\n--- Bin Summary EXCLUDING Legacy-Hydro States (VT, ME) & VA ---\n")
cost_df %>%
  filter(x_rps_legacy_hydro_flag == 0, abb != "VA") %>%
  group_by(eff_bin) %>%
  summarise(
    n = n(),
    n_st = n_distinct(abb),
    mean_cost = mean(lbnl_rps_cost_pct_bill),
    med_cost = median(lbnl_rps_cost_pct_bill),
    mean_cost_rec = mean(lbnl_rps_cost_pct_bill[pure_rec_market == 1]),
    mean_cost_nonrec = mean(lbnl_rps_cost_pct_bill[pure_rec_market == 0]),
    states = paste(sort(unique(abb)), collapse = ","),
    .groups = "drop"
  ) %>% print(n = 10)

cat("\n================================================================================\n")
cat("1B. REGRESSION MODELS FOR COMPLIANCE COST (lbnl_rps_cost_pct_bill)\n")
cat("    Estimand: Within-state marginal cost (% of retail bill) per +1 pp RPS target\n")
cat("    and heterogeneity by market structure, resource scarcity, and import reliance.\n")
cat("================================================================================\n")

# Helper to extract clean table from fixest model
extract_fe <- function(mod, label) {
  ct <- coeftable(mod)
  tibble(
    model = label,
    term = rownames(ct),
    est = ct[, 1],
    se = ct[, 2],
    t_stat = ct[, 3],
    p_val = ct[, 4],
    n = mod$nobs,
    r2_within = tryCatch(fitstat(mod, "wr2")[[1]], error = function(e) NA_real_),
    r2 = tryCatch(fitstat(mod, "r2")[[1]], error = function(e) NA_real_)
  )
}

res_cost <- list()

# 1) Linear & Quadratic in eff_tgt and hl_tgt (Pooled w/ Year FE vs State+Year FE)
m_c1 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt | year, data = cost_df, cluster = ~abb)
m_c2 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt + eff_tgt_sq | year, data = cost_df, cluster = ~abb)
m_c3 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt | abb + year, data = cost_df, cluster = ~abb)
m_c4 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt + eff_tgt_sq | abb + year, data = cost_df, cluster = ~abb)
m_c5 <- feols(lbnl_rps_cost_pct_bill ~ hl_tgt | abb + year, data = cost_df, cluster = ~abb)
m_c6 <- feols(lbnl_rps_cost_pct_bill ~ hl_tgt + hl_tgt_sq | abb + year, data = cost_df, cluster = ~abb)
# Nonparametric bins inside State + Year FE (ref = 0-5%)
m_c7 <- feols(lbnl_rps_cost_pct_bill ~ i(eff_bin, ref = "0-5%") | abb + year, data = cost_df, cluster = ~abb)
# Excluding legacy hydro (ME, VT) where 30-63% target credits pre-existing dams
cost_noleg <- cost_df %>% filter(x_rps_legacy_hydro_flag == 0)
m_c8 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt | abb + year, data = cost_noleg, cluster = ~abb)
m_c9 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt + eff_tgt_sq | abb + year, data = cost_noleg, cluster = ~abb)
m_c10 <- feols(lbnl_rps_cost_pct_bill ~ i(eff_bin, ref = "0-5%") | abb + year, data = cost_noleg, cluster = ~abb)

res_cost <- c(res_cost, list(
  extract_fe(m_c1, "C1_PooledYrFE_eff"),
  extract_fe(m_c2, "C2_PooledYrFE_eff_quad"),
  extract_fe(m_c3, "C3_TWFE_eff"),
  extract_fe(m_c4, "C4_TWFE_eff_quad"),
  extract_fe(m_c5, "C5_TWFE_hl"),
  extract_fe(m_c6, "C6_TWFE_hl_quad"),
  extract_fe(m_c7, "C7_TWFE_eff_bins"),
  extract_fe(m_c8, "C8_TWFE_noLegHydro_eff"),
  extract_fe(m_c9, "C9_TWFE_noLegHydro_quad"),
  extract_fe(m_c10, "C10_TWFE_noLegHydro_bins")
))

# 2) Interaction Models (State + Year FE) — Theoretical Moderators of Marginal Cost
# Center continuous moderators at sample mean of cost_df (non-NA) for clean main effect
cost_mod <- cost_df %>%
  mutate(
    wind_z = (NREL_Wind_MeanCF - mean(NREL_Wind_MeanCF, na.rm = TRUE)) / sd(NREL_Wind_MeanCF, na.rm = TRUE),
    solar_z = (NREL_Solar_MeanCF - mean(NREL_Solar_MeanCF, na.rm = TRUE)) / sd(NREL_Solar_MeanCF, na.rm = TRUE),
    urban_z = (PctUrban_2020 - mean(PctUrban_2020, na.rm = TRUE)) / sd(PctUrban_2020, na.rm = TRUE),
    import_base_z = (base_net_import - mean(base_net_import, na.rm = TRUE)) / sd(base_net_import, na.rm = TRUE),
    import_lag = lag_net_import
  )

# Market structure interactions
m_i1 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * EverDeregulated | abb + year, data = cost_mod, cluster = ~abb)
m_i2 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * pure_rec_market | abb + year, data = cost_mod, cluster = ~abb)
m_i3 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * pure_rec_market | abb + year, data = filter(cost_mod, abb != "VA"), cluster = ~abb)
m_i4 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * pure_rec_market | abb + year, data = filter(cost_mod, x_rps_legacy_hydro_flag == 0, abb != "VA"), cluster = ~abb)

# Physical scarcity & grid constraint interactions
m_i5 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * wind_z | abb + year, data = cost_mod, cluster = ~abb)
m_i6 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * solar_z | abb + year, data = cost_mod, cluster = ~abb)
m_i7 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * urban_z | abb + year, data = cost_mod, cluster = ~abb)
m_i8 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, data = cost_mod, cluster = ~abb)
m_i9 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * import_lag | abb + year, data = cost_mod, cluster = ~abb)
m_i10 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, data = filter(cost_mod, abb != "VA"), cluster = ~abb)

# Horse race of ALL moderators simultaneously in TWFE (careful with 17 states!)
m_i11 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt + eff_tgt:pure_rec_market + eff_tgt:base_net_import + eff_tgt:urban_z + eff_tgt:solar_z | abb + year,
               data = cost_mod, cluster = ~abb)
m_i12 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt + eff_tgt:pure_rec_market + eff_tgt:base_net_import + eff_tgt:x_rps_legacy_hydro_flag | abb + year,
               data = cost_mod, cluster = ~abb)
m_i13 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt + eff_tgt:pure_rec_market + eff_tgt:base_net_import + eff_tgt:x_rps_legacy_hydro_flag | abb + year,
               data = filter(cost_mod, abb != "VA"), cluster = ~abb)

# Cross-sectional / Year-FE pooled models (captures level differences across states!)
m_p1 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * pure_rec_market + base_net_import + urban_z + solar_z + wind_z | year,
              data = cost_mod, cluster = ~abb)
m_p2 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import + pure_rec_market | year,
              data = cost_mod, cluster = ~abb)
m_p3 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import + pure_rec_market + x_rps_legacy_hydro_flag | year,
              data = filter(cost_mod, abb != "VA"), cluster = ~abb)

res_cost <- c(res_cost, list(
  extract_fe(m_i1, "I1_TWFE_eff_x_EverDereg"),
  extract_fe(m_i2, "I2_TWFE_eff_x_PureREC"),
  extract_fe(m_i3, "I3_TWFE_eff_x_PureREC_noVA"),
  extract_fe(m_i4, "I4_TWFE_eff_x_PureREC_noVA_noLeg"),
  extract_fe(m_i5, "I5_TWFE_eff_x_WindCF_z"),
  extract_fe(m_i6, "I6_TWFE_eff_x_SolarCF_z"),
  extract_fe(m_i7, "I7_TWFE_eff_x_Urban_z"),
  extract_fe(m_i8, "I8_TWFE_eff_x_BaseNetImport"),
  extract_fe(m_i9, "I9_TWFE_eff_x_LagNetImport"),
  extract_fe(m_i10, "I10_TWFE_eff_x_BaseNetImport_noVA"),
  extract_fe(m_i11, "I11_TWFE_HorseRace_All"),
  extract_fe(m_i12, "I12_TWFE_HorseRace_REC_Import_Leg"),
  extract_fe(m_i13, "I13_TWFE_HorseRace_noVA"),
  extract_fe(m_p1, "P1_YrFE_REC_Phys_Full"),
  extract_fe(m_p2, "P2_YrFE_Import_REC"),
  extract_fe(m_p3, "P3_YrFE_Import_REC_noVA")
))

cost_tbl <- bind_rows(res_cost)
write_csv(cost_tbl, file.path(out_dir, "hunt2_territory1_cost_models.csv"))
print(cost_tbl, n = 100)

# Leave-One-State-Out (LOSO) check on key cost models (C3, I2, I8, I12)
cat("\n--- LOSO Robustness Check on Key Compliance Cost Models ---\n")
cost_states <- sort(unique(cost_mod$abb))
loso_cost <- lapply(cost_states, function(drop_st) {
  sub <- filter(cost_mod, abb != drop_st)
  f_lin <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt | abb + year, data = sub, cluster = ~abb)
  f_rec <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * pure_rec_market | abb + year, data = sub, cluster = ~abb)
  f_imp <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, data = sub, cluster = ~abb)
  f_leg <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt + eff_tgt:pure_rec_market + eff_tgt:base_net_import + eff_tgt:x_rps_legacy_hydro_flag | abb + year, data = sub, cluster = ~abb)
  tibble(
    dropped = drop_st,
    lin_est = coef(f_lin)["eff_tgt"], lin_p = pvalue(f_lin)["eff_tgt"],
    rec_int = coef(f_rec)["eff_tgt:pure_rec_market"], rec_p = pvalue(f_rec)["eff_tgt:pure_rec_market"],
    imp_int = coef(f_imp)["eff_tgt:base_net_import"], imp_p = pvalue(f_imp)["eff_tgt:base_net_import"],
    hr_rec = coef(f_leg)["eff_tgt:pure_rec_market"], hr_rec_p = pvalue(f_leg)["eff_tgt:pure_rec_market"],
    hr_imp = coef(f_leg)["eff_tgt:base_net_import"], hr_imp_p = pvalue(f_leg)["eff_tgt:base_net_import"]
  )
}) %>% bind_rows()
write_csv(loso_cost, file.path(out_dir, "hunt2_territory1_cost_loso.csv"))
print(loso_cost, n = 20)

cat("\n================================================================================\n")
cat("1C. RPS SHORTFALLS (rps_shortfall_pct & I(shortfall > 5%)) DETERMINANTS\n")
cat("================================================================================\n")
ach_mod <- ach_df %>%
  mutate(
    wind_z = (NREL_Wind_MeanCF - mean(NREL_Wind_MeanCF, na.rm = TRUE)) / sd(NREL_Wind_MeanCF, na.rm = TRUE),
    solar_z = (NREL_Solar_MeanCF - mean(NREL_Solar_MeanCF, na.rm = TRUE)) / sd(NREL_Solar_MeanCF, na.rm = TRUE),
    urban_z = (PctUrban_2020 - mean(PctUrban_2020, na.rm = TRUE)) / sd(PctUrban_2020, na.rm = TRUE)
  )

cat(sprintf("Achievement/Shortfall sample: N = %d state-years, %d states, years %d-%d\n",
            nrow(ach_mod), n_distinct(ach_mod$abb), min(ach_mod$year), max(ach_mod$year)))
cat("Shortfall breakdown by pure_rec_market:\n")
ach_mod %>%
  group_by(pure_rec_market) %>%
  summarise(n = n(), n_st = n_distinct(abb), mean_sf = mean(rps_shortfall_pct),
            med_sf = median(rps_shortfall_pct), share_gt5 = mean(shortfall_gt5),
            share_gt10 = mean(shortfall_gt10), .groups = "drop") %>% print()

m_s1 <- feols(rps_shortfall_pct ~ eff_tgt | abb + year, data = ach_mod, cluster = ~abb)
m_s2 <- feols(rps_shortfall_pct ~ eff_tgt + eff_tgt_sq | abb + year, data = ach_mod, cluster = ~abb)
m_s3 <- feols(rps_shortfall_pct ~ eff_tgt * pure_rec_market | abb + year, data = ach_mod, cluster = ~abb)
m_s4 <- feols(rps_shortfall_pct ~ eff_tgt * base_net_import | abb + year, data = ach_mod, cluster = ~abb)
m_s5 <- feols(rps_shortfall_pct ~ eff_tgt * pure_rec_market | abb + year, data = filter(ach_mod, abb != "IL"), cluster = ~abb)
m_s6 <- feols(shortfall_gt5 ~ eff_tgt | abb + year, data = ach_mod, cluster = ~abb)
m_s7 <- feols(shortfall_gt5 ~ eff_tgt * pure_rec_market | abb + year, data = ach_mod, cluster = ~abb)
m_s8 <- feols(shortfall_gt5 ~ eff_tgt * pure_rec_market | abb + year, data = filter(ach_mod, abb != "IL"), cluster = ~abb)
m_s9 <- feols(rps_shortfall_pct ~ eff_tgt + pure_rec_market + base_net_import + urban_z + solar_z | year, data = ach_mod, cluster = ~abb)
m_s10 <- feols(rps_shortfall_pct ~ lbnl_rps_cost_pct_bill | abb + year, data = filter(ach_mod, !is.na(lbnl_rps_cost_pct_bill)), cluster = ~abb)
m_s11 <- feols(rps_shortfall_pct ~ lbnl_rps_cost_pct_bill | year, data = filter(ach_mod, !is.na(lbnl_rps_cost_pct_bill)), cluster = ~abb)

sf_tbl <- bind_rows(
  extract_fe(m_s1, "S1_TWFE_eff"),
  extract_fe(m_s2, "S2_TWFE_eff_quad"),
  extract_fe(m_s3, "S3_TWFE_eff_x_PureREC"),
  extract_fe(m_s4, "S4_TWFE_eff_x_BaseImport"),
  extract_fe(m_s5, "S5_TWFE_eff_x_PureREC_noIL"),
  extract_fe(m_s6, "S6_TWFE_gt5_eff"),
  extract_fe(m_s7, "S7_TWFE_gt5_eff_x_PureREC"),
  extract_fe(m_s8, "S8_TWFE_gt5_eff_x_PureREC_noIL"),
  extract_fe(m_s9, "S9_YrFE_All"),
  extract_fe(m_s10, "S10_TWFE_on_Cost"),
  extract_fe(m_s11, "S11_YrFE_on_Cost")
)
write_csv(sf_tbl, file.path(out_dir, "hunt2_territory1_shortfall_models.csv"))
print(sf_tbl, n = 50)

cat("\n================================================================================\n")
cat("1D. PASS-THROUGH OF LBNL COMPLIANCE COSTS TO EIA RETAIL ELECTRICITY PRICES\n")
cat("    Estimand: Within-state % change in real retail price per +1 pp of bill\n")
cat("    in LBNL compliance cost (theoretical full pass-through = +0.010 log pts!).\n")
cat("================================================================================\n")

# Sample A: Strictly 17 cost-reporting states (non-NA lbnl_rps_cost_pct_bill)
# Sample B: Full 35 Discovery states (rps_cost_full = 0 for non-RPS states, NA for RPS states missing cost)
# Sample C: Sample A & B excluding VA (check VA 20% outlier!)
# Outcomes: ln_p_elec_res, ln_p_elec_ind, ln_p_elec_all, ln_res_ind_ratio, plus cents/kWh p_res, p_ind

pt_specs <- list(
  # 17-state cost sample
  list(name = "PT_17st_Res_contemp", f = ln_p_elec_res ~ lbnl_rps_cost_pct_bill | abb + year, d = cost_df),
  list(name = "PT_17st_Ind_contemp", f = ln_p_elec_ind ~ lbnl_rps_cost_pct_bill | abb + year, d = cost_df),
  list(name = "PT_17st_All_contemp", f = ln_p_elec_all ~ lbnl_rps_cost_pct_bill | abb + year, d = cost_df),
  list(name = "PT_17st_Ratio_contemp", f = ln_res_ind_ratio ~ lbnl_rps_cost_pct_bill | abb + year, d = cost_df),
  list(name = "PT_17st_Res_lag1", f = ln_p_elec_res ~ lbnl_rps_cost_pct_bill_lag1 | abb + year, d = df),
  list(name = "PT_17st_Ind_lag1", f = ln_p_elec_ind ~ lbnl_rps_cost_pct_bill_lag1 | abb + year, d = df),
  list(name = "PT_17st_Ratio_lag1", f = ln_res_ind_ratio ~ lbnl_rps_cost_pct_bill_lag1 | abb + year, d = df),
  # 17-state excluding VA
  list(name = "PT_16st_noVA_Res", f = ln_p_elec_res ~ lbnl_rps_cost_pct_bill | abb + year, d = filter(cost_df, abb != "VA")),
  list(name = "PT_16st_noVA_Ind", f = ln_p_elec_ind ~ lbnl_rps_cost_pct_bill | abb + year, d = filter(cost_df, abb != "VA")),
  list(name = "PT_16st_noVA_Ratio", f = ln_res_ind_ratio ~ lbnl_rps_cost_pct_bill | abb + year, d = filter(cost_df, abb != "VA")),
  # Full 35-state panel (rps_cost_full = 0 when no RPS)
  list(name = "PT_35st_Res_contemp", f = ln_p_elec_res ~ rps_cost_full | abb + year, d = filter(df, year >= 2007, year <= 2025)),
  list(name = "PT_35st_Ind_contemp", f = ln_p_elec_ind ~ rps_cost_full | abb + year, d = filter(df, year >= 2007, year <= 2025)),
  list(name = "PT_35st_All_contemp", f = ln_p_elec_all ~ rps_cost_full | abb + year, d = filter(df, year >= 2007, year <= 2025)),
  list(name = "PT_35st_Ratio_contemp", f = ln_res_ind_ratio ~ rps_cost_full | abb + year, d = filter(df, year >= 2007, year <= 2025)),
  list(name = "PT_35st_Res_lag1", f = ln_p_elec_res ~ rps_cost_full_lag1 | abb + year, d = filter(df, year >= 2007, year <= 2025)),
  list(name = "PT_35st_Ind_lag1", f = ln_p_elec_ind ~ rps_cost_full_lag1 | abb + year, d = filter(df, year >= 2007, year <= 2025)),
  list(name = "PT_35st_Ratio_lag1", f = ln_res_ind_ratio ~ rps_cost_full_lag1 | abb + year, d = filter(df, year >= 2007, year <= 2025)),
  # Full 35-state excluding VA
  list(name = "PT_34st_noVA_Res", f = ln_p_elec_res ~ rps_cost_full | abb + year, d = filter(df, year >= 2007, year <= 2025, abb != "VA")),
  list(name = "PT_34st_noVA_Ind", f = ln_p_elec_ind ~ rps_cost_full | abb + year, d = filter(df, year >= 2007, year <= 2025, abb != "VA")),
  list(name = "PT_34st_noVA_Ratio", f = ln_res_ind_ratio ~ rps_cost_full | abb + year, d = filter(df, year >= 2007, year <= 2025, abb != "VA")),
  # Heterogeneous pass-through by Pure REC market vs Regulated
  list(name = "PT_17st_Res_x_REC", f = ln_p_elec_res ~ lbnl_rps_cost_pct_bill * pure_rec_market | abb + year, d = cost_df),
  list(name = "PT_17st_Ind_x_REC", f = ln_p_elec_ind ~ lbnl_rps_cost_pct_bill * pure_rec_market | abb + year, d = cost_df),
  list(name = "PT_17st_Ratio_x_REC", f = ln_res_ind_ratio ~ lbnl_rps_cost_pct_bill * pure_rec_market | abb + year, d = cost_df),
  list(name = "PT_35st_Res_x_REC_noVA", f = ln_p_elec_res ~ rps_cost_full * pure_rec_market | abb + year, d = filter(df, year >= 2007, year <= 2025, abb != "VA")),
  list(name = "PT_35st_Ind_x_REC_noVA", f = ln_p_elec_ind ~ rps_cost_full * pure_rec_market | abb + year, d = filter(df, year >= 2007, year <= 2025, abb != "VA")),
  list(name = "PT_35st_Ratio_x_REC_noVA", f = ln_res_ind_ratio ~ rps_cost_full * pure_rec_market | abb + year, d = filter(df, year >= 2007, year <= 2025, abb != "VA")),
  # Also test effective RPS target directly on prices (full 1998-2025 panel, all 35 states!)
  list(name = "PT_35st_Res_on_EffTgt", f = ln_p_elec_res ~ eff_tgt | abb + year, d = filter(df, year >= 2000, year <= 2025)),
  list(name = "PT_35st_Ind_on_EffTgt", f = ln_p_elec_ind ~ eff_tgt | abb + year, d = filter(df, year >= 2000, year <= 2025)),
  list(name = "PT_35st_Ratio_on_EffTgt", f = ln_res_ind_ratio ~ eff_tgt | abb + year, d = filter(df, year >= 2000, year <= 2025)),
  list(name = "PT_35st_Res_on_EffTgt_x_REC", f = ln_p_elec_res ~ eff_tgt * pure_rec_market | abb + year, d = filter(df, year >= 2000, year <= 2025)),
  list(name = "PT_35st_Ind_on_EffTgt_x_REC", f = ln_p_elec_ind ~ eff_tgt * pure_rec_market | abb + year, d = filter(df, year >= 2000, year <= 2025)),
  list(name = "PT_35st_Ratio_on_EffTgt_x_REC", f = ln_res_ind_ratio ~ eff_tgt * pure_rec_market | abb + year, d = filter(df, year >= 2000, year <= 2025)),
  # Control for natural gas electric price (seds_NGEID) to isolate RPS pass-through from fuel shocks!
  list(name = "PT_35st_Res_ctrlNG", f = ln_p_elec_res ~ rps_cost_full + log(seds_NGEID) | abb + year, d = filter(df, year >= 2007, year <= 2024, seds_NGEID > 0)),
  list(name = "PT_35st_Ind_ctrlNG", f = ln_p_elec_ind ~ rps_cost_full + log(seds_NGEID) | abb + year, d = filter(df, year >= 2007, year <= 2024, seds_NGEID > 0)),
  list(name = "PT_34st_noVA_Res_ctrlNG", f = ln_p_elec_res ~ rps_cost_full + log(seds_NGEID) | abb + year, d = filter(df, year >= 2007, year <= 2024, seds_NGEID > 0, abb != "VA")),
  list(name = "PT_34st_noVA_Ind_ctrlNG", f = ln_p_elec_ind ~ rps_cost_full + log(seds_NGEID) | abb + year, d = filter(df, year >= 2007, year <= 2024, seds_NGEID > 0, abb != "VA"))
)

pt_tbl <- lapply(pt_specs, function(sp) {
  m <- feols(sp$f, data = sp$d, cluster = ~abb)
  extract_fe(m, sp$name)
}) %>% bind_rows()

write_csv(pt_tbl, file.path(out_dir, "hunt2_territory1_passthrough.csv"))
print(pt_tbl, n = 100)

# LOSO on PT_35st_Res_contemp and PT_17st_Res_contemp
cat("\n--- LOSO on Pass-Through to ln_p_elec_res (35-state & 17-state samples) ---\n")
loso_pt <- lapply(cost_states, function(drop_st) {
  m35 <- feols(ln_p_elec_res ~ rps_cost_full | abb + year, data = filter(df, year >= 2007, year <= 2025, abb != drop_st), cluster = ~abb)
  m17 <- feols(ln_p_elec_res ~ lbnl_rps_cost_pct_bill | abb + year, data = filter(cost_df, abb != drop_st), cluster = ~abb)
  m35i <- feols(ln_p_elec_ind ~ rps_cost_full | abb + year, data = filter(df, year >= 2007, year <= 2025, abb != drop_st), cluster = ~abb)
  tibble(
    dropped = drop_st,
    res35_est = coef(m35)["rps_cost_full"], res35_p = pvalue(m35)["rps_cost_full"],
    res17_est = coef(m17)["lbnl_rps_cost_pct_bill"], res17_p = pvalue(m17)["lbnl_rps_cost_pct_bill"],
    ind35_est = coef(m35i)["rps_cost_full"], ind35_p = pvalue(m35i)["rps_cost_full"]
  )
}) %>% bind_rows()
print(loso_pt, n = 20)

cat("\n================================================================================\n")
cat("1E. CLEAN STAGGERED EVENT STUDY (sunab): CROSSING 3% COMPLIANCE COST THRESHOLD\n")
cat("================================================================================\n")
# Identify first year a state crosses lbnl_rps_cost_pct_bill >= 3% (high-cost threshold)
cost_cohort <- df %>%
  group_by(abb) %>%
  summarise(
    first_cost3 = suppressWarnings(min(year[!is.na(lbnl_rps_cost_pct_bill) & lbnl_rps_cost_pct_bill >= 3])),
    first_cost5 = suppressWarnings(min(year[!is.na(lbnl_rps_cost_pct_bill) & lbnl_rps_cost_pct_bill >= 5])),
    .groups = "drop"
  ) %>%
  mutate(
    first_cost3 = ifelse(is.infinite(first_cost3), 10000, first_cost3),
    first_cost5 = ifelse(is.infinite(first_cost5), 10000, first_cost5)
  )

cat("States crossing >= 3% compliance cost (and year):\n")
print(cost_cohort %>% filter(first_cost3 < 10000) %>% arrange(first_cost3))

es_df <- df %>%
  left_join(cost_cohort, by = "abb") %>%
  filter(year >= 2000, year <= 2025)

m_es_res <- feols(ln_p_elec_res ~ sunab(first_cost3, year, ref.p = -1) | abb + year, data = es_df, cluster = ~abb)
m_es_ind <- feols(ln_p_elec_ind ~ sunab(first_cost3, year, ref.p = -1) | abb + year, data = es_df, cluster = ~abb)
m_es_rat <- feols(ln_res_ind_ratio ~ sunab(first_cost3, year, ref.p = -1) | abb + year, data = es_df, cluster = ~abb)

cat("\nSun-Abraham ATT (aggregate) for crossing >=3% RPS cost:\n")
print(summary(m_es_res, agg = "ATT"))
print(summary(m_es_ind, agg = "ATT"))
print(summary(m_es_rat, agg = "ATT"))

# Print dynamic event-time coefficients (-5 to +6)
es_coefs <- bind_rows(
  extract_fe(m_es_res, "ES_cost3_Res"),
  extract_fe(m_es_ind, "ES_cost3_Ind"),
  extract_fe(m_es_rat, "ES_cost3_Ratio")
) %>%
  mutate(rel_yr = as.numeric(gsub("year::", "", term))) %>%
  filter(rel_yr >= -5, rel_yr <= 6)
write_csv(es_coefs, file.path(out_dir, "hunt2_territory1_eventstudy_cost3.csv"))
print(es_coefs, n = 40)

cat("\nDONE hunt2_03_territory1_compliance_costs.R\n")
