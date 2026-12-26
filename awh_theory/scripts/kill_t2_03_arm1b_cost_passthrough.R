#!/usr/bin/env Rscript
# kill_t2_03_arm1b_cost_passthrough.R
# Hostile Reviewer 2 Kill-Test of Candidate Theory 2, Arm 1B:
# "Grid-Import Compliance-Cost Amplification & Asymmetric Residential Pass-Through"
# STRICT FE DISCIPLINE: ONLY State + Year FE (| abb + year, cluster = ~abb), clean sunab & LP-DiD.
# Tests Discovery 35, Holdout 15, Full 50 (+ DC), exclusions (VA, NY, CT, DC, legacy hydro),
# alternative target & import measures, LOSO, 4-region LORO, 1000-perm RI, sensemakr,
# and clean pre-trends / LP-DiD / sunab on crossing >=3% (>=2%, >=5%) compliance cost.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(sensemakr)
})

options(width = 180)
set.seed(20260402)
cat("WD:", getwd(), "\n")

panel <- readRDS("awh_theory/data/theory_panel_1998_2026.rds")
out_dir <- "awh_theory/outputs"

div_to_reg <- c(
  "New England" = "Northeast", "Middle Atlantic" = "Northeast",
  "East North Central" = "Midwest", "West North Central" = "Midwest",
  "South Atlantic" = "South", "East South Central" = "South", "West South Central" = "South",
  "Mountain" = "West", "Pacific" = "West"
)

panel <- panel %>%
  arrange(abb, year) %>%
  mutate(region4 = unname(div_to_reg[as.character(CensusDivision)])) %>%
  group_by(abb) %>%
  mutate(
    gen_ipp_18_20 = mean(Gen_IPP_Share[year %in% 2018:2020], na.rm = TRUE),
    pure_rec = as.integer(!is.na(pre21_Dereg) & pre21_Dereg == 1 & gen_ipp_18_20 > 60),
    base_gen_to_sales = mean(gen_to_sales[year %in% 1998:2006], na.rm = TRUE),
    base_net_import = 1 - base_gen_to_sales,
    base_elisb_imp = mean(elisb_net_import_share[year %in% 1998:2006], na.rm = TRUE),
    lag_net_import = 1 - lag(gen_to_sales, 1),
    eff_tgt = lbnl_rps_effective_target_pct,
    hl_tgt = x_rps_binding_audited,
    ln_ng_elec = ifelse(!is.na(seds_NGEID) & seds_NGEID > 0, log(seds_NGEID), NA_real_),
    rps_cost_full = case_when(
      !is.na(lbnl_rps_cost_pct_bill) ~ lbnl_rps_cost_pct_bill,
      x_rps_binding_audited == 0 & (is.na(lbnl_rps_target_pct) | lbnl_rps_target_pct == 0) ~ 0,
      TRUE ~ NA_real_
    )
  ) %>%
  ungroup()

extract_fe <- function(mod, label) {
  ct <- coeftable(mod)
  tibble(
    model = label, term = rownames(ct),
    est = ct[, 1], se = ct[, 2], t_stat = ct[, 3], p_val = ct[, 4],
    n = mod$nobs, n_st = length(fixef(mod)$abb),
    r2_within = tryCatch(fitstat(mod, "wr2")[[1]], error = function(e) NA_real_)
  )
}

cost_all <- panel %>% filter(!is.na(lbnl_rps_cost_pct_bill))
cost_50  <- cost_all %>% filter(abb != "DC")
cost_d35 <- cost_50 %>% filter(split == "discovery")
cost_h15 <- cost_50 %>% filter(split == "holdout")

cat(sprintf("Cost sample: Full50 = %d obs (%d st) | D35 = %d (%d st) | H15 = %d (%d st) | DC = %d\n",
            nrow(cost_50), n_distinct(cost_50$abb),
            nrow(cost_d35), n_distinct(cost_d35$abb),
            nrow(cost_h15), n_distinct(cost_h15$abb),
            sum(cost_all$abb == "DC")))

cat("\n================================================================================\n")
cat("1. GRID-IMPORT AMPLIFICATION: eff_tgt * base_net_import (D35 vs H15 vs FULL 50)\n")
cat("================================================================================\n")

specs_1b <- list(
  # Core across splits
  list(lbl = "D35_core_eff_x_imp",        f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = cost_d35),
  list(lbl = "H15_core_eff_x_imp",        f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = cost_h15),
  list(lbl = "Full50_core_eff_x_imp",     f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = cost_50),
  list(lbl = "Full50_DC_eff_x_imp",       f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = cost_all),
  # Pure REC vs Non-REC subgroups across splits
  list(lbl = "D35_PureREC_eff_x_imp",     f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_d35, pure_rec == 1)),
  list(lbl = "D35_NonREC_eff_x_imp",      f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_d35, pure_rec == 0)),
  list(lbl = "H15_PureREC_eff_x_imp",     f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_h15, pure_rec == 1)),
  list(lbl = "H15_NonREC_eff_x_imp",      f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_h15, pure_rec == 0)),
  list(lbl = "Full50_PureREC_eff_x_imp",  f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_50, pure_rec == 1)),
  list(lbl = "Full50_NonREC_eff_x_imp",   f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_50, pure_rec == 0)),
  list(lbl = "Full50_NonREC_noVA",        f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_50, pure_rec == 0, abb != "VA")),
  list(lbl = "Full50_pre21Dereg1",        f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_50, pre21_Dereg == 1)),
  list(lbl = "Full50_pre21Dereg0",        f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_50, pre21_Dereg == 0)),
  # Exclusions on Full 50 & H15
  list(lbl = "Full50_noVA",               f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_50, abb != "VA")),
  list(lbl = "Full50_noNY",               f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_50, abb != "NY")),
  list(lbl = "Full50_noCT",               f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_50, abb != "CT")),
  list(lbl = "Full50_noNH",               f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_50, abb != "NH")),
  list(lbl = "Full50_noLegHydro",         f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_50, x_rps_legacy_hydro_flag == 0)),
  list(lbl = "Full50_noVA_noLegHydro",    f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_50, abb != "VA", x_rps_legacy_hydro_flag == 0)),
  list(lbl = "H15_noNH",                  f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_h15, abb != "NH")),
  list(lbl = "H15_noLegHydro",            f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_h15, x_rps_legacy_hydro_flag == 0)),
  list(lbl = "H15_noNH_noLegHydro",       f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, d = filter(cost_h15, abb != "NH", x_rps_legacy_hydro_flag == 0)),
  # Alternative RPS target (x_rps_binding_audited) & alternative import measures
  list(lbl = "D35_hl_x_imp",              f = lbnl_rps_cost_pct_bill ~ hl_tgt * base_net_import | abb + year, d = cost_d35),
  list(lbl = "H15_hl_x_imp",              f = lbnl_rps_cost_pct_bill ~ hl_tgt * base_net_import | abb + year, d = cost_h15),
  list(lbl = "Full50_hl_x_imp",           f = lbnl_rps_cost_pct_bill ~ hl_tgt * base_net_import | abb + year, d = cost_50),
  list(lbl = "Full50_hl_x_imp_noVA",      f = lbnl_rps_cost_pct_bill ~ hl_tgt * base_net_import | abb + year, d = filter(cost_50, abb != "VA")),
  list(lbl = "D35_eff_x_elisb",           f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_elisb_imp | abb + year, d = cost_d35),
  list(lbl = "H15_eff_x_elisb",           f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_elisb_imp | abb + year, d = cost_h15),
  list(lbl = "Full50_eff_x_elisb",        f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_elisb_imp | abb + year, d = cost_50),
  list(lbl = "Full50_eff_x_elisb_noVA",   f = lbnl_rps_cost_pct_bill ~ eff_tgt * base_elisb_imp | abb + year, d = filter(cost_50, abb != "VA")),
  list(lbl = "Full50_eff_x_lagImp",       f = lbnl_rps_cost_pct_bill ~ eff_tgt * lag_net_import | abb + year, d = cost_50),
  # Horse race with pure_rec & legacy_hydro
  list(lbl = "Full50_HorseRace",          f = lbnl_rps_cost_pct_bill ~ eff_tgt + eff_tgt:base_net_import + eff_tgt:pure_rec + eff_tgt:x_rps_legacy_hydro_flag | abb + year, d = cost_50),
  list(lbl = "Full50_HorseRace_noVA",     f = lbnl_rps_cost_pct_bill ~ eff_tgt + eff_tgt:base_net_import + eff_tgt:pure_rec + eff_tgt:x_rps_legacy_hydro_flag | abb + year, d = filter(cost_50, abb != "VA")),
  # Linear main effect of eff_tgt & pure_rec interaction alone on Full 50
  list(lbl = "Full50_eff_only",           f = lbnl_rps_cost_pct_bill ~ eff_tgt | abb + year, d = cost_50),
  list(lbl = "Full50_eff_x_PureREC",      f = lbnl_rps_cost_pct_bill ~ eff_tgt * pure_rec | abb + year, d = cost_50),
  list(lbl = "H15_eff_x_PureREC",         f = lbnl_rps_cost_pct_bill ~ eff_tgt * pure_rec | abb + year, d = cost_h15)
)

cost_res <- lapply(specs_1b, function(sp) {
  m <- feols(sp$f, data = sp$d, cluster = ~abb)
  extract_fe(m, sp$lbl)
}) %>% bind_rows()
write_csv(cost_res, file.path(out_dir, "kill_t2_arm1b_cost_models.csv"))
print(cost_res %>% filter(grepl(":", term) | model %in% c("Full50_eff_only")), n = 60)

# Cross-sectional within-state slope correlation across D35, H15, Full 50
cat("\n--- Cross-Sectional Within-State Cost Slope vs base_net_import ---\n")
slopes <- cost_50 %>%
  group_by(abb, split, pure_rec, leg_hydro = x_rps_legacy_hydro_flag, base_net_import) %>%
  summarise(n = n(), slope = if (n() >= 3 && sd(eff_tgt) > 0.1) coef(lm(lbnl_rps_cost_pct_bill ~ eff_tgt))[2] else NA_real_, .groups = "drop") %>%
  filter(!is.na(slope))
for (s in list(list("D35", filter(slopes, split == "discovery")),
               list("D35_noVA", filter(slopes, split == "discovery", abb != "VA")),
               list("H15", filter(slopes, split == "holdout")),
               list("Full50", slopes),
               list("Full50_noVA", filter(slopes, abb != "VA")),
               list("Full50_noVA_noLeg", filter(slopes, abb != "VA", leg_hydro == 0)))) {
  d <- s[[2]]
  cp <- cor.test(d$slope, d$base_net_import)
  cs <- suppressWarnings(cor.test(d$slope, d$base_net_import, method = "spearman"))
  cat(sprintf("%-18s (N=%2d): Pearson r=%+.3f (p=%.4f) | Spearman rho=%+.3f (p=%.4f)\n",
              s[[1]], nrow(d), cp$estimate, cp$p.value, cs$estimate, cs$p.value))
}

cat("\n================================================================================\n")
cat("2. FULL-50 LOSO, 4-REGION LORO, 1000-PERM RI & SENSEMAKR ON eff_tgt*base_net_import\n")
cat("================================================================================\n")
st27 <- sort(unique(cost_50$abb))
loso_1b <- lapply(st27, function(st) {
  m1 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, data = filter(cost_50, abb != st), cluster = ~abb)
  m2 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, data = filter(cost_50, abb != "VA", abb != st), cluster = ~abb)
  tibble(
    dropped = st,
    est_all = coef(m1)["eff_tgt:base_net_import"], p_all = pvalue(m1)["eff_tgt:base_net_import"],
    est_noVA = if (st != "VA") coef(m2)["eff_tgt:base_net_import"] else NA_real_,
    p_noVA   = if (st != "VA") pvalue(m2)["eff_tgt:base_net_import"] else NA_real_
  )
}) %>% bind_rows()
write_csv(loso_1b, file.path(out_dir, "kill_t2_arm1b_cost_loso.csv"))
cat(sprintf("Full50 LOSO (27 states): est = [%.4f, %.4f] | p<0.05 in %d/27 | worst drop: %s (est=%.4f, p=%.4f)\n",
            min(loso_1b$est_all), max(loso_1b$est_all), sum(loso_1b$p_all < 0.05),
            loso_1b$dropped[which.max(loso_1b$p_all)], loso_1b$est_all[which.max(loso_1b$p_all)], max(loso_1b$p_all)))
cat(sprintf("Full50_noVA LOSO (26 st): est = [%.4f, %.4f] | p<0.05 in %d/26 | worst drop: %s (est=%.4f, p=%.4f)\n",
            min(loso_1b$est_noVA, na.rm=TRUE), max(loso_1b$est_noVA, na.rm=TRUE), sum(loso_1b$p_noVA < 0.05, na.rm=TRUE),
            loso_1b$dropped[which.max(loso_1b$p_noVA)], loso_1b$est_noVA[which.max(loso_1b$p_noVA)], max(loso_1b$p_noVA, na.rm=TRUE)))

loro_1b <- lapply(c("Northeast", "Midwest", "South", "West"), function(reg) {
  m1 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, data = filter(cost_50, region4 != reg), cluster = ~abb)
  m2 <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, data = filter(cost_50, abb != "VA", region4 != reg), cluster = ~abb)
  tibble(
    dropped_region = reg, n = m1$nobs, n_st = length(fixef(m1)$abb),
    est_all = coef(m1)["eff_tgt:base_net_import"], se_all = se(m1)["eff_tgt:base_net_import"], p_all = pvalue(m1)["eff_tgt:base_net_import"],
    est_noVA = coef(m2)["eff_tgt:base_net_import"], se_noVA = se(m2)["eff_tgt:base_net_import"], p_noVA = pvalue(m2)["eff_tgt:base_net_import"]
  )
}) %>% bind_rows()
write_csv(loro_1b, file.path(out_dir, "kill_t2_arm1b_cost_loro.csv"))
cat("\n4-Region LORO (Full 50 & Full 50 noVA):\n")
print(loro_1b)

# 1,000-permutation Randomization Inference (permute state-level base_net_import across states!)
run_ri_cost <- function(dat, B = 1000) {
  m_obs <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt * base_net_import | abb + year, data = dat, cluster = ~abb)
  obs_b <- coef(m_obs)["eff_tgt:base_net_import"]
  obs_t <- tstat(m_obs)["eff_tgt:base_net_import"]
  st_map <- dat %>% distinct(abb, base_net_import)
  idx <- match(dat$abb, st_map$abb)
  # Fast demeaning via fixest::demean for speed
  B_vec <- numeric(B)
  for (b in seq_len(B)) {
    perm_imp <- sample(st_map$base_net_import)[idx]
    dat$p_int <- dat$eff_tgt * perm_imp
    mb <- feols(lbnl_rps_cost_pct_bill ~ eff_tgt + p_int | abb + year, data = dat, warn = FALSE, notes = FALSE)
    B_vec[b] <- coef(mb)["p_int"]
  }
  tibble(obs_b = obs_b, obs_t = obs_t, ri_p_two = (sum(abs(B_vec) >= abs(obs_b)) + 1) / (B + 1),
         ri_p_one = (sum(B_vec >= obs_b) + 1) / (B + 1), B = B)
}
ri_1b_all  <- run_ri_cost(cost_50, B = 1000) %>% mutate(spec = "Full50_eff_x_imp")
ri_1b_noVA <- run_ri_cost(filter(cost_50, abb != "VA"), B = 1000) %>% mutate(spec = "Full50_noVA_eff_x_imp")
ri_1b_h15  <- run_ri_cost(cost_h15, B = 1000) %>% mutate(spec = "H15_eff_x_imp")
ri_1b_tbl  <- bind_rows(ri_1b_all, ri_1b_noVA, ri_1b_h15)
write_csv(ri_1b_tbl, file.path(out_dir, "kill_t2_arm1b_cost_ri.csv"))
cat("\n1,000-Permutation RI (permuting state-level base_net_import across states):\n")
print(ri_1b_tbl)

# sensemakr on FWL-demeaned TWFE variables (Full 50 and Full 50 noVA)
# Benchmarks: eff_tgt:pure_rec, eff_tgt:x_rps_legacy_hydro_flag, eff_tgt:urban_z
run_sm_twfe_cost <- function(dat, label) {
  d <- dat %>%
    mutate(
      urban_z = (PctUrban_2020 - mean(PctUrban_2020, na.rm = TRUE)) / sd(PctUrban_2020, na.rm = TRUE),
      x_int = eff_tgt * base_net_import,
      x_rec = eff_tgt * pure_rec,
      x_leg = eff_tgt * x_rps_legacy_hydro_flag,
      x_urb = eff_tgt * urban_z
    ) %>%
    filter(!is.na(lbnl_rps_cost_pct_bill), !is.na(x_int), !is.na(x_rec), !is.na(x_leg), !is.na(x_urb))
  dm <- fixest::demean(d[, c("lbnl_rps_cost_pct_bill", "eff_tgt", "x_int", "x_rec", "x_leg", "x_urb")],
                       f = d[, c("abb", "year")])
  # Adjust dof for absorbed FEs (approx n_st + n_yr - 1)
  n_fe <- n_distinct(d$abb) + n_distinct(d$year) - 1
  m_dm <- lm(lbnl_rps_cost_pct_bill ~ 0 + x_int + eff_tgt + x_rec + x_leg + x_urb, data = as.data.frame(dm))
  # Note: also compute exact clustered t-stat from feols for sensemakr::ovb_minimal_reporting / sensemakr
  m_cl <- feols(lbnl_rps_cost_pct_bill ~ x_int + eff_tgt + x_rec + x_leg + x_urb | abb + year, data = d, cluster = ~abb)
  t_cl <- tstat(m_cl)["x_int"]
  dof_cl <- length(fixef(m_cl)$abb) - 1
  r2_cl <- partial_r2(t_statistic = t_cl, dof = dof_cl)
  rv_q1 <- robustness_value(t_statistic = t_cl, dof = dof_cl, q = 1, alpha = 1)
  rv_qa <- robustness_value(t_statistic = t_cl, dof = dof_cl, q = 1, alpha = 0.05)
  sm_ols <- sensemakr(m_dm, treatment = "x_int", benchmark_covariates = c("x_rec", "x_leg", "x_urb"), kd = 1)
  tibble(
    spec = label, est = coef(m_cl)["x_int"], se_cl = se(m_cl)["x_int"], t_cl = t_cl, dof_cl = dof_cl,
    partial_r2_cl = r2_cl, rv_q1_cl = rv_q1, rv_qa_cl = rv_qa,
    ols_rv_q1 = sm_ols$sensitivity_stats$rv_q, ols_rv_qa = sm_ols$sensitivity_stats$rv_qa
  )
}
sm_1b <- bind_rows(
  run_sm_twfe_cost(cost_50, "Full50_TWFE_cost"),
  run_sm_twfe_cost(filter(cost_50, abb != "VA"), "Full50_noVA_TWFE_cost")
)
write_csv(sm_1b, file.path(out_dir, "kill_t2_arm1b_cost_sensemakr.csv"))
cat("\nsensemakr (Cluster-dof conservative AND FWL-OLS) on eff_tgt:base_net_import:\n")
print(sm_1b)

cat("\n================================================================================\n")
cat("3. ASYMMETRIC RESIDENTIAL PASS-THROUGH: CROSSING >=3% COMPLIANCE COST\n")
cat("   (sunab + clean LP-DiD + Pre-Trends + NG Control + Thresholds + Left-Censoring)\n")
cat("================================================================================\n")

# Build first_cost3, first_cost2, first_cost5 across all 50 states
p50 <- panel %>% filter(abb != "DC")
cohorts <- p50 %>%
  group_by(abb, split, region4) %>%
  summarise(
    first_cost_yr = suppressWarnings(min(year[!is.na(lbnl_rps_cost_pct_bill)])),
    first_cost2 = suppressWarnings(min(year[!is.na(lbnl_rps_cost_pct_bill) & lbnl_rps_cost_pct_bill >= 2])),
    first_cost3 = suppressWarnings(min(year[!is.na(lbnl_rps_cost_pct_bill) & lbnl_rps_cost_pct_bill >= 3])),
    first_cost5 = suppressWarnings(min(year[!is.na(lbnl_rps_cost_pct_bill) & lbnl_rps_cost_pct_bill >= 5])),
    .groups = "drop"
  ) %>%
  mutate(
    across(c(first_cost_yr, first_cost2, first_cost3, first_cost5), ~ ifelse(is.infinite(.x), 10000, .x)),
    left_censored_c3 = as.integer(first_cost3 < 10000 & first_cost3 == first_cost_yr)
  )

cat("All states crossing >= 3% compliance cost (and whether left-censored in first reporting year):\n")
print(cohorts %>% filter(first_cost3 < 10000) %>% arrange(split, first_cost3), n = 25)

es_50 <- p50 %>% left_join(cohorts %>% select(abb, first_cost2, first_cost3, first_cost5, left_censored_c3), by = "abb") %>%
  filter(year >= 2000, year <= 2025)

# Run sunab ATT across D35, H15, Full50, Full50_noLeftCens, with & without NG control, thresholds 2/3/5%
run_sunab_pack <- function(dat, label, coh_var = "first_cost3", add_ng = FALSE) {
  d <- if (add_ng) filter(dat, year <= 2024, !is.na(ln_ng_elec)) else dat
  rhs <- paste0("sunab(", coh_var, ", year, ref.p = -1)", if (add_ng) " + ln_ng_elec" else "", " | abb + year")
  n_tr <- n_distinct(d$abb[d[[coh_var]] < 10000])
  lapply(c("ln_p_elec_res", "ln_p_elec_ind", "ln_res_ind_ratio"), function(y) {
    m <- feols(as.formula(paste(y, "~", rhs)), data = d, cluster = ~abb)
    ct_att <- coeftable(summary(m, agg = "ATT"))
    if (is.null(dim(ct_att))) {
      att_v <- ct_att[1]; se_v <- ct_att[2]; t_v <- ct_att[3]; p_v <- ct_att[4]
    } else {
      att_v <- ct_att["ATT", 1]; se_v <- ct_att["ATT", 2]; t_v <- ct_att["ATT", 3]; p_v <- ct_att["ATT", 4]
    }
    # Joint pre-trend Wald test for leads -5 to -2
    cn <- names(coef(m))
    pre_terms <- cn[grepl("year::-([2-5])$", cn)]
    pre_p <- tryCatch({
      w <- wald(m, pre_terms, print = FALSE)
      w$p
    }, error = function(e) NA_real_)
    tibble(spec = label, outcome = y, n_tr = n_tr, n_obs = m$nobs,
           att = unname(att_v), se = unname(se_v), t = unname(t_v), p = unname(p_v),
           pretrend_F_p = pre_p)
  }) %>% bind_rows()
}

pt_sunab <- bind_rows(
  run_sunab_pack(filter(es_50, split == "discovery"), "D35_c3_raw"),
  run_sunab_pack(filter(es_50, split == "holdout"),   "H15_c3_raw"),
  run_sunab_pack(es_50,                               "Full50_c3_raw"),
  run_sunab_pack(filter(es_50, left_censored_c3 == 0),"Full50_c3_noLeftCens"),
  run_sunab_pack(filter(es_50, split == "holdout", left_censored_c3 == 0), "H15_c3_noLeftCens"),
  run_sunab_pack(filter(es_50, split == "discovery"), "D35_c3_NGctrl", add_ng = TRUE),
  run_sunab_pack(filter(es_50, split == "holdout"),   "H15_c3_NGctrl", add_ng = TRUE),
  run_sunab_pack(es_50,                               "Full50_c3_NGctrl", add_ng = TRUE),
  run_sunab_pack(filter(es_50, left_censored_c3 == 0),"Full50_c3_noLC_NGctrl", add_ng = TRUE),
  run_sunab_pack(es_50, "Full50_c2_raw", coh_var = "first_cost2"),
  run_sunab_pack(es_50, "Full50_c5_raw", coh_var = "first_cost5"),
  run_sunab_pack(filter(es_50, split == "holdout"), "H15_c2_raw", coh_var = "first_cost2"),
  run_sunab_pack(filter(es_50, split == "holdout"), "H15_c5_raw", coh_var = "first_cost5")
)
write_csv(pt_sunab, file.path(out_dir, "kill_t2_arm1b_passthrough_sunab.csv"))
cat("\nSun-Abraham ATTs for Crossing Compliance Cost Threshold (D35 vs H15 vs Full 50):\n")
print(pt_sunab, n = 50)

# Clean LP-DiD (h = -4..+6) for D35, H15, Full50 (raw and NG-controlled)
run_lpdid <- function(dat, label, horizons = -4:6, add_ng = FALSE) {
  d <- dat %>% arrange(abb, year) %>% mutate(treat_event = as.integer(year == first_cost3))
  lapply(c("ln_p_elec_res", "ln_p_elec_ind", "ln_res_ind_ratio"), function(yvar) {
    lapply(horizons, function(h) {
      if (h == -1) return(tibble(spec = label, outcome = yvar, h = -1, est = 0, se = 0, p = NA_real_, n = NA_integer_, n_tr = NA_integer_))
      tmp <- d %>%
        group_by(abb) %>%
        mutate(
          dy = (if (h >= 0) lead(.data[[yvar]], h) else lag(.data[[yvar]], -h)) - lag(.data[[yvar]], 1),
          dng = (if (h >= 0) lead(ln_ng_elec, h) else lag(ln_ng_elec, -h)) - lag(ln_ng_elec, 1)
        ) %>%
        ungroup() %>%
        filter(!is.na(dy), treat_event == 1 | (first_cost3 > year + max(0, h)))
      if (add_ng) tmp <- tmp %>% filter(!is.na(dng))
      n_tr <- sum(tmp$treat_event == 1)
      if (n_tr < 3) return(tibble(spec = label, outcome = yvar, h = h, est = NA_real_, se = NA_real_, p = NA_real_, n = nrow(tmp), n_tr = n_tr))
      f <- if (add_ng) dy ~ treat_event + dng | year else dy ~ treat_event | year
      m <- feols(f, data = tmp, cluster = ~abb)
      ct <- coeftable(m)
      tibble(spec = label, outcome = yvar, h = h, est = ct["treat_event", 1], se = ct["treat_event", 2],
             p = ct["treat_event", 4], n = m$nobs, n_tr = n_tr)
    }) %>% bind_rows()
  }) %>% bind_rows()
}

lp_tbl <- bind_rows(
  run_lpdid(filter(es_50, split == "discovery"), "D35_LP_raw"),
  run_lpdid(filter(es_50, split == "holdout"),   "H15_LP_raw"),
  run_lpdid(es_50,                               "Full50_LP_raw"),
  run_lpdid(es_50,                               "Full50_LP_NG", add_ng = TRUE),
  run_lpdid(filter(es_50, left_censored_c3 == 0),"Full50_LP_noLC")
)
write_csv(lp_tbl, file.path(out_dir, "kill_t2_arm1b_passthrough_lpdid.csv"))
cat("\nClean LP-DiD (h = -4..+5) for ln_p_elec_res & ln_res_ind_ratio (D35 vs H15 vs Full 50):\n")
print(lp_tbl %>% filter(outcome %in% c("ln_p_elec_res", "ln_p_elec_ind", "ln_res_ind_ratio"),
                        spec %in% c("D35_LP_raw", "H15_LP_raw", "Full50_LP_raw", "Full50_LP_NG"),
                        h %in% c(-3, -2, 0, 1, 2, 3, 4, 5)), n = 100)

# Continuous pass-through TWFE (ln_p_elec ~ rps_cost_full | abb + year) across D35, H15, Full50!
cat("\n--- Continuous Pass-Through TWFE (2007-2025): ln_p ~ rps_cost_full | abb + year ---\n")
p07 <- p50 %>% filter(year >= 2007, year <= 2025)
cont_pt <- lapply(list(list("D35", filter(p07, split == "discovery")),
                       list("H15", filter(p07, split == "holdout")),
                       list("Full50", p07),
                       list("Full50_noVA", filter(p07, abb != "VA"))), function(s) {
  lapply(c("ln_p_elec_res", "ln_p_elec_ind", "ln_res_ind_ratio"), function(y) {
    m <- feols(as.formula(paste(y, "~ rps_cost_full | abb + year")), data = s[[2]], cluster = ~abb)
    ct <- coeftable(m)
    tibble(sample = s[[1]], outcome = y, est = ct[1,1], se = ct[1,2], p = ct[1,4], n = m$nobs)
  }) %>% bind_rows()
}) %>% bind_rows()
write_csv(cont_pt, file.path(out_dir, "kill_t2_arm1b_cont_passthrough.csv"))
print(cont_pt, n = 20)

# LOSO, LORO, 1000-perm RI on Full 50 sunab(first_cost3) Res & Ratio
cat("\n--- Full-50 LOSO, 4-Region LORO, and 1,000-Perm RI on sunab(first_cost3) ---\n")
tr17 <- sort(unique(es_50$abb[es_50$first_cost3 < 10000]))
loso_pt <- lapply(tr17, function(st) {
  sub <- filter(es_50, abb != st)
  mr <- coeftable(summary(feols(ln_p_elec_res ~ sunab(first_cost3, year, ref.p = -1) | abb + year, data = sub, cluster = ~abb), agg = "ATT"))
  mi <- coeftable(summary(feols(ln_p_elec_ind ~ sunab(first_cost3, year, ref.p = -1) | abb + year, data = sub, cluster = ~abb), agg = "ATT"))
  mt <- coeftable(summary(feols(ln_res_ind_ratio ~ sunab(first_cost3, year, ref.p = -1) | abb + year, data = sub, cluster = ~abb), agg = "ATT"))
  g1 <- function(x, j) if (is.null(dim(x))) unname(x[j]) else unname(x[1, j])
  tibble(dropped = st, res_att = g1(mr,1), res_p = g1(mr,4), ind_att = g1(mi,1), ind_p = g1(mi,4), rat_att = g1(mt,1), rat_p = g1(mt,4))
}) %>% bind_rows()
write_csv(loso_pt, file.path(out_dir, "kill_t2_arm1b_passthrough_loso.csv"))
cat(sprintf("Pass-through LOSO (17 treated st): Res ATT=[%.4f, %.4f] (p<0.05: %d/17, max_p=%.4f) | Ratio ATT=[%.4f, %.4f] (p<0.05: %d/17, max_p=%.4f)\n",
            min(loso_pt$res_att), max(loso_pt$res_att), sum(loso_pt$res_p < 0.05), max(loso_pt$res_p),
            min(loso_pt$rat_att), max(loso_pt$rat_att), sum(loso_pt$rat_p < 0.05), max(loso_pt$rat_p)))

loro_pt <- lapply(c("Northeast", "Midwest", "South", "West"), function(reg) {
  sub <- filter(es_50, region4 != reg)
  mr <- coeftable(summary(feols(ln_p_elec_res ~ sunab(first_cost3, year, ref.p = -1) | abb + year, data = sub, cluster = ~abb), agg = "ATT"))
  mi <- coeftable(summary(feols(ln_p_elec_ind ~ sunab(first_cost3, year, ref.p = -1) | abb + year, data = sub, cluster = ~abb), agg = "ATT"))
  mt <- coeftable(summary(feols(ln_res_ind_ratio ~ sunab(first_cost3, year, ref.p = -1) | abb + year, data = sub, cluster = ~abb), agg = "ATT"))
  g1 <- function(x, j) if (is.null(dim(x))) unname(x[j]) else unname(x[1, j])
  tibble(dropped_region = reg, n_tr = n_distinct(sub$abb[sub$first_cost3 < 10000]),
         res_att = g1(mr,1), res_p = g1(mr,4), ind_att = g1(mi,1), ind_p = g1(mi,4), rat_att = g1(mt,1), rat_p = g1(mt,4))
}) %>% bind_rows()
write_csv(loro_pt, file.path(out_dir, "kill_t2_arm1b_passthrough_loro.csv"))
print(loro_pt)

# 1000-perm RI for Full50 TWFE post_cost3 (and sunab ATT) on ln_p_elec_res & ln_res_ind_ratio
es_50_ri <- es_50 %>% mutate(post_c3 = as.integer(year >= first_cost3))
st_coh <- es_50_ri %>% distinct(abb, first_cost3)
idx_st <- match(es_50_ri$abb, st_coh$abb)
obs_res_twfe <- coef(feols(ln_p_elec_res ~ post_c3 | abb + year, data = es_50_ri, warn = FALSE, notes = FALSE))["post_c3"]
obs_rat_twfe <- coef(feols(ln_res_ind_ratio ~ post_c3 | abb + year, data = es_50_ri, warn = FALSE, notes = FALSE))["post_c3"]
B <- 1000
ri_res <- numeric(B); ri_rat <- numeric(B)
for (b in seq_len(B)) {
  p_coh <- sample(st_coh$first_cost3)[idx_st]
  es_50_ri$p_post <- as.integer(es_50_ri$year >= p_coh)
  ri_res[b] <- coef(feols(ln_p_elec_res ~ p_post | abb + year, data = es_50_ri, warn = FALSE, notes = FALSE))["p_post"]
  ri_rat[b] <- coef(feols(ln_res_ind_ratio ~ p_post | abb + year, data = es_50_ri, warn = FALSE, notes = FALSE))["p_post"]
}
cat(sprintf("1,000-Perm RI (post >=3%% cost TWFE Full 50): Res est=%+.4f (RI p=%.4f) | Ratio est=%+.4f (RI p=%.4f)\n",
            obs_res_twfe, (sum(abs(ri_res) >= abs(obs_res_twfe)) + 1) / (B + 1),
            obs_rat_twfe, (sum(abs(ri_rat) >= abs(obs_rat_twfe)) + 1) / (B + 1)))

cat("\nDONE kill_t2_03_arm1b_cost_passthrough.R\n")
