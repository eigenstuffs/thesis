#!/usr/bin/env Rscript
# kill_t2_02_arm1a_hollowing_out.R
# Hostile Reviewer 2 Kill-Test of Candidate Theory 2, Arm 1A:
# "The Statutory Hollowing-Out Gradient (Regulated Monopolies Buy Off Opposition Ex Ante)"
# Tests Discovery 35, Holdout 15, Full 50 (+ DC), capacity-RPS edge cases (KS/TX/IA),
# open_judgment_calls.csv alternatives (CO, CT, MA, NY, VA, TX, KS, CA, NM),
# market-structure definitions, LOSO, 4-region LORO, 1000-perm RI, and sensemakr.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(sensemakr)
})

options(width = 180)
set.seed(20260401)
cat("WD:", getwd(), "\n")

panel <- readRDS("awh_theory/data/theory_panel_1998_2026.rds")
out_dir <- "awh_theory/outputs"

div_to_reg <- c(
  "New England" = "Northeast", "Middle Atlantic" = "Northeast",
  "East North Central" = "Midwest", "West North Central" = "Midwest",
  "South Atlantic" = "South", "East South Central" = "South", "West South Central" = "South",
  "Mountain" = "West", "Pacific" = "West"
)

# Apply exact open_judgment_calls.csv alternatives for x_rps_binding_audited
panel <- panel %>%
  mutate(
    region4 = unname(div_to_reg[as.character(CensusDivision)]),
    # Objective pre-specified pure restructured market definition:
    # pre21_Dereg == 1 AND Gen_IPP_Share > 60% (excludes partially regulated OR=27.5%, VA=20.3%, MI=30.4%)
    # Check: matches D35 exact list {IL,MA,MD,ME,NJ,OH,PA,RI} and yields H15 {CT,DE,NH,NY,TX}
    x_rps_jc_alt = x_rps_binding_audited
  ) %>%
  group_by(abb) %>%
  mutate(
    gen_ipp_18_20 = mean(Gen_IPP_Share[year %in% 2018:2020], na.rm = TRUE),
    pure_rec = as.integer(!is.na(pre21_Dereg) & pre21_Dereg == 1 & gen_ipp_18_20 > 60),
    pure_rec_noNYTX = as.integer(pure_rec == 1 & !(abb %in% c("NY", "TX"))),
    base_gen_to_sales = mean(gen_to_sales[year %in% 1998:2006], na.rm = TRUE),
    base_net_import = 1 - base_gen_to_sales,
    base_nuclear_pct = mean(nucleargen_pct[year %in% 1998:2005], na.rm = TRUE),
    base_mfg_gdp = mean(sh_realgdp_mfg[year %in% 1998:2005], na.rm = TRUE)
  ) %>%
  ungroup()

# Exact judgment-call replacements from bw_audit/logs/open_judgment_calls.csv
panel <- panel %>%
  mutate(
    x_rps_jc_alt = case_when(
      # CA 2007-2009: 1.15 pts lower (15.85, 16.85, 17.85)
      abb == "CA" & year == 2007 ~ 15.85,
      abb == "CA" & year == 2008 ~ 16.85,
      abb == "CA" & year == 2009 ~ 17.85,
      # CO 2007-2026: LBNL weighted total instead of IOU-only headline
      abb == "CO" & year >= 2007 & !is.na(lbnl_rps_target_pct) ~ lbnl_rps_target_pct,
      # CT 2001-2003: 6.25, 6.5, 6.75
      abb == "CT" & year == 2001 ~ 6.25,
      abb == "CT" & year == 2002 ~ 6.50,
      abb == "CT" & year == 2003 ~ 6.75,
      # KS 2011-2014: sales share (7.04, 7.21, 7.43, 7.26)
      abb == "KS" & year == 2011 ~ 7.04,
      abb == "KS" & year == 2012 ~ 7.21,
      abb == "KS" & year == 2013 ~ 7.43,
      abb == "KS" & year == 2014 ~ 7.26,
      # MA 2009-2026: include existing-resource tier (LBNL values from judgment call)
      abb == "MA" & year == 2009 ~ 11.10, abb == "MA" & year == 2010 ~ 12.10,
      abb == "MA" & year == 2011 ~ 13.10, abb == "MA" & year == 2012 ~ 14.10,
      abb == "MA" & year == 2013 ~ 13.00, abb == "MA" & year == 2014 ~ 14.25,
      abb == "MA" & year == 2015 ~ 15.50, abb == "MA" & year == 2016 ~ 17.03,
      abb == "MA" & year == 2017 ~ 18.09, abb == "MA" & year == 2018 ~ 19.12,
      abb == "MA" & year == 2019 ~ 20.19, abb == "MA" & year == 2020 ~ 22.71,
      abb == "MA" & year == 2021 ~ 25.26, abb == "MA" & year == 2022 ~ 27.30,
      abb == "MA" & year == 2023 ~ 29.17, abb == "MA" & year == 2024 ~ 31.30,
      abb == "MA" & year == 2025 ~ 34.11, abb == "MA" & year == 2026 ~ 37.07,
      # NM 2009-2010: LBNL 6
      abb == "NM" & year %in% c(2009, 2010) ~ 6.0,
      # NY 2006-2016: LBNL covered sales target; 2004-2005=0 (compliance began 2006); 2025-2026=NA
      abb == "NY" & year %in% c(2004, 2005) ~ 0,
      abb == "NY" & year >= 2006 & year <= 2016 & !is.na(lbnl_rps_target_pct) ~ lbnl_rps_target_pct,
      abb == "NY" & year %in% c(2025, 2026) ~ NA_real_,
      # TX 2023: 4.84; 2025: 0.2
      abb == "TX" & year == 2023 ~ 4.84,
      abb == "TX" & year == 2025 ~ 0.20,
      # VA 2021-2026: total sales share (8.95, 10.78, 12.89, 15.27, 17.91, 20.25)
      abb == "VA" & year == 2021 ~ 8.95,  abb == "VA" & year == 2022 ~ 10.78,
      abb == "VA" & year == 2023 ~ 12.89, abb == "VA" & year == 2024 ~ 15.27,
      abb == "VA" & year == 2025 ~ 17.91, abb == "VA" & year == 2026 ~ 20.25,
      TRUE ~ x_rps_binding_audited
    )
  )

# Compute state-level hollowing-out metrics
build_rps_cs <- function(dat) {
  dat %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(
      exempt_load_clean = ifelse(lbnl_rps_target_pct > 0 & lbnl_rps_applicable_sales_gwh > 0,
                                 1 - lbnl_rps_applicable_share, NA_real_),
      hollow_raw = ifelse(x_rps_binding_audited > 0 & !is.na(lbnl_rps_effective_target_pct),
                          (x_rps_binding_audited - lbnl_rps_effective_target_pct) / x_rps_binding_audited, NA_real_),
      hollow_pos = pmax(0, hollow_raw),
      # Judgment-call adjusted hollowing fraction
      hollow_jc_raw = ifelse(!is.na(x_rps_jc_alt) & x_rps_jc_alt > 0 & !is.na(lbnl_rps_effective_target_pct),
                             (x_rps_jc_alt - lbnl_rps_effective_target_pct) / x_rps_jc_alt, NA_real_),
      hollow_jc_pos = pmax(0, hollow_jc_raw),
      # Pure LBNL-internal hollowing: (lbnl_rps_target_pct - lbnl_rps_effective_target_pct) / lbnl_rps_target_pct
      # (Note: mathematically equals 1 - lbnl_rps_applicable_share when eff = target * share, check if different!)
      hollow_lbnl_int = ifelse(!is.na(lbnl_rps_target_pct) & lbnl_rps_target_pct > 0 & !is.na(lbnl_rps_effective_target_pct),
                               (lbnl_rps_target_pct - lbnl_rps_effective_target_pct) / lbnl_rps_target_pct, NA_real_)
    ) %>%
    filter(any(x_rps_binding_audited > 0, na.rm = TRUE)) %>%
    mutate(first_rps_yr = min(year[x_rps_binding_audited > 0], na.rm = TRUE)) %>%
    summarise(
      split = first(split),
      region4 = first(region4),
      first_rps_yr = first(first_rps_yr),
      pure_rec = first(pure_rec),
      pure_rec_noNYTX = first(pure_rec_noNYTX),
      pre21_dereg = first(pre21_Dereg),
      ever_dereg = first(EverDeregulated),
      gen_ipp = first(gen_ipp_18_20),
      base_ideo = first(Base_Ideology),
      pre21_ideo = first(pre21_Ideology),
      ideo_at_adopt = {
        yr_ref <- min(2020, max(1998, first(first_rps_yr)))
        Ideology[year == yr_ref][1]
      },
      base_fossil_pc = first(Base_FossilProd_pc),
      base_coal = first(Base_CoalGen_Share),
      urban_2020 = first(PctUrban_2020),
      base_nuclear = first(base_nuclear_pct),
      base_mfg = first(base_mfg_gdp),
      exempt_mature = {
        m <- exempt_load_clean[year >= first(first_rps_yr) + 2 & !is.na(exempt_load_clean)]
        if (length(m) > 0) mean(m) else mean(exempt_load_clean, na.rm = TRUE)
      },
      exempt_all = mean(exempt_load_clean, na.rm = TRUE),
      hollow_raw_mat = {
        m <- hollow_raw[year >= first(first_rps_yr) + 2 & !is.na(hollow_raw)]
        if (length(m) > 0) mean(m) else mean(hollow_raw, na.rm = TRUE)
      },
      hollow_pos_mat = {
        m <- hollow_pos[year >= first(first_rps_yr) + 2 & !is.na(hollow_pos)]
        if (length(m) > 0) mean(m) else mean(hollow_pos, na.rm = TRUE)
      },
      hollow_jc_raw_mat = {
        m <- hollow_jc_raw[year >= first(first_rps_yr) + 2 & !is.na(hollow_jc_raw)]
        if (length(m) > 0) mean(m) else mean(hollow_jc_raw, na.rm = TRUE)
      },
      hollow_jc_pos_mat = {
        m <- hollow_jc_pos[year >= first(first_rps_yr) + 2 & !is.na(hollow_jc_pos)]
        if (length(m) > 0) mean(m) else mean(hollow_jc_pos, na.rm = TRUE)
      },
      hollow_lbnl_mat = {
        m <- hollow_lbnl_int[year >= first(first_rps_yr) + 2 & !is.na(hollow_lbnl_int)]
        if (length(m) > 0) mean(m) else mean(hollow_lbnl_int, na.rm = TRUE)
      },
      .groups = "drop"
    ) %>%
    mutate(across(where(is.numeric), ~ ifelse(is.nan(.x) | is.infinite(.x), NA_real_, .x)))
}

rps_all <- build_rps_cs(panel)
rps_50  <- rps_all %>% filter(abb != "DC")
rps_d35 <- rps_50 %>% filter(split == "discovery")
rps_h15 <- rps_50 %>% filter(split == "holdout")

cat(sprintf("RPS states: Full50 = %d (D35 = %d, H15 = %d) + DC\n", nrow(rps_50), nrow(rps_d35), nrow(rps_h15)))
cat("\n--- Comparison of original hollow_raw_mat vs JC-adjusted hollow_jc_raw_mat for judgment-call states ---\n")
print(rps_50 %>% filter(abb %in% c("CA","CO","CT","KS","MA","NM","NY","TX","VA")) %>%
        select(abb, split, pure_rec, exempt_mature, hollow_raw_mat, hollow_jc_raw_mat, hollow_pos_mat, hollow_jc_pos_mat, hollow_lbnl_mat), n = 15)

# Helper: bivariate stats + 1000-perm RI
eval_biv <- function(dat, y, x, label, B = 1000) {
  sub <- dat %>% filter(!is.na(.data[[y]]), !is.na(.data[[x]]))
  if (nrow(sub) < 5 || sd(sub[[x]]) == 0 || sd(sub[[y]]) == 0) {
    return(tibble(sample = label, outcome = y, predictor = x, n = nrow(sub),
                  ols_beta = NA_real_, ols_se = NA_real_, ols_p = NA_real_,
                  r = NA_real_, r_p = NA_real_, rho = NA_real_, rho_p = NA_real_, ri_p = NA_real_))
  }
  m <- lm(as.formula(paste(y, "~", x)), data = sub)
  sm <- summary(m)$coefficients
  ct_p <- cor.test(sub[[x]], sub[[y]])
  ct_s <- suppressWarnings(cor.test(sub[[x]], sub[[y]], method = "spearman"))
  obs <- abs(cor(sub[[x]], sub[[y]]))
  sims <- replicate(B, abs(cor(sub[[x]], sample(sub[[y]]))))
  ri_p <- (sum(sims >= obs) + 1) / (B + 1)
  tibble(
    sample = label, outcome = y, predictor = x, n = nrow(sub),
    ols_beta = sm[2, 1], ols_se = sm[2, 2], ols_p = sm[2, 4],
    r = unname(ct_p$estimate), r_p = ct_p$p.value,
    rho = unname(ct_s$estimate), rho_p = ct_s$p.value,
    ri_p = ri_p
  )
}

cat("\n================================================================================\n")
cat("1. CORE ARM 1A REPLICATION & HOLDOUT TESTS (D35 vs H15 vs FULL 50 + EDGE CASES)\n")
cat("================================================================================\n")
samples <- list(
  "D35" = rps_d35,
  "H15" = rps_h15,
  "Full50" = rps_50,
  "Full50_noKSTXIA" = filter(rps_50, !(abb %in% c("KS", "TX", "IA"))),
  "Full50_noKS" = filter(rps_50, abb != "KS"),
  "Full50_noTX" = filter(rps_50, abb != "TX"),
  "Full50_noMA_VA_NY" = filter(rps_50, !(abb %in% c("MA", "VA", "NY"))),
  "H15_noTX" = filter(rps_h15, abb != "TX"),
  "H15_noNYTX" = filter(rps_h15, !(abb %in% c("NY", "TX")))
)

outcomes_1a <- c("exempt_mature", "hollow_raw_mat", "hollow_pos_mat", "hollow_jc_raw_mat", "hollow_jc_pos_mat", "hollow_lbnl_mat")
preds_1a    <- c("pure_rec", "pure_rec_noNYTX", "pre21_dereg", "ever_dereg", "gen_ipp", "base_ideo", "pre21_ideo", "base_fossil_pc")

biv_list <- list()
for (sname in names(samples)) {
  for (y in outcomes_1a) {
    for (x in preds_1a) {
      biv_list[[length(biv_list) + 1]] <- eval_biv(samples[[sname]], y, x, sname, B = 1000)
    }
  }
}
biv_tbl <- bind_rows(biv_list)
write_csv(biv_tbl, file.path(out_dir, "kill_t2_arm1a_bivariate.csv"))

cat("--- KEY CLAIMS: D35 vs H15 vs Full50 vs Full50_noKSTXIA ---\n")
print(biv_tbl %>%
        filter(sample %in% c("D35", "H15", "Full50", "Full50_noKSTXIA"),
               (predictor == "pure_rec" & outcome %in% c("exempt_mature", "hollow_raw_mat", "hollow_pos_mat", "hollow_jc_raw_mat", "hollow_jc_pos_mat", "hollow_lbnl_mat")) |
               (predictor %in% c("pre21_dereg", "gen_ipp") & outcome %in% c("exempt_mature", "hollow_raw_mat", "hollow_jc_raw_mat")) |
               (predictor %in% c("base_ideo", "pre21_ideo", "base_fossil_pc") & outcome %in% c("exempt_mature", "hollow_raw_mat", "hollow_jc_raw_mat"))) %>%
        select(outcome, predictor, sample, n, ols_beta, ols_p, r, rho, rho_p, ri_p) %>%
        arrange(outcome, predictor, sample), n = 100)

cat("\n--- CHECK MULTIVARIATE OLS (D35 vs H15 vs Full50, Original vs Judgment-Call Fixed) ---\n")
mv_specs <- list(
  list(lbl = "D35_hollow_raw_pure_rec_mv",   f = hollow_raw_mat ~ pure_rec + base_ideo + urban_2020 + base_nuclear, d = rps_d35),
  list(lbl = "D35_hollow_pos_pure_rec_mv",   f = hollow_pos_mat ~ pure_rec + base_ideo + urban_2020 + base_nuclear, d = rps_d35),
  list(lbl = "D35_hollow_jc_raw_pure_rec_mv",f = hollow_jc_raw_mat ~ pure_rec + base_ideo + urban_2020 + base_nuclear, d = rps_d35),
  list(lbl = "D35_exempt_mv",                f = exempt_mature ~ pure_rec + base_ideo + base_coal + urban_2020, d = rps_d35),
  list(lbl = "H15_hollow_raw_pure_rec_mv",   f = hollow_raw_mat ~ pure_rec + base_ideo, d = rps_h15),
  list(lbl = "H15_hollow_jc_raw_pure_rec_mv",f = hollow_jc_raw_mat ~ pure_rec + base_ideo, d = rps_h15),
  list(lbl = "H15_exempt_mv",                f = exempt_mature ~ pure_rec + base_ideo, d = rps_h15),
  list(lbl = "Full50_hollow_raw_mv",         f = hollow_raw_mat ~ pure_rec + base_ideo + urban_2020 + base_nuclear, d = rps_50),
  list(lbl = "Full50_hollow_pos_mv",         f = hollow_pos_mat ~ pure_rec + base_ideo + urban_2020 + base_nuclear, d = rps_50),
  list(lbl = "Full50_hollow_jc_raw_mv",      f = hollow_jc_raw_mat ~ pure_rec + base_ideo + urban_2020 + base_nuclear, d = rps_50),
  list(lbl = "Full50_hollow_jc_pos_mv",      f = hollow_jc_pos_mat ~ pure_rec + base_ideo + urban_2020 + base_nuclear, d = rps_50),
  list(lbl = "Full50_exempt_mv",             f = exempt_mature ~ pure_rec + base_ideo + base_coal + urban_2020, d = rps_50),
  list(lbl = "Full50_noKSTXIA_hollow_jc_mv", f = hollow_jc_raw_mat ~ pure_rec + base_ideo + urban_2020 + base_nuclear, d = filter(rps_50, !(abb %in% c("KS","TX","IA")))),
  list(lbl = "Full50_noKSTXIA_exempt_mv",    f = exempt_mature ~ pure_rec + base_ideo + base_coal + urban_2020, d = filter(rps_50, !(abb %in% c("KS","TX","IA"))))
)

mv_tbl <- lapply(mv_specs, function(sp) {
  m <- lm(sp$f, data = sp$d)
  sm <- summary(m)$coefficients
  tibble(model = sp$lbl, term = rownames(sm), est = sm[,1], se = sm[,2], t = sm[,3], p = sm[,4], n = nobs(m), r2 = summary(m)$r.squared)
}) %>% bind_rows()
write_csv(mv_tbl, file.path(out_dir, "kill_t2_arm1a_multivariate.csv"))
print(mv_tbl %>% filter(term %in% c("pure_rec", "base_ideo")), n = 40)

cat("\n================================================================================\n")
cat("2. FULL-50 LOSO (ALL 31 RPS STATES) & 4-REGION LORO\n")
cat("================================================================================\n")
loso_1a <- lapply(rps_50$abb, function(st) {
  sub <- filter(rps_50, abb != st)
  s_ex <- filter(sub, !is.na(exempt_mature))
  m_hr <- lm(hollow_raw_mat ~ pure_rec, data = sub)
  m_jc <- lm(hollow_jc_raw_mat ~ pure_rec, data = sub)
  m_ex <- lm(exempt_mature ~ pure_rec, data = s_ex)
  c_id <- cor.test(s_ex$exempt_mature, s_ex$base_ideo)
  c_fo <- suppressWarnings(cor.test(s_ex$exempt_mature, s_ex$base_fossil_pc, method = "spearman"))
  tibble(
    dropped = st,
    hraw_rec = coef(m_hr)["pure_rec"], hraw_rec_p = summary(m_hr)$coefficients["pure_rec", 4],
    hjc_rec  = coef(m_jc)["pure_rec"], hjc_rec_p  = summary(m_jc)$coefficients["pure_rec", 4],
    ex_rec   = coef(m_ex)["pure_rec"], ex_rec_p   = summary(m_ex)$coefficients["pure_rec", 4],
    ex_ideo_r = unname(c_id$estimate), ex_ideo_p = c_id$p.value,
    ex_foss_rho = unname(c_fo$estimate), ex_foss_p = c_fo$p.value
  )
}) %>% bind_rows()
write_csv(loso_1a, file.path(out_dir, "kill_t2_arm1a_loso.csv"))
cat("LOSO Summary across all 31 RPS states (Full 50):\n")
cat(sprintf("  hollow_raw ~ pure_rec:   min=%.4f, max=%.4f | p<0.05 in %d/31 | worst drop: %s (p=%.4f)\n",
            min(loso_1a$hraw_rec), max(loso_1a$hraw_rec), sum(loso_1a$hraw_rec_p < 0.05),
            loso_1a$dropped[which.max(loso_1a$hraw_rec_p)], max(loso_1a$hraw_rec_p)))
cat(sprintf("  hollow_JC  ~ pure_rec:   min=%.4f, max=%.4f | p<0.05 in %d/31 | worst drop: %s (p=%.4f)\n",
            min(loso_1a$hjc_rec), max(loso_1a$hjc_rec), sum(loso_1a$hjc_rec_p < 0.05),
            loso_1a$dropped[which.max(loso_1a$hjc_rec_p)], max(loso_1a$hjc_rec_p)))
cat(sprintf("  exempt_mat ~ pure_rec:   min=%.4f, max=%.4f | p<0.05 in %d/31 | worst drop: %s (p=%.4f)\n",
            min(loso_1a$ex_rec), max(loso_1a$ex_rec), sum(loso_1a$ex_rec_p < 0.05),
            loso_1a$dropped[which.max(loso_1a$ex_rec_p)], max(loso_1a$ex_rec_p)))
cat(sprintf("  exempt_mat ~ base_ideo:  r=[%.3f, %.3f] | p<0.05 in %d/31 | worst drop: %s (p=%.4f)\n",
            min(loso_1a$ex_ideo_r), max(loso_1a$ex_ideo_r), sum(loso_1a$ex_ideo_p < 0.05),
            loso_1a$dropped[which.max(loso_1a$ex_ideo_p)], max(loso_1a$ex_ideo_p)))
cat(sprintf("  exempt_mat ~ fossil_pc:  rho=[%.3f, %.3f] | p<0.05 in %d/31 | worst drop: %s (p=%.4f)\n",
            min(loso_1a$ex_foss_rho), max(loso_1a$ex_foss_rho), sum(loso_1a$ex_foss_p < 0.05),
            loso_1a$dropped[which.max(loso_1a$ex_foss_p)], max(loso_1a$ex_foss_p)))

# 4-Region LORO
loro_1a <- lapply(c("Northeast", "Midwest", "South", "West"), function(reg) {
  sub <- filter(rps_50, region4 != reg)
  s_ex <- filter(sub, !is.na(exempt_mature))
  m_hr <- lm(hollow_raw_mat ~ pure_rec, data = sub)
  m_jc <- lm(hollow_jc_raw_mat ~ pure_rec, data = sub)
  m_ex <- lm(exempt_mature ~ pure_rec, data = s_ex)
  c_id <- cor.test(s_ex$exempt_mature, s_ex$base_ideo)
  c_fo <- suppressWarnings(cor.test(s_ex$exempt_mature, s_ex$base_fossil_pc, method = "spearman"))
  tibble(
    dropped_region = reg, n = nrow(sub),
    hraw_rec = coef(m_hr)["pure_rec"], hraw_rec_p = summary(m_hr)$coefficients["pure_rec", 4],
    hjc_rec  = coef(m_jc)["pure_rec"], hjc_rec_p  = summary(m_jc)$coefficients["pure_rec", 4],
    ex_rec   = coef(m_ex)["pure_rec"], ex_rec_p   = summary(m_ex)$coefficients["pure_rec", 4],
    ex_ideo_r = unname(c_id$estimate), ex_ideo_p = c_id$p.value,
    ex_foss_rho = unname(c_fo$estimate), ex_foss_p = c_fo$p.value
  )
}) %>% bind_rows()
write_csv(loro_1a, file.path(out_dir, "kill_t2_arm1a_loro.csv"))
cat("\n4-Region LORO (Full 50):\n")
print(loro_1a)

cat("\n================================================================================\n")
cat("3. SENSEMAKR SENSITIVITY ANALYSIS (FULL 50)\n")
cat("================================================================================\n")
# 1) hollow_raw_mat ~ pure_rec + base_ideo + urban_2020
m_sm1 <- lm(hollow_raw_mat ~ pure_rec + base_ideo + urban_2020, data = rps_50)
sm1 <- sensemakr(m_sm1, treatment = "pure_rec", benchmark_covariates = c("base_ideo", "urban_2020"), kd = 1)
cat("--- sensemakr: hollow_raw_mat ~ pure_rec + base_ideo + urban_2020 ---\n")
print(summary(sm1))

# 2) hollow_jc_raw_mat ~ pure_rec + base_ideo + urban_2020
m_sm2 <- lm(hollow_jc_raw_mat ~ pure_rec + base_ideo + urban_2020, data = rps_50)
sm2 <- sensemakr(m_sm2, treatment = "pure_rec", benchmark_covariates = c("base_ideo", "urban_2020"), kd = 1)
cat("\n--- sensemakr: hollow_jc_raw_mat (JC-fixed) ~ pure_rec + base_ideo + urban_2020 ---\n")
print(summary(sm2))

# 3) exempt_mature ~ base_ideo + pure_rec + urban_2020
m_sm3 <- lm(exempt_mature ~ base_ideo + pure_rec + urban_2020, data = filter(rps_50, !is.na(exempt_mature)))
sm3 <- sensemakr(m_sm3, treatment = "base_ideo", benchmark_covariates = c("pure_rec", "urban_2020"), kd = 1)
cat("\n--- sensemakr: exempt_mature ~ base_ideo + pure_rec + urban_2020 ---\n")
print(summary(sm3))

sm_summary <- tibble(
  model = c("hollow_raw~pure_rec", "hollow_jc~pure_rec", "exempt~base_ideo"),
  est = c(sm1$sensitivity_stats$estimate, sm2$sensitivity_stats$estimate, sm3$sensitivity_stats$estimate),
  se = c(sm1$sensitivity_stats$se, sm2$sensitivity_stats$se, sm3$sensitivity_stats$se),
  t_stat = c(sm1$sensitivity_stats$t_statistic, sm2$sensitivity_stats$t_statistic, sm3$sensitivity_stats$t_statistic),
  r2yd_x = c(sm1$sensitivity_stats$r2yd.x, sm2$sensitivity_stats$r2yd.x, sm3$sensitivity_stats$r2yd.x),
  rv_q1 = c(sm1$sensitivity_stats$rv_q, sm2$sensitivity_stats$rv_q, sm3$sensitivity_stats$rv_q),
  rv_qa = c(sm1$sensitivity_stats$rv_qa, sm2$sensitivity_stats$rv_qa, sm3$sensitivity_stats$rv_qa)
)
write_csv(sm_summary, file.path(out_dir, "kill_t2_arm1a_sensemakr.csv"))
print(sm_summary)

cat("\nDONE kill_t2_02_arm1a_hollowing_out.R\n")
