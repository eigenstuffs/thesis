#!/usr/bin/env Rscript
# kill_t4_01_arm1_leakage.R
# Hostile Reviewer 2 Kill-Test for Theory 4, Arm 1:
#   "The Jurisdictional Leakage Law (Exact Kaya-Trade Decomposition:
#    Production Caps Leak; Border-Adjusted Caps Price; RPS Doesn't Outsource)"
# STRICT FE DISCIPLINE: State + Year FE ONLY (feols(..., | abb + year, cluster = ~abb)),
# clean sunab, clean LP-DiD. NO State[Year] trends, NO Region x Year crutches!

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(sensemakr)
})

set.seed(20260401)
wd <- getwd()
out_dir <- file.path(wd, "awh_theory/outputs")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cat("=== ARM 1 KILL-TEST: JURISDICTIONAL LEAKAGE LAW ===\n")
cat("Working dir:", wd, "\n\n")

# 1. LOAD PANEL & BORDERS
panel <- readRDS(file.path(wd, "awh_theory/data/theory_panel_1998_2026.rds"))
borders_path <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/state_borders.csv"
borders_all <- read_csv(borders_path, show_col_types = FALSE)

# Build derived Kaya-Trade & fuel-share variables across ALL 51 jurisdictions
df_all <- panel %>%
  arrange(abb, year) %>%
  mutate(
    fossil_gen_mwh  = coalgen_mwh + gasgen_mwh + oilgen_mwh,
    fossil_to_sales = fossil_gen_mwh / elec_sales_total_mwh,
    coal_to_sales   = coalgen_mwh / elec_sales_total_mwh,
    gas_to_sales    = gasgen_mwh / elec_sales_total_mwh,
    oil_to_sales    = oilgen_mwh / elec_sales_total_mwh,
    nuc_to_sales    = nucleargen_mwh / elec_sales_total_mwh,
    ren_to_sales    = renewgen_mwh / elec_sales_total_mwh,
    windsol_to_sales = (windgen_mwh + solargen_mwh) / elec_sales_total_mwh,
    elnib_net_import_share = ifelse(!is.na(ELNIB) & !is.na(seds_TEEIB) & seds_TEEIB > 0, ELNIB / seds_TEEIB, NA_real_),
    elisb_dom_only_share   = elisb_net_import_share - elnib_net_import_share,
    ln_ind_elec_pc  = ifelse(!is.na(seds_ESICB) & seds_ESICB > 0, log(seds_ESICB / pop), NA_real_),
    ln_res_elec_pc  = ifelse(!is.na(seds_ESRCB) & seds_ESRCB > 0, log(seds_ESRCB / pop), NA_real_),
    ln_totalgen_pc  = ifelse(!is.na(totalgen_mwh) & totalgen_mwh > 0, log(totalgen_mwh / pop), NA_real_),
    net_export_mwh_pc = (totalgen_mwh - elec_sales_total_mwh) / pop,
    coal_mwh_pc     = coalgen_mwh / pop,
    gas_mwh_pc      = gasgen_mwh / pop,

    # Cap architecture indicators (ALL 50 states!)
    rggi_states_all = abb %in% c("CT", "DE", "MA", "MD", "ME", "NH", "NJ", "NY", "RI", "VA", "VT"),
    pjm_rggi_st     = abb %in% c("DE", "MD", "NJ", "VA"),
    isone_rggi_st   = abb %in% c("CT", "MA", "ME", "NH", "RI", "VT"),
    nyiso_rggi_st   = abb %in% c("NY"),
    west_bca_st     = abb %in% c("CA", "WA"),

    p_cap_all       = environment_ghg_cap_audited,
    p_cap_enact     = environment_ghg_cap_audited_enactment,
    p_cap_rggi      = as.integer(environment_ghg_cap_audited == 1 & rggi_states_all),
    p_cap_pjm       = as.integer(environment_ghg_cap_audited == 1 & pjm_rggi_st),
    p_cap_isone     = as.integer(environment_ghg_cap_audited == 1 & isone_rggi_st),
    p_cap_nyiso     = as.integer(environment_ghg_cap_audited == 1 & nyiso_rggi_st),
    p_cap_west      = as.integer(environment_ghg_cap_audited == 1 & west_bca_st),
    p_cap_hi        = as.integer(environment_ghg_cap_audited == 1 & abb == "HI"),

    # Alternative cap codings per open_judgment_calls.csv
    p_cap_wa2017_1  = ifelse(abb == "WA" & year == 2017, 1L, as.integer(environment_ghg_cap_audited)),
    p_cap_no_hi     = ifelse(abb == "HI", 0L, as.integer(environment_ghg_cap_audited)),
    p_cap_rggi2009  = case_when(
      abb %in% c("MA", "NH") & year %in% c(2006, 2007, 2008) ~ 0L,
      rggi_states_all ~ as.integer(environment_ghg_cap_audited),
      TRUE ~ 0L
    ),
    p_cap_all_rggi2009 = case_when(
      abb %in% c("MA", "NH") & year %in% c(2006, 2007, 2008) ~ 0L,
      TRUE ~ as.integer(environment_ghg_cap_audited)
    ),
    p_rps_lbnl_10pp = lbnl_rps_effective_target_pct / 10,
    p_rps_aud_10pp  = x_rps_binding_audited / 10
  ) %>%
  group_by(abb) %>%
  mutate(
    across(
      c(p_cap_all, p_cap_enact, p_cap_rggi, p_cap_pjm, p_cap_isone, p_cap_nyiso,
        p_cap_west, p_cap_hi, p_cap_wa2017_1, p_cap_no_hi, p_cap_rggi2009,
        p_cap_all_rggi2009, p_rps_lbnl_10pp, p_rps_aud_10pp),
      ~dplyr::lag(.x, 1),
      .names = "{.col}_l1"
    )
  ) %>%
  ungroup()

# Verify Kaya-Trade identity on Full 50
df50 <- df_all %>% filter(split != "dc_special")
kt_chk <- df50 %>%
  filter(!is.na(ln_co2_elec_pc) & !is.na(ln_sales_pc) & !is.na(ln_gen_to_sales) & !is.na(ln_co2_per_mwh)) %>%
  mutate(err = abs(ln_co2_elec_pc - (ln_sales_pc + ln_gen_to_sales + ln_co2_per_mwh)))
cat(sprintf("Kaya-Trade identity max err on Full 50: %.2e (n=%d)\n\n", max(kt_chk$err), nrow(kt_chk)))

# ==============================================================================
# PART 1: DESCRIPTIVES FIRST — FORENSIC STATE-BY-STATE AUDIT OF HOLDOUT RGGI (CT, DE, NH, NY)
#         & ALL CAPPED STATES (PRE-2009 vs EARLY RGGI 2009-2016 vs LATE RGGI 2017-2025)
# ==============================================================================
cat("=== PART 1A: STATE-BY-STATE TRAJECTORIES OF HOLDOUT RGGI STATES (CT, DE, NH, NY), 2004-2025 ===\n")
holdout_rggi_traj <- df50 %>%
  filter(abb %in% c("CT", "DE", "NH", "NY"), year >= 2004, year <= 2025) %>%
  select(abb, year, cap = environment_ghg_cap_audited,
         gts = gen_to_sales, ln_gts = ln_gen_to_sales,
         elisb = elisb_net_import_share, elnib = elnib_net_import_share, dom_imp = elisb_dom_only_share,
         fossil_gts = fossil_to_sales, coal_gts = coal_to_sales, gas_gts = gas_to_sales,
         nuc_gts = nuc_to_sales, ren_gts = ren_to_sales,
         co2_elec_pc = co2_elec_percapita_mt, ln_co2_elec_pc, ln_sales_pc, ln_co2_per_mwh,
         p_elec_real = electricityprice_real2024)
write_csv(holdout_rggi_traj, file.path(out_dir, "kill_t4_arm1_holdout_rggi_trajectories.csv"))

for (st in c("CT", "DE", "NH", "NY")) {
  cat(sprintf("\n--- %s (Holdout RGGI) 2005-2025 ---\n", st))
  print(
    holdout_rggi_traj %>%
      filter(abb == st, year %in% c(2005, 2006, 2007, 2008, 2009, 2010, 2012, 2015, 2018, 2019, 2020, 2021, 2022, 2024, 2025)) %>%
      mutate(across(where(is.numeric) & !matches("year|cap"), ~round(.x, 3))) %>%
      select(year, cap, gts, elisb, dom_imp, fossil_gts, coal_gts, gas_gts, nuc_gts, co2_elec_pc, p_elec_real),
    n = 20, width = 180
  )
}

cat("\n=== PART 1B: PRE vs POST SUMMARY FOR EVERY CAPPED STATE (ALL 14 CAP STATES + NON-CAP BENCHMARKS) ===\n")
cap_state_meta <- tribble(
  ~abb, ~group, ~t0,
  "CT", "Holdout_RGGI_ISONE", 2009,
  "DE", "Holdout_RGGI_PJM",   2009,
  "NH", "Holdout_RGGI_ISONE", 2007,
  "NY", "Holdout_RGGI_NYISO", 2009,
  "MA", "Disc_RGGI_ISONE",    2006,
  "MD", "Disc_RGGI_PJM",      2009,
  "ME", "Disc_RGGI_ISONE",    2009,
  "NJ", "Disc_RGGI_PJM",      2009,
  "RI", "Disc_RGGI_ISONE",    2009,
  "VA", "Disc_RGGI_PJM",      2021,
  "VT", "Disc_RGGI_ISONE_VT", 2009,
  "CA", "Disc_West_BCA",      2013,
  "WA", "Disc_West_BCA",      2023,
  "HI", "Disc_HI_Cap",        2020
)

state_prepost <- bind_rows(lapply(seq_len(nrow(cap_state_meta)), function(i) {
  st <- cap_state_meta$abb[i]
  t0 <- cap_state_meta$t0[i]
  sub <- df50 %>% filter(abb == st, year <= 2025)
  pre <- sub %>% filter(year >= t0 - 4, year <= t0 - 1)
  post_early <- sub %>% filter(year >= t0, year <= min(2025, t0 + 7))
  post_all   <- sub %>% filter(year >= t0, year <= 2025)
  # Also pre-Indian-Point for NY (2009-2019) vs post (2020-2025)
  tibble(
    abb = st, group = cap_state_meta$group[i], t0 = t0,
    gts_pre = mean(pre$gen_to_sales, na.rm = TRUE),
    gts_post8 = mean(post_early$gen_to_sales, na.rm = TRUE),
    d_ln_gts_8yr = mean(post_early$ln_gen_to_sales, na.rm = TRUE) - mean(pre$ln_gen_to_sales, na.rm = TRUE),
    d_ln_gts_all = mean(post_all$ln_gen_to_sales, na.rm = TRUE) - mean(pre$ln_gen_to_sales, na.rm = TRUE),
    d_elisb_8yr  = mean(post_early$elisb_net_import_share, na.rm = TRUE) - mean(pre$elisb_net_import_share, na.rm = TRUE),
    d_dom_imp_8yr = mean(post_early$elisb_dom_only_share, na.rm = TRUE) - mean(pre$elisb_dom_only_share, na.rm = TRUE),
    d_ln_co2_8yr = mean(post_early$ln_co2_elec_pc, na.rm = TRUE) - mean(pre$ln_co2_elec_pc, na.rm = TRUE),
    d_ln_sal_8yr = mean(post_early$ln_sales_pc, na.rm = TRUE) - mean(pre$ln_sales_pc, na.rm = TRUE),
    d_ln_ci_8yr  = mean(post_early$ln_co2_per_mwh, na.rm = TRUE) - mean(pre$ln_co2_per_mwh, na.rm = TRUE),
    d_fossil_gts_8yr = mean(post_early$fossil_to_sales, na.rm = TRUE) - mean(pre$fossil_to_sales, na.rm = TRUE),
    d_gas_gts_8yr    = mean(post_early$gas_to_sales, na.rm = TRUE) - mean(pre$gas_to_sales, na.rm = TRUE),
    d_coal_gts_8yr   = mean(post_early$coal_to_sales, na.rm = TRUE) - mean(pre$coal_to_sales, na.rm = TRUE),
    d_nuc_gts_8yr    = mean(post_early$nuc_to_sales, na.rm = TRUE) - mean(pre$nuc_to_sales, na.rm = TRUE),
    d_ln_p_8yr       = mean(post_early$ln_p_elec_all, na.rm = TRUE) - mean(pre$ln_p_elec_all, na.rm = TRUE)
  )
}))
# Add non-capped benchmark for 2005-2008 vs 2009-2016 in Holdout 11 and Discovery 25
for (bm in list(
  list(lbl = "BENCH_Holdout11_NonCap", d = df50 %>% filter(split == "holdout", !(abb %in% c("CT","DE","NH","NY")))),
  list(lbl = "BENCH_Disc25_NonCap",    d = df50 %>% filter(split == "discovery", !(abb %in% cap_state_meta$abb)))
)) {
  pre <- bm$d %>% filter(year %in% 2005:2008)
  post_early <- bm$d %>% filter(year %in% 2009:2016)
  post_all <- bm$d %>% filter(year %in% 2009:2025)
  state_prepost <- bind_rows(state_prepost, tibble(
    abb = bm$lbl, group = "Benchmark", t0 = 2009,
    gts_pre = mean(pre$gen_to_sales, na.rm = TRUE),
    gts_post8 = mean(post_early$gen_to_sales, na.rm = TRUE),
    d_ln_gts_8yr = mean(post_early$ln_gen_to_sales, na.rm = TRUE) - mean(pre$ln_gen_to_sales, na.rm = TRUE),
    d_ln_gts_all = mean(post_all$ln_gen_to_sales, na.rm = TRUE) - mean(pre$ln_gen_to_sales, na.rm = TRUE),
    d_elisb_8yr  = mean(post_early$elisb_net_import_share, na.rm = TRUE) - mean(pre$elisb_net_import_share, na.rm = TRUE),
    d_dom_imp_8yr = mean(post_early$elisb_dom_only_share, na.rm = TRUE) - mean(pre$elisb_dom_only_share, na.rm = TRUE),
    d_ln_co2_8yr = mean(post_early$ln_co2_elec_pc, na.rm = TRUE) - mean(pre$ln_co2_elec_pc, na.rm = TRUE),
    d_ln_sal_8yr = mean(post_early$ln_sales_pc, na.rm = TRUE) - mean(pre$ln_sales_pc, na.rm = TRUE),
    d_ln_ci_8yr  = mean(post_early$ln_co2_per_mwh, na.rm = TRUE) - mean(pre$ln_co2_per_mwh, na.rm = TRUE),
    d_fossil_gts_8yr = mean(post_early$fossil_to_sales, na.rm = TRUE) - mean(pre$fossil_to_sales, na.rm = TRUE),
    d_gas_gts_8yr    = mean(post_early$gas_to_sales, na.rm = TRUE) - mean(pre$gas_to_sales, na.rm = TRUE),
    d_coal_gts_8yr   = mean(post_early$coal_to_sales, na.rm = TRUE) - mean(pre$coal_to_sales, na.rm = TRUE),
    d_nuc_gts_8yr    = mean(post_early$nuc_to_sales, na.rm = TRUE) - mean(pre$nuc_to_sales, na.rm = TRUE),
    d_ln_p_8yr       = mean(post_early$ln_p_elec_all, na.rm = TRUE) - mean(pre$ln_p_elec_all, na.rm = TRUE)
  ))
}
write_csv(state_prepost, file.path(out_dir, "kill_t4_arm1_state_prepost_all_caps.csv"))
print(
  state_prepost %>%
    mutate(across(where(is.numeric) & !matches("t0"), ~round(.x, 3))) %>%
    select(abb, group, t0, gts_pre, gts_post8, d_ln_gts_8yr, d_ln_gts_all, d_elisb_8yr, d_ln_co2_8yr, d_fossil_gts_8yr, d_nuc_gts_8yr, d_ln_p_8yr),
  n = 25, width = 195
)

# Check NY pre-Indian Point (2005-08 vs 2009-19) vs post-Indian Point (2020-25)!
cat("\n--- NY Indian Point Nuclear Closure Check ---\n")
ny_ip <- df50 %>% filter(abb == "NY") %>%
  mutate(era = case_when(
    year %in% 2005:2008 ~ "1_PreRGGI_05_08",
    year %in% 2009:2019 ~ "2_RGGI_PreIP_09_19",
    year %in% 2020:2025 ~ "3_RGGI_PostIP_20_25",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(era)) %>%
  group_by(era) %>%
  summarise(
    gts = mean(gen_to_sales, na.rm = TRUE),
    ln_gts = mean(ln_gen_to_sales, na.rm = TRUE),
    elisb = mean(elisb_net_import_share, na.rm = TRUE),
    elnib = mean(elnib_net_import_share, na.rm = TRUE),
    dom_imp = mean(elisb_dom_only_share, na.rm = TRUE),
    fossil_gts = mean(fossil_to_sales, na.rm = TRUE),
    coal_gts = mean(coal_to_sales, na.rm = TRUE),
    gas_gts = mean(gas_to_sales, na.rm = TRUE),
    nuc_gts = mean(nuc_to_sales, na.rm = TRUE),
    ln_co2 = mean(ln_co2_elec_pc, na.rm = TRUE),
    ln_ci = mean(ln_co2_per_mwh, na.rm = TRUE),
    .groups = "drop"
  )
print(ny_ip %>% mutate(across(where(is.numeric), ~round(.x, 3))), width = 180)

# ==============================================================================
# HELPER FUNCTIONS: EXACT SUNAB PRE-TREND WALD & CLEAN LP-DiD
# ==============================================================================
exact_sunab_pretest <- function(m, data_used, gcol, min_k = -5, max_k = -2) {
  ct <- coeftable(summary(m))
  pre_names <- intersect(paste0("year::", min_k:max_k), rownames(ct))
  if (length(pre_names) < 2) return(list(pre_F = NA_real_, pre_p = NA_real_, min_indiv_p = NA_real_, pre_betas = ""))

  min_indiv_p <- min(ct[pre_names, "Pr(>|t|)"], na.rm = TRUE)
  pre_b_str <- paste(sprintf("%s:%+.3f(p=%.2f)", sub("year::", "t", pre_names),
                             ct[pre_names, "Estimate"], ct[pre_names, "Pr(>|t|)"]), collapse = " ")

  b_raw <- coef(m)
  V_raw <- vcov(m)
  cn <- intersect(names(b_raw)[!is.na(b_raw)], rownames(V_raw))
  b_raw <- b_raw[cn]
  V_raw <- V_raw[cn, cn, drop = FALSE]

  d_tr <- data_used %>% filter(.data[[gcol]] < 10000) %>% mutate(rel_t = year - .data[[gcol]])
  W <- matrix(0, nrow = length(pre_names), ncol = length(b_raw))
  rownames(W) <- pre_names
  colnames(W) <- cn
  for (i in seq_along(pre_names)) {
    k <- as.integer(sub("year::", "", pre_names[i]))
    pat <- paste0("^year::", k, ":cohort::")
    cols_k <- grep(pat, cn, value = TRUE)
    if (length(cols_k) == 0) next
    cohs <- as.integer(sub(".*cohort::", "", cols_k))
    cnts <- sapply(cohs, function(g) sum(d_tr[[gcol]] == g & d_tr$rel_t == k))
    if (sum(cnts) == 0) next
    W[i, cols_k] <- cnts / sum(cnts)
  }
  b_agg <- as.numeric(W %*% b_raw)
  V_agg <- W %*% V_raw %*% t(W)
  stat <- tryCatch(as.numeric(t(b_agg) %*% solve(V_agg) %*% b_agg) / length(pre_names), error = function(e) NA_real_)
  G <- n_distinct(data_used$abb)
  p_agg <- ifelse(!is.na(stat), pf(stat, df1 = length(pre_names), df2 = max(1, G - 1), lower.tail = FALSE), NA_real_)
  list(pre_F = stat, pre_p = p_agg, min_indiv_p = min_indiv_p, pre_betas = pre_b_str)
}

run_lpdid <- function(data, treat_var, y_var, horizons = c(-4, -3, -2, 0, 2, 4, 6, 8), ctrl_var = NULL) {
  d <- data %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(
      D = as.integer(.data[[treat_var]] > 0),
      D_lag1 = dplyr::lag(D, 1),
      onset = as.integer(D == 1 & D_lag1 == 0),
      ever_D_up_to_t = cummax(replace_na(D, 0)),
      y_lag1 = dplyr::lag(.data[[y_var]], 1),
      c_lag1 = if (!is.null(ctrl_var)) dplyr::lag(.data[[ctrl_var]], 1) else 0
    ) %>%
    ungroup()

  out <- list()
  for (h in horizons) {
    if (h == -1) {
      out[[length(out) + 1]] <- tibble(h = -1L, beta = 0, se = 0, pval = NA_real_, n_obs = NA_integer_, n_tr = NA_integer_)
      next
    }
    dh <- d %>%
      group_by(abb) %>%
      mutate(
        y_lead = if (h >= 0) dplyr::lead(.data[[y_var]], h) else dplyr::lag(.data[[y_var]], -h),
        dy = y_lead - y_lag1,
        dc = if (!is.null(ctrl_var)) {
          (if (h >= 0) dplyr::lead(.data[[ctrl_var]], h) else dplyr::lag(.data[[ctrl_var]], -h)) - c_lag1
        } else 0,
        D_lead_max = if (h >= 0) sapply(seq_along(D), function(i) max(D[i:min(length(D), i + h)], na.rm = TRUE)) else D,
        D_stay = if (h >= 0) sapply(seq_along(D), function(i) min(D[i:min(length(D), i + h)], na.rm = TRUE)) else 1L
      ) %>%
      ungroup() %>%
      filter(!is.na(dy), !is.na(onset), (onset == 1 & D_stay == 1) | (ever_D_up_to_t == 0 & D_lead_max == 0))

    n_tr <- sum(dh$onset == 1)
    if (n_tr < 2 || nrow(dh) < 20) next
    fml <- if (!is.null(ctrl_var)) dy ~ onset + dc | year else dy ~ onset | year
    m <- tryCatch(feols(fml, data = dh, cluster = ~abb), error = function(e) NULL)
    if (is.null(m)) next
    ct <- coeftable(m)
    out[[length(out) + 1]] <- tibble(h = as.integer(h), beta = ct["onset", 1], se = ct["onset", 2], pval = ct["onset", 4], n_obs = nobs(m), n_tr = n_tr)
  }
  bind_rows(out)
}

# ==============================================================================
# PART 2: TWFE + SUNAB + CLEAN LP-DiD KAYA-TRADE DECOMPOSITION ACROSS ALL SAMPLES
#   Samples: Disc34 (noVT), Holdout15, Full49 (noVT), Full50, Full51 (incl. DC)
# ==============================================================================
cat("\n=== PART 2A: TWFE KAYA-TRADE DECOMPOSITION ACROSS DISCOVERY 34, HOLDOUT 15, FULL 49, FULL 50, FULL 51 ===\n")
samples_list <- list(
  Disc34_noVT = df_all %>% filter(split == "discovery", abb != "VT", year >= 2000, year <= 2025),
  Holdout15   = df_all %>% filter(split == "holdout", year >= 2000, year <= 2025),
  Full49_noVT = df_all %>% filter(split != "dc_special", abb != "VT", year >= 2000, year <= 2025),
  Full50      = df_all %>% filter(split != "dc_special", year >= 2000, year <= 2025),
  Full51_DC   = df_all %>% filter(year >= 2000, year <= 2025)
)

kt_outcomes <- c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh",
                 "elisb_net_import_share", "elnib_net_import_share", "elisb_dom_only_share",
                 "fossil_to_sales", "gas_to_sales", "coal_to_sales", "nuc_to_sales", "ren_to_sales",
                 "ln_p_elec_all", "ln_ind_elec_pc", "ln_res_elec_pc")

twfe_rows <- list()
for (sname in names(samples_list)) {
  ds <- samples_list[[sname]]
  # 1) All Cap (t=0 & l1)
  # 2) Pure RGGI vs West-BCA vs HI joint model (l1 & t=0) — note Holdout15 only has RGGI!
  # 3) RGGI Sub-Architecture: PJM-RGGI vs ISO-NE-RGGI vs NYISO vs West-BCA (l1 & t=0)
  # 4) RPS Effective (10pp, l1)
  for (y in kt_outcomes) {
    d2 <- ds %>% filter(!is.na(.data[[y]]))
    # Spec A: p_cap_all_l1
    mA <- feols(as.formula(paste0(y, " ~ p_cap_all_l1 | abb + year")), data = d2, cluster = ~abb)
    ctA <- coeftable(mA)
    twfe_rows[[length(twfe_rows)+1]] <- tibble(sample=sname, spec="Cap_All_l1", term="p_cap_all_l1", outcome=y,
                                               beta=ctA[1,1], se=ctA[1,2], pval=ctA[1,4], n=nobs(mA))
    # Spec B: p_cap_rggi_l1 (+ west + hi if present)
    rhs_B <- c("p_cap_rggi_l1")
    if (sum(d2$p_cap_west_l1, na.rm=TRUE) > 0) rhs_B <- c(rhs_B, "p_cap_west_l1")
    if (sum(d2$p_cap_hi_l1, na.rm=TRUE) > 0)   rhs_B <- c(rhs_B, "p_cap_hi_l1")
    mB <- feols(as.formula(paste0(y, " ~ ", paste(rhs_B, collapse=" + "), " | abb + year")), data = d2, cluster = ~abb)
    ctB <- coeftable(mB)
    for (tm in rownames(ctB)) {
      twfe_rows[[length(twfe_rows)+1]] <- tibble(sample=sname, spec="Arch_RGGI_West_l1", term=tm, outcome=y,
                                                 beta=ctB[tm,1], se=ctB[tm,2], pval=ctB[tm,4], n=nobs(mB))
    }
    # Spec C: Contemporaneous t=0 Architecture (RGGI vs West)
    rhs_C <- c("p_cap_rggi")
    if (sum(d2$p_cap_west, na.rm=TRUE) > 0) rhs_C <- c(rhs_C, "p_cap_west")
    if (sum(d2$p_cap_hi, na.rm=TRUE) > 0)   rhs_C <- c(rhs_C, "p_cap_hi")
    mC <- feols(as.formula(paste0(y, " ~ ", paste(rhs_C, collapse=" + "), " | abb + year")), data = d2, cluster = ~abb)
    ctC <- coeftable(mC)
    for (tm in rownames(ctC)) {
      twfe_rows[[length(twfe_rows)+1]] <- tibble(sample=sname, spec="Arch_RGGI_West_t0", term=tm, outcome=y,
                                                 beta=ctC[tm,1], se=ctC[tm,2], pval=ctC[tm,4], n=nobs(mC))
    }
    # Spec D: Sub-pool RGGI (PJM vs ISO-NE vs NYISO vs West) at l1
    rhs_D <- character()
    for (v in c("p_cap_pjm_l1", "p_cap_isone_l1", "p_cap_nyiso_l1", "p_cap_west_l1", "p_cap_hi_l1")) {
      if (sum(d2[[v]], na.rm=TRUE) > 0) rhs_D <- c(rhs_D, v)
    }
    mD <- feols(as.formula(paste0(y, " ~ ", paste(rhs_D, collapse=" + "), " | abb + year")), data = d2, cluster = ~abb)
    ctD <- coeftable(mD)
    for (tm in rownames(ctD)) {
      twfe_rows[[length(twfe_rows)+1]] <- tibble(sample=sname, spec="SubPool_RGGI_l1", term=tm, outcome=y,
                                                 beta=ctD[tm,1], se=ctD[tm,2], pval=ctD[tm,4], n=nobs(mD))
    }
    # Spec E: LBNL Effective RPS (10pp, l1)
    d2_rps <- d2 %>% filter(!is.na(p_rps_lbnl_10pp_l1))
    mE <- feols(as.formula(paste0(y, " ~ p_rps_lbnl_10pp_l1 | abb + year")), data = d2_rps, cluster = ~abb)
    ctE <- coeftable(mE)
    twfe_rows[[length(twfe_rows)+1]] <- tibble(sample=sname, spec="RPS_LBNL_10pp_l1", term="p_rps_lbnl_10pp_l1", outcome=y,
                                               beta=ctE[1,1], se=ctE[1,2], pval=ctE[1,4], n=nobs(mE))
  }
}
twfe_df <- bind_rows(twfe_rows)
write_csv(twfe_df, file.path(out_dir, "kill_t4_arm1_kaya_twfe_all_samples.csv"))

fmt_b <- function(b, se, p) sprintf("%+.3f (%.3f)%s", b, se, ifelse(p<0.01,"***",ifelse(p<0.05,"**",ifelse(p<0.1,"*",""))))

cat("\n--- SUMMARY: RGGI PRODUCTION CAPS (t-1) ACROSS SAMPLES ---\n")
print(
  twfe_df %>%
    filter(spec == "Arch_RGGI_West_l1", term == "p_cap_rggi_l1",
           outcome %in% c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh",
                          "elisb_net_import_share", "elisb_dom_only_share", "gas_to_sales", "coal_to_sales", "nuc_to_sales", "ln_p_elec_all")) %>%
    mutate(cell = fmt_b(beta, se, pval)) %>%
    select(outcome, sample, cell) %>%
    pivot_wider(names_from = sample, values_from = cell),
  n = 15, width = 200
)

cat("\n--- SUMMARY: SUB-POOL RGGI (PJM vs ISO-NE vs NYISO vs WEST-BCA) ON FULL 49 (noVT) & FULL 50 ---\n")
print(
  twfe_df %>%
    filter(sample %in% c("Full49_noVT", "Full50"), spec == "SubPool_RGGI_l1",
           outcome %in% c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh",
                          "elisb_net_import_share", "gas_to_sales", "coal_to_sales", "nuc_to_sales", "ln_p_elec_all")) %>%
    mutate(cell = fmt_b(beta, se, pval)) %>%
    select(sample, outcome, term, cell) %>%
    pivot_wider(names_from = term, values_from = cell),
  n = 25, width = 200
)

cat("\n--- SUMMARY: LBNL EFFECTIVE RPS (10pp, t-1) ACROSS SAMPLES ---\n")
print(
  twfe_df %>%
    filter(spec == "RPS_LBNL_10pp_l1",
           outcome %in% c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh",
                          "elisb_net_import_share", "gas_to_sales", "coal_to_sales", "ln_p_elec_all")) %>%
    mutate(cell = fmt_b(beta, se, pval)) %>%
    select(outcome, sample, cell) %>%
    pivot_wider(names_from = sample, values_from = cell),
  n = 15, width = 200
)

# ==============================================================================
# PART 2B: SUNAB EVENT STUDIES WITH EXACT PRE-TREND WALD TESTS (1998-2025)
# ==============================================================================
cat("\n=== PART 2B: SUNAB EVENT STUDIES (RGGI-ONLY, ALL-CAP, WEST-BCA, RPS) ACROSS SAMPLES ===\n")
es_samples <- list(
  Disc34_noVT = df_all %>% filter(split == "discovery", abb != "VT", year >= 1998, year <= 2025),
  Holdout15   = df_all %>% filter(split == "holdout", year >= 1998, year <= 2025),
  Full49_noVT = df_all %>% filter(split != "dc_special", abb != "VT", year >= 1998, year <= 2025),
  Full50      = df_all %>% filter(split != "dc_special", year >= 1998, year <= 2025)
)

sunab_rows <- list()
for (sname in names(es_samples)) {
  ds <- es_samples[[sname]]
  cohs <- ds %>%
    group_by(abb) %>%
    summarise(
      g_cap_all  = ifelse(any(p_cap_all > 0, na.rm=TRUE), min(year[p_cap_all > 0], na.rm=TRUE), 10000),
      g_cap_rggi = ifelse(any(p_cap_rggi > 0, na.rm=TRUE), min(year[p_cap_rggi > 0], na.rm=TRUE), 10000),
      g_cap_west = ifelse(any(p_cap_west > 0, na.rm=TRUE), min(year[p_cap_west > 0], na.rm=TRUE), 10000),
      g_cap_en   = ifelse(any(p_cap_enact > 0, na.rm=TRUE), min(year[p_cap_enact > 0], na.rm=TRUE), 10000),
      g_rggi_09  = ifelse(any(p_cap_rggi2009 > 0, na.rm=TRUE), min(year[p_cap_rggi2009 > 0], na.rm=TRUE), 10000),
      g_rps_any  = ifelse(any(x_rps_binding_audited > 0, na.rm=TRUE), min(year[x_rps_binding_audited > 0], na.rm=TRUE), 10000),
      .groups = "drop"
    )
  ds_e <- ds %>% left_join(cohs, by = "abb")

  # For pure RGGI sunab, exclude CA/WA/HI so controls are purely never-capped!
  # For West-BCA sunab, exclude RGGI/HI so controls are purely never-capped!
  shock_defs <- list(
    list(name = "All_Cap",      g = "g_cap_all",  d = ds_e),
    list(name = "RGGI_Only",    g = "g_cap_rggi", d = ds_e %>% filter(!(abb %in% c("CA", "WA", "HI")))),
    list(name = "RGGI_2009Only",g = "g_rggi_09",  d = ds_e %>% filter(!(abb %in% c("CA", "WA", "HI")))),
    list(name = "Cap_Enact",    g = "g_cap_en",   d = ds_e),
    list(name = "RPS_Any",      g = "g_rps_any",  d = ds_e %>% filter(g_rps_any > 1998))
  )
  if (sname %in% c("Disc34_noVT", "Full49_noVT", "Full50")) {
    shock_defs[[length(shock_defs)+1]] <- list(name = "West_BCA_Only", g = "g_cap_west",
                                               d = ds_e %>% filter(!rggi_states_all, abb != "HI"))
  }

  for (sd_i in shock_defs) {
    for (y in c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh",
                "elisb_net_import_share", "elisb_dom_only_share", "gas_to_sales", "coal_to_sales", "nuc_to_sales", "ln_p_elec_all")) {
      d2 <- sd_i$d %>% filter(!is.na(.data[[y]]))
      n_tr_st <- n_distinct(d2$abb[d2[[sd_i$g]] < 10000])
      if (n_tr_st < 2) next
      m <- tryCatch(feols(as.formula(paste0(y, " ~ sunab(", sd_i$g, ", year, ref.p = -1) | abb + year")),
                          data = d2, cluster = ~abb), error = function(e) NULL)
      if (is.null(m)) next
      s_att <- summary(m, agg = "att")$coeftable
      pt <- exact_sunab_pretest(m, d2, sd_i$g, -5, -2)
      sunab_rows[[length(sunab_rows)+1]] <- tibble(
        sample = sname, shock = sd_i$name, outcome = y, n_tr_states = n_tr_st,
        att = s_att[1,1], se = s_att[1,2], pval = s_att[1,4],
        pre_F = pt$pre_F, pre_p = pt$pre_p, min_indiv_p = pt$min_indiv_p,
        pre_betas = pt$pre_betas, n = nobs(m)
      )
    }
  }
}
sunab_df <- bind_rows(sunab_rows)
write_csv(sunab_df, file.path(out_dir, "kill_t4_arm1_sunab_all_samples.csv"))

cat("\n--- SUNAB RGGI_Only ATT + PRE-TREND WALD p ACROSS ALL 4 SAMPLES ---\n")
print(
  sunab_df %>%
    filter(shock == "RGGI_Only") %>%
    mutate(cell = sprintf("%+.3f (%.3f)%s [pre p=%.2f]", att, se,
                          ifelse(pval<0.01,"***",ifelse(pval<0.05,"**",ifelse(pval<0.1,"*",""))), pre_p)) %>%
    select(outcome, sample, cell) %>%
    pivot_wider(names_from = sample, values_from = cell),
  n = 15, width = 220
)

cat("\n--- SUNAB West_BCA_Only vs RGGI_Only vs RPS_Any ON FULL 49 (noVT) ---\n")
print(
  sunab_df %>%
    filter(sample == "Full49_noVT", shock %in% c("RGGI_Only", "RGGI_2009Only", "West_BCA_Only", "RPS_Any")) %>%
    mutate(cell = sprintf("%+.3f (%.3f)%s [pre p=%.2f]", att, se,
                          ifelse(pval<0.01,"***",ifelse(pval<0.05,"**",ifelse(pval<0.1,"*",""))), pre_p)) %>%
    select(outcome, shock, cell) %>%
    pivot_wider(names_from = shock, values_from = cell),
  n = 15, width = 220
)

# ==============================================================================
# PART 2C: CLEAN LP-DiD ACROSS ALL SAMPLES (UNCONTROLLED + CONTROLLING FOR NUC_TO_SALES)
# ==============================================================================
cat("\n=== PART 2C: CLEAN LP-DiD (RGGI_Only, All_Cap, West_BCA) ACROSS SAMPLES ===\n")
lpdid_rows <- list()
for (sname in names(es_samples)) {
  ds <- es_samples[[sname]]
  lp_defs <- list(
    list(name = "RGGI_Only", d = ds %>% filter(!(abb %in% c("CA","WA","HI"))), tvar = "p_cap_rggi", ctrl = NULL),
    list(name = "RGGI_CtrlNuc", d = ds %>% filter(!(abb %in% c("CA","WA","HI"))), tvar = "p_cap_rggi", ctrl = "nuc_to_sales"),
    list(name = "All_Cap",   d = ds, tvar = "p_cap_all", ctrl = NULL)
  )
  if (sname %in% c("Disc34_noVT", "Full49_noVT", "Full50")) {
    lp_defs[[length(lp_defs)+1]] <- list(name = "West_BCA", d = ds %>% filter(!rggi_states_all, abb != "HI"), tvar = "p_cap_west", ctrl = NULL)
  }
  for (ld in lp_defs) {
    for (y in c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh",
                "elisb_net_import_share", "elisb_dom_only_share", "fossil_to_sales", "gas_to_sales", "coal_to_sales", "nuc_to_sales", "ln_p_elec_all")) {
      if (!is.null(ld$ctrl) && y == ld$ctrl) next
      r <- run_lpdid(ld$d, ld$tvar, y, horizons = c(-4, -3, -2, 0, 2, 4, 6, 8), ctrl_var = ld$ctrl)
      if (nrow(r) > 0) {
        r$sample <- sname; r$spec <- ld$name; r$outcome <- y
        lpdid_rows[[length(lpdid_rows)+1]] <- r
      }
    }
  }
}
lpdid_df <- bind_rows(lpdid_rows)
write_csv(lpdid_df, file.path(out_dir, "kill_t4_arm1_lpdid_all_samples.csv"))

cat("\n--- CLEAN LP-DiD RGGI_Only (h = -4, -2, 0, 2, 4, 6, 8) ON HOLDOUT 15 vs FULL 49 (noVT) ---\n")
for (sm in c("Disc34_noVT", "Holdout15", "Full49_noVT", "Full50")) {
  cat(sprintf("\n[%s — RGGI_Only LP-DiD]\n", sm))
  print(
    lpdid_df %>%
      filter(sample == sm, spec == "RGGI_Only", h %in% c(-4, -2, 0, 2, 4, 6, 8)) %>%
      mutate(cell = sprintf("%+.3f%s", beta, ifelse(!is.na(pval)&pval<0.01,"***",ifelse(!is.na(pval)&pval<0.05,"**",ifelse(!is.na(pval)&pval<0.1,"*",""))))) %>%
      select(outcome, h, cell) %>%
      pivot_wider(names_from = h, values_from = cell, names_prefix = "h"),
    n = 15, width = 180
  )
}

cat("\n--- CLEAN LP-DiD RGGI_CtrlNuc (controlling for nuc_to_sales!) ON HOLDOUT 15 & FULL 49 ---\n")
print(
  lpdid_df %>%
    filter(sample %in% c("Holdout15", "Full49_noVT"), spec == "RGGI_CtrlNuc", h %in% c(-2, 0, 2, 4, 6, 8),
           outcome %in% c("ln_co2_elec_pc", "ln_gen_to_sales", "elisb_net_import_share", "ln_co2_per_mwh", "ln_p_elec_all")) %>%
    mutate(cell = sprintf("%+.3f%s", beta, ifelse(!is.na(pval)&pval<0.01,"***",ifelse(!is.na(pval)&pval<0.05,"**",ifelse(!is.na(pval)&pval<0.1,"*",""))))) %>%
    select(sample, outcome, h, cell) %>%
    pivot_wider(names_from = h, values_from = cell, names_prefix = "h"),
  n = 15, width = 180
)

# ==============================================================================
# PART 3: ALTERNATIVE CAP CODINGS (open_judgment_calls.csv) ON FULL 49, FULL 50, HOLDOUT 15
# ==============================================================================
cat("\n=== PART 3: ALTERNATIVE CAP CODINGS STRESS TEST (TWFE l1 & t0, Full49 & Full50 & Holdout15) ===\n")
coding_specs <- list(
  list(tag = "1_Baseline_Audited_AllCap",  v = "p_cap_all_l1"),
  list(tag = "2_Enactment_AllCap",         v = "p_cap_enact_l1"),
  list(tag = "3_WA2017_eq_1_AllCap",       v = "p_cap_wa2017_1_l1"),
  list(tag = "4_Drop_HI2020_AllCap",       v = "p_cap_no_hi_l1"),
  list(tag = "5_AllCap_RGGI2009Only",      v = "p_cap_all_rggi2009_l1"),
  list(tag = "6_RGGI_Audited_MA06_NH07",   v = "p_cap_rggi_l1"),
  list(tag = "7_RGGI_2009Only_All11",      v = "p_cap_rggi2009_l1")
)
alt_rows <- list()
for (sm in c("Holdout15", "Full49_noVT", "Full50")) {
  ds <- samples_list[[sm]]
  for (cs in coding_specs) {
    # For pure RGGI specs (6, 7), drop West & HI so control group is clean never-capped
    dsub <- if (grepl("^6_|^7_", cs$tag)) ds %>% filter(!(abb %in% c("CA", "WA", "HI"))) else ds
    for (y in c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh", "elisb_net_import_share", "ln_p_elec_all")) {
      d2 <- dsub %>% filter(!is.na(.data[[y]]))
      m <- feols(as.formula(paste0(y, " ~ ", cs$v, " | abb + year")), data = d2, cluster = ~abb)
      ct <- coeftable(m)
      alt_rows[[length(alt_rows)+1]] <- tibble(sample = sm, coding = cs$tag, outcome = y,
                                               beta = ct[1,1], se = ct[1,2], pval = ct[1,4], n = nobs(m))
    }
  }
}
alt_df <- bind_rows(alt_rows)
write_csv(alt_df, file.path(out_dir, "kill_t4_arm1_alt_codings.csv"))
print(
  alt_df %>%
    filter(sample == "Full49_noVT") %>%
    mutate(cell = fmt_b(beta, se, pval)) %>%
    select(coding, outcome, cell) %>%
    pivot_wider(names_from = outcome, values_from = cell),
  n = 15, width = 200
)

# ==============================================================================
# PART 4: BRUTAL FRAGILITY SUITE ON FULL 50 & FULL 49 (noVT)
#   - 50-state LOSO (every single state, highlighting all 11 RGGI + CA/WA/HI!)
#   - 4-Region LORO
#   - 1,000-Permutation RI (Holdout 15, Full 49, Full 50)
#   - Placebo 5-yr pre-shift test (1998-2008 pre-RGGI data)
#   - sensemakr (RV_q, RV_qa)
# ==============================================================================
cat("\n=== PART 4A: 50-STATE LOSO ON RGGI OUTSOURCING (TWFE l1 & LP-DiD h=6, Full 50 & Full 49) ===\n")
d_rggi_50 <- df50 %>% filter(year >= 2000, year <= 2025, !(abb %in% c("CA","WA","HI")))
d_rggi_49 <- d_rggi_50 %>% filter(abb != "VT")
d_rggi_49_lp <- df50 %>% filter(year >= 1998, year <= 2025, abb != "VT", !(abb %in% c("CA","WA","HI")))

all_st_rggi_pool <- sort(unique(d_rggi_50$abb))
loso_rows <- list()
for (st in c("NONE", all_st_rggi_pool)) {
  # TWFE on Full50 (no CA/WA/HI) and Full49 (no VT/CA/WA/HI)
  d50_s <- if (st == "NONE") d_rggi_50 else d_rggi_50 %>% filter(abb != st)
  d49_s <- if (st == "NONE") d_rggi_49 else d_rggi_49 %>% filter(abb != st)

  fit_pair <- function(dat, y) {
    m <- feols(as.formula(paste0(y, " ~ p_cap_rggi_l1 | abb + year")), data = dat %>% filter(!is.na(.data[[y]])), cluster = ~abb)
    coeftable(m)[1, c(1, 2, 4)]
  }
  b50_gts <- fit_pair(d50_s, "ln_gen_to_sales")
  b50_eli <- fit_pair(d50_s, "elisb_net_import_share")
  b50_co2 <- fit_pair(d50_s, "ln_co2_elec_pc")
  b49_gts <- fit_pair(d49_s, "ln_gen_to_sales")
  b49_eli <- fit_pair(d49_s, "elisb_net_import_share")
  b49_co2 <- fit_pair(d49_s, "ln_co2_elec_pc")

  # LP-DiD h=6 on Full49 (noVT) for RGGI states & NONE
  lp_gts_b <- NA_real_; lp_gts_p <- NA_real_; lp_eli_b <- NA_real_; lp_eli_p <- NA_real_
  if (st == "NONE" || st %in% c("CT","DE","MA","MD","ME","NH","NJ","NY","RI","VA")) {
    dlp <- if (st == "NONE") d_rggi_49_lp else d_rggi_49_lp %>% filter(abb != st)
    r_g <- run_lpdid(dlp, "p_cap_rggi", "ln_gen_to_sales", horizons = 6)
    r_e <- run_lpdid(dlp, "p_cap_rggi", "elisb_net_import_share", horizons = 6)
    if (nrow(r_g) == 1) { lp_gts_b <- r_g$beta; lp_gts_p <- r_g$pval }
    if (nrow(r_e) == 1) { lp_eli_b <- r_e$beta; lp_eli_p <- r_e$pval }
  }

  loso_rows[[length(loso_rows)+1]] <- tibble(
    dropped = st,
    is_rggi = st %in% c("CT","DE","MA","MD","ME","NH","NJ","NY","RI","VA","VT"),
    twfe50_gts = b50_gts[1], twfe50_gts_p = b50_gts[3],
    twfe50_eli = b50_eli[1], twfe50_eli_p = b50_eli[3],
    twfe50_co2 = b50_co2[1], twfe50_co2_p = b50_co2[3],
    twfe49_gts = b49_gts[1], twfe49_gts_p = b49_gts[3],
    twfe49_eli = b49_eli[1], twfe49_eli_p = b49_eli[3],
    twfe49_co2 = b49_co2[1], twfe49_co2_p = b49_co2[3],
    lp49_h6_gts = lp_gts_b, lp49_h6_gts_p = lp_gts_p,
    lp49_h6_eli = lp_eli_b, lp49_h6_eli_p = lp_eli_p
  )
}
loso_df <- bind_rows(loso_rows)
write_csv(loso_df, file.path(out_dir, "kill_t4_arm1_loso_50.csv"))

cat("LOSO Summary across all 47 states (Full49 noVT RGGI_Only):\n")
cat(sprintf("  TWFE49 ln_gen_to_sales: min=%+.3f, max=%+.3f, max_p=%.4f (dropped max_p=%s)\n",
            min(loso_df$twfe49_gts), max(loso_df$twfe49_gts), max(loso_df$twfe49_gts_p),
            loso_df$dropped[which.max(loso_df$twfe49_gts_p)]))
cat(sprintf("  TWFE49 elisb_import_sh: min=%+.3f, max=%+.3f, max_p=%.4f (dropped max_p=%s)\n",
            min(loso_df$twfe49_eli), max(loso_df$twfe49_eli), max(loso_df$twfe49_eli_p),
            loso_df$dropped[which.max(loso_df$twfe49_eli_p)]))
cat(sprintf("  TWFE50 ln_gen_to_sales: min=%+.3f, max=%+.3f, max_p=%.4f (dropped max_p=%s)\n",
            min(loso_df$twfe50_gts), max(loso_df$twfe50_gts), max(loso_df$twfe50_gts_p),
            loso_df$dropped[which.max(loso_df$twfe50_gts_p)]))
cat("\nLOSO dropping each RGGI state individually:\n")
print(
  loso_df %>%
    filter(dropped == "NONE" | is_rggi) %>%
    mutate(across(where(is.numeric), ~round(.x, 4))) %>%
    select(dropped, twfe50_gts, twfe50_gts_p, twfe49_gts, twfe49_gts_p, twfe49_eli, twfe49_eli_p, lp49_h6_gts, lp49_h6_gts_p, lp49_h6_eli, lp49_h6_eli_p),
  n = 15, width = 200
)

cat("\n=== PART 4B: 4-REGION LORO (LEAVE-ONE-CENSUS-REGION-OUT) ===\n")
loro_rows <- list()
for (reg in c("NONE", sort(unique(na.omit(df50$census_region))))) {
  dsub <- if (reg == "NONE") d_rggi_49 else d_rggi_49 %>% filter(census_region != reg)
  n_rggi_left <- n_distinct(dsub$abb[dsub$rggi_states_all])
  for (y in c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh", "elisb_net_import_share", "ln_p_elec_all")) {
    m <- feols(as.formula(paste0(y, " ~ p_cap_rggi_l1 | abb + year")), data = dsub %>% filter(!is.na(.data[[y]])), cluster = ~abb)
    ct <- coeftable(m)
    loro_rows[[length(loro_rows)+1]] <- tibble(dropped_region = reg, n_rggi_left = n_rggi_left, outcome = y,
                                               beta = ct[1,1], se = ct[1,2], pval = ct[1,4], n = nobs(m))
  }
}
loro_df <- bind_rows(loro_rows)
write_csv(loro_df, file.path(out_dir, "kill_t4_arm1_loro_4region.csv"))
print(
  loro_df %>%
    mutate(cell = fmt_b(beta, se, pval)) %>%
    select(dropped_region, n_rggi_left, outcome, cell) %>%
    pivot_wider(names_from = outcome, values_from = cell),
  n = 10, width = 200
)

cat("\n=== PART 4C: 1,000-PERMUTATION RANDOMIZATION INFERENCE (STATE-BLOCK PERMUTATION) ===\n")
run_ri_stateblock <- function(dat, tvar, yvar, B = 1000) {
  d <- dat %>% filter(!is.na(.data[[yvar]]), !is.na(.data[[tvar]])) %>%
    select(abb, year, y = all_of(yvar), tr = all_of(tvar))
  # Demean y within abb & year (FWL) for ultra-fast exact RI!
  m_obs <- feols(y ~ tr | abb + year, data = d, cluster = ~abb)
  b_obs <- unname(coef(m_obs)[1])
  t_obs <- unname(coeftable(m_obs)[1, 3])
  p_cl  <- unname(coeftable(m_obs)[1, 4])

  # Build wide matrices (states x years) for balanced/unbalanced permutation of whole state trajectories
  states <- sort(unique(d$abb))
  years  <- sort(unique(d$year))
  nS <- length(states); nT <- length(years)

  # Map (abb, year) -> matrix indices; demean y once!
  # Actually with balanced or near-balanced panel, fixest::demean on (y, tr_perm) is super fast!
  # Pre-extract state trajectories of tr
  tr_wide <- d %>% select(abb, year, tr) %>% pivot_wider(names_from = year, values_from = tr) %>% arrange(abb)
  tr_mat  <- as.matrix(tr_wide[, -1, drop = FALSE])
  rownames(tr_mat) <- tr_wide$abb
  y_wide  <- d %>% select(abb, year, y) %>% pivot_wider(names_from = year, values_from = y) %>% arrange(abb)
  y_mat   <- as.matrix(y_wide[, -1, drop = FALSE])

  # Double-demean y_mat (if balanced, exact FWL; check NAs)
  has_na <- any(is.na(y_mat)) || any(is.na(tr_mat))
  if (!has_na) {
    # Exact 2-way demeaning for balanced panel: X_dd = X - rowMeans - colMeans + grandMean
    dd <- function(M) {
      rm <- rowMeans(M); cm <- colMeans(M); gm <- mean(M)
      sweep(sweep(M, 1, rm, "-"), 2, cm, "-") + gm
    }
    y_dd <- dd(y_mat)
    tr_dd <- dd(tr_mat)
    # Check exact match with fixest
    b_chk <- sum(y_dd * tr_dd) / sum(tr_dd * tr_dd)
    stopifnot(abs(b_chk - b_obs) < 1e-8)

    # Permute rows of tr_mat (note: permuting rows of tr_dd is identical since colMeans unchanged!)
    b_perm <- numeric(B)
    for (b in seq_len(B)) {
      perm <- sample.int(nS)
      tp <- tr_dd[perm, , drop = FALSE]
      b_perm[b] <- sum(y_dd * tp) / sum(tp * tp)
    }
  } else {
    # Exact unbalanced FWL via fixest::demean
    idx_s <- match(d$abb, states)
    idx_t <- match(d$year, years)
    fe_df <- d[, c("abb", "year")]
    y_dd  <- fixest::demean(d$y, fe_df)
    b_perm <- numeric(B)
    for (b in seq_len(B)) {
      perm <- sample.int(nS)
      tr_p <- tr_mat[cbind(perm[idx_s], idx_t)]
      ok <- !is.na(tr_p)
      td <- fixest::demean(tr_p[ok], fe_df[ok, , drop = FALSE])
      b_perm[b] <- sum(y_dd[ok] * td) / sum(td * td)
    }
  }
  p_ri <- (1 + sum(abs(b_perm) >= abs(b_obs))) / (B + 1)
  tibble(b_obs = b_obs, t_obs = t_obs, p_cluster = p_cl, p_ri_2sided = p_ri,
         ri_sd = sd(b_perm), ri_p05 = quantile(b_perm, 0.05), ri_p95 = quantile(b_perm, 0.95), B = B)
}

ri_rows <- list()
for (sm in list(
  list(lbl = "Holdout15_RGGI", d = df50 %>% filter(split == "holdout", year >= 2000, year <= 2025)),
  list(lbl = "Full49_noVT_RGGI", d = d_rggi_49),
  list(lbl = "Full50_RGGI", d = d_rggi_50)
)) {
  for (y in c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh", "elisb_net_import_share", "gas_to_sales", "ln_p_elec_all")) {
    r <- run_ri_stateblock(sm$d, "p_cap_rggi_l1", y, B = 1000)
    r$sample <- sm$lbl; r$outcome <- y
    ri_rows[[length(ri_rows)+1]] <- r
  }
}
ri_df <- bind_rows(ri_rows)
write_csv(ri_df, file.path(out_dir, "kill_t4_arm1_ri_1000.csv"))
print(ri_df %>% mutate(across(where(is.numeric) & !matches("^B$"), ~round(.x, 4))) %>%
        select(sample, outcome, b_obs, p_cluster, p_ri_2sided, ri_sd), n = 25, width = 160)

cat("\n=== PART 4D: PRE-2009 PLACEBO TIMING TEST (SHIFT RGGI 5 YRS EARLIER ON 1998-2008 DATA) ===\n")
d_plac <- df50 %>%
  filter(year >= 1998, year <= 2008, !(abb %in% c("CA", "WA", "HI", "VT"))) %>%
  mutate(plac_rggi = as.integer(abb %in% c("CT","DE","MA","MD","ME","NH","NJ","NY","RI") & year >= 2004))
plac_rows <- list()
for (y in c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh", "elisb_net_import_share", "ln_p_elec_all")) {
  m <- feols(as.formula(paste0(y, " ~ plac_rggi | abb + year")), data = d_plac %>% filter(!is.na(.data[[y]])), cluster = ~abb)
  ct <- coeftable(m)
  plac_rows[[length(plac_rows)+1]] <- tibble(outcome = y, beta = ct[1,1], se = ct[1,2], pval = ct[1,4], n = nobs(m))
}
plac_df <- bind_rows(plac_rows)
write_csv(plac_df, file.path(out_dir, "kill_t4_arm1_placebo_pre2009.csv"))
print(plac_df %>% mutate(across(where(is.numeric), ~round(.x, 4))), width = 140)

cat("\n=== PART 4E: SENSEMAKR SENSITIVITY (RV_q, RV_qa) ON FWL-DEMEANED TWFE (Full49 & Full50) ===\n")
# Note: Compute sensemakr on OLS with factor(abb) + factor(year) AND report exact cluster-robust RV via t_stat & df!
# Wait: sensemakr's sensitivity_stats(estimate, se, dof) accepts cluster-robust SE and cluster dof = G - 1 directly!
# Let's compute BOTH standard OLS-FE sensemakr AND cluster-robust sensitivity_stats(dof = G - 1)!
sm_rows <- list()
for (sm in list(
  list(lbl = "Holdout15_RGGI", d = df50 %>% filter(split == "holdout", year >= 2000, year <= 2025)),
  list(lbl = "Full49_noVT_RGGI", d = d_rggi_49),
  list(lbl = "Full50_RGGI", d = d_rggi_50)
)) {
  for (y in c("ln_co2_elec_pc", "ln_gen_to_sales", "elisb_net_import_share", "gas_to_sales", "ln_p_elec_all")) {
    d2 <- sm$d %>% filter(!is.na(.data[[y]]), !is.na(p_cap_rggi_l1))
    m <- feols(as.formula(paste0(y, " ~ p_cap_rggi_l1 | abb + year")), data = d2, cluster = ~abb)
    ct <- coeftable(m)
    G <- n_distinct(d2$abb)
    # Cluster-robust sensemakr stats (conservative dof = G - 1!)
    ss <- sensemakr::sensitivity_stats(estimate = ct[1,1], se = ct[1,2], dof = G - 1, q = 1, alpha = 0.05)
    # Standard OLS-FE partial R2 for comparison
    m_lm <- lm(as.formula(paste0(y, " ~ p_cap_rggi_l1 + factor(abb) + factor(year)")), data = d2)
    ss_ols <- sensemakr::sensitivity_stats(m_lm, treatment = "p_cap_rggi_l1")
    sm_rows[[length(sm_rows)+1]] <- tibble(
      sample = sm$lbl, outcome = y, beta = ct[1,1], se_cl = ct[1,2], p_cl = ct[1,4], G = G,
      r2yd_x_cl = ss$r2yd.x, rv_q_cl = ss$rv_q, rv_qa_cl = ss$rv_qa,
      rv_q_ols = ss_ols$rv_q, rv_qa_ols = ss_ols$rv_qa
    )
  }
}
sm_df <- bind_rows(sm_rows)
write_csv(sm_df, file.path(out_dir, "kill_t4_arm1_sensemakr.csv"))
print(sm_df %>% mutate(across(where(is.numeric) & !matches("^G$"), ~round(.x, 4))), n = 25, width = 180)

# ==============================================================================
# PART 5: FULL 50-STATE RTO-POOL & BORDER-EXPORTER LEAKAGE (ALL 107 CONTIGUOUS PAIRS!)
# ==============================================================================
cat("\n=== PART 5: FULL 50-STATE BORDER-EXPORTER & RTO-POOL LEAKAGE (107 BORDER PAIRS!) ===\n")
# Full 50-state grid topology
grid50 <- tribble(
  ~abb, ~interconnect, ~iso_primary,
  "AK", "Alaska",   "NonISO_AK",
  "HI", "Hawaii",   "NonISO_HI",
  "TX", "ERCOT",    "ERCOT",
  "CA", "Western",  "CAISO",
  "AZ", "Western",  "WECC_NonISO",
  "CO", "Western",  "WECC_NonISO",
  "ID", "Western",  "WECC_NonISO",
  "MT", "Western",  "WECC_NonISO",
  "NM", "Western",  "WECC_NonISO",
  "NV", "Western",  "WECC_NonISO",
  "OR", "Western",  "WECC_NonISO",
  "UT", "Western",  "WECC_NonISO",
  "WA", "Western",  "WECC_NonISO",
  "WY", "Western",  "WECC_NonISO",
  "CT", "Eastern",  "ISONE",
  "MA", "Eastern",  "ISONE",
  "ME", "Eastern",  "ISONE",
  "NH", "Eastern",  "ISONE",
  "RI", "Eastern",  "ISONE",
  "VT", "Eastern",  "ISONE",
  "NY", "Eastern",  "NYISO",
  "DE", "Eastern",  "PJM",
  "MD", "Eastern",  "PJM",
  "NJ", "Eastern",  "PJM",
  "OH", "Eastern",  "PJM",
  "PA", "Eastern",  "PJM",
  "VA", "Eastern",  "PJM",
  "WV", "Eastern",  "PJM",
  "IL", "Eastern",  "PJM_MISO",
  "IN", "Eastern",  "MISO_PJM",
  "KY", "Eastern",  "NonISO_SE_PJM",
  "NC", "Eastern",  "NonISO_SE_PJM",
  "MI", "Eastern",  "MISO_PJM",
  "AR", "Eastern",  "MISO",
  "IA", "Eastern",  "MISO",
  "LA", "Eastern",  "MISO",
  "MN", "Eastern",  "MISO",
  "MO", "Eastern",  "MISO_SPP",
  "MS", "Eastern",  "MISO",
  "ND", "Eastern",  "MISO_SPP",
  "WI", "Eastern",  "MISO",
  "KS", "Eastern",  "SPP",
  "NE", "Eastern",  "SPP",
  "OK", "Eastern",  "SPP",
  "SD", "Eastern",  "SPP_MISO",
  "AL", "Eastern",  "NonISO_SE",
  "FL", "Eastern",  "NonISO_SE",
  "GA", "Eastern",  "NonISO_SE",
  "SC", "Eastern",  "NonISO_SE",
  "TN", "Eastern",  "NonISO_SE"
)
stopifnot(setequal(grid50$abb, unique(df50$abb)))

shares_rto50 <- function(a, b) {
  rto_sets <- list(
    ISONE = c("CT", "MA", "ME", "NH", "RI", "VT"),
    PJM   = c("DE", "MD", "NJ", "PA", "WV", "OH", "VA", "IL", "IN", "KY", "NC", "MI"),
    MISO  = c("IA", "IL", "IN", "KY", "LA", "MI", "MN", "MO", "MS", "MT", "ND", "SD", "WI", "AR"),
    SPP   = c("KS", "MO", "ND", "NE", "OK", "SD", "AR", "NM", "MT", "LA")
  )
  any(sapply(rto_sets, function(s) (a %in% s) && (b %in% s)))
}

dir_pairs50 <- bind_rows(
  borders_all %>% select(abb = State1, nbr = State2, PairID),
  borders_all %>% select(abb = State2, nbr = State1, PairID)
) %>%
  left_join(grid50 %>% rename(self_ic = interconnect, self_iso = iso_primary), by = "abb") %>%
  left_join(grid50 %>% rename(nbr = abb, nbr_ic = interconnect, nbr_iso = iso_primary), by = "nbr") %>%
  rowwise() %>%
  mutate(same_ic = as.integer(self_ic == nbr_ic),
         same_rto = as.integer(shares_rto50(abb, nbr))) %>%
  ungroup()

st50_yr <- df50 %>% filter(year >= 1998, year <= 2025)

nbr50 <- dir_pairs50 %>%
  inner_join(
    st50_yr %>% select(nbr = abb, year, nbr_pop = pop, nbr_cap = p_cap_all, nbr_rggi = p_cap_rggi, nbr_west = p_cap_west),
    by = "nbr", relationship = "many-to-many"
  ) %>%
  group_by(abb, year) %>%
  summarise(
    nbr_cap_any   = as.integer(any(nbr_cap > 0, na.rm = TRUE)),
    nbr_cap_popwt = weighted.mean(nbr_cap, w = nbr_pop, na.rm = TRUE),
    nbr_rggi_any  = as.integer(any(nbr_rggi > 0, na.rm = TRUE)),
    nbr_rggi_popwt = weighted.mean(nbr_rggi, w = nbr_pop, na.rm = TRUE),
    nbr_west_any  = as.integer(any(nbr_west > 0, na.rm = TRUE)),
    nbr_cap_samerto = as.integer(any(nbr_cap > 0 & same_rto == 1, na.rm = TRUE)),
    .groups = "drop"
  )

sp50 <- st50_yr %>%
  inner_join(nbr50, by = c("abb", "year")) %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    ever_self_cap = as.integer(any(p_cap_all > 0, na.rm = TRUE)),
    across(c(nbr_cap_any, nbr_cap_popwt, nbr_rggi_any, nbr_rggi_popwt, nbr_west_any, nbr_cap_samerto),
           ~dplyr::lag(.x, 1), .names = "{.col}_l1"),
    g_nbr_cap  = ifelse(any(nbr_cap_any > 0), min(year[nbr_cap_any > 0]), 10000),
    g_nbr_rggi = ifelse(any(nbr_rggi_any > 0), min(year[nbr_rggi_any > 0]), 10000),
    # PJM-pool non-capped exposure (PA, OH, WV, IN, IL, KY, NC, MI exposed to PJM-RGGI starting 2009!)
    pjm_uncapped = as.integer(abb %in% c("PA", "OH", "WV", "IN", "IL", "KY", "NC", "MI")),
    pjm_core_uncapped = as.integer(abb %in% c("PA", "OH", "WV")),
    pjm_rggi_post09 = as.integer(year >= 2009) * pjm_uncapped,
    pjm_core_post09 = as.integer(year >= 2009) * pjm_core_uncapped
  ) %>%
  ungroup()

uncap50 <- sp50 %>% filter(ever_self_cap == 0)
cat("Never-capped border-exposed states in Full 50 (contiguous 48 -> 36 never-capped):\n")
print(uncap50 %>% filter(g_nbr_cap < 10000) %>% distinct(abb, split, g_nbr_cap, g_nbr_rggi) %>% arrange(g_nbr_cap, abb), n = 20)

# Border-exporter spillover regressions on Full 50 never-capped states (2000-2025)
sp50_rows <- list()
for (spec in list(
  list(tag = "Uncap36_NbrCap_Any_l1",   rhs = "nbr_cap_any_l1",    d = uncap50 %>% filter(year >= 2000)),
  list(tag = "Uncap36_NbrCap_PopWt_l1", rhs = "nbr_cap_popwt_l1",  d = uncap50 %>% filter(year >= 2000)),
  list(tag = "Uncap36_NbrRGGI_Any_l1",  rhs = "nbr_rggi_any_l1",   d = uncap50 %>% filter(year >= 2000)),
  list(tag = "Uncap36_NbrRGGI_PopWt_l1",rhs = "nbr_rggi_popwt_l1", d = uncap50 %>% filter(year >= 2000)),
  list(tag = "Uncap36_NbrCap_SameRTO",  rhs = "nbr_cap_samerto_l1",d = uncap50 %>% filter(year >= 2000)),
  list(tag = "Uncap36_PJM_Pool_Post09", rhs = "pjm_rggi_post09",   d = uncap50 %>% filter(year >= 2000)),
  list(tag = "Uncap36_PJM_Core_PAOHWV", rhs = "pjm_core_post09",   d = uncap50 %>% filter(year >= 2000))
)) {
  for (y in c("ln_gen_to_sales", "elisb_net_import_share", "ln_co2_elec_pc", "ln_co2_per_mwh", "gas_to_sales", "coal_to_sales", "net_export_mwh_pc")) {
    d2 <- spec$d %>% filter(!is.na(.data[[y]]))
    m <- feols(as.formula(paste0(y, " ~ ", spec$rhs, " | abb + year")), data = d2, cluster = ~abb)
    ct <- coeftable(m)
    sp50_rows[[length(sp50_rows)+1]] <- tibble(spec = spec$tag, outcome = y, beta = ct[1,1], se = ct[1,2], pval = ct[1,4], n = nobs(m))
  }
}
# Add sunab on Uncap36 for g_nbr_cap and g_nbr_rggi
for (gcol in c("g_nbr_cap", "g_nbr_rggi")) {
  for (y in c("ln_gen_to_sales", "elisb_net_import_share", "ln_co2_elec_pc", "ln_co2_per_mwh", "gas_to_sales", "coal_to_sales", "net_export_mwh_pc")) {
    d2 <- uncap50 %>% filter(!is.na(.data[[y]]))
    m <- feols(as.formula(paste0(y, " ~ sunab(", gcol, ", year, ref.p = -1) | abb + year")), data = d2, cluster = ~abb)
    s <- summary(m, agg = "att")$coeftable
    pt <- exact_sunab_pretest(m, d2, gcol, -5, -2)
    sp50_rows[[length(sp50_rows)+1]] <- tibble(spec = paste0("SunAb_", gcol), outcome = y, beta = s[1,1], se = s[1,2], pval = s[1,4], n = nobs(m), pre_p = pt$pre_p)
  }
}
sp50_df <- bind_rows(sp50_rows)
write_csv(sp50_df, file.path(out_dir, "kill_t4_arm1_rto_border_leakage_full50.csv"))
print(
  sp50_df %>%
    mutate(cell = fmt_b(beta, se, pval)) %>%
    select(spec, outcome, cell) %>%
    pivot_wider(names_from = outcome, values_from = cell),
  n = 15, width = 210
)

# Dyadic 107-pair border-difference design on Full 50 (PairID + Year FE, 2-way cluster State1 + State2)
cat("\n--- DYADIC 107 BORDER PAIRS (PairID + Year FE, 2-way cluster State1 + State2) ---\n")
dyad50 <- borders_all %>%
  left_join(grid50 %>% rename(State1 = abb, ic1 = interconnect), by = "State1") %>%
  left_join(grid50 %>% rename(State2 = abb, ic2 = interconnect), by = "State2") %>%
  rowwise() %>%
  mutate(same_ic = as.integer(ic1 == ic2), same_rto = as.integer(shares_rto50(State1, State2))) %>%
  ungroup() %>%
  inner_join(
    st50_yr %>% select(State1 = abb, year, cap1 = p_cap_all, rggi1 = p_cap_rggi, west1 = p_cap_west,
                       co2_1 = ln_co2_elec_pc, sal1 = ln_sales_pc, gts1 = ln_gen_to_sales, ci1 = ln_co2_per_mwh,
                       eli1 = elisb_net_import_share, gas1 = gas_to_sales, nuc1 = nuc_to_sales, p1 = ln_p_elec_all),
    by = "State1", relationship = "many-to-many"
  ) %>%
  inner_join(
    st50_yr %>% select(State2 = abb, year, cap2 = p_cap_all, rggi2 = p_cap_rggi, west2 = p_cap_west,
                       co2_2 = ln_co2_elec_pc, sal2 = ln_sales_pc, gts2 = ln_gen_to_sales, ci2 = ln_co2_per_mwh,
                       eli2 = elisb_net_import_share, gas2 = gas_to_sales, nuc2 = nuc_to_sales, p2 = ln_p_elec_all),
    by = c("State2", "year")
  ) %>%
  arrange(PairID, year) %>%
  group_by(PairID) %>%
  mutate(
    d_cap = cap1 - cap2, d_rggi = rggi1 - rggi2, d_west = west1 - west2,
    d_cap_l1 = dplyr::lag(d_cap, 1), d_rggi_l1 = dplyr::lag(d_rggi, 1), d_west_l1 = dplyr::lag(d_west, 1),
    d_co2 = co2_1 - co2_2, d_sal = sal1 - sal2, d_gts = gts1 - gts2, d_ci = ci1 - ci2,
    d_eli = eli1 - eli2, d_gas = gas1 - gas2, d_nuc = nuc1 - nuc2, d_p = p1 - p2
  ) %>%
  ungroup() %>%
  filter(year >= 2000)

dyad_rows <- list()
for (sub_def in list(
  list(tag = "All_107_Pairs_RGGI_vs_West", d = dyad50, rhs = "d_rggi_l1 + d_west_l1"),
  list(tag = "Same_RTO_Pairs_RGGI",        d = dyad50 %>% filter(same_rto == 1), rhs = "d_rggi_l1"),
  list(tag = "Diff_RTO_Pairs_RGGI",        d = dyad50 %>% filter(same_rto == 0), rhs = "d_rggi_l1"),
  list(tag = "All_107_Pairs_RGGI_t0",      d = dyad50, rhs = "d_rggi + d_west")
)) {
  for (y in c("d_co2", "d_sal", "d_gts", "d_ci", "d_eli", "d_gas", "d_nuc", "d_p")) {
    d2 <- sub_def$d %>% filter(!is.na(.data[[y]]))
    m <- feols(as.formula(paste0(y, " ~ ", sub_def$rhs, " | PairID + year")), data = d2, cluster = ~State1 + State2)
    ct <- coeftable(m)
    for (tm in rownames(ct)) {
      dyad_rows[[length(dyad_rows)+1]] <- tibble(spec = sub_def$tag, term = tm, outcome = y,
                                                 beta = ct[tm,1], se = ct[tm,2], pval = ct[tm,4], n = nobs(m))
    }
  }
}
dyad_df <- bind_rows(dyad_rows)
write_csv(dyad_df, file.path(out_dir, "kill_t4_arm1_dyadic_107pairs.csv"))
print(
  dyad_df %>%
    mutate(cell = fmt_b(beta, se, pval)) %>%
    select(spec, term, outcome, cell) %>%
    pivot_wider(names_from = outcome, values_from = cell),
  n = 15, width = 200
)

# Aggregate pool-level accounting: RGGI-11 vs Non-Capped PJM (PA, OH, WV) total MWh & Net Imports!
cat("\n--- POOL-LEVEL GENERATION & NET IMPORT ACCOUNTING (TWh): RGGI-11 vs PJM-NON-CAP (PA+OH+WV) ---\n")
pool_acc <- df50 %>%
  filter(year %in% c(2005:2008, 2009:2016, 2017:2024)) %>%
  mutate(
    pool = case_when(
      abb %in% c("CT","DE","MA","MD","ME","NH","NJ","NY","RI","VT") ~ "RGGI_10_Orig",
      abb == "VA" ~ "VA_RGGI_21_23",
      abb %in% c("PA","OH","WV") ~ "PJM_Core_Exporters_PAOHWV",
      abb %in% c("CA","WA") ~ "West_BCA_CAWA",
      TRUE ~ "Rest_of_US_34"
    ),
    era = case_when(year <= 2008 ~ "2005_2008", year <= 2016 ~ "2009_2016", TRUE ~ "2017_2024")
  ) %>%
  group_by(pool, era, year) %>%
  summarise(
    gen_twh = sum(totalgen_mwh, na.rm=TRUE) / 1e6,
    sal_twh = sum(elec_sales_total_mwh, na.rm=TRUE) / 1e6,
    net_imp_twh = (sum(elec_sales_total_mwh, na.rm=TRUE) - sum(totalgen_mwh, na.rm=TRUE)) / 1e6,
    co2_mmt = sum(co2_elec_mt, na.rm=TRUE) / 1e6,
    .groups = "drop"
  ) %>%
  group_by(pool, era) %>%
  summarise(
    gen_twh = round(mean(gen_twh), 1),
    sal_twh = round(mean(sal_twh), 1),
    net_imp_twh = round(mean(net_imp_twh), 1),
    gen_to_sal = round(mean(gen_twh / sal_twh), 3),
    co2_mmt = round(mean(co2_mmt), 1),
    .groups = "drop"
  )
write_csv(pool_acc, file.path(out_dir, "kill_t4_arm1_pool_accounting.csv"))
print(pool_acc, n = 20, width = 150)

cat("\nDONE kill_t4_01_arm1_leakage.R\n")
