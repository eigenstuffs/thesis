#!/usr/bin/env Rscript
# hunt1_05_deep_diagnostics.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery")
# Deep reviewer-proofing diagnostics:
#   1) Exact Wald pre-trend tests for all sunab event studies
#   2) Nuclear-closure confounder test (fossil_gen/sales vs nuclear_gen/sales in Cap states)
#   3) NJ (exit 2012, rejoin 2020) & VA (join 2021, exit 2024) RGGI reversal natural experiments
#   4) Leave-one-state-out jackknife on LP-DiD Cap outsourcing & sunab RPS decarbonization
#   5) Solve the Total CO2 vs Elec+NonElec puzzle (exact tons/pc 5-sector decomposition + noVT/noHI + weights)
#   6) Solve why Total Kaya CO2/BTU is +0.027** for RPS (SEDS TETCB vs ELISB & renewables accounting)
#   7) Gas tax pass-through, cross-border fuel shopping test, & LP-DiD event study for real gas tax hikes
#   8) Border leakage leave-one-state-out jackknife (PA, WV, OR, NC, KY, ID) & dyadic pair audit

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir  <- file.path(base_dir, "awh_theory/outputs")

# 1. LOAD & STRICTLY QUARANTINE TO DISCOVERY 35
raw_panel <- readRDS(file.path(base_dir, "awh_theory/data/theory_panel_1998_2026.rds"))
df <- raw_panel %>% filter(split == "discovery")
rm(raw_panel); gc()
disc_states <- sort(unique(df$abb))
stopifnot(length(disc_states) == 35, all(df$split == "discovery"), !("DC" %in% disc_states))

borders_raw <- read_csv(file.path(base_dir, "awh/data_cache/state_borders.csv"), show_col_types = FALSE)
borders <- borders_raw %>% filter(State1 %in% disc_states & State2 %in% disc_states)
rm(borders_raw)

# Derive helper variables
sd_irt <- sd(df$irt_audited_2026[df$year >= 1998 & df$year <= 2025], na.rm = TRUE)
df <- df %>%
  arrange(abb, year) %>%
  mutate(
    cpi_factor_2024 = ifelse(!is.na(electricityprice_nominal) & electricityprice_nominal > 0,
                             electricityprice_real2024 / electricityprice_nominal, NA_real_),
    p_motorgas_real = seds_MGACD * cpi_factor_2024,
    ln_p_motorgas_real = ifelse(p_motorgas_real > 0, log(p_motorgas_real), NA_real_),
    co2_elec_seds_pc = ifelse(co2seds_TEEIE > 0, co2seds_TEEIE * 1e6 / pop, NA_real_),
    co2_total_seds_pc = ifelse(co2seds_TETCE > 0, co2seds_TETCE * 1e6 / pop, NA_real_),
    ln_co2_elec_seds_pc = ifelse(co2_elec_seds_pc > 0, log(co2_elec_seds_pc), NA_real_),
    w_elec_seds = co2seds_TEEIE / co2seds_TETCE,

    # Generation by source normalized by in-state retail sales! (Exact additive decomposition of gen_to_sales!)
    # gen_to_sales = fossil_to_sales + nuc_to_sales + ren_to_sales + other_to_sales
    fossil_gen_mwh = coalgen_mwh + gasgen_mwh + oilgen_mwh,
    fossil_to_sales = fossil_gen_mwh / elec_sales_total_mwh,
    coal_to_sales   = coalgen_mwh / elec_sales_total_mwh,
    gas_to_sales    = gasgen_mwh / elec_sales_total_mwh,
    nuc_to_sales    = nucleargen_mwh / elec_sales_total_mwh,
    ren_to_sales    = renewgen_mwh / elec_sales_total_mwh,
    windsol_to_sales= (windgen_mwh + solargen_mwh) / elec_sales_total_mwh,
    ln_fossil_to_sales = ifelse(fossil_to_sales > 0, log(fossil_to_sales), NA_real_),

    # End-use & industry
    ln_res_elec_pc = ifelse(seds_ESRCB > 0, log(seds_ESRCB / pop), NA_real_),
    ln_com_elec_pc = ifelse(seds_ESCCB > 0, log(seds_ESCCB / pop), NA_real_),
    ln_ind_elec_pc = ifelse(seds_ESICB > 0, log(seds_ESICB / pop), NA_real_),
    ln_mfg_gdp_pc  = ifelse(realgdp_manufacturing > 0, log(realgdp_manufacturing / pop), NA_real_),

    # Scaled policies
    p_irt_sd        = irt_audited_2026 / sd_irt,
    p_rps_lbnl_10pp = lbnl_rps_effective_target_pct / 10,
    p_ghg_cap       = environment_ghg_cap_audited,
    p_ghg_cap_enact = environment_ghg_cap_audited_enactment,
    p_eers          = x_eers,
    p_ca_car        = environment_CA_car_emissions_standards_21,
    p_gastax_10c    = z_gasoline_tax_real_cpi * 10,
    ln_gastax_real  = ifelse(z_gasoline_tax_real_cpi > 0, log(z_gasoline_tax_real_cpi), NA_real_)
  ) %>%
  group_by(abb) %>%
  mutate(
    across(c(p_irt_sd, p_rps_lbnl_10pp, p_ghg_cap, p_ghg_cap_enact, p_eers, p_ca_car, p_gastax_10c, ln_gastax_real),
           ~dplyr::lag(.x, 1), .names = "{.col}_l1"),
    d_gastax_real_1yr = z_gasoline_tax_real_cpi - dplyr::lag(z_gasoline_tax_real_cpi, 1)
  ) %>%
  ungroup()

# Clean helper for joint pre-trend Wald test from fixest sunab model
get_pre_wald <- function(m, min_k = -5, max_k = -2) {
  ms <- summary(m)
  ct <- coeftable(ms)
  V_full <- ms$cov.scaled
  if (is.null(V_full) || !all(paste0("year::", min_k:max_k) %in% rownames(V_full))) {
    # Fallback: fixest::wald directly on aggregated summary object
    wt <- tryCatch(wald(ms, keep = paste0("^year::-(", paste(abs(max_k):abs(min_k), collapse = "|"), ")$"), print = FALSE),
                   error = function(e) NULL)
    if (!is.null(wt)) return(c(stat = as.numeric(wt["stat"]), p = as.numeric(wt["p"]), df = as.numeric(wt["df1"])))
  }
  pre_cn <- intersect(paste0("year::", min_k:max_k), rownames(ct))
  pre_cn <- intersect(pre_cn, rownames(V_full))
  if (length(pre_cn) < 2) return(c(stat = NA_real_, p = NA_real_, df = length(pre_cn)))
  b <- ct[pre_cn, "Estimate"]
  V <- V_full[pre_cn, pre_cn, drop = FALSE]
  stat <- tryCatch(as.numeric(t(b) %*% solve(V) %*% b) / length(pre_cn), error = function(e) NA_real_)
  g_cl <- tryCatch(attr(V_full, "G"), error = function(e) 34)
  if (is.null(g_cl) || is.na(g_cl)) g_cl <- 34
  p <- ifelse(!is.na(stat), pf(stat, df1 = length(pre_cn), df2 = max(1, g_cl - 1), lower.tail = FALSE), NA_real_)
  c(stat = stat, p = p, df = length(pre_cn))
}

# ==============================================================================
# DIAGNOSTIC 1: EXACT PRE-TREND WALD TESTS + NUCLEAR CONFOUNDER CHECK ON CAP & RPS
# ==============================================================================
cat("=== DIAGNOSTIC 1: NUCLEAR CLOSURE vs FOSSIL GENERATION DISPLACEMENT UNDER CAP-AND-TRADE ===\n")
# Exact additive decomposition of gen_to_sales:
# gen_to_sales = coal_to_sales + gas_to_sales + oil_to_sales + nuc_to_sales + ren_to_sales + other
# Run LP-DiD (clean controls, no reversals, noVT34) on gen_to_sales AND its fuel components!

run_lpdid <- function(data, treat_var, y_var, horizons = -5:8, ctrl_var = NULL) {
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
    if (n_tr < 3 || nrow(dh) < 30) next
    fml <- if (!is.null(ctrl_var)) dy ~ onset + dc | year else dy ~ onset | year
    m <- tryCatch(feols(fml, data = dh, cluster = ~abb), error = function(e) NULL)
    if (is.null(m)) next
    ct <- coeftable(m)
    out[[length(out) + 1]] <- tibble(h = as.integer(h), beta = ct["onset", 1], se = ct["onset", 2], pval = ct["onset", 4], n_obs = nobs(m), n_tr = n_tr)
  }
  bind_rows(out)
}

d34 <- df %>% filter(year >= 1998, year <= 2025, abb != "VT")
cap_fuel_decomp <- list()
for (y in c("gen_to_sales", "fossil_to_sales", "coal_to_sales", "gas_to_sales", "nuc_to_sales", "ren_to_sales", "windsol_to_sales",
            "ln_gen_to_sales", "ln_co2_elec_pc", "elisb_net_import_share", "ln_sales_pc", "ln_co2_per_mwh")) {
  r <- run_lpdid(d34, "environment_ghg_cap_audited", y, horizons = c(-4, -3, -2, 0, 2, 4, 6, 8))
  r$outcome <- y; r$ctrl <- "none"
  cap_fuel_decomp[[length(cap_fuel_decomp) + 1]] <- r
}
# Also control for change in nuclear_to_sales directly!
for (y in c("ln_gen_to_sales", "gen_to_sales", "ln_co2_elec_pc", "elisb_net_import_share", "ln_co2_per_mwh")) {
  r <- run_lpdid(d34, "environment_ghg_cap_audited", y, horizons = c(-4, -3, -2, 0, 2, 4, 6, 8), ctrl_var = "nuc_to_sales")
  r$outcome <- paste0(y, "_ctrlNuc"); r$ctrl <- "nuc_to_sales"
  cap_fuel_decomp[[length(cap_fuel_decomp) + 1]] <- r
}
cap_fuel_df <- bind_rows(cap_fuel_decomp)
write_csv(cap_fuel_df, file.path(out_dir, "hunt1_diag_cap_nuclear_vs_fossil_lpdid.csv"))

print(
  cap_fuel_df %>%
    filter(h %in% c(-4, -2, 0, 2, 4, 6, 8)) %>%
    mutate(cell = sprintf("%.3f%s", beta, ifelse(!is.na(pval) & pval < 0.01, "***",
                                                 ifelse(!is.na(pval) & pval < 0.05, "**",
                                                        ifelse(!is.na(pval) & pval < 0.1, "*", ""))))) %>%
    select(outcome, h, cell) %>%
    pivot_wider(names_from = h, values_from = cell, names_prefix = "h_"),
  n = 25, width = 180
)

# ==============================================================================
# DIAGNOSTIC 2: LEAVE-ONE-STATE-OUT JACKKNIFE ON CAP LP-DiD (h=4, h=6) & RGGI vs WEST
# ==============================================================================
cat("\n=== DIAGNOSTIC 2: LEAVE-ONE-CAP-STATE-OUT JACKKNIFE (LP-DiD h=6, noVT34) ===\n")
cap_states_noVT <- c("CA", "HI", "MA", "MD", "ME", "NJ", "RI", "VA", "WA")
jk_rows <- list()
for (drop_st in c("NONE", cap_states_noVT, "ALL_NON_RGGI(CA,WA,HI)", "ALL_RGGI")) {
  dsub <- d34
  if (drop_st %in% cap_states_noVT) dsub <- dsub %>% filter(abb != drop_st)
  if (drop_st == "ALL_NON_RGGI(CA,WA,HI)") dsub <- dsub %>% filter(!(abb %in% c("CA", "WA", "HI")))
  if (drop_st == "ALL_RGGI") dsub <- dsub %>% filter(!(abb %in% c("MA", "MD", "ME", "NJ", "RI", "VA")))
  row_vals <- list(dropped = drop_st)
  for (y in c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh", "elisb_net_import_share", "fossil_to_sales", "nuc_to_sales")) {
    r <- run_lpdid(dsub, "environment_ghg_cap_audited", y, horizons = c(4, 6))
    r6 <- if (nrow(r) > 0 && "h" %in% names(r)) r %>% filter(h == 6) else tibble()
    r4 <- if (nrow(r) > 0 && "h" %in% names(r)) r %>% filter(h == 4) else tibble()
    row_vals[[paste0(y, "_h6")]] <- if (nrow(r6) == 1) sprintf("%.3f (%.3f)%s", r6$beta, r6$se, ifelse(r6$pval < 0.01, "***", ifelse(r6$pval < 0.05, "**", ifelse(r6$pval < 0.1, "*", "")))) else NA_character_
    if (y == "ln_gen_to_sales") row_vals[["n_tr_h6"]] <- if (nrow(r6) == 1) r6$n_tr else NA_integer_
    if (y == "ln_gen_to_sales") row_vals[["gts_h4"]] <- if (nrow(r4) == 1) sprintf("%.3f%s", r4$beta, ifelse(r4$pval < 0.05, "**", ifelse(r4$pval < 0.1, "*", ""))) else NA_character_
  }
  jk_rows[[length(jk_rows) + 1]] <- as_tibble(row_vals)
}
jk_df <- bind_rows(jk_rows)
write_csv(jk_df, file.path(out_dir, "hunt1_diag_cap_jackknife_h6.csv"))
print(jk_df %>% select(dropped, n_tr_h6, gts_h4, ln_co2_elec_pc_h6, ln_gen_to_sales_h6, elisb_net_import_share_h6, fossil_to_sales_h6, nuc_to_sales_h6),
      n = 15, width = 190)

# ==============================================================================
# DIAGNOSTIC 3: NJ (RGGI EXIT 2012, REJOIN 2020) & VA (RGGI JOIN 2021, EXIT 2024) TRAJECTORIES
# ==============================================================================
cat("\n=== DIAGNOSTIC 3: NATURAL-EXPERIMENT REVERSALS (NJ & VA RGGI ENTRY/EXIT) ===\n")
cat("NJ trajectory (RGGI ON 2009-2011, OFF 2012-2019, ON 2020-2025):\n")
print(
  df %>% filter(abb == "NJ", year >= 2006, year <= 2025) %>%
    select(year, cap = environment_ghg_cap_audited, gts = gen_to_sales, fossil_gts = fossil_to_sales,
           nuc_gts = nuc_to_sales, elisb_sh = elisb_net_import_share, co2_pc = co2_elec_percapita_mt,
           coal_pct = coalgen_pct, gas_pct = gasgen_pct),
  n = 25, width = 150
)
cat("\nVA trajectory (RGGI OFF <=2020, ON 2021-2023, OFF 2024-2025):\n")
print(
  df %>% filter(abb == "VA", year >= 2017, year <= 2025) %>%
    select(year, cap = environment_ghg_cap_audited, gts = gen_to_sales, fossil_gts = fossil_to_sales,
           nuc_gts = nuc_to_sales, elisb_sh = elisb_net_import_share, co2_pc = co2_elec_percapita_mt,
           coal_pct = coalgen_pct, gas_pct = gasgen_pct),
  n = 15, width = 150
)

# ==============================================================================
# DIAGNOSTIC 4: EXACT PRE-TREND WALD TESTS FOR KEY SUNAB EVENT STUDIES + RPS NONLINEARITY
# ==============================================================================
cat("\n=== DIAGNOSTIC 4: EXACT PRE-TREND WALD TESTS (sunab, t=-5..-2) ===\n")
cohorts <- df %>%
  filter(year >= 1998, year <= 2025) %>%
  group_by(abb) %>%
  summarise(
    g_cap_eff   = ifelse(any(environment_ghg_cap_audited > 0, na.rm = TRUE), min(year[environment_ghg_cap_audited > 0], na.rm = TRUE), 10000),
    g_cap_enact = ifelse(any(environment_ghg_cap_audited_enactment > 0, na.rm = TRUE), min(year[environment_ghg_cap_audited_enactment > 0], na.rm = TRUE), 10000),
    g_rps_any   = ifelse(any(x_rps_binding_audited > 0, na.rm = TRUE), min(year[x_rps_binding_audited > 0], na.rm = TRUE), 10000),
    g_rps_5pct  = ifelse(any(lbnl_rps_effective_target_pct >= 5, na.rm = TRUE), min(year[lbnl_rps_effective_target_pct >= 5], na.rm = TRUE), 10000),
    g_ca_car    = ifelse(any(environment_CA_car_emissions_standards_21 > 0, na.rm = TRUE), min(year[environment_CA_car_emissions_standards_21 > 0], na.rm = TRUE), 10000),
    g_gastax_hi = ifelse(any(d_gastax_real_1yr >= 0.04, na.rm = TRUE), min(year[d_gastax_real_1yr >= 0.04], na.rm = TRUE), 10000),
    .groups = "drop"
  )

df_es <- df %>% filter(year >= 1998, year <= 2025) %>% left_join(cohorts, by = "abb")

wald_rows <- list()
for (spec in list(
  list(g = "g_cap_eff",   d = df_es %>% filter(abb != "VT"), outs = c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh", "elisb_net_import_share", "ln_co2_ind_pc", "ln_ind_elec_pc", "ln_res_elec_pc")),
  list(g = "g_cap_enact", d = df_es %>% filter(abb != "VT"), outs = c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh", "elisb_net_import_share")),
  list(g = "g_rps_any",   d = df_es %>% filter(abb != "VT", g_rps_any > 1998), outs = c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh", "wind_plus_solar_pct", "coalgen_pct")),
  list(g = "g_rps_5pct",  d = df_es %>% filter(abb != "VT"), outs = c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh", "wind_plus_solar_pct", "coalgen_pct")),
  list(g = "g_gastax_hi", d = df_es %>% filter(year <= 2024), outs = c("z_gasoline_tax_real_cpi", "ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_nonelec_pc", "ln_co2_total_pc")),
  list(g = "g_ca_car",    d = df_es %>% filter(year >= 2002, year <= 2024, g_ca_car > 2002), outs = c("ln_motorgas_pc", "ln_co2_trans_pc"))
)) {
  for (y in spec$outs) {
    d2 <- spec$d %>% filter(!is.na(.data[[y]]))
    m <- feols(as.formula(paste0(y, " ~ sunab(", spec$g, ", year, ref.p = -1) | abb + year")), data = d2, cluster = ~abb)
    w <- get_pre_wald(m, -5, -2)
    s <- summary(m, agg = "att")$coeftable
    wald_rows[[length(wald_rows) + 1]] <- tibble(
      shock = spec$g, outcome = y,
      att = s[1, 1], att_se = s[1, 2], att_p = s[1, 4],
      pre_F = w["stat"], pre_p = w["p"], pre_df = w["df"], n = nobs(m)
    )
  }
}
wald_df <- bind_rows(wald_rows)
write_csv(wald_df, file.path(out_dir, "hunt1_diag_sunab_exact_pretrends.csv"))
print(wald_df %>% mutate(att_s = sprintf("%.3f (%.3f)%s", att, att_se, ifelse(att_p < 0.01, "***", ifelse(att_p < 0.05, "**", ifelse(att_p < 0.1, "*", ""))))),
      n = 35, width = 160)

# ==============================================================================
# DIAGNOSTIC 5: SOLVE THE TOTAL CO2 vs ELEC+NONELEC PUZZLE + EXACT LINEAR TONS/PC DECOMPOSITION
# ==============================================================================
cat("\n=== DIAGNOSTIC 5: SOLVING TOTAL CO2 vs ELEC+NONELEC PUZZLE (2000-2024) ===\n")
d_tot <- df %>% filter(year >= 2000, year <= 2024)

# First: check no-VT effect on ln_co2_elec_seds_pc vs ln_co2_nonelec_pc vs ln_co2_total_pc!
for (samp in c("all35", "noVT34", "noVT_noID_noHI32")) {
  ds <- d_tot
  if (samp == "noVT34") ds <- ds %>% filter(abb != "VT")
  if (samp == "noVT_noID_noHI32") ds <- ds %>% filter(!(abb %in% c("VT", "ID", "HI")))
  cat(sprintf("\nSample [%s] - Log outcomes (lag1, State+Year FE):\n", samp))
  rows <- list()
  for (p in c("p_irt_sd_l1", "p_ghg_cap_l1", "p_rps_lbnl_10pp_l1", "p_eers_l1", "p_gastax_10c_l1")) {
    vals <- list(policy = p)
    for (y in c("ln_co2_total_pc", "ln_co2_elec_seds_pc", "ln_co2_nonelec_pc", "ln_co2_trans_pc", "ln_co2_bldg_pc", "ln_co2_ind_pc")) {
      m <- feols(as.formula(paste0(y, " ~ ", p, " | abb + year")), data = ds, cluster = ~abb)
      ct <- coeftable(m)
      vals[[y]] <- sprintf("%.3f (%.3f)%s", ct[1,1], ct[1,2], ifelse(ct[1,4]<0.01,"***",ifelse(ct[1,4]<0.05,"**",ifelse(ct[1,4]<0.1,"*",""))))
    }
    rows[[length(rows)+1]] <- as_tibble(vals)
  }
  print(bind_rows(rows), width = 180)
}

# Second: EXACT LINEAR TONS/CAPITA 5-SECTOR ADDITIVE DECOMPOSITION!
# co2_total_seds_pc = co2_elec_seds_pc + co2_trans_pc + co2_res_pc + co2_com_pc + co2_ind_pc
cat("\nEXACT ADDITIVE METRIC TONS CO2/CAPITA 5-SECTOR DECOMPOSITION (2000-2024, all 35 Discovery states, State+Year FE):\n")
tons_rows <- list()
for (p in c("p_irt_sd_l1", "p_ghg_cap_l1", "p_rps_lbnl_10pp_l1", "p_eers_l1", "p_ca_car_l1", "p_gastax_10c_l1")) {
  vals <- list(policy = p)
  for (y in c("co2_total_seds_pc", "co2_elec_seds_pc", "co2_trans_pc", "co2_res_pc", "co2_com_pc", "co2_ind_pc", "co2_nonelec_pc")) {
    m <- feols(as.formula(paste0(y, " ~ ", p, " | abb + year")), data = d_tot, cluster = ~abb)
    ct <- coeftable(m)
    vals[[y]] <- sprintf("%.3f (%.3f)%s", ct[1,1], ct[1,2], ifelse(ct[1,4]<0.01,"***",ifelse(ct[1,4]<0.05,"**",ifelse(ct[1,4]<0.1,"*",""))))
  }
  tons_rows[[length(tons_rows)+1]] <- as_tibble(vals)
}
tons_tbl <- bind_rows(tons_rows)
write_csv(tons_tbl, file.path(out_dir, "hunt1_diag_5sector_linear_tons_pc.csv"))
print(tons_tbl, width = 190)

# Third: WHY was ln_co2_total_pc = -0.043 while ln_co2_nonelec_pc = -0.088*** and ln_co2_elec_seds_pc = -0.221*?!
# Check: states with HIGH vs LOW baseline electric CO2 share (w_elec_2000)!
base_w <- df %>% filter(year == 2000) %>% select(abb, w_elec_2000 = w_elec_seds, tot_2000 = co2_total_seds_pc, elec_2000 = co2_elec_seds_pc)
d_tot_w <- d_tot %>% left_join(base_w, by = "abb") %>%
  mutate(
    # Exact check: what is log(co2_elec + co2_nonelec) vs w_elec * log(co2_elec) + (1-w_elec)*log(co2_nonelec)?
    d_irt_2000_2024 = NA_real_
  )
cat("\nCheck exact correlation across states between 2000-2024 change in IRT and baseline w_elec_2000 / change in w_elec:\n")
st_chg <- df %>% filter(year %in% c(2000, 2024)) %>%
  select(abb, year, irt_audited_2026, co2_total_seds_pc, co2_elec_seds_pc, co2_nonelec_pc, ln_co2_total_pc, ln_co2_elec_seds_pc, ln_co2_nonelec_pc, w_elec_seds) %>%
  pivot_wider(names_from = year, values_from = -c(abb, year)) %>%
  mutate(
    d_irt = irt_audited_2026_2024 - irt_audited_2026_2000,
    d_ln_tot = ln_co2_total_pc_2024 - ln_co2_total_pc_2000,
    d_ln_elec = ln_co2_elec_seds_pc_2024 - ln_co2_elec_seds_pc_2000,
    d_ln_non = ln_co2_nonelec_pc_2024 - ln_co2_nonelec_pc_2000,
    d_tons_tot = co2_total_seds_pc_2024 - co2_total_seds_pc_2000,
    d_tons_elec = co2_elec_seds_pc_2024 - co2_elec_seds_pc_2000,
    d_tons_non = co2_nonelec_pc_2024 - co2_nonelec_pc_2000
  )
cat(sprintf("cor(d_irt, w_elec_2000) = %.3f | cor(d_irt, d_ln_tot) = %.3f | cor(d_irt, d_ln_elec) = %.3f | cor(d_irt, d_ln_non) = %.3f\n",
            cor(st_chg$d_irt, st_chg$w_elec_seds_2000),
            cor(st_chg$d_irt, st_chg$d_ln_tot),
            cor(st_chg$d_irt, st_chg$d_ln_elec),
            cor(st_chg$d_irt, st_chg$d_ln_non)))
cat("States where d_ln_tot is MORE POSITIVE than BOTH d_ln_elec and d_ln_non? (Impossible mathematically! Checking why TWFE differed!):\n")
# WAIT: In TWFE, y = ln_co2_total_pc is NOT a fixed-weight linear combo of ln_elec and ln_nonelec if w_elec CHANGES OVER TIME or differs by state!
# Specifically: check state-by-state which states have HUGE positive d_ln_tot vs d_irt (e.g. ND, ID, WY?)
print(st_chg %>% arrange(desc(d_ln_tot)) %>% select(abb, d_irt, w_elec_seds_2000, d_ln_tot, d_ln_elec, d_ln_non, d_tons_tot) %>% head(10))
print(st_chg %>% arrange(desc(d_irt)) %>% select(abb, d_irt, w_elec_seds_2000, d_ln_tot, d_ln_elec, d_ln_non, d_tons_tot) %>% head(10))

# ==============================================================================
# DIAGNOSTIC 6: WHY DID TOTAL KAYA ln_co2_per_btu RISE (+0.027**) WITH RPS?
# ==============================================================================
cat("\n=== DIAGNOSTIC 6: WHY DID ln_co2_per_btu RISE (+0.027**) WITH RPS? ===\n")
# Check TETCB components! Remember: TETCB = End-use energy + Elec system losses + ELISB (net electricity imports)!
# Wait: check sign of ELISB in TETCB!
d_btu <- df %>% filter(year >= 2000, year <= 2024) %>%
  mutate(
    tetcb_minus_elisb = TETCB - ELISB,
    ln_tetcb_pc = log(TETCB / pop),
    ln_tetcb_ex_elisb_pc = ifelse(tetcb_minus_elisb > 0, log(tetcb_minus_elisb / pop), NA_real_),
    ln_co2_per_btu_ex_elisb = ifelse(tetcb_minus_elisb > 0 & co2seds_TETCE > 0, log(co2seds_TETCE * 1e6 / tetcb_minus_elisb), NA_real_),
    elisb_sh_tetcb = ELISB / TETCB,
    seds_fossil_btu = seds_CLEIB + seds_CLICB + seds_NGTCB + seds_MGACB + seds_DFACB,
    sh_nuc_tetcb = seds_NUETB / TETCB,
    sh_ren_tetcb = (seds_SOTCB + windcons_total_pct/100 * TETCB) / TETCB
  )
for (y in c("ln_co2_total_pc", "ln_tetcb_pc", "ln_co2_per_btu", "ln_tetcb_ex_elisb_pc", "ln_co2_per_btu_ex_elisb", "elisb_sh_tetcb", "sh_nuc_tetcb")) {
  m_rps <- feols(as.formula(paste0(y, " ~ p_rps_lbnl_10pp_l1 | abb + year")), data = d_btu, cluster = ~abb)
  m_cap <- feols(as.formula(paste0(y, " ~ p_ghg_cap_l1 | abb + year")), data = d_btu, cluster = ~abb)
  m_tax <- feols(as.formula(paste0(y, " ~ p_gastax_10c_l1 | abb + year")), data = d_btu, cluster = ~abb)
  cat(sprintf("  %-24s | RPS_10pp: %+.3f (%.3f) | Cap: %+.3f (%.3f) | GasTax_10c: %+.3f (%.3f)\n",
              y,
              coeftable(m_rps)[1,1], coeftable(m_rps)[1,2],
              coeftable(m_cap)[1,1], coeftable(m_cap)[1,2],
              coeftable(m_tax)[1,1], coeftable(m_tax)[1,2]))
}

# ==============================================================================
# DIAGNOSTIC 7: GASOLINE TAX PASS-THROUGH, CROSS-BORDER FUEL SHOPPING, & LP-DiD
# ==============================================================================
cat("\n=== DIAGNOSTIC 7: GASOLINE TAX PASS-THROUGH, CROSS-BORDER LEAKAGE, & LP-DiD ===\n")
# 7a. Pass-through to real motor gasoline price ($/MMBtu -> note 1 gal ~ 0.1204 MMBtu, so $0.10/gal = $0.83/MMBtu)
m_pt0 <- feols(p_motorgas_real ~ p_gastax_10c | abb + year, data = d_tot, cluster = ~abb)
m_pt1 <- feols(p_motorgas_real ~ p_gastax_10c_l1 | abb + year, data = d_tot, cluster = ~abb)
cat(sprintf("Gas tax pass-through (per $0.10/gal -> $/MMBtu; full 1:1 = ~$0.83/MMBtu): t0 = %.3f (%.3f, p=%.4f), l1 = %.3f (%.3f, p=%.4f)\n",
            coeftable(m_pt0)[1,1], coeftable(m_pt0)[1,2], coeftable(m_pt0)[1,4],
            coeftable(m_pt1)[1,1], coeftable(m_pt1)[1,2], coeftable(m_pt1)[1,4]))

# 7b. Cross-border gas-tax shopping test on Discovery-Discovery border pairs!
dir_pairs <- bind_rows(
  borders %>% select(abb = State1, nbr = State2),
  borders %>% select(abb = State2, nbr = State1)
)
nbr_gastax <- dir_pairs %>%
  inner_join(df %>% filter(year >= 1998, year <= 2024) %>% select(nbr = abb, year, nbr_gt = p_gastax_10c, nbr_pop = pop),
             by = "nbr", relationship = "many-to-many") %>%
  group_by(abb, year) %>%
  summarise(nbr_gt_mean = mean(nbr_gt, na.rm = TRUE), nbr_gt_popwt = weighted.mean(nbr_gt, w = nbr_pop, na.rm = TRUE), .groups = "drop")

d_gt_sp <- df %>% filter(year >= 1998, year <= 2024) %>%
  inner_join(nbr_gastax, by = c("abb", "year")) %>%
  arrange(abb, year) %>% group_by(abb) %>%
  mutate(nbr_gt_mean_l1 = dplyr::lag(nbr_gt_mean, 1), nbr_gt_popwt_l1 = dplyr::lag(nbr_gt_popwt, 1)) %>%
  ungroup() %>% filter(year >= 2000)

for (y in c("ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_total_pc")) {
  m_sp <- feols(as.formula(paste0(y, " ~ p_gastax_10c + nbr_gt_mean | abb + year")), data = d_gt_sp, cluster = ~abb)
  cat(sprintf("Gas tax cross-border shopping [%s, t=0]: OWN = %+.4f (%.4f, p=%.4f) | NBR_MEAN = %+.4f (%.4f, p=%.4f)\n",
              y,
              coeftable(m_sp)["p_gastax_10c", 1], coeftable(m_sp)["p_gastax_10c", 2], coeftable(m_sp)["p_gastax_10c", 4],
              coeftable(m_sp)["nbr_gt_mean", 1], coeftable(m_sp)["nbr_gt_mean", 2], coeftable(m_sp)["nbr_gt_mean", 4]))
}

# 7c. LP-DiD for discrete real gas tax hikes (>= $0.04/gal real jump)
d_gt_lp <- df %>% filter(year >= 1998, year <= 2024) %>%
  mutate(gt_hike = as.integer(!is.na(d_gastax_real_1yr) & d_gastax_real_1yr >= 0.04))
cat("\nLP-DiD for discrete real gas tax hikes (>= $0.04/gal YoY jump, clean controls):\n")
gt_lp_rows <- list()
for (y in c("z_gasoline_tax_real_cpi", "p_motorgas_real", "ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_nonelec_pc", "ln_co2_total_pc")) {
  # Note: treat_var is cumulative first hike (absorbing)
  d_tmp <- d_gt_lp %>% group_by(abb) %>% mutate(gt_post = cummax(gt_hike)) %>% ungroup()
  r <- run_lpdid(d_tmp, "gt_post", y, horizons = c(-4, -3, -2, 0, 1, 2, 4, 6))
  r$outcome <- y
  gt_lp_rows[[length(gt_lp_rows) + 1]] <- r
}
gt_lp_df <- bind_rows(gt_lp_rows)
write_csv(gt_lp_df, file.path(out_dir, "hunt1_diag_gastax_hike_lpdid.csv"))
print(
  gt_lp_df %>%
    mutate(cell = sprintf("%.3f%s", beta, ifelse(!is.na(pval) & pval < 0.01, "***",
                                                 ifelse(!is.na(pval) & pval < 0.05, "**",
                                                        ifelse(!is.na(pval) & pval < 0.1, "*", ""))))) %>%
    select(outcome, h, cell) %>%
    pivot_wider(names_from = h, values_from = cell, names_prefix = "h_"),
  width = 180
)

# ==============================================================================
# DIAGNOSTIC 8: BORDER LEAKAGE JACKKNIFE (LEAVE-ONE-EXPOSED-STATE-OUT) & PAIR AUDIT
# ==============================================================================
cat("\n=== DIAGNOSTIC 8: BORDER LEAKAGE JACKKNIFE ON 6 EXPOSED NON-CAPPED STATES ===\n")
nbr_cap_df <- dir_pairs %>%
  inner_join(df %>% filter(year >= 1998, year <= 2025) %>% select(nbr = abb, year, nbr_cap = environment_ghg_cap_audited, nbr_pop = pop),
             by = "nbr", relationship = "many-to-many") %>%
  group_by(abb, year) %>%
  summarise(nbr_cap_any = as.integer(any(nbr_cap > 0)), nbr_cap_popwt = weighted.mean(nbr_cap, w = nbr_pop), .groups = "drop")

sp_unc <- df %>% filter(year >= 1998, year <= 2025) %>%
  inner_join(nbr_cap_df, by = c("abb", "year")) %>%
  group_by(abb) %>%
  mutate(ever_self_cap = max(environment_ghg_cap_audited),
         nbr_cap_any_l1 = dplyr::lag(nbr_cap_any, 1),
         nbr_cap_popwt_l1 = dplyr::lag(nbr_cap_popwt, 1),
         g_nbr_cap = ifelse(any(nbr_cap_any > 0), min(year[nbr_cap_any > 0]), 10000)) %>%
  ungroup() %>%
  filter(ever_self_cap == 0)

exposed6 <- c("PA", "WV", "OR", "NC", "KY", "ID")
bjk_rows <- list()
for (drop_st in c("NONE", exposed6, "DROP_ID_AND_OR")) {
  dsub <- sp_unc %>% filter(year >= 2000)
  if (drop_st %in% exposed6) dsub <- dsub %>% filter(abb != drop_st)
  if (drop_st == "DROP_ID_AND_OR") dsub <- dsub %>% filter(!(abb %in% c("ID", "OR")))

  m_co2_pw <- feols(ln_co2_elec_pc ~ nbr_cap_popwt_l1 | abb + year, data = dsub, cluster = ~abb)
  m_ci_pw  <- feols(ln_co2_per_mwh ~ nbr_cap_popwt_l1 | abb + year, data = dsub, cluster = ~abb)
  m_gts_pw <- feols(ln_gen_to_sales ~ nbr_cap_popwt_l1 | abb + year, data = dsub, cluster = ~abb)

  dsub_es <- sp_unc
  if (drop_st %in% exposed6) dsub_es <- dsub_es %>% filter(abb != drop_st)
  if (drop_st == "DROP_ID_AND_OR") dsub_es <- dsub_es %>% filter(!(abb %in% c("ID", "OR")))
  s_co2 <- tryCatch(summary(feols(ln_co2_elec_pc ~ sunab(g_nbr_cap, year, ref.p = -1) | abb + year, data = dsub_es, cluster = ~abb), agg = "att")$coeftable, error = function(e) matrix(NA, 1, 4))
  s_ci  <- tryCatch(summary(feols(ln_co2_per_mwh ~ sunab(g_nbr_cap, year, ref.p = -1) | abb + year, data = dsub_es, cluster = ~abb), agg = "att")$coeftable, error = function(e) matrix(NA, 1, 4))
  s_gts <- tryCatch(summary(feols(ln_gen_to_sales ~ sunab(g_nbr_cap, year, ref.p = -1) | abb + year, data = dsub_es, cluster = ~abb), agg = "att")$coeftable, error = function(e) matrix(NA, 1, 4))

  fmt <- function(b, se, p) if (is.na(b)) NA_character_ else sprintf("%.3f (%.3f)%s", b, se, ifelse(p<0.01,"***",ifelse(p<0.05,"**",ifelse(p<0.1,"*",""))))
  bjk_rows[[length(bjk_rows) + 1]] <- tibble(
    dropped = drop_st,
    twfe_popwt_co2 = fmt(coeftable(m_co2_pw)[1,1], coeftable(m_co2_pw)[1,2], coeftable(m_co2_pw)[1,4]),
    twfe_popwt_ci  = fmt(coeftable(m_ci_pw)[1,1],  coeftable(m_ci_pw)[1,2],  coeftable(m_ci_pw)[1,4]),
    twfe_popwt_gts = fmt(coeftable(m_gts_pw)[1,1], coeftable(m_gts_pw)[1,2], coeftable(m_gts_pw)[1,4]),
    sunab_co2      = fmt(s_co2[1,1], s_co2[1,2], s_co2[1,4]),
    sunab_ci       = fmt(s_ci[1,1],  s_ci[1,2],  s_ci[1,4]),
    sunab_gts      = fmt(s_gts[1,1], s_gts[1,2], s_gts[1,4])
  )
}
bjk_df <- bind_rows(bjk_rows)
write_csv(bjk_df, file.path(out_dir, "hunt1_diag_border_leakage_jackknife.csv"))
print(bjk_df, width = 180)

# Audit which pairs in both_reg_pairs actually had d_cap != 0!
cat("\nAudit of dyadic pairs with Cap differential (d_cap != 0) by deregulation status:\n")
cap_ever <- df %>% group_by(abb) %>% summarise(ever_cap = max(environment_ghg_cap_audited), dereg = max(EverDeregulated), .groups = "drop")
pair_audit <- borders %>%
  left_join(cap_ever %>% rename(State1 = abb, cap1 = ever_cap, d1 = dereg), by = "State1") %>%
  left_join(cap_ever %>% rename(State2 = abb, cap2 = ever_cap, d2 = dereg), by = "State2") %>%
  filter(cap1 != cap2) %>%
  mutate(both_reg = as.integer(d1 == 0 & d2 == 0), any_dereg = as.integer(d1 == 1 | d2 == 1))
print(pair_audit, n = 20)

cat("\nDONE hunt1_05_deep_diagnostics.R\n")
