#!/usr/bin/env Rscript
# hunt1_06_final_checks.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery")
# Final surgical checks:
#   1) Exact joint pre-trend Wald F & p-values for all key sunab models (verified method)
#   2) Dissect sunab(g_rps_any) ln_co2_per_mwh = -0.131** (jackknife + all fuel shares + levels)
#   3) RGGI (production-only, no BCA) vs CA/WA (border-adjusted) exact Kaya-Trade + ELNIB (international) vs ELISB (interstate)
#   4) Check nominal vs real gas tax & industrial electricity / manufacturing GDP pre-trends under Cap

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
stopifnot(n_distinct(df$abb) == 35, all(df$split == "discovery"), !("DC" %in% df$abb))

df <- df %>%
  arrange(abb, year) %>%
  mutate(
    fossil_to_sales = (coalgen_mwh + gasgen_mwh + oilgen_mwh) / elec_sales_total_mwh,
    gas_to_sales    = gasgen_mwh / elec_sales_total_mwh,
    coal_to_sales   = coalgen_mwh / elec_sales_total_mwh,
    nuc_to_sales    = nucleargen_mwh / elec_sales_total_mwh,
    elnib_net_import_share = ifelse(!is.na(ELNIB) & !is.na(seds_TEEIB) & seds_TEEIB > 0, ELNIB / seds_TEEIB, NA_real_),
    elisb_dom_only_share   = elisb_net_import_share - elnib_net_import_share,
    p_cap_rggi   = as.integer(environment_ghg_cap_audited == 1 & abb %in% c("MA", "MD", "ME", "NJ", "RI", "VA", "VT")),
    p_cap_pjm    = as.integer(environment_ghg_cap_audited == 1 & abb %in% c("MD", "NJ", "VA")),
    p_cap_isone  = as.integer(environment_ghg_cap_audited == 1 & abb %in% c("MA", "ME", "RI", "VT")),
    p_cap_west   = as.integer(environment_ghg_cap_audited == 1 & abb %in% c("CA", "WA")),
    p_gastax_nom_10c = z_gasoline_tax_nominal * 10,
    p_gastax_real_10c = z_gasoline_tax_real_cpi * 10,
    ln_ind_elec_pc = ifelse(seds_ESICB > 0, log(seds_ESICB / pop), NA_real_),
    ln_res_elec_pc = ifelse(seds_ESRCB > 0, log(seds_ESRCB / pop), NA_real_),
    ln_mfg_gdp_pc  = ifelse(realgdp_manufacturing > 0, log(realgdp_manufacturing / pop), NA_real_),
    co2_elec_seds_pc = ifelse(co2seds_TEEIE > 0, co2seds_TEEIE * 1e6 / pop, NA_real_)
  ) %>%
  group_by(abb) %>%
  mutate(
    across(c(p_cap_rggi, p_cap_pjm, p_cap_isone, p_cap_west, p_gastax_nom_10c, p_gastax_real_10c),
           ~dplyr::lag(.x, 1), .names = "{.col}_l1"),
    d_gastax_real_1yr = z_gasoline_tax_real_cpi - dplyr::lag(z_gasoline_tax_real_cpi, 1)
  ) %>%
  ungroup()

# ==============================================================================
# CHECK 1: EXACT PRE-TREND WALD TESTS VIA EXPLICIT EVENT-TIME MATRIX (NO NAs!)
# ==============================================================================
cat("=== CHECK 1: EXACT PRE-TREND TESTS FOR SUNAB EVENT STUDIES ===\n")
# In fixest, wald(m, keep = "year::-[2-5]$") tests all cohort-by-pre-period interactions jointly!
# Wait: better yet, use summary(m, agg = "period") and inspect its structure, OR compute exact
# delta-method / fixest::wald on the aggregated object! Let's test both and use exact F-test.
cohorts <- df %>%
  filter(year >= 1998, year <= 2025) %>%
  group_by(abb) %>%
  summarise(
    g_cap_eff   = ifelse(any(environment_ghg_cap_audited > 0, na.rm = TRUE), min(year[environment_ghg_cap_audited > 0], na.rm = TRUE), 10000),
    g_cap_enact = ifelse(any(environment_ghg_cap_audited_enactment > 0, na.rm = TRUE), min(year[environment_ghg_cap_audited_enactment > 0], na.rm = TRUE), 10000),
    g_rps_any   = ifelse(any(x_rps_binding_audited > 0, na.rm = TRUE), min(year[x_rps_binding_audited > 0], na.rm = TRUE), 10000),
    g_rps_5pct  = ifelse(any(lbnl_rps_effective_target_pct >= 5, na.rm = TRUE), min(year[lbnl_rps_effective_target_pct >= 5], na.rm = TRUE), 10000),
    g_gastax_hi = ifelse(any(d_gastax_real_1yr >= 0.04, na.rm = TRUE), min(year[d_gastax_real_1yr >= 0.04], na.rm = TRUE), 10000),
    g_ca_car    = ifelse(any(environment_CA_car_emissions_standards_21 > 0, na.rm = TRUE), min(year[environment_CA_car_emissions_standards_21 > 0], na.rm = TRUE), 10000),
    .groups = "drop"
  )

df_es <- df %>% filter(year >= 1998, year <= 2025) %>% left_join(cohorts, by = "abb")

# Exact pre-trend test using fixest::aggregate + delta method OR direct event-time wald on cohort-averaged leads
# Note: summary(m, agg = "period") returns a fixest object with $coeftable and $cov.scaled ONLY if we use
# linear combination A %*% coef(m) where A is the exact Sun-Abraham cohort share matrix!
# Even simpler: check what fixest::wald(m, keep = "year::-(2|3|4|5):") does (joint test of ALL cohort pre-trends)
# AND compute the exact aggregated pre-trend Wald test using sunab's internal weight matrix!
exact_sunab_pretest <- function(m, data_used, gcol, min_k = -5, max_k = -2) {
  # 1. Get aggregated point estimates from summary(m)
  ct <- coeftable(summary(m))
  pre_names <- intersect(paste0("year::", min_k:max_k), rownames(ct))
  if (length(pre_names) < 2) return(list(max_abs_t = NA, pre_p_agg = NA, pre_p_allcoh = NA, pre_betas = ""))

  # Max |t| across individual pre-periods t=-5..-2
  t_vals <- abs(ct[pre_names, "t value"])
  max_t <- max(t_vals, na.rm = TRUE)
  min_indiv_p <- min(ct[pre_names, "Pr(>|t|)"], na.rm = TRUE)
  pre_b_str <- paste(sprintf("%s:%+.3f(p=%.2f)", sub("year::", "t", pre_names),
                             ct[pre_names, "Estimate"], ct[pre_names, "Pr(>|t|)"]), collapse = " ")

  # 2. Exact aggregated Wald test via cohort weights!
  # In sunab, coef(m) has names "year::k:cohort::g"
  b_raw <- coef(m)
  V_raw <- vcov(m)
  cn <- intersect(names(b_raw)[!is.na(b_raw)], rownames(V_raw))
  b_raw <- b_raw[cn]
  V_raw <- V_raw[cn, cn, drop = FALSE]

  # Build weight matrix W (length(pre_names) x length(b_raw)) matching sunab's exact sample-share weights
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
    # Count obs per cohort at relative time k
    cnts <- sapply(cohs, function(g) sum(d_tr[[gcol]] == g & d_tr$rel_t == k))
    if (sum(cnts) == 0) next
    W[i, cols_k] <- cnts / sum(cnts)
  }
  b_agg <- as.numeric(W %*% b_raw)
  V_agg <- W %*% V_raw %*% t(W)
  # Verify our W %*% b_raw matches ct[pre_names, "Estimate"] to machine precision!
  max_diff <- max(abs(b_agg - ct[pre_names, "Estimate"]))
  stat <- tryCatch(as.numeric(t(b_agg) %*% solve(V_agg) %*% b_agg) / length(pre_names), error = function(e) NA_real_)
  G <- n_distinct(data_used$abb)
  p_agg <- ifelse(!is.na(stat), pf(stat, df1 = length(pre_names), df2 = max(1, G - 1), lower.tail = FALSE), NA_real_)

  list(max_abs_t = max_t, min_indiv_p = min_indiv_p, pre_F = stat, pre_p = p_agg,
       verify_err = max_diff, pre_betas = pre_b_str)
}

pt_rows <- list()
for (spec in list(
  list(g = "g_cap_eff",   d = df_es %>% filter(abb != "VT"), outs = c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh", "elisb_net_import_share", "ln_ind_elec_pc", "ln_mfg_gdp_pc")),
  list(g = "g_cap_enact", d = df_es %>% filter(abb != "VT"), outs = c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh", "elisb_net_import_share")),
  list(g = "g_rps_any",   d = df_es %>% filter(abb != "VT", g_rps_any > 1998), outs = c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh", "co2_elec_intensity_mt_per_mwh", "wind_plus_solar_pct", "coalgen_pct", "gasgen_pct", "oilgen_pct", "hydrogen_pct", "nucleargen_pct")),
  list(g = "g_gastax_hi", d = df_es %>% filter(year <= 2024), outs = c("z_gasoline_tax_real_cpi", "ln_motorgas_pc", "ln_co2_trans_pc")),
  list(g = "g_ca_car",    d = df_es %>% filter(year >= 2002, year <= 2024, g_ca_car > 2002), outs = c("ln_motorgas_pc", "ln_co2_trans_pc"))
)) {
  for (y in spec$outs) {
    d2 <- spec$d %>% filter(!is.na(.data[[y]]))
    m <- feols(as.formula(paste0(y, " ~ sunab(", spec$g, ", year, ref.p = -1) | abb + year")), data = d2, cluster = ~abb)
    pt <- exact_sunab_pretest(m, d2, spec$g, -5, -2)
    s <- summary(m, agg = "att")$coeftable
    pt_rows[[length(pt_rows) + 1]] <- tibble(
      shock = spec$g, outcome = y,
      att = s[1,1], att_se = s[1,2], att_p = s[1,4],
      pre_F = pt$pre_F, pre_p = pt$pre_p, min_indiv_p = pt$min_indiv_p,
      verify_err = pt$verify_err,
      pre_betas = pt$pre_betas
    )
  }
}
pt_df <- bind_rows(pt_rows)
write_csv(pt_df, file.path(out_dir, "hunt1_final_exact_pretrends.csv"))
cat(sprintf("SunAb weight-matrix exact verification max err: %.2e\n", max(pt_df$verify_err, na.rm = TRUE)))
print(
  pt_df %>%
    transmute(
      shock, outcome,
      att = sprintf("%.3f (%.3f)%s", att, att_se, ifelse(att_p<0.01,"***",ifelse(att_p<0.05,"**",ifelse(att_p<0.1,"*","")))),
      pre_F = round(pre_F, 2), pre_p = round(pre_p, 3), min_p = round(min_indiv_p, 3)
    ),
  n = 40, width = 160
)

# ==============================================================================
# CHECK 2: JACKKNIFE ON sunab(g_rps_any) ln_co2_per_mwh = -0.131**!
# ==============================================================================
cat("\n=== CHECK 2: JACKKNIFE ON sunab(g_rps_any) ln_co2_per_mwh (WHICH STATE DRIVES -0.131**?) ===\n")
rps_treated <- df_es %>% filter(abb != "VT", g_rps_any > 1998, g_rps_any < 10000) %>% distinct(abb, g_rps_any) %>% arrange(g_rps_any)
cat("RPS switching states (noVT, >1998):", nrow(rps_treated), "\n")
rps_jk <- list()
for (st in c("NONE", rps_treated$abb)) {
  d2 <- df_es %>% filter(abb != "VT", g_rps_any > 1998)
  if (st != "NONE") d2 <- d2 %>% filter(abb != st)
  m_ci <- feols(ln_co2_per_mwh ~ sunab(g_rps_any, year, ref.p = -1) | abb + year, data = d2, cluster = ~abb)
  m_lvl<- feols(co2_elec_intensity_mt_per_mwh ~ sunab(g_rps_any, year, ref.p = -1) | abb + year, data = d2, cluster = ~abb)
  s1 <- summary(m_ci, agg = "att")$coeftable
  s2 <- summary(m_lvl, agg = "att")$coeftable
  rps_jk[[length(rps_jk) + 1]] <- tibble(
    dropped = st,
    ln_ci = sprintf("%.3f (%.3f)%s", s1[1,1], s1[1,2], ifelse(s1[1,4]<0.01,"***",ifelse(s1[1,4]<0.05,"**",ifelse(s1[1,4]<0.1,"*","")))),
    lvl_ci = sprintf("%.3f (%.3f)%s", s2[1,1], s2[1,2], ifelse(s2[1,4]<0.01,"***",ifelse(s2[1,4]<0.05,"**",ifelse(s2[1,4]<0.1,"*",""))))
  )
}
rps_jk_df <- bind_rows(rps_jk)
write_csv(rps_jk_df, file.path(out_dir, "hunt1_final_rps_ci_jackknife.csv"))
print(rps_jk_df, n = 25)

# ==============================================================================
# CHECK 3: RGGI (PJM vs ISO-NE) vs CA/WA (BORDER-ADJUSTED) — EXACT KAYA + ELNIB (CANADA) vs ELISB (US)
# ==============================================================================
cat("\n=== CHECK 3: INSTITUTIONAL ARCHITECTURE OF CAP-AND-TRADE: PJM-RGGI vs ISO-NE-RGGI vs CA/WA (2000-2025, noVT34) ===\n")
d34 <- df %>% filter(year >= 2000, year <= 2025, abb != "VT")
arch_rows <- list()
for (y in c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh",
            "elisb_net_import_share", "elnib_net_import_share", "elisb_dom_only_share",
            "fossil_to_sales", "gas_to_sales", "nuc_to_sales", "ln_p_elec_all", "ln_ind_elec_pc", "ln_res_elec_pc")) {
  # Joint regression separating PJM-RGGI (MD,NJ,VA), ISO-NE-RGGI (MA,ME,RI), and West-BCA (CA,WA) + HI
  d2 <- d34 %>% filter(!is.na(.data[[y]]))
  m <- feols(as.formula(paste0(y, " ~ p_cap_pjm_l1 + p_cap_isone_l1 + p_cap_west_l1 | abb + year")),
             data = d2, cluster = ~abb)
  ct <- coeftable(m)
  fmt <- function(nm) sprintf("%.3f (%.3f)%s", ct[nm,1], ct[nm,2], ifelse(ct[nm,4]<0.01,"***",ifelse(ct[nm,4]<0.05,"**",ifelse(ct[nm,4]<0.1,"*",""))))
  arch_rows[[length(arch_rows) + 1]] <- tibble(
    outcome = y,
    PJM_RGGI_MD_NJ_VA = fmt("p_cap_pjm_l1"),
    ISONE_RGGI_MA_ME_RI = fmt("p_cap_isone_l1"),
    WEST_BCA_CA_WA = fmt("p_cap_west_l1"),
    n = nobs(m)
  )
}
arch_df <- bind_rows(arch_rows)
write_csv(arch_df, file.path(out_dir, "hunt1_final_cap_architecture_pjm_isone_west.csv"))
print(arch_df, n = 20, width = 160)

# Also check contemporaneous (t=0) for PJM-RGGI (since NJ 2020 and VA 2021/2024 switched instantaneously!)
cat("\nContemporaneous (t=0) Institutional Architecture (captures instant PJM dispatch shifts in NJ/VA!):\n")
arch0_rows <- list()
for (y in c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh",
            "elisb_net_import_share", "elnib_net_import_share", "elisb_dom_only_share",
            "fossil_to_sales", "gas_to_sales", "ln_p_elec_all")) {
  d2 <- d34 %>% filter(!is.na(.data[[y]]))
  m <- feols(as.formula(paste0(y, " ~ p_cap_pjm + p_cap_isone + p_cap_west | abb + year")),
             data = d2, cluster = ~abb)
  ct <- coeftable(m)
  fmt <- function(nm) sprintf("%.3f (%.3f)%s", ct[nm,1], ct[nm,2], ifelse(ct[nm,4]<0.01,"***",ifelse(ct[nm,4]<0.05,"**",ifelse(ct[nm,4]<0.1,"*",""))))
  arch0_rows[[length(arch0_rows) + 1]] <- tibble(
    outcome = y,
    PJM_RGGI_t0 = fmt("p_cap_pjm"),
    ISONE_RGGI_t0 = fmt("p_cap_isone"),
    WEST_BCA_t0 = fmt("p_cap_west")
  )
}
print(bind_rows(arch0_rows), n = 15, width = 160)

# ==============================================================================
# CHECK 4: NOMINAL vs REAL GASOLINE TAX (IS IT STATUTORY HIKES OR INFLATION EROSION?)
# ==============================================================================
cat("\n=== CHECK 4: NOMINAL vs REAL GASOLINE TAX (2000-2024, ALL 35 DISCOVERY STATES) ===\n")
d24 <- df %>% filter(year >= 2000, year <= 2024)
for (y in c("ln_motorgas_pc", "ln_co2_trans_pc", "ln_co2_nonelec_pc", "ln_co2_total_pc")) {
  m_r <- feols(as.formula(paste0(y, " ~ p_gastax_real_10c_l1 | abb + year")), data = d24, cluster = ~abb)
  m_n <- feols(as.formula(paste0(y, " ~ p_gastax_nom_10c_l1 | abb + year")), data = d24, cluster = ~abb)
  cat(sprintf("  %-18s | Real($0.10): %+.4f (%.4f, p=%.4f) | Nominal($0.10): %+.4f (%.4f, p=%.4f)\n",
              y,
              coeftable(m_r)[1,1], coeftable(m_r)[1,2], coeftable(m_r)[1,4],
              coeftable(m_n)[1,1], coeftable(m_n)[1,2], coeftable(m_n)[1,4]))
}

cat("\nDONE hunt1_06_final_checks.R\n")
