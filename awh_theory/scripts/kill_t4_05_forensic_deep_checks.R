#!/usr/bin/env Rscript
# kill_t4_05_forensic_deep_checks.R
# Surgical forensic follow-up checks closing every open loop from Scripts 1-4:
#   1) Exact sunab pre-trend Wald F & p-values (fixing the exact_sunab_pretest bug!)
#   2) Arm 1: Bounded net-import share (1 - gen_to_sales & ELISB/(TEEIB+ELISB)) + DE/MA sensitivity
#      + Sub-pool LP-DiD (PJM-RGGI vs ISO-NE-RGGI vs NYISO) + NJ/VA 1-yr reversal magnitudes
#   3) Arm 3A: Exact 1,000-rep Monte Carlo Nickell-bias proof for d_gastax_nom / hike_5c ~ real_gt_l1 | abb + year
#      + Frailty-adjusted Year-FE-only test on ever-hikers + exogenous CPI-erosion check
#   4) Arm 3B: Holdout 15 state-by-state gas tax audit + Motor Gasoline vs Non-Gasoline (Diesel/Jet) Transport CO2
#      + CA Car Standards full dynamic path (t=-5..+8), LP-DiD, & GasTax + CA_Car horse-race!

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
})

set.seed(20260405)
wd <- getwd()
out_dir <- file.path(wd, "awh_theory/outputs")

panel <- readRDS(file.path(wd, "awh_theory/data/theory_panel_1998_2026.rds"))
df50 <- panel %>%
  filter(split != "dc_special") %>%
  arrange(abb, year) %>%
  mutate(
    rggi_states_all = abb %in% c("CT","DE","MA","MD","ME","NH","NJ","NY","RI","VA","VT"),
    pjm_rggi_st     = abb %in% c("DE","MD","NJ","VA"),
    isone_rggi_st   = abb %in% c("CT","MA","ME","NH","RI","VT"),
    west_bca_st     = abb %in% c("CA","WA"),
    p_cap_rggi      = as.integer(environment_ghg_cap_audited == 1 & rggi_states_all),
    p_cap_pjm       = as.integer(environment_ghg_cap_audited == 1 & pjm_rggi_st),
    p_cap_isone     = as.integer(environment_ghg_cap_audited == 1 & isone_rggi_st),
    p_cap_west      = as.integer(environment_ghg_cap_audited == 1 & west_bca_st),
    p_cap_rggi2009  = case_when(
      abb %in% c("MA","NH") & year %in% 2006:2008 ~ 0L,
      rggi_states_all ~ as.integer(environment_ghg_cap_audited),
      TRUE ~ 0L
    ),
    # Bounded net-import shares (no denominator blow-up when gen -> 0 like DE!)
    net_imp_gen_share  = 1 - gen_to_sales,
    elisb_bounded_sh   = ifelse(!is.na(ELISB) & !is.na(seds_TEEIB) & (seds_TEEIB + ELISB) > 0,
                                ELISB / (seds_TEEIB + ELISB), NA_real_),
    gas_to_sales    = gasgen_mwh / elec_sales_total_mwh,
    coal_to_sales   = coalgen_mwh / elec_sales_total_mwh,
    nuc_to_sales    = nucleargen_mwh / elec_sales_total_mwh,
    # Transport fuel breakdown: Motor Gasoline CO2 (MMACE) vs Non-MotorGas Transport CO2 (Diesel + Jet + Marine!)
    co2_mgas_pc     = ifelse(!is.na(co2seds_MMACE) & co2seds_MMACE > 0, co2seds_MMACE * 1e6 / pop, NA_real_),
    co2_nonmgas_tr_pc = ifelse(!is.na(co2seds_TEACE) & !is.na(co2seds_MMACE) & (co2seds_TEACE - co2seds_MMACE) > 0,
                               (co2seds_TEACE - co2seds_MMACE) * 1e6 / pop, NA_real_),
    ln_co2_mgas_pc  = log(co2_mgas_pc),
    ln_co2_nonmgas_tr_pc = log(co2_nonmgas_tr_pc),
    ln_diesel_pc    = ifelse(!is.na(seds_DFACB) & seds_DFACB > 0, log(seds_DFACB / pop), NA_real_),
    cpi_factor_2024 = ifelse(!is.na(electricityprice_nominal) & electricityprice_nominal > 0,
                             electricityprice_real2024 / electricityprice_nominal, NA_real_),
    p_motorgas_real = seds_MGACD * cpi_factor_2024,
    ln_p_motorgas_real = ifelse(!is.na(p_motorgas_real) & p_motorgas_real > 0, log(p_motorgas_real), NA_real_),
    ln_gastax_nom   = ifelse(z_gasoline_tax_nominal > 0, log(z_gasoline_tax_nominal), NA_real_),
    p_gt_real_10c   = z_gasoline_tax_real_cpi * 10,
    ca_car_base     = ifelse(year < 2002 & is.na(environment_CA_car_emissions_standards_21), 0, environment_CA_car_emissions_standards_21),
    gas_dec_bin2    = as.integer(w4_gas_decoupling_21 >= 2)
  ) %>%
  group_by(abb) %>%
  mutate(
    across(c(p_cap_rggi, p_cap_pjm, p_cap_isone, p_cap_west, ln_gastax_nom, p_gt_real_10c, ca_car_base, gas_dec_bin2),
           ~dplyr::lag(.x, 1), .names = "{.col}_l1"),
    real_gt_l1 = dplyr::lag(z_gasoline_tax_real_cpi, 1),
    hike_5c    = as.integer(!is.na(d_gastax_nom) & d_gastax_nom >= 0.05),
    hike_2c    = as.integer(!is.na(d_gastax_nom) & d_gastax_nom >= 0.02),
    ev_nom5    = as.integer(year >= 2000 & !is.na(d_gastax_nom) & d_gastax_nom >= 0.05),
    ev_real4   = as.integer(year >= 2000 & !is.na(d_gastax_real) & d_gastax_real >= 0.04)
  ) %>%
  ungroup()

# ==============================================================================
# CHECK 1: EXACT SUNAB PRE-TREND WALD F & p-VALUES (PROPERLY USING summary(m)$cov.scaled!)
# ==============================================================================
cat("=== CHECK 1: EXACT SUNAB PRE-TREND WALD F & p-VALUES (NO NAs!) ===\n")
# First check what summary(m) returns for sunab!
test_cohs <- df50 %>% filter(year <= 2025, abb != "VT", !(abb %in% c("CA","WA","HI"))) %>%
  group_by(abb) %>%
  mutate(g_rggi = ifelse(any(p_cap_rggi > 0), min(year[p_cap_rggi > 0]), 10000)) %>%
  ungroup()
m_tst <- feols(ln_gen_to_sales ~ sunab(g_rggi, year, ref.p = -1) | abb + year, data = test_cohs, cluster = ~abb)
ms_tst <- summary(m_tst)
cat("summary(m) rownames sample:", paste(head(rownames(coeftable(ms_tst)), 8), collapse = ", "), "\n")
cat("cov.scaled dim:", paste(dim(ms_tst$cov.scaled), collapse = "x"), "\n")

exact_pre_wald <- function(m, data_used, gcol, min_k = -5, max_k = -2) {
  ms <- summary(m)
  ct <- coeftable(ms)
  pre_cn <- intersect(paste0("year::", min_k:max_k), rownames(ct))
  if (length(pre_cn) < 2) return(list(pre_F = NA_real_, pre_p = NA_real_, min_p = NA_real_, ver_err = NA_real_, betas = ""))

  # Unaggregated cohort x rel_t coefficients and cluster-robust VCOV from fixest!
  b_raw <- m$coefficients
  V_raw <- ms$cov.scaled
  cn <- intersect(names(b_raw)[!is.na(b_raw)], rownames(V_raw))
  b_raw <- b_raw[cn]
  V_raw <- V_raw[cn, cn, drop = FALSE]

  # Build exact Sun-Abraham sample-share weight matrix W
  d_tr <- data_used %>% filter(.data[[gcol]] < 10000) %>% mutate(rel_t = year - .data[[gcol]])
  W <- matrix(0, nrow = length(pre_cn), ncol = length(b_raw))
  rownames(W) <- pre_cn
  colnames(W) <- cn
  for (i in seq_along(pre_cn)) {
    k <- as.integer(sub("year::", "", pre_cn[i]))
    cols_k <- grep(paste0("^year::", k, ":cohort::"), cn, value = TRUE)
    if (length(cols_k) == 0) next
    cohs <- as.integer(sub(".*cohort::", "", cols_k))
    cnts <- sapply(cohs, function(g) sum(d_tr[[gcol]] == g & d_tr$rel_t == k))
    if (sum(cnts) == 0) next
    W[i, cols_k] <- cnts / sum(cnts)
  }
  b_agg <- as.numeric(W %*% b_raw)
  V_agg <- W %*% V_raw %*% t(W)
  ver_err <- max(abs(b_agg - ct[pre_cn, "Estimate"]), abs(sqrt(diag(V_agg)) - ct[pre_cn, "Std. Error"]))
  Fstat <- tryCatch(as.numeric(t(b_agg) %*% solve(V_agg) %*% b_agg) / length(pre_cn), error = function(e) NA_real_)
  G <- n_distinct(data_used$abb)
  pval <- ifelse(!is.na(Fstat), pf(Fstat, df1 = length(pre_cn), df2 = max(1, G - 1), lower.tail = FALSE), NA_real_)
  bstr <- paste(sprintf("%s:%+.3f(p=%.2f)", sub("year::","t",pre_cn), ct[pre_cn, "Estimate"], ct[pre_cn, "Pr(>|t|)"]), collapse = " ")
  list(pre_F = Fstat, pre_p = pval, min_p = min(ct[pre_cn, "Pr(>|t|)"]), ver_err = ver_err, betas = bstr)
}

# Run across ALL key sunab models (Arm 1 + Arm 3B)!
cohs50 <- df50 %>%
  filter(year >= 1998, year <= 2025) %>%
  group_by(abb) %>%
  summarise(
    g_rggi     = ifelse(any(p_cap_rggi > 0), min(year[p_cap_rggi > 0]), 10000),
    g_rggi09   = ifelse(any(p_cap_rggi2009 > 0), min(year[p_cap_rggi2009 > 0]), 10000),
    g_west     = ifelse(any(p_cap_west > 0), min(year[p_cap_west > 0]), 10000),
    g_rps      = ifelse(any(x_rps_binding_audited > 0), min(year[x_rps_binding_audited > 0]), 10000),
    g_nom5     = ifelse(any(ev_nom5 == 1 & year <= 2024), min(year[ev_nom5 == 1 & year <= 2024]), 10000),
    g_real4    = ifelse(any(ev_real4 == 1 & year <= 2024), min(year[ev_real4 == 1 & year <= 2024]), 10000),
    g_ca_car   = ifelse(any(ca_car_base == 1 & year >= 2002 & year <= 2024), min(year[ca_car_base == 1 & year >= 2002 & year <= 2024]), 10000),
    g_gdec     = ifelse(any(gas_dec_bin2 == 1 & year <= 2024), min(year[gas_dec_bin2 == 1 & year <= 2024]), 10000),
    .groups = "drop"
  )
d_es50 <- df50 %>% filter(year >= 1998, year <= 2025) %>% left_join(cohs50, by = "abb")

wald_specs <- list(
  list(lbl="Arm1_RGGI_Disc34",    g="g_rggi",   d=d_es50 %>% filter(split=="discovery", abb!="VT", !(abb %in% c("CA","WA","HI"))),
       ys=c("ln_co2_elec_pc","ln_sales_pc","ln_gen_to_sales","ln_co2_per_mwh","elisb_net_import_share","elisb_bounded_sh","ln_p_elec_all")),
  list(lbl="Arm1_RGGI_Holdout15", g="g_rggi",   d=d_es50 %>% filter(split=="holdout"),
       ys=c("ln_co2_elec_pc","ln_sales_pc","ln_gen_to_sales","ln_co2_per_mwh","elisb_net_import_share","elisb_bounded_sh","ln_p_elec_all")),
  list(lbl="Arm1_RGGI_Full49",    g="g_rggi",   d=d_es50 %>% filter(abb!="VT", !(abb %in% c("CA","WA","HI"))),
       ys=c("ln_co2_elec_pc","ln_sales_pc","ln_gen_to_sales","ln_co2_per_mwh","elisb_net_import_share","elisb_bounded_sh","ln_p_elec_all")),
  list(lbl="Arm1_RGGI09_Full49",  g="g_rggi09", d=d_es50 %>% filter(abb!="VT", !(abb %in% c("CA","WA","HI"))),
       ys=c("ln_co2_elec_pc","ln_gen_to_sales","elisb_net_import_share","elisb_bounded_sh","ln_p_elec_all")),
  list(lbl="Arm1_WestBCA_Full49", g="g_west",   d=d_es50 %>% filter(abb!="VT", !rggi_states_all, abb!="HI"),
       ys=c("ln_co2_elec_pc","ln_sales_pc","ln_gen_to_sales","ln_p_elec_all")),
  list(lbl="Arm1_RPS_Full49",     g="g_rps",    d=d_es50 %>% filter(abb!="VT", g_rps > 1998),
       ys=c("ln_co2_elec_pc","ln_sales_pc","ln_gen_to_sales","ln_co2_per_mwh","ln_p_elec_all")),
  list(lbl="Arm3B_Nom5c_Full50",  g="g_nom5",   d=d_es50 %>% filter(year <= 2024),
       ys=c("ln_p_motorgas_real","ln_motorgas_pc","ln_co2_trans_pc","ln_co2_total_pc","ln_co2_bldg_pc")),
  list(lbl="Arm3B_Real4c_Full50", g="g_real4",  d=d_es50 %>% filter(year <= 2024),
       ys=c("ln_p_motorgas_real","ln_motorgas_pc","ln_co2_trans_pc","ln_co2_total_pc")),
  list(lbl="Arm3B_CACar_Full50",  g="g_ca_car", d=d_es50 %>% filter(year >= 2002, year <= 2024, g_ca_car > 2002),
       ys=c("ln_motorgas_pc","ln_co2_trans_pc","ln_co2_mgas_pc","ln_co2_nonmgas_tr_pc","ln_co2_total_pc")),
  list(lbl="Arm3B_GasDec_Full50", g="g_gdec",   d=d_es50 %>% filter(year <= 2024, g_gdec > 1998),
       ys=c("ln_co2_res_pc","ln_co2_bldg_pc","ln_co2_total_pc"))
)

w_rows <- list()
for (sp in wald_specs) {
  for (y in sp$ys) {
    d2 <- sp$d %>% filter(!is.na(.data[[y]]))
    m <- feols(as.formula(paste0(y, " ~ sunab(", sp$g, ", year, ref.p = -1) | abb + year")), data = d2, cluster = ~abb)
    s <- summary(m, agg = "att")$coeftable
    pw <- exact_pre_wald(m, d2, sp$g, -5, -2)
    w_rows[[length(w_rows)+1]] <- tibble(
      spec = sp$lbl, outcome = y, att = s[1,1], se = s[1,2], pval = s[1,4],
      pre_F = pw$pre_F, pre_p = pw$pre_p, min_indiv_pre_p = pw$min_p, ver_err = pw$ver_err, pre_betas = pw$betas
    )
  }
}
w_df <- bind_rows(w_rows)
write_csv(w_df, file.path(out_dir, "kill_t4_forensic_exact_sunab_wald.csv"))
print(
  w_df %>%
    mutate(att_s = sprintf("%+.3f (%.3f)%s", att, se, ifelse(pval<0.01,"***",ifelse(pval<0.05,"**",ifelse(pval<0.1,"*","")))),
           pre_F = round(pre_F, 2), pre_p = round(pre_p, 4), min_p = round(min_indiv_pre_p, 4)) %>%
    select(spec, outcome, att_s, pre_F, pre_p, min_p),
  n = 60, width = 180
)

# ==============================================================================
# CHECK 2: ARM 1 — BOUNDED IMPORT SHARE + SUB-POOL LP-DiD (PJM vs ISO-NE vs NYISO) + NJ/VA REVERSALS
# ==============================================================================
cat("\n=== CHECK 2A: BOUNDED NET-IMPORT SHARE vs UNBOUNDED ELISB (DE DENOMINATOR BLOW-UP CHECK!) ===\n")
d49 <- df50 %>% filter(year >= 2000, year <= 2025, abb != "VT", !(abb %in% c("CA","WA","HI")))
imp_rows <- list()
for (drop_st in c("NONE", "DE", "MA", "CT", "DE_and_MA")) {
  ds <- d49
  if (drop_st %in% c("DE","MA","CT")) ds <- ds %>% filter(abb != drop_st)
  if (drop_st == "DE_and_MA") ds <- ds %>% filter(!(abb %in% c("DE","MA")))
  for (y in c("ln_gen_to_sales", "net_imp_gen_share", "elisb_bounded_sh", "elisb_net_import_share")) {
    m <- feols(as.formula(paste0(y, " ~ p_cap_rggi_l1 | abb + year")), data = ds %>% filter(!is.na(.data[[y]])), cluster = ~abb)
    ct <- coeftable(m)
    imp_rows[[length(imp_rows)+1]] <- tibble(dropped = drop_st, outcome = y, beta = ct[1,1], se = ct[1,2], pval = ct[1,4])
  }
}
imp_df <- bind_rows(imp_rows)
write_csv(imp_df, file.path(out_dir, "kill_t4_forensic_arm1_bounded_imports.csv"))
print(
  imp_df %>%
    mutate(cell = sprintf("%+.3f (%.3f)%s", beta, se, ifelse(pval<0.01,"***",ifelse(pval<0.05,"**",ifelse(pval<0.1,"*",""))))) %>%
    select(dropped, outcome, cell) %>%
    pivot_wider(names_from = outcome, values_from = cell),
  width = 180
)

cat("\n=== CHECK 2B: SUB-POOL LP-DiD (PJM-RGGI [DE,MD,NJ,VA] vs ISO-NE-RGGI [CT,MA,ME,NH,RI]) ON FULL 49 ===\n")
run_lpdid <- function(data, treat_var, y_var, horizons = c(-4, -2, 0, 2, 4, 6, 8)) {
  d <- data %>% arrange(abb, year) %>% group_by(abb) %>%
    mutate(D = as.integer(.data[[treat_var]] > 0), D_lag1 = dplyr::lag(D, 1),
           onset = as.integer(D == 1 & D_lag1 == 0), ever_D = cummax(replace_na(D, 0)),
           y_lag1 = dplyr::lag(.data[[y_var]], 1)) %>% ungroup()
  bind_rows(lapply(horizons, function(h) {
    dh <- d %>% group_by(abb) %>%
      mutate(y_lead = if (h >= 0) dplyr::lead(.data[[y_var]], h) else dplyr::lag(.data[[y_var]], -h),
             dy = y_lead - y_lag1,
             D_max = if (h >= 0) sapply(seq_along(D), function(i) max(D[i:min(length(D), i+h)], na.rm=TRUE)) else D,
             D_stay = if (h >= 0) sapply(seq_along(D), function(i) min(D[i:min(length(D), i+h)], na.rm=TRUE)) else 1L) %>%
      ungroup() %>%
      filter(!is.na(dy), !is.na(onset), (onset == 1 & D_stay == 1) | (ever_D == 0 & D_max == 0))
    if (sum(dh$onset == 1) < 2) return(NULL)
    m <- feols(dy ~ onset | year, data = dh, cluster = ~abb)
    ct <- coeftable(m)
    tibble(h = as.integer(h), beta = ct["onset",1], se = ct["onset",2], pval = ct["onset",4], n_tr = sum(dh$onset == 1))
  }))
}

d49_all <- df50 %>% filter(year >= 1998, year <= 2025, abb != "VT", !(abb %in% c("CA","WA","HI")))
sub_lp <- bind_rows(lapply(list(
  list(tag="PJM_RGGI_4st",   d=d49_all %>% filter(!isone_rggi_st, abb != "NY"), tv="p_cap_pjm"),
  list(tag="ISONE_RGGI_5st", d=d49_all %>% filter(!pjm_rggi_st,   abb != "NY"), tv="p_cap_isone")
), function(sp) {
  bind_rows(lapply(c("ln_co2_elec_pc","ln_gen_to_sales","ln_co2_per_mwh","elisb_bounded_sh","elisb_net_import_share","gas_to_sales"), function(y) {
    r <- run_lpdid(sp$d, sp$tv, y)
    if (nrow(r) > 0) { r$pool <- sp$tag; r$outcome <- y }
    r
  }))
}))
write_csv(sub_lp, file.path(out_dir, "kill_t4_forensic_arm1_subpool_lpdid.csv"))
print(
  sub_lp %>%
    mutate(cell = sprintf("%+.3f%s", beta, ifelse(pval<0.01,"***",ifelse(pval<0.05,"**",ifelse(pval<0.1,"*",""))))) %>%
    select(pool, outcome, h, cell) %>%
    pivot_wider(names_from = h, values_from = cell, names_prefix = "h"),
  n = 20, width = 180
)

cat("\n=== CHECK 2C: NJ & VA EXACT 1-YEAR REVERSALS vs NON-CAPPED PJM CONTROLS (PA, OH, WV) ===\n")
pjm_ctrl <- df50 %>% filter(abb %in% c("PA","OH","WV")) %>% group_by(year) %>%
  summarise(ctrl_gts = mean(ln_gen_to_sales), ctrl_eli = mean(elisb_bounded_sh), .groups="drop")
rev_chk <- df50 %>% filter(abb %in% c("NJ","VA"), year %in% c(2008:2013, 2019:2025)) %>%
  left_join(pjm_ctrl, by = "year") %>%
  mutate(rel_gts = ln_gen_to_sales - ctrl_gts, rel_eli = elisb_bounded_sh - ctrl_eli) %>%
  select(abb, year, cap = environment_ghg_cap_audited, gts = gen_to_sales, ln_gts = ln_gen_to_sales,
         rel_gts, elisb_bounded_sh, rel_eli, gas_to_sales, nuc_to_sales)
print(rev_chk %>% mutate(across(where(is.numeric) & !matches("year|cap"), ~round(.x, 3))), n = 30, width = 160)

# ==============================================================================
# CHECK 3: ARM 3A — EXACT 1,000-REP MONTE CARLO NICKELL BIAS PROOF + EVER-HIKER FRAILTY CHECK!
# ==============================================================================
cat("\n=== CHECK 3: MONTE CARLO NICKELL BIAS PROOF FOR real_gt_l1 (NULL DGP: PURE CONSTANT HAZARD, ZERO EROSION EFFECT!) ===\n")
# Extract exact CPI series and Year-1999 starting nominal gas taxes for the 50 states
d_mc_base <- df50 %>% filter(year >= 1999, year <= 2020) %>% arrange(abb, year)
cpi_by_yr <- d_mc_base %>% group_by(year) %>%
  summarise(cpi_ratio = median(z_gasoline_tax_nominal / z_gasoline_tax_real_cpi, na.rm = TRUE), .groups = "drop")
# Verify real = nom / cpi_ratio
init_nom99 <- d_mc_base %>% filter(year == 1999) %>% select(abb, nom99 = z_gasoline_tax_nominal)
# Observed empirical hike distribution (1999-2020): p_hike5 = mean(hike_5c), mean jump given hike_5c, plus smaller hikes
obs_hikes <- d_mc_base %>% filter(year >= 2000, !is.na(d_gastax_nom))
p_any_jump <- mean(obs_hikes$d_gastax_nom >= 0.01)
jump_pool  <- obs_hikes$d_gastax_nom[obs_hikes$d_gastax_nom >= 0.01]
cat(sprintf("Empirical jump rate (>=1c): %.3f/yr | >=5c rate: %.3f/yr | Mean jump given >=1c: $%.3f\n",
            p_any_jump, mean(obs_hikes$d_gastax_nom >= 0.05), mean(jump_pool)))

# Observed baseline estimates (State+Year FE AND Year FE only, no covariates, exact match for MC!)
d_obs20 <- df50 %>% filter(year >= 2000, year <= 2020)
m_obs_dn_fe   <- feols(d_gastax_nom ~ real_gt_l1 | abb + year, data = d_obs20, cluster = ~abb)
m_obs_h5_fe   <- feols(hike_5c      ~ real_gt_l1 | abb + year, data = d_obs20, cluster = ~abb)
m_obs_dn_pool <- feols(d_gastax_nom ~ real_gt_l1 | year,       data = d_obs20, cluster = ~abb)
m_obs_h5_pool <- feols(hike_5c      ~ real_gt_l1 | year,       data = d_obs20, cluster = ~abb)

# Simulate 1,000 panels under NULL DGP: every state draws IID jumps from empirical jump_pool with prob p_any_jump
# ZERO dependence on real_gt_l1 or inflation erosion!
B_mc <- 1000
yrs_sim <- 1999:2020
nT <- length(yrs_sim); nS <- nrow(init_nom99)
cpi_vec <- cpi_by_yr$cpi_ratio[match(yrs_sim, cpi_by_yr$year)]

mc_dn_fe <- numeric(B_mc); mc_t_dn_fe <- numeric(B_mc)
mc_h5_fe <- numeric(B_mc); mc_t_h5_fe <- numeric(B_mc)
mc_dn_pl <- numeric(B_mc); mc_h5_pl   <- numeric(B_mc)

# Pre-build index vectors for ultra-fast balanced FWL demeaning
# For Year-only and State+Year FE on 50 x 21 balanced panel (2000-2020):
dd2 <- function(M) sweep(sweep(M, 1, rowMeans(M), "-"), 2, colMeans(M), "-") + mean(M)
dd_yr <- function(M) sweep(M, 2, colMeans(M), "-")

for (b in seq_len(B_mc)) {
  # Simulate nominal tax matrix (nS x nT)
  nom_m <- matrix(0, nrow = nS, ncol = nT)
  nom_m[, 1] <- init_nom99$nom99
  dnom_m <- matrix(0, nrow = nS, ncol = nT)
  for (t in 2:nT) {
    trig <- runif(nS) < p_any_jump
    if (any(trig)) dnom_m[trig, t] <- sample(jump_pool, sum(trig), replace = TRUE)
    nom_m[, t] <- nom_m[, t - 1] + dnom_m[, t]
  }
  real_m <- sweep(nom_m, 2, cpi_vec, "/")
  # Analysis window: columns 2..nT (2000-2020); X = real_m[, 1:(nT-1)], Y1 = dnom_m[, 2:nT], Y2 = (dnom_m[,2:nT] >= 0.05)
  X <- real_m[, 1:(nT - 1)]
  Y1 <- dnom_m[, 2:nT]
  Y2 <- (Y1 >= 0.05) * 1.0

  # State + Year FE exact slopes
  Xd <- dd2(X); Y1d <- dd2(Y1); Y2d <- dd2(Y2)
  denom <- sum(Xd * Xd)
  b1 <- sum(Xd * Y1d) / denom
  b2 <- sum(Xd * Y2d) / denom
  mc_dn_fe[b] <- b1; mc_h5_fe[b] <- b2
  # Cluster-robust SE by state (rows)
  e1 <- Y1d - b1 * Xd; e2 <- Y2d - b2 * Xd
  sc1 <- rowSums(Xd * e1); sc2 <- rowSums(Xd * e2)
  se1 <- sqrt((nS / (nS - 1)) * sum(sc1^2)) / denom
  se2 <- sqrt((nS / (nS - 1)) * sum(sc2^2)) / denom
  mc_t_dn_fe[b] <- b1 / se1; mc_t_h5_fe[b] <- b2 / se2

  # Year FE only exact slopes
  Xy <- dd_yr(X); Y1y <- dd_yr(Y1); Y2y <- dd_yr(Y2)
  den_y <- sum(Xy * Xy)
  mc_dn_pl[b] <- sum(Xy * Y1y) / den_y
  mc_h5_pl[b] <- sum(Xy * Y2y) / den_y
}

mc_summary <- tibble(
  model = c("d_gastax_nom ~ real_gt_l1 | State+Year FE", "hike_5c ~ real_gt_l1 | State+Year FE",
            "d_gastax_nom ~ real_gt_l1 | Year FE Only",  "hike_5c ~ real_gt_l1 | Year FE Only"),
  obs_b = c(coeftable(m_obs_dn_fe)[1,1], coeftable(m_obs_h5_fe)[1,1],
            coeftable(m_obs_dn_pool)[1,1], coeftable(m_obs_h5_pool)[1,1]),
  obs_t = c(coeftable(m_obs_dn_fe)[1,3], coeftable(m_obs_h5_fe)[1,3],
            coeftable(m_obs_dn_pool)[1,3], coeftable(m_obs_h5_pool)[1,3]),
  null_MC_mean_b = c(mean(mc_dn_fe), mean(mc_h5_fe), mean(mc_dn_pl), mean(mc_h5_pl)),
  null_MC_sd_b   = c(sd(mc_dn_fe),   sd(mc_h5_fe),   sd(mc_dn_pl),   sd(mc_h5_pl)),
  null_MC_mean_t = c(mean(mc_t_dn_fe), mean(mc_t_h5_fe), NA_real_, NA_real_),
  null_MC_pct_sig05 = c(100*mean(abs(mc_t_dn_fe) > 2.01), 100*mean(abs(mc_t_h5_fe) > 2.01), NA_real_, NA_real_),
  p_vs_Nickell_null = c(
    mean(mc_dn_fe <= coeftable(m_obs_dn_fe)[1,1]),
    mean(mc_h5_fe <= coeftable(m_obs_h5_fe)[1,1]),
    mean(mc_dn_pl <= coeftable(m_obs_dn_pool)[1,1]),
    mean(mc_h5_pl <= coeftable(m_obs_h5_pool)[1,1])
  )
)
write_csv(mc_summary, file.path(out_dir, "kill_t4_forensic_arm3a_nickell_mc1000.csv"))
print(mc_summary %>% mutate(across(where(is.numeric), ~round(.x, 4))), width = 180)

# Also check FRAILTY test: Restrict to EVER-HIKERS (>=1 hike >=2c in 1999-2020, N=33) with YEAR FE ONLY!
cat("\n--- Frailty Check: Ever-Hikers Only (N=33 states) with Year FE Only (Zero Nickell Bias!) ---\n")
ever_hikers <- df50 %>% filter(year >= 1999, year <= 2020) %>% group_by(abb) %>%
  summarise(eh = any(hike_2c == 1, na.rm=TRUE), .groups="drop") %>% filter(eh) %>% pull(abb)
d_eh <- df50 %>% filter(abb %in% ever_hikers, year >= 2000, year <= 2020)
m_eh_dn <- feols(d_gastax_nom ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature | year, data = d_eh, cluster = ~abb)
m_eh_h5 <- feols(hike_5c      ~ real_gt_l1 + Ideology + UnifiedRep + SplitLegislature | year, data = d_eh, cluster = ~abb)
cat("Ever-Hikers Year-FE-Only (d_gastax_nom ~ real_gt_l1):", sprintf("%+.4f (%.4f, p=%.4f)\n",
    coeftable(m_eh_dn)["real_gt_l1",1], coeftable(m_eh_dn)["real_gt_l1",2], coeftable(m_eh_dn)["real_gt_l1",4]))
cat("Ever-Hikers Year-FE-Only (hike_5c ~ real_gt_l1):     ", sprintf("%+.4f (%.4f, p=%.4f)\n",
    coeftable(m_eh_h5)["real_gt_l1",1], coeftable(m_eh_h5)["real_gt_l1",2], coeftable(m_eh_h5)["real_gt_l1",4]))

# ==============================================================================
# CHECK 4: ARM 3B — HOLDOUT 15 GAS TAX AUDIT + MOTOR GAS vs DIESEL/JET + CA CAR DYNAMIC PATH & HORSERACE
# ==============================================================================
cat("\n=== CHECK 4A: HOLDOUT 15 STATE-BY-STATE GAS TAX & MOTOR GAS CHANGES (2000-2024) ===\n")
h15_gt <- df50 %>% filter(split == "holdout", year %in% c(2000, 2024)) %>%
  select(abb, year, gt_nom = z_gasoline_tax_nominal, gt_real = z_gasoline_tax_real_cpi,
         ln_mgas = ln_motorgas_pc, ln_tr = ln_co2_trans_pc) %>%
  pivot_wider(names_from = year, values_from = -c(abb, year)) %>%
  mutate(d_gt_nom = gt_nom_2024 - gt_nom_2000, d_ln_gt = log(gt_nom_2024/gt_nom_2000),
         d_ln_mgas = ln_mgas_2024 - ln_mgas_2000, d_ln_tr = ln_tr_2024 - ln_tr_2000) %>%
  arrange(desc(d_gt_nom))
write_csv(h15_gt, file.path(out_dir, "kill_t4_forensic_arm3b_holdout15_gastax_states.csv"))
print(h15_gt %>% mutate(across(where(is.numeric), ~round(.x, 3))) %>%
        select(abb, gt_nom_2000, gt_nom_2024, d_gt_nom, d_ln_mgas, d_ln_tr), n = 15, width = 140)

cat("\n=== CHECK 4B: SMOKING-GUN FALSIFICATION — DO GASOLINE TAXES PREDICT NON-GASOLINE TRANSPORT CO2 (DIESEL/JET/MARINE)? ===\n")
d50_24 <- df50 %>% filter(year >= 2000, year <= 2024)
for (xv in c("p_gt_real_10c_l1", "ln_gastax_nom_l1", "ca_car_base_l1")) {
  vals <- sapply(c("ln_motorgas_pc", "ln_co2_mgas_pc", "ln_co2_nonmgas_tr_pc", "ln_diesel_pc", "ln_co2_trans_pc"), function(y) {
    m <- feols(as.formula(paste0(y, " ~ ", xv, " | abb + year")), data = d50_24, cluster = ~abb)
    ct <- coeftable(m)
    sprintf("%+.4f (%.4f)%s", ct[1,1], ct[1,2], ifelse(ct[1,4]<0.01,"***",ifelse(ct[1,4]<0.05,"**",ifelse(ct[1,4]<0.1,"*",""))))
  })
  cat(sprintf("%-18s | mgas_btu: %-18s | co2_mgas: %-18s | co2_NONmgas_tr: %-18s | diesel: %-18s | tot_trans: %s\n",
              xv, vals[1], vals[2], vals[3], vals[4], vals[5]))
}

cat("\n=== CHECK 4C: CA CAR STANDARDS FULL DYNAMIC EVENT STUDY (t=-5..+8) + LP-DiD + HORSE-RACE WITH GAS TAX ===\n")
d_ca_es <- d_es50 %>% filter(year >= 2002, year <= 2024, g_ca_car > 2002)
m_ca_mg <- feols(ln_motorgas_pc  ~ sunab(g_ca_car, year, ref.p = -1) | abb + year, data = d_ca_es, cluster = ~abb)
m_ca_tr <- feols(ln_co2_trans_pc ~ sunab(g_ca_car, year, ref.p = -1) | abb + year, data = d_ca_es, cluster = ~abb)
m_ca_nm <- feols(ln_co2_nonmgas_tr_pc ~ sunab(g_ca_car, year, ref.p = -1) | abb + year, data = d_ca_es, cluster = ~abb)

extract_ev <- function(m, lbl) {
  ct <- as.data.frame(coeftable(summary(m)))
  ct$term <- rownames(ct)
  ct %>% mutate(k = suppressWarnings(as.integer(sub("^year::", "", term))), outcome = lbl) %>%
    filter(!is.na(k), k >= -5, k <= 8) %>%
    transmute(outcome, k, est = Estimate, se = `Std. Error`, pval = `Pr(>|t|)`)
}
ca_ev <- bind_rows(extract_ev(m_ca_mg, "ln_motorgas_pc"), extract_ev(m_ca_tr, "ln_co2_trans_pc"),
                   extract_ev(m_ca_nm, "ln_co2_nonmgas_tr_pc"))
write_csv(ca_ev, file.path(out_dir, "kill_t4_forensic_arm3b_ca_car_eventstudy.csv"))
print(
  ca_ev %>%
    mutate(cell = sprintf("%+.3f (%.3f)%s", est, se, ifelse(pval<0.01,"***",ifelse(pval<0.05,"**",ifelse(pval<0.1,"*",""))))) %>%
    select(k, outcome, cell) %>%
    pivot_wider(names_from = outcome, values_from = cell),
  n = 15, width = 160
)

cat("\n--- HORSE-RACE: GAS TAX + CA CAR STANDARDS TOGETHER (2002-2024, FULL 50, STATE+YEAR FE) ---\n")
d_hr <- df50 %>% filter(year >= 2002, year <= 2024)
for (y in c("ln_motorgas_pc", "ln_co2_mgas_pc", "ln_co2_nonmgas_tr_pc", "ln_co2_trans_pc", "ln_co2_total_pc")) {
  m_hr <- feols(as.formula(paste0(y, " ~ p_gt_real_10c_l1 + ca_car_base_l1 | abb + year")), data = d_hr, cluster = ~abb)
  ct <- coeftable(m_hr)
  cat(sprintf("  %-22s | GasTax_10c_l1: %+.4f (%.4f, p=%.4f) | CA_Car_l1: %+.4f (%.4f, p=%.4f)\n",
              y, ct[1,1], ct[1,2], ct[1,4], ct[2,1], ct[2,2], ct[2,4]))
}

cat("\nDONE kill_t4_05_forensic_deep_checks.R\n")
