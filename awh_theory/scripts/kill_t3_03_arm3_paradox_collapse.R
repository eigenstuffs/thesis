#!/usr/bin/env Rscript
# kill_t3_03_arm3_paradox_collapse.R
# Hostile Reviewer 2 Kill Tests for Candidate Theory 3, Arm 3:
#   Arm 3A: The Polarization-Rate-Hike Paradox (k = 19 policies) — Common-Factor / Blue-State Price-Trend Artifact Kill Test!
#   Arm 3B: Endogenous Dimensionality Collapse (1999-2026) & Post-2009 Economicization (mass_econ_con vs mass_cult_con)
# STRICT FE DISCIPLINE: Clean State + Year FE, clean sunab, pure cross-sections & long-differences.
# (Baseline Ideology x Year is deployed STRICTLY as a Hostile Reviewer 2 falsification attack to expose blue-state trend confounding!)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(purrr)
  library(lmtest)
  library(sandwich)
  library(tibble)
})

cat("WORKING DIR:", getwd(), "\n")
out_dir <- file.path(getwd(), "awh_theory", "outputs")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

raw <- readRDS(file.path(getwd(), "awh_theory", "data", "theory_panel_1998_2026.rds"))

zstd <- function(x) {
  s <- sd(x, na.rm = TRUE)
  if (is.na(s) || s == 0) return(rep(NA_real_, length(x)))
  (x - mean(x, na.rm = TRUE)) / s
}

df <- raw %>%
  filter(split %in% c("discovery", "holdout")) %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    ca_car_std_clean = ifelse(year < 2002 & is.na(environment_CA_car_emissions_standards_21), 0,
                              environment_CA_car_emissions_standards_21),
    x_eers_ffill = x_eers,
    ln_gastax_nom = log(z_gasoline_tax_nominal)
  ) %>%
  tidyr::fill(x_eers_ffill, .direction = "down") %>%
  ungroup()

splits50 <- list(
  Discovery35 = df %>% filter(split == "discovery"),
  Holdout15   = df %>% filter(split == "holdout"),
  Full50      = df
)

# Exact 19 non-redundant pro-climate policies from hunt6_04 / hunt6_06
pol19_meta <- tribble(
  ~var, ~domain,
  "x_rps_binding_audited",              "Elec_Rate",
  "x_eers_ffill",                       "Elec_Rate",
  "w4_electric_decoupling_21",          "Elec_Rate",
  "environment_publicbenefit_funds_21", "Elec_Rate",
  "netmeter_yearadopted_21",            "Elec_Rate",
  "community_solar",                    "Elec_Rate",
  "environment_ghg_cap_audited",        "Elec_Rate",
  "ghg_standards_audited",              "Elec_Rate",
  "fgd_21",                             "NonElec_Or_ZeroCost",
  "w_mgpo_21",                          "NonElec_Or_ZeroCost",
  "w4_gas_decoupling_21",               "NonElec_Or_ZeroCost",
  "climate_action_plan_state_initiated","NonElec_Or_ZeroCost",
  "w_ghg_targets_audited",              "NonElec_Or_ZeroCost",
  "w_complete_streets_21",              "NonElec_Or_ZeroCost",
  "w_gg_rr_21",                         "NonElec_Or_ZeroCost",
  "pace_21",                            "NonElec_Or_ZeroCost",
  "w_Environment_Solar_TaxCredit_21",   "NonElec_Or_ZeroCost",
  "ln_gastax_nom",                      "NonElec_Or_ZeroCost",
  "ca_car_std_clean",                   "NonElec_Or_ZeroCost"
)

# ==============================================================================
# ARM 3A: POLARIZATION - RATE-HIKE PARADOX (DISCOVERY 35, HOLDOUT 15, FULL 50)
#         + HOSTILE COMMON-FACTOR / BLUE-STATE PRICE-TREND KILL TESTS!
# ==============================================================================
cat("\n=================================================================\n")
cat("ARM 3A.1: REPLICATION OF 19-POLICY PARADOX ACROSS DISC 35, HOLD 15, FULL 50\n")
cat("=================================================================\n")

compute_pol19_table <- function(dat, sname) {
  d26 <- dat %>% filter(year == 2026)
  d_ld <- dat %>% filter(year %in% c(2000, 2024))
  base_ideo <- dat %>% filter(year == 2000) %>% select(abb, Base_Ideology, TW_MRP_Ideology, pre21_Ideology)

  map_dfr(seq_len(nrow(pol19_meta)), function(i) {
    v <- pol19_meta$var[i]
    dom <- pol19_meta$domain[i]
    r_ideo26 <- cor(d26[[v]], d26$pre21_Ideology, use = "complete.obs")
    r_irt26  <- cor(d26[[v]], d26$irt_audited_2026, use = "complete.obs")

    # Helper: bivariate TWFE (lag 1 and lag 3) AND TWFE controlling for i(year, pre21_Ideology) AND i(year, Base_Ideology)!
    get_twfe <- function(ov, lag_k = 1, ctrl = "none") {
      dt <- dat %>% arrange(abb, year) %>% group_by(abb) %>% mutate(x = dplyr::lag(.data[[v]], lag_k)) %>% ungroup() %>%
        filter(!is.na(x), !is.na(.data[[ov]]))
      if (nrow(dt) < 60 || sd(dt$x) == 0) return(NA_real_)
      m_chk <- feols(x ~ 1 | abb + year, data = dt)
      if (sd(resid(m_chk)) < 1e-6) return(NA_real_)
      dt$xz <- zstd(dt$x)
      fml <- if (ctrl == "none") {
        as.formula(paste0(ov, " ~ xz | abb + year"))
      } else if (ctrl == "pre21_ideo_yr") {
        as.formula(paste0(ov, " ~ xz + i(year, pre21_Ideology) | abb + year"))
      } else if (ctrl == "base_ideo_yr") {
        as.formula(paste0(ov, " ~ xz + i(year, Base_Ideology) | abb + year"))
      } else if (ctrl == "irt_other") {
        as.formula(paste0(ov, " ~ xz + irt_audited_2026_lag1 | abb + year"))
      }
      m <- tryCatch(feols(fml, data = dt, cluster = ~abb), error = function(e) NULL)
      if (is.null(m)) return(NA_real_)
      unname(coef(m)["xz"])
    }

    # Helper: 2000->2024 Long-Diff (bivariate, +pre21_Ideology, +Base_Ideology, +d_irt)
    get_ld <- function(ov, ctrl = "none") {
      w <- d_ld %>%
        select(abb, year, x = all_of(v), y = all_of(ov), irt = irt_audited_2026,
               pre21_Ideology, Base_Ideology, TW_MRP_Ideology) %>%
        pivot_wider(names_from = year, values_from = c(x, y, irt)) %>%
        mutate(dx = x_2024 - x_2000, dy = y_2024 - y_2000, dirt = irt_2024 - irt_2000)
      if (sd(w$dx, na.rm = TRUE) == 0) return(NA_real_)
      w$dxz <- zstd(w$dx)
      fml <- if (ctrl == "none") {
        dy ~ dxz
      } else if (ctrl == "pre21_ideo") {
        dy ~ dxz + pre21_Ideology
      } else if (ctrl == "base_ideo") {
        dy ~ dxz + Base_Ideology
      } else if (ctrl == "tw_ideo") {
        dy ~ dxz + TW_MRP_Ideology
      } else if (ctrl == "dirt") {
        dy ~ dxz + dirt
      }
      m <- tryCatch(lm(fml, data = w), error = function(e) NULL)
      if (is.null(m)) return(NA_real_)
      unname(coef(m)["dxz"])
    }

    # Clean sunab ATT & pre-trend on ln_p_elec_res (binarized >0 for all except ln_gastax_nom)
    sunab_pres <- c(pre = NA_real_, att = NA_real_)
    if (v != "ln_gastax_nom") {
      d_sa <- dat %>% filter(year <= 2025) %>%
        mutate(D = as.integer(!is.na(.data[[v]]) & .data[[v]] > 0))
      cohorts <- d_sa %>% group_by(abb) %>%
        summarise(g = ifelse(any(D == 1), min(year[D == 1]), 10000), .groups = "drop")
      d_sa <- d_sa %>% left_join(cohorts, by = "abb") %>% filter(g > min(year), !is.na(ln_p_elec_res))
      if (n_distinct(d_sa$abb[d_sa$g < 10000]) >= 3 && n_distinct(d_sa$abb[d_sa$g == 10000]) >= 3) {
        m_sa <- tryCatch(feols(ln_p_elec_res ~ sunab(g, year, ref.p = -1) | abb + year, data = d_sa, cluster = ~abb), error = function(e) NULL)
        if (!is.null(m_sa)) {
          s_att <- tryCatch(coeftable(summary(m_sa, agg = "ATT")), error = function(e) NULL)
          m_per <- tryCatch(summary(m_sa, agg = "period"), error = function(e) NULL)
          ct_p <- if (!is.null(m_per)) as.data.frame(coeftable(m_per)) else NULL
          pre_nms <- if (!is.null(ct_p)) intersect(paste0("year::", -5:-2), rownames(ct_p)) else character(0)
          sunab_pres["pre"] <- if (length(pre_nms) > 0) mean(ct_p[pre_nms, "Estimate"]) else NA_real_
          sunab_pres["att"] <- if (!is.null(s_att)) s_att["ATT", 1] else NA_real_
        }
      }
    }

    tibble(
      sample = sname, var = v, domain = dom,
      pol_pol = -r_ideo26, irt_load = r_irt26,
      co2_tot_red_l1  = -get_twfe("ln_co2_total_pc", 1, "none"),
      co2_elec_red_l1 = -get_twfe("ln_co2_elec_pc", 1, "none"),
      pres_l1         =  get_twfe("ln_p_elec_res", 1, "none"),
      resind_l1       =  get_twfe("ln_res_ind_ratio", 1, "none"),
      pres_l3         =  get_twfe("ln_p_elec_res", 3, "none"),
      co2_tot_red_ld  = -get_ld("ln_co2_total_pc", "none"),
      pres_ld         =  get_ld("ln_p_elec_res", "none"),
      resind_ld       =  get_ld("ln_res_ind_ratio", "none"),
      # HOSTILE ATTACKS: Controlling for Ideology x Year, Baseline Ideology, and IRT!
      pres_l1_ctrl_pre21Yr = get_twfe("ln_p_elec_res", 1, "pre21_ideo_yr"),
      pres_l1_ctrl_baseYr  = get_twfe("ln_p_elec_res", 1, "base_ideo_yr"),
      pres_l1_ctrl_irt     = get_twfe("ln_p_elec_res", 1, "irt_other"),
      pres_ld_ctrl_pre21   = get_ld("ln_p_elec_res", "pre21_ideo"),
      pres_ld_ctrl_base    = get_ld("ln_p_elec_res", "base_ideo"),
      pres_ld_ctrl_tw      = get_ld("ln_p_elec_res", "tw_ideo"),
      pres_ld_ctrl_dirt    = get_ld("ln_p_elec_res", "dirt"),
      resind_l1_ctrl_pre21Yr = get_twfe("ln_res_ind_ratio", 1, "pre21_ideo_yr"),
      resind_ld_ctrl_pre21   = get_ld("ln_res_ind_ratio", "pre21_ideo"),
      sunab_pres_pre = sunab_pres["pre"],
      sunab_pres_att = sunab_pres["att"]
    )
  })
}

pol19_all <- imap_dfr(splits50, compute_pol19_table)
write_csv(pol19_all, file.path(out_dir, "kill_t3_arm3a_pol19_by_split.csv"))

# Also add FULL MULTIVARIATE joint regression of ALL 19 policies simultaneously on Full 50 (TWFE + Long-Diff)!
# (Compare bivariate pres_l1/pres_ld to joint multivariate pres_l1_mv/pres_ld_mv!)
d50_mv <- splits50$Full50 %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(across(all_of(pol19_meta$var), ~ dplyr::lag(.x, 1), .names = "L1_{.col}")) %>%
  ungroup() %>%
  filter(year <= 2025, !is.na(ln_p_elec_res)) %>%
  mutate(across(starts_with("L1_"), zstd))
mv_rhs <- paste(paste0("L1_", pol19_meta$var), collapse = " + ")
m_mv_twfe <- feols(as.formula(paste0("ln_p_elec_res ~ ", mv_rhs, " | abb + year")), data = d50_mv, cluster = ~abb)
mv_twfe_coefs <- tibble(var = sub("^L1_", "", names(coef(m_mv_twfe))), pres_l1_multivar = unname(coef(m_mv_twfe)))

d50_ld_mv <- splits50$Full50 %>%
  filter(year %in% c(2000, 2024)) %>%
  select(abb, year, ln_p_elec_res, all_of(pol19_meta$var)) %>%
  pivot_wider(names_from = year, values_from = c(ln_p_elec_res, all_of(pol19_meta$var)))
dy_mv <- d50_ld_mv$ln_p_elec_res_2024 - d50_ld_mv$ln_p_elec_res_2000
X_ld_mv <- sapply(pol19_meta$var, function(v) zstd(d50_ld_mv[[paste0(v, "_2024")]] - d50_ld_mv[[paste0(v, "_2000")]]))
m_mv_ld <- lm(dy_mv ~ X_ld_mv)
mv_ld_coefs <- tibble(var = pol19_meta$var, pres_ld_multivar = unname(coef(m_mv_ld)[-1]))

pol19_f50 <- pol19_all %>%
  filter(sample == "Full50") %>%
  left_join(mv_twfe_coefs, by = "var") %>%
  left_join(mv_ld_coefs, by = "var")
write_csv(pol19_f50, file.path(out_dir, "kill_t3_arm3a_pol19_full50_hostile.csv"))

# Compute meta-correlations across splits AND hostile specs!
cor_row <- function(dat, xcol, ycol, label, subset_lbl = "All19") {
  ok <- !is.na(dat[[xcol]]) & !is.na(dat[[ycol]])
  if (sum(ok) < 5) return(NULL)
  cp <- cor.test(dat[[xcol]][ok], dat[[ycol]][ok], method = "pearson")
  cs <- cor.test(dat[[xcol]][ok], dat[[ycol]][ok], method = "spearman", exact = FALSE)
  tibble(label = label, subset = subset_lbl, x = xcol, y = ycol, k = sum(ok),
         r_pearson = unname(cp$estimate), p_pearson = cp$p.value,
         rho_spearman = unname(cs$estimate), p_spearman = cs$p.value)
}

y_targets <- c("co2_tot_red_l1", "co2_elec_red_l1", "pres_l1", "pres_l3", "pres_ld", "resind_l1", "resind_ld",
               "pres_l1_ctrl_pre21Yr", "pres_l1_ctrl_baseYr", "pres_l1_ctrl_irt",
               "pres_ld_ctrl_pre21", "pres_ld_ctrl_base", "pres_ld_ctrl_tw", "pres_ld_ctrl_dirt",
               "resind_l1_ctrl_pre21Yr", "resind_ld_ctrl_pre21",
               "sunab_pres_pre", "sunab_pres_att")

meta_splits <- map_dfr(c("Discovery35", "Holdout15", "Full50"), function(sn) {
  dsub <- pol19_all %>% filter(sample == sn)
  bind_rows(
    map_dfr(y_targets, ~ cor_row(dsub, "pol_pol", .x, sn, "All19")),
    map_dfr(y_targets, ~ cor_row(dsub, "irt_load", .x, sn, "All19"))
  )
})

# Add Domain Split (Elec_Rate [k=8] vs NonElec_Or_ZeroCost PLACEBO [k=11]!) & Multivariate on Full 50!
meta_hostile_f50 <- bind_rows(
  map_dfr(c("pres_l1", "pres_ld", "pres_l1_ctrl_pre21Yr", "pres_ld_ctrl_pre21", "pres_l1_multivar", "pres_ld_multivar", "sunab_pres_att", "sunab_pres_pre"),
          ~ cor_row(pol19_f50, "pol_pol", .x, "Full50", "All19")),
  map_dfr(c("pres_l1", "pres_ld", "pres_l1_ctrl_pre21Yr", "pres_ld_ctrl_pre21"),
          ~ cor_row(pol19_f50 %>% filter(domain == "Elec_Rate"), "pol_pol", .x, "Full50", "ElecRate_8")),
  map_dfr(c("pres_l1", "pres_ld", "pres_l1_ctrl_pre21Yr", "pres_ld_ctrl_pre21"),
          ~ cor_row(pol19_f50 %>% filter(domain == "NonElec_Or_ZeroCost"), "pol_pol", .x, "Full50", "NonElec_Placebo_11")),
  map_dfr(c("pres_l1", "pres_ld", "pres_l1_ctrl_pre21Yr", "pres_ld_ctrl_pre21", "pres_l1_multivar", "pres_ld_multivar"),
          ~ cor_row(pol19_f50, "irt_load", .x, "Full50", "All19")),
  map_dfr(c("pres_l1", "pres_ld"),
          ~ cor_row(pol19_f50 %>% filter(domain == "NonElec_Or_ZeroCost"), "irt_load", .x, "Full50", "NonElec_Placebo_11"))
)
write_csv(meta_splits,      file.path(out_dir, "kill_t3_arm3a_meta_splits.csv"))
write_csv(meta_hostile_f50, file.path(out_dir, "kill_t3_arm3a_meta_hostile_full50.csv"))

cat("\n--- 3A.1 META-CORRELATIONS WITH pol_polarization (-r_Ideo) ACROSS SPLITS ---\n")
print(meta_splits %>%
        filter(x == "pol_pol", y %in% c("co2_tot_red_l1", "pres_l1", "pres_l3", "pres_ld", "resind_l1",
                                        "pres_l1_ctrl_pre21Yr", "pres_l1_ctrl_baseYr", "pres_l1_ctrl_irt",
                                        "pres_ld_ctrl_pre21", "pres_ld_ctrl_base", "pres_ld_ctrl_dirt",
                                        "sunab_pres_pre", "sunab_pres_att")) %>%
        mutate(cell = sprintf("%+.3f (p=%.3f)", r_pearson, p_pearson)) %>%
        select(y, label, cell) %>%
        pivot_wider(names_from = label, values_from = cell),
      n = 20, width = 200)

cat("\n--- 3A.2 DOMAIN SPLIT (ELEC vs NON-ELEC ZERO-COST PLACEBOS!) & MULTIVARIATE ON FULL 50 ---\n")
print(meta_hostile_f50, n = 35, width = 180)

cat("\n--- 3A.3 POLICY-BY-POLICY TABLE ON FULL 50 (LOOK AT NON-ELECTRICITY PLACEBOS!) ---\n")
print(pol19_f50 %>%
        arrange(desc(pol_pol)) %>%
        select(var, domain, pol_pol, pres_ld, pres_ld_ctrl_pre21, pres_ld_multivar,
               pres_l1, pres_l1_ctrl_pre21Yr, pres_l1_multivar, sunab_pres_att),
      n = 20, width = 220)

# Leave-one-policy-out + 1,000-perm RI on Full 50 (both naive baseline AND Ideology-adjusted)
cat("\n--- 3A.4 LEAVE-ONE-POLICY-OUT & 1,000-PERM RI (FULL 50) ---\n")
lopo_df <- map_dfr(pol19_f50$var, function(drop_v) {
  d <- pol19_f50 %>% filter(var != drop_v)
  tibble(
    dropped = drop_v,
    r_ld_raw = cor(d$pol_pol, d$pres_ld),
    r_l1_raw = cor(d$pol_pol, d$pres_l1),
    r_ld_ctrl = cor(d$pol_pol, d$pres_ld_ctrl_pre21),
    r_l1_ctrl = cor(d$pol_pol, d$pres_l1_ctrl_pre21Yr)
  )
})
write_csv(lopo_df, file.path(out_dir, "kill_t3_arm3a_lopo19.csv"))
cat(sprintf("LOPO (k=18): r(pol, pres_ld) in [%.3f, %.3f] | r(pol, pres_ld_ctrl_pre21) in [%.3f, %.3f]\n",
            min(lopo_df$r_ld_raw), max(lopo_df$r_ld_raw), min(lopo_df$r_ld_ctrl), max(lopo_df$r_ld_ctrl)))
cat(sprintf("LOPO (k=18): r(pol, pres_l1) in [%.3f, %.3f] | r(pol, pres_l1_ctrl_pre21Yr) in [%.3f, %.3f]\n",
            min(lopo_df$r_l1_raw), max(lopo_df$r_l1_raw), min(lopo_df$r_l1_ctrl), max(lopo_df$r_l1_ctrl)))

set.seed(20260412)
B_ri <- 1000
ri_pol <- map_dfr(c("pres_ld", "pres_l1", "pres_ld_ctrl_pre21", "pres_l1_ctrl_pre21Yr", "pres_ld_multivar", "pres_l1_multivar"), function(yc) {
  r_obs <- cor(pol19_f50$pol_pol, pol19_f50[[yc]], use = "complete.obs")
  r_perm <- replicate(B_ri, cor(sample(pol19_f50$pol_pol), pol19_f50[[yc]], use = "complete.obs"))
  tibble(y = yc, r_obs = r_obs, p_ri_two = (1 + sum(abs(r_perm) >= abs(r_obs))) / (B_ri + 1))
})
print(ri_pol, width = 140)

# MONTE CARLO NULL SIMULATION: 500 draws of 19 COMPLETELY FAKE ZERO-EFFECT POLICIES!
# Each fake policy k simply diffuses from 0 in 2000 to (a_k * (-pre21_Ideology) + noise) in 2024
# with the EXACT same cross-sectional correlation with Ideology as the real 19 policies,
# and ZERO causal effect on ln_p_elec_res (which is held fixed at the real US state electricity prices)!
cat("\n--- 3A.5 MONTE CARLO KILL SHOT: 19 FAKE ZERO-EFFECT POLICIES ON REAL FULL-50 ELEC PRICES ---\n")
set.seed(20260412)
d50_2000_24 <- splits50$Full50 %>%
  filter(year %in% c(2000, 2024)) %>%
  select(abb, year, ln_p_elec_res, pre21_Ideology) %>%
  pivot_wider(names_from = year, values_from = ln_p_elec_res) %>%
  mutate(dy_real = `2024` - `2000`, z_lib = zstd(-pre21_Ideology))
cat(sprintf("Empirical fact in Full 50: cor(-pre21_Ideology, d_ln_p_elec_res_2000_2024) = %+.3f (p=%.4f)\n",
            cor(d50_2000_24$z_lib, d50_2000_24$dy_real),
            cor.test(d50_2000_24$z_lib, d50_2000_24$dy_real)$p.value))

target_rs <- pol19_f50$pol_pol # exact polarization vector of the 19 real policies!
n_sim <- 500
sim_rs <- map_dfr(seq_len(n_sim), function(s) {
  # Generate 19 fake dx vectors with exact expected correlation target_rs with z_lib and ZERO causal effect on dy_real!
  fake_pol <- numeric(19); fake_b_raw <- numeric(19); fake_b_ctrl <- numeric(19)
  for (k in seq_len(19)) {
    rho <- pmin(pmax(target_rs[k], -0.95), 0.95)
    e <- rnorm(nrow(d50_2000_24))
    # Orthogonalize noise to z_lib so correlation is close to rho
    e <- resid(lm(e ~ d50_2000_24$z_lib))
    dx_fake <- zstd(rho * d50_2000_24$z_lib + sqrt(1 - rho^2) * zstd(e))
    fake_pol[k]    <- cor(dx_fake, d50_2000_24$z_lib)
    fake_b_raw[k]  <- coef(lm(d50_2000_24$dy_real ~ dx_fake))[2]
    fake_b_ctrl[k] <- coef(lm(d50_2000_24$dy_real ~ dx_fake + d50_2000_24$z_lib))[2]
  }
  tibble(sim = s,
         r_fake_raw  = cor(fake_pol, fake_b_raw),
         r_fake_ctrl = cor(fake_pol, fake_b_ctrl))
})
write_csv(sim_rs, file.path(out_dir, "kill_t3_arm3a_mc_fake_policies.csv"))
cat(sprintf("REAL 19 policies r(pol, pres_ld) = %+.3f | FAKE zero-effect policies: mean r = %+.3f, median = %+.3f, 95%% CI = [%+.3f, %+.3f], P(fake >= real) = %.3f\n",
            cor(pol19_f50$pol_pol, pol19_f50$pres_ld),
            mean(sim_rs$r_fake_raw), median(sim_rs$r_fake_raw),
            quantile(sim_rs$r_fake_raw, 0.025), quantile(sim_rs$r_fake_raw, 0.975),
            mean(sim_rs$r_fake_raw >= cor(pol19_f50$pol_pol, pol19_f50$pres_ld))))
cat(sprintf("AFTER CONTROLLING FOR pre21_Ideology: REAL r = %+.3f | FAKE mean r = %+.3f, 95%% CI = [%+.3f, %+.3f]\n",
            cor(pol19_f50$pol_pol, pol19_f50$pres_ld_ctrl_pre21),
            mean(sim_rs$r_fake_ctrl), quantile(sim_rs$r_fake_ctrl, 0.025), quantile(sim_rs$r_fake_ctrl, 0.975)))

# ==============================================================================
# ARM 3B.1: ENDOGENOUS DIMENSIONALITY COLLAPSE (1999-2026) — DISC 35, HOLD 15, FULL 50
#           + FIXED-ITEM & RANK-CORRELATION ARTIFACT CHECKS!
# ==============================================================================
cat("\n=================================================================\n")
cat("ARM 3B.1: ENDOGENOUS DIMENSIONALITY COLLAPSE (1999-2026) + FIXED-ITEM ARTIFACT CHECK\n")
cat("=================================================================\n")
vars_21 <- c(
  "x_rps_binding_audited", "x_eers_ffill",
  "w4_electric_decoupling_21", "w4_gas_decoupling_21",
  "environment_publicbenefit_funds_21", "netmeter_yearadopted_21",
  "community_solar", "fgd_21", "w_mgpo_21",
  "climate_action_plan_state_initiated", "w_ghg_targets_audited",
  "w_complete_streets_21", "w_gg_rr_21", "w_environment_state_nepas_21",
  "pace_21", "w_Environment_Solar_TaxCredit_21",
  "z_gasoline_tax_real_cpi", "environment_ghg_cap_audited",
  "ghg_standards_audited", "ca_car_std_clean",
  "gas_preemption_audited"
)

# Find which items have nonzero SD in 1999 on Full 50 (for fixed-item test!)
sds_99_f50 <- sapply(splits50$Full50 %>% filter(year == 1999) %>% select(all_of(vars_21)), sd, na.rm = TRUE)
fixed_1999_items <- names(sds_99_f50)[sds_99_f50 > 1e-8]
cat("Fixed 1999 active items on Full 50 (p=", length(fixed_1999_items), "): ", paste(fixed_1999_items, collapse = ", "), "\n", sep = "")

run_dim_curve <- function(dat, sname, item_set, mode_lbl) {
  map_dfr(1999:2026, function(yr) {
    dsub <- dat %>% filter(year == yr)
    sub <- dsub %>% select(all_of(item_set))
    sds <- sapply(sub, sd, na.rm = TRUE)
    keep <- names(sds)[!is.na(sds) & sds > 1e-8]
    if (length(keep) < 3) return(NULL)
    M <- as.matrix(sub[, keep, drop = FALSE])
    R_p <- cor(M, use = "pairwise.complete.obs")
    R_s <- cor(M, method = "spearman", use = "pairwise.complete.obs")
    eigs <- eigen(R_p, symmetric = TRUE, only.values = TRUE)$values
    eigs_s <- eigen(R_s, symmetric = TRUE, only.values = TRUE)$values
    pc1 <- prcomp(M, scale. = TRUE)$x[, 1]
    r_pre21 <- abs(cor(pc1, dsub$pre21_Ideology, use = "complete.obs"))
    r_cont  <- if (!all(is.na(dsub$Ideology))) abs(cor(pc1, dsub$Ideology, use = "complete.obs")) else NA_real_
    # Mean off-diagonal absolute correlation (measure of convergence free of p_active!)
    mean_abs_r_p <- mean(abs(R_p[upper.tri(R_p)]), na.rm = TRUE)
    mean_abs_r_s <- mean(abs(R_s[upper.tri(R_s)]), na.rm = TRUE)
    tibble(
      sample = sname, mode = mode_lbl, year = yr, p_active = length(keep),
      eig1 = eigs[1], eig2 = eigs[2],
      pct1 = 100 * eigs[1] / sum(eigs), pct2 = 100 * eigs[2] / sum(eigs),
      lam1_lam2 = eigs[1] / eigs[2],
      pct1_spearman = 100 * eigs_s[1] / sum(eigs_s),
      lam1_lam2_spearman = eigs_s[1] / eigs_s[2],
      mean_abs_r_pearson = mean_abs_r_p,
      mean_abs_r_spearman = mean_abs_r_s,
      abs_r_pc1_ideo_pre21 = r_pre21,
      abs_r_pc1_ideo_contemp = r_cont
    )
  })
}

dim_all <- bind_rows(
  run_dim_curve(splits50$Discovery35, "Discovery35", vars_21, "AllActive21"),
  run_dim_curve(splits50$Holdout15,   "Holdout15",   vars_21, "AllActive21"),
  run_dim_curve(splits50$Full50,      "Full50",      vars_21, "AllActive21"),
  run_dim_curve(splits50$Full50,      "Full50",      fixed_1999_items, "Fixed1999Items"),
  run_dim_curve(splits50$Holdout15,   "Holdout15",   fixed_1999_items, "Fixed1999Items")
)
write_csv(dim_all, file.path(out_dir, "kill_t3_arm3b_dimensionality_1999_2026.csv"))

print(dim_all %>%
        filter(year %in% c(1999, 2004, 2008, 2012, 2016, 2020, 2026)) %>%
        select(sample, mode, year, p_active, pct1, lam1_lam2, pct1_spearman, mean_abs_r_pearson, abs_r_pc1_ideo_pre21),
      n = 40, width = 200)

# ==============================================================================
# ARM 3B.2: POST-2009 ECONOMICIZATION (mass_econ_con OVERTAKING mass_cult_con)
#           REPLICATION ON DISC 35, HOLD 15, FULL 50 + COLLINEARITY & WALD CHECKS!
# ==============================================================================
cat("\n=================================================================\n")
cat("ARM 3B.2: POST-2009 ECONOMICIZATION (mass_econ_con vs mass_cult_con)\n")
cat("=================================================================\n")

# 1. Cross-sectional year-by-year (1998-2019) across Discovery 35, Holdout 15, Full 50
econ_yr <- imap_dfr(splits50, function(dat, sname) {
  map_dfr(1998:2019, function(yr) {
    sub <- dat %>% filter(year == yr) %>%
      mutate(y_irt = zstd(irt_audited_2026), y_bind = zstd(policy_count_binding),
             xc = zstd(mass_cult_con_est), xe = zstd(mass_econ_con_est))
    m_i <- lm(y_irt ~ xc + xe, data = sub)
    V_i <- vcovHC(m_i, type = "HC2")
    ct_i <- coeftest(m_i, vcov = V_i)
    # Wald test: H0: beta_xe - beta_xc = 0 (more negative xe means Econ dominates!)
    diff_ec <- unname(coef(m_i)["xe"] - coef(m_i)["xc"])
    se_diff <- sqrt(unname(V_i["xe", "xe"] + V_i["xc", "xc"] - 2 * V_i["xe", "xc"]))
    p_diff  <- 2 * pt(-abs(diff_ec / se_diff), df = nrow(sub) - 3)
    r_ce <- cor(sub$xc, sub$xe, use = "complete.obs")
    vif_ce <- 1 / (1 - r_ce^2)
    tibble(
      sample = sname, year = yr, n = nrow(sub),
      cor_cult_econ = r_ce, vif = vif_ce,
      r_irt_cult = cor(sub$y_irt, sub$xc), r_irt_econ = cor(sub$y_irt, sub$xe),
      beta_cult = ct_i["xc", 1], p_cult = ct_i["xc", 4],
      beta_econ = ct_i["xe", 1], p_econ = ct_i["xe", 4],
      diff_econ_minus_cult = diff_ec, p_wald_econ_vs_cult = p_diff,
      r2 = summary(m_i)$r.squared
    )
  })
})
write_csv(econ_yr, file.path(out_dir, "kill_t3_arm3b_economicization_by_year.csv"))

print(econ_yr %>%
        filter(year %in% c(1998, 2002, 2006, 2009, 2012, 2015, 2017, 2019)) %>%
        select(sample, year, cor_cult_econ, vif, r_irt_cult, r_irt_econ, beta_cult, beta_econ, p_wald_econ_vs_cult) %>%
        arrange(sample, year),
      n = 30, width = 200)

# 2. Within-state TWFE (1998-2019) & Era interaction (post09) across Discovery 35, Holdout 15, Full 50!
cat("\n--- 3B.2b WITHIN-STATE TWFE (1998-2019) & ERA INTERACTION (post09) ---\n")
twfe_econ_era <- imap_dfr(splits50, function(dat, sname) {
  d_op <- dat %>% filter(year <= 2019) %>%
    mutate(z_Cult = zstd(mass_cult_con_est), z_Econ = zstd(mass_econ_con_est), post09 = as.integer(year >= 2009))
  rc <- resid(feols(z_Cult ~ 1 | abb + year, data = d_op))
  re <- resid(feols(z_Econ ~ 1 | abb + year, data = d_op))
  d_op <- d_op %>% mutate(zw_Cult = z_Cult / sd(rc), zw_Econ = z_Econ / sd(re))

  map_dfr(c("irt_audited_2026", "policy_count_binding"), function(dv) {
    m_main <- feols(as.formula(paste0(dv, " ~ zw_Cult + zw_Econ | abb + year")), data = d_op, cluster = ~abb)
    m_era  <- feols(as.formula(paste0(dv, " ~ zw_Cult * post09 + zw_Econ * post09 | abb + year")), data = d_op, cluster = ~abb)
    ct_m <- coeftable(m_main); ct_e <- coeftable(m_era)
    # Formal Wald test in main model: b_Cult - b_Econ = 0
    Vm <- vcov(m_main)
    diff_m <- unname(coef(m_main)["zw_Econ"] - coef(m_main)["zw_Cult"])
    se_m   <- sqrt(unname(Vm["zw_Econ", "zw_Econ"] + Vm["zw_Cult", "zw_Cult"] - 2 * Vm["zw_Econ", "zw_Cult"]))
    p_wm   <- 2 * pt(-abs(diff_m / se_m), df = n_distinct(d_op$abb) - 1)
    # Post-09 slope difference
    # Note fixest names interaction terms either zw_Cult:post09 or post09:zw_Econ -> look up safely!
    c_int_nm <- grep("zw_Cult.*post09|post09.*zw_Cult", rownames(ct_e), value = TRUE)[1]
    e_int_nm <- grep("zw_Econ.*post09|post09.*zw_Econ", rownames(ct_e), value = TRUE)[1]
    tibble(
      sample = sname, dv = dv, cor_within_ce = cor(rc, re),
      b_Cult_all = ct_m["zw_Cult", 1], p_Cult_all = ct_m["zw_Cult", 4],
      b_Econ_all = ct_m["zw_Econ", 1], p_Econ_all = ct_m["zw_Econ", 4],
      p_wald_all = p_wm,
      b_Cult_pre09 = ct_e["zw_Cult", 1], b_Cult_x_post09 = ct_e[c_int_nm, 1], p_Cult_x_post09 = ct_e[c_int_nm, 4],
      b_Econ_pre09 = ct_e["zw_Econ", 1], b_Econ_x_post09 = ct_e[e_int_nm, 1], p_Econ_x_post09 = ct_e[e_int_nm, 4]
    )
  })
})
write_csv(twfe_econ_era, file.path(out_dir, "kill_t3_arm3b_economicization_twfe_era.csv"))
print(twfe_econ_era, width = 230)

# 3. 2021-2026 Great Divergence cross-section: Cult vs Econ on Discovery 35, Holdout 15, Full 50!
cat("\n--- 3B.2c 2021-2026 GREAT DIVERGENCE (Cult vs Econ) ACROSS SPLITS ---\n")
div_splits <- imap_dfr(splits50, function(dat, sname) {
  d20 <- dat %>% filter(year == 2020) %>% select(abb, irt_2020 = irt_audited_2026, bind_2020 = policy_count_binding)
  d26 <- dat %>% filter(year == 2026) %>%
    select(abb, irt_2026 = irt_audited_2026, bind_2026 = policy_count_binding,
           ces_2026 = is_100_ces, gas_pre_2026 = gas_preemption_audited,
           pre21_MassCultCon, pre21_MassEconCon, pre21_Ideology) %>%
    left_join(d20, by = "abb") %>%
    mutate(delta_irt_20_26 = irt_2026 - irt_2020,
           delta_bind_20_26 = bind_2026 - bind_2020,
           z_Cult = zstd(pre21_MassCultCon), z_Econ = zstd(pre21_MassEconCon))
  map_dfr(c("irt_2026", "delta_irt_20_26", "ces_2026", "gas_pre_2026"), function(ov) {
    m <- lm(as.formula(paste0(ov, " ~ z_Cult + z_Econ")), data = d26)
    ct <- coeftest(m, vcovHC(m, "HC2"))
    tibble(sample = sname, outcome = ov, n = nrow(d26),
           b_Cult = ct["z_Cult", 1], p_Cult = ct["z_Cult", 4],
           b_Econ = ct["z_Econ", 1], p_Econ = ct["z_Econ", 4],
           r2 = summary(m)$r.squared)
  })
})
write_csv(div_splits, file.path(out_dir, "kill_t3_arm3b_divergence_cult_vs_econ.csv"))
print(div_splits %>% arrange(outcome, sample), n = 20, width = 180)

cat("\nDONE: kill_t3_03_arm3_paradox_collapse.R completed cleanly.\n")
