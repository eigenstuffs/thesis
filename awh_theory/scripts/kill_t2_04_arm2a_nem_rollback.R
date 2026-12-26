#!/usr/bin/env Rscript
# kill_t2_04_arm2a_nem_rollback.R
# Hostile Reviewer 2 Kill-Test of Candidate Theory 2, Arm 2A:
# "The Inverse Institutional Trap: Vertically Integrated Monopolies Trigger Net-Metering Rollback"
# + "Two-Path Horseshoe Reversal"
# STRICT FE DISCIPLINE: ONLY State + Year FE (| abb + year, cluster = ~abb), clean discrete-time hazard & Cox PH.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(survival)
  library(sensemakr)
})

options(width = 180)
set.seed(20260403)
cat("WD:", getwd(), "\n")

panel <- readRDS("awh_theory/data/theory_panel_1998_2026.rds")
out_dir <- "awh_theory/outputs"

div_to_reg <- c(
  "New England" = "Northeast", "Middle Atlantic" = "Northeast",
  "East North Central" = "Midwest", "West North Central" = "Midwest",
  "South Atlantic" = "South", "East South Central" = "South", "West South Central" = "South",
  "Mountain" = "West", "Pacific" = "West"
)

# Build clean panel with ALL market-structure & judgment-call sensitivity variants
p50 <- panel %>%
  filter(abb != "DC") %>%
  arrange(abb, year) %>%
  mutate(region4 = unname(div_to_reg[as.character(CensusDivision)])) %>%
  group_by(abb) %>%
  mutate(
    gen_ipp_18_20 = mean(Gen_IPP_Share[year %in% 2018:2020], na.rm = TRUE),
    pure_rec = as.integer(!is.na(pre21_Dereg) & pre21_Dereg == 1 & gen_ipp_18_20 > 60),
    # 4 market structure definitions (1 = Regulated Monopoly, 0 = Deregulated)
    regulated = as.integer(pre21_Dereg == 0),            # EXACT Discovery 35 definition
    regulated_ever = as.integer(EverDeregulated == 0),   # EverDereg == 0
    non_pure_rec = as.integer(pure_rec == 0),            # Classifies MI, OR, VA as regulated (>69% IOU/muni)
    vert_int_share = 1 - gen_ipp_18_20 / 100,            # Continuous vertical integration
    # Exact NEM transition flags
    prev_nem = lag(netmeter_retail_vs_netbilling, 1),
    exit_any = as.integer(prev_nem == "retail_nem" & netmeter_retail_vs_netbilling != "retail_nem"),
    exit_strict_nb = as.integer(prev_nem == "retail_nem" & netmeter_retail_vs_netbilling %in% c("net_billing_dg_tariff", "mixed_nem_netbilling")),
    exit_dg_only = as.integer(prev_nem == "retail_nem" & netmeter_retail_vs_netbilling == "net_billing_dg_tariff"),
    first_exit_any_yr = suppressWarnings(min(year[exit_any == 1], na.rm = TRUE)),
    first_exit_nb_yr  = suppressWarnings(min(year[exit_strict_nb == 1], na.rm = TRUE)),
    first_exit_dg_yr  = suppressWarnings(min(year[exit_dg_only == 1], na.rm = TRUE)),
    first_exit_any_yr = ifelse(is.infinite(first_exit_any_yr), NA_real_, first_exit_any_yr),
    first_exit_nb_yr  = ifelse(is.infinite(first_exit_nb_yr),  NA_real_, first_exit_nb_yr),
    first_exit_dg_yr  = ifelse(is.infinite(first_exit_dg_yr),  NA_real_, first_exit_dg_yr),
    left_retail_status = as.integer(!is.na(first_exit_any_yr) & year >= first_exit_any_yr),
    strict_nb_status   = as.integer(!is.na(first_exit_nb_yr)  & year >= first_exit_nb_yr),
    dg_only_status     = as.integer(!is.na(first_exit_dg_yr)  & year >= first_exit_dg_yr),
    # Contemporaneous non-retail status (reverses for ME in 2019!)
    cur_left_retail    = as.integer(netmeter_retail_vs_netbilling != "retail_nem" & !is.na(first_exit_any_yr) & year >= first_exit_any_yr),
    cur_dg_only        = as.integer(netmeter_retail_vs_netbilling == "net_billing_dg_tariff"),
    # Lagged & Lead solar penetration (for main tests AND reverse-causality/pre-trend check!)
    lag_solar_res      = lag(solar_res_share_res_elec, 1),
    lag2_solar_res     = lag(solar_res_share_res_elec, 2),
    lead1_solar_res    = lead(solar_res_share_res_elec, 1),
    lead2_solar_res    = lead(solar_res_share_res_elec, 2),
    lag_log_solar_res  = log1p(lag_solar_res),
    lag2_log_solar_res = log1p(lag2_solar_res),
    lead1_log_solar_res = log1p(lead1_solar_res),
    lead2_log_solar_res = log1p(lead2_solar_res),
    cur_log_solar_res  = log1p(solar_res_share_res_elec),
    lag_solar_dist     = lag(solar_dist_share_tot_elec, 1),
    lag_log_solar_dist = log1p(lag_solar_dist),
    # Lagged price & decoupling
    lag_p_res          = lag(electricityprice_res_real2024, 1),
    lag_decoupl        = lag(w4_electric_decoupling_21, 1),
    lag_full_decoupl   = as.integer(lag_decoupl == 3),
    red_state          = as.integer(pre21_Ideology > 0),
    blue_state         = as.integer(pre21_Ideology < 0),
    # Judgment-call alternative for w4_electric_decoupling_21 (open_judgment_calls.csv):
    # MI 2012-2026: 3 (I&M RDM); CO 2017-2019: 1 (effective 2020); AL 1998-2026: 2 (Rate RSE);
    # LA 2011-2012: 2 (Entergy NO); MA 2008: 1 (tariff followed); NJ 2020-2026: 2 (LRAM per ACEEE 2025)
    dec_jc_alt = case_when(
      abb == "MI" & year >= 2012 ~ 3,
      abb == "CO" & year %in% 2017:2019 ~ 1,
      abb == "AL" ~ 2,
      abb == "LA" & year %in% 2011:2012 ~ 2,
      abb == "MA" & year == 2008 ~ 1,
      abb == "NJ" & year >= 2020 ~ 2,
      TRUE ~ w4_electric_decoupling_21
    ),
    lag_dec_jc_alt = lag(dec_jc_alt, 1),
    lag_full_decoupl_jc = as.integer(lag_dec_jc_alt == 3),
    # Placebo shifted rollback outcomes (shifted 2 and 3 years earlier)
    placebo_left_m2 = as.integer(!is.na(first_exit_any_yr) & year >= (first_exit_any_yr - 2)),
    placebo_left_m3 = as.integer(!is.na(first_exit_any_yr) & year >= (first_exit_any_yr - 3))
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

ever_nem_50 <- p50 %>%
  group_by(abb) %>%
  summarise(ev = any(netmeter_retail_vs_netbilling == "retail_nem", na.rm = TRUE), .groups = "drop") %>%
  filter(ev) %>% pull(abb)

# Judgment-call alternative for netmeter_yearadopted_21: includes ID and TX (early commission orders)
ever_nem_jc <- union(ever_nem_50, c("ID", "TX"))

nem_50  <- p50 %>% filter(year >= 2000, year <= 2025, abb %in% ever_nem_50)
nem_d35 <- nem_50 %>% filter(split == "discovery")
nem_h15 <- nem_50 %>% filter(split == "holdout")
nem_jc  <- p50 %>% filter(year >= 2000, year <= 2025, abb %in% ever_nem_jc)

# Compute quartile bins of lag_solar_res on Full 50 (among positive values, or overall)
q_cuts <- quantile(nem_50$lag_solar_res, probs = c(0, 0.25, 0.5, 0.75, 1), na.rm = TRUE)
cat("Full 50 lag_solar_res quartiles:", paste(round(q_cuts, 4), collapse = ", "), "\n")
# Use meaningful non-zero quartiles / buckets for 2012-2025 too
nem_50 <- nem_50 %>%
  mutate(
    solar_q = cut(lag_solar_res, breaks = unique(quantile(lag_solar_res, probs = seq(0, 1, 0.25), na.rm = TRUE)),
                  include.lowest = TRUE, labels = c("Q1", "Q2", "Q3", "Q4")),
    solar_topq = as.integer(lag_solar_res >= quantile(lag_solar_res, 0.75, na.rm = TRUE))
  )

cat(sprintf("Ever-NEM states: Full50 = %d (D35 = %d, H15 = %d) | JC-alt = %d\n",
            n_distinct(nem_50$abb), n_distinct(nem_d35$abb), n_distinct(nem_h15$abb), n_distinct(nem_jc$abb)))

cat("\n================================================================================\n")
cat("1. CORE TWFE INTERACTION: lag_log_solar_res * regulated (D35 vs H15 vs FULL 50)\n")
cat("   Testing: left_retail_status, strict_nb_status, net_billing_shifted, dg_only\n")
cat("   Market structure: regulated (pre21_Dereg==0), non_pure_rec (MI/OR/VA=reg), vert_int_share\n")
cat("================================================================================\n")

specs_2a <- list(
  # --- Core across splits: left_retail_status ---
  list(lbl = "D35_left_logS_x_reg",       f = left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_d35),
  list(lbl = "H15_left_logS_x_reg",       f = left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_h15),
  list(lbl = "Full50_left_logS_x_reg",    f = left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_50),
  # --- Core across splits: net_billing_shifted (contemporaneous!) ---
  list(lbl = "D35_nbs_logS_x_reg",        f = net_billing_shifted ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_d35),
  list(lbl = "H15_nbs_logS_x_reg",        f = net_billing_shifted ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_h15),
  list(lbl = "Full50_nbs_logS_x_reg",     f = net_billing_shifted ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_50),
  # --- Core across splits: strict_nb_status & dg_only_status (excludes mixed_nem_netbilling NY/NH/OR/NV17) ---
  list(lbl = "Full50_strictNB_x_reg",     f = strict_nb_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_50),
  list(lbl = "H15_strictNB_x_reg",        f = strict_nb_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_h15),
  list(lbl = "Full50_dgOnly_x_reg",       f = dg_only_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_50),
  list(lbl = "H15_dgOnly_x_reg",          f = dg_only_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_h15),
  # --- Separate Deregulated vs Regulated TWFE (Does NY/NH/MI break the deregulated zero?!) ---
  list(lbl = "D35_DeregOnly_left",        f = left_retail_status ~ lag_log_solar_res + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_d35, regulated == 0)),
  list(lbl = "H15_DeregOnly_left",        f = left_retail_status ~ lag_log_solar_res + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_h15, regulated == 0)),
  list(lbl = "Full50_DeregOnly_left",     f = left_retail_status ~ lag_log_solar_res + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_50, regulated == 0)),
  list(lbl = "Full50_DeregOnly_nbs",      f = net_billing_shifted ~ lag_log_solar_res + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_50, regulated == 0)),
  list(lbl = "Full50_PureRECOnly_left",   f = left_retail_status ~ lag_log_solar_res + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_50, non_pure_rec == 0)),
  list(lbl = "D35_RegOnly_left",          f = left_retail_status ~ lag_log_solar_res + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_d35, regulated == 1)),
  list(lbl = "H15_RegOnly_left",          f = left_retail_status ~ lag_log_solar_res + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_h15, regulated == 1)),
  list(lbl = "Full50_RegOnly_left",       f = left_retail_status ~ lag_log_solar_res + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_50, regulated == 1)),
  list(lbl = "Full50_RegOnly_noHICA",     f = left_retail_status ~ lag_log_solar_res + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_50, regulated == 1, !(abb %in% c("HI","CA")))),
  # --- Alternative Market Structure Definitions (non_pure_rec, regulated_ever, continuous vert_int_share) ---
  list(lbl = "H15_left_x_nonPureREC",     f = left_retail_status ~ lag_log_solar_res * non_pure_rec + lag_p_res + lag_full_decoupl | abb + year, d = nem_h15),
  list(lbl = "Full50_left_x_nonPureREC",  f = left_retail_status ~ lag_log_solar_res * non_pure_rec + lag_p_res + lag_full_decoupl | abb + year, d = nem_50),
  list(lbl = "Full50_nbs_x_nonPureREC",   f = net_billing_shifted ~ lag_log_solar_res * non_pure_rec + lag_p_res + lag_full_decoupl | abb + year, d = nem_50),
  list(lbl = "Full50_left_x_regEver",     f = left_retail_status ~ lag_log_solar_res * regulated_ever + lag_p_res + lag_full_decoupl | abb + year, d = nem_50),
  list(lbl = "Full50_left_x_vertInt",     f = left_retail_status ~ lag_log_solar_res * vert_int_share + lag_p_res + lag_full_decoupl | abb + year, d = nem_50),
  # --- Functional form: LINEAR vs LOG1P vs QUARTILE vs DIST SOLAR ---
  list(lbl = "D35_left_LINEAR_x_reg",     f = left_retail_status ~ lag_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_d35),
  list(lbl = "H15_left_LINEAR_x_reg",     f = left_retail_status ~ lag_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_h15),
  list(lbl = "Full50_left_LINEAR_x_reg",  f = left_retail_status ~ lag_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_50),
  list(lbl = "Full50_left_LINEAR_noHICA", f = left_retail_status ~ lag_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_50, !(abb %in% c("HI","CA")))),
  list(lbl = "Full50_left_QUART_x_reg",   f = left_retail_status ~ i(solar_q, ref = "Q1") * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_50),
  list(lbl = "Full50_left_TOPQ_x_reg",    f = left_retail_status ~ solar_topq * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_50),
  list(lbl = "Full50_left_distSol_x_reg", f = left_retail_status ~ lag_log_solar_dist * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_50),
  # --- Time window (strictly 2012-2025) & Dropping HI+CA ---
  list(lbl = "Full50_left_noHICA",        f = left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_50, !(abb %in% c("HI","CA")))),
  list(lbl = "Full50_nbs_noHICA",         f = net_billing_shifted ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_50, !(abb %in% c("HI","CA")))),
  list(lbl = "Full50_left_2012_2025",     f = left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_50, year >= 2012)),
  list(lbl = "Full50_left_12_25_noHICA",  f = left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_50, year >= 2012, !(abb %in% c("HI","CA")))),
  list(lbl = "Full50_nbs_12_25_noHICA",   f = net_billing_shifted ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_50, year >= 2012, !(abb %in% c("HI","CA")))),
  list(lbl = "H15_left_2012_2025",        f = left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_h15, year >= 2012)),
  # --- Full Horse-Race (partisanship + decoupling interactions) ---
  list(lbl = "Full50_HorseRace_left",     f = left_retail_status ~ lag_log_solar_res * regulated + lag_log_solar_res:red_state + lag_log_solar_res:lag_full_decoupl + lag_p_res + lag_full_decoupl | abb + year, d = nem_50),
  list(lbl = "Full50_HorseRace_nbs",      f = net_billing_shifted ~ lag_log_solar_res * regulated + lag_log_solar_res:red_state + lag_log_solar_res:lag_full_decoupl + lag_p_res + lag_full_decoupl | abb + year, d = nem_50),
  list(lbl = "Full50_HorseRace_noHICA",   f = left_retail_status ~ lag_log_solar_res * regulated + lag_log_solar_res:red_state + lag_log_solar_res:lag_full_decoupl + lag_p_res + lag_full_decoupl | abb + year, d = filter(nem_50, !(abb %in% c("HI","CA")))),
  list(lbl = "Full50_NoCtrls_left",       f = left_retail_status ~ lag_log_solar_res * regulated | abb + year, d = nem_50),
  # --- open_judgment_calls.csv sensitivities (netmeter_yearadopted_21 incl ID+TX; w4_electric_decoupling_21 alt) ---
  list(lbl = "Full50_JC_nemIDTX_left",    f = left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, d = nem_jc),
  list(lbl = "Full50_JC_decAlt_HR",       f = left_retail_status ~ lag_log_solar_res * regulated + lag_log_solar_res:red_state + lag_log_solar_res:lag_full_decoupl_jc + lag_p_res + lag_full_decoupl_jc | abb + year, d = nem_50),
  list(lbl = "Full50_JC_both_HR",         f = left_retail_status ~ lag_log_solar_res * regulated + lag_log_solar_res:red_state + lag_log_solar_res:lag_full_decoupl_jc + lag_p_res + lag_full_decoupl_jc | abb + year, d = nem_jc)
)

res_2a <- lapply(specs_2a, function(sp) {
  m <- feols(sp$f, data = sp$d, cluster = ~abb)
  extract_fe(m, sp$lbl)
}) %>% bind_rows()
write_csv(res_2a, file.path(out_dir, "kill_t2_arm2a_twfe_models.csv"))
print(res_2a %>% filter(grepl("solar", term) | grepl("topq", term)), n = 120)

cat("\n================================================================================\n")
cat("2. REVERSE CAUSALITY / PRE-TREND CHECK (LEAD vs LAG SOLAR & PLACEBO EXITS)\n")
cat("================================================================================\n")
# A) TWFE with simultaneous lag1 and lead1/lead2 solar x regulated (2000-2023 so leads exist!)
nem_lead <- nem_50 %>% filter(year >= 2002, year <= 2023)
m_rc1 <- feols(left_retail_status ~ lag_log_solar_res * regulated + lead1_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = nem_lead, cluster = ~abb)
m_rc2 <- feols(left_retail_status ~ lag_log_solar_res * regulated + lead2_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = nem_lead, cluster = ~abb)
m_rc3 <- feols(left_retail_status ~ lag2_log_solar_res * regulated + lag_log_solar_res * regulated + lead1_log_solar_res * regulated + lead2_log_solar_res * regulated | abb + year, data = nem_lead, cluster = ~abb)
# B) Placebo: shift exit 2 and 3 years earlier and run on PRE-EXIT observations only (year < first_exit_any_yr)!
m_pl2 <- feols(placebo_left_m2 ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year,
               data = filter(nem_50, is.na(first_exit_any_yr) | year < first_exit_any_yr), cluster = ~abb)
m_pl3 <- feols(placebo_left_m3 ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year,
               data = filter(nem_50, is.na(first_exit_any_yr) | year < first_exit_any_yr), cluster = ~abb)
# C) Hazard risk set (STRICTLY pre-exit + exit year): does lag1 vs lead1 solar predict exit?
risk_50 <- p50 %>%
  filter(year >= 2000, year <= 2025, prev_nem == "retail_nem", is.na(first_exit_any_yr) | year <= first_exit_any_yr)
m_hz_lag  <- feols(exit_any ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | year, data = filter(risk_50, year >= 2012, year <= 2023), cluster = ~abb)
m_hz_both <- feols(exit_any ~ lag_log_solar_res * regulated + lead1_log_solar_res * regulated + lag_p_res + lag_full_decoupl | year, data = filter(risk_50, year >= 2012, year <= 2023), cluster = ~abb)

rc_tbl <- bind_rows(
  extract_fe(m_rc1, "RC1_TWFE_lag1_plus_lead1"),
  extract_fe(m_rc2, "RC2_TWFE_lag1_plus_lead2"),
  extract_fe(m_rc3, "RC3_TWFE_lag2_lag1_lead1_lead2"),
  extract_fe(m_pl2, "RC4_Placebo_m2_PreExitOnly"),
  extract_fe(m_pl3, "RC5_Placebo_m3_PreExitOnly"),
  extract_fe(m_hz_lag, "RC6_Hazard12_23_lag1_only"),
  extract_fe(m_hz_both, "RC7_Hazard12_23_lag1_and_lead1")
)
write_csv(rc_tbl, file.path(out_dir, "kill_t2_arm2a_reverse_causality.csv"))
print(rc_tbl %>% filter(grepl("solar", term)), n = 40)

cat("\n================================================================================\n")
cat("3. TWO-PATH HORSESHOE REVERSAL & DISCRETE-TIME HAZARD / COX PH (D35 vs H15 vs FULL 50)\n")
cat("================================================================================\n")
exits_all <- risk_50 %>% filter(exit_any == 1)
cat(sprintf("Total exits from retail_nem (2000-2025): Full50 = %d (D35 = %d, H15 = %d)\n",
            nrow(exits_all), sum(exits_all$split == "discovery"), sum(exits_all$split == "holdout")))
print(exits_all %>% select(abb, split, year, regulated, non_pure_rec, red_state, lag_solar_res, lag_decoupl, lag_dec_jc_alt, lag_p_res) %>%
        arrange(split, red_state, lag_solar_res), n = 25)

run_twopath_tests <- function(dat, lbl) {
  safe_w <- function(f, d, g) if (n_distinct(d[[g]]) == 2) suppressWarnings(wilcox.test(f, data = d)$p.value) else NA_real_
  tibble(
    sample = lbl, n_exits = nrow(dat),
    n_red = sum(dat$red_state == 1), n_blue = sum(dat$red_state == 0),
    med_solar_red = median(dat$lag_solar_res[dat$red_state == 1], na.rm = TRUE),
    med_solar_blue = median(dat$lag_solar_res[dat$red_state == 0], na.rm = TRUE),
    wilcox_party_p = safe_w(lag_solar_res ~ red_state, dat, "red_state"),
    n_dec3 = sum(dat$lag_full_decoupl == 1),
    med_solar_dec3 = median(dat$lag_solar_res[dat$lag_full_decoupl == 1], na.rm = TRUE),
    med_solar_dec02 = median(dat$lag_solar_res[dat$lag_full_decoupl == 0], na.rm = TRUE),
    wilcox_dec_p = safe_w(lag_solar_res ~ lag_full_decoupl, dat, "lag_full_decoupl"),
    wilcox_dec_jc_p = safe_w(lag_solar_res ~ lag_full_decoupl_jc, dat, "lag_full_decoupl_jc"),
    med_solar_reg = median(dat$lag_solar_res[dat$regulated == 1], na.rm = TRUE),
    med_solar_dereg = median(dat$lag_solar_res[dat$regulated == 0], na.rm = TRUE),
    wilcox_reg_p = safe_w(lag_solar_res ~ regulated, dat, "regulated")
  )
}
tp_tbl <- bind_rows(
  run_twopath_tests(filter(exits_all, split == "discovery"), "D35_all13"),
  run_twopath_tests(filter(exits_all, split == "holdout"),   "H15_all6"),
  run_twopath_tests(exits_all,                               "Full50_all19"),
  run_twopath_tests(filter(exits_all, regulated == 1),       "Full50_RegOnly"),
  run_twopath_tests(filter(exits_all, !(abb %in% c("HI","CA"))), "Full50_noHICA")
)
write_csv(tp_tbl, file.path(out_dir, "kill_t2_arm2a_twopath_wilcoxon.csv"))
print(tp_tbl)

# Discrete-time hazard & Cox PH across D35, H15, Full50
cat("\n--- Discrete-Time Hazard (2012-2025) & Cox PH (2000-2025) across Splits ---\n")
hz_specs <- list(
  list(lbl = "D35_HZ_Solar_x_Reg",   f = exit_any ~ lag_log_solar_res * regulated + pre21_Ideology + lag_full_decoupl | year, d = filter(risk_50, split == "discovery", year >= 2012)),
  list(lbl = "H15_HZ_Solar_x_Reg",   f = exit_any ~ lag_log_solar_res * regulated + pre21_Ideology + lag_full_decoupl | year, d = filter(risk_50, split == "holdout", year >= 2012)),
  list(lbl = "Full50_HZ_Solar_x_Reg",f = exit_any ~ lag_log_solar_res * regulated + pre21_Ideology + lag_full_decoupl | year, d = filter(risk_50, year >= 2012)),
  list(lbl = "Full50_HZ_TwoPath",    f = exit_any ~ red_state * regulated + blue_state:lag_log_solar_res + red_state:lag_log_solar_res | year, d = filter(risk_50, year >= 2012)),
  list(lbl = "H15_HZ_TwoPath",       f = exit_any ~ red_state * regulated + blue_state:lag_log_solar_res + red_state:lag_log_solar_res | year, d = filter(risk_50, split == "holdout", year >= 2012)),
  list(lbl = "Full50_HZ_TwoPath_noHICA", f = exit_any ~ red_state * regulated + blue_state:lag_log_solar_res + red_state:lag_log_solar_res | year, d = filter(risk_50, year >= 2012, !(abb %in% c("HI","CA"))))
)
hz_tbl <- lapply(hz_specs, function(sp) {
  m <- feols(sp$f, data = sp$d, cluster = ~abb)
  ct <- coeftable(m)
  tibble(model = sp$lbl, term = rownames(ct), est = ct[,1], se = ct[,2], t = ct[,3], p = ct[,4], n = m$nobs)
}) %>% bind_rows()
write_csv(hz_tbl, file.path(out_dir, "kill_t2_arm2a_hazard_models.csv"))
print(hz_tbl, n = 40)

cox_50 <- risk_50 %>% mutate(tstart = year - 1, tstop = year)
c_f1 <- coxph(Surv(tstart, tstop, exit_any) ~ lag_log_solar_res * regulated + pre21_Ideology + lag_full_decoupl, data = cox_50, cluster = abb)
c_f2 <- coxph(Surv(tstart, tstop, exit_any) ~ lag_log_solar_res * blue_state + regulated + lag_full_decoupl, data = cox_50, cluster = abb)
c_h1 <- coxph(Surv(tstart, tstop, exit_any) ~ lag_log_solar_res * regulated + pre21_Ideology + lag_full_decoupl, data = filter(cox_50, split == "holdout"), cluster = abb)
cat("\nCox PH Full 50 (lag_log_solar_res * regulated):\n"); print(summary(c_f1)$coefficients)
cat("\nCox PH Full 50 (Two-Path lag_log_solar_res * blue_state):\n"); print(summary(c_f2)$coefficients)
cat("\nCox PH Holdout 15 (lag_log_solar_res * regulated):\n"); print(summary(c_h1)$coefficients)

cat("\n================================================================================\n")
cat("4. FULL-50 LOSO (43 EVER-NEM STATES), 4-REGION LORO, 1000-PERM RI & SENSEMAKR\n")
cat("================================================================================\n")
loso_2a <- lapply(sort(unique(nem_50$abb)), function(st) {
  sub <- filter(nem_50, abb != st)
  m1 <- feols(left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = sub, cluster = ~abb)
  m2 <- feols(net_billing_shifted ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = sub, cluster = ~abb)
  m3 <- feols(left_retail_status ~ lag_log_solar_res * non_pure_rec + lag_p_res + lag_full_decoupl | abb + year, data = sub, cluster = ~abb)
  tibble(
    dropped = st,
    left_int = coef(m1)["lag_log_solar_res:regulated"], left_p = pvalue(m1)["lag_log_solar_res:regulated"],
    nbs_int  = coef(m2)["lag_log_solar_res:regulated"], nbs_p  = pvalue(m2)["lag_log_solar_res:regulated"],
    npr_int  = coef(m3)["lag_log_solar_res:non_pure_rec"], npr_p = pvalue(m3)["lag_log_solar_res:non_pure_rec"]
  )
}) %>% bind_rows()
write_csv(loso_2a, file.path(out_dir, "kill_t2_arm2a_loso.csv"))
cat(sprintf("Full50 LOSO (43 states) left_retail*reg:  est=[%.4f, %.4f] | p<0.05 in %d/43 | worst drop: %s (est=%.4f, p=%.4f)\n",
            min(loso_2a$left_int), max(loso_2a$left_int), sum(loso_2a$left_p < 0.05),
            loso_2a$dropped[which.max(loso_2a$left_p)], loso_2a$left_int[which.max(loso_2a$left_p)], max(loso_2a$left_p)))
cat(sprintf("Full50 LOSO (43 states) net_bill*reg:     est=[%.4f, %.4f] | p<0.05 in %d/43 | worst drop: %s (est=%.4f, p=%.4f)\n",
            min(loso_2a$nbs_int), max(loso_2a$nbs_int), sum(loso_2a$nbs_p < 0.05),
            loso_2a$dropped[which.max(loso_2a$nbs_p)], loso_2a$nbs_int[which.max(loso_2a$nbs_p)], max(loso_2a$nbs_p)))
cat(sprintf("Full50 LOSO (43 states) left*nonPureREC:  est=[%.4f, %.4f] | p<0.05 in %d/43 | worst drop: %s (est=%.4f, p=%.4f)\n",
            min(loso_2a$npr_int), max(loso_2a$npr_int), sum(loso_2a$npr_p < 0.05),
            loso_2a$dropped[which.max(loso_2a$npr_p)], loso_2a$npr_int[which.max(loso_2a$npr_p)], max(loso_2a$npr_p)))

loro_2a <- lapply(c("Northeast", "Midwest", "South", "West"), function(reg) {
  sub <- filter(nem_50, region4 != reg)
  m1 <- feols(left_retail_status ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = sub, cluster = ~abb)
  m2 <- feols(net_billing_shifted ~ lag_log_solar_res * regulated + lag_p_res + lag_full_decoupl | abb + year, data = sub, cluster = ~abb)
  m3 <- feols(left_retail_status ~ lag_log_solar_res * non_pure_rec + lag_p_res + lag_full_decoupl | abb + year, data = sub, cluster = ~abb)
  tibble(
    dropped_region = reg, n_st = length(fixef(m1)$abb),
    left_int = coef(m1)["lag_log_solar_res:regulated"], left_p = pvalue(m1)["lag_log_solar_res:regulated"],
    nbs_int  = coef(m2)["lag_log_solar_res:regulated"], nbs_p  = pvalue(m2)["lag_log_solar_res:regulated"],
    npr_int  = coef(m3)["lag_log_solar_res:non_pure_rec"], npr_p = pvalue(m3)["lag_log_solar_res:non_pure_rec"]
  )
}) %>% bind_rows()
write_csv(loro_2a, file.path(out_dir, "kill_t2_arm2a_loro.csv"))
cat("\n4-Region LORO (Full 50):\n")
print(loro_2a)

# 1,000-permutation RI (permuting state-level `regulated` across the 43 ever-NEM states!)
run_ri_2a <- function(dat, yvar, mod_var, label, B = 1000) {
  d <- dat %>% filter(!is.na(.data[[yvar]]), !is.na(lag_log_solar_res), !is.na(lag_p_res), !is.na(lag_full_decoupl))
  d$x_int <- d$lag_log_solar_res * d[[mod_var]]
  m_obs <- feols(as.formula(paste(yvar, "~ lag_log_solar_res + x_int + lag_p_res + lag_full_decoupl | abb + year")),
                 data = d, cluster = ~abb)
  obs_b <- coef(m_obs)["x_int"]
  obs_t <- tstat(m_obs)["x_int"]
  st_map <- d %>% distinct(abb, .data[[mod_var]])
  idx <- match(d$abb, st_map$abb)
  # Demean fixed outcomes & controls once; only x_int changes? Actually feols is super fast (~2ms)
  B_vec <- numeric(B)
  for (b in seq_len(B)) {
    p_mod <- sample(st_map[[mod_var]])[idx]
    d$p_int <- d$lag_log_solar_res * p_mod
    mb <- feols(as.formula(paste(yvar, "~ lag_log_solar_res + p_int + lag_p_res + lag_full_decoupl | abb + year")),
                data = d, warn = FALSE, notes = FALSE)
    B_vec[b] <- coef(mb)["p_int"]
  }
  tibble(spec = label, obs_b = obs_b, obs_t = obs_t,
         ri_p_two = (sum(abs(B_vec) >= abs(obs_b)) + 1) / (B + 1),
         ri_p_one = (sum(B_vec >= obs_b) + 1) / (B + 1), B = B)
}

ri_2a <- bind_rows(
  run_ri_2a(nem_50, "left_retail_status",  "regulated",    "Full50_left_x_reg", 1000),
  run_ri_2a(nem_50, "net_billing_shifted", "regulated",    "Full50_nbs_x_reg",  1000),
  run_ri_2a(nem_50, "left_retail_status",  "non_pure_rec", "Full50_left_x_nonPureREC", 1000),
  run_ri_2a(filter(nem_50, !(abb %in% c("HI","CA"))), "left_retail_status", "regulated", "Full50_noHICA_left_x_reg", 1000)
)
write_csv(ri_2a, file.path(out_dir, "kill_t2_arm2a_ri.csv"))
cat("\n1,000-Permutation RI (Full 50):\n")
print(ri_2a)

# sensemakr on Full 50 TWFE (cluster-dof conservative + FWL-OLS with benchmarks!)
run_sm_2a <- function(dat, yvar, mod_var, label) {
  d <- dat %>%
    mutate(
      x_int = lag_log_solar_res * .data[[mod_var]],
      x_red = lag_log_solar_res * red_state,
      x_dec = lag_log_solar_res * lag_full_decoupl
    ) %>%
    filter(!is.na(.data[[yvar]]), !is.na(x_int), !is.na(lag_p_res), !is.na(lag_full_decoupl))
  m_cl <- feols(as.formula(paste(yvar, "~ x_int + lag_log_solar_res + x_red + x_dec + lag_p_res + lag_full_decoupl | abb + year")),
                data = d, cluster = ~abb)
  t_cl <- tstat(m_cl)["x_int"]
  dof_cl <- length(fixef(m_cl)$abb) - 1
  dm <- fixest::demean(d[, c(yvar, "x_int", "lag_log_solar_res", "x_red", "x_dec", "lag_p_res", "lag_full_decoupl")],
                       f = d[, c("abb", "year")])
  m_dm <- lm(as.formula(paste(yvar, "~ 0 + x_int + lag_log_solar_res + x_red + x_dec + lag_p_res + lag_full_decoupl")),
             data = as.data.frame(dm))
  sm_ols <- sensemakr(m_dm, treatment = "x_int", benchmark_covariates = c("x_red", "x_dec", "lag_p_res"), kd = 1)
  tibble(
    spec = label, est = coef(m_cl)["x_int"], se_cl = se(m_cl)["x_int"], t_cl = t_cl, p_cl = pvalue(m_cl)["x_int"],
    dof_cl = dof_cl, partial_r2_cl = partial_r2(t_statistic = t_cl, dof = dof_cl),
    rv_q1_cl = robustness_value(t_statistic = t_cl, dof = dof_cl, q = 1, alpha = 1),
    rv_qa_cl = robustness_value(t_statistic = t_cl, dof = dof_cl, q = 1, alpha = 0.05),
    ols_rv_q1 = sm_ols$sensitivity_stats$rv_q, ols_rv_qa = sm_ols$sensitivity_stats$rv_qa
  )
}
sm_2a <- bind_rows(
  run_sm_2a(nem_50, "left_retail_status",  "regulated",    "Full50_HR_left_x_reg"),
  run_sm_2a(nem_50, "net_billing_shifted", "regulated",    "Full50_HR_nbs_x_reg"),
  run_sm_2a(nem_50, "left_retail_status",  "non_pure_rec", "Full50_HR_left_x_nonPureREC"),
  run_sm_2a(filter(nem_50, !(abb %in% c("HI","CA"))), "left_retail_status", "regulated", "Full50_noHICA_HR_left_x_reg")
)
write_csv(sm_2a, file.path(out_dir, "kill_t2_arm2a_sensemakr.csv"))
cat("\nsensemakr (Full 50):\n")
print(sm_2a)

cat("\nDONE kill_t2_04_arm2a_nem_rollback.R\n")
