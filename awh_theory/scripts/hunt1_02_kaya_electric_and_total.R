#!/usr/bin/env Rscript
# hunt1_02_kaya_electric_and_total.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery")
# Part 1: Exact Kaya-Trade Electric Power Decomposition (1998-2025 & 2000-2025),
#         Exact Total CO2 Kaya Decomposition (1998-2024 & 2000-2024),
#         Joint Multi-Instrument Horse Races, and Staggered Event Studies (sunab & LP-DiD)
# STRICT FE DISCIPLINE: State + Year FE ONLY (abb + year), clustered by abb.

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

# 2. INSPECT EXACT TREATMENT HISTORIES (REVERSALS, CODING VALUES)
cat("=== TREATMENT HISTORY AUDIT (DISCOVERY 35) ===\n")
cat("\nA. GHG Cap (audited effective) non-zero trajectories:\n")
cap_hist <- df %>%
  filter(year <= 2025) %>%
  group_by(abb) %>%
  filter(any(environment_ghg_cap_audited > 0, na.rm = TRUE)) %>%
  summarise(
    eff_years = paste(year[environment_ghg_cap_audited > 0], collapse = ","),
    enact_years = paste(year[environment_ghg_cap_audited_enactment > 0], collapse = ","),
    .groups = "drop"
  )
print(cap_hist, n = 20, width = 140)

cat("\nB. Value distributions of w4_electric_decoupling_21, w4_gas_decoupling_21, ghg_standards_audited:\n")
print(table(df$w4_electric_decoupling_21[df$year <= 2025], useNA = "ifany"))
print(table(df$w4_gas_decoupling_21[df$year <= 2025], useNA = "ifany"))
print(table(df$ghg_standards_audited[df$year <= 2025], useNA = "ifany"))

cat("\nC. Exact Total CO2 Kaya identity verification (adjusting constant log(1e6)):\n")
k2 <- df %>%
  filter(year >= 1998, year <= 2024,
         !is.na(ln_co2_total_pc), !is.na(ln_realgdp_pc), !is.na(ln_energy_per_gdp), !is.na(ln_co2_per_btu)) %>%
  mutate(err = abs(ln_co2_total_pc - (ln_realgdp_pc + ln_energy_per_gdp + ln_co2_per_btu - log(1e6))))
cat(sprintf("   Total CO2 Kaya max abs err after constant log(1e6): %.2e (N=%d)\n\n", max(k2$err), nrow(k2)))

# 3. BUILD STANDARDIZED/SCALED POLICIES AND 1-YR & 3-YR LAGS
sd_irt  <- sd(df$irt_audited_2026[df$year >= 1998 & df$year <= 2025], na.rm = TRUE)
sd_pz   <- sd(df$policy_zscore_binding[df$year >= 1998 & df$year <= 2025], na.rm = TRUE)
cat(sprintf("Discovery 35 SDs (1998-2025): irt_audited_2026 = %.4f, policy_zscore_binding = %.4f\n\n", sd_irt, sd_pz))

df <- df %>%
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    # Scaled contemporaneous policies (interpretable units)
    p_irt_sd          = irt_audited_2026 / sd_irt,
    p_pz_bind_sd      = policy_zscore_binding / sd_pz,
    p_count_elec      = policy_count_elec_binding,
    p_rps_aud_10pp    = x_rps_binding_audited / 10,
    p_rps_lbnl_10pp   = lbnl_rps_effective_target_pct / 10,
    p_rpsces_lbnl_10pp= lbnl_rps_plus_ces_effective_pct / 10,
    p_ghg_cap         = environment_ghg_cap_audited,
    p_ghg_cap_enact   = environment_ghg_cap_audited_enactment,
    p_eers            = x_eers,
    p_decoup_elec     = w4_electric_decoupling_21,
    p_decoup_elec_bin = as.integer(w4_electric_decoupling_21 > 0),
    p_ghg_std         = ghg_standards_audited,
    p_gastax_10c      = z_gasoline_tax_real_cpi * 10, # per $0.10/gal real

    # 1-year lags
    p_irt_sd_l1           = dplyr::lag(p_irt_sd, 1),
    p_pz_bind_sd_l1       = dplyr::lag(p_pz_bind_sd, 1),
    p_count_elec_l1       = dplyr::lag(p_count_elec, 1),
    p_rps_aud_10pp_l1     = dplyr::lag(p_rps_aud_10pp, 1),
    p_rps_lbnl_10pp_l1    = dplyr::lag(p_rps_lbnl_10pp, 1),
    p_rpsces_lbnl_10pp_l1 = dplyr::lag(p_rpsces_lbnl_10pp, 1),
    p_ghg_cap_l1          = dplyr::lag(p_ghg_cap, 1),
    p_ghg_cap_enact_l1    = dplyr::lag(p_ghg_cap_enact, 1),
    p_eers_l1             = dplyr::lag(p_eers, 1),
    p_decoup_elec_l1      = dplyr::lag(p_decoup_elec, 1),
    p_decoup_elec_bin_l1  = dplyr::lag(p_decoup_elec_bin, 1),
    p_ghg_std_l1          = dplyr::lag(p_ghg_std, 1),
    p_gastax_10c_l1       = dplyr::lag(p_gastax_10c, 1),

    # 3-year lags
    p_irt_sd_l3           = dplyr::lag(p_irt_sd, 3),
    p_pz_bind_sd_l3       = dplyr::lag(p_pz_bind_sd, 3),
    p_count_elec_l3       = dplyr::lag(p_count_elec, 3),
    p_rps_aud_10pp_l3     = dplyr::lag(p_rps_aud_10pp, 3),
    p_rps_lbnl_10pp_l3    = dplyr::lag(p_rps_lbnl_10pp, 3),
    p_rpsces_lbnl_10pp_l3 = dplyr::lag(p_rpsces_lbnl_10pp, 3),
    p_ghg_cap_l3          = dplyr::lag(p_ghg_cap, 3),
    p_ghg_cap_enact_l3    = dplyr::lag(p_ghg_cap_enact, 3),
    p_eers_l3             = dplyr::lag(p_eers, 3),
    p_decoup_elec_l3      = dplyr::lag(p_decoup_elec, 3),
    p_decoup_elec_bin_l3  = dplyr::lag(p_decoup_elec_bin, 3),
    p_ghg_std_l3          = dplyr::lag(p_ghg_std, 3),
    p_gastax_10c_l3       = dplyr::lag(p_gastax_10c, 3),

    # Trade & energy helper outcomes
    elisb_pc = ELISB / pop, # Billion BTU per capita -> multiply by 1e3 = Million BTU/cap
    elisb_mbtu_pc = (ELISB * 1000) / pop
  ) %>%
  ungroup()

# Helper to extract a single coefficient from feols
run_one_fe <- function(data, y, x) {
  d <- data %>% filter(!is.na(.data[[y]]), !is.na(.data[[x]]))
  if (nrow(d) < 50 || sd(d[[x]]) == 0) return(NULL)
  fml <- as.formula(paste0(y, " ~ ", x, " | abb + year"))
  m <- feols(fml, data = d, cluster = ~abb)
  ct <- coeftable(m)
  tibble(
    outcome = y,
    policy = x,
    beta = ct[1, "Estimate"],
    se = ct[1, "Std. Error"],
    tstat = ct[1, "t value"],
    pval = ct[1, "Pr(>|t|)"],
    n = nobs(m),
    n_states = n_distinct(d$abb),
    yr_min = min(d$year),
    yr_max = max(d$year)
  )
}

# 4. PART 1A: EXACT ELECTRIC KAYA-TRADE DECOMPOSITION (TWFE: State + Year FE)
elec_outcomes <- c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh",
                   "elisb_net_import_share", "elisb_mbtu_pc", "net_import_share_gen",
                   "coalgen_pct", "gasgen_pct", "wind_plus_solar_pct", "nucleargen_pct",
                   "ln_p_elec_all", "ln_p_elec_res", "ln_p_elec_ind")

pol_l1 <- c("p_irt_sd_l1", "p_pz_bind_sd_l1", "p_count_elec_l1",
            "p_rps_aud_10pp_l1", "p_rps_lbnl_10pp_l1", "p_rpsces_lbnl_10pp_l1",
            "p_ghg_cap_l1", "p_ghg_cap_enact_l1", "p_eers_l1",
            "p_decoup_elec_l1", "p_decoup_elec_bin_l1", "p_ghg_std_l1", "p_gastax_10c_l1")

pol_l3 <- sub("_l1$", "_l3", pol_l1)

samples <- list(
  "2000_2025_all35"   = df %>% filter(year >= 2000, year <= 2025),
  "1998_2025_all35"   = df %>% filter(year >= 1998, year <= 2025),
  "2000_2025_noVT34"  = df %>% filter(year >= 2000, year <= 2025, abb != "VT")
)

res_list <- list()
idx <- 1
for (sname in names(samples)) {
  dsub <- samples[[sname]]
  for (lag_label in c("lag1", "lag3")) {
    pvec <- if (lag_label == "lag1") pol_l1 else pol_l3
    for (p in pvec) {
      for (y in elec_outcomes) {
        r <- run_one_fe(dsub, y, p)
        if (!is.null(r)) {
          r$sample <- sname
          r$lag <- lag_label
          res_list[[idx]] <- r
          idx <- idx + 1
        }
      }
    }
  }
}

elec_kaya_res <- bind_rows(res_list)
write_csv(elec_kaya_res, file.path(out_dir, "hunt1_kaya_elec_twfe_all.csv"))

# Build compact Kaya share summary table for main 4 outcomes + ELISB trade cross-check
kaya_wide <- elec_kaya_res %>%
  filter(outcome %in% c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh",
                        "elisb_net_import_share", "elisb_mbtu_pc")) %>%
  select(sample, lag, policy, outcome, beta, se, pval, n) %>%
  pivot_wider(names_from = outcome, values_from = c(beta, se, pval, n)) %>%
  mutate(
    # Exact check: sum of 3 Kaya components vs total
    kaya_add_err = abs(beta_ln_co2_elec_pc - (beta_ln_sales_pc + beta_ln_gen_to_sales + beta_ln_co2_per_mwh)),
    sh_sales = ifelse(abs(beta_ln_co2_elec_pc) > 0.01, 100 * beta_ln_sales_pc / beta_ln_co2_elec_pc, NA_real_),
    sh_trade = ifelse(abs(beta_ln_co2_elec_pc) > 0.01, 100 * beta_ln_gen_to_sales / beta_ln_co2_elec_pc, NA_real_),
    sh_ci    = ifelse(abs(beta_ln_co2_elec_pc) > 0.01, 100 * beta_ln_co2_per_mwh / beta_ln_co2_elec_pc, NA_real_)
  )
write_csv(kaya_wide, file.path(out_dir, "hunt1_kaya_elec_shares_summary.csv"))

cat(sprintf("=== EXACT KAYA ADDITIVITY CHECK across all %d models: max err = %.2e ===\n\n",
            nrow(kaya_wide), max(kaya_wide$kaya_add_err, na.rm = TRUE)))

cat("--- ELECTRIC KAYA-TRADE DECOMPOSITION: 2000-2025, ALL 35 DISCOVERY STATES (LAG 1) ---\n")
print(
  kaya_wide %>%
    filter(sample == "2000_2025_all35", lag == "lag1") %>%
    transmute(
      policy = sub("_l1$", "", policy),
      b_co2 = sprintf("%.3f (%.3f)%s", beta_ln_co2_elec_pc, se_ln_co2_elec_pc,
                      ifelse(pval_ln_co2_elec_pc < 0.01, "***", ifelse(pval_ln_co2_elec_pc < 0.05, "**", ifelse(pval_ln_co2_elec_pc < 0.1, "*", "")))),
      b_sales = sprintf("%.3f (%.3f)%s", beta_ln_sales_pc, se_ln_sales_pc,
                        ifelse(pval_ln_sales_pc < 0.01, "***", ifelse(pval_ln_sales_pc < 0.05, "**", ifelse(pval_ln_sales_pc < 0.1, "*", "")))),
      b_gts = sprintf("%.3f (%.3f)%s", beta_ln_gen_to_sales, se_ln_gen_to_sales,
                      ifelse(pval_ln_gen_to_sales < 0.01, "***", ifelse(pval_ln_gen_to_sales < 0.05, "**", ifelse(pval_ln_gen_to_sales < 0.1, "*", "")))),
      b_ci = sprintf("%.3f (%.3f)%s", beta_ln_co2_per_mwh, se_ln_co2_per_mwh,
                     ifelse(pval_ln_co2_per_mwh < 0.01, "***", ifelse(pval_ln_co2_per_mwh < 0.05, "**", ifelse(pval_ln_co2_per_mwh < 0.1, "*", "")))),
      sh_S = round(sh_sales, 1),
      sh_T = round(sh_trade, 1),
      sh_C = round(sh_ci, 1),
      b_elisb_sh = sprintf("%.3f%s", beta_elisb_net_import_share,
                           ifelse(pval_elisb_net_import_share < 0.01, "***", ifelse(pval_elisb_net_import_share < 0.05, "**", ifelse(pval_elisb_net_import_share < 0.1, "*", "")))),
      n = n_ln_co2_elec_pc
    ),
  n = 20, width = 180
)

cat("\n--- ELECTRIC KAYA-TRADE DECOMPOSITION: 2000-2025, EXCLUDING VT OUTLIER (34 STATES, LAG 1) ---\n")
print(
  kaya_wide %>%
    filter(sample == "2000_2025_noVT34", lag == "lag1") %>%
    transmute(
      policy = sub("_l1$", "", policy),
      b_co2 = sprintf("%.3f (%.3f)%s", beta_ln_co2_elec_pc, se_ln_co2_elec_pc,
                      ifelse(pval_ln_co2_elec_pc < 0.01, "***", ifelse(pval_ln_co2_elec_pc < 0.05, "**", ifelse(pval_ln_co2_elec_pc < 0.1, "*", "")))),
      b_sales = sprintf("%.3f (%.3f)%s", beta_ln_sales_pc, se_ln_sales_pc,
                        ifelse(pval_ln_sales_pc < 0.01, "***", ifelse(pval_ln_sales_pc < 0.05, "**", ifelse(pval_ln_sales_pc < 0.1, "*", "")))),
      b_gts = sprintf("%.3f (%.3f)%s", beta_ln_gen_to_sales, se_ln_gen_to_sales,
                      ifelse(pval_ln_gen_to_sales < 0.01, "***", ifelse(pval_ln_gen_to_sales < 0.05, "**", ifelse(pval_ln_gen_to_sales < 0.1, "*", "")))),
      b_ci = sprintf("%.3f (%.3f)%s", beta_ln_co2_per_mwh, se_ln_co2_per_mwh,
                     ifelse(pval_ln_co2_per_mwh < 0.01, "***", ifelse(pval_ln_co2_per_mwh < 0.05, "**", ifelse(pval_ln_co2_per_mwh < 0.1, "*", "")))),
      sh_S = round(sh_sales, 1),
      sh_T = round(sh_trade, 1),
      sh_C = round(sh_ci, 1),
      b_elisb_sh = sprintf("%.3f%s", beta_elisb_net_import_share,
                           ifelse(pval_elisb_net_import_share < 0.01, "***", ifelse(pval_elisb_net_import_share < 0.05, "**", ifelse(pval_elisb_net_import_share < 0.1, "*", "")))),
      n = n_ln_co2_elec_pc
    ),
  n = 20, width = 180
)

cat("\n--- ELECTRIC KAYA-TRADE DECOMPOSITION: 2000-2025, ALL 35 STATES (LAG 3) ---\n")
print(
  kaya_wide %>%
    filter(sample == "2000_2025_all35", lag == "lag3") %>%
    transmute(
      policy = sub("_l3$", "", policy),
      b_co2 = sprintf("%.3f (%.3f)%s", beta_ln_co2_elec_pc, se_ln_co2_elec_pc,
                      ifelse(pval_ln_co2_elec_pc < 0.01, "***", ifelse(pval_ln_co2_elec_pc < 0.05, "**", ifelse(pval_ln_co2_elec_pc < 0.1, "*", "")))),
      b_sales = sprintf("%.3f (%.3f)%s", beta_ln_sales_pc, se_ln_sales_pc,
                        ifelse(pval_ln_sales_pc < 0.01, "***", ifelse(pval_ln_sales_pc < 0.05, "**", ifelse(pval_ln_sales_pc < 0.1, "*", "")))),
      b_gts = sprintf("%.3f (%.3f)%s", beta_ln_gen_to_sales, se_ln_gen_to_sales,
                      ifelse(pval_ln_gen_to_sales < 0.01, "***", ifelse(pval_ln_gen_to_sales < 0.05, "**", ifelse(pval_ln_gen_to_sales < 0.1, "*", "")))),
      b_ci = sprintf("%.3f (%.3f)%s", beta_ln_co2_per_mwh, se_ln_co2_per_mwh,
                     ifelse(pval_ln_co2_per_mwh < 0.01, "***", ifelse(pval_ln_co2_per_mwh < 0.05, "**", ifelse(pval_ln_co2_per_mwh < 0.1, "*", "")))),
      sh_S = round(sh_sales, 1),
      sh_T = round(sh_trade, 1),
      sh_C = round(sh_ci, 1),
      n = n_ln_co2_elec_pc
    ),
  n = 20, width = 180
)

cat("\n--- ELECTRIC KAYA-TRADE DECOMPOSITION: 1998-2025, ALL 35 STATES (LAG 1) ---\n")
print(
  kaya_wide %>%
    filter(sample == "1998_2025_all35", lag == "lag1") %>%
    transmute(
      policy = sub("_l1$", "", policy),
      b_co2 = sprintf("%.3f (%.3f)%s", beta_ln_co2_elec_pc, se_ln_co2_elec_pc,
                      ifelse(pval_ln_co2_elec_pc < 0.01, "***", ifelse(pval_ln_co2_elec_pc < 0.05, "**", ifelse(pval_ln_co2_elec_pc < 0.1, "*", "")))),
      b_sales = sprintf("%.3f (%.3f)%s", beta_ln_sales_pc, se_ln_sales_pc,
                        ifelse(pval_ln_sales_pc < 0.01, "***", ifelse(pval_ln_sales_pc < 0.05, "**", ifelse(pval_ln_sales_pc < 0.1, "*", "")))),
      b_gts = sprintf("%.3f (%.3f)%s", beta_ln_gen_to_sales, se_ln_gen_to_sales,
                      ifelse(pval_ln_gen_to_sales < 0.01, "***", ifelse(pval_ln_gen_to_sales < 0.05, "**", ifelse(pval_ln_gen_to_sales < 0.1, "*", "")))),
      b_ci = sprintf("%.3f (%.3f)%s", beta_ln_co2_per_mwh, se_ln_co2_per_mwh,
                     ifelse(pval_ln_co2_per_mwh < 0.01, "***", ifelse(pval_ln_co2_per_mwh < 0.05, "**", ifelse(pval_ln_co2_per_mwh < 0.1, "*", "")))),
      sh_S = round(sh_sales, 1),
      sh_T = round(sh_trade, 1),
      sh_C = round(sh_ci, 1),
      n = n_ln_co2_elec_pc
    ),
  n = 20, width = 180
)

# 5. PART 1B: JOINT MULTI-INSTRUMENT HORSE RACE (CAP + RPS + EERS + DECOUPLING + GHG STD)
cat("\n--- JOINT MULTI-INSTRUMENT HORSE RACE (2000-2025, LAG 1, State + Year FE) ---\n")
hr_list <- list()
for (sname in c("2000_2025_all35", "2000_2025_noVT34")) {
  dsub <- samples[[sname]]
  for (y in c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh",
              "elisb_net_import_share", "ln_p_elec_all", "coalgen_pct", "wind_plus_solar_pct")) {
    fml <- as.formula(paste0(
      y, " ~ p_ghg_cap_l1 + p_rps_lbnl_10pp_l1 + p_eers_l1 + p_decoup_elec_l1 + p_ghg_std_l1 | abb + year"
    ))
    m <- feols(fml, data = dsub, cluster = ~abb)
    ct <- as.data.frame(coeftable(m))
    ct$term <- rownames(ct)
    ct$outcome <- y
    ct$sample <- sname
    ct$n <- nobs(m)
    hr_list[[length(hr_list) + 1]] <- as_tibble(ct)
  }
}
hr_df <- bind_rows(hr_list) %>%
  rename(beta = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`)
write_csv(hr_df, file.path(out_dir, "hunt1_kaya_elec_horserace.csv"))

for (sname in c("2000_2025_all35", "2000_2025_noVT34")) {
  cat(sprintf("\nHorse-race [%s]:\n", sname))
  print(
    hr_df %>%
      filter(sample == sname, outcome %in% c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh", "elisb_net_import_share", "ln_p_elec_all")) %>%
      mutate(cell = sprintf("%.3f (%.3f)%s", beta, se,
                            ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.1, "*", ""))))) %>%
      select(term, outcome, cell) %>%
      pivot_wider(names_from = outcome, values_from = cell),
    width = 180
  )
}

# 6. PART 1C: EXACT TOTAL CO2 KAYA DECOMPOSITION (1998-2024 & 2000-2024)
cat("\n--- EXACT TOTAL CO2 KAYA DECOMPOSITION (2000-2024, ALL 35 DISCOVERY STATES, LAG 1) ---\n")
tot_outcomes <- c("ln_co2_total_pc", "ln_realgdp_pc", "ln_energy_per_gdp", "ln_co2_per_btu")
tot_res <- list()
idx <- 1
for (yr_start in c(1998, 2000)) {
  dsub <- df %>% filter(year >= yr_start, year <= 2024)
  for (lag_label in c("lag1", "lag3")) {
    pvec <- if (lag_label == "lag1") pol_l1 else pol_l3
    for (p in pvec) {
      for (y in tot_outcomes) {
        r <- run_one_fe(dsub, y, p)
        if (!is.null(r)) {
          r$sample <- paste0(yr_start, "_2024_all35")
          r$lag <- lag_label
          tot_res[[idx]] <- r
          idx <- idx + 1
        }
      }
    }
  }
}
tot_kaya_df <- bind_rows(tot_res)
write_csv(tot_kaya_df, file.path(out_dir, "hunt1_kaya_total_twfe_all.csv"))

tot_wide <- tot_kaya_df %>%
  select(sample, lag, policy, outcome, beta, se, pval, n) %>%
  pivot_wider(names_from = outcome, values_from = c(beta, se, pval, n)) %>%
  mutate(
    kaya_add_err = abs(beta_ln_co2_total_pc - (beta_ln_realgdp_pc + beta_ln_energy_per_gdp + beta_ln_co2_per_btu)),
    sh_gdp = ifelse(abs(beta_ln_co2_total_pc) > 0.01, 100 * beta_ln_realgdp_pc / beta_ln_co2_total_pc, NA_real_),
    sh_ei  = ifelse(abs(beta_ln_co2_total_pc) > 0.01, 100 * beta_ln_energy_per_gdp / beta_ln_co2_total_pc, NA_real_),
    sh_ci  = ifelse(abs(beta_ln_co2_total_pc) > 0.01, 100 * beta_ln_co2_per_btu / beta_ln_co2_total_pc, NA_real_)
  )
write_csv(tot_wide, file.path(out_dir, "hunt1_kaya_total_shares_summary.csv"))
cat(sprintf("Total CO2 Kaya TWFE additivity max err = %.2e\n", max(tot_wide$kaya_add_err, na.rm = TRUE)))

print(
  tot_wide %>%
    filter(sample == "2000_2024_all35", lag == "lag1") %>%
    transmute(
      policy = sub("_l1$", "", policy),
      b_tot = sprintf("%.3f (%.3f)%s", beta_ln_co2_total_pc, se_ln_co2_total_pc,
                      ifelse(pval_ln_co2_total_pc < 0.01, "***", ifelse(pval_ln_co2_total_pc < 0.05, "**", ifelse(pval_ln_co2_total_pc < 0.1, "*", "")))),
      b_gdp = sprintf("%.3f (%.3f)%s", beta_ln_realgdp_pc, se_ln_realgdp_pc,
                      ifelse(pval_ln_realgdp_pc < 0.01, "***", ifelse(pval_ln_realgdp_pc < 0.05, "**", ifelse(pval_ln_realgdp_pc < 0.1, "*", "")))),
      b_ei  = sprintf("%.3f (%.3f)%s", beta_ln_energy_per_gdp, se_ln_energy_per_gdp,
                      ifelse(pval_ln_energy_per_gdp < 0.01, "***", ifelse(pval_ln_energy_per_gdp < 0.05, "**", ifelse(pval_ln_energy_per_gdp < 0.1, "*", "")))),
      b_ci  = sprintf("%.3f (%.3f)%s", beta_ln_co2_per_btu, se_ln_co2_per_btu,
                      ifelse(pval_ln_co2_per_btu < 0.01, "***", ifelse(pval_ln_co2_per_btu < 0.05, "**", ifelse(pval_ln_co2_per_btu < 0.1, "*", "")))),
      sh_GDP = round(sh_gdp, 1),
      sh_EI  = round(sh_ei, 1),
      sh_CI  = round(sh_ci, 1),
      n = n_ln_co2_total_pc
    ),
  n = 20, width = 180
)

# 7. PART 1D: STAGGERED EVENT STUDIES (sunab & LP-DiD, t-5 to t+8, State + Year FE)
cat("\n=== STAGGERED EVENT STUDIES (sunab & LP-DiD, State + Year FE, Discovery 35) ===\n")

# Define first-adoption cohorts for discrete shocks (using full 1998-2025 panel)
cohorts <- df %>%
  filter(year >= 1998, year <= 2025) %>%
  group_by(abb) %>%
  summarise(
    g_cap_eff   = ifelse(any(environment_ghg_cap_audited > 0, na.rm = TRUE),
                         min(year[environment_ghg_cap_audited > 0], na.rm = TRUE), 10000),
    g_cap_enact = ifelse(any(environment_ghg_cap_audited_enactment > 0, na.rm = TRUE),
                         min(year[environment_ghg_cap_audited_enactment > 0], na.rm = TRUE), 10000),
    g_rps_any   = ifelse(any(x_rps_binding_audited > 0, na.rm = TRUE),
                         min(year[x_rps_binding_audited > 0], na.rm = TRUE), 10000),
    g_rps_5pct  = ifelse(any(lbnl_rps_effective_target_pct >= 5, na.rm = TRUE),
                         min(year[lbnl_rps_effective_target_pct >= 5], na.rm = TRUE), 10000),
    g_eers      = ifelse(any(x_eers > 0, na.rm = TRUE),
                         min(year[x_eers > 0], na.rm = TRUE), 10000),
    g_decoup    = ifelse(any(w4_electric_decoupling_21 > 0, na.rm = TRUE),
                         min(year[w4_electric_decoupling_21 > 0], na.rm = TRUE), 10000),
    g_ghg_std   = ifelse(any(ghg_standards_audited > 0, na.rm = TRUE),
                         min(year[ghg_standards_audited > 0], na.rm = TRUE), 10000),
    .groups = "drop"
  )

cat("Cohort counts (treated > 1998 vs always-treated 1998 vs never-treated 10000):\n")
for (gcol in setdiff(names(cohorts), "abb")) {
  v <- cohorts[[gcol]]
  cat(sprintf("  %-12s: always(<=1998)=%d, switchers(1999-2025)=%d, never=%d | years: %s\n",
              gcol, sum(v <= 1998), sum(v > 1998 & v < 10000), sum(v == 10000),
              paste(sort(unique(v[v > 1998 & v < 10000])), collapse = ",")))
}

df_es <- df %>%
  filter(year >= 1998, year <= 2025) %>%
  left_join(cohorts, by = "abb")

# Run sunab for key shocks on the 4 electric Kaya outcomes + elisb_net_import_share
es_shocks <- c("g_cap_eff", "g_cap_enact", "g_rps_any", "g_rps_5pct", "g_eers", "g_decoup")
es_outcomes <- c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh", "elisb_net_import_share")

sunab_rows <- list()
sunab_diag <- list()

for (gcol in es_shocks) {
  for (samp_tag in c("all35", "noVT34")) {
    dsub <- df_es %>% filter(.data[[gcol]] > 1998) # exclude always-treated if any
    if (samp_tag == "noVT34") dsub <- dsub %>% filter(abb != "VT")
    # Also exclude NJ for cap reversal check? Keep NJ in main, add clean-cap check separately
    for (y in es_outcomes) {
      d2 <- dsub %>% filter(!is.na(.data[[y]]))
      fml <- as.formula(paste0(y, " ~ sunab(", gcol, ", year, ref.p = -1) | abb + year"))
      m <- tryCatch(feols(fml, data = d2, cluster = ~abb), error = function(e) NULL)
      if (is.null(m)) next
      ct <- as.data.frame(coeftable(m))
      ct$term <- rownames(ct)
      # Parse event time from term "year::k"
      ct <- ct %>%
        mutate(
          rel_t = suppressWarnings(as.integer(sub("^year::", "", term))),
          shock = gcol, sample = samp_tag, outcome = y, n = nobs(m)
        ) %>%
        filter(!is.na(rel_t), rel_t >= -5, rel_t <= 8) %>%
        rename(beta = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`)
      sunab_rows[[length(sunab_rows) + 1]] <- as_tibble(ct)

      # Pre-trend joint Wald test (t = -5..-2) & post average (t = 0..8, 1..8)
      pre_terms <- intersect(paste0("year::", -5:-2), rownames(coeftable(m)))
      pre_p <- NA_real_
      if (length(pre_terms) >= 2) {
        wt <- tryCatch(wald(m, keep = paste0("^year::-(", paste(2:5, collapse = "|"), ")$"), print = FALSE),
                       error = function(e) NULL)
        if (!is.null(wt)) pre_p <- as.numeric(wt["p"])
      }
      att_post <- tryCatch({
        s_att <- summary(m, agg = "att")
        c(est = s_att$coeftable[1, 1], se = s_att$coeftable[1, 2], p = s_att$coeftable[1, 4])
      }, error = function(e) c(est = NA_real_, se = NA_real_, p = NA_real_))

      sunab_diag[[length(sunab_diag) + 1]] <- tibble(
        shock = gcol, sample = samp_tag, outcome = y,
        att = att_post["est"], att_se = att_post["se"], att_p = att_post["p"],
        pre_wald_p = pre_p,
        b_m5 = ifelse(any(ct$rel_t == -5), ct$beta[ct$rel_t == -5], NA_real_),
        b_m3 = ifelse(any(ct$rel_t == -3), ct$beta[ct$rel_t == -3], NA_real_),
        b_p0 = ifelse(any(ct$rel_t == 0),  ct$beta[ct$rel_t == 0],  NA_real_),
        b_p2 = ifelse(any(ct$rel_t == 2),  ct$beta[ct$rel_t == 2],  NA_real_),
        b_p4 = ifelse(any(ct$rel_t == 4),  ct$beta[ct$rel_t == 4],  NA_real_),
        b_p6 = ifelse(any(ct$rel_t == 6),  ct$beta[ct$rel_t == 6],  NA_real_),
        b_p8 = ifelse(any(ct$rel_t == 8),  ct$beta[ct$rel_t == 8],  NA_real_),
        n = nobs(m)
      )
    }
  }
}

sunab_es_df   <- bind_rows(sunab_rows)
sunab_diag_df <- bind_rows(sunab_diag)
write_csv(sunab_es_df, file.path(out_dir, "hunt1_sunab_event_studies.csv"))
write_csv(sunab_diag_df, file.path(out_dir, "hunt1_sunab_summary_diagnostics.csv"))

cat("\n--- SUNAB SUMMARY (ATT + Pre-Trend Joint Wald p-value + Event Path, ALL 35) ---\n")
print(
  sunab_diag_df %>%
    filter(sample == "all35") %>%
    mutate(
      att_str = sprintf("%.3f (%.3f)%s", att, att_se,
                        ifelse(att_p < 0.01, "***", ifelse(att_p < 0.05, "**", ifelse(att_p < 0.1, "*", ""))))
    ) %>%
    select(shock, outcome, att_str, pre_wald_p, b_m5, b_m3, b_p0, b_p2, b_p4, b_p6, b_p8),
  n = 40, width = 180
)

cat("\n--- SUNAB SUMMARY (ATT + Pre-Trend Joint Wald p-value, EXCLUDING VT = 34 STATES) ---\n")
print(
  sunab_diag_df %>%
    filter(sample == "noVT34") %>%
    mutate(
      att_str = sprintf("%.3f (%.3f)%s", att, att_se,
                        ifelse(att_p < 0.01, "***", ifelse(att_p < 0.05, "**", ifelse(att_p < 0.1, "*", ""))))
    ) %>%
    select(shock, outcome, att_str, pre_wald_p, b_m5, b_m3, b_p0, b_p2, b_p4, b_p6, b_p8),
  n = 40, width = 180
)

# 8. LP-DiD (Dube, Girardi, Jorda, Taylor 2023) WITH CLEAN CONTROLS (handles reversals too!)
# For horizon h in -5..8:
# Outcome: y_{i,t+h} - y_{i,t-1}
# Treatment: D_treat_{i,t} = 1(D_{i,t}==1 & D_{i,t-1}==0) [clean onset]
# Clean control condition: unit is either newly treated at t (and stays treated through t+h if h>=0)
# OR never treated through t+max(h,0) (D_{i,s}==0 for all s <= t+max(h,0))
# Regress dy ~ onset | year (note differencing removes unit FE! Wait: LP-DiD with clean controls removes state FE by taking y_{t+h}-y_{t-1} and includes year FE!)
run_lpdid <- function(data, treat_var, y_var, horizons = -5:8, allow_reversal = FALSE) {
  d <- data %>%
    arrange(abb, year) %>%
    group_by(abb) %>%
    mutate(
      D = as.integer(.data[[treat_var]] > 0),
      D_lag1 = dplyr::lag(D, 1),
      onset = as.integer(D == 1 & D_lag1 == 0),
      ever_D_up_to_t = cummax(replace_na(D, 0)),
      y_lag1 = dplyr::lag(.data[[y_var]], 1)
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
        # Check clean control: D == 0 from start up through t + max(h, 0)
        D_lead_max = if (h >= 0) {
          # rolling max of D from t to t+h
          sapply(seq_along(D), function(i) {
            hi <- min(length(D), i + h)
            max(D[i:hi], na.rm = TRUE)
          })
        } else {
          D
        },
        D_stay_treated = if (h >= 0) {
          sapply(seq_along(D), function(i) {
            hi <- min(length(D), i + h)
            min(D[i:hi], na.rm = TRUE)
          })
        } else {
          1L
        }
      ) %>%
      ungroup() %>%
      filter(!is.na(dy), !is.na(onset))

    if (allow_reversal) {
      # Newly treated at t (regardless of later reversal) vs clean controls (never treated up to t+max(h,0))
      dh_clean <- dh %>%
        filter((onset == 1 & ever_D_up_to_t == 1) | (ever_D_up_to_t == 0 & D_lead_max == 0))
    } else {
      # Newly treated at t AND stays treated through t+h vs clean controls never treated through t+max(h,0)
      dh_clean <- dh %>%
        filter((onset == 1 & D_stay_treated == 1) | (ever_D_up_to_t == 0 & D_lead_max == 0))
    }

    n_tr <- sum(dh_clean$onset == 1)
    if (n_tr < 3 || nrow(dh_clean) < 30) next
    m <- tryCatch(feols(dy ~ onset | year, data = dh_clean, cluster = ~abb), error = function(e) NULL)
    if (is.null(m)) next
    ct <- coeftable(m)
    out[[length(out) + 1]] <- tibble(
      h = as.integer(h),
      beta = ct[1, 1], se = ct[1, 2], pval = ct[1, 4],
      n_obs = nobs(m), n_tr = n_tr
    )
  }
  bind_rows(out)
}

lpdid_all <- list()
for (tr_pair in list(
  c("cap_eff", "environment_ghg_cap_audited"),
  c("cap_enact", "environment_ghg_cap_audited_enactment"),
  c("rps_any", "x_rps_binding_audited"),
  c("eers_any", "x_eers")
)) {
  tname <- tr_pair[1]; tvar <- tr_pair[2]
  for (samp_tag in c("all35", "noVT34")) {
    dsub <- df %>% filter(year >= 1998, year <= 2025)
    if (samp_tag == "noVT34") dsub <- dsub %>% filter(abb != "VT")
    for (y in es_outcomes) {
      r <- run_lpdid(dsub, tvar, y, horizons = -5:8, allow_reversal = FALSE)
      if (nrow(r) > 0) {
        r$shock <- tname; r$sample <- samp_tag; r$outcome <- y
        lpdid_all[[length(lpdid_all) + 1]] <- r
      }
    }
  }
}
lpdid_df <- bind_rows(lpdid_all)
write_csv(lpdid_df, file.path(out_dir, "hunt1_lpdid_event_studies.csv"))

cat("\n--- LP-DiD CLEAN CONTROLS (NO REVERSALS, EXCLUDING VT = 34 STATES) KEY HORIZONS ---\n")
print(
  lpdid_df %>%
    filter(sample == "noVT34", h %in% c(-4, -3, -2, 0, 2, 4, 6, 8)) %>%
    mutate(cell = sprintf("%.3f%s", beta, ifelse(!is.na(pval) & pval < 0.01, "***",
                                                 ifelse(!is.na(pval) & pval < 0.05, "**",
                                                        ifelse(!is.na(pval) & pval < 0.1, "*", ""))))) %>%
    select(shock, outcome, h, cell) %>%
    pivot_wider(names_from = h, values_from = cell, names_prefix = "h_"),
  n = 30, width = 180
)

cat("\nDONE hunt1_02_kaya_electric_and_total.R\n")
