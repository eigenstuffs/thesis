#!/usr/bin/env Rscript
# Hunt 12 - Step 6: Final Surgical Verification, Pre-Trend Audits, AK Forensic Check, & LOSO
# STRICT DISCOVERY LOCK: 40 Discovery states, Year <= 2016 ONLY.

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

options(scipen = 999, width = 150)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir   <- file.path(repo_root, "awh/outputs")

panel <- readRDS(file.path(out_dir, "hunt12_panel_1970_2016_disc.rds"))
borders <- read_csv(file.path(repo_root, "awh/data_cache/state_borders.csv"), show_col_types = FALSE)
disc_states <- unique(panel$State)
stopifnot(length(disc_states) == 40, max(panel$Year) == 2016)
disc_borders <- borders %>% filter(State1 %in% disc_states, State2 %in% disc_states)
stopifnot(nrow(disc_borders) == 72)

panel <- panel %>%
  mutate(
    TETCB_Gross = TETCB - ELISB,
    CarbonIntensity_Gross = CO2_MMT / (TETCB_Gross / 1000),
    log_CI_Gross = log(CarbonIntensity_Gross),
    log_PR_ESTCD = ifelse(PR_ESTCD > 0, log(PR_ESTCD), NA_real_),
    log_SO2_CoalBTU = ifelse(!is.na(SO2_per_CoalBTU) & SO2_per_CoalBTU > 0, log(SO2_per_CoalBTU), NA_real_),
    log_NOx_CoalBTU = ifelse(!is.na(NOx_per_CoalBTU) & NOx_per_CoalBTU > 0, log(NOx_per_CoalBTU), NA_real_),
    log_CO2_per_MWh = ifelse(!is.na(CO2_per_MWh) & CO2_per_MWh > 0, log(CO2_per_MWh), NA_real_)
  ) %>%
  arrange(State, Year)

# ==============================================================================
# 1. FORENSIC CHECK OF ALASKA (AK) IN ANGLE B2 & B1
# ==============================================================================
cat("\n=== 1. AK Forensic Check in 1990 SO2_per_CoalBTU ===\n")
print(panel %>% filter(Year == 1990, !is.na(SO2_per_CoalBTU)) %>%
        arrange(desc(SO2_per_CoalBTU)) %>%
        select(State, CensusRegion, SO2_per_CoalBTU, Coal_SO2_mt_90, CLEIB, Coal_Share_Elec) %>% head(10))

# Verify Angle B1 Title IV Triple-Diff & Partisan Neutrality EXCLUDING AK + full LOSO!
b90 <- panel %>%
  filter(Year == 1990) %>%
  select(State, pol_90 = policy_updated, Coal_Elec_90 = Coal_Share_Elec,
         SO2_CoalBTU_90 = SO2_per_CoalBTU, Elec_SO2_90 = Elec_SO2_mt_90) %>%
  mutate(
    pol_90_z = (pol_90 - mean(pol_90)) / sd(pol_90),
    cons_90 = as.integer(pol_90 > median(pol_90))
  )

p90 <- panel %>%
  filter(Year >= 1990, Year <= 2016) %>%
  left_join(b90, by = "State") %>%
  mutate(
    t_dec = (Year - 1990) / 10,
    era_caa = case_when(
      Year <= 1994 ~ "0_Pre_90_94",
      Year <= 1999 ~ "1_PhaseI_95_99",
      Year <= 2004 ~ "2_PhaseII_00_04",
      Year <= 2009 ~ "3_CAIR_05_09",
      TRUE         ~ "4_MATS_10_16"
    )
  )

# Check B1 Title IV Triple-Diff excluding AK (and excluding tiny-coal states with Coal_Elec_90 < 0.05)
m_td_noAK <- feols(log_SO2_CoalBTU ~ i(era_caa, SO2_CoalBTU_90, ref = "0_Pre_90_94") +
                     i(era_caa, SO2_CoalBTU_90 * cons_90, ref = "0_Pre_90_94") +
                     i(era_caa, cons_90, ref = "0_Pre_90_94") | State + Year,
                   data = p90 %>% filter(!is.na(SO2_CoalBTU_90), State != "AK"), cluster = ~State)
m_td_coal5 <- feols(log_SO2_CoalBTU ~ i(era_caa, SO2_CoalBTU_90, ref = "0_Pre_90_94") +
                      i(era_caa, SO2_CoalBTU_90 * cons_90, ref = "0_Pre_90_94") +
                      i(era_caa, cons_90, ref = "0_Pre_90_94") | State + Year,
                    data = p90 %>% filter(!is.na(SO2_CoalBTU_90), Coal_Elec_90 >= 0.05), cluster = ~State)

b1_robust <- bind_rows(
  tibble(sample = "No_AK", term = names(coef(m_td_noAK)), beta = as.numeric(coef(m_td_noAK)), se = as.numeric(se(m_td_noAK)), p = as.numeric(pvalue(m_td_noAK))),
  tibble(sample = "Coal90_ge_5pct", term = names(coef(m_td_coal5)), beta = as.numeric(coef(m_td_coal5)), se = as.numeric(se(m_td_coal5)), p = as.numeric(pvalue(m_td_coal5)))
)
write_csv(b1_robust, file.path(out_dir, "hunt12_verify_B1_noAK_coal5.csv"))
cat("\n--- B1 Title IV Triple-Diff (No AK vs Coal >= 5% in 1990) ---\n")
print(b1_robust %>% filter(grepl("SO2_CoalBTU_90", term)) %>% mutate(across(where(is.double), ~round(., 4))), n = 20)

# Also check simple Title IV Phase I & II effect on log_SO2_CoalBTU by cons_90=0 vs cons_90=1 (Coal >= 5% states!)
# Plus year-by-year 1990-2005 event study pre-trend check (1990..1994 vs 1995..2005, ref = 1994)
m_es_so2_lib  <- feols(log_SO2_CoalBTU ~ i(Year, SO2_CoalBTU_90, ref = 1994) | State + Year,
                       data = p90 %>% filter(Coal_Elec_90 >= 0.05, cons_90 == 0, Year <= 2005), cluster = ~State)
m_es_so2_cons <- feols(log_SO2_CoalBTU ~ i(Year, SO2_CoalBTU_90, ref = 1994) | State + Year,
                       data = p90 %>% filter(Coal_Elec_90 >= 0.05, cons_90 == 1, Year <= 2005), cluster = ~State)
es_b1 <- bind_rows(
  tibble(group = "Liberal_90", term = names(coef(m_es_so2_lib)), beta = as.numeric(coef(m_es_so2_lib)), se = as.numeric(se(m_es_so2_lib)), p = as.numeric(pvalue(m_es_so2_lib))),
  tibble(group = "Conservative_90", term = names(coef(m_es_so2_cons)), beta = as.numeric(coef(m_es_so2_cons)), se = as.numeric(se(m_es_so2_cons)), p = as.numeric(pvalue(m_es_so2_cons)))
) %>%
  mutate(Year = as.integer(sub("Year::([0-9]+):SO2_CoalBTU_90", "\\1", term)))
write_csv(es_b1, file.path(out_dir, "hunt12_verify_B1_yearly_eventstudy.csv"))
cat("\n--- B1 Yearly Event Study (1990-2005, ref=1994) on log_SO2_CoalBTU (Coal>=5% states) ---\n")
print(es_b1 %>% select(group, Year, beta, se, p) %>% pivot_wider(names_from = group, values_from = c(beta, p)) %>%
        mutate(across(where(is.double), ~round(., 4))), n = 20)

# ==============================================================================
# 2. PRE-TREND CHECK (1970, 1971, 1972 vs 1973-1985) FOR 1973 OIL-SHOCK EVENT STUDY
# ==============================================================================
cat("\n=== 2. 1973 Oil-Shock Yearly Pre-Trends (1970-1985, ref = 1972) ===\n")
p70_85 <- panel %>%
  left_join(panel %>% filter(Year == 1970) %>% select(State, Oil_Elec_70 = Oil_Share_Elec), by = "State") %>%
  filter(Year >= 1970, Year <= 1985)

oil_yr_rows <- list()
for (yv in c("log_PR_ESTCD", "Oil_Share_Elec", "Gas_Share_Elec", "CarbonIntensity_Gross")) {
  m1 <- feols(as.formula(paste0(yv, " ~ i(Year, Oil_Elec_70, ref = 1972) | State + Year")), data = p70_85, cluster = ~State)
  m2 <- feols(as.formula(paste0(yv, " ~ i(Year, Oil_Elec_70, ref = 1972) | State + CensusRegion^Year")), data = p70_85, cluster = ~State)
  oil_yr_rows[[length(oil_yr_rows) + 1]] <- tibble(
    outcome = yv,
    Year = as.integer(sub("Year::([0-9]+):Oil_Elec_70", "\\1", names(coef(m1)))),
    b_twfe = as.numeric(coef(m1)), se_twfe = as.numeric(se(m1)), p_twfe = as.numeric(pvalue(m1)),
    b_regyr = as.numeric(coef(m2)), se_regyr = as.numeric(se(m2)), p_regyr = as.numeric(pvalue(m2))
  )
}
oil_yr_df <- bind_rows(oil_yr_rows)
write_csv(oil_yr_df, file.path(out_dir, "hunt12_verify_oilshock_pretrends_1970_85.csv"))
print(oil_yr_df %>% filter(Year %in% c(1970, 1971, 1973, 1974, 1975, 1978, 1980, 1985)) %>%
        mutate(across(where(is.double), ~round(., 4))), n = 40)

# ==============================================================================
# 3. LOSO ON 2x2 SHIFT-SHARE DECOMPOSITION & 1990 LOCK-IN F-TEST
# ==============================================================================
cat("\n=== 3. LOSO on 2x2 Decomposition (2000 & 2016) & Formal F-Test on Lock-In Horse-Race ===\n")
cs <- read_csv(file.path(out_dir, "hunt12_angleA3_cross_section_40states.csv"), show_col_types = FALSE) %>%
  left_join(panel %>% filter(Year %in% 2014:2016) %>% group_by(State) %>%
              summarise(Coal_Elec_2015 = mean(Coal_Share_Elec), log_PR_2015 = mean(log_PR_ESTCD), .groups = "drop"), by = "State")

# Formal nested F-tests: Does adding 2015 Climate Policy (climate_irt + Mandate + RPS) improve fit over 1990 Infrastructure?
m_ci_90   <- lm(CI_Gross_2015 ~ Coal_Elec_90 + Nuc_Elec_90 + Oil_Elec_90 + CI_Gross_90, data = cs)
m_ci_both <- lm(CI_Gross_2015 ~ Coal_Elec_90 + Nuc_Elec_90 + Oil_Elec_90 + CI_Gross_90 + climate_irt_2015 + Mandate_2015 + RPS_2015, data = cs)
cat("F-test adding 2015 Climate Policy on top of 1990 Infra for CI_Gross_2015:\n")
print(anova(m_ci_90, m_ci_both))

m_cl_90   <- lm(Coal_Elec_2015 ~ Coal_Elec_90 + Nuc_Elec_90 + Oil_Elec_90 + CI_Gross_90, data = cs)
m_cl_both <- lm(Coal_Elec_2015 ~ Coal_Elec_90 + Nuc_Elec_90 + Oil_Elec_90 + CI_Gross_90 + climate_irt_2015 + Mandate_2015 + RPS_2015, data = cs)
cat("F-test adding 2015 Climate Policy on top of 1990 Infra for Coal_Elec_2015:\n")
print(anova(m_cl_90, m_cl_both))

# Reverse test: Does adding 1990 Infra on top of 2015 Climate Policy improve fit?
m_ci_pol  <- lm(CI_Gross_2015 ~ climate_irt_2015 + Mandate_2015 + RPS_2015, data = cs)
cat("Reverse F-test adding 1990 Infra on top of 2015 Climate Policy for CI_Gross_2015:\n")
print(anova(m_ci_pol, m_ci_both))

# LOSO on 2x2 Decomposition (cult_70 vs CI_Gross_2000, cult_00 vs CI_Gross_70, cult_00 vs CI_Gross_00)
p00 <- panel %>% filter(Year == 2000) %>% select(State, CI_00 = CarbonIntensity_Gross, Coal_00 = Coal_Share_Elec, PR_00 = log_PR_ESTCD, cult_00 = mass_cult_con_est, pol_00 = policy_updated)
p70 <- panel %>% filter(Year == 1970) %>% select(State, CI_70 = CarbonIntensity_Gross, Coal_70 = Coal_Share_Elec, PR_70 = log_PR_ESTCD, cult_70 = mass_cult_con_est, pol_70 = policy_updated)
dc_df <- left_join(p70, p00, by = "State")
dc_loso <- map_dfr(disc_states, function(st) {
  d <- dc_df %>% filter(State != st)
  tibble(
    dropped = st,
    r_cult70_CI70 = cor(d$cult_70, d$CI_70),
    r_cult00_CI00 = cor(d$cult_00, d$CI_00),
    r_cult70_CI00_infra = cor(d$cult_70, d$CI_00),
    r_cult00_CI70_pol   = cor(d$cult_00, d$CI_70),
    r_cult00_PR00       = cor(d$cult_00, d$PR_00)
  )
})
write_csv(dc_loso, file.path(out_dir, "hunt12_verify_decomp_loso.csv"))
cat("\n--- 2x2 Decomposition LOSO Ranges (dropping each of 40 Discovery states) ---\n")
print(dc_loso %>% summarise(across(-dropped, list(min = min, max = max))) %>%
        pivot_longer(everything(), names_to = "metric", values_to = "val") %>% mutate(val = round(val, 3)), n = 20)

# ==============================================================================
# 4. ANGLE D FLOOR-EFFECT CHECK ON IndCoal_Share_Ind
# ==============================================================================
cat("\n=== 4. Angle D Floor-Effect Check: IndCoal_Share_Ind by RPS Adoption Status ===\n")
rps_ever <- panel %>% filter(Year <= 2016) %>% group_by(State) %>%
  summarise(ever_RPS = as.integer(max(RPS_binding, na.rm = TRUE) > 0), .groups = "drop")
indcoal_chk <- panel %>%
  filter(Year %in% c(1970, 1985, 1998, 2005, 2016)) %>%
  left_join(rps_ever, by = "State") %>%
  group_by(ever_RPS, Year) %>%
  summarise(mean_IndCoal = mean(IndCoal_Share_Ind, na.rm = TRUE),
            median_IndCoal = median(IndCoal_Share_Ind, na.rm = TRUE),
            n = n(), .groups = "drop")
write_csv(indcoal_chk, file.path(out_dir, "hunt12_verify_D_indcoal_flooreffect.csv"))
print(indcoal_chk %>% mutate(across(where(is.double), ~round(., 4))))
