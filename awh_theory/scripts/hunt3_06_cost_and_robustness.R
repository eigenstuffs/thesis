#!/usr/bin/env Rscript
# Hunt 3: Script 06 - RPS Cost Geography Check + Outlier Leave-One-Out Robustness (Discovery 35)
# Strict Quarantine: split == "discovery" ONLY (N = 35; CONUS NREL N = 33)
suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})

out_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs"
raw_panel <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds")
d35 <- raw_panel %>% filter(split == "discovery")
rm(raw_panel)
stopifnot(n_distinct(d35$abb) == 35, all(d35$split == "discovery"))

# 1. RPS COMPLIANCE COST BY STATE IN DISCOVERY 35 (2021-2025) & CORRELATION WITH GEOGRAPHY
cat("=== 1. RPS COMPLIANCE COST (% OF RETAIL BILL) BY STATE IN DISCOVERY 35 (2021-2025) ===\n")
cost_st <- d35 %>%
  filter(year %in% 2021:2025, !is.na(lbnl_rps_cost_pct_bill)) %>%
  group_by(abb) %>%
  summarise(
    n_yrs = n(),
    mean_cost_21_25 = round(mean(lbnl_rps_cost_pct_bill), 2),
    max_cost_21_25  = round(max(lbnl_rps_cost_pct_bill), 2),
    mean_rps_eff    = round(mean(lbnl_rps_effective_target_pct, na.rm = TRUE), 1),
    mean_p_res      = round(mean(electricityprice_res_real2024, na.rm = TRUE), 1),
    PctUrban_2020   = first(PctUrban_2020),
    ln_wind_cap     = log1p(first(NREL_Wind_CapMW)),
    ln_solar_cap    = log1p(first(NREL_Solar_CapMW)),
    NREL_Solar_MeanCF = first(NREL_Solar_MeanCF),
    NREL_Wind_MeanCF  = first(NREL_Wind_MeanCF),
    EverDeregulated = first(EverDeregulated),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_cost_21_25))
print(cost_st, n = 20, width = 200)
write_csv(cost_st, file.path(out_dir, "hunt3_rps_cost_by_state_d35.csv"))

cat("\nCorrelations with 2021-2025 mean RPS compliance cost (% of bill, N =", nrow(cost_st), "RPS states in D35):\n")
for (v in c("mean_rps_eff", "PctUrban_2020", "ln_wind_cap", "ln_solar_cap", "NREL_Solar_MeanCF", "EverDeregulated", "mean_p_res")) {
  ok <- !is.na(cost_st[[v]])
  ct <- cor.test(cost_st$mean_cost_21_25[ok], cost_st[[v]][ok])
  cat(sprintf("  %-20s (N=%2d): r = %+.3f (p = %.4f)\n", v, sum(ok), ct$estimate, ct$p.value))
}

# 2. OUTLIER ROBUSTNESS CHECKS (DROP CA, DROP HI, DROP IA, DROP KS)
cat("\n=== 2. OUTLIER ROBUSTNESS CHECKS ON KEY DISCOVERY 35 FINDINGS ===\n")
d35_prep <- d35 %>%
  filter(year >= 1998 & year <= 2025) %>%
  mutate(
    ln_wind_cap = log1p(NREL_Wind_CapMW),
    ln_solar_cap = log1p(NREL_Solar_CapMW),
    era = factor(case_when(
      year <= 2008 ~ "1998-2008", year <= 2014 ~ "2009-2014",
      year <= 2020 ~ "2015-2020", TRUE ~ "2021-2025"
    ), levels = c("1998-2008", "2009-2014", "2015-2020", "2021-2025")),
    rps_eff_10 = lbnl_rps_effective_target_pct / 10
  )

st_z <- d35_prep %>% filter(year == 2020) %>%
  select(abb, NREL_Wind_MeanCF, ln_wind_cap, NREL_Solar_MeanCF, ln_solar_cap, PctUrban_2020, Base_CoalGen_Share, pre21_Ideology) %>%
  mutate(
    z_wind_cf = as.numeric(scale(NREL_Wind_MeanCF)),
    z_ln_windcap = as.numeric(scale(ln_wind_cap)),
    z_solar_cf = as.numeric(scale(NREL_Solar_MeanCF)),
    z_ln_solcap = as.numeric(scale(ln_solar_cap)),
    z_base_coal = as.numeric(scale(Base_CoalGen_Share)),
    z_wind_endow = as.numeric(scale(z_wind_cf + z_ln_windcap))
  ) %>% select(abb, starts_with("z_"))

d35_prep <- d35_prep %>% left_join(st_z, by = "abb")

# 2A. Utility solar 2020->2025 growth correlation without CA (and without CA+UT)
s20_25 <- d35_prep %>% filter(year == 2020) %>% select(abb, s20 = solargen_pct, irt20 = irt_audited_2026, sm20 = solargen_mwh) %>%
  left_join(d35_prep %>% filter(year == 2025) %>% select(abb, s25 = solargen_pct, sm25 = solargen_mwh, rps25 = lbnl_rps_effective_target_pct), by = "abb") %>%
  left_join(d35_prep %>% filter(year == 2020) %>% select(abb, NREL_Solar_MeanCF, pre21_Ideology), by = "abb") %>%
  filter(!is.na(NREL_Solar_MeanCF)) %>%
  mutate(ds = s25 - s20, d_twh = (sm25 - sm20) / 1e6)

for (drop_set in list(c(), c("CA"), c("CA", "UT"))) {
  sub <- s20_25 %>% filter(!(abb %in% drop_set))
  lbl <- if (length(drop_set) == 0) "All CONUS 33" else paste0("Drop ", paste(drop_set, collapse="+"))
  r_irt <- cor.test(sub$ds, sub$irt20)
  r_cf  <- cor.test(sub$ds, sub$NREL_Solar_MeanCF)
  pct_red <- 100 * sum(sub$d_twh[sub$pre21_Ideology > 0]) / sum(sub$d_twh)
  pct_norps <- 100 * sum(sub$d_twh[sub$rps25 == 0]) / sum(sub$d_twh)
  cat(sprintf("Solar 2020->2025 [%-12s, N=%2d]: r(IRT)=%+.3f (p=%.3f) | r(SolarCF)=%+.3f (p=%.3f) | Red TWh=%.1f%% | NoRPS TWh=%.1f%%\n",
              lbl, nrow(sub), r_irt$estimate, r_irt$p.value, r_cf$estimate, r_cf$p.value, pct_red, pct_norps))
}

# 2B. Wind 2025 cross-section without IA (and without IA+KS)
w25 <- d35_prep %>% filter(year == 2025, !is.na(z_wind_endow))
for (drop_set in list(c(), c("IA"), c("IA", "KS"))) {
  sub <- w25 %>% filter(!(abb %in% drop_set))
  lbl <- if (length(drop_set) == 0) "All CONUS 33" else paste0("Drop ", paste(drop_set, collapse="+"))
  r_irt <- cor.test(sub$windgen_pct, sub$irt_audited_2026)
  r_geo <- cor.test(sub$windgen_pct, sub$z_wind_endow)
  cat(sprintf("Wind 2025 Level  [%-12s, N=%2d]: r(IRT)=%+.3f (p=%.3f) | r(WindEndow)=%+.3f (p=%.4f)\n",
              lbl, nrow(sub), r_irt$estimate, r_irt$p.value, r_geo$estimate, r_geo$p.value))
}

# 2C. Joint TWFE (Coal-floor + Geo x Era) for Utility Solar, Coal, CO2 Intensity dropping CA or IA
cat("\n=== 2C. TWFE (abb + year FE + BaseCoal x Era + Geo x Era) DROPPING CA OR IA ===\n")
p_conus <- d35_prep %>% filter(!is.na(z_wind_cf))
for (drop_st in c("NONE", "CA", "IA")) {
  sub <- if (drop_st == "NONE") p_conus else p_conus %>% filter(abb != drop_st)
  for (ycol in c("solargen_pct", "coalgen_pct", "co2_elec_intensity_mt_per_mwh", "windgen_pct")) {
    m <- feols(as.formula(paste0(
      ycol, " ~ i(era, irt_audited_2026) + i(era, z_base_coal, ref='1998-2008') + ",
      "i(era, z_wind_cf, ref='1998-2008') + i(era, z_ln_windcap, ref='1998-2008') + ",
      "i(era, z_solar_cf, ref='1998-2008') + i(era, z_ln_solcap, ref='1998-2008') | abb + year"
    )), data = sub, cluster = ~abb)
    ct <- coeftable(m)
    row21 <- ct["era::2021-2025:irt_audited_2026", ]
    cat(sprintf("  Drop %-4s | %-30s | 2021-2025 IRT = %+.3f (SE %.3f, p = %.4f)\n",
                drop_st, ycol, row21[1], row21[2], row21[4]))
  }
}

# 2D. Distributed solar (solar_dist_share_tot_elec) 2024 cross-section & TWFE dropping HI and CA
cat("\n=== 2D. DG SOLAR ROBUSTNESS DROPPING HI AND CA ===\n")
dg24 <- d35_prep %>% filter(year == 2024)
for (drop_set in list(c(), c("HI"), c("HI", "CA"))) {
  sub <- dg24 %>% filter(!(abb %in% drop_set))
  lbl <- if (length(drop_set) == 0) "All D35" else paste0("Drop ", paste(drop_set, collapse="+"))
  r_irt <- cor.test(sub$solar_dist_share_tot_elec, sub$irt_audited_2026)
  r_rps <- cor.test(sub$solar_dist_share_tot_elec, sub$lbnl_rps_effective_target_pct)
  cat(sprintf("DG Solar 2024 [%-10s, N=%2d]: r(IRT)=%+.3f (p=%.4f) | r(EffRPS)=%+.3f (p=%.4f)\n",
              lbl, nrow(sub), r_irt$estimate, r_irt$p.value, r_rps$estimate, r_rps$p.value))
}

# 3. CHECK ALL LP-DiD PRE-TRENDS (-4, -3, -2) FROM hunt3_lpdid_rps.csv
cat("\n=== 3. FULL LP-DiD PRE-TRENDS CHECK (h = -4, -3, -2) ===\n")
lp <- read_csv(file.path(out_dir, "hunt3_lpdid_rps.csv"), show_col_types = FALSE)
print(lp %>% filter(h < 0) %>%
        mutate(cell = sprintf("%+.3f (%.3f, p=%.3f)", est, se, pval)) %>%
        select(outcome, h, cell) %>%
        pivot_wider(names_from = h, values_from = cell), width = 200)
