#!/usr/bin/env Rscript
# Step 9: Replicate Bergquist & Warshaw (2023) main-text Figures 1-5 on the corrected and extended data.
# Specification follows B&W: log outcome (shares in percentage points, see below) on the one-year-lagged,
# standardized policy index; state + census-region-by-year FE; SEs clustered by state and region-year;
# measurement-error correction over 200 posterior draws of the index (joined on .draw, Rubin's rules).
# Source-specific shares contain true zeros, so they are estimated in percentage points for all three
# series (absent fuels = 0) instead of B&W's log(x) / log(x + 1e-9).
# Outputs: bw_audit/figures/*.pdf|png, logs/bw_figures_fig5_estimates.csv, logs/bw_figures_core_findings.csv

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
})
setFixest_notes(FALSE)

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit"
rep_dir  <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication"
irt_dir  <- file.path(base_dir, "data_clean/irt_outputs")
log_dir  <- file.path(base_dir, "logs")
fig_dir  <- file.path(base_dir, "figures")
dir.create(fig_dir, showWarnings = FALSE)

save_fig <- function(p, name, w = 6.5, h = 4) {
  ggsave(file.path(fig_dir, paste0(name, ".pdf")), p, width = w, height = h, device = cairo_pdf)
  ggsave(file.path(fig_dir, paste0(name, ".png")), p, width = w, height = h, dpi = 400, device = ragg::agg_png)
}
theme_fig <- theme_classic(base_size = 10) +
  theme(plot.title = element_text(size = 11, face = "bold"), plot.title.position = "plot",
        legend.position = "top", legend.location = "plot", legend.title = element_blank(),
        legend.justification = "left",
        axis.text = element_text(color = "black"), plot.margin = margin(8, 12, 8, 8))

panel <- readRDS(file.path(base_dir, "data_clean/bw_audited_extended_1998_2026.rds"))
load(file.path(rep_dir, "cleaned_data_for_analysis.Rda"))
bw <- analysis2 %>% ungroup() %>% mutate(abb = as.character(abb), year = as.numeric(year))

# ---------------------------------------------------------------- Figure 1
f1 <- panel %>% filter(year >= 2000) %>% select(abb, year, est = irt_audited_2026)
f1 <- bind_rows(
  f1 %>% filter(abb %in% c("CA", "VA", "AZ", "WV")) %>% mutate(s = state.name[match(abb, state.abb)]),
  f1 %>% group_by(year) %>% summarise(est = mean(est)) %>% mutate(s = "Average of all states")
) %>% mutate(s = factor(s, c("Average of all states", "California", "Virginia", "Arizona", "West Virginia")))
save_fig(
  ggplot(f1, aes(year, est, color = s)) + geom_line(linewidth = 0.9) +
    scale_color_manual(values = c("black", "#0072B2", "#009E73", "#E69F00", "#CC79A7")) +
    scale_x_continuous(breaks = c(2000, 2005, 2010, 2015, 2020, 2026)) +
    labs(title = "State climate policy stringency, 2000 to 2026", x = NULL,
         y = "Climate policy stringency (SD)") + theme_fig, "fig1_policy_over_time")

# ---------------------------------------------------------------- Figure 2
shp <- usmap::us_map("states") %>% rename(abb = abbr) %>% filter(abb %in% panel$abb)
stopifnot(nrow(shp) == 51)
lims <- range(panel$irt_audited_2026[panel$year %in% c(2000, 2007, 2014, 2020, 2026)])
for (y in c(2000, 2007, 2014, 2020, 2026)) {
  d <- shp %>% left_join(panel %>% filter(year == y) %>% select(abb, est = irt_audited_2026), by = "abb")
  stopifnot(!anyNA(d$est))
  save_fig(
    ggplot(d) + geom_sf(aes(fill = est), color = "white", linewidth = 0.2) +
      scale_fill_distiller(palette = "Greens", direction = 1, limits = lims) +
      labs(title = paste("Climate policy stringency by state,", y), fill = "Stringency (SD)") +
      theme_void(base_size = 10) +
      theme(plot.title = element_text(size = 11, face = "bold"), legend.position = "right",
            plot.margin = margin(8, 8, 8, 8)), paste0("fig2_map_", y))
}

# ---------------------------------------------------------------- Figures 3 and 4 (states as marks)
scat <- function(d, title, x, y, name, smooth) save_fig(
  ggplot(d, aes(x, y)) +
    geom_smooth(method = smooth, formula = y ~ x, se = FALSE, color = "#0072B2", linewidth = 0.7) +
    geom_point(size = 0.9) +
    geom_text(aes(label = abb), size = 2.3, vjust = -0.6, check_overlap = TRUE) +
    labs(title = title, x = x, y = y) + theme_fig, name, 5.5, 4.2)

pol23_bw <- read_csv(file.path(rep_dir, "policies_updated.csv"), show_col_types = FALSE, name_repair = "minimal") %>%
  .[, names(.) != ""] %>% filter(year == 2020, !is.na(abb)) %>%
  select(-z_gasoline_tax, -environment_preemption_naturalgasbans, -year)
cnt_bw <- tibble(abb = pol23_bw$abb, n = rowSums(select(pol23_bw, -abb) != 0, na.rm = TRUE))
canon <- c("climate_action_plan_state_initiated", "community_solar", "environment_CA_car_emissions_standards_21",
           "environment_ghg_cap_audited", "environment_publicbenefit_funds_21", "fgd_21", "ghg_standards_audited",
           "netmeter_yearadopted_21", "pace_21", "public_building_standards_audited", "w_complete_streets_21",
           "w_ee_21", "w_Environment_Solar_TaxCredit_21", "w_environment_state_nepas_21", "w_gg_rr_21",
           "w_ghg_targets_audited", "w_low_income_ee_21", "w_mgpo_21", "w4_electric_decoupling_21",
           "w4_rps_audited", "w4_gas_decoupling_21", "x_eers", "x_rps_binding_audited")
stopifnot(length(canon) == 23, all(canon %in% names(panel)))
panel$n23 <- rowSums(panel[canon] != 0, na.rm = TRUE)

p20 <- panel %>% filter(year == 2020); p26 <- panel %>% filter(year == 2026)
scat(p26 %>% transmute(abb, x = irt_audited_2026, y = x_rps_binding_audited),
     "Binding renewable targets and policy stringency, 2026", "Climate policy stringency in 2026 (SD)",
     "Binding RPS target in 2026 (%)", "fig3a_rps_vs_stringency", "loess")
# 2026 count uses the 21 policies observed in 2026 (low-income EE and public buildings have no 2026 data)
scat(p26 %>% transmute(abb, x = irt_audited_2026, y = policy_count_22_complete),
     "Number of policies and policy stringency, 2026", "Climate policy stringency in 2026 (SD)",
     "Number of policies in force (of 21)", "fig3b_count_vs_stringency", "loess")

xc <- panel %>% filter(year == 2025) %>%
  transmute(abb, x = irt_audited_2026_lag1, y = log(co2_elec_percapita_mt))
scat(xc, "Electricity emissions are lower in states with stricter policy", "Climate policy stringency in 2024 (SD)",
     "Electricity CO2 per capita in 2025 (log metric tons)", "fig4a_emissions_level", "lm")
chg <- function(d, idx, co2, y0, yp, yc) d %>% select(abb, year, i = all_of(idx), e = all_of(co2)) %>%
  group_by(abb) %>% summarise(x = i[year == yp] - i[year == y0], y = 100 * (e[year == yc] / e[year == y0] - 1))
dc <- chg(panel, "irt_audited_2026", "co2_elec_percapita_mt", 2000, 2024, 2025)
scat(dc, "Emissions changes and policy changes since 2000", "Change in policy stringency, 2000 to 2024 (SD)",
     "Change in electricity CO2 per capita, 2000 to 2025 (%)", "fig4b_emissions_change", "lm")

# ---------------------------------------------------------------- Figure 5
z <- function(x) pmax(replace_na(x, 0), 0)
bw5 <- bw %>% filter(year >= 2000) %>% transmute(abb, year, region_year,
  co2e = log(co2percapita_current), co2t = log(co2totaleiapercapita_current),
  tprod = log(energyprod_current), tgen = log(totalgen_current), tcons = log(totalcons_current),
  retail = log(electricity.retailsales.enduse_current), price = log(electricityprice_current),
  gdp = log(gdppercapita_current), wage = log(wagesperworker_current), jobs = log(jobspercapita_current),
  g_coal = z(coalgen_current), g_gas = z(gasgen_current), g_wind = z(windgen_current), g_solar = z(solargen_current),
  g_hydro = z(hydrogen_current), g_ren = z(renewgen_current), p_coal = coalprod_current, p_gas = gasprod_current,
  p_ren = renewableprod_current, c_coal = coalcons.enduse_current, c_gas = gascons.enduse_current,
  c_solar = solarcons.enduse_current, c_wind = windcons.enduse_current, c_ff = ffcons_current, c_ren = renewcons_current)
co5 <- panel %>% filter(year >= 2000, year <= 2025) %>% transmute(abb, year, region_year,
  co2e = log(co2_elec_percapita_mt), co2t = log(co2totaleia_percapita_mt),
  tprod = log(TEPRB), tgen = log(totalgen_mwh), tcons = log(TETCB), retail = log(ESTXB),
  price = log(electricityprice_real2024), gdp = log(gdp_real2017_percapita_usd),
  wage = log(wages_per_totaljob_real2024_kusd), jobs = log(jobs_percapita),
  g_coal = coalgen_pct, g_gas = gasgen_pct, g_wind = windgen_pct, g_solar = solargen_pct, g_hydro = hydrogen_pct,
  g_ren = renewgen_pct, p_coal = coalprod_bwcalc_pct, p_gas = gasprod_pct, p_ren = renewableprod_pct,
  c_coal = coalcons_enduse_pct, c_gas = gascons_enduse_pct, c_solar = solarcons_enduse_pct,
  c_wind = windcons_enduse_pct, c_ff = ffcons_pct, c_ren = renewcons_pct)
lab <- tribble(~dv, ~panel, ~label,
  "co2e", "a", "Electricity CO2 per capita", "co2t", "a", "Total CO2 per capita",
  "tprod", "b", "Total energy production", "tgen", "b", "Total electricity generation",
  "tcons", "b", "Total energy consumption", "retail", "b", "Retail electricity sales",
  "price", "c", "Electricity price", "gdp", "c", "GDP per capita", "wage", "c", "Wages per worker",
  "jobs", "c", "Jobs per capita",
  "g_coal", "d", "Coal, electricity generation", "g_gas", "d", "Gas, electricity generation",
  "g_wind", "d", "Wind, electricity generation", "g_solar", "d", "Solar, electricity generation",
  "g_hydro", "d", "Hydro, electricity generation", "g_ren", "d", "All renewables, electricity generation",
  "p_coal", "d", "Coal, energy production", "p_gas", "d", "Gas, energy production",
  "p_ren", "d", "Renewables, energy production", "c_coal", "d", "Coal, end-use consumption",
  "c_gas", "d", "Gas, end-use consumption", "c_solar", "d", "Solar, end-use consumption",
  "c_wind", "d", "Wind, end-use consumption", "c_ff", "d", "Fossil fuels, total consumption",
  "c_ren", "d", "Renewables, total consumption")

draws <- function(p) readRDS(p) %>% ungroup() %>%
  transmute(abb = as.character(abb), year = as.numeric(as.character(year)) + 1, k = .draw, pol = value)
moc <- function(d, post, series) {
  est <- map_dfr(split(post, post$k), function(q) {
    dk <- inner_join(d, q, by = c("abb", "year")); stopifnot(nrow(dk) == nrow(d))
    map_dfr(lab$dv, function(y) {
      ds <- dk[is.finite(dk[[y]]), ]
      m <- feols(as.formula(paste(y, "~ scale(pol) | abb + region_year")), vcov = ~abb + region_year, data = ds)
      tibble(dv = y, b = coeftable(m)[1, 1], s = coeftable(m)[1, 2], n = m$nobs, y1 = max(ds$year))
    })
  })
  est %>% group_by(dv) %>%
    summarise(est = mean(b), se = sqrt(mean(s^2) + (1 + 1 / n()) * var(b)), nobs = first(n), last_year = max(y1)) %>%
    mutate(series = series)
}
series <- c("B&W data, 2000-2020", "Corrected data, 2000-2020", "Corrected and extended, 2000-2025")
res <- bind_rows(
  moc(bw5, draws(file.path(rep_dir, "policy_index_outputs/state_climate_policy_liberalism_posterior_sample.RDS")), series[1]),
  moc(co5 %>% filter(year <= 2020), draws(file.path(irt_dir, "irt_audited_1998_2020_posterior200.rds")), series[2]),
  moc(co5, draws(file.path(irt_dir, "irt_audited_1998_2026_posterior200.rds")), series[3])) %>%
  left_join(lab, by = "dv") %>%
  mutate(k = ifelse(panel == "d", 1, 100), unit = ifelse(panel == "d", "percentage points", "percent (100 x log points)"),
         est = est * k, se = se * k, t = est / se, p = 2 * pnorm(-abs(t)),
         series = factor(series, series[match(unique(series), series)])) %>%
  select(panel, dv, label, series, unit, est, se, t, p, nobs, last_year) %>% arrange(panel, match(dv, lab$dv), series)
write_csv(res, file.path(log_dir, "bw_figures_fig5_estimates.csv"))

coefplot <- function(pn, title, xlab, name, h) {
  d <- res %>% filter(panel == pn) %>% mutate(label = factor(label, rev(lab$label[lab$panel == pn])))
  pd <- position_dodge(width = -0.6, orientation = "y")
  save_fig(ggplot(d, aes(est, label, color = series)) +
    geom_vline(xintercept = 0, color = "grey60", linewidth = 0.4) +
    geom_linerange(aes(xmin = est - 1.96 * se, xmax = est + 1.96 * se), position = pd, linewidth = 0.4) +
    geom_linerange(aes(xmin = est - 1.645 * se, xmax = est + 1.645 * se), position = pd, linewidth = 1.1) +
    geom_point(position = pd, size = 1.8) +
    scale_color_manual(values = c("grey45", "#E69F00", "#0072B2")) +
    labs(title = title, x = xlab, y = NULL) + theme_fig + theme(legend.text = element_text(size = 8)), name, 6.8, h)
}
xl <- "Change per 1 SD stricter climate policy (%)"
coefplot("a", "Climate policy and CO2 emissions", xl, "fig5a_emissions", 2.7)
coefplot("b", "Climate policy and total energy production and use", xl, "fig5b_energy_totals", 3.6)
coefplot("c", "Climate policy and the state economy", xl, "fig5c_economy", 3.6)
coefplot("d", "Climate policy and the energy mix", "Change per 1 SD stricter climate policy (percentage points of share)",
         "fig5d_energy_by_source", 7)

# ---------------------------------------------------------------- Core findings table (Figures 1, 3, 4)
bwp <- bw %>% select(abb, year, climate, climate_lag1, co2percapita_current, rps_target)
b20 <- bwp %>% filter(year == 2020)
d1 <- function(d, i, a, b) mean(d[[i]][d$year == b]) - mean(d[[i]][d$year == a])
bchg <- chg(bwp, "climate", "co2percapita_current", 2000, 2019, 2020)
cchg <- chg(panel, "irt_audited_2020", "co2_elec_percapita_mt", 2000, 2019, 2020)
core <- tribble(~quantity, ~bw_data_2020, ~corrected_2020, ~extended,
  "Fig 1: average change in index since 2000 (SD)", d1(bwp, "climate", 2000, 2020), d1(panel, "irt_audited_2020", 2000, 2020), d1(panel, "irt_audited_2026", 2000, 2026),
  "Fig 1: states with a higher index than in 2000", sum(b20$climate > bwp$climate[bwp$year == 2000][match(b20$abb, bwp$abb[bwp$year == 2000])]),
    sum(p20$irt_audited_2020 > panel$irt_audited_2020[panel$year == 2000]), sum(p26$irt_audited_2026 > panel$irt_audited_2026[panel$year == 2000]),
  "Fig 3a: r, RPS target and index", cor(b20$rps_target, b20$climate), cor(p20$x_rps_binding_audited, p20$irt_audited_2020), cor(p26$x_rps_binding_audited, p26$irt_audited_2026),
  "Fig 3b: r, policy count and index", with(inner_join(cnt_bw, b20, by = "abb"), cor(n, climate)), cor(p20$n23, p20$irt_audited_2020), cor(p26$policy_count_22_complete, p26$irt_audited_2026),
  "Fig 4a: r, lagged index and log electricity CO2", cor(log(b20$co2percapita_current), b20$climate_lag1), cor(log(p20$co2_elec_percapita_mt), p20$irt_audited_2020_lag1), cor(xc$x, xc$y),
  "Fig 4b: r, change in index and change in electricity CO2", cor(bchg$x, bchg$y), cor(cchg$x, cchg$y), cor(dc$x, dc$y))
write_csv(core, file.path(log_dir, "bw_figures_core_findings.csv"))
print(as.data.frame(core %>% mutate(across(where(is.numeric), ~round(.x, 3)))))
print(as.data.frame(res %>% select(label, series, est, se, t, p, nobs, last_year) %>% mutate(across(c(est, se, t, p), ~round(.x, 3)))))
