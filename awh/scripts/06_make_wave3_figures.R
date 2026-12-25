#!/usr/bin/env Rscript
# AWH (APSR Win Hunt) - Wave 3 Standalone Publication-Ready Figures (ggplot2)
# Follows publication-figures standards:
#   - 1 standalone graph per figure (zero facets / patchwork)
#   - 1 visual channel per variable (color only for grouping)
#   - Clean descriptive titles, zero subtitles/captionslop, zero in-plot text walls
#   - Okabe-Ito colorblind-safe palette, vector PDF + 300-DPI PNG

suppressPackageStartupMessages({
  library(tidyverse)
  library(scales)
})

options(scipen = 999)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
out_dir <- file.path(repo_root, "awh/outputs")
fig_dir <- file.path(repo_root, "awh/figures")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

# Okabe-Ito colorblind-safe palette
col_blue <- "#0072B2"
col_red  <- "#D55E00"
col_teal <- "#009E73"
col_grey <- "#555555"

theme_pub <- function() {
  theme_classic(base_size = 11) +
    theme(
      plot.title.position = "plot",
      plot.title = element_text(face = "bold", size = 11.2, hjust = 0, margin = margin(b = 10)),
      axis.title = element_text(size = 10, color = "#111111"),
      axis.text = element_text(size = 9.5, color = "#222222"),
      axis.line = element_line(color = "#333333", linewidth = 0.45),
      axis.ticks = element_line(color = "#333333", linewidth = 0.4),
      panel.grid.major.y = element_line(color = "#EAEAEA", linewidth = 0.35),
      panel.grid.major.x = element_blank(),
      legend.position = "top",
      legend.justification = "left",
      legend.title = element_blank(),
      legend.text = element_text(size = 9.8),
      legend.key.width = unit(1.4, "lines"),
      plot.margin = margin(12, 16, 12, 12)
    )
}

save_both <- function(p, stem, w = 6.6, h = 4.2) {
  ggsave(file.path(fig_dir, paste0(stem, ".pdf")), p, width = w, height = h, device = cairo_pdf)
  ggsave(file.path(fig_dir, paste0(stem, ".png")), p, width = w, height = h, dpi = 300, bg = "white")
  message("Saved: ", stem)
}

# ==============================================================================
# FIGURE 12: 1990 Infrastructure Capital Lock-In Predicts 2019 Carbon Intensity
# Source: kill_x1_03_cross_section_50states.csv (All 50 states, Discovery vs Holdout A)
# ==============================================================================
df_fig12 <- read.csv(file.path(out_dir, "kill_x1_03_cross_section_50states.csv")) %>%
  mutate(
    Split = ifelse(holdout_state, "Unseen Holdout A (10 states)", "Discovery sample (40 states)")
  )

p12 <- ggplot(df_fig12, aes(x = CI_Gross_90 * 1000, y = CI_Gross_2019 * 1000, color = Split)) +
  geom_smooth(aes(group = 1), method = "lm", se = TRUE, color = "#333333",
              fill = "#CCCCCC", alpha = 0.25, linewidth = 0.75) +
  geom_point(size = 2.8, alpha = 0.9) +
  scale_color_manual(values = c(
    "Discovery sample (40 states)" = col_blue,
    "Unseen Holdout A (10 states)" = col_red
  )) +
  labs(
    title = "1990 energy infrastructure predicts 2019 carbon intensity out of sample",
    x = "1990 gross carbon intensity (kg CO2 per MMBtu)",
    y = "2019 gross carbon intensity (kg CO2 per MMBtu)"
  ) +
  theme_pub()

save_both(p12, "fig12_1990_infra_vs_2019_ci")

# ==============================================================================
# FIGURE 13: 1990 Clean Air Act Title IV Exact 1995 Phase I Cliff (Cons vs Lib)
# Source: kill_x1_04_caa_yearly_eventstudy.csv (Coal >= 5%, excl AK, 42 states)
# ==============================================================================
caa_es <- read.csv(file.path(out_dir, "kill_x1_04_caa_yearly_eventstudy.csv")) %>%
  filter(
    spec %in% c("6_Full42_Conservative", "7_Full42_Liberal"),
    outcome == "log_SO2_CoalBTU",
    Year >= 1990, Year <= 2005
  ) %>%
  mutate(
    Group = ifelse(spec == "6_Full42_Conservative",
                   "Conservative coal states (24 states)",
                   "Liberal coal states (18 states)")
  ) %>%
  select(Group, Year, beta, se)

ref_13 <- tibble(
  Group = c("Conservative coal states (24 states)", "Liberal coal states (18 states)"),
  Year = 1994L,
  beta = 0,
  se = 0
)

df_fig13 <- bind_rows(caa_es, ref_13) %>%
  arrange(Group, Year) %>%
  mutate(
    lo = beta - 1.96 * se,
    hi = beta + 1.96 * se,
    yr_pos = Year + ifelse(Group == "Conservative coal states (24 states)", -0.12, 0.12)
  )

p13 <- ggplot(df_fig13, aes(x = yr_pos, y = beta, color = Group)) +
  geom_hline(yintercept = 0, color = "#666666", linewidth = 0.4) +
  geom_vline(xintercept = 1994.5, linetype = "dashed", color = "#888888", linewidth = 0.4) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.18, linewidth = 0.55) +
  geom_line(linewidth = 0.75) +
  geom_point(size = 2.2) +
  scale_color_manual(values = c(
    "Conservative coal states (24 states)" = col_red,
    "Liberal coal states (18 states)" = col_blue
  )) +
  scale_x_continuous(breaks = seq(1990, 2005, 2)) +
  labs(
    title = "1990 Clean Air Act Phase I cut coal sulfur identically in red and blue states",
    x = "Year (42 coal states, reference = 1994)",
    y = "Sulfur intensity change (log SO2 per coal BTU)"
  ) +
  theme_pub()

save_both(p13, "fig13_caa1995_phase1_cliff")

# ==============================================================================
# FIGURE 14: EERS Cuts Industrial Rates & Widens Res/Ind Ratio in Regulated PUCs
# Source: redteam_r4_w2a1_bothreg_lpdid.csv (59 Both-Regulated Border Pairs)
# ==============================================================================
r4_es <- read.csv(file.path(out_dir, "redteam_r4_w2a1_bothreg_lpdid.csv")) %>%
  filter(
    y %in% c("log_Price_Elec_Ind", "log_Elec_ResInd_Ratio"),
    horizon >= -4, horizon <= 5
  ) %>%
  mutate(
    Series = ifelse(y == "log_Price_Elec_Ind",
                    "Industrial electricity price",
                    "Residential-to-industrial rate ratio")
  ) %>%
  select(Series, horizon, est, se)

ref_14 <- tibble(
  Series = c("Industrial electricity price", "Residential-to-industrial rate ratio"),
  horizon = -1L,
  est = 0,
  se = 0
)

df_fig14 <- bind_rows(r4_es, ref_14) %>%
  arrange(Series, horizon) %>%
  mutate(
    pct = est * 100,
    lo = (est - 1.96 * se) * 100,
    hi = (est + 1.96 * se) * 100,
    h_pos = horizon + ifelse(Series == "Industrial electricity price", -0.11, 0.11)
  )

p14 <- ggplot(df_fig14, aes(x = h_pos, y = pct, color = Series)) +
  geom_hline(yintercept = 0, color = "#666666", linewidth = 0.4) +
  geom_vline(xintercept = -0.5, linetype = "dashed", color = "#888888", linewidth = 0.4) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.14, linewidth = 0.55) +
  geom_line(linewidth = 0.75) +
  geom_point(size = 2.3) +
  scale_color_manual(values = c(
    "Industrial electricity price" = col_blue,
    "Residential-to-industrial rate ratio" = col_red
  )) +
  scale_x_continuous(breaks = -4:5) +
  labs(
    title = "In regulated PUC states, EERS cuts industrial rates with flat pre-trends",
    x = "Years relative to EERS adoption (59 regulated border pairs, LP-DiD, ref = -1)",
    y = "Price or rate-ratio change (%)"
  ) +
  theme_pub()

save_both(p14, "fig14_eers_regulated_lpdid")

# ==============================================================================
# FIGURE 15: The Statutory Veto / Voluntary Ceiling Across 49 Bicameral States
# Source: kill_x3_1_1_transition_matrix.csv (Full49_93_20, 6 ordinal policies)
# ==============================================================================
tm <- read.csv(file.path(out_dir, "kill_x3_1_1_transition_matrix.csv")) %>%
  filter(split == "Full49_93_20") %>%
  select(LegRegime, rate_0_to_1_pct, rate_0_to_2_pct, rate_1_to_2_pct) %>%
  pivot_longer(
    cols = starts_with("rate_"),
    names_to = "Transition",
    values_to = "Rate"
  ) %>%
  mutate(
    Transition = factor(
      Transition,
      levels = c("rate_0_to_1_pct", "rate_0_to_2_pct", "rate_1_to_2_pct"),
      labels = c("Voluntary / exec order\n(0 -> 1)", "Binding statute\n(0 -> 2)", "Statutory escalation\n(1 -> 2)")
    ),
    Regime = factor(
      LegRegime,
      levels = c("UnifiedDem", "SplitLeg", "UnifiedRep"),
      labels = c("Unified Democratic", "Split legislature", "Unified Republican")
    )
  )

p15 <- ggplot(tm, aes(x = Transition, y = Rate, fill = Regime)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.64) +
  scale_fill_manual(values = c(
    "Unified Democratic" = col_blue,
    "Split legislature" = col_teal,
    "Unified Republican" = col_red
  )) +
  scale_y_continuous(limits = c(0, 6), breaks = seq(0, 6, 1), expand = expansion(mult = c(0, 0.04))) +
  labs(
    title = "Republican and split legislatures veto statutes while leaving voluntary action intact",
    x = "Annual policy transition across 6 ordinal climate laws (49 states, 1993-2020)",
    y = "Annual transition rate (%)"
  ) +
  theme_pub()

save_both(p15, "fig15_statutory_veto_transitions", w = 6.8, h = 4.2)

# ==============================================================================
# FIGURE 16: 25 Leave-One-Policy-Out IRT Audit on Electric CO2 (Exact Rubin's Rules)
# Source: kill_x4_2c_loo25_rubin_exact.csv (Full50_2000_2020, RegYr_vcovState)
# ==============================================================================
clean_pol_label <- function(x) {
  recode(
    x,
    "BASELINE_FULL" = "Full 25-policy baseline",
    "x_RPS_targets_bindingonly" = "Drop binding RPS target",
    "x_eers" = "Drop EERS target",
    "environment_publicbenefit_funds_21" = "Drop public benefit funds",
    "community_solar" = "Drop community solar",
    "environment_ghg_cap_21" = "Drop GHG cap-and-trade",
    "climate_action_plan_21" = "Drop climate action plan",
    "pace_21" = "Drop PACE financing",
    "w_complete_streets_21" = "Drop complete streets",
    "w_ee_21" = "Drop energy efficiency target",
    "w_gg_rr_21" = "Drop GHG reporting",
    "w_low_income_ee_21" = "Drop low-income efficiency",
    "w4_environment_state_rps_21" = "Drop ordinal RPS",
    "w4_electric_decoupling_21" = "Drop electric decoupling",
    "w4_gas_decoupling_21" = "Drop gas decoupling",
    "w_ghg_targets_21" = "Drop GHG targets",
    "w_mgpo_21" = "Drop green power option",
    "w_Environment_Solar_TaxCredit_21" = "Drop solar tax credit",
    "w_environment_state_nepas_21" = "Drop state NEPA",
    "netmeter_yearadopted_21" = "Drop net metering",
    "public_building_standards" = "Drop building standards",
    "fgd_21" = "Drop fuel disclosure",
    "ghg_standards_21" = "Drop GHG standards",
    "environment_CA_car_emissions_standards_21" = "Drop CA car standards",
    "environment_preemption_naturalgasbans" = "Drop gas-ban preemption",
    "z_gasoline_tax" = "Drop gasoline tax",
    .default = x
  )
}

loo_df <- read.csv(file.path(out_dir, "kill_x4_2c_loo25_rubin_exact.csv")) %>%
  filter(
    window == "Full50_2000_2020",
    spec == "RegYr_vcovState",
    dv == "log_Elec_CO2_pc"
  ) %>%
  mutate(
    Label = clean_pol_label(dropped_policy),
    Status = case_when(
      dropped_policy == "BASELINE_FULL" ~ "Baseline (p < 0.05)",
      p_val < 0.05 ~ "Stays p < 0.05",
      TRUE ~ "Loses p < 0.05 (11/25)"
    ),
    lo = est - 1.96 * tot_se,
    hi = est + 1.96 * tot_se
  ) %>%
  arrange(desc(est)) %>%
  mutate(Label = factor(Label, levels = Label))

p16 <- ggplot(loo_df, aes(x = est, y = Label, color = Status)) +
  geom_vline(xintercept = 0, color = "#444444", linewidth = 0.45) +
  geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y", width = 0, linewidth = 0.6) +
  geom_point(size = 2.3) +
  scale_color_manual(values = c(
    "Baseline (p < 0.05)" = "#111111",
    "Stays p < 0.05" = col_blue,
    "Loses p < 0.05 (11/25)" = col_red
  )) +
  labs(
    title = "Dropping single policies breaks significance in the climate IRT emissions model",
    x = "Electric CO2 per capita effect (log pts, 173-draw Rubin's Rules 95% CIs)",
    y = NULL
  ) +
  theme_pub() +
  theme(
    axis.text.y = element_text(size = 8.4),
    legend.text = element_text(size = 9.0),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "#EAEAEA", linewidth = 0.35)
  )

save_both(p16, "fig16_loo25_irt_fragility", w = 7.4, h = 6.2)

cat("ALL 5 WAVE-3 PUBLICATION FIGURES GENERATED SUCCESSFULLY.\n")
