#!/usr/bin/env Rscript
# 02_make_publication_figures.R
# Builds 8 standalone, publication-ready ggplot2 figures (PDF + 350-DPI PNG)
# Strictly obeys publication-figures standards:
#   - One graph per figure (zero faceting/patchwork)
#   - One visual channel per variable (color OR shape, never double-encoded)
#   - Descriptive direct titles, zero captionslop, zero floating in-plot text
#   - Colorblind-safe Okabe-Ito palette, crisp theme_classic(), zero clipping

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(scales)
  library(ragg)
})

base_dir <- "/Users/bohrnsen/Documents/GitHub/thesis/awh_theory"
out_dir  <- file.path(base_dir, "outputs")
fig_dir  <- file.path(base_dir, "figures")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

OI_BLUE   <- "#0072B2"
OI_ORANGE <- "#D55E00"
OI_GREEN  <- "#009E73"
OI_PURPLE <- "#CC79A7"
OI_SKY    <- "#56B4E9"
OI_GOLD   <- "#E69F00"
OI_GREY   <- "#4D4D4D"

pub_theme <- function(base_size = 10.5) {
  theme_classic(base_size = base_size) +
    theme(
      plot.title.position = "plot",
      plot.title = element_text(face = "bold", size = base_size + 1.2, hjust = 0, margin = margin(b = 8)),
      axis.title = element_text(size = base_size - 0.3, color = "#1A1A1A"),
      axis.text = element_text(size = base_size - 1, color = "#333333"),
      axis.line = element_line(color = "#333333", linewidth = 0.5),
      axis.ticks = element_line(color = "#333333", linewidth = 0.4),
      panel.grid.major.y = element_line(color = "#EBEBEB", linewidth = 0.35),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      legend.position = "top",
      legend.location = "plot",
      legend.justification = "left",
      legend.title = element_blank(),
      legend.text = element_text(size = base_size - 1),
      legend.margin = margin(t = 0, b = 10),
      legend.background = element_blank(),
      legend.key = element_blank(),
      plot.margin = margin(10, 16, 10, 12)
    )
}

save_pub <- function(p, name, width = 7.0, height = 4.4) {
  pdf_path <- file.path(fig_dir, paste0(name, ".pdf"))
  png_path <- file.path(fig_dir, paste0(name, ".png"))
  ggsave(pdf_path, plot = p, width = width, height = height, units = "in", device = cairo_pdf)
  ggsave(png_path, plot = p, width = width, height = height, units = "in", dpi = 350, device = ragg::agg_png)
  cat("Saved:", name, "\n")
}

# ==============================================================================
# FIG 1: Endogenous Collapse of Climate Policy Dimensionality (1999-2026, Full 50)
# ==============================================================================
dim_df <- read_csv(file.path(out_dir, "kill_t3_arm3b_dimensionality_1999_2026.csv"), show_col_types = FALSE) %>%
  filter(sample == "Full50") %>%
  mutate(series = recode(mode,
                         "AllActive21"    = "All active policies (21 items)",
                         "Fixed1999Items" = "Fixed 1999 baseline panel (13 items)"))

p1 <- ggplot(dim_df, aes(x = year, y = lam1_lam2, color = series)) +
  geom_line(linewidth = 1.05) +
  geom_point(size = 1.8) +
  scale_color_manual(values = c("All active policies (21 items)" = OI_BLUE,
                                "Fixed 1999 baseline panel (13 items)" = OI_ORANGE)) +
  scale_x_continuous(breaks = seq(2000, 2026, by = 4)) +
  scale_y_continuous(breaks = 1:6) +
  coord_cartesian(ylim = c(1, 6.2)) +
  labs(
    title = "State climate policy collapsed into a single partisan dimension after 2008",
    x = "Year (50 states)",
    y = "First-to-second eigenvalue ratio (PC1 / PC2)"
  ) +
  pub_theme()

save_pub(p1, "fig01_dimensionality_collapse_1999_2026", width = 7.0, height = 4.3)

# ==============================================================================
# FIG 2: Gas-Ban Preemption Horse Race (Full 50, Standardized LPM HC3)
# ==============================================================================
pre_df <- read_csv(file.path(out_dir, "kill_t5_arm1_horserace_coefs.csv"), show_col_types = FALSE) %>%
  filter(sample == "Full_50", method == "LPM_HC3", model == "LPM_ABC", term != "(Intercept)") %>%
  mutate(
    label = recode(term,
      "z_ideo"         = "Legislative conservatism (1 SD)",
      "z_res_gas"      = "Residential gas heating share (1 SD)",
      "z_mining"       = "Oil, gas, and mining GDP share (1 SD)",
      "RegulatedPUC"   = "Regulated utility monopoly (0/1)",
      "z_urban"        = "Urban population share (1 SD)",
      "z_urban_x_ideo" = "Urban share x conservatism (1 SD)"
    ),
    group = ifelse(term == "z_ideo", "Partisan ideology", "Material and urban controls"),
    ci_lo = est - 1.96 * se,
    ci_hi = est + 1.96 * se
  ) %>%
  arrange(est) %>%
  mutate(label = factor(label, levels = label))

p2 <- ggplot(pre_df, aes(x = est, y = label, color = group)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#777777", linewidth = 0.5) +
  geom_errorbar(aes(xmin = ci_lo, xmax = ci_hi), orientation = "y", width = 0.22, linewidth = 0.85) +
  geom_point(size = 3.0) +
  scale_color_manual(values = c("Partisan ideology" = OI_ORANGE,
                                "Material and urban controls" = OI_GREY)) +
  scale_x_continuous(breaks = seq(-0.3, 0.5, by = 0.2)) +
  coord_cartesian(xlim = c(-0.30, 0.55)) +
  labs(
    title = "Partisan ideology drives the 27-state gas preemption wave, not gas dependence",
    x = "Effect on gas-ban preemption probability by 2026 (95% CI, 50 states)",
    y = NULL
  ) +
  pub_theme() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "#EBEBEB", linewidth = 0.35)
  )

save_pub(p2, "fig02_preemption_horserace_full50", width = 7.2, height = 4.2)

# ==============================================================================
# FIG 3: Venue-Visibility Durability Law (Discovery 35 vs Unseen Holdout 15)
# ==============================================================================
rr_df <- read_csv(file.path(out_dir, "kill_t5_arm4_rate_ratios.csv"), show_col_types = FALSE) %>%
  filter(sample %in% c("Discovery_35", "Holdout_15", "Full_50"),
         test != "Within_GHG_Exec_vs_Stat_Fisher") %>%
  mutate(
    se_log_rr = sqrt(1 / ev1 + 1 / ev2),
    ci_lo = exp(log(ratio) - 1.96 * se_log_rr),
    ci_hi = exp(log(ratio) + 1.96 * se_log_rr),
    sample_lbl = recode(sample,
      "Discovery_35" = "Discovery (35 states)",
      "Holdout_15"   = "Holdout (15 states)",
      "Full_50"      = "Full 50 states"
    ),
    sample_lbl = factor(sample_lbl, levels = c("Discovery (35 states)", "Holdout (15 states)", "Full 50 states")),
    test_lbl = recode(test,
      "Blue_Salient_vs_Buried"         = "Blue states: salient voter vs. buried utility",
      "Blue_NoACC2_Salient_vs_Buried"  = "Blue states: salient vs. buried (excl. ACC II)",
      "Exec_vs_Stat_All22"             = "All policies: executive vs. statutory",
      "PUC_vs_Stat_All22"              = "All policies: PUC order vs. statutory",
      "Bind11_ExecPUC_vs_Stat"         = "Binding only: executive/PUC vs. statutory",
      "Bind11_NoACC2_ExecPUC_vs_Stat"  = "Binding only: exec/PUC vs. stat. (excl. ACC II)"
    )
  )

test_order <- rev(c(
  "Blue states: salient voter vs. buried utility",
  "All policies: executive vs. statutory",
  "All policies: PUC order vs. statutory",
  "Blue states: salient vs. buried (excl. ACC II)",
  "Binding only: executive/PUC vs. statutory",
  "Binding only: exec/PUC vs. stat. (excl. ACC II)"
))
rr_df$test_lbl <- factor(rr_df$test_lbl, levels = test_order)

p3 <- ggplot(rr_df, aes(x = ratio, y = test_lbl, color = sample_lbl)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "#777777", linewidth = 0.5) +
  geom_errorbar(aes(xmin = ci_lo, xmax = ci_hi),
                orientation = "y", width = 0.22, linewidth = 0.75,
                position = position_dodge(width = 0.58)) +
  geom_point(size = 2.5, position = position_dodge(width = 0.58)) +
  scale_color_manual(values = c("Discovery (35 states)" = OI_SKY,
                                "Holdout (15 states)"   = OI_ORANGE,
                                "Full 50 states"        = OI_BLUE)) +
  scale_x_log10(breaks = c(1, 2, 4, 8, 16, 32)) +
  coord_cartesian(xlim = c(0.45, 42)) +
  labs(
    title = "Executive, PUC, and salient voter rules snap back far faster than statutes",
    x = "Annual retrenchment rate ratio, 1998-2026 (log scale, 95% CI)",
    y = NULL
  ) +
  pub_theme() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "#EBEBEB", linewidth = 0.35)
  )

save_pub(p3, "fig03_venue_visibility_durability_full50", width = 7.4, height = 4.7)

# ==============================================================================
# FIG 4: Policy Bifurcation vs Real Outcomes (Era x Ideology, Full 50 State+Year FE)
# ==============================================================================
panel <- readRDS(file.path(base_dir, "data/theory_panel_1998_2026.rds")) %>%
  filter(abb != "DC")

sd_map <- tibble(
  outcome = c("policy_count_binding", "lbnl_rps_effective_target_pct", "wind_plus_solar_pct", "ln_co2_total_pc"),
  y_sd = c(
    sd(panel$policy_count_binding, na.rm = TRUE),
    sd(panel$lbnl_rps_effective_target_pct, na.rm = TRUE),
    sd(panel$wind_plus_solar_pct, na.rm = TRUE),
    sd(panel$ln_co2_total_pc, na.rm = TRUE)
  )
)

era_df <- read_csv(file.path(out_dir, "kill_t5_arm3_era_twfe.csv"), show_col_types = FALSE) %>%
  filter(sample == "Full_50", ideo_var == "z_pre21_ideo",
         outcome %in% sd_map$outcome) %>%
  left_join(sd_map, by = "outcome") %>%
  mutate(
    est_sd = est / y_sd,
    se_sd  = se / y_sd
  )

ref_rows <- tibble(
  outcome = sd_map$outcome,
  era = "1_1998_2008",
  est_sd = 0,
  se_sd = 0
)

era_plot <- bind_rows(
  ref_rows,
  era_df %>% select(outcome, era, est_sd, se_sd)
) %>%
  mutate(
    era_lbl = recode(era,
      "1_1998_2008" = "1998-2008\n(Reference)",
      "2_2009_2014" = "2009-2014",
      "3_2015_2020" = "2015-2020",
      "4_2021_2026" = "2021-2026"
    ),
    era_lbl = factor(era_lbl, levels = c("1998-2008\n(Reference)", "2009-2014", "2015-2020", "2021-2026")),
    out_lbl = recode(outcome,
      "policy_count_binding"          = "Binding climate policies (count)",
      "lbnl_rps_effective_target_pct" = "Effective RPS target (%)",
      "wind_plus_solar_pct"           = "Wind + solar generation share (%)",
      "ln_co2_total_pc"               = "Total CO2 per capita (log)"
    ),
    out_lbl = factor(out_lbl, levels = c(
      "Binding climate policies (count)",
      "Effective RPS target (%)",
      "Wind + solar generation share (%)",
      "Total CO2 per capita (log)"
    )),
    ci_lo = est_sd - 1.96 * se_sd,
    ci_hi = est_sd + 1.96 * se_sd
  )

p4 <- ggplot(era_plot, aes(x = era_lbl, y = est_sd, color = out_lbl, group = out_lbl)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#777777", linewidth = 0.5) +
  geom_errorbar(aes(ymin = ci_lo, ymax = ci_hi), width = 0.12, linewidth = 0.7,
                position = position_dodge(width = 0.28)) +
  geom_line(linewidth = 0.9, position = position_dodge(width = 0.28)) +
  geom_point(size = 2.6, position = position_dodge(width = 0.28)) +
  scale_color_manual(values = c(
    "Binding climate policies (count)"  = OI_BLUE,
    "Effective RPS target (%)"          = OI_SKY,
    "Wind + solar generation share (%)" = OI_GREEN,
    "Total CO2 per capita (log)"        = OI_ORANGE
  )) +
  labs(
    title = "Partisan policy sorting surged after 2008 while renewables and CO2 stayed flat",
    x = "Period (State + Year FE, clustered by state, 50 states)",
    y = "Conservative-state shift (outcome SD)"
  ) +
  pub_theme() +
  guides(color = guide_legend(nrow = 2))

save_pub(p4, "fig04_policy_bifurcation_vs_real_outcomes", width = 7.1, height = 4.7)

# ==============================================================================
# FIG 5: LBNL Non-RPS Share of Annual U.S. Capacity Additions (Wind vs Utility Solar)
# ==============================================================================
lbnl_yr <- read_csv(file.path(out_dir, "hunt3_lbnl_yearly_by_tech.csv"), show_col_types = FALSE) %>%
  filter(tech_grp %in% c("Wind", "Utility Solar"),
         (tech_grp == "Wind" & year >= 2005) | (tech_grp == "Utility Solar" & year >= 2010)) %>%
  mutate(tech_lbl = recode(tech_grp,
    "Wind" = "Wind",
    "Utility Solar" = "Utility-scale solar"
  ))

p5 <- ggplot(lbnl_yr, aes(x = year, y = pct_non_rps, color = tech_lbl)) +
  geom_hline(yintercept = 50, linetype = "dashed", color = "#777777", linewidth = 0.55) +
  geom_line(linewidth = 1.05) +
  geom_point(size = 2.0) +
  scale_color_manual(values = c("Wind" = OI_BLUE, "Utility-scale solar" = OI_ORANGE)) +
  scale_x_continuous(breaks = seq(2005, 2025, by = 5)) +
  scale_y_continuous(breaks = seq(0, 100, by = 25), labels = function(x) paste0(x, "%")) +
  coord_cartesian(ylim = c(0, 100)) +
  labs(
    title = "Clean power flipped from RPS mandates to Non-RPS markets as costs hit parity",
    x = "Installation year (LBNL June 2026)",
    y = "Non-RPS share of U.S. capacity additions (%)"
  ) +
  pub_theme()

save_pub(p5, "fig05_lbnl_parity_flip_wind_vs_solar", width = 7.0, height = 4.3)

# ==============================================================================
# FIG 6: Three-Technology Parity Gradient (Balanced 1-vs-1 Shapley Policy Share, Full 48)
# ==============================================================================
shap_df <- read_csv(file.path(out_dir, "kill_t1_01_shapley_inversion.csv"), show_col_types = FALSE) %>%
  filter(sample == "Full_48",
         outcome %in% c("windgen_pct", "solargen_pct", "solar_dist_share_tot_elec"),
         year >= 2012) %>%
  mutate(tech_lbl = recode(outcome,
    "solar_dist_share_tot_elec" = "Rooftop / distributed solar (pre-parity)",
    "solargen_pct"              = "Utility-scale solar (mid-inversion)",
    "windgen_pct"               = "Wind (post-parity)"
  ),
  tech_lbl = factor(tech_lbl, levels = c(
    "Rooftop / distributed solar (pre-parity)",
    "Utility-scale solar (mid-inversion)",
    "Wind (post-parity)"
  )))

p6 <- ggplot(shap_df, aes(x = year, y = sh1_pol, color = tech_lbl)) +
  geom_hline(yintercept = 50, linetype = "dashed", color = "#777777", linewidth = 0.55) +
  geom_line(linewidth = 1.05) +
  geom_point(size = 2.1) +
  scale_color_manual(values = c(
    "Rooftop / distributed solar (pre-parity)" = OI_GREEN,
    "Utility-scale solar (mid-inversion)"      = OI_ORANGE,
    "Wind (post-parity)"                       = OI_BLUE
  )) +
  scale_x_continuous(breaks = c(2012, 2014, 2016, 2018, 2020, 2022, 2024, 2025)) +
  scale_y_continuous(breaks = seq(0, 100, by = 25), labels = function(x) paste0(x, "%")) +
  coord_cartesian(ylim = c(0, 100)) +
  labs(
    title = "Geography overtook policy for wind and utility solar, not rooftop solar",
    x = "Year (48 contiguous states)",
    y = "Policy share of explained variance (%)"
  ) +
  pub_theme() +
  guides(color = guide_legend(nrow = 2))

save_pub(p6, "fig06_three_tech_parity_gradient_shapley", width = 7.0, height = 4.7)

# ==============================================================================
# FIG 7: Conservative-State Share of New Utility Solar & Wind Generation (TWh)
# ==============================================================================
twh_df <- read_csv(file.path(out_dir, "kill_t1_01_growth_twh_inversion.csv"), show_col_types = FALSE) %>%
  filter(window %in% c("2010->2015", "2015->2020", "2020->2025"),
         (sample == "Full_50" & tech %in% c("solar", "wind")) |
         (sample == "Full_49_NoTX" & tech == "solar") |
         (sample == "Full_47_NoTXCAFL" & tech == "solar")) %>%
  mutate(
    series = case_when(
      sample == "Full_50" & tech == "wind"          ~ "Wind (all 50 states)",
      sample == "Full_50" & tech == "solar"         ~ "Utility solar (all 50 states)",
      sample == "Full_49_NoTX" & tech == "solar"    ~ "Utility solar (excl. Texas)",
      sample == "Full_47_NoTXCAFL" & tech == "solar"~ "Utility solar (excl. TX, CA, FL)"
    ),
    series = factor(series, levels = c(
      "Wind (all 50 states)",
      "Utility solar (all 50 states)",
      "Utility solar (excl. Texas)",
      "Utility solar (excl. TX, CA, FL)"
    )),
    win_lbl = recode(window,
      "2010->2015" = "2010-2015",
      "2015->2020" = "2015-2020",
      "2020->2025" = "2020-2025"
    ),
    win_lbl = factor(win_lbl, levels = c("2010-2015", "2015-2020", "2020-2025"))
  )

p7 <- ggplot(twh_df, aes(x = win_lbl, y = pct_twh_red, color = series, group = series)) +
  geom_hline(yintercept = 50, linetype = "dashed", color = "#777777", linewidth = 0.55) +
  geom_line(linewidth = 1.0) +
  geom_point(size = 2.8) +
  scale_color_manual(values = c(
    "Wind (all 50 states)"             = OI_BLUE,
    "Utility solar (all 50 states)"    = OI_ORANGE,
    "Utility solar (excl. Texas)"      = OI_GOLD,
    "Utility solar (excl. TX, CA, FL)" = OI_PURPLE
  )) +
  scale_y_continuous(breaks = seq(0, 80, by = 20), labels = function(x) paste0(x, "%")) +
  coord_cartesian(ylim = c(0, 92)) +
  labs(
    title = "Conservative states built 72% of new utility solar and 81% of new wind (2020-25)",
    x = "Five-year generation growth window",
    y = "Conservative-state share of new U.S. TWh (%)"
  ) +
  pub_theme() +
  guides(color = guide_legend(nrow = 2))

save_pub(p7, "fig07_red_state_clean_twh_inversion", width = 7.1, height = 4.6)

# ==============================================================================
# FIG 8: Coastal RPS Compliance-Cost Burden Trap (Full 50, Discovery vs Holdout 15)
# ==============================================================================
cost_df <- read_csv(file.path(out_dir, "kill_t1_04_rps_cost_by_state50.csv"), show_col_types = FALSE) %>%
  filter(!is.na(ln_solar_cap), !is.na(mean_cost_pct)) %>%
  mutate(
    split_lbl = recode(split,
      "discovery" = "Discovery states (n = 14)",
      "holdout"   = "Unseen holdout states (n = 9)"
    ),
    split_lbl = factor(split_lbl, levels = c("Discovery states (n = 14)", "Unseen holdout states (n = 9)"))
  )

p8 <- ggplot(cost_df, aes(x = ln_solar_cap, y = mean_cost_pct, color = split_lbl)) +
  geom_smooth(aes(group = 1), method = "lm", se = TRUE, color = "#333333", fill = "#DDDDDD", linewidth = 0.8) +
  geom_point(size = 3.0, alpha = 0.9) +
  scale_color_manual(values = c(
    "Discovery states (n = 14)"     = OI_BLUE,
    "Unseen holdout states (n = 9)" = OI_ORANGE
  )) +
  scale_y_continuous(breaks = seq(0, 12, by = 3), labels = function(x) paste0(x, "%")) +
  coord_cartesian(ylim = c(-1.5, 13.5)) +
  labs(
    title = "Land-scarce coastal RPS states pay up to 10x higher retail compliance bills",
    x = "Developable solar land potential (log NREL MW capacity)",
    y = "Mean 2021-2025 RPS compliance cost (% of retail bill)"
  ) +
  pub_theme()

save_pub(p8, "fig08_coastal_rps_cost_land_scarcity", width = 7.0, height = 4.4)

cat("\nALL 8 PUBLICATION FIGURES REGENERATED CLEANLY.\n")
