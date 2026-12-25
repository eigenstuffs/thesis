#!/usr/bin/env Rscript
# AWH (APSR Win Hunt) - Wave 2 Standalone Publication-Ready Figures (ggplot2)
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
# FIGURE 7: Statutory Gas Tax Hikes Cut Per-Capita Gasoline Consumption (LP-DiD)
# Source: kill_w1_w1a_sunab_lpdid_eventstudy.csv (1998-2019 pre-COVID, >= $0.03)
# ==============================================================================
w1a_es <- read.csv(file.path(out_dir, "kill_w1_w1a_sunab_lpdid_eventstudy.csv")) %>%
  filter(
    method %in% c("LPDiD_RegYr_Bin03", "LPDiD_DLR_Bin03"),
    yr_max == 2019,
    subset == "All50",
    horizon >= -4, horizon <= 4
  ) %>%
  mutate(
    Spec = ifelse(method == "LPDiD_DLR_Bin03",
                  "107 contiguous border pairs (DLR)",
                  "All 50 states (Region × Year FE)")
  ) %>%
  select(Spec, horizon, est, se)

ref_rows_7 <- tibble(
  Spec = c("107 contiguous border pairs (DLR)", "All 50 states (Region × Year FE)"),
  horizon = -1L,
  est = 0,
  se = 0
)

df_fig7 <- bind_rows(w1a_es, ref_rows_7) %>%
  arrange(Spec, horizon) %>%
  mutate(
    pct = est * 100,
    lo = (est - 1.96 * se) * 100,
    hi = (est + 1.96 * se) * 100,
    h_pos = horizon + ifelse(Spec == "107 contiguous border pairs (DLR)", 0.11, -0.11)
  )

p7 <- ggplot(df_fig7, aes(x = h_pos, y = pct, color = Spec)) +
  geom_hline(yintercept = 0, color = "#666666", linewidth = 0.4) +
  geom_vline(xintercept = -0.5, linetype = "dashed", color = "#888888", linewidth = 0.4) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.14, linewidth = 0.55) +
  geom_line(linewidth = 0.75) +
  geom_point(size = 2.3) +
  scale_color_manual(values = c(
    "107 contiguous border pairs (DLR)" = col_blue,
    "All 50 states (Region × Year FE)" = col_red
  )) +
  scale_x_continuous(breaks = -4:4) +
  labs(
    title = "Statutory gasoline tax hikes cut per-capita fuel use with flat pre-trends",
    x = "Years relative to statutory gas tax hike ≥ $0.03/gal (1998-2019, ref = -1)",
    y = "Per-capita motor gasoline use change (%)"
  ) +
  theme_pub()

save_both(p7, "fig7_gastax_lpdid")

# ==============================================================================
# FIGURE 8: Residential Electricity Prices Beat Efficiency Mandates (1-SD Effect)
# Source: kill_w1_w1b_splits_prices_vs_mandates.csv (Full 50, 1998-2019 pre-COVID)
# ==============================================================================
term_order <- c(
  "log_Price_Elec_Res_L1",
  "elec_decoup_L1",
  "EERS_target_L1",
  "w_ee_21_L1",
  "RPS_binding_L1",
  "climate_irt_L1"
)
term_labels <- c(
  "Residential electricity price",
  "Utility revenue decoupling",
  "Efficiency standard (EERS)",
  "Energy efficiency index",
  "Binding RPS target",
  "Climate policy index (IRT)"
)

df_fig8 <- read.csv(file.path(out_dir, "kill_w1_w1b_splits_prices_vs_mandates.csv")) %>%
  filter(
    outcome == "log_Elec_Res_pc",
    split == "4a_Full50_98_19_preCOVID",
    spec %in% c("DLR_Weighted", "DLR_Weighted_StTrend"),
    term %in% term_order
  ) %>%
  mutate(
    Predictor = factor(term, levels = rev(term_order), labels = rev(term_labels)),
    Spec = ifelse(spec == "DLR_Weighted",
                  "Border pairs (Pair × Year FE)",
                  "Border pairs + state linear trends"),
    est_pct = pct_per_1sd,
    se_pct  = se * sd_x * 100,
    lo90 = ci90_1sd_lo,
    hi90 = ci90_1sd_hi,
    lo95 = est_pct - 1.96 * se_pct,
    hi95 = est_pct + 1.96 * se_pct
  )

p8 <- ggplot(df_fig8, aes(x = est_pct, y = Predictor, color = Spec)) +
  geom_vline(xintercept = 0, color = "#444444", linewidth = 0.45) +
  geom_vline(xintercept = c(-2, 2), linetype = "dashed", color = "#999999", linewidth = 0.4) +
  geom_errorbar(aes(xmin = lo95, xmax = hi95), orientation = "y",
                position = position_dodge(width = 0.44), width = 0, linewidth = 0.55) +
  geom_errorbar(aes(xmin = lo90, xmax = hi90), orientation = "y",
                position = position_dodge(width = 0.44), width = 0, linewidth = 1.65) +
  geom_point(position = position_dodge(width = 0.44), size = 2.6) +
  scale_color_manual(values = c(
    "Border pairs (Pair × Year FE)" = col_blue,
    "Border pairs + state linear trends" = col_teal
  )) +
  scale_x_continuous(breaks = seq(-8, 2, 2)) +
  labs(
    title = "Electricity prices cut residential demand far more than efficiency mandates",
    x = "Residential kWh/capita change per +1 SD predictor (%, 90% and 95% CIs)",
    y = NULL
  ) +
  theme_pub() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "#EAEAEA", linewidth = 0.35)
  )

save_both(p8, "fig8_elec_prices_vs_mandates", w = 7.0, h = 4.2)

# ==============================================================================
# FIGURE 9: The 1999 Cultural Realignment of State Climate Mandates (C3a)
# Source: redteam_r2_c3a_02_four_regimes.csv (Hist_MandBin_90_19, TWFE_CtrlGenPol_zDV)
# ==============================================================================
df_fig9 <- read.csv(file.path(out_dir, "redteam_r2_c3a_02_four_regimes.csv")) %>%
  filter(
    dv == "Hist_MandBin_90_19",
    spec == "TWFE_CtrlGenPol_zDV",
    regime %in% c("2_1990_1998", "3_1999_2007", "4_2008_2019")
  ) %>%
  mutate(
    Era = factor(
      regime,
      levels = c("2_1990_1998", "3_1999_2007", "4_2008_2019"),
      labels = c("1990-1998\n(pre-realignment)", "1999-2007\n(cultural realignment)", "2008-2019\n(post-lock-in)")
    ),
    Opinion = ifelse(term == "z_cult",
                     "Mass cultural conservatism",
                     "Mass economic conservatism"),
    lo = est - 1.96 * se,
    hi = est + 1.96 * se
  )

p9 <- ggplot(df_fig9, aes(x = Era, y = est, color = Opinion)) +
  geom_hline(yintercept = 0, color = "#666666", linewidth = 0.4) +
  geom_errorbar(aes(ymin = lo, ymax = hi),
                position = position_dodge(width = 0.32), width = 0.14, linewidth = 0.6) +
  geom_point(position = position_dodge(width = 0.32), size = 3.0) +
  scale_color_manual(values = c(
    "Mass cultural conservatism" = col_red,
    "Mass economic conservatism" = col_blue
  )) +
  labs(
    title = "State climate mandates flipped from economic to cultural sorting in 1999",
    x = "Historical policy era (within-state TWFE controlling for general policy)",
    y = "Mandate adoption change per +1 SD conservatism (SD)"
  ) +
  theme_pub()

save_both(p9, "fig9_cultural_realignment_1999")

# ==============================================================================
# FIGURE 10: Tight 107-Border-Pair TOST Equivalence Bounds (Macro + Residential Price)
# Sources: redteam_r1_c2c_2_macro_sainc6n_borderpairs_tost.csv & redteam_r1_c2c_1_sectoral_prices.csv
# ==============================================================================
tost_bp <- read.csv(file.path(out_dir, "redteam_r1_c2c_2_macro_sainc6n_borderpairs_tost.csv")) %>%
  filter(
    spec == "NoND47_BorderPairs",
    dv %in% c("log_RGDPpc", "log_JobsPC", "log_WagesPW", "log_CompPJ")
  )

tost_res <- read.csv(file.path(out_dir, "redteam_r1_c2c_1_sectoral_prices.csv")) %>%
  filter(
    spec == "BP107_PlusP98Yr",
    dv == "log_P_Res"
  )

dv_order <- c("log_RGDPpc", "log_JobsPC", "log_WagesPW", "log_CompPJ", "log_P_Res")
dv_labels <- c(
  "Real GDP per capita",
  "Jobs per capita",
  "Wages per worker",
  "Compensation per job (SAINC6N)",
  "Residential electricity price"
)

df_fig10 <- bind_rows(tost_bp, tost_res) %>%
  mutate(
    Outcome = factor(dv, levels = rev(dv_order), labels = rev(dv_labels)),
    Policy = ifelse(tr == "RPS_binding_lag1",
                    "Binding RPS (+1 SD)",
                    "Climate policy IRT (+1 SD)"),
    est_pct  = est_1sd * 100,
    lo90_pct = lo90 * 100,
    hi90_pct = hi90 * 100,
    lo95_pct = lo95 * 100,
    hi95_pct = hi95 * 100
  )

p10 <- ggplot(df_fig10, aes(x = est_pct, y = Outcome, color = Policy)) +
  geom_vline(xintercept = 0, color = "#444444", linewidth = 0.45) +
  geom_vline(xintercept = c(-2, 2), linetype = "dashed", color = "#999999", linewidth = 0.4) +
  geom_errorbar(aes(xmin = lo95_pct, xmax = hi95_pct), orientation = "y",
                position = position_dodge(width = 0.44), width = 0, linewidth = 0.55) +
  geom_errorbar(aes(xmin = lo90_pct, xmax = hi90_pct), orientation = "y",
                position = position_dodge(width = 0.44), width = 0, linewidth = 1.65) +
  geom_point(position = position_dodge(width = 0.44), size = 2.6) +
  scale_color_manual(values = c(
    "Binding RPS (+1 SD)" = col_blue,
    "Climate policy IRT (+1 SD)" = col_teal
  )) +
  scale_x_continuous(breaks = seq(-4, 4, 1)) +
  labs(
    title = "Border-pair models bound macro and household-rate impacts near zero",
    x = "Change per +1 SD policy increase (%, 90% and 95% CIs)",
    y = NULL
  ) +
  theme_pub() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "#EAEAEA", linewidth = 0.35)
  )

save_both(p10, "fig10_borderpair_tost_bounds", w = 7.0, h = 4.2)

# ==============================================================================
# FIGURE 11: EERS Adoption Cuts Industrial Rates Without Pre-Trends (107 Pairs)
# Source: kill_w2a_eers_event_studies.csv (SunAb_Pairs107_w)
# ==============================================================================
w2_es <- read.csv(file.path(out_dir, "kill_w2a_eers_event_studies.csv")) %>%
  filter(
    label == "SunAb_Pairs107_w",
    y %in% c("log_Price_Elec_Ind", "log_Price_Elec_Res"),
    method == "sunab",
    horizon >= -4, horizon <= 5
  ) %>%
  mutate(
    Sector = ifelse(y == "log_Price_Elec_Ind",
                    "Industrial electricity price",
                    "Residential electricity price")
  ) %>%
  select(Sector, horizon, est, se)

ref_rows_11 <- tibble(
  Sector = c("Industrial electricity price", "Residential electricity price"),
  horizon = -1L,
  est = 0,
  se = 0
)

df_fig11 <- bind_rows(w2_es, ref_rows_11) %>%
  arrange(Sector, horizon) %>%
  mutate(
    pct = est * 100,
    lo = (est - 1.96 * se) * 100,
    hi = (est + 1.96 * se) * 100,
    h_pos = horizon + ifelse(Sector == "Industrial electricity price", -0.11, 0.11)
  )

p11 <- ggplot(df_fig11, aes(x = h_pos, y = pct, color = Sector)) +
  geom_hline(yintercept = 0, color = "#666666", linewidth = 0.4) +
  geom_vline(xintercept = -0.5, linetype = "dashed", color = "#888888", linewidth = 0.4) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.14, linewidth = 0.55) +
  geom_line(linewidth = 0.75) +
  geom_point(size = 2.3) +
  scale_color_manual(values = c(
    "Industrial electricity price" = col_blue,
    "Residential electricity price" = col_red
  )) +
  scale_x_continuous(breaks = -4:5) +
  labs(
    title = "EERS adoption lowers industrial rates while residential rates pre-trend",
    x = "Years relative to EERS adoption (107 border pairs, Sun-Abraham, ref = -1)",
    y = "Electricity price change (%)"
  ) +
  theme_pub()

save_both(p11, "fig11_eers_industrial_rate_carveout")

cat("ALL 5 WAVE-2 PUBLICATION FIGURES GENERATED SUCCESSFULLY.\n")
