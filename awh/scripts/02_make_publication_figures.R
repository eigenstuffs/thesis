#!/usr/bin/env Rscript
# AWH (APSR Win Hunt) - Step 2: Standalone Publication-Ready Figures (ggplot2)
# Follows publication-figures standards:
#   - 1 standalone graph per figure (zero facets / patchwork)
#   - 1 visual channel per variable (color only for grouping)
#   - Clean descriptive titles, zero subtitles/captionslop, zero in-plot text walls
#   - Okabe-Ito colorblind-safe palette, vector PDF + 300-DPI PNG

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(scales)
})

options(scipen = 999)
repo_root <- "/Users/bohrnsen/Documents/GitHub/thesis"
panel <- readRDS(file.path(repo_root, "awh/data_cache/master_panel.rds"))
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

save_both <- function(p, stem, w = 6.5, h = 4.2) {
  ggsave(file.path(fig_dir, paste0(stem, ".pdf")), p, width = w, height = h, device = cairo_pdf)
  ggsave(file.path(fig_dir, paste0(stem, ".png")), p, width = w, height = h, dpi = 300, bg = "white")
  message("Saved: ", stem)
}

# ==============================================================================
# Helper: Exact sunab event study on Full 50-state sample (1998-2020)
# Matches Branch C4 kill_c4_ratchet_horizon.R definitions
# ==============================================================================
prep_c4 <- panel %>%
  filter(!is.na(UnifiedRep)) %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(
    ctrl98 = first(LegControl[Year == min(Year)]),
    first_rep_flip = suppressWarnings(min(Year[FlipToUnifiedRep == 1], na.rm = TRUE)),
    first_dem_flip = suppressWarnings(min(Year[FlipToUnifiedDem == 1], na.rm = TRUE)),
    first_rep_flip = ifelse(is.infinite(first_rep_flip), 10000L, as.integer(first_rep_flip)),
    first_dem_flip = ifelse(is.infinite(first_dem_flip), 10000L, as.integer(first_dem_flip)),
    ever_rep = any(UnifiedRep == 1, na.rm = TRUE)
  ) %>%
  ungroup()

extract_sunab_es <- function(mod, label) {
  ct <- as.data.frame(coeftable(mod))
  ct$term <- rownames(ct)
  es <- ct %>%
    filter(grepl("^Year::", term)) %>%
    mutate(
      k = as.integer(sub("^Year::", "", term)),
      est = Estimate,
      se = `Std. Error`,
      lo = est - 1.96 * se,
      hi = est + 1.96 * se
    ) %>%
    filter(k >= -4, k <= 5) %>%
    select(k, est, se, lo, hi)
  bind_rows(es, tibble(k = -1L, est = 0, se = 0, lo = 0, hi = 0)) %>%
    arrange(k) %>%
    mutate(Group = label)
}

# ==============================================================================
# FIGURE 1: Asymmetric Policy Ratchet — Climate Policy Event Study (sunab, 50st)
# ==============================================================================
d_dem_all <- prep_c4 %>% filter(!is.na(climate_irt))
m_dem_irt <- feols(climate_irt ~ sunab(first_dem_flip, Year) | State + Year,
                   data = d_dem_all, vcov = ~State)

d_rep_clean <- prep_c4 %>%
  filter(!is.na(climate_irt),
         (ctrl98 != "UnifiedRep" & first_rep_flip < 10000L) | (!ever_rep))
m_rep_irt <- feols(climate_irt ~ sunab(first_rep_flip, Year) | State + Year,
                   data = d_rep_clean, vcov = ~State)

es_fig1 <- bind_rows(
  extract_sunab_es(m_dem_irt, "Democratic takeover"),
  extract_sunab_es(m_rep_irt, "Republican takeover (vs. never-Republican)")
) %>%
  mutate(k_pos = k + ifelse(Group == "Democratic takeover", -0.10, 0.10))

p1 <- ggplot(es_fig1, aes(x = k_pos, y = est, color = Group)) +
  geom_hline(yintercept = 0, color = "#666666", linewidth = 0.4) +
  geom_vline(xintercept = -0.5, linetype = "dashed", color = "#888888", linewidth = 0.4) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.14, linewidth = 0.55) +
  geom_line(linewidth = 0.75) +
  geom_point(size = 2.2) +
  scale_color_manual(values = c(
    "Democratic takeover" = col_blue,
    "Republican takeover (vs. never-Republican)" = col_red
  )) +
  scale_x_continuous(breaks = -4:5) +
  labs(
    title = "Democratic takeovers expand climate policy; Republican takeovers freeze growth",
    x = "Years relative to legislative party takeover (reference = -1)",
    y = "Climate policy liberalism change (IRT SD)"
  ) +
  theme_pub()

save_both(p1, "fig1_ratchet_event_study")

# ==============================================================================
# FIGURE 2: Asymmetric Caucus Polarization Event Study (sunab, 50st)
# ==============================================================================
m_dem_pol <- feols(Polarization ~ sunab(first_dem_flip, Year) | State + Year,
                   data = prep_c4, vcov = ~State)
d_rep_clean_pol <- prep_c4 %>%
  filter((ctrl98 != "UnifiedRep" & first_rep_flip < 10000L) | (!ever_rep))
m_rep_pol <- feols(Polarization ~ sunab(first_rep_flip, Year) | State + Year,
                   data = d_rep_clean_pol, vcov = ~State)

es_fig2 <- bind_rows(
  extract_sunab_es(m_dem_pol, "Democratic takeover"),
  extract_sunab_es(m_rep_pol, "Republican takeover")
) %>%
  mutate(k_pos = k + ifelse(Group == "Democratic takeover", -0.10, 0.10))

p2 <- ggplot(es_fig2, aes(x = k_pos, y = est, color = Group)) +
  geom_hline(yintercept = 0, color = "#666666", linewidth = 0.4) +
  geom_vline(xintercept = -0.5, linetype = "dashed", color = "#888888", linewidth = 0.4) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.14, linewidth = 0.55) +
  geom_line(linewidth = 0.75) +
  geom_point(size = 2.2) +
  scale_color_manual(values = c(
    "Democratic takeover" = col_blue,
    "Republican takeover" = col_red
  )) +
  scale_x_continuous(breaks = -4:5) +
  labs(
    title = "Republican takeovers raise polarization; Democratic takeovers leave it unchanged",
    x = "Years relative to legislative party takeover (reference = -1)",
    y = "Legislative polarization change (party-median gap)"
  ) +
  theme_pub()

save_both(p2, "fig2_asymmetric_polarization")

# ==============================================================================
# FIGURE 3: Pre-Registered 2017-2020 Solar Grid-Parity Regime Shift (Full 48st)
# ==============================================================================
es_c2 <- read.csv(file.path(out_dir, "kill_c2_event_study_1998_2020.csv")) %>%
  filter(domain == "Solar_UrbCtrl",
         split == "Full48_1998_2020",
         dv == "log1p_Solar_Share",
         component == "SolarCF_x_BaseIdeo") %>%
  bind_rows(tibble(Year = 2000L, est = 0, se = 0)) %>%
  arrange(Year) %>%
  filter(Year >= 2006) %>%
  mutate(
    lo = est - 1.96 * se,
    hi = est + 1.96 * se,
    Period = ifelse(Year >= 2017, "Holdout wave (2017-2020)", "Discovery period (2006-2016)")
  )

p3 <- ggplot(es_c2, aes(x = Year, y = est, color = Period)) +
  geom_hline(yintercept = 0, color = "#666666", linewidth = 0.4) +
  geom_vline(xintercept = 2016.5, linetype = "dashed", color = "#888888", linewidth = 0.4) +
  geom_line(aes(group = 1), color = "#666666", linewidth = 0.5, alpha = 0.7) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.25, linewidth = 0.55) +
  geom_point(size = 2.5) +
  scale_color_manual(values = c(
    "Discovery period (2006-2016)" = col_blue,
    "Holdout wave (2017-2020)" = col_red
  )) +
  scale_x_continuous(breaks = seq(2006, 2020, 2)) +
  labs(
    title = "Solar's blue-state policy gate closed after 2016 at grid parity",
    x = "Year (reference = 2000)",
    y = "Solar potential × conservatism (log1p share)"
  ) +
  theme_pub()

save_both(p3, "fig3_solar_grid_parity_shift")

# ==============================================================================
# FIGURE 4: Wind Geography Dominates Over RPS Mandates (48 Contiguous States, 1998-2020)
# ==============================================================================
sc_wind <- read.csv(file.path(out_dir, "kill_c2_state_changes_all.csv")) %>%
  filter(window == "1998_2020", !is.na(NREL_Wind_MeanCF)) %>%
  mutate(
    RPS_Group = ifelse(ZeroRPS_end == 1, "Zero binding RPS (2020)", "Positive binding RPS (2020)")
  )

p4 <- ggplot(sc_wind, aes(x = NREL_Wind_MeanCF * 100, y = d_Wind_Sh, color = RPS_Group)) +
  geom_smooth(method = "lm", se = TRUE, alpha = 0.14, linewidth = 0.8) +
  geom_point(size = 2.6, alpha = 0.9) +
  scale_color_manual(values = c(
    "Zero binding RPS (2020)" = col_red,
    "Positive binding RPS (2020)" = col_blue
  )) +
  labs(
    title = "Wind growth tracked wind potential, with zero-RPS states leading",
    x = "Mean wind capacity factor (NREL, %)",
    y = "Wind generation share change, 1998-2020 (pp)"
  ) +
  theme_pub()

save_both(p4, "fig4_wind_geography_vs_rps")

# ==============================================================================
# FIGURE 5: Costless-Transition Tight TOST Equivalence Bounds (49 Non-Bakken States)
# ==============================================================================
tost_df <- read.csv(file.path(out_dir, "kill_c2_economic_null_tost.csv")) %>%
  filter(block == "5A_Splits_Bakken",
         split == "Full_50_9820",
         sample == "No_ND",
         fe == "RegYr",
         wt == "Unwt",
         dv %in% c("log_RGDPpc", "log_JobsPC", "log_WagesPW", "log_ElecPrice")) %>%
  mutate(
    Outcome = factor(
      dv,
      levels = rev(c("log_RGDPpc", "log_JobsPC", "log_WagesPW", "log_ElecPrice")),
      labels = rev(c("Real GDP per capita", "Jobs per capita", "Wages per worker", "Electricity price"))
    ),
    Policy = ifelse(tr == "RPS_binding_lag1", "Binding RPS (+1 SD)", "Climate policy IRT (+1 SD)"),
    est_pct = est_1sd * 100,
    lo90_pct = lo90 * 100, hi90_pct = hi90 * 100,
    lo95_pct = lo95 * 100, hi95_pct = hi95 * 100
  )

p5 <- ggplot(tost_df, aes(x = est_pct, y = Outcome, color = Policy)) +
  geom_vline(xintercept = 0, color = "#444444", linewidth = 0.45) +
  geom_vline(xintercept = c(-3, 3), linetype = "dashed", color = "#999999", linewidth = 0.4) +
  geom_errorbar(aes(xmin = lo95_pct, xmax = hi95_pct), orientation = "y",
                position = position_dodge(width = 0.42), width = 0, linewidth = 0.55) +
  geom_errorbar(aes(xmin = lo90_pct, xmax = hi90_pct), orientation = "y",
                position = position_dodge(width = 0.42), width = 0, linewidth = 1.6) +
  geom_point(position = position_dodge(width = 0.42), size = 2.6) +
  scale_color_manual(values = c(
    "Binding RPS (+1 SD)" = col_blue,
    "Climate policy IRT (+1 SD)" = col_teal
  )) +
  scale_x_continuous(breaks = seq(-6, 8, 2)) +
  labs(
    title = "Climate policies show tight near-zero effects on GDP, jobs, and wages",
    x = "Change per 1 SD policy increase (%, 90% thick and 95% thin CIs)",
    y = NULL
  ) +
  theme_pub() +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = "#EAEAEA", linewidth = 0.35))

save_both(p5, "fig5_tost_economic_nulls")

# ==============================================================================
# FIGURE 6: TWFE Destroys Dynamic IRT Signal Reliability (Bergquist & Warshaw)
# ==============================================================================
rel_df <- read.csv(file.path(out_dir, "kill_c1_f4_posterior_reliability.csv")) %>%
  mutate(
    Spec = factor(
      FE_Level,
      levels = c("Raw_Pooled", "State + Year", "State + CensusRegion^Year", "State[Year] + Year"),
      labels = c("Pooled\n(no FE)", "State +\nYear FE", "State +\nRegion × Year FE", "State linear\ntrends + Year FE")
    )
  )

p6 <- ggplot(rel_df, aes(x = Spec, y = Reliability_Ratio * 100)) +
  geom_col(fill = col_blue, width = 0.56) +
  geom_hline(yintercept = 70, linetype = "dashed", color = "#777777", linewidth = 0.4) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20), expand = expansion(mult = c(0, 0.04))) +
  labs(
    title = "Fixed effects strip cross-state signal and collapse IRT policy reliability",
    x = "Fixed-effects specification",
    y = "Signal-to-total variance reliability (%)"
  ) +
  theme_pub() +
  theme(legend.position = "none")

save_both(p6, "fig6_irt_twfe_reliability")

cat("ALL 6 PUBLICATION FIGURES GENERATED SUCCESSFULLY.\n")
