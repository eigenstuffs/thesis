#!/usr/bin/env Rscript
# hunt1_04_border_leakage.R
# STRICT QUARANTINE: Discovery 35 states ONLY (split == "discovery")
# Border pairs STRICTLY filtered to BOTH State1 %in% discovery & State2 %in% discovery!
# Part 3: Interstate Border Leakage Spillover Test (1998-2025)
#   1) State-panel neighbor-exposure TWFE (State + Year FE, clustered by abb)
#   2) Staggered event studies (sunab & LP-DiD) for never-capped border states
#   3) Dyadic border-pair difference regressions (PairID + Year FE, 2-way clustered)
#   4) Grid/Market Heterogeneity: Same-ISO/Interconnect vs Different, Deregulated vs Regulated
#   5) Case-level inspection of NJ/VA RGGI reversals & PA/WV/OR/NC/KY/ID border episodes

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

disc_states <- sort(unique(df$abb))
stopifnot(length(disc_states) == 35, all(df$split == "discovery"), !("DC" %in% disc_states))

# Load borders and IMMEDIATELY quarantine to Discovery-Discovery ONLY
borders_raw <- read_csv(file.path(base_dir, "awh/data_cache/state_borders.csv"), show_col_types = FALSE)
borders <- borders_raw %>% filter(State1 %in% disc_states & State2 %in% disc_states)
rm(borders_raw)
stopifnot(all(borders$State1 %in% disc_states), all(borders$State2 %in% disc_states))

# 2. ASSIGN INTERCONNECTION AND PRIMARY WHOLESALE ISO/RTO TO DISCOVERY 35 (factual grid topology)
grid_meta <- tribble(
  ~abb, ~interconnect, ~iso_primary,
  "AK", "Alaska",   "NonISO_AK",
  "HI", "Hawaii",   "NonISO_HI",
  "CA", "Western",  "CAISO",
  "ID", "Western",  "WECC_NonISO",
  "MT", "Western",  "WECC_NonISO",
  "NM", "Western",  "WECC_NonISO",
  "OR", "Western",  "WECC_NonISO",
  "UT", "Western",  "WECC_NonISO",
  "WA", "Western",  "WECC_NonISO",
  "WY", "Western",  "WECC_NonISO",
  "MA", "Eastern",  "ISONE",
  "ME", "Eastern",  "ISONE",
  "RI", "Eastern",  "ISONE",
  "VT", "Eastern",  "ISONE",
  "MD", "Eastern",  "PJM",
  "NJ", "Eastern",  "PJM",
  "OH", "Eastern",  "PJM",
  "PA", "Eastern",  "PJM",
  "VA", "Eastern",  "PJM",
  "WV", "Eastern",  "PJM",
  "IL", "Eastern",  "PJM_MISO",
  "IN", "Eastern",  "MISO_PJM",
  "KY", "Eastern",  "NonISO_SE_PJM",
  "NC", "Eastern",  "NonISO_SE_PJM",
  "AR", "Eastern",  "MISO",
  "IA", "Eastern",  "MISO",
  "MS", "Eastern",  "MISO",
  "ND", "Eastern",  "MISO_SPP",
  "WI", "Eastern",  "MISO",
  "KS", "Eastern",  "SPP",
  "NE", "Eastern",  "SPP",
  "OK", "Eastern",  "SPP",
  "FL", "Eastern",  "NonISO_SE",
  "GA", "Eastern",  "NonISO_SE",
  "SC", "Eastern",  "NonISO_SE"
)
stopifnot(setequal(grid_meta$abb, disc_states))

# Clean shared-RTO/ISO helper (true if two states share an organized wholesale RTO/ISO!)
shares_rto <- function(a, b) {
  rto_sets <- list(
    ISONE = c("MA", "ME", "RI", "VT"),
    PJM   = c("MD", "NJ", "PA", "WV", "OH", "VA", "IL", "IN", "KY", "NC"),
    MISO  = c("IA", "IL", "IN", "KY", "MS", "MT", "ND", "WI", "AR"),
    SPP   = c("KS", "NE", "ND", "OK", "AR", "NM", "MT")
  )
  any(sapply(rto_sets, function(s) (a %in% s) && (b %in% s)))
}

# Build directed pairs with grid metadata
dir_pairs <- bind_rows(
  borders %>% select(abb = State1, nbr = State2, PairID),
  borders %>% select(abb = State2, nbr = State1, PairID)
) %>%
  left_join(grid_meta %>% rename(self_ic = interconnect, self_iso = iso_primary), by = "abb") %>%
  left_join(grid_meta %>% rename(nbr = abb, nbr_ic = interconnect, nbr_iso = iso_primary), by = "nbr") %>%
  rowwise() %>%
  mutate(
    same_interconnect = as.integer(self_ic == nbr_ic),
    same_rto = as.integer(shares_rto(abb, nbr)),
    # Note: CAISO-WECC has active EIM / bilateral transmission (Pacific DC Intertie + AC Intertie)
    same_ic_west = as.integer(self_ic == "Western" & nbr_ic == "Western")
  ) %>%
  ungroup()

cat("=== DISCOVERY-DISCOVERY BORDER TOPOLOGY ===\n")
cat(sprintf("Undirected pairs: %d | Directed pairs: %d | Same Interconnect: %d/%d | Same RTO: %d/%d\n",
            nrow(borders), nrow(dir_pairs),
            sum(dir_pairs$same_interconnect)/2, nrow(borders),
            sum(dir_pairs$same_rto)/2, nrow(borders)))

# 3. PREPARE STATE OUTCOMES & CONSTRUCT NEIGHBOR EXPOSURE PANEL (1998-2025)
sd_irt <- sd(df$irt_audited_2026[df$year >= 1998 & df$year <= 2025], na.rm = TRUE)

st_df <- df %>%
  filter(year >= 1998, year <= 2025) %>%
  arrange(abb, year) %>%
  mutate(
    p_irt_sd       = irt_audited_2026 / sd_irt,
    p_rps_aud_10pp = x_rps_binding_audited / 10,
    p_rps_eff_10pp = lbnl_rps_effective_target_pct / 10,
    p_cap          = environment_ghg_cap_audited,
    p_cap_enact    = environment_ghg_cap_audited_enactment,
    elisb_mbtu_pc  = (ELISB * 1000) / pop,
    ln_totalgen_pc = ifelse(totalgen_mwh > 0, log(totalgen_mwh / pop), NA_real_),
    ln_coalgen_pc  = ifelse(coalgen_mwh > 0, log(coalgen_mwh / pop), NA_real_),
    ln_gasgen_pc   = ifelse(gasgen_mwh > 0, log(gasgen_mwh / pop), NA_real_),
    fossil_gen_mwh = coalgen_mwh + gasgen_mwh + oilgen_mwh,
    ln_fossilgen_pc= ifelse(fossil_gen_mwh > 0, log(fossil_gen_mwh / pop), NA_real_),
    coal_mwh_pc    = coalgen_mwh / pop,
    gas_mwh_pc     = gasgen_mwh / pop,
    net_export_mwh_pc = (totalgen_mwh - elec_sales_total_mwh) / pop
  ) %>%
  left_join(grid_meta, by = "abb")

# Merge neighbor policies onto directed pairs by year
nbr_panel <- dir_pairs %>%
  inner_join(
    st_df %>% select(nbr = abb, year, nbr_pop = pop, nbr_sales = elec_sales_total_mwh,
                     nbr_cap = p_cap, nbr_cap_enact = p_cap_enact,
                     nbr_rps_aud = p_rps_aud_10pp, nbr_rps_eff = p_rps_eff_10pp,
                     nbr_irt = p_irt_sd, nbr_dereg = EverDeregulated),
    by = "nbr", relationship = "many-to-many"
  ) %>%
  group_by(abb, year) %>%
  summarise(
    n_nbrs = n(),
    nbr_cap_any       = as.integer(any(nbr_cap > 0, na.rm = TRUE)),
    nbr_cap_share     = mean(nbr_cap, na.rm = TRUE),
    nbr_cap_popwt     = weighted.mean(nbr_cap, w = nbr_pop, na.rm = TRUE),
    nbr_cap_saleswt   = weighted.mean(nbr_cap, w = nbr_sales, na.rm = TRUE),
    nbr_cap_enact_any = as.integer(any(nbr_cap_enact > 0, na.rm = TRUE)),
    nbr_cap_enact_sh  = mean(nbr_cap_enact, na.rm = TRUE),
    nbr_cap_same_rto  = as.integer(any(nbr_cap > 0 & same_rto == 1, na.rm = TRUE)),
    nbr_cap_same_ic   = as.integer(any(nbr_cap > 0 & same_interconnect == 1, na.rm = TRUE)),
    nbr_rps_eff_mean  = mean(nbr_rps_eff, na.rm = TRUE),
    nbr_rps_eff_max   = ifelse(all(is.na(nbr_rps_eff)), NA_real_, max(nbr_rps_eff, na.rm = TRUE)),
    nbr_rps_eff_popwt = ifelse(all(is.na(nbr_rps_eff)), NA_real_, weighted.mean(nbr_rps_eff, w = nbr_pop, na.rm = TRUE)),
    nbr_rps_aud_mean  = mean(nbr_rps_aud, na.rm = TRUE),
    nbr_rps_aud_max   = max(nbr_rps_aud, na.rm = TRUE),
    nbr_irt_mean      = mean(nbr_irt, na.rm = TRUE),
    nbr_irt_popwt     = weighted.mean(nbr_irt, w = nbr_pop, na.rm = TRUE),
    .groups = "drop"
  )

sp_df <- st_df %>%
  inner_join(nbr_panel, by = c("abb", "year")) %>% # 32 states with >=1 Discovery neighbor
  arrange(abb, year) %>%
  group_by(abb) %>%
  mutate(
    ever_self_cap = as.integer(any(p_cap > 0, na.rm = TRUE)),
    across(
      c(p_cap, p_cap_enact, p_rps_eff_10pp, p_rps_aud_10pp, p_irt_sd,
        nbr_cap_any, nbr_cap_share, nbr_cap_popwt, nbr_cap_saleswt,
        nbr_cap_enact_any, nbr_cap_enact_sh, nbr_cap_same_rto, nbr_cap_same_ic,
        nbr_rps_eff_mean, nbr_rps_eff_max, nbr_rps_eff_popwt,
        nbr_rps_aud_mean, nbr_rps_aud_max, nbr_irt_mean, nbr_irt_popwt),
      ~dplyr::lag(.x, 1),
      .names = "{.col}_l1"
    ),
    # Also compute gap = neighbor minus self
    rps_eff_gap_l1 = nbr_rps_eff_mean_l1 - p_rps_eff_10pp_l1,
    irt_gap_l1     = nbr_irt_mean_l1 - p_irt_sd_l1
  ) %>%
  ungroup()

cat(sprintf("Spillover panel: %d state-years across %d Discovery states (%d never-capped, %d ever-capped)\n\n",
            nrow(sp_df), n_distinct(sp_df$abb),
            n_distinct(sp_df$abb[sp_df$ever_self_cap == 0]),
            n_distinct(sp_df$abb[sp_df$ever_self_cap == 1])))

# 4. DESCRIPTIVES FIRST: CASE-BY-CASE TRAJECTORIES OF THE 6 NON-CAPPED CAP-BORDER STATES
cat("=== CASE-BY-CASE BORDER LEAKAGE DESCRIPTIVES (6 NON-CAPPED BORDER STATES) ===\n")
# Check PA (MD/NJ 2009, NJ exit 2012, NJ rejoin 2020), WV (MD 2009, VA 2021), OR (CA 2013, WA 2023),
# NC (VA 2021), KY (VA 2021), ID (WA 2023)
border_cases <- tribble(
  ~abb, ~shock_yr, ~label,
  "PA", 2009, "PA (borders MD, NJ -> RGGI 2009)",
  "WV", 2009, "WV (borders MD -> RGGI 2009; VA 2021)",
  "OR", 2013, "OR (borders CA -> Cap 2013; WA 2023)",
  "NC", 2021, "NC (borders VA -> RGGI 2021)",
  "KY", 2021, "KY (borders VA -> RGGI 2021)",
  "ID", 2023, "ID (borders WA -> CCA 2023)"
)

case_rows <- list()
for (i in seq_len(nrow(border_cases))) {
  st <- border_cases$abb[i]
  sy <- border_cases$shock_yr[i]
  sub <- sp_df %>% filter(abb == st)
  pre  <- sub %>% filter(year >= sy - 4, year <= sy - 1)
  post <- sub %>% filter(year >= sy, year <= min(2025, sy + 4))
  case_rows[[i]] <- tibble(
    case = border_cases$label[i],
    gts_pre = mean(pre$gen_to_sales, na.rm = TRUE),
    gts_post = mean(post$gen_to_sales, na.rm = TRUE),
    d_ln_gts = mean(post$ln_gen_to_sales, na.rm = TRUE) - mean(pre$ln_gen_to_sales, na.rm = TRUE),
    d_elisb_sh = mean(post$elisb_net_import_share, na.rm = TRUE) - mean(pre$elisb_net_import_share, na.rm = TRUE),
    d_ln_co2 = mean(post$ln_co2_elec_pc, na.rm = TRUE) - mean(pre$ln_co2_elec_pc, na.rm = TRUE),
    d_ln_sales = mean(post$ln_sales_pc, na.rm = TRUE) - mean(pre$ln_sales_pc, na.rm = TRUE),
    d_coal_pct = mean(post$coalgen_pct, na.rm = TRUE) - mean(pre$coalgen_pct, na.rm = TRUE),
    d_gas_pct  = mean(post$gasgen_pct, na.rm = TRUE) - mean(pre$gasgen_pct, na.rm = TRUE)
  )
}
case_tbl <- bind_rows(case_rows)
write_csv(case_tbl, file.path(out_dir, "hunt1_border_cases_raw_changes.csv"))
print(case_tbl, width = 180)

# Compare to never-capped, never-border-exposed mean changes around 2009 and 2021!
ctrl_states <- sp_df %>% group_by(abb) %>%
  summarise(ev_self = max(p_cap), ev_nbr = max(nbr_cap_any), .groups = "drop") %>%
  filter(ev_self == 0 & ev_nbr == 0) %>% pull(abb)
cat("\nBenchmark: 17 Never-Capped, Never-Border-Exposed Discovery states:\n")
for (sy in c(2009, 2013, 2021)) {
  sub <- sp_df %>% filter(abb %in% ctrl_states)
  pre  <- sub %>% filter(year >= sy - 4, year <= sy - 1)
  post <- sub %>% filter(year >= sy, year <= min(2025, sy + 4))
  cat(sprintf("  Window %d-%d vs %d-%d: d_ln_gts=%+.3f, d_elisb_sh=%+.3f, d_ln_co2=%+.3f, d_ln_sales=%+.3f, d_gas_pct=%+.1f\n",
              sy, min(2025, sy+4), sy-4, sy-1,
              mean(post$ln_gen_to_sales) - mean(pre$ln_gen_to_sales),
              mean(post$elisb_net_import_share, na.rm = TRUE) - mean(pre$elisb_net_import_share, na.rm = TRUE),
              mean(post$ln_co2_elec_pc) - mean(pre$ln_co2_elec_pc),
              mean(post$ln_sales_pc) - mean(pre$ln_sales_pc),
              mean(post$gasgen_pct) - mean(pre$gasgen_pct)))
}

# 5. PART 3A: STATE-PANEL NEIGHBOR EXPOSURE TWFE (State + Year FE, clustered by abb)
cat("\n=== PART 3A: NEIGHBOR EXPOSURE TWFE (State + Year FE, controlling for own policy) ===\n")
sp_outcomes <- c("ln_gen_to_sales", "net_export_mwh_pc", "elisb_net_import_share", "elisb_mbtu_pc",
                 "ln_co2_elec_pc", "ln_co2_per_mwh", "ln_sales_pc",
                 "ln_totalgen_pc", "coal_mwh_pc", "gas_mwh_pc", "coalgen_pct", "gasgen_pct")

sp_specs <- list(
  # All 32 states (1998-2025 & 2000-2025), controlling for own policy
  list(tag = "all32_cap_any_l1",     d = sp_df %>% filter(year >= 2000), rhs = "nbr_cap_any_l1 + p_cap_l1", focal = "nbr_cap_any_l1"),
  list(tag = "all32_cap_share_l1",   d = sp_df %>% filter(year >= 2000), rhs = "nbr_cap_share_l1 + p_cap_l1", focal = "nbr_cap_share_l1"),
  list(tag = "all32_cap_popwt_l1",   d = sp_df %>% filter(year >= 2000), rhs = "nbr_cap_popwt_l1 + p_cap_l1", focal = "nbr_cap_popwt_l1"),
  list(tag = "all32_cap_t0",         d = sp_df %>% filter(year >= 2000), rhs = "nbr_cap_any + p_cap", focal = "nbr_cap_any"),
  list(tag = "all32_cap_enact_l1",   d = sp_df %>% filter(year >= 2000), rhs = "nbr_cap_enact_any_l1 + p_cap_enact_l1", focal = "nbr_cap_enact_any_l1"),
  list(tag = "all32_rps_eff_mean_l1",d = sp_df %>% filter(year >= 2001), rhs = "nbr_rps_eff_mean_l1 + p_rps_eff_10pp_l1", focal = "nbr_rps_eff_mean_l1"),
  list(tag = "all32_rps_eff_popwt_l1",d = sp_df %>% filter(year >= 2001), rhs = "nbr_rps_eff_popwt_l1 + p_rps_eff_10pp_l1", focal = "nbr_rps_eff_popwt_l1"),
  list(tag = "all32_rps_aud_mean_l1",d = sp_df %>% filter(year >= 2000), rhs = "nbr_rps_aud_mean_l1 + p_rps_aud_10pp_l1", focal = "nbr_rps_aud_mean_l1"),
  list(tag = "all32_irt_mean_l1",    d = sp_df %>% filter(year >= 2000), rhs = "nbr_irt_mean_l1 + p_irt_sd_l1", focal = "nbr_irt_mean_l1"),
  # Cleanest spillover subsample: NEVER-CAPPED focal states only (23 states!)
  list(tag = "uncapped23_cap_any_l1",   d = sp_df %>% filter(year >= 2000, ever_self_cap == 0), rhs = "nbr_cap_any_l1", focal = "nbr_cap_any_l1"),
  list(tag = "uncapped23_cap_popwt_l1", d = sp_df %>% filter(year >= 2000, ever_self_cap == 0), rhs = "nbr_cap_popwt_l1", focal = "nbr_cap_popwt_l1"),
  list(tag = "uncapped23_cap_t0",       d = sp_df %>% filter(year >= 2000, ever_self_cap == 0), rhs = "nbr_cap_any", focal = "nbr_cap_any"),
  list(tag = "uncapped23_cap_enact_l1", d = sp_df %>% filter(year >= 2000, ever_self_cap == 0), rhs = "nbr_cap_enact_any_l1", focal = "nbr_cap_enact_any_l1"),
  list(tag = "uncapped23_cap_samerto_l1",d = sp_df %>% filter(year >= 2000, ever_self_cap == 0), rhs = "nbr_cap_same_rto_l1", focal = "nbr_cap_same_rto_l1"),
  list(tag = "uncapped23_rps_eff_mean_l1",d = sp_df %>% filter(year >= 2001, ever_self_cap == 0), rhs = "nbr_rps_eff_mean_l1 + p_rps_eff_10pp_l1", focal = "nbr_rps_eff_mean_l1"),
  # Exclude VT from all32
  list(tag = "all31noVT_cap_popwt_l1",  d = sp_df %>% filter(year >= 2000, abb != "VT"), rhs = "nbr_cap_popwt_l1 + p_cap_l1", focal = "nbr_cap_popwt_l1"),
  list(tag = "all31noVT_rps_eff_mean_l1",d = sp_df %>% filter(year >= 2001, abb != "VT"), rhs = "nbr_rps_eff_mean_l1 + p_rps_eff_10pp_l1", focal = "nbr_rps_eff_mean_l1")
)

sp_rows <- list()
for (sp in sp_specs) {
  for (y in sp_outcomes) {
    dsub <- sp$d %>% filter(!is.na(.data[[y]]))
    m <- tryCatch(feols(as.formula(paste0(y, " ~ ", sp$rhs, " | abb + year")), data = dsub, cluster = ~abb),
                  error = function(e) NULL)
    if (is.null(m)) next
    ct <- coeftable(m)
    if (!(sp$focal %in% rownames(ct))) next
    sp_rows[[length(sp_rows) + 1]] <- tibble(
      spec = sp$tag, outcome = y, focal = sp$focal,
      beta = ct[sp$focal, 1], se = ct[sp$focal, 2], tstat = ct[sp$focal, 3], pval = ct[sp$focal, 4],
      n = nobs(m), n_states = n_distinct(dsub$abb)
    )
  }
}
sp_twfe_df <- bind_rows(sp_rows)
write_csv(sp_twfe_df, file.path(out_dir, "hunt1_border_spillover_twfe.csv"))

core_sp_y <- c("ln_gen_to_sales", "elisb_net_import_share", "ln_co2_elec_pc", "ln_co2_per_mwh", "ln_sales_pc", "gas_mwh_pc", "coal_mwh_pc")
print(
  sp_twfe_df %>%
    filter(outcome %in% core_sp_y) %>%
    mutate(cell = sprintf("%.3f (%.3f)%s", beta, se,
                          ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.1, "*", ""))))) %>%
    select(spec, outcome, cell) %>%
    pivot_wider(names_from = outcome, values_from = cell) %>%
    select(spec, all_of(core_sp_y)),
  n = 25, width = 195
)

# 6. PART 3B: STAGGERED EVENT STUDY (sunab) ON NEVER-CAPPED STATES EXPOSED TO NEIGHBOR CAP
cat("\n=== PART 3B: STAGGERED EVENT STUDY (sunab) FOR NEIGHBOR CAP ADOPTION ON 23 NEVER-CAPPED STATES ===\n")
nbr_cohorts <- sp_df %>%
  filter(ever_self_cap == 0) %>%
  group_by(abb) %>%
  summarise(
    g_nbr_cap   = ifelse(any(nbr_cap_any > 0, na.rm = TRUE), min(year[nbr_cap_any > 0], na.rm = TRUE), 10000),
    g_nbr_enact = ifelse(any(nbr_cap_enact_any > 0, na.rm = TRUE), min(year[nbr_cap_enact_any > 0], na.rm = TRUE), 10000),
    g_nbr_rto   = ifelse(any(nbr_cap_same_rto > 0, na.rm = TRUE), min(year[nbr_cap_same_rto > 0], na.rm = TRUE), 10000),
    .groups = "drop"
  )
cat("Neighbor-cap cohorts among 23 never-capped Discovery states:\n")
print(nbr_cohorts %>% filter(g_nbr_cap < 10000 | g_nbr_enact < 10000), n = 15)

sp_es_df <- sp_df %>% filter(ever_self_cap == 0) %>% left_join(nbr_cohorts, by = "abb")

sp_es_diag <- list()
sp_es_full <- list()
for (gcol in c("g_nbr_cap", "g_nbr_enact", "g_nbr_rto")) {
  for (y in c("ln_gen_to_sales", "net_export_mwh_pc", "elisb_net_import_share", "ln_co2_elec_pc",
              "ln_co2_per_mwh", "ln_sales_pc", "gas_mwh_pc", "coal_mwh_pc", "gasgen_pct", "coalgen_pct")) {
    d2 <- sp_es_df %>% filter(!is.na(.data[[y]]))
    m <- tryCatch(feols(as.formula(paste0(y, " ~ sunab(", gcol, ", year, ref.p = -1) | abb + year")),
                        data = d2, cluster = ~abb), error = function(e) NULL)
    if (is.null(m)) next
    ct <- as.data.frame(coeftable(m))
    ct$term <- rownames(ct)
    ct <- ct %>%
      mutate(rel_t = suppressWarnings(as.integer(sub("^year::", "", term))),
             shock = gcol, outcome = y, n = nobs(m)) %>%
      filter(!is.na(rel_t), rel_t >= -5, rel_t <= 8) %>%
      rename(beta = Estimate, se = `Std. Error`, tstat = `t value`, pval = `Pr(>|t|)`)
    sp_es_full[[length(sp_es_full) + 1]] <- as_tibble(ct)

    pre_p <- NA_real_
    wt <- tryCatch(wald(m, keep = "^year::-(2|3|4|5)$", print = FALSE), error = function(e) NULL)
    if (!is.null(wt)) pre_p <- as.numeric(wt["p"])

    att_post <- tryCatch({
      s_att <- summary(m, agg = "att")
      c(est = s_att$coeftable[1, 1], se = s_att$coeftable[1, 2], p = s_att$coeftable[1, 4])
    }, error = function(e) c(est = NA_real_, se = NA_real_, p = NA_real_))

    sp_es_diag[[length(sp_es_diag) + 1]] <- tibble(
      shock = gcol, outcome = y,
      att = att_post["est"], att_se = att_post["se"], att_p = att_post["p"],
      pre_wald_p = pre_p,
      b_m4 = ifelse(any(ct$rel_t == -4), ct$beta[ct$rel_t == -4], NA_real_),
      b_m2 = ifelse(any(ct$rel_t == -2), ct$beta[ct$rel_t == -2], NA_real_),
      b_p0 = ifelse(any(ct$rel_t == 0),  ct$beta[ct$rel_t == 0],  NA_real_),
      b_p2 = ifelse(any(ct$rel_t == 2),  ct$beta[ct$rel_t == 2],  NA_real_),
      b_p4 = ifelse(any(ct$rel_t == 4),  ct$beta[ct$rel_t == 4],  NA_real_),
      b_p6 = ifelse(any(ct$rel_t == 6),  ct$beta[ct$rel_t == 6],  NA_real_),
      n = nobs(m)
    )
  }
}
sp_es_diag_df <- bind_rows(sp_es_diag)
write_csv(sp_es_diag_df, file.path(out_dir, "hunt1_border_sunab_summary.csv"))
write_csv(bind_rows(sp_es_full), file.path(out_dir, "hunt1_border_sunab_full.csv"))

print(
  sp_es_diag_df %>%
    mutate(att_str = sprintf("%.3f (%.3f)%s", att, att_se,
                             ifelse(att_p < 0.01, "***", ifelse(att_p < 0.05, "**", ifelse(att_p < 0.1, "*", ""))))) %>%
    select(shock, outcome, att_str, pre_wald_p, b_m4, b_m2, b_p0, b_p2, b_p4, b_p6),
  n = 35, width = 180
)

# 7. PART 3C: DYADIC CONTIGUOUS BORDER-PAIR DIFFERENCE DESIGN (43 DISCOVERY-DISCOVERY PAIRS)
# PairID + Year FE, two-way clustered by State1 + State2
cat("\n=== PART 3C: DYADIC BORDER-PAIR DIFFERENCES (43 Discovery-Discovery Pairs, PairID + Year FE) ===\n")
dyad_df <- borders %>%
  left_join(grid_meta %>% rename(State1 = abb, ic1 = interconnect, iso1 = iso_primary), by = "State1") %>%
  left_join(grid_meta %>% rename(State2 = abb, ic2 = interconnect, iso2 = iso_primary), by = "State2") %>%
  rowwise() %>%
  mutate(same_ic = as.integer(ic1 == ic2), same_rto = as.integer(shares_rto(State1, State2))) %>%
  ungroup() %>%
  inner_join(
    st_df %>% select(State1 = abb, year, dereg1 = EverDeregulated,
                     cap1 = p_cap, cap_en1 = p_cap_enact, rps1 = p_rps_eff_10pp, rps_a1 = p_rps_aud_10pp, irt1 = p_irt_sd,
                     co2_1 = ln_co2_elec_pc, sales_1 = ln_sales_pc, gts_1 = ln_gen_to_sales, ci_1 = ln_co2_per_mwh,
                     elisb_1 = elisb_net_import_share, gas_1 = gas_mwh_pc, coal_1 = coal_mwh_pc, p_elec_1 = ln_p_elec_all),
    by = "State1", relationship = "many-to-many"
  ) %>%
  inner_join(
    st_df %>% select(State2 = abb, year, dereg2 = EverDeregulated,
                     cap2 = p_cap, cap_en2 = p_cap_enact, rps2 = p_rps_eff_10pp, rps_a2 = p_rps_aud_10pp, irt2 = p_irt_sd,
                     co2_2 = ln_co2_elec_pc, sales_2 = ln_sales_pc, gts_2 = ln_gen_to_sales, ci_2 = ln_co2_per_mwh,
                     elisb_2 = elisb_net_import_share, gas_2 = gas_mwh_pc, coal_2 = coal_mwh_pc, p_elec_2 = ln_p_elec_all),
    by = c("State2", "year")
  ) %>%
  arrange(PairID, year) %>%
  group_by(PairID) %>%
  mutate(
    d_cap     = cap1 - cap2,
    d_cap_l1  = dplyr::lag(d_cap, 1),
    d_cap_en_l1 = dplyr::lag(cap_en1 - cap_en2, 1),
    d_rps_l1  = dplyr::lag(rps1 - rps2, 1),
    d_rpsa_l1 = dplyr::lag(rps_a1 - rps_a2, 1),
    d_irt_l1  = dplyr::lag(irt1 - irt2, 1),
    d_co2     = co2_1 - co2_2,
    d_sales   = sales_1 - sales_2,
    d_gts     = gts_1 - gts_2,
    d_ci      = ci_1 - ci_2,
    d_elisb   = elisb_1 - elisb_2,
    d_gas     = gas_1 - gas_2,
    d_coal    = coal_1 - coal_2,
    d_pelec   = p_elec_1 - p_elec_2,
    any_dereg = as.integer(dereg1 == 1 | dereg2 == 1),
    both_dereg= as.integer(dereg1 == 1 & dereg2 == 1),
    no_vt     = as.integer(State1 != "VT" & State2 != "VT")
  ) %>%
  ungroup()

dyad_res <- list()
for (sub_spec in list(
  list(name = "all43_pairs",     d = dyad_df %>% filter(year >= 2000)),
  list(name = "noVT_42_pairs",   d = dyad_df %>% filter(year >= 2000, no_vt == 1)),
  list(name = "same_rto_pairs",  d = dyad_df %>% filter(year >= 2000, same_rto == 1, no_vt == 1)),
  list(name = "diff_rto_pairs",  d = dyad_df %>% filter(year >= 2000, same_rto == 0, no_vt == 1)),
  list(name = "any_dereg_pairs", d = dyad_df %>% filter(year >= 2000, any_dereg == 1, no_vt == 1)),
  list(name = "both_reg_pairs",  d = dyad_df %>% filter(year >= 2000, any_dereg == 0, no_vt == 1))
)) {
  for (x in c("d_cap_l1", "d_cap_en_l1", "d_rps_l1", "d_irt_l1")) {
    for (y in c("d_co2", "d_sales", "d_gts", "d_ci", "d_elisb", "d_gas", "d_coal", "d_pelec")) {
      d2 <- sub_spec$d %>% filter(!is.na(.data[[y]]), !is.na(.data[[x]]))
      if (nrow(d2) < 40 || sd(d2[[x]]) == 0) next
      m <- tryCatch(feols(as.formula(paste0(y, " ~ ", x, " | PairID + year")),
                          data = d2, cluster = ~State1 + State2), error = function(e) NULL)
      if (is.null(m)) next
      ct <- coeftable(m)
      dyad_res[[length(dyad_res) + 1]] <- tibble(
        sample = sub_spec$name, policy = x, outcome = y,
        beta = ct[1, 1], se = ct[1, 2], tstat = ct[1, 3], pval = ct[1, 4],
        n = nobs(m), n_pairs = n_distinct(d2$PairID)
      )
    }
  }
}
dyad_out <- bind_rows(dyad_res)
write_csv(dyad_out, file.path(out_dir, "hunt1_border_dyadic_twfe.csv"))

print(
  dyad_out %>%
    filter(outcome %in% c("d_co2", "d_sales", "d_gts", "d_ci", "d_elisb", "d_pelec")) %>%
    mutate(cell = sprintf("%.3f (%.3f)%s", beta, se,
                          ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.1, "*", ""))))) %>%
    select(sample, policy, outcome, cell, n_pairs) %>%
    pivot_wider(names_from = outcome, values_from = cell),
  n = 30, width = 190
)

# 8. PART 3D: HETEROGENEITY OF OWN KAYA-TRADE EFFECT BY DEREGULATION & ISO/INTERCONNECT (Discovery 35)
cat("\n=== PART 3D: OWN KAYA-TRADE EFFECT BY MARKET STRUCTURE (DEREGULATED vs REGULATED, noVT34) ===\n")
het_res <- list()
for (grp_label in c("Deregulated_11", "Regulated_23_noVT")) {
  dsub <- if (grp_label == "Deregulated_11") {
    st_df %>% filter(year >= 2000, EverDeregulated == 1)
  } else {
    st_df %>% filter(year >= 2000, EverDeregulated == 0, abb != "VT")
  }
  dsub <- dsub %>%
    group_by(abb) %>%
    mutate(p_cap_l1 = dplyr::lag(p_cap, 1),
           p_rps_eff_l1 = dplyr::lag(p_rps_eff_10pp, 1),
           p_irt_l1 = dplyr::lag(p_irt_sd, 1)) %>%
    ungroup()
  for (x in c("p_cap_l1", "p_rps_eff_l1", "p_irt_l1")) {
    for (y in c("ln_co2_elec_pc", "ln_sales_pc", "ln_gen_to_sales", "ln_co2_per_mwh", "elisb_net_import_share", "ln_p_elec_all")) {
      d2 <- dsub %>% filter(!is.na(.data[[y]]), !is.na(.data[[x]]))
      if (nrow(d2) < 40 || sd(d2[[x]]) == 0) next
      m <- feols(as.formula(paste0(y, " ~ ", x, " | abb + year")), data = d2, cluster = ~abb)
      ct <- coeftable(m)
      het_res[[length(het_res) + 1]] <- tibble(
        group = grp_label, policy = x, outcome = y,
        beta = ct[1, 1], se = ct[1, 2], pval = ct[1, 4],
        n = nobs(m), n_states = n_distinct(d2$abb)
      )
    }
  }
}
het_df <- bind_rows(het_res)
write_csv(het_df, file.path(out_dir, "hunt1_kaya_dereg_heterogeneity.csv"))

print(
  het_df %>%
    mutate(cell = sprintf("%.3f (%.3f)%s", beta, se,
                          ifelse(pval < 0.01, "***", ifelse(pval < 0.05, "**", ifelse(pval < 0.1, "*", ""))))) %>%
    select(group, policy, outcome, cell) %>%
    pivot_wider(names_from = outcome, values_from = cell),
  n = 20, width = 190
)

cat("\nDONE hunt1_04_border_leakage.R\n")
