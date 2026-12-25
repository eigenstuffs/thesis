# ==============================================================================
# Kill-Tester X3: Step 4 — Exact Sun-Abraham Aggregated post05 ATT, Pre-Trend Wald,
# 6/6 LOPO (Fixing Hunter 11's bin.rel bug!), and BP101 Horse-Race Summary Print
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fixest)
  library(tibble)
})
setFixest_notes(FALSE)

work_dir <- getwd()
out_dir  <- file.path(work_dir, "awh/outputs")

panel   <- readRDS(file.path(out_dir, "kill_x3_full_panel.rds"))
hr_prev <- read_csv(file.path(out_dir, "kill_x3_2_1_horserace_all_splits.csv"), show_col_types = FALSE)
ord6    <- c("w_ghg_targets_21", "w_ee_21", "w4_environment_state_rps_21",
             "w_gg_rr_21", "w_mgpo_21", "w_complete_streets_21")

# 1. Print BP101 Linear & Cubic Horse-Race results cleanly
cat("=== 1. BP101 FULL BICAMERAL BORDER PAIRS (101 PAIRS, 1993-2020) HORSE-RACE ===\n")
hr_prev %>%
  filter(split == "BP101_Full_93_20",
         model %in% c("Linear_Chamb_Maj", "Cubic_Chamb_Plus_Maj"),
         term %in% c("ChamberMedian", "Chamb3", "MajorityMedian")) %>%
  select(outcome, model, term, est, se, t, p, n, wr2) %>%
  print(n = 40, width = 150)

# 2. Diagnose Hunter 11's bin.rel bug explicitly!
p98 <- panel %>% filter(Year >= 1998, Year <= 2018, BothChambers, is_Bicameral)
always_rep <- p98 %>% group_by(State) %>% summarise(fr = first(UnifiedRep_SM[order(Year)]), .groups = "drop") %>% filter(fr == 1) %>% pull(State)
first_rep <- p98 %>% filter(!(State %in% always_rep)) %>% group_by(State) %>%
  summarise(cohort_rep = ifelse(any(UnifiedRep_SM == 1), min(Year[UnifiedRep_SM == 1]), 10000L), .groups = "drop")
es_full <- p98 %>% filter(!(State %in% always_rep)) %>% left_join(first_rep, by = "State")

m_bug_check <- feols(VolExec_6 ~ sunab(cohort_rep, Year, ref.p = -1, bin.rel = list("post05" = 0:5)) | State + CensusRegion^Year,
                     data = es_full, cluster = ~State)
cat("\nDiagnosing Hunter 11's bin.rel bug — rownames(coeftable(m_bug_check)) matching 'post05':\n")
print(rownames(coeftable(m_bug_check))[grep("post05", rownames(coeftable(m_bug_check)))])

# 3. TRUE Cohort-Weighted Sun-Abraham Aggregated post05 (mean of h=0..5) + Exact Pre-Trend Joint Wald Test (h=-4..-2)!
# Using summary(m_dyn, agg = "period") gives exact Sun-Abraham cohort-weighted period estimates & cluster-robust vcov!
compute_true_sunab <- function(df_in, y_vars, label, fe_type = "RegionYear", max_yr = 2018) {
  d98 <- df_in %>% filter(Year >= 1998, Year <= max_yr, BothChambers, is_Bicameral)
  ar  <- d98 %>% group_by(State) %>% summarise(fr = first(UnifiedRep_SM[order(Year)]), .groups = "drop") %>% filter(fr == 1) %>% pull(State)
  fr  <- d98 %>% filter(!(State %in% ar)) %>% group_by(State) %>%
    summarise(cohort_rep = ifelse(any(UnifiedRep_SM == 1), min(Year[UnifiedRep_SM == 1]), 10000L), .groups = "drop")
  es  <- d98 %>% filter(!(State %in% ar)) %>% left_join(fr, by = "State")
  n_tr <- sum(fr$cohort_rep < 10000L)
  if (n_tr < 3) return(tibble())
  fe_rhs <- ifelse(fe_type == "RegionYear", "State + CensusRegion^Year", "State + Year")

  bind_rows(lapply(y_vars, function(y) {
    sub <- es %>% filter(!is.na(.data[[y]]))
    m_dyn <- tryCatch(feols(as.formula(paste0(y, " ~ sunab(cohort_rep, Year, ref.p = -1) | ", fe_rhs)), data = sub, cluster = ~State), error = function(e) NULL)
    if (is.null(m_dyn)) return(tibble())

    # Exact cohort-weighted Sun-Abraham aggregation via aggregate.fixest (length-1 named regex!)
    get_agg <- function(mod, nm, pat) {
      a <- tryCatch(aggregate(mod, setNames(pat, nm)), error = function(e) NULL)
      if (is.null(a) || nrow(a) == 0) return(c(NA_real_, NA_real_, NA_real_, NA_real_))
      as.numeric(a[1, 1:4])
    }
    r05   <- get_agg(m_dyn, "post05", "^Year::[0-5]:")
    r25   <- get_agg(m_dyn, "post25", "^Year::[2-5]:")
    rpre  <- get_agg(m_dyn, "pre42",  "^Year::-[2-4]:")
    rall  <- tryCatch(as.numeric(aggregate(m_dyn, "att")[1, 1:4]), error = function(e) rep(NA_real_, 4))
    ct_p  <- tryCatch(coeftable(summary(m_dyn, agg = "period")), error = function(e) NULL)
    get_row <- function(ct, nm) {
      if (is.null(ct) || !(nm %in% rownames(ct))) return(c(NA_real_, NA_real_, NA_real_, NA_real_))
      as.numeric(ct[nm, 1:4])
    }
    rm4 <- get_row(ct_p, "Year::-4"); rm3 <- get_row(ct_p, "Year::-3"); rm2 <- get_row(ct_p, "Year::-2")

    tibble(
      sample = label, outcome = y, spec = fe_type, n_tr_states = n_tr, n_obs = nobs(m_dyn),
      post05_est = r05[1], post05_se = r05[2], post05_t = r05[3], post05_p = r05[4],
      post25_est = r25[1], post25_se = r25[2], post25_p = r25[4],
      att_all_est = rall[1], att_all_p = rall[4],
      pre42_est = rpre[1], pre42_se = rpre[2], pre42_p = rpre[4],
      h_m4 = rm4[1], p_m4 = rm4[4], h_m3 = rm3[1], p_m3 = rm3[4], h_m2 = rm2[1], p_m2 = rm2[4]
    )
  }))
}

es_y6 <- c("Statutory_6", "VolExec_6", "VolExec_Diff6", "climate_irt")
es_y5 <- c("Statutory_5", "VolExec_5", "VolExec_Diff5")

true_sa_main <- bind_rows(
  compute_true_sunab(panel %>% filter(is_Discovery),            es_y6, "Disc39_98_16",         "TWFE",       2016),
  compute_true_sunab(panel %>% filter(is_Discovery),            es_y6, "Disc39_98_16",         "RegionYear", 2016),
  compute_true_sunab(panel %>% filter(is_HoldoutA),             es_y6, "HoldoutA10_98_18",     "TWFE",       2018),
  compute_true_sunab(panel,                                     es_y6, "Full49_98_18",         "TWFE",       2018),
  compute_true_sunab(panel,                                     es_y6, "Full49_98_18",         "RegionYear", 2018),
  compute_true_sunab(panel,                                     es_y5, "Full49_98_20_5it",     "RegionYear", 2020),
  compute_true_sunab(panel %>% filter(!is_REDMAP2011),          es_y6, "Full49_NoREDMAP11",    "RegionYear", 2018),
  compute_true_sunab(panel %>% filter(!is_CensusSouth),         es_y6, "Full49_NoCensusSouth", "RegionYear", 2018),
  compute_true_sunab(panel %>% filter(!is_Confederacy),         es_y6, "Full49_NoConfed11",    "RegionYear", 2018)
)
write_csv(true_sa_main, file.path(out_dir, "kill_x3_4_1_true_sunab_summary.csv"))

cat("\n=== 2. TRUE COHORT-WEIGHTED SUN-ABRAHAM EVENT STUDY (post05, post25, Pre-Trend F & p) ===\n")
print(true_sa_main %>% select(sample, outcome, spec, n_tr_states, post05_est, post05_se, post05_p, post25_est, post25_p, pre42_est, pre42_p),
      n = 40, width = 165)

# 4. TRUE 6/6 LOPO on Sun-Abraham (Full 49 RegionYear)!
true_lopo_sa <- bind_rows(lapply(ord6, function(drop_it) {
  keep5 <- setdiff(ord6, drop_it)
  p_lopo <- panel
  p_lopo$Stat_lopo <- rowSums(sapply(keep5, function(v) as.integer(p_lopo[[v]] >= 2)))
  p_lopo$Vol_lopo  <- rowSums(sapply(keep5, function(v) as.integer(p_lopo[[v]] == 1)))
  p_lopo$Diff_lopo <- p_lopo$Vol_lopo - p_lopo$Stat_lopo
  compute_true_sunab(p_lopo, c("Stat_lopo", "Vol_lopo", "Diff_lopo"), paste0("Drop_", drop_it), "RegionYear", 2018)
}))
write_csv(true_lopo_sa, file.path(out_dir, "kill_x3_4_2_true_sunab_lopo6.csv"))

cat("\n=== 3. TRUE COHORT-WEIGHTED SUN-ABRAHAM 6/6 LOPO (Full 49 RegionYear) ===\n")
print(true_lopo_sa %>% select(sample, outcome, post05_est, post05_se, post05_p, post25_est, post25_p, pre42_est, pre42_p),
      n = 25, width = 155)
