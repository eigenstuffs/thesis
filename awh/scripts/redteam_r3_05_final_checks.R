#!/usr/bin/env Rscript
# ==============================================================================
# RED-TEAM R3 — FINAL VERIFICATION CHECKS
#   1. C2b: Verify Retail-Price & SolarTax mechanism on ResPV across Holdout A,
#      Drop Outliers, Border Pairs, plus NetMeter==0 state audit.
#   2. W4a-1: B=500 Permutation RI (Global & Within-Region) + sensemakr on
#      Direct Paired Difference (b_Cult_Diff & DD) for Diff_Base, Diff_DropCAP,
#      Diff_BinVsBin, and Diff_LR_RPSBind.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(haven)
  library(fixest)
  library(sensemakr)
})
options(scipen = 999, width = 180)
setFixest_notes(FALSE)
set.seed(20261225)

out_dir <- "awh/outputs"
repo_cache <- "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache"
raw <- readRDS(file.path(repo_cache, "master_panel_v2.rds")) %>% arrange(State, Year)
borders <- read_csv(file.path(repo_cache, "state_borders.csv"), show_col_types = FALSE)
holdout <- read_csv("awh/logs/holdout_split.csv", show_col_types = FALSE)

# ------------------------------------------------------------------------------
# 1. C2b: Audit NetMeter==0 states & Retail-Price / SolarTax generalization
# ------------------------------------------------------------------------------
cat("=== 1A. C2b AUDIT: States with NetMeter_2015 == 0 and SolarTax_2015 == 0 ===\n")
s15 <- raw %>% filter(Year == 2015L)
cat("NetMeter_2015 == 0:", paste(s15$State[s15$netmeter_yearadopted_21 == 0], collapse = ", "), "\n")
cat("SolarTax_2015 == 0:", paste(s15$State[s15$w_environment_solar_taxcredit_21 == 0], collapse = ", "), "\n")

disc_st <- raw %>% filter(in_discovery, Year == 2000L)
scale_ref <- function(x, ref) (x - mean(ref, na.rm = TRUE)) / sd(ref, na.rm = TRUE)

d <- raw %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    Res_Thermal_Base0005 = mean(Solar_Res_pc_MMBtu[Year >= 2000 & Year <= 2005], na.rm = TRUE),
    Res_PV_pc            = pmax(0, Solar_Res_pc_MMBtu - Res_Thermal_Base0005),
    Price_Res_2015       = log(Price_Elec_Res[Year == 2015][1]),
    NetMeter_2015        = netmeter_yearadopted_21[Year == 2015][1],
    SolarTax_any_15      = as.integer(w_environment_solar_taxcredit_21[Year == 2015][1] > 0)
  ) %>%
  ungroup() %>%
  mutate(
    Util_log1p  = log1p(Solar_Util_pc_MMBtu),
    Res_log1p   = log1p(Solar_Res_pc_MMBtu),
    ResPV_log1p = log1p(Res_PV_pc),
    Util_Share_Total = ifelse((Solar_Util_BBtu + Solar_Dist_BBtu) > 0, Solar_Util_BBtu / (Solar_Util_BBtu + Solar_Dist_BBtu), NA_real_),
    z_SolarCF   = scale_ref(NREL_Solar_MeanCF, disc_st$NREL_Solar_MeanCF),
    z_Base_Ideo = scale_ref(Base_Ideology,     disc_st$Base_Ideology),
    z_PctUrban  = scale_ref(PctUrban_2010,     disc_st$PctUrban_2010),
    Post2008    = as.integer(Year >= 2008L),
    Wave17_20   = as.integer(Year >= 2017L)
  )
d15_disc <- d %>% filter(Year == 2015L, in_discovery)
d <- d %>% mutate(z_Price15 = scale_ref(Price_Res_2015, d15_disc$Price_Res_2015))
c48 <- d %>% filter(!is.na(NREL_Solar_MeanCF))
pair_c48 <- bind_rows(
  borders %>% transmute(PairID, State = State1),
  borders %>% transmute(PairID, State = State2)
) %>% inner_join(c48, by = "State", relationship = "many-to-many")

cat("\n=== 1B. C2b MECHANISM GENERALIZATION (Wave17:Price15, Wave17:SolarTax, Wave17:BaseIdeo on ResPV_log1p & Util_log1p) ===\n")
mgen_cfgs <- list(
  list(lbl="Full48_RegYr",       dat=c48,                                                        fe="State + CensusRegion^Year", vc=~State, nocf=FALSE),
  list(lbl="Full50_RegYr_NoCF",  dat=d,                                                          fe="State + CensusRegion^Year", vc=~State, nocf=TRUE),
  list(lbl="Disc39_RegYr",       dat=c48 %>% filter(!holdout_state),                             fe="State + CensusRegion^Year", vc=~State, nocf=FALSE),
  list(lbl="HoldoutA9_TWFE",     dat=c48 %>% filter(holdout_state),                              fe="State + Year",              vc=~State, nocf=FALSE),
  list(lbl="HoldoutA10_TWFE",    dat=d   %>% filter(holdout_state),                              fe="State + Year",              vc=~State, nocf=TRUE),
  list(lbl="Drop_CAHINVAZ",      dat=c48 %>% filter(!(State %in% c("CA","HI","NV","AZ"))),       fe="State + CensusRegion^Year", vc=~State, nocf=FALSE),
  list(lbl="Drop_CAHINVAZMANJ",  dat=c48 %>% filter(!(State %in% c("CA","HI","NV","AZ","MA","NJ"))), fe="State + CensusRegion^Year", vc=~State, nocf=FALSE),
  list(lbl="BorderPairs107",     dat=pair_c48,                                                   fe="State + PairID^Year",       vc=~State + PairID, nocf=FALSE)
)

mgen_rows <- list()
for (dv in c("ResPV_log1p", "Util_log1p", "Util_Share_Total")) {
  for (cfg in mgen_cfgs) {
    rhs <- if (cfg$nocf) {
      "Post2008:z_Base_Ideo + Post2008:z_Price15 + Post2008:SolarTax_any_15 + Post2008:z_PctUrban + Wave17_20:z_Base_Ideo + Wave17_20:z_Price15 + Wave17_20:SolarTax_any_15 + Wave17_20:z_PctUrban"
    } else {
      "Post2008:z_SolarCF + Post2008:z_Base_Ideo + Post2008:z_Price15 + Post2008:SolarTax_any_15 + Post2008:z_PctUrban + Wave17_20:z_SolarCF + Wave17_20:z_Base_Ideo + Wave17_20:z_Price15 + Wave17_20:SolarTax_any_15 + Wave17_20:z_PctUrban"
    }
    sub <- cfg$dat %>% filter(!is.na(.data[[dv]]))
    m <- tryCatch(feols(as.formula(paste0(dv, " ~ ", rhs, " | ", cfg$fe)), data = sub, vcov = cfg$vc), error = function(e) NULL)
    if (is.null(m)) next
    ct <- coeftable(m)
    for (rn in rownames(ct)) {
      if (!grepl("Wave17_20", rn) || grepl("PctUrban", rn)) next
      mgen_rows[[length(mgen_rows)+1]] <- tibble(
        dv = dv, spec = cfg$lbl, term = rn,
        est = ct[rn,1], se = ct[rn,2], p = ct[rn,4], n = nobs(m)
      )
    }
  }
}
df_mgen <- bind_rows(mgen_rows)
write_csv(df_mgen, file.path(out_dir, "redteam_r3_c2b_05_mech_generalization.csv"))
print(as.data.frame(df_mgen %>% filter(dv == "ResPV_log1p") %>% mutate(across(c(est,se,p), ~round(.x, 4)))), row.names = FALSE)

# ------------------------------------------------------------------------------
# 2. W4a-1: B=500 Permutation RI & sensemakr on Direct Paired Difference
# ------------------------------------------------------------------------------
cat("\n=== 2. W4a-1: B=500 PERMUTATION RI & SENSEMAKR ON PAIRED DIFFERENCE ===\n")
pdir <- file.path(repo_cache, "repo_data/replication/policy_data")
read_pol_long <- function(fname, valname) {
  df_w <- read_csv(file.path(pdir, fname), show_col_types = FALSE)
  yr_cols <- grep("^[0-9]{4}$", names(df_w), value = TRUE)
  df_w %>% rename(State = abb) %>% filter(State %in% holdout$State) %>%
    select(State, all_of(yr_cols)) %>%
    pivot_longer(cols = all_of(yr_cols), names_to = "Year", values_to = valname) %>%
    mutate(Year = as.integer(Year), !!valname := as.numeric(.data[[valname]]))
}
cw_full <- read_dta(file.path(repo_cache, "repo_data/replication/validation_data/CaugheyWarshaw_DynamicDemocracyAmericanStates_Export_2021.dta")) %>%
  rename(State = abb, Year = year) %>% filter(State %in% holdout$State, Year >= 1990L, Year <= 2019L) %>%
  select(State, Year, mass_cult_con_est, mass_econ_con_est)

st_meta <- raw %>% distinct(State, CensusRegion, holdout_state)
h <- expand_grid(State = sort(unique(holdout$State)), Year = 1990L:2019L) %>%
  left_join(st_meta, by = "State") %>%
  left_join(cw_full, by = c("State", "Year")) %>%
  left_join(read_pol_long("climate_action_plan_21.csv", "cap_21"), by = c("State", "Year")) %>%
  left_join(read_pol_long("w_ghg_targets_21.csv", "ghg_targ_21"), by = c("State", "Year")) %>%
  left_join(read_pol_long("x_RPS_targets_bindingonly.csv", "rps_bind"), by = c("State", "Year")) %>%
  left_join(read_pol_long("w4_environment_state_rps_21.csv", "rps_bin"), by = c("State", "Year")) %>%
  left_join(read_pol_long("x_eers.csv", "eers_targ"), by = c("State", "Year")) %>%
  mutate(in_discovery = (!holdout_state) & (Year >= 1998L) & (Year <= 2016L),
         eers_bin_raw = ifelse(is.na(eers_targ), NA_real_, as.numeric(eers_targ > 0)))

d_ref <- h %>% filter(in_discovery)
ref_sym <- (scale_ref(d_ref$cap_21, d_ref$cap_21) + scale_ref(d_ref$ghg_targ_21, d_ref$ghg_targ_21))/2
ref_bnd <- (scale_ref(d_ref$rps_bind, d_ref$rps_bind) + scale_ref(d_ref$eers_targ, d_ref$eers_targ))/2
ref_bin <- (scale_ref(d_ref$rps_bin, d_ref$rps_bin) + scale_ref(d_ref$eers_bin_raw, d_ref$eers_bin_raw))/2

h <- h %>% mutate(
  Sym_Base      = scale_ref((scale_ref(cap_21, d_ref$cap_21) + scale_ref(ghg_targ_21, d_ref$ghg_targ_21))/2, ref_sym),
  Sym_GHGOnly   = scale_ref(ghg_targ_21, d_ref$ghg_targ_21),
  Bind_Base     = scale_ref((scale_ref(rps_bind, d_ref$rps_bind) + scale_ref(eers_targ, d_ref$eers_targ))/2, ref_bnd),
  Bind_Bin2     = scale_ref((scale_ref(rps_bin, d_ref$rps_bin) + scale_ref(eers_bin_raw, d_ref$eers_bin_raw))/2, ref_bin),
  Bind_RPSOnly  = scale_ref(rps_bind, d_ref$rps_bind),
  Diff_Base     = Sym_Base - Bind_Base,
  Diff_DropCAP  = Sym_GHGOnly - Bind_Base,
  Diff_BinVsBin = Sym_Base - Bind_Bin2,
  Diff_LR_RPS   = Sym_Base - Bind_RPSOnly,
  z_Cult        = scale_ref(mass_cult_con_est, d_ref$mass_cult_con_est),
  z_Econ        = scale_ref(mass_econ_con_est, d_ref$mass_econ_con_est)
)

B <- 500L
set.seed(20261225)
st_reg <- st_meta %>% arrange(State)
# State-level trajectory permutation (preserves full within-state autocorrelation of (z_Cult, z_Econ)!)
perm_map_g <- vector("list", B); perm_map_r <- vector("list", B)
for (b in seq_len(B)) {
  perm_map_g[[b]] <- setNames(sample(st_reg$State), st_reg$State)
  sr <- st_reg %>% group_by(CensusRegion) %>% mutate(sp = sample(State)) %>% ungroup()
  perm_map_r[[b]] <- setNames(sr$sp, sr$State)
}

run_w4a_ri <- function(dat, dv, fe, label) {
  sub <- dat %>% filter(!is.na(.data[[dv]]), !is.na(z_Cult), !is.na(z_Econ))
  fml <- as.formula(paste0(dv, " ~ z_Cult + z_Econ | ", fe))
  m0 <- feols(fml, data = sub, vcov = ~State)
  ct0 <- coeftable(m0); b0 <- coef(m0); V0 <- vcov(m0); dof0 <- degrees_freedom(m0, type="t")
  bc0 <- ct0["z_Cult", 1]; sec0 <- ct0["z_Cult", 2]; pc0 <- ct0["z_Cult", 4]
  dd0 <- unname(b0["z_Cult"] - b0["z_Econ"])
  sed0 <- sqrt(max(0, as.numeric(V0["z_Cult","z_Cult"] + V0["z_Econ","z_Econ"] - 2*V0["z_Cult","z_Econ"])))
  pd0 <- 2 * pt(-abs(dd0 / sed0), df = dof0)

  # State-trajectory lookup for z_Cult & z_Econ
  op_tbl <- sub %>% select(SrcState = State, Year, z_Cult_p = z_Cult, z_Econ_p = z_Econ)
  base_y <- sub %>% select(State, CensusRegion, Year, all_of(dv))
  fml_p <- as.formula(paste0(dv, " ~ z_Cult_p + z_Econ_p | ", fe))

  cg <- numeric(B); cr <- numeric(B); dg <- numeric(B); dr <- numeric(B)
  for (b in seq_len(B)) {
    dp_g <- base_y %>% mutate(SrcState = unname(perm_map_g[[b]][State])) %>% left_join(op_tbl, by = c("SrcState", "Year"))
    mg <- feols(fml_p, data = dp_g)
    bg <- coef(mg); cg[b] <- bg["z_Cult_p"]; dg[b] <- bg["z_Cult_p"] - bg["z_Econ_p"]

    dp_r <- base_y %>% mutate(SrcState = unname(perm_map_r[[b]][State])) %>% left_join(op_tbl, by = c("SrcState", "Year"))
    mr <- feols(fml_p, data = dp_r)
    br <- coef(mr); cr[b] <- br["z_Cult_p"]; dr[b] <- br["z_Cult_p"] - br["z_Econ_p"]
  }
  tibble(
    model = label, n = nobs(m0),
    b_cult = bc0, p_cult_cl = pc0,
    p_cult_ri_glob = (1 + sum(abs(cg) >= abs(bc0))) / (B + 1),
    p_cult_ri_reg  = (1 + sum(abs(cr) >= abs(bc0))) / (B + 1),
    RV_qa_cult     = as.numeric(robustness_value(t_statistic = bc0/sec0, dof = dof0, q = 1, alpha = 0.05)),
    dd_est = dd0, p_dd_cl = pd0,
    p_dd_ri_glob   = (1 + sum(abs(dg) >= abs(dd0))) / (B + 1),
    p_dd_ri_reg    = (1 + sum(abs(dr) >= abs(dd0))) / (B + 1),
    RV_qa_dd       = as.numeric(robustness_value(t_statistic = dd0/sed0, dof = dof0, q = 1, alpha = 0.05))
  )
}

h0019 <- h %>% filter(Year >= 2000L)
w4a_ri <- bind_rows(
  run_w4a_ri(h0019, "Diff_Base",     "State + Year",              "Diff_Base_0019_TWFE"),
  run_w4a_ri(h0019, "Diff_Base",     "State + CensusRegion^Year", "Diff_Base_0019_RegYr"),
  run_w4a_ri(h0019, "Diff_DropCAP",  "State + CensusRegion^Year", "Diff_DropCAP_0019_RegYr"),
  run_w4a_ri(h0019, "Diff_BinVsBin", "State + CensusRegion^Year", "Diff_BinVsBin_0019_RegYr"),
  run_w4a_ri(h,     "Diff_LR_RPS",   "State + CensusRegion^Year", "Diff_LR_RPS_9019_RegYr")
)
write_csv(w4a_ri, file.path(out_dir, "redteam_r3_w4a_07_ri_B500_sensemakr.csv"))
print(as.data.frame(w4a_ri %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)
cat("\n=== FINAL CHECKS COMPLETE ===\n")
