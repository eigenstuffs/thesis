# Hunt 10 - Step 1: Schema & Descriptives Inspection (Discovery Sample ONLY)
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
})

df_raw <- readRDS("/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/master_panel_v2.rds")
df <- df_raw %>% filter(in_discovery == TRUE)
rm(df_raw)

cat("=== DISCOVERY PANEL CHECK ===\n")
cat("Rows:", nrow(df), "| Unique States:", n_distinct(df$State), "| Years:", min(df$Year), "-", max(df$Year), "\n")
stopifnot(all(df$in_discovery == TRUE))
stopifnot(all(df$Year <= 2016))
stopifnot(!any(df$holdout_state == TRUE, na.rm = TRUE))

cat("\n=== ALL MATCHING COLUMNS BY TOPIC ===\n")
cn <- names(df)

patterns <- list(
  union = "Union|union",
  climate_pol = "climate|RPS|EERS|Pol_|Mandate|Incentive|decoupling|netmeter|nepa|ghg|car_emissions|publicbenefit|clean|energy",
  shor_party = "hou_|sen_|h_diffs|s_diffs|House|Senate|Unified|Dem|Rep|Gov|Ideology|mass_|cult_|econ_|polar|Skew",
  bea_comp = "Comp_|GDP_|Wage|Emp_|Job|OilGas|Coal|Util|Heavy|Construct|Manuf",
  nrel_gen = "NREL_|Gen_|Wind|Solar|DistTrans|CF|Trans",
  geo_fe = "State|Year|Region|Division|Pop|Income"
)

for (nm in names(patterns)) {
  hits <- grep(patterns[[nm]], cn, value = TRUE, ignore.case = TRUE)
  cat(sprintf("\n[%s] (%d cols):\n  %s\n", nm, length(hits), paste(hits, collapse = ", ")))
}

# Check summary stats (N, missing, mean, sd_total, sd_between, sd_within, min, p10, p50, p90, max)
calc_decomp <- function(data, vars) {
  out <- list()
  for (v in vars) {
    if (!v %in% names(data)) next
    x <- data[[v]]
    if (!is.numeric(x) && !is.logical(x)) next
    x_num <- as.numeric(x)
    tmp <- data.frame(State = data$State, x = x_num) %>% filter(!is.na(x))
    if (nrow(tmp) == 0) next
    st_means <- tmp %>% group_by(State) %>% summarise(m = mean(x), .groups = "drop")
    tmp2 <- tmp %>% left_join(st_means, by = "State") %>% mutate(w = x - m)
    qs <- quantile(tmp$x, probs = c(0, 0.1, 0.5, 0.9, 1), na.rm = TRUE)
    out[[v]] <- data.frame(
      var = v,
      n = nrow(tmp),
      n_miss = sum(is.na(x_num)),
      n_states = n_distinct(tmp$State),
      mean = mean(tmp$x),
      sd_tot = sd(tmp$x),
      sd_btw = sd(st_means$m),
      sd_wth = sd(tmp2$w),
      wth_share = ifelse(sd(tmp$x) > 0, sd(tmp2$w) / sd(tmp$x), 0),
      min = qs[1], p10 = qs[2], p50 = qs[3], p90 = qs[4], max = qs[5],
      stringsAsFactors = FALSE
    )
  }
  bind_rows(out)
}

target_vars <- unique(c(
  grep("Union", cn, value = TRUE),
  grep("climate_irt|Pol_|RPS|EERS|climate_action_plan|w_ghg_targets|nepas|ghg_cap|car_emissions|decoupling|netmeter|publicbenefit", cn, value = TRUE),
  grep("hou_|sen_|h_diffs|s_diffs|House|Senate|Unified|Dem|Rep|Ideology|mass_cult|mass_econ|Skew", cn, value = TRUE),
  grep("Comp_|GDP_Manufacturing|GDP_Mining|GDP_Utilities|GDP_Construction", cn, value = TRUE),
  grep("NREL_|Gen_Wind|Gen_Solar|Gen_Coal|Gen_Gas", cn, value = TRUE)
))

desc_tbl <- calc_decomp(df, target_vars)
write.csv(desc_tbl, "/Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/hunt10_descriptives_raw.csv", row.names = FALSE)

cat("\n=== DESCRIPTIVES TABLE (SELECTED KEY VARS) ===\n")
options(width = 200)
print(desc_tbl %>% mutate(across(where(is.numeric), ~round(., 4))), n = 200)

# Check if raw climate policy discrimination RDS exists
disc_paths <- list.files("/Users/bohrnsen/Documents/GitHub/thesis", pattern = "discrimination", recursive = TRUE, full.names = TRUE)
cat("\n=== DISCRIMINATION FILES ===\n")
print(disc_paths)
