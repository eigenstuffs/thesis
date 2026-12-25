# AWH (APSR Win Hunt) Memo 03: Methodological Audit of Subnational Climate Policy Panels

**Rank:** #10 Surviving Candidate (High-Punch Methods / Measurement Audit — Expanded in Wave 3 with `X4b` 25-LOO IRT Audit)
**Verdict:** `SURVIVED` (`C1c-ii`, `C1b-i`, `C1c-i` Descriptive Concentration, `X4b` 25-LOO IRT Single-Policy Fragility, Thesis Audit, plus Wave-2/3 Measurement & Diffusion Traps)
**Substantive Punch:** High (Methods) | **Fragility Risk:** Low
**Reproducible Scripts:** [01_raw_data_audit.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/01_raw_data_audit.R), [hunt1_measurement.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/hunt1_measurement.R), [kill_c1_leakage_dereg.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_c1_leakage_dereg.R), [kill_c1_forensics.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_c1_forensics.R), [kill_w1_01_irt_and_anomalies.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_w1_01_irt_and_anomalies.R), [kill_w3_nationalized_diffusion.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_w3_nationalized_diffusion.R), [kill_x4_02_loo_irt_25.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_x4_02_loo_irt_25.R), [kill_x4_02b_rubin_exact.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_x4_02b_rubin_exact.R), [06_make_wave3_figures.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/06_make_wave3_figures.R)
**Verified Data Outputs:** [01_thesis_baseline_audit.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/01_thesis_baseline_audit.csv), [kill_c1_3b_c1c_bw_audit.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_c1_3b_c1c_bw_audit.csv), [kill_c1_f3_bw_dvs2_exact.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_c1_f3_bw_dvs2_exact.csv), [kill_c1_f4_posterior_reliability.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_c1_f4_posterior_reliability.csv), [kill_w3_03_manski_killtest.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_w3_03_manski_killtest.csv), [kill_x4_2c_loo25_rubin_exact.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_x4_2c_loo25_rubin_exact.csv)

*Note on Wave-2 Promotions and Removals:* `C3a` (Early-Era Cultural Sorting) was upgraded to **High Punch, Low Fragility** via untouched 1975-1998 historical data and moved to its own standalone champion memo ([AWH_05](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_05_CULTURAL_REALIGNMENT_1999.md)). `C5a` (Industrial Polarization Scope Condition) was **KILLED** by Red-Team R2 (`0/36` Holdout A/B, `0/18` `State[Year]`, Lead-2 beats Lag-1) and moved to the Graveyard ([AWH_00](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_00_MASTER_RANKING_AND_GRAVEYARD.md)).

---

## Seven Concrete Methodological Traps in Subnational Climate Policy Research

Auditing the original thesis (`dec 6 version.pdf`), Bergquist and Warshaw (2023, *Nature Communications*), Shor and McCarty (2023), Caughey and Warshaw (2021), and standard state policy diffusion designs uncovered six fully reproducible methodological traps that silently flip signs, manufacture fake effects, or erase real ones.

### 1. Bergquist and Warshaw (2023) `log(x + 1e-9)` Sign Flips and Silent 61% Solar Sample-Dropping Bug

In `replication/3climatepolicy_analysis.R` (lines 47-62), Bergquist and Warshaw scanned outcome variables for `min(x, na.rm = TRUE) == 0` (`dvs2`), applying `log(x + 1e-9)` to `dvs2` and bare `log(x)` to all other variables. On B&W's exact 50-state `2000-2020` replication dataset (`N = 1,071`):

- **Silent 61% sample-dropping bug on `solargen_current`:** Because `TX 2001` had one tiny negative net station-use value (`-0.00000134`), `min(x) < 0` bypassed the `if (min == 0)` rule. Bare `log(x)` silently dropped `656 / 1,071 = 61%` of all state-years. When zeros are properly filled, `log(x + 1e-9)` yields a `+4.33 (p < 0.001)` estimate driven purely by extensive-margin market entry, while clean linear share (`+0.110 pp, p = 0.233`) and PPML (`-0.231, p = 0.502`) are null.
- **Over 1,000x constant explosion and PPML sign flip on `windcons.enduse_current` (`937 / 1,071` zeros):** `log(x + 1e-9)` gives **`+2.356 (p = 0.037)`** in `2000-2016` (`+3.154` in Holdout A), while the true raw share change is **`+0.002 pp`** and **PPML flips significantly negative (`-5.178, p = 0.014`)**.
- **Sign flip burying a real positive effect on `solarcons.enduse_current` (`10 / 1,071` zeros):** `log(x + 1e-9)` turns **`-0.256 (p = 0.611)`** due to 10 zeros sitting at `-20.72`, whereas clean **PPML is strongly positive (`+0.718, p = 0.016`)**.

### 2. Two-Way Fixed Effects Destroy Dynamic IRT Latent Variable Reliability

Using Bergquist and Warshaw's own 200 posterior draws (`N = 1,100`), exact signal-to-total variance reliability (`Var(PostMean) / Mean_Var(Draw)`) collapses as fixed effects absorb cross-state signal while leaving posterior estimation noise intact (`~0.086`):

| Fixed-Effects Specification | Signal Variance (`Var_PostMean`) | Implied Posterior Noise Variance | Signal Reliability |
| :--- | :---: | :---: | :---: |
| **Pooled (no FE)** | `1.0042` | `0.0775` | **`92.8%`** |
| **State + Year FE** | `0.0792` | `0.0915` | **`46.4%`** |
| **State + CensusRegion x Year FE** | `0.0628` | `0.0861` | **`42.2%`** |
| **State Linear Trends + Year FE** | `0.0242` | `0.0882` | **`21.5%`** |

![Fixed Effects Collapse IRT Policy Reliability](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig6_irt_twfe_reliability.png)

Propagating B&W's posterior draws via Rubin's rules attenuates TWFE slopes by **56%-77%**. The same problem is even sharper for Caughey-Warshaw mass cultural opinion, where only **3.22%** of variance survives `State + Year` FE (which is why Memo [AWH_05](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_05_CULTURAL_REALIGNMENT_1999.md) validates `C3a` with explicit Rubin X-side noise propagation across all `rho`).

### 3. Single-Policy Fragility Across All 25 Leave-One-Out IRT Posteriors & Negative Gas-Tax Discrimination (`X4b`, `W1a-3`)

Auditing all 25 of Bergquist and Warshaw's own leave-one-policy-out IRT posteriors (`replication/robustness_checks/*.RDS`) on the **Full 50-state `2000–2020` and `2000–2019` samples** under BOTH B&W's 100-draw `rnorm()` MOC bootstrap and zero-jitter 173-draw exact Rubin's Rules (`kill_x4_2c_loo25_rubin_exact.csv`) exposes three concrete vulnerabilities:

1. **Dropping ONE single policy (`x_RPS_targets_bindingonly`) breaks B&W's flagship `log(Elec_CO2_pc)` result everywhere:** It shrinks the point estimate by **31.6%** (`-0.0507 -> -0.0347`) and loses `p < 0.05` across every FE and clustering spec (`RegYr` 2-way `p = 0.031 -> 0.113`, `RegYr` State-cl `p = 0.038 -> 0.127`, `StateYr` 2-way `p = 0.027 -> 0.068`, `BP107` `p = 0.056 -> 0.166`, where proper Rubin posterior propagation already cuts `PostMean` by 63.7% and drops the full baseline to `p = 0.056`).
2. **11 of 25 single-policy drops lose `p < 0.05` under State-clustered exact Rubin's Rules** (and **10 of 25** under B&W's own `M = 100` MOC on `bw_Elec_CO2_pc`), while `log(Total_CO2_pc)`, `Gen_Coal_Share`, `log_Gen_Coal_eps`, and `Gen_WindSolar_Share` are **0/25 `p < 0.05`** under exact Rubin's Rules.
3. **Negative discrimination on gasoline taxes & 4x symbolic weighting:** B&W's IRT gives `z_gasoline_tax` a **negative weight (`-0.0661, z = -2.23`)** while giving non-binding symbolic plans (`w_ghg_targets_21 = 2.63`, `climate_action_plan_21 = 2.55`) **4x higher weight** than binding RPS stringency (`0.635`).

![Dropping Single Policies Breaks Significance in the Climate IRT Emissions Model](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig16_loo25_irt_fragility.png)

### 4. The Electricity Ceiling, Baseline-Tonnage Concentration, and the 2020 COVID Lockdown Trap

- **Electricity Ceiling:** Across all 50 states (`1998-2020`, `State + Region x Year`), `climate_irt_lag1` correlates with lower electric-sector CO2 (`-0.123, p = 0.007` unweighted; `-0.141, p < 0.001` pop-weighted), while non-electric CO2 (transport, industry, buildings — over half of US CO2) is a tight null (`-0.006, p = 0.698` pop-weighted).
- **2020 COVID Lockdown Trap:** Regressing the single-year `2019 -> 2020` drop in `log(NonElec_CO2_pc)` on 2019 `climate_irt` yields **`-0.0488 (t = -6.06, p < 0.0001)`** (while electric CO2 is flat `+0.018, p = 0.294`) and fabricates a spurious `-6.7%` (`p = 0.001`) `climate_irt` effect on 2017-2020 gasoline use. Any `1999 -> 2020` study claiming state climate policy cut non-electric CO2 is picking up 2020 blue-state mobility lockdowns.
- **Baseline-Tonnage Concentration (Descriptive Fact Only):** High-IRT states started at `4.12 t/capita` electric CO2 in 1998 and cut `-47.6% = -1.91 t/capita`, whereas Low/Mid-IRT coal states started at `15.26 t/capita` and cut `-45.2% = -6.17 t/capita` (`3.2x` more physical CO2 tons per capita). Controlling for `i(Year, Base_ElecCO2)` removes the positive linear OLS slope (`-0.077, p = 0.804`).

### 5. Manski Reflection Trap and Holdout Border-Deletion Artifact in Policy Diffusion (`kill_w3`)

Wave-2 Hunter 9 initially appeared to find strong "nationalized ideological peer diffusion" (`W3a`) replacing geographic contiguity. Hostile Reviewer 2 Branch W3 ([kill_w3_nationalized_diffusion.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_w3_nationalized_diffusion.R)) proved this was a textbook **Manski reflection artifact** with two general warnings for state policy diffusion research:
1. A state's ideological-peer adoption rate of policy `p` was **beaten head-to-head by a placebo peer adoption rate of an unrelated policy `q != p`**, and died completely under `State^Year` FE (`p = 0.609`) or flexible `Ideology x Year` splines (`PolYrQ5`/`PolYrQuad`) — proving it merely tracked common liberal-state policy waves, not peer learning.
2. Apparent "dead geographic contiguity" in Discovery was a **35-border deletion artifact** caused by dropping 10 holdout states out of the spatial graph; restoring all 107 contiguous borders restored positive contiguity and killed the ideological-peer contrast.

### 7. Original Thesis Diagnostics, Hawaii 25-0 Senate Bug, and Wave-3 Coding Catches

- **Original Thesis (`01_thesis_baseline_audit.csv`, `replication_policy.qmd`):** Switching from 4-region clustering to 50-state clustering sends `PolarizationLag1` (`p = 0.195`) and `RepsLag1` (`p = 0.220`) to null; removing the post-treatment nominal GDP collider kills `RepsLag1` (`p = 0.204`); `na.locf(..., fromLast = TRUE)` backfilled 2020 natural-gas-ban preemptions to 1998; `replication_policy.qmd` mistakenly added anti-climate `BanGasHookupBans` as `+1` into `CI_Score` while double-counting `GHGTargets`; and Poisson GLM on zero-inflated mandate counts masked the large OLS partisan mandate gap.
- **Hawaii 2017-2018 Shor-McCarty 25-0 Senate Bug (`kill_c5`, `kill_x3`):** Zero Senate Republicans in Hawaii (`s_diffs = NA`) plus missing Kentucky Senate scores (`2009–2017`) create fake ideological jumps unless strict `BothChambers` is enforced.
- **Wave-3 Raw Archive Catches (`kill_x1`, `kill_x4`):** (i) `pace_21.csv` erroneously codes Hawaii as adopting PACE financing in **`1976`** (32 years before Berkeley invented PACE in 2008); (ii) EIA `Coal_NOx` drops `-27%` in a single year (`1994 -> 1995`) led by low-sulfur western states due to Title IV's CEMS monitoring switch; and (iii) EIA SEDS `TETCB` subtracts net interstate electricity exports (`ELISB < 0`), requiring `TETCB_Gross = TETCB - ELISB` for physically valid state carbon intensity.
