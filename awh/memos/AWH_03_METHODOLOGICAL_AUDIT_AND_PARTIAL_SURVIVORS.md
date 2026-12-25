# AWH (APSR Win Hunt) Memo 03: Methodological Audit of Subnational Climate Policy Panels and Partial Survivors

**Ranks:** #3 Surviving Candidate (`C1c-ii + C1b-i + C1c-i + Thesis Audit` — Methods/Audit), #4 Partial Survivor (`C3a` Early-Era Cultural Sorting), and #5 Partial Survivor (`C5a` Industrial Polarization Scope Condition)
**Reproducible Scripts:** [01_raw_data_audit.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/01_raw_data_audit.R), [hunt1_measurement.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/hunt1_measurement.R), [kill_c1_leakage_dereg.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_c1_leakage_dereg.R), [kill_c1_forensics.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_c1_forensics.R), [kill_c3_cultural_polarization.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_c3_cultural_polarization.R), [kill_c5_industrial_coal.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_c5_industrial_coal.R)

---

## PART I (Rank #3 — `SURVIVED`, Punch: High [Methods], Fragility: Low): Four Methodological Traps in Subnational Climate Policy Research

Auditing both the original thesis (`dec 6 version.pdf`) and Bergquist and Warshaw (2023, *Nature Communications*) — whose full replication archive sits inside this repository — uncovered four concrete, fully reproducible methodological traps with broad implications for state politics and climate policy panels.

### 1. Bergquist and Warshaw (2023) `log(x + 1e-9)` Sign Flips and Silent 61% Solar Sample-Dropping Bug (`kill_c1_3b_c1c_bw_audit.csv`, `kill_c1_f3_bw_dvs2_exact.csv`)

In `replication/3climatepolicy_analysis.R` (lines 47-62), Bergquist and Warshaw scanned outcome variables for `min(x, na.rm = TRUE) == 0` (`dvs2`), applying `log(x + 1e-9)` to `dvs2` and bare `log(x)` to all other variables. On B&W's exact 50-state `2000-2020` replication dataset (`N = 1,071`):

- **Silent 61% sample-dropping bug on `solargen_current`:** Because `TX 2001` had one tiny negative net station-use value (`-0.00000134`), `min(x) < 0` caused the `if (min == 0)` trigger to skip `solargen_current`. Bare `log(x)` then silently dropped `645` un-filled NAs, `10` exact zeros, and `1` negative row (`656 / 1,071 = 61%` of all state-years!). When zeros are properly filled (`values_fill = 0`), `log(x + 1e-9)` produces a `+4.33` (`p < 0.001`) headline estimate driven purely by extensive-margin market entry (`I(Solar > 0) = +27.5 pp, p < 0.001`), while clean linear share (`+0.110 pp, p = 0.233`) and PPML (`-0.231, p = 0.502`) are null.
- **Over 1,000x constant explosion and PPML sign flip on `windcons.enduse_current` (`937 / 1,071` zeros):** B&W's `log(x + 1e-9)` gives **`+2.356 (p = 0.037)`** in `2000-2016` (`+3.154` in Holdout A; `+2.419, p = 0.068` in `2000-2020`), while the true raw share change is **`+0.002 pp`** (`-0.007 pp, p = 0.407` in `2000-2020`) and **PPML flips significantly negative (`-5.178, p = 0.014`)** — a textbook Chen and Roth (2024) arbitrary-constant distortion.
- **Sign flip burying a real positive effect on `solarcons.enduse_current` (`10 / 1,071` zeros):** B&W's `log(x + 1e-9)` turns **`-0.256 (p = 0.611)`** (negative!), dragged down by 10 zeros at `-20.72`, whereas clean **PPML is strongly positive (`+0.718, p = 0.016`)**.

### 2. Two-Way Fixed Effects Destroy Dynamic IRT Latent Variable Reliability (`kill_c1_f4_posterior_reliability.csv`, `kill_c3_00_descriptives_reliability.csv`)

Dynamic IRT indices (`climate_irt` from Bergquist and Warshaw; `mass_cult_con_est` from Caughey and Warshaw) are widely plugged into TWFE regressions. Using B&W's own 200 posterior draws (`N = 1,100`), we computed exact signal-to-total variance reliability (`Var(PostMean) / Mean_Var(Draw)`) after absorbing fixed effects:

| Fixed-Effects Specification | Signal Variance (`Var_PostMean`) | Implied Posterior Noise Variance | Signal Reliability |
| :--- | :---: | :---: | :---: |
| **Pooled (no FE)** | `1.0042` | `0.0775` | **`92.8%`** |
| **State + Year FE** | `0.0792` | `0.0915` | **`46.4%`** |
| **State + CensusRegion x Year FE** | `0.0628` | `0.0861` | **`42.2%`** |
| **State Linear Trends + Year FE** | `0.0242` | `0.0882` | **`21.5%`** |

![Fixed Effects Collapse IRT Policy Reliability](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig6_irt_twfe_reliability.png)

Because fixed effects strip 92%-98% of cross-state variance while leaving posterior estimation error intact (`~0.086`), propagating B&W's posterior draws via Rubin's rules attenuates TWFE slopes by **56%-77%**. The same problem is even sharper for Caughey-Warshaw mass cultural opinion: only **3.22%** of `mass_cult_con_est` variance survives `State + Year` FE (`mean SE / sd_twfe = 1.78`).

### 3. The Electricity Ceiling, Baseline-Tonnage Concentration, and Exact Accounting Warnings (`kill_c1_2a_c1b_splits.csv`, `kill_c1_3a_c1c_tonnage.csv`)

- **Electricity Ceiling (`PARTIALLY SURVIVED`):** Across all 50 states (`1998-2020`, `State + Region x Year`), `climate_irt_lag1` is associated with lower electric-sector CO2 (`-0.123, p = 0.007` unweighted; `-0.141, p < 0.001` pop-weighted), while non-electric CO2 (transport, industry, buildings — over half of US CO2) is a tight null (`-0.006, p = 0.698` pop-weighted; the apparent `1999 -> 2020` drop is 100% 2020 blue-state COVID lockdowns, `t = -6.06, p < 0.0001`).
- **Baseline-Tonnage Concentration (Descriptive Fact Only):** High-IRT states (`n = 14`) started at just `4.12 t/capita` electric CO2 in 1998 and cut `-47.6% = -1.91 t/capita`, whereas Low/Mid-IRT coal states (`n = 36`) started at `15.26 t/capita` and cut `-45.2% = -6.17 t/capita` — **3.2x more physical CO2 tons per capita** (replicated in Holdout A at `2.3x`). Crucially, Hostile Reviewer 2 proved that the positive linear-level OLS slope (`+1.635 t/pc, p = 0.021`) is a mechanical parallel-trends violation: controlling for `i(Year, Base_ElecCO2)` erases it (`-0.077, p = 0.804`) and tonnage-weighted PPML is negative (`-0.097, p = 0.001`).
- **Original Thesis Diagnostics (`01_thesis_baseline_audit.csv`, `hunt1_kaya_twfe.csv`):** Switching from 4-region clustering to 50-state clustering and dropping the post-treatment nominal GDP collider overturns the thesis's core claim that polarization or Republican ideology raises per-capita emissions (`PolarizationLag1 p = 0.195`; `RepsLag1 p = 0.204` without GDP). Meanwhile, the thesis's Poisson GLM on zero-inflated mandate counts erased the huge OLS partisan mandate gap (`Ideology -0.70 to -1.10, p < 0.001`) because low-baseline red states going `0 -> 1` show faster multiplicative growth than blue states going `2 -> 5` (Roth and Sant'Anna 2023).

---

## PART II (Rank #4 — `PARTIALLY SURVIVED`, Punch: Medium, Fragility: Medium-High): Early-Era Cultural Sorting of Climate Mandates (`C3a`)

- **What Survived (`kill_c3_01_splits_c3a.csv`, `kill_c3_04_confounding_c3a.csv`):**
  - On `Pol_MandateCount`, mass cultural conservatism (`mass_cult_con_est`) beats mass economic conservatism (`-1.457, p < 0.0001` vs. `-0.404, p = 0.0001`), replicates in **Holdout A (`-1.217, p = 0.032`)**, survives **all 13 confounding specs** (including `State[Year]` linear trends `-0.879, p < 0.0001`, `BaseAll x Year`, `CensusDiv x Year`, and general economic/social policy conservatism), passes **50/50 LOSO**, `B = 500` RI (`p = 0.002`), lagged-opinion IV (`F = 956, b = -1.90, p < 0.0001`), and `sensemakr` (`RV_q = 62.1%, RV_qa = 50.6%`).
  - On `climate_irt` and `ClimateExcess` (above general economic + social policy conservatism), `z_cult` survives Full 50 TWFE (`-0.296, p = 0.002`), B&W Y-posterior Rubin's rules (`p = 0.015`, 94% draws `p < 0.05`), 50/50 LOSO, and RI (`p = 0.004`).
- **Why It Is Demoted to Rank #4 (Two Real Wounds):**
  1. **Two-Regime Historical Break (1999-2007 vs. 2008-2019):** 100% of the within-state TWFE link occurred in the **1999-2007 formative era** (`climate_irt -0.442, p < 0.0001`; `Mandates -1.58, p < 0.0001`). Across **2008-2019** (`N = 600`) and **Holdout B (2017-2020)**, within-state cultural opinion shifts are **dead zero or wrong-signed** (`climate_irt +0.115, p = 0.084`; `Mandates -0.270, p = 0.206`; Holdout B `+0.007, p = 0.968`) because red-state social liberalization catch-up (`cor(cult_2007, d_cult_07_16) = -0.489`) broke the dynamic link even as the **cross-sectional cultural cleavage widened monotonically** (`-0.678 SD, p < 0.0001` in 2017-2019).
  2. **Severe X-Side Noise:** `climate_irt` fails Holdout A (`p = 0.250`), `BaseCult x Year` (`p = 0.126`), `Region x Year` (`p = 0.122`), and parametric X-side measurement-error propagation (`Rubin p = 0.13-0.25`).
- **Note on Killed Sibling (`C3b`):** The interaction `z_cult x z_polar` ("polarized cultural responsiveness") was **completely killed** across 8 independent tests (see Graveyard #6 in [AWH_00](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_00_MASTER_RANKING_AND_GRAVEYARD.md)).

---

## PART III (Rank #5 — `PARTIALLY SURVIVED`, Punch: Medium, Fragility: High): Industrial Polarization Scope Condition (`C5a`)

- **What Survived (`kill_c5_c5a_splits.csv`):** In the Full 50-state sample (`State + Region x Year + Mfg x Year + Pol x BaseIdeo + BaseIdeo x Year`), `Polarization_lag1 x z_Base_Mfg` is monotonic across manufacturing quartiles (`Q4 vs Q1`: `RPS -16.9, p = 0.0044`; `climate_irt -1.98, p = 0.0012`), passes **50/50 LOSO** and `B = 500` RI (`p = 0.014`) on `Pol_MandateCount` (`-1.41, p = 0.0032`), and becomes strong on `RPS` (`-11.91, p < 0.0001`) and `climate_irt` (`-0.858, p = 0.0024`) once Hawaii's broken 2017-2018 25-0 Senate polarization drop is fixed (or using House-only `h_diffs`: `RPS -6.47, p = 0.0061`).
- **Why It Is Demoted to Rank #5 (High Fragility — Descriptive Only):**
  1. Fails Holdout A (`RPS -7.79, p = 0.587`; `Mandates +0.79, p = 0.892`; formal pooling test rejects Discovery = Holdout A at `p = 0.004`).
  2. Collapses to zero under `State[Year] + Year` linear trends (`RPS +2.88, p = 0.345`; `climate_irt +0.058, p = 0.628`; `Mandates +0.040, p = 0.916`).
  3. Fails lead placebos on `Pol_MandateCount` (`Joint Lead1 = -0.733, p = 0.030`) and `EERS_target` (`Lead1 = -0.364, p = 0.020`).
  4. Moves general social (`+0.529, p = 0.017`) and economic (`+0.356, p = 0.039`) policy conservatism alongside climate mandates, proving it reflects broad industrial conservative realignment rather than a climate-specific trap.
- **Note on Killed Siblings (`C5b` and `C5c`):** Both `Ideology x Base_Coal` and `Polarization x Base_Ideology -> GasTax` were **killed** on Holdout A, lead placebos, and `State[Year]` trends (see Graveyard #8 and #9 in [AWH_00](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_00_MASTER_RANKING_AND_GRAVEYARD.md)).
