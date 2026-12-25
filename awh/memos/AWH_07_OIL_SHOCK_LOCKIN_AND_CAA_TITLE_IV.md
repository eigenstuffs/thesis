# AWH (APSR Win Hunt) Memo 07: The 1973–1990 Infrastructure Lock-In and the 1990 Clean Air Act Federal Cap-and-Trade Benchmark

**Ranks:** #3 (`X1a.3a + X1a.2a` 1973–1990 Infrastructure Capital Lock-In vs. Modern Climate Policy) and #4 (`X1b.1` 1990 Clean Air Act Title IV Federal Cap-and-Trade vs. State Climate Federalism)
**Verdict:** `SURVIVED` (`X1a.3a`, `X1a.2a`, `X1b.1` — ALL **High Punch, Low Fragility**); `KILLED` (`Oil_Elec_70 -> Nuclear`, `Oil_Elec_70 -> Within-Region/BP CI`, `Oil_Elec_70 -> Long-Run Price`, `EverDereg`, Phase I/II partisan timing split)
**Substantive Punch:** High | **Fragility Risk:** Low
**Reproducible Scripts:** [hunt12_01_build_and_descriptives.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/hunt12_01_build_and_descriptives.R), [kill_x1_01_build_and_audit.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_x1_01_build_and_audit.R), [kill_x1_02_target1_realignment_oilshock.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_x1_02_target1_realignment_oilshock.R), [kill_x1_03_target1_lockin_and_tautology.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_x1_03_target1_lockin_and_tautology.R), [kill_x1_04_target2_caa_titleIV.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_x1_04_target2_caa_titleIV.R), [06_make_wave3_figures.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/06_make_wave3_figures.R)
**Verified Data Outputs:** [kill_x1_03_r2_horserace.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_x1_03_r2_horserace.csv), [kill_x1_03_oos_disc40_to_holdoutA.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_x1_03_oos_disc40_to_holdoutA.csv), [kill_x1_03_hostile_attackB_1973shock_ctrlCI70.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_x1_03_hostile_attackB_1973shock_ctrlCI70.csv), [kill_x1_03_borderpairs_107_lockin.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_x1_03_borderpairs_107_lockin.csv), [kill_x1_04_caa_yearly_eventstudy.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_x1_04_caa_yearly_eventstudy.csv), [kill_x1_04_hostile_PRB_ITS_cliffs.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_x1_04_hostile_PRB_ITS_cliffs.csv), [kill_x1_04_partisan_neutrality_tost.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_x1_04_partisan_neutrality_tost.csv)

---

## 1. The Big Idea

Almost every study of US state climate politics begins around 1998, when state climate mandates (`RPS`, `EERS`, `RGGI`, `AB 32`) started appearing. Unlocking the untouched 1970–1997 historical archives inside this repository (`EIA_energy.csv`, `EIA_annual_totalconsumption_state.csv`, `EIA_emission_annual_1990-2020.csv`, and Caughey-Warshaw `1932–2020`) reframes the entire fifty-year political economy of American decarbonization around two granite-solid findings:

1. **The 1973–1990 Infrastructure Capital Fork Still Governs Modern State Carbon Intensity — While State Climate Policy Adds Literal Zero (`X1a.3a + X1a.2a`):**
   - In 1970, liberal states were **not** lower-carbon (`r(mass_cult_con, CI_Gross) = -0.079` across 50 states). Coastal liberal states ran their grids on oil, which got hit by the **1973 OPEC Oil Shock**: flat pre-trends in `1970–1973` followed by an instant 1974 electricity price spike (`+0.222 log pts, p = 0.0012` in `Region x Year`; `+0.635, p = 0.0009` in unseen Holdout A excl. `HI`) and a permanent 50-year reallocation out of oil into natural gas through `2017–2020` (`Oil -1.030, p < 1e-42`; `Gas +0.871, p = 5.7e-9`; 107 border pairs `+0.534, p = 0.0003`, 100% LOSO, 100% LORO, RI `p = 0.002`).
   - Trained strictly on the 40 Discovery states and tested out of sample on the **10 unseen Holdout A states**, **1990 energy infrastructure** achieves **`OOS R^2 = +0.719` (2019 pre-COVID) and `+0.720` (2020)** (`r = 0.860 / 0.872`), whereas **2019 state climate policy** (`climate_irt + Mandates + RPS`) gets **negative `OOS R^2 = -0.142` (2019) and `-0.065` (2020)**. Adding 2019 climate policy on top of 1990 infrastructure adds literal zero (`Full 50 F = 0.67, p = 0.574`; 107 Border Pairs `d_clim_2019 = +0.0001, p = 0.962`).
   - **Defeats the persistence tautology attack:** Controlling for pre-shock `1970` carbon intensity (`CI_70`), 2019 climate policy, ideology, and region, the **1970–1990 infrastructure shock itself** (`d_CI_70_90: +0.612, p = 7.3e-9, RV_q = 61.1%`) and specifically the **1970–1990 nuclear buildout** (`d_Nuc_70_90: -0.0207, p = 7.8e-6, RV_q = 44.8%`) replicate in unseen Holdout A (`p = 0.0034 / 0.010`), 107 Border Pairs (`p = 2.7e-6 / 0.0004`), 100% LOSO, 100% LORO, and RI (`p = 0.002`).
2. **Federal Cap-and-Trade (1990 Clean Air Act Title IV) Cut Pollution Identically Across Red and Blue States — Unlike Fragmented State Climate Federalism (`X1b.1`):**
   - Controlling for linear Powder River Basin (PRB) rail-deregulation pre-trends (Staggers Act 1980), **Title IV Phase I produced an exact vertical cliff in 1995** on coal sulfur intensity (`log_SO2_CoalBTU`, 42 coal states with `Coal_Elec_90 >= 5%`, excl. `AK`): **`jump95 = -0.492 (SE = 0.101, p = 1.7e-5)`**, passing 42/42 LOSO, 4/4 LORO, RI `p = 0.002`, and `sensemakr RV_q = 62.9%` (`RV_qa = 49.7%`). It replicates in unseen Holdout A (`-0.396, p = 0.016`; Ohio plunges from `1.58` to `0.909`), far from Wyoming PRB coal (`Northeast + South: -0.577, p = 0.040`), and across 90 contiguous coal border pairs (`-0.411, p < 0.0001`).
   - **Unlocking Holdout A (`OH, WI`) sharpened the political finding:** Federal cap-and-trade produced **identical 1995 cliffs** in Conservative (`-0.422, p < 0.001`) and Liberal (`-0.405, p = 0.015`) coal states, passing formal TOST partisan neutrality (`log_SO2_CoalBTU b = -0.012, p = 0.773`, TOST `p = 0.018` at `±0.10`; 90 Border Pairs `-0.017, p = 0.719`). Aggregate `SO2` fell `-90.3%` in conservative states vs. `-93.5%` in liberal states (`1990–2019`; Holdout A `-89.4%` vs. `-95.3%`). Over the exact same 30-year window under state climate federalism, electric `CO2` diverged sharply by party (`log_Elec_CO2 +0.061/decade, p = 0.0095`; 107 Border Pairs `+0.057, p = 0.0072`; Holdout A `+30.9%` in conservative states vs. `-37.4%` in liberal states).

---

## 2. Raw Data Audit, Estimands, and Assumptions

- **Gross Primary Energy Correction (`TETCB_Gross = TETCB - ELISB`):** EIA SEDS `TETCB` subtracts net interstate electricity exports (`ELISB < 0`), creating physically impossible carbon intensities (`0.162 MMT/TBtu`) in coal-exporting states (`WV, WY`). Adding back net exports yields `TETCB_Gross > 0` across all `2,550` state-years (`1970–2020`) and physically bounded `CarbonIntensity_Gross` (`0.0256` to `0.0857 MMT/TBtu`).
- **Tiny-Coal Denominator Outliers (`AK` and `HI`):** Both Alaska (`CLEIB = 4,585 BBtu`, `SO2/CoalBTU = 3.06`) and Hawaii (`0.02%` coal share, `SO2/CoalBTU = 3.00`) have tiny 1990 coal denominators. Filtering `Coal_Elec_90 >= 5%` and excluding `AK` leaves 42 clean contiguous coal states (`34` Discovery + `8` Holdout A) and 90 contiguous coal border pairs.
- **1995 EIA `NOx` CEMS Break Caught:** National `Coal_NOx` drops `-27%` in 1995 led by low-sulfur western states (`WA, AR, MT, LA, OK, AZ`), reflecting Title IV's 1995 Continuous Emissions Monitoring System switch rather than physical abatement. We anchor the Title IV discontinuity strictly on `SO2 / CoalBTU`.

---

## 3. Core Visual Evidence

![1990 Energy Infrastructure Predicts 2019 Carbon Intensity Out of Sample](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig12_1990_infra_vs_2019_ci.png)

![1990 Clean Air Act Phase I Cut Coal Sulfur Identically in Red and Blue States](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig13_caa1995_phase1_cliff.png)

---

## 4. Key Empirical Tables

### 4A. True Out-of-Sample Prediction & Non-Tautological `1970–1990` Shock (`CI_Gross_2019`, Pre-COVID)

| Test / Specification | Full 50 / 107 Pairs | Unseen Holdout A / 35 Pairs | LOSO / LORO | RI `p` (`B = 500`) | `sensemakr RV_q` |
| :--- | :---: | :---: | :---: | :---: | :---: |
| **OOS Prediction (Train Disc 40 -> Test Holdout A):** `1990 Infra` | `Full R^2 = 0.764` | **`OOS R^2 = +0.719` (`r = 0.860`)** | — | — | — |
| **OOS Prediction (Train Disc 40 -> Test Holdout A):** `2019 Climate Policy` | `Full R^2 = 0.128` | **`OOS R^2 = -0.142` (`r = -0.043`)** | — | — | — |
| **Nested F-Test:** Add `2019 Climate Policy` on top of `1990 Infra` | `ΔR^2 = +0.011 (F = 0.67, p = 0.574)` | `p = 0.235` (no HI `p = 0.960`) | — | — | — |
| **Non-Tautological `1970->1990` Shock (`d_CI_70_90` ctrl `CI_70` + All)** | **`+0.612 (p = 7.3e-9)`** | **`+0.955 (p = 0.0034)`** | **100% / 100%** | **`0.002`** | **`61.1%`** |
| **1970–1990 Nuclear Buildout (`d_Nuc_70_90` ctrl `CI_70` + All)** | **`-0.0207 (p = 7.8e-6)`** | **`-0.0298 (p = 0.010)`** | **100% / 100%** | **`0.002`** | **`44.8%`** |
| **107 Border Pairs:** `d_dCI_70_90` / `d_dNuc_70_90` (ctrl `d_CI_70` + All) | **`+0.659 (2.7e-6)` / `-0.0162 (.0004)`** | **`+0.692 (.0002)` / `-0.0166 (.0012)`** | **100% / 100%** | **`0.002 / 0.014`** | **`56.4% / 35.2%`** |

### 4B. 1990 Clean Air Act Title IV Exact 1995 Phase I Cliff & Partisan Neutrality (`log_SO2_CoalBTU`)

| Sample / Test | `jump95` / Partisan Slope (`SE`, `p`) | Diagnostics |
| :--- | :---: | :--- |
| **All 42 Coal States ITS (`1990–2005`, ctrl linear PRB trend)** | **`-0.492 (0.101, p = 1.7e-5)`** | **42/42 LOSO, 4/4 LORO, RI `p = 0.002`, `RV_q = 62.9%`** |
| **Unseen Holdout A (8 Coal States incl. `OH, WI`)** | **`-0.396 (p = 0.016)`** | Pre-95 trend `-0.003/yr (p = 0.900)` |
| **Far from Wyoming PRB (`Northeast + South`, 22 states)** | **`-0.577 (p = 0.040)`** | Pre-95 trend `-0.013/yr (p = 0.538)` |
| **90 Contiguous Coal Border Pairs (`1995`, ref = `1994`)** | **`-0.411 (p < 0.0001)`** | Replicates across shared borders |
| **Conservative (24) vs. Liberal (18) Coal States (`1995`)** | **`-0.422 (<0.001)` vs. `-0.405 (0.015)`** | Identical cliff in red and blue coal states |
| **Partisan Neutrality (`1990–2019` `pol_90_z x dec` on `log_SO2_CoalBTU`)** | **`-0.012 (0.041, p = 0.773)`** | **TOST `p = 0.018` at `±0.10`**, 90 Pairs `-0.017 (p = 0.719)` |
| **Contrast: Electric `CO2` (`1990–2019` `pol_90_z x dec` on `log_Elec_CO2`)** | **`+0.061 (0.022, p = 0.0095)`** | **107 Pairs `+0.057 (p = 0.0072)`**, 100% LOSO, RI `p = 0.014` |

---

## 5. Honest Caveats and Sub-Claims Cut to Graveyard

1. **KILLED (`X1a.2b`):** `Oil_Elec_70 -> Nuclear Buildout` (`p = 0.648`), `Oil_Elec_70 -> Within-Region/Border-Pair CI_Gross` (`p = 0.538 / 0.549`), and long-run `1986–2020` electricity price persistence (`Region x Year` flips negative) were all killed. Also cut `Oil_Elec_70 -> EverDereg` (fragile to `HI`, Holdout 35 pairs, and LORO) and the 2019 2x2 shift-share claim (fails Holdout A and 2020 `policy_updated`).
2. **Log-Near-Zero Asymptote Warning (`X1b.2`):** Do not run a naive stacked log triple-diff (`log_Elec_CO2 - log_SO2`) over `1990–2019`, because tiny liberal states eliminating 96%–99.7% of `SO2` plunge 2–4 extra log units below conservative states that eliminated 90%. Present the contrast using `log_SO2_CoalBTU` TOST neutrality, 107 Border Pairs, and aggregate/Coal-42 percentage cuts.
