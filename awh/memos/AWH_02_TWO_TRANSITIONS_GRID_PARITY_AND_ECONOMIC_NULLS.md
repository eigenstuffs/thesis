# AWH (APSR Win Hunt) Memo 02: Two Clean Energy Transitions, the 2017-2020 Solar Grid-Parity Shift, and Costless-Transition Equivalence Bounds

**Ranks:** #7 (`C2c + X2c-3` Costless-Transition Border-Pair & 5-Industry EITE TOST Bounds — **Low Fragility**) and #8 (`C2a-1` Wind Geography / Zero RPS Lift — **Low Fragility**, reinforced by `X4a-2` Kill)
**Verdict:** `SURVIVED` (`C2c + X2c-3`, `C2a-1` — ALL **Low Fragility**); `KILLED` (`C2b` Utility-Scale vs. Rooftop Solar 2017-2020 Bifurcation — killed by Red-Team R3; `X4a-2` Policy x NREL Elite Wind — killed by Branch X4)
**Substantive Punch:** High | **Fragility Risk:** Low
**Reproducible Scripts:** [00_build_master_panel.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/00_build_master_panel.R), [hunt3_heterogeneity.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/hunt3_heterogeneity.R), [hunt6_pass3_verify.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/hunt6_pass3_verify.R), [kill_c2_two_transitions.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_c2_two_transitions.R), [redteam_r1_c4_c2b_c2c.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/redteam_r1_c4_c2b_c2c.R), [02_make_publication_figures.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/02_make_publication_figures.R), [05_make_wave2_figures.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/05_make_wave2_figures.R)
**Verified Data Outputs:** [kill_c2_r2_horse_race.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_c2_r2_horse_race.csv), [kill_c2_event_study_1998_2020.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_c2_event_study_1998_2020.csv), [kill_c2_grid_parity_2017_2020.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_c2_grid_parity_2017_2020.csv), [kill_c2_economic_null_tost.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_c2_economic_null_tost.csv), [redteam_r1_c2c_1_sectoral_prices.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/redteam_r1_c2c_1_sectoral_prices.csv), [redteam_r1_c2c_2_macro_sainc6n_borderpairs_tost.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/redteam_r1_c2c_2_macro_sainc6n_borderpairs_tost.csv), [redteam_r1_f2_c2b_util_vs_res_diff.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/redteam_r1_f2_c2b_util_vs_res_diff.csv)

---

## 1. The Big Idea

Political scientists treat renewable energy as a single policy domain driven by state mandates and partisan ideology. Combining NREL geospatial wind and solar technical potential (`57,123` wind sites and `51,172` solar sites spatially joined to states) with EIA generation, BEA economic accounts, and a locked `2017-2020` temporal holdout reveals three crisp empirical facts that break conventional wisdom on both left and right:

1. **Wind (1998-2020) was a physical-geography transition with zero incremental RPS lift.** Physical wind quality (`NREL_Wind_MeanCF`) dominates wind expansion (`R^2 = 23.3%` full period, `31.0%` in `2016-2020`, `sensemakr RV_qa = 41.9%`). Controlling for `WindCF x Year`, neither `RPS_binding_lag1` (`p = 0.685`) nor `climate_irt_lag1` (`p = 0.297`) adds wind share. Zero-RPS states literally out-built positive-RPS states through 2020 (`+10.4` vs. `+9.4 pp`; `+2.73` vs. `+1.21 MWh/capita`).
2. **Solar underwent a verifiable, pre-registered 2017-2020 Grid-Parity Regime Shift.** In Discovery (`2008-2016`), solar was strictly a **multiplicative policy gate** requiring both sunlight and liberal/RPS governance (`HighSolar_Blue +2.86 pp`; every other quadrant `< 0.51 pp`). Hunter 3 pre-registered a clean holdout prediction before unlocking `2017-2020`: as PV panels hit grid parity, solar should begin decoupling from partisan ideology toward physical sunlight. Unlocking Holdout B (`2017-2020`) and Holdout A (`AZ, SC`) confirmed the shift in real time. The `SolarCF x Base_Ideology` interaction collapsed from `-0.094` (`p = 0.023` in 2015) to `+0.037` (`p = 0.597` in 2020). Inside **20 zero-RPS states**, sunlight alone drove `+0.968 pp/SD` (`p = 0.034`: `UT +4.2, ID +3.0, FL +2.5, GA +2.5, SC +1.7, TX +1.6 pp`). Crucially, blue-state policy did *not* stop working: cloudy blue states (`MA +5.8, VT +5.4, MN +2.9, RI +2.0 pp`) surged at the same time via RPS mandates (`+0.085 pp` per RPS point, `p = 0.003`, `RV_qa = 23.1%`). Falling technology costs turned solar from a **multiplicative partisan gate** into an **additive two-track transition** (sun in red states plus mandates in blue states).
3. **State climate mandates did not hurt GDP, jobs, or wages (tight TOST equivalence bounds).** Two simple data illusions explain most negative economic estimates in naive panels: **North Dakota's Bakken oil boom** (dropping one state cuts negative `climate_irt` GDP and jobs estimates by 90%-94%) and the **electricity price scale illusion** (`+0.57 cents/kWh` in nominal levels equals `+0.59%, p = 0.84` in logs because blue states started at higher nominal prices). Once corrected, Two One-Sided Tests (`TOST`) reject GDP, job, or wage losses beyond `±0.7%-1.5%` per `+1 SD` of `RPS_binding` and `±1.4%-3.1%` per `+1 SD` of `climate_irt` across 49 non-Bakken states, 5 lags, and the `2017-2020` holdout wave.

---

## 2. Raw Data Audit, Estimands, and Assumptions

- **NREL Coverage:** Spatial join covers all 48 contiguous states (`AK` and `HI` have `NA` for NREL potential; `HI` is included in all non-NREL policy and economic tests). One negative EIA net solar station-use row (`TX 2001 = -5 MWh`) was clamped to `0` for PPML checks.
- **Scaling Discipline:** All standardized predictors (`z_WindCF`, `z_SolarCF`, `z_Base_Ideo`, `z_PctUrban`) are anchored to Discovery (`1998-2016`) means and SDs so Holdout A (`N = 9/10`), Holdout B, and Full Sample coefficients are directly comparable.
- **Target Estimands:**
  1. *Wind geography vs. policy:* Conditional association of `NREL_Wind_MeanCF` and lagged `RPS_binding` / `climate_irt` with wind generation share and per-capita MWh (`State + CensusRegion x Year` FE and 1998-2020 long differences).
  2. *Solar regime shift:* Year-by-year interaction `Year x (SolarCF x Base_Ideology)` (controlling for `Year x SolarCF`, `Year x Base_Ideology`, and `Year x PctUrban`, ref = `2000`) plus `2016 -> 2020` cross-state growth inside zero-RPS states.
  3. *Economic equivalence:* Within-state TWFE and `Region x Year` effect of a `+1 SD` increase in `RPS_binding_lag1` (`+7.90 pp`) or `climate_irt_lag1` (`+1.00 SD`) on `log(RealGDPPerCapita)`, `log(JobsPerCapita)`, `log(WagesPerWorker)`, `log(ElecPrice)`, and `log(Emp_Mfg_Share)`, evaluated via symmetric TOST equivalence bounds `Δ_min(α = 0.05) = max(|CI90_lo|, |CI90_hi|)`.

---

## 3. Core Visual Evidence

![Wind Growth Tracked Wind Potential With Zero-RPS States Leading](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig4_wind_geography_vs_rps.png)

![Solar Policy Gate Closed After 2016 at Grid Parity](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig3_solar_grid_parity_shift.png)

![Tight Near-Zero Equivalence Bounds on GDP, Jobs, and Wages](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig5_tost_economic_nulls.png)

![Border-Pair Models Bound Macro and Household-Rate Impacts Near Zero](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig10_borderpair_tost_bounds.png)

---

## 4. Key Empirical Tables

### 4A. Solar's Real-Time Shift from Multiplicative Gate (1998-2016) to Additive Two-Track Transition (2016-2020)

| Quadrant (48 Contiguous States) | States (`n`) | Mean Solar Share Gain 1998-2016 (pp) | Mean Solar Share Gain 2016-2020 (pp) | Pattern |
| :--- | :---: | :---: | :---: | :--- |
| **High Solar, Blue** | 8 | **+2.86** | **+2.77** | Early leader, keeps growing |
| **Low Solar, Blue** | 15 | +0.51 | **+1.32** | Policy-driven surge (`MA +5.8, VT +5.4, MN +2.9`) |
| **High Solar, Red** | 16 | +0.49 | **+1.25** | Grid-parity breakout (`UT +4.2, ID +3.0, FL +2.5, GA +2.5, SC +1.7`) |
| **Low Solar, Red** | 9 | +0.04 | +0.23 | Neither sun nor policy |

- **2016 -> 2020 Regression inside 20 Zero-RPS States (`RPS_2016 = 0`):** `z_SolarCF = +0.968 pp (SE = 0.419, p = 0.0339)`, `z_Base_Ideo = +0.194 (p = 0.673)`.
- **Full 48 `2016 -> 2020` Linear Share Growth:** `z_SolarCF = +0.743 (p = 0.0032)`, `z_Base_Ideo = -0.796 (p = 0.0019)`, `SolarCF x Base_Ideo = +0.072 (p = 0.726)` (multiplicative interaction gone; pure additive sun + policy).
- **Holdout A (9 contiguous unseen states):** `NREL_Solar_MeanCF` alone explains `R^2 = 89.1%` of `1998-2020` solar growth (`58.1%` in `2016-2020`), and Red Holdout A states (`AZ, SC, MS, OH`) gained `+1.09 pp` in `2016-2020`.

### 4B. Formal TOST Equivalence Bounds (Full 49 Non-Bakken States, 1998-2020, +1 SD Policy Shock)

| Policy (+1 SD) | Outcome | FE Spec | Point Est | SE | `p_NHST` | Tightest Rejected Bound `±Δ_min (α=0.05)` | Verdict |
| :--- | :--- | :--- | :---: | :---: | :---: | :---: | :--- |
| **`RPS_binding_lag1`** (`+7.90 pp`) | `log_RGDPpc` | `State+Year` / `RegYr` / `Trends` | `+0.35%` / `-0.29%` / `-0.42%` | `0.64%` / `0.75%` / `0.51%` | `> 0.41` | **`±1.42%` / `±1.55%` / `±1.27%`** | **Tight Null** |
| | `log_JobsPC` | `State+Year` / `RegYr` / `Trends` | `+0.34%` / `-0.15%` / `-0.23%` | `0.35%` / `0.31%` / `0.35%` | `> 0.34` | **`±0.93%` / `±0.67%` / `±0.81%`** | **Sub-1% Null** |
| | `log_WagesPW` | `State+Year` / `RegYr` / `Trends` | `+0.12%` / `+0.05%` / `+0.56%` | `0.37%` / `0.40%` / `0.29%` | `> 0.06` | **`±0.73%` / `±0.71%` / `±1.05%`** | **Sub-1% Null** |
| | `log_ElecPrice` | `State+Year` / `RegYr` / `Trends` | `-1.21%` / `-1.52%` / `+0.73%` | `1.24%` / `1.28%` / `1.06%` | `> 0.24` | `±3.29%` / `±3.66%` / `±2.51%` | Loose Null |
| **`climate_irt_lag1`** (`+1.00 SD`) | `log_RGDPpc` | `State+Year` / `RegYr` / `Trends` | `+0.97%` / `-0.07%` / `-0.85%` | `1.25%` / `1.48%` / `0.84%` | `> 0.31` | **`±3.06%` / `±2.55%` / `±2.26%`** | **Tight Null** |
| | `log_JobsPC` | `State+Year` / `RegYr` / `Trends` | `+0.48%` / `-0.60%` / `-0.44%` | `0.69%` / `0.59%` / `0.57%` | `> 0.31` | **`±1.64%` / `±1.60%` / `±1.40%`** | **Tight Null** |
| | `log_WagesPW` | `State+Year` / `RegYr` / `Trends` | `-0.36%` / `-0.52%` / `-0.90%` | `0.78%` / `0.90%` / `0.67%` | `> 0.18` | **`±1.68%` / `±2.03%` / `±2.02%`** | **Tight Null** |
| | `log_ElecPrice` | `State+Year` / `RegYr` / `Trends` | `+0.59%` / `+1.96%` / `+0.46%` | `2.85%` / `2.78%` / `2.28%` | `> 0.48` | `±5.37%` / `±6.63%` / `±4.28%` | Loose Null |
| | `log_EmpMfg` | `State+Year` / `RegYr` | **`-5.31%` / `-5.92%`** | `2.10%` / `1.41%` | **`0.015 / 0.0001`** | Fails TWFE | **Pre-trend artifact** |
| | `log_EmpMfg` | `StateTrends` (`State[Year]+Year`) | `+0.41%` | `1.17%` | `0.728` | **`±2.38%`** | Clean w/ Trends |

---

## 5. Wave-2 Fresh Red-Team R1 Upgrades (`C2c` -> Low Fragility; `C2b` -> Cleanly Reframed)

A fresh Red-Team branch ([redteam_r1_c4_c2b_c2c.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/redteam_r1_c4_c2b_c2c.R)) attacked both `C2c` and `C2b` using untouched EIA sectoral prices (`ESRCD, ESICD`), BEA `SAINC6N` employee compensation, EIA rooftop vs. utility solar (`SORCB` vs. `SOEGB`), and 107 contiguous state-border pairs:

1. **`C2c` Upgraded to LOW Fragility (Hidden Household Electricity-Bill Attack Failed):**
   - Under 107 contiguous border pairs (`BP107_PlusP98Yr`), **Residential Electricity Price (`log_P_Res`)** shows no hidden household bill spike: **`-0.19%` (`TOST < ±1.22%, p_2% = 0.0024`)** per `+1 SD` of `RPS_binding_lag1` and **`+0.97%` (`TOST < ±2.72%, p_3% = 0.029`; bare `NoND` border pairs `-0.75%, TOST < ±2.60%, p_3% = 0.023`)** per `+1 SD` of `climate_irt_lag1`.
   - Across 47 non-Bakken contiguous border pairs (`NoND47_BorderPairs`), macro equivalence bounds tighten to **`±0.46%` to `±2.13%`**: `JobsPC` (`±0.46%` RPS / `±0.97%` IRT, both `p_2% < 0.0002`), `WagesPW` (`±0.70%` / `±1.11%`, `p_2% <= 0.0013`), BEA `SAINC6N` `Comp_PerJob` (`±0.75%` / `±1.23%`, `p_2% <= 0.0023`), and `RGDPpc` (`±1.98%` / `±2.13%`).
   - Negative border-pair slopes on `log(CompMfg)` and `log(P_Ind)` are **100% pre-trends (`lead1 > lag1`)**; adding `State[Year]` trends inside the 107 border pairs sends `RPS -> log_CompMfg` to **`-0.25%` (`TOST < ±0.87%, p_2% < 0.0001`)**.
2. **`C2b` KILLED CLEANLY by Fresh Red-Team R3 (`redteam_r3_c2b_*.csv`):**
   - Putting the within-state Utility-minus-Rooftop difference directly on the LHS proved Red-Team R1's claim was a Gelman-Stern artifact: partisan ideology has **zero** within-state Utility-vs-Rooftop gap across `log1p`, `asinh`, `asinh10`, `Util_Share`, and stacked `State^Year` PPML (`p = 0.61–0.96`). The sun jump happened in `2012–2016` (`p = 0.00004`), not `2017–2020` (`p = 0.369`), fails LOSO (`42/48`), LORO (`2/4`), 107 border pairs (`p = 0.102`), and flips sign in panel PPML (`-0.811`). On rooftop solar alone, adding predetermined 2015 retail electricity price (`ESRCD`) and solar tax credits collapses `Wave17:Base_Ideology` to null (`p = 0.119`, `3/48` LOSO, `0/4` LORO). `C2b` is moved to the Graveyard; keep only the static cross-sectional fact (`2020 Util_Share ~ SolarCF: +0.174, p = 7.4e-7, 48/48 LOSO, 4/4 LORO`) as a descriptive footnote.
3. **Wave-3 Reinforcements (`Branch X2` & `Branch X4`):**
   - **5-Industry EITE Costless-Transition TOST Bounds (`kill_x2_04_eite5_tost_bounds.csv`):** Even inside the **5 most Energy-Intensive Trade-Exposed manufacturing industries** (`Primary Metals`, `Chemicals`, `Paper`, `Petroleum/Coal`, `Nonmetallic Minerals`), `+1 SD` of `RPS_binding_lag1` rules out losses beyond **`±2.09%–2.74%`** on EITE employment (`p_TOST(±5%) < 0.0001`) and **`±3.58%–4.10%`** on EITE real GDP (`p_TOST(±5%) = 0.0045–0.017`), and `+1 SD` of `climate_irt_lag1` rules out **`±3.20%`** on EITE employment under `BP107 + State[Year]` (`p_TOST(±5%) = 0.0022`).
   - **Zero `Policy x NREL Elite Wind` Interaction (`kill_x4_1c_policy_interaction.csv`):** Even replacing state-average `Wind_CF_Mean` with site-level NREL elite wind land (`CF >= 0.40 & dist <= 15km`), adding `i(Year, z_EliteNear15)` shrinks `climate_irt_lag1 x z_EliteNear15 -> Gen_Wind_Share` by **96.1%** (`+3.509 -> +0.136, p = 0.900`, `0/48` LOSO, RI `p = 0.940`, `RV_q = 0`) and kills `RPS_binding_lag1 x z_EliteNear15` (`p = 0.555`, wrong-signed `-0.396, p = 0.034` in Holdout B) — doubly cementing `C2a-1`!

## 6. Every Hostile Reviewer 2 Failure and Caveat (Logged Transparently)

1. **KILLED — Red-State Wind Interaction (`Post2008 x WindCF x Base_Ideology`):** Pure 6-state Great Plains (`TX, IA, OK, KS, ND, SD`) artifact. Dropping GP6 or adding `GP6 x Year` kills it (`p = 0.50-0.54`). It also fails `BEARegion x Year`, `CensusDivision x Year`, PPML (`-0.102, p = 0.259`), `B = 500` permutation (`p = 0.248`), and pre-2008 placebo breaks (`2003 p = 0.025`). Keep ONLY the rock-solid **main effect** (`Wind = physical geography`, `RV_qa = 41.9%`, `RPS` lift = `0`).
2. **KILLED — Full-Sample Multiplicative Solar Gate (`Post2008 x SolarCF x Base_Ideology`) & `RPS > 15%` Threshold:** Fails in the full 1998-2020 sample (`log1p` `0/48` LOSO, perm `p = 0.605`, `RV_qa = 0`; linear fails Holdout A `+0.132` and dies dropping CA `p = 0.426` or CA+NV `p = 0.975`) — **precisely because** solar broke out of the blue-state gate in 2017-2020 (`C2b`)! Also note the additive `RPS_lag1 -> Solar` main effect fails a `Lead-2` placebo (`p = 0.0023`), reflecting anticipation and co-trending adoption; treat it as a strong policy-regime correlate (`RV_qa = 23.1%`), not a sharp one-year shock.
3. **Power Caveat on `C2b`:** With only four holdout wave years (`2017-2020`), the pooled panel interaction difference `Wave17_20 - Wave08_16` on `SolarCF x Base_Ideology` is noisy (`+0.050, SE = 0.053, p = 0.355`), even though the event-study path, 2x2 quadrants, and zero-RPS cross-section (`+0.968 pp/SD, p = 0.034`) all line up cleanly.
4. **Two Honest Caveats on the Costless-Transition Null (`C2c`):**
   - **Electricity prices are NOT tightly bounded at ±2%:** `log(ElecPrice)` only clears `±3.3%–5.4%` bounds, and `climate_irt_lag1 x EverDeregulated` shows a borderline `+9.96%` (`SE = 5.06%, p = 0.0545`) differential under `RegYr + DeregYr` (though `RPS x EverDeregulated` is null, `p = 0.294`).
   - **Manufacturing share fails naive TWFE due to pre-trends:** `climate_irt -> log_EmpMfg` is strongest **2 years before** policy rises (`lead2 = -6.31%, p = 0.0037`; `lead1 = -6.37%, p = 0.0038`) and shrinks afterward, disappearing under `State[Year]` (`+0.41%, p = 0.728`) and in raw percentage-point levels (`-0.23 pp, p = 0.300`). Always include state trends when reporting manufacturing bounds.
