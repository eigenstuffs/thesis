# AWH (APSR Win Hunt) Memo 04: Prices Beat Mandates Across Sectors and the IRT Negative-Weight Irony

**Rank:** #2 Surviving Candidate (Wave-2 Crown Jewel)
**Verdict:** `SURVIVED` (`W1a-1` Statutory Gasoline Tax Elasticity + Pair-Sum Demand Proof, `W1a-3` Negative IRT Discrimination on Gas Taxes, `W1b-1` Residential Electricity Price Elasticity vs. Mandates); `KILLED` (`W1b-2` Industrial Natural Gas Price Elasticity)
**Substantive Punch:** High | **Fragility Risk:** Low
**Reproducible Scripts:** [04_build_extended_panel_v2.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/04_build_extended_panel_v2.R), [hunt7_prices_weather.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/hunt7_prices_weather.R), [kill_w1_prices_beat_mandates.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_w1_prices_beat_mandates.R), [kill_w1_01_irt_and_anomalies.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_w1_01_irt_and_anomalies.R), [kill_w1_02_forensics_deep.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_w1_02_forensics_deep.R), [05_make_wave2_figures.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/05_make_wave2_figures.R)
**Verified Data Outputs:** [kill_w1_w1a_splits_prices_vs_mandates.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_w1_w1a_splits_prices_vs_mandates.csv), [kill_w1_w1a_sunab_lpdid_eventstudy.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_w1_w1a_sunab_lpdid_eventstudy.csv), [kill_w1_forensic_pairsum_vs_pairdiff.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_w1_forensic_pairsum_vs_pairdiff.csv), [kill_w1_w1b_splits_prices_vs_mandates.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_w1_w1b_splits_prices_vs_mandates.csv), [kill_w1_w1b_division_bias_dynamics_iv.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_w1_w1b_division_bias_dynamics_iv.csv), [kill_w1_stress_loso_loro_ri_sensemakr.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_w1_stress_loso_loro_ri_sensemakr.csv)

---

## 1. The Big Idea

Most state climate politics research focuses on regulatory mandates: Renewable Portfolio Standards (RPS), Energy Efficiency Resource Standards (EERS), utility revenue decoupling, and composite climate policy scores. Using untouched EIA sectoral price and consumption series (`raw_prices.csv` and `EIA_annual_totalconsumption_state.csv`) alongside 107 contiguous state-border pairs from 1998 to 2019, we uncover a sharp substantive and measurement contrast:

1. **Direct prices and statutory gasoline taxes cut energy use sharply across both transport and households, while regulatory mandates sit near zero.**
   - **Transport (`W1a-1`):** A `$1/gal` cumulative statutory state gasoline tax increase reduces per-capita motor gasoline consumption by **`-30.7%` to `-36.4%`** (`t = -5.00` to `-5.24, p < 0.00001` in 107 contiguous border pairs, pre-COVID `1998-2019`). Discrete statutory hikes of at least `$0.03/gal` show flat zero pre-trends (`h = -4..-2`) and drop gasoline use by **`-1.98%` at `h = +1`** (`t = -6.59, p = 3.5e-8`). A clean Pair-Sum vs. Pair-Diff border decomposition proves **75% to 79%** of the drop is genuine aggregate demand reduction (`Pair-Sum -0.259, p = 0.0004`), not cross-border fuel shopping.
   - **Residential Electricity (`W1b-1`):** A 10% lagged residential electricity price increase cuts household electricity use per capita by **`-1.5%` to `-2.2%`** (`-4.60%` to `-7.05%` per `+1 SD`, `t = -5.97` to `-10.48, p = 6.9e-14`), replicating in both locked holdouts and passing every division-bias and cross-sector IV test. By contrast, `EERS`, `Decoupling`, `w_ee_21`, `RPS`, and `climate_irt` are **6x to 10x smaller per 1 SD** and pass tight `±1%` to `±2%` TOST equivalence bounds around zero once state trends are included.
2. **The IRT Negative-Weight Irony (`W1a-3`):** Bergquist and Warshaw's (2023) flagship dynamic climate policy index assigns `z_gasoline_tax` a **statistically significant negative discrimination parameter (`-0.0661, SE = 0.0297, z = -2.23`)**, compared to `+2.22` to `+2.77` for regulatory mandates. Why? Real CPI-deflated gas taxes fell across the United States from `$0.41/gal` in 1998 to `$0.21/gal` in 2019 while regulatory mandates expanded, and Republican highway-funding states (such as `PA`, `IN`, `NC`, `UT`, `ID`) sit near the top of the gas-tax distribution (`Year FE` correlation between gas taxes and `climate_irt`: `b = +0.0018, p = 0.84`). As a result, the discipline's standard climate policy index literally penalizes the one transport policy that demonstrably reduces fuel consumption.

---

## 2. Raw Data Audit, Estimands, and Identifying Assumptions

- **2020 COVID Lockdown Discipline:** Per-capita motor gasoline consumption fell sharply in 2020 during pandemic lockdowns, disproportionately in high-IRT coastal states. Including 2020 inflates `GasTax` slopes and manufactures a fake `climate_irt` effect on gasoline use (`-0.0666, p = 0.001` in 2017-2020 vs. null `-0.028, p = 0.439` in 2017-2019). All primary estimates lock the pre-COVID window (`1998-2019`, `N = 1,100` state-years; `4,494` border-pair state-years), with `1998-2020` reported alongside for transparency.
- **Anti-CPI Mechanical Trap:** Real gasoline taxes (`GasTax_2015USD`) drift down every year a state does not legislate because of CPI inflation. To isolate genuine legislative action, we construct `cum_stat_hike`: the cumulative sum of real positive legislative hikes (`d_GasTax_Real >= $0.01/gal` or nominal hikes `>= $0.03/gal`), plus checks excluding the 6 to 10 ad-valorem/indexed states (`CA, FL, GA, NY, PA, WV` and `IN, MD, NC, VA`).
- **Division-Bias Check on Electricity Prices:** Because EIA retail prices (`ESRCD`) equal revenue divided by sales (`R / Q`), measurement error in `Q` can create mechanical negative correlation with `log(Q)` in the same year. We defeat division bias four ways: (i) strict 1-year, 2-year, and 3-year lags (`L1/L2/L3`), (ii) joint lead-lag regressions testing future price `F1`, (iii) zero-shared-year 3-year long differences (`Delta_3 Q_{t}` on `Delta_3 P_{t-3}`), and (iv) instrumenting residential electricity price with industrial electricity price (`log_Price_Elec_Ind_L1`, first-stage `F = 1,026`).
- **Target Estimands:** Within-state (`State + Region x Year`, `State[Year]`) and contiguous border-pair (`State + PairID x Year`, inverse-degree weighted DLR) semi-elasticities and elasticities of per-capita motor gasoline (`log_MotorGas_pc`) and residential electricity (`log_Elec_Res_pc`) with respect to lagged statutory gas taxes, lagged retail prices, and lagged state regulatory mandates.

---

## 3. Core Visual Evidence

![Statutory Gasoline Tax Hikes Cut Fuel Use With Flat Pre-Trends](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig7_gastax_lpdid.png)

![Electricity Prices Cut Residential Demand Far More Than Efficiency Mandates](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig8_elec_prices_vs_mandates.png)

---

## 4. Key Empirical Tables

### 4A. Gasoline Taxes vs. Climate Mandates on `log(MotorGas_pc)` (`1998-2019` Pre-COVID)

| Predictor / Test | Sample & Spec | Point Est | SE | `t` | `p` | Diagnostics / Notes |
| :--- | :--- | :---: | :---: | :---: | :---: | :--- |
| **`GasTax_L1`** (`$/gal`) | Full 50 `Region x Year` | `-0.266` | `0.071` | `-3.74` | `0.0005` | 50/50 LOSO, 4/4 LORO, RI `p = 0.002`, `RV_q = 0.411` |
| **`GasTax_L1`** (`$/gal`) | 107 Border Pairs (`DLR`) | **`-0.307`** | `0.061` | `-5.00` | `< 0.0001` | 48/48 LOSO, 4/4 LORO, RI `p = 0.002`, `RV_q = 0.510` |
| **`cum_stat_hike_L1`** (pure statutory) | 107 Border Pairs (`DLR`) | **`-0.364`** | `0.070` | `-5.24` | `< 0.0001` | 48/48 LOSO, 4/4 LORO, RI `p = 0.002`, `RV_q = 0.526` |
| **`cum_stat_hike_L1`** (pure statutory) | 107 Border Pairs + `State[Year]` | **`-0.293`** | `0.069` | `-4.23` | `0.0001` | Survives state-specific linear trends |
| **Holdout A (35 Unseen-State Pairs)** | `GasTax_L1`, `1998-2019` `DLR` | **`-0.397`** | `0.135` | `-2.95` | `0.0056` | Clean out-of-sample replication |
| **Holdout B (`2017-2019` Pre-COVID)** | `GasTax_L1`, 107 Pairs `DLR` | **`-0.222`** | `0.078` | `-2.84` | `0.0067` | Replicates in later wave without 2020 COVID |
| **Exclude 6 Ad-Valorem States** | `cum_stat_hike_L1`, `DLR` | **`-0.466`** | `0.118` | `-3.95` | `0.0003` | Stronger without indexed states (excl. 10: `-0.618, p = 0.015`) |
| **Pair-Sum (Aggregate Demand)** | `cum_stat_hike_L1`, Pop-weighted | **`-0.259`** | `0.067` | `-3.89` | `0.0004` | **75% of Pair-Diff (`-0.347`) = true demand cut** |
| **Pair-Sum (Aggregate Demand)** | `GasTax_L1`, Pop-weighted | **`-0.224`** | `0.060` | `-3.75` | `0.0006` | **79% of Pair-Diff (`-0.285`) = true demand cut** |
| **`climate_irt_L1`** (mandate index) | Holdout A 35 Pairs (`1998-2019`) | `-0.008` | `0.013` | `-0.59` | `0.557` | Null out of sample; `CA car standards` also null |

### 4B. Residential Electricity Prices vs. Efficiency Mandates on `log(Elec_Res_pc)` (`1998-2019` Pre-COVID)

| Predictor (`+1 SD` Lagged) | 107 Pairs `DLR` (`%` per 1 SD) | 107 Pairs + `State[Year]` (`%` per 1 SD) | `t` (`DLR+Trend`) | `p` (`DLR+Trend`) | Passes `±2%` TOST? |
| :--- | :---: | :---: | :---: | :---: | :---: |
| **`log_Price_Elec_Res_L1`** | **`-5.69%`** (`t = -9.62`) | **`-4.60%`** | **`-10.48`** | **`6.9e-14`** | **NO (huge effect)** |
| **`elec_decoup_L1`** (Decoupling) | `-0.83%` (`p = 0.012`) | `-0.21%` | `-1.33` | `0.191` | **YES (`±1%` TOST)** |
| **`EERS_target_L1`** (EERS) | `-0.75%` (`p = 0.023`) | `-0.03%` | `-0.15` | `0.881` | **YES (`±1%` TOST)** |
| **`w_ee_21_L1`** (Efficiency Index) | `+0.05%` (`p = 0.881`) | `-0.33%` | `-2.41` | `0.020` | **YES (`±1%` TOST)** |
| **`RPS_binding_L1`** (RPS) | `-0.24%` (`p = 0.519`) | `+0.19%` | `+0.89` | `0.377` | **YES (`±1%` TOST)** |
| **`climate_irt_L1`** (Climate IRT) | `-0.28%` (`p = 0.756`) | `+0.73%` | `+1.63` | `0.110` | **YES (`±2%` TOST)** |

---

## 5. Every Hostile Reviewer 2 Stress Test Run (Passes and Failures)

- **Residential Electricity Price (`W1b-1`) — Every Single Attack Defeated:**
  - Holdout A 10 unseen states: `-0.145 (t = -8.47, p < 0.0001)` (`State[Year]`); Holdout A 35 border pairs: `-0.195 (t = -11.6, p < 0.0001)`.
  - Holdout B (`2017-2019` pre-COVID): `-0.123 (p = 0.033)` in 107 border pairs.
  - Division-bias battery (`kill_w1_w1b_division_bias_dynamics_iv.csv`): `L1` (`-0.181, p < 1e-12`), `L2` (`-0.157, p < 1e-8`), and `L3` (`-0.125, p < 1e-6`) all hold; joint future lead **`F1 = -0.001 (p = 0.97)`** is literal zero; non-overlapping 3-year difference (`Delta_3 Q_t` on `Delta_3 P_{t-3}`) is **`-0.167 (t = -10.5, p = 3.5e-14)`**; and cross-sector **Industrial Price IV** gives **`-0.212 (first-stage F = 1,026, p = 0.002)`**.
  - Stability: **50/50 LOSO** (`min |t| = 5.53` RegYr, `7.70` `State[Year]`, `8.68` DLR), **4/4 LORO**, Permutation RI **`p = 0.002`**, and `sensemakr` **`RV_q = 0.563` to `0.730`**, **`RV_qa = 0.426` to `0.652`**.
- **Gasoline Tax (`W1a-1`) — Caveats Logged Transparently:**
  - Cross-border fuel shopping accounts for **21% to 25%** of border-pair differences and is ~3x larger in tiny/border-dense states (`DE, RI, NH, VT, CT, NJ, MD`), which is why reporting both Pair-Diff and Pair-Sum (`-0.224` to `-0.259`) is essential.
  - Downstream `log(NonElec_CO2_pc)` and `log(Diesel_pc)` show weaker/noisier attenuation because gasoline is only part of total non-electric CO2 and commercial diesel carries separate tax schedules.
- **KILLED — Industrial Natural Gas Price Elasticity (`W1b-2`):** Dropped completely from this candidate. In `kill_w1_stress_loso_loro_ri_sensemakr.csv`, `log_Price_Gas_Ind_L1 -> log_Gas_Ind_pc` failed Holdout A, flipped positive in Holdout B, collapsed on LOSO (`19/50` RegYr, `29/48` DLR), failed LORO (`1/4`), failed Permutation RI (`p = 0.104`), went to zero at `L2/L3`, and failed the future lead `F2` placebo. Do NOT resurrect `W1b-2`.
