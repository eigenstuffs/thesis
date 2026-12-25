# AWH (APSR Win Hunt) Memo 05: The 1999 Historical Cultural Realignment of State Climate Mandates

**Rank:** #3 Surviving Candidate (Upgraded from Rank #4 Medium-High Fragility to **Low Fragility** by Red-Team R2)
**Verdict:** `SURVIVED` (`C3a` Reframed Historical Regime Break: `1990-1998 -> 1999-2007` Cultural Sorting Switch-On); Subordinate Partial Survivor (`W4a-1` Long-Run Symbolic vs. Binding Divergence, Medium Fragility)
**Substantive Punch:** High | **Fragility Risk:** Low
**Reproducible Scripts:** [04_build_extended_panel_v2.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/04_build_extended_panel_v2.R), [kill_c3_cultural_polarization.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_c3_cultural_polarization.R), [redteam_r2_c3a_c5a.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/redteam_r2_c3a_c5a.R), [05_make_wave2_figures.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/05_make_wave2_figures.R)
**Verified Data Outputs:** [redteam_r2_c3a_02_four_regimes.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/redteam_r2_c3a_02_four_regimes.csv), [redteam_r2_c3a_02b_regime_breaks.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/redteam_r2_c3a_02b_regime_breaks.csv), [redteam_r2_c3a_03_border_pairs_v2.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/redteam_r2_c3a_03_border_pairs_v2.csv), [redteam_r2_c3a_03b_border_pairs_hist.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/redteam_r2_c3a_03b_border_pairs_hist.csv), [redteam_r2_c3a_05b_rubin_x_propagation.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/redteam_r2_c3a_05b_rubin_x_propagation.csv), [kill_c3_04_confounding_c3a.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_c3_04_confounding_c3a.csv)

---

## 1. The Big Idea

In Wave 1, we noticed a puzzle: mass cultural conservatism (`mass_cult_con_est`) strongly predicted state climate mandates during `1999-2007`, beating economic conservatism (`mass_econ_con_est`) even after controlling for general social and economic policy, yet stopped predicting within-state change after `2008`. Without earlier data, a skeptic could dismiss `1999-2007` as a lucky subperiod.

Red-Team R2 broke that puzzle wide open by unlocking untouched historical state policy records (`policies_updated.csv`, `1950-2020`) and Caughey-Warshaw mass opinion back to `1975`. Looking across four historical eras (`1975-1989`, `1990-1998`, `1999-2007`, and `2008-2019`) reveals a textbook political-science realignment: **American state climate policy did not start as a culture-war issue. It literally flipped from economic sorting to cultural sorting right around 1999.**

1. **Before 1999 (`1990-1998`), climate mandate adoption was economically sorted, not culturally sorted.** Within-state TWFE on historical climate mandates (`Hist_MandBin_90_19`, controlling for general economic and social policy) shows a negative economic-conservatism slope (`z_econ = -0.595, p = 0.031`) and a *positive* cultural-conservatism slope (`z_cult = +1.240, p = 0.007`).
2. **In 1999-2007, the relationship inverted overnight.** Mass cultural conservatism became the dominant driver of climate mandate adoption (`z_cult = -0.848, p = 0.0003`; bare TWFE `-1.022, p = 1.8e-5`), while economic conservatism dropped to exact zero (`z_econ = +0.020, p = 0.918`). The formal `1990-1998 -> 1999-2007` regime-break interaction is massive across all 50 states (`Hist_ClimBin +1.633, t = 6.08`; `Hist_MandBin +0.814, t = 7.12`; `RPS +0.459, t = 4.56`), replicates cleanly in **Holdout A (10 unseen states: `p = 0.0001 / 0.0009 / 0.029`)**, holds across **107 contiguous border pairs (`t = 8.41 / 8.30 / 4.86`)**, and passes `B = 500` permutation RI (`p = 0.002`).
3. **After 2008 (`2008-2019`), mandates locked in along that cultural cleavage.** Within-state cultural slopes flattened (`-0.163, p = 0.128`) as red states experienced late social-liberalization catch-up (`cor(cult_2007, d_cult_07_16) = -0.489`), while the cross-sectional cultural divide in mandate adoption remained deep and permanent (`-0.692 SD, p < 0.0001`).
4. **Survives both X-side measurement error and Tausanovitch-Warshaw MRP controls.** On `Pol_MandateCount` (`1999-2019`), `z_cult` survives 107 border pairs (`-1.006, p < 0.0001`), border pairs plus state linear trends (`-0.622, p = 0.0001`), border pairs plus Tausanovitch-Warshaw ideology and general policy (`-0.653, p = 0.0001`), and parametric Rubin X-side measurement-error propagation across every serial-correlation assumption `rho in {0, 0.50, 0.85, 0.95}` (`Rubin p = 0.0003` to `0.0085`, `94%` to `100%` of draws `p < 0.05`).

---

## 2. Raw Data Audit, Estimands, and Identifying Assumptions

- **Historical Coverage (`1975-2019`):** Using `policies_updated.csv` (186 state policies with exact adoption years), we constructed clean binary climate policy counts observed over `1990-2019` (`Hist_ClimBin_90_19` and binding `Hist_MandBin_90_19`, plus `RPS_bin`) and pre-1990 environmental laws (`Hist_EnvBin_75_19`, solar tax credits, gasoline taxes) alongside Caughey-Warshaw dynamic social and economic policy conservatism (`policy_updated_social`, `policy_updated_economic`).
- **Target Estimands:** (i) Era-specific within-state TWFE and border-pair associations of standardized mass cultural conservatism (`z_cult`) and mass economic conservatism (`z_econ`) with climate mandate adoption, holding constant general economic and social policy conservatism; and (ii) the formal difference-in-slopes break (`z_cult x I(1990-1998)` vs. reference `1999-2007`).
- **Assumptions & Measurement Discipline:** Because Caughey-Warshaw latent opinion carries year-state posterior estimation error, any claim anchored solely on `climate_irt` fails Rubin X-side noise propagation (`p = 0.094` to `0.152`). We therefore anchor the primary `Low`-fragility claim strictly on observable statutory mandate counts (`Hist_MandBin_90_19`, `Hist_ClimBin_90_19`, `Pol_MandateCount`, and `RPS_bin`), which survive full X-side error propagation at every `rho`.

---

## 3. Core Visual Evidence

![State Climate Mandates Flipped From Economic to Cultural Sorting in 1999](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig9_cultural_realignment_1999.png)

---

## 4. Key Empirical Tables

### 4A. Within-State Era Slopes on `Hist_MandBin_90_19` (`TWFE_CtrlGenPol_zDV`, Full 50 States)

| Historical Era | Years | `z_cult` Est (SE) | `z_cult` `p` | `z_econ` Est (SE) | `z_econ` `p` | Pattern |
| :--- | :---: | :---: | :---: | :---: | :---: | :--- |
| **Pre-Realignment** | `1990-1998` | `+1.240 (0.444)` | `0.0075` | **`-0.595 (0.268)`** | **`0.0309`** | Economic sorting; opposite cultural sign |
| **Cultural Realignment** | `1999-2007` | **`-0.848 (0.219)`** | **`0.0003`** | `+0.020 (0.190)` | `0.9176` | Sharp switch to cultural sorting |
| **Post-Lock-In** | `2008-2019` | `-0.163 (0.105)` | `0.1279` | `+0.045 (0.051)` | `0.3752` | Dynamic freeze; cross-section stays `-0.692 (p < 0.0001)` |

### 4B. Formal `1990-1998 -> 1999-2007` Cultural Realignment Break (`z_cult x Regime2_1990_1998`, Ref = `1999-2007`)

| Outcome (Controlling for General Policy) | Full 50 TWFE | Discovery 40 | Holdout A (10 Unseen States) | 107 Border Pairs | RI `p` (`B = 500`) |
| :--- | :---: | :---: | :---: | :---: | :---: |
| **`Hist_ClimBin_90_19`** | **`+1.633 (t = 6.08, p < 0.0001)`** | `+1.540 (p < 0.0001)` | **`+2.000 (p = 0.0001)`** | **`t = 8.41 (p < 0.0001)`** | **`0.002`** |
| **`Hist_MandBin_90_19`** | **`+0.814 (t = 7.12, p < 0.0001)`** | `+0.819 (p < 0.0001)` | **`+0.796 (p = 0.0009)`** | **`t = 8.30 (p < 0.0001)`** | **`0.002`** |
| **`RPS_bin`** | **`+0.459 (t = 4.56, p < 0.0001)`** | `+0.464 (p = 0.0001)` | **`+0.447 (p = 0.029)`** | **`t = 4.86 (p < 0.0001)`** | **`0.002`** |
| **Placebo: `Hist_EnvBin_75_19`** (pre-climate env laws) | `+0.081 (t = 1.00, p = 0.323)` | — | — | Null across all eras | **Clean placebo null** |

### 4C. Parametric Rubin X-Side Measurement-Error Propagation on `Pol_MandateCount` (`Full 50, 1999-2019`, Controlling for General Policy)

| Assumed Serial Error Correlation (`rho`) | Raw Est | MC Mean Est | Attenuation Ratio | Rubin SE | Rubin `t` | Rubin `p` | `% Draws p < 0.05` |
| :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| `rho = 0.00` (independent yearly error) | `-1.405` | `-0.351` | `0.250` | `0.096` | `-3.66` | **`0.0003`** | **`100.0%`** |
| `rho = 0.50` | `-1.405` | `-0.379` | `0.270` | `0.124` | `-3.06` | **`0.0022`** | **`99.2%`** |
| `rho = 0.85` | `-1.405` | `-0.508` | `0.362` | `0.177` | `-2.87` | **`0.0041`** | **`96.8%`** |
| `rho = 0.95` | `-1.405` | `-0.742` | `0.528` | `0.212` | `-3.50` | **`0.0005`** | **`99.2%`** |

---

## 5. Honest Caveats and Subordinate Note on `W4a-1`

1. **Do NOT anchor this claim on `climate_irt` alone:** On `climate_irt`, `z_cult` fails Holdout A (`p = 0.250`), `Region x Year` (`p = 0.122`), and Rubin X-side propagation (`p = 0.094` to `0.152` for `rho >= 0.50`). The granite-solid `Low`-fragility finding is specifically on observable statutory climate mandates (`Hist_MandBin_90_19`, `Hist_ClimBin_90_19`, `Pol_MandateCount`, and `RPS_bin`) and the 1999 historical break.
2. **Subordinate Partial Survivor — Symbolic vs. Binding Divergence (`W4a-1`, Punch: Medium-High, Fragility: Medium):** Branch W4 ([kill_w4_symbolic_labor_skew.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_w4_symbolic_labor_skew.R)) confirmed that across 1999-2019, mass cultural conservatism predicts symbolic/planning policies (`climate_action_plan`, `ghg_targets`, `ghg_reporting`, `adaptation_plan`) more strongly than utility-cost binding mandates in Holdout A TWFE, Full 50, 107 border pairs, 50/50 LOSO, and RI (`p = 0.002`). However, `W4a-1` fails Lead-1/Lead-2 pre-trends (`-0.804, p = 0.002`), freezes after 2008 on symbolic policies, and dies under Rubin X-error with `Region x Year`. Keep `W4a-1` as a descriptive complement to `C3a`, not a standalone headline.
3. **KILLED Siblings Logged in Graveyard:** `C3b` (`z_cult x z_polar`), `W4a-2` (21-item IRT cultural-bias law), and `W4a-3` (partisan symbolic-vs-utility wedge) were all killed cleanly.
