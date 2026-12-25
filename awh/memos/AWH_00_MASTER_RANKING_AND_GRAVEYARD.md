# AWH (APSR Win Hunt): Complete Three-Wave Master Ranking, Holdout Protocol, and 51-Item Graveyard

## Purpose and Three-Wave Protocol

We hunted across every data source, column, historical era (`1950/1970–2020`), and git archive (`4b87bed`) in this repository to find every APSR-worthy result the original thesis missed. Before running any exploratory model, we locked two orthogonal holdouts ([holdout_split.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/logs/holdout_split.csv), seed `20261225`):

- **Holdout A (10 unseen states, region-stratified):** `AZ, DE, HI, MS, NH, NY, OH, OR, SC, WI` (`35` contiguous border pairs touch Holdout A).
- **Holdout B (4 later waves):** `2017–2020`.
- **Discovery Core:** Strictly `40 states` and `Year <= 2016` (`72` Discovery-only border pairs).

Across three waves, we deployed **14 independent Discovery Hunters** (`hunt1`–`hunt14`) strictly inside Discovery Core, **4 Fresh Red-Team Branches** (`R1`–`R4`) to tighten or kill every single non-Low-fragility survivor, and **13 Isolated Hostile Reviewer 2 Kill-Test Branches** (`C1`–`C5`, `W1`–`W4`, `X1`–`X4`) unlocking Holdout A, Holdout B, Full 50 states, and 107 contiguous state-border pairs.

**Bottom Line:** Out of **62 distinct tested hypotheses**, **51 died cleanly** (Complete Graveyard below), **ZERO** un-red-teamed Medium-fragility claims remain from Waves 1–2, and **10 High-Punch, Low-Fragility APSR-Worthy Champions** (plus 1 Medium-Punch, Low-Fragility utility rent-sharing finding) survived every single Reviewer 2 attack.

---

## Final Ranked Leaderboard: High-Punch, Low-Fragility APSR-Worthy Champions

| Rank | Candidate | Memo | Substantive Punch | Fragility Risk | Core Verified Result |
| :---: | :--- | :--- | :---: | :---: | :--- |
| **1** | **The Partisan Policy Ratchet and Asymmetric Caucus Polarization** (`C4a-i + C4a-ii`, Red-Team R1) | [AWH_01](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_01_PARTISAN_POLICY_RATCHET_AND_POLARIZATION.md) | **High** | **Low** | Dem takeovers expand mandates (`climate_irt +0.287, p = 0.001`; `RPS +3.40 pp`) with zero polarization effect (`+0.003, p = 0.952`); Rep takeovers freeze policy growth (`0.0%` Trump-era RPS repeals) while polarizing legislatures by wiping out moderate Democrats (holds outside the South `Dems -0.124, Pol +0.186, RI p = 0.008`, House & Senate separately, Hawaii-bug fix, 101 border pairs, and discrete election-night jumps). Zero CO2 effect over `0–5` years. |
| **2** | **Prices Beat Mandates Across Sectors and the IRT Negative-Weight Irony** (`W1a-1 + W1a-3 + W1b-1`, Branch W1) | [AWH_04](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_04_PRICES_BEAT_MANDATES_AND_IRT_IRONY.md) | **High** | **Low** | Statutory gasoline tax hikes (`-31%` to `-36%`, Pair-Sum 75%–79% true demand cut, flat `LP-DiD` pre-trends `h=+1 -1.98% t=-6.59`) and residential electricity prices (`-4.6%` to `-7.1%` per 1 SD, `t = -10.5`, clearing all division-bias/IV tests) cut energy use 6x–10x more than mandates (`EERS/Decoupling/RPS/IRT` all bounded inside `±1%–2%`) — yet B&W's IRT assigns gas taxes a **negative weight (`-0.066, z = -2.23`)**. |
| **3** | **The 1973–1990 Infrastructure Capital Lock-In vs. Modern Climate Policy** (`X1a.3a + X1a.2a`, Branch X1) | [AWH_07](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_07_OIL_SHOCK_LOCKIN_AND_CAA_TITLE_IV.md) | **High** | **Low** | Trained on Discovery 40, `1990 Infrastructure` predicts unseen Holdout A `2019/2020` carbon intensity at **`OOS R^2 = +0.719 / +0.720`** while `2019 Climate Policy` gets **`OOS R^2 = -0.142 / -0.065`** (`F = 0.67, p = 0.574`; 107 Pairs `p = 0.962`). Defeats tautology attack: controlling for `CI_70`, the `1970–1990` grid fork (`d_CI_70_90 p = 7.3e-9`) and nuclear buildout (`d_Nuc_70_90 p = 7.8e-6`) replicate in Holdout A, 107 Pairs, 100% LOSO/LORO, RI `p = 0.002`, backed by the instant 1974 oil-shock price jump and 50-year Oil-to-Gas reallocation. |
| **4** | **1990 Clean Air Act Title IV Federal Cap-and-Trade vs. State Climate Federalism** (`X1b.1`, Branch X1) | [AWH_07](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_07_OIL_SHOCK_LOCKIN_AND_CAA_TITLE_IV.md) | **High** | **Low** | Exact 1995 Phase I cliff on coal sulfur intensity defeats PRB rail deregulation (`jump95 = -0.492, p = 1.7e-5`, 42/42 LOSO, 4/4 LORO, RI `p = 0.002`, `RV_q = 62.9%`, Holdout A `p = 0.016`, Far-from-PRB `p = 0.040`, 90 Coal Pairs `p < 0.0001`). Strikes Conservative (`-0.422`) and Liberal (`-0.405`) coal states identically with tight TOST neutrality (`-0.012, p = 0.773`; aggregate `SO2` `-90.3%` vs. `-93.5%`), contrasting starkly with partisan `Elec CO2` divergence under state federalism (`+0.061/dec p = 0.0095`; 107 Pairs `+0.057, p = 0.0072`). |
| **5** | **The 1999 Historical Cultural Realignment of State Climate Mandates** (`C3a` Reframed, Red-Team R2) | [AWH_05](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_05_CULTURAL_REALIGNMENT_1999.md) | **High** | **Low** | Untouched `1975–1998` history proves climate mandates literally flipped from economic sorting (`1990–1998`) to cultural sorting (`1999–2007`), replicating in unseen Holdout A (`p = 0.0001–0.0009`), 107 border pairs (`t = 8.30–8.41`), RI `p = 0.002`, and parametric Rubin X-side noise propagation across every `rho in {0, 0.50, 0.85, 0.95}`. |
| **6** | **Regulated-PUC Industrial Rate Carve-Out Under EERS** (`W2a-1`, Upgraded by Red-Team R4) | [AWH_06](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_06_RATE_SHIFTING_AND_PUC_GOVERNANCE.md) | **High** | **Low** | **100% concentrated in Regulated PUC states (`-16.2%, p < 0.0001`) vs. exact zero in Deregulated states (`+0.6%, p = 0.859`; diff `p = 0.0004`).** Inside 59 Both-Regulated border pairs, BOTH industrial rates (`-19.1%` at `t+5`) AND `Res/Ind` rate ratio (`+10.7%` at `t+5`) have dead-zero pre-trends, crush all 5 Gen-Mix shares x Year + fuels + `State[Year]` (`p < 0.0001`), replicate in Holdout A Regulated pairs (`p = 0.002–0.028`), pass 30/30 LOSO, 4/4 LORO, RI `p = 0.000`, `RV_q = 0.346`, and 7/7 placebos. |
| **7** | **Costless-Transition Tight 107-Border-Pair & 5-Industry EITE TOST Bounds** (`C2c + X2c-3`, Red-Team R1 & Branch X2) | [AWH_02](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_02_TWO_TRANSITIONS_GRID_PARITY_AND_ECONOMIC_NULLS.md) | **High** | **Low** | Non-Bakken 107 border pairs + BEA `SAINC6N` + residential rates (`ESRCD`) reject macro & household-bill losses beyond `±0.46%` to `±2.37%` — and Branch X2 extends tight TOST bounds straight into the **5 most Energy-Intensive Trade-Exposed (EITE) industries** (`RPS`: `±2.09%–2.74%` EITE jobs, `±3.58%–4.10%` EITE GDP; `IRT`: `±3.20%` EITE jobs). |
| **8** | **Wind Was a Physical-Geography Transition With Zero RPS or Policy x Resource Lift** (`C2a-1`, Branch C2 & X4) | [AWH_02](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_02_TWO_TRANSITIONS_GRID_PARITY_AND_ECONOMIC_NULLS.md) | **High** | **Low** | NREL wind potential dominates (`R^2 = 23.3%` full, `31.0%` `2016–2020`, `RV_qa = 41.9%`), zero RPS (`p = 0.685`) or `climate_irt` (`p = 0.297`) lift, zero-RPS states out-built positive-RPS states — and Branch X4 killed `Policy x NREL Elite Wind` (`96.1%` collapse to `p = 0.900`, `0/48` LOSO, RI `p = 0.940` once adding `Year x EliteWind`). |
| **9** | **Nonlinear Floor-Median S-Curve Beats Majority Cartel & Statutory Veto / Voluntary Ceiling** (`X3b-1b + X3a`, Branch X3) | [AWH_08](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_08_LEGISLATIVE_FLOOR_MEDIAN_AND_STATUTORY_VETO.md) | **High** | **Low** *(S-Curve & Escalation)* / **Med** *(SplitLeg Hazard Edge)* | Cubic floor-median S-curve (`Chamb3` / `ns df=5`) crushes `MajorityMedian` in Holdout A across all 5 outcomes (`p = 0.0008–0.015`), Full 49 (`p = 1.4e-6`, 49/49 LOSO, RI `p = 0.002`, 101 Pairs), refuting EIV/SIMEX and RD attacks. Unified Rep & SplitLeg veto `0->2` statutes (`4.42% -> 0.81%`, Holdout B `4.88% -> 0.27%`) and monopolize `1->2` escalations (**12/13 Dem, 0/89 Split, 1/450 Rep via MO ballot Prop C**) while leaving `0->1` voluntary/exec action untouched (voluntary share `24.8% -> 70.3%`, Holdout B `92.3%`; `BP101 p = 0.0004`, RI `p = 0.008`, 6/6 LOPO). |
| **10** | **Seven Methodological Traps in Subnational Climate Panels (incl. 25-LOO IRT Fragility)** (`C1 + W1 + W3 + X4b`) | [AWH_03](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_03_METHODOLOGICAL_AUDIT_AND_PARTIAL_SURVIVORS.md) | **High (Methods)** | **Low** | Exposes B&W `log(x + 1e-9)` sign flips & 61% solar drop bug, TWFE IRT reliability collapse (`93% -> 22%–46%`), **25-LOO single-policy fragility (`X4b`: dropping binding RPS alone cuts `Elec CO2` by 31.6% and kills `p < 0.05` everywhere; 11/25 drops kill state-clustered Rubin's Rules)**, negative gas-tax IRT weight, 2020 COVID trap, Manski reflection trap, Hawaii 25-0 bug, `pace_21 HI = 1976` bug, 1995 `NOx` CEMS break, and thesis errors. |

*Bonus Low-Fragility Supporting Finding (Medium Punch, Low Fragility):* **`X2b-1` (Utility Rate-Hike 95/5 Rent-Sharing & Union Irrelevance, Memo [AWH_06](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_06_RATE_SHIFTING_AND_PUC_GOVERNANCE.md)):** Holding fuel & kWh fixed, real rate-hike utility value-added windfalls (`+$454.9/cap`) go **95.3% to capital vs. 3.9% to workers**, with razor-tight zero jobs pass-through (`TOST ±0.052`) and zero union rent-sharing premium (`p = 0.905`).
*Minor Exploratory Partial Survivor (Medium Punch, Medium Fragility):* **`ProfSciTech` (`NAICS 54`) -> `Pol_MandateCount` (`X2c-2d`):** Survives Full 50 (`+0.875, p = 0.0007`), `State[Year]`, `BP107`, 50/50 LOSO, 4/4 LORO, RI `p = 0.006`, levels, and Lead-1/2, but null in Holdout B (`p = 0.86`, only 17 mandate additions) and null on `climate_irt` (`p = 0.12`).

---

## Complete Graveyard of Tested and Ruled-Out Claims (51 Killed Hypotheses)

### Wave-1 Graveyard (#1–#20)
1. **Original thesis headline (`Polarization/Reps -> CO2`)** — Fails 50-state clustering (`p = 0.195/0.220`), GDP collider removal (`p = 0.204`), `RegYr`, and leads (`01_thesis_baseline_audit.csv`).
2. **Deregulation breaks RPS-to-renewables (`C1a`)** — Reverses sign in Holdout A, `0/50` LOSO, RI `p = 0.206` (`kill_c1_1a_c1a_splits.csv`).
3. **"Importing Cleanliness" & Cap-and-Trade leakage (`C1b-ii`)** — `xDereg` flips positive; `CapTrade` `1/50` LOSO, RI `p = 0.354`; RGGI pre-trends (`kill_c1_2a_c1b_splits.csv`).
4. **Red-state wind triple-diff (`C2a-2`)** — Pure 6-state Great Plains artifact (`p = 0.50–0.54` dropping GP6), fails PPML & perm (`kill_c2_alt_codings_confounders.csv`).
5. **Full-period blue-sun solar gate & `RPS > 15%` (`C2a-3`)** — `0/48` LOSO, dies dropping CA, `RPS > 15%` fails Holdout A (`kill_c2_splits_double_dissociation.csv`).
6. **Polarization amplifies cultural responsiveness (`C3b`)** — Flips positive in Holdout A & B, fails Full 50, leads, RI `p = 0.78–0.99` (`kill_c3_02_splits_c3b.csv`).
7. **Electoral-infrastructure horizon mismatch (`C4b`)** — Reverses sign in Holdout A & B, `0/50` and `1/50` LOSO, zero Wind+Solar lift (`kill_c4_3_horizon_climate_irt.csv`).
8. **Coal-specific ideological conflict (`C5b`)** — Inverts sign in Holdout A, fails Lead-1, dies under `State[Year]` (`kill_c5_c5b_splits.csv`).
9. **Polarized gas-tax erosion (`C5c`)** — 100% Hawaii 2017 bug in Holdout A; exact zero under `State[Year]` and FD (`kill_c5_c5c_splits.csv`).
10. **Causal "tonnage-vs-percentage" paradox (`C1c-i`)** — Mechanical baseline scale violation; erased by `i(Year, Base_ElecCO2)` (`kill_c1_3a_c1c_tonnage.csv`).
11. **Opposite-sign PPML reversal on mandate counts (`C4c`)** — Fails Holdout A & B, `0/50` LOSO (`kill_c4_4_ppml_sign_flip.csv`).
12. **Local pollutants (`SO2`/`NOx`) partisan split (H5)** — CA/VT/ID tiny-denominator artifact (`hunt5_m2_co2_vs_so2_nox.csv`).
13. **Regulated utilities vs. IPPs (`Util_CO2` vs `IPP_CO2`, H5)** — 1998–2002 divestiture accounting artifact (`hunt5_m3_utility_vs_ipp.csv`).
14. **Local fracking driving local grid decarbonization (H3)** — Null on coal/gas/CI; national pipelines arbitrage gas (`hunt3_fossil_coal_results.csv`).
15. **Union density moderating polarization (H3)** — Collapses controlling for `Base_Ideology` & `Union x Year` (`hunt3_labor_mfg_results.csv`).
16. **Asymmetric partisan opinion responsiveness (`z_cult x UnifiedRep`, H2)** — Dies adding year-specific national opinion slopes (`hunt2_deepdive_partisan_asymmetry_stress.csv`).
17. **Chamber gap, split legislatures, intra-party SD on raw IRT/CO2 (H1/H2/H5)** — Uniformly null (`hunt1_policy_grid.csv`).
18. **CA car standards cutting `NonElec_CO2` (H5)** — Dies under `RegYr` & fails Lead-2 (`hunt5_m5_policy_disaggregation.csv`).
19. **`climate_irt` reducing manufacturing share (H6/C2/R1)** — Coastal deindustrialization pre-trend (`lead2 > lag1`); dies under `State[Year]` (`kill_c2_mfg_pretrend_audit.csv`).
20. **2011 REDMAP wave immediate policy rollback (H4)** — Null on rollback (`p = 0.842`) (`hunt4_02_redmap2011_summary.csv`).

### Wave-2 Graveyard (#21–#34)
21. **Industrial polarization scope condition (`C5a`, Red-Team R2)** — `0/36` Holdout A/B, `0/18` `State[Year]`, Lead-2 beats Lag-1 (`redteam_r2_c5a_01_splits_bothonly.csv`).
22. **Industrial natural gas price elasticity (`W1b-2`, Branch W1)** — Fails Holdout A/B, `19/50` LOSO, `1/4` LORO, RI `p = 0.104` (`kill_w1_stress_loso_loro_ri_sensemakr.csv`).
23. **EERS cutting electric CO2 (`W2a-2`, Branch W2)** — Zero in Holdout A (`p = 0.782`, pooling rejected `p = 0.008`), fails leads & raw `Gas_Coal` (`kill_w2a_eers_co2_decomp.csv`).
24. **Public Benefit Funds shifting household rates (`W2b`, Branch W2)** — Flips sign in Holdout A (`5/6` negative, `p = 0.014`), dead zero in Full 50 (`kill_w2b_pbf_killbattery.csv`).
25. **Nationalized ideological peer diffusion (`W3a`, Branch W3)** — Manski reflection artifact beaten by single other-policy placebo `q != p`, dies under `State^Year` (`kill_w3_03_manski_killtest.csv`).
26. **Aligned-border partisan diffusion filtering (`W3b`, Branch W3)** — Flips wrong sign in Holdout A, Holdout B, and Full 48 (`kill_w3_06_w3b_aligned_borders.csv`).
27. **21-item IRT cultural-bias law (`W4a-2`) & partisan symbolic-vs-utility wedge (`W4a-3`, Branch W4)** — Fail out-of-sample & lead checks (`kill_w4_1a_partisan_wedge.csv`).
28. **Mildenberger Public vs. Construction union split (`W4b`, Branch W4)** — Fails Holdout A/B, explodes on Lead-1/2 (`kill_w4_2a_labor_split.csv`).
29. **Senate Dem skewness (`W4c`, Branch W4)** — Flips negative in Holdout A & B; tiny-minority outlier artifact (`kill_w4_3a_dem_skew_splits.csv`).
30. **Heatwave partisan filtering (`CDD_z x Base_Ideology`, H7)** — Warming trend artifact (`p = 0.996` with `State[Year]`) (`hunt7_dd3_weather_torture.csv`).
31. **Deregulated coal-to-gas advantage & direct `ELISB` leakage (H8)** — Nulls (`p = 0.45`, `0.64 / 0.23`) (`hunt8_d2_dereg_coal_to_gas.csv`).
32. **Rooftop solar utility cost-shifting backlash (H8)** — Exact null (`p = 0.99`) (`hunt8_d1_rooftop_vs_utility_solar.csv`).
33. **Ethanol partisan split & pre-2016 merchant nuclear closures (H8)** — Lead-1 beats Lag-1; nuclear null (`hunt8_d3a_biofuels_partisan_by_year.csv`).
34. **BEA green-jobs reallocation & NREL transmission bottleneck (H10)** — Bakken/NV confounds & null (`hunt10_p3_bea_reallocation.csv`).

### Wave-3 Graveyard (#35–#51)
35. **Utility-scale vs. rooftop solar 2017–2020 bifurcation (`C2b`, Red-Team R3)** — Gelman-Stern artifact (`Util - Rooftop` ideology `p = 0.61–0.96`), sun surge was `2012–2016` (`p = 0.00004`) not `2017–2020` (`p = 0.369`), retail price + tax credit kill ideology (`redteam_r3_c2b_02b_panel_paired.csv`).
36. **Symbolic vs. binding cultural divergence (`W4a-1`, Red-Team R3)** — Binary-vs-binary scale artifact (`DD p = 0.958`, `0/50` LOSO), dies dropping CAP, fails Holdout A, long diffs, Lead-1/2, and Rubin X-error (`redteam_r3_w4a_02_paired_diff.csv`).
37. **Unified-legislature x manufacturing industrial rate effect (`W2c`, Red-Team R4)** — `Lead-2` (`t = +4.48`) beats `Lag-1`, collapses 79% dropping `AK/NV`, fails `FlipToDivided` symmetry, moves wholesale `Price_Gas_Elec`, fails RI & Holdout A (`redteam_r4_w2c_joint_leads_lags.csv`).
38. **1973 Oil Shock -> Nuclear buildout, within-Region CI, long-run price, & `EverDereg` (`X1a.2b / X1a.3b`, Branch X1)** — `Nuclear p = 0.648`, `RegYr/BP CI p = 0.54`, long-run price flips negative, `EverDereg` fails HI/H35/LORO (`kill_x1_02_oilshock_eras_1970_2020.csv`).
39. **CAA Title IV Conservative Phase I vs. Liberal Phase II timing split (Branch X1)** — Discovery artifact; Holdout A (`OH, WI`) shows identical 1995 Phase I cliffs in Conservative (`-0.422`) and Liberal (`-0.405`) coal states (`kill_x1_04_caa_yearly_eventstudy.csv`).
40. **`EERS x Electric Decoupling` capital-surplus buffering (`X2a-2`, Branch X2)** — Null across Regulated PUC (`p = 0.645`), `BP59` (`p = 0.130`), and Holdout A (`p = 0.870`) (`kill_x2_02_eers_decoupling_buffer.csv`).
41. **`UnifiedDem -> Util_Labor_Share` (`X2c-1`, Branch X2)** — Fails Holdout A trends (`p = 0.892`), `BP35_HA` (`p = 0.583`), Holdout B (`p = 0.534`), Flip-Out wrong sign, RI `p = 0.092`, and 12-sector specificity (`kill_x2_04_udem_util_ls_splits.csv`).
42. **Extractive & public-sector shocks (`StateLocalGov`, `OilGas_lvl`, `MiningTot_sh`, `MiningSup`, `X2c-2a/b/c`, Branch X2)** — `SLGov` and `OilGas` flip sign in Holdout A (`0–2/50` LOSO); `MiningTot_sh` fails Lead-1/2 (`p = 0.042/0.028`) & Holdout A; `MiningSup` flips positive in `BP35_HA` & dies without ND (`kill_x2_04_extractive_tech_gov_splits.csv`).
43. **House-vs-Senate chamber split (`X3b-4`, Branch X3)** — Reverses sign in BOTH Holdout A (`p = 0.016`) and Holdout B; dead zero in Full 49 (`p = 0.17–0.92`, `0–2%` LOSO) (`kill_x3_2_4_house_vs_senate.csv`).
44. **Policy x NREL Elite Wind interaction (`X4a-2`, Branch X4)** — Pure time-trend artifact: adding `i(Year, z_EliteNear15)` shrinks it **96.1%** (`+3.509 -> +0.136, p = 0.900`, `0/48` LOSO, RI `p = 0.940`, `RV_q = 0`) (`kill_x4_1c_policy_interaction.csv`).
45. **Red-state incentive substitution ceiling (`X4c-2`, Branch X4)** — Flips positive in `BP35_HA` (`+0.118`) and Full-50 tertiles (`+0.044`), null in Full 50 (`p = 0.200`, `0/50` LOSO, RI `p = 0.339`), Lead-1 > Lag-1 (`kill_x4_3b_incentive_wall_models.csv`).
46. **PACE financing -> commercial rooftop solar (`X4d`, Branch X4)** — Wrong-signed in Holdout A (`-0.271`), dead zero/negative in Full 50 (`p = 0.510`), `BP107` (`p = 0.917`), `SunAb`/`LP-DiD` (`p = 0.48`), negative PPML (`-0.872`), plus `HI = 1976` data bug (`kill_x4_4b_pace_splits_forms.csv`).
47. **Cox-McCubbins residual cartel wedge, Aldrich-Rohde CPG & legislative dispersion/skewness (H11)** — Null once floor-median nonlinearity is controlled (`hunt11_08_angleD_multispec_audit.csv`).
48. **Acid Rain backlash (`SO2_CoalBTU_90 -> Mandates`), `1970–89` `econ -> coal`, & Industrial CHP grid bypass (H12)** — Single-outlier `AK` drop kills backlash (`p = 0.668`); `econ -> coal` fails Lead-1; CHP is a clean null across all 72 pairs (`hunt12_angleB2_loso.csv`, `hunt12_angleC_chp_regressions.csv`).
49. **Electric decoupling worker wage premium & utility deregulation on BEA utility rents (H13)** — Great Recession state-wage denominator artifact; deregulation null (`p = 0.11–0.99`) (`hunt13_05_decoupling_audit.csv`).
50. **Gas decoupling -> natural gas use & Net Metering / Solar Tax Credits / Community Solar -> rooftop solar (H14)** — Gas decoupling razor-tight null (`+0.003`); net metering & tax credits null; community solar fails pre-trends (`hunt14_angleA_policy_matches.csv`).
51. **ACEEE scorecard -> energy/CO2 & `w_mgpo_21` -> Elec CO2 (H14)** — ACEEE complete null across all 5 outcomes; `w_mgpo_21` fails Lead-1/2 pre-trends (`hunt14_angleA_policy_matches.csv`).

---

## Reproducibility Map

All scripts run from `/Users/bohrnsen/Documents/GitHub/thesis`:
1. `awh/scripts/00_build_master_panel.R` and `04_build_extended_panel_v2.R` (master panels + 107 border pairs + holdout lock)
2. `awh/scripts/01_raw_data_audit.R` (raw audit and baseline thesis audit)
3. `awh/scripts/hunt1_*.R` through `hunt14_*.R` (strict discovery-only search across Waves 1–3)
4. `awh/scripts/kill_c1_*.R`–`kill_c5_*.R`, `redteam_r1_*.R`–`redteam_r4_*.R`, `kill_w1_*.R`–`kill_w4_*.R`, and `kill_x1_*.R`–`kill_x4_*.R` (all 17 isolated Reviewer 2 kill-test and red-team batteries)
5. `awh/scripts/02_make_publication_figures.R`, `05_make_wave2_figures.R`, and `06_make_wave3_figures.R` (regenerate all 16 standalone PDF and 300-DPI PNG figures under `awh/figures/`)
