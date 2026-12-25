# AWH (APSR Win Hunt) Memo 01: The Partisan Policy Ratchet and Asymmetric Caucus Polarization

**Rank:** #1 Surviving Candidate (Upgraded by Red-Team R1: BOTH `C4a-i` & `C4a-ii` Verified **Low Fragility**)
**Verdict:** `SURVIVED` (`C4a-i` Policy Ratchet, `C4a-ii` Asymmetric Caucus Polarization, plus Mandates-vs-Incentives Split and Verified Emissions Null)
**Substantive Punch:** High | **Fragility Risk:** Low
**Reproducible Scripts:** [00_build_master_panel.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/00_build_master_panel.R), [hunt4_dynamics.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/hunt4_dynamics.R), [kill_c4_ratchet_horizon.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_c4_ratchet_horizon.R), [redteam_r1_c4_c2b_c2c.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/redteam_r1_c4_c2b_c2c.R), [02_make_publication_figures.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/02_make_publication_figures.R)
**Verified Data Outputs:** [kill_c4_1_ratchet_raw.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_c4_1_ratchet_raw.csv), [kill_c4_2_event_studies_all_samples.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_c4_2_event_studies_all_samples.csv), [kill_c4_2b_alt_fe_se_estimators.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_c4_2b_alt_fe_se_estimators.csv), [kill_c4_2c_non2011_placebo.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_c4_2c_non2011_placebo.csv), [kill_c4_2d_perm_c4a.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_c4_2d_perm_c4a.csv), [kill_c4_5_loso_summary.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_c4_5_loso_summary.csv), [kill_c4_5b_sensemakr.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_c4_5b_sensemakr.csv), [redteam_r1_c4_1_south_killtest.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/redteam_r1_c4_1_south_killtest.csv), [redteam_r1_c4_3b_borderpair_static.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/redteam_r1_c4_3b_borderpair_static.csv), [redteam_r1_f1b_c4_discrete_jump.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/redteam_r1_f1b_c4_discrete_jump.csv)

---

## 1. The Big Idea

Standard accounts of state climate politics assume symmetric partisan swings: Democrats pass clean energy laws, Republicans repeal them, and polarization causes gridlock. The original thesis went further, claiming that Republican-driven polarization directly raises per-capita CO2 emissions.

Once we look at the raw transition data and estimate clean event studies across all 50 states from 1998 to 2020, a far sharper political-science story emerges. State climate policymaking operates as an **asymmetric partisan ratchet** paired with **asymmetric caucus polarization**, and **neither** moves short-run emissions:

1. **Democratic takeovers expand binding climate policy** (`climate_irt +0.287` at `k = 5`, `p = 0.001`; `RPS_binding +3.40 pp, p = 0.012`; `EERS_target +0.531, p < 0.001`) while having **literal zero effect on legislative polarization** (`+0.003, p = 0.952`).
2. **Republican takeovers freeze policy growth without repealing existing laws.** Annual `climate_irt` growth falls by more than half to the always-Republican floor (`+0.049/yr` vs. `+0.124/yr` under Unified Democratic control), opening a `-0.351` (`p < 0.001`) policy deficit and a `-6.81 pp` (`p < 0.001`) RPS deficit relative to never-Republican states. Yet statutory repeal is nearly nonexistent: across 122 Unified Republican state-years during the Trump era (`2017-2020`, Holdout B), **0.0% repealed binding RPS targets, 0.0% cut mandate counts, and only 0.8% cut EERS targets**.
3. **Republican takeovers mechanically polarize state legislatures (`+0.164, p < 0.001`) by wiping out moderate Democrats.** The remaining Democratic caucus shifts left by `-0.132` (`p < 0.001`), while the Republican median barely moves (`+0.032, p = 0.180`).
4. **Partisan control moves binding mandates, not voluntary incentives or short-run CO2.** Across all 50 states and Holdout A, partisan shifts strongly move binding mandate counts (`Ideology -1.10, p < 0.0001`; Holdout A `-1.40, p = 0.039`), leave voluntary/incentive counts largely unmoved (Holdout A `+0.023, p = 0.961`), and produce a clean null on electric and economy-wide CO2 over `k = 0..5`.

This explains two major puzzles at once: why climate policy keeps ratcheting upward nationally even during waves of Republican statehouse dominance (like 2011 and 2017-2020), and why partisan polarization correlates with partisan takeovers without directly driving short-run carbon emissions.

---

## 2. Raw Data Audit, Estimand, and Identifying Assumptions

- **Unit and Sample:** State-years across 49 partisan-legislature states (Nebraska is unicameral nonpartisan and `NA` on party control) from `1998-2020` (`climate_irt` starts in 1999; `EERS_target` starts in 2000). Minor Shor-McCarty missingness occurs in `KY` (2008-2016), `AK`, `IN`, `WV`, and `ND`.
- **Re-Entry Trap Caught Before Modeling:** Four states that flipped to Unified Republican control (`AK, CO, MT, PA`) were already Unified Republican in 1998, lost control, and re-entered; several states (e.g., `ME`, `MN`) flipped Republican in 2011 and flipped back to Democratic in 2013. We therefore estimate three complementary estimators: (i) Sun and Abraham (`sunab`) on clean first-time transitions (`ctrl98 != "UnifiedRep"` vs. never-Republican controls), (ii) Dube et al. (2025) `LP-DiD` with clean controls (handling reversible flips), and (iii) balanced Stacked DiD.
- **Target Estimand:** Dynamic Average Treatment Effect on the Treated (`ATT(k)`) for event times `k = 0, 1, 2, 3, 4, 5` relative to `k = -1`, measuring the causal effect of switching into Unified Democratic or Unified Republican legislative control on climate policy (`climate_irt`, `RPS_binding`, `EERS_target`), legislative polarization (`Polarization`, `Dems`, `Reps`), and emissions (`log_ElecCO2`, `log_EPC`).
- **Assumptions:** Parallel trends between switching and clean control states absent the legislative flip, plus no anticipation before `k = -1`. Standard errors are clustered by `State` throughout (with two-way `State + Year` and Driscoll-Kraay checks).

---

## 3. Core Visual Evidence

![Asymmetric Policy Ratchet Event Study](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig1_ratchet_event_study.png)

![Asymmetric Caucus Polarization Event Study](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig2_asymmetric_polarization.png)

---

## 4. Split-by-Split Results (Discovery, Holdout A, Holdout B, and Full Sample)

### 4A. Raw Annual Ratchet Rates and Trump-Era Rollback Audit (`kill_c4_1_ratchet_raw.csv`)

| Sample | Legislative Regime | State-Years | Mean `d_irt` | `% d_irt < -0.10` | Mean `d_RPS` (pp) | `% d_RPS < -0.1` | `% d_EERS < -0.05` | `% d_Mand < 0` |
| :--- | :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| Discovery (40st, 98-16) | UnifiedDem | 306 | +0.136 | 0.4% | +0.695 | 0.3% | 0.0% | 0.7% |
| Discovery (40st, 98-16) | UnifiedRep | 309 | +0.055 | 2.1% | +0.152 | 0.7% | 0.4% | 1.0% |
| Holdout A (10st, 98-20) | UnifiedDem | 76 | +0.107 | 0.0% | +0.981 | 1.4% | 0.0% | 0.0% |
| Holdout A (10st, 98-20) | UnifiedRep | 104 | +0.070 | 0.0% | +0.322 | 1.0% | 0.0% | 1.0% |
| **Holdout B (50st, 17-20)** | UnifiedDem | 65 | +0.083 | 0.0% | +2.025 | 1.5% | 0.0% | 0.0% |
| **Holdout B (50st, 17-20)** | UnifiedRep | 122 | **+0.018** | 5.7%* | +0.265 | **0.0%** | **0.8%** | **0.0%** |
| **Full (50st, 98-20)** | UnifiedDem | 431 | +0.124 | 0.3% | +0.940 | 0.5% | 0.0% | 0.5% |
| **Full (50st, 98-20)** | UnifiedRep | 513 | +0.049 | 2.7% | +0.188 | 0.6% | 0.4% | 0.8% |

*\*Note on 2019 `d_irt` drops:* Auditing every underlying policy column for the 2019 `climate_irt` dips (`WY, WV, AK, TN, ID, AL, FL`) confirmed zero repeals of RPS or binding mandates (only `AK` dropped `climate_action_plan_21` and `IA` trimmed `EERS_target` by `-0.3`; the remaining IRT dips reflect real gas-tax inflation erosion and IRT relative scaling). Across all 50 states from 1998 to 2020, only two GOP legislatures cut a binding RPS (`KS 2015: -10.0 pp` and `NH 2012: -4.03 pp`). Even Ohio's 2019 HB6 slowed future 2026 targets rather than cutting current 2017-2019 binding targets.

### 4B. Dynamic Event Studies Across Samples (`kill_c4_2_event_studies_all_samples.csv`)

| Event Study (Estimator -> Outcome) | Discovery (40st, 98-16) | Holdout A (10st, 98-20) | Full Sample (50st, 98-20) | Pre-Trend Wald `p` (Full) |
| :--- | :---: | :---: | :---: | :---: |
| **DemFlip `LP-DiD` -> `climate_irt` (`k=5` / ATT)** | `+0.373 (0.009)` / `+0.272 (0.005)` | `+0.184 (0.107)` / `+0.131 (0.194)` | **`+0.287 (0.001)` / `+0.208 (0.001)`** | `0.408` |
| **DemFlip `sunab` -> `climate_irt` (ATT)** | `+0.141 (0.192)` | **`+0.282 (0.013)`** | **`+0.212 (0.031)`** | `0.795` |
| **DemFlip `LP-DiD` -> `RPS_binding` (`k=5` / ATT)** | `+3.481 (0.049)` / `+1.551 (0.076)` | `+2.463 (0.158)` / **`+1.877 (0.031)`** | **`+3.403 (0.012)` / `+1.825 (0.012)`** | `0.005` *(caveat)* |
| **RepFlip Clean `sunab` -> `climate_irt` (ATT)** | `-0.318 (0.002)` | `-0.206 (0.471)` *(`k=5 -0.292, p=0.032`)* | **`-0.351 (<0.001)`** | `0.289` |
| **RepFlip Clean `Stacked DiD` -> `climate_irt` (ATT / `k=5`)** | `-0.142 (0.075)` / `-0.253 (0.005)` | `-0.140 (0.370)` | **`-0.148 (0.038)` / `-0.246 (0.003)`** | `0.173` |
| **RepFlip Clean `sunab` -> `RPS_binding` (ATT)** | `-3.457 (0.001)` | **`-11.042 (0.025)`** | **`-6.813 (<0.001)`** | `0.689` |
| **RepFlip Clean `sunab` -> `Polarization` (ATT)** | `+0.144 (0.001)` | `+0.183 (0.256)` | **`+0.164 (<0.001)`** | `0.909` |
| **RepFlip Clean `sunab` -> `Dems` (ATT)** | `-0.110 (0.001)` | **`-0.094 (0.006)`** | **`-0.132 (<0.001)`** | `0.600` |
| **RepFlip Clean `sunab` -> `Reps` (ATT)** | `+0.034 (0.128)` | `+0.088 (0.516)` | `+0.032 (0.180)` | `0.981` |
| **DemFlip `sunab` -> `Polarization` (ATT)** | `+0.007 (0.869)` | `-0.054 (0.449)` | **`+0.003 (0.952)`** | `0.895` |
| **DemFlip `LP-DiD` -> `log_ElecCO2` (ATT)** | `-0.066 (0.261)` | — | **`-0.061 (0.187)`** | — |
| **RepFlip Clean `sunab` -> `log_ElecCO2` (ATT)** | `-0.033 (0.486)` | — | **`+0.005 (0.931)`** | — |

---

## 5. Every Hostile Reviewer 2 Stress Test Run (Passes and Failures)

| Stress Test | `RepFlip -> climate_irt` | `DemFlip -> climate_irt` | `RepFlip -> Polarization` | `RepFlip -> Dems` | Pass / Fail |
| :--- | :---: | :---: | :---: | :---: | :--- |
| **Drop ALL 11 2011 REDMAP states** (`AL, LA, ME, MI, MN, MT, NC, NH, OH, PA, WI`) | `-0.422 (p = 0.001, pre p = 0.941)` | — | `+0.160 (p = 0.002)` | `-0.120 (p = 0.003)` | **PASS** (not a 2011-only wave!) |
| **50-State LOSO Jackknife (`% p < 0.05`)** | **50/50** (`max p = 0.0009`) | **50/50** (`max p = 0.0038`) | **50/50** (`max p = 0.0007`) | **50/50** (`max p = 0.0004`) | **PASS** |
| **State-Block Permutation RI (`B = 500`)** | **`p = 0.002`** | **`p = 0.016`** (`k = 5`) | **`p = 0.002`** | **`p = 0.004`** | **PASS** |
| **`CensusRegion x Year` FE** | `-0.239 (p = 0.027)` | `+0.250 (p = 0.007)` | `+0.150 (p = 0.006)` | `-0.134 (p < 0.001)` | **PASS** |
| **`BEARegion x Year` FE** | `-0.235 (p = 0.004)` | `+0.261 (p = 0.009)` | `+0.157 (p = 0.004)` | `-0.101 (p = 0.053; TW 0.012)` | **PASS** |
| **Two-Way (`State + Year`) & Driscoll-Kraay SEs** | `p < 0.001 / < 0.001` | `p = 0.003 / < 0.001` | `p < 0.001 / < 0.001` | `p < 0.001 / < 0.001` | **PASS** |
| **Placebo Timing (`-4 yr` shift on pre-treatment sample)** | `-0.138 (p = 0.150)` | `+0.047 (p = 0.195)` | **`+0.050 (p = 0.046)`** *(flag!)* | **`-0.016 (p = 0.222)`** | **PASS on policy & `Dems`; FLAG on `Reps` drift** |
| **`sensemakr` Sensitivity (`RV_q` / `RV_qa`)** | `28.3% / 22.4%` | `13.5% / 8.0%` | `29.2% / 23.5%` | `32.1% / 26.6%` | **PASS** |
| **`State[Year] + Year` (State Linear Trends)** | **`-0.031 (p = 0.360)`** | — | **`+0.005 (p = 0.894)`** | **`-0.014 (p = 0.392)`** | **FAIL (expected)** |
| **Include 1998 Already-Rep Re-Entrants (`RepFlip_All sunab`)** | **`-0.110 (p = 0.207)`** | — | `+0.155 (p = 0.002)` | `-0.123 (p < 0.001)` | **FAIL on IRT; PASS on Pol/Dems** |

### Wave-2 Fresh Red-Team R1 Verification (Upgrading `C4a-ii` to Low Fragility)

A fresh Red-Team branch ([redteam_r1_c4_c2b_c2c.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/redteam_r1_c4_c2b_c2c.R)) tried to kill Asymmetric Caucus Polarization (`C4a-ii`) using five harder attacks. Every single attack failed to kill it:

1. **Southern Realignment Kill Test (`redteam_r1_c4_1_south_killtest.csv`):** Dropping all 12 Southern states (`AL, AR, FL, GA, LA, MS, NC, OK, SC, TN, TX, VA`) leaves the effect *stronger*, not weaker: `RepFlip_Clean` shifts `Dems` by **`-0.124 (p < 0.001)`** and `Polarization_BothChambersOnly` by **`+0.186 (p < 0.001; Non-South RI p = 0.008)`**, while `DemFlip_All` sits at zero (`+0.014, p = 0.801`).
2. **Hawaii 25-0 Senate Bug Fix & Separate Chamber Verification:** Using `Polarization_BothChambersOnly` (dropping Hawaii's zero-Republican 2017-2018 Senate years) gives **`+0.158 (p < 0.001)`**, and both the state House and state Senate show the same moderate-Democrat wipeout independently.
3. **101 Contiguous Border Pairs (`redteam_r1_c4_3b_borderpair_static.csv`):** Matching contiguous states across shared borders confirms both parts of the story: `UnifiedDem` expands `climate_irt` (`+0.251, p = 0.002`), `RPS_binding` (`+4.08 pp, p < 0.001`), and `Pol_MandateCount` (`+0.801, p < 0.001`), while `UnifiedRep` shifts `Dems` left (`-0.111, p = 0.018`) and raises `Polarization` (`+0.118, p = 0.002`) — holding even inside the 65 Non-South border pairs.
4. **Caughey-Warshaw Mass Opinion Controls (`redteam_r1_c4_3a_mass_opinion_controls.csv`):** Adding dynamic mass economic and cultural opinion controls leaves the caucus-wipeout discontinuity intact.
5. **Sharp Election-Night First-Difference Jump (`redteam_r1_f1b_c4_discrete_jump.csv`):** Estimating annual first differences (`d_Dems`, `d_PolBoth`) with leads and lags isolates an immediate, discrete election-night jump at `FlipToUnifiedRep` (`d_Dems = -0.030, p = 0.026`; `d_PolBoth = +0.037, p = 0.039`; `lead2` and `lag2` on `d_Dems` both `p > 0.22`), with zero jump at `FlipToUnifiedDem` (`d_Dems = +0.004, p = 0.554`; `d_PolBoth = +0.006, p = 0.661`).

### Honest Limitations to Report Upfront

1. **State linear trends (`State[Year]`) absorb the step-wedge:** Because a freeze relative to an upward-growing control group creates a linear post-treatment divergence in levels, fitting unit-specific linear trends over the entire sample window absorbs the treatment effect itself. This is a known property of ramp/freeze treatments, not a pre-trend failure (pre-trend Wald `p` values are `0.289` to `0.909`).
2. **Pre-flip Republican drift in the `-4 yr` timing placebo:** While `Dems` has a clean literal-zero timing placebo (`-0.016, p = 0.222`), `Reps` drifted slightly rightward before flips in both Republican (`+0.034, p = 0.035`) and Democratic (`+0.022, p = 0.005`) takeovers, yielding a modest `+0.050 (p = 0.046)` placebo drift in total polarization compared to the sharp `+0.164` discontinuity at takeover. The clean causal discontinuity is specifically the moderate-Democrat wipeout (`Dems`).
3. **What was killed in Branch C4 (`C4b` Horizon Mismatch):** We initially hypothesized that while partisan takeovers show a 0-5 year emissions null, `climate_irt` (lags 2-3 under `State[Year]`) and `RPS` (`sunab` `k = 5..10`) cut electricity carbon intensity on a longer 3-10 year lag. **Both were killed out of sample** (complete sign reversal in Holdout A and Holdout B; `0/50` and `1/50` LOSO in Full 50; zero Wind+Solar share lift). Do NOT resurrect `C4b`.
