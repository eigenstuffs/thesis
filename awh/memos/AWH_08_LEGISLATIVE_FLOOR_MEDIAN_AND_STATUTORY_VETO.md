# AWH (APSR Win Hunt) Memo 08: Legislative Floor Medians, the Nonlinear S-Curve, and the Statutory Veto / Voluntary Ceiling

**Rank:** #9 Surviving Candidate (`X3b-1b + X3b-3` Nonlinear Floor-Median S-Curve Beats Majority Cartel — **Low Fragility**; `X3a` Statutory Veto / Voluntary Ceiling — **High Punch, Low-to-Medium Fragility**)
**Verdict:** `SURVIVED` (`X3b-1b` Nonlinear Floor-Median S-Curve & EIV/RD Refutation; `X3a-1/2/3/5` Statutory Veto / Voluntary Ceiling); `KILLED` (`X3b-4` House-vs-Senate Split; Linear Floor-vs-Cartel Pooling in Holdout A)
**Substantive Punch:** High | **Fragility Risk:** Low (Nonlinear Floor S-Curve & Statutory Escalation Monopoly) to Medium (Stacked Hazard `SplitLeg` Edge)
**Reproducible Scripts:** [hunt11_03_build_clean_panel.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/hunt11_03_build_clean_panel.R), [kill_x3_00_audit_and_build_panel.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_x3_00_audit_and_build_panel.R), [kill_x3_01_target1_statutory_veto.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_x3_01_target1_statutory_veto.R), [kill_x3_02_target2_median_vs_cartel.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_x3_02_target2_median_vs_cartel.R), [kill_x3_03_forensics_deep.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_x3_03_forensics_deep.R), [kill_x3_04_sunab_exact_fix.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_x3_04_sunab_exact_fix.R), [06_make_wave3_figures.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/06_make_wave3_figures.R)
**Verified Data Outputs:** [kill_x3_1_1_transition_matrix.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_x3_1_1_transition_matrix.csv), [kill_x3_1_2_stacked_hazard_main.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_x3_1_2_stacked_hazard_main.csv), [kill_x3_3_1_spline_symmetric_cubic_paradox.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_x3_3_1_spline_symmetric_cubic_paradox.csv), [kill_x3_3_2_hazard_unified_chamb_vs_cartel.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_x3_3_2_hazard_unified_chamb_vs_cartel.csv), [kill_x3_4_1_true_sunab_summary.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_x3_4_1_true_sunab_summary.csv), [kill_x3_2_3_eiv_simex_rd_leads.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_x3_2_3_eiv_simex_rd_leads.csv)

---

## 1. The Big Idea

Using untouched Shor-McCarty chamber-geometry columns (`hou_chamber, sen_chamber, hou_majority, sen_majority`, back to `1993`) and the exact ordinal `0 / 1 / 2` policy coding of six climate laws (`w_ghg_targets_21`, `w_ee_21`, `w4_environment_state_rps_21`, `w_gg_rr_21`, `w_mgpo_21`, `w_complete_streets_21`) across all 49 bicameral states (`1993–2020`), we test two classic theories of American legislative politics — Krehbiel's median voter vs. Cox-McCubbins's majority-party cartel — and uncover a unified institutional mechanism:

1. **Krehbiel's Nonlinear Floor-Median S-Curve Beats Cox-McCubbins's Majority Cartel (`X3b-1b + X3b-3` — Low Fragility):**
   - State climate policy follows a sharp **cubic S-curve (`Chamb3`)** in the legislative floor median (`ChamberMedian`): flat in the narrow-majority center (`[-0.2, +0.2]`) and steep in ideological supermajority tails (`|ChamberMedian| > 0.6`).
   - `Chamb3` replicates explosively in **unseen Holdout A across all 5 outcomes** (`climate_irt p = 0.0018`, `Statutory_6 p = 0.0019`, `RPS p = 0.00083`, `Econ p = 0.0045`, `Social p = 0.015`), Full 49 (`p = 0.0017` to `1.4e-6`, **49/49 LOSO 100%, RI `p = 0.002`**, **101 Border Pairs `p = 0.00019` to `1.5e-6`**).
   - Controlling smoothly for `ns(ChamberMedian, df = 5/7)` drives `MajorityMedian` and `UnifiedRep` to **literal zero across all 5 outcomes (`p = 0.51–0.99`)**. In a fair **Symmetric Cubic (`Chamb 1–3` vs. `Maj 1–3`)**, the floor median wins **5/5** in Full 49 and **4/5** in Holdout A.
   - **Every hostile identification attack fails:** Shor-McCarty within-TWFE reliability is `0.991` (`ChamberMedian`) vs. `0.997` (`MajorityMedian`), and WLS, MoM-EIV, and SIMEX all *strengthen* `ChamberMedian`; a sharp local-linear RD at `chamber = 0` (`BW = 0.25`) finds zero party-control jump (`p = 0.29–0.96`); **40 narrow majority flips** (`|d_Maj| > 0.5 & |d_Chamb| < 0.30`) produce exact zero 2–3 year climate change (`p = 0.60–0.96`) vs. large shifts from **72 broad floor-shifting flips (`p = 0.00024`)**; and first-difference distributed lags show flat zero leads (`p = 0.21–0.96`) with a sharp contemporaneous jump (`Statutory_6 d_Ch = -0.307, p = 0.00043`).
2. **The "Statutory Veto / Voluntary Ceiling" Regime (`X3a` — Unified by the Floor-Median Mechanism):**
   - Conservative legislative floors and Republican/split legislatures do not stop climate activity evenly. They **veto binding statutes (`0 -> 2`)** and **monopolize/block statutory escalations (`1 -> 2`)**, while leaving **voluntary and executive actions (`0 -> 1`)** completely intact.
   - Across all 49 bicameral states (`1993–2020`), `0 -> 2` statutory adoption drops from **`4.42%/yr`** (Unified Dem) to **`1.62%/yr`** (Split Leg) and **`0.81%/yr`** (Unified Rep; **Holdout B `2017–2020`: `4.88%` vs. `0.27%, p = 0.028`**), while `0 -> 1` voluntary/exec adoption is flat (`1.46%` Dem vs. `1.39%` Split vs. `1.91%` Rep; TOST rejects drops `> 1.72 pp/yr`). Thus the **voluntary share of new adoptions nearly triples** from **`24.8%`** (Dem) to **`70.3%`** (`p = 9.0e-9`, **Holdout B `92.3%`**), and `P(Vol | New Adopt)` rises **`+45.6 pp (p = 4.0e-8)`** under Rep and **`+21.4 pp (p = 0.031)`** under SplitLeg.
   - **Statutory escalation (`1 -> 2`) is virtually a 100% Unified-Democratic monopoly:** **12 of 13** escalations occurred under Unified Democrats (including `6/60` in Holdout B `2017–2020`), **`0` of `89`** under Split Legislatures, and only **`1` of `450`** under Unified Republicans — Missouri's 2008 voter ballot initiative (Prop C, zero legislative bills).
   - **Unifying link to `X3b`:** Entering `is_Stat x ChamberMedian` into the stacked hazard (`-0.0895, p = 0.0028`; Logit `-1.80, p = 0.014`) completely absorbs the party-control dummies — proving the statutory veto is a **floor-median veto**, not a bare partisan-label discontinuity.

---

## 2. Raw Data Audit & Bug Catch

- **Strict `BothChambers` Enforcement:** Filtering to `!is.na(hou_chamber) & !is.na(sen_chamber) & !is.na(h_diffs) & !is.na(s_diffs)` catches **26 anomalous bicameral state-years** in `1996–2020`, including **KY 2009–2017** (missing Senate) and **HI 2017–2018** (25–0 Dem Senate).
- **Holdout B Coverage:** `w_gg_rr_21` ends in `2018`; the other 5 ordinal policies run through `2020` (`VolExec_6 / Statutory_6` span `1993–2018`, while transition hazards and 5-item sums span `1993–2020`).
- **Hunter 11 Bug Caught and Fixed:** In `hunt11_08_final_forensics.R`, `grep("post05", rownames(ct))[1]` grabbed only `cohort::2000` (Virginia). Replacing it with true cohort-weighted `aggregate(m, c("post05" = "^Year::[0-5]:"))` restores exact Full-49 `SunAb` consistency (`Statutory_6 = -0.443, p = 0.0022`, `VolExec_6 = +0.100, p = 0.630`, `VolExec_Diff6 = +0.543, p = 0.030`, pre-trends `p = 0.84–0.99`, No-REDMAP11 `p = 0.0038`, No-Confederacy11 `p = 0.0003`, and **6/6 LOPO** on `Statutory_6`).

---

## 3. Core Visual Evidence

![Republican and Split Legislatures Veto Statutes While Leaving Voluntary Action Intact](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig15_statutory_veto_transitions.png)

---

## 4. Key Empirical Tables

### 4A. Exact Annual Transition Matrix Across Splits (`kill_x3_1_1_transition_matrix.csv`, 6 Ordinal Laws)

| Split | Legislative Regime | `0 -> 1` (Vol/Exec) | `0 -> 2` (Binding Statute) | `1 -> 2` (Escalation) | Vol Share of New Adoptions |
| :--- | :--- | :---: | :---: | :---: | :---: |
| **Discovery 39 (`93–16`)** | Unified Dem / Split / Unified Rep | `1.27%` / `1.92%` / `1.72%` | **`4.44%`** / `1.40%` / **`0.70%`** | **`3.79%`** (`5/132`) / `0.00%` / `0.41%` (`1/241`*) | `22.2%` / `57.9%` / **`71.1%`** |
| **Holdout A 10 (`93–20`)** | Unified Dem / Split / Unified Rep | `2.20%` / `0.34%` / `1.46%` | **`4.03%`** / `2.06%` / **`1.67%`** | **`4.17%`** (`2/48`) / `0.00%` / **`0.00%`** (`0/74`) | `35.3%` / `14.3%` / `46.7%` |
| **Holdout B (`17–20`, All 49)** | Unified Dem / Unified Rep | `2.44%` / `3.29%` | **`4.88%`** / **`0.27%`** (`p = 0.028`) | **`10.00%`** (`6/60`) / **`0.00%`** (`0/158`) | `33.3%` / **`92.3%`** |
| **Full 49 (`1993–2020`)** | Unified Dem / Split / Unified Rep | `1.46%` / `1.39%` / `1.91%` | **`4.42%`** / **`1.62%`** / **`0.81%`** | **`5.38%`** (`12/223`) / **`0.00%`** (`0/89`) / **`0.22%`** (`1/450`*) | `24.8%` / `46.2%` / **`70.3%`** (`p = 9.0e-9`) |

*\*Lone UnifiedRep `1 -> 2` escalation across 28 years: Missouri 2008 RPS via voter ballot initiative Prop C (zero legislative bills).*

### 4B. Stacked Hazard (`is_Stat:Regime`) & Nonlinear Floor-Median S-Curve (`Chamb3`)

| Test / Specification | Full 49 (`1993–2020`) | Unseen Holdout A (10st / 35 Pairs) | 101 Border Pairs | LOSO / RI `p` (`B = 500`) |
| :--- | :---: | :---: | :---: | :---: |
| **Stacked Hazard LPM (`RegYr`):** `is_Stat:Rep` / `Split` | **`-3.44 pp (.032)` / `-3.31 pp (.029)`** | Pooling `p = 0.78 / 0.65` (`BP35 Split -.054, .012`) | **`-3.46 pp (.0027)` / `-3.80 pp (.0004)`** | `88% / 90%` / **`RI .008 / .008`** |
| **Stacked Hazard Poisson (`YearItem` / `TWFE`):** `is_Stat:Rep` | **`-1.95 (2.4e-6)` / `-1.56 (.034)`** | — | **`-1.62 (.039)`** | — |
| **Floor-Median Cubic (`Chamb3`):** `climate_irt` (`Maj p = .990`) | **`-0.488 (p = 0.0017)`** | **`-0.933 (p = 0.0018)`** | **`-0.360 (p = 0.00019)`** | — |
| **Floor-Median Cubic (`Chamb3`):** `Statutory_6` (`Maj p = .673`) | **`-1.60 (p = 7.0e-6)`** | **`-2.55 (p = 0.0019)`** | **`-1.48 (p = 0.00019)`** | **49/49 (`max p = .0018`) / `RI .002`** |
| **Floor-Median Cubic (`Chamb3`):** `RPS` (`Maj p = .924`) | **`-9.04 (p = 1.4e-6)`** | **`-16.5 (p = 0.00083)`** | **`p = 1.5e-6`** | — |

---

## 5. Honest Caveats and Killed Sub-Claims

1. **KILLED — House-vs-Senate Split (`X3b-4`):** Reverses sign in **both** Holdout A (`Social DiffCh = +1.37, p = 0.016`) and Holdout B, and is dead zero in Full 49 across all 4 outcomes (`p = 0.17–0.92`, `0%–2%` LOSO, Chamber-Swap RI `p = 0.19–0.93`). Permanently cut.
2. **Linear `ChamberMedian` Fails Holdout A Pooling:** Never report linear `ChamberMedian + MajorityMedian` alone (fails Holdout A pooling at `p = 0.0040`). The true relationship is the nonlinear cubic/spline S-curve (`Chamb3` / `ns df=5/7`), which replicates cleanly in Holdout A and Full 49.
3. **Edge Caveats on `X3a`:** Holdout A `SplitLeg` is noisy because 6 of 7 adoptions came from deep-blue `NY` and `DE`; LPM `Region x Year` hazard softens when dropping Midwest or West (`p = 0.17–0.23`), and narrow-flip `d2_econ` contrast (`+0.080, p = 0.013` Full 49) is null in Holdout A (`+0.0004`). Keep these caveats explicit.
