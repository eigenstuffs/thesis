# AWH-Theory (APSR Win Hunt): Scoped Institutional Survivors and Empirical Caveats

**Leaderboard Ranks:** #3 through #6 | **Impact Score:** Medium | **Fragility Risk:** Medium to Medium-High

---

## Purpose

Three ambitious Discovery-35 candidate theories (`T2` Broken Green Spiral, `T3` Olsonian Union/Rate-Hike Architecture, and `T4` Universal RGGI Outsourcing and Gas-Tax Causality) failed Hostile Reviewer 2 kill-testing as unified theories and are logged in the Graveyard ([AWH_THEORY_00](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/memos/AWH_THEORY_00_LEADERBOARD_AND_GRAVEYARD.md)).

Four narrower institutional mechanisms inside those branches survived kill-testing with clear, bounded scope conditions. We record them cleanly here with every failure and caveat attached so they can serve as honest supporting mechanisms or future standalone notes without overclaiming.

---

## 1. Statutory RPS Hollowing-Out in Regulated Monopolies (T2 Arm 1A Narrowed — Medium Fragility)

- **Estimand:** Cross-state difference among RPS adopters (`N = 31` states: `20` Discovery, `11` Holdout) in mature statutory hollowing fraction `(x_rps - lbnl_eff_target) / x_rps` between pure restructured REC markets (`pre21_Dereg == 1` & `Gen_IPP_Share > 60%`, `13` states) and vertically integrated regulated states (`18` states).
- **Verified evidence ([kill_t2_arm1a_bivariate.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t2_arm1a_bivariate.csv), [kill_t2_arm1a_loso.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t2_arm1a_loso.csv), [kill_t2_arm1a_sensemakr.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t2_arm1a_sensemakr.csv)):**
  - Auditing all 9 RPS states flagged in [open_judgment_calls.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/bw_audit/logs/open_judgment_calls.csv) (`CA, CO, CT, KS, MA, NM, NY, TX, VA`) shrinks the raw gradient by 40% (`-23.4 pp` -> `-14.3 pp`), yet the institutional effect survives cleanly.
  - **Judgment-call-fixed `hollow_jc_raw_mat ~ pure_rec`:** Discovery 35 `-13.4 pp (p = 0.022)`; Holdout 15 `-16.1 pp (p = 0.080, Spearman rho = -0.635, p = 0.036; Gen_IPP r = -0.624, p = 0.040)`; **Full 50 `-14.3 pp (r = -0.520, p = 0.0027, RI p = 0.0070)`**; controlling for `base_ideo + urban + nuclear`: `-13.4 pp (p = 0.0055)`; dropping capacity-RPS `KS/TX/IA`: `-13.2 pp (p = 0.0099)`; `31/31` LOSO (`max p = 0.0056`); `sensemakr RV_q = 46.0%`, `RV_qa = 19.9%`.
- **Honest scope limits:** (1) Literal exempt load share alone (`1 - lbnl_rps_applicable_share`) has **zero** market-structure gap (`-3.8 pp, p = 0.380`) — regulated states hollow out mainly via tiered muni/co-op targets and efficiency/multiplier carve-outs (`CO, MN, OR, NC, NV`); (2) dropping the Northeast (which holds 8 of 13 pure REC states) weakens `pure_rec` to `-8.8 pp (p = 0.169)`; (3) `exempt_mature` vs. conservative ideology/fossil production fails standalone Holdout 15 (`p = 0.27–0.47`), holding only on Full 50 (`r = +0.44, p = 0.014`; `fossil rho = +0.53, p = 0.0026`).

---

## 2. Binary EERS Residential-to-Industrial Rate Shifting (T3 Arm 1 Narrowed — Medium Fragility)

- **Estimand:** Within-state effect (`abb + year` FE, 1998–2025) of lagged binary binding EERS adoption (`eers_any_lag1`) on log residential-to-industrial electricity price ratio (`ln_res_ind_ratio`).
- **Verified evidence ([kill_t3_arm1_twfe_splits.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t3_arm1_twfe_splits.csv), [kill_t3_arm1_confounders_full50.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t3_arm1_confounders_full50.csv), [kill_t3_arm1_loso50.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t3_arm1_loso50.csv), [kill_t3_arm1_ri1000.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t3_arm1_ri1000.csv)):**
  - **Consistent sign across splits:** Discovery 35 `+0.0564 (p = 0.023)`, Holdout 15 `+0.0466 (p = 0.348; w_ee_21==2 +0.0554, p = 0.215)`, **Full 50 `+0.0577 (SE = 0.0223, p = 0.013)`**, Full 51 `+0.0507 (p = 0.030)`.
  - **Passes key checks:** `50/50` LOSO (`max p = 0.0232`), 1,000-perm RI (`p = 0.010`), `sensemakr` cluster `RV_q = 32.9%` / `RV_qa = 10.6%`, strengthens with natural-gas price and industrial-share controls (`+0.0615, p = 0.0087`), survives all simultaneous `open_judgment_calls` flips (`+0.0526, p = 0.029`), and moves opposite to the natural-gas `Res/Ind` placebo (`-0.110, p = 0.008`). `sunab` ATT is `+0.0570 (p = 0.020, pre_wald_p = 0.131)` and clean `LP-DiD` reaches `+0.063**` at `h = +6`.
- **Honest scope limits (why this is Medium Fragility, not a general law):** (1) Dropping the West collapses `eers_any` to `+0.0268 (p = 0.269)`; (2) `sunab` pre-period mean (`t = -5..-2`) is mildly negative (`-0.025, p = 0.026`) and Lead-2 Granger is borderline (`+0.027, p = 0.065`); (3) Regulated-PUC split loses `p < 0.05` on Full 50 (`+0.0549, p = 0.104`); (4) the broader claims for composite IRT (`Rubin p = 0.149`, Lead-1 fails `p = 0.020`), binary RPS (flips negative `-0.034` in Holdout 15, fails `sunab` pre-trends `p = 0.0018`), and the formal Wald gap vs. GHG Caps (`p = 0.094` binary, `p = 0.169` 1-SD) all failed kill-testing.

---

## 3. Open-Border PJM-RGGI Leakage vs. Enclosed ISO-NE and Non-Outsourcing RPS (T4 Arm 1B Narrowed — Medium-High Fragility)

- **Estimand:** Dynamic `LP-DiD` and state-level Kaya-Trade (`ln_co2_elec_pc = ln_sales_pc + ln_gen_to_sales + ln_co2_per_mwh`) response of production carbon caps inside an open partially-capped wholesale RTO (`PJM-RGGI: DE, MD, NJ, VA`) vs. an enclosed all-capped RTO (`ISO-NE: CT, MA, ME, NH, RI`) and consumption-based RPS mandates.
- **Verified evidence ([kill_t4_forensic_arm1_subpool_lpdid.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t4_forensic_arm1_subpool_lpdid.csv), [kill_t4_arm1_sunab_all_samples.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t4_arm1_sunab_all_samples.csv)):**
  - **Open-border PJM-RGGI (`DE, MD, NJ, VA`) leaks cleanly:** Flat pre-trends (`h = -4, -2`: `ln_gen_to_sales = -0.011, +0.012`; bounded import share `+0.026, 0.000`), followed by immediate drops in `ln_gen_to_sales` (`h = 0: -0.152**`; `h = 2: -0.108**`) and jumps in bounded net imports (`+9.0*** pp`, `+6.8** pp`). Natural-experiment reversals vs. uncapped PJM neighbors (`PA, OH, WV`) snap within one calendar year: **NJ 2020 rejoin** (`Gen/Sales 0.961 -> 0.849`, bounded imports `11.5% -> 20.2%`), **VA 2021 join** (`0.879 -> 0.746 -> 0.677`, imports `18.5% -> 36.9%`), and **VA 2024 exit** (`0.688 -> 0.744`, imports `36.4% -> 31.6%`).
  - **Contrast:** Enclosed ISO-NE (`CT` boomed as a gas exporter `1.02 -> 1.64`; `RI` `0.84 -> 0.95`; ISO-NE bounded imports `-7.5*** pp` early) and NYISO (`NY` zero domestic outsourcing pre-Indian Point `0.024 -> 0.023`) did not leak; consumption-based RPS mandates show exact zero outsourcing (`TWFE +0.003 NS`, `sunab +0.011 NS`) alongside lower carbon intensity (`sunab -0.110**, pre_p = 0.459`).
- **Honest scope limits:** Because only 4 states sit in PJM-RGGI (`DE` in Holdout), this is a small-N wholesale-market boundary mechanism, NOT a universal RGGI law (`Full 49 RGGI TWFE -0.035 NS`, `RI p = 0.548`, `LP-DiD h=6: -0.095 NS`, 107 border-pair exporter test wrong sign).

---

## 4. Exploratory Post-Holdout Refinement: Outright Retail NEM Abolition in Vertically Integrated Monopolies (T2 Arm 2A Refined — Exploratory)

- **Why explicitly labeled exploratory:** The pre-registered Discovery-35 outcome (`left_retail_status` / `net_billing_shifted`, pooling outright abolition with hybrid `mixed_nem_netbilling` tariffs in `NY, NH, OR`) **failed unseen Holdout 15 with the wrong sign (`-0.060, p = 0.858`)** and collapsed on Full 50 (`p = 0.072`).
- **What emerged after unlocking Holdout 15 ([kill_t2_06_arm2a_dgonly_checks.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t2_06_arm2a_dgonly_checks.csv)):** Narrowing strictly to **full retail NEM abolition (`net_billing_dg_tariff` only)** reveals a sharp institutional split — restructured markets adopt hybrid DER tariffs (`NY` VDER, `NH`), while vertically integrated monopolies abolish retail NEM outright:
  - Full 50 (`abb + year` FE, `43` ever-NEM states): Deregulated slope `-0.0029 (p = 0.965)`; **`lag_log_solar_res x regulated = +0.3903 (SE = 0.1034, t = 3.78, p = 0.00050)`**.
  - Holdout 15 (`11` states): `+0.3821 (p = 0.087)`; reclassifying 90%-integrated `MI` as regulated: `+0.4382 (p = 0.0545)`.
  - Full 50 checks: Horse-race (`+red +dec`) `+0.357 (p = 0.0052)`, dropping `HI+CA` `+0.346 (p = 0.0048)`, linear solar `+0.0613 (p = 0.00019)`, `43/43` LOSO (`max p = 0.0041`), `4/4` LORO (`max p = 0.044`), 1,000-perm RI (`p = 0.015`), `sensemakr RV_q = 36.3%`, `RV_qa = 13.0%`.
- **Treatment:** Report strictly as an exploratory post-holdout institutional distinction requiring future prospective validation, never as a pre-registered causal spiral.
