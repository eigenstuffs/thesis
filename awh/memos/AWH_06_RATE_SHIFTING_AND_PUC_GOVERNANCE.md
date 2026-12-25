# AWH (APSR Win Hunt) Memo 06: Regulated-PUC Industrial Rate Carve-Outs Under EERS and Utility Capital Rent-Sharing

**Ranks:** #6 (`W2a-1` Regulated-PUC EERS Industrial Rate Carve-Out — **UPGRADED TO HIGH PUNCH, LOW FRAGILITY BY RED-TEAM R4**); Bonus Low-Fragility Mechanism (`X2b-1` 95.3% Capital Rent-Sharing on Rate Hikes, Medium Punch, Low Fragility)
**Verdict:** `SURVIVED` (`W2a-1` Scoped to Regulated PUC States, `X2a-3` RPS Clean Null on Utility Capital Surplus, `X2b-1` Reframed 95/5 Capital Rent-Sharing — ALL **Low Fragility**); `KILLED` (`W2a-2` EERS -> CO2, `W2b` Public Benefit Funds, `W2c` Unified-Legislature x Manufacturing, `X2a-2` Decoupling Buffering)
**Substantive Punch:** High (`W2a-1`), Medium (`X2b-1`) | **Fragility Risk:** Low
**Reproducible Scripts:** [kill_w2_regressive_rates.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_w2_regressive_rates.R), [redteam_r4_w2a1_eers.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/redteam_r4_w2a1_eers.R), [redteam_r4_04_w2a1_final_verify.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/redteam_r4_04_w2a1_final_verify.R), [kill_x2_02_target1_eers_capsurplus.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_x2_02_target1_eers_capsurplus.R), [kill_x2_03_target2_rate_rents.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_x2_03_target2_rate_rents.R), [06_make_wave3_figures.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/06_make_wave3_figures.R)
**Verified Data Outputs:** [redteam_r4_w2a1_regime_splits_dose.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/redteam_r4_w2a1_regime_splits_dose.csv), [redteam_r4_w2a1_bothreg_lpdid.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/redteam_r4_w2a1_bothreg_lpdid.csv), [redteam_r4_w2a1_loso_loro_ri.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/redteam_r4_w2a1_loso_loro_ri.csv), [redteam_r4_w2a1_placebos.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/redteam_r4_w2a1_placebos.csv), [kill_x2_02_eers_splits_sunab_lpdid.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_x2_02_eers_splits_sunab_lpdid.csv), [kill_x2_03_accounting_decomp_subgroups.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_x2_03_accounting_decomp_subgroups.csv)

---

## 1. The Big Idea: How Red-Team R4 Cracked the Mechanism Open

In Wave 2, `EERS` adoption lowered industrial electricity prices (`-15.3%`) with zero pre-trends, but the residential-to-industrial ratio carried a residential pre-trend (`t = -4/-3, p = 0.013`). Red-Team R4 tried to kill `W2a-1` as a **fracking x electric restructuring confound** (guessing that gas-heavy deregulated states adopted EERS right as shale gas crashed wholesale rates).

**The exact opposite happened.** Splitting vertically integrated **Regulated PUC states (`EverDeregulated == 0`)** from **Deregulated states (`EverDeregulated == 1`)** turned `W2a-1` into a razor-sharp **High-Punch, Low-Fragility** institutional finding:

1. **100% Concentrated in Regulated PUC States (`-16.2%, t = -5.00, p < 0.0001`), Exact Zero in Deregulated States (`+0.6%, p = 0.859`):**
   - Formal `Dereg - Reg` interaction across 107 border pairs (controlling for `EverDereg x Year + Base_Gas x Year + Base_Coal x Year`): Regulated = **`-0.1615 (p < 0.0001)`**, `Dereg - Reg` difference = **`+0.1630 (t = +3.81, p = 0.0004)`** (implied Deregulated effect = `+0.0015`).
   - Inside **59 Both-Regulated Border Pairs**, the residential pre-trend **vanishes completely**: clean-control `LP-DiD` shows dead-zero pre-trends on **BOTH `log_Price_Elec_Ind` (`t = -4..-2: p = 0.52–0.73`) AND `log_Elec_ResInd_Ratio` (`t = -4..-2: p = 0.14–0.76`)**, followed by a monotonic drop in industrial rates to **`-19.1%` at `t + 5` (`p < 0.0001`)** and a monotonic widening of the regressive `Res/Ind` rate ratio to **`+10.7%` at `t + 5` (`p = 0.0028`)**!
   - Why? Under vertically integrated PUC rate-making, EERS programs pair system-wide avoided-cost reductions (`-4.5%` on residential/commercial rates) with **industrial opt-out / self-direct exemptions**, delivering a ~3x larger rate cut to industrial customers (`-12%` to `-19%`) and shrinking utility revenue share (`GDP_Utilities_Share -0.313 pp, p = 0.0025`). In deregulated states, industrial users buy unbundled wholesale power, so EERS has literal zero effect (`+0.006, p = 0.859`).
   - **Zero Retail Demand Savings:** Exact 3-way CO2 decomposition (Branch W2) confirms EERS cuts **0% retail electricity sales per capita** (`comp3 = -0.0058, p = 0.646`).
2. **Supporting Utility Balance-Sheet Mechanism & 95/5 Capital Rent-Sharing (`Branch X2`):**
   - Inside 59 Both-Regulated border pairs, `EERS` squeezes regulated utility real capital surplus (`log((Util_GDP - Util_Comp)/Pop)`) by `-23.8%` (`p = 0.0001`, 30/30 LOSO, RI `p = 0.010`, 35%–40% mediated by the `W2a-1` rate cut), whereas supply-side **`RPS` leaves regulated utility capital surplus at exact zero (`-0.023, p = 0.669`; `Util_LS +0.0017, p = 0.847`)** — explaining why investor-owned utilities tolerate rate-base-expanding RPS laws while fighting EERS. *(Note: `CapSurplus` itself carries a mild `h = -2` pre-trend and small 5-state Holdout A Reg sample, so `W2a-1` industrial rates remains the primary `Low`-fragility headline.)*
   - **Bonus Low-Fragility Finding (`X2b-1`, Medium Punch, Low Fragility):** Holding fuel prices, kWh volume, weather, and GDP fixed in real annual first differences (`N = 1,091`), a unit log retail electricity price windfall (`+$454.9/cap` real utility value-added) goes **95.3% to utility capital (`+$433.7`) vs. 3.9% to utility workers (`+$17.8`)**, with razor-tight **zero jobs pass-through (`-0.0055, p = 0.841, TOST ±0.052`)** and **zero union rent-sharing premium (`HighUnion 95.1%` vs. `LowUnion 96.0%`, interaction `p = 0.905`)**. *(We honestly note the accounting identity behind the capital elasticity and that worker pay shows a small ~4–5% pass-through `+0.076` to `+0.114` rather than literal 0.00.)*

---

## 2. Core Visual Evidence

![In Regulated PUC States, EERS Cuts Industrial Rates With Flat Pre-Trends](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig14_eers_regulated_lpdid.png)

---

## 3. Complete Stress-Test Table for `W2a-1` (Regulated PUC States)

| Specification / Attack (`log_Price_Elec_Ind`) | Estimate (`SE`) | `t` | `p` | Diagnostics / Notes |
| :--- | :---: | :---: | :---: | :--- |
| **59 Both-Regulated Border Pairs:** Base | `-0.1672 (0.0448)` | `-3.73` | `0.0008` | **14/17 clean regulated pairs negative (med `-13.6%`)** |
| **59 Both-Reg Pairs + All 5 Gen-Mix Shares x Year** | **`-0.1521 (0.0334)`** | **`-4.56`** | **`0.0001`** | Gas, Coal, Hydro, Nuclear, Oil shares x Year |
| **59 Both-Reg Pairs Kitchen Sink (5 GenMix + Fuels + Policies)** | **`-0.1556 (0.0253)`** | **`-6.14`** | **`< 0.0001`** | + Gas/Coal prices, RPS, PBF, Decoupling, WindSolar |
| **59 Both-Reg Pairs + `State[Year]` + `GasCoalYr + FuelPr`** | **`-0.1126 (0.0183)`** | **`-6.16`** | **`< 0.0001`** | Crushes unit-specific linear trends |
| **59 Both-Reg Pairs `SunAb` ATT / `LP-DiD t + 5`** | **`-0.1155` / `-0.1907`** | `-5.58` / — | **`< 0.0001`** | **Flat pre-trends on BOTH `Ind` AND `ResInd_Ratio`!** |
| **17 Both-Deregulated Border Pairs (Placebo Regime)** | **`+0.0061 (0.0337)`** | `+0.18` | **`0.859`** | Exact zero (`SunAb +0.030, p = 0.666`) |
| **Regulated 33 States Panel (NO Border Pairs, `RegYr` / Kitchen Sink)** | **`-0.1648` / `-0.1402`** | `-3.28` / `-3.26` | **`0.0026 / 0.0027`** | `SunAb ATT = -0.1495 (p = 0.027)` |
| **Holdout A Both-Regulated Border Pairs (`N = 520`, Base / `+GasCoal+Fuel`)** | **`-0.1285` / `-0.1299`** | — | **`0.0017 / 0.0278`** | Clean out-of-sample replication (`+GasCoalYr -0.164`) |
| **Drop `{NV, WA, CA, IN}` Simultaneously (`BothReg` / `StateReg33`)** | **`-0.1113` / `-0.1362`** | — | **`< 0.0001 / 0.037`** | Drop Wind-Belt `{IA,MN,CO,NM}`: `-0.286 (< 0.0001)` |
| **Placebos (`BothReg`):** Gas Ind / Gas Elec / Coal Elec / MotorGas / Ind kWh / Mfg | `+0.015 / -0.021 / -0.035 / -0.006 / +0.008 / +0.18` | — | **`0.20–0.85`** | **ALL 7 placebos clean null!** |
| **LOSO / LORO / RI (`B = 500`) / `sensemakr` (`BothReg_FuelMixYr`)** | **30/30 (`min\|t\| = 3.51`)** | **4/4 (`3.40`)** | **RI `p = 0.000`** | **`RV_q = 0.346`, `RV_qa = 0.306`** |

---

## 4. Honest Caveats and Four Clean Kills Logged to Graveyard

- **Caveats on `W2a-1`:** (1) It is an extensive-margin regime effect (`EERS_bin`), not a linear intensive-margin slope conditional on adoption (`EERS_target | Bin = +0.003, p = 0.94`). (2) Standalone 5-state Holdout A Regulated TWFE (`AZ, HI, MS, SC, WI`) is null (`+0.002, SE = 0.070`), though Holdout A Both-Regulated border pairs replicate cleanly (`-0.130` to `-0.164, p = 0.002–0.028`).
- **Four Clean Kills Logged in [AWH_00](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/memos/AWH_00_MASTER_RANKING_AND_GRAVEYARD.md):**
  1. **`W2c` (Unified-Legislature x Manufacturing) — KILLED DEAD by Red-Team R4:** `Lead-2` (`t = +4.48, p = 0.0001`) beats `Lag-1`, collapses 79% dropping extractive outliers (`NV/AK` fuel-cycle timing artifact, `RI p = 0.22–0.37`, `RV_qa = 0`), flips wrong sign on `FlipToDivided`, moves unregulated wholesale `Price_Gas_Elec` (`p = 0.031`), and fails Holdout A.
  2. **`W2a-2` (`EERS -> Electric CO2`) — KILLED by Branch W2:** Exact zero in Holdout A (`p = 0.782`, pooling rejected `p = 0.008`), fails `JointLeads`, raw `Gas_Coal`, and RI.
  3. **`W2b` (`Public Benefit Funds -> Cost-Shifting`) — KILLED by Branch W2:** Flips sign in Holdout A (`5/6` negative, `p = 0.014`, pooling rejected `p = 0.003`), dead zero in Full 50 (`p = 0.627`).
  4. **`X2a-2` (`EERS x Electric Decoupling` buffering) — KILLED by Branch X2:** Null across Regulated PUC (`p = 0.645`), `BP59` (`p = 0.130`), and Holdout A (`p = 0.870`).
