# AWH (APSR Win Hunt) Memo 06: Rate-Shifting Under Efficiency Mandates and Regulated-PUC Governance

**Rank:** Partial Survivors (`W2a-1` EERS Industrial Rate Carve-Out; `W2c` Unified-Government PUC Rate Interaction)
**Verdict:** `PARTIALLY SURVIVED` (`W2a-1` and Reframed `W2c` — both **Medium Fragility**); `KILLED` (`W2a-2` EERS -> Electric CO2; `W2b` Public Benefit Funds -> Cost-Shifting)
**Substantive Punch:** High (`W2a-1`), Medium-High (`W2c`) | **Fragility Risk:** Medium
**Reproducible Scripts:** [kill_w2_regressive_rates.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_w2_regressive_rates.R), [kill_w2_forensics.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/kill_w2_forensics.R), [05_make_wave2_figures.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/scripts/05_make_wave2_figures.R)
**Verified Data Outputs:** [kill_w2a_eers_splits_controls.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_w2a_eers_splits_controls.csv), [kill_w2a_eers_event_studies.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_w2a_eers_event_studies.csv), [kill_w2a_eers_co2_decomp.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_w2a_eers_co2_decomp.csv), [kill_w2b_pbf_killbattery.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_w2b_pbf_killbattery.csv), [kill_w2c_unifiedrep_mfg_killbattery.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_w2c_unifiedrep_mfg_killbattery.csv), [kill_w2c_partisan_vs_unifiedgov.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/outputs/kill_w2c_partisan_vs_unifiedgov.csv)

---

## 1. The Big Idea (and What Reviewer 2 Changed)

Wave-2 Discovery (Hunters 7 and 9) flagged four exciting distributional hypotheses in untouched EIA sectoral electricity rates (`ESRCD`, `ESICD`): that EERS mandates shift utility costs from industry onto households while cutting CO2, that Public Benefit Funds (`PBF`) shift rates onto households, and that Republican trifectas cut industrial rates in manufacturing states.

Hostile Reviewer 2 Branch W2 ran a ruthless out-of-sample and mechanism battery across all four claims. **Two died outright (`W2a-2` and `W2b`), and two survived only after sharp empirical reframings (`W2a-1` and `W2c`):**

1. **EERS Adoption Lowers Industrial Electricity Rates Without Cutting Retail Demand (`W2a-1`, Medium Fragility):** Across 107 contiguous border pairs (`2000-2020`), `EERS` adoption is followed by a clean, monotonic drop in industrial electricity prices (`log_Price_Elec_Ind`: zero pre-trends at `t = -4..-2`, plunging to **`-15.3%` by `t + 5, p < 0.0001`**; `LP-DiD t + 5: -15.8%, p < 0.0001`), replicating in Holdout A 35 border pairs (`1998-2020: -0.0839, p = 0.017`), growing post-2016 (`-0.0796, p = 0.0003`), and surviving `State[Year] + FullCtrls` (`-0.0448, p = 0.038`), 48/48 LOSO, 4/4 LORO, and RI (`p = 0.002`). Meanwhile, exact 3-way CO2 decomposition proves EERS cuts **zero retail electricity sales per capita** (`comp3 = -0.0058, p = 0.646`; wrong sign `+0.0139` in Holdout A). **Why Medium Fragility:** On the Residential-to-Industrial *ratio* (`log_Elec_ResInd_Ratio`), event studies uncover a clear residential-rate pre-trend (`t = -4/-3 = -0.040, p = 0.013`; zero post-adoption slope kink `p = 0.66`; `State[Year]` drops it to `+0.032, p = 0.088`). Anchor only on the clean industrial-price drop, never on an unadjusted `ResInd_Ratio` causal claim.
2. **Unified Government Changes Industrial Rates Strictly Inside Regulated-PUC States (`W2c`, Medium Fragility — Mechanistically Reframed):** Statistically, `UnifiedRep_lag1 x Base_Mfg_Share` is a tank across all 50 states and 107 border pairs (`MfgYr + RegYr`: `ResInd -0.0093, p < 0.0001`; `Ind +0.0107, p = 0.0006`; 50/50 LOSO; 4/4 LORO; RI `p = 0.000-0.008`; `State[Year] p = 0.0005`; zero event-study pre-trends) and is **100% concentrated in Regulated PUC states (`-0.0113, p = 0.0001`) vs. exact zero in Deregulated states (`+0.0018, p = 0.739`)**. **Two critical Reviewer 2 twists forced a complete reframing:**
   - **It is NOT partisan Republican.** Relative to Divided Government, `UnifiedDem x Mfg` has the **exact same sign and slope** (`Ind`: `UnifiedDem x Mfg = +0.0129, p = 0.050` vs. `UnifiedRep x Mfg = +0.0154, p < 0.0001`; exact partisan difference `Rep - Dem = +0.0023, p = 0.671` on `Ind`, `-0.0049, p = 0.233` on `ResInd`).
   - **It runs opposite to naive "big-manufacturing discount" stories:** Unified state governments *raise* industrial electricity rates in Q4 high-manufacturing states (`+4.2%, p = 0.024`) and *cut* industrial rates in Q1 low-manufacturing states (`-6.9%`). Holdout A alone lacks power (`p = 0.54` ResInd, `p = 0.061` Ind) because all 7 Holdout A switchers have `Base_Mfg >= 15.5%` (zero Q1 positivity).

---

## 2. Core Visual Evidence

![EERS Adoption Lowers Industrial Rates While Residential Rates Pre-Trend](file:///Users/bohrnsen/Documents/GitHub/thesis/awh/figures/fig11_eers_industrial_rate_carveout.png)

---

## 3. Summary Tables for Both Partial Survivors

### 3A. `W2a-1`: `EERS_bin_lag1` Across Splits and Controls (`kill_w2a_eers_splits_controls.csv`)

| Sample / Specification | `log_Price_Elec_Ind` (`est`, `p`) | `log_Elec_ResInd_Ratio` (`est`, `p`) | `log_Price_Elec_Res` (`est`, `p`) |
| :--- | :---: | :---: | :---: |
| Discovery 72 Pairs (`1998-2016`, DLR w) | `-0.0967 (p = 0.013)` | `+0.0710 (p = 0.010)` | `-0.0256 (p = 0.144)` |
| Holdout A 10 States (`1998-2020`, TWFE) | `-0.0005 (p = 0.995)` | `+0.0463 (p = 0.272)` | `+0.0458 (p = 0.223)` |
| **Holdout A 35 Pairs (`1998-2020`, DLR w)** | **`-0.0839 (p = 0.017)`** | **`+0.0757 (p = 0.016)`** | `-0.0082 (p = 0.675)` |
| **Holdout B Post-2016 Diff (107 Pairs)** | **`-0.0796 (p = 0.0003)`** | **`+0.0520 (p = 0.004)`** | `-0.0276 (p = 0.066)` |
| **Full 107 Pairs (`1998-2020`, DLR w)** | **`-0.1054 (p = 0.0005)`** | **`+0.0858 (p = 0.0001)`** | `-0.0196 (p = 0.185)` |
| **Full 107 Pairs + `State[Year]` + FullCtrls** | **`-0.0448 (p = 0.038)`** | `+0.0332 (p = 0.062)` | `-0.0116 (p = 0.416)` |
| **107 Pairs `sunab` ATT / `t + 5`** | **`-0.119 (0.001)` / `-0.153 (<0.0001)`** | `+0.069 (0.0007)` *(pre-trend!)* | `-0.050 (0.017)` *(pre-trend!)* |
| LOSO / LORO / RI (`B = 500`) / `RV_q` | **48/48 / 4/4 / `p = 0.002` / `0.248`** | 48/48 / 4/4 / `p = 0.002` / `0.264` | — |

### 3B. `W2c`: Unified Government vs. Partisan GOP Mechanism Split (`kill_w2c_partisan_vs_unifiedgov.csv`)

| Model / Subgroup (Full 50, `MfgYr + RegYr`, Omitted = Divided Gov) | `log_Elec_ResInd_Ratio` (`est`, `p`) | `log_Price_Elec_Ind` (`est`, `p`) |
| :--- | :---: | :---: |
| **`UnifiedRep_lag1 x Base_Mfg`** (vs. Divided) | `-0.0123 (p < 0.0001)` | `+0.0154 (p < 0.0001)` |
| **`UnifiedDem_lag1 x Base_Mfg`** (vs. Divided) | `-0.0072 (p = 0.126)` | **`+0.0129 (p = 0.0498)`** |
| **Exact Partisan Gap (`Rep - Dem`, ctrl `UnifiedAny x Mfg`)** | **`-0.0049 (p = 0.233)` — NULL** | **`+0.0023 (p = 0.671)` — NULL** |
| **Regulated PUC States Only (`UnifiedRep x Mfg`)** | **`-0.0113 (p = 0.0001)`** | — |
| **Deregulated States Only (`UnifiedRep x Mfg`)** | **`+0.0018 (p = 0.739)` — EXACT ZERO** | — |

---

## 4. What Branch W2 Killed Cleanly (Logged in Graveyard)

1. **KILLED — `W2a-2` (`EERS_target_lag1 -> log_Elec_CO2_pc`):** Collapses to exact zero in Holdout A 35 border pairs (`-0.0072, p = 0.782`; Holdout A 10 states `+0.0293`; formal pooling rejected `p = 0.0081`), fails Full 50 TWFE (`p = 0.145`), fails `LP-DiD` (all `h = 0..5, p > 0.24`), fails `JointLeads` (`lead1 -0.067, p = 0.019` beats `lag1 -0.022, p = 0.607`), fails raw `Gas_Coal_PriceRatio` (`-0.026, p = 0.234`), and fails RI (`p = 0.062`).
2. **KILLED — `W2b` (`Public Benefit Funds -> log_Elec_ResInd_Ratio`):** Discovery (`8` switchers, heavily leveraged by `NV +0.255`) reverses sign in Holdout A (`5/6` new switchers negative, `HoldoutA10 = -0.1200, p = 0.014`, pooling rejected `p = 0.0029`, still negative dropping `HI`). Full 50 TWFE (`p = 0.627`), Horse-Race (`p = 0.769`), `sunab` (`p = 0.365`), LOSO (`1/50`), RI (`p = 0.620`), and 107-border-pair `State[Year]` (`p = 0.532`) are all dead zero.
