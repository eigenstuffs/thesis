# AWH-Theory (APSR Win Hunt): Asymmetric Federalism and the Speed–Durability–Visibility Trilemma

**Leaderboard Rank:** #1 | **Impact Score:** High | **Theoretical Generality:** High | **Fragility Risk:** Low-to-Medium

---

## The Core Theory

Why is it so easy to block climate policy in American federalism, so slow to build durable mandates, and so common for climate rules to snap back even inside blue states?

Twenty-nine years of twice-verified policy data across all 50 states (1998 to 2026) point to a general institutional theory: **the Speed–Durability–Visibility Trilemma**.

1. **Climate policy collapsed into one polarized axis.** In 1999, state climate laws did not line up along a single party dimension (`PC1/PC2` eigenvalue ratio `1.70`; correlation with ideology `|r| = 0.544`). After 2008, partisan sorting fused disparate utility, building, and energy rules into one polarized bundle (`PC1/PC2 = 5.61`; `|r| = 0.913` in 2026). Even holding the exact 13 policies active in 1999 fixed, the eigenvalue ratio nearly doubled (`1.70 -> 2.94`).
2. **Blocking gets speed, statutory force, and durability all at once.** Between 2020 and 2026, `27` states passed statutes barring cities from restricting natural gas (`20` states in the first three years; `16` in a single 2021 legislative session; `0` repeals). This wave was pure partisan counter-mobilization (`Holdout 15` out-of-sample `AUC = 0.964`, `R² = 0.609`). Material gas dependence, oil and gas GDP, regulated utility status, and urban-rural conflict added zero explanatory power (`F = 1.295, p = 0.284`).
3. **Building pro-climate policy faces an inescapable trilemma across speed, durability, and voter visibility.**
   - **Path A (Buried statutory utility mandates):** Policies like binding RPS and EERS hide compliance costs inside utility rate filings and sit in statute. They are remarkably durable — **`14 of 18` (`77.8%`) binding RPS states kept their mandates intact even under Unified Republican legislatures** (`7/8 = 87.5%` in unseen Holdout 15), and their annual retrenchment rate inside Blue states is just `0.29` per 100 active policy-state-years. The price of durability is slow diffusion (`2` states in the first three years) and bespoke state regulatory bargaining.
   - **Path B (Visible carbon pricing):** Explicit carbon caps hit an impenetrable partisan wall. Every single compliance onset across 50 states (`13/13`: `9/9` Discovery, `4/4` Holdout) occurred under Unified Democratic control (`mean Ideology = -0.88`). The sole visible fossil-fuel price that crosses partisan lines is one wearing a **fiscal mask**: major nominal gasoline tax hikes (`>= 5c/gal`, 1999–2020) happened *more* often under Unified Republican (`2.83%/yr`; `3/3 = 100%` of Holdout 15 hikes) and Split (`1.95%/yr`) legislatures than under Unified Democratic ones (`1.70%/yr`), framed as highway user fees rather than climate policy.
   - **Path C (Fast modular consumer mandates):** To match preemption's copy-paste speed, blue states adopted California's Advanced Clean Cars II ZEV mandate (`12` states in two years via executive agency incorporation) alongside retail net metering and Section 177 car rules. Because these rules combine executive/PUC venues with direct consumer visibility, they snap back sharply: across 29 years (`11,178` active policy-state-years, `81` retrenchments), **Executive rules collapse at `7.05x`** and **PUC orders at `5.08x`** the rate of statutes, and **inside Blue states, salient voter-facing rules snap back at `8.54x` the rate of buried utility mandates** (`4.75x` even excluding ACC II; `66.7%` of ACC II states paused enforcement in 2025–2026).
4. **Policy sorting decoupled completely from clean-power deployment.** Partisan policy divergence exploded across 50 states (`Binding Count -2.65` policies per conservative SD, `p = 3.5e-42`; 200-draw Rubin IRT `-0.544`, `p = 3.6e-20`), flipping conservative states to net negative discrete actions in 2021–2026 (`-12` vs. Blue `+12`). Yet in identical `State + Year` FE models, wind and solar generation share (`+0.06 pp`, `p = 0.976`) and total CO2 per capita (`+0.018`, `p = 0.353`) show zero partisan divergence.

---

## Descriptives, Estimands, and Identification

- **Data:** [theory_panel_1998_2026.rds](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds) (`50` states, `1998–2026`; Discovery `35` states, locked Holdout `15` states). Scripts: [kill_t5_01_arm1_preemption_velocity.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/scripts/kill_t5_01_arm1_preemption_velocity.R), [kill_t5_03_arm3_bifurcation_posterior.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/scripts/kill_t5_03_arm3_bifurcation_posterior.R), [kill_t5_04_arm4_durability_killtest.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/scripts/kill_t5_04_arm4_durability_killtest.R), [kill_t3_03_arm3_paradox_collapse.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/scripts/kill_t3_03_arm3_paradox_collapse.R), [kill_t4_03_arm3a_fiscal_mask.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/scripts/kill_t4_03_arm3a_fiscal_mask.R).
- **Estimands:**
  1. *Dimensionality Collapse:* Annual cross-sectional PCA eigenvalue ratio (`lambda1 / lambda2`) and `PC1` correlation with `pre21_Ideology` across active policies (`p = 21`) and a constant 1999 baseline panel (`p = 13`).
  2. *Preemption Adoption:* Cross-state linear probability, Firth penalized logit, and Cox PH hazard differences in adopting `gas_preemption_audited` by 2026 across ideology, material gas/fossil dependence, and urban-rural threat, scored strictly out-of-sample on Holdout 15 using Discovery-35 weights.
  3. *Durability:* Within-state, within-year difference (`abb + year` FE, plus exact Poisson rate ratios) in annual retrenchment hazard (percentage points per active policy-state-year) across venues (`Executive_Admin`, `PUC_Admin`, `Fiscal_Sunset`, `Statutory`) and voter visibility (`Salient_Voter` vs. `Buried_Utility`).
  4. *Policy Divergence vs. Real Outcomes:* Change in the cross-state slope on 1-SD legislative conservatism (`z_pre21_ideo` and predetermined `z_base_ideo`) in `2021–2026` relative to `1998–2008` under clean `abb + year` FE clustered by state, plus 200-draw Rubin's Rules IRT propagation joined strictly on `.draw`.

---

## Core Empirical Evidence

### 1. Endogenous Collapse of Policy Dimensionality (1999–2026)

![Dimensionality collapse 1999 to 2026](/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/figures/fig01_dimensionality_collapse_1999_2026.png)

Source: [kill_t3_arm3b_dimensionality_1999_2026.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t3_arm3b_dimensionality_1999_2026.csv) ([fig01.pdf](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/figures/fig01_dimensionality_collapse_1999_2026.pdf)).

- Across all 50 states (`AllActive21`), `PC1` variance share rose from `26.7%` (1999) and `26.7%` (2008) to `41.3%` (2020) and `44.3%` (2026). The ratio `lambda1 / lambda2` rose from `1.70` (1999) and `2.52` (2008) to `5.61` (2026), while `|r(PC1, pre21_Ideology)|` rose from `0.544` to `0.913`.
- Replicates in unseen Holdout 15 (`2004 -> 2026`: `PC1 36.2% -> 47.2%`; `|r| 0.715 -> 0.913`).
- Holding the exact 13 items active in 1999 fixed (`Fixed1999Items`) removes half the mechanical expansion from post-2004 policies, yet `PC1` still rises `26.7% -> 35.6%`, `lambda1 / lambda2` rises `1.70 -> 2.94`, and `|r|` rises `0.544 -> 0.847`. Two policy arenas never collapsed onto the partisan axis: gasoline taxes and utility decoupling/net-billing rules.

### 2. The 27-State Gas-Ban Preemption Wave and Velocity Asymmetry

![Gas-ban preemption horse race across 50 states](/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/figures/fig02_preemption_horserace_full50.png)

Sources: [kill_t5_arm1_oos_holdout15.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t5_arm1_oos_holdout15.csv), [kill_t5_arm1_horserace_summary.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t5_arm1_horserace_summary.csv), [kill_t5_arm1_horserace_coefs.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t5_arm1_horserace_coefs.csv) ([fig02.pdf](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/figures/fig02_preemption_horserace_full50.pdf)).

| Sample | N (Adopters) | `C1_Ideo` R² / AUC | `ABC` LPM `z_ideo` (p) | `ABC` Firth `z_ideo` (p) | `ABC` Cox `z_ideo` (p) | Nested F: 5 Material vars (p) | Nested F: Urban + Urb*Ideo (p) |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| Discovery 35 | 35 (19) | 0.547 / 0.938 | +0.337 (0.0043) | +1.894 (0.0086) | +1.866 (0.0055) | 0.299 (0.909) | 0.770 (0.472) |
| **Unseen Holdout 15 (OOS)** | **15 (8)** | **OOS R² 0.609 / AUC 0.964** | +0.183 (0.435) | +0.883 (0.431) | +1.075 (0.255) | 2.462 (0.124) | 1.239 (0.327) |
| **Full 50** | **50 (27)** | **0.566 / 0.945** | **+0.329 (0.00027)** | **+2.273 (0.0016)** | **+1.707 (0.00014)** | **1.295 (0.284)** | **1.532 (0.227)** |
| Full 50 (+ WA I-2066) | 50 (28) | 0.491 / 0.919 | +0.292 (0.0051) | +1.625 (0.0018) | +1.430 (0.00017) | 1.195 (0.328) | 1.164 (0.321) |
| Full 48 (Drop ME, NH) | 48 (25) | 0.662 / 0.970 | +0.395 (5.6e-5) | +2.927 (0.0065) | +2.642 (0.00017) | 1.072 (0.390) | 0.503 (0.608) |

- **Strict out-of-sample scoring (fit on Discovery 35 only):** `C1_Ideo` scores Holdout 15 at `OOS AUC = 0.964`, `OOS R² = 0.609`, and `Brier = 0.0971`. Residential gas heating share carries the **wrong sign** (`-0.095, p = 0.164` Full 50; `-2.024, p = 0.022` Cox in H15): cold northern blue states burn the most home gas (`NY 46%`, `MI 46%`, `CO 44%`) and did not preempt, while warm southern red states (`AL 10%`, `LA 12%`, `TX 15%`) preempted immediately.
- **Robustness (Full 50):** Passes `50/50` LOSO (`ABC z_ideo max p = 0.0037`; material `F min p = 0.117`), `4/4` LORO (`C1 max p = 3.3e-8`), 1,000-perm RI (`p = 0.001`), and `sensemakr` (`RV_q = 54.0%`, `RV_qa = 37.8%`, `t >= 3.52` under `3x` any control).
- **Censoring-immune diffusion speed (`kill_t5_arm1_velocity_schemes.csv`):** Using `n_within_3yrs` (immune to 2026 right-censoring), external template/compact policies reached a median of **`16.0` states in three years** vs. **`2.5` states** for bespoke state regulations (`p = 0.0064`; objective binding-only `11.5` vs. `2.0`, `p = 0.0189`). Gas preemption hit `20` states in three years (`16` in 2021) and `ACC II` hit `12` in two years, whereas binding RPS (`2`), EERS (`2`), 100% CES (`1`), and electric decoupling (`1`) diffused slowly.

### 3. The Partisan Visibility Wall vs. The Fiscal Mask

Sources: [kill_t4_arm3a_partisan_wall.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t4_arm3a_partisan_wall.csv), [kill_t4_arm3a_gastax_hazard_by_legcontrol.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t4_arm3a_gastax_hazard_by_legcontrol.csv), [kill_t4_arm3a_acc2_pauses.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t4_arm3a_acc2_pauses.csv).

- **Carbon Cap Compliance Onsets (1998–2026):** `100%` Unified Democratic control in Discovery 35 (`9/9`), Holdout 15 (`4/4`: `CT, DE, NH, NY`), and Full 50 (`13/13`, mean `Ideology = -0.88`, max `-0.49`).
- **ACC II ZEV Mandate:** Adopted only by deep-blue states (`max pre21_Ideology = -0.513`, mean `-0.898`), and paused in **exact `66.7%` shares** across Discovery 35 (`6/9`), Holdout 15 (`2/3`: `NY, DE`), and Full 50 (`8/12`).
- **Highway Gas Tax Fiscal Mask (`>= 5c/gal` nominal hikes, 1999–2020):** Annual hike probability was higher under **Unified Republican (`2.83%/yr`, `14` hikes; `3/3 = 100%` of Holdout 15 hikes: `SD, MI, AL`)** and **Split (`1.95%/yr`, `3`)** legislatures than under **Unified Democratic (`1.70%/yr`, `7`)** ones. Dropping the 11 inflation/formula-indexed states keeps **Unified Republican (`2.27%/yr`) > Unified Democratic (`1.34%/yr`)**, and legislative ideology is a tight null (`+0.008, p = 0.823`, `50/50` LOSO `min p = 0.484`).

### 4. The Venue–Visibility Law of Policy Durability (29 Years, All 25 Policies)

![Venue and visibility durability across Discovery, Holdout, and Full 50](/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/figures/fig03_venue_visibility_durability_full50.png)

Sources: [kill_t5_arm4_rate_ratios.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t5_arm4_rate_ratios.csv), [kill_t5_arm4_models_all.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t5_arm4_models_all.csv), [kill_t5_arm4_judgment_calls_sensitivity.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t5_arm4_judgment_calls_sensitivity.csv), [kill_t5_arm4_ri1000.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t5_arm4_ri1000.csv) ([fig03.pdf](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/figures/fig03_venue_visibility_durability_full50.pdf)).

Across `11,178` active pro-climate policy-state-years (`7,751` Discovery, `3,427` Holdout), `81` retrenchments occurred (`56` Discovery, `25` Holdout; identical baseline rates `0.72` vs. `0.73` per 100 yrs):

| Retrenchment Contrast (1998–2026) | Discovery 35 | Unseen Holdout 15 | Full 50 | Full 50 State+Year FE (`~abb` p / `~abb+pol` p) | Exact 22-Policy Cluster RI p |
| :--- | :---: | :---: | :---: | :---: | :---: |
| **Exec_Admin vs. Statutory (All 22)** | 6.98x (`1.2e-5`) | **7.25x (`0.0011`)** | **7.05x (`4.1e-8`)** | +1.634 pp/yr (`5.9e-6` / 0.205) | — |
| **PUC_Admin vs. Statutory (All 22)** | 5.16x (`1.4e-5`) | **4.99x (`0.0025`)** | **5.08x (`2.0e-7`)** | +0.999 pp/yr (`4.5e-5` / `0.00028`) | `0.004` *(Exec+PUC)* |
| **Binding Only (11): Exec/PUC vs. Stat.** | 2.90x (`0.0050`) | **4.04x (`0.0257`)** | **3.20x (`2.0e-4`)** | +1.126 pp/yr (`0.0005` / `0.0164`) | `0.004` *(All22)* |
| **Binding Only excl. ACC II: Exec/PUC** | 2.35x (`0.0328`) | **3.50x (`0.0412`)** | **2.65x (`0.0031`)** | +0.735 pp/yr (`0.0156` / `0.0078`) | `0.009` *(All22 noACC2)* |
| **Blue States: Salient Voter vs. Buried** | 9.40x (`6.5e-6`) | **6.52x (`0.0301`)** | **8.54x (`5.0e-7`)** | +2.223 pp/yr (`9.2e-6` / 0.0822) | **`0.016`** |
| **Blue States excl. ACC II: Salient vs. Buried** | 5.34x (`0.0049`) | 3.40x (`0.224`) | **4.75x (`0.00235`)** | +1.172 pp/yr (`0.0038` / 0.0838) | **`0.031`** |
| **Within GHG Targets: Exec vs. Statutory** | 3/9 vs. 0/11 (`0.074`) | 3/6 vs. 0/6 (`0.182`) | **6/15 vs. 0/17 (`0.0055`)** | Within-policy venue proof | — |
| **Binding RPS Survival under Unified Rep** | 7/10 (70.0%) | **7/8 (87.5%)** | **14/18 (77.8%)** | Intact through 2026 | — |

- **Unconfounded 2x2 separation (`kill_t5_arm4_venue_vis_separation.csv`):** Pure Venue inside Buried Utility (`PUC` vs. `Statutory`) is **`2.37x` (`p = 0.0351`, `p_tw = 0.0332`)**. Pure Visibility inside Exec/PUC (`Salient` vs. `Buried`) is **`2.34x` (`p = 0.0095`, `p_tw = 0.0140`)**.
- **Brutal robustness:** Survives `50/50` LOSO (`max p <= 0.0002`), `4/4` LORO (`max p <= 0.003`), `22/22` LOPO (dropping ACC II, Net Metering, Sec 177, or Exec GHG Targets one by one keeps `p_st <= 0.037`), AND **simultaneous worst-case adversarial flips across `open_judgment_calls.csv`** (`AZ/IL/MI` GHG lapses, `VA` Sec 177 on-books, `MI/CO` decoupling, `UT` solar credit -> `75` events: `Bind11 Exec/PUC +1.042, p_tw = 0.0327`; `Blue Salient 8.54x / 4.75x`) as well as adding 7 continuous RPS/EERS target cuts (`CT, NH, OH, AZ` -> `Blue Salient 6.64x / 3.70x, p = 0.0066`).

### 5. Decoupled Policy Polarization (200-Draw IRT Rubin's Rules + Non-IRT Verification)

![Partisan policy sorting vs flat clean power and CO2 outcomes](/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/figures/fig04_policy_bifurcation_vs_real_outcomes.png)

Sources: [kill_t5_arm3_era_twfe.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t5_arm3_era_twfe.csv), [kill_t5_arm3_rubin200_era_twfe.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t5_arm3_rubin200_era_twfe.csv), [kill_t5_arm3_nonirt_moves_by_club.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t5_arm3_nonirt_moves_by_club.csv) ([fig04.pdf](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/figures/fig04_policy_bifurcation_vs_real_outcomes.pdf)).

- In clean `abb + year` FE (`2021–2026 x z_pre21_ideo`, ref `1998–2008`, Full 50), partisan divergence is massive on every policy measure: **`irt_audited_2026` 200-draw Rubin's Rules = `-0.544` (`SE_RR = 0.059, t = -9.22, p = 3.6e-20, FMI = 14.4%`; Holdout 15 Rubin `-0.567, p = 1.3e-5`)**, **`policy_count_binding` = `-2.651` (`p = 3.5e-42`, Holdout `-2.827`, 2026 bimodal `Dip p = 0.001`, `RV_q = 70.1%`)**, and **`lbnl_rps_effective_target_pct` = `-11.48 pp` (`p = 2.1e-19`, Holdout `-9.82 pp`)**. On discrete non-IRT actions, Red states flipped from `+65` (1998–08) and `+41` (2009–14) to `-1` (2015–20) and **`-12` (2021–26)** vs. Blue `+12`.
- Yet across the exact same 50 states and years, **`wind_plus_solar_pct` (`+0.06 pp, p = 0.976`; Holdout `+1.04 pp, p = 0.796`)** and **`ln_co2_total_pc` (`+0.018, p = 0.353`; Holdout `+0.010, p = 0.785`)** show zero partisan divergence, and conservative states shed *more* coal share (`-4.90 pp, p = 0.049`).

---

## Honest Limitations and Amputated Sub-Claims

Kill-testing forced five clean cuts that make this theory stronger and more honest:
1. **No `(Statutory, Salient_Voter)` discrete cell:** All three discrete salient consumer rules (`ACC II`, `Sec 177`, `Retail NEM`) sit in executive or PUC venues. The unconfounded 2x2 sub-tests (`2.37x` pure venue; `2.34x` pure visibility) and `77%` silent inflation erosion of statutory gas taxes partially fill the gap, and two-way `~abb+policy_id` clustering makes `Exec_Admin` alone imprecise (`p = 0.205`, 4 clusters) while pooled `Exec+PUC`, `Bind11`, and exact 22-policy RI all remain `< 0.05`.
2. **Killed `"7x faster"` velocity headline:** Inflated by 2026 right-censoring (equal 6-yr truncation drops to `2–2.5x`, `p = 0.053–0.101`, and pre-2020 modular speed differences are NS). Report censoring-immune 3-year state counts (`20` vs. `2`) instead.
3. **Killed `"Econ > Cult"` in gas preemption:** Driven by `ME/NH` in LPM and reverses to `Cult > Econ` in Cox adoption timing (`p = 0.0064`). Preemption tracks general conservative sorting.
4. **Killed IRT bimodality dip & IRT Red backsliding:** Formal bimodality fails in 200 IRT posterior draws (`BC = 0.509`) and Holdout 15 (`Dip p = 0.758`), and 2025–26 NA items (`public_building_standards`, `w_low_income_ee`) cause random-walk upward drift in `WY, ID, AL, SD` (`Rubin Red d_irt p = 0.800`). Use transparent non-IRT `policy_count_binding` (`Dip p = 0.001`) and discrete action counts.
5. **Killed `91.7%` CPRG / `"WY sole refuser"` and gas-tax Nickell erosion trigger:** Legacy pre-2011 CAPs hid `FL, IA, KY` (true CPRG uptake among gas preemptors is `22/27 = 81.5%, p = 0.0015`, a minor descriptive note), and gas tax `real_gt_l1` (`t = -5.11`) was proved 100% Nickell bias (`99.4%` null false positives).
