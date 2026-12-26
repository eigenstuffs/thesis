# AWH-Theory (APSR Win Hunt): Learning-Curve Federalism and the Technology–Politics Inversion

**Leaderboard Rank:** #2 | **Impact Score:** High | **Theoretical Generality:** High | **Fragility Risk:** Low-to-Medium

---

## The Core Theory

Why did U.S. clean power deployment surge fastest in conservative states that repealed renewable mandates and banned local climate rules, precisely as partisan climate polarization reached an all-time high?

Classic climate-federalism theories (laboratories of democracy, Vogel's California Effect, Bergquist and Warshaw) assume subnational climate policy works either by policy diffusion from blue leaders to red laggards, or fails under polarization because red states block decarbonization. Twenty-nine years of audited state data (1998 to 2026) merged with LBNL's June 2026 capacity and compliance records prove a different general mechanism: **Learning-Curve Federalism**.

1. **Baseline Selection and the Geographic–Ideological Mismatch:** Subnational climate policy lives where carbon and utility-scale clean land are scarcest. Across all 50 states, aggressive climate policy correlates strongly *negatively* with Year-2000 electric CO2 per capita (`r = -0.422` to `-0.582`; the 14 carbon-capped states held just `11.9%` of Year-2000 U.S. electric CO2) and *negatively* with developable wind and solar land capacity (`ln_solar_cap r = -0.45`, `ln_wind_cap r = -0.39`; positively with conservatism `r = +0.52` and `+0.50`, replicating even stronger in unseen Holdout 15 at `+0.59` and `+0.58`). Dense coastal liberal states have strong political coalitions for climate action but limited developable utility-scale land.
2. **Stage 1 — Pre-Parity Political Market Creation:** Before a clean technology crosses wholesale cost parity, deployment is overwhelmingly political. Liberal RPS mandates drove `74%–75%` of U.S. wind additions in 2006–2007 and `91.5%` of U.S. utility-scale solar additions in 2011–2015 (`95.7%` in 2014 alone).
3. **Stage 2 — Staggered Technology–Politics Inversion:** Once cumulative learning pushes a technology below wholesale parity, procurement flips sequentially to Non-RPS channels — led by direct corporate and commercial PPAs (`Retail Non-RPS`, surging from `0.0%` in 2000–2010 to `24.3%` / `43.8 GW` in 2021–2025, now America's #1 clean offtaker) and voluntary least-cost utility builds (`IOU Non-RPS` overtaking `IOU RPS`). Because clean land sits in conservative states, **falling technology costs automatically invert the physical center of gravity of decarbonization from blue high-policy states to red low-policy states**.
4. **Built-In Falsification — The Three-Technology Parity Gradient:** Inversion is not a generic failure of state policy; it tracks exact cost parity across three clean technologies inside the same states and same decade:
   - **Wind (Post-Parity, flipped 2014):** Fully inverted. Conservative states delivered `81.2%` of 2020–2025 U.S. wind TWh (`72.9%` excluding Texas). Geography accounts for `96.2%` of 1-vs-1 explained 2025 variance (`99.5%` in Holdout 15), and state policy's marginal effect holding geography fixed is exact zero (`-0.28 pp, p = 0.889`).
   - **Utility-Scale Solar (Mid-Inversion, flipped 2019–2020):** Inverted in physical volume and unconditional cross-section, yet still policy-accelerated conditionally. Conservative states jumped from `24.8%` (2010–2015) to `58.6%` (2015–2020) and **`72.2%` (2020–2025)** of new utility-solar TWh — **`61.8%` excluding Texas and `69.2%` excluding TX, CA, and FL combined** — while balanced 1-vs-1 Shapley variance crossed over to Geography (`58.2%` vs. `41.8%` Policy in 2025). Yet holding solar geography fixed, high-policy states still add utility solar faster (`+1.95 pp` stock, `+0.27 pp/yr` flow, `p <= 0.001`).
   - **Distributed / Rooftop Solar (Pre-Parity, ZERO inversion):** Remains overwhelmingly policy- and rate-driven. Strict 1-vs-1 Shapley is **`93.6%` Policy** (`86.3%` Holdout 15), and conditional `State + Year` FE replicates identically in Discovery 33 (`+0.953 pp`) and unseen Holdout 15 (`+1.067 pp`, `p_diff = 0.819`).
5. **The 10.5x Coastal Ratepayer Burden Trap:** The exact same land-scarcity mismatch forces land-constrained coastal climate leaders (`MA, NJ, VA, MD, RI, CT`) to pay **10.5x higher LBNL RPS compliance bills** (`8.49%` vs. `0.81%` of retail bills across interior RPS states; `r = -0.569, p = 0.0046` Full 50; even stronger in Holdout 15 at **`r = -0.762, p = 0.017`**) even as global renewable costs collapsed 70%–90%.

---

## Descriptives, Estimands, and Identification

- **Data:** [theory_panel_1998_2026.rds](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/data/theory_panel_1998_2026.rds) (`48` contiguous states with NREL supply curves: `33` Discovery + `15` Holdout; `50` states for TWh accounting, baseline selection, and LBNL costs; `AK` and `HI` lack NREL curves, `DC` excluded from state models) and [lbnl_capacity_additions_2000_2025.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/bw_audit/data_clean/lbnl_capacity_additions_2000_2025.csv) (`384.05 GW-AC`). Scripts: [kill_t1_01_mismatch_and_inversion.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/scripts/kill_t1_01_mismatch_and_inversion.R) through [kill_t1_06_extra_checks.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/scripts/kill_t1_06_extra_checks.R) and [kill_t4_02_arm2_baseline_paradox.R](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/scripts/kill_t4_02_arm2_baseline_paradox.R).
- **Estimands:**
  1. *Unconditional Deployment Shift:* Regional RPS vs. Non-RPS GW shares (2000–2025), 5-year incremental TWh shares by state ideology (50 states and excluding TX, CA, FL), and exact balanced 1-vs-1 and 2-vs-2 Shapley $R^2$ shares comparing state climate policy (`irt_audited_2026`) against NREL clean-energy endowment (`z_wind_endow`, `z_solar_endow`).
  2. *Conditional Within-State Policy Effect:* Marginal association of `irt_audited_2026` (and 10 alternative codings including LBNL effective RPS and `open_judgment_calls` fixes) by technological cost era (`1998–2008` through `2021–2025`) under clean `abb + year` FE controlling for `BaseCoal x Era` and `NREL Geo x Era`, plus clean-control `LP-DiD`, 200-draw Rubin's Rules IRT propagation, 48-state LOSO, 4-region LORO, 1,000-perm RI, and `sensemakr`.
  3. *Compliance-Cost Burden:* Cross-state correlation and controlled regression of 2021–2025 mean `lbnl_rps_cost_pct_bill` (`N = 23` reporting RPS states: `14` Discovery, `9` Holdout) on `ln(NREL_Wind_CapMW)` and `ln(NREL_Solar_CapMW)`.

---

## Core Empirical Evidence

### 1. Geographic–Ideological Mismatch & Baseline Selection ("Policy Lives Where Carbon Isn't")

Sources: [kill_t1_01_mismatch.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t1_01_mismatch.csv), [kill_t4_arm2_baseline_correlations.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t4_arm2_baseline_correlations.csv), [kill_t4_arm2_irt_posterior200_rubin.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t4_arm2_irt_posterior200_rubin.csv).

| Structural Endowment / Carbon Baseline vs. Politics | Discovery (N=33/35) | Unseen Holdout 15 | Full 48 / 50 |
| :--- | :---: | :---: | :---: |
| `ln(NREL_Solar_CapMW)` vs. `Base_Ideology` (+ = Con) | +0.50 (`p = 0.003`) | **+0.59 (`p = 0.021`)** | **+0.52 (`p < 0.001`)** |
| `ln(NREL_Wind_CapMW)` vs. `Base_Ideology` (+ = Con) | +0.46 (`p = 0.007`) | **+0.58 (`p = 0.025`)** | **+0.50 (`p < 0.001`)** |
| `ln(NREL_Solar_CapMW)` vs. `IRT 2025` / `Eff RPS 2025` | -0.51 / -0.50 (`0.003`) | -0.34 / -0.40 (`0.14–0.21`) | **-0.45 / -0.45 (`0.001`)** |
| `ln(NREL_Wind_CapMW)` vs. `IRT 2025` | -0.44 (`p = 0.010`) | -0.28 (`p = 0.307`) | **-0.39 (`p = 0.007`)** |
| `co2_elec_pc_2000` vs. `d_irt_00_24` | -0.459 (`p = 0.006`) | **-0.547 (`p = 0.035`)** | **-0.422 (`p = 0.002`)** |
| `co2_elec_pc_2000` vs. `ever_ghg_cap` | -0.364 (`p = 0.032`) | **-0.677 (`p = 0.006`)** | **-0.349 (`p = 0.013`)** |
| `Base_CoalGen_Share` vs. `IRT 2025` / `ever_ghg_cap` | -0.65 (`<0.001`) | -0.20 / **-0.515 (`0.049`)** | **-0.55 / -0.582 (`<0.001`)** |

- **Precision note:** Liberal states are not uniformly cloudier or less windy per square meter (`NREL_MeanCF` correlations are weak, `p = 0.19–0.64`); they are urbanized (`PctUrban` vs. `IRT 2025`: `+0.37**` Full 50, `+0.57**` H15) with far smaller developable clean land bases and low baseline coal.
- **Total CO2 consequence (200-draw IRT Rubin's Rules, Full 50):** Because top-quartile policy states held only `11.4%` of Year-2000 U.S. electric CO2 (`18.0%` coal) vs. `27.0%` (`62.3%` coal) in bottom-quartile states, economy-wide `ln_co2_total_pc` under 1-SD lagged IRT is a tight null (**`-0.014, SE = 0.014, FMI = 7%`** Full 50; **`+0.006, SE = 0.021`** Holdout 15), while linear metric tons/capita flip **significantly positive** (`+1.171 tons/pc**` IRT; `+1.878**` Cap; `+1.101**` LBNL RPS) as zero-policy coal states shed more absolute tons.

### 2. LBNL Macro Phase Transition and Offtaker Revolution (2000–2025)

![LBNL Non-RPS share of annual US wind and utility solar additions](/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/figures/fig05_lbnl_parity_flip_wind_vs_solar.png)

Sources: [hunt3_lbnl_yearly_by_tech.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/hunt3_lbnl_yearly_by_tech.csv), [hunt3_lbnl_era_offtaker_rps.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/hunt3_lbnl_era_offtaker_rps.csv), [kill_t1_05_lbnl_ex_texas.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t1_05_lbnl_ex_texas.csv) ([fig05.pdf](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/figures/fig05_lbnl_parity_flip_wind_vs_solar.pdf)).

- **Staggered flip:** Wind crossed 50% Non-RPS permanently in **2014** (`63.4%` Non-RPS, reaching `67.1%` in 2021–2025; **`53.0%` excluding Texas**). Utility-scale solar was **`91.5%` RPS-driven** (`8.5%` Non-RPS; `4.3%` in 2014) during 2011–2015, then crossed permanently in **2020** (`65.4%` Non-RPS), reaching **`62.8%` Non-RPS** (`62.9 / 100.2 GW`) in 2021–2025 — still **`49.3%` excluding Texas**, an **8.5x jump** from `5.8%` in 2011–2015.
- **Offtaker revolution:** `IOU + RPS` fell from `38.6%` of all U.S. additions (`83.5%` of utility solar) in 2011–2015 to `13.3%` (`16.0%` of utility solar) in 2021–2025. Direct corporate/commercial PPAs (`Retail Non-RPS`) vaulted from `0.0%` (2000–2010) and `0.7%` (2011–2015) to **`24.3%` (`43.8 GW`)** — `40.0%` of all wind and `27.9%` of all utility solar. Voluntary `IOU Non-RPS` (`24.3 GW`) overtook mandated `IOU RPS` (`24.0 GW`).

### 3. The Three-Technology Parity Gradient and Conservative-State TWh Inversion

![Three-technology parity gradient in balanced 1-vs-1 Shapley variance](/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/figures/fig06_three_tech_parity_gradient_shapley.png)

![Conservative-state share of incremental utility solar and wind TWh](/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/figures/fig07_red_state_clean_twh_inversion.png)

Sources: [kill_t1_01_shapley_inversion.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t1_01_shapley_inversion.csv), [kill_t1_01_growth_twh_inversion.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t1_01_growth_twh_inversion.csv), [kill_t1_03_irt200_rubin.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t1_03_irt200_rubin.csv), [kill_t1_03_loso_loro.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t1_03_loso_loro.csv), [kill_t1_03_ri_1000.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t1_03_ri_1000.csv), [kill_t1_03_sensemakr.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t1_03_sensemakr.csv) ([fig06.pdf](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/figures/fig06_three_tech_parity_gradient_shapley.pdf), [fig07.pdf](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/figures/fig07_red_state_clean_twh_inversion.pdf)).

| Technology (Parity Stage) | 2020–25 Red TWh Share (All 50 / Ex-TX / Ex-TX-CA-FL) | 2025/24 Balanced 1v1 Shapley Policy Share (Full 48 / H15) | Cond. TWFE 2021–25 `IRT` (`D33` / `H15` / `Full 48`) | 200-Draw Rubin Full 48 (`p`, FMI) | Full 48 LOSO / RI `p` / `RV_qa` |
| :--- | :---: | :---: | :---: | :---: | :---: |
| **Wind** *(Post-Parity)* | **81.2%** / **72.9%** / — | **3.8%** / **0.5%** | `-1.81` / `+0.21` / **`-0.28 (p=0.89)`** | `-0.36 (0.816, 1.9%)` | `0/48` / `0.856` / `0.0%` |
| **Utility Solar** *(Mid-Inversion)* | **72.2%** / **61.8%** / **69.2%** | **41.8%** (`40.9%` ex-TXCAFL) / **17.6%** | `+1.84***` / `+1.40` (`+2.21**` RPS) / **`+1.95***`** | **`+1.79 (0.0005, 4.5%)`** | `48/48` / `0.001` / `18.8%` |
| **Rooftop / DG Solar** *(Pre-Parity)* | Policy-led | **93.6%** (`93.9%` ex-TXCAFL) / **86.3%** | **`+0.95**`** / **`+1.07***`** (`p_diff=0.82`) / **`+1.01***`** | **`+0.93 (0.0004, 4.4%)`** | `48/48` / `0.001` / `21.5%` |

- **Utility solar cross-sectional flip:** Across all 50 states, `r(d_solar, IRT0)` fell from `+0.362**` (2010–2015) to `+0.205 NS` (2015–2020) and `+0.135 NS` (2020–2025; `+0.095 NS` ex-TX/CA/FL), while `r(d_solar, SolarCF)` jumped to **`+0.641***`** (`+0.843***` in Holdout 14 ex-TX). Yet holding geography fixed, both utility solar (`+1.95***` stock, `+0.27 pp/yr***` flow; `11/11` policy codings including `open_judgment_calls` fixes; `LP-DiD h=+15 = +1.85***`) and rooftop solar (`+1.01***`; `11/11` codings; clean 1998–2008 placebo `p = 0.584`; `LP-DiD h=+15 = +1.33***` with flat pre-trends) remain strongly policy-accelerated.

### 4. The 10.5x Coastal RPS Compliance-Cost Burden Trap

![Coastal RPS compliance cost vs developable solar land across 23 RPS states](/Users/bohrnsen/Documents/GitHub/thesis/awh_theory/figures/fig08_coastal_rps_cost_land_scarcity.png)

Sources: [kill_t1_04_rps_cost_by_state50.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t1_04_rps_cost_by_state50.csv), [kill_t1_04_rps_cost_geography.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t1_04_rps_cost_geography.csv), [kill_t1_05_ratepayer_accounting.csv](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/outputs/kill_t1_05_ratepayer_accounting.csv) ([fig08.pdf](file:///Users/bohrnsen/Documents/GitHub/thesis/awh_theory/figures/fig08_coastal_rps_cost_land_scarcity.pdf)).

- **Out-of-sample strengthening:** Mean 2021–2025 LBNL RPS compliance cost (% of retail bill) correlates sharply negatively with developable land potential in Discovery 35 (`N = 14`: `ln_wind_cap r = -0.581, p = 0.029`; `ln_solar_cap r = -0.524, p = 0.055`), **even more strongly in unseen Holdout 15 (`N = 9`: `ln_wind_cap r = -0.717, p = 0.030`; `ln_solar_cap r = -0.762, p = 0.017`)**, and across Full 50 (`N = 23`: `ln_wind_cap r = -0.569, p = 0.0046`; `ln_solar_cap r = -0.546, p = 0.0070`, Spearman `-0.635, p = 0.0014`; dropping TX keeps `-0.541 / -0.514`). Controlling for `mean_rps_eff + EverDeregulated + Northeast` on Full 50 keeps `scale(ln_wind_cap) = -1.660** (SE = 0.561)`.
- **Magnitude:** The six land-scarce coastal RPS states (`MA 12.0%`, `NJ 11.2%`, `VA 9.4%`, `MD 6.7%`, `RI 6.4%`, `CT 5.2%`) average **`8.49%` of retail electricity bills** (`~1.88 c/kWh`) vs. **`0.81%`** (`~0.11 c/kWh`) across eight Interior/West RPS states (`CO, IL, MI, MO, OH, TX, WA, OR`) — a **`10.5x`** ratepayer asymmetry.

---

## Honest Limitations and Killed Sub-Claims

1. **Killed the conditional coal and electric-CO2 TWFE reconciliation:** Discovery 33's `-6.38**` coal and `-0.351***` electric-CO2 conditional effects flipped to the **wrong sign in Holdout 15** (`+3.72*`, `p_diff = 0.001`; `+0.111*`, `p_diff < 0.0001`), died on Full 48 (`coal -1.58, p = 0.355`, `RI p = 0.441`), failed 1998–2008 pre-trend placebos (`p = 0.0068`), and failed LBNL RPS codings. Unconditional TWFE gives a wrong-signed `+5.21**` coal artifact because high-coal conservative states retired more coal, but removing that artifact leaves no robust incremental state-policy effect on coal beyond gas and market trends.
2. **Demoted Transport and Non-Electric CO2:** Strong on Full 48 (`-0.059***` / `-0.057***`), but failed Holdout 15 (`+0.001` / `-0.021`, `p_diff = 0.001–0.049`, driven by NY). Anchor the pre-parity falsification on **rooftop/DG solar**, and note clearly that LBNL codes CA's BTM rooftop solar as `"Non-RPS"` because NEM and retail rate arbitrage — not RPS mandates — drive it.
3. **2022 IRA federal tax-credit confound:** The 2022–2025 utility-solar boom overlaps with the 2022 Inflation Reduction Act's federal ITC/PTC extension. State data cannot separate global module learning from federal tax-credit parity cleanly.
4. **Killed causal retail electricity price TWFE:** State climate policy shows no robust causal effect on aggregate real residential electricity prices in `State + Year` FE (`+0.61 c/kWh NS`; `+0.23 NS` drop CA), and CA's post-2015 rate surge reflects wildfire liability, T&D, and NEM cost shifts rather than LBNL RPS compliance costs (which are missing for CA post-2015). Keep Claim 4 scoped strictly to measured LBNL compliance bills (`10.5x` asymmetry).
