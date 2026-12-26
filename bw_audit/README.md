# Corrected and extended Bergquist and Warshaw (2023) data

State climate policies, energy and economic outcomes for 50 states and DC, 1998 to 2026. This is the version to use.

## Start here

| File | What it is |
|---|---|
| `data_clean/bw_audited_extended_1998_2026.csv` (and `.rds`) | Master panel, one row per state and year |
| `data_clean/policies_audited_extended_1998_2026.csv` | The 25 policies only, plus companion columns |
| `data_clean/irt_outputs/irt_audited_1998_2026_posterior200.rds` | 200 posterior draws of the policy index. Join on `.draw`, not `.iteration` |
| `figures/` | Main figures from the paper on the corrected data, one graph per file |

Main policy index: `irt_audited_2026` (use `irt_audited_2026_lag1` in regressions). Published index: `irt_bw_published`.

## How the corrections are recorded

- `data_clean/verified_corrections.csv`: second-round corrections, each with years, value, source and evidence. Script `05` applies them.
- `data_clean/gas_tax_consistent_1998_2026.csv`: gas tax in cents per gallon, with the basis for every value. Built from `data_clean/fta_gas_tax_charts_1998_2022.csv`, which links to each archived chart.
- `logs/extension_2021_2026_provenance.csv`: sources for the first round of corrections and the 2021 to 2026 extension. Where it disagrees with `verified_corrections.csv`, the latter wins.
- `logs/open_judgment_calls.csv`: cases where the evidence supports more than one coding, with the alternative value. Check this before relying on a single state or policy.

## Know before you use it

- Total CO2 and SEDS energy data end in 2024. Electricity CO2, generation, prices, GDP, wages and jobs end in 2025. Policies run through 2026.
- `w_low_income_ee_21` exists only for 2017 to 2020, 2022 and 2025. `public_building_standards_audited` ends in 2024.
- `x_rps_binding_audited` is the headline legal percentage. `lbnl_rps_target_pct` is LBNL's series and is the best robustness check.
- New York has had no annual RPS percentage since January 2025, so its 2025 and 2026 values repeat 2024.
- The gas tax leaves out general sales taxes in every year. It has small gaps in evidence for 1999, 2009 and Florida 2015 to 2017, marked in the `basis` column.
- Carbon caps are coded from the first compliance year. `environment_ghg_cap_audited_enactment` uses the enactment year.
- The numbers in `memos/BW_AUDIT_AND_2026_EXTENSION.md` predate the second round of corrections. Use the files above instead.

## Rebuild

Run from this folder, in order:

```
python3 scripts/04b_build_gas_tax_consistent.py
Rscript scripts/05_consolidate_and_verify.R
Rscript scripts/06_fit_dynamic_irt_and_indices.R
Rscript scripts/07_build_master_panel_and_diagnostics.R
Rscript scripts/08_integrate_lbnl_june2026.R
Rscript scripts/09_replicate_bw_main_figures.R
```

Scripts use absolute paths. Steps 05 to 09 also need the original replication archive in `awh/data_cache/`, and step 08 needs the LBNL workbooks in `data_raw/lbnl_rps/`. Neither folder is in git.
