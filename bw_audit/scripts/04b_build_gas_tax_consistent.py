#!/usr/bin/env python3
"""Step 4b: state gasoline tax on ONE definition, 1998-2026 (cents per gallon, January 1).

Definition: per-gallon state motor-fuel taxes (excise, petroleum franchise/business taxes, wholesale taxes
quoted per gallon) plus per-gallon fees that the Federation of Tax Administrators (FTA) lists in every year.
Components FTA started or stopped listing part-way through WITHOUT a law change are left out in all years.

Why the earlier series was replaced:
  * 1998-2002 held the base excise only, while 2003+ held FTA totals (16-20 states too low, e.g. PA 12.0 vs 25.9)
  * 2009 repeated 2008 and 2012 repeated 2011 for all 51 jurisdictions
  * FTA scope changes looked like tax increases (NY 2002, GA 2006, CA 2012, FL 2015, several fees in 2011)

Inputs : data_clean/fta_gas_tax_charts_1998_2022.csv (archived FTA charts), policies_group_D (2017, 2023-2026)
Output : data_clean/gas_tax_consistent_1998_2026.csv
"""
import csv, os
B = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "data_clean")
FTA = {}
for r in csv.DictReader(open(os.path.join(B, "fta_gas_tax_charts_1998_2022.csv"))):
    FTA[r["abb"], int(r["year"])] = (float(r["excise_cpg"]), float(r["total_cpg"]))
OLD = {(r["abb"], int(r["year"])): 100 * float(r["z_gasoline_tax_nominal"])
       for r in csv.DictReader(open(os.path.join(B, "policies_group_D_1998_2026.csv")))}
STATES = sorted({a for a, _ in OLD}); YEARS = range(1998, 2027)

# Fee/sales components dropped in every year: abb -> cents to subtract in years that come from the old FTA-total series
DROP_FEE = {"AZ": lambda y: 1.0, "CA": lambda y: {2017: 5.0, 2023: 9.0, 2024: 8.0, 2025: 8.0, 2026: 7.5}[y],
            "KS": lambda y: 1.03 if y == 2017 else 0.03, "LA": lambda y: 0.125, "MN": lambda y: 0.1,
            "MO": lambda y: 0.3 if y == 2017 else 0.47, "SC": lambda y: 0.75, "SD": lambda y: 2.0,
            "WI": lambda y: 2.0, "UT": lambda y: 0.0, "IA": lambda y: 0.0, "AR": lambda y: 0.3}
# Jan 1 1999 and Jan 1 2009: no FTA chart survives. States with equal 1998/2000 (2008/2010) values keep that value;
# the rest use the rate and effective date in FHWA table MF-121T (FY1999; January 2009) on this file's definition.
Y1999 = {"CT": 32.0, "FL": 13.1, "KS": 18.0, "ME": 19.0, "NC": 21.45, "ND": 20.0, "NE": 23.7, "NH": 18.2,
         "SD": 18.0, "TN": 21.0, "WI": 25.4, "WY": 14.0}
Y2009 = {"FL": 16.1, "IA": 21.0, "KY": 22.5, "ME": 28.4, "MN": 22.5, "NC": 30.15, "NE": 27.3, "NH": 19.625,
         "VT": 20.0, "WA": 37.5, "DC": 20.0, "NY": 25.2}
NY_PRE2002 = {1998: 22.65, 1999: 22.05, 2000: 21.45, 2001: 22.05}          # FHWA MF-205: adds the petroleum business tax
# Florida: state excise + state fuel sales tax only (drops SCETS/local/inspection that FTA added in 2015).
# 2015-2017 rest on FHWA MF-205 (17 cents, rounded) between FTA's 17.1 (2014) and 17.6 (2018): accurate to about 0.2 cents.
FL_STATE = {2015: 17.3, 2016: 17.3, 2017: 17.4, 2018: 17.6, 2019: 18.1, 2020: 18.3, 2021: 18.5, 2022: 19.0,
            2023: 20.2, 2024: 21.0, 2025: 21.5, 2026: 22.0}

def value(a, y):
    if a == "NV": return 23.0, "statutory rate unchanged since 1992 (FHWA MF-121T effective date); FTA fee listing varies"
    if a == "FL" and y in FL_STATE: return FL_STATE[y], "FL state-only rate; SCETS/local/inspection excluded"
    if a == "GA" and y <= 2015: return 7.5, "per-gallon excise; percentage sales tax excluded in all years"
    if a == "NY" and y in NY_PRE2002: return NY_PRE2002[y], "FHWA MF-205 (includes petroleum business tax)"
    if a == "ID" and y in (2004, 2005): return 26.0, "FTA omitted the 1-cent transfer fee it lists in all other years"
    if y in (1999, 2009):
        d = Y1999 if y == 1999 else Y2009
        if a in d: return d[a], "FHWA MF-121T rate in force on January 1"
        p, n = value(a, y - 1)[0], value(a, y + 1)[0]
        if abs(p - n) < 1e-9: return p, "same in FTA charts for the year before and after"
        return p, "FTA value for the year before (change of %.2f cents dated later or undated)" % (n - p)
    if (a, y) in FTA:
        ex, tot = FTA[a, y]
        if a in ("AZ", "CA", "KS", "LA", "MN", "MO", "SC", "SD", "WI", "UT", "IA"): return ex, "FTA chart, excise column"
        if a == "AR": return (ex if y <= 2019 else round(tot - 0.3, 3)), "FTA chart, environmental fee excluded"
        if a == "OK" and y == 2022: return 20.0, "FTA 2023 state book (chart omitted the 1-cent fee)"
        return tot, "FTA chart, total column"
    return round(OLD[a, y] - (DROP_FEE[a](y) if a in DROP_FEE else 0.0), 3), "FTA total (2017) or state revenue agency (2023-2026)"

rows = [(a, y, *value(a, y)) for a in STATES for y in YEARS]
assert len(rows) == 1479 and all(4 < r[2] < 80 for r in rows)
with open(os.path.join(B, "gas_tax_consistent_1998_2026.csv"), "w", newline="") as f:
    w = csv.writer(f); w.writerow(["abb", "year", "gas_tax_cpg", "basis"]); w.writerows(rows)
print("wrote", len(rows))
