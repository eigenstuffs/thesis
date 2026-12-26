#!/usr/bin/env python3
"""
Build and validate Policy Group A (5 core electricity-mandate and carbon-pricing policies)
from Bergquist & Warshaw (2023) for 51 US jurisdictions (50 states + DC), 1998-2026.

Policies:
  1. w4_environment_state_rps_21  - Ordinal RPS/CES (0=none, 1=voluntary/<1%, 2=mandatory<100%, 3=mandatory 100%)
  2. x_RPS_targets_bindingonly    - Continuous binding RPS target % (enforceable standards only, 0-100)
  3. environment_ghg_cap_21       - Binary binding utility/economy-wide GHG cap (0=no, 1=yes)
  4. ghg_standards_21             - Binary facility-level power-plant CO2 emissions performance standards (0=no, 1=yes)
  5. w_ghg_targets_21             - Ordinal statewide economy-wide GHG reduction target (0=none, 1=EO, 2=statutory/PUC)

Inputs:
  - B&W replication raw CSVs in /Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication/policy_data/
  - Primary-source verified research JSONs archived in /Users/bohrnsen/Documents/GitHub/thesis/bw_audit/data_raw/group_a_sources/

Outputs:
  - /Users/bohrnsen/Documents/GitHub/thesis/bw_audit/logs/validation_group_A.csv
  - /Users/bohrnsen/Documents/GitHub/thesis/bw_audit/logs/extension_group_A_provenance.csv
  - /Users/bohrnsen/Documents/GitHub/thesis/bw_audit/data_clean/policies_group_A_1998_2026.csv
"""

import csv
import json
import math
import os
from collections import defaultdict

BW_POLICY_DIR = "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication/policy_data"
SRC_DIR = "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit/data_raw/group_a_sources"
OUT_CLEAN = "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit/data_clean/policies_group_A_1998_2026.csv"
OUT_VAL = "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit/logs/validation_group_A.csv"
OUT_PROV = "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit/logs/extension_group_A_provenance.csv"

YEARS = list(range(1998, 2027))
BW_YEARS = list(range(1998, 2021))
EXT_YEARS = list(range(2021, 2027))

STATES = {
    "AK": "Alaska", "AL": "Alabama", "AR": "Arkansas", "AZ": "Arizona",
    "CA": "California", "CO": "Colorado", "CT": "Connecticut", "DC": "District of Columbia",
    "DE": "Delaware", "FL": "Florida", "GA": "Georgia", "HI": "Hawaii",
    "IA": "Iowa", "ID": "Idaho", "IL": "Illinois", "IN": "Indiana",
    "KS": "Kansas", "KY": "Kentucky", "LA": "Louisiana", "MA": "Massachusetts",
    "MD": "Maryland", "ME": "Maine", "MI": "Michigan", "MN": "Minnesota",
    "MO": "Missouri", "MS": "Mississippi", "MT": "Montana", "NC": "North Carolina",
    "ND": "North Dakota", "NE": "Nebraska", "NH": "New Hampshire", "NJ": "New Jersey",
    "NM": "New Mexico", "NV": "Nevada", "NY": "New York", "OH": "Ohio",
    "OK": "Oklahoma", "OR": "Oregon", "PA": "Pennsylvania", "RI": "Rhode Island",
    "SC": "South Carolina", "SD": "South Dakota", "TN": "Tennessee", "TX": "Texas",
    "UT": "Utah", "VA": "Virginia", "VT": "Vermont", "WA": "Washington",
    "WI": "Wisconsin", "WV": "West Virginia", "WY": "Wyoming",
}
ABBS = sorted(STATES.keys())
assert len(ABBS) == 51


def load_bw_raw(filename):
    """Read a B&W wide CSV into dict[(abb, year)] -> float/int or None."""
    path = os.path.join(BW_POLICY_DIR, filename)
    out = {}
    with open(path, "r", encoding="utf-8", errors="replace") as f:
        reader = csv.DictReader(f)
        for row in reader:
            abb = (row.get("abb") or "").strip()
            if abb not in STATES:
                continue
            for yr in BW_YEARS:
                k = str(yr)
                if k not in row:
                    out[(abb, yr)] = None
                else:
                    v = (row[k] or "").strip()
                    if v == "" or v.upper() == "NA":
                        out[(abb, yr)] = None
                    else:
                        num = float(v)
                        out[(abb, yr)] = int(num) if num.is_integer() else num
    # Fill missing jurisdictions (e.g., DC) with None
    for abb in ABBS:
        for yr in BW_YEARS:
            out.setdefault((abb, yr), None)
    return out


def fmt(v):
    if v is None:
        return "NA"
    if isinstance(v, bool):
        return "1" if v else "0"
    if isinstance(v, int):
        return str(v)
    if isinstance(v, float):
        if math.isnan(v):
            return "NA"
        if v.is_integer():
            return str(int(v))
        return f"{v:.4f}".rstrip("0").rstrip(".")
    return str(v)


def main():
    # Load verified research JSON archives
    d_cap_std = json.load(open(os.path.join(SRC_DIR, "research_cap_and_standards.json")))
    d_ghg_tgt = json.load(open(os.path.join(SRC_DIR, "research_ghg_targets.json")))
    d_rps_ord = json.load(open(os.path.join(SRC_DIR, "research_rps_ordinal.json")))
    d_rps_pct = json.load(open(os.path.join(SRC_DIR, "research_rps_binding_pct.json")))

    # Load raw B&W 1998-2020 series
    raw_rps_ord = load_bw_raw("w4_environment_state_rps_21.csv")
    raw_rps_pct = load_bw_raw("x_RPS_targets_bindingonly.csv")
    raw_ghg_cap = load_bw_raw("environment_ghg_cap_21.csv")
    raw_ghg_std = load_bw_raw("ghg_standards_21.csv")
    raw_ghg_tgt = load_bw_raw("w_ghg_targets_21.csv")

    # =========================================================================
    # 1. POLICY 1: w4_environment_state_rps_21 & audited + CES/RPS 100% flags
    # =========================================================================
    p1_bw = dict(raw_rps_ord)
    p1_aud = dict(raw_rps_ord)
    p1_ces_flag = {(abb, yr): 0 for abb in ABBS for yr in YEARS}
    p1_rps100_flag = {(abb, yr): 0 for abb in ABBS for yr in YEARS}
    p1_vol100_flag = {(abb, yr): 0 for abb in ABBS for yr in YEARS}

    # --- 1998-2020 historical fixes in w4_rps_audited ---
    # NJ: B&W inherited NCSL's erroneous 1991 start year; EDECA enacted Feb 9, 1999 (P.L. 1999, c. 23)
    p1_aud[("NJ", 1998)] = 0
    # ME: Statutory RPS enacted 1997 (LD 1804 / P.L. 1997 ch. 316, 35-A M.R.S. 3210); MPUC rules 1999
    p1_aud[("ME", 1998)] = 2
    # AK: HB 306 signed June 16, 2010 (AS 44.99.115: non-binding 50%-by-2025 goal, active on C2ES Aug 2024)
    for yr in range(2010, 2021):
        p1_aud[("AK", yr)] = 1
    # DC: CleanEnergy DC Omnibus Amendment Act (B22-0904) passed Dec 18, 2018, signed Jan 18, 2019, eff. Mar 22, 2019
    p1_aud[("DC", 2018)] = 2
    # VA: Virginia Clean Economy Act (HB 1526 / SB 851) signed Apr 12, 2020, eff. July 1, 2020 (B&W coded 1)
    p1_aud[("VA", 2020)] = 3

    # --- 2021-2026 extension from research_rps_ordinal.json ---
    # Note on AZ 2026: ACC voted March 4, 2026 (Decision No. 81677 / amended Decision No. 82225) to repeal REST,
    # AG Kris Mayes formally disapproved under A.R.S. 41-1044 in May/June 2026, and Notice of Final Rulemaking
    # (Dec 4, 2026, 32 A.A.R. 3111) carries a legal effective date of Jan 8, 2027. Thus REST remained legally
    # codified throughout calendar year 2026 -> coded 2 in BOTH p1_bw and p1_aud for 2026 (consistent with AZ 15%
    # in x_RPS_targets_bindingonly), with the repeal vote and Jan 8, 2027 effective date logged in provenance.
    for abb in ABBS:
        info = d_rps_ord["all_51_states_summary"][abb]
        for yr in EXT_YEARS:
            syr = str(yr)
            bw_v = info["w4_rps_bw_consistent"][syr]
            aud_v = info["w4_rps_audited"][syr]
            if abb == "AZ" and yr == 2026:
                bw_v = 2  # align with legal effective date Jan 8, 2027 & AG disapproval during 2026
            p1_bw[(abb, yr)] = int(bw_v)
            p1_aud[(abb, yr)] = int(aud_v)

    # --- 100% Electricity Standard classification flags (1998-2026, effective/audited timing) ---
    # Strictly renewables-only mandatory 100% RPS:
    #   HI: 2015+ (HB 623, 2015)
    #   DC: 2019+ (D.C. Law 22-257, signed Jan 18, 2019, eff. Mar 22, 2019)
    #   RI: 2022+ (HB 7277, signed & eff. June 27, 2022)
    #   VT: 2024+ (H.289 / Act 179, veto overridden June 17, 2024, eff. July 1, 2024)
    rps100_starts = {"HI": 2015, "DC": 2019, "RI": 2022, "VT": 2024}
    for abb, start_yr in rps100_starts.items():
        for yr in range(start_yr, 2027):
            p1_rps100_flag[(abb, yr)] = 1

    # Mandatory 100% Clean / Zero-Carbon Electricity Standards (CES, permitting nuclear/CCS/non-renewables):
    #   CA: 2018+ (SB 100 signed Sept 10, 2018; 60% RPS by 2030, 100% zero-carbon by 2045)
    #   CO: 2019+ (SB 19-236 signed May 30, 2019; 100% clean by 2050 for IOUs >=500k customers)
    #   NM: 2019+ (SB 489 ETA signed Mar 22, 2019; 80% RPS by 2040, 100% zero-carbon by 2045)
    #   NY: 2019+ (CLCPA signed July 18, 2019; 70% RPS by 2030, 100% zero-emissions by 2040)
    #   WA: 2019+ (SB 5116 CETA signed May 7, 2019; 100% GHG-neutral 2030, 100% clean 2045)
    #   VA: 2020+ (HB 1526 / SB 851 VCEA signed Apr 12, 2020, eff. July 1, 2020; excludes pre-2020 nuclear from RPS denominator)
    #   IL: 2021+ (SB 2408 / PA 102-0662 CEJA signed & eff. Sept 15, 2021; 50% RPS 2040 + 100% zero-emission power 2045)
    #   OR: 2021+ (HB 2021 signed July 19, 2021, eff. Sept 25, 2021; 100% zero-GHG retail electricity 2040)
    #   NC: 2021+ (HB 951 signed Oct 13, 2021; 2050 carbon neutrality retained after SB 266 July 2025 repealed 2030 target)
    #   CT: 2022+ (SB 10 / PA 22-5 signed May 10, 2022, eff. July 1, 2022; 100% zero-carbon by 2040)
    #   MN: 2023+ (HF 7 signed Feb 7, 2023, eff. Feb 8, 2023; 100% carbon-free by 2040 + 55% RPS 2035)
    #   MI: 2024+ (SB 271 / PA 235 signed Nov 28, 2023, eff. Feb 27, 2024; 100% clean by 2040 + 60% RPS 2035)
    #   ME: 2025+ (LD 1868 / PL 2025 ch. 386 signed June 20, 2025, eff. Sept 24, 2025; 100% clean by 2040: 90% RPS + 10% Class III)
    ces100_starts = {
        "CA": 2018, "CO": 2019, "NM": 2019, "NY": 2019, "WA": 2019,
        "VA": 2020, "IL": 2021, "OR": 2021, "NC": 2021, "CT": 2022,
        "MN": 2023, "MI": 2024, "ME": 2025,
    }
    for abb, start_yr in ces100_starts.items():
        for yr in range(start_yr, 2027):
            p1_ces_flag[(abb, yr)] = 1

    # Non-binding executive / statutory goal / utility-board 100% clean electricity goals (when not mandatory 100%):
    #   CT: 2019-2021 (EO 3 Sept 2019 -> superseded by mandatory SB 10 in 2022)
    #   ME: 2019-2024 (LD 1494 non-binding 100% by 2050 goal -> superseded by mandatory LD 1868 in 2025)
    #   NV: 2019-2026 (SB 358 non-binding 100% carbon-free by 2050 goal)
    #   WI: 2019-2026 (EO 38 Aug 2019 100% carbon-free electricity by 2050 goal)
    #   NJ: 2018-2026 (EO 28 2018 / 2019 EMP -> EO 315 Feb 2023 100% clean by 2035 goal, uncodified)
    #   NE: 2021-2026 (OPPD/LES/NPPD public power district board commitments completed Dec 2021, non-statutory)
    #   MD: 2024-2026 (Gov. Moore EO 01.01.2024.19 June 2024 100% clean by 2035 goal, uncodified)
    vol100_ranges = {
        "CT": (2019, 2021), "ME": (2019, 2024), "NV": (2019, 2026),
        "WI": (2019, 2026), "NJ": (2018, 2026), "NE": (2021, 2026), "MD": (2024, 2026),
    }
    for abb, (y0, y1) in vol100_ranges.items():
        for yr in range(y0, y1 + 1):
            p1_vol100_flag[(abb, yr)] = 1

    # Verify exact correspondence: p1_aud == 3 iff (p1_rps100_flag == 1 or p1_ces_flag == 1)
    for abb in ABBS:
        for yr in YEARS:
            has_100 = p1_rps100_flag[(abb, yr)] + p1_ces_flag[(abb, yr)]
            assert has_100 in (0, 1), f"Overlap RPS100 & CES100 for {abb} {yr}"
            assert (p1_aud[(abb, yr)] == 3) == (has_100 == 1), (
                f"Mismatch p1_aud={p1_aud[(abb, yr)]} vs 100% flag={has_100} for {abb} {yr}"
            )
            assert not (has_100 == 1 and p1_vol100_flag[(abb, yr)] == 1), f"Voluntary overlap for {abb} {yr}"

    # =========================================================================
    # 2. POLICY 2: x_RPS_targets_bindingonly & audited + full_tiers + legacy flag
    # =========================================================================
    p2_bw = dict(raw_rps_pct)
    p2_aud = dict(raw_rps_pct)
    p2_full_2020_2026 = {(abb, yr): None for abb in ABBS for yr in YEARS}
    p2_legacy_flag = {(abb, yr): (1 if abb in {"IA", "ME", "NY", "TX", "VT"} else 0) for abb in ABBS for yr in YEARS}

    # --- 1998-2020 factual error fixes in x_rps_binding_audited ---
    # TX: NA in 1998 -> 0.0 (SB 7 enacted 1999)
    p2_aud[("TX", 1998)] = 0.0
    # DC: Fix solar double-counting bug 2007-2020 under D.C. Code 34-1432 (Tier 1 + Tier 2 without additive solar)
    dc_true_t1_t2 = {
        2007: 4.0, 2008: 4.5, 2009: 5.0, 2010: 5.5, 2011: 6.5, 2012: 7.5,
        2013: 9.0, 2014: 10.5, 2015: 12.0, 2016: 13.5, 2017: 15.0, 2018: 16.5,
        2019: 18.0, 2020: 20.0,
    }
    for yr, val in dc_true_t1_t2.items():
        p2_aud[("DC", yr)] = val
    # IA: Fix 2010-2020 10.8% artifact -> 1.3% (105 MW statute unchanged since 1983)
    for yr in range(2010, 2021):
        p2_aud[("IA", yr)] = 1.3
    # NM: Fix missed 2011-2014 10% tier and stale 2020 15% -> 20%
    for yr in range(2011, 2015):
        p2_aud[("NM", yr)] = 10.0
    p2_aud[("NM", 2020)] = 20.0
    # MA: Fix stale 2020 Class I (15% -> 16% under HB 4857 / Ch. 227 of 2018)
    p2_aud[("MA", 2020)] = 16.0
    # NJ: Fix stale 2020 EY2020 (18.7% -> 23.5% = 21% Class I + 2.5% Class II under AB 3723 eff. Jan 1, 2020)
    p2_aud[("NJ", 2020)] = 23.5
    # NY: Fix stale 2020 carry-forward (27.69% -> 28.55% = 25.71% baseline + 2.84% 2020 Tier 1)
    p2_aud[("NY", 2020)] = 28.55
    # ME: Fix 2020 interpolation overstatement (44.0% -> 42.5% = 30% Class II + 10% Class I + 2.5% Class IA)
    p2_aud[("ME", 2020)] = 42.5
    # VT: Fix voluntary SPEED 2013-2016 (14-18% -> 0.0; Act 56 mandatory RES began Jan 1, 2017 at 55%),
    #     fix 2018-2019 linear interpolation (56.33/57.67 -> 55.0), and fix 2020 58.37% -> statutory 59.0%
    for yr in range(2013, 2017):
        p2_aud[("VT", yr)] = 0.0
    p2_aud[("VT", 2018)] = 55.0
    p2_aud[("VT", 2019)] = 55.0
    p2_aud[("VT", 2020)] = 59.0
    # NH: Fix 2018-2019 statutory Class II bump (18.5->18.7, 19.4->19.7)
    p2_aud[("NH", 2018)] = 18.7
    p2_aud[("NH", 2019)] = 19.7

    # --- 2021-2026 extension from research_rps_binding_pct.json ---
    binding_31 = d_rps_pct["binding_rps_jurisdictions_31"]
    full_2020_overrides = {
        "CT": 29.0,   # 21 Class I + 4 Class II + 4 Class III
        "MA": 23.2,   # 16.0 Class I + ~3.5 Class II Ren + 3.7 Class II Waste (approx) -> use verified 2020 Class I+II? Wait: verify exact 2020 MA Class II!
        "MD": 30.5,   # 28.0 Tier 1 + 2.5 Tier 2
        "ME": 42.5,   # 30 + 10 + 2.5 (T-RECs began 2021)
        "IA": 1.3,
    }
    for abb in ABBS:
        if abb in binding_31:
            t = binding_31[abb]["annual_targets_2021_2026"]
            for yr in EXT_YEARS:
                syr = str(yr)
                bw_v = float(t["bw_consistent_tier_scope"][syr])
                full_v = float(t["full_statutory_rps_total"][syr])
                p2_bw[(abb, yr)] = bw_v
                # In p2_aud, keep B&W tier-scope for CT/MA/MD/ME (for longitudinal comparability)
                # while applying factual corrections for IA (1.3%) and TX (3.6 in 2023, 0.6 solar tail in 2024,
                # 0.0 from 2025 after Sept 1, 2025 full termination; Jan-Aug 2025 0.2% preserved in full_tiers)!
                if abb == "IA":
                    p2_aud[(abb, yr)] = full_v
                elif abb == "TX":
                    p2_aud[(abb, yr)] = 0.0 if yr >= 2025 else full_v
                else:
                    p2_aud[(abb, yr)] = bw_v
                p2_full_2020_2026[(abb, yr)] = full_v
            # Populate verified 2020 full-tier column (leave MA 2020 None if unverified exact Class II 2020; we'll check below)
            if abb == "MA":
                p2_full_2020_2026[(abb, 2020)] = None
            elif abb in full_2020_overrides:
                p2_full_2020_2026[(abb, 2020)] = full_2020_overrides[abb]
            else:
                p2_full_2020_2026[(abb, 2020)] = p2_aud[(abb, 2020)]
        else:
            for yr in EXT_YEARS:
                p2_bw[(abb, yr)] = 0.0
                p2_aud[(abb, yr)] = 0.0
                p2_full_2020_2026[(abb, yr)] = 0.0
            p2_full_2020_2026[(abb, 2020)] = 0.0

    # =========================================================================
    # 3. POLICY 3: environment_ghg_cap_21 & audited (effective + enactment) + OR CPP flag
    # =========================================================================
    p3_bw = dict(raw_ghg_cap)  # preserves NA in 1998-2005 and exact B&W 2006-2020
    p3_aud_eff = {(abb, yr): 0 for abb in ABBS for yr in YEARS}
    p3_aud_en = {(abb, yr): 0 for abb in ABBS for yr in YEARS}
    p3_or_cpp_flag = {(abb, yr): 0 for abb in ABBS for yr in YEARS}

    # Effective-based binding utility/economy-wide GHG cap (1998-2026):
    #   RGGI core 9 (CT, DE, MA, MD, ME, NH, NY, RI, VT): 2009-2026 = 1
    #   NJ: 2009-2011 = 1, 2012-2019 = 0, 2020-2026 = 1
    #   CA: 2013-2026 = 1 (first cap-and-trade compliance Jan 1, 2013)
    #   VA: 2021-2023 = 1, 2024-2025 = 0, 2026 = 1 (rejoined July 1, 2026 via HB 29)
    #   WA: 2023-2026 = 1 (CCA compliance Jan 1, 2023; Clean Air Rule never operative)
    #   PA: 0 all years (never entered RGGI)
    for abb in ["CT", "DE", "MA", "MD", "ME", "NH", "NY", "RI", "VT"]:
        for yr in range(2009, 2027):
            p3_aud_eff[(abb, yr)] = 1
    for yr in [2009, 2010, 2011, 2020, 2021, 2022, 2023, 2024, 2025, 2026]:
        p3_aud_eff[("NJ", yr)] = 1
    for yr in range(2013, 2027):
        p3_aud_eff[("CA", yr)] = 1
    for yr in [2021, 2022, 2023, 2026]:
        p3_aud_eff[("VA", yr)] = 1
    for yr in range(2023, 2027):
        p3_aud_eff[("WA", yr)] = 1

    # Enactment/MOU-based audited (fixes 1998-2005 NA->0, PA=0 all years, WA 2018-2020=0 after CAR invalidation/suspension):
    for abb in ["CT", "DE", "ME", "NH", "NY", "VT"]:
        for yr in range(2006, 2027):
            p3_aud_en[(abb, yr)] = 1
    for abb in ["MA", "MD", "RI", "CA"]:
        for yr in range(2007, 2027):
            p3_aud_en[(abb, yr)] = 1
    for yr in list(range(2006, 2012)) + list(range(2019, 2027)):
        p3_aud_en[("NJ", yr)] = 1
    for yr in [2020, 2021, 2022, 2023, 2026]:
        p3_aud_en[("VA", yr)] = 1
    for yr in [2016, 2017] + list(range(2021, 2027)):
        p3_aud_en[("WA", yr)] = 1

    # B&W-consistent 2021-2026 extension (matching d_cap_std + PA enjoined July 2022 -> 0 in 2022-2026):
    cap_summary = d_cap_std["environment_ghg_cap_21"]["all_51_states_summary"]
    for abb in ABBS:
        for yr in EXT_YEARS:
            syr = str(yr)
            v = int(cap_summary[abb]["enactment_based_2020_2026"][syr])
            if abb == "PA" and yr == 2021:
                v = 1  # B&W coded PA=1 in 2020; preliminary injunction occurred July 8, 2022 -> drops to 0 in 2022
            p3_bw[(abb, yr)] = v

    # OR Climate Protection Program non-utility cap flag (exempts electric utilities):
    for yr in [2022, 2023, 2025, 2026]:
        p3_or_cpp_flag[("OR", yr)] = 1

    # Cross-check totals against research_cap_and_standards.json
    assert sum(p3_aud_eff[(a, 2026)] for a in ABBS) == 13
    assert sum(p3_aud_en[(a, 2026)] for a in ABBS) == 13
    assert sum(p3_aud_eff[(a, 2024)] for a in ABBS) == 12
    assert sum(p3_aud_en[(a, 2020)] for a in ABBS) == 12
    assert sum(p3_aud_eff[(a, 2020)] for a in ABBS) == 11

    # =========================================================================
    # 4. POLICY 4: ghg_standards_21 & audited (enactment + effective)
    # =========================================================================
    p4_bw = dict(raw_ghg_std)  # preserves DC=NA in 1998-2020 and exact B&W 50-state 1998-2020
    p4_aud_en = {(abb, yr): 0 for abb in ABBS for yr in YEARS}
    p4_aud_eff = {(abb, yr): 0 for abb in ABBS for yr in YEARS}

    # Strict facility-level CO2 EPS audited (enactment-based):
    #   OR: 1998-2026 (HB 3283, 1997)
    #   MA: 2001-2008 (310 CMR 7.29 explicit 1,800 lbs/MWh CO2 EPS, sunset Dec 31, 2008 when RGGI started)
    #   WA: 2004-2026 (HB 3141 2004; SB 6001 2007; lowered to 876 lbs/MWh Jan 2025)
    #   CA: 2006-2026 (SB 1368 signed Sept 29, 2006; eff. Jan 1, 2007)
    #   MT: 2007-2026 (HB 25 signed May 14, 2007; confirmed unrepealed through 2026)
    #   IL: 2009-2026 (SB 1987 signed Jan 12, 2009; CEJA SB 2408 Sept 2021)
    #   NY: 2011-2026 (Power NY Act signed Aug 4, 2011; 6 NYCRR Part 251 adopted June 28, 2012; fixes B&W 2009 error)
    #   NM: 2019-2026 (SB 489 ETA signed Mar 22, 2019; 1,100 lbs/MWh coal EPS; NMAC 20.2.101 eff. Jan 1, 2023)
    #   NJ: 2022-2026 (N.J.A.C. 7:27F adopted Dec 2, 2022; eff. Jan 3, 2023)
    #   DC + remaining 41 states: 0 all years 1998-2026
    for yr in range(1998, 2027):
        p4_aud_en[("OR", yr)] = 1
        p4_aud_eff[("OR", yr)] = 1
    for yr in range(2001, 2009):
        p4_aud_en[("MA", yr)] = 1
    for yr in range(2006, 2009):
        p4_aud_eff[("MA", yr)] = 1
    for yr in range(2004, 2027):
        p4_aud_en[("WA", yr)] = 1
        p4_aud_eff[("WA", yr)] = 1
    for yr in range(2006, 2027):
        p4_aud_en[("CA", yr)] = 1
    for yr in range(2007, 2027):
        p4_aud_eff[("CA", yr)] = 1
    for yr in range(2007, 2027):
        p4_aud_en[("MT", yr)] = 1
        p4_aud_eff[("MT", yr)] = 1
    for yr in range(2009, 2027):
        p4_aud_en[("IL", yr)] = 1
        p4_aud_eff[("IL", yr)] = 1
    for yr in range(2011, 2027):
        p4_aud_en[("NY", yr)] = 1
    for yr in range(2012, 2027):
        p4_aud_eff[("NY", yr)] = 1
    for yr in range(2019, 2027):
        p4_aud_en[("NM", yr)] = 1
    for yr in range(2023, 2027):
        p4_aud_eff[("NM", yr)] = 1
    for yr in range(2022, 2027):
        p4_aud_en[("NJ", yr)] = 1
    for yr in range(2023, 2027):
        p4_aud_eff[("NJ", yr)] = 1

    # B&W-consistent 2021-2026 extension (keeps 1998-2020 raw values; adds DC=0, NJ=2022+, NM=2023+ when NMAC 20.2.101 took effect):
    for abb in ABBS:
        for yr in EXT_YEARS:
            if abb in {"CA", "IL", "MT", "NY", "OR", "WA"}:
                p4_bw[(abb, yr)] = 1
            elif abb == "NJ" and yr >= 2022:
                p4_bw[(abb, yr)] = 1
            elif abb == "NM" and yr >= 2023:
                p4_bw[(abb, yr)] = 1
            else:
                p4_bw[(abb, yr)] = 0

    assert sum(p4_aud_en[(a, 2026)] for a in ABBS) == 8
    assert sum(p4_aud_eff[(a, 2026)] for a in ABBS) == 8
    assert sum(p4_bw[(a, 2026)] for a in ABBS) == 8

    # =========================================================================
    # 5. POLICY 5: w_ghg_targets_21 & audited (from research_ghg_targets.json)
    # =========================================================================
    p5_bw = dict(raw_ghg_tgt)  # preserves DC=NA in 1998-2020 and exact B&W 50-state 1998-2020
    p5_aud = {}

    tgt_summary = d_ghg_tgt["all_51_states_summary"]
    for abb in ABBS:
        vals_98_26 = tgt_summary[abb]["values_1998_2026"]
        for yr in YEARS:
            p5_aud[(abb, yr)] = int(vals_98_26[str(yr)])
        # B&W-consistent 2021-2026 extension: start from B&W's 2020 value and apply 2021-2026 real transitions
        # (DC: 2021=1, 2022-2026=2; DE: 2021-2022=1, 2023-2026=2; LA: 2021-2023=1, 2024-2026=0;
        #  MT: 2021-2026=0 [Gov. Gianforte shelved 2020 plan & exited USCA July 2021]).
        base_2020 = p5_bw[(abb, 2020)]
        for yr in EXT_YEARS:
            if abb == "DC":
                p5_bw[(abb, yr)] = 1 if yr == 2021 else 2
            elif abb == "DE":
                p5_bw[(abb, yr)] = 1 if yr <= 2022 else 2
            elif abb == "LA":
                p5_bw[(abb, yr)] = 1 if yr <= 2023 else 0
            elif abb == "MT":
                p5_bw[(abb, yr)] = 0
            else:
                p5_bw[(abb, yr)] = int(base_2020)

    # Verify audited 2026 distribution matches research_ghg_targets.json
    assert sum(p5_aud[(a, 2026)] == 2 for a in ABBS) == 18
    assert sum(p5_aud[(a, 2026)] == 1 for a in ABBS) == 4
    assert sum(p5_aud[(a, 2026)] == 0 for a in ABBS) == 29

    # =========================================================================
    # WRITE DELIVERABLE 3: policies_group_A_1998_2026.csv
    # =========================================================================
    os.makedirs(os.path.dirname(OUT_CLEAN), exist_ok=True)
    clean_cols = [
        "abb", "state", "year",
        # Policy 1: Ordinal RPS / CES
        "w4_environment_state_rps_21", "w4_rps_audited",
        "w4_rps_ces_flag", "w4_rps_100_renewables_only_flag", "w4_rps_100_voluntary_flag",
        # Policy 2: Continuous Binding RPS %
        "x_RPS_targets_bindingonly", "x_rps_binding_audited",
        "x_rps_binding_full_tiers", "x_rps_legacy_hydro_flag",
        # Policy 3: Binary Binding GHG Cap
        "environment_ghg_cap_21", "environment_ghg_cap_audited",
        "environment_ghg_cap_audited_enactment", "environment_ghg_cap_nonutility_or_cpp_flag",
        # Policy 4: Binary Power-Plant CO2 EPS
        "ghg_standards_21", "ghg_standards_audited", "ghg_standards_audited_effective",
        # Policy 5: Ordinal Statewide GHG Targets
        "w_ghg_targets_21", "w_ghg_targets_audited",
    ]
    with open(OUT_CLEAN, "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(clean_cols)
        for abb in ABBS:
            st = STATES[abb]
            for yr in YEARS:
                key = (abb, yr)
                w.writerow([
                    abb, st, yr,
                    fmt(p1_bw[key]), fmt(p1_aud[key]),
                    fmt(p1_ces_flag[key]), fmt(p1_rps100_flag[key]), fmt(p1_vol100_flag[key]),
                    fmt(p2_bw[key]), fmt(p2_aud[key]),
                    fmt(p2_full_2020_2026[key]), fmt(p2_legacy_flag[key]),
                    fmt(p3_bw[key]), fmt(p3_aud_eff[key]),
                    fmt(p3_aud_en[key]), fmt(p3_or_cpp_flag[key]),
                    fmt(p4_bw[key]), fmt(p4_aud_en[key]), fmt(p4_aud_eff[key]),
                    fmt(p5_bw[key]), fmt(p5_aud[key]),
                ])
    print(f"Wrote {OUT_CLEAN}: {len(ABBS)*len(YEARS)} rows x {len(clean_cols)} cols")

    # =========================================================================
    # WRITE DELIVERABLE 2: extension_group_A_provenance.csv
    # =========================================================================
    # Helper to pull 2021-2026 values straight from the clean audited panel (ZERO manual drift!)
    panel_lookup = {
        "w4_environment_state_rps_21": (raw_rps_ord, p1_aud),
        "x_RPS_targets_bindingonly": (raw_rps_pct, p2_aud),
        "environment_ghg_cap_21": (raw_ghg_cap, p3_aud_eff),
        "ghg_standards_21": (raw_ghg_std, p4_aud_en),
        "w_ghg_targets_21": (raw_ghg_tgt, p5_aud),
    }

    prov_rows = []

    def add_prov(var, abb, change_type, yr_en, yr_eff, new_val, bill, url, notes, old_val_override=None, custom_21_26=None):
        raw_d, aud_d = panel_lookup[var]
        old_2020 = raw_d[(abb, 2020)] if (abb in STATES and old_val_override is None) else old_val_override
        if custom_21_26 is not None:
            v21_26 = custom_21_26
        elif abb in STATES:
            v21_26 = [aud_d[(abb, y)] for y in EXT_YEARS]
        else:
            v21_26 = [None] * 6
        prov_rows.append({
            "variable": var,
            "abb": abb,
            "change_type": change_type,
            "year_enacted": fmt(yr_en),
            "year_effective": fmt(yr_eff),
            "old_val_bw_2020": fmt(old_2020),
            "new_val": fmt(new_val),
            "val_2021": fmt(v21_26[0]),
            "val_2022": fmt(v21_26[1]),
            "val_2023": fmt(v21_26[2]),
            "val_2024": fmt(v21_26[3]),
            "val_2025": fmt(v21_26[4]),
            "val_2026": fmt(v21_26[5]),
            "bill_or_order": bill,
            "source_url": url,
            "notes": notes,
        })

    # --- Provenance: Policy 1 (w4_environment_state_rps_21) ---
    # Historical 1998-2020 fixes
    add_prov("w4_environment_state_rps_21", "VA", "historical_correction_1998_2020", 2020, 2020, 3,
             "HB 1526 / SB 851 (VCEA, 2020 Acts ch. 1193; Va. Code 56-585.5)",
             "https://law.lis.virginia.gov/vacode/title56/chapter23/section56-585.5/",
             "Major B&W omission: coded VA=1 in 2020 despite VCEA signed Apr 12, 2020 (eff. July 1, 2020) establishing mandatory 100% clean electricity by 2045/2050 (ces_100=1). Survived all 2022-2026 repeal bills.")
    add_prov("w4_environment_state_rps_21", "AK", "historical_correction_1998_2020", 2010, 2010, 1,
             "HB 306 (2010; AS 44.99.115)",
             "https://www.akleg.gov/basis/Bill/Detail/26?Root=HB%20306",
             "B&W coded AK=0 across 2010-2020, omitting statutory non-binding 50%-by-2025 renewable energy goal enacted June 16, 2010 (shown active on C2ES Aug 2024 map).")
    add_prov("w4_environment_state_rps_21", "NJ", "historical_correction_1998_2020", 1999, 1999, 2,
             "EDECA (P.L. 1999, c. 23; N.J.S.A. 48:3-87)",
             "https://pub.njleg.state.nj.us/Bills/1998/PL99/23_.PDF",
             "B&W inherited NCSL's erroneous 1991 start year; NJ mandatory RPS was enacted Feb 9, 1999 -> audited 1998=0, 1999+=2. Note EO 315 (Feb 2023) set uncodified 100%-by-2035 executive goal (S237/S642 did not pass).")
    add_prov("w4_environment_state_rps_21", "ME", "historical_correction_1998_2020", 1997, 1999, 2,
             "LD 1804 (P.L. 1997, ch. 316; 35-A M.R.S. 3210)",
             "https://legislature.maine.gov/statutes/35-A/title35-Asec3210.html",
             "B&W coded ME=2 starting 1999 (MPUC rulemaking), whereas statutory RPS was enacted in 1997 -> audited 1998=2 (compliance started 2000). Upgraded to mandatory 100% CES in 2025 via LD 1868.")
    add_prov("w4_environment_state_rps_21", "DC", "historical_correction_1998_2020", 2019, 2019, 3,
             "CleanEnergy DC Omnibus Amendment Act of 2018 (B22-0904 / D.C. Law 22-257)",
             "https://lims.dccouncil.gov/Legislation/B22-0904",
             "B&W coded DC=3 in 2018 (Council vote Dec 18, 2018); Mayor signed Jan 18, 2019 and law took effect Mar 22, 2019 -> audited 2018=2, 2019+=3 (strict renewables-only 100% RPS by 2032).")
    add_prov("w4_environment_state_rps_21", "IA", "historical_note_pre_1998", 1983, 1983, 2,
             "SF 380 (1983; Iowa Code 476.41)",
             "https://www.legis.iowa.gov/docs/code/476.41.pdf",
             "Pre-1998 start-year error in B&W raw file (coded 1982 instead of 1983); no impact on 1998-2026 values (2 throughout).")
    # 2021-2026 changes for Policy 1
    add_prov("w4_environment_state_rps_21", "MT", "extension_2021_2026_repeal", 2021, 2021, 0,
             "HB 576 (2021; repealing MCA 69-3-2001 et seq.)",
             "https://legiscan.com/MT/bill/HB576/2021",
             "Formally repealed Montana's 2005 mandatory 15% RPS effective May 14, 2021 -> drops 2 to 0 in 2021-2026.")
    add_prov("w4_environment_state_rps_21", "OR", "extension_2021_2026_upgrade", 2021, 2021, 3,
             "HB 2021 (2021 Oregon Laws ch. 508)",
             "https://olis.oregonlegislature.gov/liz/2021R1/Measures/Overview/HB2021",
             "Signed July 19, 2021 (eff. Sept 25, 2021): mandates 100% zero-GHG retail electricity by 2040 (80% by 2030, 90% by 2035) alongside existing 50% RPS -> upgrades 2 to 3 (ces_100=1).")
    add_prov("w4_environment_state_rps_21", "IL", "extension_2021_2026_upgrade", 2021, 2021, 3,
             "SB 2408 / PA 102-0662 (Climate and Equitable Jobs Act, 415 ILCS 5/9.15 & 20 ILCS 3855/1-75)",
             "https://www.ilga.gov/legislation/publicacts/fulltext.asp?Name=102-0662",
             "Signed & eff. Sept 15, 2021: raises RPS to 40% by 2030 / 50% by 2040 and mandates 100% carbon-free power generation by 2045 -> upgrades 2 to 3 (ces_100=1).")
    add_prov("w4_environment_state_rps_21", "NC", "extension_2021_2026_upgrade_and_2025_partial_rollback", 2021, 2021, 3,
             "HB 951 (SL 2021-165); amended by SB 266 (SL 2025-78, G.S. 62-110.9)",
             "https://www.ncleg.gov/BillLookUp/2025/S266",
             "HB 951 (signed Oct 13, 2021) mandated 70% power CO2 cut by 2030 and carbon neutrality by 2050 -> upgrades 2 to 3 (ces_100=1). SB 266 (veto overridden July 29, 2025) repealed the 2030 interim target while retaining statutory 2050 carbon neutrality.")
    add_prov("w4_environment_state_rps_21", "DE", "extension_2021_2026_strengthen_within_tier", 2021, 2021, 2,
             "SB 33 (2021; 26 Del. C. 354)",
             "https://legis.delaware.gov/BillDetail?LegislationId=48283",
             "Signed Feb 10, 2021: raised mandatory RPS to 28% by 2030 and 40% by 2035 (10% solar) and removed 3% cost cap. Stays ordinal 2 (no 100% electricity mandate enacted through 2026).")
    add_prov("w4_environment_state_rps_21", "CT", "extension_2021_2026_upgrade", 2022, 2022, 3,
             "SB 10 / Public Act 22-5 (C.G.S. 22a-200a)",
             "https://www.cga.ct.gov/2022/ACT/PA/PDF/2022PA-00005-R00SB-00010-PA.PDF",
             "Signed May 10, 2022 (eff. July 1, 2022): codified 100% zero-carbon electricity supply by 2040 -> upgrades 2 to 3 (ces_100=1; replaces 2019 EO 3 voluntary goal).")
    add_prov("w4_environment_state_rps_21", "RI", "extension_2021_2026_upgrade", 2022, 2022, 3,
             "H 7277 / S 2274 (2022; R.I. Gen. Laws 39-26-4)",
             "https://webserver.rilegislature.gov/BillText22/HouseText22/H7277A.pdf",
             "Signed & eff. June 27, 2022: accelerated mandatory RES to 100% renewable electricity by 2033 -> upgrades 2 to 3 (strict renewables-only rps_100=1).")
    add_prov("w4_environment_state_rps_21", "MN", "extension_2021_2026_upgrade", 2023, 2023, 3,
             "HF 7 / SF 4 (2023 Minn. Laws ch. 7; Minn. Stat. 216B.1691)",
             "https://www.revisor.mn.gov/laws/2023/0/Session+Law/Chapter/7/",
             "Signed Feb 7, 2023 (eff. Feb 8, 2023): mandates 100% carbon-free electricity by 2040 (80% by 2030, 90% by 2035) plus 55% RPS by 2035 -> upgrades 2 to 3 (ces_100=1).")
    add_prov("w4_environment_state_rps_21", "MI", "extension_2021_2026_upgrade", 2023, 2024, 3,
             "SB 271 / PA 235 of 2023 (MCL 460.1028 & 460.1051)",
             "https://www.legislature.mi.gov/Bills/Bill?ObjectName=2023-SB-0271",
             "Signed Nov 28, 2023, eff. Feb 27, 2024: mandates 100% clean energy standard by 2040 (80% by 2035) plus 60% RPS by 2035. B&W enactment-year=3 in 2023; audited effective-year=3 in 2024 (ces_100=1).")
    add_prov("w4_environment_state_rps_21", "VT", "extension_2021_2026_upgrade", 2024, 2024, 3,
             "H.289 / Act 179 of 2024 (30 V.S.A. 8005)",
             "https://legislature.vermont.gov/bill/status/2024/H.289",
             "Veto overridden June 17, 2024 (eff. July 1, 2024): mandates 100% renewable electricity by 2030 (major utilities) / 2035 (all utilities) -> upgrades 2 to 3 (strict renewables-only rps_100=1).")
    add_prov("w4_environment_state_rps_21", "ME", "extension_2021_2026_upgrade", 2025, 2025, 3,
             "LD 1868 / P.L. 2025, ch. 386 (35-A M.R.S. 3210)",
             "https://legislature.maine.gov/legis/bills/display_ps.asp?LD=1868&snum=132",
             "Signed June 20, 2025 (eff. Sept 24, 2025): enacted legally binding 100% clean electricity sales standard by 2040 (90% RPS + 10% Class III clean resources incl. nuclear/hydro) -> upgrades 2 to 3 (ces_100=1).")
    add_prov("w4_environment_state_rps_21", "TX", "extension_2021_2026_repeal", 2023, 2025, 0,
             "HB 1500 (2023, Sec. 53) & 16 TAC 25.173",
             "https://capitol.texas.gov/BillLookup/History.aspx?LegSess=88R&Bill=HB1500",
             "HB 1500 (eff. Sept 1, 2023) repealed general 5,880 MW RPS (PURA 39.904) while Sec. 53 retained a temporary mandatory solar-only RPS through Sept 1, 2025 (matching C2ES Aug 2024 map); fully terminated Sept 1, 2025 -> drops 2 to 0 in 2025-2026.")
    add_prov("w4_environment_state_rps_21", "ND", "extension_2021_2026_repeal", 2025, 2025, 0,
             "SB 2359 (2025; repealing N.D.C.C. 49-02-28 to 49-02-33)",
             "https://ndlegis.gov/assembly/69-2025/regular/bill-overview/bo2359.html",
             "Signed Apr 3, 2025 (eff. Aug 1, 2025): formally repealed ND's 2007 voluntary 10%-by-2015 renewable energy objective -> drops 1 to 0 in 2025-2026.")
    add_prov("w4_environment_state_rps_21", "AZ", "extension_2021_2026_repeal_pending_2027", 2026, 2027, 2,
             "ACC Decision No. 81677 (Mar 4, 2026) & Decision No. 82225 (Nov 2026); 32 A.A.R. 3111",
             "https://www.azcc.gov/",
             "ACC voted 5-0 March 4, 2026 to repeal REST (A.A.C. R14-2-1801 et seq.), but AG Kris Mayes formally disapproved the package under A.R.S. 41-1044 in May/June 2026 and ACC's Dec 4, 2026 Notice of Final Rulemaking carries a Jan 8, 2027 effective date. Stays 2 through calendar year 2026 (drops to 0 in 2027 if repeal takes effect).")
    add_prov("w4_environment_state_rps_21", "NE", "extension_2021_2026_nonstatutory_goal_note", 2021, 2021, 0,
             "OPPD (2019), LES (2020), NPPD (Dec 2021) board resolutions",
             "https://www.cesa.org/projects/100-clean-energy-collaborative/guide/table-of-100-clean-energy-states/",
             "No state statutory RPS/CES enacted (stays 0); all three major public power districts adopted 100% net-zero electricity board commitments by Dec 2021 (flagged in w4_rps_100_voluntary_flag=1 from 2021).")
    add_prov("w4_environment_state_rps_21", "MD", "extension_2021_2026_executive_goal_note", 2024, 2024, 2,
             "EO 01.01.2024.19 (June 2024); SB 65 (2021); Next Generation Energy Act (May 2025)",
             "https://governor.maryland.gov/",
             "Gov. Moore issued executive 100%-by-2035 clean electricity goal (flagged w4_rps_100_voluntary_flag=1 in 2024-2026), but legislature did not enact a statutory 100% CES (stays ordinal 2; 50% RPS by 2030).")
    add_prov("w4_environment_state_rps_21", "OH", "extension_2021_2026_pre_sunset_note", 2019, 2026, 2,
             "HB 6 (2019; ORC 4928.64); HB 128 (2021); HB 15 (2025)",
             "https://codes.ohio.gov/ohio-revised-code/section-4928.64",
             "Remains mandatory 2 through final compliance year 2026 (8.5% cap); no extension enacted through Dec 2026 (scheduled statutory sunset after Dec 31, 2026).")

    # --- Provenance: Policy 2 (x_RPS_targets_bindingonly) ---
    # Historical corrections (1998-2020)
    add_prov("x_RPS_targets_bindingonly", "TX", "historical_correction_1998_2020_and_2023_repeal", 2023, 2023, 0.0,
             "Tex. Util. Code 39.904 (SB 7 1999); HB 1500 (eff. Sept 1, 2023) & 16 TAC 25.173",
             "https://capitol.texas.gov/BillLookup/History.aspx?LegSess=88R&Bill=HB1500",
             "Fixed B&W 1998 missingness bug (NA->0). HB 1500 repealed 5,880 MW RPS Sept 1, 2023; audited tracks pro-rated 2023 (3.6%) and 2024 temporary solar-only mandate (0.6%), dropping to 0.0 in 2025 upon Sept 1, 2025 full termination (Jan-Aug 2025 0.2% solar tail preserved in x_rps_binding_full_tiers; B&W-consistent general RPS is 5.4% through 2023 and 0% in 2024-2026).")
    add_prov("x_RPS_targets_bindingonly", "DC", "historical_correction_1998_2020_and_extension", 2019, 2019, 59.0,
             "D.C. Code 34-1432 (as amended by B22-0904 / D.C. Law 22-257)",
             "https://code.dccouncil.gov/us/dc/council/code/sections/34-1432",
             "CRITICAL BUG FIXED: B&W double-counted the solar carve-out on top of Tier 1+2 every year 2007-2020 (2020 coded 21.7% instead of true statutory 20.0%). Audited fixes 2007-2020 to true Tier 1+2 (4.0% in 2007 to 20.0% in 2020) and extends 2021-2026 (26.25, 32.5, 38.75, 45, 52, 59%).")
    add_prov("x_RPS_targets_bindingonly", "IA", "historical_correction_1998_2020", 1983, 1983, 1.3,
             "Iowa Code 476.41 et seq. (105 MW capacity mandate)",
             "https://www.legis.iowa.gov/docs/code/476.41.pdf",
             "ARTIFACT FIXED: B&W jumped IA from 1.3% to 10.8% in 2010 with zero statutory change; 105 MW represents ~0.8-1.3% of retail sales. Audited fixes 2010-2026 to 1.3% (B&W-consistent holds 10.8%). Legacy/capacity flag=1.")
    add_prov("x_RPS_targets_bindingonly", "MA", "historical_correction_1998_2020_and_extension", 2018, 2020, 30.0,
             "M.G.L. c. 25A, 11F; 225 CMR 14.07 (HB 4857 / Ch. 227 of 2018; Ch. 8 of 2021)",
             "https://www.mass.gov/info-details/program-summaries",
             "STALE 2020 FIXED: B&W missed HB 4857 (+2%/yr starting 2020 -> actual 2020 Class I = 16.0%, not 15.0%). Ch. 8 of 2021 raised Class I to +3%/yr starting 2025 -> 18, 20, 22, 24, 27, 30% (Class I scope matching B&W; full Class I+II = 25.3-37.07% in x_rps_binding_full_tiers).")
    add_prov("x_RPS_targets_bindingonly", "NJ", "historical_correction_1998_2020_and_2026_freeze", 2018, 2020, 37.5,
             "N.J.S.A. 48:3-87 (AB 3723 of 2018); N.J.A.C. 14:8-2.3; NJBPU EY2026 waiver order",
             "https://www.njcleanenergy.com/renewable-energy/program-updates/rps-background-info",
             "STALE 2020 FIXED: B&W coded 18.7% for 2020, missing AB 3723's jump to 21% Class I + 2.5% Class II = 23.5% eff. Jan 1, 2020. NJBPU waived N.J.A.C. 14:8-2.3(a) to freeze Class I at 35% in EY2026 (vs 38% Table A) -> 23.5, 23.5, 24.5, 29.5, 37.5, 37.5%.")
    add_prov("x_RPS_targets_bindingonly", "NM", "historical_correction_1998_2020_and_extension", 2019, 2020, 40.0,
             "NMSA 62-16-4 (SB 489 Energy Transition Act of 2019)",
             "https://www.nmlegis.gov/Legislation/Legislation?chamber=S&legtype=B&legno=489&year=19",
             "TWO ERRORS FIXED: B&W missed 2011-2014 10% tier (coded 5%) and missed statutory Jan 1, 2020 jump to 20% (coded 15%). Extends 2021-2024=20%, 2025-2026=40%.")
    add_prov("x_RPS_targets_bindingonly", "NY", "historical_correction_1998_2020_and_2025_regime_shift", 2016, 2020, 32.16,
             "NY PSC Case 15-E-0302 (CES Orders 2016, Oct 2020, Apr 2023)",
             "https://www.nyserda.ny.gov/All-Programs/Clean-Energy-Standard",
             "STALE 2020 FIXED (27.69->28.55% = 25.71% baseline + 2.84% Tier 1). Actual 2021-2024 Tier 1 LSE obligations: 2.04, 3.25, 6.16, 6.45% (+25.71% baseline = 27.75-32.16%). PSC Apr 2023 Order replaced % LSE targets with $/MWh Load Share Rate in 2025 ($1.2971/MWh) & 2026 ($1.9988/MWh); 32.16% held as floor. Legacy hydro flag=1.")
    add_prov("x_RPS_targets_bindingonly", "ME", "historical_correction_1998_2020_and_extension", 2019, 2020, 63.0,
             "35-A M.R.S. 3210(3-B) (LD 1494 of 2019; LD 1868 of 2025)",
             "https://legislature.maine.gov/statutes/35-A/title35-Asec3210.html",
             "2020 OVERSTATEMENT FIXED: B&W interpolated 44.0% vs statutory 42.5% (30% Class II + 10% Class I + 2.5% Class IA). Extends 2021-2026 electric RPS: 45, 48, 51, 55, 59, 63% (full +Thermal RECs = 45.4-65.4% in x_rps_binding_full_tiers). Legacy hydro flag=1.")
    add_prov("x_RPS_targets_bindingonly", "VT", "historical_correction_1998_2020_and_2024_reset", 2024, 2025, 63.0,
             "30 V.S.A. 8005(a)(1)(B) (Act 56 of 2015; H.289 / Act 179 of 2024)",
             "https://legislature.vermont.gov/statutes/section/30/089/08005",
             "CRITICAL BUG FIXED: B&W included voluntary SPEED goal (14-18%) in 2013-2016 despite binding Act 56 RES beginning Jan 1, 2017 at 55% (audited fixes 2013-2016->0.0, 2018-2019->55.0, 2020->59.0). Act 179 (June 2024) reset triennial Tier 1 step-up to 63% starting Jan 1, 2025 (+4% every 3rd Jan 1) -> 2026 stays 63% (not 67%). Legacy hydro flag=1.")
    add_prov("x_RPS_targets_bindingonly", "NH", "historical_correction_1998_2020_and_extension", 2007, 2018, 25.2,
             "N.H. RSA 362-F:3",
             "https://gc.nh.gov/rsa/html/XXXIV/362-F/362-F-3.htm",
             "Fixed 2018-2019 Class II bump (18.5->18.7, 19.4->19.7); note B&W switched in 2017 from PUC-reduced Class III to statutory 8% Class III. Statutory 2021-2026: 21.6, 22.5, 23.4, 24.3, 25.2, 25.2% (NH DOE Class III-adjusted actuals: 14.6-22.2%).")
    # 2021-2026 schedules & shocks for all other active/changing binding RPS states
    for abb, ctype, yen, yeff, bill, url, note in [
        ("VA", "extension_2021_2026_new_binding_rps", 2020, 2021,
         "Va. Code 56-585.5 (VCEA, HB 1526 / SB 851 of 2020)",
         "https://law.lis.virginia.gov/vacode/title56/chapter23/section56-585.5/",
         "New binding RPS compliance starting 2021: Phase II (Dominion Energy, ~83% of IOU load) = 14, 17, 20, 23, 26, 29% (Phase I APCo = 6, 7, 8, 10, 14, 17%; load-weighted avg ~12.6-26.9%)."),
        ("MT", "extension_2021_2026_repeal", 2021, 2021,
         "HB 576 (2021; repealing MCA 69-3-2004)",
         "https://legiscan.com/MT/bill/HB576/2021",
         "Mandatory 15% RPS repealed effective May 14, 2021 -> 0% for 2021-2026."),
        ("CT", "extension_2021_2026_schedule_and_2025_cut", 2025, 2026,
         "C.G.S. 16-245a (PA 18-50; cut by PA 25-173 in June 2025)",
         "https://www.cga.ct.gov/2025/ACT/PA/PDF/2025PA-00173-R00SB-00004-PA.PDF",
         "Public Act 25-173 (June 2025) cut 2026 Class I from 32% down to 25% -> B&W-consistent Class I+II = 26.5, 28, 30, 32, 34, 29% (full +Class III = 30.5-39.0, 34.0% in 2026)."),
        ("MD", "extension_2021_2026_revision", 2021, 2022,
         "Md. Pub. Util. Code 7-703 (SB 516 2019; revised downward by SB 65 of 2021)",
         "https://mgaleg.maryland.gov/mgawebsite/Legislation/Details/sb0065?ys=2021RS",
         "SB 65 (2021) lowered 2022-2025 Tier 1 schedule -> B&W-consistent Tier 1 = 30.8, 30.1, 31.9, 33.7, 35.5, 38.0% (full +2.5% Tier 2 = 33.3-40.5% in x_rps_binding_full_tiers)."),
        ("RI", "extension_2021_2026_acceleration", 2022, 2023,
         "R.I. Gen. Laws 39-26-4 (HB 7277 / S 2274 of June 2022)",
         "https://webserver.rilegislature.gov/BillText22/HouseText22/H7277A.pdf",
         "HB 7277 accelerated RES ramp to 100% by 2033 -> 17.5, 19.0, 23.0, 28.0, 34.0, 41.0% across 2021-2026."),
        ("DE", "extension_2021_2026_schedule_extension", 2021, 2021,
         "26 Del. C. 354 (SB 33 of Feb 2021)",
         "https://legis.delaware.gov/BillDetail?LegislationId=48283",
         "SB 33 extended schedule beyond 2025 (28% by 2030, 40% by 2035) -> CY2021-CY2026 = 21.0, 22.0, 23.0, 24.0, 25.0, 25.5%."),
        ("IL", "extension_2021_2026_schedule_extension", 2021, 2021,
         "20 ILCS 3855/1-75 (CEJA SB 2408 / PA 102-0662)",
         "https://www.ilga.gov/legislation/publicacts/fulltext.asp?Name=102-0662",
         "Under end-year delivery-year mapping (DY2020-21 = 2021), statutory schedule runs 17.5, 19.0, 20.5, 22.0, 23.5, 25.0% (reaches 40% by 2030, 50% by 2040 under CEJA)."),
        ("CA", "extension_2021_2026_schedule", 2018, 2021,
         "Cal. Pub. Util. Code 399.15 (SB 100 of 2018; CPUC linear compliance targets)",
         "https://www.cpuc.ca.gov/rps/",
         "SB 100 multi-year compliance periods (44% by 2024, 52% by 2027, 60% by 2030) with CPUC straight-line annual targets: 35.75, 38.5, 41.25, 44.0, 46.67, 49.33%."),
        ("AZ", "extension_2021_2026_schedule_and_2026_contested_repeal", 2006, 2021,
         "A.A.C. R14-2-1804; contested ACC Decision No. 81677 (Mar 4, 2026)",
         "https://www.azcc.gov/",
         "Codified schedule runs 11, 12, 13, 14, 15, 15% (2021-2026). ACC voted 5-0 March 4, 2026 to repeal REST, but AG Kris Mayes blocked certification under A.R.S. 41-1044 and ACC's Dec 4, 2026 rulemaking takes effect Jan 8, 2027 -> 15% retained for 2026."),
        ("NV", "extension_2021_2026_schedule", 2019, 2021,
         "NRS 704.7821 (SB 358 of 2019)",
         "https://www.leg.state.nv.us/NRS/NRS-704.html#NRS704Sec7821",
         "SB 358 statutory schedule: 24% (2021), 29% (2022-2023), 34% (2024-2026), rising to 50% by 2030."),
        ("OH", "extension_2021_2026_schedule", 2019, 2021,
         "ORC 4928.64 (HB 6 of 2019; unchanged by HB 15 of 2025)",
         "https://codes.ohio.gov/ohio-revised-code/section-4928.64",
         "HB 6 statutory schedule runs +0.5%/yr: 6.0, 6.5, 7.0, 7.5, 8.0, 8.5% through final compliance year 2026 (sunsets after Dec 31, 2026)."),
        ("OR", "extension_2021_2026_schedule", 2016, 2025,
         "ORS 469A.052 (SB 1547 of 2016)",
         "https://oregon.public.law/statutes/ors_469a.052",
         "Large IOU RPS statutory step-up: 20% in 2021-2024, stepping to 27% in 2025-2026 (en route to 50% by 2040; HB 2021 clean electricity emissions targets start 2030)."),
        ("PA", "extension_2021_2026_schedule", 2004, 2021,
         "73 P.S. 1648.3 (AEPS; PRESS HB 501/SB 501 died Nov 2026)",
         "https://www.puc.pa.gov/electric/aeps/",
         "Under end-year Reporting Year convention (RY2020-21 = 2021), AEPS reached its 18.0% plateau (8% Tier I + 10% Tier II) in 2021 and remained flat at 18.0% through 2026."),
        ("MI", "extension_2021_2026_schedule", 2016, 2021,
         "MCL 460.1028 (PA 342 of 2016; PA 235 / SB 271 of 2023)",
         "https://www.legislature.mi.gov/Laws/MCL?objectName=mcl-460-1028",
         "Stepped from 12.5% (2019-2020) to 15.0% in 2021 and holds at 15.0% through 2026 (SB 271 next step is 50% in 2030, 60% in 2035)."),
        ("MO", "extension_2021_2026_schedule", 2008, 2021,
         "RSMo 393.1030 (Proposition C of 2008)",
         "https://revisor.mo.gov/main/OneSection.aspx?section=393.1030",
         "IOU statutory step-up from 10% (2018-2020) to 15.0% starting 2021, flat through 2026."),
        ("NC", "extension_2021_2026_schedule", 2007, 2021,
         "N.C.G.S. 62-133.8 (SB 3 of 2007)",
         "https://www.ncleg.gov/EnactedLegislation/Statutes/PDF/BySection/Chapter_62/GS_62-133.8.pdf",
         "IOU statutory REPS stepped from 10% (2018-2020) to 12.5% starting 2021, flat through 2026."),
    ]:
        add_prov("x_RPS_targets_bindingonly", abb, ctype, yen, yeff, p2_aud[(abb, 2026)], bill, url, note)

    # --- Provenance: Policy 3 (environment_ghg_cap_21) ---
    add_prov("environment_ghg_cap_21", "ALL", "historical_structural_fix_1998_2005", None, None, 0,
             "Pre-RGGI / pre-AB 32 baseline (RGGI MOU Dec 20, 2005; compliance Jan 1, 2009)",
             "https://www.rggi.org/program-overview-and-design/design-archive",
             "B&W raw CSV begins in 2006 (leaving 1998-2005 NA) and contains a spurious 52nd NA state row. Audited sets all 51 jurisdictions to 0 for 1998-2005 (note pre-RGGI single-state power caps in MA 310 CMR 7.29 [2001/eff. 2006] and NH HB 284 [2002/eff. 2006]).",
             old_val_override="NA (1998-2005)", custom_21_26=["see_state_rows"]*6)
    add_prov("environment_ghg_cap_21", "PA", "historical_correction_1998_2020_and_2025_abrogation", 2025, 2025, 0,
             "Gov. Wolf EO 2019-07; 25 Pa. Code Ch. 145 (enjoined July 2022, invalidated Nov 2023); Act 45 of Nov 12, 2025",
             "https://www.legis.state.pa.us/",
             "MAJOR B&W FALSE POSITIVE: B&W coded PA=1 in 2020 from a rulemaking EO; PA rule was enjoined July 8, 2022 before any auction, ruled unconstitutional Nov 1, 2023, formally abrogated Nov 12, 2025 via Act 45, and appeals dismissed Jan 2026. Audited PA=0 for all 1998-2026.")
    add_prov("environment_ghg_cap_21", "WA", "historical_correction_1998_2020_and_2021_cca", 2021, 2023, 1,
             "Clean Air Rule WAC 173-442 (suspended Dec 2017, struck down Jan 2020); Climate Commitment Act SB 5126 (May 17, 2021; eff. Jan 1, 2023)",
             "https://ecology.wa.gov/Air-Climate/Climate-Commitment-Act",
             "MAJOR B&W ERROR: Clean Air Rule was enjoined Dec 15, 2017, suspended Dec 21, 2017, and invalidated by WA Supreme Court Jan 16, 2020 (never operative). WA enacted CCA SB 5126 May 17, 2021 with compliance starting Jan 1, 2023; survived I-2117 repeal Nov 5, 2024 (~62% No). Effective audited: 0 through 2022, 1 in 2023-2026 (enactment audited: 1 in 2016-2017, 0 in 2018-2020, 1 in 2021-2026).")
    add_prov("environment_ghg_cap_21", "VA", "historical_timing_and_2024_exit_2026_reentry", 2026, 2026, 1,
             "HB 981 / SB 1027 (Apr 2020; eff. Jan 1, 2021); SAPCB repeal (eff. Jan 1, 2024); HB 29 (signed Feb 20, 2026; rejoined July 1, 2026)",
             "https://www.rggi.org/sites/default/files/Uploads/Press-Releases/2026_04_29_VA_Welcome_Statement.pdf",
             "B&W coded VA=1 in 2020 (enactment year; compliance began Jan 1, 2021 -> effective audited 2020=0). Withdrew after Dec 31, 2023 (0 in 2024-2025 despite Nov 2024 trial court ruling pending appeal); legislatively rejoined via HB 29 (Gov. Spanberger) effective July 1, 2026 (1 in 2026).")
    add_prov("environment_ghg_cap_21", "NJ", "historical_timing_asymmetry", 2019, 2020, 1,
             "RGGI MOU (2005); Gov. Christie exit (eff. Jan 1, 2012); NJDEP re-entry rule (June 2019, eff. Jan 1, 2020)",
             "https://www.rggi.org/rggi-inc/contact",
             "B&W mixed exit effective year (2012:0) with re-entry rulemaking year (2019:1) and MOU year (2006:1). Effective-based audited: 1 in 2009-2011, 0 in 2012-2019, 1 in 2020-2026 (continuously active through Dec 2026).")
    add_prov("environment_ghg_cap_21", "CA", "historical_timing_and_2025_extension", 2025, 2013, 1,
             "AB 32 (Sept 2006; compliance Jan 1, 2013); AB 398 (2017); AB 1207 & SB 840 (Sept 19, 2025)",
             "https://ww2.arb.ca.gov/our-work/programs/cap-and-trade-program",
             "B&W coded CA=1 in 2007 (AB 32 effective year, 6 yrs before Jan 1, 2013 compliance). Effective-based audited: 1 from 2013-2026. Extended through Dec 31, 2045 and renamed Cap-and-Invest via AB 1207 & SB 840 (Sept 19, 2025).")
    for rggi_abb in ["CT", "DE", "ME", "NH", "NY", "VT"]:
        add_prov("environment_ghg_cap_21", rggi_abb, "historical_timing_mou_vs_compliance", 2005, 2009, 1,
                 "RGGI MOU (Dec 20, 2005; first compliance period Jan 1, 2009); RGGI Third Program Review (July 2025)",
                 "https://www.rggi.org/",
                 f"B&W coded {rggi_abb}=1 in 2006 (post-MOU, 3 yrs before Jan 1, 2009 compliance). Effective-based audited=1 from 2009-2026 (enactment audited=1 from 2006-2026). Continuously active through Dec 2026." + (" Note NY Cap-and-Invest rulemaking delayed to Dec 31, 2028 in May 2026 budget." if rggi_abb == "NY" else ""))
    for rggi_abb in ["MA", "MD", "RI"]:
        add_prov("environment_ghg_cap_21", rggi_abb, "historical_timing_mou_vs_compliance", 2007, 2009, 1,
                 "RGGI MOU joinder (2007; first compliance period Jan 1, 2009)" + ("; MA 310 CMR 7.74 (2017/2018)" if rggi_abb == "MA" else ""),
                 "https://www.rggi.org/",
                 f"B&W coded {rggi_abb}=1 in 2007 (MOU joinder, 2 yrs before Jan 1, 2009 compliance). Effective-based audited=1 from 2009-2026 (enactment audited=1 from 2007-2026). Continuously active through Dec 2026.")
    add_prov("environment_ghg_cap_21", "OR", "extension_2021_2026_boundary_nonutility_cap", 2021, 2022, 0,
             "Oregon Climate Protection Program (OAR 340-271; adopted Dec 2021, invalidated Dec 2023, readopted Nov 21, 2024 eff. Jan 1, 2025)",
             "https://www.oregon.gov/deq/ghgp/cpp/Pages/default.aspx",
             "Explicitly EXEMPTS electric utilities and power plants (governed by HB 2021); covers fuel suppliers and stationary sources only. Coded 0 under strict utility/economy-wide B&W definition; tracked in environment_ghg_cap_nonutility_or_cpp_flag (2022-2023=1, 2024=0, 2025-2026=1).")

    # --- Provenance: Policy 4 (ghg_standards_21) ---
    add_prov("ghg_standards_21", "DC", "historical_missing_jurisdiction", None, None, 0,
             "None (Clean Energy DC Omnibus Act 2018 is RPS + building BEPS, not power-plant CO2 EPS)",
             "https://doee.dc.gov/",
             "DC was completely omitted from B&W's raw ghg_standards_21.csv (50 states only). Audited DC=0 across 1998-2026.")
    add_prov("ghg_standards_21", "NY", "historical_correction_1998_2020", 2011, 2012, 1,
             "Power NY Act of 2011 (Ch. 388, ECL 19-0312); 6 NYCRR Part 251 (adopted June 28, 2012, amended May 2019)",
             "https://dec.ny.gov/regulatory/regulations/chapter-iii/part-251",
             "MAJOR START-YEAR ERROR IN B&W: B&W coded NY=1 starting 2009, but NY had no binding power-plant CO2 EPS in 2009-2010. Statutory mandate enacted Aug 4, 2011; 6 NYCRR Part 251 eff. July 12, 2012 (925/1,450 lbs/MWh; 1,800 lbs/MWh existing units eff. 2020). Active through 2026.")
    add_prov("ghg_standards_21", "NM", "historical_correction_1998_2020_and_2023_effective", 2019, 2023, 1,
             "Energy Transition Act SB 489 (Mar 22, 2019; NMSA 74-2-5); NMAC 20.2.101 (eff. Jan 1, 2023)",
             "https://www.env.nm.gov/air-quality/",
             "B&W FALSE NEGATIVE (2019-2020): SB 489 enacted an explicit 1,100 lbs CO2/MWh EPS for coal-fired EGUs (>300 MW) effective Jan 1, 2023 (implemented via NMAC 20.2.101). Audited enactment=1 from 2019-2026; effective=1 from 2023-2026.")
    add_prov("ghg_standards_21", "NJ", "extension_2021_2026_new_adoption", 2022, 2023, 1,
             "N.J.A.C. 7:27F (NJ PACT Control and Prohibition of CO2 Emissions, adopted Dec 2, 2022, eff. Jan 3, 2023)",
             "https://dep.nj.gov/njpact/",
             "NEW POST-B&W FACILITY CO2 EPS: Sets 860 lbs CO2/MWh for new fossil EGUs >=25 MWe and tiered existing-unit caps of 1,700 (Jan 2024), 1,300 (Jan 2027), and 1,000 lbs/MWh (2035). Active and unrepealed through Dec 2026.")
    add_prov("ghg_standards_21", "MA", "historical_correction_1998_2020_with_sunset", 2001, 2006, 0,
             "310 CMR 7.29 (May 11, 2001; CO2 EPS sunset Dec 31, 2008); 310 CMR 7.74 (2017/2018 mass cap)",
             "https://www.mass.gov/regulations/310-CMR-700-air-pollution-control",
             "HISTORICAL OMISSION 2001-2008: 310 CMR 7.29 imposed an explicit 1,800 lbs CO2/MWh EPS on 6 major existing power plants (compliance 2006-2008) before sunsetting Dec 31, 2008 upon RGGI launch. Audited enactment=1 in 2001-2008, 0 in 2009-2026 (310 CMR 7.74 is a mass cap).")
    add_prov("ghg_standards_21", "MT", "historical_verification_confirmed_active", 2007, 2007, 1,
             "HB 25 (May 14, 2007; MCA 69-8-421(8)); retained through HB 55 (2025)",
             "https://leg.mt.gov/bills/mca/title_0690/chapter_0080/part_0040/section_0210/0690-0080-0040-0210.html",
             "Verified STILL ACTIVE through Dec 2026: 50% CO2 capture/sequestration requirement for new utility coal equity/leases was NOT repealed in 2011-2025.")
    add_prov("ghg_standards_21", "IL", "extension_2021_2026_strengthened", 2021, 2021, 1,
             "SB 1987 (2009); CEJA SB 2408 / PA 102-0662 (Sept 15, 2021; 415 ILCS 5/9.15)",
             "https://www.ilga.gov/legislation/publicacts/fulltext.asp?Name=102-0662",
             "Existing 2009 coal CCS EPS strengthened Sept 15, 2021 by CEJA binding facility-level CO2e caps and zero-emission closure deadlines (2030-2045). Stays 1 through 2026.")
    add_prov("ghg_standards_21", "WA", "extension_2021_2026_strengthened", 2025, 2025, 1,
             "HB 3141 (2004); SB 6001 (2007; RCW 80.80.040); Commerce update (Jan 2025)",
             "https://app.leg.wa.gov/rcw/default.aspx?cite=80.80.040",
             "Confirmed active from 2004 through Dec 2026; WA Commerce lowered the statutory baseload EPS from 925 to 876 lbs CO2/MWh effective Jan 2025.")
    add_prov("ghg_standards_21", "OR", "extension_2021_2026_strengthened", 2021, 2021, 1,
             "HB 3283 (1997); SB 101 (2009); HB 2021 (July 19, 2021)",
             "https://olis.oregonlegislature.gov/liz/2021R1/Measures/Overview/HB2021",
             "Confirmed active from 1997 through Dec 2026; HB 2021 additionally prohibited EFSC from siting new GHG-emitting fossil power plants.")

    # --- Provenance: Policy 5 (w_ghg_targets_21) ---
    # All 12 historical 1998-2020 corrections from research_ghg_targets.json
    ghg_hist_map = [
        ("CA", "historical_correction_1998_2020", 2005, 2005, 2,
         "EO S-3-05 (June 1, 2005 = 1); AB 32 (Sept 27, 2006 = 2); AB 1279 (Sept 2022)",
         "https://ww2.arb.ca.gov/our-work/programs/ab-32-climate-change-scoping-plan",
         "DEFINITE B&W ERROR: B&W coded CA=2 in 2005, but EO S-3-05 was an executive order (1); statutory codification occurred in 2006 via AB 32. Strengthened to statutory net-zero by 2045 via AB 1279 (2022)."),
        ("VT", "historical_correction_1998_2020", 2006, 2006, 2,
         "EO 07-05 (Dec 5, 2005 = 1); Act 168 / H.859 (May 25, 2006 = 2; 10 V.S.A. 578); GWSA Act 153 (2020)",
         "https://legislature.vermont.gov/statutes/section/10/023/00578",
         "DEFINITE B&W ERROR: B&W coded 2001-2004=1 (inconsistent NEG-ECP resolution) and 2005=2 (only EO 07-05 existed). Audited: 0 in 1998-2004, 1 in 2005, 2 from 2006-2026."),
        ("CT", "historical_correction_1998_2020", 2004, 2004, 2,
         "Public Act 04-252 (June 8, 2004; C.G.S. 22a-200a); PA 08-98 (2008); PA 25-125 (July 1, 2025)",
         "https://www.cga.ct.gov/2004/act/Pa/2004PA-00252-R00HB-05600-PA.htm",
         "DEFINITE B&W ERROR: PA 04-252 enacted CT's first statutory economy-wide GHG targets in 2004 (4 yrs before 2008 GWSA) -> audited 2 from 2004-2026. Strengthened to net-zero by 2050 via PA 25-125 (July 2025)."),
        ("VA", "historical_correction_1998_2020", 2020, 2020, 2,
         "EO 59 (Dec 2007, lapsed Jan 2010); SB 94 / HB 714 (Apr 11, 2020; Va. Code 45.2-1706.1)",
         "https://law.lis.virginia.gov/vacode/title45.2/chapter17/section45.2-1706.1/",
         "DEFINITE B&W ERROR (2001-2006 & 2010-2019): VA had no 2001 target (not NEG-ECP); EO 59 (Dec 2007) lapsed under Gov. McDonnell (Jan 2010). Audited: 1 in 2007-2009, 0 in 2010-2019, 2 in 2020-2026 (confirmed via SB 94 / HB 714 statutory net-zero by 2045; intact under Youngkin & Spanberger)."),
        ("DC", "historical_missing_jurisdiction_and_2022_upgrade", 2022, 2022, 2,
         "Sustainable DC Plan (Feb 2013); Mayor's Order 2017-142; Climate Commitment Amendment Act of 2022 (B24-0267 / D.C. Law 24-176)",
         "https://lims.dccouncil.gov/Legislation/B24-0267",
         "COMPLETELY OMITTED IN B&W (50 states only). Audited: 0 in 1998-2012, 1 in 2013-2021 (executive targets), upgraded to 2 in 2022-2026 via B24-0267 (signed July 27, 2022, eff. Sept 21, 2022: 60% by 2030, carbon neutrality by 2045)."),
        ("AZ", "historical_correction_1998_2020", 2010, 2010, 0,
         "EO 2006-13 (Napolitano); replaced by EO 2010-06 (Feb 2, 2010) & EO 2010-14 (July 1, 2010)",
         "https://www.c2es.org/document/greenhouse-gas-emissions-targets/",
         "MISSED REVERSAL IN B&W: Gov. Brewer replaced Napolitano's climate framework in 2010 (gray on C2ES); audited 1 in 2006-2009, 0 in 2010-2026 (Gov. Hobbs joined USCA July 2023 without standalone numeric AZ EO)."),
        ("NH", "historical_correction_1998_2020", 2001, 2001, 0,
         "2001 NEG-ECP non-binding resolution; 2009 NH Climate Action Plan (recommended only)",
         "https://www.c2es.org/document/greenhouse-gas-emissions-targets/",
         "INCONSISTENT REGIONAL CODING: B&W coded 2001 NEG-ECP as 1 for NH/RI/VT while coding 0 for ME/MA/CT. NH has only a recommended target (light blue on C2ES) -> audited 0 across 1998-2026."),
        ("RI", "historical_correction_1998_2020_and_2021_strengthening", 2014, 2014, 2,
         "Resilient RI Act (2014); Act on Climate H 5445 / S 0078 (signed Apr 14, 2021)",
         "https://webserver.rilegislature.gov/Statutes/TITLE42/42-6.2/INDEX.htm",
         "B&W inconsistently coded 2001 NEG-ECP as 1 in 2001-2013; audited 0 in 1998-2013, 2 from 2014-2026. Act on Climate (Apr 2021) made statutory targets legally enforceable with net-zero by 2050."),
        ("MT", "historical_correction_1998_2020", 2020, 2020, 0,
         "EO 8-2019 (electricity-only); Aug 2020 Climate Solutions Plan (recommended only; shelved 2021)",
         "https://www.c2es.org/document/greenhouse-gas-emissions-targets/",
         "B&W coded 2020=1, but Aug 2020 plan was a recommended target only (light blue on C2ES) and Gov. Gianforte shelved it and withdrew from USCA July 2021 -> audited 0 across 1998-2026 (B&W-consistent drops 1->0 in 2021)."),
        ("IL", "historical_correction_1998_2020", 2007, 2007, 0,
         "2007 uncodified press announcement; EO 2019-06 (USCA join only); CEJA 2021 (power-sector only)",
         "https://www.c2es.org/document/greenhouse-gas-emissions-targets/",
         "B&W coded 2007-2020=1, but IL has no codified standalone economy-wide EO or statutory target (gray on C2ES, parallel to WI EO 38) -> audited 0 across 1998-2026."),
        ("MA", "historical_correction_1998_2020_and_2021_strengthening", 2004, 2004, 2,
         "2004 MA Climate Protection Plan (Gov. Romney); 2008 GWSA; Ch. 8 of 2021 (Net-Zero 2050)",
         "https://malegislature.gov/Laws/SessionLaws/Acts/2021/Chapter8",
         "Moderate-confidence historical fix: Gov. Romney's May 6, 2004 Climate Protection Plan adopted explicit statewide targets -> audited 1 in 2004-2007, 2 from 2008-2026 (strengthened to net-zero by 2050 in Mar 2021)."),
        ("MI", "historical_correction_1998_2020", 2011, 2011, 1,
         "ED 2009-4 (Granholm, lapsed Jan 2011); ED 2020-10 (Whitmer, Sept 23, 2020)",
         "https://www.michigan.gov/whitmer/news/state-orders-and-directives/2020/09/23/executive-directive-2020-10",
         "Moderate-confidence lapse fix: Granholm ED 2009-4 lapsed under Gov. Snyder (2011-2019) until Whitmer ED 2020-10 -> audited 1 in 2009-2010, 0 in 2011-2019, 1 in 2020-2026 (2023 SB 271 is electricity-only)."),
    ]
    for abb, ctype, yen, yeff, new_v, bill, url, note in ghg_hist_map:
        add_prov("w_ghg_targets_21", abb, ctype, yen, yeff, new_v, bill, url, note)

    # 2021-2026 code-level transitions + major verified events for Policy 5
    add_prov("w_ghg_targets_21", "DE", "extension_2021_2026_upgrade", 2023, 2023, 2,
             "HB 99 (Delaware Climate Change Solutions Act of 2023, signed Aug 3, 2023)",
             "https://legis.delaware.gov/BillDetail?LegislationId=130315",
             "Upgraded from executive target (1) to binding statutory economy-wide target (2): >=50% below 2005 by 2030, net-zero by 2050.")
    add_prov("w_ghg_targets_21", "LA", "extension_2021_2026_expiration_reversal", 2024, 2024, 0,
             "EO JBE 2020-18 expired Aug 2, 2024 under La. R.S. 49:215(C); EO JML 24-13 (Feb 2024)",
             "https://legis.la.gov/Legis/Law.aspx?d=103596",
             "Under La. R.S. 49:215(C), unrenewed prior-governor executive orders automatically expire 60 days after sine die adjournment of next regular session (June 3, 2024 -> Aug 2, 2024). Gov. Landry did not renew EO JBE 2020-18 -> drops 1 to 0 in 2024-2026.")
    add_prov("w_ghg_targets_21", "WA", "historical_verification_confirmed_2007_statute", 2007, 2007, 2,
             "ESSB 6001 (Ch. 307, Laws of 2007, signed May 3, 2007; RCW 80.80.020 -> RCW 70A.45.020); HB 2311 (2020)",
             "https://app.leg.wa.gov/rcw/default.aspx?cite=70A.45.020",
             "Verified B&W 2007=2 IS CORRECT (unlike CA/VT): WA codified EO 07-02 into statute in May 2007 via ESSB 6001 before E2SHB 2815 relocated it in 2008.")
    add_prov("w_ghg_targets_21", "MD", "extension_2021_2026_strengthen_within_tier", 2022, 2022, 2,
             "SB 528 (Climate Solutions Now Act of 2022, Apr 9, 2022)",
             "https://mgaleg.maryland.gov/mgawebsite/Legislation/Details/sb0528?ys=2022RS",
             "Strengthened statutory economy-wide targets to 60% below 2006 by 2031 and net-zero by 2045 (stays 2).")
    add_prov("w_ghg_targets_21", "NY", "extension_2021_2026_amendment_within_tier", 2026, 2026, 2,
             "CLCPA (2019); FY 2027 Enacted Budget CLCPA amendments (May 26, 2026)",
             "https://climate.ny.gov/",
             "May 26, 2026 budget adjusted CLCPA interim 2030 milestone to 60% by 2040 and shifted accounting to 100-year GWP while retaining statutory economy-wide targets (stays 2).")
    add_prov("w_ghg_targets_21", "NM", "extension_2021_2026_failed_upgrade_note", 2026, 2026, 1,
             "EO 2019-003 (active); SB 18 Clear Horizons Act (failed 19-23 in Senate Feb 11, 2026)",
             "https://www.nmlegis.gov/",
             "Remains executive order only (1) through Dec 2026 after SB 18 statutory codification failed in Feb 2026.")
    add_prov("w_ghg_targets_21", "FL", "extension_2021_2026_anti_netzero_statute", 2026, 2026, 0,
             "HB 1217 (signed Apr 22, 2026, banning state net-zero policies)",
             "https://www.flsenate.gov/",
             "Remains 0 (since 2011 reversal); HB 1217 statutorily prohibited state net-zero targets in April 2026.")

    os.makedirs(os.path.dirname(OUT_PROV), exist_ok=True)
    prov_cols = [
        "variable", "abb", "change_type", "year_enacted", "year_effective",
        "old_val_bw_2020", "new_val",
        "val_2021", "val_2022", "val_2023", "val_2024", "val_2025", "val_2026",
        "bill_or_order", "source_url", "notes",
    ]
    with open(OUT_PROV, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=prov_cols)
        w.writeheader()
        for r in prov_rows:
            w.writerow(r)
    print(f"Wrote {OUT_PROV}: {len(prov_rows)} provenance rows")

    # =========================================================================
    # WRITE DELIVERABLE 1: validation_group_A.csv
    # =========================================================================
    val_rows = [
        {
            "variable": "w4_environment_state_rps_21",
            "bw_source_url": "https://www.ncsl.org/research/energy/renewable-portfolio-standards.aspx",
            "url_status": "200 (301 redirect to https://www.ncsl.org/energy/state-renewable-portfolio-standards-and-goals; NCSL brief still shows stale Aug 2021 header despite partial 2023 edits)",
            "validation_status": "verified_with_major_2020_omission_and_conceptual_ces_conflation",
            "historical_discrepancies_1998_2020": (
                "5 historical errors across 1998-2020 plus 1 pre-1998 error: "
                "(1) VA coded 1 in 2020, missing the Virginia Clean Economy Act (HB 1526/SB 851, signed Apr 12, 2020, eff. July 1, 2020 -> audited 3); "
                "(2) AK coded 0 in 2010-2020, omitting statutory non-binding 50%-by-2025 goal (HB 306, June 2010 -> audited 1); "
                "(3) NJ inherited NCSL's erroneous 1991 start year instead of 1999 EDECA (P.L. 1999, c. 23 -> audited 1998=0); "
                "(4) DC coded 3 in 2018 (Council passage) instead of 2019 (signed Jan 18, 2019, eff. Mar 22, 2019); "
                "(5) ME coded 2 starting 1999 (rulemaking) instead of 1997 statute (LD 1804 -> audited 1998=2); "
                "(6) IA coded 2 starting 1982 instead of 1983 (SF 380). "
                "Also 5 of B&W's 7 value=3 jurisdictions by 2020 (CA, CO, NM, NY, WA) are actually 100% CES (including nuclear/zero-carbon), not renewables-only RPS."
            ),
            "definitional_notes": (
                "B&W scale: 0=none, 1=voluntary or <1%, 2=mandatory <100%, 3=mandatory 100% (implicitly pooling 100% RPS and 100% CES). "
                "Clean panel preserves B&W's convention in w4_environment_state_rps_21 and w4_rps_audited (17 jurisdictions at 3 in 2026: "
                "9 new 2021-2025 upgrades OR, IL, NC, CT, RI, MN, MI, VT, ME + VA fixed in 2020; repeals in MT 2021, TX 2025, ND 2025; AZ repeal effective Jan 8, 2027) "
                "and adds mutually exclusive flags w4_rps_ces_flag (13 CES states in 2026), w4_rps_100_renewables_only_flag (4 RPS-only: DC, HI, RI, VT), and w4_rps_100_voluntary_flag (5: MD, NE, NJ, NV, WI)."
            ),
            "last_verified_year_2026": "2026",
            "primary_sources_2026": (
                "NCSL (https://www.ncsl.org/energy/state-renewable-portfolio-standards-and-goals); "
                "C2ES State Electricity Portfolio Standards (Aug 2024, https://www.c2es.org/document/renewable-and-alternate-energy-portfolio-standards/); "
                "LBNL State Electricity Resource Standards 2026 Data Update (https://emp.lbl.gov/projects/state-electricity-resource-standards); "
                "CESA 100% Clean Energy Table (https://www.cesa.org/projects/100-clean-energy-collaborative/guide/table-of-100-clean-energy-states/); "
                "state statutes (VA HB 1526, MT HB 576, OR HB 2021, IL SB 2408, NC HB 951 & SB 266, CT SB 10, RI H 7277, MN HF 7, MI SB 271, TX HB 1500, VT H.289, ND SB 2359, ME LD 1868, AZ ACC Decision 81677/82225)."
            ),
        },
        {
            "variable": "x_RPS_targets_bindingonly",
            "bw_source_url": "No URL in B&W codebook (cites DSIRE & Solomon and Zhou 2021, Review of Policy Research 38(2):146-163)",
            "url_status": "no_url_in_codebook (DSIRE live at https://www.dsireusa.org/ [Cloudflare 403 to curl]; LBNL 2026 Data Update live at https://emp.lbl.gov/projects/state-electricity-resource-standards [Cloudflare 403 to curl]; state statutes verified directly)",
            "validation_status": "verified_with_multiple_factual_errors_and_tier_inconsistencies",
            "historical_discrepancies_1998_2020": (
                "9 substantive historical bugs/artifacts in B&W 1998-2020: "
                "(1) TX coded NA in 1990-1998 (must be 0; SB 7 enacted 1999); "
                "(2) DC double-counted its solar carve-out ON TOP of Tier 1+Tier 2 every year 2007-2020 (2020=21.7% vs true statutory 20.0% under D.C. Code 34-1432); "
                "(3) IA jumped 1.3%->10.8% in 2010 despite unchanged 105 MW statute (~0.8-1.3% of sales); "
                "(4) MA stale 2020=15.0% vs 16.0% under HB 4857 (2018); "
                "(5) NJ stale 2020=18.7% vs 23.5% (21% Class I + 2.5% Class II) under AB 3723 eff. Jan 1, 2020; "
                "(6) NM missed 2011-2014 10% tier and stale 2020=15.0% vs 20.0%; "
                "(7) NY carried forward 2019 27.69% into 2020 vs 28.55% (25.71% baseline + 2.84% Tier 1); "
                "(8) ME interpolated 2020=44.0% vs statutory 42.5%; "
                "(9) VT erroneously included voluntary SPEED goal (14-18%) in 2013-2016 before binding Act 56 RES began Jan 1, 2017 (55%), interpolated 2018-2019, and coded 2020=58.37% vs statutory 59.0%; NH jumped +8.4pp in 2017 by switching from PUC-reduced to unadjusted statutory Class III. Also raw CSV contains a stray non-UTF8 byte in DC state name."
            ),
            "definitional_notes": (
                "Enforceable annual nominal binding RPS target % (0-100; voluntary goals=0). "
                "B&W tracked single-tier or partial-tier scopes in several multi-tier states (MA Class I only; MD Tier 1 only; CT Class I+II excluding Class III; ME excluding T-RECs) "
                "and mixed legacy/existing-hydro baselines (ME 30% Class II, VT Tier 1, NY 25.71% baseline) and capacity conversions (IA, TX) — flagged in x_rps_legacy_hydro_flag=1. "
                "Major 2021-2026 verified updates: VA VCEA start (14-29% Phase II), MT repeal (0% 2021+), TX HB 1500 repeal + solar phase-out (0% by 2026), MD SB 65 downward revision, MA +3%/yr acceleration (2025+), "
                "RI HB 7277 acceleration (to 41% in 2026), VT Act 179 triennial reset (holds 63% in 2026), NY PSC switch to $/MWh Load Share Rate in 2025-2026 (32.16% floor held), "
                "CT PA 25-173 cut in 2026 (34%->29% Class I+II), NJ NJBPU EY2026 Class I freeze (37.5%), and AZ contested 2026 REST repeal effective Jan 8, 2027 (15% retained for 2026)."
            ),
            "last_verified_year_2026": "2026",
            "primary_sources_2026": (
                "State RPS statutes and PUC/energy agency compliance tables across all 31 binding jurisdictions (AZ, CA, CO, CT, DC, DE, HI, IA, IL, MA, MD, ME, MI, MN, MO, MT, NC, NH, NJ, NM, NV, NY, OH, OR, PA, RI, TX, VA, VT, WA, WI); "
                "LBNL State Electricity Resource Standards 2026 Data Update (https://emp.lbl.gov/projects/state-electricity-resource-standards); "
                "DSIRE (https://www.dsireusa.org/); NCSL (https://www.ncsl.org/energy/state-renewable-portfolio-standards-and-goals)."
            ),
        },
        {
            "variable": "environment_ghg_cap_21",
            "bw_source_url": "https://www.c2es.org/content/market-based-state-policy/; http://fas.org/sgp/crs/misc/R41836.pdf; http://www.arb.ca.gov/cc/ab32/ab32.htm",
            "url_status": "C2ES 200 (live, stale text from 2021; updated map at https://www.c2es.org/document/us-state-carbon-pricing-policies/ [200]); CRS 202 (redirect to https://sgp.fas.org/crs/misc/R41836.pdf); CARB old URL 000 (dead/timeout; moved to https://ww2.arb.ca.gov/our-work/programs/cap-and-trade-program)",
            "validation_status": "verified_with_major_false_positives_and_missing_years",
            "historical_discrepancies_1998_2020": (
                "4 major errors/structural bugs in B&W 1998-2020: "
                "(1) PA coded 2020=1 based solely on Gov. Wolf's Oct 2019 rulemaking EO; PA's RGGI rule was enjoined July 2022 before any auction, invalidated Nov 2023, and formally abrogated Nov 2025 via Act 45 -> audited 0 all years 1998-2026; "
                "(2) WA coded 2016-2020=1 for the Clean Air Rule (WAC 173-442), which was enjoined Dec 2017, suspended Dec 2017, and struck down by WA Supreme Court Jan 16, 2020 (never operative; CCA enacted May 2021, compliance Jan 1, 2023); "
                "(3) Missing 1998-2005 (all NA in raw file; audited 0 for all 51 jurisdictions) plus a spurious 52nd NA state row; "
                "(4) Inconsistent enactment-vs-compliance timing across states (RGGI 7 coded 2006 vs 2009 compliance; MA/MD/RI 2007 vs 2009; CA 2007 vs 2013; NJ exit 2012 effective vs re-entry 2019 rulemaking vs 2020 compliance; VA 2020 enactment vs 2021 compliance)."
            ),
            "definitional_notes": (
                "Binary indicator for binding utility-sector or economy-wide GHG cap-and-trade / cap-and-invest programs. "
                "Clean panel reports BOTH effective compliance coding (environment_ghg_cap_audited: 11 states in 2020 -> 13 in 2026: CA, WA, VA, and 10 core RGGI states) "
                "AND audited enactment coding (environment_ghg_cap_audited_enactment: 12 in 2020 -> 13 in 2026). "
                "Key 2021-2026 shocks: VA joined Jan 2021, withdrew Jan 1, 2024 (0 in 2024-2025), and legislatively rejoined July 1, 2026 via HB 29 (1 in 2026); "
                "WA CCA compliance began Jan 1, 2023 and survived I-2117 repeal Nov 2024; CA extended to 2045 via AB 1207/SB 840 (Sept 2025); PA abrogated via Act 45 (Nov 2025); "
                "NY Cap-and-Invest rulemaking delayed to Dec 31, 2028; OR Climate Protection Program (2022-2023, invalidated Dec 2023, relaunched Jan 2025) explicitly exempts electric utilities (flagged separately in environment_ghg_cap_nonutility_or_cpp_flag)."
            ),
            "last_verified_year_2026": "2026",
            "primary_sources_2026": (
                "RGGI Inc. (https://www.rggi.org/ and Apr 29, 2026 VA Welcome Statement); "
                "C2ES State Carbon Pricing Policies (https://www.c2es.org/document/us-state-carbon-pricing-policies/); "
                "ICAP ETS Map (https://icapcarbonaction.com/); CARB (https://ww2.arb.ca.gov/our-work/programs/cap-and-trade-program); "
                "WA Dept. of Ecology CCA (https://ecology.wa.gov/Air-Climate/Climate-Commitment-Act); "
                "OR DEQ CPP (https://www.oregon.gov/deq/ghgp/cpp/Pages/default.aspx); VA HB 29 (2026); PA Act 45 (2025)."
            ),
        },
        {
            "variable": "ghg_standards_21",
            "bw_source_url": "https://www.c2es.org/document/standards-for-electricity-ghg-emissions/",
            "url_status": "404 (page removed/defunct on C2ES; no direct replacement page)",
            "validation_status": "verified_with_missing_dc_start_year_error_and_omissions",
            "historical_discrepancies_1998_2020": (
                "4 substantive errors/omissions in B&W 1998-2020 (last B&W change was 2009): "
                "(1) DC completely omitted from raw file (50 states only -> audited DC=0 across 1998-2026); "
                "(2) NY coded 1 starting 2009, but NY had no binding power-plant CO2 EPS in 2009-2010 (Power NY Act signed Aug 4, 2011; 6 NYCRR Part 251 adopted June 28, 2012, eff. July 12, 2012); "
                "(3) NM missed in 2019-2020 despite Energy Transition Act SB 489 (signed Mar 22, 2019) enacting an explicit 1,100 lbs CO2/MWh EPS for coal EGUs (eff. Jan 1, 2023 via NMAC 20.2.101); "
                "(4) MA omitted in 2001-2008 despite 310 CMR 7.29 (May 11, 2001) imposing an explicit 1,800 lbs CO2/MWh EPS on 6 major power plants (compliance 2006-2008; explicitly sunset Dec 31, 2008 upon RGGI launch). "
                "Confirmed MT HB 25 (2007, MCA 69-8-421(8)) was NOT repealed and remains active through 2026."
            ),
            "definitional_notes": (
                "Strict facility-level power-plant CO2 emissions performance standards (numeric lbs CO2/MWh cap or plant-level CCS/CO2 mandate), strictly separated from utility-level 100% CES mandates (captured in w4_rps_ces_flag). "
                "Post-B&W adoption: NJ adopted N.J.A.C. 7:27F on Dec 2, 2022 (eff. Jan 3, 2023: 860 lbs/MWh new EGUs; 1,700/1,300/1,000 lbs/MWh existing EGUs). "
                "Strengthenings among existing adopters: IL CEJA (2021, 415 ILCS 5/9.15), OR HB 2021 (2021 EFSC new-fossil ban), WA Commerce update (876 lbs/MWh Jan 2025). "
                "Both enactment-based (ghg_standards_audited) and effective-based (ghg_standards_audited_effective) columns included: 8 active states in 2026 (CA, IL, MT, NJ, NM, NY, OR, WA)."
            ),
            "last_verified_year_2026": "2026",
            "primary_sources_2026": (
                "State statutes and air regulations: CA SB 1368, OR HB 3283/SB 101/HB 2021, WA HB 3141/SB 6001/RCW 80.80.040, MT HB 25 (MCA 69-8-421), "
                "IL SB 1987 & CEJA (415 ILCS 5/9.15), NY ECL 19-0312 & 6 NYCRR Part 251, NM SB 489 & NMAC 20.2.101, NJ N.J.A.C. 7:27F (NJ PACT), MA 310 CMR 7.29 & 7.74."
            ),
        },
        {
            "variable": "w_ghg_targets_21",
            "bw_source_url": "https://www.c2es.org/document/greenhouse-gas-emissions-targets/",
            "url_status": "200 (live; updated August 2025; embedded CARTO map + PNG at https://www.c2es.org/wp-content/uploads/2024/08/GHG-2024.png)",
            "validation_status": "verified_with_missing_dc_and_12_jurisdiction_historical_errors",
            "historical_discrepancies_1998_2020": (
                "12 jurisdictions (98 state-year cells + missing DC) had discrepancies in B&W 1998-2020: "
                "5 definite legal errors: (1) CA 2005 coded 2 (EO S-3-05 was 1; AB 32 statutory in 2006); "
                "(2) VT 2005 coded 2 (EO 07-05 was 1; Act 168 statutory in 2006) + 2001-2004 NEG-ECP=1; "
                "(3) CT 2004-2007 coded 0 (missed PA 04-252 statutory target enacted June 2004); "
                "(4) VA 2001-2006 & 2010-2019 coded 1 (no 2001 target; EO 59 Dec 2007 lapsed Jan 2010; 2020=2 CONFIRMED via SB 94/HB 714); "
                "(5) DC completely omitted from raw file (audited 0 in 1998-2012, 1 in 2013-2020 via Sustainable DC / Mayor's Order 2017-142). "
                "Plus 7 consistency fixes aligning with C2ES: AZ missed 2010 reversal (EO 2010-06/14 -> 0); NH & RI 2001 NEG-ECP non-binding resolution -> 0; "
                "MT 2020 recommended-only plan -> 0; IL uncodified/USCA-only -> 0; MA 2004-2007 Romney Climate Protection Plan -> 1; MI 2011-2019 ED 2009-4 lapse -> 0. "
                "Confirmed WA 2007=2 IS CORRECT (ESSB 6001 codified RCW 80.80.020 in May 2007)."
            ),
            "definitional_notes": (
                "Ordinal statewide economy-wide GHG reduction target: 0=none (or recommended-only / power-sector-only), 1=executive order/directive, 2=statutory/PUC order. "
                "Exact 1-to-1 match with C2ES 2024/2025 map ('22 states + DC' active prior to LA's Aug 2024 EO expiration, plus 3 recommended-only states KY, MT, NH coded 0). "
                "3 code-level transitions in 2021-2026: DC 1->2 (2022 Climate Commitment Amendment Act B24-0267), DE 1->2 (2023 HB 99 Climate Change Solutions Act), "
                "LA 1->0 (EO JBE 2020-18 automatically expired Aug 2, 2024 under La. R.S. 49:215(C)). "
                "2026 audited totals (51 jurisdictions): 18 statutory (2), 4 executive (1: MI, NC, NM, PA), 29 none (0). "
                "Notable 2021-2026 non-tier updates: statutory strengthenings in MA/RI (2021), CA/HI/MD/ME (2022), CO/MN (2023), CT (2025), NY CLCPA budget amendment (May 2026); NM SB 18 failed Feb 2026; FL HB 1217 banned net-zero policies Apr 2026."
            ),
            "last_verified_year_2026": "2026",
            "primary_sources_2026": (
                "C2ES U.S. State Greenhouse Gas Emissions Targets (Aug 2025, https://www.c2es.org/document/greenhouse-gas-emissions-targets/); "
                "U.S. Climate Alliance; state statutes and executive order archives (DC Law 24-176, DE HB 99, La. R.S. 49:215(C), VA Code 45.2-1706.1, WA ESSB 6001, CT PA 04-252 & PA 25-125, MD SB 528, CA AB 1279, RI Act on Climate, FL HB 1217)."
            ),
        },
    ]

    val_cols = [
        "variable", "bw_source_url", "url_status", "validation_status",
        "historical_discrepancies_1998_2020", "definitional_notes",
        "last_verified_year_2026", "primary_sources_2026",
    ]
    with open(OUT_VAL, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=val_cols)
        w.writeheader()
        for r in val_rows:
            w.writerow(r)
    print(f"Wrote {OUT_VAL}: {len(val_rows)} rows")

    # =========================================================================
    # AUTOMATED INTEGRITY & CROSS-CONSISTENCY VERIFICATION
    # =========================================================================
    print("\n--- RUNNING VERIFICATION CHECKS ---")
    # 1. Verify B&W-consistent columns match raw B&W CSVs 100% identically on 1998-2020
    for name, bw_d, raw_d in [
        ("w4_environment_state_rps_21", p1_bw, raw_rps_ord),
        ("x_RPS_targets_bindingonly", p2_bw, raw_rps_pct),
        ("environment_ghg_cap_21", p3_bw, raw_ghg_cap),
        ("ghg_standards_21", p4_bw, raw_ghg_std),
        ("w_ghg_targets_21", p5_bw, raw_ghg_tgt),
    ]:
        diffs = sum(1 for a in ABBS for y in BW_YEARS if bw_d[(a, y)] != raw_d[(a, y)])
        assert diffs == 0, f"B&W reproduction mismatch in {name}: {diffs} cells"
        print(f"  [PASS] {name} reproduces B&W raw 1998-2020 bit-for-bit (0 diffs)")

    # 2. Verify zero NA values in all core audited columns across all 1,479 state-years
    for name, d in [
        ("w4_rps_audited", p1_aud),
        ("w4_rps_ces_flag", p1_ces_flag),
        ("x_rps_binding_audited", p2_aud),
        ("environment_ghg_cap_audited", p3_aud_eff),
        ("environment_ghg_cap_audited_enactment", p3_aud_en),
        ("ghg_standards_audited", p4_aud_en),
        ("ghg_standards_audited_effective", p4_aud_eff),
        ("w_ghg_targets_audited", p5_aud),
    ]:
        nas = sum(1 for a in ABBS for y in YEARS if d[(a, y)] is None)
        assert nas == 0, f"Unexpected NAs in {name}: {nas}"
        print(f"  [PASS] {name}: 1,479/1,479 non-NA cells")

    # 3. Cross-policy logical check: whenever x_rps_binding_audited > 0, w4_rps_audited MUST be >= 2
    inconsistencies = 0
    for a in ABBS:
        for y in YEARS:
            pct = p2_aud[(a, y)]
            ord_v = p1_aud[(a, y)]
            if pct > 0 and ord_v < 2:
                inconsistencies += 1
                print(f"  [WARN] x_rps_binding_audited={pct} while w4_rps_audited={ord_v}: {a} {y}")
    assert inconsistencies == 0, f"Found {inconsistencies} cross-policy RPS inconsistencies!"
    print("  [PASS] Cross-policy RPS check: 0 cases with x_rps_binding_audited > 0 and w4_rps_audited < 2")

    # 4. Verify provenance CSV 2021-2026 values match clean panel 100%
    for r in prov_rows:
        abb = r["abb"]
        if abb not in STATES:
            continue
        _, aud_d = panel_lookup[r["variable"]]
        for y in EXT_YEARS:
            expected = fmt(aud_d[(abb, y)])
            got = r[f"val_{y}"]
            assert got == expected, f"Prov mismatch {r['variable']} {abb} {y}: prov={got} panel={expected}"
    print(f"  [PASS] Provenance CSV 2021-2026 values match clean panel 100% across all {len(prov_rows)} rows")

    # 4. Print 2020 vs 2026 summary table
    print("\n--- 2020 (B&W vs Audited) vs 2026 (Audited) CROSS-SECTION SUMMARY (51 jurisdictions) ---")
    print("Policy 1 (w4_rps): 2020 B&W  =", {v: sum(p1_bw[(a,2020)]==v for a in ABBS) for v in [0,1,2,3]})
    print("Policy 1 (w4_rps): 2020 Aud  =", {v: sum(p1_aud[(a,2020)]==v for a in ABBS) for v in [0,1,2,3]})
    print("Policy 1 (w4_rps): 2026 Aud  =", {v: sum(p1_aud[(a,2026)]==v for a in ABBS) for v in [0,1,2,3]})
    print("Policy 1 100% flags 2026     = RPS-only:", sum(p1_rps100_flag[(a,2026)] for a in ABBS),
          "CES:", sum(p1_ces_flag[(a,2026)] for a in ABBS),
          "Voluntary:", sum(p1_vol100_flag[(a,2026)] for a in ABBS))
    print("Policy 2 (x_rps > 0): 2020 B&W =", sum((p2_bw[(a,2020)] or 0)>0 for a in ABBS),
          "| 2026 Aud =", sum(p2_aud[(a,2026)]>0 for a in ABBS),
          "| mean(2026, all 51) =", round(sum(p2_aud[(a,2026)] for a in ABBS)/51, 2),
          "| mean(2026, >0) =", round(sum(p2_aud[(a,2026)] for a in ABBS)/sum(p2_aud[(a,2026)]>0 for a in ABBS), 2))
    print("Policy 3 (ghg_cap=1): 2020 B&W =", sum(p3_bw[(a,2020)]==1 for a in ABBS),
          "| 2020 Aud(eff) =", sum(p3_aud_eff[(a,2020)]==1 for a in ABBS),
          "| 2020 Aud(en) =", sum(p3_aud_en[(a,2020)]==1 for a in ABBS),
          "| 2026 Aud(eff) =", sum(p3_aud_eff[(a,2026)]==1 for a in ABBS))
    print("Policy 4 (ghg_std=1): 2020 B&W =", sum(p4_bw[(a,2020)]==1 for a in ABBS), "(DC=NA)",
          "| 2020 Aud(en) =", sum(p4_aud_en[(a,2020)]==1 for a in ABBS),
          "| 2026 Aud(en/eff) =", sum(p4_aud_en[(a,2026)]==1 for a in ABBS))
    print("Policy 5 (ghg_tgt): 2020 B&W =", {v: sum(p5_bw[(a,2020)]==v for a in ABBS) for v in [0,1,2,None]})
    print("Policy 5 (ghg_tgt): 2020 Aud =", {v: sum(p5_aud[(a,2020)]==v for a in ABBS) for v in [0,1,2]})
    print("Policy 5 (ghg_tgt): 2026 Aud =", {v: sum(p5_aud[(a,2026)]==v for a in ABBS) for v in [0,1,2]})


if __name__ == "__main__":
    main()
