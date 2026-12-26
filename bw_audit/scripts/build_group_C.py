#!/usr/bin/env python3
"""
Build and verify audited + extended Policy Group C (1998-2026) for the
Bergquist & Warshaw (2023) audit and extension project.

Group C policies:
  1. community_solar
  2. netmeter_yearadopted_21 (+ companion netmeter_retail_vs_netbilling)
  3. pace_21
  4. w_Environment_Solar_TaxCredit_21
  5. w_mgpo_21

Outputs:
  - /Users/bohrnsen/Documents/GitHub/thesis/bw_audit/logs/validation_group_C.csv
  - /Users/bohrnsen/Documents/GitHub/thesis/bw_audit/logs/extension_group_C_provenance.csv
  - /Users/bohrnsen/Documents/GitHub/thesis/bw_audit/data_clean/policies_group_C_1998_2026.csv
"""

import csv
import os
from collections import Counter

RAW_DIR = "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication/policy_data"
AUDIT_DIR = "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit"
GROUP_E_PATH = os.path.join(AUDIT_DIR, "data_clean", "policies_group_E_1998_2026.csv")

OUT_VAL = os.path.join(AUDIT_DIR, "logs", "validation_group_C.csv")
OUT_PROV = os.path.join(AUDIT_DIR, "logs", "extension_group_C_provenance.csv")
OUT_PANEL = os.path.join(AUDIT_DIR, "data_clean", "policies_group_C_1998_2026.csv")

YEARS = list(range(1998, 2027))

STATE_NAMES = {
    "AK": "Alaska", "AL": "Alabama", "AR": "Arkansas", "AZ": "Arizona",
    "CA": "California", "CO": "Colorado", "CT": "Connecticut",
    "DC": "District of Columbia", "DE": "Delaware", "FL": "Florida",
    "GA": "Georgia", "HI": "Hawaii", "IA": "Iowa", "ID": "Idaho",
    "IL": "Illinois", "IN": "Indiana", "KS": "Kansas", "KY": "Kentucky",
    "LA": "Louisiana", "MA": "Massachusetts", "MD": "Maryland", "ME": "Maine",
    "MI": "Michigan", "MN": "Minnesota", "MO": "Missouri", "MS": "Mississippi",
    "MT": "Montana", "NC": "North Carolina", "ND": "North Dakota",
    "NE": "Nebraska", "NH": "New Hampshire", "NJ": "New Jersey",
    "NM": "New Mexico", "NV": "Nevada", "NY": "New York", "OH": "Ohio",
    "OK": "Oklahoma", "OR": "Oregon", "PA": "Pennsylvania",
    "RI": "Rhode Island", "SC": "South Carolina", "SD": "South Dakota",
    "TN": "Tennessee", "TX": "Texas", "UT": "Utah", "VA": "Virginia",
    "VT": "Vermont", "WA": "Washington", "WI": "Wisconsin",
    "WV": "West Virginia", "WY": "Wyoming",
}
STATES = sorted(STATE_NAMES.keys())
assert len(STATES) == 51


def load_bw_raw(filename):
    """Load a B&W raw wide CSV into dict[(abb, year)] -> int."""
    path = os.path.join(RAW_DIR, filename)
    out = {}
    with open(path, newline="", encoding="utf-8-sig") as f:
        reader = csv.DictReader(f)
        for row in reader:
            abb = (row.get("abb") or "").strip()
            if abb not in STATE_NAMES:
                continue
            for k, v in row.items():
                if k and k.strip().isdigit():
                    yr = int(k.strip())
                    vs = (v or "").strip()
                    if vs != "":
                        out[(abb, yr)] = int(float(vs))
    return out


def build_panel():
    bw_cs = load_bw_raw("community_solar.csv")
    bw_nm = load_bw_raw("netmeter_yearadopted_21.csv")
    bw_pace = load_bw_raw("pace_21.csv")
    bw_tax = load_bw_raw("w_Environment_Solar_TaxCredit_21.csv")
    bw_mgpo = load_bw_raw("w_mgpo_21.csv")

    # Initialize audited series from B&W 1998-2020 (carrying 2020 forward to 2026 as baseline)
    cs = {}
    nm = {}
    pace = {}
    tax = {}
    mgpo = {}

    for st in STATES:
        for yr in YEARS:
            # 1. community_solar: B&W raw begins in 2008; pre-2008 is factually 0 (first US law was MA SB 2768 in 2008)
            if yr < 2008:
                cs[(st, yr)] = 0
            elif yr <= 2020:
                cs[(st, yr)] = bw_cs[(st, yr)]
            else:
                cs[(st, yr)] = bw_cs[(st, 2020)]

            # 2. netmeter_yearadopted_21
            nm[(st, yr)] = bw_nm[(st, min(yr, 2020))]

            # 3. pace_21
            pace[(st, yr)] = bw_pace[(st, min(yr, 2020))]

            # 4. w_Environment_Solar_TaxCredit_21 (DC missing in B&W -> init 0)
            if st == "DC":
                tax[(st, yr)] = 0
            else:
                tax[(st, yr)] = bw_tax[(st, min(yr, 2020))]

            # 5. w_mgpo_21 (DC missing in B&W -> init 0)
            if st == "DC":
                mgpo[(st, yr)] = 0
            else:
                mgpo[(st, yr)] = bw_mgpo[(st, min(yr, 2020))]

    # =========================================================================
    # POLICY 1: community_solar — Historical Fixes & 2021-2026 Extensions
    # Sources: NLR Sharing the Sun State Policy Tracker Q4 2025/Q1 2026 (v3.0),
    #          NREL/PR-6A20-80246 (July 2021), DSIRE Community Solar (May 2026)
    # =========================================================================
    # Historical fixes (1998-2020):
    # - NV: AB 465 (Expanded Solar Access Program) enacted June 2019; missed by B&W despite NREL 80246 p.13 showing NV=Yes
    for yr in range(2019, 2027):
        cs[("NV", yr)] = 1
    # - DC: Community Renewable Energy Amendment Act (CREA, D.C. Law 20-47) enacted 2013 (eff. Dec 13, 2013); B&W lagged to 2016
    for yr in range(2013, 2027):
        cs[("DC", yr)] = 1
    # - SC: Act 236 (Distributed Energy Resource Program Act) enacted 2014 (utility programs launched 2015); B&W lagged to 2019 (Act 62)
    for yr in range(2014, 2027):
        cs[("SC", yr)] = 1

    # Extensions (2021-2026):
    # - NM: SB 84 (Community Solar Act) signed April 5, 2021 (also already present in B&W raw 2021-2022 columns)
    for yr in range(2021, 2027):
        cs[("NM", yr)] = 1
    # - AK: SB 152 (SAVE Act) signed August 2024; RCA Docket R-24-004 rules 2025
    for yr in range(2024, 2027):
        cs[("AK", yr)] = 1

    # =========================================================================
    # POLICY 2: netmeter_yearadopted_21 + netmeter_retail_vs_netbilling
    # Sources: DSIRE Net Metering Map (Nov 2026), DSIRE DG Credit Rate Map (May 2026),
    #          DSIRE Live Database (type=37, verified 2026), NCCETC 50 States of Solar
    # =========================================================================
    # Historical fix:
    # - MS: MPSC adopted statewide net billing & interconnection rule Dec 3, 2015 (Docket 2011-AD-2, eff. Jan 3-4, 2016); B&W froze at 2014
    for yr in range(2015, 2027):
        nm[("MS", yr)] = 1

    # Companion column: netmeter_retail_vs_netbilling
    # Clean regime vocabulary:
    #   none                            = no statewide policy and no IOU NEM/DG tariff
    #   utility_avoided_cost_no_mandate = no statewide mandate; IOUs offer avoided-cost buyback only (AL, SD)
    #   utility_only_voluntary          = no statewide mandate; IOUs/REPs offer voluntary or docket-specific NEM/buyback (ID, TX)
    #   utility_only_mixed              = no statewide mandate; IOUs split between NEM and net billing (ID from 2024, TX ERCOT/non-ERCOT)
    #   retail_nem                      = statewide full 1:1 retail-rate net metering
    #   tou_retail_nem                  = statewide TOU retail-rate Solar Choice successor tariff (SC 2021+, NC 2023+)
    #   mixed_nem_netbilling            = statewide policy split across IOUs/classes or tiered credit (NV 2017+, NY 2017+, NH 2017+, OR 2024+)
    #   net_billing_dg_tariff           = statewide net billing / avoided-cost / supply-only / adjusted-credit DG tariff
    nm_regime = {}
    for st in STATES:
        for yr in YEARS:
            if nm[(st, yr)] == 1:
                nm_regime[(st, yr)] = "retail_nem"
            else:
                nm_regime[(st, yr)] = "none"

    # Non-mandated states (nm == 0 through 2026):
    for yr in YEARS:
        nm_regime[("AL", yr)] = "utility_avoided_cost_no_mandate"
        nm_regime[("SD", yr)] = "utility_avoided_cost_no_mandate"
        nm_regime[("TN", yr)] = "none"  # Only white state on DSIRE Nov 2026 map (TVA DPP wholesale only)
        nm_regime[("TX", yr)] = "utility_only_voluntary" if yr < 2008 else "utility_only_mixed"
        # ID: Idaho Power/Avista/RMP utility-specific IPUC NEM tariffs from 2001/2002; Idaho Power shifted to net billing Jan 1, 2024
        if yr < 2001:
            nm_regime[("ID", yr)] = "none"
        elif yr < 2024:
            nm_regime[("ID", yr)] = "utility_only_voluntary"
        else:
            nm_regime[("ID", yr)] = "utility_only_mixed"

    # Statewide net billing / DG tariff / mixed transitions (effective year):
    # - GA: 2001 Cogeneration & DG Act was instantaneous/avoided-cost net billing from inception
    for yr in range(2001, 2027):
        nm_regime[("GA", yr)] = "net_billing_dg_tariff"
    # - MS: Dec 2015 MPSC Docket 2011-AD-2 adopted avoided-cost + adder net billing (updated 2022 Docket 2021-AD-19)
    for yr in range(2015, 2027):
        nm_regime[("MS", yr)] = "net_billing_dg_tariff"
    # - HI: Oct 2015 PUC Order 33258 closed NEM -> CGS/CSS/Smart Export/Smart Renewable Energy Tariffs
    for yr in range(2015, 2027):
        nm_regime[("HI", yr)] = "net_billing_dg_tariff"
    # - NV: Dec 2015 PUCN Docket 15-07041 ended retail NEM (2016 avoided-cost net billing); June 2017 AB 405 tiered net billing (95%->75%)
    nm_regime[("NV", 2016)] = "net_billing_dg_tariff"
    for yr in range(2017, 2027):
        nm_regime[("NV", yr)] = "mixed_nem_netbilling"
    # - AZ: Dec 2016 ACC Decision 75859 ended retail NEM -> Resource Comparison Proxy export rate (eff. 2017)
    for yr in range(2017, 2027):
        nm_regime[("AZ", yr)] = "net_billing_dg_tariff"
    # - VT: Jan 1, 2017 PUC Rule 5.100 (Act 99) -> blended residential rate + siting/REC adjustors (solid green on DSIRE Nov 2026)
    for yr in range(2017, 2027):
        nm_regime[("VT", yr)] = "net_billing_dg_tariff"
    # - NY: March 2017 PSC VDER Value Stack for large/CDG while residential stays retail NEM + CBC (hatched on DSIRE Nov 2026)
    for yr in range(2017, 2027):
        nm_regime[("NY", yr)] = "mixed_nem_netbilling"
    # - NH: June 23, 2017 PUC Order 26,029 NEM 2.0 alternative tariff (100% energy+trans + 25% dist; hatched on DSIRE Nov 2026)
    for yr in range(2017, 2027):
        nm_regime[("NH", yr)] = "mixed_nem_netbilling"
    # - UT: Nov 2017 Schedule 135 NEM closed -> Schedule 136 transition (2018-2020) -> Oct 2020 Schedule 137 Export Credit Rate
    for yr in range(2018, 2027):
        nm_regime[("UT", yr)] = "net_billing_dg_tariff"
    # - ME: 2017 PUC gross metering rule (eff. 2018), repealed and retail NEB restored by LD 1711 (2019); LD 1777 (2025) preserved residential NEB
    nm_regime[("ME", 2018)] = "net_billing_dg_tariff"
    # - MI: Dec 2016 PA 342 replaced NEM with inflow/outflow DG tariff (DTE/Consumers implemented 2019-2020)
    for yr in range(2019, 2027):
        nm_regime[("MI", yr)] = "net_billing_dg_tariff"
    # - LA: Sept 19, 2019 LPSC General Order R-33929 replaced NEM with avoided-cost net billing eff. Jan 1, 2020
    for yr in range(2020, 2027):
        nm_regime[("LA", yr)] = "net_billing_dg_tariff"
    # - KY: March 2019 SB 100 ended mandatory 1:1 NEM; PSC approved net billing for major IOUs in 2021
    for yr in range(2021, 2027):
        nm_regime[("KY", yr)] = "net_billing_dg_tariff"
    # - SC: May 2019 Act 62 replaced 1:1 NEM with TOU retail Solar Choice tariff eff. 2021 (blue on DSIRE Nov 2026, TOU green on May 2026 Credit Rate)
    for yr in range(2021, 2027):
        nm_regime[("SC", yr)] = "tou_retail_nem"
    # - IN: 2017 SB 309 / HEA 1421 phased out NEM -> Excess Distributed Generation tariff eff. July 1, 2022
    for yr in range(2022, 2027):
        nm_regime[("IN", yr)] = "net_billing_dg_tariff"
    # - CA: CPUC D.22-12-056 NEM 3.0 / Net Billing Tariff eff. April 15, 2023
    for yr in range(2023, 2027):
        nm_regime[("CA", yr)] = "net_billing_dg_tariff"
    # - NC: HB 589 (2017) -> NCUC approved Duke Energy TOU retail Solar Choice / bridge tariff eff. Oct 1, 2023
    for yr in range(2023, 2027):
        nm_regime[("NC", yr)] = "tou_retail_nem"
    # - AR: March 2023 Act 278 ended 1:1 NEM -> avoided-cost net billing eff. Oct 1, 2024 (after Sept 30, 2024 legacy cutoff)
    for yr in range(2024, 2027):
        nm_regime[("AR", yr)] = "net_billing_dg_tariff"
    # - OR: OPUC Advice 24-01 allowed Idaho Power OR territory to mirror ID net billing in 2024 while PGE/PacifiCorp retain retail NEM (hatched on DSIRE Nov 2026)
    for yr in range(2024, 2027):
        nm_regime[("OR", yr)] = "mixed_nem_netbilling"
    # - IL: CEJA (PA 102-0662) ended full-retail NEM Dec 31, 2024 -> supply-only net billing eff. Jan 1, 2025
    for yr in range(2025, 2027):
        nm_regime[("IL", yr)] = "net_billing_dg_tariff"
    # - WV: WV PSC Case 23-0460-E-42T Mon Power/Potomac Edison net billing eff. Jan 1, 2025; Appalachian Power order Aug 28, 2025 eff. March 1, 2026
    for yr in range(2025, 2027):
        nm_regime[("WV", yr)] = "net_billing_dg_tariff"

    # =========================================================================
    # POLICY 3: pace_21 — Historical Fixes & 2021-2026 Extensions
    # Sources: PACENation Live Database (pacenation.org/pace-programs/, verified 2026),
    #          DSIRE Live Database (type=76, verified 2026), State Statutes
    # =========================================================================
    # Historical fixes (1998-2020):
    # - HI: B&W coded 1976:1 (46-year bug — PACE invented 2007/2008; likely copied from HI solar tax credit 1976).
    #       HI first enacted C-PACE in June 2022 via HB 2088 / Act 183 (statewide HGIA overhaul via Act 41 in 2024).
    for yr in range(1998, 2022):
        pace[("HI", yr)] = 0
    for yr in range(2022, 2027):
        pace[("HI", yr)] = 1

    # - IL: B&W coded 0 through 2020. IL enacted original local PACE in Aug 2009 (PA 96-0481 / SB 583, DSIRE id=3626 start=2009-08-14)
    #       and comprehensive C-PACE Act in Aug 2017 (PA 100-0077 / HB 2831, 50 ILCS 50/1).
    for yr in range(2009, 2027):
        pace[("IL", yr)] = 1

    # - ID: B&W coded 2017:1 (false positive — no 2017 ID PACE law existed). ID first enacted C-PACE in 2024 via HB 624 (eff. July 1, 2024, Idaho Code Title 67 Ch. 38; DSIRE id=22652).
    for yr in range(1998, 2024):
        pace[("ID", yr)] = 0
    for yr in range(2024, 2027):
        pace[("ID", yr)] = 1

    # - CA: B&W coded 2007:1 (AB 811 introduced 2007 / Berkeley pilot Nov 2007); AB 811 signed into law July 21, 2008.
    pace[("CA", 2007)] = 0

    # Extensions (2021-2026):
    # - MT: SB 147 (C-PACE Act) signed April 2021, eff. Jan 1, 2022 (DSIRE id=22653)
    for yr in range(2021, 2027):
        pace[("MT", yr)] = 1
    # - TN: SB 795 / HB 667 (Public Chapter 138, C-PACER Act) enacted 2021, eff. July 1, 2021 (DSIRE id=22590)
    for yr in range(2021, 2027):
        pace[("TN", yr)] = 1
    # - NC: Prior PACE authority (S.L. 2009-525, extended S.L. 2015-121 / SB 284) sunset July 1, 2020 -> 0 in 2021-2023;
    #       re-enacted statewide C-PACE Act July 8, 2024 via SB 802 / S.L. 2024-44 (DSIRE id=22669).
    for yr in range(2021, 2024):
        pace[("NC", yr)] = 0
    for yr in range(2024, 2027):
        pace[("NC", yr)] = 1

    # =========================================================================
    # POLICY 4: w_Environment_Solar_TaxCredit_21 — Historical Fixes & 2021-2026 Extensions
    # Sources: DSIRE Live Database (types 31, 32, 78, 81, verified 2026), State Statutes
    # Scale: 0 = none, 1 = state-approved local option, 2 = state-mandated credit or exemption
    # =========================================================================
    # Historical fixes (1998-2020):
    # - GA: Clean Energy Property Tax Credit (HB 670, 2008) expired Dec 31, 2014; zero residential solar property/sales exemptions (DSIRE n=0).
    for yr in range(2015, 2027):
        tax[("GA", yr)] = 0
    # - KY: Energy Efficiency Products Tax Credit (KRS 141.436, 2008) expired Dec 31, 2015; zero residential solar property/sales exemptions.
    for yr in range(2016, 2027):
        tax[("KY", yr)] = 0
    # - DE: B&W coded 2015:2 (false positive); DE has no residential solar income tax credit, no statutory solar property tax exemption, and no general sales tax (DSIRE n=0).
    for yr in range(2015, 2027):
        tax[("DE", yr)] = 0
    # - LA: B&W had anomalous 1-year dip 2008:0 -> 2009:2; La. R.S. 47:1706 (DSIRE id=888, start=1994-05-11) continuously active 1994-2026.
    tax[("LA", 2008)] = 2
    # - IL: B&W coded 0 for all years; 35 ILCS 200/10-5 (DSIRE id=138, enacted 1977/recodified 1994) provides statewide solar special assessment valuation freeze.
    for yr in range(1998, 2027):
        tax[("IL", yr)] = 2
    # - ME: B&W coded 0 through 2020; LD 1430 / P.L. 2019 c. 440 (36 M.R.S. § 655(1)(Q), DSIRE id=22141, eff. April 1, 2020) enacted statewide solar property tax exemption.
    for yr in range(2020, 2027):
        tax[("ME", yr)] = 2
    # - DC: Omitted (NA) in B&W; B19-0749 (D.C. Code § 47-1508(a)(11), DSIRE id=5245, enacted Dec 2012, eff. FY 2013) enacted 100% solar personal property tax exemption.
    for yr in range(2013, 2027):
        tax[("DC", yr)] = 2

    # Extensions (2021-2026):
    # - MO: RSMo 137.100(10) solar property tax exemption struck down unconstitutional by MO Supreme Court Aug 9, 2022 (Johnson v. Springfield Solar 1, LLC, 648 S.W.3d 101).
    for yr in range(2022, 2027):
        tax[("MO", yr)] = 0
    # - UT: Residential solar PV income tax credit (Utah Code § 59-10-1014, HB 23 of 2018) phased down to $0 eff. Jan 1, 2024; no residential property tax exemption; sales tax exemption (id=1070) is >=2 MW only. (Solar thermal credit survives through Dec 31, 2027 under HB 264.)
    for yr in range(2024, 2027):
        tax[("UT", yr)] = 0

    # =========================================================================
    # POLICY 5: w_mgpo_21 — Historical Fixes & 2021-2026 Extensions
    # Sources: DSIRE Live Database (type=12, verified 2026), Archived C2ES (2017/2019),
    #          CEBA/EPA Utility Green Tariff Tracking & State PUC Orders
    # Scale: 0 = none, 1 = voluntary (PUC-approved utility green tariff), 2 = mandatory
    # =========================================================================
    # Historical fixes (1998-2020):
    # - DC: Omitted (NA) in B&W -> 0 (no statutory Mandatory Utility Green Power Option in DSIRE; restructured retail choice market). Already initialized to 0.
    # - OR: SB 1149 (ORS § 757.603) enacted 1999 (implemented 2002; reinforced by SB 838 in 2007). B&W lagged to 2007.
    for yr in range(1999, 2027):
        mgpo[("OR", yr)] = 2
    # - SC: Act 62 (Energy Freedom Act, May 2019) & PSCSC Docket 2018-320-E authorized Duke Energy Green Source Advantage voluntary green tariff; missed by B&W in 2019-2020.
    for yr in range(2019, 2027):
        mgpo[("SC", yr)] = 1

    # Extensions (2021-2026) — verified PUC-approved voluntary utility green tariffs (0 -> 1):
    # - AR: APSC Docket No. 21-054-TF approved Entergy Arkansas Green Promise green tariff in 2021 (expanded Go ZERO 2023 Docket 23-037-TF).
    for yr in range(2021, 2027):
        mgpo[("AR", yr)] = 1
    # - LA: LPSC order Sept 21, 2022 approved Entergy Louisiana Geaux Green Option (Rider GGO; expanded 2024).
    for yr in range(2022, 2027):
        mgpo[("LA", yr)] = 1
    # - ID: IPUC order approved Idaho Power Clean Energy Your Way (Schedule 62) eff. July 2024.
    for yr in range(2024, 2027):
        mgpo[("ID", yr)] = 1

    # Assemble panel rows
    panel = []
    for st in STATES:
        for yr in YEARS:
            panel.append({
                "abb": st,
                "year": yr,
                "state_name": STATE_NAMES[st],
                "community_solar": cs[(st, yr)],
                "netmeter_yearadopted_21": nm[(st, yr)],
                "netmeter_retail_vs_netbilling": nm_regime[(st, yr)],
                "pace_21": pace[(st, yr)],
                "w_Environment_Solar_TaxCredit_21": tax[(st, yr)],
                "w_mgpo_21": mgpo[(st, yr)],
            })

    return panel, {
        "community_solar": (bw_cs, cs),
        "netmeter_yearadopted_21": (bw_nm, nm),
        "pace_21": (bw_pace, pace),
        "w_Environment_Solar_TaxCredit_21": (bw_tax, tax),
        "w_mgpo_21": (bw_mgpo, mgpo),
    }, nm_regime


def build_validation_rows():
    return [
        {
            "variable": "community_solar",
            "bw_source_url": "https://www.nrel.gov/docs/fy21osti/80246.pdf ; https://www.nrel.gov/docs/fy18osti/70663.pdf",
            "url_status": "DNS_MIGRATED (nrel.gov unresolved; live 200 OK at https://www.nlr.gov/docs/fy21osti/80246.pdf and https://www.nlr.gov/docs/fy18osti/70663.pdf after NREL->NLR domain migration)",
            "validation_status": "AUDITED_AND_EXTENDED_WITH_CORRECTIONS",
            "historical_discrepancies_1998_2020": (
                "1) NV OMISSION: Nevada enacted AB 465 (Expanded Solar Access Program) in June 2019; B&W's own cited NREL 80246 (July 2021, slide 13) maps NV=Yes and NLR Q1 2026 tracker lists NV=2019, yet B&W coded NV=0 for 2008-2022 (corrected NV=1 from 2019). "
                "2) DC TIMING LAG: B&W coded DC=1 starting 2016 (Solar for All launch), whereas DC enacted the Community Renewable Energy Amendment Act (CREA, D.C. Law 20-47) in 2013 (eff. Dec 13, 2013; corrected DC=1 from 2013). "
                "3) SC TIMING LAG: B&W coded SC=1 starting 2019 (Act 62), whereas SC originally authorized utility community solar programs in 2014 via Act 236 (Distributed Energy Resource Program Act; utility programs launched 2015; corrected SC=1 from 2014). "
                "4) RAW CSV CLEANUP: B&W raw community_solar.csv already contained 2021-2022 columns (including NM=1 in 2021-2022) plus a stray Excel sum row ('22') and 3 empty trailing columns, and started in 2008 (pre-2008 coded 0 in extended 1998-2026 panel since MA SB 2768 of 2008 was the first US state law)."
            ),
            "definitional_notes": (
                "Follows B&W and NREL/NLR Sharing the Sun strict legislative criterion ('State has Community Solar Legislation = Yes'): 23 states + DC = 24 jurisdictions in 2026 (AK, CA, CO, CT, DC, DE, HI, IL, MA, MD, ME, MN, NC, NH, NJ, NM, NV, NY, OR, RI, SC, VA, VT, WA). "
                "Distinction vs DSIRE May 2026 map (24 states + DC): DSIRE includes regulatory-only rules without enabling statutes in LA (Sept 2019 LPSC Order R-33929, 300 kW cap, avoided cost; plus New Orleans UD-18-03) and AZ (March 2023 ACC optional policy). Voluntary utility-led markets without state legislation (notably FL SolarTogether, GA, TX, WI) remain coded 0 per NREL. "
                "Verified 2025-2026 non-enactments: MT SB 188 vetoed June 13, 2025 (override failed); PA HB 504 passed House May 2025, expired Nov 30, 2026; OH HB 303 passed House Nov 2025, stalled in Senate 2026; WI AB 493/SB 559 & IA HF 2672 defeated; MI & GA pending."
            ),
            "last_verified_year_2026": "2026",
            "primary_sources_2026": (
                "NLR (formerly NREL) Sharing the Sun State Policies and Programs for Community Solar Tracker Q4 2025 & Q1 2026 v3.0 (https://data.nlr.gov/submissions/249); "
                "NREL/PR-6A20-80246 (https://www.nlr.gov/docs/fy21osti/80246.pdf); "
                "DSIRE Community Solar Policy Map May 2026 (https://ncsolarcen-prod.s3.amazonaws.com/wp-content/uploads/2026/06/CommunitySolarRules_May2026.pdf); "
                "DSIRE Live API type=94 (https://programs.dsireusa.org/system/program?type=94); NM SB 84 (2021); AK SB 152 (2024); NV AB 465 (2019); MT SB 188 veto record (2025)."
            ),
        },
        {
            "variable": "netmeter_yearadopted_21",
            "bw_source_url": "Correlates of State Policy Project (CSPP) [no URL provided in B&W codebook]",
            "url_status": "NO_URL_IN_CODEBOOK (replaced with live 2026 DSIRE Net Metering & DG Credit Rate maps and DSIRE live API type=37, 200 OK)",
            "validation_status": "AUDITED_AND_EXTENDED_WITH_COMPANION_REGIME_FLAG",
            "historical_discrepancies_1998_2020": (
                "1) FROZEN AFTER 2014 (CSPP LAG): B&W last_change_yr was 2014 (SC Act 236). Because CSPP stopped updating net metering, B&W missed Mississippi's statewide net billing & interconnection adoption on Dec 3, 2015 (MPSC Docket No. 2011-AD-2, eff. Jan 3-4, 2016; corrected MS=1 from 2015). "
                "2) UNCAPTURED 2015-2020 ROLLBACKS/TRANSITIONS: B&W's binary variable kept every adopting state at 1 despite major transitions away from 1:1 retail net metering to net billing or DG successor tariffs in HI (Oct 2015), NV (Dec 2015 rollback -> June 2017 AB 405 tiered net billing), AZ (Dec 2016/2017), VT (Jan 2017 Rule 5.100 adjustors), NY (2017 VDER), NH (June 2017 NEM 2.0), UT (Nov 2017 closure -> Oct 2020 Export Credit Rate), ME (2018 gross metering -> 2019 LD 1711 restoration), MI (2016 PA 342 -> 2019 DG tariff), and LA (Sept 2019 -> Jan 2020 avoided-cost net billing)."
            ),
            "definitional_notes": (
                "Under B&W's original binary definition ('1 = net metering or comparable policy adopted'), 45 states + DC = 46 jurisdictions are coded 1 through 2026, while 5 states lack a statewide mandate (AL, ID, SD, TN, TX; DSIRE Nov 2026 & May 2026 notes explicitly confirm ID has utility-specific dockets with no statewide policy, TX has voluntary ERCOT buyback and May 2025 HB 912 cost-benefit rules for non-ERCOT utilities without a statewide mandate, AL/SD have avoided-cost buybacks only, and TN is the sole state with no DG compensation offered). "
                "Because post-2014 policy action overwhelmingly took the form of replacing 1:1 retail NEM with lower-credit net billing / successor DG tariffs rather than repealing DG compensation, we add companion column `netmeter_retail_vs_netbilling` tracking exact annual regimes across all 51 jurisdictions. Its 2026 distribution matches DSIRE Nov 2026 exactly: 26 retail_nem (25 states + DC) + 2 tou_retail_nem (NC, SC) = 27 states + DC solid blue; 14 net_billing_dg_tariff (AR, AZ, CA, GA, HI, IL, IN, KY, LA, MI, MS, UT, VT, WV) + 2 utility_avoided_cost_no_mandate (AL, SD) = 16 states solid green; 4 mixed_nem_netbilling (NH, NV, NY, OR) + 2 utility_only_mixed (ID, TX) = 6 states hatched; 1 none (TN) = 1 state white."
            ),
            "last_verified_year_2026": "2026",
            "primary_sources_2026": (
                "DSIRE Net Metering for Investor-Owned Utilities Map Nov 2026 (https://ncsolarcen-prod.s3.amazonaws.com/wp-content/uploads/2026/11/DSIRE_Net_Metering_Nov2026.pdf); "
                "DSIRE Distributed Generation Customer Credit Rates Map May 2026 (https://ncsolarcen-prod.s3.amazonaws.com/wp-content/uploads/2026/05/NEM_Credit_Rate_May2026-1.pdf); "
                "DSIRE Live API type=37 (73 entries verified through April 2026: https://programs.dsireusa.org/system/program?type=37); "
                "NCCETC 50 States of Solar reports; CA CPUC D.22-12-056 (2023); AR Act 278 (2023); IL CEJA PA 102-0662 (eff. 2025); WV PSC Case 23-0460-E-42T (2025) & AEP Order (Aug 2025/Mar 2026); TX HB 912 (May 2025)."
            ),
        },
        {
            "variable": "pace_21",
            "bw_source_url": "PACENation ; DSIRE [no exact URLs in B&W codebook; live at https://www.pacenation.org/pace-programs/ and https://programs.dsireusa.org/system/program?type=76]",
            "url_status": "200 OK (PACENation live MapSVG data_regions + DSIRE live API type=76 verified 2026)",
            "validation_status": "AUDITED_AND_EXTENDED_WITH_MAJOR_CORRECTIONS",
            "historical_discrepancies_1998_2020": (
                "1) HI 1976 BUG (46-YEAR ERROR): B&W coded HI=1 starting 1976 — 31 years before PACE was invented in Berkeley, CA (2007/2008) — almost certainly copy-pasted from HI's 1976 solar tax credit in w_Environment_Solar_TaxCredit_21. Hawaii enacted GEMS (on-bill financing, not PACE) in 2013 (Act 211) and first authorized C-PACE in June 2022 via HB 2088 / Act 183 (statewide HGIA overhaul Act 41 in 2024). Corrected HI=0 (1998-2021) -> HI=1 (2022-2026). "
                "2) IL 12-YEAR OMISSION: B&W coded IL=0 through 2020, missing BOTH Illinois's original local PACE statute (PA 96-0481 / SB 583, eff. Aug 14, 2009; DSIRE id=3626) AND Illinois's modern C-PACE Act (PA 100-0077 / HB 2831, Aug 11, 2017, 50 ILCS 50/1). Corrected IL=1 from 2009. "
                "3) ID 7-YEAR PREMATURE CODING: B&W coded ID=1 starting 2017, but Idaho had no PACE law in 2017; Idaho first enacted C-PACE in 2024 via HB 624 (eff. July 1, 2024, Idaho Code Title 67 Ch. 38; DSIRE id=22652). Corrected ID=0 (1998-2023) -> ID=1 (2024-2026). "
                "4) CA 1-YEAR TIMING: B&W (following PACENation blurb) coded CA=2007 (AB 811 introduction / Berkeley local pilot announcement), whereas AB 811 was signed July 21, 2008 (corrected CA=1 from 2008). "
                "5) NC SUNSET GAP: NC's early PACE/special assessment authority (S.L. 2009-525, extended by S.L. 2015-121 / SB 284) sunset on July 1, 2020, leaving NC without statutory PACE authority in 2021-2023 until SB 802 / S.L. 2024-44 (signed July 8, 2024) enacted statewide C-PACE."
            ),
            "definitional_notes": (
                "Matches PACENation's live 2026 MapSVG database exactly: 39 states + DC = 40 PACE-enabled jurisdictions in 2026 (37 states + DC with Active Programs, plus AL and VT enabled/expanding; note VT enacted C-PACE S.327/Act 128 in June 2026 on top of its 2009 Act 45 R-PACE law), and 11 states Disabled/not enabled (AZ, IA, IN, KS, LA, MS, ND, SC, SD, WV, WY). "
                "Wyoming caveat: WY enacted a limited local energy loan/assessment law in July 2011 (HB 179, tracked in DSIRE id=4914), but PACENation classifies WY as Disabled (0, no functional PACE program), matching B&W (0); note PACENation summary copy citing '40 states + DC' counts WY or territories differently than its own 51-jurisdiction live map. "
                "Major 2021-2026 C-PACE overhauls in already-enabled states (remain 1): ME (2021 LD 340 C-PACE), NJ (2021 P.L. 2021 c. 201), GA (2024 HB 206), NH (Feb 2025 SB 4 C-PACER), VT (June 2026 S.327 / Act 128 C-PACE)."
            ),
            "last_verified_year_2026": "2026",
            "primary_sources_2026": (
                "PACENation Live PACE Programs Map Database (https://www.pacenation.org/pace-programs/, MapSVG data_regions verified 2026); "
                "DSIRE Live API PACE Financing type=76 (52 entries verified through Jan 2026: https://programs.dsireusa.org/system/program?type=76); "
                "HI HB 2088 / Act 183 (2022) & Act 41 (2024); IL PA 96-0481 (2009) & PA 100-0077 (2017); ID HB 624 (2024); MT SB 147 (2021); TN SB 795 / HB 667 Pub. Ch. 138 (2021); NC S.L. 2015-121 (sunset July 1, 2020) & SB 802 / S.L. 2024-44 (2024); VT S.327 / Act 128 (2026)."
            ),
        },
        {
            "variable": "w_Environment_Solar_TaxCredit_21",
            "bw_source_url": "https://www.sunrun.com/solar-lease/cost-of-solar/state-rebates ; https://www.energysage.com/solar/cost-benefit/solar-incentives-and-rebates/ ; http://www.wholesalesolar.com/states.html",
            "url_status": "DEGRADED_COMMERCIAL_SOURCES (wholesalesolar.com -> unboundsolar.com 404 NOT FOUND; sunrun.com & energysage.com redirect to generic marketing pages; replaced with live 2026 DSIRE types 31, 32, 78, 81)",
            "validation_status": "AUDITED_AND_EXTENDED_WITH_MAJOR_CORRECTIONS_AND_DEFINITIONAL_WARNING",
            "historical_discrepancies_1998_2020": (
                "1) FROZEN AFTER 2015 (COMMERCIAL SOURCE DECAY): B&W last_change_yr was 2015, missing multiple post-2014 expirations and enactments. "
                "2) GA EXPIRED 2014: Clean Energy Property Tax Credit (HB 670, 2008) expired Dec 31, 2014 with no residential solar property/sales exemption (DSIRE 2026 = 0; B&W froze GA=2 through 2020; corrected GA=0 from 2015). "
                "3) KY EXPIRED 2015: Energy Efficiency Products Tax Credit (KRS 141.436, 2008) expired Dec 31, 2015 with no residential solar property/sales exemption (B&W froze KY=2 through 2020; corrected KY=0 from 2016). "
                "4) DE FALSE POSITIVE 2015: B&W coded DE=2 starting 2015 despite DE having no residential solar income tax credit, no statutory solar property tax exemption, and no general sales tax (DSIRE 2026 = 0; corrected DE=0). "
                "5) IL OMISSION: B&W coded IL=0 in all years despite IL's statewide Special Assessment for Solar Energy Systems (35 ILCS 200/10-5, DSIRE id=138, enacted 1977/1994; corrected IL=2 for 1998-2026). "
                "6) ME OMISSION 2020: Maine enacted a statewide Solar & Wind Property Tax Exemption (LD 1430 / P.L. 2019 c. 440, 36 M.R.S. § 655(1)(Q), eff. April 1, 2020, DSIRE id=22141; corrected ME=2 from 2020). "
                "7) DC OMITTED (NA): DC enacted a 100% solar personal property tax exemption in Dec 2012 (B19-0749, D.C. Code § 47-1508(a)(11), DSIRE id=5245; added DC=0 for 1998-2012, DC=2 for 2013-2026). "
                "8) LA 2008 ARTIFACT: B&W coded a 1-year reversal LA 2008:0 -> 2009:2 despite La. R.S. 47:1706 (DSIRE id=888) being continuously active since May 1994 (corrected LA=2 in 2008)."
            ),
            "definitional_notes": (
                "SEVERE DEFINITIONAL HETEROGENEITY: Despite the variable name 'Solar_TaxCredit', B&W coded 37 states as 2 in 2020 even though fewer than 10 states offered residential solar income tax credits. Full 51-jurisdiction verification against live 2026 DSIRE confirms B&W's scale operationally bundles ANY residential solar income tax credit, statewide property tax exemption, OR statewide sales tax exemption into 2, and local-option property tax exemptions (AK, NH, VA) into 1. "
                "Contamination caveats preserved for comparability with B&W baseline (flagged transparently): (a) NV (coded 2 since 1983, DSIRE id=158) applies to commercial/industrial/agricultural buildings, not residential; (b) NE (coded 2 since 2007, Neb. Rev. Stat. § 77-27,235) was a tiny-cap ($50k) production credit, later joined by a residential <=25 kW property tax exemption (LB 424 eff. 2016, DSIRE id=4946); (c) ID has a Residential Alternative Energy Tax Deduction since 1976 (Idaho Code § 63-3022C, DSIRE id=137) — a deduction, not a credit/exemption, kept 0 per B&W. "
                "2021-2026 verified reversals: MO dropped 2->0 in 2022 after the Missouri Supreme Court struck down RSMo 137.100(10) as unconstitutional (Johnson v. Springfield Solar 1, LLC, Aug 9, 2022); UT dropped 2->0 in 2024 for residential solar PV after HB 23 (2018) phased the PV credit to $0 on Jan 1, 2024 (note: Utah's solar thermal credit survives through Dec 31, 2027 per HB 264; sales tax exemption id=1070 is >=2 MW only). "
                "States whose income tax credit expired (LA 2017, NC 2015, OR 2017, IA 2021, MT 2022) remain coded 2 because statewide residential solar property/sales tax exemptions remained active in live 2026 DSIRE. Federal context: federal Section 25D 30% residential solar credit expired Dec 31, 2025 (P.L. 119-21). Unverified pre-2015 historical start years of property/sales tax exemptions in unchanged B&W baseline states inherit B&W's pre-2016 coding."
            ),
            "last_verified_year_2026": "2026",
            "primary_sources_2026": (
                "DSIRE Live API Personal Tax Credits type=31, Personal Tax Deductions type=32, Property Tax Incentives type=78, Sales Tax Incentives type=81 (all 51 jurisdictions cross-checked through Sept 2026: https://programs.dsireusa.org/system/program); "
                "DSIRE Solar PV Incentives Summary Map April 2026 (https://ncsolarcen-prod.s3.amazonaws.com/wp-content/uploads/2026/04/DSIRE_PV_April2026.pdf); "
                "Johnson v. Springfield Solar 1, LLC, 648 S.W.3d 101 (Mo. banc Aug 9, 2022); UT HB 23 (2018) & HB 264 (2025); ME LD 1430 / P.L. 2019 c. 440; IL 35 ILCS 200/10-5; DC B19-0749 (2012) & Act 26-145; NM SB 29 (2020) & HB 252 (2024); SC HB 3354 (2021)."
            ),
        },
        {
            "variable": "w_mgpo_21",
            "bw_source_url": "https://www.c2es.org/document/green-pricing-programs/ ; Morey & Kirsch (2016)",
            "url_status": "404 NOT FOUND (dead on C2ES; Wayback Machine 2019 snapshot shows page was last updated March 2017; replaced with live 2026 DSIRE type=12 and CEBA/EPA Utility Green Tariff tracking)",
            "validation_status": "AUDITED_AND_EXTENDED_WITH_CONCEPTUAL_WARNING",
            "historical_discrepancies_1998_2020": (
                "1) DC OMITTED (NA): B&W omitted DC (n=50); live DSIRE type=12 confirms DC has no statutory Mandatory Utility Green Power Option (restructured retail choice market; added DC=0 for 1998-2026). "
                "2) OR TIMING LAG (8 YRS): B&W coded OR=2 starting 2007 (SB 838 reinforcement), whereas Oregon originally enacted its Mandatory Utility Green Power Option in 1999 restructuring legislation (SB 1149, ORS § 757.603, implemented 2002; DSIRE id=2763). Corrected OR=2 from 1999 for consistency with B&W's enactment-year coding (WA 2001, CT 2003, VA 2007). "
                "3) SC VOLUNTARY GREEN TARIFF OMISSION 2019: South Carolina Act 62 (May 2019) & PSCSC Docket 2018-320-E authorized Duke Energy Green Source Advantage voluntary green tariff; missed by B&W in 2019-2020 (corrected SC=1 from 2019). "
                "4) DSIRE vs C2ES MANDATORY COUNT: Live 2026 DSIRE type=12 lists 8 states with active standalone Mandatory Utility Green Power Option statutes (CO, IA, ME, MT, NM, OR, VA, WA), whereas B&W (following C2ES March 2017) coded 12 states as 2 (also including CT, DE, MN, VT, whose green power choice provisions are embedded in restructuring/RPS/rate-option statutes such as Minn. Stat. § 216B.169 and 30 V.S.A. § 8003). All 12 mandatory states are retained at 2 through 2026 because none repealed their underlying statutes (ME renewed its program in 2021; MN § 216B.169 remains active)."
            ),
            "definitional_notes": (
                "CONCEPTUAL CONTAMINATION OF THE '1 = VOLUNTARY' TIER: B&W's value 2 captures genuine state statutory mandates requiring utilities to offer green pricing options (12 states: CO, CT, DE, IA, ME, MN, MT, NM, OR, VA, VT, WA; zero new statutory mandates and zero repeals in 2021-2026). "
                "However, B&W's value 1 ('voluntary': 13 states in B&W 2020 — FL, GA, KS, KY, MI, MO, NC, NE, NJ, NV, UT, WI, WY) is NOT a state legislative policy: inspection of exact transition years (NC/NV 2013, UT 2015, WY 2016, GA/MI/NE/WI 2017, KS/KY/MO 2018, FL 2020) reveals B&W imported WRI/REBA/CEBA's tracker of PUC-approved regulated-utility corporate 'green tariffs' (plus NJ's 2006 CleanPower Choice). Meanwhile, restructured/retail-choice states (CA, NY, MA, IL, MD, PA, OH, TX, DC) where customers can purchase 100% green power via competitive suppliers or CCAs are coded 0! "
                "For 2021-2026 extension, we add only regulated-state utility green tariffs with verified formal PUC approval orders (AR 2021 APSC Docket 21-054-TF Entergy Green Promise; LA 2022 LPSC Sept 21, 2022 Entergy Geaux Green Rider GGO; ID 2024 IPUC July 2024 Idaho Power Clean Energy Your Way Schedule 62) and intentionally do NOT guess dates for states with ad-hoc special contracts or legacy riders (AL, AZ, IN, MS, OK, WV), which remain 0 with this limitation flagged. Analysts using w_mgpo_21 in causal or IRT models should strongly consider dichotomizing at >=2 (statutory mandatory green power option only)."
            ),
            "last_verified_year_2026": "2026",
            "primary_sources_2026": (
                "DSIRE Live API Mandatory Utility Green Power Option type=12 (8 active standalone statutes verified through Jan 2026: https://programs.dsireusa.org/system/program?type=12); "
                "Archived C2ES Green Pricing Programs (Wayback Machine June 2019 snapshot of March 2017 update); "
                "Clean Energy Buyers Association (CEBA, formerly WRI/REBA) U.S. Utility Green Tariff Report (2023-2025); "
                "OR SB 1149 / ORS § 757.603 (1999); SC Act 62 (2019) & PSCSC Docket 2018-320-E; AR APSC Docket 21-054-TF (2021) & 23-037-TF (2023); LA LPSC Entergy Geaux Green Order (Sept 21, 2022); ID IPUC Idaho Power Schedule 62 (July 2024)."
            ),
        },
    ]


def build_provenance_rows(series_map, nm_regime):
    """Build complete provenance log covering EVERY historical fix and 2021-2026 extension/transition."""
    rows = []

    def add(var, abb, ctype, yr_en, yr_eff, old_bw_2020, new_val, bill, url, notes, vals_21_26=None):
        if vals_21_26 is None:
            if var == "netmeter_retail_vs_netbilling":
                vals = [nm_regime[(abb, y)] for y in range(2021, 2027)]
            else:
                _, cur = series_map[var]
                vals = [cur[(abb, y)] for y in range(2021, 2027)]
        else:
            vals = vals_21_26
        rows.append({
            "variable": var,
            "abb": abb,
            "change_type": ctype,
            "year_enacted": yr_en,
            "year_effective": yr_eff,
            "old_val_bw_2020": old_bw_2020,
            "new_val": new_val,
            "val_2021": vals[0],
            "val_2022": vals[1],
            "val_2023": vals[2],
            "val_2024": vals[3],
            "val_2025": vals[4],
            "val_2026": vals[5],
            "bill_or_order": bill,
            "source_url": url,
            "notes": notes,
        })

    # --- 1. community_solar ---
    add("community_solar", "DC", "historical_timing_correction", 2013, 2013, 1, 1,
        "Community Renewable Energy Amendment Act of 2013 (CREA, D.C. Law 20-47)",
        "https://data.nlr.gov/submissions/249",
        "B&W coded DC=1 starting 2016 (Solar for All launch). NLR Policy Tracker & DSIRE id=22455 (start=2013-12-13) confirm enabling law enacted 2013. Corrected 2013-2015 from 0 to 1.")
    add("community_solar", "SC", "historical_timing_correction", 2014, 2015, 1, 1,
        "Act 236 (Distributed Energy Resource Program Act, 2014); expanded by Act 62 (2019)",
        "https://data.nlr.gov/submissions/249",
        "B&W coded SC=1 starting 2019 (Act 62). NLR Policy Tracker lists Act 236 (2014) as initial community solar legislation with utility programs launching July 2015. Corrected 2014-2018 from 0 to 1.")
    add("community_solar", "NV", "historical_omission_correction", 2019, 2021, 0, 1,
        "AB 465 (Expanded Solar Access Program, signed June 2019; PUCN Dockets 19-06028 / 20-12003)",
        "https://www.nlr.gov/docs/fy21osti/80246.pdf",
        "CRITICAL OMISSION: B&W's own cited NREL 80246 (July 2021, slide 13) maps NV=Yes and NLR Q1 2026 tracker confirms 2019 legislation, yet B&W coded NV=0 through 2022. Corrected NV=1 starting 2019.")
    add("community_solar", "NM", "enactment", 2021, 2022, 0, 1,
        "SB 84 (Community Solar Act, signed April 5, 2021; 17.9.573 NMAC eff. July 12, 2022)",
        "https://data.nlr.gov/submissions/249",
        "Statewide third-party community solar enabling legislation with 30% LMI mandate. Already present in B&W raw community_solar.csv 2021-2022 columns; verified active through 2026.")
    add("community_solar", "AK", "enactment", 2024, 2025, 0, 1,
        "SB 152 (Saving Alaskans Money with Voluntary Community Energy / SAVE Act, signed Aug 2024; RCA Docket R-24-004)",
        "https://data.nlr.gov/submissions/249",
        "Authorizes community energy facilities and virtual net metering across Railbelt utilities; RCA rules finalized 2025; first project online Aug 2025.")
    add("community_solar", "MT", "failed_or_vetoed_bill", 2025, "NA", 0, 0,
        "SB 188 (Montana Solar Shares Act — VETOED by Gov. Greg Gianforte June 13, 2025; override failed)",
        "https://legiscan.com/MT/bill/SB188/2025",
        "Passed legislature with 100 votes but vetoed; mailed veto override poll failed. Remains 0 through 2026 (logged to prevent false-positive coding from mid-2025 press reports).")
    add("community_solar", "PA", "failed_or_vetoed_bill", 2025, "NA", 0, 0,
        "HB 504 (Community Energy Act — passed House May 2025, expired Nov 30, 2026 without Senate vote)",
        "https://www.palegis.us/",
        "Did not become law during 2025-2026 session; remains 0 through 2026.")
    add("community_solar", "OH", "failed_or_vetoed_bill", 2025, "NA", 0, 0,
        "HB 303 (Community Energy Pilot Program — passed House Nov 2025, stalled in Senate Energy Committee 2026)",
        "https://www.legislature.ohio.gov/",
        "Not signed into law as of late 2026; remains 0 through 2026.")

    # --- 2. netmeter_yearadopted_21 ---
    add("netmeter_yearadopted_21", "MS", "historical_omission_correction", 2015, 2016, 0, 1,
        "MPSC Net Metering and Interconnection Rule, Docket No. 2011-AD-2 (adopted Dec 3, 2015, eff. Jan 3-4, 2016; updated 2022 Docket 2021-AD-19)",
        "https://programs.dsireusa.org/system/program/detail/5841",
        "B&W froze netmeter_yearadopted_21 at 2014 (CSPP cutoff) and missed Mississippi's Dec 2015 statewide DG/net billing rule. Corrected MS=1 starting 2015 (net_billing_dg_tariff in companion column).")
    add("netmeter_yearadopted_21", "TX", "verified_no_statewide_mandate", 2025, 2025, 0, 0,
        "HB 912 (89th Leg., signed May 2025, amending Tex. Util. Code § 39.554)",
        "https://ncsolarcen-prod.s3.amazonaws.com/wp-content/uploads/2026/05/NEM_Credit_Rate_May2026-1.pdf",
        "DSIRE May & Nov 2026 confirm TX still has no statewide NEM mandate (ERCOT REPs set buyback voluntarily); HB 912 requires cost-benefit filings before PUCT approves alternative DG compensation outside ERCOT. Remains 0.")
    add("netmeter_yearadopted_21", "ID", "verified_no_statewide_mandate", 2023, 2024, 0, 0,
        "IPUC Order No. 35618 / 36048 (Idaho Power net billing transition eff. Jan 1, 2024)",
        "https://ncsolarcen-prod.s3.amazonaws.com/wp-content/uploads/2026/05/NEM_Credit_Rate_May2026-1.pdf",
        "DSIRE May 2026 explicitly confirms 'no statewide net metering policy exists' (utility-specific IPUC dockets only). Remains 0 in binary column; companion flag records transition from utility_only_voluntary to utility_only_mixed in 2024.")

    # --- 2b. netmeter_retail_vs_netbilling (all major NEM -> net billing / successor tariff transitions) ---
    nm_transitions = [
        ("HI", "nem_to_netbilling_transition", 2015, 2015, "retail_nem", "net_billing_dg_tariff",
         "HI PUC Order No. 33258 (Oct 12, 2015) closing NEM -> CGS/CSS/Smart Export/Smart Renewable Energy Tariffs",
         "https://programs.dsireusa.org/system/program/detail/596",
         "First state to close 1:1 retail NEM to new customers; replaced by self-supply and sub-retail export tariffs."),
        ("NV", "nem_rollback_and_partial_restoration", 2015, 2016, "retail_nem", "mixed_nem_netbilling",
         "PUCN Docket 15-07041 (Dec 2015 rollback) -> AB 405 (June 2017 tiered net billing 95% stepping down to 75%)",
         "https://programs.dsireusa.org/system/program/detail/372",
         "2016 coded net_billing_dg_tariff after Dec 2015 rollback; 2017-2026 coded mixed_nem_netbilling under AB 405 tiered net billing (hatched on DSIRE Nov 2026)."),
        ("AZ", "nem_to_netbilling_transition", 2016, 2017, "retail_nem", "net_billing_dg_tariff",
         "ACC Decision No. 75859 (Dec 20, 2016, Value of Solar / Resource Comparison Proxy export rate)",
         "https://programs.dsireusa.org/system/program/detail/3093",
         "Replaced 1:1 retail NEM with avoided-cost / RCP export rate stepping down annually (solid green on DSIRE Nov 2026)."),
        ("VT", "nem_to_netbilling_transition", 2016, 2017, "retail_nem", "net_billing_dg_tariff",
         "VT PUC Rule 5.100 overhaul (Act 99, eff. Jan 1, 2017; biennial updates through 2024-2026)",
         "https://programs.dsireusa.org/system/program/detail/41",
         "Replaced 1:1 retail NEM with blended residential rate plus negative siting/REC adjustors (solid green on DSIRE Nov 2026)."),
        ("NY", "nem_to_mixed_transition", 2017, 2017, "retail_nem", "mixed_nem_netbilling",
         "NY PSC Case 15-E-0751 (VDER Value Stack Order, March 9, 2017; residential Customer Benefit Contribution eff. Jan 1, 2022)",
         "https://programs.dsireusa.org/system/program/detail/453",
         "Large/CDG systems shifted to VDER Value Stack while small residential retains retail NEM with CBC fee (hatched on DSIRE Nov 2026)."),
        ("NH", "nem_to_mixed_transition", 2017, 2017, "retail_nem", "mixed_nem_netbilling",
         "NH PUC Order No. 26,029 (June 23, 2017, Alternative Net Metering / NEM 2.0)",
         "https://programs.dsireusa.org/system/program/detail/283",
         "Credits 100% energy + transmission + 25% distribution for <=100 kW; hatched on DSIRE Nov 2026."),
        ("UT", "nem_to_netbilling_transition", 2017, 2018, "retail_nem", "net_billing_dg_tariff",
         "UT PSC Docket 14-035-114 (Nov 2017 closure -> Schedule 136 transition) & Docket 17-035-61 (Oct 30, 2020 Schedule 137 Export Credit Rate)",
         "https://programs.dsireusa.org/system/program/detail/743",
         "Closed retail NEM Nov 2017; permanent sub-retail Export Credit Rate eff. Oct 2020 (solid green on DSIRE Nov 2026)."),
        ("ME", "temporary_nem_rollback_restored", 2017, 2018, "retail_nem", "retail_nem",
         "ME PUC 2017 gross metering rule (eff. 2018) -> repealed/restored by LD 1711 (2019); LD 1777 (June 2025) preserved residential NEB",
         "https://programs.dsireusa.org/system/program/detail/280",
         "Brief 1-year rollback in 2018 (coded net_billing_dg_tariff in 2018 only), restored to retail_nem in 2019-2026 (solid blue on DSIRE Nov 2026)."),
        ("MI", "nem_to_netbilling_transition", 2016, 2019, "retail_nem", "net_billing_dg_tariff",
         "PA 342 of 2016 (Clean and Renewable Energy Act) -> MPSC inflow/outflow DG tariffs (DTE 2019, Consumers Energy 2020)",
         "https://programs.dsireusa.org/system/program/detail/5773",
         "Replaced retail NEM with inflow/outflow power-supply-only DG tariff (solid green on DSIRE Nov 2026)."),
        ("LA", "nem_to_netbilling_transition", 2019, 2020, "retail_nem", "net_billing_dg_tariff",
         "LPSC General Order R-33929 (Sept 19, 2019, eff. Jan 1, 2020)",
         "https://programs.dsireusa.org/system/program/detail/983",
         "Replaced 1:1 retail NEM with avoided-cost net billing for all systems installed after Dec 31, 2019 (New Orleans retains separate local NEM)."),
        ("KY", "nem_to_netbilling_transition", 2019, 2021, "retail_nem", "net_billing_dg_tariff",
         "SB 100 (March 2019, eff. Jan 1, 2020) -> KY PSC utility net billing orders for Kentucky Power, LG&E/KU, Duke KY (2021)",
         "https://programs.dsireusa.org/system/program/detail/1081",
         "Replaced mandatory 1:1 retail NEM with PSC-set dollar-value net billing tariffs starting 2021 (solid green on DSIRE Nov 2026)."),
        ("SC", "nem_to_tou_retail_transition", 2019, 2021, "retail_nem", "tou_retail_nem",
         "Act 62 (South Carolina Energy Freedom Act, May 2019) -> PSCSC Solar Choice TOU tariffs (eff. 2021)",
         "https://programs.dsireusa.org/system/program/detail/3041",
         "Replaced legacy 1:1 flat NEM with TOU retail Solar Choice tariff (blue on DSIRE Nov 2026; TOU retail green on May 2026 Credit Rate map)."),
        ("IN", "nem_to_netbilling_transition", 2017, 2022, "retail_nem", "net_billing_dg_tariff",
         "SB 309 / HEA 1421 (2017) -> Excess Distributed Generation (EDG) tariff eff. July 1, 2022",
         "https://programs.dsireusa.org/system/program/detail/342",
         "Ended 1:1 retail NEM statewide on July 1, 2022; excess generation credited at 1.25x wholesale marginal cost (solid green on DSIRE Nov 2026)."),
        ("CA", "nem_to_netbilling_transition", 2022, 2023, "retail_nem", "net_billing_dg_tariff",
         "CPUC Decision D.22-12-056 (Dec 15, 2022) — Net Billing Tariff / NEM 3.0 (eff. April 15, 2023)",
         "https://programs.dsireusa.org/system/program/detail/276",
         "Replaced NEM 2.0 with hourly avoided-cost Net Billing Tariff cutting export values ~75% (solid green on DSIRE Nov 2026)."),
        ("NC", "nem_to_tou_retail_transition", 2017, 2023, "retail_nem", "tou_retail_nem",
         "HB 589 (2017) -> NCUC Order approving Duke Energy TOU Solar Choice / Bridge Rate (eff. Oct 1, 2023)",
         "https://programs.dsireusa.org/system/program/detail/1246",
         "Replaced flat 1:1 NEM with TOU retail Solar Choice + minimum bills (blue on DSIRE Nov 2026; TOU retail green on May 2026 Credit Rate map)."),
        ("AR", "nem_to_netbilling_transition", 2023, 2024, "retail_nem", "net_billing_dg_tariff",
         "Act 278 (March 2023; legacy 1:1 deadline Sept 30, 2024 -> avoided-cost net billing eff. Oct 1, 2024)",
         "https://programs.dsireusa.org/system/program/detail/536",
         "Transitioned new non-legacy solar customers from 1:1 retail NEM to avoided-cost net billing (solid green on DSIRE Nov 2026)."),
        ("OR", "nem_to_mixed_transition", 2024, 2024, "retail_nem", "mixed_nem_netbilling",
         "OPUC Advice No. 24-01 (2024, allowing Idaho Power OR territory to adopt ID net billing Export Credit Rate)",
         "https://programs.dsireusa.org/system/program/detail/39",
         "PGE & PacifiCorp retain retail NEM while Idaho Power OR mirrors ID net billing (hatched on DSIRE Nov 2026)."),
        ("IL", "nem_to_netbilling_transition", 2021, 2025, "retail_nem", "net_billing_dg_tariff",
         "Climate and Equitable Jobs Act (CEJA, PA 102-0662, 2021) -> supply-only net billing + DG rebate eff. Jan 1, 2025",
         "https://programs.dsireusa.org/system/program/detail/2700",
         "Ended full-retail NEM Dec 31, 2024 for ComEd/Ameren/MidAmerican; exports credited at supply rate only from Jan 1, 2025 (solid green on DSIRE Nov 2026)."),
        ("WV", "nem_to_netbilling_transition", 2024, 2025, "retail_nem", "net_billing_dg_tariff",
         "WV PSC Case No. 23-0460-E-42T (Mon Power/Potomac Edison eff. Jan 1, 2025) & AEP Order (Aug 28, 2025, eff. March 1, 2026)",
         "https://programs.dsireusa.org/system/program/detail/2380",
         "Replaced 1:1 retail NEM with fixed export credit rates ($0.09343/kWh FirstEnergy; $0.1241/kWh AEP; solid green on DSIRE Nov 2026)."),
    ]
    for st, ct, ye, yef, oldv, newv, bill, url, note in nm_transitions:
        add("netmeter_retail_vs_netbilling", st, ct, ye, yef, oldv, newv, bill, url, note)

    # --- 3. pace_21 ---
    add("pace_21", "HI", "historical_bug_correction_and_enactment", 2022, 2022, 1, 1,
        "HB 2088 / Act 183 (June 2022, HI C-PACER); overhauled to statewide HGIA administration by Act 41 (2024)",
        "https://www.pacenation.org/pace-programs/",
        "MAJOR B&W BUG: B&W coded HI=1 starting 1976 (46 years early; PACE was invented in 2007/2008). Corrected HI=0 for 1998-2021 and HI=1 starting 2022 (Act 183). GEMS (Act 211, 2013) was on-bill financing, not PACE.")
    add("pace_21", "IL", "historical_omission_correction", 2009, 2009, 0, 1,
        "PA 96-0481 / SB 583 (eff. Aug 14, 2009, local PACE); expanded by PA 100-0077 / HB 2831 (Aug 11, 2017, C-PACE Act, 50 ILCS 50/1)",
        "https://programs.dsireusa.org/system/program/detail/3626",
        "MAJOR B&W OMISSION: B&W coded IL=0 through 2020 despite 2009 local PACE law (DSIRE id=3626 start=2009-08-14) and 2017 statewide C-PACE Act. Corrected IL=1 for 2009-2026.")
    add("pace_21", "ID", "historical_bug_correction_and_enactment", 2024, 2024, 1, 1,
        "HB 624 (Commercial Property Assessed Capital Expenditure Act, signed 2024, eff. July 1, 2024, Idaho Code Title 67 Ch. 38)",
        "https://programs.dsireusa.org/system/program/detail/22652",
        "MAJOR B&W BUG: B&W coded ID=1 starting 2017, but Idaho had no PACE law until HB 624 in 2024 (DSIRE id=22652 & PACENation confirmed). Corrected ID=0 for 1998-2023 and ID=1 for 2024-2026.")
    add("pace_21", "CA", "historical_timing_correction", 2008, 2008, 1, 1,
        "AB 811 (signed July 21, 2008; introduced Feb 2007 alongside Berkeley pilot)",
        "https://www.pacenation.org/pace-programs/",
        "B&W coded CA=1 in 2007 (matching PACENation blurb for bill introduction/Berkeley pilot); AB 811 was signed into state law July 21, 2008. Corrected CA 2007 from 1 to 0.")
    add("pace_21", "MT", "enactment", 2021, 2022, 0, 1,
        "SB 147 (Commercial Property-Assessed Capital Enhancements Act, signed April 2021, eff. Jan 1, 2022)",
        "https://programs.dsireusa.org/system/program/detail/22653",
        "Created statewide Last Best PACE C-PACE program administered by Montana Facility Finance Authority (PACENation Active-program).")
    add("pace_21", "TN", "enactment", 2021, 2021, 0, 1,
        "SB 795 / HB 667 (Public Chapter No. 138, C-PACER Act, eff. July 1, 2021)",
        "https://programs.dsireusa.org/system/program/detail/22590",
        "Authorized local governments to establish C-PACER financing programs; active programs launched 2022 (PACENation Active-program).")
    add("pace_21", "NC", "sunset_and_reenactment", 2024, 2024, 1, 1,
        "S.L. 2015-121 / SB 284 sunset July 1, 2020 -> re-enacted statewide C-PACE Act via SB 802 / S.L. 2024-44 (signed July 8, 2024, N.C.G.S. Ch. 160A Art. 10B)",
        "https://programs.dsireusa.org/system/program/detail/22669",
        "NC's prior PACE/special assessment authority (S.L. 2009-525, extended S.L. 2015-121) expired July 1, 2020 (PACENation confirmed). Coded 0 for 2021-2023 and 1 for 2024-2026 after SB 802.")
    add("pace_21", "ME", "modernization_no_binary_change", 2021, 2021, 1, 1,
        "LD 340 / P.L. 2021 c. 142 (C-PACE enabling act, eff. June 2021; builds on 2010 LD 1717 R-PACE)",
        "https://programs.dsireusa.org/system/program/detail/22591",
        "Already coded 1 since 2010 R-PACE law; added C-PACE administered by Efficiency Maine in 2021.")
    add("pace_21", "NJ", "modernization_no_binary_change", 2021, 2021, 1, 1,
        "A2374 / S1953 / P.L. 2021, c. 201 (Garden State C-PACE; overhauls P.L. 2011 c. 187 of Jan 2012)",
        "https://programs.dsireusa.org/system/program/detail/22581",
        "Already coded 1 since 2012; major statutory overhaul in 2021 adding resilience/flood/microgrids and NJEDA statewide framework.")
    add("pace_21", "GA", "modernization_no_binary_change", 2024, 2024, 1, 1,
        "HB 206 (signed April 2024, O.C.G.A. § 36-62-2.1; overhauls 2010 HB 1388)",
        "https://www.pacenation.org/pace-programs/",
        "Already coded 1 since 2010; standardized statewide C-PACE framework via development authorities in 2024.")
    add("pace_21", "NH", "modernization_no_binary_change", 2025, 2025, 1, 1,
        "SB 4 (C-PACER Act, signed Feb 2025; replaces defunct 2010 HB 1554 / RSA 53-F)",
        "https://www.pacenation.org/pace-programs/",
        "Already coded 1 since 2010; modernized to active statewide C-PACER administered by Business Finance Authority in 2025.")
    add("pace_21", "VT", "modernization_no_binary_change", 2026, 2026, 1, 1,
        "S.327 / Act 128 (signed June 2026, commercial C-PACE; builds on 2009 Act 45 / 24 V.S.A. § 3261 R-PACE)",
        "https://www.pacenation.org/pace-programs/",
        "Already coded 1 since 2009 subordinate R-PACE law; expanded to statewide municipal C-PACE districts in June 2026.")

    # --- 4. w_Environment_Solar_TaxCredit_21 ---
    add("w_Environment_Solar_TaxCredit_21", "IL", "historical_omission_correction", 1994, 1994, 0, 2,
        "35 ILCS 200/10-5 (Special Assessment for Solar Energy Systems, enacted 1977 / recodified 1994)",
        "https://programs.dsireusa.org/system/program/detail/138",
        "B&W coded IL=0 in all years despite statewide special valuation freezing property tax assessment of residential/on-site solar systems. Corrected IL=2 across 1998-2026.")
    add("w_Environment_Solar_TaxCredit_21", "LA", "historical_artifact_correction", 1994, 1994, 2, 2,
        "La. R.S. § 47:1706 (Solar Energy System Property Tax Exemption, eff. May 11, 1994)",
        "https://programs.dsireusa.org/system/program/detail/888",
        "B&W coded an erroneous 1-year dip LA 2008:0 -> 2009:2; La. R.S. 47:1706 has been continuously active since 1994 (50% income tax credit later expired 2015-2017 via Act 131, but property tax exemption keeps LA=2 through 2026). Corrected 2008 from 0 to 2.")
    add("w_Environment_Solar_TaxCredit_21", "DC", "historical_addition", 2012, 2013, "NA", 2,
        "B19-0749 (Dec 2012, D.C. Code § 47-1508(a)(11), 100% solar personal property tax exemption eff. FY 2013; plus D.C. Act 26-145)",
        "https://programs.dsireusa.org/system/program/detail/5245",
        "DC omitted (NA) in B&W. Added DC=0 (1998-2012) and DC=2 (2013-2026) verified in live 2026 DSIRE (id=5245 & id=22803).")
    add("w_Environment_Solar_TaxCredit_21", "GA", "historical_expiration_correction", 2014, 2015, 2, 0,
        "HB 670 (2008 Clean Energy Property Tax Credit expired Dec 31, 2014; zero residential solar property/sales exemptions)",
        "https://ncsolarcen-prod.s3.amazonaws.com/wp-content/uploads/2026/04/DSIRE_PV_April2026.pdf",
        "B&W froze GA=2 through 2020 after credit sunset Dec 31, 2014. Live 2026 DSIRE confirms zero state solar tax credits/exemptions in GA. Corrected GA=0 for 2015-2026.")
    add("w_Environment_Solar_TaxCredit_21", "DE", "historical_false_positive_correction", "NA", "NA", 2, 0,
        "No residential solar tax credit or statutory solar property/sales tax exemption (DSIRE 2026 = 0)",
        "https://programs.dsireusa.org/system/program",
        "B&W coded DE=2 starting 2015 (likely confusing DE's lack of any general sales tax or DNREC rebates on commercial installer sites). Live 2026 DSIRE confirms zero solar tax credits/exemptions. Corrected DE=0.")
    add("w_Environment_Solar_TaxCredit_21", "KY", "historical_expiration_correction", 2015, 2016, 2, 0,
        "KRS § 141.436 (Energy Efficiency Products Tax Credit expired Dec 31, 2015; zero residential solar property/sales exemptions)",
        "https://programs.dsireusa.org/system/program",
        "B&W froze KY=2 through 2020 after personal tax credit expired Dec 31, 2015. Live 2026 DSIRE has only large-scale commercial/manufacturing sales tax exemptions. Corrected KY=0 for 2016-2026.")
    add("w_Environment_Solar_TaxCredit_21", "ME", "historical_omission_correction", 2019, 2020, 0, 2,
        "LD 1430 / P.L. 2019, c. 440 (36 M.R.S. § 655(1)(Q), Solar and Wind Energy Property Tax Exemption, eff. April 1, 2020)",
        "https://programs.dsireusa.org/system/program/detail/22141",
        "B&W froze series at 2015 and coded ME=0 through 2020. Live 2026 DSIRE id=22141 confirms statewide exemption effective April 1, 2020. Corrected ME=2 for 2020-2026.")
    add("w_Environment_Solar_TaxCredit_21", "MO", "judicial_invalidation", 2022, 2022, 2, 0,
        "Johnson v. Springfield Solar 1, LLC, 648 S.W.3d 101 (Mo. banc Aug 9, 2022) striking down RSMo § 137.100(10)",
        "https://programs.dsireusa.org/system/program",
        "Missouri Supreme Court unanimously held statutory solar property tax exemption unconstitutional under Mo. Const. Art. X §§ 4(a)-(b). Not restored by constitutional amendment through 2026 (DSIRE 2026 = 0). Changed MO=0 for 2022-2026.")
    add("w_Environment_Solar_TaxCredit_21", "UT", "expiration", 2018, 2024, 2, 0,
        "HB 23 (2018) phasing out Utah Code § 59-10-1014 residential solar PV tax credit to $0 eff. Jan 1, 2024",
        "https://programs.dsireusa.org/system/program/detail/83",
        "DSIRE id=83 confirms residential solar PV credit stepped down $1,600 (2020) -> $1,200 (2021) -> $800 (2022) -> $400 (2023) -> $0 (2024+). No residential solar property tax exemption; sales tax exemption (id=1070) requires >=2 MW. Changed UT=0 for 2024-2026 (caveat: residential solar thermal credit survives through Dec 31, 2027 per HB 264 of 2025).")
    add("w_Environment_Solar_TaxCredit_21", "NM", "renewal_no_ordinal_change", 2020, 2020, 2, 2,
        "SB 29 (March 2020, New Solar Market Development Tax Credit, 10% up to $6,000) & HB 252 (2024 extension through Dec 31, 2031)",
        "https://programs.dsireusa.org/system/program/detail/22472",
        "Restored state residential solar income tax credit (expired 2016) and expanded annual cap in 2024; NM also maintained residential solar property tax exemption (N.M. Stat. § 7-36-21.2, DSIRE id=4043) continuously, so remains 2.")
    add("w_Environment_Solar_TaxCredit_21", "IA", "partial_expiration_no_ordinal_change", 2021, 2022, 2, 2,
        "Iowa Solar Energy System Tax Credit expired Dec 31, 2021; Iowa Code §§ 441.21(8) & 423.3(90) exemptions active",
        "https://programs.dsireusa.org/system/program/detail/184",
        "Income tax credit expired after 2021, but statewide 5-year property tax exemption (id=184) and 100% sales tax exemption (id=56) remain active through 2026; remains 2 under B&W's inclusive coding.")
    add("w_Environment_Solar_TaxCredit_21", "MT", "partial_expiration_no_ordinal_change", 2021, 2022, 2, 2,
        "SB 399 (2021) repealed $500 Alternative Energy Systems Tax Credit eff. Jan 1, 2022; MCA § 15-6-224 exemption active",
        "https://programs.dsireusa.org/system/program/detail/154",
        "Personal income tax credit repealed eff. 2022, but 10-year statewide residential property tax exemption ($20k cap, DSIRE id=154) remains active through 2026; remains 2.")

    # --- 5. w_mgpo_21 ---
    add("w_mgpo_21", "DC", "historical_addition", "NA", "NA", "NA", 0,
        "No statutory Mandatory Utility Green Power Option in DSIRE (restructured retail choice market)",
        "https://programs.dsireusa.org/system/program?type=12",
        "DC omitted (NA) in B&W. Live 2026 DSIRE type=12 confirms DC has no Mandatory Utility Green Power Option; added DC=0 for 1998-2026.")
    add("w_mgpo_21", "OR", "historical_timing_correction", 1999, 2002, 2, 2,
        "SB 1149 (1999, ORS § 757.603, implemented 2002; reinforced by SB 838 in June 2007 and HB 2941 in 2015)",
        "https://programs.dsireusa.org/system/program/detail/2763",
        "B&W coded OR=2 starting 2007 (SB 838 reinforcement), lagging initial 1999 statutory enactment (SB 1149 / ORS 757.603) by 8 years. Corrected OR=2 for 1999-2026.")
    add("w_mgpo_21", "SC", "historical_omission_correction", 2019, 2020, 0, 1,
        "Act 62 (South Carolina Energy Freedom Act, May 2019) & PSCSC Docket No. 2018-320-E (Duke Energy Green Source Advantage)",
        "https://www.epa.gov/greenpower",
        "Authorized regulated-utility voluntary green tariff program (matching B&W's val=1 WRI/CEBA green tariff tier); missed by B&W in 2019-2020. Corrected SC=1 for 2019-2026.")
    add("w_mgpo_21", "AR", "voluntary_green_tariff_approval", 2021, 2021, 0, 1,
        "APSC Docket No. 21-054-TF (Entergy Arkansas Green Promise, 2021) & Docket No. 23-037-TF (Go ZERO, 2023)",
        "https://ceba.org/",
        "First PUC-approved voluntary regulated-utility green tariff in Arkansas (CEBA tracker). Coded 1 starting 2021.")
    add("w_mgpo_21", "LA", "voluntary_green_tariff_approval", 2022, 2022, 0, 1,
        "LPSC Order (Sept 21, 2022) approving Entergy Louisiana Geaux Green Option (Rider GGO); expanded 2024",
        "https://ceba.org/",
        "First PUC-approved voluntary regulated-utility green tariff in Louisiana (CEBA tracker). Coded 1 starting 2022.")
    add("w_mgpo_21", "ID", "voluntary_green_tariff_approval", 2024, 2024, 0, 1,
        "IPUC Order approving Idaho Power Clean Energy Your Way (Schedule 62, eff. July 2024)",
        "https://www.idahopower.com/",
        "Comprehensive PUC-approved voluntary green tariff program in Idaho (CEBA/EPA tracker). Coded 1 starting 2024.")

    return rows


def write_csv(path, fieldnames, rows):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=fieldnames)
        w.writeheader()
        w.writerows(rows)
    print(f"Wrote {path} ({len(rows)} rows)")


def verify_all(panel, series_map, prov_rows, nm_regime):
    # 1. Shape & keys exact match against Group E
    assert len(panel) == 51 * 29 == 1479, f"Expected 1479 rows, got {len(panel)}"
    with open(GROUP_E_PATH) as f:
        e_keys = [(r["abb"], int(r["year"]), r["state_name"]) for r in csv.DictReader(f)]
    c_keys = [(r["abb"], r["year"], r["state_name"]) for r in panel]
    assert c_keys == e_keys, "Keys (abb, year, state_name) do not match Group E panel!"

    # 2. Zero missing values & strict domain validation
    valid_nm_regimes = {
        "none", "utility_avoided_cost_no_mandate", "utility_only_voluntary",
        "utility_only_mixed", "retail_nem", "tou_retail_nem",
        "mixed_nem_netbilling", "net_billing_dg_tariff",
    }
    for r in panel:
        assert r["community_solar"] in (0, 1)
        assert r["netmeter_yearadopted_21"] in (0, 1)
        assert r["netmeter_retail_vs_netbilling"] in valid_nm_regimes
        assert r["pace_21"] in (0, 1)
        assert r["w_Environment_Solar_TaxCredit_21"] in (0, 1, 2)
        assert r["w_mgpo_21"] in (0, 1, 2)
        # Logical consistency between netmeter binary and regime flag:
        if r["netmeter_yearadopted_21"] == 0:
            assert r["netmeter_retail_vs_netbilling"] in {
                "none", "utility_avoided_cost_no_mandate",
                "utility_only_voluntary", "utility_only_mixed"
            }, f"Inconsistent nm=0 regime: {r}"
        else:
            assert r["netmeter_retail_vs_netbilling"] in {
                "retail_nem", "tou_retail_nem",
                "mixed_nem_netbilling", "net_billing_dg_tariff"
            }, f"Inconsistent nm=1 regime: {r}"

    # 3. Verify every historical diff (1998-2020) and every 2021-2026 change is in provenance!
    prov_keys = set((r["variable"], r["abb"]) for r in prov_rows)
    for var, (bw, cur) in series_map.items():
        diff_states = set()
        for st in STATES:
            for yr in range(1998, 2021):
                if var == "community_solar" and yr < 2008:
                    continue
                bw_val = bw.get((st, yr), "NA")
                if bw_val != cur[(st, yr)]:
                    diff_states.add(st)
            # 2021-2026 changes vs audited 2020
            for yr in range(2021, 2027):
                if cur[(st, yr)] != cur[(st, 2020)]:
                    diff_states.add(st)
        missing_prov = [st for st in sorted(diff_states) if (var, st) not in prov_keys]
        assert not missing_prov, f"Unlogged diffs in {var}: {missing_prov}"

    # 4. Print 2020 vs 2026 summary distributions for audit verification
    print("\n=== VERIFICATION SUMMARY (2020 AUDITED vs 2026 AUDITED) ===")
    for col in [
        "community_solar", "netmeter_yearadopted_21", "netmeter_retail_vs_netbilling",
        "pace_21", "w_Environment_Solar_TaxCredit_21", "w_mgpo_21"
    ]:
        c20 = Counter(r[col] for r in panel if r["year"] == 2020)
        c26 = Counter(r[col] for r in panel if r["year"] == 2026)
        print(f"  {col:34s} | 2020: {dict(sorted(c20.items()))} | 2026: {dict(sorted(c26.items()))}")

    # Check exact 2026 counts against downloaded primary sources:
    cs_26 = sorted(r["abb"] for r in panel if r["year"] == 2026 and r["community_solar"] == 1)
    assert len(cs_26) == 24, f"Expected 24 CS jurisdictions in 2026, got {len(cs_26)}: {cs_26}"

    pace_26 = sorted(r["abb"] for r in panel if r["year"] == 2026 and r["pace_21"] == 1)
    pace_0_26 = sorted(r["abb"] for r in panel if r["year"] == 2026 and r["pace_21"] == 0)
    assert len(pace_26) == 40, f"Expected 40 PACE jurisdictions in 2026, got {len(pace_26)}"
    assert pace_0_26 == ["AZ", "IA", "IN", "KS", "LA", "MS", "ND", "SC", "SD", "WV", "WY"], f"PACE 0 mismatch: {pace_0_26}"

    nm_0_26 = sorted(r["abb"] for r in panel if r["year"] == 2026 and r["netmeter_yearadopted_21"] == 0)
    assert nm_0_26 == ["AL", "ID", "SD", "TN", "TX"], f"NM 0 mismatch: {nm_0_26}"

    tax_1_26 = sorted(r["abb"] for r in panel if r["year"] == 2026 and r["w_Environment_Solar_TaxCredit_21"] == 1)
    assert tax_1_26 == ["AK", "NH", "VA"], f"Tax local-option mismatch: {tax_1_26}"
    tax_0_26 = sorted(r["abb"] for r in panel if r["year"] == 2026 and r["w_Environment_Solar_TaxCredit_21"] == 0)
    assert tax_0_26 == ["AL", "AR", "DE", "GA", "ID", "KY", "MO", "MS", "OK", "PA", "UT", "WV", "WY"], f"Tax 0 mismatch: {tax_0_26}"

    mgpo_2_26 = sorted(r["abb"] for r in panel if r["year"] == 2026 and r["w_mgpo_21"] == 2)
    assert mgpo_2_26 == ["CO", "CT", "DE", "IA", "ME", "MN", "MT", "NM", "OR", "VA", "VT", "WA"]

    print("\nALL ASSERTIONS PASSED SUCCESSFULLY!")


def main():
    panel, series_map, nm_regime = build_panel()
    val_rows = build_validation_rows()
    prov_rows = build_provenance_rows(series_map, nm_regime)

    verify_all(panel, series_map, prov_rows, nm_regime)

    write_csv(
        OUT_VAL,
        [
            "variable", "bw_source_url", "url_status", "validation_status",
            "historical_discrepancies_1998_2020", "definitional_notes",
            "last_verified_year_2026", "primary_sources_2026",
        ],
        val_rows,
    )
    write_csv(
        OUT_PROV,
        [
            "variable", "abb", "change_type", "year_enacted", "year_effective",
            "old_val_bw_2020", "new_val", "val_2021", "val_2022", "val_2023",
            "val_2024", "val_2025", "val_2026", "bill_or_order", "source_url", "notes",
        ],
        prov_rows,
    )
    write_csv(
        OUT_PANEL,
        [
            "abb", "year", "state_name", "community_solar",
            "netmeter_yearadopted_21", "netmeter_retail_vs_netbilling",
            "pace_21", "w_Environment_Solar_TaxCredit_21", "w_mgpo_21",
        ],
        panel,
    )


if __name__ == "__main__":
    main()
