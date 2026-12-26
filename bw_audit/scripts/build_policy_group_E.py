#!/usr/bin/env python3
"""
Audit and extend Bergquist & Warshaw (2023) Policy Group E (1998-2026):
  1. climate_action_plan_21 (split into climate_action_plan_state_initiated & climate_action_plan_incl_cprg)
  2. environment_publicbenefit_funds_21
  3. fgd_21
  4. w_gg_rr_21
  5. w_environment_state_nepas_21

Outputs:
  - bw_audit/logs/validation_group_E.csv
  - bw_audit/logs/extension_group_E_provenance.csv
  - bw_audit/data_clean/policies_group_E_1998_2026.csv
"""

import csv
import os
from collections import Counter

BASE_BW = "/Users/bohrnsen/Documents/GitHub/thesis/awh/data_cache/repo_data/replication/policy_data"
OUT_CLEAN = "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit/data_clean/policies_group_E_1998_2026.csv"
OUT_VAL = "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit/logs/validation_group_E.csv"
OUT_PROV = "/Users/bohrnsen/Documents/GitHub/thesis/bw_audit/logs/extension_group_E_provenance.csv"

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
ALL_ABBS = sorted(STATE_NAMES.keys())
YEARS = list(range(1998, 2027))  # 1998..2026 inclusive (29 years)
assert len(ALL_ABBS) == 51
assert len(YEARS) == 29


def load_bw_wide(filename):
    """Load a B&W replication policy CSV (handles Mac CR line endings cleanly)."""
    path = os.path.join(BASE_BW, filename)
    out = {}
    with open(path, "r", encoding="utf-8-sig", newline="") as f:
        reader = csv.DictReader(f)
        for row in reader:
            abb = (row.get("abb") or "").strip()
            if abb not in STATE_NAMES:
                continue
            out[abb] = {}
            for k, v in row.items():
                if k and k.strip().isdigit():
                    yr = int(k.strip())
                    val_s = (v or "").strip()
                    if val_s in ("", "NA", "NaN"):
                        out[abb][yr] = None
                    else:
                        out[abb][yr] = int(float(val_s))
    return out


# ---------------------------------------------------------------------------
# 1. Load B&W raw baselines (1998-2020)
# ---------------------------------------------------------------------------
bw_cap = load_bw_wide("climate_action_plan_21.csv")
bw_pbf = load_bw_wide("environment_publicbenefit_funds_21.csv")
bw_fgd = load_bw_wide("fgd_21.csv")
bw_ghg = load_bw_wide("w_gg_rr_21.csv")
bw_nepa = load_bw_wide("w_environment_state_nepas_21.csv")

# ---------------------------------------------------------------------------
# 2. Build audited & extended series (51 jurisdictions x 1998-2026)
# ---------------------------------------------------------------------------

# --- Policy 1A: climate_action_plan_state_initiated (and climate_action_plan_21) ---
cap_state = {abb: {} for abb in ALL_ABBS}
for abb in ALL_ABBS:
    for yr in YEARS:
        if abb == "DC":
            # Sustainable DC Plan formally adopted Feb 2013 (50% GHG by 2032);
            # followed by Clean Energy DC (Aug 2018) and Carbon Free DC (Nov 2023).
            cap_state[abb][yr] = 1 if yr >= 2013 else 0
        elif abb == "MO":
            # Historical correction: C2ES confirms MO has never adopted an independent state CAP.
            cap_state[abb][yr] = 0
        elif abb == "LA":
            # Louisiana Climate Action Plan approved Jan 31, 2022 / released Feb 2022 (EO JBE 2020-18).
            cap_state[abb][yr] = 1 if yr >= 2022 else 0
        else:
            if yr <= 2020:
                cap_state[abb][yr] = bw_cap[abb][yr]
            else:
                cap_state[abb][yr] = bw_cap[abb][2020]

# --- Policy 1B: climate_action_plan_incl_cprg ---
# 16 states with no existing state-initiated CAP submitted EPA CPRG Priority Climate Action Plans (PCAPs)
# by March 1, 2024 (EPA official PCAP table & C2ES Aug 2024 Carto map).
# The 5 states declining state CPRG grants were FL, IA, KY (already have 2008/2011 CAPs) and SD, WY (0 in both).
CPRG_NEW_2024_STATES = {
    "AK": ("Priority Sustainable Energy Action Plan", "Alaska Department of Environmental Conservation"),
    "AL": ("Alabama Priority Climate Action Plan", "Alabama Department of Environmental Management"),
    "GA": ("Peach State Voluntary Emission Reduction Plan", "Georgia Department of Natural Resources"),
    "ID": ("Idaho Priority Climate Action Plan", "Idaho Department of Environmental Quality"),
    "IN": ("Indiana Priority Climate Action Plan", "Indiana Department of Environmental Management"),
    "KS": ("Kansas Priority Action Plan", "Kansas Department of Health and Environment"),
    "MO": ("Missouri Plan for Environmental Improvement Grants", "Missouri Department of Natural Resources"),
    "MS": ("Mississippi Priority Climate Action Plan", "Mississippi Department of Environmental Quality"),
    "ND": ("North Dakota Priority Climate Action Plan", "North Dakota Department of Environmental Quality"),
    "NE": ("Nebraska Priority Climate Action Plan", "Nebraska Department of Environment and Energy"),
    "OH": ("Ohio Priority Resiliency Plan", "Ohio Environmental Protection Agency"),
    "OK": ("Oklahoma Priority Action Plan", "Oklahoma Department of Environmental Quality"),
    "TN": ("Tennessee Volunteer Emission Reduction Strategy", "Tennessee Department of Environment and Conservation"),
    "TX": ("Texas Priority Action Plan", "Texas Commission on Environmental Quality"),
    "UT": ("Beehive Emission Reduction Plan", "Utah Department of Environmental Quality"),
    "WV": ("West Virginia Priority Energy Action Plan", "West Virginia Office of Energy"),
}
assert len(CPRG_NEW_2024_STATES) == 16

cap_cprg = {abb: {} for abb in ALL_ABBS}
for abb in ALL_ABBS:
    for yr in YEARS:
        if yr >= 2024 and abb in CPRG_NEW_2024_STATES:
            cap_cprg[abb][yr] = 1
        else:
            cap_cprg[abb][yr] = cap_state[abb][yr]

# --- Policy 2: environment_publicbenefit_funds_21 ---
pbf = {abb: {} for abb in ALL_ABBS}
for abb in ALL_ABBS:
    for yr in YEARS:
        if abb == "NV":
            # Historical correction: Universal Energy Charge (NRS 702.160) enacted by AB 661 in June 2001 (eff. July 1, 2001).
            pbf[abb][yr] = 1 if yr >= 2001 else 0
        else:
            if yr <= 2020:
                pbf[abb][yr] = bw_pbf[abb][yr]
            else:
                pbf[abb][yr] = bw_pbf[abb][2020]

# --- Policy 3: fgd_21 ---
fgd = {abb: {} for abb in ALL_ABBS}
for abb in ALL_ABBS:
    for yr in YEARS:
        if abb == "TX":
            # Historical correction: SB 7 (PURA § 39.101) enacted Electricity Facts Label disclosure in 1999
            # (PUCT Subst. R. 25.475 adopted Dec 2000; retail choice/EFL eff. Jan 1, 2002; B&W coded 2004 rule update).
            fgd[abb][yr] = 1 if yr >= 1999 else 0
        else:
            if yr <= 2020:
                fgd[abb][yr] = bw_fgd[abb][yr]
            else:
                fgd[abb][yr] = bw_fgd[abb][2020]

# --- Policy 4: w_gg_rr_21 ---
# Audited state-level GHG reporting/registry status (0=none, 1=voluntary/TCR, 2=mandatory state reporting):
# Resolves B&W's 2019-2020 all-NA block, adds DC, fixes missed historical repeals/enactments, extends to 2026.
ghg = {abb: {} for abb in ALL_ABBS}
for abb in ALL_ABBS:
    for yr in YEARS:
        if abb == "DC":
            # Joined The Climate Registry (voluntary) by 2008; no state power-plant GHG reporting mandate.
            ghg[abb][yr] = 1 if yr >= 2008 else 0
        elif abb == "CO":
            # TCR voluntary 2007-2019; HB 19-1261 / SB 19-096 (2019) + AQCC Reg. No. 22 (May 22, 2020) mandatory GHG reporting.
            if yr <= 2006:
                ghg[abb][yr] = 0
            elif yr <= 2019:
                ghg[abb][yr] = 1
            else:
                ghg[abb][yr] = 2
        elif abb == "VA":
            # TCR/voluntary 2009-2020; HB 981/SB 1027 (2020) RGGI 9VAC5-140 mandatory power plant CO2 reporting 2021-2023;
            # Youngkin repealed 9VAC5-140 eff. Dec 31, 2023 -> 1 in 2024-2025 (out during litigation stay);
            # Spanberger signed HB 29 (Mar 2026), withdrew appeal, DEQ reinstated RGGI rules mid-2026 -> 2 in 2026.
            if yr <= 2008:
                ghg[abb][yr] = 0
            elif yr <= 2020:
                ghg[abb][yr] = 1
            elif yr <= 2023:
                ghg[abb][yr] = 2
            elif yr <= 2025:
                ghg[abb][yr] = 1
            else:
                ghg[abb][yr] = 2
        elif abb == "FL":
            # F.S. § 403.44 (HB 7135, 2008) mandatory reporting 2008-2011; repealed by HB 4001 eff. July 1, 2012.
            if yr <= 2007:
                ghg[abb][yr] = 0
            elif yr <= 2011:
                ghg[abb][yr] = 2
            else:
                ghg[abb][yr] = 0
        elif abb == "NM":
            # 20.2.87 NMAC mandatory GHG reporting 2009-2010; repealed eff. Jan 1, 2011 (remained TCR voluntary member;
            # 2025 SB 4 and 2026 SB 18 Clear Horizons Act failed in Legislature).
            if yr <= 2008:
                ghg[abb][yr] = 0
            elif yr <= 2010:
                ghg[abb][yr] = 2
            else:
                ghg[abb][yr] = 1
        elif abb == "NC":
            # Founding member of The Climate Registry (May 2007); on Nov 19, 2009 NC EMC explicitly declined to adopt
            # proposed mandatory GHG reporting rule (15A NCAC 02Q .0207), relying on voluntary AERO & federal GHGRP.
            ghg[abb][yr] = 1 if yr >= 2007 else 0
        elif abb == "MN":
            # TCR founding member 2007-2009; Minn. Stat. § 216H.021 (Laws 2009 Ch. 37 Art. 1 § 52) mandated annual GHG
            # reporting to MPCA by air-permitted facilities (incl. power plants) starting 2010.
            if yr <= 2006:
                ghg[abb][yr] = 0
            elif yr <= 2009:
                ghg[abb][yr] = 1
            else:
                ghg[abb][yr] = 2
        elif abb == "HI":
            # TCR founding member 2007-2013; HAR Ch. 11-60.1 Subch. 11 (under Act 234 of 2007) eff. June 30, 2014
            # mandated GHG reporting and caps for stationary sources >= 100,000 tons CO2e.
            if yr <= 2006:
                ghg[abb][yr] = 0
            elif yr <= 2013:
                ghg[abb][yr] = 1
            else:
                ghg[abb][yr] = 2
        elif abb == "NV":
            # AB 123 / NRS 445B.370 (2007; NAC rules R004-09 eff. Jan 2010) mandated power plant (>=5 MW) GHG reporting;
            # repealed May 29, 2011 by SB 12 (Ch. 153) as duplicative of EPA GHGRP -> 1 (TCR voluntary / NDEP inventory).
            if yr <= 2009:
                ghg[abb][yr] = 0
            elif yr == 2010:
                ghg[abb][yr] = 2
            else:
                ghg[abb][yr] = 1
        else:
            if yr <= 2018:
                ghg[abb][yr] = bw_ghg[abb][yr]
            else:
                ghg[abb][yr] = bw_ghg[abb][2018]

# --- Policy 5: w_environment_state_nepas_21 ---
nepa = {abb: {} for abb in ALL_ABBS}
for abb in ALL_ABBS:
    for yr in YEARS:
        if abb == "GA":
            # Historical correction: GEPA (O.C.G.A. § 12-16-1 et seq., 1991) applies ONLY to state government agencies
            # (expressly excludes private entities and local govs except >50%/$250k state agency grants).
            nepa[abb][yr] = 1
        elif abb == "HI":
            # Historical correction: HEPA (HRS Ch. 343, 1974) applies to state AND county agencies/lands/funds AND
            # private actions on public lands, conservation districts, shoreline areas, and historic sites.
            nepa[abb][yr] = 2
        else:
            nepa[abb][yr] = bw_nepa[abb][2020]

# ---------------------------------------------------------------------------
# 3. Assertions & Sanity Checks
# ---------------------------------------------------------------------------
for name, d in [
    ("cap_state", cap_state),
    ("cap_cprg", cap_cprg),
    ("pbf", pbf),
    ("fgd", fgd),
    ("ghg", ghg),
    ("nepa", nepa),
]:
    for abb in ALL_ABBS:
        for yr in YEARS:
            v = d[abb][yr]
            assert v is not None, f"Missing value in {name} for {abb} {yr}"
            if name in ("ghg", "nepa"):
                assert v in (0, 1, 2), f"Invalid ordinal value {v} in {name} {abb} {yr}"
            else:
                assert v in (0, 1), f"Invalid binary value {v} in {name} {abb} {yr}"

assert sum(cap_state[a][2026] for a in ALL_ABBS) == 33  # 32 states + DC (matches C2ES 2024 exact count!)
assert sum(cap_cprg[a][2026] for a in ALL_ABBS) == 49   # 48 states + DC (only SD & WY = 0!)
assert [a for a in ALL_ABBS if cap_cprg[a][2026] == 0] == ["SD", "WY"]
assert sum(pbf[a][2026] for a in ALL_ABBS) == 25        # 24 states + DC
assert sum(fgd[a][2026] for a in ALL_ABBS) == 25        # 24 states + DC (matches DSIRE live 2026 exact count!)
assert Counter(ghg[a][2026] for a in ALL_ABBS) == Counter({2: 19, 1: 23, 0: 9})
assert Counter(nepa[a][2026] for a in ALL_ABBS) == Counter({2: 5, 1: 12, 0: 34})
assert sorted(a for a in ALL_ABBS if nepa[a][2026] == 2) == ["CA", "HI", "MN", "NY", "WA"]

# ---------------------------------------------------------------------------
# 4. Write policies_group_E_1998_2026.csv
# ---------------------------------------------------------------------------
os.makedirs(os.path.dirname(OUT_CLEAN), exist_ok=True)
with open(OUT_CLEAN, "w", encoding="utf-8", newline="") as f:
    cols = [
        "abb", "year", "state_name",
        "climate_action_plan_21",
        "climate_action_plan_state_initiated",
        "climate_action_plan_incl_cprg",
        "environment_publicbenefit_funds_21",
        "fgd_21",
        "w_gg_rr_21",
        "w_environment_state_nepas_21",
    ]
    w = csv.writer(f)
    w.writerow(cols)
    for abb in ALL_ABBS:
        for yr in YEARS:
            w.writerow([
                abb, yr, STATE_NAMES[abb],
                cap_state[abb][yr],
                cap_state[abb][yr],
                cap_cprg[abb][yr],
                pbf[abb][yr],
                fgd[abb][yr],
                ghg[abb][yr],
                nepa[abb][yr],
            ])

# ---------------------------------------------------------------------------
# 5. Write validation_group_E.csv
# ---------------------------------------------------------------------------
val_rows = [
    {
        "variable": "climate_action_plan_21",
        "bw_source_url": "https://www.c2es.org/document/climate-action-plans/",
        "url_status": "200 OK (live; last updated August 2024 with Carto table us_cap_2024)",
        "validation_status": "AUDITED_AND_EXTENDED_WITH_CORRECTIONS_AND_SPLIT",
        "historical_discrepancies_1998_2020": (
            "1) DC completely omitted in B&W (n=50); added DC=1 from 2013 (Sustainable DC Plan Feb 2013; preceded by 2010 draft Climate of Opportunity; updated by Clean Energy DC Aug 2018 and Carbon Free DC Nov 2023). "
            "2) MO coded 1 from 2002-2020 in B&W, but C2ES 2024 explicitly confirms MO has never released an independent state CAP (corrected MO=0 in state-initiated series; 1 in 2024+ incl_cprg). "
            "3) Confirmed AK reversal 2008:1 -> 2019:0 (Gov. Dunleavy AO 309, Feb 21, 2019 rescinding AO 289)."
        ),
        "definitional_notes": (
            "CRITICAL 2024 STRUCTURAL BREAK: Under IRA Sec. 60114 EPA Climate Pollution Reduction Grants (CPRG), 45 states + DC accepted $3M noncompetitive planning grants and submitted Priority Climate Action Plans (PCAPs) by March 1, 2024 (all except FL, IA, KY, SD, WY), followed by CCAPs in 2025-2026. "
            "Because federal grant-driven PCAPs fundamentally alter the meaning of a state CAP, we publish TWO clean series: (a) climate_action_plan_state_initiated (= climate_action_plan_21), preserving B&W's pre-CPRG state-initiated definition (32 states + DC = 33 in 2024-2026, adding LA Feb 2022; exact 33/33 match to C2ES existing-CAP layer); and (b) climate_action_plan_incl_cprg (48 states + DC = 49 in 2024-2026; only SD and WY = 0). "
            "Zombie-plan caveat: Following B&W and C2ES Aug 2024, states with un-rescinded legacy CAPs (AZ 2006, AR 2008, FL 2008 despite May 2024 HB 1645 removing statutory climate references, IA 2008, NH 2009, KY 2011, SC 2008, VA 2008, and LA 2022 despite 2024 Landry policy pivot) remain coded 1 unless formally rescinded like AK AO 309."
        ),
        "last_verified_year_2026": "2026",
        "primary_sources_2026": (
            "C2ES U.S. State Climate Action Plans Carto dataset us_cap_2024 (https://www.c2es.org/document/climate-action-plans/); "
            "EPA Official CPRG Priority Climate Action Plans Table (https://www.epa.gov/inflation-reduction-act/priority-climate-action-plans-states-msas-tribes-and-territories); "
            "Louisiana Climate Action Plan Feb 2022 (https://gov.louisiana.gov/assets/docs/CCI-Task-force/CAP/Climate_Action_Plan_FINAL_3.pdf); "
            "DC DOEE Sustainable DC / Clean Energy DC / Carbon Free DC (https://doee.dc.gov/); "
            "Alaska AO 309 (2019); Florida HB 1645 (2024)."
        ),
    },
    {
        "variable": "climate_action_plan_incl_cprg",
        "bw_source_url": "https://www.c2es.org/document/climate-action-plans/ (companion CPRG-inclusive series)",
        "url_status": "200 OK (C2ES Aug 2024 & EPA CPRG live)",
        "validation_status": "NEW_COMPANION_SERIES_2024_SHOCK",
        "historical_discrepancies_1998_2020": (
            "Identical to climate_action_plan_state_initiated for 1998-2023 (includes DC 2013 addition, MO 2002->0 correction, and LA 2022 enactment)."
        ),
        "definitional_notes": (
            "Binary indicator = 1 if the jurisdiction has EITHER an independent state-initiated Climate Action Plan OR submitted a state-level EPA CPRG Priority Climate Action Plan (PCAP) by March 1, 2024 (IRA Sec. 60114). "
            "In 2024, 16 states without an independent CAP jump 0 -> 1: AK, AL, GA, ID, IN, KS, MO, MS, ND, NE, OH, OK, TN, TX, UT, WV. "
            "Of the 5 states declining state CPRG planning grants (FL, IA, KY, SD, WY), FL/IA/KY already held legacy 2008/2011 CAPs (=1), leaving only SD and WY at 0 in 2024-2026 (49 of 51 jurisdictions = 1). "
            "Researchers estimating dynamic policy indices post-2023 should default to climate_action_plan_state_initiated and treat climate_action_plan_incl_cprg as a sensitivity check given the exogenous federal funding shock."
        ),
        "last_verified_year_2026": "2026",
        "primary_sources_2026": (
            "EPA Official CPRG PCAP Table (https://www.epa.gov/inflation-reduction-act/priority-climate-action-plans-states-msas-tribes-and-territories); "
            "EPA CPRG Program Portal (https://www.epa.gov/inflation-reduction-act/climate-pollution-reduction-grants); "
            "C2ES U.S. State Climate Action Plans Aug 2024 (https://www.c2es.org/document/climate-action-plans/)."
        ),
    },
    {
        "variable": "environment_publicbenefit_funds_21",
        "bw_source_url": "https://www.c2es.org/document/public-benefit-funds/",
        "url_status": "404 Not Found on c2es.org (archived via Wayback 2021-02-28 & underlying Carto map public_benefit_funds still live; DSIRE API /api/v1/programs?type[]=46 live 200 OK; NGA PDF 404; ACEEE 2004 PDF 200 OK)",
        "validation_status": "AUDITED_AND_EXTENDED_WITH_CORRECTION",
        "historical_discrepancies_1998_2020": (
            "1) NV onset error: B&W coded NV=1 starting 2015, missing 14 years of Nevada's statutory Universal Energy Charge (NRS 702.160, enacted June 2001 by AB 661, eff. July 1, 2001, explicitly cited in C2ES's own PBF Carto database); corrected NV to 2001:1. "
            "2) Boundary between C2ES (36 states) and DSIRE (22 jurisdictions): B&W's 25 active jurisdictions = all 22 live DSIRE 2026 PBF jurisdictions (CA, CO, CT, DC, DE, HI, IL, MA, ME, MI, MN, MT, NH, NJ, NM, NY, OH, OR, PA, RI, VT, WI) plus 3 C2ES-only jurisdictions (MD SEIF 2008 funded via RGGI/ACPs; NV UEC 2001; VA GTSA 2018 ratepayer EE mandate). B&W properly excluded 11 utility-rate-case/DSM states shown loosely on C2ES's 2019 map (AR, AZ, FL, GA, IA, ID, IN, NC, TX, UT, WA—where C2ES itself notes FL and WA lack true PBFs). "
            "3) Omitted historical TX low-income SBF: Texas enacted a statutory System Benefit Fund in 1999 (SB 7, PURA § 39.903) primarily for low-income bill discounts, raided it for general revenue, and sunset it Sept 1, 2016 (HB 1101); kept TX=0 to match DSIRE RE/EE scope. "
            "4) Minor enactment-vs-effective lag in B&W: CT P.A. 98-28 enacted 1998 (B&W 1999); DC RETF enacted 1999/eff. 2000 -> SETF 2008 (B&W 2000); HI Act 162 2006 / PUC launch 2009 (B&W 2009)."
        ),
        "definitional_notes": (
            "No new states enacted a statutory Public Benefit Fund and no active PBF state fully repealed its fund during 2021-2026 (all 25 jurisdictions remain active = 1 through 2026). "
            "Key 2019-2026 statutory events verified: "
            "(a) OH HB 6 (2019) terminated utility EERS/EE riders effective Dec 31, 2020, but did NOT repeal Ohio's statutory Advanced Energy Fund / Energy Loan Fund (ORC § 4928.61, enacted 1999 SB 3), which remains actively listed in live DSIRE Public Benefits Funds (updated Jan 15, 2026); OH retained = 1 with explicit HB 6 caveat. "
            "(b) OR HB 3141 (2021) extended Oregon's Public Purpose Charge (SB 1149) past its Jan 1, 2026 sunset through Jan 1, 2036 (lowering PPC from 3% to 1.5% as conservation shifted to utility rates). "
            "(c) IL CEJA (SB 2408 / P.A. 102-0662, 2021) extended the Energy Efficiency Trust Fund (20 ILCS 687/6-6) through Dec 31, 2030. "
            "(d) CA CPUC D.20-08-042 (2020) extended EPIC through 2030. "
            "(e) CT SB 4 / P.A. 25-173 (2025) shifted hardship-protection costs to state bonds ($125M/yr FY26-27) while keeping the Clean Energy Fund (CT Green Bank) and Energy Efficiency Fund active. "
            "(f) MD HB 1532 (Utility RELIEF Act, April 2026) expanded SEIF electrification authorities."
        ),
        "last_verified_year_2026": "2026",
        "primary_sources_2026": (
            "DSIRE Live API Public Benefits Fund type=46 (35 active programs across 22 jurisdictions, updated through Jan 15, 2026: https://programs.dsireusa.org/system/program?type=46); "
            "C2ES Archived Public Benefit Funds Carto dataset public_benefit_funds (Aug 2019, https://c2es.carto.com/builder/6977f829-30b2-44e0-b401-8c95935ccdc3/embed/embed_map); "
            "NV AB 661 (2001) / NRS 702.160; OH ORC § 4928.61 & HB 6 (2019); OR HB 3141 (2021); IL P.A. 102-0662 (2021); CT P.A. 25-173 (2025); MD HB 1532 (2026)."
        ),
    },
    {
        "variable": "fgd_21",
        "bw_source_url": "https://www.dsireusa.org (DSIRE Generation Disclosure) ; Prasad & Munch (2012)",
        "url_status": "403 on root dsireusa.org (WAF), 200 OK on https://programs.dsireusa.org/system/program/tables and live JSON API /api/v1/programs?type[]=25",
        "validation_status": "VERIFIED_100PCT_STATE_MATCH_WITH_MINOR_TIMING_FIX",
        "historical_discrepancies_1998_2020": (
            "1) Exact 25/25 jurisdiction match between B&W 2020 and live 2026 DSIRE Generation Disclosure database (CA, CO, CT, DC, DE, FL, HI, IA, IL, MA, MD, ME, MI, MN, NH, NJ, NV, NY, OH, OR, PA, RI, TX, VA, WA). "
            "2) TX timing error: B&W coded TX=1 starting 2004, whereas Texas enacted mandatory Electricity Facts Label (EFL) fuel mix & emissions disclosure in 1999 restructuring legislation (SB 7, PURA § 39.101; PUCT Subst. R. 25.475 adopted Dec 2000; retail choice/EFL eff. Jan 1, 2002; 2004 was only a rule revision). Corrected TX to 1999:1 for consistency with B&W's enactment-year coding of all other restructuring states (CA 1997, IL 1997, MA 1997, ME 1997, CT 1998, DE/MD/NJ/OH/OR/VA 1999, MI/WA 2000, HI 2003, NH 2010). "
            "3) Minor note: RI Utility Restructuring Act passed 1996 (R.I.G.L. § 39-1-27.1), while RIPUC finalized environmental disclosure rules 2002-2004 (B&W 2004 retained as rule-adoption year)."
        ),
        "definitional_notes": (
            "Confirmed why B&W had last_change_yr = 2010: New Hampshire SB 327 (July 2010) was genuinely the last state to enact a mandatory retail-customer electricity fuel mix disclosure law! "
            "Live DSIRE 2026 verification (all 25 entries updated Aug 2023 through Jan 2026) and state regulatory checks confirm ZERO new retail fuel-mix disclosure enactments and ZERO repeals from 2011 through 2026. "
            "Other states (e.g., VT Rule 4.400, NC Utilities Commission fuel reports/REPS, NM ETA, WI PSC 111, UT/MT IRPs) collect utility generation data for RPS/IRP filings rather than mandating standardized retail-customer fuel mix disclosure labels. "
            "Several active states upgraded existing labels to include GHG intensity (e.g., CA AB 1110 eff. 2020; WA HB 1428 / CETA eff. 2021)."
        ),
        "last_verified_year_2026": "2026",
        "primary_sources_2026": (
            "DSIRE Live API Generation Disclosure type=25 (25 active jurisdictions, verified through Jan 6, 2026: https://programs.dsireusa.org/system/program?type=25); "
            "Texas SB 7 (1999) / PURA § 39.101 / PUCT Subst. R. 25.475; "
            "Washington Commerce Fuel Mix Disclosure & HB 1428 (2019) (https://www.commerce.wa.gov/growing-the-economy/energy/fuel-mix-disclosure/); "
            "New Hampshire SB 327 (2010)."
        ),
    },
    {
        "variable": "w_gg_rr_21",
        "bw_source_url": "C2ES (2017) [retired; https://www.c2es.org/document/greenhouse-gas-emissions-reporting/ -> 404]; Morey & Kirsch (2016)",
        "url_status": "404 Not Found (C2ES retired standalone state GHG reporting map after federal EPA GHGRP 40 CFR Part 98 superseded state registries)",
        "validation_status": "MAJOR_REPAIR_NA_RESOLVED_AND_STATUTORY_AUDIT",
        "historical_discrepancies_1998_2020": (
            "CRITICAL DATA FAILURE IN B&W: (1) ALL 50 states coded NA in 2019-2020 (100 missing cells); (2) DC omitted completely; (3) zero state changes recorded after 2010, missing multiple statutory enactments and repeals! "
            "Primary-source statutory corrections applied: "
            "FL: F.S. § 403.44 (HB 7135, 2008) was REPEALED by HB 4001 eff. July 1, 2012 (2 -> 0 in 2012; B&W left FL=2 through 2018). "
            "NM: 20.2.87 NMAC mandatory GHG reporting rule was REPEALED eff. Jan 1, 2011 (2 -> 1 TCR voluntary in 2011; Clear Horizons Act 2025 SB 4 and 2026 SB 18 failed; B&W left NM=2 through 2018). "
            "NC: On Nov 19, 2009 NC EMC explicitly declined to adopt proposed mandatory GHG reporting (15A NCAC 02Q .0207), relying on voluntary AERO & EPA GHGRP (corrected 2 -> 1 from 2007 TCR founding). "
            "MN: Minn. Stat. § 216H.021 (Laws 2009 Ch. 37) mandated annual MPCA GHG reporting for all air-permitted facilities starting 2010 (1 -> 2 in 2010; missed by B&W). "
            "HI: HAR Ch. 11-60.1 Subch. 11 (Act 234) eff. June 30, 2014 mandated stationary GHG reporting >=100k tons CO2e (1 -> 2 in 2014; missed by B&W). "
            "NV: AB 123 / NRS 445B.370 (NAC R004-09 eff. Jan 2010) mandated >=5 MW power plant GHG reporting in 2010, then REPEALED May 29, 2011 by SB 12 Ch. 153 (2 in 2010 -> 1 in 2011-2026). "
            "CO: HB 19-1261 / SB 19-096 (May 2019) + AQCC Reg. No. 22 (May 22, 2020) enacted mandatory state GHG reporting (1 -> 2 in 2020). "
            "DC: Added DC=1 (2008-2026, The Climate Registry member; no state power-plant mandate)."
        ),
        "definitional_notes": (
            "IMPORTANT FEDERAL FLOOR CAVEAT: Since Jan 1, 2010, EPA's federal Greenhouse Gas Reporting Program (GHGRP, 40 CFR Part 98, published Oct 30, 2009) has mandated annual GHG reporting for power plants >= 25,000 MT CO2e nationwide. "
            "Consistent with B&W's state-policy construct, w_gg_rr_21 measures STATE-LEVEL reporting mandates (2 = state statutory/regulatory mandatory reporting for power plants/stationary sources, including RGGI CO2 reporting and state air-code GHG rules) and voluntary state-backed registries (1 = The Climate Registry founding/member states or state voluntary GHG registries; 0 = none). "
            "2021-2026 dynamic changes: VA joined RGGI (HB 981/SB 1027 2020, 9VAC5-140 mandatory power plant CO2 reporting eff. Jan 1, 2021 -> 2 in 2021-2023), exited via Youngkin repeal eff. Dec 31, 2023 (-> 1 in 2024-2025 during appeal stay of Nov 2024 Floyd County Circuit Court ruling invalidating exit), and rejoined in 2026 after Gov. Spanberger signed HB 29 (March 2026), withdrew the appeal, and DEQ reinstated 9VAC5-140 (-> 2 in 2026). "
            "PA's 2022 RGGI rule (25 Pa. Code Ch. 145 Subch. E) was enjoined July 2022, invalidated Nov 2023, legislatively abrogated Nov 2025 (Act 45), and appeals dismissed moot Jan 2026 (stays 1). "
            "Active state mandates verified through 2026 (19 states): CA (expanded SB 253 2023), CO, CT, DE, HI, IA (Code § 455B.152 active, coordinates with EPA GHGRP), MA, MD, ME, MN, NH, NJ (N.J.A.C. 7:27-21 active continuously since 2003 + 7:27E), NY (expanded 6 NYCRR Part 253 Dec 2025), OR, RI, VA, VT, WA (expanded CCA 2021), WI (NR 438 Table 1 CO2 >= 100k tons/yr)."
        ),
        "last_verified_year_2026": "2026",
        "primary_sources_2026": (
            "EPA GHGRP 40 CFR Part 98; RGGI state CO2 Budget Trading rules (CT, DE, MA, MD, ME, NH, NJ, NY, RI, VA, VT); "
            "CA 17 CCR § 95100 & SB 253 (2023); CO HB 19-1261 & 5 CCR 1001-26 Reg. 22 (2020); HI HAR 11-60.1 Subch. 11 (2014); "
            "MN Stat. § 216H.021 (2009); IA Code § 455B.152; WI Admin. Code NR 438; OR OAR 340-215; WA RCW 70A.15.2200; "
            "FL HB 4001 (2012 repeal); NM 20.2.87 NMAC (2011 repeal) & 2026 SB 18 failure; NV SB 12 (2011 repeal); "
            "NC EMC Minutes Nov 19, 2009; VA HB 981 (2020), Floyd County Circuit Court (Nov 2024), VA HB 29 (Mar 2026); PA Act 45 (Nov 2025)."
        ),
    },
    {
        "variable": "w_environment_state_nepas_21",
        "bw_source_url": "https://ballotpedia.org/State_environmental_policy_acts",
        "url_status": "202 Accepted (WAF/bot-managed live page; verified via primary state statutes & Ballotpedia search)",
        "validation_status": "AUDITED_AND_EXTENDED_WITH_TWO_TIER_CORRECTIONS",
        "historical_discrepancies_1998_2020": (
            "Completely time-invariant 1998-2020 in B&W (all 17 state NEPAs enacted 1970-1991; ZERO enactments or repeals 1998-2026). "
            "TWO MAJOR STATUTORY MISCLASSIFICATIONS IN B&W CORRECTED: "
            "1) GA coded 2 in B&W ('also applies to local govs and/or private entities'), but Georgia Environmental Policy Act (O.C.G.A. § 12-16-1 et seq., 1991) applies ONLY to state government agencies and expressly EXCLUDES private entities (and excludes local govs except >50% or >$250k state-grant projects); corrected GA: 2 -> 1! "
            "2) HI coded 1 in B&W ('state gov only'), but Hawaii Environmental Policy Act (HRS Ch. 343, 1974) explicitly covers state AND county agencies/lands/funds AND private actions on public lands, conservation districts, shoreline areas, and historic sites; corrected HI: 1 -> 2! "
            "3) Borderline tier notes (kept at B&W=1 to preserve clean Tier-2 boundary where Tier 2 = laws directly binding local/county gov actions + private projects: CA, HI, MN, NY, WA): MA MEPA (M.G.L. c. 30 §§ 61-62I, originally enacted 1972, overhauled 1977 [B&W coded 1977]) and DC DCEPA (D.C. Code § 8-109.01, enacted Oct 1989 / eff. 1990) reach private projects requiring state/District permits; NJ operates via Executive Order 215 (1989), not statute; SDCL Ch. 34A-9 (1974) is permissive ('may'); VA Code § 10.1-1188 (1973) covers major state facilities >=$500k."
        ),
        "definitional_notes": (
            "No U.S. state enacted or repealed a State Environmental Policy Act between 1998 and 2026 (all 17 jurisdictions remain active through 2026: 5 at val=2 [CA, HI, MN, NY, WA], 12 at val=1 [CT, DC, GA, IN, MA, MD, MT, NC, NJ, SD, VA, WI], 34 at val=0). "
            "Important substantive-scope reforms (without repealing the underlying little NEPA): "
            "(a) MT MEPA (MCA § 75-1-101 et seq.): 2023 HB 971 prohibited GHG analysis -> struck down as unconstitutional by Montana Supreme Court in Held v. Montana (Dec 18, 2024) -> 2025 Legislature enacted SB 221 & HB 285 restricting MEPA substantive permit-denial remedies (Supreme Court declined emergency original jurisdiction Dec 23, 2025, remanding challenges to district court). "
            "(b) NC SEPA (N.C.G.S. § 113A-1 et seq.): S.L. 2015-90 (HB 795, 2015) sharply raised review thresholds to >$10M in state funds or >=10 acres of public land. "
            "Because this variable is 100% time-invariant across 1998-2026, it is absorbed by state fixed effects in TWFE regressions and contributes only cross-sectional discrimination in dynamic IRT models."
        ),
        "last_verified_year_2026": "2026",
        "primary_sources_2026": (
            "Ballotpedia State Environmental Policy Acts (https://ballotpedia.org/State_environmental_policy_acts); "
            "GA O.C.G.A. § 12-16-1 et seq.; HI HRS Ch. 343; MA M.G.L. c. 30 §§ 61-62I; DC Code § 8-109.01; "
            "MT MCA § 75-1-101, Held v. Montana (Mont. Dec 18, 2024), 2025 SB 221 & HB 285; "
            "NC N.C.G.S. § 113A-1 & S.L. 2015-90 (2015); NJ EO 215 (1989); VA Code § 10.1-1188; Marchman (2012)."
        ),
    },
]

os.makedirs(os.path.dirname(OUT_VAL), exist_ok=True)
with open(OUT_VAL, "w", encoding="utf-8", newline="") as f:
    vcols = [
        "variable", "bw_source_url", "url_status", "validation_status",
        "historical_discrepancies_1998_2020", "definitional_notes",
        "last_verified_year_2026", "primary_sources_2026",
    ]
    w = csv.DictWriter(f, fieldnames=vcols)
    w.writeheader()
    w.writerows(val_rows)

# ---------------------------------------------------------------------------
# 6. Write extension_group_E_provenance.csv
# ---------------------------------------------------------------------------
prov_rows = []


def add_prov(var, abb, ctype, yr_en, yr_eff, old20, newv, series_dict, bill, url, notes):
    prov_rows.append({
        "variable": var,
        "abb": abb,
        "change_type": ctype,
        "year_enacted": yr_en,
        "year_effective": yr_eff,
        "old_val_bw_2020": "NA" if old20 is None else old20,
        "new_val": newv,
        "val_2021": series_dict[abb][2021],
        "val_2022": series_dict[abb][2022],
        "val_2023": series_dict[abb][2023],
        "val_2024": series_dict[abb][2024],
        "val_2025": series_dict[abb][2025],
        "val_2026": series_dict[abb][2026],
        "bill_or_order": bill,
        "source_url": url,
        "notes": notes,
    })


# --- Provenance: climate_action_plan_state_initiated ---
add_prov(
    "climate_action_plan_state_initiated", "DC", "historical_addition", "2013", "2013",
    None, 1, cap_state,
    "Sustainable DC Plan (Feb 2013); Clean Energy DC Plan (Aug 2018); Carbon Free DC (Nov 2023)",
    "https://www.c2es.org/document/climate-action-plans/",
    "DC omitted in B&W (n=50). Added DC=1 starting 2013 (Sustainable DC Plan setting 50% GHG by 2032 goal; preceded by 2010 draft Climate of Opportunity; updated by Clean Energy DC 2018 and Carbon Free DC 2023). Matches C2ES existing-CAP layer."
)
add_prov(
    "climate_action_plan_state_initiated", "MO", "historical_correction", "NA", "NA",
    1, 0, cap_state,
    "No independent state CAP enacted (B&W 2002:1 error)",
    "https://www.c2es.org/document/climate-action-plans/",
    "B&W coded MO=1 from 2002-2020, but C2ES Aug 2024 Carto database explicitly classifies MO as having no independent state CAP (only March 2024 EPA CPRG PCAP). Corrected MO=0 across 1998-2026 in state-initiated series."
)
add_prov(
    "climate_action_plan_state_initiated", "LA", "enactment", "2022", "2022",
    0, 1, cap_state,
    "Louisiana Climate Action Plan (approved Jan 31, 2022; released Feb 2022; under EO JBE 2020-18)",
    "https://gov.louisiana.gov/assets/docs/CCI-Task-force/CAP/Climate_Action_Plan_FINAL_3.pdf",
    "Unanimously approved by Governor's Climate Initiatives Task Force (net-zero by 2050). Verified in C2ES Aug 2024 Carto database (last_published_cap=2022). Not formally rescinded under Gov. Landry (2024-2026) despite policy pivot."
)
add_prov(
    "climate_action_plan_state_initiated", "AK", "verified_pre_2021_repeal", "2019", "2019",
    0, 0, cap_state,
    "Administrative Order No. 309 (Feb 21, 2019, rescinding AO 289)",
    "https://www.c2es.org/document/climate-action-plans/",
    "Confirmed B&W reversal 2008:1 -> 2019:0. Gov. Mike Dunleavy formally rescinded prior climate strategy; remains 0 in state-initiated series 2021-2026 (switches to 1 in 2024 in incl_cprg via March 2024 PCAP)."
)
add_prov(
    "climate_action_plan_state_initiated", "FL", "status_audit_note", "2024", "2024",
    1, 1, cap_state,
    "HB 1645 (signed May 15, 2024, eff. July 1, 2024; removes statutory climate references from Ch. 377)",
    "https://www.c2es.org/document/climate-action-plans/",
    "Retained 1 to strictly match B&W/C2ES definition (C2ES Aug 2024—updated after HB 1645—still lists FL's 2008 Energy and Climate Action Plan as existing, alongside legacy un-rescinded plans in AZ 2006, AR 2008, IA 2008, NH 2009, KY 2011, SC 2008, VA 2008). Flagged as inactive legacy plan."
)

# --- Provenance: climate_action_plan_incl_cprg (16 CPRG PCAP adopters in 2024) ---
for abb in sorted(CPRG_NEW_2024_STATES.keys()):
    plan_title, lead_org = CPRG_NEW_2024_STATES[abb]
    old20 = bw_cap[abb][2020]
    add_prov(
        "climate_action_plan_incl_cprg", abb, "cprg_pcap_shock", "2024", "2024",
        old20, 1, cap_cprg,
        f"EPA CPRG Priority Climate Action Plan (IRA Sec. 60114; submitted March 1, 2024): {plan_title}",
        "https://www.epa.gov/inflation-reduction-act/priority-climate-action-plans-states-msas-tribes-and-territories",
        f"Lead agency: {lead_org}. State lacked an independent state-initiated CAP prior to 2024 (AK rescinded 2019; MO had no state CAP despite B&W 2002 coding) and accepted $3M noncompetitive EPA CPRG planning grant, submitting PCAP March 2024 and CCAP 2025-2026."
    )

# --- Provenance: environment_publicbenefit_funds_21 ---
add_prov(
    "environment_publicbenefit_funds_21", "NV", "historical_correction", "2001", "2001",
    1, 1, pbf,
    "AB 661 (2001), codified at NRS 702.160 (Universal Energy Charge)",
    "https://c2es.carto.com/builder/6977f829-30b2-44e0-b401-8c95935ccdc3/embed/embed_map",
    "B&W coded NV=1 starting 2015, missing 14 years of Nevada's statutory Universal Energy Charge (0.39 mills/kWh non-bypassable surcharge enacted June 2001, eff. July 1, 2001, cited directly by C2ES). Corrected NV to 2001:1; active through 2026."
)
add_prov(
    "environment_publicbenefit_funds_21", "OH", "status_audit_note", "2019", "2021",
    1, 1, pbf,
    "HB 6 (2019) repealing EERS riders vs. ORC § 4928.61 Advanced Energy Fund / Energy Loan Fund (SB 3, 1999)",
    "https://programs.dsireusa.org/system/program/detail/203",
    "HB 6 terminated Ohio's statutory utility EERS/EE riders effective Dec 31, 2020, but Ohio's statutory Advanced Energy Fund / Energy Loan Fund (ORC § 4928.61) remained unrepealed and actively lending in DSIRE Public Benefits Funds (verified Jan 15, 2026). Retained 1 with explicit HB 6 caveat."
)
add_prov(
    "environment_publicbenefit_funds_21", "OR", "reauthorization_maintained", "2021", "2022",
    1, 1, pbf,
    "HB 3141 (2021), extending SB 1149 Public Purpose Charge through Jan 1, 2036",
    "https://programs.dsireusa.org/system/program/detail/5803",
    "Extended Oregon's Public Purpose Charge (originally set to sunset Jan 1, 2026) through Jan 1, 2036, reducing PPC rate from 3% to 1.5% as energy conservation shifted to utility rates."
)
add_prov(
    "environment_publicbenefit_funds_21", "IL", "reauthorization_maintained", "2021", "2021",
    1, 1, pbf,
    "Climate and Equitable Jobs Act (SB 2408 / P.A. 102-0662, Sept 2021), 20 ILCS 687/6-6",
    "https://programs.dsireusa.org/system/program/detail/2291",
    "Reauthorized Illinois Energy Efficiency Trust Fund (originally set to sunset Dec 31, 2020) through Dec 31, 2030. Verified active in DSIRE Jan 15, 2026."
)
add_prov(
    "environment_publicbenefit_funds_21", "CT", "status_audit_note", "2025", "2025",
    1, 1, pbf,
    "SB 4 / Public Act 25-173 (2025)",
    "https://programs.dsireusa.org/system/program/detail/157",
    "Shifted certain low-income hardship charges off electric bills onto state bonds ($125M/yr FY26-27), while preserving Connecticut Clean Energy Fund (CT Green Bank) and Energy Efficiency Fund (DSIRE verified June 3, 2025)."
)
add_prov(
    "environment_publicbenefit_funds_21", "MD", "status_audit_note", "2026", "2026",
    1, 1, pbf,
    "Strategic Energy Investment Fund (Md. Code State Gov't § 9-20B-05); Utility RELIEF Act (HB 1532, April 2026)",
    "https://c2es.carto.com/builder/6977f829-30b2-44e0-b401-8c95935ccdc3/embed/embed_map",
    "SEIF funded via RGGI auction proceeds and RPS ACPs (in C2ES, outside DSIRE utility-surcharge PBF category). Active and expanded for building/transport electrification by HB 1532 in April 2026."
)
add_prov(
    "environment_publicbenefit_funds_21", "TX", "status_audit_note", "1999", "2016",
    0, 0, pbf,
    "SB 7 (1999) / PURA § 39.903 System Benefit Fund; HB 1101 (2015) sunset Sept 1, 2016",
    "https://programs.dsireusa.org/system/program?type=46",
    "Texas enacted a non-bypassable System Benefit Fund in 1999 mainly for low-income bill discounts, swept surplus revenues, and sunset it Sept 1, 2016. Kept TX=0 across 1998-2026 to match B&W and DSIRE RE/EE PBF scope."
)

# --- Provenance: fgd_21 ---
add_prov(
    "fgd_21", "TX", "historical_correction", "1999", "2002",
    1, 1, fgd,
    "SB 7 (1999), PURA § 39.101; PUCT Subst. R. 25.475 (Electricity Facts Label)",
    "https://programs.dsireusa.org/system/program/detail/15",
    "B&W coded TX=1 starting 2004 (rule amendment year), whereas SB 7 enacted EFL fuel mix & emissions disclosure in 1999 (rules adopted Dec 2000; eff. Jan 1, 2002). Corrected TX to 1999:1 for consistency with B&W's enactment-year coding of all other restructuring states. Active through 2026."
)
add_prov(
    "fgd_21", "WA", "status_audit_note", "2019", "2021",
    1, 1, fgd,
    "RCW 19.29A (2000); expanded by HB 1428 / Clean Energy Transformation Act (2019)",
    "https://programs.dsireusa.org/system/program/detail/87",
    "Fuel mix disclosure active since 2000; starting 2021 utilities must also calculate and report GHG content of retail electricity. All 25 DSIRE Generation Disclosure jurisdictions verified active with zero new states or repeals 2011-2026."
)

# --- Provenance: w_gg_rr_21 (ALL 51 jurisdictions documented because B&W coded ALL 50 states NA in 2019-2020 and omitted DC!) ---
ghg_special = {
    "CO": ("enactment", "2019", "2020", "HB 19-1261 & SB 19-096 (May 30, 2019); AQCC Regulation No. 22 (5 CCR 1001-26, May 22, 2020)",
           "https://cdphe.colorado.gov/air-pollution/climate-change",
           "Moved from TCR voluntary (1 in 2007-2019) to state mandatory GHG reporting (2 in 2020-2026) for stationary sources/power plants >=25,000 MT CO2e. Also resolves B&W 2019-2020 NA."),
    "VA": ("enactment_repeal_reinstatement", "2020/2023/2026", "2021/2024/2026", "HB 981/SB 1027 (2020) & 9VAC5-140; Youngkin repeal eff. Dec 31, 2023; Floyd County Cir. Ct. (Nov 2024); HB 29 (Mar 2026)",
           "https://www.deq.virginia.gov/our-programs/air/greenhouse-gases/rggi",
           "B&W had 1 (2009-2018) and NA (2019-2020). Mandatory RGGI power-plant CO2 reporting 2021-2023 (=2); repealed eff. Dec 31, 2023 -> 1 in 2024-2025 during appeal stay of Nov 2024 ruling; Gov. Spanberger signed HB 29 (Mar 2026), withdrew appeal, DEQ reinstated 9VAC5-140 mid-2026 (=2 in 2026)."),
    "FL": ("historical_repeal_missed_by_bw", "2012", "2012", "HB 4001 (2012), repealing Florida Climate Protection Act F.S. § 403.44 (eff. July 1, 2012)",
           "https://www.flsenate.gov/Session/Bill/2012/4001",
           "B&W coded FL=2 through 2018 and NA in 2019-2020, missing the July 1, 2012 statutory repeal of F.S. § 403.44 and GHG registry cost recovery (§ 366.8255). Corrected FL: 2 (2008-2011) -> 0 (2012-2026)."),
    "NM": ("historical_repeal_missed_by_bw", "2011", "2011", "Repeal of 20.2.87 NMAC (eff. Jan 1, 2011); SB 190 (2011); 2025 SB 4 & 2026 SB 18 (Clear Horizons Act) failed",
           "https://www.env.nm.gov/air-quality/",
           "B&W coded NM=2 through 2018 and NA in 2019-2020, missing the Jan 1, 2011 repeal of standalone mandatory GHG reporting rule 20.2.87 NMAC. Corrected NM: 2 (2009-2010) -> 1 (2011-2026, TCR voluntary / EPA GHGRP). 2026 SB 18 defeated 19-23 on Senate floor."),
    "NC": ("historical_correction", "2009", "2009", "NC Environmental Management Commission decision (Nov 19, 2009) declining proposed mandatory GHG rule 15A NCAC 02Q .0207",
           "https://www.deq.nc.gov/about/divisions/air-quality",
           "B&W coded NC=2 (2009-2018) and NA (2019-2020), apparently reflecting the proposed rule before EMC rejected it on Nov 19, 2009 in favor of voluntary AERO reporting & federal GHGRP. NC was a May 2007 TCR founding member; corrected NC=1 (2007-2026)."),
    "MN": ("historical_enactment_missed_by_bw", "2009", "2010", "Minn. Stat. § 216H.021 (Laws 2009, Ch. 37, Art. 1, § 52)",
           "https://www.revisor.mn.gov/statutes/cite/216H.021",
           "B&W left MN=1 through 2018 and NA in 2019-2020, missing Minn. Stat. § 216H.021 mandating annual GHG reporting to MPCA by air-permitted facilities (incl. power plants) starting 2010. Corrected MN: 1 (2007-2009) -> 2 (2010-2026)."),
    "HI": ("historical_enactment_missed_by_bw", "2007/2014", "2014", "Act 234 (2007); HAR Chapter 11-60.1 Subchapter 11 (eff. June 30, 2014)",
           "https://health.hawaii.gov/cab/greenhouse-gas-program/",
           "B&W left HI=1 through 2018 and NA in 2019-2020, missing DOH's June 30, 2014 mandatory stationary GHG reporting & cap rules (>=100,000 tons CO2e). Corrected HI: 1 (2007-2013) -> 2 (2014-2026)."),
    "NV": ("historical_correction", "2007/2011", "2010/2011", "AB 123 / NRS 445B.370 (2007; NAC R004-09 eff. Jan 2010); repealed by SB 12 (Ch. 153, May 29, 2011); SB 254 (2019) inventory",
           "https://www.leg.state.nv.us/Session/76th2011/Bills/SB/SB12_EN.pdf",
           "B&W coded NV=1 (2010-2018) and NA (2019-2020), missing mandatory power-plant (>=5 MW) GHG reporting in effect Jan 2010 until repealed May 29, 2011 by SB 12 as duplicative of EPA GHGRP. Corrected NV: 2 (2010) -> 1 (2011-2026, TCR voluntary / NDEP state inventory)."),
    "DC": ("historical_addition", "2008", "2008", "The Climate Registry member (joined by Aug 2008)",
           "https://www.theclimateregistry.org/",
           "DC omitted in B&W (n=50). Added DC=1 (voluntary TCR member, 2008-2026); no state mandatory power-plant GHG reporting statute (DC has virtually zero utility-scale fossil generation)."),
    "PA": ("na_fill_and_status_note", "2022/2025", "NA", "25 Pa. Code Ch. 145 Subch. E (RGGI rule enjoined July 2022, invalidated Nov 2023, abrogated Nov 2025 Act 45 / SB 160 / HB 416)",
           "https://www.dep.pa.gov/Citizens/climate/Pages/RGGI.aspx",
           "Resolved B&W 2019-2020 NA -> 1 (TCR voluntary). PA's 2022 administrative RGGI rule never took effect (Commonwealth Court Bowfin KeyCon ruling Nov 2023; legislatively abrogated Nov 2025; PA Supreme Court dismissed appeals moot Jan 2026)."),
    "NY": ("na_fill_and_extension", "2009/2025", "2009/2026", "RGGI 6 NYCRR Part 242 (2009); DEC Mandatory GHG Reporting Program 6 NYCRR Part 253 (finalized Dec 2025)",
           "https://dec.ny.gov/environmental-protection/climate-change/mandatory-greenhouse-gas-reporting",
           "Resolved B&W 2019-2020 NA -> 2 and extended 2021-2026 at 2. Mandatory power-plant CO2 reporting active continuously since 2009 and expanded economy-wide by Part 253 in Dec 2025."),
}

# Authority strings for remaining 14 active val=2 states
MANDATORY_AUTH = {
    "CA": ("AB 32 (2006) / 17 CCR § 95100 (MRR); expanded SB 253 (2023)", "https://ww2.arb.ca.gov/our-work/programs/mandatory-greenhouse-gas-emissions-reporting"),
    "CT": ("RGGI RCSA § 22a-174-31 & P.A. 08-98 mandatory GHG reporting", "https://portal.ct.gov/deep/climate-change/regional-greenhouse-gas-initiative"),
    "DE": ("RGGI 7 DE Admin. Code 1147 mandatory power-plant CO2 reporting", "https://dnrec.delaware.gov/climate-coastal-energy/rggi/"),
    "IA": ("SF 485 (2007) / Iowa Code § 455B.152 & 567 IAC Ch. 20-21 (active; coordinates with EPA GHGRP)", "https://www.legis.iowa.gov/docs/code/455B.152.pdf"),
    "MA": ("GWSA (2008) / 310 CMR 7.71 & RGGI 310 CMR 7.70", "https://www.mass.gov/guides/massdep-greenhouse-gas-ghg-reporting-program"),
    "MD": ("RGGI COMAR 26.09.02 & GGRA (2009) mandatory GHG reporting", "https://mde.maryland.gov/programs/air/ClimateChange/RGGI/Pages/index.aspx"),
    "ME": ("RGGI 06-096 CMR Ch. 156 & 38 M.R.S. § 575", "https://www.maine.gov/dep/air/emissions/rggi.html"),
    "NH": ("RGGI RSA 125-O:19-29 / Env-A 4600 mandatory power-plant CO2 reporting", "https://www.des.nh.gov/climate-and-sustainability/climate-change/rggi"),
    "NJ": ("GWRA P.L. 2007 c. 112; N.J.A.C. 7:27-21 (CO2 emission statements continuous 2003-2026) & N.J.A.C. 7:27E (2022); RGGI rejoin 2020", "https://dep.nj.gov/ghg/"),
    "OR": ("HB 3543 (2007) / OAR 340-215 mandatory GHG reporting (active & expanded)", "https://www.oregon.gov/deq/ghgp/Pages/default.aspx"),
    "RI": ("RGGI 250-RICR-120-05-47 mandatory power-plant CO2 reporting", "https://dem.ri.gov/environmental-protection-bureau/air-resources/rggi"),
    "VT": ("RGGI 30 V.S.A. § 255 / VT CO2 Budget Trading Program & GWSA reporting", "https://dec.vermont.gov/air-quality/climate-change"),
    "WA": ("HB 2815 (2008) / RCW 70A.15.2200 & WAC 173-441; expanded Climate Commitment Act SB 5126 (2021)", "https://ecology.wa.gov/Air-Climate/Reducing-Greenhouse-Gas-Emissions/Reporting-greenhouse-gas-emissions"),
    "WI": ("Wis. Admin. Code ch. NR 438 Table 1 (mandatory annual air emissions inventory incl. CO2 >= 100,000 tons/yr)", "https://docs.legis.wisconsin.gov/code/admin_code/nr/400/438"),
}

for abb in ALL_ABBS:
    if abb in ghg_special:
        ctype, ye, yef, bill, url, notes = ghg_special[abb]
        old20 = None  # B&W had NA in 2020 for all 50 states and omitted DC
        add_prov("w_gg_rr_21", abb, ctype, ye, yef, old20, ghg[abb][2026], ghg, bill, url, notes)
    else:
        v18 = bw_ghg[abb][2018]
        if v18 == 2:
            bill, url = MANDATORY_AUTH[abb]
            notes = f"Resolved B&W 2019-2020 NA -> 2 and extended 2021-2026 at 2; state mandatory GHG reporting verified active through 2026 (B&W 2018={v18})."
        elif v18 == 1:
            bill = "The Climate Registry / voluntary state GHG registry (no separate state power-plant mandate; federal EPA GHGRP applies nationwide)"
            url = "https://www.theclimateregistry.org/"
            notes = f"Resolved B&W 2019-2020 NA -> 1 and extended 2021-2026 at 1 (B&W 2018={v18}; no state mandatory power-plant GHG reporting enacted 2019-2026)."
        else:
            bill = "No state GHG registry or mandatory state reporting statute (federal EPA GHGRP 40 CFR Part 98 applies nationwide since 2010)"
            url = "https://www.epa.gov/ghgreporting"
            notes = f"Resolved B&W 2019-2020 NA -> 0 and extended 2021-2026 at 0 (B&W 2018={v18}; no state GHG reporting program enacted 2019-2026)."
        add_prov("w_gg_rr_21", abb, "na_fill_and_extension", "NA", "NA", None, ghg[abb][2026], ghg, bill, url, notes)

# --- Provenance: w_environment_state_nepas_21 ---
add_prov(
    "w_environment_state_nepas_21", "GA", "historical_correction", "1991", "1991",
    2, 1, nepa,
    "Georgia Environmental Policy Act (O.C.G.A. § 12-16-1 et seq., 1991)",
    "https://ballotpedia.org/State_environmental_policy_acts",
    "B&W erroneously coded GA=2 ('also applies to local govs and/or private entities'). Statute applies ONLY to state agencies and expressly excludes private entities (and local govs except >50%/$250k state grants). Corrected GA=1 across 1998-2026."
)
add_prov(
    "w_environment_state_nepas_21", "HI", "historical_correction", "1974", "1974",
    1, 2, nepa,
    "Hawaii Environmental Policy Act (HRS Chapter 343, 1974)",
    "https://ballotpedia.org/State_environmental_policy_acts",
    "B&W erroneously coded HI=1 ('state gov only'). HRS § 343-5 explicitly applies to state AND county agencies/lands/funds AND private actions on public lands, conservation districts, shoreline areas, and historic sites. Corrected HI=2 across 1998-2026."
)
add_prov(
    "w_environment_state_nepas_21", "MT", "status_audit_note", "2023/2024/2025", "2023/2024/2025",
    1, 1, nepa,
    "MEPA (MCA § 75-1-101); 2023 HB 971 struck down in Held v. Montana (Mont. Dec 18, 2024); 2025 SB 221 & HB 285",
    "https://climatecasechart.com/case/held-v-montana/",
    "HB 971 (2023) barred GHG review under MEPA; Montana Supreme Court struck down HB 971 Dec 18, 2024; 2025 Legislature enacted SB 221 & HB 285 restricting MEPA substantive remedies (original-jurisdiction challenge declined Dec 23, 2025 to proceed in district court). Core state-agency MEPA remains active (1)."
)
add_prov(
    "w_environment_state_nepas_21", "NC", "status_audit_note", "2015", "2015",
    1, 1, nepa,
    "North Carolina SEPA (N.C.G.S. § 113A-1); Session Law 2015-90 (HB 795)",
    "https://www.ncleg.gov/EnactedLegislation/SessionLaws/HTML/2015-2016/SL2015-90.html",
    "S.L. 2015-90 sharply narrowed NCEPA trigger thresholds to >$10M in state funds or >=10 acres of public land, but did not repeal NCEPA. Retained 1 across 1998-2026."
)

with open(OUT_PROV, "w", encoding="utf-8", newline="") as f:
    pcols = [
        "variable", "abb", "change_type", "year_enacted", "year_effective",
        "old_val_bw_2020", "new_val",
        "val_2021", "val_2022", "val_2023", "val_2024", "val_2025", "val_2026",
        "bill_or_order", "source_url", "notes",
    ]
    w = csv.DictWriter(f, fieldnames=pcols)
    w.writeheader()
    w.writerows(prov_rows)

# ---------------------------------------------------------------------------
# 7. Print summary verification report
# ---------------------------------------------------------------------------
print(f"Wrote {OUT_CLEAN}: {len(ALL_ABBS) * len(YEARS)} data rows (+1 header)")
print(f"Wrote {OUT_VAL}: {len(val_rows)} rows")
print(f"Wrote {OUT_PROV}: {len(prov_rows)} rows")
print("\n=== 2026 DISTRIBUTION SUMMARY ===")
for label, d in [
    ("climate_action_plan_state_initiated", cap_state),
    ("climate_action_plan_incl_cprg", cap_cprg),
    ("environment_publicbenefit_funds_21", pbf),
    ("fgd_21", fgd),
    ("w_gg_rr_21", ghg),
    ("w_environment_state_nepas_21", nepa),
]:
    c98 = dict(sorted(Counter(d[a][1998] for a in ALL_ABBS).items()))
    c20 = dict(sorted(Counter(d[a][2020] for a in ALL_ABBS).items()))
    c26 = dict(sorted(Counter(d[a][2026] for a in ALL_ABBS).items()))
    print(f"  {label:38s} | 1998={c98} | 2020={c20} | 2026={c26}")

print("\n=== ALL DIFFS vs RAW B&W OVERLAP (1998-2020, excluding NA fills & missing DC) ===")
for label, d, bw in [
    ("climate_action_plan_state_initiated", cap_state, bw_cap),
    ("environment_publicbenefit_funds_21", pbf, bw_pbf),
    ("fgd_21", fgd, bw_fgd),
    ("w_gg_rr_21", ghg, bw_ghg),
    ("w_environment_state_nepas_21", nepa, bw_nepa),
]:
    diffs = []
    for abb in ALL_ABBS:
        if abb not in bw:
            continue
        yrs_diff = []
        for yr in range(1998, 2021):
            bv = bw[abb].get(yr)
            nv = d[abb][yr]
            if bv is not None and bv != nv:
                yrs_diff.append((yr, bv, nv))
        if yrs_diff:
            diffs.append((abb, yrs_diff[0][0], yrs_diff[-1][0], len(yrs_diff), yrs_diff[0][1], yrs_diff[0][2]))
    print(f"  {label}: {diffs}")
