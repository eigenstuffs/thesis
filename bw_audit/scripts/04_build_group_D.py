#!/usr/bin/env python3
"""
04_build_group_D.py
Primary-source audit (1998-2020) and extension (2021-2026) of Bergquist & Warshaw (2023)
Policy Group D (5 policies across all 50 US states + DC):
  1. environment_CA_car_emissions_standards_21 (+ acc2_zev_mandate, acc2_full_2035, acc2_state_pause_2526)
  2. environment_preemption_naturalgasbans (gas_preemption_audited + gas_preemption_incl_wa_i2066)
  3. z_gasoline_tax (z_gasoline_tax_nominal, z_gasoline_tax_real_cpi, z_gasoline_tax_bw_raw)
  4. w_complete_streets_21 (+ w_complete_streets_21_conservative)
  5. public_building_standards (public_building_standards_dsire + public_building_standards_audited)

Outputs:
  - bw_audit/logs/validation_group_D.csv
  - bw_audit/logs/extension_group_D_provenance.csv
  - bw_audit/data_clean/policies_group_D_1998_2026.csv
"""

import csv
import math
from collections import defaultdict
from pathlib import Path

BASE = Path("/Users/bohrnsen/Documents/GitHub/thesis")
RAW_BW = BASE / "awh/data_cache/repo_data/replication/policy_data"
RAW_AUDIT = BASE / "bw_audit/data_raw"
LOGS_DIR = BASE / "bw_audit/logs"
CLEAN_DIR = BASE / "bw_audit/data_clean"

LOGS_DIR.mkdir(parents=True, exist_ok=True)
CLEAN_DIR.mkdir(parents=True, exist_ok=True)

STATES = sorted([
    "AK","AL","AR","AZ","CA","CO","CT","DC","DE","FL",
    "GA","HI","IA","ID","IL","IN","KS","KY","LA","MA",
    "MD","ME","MI","MN","MO","MS","MT","NC","ND","NE",
    "NH","NJ","NM","NV","NY","OH","OK","OR","PA","RI",
    "SC","SD","TN","TX","UT","VA","VT","WA","WI","WV","WY"
])
YEARS = list(range(1998, 2027))


def load_bw_wide(filename):
    out = {}
    with open(RAW_BW / filename, encoding="utf-8-sig") as f:
        for row in csv.DictReader(f):
            abb = (row.get("abb") or "").strip()
            if abb not in STATES:
                continue
            out[abb] = {}
            for k, v in row.items():
                if k and k.strip().isdigit():
                    yr = int(k.strip())
                    val = (v or "").strip()
                    out[abb][yr] = float(val) if val != "" else None
    assert len(out) == 51, f"{filename}: expected 51 states, got {len(out)}"
    return out


def load_cpi_annual():
    by_yr = defaultdict(list)
    with open(RAW_AUDIT / "CPIAUCSL.csv", encoding="utf-8-sig") as f:
        for r in csv.DictReader(f):
            yr = int(r["observation_date"][:4])
            val = (r["CPIAUCSL"] or "").strip()
            if val and 1998 <= yr <= 2026:
                by_yr[yr].append(float(val))
    return {yr: round(sum(vals) / len(vals), 4) for yr, vals in by_yr.items()}


# ==============================================================================
# 1. CLEAN CARS (Section 177 LEV/ZEV + ACC II)
# ==============================================================================
bw_ca_car = load_bw_wide("environment_CA_car_emissions_standards_21.csv")

# Audited Section 177 AB 1493 Clean Cars (1998-2001 = NA per B&W AB 1493 scope; 2002-2026 audited)
def build_clean_cars():
    ca_car = {s: {} for s in STATES}
    acc2 = {s: {} for s in STATES}
    acc2_full = {s: {} for s in STATES}
    acc2_pause = {s: {} for s in STATES}

    # Start from B&W 2002-2020 baseline, then apply verified corrections and 2021-2026 extensions
    for s in STATES:
        for y in YEARS:
            if y < 2002:
                ca_car[s][y] = None
            elif y <= 2020:
                ca_car[s][y] = int(bw_ca_car[s][y])
            else:
                ca_car[s][y] = int(bw_ca_car[s][2020])
            acc2[s][y] = 0
            acc2_full[s][y] = 0
            acc2_pause[s][y] = 0

    # Historical correction: FL formally repealed Rule 62-285.400 on Feb 16, 2012 (B&W erroneously had 2012=1)
    ca_car["FL"][2012] = 0

    # 2021-2026 Section 177 adoptions & exits/repeals:
    # MN: adopted July 26, 2021 (Minn. R. 7023.0150-0300, MY 2025 only); formally repealed Dec 14, 2026
    for y in range(2021, 2026):
        ca_car["MN"][y] = 1
    ca_car["MN"][2026] = 0

    # NV: adopted Oct 22, 2021 (NAC Ch. 445B, MY 2025); unrepealed on books through Dec 2026
    for y in range(2021, 2027):
        ca_car["NV"][y] = 1

    # VA: enacted HB 1965 March 30, 2021 (eff. July 1, 2021); AG Opinion 24-022 (June 5, 2024) & Gov. Youngkin
    # exited CARB effective end of 2024 / Jan 1, 2025; Gov. Spanberger did not reinstate in 2026
    for y in range(2021, 2025):
        ca_car["VA"][y] = 1
    for y in [2025, 2026]:
        ca_car["VA"][y] = 0

    # NM: B&W raw 2021 CSV erroneously coded 2021=1; actual re-adoption of Clean Cars I (20.2.91 NMAC) was May 4-5, 2022
    ca_car["NM"][2021] = 0
    for y in range(2022, 2027):
        ca_car["NM"][y] = 1

    # Companion indicator: Advanced Clean Cars II (ACC II) adoption on-the-books (13 jurisdictions)
    acc2_adopt = {
        "CA": 2022, "NY": 2022, "OR": 2022, "VT": 2022, "WA": 2022,
        "MA": 2023, "MD": 2023, "CO": 2023, "NM": 2023, "DE": 2023,
        "NJ": 2023, "RI": 2023, "DC": 2023,
    }
    partial_82_by_2032 = {"CO", "DE", "NM"}
    # State-level enforcement pauses / non-enforcement actions in 2025-2026 (8 states)
    state_pause_start = {
        "MD": 2025,  # EO 01.01.2025.10 (Apr 4, 2025) waiving MY 2027-2028 penalties
        "VT": 2025,  # EO 04-25 (May 13, 2025) pausing MY 2026 through Dec 31, 2026
        "MA": 2025,  # MassDEP enforcement discretion (May 23, 2025) pausing MY 2026-2027
        "NY": 2025,  # NYSDEC enforcement discretion (Feb 14 & May 23, 2025) pausing MY 2026-2027
        "DE": 2025,  # Gov. Meyer confirmed post-June 2025 CRA that MY 2027 mandate will not take effect
        "OR": 2025,  # DEQ enforcement discretion MY 2026, extended Aug 3, 2026 through MY 2027
        "WA": 2025,  # Ecology enforcement discretion pausing MY 2026 through Dec 31, 2026
        "NM": 2026,  # NMED enforcement discretion notice Dec 2, 2026 covering MY 2027
    }
    for s, yr0 in acc2_adopt.items():
        for y in range(yr0, 2027):
            acc2[s][y] = 1
            if s not in partial_82_by_2032:
                acc2_full[s][y] = 1
    for s, yr0 in state_pause_start.items():
        for y in range(yr0, 2027):
            acc2_pause[s][y] = 1

    return ca_car, acc2, acc2_full, acc2_pause


# ==============================================================================
# 2. NATURAL GAS BAN PREEMPTION ("Energy Choice" Laws)
# ==============================================================================
# Verified 27 active statutory preemption states (year_enacted == year_effective for all 27)
GAS_PREEMPT_STATUTORY = {
    "AZ": (2020, "2020-02-21", "2020-08-25", "HB 2686 (Ch. 3)", "https://www.azleg.gov/legtext/54leg/2R/laws/0003.htm", "First state preemption law in US history; A.R.S. §§ 9-467, 9-810, 11-861"),
    "TN": (2020, "2020-03-20", "2020-03-20", "SB 1934 (Pub. Ch. 591)", "https://wapp.capitol.tn.gov/apps/BillInfo/Default.aspx?BillNumber=SB1934&ga=111", "T.C.A. §§ 7-51-2101 to 7-51-2103; further expanded 2022 PC 1100"),
    "OK": (2020, "2020-05-19", "2020-11-01", "HB 3619", "http://www.oklegislature.gov/BillInfo.aspx?Bill=hb3619&Session=2000", "11 O.S. § 14-107"),
    "LA": (2020, "2020-06-04", "2020-08-01", "SB 492 (Act 46)", "https://www.legis.la.gov/legis/BillInfo.aspx?s=20RS&b=SB492", "La. R.S. 33:4175"),
    "UT": (2021, "2021-02-25", "2021-02-25", "HB 17 (Ch. 15)", "https://le.utah.gov/~2021/bills/static/HB0017.html", "Utah Code §§ 10-9a-531, 17-27a-527"),
    "AR": (2021, "2021-03-09", "2021-07-28", "SB 137 (Act 308)", "https://www.arkleg.state.ar.us/Bills/Detail?id=SB137&ddBienniumSession=2021%2F2021R", "Ark. Code § 14-1-104"),
    "MS": (2021, "2021-03-17", "2021-03-17", "HB 632 (All Fuels Act)", "https://billstatus.ls.state.ms.us/2021/pdf/history/HB/HB0632.xml", "Miss. Code § 77-3-3"),
    "KY": (2021, "2021-03-25", "2021-06-29", "HB 207 (Ch. 120)", "https://apps.legislature.ky.gov/record/21rs/hb207.html", "KRS § 65.877"),
    "KS": (2021, "2021-04-09", "2021-04-22", "SB 24 (Kansas Energy Choice Act)", "https://www.kslegislature.gov/li_2022/b2021_22/measures/sb24/", "K.S.A. § 12-16,139; became law without Gov. Kelly's signature"),
    "IA": (2021, "2021-04-12", "2021-07-01", "HF 555", "https://www.legis.iowa.gov/legislation/BillBook?ga=89&ba=HF555", "Iowa Code §§ 331.301, 364.3"),
    "WY": (2021, "2021-04-14", "2021-07-01", "SF 152 (SEA 70 / Ch. 153)", "https://www.wyoleg.gov/Legislation/2021/SF0152", "Wyo. Stat. §§ 15-1-103, 18-2-101"),
    "WV": (2021, "2021-04-26", "2021-07-07", "HB 2842 (Ch. 75)", "https://www.wvlegislature.gov/Bill_Status/bills_history.cfm?INPUT=2842&year=2021&sessiontype=RS", "W. Va. Code § 8-12-23"),
    "IN": (2021, "2021-04-29", "2021-01-01", "HB 1191 (P.L. 180-2021)", "https://iga.in.gov/legislative/2021/bills/house/1191", "Ind. Code § 8-1-2-101.2; § 1 retroactive to Jan 1, 2021"),
    "AL": (2021, "2021-05-03", "2021-05-03", "HB 446 (Act 2021-336)", "https://legiscan.com/AL/bill/HB446/2021", "Ala. Code §§ 37-18-1 to 37-18-5"),
    "GA": (2021, "2021-05-06", "2021-05-06", "HB 150 (Act 254)", "https://www.legis.ga.gov/legislation/59515", "O.C.G.A. § 46-1-6"),
    "TX": (2021, "2021-05-18", "2021-05-18", "HB 17 (87th Leg. RS)", "https://capitol.texas.gov/BillLookup/History.aspx?LegSess=87R&Bill=HB17", "Tex. Util. Code § 181.903"),
    "FL": (2021, "2021-06-23", "2021-07-01", "HB 919 (Ch. 2021-150)", "https://www.flsenate.gov/Session/Bill/2021/919", "Fla. Stat. § 366.032"),
    "OH": (2021, "2021-07-01", "2021-09-30", "HB 201 (134th GA)", "https://www.legislature.ohio.gov/legislation/134/hb201", "Ohio Rev. Code §§ 4933.40-4933.42"),
    "MO": (2021, "2021-07-06", "2021-08-28", "HB 734", "https://house.mo.gov/Bill.aspx?bill=HB734&year=2021&code=R", "RSMo § 67.309"),
    "NH": (2021, "2021-08-24", "2021-10-23", "SB 86 (Ch. 224, Part II)", "https://www.gencourt.state.nh.us/bill_status/legacy/bs2016/bill_status.aspx?lsr=856&sy=2021&sortoption=&txtsessionyear=2021&txtbillnumber=sb86", "N.H. RSA § 674:51"),
    "ND": (2023, "2023-03-15", "2023-08-01", "HB 1234 (68th Leg.)", "https://www.ndlegis.gov/assembly/68-2023/regular/bill-overview/bo1234.html", "N.D.C.C. ch. 11-10 & ch. 40-01"),
    "ID": (2023, "2023-03-20", "2023-07-01", "HB 106 (Ch. 55)", "https://legislature.idaho.gov/sessioninfo/2023/legislation/H0106/", "Idaho Code § 67-6540 / local utility preemption"),
    "SD": (2023, "2023-03-27", "2023-07-01", "SB 174", "https://sdlegislature.gov/#/Session/Bill/24109", "S.D.C.L. § 6-1-24"),
    "MT": (2023, "2023-05-04", "2023-05-04", "SB 208 (68th Leg.)", "https://laws.leg.mt.gov/legprd/LAW0203W$BSRV.ActionQuery?P_SESS=20231&P_BLTP_BILL_TYP_CD=SB&P_BILL_NO=208", "Mont. Code Ann. §§ 7-1-111, 50-60-202"),
    "NC": (2023, "2023-06-26", "2023-06-26", "HB 130 (SL 2023-58, Part I)", "https://www.ncleg.gov/BillLookUp/2023/H130", "N.C.G.S. §§ 153A-145.10, 160A-205.5; became law without Gov. Cooper's signature"),
    "NE": (2024, "2024-04-15", "2024-07-19", "LB 867 (AM3054 / § 12)", "https://nebraskalegislature.gov/bills/view_bill.php?DocumentID=55075", "Incorporates LB 636; § 12 operative July 19, 2024 per § 13"),
    "ME": (2025, "2025-07-01", "2025-09-24", "LD 556 / SP 218 (P.L. 2025, ch. 456)", "https://legislature.maine.gov/legis/bills/display_ps.asp?LD=556&snum=132", "30-A M.R.S.A. § 3015; signed by Democratic Gov. Janet Mills"),
}

def build_gas_preemption():
    preempt = {s: {y: 0 for y in YEARS} for s in STATES}
    preempt_wa = {s: {y: 0 for y in YEARS} for s in STATES}
    for s, (yr, *_rest) in GAS_PREEMPT_STATUTORY.items():
        for y in range(yr, 2027):
            preempt[s][y] = 1
            preempt_wa[s][y] = 1
    # WA I-2066: passed Nov 5, 2024, eff. Dec 5, 2024; struck down King County Superior Court Mar 21, 2025;
    # affirmed 6-3 by WA Supreme Court Sept 17, 2026 (void ab initio -> 0 in primary series, 1 in 2024 in sensitivity)
    preempt_wa["WA"][2024] = 1
    return preempt, preempt_wa


# ==============================================================================
# 3. GASOLINE TAX (FTA Jan 1 Definition, $/gallon, 1998-2026)
# ==============================================================================
bw_gas = load_bw_wide("z_gasoline_tax.csv")

# Exact FTA Jan 1 series ($/gal) for 2020-2026:
# 2020: FTA mf_2020.pdf (Jan 1, 2020) — fixes B&W's skip of 2020 (with LA typo 20.001 corrected to statutory 20.125)
# 2021: FTA mf_2021.pdf (Jan 1, 2021) — exact 51/51 match to B&W's original 2020 column!
# 2022: FTA mf_2022.pdf (Jan 1, 2022) — with OK statutory $0.01 UST fee restored ($0.20, confirmed in FTA 2023 Book p. 479)
# 2023-2026: Component-matched FTA Jan 1 rates (excise + fixed per-gallon fees/petroleum taxes, excl. general retail sales tax)
#            verified from FTA 2023 Book (Sept 2023), FTA 2025 PDF, Tax Foundation 2024 cross-check, and official state DOR notices.
FTA_GAS_2020_2026 = {
    # abb: (2020,    2021,    2022,    2023,    2024,    2025,    2026)
    "AK": (0.0895,  0.0895,  0.0895,  0.0895,  0.0895,  0.0895,  0.0895),
    "AL": (0.2400,  0.2600,  0.2800,  0.2800,  0.2900,  0.2900,  0.3000),  # +2c Oct 2020, +2c Oct 2021, +1c Oct 2023, +1c Jul 2025
    "AR": (0.2480,  0.2480,  0.2480,  0.2490,  0.2500,  0.2500,  0.2500),  # 21.5c excise + wholesale (3.0/3.1/3.2c) + 0.3c env fee
    "AZ": (0.1900,  0.1900,  0.1900,  0.1900,  0.1900,  0.1900,  0.1900),  # 18.0c excise + 1.0c LUST
    "CA": (0.5330,  0.5550,  0.5660,  0.6290,  0.6590,  0.6760,  0.6870),  # Excise (47.3/50.5/51.1/53.9/57.9/59.6/61.2) + CDTFA prepaid sales (6.0/5.0/5.5/9.0/8.0/8.0/7.5)
    "CO": (0.2200,  0.2200,  0.2200,  0.2200,  0.2200,  0.2200,  0.2200),  # Fixed excise 22c (FTA excludes SB 21-260 RUF fee: +2c Apr23/+3c Jul23/+4c Jul24/+5c Jul25/+6c Jul26)
    "CT": (0.2500,  0.2500,  0.2500,  0.2500,  0.2500,  0.2500,  0.2500),  # Fixed excise 25c (FTA 2003-2022 excludes 8.1% PGET; 2022 temp holiday Apr-Dec 2022 phased back Jan-May 2023)
    "DC": (0.2350,  0.2880,  0.3380,  0.3420,  0.3490,  0.3530,  0.3570),  # 23.5c base + Local Transp Surcharge (0/5.3/10.3/10.7/11.4/11.8/12.2c eff Oct 1 prior yr)
    "DE": (0.2300,  0.2300,  0.2300,  0.2300,  0.2300,  0.2300,  0.2300),
    "FL": (0.34396, 0.32625, 0.33425, 0.34925, 0.36525, 0.37325, 0.38025), # State + SCETS + 6.0c statewide local + 0.125c insp (2023:20.2+8.6; 2024:21.0+9.4; 2025:21.5+9.7; 2026:22.0+9.9)
    "GA": (0.2790,  0.2870,  0.2910,  0.3120,  0.3230,  0.3310,  0.3330),  # Statutory GA DOR Jan 1 excise rates (excluding temporary executive suspensions)
    "HI": (0.1600,  0.1600,  0.1600,  0.1600,  0.1600,  0.1600,  0.1600),
    "IA": (0.3050,  0.3000,  0.3000,  0.3000,  0.3000,  0.3000,  0.3000),
    "ID": (0.3300,  0.3300,  0.3300,  0.3300,  0.3300,  0.3300,  0.3300),  # 32.0c + 1.0c Clean Water Fee
    "IL": (0.3910,  0.3980,  0.4030,  0.4030,  0.4650,  0.4810,  0.4940),  # MFT (38.0/38.7/39.2/39.2/45.4/47.0/48.3c) + 1.1c env & LUST fee (excludes 6.25% sales tax)
    "IN": (0.3000,  0.3100,  0.3200,  0.3300,  0.3400,  0.3500,  0.3600),  # IN DOR Notice #43 excise (eff Jul 1 prior yr; excludes 7% use tax)
    "KS": (0.2403,  0.2403,  0.2403,  0.2403,  0.2403,  0.2403,  0.2403),  # 24.0c + 0.03c insp fee
    "KY": (0.2600,  0.2600,  0.2600,  0.2600,  0.3010,  0.2780,  0.2640),  # Excise (24.6/24.6/24.6/24.6/28.7/26.4/25.0c) + 1.4c env assurance fee
    "LA": (0.20125, 0.20125, 0.20125, 0.20125, 0.20125, 0.20125, 0.20125), # 20.0c + 0.125c insp fee
    "MA": (0.2400,  0.2400,  0.2400,  0.2400,  0.2400,  0.2400,  0.2400),
    "MD": (0.3670,  0.3630,  0.3610,  0.4270,  0.4700,  0.4610,  0.4600),  # Comptroller combined applicable rate eff Jul 1 prior yr
    "ME": (0.3000,  0.3000,  0.3000,  0.3000,  0.3000,  0.3000,  0.3000),
    "MI": (0.2630,  0.2630,  0.2720,  0.2860,  0.3000,  0.3100,  0.5240),  # PA 20 of 2025 repealed 6% sales tax & raised excise to 52.4c eff Jan 1, 2026
    "MN": (0.2860,  0.2860,  0.2860,  0.2860,  0.2860,  0.3190,  0.3270),  # Excise (28.5/28.5/28.5/28.5/28.5/31.8/32.6c) + 0.1c insp fee (MHCCI indexing eff Jan 1, 2025)
    "MO": (0.1742,  0.1742,  0.1992,  0.2247,  0.2497,  0.2747,  0.2997),  # SB 262 excise (17/17/19.5/22/24.5/27/29.5c) + 0.42c(20-22)/0.47c(23-26) ag insp + UST fee
    "MS": (0.1840,  0.1840,  0.1840,  0.1840,  0.1840,  0.1840,  0.2140),  # 18.0c + 0.4c env; HB 1 (2025) raised excise to 21c Jul 1, 2025 (24c Jul 1, 2026)
    "MT": (0.3200,  0.3200,  0.3250,  0.3300,  0.3300,  0.3300,  0.3300),  # HB 473 stepped to 32.5c Jul 2021, 33.0c Jul 2022
    "NC": (0.3635,  0.3635,  0.3875,  0.4075,  0.4065,  0.4055,  0.4125),  # NCDOR excise (36.1/36.1/38.5/40.5/40.4/40.3/41.0c) + 0.25c insp tax
    "ND": (0.2300,  0.2300,  0.2300,  0.2300,  0.2300,  0.2300,  0.2300),
    "NE": (0.3020,  0.2960,  0.2570,  0.2990,  0.3000,  0.3130,  0.3270),  # NE DOR Jan 1 excise (29.3/28.7/24.8/29.0/29.1/30.4/31.8c) + 0.9c petroleum fee
    "NH": (0.23825, 0.23825, 0.23825, 0.23825, 0.23825, 0.23825, 0.23825), # 22.2c + 1.625c oil discharge cleanup fee
    "NJ": (0.4140,  0.5070,  0.4240,  0.4140,  0.4230,  0.4490,  0.4910),  # 10.5c fixed + PPGRT (30.9/40.2/31.9/30.9/31.8/34.4/38.6c)
    "NM": (0.18875, 0.18875, 0.18875, 0.18875, 0.18875, 0.18875, 0.18875), # 17.0c + 1.875c petroleum loading fee
    "NV": (0.23805, 0.24805, 0.23805, 0.23805, 0.23805, 0.23805, 0.23805), # 23.0c + 0.805c insp & cleanup (2021 reflects FTA mf_2021 24.805)
    "NY": (0.2545,  0.2465,  0.2535,  0.2615,  0.2535,  0.2455,  0.2385),  # 8.05c excise + NY Pub 908 Jan 1 PBT (17.4/16.6/17.3/18.1/17.3/16.5/15.8c)
    "OH": (0.3850,  0.3850,  0.3850,  0.3850,  0.3850,  0.3850,  0.3850),
    "OK": (0.2000,  0.2000,  0.2000,  0.2000,  0.2000,  0.2000,  0.2000),  # 19.0c excise + 1.0c UST indemnity fee (confirmed FTA 2023 Book p. 479)
    "OR": (0.3600,  0.3600,  0.3800,  0.3800,  0.4000,  0.4000,  0.4000),  # HB 2017: 38c Jan 1, 2022; 40c Jan 1, 2024
    "PA": (0.5760,  0.5760,  0.5760,  0.6110,  0.5760,  0.5760,  0.5760),  # Oil Company Franchise Tax: 61.1c in 2023, returned to 57.6c Jan 1, 2024
    "RI": (0.3500,  0.3500,  0.3500,  0.3500,  0.3800,  0.3800,  0.4100),  # Excise (34/34/34/34/37[Jul23]/37/40[Jul25]c) + 1.0c LUST fee
    "SC": (0.2275,  0.2475,  0.2675,  0.2875,  0.2875,  0.2875,  0.2875),  # +2c/yr Jul 1 through Jul 1, 2022 (28.0c) + 0.75c insp & LUST
    "SD": (0.3000,  0.3000,  0.3000,  0.3000,  0.3000,  0.3000,  0.3000),  # 28.0c + 2.0c insp fee
    "TN": (0.2740,  0.2740,  0.2740,  0.2740,  0.2740,  0.2740,  0.2740),  # 26.0c + 1.4c petr & env fee
    "TX": (0.2000,  0.2000,  0.2000,  0.2000,  0.2000,  0.2000,  0.2000),
    "UT": (0.3110,  0.3140,  0.3190,  0.3640,  0.3650,  0.3850,  0.3790),  # Jan 1 rack-price indexed (HB 575 cut to 31.9c eff Jul 1, 2026)
    "VA": (0.1620,  0.2120,  0.2620,  0.2800,  0.2980,  0.3080,  0.3170),  # VA DMV base excise eff Jul 1 prior yr (32.6c eff Jul 1, 2026)
    "VT": (0.3081,  0.3046,  0.3214,  0.3300,  0.3261,  0.3168,  0.3151),  # 13.1c fixed (12.1+1.0) + Q1 MFTA + MFTIA
    "WA": (0.4940,  0.4940,  0.4940,  0.4940,  0.4940,  0.4940,  0.5540),  # ESSB 5801 +6c eff Jul 1, 2025 -> 55.4c (56.5c eff Jul 1, 2026)
    "WI": (0.3290,  0.3290,  0.3290,  0.3290,  0.3290,  0.3290,  0.3290),  # 30.9c + 2.0c insp fee
    "WV": (0.3570,  0.3570,  0.3570,  0.3570,  0.3570,  0.3570,  0.3570),  # 20.5c flat + 15.2c variable statutory floor
    "WY": (0.2400,  0.2400,  0.2400,  0.2400,  0.2400,  0.2400,  0.2400),  # 23.0c + 1.0c license/UST
}

# Verified 1999 missing cells from FHWA Highway Statistics Table MF-205 & state DORs:
GAS_1999_FILL = {"NC": 0.212, "NE": 0.241, "WI": 0.254}

def build_gas_tax(cpi):
    nom = {s: {} for s in STATES}
    real = {s: {} for s in STATES}
    raw = {s: {} for s in STATES}
    cpi_2020 = cpi[2020]
    for s in STATES:
        for y in YEARS:
            raw[s][y] = bw_gas[s].get(y) if y <= 2020 else None
            if y < 2020:
                val = bw_gas[s][y]
                if val is None and y == 1999 and s in GAS_1999_FILL:
                    val = GAS_1999_FILL[s]
                # Fix NY 2018 B&W carryover error (FTA mf_2018.pdf = 24.9c vs B&W 24.2c)
                if s == "NY" and y == 2018:
                    val = 0.249
                nom[s][y] = val
            else:
                nom[s][y] = FTA_GAS_2020_2026[s][y - 2020]
            real[s][y] = round(nom[s][y] * (cpi_2020 / cpi[y]), 5)
    return nom, real, raw


# ==============================================================================
# 4. COMPLETE STREETS (w_complete_streets_21, 0/1/2, 1998-2026)
# ==============================================================================
bw_cs = load_bw_wide("w_complete_streets_21.csv")

def build_complete_streets():
    # Primary audited series (applies B&W 0/1/2 rubric consistently across SGA 2018/2021/2024 + SRP 2024/2026)
    cs_aud = {s: {} for s in STATES}
    # Conservative sensitivity (keeps B&W baseline 1s/start dates where ambiguous; fixes clear false zeros, WI repeal, KY 2022, NH 2025)
    cs_cons = {s: {} for s in STATES}

    for s in STATES:
        for y in YEARS:
            base = int(bw_cs[s][y]) if y <= 2020 else int(bw_cs[s][2020])
            cs_aud[s][y] = base
            cs_cons[s][y] = base

    # 5 Pre-2020 false zeros in B&W (all present in SGA 2018 & 2021 Excel files!):
    for y in range(2009, 2027):
        cs_aud["HI"][y] = 2; cs_cons["HI"][y] = 2      # Act 54 (SB 718, May 12, 2009)
        cs_aud["DE"][y] = 2; cs_cons["DE"][y] = 2      # Gov. Markell EO 6 (Apr 24, 2009) & DelDOT Policy
    for y in range(2010, 2027):
        cs_aud["DC"][y] = 2; cs_cons["DC"][y] = 2      # DDOT Departmental Order 06-2010 (Oct 15, 2010)
    for y in range(2012, 2027):
        cs_aud["GA"][y] = 2; cs_cons["GA"][y] = 2      # State Transportation Board Resolution & GDOT Policy (Sept 20, 2012)
    for y in range(2002, 2022):
        cs_aud["KY"][y] = 1; cs_cons["KY"][y] = 1      # 2002 KYTC Bike/Ped Travel Policy (des/int)
    for y in range(2022, 2027):
        cs_aud["KY"][y] = 2; cs_cons["KY"][y] = 2      # KYTC Policy 112974 (Sept 30, 2022)

    # Wisconsin 2015 repeal (2015 Act 55, eff. July 14, 2015 repealed Wis. Stat. § 84.01(35))
    for y in range(2015, 2021):
        cs_aud["WI"][y] = 0; cs_cons["WI"][y] = 0
    for y in range(2021, 2027):
        cs_aud["WI"][y] = 1                            # WisDOT FDM 11-46-1 (2021/2022 & May 2025; SGA score 22/100 = design manual)
        cs_cons["WI"][y] = 1 if y <= 2025 else 0       # SRP 2026 dropped WI to 0/5

    # New Hampshire 2025 adoption (NHDOT Complete Streets Policy, July 7, 2025 under RSA 21-L:2, II(a))
    for y in [2025, 2026]:
        cs_aud["NH"][y] = 2; cs_cons["NH"][y] = 2

    # Additional primary-series rubric/start-year corrections (preserved as B&W in conservative series):
    # MA: SGA lists 1996 Bicycle-Pedestrian Access Law (Ch. 90E, leg)
    for y in range(1998, 2014):
        cs_aud["MA"][y] = 2
    # MD: SGA lists 2000 HB 282 (leg, upd. 2010)
    for y in range(2000, 2018):
        cs_aud["MD"][y] = 2
    # NJ: NJDOT Policy 703 (Dec 3, 2009) is a formal DOT policy directive (2), updated Nov 26, 2024
    for y in range(2009, 2027):
        cs_aud["NJ"][y] = 2
    # SC: SCDOT Commission Resolution adopted Feb 2003 (res -> 2), strengthened Feb 4, 2021 DD 28 (B&W's 2020 matched neither)
    for y in range(2003, 2020):
        cs_aud["SC"][y] = 2

    return cs_aud, cs_cons


# ==============================================================================
# 5. PUBLIC BUILDING STANDARDS (public_building_standards, 0/1, 2000-2024; 2025-2026 = NA)
# ==============================================================================
bw_pbs = load_bw_wide("public_building_standards.csv")

def build_public_buildings():
    pbs_dsire = {s: {} for s in STATES}
    pbs_aud = {s: {} for s in STATES}
    for s in STATES:
        for y in YEARS:
            if y < 2000 or y >= 2025:
                # Pre-2000 not in B&W; 2025-2026 = NA (DSIRE last updated Mar-Jul 2024; ACEEE has zero 2025-2026 reviews)
                pbs_dsire[s][y] = None
                pbs_aud[s][y] = None
            elif y <= 2020:
                val = bw_pbs[s][y]
                if s == "ID" and y == 2020 and val is None:
                    val = 0  # Fix pure blank-cell typo in B&W
                pbs_dsire[s][y] = int(val)
                pbs_aud[s][y] = int(val)
            else:
                # 2021-2024 verified against live DSIRE (updated Mar-Jul 2024) & ACEEE
                val20 = 0 if (s == "ID" and bw_pbs[s][2020] is None) else int(bw_pbs[s][2020])
                pbs_dsire[s][y] = val20
                pbs_aud[s][y] = val20

    # Statutory / EO corrections in audited series (2000-2024):
    # NM: EO 2006-001 (Jan 2006) + 2010 SB 200 (NMSA § 15-3-36)
    for y in range(2006, 2025):
        pbs_aud["NM"][y] = 1
    # VA: EO 48 (Apr 2007), EO 82 (2009), High Performance Buildings Act (Va. Code §§ 2.2-1182 to 1183, 2012/2014/2021)
    for y in range(2007, 2025):
        pbs_aud["VA"][y] = 1
    # VT: Act 92 (2008) & 29 V.S.A. § 168 State Energy Management Program + 2021 State Agency Energy Plan
    for y in range(2008, 2025):
        pbs_aud["VT"][y] = 1
    # AK: SB 220 (2010, Alaska Sustainable Energy Act, AS 44.42.067)
    for y in range(2010, 2025):
        pbs_aud["AK"][y] = 1
    # ID: 2008 HB 422 (Idaho Code Title 39, Ch. 29) in effect 2008-2012, sunsetted/repealed July 1, 2013
    for y in range(2008, 2013):
        pbs_aud["ID"][y] = 1
    for y in range(2013, 2025):
        pbs_aud["ID"][y] = 0
    # AL: Gov. Bentley EO 39 (2012, amended Jan 22, 2016) downgraded public building standards to strictly voluntary
    #     (DSIRE #5857 explicitly states AL has no mandatory green building standards for public buildings)
    for y in range(2016, 2025):
        pbs_aud["AL"][y] = 0

    return pbs_dsire, pbs_aud


# ==============================================================================
# BUILD ALL TABLES & WRITE CSV OUTPUTS
# ==============================================================================
cpi = load_cpi_annual()
ca_car, acc2, acc2_full, acc2_pause = build_clean_cars()
preempt, preempt_wa = build_gas_preemption()
gas_nom, gas_real, gas_raw = build_gas_tax(cpi)
cs_aud, cs_cons = build_complete_streets()
pbs_dsire, pbs_aud = build_public_buildings()

# 1) Write clean panel: bw_audit/data_clean/policies_group_D_1998_2026.csv
panel_path = CLEAN_DIR / "policies_group_D_1998_2026.csv"
panel_fields = [
    "abb", "year",
    "environment_CA_car_emissions_standards_21",
    "acc2_zev_mandate",
    "acc2_full_2035",
    "acc2_state_pause_2526",
    "gas_preemption_audited",
    "gas_preemption_incl_wa_i2066",
    "z_gasoline_tax_nominal",
    "z_gasoline_tax_real_cpi",
    "z_gasoline_tax_bw_raw",
    "cpi_u_annual",
    "w_complete_streets_21",
    "w_complete_streets_21_conservative",
    "public_building_standards_dsire",
    "public_building_standards_audited",
]

def fmt(v):
    if v is None:
        return "NA"
    if isinstance(v, float):
        return f"{v:.5f}".rstrip("0").rstrip(".") if abs(v) > 0 else "0"
    return str(v)

with open(panel_path, "w", newline="") as f:
    w = csv.DictWriter(f, fieldnames=panel_fields, lineterminator="\n")
    w.writeheader()
    for s in STATES:
        for y in YEARS:
            w.writerow({
                "abb": s,
                "year": y,
                "environment_CA_car_emissions_standards_21": fmt(ca_car[s][y]),
                "acc2_zev_mandate": fmt(acc2[s][y]),
                "acc2_full_2035": fmt(acc2_full[s][y]),
                "acc2_state_pause_2526": fmt(acc2_pause[s][y]),
                "gas_preemption_audited": fmt(preempt[s][y]),
                "gas_preemption_incl_wa_i2066": fmt(preempt_wa[s][y]),
                "z_gasoline_tax_nominal": fmt(gas_nom[s][y]),
                "z_gasoline_tax_real_cpi": fmt(gas_real[s][y]),
                "z_gasoline_tax_bw_raw": fmt(gas_raw[s][y]),
                "cpi_u_annual": f"{cpi[y]:.3f}",
                "w_complete_streets_21": fmt(cs_aud[s][y]),
                "w_complete_streets_21_conservative": fmt(cs_cons[s][y]),
                "public_building_standards_dsire": fmt(pbs_dsire[s][y]),
                "public_building_standards_audited": fmt(pbs_aud[s][y]),
            })

# 2) Write validation_group_D.csv
val_rows = [
    {
        "variable": "environment_CA_car_emissions_standards_21",
        "bw_source_url": "https://mde.maryland.gov/programs/Air/MobileSources/Pages/states.aspx; https://en.wikipedia.org/wiki/United_States_vehicle_emission_standards",
        "url_status": "Live (HTTP 200 both; MDE page frozen at 2018/CO)",
        "validation_status": "Verified with historical & 2021 raw-CSV corrections + ACC II companion series",
        "historical_discrepancies_1998_2020": "1998-2001 NA (B&W tracks AB 1493 2002 Pavley GHG rules, not 1990s criteria-pollutant LEV I). FL formally repealed F.A.C. 62-285.400 on 2012-02-16 (never legislatively ratified) -> 0 in 2012 (B&W erroneously had 2012=1, 2013=0). AZ EO 2006-13 dated 2006 (formal rule eff. 2008-07-08; repeal 2012-01-10 verified). B&W raw 2021 CSV erroneously coded NM=1 in 2021 (actual Clean Cars I re-adoption was May 4-5, 2022). All 15 baseline active jurisdictions through 2020 verified.",
        "definitional_notes": "Binary indicator of Section 177 California Clean Cars (AB 1493 GHG/LEV/ZEV) adoption. Companion acc2_zev_mandate tracks Advanced Clean Cars II adoption (13 jurisdictions: 5 in 2022, 8 in 2023; 10 full 100%-by-2035 + 3 partial 82%-by-2032 CO/DE/NM). H.J.Res. 88 (P.L. 119-16, signed June 12, 2025) used the CRA to disapprove EPA's Dec 2024 ACC II waiver; 11 states sued (California v. United States, N.D. Cal. 4:25-cv-04966); 8 ACC II states issued enforcement pauses/discretion in 2025-2026 (DE, MA, MD, NM, NY, OR, VT, WA); VA exited CARB eff. Jan 1, 2025 (AG Op. 24-022); MN formally repealed Clean Cars MN Dec 14, 2026.",
        "last_verified_year_2026": "2026",
        "primary_sources_2026": "CARB Section 177 States Tracker (ww2.arb.ca.gov/our-work/programs/advanced-clean-cars-program/states-have-adopted-californias-vehicle-regulations); Congress.gov H.J.Res. 88 / P.L. 119-16; Sabin Center Climate Case Chart; state administrative registers (MPCA 46 S.R. 66 & Dec 14, 2026 repeal; VA AG Op. 24-022; FL FAR 62-285.400; NM 20.2.91 NMAC; MD EO 01.01.2025.10; VT EO 04-25; MassDEP/NYSDEC/OR DEQ/WA Ecology/NMED notices).",
    },
    {
        "variable": "environment_preemption_naturalgasbans",
        "bw_source_url": "https://www.npr.org/2021/02/22/967439914/as-cities-grapple-with-climate-change-gas-utilities-fight-to-stay-in-business",
        "url_status": "Live (HTTP 403 to automated scraper; article verified via web search)",
        "validation_status": "Verified with major 2021 raw-CSV error fixed (VA) and 1998-2019 NA -> 0 fix",
        "historical_discrepancies_1998_2020": "1998-2019 coded NA in B&W policies_long.csv -> fixed to 0 for all 51 jurisdictions (AZ HB 2686 signed Feb 21, 2020 was first state preemption law in US history). 2020 baseline 4 states (AZ, LA, OK, TN) verified. MAJOR ERROR in B&W raw 2021 CSV: coded VA=1 in 2021 (false — VA had Democratic trifecta in 2021, enacted no preemption law; 2022 HB 1257 had all local preemption stripped before enactment; VA=0 through 2026). Trailing blank row in raw CSV removed.",
        "definitional_notes": "Binary indicator of enacted state statute prohibiting local governments from banning/restricting natural gas or utility energy sources in buildings. 27 active statutory states by end of 2026 (4 in 2020, +16 in 2021=20, +0 in 2022, +5 in 2023=25, +1 in 2024 NE=26, +1 in 2025 ME=27, +0 in 2026). Zero legislative repeals. WA Initiative 2066 passed Nov 5, 2024 (eff. Dec 5, 2024) but was struck down unconstitutional by King County Superior Court (Mar 21, 2025) and permanently affirmed 6-3 by WA Supreme Court (Sept 17, 2026) -> coded 0 in primary void-ab-initio series and 1 in 2024 only in gas_preemption_incl_wa_i2066.",
        "last_verified_year_2026": "2026",
        "primary_sources_2026": "Official state legislature bill portals for all 27 enacting states + VA/PA/WI/MI/SC/WA (azleg.gov, capitol.tn.gov, oklegislature.gov, legis.la.gov, le.utah.gov, arkleg.state.ar.us, ls.state.ms.us, legislature.ky.gov, kslegislature.gov, legis.iowa.gov, wyoleg.gov, wvlegislature.gov, iga.in.gov, legis.ga.gov, capitol.texas.gov, flsenate.gov, legislature.ohio.gov, house.mo.gov, gencourt.state.nh.us, ndlegis.gov, legislature.idaho.gov, sdlegislature.gov, laws.leg.mt.gov, ncleg.gov, nebraskalegislature.gov, legislature.maine.gov, lis.virginia.gov); S&P Global Commodity Insights; NRDC; NCSL.",
    },
    {
        "variable": "z_gasoline_tax",
        "bw_source_url": "None in codebook (lists 'Tax Foundation and American Petroleum Institute' without URL)",
        "url_status": "No URL provided; actual 2003-2020 source identified as FTA (taxadmin.org, HTTP 200)",
        "validation_status": "Superseded by the second-round gas-tax rebuild",
        "historical_discrepancies_1998_2020": "SUPERSEDED: this first-round gas-tax series still had the 2002-2003 break in it. The panel now uses data_clean/gas_tax_consistent_1998_2026.csv, built by scripts/04b_build_gas_tax_consistent.py. First-round notes follow. (1) Source misattribution: 2003-2020 matches Federation of Tax Administrators (FTA) State Motor Fuel Tax Rates Total column (51/51 exact match for 2019 & 2020), NOT Tax Foundation/API total tax. (2) 2002->2003 structural seam break in 23 states where B&W stitched pre-2003 base excise onto 2003+ FTA total (NY +14.6c, PA +13.9c, FL +10.1c, WV +4.85c, NJ +4.0c). (3) 2020 year-skip bug: B&W 2018=FTA Jan 1 2018 (50/51; NY 0.242 vs 0.249), 2019=FTA Jan 1 2019 (51/51), but 2020=FTA Jan 1 2021 (51/51 exact match!), completely skipping Jan 1, 2020! (4) 3 missing 1999 cells (NC, NE, WI) filled from FHWA MF-205 (0.212, 0.241, 0.254). (5) B&W value_real divided by Berry-Fording-Hanson state COLI rather than national CPI-U, causing negative IRT discrimination (-0.066).",
        "definitional_notes": "Nominal state motor gasoline excise tax + fixed per-gallon fees/petroleum taxes ($/gal) as of January 1 of each year, strictly matching FTA's 2003-2022 Total column definition (excluding general retail sales taxes in IL, IN, MI [pre-2026], NY, HI, and local option taxes) to guarantee ZERO definitional seam jump across 2019->2020->2021->2026. Fixes 2020 to true FTA Jan 1, 2020 (mf_2020.pdf) and places FTA Jan 1, 2021 (B&W's original 2020) in 2021. z_gasoline_tax_real_cpi deflates nominal rates into constant 2020 dollars using BLS national annual average CPI-U (FRED CPIAUCSL; 2026 uses Jan-Nov average). Major 2025-2026 statutory hikes captured: MI PA 20 of 2025 (31.0c->52.4c Jan 1, 2026 — note revenue-neutral swap repealing 6% retail sales tax previously excluded by FTA, not a +21.4c net pump-price hike), WA ESSB 5801 (49.4c->55.4c Jul 1, 2025), MS HB 1 (18.4c->21.4c Jul 1, 2025), NJ PPGRT (44.9c->49.1c Jan 1, 2026). CO fixed excise kept at 22c per FTA (SB 21-260 Road Usage Fee +2c..+6c documented in provenance).",
        "last_verified_year_2026": "2026",
        "primary_sources_2026": "FTA archived State Motor Fuel Tax Rates PDFs (Jan 1 2018, 2019, 2020, 2021, 2022 via Wayback Machine taxadmin.org/assets/docs/Research/Rates/mf.pdf); FTA 2023 Motor Fuel Tax Information by State Book (Sept 2023, taxadmin.org); FTA Year 2025 PDF (taxadmin.org); FHWA Table MF-205 (1999 & 2020-2024); Tax Foundation 2024 cross-check; official state DOR notices for 2023-2026 (CA CDTFA, DC OTR, FL DOR TIPs, GA DOR, IL IDOR, IN DOR Notice #43, KY DOR, MD Comptroller, MI Treasury, MN DOR, MO DOR, MS DOR, NC DOR, NE DOR, NJ Treasury, NY Pub 908, OR ODOT, PA DOR, RI Taxation, UT STC, VA DMV, VT DMV, WA DOL, WV Tax); FRED CPIAUCSL.",
    },
    {
        "variable": "w_complete_streets_21",
        "bw_source_url": "None in codebook (lists 'SmartGrowth America' / 'NCSC Atlas' without URL)",
        "url_status": "Live at smartgrowthamerica.org (Excel inventory downloads HTTP 200)",
        "validation_status": "Verified with 5 pre-2020 false zeros, 1 missed repeal (WI), and 2021-2026 updates fixed",
        "historical_discrepancies_1998_2020": "5 pre-2020 false zeros in B&W (all present in SGA's own 2018 & 2021 Excel inventories): HI (2009 Act 54 = 2), DE (2009 EO 6 = 2), DC (2010 DDOT Order 06-2010 = 2; SGA tagged Level=city), GA (2012 STB Resolution = 2), KY (2002 KYTC Policy = 1, upgraded Sept 30, 2022 to Policy 112974 = 2). 1 major missed repeal: WI repealed Wis. Stat. § 84.01(35) via 2015 Act 55 (eff. July 14, 2015) and was deleted from SGA 2018 & 2021, yet B&W kept WI=2 through 2020! Other start-year/rubric mismatches: SC coded 2 in 2020 only (actual: Feb 2003 STB Resolution / Feb 4, 2021 DD 28); MA started 2014 (SGA lists 1996 Ch. 90E); MD started 2012 (SGA lists 2000 HB 282); NJ coded 1 despite binding 2009 NJDOT Policy 703 (2).",
        "definitional_notes": "Ordinal scale per B&W codebook: 0 = none, 1 = plan/design guide/manual or non-binding memorial, 2 = binding statute/executive order/resolution/formal agency policy directive. Primary audited series applies rubric consistently; w_complete_streets_21_conservative preserves ambiguous B&W baseline 1s/start dates while fixing clear errors (5 false zeros, WI 2015 repeal, KY 2022 upgrade, NH 2025 adoption). Only 1 new state adopted a statewide Complete Streets policy in 2021-2026: NH (NHDOT Complete Streets Policy, July 7, 2025 -> 2). WI added WisDOT FDM 11-46-1 (2021/2022 & May 2025, SGA score 22/100 -> 1 design manual; SRP 2026 dropped WI to 0/5). 13 jurisdictions confirmed persistent 0 through 2026: AK, AL, AR, AZ, ID, KS, MT, ND, NE, OH, OK, SD, WY.",
        "last_verified_year_2026": "2026",
        "primary_sources_2026": "Smart Growth America / NCSC Official Policy Inventories (web-excel-20181212.xlsx, web-excel-20210618.xlsx, Web-Excel-CS-Policies-1.xlsx [Oct 2024]); SGA Best Complete Streets Policies 2023 & 2025 (June 2025); Safe Routes Partnership Making Strides 2024 (Appendix A) & 2026 State Report Cards (all 51 jurisdictions, July-Sept 2026, saferoutespartnership.org); WisDOT FDM 11-46-1; NHDOT Complete Streets Policy (July 7, 2025); KYTC Policy 112974 (Sept 30, 2022).",
    },
    {
        "variable": "public_building_standards",
        "bw_source_url": "None in codebook (lists 'CSPP' without URL)",
        "url_status": "Actual source is live DSIRE (programs.dsireusa.org, HTTP 200; stale post-July 2024)",
        "validation_status": "Source misattribution & 2013 freeze proven; 2025-2026 coded NA due to tracker gap",
        "historical_discrepancies_1998_2020": "Source misattribution: NO CSPP variable matches B&W (CSPP bldstds_yearadopted has only 36 adopters through 2008; greenbuildingstandards is annual event counts 2004-2010). Instead, live DSIRE ('Energy Standards for Public Buildings', Implementing Sector=State) matches B&W 51-for-51 identically (exact same 43 1s and 8 0/NA states: AK, ID, NE, NM, ND, VT, VA, WY). B&W carried forward 2013 values (MS HB 1266 = last DSIRE adopter) through 2020 and left ID 2020 blank (pure data-entry typo for 0; ID 2008 HB 422 sunsetted July 1, 2013). Major DSIRE false negatives: NM (2006 EO 2006-001 / 2010 SB 200), VA (2007 EO 48 / 2009 EO 82 / 2012-2021 High Performance Buildings Act), VT (2008 Act 92 / 29 V.S.A. § 168), AK (2010 SB 220), and ID (1 in 2008-2012 -> 0 in 2013+). AL downgraded to strictly voluntary via Gov. Bentley EO 39 (amended Jan 22, 2016; DSIRE #5857 explicitly confirms no mandatory standards).",
        "definitional_notes": "Two clean series provided: public_building_standards_dsire (DSIRE-consistent 2000-2024 fixing ID 2020 blank cell to 0) and public_building_standards_audited (statutorily verified 2000-2024 adding NM, VA, VT, AK, ID 2008-2012 sunset, and AL 2016 voluntary downgrade; NE baseline code-only kept 0). Pre-2000 = NA per B&W scope. Anti-LEED laws (NC 2013, GA 2012/2015, MS 2013, OH 2013, FL, WI 2012, ME 2011 EO) did NOT repeal underlying energy standards (only AL EO 39 eliminated mandatory standards). HONEST FRESHNESS LIMIT: All 49 live DSIRE state entries were last updated March 12 - July 8, 2024 (zero updates late 2024-2026) and ACEEE database has zero 2025-2026 reviews -> 2025-2026 MUST be coded NA.",
        "last_verified_year_2026": "2024 (2025-2026 = NA; no 50-state tracker updated post-July 2024)",
        "primary_sources_2026": "DSIRE live State-implemented 'Energy Standards for Public Buildings' (programs.dsireusa.org, 49 programs across 43 states, last updated Mar-Jul 2024); ACEEE State & Local Policy Database (database.aceee.org/state/public-building-requirements, all 51 profiles, latest review Nov 2024); IPPSR CSPP v2.6 (codebook.rda & correlates.rda); primary state statutes/EOs (NM EO 2006-001 & NMSA § 15-3-36; VA Va. Code §§ 2.2-1182-1183; AK SB 220 / AS 44.42.067; VT 29 V.S.A. § 168; ID HB 422 / Title 39 Ch. 29 [repealed 2013]; AL EO 39).",
    },
]

val_path = LOGS_DIR / "validation_group_D.csv"
val_fields = [
    "variable", "bw_source_url", "url_status", "validation_status",
    "historical_discrepancies_1998_2020", "definitional_notes",
    "last_verified_year_2026", "primary_sources_2026"
]
with open(val_path, "w", newline="") as f:
    w = csv.DictWriter(f, fieldnames=val_fields, lineterminator="\n")
    w.writeheader()
    w.writerows(val_rows)

# 3) Write extension_group_D_provenance.csv
prov_rows = []
def add_prov(var, abb, ctype, yr_en, yr_eff, old20, newv, v21_26, bill, url, notes):
    prov_rows.append({
        "variable": var,
        "abb": abb,
        "change_type": ctype,
        "year_enacted": yr_en,
        "year_effective": yr_eff,
        "old_val_bw_2020": fmt(old20),
        "new_val": fmt(newv),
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

# --- Policy 1: Clean Cars + ACC II ---
add_prov("environment_CA_car_emissions_standards_21", "FL", "historical_correction", 2012, 2012, 0, 0,
         [0,0,0,0,0,0], "F.A.C. Rule 62-285.400 repeal (Feb 16, 2012)", "https://www.flrules.org",
         "B&W erroneously coded FL=1 in 2012 and 0 in 2013; FDEP formally repealed Rule 62-285.400 on Feb 16, 2012 (rule had never been legislatively ratified).")
add_prov("environment_CA_car_emissions_standards_21", "MN", "adoption_then_repeal", 2021, 2021, 0, 0,
         [1,1,1,1,1,0], "Minn. R. 7023.0150-0300 (46 S.R. 66, Jul 26, 2021); repealed Dec 14, 2026", "https://www.pca.state.mn.us/air-water-land-climate/clean-cars-minnesota",
         "Adopted ACC I (MY 2025 only) July 26, 2021; never adopted ACC II. Settlement in Clean Fuels Dev. Coalition v. Kessler (June 30, 2026); final repeal Notice of Adopted Rules published Dec 14, 2026.")
add_prov("environment_CA_car_emissions_standards_21", "NV", "new_adoption", 2021, 2021, 0, 1,
         [1,1,1,1,1,1], "Clean Cars Nevada (NAC Ch. 445B, Oct 22, 2021)", "https://ndep.nv.gov/air/clean-cars-nevada",
         "Legislative Commission approved ACC I (LEV III + ZEV for MY 2025) Oct 22, 2021. Never adopted ACC II; EO 2026-003 (Aug 2026) ordered review, but NAC 445B remained unrepealed through Dec 2026.")
add_prov("environment_CA_car_emissions_standards_21", "VA", "adoption_then_exit", 2021, 2021, 0, 0,
         [1,1,1,1,0,0], "HB 1965 (Ch. 263, Mar 30, 2021; Va. Code § 10.1-1307.04); AG Op. 24-022 (Jun 5, 2024)", "https://lis.virginia.gov/cgi-bin/legp604.exe?211+sum+HB1965",
         "Adopted dynamic CARB linkage eff. July 1, 2021. AG Miyares Op. 24-022 & Gov. Youngkin exited CARB eff. Jan 1, 2025 (declining ACC II). Statutory repeal bills failed in Senate, but Gov. Spanberger did not reinstate enforcement in 2026.")
add_prov("environment_CA_car_emissions_standards_21", "NM", "raw_2021_error_and_readoption", 2022, 2022, 0, 1,
         [0,1,1,1,1,1], "20.2.91 NMAC (EIB/AQCB adopted May 4-5, 2022, eff. July 1, 2022)", "https://www.env.nm.gov/transportation/clean-cars-new-mexico/",
         "B&W raw 2021 CSV erroneously coded NM=1 in 2021; actual re-adoption of Clean Cars I occurred May 4-5, 2022 (after original 2007 rule was repealed Dec 19, 2013).")

acc2_meta = [
    ("CA", 2022, 2022, "CARB 13 CCR § 1962.4 (adopted Aug 25, 2022; eff. Nov 30, 2022)", "https://ww2.arb.ca.gov/our-work/programs/advanced-clean-cars-program/advanced-clean-cars-ii", "100% ZEV by MY 2035 (starts MY 2026). Gov. Newsom EO N-27-25 (June 12, 2025) reaffirmed goal & launched ACC III; lead plaintiff in CA v. US (4:25-cv-04966) & CA v. EPA (1:26-cv-02185-BAH, prelim. inj. Sept 2, 2026)."),
    ("NY", 2022, 2022, "NYSDEC 6 NYCRR Part 218 (emergency Dec 29, 2022; permanent Sept 4, 2023)", "https://dec.ny.gov/environmental-protection/air-quality/controlling-motor-vehicle-pollution/advanced-clean-cars-ii", "100% ZEV by MY 2035 (MY 2026). NYSDEC enforcement discretion letters (Feb 14 & May 23, 2025) paused MY 2026-2027 penalties; plaintiff in CA v. US."),
    ("OR", 2022, 2022, "EQC/DEQ OAR 340-257 (adopted Dec 19, 2022)", "https://www.oregon.gov/deq/rulemaking/Pages/clean-cars-ii-2022.aspx", "100% ZEV by MY 2035 (MY 2026). DEQ enforcement discretion for MY 2026 extended Aug 3, 2026 through MY 2027; plaintiff in CA v. US."),
    ("VT", 2022, 2022, "ANR VT LEV/ZEV Rule (adopted Dec 1, 2022; eff. Dec 16, 2022)", "https://dec.vermont.gov/air-quality/mobile-sources/lev-zev", "100% ZEV by MY 2035 (MY 2026). Gov. Scott EO 04-25 (May 13, 2025) paused MY 2026 enforcement through Dec 31, 2026; VT AG joined CA v. US."),
    ("WA", 2022, 2022, "WA Ecology Ch. 173-423 WAC (adopted Dec 19, 2022)", "https://ecology.wa.gov/air-climate/reducing-greenhouse-gas-emissions/clean-vehicles", "100% ZEV by MY 2035 (MY 2026). Ecology enforcement discretion paused MY 2026 compliance through Dec 31, 2026; plaintiff in CA v. US."),
    ("MA", 2023, 2023, "MassDEP 310 CMR 7.40 (adopted/filed Mar 30, 2023)", "https://www.mass.gov/guides/low-emission-vehicle-lev-program", "100% ZEV by MY 2035 (MY 2026). MassDEP May 23, 2025 enforcement discretion paused MY 2026-2027 penalties; plaintiff in CA v. US."),
    ("MD", 2023, 2023, "MDE COMAR 26.11.34 (adopted Aug 22, 2023; eff. Sept 18, 2023)", "https://mde.maryland.gov/programs/air/MobileSources/Pages/Clean-Cars-II.aspx", "100% ZEV by MY 2035 (MY 2027). Gov. Moore EO 01.01.2025.10 (Apr 4, 2025) waived MY 2027-2028 penalties."),
    ("CO", 2023, 2023, "AQCC Reg. 20 / 5 CCR 1001-24 (adopted Oct 20, 2023)", "https://cdphe.colorado.gov/motor-vehicle-emissions", "Partial ACC II: 82% ZEV by MY 2032 (starts MY 2027; 2035 review by July 2029). Plaintiff in CA v. US; subject to P.L. 119-16 CRA preemption."),
    ("NM", 2023, 2023, "EIB/AQCB 20.2.91 NMAC (adopted Nov 16, 2023; eff. Dec 31, 2023)", "https://www.env.nm.gov/transportation/clean-cars-new-mexico/", "Partial ACC II: 82% ZEV by MY 2032 (MY 2027). NMED issued MY 2027 enforcement discretion notice Dec 2, 2026; plaintiff in CA v. US."),
    ("DE", 2023, 2023, "DNREC Sec. Order 2023-A-0032 / 7 DE Admin. Code 1140 (Nov 29, 2023)", "https://dnrec.delaware.gov/air/permitting/zero-emission-vehicles/", "Partial ACC II: 82% ZEV by MY 2032 (MY 2027). Gov. Meyer confirmed post-June 2025 CRA that MY 2027 mandate will not take effect; DE AG joined CA v. US."),
    ("NJ", 2023, 2023, "NJDEP N.J.A.C. 7:27-29A (eff. Dec 18, 2023)", "https://dep.nj.gov/drivegreen/acc2/", "100% ZEV by MY 2035 (MY 2027). Plaintiff in CA v. US; rule conditioned on EPA waiver (subject to P.L. 119-16 CRA preemption)."),
    ("RI", 2023, 2023, "RIDEM 250-RICR-120-05-37 (eff. Dec 21, 2023)", "https://dem.ri.gov/environmental-protection-bureau/air-resources/mobile-sources", "100% ZEV by MY 2035 (MY 2027). Plaintiff in CA v. US; subject to P.L. 119-16 CRA preemption."),
    ("DC", 2023, 2023, "DOEE 20 DCMR Ch. 9 (Final Rule published Dec 29, 2023)", "https://doee.dc.gov/service/clean-cars", "100% ZEV by MY 2035 (MY 2026). Unrepealed on books; MY 2026 enforcement clouded/blocked by P.L. 119-16 CRA waiver disapproval."),
]
for abb, yen, yef, bill, url, note in acc2_meta:
    add_prov("acc2_zev_mandate", abb, "new_adoption", yen, yef, 0, 1,
             [acc2[abb][y] for y in range(2021, 2027)], bill, url, note)

# --- Policy 2: Natural Gas Ban Preemption ---
for abb, (yr, dt_sign, dt_eff, bill, url, note) in GAS_PREEMPT_STATUTORY.items():
    ctype = "baseline_2020_verified" if yr == 2020 else "new_adoption"
    old20 = 1 if yr == 2020 else 0
    add_prov("environment_preemption_naturalgasbans", abb, ctype, yr, yr, old20, 1,
             [preempt[abb][y] for y in range(2021, 2027)], bill, url,
             f"Signed {dt_sign}; effective {dt_eff}. {note}")

add_prov("environment_preemption_naturalgasbans", "VA", "raw_2021_error_fixed", "", "", 0, 0,
         [0,0,0,0,0,0], "No law enacted (2022 HB 1257 Ch. 17 stripped of preemption)", "https://lis.virginia.gov/cgi-bin/legp604.exe?222+sum+HB1257",
         "MAJOR B&W RAW-CSV ERROR: B&W raw CSV coded VA=1 in 2021 under Democratic trifecta. Enacted 2022 HB 1257 only sets notice/sale rules for municipal gas utilities; later bills failed 2023-2026.")
add_prov("environment_preemption_naturalgasbans", "WA", "ballot_initiative_invalidated", 2024, 2024, 0, 0,
         [0,0,0,0,0,0], "Initiative 2066 (passed Nov 5, 2024; struck down Mar 21, 2025 & Sept 17, 2026)", "https://www.sos.wa.gov/elections",
         "Voter-approved I-2066 took effect Dec 5, 2024; struck down unconstitutional (single-subject rule) by King County Superior Court Mar 21, 2025; affirmed 6-3 by WA Supreme Court Sept 17, 2026. Primary=0 all years; gas_preemption_incl_wa_i2066=1 in 2024 only.")

# --- Policy 3: Gasoline Tax ---
for abb in ["NC", "NE", "WI"]:
    add_prov("z_gasoline_tax", abb, "historical_1999_na_filled", 1999, 1999, bw_gas[abb][2020], GAS_1999_FILL[abb],
             [gas_nom[abb][y] for y in range(2021, 2027)], "FHWA Highway Statistics Table MF-205 (1999)", "https://www.fhwa.dot.gov/policyinformation/statistics.cfm",
             f"Filled B&W missing 1999 cell: {abb} 1999 = ${GAS_1999_FILL[abb]:.3f}/gal (verified against state DOR historical tables).")

add_prov("z_gasoline_tax", "NY", "historical_2018_correction", 2018, 2018, bw_gas["NY"][2020], 0.249,
         [gas_nom["NY"][y] for y in range(2021, 2027)], "FTA State Motor Fuel Tax Rates (Jan 1, 2018)", "https://www.taxadmin.org/tax-rates/",
         "B&W carried over 2017 value 0.242 into 2018; FTA mf_2018.pdf exact value = 0.249 (8.0c excise + 16.9c PBT).")

# Document all states whose rate changed from 2020->2026 or where B&W 2020 != true Jan 1, 2020
gas_notes = {
    "AL": ("Rebuild Alabama Act (Act 2019-2)", "https://www.revenue.alabama.gov", "24c(Jan20)->26c(Jan21)->28c(Jan22-23)->29c(Jan24-25)->30c(Jan26; eff Jul 1, 2025)."),
    "AR": ("Act 416 of 2019 (wholesale indexing + 0.3c env fee)", "https://www.dfa.arkansas.gov", "24.8c(20-22)->24.9c(23)->25.0c(24-26)."),
    "CA": ("SB 1 (2017) CPI indexing + CDTFA prepaid sales tax", "https://www.cdtfa.ca.gov/taxes-and-fees/sales-tax-rates-for-fuels.htm", "FTA formula (excise + prepaid sales tax): 53.3->55.5->56.6->62.9->65.9->67.6->68.7c. Pure excise alone: 47.3->50.5->51.1->53.9->57.9->59.6->61.2c (63.4c Jul 1, 2026)."),
    "CO": ("C.R.S. § 39-27-102 fixed excise (SB 21-260 RUF fee noted)", "https://tax.colorado.gov", "Fixed excise stays 22.0c per FTA; SB 21-260 Road Usage Fee added +2c Apr 2023, +3c Jul 2023, +4c Jul 2024, +5c Jul 2025, +6c Jul 2026."),
    "DC": ("D.C. Code § 47-2301(a-1) Local Transportation Surcharge", "https://otr.cfo.dc.gov", "23.5c(Jan20)->28.8c(Jan21)->33.8c(Jan22)->34.2c(Jan23, FTA 2023 Book p.131)->34.9c(Jan24)->35.3c(Jan25)->35.7c(Jan26)."),
    "FL": ("Fla. Stat. § 206.41 annual CPI indexing (DOR TIPs)", "https://floridarevenue.com", "FTA formula (state + SCETS + 6.0c local + 0.125c insp): 34.396->32.625->33.425->34.925->36.525->37.325->38.025c."),
    "GA": ("O.C.G.A. § 48-9-3 annual CPI & CAFE indexing", "https://dor.georgia.gov", "Statutory Jan 1 excise: 27.9->28.7->29.1->31.2->32.3->33.1->33.3c (excludes temporary executive suspensions)."),
    "IA": ("Iowa Code § 452A.3 ethanol distribution formula", "https://tax.iowa.gov", "30.5c(Jan20)->30.0c(Jan21-26)."),
    "IL": ("Rebuild Illinois (PA 101-0032) CPI indexing + 1.1c fees", "https://tax.illinois.gov", "39.1->39.8->40.3->40.3->46.5->48.1->49.4c (excl. 6.25% sales tax; July 1, 2026 CPI hike suspended at 48.3c+1.1c)."),
    "IN": ("HEA 1002 (2017) annual indexing (IN DOR Notice #43)", "https://www.in.gov/dor/", "Excise: 30->31->32->33->34->35->36c (excl. 7% monthly use tax)."),
    "KY": ("KRS 138.228 AWP formula + 1.4c env assurance fee", "https://revenue.ky.gov", "26.0c(20-23)->30.1c(Jan24, eff Jul 1, 2023)->27.8c(Jan25)->26.4c(Jan26)."),
    "MD": ("Transportation Infrastructure Investment Act CPI+SUTE", "https://www.marylandtaxes.gov", "Combined applicable rate (eff Jul 1 prior yr): 36.7->36.3->36.1->42.7->47.0->46.1->46.0c (46.6c Jul 1, 2026)."),
    "MI": ("PA 176 of 2015 CPI indexing; PA 20 of 2025 fuel tax overhaul", "https://www.michigan.gov/treasury", "26.3(20-21)->27.2(22)->28.6(23)->30.0(24)->31.0(25)->52.4c(Jan 1, 2026). CAVEAT: PA 20 of 2025 was a roughly revenue-neutral sales-to-excise tax swap (repealed 6% retail sales tax excluded by FTA & replaced with 52.4c excise), NOT a +21.4c net pump-price hike."),
    "MN": ("2023 Transportation Bill MHCCI indexing + 0.1c insp fee", "https://www.revenue.state.mn.us", "28.6c(20-24)->31.9c(Jan25)->32.7c(Jan26)."),
    "MO": ("SB 262 (2021) +2.5c/yr phase-in + ag insp & UST fees", "https://dor.mo.gov", "17.42(20-21)->19.92(Jan22)->22.47(Jan23)->24.97(Jan24)->27.47(Jan25)->29.97c(Jan26; final step eff Jul 1, 2025)."),
    "MS": ("HB 1 (2025) 3-yr phase-in + 0.4c env fee", "https://www.dor.ms.gov", "18.4c(20-25)->21.4c(Jan26; +3c Jul 1, 2025; rises to 24.4c Jul 1, 2026)."),
    "MT": ("HB 473 (2017) phased increase", "https://mtrevenue.gov", "32.0(20-21)->32.5(Jan22)->33.0c(Jan23-26; eff Jul 1, 2022)."),
    "NC": ("G.S. § 105-449.80 annual pop+CPI formula + 0.25c insp", "https://www.ncdor.gov", "36.35(20-21)->38.75(22)->40.75(23)->40.65(24)->40.55(25)->41.25c(26)."),
    "NE": ("Neb. Rev. Stat. § 66-489 semiannual + 0.9c petr fee", "https://revenue.nebraska.gov", "30.2->29.6->25.7->29.9->30.0->31.3->32.7c."),
    "NJ": ("P.L. 2016 c.57 & 2024 TTF renewal (10.5c + PPGRT)", "https://www.nj.gov/treasury/taxation/petroleumtaxrates.shtml", "41.4(Jan20)->50.7(Jan21)->42.4(Jan22)->41.4(Jan23)->42.3(Jan24)->44.9(Jan25)->49.1c(Jan26)."),
    "NV": ("NRS 365 & 445C (23.0c + 0.805c fees)", "https://dmv.nv.gov", "23.805c statutory (24.805 in Jan 2021 reflects FTA mf_2021.pdf)."),
    "NY": ("N.Y. Tax Law Art. 13-A Pub 908 (8.05c + annual PBT)", "https://www.tax.ny.gov/bus/mft/pbt_rate.htm", "25.45->24.65->25.35->26.15->25.35->24.55->23.85c (excludes sales tax)."),
    "OR": ("HB 2017 Keep Oregon Moving (+2c biennial steps)", "https://www.oregon.gov/odot/FTG", "36.0(20-21)->38.0(22-23)->40.0c(24-26; eff Jan 1, 2024)."),
    "PA": ("Act 89 of 2013 Oil Company Franchise Tax", "https://www.revenue.pa.gov", "57.6(20-22)->61.1(Jan23)->57.6c(Jan24-26)."),
    "RI": ("R.I. Gen. Laws § 31-36-7 biennial CPI + 1.0c LUST", "https://tax.ri.gov", "35.0(20-23)->38.0(24-25; eff Jul 1, 2023)->41.0c(26; eff Jul 1, 2025)."),
    "SC": ("Act 40 of 2017 (+2c/yr through Jul 2022) + 0.75c fees", "https://dor.sc.gov", "22.75(Jan20)->24.75(Jan21)->26.75(Jan22)->28.75c(Jan23-26)."),
    "UT": ("Utah Code § 59-13-201 rack-price indexing", "https://tax.utah.gov", "31.1->31.4->31.9->36.4->36.5->38.5->37.9c (HB 575 cut to 31.9c eff Jul 1, 2026)."),
    "VA": ("HB 1414 (2020) stepped + CPI base excise", "https://www.dmv.virginia.gov/businesses/fuels-tax/rates", "16.2(Jan20)->21.2(Jan21)->26.2(Jan22)->28.0(Jan23)->29.8(Jan24)->30.8(Jan25)->31.7c(Jan26; 32.6c Jul 1, 2026)."),
    "VT": ("23 V.S.A. § 3106 (13.1c fixed + Q1 MFTA + MFTIA)", "https://dmv.vermont.gov/tax-title/fuel-tax-rates", "30.81->30.46->32.14->33.00->32.61->31.68->31.51c."),
    "WA": ("ESSB 5801 (2025) +6c gas tax hike + CPI indexing", "https://dol.wa.gov", "49.4c(20-25)->55.4c(Jan26; eff Jul 1, 2025; rises to 56.5c Jul 1, 2026)."),
}
for abb, (bill, url, note) in sorted(gas_notes.items()):
    add_prov("z_gasoline_tax", abb, "rate_series_extended_and_2020_aligned", 2020, 2020, bw_gas[abb][2020], gas_nom[abb][2026],
             [gas_nom[abb][y] for y in range(2021, 2027)], bill, url,
             f"2020 aligned to true FTA Jan 1, 2020 (${gas_nom[abb][2020]:.5g}; B&W 2020 was Jan 1, 2021). {note}")

# --- Policy 4: Complete Streets ---
cs_prov = [
    ("HI", "historical_false_zero_fixed", 2009, 2009, 0, 2, "Act 54 / SB 718 (HRS § 264-20.5, signed May 12, 2009)", "https://smartgrowthamerica.org/program/national-complete-streets-coalition/", "B&W FALSE ZERO: Binding statutory Complete Streets law present in SGA 2018, 2021, 2024 inventories & SRP 2026 (4/5)."),
    ("DE", "historical_false_zero_fixed", 2009, 2009, 0, 2, "Gov. Markell Executive Order No. 6 (Apr 24, 2009) & DelDOT Policy", "https://smartgrowthamerica.org/program/national-complete-streets-coalition/", "B&W FALSE ZERO: Present in SGA 2018, 2021, 2024 inventories & SRP 2026 (3/5)."),
    ("DC", "historical_false_zero_fixed", 2010, 2010, 0, 2, "DDOT Departmental Order 06-2010 (Oct 15, 2010); D.C. Law 23-158 (2020)", "https://ddot.dc.gov", "B&W FALSE ZERO: SGA tagged DC as Level=city causing B&W state-filter omission; SRP 2026 (3/5)."),
    ("GA", "historical_false_zero_fixed", 2012, 2012, 0, 2, "State Transportation Board Resolution & GDOT Design Policy (Sept 20, 2012)", "https://www.dot.ga.gov", "B&W FALSE ZERO: Present in SGA 2018, 2021, 2024 inventories & SRP 2026 (3/5)."),
    ("KY", "historical_false_zero_and_2022_upgrade", 2002, 2022, 0, 2, "2002 KYTC Bike/Ped Policy (->1); KYTC Policy 112974 (Sept 30, 2022 ->2)", "https://transportation.ky.gov/BikeWalk/Pages/Complete-Streets.aspx", "B&W FALSE ZERO for 2002 policy (1 in 2002-2021), upgraded to binding Complete Streets Policy 112974 on Sept 30, 2022 (2 in 2022-2026)."),
    ("WI", "missed_2015_repeal_and_manual_update", 2015, 2015, 2, 1, "2015 Act 55 (eff. Jul 14, 2015) repealed Wis. Stat. § 84.01(35); WisDOT FDM 11-46-1 (2021/2022 & May 2025)", "https://wisconsindot.gov/rdwy/fdm/fd-11-46.pdf", "MAJOR B&W MISSED REPEAL: Repealed 2015 -> 0 in 2015-2020 (deleted from SGA 2018 & 2021). WisDOT FDM 11-46-1 scored 22/100 in SGA 2023/2024 (1 design manual), while SRP 2026 dropped WI to 0/5."),
    ("NH", "new_adoption", 2025, 2025, 0, 2, "NHDOT Complete Streets Policy (enacted July 7, 2025 under RSA 21-L:2, II(a))", "https://saferoutespartnership.org/2026-state-report-cards/", "ONLY new state Complete Streets adoption in 2021-2026 (SRP 2024 0/5 -> SRP 2026 3/5)."),
    ("MA", "historical_start_year_correction", 1996, 1996, 2, 2, "1996 Bicycle-Pedestrian Access Law (MGL Ch. 90E); 2014 Ch. 79 (MGL Ch. 90I)", "https://smartgrowthamerica.org/program/national-complete-streets-coalition/", "B&W started MA=2 in 2014; SGA records binding 1996 Ch. 90E statute (audited=2 from 1998; conservative preserves 2014)."),
    ("MD", "historical_start_year_correction", 2000, 2000, 2, 2, "2000 HB 282; 2018 HB 744; June 2024 agency-wide MDOT CS Policy (SGA 44/100)", "https://smartgrowthamerica.org/program/national-complete-streets-coalition/", "B&W started MD=1 in 2012, 2 in 2018; SGA records 2000 HB 282 statute (audited=2 from 2000; strengthened June 2024)."),
    ("NJ", "historical_rubric_correction_and_2024_update", 2009, 2009, 1, 2, "NJDOT Policy No. 703 (Dec 3, 2009; updated Nov 26, 2024, SGA 45/100)", "https://www.nj.gov/transportation/eng/completestreets/", "B&W underscored binding NJDOT Policy 703 as 1 while coding equivalent DOT policies as 2; updated Nov 26, 2024."),
    ("SC", "historical_start_year_correction", 2003, 2003, 2, 2, "SCDOT Commission Resolution (Feb 2003); SCDOT Departmental Directive 28 (Feb 4, 2021)", "https://www.scdot.org", "B&W started SC=2 in 2020 matching neither Feb 2003 Resolution nor Feb 4, 2021 DD 28 (audited=2 from 2003)."),
    ("CA", "strengthening_existing_level_2", 2021, 2024, 2, 2, "Caltrans DP-37 (Dec 2021, SGA 61/100); SB 960 (Sept 2024, SGA 35/100)", "https://smartgrowthamerica.org/best-complete-streets-policies-2025/", "Already 2 since 2001; substantially strengthened by DP-37 (2021) and statutory SB 960 (2024)."),
    ("WA", "strengthening_existing_level_2", 2022, 2022, 2, 2, "Move Ahead Washington (ESSB 5974 / RCW 47.04.035; WSDOT Memo #22-03, SGA 49/100)", "https://wsdot.wa.gov", "Already 2 since 2011; major binding multimodal mandate on state projects >=$500k enacted 2022."),
]
for abb, ctype, yen, yef, old20, newv, bill, url, note in cs_prov:
    add_prov("w_complete_streets_21", abb, ctype, yen, yef, old20, newv,
             [cs_aud[abb][y] for y in range(2021, 2027)], bill, url, note)

# --- Policy 5: Public Building Standards ---
pbs_prov = [
    ("ID", "typo_fix_and_2013_sunset", 2008, 2013, None, 0, "2008 HB 422 (Idaho Code Title 39, Ch. 29; sunsetted/repealed July 1, 2013)", "https://legislature.idaho.gov", "B&W 2020 blank cell (NA) fixed to 0 in both series. Audited series restores 1 for 2008-2012 prior to July 1, 2013 statutory sunset. 2025-2026=NA."),
    ("NM", "dsire_false_negative_fixed", 2006, 2006, 0, 1, "EO 2006-001 (Jan 2006); 2010 SB 200 (NMSA § 15-3-36); EO 2019-003", "https://database.aceee.org/state/public-building-requirements", "Omitted by live DSIRE (hence 0 in B&W); statutory & executive LEED Silver / Energy Star >=75 mandates verified. Audited=1 (2006-2024), DSIRE=0, 2025-2026=NA."),
    ("VA", "dsire_false_negative_fixed", 2007, 2007, 0, 1, "EO 48 (2007); EO 82 (2009); High Performance Buildings Act (Va. Code §§ 2.2-1182-1183, 2012/2014/2021); SB 963 (2020)", "https://law.lis.virginia.gov/vacode/title2.2/chapter11/section2.2-1182/", "Omitted by live DSIRE state filter (local Fairfax only); statutory LEED Silver/Green Globes & benchmarking mandates verified. Audited=1 (2007-2024), DSIRE=0, 2025-2026=NA."),
    ("VT", "dsire_false_negative_fixed", 2008, 2008, 0, 1, "Act 92 (2008); 29 V.S.A. § 168 State Energy Management Program; 2021 State Agency Energy Plan", "https://legislature.vermont.gov/statutes/section/29/005/00168", "Omitted by live DSIRE (no standalone LEED-certification label); mandatory LCCA & 40%/50% state agency reduction targets verified. Audited=1 (2008-2024), DSIRE=0, 2025-2026=NA."),
    ("AK", "dsire_false_negative_fixed", 2010, 2010, 0, 1, "SB 220 (2010 Alaska Sustainable Energy Act, AS 44.42.067)", "https://database.aceee.org/state/public-building-requirements", "Omitted by live DSIRE; mandates 7-yr public building energy audits, 15% retrofits, and ASHRAE 90.1 compliance on DOT&PF public facilities >=10,000 sq ft. Audited=1 (2010-2024), DSIRE=0, 2025-2026=NA."),
    ("AL", "downgrade_to_voluntary", 2016, 2016, 1, 0, "Gov. Bentley EO 39 (2012; amended Jan 22, 2016); DSIRE #5857", "https://programs.dsireusa.org/system/program/detail/5857", "Replaced 2006 EO 25 mandatory standards with strictly voluntary program; DSIRE #5857 explicitly states AL has no mandatory green building standards. Audited=0 (2016-2024), DSIRE=1, 2025-2026=NA."),
    ("ALL", "tracker_freshness_gap_2025_2026", 2025, 2025, None, None, "DSIRE last updated Mar-Jul 2024; ACEEE latest review Nov 2024", "https://programs.dsireusa.org/system/program", "All 49 live DSIRE state entries last updated Mar 12 - Jul 8, 2024; ACEEE has zero 2025-2026 reviews across all 51 jurisdictions. Coded NA for 2025-2026 rather than fabricating carry-forward."),
]
for abb, ctype, yen, yef, old20, newv, bill, url, note in pbs_prov:
    v21_26 = [None]*6 if abb == "ALL" else [pbs_aud[abb][y] for y in range(2021, 2027)]
    add_prov("public_building_standards", abb, ctype, yen, yef, old20, newv, v21_26, bill, url, note)

prov_path = LOGS_DIR / "extension_group_D_provenance.csv"
prov_fields = [
    "variable", "abb", "change_type", "year_enacted", "year_effective",
    "old_val_bw_2020", "new_val", "val_2021", "val_2022", "val_2023",
    "val_2024", "val_2025", "val_2026", "bill_or_order", "source_url", "notes"
]
with open(prov_path, "w", newline="") as f:
    w = csv.DictWriter(f, fieldnames=prov_fields, lineterminator="\n")
    w.writeheader()
    w.writerows(prov_rows)

# ==============================================================================
# AUTOMATED QA & SEAM VERIFICATION
# ==============================================================================
print("=== GROUP D BUILD COMPLETE ===")
print(f"Panel rows: {len(STATES)*len(YEARS)} ({len(STATES)} jurisdictions x {len(YEARS)} years)")
print(f"Validation rows: {len(val_rows)}")
print(f"Provenance rows: {len(prov_rows)}")

print("\n=== YEARLY COUNTS CHECK ===")
for y in [1998, 2002, 2012, 2015, 2020, 2021, 2022, 2023, 2024, 2025, 2026]:
    n_car = sum(1 for s in STATES if ca_car[s][y] == 1)
    n_acc2 = sum(1 for s in STATES if acc2[s][y] == 1)
    n_pre = sum(1 for s in STATES if preempt[s][y] == 1)
    n_cs2 = sum(1 for s in STATES if cs_aud[s][y] == 2)
    n_cs1 = sum(1 for s in STATES if cs_aud[s][y] == 1)
    n_pbs_d = sum(1 for s in STATES if pbs_dsire[s][y] == 1) if pbs_dsire["CA"][y] is not None else "NA"
    n_pbs_a = sum(1 for s in STATES if pbs_aud[s][y] == 1) if pbs_aud["CA"][y] is not None else "NA"
    avg_nom = sum(gas_nom[s][y] for s in STATES) / 51
    avg_real = sum(gas_real[s][y] for s in STATES) / 51
    print(f"  {y}: CA_car={n_car:2d} | ACC2={n_acc2:2d} | GasPreempt={n_pre:2d} | CS(2/1)={n_cs2:2d}/{n_cs1:2d} | PBS(dsire/aud)={str(n_pbs_d):>2s}/{str(n_pbs_a):>2s} | GasTax nom=${avg_nom:.4f} real20=${avg_real:.4f}")

print("\n=== SEAM JUMP CHECK ON z_gasoline_tax_nominal (2019-2026, |diff| >= $0.05) ===")
for y in range(2020, 2027):
    big = []
    for s in STATES:
        d = gas_nom[s][y] - gas_nom[s][y-1]
        if abs(d) >= 0.05:
            big.append(f"{s}:{gas_nom[s][y-1]:.3f}->{gas_nom[s][y]:.3f}({d:+.3f})")
    print(f"  {y-1}->{y}: {', '.join(big) if big else 'none'}")

# Check cross-sectional correlation between gas tax (nominal & CPI-real) and CA clean cars in 2020 & 2026
def corr(xs, ys):
    mx, my = sum(xs)/len(xs), sum(ys)/len(ys)
    num = sum((x-mx)*(y-my) for x,y in zip(xs,ys))
    den = math.sqrt(sum((x-mx)**2 for x in xs) * sum((y-my)**2 for y in ys))
    return num / den

for y in [2020, 2026]:
    c_real = corr([gas_real[s][y] for s in STATES], [ca_car[s][y] for s in STATES])
    c_pre = corr([gas_real[s][y] for s in STATES], [preempt[s][y] for s in STATES])
    print(f"\n  Corr(z_gasoline_tax_real_cpi, CA_car) in {y}: {c_real:+.3f}")
    print(f"  Corr(z_gasoline_tax_real_cpi, gas_preemption) in {y}: {c_pre:+.3f}")
