#!/usr/bin/env python3
"""
Build audited and extended Policy Group B (1998-2026, 51 jurisdictions) from Bergquist & Warshaw (2023).

Outputs:
  1. /Users/bohrnsen/Documents/GitHub/thesis/bw_audit/data_clean/policies_group_B_1998_2026.csv
  2. /Users/bohrnsen/Documents/GitHub/thesis/bw_audit/logs/validation_group_B.csv
  3. /Users/bohrnsen/Documents/GitHub/thesis/bw_audit/logs/extension_group_B_provenance.csv
"""

import csv
import json
import os
from collections import defaultdict

BASE = "/Users/bohrnsen/Documents/GitHub/thesis"
RAW_BW = f"{BASE}/awh/data_cache/repo_data/replication/policy_data"
RAW_GB = f"{BASE}/bw_audit/data_raw/group_B"
OUT_CLEAN = f"{BASE}/bw_audit/data_clean/policies_group_B_1998_2026.csv"
OUT_VAL = f"{BASE}/bw_audit/logs/validation_group_B.csv"
OUT_PROV = f"{BASE}/bw_audit/logs/extension_group_B_provenance.csv"

YEARS = list(range(1998, 2027))

# 1. Load canonical 51 jurisdictions (abb -> state_name)
abb_to_state = {}
with open(f"{RAW_BW}/w_low_income_ee_21.csv", newline="", encoding="utf-8") as f:
    for r in csv.DictReader(f):
        abb_to_state[r["abb"]] = r["state"]
ABBS = sorted(abb_to_state.keys())
assert len(ABBS) == 51 and "DC" in ABBS, f"Expected 51 jurisdictions incl DC, got {len(ABBS)}"

# 2. Load raw B&W 1998-2020 baselines
def load_bw(fname, yr_min, yr_max, cast, encoding="utf-8"):
    out = {}
    with open(f"{RAW_BW}/{fname}", newline="", encoding=encoding) as f:
        for r in csv.DictReader(f):
            abb = r["abb"]
            out[abb] = {y: cast(r[str(y)]) for y in range(yr_min, yr_max + 1)}
    return out

bw_ee = load_bw("w_ee_21.csv", 1998, 2020, int)
bw_eers = load_bw("x_eers.csv", 2000, 2020, float, encoding="latin1")
bw_li = load_bw("w_low_income_ee_21.csv", 2017, 2020, int)
bw_edec = load_bw("w4_electric_decoupling_21.csv", 1998, 2020, int)
bw_gdec = load_bw("w4_gas_decoupling_21.csv", 1998, 2020, int)

# Load parsed ACEEE low-income JSON (from official 2017, 2018, 2019, 2020, 2022, 2025 PDFs)
parsed_li = json.load(open(f"{RAW_GB}/parsed_low_income.json", encoding="utf-8"))

# Initialize clean panels (abb -> year -> val or None for NA)
panel = {
    v: {a: {y: None for y in YEARS} for a in ABBS}
    for v in ["w_ee_21", "x_eers", "w_low_income_ee_21", "w4_electric_decoupling_21", "w4_gas_decoupling_21"]
}

# Start from B&W baselines and carry forward 2020 -> 2021-2026 where verified continuous
for a in ABBS:
    # w_ee_21
    if a in bw_ee:
        for y in range(1998, 2021):
            panel["w_ee_21"][a][y] = bw_ee[a][y]
        for y in range(2021, 2027):
            panel["w_ee_21"][a][y] = bw_ee[a][2020]
    # x_eers: 1998-1999 = 0 for all 51 jurisdictions (TX SB 7 enacted 1999 was first US EERS, eff. 2000)
    panel["x_eers"][a][1998] = 0.0
    panel["x_eers"][a][1999] = 0.0
    for y in range(2000, 2021):
        panel["x_eers"][a][y] = bw_eers[a][y]
    for y in range(2021, 2027):
        panel["x_eers"][a][y] = bw_eers[a][2020]
    # w_low_income_ee_21: ONLY verified ACEEE Scorecard years (2017, 2018, 2019, 2020, 2022, 2025); all other years strictly NA
    for y_str in ["2017", "2018", "2019", "2020", "2022", "2025"]:
        panel["w_low_income_ee_21"][a][int(y_str)] = parsed_li[a][y_str]
    # w4_electric_decoupling_21
    if a in bw_edec:
        for y in range(1998, 2021):
            panel["w4_electric_decoupling_21"][a][y] = bw_edec[a][y]
        for y in range(2021, 2027):
            panel["w4_electric_decoupling_21"][a][y] = bw_edec[a][2020]
    # w4_gas_decoupling_21
    if a in bw_gdec:
        for y in range(1998, 2021):
            panel["w4_gas_decoupling_21"][a][y] = bw_gdec[a][y]
        for y in range(2021, 2027):
            panel["w4_gas_decoupling_21"][a][y] = bw_gdec[a][2020]

# Helper to set ranges
def set_range(var, abb, yr_start, yr_end, val):
    for y in range(yr_start, yr_end + 1):
        panel[var][abb][y] = val

# ==============================================================================
# APPLY AUDITED HISTORICAL CORRECTIONS (1998-2020) & 2021-2026 EXTENSIONS
# ==============================================================================

# --- 1. w_ee_21 ---
# DC missing in B&W: Clean and Affordable Energy Act of 2008 (D.C. Law 17-250) -> mandatory DCSEU targets
set_range("w_ee_21", "DC", 1998, 2007, 0)
set_range("w_ee_21", "DC", 2008, 2026, 2)
# VT miscoded as 1 (voluntary) in B&W 2000-2020 -> mandatory all cost-effective EERS (30 V.S.A. § 209)
set_range("w_ee_21", "VT", 2000, 2026, 2)
# OR miscoded as 1 (voluntary) in B&W 2009-2020 -> mandatory ETO IRP conservation targets & SB 1547 (2016)
set_range("w_ee_21", "OR", 2009, 2026, 2)
# NV miscoded as 1 (voluntary) in B&W 2005-2020 -> mandatory RPS/EERS (AB 3 2005 / SB 358 2009) & standalone EERS (SB 150 2017)
set_range("w_ee_21", "NV", 2005, 2026, 2)
# HI miscoded as 0 in 2004-2008 despite Act 95 (2004) combined RPS/EERS & B&W coding HI x_eers=1.0% in 2004-2009
set_range("w_ee_21", "HI", 2004, 2008, 2)
# OH HB 6 (enacted July 2019; PUCO Feb 2020 wind-down eff. Dec 31, 2020) repealed EERS starting 2021
set_range("w_ee_21", "OH", 2021, 2026, 0)
# IA SF 2311 (2018) spending caps/opt-outs; ACEEE dropped IA from binding EERS states in 2024-2028 cycle (u2501 & 2025 Scorecard = 0%); utilities still file capped 5-yr plans under Iowa Code 476.6 -> 1
set_range("w_ee_21", "IA", 2024, 2026, 1)
# AZ ACC formal 4-0 repeal of Electric Energy Efficiency Standards on July 8, 2026 (rulemaking initiated Sept 17, 2025)
set_range("w_ee_21", "AZ", 2026, 2026, 0)

# --- 2. x_eers ---
# OH: completely zeroed out in B&W! SB 221 (2008) schedule + SB 310 (2014) freeze + HB 6 (2019) termination after 2020
panel["x_eers"]["OH"][2009] = 0.3
panel["x_eers"]["OH"][2010] = 0.5
panel["x_eers"]["OH"][2011] = 0.7
panel["x_eers"]["OH"][2012] = 0.8
panel["x_eers"]["OH"][2013] = 0.9
panel["x_eers"]["OH"][2014] = 1.0
set_range("x_eers", "OH", 2015, 2016, 0.6)  # SB 310 freeze (ACEEE 2015 & 2016 Scorecards = 0.6%)
set_range("x_eers", "OH", 2017, 2020, 1.0)  # Freeze lifted 2017; ACEEE 2017-2018 = 1.0%; statutory wind-down through Dec 2020
set_range("x_eers", "OH", 2021, 2026, 0.0)  # HB 6 repealed EERS effective after Dec 31, 2020
# AR: completely zeroed out in B&W! APSC Order 17 Docket 08-144-U (Dec 2010) & Docket 13-002-U Orders 7, 31, 43
panel["x_eers"]["AR"][2011] = 0.25
panel["x_eers"]["AR"][2012] = 0.5
set_range("x_eers", "AR", 2013, 2014, 0.75)
set_range("x_eers", "AR", 2015, 2018, 0.9)
panel["x_eers"]["AR"][2019] = 1.0
set_range("x_eers", "AR", 2020, 2026, 1.2)
# VA: VCEA enacted April 2020 (ACEEE 2020, 2022, u2501, 2025 = 1.2% avg for 2022-2025); VA SCC Case PUR-2023-00227 2026-2028 ramp ~1.0%/yr incremental
set_range("x_eers", "VA", 2020, 2025, 1.2)
panel["x_eers"]["VA"][2026] = 1.0
# DC: FY2022-FY2026 DCSEU multi-year fuel-neutral BTU target first scored as binding EERS by ACEEE in 2022 & 2025 Scorecards & u2501 = 0.7%
set_range("x_eers", "DC", 2022, 2026, 0.7)
# NV: SB 150 (2017) & PUCN Docket 18-06003 Joint IRP raised EERS from 0.4% to 1.1% (ACEEE 2018-2025 & u2501)
set_range("x_eers", "NV", 2018, 2026, 1.1)
# NM: HB 291 (2019) raised EERS from 0.6% to 1.0% (5% over 2021-2025); NMPRC Case 24-00157-UT Final Order June 6, 2025 continued 5% over 2026-2030 (1.0%/yr)
set_range("x_eers", "NM", 2019, 2026, 1.0)
# TX: ACEEE 2018-2025 Scorecards & u2501 = 0.2% (0.4% peak demand reduction = ~0.2% energy sales)
set_range("x_eers", "TX", 2018, 2026, 0.2)
# AZ: 2010 ACC EERS ended 2020; Feb 2022 ACC IRP order required >=1.3% annual savings for APS & TEP (2021-2025; ACEEE net=1.1%); July 8, 2026 ACC 4-0 repeal -> 0 in 2026
set_range("x_eers", "AZ", 2021, 2025, 1.3)
panel["x_eers"]["AZ"][2026] = 0.0
# CA: 1.6% gross (2020 CPUC D.19-08-034); 1.5% (2021-2023 ACEEE 2022); NA in 2024-2026 because CPUC D.21-05-031 & D.23-08-005 replaced kWh targets with Total System Benefit ($) (ACEEE u2501 & 2025 Scorecard = N/A, full 3/3 score)
set_range("x_eers", "CA", 2021, 2023, 1.5)
set_range("x_eers", "CA", 2024, 2026, None)
# CT: 2019-2021 C&LM Plan = 1.1% (ACEEE 2019-2020); 2022-2024 & 2025-2027 C&LM Plans = 0.7% (ACEEE 2022, u2501, 2025)
set_range("x_eers", "CT", 2019, 2021, 1.1)
set_range("x_eers", "CT", 2022, 2026, 0.7)
# IA: 0.9% for 2019-2023 IUB plans (SF 2311); dropped from ACEEE EERS states (0.00%) in u2501 & 2025 Scorecard starting 2024-2028 cycle
set_range("x_eers", "IA", 2024, 2026, 0.0)
# IL: CEJA PA 102-0662 statutory gross incremental schedule (u2501 p.15): 1.77%/1.8% (2018-2021), 2.08% (2022-2025), 2.05% (2026-2030)
set_range("x_eers", "IL", 2022, 2025, 2.08)
panel["x_eers"]["IL"][2026] = 2.05
# MA: 2019-2021 Mass Save Plan = 2.7% (ACEEE 2019-2020); 2022-2024 & 2025-2027 Plans shifted to GHG/electrification (ACEEE 2022, u2501, 2025 = 1.1%)
set_range("x_eers", "MA", 2019, 2021, 2.7)
set_range("x_eers", "MA", 2022, 2026, 1.1)
# MD: EmPOWER 2.0% gross through 2024; Climate Solutions Now Act 2022 raised statutory gross to 2.25% for 2025-2026 (HB 864 2024 shifted to GHG metric; ACEEE 2025 net=1.7%)
set_range("x_eers", "MD", 2025, 2026, 2.25)
# ME: Efficiency Maine Triennial Plan IV (2020-2022) = 1.25% gross (1.0% net, ACEEE 2020 App D); Triennial Plan V/VI (2023-2026) = 1.5% gross (1.2% net u2501, 1.50% ACEEE 2025)
set_range("x_eers", "ME", 2020, 2022, 1.25)
set_range("x_eers", "ME", 2023, 2026, 1.5)
# MI: PA 229 / SB 273 (Nov 2023) raises mandatory electric EWR from 1.0% to 1.5% starting 2026 (u2501 p.16, ACEEE 2025 = 1.50%)
panel["x_eers"]["MI"][2026] = 1.5
# MN: ECO Act (2021) raises electric IOU statutory gross target from 1.5% to 1.75% starting 2022 (ACEEE 2025 net=1.40%)
set_range("x_eers", "MN", 2022, 2026, 1.75)
# NH: 2021 preliminary continuation (1.3%); HB 549 (Feb 2022) & Order 26,621 (Apr 2022) set 0.84% (2022), 0.78% (2023); 2024-2026 Plan sets 0.95% (2024-2025), 0.94% (2026) (u2501 p.17)
panel["x_eers"]["NH"][2022] = 0.84
panel["x_eers"]["NH"][2023] = 0.78
set_range("x_eers", "NH", 2024, 2025, 0.95)
panel["x_eers"]["NH"][2026] = 0.94
# NJ: June 2020 BPU Order = 1.6% avg (2020-2024); Oct 2023 BPU Order Triennium 2 (Jan 2025-June 2027) = 1.66% (2025), 2.0% (2026-2027) (ACEEE 2025 p.40)
panel["x_eers"]["NJ"][2025] = 1.66
panel["x_eers"]["NJ"][2026] = 2.0
# OR: ETO gross targets average 1.4% for 2022-2026 (u2501 p.18; ACEEE 2025 net=1.1%)
set_range("x_eers", "OR", 2022, 2026, 1.4)
# PA: Act 129 Phase IV (June 2021-May 2026) = 0.6%/yr (ACEEE 2020-2025 & u2501); Phase V (Docket M-2025-3052826, June 2026-May 2031) = 2.25%/5yrs = 0.45%/yr
set_range("x_eers", "PA", 2021, 2025, 0.6)
panel["x_eers"]["PA"][2026] = 0.45
# RI: 2018-2021 Docket 4443 = 2.5% (ACEEE 2019-2020); 2022-2023 = 1.9% (ACEEE 2022); 2024-2026 Plan = 1.3% (1.29%, u2501 & ACEEE 2025)
set_range("x_eers", "RI", 2018, 2021, 2.5)
set_range("x_eers", "RI", 2022, 2023, 1.9)
set_range("x_eers", "RI", 2024, 2026, 1.3)
# VT: 2018-2020 & 2021-2023 DRPs = 2.4% (ACEEE 2019-2020 & aceee_eers.txt); 2024-2026 DRP = 1.2% (1.24%, u2501 & ACEEE 2025)
set_range("x_eers", "VT", 2018, 2023, 2.4)
set_range("x_eers", "VT", 2024, 2026, 1.2)
# WA: 2019-2023 biennial targets = 0.9% (ACEEE 2019, 2020, 2022); 2024-2026 = 0.8% (u2501 p.19 & UTC biennial targets)
set_range("x_eers", "WA", 2019, 2023, 0.9)
set_range("x_eers", "WA", 2024, 2026, 0.8)
# WI: Quad III (2019-2022) = 0.7%; Quad IV (2023-2026) = 0.7% gross (0.5% net, aceee_eers.txt)
set_range("x_eers", "WI", 2019, 2026, 0.7)

# --- 3. w_low_income_ee_21 ---
# Already loaded directly from parsed_low_income.json (including IA 2020 fix 2->1 and verified 2022 & 2025 scores; 1998-2016, 2021, 2023, 2024, 2026 = NA)

# --- 4. w4_electric_decoupling_21 ---
# DC missing in B&W: Pepco BSA electric decoupling approved Sept 2009 (Formal Case 1053, Order 15556)
set_range("w4_electric_decoupling_21", "DC", 1998, 2008, 0)
set_range("w4_electric_decoupling_21", "DC", 2009, 2026, 3)
# AL: Rate RSE is a general ROE formula rate, not an EE decoupling/LRAM (ACEEE 2017-2025 = 0)
set_range("w4_electric_decoupling_21", "AL", 1998, 2026, 0)
# FL: Stat. 366.82(8)-(9) ROE bonus never requested/used by any utility (ACEEE 2014-2025 = 0)
set_range("w4_electric_decoupling_21", "FL", 1998, 2026, 0)
# IL: B&W miscoded formula rates as LRAM (2) in 2016-2020; FEJA (Dec 2016) added PI (1) 2017-2023; CEJA (2021) MYRP revenue decoupling eff. 2024 (ACEEE 2025 = Decoupling)
panel["w4_electric_decoupling_21"]["IL"][2016] = 0
set_range("w4_electric_decoupling_21", "IL", 2017, 2023, 1)
set_range("w4_electric_decoupling_21", "IL", 2024, 2026, 3)
# IN: IURC LRAM for all 5 electric IOUs since 2009/2010 (ACEEE 2014-2025 = LRAM = 2; B&W coded 1)
set_range("w4_electric_decoupling_21", "IN", 2009, 2026, 2)
# ME: CMP ERAM ended 1993; CMP did NOT resume decoupling until 2014 rate case (Docket 2013-00168; ACEEE 2014=0, 2015-2025=3; B&W 2009 start was 5 yrs early)
set_range("w4_electric_decoupling_21", "ME", 2009, 2013, 0)
# MI: PA 295 (2008) -> Consumers/DTE decoupled 2009-2011; MI Court of Appeals overturned Apr 10, 2012 (ABATE v. MPSC); PA 341 (2016) restricts decoupling to <200k customer utilities (excludes DTE & Consumers ~90% load) -> 1 (PI) 2012-2026
set_range("w4_electric_decoupling_21", "MI", 2009, 2011, 3)
set_range("w4_electric_decoupling_21", "MI", 2012, 2026, 1)
# MN: 2007 statute only authorized voluntary pilots; Xcel Energy electric decoupling approved May 2015 (Docket E002/GR-13-868; ACEEE 2014=1, 2015-2025=3)
set_range("w4_electric_decoupling_21", "MN", 2007, 2014, 1)
# MS: Rule 29 Quick Start (2013, rev. Nov 2019) established LRAM/LCFC (2) with NO performance incentives (ACEEE 2014-2025 = LRAM = 2; B&W had 0 in 2013-18 and 1 in 2019-20)
set_range("w4_electric_decoupling_21", "MS", 2013, 2026, 2)
# MT: NorthWestern Energy had LRAM (2) until PSC Order 73571 denied it eff. Dec 1, 2015; MT Code 69-3-712 PI never approved; 2019 FCRM never implemented (ACEEE 2016-2025 = 0)
set_range("w4_electric_decoupling_21", "MT", 2013, 2015, 2)
set_range("w4_electric_decoupling_21", "MT", 2016, 2026, 0)
# NC: HB 951 (Oct 2021) & NCUC PBR orders approved residential electric decoupling for Duke Energy Progress (2023, E-2) & Duke Energy Carolinas (eff. Jan 2024, E-7 Sub 1276) (ACEEE 2025 = Decoupling)
set_range("w4_electric_decoupling_21", "NC", 2023, 2026, 3)
# NH: NHPUC approved electric revenue decoupling for Eversource (DE 19-057, Order 26,433 Dec 15, 2020, eff. 2021) & Unitil/Liberty (ACEEE 2022 & 2025 = Decoupling)
set_range("w4_electric_decoupling_21", "NH", 2021, 2026, 3)
# NJ: ACEEE 2015-2019 = 0 (no electric PI/LRAM/decoupling); NJBPU June 2020 Order created CIP (limited decoupling for PSE&G/ACE/RECO) & LRAM -> 3 starting 2020 (correcting B&W 2015-17=1 & 2018-19=3)
set_range("w4_electric_decoupling_21", "NJ", 2015, 2019, 0)
set_range("w4_electric_decoupling_21", "NJ", 2020, 2026, 3)
# NM: HB 291 (2019) only authorized decoupling; NMPRC unanimously rejected PNM decoupling in April 2022; no NM utility has decoupling/LRAM (ACEEE 2025 = PI only = 1)
set_range("w4_electric_decoupling_21", "NM", 2019, 2026, 1)
# NV: NV Energy has LRAM (2) since 2009/2010 (SB 358, PUCN 2010/2011; multiplier LRAM 2016), NEVER full electric decoupling (ACEEE 2014-2025 = LRAM = 2)
set_range("w4_electric_decoupling_21", "NV", 2009, 2026, 2)
# OH: HB 128 (signed March 2021) repealed HB 6 FirstEnergy decoupling & mandated $27.5M refunds; HB 6 ended EE programs/LRAM after 2020 (ACEEE 2022 & 2025 = 0)
set_range("w4_electric_decoupling_21", "OH", 2021, 2026, 0)
# OR: OPUC May 9, 2022 GRC settlement ended PGE Schedule 123 electric decoupling (deferrals ceased Dec 31, 2022; ACEEE 2025 = 0)
set_range("w4_electric_decoupling_21", "OR", 2023, 2026, 0)
# PA: Act 58 (2018) & M-2015-2518883 only authorized alternative ratemaking; NO utility adopted electric decoupling (ACEEE 2014-2025 & database.aceee.org Nov 2024 = 0)
set_range("w4_electric_decoupling_21", "PA", 2018, 2026, 0)
# WA: Gas decoupling pilots began 2007, but electric decoupling began July 2014 (PSE UE-121697, Avista Nov 2014, PacifiCorp 2016; B&W 2007 start conflated gas with electric)
set_range("w4_electric_decoupling_21", "WA", 2007, 2013, 0)
# WI: PSCW allowed WPS electric decoupling pilot to lapse in 2013 (ACEEE 2014-2025 = PI only = 1)
set_range("w4_electric_decoupling_21", "WI", 2014, 2026, 1)
# WV: ACEEE 2025 Scorecard Table 15 added electric performance incentive (Appalachian Power / Wheeling Power) -> 1 starting 2024
set_range("w4_electric_decoupling_21", "WV", 2024, 2026, 1)

# --- 5. w4_gas_decoupling_21 ---
# DC missing in B&W: Washington Gas decoupling rejected (FC 1137 Order 19236); DCSEU gas performance-based contract incentives since 2011 (ACEEE 2014-2025 = PI only = 1)
set_range("w4_gas_decoupling_21", "DC", 1998, 2010, 0)
set_range("w4_gas_decoupling_21", "DC", 2011, 2026, 1)
# AL: Rate RSE not EE decoupling/LRAM (ACEEE 2017-2025 = 0)
set_range("w4_gas_decoupling_21", "AL", 1998, 2026, 0)
# AR: B&W had AR gas backwards! 2007-2012 = BDA gas decoupling (3); replaced by LRAM/LCFC (2) in Order 14 Docket 08-137-U & BDA expiration by 2013 (ACEEE 2014-2025 = LRAM = 2)
set_range("w4_gas_decoupling_21", "AR", 2007, 2012, 3)
set_range("w4_gas_decoupling_21", "AR", 2013, 2026, 2)
# CA: AB 1890 (1996) was strictly electric restructuring; CA gas decoupling (SAM / D.94-07-064) was NOT suspended in 1996-2000!
set_range("w4_gas_decoupling_21", "CA", 1998, 2000, 3)
# IA: IUB NOI-06-1 (Dec 2006) merely examined gas decoupling; NO Iowa gas utility ever adopted decoupling or LRAM (ACEEE 2014-2025 = 0)
set_range("w4_gas_decoupling_21", "IA", 2006, 2026, 0)
# IN: B&W coded 0 for ALL years! IURC approved Vectren gas decoupling Dec 1, 2006 (Cause Nos. 42943 & 43046) & Citizens Gas (42767) (ACEEE 2014-2025 = Decoupling = 3)
set_range("w4_gas_decoupling_21", "IN", 2006, 2026, 3)
# KS: KCC Docket 08-GIMX-441-GIV merely agreed to consider proposals; NO gas utility ever approved (ACEEE 2014-2025 = 0)
set_range("w4_gas_decoupling_21", "KS", 2007, 2026, 0)
# ME: Efficiency Maine natural gas performance incentives credited in ACEEE 2025 Scorecard Table 15 -> 1 starting 2024
set_range("w4_gas_decoupling_21", "ME", 2024, 2026, 1)
# MO: Natural gas performance incentives credited in ACEEE 2025 Scorecard Table 15 -> 1 starting 2024
set_range("w4_gas_decoupling_21", "MO", 2024, 2026, 1)
# MS: Rule 29 Quick Start (2013, rev. Nov 2019) established gas LRAM/LCFC (2) with NO performance incentives (ACEEE 2014-2025 = 2)
set_range("w4_gas_decoupling_21", "MS", 2013, 2026, 2)
# MT: MDU had gas LRAM (2) until denied by PSC in 2017 (Docket D2017.1.7); no gas PI approved (ACEEE 2014-2015=2, 2016-2025=0)
set_range("w4_gas_decoupling_21", "MT", 2013, 2016, 2)
set_range("w4_gas_decoupling_21", "MT", 2017, 2026, 0)
# OH: Gas utilities use SFV (not LRAM/decoupling per ACEEE); had gas PI (1) 2008-2020 (ACEEE 2015-2020 = 1), ended after 2020 under HB 6 (ACEEE 2022 & 2025 = 0)
set_range("w4_gas_decoupling_21", "OH", 2008, 2020, 1)
set_range("w4_gas_decoupling_21", "OH", 2021, 2026, 0)
# OK: ONG Performance-Based Rate Change (PBRC, Cause No. PUD 200800348, 2009) classified as gas decoupling (3) in ACEEE 2014-2025 (B&W coded 2 from 2008)
panel["w4_gas_decoupling_21"]["OK"][2008] = 0
set_range("w4_gas_decoupling_21", "OK", 2009, 2026, 3)
# PA: Act 58 (2018) zero gas utilities adopted decoupling (ACEEE 2014-2025 = 0)
set_range("w4_gas_decoupling_21", "PA", 2018, 2026, 0)
# SC: Dominion Energy SC natural gas LRAM credited in ACEEE 2025 Scorecard Table 15 -> 2 starting 2024 (retaining B&W 1 for 2010-2023)
set_range("w4_gas_decoupling_21", "SC", 2024, 2026, 2)
# TN: Chattanooga Gas Alignment and Usage Adjustment (AUA, Docket 09-00183, 2010) is revenue-per-customer decoupling (3) per ACEEE 2015-2022 & database.aceee.org Nov 2024 (B&W coded 2)
set_range("w4_gas_decoupling_21", "TN", 2010, 2026, 3)
# UT: Questar Gas / Dominion Energy Utah Conservation Enabling Tariff (CET, Docket 05-057-T01) is full gas decoupling (3), pilot Oct 2006, permanent June 2010 (B&W coded 2 from 2010)
set_range("w4_gas_decoupling_21", "UT", 2006, 2026, 3)
# WI: PSCW gas decoupling pilots ended 2014; ACEEE 2015-2025 = PI only (1)
set_range("w4_gas_decoupling_21", "WI", 2015, 2026, 1)
# WY: Questar Gas decoupling pilot began July 1, 2009 (Docket 30010-94-GR-8, May 2009; B&W started 2012)
set_range("w4_gas_decoupling_21", "WY", 2009, 2011, 3)

# ==============================================================================
# WRITE CLEAN PANEL CSV (1,479 rows)
# ==============================================================================
def fmt_val(v, is_float=False):
    if v is None:
        return "NA"
    if is_float:
        if float(v) == int(v):
            return str(int(v))
        return f"{v:.2f}".rstrip("0").rstrip(".")
    return str(int(v))

os.makedirs(os.path.dirname(OUT_CLEAN), exist_ok=True)
with open(OUT_CLEAN, "w", newline="", encoding="utf-8") as f:
    w = csv.writer(f)
    w.writerow(["abb", "year", "state_name", "w_ee_21", "x_eers", "w_low_income_ee_21", "w4_electric_decoupling_21", "w4_gas_decoupling_21"])
    for a in ABBS:
        for y in YEARS:
            w.writerow([
                a, y, abb_to_state[a],
                fmt_val(panel["w_ee_21"][a][y]),
                fmt_val(panel["x_eers"][a][y], is_float=True),
                fmt_val(panel["w_low_income_ee_21"][a][y]),
                fmt_val(panel["w4_electric_decoupling_21"][a][y]),
                fmt_val(panel["w4_gas_decoupling_21"][a][y]),
            ])
print(f"Wrote {OUT_CLEAN}: {len(ABBS)*len(YEARS)} rows")

# ==============================================================================
# BUILD PROVENANCE LOG (EVERY historical correction + EVERY 2021-2026 change + key anomaly audits)
# ==============================================================================
URL_EERS_DB = "https://database.aceee.org/state/energy-efficiency-resource-standards"
URL_UBM_DB = "https://database.aceee.org/state/utility-business-model"
URL_SC25 = "https://www.aceee.org/wp-content/uploads/2026/05/o-z/the_2025_state_scorecard.pdf"
URL_SC22 = "https://www.aceee.org/wp-content/uploads/2026/05/o-z/u2206.pdf"
URL_SC20 = "https://www.aceee.org/wp-content/uploads/2026/05/o-z/u2011.pdf"
URL_SC19 = "https://www.aceee.org/wp-content/uploads/2026/05/o-z/u1908.pdf"
URL_SC18 = "https://www.aceee.org/wp-content/uploads/2026/05/o-z/u1808.pdf"
URL_SC17 = "https://www.aceee.org/wp-content/uploads/2026/05/o-z/u1710.pdf"
URL_SC16 = "https://www.aceee.org/wp-content/uploads/2026/05/o-z/u1606.pdf"
URL_SC15 = "https://www.aceee.org/wp-content/uploads/2026/05/o-z/u1509.pdf"
URL_SC14 = "https://www.aceee.org/wp-content/uploads/2026/05/o-z/u1408.pdf"
URL_U2501 = "https://www.aceee.org/wp-content/uploads/2026/05/o-z/u2501.pdf"

def old_bw_2020(var, abb):
    if var == "w_ee_21":
        return "NA" if abb not in bw_ee else str(bw_ee[abb][2020])
    if var == "x_eers":
        return fmt_val(bw_eers[abb][2020], is_float=True)
    if var == "w_low_income_ee_21":
        return str(bw_li[abb][2020])
    if var == "w4_electric_decoupling_21":
        return "NA" if abb not in bw_edec else str(bw_edec[abb][2020])
    if var == "w4_gas_decoupling_21":
        return "NA" if abb not in bw_gdec else str(bw_gdec[abb][2020])

def prov_row(var, abb, change_type, yr_en, yr_eff, new_val, bill, url, notes, old_override=None):
    is_f = (var == "x_eers")
    if abb == "ALL":
        old_v = old_override if old_override is not None else "NA"
        vals = ["0"]*6
    else:
        old_v = old_override if old_override is not None else old_bw_2020(var, abb)
        vals = [fmt_val(panel[var][abb][y], is_float=is_f) for y in range(2021, 2027)]
    return [
        var, abb, change_type, str(yr_en), str(yr_eff), str(old_v), str(new_val),
        vals[0], vals[1], vals[2], vals[3], vals[4], vals[5],
        bill, url, notes
    ]

prov_rows = [
    # --- w_ee_21 ---
    prov_row("w_ee_21", "DC", "historical_addition", 2008, 2008, 2,
             "Clean and Affordable Energy Act of 2008 (D.C. Law 17-250); Clean Energy DC Omnibus Act of 2018",
             URL_EERS_DB,
             "DC omitted (NA) in B&W w_ee_21 (n=50). Added DC=0 (1998-2007) and DC=2 (2008-2026) for mandatory statutory DCSEU performance-based energy reduction targets (FY17-21 electric/gas targets; FY22-26 fuel-neutral BTU target scored as binding EERS in ACEEE 2022 & 2025 Scorecards)."),
    prov_row("w_ee_21", "VT", "historical_correction", 1999, 2000, 2,
             "Act 60 / 30 V.S.A. § 209 (Efficiency Vermont mandatory all cost-effective EERS)",
             URL_EERS_DB,
             "B&W coded VT=1 (voluntary) 2000-2020 despite coding VT x_eers=1.0-2.1%. Vermont mandates acquiring all reasonably available cost-effective efficiency with binding 3-yr QPI targets set by VT PUC; classified as mandatory EERS by ACEEE (2014-2025) & C2ES. Corrected VT to 2 (2000-2026)."),
    prov_row("w_ee_21", "OR", "historical_correction", 2009, 2009, 2,
             "OPUC Energy Trust of Oregon mandatory IRP targets (2009/2010); SB 1547 (2016)",
             URL_EERS_DB,
             "B&W coded OR=1 (voluntary) 2009-2020 despite coding OR x_eers=0.9-1.3%. OPUC codifies mandatory ETO targets in utility IRPs and SB 1547 mandates all cost-effective EE; classified as mandatory EERS by ACEEE (2014-2025) & C2ES. Corrected OR to 2 (2009-2026)."),
    prov_row("w_ee_21", "NV", "historical_correction", 2005, 2005, 2,
             "AB 3 (2005); SB 358 (2009); SB 150 (June 2017) & PUCN Docket 18-06003",
             URL_EERS_DB,
             "B&W coded NV=1 (voluntary) 2005-2020 despite coding NV x_eers=0.4%. NV had mandatory combined RPS/EERS (2005-2017, paralleling NC=2) and standalone mandatory electric EERS under SB 150 (2017+). Classified as mandatory EERS by ACEEE (2014-2025). Corrected NV to 2 (2005-2026)."),
    prov_row("w_ee_21", "HI", "historical_correction", 2004, 2004, 2,
             "Hawaii Act 95 (2004, HRS § 269-91 combined RPS/EERS) & HR 1464 (2009 standalone EEPS)",
             URL_EERS_DB,
             "Internal B&W inconsistency: B&W coded HI w_ee_21=0 in 2004-2008 despite coding HI x_eers=1.0% in 2004-2009 under Act 95 (2004) combined RPS/EERS (paralleling NV 2005 & NC 2007). Corrected HI w_ee_21 to 2 starting 2004 (2004-2026)."),
    prov_row("w_ee_21", "OH", "repeal", 2019, 2021, 0,
             "HB 6 (enacted July 23, 2019); PUCO Feb 2020 wind-down order (eff. Dec 31, 2020)",
             URL_EERS_DB,
             "HB 6 lowered cumulative cap to 17.5% and terminated PUCO cost recovery after 2020, dismantling Ohio's SB 221 EERS effective end of 2020. B&W retained OH=2 through 2020 (wind-down year, matching IN 2014->2015 convention); drops 2->0 in 2021-2026. Verified in ACEEE 2022 & 2025 Scorecards."),
    prov_row("w_ee_21", "IA", "rollback", 2018, 2024, 1,
             "SF 2311 (2018); Iowa Code § 476.6 2024-2028 capped utility plans",
             URL_SC25,
             "SF 2311 imposed 2% electric / 1.5% gas spending caps, RIM test, and opt-outs. ACEEE kept IA as EERS (0.9%) through 2022 Scorecard (2019-2023 plans), then dropped IA from binding EERS states (0.00%) in u2501 (Jan 2025) & 2025 Scorecard. Because IOUs still file capped 5-yr EE plans (~0.7%/yr) without a binding statewide EERS, coded 2->1 starting 2024."),
    prov_row("w_ee_21", "AZ", "repeal", 2026, 2026, 0,
             "Arizona Corporation Commission 4-0 Final Decision (July 8, 2026) repealing A.A.C. Title 14, Ch. 2, Art. 24",
             "https://www.azcc.gov/",
             "2010 ACC EERS matured in 2020, but ACC Feb 2022 IRP order maintained mandatory >=1.3% annual EE targets for APS & TEP (2021-2025; ACEEE 2022 & 2025 = binding EERS). ACC initiated repeal rulemaking Sept 17, 2025 and voted 4-0 on July 8, 2026 to formally repeal Electric Energy Efficiency Standards -> 0 in 2026."),
    prov_row("w_ee_21", "IN", "verified_pre_2021_repeal", 2014, 2015, 0,
             "SEA 340 (April 2014) repealing Energizing Indiana EERS",
             URL_EERS_DB,
             "Confirmed B&W reversal 2009:2 -> 2015:0. SEA 412 (2015) requires triennial utility EE filings without mandatory statewide savings targets; remains 0 in 2021-2026."),
    prov_row("w_ee_21", "VA", "verified_continuation", 2020, 2020, 2,
             "Virginia Clean Economy Act (April 2020); VA SCC Case No. PUR-2023-00227 (2026-2028 targets)",
             URL_U2501,
             "Confirmed B&W 2020 upgrade 1->2 under VCEA (binding targets 2022-2025) and SCC PUR-2023-00227 extending mandatory targets through 2026-2028; remains 2 in 2021-2026."),
    prov_row("w_ee_21", "NJ", "verified_continuation", 2018, 2018, 2,
             "Clean Energy Act (P.L. 2018, c. 17 / A3723); NJBPU June 2020 & Oct 2023 Orders",
             URL_U2501,
             "Confirmed B&W 2018 upgrade 1->2 under Clean Energy Act; NJBPU Triennium 1 (2021-2024) and Triennium 2 (Jan 2025-June 2027) enforce binding targets; remains 2 in 2021-2026."),

    # --- x_eers ---
    prov_row("x_eers", "ALL", "historical_addition", 1998, 1998, 0,
             "Pre-EERS baseline (TX SB 7 enacted May 1999 was first US state EERS, eff. 2000)",
             URL_EERS_DB,
             "B&W x_eers.csv began in 2000 (1998-1999 = NA). Verified no US state or DC had an operational EERS in 1998-1999 (TX SB 7 enacted 1999 eff. 2000; Efficiency Vermont began March 2000). Filled 1998=0 and 1999=0 for all 51 jurisdictions.", old_override="NA (1998-1999)"),
    prov_row("x_eers", "OH", "historical_correction_and_repeal", 2008, 2009, 0,
             "SB 221 (2008); SB 310 (2014 freeze); HB 6 (July 2019 repeal eff. end of 2020)",
             URL_EERS_DB,
             "MAJOR B&W BUG: B&W coded OH=0 for ALL years 2000-2020 despite coding w_ee_21=2 (2008-2020)! Restored statutory SB 221 targets: 0.3% (2009), 0.5% (2010), 0.7% (2011), 0.8% (2012), 0.9% (2013), 1.0% (2014), 0.6% (2015-2016 SB 310 freeze per ACEEE 2015-2016), 1.0% (2017-2020 per ACEEE 2017-2018 & wind-down through Dec 2020), then 0% (2021-2026 after HB 6 repeal)."),
    prov_row("x_eers", "AR", "historical_correction", 2010, 2011, 1.2,
             "APSC Order No. 17 Docket 08-144-U (Dec 2010); Docket 13-002-U Orders 7, 31, 43 (2013-2018); 2024-2026 extension",
             URL_U2501,
             "MAJOR B&W BUG: B&W coded AR=0 for ALL years 2000-2020 despite coding w_ee_21=2 (2011-2020)! Restored verified APSC electric EERS targets: 0.25% (2011), 0.5% (2012), 0.75% (2013-2014), 0.9% (2015-2018), 1.0% (2019), 1.2% (2020-2026). Verified in ACEEE 2014-2025 Scorecards & u2501 Table 1."),
    prov_row("x_eers", "VA", "historical_correction_and_update", 2020, 2020, 1.0,
             "Virginia Clean Economy Act (April 2020); VA SCC Case No. PUR-2023-00227 (2026-2028 targets)",
             URL_U2501,
             "B&W coded VA=0 in 2020 despite coding w_ee_21=2 in 2020 and NJ=1.6 in 2020. ACEEE 2020, 2022, u2501, and 2025 Scorecards credit VCEA at 1.2% avg annual incremental savings (5% Dominion / 2% APCo by 2025). Restored 1.2% (2020-2025); updated to 1.0% (2026) under SCC PUR-2023-00227 (Dominion 3%/4%/5% CPAS = +1.0%/yr, APCo 3%/3.5%/4% = +0.5%/yr)."),
    prov_row("x_eers", "DC", "enactment", 2021, 2022, 0.7,
             "DCSEU FY2022-FY2026 5-Year Performance Contract (Clean Energy DC Omnibus Act 2018 / CAEA 2008)",
             URL_SC25,
             "B&W coded DC=0 through 2020 (matching ACEEE 2014-2020 tables which omitted DC). Starting FY2022-FY2026, DCSEU adopted a 5-year cumulative fuel-neutral BTU target (1.14M-6.82M MMBtu); ACEEE added DC to EERS tables in 2022 Scorecard (0.65%/0.7%), u2501 (0.7%), and 2025 Scorecard (0.70%). Coded 0.7% (2022-2026)."),
    prov_row("x_eers", "NV", "historical_correction", 2017, 2018, 1.1,
             "SB 150 (June 2017); PUCN Docket Nos. 17-07011, 17-08023, 18-06003 (2018 Joint IRP & 2022-2024 DSM goals)",
             URL_U2501,
             "B&W left NV stuck at 0.4% (2010-2020), missing SB 150 / 2018 IRP jump to 1.1% (1.18% 2019, 1.14% 2020-21, 1.1% 2022-24). ACEEE 2018, 2019, 2020, 2022, u2501, and 2025 Scorecards all report NV=1.1%. Updated to 1.1% (2018-2026)."),
    prov_row("x_eers", "NM", "historical_correction_and_update", 2019, 2019, 1.0,
             "HB 291 (2019, 5% over 2021-2025); NMPRC Docket No. 24-00157-UT Final Order (June 6, 2025, 5% over 2026-2030)",
             URL_U2501,
             "B&W left NM stuck at 0.6% (2009-2020), missing HB 291 increase to 1.0%/yr (5% of 2020 sales over 2021-2025). ACEEE 2019, 2020, 2022, u2501, and 2025 Scorecards report 1.0%. NMPRC June 6, 2025 Final Order extended 5% cumulative target for 2026-2030 (~1.0%/yr). Updated to 1.0% (2019-2026)."),
    prov_row("x_eers", "TX", "historical_correction", 2011, 2018, 0.2,
             "SB 1125 (2011); PUCT Subst. Rule § 25.181 (0.4% peak demand reduction)",
             URL_SC25,
             "B&W kept TX=0.1% through 2020, whereas ACEEE 2018, 2019, 2020, 2022, u2501, and 2025 Scorecards report TX=0.2% (energy equivalent of 0.4% peak demand target). Updated to 0.2% (2018-2026)."),
    prov_row("x_eers", "AZ", "update_and_repeal", 2022, 2021, 0.0,
             "ACC Feb 2022 IRP Decision (1.3% annual for APS/TEP); ACC July 8, 2026 4-0 Final Repeal of EEE Rules",
             URL_U2501,
             "Original 2010 ACC EERS (2.5%/yr in 2016-2020; ACEEE 2019-20 co-op weighted=2.1%) expired 2020. ACC Feb 2022 IRP order required APS & TEP to achieve >=1.3% annual gross savings (1.1% net in ACEEE 2022 & 2025 Scorecards) for 2021-2025. On July 8, 2026 ACC voted 4-0 to formally repeal Electric Energy Efficiency Standards -> 0% in 2026."),
    prov_row("x_eers", "CA", "metric_transition_to_NA", 2021, 2024, "NA",
             "CPUC Decision 21-05-031 (Total System Benefit) & Decision 23-08-005 (2024-2035 TSB goals)",
             URL_SC25,
             "B&W 2020=1.6% gross (D.19-08-034); ACEEE 2022=1.5% (2021-2023). Starting 2024 (D.23-08-005), CPUC replaced separate kWh targets for resource programs with dollar Total System Benefit (TSB) goals; both ACEEE u2501 Table 1 and 2025 Scorecard Table 13 list CA='N/A' while awarding CA maximum 3/3 EERS points. Coded NA (2024-2026) rather than 0 to avoid false repeal."),
    prov_row("x_eers", "CT", "historical_correction_and_update", 2019, 2019, 0.7,
             "2019-2021, 2022-2024, and 2025-2027 CT Conservation & Load Management Plans",
             URL_SC25,
             "B&W left CT at 1.5% in 2019-2020; ACEEE 2019-2020 Scorecards report 1.1% (2019-2021 C&LM Plan). 2022-2024 and 2025-2027 C&LM Plans target ~0.7%/yr (ACEEE 2022, u2501, 2025 Scorecard = 0.7%)."),
    prov_row("x_eers", "IA", "rollback", 2018, 2024, 0.0,
             "SF 2311 (2018); ACEEE u2501 (Jan 2025) & 2025 Scorecard removal from EERS states",
             URL_SC25,
             "SF 2311 (2018) cut IA from 1.2% to 0.9% for 2019-2023 plans (caught by B&W). Following SF 2311 spending caps and opt-out rules into the 2024-2028 cycle (~0.7% non-binding utility proposals), ACEEE dropped IA from EERS states (0.00%) in u2501 & 2025 Scorecard. Coded 0% (2024-2026)."),
    prov_row("x_eers", "IL", "expansion", 2021, 2022, 2.05,
             "Climate and Equitable Jobs Act (CEJA, P.A. 102-0662, Sept 2021); FEJA P.A. 99-0906",
             URL_U2501,
             "Statutory gross incremental target schedule (u2501 p.15 & database.aceee.org): 1.77%/1.8% (2018-2021), 2.08% (2022-2025), 2.05% (2026-2030). (ACEEE 2022 & 2025 net-adjusted table value = 1.80%. Note B&W 2014-2016 pre-FEJA values 1.4-1.8% were statutory pre-cap targets; actual rate-capped targets were 0.7-0.9%.)"),
    prov_row("x_eers", "MA", "historical_correction_and_metric_shift", 2021, 2022, 1.1,
             "An Act Creating a Next-Generation Roadmap for MA Climate Policy (2021); 2019-2021, 2022-2024 & 2025-2027 Mass Save Plans (D.P.U. 24-140..149)",
             URL_SC25,
             "B&W left MA at 2.9% in 2019-2020; 2019-2021 Mass Save Plan was 2.7% (ACEEE 2019-2020). Starting 2022, 2021 climate law pivoted Mass Save to GHG reduction & beneficial electrification (heat pumps), lowering electric-only kWh target to 1.1% (ACEEE 2022, u2501, 2025 = 1.1%; ACEEE 2025 awarded bonus point). Lower kWh % reflects electrification, NOT policy weakening."),
    prov_row("x_eers", "MD", "expansion", 2022, 2025, 2.25,
             "Climate Solutions Now Act (2022); EmPOWER MD HB 864 (2024 GHG pivot) & HB 1532 (2025)",
             URL_U2501,
             "Consistent gross statutory basis matching B&W 2015-2020 (2.0%): CSNA 2022 raised statutory gross savings target from 2.0% (2016-2024) to 2.25% (2025-2026) and 2.5% (2027+). (ACEEE net-adjusted scorecard value = 1.6% in 2020, 1.7% in 2022 & 2025; HB 864 shifted 2024-2026 cycle toward GHG metrics.)"),
    prov_row("x_eers", "ME", "historical_correction_and_update", 2019, 2020, 1.5,
             "Efficiency Maine Triennial Plan IV (2020-2022), Plan V (2023-2025), Plan VI (FY2026-2028)",
             URL_U2501,
             "B&W left ME at 2.4% in 2020; ACEEE 2020 App D reports Triennial Plan IV (2020-2022) = 1.25% gross (1.0% net). Triennial Plan V (2023-2025) = 1.5% gross (1.2% net u2501; 1.50% ACEEE 2025 Scorecard); Triennial Plan VI (FY26-28) expands electric savings +9% -> 1.5% (2023-2026)."),
    prov_row("x_eers", "MI", "expansion", 2023, 2026, 1.5,
             "Public Act 229 of 2023 (SB 273, signed Nov 2023)",
             URL_U2501,
             "PA 229 raises Michigan's mandatory electric Energy Waste Reduction target from 1.0% (2012-2025) to 1.5% starting in 2026 (with financial incentives up to 2.0%; gas 0.75% -> 0.875%). Verified in u2501 p.16 and ACEEE 2025 Scorecard (1.50%)."),
    prov_row("x_eers", "MN", "expansion", 2021, 2022, 1.75,
             "Energy Conservation and Optimization (ECO) Act (2021)",
             URL_U2501,
             "Consistent gross statutory basis matching B&W 2010-2020 (1.5%): ECO Act (2021) raised mandatory electric IOU savings target from 1.5% to 1.75% gross (overarching statewide goal 2.5%) starting 2022. (Note: ACEEE net-adjusted tables show 1.2% in 2020, 1.3% in 2022, 1.40% in 2025 [1.75%*0.8]; using gross avoids fake decline from ACEEE's 2020 gross->net methodology switch.)"),
    prov_row("x_eers", "NH", "update", 2022, 2022, 0.94,
             "HB 549 (Feb 2022); NHPUC Order No. 26,621 (Apr 29, 2022); 2024-2026 Statewide EE Plan (2023)",
             URL_U2501,
             "2021 continued 2020 1.3% structure preliminarily (NHPUC Order 26,553 briefly rejected 2021-23 plan in Nov 2021, causing ACEEE 2022 omission). HB 549 (Feb 2022) restored SBC funding; Order 26,621 set 0.84% (2022) & 0.78% (2023); 2024-2026 Plan sets 0.95% (2024-2025) & 0.94% (2026) (u2501 p.17; 1.00% rounded in ACEEE 2025)."),
    prov_row("x_eers", "NJ", "expansion", 2023, 2025, 2.0,
             "NJBPU Oct 2023 Order (Triennium 2: Jan 2025 - June 2027); Clean Energy Act (2018)",
             URL_SC25,
             "NJBPU June 2020 Order averaged 1.6% (2020-2024). NJBPU Oct 2023 Order for Triennium 2 established electric savings targets of 1.66% (2025) and 2.0% (2026-2027) (avg 1.89%/1.90% in ACEEE 2025 Scorecard p.40)."),
    prov_row("x_eers", "OR", "update", 2022, 2022, 1.4,
             "Energy Trust of Oregon 2022-2025 Strategic/Action Plans (SB 1547)",
             URL_U2501,
             "Consistent gross basis matching B&W 2015-2020 (1.3%): u2501 Table 1 (p.18) reports ETO gross incremental electric targets average ~1.4% for 2022-2025 (ACEEE 2025 net-adjusted = 1.10%). Maintained 1.4% (2022-2026)."),
    prov_row("x_eers", "PA", "update", 2020, 2021, 0.45,
             "Act 129 Phase IV Order (Docket M-2020-3015228, June 2020); Phase V Final Order (Docket M-2025-3052826, June 18, 2025)",
             URL_SC25,
             "Act 129 Phase IV (June 2021-May 2026) lowered annual incremental electric target from 0.8% (Phases I-III) to 0.6%/yr (ACEEE 2020-2025 & u2501). Phase V Final Implementation Order (June 18, 2025, eff. June 1, 2026-May 31, 2031) sets 3,299,104 MWh (2.25% cumulative / 5 yrs = 0.45%/yr) under 2% revenue cost cap."),
    prov_row("x_eers", "RI", "historical_correction_and_update", 2018, 2018, 1.3,
             "RI PUC Docket 4443 (2018-2020/21); 2022-2023 & 2024-2026 EE Procurement Plans",
             URL_U2501,
             "B&W left RI at 2.6% in 2018-2020; Docket 4443 averaged 2.5% (2018-2021, ACEEE 2019-2020). 2022-2023 dropped to 1.9% (ACEEE 2022) and 2024-2026 Plan to 1.3% (1.29%, u2501 & ACEEE 2025) as LED lighting baselines matured and programs pivoted to electrification."),
    prov_row("x_eers", "VT", "historical_correction_and_update", 2018, 2018, 1.2,
             "Efficiency Vermont 2018-2020, 2021-2023 & 2024-2026 Demand Resource Plans (EEU-2016-03)",
             URL_U2501,
             "B&W left VT at 2.1% in 2018-2020; 2018-2020 and 2021-2023 DRPs targeted 2.4% (ACEEE 2019-2020 & database.aceee.org). 2024-2026 DRP targets 204,000 MWh (~1.24%/yr, u2501 & ACEEE 2025 = 1.2%) alongside Tier III fossil fuel/electrification mandates."),
    prov_row("x_eers", "WA", "historical_correction_and_update", 2019, 2019, 0.8,
             "Energy Independence Act (I-937); Clean Energy Transformation Act (CETA, 2019); UTC 2024-2025 & 2026-2027 Biennial Conservation Plans",
             URL_U2501,
             "B&W left WA at 1.5% in 2019-2020; ACEEE 2019, 2020, and 2022 Scorecards report 0.9% (2019-2023). ACEEE u2501 (Jan 2025) reports 0.8% for 2024-2026 (UTC biennial conservation targets continue for PSE, Avista, PacifiCorp through 2026-2027; ACEEE 2025 Table 13 prints N/A with full 3/3 points)."),
    prov_row("x_eers", "WI", "historical_correction", 2019, 2019, 0.7,
             "PSCW Focus on Energy Quadrennial Plans III (2019-2022) & IV (Nov 2022, 2023-2026)",
             URL_EERS_DB,
             "B&W left WI at 0.8% in 2019-2020; ACEEE 2019-2022 Scorecards report 0.7% (Quad III). Quad IV (2023-2026) sets 0.70% gross / 0.50% net (database.aceee.org June 2024; ACEEE 2025 net=0.50%). Consistent gross series = 0.7% (2019-2026)."),

    # --- w_low_income_ee_21 ---
    prov_row("w_low_income_ee_21", "IA", "historical_correction", 2018, 2020, 1,
             "ACEEE 2020 State Energy Efficiency Scorecard Table 21 (post-SF 2311 budget drop)",
             URL_SC20,
             "B&W BUG in 2020: B&W carried IA=2 from 2019 into 2020, but ACEEE 2020 Scorecard Table 21 (p.75) explicitly scored IA=0.5 (w_low_income_ee_21=1) after SF 2311 reduced Iowa low-income spending from $13/resident (2019) to $6.23/resident (2020) with no spending mandate (CE=Yes only). Verified 1 in 2022 ($6.35) and 2025 ($6)."),
    prov_row("w_low_income_ee_21", "AK", "scorecard_update", 2022, 2022, 1,
             "ACEEE 2022 & 2025 State Energy Efficiency Scorecards Tables 17-18",
             URL_SC25,
             "Alaska state-funded AHFC weatherization spending fell from $23.04/eligible resident (2020 Scorecard) to $8.58 (2022) and $9 (2025), with no statutory utility mandate or C/E exception. Under B&W's exact rubric ($6.50-$12.99 = 1), AK drops 2->1 in 2022 and 2025 (2021, 2023, 2024, 2026 = NA)."),
    prov_row("w_low_income_ee_21", "CO", "scorecard_update", 2021, 2022, 2,
             "SB 21-264 / HB 21-1238 (2021); ACEEE 2022 & 2025 Scorecards Tables 17-18",
             URL_SC25,
             "Colorado enacted statutory low-income DSM spending requirements (25% of gas DSM expenditures for income-qualified households) alongside existing C/E NEB adder (Req=Yes & CE=Yes). Under B&W's exact rubric, CO rises 1->2 in 2022 ($10.09) and 2025 ($8)."),
    prov_row("w_low_income_ee_21", "NJ", "scorecard_update", 2022, 2022, 2,
             "ACEEE 2022 & 2025 State Energy Efficiency Scorecards Tables 17-18",
             URL_SC25,
             "In 2022 Scorecard, NJ had Req=No, CE=Yes, spending=$12.87/resident (just below $13 threshold -> 1). By 2025 Scorecard, NJ added minimum low-income requirements (Req=Yes, CE=Yes) and surged spending to $38/resident -> returns to 2 in 2025."),
    prov_row("w_low_income_ee_21", "WA", "scorecard_update", 2025, 2025, 2,
             "CETA / HB 1257 equity provisions; ACEEE 2025 Scorecard Tables 17-18",
             URL_SC25,
             "In 2022 Scorecard, WA had Req=No, CE=Yes, spending=$12.59/resident (-> 1). In 2025 Scorecard Table 18, WA added minimum low-income investment requirement (Req=Yes & CE=Yes, spending=$12) -> rises 1->2 in 2025."),
    prov_row("w_low_income_ee_21", "GA", "scorecard_update", 2025, 2025, 0,
             "ACEEE 2025 State Energy Efficiency Scorecard Tables 17-18",
             URL_SC25,
             "In 2020 & 2022 Scorecards, GA was credited with special low-income C/E exception (1). In 2025 Scorecard Table 18, GA has Req=No, CE=No, spending=$3/resident (<$6.50) -> drops 1->0 in 2025."),
    prov_row("w_low_income_ee_21", "MS", "scorecard_update", 2025, 2025, 0,
             "ACEEE 2025 State Energy Efficiency Scorecard Tables 17-18",
             URL_SC25,
             "In 2020 & 2022 Scorecards, MS was credited with special low-income C/E exception (1). In 2025 Scorecard Table 18, MS has Req=No, CE=No, spending=$0 -> drops 1->0 in 2025."),
    prov_row("w_low_income_ee_21", "NC", "scorecard_update", 2025, 2025, 0,
             "ACEEE 2025 State Energy Efficiency Scorecard Tables 17-18",
             URL_SC25,
             "In 2020 & 2022 Scorecards, NC was credited with special low-income C/E exception (1). In 2025 Scorecard Table 18, NC has Req=No, CE=No, spending=$0 -> drops 1->0 in 2025."),
    prov_row("w_low_income_ee_21", "WV", "scorecard_update", 2025, 2025, 1,
             "ACEEE 2025 State Energy Efficiency Scorecard Tables 17-18",
             URL_SC25,
             "In 2017-2022 Scorecards, WV=0. In 2025 Scorecard Table 18, ACEEE awarded WV Partial Credit (0.5 pts) for low-income C/E screening provisions (spending=$3/resident) -> rises 0->1 in 2025."),

    # --- w4_electric_decoupling_21 ---
    prov_row("w4_electric_decoupling_21", "DC", "historical_addition", 2009, 2009, 3,
             "DC PSC Formal Case No. 1053, Order No. 15556 (Sept 2009, Pepco Bill Stabilization Adjustment)",
             URL_UBM_DB,
             "DC omitted (NA) in B&W (n=50). Pepco BSA full electric revenue decoupling approved Sept 2009 and remains active through 2026 (verified in ACEEE 2014-2025 Scorecards). Added DC=0 (1998-2008), 3 (2009-2026)."),
    prov_row("w4_electric_decoupling_21", "AL", "historical_correction", 1982, 1998, 0,
             "APSC Rate RSE (general ROE formula rate, not EE adjustment)",
             URL_SC25,
             "B&W coded AL=2 (1990-2020) based on Alabama Power Rate RSE. ACEEE dropped Rate RSE permanently starting in 2017 Scorecard (0 in 2017-2025) because Rate RSE is a general ROE formula rate, not an EE lost-revenue adjustment or decoupling mechanism. Corrected AL=0 (1998-2026)."),
    prov_row("w4_electric_decoupling_21", "FL", "historical_correction", 2008, 2008, 0,
             "Fla. Stat. §§ 366.82(8)-(9) (unused statutory authorization)",
             URL_UBM_DB,
             "B&W coded FL=1 (2008-2020), but database.aceee.org confirms no FL utility has ever requested or received the ROE bonus; ACEEE 2014-2025 Scorecards all code FL=0. Corrected FL=0 (1998-2026)."),
    prov_row("w4_electric_decoupling_21", "IL", "historical_correction_and_enactment", 2021, 2024, 3,
             "FEJA P.A. 99-0906 (Dec 2016, eff. 2018 PI); CEJA P.A. 102-0662 (Sept 2021) MYRP revenue decoupling (eff. 2024)",
             URL_SC25,
             "B&W miscoded ComEd/Ameren AMI formula rates (220 ILCS 5/16-108.5) as LRAM=2 in 2016-2020; ACEEE 2014-2016=0 and 2017-2022=1 (FEJA performance incentives only). Corrected to 0 (2016), 1 (2017-2023), then 3 (2024-2026) as CEJA Multi-Year Rate Plans with revenue decoupling/reconciliation took effect (ACEEE 2025 = Decoupling)."),
    prov_row("w4_electric_decoupling_21", "IN", "historical_correction", 2009, 2009, 2,
             "IURC DSM Orders (2009/2010) & Ind. Code § 8-1-8.5-9/-10 (LRAM for all 5 electric IOUs)",
             URL_UBM_DB,
             "B&W coded IN=1 (PI only) 2009-2020, missing that all 5 Indiana electric IOUs (Duke, I&M, IPL/AES, NIPSCO, Vectren) operate under IURC-approved LRAM (2). Verified in every ACEEE Scorecard 2014-2025. Corrected IN=2 (2009-2026)."),
    prov_row("w4_electric_decoupling_21", "ME", "historical_correction", 2014, 2014, 3,
             "MPUC Docket No. 2013-00168 (2014 CMP rate case decoupling order)",
             URL_UBM_DB,
             "Verified CMP 1991-1993 ERAM termination (1994:0). However, B&W coded ME=3 starting 2009 — 5 years too early! database.aceee.org confirms CMP was not granted decoupling until its 2014 rate case (Docket 2013-00168; ACEEE 2014=0, 2015-2025=3). Corrected 2009-2013 to 0; 2014-2026=3."),
    prov_row("w4_electric_decoupling_21", "MI", "historical_correction_and_repeal", 2012, 2012, 1,
             "PA 295 (2008); ABATE v. MPSC (MI Ct. App., April 10, 2012); PA 341/342 (2016, MCL 460.6a(12))",
             URL_UBM_DB,
             "MAJOR B&W BUG: Consumers (U-15768) & DTE (U-15751) had electric decoupling 2009-2011 until MI Court of Appeals overturned it Apr 10, 2012. B&W missed 2009-11 decoupling AND coded 3 from 2016-2020, even though PA 341 (2016) restricts electric decoupling to utilities <200,000 customers (barring DTE & Consumers ~90% of load). Corrected to 3 (2009-2011), 1 (PI only, 2012-2026; noting ACEEE 2014-2022=1 and flagging ACEEE 2025 Table 15 small-utility anomaly)."),
    prov_row("w4_electric_decoupling_21", "MN", "historical_correction", 2015, 2015, 3,
             "MN PUC Docket No. E002/GR-13-868 (May 2015 order approving Xcel Energy electric decoupling)",
             URL_UBM_DB,
             "Minn. Stat. § 216B.2412 (2007) merely authorized voluntary decoupling pilots; no electric utility implemented decoupling until Xcel Energy's May 2015 order (ACEEE 2014=1, 2015-2025=3). Corrected 2007-2014 from 3 to 1 (shared benefit PI since 1999); 2015-2026=3."),
    prov_row("w4_electric_decoupling_21", "MS", "historical_correction", 2013, 2013, 2,
             "MPSC Rule 29 Quick Start (2013) & Revised Rule 29 (Docket 2018-AD-064, Nov 22, 2019)",
             URL_UBM_DB,
             "B&W coded MS=0 (2013-2018) and 1 (PI, 2019-2020). database.aceee.org explicitly states MS has NO performance incentives; Rule 29 provides LRAM/LCFC (2) since 2013 (verified in every ACEEE Scorecard 2014-2025). Corrected MS=2 (2013-2026)."),
    prov_row("w4_electric_decoupling_21", "MT", "historical_correction", 2015, 2016, 0,
             "MT PSC Order No. 73571, Docket No. D2014.6.53 (eff. Dec 1, 2015 denying NorthWestern LRAM)",
             URL_UBM_DB,
             "B&W coded MT=1 (2013-2020). NorthWestern Energy had LRAM (2) until denied eff. Dec 1, 2015; MT Code 69-3-712 PI has never been approved; 2019 FCRM pilot was never implemented (ACEEE 2022 fn e; ACEEE 2016-2025=0). Corrected to 2 (2013-2015), 0 (2016-2026)."),
    prov_row("w4_electric_decoupling_21", "NC", "enactment", 2021, 2023, 3,
             "HB 951 (Oct 2021); NCUC PBR Orders for Duke Energy Progress (2023, E-2) & Duke Energy Carolinas (eff. Jan 2024, E-7 Sub 1276)",
             URL_SC25,
             "NC transitioned from LRAM/shared savings (2) to residential electric revenue decoupling (3) under HB 951 PBR orders for DEP (2023) and DEC (Jan 2024). Explicitly highlighted in ACEEE 2025 Scorecard p.44 as the newest electric decoupling state. Upgraded 2->3 in 2023-2026."),
    prov_row("w4_electric_decoupling_21", "NH", "enactment", 2020, 2021, 3,
             "NHPUC Order No. 26,433 (Docket DE 19-057, Dec 15, 2020, Eversource); Unitil (DE 21-030)",
             URL_SC22,
             "NH transitioned electric utilities from LBR/LRAM (2, 2017-2020) to full revenue decoupling (3) starting 2021 (Eversource, Unitil, Liberty). Verified in ACEEE 2022 & 2025 Scorecards and database.aceee.org (Nov 2024)."),
    prov_row("w4_electric_decoupling_21", "NJ", "historical_correction", 2020, 2020, 3,
             "Clean Energy Act (2018); NJBPU June 2020 Order establishing electric CIP / LRAM framework",
             URL_SC20,
             "B&W coded NJ=1 (2015-2017) and 3 (2018-2019), but ACEEE 2015-2019 Scorecards all score NJ electric=0 (no PI, LRAM, or decoupling). NJBPU June 2020 Order created CIP (weather-normalized symmetrical limited decoupling for PSE&G/ACE/RECO) & LRAM. Corrected 2015-2019 to 0; retained 3 for 2020-2026 (noting ACEEE 2025 reclassified CIP to LRAM=2 despite no NJ repeal)."),
    prov_row("w4_electric_decoupling_21", "NM", "historical_correction", 2022, 2019, 1,
             "HB 291 (2019 enabling language); NMPRC unanimous Order (April 2022) rejecting PNM decoupling",
             URL_UBM_DB,
             "B&W coded NM=3 (2019-2020) based on HB 291 enabling language (initially credited by ACEEE 2019-2022). In April 2022 NMPRC unanimously rejected PNM's decoupling request; database.aceee.org (Nov 2024) confirms no NM utility has decoupling/LRAM, and ACEEE 2025 corrected NM to 1 (PI only). Corrected 2019-2026 to 1."),
    prov_row("w4_electric_decoupling_21", "NV", "historical_correction", 2009, 2009, 2,
             "SB 358 (2009); PUCN May 2011 Order & Docket 14-10018 (2016 multiplier LRAM)",
             URL_UBM_DB,
             "MAJOR B&W BUG: B&W coded NV electric=3 (decoupled) 2009-2020. NV Energy has ONLY ever had an LRAM (lost revenue balancing account 2010/11, multiplier LRAM 2016), NEVER full electric decoupling. Verified in every ACEEE Scorecard 2014-2025. Corrected NV=2 (2009-2026)."),
    prov_row("w4_electric_decoupling_21", "OH", "repeal", 2021, 2021, 0,
             "HB 128 (signed March 2021 repealing HB 6 FirstEnergy CSR decoupling); HB 6 (2019 ending EE/LRAM after 2020)",
             URL_SC22,
             "HB 128 repealed FirstEnergy's HB 6 decoupling mechanism and PUCO ordered $27.5M refunds; HB 6 ended EE programs/LRAM after Dec 2020. ACEEE 2022 & 2025 Scorecards both score OH electric=0. Drops 3->0 in 2021-2026."),
    prov_row("w4_electric_decoupling_21", "OR", "repeal", 2022, 2023, 0,
             "OPUC 2022 General Rate Case Settlement Order (eff. May 9, 2022; PGE Schedule 123 deferrals ended Dec 31, 2022)",
             URL_SC25,
             "OPUC eliminated Portland General Electric's Schedule 123 Sales Normalization Adjustment (electric revenue decoupling) effective May 9, 2022, with final deferrals ceasing Dec 31, 2022. Verified in ACEEE 2025 Scorecard (OR electric=- -> 0). Drops 3->0 starting 2023."),
    prov_row("w4_electric_decoupling_21", "PA", "historical_correction", 2018, 2018, 0,
             "Act 58 (2018) & PUC Policy Statement Docket M-2015-2518883 (enabling authority only; zero adoption)",
             URL_UBM_DB,
             "MAJOR B&W BUG: B&W coded PA=3 (2018-2020) for Act 58 enabling authority. database.aceee.org (Nov 2024) & every ACEEE Scorecard 2014-2025 explicitly confirm 'No utilities have adopted revenue decoupling or other alternative ratemaking mechanisms under this rule.' Corrected PA=0 (1998-2026)."),
    prov_row("w4_electric_decoupling_21", "WA", "historical_correction", 2014, 2014, 3,
             "WUTC Orders: PSE (UE-121697, eff. July 2014); Avista (UE-140188, Nov 2014); PacifiCorp (UE-152253, Sept 2016)",
             URL_UBM_DB,
             "B&W coded WA electric=3 from 2007 (conflating 2007 Cascade/Avista gas decoupling pilots with electric). WA electric decoupling resumed in July 2014 (PSE & Avista). Corrected 2007-2013 to 0; 2014-2026=3."),
    prov_row("w4_electric_decoupling_21", "WI", "historical_correction_and_repeal", 2013, 2014, 1,
             "PSCW termination of WPS/MGE electric decoupling pilots (lapsed 2013); SEERA/Focus on Energy PI",
             URL_SC14,
             "MAJOR B&W BUG: B&W left WI electric=3 through 2020, missing that PSCW allowed electric decoupling pilot to lapse in 2013 (ACEEE 2014 Scorecard p.51 explicitly notes WI ended contributions in 2013; ACEEE 2014-2025 = PI only = 1). Corrected 2014-2026 to 1."),
    prov_row("w4_electric_decoupling_21", "WV", "enactment", 2024, 2024, 1,
             "WV PSC Appalachian Power / Wheeling Power EE performance incentive (ACEEE 2025 Scorecard Table 15)",
             URL_SC25,
             "ACEEE 2014-2022 Scorecards coded WV=0; ACEEE 2025 Scorecard Table 15 credits WV with electric performance incentive (Yes -> 1). Upgraded 0->1 starting 2024."),
    prov_row("w4_electric_decoupling_21", "DE", "verified_no_change_audit_flag", "NA", "NA", 0,
             "DE PSC Dockets 09-276T (on hold since 2011), 20-0149, 22-0897, 25-1555 (no decoupling approved)",
             URL_UBM_DB,
             "AUDIT FLAG: ACEEE 2025 Scorecard Table 15 printed DE='Decoupling' without narrative explanation, contradicting database.aceee.org (reviewed Nov 2024: Docket 09-276T on hold since 2011) and Delaware PSC rate cases 20-0149, 22-0897, and 25-1555 (no operational BSA/decoupling approved in DE; likely conflated with Delmarva MD). Retained DE=0 (1998-2026)."),

    # --- w4_gas_decoupling_21 ---
    prov_row("w4_gas_decoupling_21", "DC", "historical_addition", 2008, 2011, 1,
             "Clean and Affordable Energy Act (2008) DCSEU performance contract (2011+); Washington Gas decoupling rejected (FC 1137 Order 19236)",
             URL_UBM_DB,
             "DC omitted (NA) in B&W (n=50). Washington Gas decoupling was denied by DC PSC; DCSEU has statutory performance-based incentives for natural gas savings since 2011 launch (verified in every ACEEE Scorecard 2014-2025 = PI only = 1). Added DC=0 (1998-2010), 1 (2011-2026)."),
    prov_row("w4_gas_decoupling_21", "AL", "historical_correction", 1982, 1998, 0,
             "APSC Rate RSE (general ROE formula rate, not EE adjustment)",
             URL_SC25,
             "B&W coded AL gas=2 (1990-2020) for Alabama Gas Rate RSE. ACEEE dropped Rate RSE permanently from 2017-2025 (0). Corrected AL=0 (1998-2026)."),
    prov_row("w4_gas_decoupling_21", "AR", "historical_correction", 2007, 2007, 2,
             "APSC 2007 gas BDA decoupling dockets (07-016-U, 2008-2012/13); Order No. 14 Docket 08-137-U (Dec 2010 LCFC/LRAM)",
             URL_UBM_DB,
             "MAJOR B&W BUG: B&W coded AR gas backwards (2 in 2007-10, 1 in 2011-12, 3 in 2013-20)! Gas utilities had BDA decoupling (3) from 2007 until expiration by 2013, and LRAM/LCFC (2) thereafter. Every ACEEE Scorecard 2014-2025 codes AR gas=LRAM (2). Corrected to 3 (2007-2012), 2 (2013-2026)."),
    prov_row("w4_gas_decoupling_21", "CA", "historical_correction", 1978, 1998, 3,
             "CPUC SAM (D.88835, 1978) & 1994 Global Settlement (D.94-07-064); AB 1890 (1996) was electric-only",
             URL_UBM_DB,
             "HISTORICAL BUG: B&W copied CA electric ERAM 1996-2000 hiatus onto natural gas (0 in 1998-2000). AB 1890 (1996) restructured electricity ONLY; California gas decoupling/margin balancing accounts were NOT suspended in 1996-2000. Corrected CA gas=3 continuously (1998-2026)."),
    prov_row("w4_gas_decoupling_21", "IA", "historical_correction", 2006, 2006, 0,
             "IUB Docket No. NOI-06-1 (Dec 18, 2006 inquiry only; zero utilities adopted)",
             URL_UBM_DB,
             "B&W coded IA gas=2 (2006-2020) from IUB NOI-06-1 inquiry. database.aceee.org & every ACEEE Scorecard 2014-2025 confirm no Iowa gas utility adopted decoupling or LRAM. Corrected IA=0 (1998-2026)."),
    prov_row("w4_gas_decoupling_21", "IN", "historical_correction", 2006, 2006, 3,
             "IURC Cause Nos. 42943 & 43046 (Dec 1, 2006, Vectren Gas decoupling); Cause No. 42767 (Citizens Gas)",
             URL_SC25,
             "MAJOR B&W BUG: B&W coded IN gas=0 for ALL years 1990-2020! IURC approved full natural gas revenue decoupling for Vectren Indiana Gas & Southern Indiana Gas on Dec 1, 2006 and Citizens Gas in 2006/2007. Verified in every ACEEE Scorecard 2014-2025 (=Decoupling). Corrected IN gas=3 (2006-2026)."),
    prov_row("w4_gas_decoupling_21", "KS", "historical_correction", 2008, 2007, 0,
             "KCC Docket No. 08-GIMX-441-GIV (no gas decoupling/LRAM/PI approved)",
             URL_UBM_DB,
             "B&W coded KS gas=1 (2007-2020), but KCC merely agreed to consider proposals and approved none for gas utilities. Every ACEEE Scorecard 2014-2025 codes KS gas=0. Corrected KS=0 (1998-2026)."),
    prov_row("w4_gas_decoupling_21", "ME", "enactment", 2024, 2024, 1,
             "Efficiency Maine natural gas performance incentives (ACEEE 2025 Scorecard Table 15)",
             URL_SC25,
             "ACEEE 2014-2022 Scorecards coded ME gas=0; ACEEE 2025 Scorecard Table 15 credits ME with natural gas performance incentives (Yes -> 1). Upgraded 0->1 starting 2024."),
    prov_row("w4_gas_decoupling_21", "MO", "enactment", 2024, 2024, 1,
             "Missouri natural gas EE performance incentives (ACEEE 2025 Scorecard Table 15)",
             URL_SC25,
             "ACEEE 2015-2022 Scorecards coded MO gas=0; ACEEE 2025 Scorecard Table 15 credits MO with natural gas performance incentives (Yes -> 1). Upgraded 0->1 starting 2024."),
    prov_row("w4_gas_decoupling_21", "MS", "historical_correction", 2013, 2013, 2,
             "MPSC Rule 29 Quick Start (2013) & Revised Rule 29 (Docket 2018-AD-064, Nov 2019)",
             URL_UBM_DB,
             "B&W coded MS gas=0 (2013-2018) and 1 (PI, 2019-2020). Rule 29 provides LRAM/LCFC (2) with NO performance incentives; verified in every ACEEE Scorecard 2014-2025. Corrected MS=2 (2013-2026)."),
    prov_row("w4_gas_decoupling_21", "MT", "historical_correction", 2017, 2017, 0,
             "MT PSC Docket No. D2017.1.7 (denying MDU natural gas LRAM in 2017)",
             URL_UBM_DB,
             "B&W coded MT gas=1 (2013-2020). MDU had gas LRAM (2) until PSC denied it in 2017 (Docket D2017.1.7); no gas PI ever approved (ACEEE 2016-2025=0). Corrected to 2 (2013-2016), 0 (2017-2026)."),
    prov_row("w4_gas_decoupling_21", "OH", "historical_correction_and_repeal", 2019, 2021, 0,
             "PUCO SFV gas rate designs (2008+); HB 6 (2019) termination of EE incentives after 2020",
             URL_SC22,
             "B&W coded OH gas=2 (2008-2020), but Ohio gas utilities use straight-fixed-variable (SFV, excluded by ACEEE) and had gas PI only (1 in ACEEE 2015-2020), which ended after 2020 under HB 6 (0 in ACEEE 2022 & 2025). Corrected to 1 (2008-2020), 0 (2021-2026)."),
    prov_row("w4_gas_decoupling_21", "OK", "historical_correction", 2009, 2009, 3,
             "OCC Cause No. PUD 200800348 (2009, Oklahoma Natural Gas PBRC mechanism)",
             URL_SC25,
             "B&W coded OK gas=2 (2008-2020), whereas every ACEEE Scorecard 2014-2025 classifies ONG's PBRC (approved 2009) as gas decoupling (3). Corrected to 0 (2008), 3 (2009-2026)."),
    prov_row("w4_gas_decoupling_21", "PA", "historical_correction", 2018, 2018, 0,
             "Act 58 (2018) & PUC Policy Statement M-2015-2518883 (enabling authority only; zero adoption)",
             URL_UBM_DB,
             "MAJOR B&W BUG: B&W coded PA gas=3 (2018-2020). database.aceee.org (Nov 2024) & every ACEEE Scorecard 2014-2025 confirm zero PA gas utilities have adopted decoupling. Corrected PA=0 (1998-2026)."),
    prov_row("w4_gas_decoupling_21", "SC", "update", 2024, 2024, 2,
             "Dominion Energy SC natural gas LRAM (ACEEE 2025 Scorecard Table 15)",
             URL_SC25,
             "Retained B&W SC gas=1 (2010-2023; note ACEEE 2014-2022 coded 0); upgraded 1->2 (2024-2026) as ACEEE 2025 Scorecard Table 15 credits SC natural gas LRAM & PI."),
    prov_row("w4_gas_decoupling_21", "TN", "historical_correction", 2010, 2010, 3,
             "TRA Docket No. 09-00183 (2010, Chattanooga Gas Alignment and Usage Adjustment / AUA)",
             URL_UBM_DB,
             "B&W coded TN gas=2 (2010-2020), whereas database.aceee.org (Nov 2024) & ACEEE 2015-2022 Scorecards classify Chattanooga Gas's revenue-per-customer AUA as gas decoupling (3) and confirm it remains in effect (retained 3 through 2026; flagging ACEEE 2025 Table 15 omission as reclassification, not repeal)."),
    prov_row("w4_gas_decoupling_21", "UT", "historical_correction", 2006, 2006, 3,
             "UT PSC Docket No. 05-057-T01 (Oct 5, 2006 pilot; June 3, 2010 permanent, Questar/Dominion CET)",
             URL_UBM_DB,
             "B&W coded UT gas=2 starting 2010. Questar Gas / Dominion Energy Utah Conservation Enabling Tariff (CET) is full revenue-per-customer decoupling (3) since Oct 5, 2006 pilot (permanent June 2010). Verified in every ACEEE Scorecard 2014-2025. Corrected UT=3 (2006-2026)."),
    prov_row("w4_gas_decoupling_21", "WI", "historical_correction_and_repeal", 2014, 2015, 1,
             "PSCW termination of gas decoupling pilots (ended 2014); SEERA/Focus on Energy PI",
             URL_SC15,
             "MAJOR B&W BUG: B&W left WI gas=3 through 2020, missing that WI gas decoupling ended in 2014 (ACEEE 2014=3, ACEEE 2015-2025 = PI only = 1). Corrected 2015-2026 to 1."),
    prov_row("w4_gas_decoupling_21", "WY", "historical_correction", 2009, 2009, 3,
             "WY PSC Docket No. 30010-94-GR-8 (May 2009, Questar Gas decoupling pilot eff. July 1, 2009)",
             URL_UBM_DB,
             "B&W started WY gas decoupling in 2012 (permanent conversion), missing the July 1, 2009 Questar Gas pilot launch (which remained continuously in effect). Corrected 2009-2011 from 0 to 3; 2009-2026=3."),
    prov_row("w4_gas_decoupling_21", "DE", "verified_no_change_audit_flag", "NA", "NA", 0,
             "DE PSC Docket 09-277T (on hold); Chesapeake Utilities Docket 24-0906 (June 18, 2025 order deferred WNM)",
             URL_UBM_DB,
             "AUDIT FLAG: ACEEE 2025 Scorecard Table 15 printed DE gas='Decoupling', contradicting database.aceee.org (Nov 2024) and DE PSC Docket 24-0906 (June 2025 order explicitly deferred Chesapeake Utilities' weather normalization proposal). Retained DE=0 (1998-2026)."),
    prov_row("w4_gas_decoupling_21", "GA", "verified_no_change_audit_flag", "NA", "NA", 3,
             "GPSC Atlanta Gas Light GRAM / fixed-cost recovery (active through 2026; no repeal)",
             URL_SC22,
             "AUDIT FLAG: Retained B&W & ACEEE 2015-2022 GA gas=3 through 2026 because GPSC did NOT repeal AGL's GRAM/rate mechanism (flagging ACEEE 2025 Table 15 drop to '-' as SFV reclassification rather than policy repeal)."),
]

with open(OUT_PROV, "w", newline="", encoding="utf-8") as f:
    w = csv.writer(f)
    w.writerow(["variable","abb","change_type","year_enacted","year_effective","old_val_bw_2020","new_val",
                "val_2021","val_2022","val_2023","val_2024","val_2025","val_2026","bill_or_order","source_url","notes"])
    w.writerows(prov_rows)
print(f"Wrote {OUT_PROV}: {len(prov_rows)} rows")

# ==============================================================================
# WRITE VALIDATION SUMMARY CSV
# ==============================================================================
val_rows = [
    [
        "w_ee_21",
        "https://www.c2es.org/document/energy-efficiency-standards-and-targets/",
        "404 Not Found (legacy C2ES map URL retired; ACEEE EERS database https://database.aceee.org/state/energy-efficiency-resource-standards 200 OK)",
        "AUDITED_AND_EXTENDED_WITH_CORRECTIONS",
        "1) DC completely omitted (NA) in B&W (n=50); added DC=0 (1998-2007), 2 (2008-2026) under Clean and Affordable Energy Act of 2008 (D.C. Law 17-250) & Clean Energy DC Omnibus Act (2018). 2) Three mandatory EERS states were miscoded as voluntary (1) in B&W despite B&W coding positive binding targets in x_eers: VT (2000-2020: 1->2, 30 V.S.A. § 209 all cost-effective mandate), OR (2009-2020: 1->2, OPUC ETO mandatory IRP goals & SB 1547), and NV (2005-2020: 1->2, mandatory RPS/EERS AB 3/SB 358 & standalone SB 150 2017). 3) HI miscoded 0 in 2004-2008 despite Act 95 (2004) combined RPS/EERS & B&W coding HI x_eers=1.0% in 2004-2009 (corrected 2004-2008: 0->2). 4) Confirmed B&W pre-2021 transitions: IN 2014 SEA 340 repeal (2015:0), NJ 2018 CEA (2018:2), VA 2020 VCEA (2020:2), and OH SB 221 (2008:2, active through Dec 2020 wind-down).",
        "Ordinal energy efficiency target: 0=none, 1=voluntary/unenforceable or non-binding capped goal, 2=mandatory EERS (including all cost-effective mandates & combined RPS/EERS). 2021-2026 changes: OH repealed EERS via HB 6 (enacted July 2019, PUCO wind-down ended Dec 31, 2020 -> 0 in 2021-2026); IA weakened via SF 2311 (2018) spending caps/opt-outs and dropped from ACEEE binding EERS list in u2501/2025 Scorecard while utilities still submit capped 5-yr plans under Iowa Code § 476.6 (-> 1 in 2024-2026); AZ ACC maintained mandatory 1.3% IRP targets 2021-2025 then voted 4-0 on July 8, 2026 to formally repeal Electric Energy Efficiency Standards (A.A.C. Title 14, Ch. 2, Art. 24 -> 0 in 2026). Louisiana LPSC briefly adopted Phase II TPA (Feb 2024) then cancelled contracts (Apr/May 2025) and adopted utility budget-cycle LEEP rules without binding % EERS (remains 0). In 2026: 26 mandatory jurisdictions (25 states + DC), 8 voluntary/capped states (AK, DE, FL, IA, MO, OK, SD, UT), 17 none.",
        "2026",
        "ACEEE 2025 State Energy Efficiency Scorecard (u2502: https://www.aceee.org/wp-content/uploads/2026/05/o-z/the_2025_state_scorecard.pdf); ACEEE Next-Generation EERS Update Jan 2025 (u2501: https://www.aceee.org/wp-content/uploads/2026/05/o-z/u2501.pdf); ACEEE State & Local Policy Database EERS (https://database.aceee.org/state/energy-efficiency-resource-standards); ACEEE 2014-2022 Scorecards (u1408-u2206); DSIRE EERS type=84 (https://programs.dsireusa.org/system/program?type=84); AZ ACC July 8, 2026 Final Repeal Decision; OH HB 6 (2019); IA SF 2311 (2018); LA LPSC Docket R-31106 (2024-2026)."
    ],
    [
        "x_eers",
        "ACEEE (no URL in B&W codebook)",
        "200 OK (ACEEE State Policy Database & 2014-2025 Scorecard PDFs live)",
        "AUDITED_AND_EXTENDED_WITH_MAJOR_CORRECTIONS",
        "1) 1998-1999 missing (NA) in B&W (series began 2000); verified no US state/DC had an operational EERS before 2000 (TX SB 7 enacted May 1999 was first in US, eff. 2000) -> filled 1998-1999=0 for all 51 jurisdictions. 2) MAJOR BUG - OH zeroed out for ALL years 2000-2020 despite SB 221 (2008) EERS & B&W coding OH w_ee_21=2; restored 0.3% (2009) to 1.0% (2014), 0.6% (2015-16 SB 310 freeze), 1.0% (2017-20), 0% (2021-26 HB 6 repeal). 3) MAJOR BUG - AR zeroed out for ALL years 2000-2020 despite APSC 2010 EERS & B&W coding AR w_ee_21=2; restored 0.25% (2011) to 1.2% (2020-26). 4) VA=0 in 2020 despite VCEA Apr 2020 & ACEEE 2020 Scorecard=1.2%; restored 1.2% (2020-25), 1.0% (2026 SCC PUR-2023-00227). 5) Stale 2018-2020 targets in B&W updated from ACEEE 2018-2020 Scorecards: NV (0.4->1.1% from 2018), NM (0.6->1.0% from 2019), TX (0.1->0.2% from 2018), CT (1.5->1.1% 2019-20), MA (2.9->2.7% 2019-20), ME (2.4->1.25% 2020), RI (2.6->2.5% 2018-20), VT (2.1->2.4% 2018-20), WA (1.5->0.9% 2019-20), WI (0.8->0.7% 2019-20). Note: NC combined REPS/EERS (no standalone EE floor; ACEEE 2014-20=0.4%, 2022=Combined, 2025=N/A) remains 0 matching B&W.",
        "Continuous annual incremental electric EERS savings target (% of retail sales). CRITICAL METHODOLOGICAL NOTES: (1) Gross-vs-Net consistency: B&W 2000-2020 used statutory/gross targets, whereas ACEEE 2020-2025 Scorecards applied net-to-gross discounts to gross-reporting states (MD, MN, ME, OR, WI, AZ, IL). To avoid fake rollbacks when states actually strengthened statutory targets (e.g. MN ECO Act 2021: 1.5->1.75% gross vs 1.4% net; MD CSNA 2022: 2.0->2.25% gross vs 1.7% net), this series maintains consistent statutory/gross targets and documents ACEEE net-adjusted equivalents in provenance. (2) GHG / Total System Benefit transition: CA CPUC D.21-05-031 & D.23-08-005 replaced kWh targets with dollar Total System Benefit starting 2024 -> coded NA (2024-2026) matching ACEEE u2501 & 2025 Table 13 ('N/A', 3/3 pts) to avoid a false repeal. MA (1.1% 2022-26), CT (0.7%), RI (1.3%), VT (1.2%) lower kWh % reflect beneficial electrification & GHG pivots rather than weakening. (3) Major 2021-2026 legislative changes: OH repealed 2021 (0%), IA dropped 2024 (0%), AZ repealed July 8, 2026 (0%), DC added 2022 (0.7%), MN raised 2022 (1.75%), IL raised 2022 (2.08%/2.05%), MD raised 2025 (2.25%), NJ raised 2025-26 (1.66%/2.0%), MI PA 229 raised 2026 (1.5%), PA Phase V 2026 (0.45%), NH HB 549 2022-26 (0.78-0.95%).",
        "2026",
        "ACEEE State Energy Efficiency Scorecards 2014-2025 (u1408, u1509, u1606, u1710, u1808, u1908, u2011, u2206, u2502); ACEEE Next-Generation EERS Update Jan 2025 (u2501); ACEEE State Policy Database EERS (https://database.aceee.org/state/energy-efficiency-resource-standards); MI PA 229 (2023); MN ECO Act (2021); IL CEJA (2021); MD CSNA (2022) & HB 864 (2024); NJ BPU Oct 2023 Order; PA PUC Phase V Order M-2025-3052826 (June 2025); NMPRC Final Order 24-00157-UT (June 2025); VA SCC PUR-2023-00227; AZ ACC July 8, 2026 Repeal; CA CPUC D.23-08-005."
    ],
    [
        "w_low_income_ee_21",
        "ACEEE (no URL in B&W codebook)",
        "200 OK (ACEEE State Energy Efficiency Scorecard PDFs 2017, 2018, 2019, 2020, 2022, 2025 live)",
        "AUDITED_AND_EXTENDED_EXACT_SCORECARD_YEARS_ONLY",
        "Exact 51-jurisdiction cell-by-cell audit against official ACEEE Scorecards 2017 (u1710 Table 22), 2018 (u1808 Table 21), 2019 (u1908 Table 20), and 2020 (u2011 Table 21): 0 discrepancies in 2017 (51/51 exact), 0 in 2018 (51/51 exact), 0 in 2019 (51/51 exact), and EXACTLY 1 discrepancy in 2020: IA coded 2 in B&W 2020, whereas ACEEE 2020 Scorecard Table 21 (p.75) explicitly scored IA=0.5 (w_low_income_ee_21=1) after SF 2311 cut Iowa low-income spending from $13/resident (2019) to $6.23/resident (2020) with no statutory mandate (corrected IA 2020: 2->1). DC was already included in B&W (2 in all years).",
        "Ordinal low-income EE program support using B&W's exact 2017-2020 ACEEE rubric: 0=none; 1=(minimum spending/savings requirement OR special low-income cost-effectiveness rules/exceptions OR spending >=$6.50/income-qualified resident); 2=(BOTH requirement AND C/E rules OR spending >=$13/income-qualified resident). SCORECARD CADENCE & STRICT NA RULE: ACEEE introduced low-income scoring in 2017, published annually 2017-2020, then shifted to periodic editions in 2022 (15th ed., u2206) and 2025 (16th ed., u2502); NO State Scorecard was published for 2021, 2023, 2024, or 2026. Although ACEEE split its point scale into separate spending (Table 17) and equity policy (Table 18) tables in 2022 and 2025, BOTH tables retain the exact three underlying inputs (spending per eligible resident, minimum requirement indicator, special C/E indicator), allowing exact, zero-distortion application of B&W's original 0/1/2 rule in 2022 and 2025. Years 1998-2016, 2021, 2023, 2024, and 2026 are strictly coded NA (no interpolation). 2020->2022 changes: AK 2->1, CO 1->2, NJ 2->1; 2022->2025 changes: NJ 1->2, WA 1->2, WV 0->1, GA 1->0, MS 1->0, NC 1->0.",
        "2025",
        "ACEEE 2017 Scorecard (u1710 Table 22); 2018 Scorecard (u1808 Table 21); 2019 Scorecard (u1908 Table 20); 2020 Scorecard (u2011 Table 21); 2022 Scorecard (u2206 Tables 17-18, 2021 spending & 2022 policies); 2025 Scorecard (u2502 Tables 17-18, 2023/2022 spending & 2025 policies: https://www.aceee.org/wp-content/uploads/2026/05/o-z/the_2025_state_scorecard.pdf); ACEEE Guidelines for Low-Income Programs (https://database.aceee.org/state/guidelines-low-income-programs)."
    ],
    [
        "w4_electric_decoupling_21",
        "https://www.c2es.org/document/decoupling-policies/",
        "404 Not Found (legacy C2ES map URL retired; ACEEE Utility Business Model database https://database.aceee.org/state/utility-business-model 200 OK)",
        "AUDITED_AND_EXTENDED_WITH_MAJOR_CORRECTIONS",
        "16 historical discrepancies caught against ACEEE 2014-2025 Scorecards & primary PUC dockets: 1) DC omitted (NA) in B&W -> added DC=0 (1998-2008), 3 (2009-2026, Pepco BSA Order 15556 Sept 2009). 2) PA miscoded 3 (2018-2020) from Act 58 enabling authority; zero utilities adopted -> 0. 3) WI missed 2013 decoupling pilot lapse (left 3 through 2020) -> 1 (PI only) 2014-2026. 4) MI missed 2009-2011 decoupling (Consumers/DTE) & April 10, 2012 Court of Appeals repeal, and miscoded PA 341 (2016) <200k-customer exception as statewide decoupling (3) -> 3 (2009-11), 1 (2012-26). 5) NV miscoded 3 (2009-2020); NV Energy has LRAM only -> 2. 6) IN miscoded 1 (2009-2020); all 5 IOUs have LRAM -> 2. 7) MS miscoded 0 (2013-18) & 1 (2019-20); Rule 29 is LRAM with no PI -> 2 (2013-26). 8) NM miscoded 3 (2019-20) from HB 291 enabling language rejected by PRC Apr 2022 -> 1. 9) IL miscoded formula rates as LRAM=2 (2016-20) -> 0 (2016), 1 (2017-23 FEJA PI). 10) ME started 2009 instead of CMP 2014 Docket 2013-00168 -> 0 (2009-13), 3 (2014-26). 11) WA started 2007 (gas pilots) instead of 2014 PSE/Avista electric decoupling -> 0 (2007-13), 3 (2014-26). 12) MN started 2007 (pilot law) instead of May 2015 Xcel order -> 1 (2007-14), 3 (2015-26). 13) AL Rate RSE formula rate (2->0). 14) FL unused statutory PI (1->0). 15) MT LRAM denied Dec 2015 (2013-15:2, 2016-26:0). 16) NJ 2015-19=0, 2020:3 (June 2020 BPU CIP Order). Verified CA 1996-2000 AB 1890 electric hiatus and ME 1991-1993 CMP ERAM termination.",
        "Ordinal electric utility incentive/lost-revenue regulation: 0=none, 1=performance-based incentives (PI) only, 2=non-decoupling EE lost-revenue adjustment (LRAM), 3=full revenue decoupling (takes precedence over LRAM/PI). Verified 2021-2026 changes: NH 2->3 (2021, Eversource Order 26,433 Dec 2020 & Unitil); OH 3->0 (2021, HB 128 March 2021 repealed FirstEnergy decoupling & HB 6 ended EE/LRAM); OR 3->0 (2023, OPUC May 9, 2022 order terminated PGE Schedule 123 decoupling, deferrals ceased Dec 31, 2022); NC 2->3 (2023, HB 951 & NCUC PBR residential decoupling for DEP 2023 / DEC Jan 2024); IL 1->3 (2024, CEJA MYRP revenue decoupling); WV 0->1 (2024, electric PI in ACEEE 2025). Audit flags retained via primary PUC verification: DE remains 0 (no approved DE decoupling order; ACEEE 2025 Table 15 anomaly contradicted by database.aceee.org Nov 2024 & DE PSC dockets), MI remains 1 (DTE & Consumers barred by MCL 460.6a(12)), MA remains 3 (D.P.U. 23-150 Sept 2024 & D.P.U. 26-06 Feb 2026 upheld electric RDM), NJ remains 3 (PSE&G/ACE/RECO CIP active despite ACEEE 2025 recoding as LRAM).",
        "2026",
        "ACEEE State Energy Efficiency Scorecards 2014-2025 (u1408-u2206, u2502 Table 15); ACEEE Utility Business Model Database (https://database.aceee.org/state/utility-business-model); OH HB 128 (2021); OR PUC PGE 2022 GRC Order (May 2022); NC HB 951 & NCUC Dockets E-2/E-7 Sub 1276 (2023-2024); IL CEJA P.A. 102-0662 & ICC MYRP Orders (2023-2025); NHPUC Order 26,433 (DE 19-057); MA D.P.U. 23-150 (Sept 2024) & D.P.U. 26-06 (Feb 2026); MI Ct. App. ABATE v. MPSC (2012) & MCL 460.6a(12); NMPRC April 2022 PNM Order."
    ],
    [
        "w4_gas_decoupling_21",
        "https://www.c2es.org/document/decoupling-policies/",
        "404 Not Found (legacy C2ES map URL retired; ACEEE Utility Business Model database https://database.aceee.org/state/utility-business-model 200 OK)",
        "AUDITED_AND_EXTENDED_WITH_MAJOR_CORRECTIONS",
        "16 historical discrepancies caught against ACEEE 2014-2025 Scorecards & primary PUC dockets: 1) DC omitted (NA) in B&W -> added DC=0 (1998-2010), 1 (2011-2026, DCSEU gas PI; Washington Gas decoupling rejected FC 1137). 2) IN coded 0 for ALL years 1990-2020 despite IURC approving Vectren gas decoupling Dec 1, 2006 (Cause 42943/43046) & Citizens Gas -> 3 (2006-2026). 3) CA erroneously copied electric AB 1890 1996-2000 hiatus onto gas (0 in 1998-2000); AB 1890 was electric-only and CA gas decoupling (SAM/D.94-07-064) remained active -> 3 continuously (1998-2026). 4) AR coded backwards (2 in 2007-10, 1 in 2011-12, 3 in 2013-20); AR had BDA gas decoupling 2007-2012 (3) replaced by LRAM/LCFC from 2013 (2, verified in ACEEE 2014-2025). 5) PA miscoded 3 (2018-2020) from Act 58 enabling authority; zero gas utilities adopted -> 0. 6) WI missed 2014 gas decoupling pilot expiration (left 3 through 2020) -> 1 (PI only, 2015-2026). 7) IA miscoded 2 (2006-2020) from NOI-06-1 inquiry; zero adoption -> 0. 8) KS miscoded 1 (2007-2020); zero gas approvals -> 0. 9) UT miscoded 2 from 2010; Questar/Dominion CET full decoupling began Oct 2006 -> 3 (2006-2026). 10) OK miscoded 2 from 2008; ONG PBRC decoupling began 2009 -> 3 (2009-2026). 11) TN miscoded 2; Chattanooga Gas AUA (2010) is decoupling -> 3 (2010-2026). 12) WY started 2012 instead of July 1, 2009 Questar pilot -> 3 (2009-2026). 13) AL Rate RSE (2->0). 14) MS Rule 29 gas LRAM (2013-26:2). 15) MT MDU gas LRAM denied 2017 (2013-16:2, 2017-26:0). 16) OH gas SFV (not LRAM) + PI only (2008-20:1, 2021-26:0).",
        "Ordinal natural gas utility incentive/lost-revenue regulation: 0=none, 1=performance-based incentives (PI) only, 2=non-decoupling EE lost-revenue adjustment (LRAM), 3=full revenue decoupling (takes precedence over LRAM/PI). Hawaii uses minimal natural gas and has no gas decoupling (coded 0 across 1998-2026; ACEEE awards HI full gas credit by convention). Verified 2021-2026 changes: OH 1->0 (2021, HB 6 ended EE programs/incentives after 2020); ME 0->1 (2024, Efficiency Maine gas PI in ACEEE 2025); MO 0->1 (2024, gas PI in ACEEE 2025); SC 1->2 (2024, Dominion Energy SC gas LRAM in ACEEE 2025). Audit flags retained via primary PUC verification: DE remains 0 (DE PSC Docket 24-0906 June 2025 order deferred Chesapeake Utilities WNM; Delmarva 09-277T on hold); GA remains 3 and TN remains 3 (neither GPSC nor TPUC repealed AGL GRAM or Chattanooga Gas AUA despite ACEEE 2025 Table 15 omissions); NJ remains 3 (NJNG/SJG CIP since 2006 & PSE&G Gas CIP since 2021 remain active).",
        "2026",
        "ACEEE State Energy Efficiency Scorecards 2014-2025 (u1408-u2206, u2502 Table 15); ACEEE Utility Business Model Database (https://database.aceee.org/state/utility-business-model); IURC Cause Nos. 42943 & 43046 (2006); CPUC D.94-07-064; APSC Docket 08-137-U Order 14; UT PSC Docket 05-057-T01; WY PSC Docket 30010-94-GR-8; DE PSC Docket 24-0906 (June 2025); OH HB 6 (2019); MT PSC Docket D2017.1.7; DC PSC Formal Case 1137 Order 19236."
    ],
]

with open(OUT_VAL, "w", newline="", encoding="utf-8") as f:
    w = csv.writer(f)
    w.writerow(["variable","bw_source_url","url_status","validation_status","historical_discrepancies_1998_2020","definitional_notes","last_verified_year_2026","primary_sources_2026"])
    w.writerows(val_rows)
print(f"Wrote {OUT_VAL}: {len(val_rows)} rows")

# ==============================================================================
# AUTOMATED INTEGRITY & PARITY CHECKS (ZERO UNDOCUMENTED EDITS!)
# ==============================================================================
prov_keys = set((r[0], r[1]) for r in prov_rows)

print("\n=== AUTOMATED PARITY AUDIT: EVERY DIFF VS B&W MUST BE IN PROVENANCE ===")
errors = 0
for var, bw_src, yr_lo in [
    ("w_ee_21", bw_ee, 1998),
    ("x_eers", bw_eers, 2000),
    ("w_low_income_ee_21", bw_li, 2017),
    ("w4_electric_decoupling_21", bw_edec, 1998),
    ("w4_gas_decoupling_21", bw_gdec, 1998),
]:
    hist_diffs = []
    post_diffs = []
    for a in ABBS:
        # Check 1998-2020 vs B&W
        h_changed = False
        if a not in bw_src:
            h_changed = True
        else:
            for y in range(yr_lo, 2021):
                if panel[var][a][y] != bw_src[a][y]:
                    h_changed = True
                    break
        if h_changed:
            hist_diffs.append(a)
            if (var, a) not in prov_keys:
                print(f"  MISSING HIST PROVENANCE: {var} {a}")
                errors += 1
        # Check 2021-2026 vs audited 2020
        v20 = panel[var][a][2020]
        p_changed = False
        if var == "w_low_income_ee_21":
            # compare 2022 and 2025 vs audited 2020
            if panel[var][a][2022] != v20 or panel[var][a][2025] != v20:
                p_changed = True
        else:
            for y in range(2021, 2027):
                if panel[var][a][y] != v20:
                    p_changed = True
                    break
        if p_changed:
            post_diffs.append(a)
            if (var, a) not in prov_keys:
                print(f"  MISSING POST-2020 PROVENANCE: {var} {a}")
                errors += 1
    print(f"  {var:28s}: hist_corr={len(hist_diffs):2d} {hist_diffs} | post20_chg={len(post_diffs):2d} {post_diffs}")

# Summary stats for sanity
print("\n=== PANEL DIAGNOSTICS ===")
for var in ["w_ee_21", "x_eers", "w_low_income_ee_21", "w4_electric_decoupling_21", "w4_gas_decoupling_21"]:
    vals_all = [panel[var][a][y] for a in ABBS for y in YEARS]
    n_na = sum(1 for x in vals_all if x is None)
    non_na = [x for x in vals_all if x is not None]
    vals_2026 = [panel[var][a][2026] for a in ABBS]
    vals_2025 = [panel[var][a][2025] for a in ABBS]
    print(f"  {var:28s}: total=1479, NA={n_na:4d}, min={min(non_na)}, max={max(non_na)} | 2025_NA={sum(x is None for x in vals_2025)}, 2026_NA={sum(x is None for x in vals_2026)}")

assert errors == 0, f"Found {errors} undocumented edits!"
print("\nALL INTEGRITY CHECKS PASSED (0 undocumented edits)!")
