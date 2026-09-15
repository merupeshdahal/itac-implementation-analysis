"""
build_analysis_dataset.py  -- Phase A reference build

Produces the plan-aligned, leakage-free, center-preserving recommendation-level
analysis dataset and the audit / missingness / outlier logs.

This Python script is the executable reference used to generate the current
artifacts in processed_data/, logs/, and outputs/tables/. The canonical pipeline
of record is the R set (scripts/01_import_data.R ... 05_variable_engineering.R),
which mirrors this logic step for step for the data scientist's Positron run.

Design decisions locked by docs/PAPER_1_MASTER_PLAN.md:
  * Unit: one recommendation per row; recs nested in assessments nested in centers.
  * Main sample: known status (I/N) only; assessment FY 2010-2022; centers with
    >= 100 known-status recommendations in the window.
  * No leakage: IMPCOST, IMPDATE, IMP_COMM are never predictors and are dropped.
    Recommended cost = IC_CAPITAL + IC_OTHER. Savings = PSAVED+SSAVED+TSAVED+QSAVED.
  * Dollars converted to real 2024 dollars with CPI-U annual averages.

Run:  pip install openpyxl && python scripts/build_analysis_dataset.py
"""
import csv
import math
import os
import statistics
from collections import Counter, defaultdict

import openpyxl

DB = "raw_data/ITAC_Database_20260512.xlsx"
ARC = "raw_data/ARC_List_V19_1_converted.xlsx"
NAICS = "raw_data/2022_NAICS_Structure_Summary_Table.xlsx"

# Sample definition. Env overrides support the robustness builds (script 09):
#   ITAC_WINDOW_MIN / ITAC_WINDOW_MAX  -- assessment FY window (inclusive)
#   ITAC_CENTER_MIN                    -- center inclusion threshold
#   ITAC_PENDING_AS_N                  -- "1" counts status P as not implemented
#   ITAC_OUT_SUFFIX                    -- suffix for output filenames
WINDOW = (int(os.environ.get("ITAC_WINDOW_MIN", 2010)),
          int(os.environ.get("ITAC_WINDOW_MAX", 2022)))
CENTER_MIN_KNOWN = int(os.environ.get("ITAC_CENTER_MIN", 100))
PENDING_AS_N = os.environ.get("ITAC_PENDING_AS_N", "0") == "1"
OUT_SUFFIX = os.environ.get("ITAC_OUT_SUFFIX", "")

# CPI-U annual average (1982-84 = 100), BLS series CUUR0000SA0. Base year for
# real conversion is 2024. Values used only for FY2010-2022 plus 2023-2024 base.
CPI = {2010: 218.056, 2011: 224.939, 2012: 229.594, 2013: 232.957,
       2014: 236.736, 2015: 237.017, 2016: 240.007, 2017: 245.120,
       2018: 251.107, 2019: 255.657, 2020: 258.811, 2021: 270.970,
       2022: 292.655, 2023: 304.702, 2024: 313.689}
CPI_BASE = CPI[2024]

CENSUS_REGION = {
    # Northeast
    "CT": "Northeast", "ME": "Northeast", "MA": "Northeast", "NH": "Northeast",
    "RI": "Northeast", "VT": "Northeast", "NJ": "Northeast", "NY": "Northeast",
    "PA": "Northeast",
    # Midwest
    "IL": "Midwest", "IN": "Midwest", "MI": "Midwest", "OH": "Midwest",
    "WI": "Midwest", "IA": "Midwest", "KS": "Midwest", "MN": "Midwest",
    "MO": "Midwest", "NE": "Midwest", "ND": "Midwest", "SD": "Midwest",
    # South
    "DE": "South", "FL": "South", "GA": "South", "MD": "South", "NC": "South",
    "SC": "South", "VA": "South", "DC": "South", "WV": "South", "AL": "South",
    "KY": "South", "MS": "South", "TN": "South", "AR": "South", "LA": "South",
    "OK": "South", "TX": "South",
    # West
    "AZ": "West", "CO": "West", "ID": "West", "MT": "West", "NV": "West",
    "NM": "West", "UT": "West", "WY": "West", "AK": "West", "CA": "West",
    "HI": "West", "OR": "West", "WA": "West",
}


def to_num(v):
    if v is None:
        return None
    if isinstance(v, (int, float)):
        return float(v)
    s = str(v).strip().replace(",", "")
    if s == "" or s.upper() in ("NA", "N/A", "NULL", "."):
        return None
    try:
        return float(s)
    except ValueError:
        return None


def load_headers(ws):
    hdr = [str(h) if h is not None else "" for h in
           next(ws.iter_rows(min_row=1, max_row=1, values_only=True))]
    return {h: i for i, h in enumerate(hdr)}


def build_arc_lookup():
    wb = openpyxl.load_workbook(ARC, read_only=True)
    ws = wb["ARC Codes"]
    ci = load_headers(ws)
    section_name, group_name, type_name = {}, {}, {}
    for row in ws.iter_rows(min_row=2, values_only=True):
        sc = row[ci["Section Code"]]
        gc = row[ci["Group Code"]]
        tc = row[ci["Recommendation Type Code"]]
        if sc is not None:
            section_name[str(sc)] = row[ci["Section"]]
        if gc is not None:
            group_name[str(gc)] = row[ci["Group"]]
        if tc is not None:
            type_name[str(tc)] = row[ci["Recommendation Type"]]
    return type_name, section_name, group_name


def build_naics_lookup():
    wb = openpyxl.load_workbook(NAICS, read_only=True)
    ws = wb["clean_naics"]
    ci = load_headers(ws)
    name = {}
    for row in ws.iter_rows(min_row=2, values_only=True):
        sec = row[ci["Sector"]]
        if sec is not None:
            name[str(sec).strip()] = row[ci["Name"]]
    return name


def sector_group(naics):
    """First two digits of NAICS, with the standard 31-33/44-45/48-49 merges."""
    if naics is None:
        return None
    s = str(naics).strip()
    if len(s) < 2:
        return None
    two = s[:2]
    if two in ("31", "32", "33"):
        return "31-33"
    if two in ("44", "45"):
        return "44-45"
    if two in ("48", "49"):
        return "48-49"
    return two


def main():
    os.makedirs("processed_data", exist_ok=True)
    os.makedirs("logs", exist_ok=True)
    os.makedirs("outputs/tables", exist_ok=True)

    arc_type, arc_section, arc_group = build_arc_lookup()
    naics_name = build_naics_lookup()

    wb = openpyxl.load_workbook(DB, read_only=True)

    # ---- ASSESS: facility/center table + center-level pre-assessment vars ----
    ws = wb["ASSESS"]
    ci = load_headers(ws)
    ecost_cols = [h for h in ci if h.endswith("_plant_cost") and not h.startswith("W")]
    wcost_cols = [h for h in ci if h.startswith("W") and h.endswith("_plant_cost")]

    assess = {}
    center_years = defaultdict(list)   # center -> list of assessment FYs (all history)
    for row in ws.iter_rows(min_row=2, values_only=True):
        idv = row[ci["ID"]]
        if idv is None:
            continue
        fy = to_num(row[ci["FY"]])
        center = row[ci["CENTER"]]
        naics = row[ci["NAICS"]]
        rec = {
            "CENTER": center,
            "assessment_year": int(fy) if fy is not None else None,
            "STATE": row[ci["STATE"]],
            "region": CENSUS_REGION.get(str(row[ci["STATE"]]).strip(), "Other/Unknown")
            if row[ci["STATE"]] is not None else "Other/Unknown",
            "NAICS": naics,
            "sector_group": sector_group(naics),
            "SIC": row[ci["SIC"]],
            "SALES": to_num(row[ci["SALES"]]),
            "EMPLOYEES": to_num(row[ci["EMPLOYEES"]]),
            "PLANT_AREA": to_num(row[ci["PLANT_AREA"]]),
            "PRODHOURS": to_num(row[ci["PRODHOURS"]]),
            "RECC_COUNT": to_num(row[ci["RECC_COUNT_recc"]]),
            "total_energy_cost": sum(v for v in (to_num(row[ci[c]]) for c in ecost_cols) if v),
            "total_waste_cost": sum(v for v in (to_num(row[ci[c]]) for c in wcost_cols) if v),
        }
        rec["sector_name"] = naics_name.get(rec["sector_group"], "Missing") \
            if rec["sector_group"] else "Missing"
        assess[idv] = rec
        if center is not None and rec["assessment_year"] is not None:
            center_years[center].append(rec["assessment_year"])

    center_first_year = {c: min(y) for c, y in center_years.items()}

    def center_derived(center, year):
        if center is None or year is None or center not in center_first_year:
            return None, None
        age = year - center_first_year[center]
        prior = sum(1 for y in center_years[center] if y < year)  # strictly earlier
        return age, prior

    # ---- RECC: stream, engineer, merge, apply cuts ----
    ws2 = wb["RECC"]
    ri = load_headers(ws2)

    counts = Counter()          # sample-construction waterfall
    seen_assess = defaultdict(set)   # step -> set of assessment ids
    seen_center = defaultdict(set)
    center_known = Counter()    # windowed known-status recs per center (for threshold)

    staged = []   # rows passing through step 4 (pre-threshold), threshold applied after
    for row in ws2.iter_rows(min_row=2, values_only=True):
        idv = row[ri["ID"]]
        counts["0_all_recommendations"] += 1
        if idv is None or idv not in assess:
            continue
        counts["1_valid_assessment_join"] += 1
        seen_assess["1"].add(idv)

        status = row[ri["IMPSTATUS"]]
        if PENDING_AS_N and status == "P":
            status = "N"
        if status not in ("I", "N"):
            continue
        counts["2_known_status_I_N"] += 1
        seen_assess["2"].add(idv)

        a = assess[idv]
        yr = a["assessment_year"]
        if yr is None or not (WINDOW[0] <= yr <= WINDOW[1]):
            continue
        counts["3_window_FY2010_2022"] += 1
        seen_assess["3"].add(idv)

        if a["CENTER"] is None:
            continue
        counts["4_nonmissing_center"] += 1
        seen_assess["4"].add(idv)
        seen_center["4"].add(a["CENTER"])
        center_known[a["CENTER"]] += 1

        # engineer recommendation-level fields (leakage-free)
        # Recommended cost = capital + other. Both parts missing => unknown (None),
        # median-imputed later with a flag. One part missing => coalesce that part to 0.
        ic_cap = to_num(row[ri["IC_CAPITAL"]])
        ic_oth = to_num(row[ri["IC_OTHER"]])
        rec_cost_missing = int(ic_cap is None and ic_oth is None)
        rec_cost_nom = None if rec_cost_missing else (ic_cap or 0.0) + (ic_oth or 0.0)

        sav_parts = [to_num(row[ri[c]]) for c in ("PSAVED", "SSAVED", "TSAVED", "QSAVED")]
        sav_missing = int(all(p is None for p in sav_parts))
        savings_nom = sum(p for p in sav_parts if p is not None)

        cpi_factor = CPI_BASE / CPI[yr] if yr in CPI else 1.0
        rec_cost_real = None if rec_cost_nom is None else rec_cost_nom * cpi_factor
        savings_real = savings_nom * cpi_factor

        # Payback = recommended cost / annual savings (the derived definition).
        # The raw PAYBACK field is only ~5% populated in the modern window, so it
        # is used only as a fallback. Ratio is unit-free, so real vs nominal match.
        raw_payback = to_num(row[ri["PAYBACK"]])
        if rec_cost_nom is not None and savings_nom > 0:
            payback = rec_cost_nom / savings_nom
        elif raw_payback is not None:
            payback = raw_payback
        else:
            payback = None
        payback_missing = int(payback is None)

        arc2 = row[ri["ARC2"]]
        arc2s = str(arc2).strip() if arc2 is not None else ""
        type_code = arc2s[:1] if arc2s else None
        sec_code = arc2s[:3] if len(arc2s) >= 3 else None
        grp_code = arc2s[:4] if len(arc2s) >= 4 else None

        staged.append({
            "SUPERID": row[ri["SUPERID"]],
            "assessment_id": idv,
            "CENTER": a["CENTER"],
            "implemented": 1 if status == "I" else 0,
            "assessment_year": yr,
            # recommendation-level predictors
            "rec_order": to_num(row[ri["AR_NUMBER"]]),
            "appcode": row[ri["APPCODE"]],
            "arc_code": arc2s,
            "arc_type": arc_type.get(type_code, "Unknown"),
            "arc_section": arc_section.get(sec_code, "Unknown"),
            "arc_group": arc_group.get(grp_code, "Unknown"),
            "primary_resource": row[ri["PSOURCCODE"]] if row[ri["PSOURCCODE"]] else "NONE",
            "rebate_flag": 1 if str(row[ri["REBATE"]]).strip().upper() == "Y" else 0,
            "incremental_flag": 1 if str(row[ri["INCREMNTAL"]]).strip().upper() == "Y" else 0,
            "recommended_cost_real": rec_cost_real,   # may be None; imputed below
            "total_annual_savings_real": round(savings_real, 2),
            "payback_years": payback,                 # may be None; imputed below
            "rec_cost_missing": rec_cost_missing,
            "savings_missing": sav_missing,
            "payback_missing": payback_missing,
            # facility-level
            "STATE": a["STATE"], "region": a["region"],
            "sector_group": a["sector_group"], "sector_name": a["sector_name"],
            "SIC": a["SIC"],
            "sales": a["SALES"], "employees": a["EMPLOYEES"],
            "plant_area": a["PLANT_AREA"], "prod_hours": a["PRODHOURS"],
            "energy_cost": a["total_energy_cost"], "waste_cost": a["total_waste_cost"],
            "recc_count": a["RECC_COUNT"],
        })

    # ---- center-size threshold -> final analytical sample ----
    keep_centers = {c for c, n in center_known.items() if n >= CENTER_MIN_KNOWN}
    final = [r for r in staged if r["CENTER"] in keep_centers]
    for r in final:
        counts["5_center_ge_100_known"] += 0  # placeholder to keep key ordering
    counts["5_center_ge_100_known"] = len(final)

    # attach center-level derived vars (pre-assessment only)
    for r in final:
        age, prior = center_derived(r["CENTER"], r["assessment_year"])
        r["center_age_at_assessment"] = age
        r["center_prior_assessments"] = prior

    # ---- median imputation + flags for continuous predictors ----
    # Facility predictors plus recommended_cost and payback (both engineered above).
    cont_cols = ["sales", "employees", "plant_area", "prod_hours",
                 "energy_cost", "waste_cost", "recc_count",
                 "recommended_cost_real", "payback_years"]
    # missing flags for recommended_cost and payback are already set
    # (rec_cost_missing, payback_missing); the others get *_missing here.
    facility_cols = ["sales", "employees", "plant_area", "prod_hours",
                     "energy_cost", "waste_cost", "recc_count"]
    medians = {}
    for c in cont_cols:
        vals = [r[c] for r in final if r[c] is not None]
        medians[c] = statistics.median(vals) if vals else 0.0
    miss_counts = {}
    for c in cont_cols:
        m = 0
        for r in final:
            if r[c] is None:
                if c in facility_cols:
                    r[c + "_missing"] = 1
                r[c] = medians[c]
                m += 1
            elif c in facility_cols:
                r[c + "_missing"] = 0
        miss_counts[c] = m

    # round the now-complete dollar columns
    for r in final:
        r["recommended_cost_real"] = round(r["recommended_cost_real"], 2)
        r["total_annual_savings_real"] = round(r["total_annual_savings_real"], 2)
        r["payback_years"] = round(r["payback_years"], 4)

    # ---- logs (computed after imputation so no None slips through) ----
    for r in final:
        r["log_cost"] = round(math.log1p(max(r["recommended_cost_real"], 0)), 6)
        r["log_savings"] = round(math.log1p(max(r["total_annual_savings_real"], 0)), 6)
        r["log_payback"] = round(math.log1p(max(r["payback_years"], 0)), 6)
        r["log_sales"] = round(math.log1p(max(r["sales"], 0)), 6)
        r["log_employees"] = round(math.log1p(max(r["employees"], 0)), 6)
        r["log_plant_area"] = round(math.log1p(max(r["plant_area"], 0)), 6)
        r["log_energy_cost"] = round(math.log1p(max(r["energy_cost"], 0)), 6)

    # ---- outlier flags (top 1% by cost, savings, payback); no deletion ----
    def pct_threshold(vals, p):
        s = sorted(vals)
        if not s:
            return None
        idx = min(len(s) - 1, int(math.ceil(p * len(s))) - 1)
        return s[idx]
    thr = {
        "recommended_cost_real": pct_threshold([r["recommended_cost_real"] for r in final], 0.99),
        "total_annual_savings_real": pct_threshold([r["total_annual_savings_real"] for r in final], 0.99),
        "payback_years": pct_threshold([r["payback_years"] for r in final], 0.99),
    }
    outlier_counts = Counter()
    for r in final:
        flag = 0
        for col, t in thr.items():
            if t is not None and r[col] is not None and r[col] > t:
                flag = 1
                outlier_counts[col] += 1
        r["outlier_top1pct"] = flag

    # ---- write analytical dataset ----
    out_csv = f"processed_data/analysis_recommendation_level{OUT_SUFFIX}.csv"
    fieldnames = list(final[0].keys())
    with open(out_csv, "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=fieldnames)
        w.writeheader()
        w.writerows(final)

    # ---- center summary ----
    cs = defaultdict(lambda: {"recs": 0, "impl": 0, "sav": 0.0, "sav_impl": 0.0,
                              "paybacks": [], "costs": [], "savings": []})
    for r in final:
        d = cs[r["CENTER"]]
        d["recs"] += 1
        d["impl"] += r["implemented"]
        d["sav"] += r["total_annual_savings_real"]
        d["sav_impl"] += r["total_annual_savings_real"] * r["implemented"]
        d["paybacks"].append(r["payback_years"])
        d["costs"].append(r["recommended_cost_real"])
        d["savings"].append(r["total_annual_savings_real"])
    with open(f"processed_data/center_summary{OUT_SUFFIX}.csv", "w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["center", "recommendations", "implemented", "raw_impl_rate",
                    "recommended_dollars_real", "implemented_dollars_real",
                    "dollar_capture_rate", "median_payback", "median_cost", "median_savings"])
        for c, d in sorted(cs.items(), key=lambda kv: -kv[1]["recs"]):
            w.writerow([c, d["recs"], d["impl"], round(d["impl"] / d["recs"], 4),
                        round(d["sav"], 0), round(d["sav_impl"], 0),
                        round(d["sav_impl"] / d["sav"], 4) if d["sav"] else "",
                        round(statistics.median(d["paybacks"]), 2),
                        round(statistics.median(d["costs"]), 0),
                        round(statistics.median(d["savings"]), 0)])

    # ---- Table 1: sample construction waterfall ----
    steps = ["0_all_recommendations", "1_valid_assessment_join", "2_known_status_I_N",
             "3_window_FY2010_2022", "4_nonmissing_center", "5_center_ge_100_known"]
    labels = {
        "0_all_recommendations": "All recommendations in database",
        "1_valid_assessment_join": "Joined to a valid assessment record",
        "2_known_status_I_N": "Known implementation status (I or N)",
        "3_window_FY2010_2022": "Assessment FY 2010-2022",
        "4_nonmissing_center": "Non-missing center identifier",
        "5_center_ge_100_known": "Centers with >= 100 known-status recs (final)",
    }
    assess_at = {"1": len(seen_assess["1"]), "2": len(seen_assess["2"]),
                 "3": len(seen_assess["3"]), "4": len(seen_assess["4"])}
    final_assess = len({r["assessment_id"] for r in final})
    table1_path = ("outputs/tables/table1_sample_construction.csv" if not OUT_SUFFIX
                   else f"outputs/tables/sample_construction{OUT_SUFFIX}.csv")
    with open(table1_path, "w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["step", "records_remaining", "records_removed", "reason"])
        prev = None
        for s in steps:
            n = counts[s]
            removed = "" if prev is None else prev - n
            w.writerow([labels[s], n, removed, s])
            prev = n

    impl_final = sum(r["implemented"] for r in final)

    # ---- logs ----
    with open(f"logs/data_audit_log{OUT_SUFFIX}.md", "w") as f:
        f.write("# Data audit log\n\n")
        f.write(f"Source: `{DB}` (downloaded 2026-05-12).\n\n")
        f.write("## Row-count reconciliation\n\n")
        f.write(f"- Recommendations read: {counts['0_all_recommendations']:,}\n")
        f.write(f"- Assessments read: {len(assess):,}\n")
        f.write(f"- Distinct centers (all history): {len(center_first_year)}\n\n")
        f.write("## Sample construction\n\n")
        f.write("| Step | Records | Assessments | Centers |\n|---|---|---|---|\n")
        f.write(f"| All recommendations | {counts['0_all_recommendations']:,} | - | - |\n")
        f.write(f"| Valid assessment join | {counts['1_valid_assessment_join']:,} | {assess_at['1']:,} | - |\n")
        f.write(f"| Known status (I/N) | {counts['2_known_status_I_N']:,} | {assess_at['2']:,} | - |\n")
        f.write(f"| FY2010-2022 | {counts['3_window_FY2010_2022']:,} | {assess_at['3']:,} | - |\n")
        f.write(f"| Non-missing center | {counts['4_nonmissing_center']:,} | {assess_at['4']:,} | {len(seen_center['4'])} |\n")
        f.write(f"| Center >= 100 known (final) | {len(final):,} | {final_assess:,} | {len(keep_centers)} |\n\n")
        f.write(f"Final implementation rate: {impl_final/len(final)*100:.1f}% "
                f"({impl_final:,} of {len(final):,}).\n")

    with open(f"logs/missingness_report{OUT_SUFFIX}.md", "w") as f:
        f.write("# Missingness report (final analytical sample)\n\n")
        f.write(f"N = {len(final):,} recommendations.\n\n")
        f.write("Continuous facility predictors: median-imputed, with a `*_missing` flag retained.\n\n")
        f.write("| Variable | Missing | % |\n|---|---|---|\n")
        for c in facility_cols:
            f.write(f"| {c} | {miss_counts[c]:,} | {miss_counts[c]/len(final)*100:.1f}% |\n")
        pb_miss = sum(r["payback_missing"] for r in final)
        rc_miss = sum(r["rec_cost_missing"] for r in final)
        sv_miss = sum(r["savings_missing"] for r in final)
        f.write(f"| payback_years (computed, then imputed) | {pb_miss:,} | {pb_miss/len(final)*100:.1f}% |\n")
        f.write(f"| recommended_cost (both parts missing) | {rc_miss:,} | {rc_miss/len(final)*100:.1f}% |\n")
        f.write(f"| total_annual_savings (all parts missing) | {sv_miss:,} | {sv_miss/len(final)*100:.1f}% |\n")

    with open(f"logs/outlier_report{OUT_SUFFIX}.md", "w") as f:
        f.write("# Outlier report (final analytical sample)\n\n")
        f.write("Top 1% flagged (not deleted); models use log transforms. "
                "Threshold = 99th percentile in real 2024 dollars / years.\n\n")
        f.write("| Variable | 99th pct threshold | Flagged |\n|---|---|---|\n")
        for col in ("recommended_cost_real", "total_annual_savings_real", "payback_years"):
            f.write(f"| {col} | {thr[col]:,.0f} | {outlier_counts[col]:,} |\n")
        n_out = sum(r["outlier_top1pct"] for r in final)
        f.write(f"\nRows flagged on at least one variable: {n_out:,} "
                f"({n_out/len(final)*100:.1f}%).\n")

    # ---- console summary ----
    print("PHASE A BUILD COMPLETE")
    print(f"  Final analytical sample: {len(final):,} recommendations")
    print(f"  Assessments: {final_assess:,} | Centers: {len(keep_centers)}")
    print(f"  Implementation rate: {impl_final/len(final)*100:.1f}%")
    print("  Wrote: processed_data/analysis_recommendation_level.csv,")
    print("         processed_data/center_summary.csv,")
    print("         outputs/tables/table1_sample_construction.csv,")
    print("         logs/{data_audit_log,missingness_report,outlier_report}.md")


if __name__ == "__main__":
    main()
