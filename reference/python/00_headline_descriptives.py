"""
00_headline_descriptives.py
Quick, dependency-light headline statistics for the ITAC database.

A Python cross-check only, retained for reference. The pipeline of record is
in R, under R/paper1/. Run:

    pip install openpyxl
    python scripts/00_headline_descriptives.py
"""
import statistics
from collections import Counter, defaultdict

import openpyxl

DB = "raw_data/ITAC_Database_20260512.xlsx"


def main():
    wb = openpyxl.load_workbook(DB, read_only=True)

    # --- ASSESS: build id -> center / state / fy maps ---
    ws = wb["ASSESS"]
    hdr = [str(h) for h in next(ws.iter_rows(min_row=1, max_row=1, values_only=True))]
    ci = {h: i for i, h in enumerate(hdr)}
    id2center, id2state = {}, {}
    n_assess = 0
    for row in ws.iter_rows(min_row=2, values_only=True):
        idv = row[ci["ID"]]
        if idv is None:
            continue
        n_assess += 1
        id2center[idv] = row[ci["CENTER"]]
        id2state[idv] = row[ci["STATE"]]

    # --- RECC: stream recommendation-level rows ---
    ws2 = wb["RECC"]
    hdr2 = [str(h) for h in next(ws2.iter_rows(min_row=1, max_row=1, values_only=True))]
    ri = {h: i for i, h in enumerate(hdr2)}
    imp = Counter()
    fy_counter = Counter()
    centers, states = set(), set()
    center_IN = defaultdict(lambda: [0, 0])  # center -> [implemented, not_implemented]
    n_recc = 0
    for row in ws2.iter_rows(min_row=2, values_only=True):
        idv = row[ri["ID"]]
        if idv is None:
            continue
        n_recc += 1
        status = row[ri["IMPSTATUS"]]
        imp[status] += 1
        c = id2center.get(idv)
        centers.add(c)
        states.add(id2state.get(idv))
        fy_counter[row[ri["FY"]]] += 1
        if status == "I":
            center_IN[c][0] += 1
        elif status == "N":
            center_IN[c][1] += 1

    tot_IN = imp.get("I", 0) + imp.get("N", 0)
    fys = sorted(f for f in fy_counter if isinstance(f, (int, float)))
    big = {c: v for c, v in center_IN.items() if c is not None and sum(v) >= 100}
    rates = [100 * v[0] / sum(v) for v in big.values()]

    print(f"Assessments:            {n_assess:,}")
    print(f"Recommendations:        {n_recc:,}")
    print(f"Distinct centers:       {len([c for c in centers if c is not None])}")
    print(f"Distinct states:        {len([s for s in states if s is not None])}")
    print(f"FY range:               {fys[0]}-{fys[-1]}")
    print(f"IMPSTATUS distribution: {dict(imp.most_common())}")
    print(f"Known-status (I+N):     {tot_IN:,}")
    print(f"Implementation rate:    {100 * imp.get('I', 0) / tot_IN:.1f}%")
    print(f"Centers >=100 known:    {len(big)}")
    print(
        f"Raw center rate spread: min {min(rates):.1f}% / "
        f"median {statistics.median(rates):.1f}% / max {max(rates):.1f}%"
    )


if __name__ == "__main__":
    main()
