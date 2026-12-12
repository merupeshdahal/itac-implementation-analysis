# Data audit log

Source: `raw_data/ITAC_Database_20260512.xlsx` (downloaded 2026-05-12). Built by R/paper1 (lme4 pipeline).

## Sample construction

| Step | Records | Removed |
|---|---|---|
| All recommendations in database | 168,636 | - |
| Joined to a valid assessment record | 168,592 | 44 |
| Known implementation status (I or N) | 159,501 | 9,091 |
| Assessment FY 2010-2022 | 43,822 | 115,679 |
| Non-missing center identifier | 43,822 | 0 |
| Centers with >= 100 known-status recs (final) | 43,479 | 343 |

Final sample: 43,479 recommendations, 5,748 assessments, 37 centers.
Final implementation rate: 45.8% (19,924 of 43,479).
