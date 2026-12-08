---
title: "Data provenance"
---

Every observation in `data/raw/` was transcribed by hand from a public web page or PDF. Each
row records:

| Column | What it holds |
|---|---|
| `source_url` | The exact page or PDF |
| `source_type` | Whether the source is official (WHO, INSP, DRC Ministry of Health) or a third-party mirror |
| `accessed` | The date it was accessed |
| `extraction_note` | Where on the page the numbers came from, plus any discrepancy noticed during extraction |

Column definitions are in [`data/data_dictionary.csv`](../data/data_dictionary.csv).

## Sources

| File | Source | Coverage | Rows |
|---|---|---|---|
| `who_bvd_drc_snapshots.csv` | WHO Disease Outbreak News (DON606–DON632) | 6 Jun – 2 Dec 2026 | 14 reports |
| `who_bvd_drc_health_workers.csv` | WHO DON text (health and care workers) | 6 Jun – 9 Aug 2026 | 5 reports |
| `who_bvd_drc_provinces.csv` | WHO DON provincial figures (four largest provinces) | 6 Oct – 2 Dec 2026 | 5 reports × 4 provinces |
| `insp_drc_sitreps.csv` | INSP / DRC Ministry of Health daily situation reports (French) | 8 Jul – 3 Dec 2026 | 9 reports |

## Scope

- **DRC only.** Cases in Uganda and imported cases in Kenya, Nigeria and Europe are excluded,
  including the two cases diagnosed in the DRC and treated in Germany, where WHO counted them
  separately.
- **Confirmed cases only.** Probable and suspected cases are excluded, except that INSP's
  isolation count sometimes includes suspected patients (see Known issues).

## Discrepancies noted during extraction

- **INSP report 156:** the text says 40 new cases, but table 2 says 409. The text value is used.
- **INSP report 55:** the isolation count (764) includes 528 suspected cases. The community-death
  count (11) is derived (25 total − 14 in treatment centres), consistent with the report's
  statement that 44% of deaths were community deaths.
- **Third-party copies:** INSP reports 179, 180 and 203 were read from a third-party mirror
  (ebola-tracker.org). For report 203, only the daily figures could be read.
- **Cross-agency comparison:** for early December, WHO, ECDC and CDC totals differ (12,484 to
  12,699 cases) because their cut-off dates differ, not because the counts conflict.

## Third-party data and licensing

The figures are public surveillance statistics from WHO and the DRC government, transcribed
for research and education. Before any publication, check them against the source and against
WHO's later revisions. WHO notes that DRC figures are under continuous review and
harmonisation.
