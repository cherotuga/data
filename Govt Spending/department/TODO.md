# Department Extraction - Status & Roadmap

_Last updated: 2026-09-17_

## Scope

County-level department budget data is only published from **FY2013_14** onward
(devolution). 2011_12 and 2012_13 only have `national/` PDFs, no `county/` PDFs —
they are out of scope for this pipeline.

Confirmed corpus: **46 county PDFs**, 2013_14 through 2024_25:

| Year | Quarters |
|------|----------|
| 2013_14 – 2016_17 | 4 |
| 2017_18 | 3 (no Q4) |
| 2018_19 – 2023_24 | 4 |
| 2024_25 | 3 (so far) |

Page counts range from 80 (2013_14 Q1) to 642 (2024_25 Q1) — an 8x spread,
which is concrete evidence the report format has drifted significantly across
the corpus. Treat cross-year generalization as real work, not a formality
(OSR needed several fallout-fixing passes for the same reason — see its git
history: `_analyze_headers()` column-mapping collisions, sub-header
reclassification, etc.).

## Current Status (verified 2026-09-16, not assumed from old notes)

Only **1 of 46 PDFs** (2020_21 Q3) has been developed/tested against. On that
PDF:

- ✅ **County detection bug fixed and verified 2026-09-17.** Root cause:
  Taita Taveta's own section heading in this PDF (page index 319) reads
  "3.40 Government of Taita Taveta" — genuinely missing the word "County"
  that every other county's heading has at the identical font size (14.0).
  Confirmed via isolating font==14.0-only words on that page vs. a
  known-good comparison page (Laikipia), and via a full-document scan
  showing no other county heading in the 400+ page PDF omits "County".
  Not a pdfplumber artifact — the source document itself is inconsistent.
  Fix: `detect_county_heading()`'s regex now makes "County" optional
  (`(?:County\s+)?Government\s+of\s+(...)`); the fuzzy-match-against-the-
  47-official-counties step downstream still rejects non-county matches
  (e.g. a hypothetical "Government of Kenya"), so loosening the regex
  didn't open up new false positives. Verified two independent ways: (1) a
  direct script confirming `find_department_tables()` now returns 47
  tables / 47 unique counties / 0 duplicates / taita_taveta present, and
  (2) the full `test_department_table_detection` pytest test (which
  actually runs its duplicate/missing-county assertions now — see Process
  note) passing cleanly. Regression-covered by a new case in
  `test_sequential_county.py::test_county_government_pattern`. All 4 tests
  in `test_sequential_county.py` pass (93s).
- ✅ Sequential county-heading detection with page-continuation merging works
  for the other 45 counties
- ✅ Row extraction into the 11-column rec/dev structure works
- ✅ Ratio validation exists: `validate_department_data()` recomputes
  absorption rate and expenditure-to-exchequer ratio and flags mismatches
- ✅ `clean_numeric()` now handles malformed numbers (`'66 .21'`, `'3..11'`,
  and comma-used-as-decimal-point like `'48,75'`) — fixed 2026-09-16,
  deduplicated into one module-level function, covered by
  `test_clean_numeric.py` (18 cases, runs in <1s, no PDF needed)
- ✅ Total-row cross-validation added 2026-09-16: `find_total_row()` +
  `validate_totals()`, wired into `extract_all_departments()`. Originally
  flagged 12 county-level sum mismatches; nandi's (~2x every additive field)
  turned out to be a real bug (see Resolved below), not a data issue. After
  that fix, **6 remain**, all confirmed via rendered-page-image inspection
  to be genuine source-document errors — see `KNOWN_SOURCE_ISSUES.csv`.
- ✅ Validation tolerance fixed 2026-09-16: `validate_department_data()`'s
  absorption-rate and expenditure-ratio checks used a fixed ±1.0 percentage
  point tolerance, which falsely flagged counties whose ratios run into the
  hundreds/thousands of percent (e.g. reported 5785.4% vs calculated
  5700.0% — 85pp absolute but only 1.5% relative). Now
  `max(1.0, 0.02 * abs(reported_value))`, mirroring `validate_totals()`'s
  existing 2% relative tolerance. Covered by
  `test_validate_department_data.py` (4 cases).
- ✅ **Every remaining mismatch on this PDF is now root-caused, not just
  flagged.** Absorption/ratio mismatches went from 34/44 (pre-tolerance-fix)
  to 29/29 (current, re-verified 2026-09-16 via a fresh full-PDF run — an
  earlier intermediate count of 34 was stale). Combined with the 6 total-row
  mismatches, that's 64 items total, all confirmed genuine source-document
  errors via a rendered-page-image inspection method (`page.to_image()`,
  bypassing pdfplumber's extraction entirely) — **not** our extraction code.
  Full detail, per-item cause, and the specific page used to verify each one
  is in `department/KNOWN_SOURCE_ISSUES.csv`. Cause breakdown: 34 kilifi
  items (whole-Kshs-million display rounding vs. unrounded internal ratio
  calc), 15 wajir items (entire Rec-ratio column printed at ~1/10 scale),
  11 items of one-off internal inconsistency (garissa, turkana, uasin
  gishu), 2 turkana total-row rounding-accumulation gaps, 1 trans nzoia
  duplicate-value row, 1 west pokot total-row-doesn't-match-its-own-rows
  error.
- ⚠️ `test_county_identification.py` has 2 pre-existing failures
  (`test_county_extraction_from_specific_pages`,
  `test_actual_extraction_with_debug`) — both exercise
  `extract_county_name()`, which is dead code: it's never called from
  `find_department_tables()` (the only method actually wired into
  extraction uses `detect_county_heading()` instead), and it references a
  module-level `COUNTY_PATTERNS` name that isn't defined, so it can't even
  run. Unrelated to the taita_taveta fix — confirmed pre-existing since
  that method wasn't touched. Not fixed yet; low priority since the dead
  code isn't on the extraction path. The other 6 tests in that file pass.
- ❌ Test suite is mostly `__main__`-driven debug scripts with print
  statements, not isolated pytest assertions (`test_clean_numeric.py` is the
  first properly isolated test in this directory)
- ❌ Full-pipeline tests still hit the live 400-page PDF directly (table
  detection test alone takes ~3 minutes) — no fixture decoupling like OSR
  has yet, beyond the one function pulled out for `test_clean_numeric.py`
- ✅ Path/cwd inconsistency fixed 2026-09-16: all scripts and the README now
  assume cwd = `Govt Spending/`
- ⚠️ 0 of 46 PDFs beyond 2020_21 Q3 have been tried — cross-year format drift
  is unknown, not "probably fine"

**Process note:** two claims in this file were wrong earlier today (county
detection "solved" after checking only 1 PDF; then "47/47 confirmed, no
duplicates" based on a test that aborted before its own duplicate check ran).
Going forward: don't mark something verified unless the specific assertion
that checks it actually executed and passed — a script printing "PASSED" for
an earlier line doesn't mean a later assertion in the same function ran.

Everything in `department/` is currently **untracked in git** (not yet
committed).

---

## Roadmap

### Phase 1 — Harden the single-PDF baseline (current focus)
1. ✅ Fix `clean_numeric()` to handle spaces-in-numbers and double periods
   instead of dropping the row. Done 2026-09-16; deduplicated into one
   module-level function; regression-covered by `test_clean_numeric.py`.
2. ✅ Add total-row cross-validation (sum departments, compare to Total row).
   Done 2026-09-16; currently surfaces 12 mismatches on the 2020_21 Q3 PDF,
   including a large nandi discrepancy worth investigating (see Current
   Status above).
3. ✅ Re-ran absorption/exchequer ratio validation after #1, then went
   further per explicit direction: root-caused *every* remaining mismatch
   individually, not just re-counted them. Two more real bugs found this
   pass (nandi phantom-total-row, tolerance design flaw — see Resolved).
   The 64 mismatches left after those fixes were each independently
   verified against a rendered image of the actual PDF page (bypassing
   pdfplumber's extraction) to rule out a table-grid/extraction bug as the
   cause — every one is a genuine source-document error. Detail in
   `KNOWN_SOURCE_ISSUES.csv`.
4. ✅ Fix stale county reference in tests (`nairobi` → `nairobi_city`).
   Done 2026-09-16.
5. ✅ Fix cwd inconsistency across scripts/README. Done 2026-09-16 — all
   scripts and the README now assume cwd = `Govt Spending/`.
6. ✅ Fixed and verified 2026-09-17. `taita_taveta` county-heading
   detection (see Current Status above and Resolved below). This was the
   sole item cited when Phase 1 was explicitly kept open rather than
   closed — worth flagging that the cited blocker is now resolved, but not
   marking Phase 1 "done" unilaterally here since that call was made
   deliberately and should be revisited on purpose, not by drift.

### Phase 2 — Build a real regression suite
- Convert debug/`__main__` scripts into pytest tests with real assertions
- Decouple fixtures from the live PDF corpus (like OSR's
  "Decouple OSR test fixtures from the real PDF corpus") so tests run fast
  and deterministically
- Implement TDD Tests 2–6 below, which currently only exist as descriptions
- Wire `KNOWN_SOURCE_ISSUES.csv` into the validation/diagnostic output so a
  future run distinguishes "known, already-explained source error" from
  "new, needs investigation." Worth doing before Phase 3/4: on this one
  PDF, real code bugs were rare (3) versus confirmed source-document noise
  (64 items across 7 counties) — that ratio means treating every validator
  flag as "go investigate" won't scale to 46 PDFs.

### Phase 3 — Sample and diagnose format drift across years
- Manually check one PDF per "era" (e.g. 2013_14, 2016_17, 2019_20, 2022_23,
  2024_25): does the `County Government of X` heading pattern hold? Same
  11-column rec/dev structure? Same font-size threshold? Same Total-row
  convention?
- Expect to hit the same class of problem OSR did — budget real fix cycles,
  not a pass/fail check

### Phase 4 — Roll out across the full 46-PDF corpus
- Run extraction per-PDF (not blind `--all`) so failures are attributable to
  a specific year/quarter
- Track per-year: table count vs. 47 expected, county coverage, record
  counts (mirror OSR's per-year/value-consistency tests)
- Fix fallout year-by-year rather than trying to handle all years upfront

### Phase 5 — Validation baseline & documentation
- Document a validation baseline (expected record counts per year, known
  caveats, tolerance thresholds) similar to OSR's validation docs
- Fix README's incorrect setup/cwd instructions
- Keep this file (TODO.md) current as work progresses — the whole reason
  this rewrite happened is that the previous version had gone stale

### Phase 6 — Commit
`department/` is untracked. Commit once Phase 1–2 land so history starts
from a correct, tested baseline rather than debug-script state.

---

## TDD Test Plan (Tests 2–6, not yet implemented)

### 🔄 Test 2: `test_department_data_structure()`
Validate structure using known CSV data as ground truth: 11 columns
(department + 10 data columns), department names in first column, numeric
budget data in the rest, Rec/Dev subheader structure present, no header-row
contamination.

### 🔄 Test 3: `test_column_mapping()`
Verify extracted data maps to correct column names: budget/exchequer/
expenditure Rec/Dev columns, absorption rate columns in 0–200% range,
expenditure-to-exchequer ratios reasonable.
```python
expected_columns = [
    'county', 'year', 'quarter', 'department',
    'budget_rec', 'budget_dev', 'exchequer_rec', 'exchequer_dev',
    'expenditure_rec', 'expenditure_dev', 'expenditure_to_exchequer_rec',
    'expenditure_to_exchequer_dev', 'absorption_rate_rec', 'absorption_rate_dev'
]
```

### 🔄 Test 4: `test_dual_validation()`
Validate using both absorption rates AND exchequer-to-expenditure ratios,
±1% tolerance, across all 47 counties. Example (Baringo County Assembly):
budget_rec=687.93, expenditure_rec=459.45 → absorption ≈ 66.8%;
exchequer_rec=475.72 → ratio ≈ 96.6%.

### 🔄 Test 5: `test_multi_row_department_merging()`
Department names spanning multiple rows should merge correctly, e.g.
"Governor/County Executive" + "Services" → "Governor/County Executive
Services"; "Lands, Housing & Urban Devel-" + "opment" → "Lands, Housing &
Urban Development". Numeric data must not be lost or corrupted during
merging.

### 🔄 Test 6: `test_integration_47_counties()`
End-to-end: process a complete PDF, get all 47 counties with valid data, at
least 8 departments per county, consolidated CSV output with expected
structure, within reasonable time.

---

## Resolved

- **taita_taveta county-heading detection bug (2026-09-17)**: see Current
  Status above and Phase 1 item 6. Source PDF's own heading for section
  3.40 genuinely omits the word "County" ("Government of Taita Taveta"
  instead of "County Government of Taita Taveta"), so `detect_county_heading()`
  never matched it and the pages silently inherited the prior `siaya`
  state. Fixed by making "County" optional in the regex. Regression test
  added to `test_sequential_county.py`.
- **Nandi phantom-total-row bug (2026-09-16)**: `process_department_table`'s
  total-row skip check used an exact match (`in ['total', 'sub-total', '']`),
  which didn't catch "Grand Total" — so nandi's own total row was counted as
  a 14th department record, exactly doubling all 6 additive-field sums.
  Fixed via substring match (`'total' in department_name.lower()`).
  Confirmed: nandi now returns 13 records summing to 5022.01 against a
  reported Grand Total of 5022.02.
- **Turkana comma-as-decimal-point bug (2026-09-16)**: `clean_numeric()`
  blindly stripped all commas as thousands separators, corrupting cells
  where the source used a comma as a decimal point (`'48,75'` parsed as
  `4875` instead of `48.75`). Fixed via a regex heuristic: a comma followed
  by only 1-2 digits (no existing period) can only be a decimal point, since
  a genuine thousands separator always groups in exactly 3 digits. Confirmed
  genuinely printed that way in the source via `turkana_page.png`.
- **Validation tolerance design flaw (2026-09-16)**: see Phase 1 item 3 and
  Current Status above.
- **Every mismatch on the 2020_21 Q3 PDF root-caused (2026-09-16)**: see
  Current Status above and `KNOWN_SOURCE_ISSUES.csv`. Verification method:
  render the actual PDF page as an image (`page.to_image()`) and inspect it
  directly, independent of pdfplumber's extraction — arithmetic-consistency
  checks against `table_data` alone can't rule out a table-grid/extraction
  bug as the cause, only a genuinely independent look at the source page
  can.
- **Stale `nairobi` vs `nairobi_city` test reference (2026-09-16)**: the
  test's hardcoded county list didn't match `program.py`'s canonical naming.
  Fixed. (Note: this is only a test fix. The actual county-detection bug —
  taita_taveta/siaya — is still open; see Current Status and Phase 1 item 6.)
- **Numeric parsing (`clean_numeric`) malformed values (2026-09-16)**: see
  Phase 1 item 1.
- **Missing total-row validation (2026-09-16)**: see Phase 1 item 2.
- **cwd/path inconsistency across scripts and README (2026-09-16)**: see
  Phase 1 item 5.
- **Department extraction failure (2026-03-06)**: Root cause was a broken
  `merge_multirow_department_names()` method with faulty `is_numeric_row()`
  filtering. Removed; extraction now processes data rows directly. Result:
  676 records from 46 unique counties on the 2020_21 Q3 PDF (the 46-not-47
  count was noted at the time but not root-caused — now understood to be the
  taita_taveta/siaya detection bug above, not a separate issue).
- **Directory cleanup (2026-03-06)**: Removed 26 `potential_dept_page_*.csv`
  files and other junk; down to core scripts + test files.
