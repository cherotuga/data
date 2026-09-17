# Department Extraction - Status & Roadmap

_Last updated: 2026-09-17 (Phase 2 closed)_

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
- ✅ **`test_county_identification.py` deleted (2026-09-17), not just left
  failing.** Re-verified independently before deleting (user explicitly
  asked for this rather than trusting this file's own prior claim):
  (1) `grep -rn "extract_county_name"` across `Govt Spending/` showed zero
  callers outside that test file; (2) `grep -rn "COUNTY_PATTERNS"` found
  zero matches anywhere, including inside `extract_county_name()` itself
  (the name it references at the old line 403); (3) actually running the
  file reproduced `NameError: name 'COUNTY_PATTERNS' is not defined` in
  exactly the 2 tests already flagged here as pre-existing failures. The
  other 6 "passing" tests in that file passed vacuously — zero `assert`
  statements (pure prints) or empty TODO-stub placeholders. Dead code,
  confirmed three independent ways, then removed.
- ✅ **Test suite converted to real, decoupled pytest tests (Phase 2,
  2026-09-17).** All `department/*.py` test files now use real `assert`s
  (no more `return True`/`return False`, which pytest doesn't fail on) and
  a shared `conftest.py` (`placeholder_pdf_path` / `real_pdf_path`
  fixtures, same fix OSR applied in
  `revenue-extraction/test_extract_revenue.py`, commit `b4eee89`) so tests
  that only exercise pure logic on synthetic data don't need the real
  ~400-page PDF corpus at all. `pytest.ini` registers an `integration`
  marker for the tests that do need it, so
  `pytest department/ -m "not integration"` runs in ~5s and
  `pytest department/ -m integration` (real PDF, ~10 min total) is a
  separate, explicit pass. `test_process_department_debug.py` and
  `test_department_extraction.py`'s investigative/debug-only functions
  (`debug_show_all_detected_tables`, `debug_merge_effectiveness`,
  `test_consecutive_page_hypothesis`) were deleted as superseded — their
  conclusions are implemented in `find_department_tables()` and covered by
  `test_department_table_detection`'s 47-unique/0-duplicate assertions.
- ✅ **New bug found and fixed this pass: department-name hyphenation
  corruption (2026-09-17).** `clean_department_name()`'s whitespace
  collapse turned a line-wrapped cell's embedded newline (e.g. `"Devel-
  \nopment"`, already merged into one string by pdfplumber) into a plain
  space, and nothing rejoined the hyphen before the per-word `.title()`
  step title-cased both fragments separately — e.g. `"Lands, Housing &
  Urban Devel- Opment"` instead of `"...Development"`. Affected **177 of
  678 records (26%)** in the pre-fix `test_department_data.csv`. Fix: one
  regex before the title-case step,
  `re.sub(r'(\w+)-\s+(\w+)', r'\1\2', cleaned)` — a hyphen immediately
  followed by whitespace can only be this artifact, since a genuine
  mid-word compound like "Co-Operative" never has a space after the
  hyphen. Verified against all 177 real corrupted names plus the
  "Co-Operative" negative case. `test_department_data.csv` and the 6
  affected rows in `KNOWN_SOURCE_ISSUES.csv` (`department` values, e.g.
  "Trade, Tourism and Enter- Prise" → "Trade, Tourism and Enterprise") were
  regenerated/corrected accordingly. Regression-covered in
  `test_department_data_structure.py`'s Test 5.
- ✅ **`KNOWN_SOURCE_ISSUES.csv` wired into validation output (2026-09-17).**
  Added `year`/`quarter` columns (backfilled `2020_21`/`03` for all 64
  existing rows — quote quarter as `03`, not `3`, when editing this file by
  hand or via pandas without `dtype=str`, or the leading zero silently gets
  dropped on the next read/write round-trip). `validate_totals()` and
  `validate_department_data()` now build structured issue records
  (`county`, `department`, `field`, `mismatch_type`, `calculated_or_summed`,
  `reported`) instead of only formatted strings, and classify each one as
  known (matches a `(year, quarter, county, department, field)` row in the
  CSV) or new. `validate_department_data()`'s returned dict now also
  exposes `known_issue_count`, `new_issue_count`, and
  `new_data_quality_issues` (just the unexplained ones — what Phase 3/4
  rollout should actually look at) alongside the existing
  `data_quality_issues` (all of them). Re-running extraction on the
  2020_21 Q3 baseline confirms exactly `64 known / 0 new` — i.e. every
  mismatch Phase 1 root-caused is still recognized as known, and nothing
  new has regressed in. Regression-covered in
  `test_validate_department_data.py`.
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

`extract_departments.py`, `test_sequential_county.py`, and
`test_validate_department_data.py` are already tracked/modified in git (from
the Phase 1 commit `ae945ca`); `conftest.py`, `pytest.ini`, and
`test_department_data_structure.py` are new/untracked. Not "everything
untracked" as this file previously claimed. Nothing from this session has
been committed yet — that's a decision being surfaced to the user, not made
here (see Phase 6).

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

### Phase 2 — Build a real regression suite ✅ closed 2026-09-17
- ✅ Convert debug/`__main__` scripts into pytest tests with real assertions
  — done across all 5 test files (see Current Status above)
- ✅ Decouple fixtures from the live PDF corpus (like OSR's
  "Decouple OSR test fixtures from the real PDF corpus") so tests run fast
  and deterministically — `conftest.py` + `pytest.ini`, `not integration`
  subset runs in ~5s
- ✅ Implement TDD Tests 2–6 below — done in
  `test_department_data_structure.py`, 12/12 passing (11 fast + 1
  integration, see TDD Test Plan below)
- ✅ Wire `KNOWN_SOURCE_ISSUES.csv` into the validation/diagnostic output so a
  future run distinguishes "known, already-explained source error" from
  "new, needs investigation." Confirmed `64 known / 0 new` on the 2020_21 Q3
  baseline (see Current Status above).

Final verification for this phase:
`pytest department/ -m "not integration"` → all fast tests green, zero
collection errors; `pytest department/ -m integration` → all integration
tests green against the real 2020_21 Q3 PDF.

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
Phase 1 already landed in commit `ae945ca`. Phase 2 work (this session) is
uncommitted — surfaced to the user rather than committed unilaterally, per
this file's own original intent that history should start from a correct,
tested baseline rather than debug-script state.

---

## TDD Test Plan (Tests 2–6, implemented 2026-09-17)

All 5 tests now live in `test_department_data_structure.py` — 12/12 passing
(11 in the fast `not integration` run, 1 integration test against the real
PDF, 100s).

### ✅ Test 2: `test_department_data_structure()`
Validates the 14-column structure against `test_department_data.csv` as
ground truth: department names present and non-contaminated (no literal
"Department" header leaking through, no blank/whitespace-only names),
Rec/Dev pairing present for every metric, numeric dtypes on all data
columns.

### ✅ Test 3: `test_column_mapping()`
Verifies the exact expected column list, plus range checks. Deviated from
this section's original "0–200%" absorption-rate spec: Phase 1 root-caused
confirmed-genuine values as high as 5785.4% (see `KNOWN_SOURCE_ISSUES.csv`),
so a hard 200% cap would fail against data already confirmed correct.
Implemented as "positive, no upper cap" instead, plus a finite/non-negative
check on expenditure-to-exchequer ratios.
```python
expected_columns = [
    'county', 'year', 'quarter', 'department',
    'budget_rec', 'budget_dev', 'exchequer_rec', 'exchequer_dev',
    'expenditure_rec', 'expenditure_dev', 'expenditure_to_exchequer_rec',
    'expenditure_to_exchequer_dev', 'absorption_rate_rec', 'absorption_rate_dev'
]
```

### ✅ Test 4: `test_dual_validation()`
Two tests: `test_dual_validation_baringo_county_assembly_example` reproduces
this section's own literal worked example (budget_rec=687.93,
expenditure_rec=459.45 → absorption ≈ 66.8%; exchequer_rec=475.72 → ratio
≈ 96.6%) and confirms `validate_department_data()` reports zero mismatches
on it. `test_dual_validation_across_real_data` runs the same validation
across the full real 677-record dataset and asserts `new_issue_count == 0`
— every mismatch present is already accounted for in
`KNOWN_SOURCE_ISSUES.csv`.

### ✅ Test 5: `test_multi_row_department_merging()`
Parametrized regression test using 6 real hyphen-corrupted department names
pulled from this corpus (not invented), e.g. `"Lands, Housing & Urban
Devel- Opment"` → `"Lands, Housing & Urban Development"`, confirming
`clean_department_name()`'s dehyphenation fix (see Current Status above).
Plus a negative case confirming a genuine mid-word compound
("Co-Operative") survives unchanged.

### ✅ Test 6: `test_integration_47_counties()`
`@pytest.mark.integration`, real PDF: runs `extract_all_departments()`
end-to-end, asserts 47 unique counties, the exact 14-column structure, and
≥8 departments per county (empirically verified minimum on this PDF is 9,
at laikipia). Passes in ~100s.

---

## Resolved

- **TDD Tests 2–6 implemented (2026-09-17)**: see TDD Test Plan above and
  `test_department_data_structure.py`. 12/12 passing.
- **`KNOWN_SOURCE_ISSUES.csv` wired into validation output (2026-09-17)**:
  see Current Status above. `validate_department_data()` now classifies
  mismatches as known/new; confirmed `64 known / 0 new` on the 2020_21 Q3
  baseline.
- **Department-name hyphenation corruption (2026-09-17)**: see Current
  Status above. Affected 177/678 records (26%); fixed via one regex in
  `clean_department_name()`; `test_department_data.csv` and
  `KNOWN_SOURCE_ISSUES.csv` regenerated/corrected.
- **Test suite converted to real pytest tests, dead code removed
  (2026-09-17)**: see Current Status above. `test_county_identification.py`
  deleted (verified dead code); `return True/False` patterns replaced with
  real `assert`s across `test_department_extraction.py` and
  `test_process_department_debug.py`; fixtures decoupled from the real PDF
  via new `conftest.py`/`pytest.ini`.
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
