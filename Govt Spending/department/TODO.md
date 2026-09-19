# Department Extraction - Status & Roadmap

_Last updated: 2026-09-19 (Phase 4 in progress — 4a, 4a-2, 4b, 4c, and 4d fixed, misattribution theory investigated and disproven, cross-PDF regression tripwire added)_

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
- ⚠️ 5 of 46 PDFs sampled beyond 2020_21 Q3 (Phase 3, 2026-09-17: one Q1 per
  era — 2013_14, 2016_17, 2019_20, 2022_23, 2024_25). Cross-year format
  drift is real and confirmed, not "probably fine" — see Phase 3 summary
  below for the full breakdown. The other 41 PDFs are still untried; Phase
  4 is where they get exercised.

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

## Bug Tracker

Scannable status for every concrete bug/data-quality issue found so far.
Each line is deliberately short — the narrative section it points to has
the full "why" and how it was confirmed; don't duplicate that here, and
don't check something off without updating (or already having) that
narrative entry, per this file's own process note above (a checkbox with
no backing evidence is exactly how the 2014_15 scope claim went wrong).

### Fixed
- [x] `clean_numeric()` dropped rows on spaces-in-numbers / double periods — fixed 2026-09-16 (Phase 1 item 1, Resolved)
- [x] Nandi phantom total-row double-counted as a 14th department — fixed 2026-09-16 (Resolved)
- [x] Turkana comma-used-as-decimal-point parsed as thousands separator — fixed 2026-09-16 (Resolved)
- [x] Validation tolerance too tight for ratios in the hundreds/thousands of percent — fixed 2026-09-16 (Phase 1 item 3, Resolved)
- [x] Stale `nairobi` vs `nairobi_city` reference in tests — fixed 2026-09-16 (Resolved)
- [x] cwd/path inconsistency across scripts and README — fixed 2026-09-16 (Phase 1 item 5)
- [x] `taita_taveta` county heading not detected (source PDF omits "County") — fixed 2026-09-17 (Phase 1 item 6, Resolved)
- [x] Department-name hyphenation corruption from line-wrapped cells — fixed 2026-09-17 (Resolved)
- [x] `is_department_table_header()` substring checks broken by in-cell newlines (e.g. "Exchequer\nIssues") — fixed 2026-09-17 (Phase 4a) — recovered 1 county in 2022_23 Q1, 4 in 2024_25 Q1
- [x] `is_department_table_header()` substring checks broken by mid-word hyphen line-wraps (e.g. "Expen-\nditure", "Absorp-\ntion") — fixed 2026-09-17 (Phase 4, see "4a-2" below) — recovered 1 more county in 2022_23 Q1 (44→45/47) and 2 more in 2024_25 Q1 (45→47/47, full coverage)
- [x] Units mismatch: 2024_25 headers read "(Kshs.)" (plain shillings) vs "(Kshs. Million)" elsewhere, no scaling logic existed — fixed 2026-09-18 (Phase 4b, see below)
- [x] 2016_17-era county heading uses a table-caption pattern (`"Table 3.3: Baringo County, ..."`), not `"County Government of X"` — no second detection path existed — fixed 2026-09-19 (Phase 4c, see below). Recovered all 47/47 counties, including the 4 (Elgeyo-Marakwet, Garissa, Kwale, Mandera) that didn't match Phase 3's exploratory scan.
- [x] 2015_16-era caption fallback missed 9 counties: caption line-wraps splitting "budget" from "performance"/"department" across two extracted lines (embu, machakos, samburu, kericho), plus typos/wording variants of "performance" (kilifi, trans nzoia, mombasa, nandi, kajiado) — fixed 2026-09-19 (Phase 4d, see below). Recovered all 47/47 counties, including embu, which was previously silently mislabeled as elgeyo marakwet.
- [x] 2019_20-era "misclassified as department tables" / "unreliable county co-location" claim (Phase 3) re-investigated against the current (4a/4b/4c-included) codebase — did not reproduce. 44/47 counties already correctly attributed with zero false positives; the 3 missing counties confirmed to be a genuine data-availability gap, not a bug — closed 2026-09-19 (Phase 4d, see below).

### Open
- [ ] Marsabit-style header text with an inserted word ("Budget **Estimates** Allocation") breaks the `'budget allocation'` exact-substring check — found 2026-09-17 (Phase 3, 2022_23 era). No longer blocking Marsabit's detection in practice (the 4a-2 dehyphenation fix independently pushed it over the 5/6-pattern threshold via its other columns), but the underlying substring-match fragility is still unfixed and could resurface elsewhere.
- [ ] bungoma (2024_25 Q1): 5 of 6 monetary total-row fields mismatch by ~3.6% — found 2026-09-18 while verifying Phase 4b, confirmed scale-invariant (not a unit-scaling artifact), not yet root-caused
- [ ] 2014_15 Q2: department names missing their first letter (e.g. "Ducation..." for "Education...", "Ocational" for "Vocational") — found 2026-09-17 (Phase 4 scope check), not yet root-caused
- [ ] 2014_15 Q3: only 13 records extracted (vs. ~600-700 typical) — likely a different/smaller table shape this quarter, not yet inspected — found 2026-09-17 (Phase 4 scope check)
- [ ] Per-era "new (unexplained)" validation issue counts from Phase 3/4 sampling not yet investigated: 2016_17 (75, post-4c-fix), 2019_20 (26), 2022_23 (55, pre-4a-fix), 2024_25 (40, post-4a-fix), 2015_16 (32, post-4d-fix) — unknown how many are genuine source errors (like the 2020_21 baseline's 64, already in `KNOWN_SOURCE_ISSUES.csv`) vs. real extraction bugs. Three specific ones pulled out of this pile and given a first look in the 4d addendum below:
- [ ] Laikipia (2019_20 Q1): `expenditure_rec` for "County Health & Sanitation Services" reads `'14,658,73'` in the raw table, likely a dropped trailing digit in the source PDF (should be ~`14,658,730` ≈ 14.66M) — found 2026-09-19 (Phase 4d addendum), inferred from surrounding budget/exchequer/absorption figures, not yet confirmed via page-image rendering
- [ ] Nairobi City / Homa Bay (2019_20 Q1): `absorption_rate_rec` column looks row-shifted by one — each row's reported value matches the row *above* it's correctly-calculated value — found 2026-09-19 (Phase 4d addendum), possible pdfplumber row-alignment artifact from multi-line department-name cells, not yet confirmed via page-image rendering; worth checking whether other PDFs have the same issue before Phase 4e's full rollout
- [ ] Tana River (2015_16 Q1): 10 `rec`-column absorption/expenditure-ratio mismatches, some rows reconcile against their own budget/exchequer figures and some don't, no clean pattern found by hand — found 2026-09-19 (Phase 4d addendum), not yet inspected via page-image rendering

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

### Phase 3 — Sample and diagnose format drift across years ✅ closed 2026-09-17
- Manually check one PDF per "era" (e.g. 2013_14, 2016_17, 2019_20, 2022_23,
  2024_25): does the `County Government of X` heading pattern hold? Same
  11-column rec/dev structure? Same font-size threshold? Same Total-row
  convention?
- Expect to hit the same class of problem OSR did — budget real fix cycles,
  not a pass/fail check
- **Run one PDF at a time, sequentially, with a check-in between each** — an
  earlier attempt at this (before this note existed) is believed to have
  crashed the machine, most likely from running extraction across many/all
  PDFs at once rather than one at a time. `extract_departments.py --year Y
  --quarter Q` runs exactly one PDF; never pass `--all` here.

**2013_14 Q1 (80 pages, smallest in corpus) — checked 2026-09-17:**
`extract_departments.py --year 2013_14 --quarter 01` ran cleanly (~17s) and
found **0 department tables** — not a bug, a genuine format difference.
Verified via `pdfplumber.find_tables()` across all 80 pages: this report has
no per-department breakdown at all. It contains only county-level summary
tables (one row per county — e.g. PE budget, O&M breakdown, absorption
rate by county) plus narrative prose paragraphs per county (e.g. "Garissa
County / The County approved a budget of Kshs. 4.85 billion..."). There is
no `County Government of X` heading followed by a department-level
rec/dev table anywhere in the document — the report shape this pipeline
targets (per the 2020_21 Q3 baseline) doesn't exist yet this early in the
corpus. This is a scope question, not an extraction bug: **it may not be
possible to get department-level granularity for 2013_14** (and possibly
several years after) from this report series at all, regardless of how the
extraction code is tuned. Needs the same check on later eras before
concluding where department-level tables start appearing — next candidate
is 2016_17.

**2016_17 Q1 — checked 2026-09-17:**
`extract_departments.py --year 2016_17 --quarter 01` ran cleanly and fast
(<1s of actual work). Good news: department-level tables do exist this
era, unlike 2013_14 — 19 tables detected, 246 records, 164 unique
departments. But the heading format is completely different from the
2020_21 Q3 baseline's `County Government of X` section heading:
`detect_county_heading()` matched 0 of them, so every detected table logged
"for None" and the run reported `Counties: 1` — a silent misattribution,
not a crash, so this would have looked like "it ran successfully" without
inspecting the log closely. Root cause found via direct page inspection:
this era's county name appears only inside a table caption, e.g. "Table
3.3: Baringo County, Budget Performance by Department for the First Quarter
of FY 2016/17" — county name first, then the word "County" (reverse order
from "County Government of Baringo"), and it's a numbered table caption
(`Table 3.X`), not a page section heading. A regex scan for this caption
pattern across the full 400-page PDF found 43 of 47 counties (pages 44-336,
sequential table numbers 3.3 through the high 3.4x range); Elgeyo-Marakwet,
Garissa, Kwale, and Mandera did not match — not yet investigated whether
they use a further-different phrasing or the regex was just too strict.
New quality mismatches also appeared here unrelated to county detection (3
expenditure-ratio mismatches, 4 total-row mismatches, all currently
unexplained — `new_issue_count: 7`, since `KNOWN_SOURCE_ISSUES.csv` only
has 2020_21 Q3 entries so far). Conclusion so far: county-heading detection
needs a second, era-specific pattern (table-caption based) to handle
pre-2020ish PDFs at all — this isn't a tolerance/tuning fix like the OSR
fallout passes, it's a second code path. Not yet fixed — Phase 3 is
diagnose-only; implementation is Phase 4 (or a new phase, since two
structurally different heading strategies may be needed depending on how
many more eras use each style). Next candidates to check: 2019_20 (does it
use the 2020_21 style or the 2016_17 style?), then 2022_23 and 2024_25.

**2019_20 Q1 — checked 2026-09-17:**
`extract_departments.py --year 2019_20 --quarter 01` ran cleanly and fast,
no crash. Result: 559 records, but `Counties: 2` — pages 52 through 268
(most of the document) were all attributed to `None`, then at page 278 it
locked onto `nyandarua` and every table for the rest of the document
(through page 376, i.e. many different real counties) was also labeled
`nyandarua`. This is a *third*, and messier, report structure than either
prior era checked:
- Some of the "department tables" being matched here are actually a
  different table type entirely — e.g. page 52's `"Table 3.12: Bungoma
  County, Budget Execution by Programmes and Sub-Programmes"` is a
  Programme/Sub-Programme breakdown (columns: Approved Budget, Actual
  Payments, Absorption Rate, Variance — 4 columns), not the 11-column
  Department Rec/Dev structure the pipeline targets. `find_department_tables()`
  is apparently matching on table shape loosely enough to pick these up too.
- The genuine department rec/dev tables (e.g. page 277, same
  Rec/Dev/Budget/Exchequer/Expenditure/Absorption-rate column shape as the
  2020_21 baseline) exist here, but aren't co-located with a clean
  county-identifying heading on the same page. The nearest county
  reference to page 277's table is scattered across earlier pages in
  narrative prose (page 275: "...Nyandarua County Treasury") and a
  same-topic-but-different-numbered chart caption ("Figure 3.102: Nyandarua
  County, Operations and Maintenance Expenditure...", page 276) — not a
  table caption or section heading adjacent to the actual data table. The
  `nyandarua` label that did get applied was luck — a fill-forward from
  that figure caption bleeding into the next real table — not a genuine
  per-page detection, and it then got wrongly inherited by every
  subsequent county's table too, since none of them matched either.
- Also produced 26 new (unexplained) validation issues (18 absorption-rate,
  4 expenditure-ratio, 4 total-row), on top of the county-attribution
  problem — not yet investigated, may or may not be genuine source errors
  like the 2020_21 baseline's 64.

Conclusion: 2019_20 needs (a) a stricter table-shape filter so
programme/sub-programme tables aren't picked up as department tables, and
(b) a fundamentally different county-attribution strategy than either
2016_17's caption-based or 2020_21's section-heading-based approach, since
this era doesn't reliably put the county name next to the data table at
all. Three structurally different report eras confirmed so far
(2013_14: no department tables; 2016_17: caption-based, mostly reliable;
2019_20: mixed table types, unreliable county co-location). Not yet fixed —
Phase 3 remains diagnose-only. Next candidates: 2022_23 and 2024_25, to see
if the corpus converges back toward the 2020_21 baseline style or drifts
further.

**2022_23 Q1 — checked 2026-09-17:**
`extract_departments.py --year 2022_23 --quarter 01` ran cleanly, no crash.
Good news: this era **converges back toward the 2020_21 baseline style** —
43/47 counties correctly attributed via the same `"County Government of X"`
section heading, 627 records, no `None`/bleed-forward attribution failures
like 2016_17/2019_20. Best result of any non-baseline era checked so far.

4 counties missing (Marsabit, Samburu, Tana River, Wajir) — root-caused,
not just noted. Both have real department tables in the PDF (confirmed via
direct page inspection) that get silently rejected by
`is_department_table_header()`'s exact-substring header matching, for two
different reasons depending on the county:
- **Marsabit** (page 275-276): header literally reads "Budget **Estimates**
  Allocation" instead of "Budget Allocation" — the inserted word breaks the
  `'budget allocation'` substring check.
- **Samburu** (page 398-399): header reads `'Exchequer\nIssues (Kshs.\n
  Million)'` — the line wraps with a newline *between* "Exchequer" and
  "Issues" (no space), instead of `'Exchequer Issues\n(Kshs. Million)'`
  (space between the words, newline after) used elsewhere in the same PDF.
  Breaks the `'exchequer issues'` and `'expenditure to exchequer'`
  substring checks the same way. This is the same underlying failure mode
  already fixed once for department *names* (`clean_department_name()`'s
  dehyphenation regex, see Resolved) — a newline landing where a space
  should be — but here it's hitting the **header-matching regex** in
  `is_department_table_header()` instead, a different function that would
  need its own equivalent fix (normalize whitespace/newlines before the
  substring checks). Tana River and Wajir not individually confirmed yet
  but are presumed the same class of issue (same page-gap signature).

Unlike the 2013_14 (no department data) and 2019_20 (mixed table types,
unreliable co-location) findings, **this one looks like a narrow, well-
isolated, cheap fix** — not a scope question or a second code path, just
making the header-text substring checks whitespace/newline-tolerant. Left
unfixed for now since Phase 3 is diagnose-only; worth prioritizing first in
Phase 4 given how contained it is. Also produced 55 new (unexplained)
validation issues (12 absorption-rate, 21 expenditure-ratio, 22 total-row)
— not yet investigated.

**2024_25 Q1 — checked 2026-09-17 (largest PDF in the corpus, 642 pages):**
`extract_departments.py --year 2024_25 --quarter 01` ran cleanly, no crash
(note: a second, redundant background run of the same command was
accidentally started while investigating and was stopped immediately via
`TaskStop` before it did real work — avoided running two heavy 642-page
parses concurrently, per the earlier crash concern). Result: 642 records,
**41/47 counties** attributed — same "converges toward the 2020_21 style"
pattern as 2022_23, and the best count yet.

6 counties missing this time (Baringo, Elgeyo-Marakwet, Kiambu, Laikipia,
Nairobi City, Tana River) — a different set than 2022_23's 4, confirming
this era's header-wrap quirk isn't tied to specific counties, it's
essentially random depending on how each county's own table happens to
wrap. Root-caused for Baringo (page 40) as representative: heading
correctly detected at page 34 ("baringo"), but the actual department table
at page 40 is rejected by `is_department_table_header()` — header reads
`'Exchequer\nIssues (Kshs. )'`, same newline-between-words bug as
Samburu's in 2022_23. Confirms this is a recurring, general problem in this
era's PDFs, not a one-off.

New observation: this era's column headers read `"(Kshs.)"` (plain
shillings) instead of `"(Kshs. Million)"` used in every other era checked
— the raw numbers here are ~1,000,000x larger. Not yet confirmed how far
back this units change goes or whether `extract_departments.py` handles it
correctly (values would silently be off by a factor of a million if the
extraction assumes Kshs. Million everywhere) — needs checking before
Phase 4 rollout reaches this era.

Also noticed one spurious county-heading match at page 4 ("meru") before
the real content starts (page 34's genuine "baringo" heading overwrites it
harmlessly here) — worth being aware of as a false-positive risk in
`detect_county_heading()`, though it didn't cause a wrong attribution in
this run since a correct heading followed immediately after.

### Phase 3 summary (closed 2026-09-17)

Five eras sampled (2013_14, 2016_17, 2019_20, 2022_23, 2024_25) against the
2020_21 Q3 baseline. Findings, from most to least severe:

1. **2013_14 (and possibly nearby years): no department-level data exists
   at all.** Scope question for the user/stakeholders, not a code fix —
   see that era's entry above.
2. **2019_20: mixed table types + unreliable county co-location.** Needs a
   stricter table-shape filter and a fundamentally different
   county-attribution strategy. The hardest remaining problem.
3. **2016_17: different heading style (table-caption-based, county name
   first).** Needs a second, era-specific detection pattern — a genuine
   second code path, not a tuning fix. ~43/47 counties reachable once
   built.
4. **2022_23 and 2024_25: same report shape as the 2020_21 baseline**, but
   both lose several counties (4 and 6 respectively, different counties
   each time) to the same narrow bug: `is_department_table_header()`'s
   exact-substring matching breaks when the source PDF's own text wrapping
   puts a newline where a space should be between two required words
   (e.g. "Exchequer" / "Issues"). This is the cheapest fix of everything
   found in Phase 3 — normalize whitespace before the substring checks —
   and would likely recover most or all of the missing counties in both
   eras immediately.
5. **2024_25 also changes units** ("Kshs." vs "Kshs. Million") — unconfirmed
   how far this extends, needs checking separately.

Not sampled: 2017_18, 2018_19, 2020_21 Q1/Q2/Q4, 2021_22, 2023_24, or any
quarter other than Q1/Q3 — Phase 4's per-PDF rollout is where those get
exercised for real, not further one-off sampling.

**Scope boundary check (2014_15, 2015_16) — checked 2026-09-17, before
starting Phase 4:** user asked to confirm exactly where department-level
data starts, rather than assuming it from 2013_14 alone.
- `2013_14` — **all 4 quarters checked, 0 department tables in every one.**
  Genuinely out of scope, not a Q1-only artifact.
- `2014_15` Q1: **0 department tables**, same shape as 2013_14 (county-level
  summary tables + narrative prose only).
- **Correction (same day):** the first pass of this check only ran
  2014_15 Q1 and concluded the whole *year* was out of scope from that one
  quarter — the user caught this from memory ("2014_15 did have some
  department tables") and asked for a recheck. That conclusion was wrong.
  Checking all 4 quarters of 2014_15 individually:
  - Q1: 0 tables (as above)
  - Q2: **152 records**, `Counties: 2` (broken attribution). Also a new,
    not-yet-investigated corruption pattern: department names are missing
    their first letter (e.g. "Ducation, Sports and Ocational Training"
    instead of "Education, Sports and Vocational Training" — note the V
    is dropped too, so it's not simply "first character of the string",
    more likely a font/extraction artifact specific to this PDF).
  - Q3: only **13 records total**, `Counties: 1` — far below the ~600-700
    record scale seen elsewhere; report likely has a different, much
    smaller table shape this quarter, not diagnosed further yet.
  - Q4: **622 records**, `Counties: 1`, closer to full corpus scale.
  So **2014_15 is in scope for Q2-Q4**, out of scope only for Q1 — the
  per-quarter, not per-year, granularity matters here. `2013_14` remains
  fully out of scope (confirmed across all 4 quarters, not just Q1).

**Process lesson, on top of the one already in this file:** don't
generalize a whole year's scope from one quarter, even when Phase 3's own
per-era sampling method (one Q1 per era) was deliberate and worked fine
for *diagnosing report-shape drift*. Report shape drifts by era, but
whether department tables exist at all can apparently change
quarter-to-quarter within a single year — a different question that needs
per-quarter, not per-era, checking. Applies to Phase 4e's full rollout:
track per-PDF, not per-year.

- `2015_16` Q1 (not re-verified across other quarters yet — flagged for
  Phase 4e): department tables **do** exist (380 records, 232 unique
  department labels across all counties combined) — first year with any
  quarter confirmed to have them via Q1. County attribution is completely
  broken, same failure class as 2016_17/2019_20: every table logged "for
  county: Unknown" / "for None", final result `Counties: 1`. Also 8 new
  (unexplained) total-row mismatches. Not the same heading style as
  2016_17's `"Table 3.3: Baringo County, ..."` caption pattern (not
  confirmed by direct inspection yet, only inferred from 0 heading matches)
  — may be a sixth distinct report shape, or a variant of one already
  found. Not diagnosed further here; Phase 4c/4d territory.

**Conclusion: 2013_14 is confirmed fully out of scope (all 4 quarters).
2014_15 Q1 is out of scope; Q2-Q4 are in scope** (department tables exist,
with their own quality issues to fix). 2015_16 onward is in scope, starting
from a broken-attribution state consistent with the rest of the
pre-2020ish corpus. The 46-PDF corpus count in Scope above is a *file*
count (PDFs that exist on disk) and doesn't change — but of those 46, 5 are
now confirmed to have **no department-level data extractable at all**
(2013_14 all 4 quarters + 2014_15 Q1), leaving 41 realistically in scope
for this pipeline. Worth a per-PDF scope pass in Phase 4e rather than
assuming every remaining PDF has extractable data just because it's not
2013_14/2014_15-Q1.

### Phase 4 — Roll out across the full 46-PDF corpus (opened 2026-09-17)
- Run extraction per-PDF (not blind `--all`) so failures are attributable to
  a specific year/quarter
- Track per-year: table count vs. 47 expected, county coverage, record
  counts (mirror OSR's per-year/value-consistency tests)
- Fix fallout year-by-year rather than trying to handle all years upfront

**4a. Whitespace-tolerant header matching — done and verified 2026-09-17.**
`is_department_table_header()` built `header_text` via `' '.join(cell for
cell in row)` but never normalized whitespace *inside* a cell, so a PDF
line-wrap like `"Exchequer\nIssues"` (single cell, embedded newline) failed
the `'exchequer issues'` substring check even though the phrase was
genuinely present — exactly the Phase 3 root cause for 2022_23/2024_25's
missing counties. Fix: `re.sub(r'\s+', ' ', cell).strip()` on each cell
before joining. `has_recurrent_development_structure()` checks single
words (`'rec'`/`'dev'`) so wasn't affected and needed no change.
Verified: `pytest department/ -m "not integration"` still 34/34 green;
re-ran both previously-sampled eras:
- 2022_23 Q1: 43/47 → **44/47** counties (627 → 638 records). Recovered:
  samburu (confirmed root cause in Phase 3 was exactly this newline-wrap).
- 2024_25 Q1: 41/47 → **45/47** counties (642 → 702 records). Recovered 4
  counties.

**Bug initially suspected while verifying 4a — heading-to-table page-gap
misattribution — investigated 2026-09-17 and disproven for these cases.**
The 3 counties still missing from 2022_23 (marsabit, tana_river, wajir) and
2 from 2024_25 (kiambu, laikipia) were initially hypothesized to be a
`current_county`-tracking bug: `find_department_tables()`
(extract_departments.py:747) tracks `current_county` as "last heading seen
anywhere on any prior page," with no distance limit, so if a *subsequent*
county's heading appears in the gap between one county's heading and its
own (much later) table, the table could in principle get silently
attributed to the wrong county instead of the right one.

**Direct page-content verification (not just re-running the extractor)
shows this is not what's happening for any of these 5 counties**, in
either PDF:
- **2022_23 tana_river/tharaka_nithi**: the table at pages 435-436 (the one
  hypothesized to be Tana River's, stolen by Tharaka Nithi) is genuinely
  Tharaka Nithi's own table — its own figure caption on page 435 literally
  reads "Tharaka Nithi County, Operations and Maintenance Expenditure," and
  the narrative section numbering (3.42.3) confirms it. Tana River's own
  section (pages 428-434, heading "3.41 County Government of Tana River")
  contains only revenue/exchequer/public-funds tables — no 11-column
  department table candidate at all, not even one that fails the header
  check. Same finding for **wajir/west_pokot**: page 505's table caption
  literally reads "Table 3-222: West Pokot County, Budget Allocation and
  Absorption Rate by Department" — genuinely West Pokot's, not stolen from
  Wajir, whose own section (pages 496-504) has no department-table
  candidate either.
- Scanned all 44 correctly-attributed tables in the 2022_23 PDF against
  page-local county name mentions (captions/narrative) as an independent
  ground truth: zero real mismatches (2 initial hits were false positives
  from a prior-page text-bleed artifact in the check script itself, not
  the extractor).
- **2024_25 kiambu/laikipia**: even more conclusively rules out
  misattribution — there is **no intervening county heading at all**
  between kiambu's heading (page 191) and the next county's (kilifi, page
  202), or between laikipia's (page 281) and lamu's (page 295). A table
  can't get "stolen" by a heading that never appears in the gap. Instead, a
  genuine 11-column department table candidate exists in both gaps (Kiambu
  page 197, Laikipia page 287) and was being rejected by
  `is_department_table_header()` for an unrelated reason — see the
  dehyphenation fix below ("4a-2").

**Conclusion: tana_river and wajir (both PDFs sampled) genuinely have no
department-level table in the source document this quarter** — a
data-availability gap in the same class as 2013_14/2014_15 Q1's scope
question, not an extraction bug. Nothing to fix in code for these two;
worth a future per-PDF scope note if the pattern holds across other
quarters. The `current_county`-has-no-page-distance-limit code path is
still a latent structural risk worth hardening eventually (a future PDF
layout could trigger it for real), but it is **not** the cause of any bug
observed so far and is downgraded from "next priority" accordingly.

**4a-2. Header dehyphenation fix (2026-09-17) — this is what actually
explains kiambu/laikipia (and, as a side effect, most of marsabit's
issue).** Real cause: `is_department_table_header()`'s whitespace
normalization (4a) collapses newlines to spaces but does nothing about a
header that wraps *mid-word* with a hyphen, e.g. Kiambu's own header (page
197) reads `"Expen-\nditure to\nExchequer\nIssues (%)"` and
`"Absorp-\ntion rate\n(%)"` — after 4a's whitespace collapse these become
`"expen- diture to exchequer issues"` and `"absorp- tion rate"`, still two
unmatched fragments, breaking the `'expenditure to exchequer'` and
`'absorption'` substring checks. This is the identical artifact already
fixed once for department *names* in `clean_department_name()` (see
Resolved) — a hyphen immediately followed by whitespace is always a
line-wrap artifact, never a genuine compound (which never has a space after
the hyphen) — just hitting a second function. Fix: extracted the
dehyphenation regex into a shared module-level `dehyphenate()` function (no
longer duplicated inline in `clean_department_name()`) and applied it in
`is_department_table_header()`'s header-text normalization too. Verified:
`pytest department/ -m "not integration"` 36/36 green (2 new regression
tests added, real header rows pulled from Samburu (whitespace-wrap, 4a) and
Kiambu (hyphen-wrap, 4a-2)); full re-run recovers 1 more county in 2022_23
Q1 (44→45/47 — marsabit, via its other columns crossing the 5/6-pattern
threshold even without fixing its own separate inserted-word issue) and 2
more in 2024_25 Q1 (45→47/47 — **full coverage**, kiambu and laikipia both
recovered). Only tana_river and wajir remain missing in 2022_23 (confirmed
above to be a genuine no-table-in-source scope gap, not a code bug).

**4a-3. Cross-PDF regression tripwire (2026-09-17) — answers "how do we know
bug-hunting across eras doesn't quietly regress a PDF we already fixed."**
Before this, only the 2020_21 Q3 baseline had a pinned integration assertion
(`test_integration_47_counties`); the improved 2022_23/2024_25 counts from
4a/4a-2 existed only as prose above, not as anything pytest checked. A future
fix aimed at, say, 4c's caption-heading problem could have silently dropped
2024_25 back below 47/47 and nothing would have caught it short of manually
rerunning that specific PDF. Added `test_department_regression.py`: a
`@pytest.mark.integration` test parametrized over
`REGRESSION_BASELINES = [(year, quarter, min_counties, min_records), ...]`,
currently covering the three PDFs already brought to a known-good state this
phase (2020_21/03, 2022_23/01, 2024_25/01). These are floors, not exact pins
— landing above is fine, landing below fails the suite. Verified passing
2026-09-17: `pytest department/test_department_regression.py -m integration -v`
→ all 3 green (`2020_21-03-47-677`, `2022_23-01-45-651`, `2024_25-01-47-728`,
352s). Rule going forward: whenever a fix improves a PDF already in this
list, bump its floor upward (only after re-verifying the new count, never
just to make a test pass); whenever a fix touches a *new* PDF for the first
time, add it as a new row once its current count is confirmed. Also added
`test_dehyphenate.py` (9 cases, fast) as direct unit coverage for the new
`dehyphenate()` helper itself, addressing the same "are new functions
tested" gap at the function level rather than only the corpus level.

**4b. Units normalization (2024_25 "Kshs." vs "Kshs. Million") — done and
verified 2026-09-18.** Added module-level `detect_unit_scale()`: scans a
table's header rows for "million" vs. a bare "kshs" (order matters —
"kshs. million" contains "kshs." as a substring) and returns 1.0 or 1e-6.
Wired into two places, both of which needed it independently:
- `process_department_table()` — scales `budget_rec/dev`,
  `exchequer_rec/dev`, `expenditure_rec/dev` (the 6 monetary columns) by
  the detected factor. `expenditure_to_exchequer_*` and
  `absorption_rate_*` are percentages, not amounts, so they're
  deliberately left unscaled.
- `validate_totals()` (new `unit_scale` param, default `1.0`) —
  `find_total_row()` reads the Total row fresh from the raw table, in the
  table's original unit, so it needs the identical scaling
  `process_department_table()` already applied to `dept_records` or every
  plain-Kshs. era would spuriously fail the sum-mismatch check by 1e6.
  Missing this on the first pass caused widespread false-positive
  mismatches across 2024_25 Q1 (e.g. baringo, bungoma, every county) —
  caught by re-running the real PDF after the first fix, not by the fast
  suite (which uses synthetic tables and wouldn't have caught a
  real-table-shape interaction). Fixed by computing `unit_scale` once in
  `extract_all_departments()` and passing it through.

Verified against the real 2024_25 Q1 PDF (Baringo, County Assembly,
page 41): raw header reads "Budget Allocation\n(Kshs.)" / "Exchequer\nIssues
(Kshs. )" / "Expenditure\n(Kshs.)" — confirmed plain Kshs., not Million, by
direct pdfplumber inspection. Raw `budget_rec=880.13` correctly scales to
`0.00088013`; `expenditure_to_exchequer_rec=100.0` and
`absorption_rate_rec=10.0` correctly pass through unscaled. Record/county
counts unaffected (728/47, same as pre-fix) — scaling only changes
magnitude, not which rows get extracted, which the
`test_department_regression.py` floor confirms
(`2024_25-01-47-728` still passes, 241s). New unit tests in
`test_detect_unit_scale.py` (3 cases: Million header → 1.0, plain-Kshs
header → 1e-6, no-unit-string header → 1.0 + warning), fast suite now
48/48.

One remaining total-row mismatch surfaced post-fix — **bungoma** (5 of 6
monetary fields, ~3.6% relative diff, e.g. departments sum to 0.0102375
vs. reported total 0.0106211, both in Kshs. Million after scaling).
Confirmed this is *not* a unit-scaling artifact: the relative-diff check
is scale-invariant (both sides get the same 1e-6 factor), so this
mismatch would show up identically whether or not 4b's fix existed. It's
the same class of genuine small source-data/extraction discrepancy as the
2020_21 baseline's 64 `KNOWN_SOURCE_ISSUES.csv` entries — not
root-caused yet, folded into the existing "40 new (unexplained) issues in
2024_25" backlog item below rather than Phase 4b's scope.

**4c. Second heading-detection path for 2016_17-era caption style — done
and verified 2026-09-19.** Added `_detect_county_from_caption()`, tried by
`detect_county_heading()` only as a fallback when the primary "County
Government of X" pattern finds nothing on the page (so it can't interfere
with eras where that pattern already works). Matches `"Table 3.X: <County>
County ... Budget Performance by Department"`, tolerating source-document
inconsistencies confirmed by direct inspection of the 2016_17 Q1 PDF:
missing colon after the table number (`"Table 3.54 Kwale County, ..."`),
no space after the colon (`"Table 3.102:Nyandarua County, ..."`), and
`"County of Budget Performance..."` instead of `"County, Budget
Performance..."` (Elgeyo Marakwet, Garissa, Mandera — these are exactly
the 4 counties Phase 3's exploratory regex scan couldn't place, now
resolved). Also required loosening the caption-content check from an
exact `"budget performance by department"` substring down to just
`"budget"` + `"performance"` both present (still safely excludes this
report's other Table 3.X captions, e.g. revenue/conditional-grants tables,
which contain neither word) — two more real counties, Meru and Taita
Taveta, have their own one-off garbled captions
(`"Budget and Budget Performance Analysis by "` /
`"Budget Performance by  2016/17"`, both confirmed genuine in the source
PDF) where the word "Department" itself never appears on the caption line
at all. Table-of-contents entries (same caption text, pages 12-14) are
excluded by skipping any line containing a `\.{3,}` dot-leader, which
every TOC entry has and no real-page caption does.

Verified against the real 2016_17 Q1 PDF: county attribution went from
`Counties: 1` (broken, see Phase 3) to **47/47**, 611 records. All 3
previously-verified regression baselines (2020_21/03, 2022_23/01,
2024_25/01) re-ran clean afterward — no regression from adding the
fallback path. 2016_17/01 added as a new floor to
`test_department_regression.py` (`min_counties=47, min_records=611`) and
passes on its own (44s). 8 new unit cases added to
`test_sequential_county.py::test_caption_based_county_pattern`, using the
exact real caption strings above (not invented) plus a TOC-entry negative
case and an unrelated-Table-3.X negative case; fast suite now 49/49.
Produced 75 new (unexplained) validation issues (25 absorption-rate, 34
expenditure-ratio, 16 total-row, incl. kitui and laikipia sum mismatches)
— not yet investigated, folded into the existing per-era backlog item
below rather than this phase's scope.

Not yet checked: whether this same caption pattern (with the same
quirks) holds across 2016_17's other 3 quarters, or other pre-2020 years
using this report style — Phase 4e's full rollout is where that gets
exercised, not further one-off sampling here.

**4d. 2019_20/2015_16-era attribution — done and verified 2026-09-19.**
Re-investigated from scratch against the *current* codebase (which already
includes 4a/4b/4c) rather than trusting Phase 3's original pre-4c
diagnosis, which turned out to be stale for both eras.

**2019_20 Q1 needed no code change at all.** A full page-by-page scan (not
just re-running the extractor and trusting the summary line) showed **44/47
counties correctly attributed, 619 records, 399 departments, zero
misattribution, and zero false-positive matches on Programme/Sub-Programme
tables** — the existing column-count filter in `is_department_table_header()`
(9–13 columns) already excludes those 4-6-column tables; Phase 3's "gets
misclassified as department tables" claim did not reproduce. The 3 missing
counties — kisumu, mandera, taita_taveta — were each individually confirmed
via direct page inspection to have no 11-column department table anywhere in
this quarter's source PDF: the same class of genuine data-availability gap
already established for tana_river/wajir in 4a, not an extraction bug. Added
as a new regression floor: `2019_20-01-44-619` (a ceiling, not just today's
floor — see reasoning in `test_department_regression.py`).

**2015_16 Q1 had a real bug, root-caused to two distinct sub-causes, both
in `_detect_county_from_caption()`.** Before any fix, the current codebase
(4c's caption fallback included) already reached 38/47 counties — much
better than Phase 3's original "Counties: 1" — but 9 were missing (embu,
kajiado, kericho, kilifi, machakos, mombasa, nandi, samburu, trans nzoia),
and unlike 2019_20 this included a genuine misattribution: Embu's real
table (page 77, its own caption literally reads "Table 3.6: Embu County,
...") was silently mislabeled as "elgeyo marakwet" (stale `current_county`
carried over from the prior county) because Embu's own heading was never
detected. Direct inspection of `extract_text_with_font_sizes()` output for
all 9 pages found every case fell into one of two causes, never anything
unexplained:

1. **Caption line-wrap.** The caption itself splits across two extracted
   lines, separating "budget" from "performance"/"department" — e.g. Embu's
   `"Table 3.6:  Embu County, ... FY 2015/16 Budget"` / `"  Performance  by
   Department"` (confirmed for embu, machakos, samburu, kericho). The old
   single-line-only check could never see both halves at once.
2. **Typo or wording variant of "performance."** `"Perfomance"` (kilifi,
   trans nzoia), `"Peformance"` (mombasa) — both missing an 'r' — and
   nandi's caption, which never says "performance" at all
   (`"Annual Budget and Expenditure by Department"`). kajiado combines a
   `"perfomance"` typo *and* a line-wrap, needing both fixes together.

No Programme/Sub-Programme-shaped false positives turned up in this era's
scan either (every matched table was 11 columns) — like 2019_20, the
"table-shape filter" half of this phase's originally-scoped work needed no
change; only the attribution strategy did.

Fix, in `_detect_county_from_caption()`: (1) build a 2-line sliding window
(current line joined with the next) instead of checking each line in
isolation, for both the `Table\s+3\.\d+...County\b` regex and the content
precondition; (2) relax the content check from requiring literal `"budget"`
AND `"performance"` to `"budget"` AND (`"performance"` OR `"department"`).
Verified the OR-relaxation doesn't reopen a false positive on 4c's own
Meru/Taita Taveta cases (2016_17), whose captions have "performance" but
never "department" on the caption line, per 4c's existing note — those
still gate correctly on "performance" alone.

Verified against the real 2015_16 Q1 PDF: county attribution went from
38/47 to **47/47**, 605 records, 343 departments; Embu's table is no longer
mislabeled as elgeyo marakwet. All 4 pre-existing regression baselines
(2020_21/03, 2022_23/01, 2024_25/01, 2016_17/01) re-ran clean afterward —
no regression from widening the caption fallback. 2015_16/01 added as a new
floor (`2015_16-01-47-605`). 9 new unit cases added to
`test_sequential_county.py::test_caption_based_county_pattern_2015_16`,
using the exact real caption strings above (not invented); fast suite now
50/50.

Produced 32 new (unexplained) validation issues (6 absorption-rate, 10
expenditure-ratio, 16 total-row) — not yet investigated, folded into the
existing per-era backlog item below rather than this phase's scope.

**4d addendum — first pass at the 2015_16/2019_20 "new (unexplained)
issues" backlog (2026-09-19).** `validate_department_data()`'s log line
only prints the first 5 issues (`extract_departments.py:1299`), so the 32
(2015_16) and 26 (2019_20) counts reported above were never actually
inspected in full until now. Pulled the complete lists directly (not from
the truncated log) and cross-checked the more extreme ones against each
table's raw `page.extract_tables()` output. Two concrete findings, one
confirmed pattern still open:

- **Laikipia 2019_20 Q1 — likely a single garbled source cell, not yet
  fully confirmed.** `expenditure_rec` for "County Health & Sanitation
  Services" (page 170) reads literally `'14,658,73'` in the raw table —
  one fewer digit than a normal thousands-grouped Kshs figure. Given
  budget=82.05M, exchequer=28.09M, and the *reported* absorption rate of
  17.9%, the expected expenditure is ~14.66M, and `14,658,73` parses as
  the right leading digits for `14,658,730` (i.e. Kshs 14,658,730 ≈
  14.66M) — so the most likely explanation is a dropped trailing digit in
  the source PDF's own printed table, not an extraction bug. This is
  inference from the surrounding numbers, not confirmed against the
  rendered page image the way `KNOWN_SOURCE_ISSUES.csv` entries normally
  are — flagged here rather than added to that CSV. This single cell
  explains both of Laikipia's wild-looking symptoms: the county-level
  `expenditure_rec` sum mismatch (departments summing to 1,466,550.3
  against a reported total of 692.0) and the nonsensical 1,786,560.6%
  calculated absorption rate for that one department.
  - **Idea for later, not scoped/implemented now:** a general
    "best-guess correction" registry (distinct from
    `KNOWN_SOURCE_ISSUES.csv`, which only *labels* a mismatch as known —
    this would *substitute* an inferred corrected value, e.g. via a
    digit-count/magnitude sanity check against the row's own
    budget/exchequer figures) could catch this class of error
    automatically instead of one-off manual notes. Worth scoping as its
    own phase once there's a second or third example to generalize from —
    one instance isn't enough to design the rule around yet.
- **Nairobi City / Homa Bay 2019_20 Q1 — probable row-shifted
  `absorption_rate_rec` column, needs page-image confirmation before
  trusting it.** In Nairobi City's raw table (page 238), the *reported*
  absorption rate on almost every row exactly equals the *correctly
  calculated* absorption rate of the row above it (e.g. County Public
  Service Board's own calculated absorption is 11.2%, budget/exchequer
  figures confirm it, but the raw table prints "11.2" next to the next
  row, Office of Governor, instead — and this cascades through most of
  the table). Homa Bay's 3 flagged rows show the identical signature.
  Consistent with a pdfplumber row-alignment artifact triggered by
  multi-line department-name cells shifting a column's apparent row
  boundary, but this is only checked against `extract_tables()` output so
  far — per this project's usual root-causing standard, it needs a
  `page.to_image()` rendering of the actual page before treating it as
  confirmed (could still be a genuine source-document misprint instead).
- **Tana River 2015_16 Q1 — messier, not explained.** 10 of the 32
  issues are Tana River `rec`-column absorption/ratio mismatches (page
  265). Several rows reconcile fine against their own budget/exchequer
  numbers (Executive, Finance, Cohesion, Agriculture, Trade), but several
  others (Health, Education, Gender, Environment, County Public Service
  Board, County Assembly) don't — and unlike Nairobi City, the mismatches
  don't cleanly resolve to a simple one-row shift when checked by hand.
  Needs page-image inspection, not yet attempted.

Not folding these into `KNOWN_SOURCE_ISSUES.csv` yet — that file is
reserved for issues confirmed via rendered-page-image inspection (see
Phase 1), and only the Laikipia case has strong circumstantial evidence;
the other two are still open questions. Revisit with page rendering before
Phase 4e's full 46-PDF rollout, since a real row-alignment bug (if that's
what Nairobi City/Homa Bay turns out to be) could be silently corrupting
other PDFs too, not just these two.

### Phase 5 — Validation baseline & documentation
- Document a validation baseline (expected record counts per year, known
  caveats, tolerance thresholds) similar to OSR's validation docs
- Fix README's incorrect setup/cwd instructions
- Keep this file (TODO.md) current as work progresses — the whole reason
  this rewrite happened is that the previous version had gone stale

### Phase 6 — Commit
Phase 1 landed in `ae945ca`, Phase 2 in `a333f17`, Phase 3 diagnosis in
`a329956`, and the 2014_15 scope fix + bug tracker in `2341e48`. Phase 4a
(whitespace/hyphen header-matching fix, regression tripwire) landed in
`9176ad8` — verified against the fast suite (45/45) and all 3 regression
baselines (47/677, 45/651, 47/728) immediately before committing.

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
