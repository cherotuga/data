"""
Cross-PDF regression tripwire for the county/record counts each sampled PDF
has already reached in TODO.md's Phase 3/4 narrative.

Why this exists: Phase 4 fixes so far (whitespace/hyphen tolerance in
is_department_table_header()) each affected multiple PDFs across different
eras at once. Without this, a future fix aimed at one PDF could silently
regress a different, already-improved PDF - nobody would notice except by
manually rerunning it and reading log output, which is exactly the kind of
unverified-claim risk TODO.md's own process note warns about.

These are floors, not exact pins: a count landing ABOVE the floor (a further
improvement) is fine and doesn't need this file updated. A count landing
BELOW the floor is a real regression and must fail. Bump a floor upward only
after deliberately re-verifying the new, higher count (same rule TODO.md
uses for its own narrative claims) - never just to make a failing test pass.

Needs the real PDF corpus (not present on every checkout, and each of these
is large - 2024_25 Q1 alone is 642 pages) - integration-marked, skips
cleanly when the PDF isn't there. Now covers 40 of the 46 corpus PDFs
(see the exclusion note above REGRESSION_BASELINES for the other 6) and
takes real minutes sequentially; run with `pytest-xdist` (`-n auto`) or a
similar parallel runner if that becomes a problem, since each PDF's
extraction is fully independent.
"""
from pathlib import Path

import pytest

from extract_departments import DepartmentExtractor

# (year, quarter, min_counties, min_records) - see module docstring: floors,
# not exact pins. The six pre-Phase-4g rows below (2020_21/03, 2022_23/01,
# 2024_25/01, 2016_17/01, 2019_20/01, 2015_16/01) keep their original,
# individually-narrated history - see git blame for the per-PDF notes that
# used to live here.
#
# The remaining 34 rows were added in one pass (Phase 4g setup pass,
# 2026-09-25) by running extraction across the full 46-PDF corpus
# (department_corpus_sweep_results.csv, since deleted - it was a scratch
# artifact, not checked in) and floor-pinning whatever count the *current*,
# still-buggy code actually produced - per this file's own rule, these are
# floors on today's reality, not claims that the counts are correct. Several
# of Phase 4f's 21 cataloged bugs are known to still be suppressing real
# counties on specific PDFs here (e.g. the caption-detection bug collapsing
# 2014_15/03, 2017_18/03, and 2019_20/03 down to a single "county"); fixing
# those bugs should legitimately push those floors up in Phase 4g, per the
# per-fix-cycle step 4 in TODO.md's Phase 4g section - don't raise them
# preemptively, only after re-verifying the improved count the same way this
# pass did.
#
# Three PDFs from the 46-PDF corpus are deliberately NOT floored here:
#   - 2013_14 (all 4 quarters) and 2014_15/01: confirmed zero department
#     tables in the source PDF itself (see TODO.md's "Scope boundary check"
#     note) - a genuine data-availability gap, not something a floor test
#     is meaningful for.
#   - 2017_18/02: no county-level PDF exists for this quarter at all
#     (national-only release, per TODO.md Phase 4e survey) - nothing to run.
#   - 2020_21/01: newly discovered during this setup pass - a malformed
#     source PDF crashes pdfplumber/pdfminer outright
#     (PSSyntaxError: "Invalid dictionary construct...") inside
#     extract_text_with_font_sizes() before any table is found. Not yet in
#     the Phase 4f bug catalog; needs a fix (e.g. catching the pdfminer
#     exception per-page and skipping the unparseable page) before this PDF
#     can be given a floor.
#
# Phase 4g fix cycle 1 (2026-09-25): subheader-relative Rec/Dev column
# mapping in process_department_table() (replacing fixed row[1..10]
# indices) plus widening is_department_table_header()'s column-count gate
# to (9, 16) - Phase 4f bug classes #1 (spurious-extra-column family) and
# #8 (column-count gate too narrow), fixed together since #8 alone would
# have let phantom-column-shifted rows through undetected. Floors bumped
# for the four PDFs re-verified to legitimately improve (previously-
# rejected or misread tables now recovered/corrected): 2015_16/03 (Trans
# Nzoia, 41->42 counties, 574->585 records), 2017_18/04 (Kitui's 13-column
# table now accepted, 616->631 records at the same county count),
# 2021_22/03 (West Pokot, 45->46 counties, 647->661 records - Uasin Gishu
# still missing, unrelated bug #11), 2022_23/03 (Turkana, 46->47 counties,
# 681->697 records). All other 36 floored PDFs re-ran with zero
# regressions (see test_rec_dev_column_mapping.py for the fix's unit
# tests).
#
# Phase 4g fix cycle 2 (2026-09-25): tolerant caption regex in
# _detect_county_from_caption() - Phase 4f bug class #2 (caption-regex
# gluing variants: dot-glued "Table.N:", fully-glued "TableN:",
# space-before-colon, missing space before/after "County", accented
# characters). Verified via a full parallel re-run of all 41 currently-
# floored/crashing PDFs (multiprocessing.Pool(processes=5),
# run_corpus_sweep.py, scratch-only) - zero regressions; every floored PDF
# landed at or above its existing floor, and 2020_21/01 still crashes with
# the same pre-existing pdfminer exception (unrelated, still unfloored).
# Floors bumped for the 8 PDFs the caption fix directly targets - in every
# case the record count is unchanged and only the county count rises,
# confirming the fix un-merges a fill-forward-misattributed table rather
# than recovering new rows: 2015_16/03 (42->46 counties, 585 records),
# 2015_16/04 (45->47 counties, 604 records), 2016_17/02 (44->46 counties,
# 597 records), 2016_17/04 (30->46 counties, 371 records - the largest
# single-PDF gain this phase, 16 dot/fully-glued captions in one corpus
# PDF), 2017_18/04 (46->47 counties, 631 records - Kitui's own fully-glued
# caption, on top of cycle 1's column-range fix for the same table),
# 2018_19/01 (44->46 counties, 641 records), 2018_19/04 (46->47 counties,
# 646 records), 2019_20/02 (43->47 counties, 658 records).
#
# This same full re-run also caught four more floor bumps that are NOT
# caused by cycle 2's caption fix - they're cycle 1's own subheader-
# relative column-mapping fix (bug #1), belatedly confirmed here because
# cycle 1's own regression sweep (an earlier, sequential run that was
# killed mid-flight for being redundant with this parallel approach - see
# TODO.md's Phase 4g narrative) never produced a complete, trustworthy
# result set to bump every eligible floor from. Recorded here rather than
# left stale, per this file's own "floors on current reality" rule:
# 2023_24/02 (46->47 counties, 684->703 records - nairobi's 14-column
# table, whose Bug Tracker entry was already marked Fixed under cycle 1's
# bug #1, is now confirmed recovered as a genuinely new county rather than
# zero records), 2014_15/02 (2 counties unchanged, 267->276 records),
# 2014_15/03 (1 county unchanged, 13->27 records), 2023_24/01 (45 counties
# unchanged, 673->674 records). The 2014_15/02 and 2014_15/03 rows stay at
# their visibly-wrong 2/1-county floor - that's the still-uncataloged-era
# caption bug (#9, no "3.N" section-number prefix this era uses at all),
# out of scope for cycle 2's fix, which only tolerates gluing/spacing/
# accent variants around the "Table 3.N:" pattern this era doesn't have.
#
# Phase 4g fix cycle 3 (2026-09-26): recover a department table's data-only
# continuation fragment when the header row(s) and data rows land in two
# separate pdfplumber table objects across a page boundary
# (_recover_orphaned_continuation_fragments(), called as a new Step 1.5 in
# find_department_tables()) - Phase 4f bug class #3 ("page-split family").
# The orphaned fragment never matches is_department_table_header() itself
# (no Rec/Dev subheader row of its own, whether headerless outright or with
# only the column-label row repeated), so previously it never even entered
# raw_department_tables for the existing merge logic to consider - the gap
# was entirely in what got collected, not in how continuations are merged
# once present. See test_page_split_continuation.py for unit tests built
# from the 4 originally-cataloged real-PDF instances.
#
# Verified via a full parallel re-run of all 40 currently-floored PDFs
# (multiprocessing.Pool(processes=5), run_corpus_sweep.py, scratch-only) -
# zero regressions/crashes; 2020_21/01 still crashes with the same
# pre-existing, unrelated pdfminer exception. The fix turned out to be far
# more broadly applicable than the 4 manually-cataloged instances: 26 of the
# 40 floored PDFs improved, confirming Phase 4e's manual survey (scope-only,
# not exhaustive) caught only a sample of this bug class's real footprint.
# Sanity-checked the largest and smallest deltas before trusting the sweep:
# re-ran 2024_25/03 (674->696 records, no county-count change) as two fully
# independent fresh-process extractions (isolated from any Python import-
# caching risk in the comparison script itself) to confirm the count really
# differs pre/post-fix, then confirmed the +22 records split evenly across
# mandera (+11) and turkana (+11) with plausible, non-duplicated department
# names in both. Also confirmed the "bungoma budget_rec/budget_dev/
# exchequer_rec/exchequer_dev sum mismatch" warning the same run logs is
# unrelated to this fix - bungoma's 17 records and every figure are
# byte-identical pre- and post-fix, so it's a pre-existing, uncatalogued
# source-data discrepancy for validate_department_data() to flag on its own
# track, not something this fix introduced or worsened.
#
# Floor bumps (county count unchanged unless noted): 2016_17/04 (Busia,
# 46->47 counties, 371->619 records - the largest single-PDF gain of any
# cycle so far), 2020_21/04 (bungoma, 671->678), 2021_22/01 (kakamega,
# 683->688), 2022_23/04 (Tana River, 46->47 counties, 658->683) - the 4
# originally-cataloged instances - plus 22 more PDFs the same fix
# incidentally recovers: 2020_21/03 (677->678), 2022_23/01 (651->656),
# 2024_25/01 (728->742), 2019_20/01 (619->624), 2015_16/03 (585->587),
# 2015_16/04 (604->608), 2016_17/02 (597->606), 2016_17/03 (580->607),
# 2017_18/01 (573->579), 2017_18/04 (631->636), 2019_20/02 (658->668),
# 2019_20/03 (672->687), 2021_22/03 (46->47 counties, 661->684), 2021_22/04
# (659->688), 2022_23/02 (678->690), 2022_23/03 (697->703), 2023_24/01
# (674->695), 2023_24/02 (703->725), 2023_24/03 (703->712), 2023_24/04
# (701->705), 2024_25/02 (706->726), 2024_25/03 (674->696).
#
# Phase 4g fix cycle 4 (2026-09-26): replace find_data_start_row()'s
# first-cell substring check (`any(keyword in first_cell for keyword in
# ['department', 'rec', 'dev'])`) with the existing is_likely_header_row()
# whole-row heuristic - Phase 4f bug class #5. The substring check tripped
# on any department name merely *containing* "dev"/"department" (e.g.
# "Trade Development"), silently dropping that department as if it were a
# header row; the whole-row heuristic instead weighs numeric-data cells
# against header-keyword cells across the *entire* row, so a data row with
# one such name cell but several numeric metric cells is correctly told
# apart from a genuine header/subheader row. See
# test_find_data_start_row.py for unit tests built from all 6 originally-
# cataloged real-PDF instances.
#
# This surfaced a second, previously-latent bug in is_likely_header_row()
# itself, exposed only because this is the first call site to invoke it
# against a row shaped like 2014_15/02's data (percent-suffixed ratio
# cells, e.g. "64%", alongside "-" placeholder cells): the percent sign
# matched the function's own 'rate (%)' header keyword, so a row's
# percent-formatted ratio cells were miscounted as header text rather than
# numeric data, tipping a genuine data row (Ounty Assembly, page 80) into
# being misclassified as a header and silently dropped - caught by the
# initial full-corpus sweep (2014_15/02 regressed 276->275, the only
# failure among 49 tests). Fixed by recognizing an "N%"-shaped cell as
# numeric before falling through to the keyword/text branch; re-verified
# 2014_15/02 restored to exactly 276 records via direct extraction, and
# re-ran the full 46-PDF sweep clean (49 passed, 0 failed) before bumping
# any floors.
#
# Floor bumps (county count unchanged for all 5): 2018_19/03 (kisii,
# 647->651), 2022_23/02 (tharaka nithi, 690->692), 2022_23/03 (homa bay,
# 703->705), 2022_23/04 (homa bay, 683->686), 2024_25/02 (bungoma/kisumu,
# 726->730). 2014_15/02 stays at its existing 276 floor - the mid-cycle
# 275 was this fix's own transient regression (see above), not a
# legitimate new count to float the baseline from.
#
# Phase 4g fix cycle 8 (2026-09-27): recover Phase 4f bug class #4
# ("pdfplumber cell-merging glues/drops numeric columns") via two fixes
# needed together. (1) repair_glued_numeric_cells(), called from
# process_department_table()'s per-row loop: when a cell's text splits
# into 2+ whitespace tokens and the count of "extra" value-shaped tokens
# exactly matches the length of the contiguous None-cell run immediately
# following it, the extras are redistributed forward - deliberately
# conservative, so a glue/drop shape with no unambiguous matching None-run
# is left untouched. (2) find_data_start_row()'s numeric-detection scan
# widened from row[1:6] to row[1:] - taita taveta's gluing is severe
# enough that every real data row's idx 1-5 are None/glued for the whole
# table, so the old narrow scan found no numeric evidence anywhere except
# the Total row, returning data_start_row=15 and dropping the whole county
# regardless of fix (1), since repair_glued_numeric_cells() never got a
# chance to run on any row. See test_repair_glued_numeric_cells.py for
# unit tests built from both counties' real page.extract_tables() output.
#
# Verified via a full 46-PDF integration sweep (49 passed, 0 failed - zero
# regressions from widening find_data_start_row()'s scan range corpus-
# wide, not just for taita taveta). Isolated the change's effect further
# with a pre/post diff of 2023_24/03's complete data-quality-issue list
# (via git stash on extract_departments.py to get the pre-fix code path):
# the *only* difference is 5 new taita taveta total-row sum mismatches
# (budget_rec, budget_dev, exchequer_rec, exchequer_dev, expenditure_rec)
# - the expected fingerprint of recovering 12 of taita taveta's 13
# departments (the unrecovered 13th, "Public Service and Administration",
# means the department-sum no longer matches the printed Total row) -
# confirming no other county's extraction changed. Also re-verified Kilifi
# (2015_16/04) directly: County Assembly's expenditure_rec/dev and ratios
# match this file's own existing 47/608 floor exactly, unaffected by the
# find_data_start_row widening (its data-start detection was never wrong
# to begin with; only fix (1) applied there).
#
# Floor bumped for the 1 PDF that legitimately improved: 2023_24/03
# (46->47 counties, 712->727 records). 2015_16/04 stays at its existing
# 47/608 floor - unchanged by this cycle. Uasin Gishu's TOTAL-row
# character-interleaving variant (2022_23/03) remains open - its digits
# are interleaved character-by-character within single tokens (e.g.
# '6,913631..1664'), not whitespace-glued whole tokens, so
# repair_glued_numeric_cells()'s whitespace-split approach can't and
# shouldn't touch it; 2022_23/03 stays at its existing 47/705 floor.
REGRESSION_BASELINES = [
    ("2020_21", "03", 47, 678),
    ("2022_23", "01", 45, 658),
    ("2024_25", "01", 47, 744),
    ("2016_17", "01", 47, 612),
    ("2019_20", "01", 44, 624),
    ("2015_16", "01", 47, 606),
    # --- Phase 4g setup pass (2026-09-25), remaining 34 PDFs ---
    # 2014_15/02, /03, /04 bumped in fix cycle 9 (catalog bug #9, 2026-09-27):
    # caption-detection fix raised county/record counts. 2014_15/03 stays low
    # (3 counties) - it has its own, separate, still-open table-detection
    # gap (only 3 of ~47 tables found at all); bug #9 only fixed the
    # attribution of the tables that WERE already being found.
    #
    # 2014_15/02 and /04 floors held at these same values through fix cycle
    # 12 (catalog bug #22, 2026-09-29), but not trivially - cycle 12's first
    # pass regressed both (32->30 and 44->35 counties) via a latent bug in
    # _detect_county_from_caption()'s position return that the new
    # position-aware table/heading check exposed: a page-number footer
    # emitted first in content-stream order (page-bottom position) was
    # mistaken for the real caption's own position (page-top). Fixed within
    # the same cycle by anchoring the returned position on whichever
    # windowed line actually contains "County" text; both PDFs re-verified
    # via direct re-extraction to confirm they're back at these exact
    # pre-cycle counts, not just "no longer failing the floor".
    ("2014_15", "02", 32, 355),
    ("2014_15", "03", 3, 39),
    ("2014_15", "04", 44, 624),
    ("2015_16", "02", 47, 600),
    ("2015_16", "03", 47, 601),
    ("2015_16", "04", 47, 608),
    ("2016_17", "02", 47, 621),
    ("2016_17", "03", 47, 624),
    ("2016_17", "04", 47, 620),
    ("2017_18", "01", 44, 580),
    # 2017_18/03 bumped in fix cycle 11 (catalog bug #10, 2026-09-28): a
    # third detect_county_heading() fallback pattern for the bare
    # "<N>.<N> <County> County" section-heading style recovers all 47
    # counties (up from the county-1/"unknown"-bucket state fix cycle 9
    # left this PDF at). Record count unchanged at 635 - every record was
    # already being extracted, just misattributed. Floor stays at 47/635
    # after fix cycle 12 (catalog bug #22, 2026-09-29), which resolved the
    # caveat this comment used to document: 3 of these 635 records
    # (Baringo's own page-42 continuation table) were misattributed to
    # bomet, since its heading lands on the same physical page as that
    # continuation. Re-verified via direct re-extraction: baringo now has
    # 10 rows (up from 7) and bomet 15 (down from 18), same 47/635 totals.
    ("2017_18", "03", 47, 635),
    ("2017_18", "04", 47, 638),
    ("2018_19", "01", 46, 642),
    ("2018_19", "02", 47, 651),
    ("2018_19", "03", 47, 651),
    ("2018_19", "04", 47, 648),
    ("2019_20", "02", 47, 669),
    ("2019_20", "03", 47, 687),
    ("2019_20", "04", 47, 679),
    ("2020_21", "02", 47, 677),
    ("2020_21", "04", 47, 678),
    ("2021_22", "01", 47, 688),
    ("2021_22", "02", 47, 689),
    ("2021_22", "03", 47, 685),
    ("2021_22", "04", 47, 688),
    ("2022_23", "02", 47, 692),
    ("2022_23", "03", 47, 705),
    ("2022_23", "04", 47, 686),
    ("2023_24", "01", 47, 723),
    ("2023_24", "02", 47, 727),
    ("2023_24", "03", 47, 727),
    ("2023_24", "04", 47, 725),
    ("2024_25", "02", 47, 761),
    ("2024_25", "03", 46, 728),
]


def _pdf_path(year: str, quarter: str) -> Path:
    return Path(f"./{year}/{quarter}/county/{year}_{quarter}_county.pdf")


@pytest.mark.integration
@pytest.mark.parametrize("year,quarter,min_counties,min_records", REGRESSION_BASELINES)
def test_no_regression_on_sampled_pdfs(year, quarter, min_counties, min_records):
    pdf_path = _pdf_path(year, quarter)
    if not pdf_path.exists():
        pytest.skip(f"real corpus PDF not present in this checkout: {pdf_path}")

    extractor = DepartmentExtractor(str(pdf_path), year, quarter)
    df = extractor.extract_all_departments()

    county_count = df['county'].nunique()
    record_count = len(df)

    assert county_count >= min_counties, (
        f"{year}/{quarter}: county coverage regressed to {county_count} "
        f"(floor: {min_counties})"
    )
    assert record_count >= min_records, (
        f"{year}/{quarter}: record count regressed to {record_count} "
        f"(floor: {min_records})"
    )
