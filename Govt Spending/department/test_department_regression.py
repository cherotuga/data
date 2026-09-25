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
REGRESSION_BASELINES = [
    ("2020_21", "03", 47, 677),
    ("2022_23", "01", 45, 651),
    ("2024_25", "01", 47, 728),
    ("2016_17", "01", 47, 611),
    ("2019_20", "01", 44, 619),
    ("2015_16", "01", 47, 605),
    # --- Phase 4g setup pass (2026-09-25), remaining 34 PDFs ---
    ("2014_15", "02", 2, 267),
    ("2014_15", "03", 1, 13),
    ("2014_15", "04", 1, 622),
    ("2015_16", "02", 46, 587),
    ("2015_16", "03", 42, 585),
    ("2015_16", "04", 45, 604),
    ("2016_17", "02", 44, 597),
    ("2016_17", "03", 46, 580),
    ("2016_17", "04", 30, 371),
    ("2017_18", "01", 44, 573),
    ("2017_18", "03", 1, 633),
    ("2017_18", "04", 46, 631),
    ("2018_19", "01", 44, 641),
    ("2018_19", "02", 47, 650),
    ("2018_19", "03", 47, 647),
    ("2018_19", "04", 46, 646),
    ("2019_20", "02", 43, 658),
    ("2019_20", "03", 1, 672),
    ("2019_20", "04", 47, 678),
    ("2020_21", "02", 47, 677),
    ("2020_21", "04", 47, 671),
    ("2021_22", "01", 47, 683),
    ("2021_22", "02", 47, 689),
    ("2021_22", "03", 46, 661),
    ("2021_22", "04", 47, 659),
    ("2022_23", "02", 47, 678),
    ("2022_23", "03", 47, 697),
    ("2022_23", "04", 46, 658),
    ("2023_24", "01", 45, 673),
    ("2023_24", "02", 46, 684),
    ("2023_24", "03", 46, 703),
    ("2023_24", "04", 46, 701),
    ("2024_25", "02", 46, 706),
    ("2024_25", "03", 44, 674),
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
