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
cleanly when the PDF isn't there. Adds real minutes to
`pytest department/ -m integration`, on top of the existing ~10 min for the
2020_21 Q3 baseline.
"""
from pathlib import Path

import pytest

from extract_departments import DepartmentExtractor

# (year, quarter, min_counties, min_records) - see module docstring: floors,
# not exact pins. Current confirmed values as of 2026-09-17 (post 4a + 4a-2
# dehyphenation fix):
#   2020_21/03 - Phase 1/2 baseline, full 47/47 coverage (test_department_data.csv)
#   2022_23/01 - Phase 3/4a/4a-2: 43 -> 44 (4a) -> 45/47 (4a-2, marsabit).
#     tana_river and wajir confirmed to have no department table in this
#     quarter's source PDF at all (see TODO.md) - not a code bug, so 45 is
#     the correct ceiling here, not just today's floor.
#   2024_25/01 - Phase 3/4a/4a-2: 41 -> 45 (4a) -> 47/47 (4a-2, full coverage)
#   2019_20/01 - Phase 4d: 44/47, verified via direct page inspection that
#     kisumu/mandera/taita_taveta genuinely have no department table in this
#     quarter's source PDF - a data-availability gap (like tana_river/wajir
#     above), not a code bug, so 44 is the correct ceiling here.
#   2015_16/01 - Phase 4d: 38 -> 47/47 (2-line caption window + budget-AND-
#     (performance-OR-department) content check, see TODO.md)
REGRESSION_BASELINES = [
    ("2020_21", "03", 47, 677),
    ("2022_23", "01", 45, 651),
    ("2024_25", "01", 47, 728),
    ("2016_17", "01", 47, 611),
    ("2019_20", "01", 44, 619),
    ("2015_16", "01", 47, 605),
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
