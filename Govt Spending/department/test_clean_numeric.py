"""
Regression tests for clean_numeric() - the numeric parsing fix from
Phase 1 of TODO.md.

Runs in milliseconds, no PDF required. This is the fast feedback loop for
"did this change break numeric parsing" - no need to reprocess the full PDF
to check this specific function.
"""

import pytest
from extract_departments import clean_numeric


# Cases the bug fix specifically targets (must now parse correctly)
@pytest.mark.parametrize("raw,expected", [
    ("66 .21", 66.21),      # stray space before decimal point
    ("3..11", 3.11),        # doubled decimal point
    (" 12 34 . 5 ", 1234.5),  # multiple embedded spaces
    ("48,75", 48.75),       # comma used as decimal point (Turkana raw table)
    ("146,0", 146.0),       # comma decimal point, single trailing digit
    ("22,72", 22.72),       # comma decimal point
])
def test_clean_numeric_fixes_malformed_values(raw, expected):
    assert clean_numeric(raw) == expected


# Cases that must NOT change behavior (pre-existing, working parsing)
@pytest.mark.parametrize("raw,expected", [
    ("1,234.56", 1234.56),   # thousands separator
    ("2,000", 2000.0),       # thousands separator, no decimal part
    ("100", 100.0),
    ("0.00", 0.0),
    (None, None),
    ("", None),
    ("-", None),             # lone dash means "no data"
    ("   ", None),
])
def test_clean_numeric_no_regression_on_known_good_values(raw, expected):
    assert clean_numeric(raw) == expected
