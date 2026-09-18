"""
Regression tests for dehyphenate() - shared by clean_department_name()
(Phase 4, department-name corruption) and is_department_table_header()
(Phase 4a-2, header-matching corruption). See TODO.md Bug Tracker.

Runs in milliseconds, no PDF required - same fast-feedback rationale as
test_clean_numeric.py.
"""

import pytest
from extract_departments import dehyphenate


# Cases the bug fix specifically targets: a hyphen immediately followed by
# whitespace is a line-wrap artifact and must be rejoined.
@pytest.mark.parametrize("raw,expected", [
    ("Devel- opment", "Development"),
    ("Enter- prise", "Enterprise"),
    ("Expen- diture to Exchequer Issues (%)", "Expenditure to Exchequer Issues (%)"),
    ("Absorp- tion rate (%)", "Absorption rate (%)"),
    ("Ur- ban Development", "Urban Development"),
    ("Devel-\nopment", "Development"),  # raw newline, not yet whitespace-collapsed
])
def test_dehyphenate_rejoins_line_wrap_artifacts(raw, expected):
    assert dehyphenate(raw) == expected


# A genuine mid-word compound never has a space after the hyphen - must
# survive unchanged, since that's the only signal distinguishing it from a
# line-wrap artifact.
@pytest.mark.parametrize("raw", [
    "Co-Operative",
    "Agriculture, Livestock, Fisheries and Co-Operative Development",
    "Lands, Physical Planning",  # no hyphen at all
])
def test_dehyphenate_preserves_genuine_compounds(raw):
    assert dehyphenate(raw) == raw
