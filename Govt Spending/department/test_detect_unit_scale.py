"""
Regression tests for detect_unit_scale() - Phase 4b (TODO.md). Confirms
plain "(Kshs.)" tables (2024_25-era) get a 1e-6 scale factor to normalize
to this pipeline's Kshs. Million convention, while "(Kshs. Million)"
tables (everywhere else) get 1.0, i.e. left alone.

Runs in milliseconds, no PDF required - same fast-feedback rationale as
test_dehyphenate.py.
"""

import logging

from extract_departments import detect_unit_scale


# Real header shape from the 2020_21 Q3 baseline (most of the corpus).
MILLION_HEADER = [
    ['Department', 'Budget Allocation (Kshs.\nMillion)', None,
     'Exchequer Issues (Kshs.\nMillion)', None, 'Expenditure\n(Kshs. Million)',
     None, 'Expenditure to\nExchequer Issues\n(%)', None,
     'Absorption\nrate (%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['County Assembly', '687.93', '17.10', '475.72', '7.36', '459.45', '7.36',
     '96.6', '100.0', '66.8', '43.0'],
]

# Real header shape from 2024_25 Q1 page 41 (Baringo).
PLAIN_KSHS_HEADER = [
    ['Department', 'Budget Allocation\n(Kshs.)', None,
     'Exchequer\nIssues (Kshs. )', None, 'Expenditure\n(Kshs.)', None,
     'Expenditure\nto Exchequer\nIssues (%)', None, 'Absorption\nrate (%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['County Assembly', '880.13', '40', '86.40', '-', '86.40', '-', '100', '-', '10', '-'],
]

NO_UNIT_HEADER = [
    ['Department', 'Budget Allocation', None, 'Exchequer Issues', None,
     'Expenditure', None, 'Expenditure to Exchequer Issues (%)', None,
     'Absorption rate (%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
]


def test_detect_unit_scale_million_header_returns_one():
    assert detect_unit_scale(MILLION_HEADER) == 1.0


def test_detect_unit_scale_plain_kshs_header_returns_1e6_divisor():
    assert detect_unit_scale(PLAIN_KSHS_HEADER) == 1e-6


def test_detect_unit_scale_missing_unit_defaults_to_one_and_warns(caplog):
    with caplog.at_level(logging.WARNING):
        assert detect_unit_scale(NO_UNIT_HEADER) == 1.0
    assert "assuming Kshs. Million" in caplog.text
