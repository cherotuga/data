"""
Regression tests for validate_department_data()'s absorption/ratio tolerance
- specifically the relative-tolerance fix from Phase 1 of TODO.md.

Runs in milliseconds, no PDF required, using synthetic records.
"""

import pytest
from extract_departments import DepartmentExtractor


def make_extractor():
    # __init__ requires the PDF to exist (FileNotFoundError otherwise) but
    # never opens/reads it - validate_department_data() takes plain dicts,
    # so this is still a fast, isolated unit test with no page processing.
    return DepartmentExtractor('./2020_21/03/county/2020_21_03_county.pdf', '2020_21', '03')


def record(**overrides):
    base = {
        'county': 'test county',
        'department': 'Test Department',
        'budget_rec': 100.0, 'budget_dev': 100.0,
        'exchequer_rec': 100.0, 'exchequer_dev': 100.0,
        'expenditure_rec': 100.0, 'expenditure_dev': 100.0,
        'absorption_rate_rec': 100.0, 'absorption_rate_dev': 100.0,
        'expenditure_to_exchequer_rec': 100.0, 'expenditure_to_exchequer_dev': 100.0,
    }
    base.update(overrides)
    return base


def test_small_magnitude_mismatch_still_flagged():
    # calculated 35.1% vs reported 40.0%: 4.9pp absolute, 12% relative -
    # exceeds both, must stay flagged (kilifi-style real discrepancy).
    r = record(budget_rec=1000.0, expenditure_rec=351.0, absorption_rate_rec=40.0)
    results = make_extractor().validate_department_data([r])
    assert results['absorption_rate_mismatches'] == 1


def test_high_magnitude_mismatch_within_relative_tolerance_not_flagged():
    # calculated 5700.0% vs reported 5785.4%: 85.4pp absolute (would fail a
    # fixed 1.0pp check) but only 1.5% relative - must NOT be flagged.
    r = record(budget_rec=100.0, expenditure_rec=5700.0,
               absorption_rate_rec=5785.4)
    results = make_extractor().validate_department_data([r])
    assert results['absorption_rate_mismatches'] == 0


def test_high_magnitude_mismatch_beyond_relative_tolerance_still_flagged():
    # calculated 160.3% vs reported 139.7%: 20.6pp absolute, ~14.7% relative
    # - a real anomaly (uasin gishu Devolution), must stay flagged even
    # though the ratio is elevated.
    r = record(exchequer_rec=100.0, expenditure_rec=160.3,
               expenditure_to_exchequer_rec=139.7)
    results = make_extractor().validate_department_data([r])
    assert results['expenditure_ratio_mismatches'] == 1


def test_exact_match_not_flagged():
    r = record(budget_rec=100.0, expenditure_rec=66.8, absorption_rate_rec=66.8)
    results = make_extractor().validate_department_data([r])
    assert results['absorption_rate_mismatches'] == 0
