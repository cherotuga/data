"""
Regression tests for Phase 4f bug class #6 (`len(row) < 11` hard-coded
metric-pair-count floor), fixed in Phase 4g's fifth fix cycle via
_build_partial_rec_dev_column_map().

Root cause: process_department_table() assumed every department table has
all 5 Rec/Dev metric pairs (11 columns total) and fell back to a fixed
row[1]-row[10] layout whenever _build_rec_dev_column_map() declined to
engage (which it deliberately does for these shapes - see its own
docstring and test_rec_dev_column_mapping.py's
test_genuinely_shorter_table_returns_no_mapping). A genuinely-shorter
table then had every data row silently dropped by the resulting
`len(row) < 11` check, with zero validation warning.

Fixtures below reconstruct the real confirmed shapes described in TODO.md
(Phase 4f bug #6 and the Phase 4e survey entries for each PDF) - none of
the underlying write-ups quote a full real data row for these instances
(only the subheader shape and which metric pair/half is missing), so the
numeric values here are representative synthetic placeholders, same
convention as test_rec_dev_column_mapping.py's Machakos/West Pokot
fixtures.
"""

import pytest

from extract_departments import DepartmentExtractor


def make_extractor(placeholder_pdf_path):
    return DepartmentExtractor(placeholder_pdf_path, '2020_21', '03')


# --- Turkana (2015_16/03, page 344): 9 columns, Absorption pair missing -----
# entirely (Budget/Exchequer/Expenditure/%Expenditure-to-Exchequer pairs
# only) - first confirmed instance of this bug class.

TURKANA_SUBHEADER = [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev']

TURKANA_TABLE = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None,
     'Exchequer Issues\n(Kshs. Million)', None, 'Expenditure\n(Kshs. Million)',
     None, 'Expenditure to\nExchequer Issues\n(%)', None],
    TURKANA_SUBHEADER,
    ['County Assembly', '100.0', '10.0', '90.0', '9.0', '85.0', '8.0', '94.4', '80.0'],
]


def test_turkana_missing_absorption_pair_map(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    field_idx = extractor._build_partial_rec_dev_column_map(TURKANA_TABLE)
    assert field_idx == {
        'budget_rec': 1, 'budget_dev': 2,
        'exchequer_rec': 3, 'exchequer_dev': 4,
        'expenditure_rec': 5, 'expenditure_dev': 6,
        'expenditure_to_exchequer_rec': 7, 'expenditure_to_exchequer_dev': 8,
    }


def test_turkana_row_no_longer_dropped(placeholder_pdf_path):
    # Under the old hard-coded `len(row) < 11` floor, every 9-element row
    # here was silently skipped - the table showed up in the "Found"/
    # "Processing" log lines but contributed zero records.
    extractor = make_extractor(placeholder_pdf_path)
    records = extractor.process_department_table(TURKANA_TABLE, 'turkana')
    assert len(records) == 1
    r = records[0]
    assert r['budget_rec'] == 100.0
    assert r['budget_dev'] == 10.0
    assert r['exchequer_rec'] == 90.0
    assert r['exchequer_dev'] == 9.0
    assert r['expenditure_rec'] == 85.0
    assert r['expenditure_dev'] == 8.0
    assert r['expenditure_to_exchequer_rec'] == 94.4
    assert r['expenditure_to_exchequer_dev'] == 80.0
    # Absorption rate genuinely isn't printed in the source at all.
    assert r['absorption_rate_rec'] is None
    assert r['absorption_rate_dev'] is None


# --- kakamega (2023_24/01, page 168) / nyandarua (2023_24/04) / west pokot -
# (2024_25/02): 9 columns, mirror-image variant - Expenditure-to-Exchequer
# pair missing entirely instead, Absorption kept.

KAKAMEGA_SUBHEADER = [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev']

KAKAMEGA_TABLE = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None,
     'Exchequer Issues\n(Kshs. Million)', None, 'Expenditure\n(Kshs. Million)',
     None, 'Absorption\nrate (%)', None],
    KAKAMEGA_SUBHEADER,
    ['County Assembly', '100.0', '10.0', '90.0', '9.0', '85.0', '8.0', '85.0', '80.0'],
]


def test_kakamega_missing_expenditure_to_exchequer_pair_map(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    field_idx = extractor._build_partial_rec_dev_column_map(KAKAMEGA_TABLE)
    assert field_idx == {
        'budget_rec': 1, 'budget_dev': 2,
        'exchequer_rec': 3, 'exchequer_dev': 4,
        'expenditure_rec': 5, 'expenditure_dev': 6,
        'absorption_rate_rec': 7, 'absorption_rate_dev': 8,
    }


def test_kakamega_row_no_longer_dropped(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    records = extractor.process_department_table(KAKAMEGA_TABLE, 'kakamega')
    assert len(records) == 1
    r = records[0]
    assert r['expenditure_to_exchequer_rec'] is None
    assert r['expenditure_to_exchequer_dev'] is None
    assert r['absorption_rate_rec'] == 85.0
    assert r['absorption_rate_dev'] == 80.0


# --- Nairobi City (2016_17/03, pages 218-219) / kisumu (2023_24/01): 10 ----
# columns, only the Dev half of Expenditure-to-Exchequer missing (subheader
# has two 'Rec's back-to-back where every other county has 'Rec', 'Dev').

NAIROBI_CITY_SUBHEADER = [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Rec', 'Dev']

NAIROBI_CITY_TABLE = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None,
     'Exchequer Issues\n(Kshs. Million)', None, 'Expenditure\n(Kshs. Million)',
     None, 'Expenditure to\nExchequer Issues\n(%)', 'Absorption\nrate (%)', None],
    NAIROBI_CITY_SUBHEADER,
    ['County Assembly', '100.0', '10.0', '90.0', '9.0', '85.0', '8.0', '94.4', '80.0', '66.0'],
]


def test_nairobi_city_missing_half_pair_map(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    field_idx = extractor._build_partial_rec_dev_column_map(NAIROBI_CITY_TABLE)
    assert field_idx == {
        'budget_rec': 1, 'budget_dev': 2,
        'exchequer_rec': 3, 'exchequer_dev': 4,
        'expenditure_rec': 5, 'expenditure_dev': 6,
        'expenditure_to_exchequer_rec': 7,
        'absorption_rate_rec': 8, 'absorption_rate_dev': 9,
    }
    assert 'expenditure_to_exchequer_dev' not in field_idx


def test_nairobi_city_row_no_longer_dropped(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    records = extractor.process_department_table(NAIROBI_CITY_TABLE, 'nairobi_city')
    assert len(records) == 1
    r = records[0]
    assert r['expenditure_to_exchequer_rec'] == 94.4
    # Genuinely never printed in the source for this table.
    assert r['expenditure_to_exchequer_dev'] is None
    assert r['absorption_rate_rec'] == 80.0
    assert r['absorption_rate_dev'] == 66.0


# --- This mapper must not engage for shapes it can't unambiguously resolve -

def test_clean_11_col_table_returns_no_partial_mapping(placeholder_pdf_path):
    # The normal, full 5-pair layout is _build_rec_dev_column_map()'s job -
    # this fallback should never be reached for it (process_department_table
    # only calls it when that function returns None), and should decline to
    # guess even if called directly.
    extractor = make_extractor(placeholder_pdf_path)
    clean_table = [
        ['Department', 'Budget Allocation', None, 'Exchequer Issues', None,
         'Expenditure', None, 'Expenditure to Exchequer Issues (%)', None,
         'Absorption rate (%)', None],
        [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
        ['County Assembly', '100.0', '10.0', '90.0', '9.0', '85.0', '8.0',
         '94.4', '80.0', '66.8', '43.0'],
    ]
    assert extractor._build_partial_rec_dev_column_map(clean_table) is None


def test_both_ratio_pairs_missing_returns_no_mapping(placeholder_pdf_path):
    # Not a shape confirmed anywhere in the corpus - only one whole pair
    # missing is handled; two missing pairs (6 Rec/Dev cells, 3 slots) must
    # fall back to the safe default rather than guessing which 3 of 5 are
    # present.
    extractor = make_extractor(placeholder_pdf_path)
    table = [
        ['Department', 'Budget Allocation', None, 'Exchequer Issues', None, 'Expenditure', None],
        [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
        ['County Assembly', '100.0', '10.0', '90.0', '9.0', '85.0', '8.0'],
    ]
    assert extractor._build_partial_rec_dev_column_map(table) is None
