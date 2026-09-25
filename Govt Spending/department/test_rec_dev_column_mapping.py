"""
Regression tests for Phase 4f bug classes #1 (spurious-extra-column family)
and #8 (column-count range gate too narrow) from TODO.md, fixed together in
Phase 4g's first fix cycle via subheader-relative column mapping
(_build_rec_dev_column_map()) instead of process_department_table()'s
previous fixed row[1]-row[10] indexing.

Root cause (confirmed via direct pdfplumber inspection of the cited PDFs,
not just TODO.md prose): pdfplumber's grid sometimes splices 1-4 spurious
`None` columns into a table's real Rec/Dev columns (splitting one header
cell into 3-4 sub-columns instead of 2). This shows up in every data row,
not just the header, so widening is_department_table_header()'s column-count
gate alone (without fixing the downstream mapping) would let these tables
through detection but then silently misassign values to the wrong fields -
a worse outcome than the original silent drop, since the corrupted fields
are ratios/percentages that validate_department_data() doesn't sum-check.

Fixtures below are real confirmed table shapes, sourced either directly
(Kitui's full header+data row pulled via a live pdfplumber read of
2017_18/04/county/2017_18_04_county.pdf page 146; Mandera's data row and
West Pokot's subheader quoted verbatim from TODO.md's Phase 4e write-up) or
reconstructed to match a described-but-not-directly-quoted shape (Machakos's
subheader row - TODO.md quotes only its data row and phantom position, not
the header text - flagged in its own comment below).
"""

import pytest

from extract_departments import DepartmentExtractor


def make_extractor(placeholder_pdf_path):
    return DepartmentExtractor(placeholder_pdf_path, '2020_21', '03')


# --- Control: the standard, unaffected 11-column layout ----------------------
# (department + 5 clean Rec/Dev pairs, no phantom columns) - confirms the new
# mapping-based path produces byte-identical results to the old fixed-index
# path for the common case, i.e. no behavior change for the 40 already-
# floored PDFs.

CLEAN_11_COL_SUBHEADER = [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev']

CLEAN_11_COL_TABLE = [
    ['Department', 'Budget Allocation (Kshs.\nMillion)', None,
     'Exchequer Issues (Kshs.\nMillion)', None, 'Expenditure\n(Kshs. Million)',
     None, 'Expenditure to\nExchequer Issues\n(%)', None,
     'Absorption\nrate (%)', None],
    CLEAN_11_COL_SUBHEADER,
    ['County Assembly', '687.93', '17.10', '475.72', '7.36', '459.45', '7.36',
     '96.6', '100.0', '66.8', '43.0'],
]


def test_clean_table_mapping_matches_fixed_index_layout(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    field_idx = extractor._build_rec_dev_column_map(CLEAN_11_COL_TABLE)
    assert field_idx == {
        'budget_rec': 1, 'budget_dev': 2,
        'exchequer_rec': 3, 'exchequer_dev': 4,
        'expenditure_rec': 5, 'expenditure_dev': 6,
        'expenditure_to_exchequer_rec': 7, 'expenditure_to_exchequer_dev': 8,
        'absorption_rate_rec': 9, 'absorption_rate_dev': 10,
    }


def test_clean_table_still_extracts_correctly(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    records = extractor.process_department_table(CLEAN_11_COL_TABLE, 'baringo')
    assert len(records) == 1
    r = records[0]
    assert r['budget_rec'] == 687.93
    assert r['budget_dev'] == 17.10
    assert r['exchequer_rec'] == 475.72
    assert r['exchequer_dev'] == 7.36
    assert r['expenditure_rec'] == 459.45
    assert r['expenditure_dev'] == 7.36
    assert r['expenditure_to_exchequer_rec'] == 96.6
    assert r['expenditure_to_exchequer_dev'] == 100.0
    assert r['absorption_rate_rec'] == 66.8
    assert r['absorption_rate_dev'] == 43.0


# --- Mandera (2021_22/03, page 253): phantom mid-Exchequer-pair, 12 columns -
# Data row quoted verbatim from TODO.md's Bug Tracker Open section.

MANDERA_SUBHEADER = [None, 'Rec', 'Dev', 'Rec', None, 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev']

MANDERA_TABLE = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None,
     'Exchequer Issues\n(Kshs. Million)', None, None, 'Expenditure\n(Kshs. Million)',
     None, 'Expenditure to\nExchequer Issues\n(%)', None, 'Absorption\nrate (%)', None],
    MANDERA_SUBHEADER,
    ['Agriculture and live-\nstock', '222.91', '945.02', '131.35', None,
     '174.88', '131.35', '174.88', '100', '100', '58.9', '18.5'],
]


def test_mandera_phantom_mid_pair_column_map(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    field_idx = extractor._build_rec_dev_column_map(MANDERA_TABLE)
    assert field_idx == {
        'budget_rec': 1, 'budget_dev': 2,
        'exchequer_rec': 3, 'exchequer_dev': 5,
        'expenditure_rec': 6, 'expenditure_dev': 7,
        'expenditure_to_exchequer_rec': 8, 'expenditure_to_exchequer_dev': 9,
        'absorption_rate_rec': 10, 'absorption_rate_dev': 11,
    }


def test_mandera_extracts_unshifted_values(placeholder_pdf_path):
    # Internal consistency check on the real quoted row: absorption_rate_rec
    # (58.9) must equal expenditure_rec/budget_rec*100, and
    # absorption_rate_dev (18.5) must equal expenditure_dev/budget_dev*100 -
    # only true if the mapping recovers the *real* columns, not the
    # fixed-index-shifted ones.
    extractor = make_extractor(placeholder_pdf_path)
    records = extractor.process_department_table(MANDERA_TABLE, 'mandera')
    assert len(records) == 1
    r = records[0]
    assert r['budget_rec'] == 222.91
    assert r['budget_dev'] == 945.02
    assert r['exchequer_rec'] == 131.35
    assert r['exchequer_dev'] == 174.88
    assert r['expenditure_rec'] == 131.35
    assert r['expenditure_dev'] == 174.88
    assert r['absorption_rate_rec'] == pytest.approx(
        r['expenditure_rec'] / r['budget_rec'] * 100, abs=0.1)
    assert r['absorption_rate_dev'] == pytest.approx(
        r['expenditure_dev'] / r['budget_dev'] * 100, abs=0.1)


# --- Machakos (2021_22/04, page 256): leading phantom, 12 columns -----------
# Data row quoted verbatim from TODO.md. The header/subheader rows are NOT
# quoted there (only the phantom's position, index 1, and the data row) -
# reconstructed here to match that described shape.

MACHAKOS_SUBHEADER = [None, None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev']

MACHAKOS_TABLE = [
    ['Department', None, 'Budget Allocation\n(Kshs. Million)', None,
     'Exchequer Issues\n(Kshs. Million)', None, 'Expenditure\n(Kshs. Million)',
     None, 'Expenditure to\nExchequer Issues\n(%)', None, 'Absorption\nrate (%)', None],
    MACHAKOS_SUBHEADER,
    ['County Assembly', None, '1,017.8', '346.7', '981.3', '112.2', '924.0',
     '95.7', '94.2', '85.3', '90.8', '27.6'],
]


def test_machakos_leading_phantom_column_map(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    field_idx = extractor._build_rec_dev_column_map(MACHAKOS_TABLE)
    assert field_idx == {
        'budget_rec': 2, 'budget_dev': 3,
        'exchequer_rec': 4, 'exchequer_dev': 5,
        'expenditure_rec': 6, 'expenditure_dev': 7,
        'expenditure_to_exchequer_rec': 8, 'expenditure_to_exchequer_dev': 9,
        'absorption_rate_rec': 10, 'absorption_rate_dev': 11,
    }


def test_machakos_recovers_previously_unread_absorption_rate_dev(placeholder_pdf_path):
    # Under the old fixed-index code, absorption_rate_dev (row[10]) would
    # have read '90.8' (really absorption_rate_rec) and the true value at
    # index 11 (27.6) was never read at all - see TODO.md's Bug Tracker.
    extractor = make_extractor(placeholder_pdf_path)
    records = extractor.process_department_table(MACHAKOS_TABLE, 'machakos')
    assert len(records) == 1
    r = records[0]
    assert r['budget_rec'] == 1017.8
    assert r['absorption_rate_rec'] == 90.8
    assert r['absorption_rate_dev'] == 27.6


# --- Kitui (2017_18/04, page 146): 13 columns, two trailing-half phantoms ---
# Header, subheader, and one data row pulled directly from a live
# pdfplumber read of 2017_18/04/county/2017_18_04_county.pdf, page 146
# (0-indexed 145).

KITUI_SUBHEADER = [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', None, 'Rec', 'Dev', 'Rec', None, 'Dev']

KITUI_TABLE = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None,
     'Exchequer Issues\nin the FY 2017/18\n(Kshs. Million)', None,
     'Expenditure in\nThe FY 2017/18\n(Kshs. Million)', None,
     'FY 2017/18\nExpenditure\nto Exchequer\nIssues (%)', None, None, None,
     'FY 2017/18\nAbsorption\nrate (%)', None],
    KITUI_SUBHEADER,
    ['Office of the Governor', '790.28', '574.63', '660.49', '439.19',
     '746.31', '419.99', None, '113.0', '95.6', '94.4', None, '73.1'],
]


def test_kitui_13_column_now_accepted_as_department_table(placeholder_pdf_path):
    # Previously rejected outright: expected_col_count_range = (9, 13) =
    # range(9, 13) = {9..12}, silently excluding 13 - Phase 4f bug #8.
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.is_department_table_header(KITUI_TABLE)


def test_kitui_13_column_map(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    field_idx = extractor._build_rec_dev_column_map(KITUI_TABLE)
    assert field_idx == {
        'budget_rec': 1, 'budget_dev': 2,
        'exchequer_rec': 3, 'exchequer_dev': 4,
        'expenditure_rec': 5, 'expenditure_dev': 6,
        'expenditure_to_exchequer_rec': 8, 'expenditure_to_exchequer_dev': 9,
        'absorption_rate_rec': 10, 'absorption_rate_dev': 12,
    }


def test_kitui_extracts_correct_values(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    records = extractor.process_department_table(KITUI_TABLE, 'kitui')
    assert len(records) == 1
    r = records[0]
    assert r['expenditure_to_exchequer_rec'] == 113.0
    assert r['expenditure_to_exchequer_dev'] == 95.6
    assert r['absorption_rate_rec'] == 94.4
    assert r['absorption_rate_dev'] == 73.1


# --- West Pokot (2021_22/03, pages 470-471): 15 columns, 3-way Rec/Dev split
# Subheader quoted verbatim from TODO.md's Bug Tracker Open section. Header
# and data rows are reconstructed (not quoted in TODO.md) to match the same
# confirmed 3-way-split shape, using representative synthetic values.

WEST_POKOT_SUBHEADER = [
    None, 'Rec', 'Dev', 'Rec', None, 'Dev', 'Rec', None, 'Dev', 'Rec', None,
    'Dev', 'Rec', None, 'Dev',
]

WEST_POKOT_TABLE = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None,
     'Exchequer Issues\n(Kshs. Million)', None, None,
     'Expenditure\n(Kshs. Million)', None, None,
     'Expenditure to\nExchequer Issues\n(%)', None, None,
     'Absorption\nrate (%)', None, None],
    WEST_POKOT_SUBHEADER,
    ['Office of the Governor', '500.0', '100.0', '450.0', None, '90.0',
     '440.0', None, '88.0', '97.8', None, '97.8', '88.0', None, '88.0'],
]


def test_west_pokot_15_column_now_accepted_as_department_table(placeholder_pdf_path):
    # Previously rejected outright by the same (9, 13) gate as Kitui -
    # Phase 4f bug #8.
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.is_department_table_header(WEST_POKOT_TABLE)


def test_west_pokot_15_column_map(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    field_idx = extractor._build_rec_dev_column_map(WEST_POKOT_TABLE)
    assert field_idx == {
        'budget_rec': 1, 'budget_dev': 2,
        'exchequer_rec': 3, 'exchequer_dev': 5,
        'expenditure_rec': 6, 'expenditure_dev': 8,
        'expenditure_to_exchequer_rec': 9, 'expenditure_to_exchequer_dev': 11,
        'absorption_rate_rec': 12, 'absorption_rate_dev': 14,
    }


# --- Genuinely-shorter tables must NOT engage this mapping -------------------
# A different bug class (#6, len(row) < 11 floor) - the mapping helper must
# return None rather than guessing, so this fix doesn't silently change that
# class's (still-open) behavior.

GENUINELY_SHORT_SUBHEADER = [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev']

GENUINELY_SHORT_TABLE = [
    ['Department', 'Budget Allocation', None, 'Exchequer Issues', None,
     'Expenditure', None, 'Expenditure to Exchequer Issues (%)', None],
    GENUINELY_SHORT_SUBHEADER,
    ['County Assembly', '100.0', '10.0', '90.0', '9.0', '85.0', '8.0', '94.4', '80.0'],
]


def test_genuinely_shorter_table_returns_no_mapping(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor._build_rec_dev_column_map(GENUINELY_SHORT_TABLE) is None
