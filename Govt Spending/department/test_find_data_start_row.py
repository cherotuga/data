"""
Regression tests for Phase 4f bug class #5 (`find_data_start_row()`
substring false-positive drop), fixed in Phase 4g's fifth fix cycle.

Root cause: the old check was `any(keyword in first_cell for keyword in
['department', 'rec', 'dev'])` against only the row's *first* cell - a
substring match, not a header-role check. Any department name that merely
*contains* "dev" or "department" (e.g. "Trade Development", "County
Department of Agriculture...") tripped the same branch as a real header
row, so `find_data_start_row()` silently skipped it as if it were a
header, permanently dropping that department (it's never re-considered
once the start row is fixed past it).

Fix: reuse the existing `is_likely_header_row()` whole-row structural
heuristic (already used elsewhere in the file for the same header/data
distinction) instead of a first-cell substring match. It counts
header-keyword text cells against numeric-data cells across the *whole*
row, so a data row with one "dev"-containing name cell but 5-10 numeric
metric cells is correctly classified as data (text_cells < numeric_cells),
while a genuine header or Rec/Dev subheader row (all label text, zero
numeric cells) is still correctly classified as a header.

Fixtures below reproduce the real confirmed department names from each of
this bug's 6 catalogued instances (TODO.md Phase 4f bug #5): kisii
2018_19/03 ("Trade Development"), tharaka nithi 2022_23/02 ("Livestock,
Veterinary and Fisheries Development", the total-erasure 1-row case), homa
bay 2022_23/03 (two consecutive "Development"-named departments), homa bay
2022_23/04 (the literal "Department" substring, from "...County
Department of Agriculture..."), and bungoma/kisumu 2024_25/02.
"""

from extract_departments import DepartmentExtractor


def make_extractor(placeholder_pdf_path):
    return DepartmentExtractor(placeholder_pdf_path, '2020_21', '03')


STANDARD_HEADER_ROW = [
    'Department', 'Budget Allocation (Kshs.\nMillion)', None,
    'Exchequer Issues (Kshs.\nMillion)', None, 'Expenditure\n(Kshs. Million)',
    None, 'Expenditure to\nExchequer Issues\n(%)', None,
    'Absorption\nrate (%)', None,
]
STANDARD_SUBHEADER_ROW = [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev']


def test_header_and_subheader_rows_still_skipped(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    table = [
        STANDARD_HEADER_ROW,
        STANDARD_SUBHEADER_ROW,
        ['County Assembly', '687.93', '17.10', '475.72', '7.36', '459.45',
         '7.36', '96.6', '100.0', '66.8', '43.0'],
    ]
    assert extractor.find_data_start_row(table) == 2


def test_department_name_containing_dev_not_skipped_as_header(placeholder_pdf_path):
    """kisii 2018_19/03: 'Trade Development, Industry & Tourism' as the
    first real data row was permanently dropped by the old substring check."""
    extractor = make_extractor(placeholder_pdf_path)
    table = [
        STANDARD_HEADER_ROW,
        STANDARD_SUBHEADER_ROW,
        ['Trade Development , Industry & Tourism', '116.87', '12.30',
         '98.76', '5.43', '95.21', '5.43', '96.4', '100.0', '81.5', '44.1'],
        ['Culture and Social Services', '90.10', '5.00', '88.08', '3.20',
         '88.08', '3.20', '97.7', '100.0', '97.7', '64.0'],
    ]
    assert extractor.find_data_start_row(table) == 2


def test_single_orphaned_data_row_with_dev_name_not_erased(placeholder_pdf_path):
    """tharaka nithi 2022_23/02: an orphaned continuation page with exactly
    one real department row ('Livestock, Veterinary and Fisheries
    Development') plus its TOTAL row - the most severe instance, since a
    wrong start row here means zero records with no validation warning."""
    extractor = make_extractor(placeholder_pdf_path)
    table = [
        ['Livestock, Veterinary and Fisheries Development', '45.20', '10.10',
         '40.15', '8.05', '40.15', '8.05', '88.8', '79.7', '27.6', '79.7'],
        ['TOTAL', '45.20', '10.10', '40.15', '8.05', '40.15', '8.05',
         '88.8', '79.7', '27.6', '79.7'],
    ]
    assert extractor.find_data_start_row(table) == 0


def test_two_consecutive_dev_named_departments_not_both_skipped(placeholder_pdf_path):
    """homa bay 2022_23/03: the old bug re-triggered on each successive
    "dev"-named row until it found one that didn't contain "dev", dropping
    both consecutive departments instead of just the first."""
    extractor = make_extractor(placeholder_pdf_path)
    table = [
        STANDARD_HEADER_ROW,
        STANDARD_SUBHEADER_ROW,
        ['Agriculture and Livestock Development', '210.40', '55.60',
         '198.30', '40.12', '198.30', '40.12', '94.2', '72.2', '55.1', '72.2'],
        ['Youth, Sports, Talent Development, Cultural Heritage and Social Services',
         '89.19', '130.87', '80.00', '110.00', '80.00', '110.00',
         '89.7', '84.1', '61.0', '84.1'],
        ['County Public Service Board', '30.00', '5.00', '28.00', '4.00',
         '28.00', '4.00', '93.3', '80.0', '70.0', '80.0'],
    ]
    assert extractor.find_data_start_row(table) == 2


def test_department_name_containing_literal_department_keyword(placeholder_pdf_path):
    """homa bay 2022_23/04: the first confirmed instance of the literal
    'department' keyword (not 'dev') tripping the same bug, from "...County
    Department of Agriculture and Livestock"."""
    extractor = make_extractor(placeholder_pdf_path)
    table = [
        STANDARD_HEADER_ROW,
        STANDARD_SUBHEADER_ROW,
        ['Office of the Deputy Governor and County Department of Agriculture and Livestock',
         '150.00', '30.00', '140.00', '25.00', '140.00', '25.00',
         '93.3', '83.3', '66.7', '83.3'],
    ]
    assert extractor.find_data_start_row(table) == 2


def test_bungoma_and_kisumu_2024_25_02_first_row_dev_names(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    bungoma_table = [
        STANDARD_HEADER_ROW,
        STANDARD_SUBHEADER_ROW,
        ['Agriculture, Livestock, Fisheries and Co-operative Development',
         '300.00', '80.00', '280.00', '60.00', '280.00', '60.00',
         '93.3', '75.0', '66.7', '75.0'],
    ]
    kisumu_table = [
        STANDARD_HEADER_ROW,
        STANDARD_SUBHEADER_ROW,
        ['Physical Planning, Lands, Housing and Urban Development',
         '220.00', '45.00', '200.00', '38.00', '200.00', '38.00',
         '90.9', '84.4', '61.7', '84.4'],
    ]
    assert extractor.find_data_start_row(bungoma_table) == 2
    assert extractor.find_data_start_row(kisumu_table) == 2


def test_process_department_table_extracts_dev_named_first_row_end_to_end(placeholder_pdf_path):
    """End-to-end confirmation through process_department_table(), matching
    this project's usual pattern of not trusting find_data_start_row() in
    isolation."""
    extractor = make_extractor(placeholder_pdf_path)
    table = [
        STANDARD_HEADER_ROW,
        STANDARD_SUBHEADER_ROW,
        ['Trade Development , Industry & Tourism', '116.87', '12.30',
         '98.76', '5.43', '95.21', '5.43', '96.4', '100.0', '81.5', '44.1'],
        ['Culture and Social Services', '90.10', '5.00', '88.08', '3.20',
         '88.08', '3.20', '97.7', '100.0', '97.7', '64.0'],
        ['TOTAL', '206.97', '17.30', '186.84', '8.63', '183.29', '8.63',
         None, None, None, None],
    ]
    records = extractor.process_department_table(table, 'kisii')
    names = [r['department'] for r in records]
    assert 'Trade Development , Industry & Tourism' in names
    assert len(records) == 2
