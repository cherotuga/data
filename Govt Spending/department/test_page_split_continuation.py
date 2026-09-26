"""
Regression tests for Phase 4f bug class #3 ("page-split family") from
TODO.md, fixed in Phase 4g's third fix cycle via
_recover_orphaned_continuation_fragments().

Root cause: a department table's header rows and data rows can land in two
separate pdfplumber table objects across a page boundary. The header-side
fragment is recognized fine (once find_department_tables()'s row-count floor
was lowered from 3 to 2 - is_department_table_header() itself already
accepts a 2-row table). But the data-only continuation fragment on the next
page never has its own Rec/Dev subheader row - either because it has no
header row at all, or because the column-label header row is echoed at the
top of the continuation page without a following Rec/Dev row - so
has_recurrent_development_structure() always fails and the fragment is
silently dropped, never even becoming a merge candidate.

Fixtures below are real table shapes pulled directly via a live pdfplumber
read of the cited pages in the corpus PDFs (not invented, not transcribed
from TODO.md prose) - see the page/table indices noted in each fixture's
comment.
"""

import pytest

from extract_departments import DepartmentExtractor


def make_extractor(placeholder_pdf_path):
    return DepartmentExtractor(placeholder_pdf_path, '2020_21', '03')


# --- Busia, 2016_17/04 (page.extract_tables() on pages index 63-64) --------
# Header-only fragment: 2 rows, zero data rows. Confirmed this now passes
# is_department_table_header() on its own once the len(table) < 3 floor in
# find_department_tables() was lowered to < 2 (is_department_table_header()'s
# own floor).
BUSIA_HEADER_FRAGMENT = [
    ['Department', 'Annual\nSupplementary\nBudget Allocation\n(Kshs.Million)', None,
     'Exchequer Issues\nin FY 2016/17\n(Kshs.Million)', None, 'Expenditure in FY\n2016/17\n(Kshs.Million)', None,
     'FY 2016/17\nExpenditure to\nExchequer Issues\n(%)', None, 'FY 2016/17\nAbsorption rate\n(%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
]

# Data-only continuation fragment: 16 rows (15 departments + Total), no
# header row of any kind - row 0 is already real department data.
BUSIA_DATA_FRAGMENT = [
    ['Agriculture and Animal\nResources', '209.41', '218.31', '183.56', '196', '197.57', '165.88', '107.6', '84.6', '94.3', '76'],
    ['Economic Planning,\nTrade, Co-operative and\nIndustrialization', '64.34', '165.98', '59', '88.1', '48.33', '15.11', '81.9', '17.2', '75.1', '9.1'],
    ['Education and\nVocational Training', '348.61', '221.14', '265.64', '208.72', '301.05', '116.05', '113.3', '55.6', '86.4', '52.5'],
    ['Finance and ICT', '1000.3', '66.59', '910.28', '66.59', '878.82', '87.14', '96.5', '130.9', '87.9', '130.9'],
    ['Community, Culture,\nSports & Social\nServices', '81.74', '119.51', '77.52', '55.37', '62.26', '83.4', '80.3', '150.6', '76.2', '69.8'],
    ['Public Works, Roads,\nTransport and Energy', '70.06', '834', '68.28', '696.61', '46.09', '659.38', '67.5', '94.7', '65.8', '79.1'],
    ['Public Service\nManagement', '157.47', '-', '141.48', '-', '145.74', '-', '103', '-', '92.6', '-'],
    ['Lands, Housing &\nUrban development', '100.67', '297.65', '96.44', '271.66', '82.9', '200.3', '86', '73.7', '82.3', '67.3'],
    ['Water, Environment &\nnatural resources', '65.27', '479.32', '62.26', '473.17', '47.68', '244.85', '76.6', '51.7', '73.1', '51.1'],
    ['Health and Sanitation', '1355.06', '353.33', '1241.06', '315.94', '1131.96', '208.4', '91.2', '66', '83.5', '59'],
    ['County Public Service\nBoard', '42.73', '-', '42.73', '-', '23.54', '-', '55.1', '-', '55.1', '-'],
    ['Office of the County\nSecretary', '53.52', '-', '53.52', '-', '31.39', '-', '58.7', '-', '58.7', '-'],
    ['Office of the Governor', '266.81', '217.64', '266.65', '183.08', '306.06', '146.5', '114.8', '-', '114.7', '67'],
    ['Office of the Deputy\nGovernor', '21.59', '-', '18.58', '-', '3.85', '-', '20.7', '-', '17.8', '-'],
    ['County Assembly', '633.73', '100.84', '633.73', '90.14', '610.55', '36.6', '96.3', '-', '96.3', '36'],
    ['Total', '4,471.31', '3,074.31', '4,120.73', '2,645.38', '3,917.79', '1,963.61', '95.1', '74.2', '87.6', '63.9'],
]


def test_busia_header_fragment_now_recognized_as_department_header(placeholder_pdf_path):
    """A 2-row header-only fragment must pass is_department_table_header()
    now that find_department_tables()'s own row-count floor no longer
    rejects it before this check even runs."""
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.is_department_table_header(BUSIA_HEADER_FRAGMENT) is True


def test_busia_data_fragment_fails_header_check_but_yields_department_names(placeholder_pdf_path):
    """The headerless data fragment must still fail is_department_table_header()
    (no Rec/Dev row of its own) but must yield real department names via
    _extract_department_names(), the signal _recover_orphaned_continuation_fragments()
    uses to recognize it as an orphan."""
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.is_department_table_header(BUSIA_DATA_FRAGMENT) is False
    dept_names = extractor._extract_department_names(BUSIA_DATA_FRAGMENT)
    # _extract_department_names() doesn't normalize whitespace (that's
    # clean_department_name()'s job downstream in process_department_table())
    # and doesn't filter out "Total" either (only used for overlap-checking,
    # not final data) - all 16 rows, raw text, come through here.
    assert 'Agriculture and Animal\nResources' in dept_names
    assert len(dept_names) == 16


def test_busia_orphan_recovered_and_merged(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    raw_tables = [(63, BUSIA_HEADER_FRAGMENT, 'busia')]
    tables_by_page = {64: [BUSIA_DATA_FRAGMENT]}

    recovered = extractor._recover_orphaned_continuation_fragments(raw_tables, tables_by_page)
    assert recovered == [(63, BUSIA_HEADER_FRAGMENT, 'busia'), (64, BUSIA_DATA_FRAGMENT, 'busia')]

    merged = extractor._merge_consecutive_continuations(recovered)
    assert len(merged) == 1
    _, merged_table, county = merged[0]
    assert county == 'busia'

    records = extractor.process_department_table(merged_table, 'busia')
    assert len(records) == 15
    assert records[0]['department'] == 'Agriculture and Animal Resources'
    assert records[0]['budget_rec'] == pytest.approx(209.41)


# --- Bungoma, 2020_21/04 (page.extract_tables() on pages index 56-57) ------
# Recognized fragment: 2 header rows + 6 real data rows, no Total row.
BUNGOMA_PARTIAL_FRAGMENT = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None, 'Exchequer Issues\n(Kshs. Million)', None,
     'Expenditure (Kshs.\nMillion)', None, 'Expenditure to Ex-\nchequer Issues (%)', None, 'Absorption rate\n(%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['Agriculture, Livestock,\nFisheries and Co-opera-\ntives', '385.40', '656.04', '385.40', '410.09', '380.38', '439.53', '98.7', '107.2', '98.7', '67.0'],
    ['Tourism, Forestry, Envi-\nronment, Water and Nat-\nural Resources', '329.73', '266.85', '303.04', '216.63', '312.94', '206.56', '103.3', '95.3', '94.9', '77.4'],
    ['Roads and Public Works', '170.19', '1405.65', '170.19', '1082.43', '168.71', '1288.76', '99.1', '119.1', '99.1', '91.7'],
    ['Education, Science', '1114.66', '449.65', '1106.41', '239.52', '1081.42', '231.26', '97.7', '96.6', '97.0', '51.4'],
    ['Health and Sanitation', '3669.53', '379.52', '3136.03', '207.36', '2758.56', '209.62', '88.0', '101.1', '75.2', '55.2'],
    ['Trade, Energy and Indus-\ntrialisation', '69.38', '71.68', '69.38', '56.36', '66.52', '53.63', '95.9', '95.1', '95.9', '74.8'],
]

# Orphan continuation fragment: headerless, 7 real departments + TOTAL row.
BUNGOMA_ORPHAN_FRAGMENT = [
    ['Land, Urban, Physical\nPlanning and Housing', '135.11', '716.59', '83.77', '429.37', '92.35', '440.36', '110.2', '102.6', '68.4', '61.5'],
    ['Gender, Culture, Youth\nand Sports', '115.34', '265.98', '76.85', '216.40', '110.75', '225.53', '144.1', '104.2', '96.0', '84.8'],
    ['Finance and Planning', '1185.00', '23.30', '1185.00', '3.87', '1136.29', '3.79', '95.9', '98.1', '95.9', '16.3'],
    ['County Public Service', '60.54', '', '50.19', '0.00', '54.71', '', '109.0', '0.0', '90.4', '0.0'],
    ['Governor/Deputy Gov-\nernor’s', '487.99', '', '347.73', '0.00', '449.26', '', '129.2', '0.0', '92.1', '-'],
    ['Public Administration', '652.90', '315.98', '470.85', '168.76', '567.74', '146.86', '120.6', '87.0', '87.0', '46.5'],
    ['County Assembly', '907.09', '168.76', '792.40', '119.08', '853.23', '114.86', '107.7', '96.5', '94.1', '68.1'],
    ['TOTAL', '9282.88', '4720.01', '8177.24', '3149.87', '8032.87', '3360.76', '98.2', '106.7', '86.5', '71.2'],
]

# Unrelated same-page table (Programme/Sub-Programme breakdown, only 6
# columns) that must NOT be mistaken for the orphan - confirmed to actually
# sit alongside BUNGOMA_ORPHAN_FRAGMENT on the real PDF's next page.
BUNGOMA_UNRELATED_PROGRAMME_TABLE = [
    ['Programme', 'Sub- Programme', 'Approved Budget\n(Kshs.)', 'Actual Pay-\nments (Kshs.)', 'Variance (Kshs.)', 'Absorption (%)'],
    ['Agriculture, Livestock and Cooperative Development', None, None, None, '', ''],
]


def test_bungoma_orphan_recovered_ignoring_unrelated_table(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    raw_tables = [(56, BUNGOMA_PARTIAL_FRAGMENT, 'bungoma')]
    tables_by_page = {
        57: [BUNGOMA_UNRELATED_PROGRAMME_TABLE, BUNGOMA_ORPHAN_FRAGMENT],
    }

    recovered = extractor._recover_orphaned_continuation_fragments(raw_tables, tables_by_page)
    assert recovered == [(56, BUNGOMA_PARTIAL_FRAGMENT, 'bungoma'), (57, BUNGOMA_ORPHAN_FRAGMENT, 'bungoma')]

    merged = extractor._merge_consecutive_continuations(recovered)
    assert len(merged) == 1
    records = extractor.process_department_table(merged[0][1], 'bungoma')
    assert len(records) == 13  # 6 surviving + 7 previously-dropped, TOTAL excluded
    dept_names = {r['department'] for r in records}
    assert 'County Assembly' in dept_names
    assert 'Health and Sanitation' in dept_names


# --- Tana River, 2022_23/04 (page.extract_tables() on pages index 613-614) -
# Header fragment: 3 rows (label row, blank row, Rec/Dev subheader), zero
# data rows - the "total loss" sub-variant.
TANA_RIVER_HEADER_FRAGMENT = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None, 'Exchequer Issues\n(Kshs. Million)', None,
     'Expenditure\n(Kshs. Million)', None, 'Expenditure\nto Exchequer\nIssues (%)', None, 'Absorption\nrate (%)', None],
    ['', '', '', '', '', '', '', '', '', '', ''],
    ['', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
]

# Orphan continuation fragment: its OWN header row is repeated at the top
# (no Rec/Dev row follows it this time), then 15 departments + Total.
TANA_RIVER_ORPHAN_FRAGMENT = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None, 'Exchequer Issues\n(Kshs. Million)', None,
     'Expenditure\n(Kshs. Million)', None, 'Expenditure\nto Exchequer\nIssues (%)', None, 'Absorption\nrate (%)', None],
    ['County Assembly', '788', '325', '703', '295', '665', '284', '94.7', '96.3', '84.4', '87.3'],
    ['Office of The Governor\nand Deputy Governor', '537', '-', '526', '-', '432', '', '82.0', '-', '80.4', '-'],
    ['Finance and Planning', '709', '466', '709', '214', '650', '212', '91.7', '99.1', '91.6', '45.5'],
    ['County Public\nService Board', '80', '-', '75', '-', '75', '', '100.0', '-', '94.3', '-'],
    ['Trade, Tourism, Wildlife\nandCooperative\nDevelopment', '48', '72', '48', '19', '31', '13', '64.4', '67.4', '64.1', '18.2'],
    ['Agriculture, Livestock,\nFisheries andVeterinary', '163', '386', '163', '329', '109', '231', '66.9', '70.4', '66.8', '59.9'],
    ['Culture, gender,\nYouth, Sports and\nSocial Services', '53', '37', '53', '21', '27', '20', '51.1', '95.2', '51.0', '54.1'],
    ['Education andVocational\nTraining', '199', '103', '199', '50', '189', '43', '95.0', '85.8', '94.8', '41.8'],
    ['Medical Services, Public\nHealth andSanitation', '1,195', '170', '1,192', '51', '1,049', '42', '88.0', '83.4', '87.8', '24.9'],
    ['Special program', '147', '-', '146', '', '143', '', '98.1', '-', '97.3', '-'],
    ['Roads, Transport,\nPublic works, Housing\nand Urbanisation', '97', '475', '96', '348', '84', '303', '87.8', '87.0', '86.8', '63.7'],
    ['Water, Irrigation,\nEnvironment and\nNatural Resources', '132', '402', '131', '123', '59', '123', '45.1', '99.6', '44.7', '30.5'],
    ['Public Service,\nAdministration\nandCitizen Participation', '1,244', '45', '1,237', '11', '1,054', '11', '85.2', '97.0', '84.7', '24.6'],
    ['Lands andPhysical\nPlanning', '36', '30', '36', '15', '27', '7', '75.5', '47.6', '74.7', '23.4'],
    ['Hola Municipality', '40', '-', '36', '-', '32', '-', '89.9', '-', '81.6', '-'],
    ['Total', '5,469', '2,511', '5,350', '1,476', '4,626', '1,289', '86.5', '87.3', '84.6', '51.3'],
]


def test_tana_river_orphan_has_own_repeated_header_but_no_rec_dev_row(placeholder_pdf_path):
    """Distinguishes this sub-variant from Busia/bungoma's fully-headerless
    orphan: the fragment starts with a repeated column-label row, so
    is_department_table_header() must still reject it (no Rec/Dev row), but
    _extract_department_names() must skip that leading header row and still
    find the real departments beneath it."""
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.is_department_table_header(TANA_RIVER_ORPHAN_FRAGMENT) is False
    dept_names = extractor._extract_department_names(TANA_RIVER_ORPHAN_FRAGMENT)
    assert 'County Assembly' in dept_names
    assert len(dept_names) == 16  # 16 data rows (Total not filtered here)


def test_tana_river_total_loss_case_fully_recovered(placeholder_pdf_path):
    """The most severe sub-variant: the header-carrying fragment has ZERO
    data rows of its own, so without recovery process_department_table()
    returns nothing for this county at all."""
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.is_department_table_header(TANA_RIVER_HEADER_FRAGMENT) is True
    assert extractor.process_department_table(TANA_RIVER_HEADER_FRAGMENT, 'tana river') == []

    raw_tables = [(613, TANA_RIVER_HEADER_FRAGMENT, 'tana river')]
    tables_by_page = {614: [TANA_RIVER_ORPHAN_FRAGMENT]}

    recovered = extractor._recover_orphaned_continuation_fragments(raw_tables, tables_by_page)
    assert recovered == [(613, TANA_RIVER_HEADER_FRAGMENT, 'tana river'), (614, TANA_RIVER_ORPHAN_FRAGMENT, 'tana river')]

    merged = extractor._merge_consecutive_continuations(recovered)
    assert len(merged) == 1
    records = extractor.process_department_table(merged[0][1], 'tana river')
    assert len(records) == 15
    assert records[0]['department'] == 'County Assembly'


# --- Guard: a genuinely distinct, already-recognized next table (e.g. the
# next county's own department table starting on the very next page) must
# never be swallowed as an "orphan" continuation of an incomplete table. ---

NEXT_COUNTY_REAL_TABLE = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None, 'Exchequer Issues\n(Kshs. Million)', None,
     'Expenditure\n(Kshs. Million)', None, 'Expenditure\nto Exchequer\nIssues (%)', None, 'Absorption\nrate (%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['County Assembly', '100', '50', '90', '45', '80', '40', '90.0', '90.0', '80.0', '80.0'],
]


def test_genuinely_distinct_next_table_not_treated_as_orphan(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    raw_tables = [(20, TANA_RIVER_HEADER_FRAGMENT, 'tana river')]
    tables_by_page = {21: [NEXT_COUNTY_REAL_TABLE]}

    recovered = extractor._recover_orphaned_continuation_fragments(raw_tables, tables_by_page)
    # The next-page table is its own, independently-recognized department
    # table (a different county's) - must be left untouched, not annexed.
    assert recovered == [(20, TANA_RIVER_HEADER_FRAGMENT, 'tana river')]
