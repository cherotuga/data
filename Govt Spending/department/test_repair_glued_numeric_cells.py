"""
Regression tests for Phase 4f bug class #4 ("pdfplumber cell-merging glues/
drops numeric columns"), partially fixed in Phase 4g's eighth fix cycle via
repair_glued_numeric_cells() AND a companion widening of
find_data_start_row()'s numeric-detection scan (row[1:6] -> row[1:]).

Root cause (part 1, repair_glued_numeric_cells): a page-specific missing
column-boundary line in pdfplumber's table grid glues 2+ numeric cells'
text onto an earlier cell (a value cell, or the department-name cell)
while leaving the cell(s) that should hold them `None`.
process_department_table() then read those `None` cells as genuinely
missing data (clean_numeric(None) -> NaN), silently corrupting or dropping
the affected department's fields.

Root cause (part 2, find_data_start_row): for taita taveta specifically,
this gluing/dropping is severe enough that every real data row's budget/
exchequer/expenditure-rec columns (idx 1-5) are `None` for the *entire*
table - find_data_start_row()'s old numeric-detection scan only checked
row[1:6], so it found no numeric evidence anywhere except the Total row
itself, returning data_start_row=15 and silently dropping the whole
county (process_department_table filters rows whose name contains
"total"). Widening the scan to row[1:] lets it find taita taveta's first
real numeric value at idx 6 (expenditure_dev) on the "County Assembly"
row, correctly returning data_start_row=2. Without *both* fixes, taita
taveta remains a full county loss: repair_glued_numeric_cells() alone
never gets a chance to run on any row, since find_data_start_row() skips
past all of them first.

Fixtures below are pulled directly from `page.extract_tables()` against the
real corpus PDFs, not transcribed from TODO.md prose:
- kilifi (2015_16/04, `pdf.pages[125]`, printed as "page 126")
- taita taveta (2023_24/03, `pdf.pages[528]`, printed as "page 529")
- uasin gishu (2022_23/03, `pdf.pages[562]`, printed as "page 563") - the
  guard test confirming this PDF's much more severe TOTAL-row glitch
  (character-by-character interleaving, not whole-token gluing) is
  deliberately left untouched rather than guessed at.
"""

from extract_departments import DepartmentExtractor, repair_glued_numeric_cells


# --- Kilifi (2015_16/04, page 126): a value cell glues 2 numbers together,
# leaving the next cell `None`. ------------------------------------------

def test_kilifi_expenditure_dev_glued_with_ratio_rec():
    row = ['County Assembly', '802.82', '276.82', '802.82', '220.00',
           '695.45', '126.17 86.6', None, '57.4', '86.6', '45.6']
    repaired = repair_glued_numeric_cells(row)
    assert repaired == [
        'County Assembly', '802.82', '276.82', '802.82', '220.00',
        '695.45', '126.17', '86.6', '57.4', '86.6', '45.6',
    ]


def test_kilifi_blank_ratio_cell_not_consumed_as_extra():
    # 'Public Service Board': the glued cell's extra token fills the one
    # `None` gap; the genuinely-blank '' cell just after it (exchequer_dev
    # was 0.00, so the ratio is undefined in the source) must be left as
    # '', not overwritten or treated as part of the glue.
    row = ['Public Service Board', '44.94', '0.00', '38.97', '0.00',
           '25.26', '0.00 64.8', None, '', '56.2', '']
    repaired = repair_glued_numeric_cells(row)
    assert repaired == [
        'Public Service Board', '44.94', '0.00', '38.97', '0.00',
        '25.26', '0.00', '64.8', '', '56.2', '',
    ]


# --- Taita Taveta (2023_24/03, page 529): the department-name cell glues
# 5 numbers, leaving 5 consecutive value columns `None`. ------------------

def test_taita_taveta_name_glued_with_trailing_numbers():
    row = [
        'Finance and Economic Planning 258.38 200.00 159.03 126.50 159.03',
        None, None, None, None, None, '126.50', '100.0', '100.0', '61.55', '63.25',
    ]
    repaired = repair_glued_numeric_cells(row)
    assert repaired == [
        'Finance and Economic Planning',
        '258.38', '200.00', '159.03', '126.50', '159.03',
        '126.50', '100.0', '100.0', '61.55', '63.25',
    ]
    # Cross-check against the row's own reported absorption rates (not
    # re-derived from the glued string) to confirm the split assigned
    # values to the correct semantic slots, not just any valid split:
    # absorption_rate_rec = expenditure_rec / budget_rec * 100 = 159.03 /
    # 258.38 * 100 ~= 61.55, matching the row's own reported 61.55.
    budget_rec, expenditure_rec = float(repaired[1]), float(repaired[5])
    assert round(expenditure_rec / budget_rec * 100, 2) == 61.55


def test_taita_taveta_numbers_embedded_inside_hyphenated_name():
    # "The Governor's and Deputy Gover-\n163.61 - 76.23 - 76.23\nnor's
    # Office" - the source PDF's own line-wrap hyphenation splits the name
    # itself around the glued numbers. dehyphenate() (run later inside
    # clean_department_name()) rejoins "Gover-" + "nor's" once whitespace
    # is collapsed to single spaces, so it isn't repair_glued_numeric_cells's
    # own job to rejoin the hyphen - only to separate name tokens from
    # value tokens regardless of where each falls in the source text.
    row = [
        "The Governor's and Deputy Gover-\n163.61 - 76.23 - 76.23\nnor's Office",
        None, None, None, None, None, '-', '100.0', '-', '46.60', '-',
    ]
    repaired = repair_glued_numeric_cells(row)
    assert repaired == [
        "The Governor's and Deputy Gover- nor's Office",
        '163.61', '-', '76.23', '-', '76.23',
        '-', '100.0', '-', '46.60', '-',
    ]
    # absorption_rate_rec = expenditure_rec / budget_rec * 100 = 76.23 /
    # 163.61 * 100 ~= 46.6, matching the row's own reported 46.60.
    budget_rec, expenditure_rec = float(repaired[1]), float(repaired[5])
    assert round(expenditure_rec / budget_rec * 100, 1) == 46.6


def test_taita_taveta_glued_value_cell_not_name_cell():
    # 'Infrastructure and Public Works': this row's glue lands in the
    # first *value* cell (index 1), not the name cell - confirms the
    # repair isn't hardcoded to column 0.
    row = [
        'Infrastructure and Public Works', '14.34 95.40 4.23 - 4.23',
        None, None, None, None, '-', '100.0', '-', '29.50', '-',
    ]
    repaired = repair_glued_numeric_cells(row)
    assert repaired == [
        'Infrastructure and Public Works',
        '14.34', '95.40', '4.23', '-', '4.23',
        '-', '100.0', '-', '29.50', '-',
    ]


# --- Guard tests: shapes that must NOT be repaired -----------------------

def test_ambiguous_glued_pair_without_matching_none_run_untouched():
    # Taita Taveta (2023_24/03, page 529)'s own 'County Assembly' row - the
    # table's most severely corrupted row, confirmed against the source
    # text ("County Assembly 780.86 90.00 528.63 15.50 528.63 15.50 100.0
    # 100.0 67.70 17.22" followed immediately by "Public Service and
    # Administration 3,071.27 - 2,162.97 - 2,162.97 - 100.0 - 70.43 -"):
    # idx1-5 (budget/exchequer/expenditure-rec) are dropped entirely for
    # *both* departments - not glued anywhere recoverable, just gone - and
    # idx7-10 each vertically glue the two departments' own Rec/Dev value
    # via a newline instead of a space (e.g. idx9 '67.70\n70.43' is County
    # Assembly's own absorption_rate_rec stacked on Public Service and
    # Administration's). Public Service and Administration's row itself
    # survives elsewhere in the table only as a single stray '-' cell (see
    # process_department_table's real-row test), the rest of its data lost
    # with no unambiguous destination to redistribute into - repair must
    # leave this row exactly as extracted rather than guessing which of the
    # two stacked values belongs to which department.
    row = ['County Assembly', None, None, None, None, None, '15.50',
           '100.0\n100.0', '100.0\n-', '67.70\n70.43', '17.22\n-']
    repaired = repair_glued_numeric_cells(row)
    assert repaired[7] == '100.0\n100.0'
    assert repaired[8] == '100.0\n-'
    assert repaired[9] == '67.70\n70.43'
    assert repaired[10] == '17.22\n-'
    # The leading `None` run (idx1-5) has no source of extra tokens to
    # draw from (the name cell itself glued nothing), so it's untouched.
    assert repaired[1:6] == [None, None, None, None, None]


def test_character_interleaved_total_row_untouched():
    # Uasin Gishu (2022_23/03, page 563)'s TOTAL row: pdfplumber's glitch
    # here interleaves digits character-by-character within each single
    # token (e.g. '6,913631..1664'), not whole tokens glued with
    # whitespace - repair_glued_numeric_cells only ever splits on
    # whitespace, so a single-token cell like this is correctly left alone
    # (len(tokens) <= 1 short-circuits before any value-token check).
    row = ['Water, Irrigation\nTOTAL\nand Sanitation', '6,913631..1664',
           '5,141188..7959', '5,01901..1210', '1,028.05-', '4,8265..0232',
           '1,078.59-', '965..37', '104.9-', '693..62', '21.1-']
    assert repair_glued_numeric_cells(row) == row


def test_clean_row_unchanged():
    row = ['County Assembly', '687.93', '17.10', '475.72', '7.36', '459.45',
           '7.36', '96.6', '100.0', '66.8', '43.0']
    assert repair_glued_numeric_cells(row) == row


def test_multiword_department_name_without_glue_unchanged():
    # Multi-line names split into several whitespace tokens (via the
    # embedded '\n') but with no numeric tail must not be touched.
    row = ['Finance and Economic\nPlanning', '450.45', '55.00', '450.45',
           '35.50', '333.27', '17.00', '74.0', '47.9', '74.0', '30.9']
    assert repair_glued_numeric_cells(row) == row


def test_none_row_untouched():
    row = [None, None, None, None, None, None, '-', None, None, None, None]
    assert repair_glued_numeric_cells(row) == row


# --- find_data_start_row() companion fix: the real taita taveta
# (2023_24/03, `pdf.pages[528]`, printed page 529) 16-row raw table,
# exactly as `page.extract_tables()` returns it. Every real data row's
# idx1-5 are `None` or space-glued, so the old row[1:6] scan only found
# numeric evidence at the Total row (idx 15), dropping the whole county. --

TAITA_TAVETA_RAW_TABLE = [
    ['Department', 'Budget Allocation (Kshs.)\nMillions', None,
     'Exchequer Issues\n(Kshs.)\nMillions', None,
     'Expenditure (Kshs.)\nMillions', None,
     'Expenditure to\nExchequer Issues\n(%)', None,
     'Absorption rate\n(%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['County Assembly', None, None, None, None, None, '15.50',
     '100.0\n100.0', '100.0\n-', '67.70\n70.43', '17.22\n-'],
    [None, None, None, None, None, None, '-', None, None, None, None],
    ["The Governor’s and Deputy Gover-\n163.61 - 76.23 - 76.23\nnor’s Office",
     None, None, None, None, None, '-', '100.0', '-', '46.60', '-'],
    ['Finance and Economic Planning 258.38 200.00 159.03 126.50 159.03',
     None, None, None, None, None, '126.50', '100.0', '100.0', '61.55', '63.25'],
    ['Agriculture, Livestock and Fisheries 15.35 559.46 4.54 - 4.54',
     None, None, None, None, None, '-', '100.0', '-', '29.59', '-'],
    ['Water and Irrigation 10.45 1,045.73 8.27 21.00 8.27',
     None, None, None, None, None, '21.00', '100.0', '100.0', '79.15', '2.01'],
    ['Education and Libraries 247.59 59.30 92.29 - 92.29',
     None, None, None, None, None, '-', '100.0', '-', '37.27', '-'],
    ['Health 352.27 75.39 142.78 - 142.78',
     None, None, None, None, None, '-', '100.0', '-', '40.53', '-'],
    ['Trade, Tourism and Cooperative\n10.73 58.60 6.14 - 6.14\nDevelopment',
     None, None, None, None, None, '-', '100.0', '-', '57.27', '-'],
    ['County Public Service Board 13.48 - 7.46 - 7.46',
     None, None, None, None, None, '-', '100.0', '-', '55.31', '-'],
    ['Infrastructure and Public Works', '14.34 95.40 4.23 - 4.23',
     None, None, None, None, '-', '100.0', '-', '29.50', '-'],
    ['Lands, Environment and Natural\nResources', '20.99 68.00 9.67 - 9.67',
     None, None, None, None, '-', '100.0', '-', '46.09', '-'],
    ['Youth, Gender, Sports, Culture and\nSocial Services', '14.63 76.15 5.82 - 5.82',
     None, None, None, None, '-', '100.0', '-', '39.80', '-'],
    ['Total', '4,973.94', '2,328.02', '3,208.07', '163.00', '3,208.07',
     '163.00', '100.0', '100.0', '64.50', '7.00'],
]


def test_taita_taveta_find_data_start_row_not_misdirected_to_total(placeholder_pdf_path):
    extractor = DepartmentExtractor(placeholder_pdf_path, '2023_24', '03')
    assert extractor.find_data_start_row(TAITA_TAVETA_RAW_TABLE) == 2


def test_taita_taveta_end_to_end_recovers_twelve_of_thirteen_departments(placeholder_pdf_path):
    # The row between 'County Assembly' and 'The Governor's...Office' (idx
    # 3) is 'Public Service and Administration''s own row - its entire
    # data was lost with no recoverable trace except a stray '-', and its
    # name cell is None so it produces no record at all: the one
    # department of taita taveta's 13 that repair_glued_numeric_cells()
    # cannot recover (see test_ambiguous_glued_pair_without_matching_none_
    # run_untouched above for why idx7-10's vertical merge into 'County
    # Assembly' is also left untouched).
    extractor = DepartmentExtractor(placeholder_pdf_path, '2023_24', '03')
    records = extractor.process_department_table(TAITA_TAVETA_RAW_TABLE, 'taita taveta')

    assert len(records) == 12
    names = [r['department'] for r in records]
    assert 'Public Service and Administration' not in names

    county_assembly = next(r for r in records if r['department'] == 'County Assembly')
    assert county_assembly['budget_rec'] is None
    assert county_assembly['budget_dev'] is None
    assert county_assembly['exchequer_rec'] is None
    assert county_assembly['exchequer_dev'] is None
    assert county_assembly['expenditure_rec'] is None
    assert county_assembly['expenditure_dev'] == 15.5
    assert county_assembly['expenditure_to_exchequer_rec'] is None
    assert county_assembly['expenditure_to_exchequer_dev'] == 100.0
    assert county_assembly['absorption_rate_rec'] is None
    assert county_assembly['absorption_rate_dev'] == 17.22

    finance = next(r for r in records if r['department'] == 'Finance and Economic Planning')
    assert finance['budget_rec'] == 258.38
    assert finance['budget_dev'] == 200.0
    assert finance['expenditure_rec'] == 159.03
    assert finance['expenditure_dev'] == 126.5
