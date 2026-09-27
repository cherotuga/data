"""
Regression tests for Phase 4f bug classes #11 (Rec/Dev subheader-detection
fragility) and #12 (header exact-pattern-match fragility) from TODO.md,
bundled and fixed together in Phase 4g's seventh fix cycle since both are
threshold/tolerance tweaks to the same is_department_table_header() /
has_recurrent_development_structure() detection stage.

Root causes:
- has_recurrent_development_structure() originally required the literal
  substrings 'rec'/'dev' in a subheader row. Two real-world variants never
  contain them: "Rev" printed in place of some "Rec" cells (Vihiga), and
  "DVT." printed in place of "DEV" (West Pokot, Turkana) - both confirmed
  live below. Fixed by also counting 'rev'/'dvt' toward the same threshold.
- is_department_table_header()'s exact_patterns list required rigid
  substrings for each canonical column. Several confirmed real headers
  reword, drop, or split a column's wording just enough to miss: kajiado
  drops "Exchequer Issues" entirely ("Expenditure to (%)"), taita taveta
  drops "to" ("Expenditure Exchequer (%)"), and West Pokot's era prints
  literal letter-spaced text ("% o f E x p e n d i t u r e"), which
  collapse_letter_spacing() now rejoins before pattern matching. Fixed by
  widening the exact_patterns regexes with these confirmed alternatives.

Deliberately NOT fixed here: Uasin Gishu's (2021_22/03, p440) instance of
bug #11, where the source page prints no Rec/Dev subheader row at all.
A blanket "no signal -> assume True" fallback was considered and rejected:
it would be structurally indistinguishable from TANA_RIVER_ORPHAN_FRAGMENT
in test_page_split_continuation.py, which must keep returning False from
is_department_table_header() for _recover_orphaned_continuation_fragments()
(fix cycle 3) to keep working on real corpus PDFs. This remains an open gap
- see TODO.md.

All fixtures below are real table shapes pulled directly via a live
pdfplumber read of the cited corpus PDFs (page numbers are pdfplumber's own
1-indexed page.page_number, confirmed by direct inspection - not assumed
from TODO.md prose, which in two cases cited an off-by-one page number).
"""

from extract_departments import DepartmentExtractor


def make_extractor(placeholder_pdf_path):
    return DepartmentExtractor(placeholder_pdf_path, '2020_21', '03')


# --- Vihiga (2015_16/02/county/2015_16_02_county.pdf, page 340) -------------
# 3 of 5 Rec/Dev pairs use "Rev" instead of "Rec". Also compounds with the
# 2014_15/03-era "Expenditure to Annual Budget (%)" absorption wording (a
# genuinely different phrase, not just reworded) - but that alone still
# leaves 5/6 exact patterns, so this table was blocked solely by the Rec/Dev
# check, not the pattern count.

VIHIGA_TABLE = [
    ['Department', 'Annual Budget\nAllocation (Kshs.\nMillion)', None,
     '6 Months Ex-\nchequer Issues\n(Kshs.Million)', None,
     '6 Months\nExpenditure\n(Kshs.Million)', None,
     'Expenditure\nto Exchequer\nIssues (%)', None,
     'Expenditure to\nAnnual Budget\n(%)', None],
    ['', 'Rec', 'Dev', 'Rev', 'Dev', 'Rec', 'Dev', 'Rev', 'Dev', 'Rev', 'Dev'],
]


def test_vihiga_rev_typo_recognized_as_rec_dev_structure(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.has_recurrent_development_structure(VIHIGA_TABLE)


def test_vihiga_recognized_as_department_table(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.is_department_table_header(VIHIGA_TABLE)


# --- West Pokot (2014_15/03/county/2014_15_03_county.pdf, page 320) ---------
# Every one of the 5 Rec/Dev pairs uses "DVT." instead of "DEV". Also prints
# two of its ratio-column headers with a literal space between every letter
# ("% o f E x p e n d i t u r e", "% o f Expenditure to Budget Allocation"),
# which collapse_letter_spacing() must rejoin before pattern matching.

WEST_POKOT_TABLE = [
    ['DEPARTMENT', 'BUDGET\nALLOCATION\n(Kshs million)', None,
     'EXCHEQUER\nISSUES\n(Kshs million))', None,
     'EXPENDITURE\n( K s h s m i l l i o n)', None,
     '% o f E x p e n d i t u r e\nto Exchequer\nIssues', None,
     '% o f Expenditure\nto Budget\nAllocation', None],
    ['', 'REC.', 'DVT.', 'REC.', 'DVT.', 'REC.', 'DVT.', 'REC.', 'DVT.', 'REC.', 'DVT.'],
]


def test_west_pokot_dvt_typo_recognized_as_rec_dev_structure(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.has_recurrent_development_structure(WEST_POKOT_TABLE)


def test_west_pokot_recognized_as_department_table(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.is_department_table_header(WEST_POKOT_TABLE)


# --- Turkana (2016_17/02/county/2016_17_02_county.pdf, page 285) ------------
# Same "DVT." typo as West Pokot, but with fully-standard header wording
# (including "Absorption rate (%)" already spelled out) - isolates the
# Rec/Dev-typo fix from the header-pattern fix, confirming each stands on
# its own.

TURKANA_TABLE = [
    ['DEPARTMENT', 'BUDGET\nALLOCATION\n(Kshs. Million)', None,
     'First half FY 2016/17\nExchequer Issues\n(Kshs. Million)', None,
     'First half FY\n2016/17 Expenditure\n(Kshs. Million)', None,
     'First half\nFY 2016/17\nExpenditure\nto Exchequer\nIssues (%)', None,
     'First half\nFY 2016/17\nAbsorption rate\n(%)', None],
    ['', 'REC.', 'DVT.', 'REC.', 'DVT.', 'REC.', 'DVT.', 'REC.', 'DVT.', 'REC.', 'DVT.'],
]


def test_turkana_dvt_typo_recognized_as_rec_dev_structure(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.has_recurrent_development_structure(TURKANA_TABLE)


def test_turkana_recognized_as_department_table(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.is_department_table_header(TURKANA_TABLE)


# --- Kiambu (2014_15/03/county/2014_15_03_county.pdf, page 115) - control ---
# Clean "REC"/"DEV" subheader (no typo) and its own absorption wording
# ("(%) OF EXPENDITURE TO BUDGET ALLOCATION") already matched the
# pre-existing absorption alt-pattern. Confirms fix cycle 7 doesn't disturb
# an already-passing table that merely looks superficially similar.

KIAMBU_TABLE = [
    ['DEPARTMENT', 'BUDGET ALLOCATION\n(In. Kshs. Million)', None,
     'EXCHEQUER ISSUES\n(Kshs.Million)', None,
     'EXP3NDITURE (Kshs.\nMillion)', None,
     '% OF EXPENDITURE\nTO EXCHEQUER ISSUES', None,
     '(%) OF EXPENDITURE TO\nBUDGET ALLOCATION', None],
    ['', 'REC', 'DEV', 'REC', 'DEV', 'REC', 'DEV', 'REC', 'DEV', 'REC', 'DEV'],
]


def test_kiambu_control_still_recognized_as_department_table(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.has_recurrent_development_structure(KIAMBU_TABLE)
    assert extractor.is_department_table_header(KIAMBU_TABLE)


# --- kajiado (2024_25/03/county/2024_25_03_county.pdf, pages 181-182) -------
# Standard "Rec"/"Dev" subheader (no typo) but the fifth header column drops
# "Exchequer Issues" entirely: "Expenditure to (%)" instead of "Expenditure
# to Exchequer Issues (%)". Isolates the header-pattern fix from the
# Rec/Dev-typo fix - this table was blocked purely on pattern count (4/6),
# not the Rec/Dev check.

KAJIADO_TABLE = [
    ['Department', 'Revised Gross Budget\nAllocation (Kshs.\nMillion)', None,
     'Exchequer Received,\n(Kshs.Million)', None,
     'Expenditure (Kshs.\nMillion)', None,
     'Expenditure\nto (%)', None,
     'Absorption\nrate (%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
]


def test_kajiado_dropped_exchequer_wording_recognized_as_department_table(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.is_department_table_header(KAJIADO_TABLE)


# --- taita taveta (2024_25/03/county/2024_25_03_county.pdf, page 583) -------
# Same era/layout as kajiado, but drops only "to": "Expenditure Exchequer
# (%)" instead of "Expenditure to Exchequer Issues (%)" - a different enough
# wording gap that it needs its own alt-pattern branch, not just the one
# that recovers kajiado.

TAITA_TAVETA_TABLE = [
    ['Department', 'Revised Gross Budget Alloca-\ntion (Kshs.Million)', None,
     'Exchequer Received, (Kshs.\nMillion)', None,
     'Expenditure (Kshs.Million)', None,
     'Expenditure\nExchequer\n(%)', None,
     'Absorption\nrate (%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
]


def test_taita_taveta_dropped_to_recognized_as_department_table(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.is_department_table_header(TAITA_TAVETA_TABLE)
