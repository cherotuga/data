"""
TDD Tests 2-6 from TODO.md's "TDD Test Plan (Tests 2-6)" section.

Tests 2/3/5 run against test_department_data.csv (regenerated after the
clean_department_name() hyphenation fix - see TODO.md/conftest.py for why
DepartmentExtractor doesn't need the real PDF for most tests) or synthetic
data, and are fast. Test 4 exercises validate_department_data() with the
literal Baringo/County Assembly numbers from TODO.md's own worked example.
Test 6 is the only one that needs the real PDF, so it's integration-marked.
"""

import math

import pandas as pd
import pytest
from extract_departments import DepartmentExtractor

CSV_PATH = "department/test_department_data.csv"

EXPECTED_COLUMNS = [
    'county', 'year', 'quarter', 'department',
    'budget_rec', 'budget_dev', 'exchequer_rec', 'exchequer_dev',
    'expenditure_rec', 'expenditure_dev', 'expenditure_to_exchequer_rec',
    'expenditure_to_exchequer_dev', 'absorption_rate_rec', 'absorption_rate_dev',
]


@pytest.fixture(scope="module")
def department_df():
    return pd.read_csv(CSV_PATH)


def make_extractor(placeholder_pdf_path):
    return DepartmentExtractor(placeholder_pdf_path, '2020_21', '03')


# --- Test 2: test_department_data_structure ---------------------------------

def test_department_data_structure(department_df):
    assert list(department_df.columns) == EXPECTED_COLUMNS
    assert len(department_df.columns) == 14

    # Department names present in every row, no header-row contamination
    # (a raw table header row leaking through would read literally
    # "Department" or be blank).
    assert department_df['department'].notna().all()
    assert not (department_df['department'].str.strip().str.lower() == 'department').any()
    assert (department_df['department'].str.strip() != '').all()

    # Rec/Dev pairing present for every metric
    for metric in ['budget', 'exchequer', 'expenditure', 'absorption_rate']:
        assert f'{metric}_rec' in department_df.columns
        assert f'{metric}_dev' in department_df.columns

    # Numeric budget data (allowing NaN for genuinely missing cells, but the
    # column dtype itself must be numeric, not leftover strings)
    for col in EXPECTED_COLUMNS[4:]:
        assert pd.api.types.is_numeric_dtype(department_df[col]), f"{col} is not numeric"


# --- Test 3: test_column_mapping ---------------------------------------------

def test_column_mapping(department_df):
    assert list(department_df.columns) == EXPECTED_COLUMNS

    # TODO.md's original spec says absorption rates should fall in a
    # "0-200%" range, but Phase 1 root-caused several confirmed-genuine
    # values far outside that (e.g. 5785.4%, see KNOWN_SOURCE_ISSUES.csv) -
    # so this checks "positive, no upper cap" instead of encoding a range
    # that would fail against data already confirmed correct.
    for col in ['absorption_rate_rec', 'absorption_rate_dev']:
        values = department_df[col].dropna()
        assert (values >= 0).all(), f"{col} has negative values"

    # expenditure-to-exchequer ratios: reasonable means finite and
    # non-negative (exchequer=0 rows produce no ratio at all, not inf/-inf).
    for col in ['expenditure_to_exchequer_rec', 'expenditure_to_exchequer_dev']:
        values = department_df[col].dropna()
        assert (values >= 0).all(), f"{col} has negative values"
        assert values.apply(math.isfinite).all(), f"{col} has non-finite values"


# --- Test 4: test_dual_validation --------------------------------------------

def test_dual_validation_baringo_county_assembly_example(placeholder_pdf_path):
    # Literal worked example from TODO.md's Test 4 spec: Baringo County
    # Assembly, budget_rec=687.93, expenditure_rec=459.45 -> absorption
    # ~66.8%; exchequer_rec=475.72 -> expenditure/exchequer ratio ~96.6%.
    # Confirmed these are the real extracted values for this row in
    # test_department_data.csv.
    record = {
        'county': 'baringo',
        'department': 'County Assembly',
        'budget_rec': 687.93, 'budget_dev': 0.0,
        'exchequer_rec': 475.72, 'exchequer_dev': 0.0,
        'expenditure_rec': 459.45, 'expenditure_dev': 0.0,
        'absorption_rate_rec': 66.8, 'absorption_rate_dev': 0.0,
        'expenditure_to_exchequer_rec': 96.6, 'expenditure_to_exchequer_dev': 0.0,
    }

    calculated_absorption = (record['expenditure_rec'] / record['budget_rec']) * 100
    calculated_ratio = (record['expenditure_rec'] / record['exchequer_rec']) * 100
    assert calculated_absorption == pytest.approx(66.8, abs=0.1)
    assert calculated_ratio == pytest.approx(96.6, abs=0.1)

    results = make_extractor(placeholder_pdf_path).validate_department_data([record])
    assert results['absorption_rate_mismatches'] == 0
    assert results['expenditure_ratio_mismatches'] == 0


def test_dual_validation_across_real_data(department_df, placeholder_pdf_path):
    # Same dual validation, run across the full real extraction output
    # rather than one hand-picked row - every mismatch it finds must already
    # be accounted for in KNOWN_SOURCE_ISSUES.csv (Phase 1's root-causing
    # work), i.e. no new, unexplained issues on this baseline PDF.
    records = department_df.to_dict('records')
    results = make_extractor(placeholder_pdf_path).validate_department_data(records)
    assert results['new_issue_count'] == 0, results['new_data_quality_issues']


# --- Test 5: test_multi_row_department_merging -------------------------------

# Real corrupted strings pulled from this corpus (not invented), captured
# before the hyphenation fix in clean_department_name() - see
# KNOWN_SOURCE_ISSUES.csv history and TODO.md's TDD Test 5 spec.
REAL_HYPHEN_BROKEN_NAMES = [
    ("Lands, Housing & Urban Devel- Opment", "Lands, Housing & Urban Development"),
    ("Trade, Tourism and Enter- Prise", "Trade, Tourism and Enterprise"),
    ("Physical Planning & Ur- Ban Development", "Physical Planning & Urban Development"),
    ("Public Health, Medical Ser- Vice and Sanitation", "Public Health, Medical Service and Sanitation"),
    ("Public Services, Special Pro- Gram and Decentralization Unit",
     "Public Services, Special Program and Decentralization Unit"),
    ("Environment & Natural Re- Sources", "Environment & Natural Resources"),
]


@pytest.mark.parametrize("raw,expected", REAL_HYPHEN_BROKEN_NAMES)
def test_multi_row_department_merging(placeholder_pdf_path, raw, expected):
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.clean_department_name(raw) == expected


def test_multi_row_merging_preserves_genuine_hyphenated_compounds(placeholder_pdf_path):
    # A genuine mid-word compound (no space after the hyphen) must survive
    # unchanged - this is the signal that distinguishes a real compound from
    # a line-wrap artifact.
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.clean_department_name(
        "Agriculture, Livestock, Fisheries and Co-Operative Development"
    ) == "Agriculture, Livestock, Fisheries and Co-Operative Development"


# --- is_department_table_header(): whitespace/hyphenation-tolerant matching -

# Real header rows pulled from the corpus (not invented) - see TODO.md Phase 4
# Bug Tracker. Samburu (2022_23 Q1, page 399): a line-wrap puts a newline
# *between* "Exchequer" and "Issues" with no space, breaking the
# 'exchequer issues' substring check until whitespace got normalized (4a).
SAMBURU_WHITESPACE_WRAPPED_HEADER = [
    ['Department', 'Budget Allocation\n(Kshs.Million)', None,
     'Exchequer\nIssues (Kshs.\nMillion)', None, 'Expenditure\n(Kshs.Million)', None,
     'Expenditure\nto Exchequer\nIssues (%)', None, 'Absorption\nrate (%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
]

# Kiambu (2024_25 Q1, page 197): the header wraps mid-word with a hyphen
# ("Expen-\nditure to\nExchequer\nIssues (%)", "Absorp-\ntion rate (%)"),
# which whitespace-normalizing alone turns into "expen- diture" / "absorp-
# tion" - still two unmatched fragments - until dehyphenate() rejoins them.
KIAMBU_HYPHEN_WRAPPED_HEADER = [
    ['Department', 'Budget Allocation\n(Kshs.)', None, 'Exchequer Issues\n(Kshs. )', None,
     'Expenditure\n(Kshs.)', None, 'Expen-\nditure to\nExchequer\nIssues (%)', None,
     'Absorp-\ntion rate\n(%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
]


@pytest.mark.parametrize("table", [SAMBURU_WHITESPACE_WRAPPED_HEADER, KIAMBU_HYPHEN_WRAPPED_HEADER])
def test_is_department_table_header_tolerates_wrapped_headers(placeholder_pdf_path, table):
    extractor = make_extractor(placeholder_pdf_path)
    assert extractor.is_department_table_header(table)


# --- Test 6: test_integration_47_counties ------------------------------------

@pytest.mark.integration
def test_integration_47_counties(real_pdf_path):
    extractor = DepartmentExtractor(real_pdf_path, "2020_21", "03")
    df = extractor.extract_all_departments()

    assert not df.empty
    assert df['county'].nunique() == 47
    assert list(df.columns) == EXPECTED_COLUMNS

    dept_counts = df.groupby('county').size()
    assert (dept_counts >= 8).all(), (
        f"counties with <8 departments: {dept_counts[dept_counts < 8].to_dict()}"
    )
