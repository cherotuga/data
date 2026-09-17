"""
Regression tests for department table detection, merging, and total-row
detection against the real 2020_21 Q3 corpus.

Investigative/debug helpers that predate the merge/dedup fix in
find_department_tables() (debug_show_all_detected_tables,
debug_merge_effectiveness, test_consecutive_page_hypothesis) have been
removed - their conclusions are now implemented in find_department_tables()
itself and are covered by test_department_table_detection's 47-unique/
0-duplicate assertions.
"""

import pdfplumber
import pytest
from extract_departments import DepartmentExtractor

# Kenya's 47 counties (for validation)
KENYA_COUNTIES = {
    'baringo', 'bomet', 'bungoma', 'busia', 'elgeyo_marakwet',
    'embu', 'garissa', 'homa_bay', 'isiolo', 'kajiado', 'kakamega',
    'kericho', 'kiambu', 'kilifi', 'kirinyaga', 'kisii', 'kisumu',
    'kitui', 'kwale', 'laikipia', 'lamu', 'machakos', 'makueni',
    'mandera', 'marsabit', 'meru', 'migori', 'mombasa', 'muranga',
    'nairobi_city', 'nakuru', 'nandi', 'narok', 'nyamira', 'nyandarua',
    'nyeri', 'samburu', 'siaya', 'taita_taveta', 'tana_river',
    'tharaka_nithi', 'trans_nzoia', 'turkana', 'uasin_gishu',
    'vihiga', 'wajir', 'west_pokot'
}


@pytest.mark.integration
def test_department_table_detection(real_pdf_path):
    """
    Verify we correctly identify exactly 47 department tables (one per county).
    """
    extractor = DepartmentExtractor(real_pdf_path, "2020_21", "03")
    dept_tables = extractor.find_department_tables()

    assert len(dept_tables) == 47, f"Should find exactly 47 department tables, found {len(dept_tables)}"

    found_counties = []
    invalid_counties = []

    for page_num, table, county_name in dept_tables:
        if county_name:
            county_clean = str(county_name).lower().replace(' ', '_')
            found_counties.append(county_clean)
            if county_clean not in KENYA_COUNTIES:
                invalid_counties.append((page_num, county_clean))
        else:
            invalid_counties.append((page_num, "EMPTY"))

    assert len(invalid_counties) == 0, f"Found invalid county names: {invalid_counties[:5]}"

    unique_counties = set(found_counties)
    assert len(unique_counties) == 47, f"Should have 47 unique counties, got {len(unique_counties)}"

    missing_counties = KENYA_COUNTIES - unique_counties
    assert len(missing_counties) == 0, f"Missing counties: {missing_counties}"

    duplicate_counties = [
        (county, found_counties.count(county))
        for county in unique_counties if found_counties.count(county) > 1
    ]
    assert len(duplicate_counties) == 0, f"Found duplicate counties: {duplicate_counties}"

    page_numbers = [page_num for page_num, _, _ in dept_tables]
    assert min(page_numbers) >= 1, "Page numbers should be valid"
    assert max(page_numbers) > 50, "Should span more than 50 pages for 47 counties"


@pytest.mark.integration
def test_consecutive_table_merging(real_pdf_path):
    """
    Merge consecutive tables from the same county into a single logical
    table. Wajir (pages 381+382, 0-indexed 380+381) is a known split table.
    """
    extractor = DepartmentExtractor(real_pdf_path, "2020_21", "03")

    test_pages = [380, 381]  # 0-indexed (pages 381+382 in 1-indexed)
    tables_to_merge = []

    with pdfplumber.open(real_pdf_path) as pdf:
        for page_idx in test_pages:
            page = pdf.pages[page_idx]
            for table in page.extract_tables():
                if table and extractor.is_department_table_header(table):
                    tables_to_merge.append((page_idx + 1, table))
                    break

    assert len(tables_to_merge) == 2, f"Expected 2 tables, found {len(tables_to_merge)}"

    page1, table1 = tables_to_merge[0]
    page2, table2 = tables_to_merge[1]

    merged_table = extractor.merge_consecutive_department_tables(table1, table2)

    expected_min_rows = max(len(table1), len(table2))
    assert len(merged_table) >= expected_min_rows, (
        f"Row count: {len(merged_table)} < {expected_min_rows}"
    )
    assert merged_table and len(merged_table[0]) == 11, (
        f"Column count: {len(merged_table[0]) if merged_table else 0} != 11"
    )

    header_rows = sum(1 for row in merged_table[:5] if row and extractor.is_likely_header_row(row))
    assert header_rows >= 2, f"Header structure: {header_rows} header rows (expected >=2)"

    data_rows = merged_table[header_rows:]
    dept_count = sum(
        1 for row in data_rows
        if row and row[0] and str(row[0]).strip()
        and str(row[0]).strip().lower() not in ['total', 'sub-total']
    )
    assert dept_count > 0, "Expected at least one department row after merge"


@pytest.mark.integration
def test_continuation_detection(real_pdf_path):
    """
    Detect when two tables are continuations vs separate tables, using
    Wajir's known consecutive split (pages 381+382) as the positive case.
    """
    extractor = DepartmentExtractor(real_pdf_path, "2020_21", "03")

    with pdfplumber.open(real_pdf_path) as pdf:
        page381 = pdf.pages[380]  # 0-indexed
        page382 = pdf.pages[381]

        wajir_table1 = None
        wajir_table2 = None

        for table in page381.extract_tables():
            if table and extractor.is_department_table_header(table):
                wajir_table1 = table
                break

        for table in page382.extract_tables():
            if table and extractor.is_department_table_header(table):
                wajir_table2 = table
                break

    assert wajir_table1 and wajir_table2, "Could not find Wajir tables"

    assert extractor.is_continuation_table(wajir_table1, wajir_table2, "wajir", "wajir"), (
        "Should be identified as continuation"
    )
    assert not extractor.is_continuation_table(wajir_table1, wajir_table2, "wajir", "mombasa"), (
        "Should not merge different counties"
    )

    dept_names1 = [
        str(row[0]).strip().lower() for row in wajir_table1[2:]
        if row and row[0] and str(row[0]).strip()
        and str(row[0]).strip().lower() not in ['total', 'sub-total', '', 'department']
    ]
    dept_names2 = [
        str(row[0]).strip().lower() for row in wajir_table2[2:]
        if row and row[0] and str(row[0]).strip()
        and str(row[0]).strip().lower() not in ['total', 'sub-total', '', 'department']
    ]

    overlap = set(dept_names1) & set(dept_names2)
    assert len(overlap) == 0, f"Department overlap found: {overlap}"


@pytest.mark.integration
def test_numeric_total_detection(real_pdf_path):
    """
    Detect numeric-only total rows (empty department name but summary
    numbers), e.g. Elgeyo Marakwet page 72 row 8: ['', '3,502.64', ...].
    """
    extractor = DepartmentExtractor(real_pdf_path, "2020_21", "03")

    with pdfplumber.open(real_pdf_path) as pdf:
        page71 = pdf.pages[70]  # 0-indexed
        page72 = pdf.pages[71]

        elgeyo_table1 = None
        elgeyo_table2 = None

        for table in page71.extract_tables():
            if table and extractor.is_department_table_header(table):
                elgeyo_table1 = table
                break

        for table in page72.extract_tables():
            if table and extractor.is_department_table_header(table):
                elgeyo_table2 = table
                break

    assert elgeyo_table1 and elgeyo_table2, "Could not find Elgeyo Marakwet tables"

    assert extractor.has_total_row(elgeyo_table2), "Should detect numeric-only total row"

    assert extractor.is_continuation_table(
        elgeyo_table1, elgeyo_table2, "elgeyo marakwet", "elgeyo marakwet"
    ), "Elgeyo Marakwet should be detected as a continuation"
