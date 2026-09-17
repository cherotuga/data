"""
Regression tests for the process_department_table() pipeline's three
preconditions - find_data_start_row(), the 11-column table shape, and
process_department_table() itself - against the real 2020_21 Q3 corpus.

Baseline values below were observed by running the full pipeline against the
real PDF in this session (all 47 merged department tables, not just a
sample): 0/47 find_data_start_row errors, 723/723 data rows at exactly 11
columns, 47/47 tables producing at least one record, 677 total records.
"""

import pytest
from extract_departments import DepartmentExtractor


@pytest.mark.integration
def test_find_data_start_row_never_exceeds_table_bounds(real_pdf_path):
    extractor = DepartmentExtractor(real_pdf_path, "2020_21", "03")
    department_tables = extractor.find_department_tables()
    assert len(department_tables) == 47

    for page_num, table_data, county in department_tables:
        assert table_data, f"empty table for {county} (page {page_num + 1})"
        data_start_row = extractor.find_data_start_row(table_data)
        assert data_start_row < len(table_data), (
            f"{county} (page {page_num + 1}): data_start_row "
            f"{data_start_row} >= {len(table_data)} rows"
        )


@pytest.mark.integration
def test_data_rows_have_eleven_columns(real_pdf_path):
    extractor = DepartmentExtractor(real_pdf_path, "2020_21", "03")
    department_tables = extractor.find_department_tables()

    col_counts = []
    for page_num, table_data, county in department_tables:
        data_start_row = extractor.find_data_start_row(table_data)
        for row in table_data[data_start_row:]:
            if row:
                col_counts.append(len(row))

    assert col_counts, "no data rows found across any table"
    assert all(c == 11 for c in col_counts), (
        f"expected every data row to have exactly 11 columns, "
        f"got counts {sorted(set(col_counts))}"
    )


@pytest.mark.integration
def test_process_department_table_extracts_records_for_every_table(real_pdf_path):
    extractor = DepartmentExtractor(real_pdf_path, "2020_21", "03")
    department_tables = extractor.find_department_tables()

    total_records = 0
    successful_tables = 0
    for page_num, table_data, county in department_tables:
        records = extractor.process_department_table(table_data, county)
        total_records += len(records)
        if records:
            successful_tables += 1

    assert successful_tables == len(department_tables), (
        f"{successful_tables}/{len(department_tables)} tables produced records"
    )
    assert total_records > 600, f"expected >600 total records, got {total_records}"
