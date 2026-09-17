#!/usr/bin/env python3
"""
Debug process_department_table - Test Each Failure Point

Test each potential failure point systematically:
1. find_data_start_row() - what row does it return?
2. 11-column requirement - do tables actually have 11 columns?
3. Empty string check - is this really the issue?
4. process_department_table() - what does it actually return?
"""

import pdfplumber
from pathlib import Path
from extract_departments import DepartmentExtractor

def test_find_data_start_row():
    """
    Test 1: Check what find_data_start_row() returns for actual detected tables
    """
    print("🧪 Test 1: find_data_start_row() Analysis")
    print("="*70)

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"
    extractor = DepartmentExtractor(pdf_file, "2020_21", "03")

    # Get the 47 final tables (after merging)
    department_tables = extractor.find_department_tables()

    print(f"   Testing find_data_start_row() on first 10 of {len(department_tables)} tables:")
    print("   " + "-" * 65)

    data_start_results = []

    for i, (page_num, table_data, county) in enumerate(department_tables[:10]):
        if not table_data:
            continue

        # Test the method
        data_start_row = extractor.find_data_start_row(table_data)
        table_rows = len(table_data)

        # Show table structure
        print(f"\n   📄 Table {i+1} ({county}, Page {page_num+1}):")
        print(f"      Total rows: {table_rows}")
        print(f"      Data start row: {data_start_row}")

        if data_start_row >= table_rows:
            print(f"      🚨 ERROR: Data start ({data_start_row}) >= total rows ({table_rows})")
            data_start_results.append("ERROR")
        else:
            print(f"      ✅ OK: Data available from row {data_start_row}")
            data_start_results.append("OK")

        # Show first few rows for context
        print(f"      Table structure:")
        for row_idx in range(min(5, len(table_data))):
            first_cell = table_data[row_idx][0] if table_data[row_idx] else ""
            marker = "→ DATA START" if row_idx == data_start_row else ""
            print(f"        Row {row_idx}: '{first_cell}' {marker}")

    print(f"\n   📊 Results: {data_start_results.count('OK')} OK, {data_start_results.count('ERROR')} errors")
    return data_start_results.count('ERROR') == 0

def test_eleven_column_requirement():
    """
    Test 2: Check if tables have exactly 11 columns
    """
    print("\n🧪 Test 2: 11-Column Requirement Analysis")
    print("="*70)

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"
    extractor = DepartmentExtractor(pdf_file, "2020_21", "03")
    department_tables = extractor.find_department_tables()

    print(f"   Testing column counts on first 10 of {len(department_tables)} tables:")
    print("   " + "-" * 65)

    column_counts = []

    for i, (page_num, table_data, county) in enumerate(department_tables[:10]):
        if not table_data:
            continue

        # Get data rows (after headers)
        data_start_row = extractor.find_data_start_row(table_data)
        if data_start_row >= len(table_data):
            print(f"\n   📄 Table {i+1} ({county}): No data rows available")
            continue

        data_rows = table_data[data_start_row:]

        print(f"\n   📄 Table {i+1} ({county}, Page {page_num+1}):")

        # Check column counts in data rows
        col_counts_in_table = []
        valid_rows = 0

        for row_idx, row in enumerate(data_rows[:5]):  # Check first 5 data rows
            if not row:
                continue
            col_count = len(row)
            col_counts_in_table.append(col_count)

            dept_name = row[0] if row else ""
            status = "✅ 11 cols" if col_count == 11 else f"❌ {col_count} cols"

            print(f"      Row {data_start_row + row_idx}: {status} | '{dept_name}'")

            if col_count >= 11:
                valid_rows += 1

        if col_counts_in_table:
            avg_cols = sum(col_counts_in_table) / len(col_counts_in_table)
            print(f"      📊 Average columns: {avg_cols:.1f}, Valid rows: {valid_rows}/{len(col_counts_in_table)}")
            column_counts.extend(col_counts_in_table)

    from collections import Counter
    col_count_freq = Counter(column_counts)
    print(f"\n   📊 Column count frequency across all tested rows:")
    for cols, freq in sorted(col_count_freq.items()):
        print(f"      {cols} columns: {freq} rows")

    return sum(1 for c in column_counts if c >= 11) / len(column_counts) if column_counts else 0

def test_empty_string_check():
    """
    Test 3: Test the empty string check hypothesis
    """
    print("\n🧪 Test 3: Empty String Check Analysis")
    print("="*70)

    # Test the actual logic from find_data_start_row()
    test_strings = [
        "County Executive",
        "Health Services",
        "rec",
        "dev",
        "Department",
        "",
        "Governor/County Executive Services"
    ]

    print("   Testing keyword matching logic:")
    print("   " + "-" * 50)

    for test_str in test_strings:
        first_cell = test_str.lower()

        # Test each keyword
        matches = []
        for keyword in ['department', 'rec', 'dev', '']:
            if keyword in first_cell:
                matches.append(keyword)

        would_skip = len(matches) > 0
        print(f"      '{test_str}' → matches: {matches} → skip: {would_skip}")

    # Test the specific empty string issue
    print(f"\n   🔍 Empty string test:")
    print(f"      '' in 'Health Services': {'' in 'Health Services'}")
    print(f"      '' in 'County Executive': {'' in 'County Executive'}")
    print(f"      '' in '': {'' in ''}")

    return True

def test_process_department_table_output():
    """
    Test 4: See what process_department_table() actually returns
    """
    print("\n🧪 Test 4: process_department_table() Output Analysis")
    print("="*70)

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"
    extractor = DepartmentExtractor(pdf_file, "2020_21", "03")
    department_tables = extractor.find_department_tables()

    print(f"   Testing process_department_table() on first 10 of {len(department_tables)} tables:")
    print("   " + "-" * 65)

    total_records = 0
    successful_tables = 0

    for i, (page_num, table_data, county) in enumerate(department_tables[:10]):
        print(f"\n   📄 Table {i+1} ({county}, Page {page_num+1}):")

        # Call the actual method
        records = extractor.process_department_table(table_data, county)

        print(f"      Records extracted: {len(records)}")
        total_records += len(records)

        if len(records) > 0:
            successful_tables += 1
            print(f"      ✅ Success: {len(records)} departments")
            # Show first few departments
            for j, record in enumerate(records[:3]):
                print(f"        Dept {j+1}: {record['department']}")
        else:
            print(f"      ❌ Failure: No records extracted")

    print(f"\n   📊 Summary:")
    print(f"      Successful tables: {successful_tables}/10")
    print(f"      Total records: {total_records}")
    print(f"      Average per table: {total_records/10:.1f}")

    return successful_tables, total_records

if __name__ == "__main__":
    print("🧪 Running Systematic process_department_table Debug\n")

    try:
        # Test each potential failure point
        find_data_working = test_find_data_start_row()
        col_requirement_pass_rate = test_eleven_column_requirement()
        test_empty_string_check()
        successful_tables, total_records = test_process_department_table_output()

        print(f"\n" + "="*70)
        print("📊 SYSTEMATIC DEBUG RESULTS:")
        print("="*70)
        print(f"1. find_data_start_row():     {'✅ Working' if find_data_working else '❌ Issues found'}")
        print(f"2. 11-column requirement:     {col_requirement_pass_rate:.1%} pass rate")
        print(f"3. Empty string check:        Tested above")
        print(f"4. process_department_table: {successful_tables}/10 tables, {total_records} total records")

        print(f"\n🎯 BOTTLENECK IDENTIFIED:")
        if not find_data_working:
            print("   → find_data_start_row() is the primary issue")
        elif col_requirement_pass_rate < 0.5:
            print("   → 11-column requirement is too strict")
        elif successful_tables < 5:
            print("   → process_department_table() logic has issues")
        else:
            print("   → Need to test more tables or investigate other factors")

    except Exception as e:
        print(f"❌ Debug test failed: {e}")
        import traceback
        traceback.print_exc()