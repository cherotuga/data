#!/usr/bin/env python3
"""
Test Department Extraction - Test Driven Development

Test 1: Department Table Detection Across All 47 Counties
"""

import pandas as pd
import pytest
from pathlib import Path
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

def test_department_table_detection():
    """
    Test 1: Verify we correctly identify exactly 47 department tables (one per county)

    This test validates our core table detection logic across the complete PDF
    """

    # Use our test PDF (contains all 47 counties)
    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"
    assert Path(pdf_file).exists(), f"Test PDF not found: {pdf_file}"

    extractor = DepartmentExtractor(pdf_file, "2020_21", "03")

    print("🔍 Starting department table detection across complete PDF...")

    # Find department tables (process complete PDF for all 47 counties)
    dept_tables = extractor.find_department_tables()

    print(f"📊 Found {len(dept_tables)} department tables")

    # TEST 1: Should find exactly 47 department tables (one per county)
    assert len(dept_tables) == 47, f"Should find exactly 47 department tables, found {len(dept_tables)}"

    # TEST 2: Extract county names and validate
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

    print(f"🏛️  Extracted counties: {sorted(found_counties)[:10]}...")  # Show first 10

    # TEST 3: All county names should be valid (no "the", "unknown", empty)
    assert len(invalid_counties) == 0, f"Found invalid county names: {invalid_counties[:5]}"

    # TEST 4: Should have all 47 unique counties
    unique_counties = set(found_counties)
    assert len(unique_counties) == 47, f"Should have 47 unique counties, got {len(unique_counties)}"

    # TEST 5: Check for missing counties
    missing_counties = KENYA_COUNTIES - unique_counties
    assert len(missing_counties) == 0, f"Missing counties: {missing_counties}"

    # TEST 6: Check for duplicate counties (should be exactly one table per county)
    duplicate_counties = []
    for county in unique_counties:
        count = found_counties.count(county)
        if count > 1:
            duplicate_counties.append((county, count))

    assert len(duplicate_counties) == 0, f"Found duplicate counties: {duplicate_counties}"

    # TEST 7: Page numbers should be reasonable (tables spread across PDF)
    page_numbers = [page_num for page_num, _, _ in dept_tables]
    min_page, max_page = min(page_numbers), max(page_numbers)

    print(f"📄 Pages: {min_page} to {max_page}")
    assert min_page >= 1, "Page numbers should be valid"
    assert max_page > 50, "Should span more than 50 pages for 47 counties"

    print("✅ Test 1 PASSED: Found exactly 47 department tables with valid county names")
    return dept_tables

def debug_show_all_detected_tables():
    """
    Debug Test: Show detailed breakdown of all 62 detected tables

    This will help us identify the 15 false positives by showing:
    - Page number, county, table dimensions
    - First few rows to see table structure
    - Which header patterns matched
    """
    print("\n🔍 DEBUG: Analyzing all detected tables...")

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"
    extractor = DepartmentExtractor(pdf_file, "2020_21", "03")

    # Get all detected tables
    all_tables = extractor.find_department_tables()

    print(f"📊 Found {len(all_tables)} total tables")
    print(f"🎯 Expected: 47 tables (one per county)")
    print(f"❌ Extra: {len(all_tables) - 47} false positives to identify\n")

    # Group by county to see duplicates
    county_counts = {}
    for page_num, table, county_name in all_tables:
        county_key = county_name or "UNKNOWN"
        if county_key not in county_counts:
            county_counts[county_key] = []
        county_counts[county_key].append((page_num, table))

    print("📋 TABLE BREAKDOWN BY COUNTY:")
    print("=" * 60)

    for county, tables in sorted(county_counts.items()):
        print(f"\n🏛️  {county.upper()}: {len(tables)} table(s)")

        for i, (page_num, table) in enumerate(tables):
            table_dims = f"{len(table)}×{len(table[0]) if table else 0}"
            print(f"   Table {i+1}: Page {page_num+1}, Size {table_dims}")

            # Show first 2 rows to see structure
            if table and len(table) >= 2:
                print(f"      Row 1: {table[0][:3]}...")  # First 3 columns
                print(f"      Row 2: {table[1][:3]}...")

                # Show what patterns this table matched
                header_text = ""
                for row in table[:3]:
                    if row:
                        row_text = ' '.join([str(cell).lower() if cell else '' for cell in row])
                        header_text += " " + row_text

                patterns = [
                    'department', 'budget allocation', 'exchequer issues',
                    'expenditure', 'expenditure to exchequer', 'absorption'
                ]
                matches = [p for p in patterns if p in header_text]
                print(f"      Matched: {len(matches)}/6 patterns: {matches}")
            print()

    print("\n🔍 ANALYSIS:")

    # Counties with multiple tables (potential duplicates)
    duplicates = [(county, len(tables)) for county, tables in county_counts.items() if len(tables) > 1]
    if duplicates:
        print(f"📊 Counties with multiple tables: {len(duplicates)}")
        for county, count in duplicates:
            print(f"   • {county}: {count} tables")

    # Unknown counties (county extraction failed)
    if "UNKNOWN" in county_counts:
        unknown_count = len(county_counts["UNKNOWN"])
        print(f"❓ Tables with unknown counties: {unknown_count}")

    # Missing counties
    found_counties = set(county_counts.keys()) - {"UNKNOWN"}
    missing = KENYA_COUNTIES - {c.lower().replace('_', ' ') for c in found_counties}
    if missing:
        print(f"❌ Missing counties: {len(missing)}")
        print(f"   {sorted(missing)}")

    print(f"\n📈 SUMMARY:")
    print(f"   • Total tables found: {len(all_tables)}")
    print(f"   • Unique counties: {len([c for c in county_counts.keys() if c != 'UNKNOWN'])}")
    print(f"   • Tables with unknown county: {len(county_counts.get('UNKNOWN', []))}")
    print(f"   • Counties with multiple tables: {len(duplicates)}")

    return all_tables, county_counts

def test_consecutive_page_hypothesis():
    """
    Test: Are duplicate tables on consecutive pages?

    If YES → Tables are splits of single logical table
    If NO → Different table types (summary vs detail)
    """
    print("\n🔍 TESTING: Consecutive Page Hypothesis")
    print("=" * 50)

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"
    extractor = DepartmentExtractor(pdf_file, "2020_21", "03")
    all_tables = extractor.find_department_tables()

    # Group by county
    county_tables = {}
    for page_num, table, county_name in all_tables:
        county_key = county_name or "UNKNOWN"
        if county_key not in county_tables:
            county_tables[county_key] = []
        county_tables[county_key].append((page_num, table))

    # Analyze counties with multiple tables
    consecutive_count = 0
    non_consecutive_count = 0

    print("📊 COUNTIES WITH MULTIPLE TABLES:")
    for county, tables in sorted(county_tables.items()):
        if len(tables) > 1:
            pages = [page_num + 1 for page_num, _ in tables]  # Convert to 1-indexed
            pages.sort()

            # Check if consecutive
            is_consecutive = all(pages[i+1] - pages[i] == 1 for i in range(len(pages)-1))

            status = "✅ CONSECUTIVE" if is_consecutive else "❌ NON-CONSECUTIVE"
            print(f"   • {county}: Pages {pages} → {status}")

            if is_consecutive:
                consecutive_count += 1
            else:
                non_consecutive_count += 1

    print(f"\n📈 RESULTS:")
    print(f"   • Consecutive page pairs: {consecutive_count}")
    print(f"   • Non-consecutive pairs: {non_consecutive_count}")

    if consecutive_count > 0 and non_consecutive_count == 0:
        print(f"\n✅ HYPOTHESIS CONFIRMED: All duplicates are on consecutive pages!")
        print(f"   → Solution: Merge consecutive tables from same county")
        print(f"   → Expected result: {len(all_tables)} - {consecutive_count} = {len(all_tables) - consecutive_count} tables")
    elif consecutive_count == 0:
        print(f"\n❌ HYPOTHESIS REJECTED: No consecutive patterns found")
    else:
        print(f"\n⚠️  MIXED PATTERN: Both consecutive and non-consecutive found")

    return consecutive_count, non_consecutive_count

def test_consecutive_table_merging():
    """
    Test: Merge consecutive tables from same county into single logical table

    Tests the merge logic on known consecutive page pairs:
    - Baringo: Pages 39+40 → Single merged table
    - Validates: header preservation, row concatenation, structure
    """
    print("\n🧪 TEST: Consecutive Table Merging Logic")
    print("=" * 50)

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"
    extractor = DepartmentExtractor(pdf_file, "2020_21", "03")

    # Test case: Wajir (known to have consecutive tables on pages 381+382)
    test_county = "wajir"
    test_pages = [380, 381]  # 0-indexed (pages 381+382 in 1-indexed)

    print(f"🏛️  Testing {test_county.upper()} consecutive tables:")
    print(f"   Pages: {[p+1 for p in test_pages]} (1-indexed)")

    # Extract the two tables manually
    import pdfplumber
    tables_to_merge = []

    with pdfplumber.open(pdf_file) as pdf:
        for page_idx in test_pages:
            page = pdf.pages[page_idx]
            page_tables = page.extract_tables()

            # Find department table on this page
            for table in page_tables:
                if table and extractor.is_department_table_header(table):
                    print(f"   ✅ Found department table on page {page_idx + 1}: {len(table)}×{len(table[0]) if table else 0}")
                    tables_to_merge.append((page_idx + 1, table))
                    break

    if len(tables_to_merge) != 2:
        print(f"   ❌ Expected 2 tables, found {len(tables_to_merge)}")
        return False

    # Test the merge logic
    print(f"\n🔧 Testing merge logic:")

    page1, table1 = tables_to_merge[0]
    page2, table2 = tables_to_merge[1]

    print(f"   Table 1 (page {page1}): {len(table1)} rows")
    print(f"   Table 2 (page {page2}): {len(table2)} rows")

    # Call merge function (we'll implement this)
    merged_table = extractor.merge_consecutive_department_tables(table1, table2)

    print(f"   Merged table: {len(merged_table)} rows")

    # Validation tests
    print(f"\n📋 Validation:")

    # Test 1: Merged table should have more rows than either individual table
    expected_min_rows = max(len(table1), len(table2))
    if len(merged_table) >= expected_min_rows:
        print(f"   ✅ Row count: {len(merged_table)} >= {expected_min_rows}")
    else:
        print(f"   ❌ Row count: {len(merged_table)} < {expected_min_rows}")
        return False

    # Test 2: Should still have 11 columns (department + 10 data columns)
    if merged_table and len(merged_table[0]) == 11:
        print(f"   ✅ Column count: {len(merged_table[0])} = 11")
    else:
        print(f"   ❌ Column count: {len(merged_table[0]) if merged_table else 0} ≠ 11")
        return False

    # Test 3: First few rows should be headers, followed by data
    header_rows = 0
    for row in merged_table[:5]:
        if row and extractor.is_likely_header_row(row):
            header_rows += 1

    if header_rows >= 2:  # Should have at least 2 header rows
        print(f"   ✅ Header structure: {header_rows} header rows found")
    else:
        print(f"   ❌ Header structure: {header_rows} header rows (expected ≥2)")
        return False

    # Test 4: Should have department names in data rows
    data_rows = merged_table[header_rows:]
    dept_count = 0
    for row in data_rows:
        if row and row[0] and str(row[0]).strip() and not str(row[0]).strip().lower() in ['total', 'sub-total']:
            dept_count += 1

    print(f"   ✅ Department count: {dept_count} departments found")

    print(f"\n✅ Test PASSED: Consecutive table merging works correctly")
    print(f"   • Original: {len(table1)} + {len(table2)} = {len(table1) + len(table2)} total rows")
    print(f"   • Merged: {len(merged_table)} rows ({dept_count} departments)")

    return True

def test_continuation_detection():
    """
    Test: Detect when two tables are continuations vs separate tables

    Tests the is_continuation_table() logic:
    - Baringo pages 39+40: Should be continuations ✅
    - Different counties: Should NOT be continuations ❌
    - Same county, different structure: Should NOT be continuations ❌
    """
    print("\n🧪 TEST: Table Continuation Detection")
    print("=" * 50)

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"
    extractor = DepartmentExtractor(pdf_file, "2020_21", "03")

    # Test Case 1: Known continuation (Wajir pages 381+382)
    print("📋 Test Case 1: Known Continuation - Wajir")

    import pdfplumber
    with pdfplumber.open(pdf_file) as pdf:
        # Get Wajir tables (known consecutive split)
        page381 = pdf.pages[380]  # 0-indexed
        page382 = pdf.pages[381]

        wajir_table1 = None
        wajir_table2 = None

        # Find department tables on each page
        for table in page381.extract_tables():
            if table and extractor.is_department_table_header(table):
                wajir_table1 = table
                break

        for table in page382.extract_tables():
            if table and extractor.is_department_table_header(table):
                wajir_table2 = table
                break

    if not wajir_table1 or not wajir_table2:
        print("   ❌ Could not find Wajir tables")
        return False

    print(f"   Table 1 (Page 381): {len(wajir_table1)} rows, {len(wajir_table1[0])} cols")
    print(f"   Table 2 (Page 382): {len(wajir_table2)} rows, {len(wajir_table2[0])} cols")

    # Test the continuation detection
    is_continuation = extractor.is_continuation_table(wajir_table1, wajir_table2, "wajir", "wajir")

    if is_continuation:
        print("   ✅ PASS: Correctly identified as continuation")
    else:
        print("   ❌ FAIL: Should be identified as continuation")
        return False

    # Test Case 2: Same structure but different counties (should NOT be continuation)
    print("\n📋 Test Case 2: Different Counties - Should NOT Continue")

    # This should return False even if structure is similar
    is_continuation = extractor.is_continuation_table(wajir_table1, wajir_table2, "wajir", "mombasa")

    if not is_continuation:
        print("   ✅ PASS: Correctly rejected different counties")
    else:
        print("   ❌ FAIL: Should not merge different counties")
        return False

    # Test Case 3: Check the specific continuation criteria
    print("\n📋 Test Case 3: Detailed Criteria Check")

    # Extract departments from each table for analysis
    dept_names1 = []
    dept_names2 = []

    # Get data rows (skip headers)
    for row in wajir_table1[2:]:  # Skip first 2 rows (headers)
        if row and row[0] and str(row[0]).strip():
            dept_name = str(row[0]).strip()
            if dept_name.lower() not in ['total', 'sub-total', '', 'department']:
                dept_names1.append(dept_name.lower())

    for row in wajir_table2[2:]:  # Skip first 2 rows (headers)
        if row and row[0] and str(row[0]).strip():
            dept_name = str(row[0]).strip()
            if dept_name.lower() not in ['total', 'sub-total', '', 'department']:
                dept_names2.append(dept_name.lower())

    print(f"   Table 1 departments: {dept_names1[:3]}... ({len(dept_names1)} total)")
    print(f"   Table 2 departments: {dept_names2[:3]}... ({len(dept_names2)} total)")

    # Check for overlap
    overlap = set(dept_names1) & set(dept_names2)

    if len(overlap) == 0:
        print("   ✅ No department overlap - good continuation signal")
    else:
        print(f"   ⚠️  Department overlap found: {overlap}")

    # Check for "Total" row in table1 (should NOT have it if it's incomplete)
    has_total_table1 = any('total' in str(row[0]).lower() for row in wajir_table1 if row and row[0])
    has_total_table2 = any('total' in str(row[0]).lower() for row in wajir_table2 if row and row[0])

    print(f"   Table 1 has 'Total': {has_total_table1} (should be False for continuation)")
    print(f"   Table 2 has 'Total': {has_total_table2} (should be True for completion)")

    print(f"\n✅ Test COMPLETED: Continuation detection criteria validated")
    return True

def debug_merge_effectiveness():
    """
    Debug: Show merge effectiveness - before/after table counts
    """
    print("\n🔧 DEBUG: Merge Effectiveness Analysis")
    print("=" * 50)

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"
    extractor = DepartmentExtractor(pdf_file, "2020_21", "03")

    # Get the final merged result
    final_tables = extractor.find_department_tables()

    print(f"📊 Final result: {len(final_tables)} tables")
    print(f"🎯 Target: 47 tables")
    print(f"📉 Still need to reduce: {len(final_tables) - 47} tables")

    # Group by county to see which still have multiple
    county_counts = {}
    for page_num, table, county_name in final_tables:
        county_key = county_name or "UNKNOWN"
        if county_key not in county_counts:
            county_counts[county_key] = []
        county_counts[county_key].append(page_num + 1)  # Convert to 1-indexed

    # Show counties that still have multiple tables
    still_multiple = {county: pages for county, pages in county_counts.items() if len(pages) > 1}

    if still_multiple:
        print(f"\n❌ Counties still with multiple tables: {len(still_multiple)}")
        for county, pages in sorted(still_multiple.items()):
            print(f"   • {county}: Pages {pages}")

    # Show success cases
    single_table_count = len([c for c, pages in county_counts.items() if len(pages) == 1])
    print(f"\n✅ Counties with single table: {single_table_count}")

    # Quick math check
    total_tables_from_multiple = sum(len(pages) for pages in still_multiple.values())
    expected_after_merging = total_tables_from_multiple // 2 + single_table_count

    print(f"\n🧮 Math check:")
    print(f"   • Counties with multiple tables: {len(still_multiple)} (total {total_tables_from_multiple} tables)")
    print(f"   • If we merge all pairs: {total_tables_from_multiple // 2} merged tables")
    print(f"   • Plus single tables: {single_table_count}")
    print(f"   • Expected total: {expected_after_merging}")

    return len(final_tables), still_multiple

def test_numeric_total_detection():
    """
    Test: Detect numeric-only total rows (empty department name but summary numbers)

    Tests the case where Total row has no text in first column but contains summary numbers
    Like Elgeyo Marakwet Page 72 Row 8: ['', '3,502.64', '2,449.10', ...]
    """
    print("\n🧪 TEST: Numeric-Only Total Row Detection")
    print("=" * 50)

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"
    extractor = DepartmentExtractor(pdf_file, "2020_21", "03")

    # Test case: Elgeyo Marakwet Table 2 (Page 72) - known to have numeric-only total
    print("📋 Testing Elgeyo Marakwet Table 2 (Page 72)")

    import pdfplumber
    with pdfplumber.open(pdf_file) as pdf:
        page72 = pdf.pages[71]  # 0-indexed
        elgeyo_table2 = None

        for table in page72.extract_tables():
            if table and extractor.is_department_table_header(table):
                elgeyo_table2 = table
                break

    if not elgeyo_table2:
        print("   ❌ Could not find Elgeyo Marakwet Table 2")
        return False

    print(f"   Table size: {len(elgeyo_table2)} rows")

    # Show the suspected total row
    if len(elgeyo_table2) >= 8:
        row8 = elgeyo_table2[7]  # Row 8 (0-indexed)
        first_col = str(row8[0]).strip() if row8[0] else ""
        has_numbers = any(str(cell).replace(',', '').replace('.', '').isdigit()
                         for cell in row8[1:4] if cell)

        print(f"   Row 8 first col: '{first_col}'")
        print(f"   Row 8 has numbers: {has_numbers}")
        print(f"   Row 8 content: {row8[:4]}")

    # Test current total detection (should be False)
    dept_names = extractor._extract_department_names(elgeyo_table2)
    current_has_total = any('total' in dept.lower() for dept in dept_names)

    print(f"   Current 'Total' detection: {current_has_total}")
    print(f"   Department names found: {dept_names}")

    # Test improved total detection (should be True after we implement it)
    improved_has_total = extractor.has_total_row(elgeyo_table2)  # Method we'll implement

    print(f"   Improved 'Total' detection: {improved_has_total}")

    if improved_has_total:
        print("   ✅ PASS: Numeric-only total row detected")
    else:
        print("   ❌ FAIL: Should detect numeric-only total row")
        return False

    # Test that this fixes the continuation detection
    print("\n📋 Testing continuation detection with improved total detection:")

    # Get both Elgeyo Marakwet tables
    page71 = pdf.pages[70]
    elgeyo_table1 = None

    for table in page71.extract_tables():
        if table and extractor.is_department_table_header(table):
            elgeyo_table1 = table
            break

    if elgeyo_table1 and elgeyo_table2:
        is_continuation = extractor.is_continuation_table(elgeyo_table1, elgeyo_table2, "elgeyo marakwet", "elgeyo marakwet")

        if is_continuation:
            print("   ✅ PASS: Elgeyo Marakwet now detected as continuation")
        else:
            print("   ❌ FAIL: Should be detected as continuation")
            return False

    print(f"\n✅ Test COMPLETED: Numeric-only total detection working")
    return True

if __name__ == "__main__":
    print("🧪 Running Debug Analysis: Table Detection Investigation")

    try:
        # Test 1: Show what the 62 tables are
        print("="*60)
        all_tables, county_counts = debug_show_all_detected_tables()

        # Test 2: Check consecutive page hypothesis
        print("\n" + "="*60)
        consecutive_count, non_consecutive_count = test_consecutive_page_hypothesis()

        # Test 3: Test continuation detection logic
        print("\n" + "="*60)
        test_continuation_detection()

        # Test 4: Test table merging logic
        print("\n" + "="*60)
        test_consecutive_table_merging()

        # Test 5: Test numeric-only total detection
        print("\n" + "="*60)
        test_numeric_total_detection()

        # Test 6: Debug merge effectiveness
        print("\n" + "="*60)
        count, remaining = debug_merge_effectiveness()

        # Test 7: Run original test to show progress
        print("\n" + "="*60)
        print("🧪 Original Test 1: Department Table Detection (47 Counties)")
        dept_tables = test_department_table_detection()

    except Exception as e:
        print(f"❌ Debug Analysis FAILED: {e}")
        import traceback
        traceback.print_exc()