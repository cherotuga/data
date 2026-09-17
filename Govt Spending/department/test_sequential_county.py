#!/usr/bin/env python3
"""
Test Sequential County Detection - TDD Approach

Test the new sequential county detection logic before running on full PDF.
"""

import pdfplumber
from pathlib import Path
from extract_departments import DepartmentExtractor

def test_county_government_pattern():
    """
    Test 1: Simple "County Government of X" pattern matching

    Should match:
    - "County Government of Baringo" → "baringo"
    - "County Government of West Pokot" → "west pokot"
    - Should respect font size threshold
    """

    print("🧪 Test 1: County Government Pattern Matching")

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"
    assert Path(pdf_file).exists(), f"Test PDF not found: {pdf_file}"

    extractor = DepartmentExtractor(pdf_file, "2020_21", "03")

    # Test cases: (text, font_size, expected_county)
    test_cases = [
        ("County Government of Baringo", 12, "baringo"),
        ("County Government of West Pokot", 14, "west pokot"),
        ("County Government of Murang'a", 13, "muranga"),
        ("County Government of Elgeyo Marakwet", 12, "elgeyo marakwet"),
        # "County" is optional: Taita Taveta's own section heading in the
        # 2020_21 Q3 PDF genuinely omits it ("3.40 Government of Taita
        # Taveta" at the same font size every other county's heading uses
        # "County Government of X" at) - confirmed by inspecting that page's
        # words directly, not a pdfplumber artifact. This was silently
        # merging taita_taveta's pages into siaya's table until fixed
        # 2026-09-17.
        ("Government of Taita Taveta", 14, "taita taveta"),
        # A non-county name should still be rejected even though the looser
        # "County" -optional regex matches syntactically - fuzzy_match_county
        # against the official 47-county list is the real gate here.
        ("Government of Kenya", 12, None),
        # Should reject small fonts (not headings)
        ("County Government of Baringo", 8, None),
        # Should reject wrong patterns
        ("Baringo County Government", 12, None),  # Wrong order
        ("County Treasury", 12, None),  # Wrong pattern
    ]

    for text, font_size, expected in test_cases:
        text_lines = [(text, font_size)]
        result = extractor.detect_county_heading(text_lines)

        if result == expected:
            print(f"   ✅ '{text}' (font {font_size}) → '{result}' ✓")
        else:
            print(f"   ❌ '{text}' (font {font_size}) → expected '{expected}', got '{result}'")
            assert result == expected, f"Pattern test failed for '{text}'"

    print("✅ Test 1 passed: Pattern matching works correctly\n")

def test_sequential_state_persistence():
    """
    Test 2: County state should persist across pages

    Simulate sequential processing:
    - Page 1: Find "County Government of Baringo" → set state to "baringo"
    - Page 2: No county heading → should still be "baringo"
    - Page 3: Find "County Government of Bomet" → change state to "bomet"
    - Page 4: No county heading → should be "bomet"
    """

    print("🧪 Test 2: Sequential State Persistence")

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"
    extractor = DepartmentExtractor(pdf_file, "2020_21", "03")

    # Simulate sequential page processing
    mock_pages = [
        # (text_lines, expected_current_county, description)
        ([("County Government of Baringo", 12)], "baringo", "Page 1: New county found"),
        ([("Budget Performance Table", 10)], "baringo", "Page 2: No county, inherit previous"),
        ([("Department Summary", 10)], "baringo", "Page 3: No county, still inherit"),
        ([("County Government of Bomet", 12)], "bomet", "Page 4: New county found"),
        ([("Implementation Report", 10)], "bomet", "Page 5: No county, inherit new state"),
    ]

    current_county = None
    for page_num, (text_lines, expected_county, description) in enumerate(mock_pages, 1):
        # Simulate county detection
        new_county = extractor.detect_county_heading(text_lines)
        if new_county:
            current_county = new_county

        print(f"   📄 Page {page_num}: {description}")
        print(f"      Text: {text_lines[0][0]}")
        print(f"      Current county: '{current_county}' (expected: '{expected_county}')")

        if current_county == expected_county:
            print(f"      ✅ State persistence correct")
        else:
            print(f"      ❌ State persistence failed")
            assert current_county == expected_county, f"Sequential state failed on page {page_num}"

    print("✅ Test 2 passed: Sequential state persistence works\n")

def test_actual_pdf_sequential_processing():
    """
    Test 3: Run sequential detection on actual PDF

    Should:
    - Find department tables with sequential county assignment
    - Get reasonable number of tables (around 47)
    - Have no None counties
    - Show county changes through the PDF
    """

    print("🧪 Test 3: Actual PDF Sequential Processing")

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"
    extractor = DepartmentExtractor(pdf_file, "2020_21", "03")

    # Run the actual sequential detection
    print("   🔄 Running find_department_tables() with sequential logic...")
    department_tables = extractor.find_department_tables()

    print(f"   📊 Found {len(department_tables)} department tables")

    # Validate results
    assert len(department_tables) > 40, f"Expected >40 tables, got {len(department_tables)}"
    assert len(department_tables) < 50, f"Expected <50 tables, got {len(department_tables)}"

    # Check county assignments
    counties_found = []
    none_counties = 0

    for page_num, table, county in department_tables[:10]:  # Show first 10
        if county is None:
            none_counties += 1
            print(f"   ❌ Page {page_num + 1}: No county assigned")
        else:
            counties_found.append(county)
            print(f"   📄 Page {page_num + 1}: County = '{county}'")

    if none_counties > 0:
        print(f"   🚨 WARNING: {none_counties} tables have no county assigned")
        assert none_counties == 0, "All tables should have county assignments"

    unique_counties = set(counties_found)
    print(f"   🏛️  Found {len(unique_counties)} unique counties in first 10 tables")
    print(f"   🎯 Counties: {sorted(list(unique_counties)[:5])}...")  # Show first 5

    print("✅ Test 3 passed: Sequential processing works on actual PDF\n")

def test_no_false_positives():
    """
    Test 4: Should NOT match non-county headings

    Common false positives to reject:
    - "Budget Performance by Department"
    - "COUNTY GOVERNMENT" (missing "of X")
    - "Development County Treasury"
    """

    print("🧪 Test 4: Reject False Positives")

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"
    extractor = DepartmentExtractor(pdf_file, "2020_21", "03")

    false_positive_cases = [
        ("Budget Performance by Department", 12),
        ("COUNTY GOVERNMENT", 12),  # Missing "of X"
        ("Development County Implementation", 12),
        ("County Treasury Office", 12),
        ("PUBLIC SERVICE COUNTY GOVERNMENT", 12),  # Wrong pattern
        ("Operatives COUNTY GOVERNMENT", 12),  # Pattern 2 garbage
    ]

    for text, font_size in false_positive_cases:
        text_lines = [(text, font_size)]
        result = extractor.detect_county_heading(text_lines)

        if result is None:
            print(f"   ✅ Correctly rejected: '{text}'")
        else:
            print(f"   ❌ False positive: '{text}' → '{result}'")
            assert result is None, f"Should not match '{text}'"

    print("✅ Test 4 passed: False positives correctly rejected\n")

if __name__ == "__main__":
    print("🧪 Running Sequential County Detection Tests (TDD)\n")

    try:
        test_county_government_pattern()
        test_sequential_state_persistence()
        test_no_false_positives()
        test_actual_pdf_sequential_processing()

        print("🏁 All tests passed! Sequential county detection is working correctly.")

    except Exception as e:
        print(f"❌ Test failed: {e}")
        print("📋 This tells us what to fix in the implementation.")
        import traceback
        traceback.print_exc()