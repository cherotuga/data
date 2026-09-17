#!/usr/bin/env python3
"""
Test County Identification - TDD Approach

Start simple: Test county extraction from specific pages
Eventually add: sequential processing, validation, complete coverage
"""

import pdfplumber
from pathlib import Path
from extract_departments import DepartmentExtractor

def test_county_extraction_from_specific_pages():
    """
    Test 1: Extract county names from specific known pages

    Simple, focused test that should:
    - Extract 'baringo' from page 38
    - Extract correct county from page 47
    - Reject invalid extractions like 'the', 'dev'
    """

    print("🧪 Test 1: County Extraction from Specific Pages")

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"
    assert Path(pdf_file).exists(), f"Test PDF not found: {pdf_file}"

    extractor = DepartmentExtractor(pdf_file, "2020_21", "03")

    # Test cases: (page_number, expected_county)
    test_cases = [
        (38, 'baringo'),     # We know this from our CSV analysis
        (47, 'bomet'),       # Confirmed by improved extraction
        (249, 'muranga'),    # FAILING: Currently detects as 'baringo'
        (388, 'west pokot'), # FAILING: Currently detects as 'bomet'
    ]

    with pdfplumber.open(pdf_file) as pdf:
        for page_num, expected_county in test_cases:
            print(f"\n📄 Testing page {page_num}:")

            # Get page text
            page = pdf.pages[page_num - 1]  # Convert to 0-indexed
            page_text = page.extract_text()

            # Extract county using current method
            actual_county = extractor.extract_county_name(page_text or "")

            print(f"   Page text preview: {(page_text or '')[:100]}...")
            print(f"   Expected: {expected_county}")
            print(f"   Actual: {actual_county}")

            if expected_county:
                if actual_county == expected_county:
                    print(f"   ✅ PASS: Correctly identified '{actual_county}'")
                else:
                    print(f"   ❌ FAIL: Expected '{expected_county}', got '{actual_county}'")
            else:
                # For page 47, just document what we get for now
                print(f"   📋 INFO: Page {page_num} extracted '{actual_county}' (to be validated)")

    print(f"\n✅ Test 1 completed")

def test_muranga_extraction_bug():
    """
    Test 2: Isolate the Murang'a extraction bug

    Page 249 contains "Murang'a County" but returns "baringo"
    Let's test:
    1. Does "baringo" appear in the page text?
    2. Do regex patterns extract "muranga" correctly?
    3. Is fuzzy matching the issue?
    """
    print("\n🔧 Test 2: Murang'a Extraction Bug Analysis")

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"

    with pdfplumber.open(pdf_file) as pdf:
        page = pdf.pages[248]  # Page 249, 0-indexed
        text = page.extract_text() or ""

        print(f"📄 Page 249 text length: {len(text)} characters")

        # TEST 1: Does "baringo" appear anywhere in the text?
        print(f"\n🔍 TEST 1: Does 'baringo' appear in page 249 text?")
        baringo_in_text = "baringo" in text.lower()
        print(f"   'baringo' found in text: {baringo_in_text}")

        if baringo_in_text:
            # Find where it appears
            lines_with_baringo = [line.strip() for line in text.split('\n')
                                 if 'baringo' in line.lower()]
            print(f"   Lines containing 'baringo':")
            for line in lines_with_baringo[:3]:
                print(f"     '{line}'")

        # TEST 2: Do regex patterns correctly extract "muranga"?
        print(f"\n🔍 TEST 2: Regex pattern extraction test")
        import re

        county_patterns = [
            (r'([A-Za-z\s]+)\s+County.*?Budget', "X County Budget"),
            (r'([A-Za-z\s]+)\s+County.*?Performance', "X County Performance"),  # More specific
            (r'Table.*?([A-Za-z\']+)\s+County', "Table X County"),              # Handle apostrophe
        ]

        regex_results = []
        for pattern, desc in county_patterns:
            matches = re.findall(pattern, text, re.IGNORECASE)
            if matches:
                clean_match = matches[0].strip()
                regex_results.append(clean_match)
                print(f"   ✅ {desc}: '{clean_match}'")
            else:
                print(f"   ❌ {desc}: No match")

        # TEST 3: Fuzzy matching test
        print(f"\n🔍 TEST 3: Fuzzy matching test")

        # Import the extraction logic
        from extract_departments import normalize_county_name, fuzzy_match_county, NORMALIZED_COUNTY_MAP

        # Test each regex result through fuzzy matching
        for raw_county in regex_results:
            normalized = normalize_county_name(raw_county)
            fuzzy_result = fuzzy_match_county(raw_county, NORMALIZED_COUNTY_MAP)
            print(f"   Raw: '{raw_county}' → Normalized: '{normalized}' → Fuzzy: '{fuzzy_result}'")

        # TEST 4: Direct fuzzy test
        print(f"\n🔍 TEST 4: Direct fuzzy matching test")
        test_inputs = ["Murang'a", "muranga", "murang'a"]
        for test_input in test_inputs:
            fuzzy_result = fuzzy_match_county(test_input, NORMALIZED_COUNTY_MAP)
            print(f"   Input: '{test_input}' → Fuzzy result: '{fuzzy_result}'")

def test_county_regex_patterns():
    """
    Test 3: Debug county regex patterns - why aren't they matching?

    Tests which patterns work/fail and explains fallback noise
    """
    print("\n🔍 Test 3: County Regex Pattern Analysis")

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"

    # Our regex patterns to test
    county_patterns = [
        (r'County\s+Government\s+of\s+([^:\n\r]+)', "County Government of X"),
        (r'([A-Za-z\s]+)\s+County\s+Government', "X County Government"),
        (r'([A-Za-z\s]+)\s+County.*?Budget', "X County Budget"),
        (r'([A-Z][A-Za-z\s]+)\s+COUNTY', "X COUNTY (caps)"),
    ]

    with pdfplumber.open(pdf_file) as pdf:
        # Test on page 38 (should find 'baringo')
        page = pdf.pages[37]  # 0-indexed
        text = page.extract_text() or ""

        print(f"📄 Page 38 text preview: {text[:150]}...")

        any_match = False
        for pattern, desc in county_patterns:
            import re
            matches = list(re.finditer(pattern, text, re.IGNORECASE))
            if matches:
                print(f"   ✅ {desc}: {len(matches)} matches")
                for match in matches[:2]:
                    captured = match.group(1) if match.groups() else match.group(0)
                    print(f"      → '{captured.strip()}'")
                any_match = True
            else:
                print(f"   ❌ {desc}: No matches")

        if not any_match:
            print(f"   🚨 No regex patterns matched - fallback search will trigger")

        print(f"\n📋 Lines containing 'county':")
        county_lines = [line.strip() for line in text.split('\n') if 'county' in line.lower()]
        for line in county_lines[:3]:
            print(f"   '{line}'")

        print(f"\n✅ Test 2 completed")

def test_actual_extraction_with_debug():
    """
    Test: ACTUAL extraction on ACTUAL PDF pages with DEBUG enabled

    This traces exactly where the extraction results come from:
    - Page 38: Should extract "baringo" (this works)
    - Page 249: Should extract "muranga" but returns "baringo" (debug this)

    Uses the real extraction code with debug toggles enabled.
    """
    print("\n🔧 Test: Actual PDF Extraction with Debug Tracing")

    # Import and temporarily enable debug mode
    import extract_departments

    # Save original debug setting
    original_debug = extract_departments.DEBUG_COUNTY

    try:
        # Enable debug mode to see detailed extraction trace
        extract_departments.DEBUG_COUNTY = True
        print("🔍 Debug mode ENABLED - will show detailed extraction trace")

        from extract_departments import DepartmentExtractor
        import pdfplumber

        pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"
        extractor = DepartmentExtractor(pdf_file, "2020_21", "03")

        test_cases = [
            (38, "baringo", "✅ Known working case"),
            (249, "muranga", "❌ Problem case - should be muranga, returns baringo")
        ]

        with pdfplumber.open(pdf_file) as pdf:
            for page_num, expected, description in test_cases:
                print(f"\n" + "="*60)
                print(f"📄 TESTING PAGE {page_num}: {description}")
                print("="*60)

                page = pdf.pages[page_num - 1]  # Convert to 0-indexed
                page_text = page.extract_text() or ""

                print(f"📝 Page text preview (first 100 chars):")
                print(f"   '{page_text[:100]}...'")

                print(f"\n🔍 CALLING extractor.extract_county_name() with DEBUG enabled:")
                print(f"   Expected: '{expected}'")

                # This should show detailed debug trace
                actual = extractor.extract_county_name(page_text)

                print(f"   Actual: '{actual}'")

                if actual == expected:
                    print(f"   ✅ PASS: Correctly extracted '{actual}'")
                else:
                    print(f"   ❌ FAIL: Expected '{expected}', got '{actual}'")
                    if page_num == 249:
                        print(f"   🚨 This is the bug - debug trace above shows where 'baringo' comes from")

    finally:
        # Restore original debug setting
        extract_departments.DEBUG_COUNTY = original_debug
        print(f"\n🔍 Debug mode restored to: {original_debug}")

def test_compare_working_vs_broken():
    """
    Test: Compare text patterns between working page (38) vs broken page (249)

    Show exactly what text patterns differ between the two pages
    """
    print("\n🔍 Test: Compare Working vs Broken Page Patterns")

    import pdfplumber

    pdf_file = "./2020_21/03/county/2020_21_03_county.pdf"

    with pdfplumber.open(pdf_file) as pdf:
        # Page 38 - works correctly
        page38 = pdf.pages[37]
        text38 = page38.extract_text() or ""

        # Page 249 - broken
        page249 = pdf.pages[248]
        text249 = page249.extract_text() or ""

        print(f"📄 PAGE 38 (works - returns 'baringo'):")
        print(f"   Length: {len(text38)} chars")
        print(f"   Preview: '{text38[:150]}...'")

        print(f"\n📄 PAGE 249 (broken - should return 'muranga', returns 'baringo'):")
        print(f"   Length: {len(text249)} chars")
        print(f"   Preview: '{text249[:150]}...'")

        # Look for 'baringo' mentions
        print(f"\n🔍 Checking for 'baringo' mentions:")
        baringo_in_38 = 'baringo' in text38.lower()
        baringo_in_249 = 'baringo' in text249.lower()

        print(f"   Page 38 contains 'baringo': {baringo_in_38}")
        print(f"   Page 249 contains 'baringo': {baringo_in_249}")

        if baringo_in_249:
            baringo_lines = [line.strip() for line in text249.split('\n')
                           if 'baringo' in line.lower()]
            print(f"   Lines in page 249 with 'baringo':")
            for line in baringo_lines[:3]:
                print(f"     '{line}'")

        print(f"\n🎯 This comparison should help identify why page 249 returns 'baringo'")

def test_county_validation():
    """
    Test: Validate extracted counties against official list

    TODO: Test that we reject invalid counties and accept valid ones
    """
    print("\n🔄 Test 2: County Validation (TODO)")

    # Kenya's 47 counties
    VALID_COUNTIES = {
        "baringo", "bomet", "bungoma", "busia", "elgeyo marakwet", "embu", "garissa", "homa bay",
        "isiolo", "kajiado", "kakamega", "kericho", "kiambu", "kilifi", "kirinyaga", "kisii",
        "kisumu", "kitui", "kwale", "laikipia", "lamu", "machakos", "makueni", "mandera",
        "marsabit", "meru", "migori", "mombasa", "muranga", "nairobi city", "nakuru", "nandi",
        "narok", "nyamira", "nyandarua", "nyeri", "samburu", "siaya", "taita taveta", "tana river",
        "tharaka nithi", "trans nzoia", "turkana", "uasin gishu", "vihiga", "wajir", "west pokot"
    }

    # Test cases for validation
    test_cases = [
        ('baringo', True),
        ('nairobi city', True),
        ('the', False),
        ('dev', False),
        ('bay', False),
        ('roads', False),
        ('', False),
        (None, False)
    ]

    print("📋 Validation test cases:")
    for county, should_be_valid in test_cases:
        is_valid = county in VALID_COUNTIES if county else False
        status = "✅" if is_valid == should_be_valid else "❌"
        print(f"   {status} '{county}' → {'valid' if should_be_valid else 'invalid'}")

def test_sequential_county_context():
    """
    Test 3: Sequential processing with county context

    TODO: Test that we can maintain county context as we process through PDF
    """
    print("\n🔄 Test 3: Sequential County Context (TODO)")
    print("   Will test maintaining county context through sequential PDF processing")

def test_complete_county_coverage():
    """
    Test 4: Complete county coverage (all 47 counties)

    TODO: Test that we extract all 47 counties from complete PDF
    """
    print("\n🔄 Test 4: Complete County Coverage (TODO)")
    print("   Will test extraction of all 47 counties for regression analysis")

if __name__ == "__main__":
    print("🧪 Running County Identification Tests (TDD Approach)\n")

    try:
        # Start with simple test
        test_county_extraction_from_specific_pages()

        # Debug the specific bug
        test_muranga_extraction_bug()

        # Test actual extraction with debug tracing
        test_actual_extraction_with_debug()

        # Compare working vs broken pages
        test_compare_working_vs_broken()

        # Show what's coming next
        test_county_validation()
        test_sequential_county_context()
        test_complete_county_coverage()

        print("\n🏁 County identification tests complete!")
        print("\n📋 Next: Fix county extraction to make Test 1 pass")

    except Exception as e:
        print(f"❌ Test failed: {e}")
        print("\n📋 This is expected - now we implement the fix!")
        import traceback
        traceback.print_exc()