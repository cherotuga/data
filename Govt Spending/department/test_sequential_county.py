#!/usr/bin/env python3
"""
Test Sequential County Detection - TDD Approach

Test the new sequential county detection logic before running on full PDF.
"""

import pytest
from extract_departments import DepartmentExtractor

def test_county_government_pattern(placeholder_pdf_path):
    """
    Test 1: Simple "County Government of X" pattern matching

    Should match:
    - "County Government of Baringo" → "baringo"
    - "County Government of West Pokot" → "west pokot"
    - Should respect font size threshold
    """

    print("🧪 Test 1: County Government Pattern Matching")

    extractor = DepartmentExtractor(placeholder_pdf_path, "2020_21", "03")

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

def test_caption_based_county_pattern(placeholder_pdf_path):
    """
    Test 1b: Fallback caption-based county detection (Phase 4c).

    Pre-~2020 reports (e.g. 2016_17) don't use a "County Government of X"
    section heading at all - the only per-page county signal is a numbered
    table caption like "Table 3.3: Baringo County, Budget Performance by
    Department for the First Quarter of FY 2016/17". These lines, and the
    quirky variants below, are pulled directly from the real 2016_17 Q1
    PDF (confirmed via direct page inspection, not invented) - each one
    genuinely fails to match the primary "County Government of X" pattern.
    """

    print("🧪 Test 1b: Caption-Based County Pattern Matching")

    extractor = DepartmentExtractor(placeholder_pdf_path, "2016_17", "01")

    test_cases = [
        # Standard caption shape.
        ("Table 3.3: Baringo County, Budget Performance by Department for the First Quarter of FY 2016/17", 11, "baringo"),
        # Missing colon after the table number.
        ("Table 3.54 Kwale County, Budget Performance by Department in the First Quarter of FY 2016/17", 11, "kwale"),
        # No space after the colon.
        ("Table 3.102:Nyandarua County, First Quarter of FY 2016/17 Budget Performance by Department", 11, "nyandarua"),
        # "County of Budget Performance..." instead of "County, Budget Performance...".
        ("Table 3.19: Garissa County of Budget Performance by Department in the First Quarter of FY 2016/17", 11, "garissa"),
        # Garbled caption where the word "Department" itself doesn't appear on this line.
        ("Table 3.75: Meru County, First Quarter of FY 2016/17 Budget and Budget Performance Analysis by ", 11, "meru"),
        ("Table 3.114: Taita Taveta County, First Quarter of FY 2016/17 Budget Performance by  2016/17", 11, "taita taveta"),
        # Table-of-contents entry: same caption text, but must NOT be
        # mistaken for the real per-page heading - it's a dot-leader page
        # reference that could appear many pages before the real content.
        ("Table 3.3: Baringo County, Budget Performance by Department for the First Quarter of FY 2016/17 ......................................................................23", 11, None),
        # A Table 3.X caption for an unrelated table type (no "budget"/"performance").
        ("Table 3.1: Baringo County Analysis of Revenue Collected by Stream in the First Quarter of FY", 11, None),
    ]

    for text, font_size, expected in test_cases:
        text_lines = [(text, font_size)]
        result = extractor.detect_county_heading(text_lines)

        if result == expected:
            print(f"   ✅ '{text}' → '{result}' ✓")
        else:
            print(f"   ❌ '{text}' → expected '{expected}', got '{result}'")
            assert result == expected, f"Caption pattern test failed for '{text}'"

    print("✅ Test 1b passed: Caption-based fallback works correctly\n")

def test_caption_based_county_pattern_2015_16(placeholder_pdf_path):
    """
    Test 1c: Caption-based fallback, 2015_16-era variants (Phase 4d).

    2015_16 Q1 confirmed two further source-document quirks beyond the
    2016_17-era ones covered by test_caption_based_county_pattern, root-
    caused by direct inspection of extract_text_with_font_sizes() output
    for each affected county's page (not invented):

    1. The caption line-wraps mid-phrase, splitting "budget" (line N) from
       "performance"/"department" (line N+1) - handled by checking a 2-line
       sliding window rather than each line in isolation.
    2. Typos in "performance" - "Perfomance" (Kilifi, Trans Nzoia),
       "Peformance" (Mombasa) - and Nandi's caption, which never says
       "performance" at all ("Annual Budget and Expenditure by Department")
       - handled by relaxing the content check to require "budget" AND
       ("performance" OR "department") instead of requiring both literal
       words.

    Kajiado combines both: a "perfomance" typo AND a line-wrap, needing
    both the window and the OR-relaxation together.
    """

    print("🧪 Test 1c: Caption-Based County Pattern Matching (2015_16 era)")

    extractor = DepartmentExtractor(placeholder_pdf_path, "2015_16", "01")

    test_cases = [
        # Line-wrap only: "budget" ends one line, "Performance by
        # Department" starts the next.
        (
            [
                ("Table 3.6:  Embu County, Annual Budget and First Quarter of FY 2015/16 Budget   ", 12),
                ("  Performance  by Department ", 12),
            ],
            "embu",
        ),
        (
            [
                ("Table 3.23:  Machakos County, FY 2015/16 Annual Budget and First Quarter of  FY 2015/16  ", 12),
                ("  budget performance by Department", 12),
            ],
            "machakos",
        ),
        (
            [
                ("Table 3.38:  Samburu County, FY 2015/16 Annual Budget and First Quarter of     ", 12),
                ("  FY 2015/16 budget performance by Department", 12),
            ],
            "samburu",
        ),
        (
            [
                ("Table 3.12:  Kericho County, Annual Budget and First Quarter of FY 2015/16 Budget   ", 12),
                ("  Performance  by Department", 12),
            ],
            "kericho",
        ),
        # Typo in "performance", no line-wrap - "Department" on the same
        # line is enough once the OR-relaxation is in place.
        (
            [("Table 3.14:  Kilifi County, Annual Budget and Budget Perfomance by Department for the First  ", 12)],
            "kilifi",
        ),
        (
            [("Table 3.29:  Mombasa County, Annual Budget and Budget Peformance by Department for First   ", 12)],
            "mombasa",
        ),
        (
            [("Table 3.43:  Trans Nzoia County, Annual Budget and Budget Perfomance by Department    ", 12)],
            "trans nzoia",
        ),
        # Different wording entirely - never says "performance".
        (
            [("Table 3.33:  Nandi County, Annual Budget and Expenditure by Department for the First   ", 12)],
            "nandi",
        ),
        # Typo AND line-wrap together.
        (
            [
                ("Table 3.10:  Kajiado County, FY 2015/16 Annual Budget and Budget perfomance by   ", 12),
                ("  Department for First Quarter of FY 2015/16", 12),
            ],
            "kajiado",
        ),
    ]

    for text_lines, expected in test_cases:
        result = extractor.detect_county_heading(text_lines)
        label = text_lines[0][0]

        if result == expected:
            print(f"   ✅ '{label}' → '{result}' ✓")
        else:
            print(f"   ❌ '{label}' → expected '{expected}', got '{result}'")
            assert result == expected, f"2015_16 caption pattern test failed for '{label}'"

    print("✅ Test 1c passed: 2015_16-era caption variants work correctly\n")

def test_caption_based_county_pattern_gluing_variants(placeholder_pdf_path):
    """
    Test 1d: Caption-based fallback, gluing variants (Phase 4g fix cycle 2,
    catalog bug #2).

    Each case below is a real caption pulled directly from the corpus
    (confirmed via direct page inspection, not invented) that used to make
    `_detect_county_from_caption()`'s regex fail to match at all - not just
    miss a field, but fall through entirely, letting the real table get
    silently fill-forward-misattributed onto whichever county the fallback
    last set `current_county` to.
    """

    print("🧪 Test 1d: Caption-Based County Pattern Matching (gluing variants)")

    extractor = DepartmentExtractor(placeholder_pdf_path, "2016_17", "04")

    test_cases = [
        # Dot-glued "Table.N:" - first seen 2015_16/03 (4 counties), then
        # 2015_16/04, then 2016_17/04 at much larger scale (14 counties).
        ("Table.3.9: Bungoma County, FY 2015/16 Budget Performance by Department", "bungoma"),
        ("Table.3.69: Makueni County, FY 2015/16 Budget Performance by Department", "makueni"),
        # Fully-glued "TableN:" - no separator at all between "Table" and
        # the section number. First seen 2016_17/04 (Homa Bay, Migori),
        # recurred in 2017_18/04 (Kitui) and 2018_19/04 (Samburu).
        ("Table3.24: Homa Bay County, Budget Performance by Department in FY 2016/17", "homa bay"),
        ("Table3.109: Samburu County, Budget Performance by Department in the FY 2018/2019", "samburu"),
        # Space before the colon - first seen 2018_19/01, recurred 4x in
        # 2019_20/02.
        ("Table 3.16 : Kericho County, Budget Performance by Department", "kericho"),
        # County name glued directly onto "County" with no space -
        # 2015_16/04's Laikipia.
        ("Table 3.60: LaikipiaCounty, FY 2015/16 Budget Performance by Department", "laikipia"),
        # "County" glued onto the following word with no space - 2016_17/02's
        # Tharaka Nithi (mirror image of the LaikipiaCounty case: missing
        # space *after* "County" instead of before it).
        ("Table 3.123: Tharaka Nithi CountyBudget Performance by Department for the First Half FY 2016/17", "tharaka nithi"),
        # Accented character in the county name - 2016_17/02's Murang'a,
        # rendered with an acute accent in the source PDF. The old
        # ASCII-only character class couldn't span the "á" at all, so the
        # match failed outright; fuzzy_match_county's normalization already
        # tolerates the accent being stripped, so capturing "Murangá" (not
        # a pre-cleaned "Muranga") is enough.
        ("Table 3.87: Murangá County, First Half FY 2016/17 Budget Performance by Department", "muranga"),
    ]

    for text, expected in test_cases:
        text_lines = [(text, 11)]
        result = extractor.detect_county_heading(text_lines)

        if result == expected:
            print(f"   ✅ '{text}' → '{result}' ✓")
        else:
            print(f"   ❌ '{text}' → expected '{expected}', got '{result}'")
            assert result == expected, f"Gluing-variant caption test failed for '{text}'"

    print("✅ Test 1d passed: Caption gluing variants work correctly\n")


def test_caption_based_county_pattern_2014_15(placeholder_pdf_path):
    """
    Test 1e: Caption-based fallback, 2014_15-era plain table numbering
    (Phase 4g fix cycle 9, catalog bug #9).

    Every other era's caption fallback assumes a dotted chapter.section
    number ("Table 3.9: ..."), hardcoded as `3\\.\\d+`. The 2014_15 era
    (all 3 quarters surveyed: /02, /03, /04) never uses that scheme at
    all - captions are numbered with a single plain integer instead
    ("Table 4: Baringo County ..."), so the old regex never matched a
    single instance of this era's real captions, collapsing every county
    onto page 1's first (mis-)detection. Cases below are pulled directly
    from the real corpus PDFs via extract_text_with_font_sizes() (not
    invented): 2014_15/02's Baringo caption line-wraps "by" from
    "Departments" across two lines, 2014_15/03's Nairobi caption omits the
    colon entirely ("Table 33 Nairobi County"), and 2014_15/04's Kwale
    caption additionally renders "Table" itself with a stray mid-word
    space ("Tabl e 23:") - confirmed via a full-PDF scan to be this
    specific PDF's own widespread quirk, absent from /02 and /03.
    """

    print("🧪 Test 1e: Caption-Based County Pattern Matching (2014_15 era)")

    extractor = DepartmentExtractor(placeholder_pdf_path, "2014_15", "02")

    test_cases = [
        # 2014_15/02, page 40 (0-indexed 39): plain "Table 4:", line-wrapped
        # "by" / "Departments" across two lines.
        (
            [
                (' Table 4: Baringo County FY 2014/15 Budget and Expenditure by   ', 12.0),
                ('  Departments for First Half of FY 2014/2015', 12.0),
            ],
            "baringo",
        ),
        # 2014_15/02, page 176 (0-indexed 175): plain "Table 29:", both
        # keywords already on the first line, no window needed.
        (
            [
                ('Table 29: Migori County FY 2014/15 Budget and Expenditure by Department  ', 12.0),
                ('  for the First Half of FY 2014/15', 12.0),
            ],
            "migori",
        ),
        # 2014_15/03, page 218 (0-indexed 217): no colon at all after the
        # table number ("Table 33  Nairobi County"), plus the usual
        # "by" / "Department" line-wrap.
        (
            [
                ('Table 33  Nairobi County FY 2014/15 Budget and Expenditure by    ', 12.0),
                ('  Department for the Third Quarter of FY 2014/15', 12.0),
            ],
            "nairobi city",
        ),
        # 2014_15/04, page 146 (0-indexed 145): confirmed via a full-PDF
        # scan to appear on essentially every real per-page caption in this
        # specific PDF (absent from /02 and /03) - "Table" itself renders
        # with a stray mid-word space, "Tabl e".
        (
            [
                ('Tabl e 23:  Kwale County FY 2014/15 Budget and Expenditure by Department  ', 12.0),
                (' for the Fourth Quarter of FY 2014/15', 12.0),
            ],
            "kwale",
        ),
        # Table-of-contents entry with a dot-leader page number must still
        # be rejected, exactly like the dotted-number eras.
        (
            [('Table 4: Baringo County FY 2014/15 Budget and Expenditure by Departments for First Half of FY 2014/15 ........24', 12.0)],
            None,
        ),
    ]

    for text_lines, expected in test_cases:
        result = extractor.detect_county_heading(text_lines)
        label = text_lines[0][0]

        if result == expected:
            print(f"   ✅ '{label}' → '{result}' ✓")
        else:
            print(f"   ❌ '{label}' → expected '{expected}', got '{result}'")
            assert result == expected, f"2014_15 caption pattern test failed for '{label}'"

    print("✅ Test 1e passed: 2014_15-era plain table numbering works correctly\n")


def test_caption_based_county_pattern_u2011_separator(placeholder_pdf_path):
    """
    Test 1f: Caption-based fallback, U+2011 non-breaking-hyphen separator
    (Phase 4g fix cycle 10, catalog bug #14).

    2019_20/03 has no "Government of X" primary heading anywhere in the
    document (confirmed via a full-text scan), so every county depends
    entirely on this caption fallback - which used to require a literal
    ASCII "." between the chapter and section numbers. This era's real
    captions render that separator as U+2011 instead throughout the whole
    document (382 confirmed instances across its section/table/figure
    captions, not just the department tables this extractor targets), so
    the old regex never matched a single one, collapsing every county onto
    page 1's first (mis-)detection - 0/47 counties correctly attributed.
    Case below is pulled directly from the real corpus PDF via
    extract_text_with_font_sizes() (not invented): 2019_20/03's Baringo
    caption on page 31.
    """

    print("🧪 Test 1f: Caption-Based County Pattern Matching (U+2011 separator)")

    extractor = DepartmentExtractor(placeholder_pdf_path, "2019_20", "03")

    test_cases = [
        # 2019_20/03, page 31 (0-indexed 30): U+2011 non-breaking hyphen in
        # place of the usual ASCII period between chapter and table number.
        (
            [
                ('Table 3-4 shows a summary of the approved budget allocation and performance by department in the first nine ', 11.0),
                ('Table 3‑4:  Baringo County, Budget Performance by Department for the First Nine ', 12.0),
            ],
            "baringo",
        ),
        # Table-of-contents entry with a dot-leader page number must still
        # be rejected, exactly like the ASCII-period eras.
        (
            [('Table 3‑4:  Baringo County, Budget Performance by Department for the First Nine ........31', 12.0)],
            None,
        ),
    ]

    for text_lines, expected in test_cases:
        result = extractor.detect_county_heading(text_lines)
        label = text_lines[0][0]

        if result == expected:
            print(f"   ✅ '{label}' → '{result}' ✓")
        else:
            print(f"   ❌ '{label}' → expected '{expected}', got '{result}'")
            assert result == expected, f"U+2011-separator caption test failed for '{label}'"

    print("✅ Test 1f passed: U+2011 separator caption pattern works correctly\n")


def test_bare_section_heading_pattern(placeholder_pdf_path):
    """
    Test 1g: Bare numbered-section county heading, no "Government of"
    phrase and no usable caption (Phase 4g fix cycle 11, catalog bug #10).

    2017_18/03 uses neither the primary "County Government of X" heading
    nor a caption-shaped table title on its per-county section pages - the
    only signal is a bare numbered section heading like "3.9 Isiolo
    County". Cases below are pulled directly from the real corpus PDF via
    extract_text_with_font_sizes() (not invented): 2017_18/03 page 85
    (Isiolo, ordinary spacing) and page 115 (Kilifi, the one instance in
    this PDF rendered with tab characters and an extra trailing period:
    "3.14.\tKilifi\tCounty"). The two false-positive rejections are also
    pulled from the real corpus: a page-title line that contains "County"
    mid-sentence (page ~2, table of contents) and a body-prose sentence
    with a decimal figure that could be mistaken for a section number
    (page 28).
    """

    print("🧪 Test 1g: Bare Numbered-Section County Heading Pattern")

    extractor = DepartmentExtractor(placeholder_pdf_path, "2017_18", "03")

    test_cases = [
        # 2017_18/03, page 85: ordinary bare section heading, no caption,
        # no "Government of" phrase.
        ([("3.9 Isiolo County", 14.0)], "isiolo"),
        # 2017_18/03, page 91: same style, two-digit section number.
        ([("3.10 Kajiado County", 14.0)], "kajiado"),
        # 2017_18/03, page 115: tab-separated with an extra trailing
        # period after the section number.
        (
            [("3.14.\tKilifi\tCounty", 14.0)],
            "kilifi",
        ),
        # False positive: a section title containing "County" mid-sentence,
        # not a per-county heading - must be rejected by fuzzy_match_county.
        (
            [
                (
                    "4.5 Establishment and Operationalization of County Budget and Economic Forums",
                    14.0,
                )
            ],
            None,
        ),
        # False positive: body prose with a decimal figure shaped like a
        # section number ("44.4 per cent...") - the major-digit restriction
        # (chapter number must be 1-9, i.e. \d not \d+) keeps this rejected
        # without needing the fuzzy-match gate.
        (
            [
                (
                    "44.4 per cent of the total annual County Governments Budgets were spent",
                    12.0,
                )
            ],
            None,
        ),
    ]

    for text_lines, expected in test_cases:
        result = extractor.detect_county_heading(text_lines)
        label = text_lines[0][0]

        if result == expected:
            print(f"   ✅ '{label}' → '{result}' ✓")
        else:
            print(f"   ❌ '{label}' → expected '{expected}', got '{result}'")
            assert result == expected, f"Bare section heading test failed for '{label}'"

    print("✅ Test 1g passed: bare numbered-section heading pattern works correctly\n")


def test_caption_position_anchor(placeholder_pdf_path):
    """
    Test 1h: `_detect_county_from_caption()`'s returned position anchors on
    the line that actually contains "County", not unconditionally on the
    window's first line (Phase 4g fix cycle 12, catalog bug #22's
    regression).

    Quoted directly from 2014_15/02 page 107 (not invented): this era's
    pages emit a running page-number footer FIRST in content-stream order,
    at a page-BOTTOM y-position, despite the real per-page caption
    (top~39.5) being what a reader sees at the page top. `_detect_county_from_caption()`'s
    2-line sliding window combines the footer ('91', top=681.9) with the
    real caption line to find its match, but before this fix, returned the
    footer's own top as "the caption's position" - corrupting bug #22's
    table/heading position check downstream in find_department_tables()
    and causing 2 real regressions (2014_15/02: 32->30 counties;
    2014_15/04: 44->35 counties) the first time bug #22's position-aware
    attribution shipped.
    """

    print("🧪 Test 1h: Caption Position Anchor (footer-before-caption ordering)")

    extractor = DepartmentExtractor(placeholder_pdf_path, "2014_15", "02")

    # (text_lines with position, expected_county, expected_top)
    test_cases = [
        # Real 2014_15/02 page 107 fixture: footer emitted first (wrong,
        # page-bottom position), real caption second (right, page-top
        # position). Must anchor on the caption line's own top, not the
        # footer's.
        (
            [
                ("91", 10.0, 681.8861999999999),
                ("Table 16: Kilifi County FY 2014/15 Budget and Expenditure by Department  ", 12.0, 39.49559999999997),
            ],
            "kilifi",
            39.49559999999997,
        ),
        # Ordinary ordering (no stray leading line) must still anchor on
        # the caption's own top, unaffected by the new logic.
        (
            [
                ("Table 20: Migori County FY 2014/15 Budget and Expenditure by Department  ", 12.0, 39.49559999999997),
            ],
            "migori",
            39.49559999999997,
        ),
    ]

    for text_lines, expected_county, expected_top in test_cases:
        county, top = extractor.detect_county_heading(text_lines, return_position=True)
        label = text_lines[0][0]

        if county == expected_county and top == expected_top:
            print(f"   ✅ '{label}' → county='{county}', top={top} ✓")
        else:
            print(f"   ❌ '{label}' → expected county='{expected_county}', top={expected_top}, "
                  f"got county='{county}', top={top}")
            assert county == expected_county, f"Caption position anchor county mismatch for '{label}'"
            assert top == expected_top, f"Caption position anchor top mismatch for '{label}'"

    print("✅ Test 1h passed: caption position correctly anchors on the county-bearing line\n")


def test_sequential_state_persistence(placeholder_pdf_path):
    """
    Test 2: County state should persist across pages

    Simulate sequential processing:
    - Page 1: Find "County Government of Baringo" → set state to "baringo"
    - Page 2: No county heading → should still be "baringo"
    - Page 3: Find "County Government of Bomet" → change state to "bomet"
    - Page 4: No county heading → should be "bomet"
    """

    print("🧪 Test 2: Sequential State Persistence")

    extractor = DepartmentExtractor(placeholder_pdf_path, "2020_21", "03")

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

@pytest.mark.integration
def test_actual_pdf_sequential_processing(real_pdf_path):
    """
    Test 3: Run sequential detection on actual PDF

    Should:
    - Find department tables with sequential county assignment
    - Get reasonable number of tables (around 47)
    - Have no None counties
    - Show county changes through the PDF
    """

    print("🧪 Test 3: Actual PDF Sequential Processing")

    extractor = DepartmentExtractor(real_pdf_path, "2020_21", "03")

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

def test_no_false_positives(placeholder_pdf_path):
    """
    Test 4: Should NOT match non-county headings

    Common false positives to reject:
    - "Budget Performance by Department"
    - "COUNTY GOVERNMENT" (missing "of X")
    - "Development County Treasury"
    """

    print("🧪 Test 4: Reject False Positives")

    extractor = DepartmentExtractor(placeholder_pdf_path, "2020_21", "03")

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