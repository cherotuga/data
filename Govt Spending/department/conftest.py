"""
Shared fixtures for the department test suite.

DepartmentExtractor.__init__ only checks that its pdf_path exists - it never
opens/parses the file there. Most tests only exercise pure logic against
synthetic/hand-built data (table rows, header lists, records) and never need
real PDF content, so they should use `placeholder_pdf_path` rather than the
real corpus PDF - same fix OSR applied in
revenue-extraction/test_extract_revenue.py (see commit b4eee89). Tests that
genuinely need real page content (font sizes, table layout) use
`real_pdf_path`, which skips cleanly on a checkout that doesn't carry the
large PDF corpus.
"""
import tempfile
from pathlib import Path

import pytest

REAL_PDF_PATH = "./2020_21/03/county/2020_21_03_county.pdf"


@pytest.fixture(scope="session")
def placeholder_pdf_path():
    with tempfile.NamedTemporaryFile(suffix=".pdf", delete=False) as f:
        f.write(b"%PDF-1.4\n%%EOF")
    return f.name


@pytest.fixture
def real_pdf_path():
    if not Path(REAL_PDF_PATH).exists():
        pytest.skip(f"real corpus PDF not present in this checkout: {REAL_PDF_PATH}")
    return REAL_PDF_PATH
