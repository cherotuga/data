#!/usr/bin/env python3
"""
Department Data Extraction Pipeline

Extracts departmental budget tables from Kenyan government county quarterly reports
and creates a consolidated CSV dataset with built-in validation.

Based on discovered structure:
- Department names (multi-row)
- Budget Allocation, Exchequer Issues, Expenditure, Ratios
- Recurrent/Development splits for each metric
- Absorption rates and expenditure ratios for validation

Usage:
    python extract_departments.py --year 2020_21 --quarter 03
    python extract_departments.py --all
"""

import pdfplumber
import pandas as pd
from pathlib import Path
import re
import logging
import argparse
import warnings
from functools import lru_cache
from typing import List, Dict, Tuple, Optional

# Debug toggles to control verbose output
DEBUG_COUNTY = False  # Set True to see detailed county extraction debug info
DEBUG_TABLE = True   # Set True to see detailed table detection debug info

# Simple sequential county pattern (only one needed for sequential approach)
COUNTY_GOVERNMENT_PATTERN = r'County\s+Government\s+of\s+([^:\n\r]+)'

# Department-table column-count pre-filter. A clean table is 11 columns
# (department + 5 Rec/Dev metric pairs), but pdfplumber's grid sometimes
# splices 1-4 spurious `None` columns into a header cell (splitting it into
# 3-4 sub-columns instead of 2), confirmed up to 15 total columns (West
# Pokot, 2021_22/03 - see Phase 4f bug classes #1/#8 in TODO.md). This range
# is intentionally loose - the real correctness gate is the exact-substring
# header-text check plus _build_rec_dev_column_map()'s requirement of
# exactly 10 Rec/Dev labels in canonical order, both of which run downstream.
DEPARTMENT_TABLE_COL_RANGE = (9, 16)

# The 5 Rec/Dev metric pairs always appear in this fixed semantic order in
# the source PDFs, even when phantom columns shift their position - see
# _build_rec_dev_column_map().
CANONICAL_REC_DEV_FIELDS = [
    'budget_rec', 'budget_dev',
    'exchequer_rec', 'exchequer_dev',
    'expenditure_rec', 'expenditure_dev',
    'expenditure_to_exchequer_rec', 'expenditure_to_exchequer_dev',
    'absorption_rate_rec', 'absorption_rate_dev',
]

# Import county logic from program.py
import sys
import os
sys.path.append(os.path.dirname(os.path.abspath(__file__)))

# Import county functions from program.py
try:
    from program import normalize_county_name, fuzzy_match_county, COUNTIES, NORMALIZED_COUNTY_MAP
except ImportError:
    # Fallback if import fails - define locally
    from fuzzywuzzy import process

    COUNTIES = [
        "baringo", "bomet", "bungoma", "busia", "elgeyo marakwet", "embu", "garissa", "homa bay",
        "isiolo", "kajiado", "kakamega", "kericho", "kiambu", "kilifi", "kirinyaga", "kisii",
        "kisumu", "kitui", "kwale", "laikipia", "lamu", "machakos", "makueni", "mandera",
        "marsabit", "meru", "migori", "mombasa", "muranga", "nairobi city", "nakuru", "nandi",
        "narok", "nyamira", "nyandarua", "nyeri", "samburu", "siaya", "taita taveta", "tana river",
        "tharaka nithi", "trans nzoia", "turkana", "uasin gishu", "vihiga", "wajir", "west pokot"
    ]

    def normalize_county_name(name):
        if not name:
            return ""
        normalized = re.sub(r"[^\w\s]", "", str(name).lower())
        normalized = re.sub(r"\s+", " ", normalized).strip()
        return normalized

    NORMALIZED_COUNTY_MAP = {normalize_county_name(c): c for c in COUNTIES}

    def fuzzy_match_county(name, counties, threshold=70):
        normalized = normalize_county_name(name)
        match = process.extractOne(normalized, counties, score_cutoff=threshold)
        if not match:
            # Don't log warnings for every failed match - too noisy
            return None
        return match[0]

# Suppress warnings for clean output
warnings.filterwarnings("ignore", module="pdfplumber.*")
logging.basicConfig(level=logging.INFO, format='%(asctime)s - %(levelname)s - %(message)s')

# Department table column structure (based on actual discovered format)
DEPARTMENT_HEADERS = {
    'main_headers': [
        'department',
        'budget_allocation_kshs_million',
        'exchequer_issues_kshs_million',
        'expenditure_kshs_million',
        'expenditure_to_exchequer_issues_percent',
        'absorption_rate_percent'
    ],
    'sub_headers': ['', 'rec', 'dev', 'rec', 'dev', 'rec', 'dev', 'rec', 'dev', 'rec', 'dev'],
    'final_columns': [
        'department',
        'budget_rec', 'budget_dev',
        'exchequer_rec', 'exchequer_dev',
        'expenditure_rec', 'expenditure_dev',
        'expenditure_to_exchequer_rec', 'expenditure_to_exchequer_dev',
        'absorption_rate_rec', 'absorption_rate_dev'
    ]
}


KNOWN_SOURCE_ISSUES_PATH = Path(__file__).parent / "KNOWN_SOURCE_ISSUES.csv"


@lru_cache(maxsize=None)
def _load_known_issue_keys(year: str, quarter: str) -> frozenset:
    """
    (county, department, field) keys already root-caused as source-data
    errors for this year/quarter in KNOWN_SOURCE_ISSUES.csv (see Phase 1 of
    TODO.md) - so validation can distinguish "known, already-explained" from
    "new, needs investigation". Missing CSV just means nothing is known yet,
    not a fatal error, since the calling code (validation) must still work
    on checkouts/tests that don't carry this file.
    """
    if not KNOWN_SOURCE_ISSUES_PATH.exists():
        return frozenset()

    df = pd.read_csv(KNOWN_SOURCE_ISSUES_PATH, dtype=str)
    df = df[(df['year'] == year) & (df['quarter'] == quarter)]
    return frozenset(
        (row['county'].strip().lower(), row['department'].strip(), row['field'].strip())
        for _, row in df.iterrows()
    )


def clean_numeric(val) -> Optional[float]:
    """
    Parse a raw table cell into a float, or None if it represents "no data".

    Handles PDF-extraction artifacts seen in this report series:
    - thousands separators: '1,234.56'
    - a lone '-' or blank cell meaning "no data"
    - stray internal whitespace: '66 .21' -> '66.21'
    - doubled decimal points: '3..11' -> '3.11'
    - comma used as a decimal point instead of a thousands separator:
      '48,75' -> '48.75' (seen in Turkana's raw table). A genuine thousands
      separator always groups in exactly 3 digits, so a comma followed by
      only 1-2 digits (and no other period) can only be a decimal point.
    """
    if not val or val == '-' or str(val).strip() == '':
        return None
    stripped = str(val).strip()
    if '.' not in stripped and re.match(r'^-?\d+,\d{1,2}$', stripped):
        stripped = stripped.replace(',', '.')
    clean_val = stripped.replace(',', '').replace('-', '0')
    clean_val = re.sub(r'\s+', '', clean_val)
    clean_val = re.sub(r'\.{2,}', '.', clean_val)
    if clean_val == '':
        return None
    try:
        return float(clean_val)
    except ValueError:
        return None


def dehyphenate(text: str) -> str:
    """
    Rejoin words broken across a source PDF line-wrap with a hyphen, e.g. a
    cell wrapped as "Devel-\nopment" or "Expen-\nditure" reads as
    "Devel- opment" / "Expen- diture" once whitespace is collapsed to single
    spaces. A hyphen immediately followed by whitespace can only be this
    line-wrap artifact - a genuine mid-word compound like "Co-Operative"
    never has a space after the hyphen, so it's left untouched. Must run
    before any per-word processing (title-casing, substring matching) that
    would otherwise treat the two fragments as separate words. Originally
    fixed only in clean_department_name() (department-name corruption,
    TODO.md Phase 4); the identical artifact also breaks
    is_department_table_header()'s exact-substring header matching (e.g.
    "Absorp-\ntion rate" failing the 'absorption' check) - see TODO.md.
    """
    return re.sub(r'(\w+)-\s+(\w+)', r'\1\2', text)


def collapse_letter_spacing(text: str) -> str:
    """
    Rejoin a word whose letters were printed with a literal space between
    each character, e.g. "e x p e n d i t u r e" -> "expenditure". Confirmed
    on 2014_15/03's West Pokot page (p319), whose ratio-column headers
    render this way in the source PDF (`"% o f E x p e n d i t u r e\nto
    Exchequer\nIssues"`), which otherwise defeats
    is_department_table_header()'s exact-substring matching even though the
    real phrase is genuinely present (Phase 4f bug #12). Only merges runs of
    3+ consecutive single-letter tokens - a genuine short word ("a", "of")
    never triggers it alone, and a run this long practically never occurs by
    coincidence in this corpus's header vocabulary.
    """
    tokens = text.split(' ')
    out = []
    i = 0
    n = len(tokens)
    while i < n:
        if len(tokens[i]) == 1 and tokens[i].isalpha():
            run_end = i
            while run_end < n and len(tokens[run_end]) == 1 and tokens[run_end].isalpha():
                run_end += 1
            if run_end - i >= 3:
                out.append(''.join(tokens[i:run_end]))
            else:
                out.extend(tokens[i:run_end])
            i = run_end
        else:
            out.append(tokens[i])
            i += 1
    return ' '.join(out)


_VALUE_TOKEN_RE = re.compile(r'^-?[\d,]+\.?\d*%?$')


def _is_value_token(token: str) -> bool:
    return token == '-' or bool(_VALUE_TOKEN_RE.match(token))


def repair_glued_numeric_cells(row: List[Optional[str]]) -> List[Optional[str]]:
    """
    Recover data rows where a page-specific pdfplumber grid glitch glues
    2+ numeric cells' text onto an earlier cell (the department-name cell
    or a value cell) while leaving the cell(s) that should hold them
    `None` (Phase 4f bug #4, "pdfplumber cell-merging glues/drops numeric
    columns"). Confirmed on kilifi (2015_16/04 p126: a value cell glues 2
    numbers together, e.g. `'126.17 86.6'`, leaving the next cell `None`)
    and taita taveta (2023_24/03 p529: the department-name cell glues 5
    numbers, including one row where they're interleaved *inside* a
    hyphenated line-wrapped name - `"...Deputy Gover-\n163.61 - 76.23 -
    76.23\nnor's Office"` - leaving 5 consecutive value columns `None`).

    Deliberately conservative: a cell's extra tokens are only
    redistributed when their count exactly matches the length of the
    contiguous run of `None` cells immediately following it. The same
    source page also contains a second, more severe glitch shape (e.g.
    `'100.0\\n100.0'` sitting in a cell whose neighbor already holds its
    own distinct, non-`None` value) with no unambiguous destination to
    redistribute into - left untouched rather than guessed at, so
    `clean_numeric()`'s existing None-on-unparseable fallback still
    applies there. A third, still more severe glitch (Uasin Gishu
    2022_23/03's TOTAL row, whose digits are interleaved character-by-
    character rather than glued as whole tokens, e.g. `'6,913631..1664'`)
    produces single-token cells and is naturally left alone by the
    multi-token check below - it needs its own, separately-scoped fix.
    """
    new_row = list(row)
    n = len(new_row)

    for i in range(n):
        cell = new_row[i]
        if cell is None:
            continue
        text = str(cell).strip()
        if not text:
            continue
        tokens = text.split()
        if len(tokens) <= 1:
            continue

        if i == 0:
            # Department-name cell: keep the non-value tokens (in their
            # original relative order, wherever they fall in the text) as
            # the name, and set aside the value-shaped tokens as extras to
            # redistribute forward.
            name_tokens = [t for t in tokens if not _is_value_token(t)]
            extra_tokens = [t for t in tokens if _is_value_token(t)]
            if not extra_tokens or not name_tokens:
                continue
            own_value = ' '.join(name_tokens)
        else:
            if not all(_is_value_token(t) for t in tokens):
                continue
            own_value, extra_tokens = tokens[0], tokens[1:]

        run_len = 0
        while i + 1 + run_len < n and new_row[i + 1 + run_len] is None:
            run_len += 1
        if run_len != len(extra_tokens):
            continue

        new_row[i] = own_value
        for offset, token in enumerate(extra_tokens, start=1):
            new_row[i + offset] = token

    return new_row


def detect_unit_scale(table: List[List[str]]) -> float:
    """
    Detect the monetary unit a department table's header declares, and
    return the multiplier needed to normalize its budget/exchequer/
    expenditure columns to Kshs. Million - the convention every other
    field in a dept_record assumes (see process_department_table).

    Most of the corpus prints "(Kshs. Million)" in the header. 2024_25-era
    PDFs instead print plain "(Kshs.)" - same numbers, but denominated in
    absolute shillings, a million times larger (confirmed directly against
    the source PDF, e.g. 2024_25 Q1 page 41: "Budget Allocation\n(Kshs.)").
    Before this fix no unit-scaling logic existed at all - see TODO.md
    Phase 4b - so every plain-Kshs. era was silently off by 1e6.

    Must check for "million" before a bare "kshs" substring check, since
    "kshs. million" itself contains "kshs.".
    """
    header_text = ""
    for row in table[:3]:
        if row:
            row_text = ' '.join(
                re.sub(r'\s+', ' ', str(cell)).strip().lower() if cell else ''
                for cell in row
            )
            header_text += " " + row_text

    if 'million' in header_text:
        return 1.0
    if 'kshs' in header_text:
        return 1e-6

    logging.warning(
        "Could not detect monetary unit (Kshs./Kshs. Million) in table "
        "header; assuming Kshs. Million"
    )
    return 1.0


class DepartmentExtractor:
    """Extracts Department budget tables from county budget PDFs"""

    def __init__(self, pdf_path: str, year: str, quarter: str):
        """
        Initialize the department extractor

        Args:
            pdf_path: Path to the PDF file
            year: Financial year (e.g., "2020_21")
            quarter: Quarter number (e.g., "03")
        """
        self.pdf_path = Path(pdf_path)
        self.year = year
        self.quarter = quarter
        self.department_data = []

        if not self.pdf_path.exists():
            raise FileNotFoundError(f"PDF not found: {pdf_path}")

    def is_department_table_header(self, table: List[List[str]]) -> bool:
        """
        Check if table matches department table pattern using exact column header matching
        Only examines header rows (first 2-3 rows), not data rows

        Expected structure:
        Row 0: Department | Budget Allocation | Exchequer Issues | Expenditure | Expenditure to Exchequer | Absorption rate
        Row 1: (fragments) | (Kshs. Million) | (Kshs. Million) | (Kshs. Million) | Issues (%) | (%)
        Row 2: | Rec | Dev | Rec | Dev | Rec | Dev | Rec | Dev | Rec | Dev
        """
        if not table or len(table) < 2:
            return False

        # Step 1: Column count validation - should have ~11 columns
        if table[0] and len(table[0]) not in range(*DEPARTMENT_TABLE_COL_RANGE):
            logging.debug(f"Column count validation failed: {len(table[0])} columns (expected {DEPARTMENT_TABLE_COL_RANGE})")
            return False

        # Step 2: Combine only header rows (max first 3 rows) to avoid data contamination
        # Normalize whitespace within each cell before joining: the source PDF's own
        # text wrapping sometimes puts a newline where a space should be between two
        # words of the same header phrase (e.g. "Exchequer\nIssues" instead of
        # "Exchequer Issues\n(Kshs. Million)"), which would otherwise break the
        # exact-substring checks below even though the phrase is genuinely present.
        # Confirmed on 2022_23 (Samburu) and 2024_25 (Baringo, and generally) - see
        # Phase 3 in TODO.md. Also dehyphenate: some headers wrap mid-word with a
        # hyphen (e.g. "Expen-\nditure to\nExchequer\nIssues (%)", "Absorp-\ntion
        # rate (%)" - confirmed on 2024_25 Kiambu/Laikipia), which otherwise splits
        # "expenditure"/"absorption" into two unmatched fragments - see dehyphenate().
        # Also collapse_letter_spacing(): some headers render with a literal
        # space between every character (2014_15/03's West Pokot) - see
        # collapse_letter_spacing().
        header_text = ""
        for row in table[:3]:  # Only examine potential header rows
            if row and self.is_likely_header_row(row):
                row_text = ' '.join([collapse_letter_spacing(dehyphenate(re.sub(r'\s+', ' ', str(cell)).strip().lower())) if cell else '' for cell in row])
                header_text += " " + row_text

        # Step 3: Look for EXACT column header patterns (covering all columns).
        # Each canonical column is checked via a small set of regex
        # alternatives rather than one rigid substring - real-world PDFs
        # confirm several wording variants for the same column (Phase 4f
        # bug #12): an inserted word ("Budget Estimates Allocation",
        # Marsabit), a reworded synonym ("Exchequer Received," instead of
        # "Exchequer Issues", 2024_25/03), a dropped word (kajiado's
        # "Expenditure to (%)", taita taveta's "Expenditure Exchequer (%)",
        # both 2024_25/03), or an entirely different but
        # semantically-equivalent phrase (this era's "% of Expenditure to
        # Budget Allocation" standing in for "Absorption rate (%)",
        # 2014_15/03 era-wide).
        exact_patterns = [
            r'department',                                        # Column 0
            r'budget\s+(?:\w+\s+)?allocation',                    # Columns 1-2
            r'exchequer\s+(?:issues|received)',                   # Columns 3-4
            r'expenditure',                                       # Columns 5-6 (appears twice)
            r'expenditure\s+to\s+exchequer|expenditure\s+exchequer|expenditure\s+to\s+\(%',  # Columns 7-8
            r'absorption|expenditure\s+to\s+budget\s+allocation', # Columns 9-10
        ]

        # Require most exact patterns to match
        pattern_matches = sum(1 for pattern in exact_patterns if re.search(pattern, header_text))

        # Step 4: Rec/Dev structure validation
        has_rec_dev = self.has_recurrent_development_structure(table)

        logging.debug(f"Header validation: {pattern_matches}/{len(exact_patterns)} exact patterns, Rec/Dev: {has_rec_dev}")

        # Require at least 5/6 exact patterns AND Rec/Dev structure
        return pattern_matches >= 5 and has_rec_dev

    def is_recurrent_development_subheader(self, headers: List[str]) -> bool:
        """
        Check if this is the Rec/Dev subheader row
        """
        if not headers:
            return False

        header_text = ' '.join([str(h).lower() if h else '' for h in headers])
        return 'rec' in header_text and 'dev' in header_text

    def _build_rec_dev_column_map(self, table_data: List[List[str]]) -> Optional[Dict[str, int]]:
        """
        Map each of the 5 canonical Rec/Dev metric pairs (CANONICAL_REC_DEV_FIELDS)
        to its actual column index, using the table's own subheader row instead of
        assuming they always sit at fixed indices 1-10.

        pdfplumber's grid sometimes splices spurious `None` columns into the
        real ones - e.g. splitting one header cell into 3-4 sub-columns
        instead of 2 - shifting every fixed-index field downstream. Confirmed
        on 2014_15/03 (Kwale, Lamu), 2015_16/03 (Trans Nzoia), 2017_18/04
        (Kitui), 2021_22/03 (Mandera, West Pokot), 2021_22/04 (Machakos,
        Wajir), 2022_23/03 (Turkana), 2023_24/01 (Nairobi City), 2023_24/02
        (Isiolo, Nairobi), 2023_24/04 (Kajiado), 2024_25/02 (Marsabit,
        Nairobi City, Nakuru) - see Phase 4f bug classes #1/#8 in TODO.md.
        The 5 pairs always appear in the same semantic order regardless of
        where the phantom columns land, so matching subheader cells in
        reading order and assigning them sequentially recovers the correct
        mapping.

        Returns None (caller falls back to the original fixed-index layout)
        unless exactly 10 Rec/Dev labels are found in the expected order -
        i.e. this only engages for the 5-pair phantom-column cases above,
        not genuinely-shorter tables (a separately-tracked bug class, #6).
        """
        subheader = None
        for row in table_data[:3]:
            if row and self.is_recurrent_development_subheader(row):
                subheader = row
                break

        if subheader is None:
            return None

        positions = [
            i for i, cell in enumerate(subheader)
            if str(cell).strip().lower() in ('rec', 'dev')
        ]

        if len(positions) != len(CANONICAL_REC_DEV_FIELDS):
            return None

        expected_labels = ['rec', 'dev'] * (len(CANONICAL_REC_DEV_FIELDS) // 2)
        actual_labels = [str(subheader[i]).strip().lower() for i in positions]
        if actual_labels != expected_labels:
            return None

        return dict(zip(CANONICAL_REC_DEV_FIELDS, positions))

    def _build_partial_rec_dev_column_map(self, table_data: List[List[str]]) -> Optional[Dict[str, int]]:
        """
        Column mapper for genuinely-shorter department tables - the source
        PDF itself omits one whole Rec/Dev metric-pair, or just one half of a
        pair, rather than pdfplumber splicing in a phantom column (that case
        is _build_rec_dev_column_map()'s territory, and it deliberately
        returns None here instead of guessing - see its own docstring).
        Phase 4f bug #6. Confirmed real-world shapes: Turkana 2015_16/03
        (Absorption rate pair missing entirely, 9 columns), kakamega
        2023_24/01 / nyandarua 2023_24/04 / west pokot 2024_25/02
        (Expenditure-to-Exchequer pair missing entirely, 9 columns), and
        Nairobi City 2016_17/03 / kisumu 2023_24/01 (only the Dev half of
        Expenditure-to-Exchequer missing, 10 columns) - see TODO.md Phase 4f
        bug #6.

        Groups the subheader's Rec/Dev cells into per-metric slots (two
        adjacent, differently-labeled cells form a full pair; an
        unpaired 'rec' or 'dev' is a half-pair, its opposite genuinely
        absent) and assigns them to CANONICAL_REC_DEV_FIELDS's 5 pairs in
        their fixed semantic order. When exactly one whole pair is missing
        (4 slots instead of 5), the main header row's own text is checked
        for the "expenditure to exchequer"/"absorption" phrases to work out
        *which* pair that is - both are also independently confirmed absent
        from is_department_table_header()'s own pattern-count check on the
        very same tables. Returns None for any other shape (caller falls
        back to the full 11-column default layout) rather than guessing.
        """
        subheader = None
        for row in table_data[:3]:
            if row and self.is_recurrent_development_subheader(row):
                subheader = row
                break

        if subheader is None:
            return None

        positions = [
            (i, str(cell).strip().lower())
            for i, cell in enumerate(subheader)
            if str(cell).strip().lower() in ('rec', 'dev')
        ]

        if not (2 <= len(positions) < len(CANONICAL_REC_DEV_FIELDS)):
            # 10+ positions is _build_rec_dev_column_map()'s territory.
            return None

        slots = []
        i = 0
        while i < len(positions):
            idx, label = positions[i]
            if i + 1 < len(positions) and positions[i + 1][1] != label:
                nxt_idx, nxt_label = positions[i + 1]
                slots.append({label: idx, nxt_label: nxt_idx})
                i += 2
            else:
                slots.append({label: idx})
                i += 1

        pair_names = ['budget', 'exchequer', 'expenditure',
                      'expenditure_to_exchequer', 'absorption_rate']

        if len(slots) == len(pair_names):
            present_pairs = pair_names
        elif len(slots) == len(pair_names) - 1:
            header_text = ""
            for row in table_data[:3]:
                if row and self.is_likely_header_row(row):
                    header_text += " " + ' '.join(
                        dehyphenate(re.sub(r'\s+', ' ', str(cell)).strip().lower()) if cell else ''
                        for cell in row
                    )
            pair_signatures = {
                'expenditure_to_exchequer': 'expenditure to exchequer',
                'absorption_rate': 'absorption',
            }
            missing = [name for name, phrase in pair_signatures.items() if phrase not in header_text]
            if len(missing) != 1:
                return None
            present_pairs = [name for name in pair_names if name != missing[0]]
        else:
            return None

        field_idx = {}
        for name, slot in zip(present_pairs, slots):
            if 'rec' in slot:
                field_idx[f'{name}_rec'] = slot['rec']
            if 'dev' in slot:
                field_idx[f'{name}_dev'] = slot['dev']

        return field_idx

    def is_likely_header_row(self, row: List[str]) -> bool:
        """
        Check if a row is likely a header row (not data)

        Header rows contain text like "Department", "Budget", "Allocation", "Rec", "Dev"
        Data rows contain department names and numbers
        """
        if not row:
            return False

        # Count text vs numeric cells
        text_cells = 0
        numeric_cells = 0

        for cell in row:
            if not cell:
                continue

            cell_str = str(cell).strip().replace(',', '').replace('-', '')

            # Check if it's numeric data - including a percent-suffixed ratio
            # value like "64%" (some eras, e.g. 2014_15, print ratio/absorption
            # data cells with a literal "%" sign). Checked before the
            # header-keyword match below, otherwise the "%" itself matches
            # the 'rate (%)' header keyword and miscounts real percentage
            # data as header text - confirmed on 2014_15/02's "ounty Assembly"
            # row (['358.8', '-', '74.5', '-', '48.0', '-', '64%', '0%',
            # '13%', '0%']), where its four "N%" cells outvoted its three
            # plain-numeric cells and falsely flagged a genuine data row as
            # a header, dropping it entirely (Phase 4g fix cycle 4 regression).
            is_percent_numeric = (
                cell_str.endswith('%') and cell_str[:-1].replace('.', '').isdigit()
            )
            if cell_str.replace('.', '').isdigit() or is_percent_numeric:
                numeric_cells += 1
            # Check if it's header-like text (budget keywords)
            elif any(keyword in cell_str.lower() for keyword in
                    ['department', 'budget', 'allocation', 'exchequer', 'expenditure',
                     'absorption', 'million', 'kshs', 'rec', 'dev', '%']):
                text_cells += 1

        # Header rows have more header keywords than numeric data
        return text_cells > numeric_cells

    def has_recurrent_development_structure(self, table: List[List[str]]) -> bool:
        """
        Check if table has the expected Rec/Dev column structure

        Should find a row with alternating Rec/Dev pattern

        Tolerates two real-world typo/abbreviation variants confirmed in
        the corpus (Phase 4f bug #11): "Rev" printed in place of some "Rec"
        cells (Vihiga, 2015_16/02 - 3 of 5 pairs) and "DVT." printed in
        place of "DEV" (West Pokot 2014_15/03, Turkana 2016_17/02 - every
        pair). Neither contains the literal 'rec'/'dev' substring this
        check originally required, so a table that's otherwise a
        genuine, well-formed 11-column department table was silently
        rejected before county attribution was ever attempted.
        """
        if not table or len(table) < 2:
            return False

        # Look for Rec/Dev pattern in first few rows
        for row in table[:4]:
            if not row:
                continue

            # Convert row to text and look for Rec/Dev pattern
            row_text = ' '.join([str(cell).lower() if cell else '' for cell in row])

            rec_count = row_text.count('rec') + row_text.count('rev')
            dev_count = row_text.count('dev') + row_text.count('dvt')

            # Should have multiple Rec/Dev pairs for the different metrics
            if rec_count >= 3 and dev_count >= 3:
                logging.debug(f"Found Rec/Dev structure: {rec_count} Rec, {dev_count} Dev")
                return True

        return False

    def find_data_start_row(self, table_data: List[List[str]]) -> int:
        """
        Find the row where actual data starts (after all header rows)
        """
        for i, row in enumerate(table_data):
            if not row:
                continue

            first_cell = str(row[0]).strip().lower() if row[0] else ""

            # Skip blank rows and genuine header/subheader rows. A real
            # header row is identified by its whole-row shape
            # (is_likely_header_row(): mostly label/keyword text cells, no
            # numeric data), not by a first-cell substring match - a
            # substring check false-positives on any department name that
            # merely *contains* "dev"/"department" (e.g. "Trade
            # Development", "County Department of Agriculture...";
            # Phase 4f bug class #5).
            if not first_cell or first_cell in ['None', ''] or self.is_likely_header_row(row):
                continue

            # Check if this row has a department name and numeric data
            if first_cell and len(row) > 5:
                # Look for numeric data anywhere in the row's value columns,
                # not just the first 5 (row[1:6]). A row whose Budget/
                # Exchequer/Expenditure-Rec columns (idx 1-5) are glued away
                # or genuinely blank - e.g. Taita Taveta 2023_24/03's
                # "County Assembly" row, whose only untouched value is
                # expenditure_dev at idx 6 - was otherwise
                # indistinguishable from a header row here, misdirecting
                # data_start_row past every real row all the way to the
                # Total row and losing the whole county (Phase 4f bug #4).
                has_numeric = False
                for cell in row[1:]:
                    if cell and str(cell).replace(',', '').replace('.', '').replace('-', '').isdigit():
                        has_numeric = True
                        break

                if has_numeric:
                    logging.debug(f"Data starts at row {i}, department: {first_cell}")
                    return i

        # Default: start after first 3 rows (assume 3 header rows)
        return 3

    def extract_text_with_font_sizes(self, page, include_position: bool = False) -> List[Tuple]:
        """
        Extract text lines with font size information from a page

        Args:
            include_position: when True, each tuple gets a third element -
                the line's `top` (pdfplumber's page-top-down Y coordinate,
                same convention as a table's `.bbox`) - so a caller can
                compare a matched heading's vertical position against a
                table's bbox (Phase 4g catalog bug #22, "same-page
                heading/continuation misattribution"). Off by default so
                existing (text, font_size) 2-tuple callers/tests are
                unaffected.

        Returns:
            List of (text, font_size) tuples, or (text, font_size, top)
            tuples when include_position=True.
        """
        text_lines = []

        if hasattr(page, 'chars'):
            current_line = []
            font_sizes = []
            line_top = None
            prev_y = None

            for char in page.chars:
                y = char['y0']
                font_size = char.get('size', 10)

                # New line detected by Y position change
                if prev_y is not None and abs(y - prev_y) > 5:
                    if current_line:
                        line_text = ''.join(current_line)
                        # Use mode of font sizes for the line
                        try:
                            from statistics import mode
                            line_font_size = mode([fs for fs in font_sizes if fs > 0]) if any(fs > 0 for fs in font_sizes) else max(font_sizes, default=10)
                        except:
                            line_font_size = max(font_sizes, default=10)
                        if include_position:
                            text_lines.append((line_text, line_font_size, line_top))
                        else:
                            text_lines.append((line_text, line_font_size))
                    current_line = [char['text']]
                    font_sizes = [font_size]
                    line_top = char.get('top')
                else:
                    current_line.append(char['text'])
                    font_sizes.append(font_size)
                    if line_top is None:
                        line_top = char.get('top')
                prev_y = y

            # Don't forget the last line
            if current_line:
                line_text = ''.join(current_line)
                try:
                    from statistics import mode
                    line_font_size = mode([fs for fs in font_sizes if fs > 0]) if any(fs > 0 for fs in font_sizes) else max(font_sizes, default=10)
                except:
                    line_font_size = max(font_sizes, default=10)
                if include_position:
                    text_lines.append((line_text, line_font_size, line_top))
                else:
                    text_lines.append((line_text, line_font_size))

        return text_lines

    def detect_county_heading(self, text_lines: List[Tuple[str, float]], return_position: bool = False):
        """
        Detect county headings using font size + simple pattern

        Args:
            text_lines: List of (text, font_size) tuples, or (text,
                font_size, top) tuples (see extract_text_with_font_sizes'
                include_position) when return_position is used.
            return_position: when True, return (county, top) instead of
                just county - top is the matched line's position if
                text_lines carried one, else None. Used by
                find_department_tables() to tell whether a table on the
                same page precedes or follows the heading in reading order
                (Phase 4g catalog bug #22). Off by default so existing
                callers/tests that pass plain 2-tuples and expect a bare
                string back are unaffected.

        Returns:
            County name if found, None otherwise (or (county, top) / (None,
            None) when return_position=True).
        """
        def _found(county, top):
            return (county, top) if return_position else county
        def _not_found():
            return (None, None) if return_position else None
        # Simple pattern: "County Government of [County]". "County" is
        # optional: Taita Taveta's own section heading in the 2020_21 Q3
        # PDF reads "3.40 Government of Taita Taveta", genuinely missing the
        # word "County" that every other county's heading has at the same
        # font size (confirmed by inspecting that page's words directly -
        # not a pdfplumber extraction artifact). Confirmed safe: no other
        # "Government of X" heading in this PDF omits "County".
        county_pattern = r"(?:County\s+)?Government\s+of\s+([A-Za-z\s'''\u2019-]+)"

        for line in text_lines:
            line_text, font_size, *rest = line
            top = rest[0] if rest else None
            # Only consider lines with larger font sizes (headings)
            if font_size >= 11:  # Threshold for headings
                match = re.search(county_pattern, line_text, re.IGNORECASE)
                if match:
                    county_raw = match.group(1).strip()
                    # Clean up common suffixes
                    county_clean = re.sub(r'\s+(County|Government)$', '', county_raw, flags=re.IGNORECASE)

                    # Use fuzzy matching to map to official county
                    county = fuzzy_match_county(county_clean, NORMALIZED_COUNTY_MAP)
                    if county:
                        if DEBUG_COUNTY:
                            print(f"🎯 COUNTY HEADING DETECTED: '{line_text.strip()}' → '{county}' (font: {font_size})")
                        return _found(county, top)

        # Fallback: pre-~2020 reports (e.g. 2016_17) don't use a
        # "County Government of X" section heading at all - the only
        # per-page county signal is a numbered table caption like
        # "Table 3.3: Baringo County, Budget Performance by Department for
        # the First Quarter of FY 2016/17". Only tried when the primary
        # pattern above finds nothing, since this caption also appears
        # (with dot-leader page numbers) in the report's table of contents,
        # which must not be mistaken for the real per-page heading.
        county, top = self._detect_county_from_caption(text_lines, return_position=True)
        if county:
            return _found(county, top)

        # Second fallback (Phase 4g fix cycle 11, catalog bug #10): a third
        # county-heading style used by 2017_18/03 (and shared, though not
        # needed there since bug #14's caption fix already recovers it, by
        # 2019_20/03) - a bare numbered section heading with no "Government
        # of" phrase and nothing caption-shaped either: "3.9 Isiolo County",
        # "3.10 Kajiado County", confirmed via direct page inspection (font
        # size 14.0, same heading-font threshold as every other era) at 46
        # of 2017_18/03's 47 county sections. Only tried after both patterns
        # above find nothing, since it's the least specific of the three -
        # a single-digit "chapter" number keeps it from matching arbitrary
        # decimal figures in body prose (e.g. "44.4 per cent of the total
        # annual County Governments Budgets...", confirmed via a full-PDF
        # scan to be the one real false-positive shape this corpus contains
        # without that restriction), and the mandatory "County" suffix plus
        # fuzzy_match_county's gate against the official 47-county list
        # rejects the two remaining false-positive section titles that
        # happen to contain the word "County" mid-sentence ("4.5
        # Establishment and Operationalization of County Budget and
        # Economic Forums...", "4.7 Weak Budgetary Control by the County
        # Treasuries...") - both confirmed to yield no fuzzy match. The
        # trailing `\.?` after the section number handles Kilifi's own
        # heading in 2017_18/03 (page 115), the one section-heading
        # instance in this PDF rendered with tab characters instead of
        # spaces and an extra trailing period: "3.14.\tKilifi\tCounty" -
        # confirmed via direct extraction, not invented; `\s+` already
        # matches a tab like any other whitespace, so only the extra
        # period needed explicit tolerance.
        bare_heading_pattern = r"^[1-9]\.\d{1,2}\.?\s+([A-Za-z\s'''‘’-]+?)\s+County\b"
        for line in text_lines:
            line_text, font_size, *rest = line
            top = rest[0] if rest else None
            if font_size >= 11:
                match = re.search(bare_heading_pattern, line_text, re.IGNORECASE)
                if match:
                    county_clean = match.group(1).strip()
                    county = fuzzy_match_county(county_clean, NORMALIZED_COUNTY_MAP)
                    if county:
                        if DEBUG_COUNTY:
                            print(f"🎯 COUNTY BARE-HEADING DETECTED: '{line_text.strip()}' → '{county}' (font: {font_size})")
                        return _found(county, top)

        return _not_found()

    def _detect_county_from_caption(self, text_lines: List[Tuple[str, float]], return_position: bool = False):
        """
        Detect a county from a "Table 3.X: <County> County ... Budget
        Performance by Department" caption. Handles source-document
        inconsistencies confirmed across the 2016_17 Q1 corpus: missing
        colon after the table number ("Table 3.54 Kwale County, ..."), no
        space after the colon ("Table 3.102:Nyandarua County, ..."), "County
        of Budget Performance..." instead of "County, Budget
        Performance..." (Elgeyo Marakwet, Garissa, Mandera), and two
        one-off garbled captions where "Department" itself doesn't appear
        on this line at all - "Budget and Budget Performance Analysis by "
        (Meru) and "Budget Performance by  2016/17" (Taita Taveta), both
        confirmed genuine in the source PDF, not an extraction artifact.
        Requiring only "budget" and ("performance" or "department")
        (rather than the full "budget performance by department" phrase)
        still safely excludes this report's other Table 3.X captions
        (revenue, conditional grants), which contain none of those words.

        The OR-relaxation to "department" (added for 2015_16 Q1) handles
        two further source-document variants confirmed by direct page
        inspection: captions with a typo in "performance" - "Perfomance"
        (Kilifi, Trans Nzoia), "Peformance" (Mombasa) - and Nandi's caption,
        which uses different wording entirely ("Annual Budget and
        Expenditure by Department", no "performance" anywhere).

        A 2-line sliding window (current line joined with the next) is also
        checked, since 2015_16 Q1 confirmed the caption itself sometimes
        line-wraps mid-phrase - e.g. Embu's "Table 3.6: Embu County, ...
        Budget" / "Performance by Department" - splitting the word
        "performance" (or "department") from the rest of the caption
        across two extracted lines. Checking each line alone would miss
        these; the window catches them without breaking single-line
        captions, which remain a superset match either way.

        Phase 4g fix cycle 2 (catalog bug #2, "caption-regex gluing
        variants"): the "Table 3.X" separator and the "County" boundary
        each had further real gluing variants confirmed across 2015_16-
        2019_20, each of which used to make the whole regex fail to match
        - not just a missed field, but a silent fall-through to
        fill-forward misattribution onto whichever county was detected on
        a previous page. Confirmed variants, each pulled from a real page:
        dot-glued "Table.3.9:" (2015_16/03 Bungoma, 2016_17/04 x14 more),
        fully-glued "Table3.24:" with no separator at all (2016_17/04 Homa
        Bay/Migori, 2017_18/04 Kitui, 2018_19/04 Samburu), a space before
        the colon "Table 3.16 :" (2018_19/01, 2019_20/02 x4), the county
        name glued directly onto "County" with no space ("LaikipiaCounty",
        2015_16/04), "County" glued onto the next word with no space
        ("Tharaka Nithi CountyBudget", 2016_17/02), and an accented
        character in the county name ("Murangá", 2016_17/02) that the old
        ASCII-only `[A-Za-z...]` character class couldn't span. Fixed via:
        an optional `\\s+` OR `.` (not both) between "Table" and the
        section number; optional whitespace before the colon; a Latin-1
        accented-letter range added to the captured name's character
        class; and dropping the `\\b` word boundary after "County" (the
        boundary before it is already implied by the preceding `\\s*`, so
        nothing upstream of "County" needs a boundary check, and nothing
        downstream is ever inspected).

        Phase 4g fix cycle 9 (catalog bug #9, "missing caption-detection
        path for 2014_15-era plain captions"): the section-number segment
        was hardcoded to `3\\.\\d+`, assuming every era numbers its table
        captions with a dotted chapter.section scheme. The 2014_15 era (all
        3 quarters surveyed: /02, /03, /04) never uses that scheme at all -
        captions are numbered with a single plain integer instead ("Table
        4: Baringo County FY 2014/15 Budget and Expenditure by
        Departments..."), confirmed via direct page inspection across all
        3 PDFs (not invented) - so the old regex never matched a single
        instance of this era's real captions, silently collapsing the
        entire report onto whichever county page 1 happened to
        fill-forward. Fixed by widening the number segment to
        `\\d+(?:\\.\\d+)?`, accepting either a bare integer ("Table 4") or
        the existing dotted form ("Table 3.9") - the surrounding
        budget/department keyword pre-check and the immediately-following
        "County" literal already narrow this enough that a plain integer
        doesn't risk matching unrelated numbered references elsewhere in
        the document (e.g. "...is summarised in Table 4 below", which has
        no "County" immediately after "Table 4" and is separately excluded
        by the budget/department pre-check on its own line).

        2014_15/04 specifically (confirmed via a full-PDF scan, not a
        single-page sample - present on essentially every one of its real
        per-page captions, absent from 2014_15/02 and /03) also renders the
        word "Table" itself with a stray mid-word space: "Tabl e 23: Kwale
        County ...". Handled by `Tabl\\s?e` in place of the literal
        "Table" - narrow enough that it can't coincidentally match
        anything else in this corpus's vocabulary.

        Phase 4g fix cycle 10 (catalog bug #14, "U+2011 non-breaking hyphen
        instead of an ASCII period"): 2019_20/03 has no "Government of X"
        primary heading anywhere in the document (confirmed via a full-text
        scan - zero matches), so it depends entirely on this caption
        fallback, which used to require a literal "." between the chapter
        and section numbers. This PDF's real captions render that separator
        as U+2011 instead - "Table 3‑4:  Baringo County, Budget
        Performance by Department for the First Nine..." (page 31) - a
        typesetting substitution confirmed throughout the document (382
        instances across all its section/table/figure captions, e.g.
        "Table 2‑1:", "Figure 2‑1:", not just the department tables this
        extractor targets), while the surrounding body prose references the
        same table with a plain ASCII hyphen ("Table 3-4 shows a summary of
        the approved budget allocation..."), so the two characters are
        visually near-identical but distinct code points. Fixed by widening
        the number segment's separator from `\\.` to `[.‑]`, accepting
        either. Not widened to a plain ASCII hyphen as well - no real
        *caption* using one has been found (only body-prose references,
        which lack an immediately-following "County" literal and so are
        already excluded on their own) - so adding it now would be
        speculative rather than evidence-backed.
        """
        for i, line in enumerate(text_lines):
            line_text, _font_size, *rest = line
            top = rest[0] if rest else None
            # Skip table-of-contents entries: same caption text, but always
            # followed by a dot-leader ("....") and a page number.
            if re.search(r'\.{3,}', line_text):
                continue

            next_line = text_lines[i + 1] if i + 1 < len(text_lines) else None
            next_line_text = next_line[0] if next_line else ''
            next_top = next_line[2] if next_line and len(next_line) > 2 else None
            windowed_text = f"{line_text} {next_line_text}".strip()

            lowered = windowed_text.lower()
            if 'budget' not in lowered or ('performance' not in lowered and 'department' not in lowered):
                continue

            match = re.search(
                r"Tabl\s?e(?:\s+|\.)?\d+(?:[.‑]\d+)?\s*:?\s*"
                r"([A-Za-zÀ-ÖØ-öø-ÿ][A-Za-zÀ-ÖØ-öø-ÿ\s.’'-]*?)\s*County",
                windowed_text, re.IGNORECASE
            )
            if not match:
                continue

            county_clean = match.group(1).strip()
            county = fuzzy_match_county(county_clean, NORMALIZED_COUNTY_MAP)
            if county:
                if DEBUG_COUNTY:
                    print(f"🎯 COUNTY CAPTION DETECTED: '{windowed_text.strip()}' → '{county}'")
                # Position (Phase 4g catalog bug #22): the 2-line window can
                # pull in a line that has nothing to do with the real
                # caption - confirmed on 2014_15/02 pages 107/176/213/278,
                # where a running page-number footer (e.g. '91', a bare
                # number at a fixed y-position near the page bottom) is
                # emitted FIRST in page.chars' content-stream order, ahead
                # of the actual top-of-page caption, becoming text_lines[0]
                # despite being nowhere near the top of the page visually.
                # Trusting that line's own top as "the caption's position"
                # made bug #22's table-vs-heading check think a normally-
                # ordered caption+table came AFTER the table, corrupting 4
                # counties' attribution. The literal word "county" is the
                # one thing every real caption match is anchored on (a
                # footer fragment never contains it), so prefer whichever
                # of the two windowed lines actually contains it over
                # blindly using the first line's position.
                match_top = top
                if 'county' not in line_text.lower() and next_top is not None and 'county' in next_line_text.lower():
                    match_top = next_top
                return (county, match_top) if return_position else county

        return (None, None) if return_position else None

    def extract_county_name(self, text: str) -> Optional[str]:
        """
        Extract county name from page text using improved logic from program.py

        Uses multiple patterns and fuzzy matching against official counties list
        """
        if not text:
            return None

        # Use module-level county patterns

        if DEBUG_COUNTY:
            print(f"🔍 EXTRACT_COUNTY_NAME: Processing text ({len(text)} chars)")
            print(f"   First 100 chars: '{text[:100]}...'")

        # Try each pattern
        for i, pattern in enumerate(COUNTY_PATTERNS):
            if DEBUG_COUNTY:
                print(f"   Pattern {i+1}: {pattern}")

            matches = re.finditer(pattern, text, re.IGNORECASE)
            match_count = 0
            for match in matches:
                match_count += 1
                if DEBUG_COUNTY:
                    print(f"     MATCH #{match_count}:")
                    print(f"       Full match: '{match.group(0)}'")
                    print(f"       Position: {match.start()}-{match.end()}")
                    print(f"       Groups: {match.groups()}")

                county_raw = match.group(1).strip()

                if DEBUG_COUNTY:
                    print(f"       Group 1 raw: '{match.group(1)}'")
                    print(f"       After strip(): '{county_raw}'")

                # Clean up common prefixes/suffixes
                county_before_clean = county_raw
                county_clean = re.sub(r'^(County\s+Government\s+of\s+|The\s+)', '', county_raw, flags=re.IGNORECASE)
                county_clean = re.sub(r'\s+(County|Government)$', '', county_clean, flags=re.IGNORECASE)

                if DEBUG_COUNTY:
                    print(f"       Before cleaning: '{county_before_clean}'")
                    print(f"       After cleaning: '{county_clean}'")

                # Skip obviously wrong matches
                if len(county_clean.split()) > 4:  # Too many words
                    if DEBUG_COUNTY:
                        print(f"     SKIP: Too many words ({len(county_clean.split())})")
                    continue
                if county_clean.lower() in ['the', 'county', 'government', 'budget', 'implementation']:
                    if DEBUG_COUNTY:
                        print(f"     SKIP: Invalid county name")
                    continue

                # Use fuzzy matching against official counties
                matched_county = fuzzy_match_county(county_clean, NORMALIZED_COUNTY_MAP)
                if matched_county:
                    if DEBUG_COUNTY:
                        print(f"     ✅ FUZZY MATCH: '{county_clean}' → '{matched_county}'")
                        print(f"     🎯 RETURNING: '{matched_county}'")
                    logging.debug(f"County extracted: '{county_raw}' → '{county_clean}' → '{matched_county}'")
                    return matched_county
                else:
                    if DEBUG_COUNTY:
                        print(f"     ❌ NO FUZZY MATCH for '{county_clean}'")

        if DEBUG_COUNTY:
            print(f"   🚨 NO PATTERNS MATCHED - returning None")

        # If no regex patterns match, return None (no fallback search)
        return None




    def is_continuation_table(self, table1: List[List[str]], table2: List[List[str]],
                             county1: str, county2: str) -> bool:
        """
        Determine if table2 is a continuation of table1 (same logical table split across pages)

        Criteria:
        1. Same county name
        2. Similar header structure
        3. No department overlap
        4. Table1 incomplete (no "Total"), Table2 complete (has "Total")
        """
        if not table1 or not table2:
            return False

        # Criteria 1: Must be same county
        if county1.lower() != county2.lower():
            if DEBUG_TABLE:
                logging.info(f"Different counties: {county1} vs {county2}")
            return False

        # Criteria 2: Similar header structure (same column count)
        if len(table1[0]) != len(table2[0]):
            if DEBUG_TABLE:
                logging.info(f"Different column counts: {len(table1[0])} vs {len(table2[0])}")
            return False

        # Expected: both should be department tables (allowing the same
        # phantom-column variation is_department_table_header() tolerates -
        # see DEPARTMENT_TABLE_COL_RANGE and Phase 4f bug class #1 in
        # TODO.md; process_department_table()'s subheader-relative mapping
        # handles the actual column positions once merged).
        if len(table1[0]) not in range(*DEPARTMENT_TABLE_COL_RANGE) or \
           len(table2[0]) not in range(*DEPARTMENT_TABLE_COL_RANGE):
            if DEBUG_TABLE:
                logging.info(f"Not standard department tables: {len(table1[0])} and {len(table2[0])} columns")
            return False

        # Criteria 3: Extract department names and check for overlap
        dept_names1 = self._extract_department_names(table1)
        dept_names2 = self._extract_department_names(table2)

        overlap = set(dept_names1) & set(dept_names2)
        if len(overlap) > 0:
            if DEBUG_TABLE:
                logging.info(f"Department overlap found: {overlap}")
            return False

        # Criteria 4: Table1 should be incomplete (no total row)
        has_total_table1 = self.has_total_row(table1)
        has_total_table2 = self.has_total_row(table2)

        # Table1 should NOT have total (incomplete table)
        if has_total_table1:
            if DEBUG_TABLE:
                logging.info("Table1 has 'Total' row - not a continuation pattern")
            return False

        # SIMPLIFIED LOGIC: All core criteria met = continuation
        # No size restrictions needed since we have proper total detection

        if DEBUG_TABLE:
            logging.info(f"Continuation confirmed: {len(dept_names1)} + {len(dept_names2)} departments, Table2 complete: {has_total_table2}")

        return True

    def _extract_department_names(self, table: List[List[str]]) -> List[str]:
        """
        Extract clean department names from table (helper for continuation detection)
        """
        dept_names = []

        # Skip header rows (first 2-3 rows typically)
        data_start = 0
        for i, row in enumerate(table[:4]):
            if row and self.is_likely_header_row(row):
                data_start = i + 1
            else:
                break

        # Extract department names from data rows
        for row in table[data_start:]:
            if row and row[0] and str(row[0]).strip():
                dept_name = str(row[0]).strip()
                # Clean and filter valid department names
                if (dept_name.lower() not in ['', 'department', 'rec', 'dev'] and
                    len(dept_name) > 2):
                    dept_names.append(dept_name)

        return dept_names

    def has_total_row(self, table: List[List[str]]) -> bool:
        """
        Detect if table has a total row (either text-based or numeric-only)

        Patterns:
        1. Text-based: First column contains "total", "sub-total", etc.
        2. Numeric-only: First column empty but row contains summary numbers

        Returns True if any total row is found
        """
        if not table:
            return False

        # Extract department names to check for text-based totals
        dept_names = self._extract_department_names(table)
        has_text_total = any('total' in dept.lower() for dept in dept_names)

        if has_text_total:
            if DEBUG_TABLE:
                logging.info("Found text-based total row")
            return True

        # Check for numeric-only total rows
        # Look for rows with empty/minimal first column but numeric data
        data_start = 0
        for i, row in enumerate(table[:4]):
            if row and self.is_likely_header_row(row):
                data_start = i + 1
            else:
                break

        # Check rows after headers
        for row in table[data_start:]:
            if not row or len(row) < 4:
                continue

            first_col = str(row[0]).strip() if row[0] else ""

            # Potential numeric total: empty/short first column
            if len(first_col) <= 2:  # Empty or very short (like "")

                # Check if row contains numeric data (potential totals)
                numeric_count = 0
                for cell in row[1:6]:  # Check first few data columns
                    if cell:
                        cell_str = str(cell).replace(',', '').replace('-', '0').strip()
                        # Check if it looks like a number (including decimals)
                        if cell_str.replace('.', '').isdigit() and len(cell_str) > 2:
                            numeric_count += 1

                # If row has multiple numeric values, likely a total row
                if numeric_count >= 3:  # At least 3 numeric columns
                    if DEBUG_TABLE:
                        logging.info(f"Found numeric-only total row: {row[:4]}")
                    return True

        return False

    def find_total_row(self, table: List[List[str]]) -> Optional[List[str]]:
        """
        Locate the raw Total row within a department table (text-based or
        numeric-only), for cross-validation against the summed department rows.
        Returns the row, or None if no total row is found.
        """
        if not table:
            return None

        data_start = 0
        for i, row in enumerate(table[:4]):
            if row and self.is_likely_header_row(row):
                data_start = i + 1
            else:
                break

        # Text-based total (first column contains "total")
        for row in table[data_start:]:
            if row and row[0] and 'total' in str(row[0]).strip().lower():
                return row

        # Numeric-only total (empty first column, several numeric fields)
        for row in table[data_start:]:
            if not row or len(row) < 4:
                continue

            first_col = str(row[0]).strip() if row[0] else ""
            if len(first_col) <= 2:
                numeric_count = 0
                for cell in row[1:6]:
                    if cell:
                        cell_str = str(cell).replace(',', '').replace('-', '0').strip()
                        if cell_str.replace('.', '').isdigit() and len(cell_str) > 2:
                            numeric_count += 1

                if numeric_count >= 3:
                    return row

        return None

    def validate_totals(self, dept_records: List[Dict], total_row: Optional[List[str]], unit_scale: float = 1.0) -> List[Dict]:
        """
        Cross-check summed department-level figures against the table's Total
        row. Only the additive columns (budget/exchequer/expenditure) are
        checked - the ratio/rate columns are percentages and don't sum.

        unit_scale must match whatever process_department_table applied to
        dept_records (see detect_unit_scale): the Total row is read fresh
        from the raw table here, in the table's original declared unit, so
        it needs the same scaling dept_records already got or every
        plain-Kshs. era (2024_25+) would spuriously fail this check by a
        factor of 1e6 - see TODO.md Phase 4b.

        Returns structured issue records (not just formatted strings) so
        callers can classify them against KNOWN_SOURCE_ISSUES.csv - see
        validate_department_data().
        """
        if not total_row or not dept_records:
            return []

        # (field name, column index in the raw table row)
        additive_fields = [
            ('budget_rec', 1), ('budget_dev', 2),
            ('exchequer_rec', 3), ('exchequer_dev', 4),
            ('expenditure_rec', 5), ('expenditure_dev', 6),
        ]

        county = dept_records[0]['county']
        issues = []

        for field, col_idx in additive_fields:
            if col_idx >= len(total_row):
                continue
            reported_total = clean_numeric(total_row[col_idx])
            if reported_total is None:
                continue
            reported_total *= unit_scale

            summed = sum(r[field] for r in dept_records if r.get(field) is not None)

            if reported_total == 0:
                continue
            relative_diff = abs(summed - reported_total) / abs(reported_total)
            if relative_diff > 0.02:  # 2% tolerance
                issues.append({
                    'county': county,
                    'department': '(TOTAL ROW)',
                    'field': field,
                    'mismatch_type': 'total_row_sum',
                    'calculated_or_summed': summed,
                    'reported': reported_total,
                    'message': (
                        f"{county}: {field} sum mismatch "
                        f"(departments sum: {summed:.1f}, reported total: {reported_total:.1f})"
                    ),
                })

        return issues

    def find_department_tables(self) -> List[Tuple[int, List[List[str]], str]]:
        """
        Find all department tables in the PDF with continuation merging

        Returns:
            List of (page_num, table_data, county_name) tuples for all 47 counties

        Process:
        1. Find all individual department tables
        2. Detect consecutive continuation pairs
        3. Merge continuation pairs into single logical tables
        4. Return merged results (47 tables instead of 62)
        """

        # Step 1: Find all individual department tables using sequential county detection
        raw_department_tables = []
        tables_by_page: Dict[int, List[List[List[str]]]] = {}

        with pdfplumber.open(self.pdf_path) as pdf:
            current_county = None  # Track county state sequentially

            for page_num in range(len(pdf.pages)):
                page = pdf.pages[page_num]

                # Sequential county detection: Look for county headings.
                # include_position/return_position=True (Phase 4g catalog
                # bug #22) so a table found further down can be checked
                # against the heading's own vertical position on this page.
                text_lines = self.extract_text_with_font_sizes(page, include_position=True)
                prior_county = current_county  # county in force before this page's heading, if any
                new_county, heading_top = self.detect_county_heading(text_lines, return_position=True)
                if new_county:
                    current_county = new_county
                    if DEBUG_COUNTY:
                        print(f"📄 Page {page_num + 1}: County changed to '{current_county}'")

                # Department table detection - find_tables() instead of the
                # equivalent extract_tables() so each table's own bbox is
                # available (extract_tables() is exactly
                # [t.extract() for t in find_tables()] internally, so table
                # content is unaffected).
                table_objs = page.find_tables()
                tables = [t.extract() for t in table_objs]
                tables_by_page[page_num] = tables

                for table_obj, table in zip(table_objs, tables):
                    # A genuine department table header can be as short as 2
                    # rows (main label row + Rec/Dev subheader row, zero data
                    # rows on this page) when the table's data is split onto
                    # the next page - see _recover_orphaned_continuation_fragments().
                    # The floor here only needs to match is_department_table_header()'s
                    # own minimum (len(table) < 2), not assume a data row is
                    # already present. Confirmed on 2016_17/04 (Busia).
                    if not table or len(table) < 2:
                        continue

                    # Check if this table has department headers (same logic as before)
                    if self.is_department_table_header(table):
                        # Position-aware attribution (Phase 4g catalog bug
                        # #22): a new heading was detected on THIS page, but
                        # a trailing continuation of the PREVIOUS county's
                        # table can still sit above it in reading order (its
                        # bbox top precedes the heading's own top) when both
                        # land on the same physical page - confirmed on
                        # 2017_18/03 page 42, where Baringo's own final 3
                        # departments + TOTAL row (bbox top ~84) sit above
                        # the "3.2 Bomet County" heading (top ~694). Without
                        # this check the whole page's tables get attributed
                        # to the newly-detected county regardless of order.
                        if new_county and heading_top is not None and table_obj.bbox[1] < heading_top:
                            table_county = prior_county
                        else:
                            table_county = current_county
                        logging.info(f"🏛️  Found department table on page {page_num + 1} for county: {table_county or 'Unknown'}")
                        raw_department_tables.append((page_num, table, table_county))

        if DEBUG_TABLE:
            logging.info(f"Step 1: Found {len(raw_department_tables)} raw department tables")

        # Step 1.5: recover headerless (or header-without-Rec/Dev-row) data
        # fragments of a table whose header and data rows landed in two
        # separate pdfplumber table objects across a page boundary - Phase 4g
        # bug class #3 in TODO.md. The data-only fragment never matches
        # is_department_table_header() (no Rec/Dev row of its own) so it
        # would otherwise never even become a merge candidate. Confirmed on
        # 2016_17/04 (Busia), 2020_21/04 (bungoma), 2021_22/01 (kakamega),
        # 2022_23/04 (Tana River).
        raw_department_tables = self._recover_orphaned_continuation_fragments(
            raw_department_tables, tables_by_page
        )

        # Step 2: Merge consecutive continuation pairs
        merged_tables = self._merge_consecutive_continuations(raw_department_tables)

        if DEBUG_TABLE:
            logging.info(f"Step 2: After merging continuations: {len(merged_tables)} final tables")

        return merged_tables

    def _recover_orphaned_continuation_fragments(
        self,
        raw_tables: List[Tuple[int, List[List[str]], str]],
        tables_by_page: Dict[int, List[List[List[str]]]],
    ) -> List[Tuple[int, List[List[str]], str]]:
        """
        Recover a department table's data-only continuation fragment when it
        landed in its own pdfplumber table object on the next page and never
        matched is_department_table_header() itself, so it never became a
        raw_department_tables entry for _merge_consecutive_continuations() to
        even consider (Phase 4f bug class #3, "page-split family").

        Root cause: the split always happens so the continuation page's table
        object is missing the Rec/Dev subheader row - either because it has
        no header row at all (bungoma 2020_21/04, Busia's own data page in
        2016_17/04), or because the column-label header row is repeated at
        the top of the continuation page but the Rec/Dev row that normally
        follows it is not (kakamega 2021_22/01, Tana River 2022_23/04) - so
        has_recurrent_development_structure() always fails and
        is_department_table_header() rejects it regardless of which variant.

        Only tried for a raw entry that itself lacks a Total row (i.e. looks
        incomplete) - the split table's header+partial-data fragment always
        precedes its data+Total fragment, never the reverse, in every
        confirmed instance. The candidate must independently fail
        is_department_table_header() (otherwise it's a genuinely distinct,
        already-recognized table - e.g. the next county's own table starting
        on that page - not an orphan) and must yield at least one real
        department name via _extract_department_names(), which already knows
        how to skip a leading header-like row (repeated or not) to find where
        the real data starts - reused here rather than duplicated.
        """
        if not raw_tables:
            return raw_tables

        augmented = list(raw_tables)
        claimed_ids = set()

        for page_num, table, county in raw_tables:
            if self.has_total_row(table):
                continue  # already complete, nothing missing on the next page

            for candidate in tables_by_page.get(page_num + 1, []):
                if not candidate or not candidate[0]:
                    continue
                if id(candidate) in claimed_ids:
                    continue
                if len(candidate[0]) not in range(*DEPARTMENT_TABLE_COL_RANGE):
                    continue
                if self.is_department_table_header(candidate):
                    continue  # a separately-recognized table, not an orphan

                dept_names = self._extract_department_names(candidate)
                if not dept_names:
                    continue

                claimed_ids.add(id(candidate))
                augmented.append((page_num + 1, candidate, county))
                if DEBUG_TABLE:
                    logging.info(
                        f"Recovered orphaned headerless continuation fragment "
                        f"on page {page_num + 2} for county: {county or 'Unknown'} "
                        f"({len(dept_names)} departments)"
                    )
                break  # at most one orphan fragment per split

        augmented.sort(key=lambda entry: entry[0])
        return augmented

    def _merge_consecutive_continuations(self, raw_tables: List[Tuple[int, List[List[str]], str]]) -> List[Tuple[int, List[List[str]], str]]:
        """
        Detect and merge consecutive continuation table pairs

        Keeps merging into the accumulated table for as long as the next
        raw table still looks like a continuation of it, instead of only
        ever looking one table ahead - a genuine 3+-page department table
        (Phase 4f bug class #7, e.g. tharaka nithi 2022_23/02 pages 512-514,
        homa bay/turkana/uasin gishu 2022_23/04, kilifi 2023_24/04 pages
        204-206) previously left every page past the second stranded as its
        own standalone table, causing either a silently-dropped department
        (if find_data_start_row() also misfired) or a validate_totals()
        false positive (the stranded fragment's tiny department subset
        checked against the whole table's real grand-total row).

        Returns list with continuation runs merged into single logical tables
        """
        if not raw_tables:
            return raw_tables

        merged_tables = []
        i = 0
        n = len(raw_tables)

        while i < n:
            start_page, merged_table, county = raw_tables[i]
            last_page = start_page
            j = i + 1

            while j < n:
                next_page, next_table, next_county = raw_tables[j]

                if not (next_page - last_page == 1 and  # Consecutive pages
                        self.is_continuation_table(merged_table, next_table, county or "", next_county or "")):
                    break

                merged_table = self.merge_consecutive_department_tables(merged_table, next_table)

                if DEBUG_TABLE:
                    logging.info(f"Merged continuation: {county} pages {start_page + 1}+{next_page + 1} → {len(merged_table)} rows")

                last_page = next_page
                j += 1

            merged_tables.append((start_page, merged_table, county))
            i = j

        return merged_tables

    def merge_consecutive_department_tables(self, table1: List[List[str]], table2: List[List[str]]) -> List[List[str]]:
        """
        Merge two consecutive department tables that are splits of the same logical table

        Strategy:
        1. Keep headers from table1 (preserve structure)
        2. Extract data rows from both tables (skip headers)
        3. Concatenate data rows
        4. Return: headers + merged_data_rows
        """
        if not table1 or not table2:
            logging.warning("Cannot merge: one or both tables are empty")
            return table1 or table2 or []

        if DEBUG_TABLE:
            logging.info(f"Merging consecutive tables: {len(table1)}×{len(table1[0]) if table1 else 0} + {len(table2)}×{len(table2[0]) if table2 else 0}")

        # Step 1: Extract headers from table1 (usually first 2-3 rows)
        headers = []
        data1_start = 0

        for i, row in enumerate(table1):
            if row and self.is_likely_header_row(row):
                headers.append(row)
                data1_start = i + 1
            else:
                break

        # Ensure we have at least basic headers
        if not headers:
            headers = table1[:2] if len(table1) >= 2 else table1[:1]
            data1_start = len(headers)

        if DEBUG_TABLE:
            logging.info(f"Headers extracted: {len(headers)} rows, data starts at row {data1_start}")

        # Step 2: Extract data rows from table1 (after headers)
        data_rows1 = table1[data1_start:] if data1_start < len(table1) else []

        # Step 3: Extract data rows from table2 (skip its headers)
        data2_start = 0
        for i, row in enumerate(table2):
            if row and self.is_likely_header_row(row):
                data2_start = i + 1
            else:
                break

        data_rows2 = table2[data2_start:] if data2_start < len(table2) else []

        if DEBUG_TABLE:
            logging.info(f"Data rows: table1={len(data_rows1)}, table2={len(data_rows2)}")

        # Step 4: Combine headers + all data rows
        merged_table = headers + data_rows1 + data_rows2

        if DEBUG_TABLE:
            logging.info(f"Merged result: {len(merged_table)} total rows")

        return merged_table

    def process_department_table(self, table_data: List[List[str]], county_name: str) -> List[Dict]:
        """
        Process a single department table into structured data
        """
        if not table_data or len(table_data) < 3:
            return []

        logging.debug(f"Processing table with {len(table_data)} rows, {len(table_data[0]) if table_data else 0} columns")

        # Detect this table's declared monetary unit and the scale factor
        # needed to normalize it to Kshs. Million (see detect_unit_scale).
        unit_scale = detect_unit_scale(table_data)
        if unit_scale != 1.0:
            logging.info(f"Table declares plain Kshs. (not Kshs. Million) - scaling monetary columns by {unit_scale}")

        # Find where actual data starts (skip all header rows)
        data_start_row = self.find_data_start_row(table_data)
        logging.debug(f"Data starts at row {data_start_row}")

        if data_start_row >= len(table_data):
            logging.warning("No data rows found after headers")
            return []

        # Get data rows
        data_rows = table_data[data_start_row:]
        logging.debug(f"Processing: {len(data_rows)} department rows")

        # Map each Rec/Dev metric field to its real column index. Defaults to
        # the standard 11-column fixed layout unless the subheader reveals
        # phantom columns shifting things around (_build_rec_dev_column_map())
        # or the table is genuinely missing a metric pair or half-pair
        # (_build_partial_rec_dev_column_map(), Phase 4f bug #6) - in the
        # latter case field_idx may not have all 10 canonical keys, so every
        # lookup below must go through .get() rather than direct indexing.
        field_idx = (
            self._build_rec_dev_column_map(table_data)
            or self._build_partial_rec_dev_column_map(table_data)
            or {
                'budget_rec': 1, 'budget_dev': 2,
                'exchequer_rec': 3, 'exchequer_dev': 4,
                'expenditure_rec': 5, 'expenditure_dev': 6,
                'expenditure_to_exchequer_rec': 7, 'expenditure_to_exchequer_dev': 8,
                'absorption_rate_rec': 9, 'absorption_rate_dev': 10,
            }
        )
        required_col_count = max(field_idx.values()) + 1

        processed_data = []

        for i, row in enumerate(data_rows):
            if row:
                row = repair_glued_numeric_cells(row)
            logging.debug(f"Processing row {i}: {row[:3]}...")  # Show first 3 columns

            if not row or len(row) < required_col_count:
                logging.debug(f"Skipping row {i}: insufficient columns ({len(row)})")
                continue

            department_name = str(row[0]).strip() if row[0] else ""

            # Skip totals and empty rows. Substring match (not exact) because
            # total rows are labeled inconsistently across counties/years:
            # 'Total', 'TOTAL', 'Sub-Total', 'Grand Total' have all been seen.
            # An exact-match check let 'Grand Total' rows through as phantom
            # department records, doubling that county's summed totals.
            if not department_name or 'total' in department_name.lower():
                logging.debug(f"Skipping row {i}: empty or total row")
                continue

            # Clean department name
            department_name = self.clean_department_name(department_name)

            # A partial mapping (Phase 4f bug #6: a genuinely-shorter table
            # missing a whole metric pair or half-pair) may not have every
            # canonical key - .get() reads as a genuinely-absent-from-source
            # column, not a parse failure, so it becomes None rather than
            # raising a KeyError that would abort the whole table.
            def field_value(key):
                idx = field_idx.get(key)
                return row[idx] if idx is not None else None

            try:
                # Monetary columns only - expenditure_to_exchequer and
                # absorption_rate are ratios/percentages, not amounts, so
                # they're unaffected by the unit and must not be scaled.
                budget_rec = clean_numeric(field_value('budget_rec'))
                budget_dev = clean_numeric(field_value('budget_dev'))
                exchequer_rec = clean_numeric(field_value('exchequer_rec'))
                exchequer_dev = clean_numeric(field_value('exchequer_dev'))
                expenditure_rec = clean_numeric(field_value('expenditure_rec'))
                expenditure_dev = clean_numeric(field_value('expenditure_dev'))

                if unit_scale != 1.0:
                    budget_rec = budget_rec * unit_scale if budget_rec is not None else None
                    budget_dev = budget_dev * unit_scale if budget_dev is not None else None
                    exchequer_rec = exchequer_rec * unit_scale if exchequer_rec is not None else None
                    exchequer_dev = exchequer_dev * unit_scale if exchequer_dev is not None else None
                    expenditure_rec = expenditure_rec * unit_scale if expenditure_rec is not None else None
                    expenditure_dev = expenditure_dev * unit_scale if expenditure_dev is not None else None

                dept_record = {
                    'county': county_name or 'unknown',
                    'year': self.year,
                    'quarter': self.quarter,
                    'department': department_name,
                    'budget_rec': budget_rec,
                    'budget_dev': budget_dev,
                    'exchequer_rec': exchequer_rec,
                    'exchequer_dev': exchequer_dev,
                    'expenditure_rec': expenditure_rec,
                    'expenditure_dev': expenditure_dev,
                    'expenditure_to_exchequer_rec': clean_numeric(field_value('expenditure_to_exchequer_rec')),
                    'expenditure_to_exchequer_dev': clean_numeric(field_value('expenditure_to_exchequer_dev')),
                    'absorption_rate_rec': clean_numeric(field_value('absorption_rate_rec')),
                    'absorption_rate_dev': clean_numeric(field_value('absorption_rate_dev'))
                }

                processed_data.append(dept_record)
                logging.debug(f"Successfully processed: {department_name}")

            except (ValueError, IndexError) as e:
                logging.warning(f"Error processing row {i} for {department_name}: {e}")
                logging.debug(f"Row data: {row}")
                continue

        return processed_data

    def clean_department_name(self, name: str) -> str:
        """Clean and standardize department names"""
        if not name:
            return ""

        # Basic cleaning
        cleaned = re.sub(r'\s+', ' ', name.strip())
        cleaned = re.sub(r'[^\w\s&,-]', ' ', cleaned)  # Remove special chars except &,-
        cleaned = ' '.join(cleaned.split())  # Normalize spaces

        # Rejoin words broken across a line-wrap with a hyphen (e.g. "Devel-
        # opment" -> "Development"). Must run before the per-word title-case
        # below, which would otherwise capitalize each fragment separately
        # (e.g. "Devel-" + "Opment"). See dehyphenate().
        cleaned = dehyphenate(cleaned)

        # Title case with proper handling of acronyms
        words = cleaned.split()
        title_words = []

        for word in words:
            if word.upper() in ['ICT', 'PSB', 'CPSB', 'MCA']:
                title_words.append(word.upper())
            elif word.lower() in ['and', 'or', 'of', 'the', 'to', '&']:
                title_words.append(word.lower())
            else:
                title_words.append(word.title())

        return ' '.join(title_words)

    def validate_department_data(self, data: List[Dict], total_row_issues: Optional[List[Dict]] = None) -> Dict:
        """
        Validate extracted department data using absorption rates, expenditure
        ratios, and (if provided) department-sum-vs-total-row cross-checks.

        Every mismatch is classified as "known" (already root-caused as a
        source-data error in KNOWN_SOURCE_ISSUES.csv for this year/quarter -
        see Phase 1 of TODO.md) or "new" (needs investigation), so future
        runs on new PDFs surface only what's actually unexplained.
        """
        total_row_issues = total_row_issues or []

        issues: List[Dict] = list(total_row_issues)

        for record in data:
            county = record['county']
            dept = record['department']

            # Validate absorption rates (calculated vs reported)
            for budget_type in ['rec', 'dev']:
                budget = record.get(f'budget_{budget_type}')
                expenditure = record.get(f'expenditure_{budget_type}')
                reported_rate = record.get(f'absorption_rate_{budget_type}')

                if budget and expenditure and reported_rate:
                    calculated_rate = (expenditure / budget) * 100
                    # Tolerance is the larger of 1.0 percentage point or 2% of
                    # the reported value. A fixed 1.0pp tolerance falsely
                    # flags counties whose ratios run into the hundreds or
                    # thousands of percent (e.g. reported 5785.4% vs
                    # calculated 5700.0%, a 1.5% relative difference from
                    # ordinary rounding in the underlying budget figures, but
                    # an 85pp absolute difference).
                    tolerance = max(1.0, 0.02 * abs(reported_rate))
                    if abs(calculated_rate - reported_rate) > tolerance:
                        field = f'absorption_rate_{budget_type}'
                        issues.append({
                            'county': county,
                            'department': dept,
                            'field': field,
                            'mismatch_type': 'absorption_rate',
                            'calculated_or_summed': calculated_rate,
                            'reported': reported_rate,
                            'message': (
                                f"{county}-{dept}: {budget_type} absorption rate mismatch "
                                f"(calculated: {calculated_rate:.1f}%, reported: {reported_rate:.1f}%)"
                            ),
                        })

            # Validate expenditure to exchequer ratios
            for budget_type in ['rec', 'dev']:
                exchequer = record.get(f'exchequer_{budget_type}')
                expenditure = record.get(f'expenditure_{budget_type}')
                reported_ratio = record.get(f'expenditure_to_exchequer_{budget_type}')

                if exchequer and expenditure and reported_ratio and exchequer > 0:
                    calculated_ratio = (expenditure / exchequer) * 100
                    # Same relative-or-1pp tolerance as the absorption check
                    # above, for the same reason (ratios here also run into
                    # the hundreds/thousands of percent for some counties).
                    tolerance = max(1.0, 0.02 * abs(reported_ratio))
                    if abs(calculated_ratio - reported_ratio) > tolerance:
                        field = f'expenditure_to_exchequer_{budget_type}'
                        issues.append({
                            'county': county,
                            'department': dept,
                            'field': field,
                            'mismatch_type': 'expenditure_ratio',
                            'calculated_or_summed': calculated_ratio,
                            'reported': reported_ratio,
                            'message': (
                                f"{county}-{dept}: {budget_type} expenditure ratio mismatch "
                                f"(calculated: {calculated_ratio:.1f}%, reported: {reported_ratio:.1f}%)"
                            ),
                        })

        known_keys = _load_known_issue_keys(self.year, self.quarter)
        known_issues, new_issues = [], []
        for issue in issues:
            key = (issue['county'].strip().lower(), issue['department'].strip(), issue['field'].strip())
            (known_issues if key in known_keys else new_issues).append(issue)

        absorption_rate_mismatches = sum(1 for i in issues if i['mismatch_type'] == 'absorption_rate')
        expenditure_ratio_mismatches = sum(1 for i in issues if i['mismatch_type'] == 'expenditure_ratio')

        return {
            'total_records': len(data),
            'counties_processed': len(set(d['county'] for d in data)),
            'departments_found': len(set(d['department'] for d in data)),
            'absorption_rate_mismatches': absorption_rate_mismatches,
            'expenditure_ratio_mismatches': expenditure_ratio_mismatches,
            'total_row_mismatches': len(total_row_issues),
            'known_issue_count': len(known_issues),
            'new_issue_count': len(new_issues),
            'data_quality_issues': [i['message'] for i in issues],
            'new_data_quality_issues': [i['message'] for i in new_issues],
        }

    def extract_all_departments(self) -> pd.DataFrame:
        """
        Extract all department data from the PDF
        """
        logging.info(f"Processing {self.pdf_path} for {self.year} Q{self.quarter}")

        # Find all department tables
        department_tables = self.find_department_tables()

        if not department_tables:
            logging.warning("No department tables found!")
            return pd.DataFrame()

        # Process each table
        all_department_data = []
        all_total_row_issues = []
        for page_num, table_data, county_name in department_tables:
            logging.info(f"Processing department table on page {page_num + 1} for {county_name}")
            dept_records = self.process_department_table(table_data, county_name)
            all_department_data.extend(dept_records)

            total_row = self.find_total_row(table_data)
            unit_scale = detect_unit_scale(table_data)
            all_total_row_issues.extend(self.validate_totals(dept_records, total_row, unit_scale))

        if not all_department_data:
            logging.warning("No department data extracted!")
            return pd.DataFrame()

        # Create DataFrame
        df = pd.DataFrame(all_department_data)

        # Validate data
        validation_results = self.validate_department_data(all_department_data, all_total_row_issues)

        # Log validation results
        logging.info(f"✅ Validation Results:")
        logging.info(f"   Total records: {validation_results['total_records']}")
        logging.info(f"   Counties: {validation_results['counties_processed']}")
        logging.info(f"   Departments: {validation_results['departments_found']}")
        logging.info(f"   Absorption rate mismatches: {validation_results['absorption_rate_mismatches']}")
        logging.info(f"   Expenditure ratio mismatches: {validation_results['expenditure_ratio_mismatches']}")
        logging.info(f"   Total row mismatches: {validation_results['total_row_mismatches']}")
        logging.info(f"   Known issues (see KNOWN_SOURCE_ISSUES.csv): {validation_results['known_issue_count']}")
        logging.info(f"   New issues (need investigation): {validation_results['new_issue_count']}")

        if validation_results['new_data_quality_issues']:
            logging.warning("New (unexplained) data quality issues found:")
            for issue in validation_results['new_data_quality_issues'][:5]:  # Show first 5
                logging.warning(f"   {issue}")

        return df


def process_multiple_pdfs(pdf_patterns: List[str], output_file: str = "department/department_data.csv"):
    """
    Process multiple PDFs and create consolidated department dataset
    """
    all_data = []

    for pdf_pattern in pdf_patterns:
        pdf_files = list(Path('.').glob(pdf_pattern))

        for pdf_file in pdf_files:
            try:
                # Extract year and quarter from filename
                match = re.search(r'(\d{4}_\d{2})_(\d{2})_county', str(pdf_file))
                if not match:
                    logging.warning(f"Cannot parse year/quarter from {pdf_file}")
                    continue

                year, quarter = match.groups()

                # Extract department data
                extractor = DepartmentExtractor(str(pdf_file), year, quarter)
                df = extractor.extract_all_departments()

                if not df.empty:
                    all_data.append(df)
                    logging.info(f"✅ Processed {pdf_file}: {len(df)} department records")
                else:
                    logging.warning(f"❌ No data extracted from {pdf_file}")

            except Exception as e:
                logging.error(f"Error processing {pdf_file}: {e}")
                continue

    if not all_data:
        logging.error("No data extracted from any PDFs!")
        return

    # Consolidate all data
    consolidated_df = pd.concat(all_data, ignore_index=True)

    # Save consolidated data
    output_path = Path(output_file)
    output_path.parent.mkdir(exist_ok=True)
    consolidated_df.to_csv(output_path, index=False)

    logging.info(f"🎉 Consolidated dataset saved: {output_file}")
    logging.info(f"   Total records: {len(consolidated_df)}")
    logging.info(f"   Counties: {consolidated_df['county'].nunique()}")
    logging.info(f"   Years: {sorted(consolidated_df['year'].unique())}")
    logging.info(f"   Quarters: {sorted(consolidated_df['quarter'].unique())}")
    logging.info(f"   Departments: {consolidated_df['department'].nunique()}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description="Extract department data from OCOB PDFs")
    parser.add_argument("--year", help="Financial year (e.g., 2020_21)")
    parser.add_argument("--quarter", help="Quarter (e.g., 03)")
    parser.add_argument("--all", action="store_true", help="Process all available PDFs")
    parser.add_argument("--output", default="department/department_data.csv", help="Output CSV file")

    args = parser.parse_args()

    if args.all:
        # Process all available county PDFs
        pdf_patterns = [
            "*/*/county/*_county.pdf",  # All county PDFs
        ]
        process_multiple_pdfs(pdf_patterns, args.output)

    elif args.year and args.quarter:
        # Process specific year/quarter
        pdf_pattern = f"{args.year}/{args.quarter}/county/{args.year}_{args.quarter}_county.pdf"
        pdf_files = list(Path('.').glob(pdf_pattern))

        if pdf_files:
            process_multiple_pdfs([pdf_pattern], args.output)
        else:
            logging.error(f"No PDF found matching pattern: {pdf_pattern}")

    else:
        # Test with single PDF
        test_pdf = "./2020_21/03/county/2020_21_03_county.pdf"
        if Path(test_pdf).exists():
            extractor = DepartmentExtractor(test_pdf, "2020_21", "03")
            df = extractor.extract_all_departments()

            if not df.empty:
                output_file = "department/test_department_data.csv"
                df.to_csv(output_file, index=False)
                logging.info(f"Test extraction complete: {output_file}")
            else:
                logging.error("Test extraction failed - no data found")
        else:
            logging.error(f"Test PDF not found: {test_pdf}")
            parser.print_help()