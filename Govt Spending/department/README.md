# Department Data Extraction

This directory contains the TDD implementation for extracting department budget data from Kenyan government PDF reports.

## Setup

1. **Activate virtual environment:**
   ```bash
   cd "/Users/alangat/Documents/GitHub/data-scraping/Govt Spending"
   source govt_spending/bin/activate
   ```

2. **Run all scripts from the `Govt Spending` directory** (not from inside
   `department/`) — every script's PDF path (e.g. `./2020_21/03/county/...`)
   is relative to `Govt Spending/`, where the year folders actually live.

## Main Scripts

### Extract Department Data
```bash
python department/extract_departments.py
```
- Main extraction script
- Processes the 2020_21 Q3 county PDF
- Extracts department tables for all 47 counties

### Run Tests
```bash
pytest department/ -m "not integration"   # fast, no real PDF needed (~1s)
pytest department/ -m integration         # slower, needs the real 2020_21 Q3 PDF
```
- `test_county_identification.py` was deleted (2026-09-17): it tested
  `extract_county_name()`/`COUNTY_PATTERNS`, which are dead code never
  called from the actual extraction path (`find_department_tables()` uses
  `detect_county_heading()` instead) — see `TODO.md`'s Resolved section.

### Audit All Counties
```bash
python debug_all_counties.py
```
- Comprehensive audit of all detected tables
- Shows which regex pattern each county matches
- Identifies problematic duplicates

## Key Features

- **County Detection**: Uses regex patterns with Unicode apostrophe support (\u2019)
- **Table Validation**: Identifies department tables vs other content
- **Continuation Handling**: Merges page-split tables
- **Debug Mode**: Toggle DEBUG_COUNTY = True for detailed tracing

## Expected Results

- **Target**: 47 tables (one per county)
- **Current**: 48 tables (investigating nandi & bomet duplicates)
- **Counties arranged alphabetically** in PDF

## Common Issues

- **Apostrophe handling**: Murang'a uses curly apostrophes (\u2019) not ASCII (')
- **Non-consecutive duplicates**: nandi (pages 196, 275), bomet (pages 47, 388)
- **Regex false positives**: Pattern matches need to be more restrictive

## Debug Process

1. Enable DEBUG_COUNTY = True for detailed extraction traces
2. Use debug_all_counties.py for comprehensive pattern analysis