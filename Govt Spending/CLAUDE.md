# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

This is a data extraction pipeline for processing Kenyan government spending data from Office of the Controller of Budget (OCOB) quarterly reports. The system extracts financial data from PDF reports, converts them to structured CSV files, and performs semantic analysis to identify health-related spending.

## Architecture

The codebase follows a two-stage pipeline:

### Stage 1: PDF to CSV Extraction (`program.py`)
- **Sequential Processing**: Processes PDF elements (text + tables) in document order for accurate county boundary detection
- **Title-Bounded Sections**: Uses county headings and "Recommendations" sections as definitive start/end markers
- **Multi-page Table Support**: Handles programme tables that span multiple pages within county sections
- **Fuzzy Matching**: Normalizes county names against official 47 counties list using similarity threshold
- **Cross-Quarter Compatibility**: Handles different PDF formats (Q2 2023_24 patterns, etc.)
- **Outputs**: Structured CSV files at `program/{year}/{quarter}/county/{county}_programme_table.csv`

### Stage 2: Health Data Analysis (`baringo_scraping.py`)
- Main driver for health spending analysis using hybrid classification approach
- Combines keyword screening, semantic similarity (sentence-transformers), and contextual analysis
- Validates subtotals against calculated values to ensure data integrity
- Uses HealthBudgetAnalyzer class for comprehensive health spending extraction

## Key Data Flow

```
PDF Reports → program.py → CSV Files → baringo_scraping.py → Health Budget Excel Report
```

### Data Processing Pipeline

```
┌─────────────────┐    ┌─────────────────┐    ┌─────────────────┐    ┌─────────────────┐
│   PDF Reports   │───►│   program.py    │───►│   CSV Files     │───►│ baringo_scraping│
│    (Source)     │    │  (Extraction)   │    │   (Interim)     │    │    (Analysis)   │
│ 47 Counties x   │    │                 │    │ 47 Counties x   │    │ Health Budget   │
│ 4 Quarters x    │    │ • TOC Parsing   │    │ 4 Quarters x    │    │ Classification  │
│ Multiple Years  │    │ • Table Extract │    │ Multiple Years  │    │ & Validation    │
│                 │    │ • Fuzzy Match   │    │ = 1,100+ files  │    │                 │
└─────────────────┘    └─────────────────┘    └─────────────────┘    └─────────────────┘
```

### Stage 1: Sequential PDF Processing Architecture

#### Document Structure Understanding
Each PDF contains:
- **Table of Contents**: Maps counties to table locations
- **County Sections**: Title-bounded sections for all 47 counties
- **Programme Tables**: Budget vs actual expenditure by programme/sub-programme
- **Section Markers**: "Key Observations and Recommendations" end each county

#### Sequential Processing Flow
```
┌─────────────────────────────────────────────────────────────────────────────────┐
│ SEQUENTIAL ELEMENT PROCESSING (by Y-position, top to bottom)                    │
├─────────────────────────────────────────────────────────────────────────────────┤
│ 1. Extract & Sort Elements: text_lines + tables → sorted by Y-position          │
│ 2. Process in Document Order:                                                   │
│    • County Title (font_size >= 10) → START new county section                  │
│    • Programme Tables → Assign to current_county                                │
│    • "Recommendations" section → END county section                             │
│ 3. Multi-page Continuity: headers_match() preserves table spans                 │
│ 4. Buffer Management: finalize_buffer() merges tables per county                │
└─────────────────────────────────────────────────────────────────────────────────┘
```

#### Key Advantages of Sequential Processing
- **✅ No Spatial Validation**: Eliminates Y-coordinate geometry dependencies
- **✅ Document Order Processing**: Trust PDF structure over position heuristics  
- **✅ Clear Section Boundaries**: County titles and recommendations provide definitive markers
- **✅ Cross-County Data Integrity**: Prevents table misattribution (Kakamega-Kajiado fix)
- **✅ Multi-page Table Support**: Preserves table continuity within county sections

### Stage 2: Health Classification Methods

```
┌─────────────────┐  ┌─────────────────┐  ┌─────────────────┐  ┌─────────────────┐
│ Keyword         │  │ Semantic        │  │ Contextual      │  │ Hybrid          │
│ Screening       │─►│ Similarity      │─►│ Analysis        │─►│ Classification  │
│                 │  │ (Transformers)  │  │                 │  │ + Validation    │
└─────────────────┘  └─────────────────┘  └─────────────────┘  └─────────────────┘
```

## Commands

### Extract Programme Data from PDFs
```bash
# Process specific year and quarter
python program.py --year 2022 --quarter 4

# Process all available PDFs
python program.py --all

# Process a range
python program.py --year 2020 --quarter 2 --end-year 2021 --end-quarter 3
```

### Analyze Health Spending Data
```bash
# Process all available health data (primary command)
python baringo_scraping.py

# Process specific years/quarters/counties
python baringo_scraping.py --years 2019_20 2020_21 --quarters 01 02 --counties baringo nakuru

# Specify output file
python baringo_scraping.py --output "custom_health_analysis.xlsx"
```

### File Management Best Practices
```bash
# Avoid creating junk files - use organized output locations
python baringo_scraping.py --output "old_analysis_files/experiment_2025_01_14.xlsx"

# For temporary testing, create in the archive directory
python baringo_scraping.py --counties test_county --output "old_analysis_files/test_run.xlsx"

# Production analysis should use the default location
python baringo_scraping.py  # Creates program/health_budget_analysis.xlsx
```

## Directory Structure

```
├── program/                    # Extracted CSV files
│   ├── 2019_20/01/county/     # Financial year 2019-20, Q1, county data
│   │   ├── baringo_programme_table.csv
│   │   ├── bomet_programme_table.csv
│   │   └── ... (47 counties)
│   ├── health_budget_analysis.xlsx  # Current production analysis
│   └── .../                   # Other years/quarters
├── old_analysis_files/        # Archive directory for experimental/temporary analysis
├── 2019_20/                   # Source PDF files by financial year
│   ├── 01/county/             # Quarter folders
│   └── .../
├── jan2025/                   # Latest quarterly extracts
├── sep2024/                   # Previous quarterly extracts
└── baringo_scraping.py        # Main health analysis driver
```

## PDF Structure and Data Organization

The source PDFs follow this structure:
- **Filename format**: `{year}_{yy}_{qq}_county.pdf` (e.g., `2019_20_01_county.pdf`)
- **Content**: Each PDF contains budget execution tables for all 47 counties
- **Table types**: Programme budgets, departmental budgets, and specialized health programme data
- **Organization**: County-by-county with table of contents for navigation

The extracted CSVs maintain this hierarchy:
- **Standard columns**: Programme, Sub-Programme, Approved Budget, Actual Payments
- **Format Evolution**: 2019-2022 uses simple 2-column budgets; 2023_24+ uses Recurrent/Development split (6 columns)
- **One file per county per quarter**: Enables granular analysis
- **Preserved metadata**: Year, quarter, and county information maintained

## Key Dependencies

- `pdfplumber` - PDF table extraction with handling for complex layouts
- `sentence-transformers` - Semantic analysis using 'all-MiniLM-L6-v2' model
- `fuzzywuzzy` - County name matching against official list
- `pandas` - Data manipulation and analysis
- `openpyxl` - Excel export functionality

## Health Analysis Methodology

The HealthBudgetAnalyzer uses a multi-step approach:

1. **Keyword Screening**: Identifies obvious health/non-health terms
2. **Contextual Analysis**: Examines programme structure and boundaries  
3. **Semantic Similarity**: Uses embeddings to classify uncertain cases
4. **Subtotal Validation**: Verifies data integrity by comparing reported vs calculated totals
5. **Hybrid Classification**: Combines all methods for robust health spending identification

## Data Schema

### CSV Schema Evolution

**Simple Format (2019_20 - 2022_23):**
- `programme` - Main programme/department name
- `sub_programme` - Sub-programme or line item description
- `approved_budget` - Approved budget amount (Kshs)
- `actual_payments` - Actual expenditure (Kshs)

**Recurrent/Development Format (2023_24+):**
- `programme` - Main programme/department name
- `sub_programme` - Sub-programme or line item description
- `approved_estimates_rec` - Approved recurrent budget (Kshs)
- `approved_estimates_dev` - Approved development budget (Kshs)
- `actual_expenditure_rec` - Actual recurrent expenditure (Kshs)
- `actual_expenditure_dev` - Actual development expenditure (Kshs)
- **Combined totals**: System automatically sums Rec + Dev for analysis

### Enhanced Schema in Health Analysis:
- Adds metadata: `county`, `year`, `quarter`
- Classification details: `method`, `confidence`, `validation_status`
- Data quality flags: completeness indicators and validation results
- **Format-agnostic processing**: Works with both simple and Rec/Dev formats

## Testing Framework

Comprehensive regression testing ensures code changes don't break existing functionality.

### Test program.py CSV Extraction
```bash
# Run CSV extraction tests
python test_program.py

# Add verified baseline line counts
python add_baseline.py --year 2019_20 --quarter 01 --county baringo --lines 134

# Discover existing CSV line counts
python add_baseline.py --discover
```

### Test baringo_scraping.py Health Analysis
```bash
# Run health analysis regression tests
python test_baringo_scraping.py

# Add verified health records baselines
python add_baseline.py --year 2019_20 --quarter 01 --county baringo --health-records 9

# Discover all health records counts (runs analysis on each file)
python add_baseline.py --discover --health-records
```

### Pre-commit Hooks
```bash
# Install pre-commit (optional)
pip install pre-commit
pre-commit install

# Tests run automatically on git commit when program.py or baringo_scraping.py changes
```

### Test Structure
- **`test_program.py`**: Validates CSV line counts match expected baselines
- **`test_baringo_scraping.py`**: Validates health records counts and Excel export structure
- **`add_baseline.py`**: Helper to add verified baselines for both CSV lines and health records  
- **`.pre-commit-config.yaml`**: Runs both test suites automatically on code changes

### Health Analysis Testing Features
- **Health records count validation**: Per county/year/quarter combinations using direct function calls
- **Excel export structure testing**: Validates 6-sheet output with proper columns (uses temporary files)
- **Multi-file aggregation testing**: Ensures additive data across quarters/counties works
- **Core functionality testing**: Verifies classification pipeline produces valid results
- **Classification logic protection**: Catches changes in semantic model or keyword classification without overwriting production files
- **Pre-commit safety**: Tests avoid modifying `program/health_budget_analysis.xlsx` during automated testing

## Testing/Debugging

Configure debug flags in `program.py`:
```python
TARGET_COUNTY = ["nakuru"]     # Focus on specific county
toc_debug = True               # Table of contents parsing
header_debug = True            # Table header matching  
match_line_debug = True        # County name matching
```

Enable detailed logging in `baringo_scraping.py`:
```python
# In HealthBudgetAnalyzer.__init__()
self.debug_semantic = True
self.debug_contextual = True  
self.debug_check_health_context_ahead = True
```

## Important Notes

- The 47 counties are hardcoded and validated using fuzzy matching
- Health analysis requires internet connection on first run to download the transformer model
- Subtotal validation ensures data integrity before aggregation
- CSV column mapping uses semantic similarity to handle header variations
- Multi-file analysis automatically discovers available data files

---

# IMPLEMENTATION STATUS ✅ COMPLETE

**Status**: All phases completed (2025-09-02)  
**Current Status**: Production-ready system with sequential processing architecture

## Key Features Implemented
- **Sequential PDF Processing**: Document-order element processing eliminates spatial validation complexity
- **Title-Bounded County Sections**: Clear START/END markers using county headings and "Recommendations"
- **Multi-year Support**: Handles 2019_20 through 2024_25 (6 years) with robust column matching
- **Cross-County Data Integrity**: Prevents table misattribution (Kakamega-Kajiado issue resolved)
- **Multi-page Table Continuity**: Preserves table spans within county sections using header matching
- **Optimized Model Loading**: Semantic similarity model loaded once per multi-file analysis  
- **Empty File Handling**: Graceful skip of invalid/empty CSV files without crashes
- **Column Normalization**: Exact word matching with substring fallback handles all naming variations
- **Health Classification**: Contextual understanding (e.g., "LAN installation at hospital" = health infrastructure)
- **Subtotal Validation**: Cross-quarter compatibility with high validation rates

## Multi-Year Test Results (Baringo)
- **2019_20**: 9 health records, 4 perfect subtotal matches
- **2020_21**: 46 health records across 4 quarters, excellent validation  
- **2021_22**: 32 health records, strong subtotal validation
- **2022_23**: 22 health records, robust cross-quarter processing
- **2023_24**: 24 health records (Q2 empty file handled gracefully)
- **2024_25**: 18 health records, 6+ perfect subtotal matches per quarter

---

## Historical Issues (See GitHub Issues for Details)

- **Issue #1**: Health classification fixes - eliminated false positives from contextual analysis
- **Issue #2**: Subtotal validation - fixed case-sensitive detection and position logic
- **Issue #3**: Q2 2023_24 table extraction failure - added county government format patterns
- **Issue #4**: Spatial county boundary detection - prevented cross-county data contamination
- **Issue #5**: Sequential processing architecture - simplified to document-order processing
- **Issue #6**: Isiolo table position estimation - recovered 1.2B Kshs missing health data
- **Issue #7**: 4-category header matching - normalized hyphen spacing variations
- **Issue #8**: Elgeyo Marakwet sub-programme header - added space-separated format support
- **Issue #9**: Kericho hyphenated line breaks - enhanced header normalization with regex
- **Issue #10**: Headerless table continuation - added content-based detection for multi-page tables
- **Issue #11**: False county detection positives - implemented exact name matching
- **Issue #12**: Missing page 38 programme table - fixed 3-tier table positioning
- **Issue #13**: Baringo Q2 page 35 positioning - added multi-line header scoring

---

# SYSTEM STATUS ✅ PRODUCTION READY

**Current Status**: All major implementation phases completed (2025-09-24)
**Latest Enhancement**: 2024_25 Rec/Dev format detection fix with comprehensive debug logging
**Key Features**: 
- Sequential PDF processing with title-bounded county sections
- Hybrid health classification (keyword + semantic + contextual)
- Subtotal validation with reported vs calculated logic
- Multi-file aggregation with Excel export
- **Regression testing for both PDF extraction and health analysis**

**Testing Framework**:
- `test_program.py` validates CSV line counts per county/year/quarter
- `test_baringo_scraping.py` validates health records counts and Excel structure (safe design avoids overwriting production files)
- `add_baseline.py` supports both CSV lines and health records baselines
- Precommit hooks automatically test both `program.py` and `baringo_scraping.py` changes

**Major Issues Resolved**: ✅ Cross-county data contamination ✅ Q2 2023_24 extraction ✅ Isiolo health data recovery (1.2B Kshs) ✅ Universal header compatibility ✅ Space-separated header formats ✅ Headerless continuation tables ✅ False county detection positives ✅ Comprehensive regression testing framework ✅ **Rec/Dev budget format support (2023_24+)** ✅ **add_baseline.py year normalization fix** ✅ **Environment warnings suppression** ✅ **2024_25 Rec/Dev format detection**

**Ready for**: Production use with full regression protection for both PDF extraction and health spending analysis across all 47 counties and multiple years, including new recurrent/development budget formats

---

# PLANNED ENHANCEMENTS 📋

## Department Table Extraction Enhancement

**Objective**: Extract department-level budget tables to preserve original departmental attribution in health spending analysis

**Background**: Current system classifies health-related spending but loses original departmental context. For example, ICT department spending on hospital LAN installation gets classified as "Health Department" spending, obscuring the fact that it originates from the ICT budget.

**Table Types Available** (from TOC analysis):
- **Department Tables**: "Budget Allocation and Absorption Rate by Department" - shows department-level totals
- **Programme Tables**: "Budget Execution by Programmes and Sub-Programmes" - shows programme-level details (currently extracted)

**Proposed Implementation**:

### Phase 1: Department Table Extraction
- Extend `program.py` to extract department tables alongside programme tables
- Add department table detection using TOC patterns: `Table X.Y: [County] County, Budget Allocation and Absorption Rate by Department`
- Output department CSVs: `department/{year}/{quarter}/county/{county}_department_table.csv`

### Phase 2: Department-Programme Mapping
- Create mapping between departments and their programmes using document order/positioning
- Track which programmes belong to which departments within each county section
- Preserve this mapping metadata in programme CSV files

### Phase 3: Enhanced Health Analysis
- Modify `baringo_scraping.py` to include `original_department` field during classification
- Department summary grouped by actual departments instead of hardcoded "Health"
- Enable analysis like: "ICT Department: 50M health-related spending (hospital IT infrastructure)"

**Expected Output**:
```
Department Summary:
- Health Department: 1.9B (direct health services)
- ICT Department: 50M (hospital LAN, CIMES system)
- Finance Department: 200M (health administration)
- Public Services: 30M (health facility support)
```

**Benefits**:
- Preserves original government departmental structure
- Enables cross-departmental health spending analysis
- Maintains health classification while showing budget origins
- Supports better understanding of health ecosystem spending

**Status**: Planned - requires TOC analysis integration and department table extraction logic

---

# DATA QUALITY ISSUES

**Known Issue**: 2024_25 source PDFs contain misaligned health sub-programmes under non-health parent programmes (e.g., "Primary Health Care" under "Agricultural Services"). This may cause underreporting due to non-health keyword veto. Requires manual review and correction.

---