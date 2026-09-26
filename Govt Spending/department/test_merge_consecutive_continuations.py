"""
Regression tests for Phase 4f bug class #7 ("merge-architecture gap") from
TODO.md, fixed in Phase 4g's sixth fix cycle.

Root cause: _merge_consecutive_continuations() only ever looked one table
ahead (a single skip_next lookahead), so a genuine 3+-page department table
had every page past the second stranded as its own standalone table. This
caused either a silently-dropped department (if find_data_start_row() also
misfired on the orphan's first row, as at tharaka nithi 2022_23/02) or a
validate_totals() false positive (the stranded fragment's tiny department
subset checked against the whole table's real grand-total row, as at
homa bay/turkana/uasin gishu 2022_23/04 and kilifi 2023_24/04).

Fixtures below are real table shapes pulled directly via a live pdfplumber
read of the cited pages in the corpus PDFs (not invented, not transcribed
from TODO.md prose).
"""

import pytest

from extract_departments import DepartmentExtractor


def make_extractor(placeholder_pdf_path):
    return DepartmentExtractor(placeholder_pdf_path, '2020_21', '03')


# --- Tharaka Nithi, 2022_23/02 (page.extract_tables() on pages index 511-513) --
# Page 1: 3 rows (header, subheader, 1 department) - genuinely incomplete,
# no Total row.
THARAKA_NITHI_PAGE1 = [
    ['Department', 'Budget Allocation (Kshs.\nMillion)', None, 'Exchequer Issues (Kshs.\nMillion)', None,
     'Expenditure (Kshs.\nMillion)', None, 'Expenditure\nto Exchequer\nIssues (%)', None, 'Absorption rate\n(%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['Office of\nGovernor and\nDeputy Gov-\nernor', '142.28', '-', '56.97', '-', '56.16', '-', '98.6', '-', '39.5', '-'],
]

# Page 2: 2 header rows + 14 departments - still incomplete, no Total row.
THARAKA_NITHI_PAGE2 = [
    ['Department', 'Budget Allocation (Kshs.\nMillion)', None, 'Exchequer Issues (Kshs.\nMillion)', None,
     'Expenditure (Kshs.\nMillion)', None, 'Expenditure\nto Exchequer\nIssues (%)', None, 'Absorption rate\n(%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['Roads,\nInfrastructure,\nPublic Works\nand ICT', '130.54', '455.61', '63.64', '86.69', '62.68', '86.69', '98.5', '100.0', '48.0', '19.0'],
    ['Health\nServices', '1,451.35', '100.38', '740.42', '20.72', '739.78', '20.72', '99.9', '100.0', '51.0', '20.6'],
    ['Lands,\nPhysical\nPlanning,\nUrban\nDevelopment,\nNatural\nResources', '57.68', '47.00', '25.74', '4.04', '25.10', '4.03', '97.5', '99.6', '43.5', '8.6'],
    ['Agriculture,\nCooperatives\nand Industry', '126.14', '469.68', '54.40', '60.45', '53.56', '60.43', '98.5', '100.0', '42.5', '12.9'],
    ['Public Service,\nUrban\nDevelopment\nand Disaster\nManagement', '122.84', '-', '61.35', '-', '61.04', '-', '99.5', '-', '49.7', '-'],
    ['Education and\nVocational\nTraining', '203.15', '45.11', '89.26', '3.52', '88.76', '3.52', '99.4', '100.0', '43.7', '7.8'],
    ['Trade and\nRevenue', '107.61', '-', '47.44', '-', '47.00', '-', '99.1', '-', '43.7', '-'],
    ['Finance and\nEconomic\nPlanning', '292.02', '263.77', '115.33', '-', '114.51', '-', '99.3', '-', '39.2', '-'],
    ['County\nAssembly', '485.00', '30.00', '187.57', '-', '187.40', '-', '99.9', '-', '38.6', '-'],
    ['Water Services\nand Irrigation', '51.20', '100.00', '21.11', '32.82', '20.47', '32.82', '97.0', '100.0', '40.0', '32.8'],
    ['County Public\nService Board', '25.33', '-', '8.44', '-', '7.71', '-', '91.3', '-', '30.4', '-'],
    ['Energy and\nHousing', '38.76', '81.00', '15.79', '-', '14.93', '-', '94.5', '-', '38.5', '-'],
    ['Public Health\nand Sanitation', '306.41', '153.30', '134.07', '-', '133.21', '-', '99.4', '-', '43.5', '-'],
    ['Youth, Sports,\nCulture and\nTourism', '45.83', '25.93', '17.77', '-', '17.65', '-', '99.3', '-', '38.5', '-'],
]

# Page 3: 2 header rows + 1 department + Total - the previously-orphaned
# fragment. Its lone real data row, "Livestock, Veterinary and Fisheries
# Development", also contains the substring "dev" (catalog bug #5, already
# fixed in fix cycle 4) - kept here to confirm the two fixes compose
# correctly rather than to re-test #5 itself.
THARAKA_NITHI_PAGE3 = [
    ['Department', 'Budget Allocation (Kshs.\nMillion)', None, 'Exchequer Issues (Kshs.\nMillion)', None,
     'Expenditure (Kshs.\nMillion)', None, 'Expenditure\nto Exchequer\nIssues (%)', None, 'Absorption rate\n(%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['Livestock,\nVeterinary\nand Fisheries\nDevelopment', '86.44', '45.63', '34.57', '1.56', '34.40', '1.56', '99.5', '100.0', '39.8', '3.4'],
    ['Total', '3,672.58', '1,817.40', '1,673.87', '209.80', '1,664.36', '209.76', '99.4', '100.0', '45.3', '11.5'],
]


def test_tharaka_nithi_three_page_table_fully_merged(placeholder_pdf_path):
    """Before this fix, only page 1 + page 2 merged (single lookahead);
    page 3 was left as its own standalone table, and its only data row was
    then separately erased by the (now-fixed) catalog bug #5. The merge
    step alone must now chain all 3 pages into a single logical table."""
    extractor = make_extractor(placeholder_pdf_path)
    raw_tables = [
        (511, THARAKA_NITHI_PAGE1, 'tharaka nithi'),
        (512, THARAKA_NITHI_PAGE2, 'tharaka nithi'),
        (513, THARAKA_NITHI_PAGE3, 'tharaka nithi'),
    ]

    merged = extractor._merge_consecutive_continuations(raw_tables)
    assert len(merged) == 1
    page, merged_table, county = merged[0]
    assert page == 511
    assert county == 'tharaka nithi'

    records = extractor.process_department_table(merged_table, 'tharaka nithi')
    assert len(records) == 16  # 1 + 14 + 1 departments, Total excluded
    dept_names = {r['department'] for r in records}
    assert 'Office of Governor and Deputy Governor' in dept_names
    assert 'Livestock, Veterinary and Fisheries Development' in dept_names


# --- Turkana, 2022_23/04 (page.extract_tables() on pages index 666-668) ----
TURKANA_PAGE1 = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None, 'Exchequer Issues\n(Kshs. Million)', None,
     'Expenditure\n(Kshs. Million)', None, 'Expenditure\nto Exchequer\nIssues (%)', None, 'Absorption\nrate (%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['Office of\nGovernor', '525.97', '243.27', '513.72', '4.82', '391.71', '9.93', '76.2', '206.2', '74.5', '4.1'],
    ['Office of\nthe Deputy\nGovernor', '56.15', '-', '50.71', '-', '37.27', '-', '73.5', '-', '66.4', '-'],
    ['Finance and\nEconomic\nPlanning', '2,499.80', '835.65', '2,453.39', '621.71', '2,114.64', '695.75', '86.2', '111.9', '84.6', '83.3'],
    ['Water Services,\nEnvironment\nandMineral\nResources', '138.09', '781.02', '133.16', '515.83', '96.49', '480.47', '72.5', '93.1', '69.9', '61.5'],
]

TURKANA_PAGE2 = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None, 'Exchequer Issues\n(Kshs. Million)', None,
     'Expenditure\n(Kshs. Million)', None, 'Expenditure\nto Exchequer\nIssues (%)', None, 'Absorption\nrate (%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['Health &\nSanitation\nServices', '1,105.86', '504.00', '1,018.03', '113.69', '786.32', '167.72', '77.2', '147.5', '71.1', '33.3'],
    ['Trade, Gender\nand Youth\nAffairs', '153.69', '435.26', '141.35', '408.75', '116.98', '401.75', '82.8', '98.3', '76.1', '92.3'],
    ['Education,\nSports\nand Social\nProtection', '687.29', '490.70', '687.29', '117.70', '667.80', '116.90', '97.2', '99.3', '97.2', '23.8'],
    ['Public\nServices,\nDecentralized\nAdministration\n& Disaster\nManagement', '5,445.90', '35.57', '5,445.90', '10.00', '5,378.27', '-', '98.8', '-', '98.8', '-'],
    ['Infrastructure,\nTransport and\nPublic Works', '80.15', '556.09', '68.76', '489.58', '61.13', '424.82', '88.9', '86.8', '76.3', '76.4'],
    ['Agriculture\nPastoral\nEconomy\nandFisheries', '151.41', '1,210.17', '145.07', '800.60', '110.11', '719.30', '75.9', '89.8', '72.7', '59.4'],
    ['Tourism,\nCulture and\nNatural\nResources', '130.82', '271.09', '113.68', '218.54', '96.97', '73.10', '85.3', '33.4', '74.1', '27.0'],
    ['Lands, Energy,\nHousing and\nUrban Areas\nManagement', '106.73', '118.04', '95.38', '95.78', '53.81', '43.57', '56.4', '45.5', '50.4', '36.9'],
    ['County\nAssembly', '1,024.47', '225.00', '934.03', '72.95', '934.03', '72.94', '100.0', '100.0', '91.2', '32.4'],
    ['County Public\nService Board', '158.53', '2.00', '150.47', '-', '132.65', '-', '88.2', '-', '83.7', '-'],
    ['Office of\nthe County\nAttorney', '155.70', '-', '154.79', '-', '128.77', '-', '83.2', '-', '83.7', '-'],
]

# Previously-orphaned page: 1 department (Lodwar Municipality Board) + Total.
TURKANA_PAGE3 = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None, 'Exchequer Issues\n(Kshs. Million)', None,
     'Expenditure\n(Kshs. Million)', None, 'Expenditure\nto Exchequer\nIssues (%)', None, 'Absorption\nrate (%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['Lodwar\nMunicipality\nBoard', '108.30', '172.42', '103.19', '58.71', '84.14', '111.79', '81.5', '190.4', '77.7', '64.8'],
    ['Total', '12,528.85', '5,880.28', '12,208.91', '3,528.65', '11,191.09', '3,318.04', '91.7', '94.0', '89.3', '56.4'],
]


def test_turkana_three_page_table_fully_merged_no_false_positive_total_check(placeholder_pdf_path):
    """Before this fix, page 3's lone department (Lodwar Municipality Board)
    was checked by validate_totals() against the real whole-table grand
    total, producing a spurious near-total mismatch even though the data
    itself was extracted correctly. After the fix, all 3 pages merge into
    one table before validate_totals() ever runs, so the real Total row is
    checked against the full 14-department sum instead."""
    extractor = make_extractor(placeholder_pdf_path)
    raw_tables = [
        (666, TURKANA_PAGE1, 'turkana'),
        (667, TURKANA_PAGE2, 'turkana'),
        (668, TURKANA_PAGE3, 'turkana'),
    ]

    merged = extractor._merge_consecutive_continuations(raw_tables)
    assert len(merged) == 1
    records = extractor.process_department_table(merged[0][1], 'turkana')
    assert len(records) == 16  # 4 + 11 + 1 departments, Total excluded
    dept_names = {r['department'] for r in records}
    assert 'Lodwar Municipality Board' in dept_names

    total_row = extractor.find_total_row(merged[0][1])
    mismatches = extractor.validate_totals(records, total_row)
    assert mismatches == []


# --- Uasin Gishu, 2022_23/04 (page.extract_tables() on pages index 699-701) -
UASIN_GISHU_PAGE1 = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None, 'FY 2022/23\nExchequer Issues\n(Kshs. Million)', None,
     'FY 2022/23\nExpenditure\n(Kshs. Million)', None, 'FY 2022/23\nExpenditure\nto Exchequer\nIssues (%)', None,
     'FY 2022/23\nAbsorption\nrate (%)', None],
    ['', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ["Governor's Office", '194.00', '-', '188.50', '-', '190.05', '-', '100.8', '-', '98.0', '-'],
    ['Finance', '368.33', '-', '366.36', '-', '360.33', '-', '98.4', '-', '97.8', '-'],
    ['Public Service\nManagement', '813.50', '10.42', '804.38', '5.09', '789.92', '7.94', '98.2', '155.9', '97.1', '76.2'],
    ['ICT,\nE-Government\nandInnovation', '56.28', '97.51', '51.98', '55.40', '53.55', '50.41', '103.0', '91.0', '95.2', '51.7'],
    ['Roads, Transport\nand Public Works', '552.51', '931.62', '545.82', '610.46', '541.42', '652.59', '99.2', '106.9', '98.0', '70.0'],
    ['Lands\nandHousing', '24.39', '6.91', '18.53', '-', '23.65', '3.81', '127.6', '-', '97.0', '55.1'],
    ['Water,\nEnvironment,\nNatural Resources,\nTourism\nandWildlife\nManagement', '138.05', '80.37', '110.76', '52.10', '126.86', '49.95', '-', '95.9', '91.9', '62.1'],
    ['Clinical Services', '2,159.05', '435.57', '2,144.82', '262.35', '2,136.76', '271.38', '99.6', '103.4', '99.0', '62.3'],
]

UASIN_GISHU_PAGE2 = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None, 'FY 2022/23\nExchequer Issues\n(Kshs. Million)', None,
     'FY 2022/23\nExpenditure\n(Kshs. Million)', None, 'FY 2022/23\nExpenditure\nto Exchequer\nIssues (%)', None,
     'FY 2022/23\nAbsorption\nrate (%)', None],
    ['', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['Agriculture\nandAgribusiness', '241.73', '265.87', '240.42', '222.37', '237.32', '256.61', '98.7', '115.4', '98.2', '96.5'],
    ['Trade, Industry,\nInvestment and\nTourism', '79.25', '223.41', '69.72', '161.98', '78.72', '160.06', '112.9', '98.8', '99.3', '71.6'],
    ['Education\nandVocational\nTraining', '681.87', '289.94', '665.13', '241.87', '681.87', '226.45', '102.5', '93.6', '100.0', '78.1'],
    ['County Public\nService Board', '73.36', '-', '68.45', '-', '72.14', '-', '105.4', '-', '98.3', '-'],
    ['County Assembly', '903.03', '311.51', '903.02', '38.98', '903.02', '38.98', '100.0', '100.0', '100.0', '12.5'],
    ['Economic\nPlanning', '149.51', '-', '146.03', '-', '143.26', '-', '98.1', '-', '95.8', '-'],
    ['Administration\nand Devolution', '163.15', '223.58', '144.72', '208.34', '148.46', '193.17', '102.6', '92.7', '91.0', '86.4'],
    ['Youth andSports\nDevelopment', '172.66', '88.55', '150.31', '59.30', '172.08', '67.42', '114.5', '113.7', '99.7', '76.1'],
    ['Co-operatives\nandEnterprise\nDevelopment', '53.07', '70.79', '52.80', '58.13', '52.15', '69.38', '98.8', '119.4', '98.3', '98.0'],
    ['Livestock\nDevelopment\nandFisheries', '64.37', '144.50', '56.78', '84.73', '62.43', '138.86', '109.9', '163.9', '97.0', '96.1'],
    ['Physical Planning\nand Urban\nDevelopment', '19.64', '-', '19.30', '-', '19.07', '-', '98.8', '-', '97.1', '-'],
    ['Eldoret\nMunicipality', '132.05', '298.45', '122.27', '218.14', '123.79', '282.06', '101.2', '129.3', '93.7', '94.5'],
    ['Promotive\nandPreventive\nHealth', '8.00', '20.57', '3.85', '5.87', '5.17', '20.57', '134.2', '350.3', '64.6', '100.0'],
    ['Energy,\nEnvironment,\nClimate Change\nand Natural\nResources', '8.00', '88.71', '1.00', '61.32', '4.89', '60.03', '488.6', '97.9', '61.1', '67.7'],
]

# Previously-orphaned page: 5 departments + TOTAL.
UASIN_GISHU_PAGE3 = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None, 'FY 2022/23\nExchequer Issues\n(Kshs. Million)', None,
     'FY 2022/23\nExpenditure\n(Kshs. Million)', None, 'FY 2022/23\nExpenditure\nto Exchequer\nIssues (%)', None,
     'FY 2022/23\nAbsorption\nrate (%)', None],
    ['', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['Partnership,\nLiaison\nandLinkages', '15.80', '-', '11.20', '-', '14.79', '-', '132.0', '-', '93.6', '-'],
    ['Gender, Social\nProtection\nand Culture', '61.24', '39.32', '60.94', '20.46', '61.10', '20.46', '100.3', '100.0', '99.8', '52.0'],
    ['Housing\nand Urban\nDevelopment', '47.28', '290.86', '45.41', '248.90', '36.31', '219.34', '80.0', '88.1', '76.8', '75.4'],
    ['Lands andPhysical\nPlanning', '43.15', '193.07', '41.85', '191.33', '41.65', '119.67', '99.5', '62.5', '96.5', '62.0'],
    ['Water, Irrigation\nandSanitation', '85.67', '403.21', '85.59', '317.79', '80.94', '309.64', '94.6', '97.4', '94.5', '76.8'],
    ['TOTAL', '7,308.95', '4,514.71', '7,119.95', '3,124.91', '7,161.67', '3,218.77', '100.6', '103.0', '98.0', '71.3'],
]


def test_uasin_gishu_three_page_table_fully_merged_no_false_positive_total_check(placeholder_pdf_path):
    """Same shape as turkana above but with 5 departments (not 1) stranded
    on the third page - confirms the fix isn't a one-department special
    case."""
    extractor = make_extractor(placeholder_pdf_path)
    raw_tables = [
        (699, UASIN_GISHU_PAGE1, 'uasin gishu'),
        (700, UASIN_GISHU_PAGE2, 'uasin gishu'),
        (701, UASIN_GISHU_PAGE3, 'uasin gishu'),
    ]

    merged = extractor._merge_consecutive_continuations(raw_tables)
    assert len(merged) == 1
    records = extractor.process_department_table(merged[0][1], 'uasin gishu')
    assert len(records) == 27  # 8 + 14 + 5 departments, TOTAL excluded
    dept_names = {r['department'] for r in records}
    assert 'Water, Irrigation Andsanitation' in dept_names  # source text has no space before "and"

    total_row = extractor.find_total_row(merged[0][1])
    mismatches = extractor.validate_totals(records, total_row)
    assert mismatches == []


# --- Kilifi, 2023_24/04 (page.extract_tables() on pages index 203-205) -----
KILIFI_PAGE1 = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None, 'Exchequer Issues\n(Kshs. Million)', None,
     'Expenditure (Kshs.\nMillion)', None, 'Expenditure to\nExchequer Issues\n(%)', None, 'Absorption rate\n(%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['County Assembly', '1,000.06', '231.27', '996.87', '128.88', '996.87', '128.88', '100.0', '100.0', '99.7', '55.7'],
    ['County Division for\nOffice of the Governor', '402.73', '-', '395.48', '-', '375.77', '-', '95.0', '-', '93.3', '-'],
    ['County Division for\nFinance', '574.84', '18.44', '531.53', '-', '533.92', '-', '100.5', '-', '92.9', '-'],
    ['County Division for\nAgriculture', '91.94', '806.93', '83.00', '377.24', '82.23', '800.00', '99.1', '212.1', '89.4', '99.1'],
    ['County Division for\nLands & Energy', '53.39', '306.31', '49.58', '75.44', '46.41', '115.68', '93.6', '153.3', '86.9', '37.8'],
]

KILIFI_PAGE2 = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None, 'Exchequer Issues\n(Kshs. Million)', None,
     'Expenditure (Kshs.\nMillion)', None, 'Expenditure to\nExchequer Issues\n(%)', None, 'Absorption rate\n(%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['County Public Service\nBoards', '72.94', '28.30', '30.00', '-', '28.30', '-', '94.3', '-', '38.8', '-'],
    ['County Division\nfor Public Service\nManagement', '4,930.95', '75.00', '4,371.09', '19.47', '4,931.07', '-', '112.8', '-', '100.0', '-'],
    ['County Division for\nCounty Attorney', '167.43', '26.40', '150.00', '-', '148.87', '21.18', '99.2', '-', '88.9', '80.2'],
    ['County Division for\nEconomic Planning', '99.89', '-', '30.06', '-', '20.00', '-', '66.5', '-', '20.0', '-'],
    ['County Division for\nLivestock', '27.21', '141.18', '26.40', '80.57', '34.98', '80.57', '132.5', '100.0', '128.6', '57.1'],
    ['County Division\nfor Information\nCommunication\nTechnology', '29.16', '21.03', '22.00', '-', '21.03', '13.89', '95.6', '-', '72.1', '66.1'],
    ['County Division for\nPhysical Planning, Urban\nDevelopment & Housing', '362.45', '332.19', '340.60', '298.00', '338.50', '304.47', '99.4', '102.2', '93.4', '91.7'],
    ['County Division\nfor Cooperative\nDevelopment', '29.82', '29.36', '29.82', '-', '32.67', '4.39', '109.6', '-', '109.6', '14.9'],
    ['County Division for\nResource Mobilization', '151.88', '132.18', '150.80', '-', '132.18', '-', '87.7', '-', '87.0', '-'],
    ['County Division for Blue\nEconomy', '23.21', '190.29', '23.21', '98.00', '24.60', '92.49', '106.0', '94.4', '106.0', '48.6'],
    ['County Division for\nWater Services', '56.56', '2,227.94', '44.92', '1,250.00', '48.41', '1,183.93', '107.8', '94.7', '85.6', '53.1'],
    ['County Division for\nEnvironment and\nNatural Resources', '160.60', '13.00', '160.50', '-', '107.74', '-', '67.1', '-', '67.1', '-'],
    ['County Division for\nForestry and Climate\nChange', '11.00', '280.73', '-', '-', '-', '24.59', '-', '-', '-', '8.8'],
    ['County Division for\nEarly Childhood\nEducation and\nVocational Training', '572.40', '424.18', '525.63', '232.98', '411.99', '252.36', '78.4', '108.3', '72.0', ''],
    ['County Division for\nHealth and Sanitation\nServices', '2,014.94', '898.64', '1,850.24', '475.20', '1,850.24', '471.38', '100.0', '99.2', '91.8', '52.5'],
    ['County Division for\nRoads and Transport\nServices', '313.35', '1,194.60', '217.90', '768.39', '217.95', '737.80', '100.0', '96.0', '69.6', '61.8'],
    ['County Division for\nPublic Works', '9.05', '-', '-', '-', '2.67', '-', '-', '-', '29.5', '-'],
    ['County Division for\nGender and Social\nServices', '74.13', '177.71', '68.40', '50.00', '45.62', '-', '66.7', '-', '61.5', '-'],
    ['Youth Affairs & Sports', '50.09', '394.64', '-', '67.62', '36.49', '67.85', '-', '100.3', '72.8', '17.2'],
    ['County Division for\nTrade Development', '33.31', '394.83', '26.65', '375.00', '26.65', '374.31', '100.0', '99.8', '80.0', '94.8'],
    ['County Division for\nTourism Promotion', '40.43', '39.55', '39.53', '-', '39.55', '-', '100.1', '-', '97.8', '-'],
    ['County Division for\nDevolution & Civic\nEducation', '44.76', '25.00', '-', '-', '45.00', '23.23', '-', '-', '100.5', '92.9'],
    ['County Division for\nSpecial Programs &\nDisaster Management', '125.21', '40.32', '-', '-', '49.29', '17.27', '-', '-', '39.4', '42.8'],
]

# Previously-orphaned page: 1 department (County Secretary) + Total.
KILIFI_PAGE3 = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None, 'Exchequer Issues\n(Kshs. Million)', None,
     'Expenditure (Kshs.\nMillion)', None, 'Expenditure to\nExchequer Issues\n(%)', None, 'Absorption rate\n(%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['County Division for the\nCounty Secretary', '70.00', '-', '52.00', '-', '51.19', '-', '98.4', '-', '73.1', '-'],
    ['Total', '11,593.76', '8,450.03', '10,216.22', '4,296.79', '10,680.22', '4,714.27', '104.5', '109.7', '92.1', '55.8'],
]


def test_kilifi_three_page_table_fully_merged_no_false_positive_total_check(placeholder_pdf_path):
    """Before this fix, only pages 204+205 merged (30 rows); page 206 was
    left standalone with its single department (County Division for the
    County Secretary) checked against page 206's own Total row - which is
    actually the true 29-department grand total, producing a spurious
    near-total-zero mismatch on nearly every field."""
    extractor = make_extractor(placeholder_pdf_path)
    raw_tables = [
        (203, KILIFI_PAGE1, 'kilifi'),
        (204, KILIFI_PAGE2, 'kilifi'),
        (205, KILIFI_PAGE3, 'kilifi'),
    ]

    merged = extractor._merge_consecutive_continuations(raw_tables)
    assert len(merged) == 1
    records = extractor.process_department_table(merged[0][1], 'kilifi')
    assert len(records) == 29  # 5 + 23 + 1 departments, Total excluded
    dept_names = {r['department'] for r in records}
    assert 'County Division For the County Secretary' in dept_names

    total_row = extractor.find_total_row(merged[0][1])
    mismatches = extractor.validate_totals(records, total_row)
    assert mismatches == []


# --- Homa Bay, 2022_23/04 (page.extract_tables() on pages index 138-140) ---
# Page 1's department table is the second of two tables pdfplumber finds on
# that page (the first is an unrelated project-status table); it carries
# only 1 department row - the same "Office of the Deputy Governor..." row
# whose 'department'-substring false skip was fixed separately in fix
# cycle 4 (catalog bug #5), kept here to confirm the two fixes compose.
HOMA_BAY_PAGE1 = [
    ['Department', 'Budget Allocation\n(Kshs. Million', None, 'Exchequer Issues\n(Kshs. Million)', None,
     'Expenditure (Kshs.\nMillion)', None, 'Expenditure to\nExchequer Issues\n(%)', None, 'Absorption rate\n(%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['Office of the Dep-\nuty Governor and\nCounty Department\nof Agriculture and\nLivestock', '197.61', '491.50', '197.25', '425.50', '197.10', '415.25', '99.9', '97.6', '99.7', '84.5'],
]

HOMA_BAY_PAGE2 = [
    ['Department', 'Budget Allocation\n(Kshs. Million', None, 'Exchequer Issues\n(Kshs. Million)', None,
     'Expenditure (Kshs.\nMillion)', None, 'Expenditure to\nExchequer Issues\n(%)', None, 'Absorption rate\n(%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['Gender Equality\nand Inclusivity,\nYouth, Sports,\nTalent Development,\nCultural Heritage\nand Social Services', '89.19', '130.87', '89.14', '107.26', '89.13', '102.24', '100.0', '95.3', '99.9', '78.1'],
    ['Roads, Public\nworks, Transport\nand Infrastructure', '73.65', '1,001.74', '73.59', '851.78', '73.46', '848.25', '99.8', '99.6', '99.7', '84.7'],
    ['Blue Economy,\nFisheries, Mining\nandDigital Economy', '62.30', '38.32', '62.25', '17.68', '62.22', '13.36', '100.0', '75.5', '99.9', '34.9'],
    ['Education,\nHuman Capital\nDevelopment and\nVocational training', '882.97', '111.04', '882.34', '67.79', '881.80', '65.47', '99.9', '96.6', '99.9', '59.0'],
    ['Public Health and\nMedical services', '2,643.59', '483.06', '2,642.46', '436.63', '2,642.26', '436.62', '100.0', '100.0', '99.9', '90.4'],
    ['Lands, Physical\nPlanning, Housing,\nUrban Development.', '60.28', '188.45', '60.16', '98.47', '60.11', '96.81', '99.9', '98.3', '99.7', '51.4'],
    ['Trade, Industry,\nTourism,\nCooperative\nDevelopment\nand marketing.', '172.93', '226.64', '172.80', '160.46', '172.79', '157.09', '100.0', '97.9', '99.9', '69.3'],
    ['Water, Sanitation,\nIrrigation,\nEnvironment,\nEnergy and\nClimate change', '124.69', '177.38', '124.62', '167.38', '124.57', '160.43', '100.0', '95.8', '99.9', '90.4'],
    ['Finance and\nEconomic planning', '731.27', '24.77', '730.96', '17.40', '730.89', '17.32', '100.0', '99.6', '99.9', '69.9'],
    ['Executive Office\nof the Governor', '705.46', '109.77', '705.44', '97.20', '705.29', '97.20', '100.0', '100.0', '100.0', '88.5'],
    ['County Public\nService Board', '96.16', '-', '96.10', '-', '96.09', '-', '100.0', '-', '99.9', '-'],
    ['County Assembly\nService Board', '1,115.62', '82.25', '1,078.11', '48.57', '1,078.11', '48.57', '100.0', '100.0', '96.6', '59.1'],
]

# Previously-orphaned page: 1 department (Homa Bay Municipal Board) + Total.
HOMA_BAY_PAGE3 = [
    ['Department', 'Budget Allocation\n(Kshs. Million', None, 'Exchequer Issues\n(Kshs. Million)', None,
     'Expenditure (Kshs.\nMillion)', None, 'Expenditure to\nExchequer Issues\n(%)', None, 'Absorption rate\n(%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['Homa Bay\nMunicipal Board', '27.97', '29.62', '26.98', '17.02', '26.98', '16.13', '100.0', '94.8', '96.4', '54.5'],
    ['Total', '6,983.70', '3,095.42', '6,942.18', '2,513.15', '6,940.82', '2,474.76', '100.0', '98.5', '99.4', '79.9'],
]


def test_homa_bay_three_page_table_fully_merged_no_false_positive_total_check(placeholder_pdf_path):
    """Third recurrence of the merge-architecture gap in the same PDF as
    turkana/uasin gishu above. Homa bay's page 1 also compounds with the
    separately-fixed (fix cycle 4) `find_data_start_row()` substring bug -
    kept here to confirm the two fixes compose rather than to re-test #5."""
    extractor = make_extractor(placeholder_pdf_path)
    raw_tables = [
        (138, HOMA_BAY_PAGE1, 'homa bay'),
        (139, HOMA_BAY_PAGE2, 'homa bay'),
        (140, HOMA_BAY_PAGE3, 'homa bay'),
    ]

    merged = extractor._merge_consecutive_continuations(raw_tables)
    assert len(merged) == 1
    records = extractor.process_department_table(merged[0][1], 'homa bay')
    assert len(records) == 14  # 1 + 12 + 1 departments, Total excluded
    dept_names = {r['department'] for r in records}
    assert 'Office of the Deputy Governor and County Department of Agriculture and Livestock' in dept_names
    assert 'Homa Bay Municipal Board' in dept_names

    total_row = extractor.find_total_row(merged[0][1])
    mismatches = extractor.validate_totals(records, total_row)
    assert mismatches == []


# --- Guard: an ordinary 2-page continuation must still merge exactly as
# before (no change in behavior for the already-working case). --------------

TWO_PAGE_INCOMPLETE = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None, 'Exchequer Issues\n(Kshs. Million)', None,
     'Expenditure\n(Kshs. Million)', None, 'Expenditure\nto Exchequer\nIssues (%)', None, 'Absorption\nrate (%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['County Assembly', '100', '50', '90', '45', '80', '40', '90.0', '90.0', '80.0', '80.0'],
]

TWO_PAGE_COMPLETE = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None, 'Exchequer Issues\n(Kshs. Million)', None,
     'Expenditure\n(Kshs. Million)', None, 'Expenditure\nto Exchequer\nIssues (%)', None, 'Absorption\nrate (%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['Finance', '200', '100', '180', '90', '160', '80', '90.0', '90.0', '80.0', '80.0'],
    ['Total', '300', '150', '270', '135', '240', '120', '90.0', '90.0', '80.0', '80.0'],
]


def test_ordinary_two_page_continuation_still_merges_exactly_once(placeholder_pdf_path):
    extractor = make_extractor(placeholder_pdf_path)
    raw_tables = [
        (10, TWO_PAGE_INCOMPLETE, 'testcounty'),
        (11, TWO_PAGE_COMPLETE, 'testcounty'),
    ]

    merged = extractor._merge_consecutive_continuations(raw_tables)
    assert len(merged) == 1
    records = extractor.process_department_table(merged[0][1], 'testcounty')
    assert len(records) == 2


# --- Guard: a genuinely distinct next county's table (has its own Total
# row already, or isn't on a consecutive page) must never be swallowed into
# a chained merge. ------------------------------------------------------

NEXT_COUNTY_COMPLETE_TABLE = [
    ['Department', 'Budget Allocation\n(Kshs. Million)', None, 'Exchequer Issues\n(Kshs. Million)', None,
     'Expenditure\n(Kshs. Million)', None, 'Expenditure\nto Exchequer\nIssues (%)', None, 'Absorption\nrate (%)', None],
    [None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev'],
    ['Health', '500', '300', '450', '270', '400', '240', '90.0', '90.0', '80.0', '80.0'],
    ['Total', '500', '300', '450', '270', '400', '240', '90.0', '90.0', '80.0', '80.0'],
]


def test_chained_merge_stops_at_a_genuinely_distinct_next_table(placeholder_pdf_path):
    """Once a run's accumulated table already has a Total row, the next
    raw table - even on a consecutive page, even for the same county name
    coincidentally - must not be folded in, since is_continuation_table()'s
    own Criteria 4 (table1 must lack a Total row) now correctly checks the
    accumulated table, not just the original first fragment."""
    extractor = make_extractor(placeholder_pdf_path)
    raw_tables = [
        (10, TWO_PAGE_INCOMPLETE, 'testcounty'),
        (11, TWO_PAGE_COMPLETE, 'testcounty'),
        (12, NEXT_COUNTY_COMPLETE_TABLE, 'testcounty'),
    ]

    merged = extractor._merge_consecutive_continuations(raw_tables)
    assert len(merged) == 2
    first_records = extractor.process_department_table(merged[0][1], 'testcounty')
    assert len(first_records) == 2
    second_records = extractor.process_department_table(merged[1][1], 'testcounty')
    assert len(second_records) == 1
