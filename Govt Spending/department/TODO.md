# Department Extraction - Status & Roadmap

_Last updated: 2026-09-25 (Phase 4 in progress — 4a, 4a-2, 4b, 4c, and 4d fixed, misattribution theory investigated and disproven, cross-PDF regression tripwire added; Phase 4e (scope-only survey of the remaining 35 PDFs) now complete — all 35 surveyed (2014_15/02, /03, /04, 2015_16/02, /03, /04 completing all of 2015_16, 2016_17/02, /03, /04 completing all of 2016_17, 2017_18/01, /03, /04, 2018_19/01, /02, /03, /04 completing all of 2018_19, 2019_20/02, /03, /04 completing all of 2019_20, 2020_21/01, /02, /04 completing all of 2020_21, 2021_22/01, /02, /03, /04 completing all of 2021_22, 2022_23/02, /03, /04 completing all of 2022_23, and 2023_24/01, /02, /03, /04 completing all of 2023_24), plus 2017_18/02 found to have no county PDF at all (national-only) so it's excluded from the survey rather than counted as a result; 2021_22/04 (twenty-sixth PDF surveyed, completing the 2021_22 range) is a best-coverage result — 47/47 counties, zero misattribution — but finds two new members of the spurious-extra-column bug family (the third and fourth confirmed instances after kisii 2018_19/03, embu 2020_21/04, and mandera 2021_22/03) plus a brand new `clean_numeric()` parsing gap: machakos's continuation page (256) carries a phantom column at the very front of the row, immediately after the department name — `['County Assembly', None, '1,017.8', '346.7', ...]` — shifting every fixed-index field by one and fully corrupting that one department's record (confirmed: `budget_rec` reads the phantom `None`, `budget_dev` reads what should be `budget_rec`, and so on through to `absorption_rate_dev`, whose real value, 27.6, is never read at all), while also blocking the continuation merge outright (`Different column counts: 11 vs 12` in the run log) since machakos's first page is a clean 11-column, 13-department table; this produces 5 of the run's new validation issues (budget_dev/exchequer_rec/exchequer_dev/expenditure_rec/expenditure_dev sum mismatches), which are pipeline artifacts of the shift, not genuine source-data problems. Wajir's table (pages 492-493) is a harmless sibling variant of the same family: its phantom column trails at index 10 (`[None, 'Rec', 'Dev', ..., 'Rec', None, 'Dev']` in the subheader, and every data row ends `..., '99.2', '-', None]`) and is never read by `process_department_table()`'s fixed `row[1]`-`row[10]` range, so all 15 of wajir's real departments extract with fully correct values — but `is_continuation_table()`'s hard requirement that both fragments have exactly 11 columns still blocks the merge (`Not standard department tables: 12 and 12 columns`), and because the orphaned second page (just the TOTAL row) then yields zero department records, `validate_totals()` never fires for wajir at all — the first instance of this bug family causing no data corruption and no department loss, only a silently skipped total-row cross-check, and a concrete case where `is_continuation_table()`'s column-count check is stricter than `is_department_table_header()`'s own accepted 9-13 range. Separately, kiambu's Health Services row (page 166) has a genuine source typo — a double comma, `'5,021,81'`, where `'5,021.81'` was clearly intended — that `clean_numeric()`'s existing single-comma-as-decimal special case doesn't cover (it requires the whole string to match `^-?\d+,\d{1,2}$`, i.e. exactly one comma), so it falls through to plain comma-stripping and yields `502181.0`, a ~100x inflation that alone explains this run's largest-magnitude new issue (kiambu's exchequer_rec sum: 509501.6 vs. reported 12343.4) — confirmed via direct inspection that every other cell in the same row and table is clean and correctly column-aligned, ruling out a spurious-column explanation. Of the run's remaining new validation issues, meru's Trade/Investment/Industrialization/Tourism/Cooperative Development row (page 291) is independently confirmed as genuine source-document corruption, not a pipeline bug — two of its own printed cells are visibly malformed in the raw extracted table (`'10.,69'` for what should likely be `109.69`, and `'7273'` for what should be `72.73`, a missing decimal point), which explains both meru's expenditure_dev total-row mismatch and that department's four wildly-off (up to 100x) ratio/absorption mismatches; kericho's six chained total-row mismatches (each field's department-sum matching the *previous* field's reported total, a shift-like signature that warranted a direct look) are likewise confirmed genuine — the department rows themselves are clean and correctly aligned, but the source PDF's own printed Total row values are shuffled/wrong; and the rest (bungoma, busia, nandi single- or few-field total-row and ratio mismatches) fit the already-established genuine-source-arithmetic-error pattern and weren't dug into further per the survey's lightweight bar. 2021_22/03 (twenty-fifth PDF surveyed) is 45/47 counties and finds two brand new silent-drop failure classes plus a third confirmed recurrence of the spurious-extra-column bug — Uasin Gishu's own department table (page 440, 20 departments, a complete and otherwise well-formed 11-column table with a genuine TOTAL row) has no Rec/Dev subheader row printed anywhere in the source at all (confirmed via word-level extraction: data starts immediately after the units row, zero "Rec"/"Dev" text on the page), so `has_recurrent_development_structure()`'s keyword count never reaches its 3-occurrence threshold and the whole table is silently rejected despite passing the column-count check; West Pokot's own table (pages 470-471) has 15 columns instead of the expected 9-13 (its subheader row shows a genuine 3-way Rec/Dev/Rec split, not 2-way), failing column-count validation outright; both counties' headings are correctly detected (current_county set right) so there's zero misattribution onto neighboring counties — the tables are just rejected in place, a new silent-failure shape distinct from every prior caption or page-split bug. Separately, mandera's table has a spurious extra `None` column inserted specifically inside the Exchequer Issues Rec/Dev pair, passing the 9-13 column-count check (12 columns) but shifting `process_department_table()`'s fixed-index mapping by one from `exchequer_dev` onward, corrupting `exchequer_dev`/`expenditure_rec`/`expenditure_dev`/both ratio fields/`absorption_rate_rec` across all 12 of its departments (confirmed via direct raw-table inspection) — a third confirmed instance of the spurious-extra-column bug class (after kisii 2018_19/03 and embu 2020_21/04), the first where the spurious column sits inside a Rec/Dev pair rather than trailing the table, and the first that corrupts values without also blocking a continuation merge (mandera's table fits on one page). Accounts for 36 of this run's 137 new validation issues; the rest, including makueni's 6 total-row sum mismatches (all 6 additive fields undercounted by a consistent ~4-15%), fit the already-established genuine-source-arithmetic-error pattern and weren't dug into further per the survey's lightweight bar; 2021_22/02 (twenty-fourth PDF surveyed) is the best possible Phase 4e result — 47/47 counties, zero misattribution, zero duplicates, zero pipeline bugs of any kind — with its unusually large 52 new validation issues (45 of them expenditure-ratio mismatches) all traced, via direct raw-table inspection, to genuine source-document quality problems rather than a pipeline defect: nairobi city's own Exchequer Issues column is byte-for-byte identical to its own Expenditure column on 15 of 17 departments (forcing a spurious 100% calculated ratio against the source's own differently-derived printed ratio), wajir's own "Expenditure to Exchequer Issues (%)" column is actually computed against Budget Allocation instead of Exchequer Issues across every department (confirmed arithmetically), kiambu's Administration & Public Service has a stray-digit-looking `exchequer_dev` of 3,756.24 against a budget_dev of only 31.00, and garissa's County Assembly has a genuinely blank source `expenditure_rec` cell despite populated ratio/absorption columns; 2021_22/01 (twenty-third PDF surveyed) is 47/47 counties, zero misattribution, but finds a third confirmed instance of the Busia/bungoma page-split bug (kakamega, losing 5 of 12 departments plus its Total row to a headerless continuation page, with zero validation warning) — now confirmed across three separate PDFs (2016_17/04, 2020_21/04, 2021_22/01), reinforcing it as a real recurring structural gap rather than a one-off; 2020_21/04 (twenty-second PDF surveyed, completing the 2020_21 range) is 47/47 counties present but finds two independent, fully root-caused bugs — a second confirmed instance of 2018_19/03's spurious 12-column bug (embu, silently corrupting `absorption_rate_rec`/`dev` on 11 departments and blocking its continuation merge) and a second confirmed instance of 2016_17/04's Busia page-split bug (bungoma, losing 7 of 13 departments plus its Total row to a headerless continuation page, with zero validation warning since the Total row it'd be checked against is on the dropped page) — the bungoma loss the most silent failure mode found in Phase 4e yet, worse even than the "wrong but flagged" embu case; 2020_21/02 (twenty-first PDF surveyed) is the best possible Phase 4e result — 47/47 counties, zero misattribution, zero pipeline bugs — landing right after /01's total pipeline crash, the same "worst immediately followed by best" pattern seen between 2019_20/03 and /04; 2020_21/01 (twentieth PDF surveyed) is a brand new failure class and the worst possible Phase 4e result — an uncaught pdfminer `PSSyntaxError`/`PdfminerException` from a genuinely corrupted content stream (4 crash pages found via a full-document scan, 2 distinct pdfminer error signatures) aborts the entire PDF mid-run, producing zero rows at all rather than just a mis-detection, since `process_multiple_pdfs()`'s try/except wraps the whole-PDF call rather than being per-page; 2019_20/04 (nineteenth PDF surveyed) is the best possible Phase 4e result — 47/47 counties, zero misattribution, zero pipeline bugs — and, notably, succeeds right after /03's total 0/47 failure because this quarter's heading style reverts to the primary `Government of X` pattern (94 occurrences) instead of /02's and /03's bare numbered-heading style, so the primary detection path never needs the caption fallback, even though this PDF's own captions still carry /03's U+2011-hyphen typesetting quirk (58 occurrences, unused); its 23 new validation issues are all bungoma, on the identical five fields already flagged for bungoma in 2018_19/04 — a possible recurring per-county source issue, not yet investigated; 2019_20/03 (0/47 counties, worst Phase 4e result yet) finds a brand new caption-separator variant — every real caption in the PDF joins the chapter and table numbers with U+2011 NON-BREAKING HYPHEN instead of a period (234 occurrences, zero period-separated captions anywhere), which the existing caption regex's literal `Table\s+3\.\d+` doesn't tolerate, compounding with this era's bare `"<N>.<N> <County> County"` heading style (no `Government of X` phrase, same gap as 2017_18/03) to leave every one of 47 tables unattributed (`'unknown'`) with, notably, zero fill-forward misattribution since `current_county` never gets set to a real value even once; 2019_20/02 (43/47 counties) finds a third confirmed recurrence of the space-before-colon caption variant (first seen 2018_19/01), hitting four counties (bungoma, embu, kakamega, kericho) with no new bug class — notable for the first confirmed case of two independent caption failures cascading onto the same absorbing county back-to-back (kajiado silently swallowing both kakamega's and kericho's tables) — and standing in sharp contrast to 2019_20/01 (Phase 3), whose scattered, mixed-table-type structure this quarter's clean caption-based layout does not share; 2018_19/04 (46/47 counties) finds a second confirmed recurrence of the fully-glued "TableN:" caption sub-variant (first seen 2016_17/04) on Samburu's own caption, fill-forward-misattributing Samburu's 12 departments onto nyeri (25 records where nyeri should have ~13), with no other new bug classes and every two-page county merging cleanly; 2018_19/03 (47/47 counties, no misattribution) finds a brand new bug pair on kisii — a spurious, row-position-varying 12th column from pdfplumber's grid that both corrupts `absorption_rate_rec`/`dev` via fixed-index column mapping and blocks the continuation merge to page 147 (the first confirmed 12-column, as opposed to 13-column, header-shape anomaly, and the first where a shape anomaly corrupts values silently instead of causing outright rejection), plus a second, independent, and more broadly latent bug this merge failure exposed: `find_data_start_row()`'s header-detection substring check false-positives on any first department name merely containing "dev" (here, "Trade Development"), silently dropping it; 2018_19/02 is the best Phase 4e result yet — 47/47 counties, zero misattribution, zero pipeline bugs of any kind; its 18 "new (unexplained)" validation issues (bomet, bungoma, nakuru, samburu total-row sums, one wajir ratio) were hand-verified against the extracted department rows and all trace to the PDF's own Total row not reconciling with its own department rows — confirmed genuine source-document arithmetic errors without needing page-image rendering, since the extracted department-level numbers themselves sum correctly; the caption-detection bug class confirmed to recur a third time on 2014_15 (with a new "Table"-word letter-spacing variant on /04); 2015_16/02 is a best-surveyed result (46/47 counties, no code fix needed to get there) but roots one county's loss in a new bug class — a Rec/Dev subheader typo ("Rev" for "Rec" on 3 of 5 column-pairs) plus this table's own "absorption"-less column naming, stacking exactly the way 4a-4d predicted; 2015_16/03 is the worst county-coverage result since /02 (41/47) but all 6 losses fully root-caused across three causes — a brand new "Table.N:" dot-glued caption variant (which doesn't just skip 4 real tables but silently misattributes them onto the wrong county via fill-forward), a third cross-era recurrence of the 13-column-exclusion bug, and a brand new bug class where a genuinely-4-metric-pair table (no Absorption Rate column at all) passes header detection but has every row silently dropped by a hard-coded `len(row) < 11` check; 2015_16/04 (45/47 counties) recurs the "Table.N:" caption bug a second time (Makueni→machakos) and finds a brand new glued-county-name caption variant (Laikipia→kwale), plus a page-specific pdfplumber cell-merging glitch on kilifi's own table unrelated to county attribution; 2016_17/02 (44/47 counties) finds two brand new caption-gluing variants — an accented character (Murangá) breaking the caption regex's ASCII-only character class, and a missing space *after* "County" ("CountyBudget", mirroring 2015_16/04's missing-space-*before* variant) — both fill-forward-misattributed (Murang'a→mombasa, Tharaka Nithi→tana river), plus a second cross-era recurrence of the "DVT." Rec/Dev abbreviation bug (first seen 2014_15/03 West Pokot) dropping Turkana entirely; 2016_17/03 is the best county-coverage result of Phase 4e yet (46/47, zero misattribution) with its one loss (Nairobi City) a second confirmed instance of the `len(row) < 11` silent-drop bug, this time from only the Dev half of one metric-pair going missing (10 columns, not 9 or 11); 2016_17/04 is the worst Phase 4e result yet (30/47 counties) — the "Table.N:" dot-glued caption bug recurs at its largest scale so far (16 of 47 tables, up from a prior max of 4), a new fully-glued "TableN:" sub-variant (no separator at all) is found, and Busia uncovers a brand new silent-drop bug class where a table's header rows and data rows split across a page boundary so that neither half is individually recognizable as a department table; 2017_18/01 (44/47 counties) is the first Phase 4e result with zero pipeline bugs at all — its 3 missing counties (Marsabit, Tana River, Wajir) are confirmed by the PDF's own narrative text as a genuine no-data-submitted gap, not an extraction defect, a third real-world instance of the "some counties just have no department table this quarter" finding first established in Phase 4's misattribution investigation; 2017_18/03 is the worst Phase 4e result of all (0/47 counties, every one of 47 tables logged "for None") — a brand new, third county-heading style neither existing pattern covers: a clean, well-formed 14pt section heading of the literal form `"<N>.<N> <County> County"` (e.g. "3.9 Isiolo County") with no "Government of" phrase anywhere (ruling out the primary pattern) and not a table caption either (ruling out the `Table 3.X:` fallback) — confirmed consistent across 10+ spot-checked counties, not a one-off; 2017_18/04 (the annual report occupying the "Q4" slot, not a true quarterly) is the best Phase 4e result yet (46/47 counties, zero misattribution) and resolves the open question of whether it's in scope — it is, and despite carrying the same bare `"<N>.<N> <County> County"` chapter headings as 2017_18/03, its department tables each carry their own `"Table 3.X: <County> County, Budget Performance by Department"` caption (the 2016_17-style fallback), which 2017_18/03's tables conspicuously lack — the structural difference that explains why one succeeds and the other fails completely; its one loss (Kitui) is a third cross-era recurrence of the 13-column-exclusion bug (now confirmed in 2014_15, 2015_16, and 2017_18), compounded by a `"Table3.X:"` fully-glued caption (no separator at all, first seen 2016_17/04) that would have blocked the caption fallback too had the column-count rejection not already dropped the table first; 2018_19/01 (44/47 counties) opens the 2018_19 range and finds a new caption-gluing variant — a space *before* the colon (`"Table 3.16 :"`) — fill-forward-misattributing Kericho onto kakamega and Meru onto marsabit, plus a fourth real-world "no department table this quarter" gap (Tana River), this time confirmed directly by the PDF's own narrative text ("The County did not incur expenditure during this reporting period"); 2022_23/02 (twenty-seventh PDF surveyed, opening 2022_23 beyond the already-pinned Q1 baseline) is 47/47 counties, zero misattribution, but finds a brand new merge-architecture gap — tharaka nithi's department table genuinely spans three consecutive pages (512-514, not the usual two), and since `_merge_consecutive_continuations()` only ever merges one pair of tables at a time, the orphaned third page (1 department, "Livestock, Veterinary and Fisheries Development", plus the real TOTAL row) is left standalone and then falls victim to 2018_19/03's already-known `find_data_start_row()` "dev"-substring bug in its most severe form yet — since this standalone table has exactly one real data row, the bug doesn't just misalign a start index but erases the department entirely, with zero validation warning (the empty resulting `dept_records` list skips `validate_totals()` outright); separately, migori's own TOTAL row carries a second confirmed instance of 2021_22/04's double-comma `clean_numeric()` typo (`'7,027,54'` for `'7,027.54'`), this time landing in a TOTAL row rather than a department row, producing a ~100x-inflated reported total that explains this run's largest new validation mismatch; the remaining dozen new issues (meru, narok) fit the already-established genuine-source-arithmetic-error pattern; 2022_23/03 (twenty-eighth PDF surveyed) is 46/47 counties, zero misattribution, but loses Turkana entirely to a fourth cross-era recurrence of the 13-column-exclusion bug (first seen 2014_15/03, then 2015_16/03 and 2017_18/04) — Turkana's own county-heading detection works fine in isolation, so this is a pure column-count rejection, not a misattribution; separately, homa bay's table produces the worst instance yet of 2018_19/03's `find_data_start_row()` "dev"-substring bug — for the first time it drops two consecutive departments in one table ("Agriculture and Livestock Development" and a second department whose name contains "Talent Development"), since the substring check keeps re-triggering on each successive "dev"-named row until it finally lands on one without the substring; taita taveta's 19 expenditure-ratio mismatches are a third confirmed instance of the Exchequer-Issues-duplicated-as-Expenditure column bug (first seen nairobi city, 2021_22/02); lamu's 3 Rec-column total-row mismatches are a newly-observed genuine source defect where the PDF's own printed Total row is missing leading digit groups (verified by hand-summing the department rows, which match the pipeline's own computed sums); and uasin gishu's 6 total-row mismatches trace to a page-specific pdfplumber cell-merging glitch that fuses the TOTAL row's department-name cell with the prior row's and garbles its numeric cells (confirmed via direct raw-table inspection of page 563); the remaining 2 new issues (kiambu's `expenditure_rec` total-row mismatch, siaya's `exchequer_rec` total-row mismatch) were not individually inspected per the survey's lightweight bar; 2022_23/04 (twenty-ninth PDF surveyed, completing the 2022_23 range) is 46/47 counties, zero misattribution, but loses Tana River entirely — the first total (not partial) county loss from the Busia/bungoma/kakamega page-split bug family (now confirmed a fourth time): Tana River's header-carrying page (614) has zero data rows of its own, and the page carrying all 15 real departments plus the Total (615) is completely headerless, so it's never even recognized as a department-table candidate; separately, the 2022_23/02 tharaka-nithi merge-architecture gap (only one pair of continuation pages ever gets merged) recurs three times in this single PDF — homa bay, turkana, and uasin gishu each have a genuine 3-page table with an orphaned third page — but unlike tharaka nithi's silent erasure, turkana's and uasin gishu's orphan pages both extract cleanly and instead produce spurious `validate_totals()` mismatches (their small orphan-page department subsets checked against the real whole-table grand total), while homa bay's orphan page also compounds with the `find_data_start_row()` substring bug, this time triggered by the literal keyword `'department'` (a first) on one row and the familiar `'dev'`-in-"Development" on the next, dropping 2 of its 14 real departments; kiambu's 4 total-row mismatches trace to a duplicate "County Assembly" row printed twice in the source table (same genuine-duplicate-row pattern as the original 2020_21/03 baseline's trans nzoia finding); nairobi city's and siaya's single-field mismatches are each off by almost exactly 10x, consistent with a dropped/added zero in the source Total row; the rest (makueni, nyeri, kilifi, nyamira total-row sums; kericho/kisii/kwale/siaya/wajir ratio mismatches) fit the already-established genuine-source-arithmetic-error pattern and weren't dug into further per the survey's lightweight bar; 2023_24/01 (thirtieth PDF surveyed, opening the 2023_24 range) is 45/47 counties, zero misattribution, but finds a new mirror-image sub-variant of the `len(row) < 11` metric-pair-missing bug family plus a sixth instance of the spurious-extra-column bug — kakamega's own table (page 168) is genuinely 9 columns, missing the entire Expenditure-to-Exchequer-Issues ratio pair rather than Absorption Rate (the mirror image of 2015_16/03's Turkana, the first confirmed instance of this family, which was missing Absorption instead), while kisumu's own table (page 225) is genuinely 10 columns, missing only the Dev half of that same ratio pair (subheader `[None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Rec', 'Dev']`, two 'Rec's back-to-back) — the identical signature as 2016_17/03's Nairobi City, a third confirmed cross-PDF occurrence; both counties' own headings are detected correctly (no misattribution), and both tables simply have every data row silently dropped by the hard-coded 11-column floor, with zero validation warning either way. Separately, this PDF's own Nairobi City table (pages 379-380) carries a sixth instance of the spurious-extra-column bug family, in the same Exchequer Issues Rec/Dev-pair location as mandera 2021_22/03 (subheader `[None, 'Rec', 'Dev', 'Rec', None, 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev']`) — both page fragments are 12 columns, so `is_continuation_table()` rejects the merge outright (`Not standard department tables: 12 and 12 columns`), and each page is processed independently: the fixed-index shift corrupts `exchequer_dev` through `absorption_rate_dev` for all ~19 departments (confirmed via 12 flagged `dev` absorption-rate mismatches, e.g. County Public Service Board's calculated 68.7% vs. its own shifted "reported" 5.4%), and because the merge never happens, the 3-department first fragment (no Total row of its own, page 379) is checked separately from the 16-department second fragment against the real, page-380-only grand Total — producing 4 of this run's new total-row mismatches (budget_rec/dev, exchequer_rec, expenditure_dev), a new total-row-mismatch shape (merge blocked by a spurious column, not an orphaned continuation page) distinct from every prior cause. Separately, samburu's own printed Total row (page 461) is a newly-observed genuine source-document defect: it reprints the first department's own row (County Executive: 500.20/16.26/81.69/-/81.69/-) verbatim across every monetary field instead of computing an actual sum, with only the ratio/absorption fields independently calculated (98.4%/21.3% vs. County Executive's own 100.0%/16.3%) — confirmed via direct raw-table inspection, fully explaining the run's largest total-row gap (department sum 4729.2 vs. reported "total" 500.2, a ~9.4x mismatch, on 4 fields). The rest (laikipia, muranga, nakuru, nyamira, turkana total-row sums; busia, embu, kajiado, lamu, makueni, tana river ratio/absorption mismatches) fit the already-established genuine-source-arithmetic-error pattern and weren't dug into further per the survey's lightweight bar; 2023_24/02 (thirty-first PDF surveyed) is 46/47 counties and finds a new escalation of the spurious-extra-column bug family plus a second cross-quarter instance of 2023_24/01's blocked-merge sub-variant — Nairobi's own table (page 421) carries two independent phantom columns plus a trailing empty one, pushing it to 14 columns, past even the already-known 13-column-exclusion window, so it's rejected outright before any header check runs and the whole county is lost with zero validation warning (the first instance of this bug family causing total, not partial, loss); isiolo's table (pages 150-151) carries the identical blocked-merge spurious-column signature first seen on nairobi city 2023_24/01, now confirmed recurring in the very next quarter, and its fixed-index shift accounts for 28 of this run's 81 new issues by itself (5 total-row + 23 department-level ratio/absorption mismatches, confirmed by hand-summing the shifted fields); the rest (bungoma's 6-field total-row mismatch, plausibly a continuation of its own recurring per-county source-issue history from 2018_19/04 and 2019_20/03-04; plus homa bay, kakamega, kisumu, machakos total-row sums and baringo, homa bay, kajiado, kwale, machakos, nyeri, tana river, turkana, wajir ratio/absorption mismatches) fit the already-established genuine-source-arithmetic-error pattern and weren't dug into further per the survey's lightweight bar; 2023_24/03 (thirty-second PDF surveyed) is 46/47 counties and finds a new, most-severe-yet escalation of the page-specific pdfplumber cell-merging glitch family (first seen kilifi 2015_16/04, then uasin gishu 2022_23/03) — taita taveta's own table (page 529), confirmed clean and well-formed via a rendered page image, has 5 of 11 columns' numeric data glued onto the department-name cell as a single space-joined string on 12 of 13 rows, producing zero valid department records and total county loss with zero validation warning, worse than either prior instance of this bug class; the rest (5 bungoma total-row mismatches on budget_rec/dev, exchequer_rec/dev, expenditure_rec) plausibly continue bungoma's own recurring per-county source-issue history already flagged in 2018_19/04, 2019_20/03-04, and 2023_24/02, and weren't dug into further per the survey's lightweight bar. 2023_24/04 (thirty-third PDF surveyed, completing the 2023_24 range) is 46/47 counties and finds only recurrences of already-cataloged pipeline-bug families — nyandarua's total loss is a second cross-quarter instance of 2023_24/01's kakamega 9-column, missing-Expenditure-to-Exchequer-pair `len(row) < 11` sub-variant, and kilifi and kajiado both reproduce 2022_23/04's orphaned-continuation-page-checked-against-the-real-grand-total shape of the merge-architecture gap (kajiado also loses one department, "Lands, Physical Planning and Urban Development," to a fresh spurious-extra-column instance that blocks its merge) — plus three confirmed genuine source-document defects: a single undecimaled `'732,271'` typo in machakos's own expenditure_dev cell, a newly-observed duplicate-value pattern in busia's own ratio columns, and a clean, verified one-row-ahead misalignment in turkana's, nairobi city's, and makueni's own printed ratio columns (recurring identically across all three counties in this one PDF); 2024_25/02 (thirty-fourth PDF surveyed, opening 2024_25 beyond the pinned Q1 baseline) is 46/47 counties and finds only recurrences of already-cataloged pipeline-bug families — west pokot's total loss is a third instance of the 9-column missing-ratio-pair `len(row) < 11` sub-variant, marsabit's near-total-zero total-row mismatches are a further instance of the blocked-merge spurious-column shape (Exchequer pair position), nairobi city and nakuru both hit a new column-position variant of the same family (spurious column in the Absorption pair, this time severe enough to block a merge rather than just blank one field, both in the same PDF), and bungoma and kisumu both reproduce 2018_19/03's `find_data_start_row()` "dev"-substring bug on their own first data row (department names containing "Development"); 2024_25/03 (thirty-fifth and final PDF surveyed, closing Phase 4e) is 44/47 counties and finds two brand new bug classes — a header-wording variant ("Exchequer Received," for "Exchequer Issues", and "Expenditure to (%)" / "Expenditure Exchequer (%)" for "Expenditure to Exchequer Issues (%)") that drops kajiado and taita taveta below the 5/6-pattern threshold despite both being well-formed 11-column tables, and bomet's entire county silently scaled 1,000,000x too small because its own header genuinely reads plain "(Kshs.)" while its printed values are already in millions (the inverse of the Phase 4b unit bug) — plus nandi's total loss to a genuinely reduced 7-column source table (no Expenditure or Absorption columns at all) and a bungoma total-row recurrence; none fixed yet by design; Phase 4f (bug catalog consolidating Phase 4e's 35 findings into 21 fix-ready bug classes, prioritized P0/P1/P2 by instance count and severity, with a suggested fix order) now complete; Phase 4g fix cycles 1-7 now complete (cycle 6: catalog bug #7, the multi-page merge-architecture gap in `_merge_consecutive_continuations()`, fixed via a nested while-loop that chains 3+-page continuation merges instead of a single one-pair lookahead — record counts for all 3 affected PDFs unchanged at 692/686/725 since the fix only eliminates false-positive `validate_totals()` warnings and corrects table grouping, not row recovery; kajiado (2023_24/04) remains open, blocked by the unrelated spurious-extra-column bug family; cycle 7: catalog bugs #11 + #12, Rec/Dev subheader and header-pattern detection fragility, fixed by widening `has_recurrent_development_structure()`'s Rec/Dev keyword tolerance and `is_department_table_header()`'s exact-pattern regexes plus a new `collapse_letter_spacing()` helper — recovers Vihiga (2015_16/02, 46→47 counties), Turkana (2016_17/02, 46→47), and kajiado+taita taveta (2024_25/03, 44→46), with Uasin Gishu's zero-Rec/Dev-signal instance deliberately left open); Phase 4g's setup pass (parallel extraction run across all 46 corpus PDFs via `multiprocessing.Pool`, freshly-verified rather than transcribed) now complete — `REGRESSION_BASELINES` in `test_department_regression.py` extended from 6 to 40 floored PDFs, 5 PDFs excluded as genuine data-availability gaps (2013_14 all 4 quarters + 2014_15/01: no department tables in source; 2017_18/02: no county PDF exists this quarter), and 1 new, not-yet-cataloged crash found (2020_21/01: pdfminer `PSSyntaxError` on a malformed content stream aborts extraction outright, needs its own fix before it can be floored); `KNOWN_SOURCE_ISSUES.csv` left untouched this pass — re-reading the Bug Tracker's Open bullets for candidates found samburu 2023_24/01's Total row and garissa 2021_22/02's `expenditure_rec` gap as the closest, but neither is actually backed by a rendered-page-image check in its own TODO.md write-up (both are raw-table-inspection level only), so neither clears the CSV's own bar; several other named findings (meru, narok, lamu, taita taveta, kiambu, nairobi city, wajir) are in the same boat — real but still needing page-level re-verification before they qualify — see Phase 4g section below)_

## Scope

County-level department budget data is only published from **FY2013_14** onward
(devolution). 2011_12 and 2012_13 only have `national/` PDFs, no `county/` PDFs —
they are out of scope for this pipeline.

Confirmed corpus: **46 county PDFs**, 2013_14 through 2024_25:

| Year | Quarters |
|------|----------|
| 2013_14 – 2016_17 | 4 |
| 2017_18 | 3 (no Q4) |
| 2018_19 – 2023_24 | 4 |
| 2024_25 | 3 (so far) |

Page counts range from 80 (2013_14 Q1) to 642 (2024_25 Q1) — an 8x spread,
which is concrete evidence the report format has drifted significantly across
the corpus. Treat cross-year generalization as real work, not a formality
(OSR needed several fallout-fixing passes for the same reason — see its git
history: `_analyze_headers()` column-mapping collisions, sub-header
reclassification, etc.).

## Current Status (verified 2026-09-16, not assumed from old notes)

Only **1 of 46 PDFs** (2020_21 Q3) has been developed/tested against. On that
PDF:

- ✅ **County detection bug fixed and verified 2026-09-17.** Root cause:
  Taita Taveta's own section heading in this PDF (page index 319) reads
  "3.40 Government of Taita Taveta" — genuinely missing the word "County"
  that every other county's heading has at the identical font size (14.0).
  Confirmed via isolating font==14.0-only words on that page vs. a
  known-good comparison page (Laikipia), and via a full-document scan
  showing no other county heading in the 400+ page PDF omits "County".
  Not a pdfplumber artifact — the source document itself is inconsistent.
  Fix: `detect_county_heading()`'s regex now makes "County" optional
  (`(?:County\s+)?Government\s+of\s+(...)`); the fuzzy-match-against-the-
  47-official-counties step downstream still rejects non-county matches
  (e.g. a hypothetical "Government of Kenya"), so loosening the regex
  didn't open up new false positives. Verified two independent ways: (1) a
  direct script confirming `find_department_tables()` now returns 47
  tables / 47 unique counties / 0 duplicates / taita_taveta present, and
  (2) the full `test_department_table_detection` pytest test (which
  actually runs its duplicate/missing-county assertions now — see Process
  note) passing cleanly. Regression-covered by a new case in
  `test_sequential_county.py::test_county_government_pattern`. All 4 tests
  in `test_sequential_county.py` pass (93s).
- ✅ Sequential county-heading detection with page-continuation merging works
  for the other 45 counties
- ✅ Row extraction into the 11-column rec/dev structure works
- ✅ Ratio validation exists: `validate_department_data()` recomputes
  absorption rate and expenditure-to-exchequer ratio and flags mismatches
- ✅ `clean_numeric()` now handles malformed numbers (`'66 .21'`, `'3..11'`,
  and comma-used-as-decimal-point like `'48,75'`) — fixed 2026-09-16,
  deduplicated into one module-level function, covered by
  `test_clean_numeric.py` (18 cases, runs in <1s, no PDF needed)
- ✅ Total-row cross-validation added 2026-09-16: `find_total_row()` +
  `validate_totals()`, wired into `extract_all_departments()`. Originally
  flagged 12 county-level sum mismatches; nandi's (~2x every additive field)
  turned out to be a real bug (see Resolved below), not a data issue. After
  that fix, **6 remain**, all confirmed via rendered-page-image inspection
  to be genuine source-document errors — see `KNOWN_SOURCE_ISSUES.csv`.
- ✅ Validation tolerance fixed 2026-09-16: `validate_department_data()`'s
  absorption-rate and expenditure-ratio checks used a fixed ±1.0 percentage
  point tolerance, which falsely flagged counties whose ratios run into the
  hundreds/thousands of percent (e.g. reported 5785.4% vs calculated
  5700.0% — 85pp absolute but only 1.5% relative). Now
  `max(1.0, 0.02 * abs(reported_value))`, mirroring `validate_totals()`'s
  existing 2% relative tolerance. Covered by
  `test_validate_department_data.py` (4 cases).
- ✅ **Every remaining mismatch on this PDF is now root-caused, not just
  flagged.** Absorption/ratio mismatches went from 34/44 (pre-tolerance-fix)
  to 29/29 (current, re-verified 2026-09-16 via a fresh full-PDF run — an
  earlier intermediate count of 34 was stale). Combined with the 6 total-row
  mismatches, that's 64 items total, all confirmed genuine source-document
  errors via a rendered-page-image inspection method (`page.to_image()`,
  bypassing pdfplumber's extraction entirely) — **not** our extraction code.
  Full detail, per-item cause, and the specific page used to verify each one
  is in `department/KNOWN_SOURCE_ISSUES.csv`. Cause breakdown: 34 kilifi
  items (whole-Kshs-million display rounding vs. unrounded internal ratio
  calc), 15 wajir items (entire Rec-ratio column printed at ~1/10 scale),
  11 items of one-off internal inconsistency (garissa, turkana, uasin
  gishu), 2 turkana total-row rounding-accumulation gaps, 1 trans nzoia
  duplicate-value row, 1 west pokot total-row-doesn't-match-its-own-rows
  error.
- ✅ **`test_county_identification.py` deleted (2026-09-17), not just left
  failing.** Re-verified independently before deleting (user explicitly
  asked for this rather than trusting this file's own prior claim):
  (1) `grep -rn "extract_county_name"` across `Govt Spending/` showed zero
  callers outside that test file; (2) `grep -rn "COUNTY_PATTERNS"` found
  zero matches anywhere, including inside `extract_county_name()` itself
  (the name it references at the old line 403); (3) actually running the
  file reproduced `NameError: name 'COUNTY_PATTERNS' is not defined` in
  exactly the 2 tests already flagged here as pre-existing failures. The
  other 6 "passing" tests in that file passed vacuously — zero `assert`
  statements (pure prints) or empty TODO-stub placeholders. Dead code,
  confirmed three independent ways, then removed.
- ✅ **Test suite converted to real, decoupled pytest tests (Phase 2,
  2026-09-17).** All `department/*.py` test files now use real `assert`s
  (no more `return True`/`return False`, which pytest doesn't fail on) and
  a shared `conftest.py` (`placeholder_pdf_path` / `real_pdf_path`
  fixtures, same fix OSR applied in
  `revenue-extraction/test_extract_revenue.py`, commit `b4eee89`) so tests
  that only exercise pure logic on synthetic data don't need the real
  ~400-page PDF corpus at all. `pytest.ini` registers an `integration`
  marker for the tests that do need it, so
  `pytest department/ -m "not integration"` runs in ~5s and
  `pytest department/ -m integration` (real PDF, ~10 min total) is a
  separate, explicit pass. `test_process_department_debug.py` and
  `test_department_extraction.py`'s investigative/debug-only functions
  (`debug_show_all_detected_tables`, `debug_merge_effectiveness`,
  `test_consecutive_page_hypothesis`) were deleted as superseded — their
  conclusions are implemented in `find_department_tables()` and covered by
  `test_department_table_detection`'s 47-unique/0-duplicate assertions.
- ✅ **New bug found and fixed this pass: department-name hyphenation
  corruption (2026-09-17).** `clean_department_name()`'s whitespace
  collapse turned a line-wrapped cell's embedded newline (e.g. `"Devel-
  \nopment"`, already merged into one string by pdfplumber) into a plain
  space, and nothing rejoined the hyphen before the per-word `.title()`
  step title-cased both fragments separately — e.g. `"Lands, Housing &
  Urban Devel- Opment"` instead of `"...Development"`. Affected **177 of
  678 records (26%)** in the pre-fix `test_department_data.csv`. Fix: one
  regex before the title-case step,
  `re.sub(r'(\w+)-\s+(\w+)', r'\1\2', cleaned)` — a hyphen immediately
  followed by whitespace can only be this artifact, since a genuine
  mid-word compound like "Co-Operative" never has a space after the
  hyphen. Verified against all 177 real corrupted names plus the
  "Co-Operative" negative case. `test_department_data.csv` and the 6
  affected rows in `KNOWN_SOURCE_ISSUES.csv` (`department` values, e.g.
  "Trade, Tourism and Enter- Prise" → "Trade, Tourism and Enterprise") were
  regenerated/corrected accordingly. Regression-covered in
  `test_department_data_structure.py`'s Test 5.
- ✅ **`KNOWN_SOURCE_ISSUES.csv` wired into validation output (2026-09-17).**
  Added `year`/`quarter` columns (backfilled `2020_21`/`03` for all 64
  existing rows — quote quarter as `03`, not `3`, when editing this file by
  hand or via pandas without `dtype=str`, or the leading zero silently gets
  dropped on the next read/write round-trip). `validate_totals()` and
  `validate_department_data()` now build structured issue records
  (`county`, `department`, `field`, `mismatch_type`, `calculated_or_summed`,
  `reported`) instead of only formatted strings, and classify each one as
  known (matches a `(year, quarter, county, department, field)` row in the
  CSV) or new. `validate_department_data()`'s returned dict now also
  exposes `known_issue_count`, `new_issue_count`, and
  `new_data_quality_issues` (just the unexplained ones — what Phase 3/4
  rollout should actually look at) alongside the existing
  `data_quality_issues` (all of them). Re-running extraction on the
  2020_21 Q3 baseline confirms exactly `64 known / 0 new` — i.e. every
  mismatch Phase 1 root-caused is still recognized as known, and nothing
  new has regressed in. Regression-covered in
  `test_validate_department_data.py`.
- ✅ Path/cwd inconsistency fixed 2026-09-16: all scripts and the README now
  assume cwd = `Govt Spending/`
- ⚠️ 5 of 46 PDFs sampled beyond 2020_21 Q3 (Phase 3, 2026-09-17: one Q1 per
  era — 2013_14, 2016_17, 2019_20, 2022_23, 2024_25). Cross-year format
  drift is real and confirmed, not "probably fine" — see Phase 3 summary
  below for the full breakdown. The other 41 PDFs are still untried; Phase
  4 is where they get exercised.

**Process note:** two claims in this file were wrong earlier today (county
detection "solved" after checking only 1 PDF; then "47/47 confirmed, no
duplicates" based on a test that aborted before its own duplicate check ran).
Going forward: don't mark something verified unless the specific assertion
that checks it actually executed and passed — a script printing "PASSED" for
an earlier line doesn't mean a later assertion in the same function ran.

`extract_departments.py`, `test_sequential_county.py`, and
`test_validate_department_data.py` are already tracked/modified in git (from
the Phase 1 commit `ae945ca`); `conftest.py`, `pytest.ini`, and
`test_department_data_structure.py` are new/untracked. Not "everything
untracked" as this file previously claimed. Nothing from this session has
been committed yet — that's a decision being surfaced to the user, not made
here (see Phase 6).

---

## Bug Tracker

Scannable status for every concrete bug/data-quality issue found so far.
Each line is deliberately short — the narrative section it points to has
the full "why" and how it was confirmed; don't duplicate that here, and
don't check something off without updating (or already having) that
narrative entry, per this file's own process note above (a checkbox with
no backing evidence is exactly how the 2014_15 scope claim went wrong).

### Fixed
- [x] `clean_numeric()` dropped rows on spaces-in-numbers / double periods — fixed 2026-09-16 (Phase 1 item 1, Resolved)
- [x] Nandi phantom total-row double-counted as a 14th department — fixed 2026-09-16 (Resolved)
- [x] Turkana comma-used-as-decimal-point parsed as thousands separator — fixed 2026-09-16 (Resolved)
- [x] Validation tolerance too tight for ratios in the hundreds/thousands of percent — fixed 2026-09-16 (Phase 1 item 3, Resolved)
- [x] Stale `nairobi` vs `nairobi_city` reference in tests — fixed 2026-09-16 (Resolved)
- [x] cwd/path inconsistency across scripts and README — fixed 2026-09-16 (Phase 1 item 5)
- [x] `taita_taveta` county heading not detected (source PDF omits "County") — fixed 2026-09-17 (Phase 1 item 6, Resolved)
- [x] Department-name hyphenation corruption from line-wrapped cells — fixed 2026-09-17 (Resolved)
- [x] `is_department_table_header()` substring checks broken by in-cell newlines (e.g. "Exchequer\nIssues") — fixed 2026-09-17 (Phase 4a) — recovered 1 county in 2022_23 Q1, 4 in 2024_25 Q1
- [x] `is_department_table_header()` substring checks broken by mid-word hyphen line-wraps (e.g. "Expen-\nditure", "Absorp-\ntion") — fixed 2026-09-17 (Phase 4, see "4a-2" below) — recovered 1 more county in 2022_23 Q1 (44→45/47) and 2 more in 2024_25 Q1 (45→47/47, full coverage)
- [x] Units mismatch: 2024_25 headers read "(Kshs.)" (plain shillings) vs "(Kshs. Million)" elsewhere, no scaling logic existed — fixed 2026-09-18 (Phase 4b, see below)
- [x] 2016_17-era county heading uses a table-caption pattern (`"Table 3.3: Baringo County, ..."`), not `"County Government of X"` — no second detection path existed — fixed 2026-09-19 (Phase 4c, see below). Recovered all 47/47 counties, including the 4 (Elgeyo-Marakwet, Garissa, Kwale, Mandera) that didn't match Phase 3's exploratory scan.
- [x] 2015_16-era caption fallback missed 9 counties: caption line-wraps splitting "budget" from "performance"/"department" across two extracted lines (embu, machakos, samburu, kericho), plus typos/wording variants of "performance" (kilifi, trans nzoia, mombasa, nandi, kajiado) — fixed 2026-09-19 (Phase 4d, see below). Recovered all 47/47 counties, including embu, which was previously silently mislabeled as elgeyo marakwet.
- [x] 2019_20-era "misclassified as department tables" / "unreliable county co-location" claim (Phase 3) re-investigated against the current (4a/4b/4c-included) codebase — did not reproduce. 44/47 counties already correctly attributed with zero false positives; the 3 missing counties confirmed to be a genuine data-availability gap, not a bug — closed 2026-09-19 (Phase 4d, see below).

### Open
- [x] Marsabit-style header text with an inserted word ("Budget **Estimates** Allocation") breaks the `'budget allocation'` exact-substring check — found 2026-09-17 (Phase 3, 2022_23 era). No longer blocking Marsabit's detection in practice (the 4a-2 dehyphenation fix independently pushed it over the 5/6-pattern threshold via its other columns) — Fixed 2026-09-26 (Phase 4g fix cycle 7, catalog bug #12): the underlying substring-match fragility itself is now closed too, since `'budget\s+(?:\w+\s+)?allocation'` tolerates exactly this one-inserted-word shape directly (confirmed: `re.search(r'budget\s+(?:\w+\s+)?allocation', 'budget estimates allocation')` matches).
- [ ] bungoma (2024_25 Q1): 5 of 6 monetary total-row fields mismatch by ~3.6% — found 2026-09-18 while verifying Phase 4b, confirmed scale-invariant (not a unit-scaling artifact), not yet root-caused
- [ ] 2014_15 Q2: department names missing their first letter (e.g. "Ducation..." for "Education...", "Ocational" for "Vocational") — found 2026-09-17 (Phase 4 scope check), not yet root-caused
- [x] 2014_15 Q3: only 13 records extracted (vs. ~600-700 typical) — the old "different/smaller table shape" guess was wrong; root-caused 2026-09-19 (Phase 4e, second PDF surveyed) to the same detection-pipeline breakdown as 2014_15/02, not a smaller report. See Phase 4e below for detail.
- [ ] Per-era "new (unexplained)" validation issue counts from Phase 3/4 sampling not yet investigated: 2016_17 (75, post-4c-fix), 2019_20 (26), 2022_23 (55, pre-4a-fix), 2024_25 (40, post-4a-fix), 2015_16 (32, post-4d-fix), 2018_19/01 (37, Phase 4e) — unknown how many are genuine source errors (like the 2020_21 baseline's 64, already in `KNOWN_SOURCE_ISSUES.csv`) vs. real extraction bugs. Three specific ones pulled out of this pile and given a first look in the 4d addendum below:
- [ ] Laikipia (2019_20 Q1): `expenditure_rec` for "County Health & Sanitation Services" reads `'14,658,73'` in the raw table, likely a dropped trailing digit in the source PDF (should be ~`14,658,730` ≈ 14.66M) — found 2026-09-19 (Phase 4d addendum), inferred from surrounding budget/exchequer/absorption figures, not yet confirmed via page-image rendering
- [ ] Nairobi City / Homa Bay (2019_20 Q1): `absorption_rate_rec` column looks row-shifted by one — each row's reported value matches the row *above* it's correctly-calculated value — found 2026-09-19 (Phase 4d addendum), possible pdfplumber row-alignment artifact from multi-line department-name cells, not yet confirmed via page-image rendering; worth checking whether other PDFs have the same issue before Phase 4e's full rollout
- [ ] Tana River (2015_16 Q1): 10 `rec`-column absorption/expenditure-ratio mismatches, some rows reconcile against their own budget/exchequer figures and some don't, no clean pattern found by hand — found 2026-09-19 (Phase 4d addendum), not yet inspected via page-image rendering
- [ ] **2014_15/02 — false-positive county-heading match on narrative prose.** `detect_county_heading()`'s primary `Government of X` regex has no anchor beyond `font_size >= 11`; this era's body paragraphs are also 12pt, and the sentence "The County government of Kakamega inherited high number of staff..." (page 93) matches it and gets treated as a real section heading. Since it's the only `Government of X` occurrence anywhere in this 400+-page PDF, `current_county` silently stays "kakamega" from page 96 through page 283 (pages 81-91 before it are `None`) — every real county's table in that entire span gets mislabeled. Same failure family as the fill-forward misattribution risk already flagged in 4a-2, but the trigger is a pattern-specificity gap, not a page-distance gap. Found 2026-09-19 (Phase 4e scope pass); not fixed — see Phase 4e below.
- [x] **2014_15/02 — no caption-detection path for this era's plain `"Table N: X County FY 2014/15 Budget and Expenditure by Department"` captions.** The existing caption fallback (added in 4c/4d) hardcodes a `Table\s+3\.\d+` dotted-section-number prefix, which this era never uses (`"Table 14:"`, not `"Table 3.14:"`). Found 2026-09-19 (Phase 4e scope pass) — **Partially fixed 2026-09-27 (Phase 4g fix cycle 9, catalog bug #9): number segment widened to `\d+(?:\.\d+)?`, un-hardcoding the dotted-only assumption.** 2→32 counties recovered (re-verified via direct re-extraction), but the original estimate that this alone would cover 43/47 was wrong: 15 counties are still missing. Of those, 4 have a cataloged cause below — Kiambu (mislabeled `"Figure 58"` instead of `"Table"`), Elgeyo Marakwet (caption omits "County"), Murang'a (caption omits "Budget") — plus Kisii/Mandera's mirrored-text bug (5 counties total across these 3 bullets). The other 10 (embu, kwale, makueni, migori, nyeri, samburu, taita taveta, tharaka nithi, uasin gishu, wajir) are new, uninvestigated as of this cycle.
- [ ] **2014_15/02 — `page.extract_tables()` clips the first character of every department-name cell**, confirmed on page 45 (Bomet): `page.extract_text()` correctly reads `"Health and Sanitation"` for the same row, but the table-cell extraction for that row reads `"ealth and Sanitation"`. Affects every row on that page (Health→ealth, Agri-Business→gri-Business, Water→ater, Education→ducation, Vocational→ocational, Road→oad, Works→orks, Lands→ands, Physical→hysical, Finance→inance, Culture→ulture, County→ounty ×2, Trade→rade, Energy→nergy). This is a table-cell-boundary bug in pdfplumber's grid detection for this era's table geometry — not the dehyphenation/whitespace-normalization issue `clean_department_name()` already handles. Explains the "2014_15 Q2: department names missing their first letter" item already in this list above (now root-caused, not just observed). Found 2026-09-19 (Phase 4e scope pass); not fixed — see Phase 4e below.
- [ ] **2014_15/02 — Kisii and Mandera's department-table pages render with every text string character-reversed** (confirmed via `page.chars`, not an extraction artifact of ours): the header row extracts as `'TNEMTRAPED'` (`"DEPARTMENT"` reversed), a department column reads `'htlaeH'` (`"Health"` reversed), values like `'59.72'` are `'27.95'` reversed, and the header row itself is the *last* row in extraction order instead of the first. Consistent with the source PDF's content stream drawing this specific table mirrored/rotated 180° (page-level `/Rotate` is 0, so it's not a simple page-rotation flag — the anomaly is baked into the content stream itself, confirmed identical on both Kisii's page (index 117) and Mandera's page (index 159)). This is a genuine source-document rendering anomaly, not a `KNOWN_SOURCE_ISSUES.csv`-style arithmetic mismatch — it blocks extraction entirely rather than producing a wrong value, so it doesn't fit that CSV's schema. Recovering it would need a detection heuristic (e.g. a reversed-header signature like `"TNEMTRAPED"`) plus a row-order / column-order / per-line-character-reversal transform. Found 2026-09-19 (Phase 4e scope pass); not fixed — see Phase 4e below.
- [x] **2014_15/02's missing-caption-detection-path bug confirmed to recur on 2014_15/03** (identical `"Table N: X County FY 2014/15 Budget and Expenditure by Department"` un-dotted caption style, e.g. "Table 16: Kiambu County...", "Table 50: West Pokot County...") — this is the *only* viable county-attribution signal in this quarter too: unlike 2014_15/02, /03 has zero `Government of X` occurrences anywhere (false-positive or genuine), so `current_county` stays `None`/`Unknown` for the entire 332-page document. First confirmed repeat of a 2014_15/02 bug class, per Phase 4e's explicit "does it recur across multiple PDFs" methodology. Found 2026-09-19 (Phase 4e, second PDF surveyed) — **Partially fixed 2026-09-27 (Phase 4g fix cycle 9, catalog bug #9): same regex widening as /02.** Direct re-extraction confirms the caption fix itself works correctly here (1→3 counties, same 39 records correctly re-attributed across 3 real tables instead of collapsing onto 1 wrong county) — but this PDF's real, much larger limiter is a separate, uncataloged bug: only 3 of this PDF's ~47 department-table pages are being *found* at all by the table-detection pipeline (root cause not yet investigated), so the caption fix can only ever attribute the handful of tables that do get found. Floor bumped 1→3 counties / 39 records to reflect the real (if small) improvement, but the PDF remains far below its ~47-county potential until the table-detection gap is fixed separately.
- [x] **Same bug confirmed a third time on 2014_15/04, plus a new variant: the word "Table" itself is letter-spaced, at a different split point on nearly every caption.** `extract_departments.py --year 2014_15 --quarter 04` produces `Counties: 1`, 622 records — matching Phase 3's original pre-4c note exactly. Direct-text scan of all 47 candidate department-table pages found 46/47 real captions in the identical un-dotted `"Table N: X County FY 2014/15 Budget and Expenditure by Department"` style already seen on /02 and /03 (e.g. "Table 5: Baringo County...", "Table 50: Wajir County..."), so the missing-caption-path fix already scoped for this era should cover /04 too once built. New wrinkle: the literal word "Table" is corrupted by a single inserted space whose position varies per caption and never repeats — confirmed `"Ta ble 5"` (Baringo), `"Tabl e 6"` (Bomet), `"Tabl e 8"` (Busia), `"Tab le 37"` (Narok), and more, no two identical, across 46 captions scanned. A caption regex anchored on the literal substring `"Table"` (as opposed to one already tolerant of arbitrary whitespace mid-word, e.g. `T\s*a\s*b\s*l\s*e`) would fail on nearly this entire PDF. One instance of the already-known 4d caption line-wrap bug also recurred here (Migori, p190: `"...Suplementary Budget and Expenditure by"` / `"Department"` split across two lines) — not new, but confirms that bug class isn't 2015_16-specific. Unlike 2014_15/02, no false-positive `Government of X` capture occurred (3 unrelated "government of" occurrences, none forming a valid county name). Found 2026-09-19 (Phase 4e, third PDF surveyed) — **Partially fixed 2026-09-27 (Phase 4g fix cycle 9, catalog bug #9): same number-segment widening as /02, plus a targeted `Tabl\s?e` fix for the single most common split position ("Tabl e").** 1→44 counties recovered (floor bumped 1→44, 622→624 records). 3 counties remain unrecovered: Baringo ("Ta ble") and Narok ("Tab le") use split positions this cycle's `Tabl\s?e` fix doesn't cover — only the space immediately before the final "e" is tolerated, not other mid-word positions — and Kilifi's own table page (117) has no caption at all (the nearest caption-like line, on page 116, is an unrelated "Fig ure 59" chart caption), so no regex fix can recover it; it would need a different signal entirely.
- [x] **2015_16/02 — Vihiga's own department table (page 340) rejected by `has_recurrent_development_structure()`'s `rec_count >= 3` threshold, because 3 of its 5 Rec/Dev column-pairs literally read "Rev" instead of "Rec" in the source PDF.** Confirmed via direct `is_department_table_header()`/`has_recurrent_development_structure()` calls on the extracted table: sub-header row is `['', 'Rec', 'Dev', 'Rev', 'Dev', 'Rec', 'Dev', 'Rev', 'Dev', 'Rev', 'Dev']` (2 "Rec", 3 "Rev", 5 "Dev") — `has_recurrent_development_structure()` only counts literal `'rec'` occurrences (2 < 3), so it returns `False` regardless of the exact-pattern-match score, and the table is dropped before county attribution is ever attempted. Compounds with a second, already-known bug class (2014_15/03's "this era's absorption column is never labeled 'absorption'"): this table's fifth metric pair is headed `"Expenditure to Annual Budget (%)"`, not `"Absorption rate (%)"` — genuinely a different (if related) ratio, not just reworded — so the `'absorption'` exact-pattern also never matches, leaving this table at 5/6 patterns *and* a failed Rec/Dev check, either of which alone would sink it. Unlike the caption-detection bugs above, this isn't a county-attribution problem at all — the table never reaches that code path. Found 2026-09-19 (Phase 4e, fourth PDF surveyed) — Fixed 2026-09-26 (Phase 4g fix cycle 7, catalog bug #11): `has_recurrent_development_structure()` now also counts `'rev'` toward the Rec count (2 "Rec" + 3 "Rev" = 5 ≥ 3), re-verified live against the real table (`pdf.pages[339]` of `2015_16/02/county/2015_16_02_county.pdf`) — the 5/6-pattern absorption-wording gap noted above was never actually blocking (5 ≥ the `>= 5` gate on its own), so only the Rec/Dev fix was needed here.
- [x] **2014_15/03 — `is_department_table_header()`'s column-count range excludes tables with exactly 13 columns.** — Fixed 2026-09-25 (Phase 4g fix cycle 1: widened `DEPARTMENT_TABLE_COL_RANGE` to `(9, 16)`, catalog bug #8). `expected_col_count_range = (9, 13)` is used as `len(table[0]) not in range(9, 13)`, and Python's `range(9, 13)` is `{9,10,11,12}` — 13 is silently excluded despite the comment ("allow some variation for formatting") implying it should be included. This era's tables sometimes render with 2 extra empty trailing columns (13 total instead of 11) from split/duplicated header cells. Confirmed on two genuine department tables that get rejected purely on column count, before header-pattern checks even run: page 150 (Kwale) and page 162 (Lamu), both 13-column. Likely a latent off-by-one affecting any era, not specific to 2014_15 — just first surfaced here. Found 2026-09-19 (Phase 4e, second PDF surveyed); not fixed — see Phase 4e below.
- [x] **2014_15/03 — this era's absorption-rate header never contains the word "absorption."** The column reads `"% OF EXPENDITURE TO BUDGET ALLOCATION"` instead — semantically the same ratio, but the `'absorption'` exact-substring pattern in `is_department_table_header()` never matches it in this era, anywhere. Confirmed on the one table that *did* pass detection (page 114, Kiambu — matched only 5/6 patterns, missing exactly this one), so it's survivable alone, but eats one of the two patterns of slack the 5/6 threshold allows — compounds badly with any other single-pattern breakage (see West Pokot below, which fails partly because of this). Found 2026-09-19 (Phase 4e, second PDF surveyed) — Fixed 2026-09-26 (Phase 4g fix cycle 7, catalog bug #12): the absorption pattern now also accepts `'expenditure\s+to\s+budget\s+allocation'` as an alternative, re-verified live against Kiambu's real table (`pdf.pages[113]`, page_number 115 — now 6/6 patterns, still correctly extracted).
- [x] **2014_15/03 — West Pokot's (page 319) ratio-column headers are letter-spaced** (`"% o f E x p e n d i t u r e\nto Exchequer\nIssues"` — a literal space between every character), which survives whitespace normalization (each single-char "word" stays a separate token) and breaks the `'expenditure to exchequer'` substring check even though the phrase is genuinely present. Combined with the era-wide missing-"absorption" issue above, this table matches only 4/6 patterns and is rejected. Same page's Rec/Dev sub-header row also reads `'REC.'/'DVT.'` instead of `'REC'/'DEV'` — "DVT." never contains the literal substring `'dev'`, so `has_recurrent_development_structure()` returns `False` independently of the pattern-count failure; either bug alone would have rejected this table. Not yet checked whether other counties in this PDF share the letter-spacing or DVT-abbreviation quirks. Found 2026-09-19 (Phase 4e, second PDF surveyed) — Fixed 2026-09-26 (Phase 4g fix cycle 7, catalog bugs #11 + #12): new `collapse_letter_spacing()` rejoins the letter-spaced text before pattern matching, the absorption alt-pattern (above) closes the missing-"absorption" gap, and `has_recurrent_development_structure()` now also counts `'dvt'` toward the Dev count — all three combined were needed, re-verified live against the real table (page_number 320, 0-indexed `pdf.pages[319]` of `2014_15_03_county.pdf` — the actual pdfplumber page index is 320, one past what this bullet originally cited as page 319).
- [ ] **2014_15/03 — Kiambu's own caption text (page 114) extracts as two overlapping copies interleaved character-by-character**: `"Table 16: KiaDmbeup aCroutmntye nFYt f2o0r14 t/h15e B Tudhgiertd a nQd uEaxpretnedri tourfe F bYy D 2ep0a1r4tm/1e5nt for the"` is literally two near-identical caption strings (`"Table 16: Kiambu County FY 2014/15 Budget..."` and `"...Department for the Third Quarter..."`) with their characters zippered together — consistent with two overlapping text-drawing operations in the source content stream, not a pdfplumber artifact of ours. Doesn't block the table-extraction path (which reads cells, not this caption line) but would break any future caption-regex fix for this era's missing-caption-detection-path bug (above) if it doesn't also handle de-interleaving. Found 2026-09-19 (Phase 4e, second PDF surveyed); not fixed — see Phase 4e below.
- [x] **2015_16/03 — new caption variant `"Table.N:"` (a literal period glued directly after "Table", no space, before the section number) breaks `_detect_county_from_caption()`'s `Table\s+3\.\d+` regex** — Fixed 2026-09-25 (Phase 4g fix cycle 2, catalog bug #2; re-verified Bungoma/Isiolo/Migori/Kisii all un-merge correctly, floor bumped 42→46 counties, 585 records unchanged), and — worse than a silent skip — the resulting real table then gets swallowed by the existing fill-forward `current_county` state and silently appended onto the *previous* correctly-detected county's records. Confirmed on 4 of 47 tables: `"Table.3.9: Bungoma County, ..."` (p66, its 13 rows landed inside `bomet`, 26 total records), `"Table.3.27: Isiolo County, ..."` (p106, landed inside `homa bay`, 26 total), `"Table.3.81: Migori County, ..."` (p231, landed inside `meru`, 25 total), `"Table.3.48: Kisii County, ..."` (p155, landed inside `kirinyaga`, 24 total — see the next item for why these specific merged-in rows are also corrupted). Not an era-wide shift — other captions in the same PDF (e.g. Trans Nzoia's own, `"Table 3.126:"`) use normal spacing, so this is a per-page source inconsistency. A fourth confirmed real-world trigger for the fill-forward-misattribution failure mode (after 4a's disproven hypothesis and 4d's Embu/Elgeyo-Marakwet case) — this time from a caption-regex gap rather than a missing heading. Found 2026-09-19 (Phase 4e, fifth PDF surveyed); not fixed — see Phase 4e below.
- [ ] **2015_16/03 — Kisii's own department table (page 155) extracts with numeric fragments embedded in the department-name column** (e.g. `"Health Services 968 39 1,862 90"` instead of `"Health Services"`), confirmed via direct `page.extract_tables()` inspection — the source page's own multi-line row layout put numeric text on a line that pdfplumber's cell-merging associated with the department-name column instead of the value columns. Independent of, and would need its own fix beyond, the caption-regex bug above (which is the reason this table isn't even attributed to kisii currently). Not yet investigated whether other pages share this row-layout quirk. Found 2026-09-19 (Phase 4e, fifth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2015_16/03 — third confirmed instance of the `is_department_table_header()` 13-column exclusion bug** — Fixed 2026-09-25 (Phase 4g fix cycle 1, catalog bug #8; re-verified Trans Nzoia recovered, floor bumped 41→42 counties). (`range(9, 13)` = `{9,...,12}`, silently excludes 13), this time on Trans Nzoia's own table (page 337), whose caption is well-formed (`"Table 3.126: Trans Nzoia County, ..."`) but whose header renders as 13 columns because pdfplumber splits an extra empty column into the Absorption-rate header/Rec-Dev pair. Rejected on column count before header-pattern checks run, so the table never becomes a candidate — not misattributed like the caption-bug cases above, just silently dropped with nothing landing anywhere for Trans Nzoia. Now confirmed in two unrelated eras (2014_15/03's Kwale/Lamu, this PDF) — strengthens the case that this is a general off-by-one worth fixing on its own rather than waiting for more instances. Found 2026-09-19 (Phase 4e, fifth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2015_16/03 — a genuinely-shorter table structure (fewer than 5 metric-pairs) passes header detection but then has every row silently dropped by a hard-coded column-count check.** Turkana's own table (page 344) has a normal, well-formed caption and passes `is_department_table_header()` (9 columns, within the existing `range(9, 13)`), but this table genuinely reports only 4 metric pairs (Budget, Exchequer, Expenditure, %Expenditure-to-Exchequer) — no Absorption Rate column exists in the source at all, confirmed via direct `page.extract_text()` (not a pdfplumber grid-splitting artifact like the Trans Nzoia case above). Every data row is 9 elements long, so `process_department_table()`'s `if not row or len(row) < 11: continue` (extract_departments.py:1059, hard-coded assuming all 5 metric pairs always exist) skips all 16 rows — the table shows up in the "Found"/"Processing" log lines but silently contributes zero records, functionally indistinguishable in the log from a table that worked. First confirmed instance of this bug class. Found 2026-09-19 (Phase 4e, fifth PDF surveyed). Fixed 2026-09-26 (Phase 4g fix cycle 5, catalog bug #6; re-verified Turkana recovered, floor bumped 46→47 counties, 587→601 records).
- [x] **2015_16/04 — new caption variant: county name glued directly onto "County" with no space** (`"Table 3.60: LaikipiaCounty, FY 2015/16 Budget Performance by Department"`, page 166) — Fixed 2026-09-25 (Phase 4g fix cycle 2, catalog bug #2; re-verified Laikipia un-merges from kwale, floor bumped 45→47 counties, 604 records unchanged). Previously broke `_detect_county_from_caption()`'s regex, which required whitespace between the captured name and the literal word "County". Laikipia's own table extracts fine but got fill-forward-misattributed onto kwale (kwale ends up with 22 records — its own ~11 plus laikipia's ~11). Found 2026-09-19 (Phase 4e, sixth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2015_16/04 — second confirmed instance of 2015_16/03's "Table.N:" dot-glued-after-"Table" caption bug** — Fixed 2026-09-25 (Phase 4g fix cycle 2, catalog bug #2; same fix as the entry above, re-verified Makueni un-merges from machakos), this time on Makueni's own caption (`"Table.3.69: Makueni County, FY 2015/16 Budget Performance by Department"`, page 185). Same consequence: Makueni's own table extracts fine but gets fill-forward-misattributed onto machakos (machakos ends up with 28 records — its own ~14 plus makueni's ~14). First cross-PDF recurrence of this bug class — worth prioritizing as a real fix soon rather than waiting for a third instance. Found 2026-09-19 (Phase 4e, sixth PDF surveyed); not fixed — see Phase 4e below.
- [ ] **2015_16/04 — new bug class: a page-specific pdfplumber cell-merging glitch glues two adjacent numeric columns into one cell and drops a third, on kilifi's own table (page 126) only.** Every data row's `expenditure_dev` cell contains two space-separated numbers instead of one (e.g. `'126.17 86.6'` — the real `expenditure_dev` value followed by the next column's `expenditure_to_exchequer_rec` value), and the `expenditure_to_exchequer_dev` cell is `None` on every row — confirmed via direct `page.extract_tables()` inspection, a missing column-boundary line in this page's table grid rather than a text-content anomaly. `clean_numeric()` correctly returns `NaN` rather than misparsing the glued string, so `expenditure_dev` is silently `NaN` for all 13 kilifi departments (this is what the validation log's "kilifi: expenditure_dev sum mismatch (departments sum: 0.0, reported total: 3725.9)" warning was flagging). Confirmed page-specific, not an era-wide pattern. Found 2026-09-19 (Phase 4e, sixth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2016_17/02 — new caption variant: an accented character in the county name breaks the caption regex's ASCII-only character class.** — Fixed 2026-09-25 (Phase 4g fix cycle 2, catalog bug #2: widened the caption regex's character class to `[A-Za-zÀ-ÖØ-öø-ÿ...]`; re-verified Murang'a un-merges from mombasa, floor bumped 44→46 counties, 597 records unchanged — `program.py`'s downstream `fuzzy_match_county()` already tolerated the accent-stripped result, so no change was needed there). Murang'a's own caption reads `"Table 3.87: Murangá County, First Half FY 2016/17 Budget Performance by Department"` (page 205) — the "á" (a-acute) isn't in either `detect_county_heading()`'s primary-pattern character class or `_detect_county_from_caption()`'s (`[A-Za-z\s.'''-]`, ASCII letters only), so the captured group can't span the full name and the match silently fails. Same fill-forward-misattribution consequence as every other caption-gluing bug this phase: Murang'a's own table extracts fine shape-wise but inherits the stale `current_county` from the prior table, landing inside **mombasa** — confirmed in the output CSV, mombasa has 25 records (its own ~12-13 plus Murang'a's ~12-13 merged together). Found 2026-09-19 (Phase 4e, seventh PDF surveyed); not fixed — see Phase 4e below.
- [x] **2016_17/02 — new caption variant: no space between "County" and the word immediately after it, breaking the `\s+County\b` word-boundary requirement.** — Fixed 2026-09-25 (Phase 4g fix cycle 2, catalog bug #2; same fix as the entry above, re-verified Tharaka Nithi un-merges from tana river). Tharaka Nithi's own caption reads `"Table 3.123: Tharaka Nithi CountyBudget Performance by Department for the First Half FY 2016/17"` (page 273) — `"CountyBudget"` is one glued word, so `\bCounty\b`'s trailing boundary never matches (the char after "y" is "B", a word character, not a boundary). Mirror image of 2015_16/04's "LaikipiaCounty" variant (missing space *before* "County" instead of after) — same regex requirement, opposite side. Same fill-forward consequence: Tharaka Nithi's own table extracts fine but lands inside **tana river** — confirmed in the output CSV, tana river has 25 records (its own ~11 plus Tharaka Nithi's ~14 merged together). Found 2026-09-19 (Phase 4e, seventh PDF surveyed); not fixed — see Phase 4e below.
- [x] **2016_17/02 — second confirmed instance of the "DVT." Rec/Dev abbreviation bug (first seen 2014_15/03's West Pokot), this time dropping a county's table entirely rather than just eroding pattern-match slack.** Turkana's own table (page 285) has a completely well-formed caption (`"Table 3.129: Turkana County, First Half FY 2016/17 Budget Performance by Department"`) and passes column-count validation (11 columns) and all 6 exact header patterns, but its Rec/Dev sub-header row reads `'REC.' / 'DVT.'` instead of `'REC' / 'DEV'` on every one of its 5 metric-pairs — confirmed via direct `page.extract_tables()` inspection. `has_recurrent_development_structure()`'s literal `'dev'` substring check never matches `"dvt."` (no "e"), so `has_rec_dev` is `False` and the table is rejected by `is_department_table_header()` before county detection is ever reached. Unlike the two caption bugs above, this isn't a misattribution — Turkana contributes zero records, silently indistinguishable in the log from a table that worked (same failure signature as 2015_16/03's Turkana-row-length bug, but a different root cause). Found 2026-09-19 (Phase 4e, seventh PDF surveyed) — Fixed 2026-09-26 (Phase 4g fix cycle 7, catalog bug #11): same `'dvt'`-tolerance fix as West Pokot above, re-verified live against the real table (`pdf.pages[284]` of `2016_17_02_county.pdf`) — this table already had all 6 header patterns, so the DVT-tolerance fix alone was sufficient.
- [x] **2016_17/03 — second confirmed instance of `process_department_table()`'s hard-coded `len(row) < 11` silent-drop bug (first seen 2015_16/03's Turkana), this time from a new column-shape trigger.** Nairobi City's own table (pages 218-219) is genuinely 10 columns, not 11 — but unlike Turkana's case (an entire Absorption Rate metric-pair missing, 9 columns), here only the Dev half of the "Expenditure to Exchequer Issues (%)" metric-pair is missing (header sub-row reads `[None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Rec', 'Dev']` — two `'Rec'`s back-to-back where every other county has `'Rec', 'Dev'`), confirmed via direct `page.find_tables()`/`extract()` inspection. The 10-column table passes `is_department_table_header()` cleanly (10 is within `range(9, 13)`, 5/6 patterns plus Rec/Dev structure both match), so it's accepted as a real table, but every 10-element data row is then silently dropped by `if not row or len(row) < 11: continue` (extract_departments.py:1059) on both the page-218 and page-219 continuation tables — no warning logged, indistinguishable from a working table in the log, same signature as Turkana's case. County detection itself worked perfectly here (heading matched correctly, no misattribution) — this is purely a downstream column-count assumption bug. Second cross-PDF recurrence of this bug class. Found 2026-09-19 (Phase 4e, eighth PDF surveyed). Fixed 2026-09-26 (Phase 4g fix cycle 5, catalog bug #6; re-verified Nairobi City recovered, floor bumped 46→47 counties, 607→624 records).
- [x] **2016_17/04 — the "Table.N:" dot-glued caption bug (first seen 2015_16/03/04) recurs at far larger scale than any prior instance: 16 of 47 tables in a single PDF, not 1-4.** — Fixed 2026-09-25 (Phase 4g fix cycle 2, catalog bug #2; re-verified all 16 dot/fully-glued captions un-merge correctly, floor bumped 30→46 counties, 371 records unchanged — the largest single-PDF gain of this fix cycle). Every one of the 16 confirmed via direct per-page caption-line extraction: Bungoma (`"Table.3.9:"`, p59), Isiolo (`"Table.3.27:"`, p96), Kiambu (`"Table.3.39:"`, p121), Kisumu (`"Table.3.51:"`, p147), Lamu (`"Table.3.63:"`, p173), Makueni (`"Table.3.69:"`, p185), Mombasa (`"Table.3.84:"`, p217), Nakuru (`"Table.3.93:"`, p235), Narok (`"Table.3.99:"`, p247), Nyamira (`"Table.3.102:"`, p254), Samburu (`"Table.3.111:"`, p273), Uasin Gishu (`"Table.3.132:"`, p318), Vihiga (`"Table.3.135:"`, p324), and Wajir (`"Table.3.138:"`, p330) all use the dot-glued form, while every one of this PDF's 20 correctly-detected counties (spot-checked: baringo, embu, kajiado, kericho, marsabit, muranga, nairobi city, and more) uses the normal `"Table 3.X:"` (space, no dot) form — confirming this is a per-page source inconsistency within one PDF, not an era-wide format change, exactly as 2015_16/03/04 established. Each affected county's own table extracts fine shape-wise but gets fill-forward-misattributed onto whichever correctly-detected county precedes it alphabetically (e.g. Bungoma → bomet, Kisumu+its p148 continuation → kisii, Mombasa+its p218 continuation → meru, Vihiga → turkana), inflating that county's record count and corrupting its total-row validation (this is what produced the 5 "laikipia" sum-mismatch warnings in the run log — laikipia's own real records plus Lamu's, compared against only one of the two counties' total rows). Largest-scale instance of this bug class found so far — strengthens the case (already made after 2015_16/04's second instance) for prioritizing a real fix soon rather than waiting for more data points. Found 2026-09-21 (Phase 4e, ninth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2016_17/04 — new caption sub-variant: "Table" and the section number glued with *no* separator at all, not even a dot.** — Fixed 2026-09-25 (Phase 4g fix cycle 2, catalog bug #2: the new regex's `Table(?:\s+|\.)?3\.\d+` tolerates a missing separator entirely, not just an optional dot; re-verified Homa Bay and Migori un-merge from garissa/meru, part of the same 30→46-county floor bump above). Homa Bay's caption reads `"Table3.24: Homa Bay County, Budget Performance by Department in FY 2016/17"` (p90) and Migori's reads `"Table3.80: Migori County, ..."` (p211) — neither a space nor a dot between "Table" and the digit, one step further than the already-known "Table.3.X:" dot-glued variant. Same fill-forward-misattribution consequence (Homa Bay → garissa, Migori → meru). A regex fix for the dot-glued variant above needs to tolerate this fully-glued form too, not just an optional dot. Found 2026-09-21 (Phase 4e, ninth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2016_17/04 — new bug class: a department table's header rows and data rows are split across a page boundary in a way that makes neither half individually recognizable as a department table, so the whole table is silently dropped with zero fill-forward misattribution.** — Fixed 2026-09-26 (Phase 4g fix cycle 3: `_recover_orphaned_continuation_fragments()`, catalog bug #3). Busia's own table (caption `"Table 3.12: Busia County, Budget Performance by Department in FY 2016/17"`, p64 — normal caption format, not the bug above) has its 2 header rows (`['Department', 'Annual Supplementary...', ...]` / `[None, 'Rec', 'Dev', ...]`) extracted as their own table object on page 64, immediately below an unrelated project-listing table — but `find_department_tables()`'s `if not table or len(table) < 3: continue` (extract_departments.py, Step 1) discards it for being only 2 rows, before `is_department_table_header()` is ever called. Every data row instead lands in a second table object on page 65, which pdfplumber extracts with **no header row at all** (`page.extract_tables()` confirmed: row 0 is already real department data, `['Agriculture and Animal Resources', '209.41', ...]`) — this table has the right shape (16×11) but fails `is_department_table_header()` outright since there's no header text to pattern-match against. Confirmed via direct `page.extract_tables()` inspection of both pages; not a caption problem (Busia's caption is well-formed) and not the existing continuation-merge logic's territory either, since neither half ever becomes a "raw department table" candidate for that logic to try merging. Busia contributes zero records, and — unlike the Turkana/Nairobi City `len(row) < 11` cases — never even logs a "Found department table" line, the most silent failure mode yet found in this phase. First confirmed instance of this bug class. Found 2026-09-21 (Phase 4e, ninth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2017_18/03 — brand new, third county-heading style that neither existing `detect_county_heading()` pattern covers, losing all 47/47 counties (worst Phase 4e result yet).** Every one of the 47 detected department tables logs `"for None"` — `Counties: 1` in the run summary, meaning literally zero real county attributions, not even a fill-forward misattribution onto a wrong-but-real county name. Root cause confirmed via direct page inspection: this era's per-county section heading reads `"3.9 Isiolo County"`, `"3.10 Kajiado County"`, `"3.45 Vihiga County"`, etc. — a clean, well-formed 14pt heading (same font-size threshold as every other era, confirmed via `extract_words(extra_attrs=["size"])` on Isiolo's own heading, p85: `"3.9"`/`"Isiolo"`/`"County"` all at size 14.0) consisting of just `"<section#> <County name> County"`, with **no** `"Government of"` phrase anywhere (rules out the primary `Government\s+of\s+X` pattern) and **not** a numbered table caption either — it's a bare section heading on its own line, not `"Table 3.X: ..."` (rules out the `_detect_county_from_caption()` fallback, which also requires "budget" + "performance"/"department" on the same line/window, neither of which appears on a bare `"3.9 Isiolo County"` line). Confirmed consistent, not a one-off: spot-checked 10 counties across the document (Isiolo p85, Kajiado p91, Kakamega p97, Kiambu p109, Kirinyaga p122, Kisumu p134, Laikipia p153, Tharaka Nithi p279, Vihiga p305) — all use the identical `"<N>.<N> <Name> County"` form. One curiosity noted in passing: Kisumu's own heading reads `"1.17 Kisumu County"` (section number `1.17`, not the expected `3.17`) — a genuine source-document numbering typo, not an extraction artifact, and irrelevant to detection since the regex would need to match on the county name/word "County", not the specific chapter number anyway. A fix here looks narrow (a third alternative pattern, e.g. `r"^\d+\.\d+\s+([A-Za-z\s'''’-]+?)\s+County\b"`, tried after the existing two) but is being left for Phase 4e's fix phase per its survey-first design. 39 new (unexplained) validation issues also surfaced (3 absorption-rate, 6 expenditure-ratio, 30 total-row) — not yet investigated, and not separable from the county-attribution failure since every record is currently mislabeled `None`. Found 2026-09-22 (Phase 4e, eleventh PDF surveyed). Fixed 2026-09-28 (Phase 4g fix cycle 11, catalog bug #10): added a third `detect_county_heading()` fallback pattern, `r"^[1-9]\.\d{1,2}\.?\s+([A-Za-z\s'''‘’-]+?)\s+County\b"`, tried only after both existing patterns find nothing. Re-verified via direct re-extraction: 47/47 counties, 635 records (unchanged from the pre-fix raw sweep count, since every record was already being extracted — just misattributed). Discovered one new, separate bug while verifying this fix — see catalog bug #22 below — where Baringo's own trailing continuation table (page 42) sits on the same physical page as the `"3.2 Bomet County"` heading and gets misattributed to bomet by the per-page loop; deliberately left unfixed this cycle (different root cause, different function, needs a position-aware rewrite of `find_department_tables()`'s per-page loop, not a heading-pattern tweak) — affects exactly 3 of 635 records in this one PDF (Baringo undercounted, bomet overcounted by the same 3 departments).
- [x] **2017_18/04 — third cross-era recurrence of the `is_department_table_header()` 13-column-exclusion bug (`range(9, 13)` silently excludes 13), this time on Kitui's own table (page_number 146).** — Fixed 2026-09-25 (Phase 4g fix cycle 1, catalog bug #8; re-verified 616→631 records recovered at the same county count). Same root cause as 2014_15/03's Kwale/Lamu and 2015_16/03's Trans Nzoia: pdfplumber splits one metric-pair header ("Expenditure to Exchequer Issues (%)") into 4 sub-columns instead of 2, producing 13 total columns, rejected before header-pattern checks run. No misattribution risk (unlike the caption-gluing bugs) since the table never becomes a candidate at all — zero mentions of "kitui" anywhere in the run log. Bonus: Kitui's own caption is also `"Table3.54:"` (fully glued, no separator), the sub-variant first seen 2016_17/04, which would have independently blocked caption-based detection too. Now confirmed in three separate eras (2014_15, 2015_16, 2017_18) — strengthens the case (already made twice before) for prioritizing a real fix rather than waiting for more data points. Found 2026-09-22 (Phase 4e, twelfth PDF surveyed); not fixed — see Phase 4e above. Bonus fixed 2026-09-25 (Phase 4g fix cycle 2, catalog bug #2): the caption fix recovers Kitui's own label too, not just the row data cycle 1 let through via fill-forward misattribution — re-verified 46→47 counties, 631 records unchanged.
- [ ] **2017_18/02 has no county PDF at all** — `2017_18/02/` contains only `national/2017_18_02_national.pdf`, no `county/` subdirectory or file. Confirmed via direct directory listing, not a naming mismatch (unlike other quarters' `<year>_<quarter>_county.pdf` files, there's simply nothing there). This pipeline only processes county PDFs, so 2017_18/02 is out of scope for this survey rather than a result to report — worth folding into the Scope table's known irregularities for 2017_18 (already flagged: /01 has both, /03 has both, /04 exists as county but is actually an *annual* report, not quarterly). The 2017_18 corpus's real per-quarter county coverage is therefore /01 and /03 only, plus the differently-shaped /04 annual report. Found 2026-09-22 (Phase 4e, surveying past 2017_18/01); not a bug to fix, just a scope fact.
- [x] **2018_19/01 — new caption-gluing variant: a space *before* the colon** (`"Table 3.16 : Kericho County, Budget Performance by Department"`, page_number 102), breaking `_detect_county_from_caption()`'s `Table\s+3\.\d+:?\s*(...)` regex, which only tolerates the colon glued directly onto the section number (or omitted), not one separated by whitespace — confirmed directly against the exact caption string, which returns no match. Same fill-forward consequence as every other caption-gluing bug this phase: Kericho's own table extracts fine but lands inside **kakamega** (27 records — its own ~15 plus Kericho's ~12). A second confirmed instance hits **Meru** (`"Table 3.34 : Meru County, ..."`, page_number 177), landing inside **marsabit** (also 27 records). A new member of the caption-gluing bug family (joins dot-glued, fully-glued, accented-character, and missing-space-before/after-"County" variants already found this phase). Found 2026-09-23 (Phase 4e, thirteenth PDF surveyed); not fixed — see Phase 4e below. — Fixed 2026-09-25 (Phase 4g fix cycle 2, catalog bug #2; re-verified Kericho and Meru un-merge from kakamega/marsabit, floor bumped 44→46 counties, 641 records unchanged).
- [ ] **2018_19/01 — Tana River (section 3.40) has no department table anywhere in its section**, confirmed via three adjacent 14pt section headings (`"3.39 Taita Taveta County"` p241, `"3.40 Tana River County"` p246, `"3.41 Tharaka Nithi County"` p248) and reading the full text between the last two — section 3.40.5 ("Overall Expenditure Review") states outright "The County did not incur expenditure during this reporting period." A fourth real-world instance of the already-established "some counties just have no department table this quarter" data-availability gap (joins 2017_18/01's Marsabit/Tana River/Wajir and 4a's investigation of 2022_23/2024_25's tana_river/wajir), this time with the PDF's own narrative confirming the cause directly rather than needing inference. Not a bug. Found 2026-09-23 (Phase 4e, thirteenth PDF surveyed).
- [x] **2018_19/02 is the best Phase 4e result yet: 47/47 counties, zero misattribution, and zero pipeline bugs of any kind** — no caption-gluing variant, no county-heading miss, no column-count exclusion, no Rec/Dev abbreviation quirk, nothing. `extract_departments.py --year 2018_19 --quarter 02` runs cleanly and reports `Counties: 47`, 650 records. Its 18 "new (unexplained)" validation issues (5-6 total-row field mismatches each on bomet, bungoma, and nakuru; 1 on samburu; 1 expenditure-ratio mismatch on wajir's Environment and Energy department) were hand-checked rather than left open: for bomet, manually summing all 14 extracted `budget_rec` values gives exactly 4271.53 — matching the tool's own "departments sum: 4271.5" — against the PDF's own printed Total row of 4399.93, confirmed directly against the raw `page.extract_tables()` output (pages 47-48) so this isn't a pdfplumber cell-merging artifact; the department names extracted are genuine (County Executives, Public Service Board, Administration, ..., County Assembly), nothing is missing or duplicated. Samburu's single mismatch runs the opposite direction (department sum 1280.8 > reported total 1131.1, all 11 department names legitimate) and wajir's ratio mismatch (96.6% calculated vs 100.0% reported, from exchequer 17.9 / expenditure 17.3) is a one-off rounding discrepancy in the source's own printed percentage. All consistent with the already-established "genuine source-document Total-row arithmetic error" pattern (like the 2020_21 Q3 baseline's 64 `KNOWN_SOURCE_ISSUES.csv` items) rather than a new bug class — confirmed without needing page-image rendering this time, since the extracted department-level numbers already reconcile with each other, only the PDF's own Total row doesn't reconcile with its own department rows. Found 2026-09-23 (Phase 4e, fourteenth PDF surveyed); nothing to fix.
- [x] **2018_19/03 — [Fixed 2026-09-25, Phase 4g fix cycle 1, catalog bug #1: subheader-relative Rec/Dev column mapping] brand new bug class: a spurious 12th column (a row-position-varying phantom empty cell from pdfplumber's grid) on kisii's own page-146 table corrupts `absorption_rate_rec`/`absorption_rate_dev` for every one of its 9 rows and blocks the continuation merge to page 147, orphaning that page's own table.** Root-caused via direct `page.extract_tables()` inspection plus a rendered page image (`page.to_image()`) against the ground-truth PDF table (Table 3.45, p124): every data row on page 146 is 12 columns instead of the standard 11, with one phantom `None` cell inserted between the Expenditure-to-Exchequer and Absorption-Rate metric pairs — but at a *different index per row* (idx 8 for County Assembly, idx 9 for Office of the Governor, etc., confirmed by comparing raw extracted rows against the page image's printed values). `process_department_table()` uses fixed column indices (`row[9]`, `row[10]` for `absorption_rate_rec`/`dev`, extract_departments.py:1109-1110) with no awareness of the extra column, so depending on where the phantom cell landed for a given row, the code either reads `None` (→ `NaN`) or reads the *Expenditure-to-Exchequer-Dev* or *Absorption-Rate-Rec* value into the wrong field — and `row[11]`, which always holds the true `absorption_rate_dev` value in this 12-column shape, is never read at all (the code assumes 11 total columns). Confirmed against County Assembly: extracted `absorption_rate_rec=87.2` (actually the real `expenditure_to_exchequer_dev`) vs. the PDF's real `absorption_rate_rec=62.5`; ground truth `absorption_rate_dev=10.2` is silently dropped entirely. Separately, `is_continuation_table()`'s hard requirement that both tables have exactly 11 columns (extract_departments.py:656) rejects page 146 (12 columns) as a continuation candidate outright, so page 147's own well-formed 11-column table (with Trade Development, Culture and Social Services, Kisii Town, and the real county TOTAL row of 8,013.42) is never merged and is instead processed as if it were its own standalone table. First confirmed instance of a 12-column (as opposed to the previously-known 13-column) header-shape anomaly, and first confirmed case where a shape anomaly *corrupts* values silently rather than causing outright row rejection. Found 2026-09-24 (Phase 4e, fifteenth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2018_19/03 — second, independent bug uncovered by the merge failure above: `find_data_start_row()`'s header-row heuristic false-positives on any department name that merely *contains* "dev" as a substring, silently dropping that department when it's the first row of a table.** — Fixed 2026-09-26 (Phase 4g fix cycle 4: reuse `is_likely_header_row()`'s whole-row heuristic in `find_data_start_row()`, catalog bug #5). Verified Trade Development recovered; kisii's PDF-wide floor bumped 647→651 records (47 counties unchanged). Because page 147's table above never got merged (so its first real data row, "Trade Development , Industry & Tourism", was processed as a standalone table's very first row), `find_data_start_row()` iterates the table looking for the first non-header row and rejects any row whose first cell matches `any(keyword in first_cell for keyword in ['department', 'rec', 'dev'])` (extract_departments.py:374) — a substring check, not a header-role check, so "**dev**elopment" in the department's own name trips the same branch as an actual header row. Confirmed directly: `find_data_start_row()` returns row 3 instead of row 2 for page 147's table, permanently skipping Trade Development (it's never re-considered once the start row is fixed) — leaving only Culture and Social Services (88.08) and Kisii Town (129.65) as kisii's page-147 contribution, versus the real 3-row total of 303.89. This is what produced the six large "kisii ... sum mismatch" validation warnings (e.g. `budget_rec`: departments sum 217.7 vs. reported total 8,013.4) — the reported total is the PDF's own genuine county-wide TOTAL row (confirmed via direct extraction of page 147's TOTAL row, matching to the cent), but the "departments sum" is missing not just Trade Development but the entire page-146 table too, since the two tables never got combined into one county entry to be summed together in the first place. This substring bug is latent everywhere in the codebase, not kisii-specific — it only manifested here because the merge failure above left a "dev"-containing department (Trade Development) sitting as literally the first row of a standalone table; in a normal successful merge, `process_department_table()` still calls `find_data_start_row()` on the merged table (extract_departments.py:1043), so *any* county whose very first post-header department name contains "dev", "rec", or "department" as a substring (e.g. "Devolution and Public Administration", a common first department in several counties' tables, confirmed not to be the literal first row in any county in this particular PDF — see the full first-department listing checked directly against the output CSV) would silently lose that department the same way. Found 2026-09-24 (Phase 4e, fifteenth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2018_19/03 otherwise a clean, high-coverage result: 47/47 counties, no misattribution, 647 records.** Beyond the kisii pair above, the run's remaining 34 "new (unexplained)" validation issues split cleanly into two categories, both spot-checked rather than left open: (1) total-row sum mismatches on bungoma (~6% low), kitui (dev-side fields only, ~9-15% low), migori (~5-6% low), and west pokot (a single `exchequer_rec` mismatch running the *opposite* direction, departments summing *higher* than the reported total, 2988.3 vs. 2612.3) — all modest-magnitude, all consistent with the already-established "genuine source-document Total-row arithmetic error" pattern (contrast with kisii's ~97%-off `budget_rec` mismatch above, which was the tell that something structural — not just source rounding — was wrong); (2) 11 scattered per-department absorption-rate/expenditure-ratio mismatches (kajiado, laikipia, mombasa, uasin gishu, plus kitui's own two) each a one-off rounding gap between the calculated and PDF-printed percentage, same shape as prior quarters' known issues. Confirmed via full raw-log inspection that kisii is the *only* county in this PDF with two `Found department table` log lines that didn't produce a corresponding `Merged continuation` line (36 other counties had two-page tables and all 36 merged cleanly) — so both new bugs above are, for now, single-instance findings in this PDF, not yet confirmed to recur elsewhere. Found 2026-09-24 (Phase 4e, fifteenth PDF surveyed).
- [x] **2018_19/04 — second confirmed recurrence of the fully-glued "TableN:" caption sub-variant (first seen 2016_17/04, also present in 2017_18/04's Kitui): Samburu's own caption reads `"Table3.109: Samburu County, Budget Performance by Department in the FY 2018/2019"` (page_number 267, no space between "Table" and "3.109"), which fails `_detect_county_from_caption()`'s `Table\s+3\.\d+` regex (requires whitespace) and fill-forward-misattributes Samburu's 12 departments onto the preceding county, nyeri.** Confirmed via `extract_text()` on pages 261-268: page 261 carries Nyeri's own well-formed caption (`"Table 3.106: Nyeri County, ..."`, space present, detects correctly), page 267 carries Samburu's glued caption immediately followed by its table, and page 268 carries Siaya's well-formed caption (`"Table 3.112: Siaya County, ..."`) which detects correctly and isn't affected — so the misattribution window is exactly Samburu's one table. Confirmed in the output CSV directly: `county == 'nyeri'` returns 25 department records (should be ~13), the back half of which (`County Executive`, `Finance & Economic Planning`, `Agriculture, Livestock, Veterinary & Fisheries`, ...) is a visibly distinct, non-duplicate department list — Samburu's, not Nyeri's second copy of anything. Samburu itself never appears as a county label anywhere in the output (0 records), confirming total loss rather than a split. Found 2026-09-24 (Phase 4e, sixteenth PDF surveyed); not fixed — see Phase 4e below. — Fixed 2026-09-25 (Phase 4g fix cycle 2, catalog bug #2; re-verified Samburu un-merges from nyeri, floor bumped 46→47 counties, 646 records unchanged).
- [x] **2018_19/04 otherwise a clean result: 46/47 counties (only loss is Samburu, fully explained by the caption bug above), 646 records.** `extract_departments.py --year 2018_19 --quarter 04` reports `Counties: 46`, and the run log shows 53 raw tables → 47 after continuation merging (6 two-page counties: bomet, isiolo, kiambu, makueni, narok, turkana, all merged cleanly) minus Samburu's fill-forward loss = 46 distinct county labels, matching exactly. One monetary-unit-scaling event fired correctly (kiambu's table declares plain Kshs., scaled ×1e-06, consistent with the 4b fix). 65 "new (unexplained)" validation issues surfaced (only the first 5 logged per the existing warning cap, all bungoma: budget_rec, budget_dev, exchequer_rec, exchequer_dev, expenditure_rec sum mismatches) — not yet investigated, folded into the existing per-era backlog item per design. Found 2026-09-24 (Phase 4e, sixteenth PDF surveyed).
- [x] **2019_20/02 — third confirmed recurrence of the space-before-colon caption variant (first seen 2018_19/01), this time hitting four counties in one PDF and, for the first time, cascading two independent failures onto the same absorbing county back-to-back.** All four captions read `Table 3.NN :` with a literal space between the section number and the colon — `"Table 3.14 : Bungoma County..."` (page_number 46), `"Table 3.29 : Embu County..."` (page 66), `"Table 3.51 : Kakamega County..."` (page 104), and `"Table 3.56 : Kericho County..."` (page 110) — each confirmed directly via `page.extract_text()`, and each table itself extracts cleanly (well-formed 11-column Rec/Dev structure, e.g. Bungoma's page-46 table is 16×11 with a normal TOTAL row) so this is purely the same `_detect_county_from_caption()` regex gap already root-caused in 2018_19/01, not a new bug. Consequence: Bungoma's table fill-forward-misattributes onto the preceding county, **bomet** (log shows two separate "Processing department table ... for bomet" lines, pages 39 and 46); Embu's onto **elgeyo marakwet** (pages 60 and 66, same pattern). Kakamega's and Kericho's captions are consecutive in the source (sections 3.50-3.56, no successfully-detected county table in between), so both fail independently yet neither updates `current_county` — both land on the same stale value, **kajiado** (three "Processing department table ... for kajiado" lines: pages 95, 104, 110), the first confirmed case this phase of a single county silently absorbing two different counties' tables in the same run. Found 2026-09-24 (Phase 4e, seventeenth PDF surveyed); not fixed — see Bug Tracker above (2018_19/01 entry). — Fixed 2026-09-25 (Phase 4g fix cycle 2, catalog bug #2; re-verified Bungoma, Embu, Kakamega, and Kericho all un-merge from bomet/elgeyo marakwet/kajiado, floor bumped 43→47 counties, 658 records unchanged).
- [x] **2019_20/02 otherwise a clean result: 43/47 counties (all 4 losses fully explained by the caption bug above), 658 records, no new bug classes.** `extract_departments.py --year 2019_20 --quarter 02` reports `Counties: 43`, and the run log shows 68 raw tables → 47 after continuation merging (21 two-page counties merged, all cleanly, including one monetary-unit-scaling event on nairobi city's plain-Kshs. table, consistent with 4b) minus the 4 caption-bug losses above = 43 distinct county labels, matching exactly. Notably the best-structured PDF of this era sampled so far — a sharp contrast with 2019_20/01 (Phase 3), whose county tables were scattered, mixed with unrelated Programme/Sub-Programme tables, and only 2/47 counties correctly attributed; 2019_20/02 instead behaves like a normal 2016_17/2018_19-style caption-based report, with a well-formed caption directly above every genuine department table. 13 "new (unexplained)" validation issues surfaced (only the first 5 logged per the existing warning cap: elgeyo marakwet expenditure_dev, isiolo expenditure_rec, migori expenditure_dev, and two trans nzoia budget sum mismatches) — not yet investigated, folded into the existing per-era backlog item per design. Found 2026-09-24 (Phase 4e, seventeenth PDF surveyed).
- [x] **2019_20/03 — worst Phase 4e result yet, 0/47 counties correctly attributed (all 672 records land as `county == 'unknown'`), root cause is a report-wide typesetting shift: every real table caption in this PDF uses U+2011 NON-BREAKING HYPHEN as the chapter/table-number separator instead of a period, and neither existing detection path tolerates it.** `extract_departments.py --year 2019_20 --quarter 03` reports `Counties: 1` (the single value being `'unknown'`), and every one of the 47 "Processing department table" log lines reads `for None`. Confirmed via direct page inspection (Baringo, page 31): the primary `detect_county_heading()` pattern needs a `"(County )Government of X"` phrase, but this era instead uses a bare numbered section heading — `"3.2 Baringo County"` (page 28) — the same `"<N>.<N> <County> County"` style first found in 2017_18/03, and confirmed absent of any `Government of X` phrase anywhere in the document (`re.search(r'Government\s+of\s+[A-Z]', text)` matched zero of 400+ pages). Unlike 2017_18/03, though, this PDF's tables *do* each carry their own well-formed caption directly above them — `"Table 3‑4: Baringo County, Budget Performance by Department for the First Nine Months of FY 2019/20"` (page 30) — which should let `_detect_county_from_caption()`'s fallback recover it. It doesn't, because the character between "3" and "4" is not the ASCII period (`\.`) the regex requires (`Table\s+3\.\d+`) but U+2011 NON-BREAKING HYPHEN (`'‑'`, confirmed via `repr()`/`ord()` on the extracted string — visually indistinguishable from a period-adjacent hyphen at normal zoom). A full-document regex scan confirms this isn't a one-off: 234 captions use `Table 3‑N` (U+2011) and **zero** use `Table 3.N` anywhere in the PDF — a clean, complete era-wide typesetting change, not a per-page inconsistency like the dot-glued/fully-glued caption variants found in other eras. Narrative in-text references to the same tables (e.g. "Table 3-9 shows a summary of...") use a plain ASCII hyphen instead, so any future fix should accept U+2011 specifically rather than a broad hyphen-like character class, to avoid misreading those sentences as captions. Distinct from every prior caption-gluing bug's failure mode in one respect: since `current_county` is never set to a real county even once in this PDF (both paths fail on every single page, from page 1), there is no fill-forward misattribution onto a wrong-but-real county — every record instead falls through to the code's existing `county_name or 'unknown'` default, the same clean (if total) failure signature as 2017_18/03's `Counties: 1`. Found 2026-09-24 (Phase 4e, eighteenth PDF surveyed). Fixed 2026-09-28 (Phase 4g fix cycle 10, catalog bug #14): widened `_detect_county_from_caption()`'s number-segment separator from `\.` to `[.‑]`, accepting either. Re-verified via direct re-extraction: 47/47 counties, 687 records, zero `unknown` (up from 1/687 all-unknown) — full recovery in a single fix, no compounding blocker from bug #10's "no primary heading" finding turned out to matter once the fallback itself works. Not widened to a plain ASCII hyphen too, since no real *caption* in this corpus uses one (only the body-prose references already excluded by the lack of an immediately-following "County" literal).
- [x] **2019_20/04 — best possible Phase 4e result: 47/47 counties, zero misattribution, zero pipeline bugs of any kind, completing the 2019_20 range.** `extract_departments.py --year 2019_20 --quarter 04` reports `Counties: 47`, 678 records. Confirmed via a full-document scan that, unlike /02 and /03 immediately before it, this quarter's per-county heading reverts to the primary `"(County )Government of X"` pattern (94 occurrences, e.g. `"Government of Baringo"`, `"Government of Bomet"`, `"Government of Bungoma"`) rather than the bare `"<N>.<N> <County> County"` style — so the primary detection path fires cleanly on every county and the caption fallback is never needed, even though this PDF's own table captions still carry /03's U+2011 NON-BREAKING HYPHEN typesetting quirk (58 occurrences confirmed via direct character count; `Table\s+3\.\d+` with an ASCII period matches zero) — the caption-separator shift didn't get fixed mid-era, it's just moot here because the heading path never needs the fallback. County record counts show no outlier pattern consistent with fill-forward misattribution (range 9-25 records/county, no county at ~2x a plausible neighbor's count). 23 "new (unexplained)" validation issues surfaced (only the first 5 logged per the existing warning cap, all bungoma: `budget_rec`, `budget_dev`, `exchequer_rec`, `exchequer_dev`, `expenditure_rec` sum mismatches) — notably the *exact same five fields* already flagged for bungoma in 2018_19/04, worth a closer look later as a possibly-recurring bungoma-specific source-document issue rather than a one-off, but not yet investigated (folded into the per-era backlog per design). Found 2026-09-24 (Phase 4e, nineteenth PDF surveyed); nothing to fix.
- [ ] **2020_21/01 — brand new bug class, and the worst possible Phase 4e result: a hard crash that loses all 47 counties, not just a mis-detection.** `extract_departments.py --year 2020_21 --quarter 01` throws `pdfplumber.utils.exceptions.PdfminerException: Invalid dictionary construct: [/'ActualText', b'\xfe\xff', /b')', 42, /b'D']` uncaught out of `find_department_tables()` (via `extract_text_with_font_sizes()` touching `page.chars`, which lazily triggers pdfplumber's `page.layout` parse) partway through the run — right after baringo and bomet are found, before bungoma — and since `process_multiple_pdfs()`'s `try/except` wraps the whole-PDF call, not a per-page one, the entire PDF is abandoned: `No data extracted from any PDFs!`, zero rows in the output CSV, not even a partial result. Root cause confirmed one level deeper than the pdfplumber wrapper, in raw pdfminer: `PSSyntaxError` from `psparser.nextobject()` while parsing a marked-content operator's dictionary — a malformed `/ActualText` byte-string literal in the page's own content stream, a genuine source-file corruption, not an extraction-logic bug. A full-document per-page scan (`for page in pdf.pages: page.chars`) found **4** such crash pages, not just the first one hit: page index 38 (1-based p39, between Bomet's O&M-expenditure page and what would be Bomet's own department-table page — i.e. this crash is what's actually eating Bomet's table, since the "Found department table on page 38" log line fires from the *previous* page before the crash), index 168 (1-based p169, in Makueni's section, right after a page carrying its own "Absorption Rate (%)" table header) and index 285/321 (1-based p286/322, both landing inside or immediately after a `"Budget Performance by Department"` sub-heading — Tana River's and Vihiga's sections respectively) — all 4 sit inside or immediately adjacent to a department-table page, not randomly distributed through narrative text, though with only 4 data points this could be coincidence rather than a real correlation. Two distinct pdfminer-level error signatures: the two `/ActualText`-dictionary pages both throw `PSSyntaxError`-wrapped-as-`PdfminerException`; the other two (index 285, 321) instead throw `PdfminerException: 'int' object is not iterable`, a different internal pdfminer failure, so this may be two separate corruption mechanisms rather than one. Because the very first crash page (39) comes before every county past Bomet alphabetically, nothing downstream of it is even attempted — Bomet itself may or may not have extracted successfully before the crash (unconfirmed, since the crash happens mid-page-iteration, not after Bomet's own table is fully processed). No fix attempted — this needs either a per-page try/except in `process_multiple_pdfs()`/`find_department_tables()` to skip just the 4 corrupted pages and continue (losing only those pages' counties instead of all 47), or a pdfminer-level workaround (e.g. `strict=False`-style tolerant parsing, if pdfplumber/pdfminer.six exposes one) — out of scope for Phase 4e's survey-first-fix-later design either way. Found 2026-09-24 (Phase 4e, twentieth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2020_21/04 — [Fixed 2026-09-25, Phase 4g fix cycle 1, catalog bug #1] second confirmed instance of the spurious 12th-column bug first found on 2018_19/03's kisii, this time on embu's own table (page 89), with the same two consequences: silent value corruption plus a blocked continuation merge.** `page.extract_tables()` on page index 88 (1-based p89) returns embu's first table as 13 rows × 12 columns, with the same phantom `None` cell pdfplumber inserts between the "Expenditure to Exchequer Issues (%)" and "Absorption rate (%)" header groups (confirmed via direct header-row inspection: `[..., 'Expenditure to Ex-\nchequer Issues (%)', None, None, 'Absorption rate\n(%)', None]` — two `None`s in a row instead of one). `process_department_table()`'s fixed-index reads (`row[8]`/`row[9]`/`row[10]` for `expenditure_to_exchequer_dev`/`absorption_rate_rec`/`absorption_rate_dev`) shift by one for every data row on this page: confirmed on Office of Governor, whose real values are `absorption_rate_rec=91.4`, `absorption_rate_dev='-'` (page 90's un-corrupted table for the same county shows the same clean 11-column shape, confirming what "normal" looks like) but the extracted CSV instead shows `absorption_rate_rec=NaN` (read the real `expenditure_to_exchequer_dev` cell, which happened to be `'-'`) and `absorption_rate_dev=91.4` (read the real `absorption_rate_rec` cell) — the true `absorption_rate_dev` value is never read at all, identical to kisii's finding. All 11 departments on page 89 (Office of Governor through Infrastructure, Public Works and Housing) carry this same corruption in the output CSV. Separately, `is_continuation_table()`'s hard 11-column-equality check (extract_departments.py:650-653) rejects the page-89/page-90 pair outright (confirmed via the run log: `Different column counts: 12 vs 11` fires between bomet's and garissa's successful merges, exactly where embu's pair sits in processing order), so embu ends up as two independently-processed tables rather than one merged 16-row table — but unlike kisii (which lost Trade Development to a second bug) or every caption-gluing bug this phase, embu's county label is *not* lost or misattributed here, since the county heading re-fires correctly on both pages; all 16 rows still land under `county == 'embu'`, just as two separate batches. Confirmed a second time that this is a real, recurring pdfplumber grid artifact rather than a kisii-specific one-off. Found 2026-09-24 (Phase 4e, twenty-second PDF surveyed); not fixed — see Phase 4e below.
- [ ] **2020_21/04 — a second, independent bug this same merge failure exposes: `validate_totals()` compares a table's local department-row sum against a Total row that belongs to a larger, wrongly-split table, producing false "sum mismatch" warnings that look like source-document errors but aren't.** Because embu's two tables never merge (see above), `extract_all_departments()`'s per-table loop (extract_departments.py:1265-1272) calls `find_total_row()`/`validate_totals()` separately on each: page 89's table has no Total row of its own (`total_row=None`, no validation fires), but page 90's table does — `['Total', '4,752.8', '2,354.3', '4,383.8', '1,505.6', '3,950.0', '1,277.2', '90.1', '84.8', '83.1', '54.2']`, confirmed via direct extraction — and this Total row is the *full 16-row county total*, not a subtotal of page 90's own 5 rows (Education, Lands, Youth, Embu County Revenue Authority, County Assembly). `validate_totals()` has no way to know this, so it sums only those 5 local rows (`budget_rec`: 304.1+77.0+8.0+29.7+683.0 = 1101.8) and flags it against the full total (4752.8) as a mismatch — reproduced exactly in the run's own warning output. Confirmed as a false positive, not a real issue: manually summing `budget_rec` (and `budget_dev`, `exchequer_rec`, `exchequer_dev`, `expenditure_rec`) across all 16 of embu's extracted rows from *both* tables reconciles exactly with the reported Total row in every case (e.g. `budget_dev`: 20.0+39.0+23.1+128.3+32.8+312.3+160.6+206.2+1205.2+45.6+75.6+31.2+74.4 = 2354.3, matching to the decimal) — so embu's actual extracted department-level data is correct and complete, only the validation step's per-table (rather than per-county) scope is wrong. All 5 of this run's logged "new (unexplained)" issues (embu budget_rec/budget_dev/exchequer_rec/exchequer_dev/expenditure_rec) are this false positive, not genuine data-quality findings — a data point for the eventual fix (validating post-merge, county-level totals rather than per-raw-table ones) rather than something to add to `KNOWN_SOURCE_ISSUES.csv`, which is reserved for confirmed source-document errors. Found 2026-09-24 (Phase 4e, twenty-second PDF surveyed); not fixed — see Phase 4e below.
- [x] **2020_21/04 — second confirmed instance of 2016_17/04's Busia bug (a department table's header rows and data rows split across a page boundary so one half is unrecognizable), this time on bungoma, and with a worse "partial survival" sub-variant: instead of losing the whole table, only the first 6 of 13 real departments (46%) plus the entire Total row are silently dropped, with no warning of any kind.** — Fixed 2026-09-26 (Phase 4g fix cycle 3: `_recover_orphaned_continuation_fragments()`, catalog bug #3). Bungoma's table opens on page 56 (0-indexed; 1-based p57) as an 8-row, 11-column table (`page.extract_tables()[2]`) — 2 header rows (`Department`/`Rec`,`Dev`...) plus 6 real data rows (Agriculture, Tourism/Forestry/Environment, Roads and Public Works, Education Science, Health and Sanitation, Trade/Energy/Industrialisation) — correctly detected and logged (`🏛️ Found department table on page 57 for county: bungoma`). The remaining 7 departments (Land/Urban/Physical Planning/Housing, Gender/Culture/Youth/Sports, Finance and Planning, County Public Service, Governor/Deputy Governor's, Public Administration, County Assembly) plus the table's own TOTAL row (`9282.88`/`4720.01`/... for `budget_rec`/`budget_dev`) sit in a *second*, headerless 8-row table on the very next page (0-indexed 57; 1-based p58, `page.extract_tables()[0]`) — confirmed via direct extraction that row 0 there is already real data (`['Land, Urban,\nPhysical Planning\nand Housing', '135.11', ...]`), so `is_department_table_header()` never matches it and it's never logged as a "Found department table" candidate at all — exactly Busia's mechanism (a header-only fragment discarded by the `len(table) < 3` filter, paired with a headerless data fragment that fails header pattern-matching), except here the *first* fragment already carries both headers and 6 real data rows rather than being header-only, so the county isn't wiped out entirely, just truncated. Confirmed by hand-summing: the 6 surviving departments' `budget_rec` (385.40+329.73+170.19+1114.66+3669.53+69.38 = 5738.89) plus the 7 dropped departments' `budget_rec` from the second-page table (135.11+115.34+1185.00+60.54+487.99+652.90+907.09 = 3543.97) sum to 9282.86, matching the dropped table's own printed TOTAL row (9282.88, off by 0.02 from ordinary rounding) — confirming this is genuinely one 13-department table, not two independent ones. Because the Total row itself lives entirely on the dropped page, `find_total_row()` finds nothing for bungoma's surviving 6-row table, so `validate_totals()` never fires and this loss produces **zero** validation warnings of any kind — a more silent failure than every other bug found this phase, including the embu case above (which at least produced a — if misleading — warning). Explains this run's `bungoma: 6` record count, the lowest of any county in this PDF (range otherwise 10-25) and roughly half the 12-16 departments typical of other quarters' bungoma tables. Found 2026-09-24 (Phase 4e, twenty-second PDF surveyed); not fixed — see Phase 4e below.
- [x] **2021_22/01 — third confirmed instance of 2016_17/04's Busia / 2020_21/04's bungoma page-split bug, this time on kakamega, losing 5 of 12 departments (42%) plus the Total row, again with zero validation warning.** — Fixed 2026-09-26 (Phase 4g fix cycle 3: `_recover_orphaned_continuation_fragments()`, catalog bug #3). Kakamega's table opens on page index 114 (1-based p115) as a 9-row, 11-column table (`Found department table on page 115 for county: kakamega`) — 2 header rows plus 7 real data rows (Agriculture/Livestock/Fisheries/Cooperative, Trade and Tourism, County Assembly, County Executive/Office of the Governor, Education, Environment and Natural Resources, Finance and Economic Planning). The remaining 5 departments (Public service Administration and County Public service board, Medical Services and Public Health, Physical Planning and Housing, Sports Culture and Social Services, Transport and Infrastructure) plus the table's own TOTAL row (`8,930.93`/`7,537.80`/... for `budget_rec`/`budget_dev`) sit in a *second*, headerless 7-row table on the very next page (0-indexed 115; 1-based p116) — confirmed via direct extraction that row 0 there is already real data, so `is_department_table_header()` never matches it and it's never logged as a candidate at all — same mechanism as Busia and bungoma: a header-carrying fragment (this time with 7 real rows already attached, not header-only) paired with a headerless data fragment that fails header pattern-matching and is silently dropped in `find_department_tables()`'s Step 1. Because the Total row lives entirely on the dropped page, `find_total_row()` finds nothing for kakamega's surviving 7-row table, so `validate_totals()` never fires — zero validation warning, identical silent-loss signature to bungoma's case. Explains this run's `kakamega: 7` record count, the lowest of any county in this PDF (range otherwise 10-25). Third confirmed occurrence of this exact bug class across three different PDFs (2016_17/04, 2020_21/04, 2021_22/01), reinforcing that it's a real recurring structural gap in `is_department_table_header()`/`find_department_tables()`, not a one-off. Found 2026-09-24 (Phase 4e, twenty-third PDF surveyed); not fixed — see Phase 4e below.
- [ ] **2021_22/03 — brand new failure class: Uasin Gishu's own department table (page 440) is complete, correctly attributed, and structurally within the accepted column-count range, but the source PDF prints no Rec/Dev subheader row for it at all, so `has_recurrent_development_structure()` never finds the ≥3 "rec"/≥3 "dev" occurrences it requires and rejects the whole table.** Confirmed via `page.extract_words()`: the table's units header row ends at `top=73.4` and the very next line (`top=85.6`) is already real department data ("Office of the Governor"), with zero "Rec" or "Dev" text anywhere on the page — not a pdfplumber extraction gap, the label row is genuinely absent from the source layout. The table itself is otherwise pristine: 20 departments, 11 columns, a real, internally-consistent TOTAL row (`7,103.02`/`6,110.64`/`4,536.42`/`1,004.30`/`4,307.33`/`1,287.64`/`1,805.02`/`128.2`/`60.6`/`21.1`), and genuinely paired Rec/Dev data visible in the row values themselves (e.g. ICT and E-Government: `'68.75', '47.67'`, a real non-dash Dev figure). Uasin Gishu's own section heading (`3.44 County Government of Uasin Gishu`, page 435) is detected correctly, so `current_county` is set right and nothing is misattributed onto a neighboring county — the table is simply rejected in place. Zero validation warning of any kind, since no department table or total row is ever registered for this county. Found 2026-09-24 (Phase 4e, twenty-fifth PDF surveyed); not fixed — see Phase 4e below. **Deliberately left open by Phase 4g fix cycle 7** (2026-09-26): a "zero Rec/Dev signal -> assume True" fallback was considered and rejected, since it would be structurally indistinguishable from `TANA_RIVER_ORPHAN_FRAGMENT` in `test_page_split_continuation.py` (an 11-column table with its own header and Total row but no Rec/Dev subheader), which must keep returning `False` from `is_department_table_header()` for `_recover_orphaned_continuation_fragments()` (fix cycle 3) to keep working on real corpus PDFs like kakamega (2021_22/01) and Tana River (2022_23/04). Fixing this properly needs a way to positively distinguish "this table's own subheader row is genuinely absent" from "this fragment belongs to a different, already-recognized table" - not yet designed.
- [x] **2021_22/03 — a second, independent brand new failure class in the same run: West Pokot's own department table (pages 470-471) has 15 columns instead of the expected 9-13, — Fixed 2026-09-25 (Phase 4g fix cycle 1: widened column-count gate to (9, 16) plus subheader-relative column mapping now handles the 3-way split, catalog bug #8; re-verified West Pokot recovered, floor bumped 45→46 counties; Uasin Gishu still missing, unrelated bug #11). because its subheader row genuinely splits each Rec/Dev metric pair three ways instead of two (`[None, 'Rec', 'Dev', 'Rec', None, 'Dev', 'Rec', None, 'Dev', 'Rec', None, 'Dev', 'Rec', None, 'Dev']`), so `is_department_table_header()`'s column-count validation (`expected_col_count_range = (9, 13)`) rejects the table before the Rec/Dev structure check is even reached.** As with Uasin Gishu above, West Pokot's own section heading (`3.47 County Government of West Pokot`, page 466) is detected correctly, so there's no misattribution, and the rejection produces zero validation warning of any kind. Together, Uasin Gishu and West Pokot are the only 2 of this run's 47 counties without an extracted table (45/47 overall) — a new silent-drop shape distinct from every prior Phase 4e bug class: not a caption-attribution miss and not a page-split, but a genuinely present, correctly-attributed, single-page table rejected in place purely on header shape. Found 2026-09-24 (Phase 4e, twenty-fifth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2021_22/03 — [Fixed 2026-09-25, Phase 4g fix cycle 1, catalog bug #1] third confirmed instance of the spurious-extra-column bug first found on 2018_19/03's kisii and 2020_21/04's embu, this time on mandera (page 253), with a new twist: the spurious column sits inside the Exchequer Issues Rec/Dev pair rather than trailing the table, and it corrupts values without blocking the continuation merge (mandera's table fits on one page, so nothing is lost, only silently wrong).** Mandera's subheader row reads `[None, 'Rec', 'Dev', 'Rec', None, 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev']` — 12 columns, passing the 9-13 column-count check, but with a phantom `None` inserted at index 4, right after Exchequer Rec and before Exchequer Dev. Because `process_department_table()` reads columns by fixed index (`row[1]`...`row[10]`), every field from `exchequer_dev` onward shifts by one for all 12 of mandera's departments: confirmed via direct raw-table inspection on Agriculture and livestock (`['Agriculture and live-\nstock', '222.91', '945.02', '131.35', None, '174.88', '131.35', '174.88', '100', '100', '58.9', '18.5']`) — the real `exchequer_dev` (174.88, index 5) is skipped, `expenditure_rec` reads it instead of the real 131.35, `expenditure_dev` reads the real `expenditure_rec` value, and both ratio fields plus `absorption_rate_rec` cascade the same way, with the true `absorption_rate_dev` (index 11) never read at all. Accounts for 36 of this run's 137 new (unexplained) validation issues (12 mandera departments × 3 flagged fields each). Third confirmed occurrence of this bug class across three different PDFs (2018_19/03, 2020_21/04, 2021_22/03), reinforcing it as a recurring pdfplumber grid artifact that can land anywhere in the header, not just trailing the last column. Found 2026-09-24 (Phase 4e, twenty-fifth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2021_22/04 — [Fixed 2026-09-25, Phase 4g fix cycle 1, catalog bug #1] fourth confirmed instance of the spurious-extra-column bug (after kisii 2018_19/03, embu 2020_21/04, mandera 2021_22/03), and the first where the phantom column sits at the very front of the row, immediately after the department name and before Budget Allocation Rec.** Machakos's continuation page (page 256) is a 1-department fragment ("County Assembly") plus its TOTAL row at 12 columns: `['County Assembly', None, '1,017.8', '346.7', '981.3', '112.2', '924.0', '95.7', '94.2', '85.3', '90.8', '27.6']` — phantom `None` at index 1, before the real `budget_rec` (1,017.8) at index 2. Because `process_department_table()` reads fixed indices `row[1]`-`row[10]`, `budget_rec` reads the phantom `None` (→ `NaN`) and every subsequent field reads the value meant for the field before it, with the true `absorption_rate_dev` (27.6, index 11) never read at all. Machakos's first page (255) is a clean 11-column, 13-department table, so the column-count mismatch (`Different column counts: 11 vs 12` in the run log) also blocks `is_continuation_table()`'s merge — machakos ends up as 14 records (13 clean + 1 fully corrupted "County Assembly") rather than one merged 14-row table. The truncated 2-row fragment (1 corrupted department + Total) also misfires `validate_totals()`, producing 5 of this run's new validation issues (budget_dev/exchequer_rec/exchequer_dev/expenditure_rec/expenditure_dev sum mismatches) that are pipeline artifacts of the shift, not genuine source-data problems. Found 2026-09-24 (Phase 4e, twenty-sixth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2021_22/04 — [Fixed 2026-09-25, Phase 4g fix cycle 1, catalog bug #1] a fifth instance of the spurious-extra-column bug family, but a new harmless sub-variant: wajir's phantom column (pages 492-493) never corrupts any of the 10 real data fields, yet still blocks the continuation merge outright because `is_continuation_table()` requires both fragments to have exactly 11 columns, silently skipping the county's total-row cross-check.** Wajir's subheader row reads `[None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', None, 'Dev']` (phantom `None` at index 10, after Absorption Rec and before Absorption Dev), and every data row follows the identical shape, e.g. County Executive: `['County Executive', '522', '-', '522', '-', '518', '-', '99.2', '-', '99.2', '-', None]` — the real `absorption_dev` (`'-'`) still lands correctly at index 10 since `process_department_table()` only reads indices 1-10, so the trailing `None` at index 11 is silently and safely discarded. Confirmed all 15 real departments on page 492 extract with correct, uncorrupted values. The only actual cost: page 493 (TOTAL row only, same 12-column shape) never merges into page 492's table (log: `Not standard department tables: 12 and 12 columns`), and since it then yields zero department records of its own, `validate_totals()` never runs at all (`if not total_row or not dept_records: return []`) — the first confirmed case where this bug family causes no data corruption and no department loss, only a silently skipped validation step. Also confirms `is_continuation_table()`'s exact-11-column requirement is stricter than `is_department_table_header()`'s own accepted 9-13 range, a real inconsistency between the two checks worth resolving together with the other spurious-column fixes. Found 2026-09-24 (Phase 4e, twenty-sixth PDF surveyed); not fixed — see Phase 4e below.
- [ ] **2021_22/04 — brand new `clean_numeric()` parsing gap: a genuine source-document typo using a double comma instead of comma-then-period isn't recognized by the existing single-comma-as-decimal special case, silently producing a ~100x-inflated value instead of failing loudly or correcting it.** Kiambu's Health Services row (page 166) prints `'5,021,81'` for what should clearly read `'5,021.81'` (`exchequer_rec`) — `clean_numeric()`'s comma-as-decimal case requires the whole string to match `^-?\d+,\d{1,2}$` (exactly one comma), so this two-comma string falls through to the generic `.replace(',', '')` path, which drops the decimal point entirely and yields `502181.0`. This single corrupted cell alone accounts for kiambu's exchequer_rec total-row mismatch (departments summing to 509501.6 vs. a reported 12343.4) — the largest-magnitude new issue found this run. Confirmed via direct raw-table inspection that every other cell in the same row and table is clean and correctly column-aligned, ruling out a spurious-column explanation — this is purely a `clean_numeric()` parsing gap on a genuinely malformed source string, distinct from every spurious-column finding above. Found 2026-09-24 (Phase 4e, twenty-sixth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2022_23/02 — brand new merge-architecture gap: `_merge_consecutive_continuations()` only ever merges one pair of tables at a time (a single `skip_next` lookahead), so a genuine 3-page department-table continuation leaves its third page orphaned as a standalone table — and that orphan then falls victim to 2018_19/03's already-known `find_data_start_row()` "dev"-substring bug in its most severe form yet: total silent erasure of a department, with zero validation warning.** `find_data_start_row()` half — Fixed 2026-09-26 (Phase 4g fix cycle 4, catalog bug #5); "Livestock, Veterinary and Fisheries Development" is now recovered from page 514's orphan fragment instead of being erased outright. PDF-wide floor bumped 690→692 records (47 counties unchanged). The merge-architecture gap itself (catalog bug #7) — Fixed 2026-09-26 (Phase 4g fix cycle 6); `_merge_consecutive_continuations()` now loops until no further continuation is found, so page 514 correctly merges into tharaka nithi's main table instead of being left standalone. Record count for the PDF is unchanged (692) since page 514's department was already being recovered by cycle 4's fix — this cycle only corrects the grouping/structure, not the count. Tharaka Nithi's table spans pages 512 (1 department), 513 (14 departments, no Total row — `Table2 complete: False`), and 514 (1 department, "Livestock, Veterinary and Fisheries Development", plus the real TOTAL row). The merge step correctly combines 512+513 (15 departments), but never re-checks whether page 514 continues that merged result, leaving it as its own standalone (page, table, county) entry — still correctly attributed to `tharaka nithi` by county-heading tracking, so this is not a misattribution bug. When that standalone table is processed on its own, `find_data_start_row()` (extract_departments.py:374, `any(keyword in first_cell for keyword in ['department', 'rec', 'dev'])`) misclassifies its only real data row as a header row, because "Livestock, Veterinary and Fisheries Development" contains the substring "dev" — identical root cause to 2018_19/03's kisii finding, but a worse outcome: there, the bug only shifted a merged table's start index by one row; here, with exactly one real data row in the table, the bug skips past the only data row entirely, leaving just the TOTAL row, which `process_department_table()`'s own total-row filter then also skips — net zero records from page 514. `validate_totals()` never fires either (`if not total_row or not dept_records: return []` short-circuits on the empty list), so this data loss produces no log warning at all, confirmed directly: tharaka nithi's final 15 records are exactly the 512+513 merge's departments, with Livestock, Veterinary and Fisheries Development completely absent. First confirmed 3-page (not 2-page) department-table continuation found in Phase 4e. Found 2026-09-24 (Phase 4e, twenty-seventh PDF surveyed); not fixed — see Phase 4e below.
- [ ] **2022_23/02 — second confirmed instance of 2021_22/04's double-comma `clean_numeric()` typo, this time in a TOTAL row rather than a department row.** Migori's own TOTAL row (page 343) prints `budget_rec` as `'7,027,54'` — clearly a typo for `'7,027.54'`, the same double-comma pattern as kiambu's `'5,021,81'` in 2021_22/04. `clean_numeric()`'s single-comma-as-decimal special case doesn't match (two commas), so it falls through to plain comma-stripping and yields `702754.0`, a ~100x inflation that fully explains the run's `migori: budget_rec sum mismatch (departments sum: 7027.5, reported total: 702754.0)` warning. Confirmed via direct raw-table inspection; the same row's `exchequer_dev` cell, `'5,5'`, is a genuinely different (single-comma) malformed value that `clean_numeric()` already handles correctly as `5.5`. Since `validate_totals()` compares against this already-corrupted parsed total, the flagged mismatch is itself a downstream artifact of the parsing gap, not an independent source arithmetic error. Found 2026-09-24 (Phase 4e, twenty-seventh PDF surveyed); not fixed — see Phase 4e below.
- [x] **2022_23/03 — fourth cross-era recurrence of the `is_department_table_header()` 13-column-exclusion bug (`range(9, 13)` silently excludes 13), this time on Turkana's own table.** — Fixed 2026-09-25 (Phase 4g fix cycle 1, catalog bug #8; re-verified Turkana recovered, floor bumped 46→47 counties). Confirmed the same mechanism as 2014_15/03 (Kwale/Lamu), 2015_16/03 (Trans Nzoia), and 2017_18/04 (Kitui): pdfplumber over-splits two of the table's metric-pair header cells into 3 sub-columns each instead of 2, producing a genuinely 13-column table that the header-detection column-count gate rejects outright. Turkana's county-heading detection (`"Government of Turkana"`, page above) works correctly in isolation — the table is simply never recognized as a department table at all, so Turkana contributes zero records with no validation warning. Found 2026-09-25 (Phase 4e, twenty-eighth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2022_23/03 — worst instance yet of 2018_19/03's `find_data_start_row()` "dev"-substring bug: for the first time, it drops two consecutive departments from a single table instead of just one.** — Fixed 2026-09-26 (Phase 4g fix cycle 4, catalog bug #5). Both consecutive "Development"-named departments recovered; floor bumped 703→705 records (47 counties unchanged). Homa bay's table lists "Agriculture and Livestock Development" as an early data row, immediately followed by a second department whose name also contains "Development" (its Talent Development / Cultural Heritage / Gender Equity portfolio). Because `find_data_start_row()`'s substring check (`any(keyword in first_cell for keyword in ['department', 'rec', 'dev'])`, extract_departments.py:374) re-triggers on each successive row until it finds one that doesn't contain "dev", both consecutive "Development"-named departments are skipped in a row rather than just the first — a straightforward severity escalation of the same root cause already tracked at 2018_19/03 and 2022_23/02, not a new bug class. This fully explains 5 of homa bay's 6 total-row mismatches; the 6th (`expenditure_dev`) has a compound cause also involving a genuine, isolated source transcription error in "Education and Human Capital Development"'s own printed `expenditure_dev` cell (2,328.88, physically implausible against its own `exchequer_dev` of 2.33). Found 2026-09-25 (Phase 4e, twenty-eighth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2022_23/04 — fourth confirmed instance of the Busia/bungoma/kakamega page-split bug (2016_17/04, 2020_21/04, 2021_22/01), and the first to cause TOTAL loss of a county rather than a partial one.** — Fixed 2026-09-26 (Phase 4g fix cycle 3: `_recover_orphaned_continuation_fragments()`, catalog bug #3). Tana River's department table splits across pages 614 and 615: page 614 carries the full 3-row header (main label row, a blank row, and the Rec/Dev sub-header row) but literally zero data rows follow it on that page — confirmed via direct `page.extract_tables()`, the header-carrying fragment is exactly 3 rows long. All 15 real departments plus a genuine, internally-consistent TOTAL row sit on page 615 instead, but that page opens directly with `'County Assembly'` as its first row — no header text of any kind — so `has_recurrent_development_structure()` finds zero "Rec"/"Dev" occurrences and page 615 is never even logged as a department-table candidate. Because page 614's own fragment has no data rows to yield, `process_department_table()` returns nothing for tana river at all (log: "No data rows found after headers") — every prior instance of this bug family lost only part of a county's departments (the header page always had *some* surviving data rows); this is the first case where the split point falls immediately after the header with nothing else on that page, so the entire county (0 departments, previously 15+Total) is lost with zero validation warning (`validate_totals()` never runs since `dept_records` is empty). Found 2026-09-25 (Phase 4e, twenty-ninth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2022_23/04 — the 2022_23/02 tharaka-nithi merge-architecture gap (`_merge_consecutive_continuations()` only merges one pair of tables at a time) recurs three times in a single PDF — homa bay, turkana, and uasin gishu each have a genuine 3-page department table, and each one's third page is left orphaned as its own standalone table.** Fixed 2026-09-26 (Phase 4g fix cycle 6, catalog bug #7); `_merge_consecutive_continuations()` now loops until no further continuation is found, so all three counties' third pages correctly merge into their main tables and the spurious `validate_totals()` mismatches described below disappear. PDF-wide record count is unchanged (686) since all three counties' departments were already being extracted and counted correctly — this cycle only fixes the false-positive validation and the table grouping. Unlike tharaka nithi's case, where the orphan page's one real department was fully erased by the `find_data_start_row()` substring bug (producing zero records and thus no validation warning at all), turkana's orphan (page 669, 1 department — "Lodwar Municipality Board" — plus the table's real TOTAL row) and uasin gishu's orphan (page 702, 5 departments plus TOTAL) both extract cleanly with no data loss. The visible cost instead is purely a `validate_totals()` false-positive: the orphan fragment's tiny department subset gets checked against the real grand-total row for the *entire* table (which the earlier, successfully-merged first-two-pages fragment never even reaches, since `find_total_row()` finds nothing on those pages and returns `[]`). Confirmed by hand for both: turkana's flagged sums (108.3/172.4/103.2/58.7/84.1/111.8 across the 6 summed fields) match Lodwar Municipality Board's own row (108.30/172.42/...) exactly, and uasin gishu's flagged sums (253.1/926.5/...) match the sum of its 5 orphaned departments' own rows exactly — both against the real reported totals (12,528.85 and 7,308.95 respectively). Accounts for 12 of this run's 63 new issues. First confirmed case of this bug family recurring within a single PDF, and the first two instances where the orphan causes a spurious validation warning rather than a silent data loss. Found 2026-09-25 (Phase 4e, twenty-ninth PDF surveyed); not fixed — see Phase 4e below.
- [x] **2022_23/04 — homa bay's own 3-page table (pages 139-141, the third instance of the merge-architecture gap above) additionally compounds with the `find_data_start_row()` substring bug, this time triggered on two consecutive rows by two *different* keywords, including a keyword never seen triggering this bug before.** `find_data_start_row()` half — Fixed 2026-09-26 (Phase 4g fix cycle 4, catalog bug #5); both departments (the `'department'`-keyword and `'dev'`-keyword rows) now recovered. PDF-wide floor bumped 683→686 records (47 counties unchanged). The underlying 3-page merge-architecture gap (catalog bug #7, tracked at the "third instance" bullet above) — Fixed 2026-09-26 (Phase 4g fix cycle 6); homa bay's 3rd-page orphan (Homa Bay Municipal Board + the table's real Total row) now correctly merges into the main table instead of being left standalone. After the 139+140 merge, `find_data_start_row()` skips "Office of the Deputy Governor and County Department of Agriculture and Livestock" (the first real data row) — not because of "dev", but because its own name contains the literal substring `'department'` (from "...County **Department** of Agriculture...") — the first confirmed instance of the `'department'` keyword itself (rather than `'dev'`) causing a false skip. It then also skips the next row, "Gender Equality and Inclusivity, Youth, Sports, Talent Development, Cultural Heritage and Social Services", via the already-familiar `'dev'`-in-"Development" trigger. Both are genuine departments with real data (confirmed via raw-table inspection: 197.61/491.50 and 89.19/130.87 respectively for `budget_rec`/`budget_dev`), so homa bay loses 2 of its 14 real departments (14%) on top of the 3rd-page orphan's spurious total-row mismatches described above — the compounding of two independently-tracked bug classes onto the same county in the same PDF. Found 2026-09-25 (Phase 4e, twenty-ninth PDF surveyed); not fixed — see Phase 4e below.
- [ ] **2022_23/04 — kiambu's own table (page 207) contains a duplicate department row: "County Assembly" is printed twice, once as the first data row and again immediately before the real TOTAL row, with byte-identical values both times** (`'1,528.01', '100.00', '1,186.37', '-', '1,186.38', '-', ...`). Confirmed via direct raw-table inspection — not a pdfplumber merge artifact (kiambu's table is a single, non-continued page). Fully explains all 4 of kiambu's flagged total-row mismatches: each summed field's excess over the reported total exactly equals County Assembly's own duplicated value (budget_rec +1,528.0, budget_dev +100.0, exchequer_rec +1,186.3, expenditure_rec +1,186.4); its `exchequer_dev`/`expenditure_dev` cells are both `'-'`, so those two fields contribute zero extra and aren't flagged, consistent with only 4 (not 6) fields showing a mismatch. Same genuine-source-duplicate-row pattern as the original 2020_21/03 baseline's trans nzoia finding, not a new bug class. Found 2026-09-25 (Phase 4e, twenty-ninth PDF surveyed); not fixed — see Phase 4e below.
- [ ] 2022_23/04 — remaining new issues not dug into further per the survey's lightweight bar: nairobi city's `budget_dev` and siaya's `exchequer_rec` total-row mismatches are each off by almost exactly a factor of 10 (92,440.0 vs 9,244.0; 53,697.4 vs 5,367.4) — consistent with a genuine dropped/added zero in the source Total row's print, the same class of typo already established for kiambu 2021_22/04 and migori 2022_23/02 (there via a double-comma parsing gap; here more likely a straight source misprint, not yet confirmed via page-image rendering). makueni (6 fields), nyeri (3 `dev` fields), kilifi (`expenditure_rec`), and nyamira (`budget_rec`) total-row mismatches, plus the kericho/kisii/kwale/siaya/wajir ratio-column mismatches, fit the already-established genuine-source-arithmetic-error pattern. Found 2026-09-25 (Phase 4e, twenty-ninth PDF surveyed).
- [x] **2023_24/01 — new mirror-image sub-variant of the `len(row) < 11` metric-pair-missing bug family: kakamega's own table (page 168) is genuinely 9 columns, but this time it's the Expenditure-to-Exchequer-Issues ratio pair missing entirely, not Absorption Rate.** Kakamega's subheader row reads `[None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev']` — 4 genuine metric pairs (Budget/Exchequer/Expenditure/Absorption), with no Expenditure-to-Exchequer column pair printed anywhere on the page. This is the inverse of 2015_16/03's Turkana (the first confirmed instance of this family), whose 9-column table was missing Absorption instead and kept Expenditure-to-Exchequer. Kakamega's own heading is detected correctly (no misattribution) but every 9-element data row is silently dropped by `process_department_table()`'s hard-coded `if not row or len(row) < 11` floor, with zero validation warning. Found 2026-09-25 (Phase 4e, thirtieth PDF surveyed). Fixed 2026-09-26 (Phase 4g fix cycle 5, catalog bug #6; re-verified kakamega and kisumu below both recovered together, floor bumped 45→47 counties, 695→723 records).
- [x] **2023_24/01 — third cross-PDF confirmed instance of the same 10-column `len(row) < 11` signature first seen 2016_17/03's Nairobi City: kisumu's own table (page 225) is missing only the Dev half of the Expenditure-to-Exchequer-Issues pair.** Kisumu's subheader row reads `[None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Rec', 'Dev']` — two `'Rec'`s back-to-back where every other county has `'Rec', 'Dev'`, identical to 2016_17/03's finding. Kisumu's own heading is detected correctly (no misattribution); every 10-element data row is silently dropped by the same 11-column floor, with zero validation warning. Found 2026-09-25 (Phase 4e, thirtieth PDF surveyed). Fixed 2026-09-26 (Phase 4g fix cycle 5, catalog bug #6; re-verified alongside kakamega above, same PDF/floor bump).
- [x] **2023_24/01 — [Fixed 2026-09-25, Phase 4g fix cycle 1, catalog bug #1] sixth confirmed instance of the spurious-extra-column bug family (after kisii 2018_19/03, embu 2020_21/04, mandera 2021_22/03, machakos 2021_22/04, wajir 2021_22/04), landing in the same Exchequer Issues Rec/Dev-pair location as mandera, and the first instance where the blocked merge produces a new total-row-mismatch shape rather than a lost or corrupted-in-place department.** Nairobi city's table spans pages 379 (3 departments, no Total row) and 380 (16 departments plus the table's real grand Total row); both fragments are 12 columns with a phantom `None` inserted between Exchequer Issues Rec and Dev (subheader `[None, 'Rec', 'Dev', 'Rec', None, 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev']`), so `is_continuation_table()` rejects the merge outright (log: `Not standard department tables: 12 and 12 columns`) and both pages are processed independently. Because `process_department_table()` reads fixed indices `row[1]`-`row[10]`, every field from `exchequer_dev` onward shifts by one for all ~19 departments on both pages — confirmed directly on "Agriculture, Livestock Development, Fisheries & Forestry" (`['...', '293.91', '123.96', '38.94', None, '-', '23.93', '-', '61.5', '-', '8.1', '-']`): the real `exchequer_dev` (`'-'`, index 5) is skipped, `expenditure_rec` reads it instead of the real `23.93`, `expenditure_dev` reads the real `expenditure_rec`, both ratio fields and `absorption_rate_rec` cascade the same way, and the true `absorption_rate_dev` (index 11) is never read. 12 of the run's new issues are `dev` absorption-rate mismatches directly attributable to this shift (e.g. County Public Service Board: calculated 68.7% vs. its own shifted "reported" 5.4%). Because the merge never happens, the 3-department first fragment (page 379, no Total row of its own) and the 16-department second fragment (page 380) are validated separately — the second fragment's department sum is checked against the real Total row, which was computed across all 19 departments including the 3 on page 379, producing 4 of the run's new total-row mismatches (budget_rec 23266.6 vs. 28315.6, budget_dev, exchequer_rec, expenditure_dev). This is a new total-row-mismatch shape: previous causes were rounding, scale, duplicate rows, or an orphaned *third* continuation page — here it's an orphaned *first* fragment caused by the spurious column blocking the merge outright. Found 2026-09-25 (Phase 4e, thirtieth PDF surveyed); not fixed — see Phase 4e below.
- [x] 2023_24/01 — samburu's own printed Total row (page 461) is a newly-observed genuine source-document defect, not a pipeline bug: it reprints the first department's ("County Executive") own row verbatim across every monetary field (`'500.20', '16.26', '81.69', '-', '81.69', '-'`, byte-identical to County Executive's own row) instead of computing an actual sum, with only the ratio/absorption fields independently calculated (`98.4%`/`21.3%` vs. County Executive's own `100.0%`/`16.3%`). Confirmed via direct raw-table inspection — fully explains the run's largest total-row gap (department sum 4729.2 vs. reported "total" 500.2, a ~9.4x mismatch, on 4 of 6 additive fields). Root-caused 2026-09-25 (Phase 4e, thirtieth PDF surveyed); confirmed genuine source-document error, nothing to fix in code.
- [x] **2023_24/02 — [Fixed 2026-09-25, Phase 4g fix cycle 1, catalog bug #1] new escalation of the spurious-extra-column bug family: Nairobi's own table (page 421) carries two independent spurious-column insertions simultaneously plus a trailing empty column, pushing its total column count to 14 — past even the already-known 13-column-exclusion range — causing the entire county to be silently dropped rather than just partially corrupted or excluded-by-one.** Its subheader row reads `[None, 'Rec', 'Dev', 'Rec', None, 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', None, 'Dev', '']` — a phantom `None` inside the Exchequer Issues Rec/Dev pair (index 4, the same position already seen in mandera 2021_22/03 and nairobi city 2023_24/01), a second phantom `None` inside the Absorption rate Rec/Dev pair (index 11, the first confirmed instance of a spurious column landing in this position), and a trailing empty 14th column. `is_department_table_header()`'s column-count gate (`expected_col_count_range = (9, 13)`) rejects the table outright at Step 1, before any header-pattern or Rec/Dev structure check runs — confirmed via direct `page.extract_tables()` inspection and a full-log grep showing zero mentions of "nairobi" anywhere in the run's `Found department table`/`Processing department table` lines. County-heading detection is irrelevant here since the table itself never becomes a candidate: this is a pure, silent, total county loss with no validation warning at all (46/47 counties extracted, not 47/47). The table's own caption reads "Table 3.206: Nairobi County..." (dropping "City" from the usual "Nairobi City County"), but since the failure is a column-count rejection rather than a caption-matching miss, this wording difference is incidental, not causal. Found 2026-09-25 (Phase 4e, thirty-first PDF surveyed); not fixed — see Phase 4e below.
- [x] **2023_24/02 — [Fixed 2026-09-25, Phase 4g fix cycle 1, catalog bug #1] second confirmed instance of 2023_24/01's blocked-merge spurious-column sub-variant, landing on isiolo with the identical subheader signature and Exchequer-pair spurious-column position as nairobi city 2023_24/01, confirming it recurs across consecutive quarters of the same report era.** Isiolo's table spans pages 150 (10 departments, no Total row of its own) and 151 (2 departments — Health Services, Municipal Administration — plus the table's genuine grand TOTAL row); both fragments are independently 12 columns with a phantom `None` inserted between Exchequer Issues Rec and Dev (subheader `[None, 'Rec', 'Dev', 'Rec', None, 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev']`), so `is_continuation_table()` rejects the merge outright (log: `Not standard department tables: 12 and 12 columns`) and both pages are processed independently, each still correctly attributed to `isiolo`. Because `process_department_table()` reads fixed indices `row[1]`-`row[10]`, every field from `exchequer_dev` onward shifts by one on all 12 real departments across both pages; confirmed exactly by hand on the page-151 fragment's two departments — Health Services' and Municipal Administration's own corrected `exchequer_dev`/`expenditure_rec`/`expenditure_dev` values (4.70+64.27, 667.65+18.93) sum to the run's flagged corrupted `expenditure_rec`/`expenditure_dev` totals (69.0, 686.6) to the decimal, and the unaffected `budget_rec`/`budget_dev`/`exchequer_rec` fields also sum exactly (1426.3, 209.8, 483.7). Because the merge never happens, the 2-department page-151 fragment is validated against the table's real, page-151-only grand Total (which correctly totals all ~12 departments across both pages) — producing 5 of the run's new total-row mismatches (budget_rec, budget_dev, exchequer_rec, expenditure_rec, expenditure_dev), the identical mismatch shape as nairobi city 2023_24/01. Page 150's 10 departments carry the same index-shift corruption but generate no total-row validation warning at all, since that fragment has no Total row of its own (`find_total_row()` finds nothing to check against) — instead they surface as 23 department-level ratio/absorption-rate mismatches, for 28 of this run's 81 new issues attributable to isiolo alone. Found 2026-09-25 (Phase 4e, thirty-first PDF surveyed); not fixed — see Phase 4e below.
- [ ] **2023_24/03 — a new, most-severe-yet escalation of the page-specific pdfplumber cell-merging glitch family (first seen kilifi 2015_16/04, then uasin gishu 2022_23/03), this time corrupting an entire well-formed table and causing full county loss with zero validation warning.** Taita taveta's own table (page 529) is confirmed, via a rendered page image, to be a clean, fully intact 13-department table with a correct grand Total row and no source-document defects of any kind — yet `page.extract_tables()` returns the header/subheader rows correctly (11 columns) while 12 of its 13 data rows have `budget_rec` through `expenditure_rec` (columns 1-5) collapsed into a single space-joined string glued onto the department-name cell (e.g. row for Finance and Economic Planning: `['Finance and Economic Planning 258.38 200.00 159.03 126.50 159.03', None, None, None, None, None, '126.50', '100.0', '100.0', '61.55', '63.25']`), leaving those 5 columns `None` on every affected row; only the genuine Total row (`['Total', '4,973.94', '2,328.02', ...]`) extracts with all 11 columns intact and matches the source image exactly. Unlike kilifi 2015_16/04 (glued cells confined to one column, all 13 departments still produced records with a single `NaN` field) or uasin gishu 2022_23/03 (glitch confined to the TOTAL row alone), here the glitch is broad enough across the table body that `process_department_table()` produces zero valid department records for the whole county — taita taveta is silently dropped entirely (46/47), with no total-row or department-level validation warning at all since there are no extracted rows to check against anything. Found 2026-09-25 (Phase 4e, thirty-second PDF surveyed); not fixed — see Phase 4e below.
- [x] **2024_25/03 — new header-wording variant of the already-open header-substring-fragility bug: "Exchequer Received," in place of "Exchequer Issues", combined with a dropped word in the "Expenditure to Exchequer Issues (%)" column header, drops kajiado and taita taveta below the 5/6 exact-pattern threshold even though both tables are otherwise well-formed, standard 11-column tables.** Kajiado's table (pages 181-182) has its Expenditure-to-Exchequer header cell reduced to bare `'Expenditure\nto (%)'` (no "Exchequer Issues" at all), and taita taveta's table (page 583) has it as `'Expenditure\nExchequer\n(%)'` (missing "to"); both also read `'Exchequer Received, (Kshs.Million)'` / `'Exchequer Received, (Kshs.\nMillion)'` instead of "Exchequer Issues" for the Exchequer-pair header. `is_department_table_header()` counts only 4 of 6 exact patterns for each (missing `'exchequer issues'` and `'expenditure to exchequer'`), one short of the `>= 5` gate, so both tables are silently skipped — confirmed via direct `find_tables()` inspection that both are otherwise standard, fully intact 11-column tables with correct Rec/Dev structure and clean data. Same underlying fragility already flagged for Marsabit's "Budget **Estimates** Allocation" variant above, now confirmed causing full county loss (not just a near-miss) for the first time, and the first time it's hit two counties in one PDF via the same wording change. Found 2026-09-25 (Phase 4e, thirty-fifth PDF surveyed) — Fixed 2026-09-26 (Phase 4g fix cycle 7, catalog bug #12): the exchequer-issues pattern now also accepts `'exchequer\s+received'`, and the expenditure-to-exchequer pattern now also accepts a bare `'expenditure\s+to\s+\(%'` (kajiado's shape) or `'expenditure\s+exchequer'` with no "to" (taita taveta's shape) — both re-verified live against the real tables (kajiado: `pdf.pages[180]`/`pdf.pages[181]`; taita taveta: `pdf.pages[582]`), now 6/6 patterns for both — the `'exchequer\s+received'` alternative alone already covers their Exchequer-pair header, so the exchequer-issues pattern isn't even the one still missing.
- [ ] **2024_25/03 — nandi's own department table (pages 487-488) is printed with a genuinely reduced 7-column structure, missing the Expenditure and Absorption-rate column pairs entirely.** Header row: `['Department', 'Budget Allocation (Kshs.)', None, 'Exchequer Issues (Kshs.)', None, 'Expenditure to Exchequer\nIssues (%)', None]` — only Budget Allocation, Exchequer Issues, and the Expenditure-to-Exchequer-Issues ratio are present; no Expenditure or Absorption rate columns appear anywhere on either page. Fails `is_department_table_header()`'s column-count floor (`expected_col_count_range = (9, 13)`) outright at Step 1, before the pattern/Rec-Dev checks run. County heading detection works correctly (no misattribution) — this looks like a genuine data-availability gap in Nandi's own submission for the quarter (the county reported less than the standard 5 metric-pairs), consistent with the project's established "some counties just have no [complete] department table this quarter" finding, rather than an extraction defect. Found 2026-09-25 (Phase 4e, thirty-fifth PDF surveyed); not fixed — see Phase 4e above.
- [ ] **2020_21/01 — malformed source PDF crashes the extraction pipeline outright (pdfminer `PSSyntaxError`), aborting the whole PDF rather than just mis-detecting or corrupting a table.** `extract_departments.py --year 2020_21 --quarter 01` raises `pdfplumber.utils.exceptions.PdfminerException: Invalid dictionary construct: [/'ActualText', b'\xfe\xff', /b')', 42, /b'D']` inside `extract_text_with_font_sizes()` (`self.extract_text_with_font_sizes(page)` → `page.chars` → pdfplumber's lazy `.objects` parse → pdfminer's content-stream interpreter), which means at least one page's content stream contains a malformed `/ActualText` marked-content dictionary that pdfminer's parser can't tolerate. Found 2026-09-25 during Phase 4g's setup pass (full 46-PDF corpus sweep) — not one of Phase 4e's 35 surveyed findings, since this PDF wasn't part of that survey's scope-only sampling in the same way. Unlike the already-cataloged Phase 4f bugs (all of which degrade gracefully — dropping a county, corrupting a field, etc.), this one prevents `find_department_tables()` from running at all, so the PDF currently contributes zero rows regardless of what page it's on. Needs its own fix (most likely: catch `pdfplumber.utils.exceptions.PdfminerException` per-page inside the page-iteration loop and skip just the unparseable page, rather than letting it propagate and kill the whole extraction) before this PDF can be given a `test_department_regression.py` floor. Not fixed — not yet triaged against the Phase 4f fix order, but its severity (total data loss on an otherwise-in-scope PDF) puts it at least on par with the P0 items.

- [ ] **2024_25/03 — bomet's entire county is silently scaled ×1,000,000 too small: its own header genuinely declares plain "(Kshs.)" (not "(Kshs. Million)"), correctly triggering the existing plain-Kshs auto-scaling logic, but the actual printed cell values are themselves already in millions — the inverse of the unit-mislabeling defect Phase 4b fixed.** Page 61's header reads `'Budget Allocation\n(Kshs.)'` / `'Exchequer Issues\n(Kshs.)'` / `'Expenditure (Kshs.)'`, and the table's own Total row prints `'6,544.32', '3,235.81', ..., '3,863.52', '877.39'` — plausible only as millions (a county's total recurrent expenditure of 3,863.52 literal shillings is absurd). The pipeline takes the header's "(Kshs.)" label at face value and divides every monetary cell by 1e6, so every one of bomet's 11 departments' `budget_rec`/`budget_dev`/`exchequer_rec`/`exchequer_dev`/`expenditure_rec`/`expenditure_dev` values ends up three orders of magnitude too small (e.g. Administration and Public Service's `expenditure_rec` reads `0.001403` instead of the true ~`1.403`); `absorption_rate_rec`/`dev` and the ratio fields are unaffected since they're printed directly as percentages, not derived from the scaled values, so they stay correct and internally consistent with each other even though the underlying monetary fields are wrong. This means bomet's monetary columns are wrong for every department but the bug produces no internal ratio inconsistency, so it's essentially invisible except via `validate_totals()`, which happened to independently catch a genuine, unrelated ~6.4% total-row discrepancy underneath the scaling (see 4e narrative above) and surfaced it with a misleadingly-rounded `"(departments sum: 0.0, reported total: 0.0)"` message (the `.1f` format in `find_total_row`'s issue-message f-string rounds both scaled-down quantities to zero). Found 2026-09-25 (Phase 4e, thirty-fifth PDF surveyed); not fixed — see Phase 4e above.

## Phase 4f — Bug Catalog (consolidating Phase 4e findings by class)

The 35 "Open" bullets above are a chronological survey log — one narrative
write-up per PDF/county instance, with the page numbers, confirmed quotes,
and hand-verification detail Phase 4g's fixes will need. That log makes it
hard to answer "what's the highest-impact bug to fix first," because a
single underlying bug class is often scattered non-adjacently across 2-12
different entries. This section is a derived index only — it groups those
same findings by root cause and ranks them by blast radius (how many
PDFs/counties they hit, and how silent/severe the failure is). It does not
replace the Open bullets; every instance cited below is fully sourced there.

Two categories of findings are deliberately **not** in the table: (1)
total-row/ratio validation "issues" that were hand-verified against clean,
correctly-aligned department rows and traced to the source PDF's own
arithmetic errors (the established `KNOWN_SOURCE_ISSUES.csv`-style pattern —
dozens of instances threaded through 4e, e.g. kericho, meru, samburu, lamu),
and (2) genuine data-availability gaps where a county simply filed no
department table that quarter (Marsabit/Tana River/Wajir 2017_18/01, Tana
River 2018_19/01, nandi's reduced 7-column table 2024_25/03) plus the
2017_18/02 no-county-PDF scope fact. Neither is a pipeline defect.

| # | Bug class | Instances | PDFs / counties hit | Root cause | Fix location | Priority |
|---|-----------|-----------|----------------------|------------|---------------|----------|
| 1 | Spurious-extra-column family (phantom column shifts fixed-index mapping) | 12 | 2018_19/03 (kisii); 2020_21/04 (embu); 2021_22/03 (mandera); 2021_22/04 (machakos, wajir); 2023_24/01 (nairobi city); 2023_24/02 (isiolo, nairobi — 14-col total loss); 2023_24/04 (kajiado); 2024_25/02 (marsabit, nairobi city, nakuru) | pdfplumber's grid inserts a phantom `None` column at a varying position (leading, trailing, or mid Rec/Dev-pair); `process_department_table()`'s fixed `row[1]`-`row[10]` indexing shifts every downstream field | `process_department_table()` column mapping (needs subheader-relative mapping, not fixed indices); `is_continuation_table()`'s exact-11-column equality check | **P0** |
| 2 | Caption-regex gluing variants (dot-glued "Table.N:", fully-glued "TableN:", space-before-colon, missing space before/after "County", accented characters) | ~24 counties | 2015_16/03 (×4); 2015_16/04 (×2); 2016_17/02 (×2); 2016_17/04 (×16, largest single-PDF instance); 2017_18/04 (Kitui, compounds with #8); 2018_19/01 (×2); 2018_19/04 (Samburu→nyeri); 2019_20/02 (×4, incl. first double-absorb into kajiado) | `_detect_county_from_caption()`'s regex is too strict on separator punctuation, spacing around "County", and character set (ASCII-only); a failed match falls through to fill-forward, silently misattributing the real table onto whichever county was detected previously | `_detect_county_from_caption()` | **P0** |
| 3 | Page-split: header and data rows split across a page boundary, neither half individually recognizable | 4 | 2016_17/04 (Busia); 2020_21/04 (bungoma); 2021_22/01 (kakamega); 2022_23/04 (Tana River — first total, not partial, loss) | `find_department_tables()` Step 1 discards a `<3`-row header-only fragment (`len(table) < 3`); the paired headerless data fragment on the next page never matches `is_department_table_header()` since it has no header text to pattern-match | `find_department_tables()` / `is_department_table_header()` | **P0** |
| 4 | pdfplumber cell-merging glues/drops numeric columns (escalating severity) | 3 | 2015_16/04 (Kilifi — 1 field NaN'd, fixed); 2022_23/03 (Uasin Gishu — TOTAL row garbled, still open); 2023_24/03 (Taita Taveta — full county loss, 12/13 recovered) | Page-specific missing column-boundary line in pdfplumber's table grid; glues 2+ numeric cells into one department-name-adjacent string | `repair_glued_numeric_cells()` (whitespace-token redistribution) + `find_data_start_row()` widened scan (`row[1:6]` → `row[1:]`); Uasin Gishu's character-interleaved variant needs its own fix, not attempted | **P0** |
| 5 | `find_data_start_row()` substring false-positive drop | 6 | 2018_19/03 (kisii); 2022_23/02 (tharaka nithi — total erasure, 1-row table); 2022_23/03 (homa bay, 2 consecutive depts); 2022_23/04 (homa bay, 2 depts, new `'department'`-keyword trigger); 2024_25/02 (bungoma, kisumu) | `any(keyword in first_cell for keyword in ['department','rec','dev'])` (extract_departments.py:374) is a substring match, not a header-role check — trips on any department name merely containing "dev"/"department" | `find_data_start_row()` (extract_departments.py:374) | **P0** |
| 6 | `len(row) < 11` hard-coded metric-pair-count floor | 5 | 2015_16/03 (Turkana, 9-col); 2016_17/03 (Nairobi City, 10-col); 2023_24/01 (kakamega 9-col mirror-image, kisumu 10-col); 2024_25/02 (west pokot) | Assumes all 5 metric-pairs always exist; genuinely-shorter tables (missing Absorption or Expenditure-to-Exchequer pair) have every data row silently dropped, zero validation warning | `process_department_table()` row-length floor (extract_departments.py:1059) | **P0** |
| 7 | Merge-architecture gap: only one pair of continuation pages is ever merged | 5 counties / 3 PDFs | 2022_23/02 (tharaka nithi — 3rd page erased via #5); 2022_23/04 (homa bay, turkana, uasin gishu — spurious total-row mismatches instead); 2023_24/04 (kilifi, kajiado) | `_merge_consecutive_continuations()` uses a single `skip_next` lookahead and never re-checks whether the merged result itself continues onto a further page | `_merge_consecutive_continuations()` | **P0** |
| 8 | Column-count range gate too narrow (13-column exclusion + 15-column 3-way-split rejection) | 6 | 2014_15/03 (Kwale, Lamu); 2015_16/03 (Trans Nzoia); 2017_18/04 (Kitui); 2022_23/03 (Turkana); 2021_22/03 (West Pokot, 15-col) | `expected_col_count_range = (9, 13)` used as `range(9, 13)` = `{9..12}`, silently excludes 13 despite the comment implying inclusion; also too narrow for a genuine 15-col 3-way Rec/Dev/Rec split | `is_department_table_header()` column-count check — **one-line fix** for the 13-col part | **P0 (quick win)** |
| 9 | Missing caption-detection path for 2014_15-era plain `"Table N: X County..."` captions (no dotted section number) | era-wide | 2014_15/02, /03, /04 (confirmed recurring all 3 quarters surveyed) | Caption fallback hardcodes `Table\s+3\.\d+`; this era never uses a dotted section-number prefix at all | `_detect_county_from_caption()` (new era-specific pattern) | P1 |
| 10 | Third county-heading style with no "Government of" phrase and no usable caption (`"<N>.<N> <County> County"`) | era-wide, 2 PDFs | 2017_18/03 (total failure, 0/47); 2019_20/03 shares the identical heading style, compounded by #14 (0/47, unrelated fallback also fails) | `detect_county_heading()` has no pattern for a bare numbered section heading | `detect_county_heading()` (new third pattern) | P1 |
| 11 | Rec/Dev subheader-detection fragility (typo'd, abbreviated, or entirely absent Rec/Dev labels) | 4 | 2015_16/02 (Vihiga, "Rev" for "Rec"); 2014_15/03 (West Pokot, "DVT."); 2016_17/02 (Turkana, "DVT."); 2021_22/03 (Uasin Gishu, no subheader row printed at all) | `has_recurrent_development_structure()` counts literal `'rec'`/`'dev'` substrings with no tolerance for typos, abbreviations, or absence | `has_recurrent_development_structure()` | P1 |
| 12 | Header exact-pattern-match fragility (missing/reworded column wording) | 5+ | 2014_15/03 (era-wide missing "absorption" wording); West Pokot (letter-spaced headers); 2024_25/03 (kajiado, taita taveta — "Exchequer Received," / dropped "to"); already-known Marsabit "Budget **Estimates** Allocation" item (Bug Tracker Open, first line) | `is_department_table_header()`'s 6 exact-substring patterns have no fuzzy/synonym tolerance | `is_department_table_header()` pattern list | P1 |
| 13 | `validate_totals()` validates per-raw-table instead of per-county, producing false-positive mismatches whenever a merge is blocked | 3+ confirmed, latent in every unmerged case from #1/#7 | 2020_21/04 (embu); 2022_23/04 (turkana, uasin gishu orphan pages) | Validation scope is per-table, not post-merge/per-county, so a small fragment's department sum gets checked against a Total row that belongs to the whole (unmerged) table | `extract_all_departments()` per-table validation loop | P1 |
| 14 | Caption-separator typesetting quirk: U+2011 non-breaking hyphen instead of an ASCII period | 2 | 2019_20/03 (0/47, worst Phase 4e result — compounds with #10); 2019_20/04 (present but moot, primary heading path succeeds) | `Table\s+3\.\d+` requires a literal ASCII period; this era's captions use U+2011 as the chapter/table-number separator throughout | `_detect_county_from_caption()` | P1 |
| 15 | `clean_numeric()` double-comma typo not handled | 2 | 2021_22/04 (kiambu); 2022_23/02 (migori, in a TOTAL row) | Comma-as-decimal special case requires exactly one comma (`^-?\d+,\d{1,2}$`); a genuine double-comma source typo falls through to plain comma-stripping, producing a ~100x inflation | `clean_numeric()` | P1 |
| 16 | False-positive county-heading match on narrative prose | 1 (large blast radius) | 2014_15/02 (Kakamega — mislabels ~190 pages, pages 96-283) | Primary `Government of X` regex has no anchor beyond `font_size >= 11`; a body-paragraph sentence at the same font size matches | `detect_county_heading()` | P1 |
| 17 | pdfplumber clips the first character of every department-name cell | 1 (era-scoped, all rows on affected pages) | 2014_15/02 (Bomet page 45 confirmed; likely other pages this era) | Table-cell-boundary bug in pdfplumber's grid detection for this era's table geometry, distinct from the existing dehyphenation logic | none yet — needs a cell-boundary correction or `extract_text()` cross-check | P2 |
| 18 | Character-reversed / mirrored table rendering | 2 | 2014_15/02 (Kisii, Mandera) | Source content stream draws these specific tables mirrored/rotated 180°; genuine source anomaly, not a pdfplumber artifact | none yet — needs a reversed-header signature (e.g. `"TNEMTRAPED"`) plus a row/column/character-reversal transform | P2 |
| 19 | Duplicate department row printed twice in source | 2 | 2020_21/03 baseline (trans nzoia); 2022_23/04 (kiambu) | Genuine source-document duplication, not an extraction defect | optional: a duplicate-row detector in `process_department_table()` | P2 |
| 20 | Unit-scale inverse bug (header says plain "(Kshs.)" but values are already in millions) | 1 | 2024_25/03 (bomet) | Inverse of the Phase 4b unit-mislabeling defect; auto-scaling has no sanity check against implausibly-small results | unit-scaling logic near the Phase 4b fix | P2 |
| 21 | Misc rare rendering anomalies (numeric fragments embedded in department-name cell; interleaved/zippered duplicate caption text) | 2 | 2015_16/03 (Kisii); 2014_15/03 (Kiambu, cosmetic only, doesn't block extraction) | Distinct, unrelated pdfplumber row-layout / content-stream quirks, each single-instance so far | none yet | P2 |
| 22 | Trailing continuation table misattributed to the *next* county when its heading lands on the same physical page | 1 confirmed (likely latent elsewhere, masked until a page-position-aware fix exists) | 2017_18/03 (Baringo's page-42 continuation → bomet, 3 departments) | `find_department_tables()`'s per-page loop (extract_departments.py:1323-1336) scans a page's full text for a new heading and updates `current_county` for the *whole page* before extracting that page's tables, with no check for whether a table's content actually appears before or after the heading in reading order | `find_department_tables()` per-page loop — needs table/heading position awareness (e.g. via `page.find_tables()` bboxes vs. the heading line's own vertical position), not a one-line fix | P1 |

**#1 and #8 — Fixed 2026-09-25 (Phase 4g fix cycle 1).** Rather than doing #8 alone first as originally suggested below, empirical inspection of the real PDF data (Mandera, Machakos, Kitui, West Pokot) showed phantom columns corrupt data rows the same way they corrupt header rows, so widening the column-count gate alone would have let shifted-field rows through with no detection. Fixed together instead: `process_department_table()` now reads each table's own Rec/Dev subheader to build a positional field map (`_build_rec_dev_column_map()`) instead of using fixed `row[1..10]` indices, and `is_department_table_header()`/`is_continuation_table()`'s column-count gate widened from `(9, 13)` to `(9, 16)`. Covers every #1 sub-variant (leading/trailing/mid-pair phantom, 12/13/14-col) and every #8 instance (13-col exclusion, 15-col 3-way split). Verified via 12 new unit tests (`test_rec_dev_column_mapping.py`, real quoted fixtures from Mandera/Machakos/Kitui/West Pokot) plus the full 46-PDF regression floor sweep (zero regressions across 40 floored PDFs; floors bumped for the 4 PDFs that legitimately improved — see `test_department_regression.py`'s Phase 4g fix cycle 1 comment). Deliberately does not touch #6 (genuinely-shorter tables, still returns `None`/old fixed-index fallback) or #11 (missing/malformed subheader, e.g. Uasin Gishu).

**#2 — Fixed 2026-09-25 (Phase 4g fix cycle 2).** `_detect_county_from_caption()`'s regex widened to tolerate every gluing/spacing/character-set variant cataloged above: optional-or-glued separator between "Table" and the section number (`Table(?:\s+|\.)?3\.\d+`), an optional space before the colon, missing space before/after "County", and an accented-character class (`[A-Za-zÀ-ÖØ-öø-ÿ...]`) for names like Murang'a. Verified via new unit tests in `test_sequential_county.py` (`test_caption_based_county_pattern_gluing_variants`) plus a full parallel re-run of all 41 currently-floored/crashing PDFs (zero regressions) — see `test_department_regression.py`'s Phase 4g fix cycle 2 comment for the complete before/after count breakdown. Does not touch #9 (2014_15-era captions with no dotted section-number prefix at all) or #14 (U+2011 non-breaking-hyphen separator quirk) — both need their own, separately-scoped pattern additions.

**#3 — Fixed 2026-09-26 (Phase 4g fix cycle 3).** `find_department_tables()` gained a new Step 1.5, `_recover_orphaned_continuation_fragments()`: Step 1's row-count floor was lowered from `<3` to `<2` (matching `is_department_table_header()`'s own minimum) so a genuine 2-row header-only fragment (main label + Rec/Dev subheader, zero data rows on that page) can itself be collected, and the new step then scans the immediately-following page for the paired data-only fragment — which never matches `is_department_table_header()` on its own (no Rec/Dev row, whether headerless outright or with only the column-label row repeated) — accepting it as a match only if it's in the right column-count range, independently fails the header check (so a genuinely distinct next county's table is never annexed), and yields at least one real department name via the existing `_extract_department_names()` helper. Verified via 7 new unit tests (`test_page_split_continuation.py`, real quoted fixtures from all 4 originally-cataloged instances) plus a full parallel re-run of all 40 currently-floored PDFs (zero regressions/crashes). The fix turned out far more broadly applicable than the 4 manually-cataloged instances — 26 of the 40 floored PDFs improved, not just the 4 — confirming Phase 4e's manual survey (scope-only, not exhaustive) had only sampled this bug class rather than finding every occurrence; see `test_department_regression.py`'s Phase 4g fix cycle 3 comment for the complete before/after count breakdown and the spot-checks (isolated fresh-process pre/post comparison, duplicate-row check) done before trusting the sweep's unexpectedly wide result.

**#5 — Fixed 2026-09-26 (Phase 4g fix cycle 4).** `find_data_start_row()`'s first-cell substring check (`any(keyword in first_cell for keyword in ['department','rec','dev'])`, extract_departments.py:374) replaced with a call to the existing `is_likely_header_row()` whole-row heuristic, which weighs numeric-data cells against header-keyword cells across the *entire* row instead of substring-matching only the first cell — so a data row whose department name merely contains "dev"/"department" but carries several numeric metric cells is correctly told apart from a genuine header/subheader row (all label text, no numeric cells). Verified via 7 new unit tests (`test_find_data_start_row.py`, real quoted fixtures from all 6 originally-cataloged instances). This exposed a second, previously-latent defect in `is_likely_header_row()` itself — percent-suffixed ratio cells (e.g. `"64%"`, an era-specific formatting quirk of 2014_15/02) were miscounted as header text rather than numeric data, since the bare `'%'` sign matches the function's own `'rate (%)'` header keyword — caught by the initial full-corpus regression sweep (2014_15/02 regressed 276→275, its "Ounty Assembly" row silently misclassified as a header), fixed by recognizing an `"N%"`-shaped cell as numeric before falling through to the keyword branch. Re-ran the full 46-PDF sweep clean afterward (49 passed, 0 failed). Floors bumped for the 5 improved PDFs — kisii (2018_19/03, 647→651), tharaka nithi (2022_23/02, 690→692), homa bay (2022_23/03, 703→705; 2022_23/04, 683→686), bungoma/kisumu (2024_25/02, 726→730) — all with county counts unchanged; 2014_15/02 stays at its existing 276 floor, since the mid-cycle 275 was this fix's own transient regression, not a legitimate new count. Bug Tracker's individual Open bullets for the 4 dedicated #5 instances marked `[x]` Fixed above (the 5th, bungoma/kisumu 2024_25/02, was only ever catalog-level, with no individual Bug Tracker bullet). See `test_department_regression.py`'s Phase 4g fix cycle 4 comment for the complete before/after breakdown. Next up per the suggested fix order: #6 (`len(row) < 11` hard-coded metric-pair-count floor).

**#4 — Partially fixed 2026-09-27 (Phase 4g fix cycle 8): Kilifi fully recovered, Taita Taveta 12/13 departments recovered, Uasin Gishu's TOTAL-row glitch deliberately deferred.** Two independent fixes were needed together, discovered in that order: (1) `repair_glued_numeric_cells()`, a new whitespace-token-redistribution helper called from `process_department_table()`'s per-row loop — when a cell's text splits into 2+ whitespace-separated tokens and the count of "extra" value-shaped tokens exactly matches the length of the contiguous run of `None` cells immediately following it, the extra tokens are redistributed forward into those cells; deliberately conservative, so a glue/drop shape with no unambiguous matching `None`-run (a second, more severe glitch on the same taita taveta page) is left untouched rather than guessed at. (2) `find_data_start_row()`'s numeric-detection scan, previously hardcoded to `row[1:6]` (extract_departments.py, the same substring-adjacent bug class as #5's original bug but in the numeric-range check instead), widened to `row[1:]` — taita taveta's gluing is severe enough that *every* real data row's budget/exchequer/expenditure-rec columns (idx 1-5) are `None` or space-glued for the whole table, so the old narrow scan found no numeric evidence anywhere except the Total row itself, returning `data_start_row=15` and dropping taita taveta as a full county with zero records regardless of fix (1) — `repair_glued_numeric_cells()` never got a chance to run on any row, since `find_data_start_row()` skipped past all of them first. Kilifi (2015_16/04, page 126) only needed fix (1) — its data-start detection was never affected. Verified via 12 new/updated unit tests (`test_repair_glued_numeric_cells.py`, real quoted fixtures from both counties' actual `page.extract_tables()` output, including the full 16-row taita taveta raw table) plus a full 46-PDF integration regression sweep (49 passed, 0 failed — zero regressions corpus-wide from widening `find_data_start_row()`'s scan range, confirmed via an isolated pre/post diff of `2023_24/03`'s complete data-quality-issue list showing the *only* change is 5 new taita taveta total-row sum mismatches, the expected fingerprint of a 12/13 partial recovery). Taita taveta's 13th department, "Public Service and Administration," remains unrecoverable: its own row's idx1-5 are gone with no recoverable trace (just like the recoverable departments), but unlike them its idx7-10 values are vertically glued via newline onto the *previous* row's ("County Assembly") own cells (e.g. `'67.70\n70.43'` stacks County Assembly's real absorption_rate_rec on top of Public Service and Administration's) — genuinely ambiguous which stacked value belongs to which department, so `repair_glued_numeric_cells()` correctly leaves it untouched per this project's "never guess" principle; the department's name cell itself is `None` (survives nowhere in the raw table except as a footnote in County Assembly's glued values), so it produces no record at all rather than a corrupted one. Uasin Gishu's TOTAL row (2022_23/03, page 563) remains a known, deliberately unfixed instance — its digits are interleaved character-by-character within single tokens (e.g. `'6,913631..1664'`), not whitespace-glued whole tokens, so `repair_glued_numeric_cells()`'s whitespace-split approach naturally can't and shouldn't touch it; needs its own, separately-scoped character-level fix, not attempted this cycle. Floor bumped for the 1 PDF that legitimately improved: 2023_24/03 (46→47 counties, 712→727 records); 2015_16/04 (Kilifi's PDF) stays at its existing 47/608 floor, since fix (1) alone was already implicitly covered by an earlier cycle's count (re-verified unaffected by this cycle's own additional find_data_start_row change). See `test_department_regression.py`'s Phase 4g fix cycle 8 comment for the complete before/after breakdown.

### Suggested fix order

1. ~~**#8 (column-count range too narrow)** — a one-line range fix recovers 6 confirmed instances immediately at near-zero risk; do this first.~~ Superseded — fixed together with #1, see above.
2. ~~**#1 (spurious-extra-column family)** — highest instance count (12) across the most PDFs (8); switching `process_department_table()` to subheader-relative column mapping instead of fixed indices fixes every sub-variant (leading/trailing/mid-pair, 12/13/14-col) in one pass.~~ Fixed, see above.
3. ~~**#2 (caption-regex gluing variants)** — second-highest instance count (~24 counties, 8 PDFs); one more-tolerant regex in `_detect_county_from_caption()` (optional separator, optional spacing around "County", Unicode-letter charset) closes most of these at once.~~ Fixed, see above.
4. ~~**#3 (page-split family)** — lower instance count but the most silent failure mode found (total/large county loss, zero validation warning); fixable by recognizing a headerless data fragment when the immediately-preceding page ended in an unresolved header-only fragment.~~ Fixed, see above.
5. ~~**#5 (`find_data_start_row()` substring bug)** — 6 instances; replace the substring check with a real header-role signature (e.g. exact Rec/Dev cell values), which also shrinks #7's silent-erasure cases for free.~~ Fixed, see above.
6. ~~**#6 (`len(row) < 11` floor)** — 5 instances; derive the expected row length from the table's own subheader column count instead of a hard-coded 11.~~ Fixed, see above.
7. ~~**#7 (merge-architecture gap)** — extend `_merge_consecutive_continuations()` to loop until no further continuation is found rather than a single lookahead; fixes 5 counties and removes a chunk of #13's false-positive validation noise as a side effect.~~ Fixed, see above.
8. ~~**#11 + #12 (Rec/Dev and header-pattern fragility)** — lower individual instance counts but the same two functions (`has_recurrent_development_structure()`, `is_department_table_header()`); worth bundling since both are threshold/tolerance tweaks to the same detection stage.~~ Fixed except Uasin Gishu's zero-signal instance of #11 (deliberately deferred), see above.
9. ~~**#4 (pdfplumber cell-merging glues/drops numeric columns)** — originally listed as "none yet — needs per-page grid-line correction or an `extract_text()`-based fallback re-parse"; a conservative token-redistribution repair plus a companion `find_data_start_row()` widening covers 2 of the 3 catalogued instances.~~ Partially fixed (Kilifi fully, taita taveta 12/13 departments); Uasin Gishu's character-interleaved TOTAL row deliberately deferred, see above.
10. ~~**#14 (U+2011 non-breaking-hyphen caption separator)** — single PDF (2019_20/03) but total failure (0/47 counties); widening the caption regex's number-segment separator to accept U+2011 alongside the ASCII period fully recovers it in one pass.~~ Fixed, see above.
11. ~~**#10 (third county-heading style, `"<N>.<N> <County> County"`)** — era-wide, 2017_18/03 total failure (0/47); a third `detect_county_heading()` fallback pattern, tried only after both existing patterns find nothing, recovers it in one pass.~~ Fixed, see above. Surfaced new catalog bug #22 (same-page heading/continuation misattribution) in the process.
12. ~~**#22 (same-page heading/continuation misattribution)** — single confirmed instance (2017_18/03, Baringo→bomet) but a genuine silent data-quality defect; needs `find_department_tables()`'s per-page loop to compare each table's own position against the heading's position on the page rather than reassigning `current_county` for the whole page.~~ Fixed, see above. Surfaced a second, latent caption-position bug in `_detect_county_from_caption()` in the process (2014_15/02, /04 regressions) — fixed in the same cycle, see above.

## Phase 4g — Fix rollout & regression strategy (planned, not started)

Fixing 21 bug classes that each touch shared detection/parsing functions
(`is_department_table_header()`, `process_department_table()`,
`_detect_county_from_caption()`, etc.) across a 46-PDF corpus is exactly the
scenario `test_department_regression.py` was built to guard against: a fix
aimed at one PDF silently regressing a different, already-passing PDF
elsewhere. That file currently only floors 6 of the 46 PDFs. Plan:

**Setup pass (once, before any Phase 4g fix lands):**
- Run extraction on all 46 PDFs (not just the 6 already floored) to capture
  real, freshly-verified county/record counts — never transcribed from
  TODO.md prose, per this file's own no-claim-without-backing-evidence rule
  (see the 2014_15 scope-claim mistake at the top of the Bug Tracker).
  Extend `REGRESSION_BASELINES` in `test_department_regression.py` with the
  35 newly-floored PDFs.
- While that run's validation output is in hand, fold in the Phase 4e-
  confirmed genuine source-document arithmetic errors (kericho, meru,
  samburu, lamu, and others named in the Open bullets and the "not in the
  table" note above Phase 4f's catalog) into `KNOWN_SOURCE_ISSUES.csv`, so
  the "new (unexplained)" validation-issue count per PDF stays a meaningful
  signal once fixes start landing — it should only shrink or stay flat for
  a PDF a given fix wasn't targeting, never grow unexpectedly.

**Setup pass — complete (2026-09-25):** ran extraction across all 46 corpus
PDFs in parallel (`multiprocessing.Pool(processes=5)`, not per-PDF Claude
forks — this is deterministic CPU-bound work, not reasoning work, so a
plain process pool is the right tool; the existing 6-PDF sequential
integration run took 8:17, confirming parallelism was worth it). Results:
- 40 of the 46 PDFs floored and added to `REGRESSION_BASELINES` in
  `test_department_regression.py`, at whatever county/record count today's
  still-buggy code actually produces (floors on current reality, not
  claims of correctness — see that file's own rule). Three of those 40
  (2014_15/03, 2017_18/03, 2019_20/03) are floored at a visibly-wrong
  `counties=1`, which is the already-cataloged caption-detection bug (#2)
  collapsing every county into one — fixing it should raise those floors
  in Phase 4g, not before.
- 5 PDFs deliberately excluded from floors: 2013_14 (all 4 quarters) and
  2014_15/01 have zero department tables in the source PDF itself
  (confirmed data-availability gap, see the Scope boundary check note
  above), and 2017_18/02 has no county-level PDF at all this quarter
  (national-only release). Nothing to floor for any of these.
- 1 PDF newly broken, not yet cataloged: 2020_21/01 crashes outright
  (`pdfminer.psexceptions.PSSyntaxError: Invalid dictionary construct...`)
  inside `extract_text_with_font_sizes()` before any table is even found —
  a malformed content stream in that specific source PDF, not one of the
  21 Phase 4f bug classes. Needs its own fix (likely catching the pdfminer
  exception per-page and skipping the unparseable page) before it can be
  given a floor. Added as a new, unprioritized item — treat as P1 pending
  triage, since it currently blocks this PDF's extraction entirely rather
  than just corrupting output.
- `KNOWN_SOURCE_ISSUES.csv` extension intentionally deferred, not skipped:
  the sweep's per-PDF "new (unexplained)" issue counts (0-137 per PDF,
  ~1,900 total across the 40 floored PDFs) are overwhelmingly downstream
  noise from the 21 *un-fixed* Phase 4f bugs, not genuine source-document
  errors — bulk-importing them would defeat the CSV's purpose (masking real
  regressions during Phase 4g). Every existing CSV row is backed by an
  actual rendered-page-image check against a specific PDF page, not just an
  inspection of pdfplumber's raw extracted table; re-reading the Bug
  Tracker's Open bullets for entries meeting that same bar found two
  plausible candidates — samburu 2023_24/01's Total row (page 461, a
  byte-identical duplicate of County Executive's own row across 4 additive
  fields) and garissa 2021_22/02's `expenditure_rec` total-row gap (page
  101, County Assembly's own cell genuinely blank in the source) — but on
  closer check, both are backed in TODO.md only by direct raw-table
  inspection, not an actual rendered page image, so neither yet clears the
  CSV's own bar and nothing was added this pass. The rest of Phase 4e's
  survey (meru, narok, lamu, taita taveta's Exchequer-duplicated-as-
  Expenditure pattern, kiambu's stray-digit `exchequer_dev`, nairobi city's
  and wajir's era-wide ratio-formula differences) is in the same boat —
  real findings, but without an actual page-render check to back them.
  Adding any of these needs a dedicated page-image verification pass (open
  the cited page as an image, confirm the numbers against the printed
  document, not just the extracted table), not automation — left as
  explicit future work, not silently dropped.

**Per-fix cycle (repeated for each bug class, in the order above):**
1. Write a small synthetic-fixture unit test reproducing the specific bug
   (red) — same pattern as `test_clean_numeric.py`, `test_dehyphenate.py`,
   `test_detect_unit_scale.py`, `test_sequential_county.py` from Phases
   1/4a-4d; fast, no real PDF needed.
2. Fix the code (green).
3. Re-run the full 46-PDF regression floor sweep
   (`pytest department/ -m integration`). Any floor breach on a PDF outside
   the fix's intended scope is a real regression — stop and investigate,
   don't just adjust the floor.
4. Bump the floor(s) upward only for PDFs whose count deliberately improved
   because of this fix, after re-verifying the new count the same way the
   setup pass did.

**Fix cycle 1 — complete (2026-09-25): catalog bugs #1 + #8 (subheader-
relative Rec/Dev column mapping).** Merged into one cycle instead of doing
#8 alone first, per the reasoning in Phase 4f's "Suggested fix order" note
above. All 4 steps done: unit tests in `test_rec_dev_column_mapping.py`
(12/12 passing), fix landed in `extract_departments.py`
(`_build_rec_dev_column_map()`, widened `DEPARTMENT_TABLE_COL_RANGE`), full
46-PDF integration sweep re-run with zero regressions across all 40 floored
PDFs, and floors bumped for the 4 PDFs re-verified to legitimately improve
(2015_16/03, 2017_18/04, 2021_22/03, 2022_23/03 — see
`test_department_regression.py`'s cycle-1 comment for the before/after
counts). Bug Tracker's individual Open bullets for every #1/#8 instance
marked `[x]` Fixed above. Next up per the suggested fix order: #2
(caption-regex gluing variants).

**Fix cycle 2 — complete (2026-09-25): catalog bug #2 (caption-regex
gluing variants).** All 4 steps done: unit tests added in
`test_sequential_county.py`
(`test_caption_based_county_pattern_gluing_variants`), fix landed in
`extract_departments.py` (`_detect_county_from_caption()`'s regex widened
to tolerate a dot-glued or fully-glued "Table"/section-number separator,
an optional space before the colon, missing space before/after "County",
and an accented-character class for names like Murang'a), a full parallel
re-run of all 41 currently-floored/crashing PDFs
(`multiprocessing.Pool(processes=5)`, scratch-only script) with zero
regressions — every floored PDF landed at or above its existing floor, and
2020_21/01 still crashes with the same pre-existing pdfminer exception,
unrelated to this fix — and floors bumped for the 8 PDFs this fix directly
targets: 2015_16/03 (42→46 counties, 585 records), 2015_16/04 (45→47
counties, 604 records), 2016_17/02 (44→46 counties, 597 records),
2016_17/04 (30→46 counties, 371 records — the largest single-PDF gain this
phase, 16 dot/fully-glued captions in one PDF), 2017_18/04 (46→47 counties,
631 records — Kitui's own fully-glued caption, on top of cycle 1's
column-range fix for the same table), 2018_19/01 (44→46 counties, 641
records), 2018_19/04 (46→47 counties, 646 records), 2019_20/02 (43→47
counties, 658 records). Bug Tracker's individual Open bullets for every #2
instance marked `[x]` Fixed above.

This same full re-run also caught four more floor bumps that are **not**
caused by this fix — they're cycle 1's own subheader-relative
column-mapping fix (bug #1), belatedly confirmed here because cycle 1's
own regression sweep never produced a complete, trustworthy result set to
bump every eligible floor from. Recorded transparently rather than left
stale, per this project's own "floors on current reality" rule: 2023_24/02
(46→47 counties, 684→703 records — nairobi's 14-column table, already
marked Fixed under cycle 1's bug #1, now confirmed recovered as a
genuinely new county), 2014_15/02 (2 counties unchanged, 267→276 records),
2014_15/03 (1 county unchanged, 13→27 records), 2023_24/01 (45 counties
unchanged, 673→674 records). The 2014_15/02 and 2014_15/03 rows stay at
their visibly-wrong 2/1-county floor — that's the still-uncataloged-era
caption bug (#9), out of scope for this fix. See
`test_department_regression.py`'s cycle-2 comment for the full breakdown.

**Fix cycle 3 — complete (2026-09-26): catalog bug #3 (page-split
family).** All 4 steps done: 7 unit tests added in
`test_page_split_continuation.py`, built from real quoted fixtures for
all 4 originally-cataloged instances (Busia 2016_17/04 headerless split,
bungoma 2020_21/04 headerless split with an unrelated same-page table as a
false-positive guard, kakamega 2021_22/01 and Tana River 2022_23/04's
repeated-header-but-no-Rec/Dev-row variant, plus Tana River's full
total-loss case recovered end-to-end through `process_department_table()`).
Fix landed in `extract_departments.py`: `find_department_tables()`'s Step 1
row-count floor lowered from `<3` to `<2`, and a new Step 1.5,
`_recover_orphaned_continuation_fragments()`, scans the next page for an
orphaned data-only fragment whenever a recognized table lacks a Total row —
required no changes to the existing merge logic
(`_merge_consecutive_continuations()`, `is_continuation_table()`,
`process_department_table()`), since the only gap was that the orphaned
fragment never entered `raw_department_tables` in the first place.

Verified via a full parallel re-run of all 40 currently-floored PDFs
(`multiprocessing.Pool(processes=5)`, `run_corpus_sweep.py`, scratch-only)
— zero regressions/crashes, and 2020_21/01 still crashes with the same
pre-existing, unrelated pdfminer exception. The result was far wider than
expected: 26 of the 40 floored PDFs improved, not just the 4 originally
targeted, meaning Phase 4e's manual survey (explicitly scope-only, not
exhaustive) had only sampled this bug class rather than found its full
footprint. Given the surprising breadth, re-verified before trusting it
rather than bumping 26 floors on faith: re-ran the largest-delta PDF
(2024_25/03, 674→696 records) as two fully independent fresh-process
extractions (the first in-process comparison attempt was invalid — this
project's `department/` dir is already globally on `sys.path`, so a naive
module-swap-and-reimport silently reused stale cached code instead of
testing the fix), confirmed the +22 records split cleanly across mandera
(+11) and turkana (+11) with plausible, non-duplicated department names in
both, and confirmed the "bungoma budget_rec/budget_dev/exchequer_rec/
exchequer_dev sum mismatch" warning the same run logs is pre-existing,
uncatalogued source-data noise unrelated to this fix — bungoma's 17 records
and every figure are byte-identical pre- and post-fix.

Floors bumped for the 4 originally-cataloged instances — 2016_17/04 (Busia,
46→47 counties, 371→619 records, the largest single-PDF gain of any cycle
so far), 2020_21/04 (bungoma, 671→678), 2021_22/01 (kakamega, 683→688),
2022_23/04 (Tana River, 46→47 counties, 658→683) — plus 22 more PDFs the
same fix incidentally recovers: 2020_21/03, 2022_23/01, 2024_25/01,
2019_20/01, 2015_16/03, 2015_16/04, 2016_17/02, 2016_17/03, 2017_18/01,
2017_18/04, 2019_20/02, 2019_20/03, 2021_22/03 (46→47 counties), 2021_22/04,
2022_23/02, 2022_23/03, 2023_24/01, 2023_24/02, 2023_24/03, 2023_24/04,
2024_25/02, 2024_25/03. Bug Tracker's individual Open bullets for all 4
originally-cataloged #3 instances marked `[x]` Fixed above. See
`test_department_regression.py`'s cycle-3 comment for the complete
before/after count breakdown. Next up per the suggested fix order: #5
(`find_data_start_row()` substring bug).

**Fix cycle 4 — complete (2026-09-26): catalog bug #5
(`find_data_start_row()` substring false-positive drop).** `find_data_start_row()`'s
first-cell substring check (`any(keyword in first_cell for keyword in
['department','rec','dev'])`, extract_departments.py:374) — which tripped
on any department name merely *containing* "dev"/"department" (e.g. "Trade
Development"), silently and permanently dropping it as if it were a header
row — replaced with a call to the existing `is_likely_header_row()`
whole-row heuristic, which weighs numeric-data cells against
header-keyword cells across the entire row rather than substring-matching
only the first cell. Verified via 7 new unit tests
(`test_find_data_start_row.py`), built from real quoted fixtures for all 6
originally-cataloged instances (kisii 2018_19/03, tharaka nithi 2022_23/02
total-erasure case, homa bay 2022_23/03 and 2022_23/04, bungoma/kisumu
2024_25/02).

The fix's own first full-corpus sweep caught a genuine regression rather
than a clean pass: 2014_15/02 dropped 276→275 records, the only failure
among 49 tests. Investigated rather than floor-adjusted, per this
project's rule that any floor breach outside a fix's intended scope is a
real regression, not a reason to lower the floor. Root-caused to a second,
previously-latent defect in `is_likely_header_row()` itself — only now
exposed because this is the first call site to invoke it against a row
shaped like 2014_15/02's data (percent-suffixed ratio cells, e.g. `"64%"`,
alongside `"-"` placeholder cells, an era-specific formatting quirk
compounding with that PDF's own already-cataloged bug #17 cell-clipping):
the bare `'%'` sign matched the function's `'rate (%)'` header keyword, so
a row's percent-formatted cells were miscounted as header text rather than
numeric data, tipping page 80's genuine "Ounty Assembly" data row into
being misclassified as a header and silently dropped. Fixed by recognizing
an `"N%"`-shaped cell as numeric before falling through to the
keyword/text branch. Re-verified 2014_15/02 restored to exactly 276
records via direct extraction (confirmed the recovered row:
`budget_rec=358.8, exchequer_rec=74.5, expenditure_rec=48.0`, no new
validation-quality warnings introduced), then re-ran the full 46-PDF sweep
clean (49 passed, 0 failed) before bumping any floors.

Floors bumped for the 5 improved PDFs, all with county counts unchanged:
kisii (2018_19/03, 647→651), tharaka nithi (2022_23/02, 690→692), homa bay
(2022_23/03, 703→705; 2022_23/04, 683→686), bungoma/kisumu (2024_25/02,
726→730). 2014_15/02 stays at its existing 276 floor — the mid-cycle 275
was this fix's own transient regression, not a legitimate new count to
float the baseline from. Bug Tracker's individual Open bullets for the 4
dedicated #5 instances marked `[x]` Fixed above (bungoma/kisumu 2024_25/02
was catalog-level only, with no individual Bug Tracker bullet). Two of the
4 marked instances (tharaka nithi 2022_23/02, homa bay 2022_23/04) were
compound bullets that also involve catalog bug #7 (the
`_merge_consecutive_continuations()` single-lookahead merge-architecture
gap) — only the `find_data_start_row()` half is fixed by this cycle; the
underlying merge gap remains open and unaffected. See
`test_department_regression.py`'s Phase 4g fix cycle 4 comment for the
complete before/after count breakdown. Next up per the suggested fix
order: #6 (`len(row) < 11` hard-coded metric-pair-count floor).

**Fix cycle 5 — complete (2026-09-26): catalog bug #6 (`len(row) < 11`
hard-coded metric-pair-count floor).** `process_department_table()`
assumed every department table has all 5 Rec/Dev metric pairs (11 columns
total) and silently dropped every data row of any genuinely-shorter table
via `if not row or len(row) < 11: continue` (extract_departments.py:1059)
— unlike bugs #1/#8, these tables aren't pdfplumber grid artifacts, the
source PDF itself never printed the missing pair (or, in two instances,
only the Dev half of one pair). Three confirmed shapes: a whole pair
missing at the end (Turkana, 9 cols — Absorption gone), a whole pair
missing in the middle (kakamega/nyandarua/west pokot, 9 cols —
Expenditure-to-Exchequer gone, Absorption kept), and just the Dev half of
one pair missing (Nairobi City/kisumu, 10 cols). Fixed by adding a new
`_build_partial_rec_dev_column_map()` method (called only when the
existing `_build_rec_dev_column_map()` declines to engage, preserving that
method's own test-locked "genuinely-shorter tables return `None`"
contract from `test_rec_dev_column_mapping.py` unchanged) that groups the
subheader's Rec/Dev cells into per-metric slots and assigns them to
`CANONICAL_REC_DEV_FIELDS`'s 5 pairs in fixed semantic order; when exactly
one whole pair is missing, it disambiguates *which* pair via the main
header row's own "expenditure to exchequer"/"absorption" phrase presence,
falling back to `None` (safe default, no guessing) for any other shape,
including two-pairs-missing. `process_department_table()`'s field-idx
chain extended to `_build_rec_dev_column_map() or
_build_partial_rec_dev_column_map() or {default}`, and all 10 direct
`row[field_idx['...']]` reads replaced with a `field_value()` closure
using `.get()` semantics, since a partial mapping may legitimately omit up
to 2 of the 10 canonical keys (a direct-index read would have raised an
uncaught `KeyError` — `clean_numeric(None)` already safely returns `None`
via its existing `if not val` guard, so the missing fields correctly come
through as `None`/NaN rather than crashing or guessing). Verified via 8
new unit tests (`test_partial_rec_dev_column_map.py`), built from
reconstructed fixtures for all 3 shapes plus 2 guard tests confirming the
mapper declines to engage on a clean 11-column table or a
two-pairs-missing table.

Full 46-PDF corpus sweep passed clean on the first run (49 passed, 0
failed, 65 min — no transient regression this cycle, unlike cycle 4).
Direct extraction re-verified all 6 target county/PDF combinations end to
end, confirming both that previously-dropped rows are now recovered *and*
that genuinely-absent fields come through as `None`/NaN with correct
values everywhere else (e.g. Turkana's own `absorption_rate_rec/dev`
correctly `None` while all 4 present pairs populate correctly; Nairobi
City's `expenditure_to_exchequer_dev` correctly `None` while its own `rec`
half populates). Floors bumped for the 5 improved PDFs: Turkana (2015_16/03,
46→47 counties, 587→601 records), Nairobi City (2016_17/03, 46→47, 607→624),
kakamega+kisumu (2023_24/01, 45→47, 695→723), nyandarua (2023_24/04, 46→47,
705→725), west pokot (2024_25/02, 46→47, 730→761). Bug Tracker's individual
Open bullets for the 4 dedicated #6 instances (Turkana, Nairobi City,
kakamega, kisumu) marked `[x]` Fixed above; nyandarua (2023_24/04) and
west pokot (2024_25/02) were catalog/narrative-level findings only, with
no individual Bug Tracker bullets to mark. See
`test_department_regression.py`'s `REGRESSION_BASELINES` for the updated
floors. Next up per the suggested fix order: #7 (merge-architecture gap in
`_merge_consecutive_continuations()`).

**Fix cycle 6 — complete (2026-09-26): catalog bug #7 (merge-architecture
gap in `_merge_consecutive_continuations()`).** The function only ever
looked one table ahead — a single `skip_next`-flag lookahead that merges at
most one pair of raw tables per iteration — so a genuine 3+-page department
table always left every page past the second stranded as its own
standalone (page, table, county) entry, regardless of how many prior
cycles had already fixed the *symptoms* that orphan produced (silent
erasure via #5, false-positive validation via #13). Fixed by replacing the
single-lookahead pass with a nested `while` loop that keeps folding the
next raw table into an accumulator for as long as `is_continuation_table()`
still says yes and the page numbers stay consecutive, tracking the
accumulator's own last-merged page separately from its original start page
— a strict generalization that behaves identically to the old code on an
ordinary 2-page continuation (confirmed by a dedicated guard test) and
correctly stops chaining once the accumulated table already carries a
Total row, so a coincidentally-adjacent, already-complete next table is
never folded in (confirmed by a second guard test). Verified via 7 new
unit tests (`test_merge_consecutive_continuations.py`), with 5 of them
built from real quoted fixtures — pulled live via `page.extract_tables()`,
not transcribed from TODO.md prose — covering all 5 originally-cataloged
instances: tharaka nithi (2022_23/02, pages 512-514), homa bay/turkana/uasin
gishu (2022_23/04, pages 139-141/667-669/700-702), and kilifi (2023_24/04,
pages 204-206). For turkana, uasin gishu, kilifi, and homa bay, each test
also asserts `validate_totals()` now returns `[]` against the merged
table's real grand-total row, directly confirming the false-positive
elimination described in the Bug Tracker bullets above.

Record counts for all 3 affected PDFs are **unchanged** by this fix —
2022_23/02 stays at 692, 2022_23/04 at 686, 2023_24/04 at 725 (all
re-verified via direct re-extraction against the real corpus PDFs) — so no
`REGRESSION_BASELINES` floor bumps were needed. This is expected, not a
verification miss: in every one of the 5 cataloged instances, the orphaned
fragment's own rows were already being extracted and counted correctly
(tharaka nithi's case only *looked* like a count-changing fix because its
orphan's data loss was actually catalog bug #5's `find_data_start_row()`
substring bug, already fixed independently in fix cycle 4 — see the
updated Bug Tracker bullet above). This cycle's fix is purely one of
correctness: eliminating spurious `validate_totals()` mismatches and
producing the right logical table structure, not recovering previously-lost
rows.

Kilifi's own PDF (2023_24/04) also contains a second, unrelated
merge-architecture-shaped finding at kajiado — that one remains **open**,
tracked separately: kajiado's two-page table never merges at all because
page 160 carries a spurious 12th column (the already-cataloged
spurious-extra-column bug family), which blocks `is_continuation_table()`'s
column-count check at the pairwise level before the loop introduced by
this fix ever gets a chance to run. Confirmed this cycle's fix has no
effect on kajiado; it needs its own, separate fix under bug #1's family.

Full 46-PDF corpus sweep passed clean (40 passed, 0 failed, 62 min).
Full fast suite (`pytest department -m "not integration"`) passed at 92/92
(up from 85/85 before this cycle's tests were added). Next up per the
suggested fix order: #11 + #12 (Rec/Dev and header-pattern fragility).

**Fix cycle 7 — complete (2026-09-26): catalog bugs #11 (Rec/Dev
subheader-detection fragility) + #12 (header exact-pattern-match
fragility), bundled per the suggested fix order's own item 8 since both are
threshold/tolerance tweaks to the same `is_department_table_header()` /
`has_recurrent_development_structure()` detection stage.** Two independent
fixes: (1) `has_recurrent_development_structure()` now also counts `'rev'`
toward the Rec count and `'dvt'` toward the Dev count, recovering tables
whose subheader row prints "Rev" in place of some "Rec" cells (Vihiga) or
"DVT." in place of "DEV" (West Pokot, Turkana); (2) `is_department_table_header()`'s
`exact_patterns` list was converted from rigid literal substrings to
regexes with confirmed real-world alternatives — accepting "Exchequer
Received" for "Exchequer Issues" and a bare "Expenditure to (%)" /
"Expenditure Exchequer (%)" for "Expenditure to Exchequer Issues (%)"
(kajiado, taita taveta), and "Expenditure to Budget Allocation" as an
absorption-rate alternative (West Pokot, Kiambu, era-wide 2014_15/03 gap).
A new `collapse_letter_spacing()` helper rejoins literal letter-spaced
header text (`"% o f E x p e n d i t u r e"` → "% of Expenditure") before
pattern matching, closing West Pokot's letter-spacing gap independently of
its DVT typo.

Verified via 9 new unit tests (`test_rec_dev_header_fragility.py`) across 6
real fixtures pulled live via `page.extract_tables()`, not transcribed from
TODO.md prose — Vihiga (2015_16/02, `pdf.pages[339]`), West Pokot (2014_15/03,
`pdf.pages[319]`), Turkana (2016_17/02, `pdf.pages[284]`), Kiambu as a
control fixture confirming an already-passing table isn't disturbed
(2014_15/03, `pdf.pages[114]`), and kajiado + taita taveta (2024_25/03,
`pdf.pages[180-181]` and `pdf.pages[582]`). Two page-number corrections were
caught and documented in the process: West Pokot and Kiambu were originally
cited in this file as pages 319/114; live inspection confirmed the real
tables sit one page later (320/115, i.e. `pdf.pages[319]`/`pdf.pages[114]`
0-indexed). Full fast suite passed at 101/101 (up from 92/92). Full 46-PDF
corpus sweep passed clean (49 passed, 0 failed, 70 min — the total
integration-test count includes several non-`REGRESSION_BASELINES` tests in
other files alongside the 40 floored PDFs).

Re-extraction of the 4 affected PDFs confirms legitimate improvement, and
`REGRESSION_BASELINES` was bumped accordingly (all re-verified via direct
re-extraction against the real corpus PDFs, not assumed):
- 2015_16/02: 46→**47** counties, 587→**600** records (Vihiga recovered)
- 2016_17/02: 46→**47** counties, 606→**621** records (Turkana recovered)
- 2024_25/03: 44→**46** counties, 696→**728** records (kajiado + taita
  taveta recovered)
- 2014_15/03: stays at **1** county (unrelated caption-detection bug #2
  still collapses this era's counties into one), but records rose 27→**39**
  (Kiambu-family rows now correctly passing header detection)

Deliberately **not** fixed: Uasin Gishu's (2021_22/03, page 440) instance of
bug #11, where the source page prints no Rec/Dev subheader row at all. A
blanket "no signal → assume True" fallback was considered and rejected — it
would be structurally indistinguishable from `TANA_RIVER_ORPHAN_FRAGMENT` in
`test_page_split_continuation.py`, which must keep returning `False` from
`is_department_table_header()` for `_recover_orphaned_continuation_fragments()`
(fix cycle 3) to keep working on real corpus PDFs like kakamega (2021_22/01)
and Tana River (2022_23/04). Fixing this properly needs a way to positively
distinguish "this table's own subheader row is genuinely absent" from "this
fragment belongs to a different, already-recognized table" — not yet
designed; tracked as still-open in the Bug Tracker above.

Suggested fix order item 8 marked fixed (with this deferred exception
noted). No further items remain from Phase 4f's original ranked list —
all cataloged bug classes have now been addressed except Uasin Gishu's
zero-signal instance above and kajiado's spurious-extra-column-blocked
merge (2023_24/04, tracked separately under bug #1's family).

**Fix cycle 9 — partially complete (2026-09-27): catalog bug #9 (missing
caption-detection path for 2014_15-era plain `"Table N: X County..."`
captions, no dotted section number).** With the original 9-item suggested
fix order exhausted after cycle 8, this cycle picks up the next P1 item
directly from the Phase 4f bug catalog table. `_detect_county_from_caption()`'s
section-number segment was hardcoded to `3\.\d+`, assuming every era numbers
its table captions with a dotted chapter.section scheme. The 2014_15 era
(all 3 quarters surveyed: /02, /03, /04) never uses that scheme — captions
are numbered with a single plain integer instead ("Table 4: Baringo County
FY 2014/15 Budget and Expenditure by Departments..."), confirmed via direct
page inspection across all 3 PDFs, so the old regex never matched a single
instance of this era's real captions. Fixed by widening the number segment
to `\d+(?:\.\d+)?`, accepting either a bare integer ("Table 4") or the
existing dotted form ("Table 3.9") — the surrounding budget/department
keyword pre-check and the immediately-following "County" literal already
narrow this enough that a plain integer doesn't risk matching unrelated
numbered references elsewhere in the document.

A second, compounding glitch specific to 2014_15/04 was discovered mid-cycle
while pulling a real fixture for the Kwale caption: this PDF renders the
word "Table" itself with a stray mid-word space on essentially every one of
its real per-page captions ("Tabl e 23: Kwale County..."), confirmed via a
full-PDF scan (absent from 2014_15/02's 44 captions and 2014_15/03's 75
captions — both 0 glitched). Distinct from the already-cataloged
letter-spacing bug #12 (`collapse_letter_spacing()`), which only handles
fully letter-spaced runs of 3+ single-character tokens, not a single 2-token
word split. Fixed in the same cycle since it's the same root location
(`_detect_county_from_caption()`, same era) by replacing the literal
"Table" with `Tabl\s?e`.

Verified via 5 new test cases in `test_caption_based_county_pattern_2014_15`
(`test_sequential_county.py`), pulled from real corpus text via
`extract_text_with_font_sizes()` — 2014_15/02's Baringo (page 40, "by"/
"Departments" line-wrap), 2014_15/02's Migori (page 176, no window needed),
2014_15/03's Nairobi (page 218, no colon after the table number), 2014_15/04's
Kwale (page 146, the "Tabl e" glitch), and a table-of-contents dot-leader
line confirming rejection still holds. Full fast suite passed at 114/114 (up
from 101/101). Full 46-PDF corpus sweep passed clean (163 passed via
`pytest department/`, 0 failed).

Re-extraction of all in-scope and incidentally-affected PDFs confirms
legitimate improvement, and `REGRESSION_BASELINES` was bumped accordingly
(all re-verified via direct re-extraction against the real corpus PDFs, not
assumed from the sweep's raw numbers). **None of the three 2014_15 PDFs are
fully recovered to 47/47 — this cycle closes the core bug #9 gap (the era
had zero caption-matching path at all) but each PDF still has its own
additional, only-partially-investigated remainder:**
- 2014_15/02: 2→**32** counties, 276→**355** records. 15 counties still
  missing. 5 already had a cataloged cause pre-dating this cycle (Bug
  Tracker below): Kiambu (its own caption is mislabeled "Figure 58" in the
  source, not "Table"), Elgeyo Marakwet (caption omits the word "County"),
  Murang'a (caption omits the word "Budget"), and Kisii/Mandera (both
  pages render fully character-reversed, a content-stream anomaly, not a
  caption-format issue). The other 10 — embu, kwale, makueni, migori,
  nyeri, samburu, taita taveta, tharaka nithi, uasin gishu, wajir — are
  **new, uninvestigated** as of this cycle; not yet root-caused.
- 2014_15/03: 1→**3** counties, 39→**39** records (unchanged — see below)
- 2014_15/04: 1→**44** counties, 622→**624** records. 3 counties still
  missing, and this cycle's own "Tabl e" fix only handles one specific
  mid-word-space position. Direct verification found the space actually
  lands in a *different* position on different counties' own captions —
  confirmed "**Ta** ble 5: Baringo County..." (space after 2 letters, page
  43) and "**Tab** le 37: Narok County..." (space after 3 letters, page
  222), neither caught by `Tabl\s?e`. Kilifi is a third, different gap: its
  department-table page (117) has no "Table N: ... County" caption text at
  all — the caption-style line above it (page 116) is a "Fig ure 59:
  Kilifi County..." figure caption for an unrelated chart, not this table's
  own. All three need their own follow-up, not attempted this cycle.
- 17 other already-floored PDFs also gained 1-2 records each from the same
  widened caption fallback catching a handful of previously-missed pages
  elsewhere in the corpus (spot-verified clean, e.g. 2022_23/01's +2 records
  is an orphaned-continuation-fragment recovery on Uasin Gishu, zero
  `unknown`-county contamination): 2015_16/01, 2016_17/01, 2016_17/04,
  2017_18/01, 2017_18/04, 2018_19/01, 2018_19/02, 2018_19/04, 2019_20/02,
  2019_20/04, 2021_22/03, 2022_23/01, 2023_24/02, 2024_25/01.

Bumped but still far below its 47-county potential, a separate open bug:
- **2014_15/03** was bumped 1→**3** counties (legitimate, per above) but stays
  much lower than its 2014_15 siblings because of its own, separate,
  still-open bug: only 3 of its ~47 department tables are found by the
  table-detection stage at all (`"Step 1: Found 3 raw department tables"` in
  the extraction log). Bug #9 only fixed the *attribution* of tables that
  were already being found (all 39 records, unchanged, now correctly split
  across kiambu/kwale/west pokot instead of collapsing onto one wrong
  county) — it doesn't create tables where none were detected. The
  table-detection gap itself is not yet cataloged and needs its own
  investigation.

Deliberately **not** bumped despite a higher raw sweep count, still open:
- **2017_18/03** stays at its pre-cycle floor (**1** county, 633 records)
  despite the sweep showing a higher raw count (3 counties, 635 records)
  after this fix. Direct re-extraction showed why that's not a real
  improvement: 416 of the 635 records land in an `"unknown"` county bucket —
  primary heading detection fails on most of this PDF's pages, and the
  widened caption fallback only incidentally caught `nandi`/`nyeri` on a
  handful of pages, leaving the bulk of the document unattributed. This is a
  distinct, still-open bug (primary-heading-detection failure, not a
  caption-format issue) that bug #9 doesn't address; bumping the floor to
  the higher-but-worse number would enshrine a data-quality regression as a
  baseline. 2019_20/03 (also part of bug #2's original 3-PDF collapse group)
  stayed completely unchanged at 1 county/687 records — still blocked on its
  own separate, already-known bug (#14), untouched by this cycle.

Bug Tracker: the three "Open" bullets that ARE bug #9 (the 2014_15/02
finding and its /03 and /04 recurrences) are marked `[x]` below, each
annotated with what this cycle closed vs. what's still open per-PDF (the
15/10, 3-table, and 3-county remainders above). The unrelated 2014_15 Q2
"department names missing their first letter" bullet and the
false-positive-heading-match bullet were left untouched — different bugs.

Next up per the bug catalog's remaining priority order: this cycle
surfaced more open work than it closed. Candidates for the next fix cycle,
roughly in order of blast radius: the 10 newly-found uninvestigated
2014_15/02 counties, 2014_15/03's table-detection gap (only 3/~47 tables
found), 2014_15/04's remaining 3 counties (split-position variance +
Kilifi's missing caption), 2017_18/03's primary-heading-detection failure
(416/635 records currently `unknown`), and 2019_20/03's already-cataloged
bug #14.

**Fix cycle 10 — complete (2026-09-28): catalog bug #14 (U+2011
non-breaking-hyphen caption separator, 2019_20/03).** Of cycle 9's
candidate list, this was the lowest-risk, most-fully-scoped item — already
cataloged in detail (see the 2019_20/03 Bug Tracker entry above) with real
caption examples in hand, so it was picked over the higher-blast-radius but
much-less-understood 2014_15/02 candidates (see below). `_detect_county_from_caption()`'s
number-segment separator was `\.` only; this PDF's real captions use U+2011
NON-BREAKING HYPHEN there instead ("Table 3‑4:  Baringo County, Budget
Performance by Department for the First Nine...", page 31), confirmed
report-wide (382 instances of U+2011 across this PDF's section/table/figure
captions generally, not just department-table captions), while body prose
referencing the same tables uses a plain ASCII hyphen ("Table 3-4 shows a
summary of the approved budget allocation..."). Fixed by widening the
separator character class from `\.` to `[.‑]`, accepting either;
deliberately not widened to a plain ASCII hyphen too, since no real
*caption* in the corpus uses one (only body-prose references, which lack
an immediately-following "County" literal and so don't risk being
misread even without extra exclusion logic). Confirmed this PDF has no
"Government of X" primary heading anywhere (zero matches, full-document
scan), so it depends entirely on the caption fallback — meaning bug #10's
"no usable primary heading" finding for this PDF, previously flagged as a
possible compounding blocker, turns out not to matter: the caption path
alone is sufficient once its separator regex is fixed. Re-verified via
direct re-extraction: **47/47 counties, 687 records, zero `unknown`** (up
from the pre-fix `Counties: 1` / all-`unknown` state) — full recovery in a
single, narrowly-targeted fix, no partial/compounding-bug outcome like
cycle 9's 2017_18/03 finding. `REGRESSION_BASELINES` bumped from
`("2019_20", "03", 1, 687)` to `("2019_20", "03", 47, 687)` — record count
unchanged (all 687 records were already being produced, just all
misattributed to `unknown`), only the county-count floor moves. New test
`test_caption_based_county_pattern_u2011_separator` added to
`test_sequential_county.py`, using this PDF's real page-31 Baringo caption
line (pulled via `extract_text_with_font_sizes()`, not invented) plus its
immediately-preceding ASCII-hyphen body-prose sentence in the same fixture,
to directly guard against ever widening the separator class to plain ASCII
hyphen by accident (that fixture's body-prose line must keep resolving to
`None`/no premature match on its own "Table 3-4" text). Full 46-PDF
regression sweep re-run to confirm no other PDF regressed from the widened
character class — see the sweep's own log for the pass/fail summary.

While investigating cycle 9's other listed candidates (the 10 newly-found
uninvestigated 2014_15/02 counties) before settling on bug #14 above, two
new, real, but NOT yet fixed bug patterns were found and are recorded here
so the next cycle doesn't have to re-derive them from scratch:

- **Merged single `"Rec Dev."` subheader cell (extension of catalog bug
  #4), blocking embu, kwale, makueni, migori, and wajir in 2014_15/02.**
  These 5 counties' tables render each Rec/Dev metric-pair's subheader as
  one physical merged cell (e.g. a single `'REC DEV'` cell) instead of two
  separate `Rec`/`Dev` cells, so the table has only 10 physical columns
  where the pipeline's fixed-index fallback expects 11. Both
  `_build_rec_dev_column_map()` and `_build_partial_rec_dev_column_map()`
  bail out (return `None`) on this shape, triggering
  `process_department_table()`'s strict fixed 11-column indexing, which
  then drops every row (`len(row) < required_col_count`) — confirmed via
  direct raw-table inspection on all 5 counties' pages. Not a clean 1:1
  column-merge either: manual ratio-math reconciliation on two real rows
  (wajir's "Health Services", embu's "Level Five Hospital") showed the
  underlying numeric data sometimes merges as two clean adjacent tokens in
  one cell, but sometimes leaks a trailing digit into the *following*
  cell — an auto-fix would need to reconstruct which case applies per-cell
  from the numbers themselves, which is exactly the kind of
  ambiguous/unverifiable repair this project's "never guess" principle
  says to leave alone rather than risk a silently wrong value. kwale
  additionally fails table *detection* outright (two new header-wording
  variants — `'BUDGET'` without "Allocation", `'% of Exp/Exch. issues'`
  abbreviated) — but since kwale shares the same merged-column blocker as
  the other 4, fixing only the header-wording gate would yield zero net
  record recovery on its own; the two bugs need to be fixed together for
  kwale specifically.
- **Widespread first-character-dropping defect, a much larger instance of
  catalog bug #17, blocking nyeri, samburu, taita taveta, tharaka nithi,
  and uasin gishu in 2014_15/02.** Bug #17 was cataloged from a single
  Bomet page (page 45) as a department-name-only defect ("Health and
  Sanitation" → "ealth and Sanitation"). These 5 counties show the same
  character-dropping mechanism, but it also corrupts the table's OWN
  HEADER ROW, not just data-row department names — which is why these 5
  tables are never even detected (`is_department_table_header()`'s exact
  header-phrase checks correctly, if unhelpfully, reject a header whose
  first letters are missing). This needs a fundamentally different fix
  approach than a data-row cleanup pass (word/character-position-based
  re-extraction, cross-checked against `page.extract_text()` rather than
  `page.extract_tables()`'s cell boundaries) that carries real risk of
  silently misreading other, unaffected cells if not done carefully —
  consistent with this project's established practice of deferring
  character-level pdfplumber defects like this rather than attempting a
  guess-based patch. Not attempted this cycle.

Next up per the bug catalog's remaining priority order: 2014_15/02's
merged-Rec/Dev-column bug (5 counties) and its wider bug-#17 instance (5
more counties) above are now the best-understood open items, but both
carry real auto-fix risk per their notes above and may warrant a
page-image visual check before attempting either. Lower-risk alternatives
remain: 2014_15/03's table-detection gap (only 3/~47 tables found),
2014_15/04's remaining 3 counties (split-position variance + Kilifi's
missing caption), and 2017_18/03's primary-heading-detection failure
(416/635 records currently `unknown`).

**Fix cycle 11 — complete (2026-09-28): catalog bug #10 (third
county-heading style, `"<N>.<N> <County> County"`, 2017_18/03).** Of
cycle 10's candidate list, this was picked over 2014_15/03's
table-detection gap and 2014_15/04's remainder: it was already fully
root-caused in the original Phase 4e finding (see the Bug Tracker entry
above), with real quoted examples in hand and a fix shape already sketched
there. Root cause: this PDF uses neither the primary `"Government of X"`
heading nor a caption-shaped table title anywhere in its per-county
section pages — the only per-page county signal is a bare 14pt numbered
section heading, confirmed via direct page inspection (not invented):
`"3.9 Isiolo County"` (page 85), `"3.10 Kajiado County"` (page 91), and
(the one instance in this PDF rendered with tab characters and an extra
trailing period instead of ordinary spacing) `"3.14.\tKilifi\tCounty"`
(page 115). Fixed by adding a third `detect_county_heading()` fallback
pattern, tried only after both existing patterns (primary heading, caption)
find nothing: `r"^[1-9]\.\d{1,2}\.?\s+([A-Za-z\s'''‘’-]+?)\s+County\b"`.
The chapter-number segment is deliberately restricted to a single digit
(`[1-9]`, not `\d+`) rather than left unrestricted — an unrestricted
version was tried first and immediately caught a body-prose false positive
via a full-document scan (`"44.4 per cent of the total annual County
Governments Budgets..."`, page 28, font 12.0); the single-digit restriction
rejects it structurally (the regex's own anchor fails to match past the
first digit) without needing to lean on `fuzzy_match_county()` as the only
safety net. Two harmless false positives per PDF remain even after that
restriction — section titles containing "County" mid-sentence, e.g. `"4.5
Establishment and Operationalization of County Budget and Economic
Forums..."` — confirmed via direct testing that `fuzzy_match_county()`
already rejects both (logged `WARNING - No match for county name:
Establishment and Operationalization of`), so no further narrowing was
needed. Re-verified via direct re-extraction: **47/47 counties, 635
records** (unchanged from the pre-fix raw sweep count — every record was
already being extracted, just misattributed to `None`/`unknown`).
`REGRESSION_BASELINES` bumped from `("2017_18", "03", 1, 633)` to
`("2017_18", "03", 47, 635)`. New test `test_bare_section_heading_pattern`
added to `test_sequential_county.py`, using the real Isiolo/Kajiado/Kilifi
quotes above plus both false-positive rejections. Full 46-PDF regression
sweep re-run to confirm no other PDF regressed from the new fallback
pattern.

While verifying this fix, a new, real, but NOT-yet-fixed bug was found and
is recorded here (catalog bug #22) so the next cycle doesn't have to
re-derive it: **a trailing continuation table gets misattributed to the
*next* county when that county's own heading lands on the same physical
page.** Baringo's department table (page 41) continues onto page 42 with
its final 3 departments ("Youth, Gender & Social Security Services",
"Water & Irrigation", "Environment & Natural Resources") and its own TOTAL
row — but the heading text `"3.2 Bomet County"` (font 14.0) also appears
further down that same page 42, *after* the continuation table in reading
order. `find_department_tables()`'s per-page loop (extract_departments.py:1323-1336)
scans each page's full text for a new heading and reassigns `current_county`
for the *whole page* as soon as any match is found, before extracting that
page's own tables — with no check for whether a table's content actually
precedes or follows the heading on the page. Confirmed via direct raw-table
inspection (`page.extract_tables()` on page 42): the 3-row continuation
fragment is misattributed to `bomet` instead of `baringo`, producing a
real, silent data-quality defect (not just a validation false-positive) —
confirmed by matching the fragment's own TOTAL row values (4,136.41 /
2,823.28 / 3,036.29 / 491.77 / 2,5912.59 / 329.99) exactly against the
`bomet: ... sum mismatch (... reported total: 4136.4/2823.3/3036.3/491.8/25912.6)`
warnings the post-fix extraction run produces. Confirmed isolated to this
one boundary in this one PDF (the only "new (unexplained)" county-level
mismatch cluster in the run's validation log), affecting exactly 3 of 635
records. Deliberately not fixed this cycle: the fix needs the per-page
loop to know each table's position relative to the heading's own position
on the page (e.g. via `page.find_tables()` bounding boxes compared against
the heading line's vertical position), a genuinely different, more
involved change than a regex addition to `detect_county_heading()` — same
reasoning that kept catalog bug #13 (a related attribution-architecture
issue) un-bundled from its siblings.

**Fix cycle 12 — complete (2026-09-29): catalog bug #22 (same-page
heading/continuation misattribution).** Rewrote `find_department_tables()`'s
per-page loop to be position-aware instead of whole-page-scoped: it now
captures each page's heading position (`extract_text_with_font_sizes(page,
include_position=True)` + `detect_county_heading(text_lines,
return_position=True)`, both extended with backward-compatible opt-in
flags so every existing 2-tuple/plain-string call site is unaffected) and
each table's own position (`page.find_tables()`'s `.bbox`), then compares
the two: a table whose bbox top precedes the new heading's own top on the
same page is attributed to `prior_county` (the county in force before that
heading), not `current_county` (the county the heading just switched to).
Re-verified against the original cataloged instance via direct
re-extraction of 2017_18/03: Baringo's page-42 continuation (3
departments: Youth Gender & Social Security Services, Water & Irrigation,
Environment & Natural Resources) now correctly lands in `baringo` (10 rows,
up from 7) instead of `bomet` (15 rows, down from 18); county/record
totals unchanged at 47/635 (same records, correct attribution).

The initial full-corpus regression sweep run after this fix surfaced 2
genuine regressions — 2014_15/02 (32→30 counties) and 2014_15/04
(44→35 counties) — both root-caused via direct old-vs-new per-page
log diffing (not assumed) to a second, latent bug this cycle's new
position check exposed rather than caused: `_detect_county_from_caption()`'s
2-line sliding-window caption match always returned the window's *first*
line's own position as "the caption's position," even when the real
caption text was entirely in the window's *second* line. On 4 confirmed
pages in 2014_15/02 (107, 176, 213, 278), a running page-number footer
(e.g. `'91'`) is emitted FIRST in `page.chars` content-stream order at a
page-bottom y-position (`top≈681.9`) despite the real caption sitting at
the page top (`top≈39.5`) — quoted directly from page 107: `('91', 10.0,
681.8861999999999)` followed by `('Table 16: Kilifi County FY 2014/15
Budget and Expenditure by Department  ', 12.0, 39.49559999999997)`. The
2-line window happily combines the two to find its match, but the wrong
(page-bottom) position then fed into the new bug-#22 table/heading
comparison, making the table look like it came *after* the heading when
it didn't, misattributing it to the previous county in sequence. Fixed by
also capturing the window's second line's own position and preferring
whichever of the two lines actually contains the literal substring
"county" (case-insensitive) as the true anchor — real captions are always
anchored on "County" text; the stray out-of-order footer fragments
observed never contain it. Re-verified via direct re-extraction: all 4
previously-divergent pages now resolve `heading_top` to `39.49559999999997`
(not `681.89`); 2014_15/02 restored to 32/355 and 2014_15/04 restored to
44/624, both exactly matching their pre-cycle floors — confirming this was
purely the caption-position bug and not a second, distinct regression
source, and confirming both PDFs share the identical root cause (not
assumed — 2014_15/04 was independently re-extracted and checked, not
inferred from 2014_15/02's fix alone). New unit test
`test_caption_position_anchor` added to `test_sequential_county.py`, using
the real quoted page-107 footer/caption fixture above plus an
ordinary-ordering case to confirm the fix doesn't change already-correct
behavior. Full unit suite re-run clean (117 passed). Full 40-PDF
integration regression sweep re-run to confirm zero regressions
corpus-wide from both changes together: **40 passed, 0 failed**
(1:28:22 runtime) — see `test_department_regression.py`'s Phase 4g fix
cycle 12 comment for the complete before/after breakdown.

Next up per the bug catalog's remaining priority order: 2014_15/03's
table-detection gap (only 3/~47 tables found) is now the best-understood
remaining open item, followed by 2014_15/04's other still-latent issues
(split-position variance + Kilifi's missing caption) not touched by this
cycle's fix.

---

## Roadmap

### Phase 1 — Harden the single-PDF baseline (current focus)
1. ✅ Fix `clean_numeric()` to handle spaces-in-numbers and double periods
   instead of dropping the row. Done 2026-09-16; deduplicated into one
   module-level function; regression-covered by `test_clean_numeric.py`.
2. ✅ Add total-row cross-validation (sum departments, compare to Total row).
   Done 2026-09-16; currently surfaces 12 mismatches on the 2020_21 Q3 PDF,
   including a large nandi discrepancy worth investigating (see Current
   Status above).
3. ✅ Re-ran absorption/exchequer ratio validation after #1, then went
   further per explicit direction: root-caused *every* remaining mismatch
   individually, not just re-counted them. Two more real bugs found this
   pass (nandi phantom-total-row, tolerance design flaw — see Resolved).
   The 64 mismatches left after those fixes were each independently
   verified against a rendered image of the actual PDF page (bypassing
   pdfplumber's extraction) to rule out a table-grid/extraction bug as the
   cause — every one is a genuine source-document error. Detail in
   `KNOWN_SOURCE_ISSUES.csv`.
4. ✅ Fix stale county reference in tests (`nairobi` → `nairobi_city`).
   Done 2026-09-16.
5. ✅ Fix cwd inconsistency across scripts/README. Done 2026-09-16 — all
   scripts and the README now assume cwd = `Govt Spending/`.
6. ✅ Fixed and verified 2026-09-17. `taita_taveta` county-heading
   detection (see Current Status above and Resolved below). This was the
   sole item cited when Phase 1 was explicitly kept open rather than
   closed — worth flagging that the cited blocker is now resolved, but not
   marking Phase 1 "done" unilaterally here since that call was made
   deliberately and should be revisited on purpose, not by drift.

### Phase 2 — Build a real regression suite ✅ closed 2026-09-17
- ✅ Convert debug/`__main__` scripts into pytest tests with real assertions
  — done across all 5 test files (see Current Status above)
- ✅ Decouple fixtures from the live PDF corpus (like OSR's
  "Decouple OSR test fixtures from the real PDF corpus") so tests run fast
  and deterministically — `conftest.py` + `pytest.ini`, `not integration`
  subset runs in ~5s
- ✅ Implement TDD Tests 2–6 below — done in
  `test_department_data_structure.py`, 12/12 passing (11 fast + 1
  integration, see TDD Test Plan below)
- ✅ Wire `KNOWN_SOURCE_ISSUES.csv` into the validation/diagnostic output so a
  future run distinguishes "known, already-explained source error" from
  "new, needs investigation." Confirmed `64 known / 0 new` on the 2020_21 Q3
  baseline (see Current Status above).

Final verification for this phase:
`pytest department/ -m "not integration"` → all fast tests green, zero
collection errors; `pytest department/ -m integration` → all integration
tests green against the real 2020_21 Q3 PDF.

### Phase 3 — Sample and diagnose format drift across years ✅ closed 2026-09-17
- Manually check one PDF per "era" (e.g. 2013_14, 2016_17, 2019_20, 2022_23,
  2024_25): does the `County Government of X` heading pattern hold? Same
  11-column rec/dev structure? Same font-size threshold? Same Total-row
  convention?
- Expect to hit the same class of problem OSR did — budget real fix cycles,
  not a pass/fail check
- **Run one PDF at a time, sequentially, with a check-in between each** — an
  earlier attempt at this (before this note existed) is believed to have
  crashed the machine, most likely from running extraction across many/all
  PDFs at once rather than one at a time. `extract_departments.py --year Y
  --quarter Q` runs exactly one PDF; never pass `--all` here.

**2013_14 Q1 (80 pages, smallest in corpus) — checked 2026-09-17:**
`extract_departments.py --year 2013_14 --quarter 01` ran cleanly (~17s) and
found **0 department tables** — not a bug, a genuine format difference.
Verified via `pdfplumber.find_tables()` across all 80 pages: this report has
no per-department breakdown at all. It contains only county-level summary
tables (one row per county — e.g. PE budget, O&M breakdown, absorption
rate by county) plus narrative prose paragraphs per county (e.g. "Garissa
County / The County approved a budget of Kshs. 4.85 billion..."). There is
no `County Government of X` heading followed by a department-level
rec/dev table anywhere in the document — the report shape this pipeline
targets (per the 2020_21 Q3 baseline) doesn't exist yet this early in the
corpus. This is a scope question, not an extraction bug: **it may not be
possible to get department-level granularity for 2013_14** (and possibly
several years after) from this report series at all, regardless of how the
extraction code is tuned. Needs the same check on later eras before
concluding where department-level tables start appearing — next candidate
is 2016_17.

**2016_17 Q1 — checked 2026-09-17:**
`extract_departments.py --year 2016_17 --quarter 01` ran cleanly and fast
(<1s of actual work). Good news: department-level tables do exist this
era, unlike 2013_14 — 19 tables detected, 246 records, 164 unique
departments. But the heading format is completely different from the
2020_21 Q3 baseline's `County Government of X` section heading:
`detect_county_heading()` matched 0 of them, so every detected table logged
"for None" and the run reported `Counties: 1` — a silent misattribution,
not a crash, so this would have looked like "it ran successfully" without
inspecting the log closely. Root cause found via direct page inspection:
this era's county name appears only inside a table caption, e.g. "Table
3.3: Baringo County, Budget Performance by Department for the First Quarter
of FY 2016/17" — county name first, then the word "County" (reverse order
from "County Government of Baringo"), and it's a numbered table caption
(`Table 3.X`), not a page section heading. A regex scan for this caption
pattern across the full 400-page PDF found 43 of 47 counties (pages 44-336,
sequential table numbers 3.3 through the high 3.4x range); Elgeyo-Marakwet,
Garissa, Kwale, and Mandera did not match — not yet investigated whether
they use a further-different phrasing or the regex was just too strict.
New quality mismatches also appeared here unrelated to county detection (3
expenditure-ratio mismatches, 4 total-row mismatches, all currently
unexplained — `new_issue_count: 7`, since `KNOWN_SOURCE_ISSUES.csv` only
has 2020_21 Q3 entries so far). Conclusion so far: county-heading detection
needs a second, era-specific pattern (table-caption based) to handle
pre-2020ish PDFs at all — this isn't a tolerance/tuning fix like the OSR
fallout passes, it's a second code path. Not yet fixed — Phase 3 is
diagnose-only; implementation is Phase 4 (or a new phase, since two
structurally different heading strategies may be needed depending on how
many more eras use each style). Next candidates to check: 2019_20 (does it
use the 2020_21 style or the 2016_17 style?), then 2022_23 and 2024_25.

**2019_20 Q1 — checked 2026-09-17:**
`extract_departments.py --year 2019_20 --quarter 01` ran cleanly and fast,
no crash. Result: 559 records, but `Counties: 2` — pages 52 through 268
(most of the document) were all attributed to `None`, then at page 278 it
locked onto `nyandarua` and every table for the rest of the document
(through page 376, i.e. many different real counties) was also labeled
`nyandarua`. This is a *third*, and messier, report structure than either
prior era checked:
- Some of the "department tables" being matched here are actually a
  different table type entirely — e.g. page 52's `"Table 3.12: Bungoma
  County, Budget Execution by Programmes and Sub-Programmes"` is a
  Programme/Sub-Programme breakdown (columns: Approved Budget, Actual
  Payments, Absorption Rate, Variance — 4 columns), not the 11-column
  Department Rec/Dev structure the pipeline targets. `find_department_tables()`
  is apparently matching on table shape loosely enough to pick these up too.
- The genuine department rec/dev tables (e.g. page 277, same
  Rec/Dev/Budget/Exchequer/Expenditure/Absorption-rate column shape as the
  2020_21 baseline) exist here, but aren't co-located with a clean
  county-identifying heading on the same page. The nearest county
  reference to page 277's table is scattered across earlier pages in
  narrative prose (page 275: "...Nyandarua County Treasury") and a
  same-topic-but-different-numbered chart caption ("Figure 3.102: Nyandarua
  County, Operations and Maintenance Expenditure...", page 276) — not a
  table caption or section heading adjacent to the actual data table. The
  `nyandarua` label that did get applied was luck — a fill-forward from
  that figure caption bleeding into the next real table — not a genuine
  per-page detection, and it then got wrongly inherited by every
  subsequent county's table too, since none of them matched either.
- Also produced 26 new (unexplained) validation issues (18 absorption-rate,
  4 expenditure-ratio, 4 total-row), on top of the county-attribution
  problem — not yet investigated, may or may not be genuine source errors
  like the 2020_21 baseline's 64.

Conclusion: 2019_20 needs (a) a stricter table-shape filter so
programme/sub-programme tables aren't picked up as department tables, and
(b) a fundamentally different county-attribution strategy than either
2016_17's caption-based or 2020_21's section-heading-based approach, since
this era doesn't reliably put the county name next to the data table at
all. Three structurally different report eras confirmed so far
(2013_14: no department tables; 2016_17: caption-based, mostly reliable;
2019_20: mixed table types, unreliable county co-location). Not yet fixed —
Phase 3 remains diagnose-only. Next candidates: 2022_23 and 2024_25, to see
if the corpus converges back toward the 2020_21 baseline style or drifts
further.

**2022_23 Q1 — checked 2026-09-17:**
`extract_departments.py --year 2022_23 --quarter 01` ran cleanly, no crash.
Good news: this era **converges back toward the 2020_21 baseline style** —
43/47 counties correctly attributed via the same `"County Government of X"`
section heading, 627 records, no `None`/bleed-forward attribution failures
like 2016_17/2019_20. Best result of any non-baseline era checked so far.

4 counties missing (Marsabit, Samburu, Tana River, Wajir) — root-caused,
not just noted. Both have real department tables in the PDF (confirmed via
direct page inspection) that get silently rejected by
`is_department_table_header()`'s exact-substring header matching, for two
different reasons depending on the county:
- **Marsabit** (page 275-276): header literally reads "Budget **Estimates**
  Allocation" instead of "Budget Allocation" — the inserted word breaks the
  `'budget allocation'` substring check.
- **Samburu** (page 398-399): header reads `'Exchequer\nIssues (Kshs.\n
  Million)'` — the line wraps with a newline *between* "Exchequer" and
  "Issues" (no space), instead of `'Exchequer Issues\n(Kshs. Million)'`
  (space between the words, newline after) used elsewhere in the same PDF.
  Breaks the `'exchequer issues'` and `'expenditure to exchequer'`
  substring checks the same way. This is the same underlying failure mode
  already fixed once for department *names* (`clean_department_name()`'s
  dehyphenation regex, see Resolved) — a newline landing where a space
  should be — but here it's hitting the **header-matching regex** in
  `is_department_table_header()` instead, a different function that would
  need its own equivalent fix (normalize whitespace/newlines before the
  substring checks). Tana River and Wajir not individually confirmed yet
  but are presumed the same class of issue (same page-gap signature).

Unlike the 2013_14 (no department data) and 2019_20 (mixed table types,
unreliable co-location) findings, **this one looks like a narrow, well-
isolated, cheap fix** — not a scope question or a second code path, just
making the header-text substring checks whitespace/newline-tolerant. Left
unfixed for now since Phase 3 is diagnose-only; worth prioritizing first in
Phase 4 given how contained it is. Also produced 55 new (unexplained)
validation issues (12 absorption-rate, 21 expenditure-ratio, 22 total-row)
— not yet investigated.

**2024_25 Q1 — checked 2026-09-17 (largest PDF in the corpus, 642 pages):**
`extract_departments.py --year 2024_25 --quarter 01` ran cleanly, no crash
(note: a second, redundant background run of the same command was
accidentally started while investigating and was stopped immediately via
`TaskStop` before it did real work — avoided running two heavy 642-page
parses concurrently, per the earlier crash concern). Result: 642 records,
**41/47 counties** attributed — same "converges toward the 2020_21 style"
pattern as 2022_23, and the best count yet.

6 counties missing this time (Baringo, Elgeyo-Marakwet, Kiambu, Laikipia,
Nairobi City, Tana River) — a different set than 2022_23's 4, confirming
this era's header-wrap quirk isn't tied to specific counties, it's
essentially random depending on how each county's own table happens to
wrap. Root-caused for Baringo (page 40) as representative: heading
correctly detected at page 34 ("baringo"), but the actual department table
at page 40 is rejected by `is_department_table_header()` — header reads
`'Exchequer\nIssues (Kshs. )'`, same newline-between-words bug as
Samburu's in 2022_23. Confirms this is a recurring, general problem in this
era's PDFs, not a one-off.

New observation: this era's column headers read `"(Kshs.)"` (plain
shillings) instead of `"(Kshs. Million)"` used in every other era checked
— the raw numbers here are ~1,000,000x larger. Not yet confirmed how far
back this units change goes or whether `extract_departments.py` handles it
correctly (values would silently be off by a factor of a million if the
extraction assumes Kshs. Million everywhere) — needs checking before
Phase 4 rollout reaches this era.

Also noticed one spurious county-heading match at page 4 ("meru") before
the real content starts (page 34's genuine "baringo" heading overwrites it
harmlessly here) — worth being aware of as a false-positive risk in
`detect_county_heading()`, though it didn't cause a wrong attribution in
this run since a correct heading followed immediately after.

### Phase 3 summary (closed 2026-09-17)

Five eras sampled (2013_14, 2016_17, 2019_20, 2022_23, 2024_25) against the
2020_21 Q3 baseline. Findings, from most to least severe:

1. **2013_14 (and possibly nearby years): no department-level data exists
   at all.** Scope question for the user/stakeholders, not a code fix —
   see that era's entry above.
2. **2019_20: mixed table types + unreliable county co-location.** Needs a
   stricter table-shape filter and a fundamentally different
   county-attribution strategy. The hardest remaining problem.
3. **2016_17: different heading style (table-caption-based, county name
   first).** Needs a second, era-specific detection pattern — a genuine
   second code path, not a tuning fix. ~43/47 counties reachable once
   built.
4. **2022_23 and 2024_25: same report shape as the 2020_21 baseline**, but
   both lose several counties (4 and 6 respectively, different counties
   each time) to the same narrow bug: `is_department_table_header()`'s
   exact-substring matching breaks when the source PDF's own text wrapping
   puts a newline where a space should be between two required words
   (e.g. "Exchequer" / "Issues"). This is the cheapest fix of everything
   found in Phase 3 — normalize whitespace before the substring checks —
   and would likely recover most or all of the missing counties in both
   eras immediately.
5. **2024_25 also changes units** ("Kshs." vs "Kshs. Million") — unconfirmed
   how far this extends, needs checking separately.

Not sampled: 2017_18, 2018_19, 2020_21 Q1/Q2/Q4, 2021_22, 2023_24, or any
quarter other than Q1/Q3 — Phase 4's per-PDF rollout is where those get
exercised for real, not further one-off sampling.

**Scope boundary check (2014_15, 2015_16) — checked 2026-09-17, before
starting Phase 4:** user asked to confirm exactly where department-level
data starts, rather than assuming it from 2013_14 alone.
- `2013_14` — **all 4 quarters checked, 0 department tables in every one.**
  Genuinely out of scope, not a Q1-only artifact.
- `2014_15` Q1: **0 department tables**, same shape as 2013_14 (county-level
  summary tables + narrative prose only).
- **Correction (same day):** the first pass of this check only ran
  2014_15 Q1 and concluded the whole *year* was out of scope from that one
  quarter — the user caught this from memory ("2014_15 did have some
  department tables") and asked for a recheck. That conclusion was wrong.
  Checking all 4 quarters of 2014_15 individually:
  - Q1: 0 tables (as above)
  - Q2: **152 records**, `Counties: 2` (broken attribution). Also a new,
    not-yet-investigated corruption pattern: department names are missing
    their first letter (e.g. "Ducation, Sports and Ocational Training"
    instead of "Education, Sports and Vocational Training" — note the V
    is dropped too, so it's not simply "first character of the string",
    more likely a font/extraction artifact specific to this PDF).
  - Q3: only **13 records total**, `Counties: 1` — far below the ~600-700
    record scale seen elsewhere; report likely has a different, much
    smaller table shape this quarter, not diagnosed further yet.
  - Q4: **622 records**, `Counties: 1`, closer to full corpus scale.
  So **2014_15 is in scope for Q2-Q4**, out of scope only for Q1 — the
  per-quarter, not per-year, granularity matters here. `2013_14` remains
  fully out of scope (confirmed across all 4 quarters, not just Q1).

**Process lesson, on top of the one already in this file:** don't
generalize a whole year's scope from one quarter, even when Phase 3's own
per-era sampling method (one Q1 per era) was deliberate and worked fine
for *diagnosing report-shape drift*. Report shape drifts by era, but
whether department tables exist at all can apparently change
quarter-to-quarter within a single year — a different question that needs
per-quarter, not per-era, checking. Applies to Phase 4e's full rollout:
track per-PDF, not per-year.

- `2015_16` Q1 (not re-verified across other quarters yet — flagged for
  Phase 4e): department tables **do** exist (380 records, 232 unique
  department labels across all counties combined) — first year with any
  quarter confirmed to have them via Q1. County attribution is completely
  broken, same failure class as 2016_17/2019_20: every table logged "for
  county: Unknown" / "for None", final result `Counties: 1`. Also 8 new
  (unexplained) total-row mismatches. Not the same heading style as
  2016_17's `"Table 3.3: Baringo County, ..."` caption pattern (not
  confirmed by direct inspection yet, only inferred from 0 heading matches)
  — may be a sixth distinct report shape, or a variant of one already
  found. Not diagnosed further here; Phase 4c/4d territory.

**Conclusion: 2013_14 is confirmed fully out of scope (all 4 quarters).
2014_15 Q1 is out of scope; Q2-Q4 are in scope** (department tables exist,
with their own quality issues to fix). 2015_16 onward is in scope, starting
from a broken-attribution state consistent with the rest of the
pre-2020ish corpus. The 46-PDF corpus count in Scope above is a *file*
count (PDFs that exist on disk) and doesn't change — but of those 46, 5 are
now confirmed to have **no department-level data extractable at all**
(2013_14 all 4 quarters + 2014_15 Q1), leaving 41 realistically in scope
for this pipeline. Worth a per-PDF scope pass in Phase 4e rather than
assuming every remaining PDF has extractable data just because it's not
2013_14/2014_15-Q1.

### Phase 4 — Roll out across the full 46-PDF corpus (opened 2026-09-17)
- Run extraction per-PDF (not blind `--all`) so failures are attributable to
  a specific year/quarter
- Track per-year: table count vs. 47 expected, county coverage, record
  counts (mirror OSR's per-year/value-consistency tests)
- Fix fallout year-by-year rather than trying to handle all years upfront

**4a. Whitespace-tolerant header matching — done and verified 2026-09-17.**
`is_department_table_header()` built `header_text` via `' '.join(cell for
cell in row)` but never normalized whitespace *inside* a cell, so a PDF
line-wrap like `"Exchequer\nIssues"` (single cell, embedded newline) failed
the `'exchequer issues'` substring check even though the phrase was
genuinely present — exactly the Phase 3 root cause for 2022_23/2024_25's
missing counties. Fix: `re.sub(r'\s+', ' ', cell).strip()` on each cell
before joining. `has_recurrent_development_structure()` checks single
words (`'rec'`/`'dev'`) so wasn't affected and needed no change.
Verified: `pytest department/ -m "not integration"` still 34/34 green;
re-ran both previously-sampled eras:
- 2022_23 Q1: 43/47 → **44/47** counties (627 → 638 records). Recovered:
  samburu (confirmed root cause in Phase 3 was exactly this newline-wrap).
- 2024_25 Q1: 41/47 → **45/47** counties (642 → 702 records). Recovered 4
  counties.

**Bug initially suspected while verifying 4a — heading-to-table page-gap
misattribution — investigated 2026-09-17 and disproven for these cases.**
The 3 counties still missing from 2022_23 (marsabit, tana_river, wajir) and
2 from 2024_25 (kiambu, laikipia) were initially hypothesized to be a
`current_county`-tracking bug: `find_department_tables()`
(extract_departments.py:747) tracks `current_county` as "last heading seen
anywhere on any prior page," with no distance limit, so if a *subsequent*
county's heading appears in the gap between one county's heading and its
own (much later) table, the table could in principle get silently
attributed to the wrong county instead of the right one.

**Direct page-content verification (not just re-running the extractor)
shows this is not what's happening for any of these 5 counties**, in
either PDF:
- **2022_23 tana_river/tharaka_nithi**: the table at pages 435-436 (the one
  hypothesized to be Tana River's, stolen by Tharaka Nithi) is genuinely
  Tharaka Nithi's own table — its own figure caption on page 435 literally
  reads "Tharaka Nithi County, Operations and Maintenance Expenditure," and
  the narrative section numbering (3.42.3) confirms it. Tana River's own
  section (pages 428-434, heading "3.41 County Government of Tana River")
  contains only revenue/exchequer/public-funds tables — no 11-column
  department table candidate at all, not even one that fails the header
  check. Same finding for **wajir/west_pokot**: page 505's table caption
  literally reads "Table 3-222: West Pokot County, Budget Allocation and
  Absorption Rate by Department" — genuinely West Pokot's, not stolen from
  Wajir, whose own section (pages 496-504) has no department-table
  candidate either.
- Scanned all 44 correctly-attributed tables in the 2022_23 PDF against
  page-local county name mentions (captions/narrative) as an independent
  ground truth: zero real mismatches (2 initial hits were false positives
  from a prior-page text-bleed artifact in the check script itself, not
  the extractor).
- **2024_25 kiambu/laikipia**: even more conclusively rules out
  misattribution — there is **no intervening county heading at all**
  between kiambu's heading (page 191) and the next county's (kilifi, page
  202), or between laikipia's (page 281) and lamu's (page 295). A table
  can't get "stolen" by a heading that never appears in the gap. Instead, a
  genuine 11-column department table candidate exists in both gaps (Kiambu
  page 197, Laikipia page 287) and was being rejected by
  `is_department_table_header()` for an unrelated reason — see the
  dehyphenation fix below ("4a-2").

**Conclusion: tana_river and wajir (both PDFs sampled) genuinely have no
department-level table in the source document this quarter** — a
data-availability gap in the same class as 2013_14/2014_15 Q1's scope
question, not an extraction bug. Nothing to fix in code for these two;
worth a future per-PDF scope note if the pattern holds across other
quarters. The `current_county`-has-no-page-distance-limit code path is
still a latent structural risk worth hardening eventually (a future PDF
layout could trigger it for real), but it is **not** the cause of any bug
observed so far and is downgraded from "next priority" accordingly.

**4a-2. Header dehyphenation fix (2026-09-17) — this is what actually
explains kiambu/laikipia (and, as a side effect, most of marsabit's
issue).** Real cause: `is_department_table_header()`'s whitespace
normalization (4a) collapses newlines to spaces but does nothing about a
header that wraps *mid-word* with a hyphen, e.g. Kiambu's own header (page
197) reads `"Expen-\nditure to\nExchequer\nIssues (%)"` and
`"Absorp-\ntion rate\n(%)"` — after 4a's whitespace collapse these become
`"expen- diture to exchequer issues"` and `"absorp- tion rate"`, still two
unmatched fragments, breaking the `'expenditure to exchequer'` and
`'absorption'` substring checks. This is the identical artifact already
fixed once for department *names* in `clean_department_name()` (see
Resolved) — a hyphen immediately followed by whitespace is always a
line-wrap artifact, never a genuine compound (which never has a space after
the hyphen) — just hitting a second function. Fix: extracted the
dehyphenation regex into a shared module-level `dehyphenate()` function (no
longer duplicated inline in `clean_department_name()`) and applied it in
`is_department_table_header()`'s header-text normalization too. Verified:
`pytest department/ -m "not integration"` 36/36 green (2 new regression
tests added, real header rows pulled from Samburu (whitespace-wrap, 4a) and
Kiambu (hyphen-wrap, 4a-2)); full re-run recovers 1 more county in 2022_23
Q1 (44→45/47 — marsabit, via its other columns crossing the 5/6-pattern
threshold even without fixing its own separate inserted-word issue) and 2
more in 2024_25 Q1 (45→47/47 — **full coverage**, kiambu and laikipia both
recovered). Only tana_river and wajir remain missing in 2022_23 (confirmed
above to be a genuine no-table-in-source scope gap, not a code bug).

**4a-3. Cross-PDF regression tripwire (2026-09-17) — answers "how do we know
bug-hunting across eras doesn't quietly regress a PDF we already fixed."**
Before this, only the 2020_21 Q3 baseline had a pinned integration assertion
(`test_integration_47_counties`); the improved 2022_23/2024_25 counts from
4a/4a-2 existed only as prose above, not as anything pytest checked. A future
fix aimed at, say, 4c's caption-heading problem could have silently dropped
2024_25 back below 47/47 and nothing would have caught it short of manually
rerunning that specific PDF. Added `test_department_regression.py`: a
`@pytest.mark.integration` test parametrized over
`REGRESSION_BASELINES = [(year, quarter, min_counties, min_records), ...]`,
currently covering the three PDFs already brought to a known-good state this
phase (2020_21/03, 2022_23/01, 2024_25/01). These are floors, not exact pins
— landing above is fine, landing below fails the suite. Verified passing
2026-09-17: `pytest department/test_department_regression.py -m integration -v`
→ all 3 green (`2020_21-03-47-677`, `2022_23-01-45-651`, `2024_25-01-47-728`,
352s). Rule going forward: whenever a fix improves a PDF already in this
list, bump its floor upward (only after re-verifying the new count, never
just to make a test pass); whenever a fix touches a *new* PDF for the first
time, add it as a new row once its current count is confirmed. Also added
`test_dehyphenate.py` (9 cases, fast) as direct unit coverage for the new
`dehyphenate()` helper itself, addressing the same "are new functions
tested" gap at the function level rather than only the corpus level.

**4b. Units normalization (2024_25 "Kshs." vs "Kshs. Million") — done and
verified 2026-09-18.** Added module-level `detect_unit_scale()`: scans a
table's header rows for "million" vs. a bare "kshs" (order matters —
"kshs. million" contains "kshs." as a substring) and returns 1.0 or 1e-6.
Wired into two places, both of which needed it independently:
- `process_department_table()` — scales `budget_rec/dev`,
  `exchequer_rec/dev`, `expenditure_rec/dev` (the 6 monetary columns) by
  the detected factor. `expenditure_to_exchequer_*` and
  `absorption_rate_*` are percentages, not amounts, so they're
  deliberately left unscaled.
- `validate_totals()` (new `unit_scale` param, default `1.0`) —
  `find_total_row()` reads the Total row fresh from the raw table, in the
  table's original unit, so it needs the identical scaling
  `process_department_table()` already applied to `dept_records` or every
  plain-Kshs. era would spuriously fail the sum-mismatch check by 1e6.
  Missing this on the first pass caused widespread false-positive
  mismatches across 2024_25 Q1 (e.g. baringo, bungoma, every county) —
  caught by re-running the real PDF after the first fix, not by the fast
  suite (which uses synthetic tables and wouldn't have caught a
  real-table-shape interaction). Fixed by computing `unit_scale` once in
  `extract_all_departments()` and passing it through.

Verified against the real 2024_25 Q1 PDF (Baringo, County Assembly,
page 41): raw header reads "Budget Allocation\n(Kshs.)" / "Exchequer\nIssues
(Kshs. )" / "Expenditure\n(Kshs.)" — confirmed plain Kshs., not Million, by
direct pdfplumber inspection. Raw `budget_rec=880.13` correctly scales to
`0.00088013`; `expenditure_to_exchequer_rec=100.0` and
`absorption_rate_rec=10.0` correctly pass through unscaled. Record/county
counts unaffected (728/47, same as pre-fix) — scaling only changes
magnitude, not which rows get extracted, which the
`test_department_regression.py` floor confirms
(`2024_25-01-47-728` still passes, 241s). New unit tests in
`test_detect_unit_scale.py` (3 cases: Million header → 1.0, plain-Kshs
header → 1e-6, no-unit-string header → 1.0 + warning), fast suite now
48/48.

One remaining total-row mismatch surfaced post-fix — **bungoma** (5 of 6
monetary fields, ~3.6% relative diff, e.g. departments sum to 0.0102375
vs. reported total 0.0106211, both in Kshs. Million after scaling).
Confirmed this is *not* a unit-scaling artifact: the relative-diff check
is scale-invariant (both sides get the same 1e-6 factor), so this
mismatch would show up identically whether or not 4b's fix existed. It's
the same class of genuine small source-data/extraction discrepancy as the
2020_21 baseline's 64 `KNOWN_SOURCE_ISSUES.csv` entries — not
root-caused yet, folded into the existing "40 new (unexplained) issues in
2024_25" backlog item below rather than Phase 4b's scope.

**4c. Second heading-detection path for 2016_17-era caption style — done
and verified 2026-09-19.** Added `_detect_county_from_caption()`, tried by
`detect_county_heading()` only as a fallback when the primary "County
Government of X" pattern finds nothing on the page (so it can't interfere
with eras where that pattern already works). Matches `"Table 3.X: <County>
County ... Budget Performance by Department"`, tolerating source-document
inconsistencies confirmed by direct inspection of the 2016_17 Q1 PDF:
missing colon after the table number (`"Table 3.54 Kwale County, ..."`),
no space after the colon (`"Table 3.102:Nyandarua County, ..."`), and
`"County of Budget Performance..."` instead of `"County, Budget
Performance..."` (Elgeyo Marakwet, Garissa, Mandera — these are exactly
the 4 counties Phase 3's exploratory regex scan couldn't place, now
resolved). Also required loosening the caption-content check from an
exact `"budget performance by department"` substring down to just
`"budget"` + `"performance"` both present (still safely excludes this
report's other Table 3.X captions, e.g. revenue/conditional-grants tables,
which contain neither word) — two more real counties, Meru and Taita
Taveta, have their own one-off garbled captions
(`"Budget and Budget Performance Analysis by "` /
`"Budget Performance by  2016/17"`, both confirmed genuine in the source
PDF) where the word "Department" itself never appears on the caption line
at all. Table-of-contents entries (same caption text, pages 12-14) are
excluded by skipping any line containing a `\.{3,}` dot-leader, which
every TOC entry has and no real-page caption does.

Verified against the real 2016_17 Q1 PDF: county attribution went from
`Counties: 1` (broken, see Phase 3) to **47/47**, 611 records. All 3
previously-verified regression baselines (2020_21/03, 2022_23/01,
2024_25/01) re-ran clean afterward — no regression from adding the
fallback path. 2016_17/01 added as a new floor to
`test_department_regression.py` (`min_counties=47, min_records=611`) and
passes on its own (44s). 8 new unit cases added to
`test_sequential_county.py::test_caption_based_county_pattern`, using the
exact real caption strings above (not invented) plus a TOC-entry negative
case and an unrelated-Table-3.X negative case; fast suite now 49/49.
Produced 75 new (unexplained) validation issues (25 absorption-rate, 34
expenditure-ratio, 16 total-row, incl. kitui and laikipia sum mismatches)
— not yet investigated, folded into the existing per-era backlog item
below rather than this phase's scope.

Not yet checked: whether this same caption pattern (with the same
quirks) holds across 2016_17's other 3 quarters, or other pre-2020 years
using this report style — Phase 4e's full rollout is where that gets
exercised, not further one-off sampling here.

**4d. 2019_20/2015_16-era attribution — done and verified 2026-09-19.**
Re-investigated from scratch against the *current* codebase (which already
includes 4a/4b/4c) rather than trusting Phase 3's original pre-4c
diagnosis, which turned out to be stale for both eras.

**2019_20 Q1 needed no code change at all.** A full page-by-page scan (not
just re-running the extractor and trusting the summary line) showed **44/47
counties correctly attributed, 619 records, 399 departments, zero
misattribution, and zero false-positive matches on Programme/Sub-Programme
tables** — the existing column-count filter in `is_department_table_header()`
(9–13 columns) already excludes those 4-6-column tables; Phase 3's "gets
misclassified as department tables" claim did not reproduce. The 3 missing
counties — kisumu, mandera, taita_taveta — were each individually confirmed
via direct page inspection to have no 11-column department table anywhere in
this quarter's source PDF: the same class of genuine data-availability gap
already established for tana_river/wajir in 4a, not an extraction bug. Added
as a new regression floor: `2019_20-01-44-619` (a ceiling, not just today's
floor — see reasoning in `test_department_regression.py`).

**2015_16 Q1 had a real bug, root-caused to two distinct sub-causes, both
in `_detect_county_from_caption()`.** Before any fix, the current codebase
(4c's caption fallback included) already reached 38/47 counties — much
better than Phase 3's original "Counties: 1" — but 9 were missing (embu,
kajiado, kericho, kilifi, machakos, mombasa, nandi, samburu, trans nzoia),
and unlike 2019_20 this included a genuine misattribution: Embu's real
table (page 77, its own caption literally reads "Table 3.6: Embu County,
...") was silently mislabeled as "elgeyo marakwet" (stale `current_county`
carried over from the prior county) because Embu's own heading was never
detected. Direct inspection of `extract_text_with_font_sizes()` output for
all 9 pages found every case fell into one of two causes, never anything
unexplained:

1. **Caption line-wrap.** The caption itself splits across two extracted
   lines, separating "budget" from "performance"/"department" — e.g. Embu's
   `"Table 3.6:  Embu County, ... FY 2015/16 Budget"` / `"  Performance  by
   Department"` (confirmed for embu, machakos, samburu, kericho). The old
   single-line-only check could never see both halves at once.
2. **Typo or wording variant of "performance."** `"Perfomance"` (kilifi,
   trans nzoia), `"Peformance"` (mombasa) — both missing an 'r' — and
   nandi's caption, which never says "performance" at all
   (`"Annual Budget and Expenditure by Department"`). kajiado combines a
   `"perfomance"` typo *and* a line-wrap, needing both fixes together.

No Programme/Sub-Programme-shaped false positives turned up in this era's
scan either (every matched table was 11 columns) — like 2019_20, the
"table-shape filter" half of this phase's originally-scoped work needed no
change; only the attribution strategy did.

Fix, in `_detect_county_from_caption()`: (1) build a 2-line sliding window
(current line joined with the next) instead of checking each line in
isolation, for both the `Table\s+3\.\d+...County\b` regex and the content
precondition; (2) relax the content check from requiring literal `"budget"`
AND `"performance"` to `"budget"` AND (`"performance"` OR `"department"`).
Verified the OR-relaxation doesn't reopen a false positive on 4c's own
Meru/Taita Taveta cases (2016_17), whose captions have "performance" but
never "department" on the caption line, per 4c's existing note — those
still gate correctly on "performance" alone.

Verified against the real 2015_16 Q1 PDF: county attribution went from
38/47 to **47/47**, 605 records, 343 departments; Embu's table is no longer
mislabeled as elgeyo marakwet. All 4 pre-existing regression baselines
(2020_21/03, 2022_23/01, 2024_25/01, 2016_17/01) re-ran clean afterward —
no regression from widening the caption fallback. 2015_16/01 added as a new
floor (`2015_16-01-47-605`). 9 new unit cases added to
`test_sequential_county.py::test_caption_based_county_pattern_2015_16`,
using the exact real caption strings above (not invented); fast suite now
50/50.

Produced 32 new (unexplained) validation issues (6 absorption-rate, 10
expenditure-ratio, 16 total-row) — not yet investigated, folded into the
existing per-era backlog item below rather than this phase's scope.

**4d addendum — first pass at the 2015_16/2019_20 "new (unexplained)
issues" backlog (2026-09-19).** `validate_department_data()`'s log line
only prints the first 5 issues (`extract_departments.py:1299`), so the 32
(2015_16) and 26 (2019_20) counts reported above were never actually
inspected in full until now. Pulled the complete lists directly (not from
the truncated log) and cross-checked the more extreme ones against each
table's raw `page.extract_tables()` output. Two concrete findings, one
confirmed pattern still open:

- **Laikipia 2019_20 Q1 — likely a single garbled source cell, not yet
  fully confirmed.** `expenditure_rec` for "County Health & Sanitation
  Services" (page 170) reads literally `'14,658,73'` in the raw table —
  one fewer digit than a normal thousands-grouped Kshs figure. Given
  budget=82.05M, exchequer=28.09M, and the *reported* absorption rate of
  17.9%, the expected expenditure is ~14.66M, and `14,658,73` parses as
  the right leading digits for `14,658,730` (i.e. Kshs 14,658,730 ≈
  14.66M) — so the most likely explanation is a dropped trailing digit in
  the source PDF's own printed table, not an extraction bug. This is
  inference from the surrounding numbers, not confirmed against the
  rendered page image the way `KNOWN_SOURCE_ISSUES.csv` entries normally
  are — flagged here rather than added to that CSV. This single cell
  explains both of Laikipia's wild-looking symptoms: the county-level
  `expenditure_rec` sum mismatch (departments summing to 1,466,550.3
  against a reported total of 692.0) and the nonsensical 1,786,560.6%
  calculated absorption rate for that one department.
  - **Idea for later, not scoped/implemented now:** a general
    "best-guess correction" registry (distinct from
    `KNOWN_SOURCE_ISSUES.csv`, which only *labels* a mismatch as known —
    this would *substitute* an inferred corrected value, e.g. via a
    digit-count/magnitude sanity check against the row's own
    budget/exchequer figures) could catch this class of error
    automatically instead of one-off manual notes. Worth scoping as its
    own phase once there's a second or third example to generalize from —
    one instance isn't enough to design the rule around yet.
- **Nairobi City / Homa Bay 2019_20 Q1 — probable row-shifted
  `absorption_rate_rec` column, needs page-image confirmation before
  trusting it.** In Nairobi City's raw table (page 238), the *reported*
  absorption rate on almost every row exactly equals the *correctly
  calculated* absorption rate of the row above it (e.g. County Public
  Service Board's own calculated absorption is 11.2%, budget/exchequer
  figures confirm it, but the raw table prints "11.2" next to the next
  row, Office of Governor, instead — and this cascades through most of
  the table). Homa Bay's 3 flagged rows show the identical signature.
  Consistent with a pdfplumber row-alignment artifact triggered by
  multi-line department-name cells shifting a column's apparent row
  boundary, but this is only checked against `extract_tables()` output so
  far — per this project's usual root-causing standard, it needs a
  `page.to_image()` rendering of the actual page before treating it as
  confirmed (could still be a genuine source-document misprint instead).
- **Tana River 2015_16 Q1 — messier, not explained.** 10 of the 32
  issues are Tana River `rec`-column absorption/ratio mismatches (page
  265). Several rows reconcile fine against their own budget/exchequer
  numbers (Executive, Finance, Cohesion, Agriculture, Trade), but several
  others (Health, Education, Gender, Environment, County Public Service
  Board, County Assembly) don't — and unlike Nairobi City, the mismatches
  don't cleanly resolve to a simple one-row shift when checked by hand.
  Needs page-image inspection, not yet attempted.

Not folding these into `KNOWN_SOURCE_ISSUES.csv` yet — that file is
reserved for issues confirmed via rendered-page-image inspection (see
Phase 1), and only the Laikipia case has strong circumstantial evidence;
the other two are still open questions. Revisit with page rendering before
Phase 4e's full 46-PDF rollout, since a real row-alignment bug (if that's
what Nairobi City/Homa Bay turns out to be) could be silently corrupting
other PDFs too, not just these two.

**4e. Full-corpus rollout — opened 2026-09-19, scope-only by design.** 35 of
the 46 PDFs have never been run against the current (4a-4d-included)
codebase: 2014_15/02-04 (sampled in Phase 3 against an older codebase, with
two bugs already flagged there — see Bug Tracker), plus every PDF not yet
touched by Phase 3 or Phase 4 (2015_16 Q2-Q4, 2016_17 Q2-Q4, 2017_18,
2018_19, 2019_20 Q2-Q4, 2020_21 Q1/Q2/Q4, 2021_22, 2022_23 Q2-Q4, 2023_24,
2024_25 Q2-Q3). 6 PDFs are already pinned in
`test_department_regression.py` (2020_21/03, 2022_23/01, 2024_25/01,
2016_17/01, 2019_20/01, 2015_16/01); 5 are confirmed out of scope entirely
(2013_14 all 4 quarters, 2014_15/01).

**Explicit decision on method, made with the user before starting:**
survey first, fix in grouped batches after — not a full root-cause-and-fix
cycle per PDF like 4a-4d did on the 6 already-sampled ones. Reasoning: a fix
designed against one PDF's specific quirk risks not generalizing (exactly
what happened across 4a/4a-2/4b/4c/4d needing separate passes for
Marsabit's inserted word, Samburu's newline-wrap, Kiambu's hyphen-wrap,
etc.) - better to see how many of the 35 remaining PDFs hit each bug class
before designing the fix for it. Bugs found this way go into the Bug
Tracker's Open list as pipeline defects, not into `KNOWN_SOURCE_ISSUES.csv`
- that file's schema (county/department/field/mismatch_type) is reserved
for confirmed source-document *value* errors (see Phase 1), not extraction
code bugs or source *rendering* anomalies like Kisii/Mandera's reversed
text below.

**2014_15/02 (first PDF surveyed) - `Counties: 2`, badly broken, three new
bug classes found, all root-caused, none fixed yet:**

1. False-positive `Government of X` heading match on ordinary narrative
   prose (this era's body text is also 12pt, same as the heading-detection
   font threshold) - one sentence containing "county government of
   Kakamega" on page 93 becomes `current_county` for the rest of the
   document. Full detail in Bug Tracker above.
2. No caption-detection path for this era's un-dotted `"Table 14: X County
   FY 2014/15 Budget and Expenditure by Department"` captions (existing
   fallback hardcodes a `Table 3.X` prefix that doesn't exist in this era)
   - covers 43/47 by regex once un-hardcoded, plus 4 individual wording
   variants (Kiambu mislabeled "Figure", Elgeyo Marakwet missing "County",
   Murang'a missing "Budget"). Full detail in Bug Tracker above.
3. `page.extract_tables()` clips the first character off every
   department-name cell on at least one page (confirmed via direct
   comparison against `page.extract_text()`, which reads the same cell
   correctly) - this is what the pre-existing "2014_15 Q2: department names
   missing their first letter" Bug Tracker item actually is, now
   root-caused rather than just observed. Full detail in Bug Tracker above.

Plus one structurally different finding that blocks two counties entirely
regardless of any of the above fixes: **Kisii and Mandera's department
tables render with every text string character-reversed** (`"DEPARTMENT"`
extracts as `"TNEMTRAPED"`, numeric values are digit-reversed too, and the
header row appears last instead of first) - confirmed via `page.chars`
directly on both counties' pages, not a pdfplumber quirk specific to one
extraction call. Genuine source-content-stream anomaly, not a
`KNOWN_SOURCE_ISSUES.csv`-style value mismatch. Full detail in Bug Tracker
above.

**2014_15/03 (second PDF surveyed) - `Counties: 1`, 13 records (1 table of
47 possible), root-caused. Confirms one 2014_15/02 bug class recurs, finds
four new ones:**

Old Bug Tracker guess ("likely a different/smaller table shape this
quarter") was wrong — same root symptom as 2014_15/02 (detection pipeline
broken), not a genuinely smaller report. 332 pages; a direct
`page.extract_tables()` scan for 9-13-column candidates found 4 real
department-table pages (114 Kiambu, 150 Kwale, 162 Lamu, 319 West Pokot;
page 211's 13-column table is a different, unrelated
"Supplementary Budget Amendment" table, correctly not a department table)
against only 1 that the pipeline actually detected (114). Confirmed via
direct-text regex scan that this quarter has **zero** `Government of X`
occurrences anywhere, real or false-positive — unlike 2014_15/02's one
false-positive match, this quarter's `current_county` just never has any
signal to lock onto at all, hence `Counties: 1` / "Unknown" throughout.

1. **Confirms the 2014_15/02 missing-caption-detection-path bug recurs
   here** — identical un-dotted `"Table N: X County FY 2014/15 Budget and
   Expenditure by Department"` caption style (e.g. "Table 16: Kiambu
   County...", "Table 50: West Pokot County..."), and since this quarter has
   no `Government of X` text at all, fixing the caption path is the *only*
   way to get county attribution here. First confirmed cross-PDF repeat of
   a bug class under Phase 4e's survey-first methodology. Full detail in
   Bug Tracker above.
2. **New: `is_department_table_header()`'s column-count range silently
   excludes exactly-13-column tables** (`range(9, 13)` = `{9,...,12}`, not
   `{9,...,13}` despite the comment implying inclusion) — rejects 2 of this
   PDF's 4 genuine department tables (Kwale p150, Lamu p162) before header
   patterns are even checked. Likely a latent bug for any era producing
   13-column tables, not 2014_15-specific — just first surfaced here. Full
   detail in Bug Tracker above.
3. **New: this era's absorption-rate column is never labeled "absorption"**
   (reads `"% OF EXPENDITURE TO BUDGET ALLOCATION"` instead) — survivable
   alone (Kiambu p114 passed at 5/6 patterns missing exactly this one), but
   erodes the pattern-match slack for every table in the era. Full detail in
   Bug Tracker above.
4. **New: West Pokot's (p319) ratio-column headers are letter-spaced**
   (`"E x p e n d i t u r e"`), breaking the `'expenditure to exchequer'`
   substring check, *and* its Rec/Dev sub-header abbreviates "Development"
   as `"DVT."` instead of `"DEV"`, independently breaking
   `has_recurrent_development_structure()`. Either alone would sink this
   table; combined with finding 3 above it fails at 4/6 patterns. Full
   detail in Bug Tracker above.
5. **New: Kiambu's own caption (p114) extracts as two copies of the same
   text interleaved character-by-character** — a source-content-stream
   anomaly (not ours) that will need de-interleaving if/when a
   caption-detection fix for finding 1 gets built. Full detail in Bug
   Tracker above.

None fixed yet, per Phase 4e's survey-first-fix-later design. Worth noting
for when fixes get designed: finding 2 (column-count range) is a strong
early candidate for a shared/general fix (not era-specific), while findings
3-4 (absorption phrasing, letter-spacing, DVT abbreviation) are stacking on
top of each other in exactly the way the Phase 4e kickoff note predicted
("a fix designed against one PDF's specific quirk risks not generalizing")
— worth seeing how many more PDFs hit these before designing anything.

**2014_15/04 (third PDF surveyed) - `Counties: 1`, 622 records, 343
departments - confirms the caption-detection bug a third time, finds one
new variant of it, and confirms none of 2014_15/03's table-shape bugs are
universal to the era:**

Matches Phase 3's original pre-4c note on this PDF exactly (622 records,
`Counties: 1`). All 47 tables the pipeline expects were detected and
processed shape-wise — spot-checked several headers directly (e.g. page 44,
Baringo: `"Budget Allocation (Kshs.Million)"` / `"Exchequer Issues
(Kshs.Million)"` / `"% of expenditure to exchequer issues"` / `"Absorption
rate (%)"`, clean 11-column table, no letter-spacing, no missing
"absorption" wording) — **none of 2014_15/03's four table-shape bug
classes (13-column exclusion, missing "absorption" wording, letter-spaced
ratio headers, interleaved caption text) recur here.** Useful negative
result per Phase 4e's "how many PDFs actually hit each bug class" design:
those four are not a general 2014_15-era pattern, at most a /03-specific
(or page-specific) one.

The one real finding is the caption-detection path, confirmed for a third
consecutive PDF (see Bug Tracker above for full detail): same un-dotted
`"Table N: X County FY 2014/15 Budget and Expenditure by Department"` style
as /02 and /03, plus a new wrinkle unique to this PDF — the literal word
"Table" is itself letter-spaced with an inconsistent, non-repeating split
point per caption (`"Ta ble 5"`, `"Tabl e 6"`, `"Tab le 37"`, ...). A fix
for this era's caption path needs to tolerate that, not just the un-dotted
numbering already known from /02/03. No false-positive `Government of X`
capture occurred this time (unlike /02's Kakamega case) — the 3 stray
"government of" occurrences in this PDF never form a valid county name, so
the existing fuzzy-match-against-47-counties safeguard was never even
tested here. 28 new (unexplained) validation issues (9 absorption-rate, 7
expenditure-ratio, 12 total-row) — not investigated, folded into the
existing per-era backlog item rather than this phase's scope, per design.

2014_15/04 completes the full 2014_15 in-scope range (Q2-Q4); the natural
next candidate was 2015_16 Q2, moving into that year's untouched quarters
(Q1 was already root-caused and fixed in 4d).

**2015_16/02 (fourth PDF surveyed) - `Counties: 46`, 587 records, 327
departments - by far the cleanest result of any PDF surveyed this phase,
but the one missing county roots a new bug class:**

`extract_departments.py --year 2015_16 --quarter 02` ran cleanly and found
46 of 47 counties correctly attributed via the existing caption-detection
path (4c/4d's fallback, no code change needed) - a sharp contrast with every
2014_15 PDF surveyed so far, all of which needed the still-unbuilt
un-dotted-caption fix just to get off `Counties: 1`. Also produced 4 new
(unexplained) validation issues (kiambu/tana river/wajir sum mismatches,
one busia ratio mismatch) - not investigated, folded into the existing
per-era backlog item per design.

The single missing county, **Vihiga (page 340)**, is not a county-attribution
failure at all - its caption (`"Table 3.90: Vihiga County, Annual Budget and
First Half of FY 2015/16 Budget Performance"` / `"by Department"`) would
satisfy the existing caption regex just fine. Instead, the table itself never
survives `is_department_table_header()`: its Rec/Dev sub-header row reads
`Rec Dev Rev Dev Rec Dev Rev Dev Rev Dev` - 3 of its 5 column-pairs say
"Rev" where every other table in the corpus says "Rec" - so
`has_recurrent_development_structure()`'s `rec_count >= 3` threshold sees
only 2 and rejects the table before county detection is ever reached. Stacks
with a second, already-known bug class from 2014_15/03: this table's fifth
metric column is genuinely headed `"Expenditure to Annual Budget (%)"`
rather than `"Absorption rate (%)"`, so the `'absorption'` exact-pattern
match fails too (5/6 patterns) - either failure alone would have sunk this
table. Full detail in Bug Tracker above.

Useful negative result per Phase 4e's "how many PDFs actually hit each bug
class" design: the caption-detection bug that dominated all three 2014_15
PDFs did not recur here at all - 2015_16/02 uses the already-handled
`"Table 3.X: <County> County, ..."` dotted-numbering style throughout, not
the un-dotted `"Table N: ..."` style unique to 2014_15. Confirms the
un-dotted-caption bug is 2014_15-specific (at least so far), while the
missing-"absorption"-wording bug class (first seen 2014_15/03/Kiambu) has
now recurred in a completely different year/era, suggesting it's a more
general formatting drift worth designing a fix for once a couple more
PDFs confirm the pattern.

None fixed yet, per Phase 4e's survey-first-fix-later design.

**2015_16/03 (fifth PDF surveyed) - `Counties: 41`, 574 records, 347
departments - worst county-coverage result since 2015_16/02, but every one
of the 6 missing counties fully root-caused to one of three distinct bug
classes, one of them brand new:**

`extract_departments.py --year 2015_16 --quarter 03` ran cleanly, no crash.
41/47 counties attributed via the existing caption-detection path (no code
change needed to get that far) - missing: isiolo, trans_nzoia, bungoma,
migori, kisii, turkana. Also produced 57 new (unexplained) validation
issues (2 absorption-rate, 33 expenditure-ratio, 22 total-row) - not
investigated, folded into the existing per-era backlog item per design.

Direct page inspection (not just re-running the extractor) found real
department tables for **all 6** missing counties - none of them are a
genuine data-availability gap like tana_river/wajir in 4a. Three distinct
causes:

1. **New caption variant: "Table.N:" - a literal period glued directly
   after the word "Table", no space, before the section number** (e.g.
   `"Table.3.9: Bungoma County, ..."`, `"Table.3.27: Isiolo County, ..."`,
   `"Table.3.48: Kisii County, ..."`, `"Table.3.81: Migori County, ..."`).
   This breaks `_detect_county_from_caption()`'s `Table\s+3\.\d+` regex,
   which requires whitespace between "Table" and the number - a
   dot immediately after "Table" was never one of 4c/4d's known variants
   (missing colon, no space after colon, "County of Budget...", line-wrap,
   "perfomance" typo). Confirmed on 4 of this PDF's 47 tables (bungoma p66,
   isiolo p106, migori p231, kisii p155) - each one's own caption is
   otherwise well-formed and would match immediately if not for the stray
   period. Not an era-wide shift: other captions in this same PDF (e.g.
   Trans Nzoia's own, see below) use the normal `"Table 3.126:"` spacing,
   so this is a per-page source inconsistency, not a systematic drift.
   Consequence is worse than a silently-skipped table: each of these 4
   real tables gets caught by the *existing* fill-forward
   `current_county` state (the last county whose heading **did** match)
   and its 11-13 department rows get silently appended onto the wrong
   county's records - confirmed by direct inspection of
   `department_data.csv`: bungoma's 13 rows landed inside `bomet` (26
   total records = bomet's genuine 13 + bungoma's 13), isiolo's 13 rows
   inside `homa bay` (26 = 13+13), migori's 11 rows inside `meru` (25 =
   14+11), and kisii's 13 rows inside `kirinyaga` (24 = 11+13, see finding
   3 below for why kisii's own 13 rows are also visibly corrupted once
   merged in). Same misattribution mechanism already described (but not
   triggered by this cause) in 4a's disproven page-gap hypothesis and 4d's
   Embu/Elgeyo-Marakwet case - a fourth confirmed real-world trigger for
   it, this time a caption-regex gap rather than a missing heading
   entirely.
2. **Recurrence (third instance) of the already-known 13-column
   exclusion bug** (`is_department_table_header()`'s
   `range(9, 13)` silently excludes exactly-13-column tables; see Bug
   Tracker's 2014_15/03 Kwale/Lamu entry). Trans Nzoia's own table (p337,
   caption fine: `"Table 3.126: Trans Nzoia County, ..."`, matches the
   regex with no issue) renders as 13 columns because pdfplumber splits an
   extra empty column into the Absorption-rate header/Rec-Dev pair
   (`['...', 'Absorption\nrate (%)', None, None, '']` in the header row;
   the data row has the real `absorption_rate_rec` value shifted one
   column right of where the 11-column layout expects it, with a spurious
   `None` in between). Rejected on column count before header-pattern
   checks ever run, so this table never becomes a candidate at all - not
   misattributed like the "Table.N:" cases above, just silently dropped
   with nothing landing anywhere. Confirms the Bug Tracker's suspicion that
   this off-by-one "is likely... affecting any era, not specific to
   2014_15" - now seen in a second, unrelated era.
3. **New: a table can pass every existing check yet have fewer than 5
   metric-pairs by design, and the row-level hard-coded `len(row) < 11`
   check in `process_department_table()` then silently drops every single
   row with no warning distinguishing it from any other rejection.**
   Turkana's own table (p344) has a completely ordinary, well-formed
   caption (`"Table 3.129: Turkana County, ..."`) and passes
   `is_department_table_header()` fine (9 columns, within the existing
   `range(9, 13)`) - but this table genuinely only reports 4 metric pairs
   (Budget, Exchequer, Expenditure, %Expenditure-to-Exchequer), with **no
   Absorption Rate column at all**, confirmed via direct
   `page.extract_text()` inspection of the source (not a pdfplumber
   grid-splitting artifact like finding 2 - the column is genuinely absent
   from the printed table). Every data row is therefore 9 elements long,
   and `process_department_table()`'s `if not row or len(row) < 11:
   continue` (extract_departments.py:1059, written assuming all 5 metric
   pairs always exist) skips all 16 of them, so the table is "detected"
   (appears in the "Found department table" / "Processing department
   table" log lines) but silently contributes zero records - functionally
   identical to Turkana having no table at all, but for a reason no
   existing log line surfaces. Distinct from finding 1 (misattribution) and
   finding 2 (wrong-shaped extra column) - this is a genuinely
   narrower-than-expected table structure that the row-parsing logic
   doesn't anticipate.

Kisii's case (finding 1) compounds with a second, page-specific problem
worth flagging separately: even after merging into `kirinyaga`, its 13
rows show visibly corrupted department names with numbers embedded in them
(e.g. `"Health Services 968 39 1,862 90"` instead of `"Health Services"`) -
the source page's own multi-line row layout put numeric fragments on a
line that `page.extract_tables()` associated with the department-name
column instead of the value columns. This would need its own fix even
after the caption-regex gap (finding 1) is closed - not yet investigated
beyond confirming it's real and page-page-155-specific among the 4
"Table.N:"-affected tables (bungoma/isiolo/migori's merged-in rows look
clean by contrast).

None fixed yet, per Phase 4e's survey-first-fix-later design. Worth noting
for when fixes get designed: finding 2 (13-column exclusion) is now a
2-for-2 cross-era recurrence and should probably be prioritized as a
general fix rather than waiting for a third instance; finding 1's
"Table.N:" variant and finding 3's short-row-length assumption are each
only confirmed once so far - same "how many PDFs actually hit this" wait
recommended by Phase 4e's own design before generalizing a fix.

**2015_16/04 (sixth PDF surveyed) - `Counties: 45`, 604 records, 342
departments - completes the 2015_16 year. Two counties lost to fill-forward
misattribution (one a brand-new caption variant, one a second confirmed
instance of 2015_16/03's "Table.N:" bug), plus one new page-specific
cell-merging bug found on kilifi's own table:**

`extract_departments.py --year 2015_16 --quarter 04` ran cleanly, no crash.
All 47 counties got a department table detected and processed (56 raw
tables → 47 after continuation-merging, same as every other PDF this era),
but two of those 47 tables were mislabeled with the *previous* county's name
instead of their own, so only 45 distinct county labels survive in the
output. Both losses are the fill-forward-misattribution failure mode (4a's
disproven hypothesis, 4d's Embu/Elgeyo-Marakwet case, 2015_16/03's four
"Table.N:" cases) triggered by a caption-regex gap, confirmed via direct
`page.extract_text()` inspection of both pages:

1. **New caption variant: the county name is glued directly onto the word
   "County" with no space** - page 166's real caption reads `"Table 3.60:
   LaikipiaCounty, FY 2015/16 Budget Performance by Department"`
   (`"LaikipiaCounty"`, not `"Laikipia County"`). `_detect_county_from_caption()`'s
   regex requires whitespace between the captured county name and the
   literal word "County", so this never matches. Laikipia's own table (which
   extracts fine shape-wise) inherits the stale `current_county` from the
   prior table instead, so its ~11 rows get silently appended onto
   **kwale** - confirmed in the output CSV: kwale has 22 records (roughly
   double every neighboring county's row count, consistent with kwale's own
   ~11 plus laikipia's ~11 merged together).
2. **Second confirmed instance of 2015_16/03's "Table.N:" dot-glued-after-
   "Table" caption bug** - page 185's real caption reads `"Table.3.69:
   Makueni County, FY 2015/16 Budget Performance by Department"`, the exact
   same `Table\.\d` (no space before the section number) pattern already
   found on four tables in 2015_16/03. Same consequence: Makueni's own table
   extracts fine but gets appended onto **machakos** (28 records in the
   output, again roughly double). First cross-PDF recurrence of this specific
   bug class within the same era - strengthens the case (per 2015_16/03's own
   note) that it's worth fixing as its own caption-regex variant rather than
   waiting for more instances.

3. **New: a page-specific pdfplumber cell-merging glitch on kilifi's own
   table (page 126) glues two adjacent numeric columns into one cell and
   drops a third.** Direct `page.extract_tables()` inspection shows every
   data row's `expenditure_dev` cell actually contains two space-separated
   numbers (e.g. `'126.17 86.6'` for County Assembly - `126.17` is
   `expenditure_dev`, `86.6` is `expenditure_to_exchequer_rec` bled in from
   the next column), and the cell that should hold
   `expenditure_to_exchequer_dev` is `None` on every row - a missing
   column-boundary line in this page's table grid, not a text-content
   anomaly like the letter-spacing/hyphenation bugs found elsewhere.
   `clean_numeric()` correctly refuses to parse the two-number glued string
   and returns `NaN` rather than crashing or silently taking the wrong
   number, but that means `expenditure_dev` is `NaN` for all 13 kilifi
   departments - exactly what the validation log's `"kilifi:
   expenditure_dev sum mismatch (departments sum: 0.0, reported total:
   3725.9)"` warning was flagging. Confirmed page-specific (not an era-wide
   pattern) since no other table surveyed this phase shows the same
   glued-cell signature. First confirmed instance of this bug class.

`wajir`'s 4 remaining new (unexplained) budget/exchequer sum mismatches (not
a county-attribution issue - wajir's own table extracted and attributed
correctly) were not investigated further, per Phase 4e's survey-first
design; folded into the existing per-era backlog item.

None fixed yet, per Phase 4e's survey-first-fix-later design. 2015_16/04
completes all 4 quarters of 2015_16 (Q1 fixed in 4d; Q2-Q4 surveyed in 4e).
Next candidate moves into the untouched 2016_17 quarters: 2016_17 Q2.

**2016_17/02 (seventh PDF surveyed) - `Counties: 44`, 597 records, 354
departments - two counties lost to fill-forward misattribution via two
brand-new caption-gluing variants, one county dropped entirely by a
second confirmed instance of the "DVT." Rec/Dev abbreviation bug:**

`extract_departments.py --year 2016_17 --quarter 02` ran cleanly, no crash.
Step 1 found 61 raw tables, merged down to 46 after continuation-merging
(15 two-page continuations, same mechanism as every other PDF this era) -
but only 44 distinct county labels survive in the final output, and the
"Processing department table" log showed the giveaway directly: `mombasa`
and `tana river` each appear as the target county for *two* separate
table-processing events, while `turkana` never appears as a target at all.
Also produced 24 new (unexplained) validation issues (2 absorption-rate, 13
expenditure-ratio, 9 total-row) - not investigated, folded into the
existing per-era backlog item per design.

Direct page inspection (not just re-running the extractor) confirmed real,
well-formed department tables exist for all 3 missing counties - none of
them are a genuine data-availability gap. Two distinct causes:

1. **Two brand-new variants of the caption-gluing failure mode** (same
   family as 2015_16/03's "Table.N:" and 2015_16/04's "LaikipiaCounty" -
   `_detect_county_from_caption()`'s regex matching some, but not all, of
   the ways a source caption's whitespace can go missing):
   - **Murang'a (page 205)**: caption reads `"Table 3.87: Murangá County,
     First Half FY 2016/17 Budget Performance by Department"` - the
     accented `"á"` isn't in the regex's `[A-Za-z\s.'''-]` character class
     (ASCII letters only, in both `detect_county_heading()`'s primary
     pattern and the caption fallback), so the captured group can't span
     the full name and the match silently fails. First confirmed
     non-ASCII-character trigger for this failure mode, as opposed to every
     prior variant (dots, missing spaces, line-wraps) being pure whitespace
     issues.
   - **Tharaka Nithi (page 273)**: caption reads `"Table 3.123: Tharaka
     Nithi CountyBudget Performance by Department for the First Half FY
     2016/17"` - `"CountyBudget"` is one glued word (no space), so
     `\bCounty\b`'s trailing word-boundary never matches (the character
     after "y" is "B", not a boundary). Exact mirror of 2015_16/04's
     "LaikipiaCounty" bug (missing space *before* "County" instead of
     after) - same underlying regex requirement, broken from the opposite
     side.

   Both cases are the same misattribution mechanism already seen four times
   this phase (4a's disproven hypothesis, 4d's Embu/Elgeyo-Marakwet, and
   2015_16/03's/04's caption-gluing cases): the real table extracts fine
   shape-wise, but inherits the stale `current_county` from the prior
   table. Confirmed in the output CSV: `mombasa` has 25 records (its own
   ~12-13 plus Murang'a's ~12-13 merged together, immediately following
   `mombasa`'s own correctly-attributed table at page 200), and `tana
   river` has 25 records (its own ~11 plus Tharaka Nithi's ~14, immediately
   following the correctly-merged `tana river` continuation at pages
   267-268). Both missing counties sit exactly where alphabetical county
   ordering predicts (Murang'a between Mombasa and Nairobi City; Tharaka
   Nithi between Tana River and Trans Nzoia), which is what made them fast
   to locate.

   One related negative result worth recording: page 267 (Tana River) also
   contains an entirely different, correctly-*excluded* table -
   `"Table 3.119: Tana River County, List of Development Projects with the
   Highest Expenditure"` (6 columns: No./Project Name/Ward/Budget/
   Expenditure/Absorption rate) - which sits on the same page just above
   the real 11-column department table (`"Table 3.120: Tana River
   County..."`). Confirmed via inspection that only the real department
   table passed column-count validation; the differently-shaped projects
   table was correctly rejected on its own, not a bug.

2. **Second confirmed instance of the "DVT." Rec/Dev abbreviation bug**
   (first seen 2014_15/03's West Pokot, see Bug Tracker), this time on
   Turkana's own table (page 285), and unlike the two cases above, this one
   drops the county entirely rather than misattributing it. Direct
   `page.extract_tables()` inspection confirms a completely well-formed
   caption (`"Table 3.129: Turkana County, First Half FY 2016/17 Budget
   Performance by Department"`), correct 11-column shape, and all 6 exact
   header patterns present - but the Rec/Dev sub-header row reads `'REC.' /
   'DVT.'` on every one of its 5 metric-pairs instead of `'REC' / 'DEV'`.
   `has_recurrent_development_structure()`'s literal `'dev'` substring
   check never matches `"dvt."` (no "e"), so the table is rejected by
   `is_department_table_header()` before county detection is ever reached
   - it never even gets a "Found department table" log line, unlike the
   misattributed cases above which do log (under the wrong county's name).
   Now confirmed in two unrelated eras (2014_15, 2016_17) - strengthens the
   case that "DVT." is a real recurring source-document abbreviation, not a
   one-off, and worth prioritizing alongside the 13-column-exclusion bug
   (also now 2-for-2 across eras) when fixes get designed.

None fixed yet, per Phase 4e's survey-first-fix-later design. 2016_17/02
opens the untouched 2016_17 Q2-Q4 range (Q1 was already root-caused and
fixed in 4c). Next candidate: 2016_17 Q3.

**2016_17/03 (eighth PDF surveyed) - `Counties: 46`, 580 records, 339
departments - best county-coverage result of Phase 4e so far, and the only
loss is a second confirmed instance of an already-known bug class rather
than anything new:**

`extract_departments.py --year 2016_17 --quarter 03` ran cleanly, no crash
(~2.5 min, consistent with this era's ~325-page PDFs). The "Found
department table" log shows all 47 counties detected correctly by heading,
including `nairobi city` (pages 218-219, two-page continuation) - no
caption-gluing, no false-positive `Government of X` match, no fill-forward
misattribution anywhere in this run, a first for Phase 4e. But `nairobi
city` still contributes **zero** records to the final output (`Counties:
46`, confirmed via `df['county'].unique()` on the output CSV - every other
county present, `nairobi city` absent), with no warning or error logged -
same silent-drop signature as 2015_16/03's Turkana.

Root cause confirmed via direct `page.find_tables()`/`extract()` inspection
of pages 218-219: nairobi city's own table is genuinely **10 columns**, not
11 - but unlike Turkana's 9-column case (a *fully* missing Absorption Rate
metric-pair), here only half of one metric-pair is missing. The header row
has `'Expenditure to Exchequer Issues (%)'` as a single un-paired column
(sub-header `'Rec'` only, no matching `'Dev'`) immediately followed by the
normal `'Absorption rate (%)'` Rec/Dev pair - confirmed by both the header
row and the sub-header row (`[None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec',
'Dev', 'Rec', 'Rec', 'Dev']` - two `'Rec'`s in a row where every other
county's table has `'Rec', 'Dev'`). This 10-column shape passes
`is_department_table_header()` cleanly (10 is within the existing
`range(9, 13)`, and 5/6 exact patterns plus Rec/Dev structure both match),
so the table is accepted as a real department table - but every data row is
exactly 10 elements long, and `process_department_table()`'s
`if not row or len(row) < 11: continue` (extract_departments.py:1059)
silently drops all of them, on both the page-218 and page-219 continuation
tables. Same underlying bug as 2015_16/03's Turkana (Bug Tracker), same
code location, but a new specific column-configuration trigger - first
confirmed case of a genuinely-fewer-columns table caused by one metric
losing only its Dev half rather than an entire metric-pair going missing.
Second cross-PDF recurrence of this bug class - two data points now,
same as the DVT./13-column bugs already flagged as worth prioritizing.

Also produced 5 new (unexplained) validation issues (all total-row sum
mismatches: homa bay, kisii x2, kwale, marsabit) - not investigated,
folded into the existing per-era backlog item per design.

None fixed yet, per Phase 4e's survey-first-fix-later design. 2016_17/03
leaves only 2016_17/04 untouched to complete all 4 quarters of 2016_17.
Next candidate: 2016_17 Q4.

**2016_17/04 (ninth PDF surveyed) - `Counties: 30`, 371 records, 214
departments - the worst Phase 4e result to date (previous worst was
2015_16/03 at 41/47), but every one of the 17 missing counties is fully
root-caused, and 16 of them trace to an already-known bug class recurring
at a scale far beyond anything seen so far:**

`extract_departments.py --year 2016_17 --quarter 04` ran cleanly, no crash
(~2.5 min, consistent with this era's PDF sizes). Only 30 of 47 counties
made it into the output - direct per-page inspection of all 17 missing
counties' source pages (via `page.extract_tables()` and
`extract_text_with_font_sizes()`, not log-trusting) found two causes:

1. **16 of 17 missing counties - largest-scale recurrence yet of the
   "Table.N:" dot-glued caption bug** (first seen 2015_16/03, recurred
   once more in 2015_16/04): Bungoma (`Table.3.9:`, p59) → mislabeled
   `bomet`; Homa Bay (`Table3.24:` - fully glued, no dot at all, a new
   sub-variant, see below - p90) → mislabeled `garissa`; Isiolo
   (`Table.3.27:`, p96) → mislabeled `garissa`; Kiambu (`Table.3.39:`,
   p121) → mislabeled `kericho`; Kisumu (`Table.3.51:`, p147-148 merged
   continuation) → mislabeled `kisii`; Lamu (`Table.3.63:`, p173) →
   mislabeled `laikipia`; Makueni (`Table.3.69:`, p185) → mislabeled
   `machakos`; Migori (`Table.3.81:`, p211 - note the same page also has
   a fully-glued `Table3.80:` on an unrelated project-listing caption,
   confirming both glue variants coexist even within one page) →
   mislabeled `meru`; Mombasa (`Table.3.84:`, p217-218 merged
   continuation) → mislabeled `meru`; Nakuru (`Table.3.93:`, p235) →
   mislabeled `nairobi city`; Narok (`Table.3.99:`, p247) → mislabeled
   `nandi`; Nyamira (`Table.3.102:`, p254) → mislabeled `nandi`; Samburu
   (`Table.3.111:`, p273) → mislabeled `nyeri`; Uasin Gishu
   (`Table.3.132:`, p318) → mislabeled `turkana`; Vihiga (`Table.3.135:`,
   p324) → mislabeled `turkana`; Wajir (`Table.3.138:`, p330) →
   mislabeled `turkana`. All 20 correctly-detected counties in this same
   PDF (spot-checked baringo, embu, kajiado, kericho, marsabit, muranga,
   nairobi city, and others) use the normal `"Table 3.X:"` spaced form -
   confirming, as 2015_16/03 first established, that this is a per-page
   source inconsistency within one document, not an era-wide format
   change. 16 of 47 tables affected in a single PDF is four times the
   previous worst instance (2015_16/03 and /04 each had at most 4) -
   strong evidence this bug class should be prioritized for a real fix
   soon rather than accumulating more data points.

2. **A new caption sub-variant found on Homa Bay (p90) and Migori's
   project-listing caption (p211): "Table" and the section number fully
   glued with no separator at all**, not even a dot (`"Table3.24:"`,
   `"Table3.80:"`) - one step more extreme than the already-known
   dot-glued form. Same fill-forward-misattribution consequence. A fix
   for the dot-glued variant will need to tolerate this fully-glued form
   too.

3. **Busia (1 of 17) is a brand new, structurally different bug class**,
   unrelated to captions - confirmed via direct `page.extract_tables()`
   inspection of pages 64-65. Busia's own caption is completely
   well-formed (`"Table 3.12: Busia County, Budget Performance by
   Department in FY 2016/17"`, p64), but its table's 2 header rows land
   as their own table object on page 64 - too short (`len(table) < 3`)
   to even reach `is_department_table_header()` in
   `find_department_tables()` - while every one of its data rows lands as
   a separate, headerless table object on page 65 (row 0 there is already
   real department data, e.g. `['Agriculture and Animal Resources',
   '209.41', '218.31', ...]`), which fails `is_department_table_header()`
   for having no header text to pattern-match. Neither half ever becomes
   a "raw department table" candidate, so the existing continuation-merge
   logic never gets a chance to help either. Net effect: Busia
   contributes zero records, with **no** "Found department table" log
   line at all for it - the most silent failure mode found in Phase 4e so
   far (silent-drop bugs found previously at least still logged the table
   as found before dropping its rows).

The run's 5 "new (unexplained)" validation issues (all involving
`laikipia`: budget_dev, exchequer_rec, exchequer_dev, expenditure_rec,
expenditure_dev sum mismatches) are not an independent source-data
problem - they're a direct symptom of cause 1: Laikipia absorbed Lamu's
records via fill-forward, so its department-level sums no longer match
Laikipia's own total row.

None fixed yet, per Phase 4e's survey-first-fix-later design. 2016_17/04
completes all 4 quarters of 2016_17 (2016_17/01 was already fixed in 4c).
Next candidate: 2017_18.

**2017_18/01 (tenth PDF surveyed) - `Counties: 44`, 573 records, 341
departments - best clean county-coverage result of Phase 4e so far (tied
with 2016_17/03's 46/47 for "no misattribution," but higher than any prior
result where the shortfall isn't a pipeline bug at all):**

`extract_departments.py --year 2017_18 --quarter 01` ran cleanly, no crash
(~39s, smallest/fastest PDF surveyed this phase - 319 pages). All 44
detected counties came from clean heading matches, zero fill-forward
misattribution, zero caption-gluing variants, zero silent `len(row) < 11`
drops - a first for Phase 4e (2016_17/03 came close but still lost Nairobi
City to a real bug).

The 3 missing counties (Marsabit, Tana River, Wajir) are confirmed **not a
bug at all** - direct-text scan of the PDF's own narrative (pages 17-35)
states outright: *"Three Counties, Marsabit, Tana River and Wajir did not
receive funds for operations during the period"* and *"Marsabit, Tana
River, and Wajir did not report any expenditure during the period"* -
repeated across several summary tables (disbursement, exchequer issues,
absorption rate all show `-` or `0.0` for all three). Confirmed via direct
`page.extract_tables()` inspection of each county's own section (Marsabit
pages 182-186, Tana River 271-274, Wajir 305-307): only a Figure
(local-revenue trend) and a 12x6 conditional-grants table exist for each -
no 11-column department rec/dev table candidate anywhere in any of the
three sections, consistent with the narrative claim rather than an
extraction failure. Same conclusion class as 2022_23 Q1's Tana
River/Wajir (Phase 4, "misattribution theory disproven" section above) -
a genuine source data-availability gap, not a pipeline defect - now with a
third confirmed real-world case, and this time with the source PDF's own
prose explicitly saying so rather than only inferred from an absent table.

54 new (unexplained) validation issues (9 absorption-rate, 25
expenditure-ratio, 20 total-row) - not yet investigated. One spot-checked
for scale: bungoma's `budget_rec` departments-sum (6096.5) vs. its own
reported total (6530.9) is a ~6.7% gap, too large to be a rounding
artifact like the 2020_21 baseline's cases - genuinely unexplained, not
dismissed.

None fixed (nothing to fix - this PDF has no county-attribution bug),
per Phase 4e's survey-first-fix-later design. 2017_18/01 opens the
untouched 2017_18 range. Note on the Scope table's "3 quarters, no Q4"
claim: a `2017_18/04/county/2017_18_04_county.pdf` file does exist on
disk (335 pages), but its own cover page identifies it as the **Annual**
County Governments Budget Implementation Review Report for FY 2017/18
(published September 2018), not a Q4 quarterly report - confirmed via
direct `extract_text()` on page 1. So the Scope table's "no Q4" claim is
correct in spirit (no quarterly Q4 report exists for this year) but the
`04` directory slot is occupied by a differently-shaped annual report
instead of being empty - worth deciding later whether this annual report
is in scope for this pipeline (different structure, would need its own
investigation) or excluded outright as a different report type. Next
candidate: 2017_18/02.

**2017_18/02 - skipped, no county PDF exists.** `2017_18/02/` on disk
contains only `national/2017_18_02_national.pdf` - confirmed via direct
directory listing that there is no `county/` subdirectory at all for this
quarter, unlike every other quarter checked so far. Not a filename mismatch
to chase down; there's simply nothing here for this pipeline (county PDFs
only) to process. Next candidate: 2017_18/03.

**2017_18/03 (eleventh PDF surveyed) - `Counties: 1`, 633 records, 396
departments - worst Phase 4e result yet, 0/47 counties correctly
attributed:**

`extract_departments.py --year 2017_18 --quarter 03` ran cleanly, no crash
(~60s, 332 pages). Every one of 47 detected department tables logs
`"Processing department table on page N for None"` - not a single real
county attribution, and no fill-forward misattribution onto a wrong-but-real
county either, since `current_county` never gets set to anything but `None`
in the first place.

Root-caused via direct page inspection (not just noted): this era uses a
**third county-heading style**, distinct from both patterns
`detect_county_heading()` currently tries. Page 36 (chapter opener) reads
`"3.1 Baringo County"`; every subsequent county section follows the same
`"<N>.<N> <County Name> County"` form - confirmed at 14pt font (same
threshold as every other era) via `extract_words(extra_attrs=["size"])` on
Isiolo's own heading (p85: `"3.9"` / `"Isiolo"` / `"County"` all size 14.0),
and confirmed consistent (not a one-off) by spot-checking 10 counties
spread across the document (Isiolo, Kajiado, Kakamega, Kiambu, Kirinyaga,
Kisumu, Laikipia, Tharaka Nithi, Vihiga, plus the chapter-opening Baringo
case). This heading has **no** "Government of" phrase (misses the primary
pattern) and is **not** a numbered table caption - it's a bare section
heading, not `"Table 3.X: ..."`, and the actual department table on the
following pages has no caption line of its own at all (confirmed on
Baringo's table, p42 - the nearest `"Table 3-2:"` caption on p41 belongs to
an unrelated development-projects table, not the department rec/dev table).
So the caption fallback can't catch this either, even in principle - the
county name genuinely only appears in the standalone section heading a few
pages earlier, which is exactly what the primary pattern is supposed to
catch but doesn't recognize this phrasing.

One curiosity spotted in passing, not investigated further: Kisumu's own
heading reads `"1.17 Kisumu County"` (chapter number `1.17` instead of the
expected `3.17`) - a genuine source-document numbering typo, irrelevant to
a future fix since detection would key off the county name and the literal
word "County," not the chapter number.

39 new (unexplained) validation issues (3 absorption-rate, 6
expenditure-ratio, 30 total-row) also surfaced, but aren't independently
meaningful here since every record is currently mislabeled `None` - revisit
once county attribution is fixed.

None fixed (per Phase 4e's survey-first-fix-later design) - this is the
third distinct county-heading style found this phase (after the
`"County Government of X"` baseline and 2016_17's `"Table 3.X: X County,
..."` caption), and the first PDF where neither existing pattern recovers
even one county. Next candidate: 2017_18/04 (already flagged above as an
annual report rather than a true Q4 quarterly - worth confirming its
heading style too before deciding whether it's in scope for this pipeline
at all).

**2017_18/04 (twelfth PDF surveyed) - `Counties: 46`, 616 records, 386
departments - best Phase 4e result yet (46/47, zero misattribution), and
resolves the open scope question this file flagged after 2017_18/01:**

`extract_departments.py --year 2017_18 --quarter 04` ran cleanly, no crash
(~56s, 335 pages). This file's own cover page identifies it as the
**Annual** County Governments Budget Implementation Review Report for FY
2017/18 (published September 2018), occupying the `04` directory slot
without being a true Q4 quarterly - flagged as an open scope question in
the 2017_18/01 entry above. Surveying it resolves that question: it's in
scope and extracts cleanly via the existing pipeline, no different-shaped
handling needed.

Structurally interesting: this PDF's per-county chapter openers use the
exact same bare `"<N>.<N> <County Name> County"` heading (e.g. "3.1
Baringo County", "3.18 Kitui County", both confirmed via direct page
inspection) that sank 2017_18/03 to 0/47 - so on first look this PDF
looked set up to fail the same way. It doesn't, because the department
table itself is structured differently: unlike 2017_18/03 (confirmed in
that entry to have no caption of its own at all on the table page),
2017_18/04's department table carries its own caption directly above it,
in the 2016_17-style format the existing fallback already handles - e.g.
Baringo's table (page_number 41) is captioned `"Table 3.3: Baringo County,
Budget Performance by Department in FY 2017/18"`, confirmed via direct
`page.extract_text()`/`extract_tables()` inspection. `current_county` is
therefore being set by `_detect_county_from_caption()`, not the primary
`Government of X` pattern (which never fires here - the one `"Government
of Kenya"` occurrence anywhere in the doc is correctly rejected by the
fuzzy-match safety net, logged as `"No match for county name: Kenya"`)
and not the bare chapter heading either (neither existing pattern matches
it). The two 2017_18 quarters that looked identical at the chapter-heading
level turn out to differ at the table-caption level, which is what
actually decides success or failure here.

The one loss, Kitui, is a **third confirmed cross-era recurrence of the
`is_department_table_header()` 13-column-exclusion bug** (`range(9, 13)`
= `{9,...,12}`, silently excludes 13 - first seen 2014_15/03's
Kwale/Lamu, recurred once in 2015_16/03's Trans Nzoia, now a third era).
Confirmed via direct `page.extract_tables()` inspection of page_number 146:
Kitui's table renders with 13 columns because pdfplumber splits the
"Expenditure to Exchequer Issues (%)" header into 4 sub-columns (two
spurious `None` columns) instead of the usual 2 (`Rec`/`Dev`), confirmed
structurally identical in kind (if not in exact position) to the earlier
two instances' extra-empty-column pattern. Rejected on column count before
`is_department_table_header()`'s text-pattern checks ever run, so - unlike
the caption-gluing bugs seen elsewhere this phase - there's no
misattribution risk here: the table never becomes a "raw department table"
candidate in the first place, so no fill-forward state gets a chance to
swallow it. Confirmed via the run log: zero mentions of "kitui" anywhere,
not even a rejected-table trace. Bonus finding on the same page: Kitui's
own caption also reads `"Table3.54:"` (no separator at all between "Table"
and the section number) - the fully-glued caption sub-variant first found
in 2016_17/04 - which would independently have blocked the caption
fallback too (`Table\s+3\.\d+` requires whitespace) had the column-count
rejection not already dropped the table before caption matching could even
help.

86 new (unexplained) validation issues surfaced (only the first 5 logged
per the existing warning cap, all bungoma: budget_rec, budget_dev,
exchequer_rec, exchequer_dev, expenditure_rec sum mismatches, each a
~5-6% gap) - not yet investigated, folded into the existing per-era
backlog item per design.

None fixed yet, per Phase 4e's survey-first-fix-later design. 2017_18/04
completes the 2017_18 range (01 done, 02 has no county PDF, 03 and 04 both
now surveyed). Next candidate: 2018_19/01, opening the untouched 2018_19
range (Phase 3 sampled 2019_20/2022_23/2024_25 but never 2018_19).

**2018_19/01 (thirteenth PDF surveyed) - `Counties: 44`, 641 records, one
brand new caption-gluing variant found, one more real-world "no table this
quarter" gap confirmed, no misattribution left unexplained:**

44/47 counties, and the 3 missing ones split into two different causes
rather than one:

1. **New caption variant: a space *before* the colon** (`"Table 3.16 :
   Kericho County, Budget Performance by Department"`, page_number 102 -
   note the space between "3.16" and ":"). `_detect_county_from_caption()`'s
   regex is `Table\s+3\.\d+:?\s*([A-Za-z]...)` - the `:?` sits immediately
   after `\d+` with no `\s*` in between, so it only tolerates a colon
   glued directly onto the section number (or omitted entirely), not one
   separated by whitespace; confirmed directly:
   `re.search(r"Table\s+3\.\d+:?\s*([A-Za-z][A-Za-z\s.'''-]*?)\s+County\b",
   "Table 3.16 : Kericho County, Budget Performance by Department")`
   returns `None`. Same consequence as every other caption-gluing bug this
   phase: Kericho's own table extracts fine shape-wise (confirmed via
   direct `page.extract_tables()`, a normal 17x11 table) but gets
   fill-forward-misattributed onto **kakamega** (which ends up with 27
   records - its own ~15 plus Kericho's ~12). A second confirmed instance
   of the identical bug hits **Meru** two counties later (`"Table 3.34 :
   Meru County, Budget Performance by Department"`, page_number 177),
   misattributed onto **marsabit** (also 27 records). Both captions
   otherwise well-formed - this is purely the space-before-colon gap, a
   new member of the same caption-gluing bug family already carrying
   dot-glued, fully-glued, accented-character, and missing-space
   variants. First confirmed cross-county recurrence *within the same PDF*
   under this exact new sub-variant. Found 2026-09-23 (Phase 4e, thirteenth
   PDF surveyed); not fixed - see Bug Tracker above.
2. **Tana River (section 3.40) - a fourth real-world instance of "some
   counties just have no department table this quarter," this time with
   the PDF's own narrative stating it outright.** Unlike the misattributed
   counties above, no department table for Tana River exists anywhere in
   its section (pages 246-247, between the 3.40 heading and the 3.41
   Tharaka Nithi heading) - confirmed via `extract_words(extra_attrs=
   ["size"])` isolating the three adjacent 14pt section headings (`"3.39
   Taita Taveta County"` p241, `"3.40 Tana River County"` p246, `"3.41
   Tharaka Nithi County"` p248) and reading the full text in between.
   Section 3.40.5 ("Overall Expenditure Review") reads verbatim "The
   County did not incur expenditure during this reporting period" - the
   PDF's own explanation for why no department breakdown table follows.
   Joins 2017_18/01's Marsabit/Tana River/Wajir and the 2022_23/2024_25
   tana_river/wajir cases already established in 4a's investigation as the
   same genuine data-availability gap, not an extraction defect.
3. Benign, not a bug: one `WARNING - No match for county name: Kshs
   (normalized: kshs)` logged near the end of the run, after west pokot's
   table. A caption-window match attempted "Kshs" as a candidate county
   name and the downstream fuzzy-match-against-the-47-official-counties
   safeguard correctly rejected it - no misattribution resulted. Noted
   only as confirmation that safeguard is doing its job, not a new finding.

37 new (unexplained) validation issues surfaced (bungoma: budget_rec,
budget_dev, exchequer_rec, exchequer_dev sum mismatches; embu: budget_rec
sum mismatch) - not yet investigated, folded into the existing per-era
backlog item per design.

2018_19/02 and 2018_19/03 have since been surveyed too (see their own
entries above) — 2018_19/02 came back clean (47/47, no pipeline bugs),
2018_19/03 found the phantom-12th-column and `find_data_start_row()`
"dev"-substring bugs on kisii. None fixed yet, per Phase 4e's
survey-first-fix-later design.

**2018_19/04 (sixteenth PDF surveyed, completes the 2018_19 range) —
46/47 counties, a second confirmed recurrence of the fully-glued
"TableN:" caption sub-variant, no other new bug classes:**

`Counties: 46`, 646 records. Samburu's own caption reads
`"Table3.109: Samburu County, Budget Performance by Department in the FY
2018/2019"` (page_number 267) — no whitespace between "Table" and
"3.109", the same fully-glued sub-variant first found in 2016_17/04 and
already confirmed once more in 2017_18/04's Kitui. `_detect_county_from_
caption()`'s `Table\s+3\.\d+` regex requires whitespace, so Samburu's
own table falls through to fill-forward and lands inside the preceding
county, nyeri (confirmed directly in the output CSV: `county == 'nyeri'`
returns 25 department records, the back half a visibly distinct
department list that is Samburu's, not a duplicate of Nyeri's own;
Samburu itself has 0 records anywhere in the output). Nyeri's and
Siaya's own captions immediately before/after Samburu's are both
well-formed (space present) and detect correctly, so the misattribution
window is exactly this one table. No other new bug classes this PDF —
the 6 two-page counties (bomet, isiolo, kiambu, makueni, narok, turkana)
all merged cleanly, and kiambu's plain-Kshs. unit-scaling fired
correctly (4b). 65 "new (unexplained)" validation issues surfaced (only
first 5 logged per the warning cap, all bungoma total-row sum
mismatches) — not yet investigated, folded into the per-era backlog
item. Found 2026-09-24; not fixed — see Bug Tracker above. Not fixed
yet, per Phase 4e's survey-first-fix-later design.

**2019_20/03 (eighteenth PDF surveyed) — worst Phase 4e result yet, 0/47
counties, a brand new caption-separator variant:**

`Counties: 1` (`'unknown'`), 672 records, every one of 47 tables logged
`for None`. Root cause: this era's per-county section heading is the bare
`"<N>.<N> <County> County"` style already found in 2017_18/03 (e.g. `"3.2
Baringo County"`, page 28), with zero `Government of X` occurrences
anywhere in the document, so the primary heading pattern never fires.
Unlike 2017_18/03, every table here does carry its own caption
(`"Table 3‑4: Baringo County, Budget Performance by Department for the
First Nine Months of FY 2019/20"`, page 30) that should feed the
`_detect_county_from_caption()` fallback — but the character joining the
chapter and table numbers is U+2011 NON-BREAKING HYPHEN, not the ASCII
period the regex hardcodes (`Table\s+3\.\d+`), confirmed via `repr()`/
`ord()` on the extracted string. A full-PDF scan found 234 captions using
this hyphen and zero using a period — a clean, complete era-wide
typesetting shift, not a per-page inconsistency. In-text narrative
references to the same tables use an ordinary ASCII hyphen instead
(`"Table 3-9 shows a summary of..."`), so a fix should target U+2011
specifically rather than a general hyphen class, or it would start
misreading those sentences as captions too. Because both detection paths
fail on literally every page from the start of the document, `current_
county` never gets set to a real county even once — so, unlike most of
this phase's caption bugs, there is zero fill-forward misattribution onto
a wrong-but-real county; every record instead falls through cleanly to
`'unknown'`, the same total-but-clean failure shape as 2017_18/03. 58 "new
(unexplained)" validation issues surfaced (only the first 5 logged per
the warning cap) — not investigated, since with every county mislabeled
`'unknown'` they aren't yet separable from the attribution failure itself,
same caveat noted for 2017_18/03. Found 2026-09-24; not fixed — see Bug
Tracker above.

**2019_20/04 (nineteenth PDF surveyed, completes the 2019_20 range) — 47/47
counties, zero misattribution, zero pipeline bugs:**

`Counties: 47`, 678 records. A full-document regex scan explains why this
quarter succeeds cleanly right after /03's total 0/47 failure: this era's
per-county heading reverts to the primary `"(County )Government of X"`
pattern (94 matches, e.g. `"Government of Baringo"`) instead of /02's and
/03's bare `"<N>.<N> <County> County"` style, so `detect_county_heading()`'s
primary path fires on every county and the `_detect_county_from_caption()`
fallback is never needed — even though this PDF's own captions still use
/03's U+2011 NON-BREAKING HYPHEN separator (58 occurrences, zero
period-separated captions), confirming that typesetting quirk is specific
to the caption layer, not tied to whether the surrounding heading style is
also this era's newer bare-numbered form. County record counts (range 9-25)
show no fill-forward-misattribution signature. 23 "new (unexplained)"
validation issues surfaced (first 5 logged: all bungoma, on
`budget_rec`/`budget_dev`/`exchequer_rec`/`exchequer_dev`/`expenditure_rec`)
— the identical five fields already flagged for bungoma in 2018_19/04,
worth checking later as a recurring per-county source issue rather than
random noise, but not yet investigated. Found 2026-09-24; nothing to fix —
see Bug Tracker above.

**2020_21/01 (twentieth PDF surveyed) — total pipeline crash, worst possible
result, zero rows extracted:**

`extract_departments.py --year 2020_21 --quarter 01` throws an uncaught
`pdfplumber.utils.exceptions.PdfminerException` partway through the run
(right after baringo and bomet are found, before bungoma) and aborts the
whole PDF — `No data extracted from any PDFs!`, not even a partial CSV.
This is a new bug class for Phase 4e: every prior bad result (2017_18/03,
2019_20/03) still produced 672-728 rows landing as `'unknown'`/`None`; this
is the first PDF where the pipeline produces literally nothing. Root cause
traced one level below pdfplumber into raw pdfminer: `PSSyntaxError:
Invalid dictionary construct: [/'ActualText', b'\xfe\xff', /b')', 42,
/b'D']`, a malformed `/ActualText` marked-content dictionary in the page's
own content stream — genuine source-file corruption, not an
extraction-logic bug. A full-document per-page scan (`for page in
pdf.pages: page.chars`) found 4 such crash pages total: index 38 (1-based
p39, sitting between Bomet's O&M-expenditure page and what would be
Bomet's own department-table page — this crash is what's actually eating
Bomet's table), index 168 (1-based p169, in Makueni's section), and index
285/321 (1-based p286/322, Tana River's and Vihiga's sections
respectively) — all 4 land inside or immediately adjacent to a
department-table page, though with only 4 data points that could be
coincidence. Two distinct pdfminer error signatures across the 4 pages:
the first two throw `PSSyntaxError`-wrapped `PdfminerException`s on the
`/ActualText` dictionary; the other two instead throw `PdfminerException:
'int' object is not iterable`, a different internal failure — possibly two
separate corruption mechanisms, not one. `process_multiple_pdfs()`'s
`try/except` wraps the entire per-PDF call, not a per-page one, so the
first crash (page 39) takes down the rest of the document with it — no fix
attempted, per Phase 4e's survey-first-fix-later design; a real fix would
need a per-page try/except to skip just the corrupted pages rather than
abandoning the whole PDF. Found 2026-09-24; not fixed — see Bug Tracker
above.

**2020_21/02 (twenty-first PDF surveyed) — 47/47 counties, zero
misattribution, zero pipeline bugs:**

`extract_departments.py --year 2020_21 --quarter 02` ran cleanly, no crash
(~40s, 400 pages), notable in contrast to /01's mid-run `PdfminerException`
abort covered above. `Counties: 47`, 677 records, 443 departments. County
record counts range 9 (laikipia) to 25 (kilifi) with no bimodal/doubled-
count signature anywhere in the distribution, confirming no fill-forward
misattribution slipped through silently. Two benign `WARNING - No match for
county name: where  the` lines appear (pages following baringo and
laikipia) — the same class of finding as 2018_19/01's "Kshs" false
candidate: a caption-window match grabbed a stray phrase as a candidate
county name and the fuzzy-match-against-the-47-official-counties safeguard
correctly rejected it before it could cause harm. 58 "new (unexplained)"
validation issues surfaced (turkana and west pokot dev-sum mismatches, plus
three kilifi rec-ratio mismatches shown in the log; the remainder truncated
by the existing 5-line warning cap) — not investigated, folded into the
existing per-era backlog item per design. Found 2026-09-24; nothing to fix
— see Bug Tracker above.

**2020_21/04 (twenty-second PDF surveyed) — 47/47 counties present, but two
independent, fully root-caused new-instance bugs (a second confirmed
occurrence of 2018_19/03's spurious 12-column bug on embu, and a second
confirmed occurrence of 2016_17/04's Busia page-split bug on bungoma), the
latter losing nearly half a county's departments with zero warning of any
kind:**

`extract_departments.py --year 2020_21 --quarter 04` ran cleanly, no crash
(~400 pages), completing the 2020_21 range (Q3 already covered by the
Phase 1 baseline). `Counties: 47`, 671 records, 430 departments. County
record counts range from bungoma's **6** (the bug below — every other
county falls in the normal 10-25 band, topping out at kilifi's 25) up to
kilifi. Unlike kisii's original 12-column instance, embu's county label
survives its version of the bug intact (both of embu's two unmerged tables
still land under `county == 'embu'`, just as separate batches rather than
one 16-row table) — but the same fixed-index column-read corruption hits
`absorption_rate_rec`/`absorption_rate_dev` for all 11 departments on
embu's first table (page 89), and the same 11-column-equality check in
`is_continuation_table()` blocks the merge to page 90's table, exactly
reproducing kisii's mechanism in a different PDF. A second, independent
bug hits bungoma much harder: its table splits across a page boundary the
same way Busia's did in 2016_17/04, except here the surviving fragment
already contains 6 real departments (so bungoma isn't wiped out, just
truncated) while the other 7 departments *and* the table's own Total row
sit in a headerless continuation page that never gets recognized as a
department-table candidate at all — see the three new Bug Tracker entries
above for full detail. The bungoma loss produces no validation warning
whatsoever (the Total row it would be checked against is on the dropped
page), making it more silent than the embu case, which at least produces a
— if misleading — warning: all 5 of this run's logged "new (unexplained)"
issues (embu's total-row sums) are a false positive caused by validating
page 90's 5 local rows against the already-merged-in-the-source-PDF
county-wide Total row, not a real source-document discrepancy — manually
re-summing all 16 of embu's rows (across both un-merged tables) reconciles
exactly with the reported Total in every flagged field. The remaining 24
"new (unexplained)" issues (16 absorption-rate, 6 expenditure-ratio, 2
other total-row mismatches beyond embu's 5) were not investigated further,
folded into the existing per-era backlog per design — though it's worth
flagging that embu's own corrupted `absorption_rate_rec`/`dev` values are
silently *not* among them: `validate_department_data()`'s absorption-rate
check only fires when `reported_rate` is truthy, and the corrupted cells
read as `NaN`/`None` either way the comparison short-circuits to
no-issue-raised — the same "worse than a flagged mismatch, it's invisible"
property already noted for kisii's version of this bug. Found 2026-09-24;
not fixed — see Bug Tracker above.

**2021_22/01 (twenty-third PDF surveyed, opening the 2021_22 era — zero
PDFs from this year sampled by either Phase 3 or Phase 4 before now) —
47/47 counties, zero misattribution, but a third confirmed occurrence of
the Busia/bungoma page-split bug, this time on kakamega:**

`extract_departments.py --year 2021_22 --quarter 01` ran cleanly, no
crash (~400 pages). `Counties: 47`, 683 records, 452 departments. Step 1
found 63 raw tables, all 16 real two-page continuations merged correctly
(`Merged continuation: ... Table2 complete: True` for every pair) — the
sequential county-heading detection and caption fallback both worked
without needing any new pattern this era. County record counts range from
kakamega's **7** (the bug — see new Bug Tracker entry above) up to the
mid-20s; laikipia (10), siaya (11), and samburu (11) are also on the low
end but not implausibly so and weren't investigated further. 30 new
(unexplained) validation issues surfaced (3 absorption-rate, 25
expenditure-ratio, 2 total-row); one was spot-checked (garissa's
Agriculture/Livestock/Cooperative department, `expenditure_rec=171.10`
against `exchequer_rec=17.10` — a near-exact 10x digit mismatch) and looks
like the same class of single-digit source-document transcription error
already flagged for Laikipia in the 4d addendum, not a pipeline bug — not
confirmed via page-image rendering, so not added to
`KNOWN_SOURCE_ISSUES.csv`. Also spot-checked garissa's own
"Agriculture, Livestock &, Cooperative" department name, which reads
exactly that way (stray comma, no missing word) directly in
`page.extract_tables()` output on page 84 — confirmed as the source
PDF's own text, not an extraction artifact. Found 2026-09-24; kakamega
bug not fixed — see Bug Tracker above.

**2021_22/03 (twenty-fifth PDF surveyed) — 45/47 counties, two brand new
silent-drop failure classes plus a third confirmed recurrence of the
spurious-extra-column bug:**

`extract_departments.py --year 2021_22 --quarter 03` ran cleanly, no
crash (~480 pages). `Counties: 45`, 647 records, 419 departments. Step 1
found 69 raw tables, 24 real two-page continuations merged correctly
(69-24=45 final tables, matching the 45 counties detected) —
sequential county-heading detection worked throughout, no caption
fallback needed.

The 2 missing counties are Uasin Gishu and West Pokot, both genuinely
present in the source with well-formed department tables, both with
their section headings correctly detected (`current_county` set right,
so zero fill-forward misattribution onto neighboring counties) but
their tables rejected in place by `is_department_table_header()` for
two independent, brand new reasons:
- **Uasin Gishu (page 440, confirmed via `page.extract_tables()`)**: a
  complete, 20-department, 11-column table with a genuine TOTAL row
  (`7,103.02`/`6,110.64`/`4,536.42`/`1,004.30`/`4,307.33`/`1,287.64`/
  `1,805.02`/`128.2`/`60.6`/`21.1`) — but the source PDF genuinely never
  prints a Rec/Dev subheader row for this table at all. Confirmed via
  word-level extraction (`page.extract_words()`): after the units header
  row (`top=73.4`), the very next line (`top=85.6`) is already real data
  ("Office of the Governor"), with zero "Rec"/"Dev" text anywhere on the
  page. `has_recurrent_development_structure()` requires "rec" and "dev"
  each to appear ≥3 times across the first 4 rows to confirm the
  Rec/Dev column structure; since the label row simply doesn't exist
  here, that count is 0, and the table is rejected outright despite
  passing the column-count check and containing genuinely paired Rec/Dev
  data (visible from row values, e.g. ICT and E-Government:
  `'68.75', '47.67'` — a real, non-dash Dev figure).
- **West Pokot (pages 470-471, confirmed via `page.extract_tables()`)**:
  15 columns instead of the expected 9-13 range — its subheader row
  reads `[None, 'Rec', 'Dev', 'Rec', None, 'Dev', 'Rec', None, 'Dev',
  'Rec', None, 'Dev', 'Rec', None, 'Dev']`, a genuine 3-way split per
  metric pair instead of the usual 2-way Rec/Dev split, so
  `is_department_table_header()`'s column-count validation
  (`expected_col_count_range = (9, 13)`) rejects it before the Rec/Dev
  check is even reached.

Both failures are a new silent-drop shape distinct from every prior
Phase 4e bug class: not a caption-attribution miss (the heading is
found correctly) and not a page-split (the table isn't split across
pages) — the table is simply present, attributed, and rejected in
place by the header-shape check itself. Neither produces a validation
warning of any kind, since neither a department table nor a total row
is ever registered for either county.

Separately (not a new class, but a third confirmed recurrence):
**mandera**'s table (page 253, single page, no continuation needed) has
a spurious extra `None` column inserted specifically inside the
Exchequer Issues Rec/Dev pair — its subheader row reads `[None, 'Rec',
'Dev', 'Rec', None, 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev']`
(12 columns, passing the 9-13 column-count check). Because
`process_department_table()` reads columns by fixed index
(`row[1]`...`row[10]`), the spurious `None` at index 4 shifts every
field from `exchequer_dev` onward by one column — confirmed via direct
raw-table inspection, e.g. Agriculture and livestock's real
`expenditure_dev` value (`174.88`, at index 5) gets read into the
`expenditure_rec` slot instead, cascading through
`expenditure_dev`/both ratio fields/`absorption_rate_rec` for all 12 of
mandera's departments. This is the third confirmed instance of the
spurious-extra-column bug class (after kisii's trailing 12th column in
2018_19/03 and embu's in 2020_21/04), but the first where the spurious
column sits inside a Rec/Dev pair rather than trailing the table, and
the first that corrupts values without also blocking a continuation
merge (mandera's table fits on one page, so nothing is dropped, only
silently wrong). Accounts for 36 of this run's 137 new (unexplained)
validation issues (12 mandera departments × 3 fields each).

The remaining new issues are dominated by makueni's 6 total-row sum
mismatches — every one of the 6 additive fields (`budget_rec/dev`,
`exchequer_rec/dev`, `expenditure_rec/dev`) undercounts the reported
total by a consistent ~4-15% (e.g. `budget_dev`: departments sum 3535.8
vs reported 4271.4) — the same shape as every other total-row mismatch
already established as a genuine source-document arithmetic error in
prior Phase 4e surveys, not dug into further per the survey's
lightweight bar ("no deep root-causing unless a pattern repeats").
Found 2026-09-24; none of the three findings above fixed — see Phase 4e
below (Not yet done).

**2021_22/02 (twenty-fourth PDF surveyed) — the best possible Phase 4e
result: 47/47 counties, zero misattribution, zero duplicates, zero
pipeline bugs of any kind:**

`extract_departments.py --year 2021_22 --quarter 02` ran cleanly, no
crash (~450 pages). `Counties: 47`, 689 records, 442 departments. Step 1
found 67 raw tables, all 20 real two-page continuations merged correctly
(`Merged continuation: ... Table2 complete: True` for every pair, 67-20=47
final tables, matching exactly) — sequential county-heading detection
worked throughout with no caption-fallback cases logged. Per-county record
counts range from laikipia's 10 up to isiolo's 25, with the identical three
counties on the low end as /01 (laikipia 10, siaya 11, samburu 11) —
reassuring structural consistency across quarters rather than a bug
signature, and kakamega (12 records here) shows no recurrence of /01's
Busia-page-split bug. 52 new (unexplained) validation issues surfaced (2
absorption-rate, 45 expenditure-ratio, 5 total-row) — unusually high count,
but investigated deeper than the survey minimum specifically because the
volume looked suspicious, and all trace to genuine source-document data
quality problems, confirmed directly against raw `page.extract_tables()`
output, not pipeline bugs:
- **nairobi city (16 of the 45 ratio mismatches)**: its own printed
  "Exchequer Issues" column is byte-for-byte identical to its own
  "Expenditure" column for 15 of 17 departments (e.g. County Public
  Service Board: both read exactly `20.76`; Office of Governor & Deputy
  Governor: both read exactly `1,852.10`) — confirmed on page 290's raw
  table, not a column-mapping artifact on our side. This forces our
  correctly-computed ratio to 100% while the source's own printed ratio
  column (computed some other way) shows the real varied values.
- **wajir (15 of the 45 ratio mismatches)**: its own "Expenditure to
  Exchequer Issues (%)" column is actually computed against Budget
  Allocation, not Exchequer Issues, across every department — confirmed
  arithmetically (e.g. County Executive: `255.51 / 522.49 = 48.9%`,
  matching the source's printed 48.9% exactly, while `255.51 / 277.92 =
  91.9%` is the value the column's own header promises and what our tool
  correctly calculates) and cross-checked on County Assembly
  (`464.21 / 853.34 = 54.4%`, again matching). A genuine source-document
  column-formula error, not an extraction bug.
- **kiambu's Administration & Public Service `exchequer_dev`**: prints as
  `3,756.24` directly in the raw table (page 156) against a `budget_dev`
  of only `31.00` and `expenditure_dev` of `3.76` — even the source's own
  printed ratio (100%) is inconsistent with its own printed exchequer_dev,
  confirming this specific cell is a genuine source transcription error
  (likely a stray digit), not an artifact of our extraction.
- **garissa's `expenditure_rec` sum mismatch** (departments sum 2515.4 vs
  reported total 2927.2, off by ~411.8): County Assembly's own
  `expenditure_rec` cell is genuinely blank in the source (confirmed on
  page 101's raw table — `['County Assembly', '939', '65', '411.84',
  '15.16', '', '', '100.0', '100', '43.9', '23.3']`) while its ratio
  (100.0%) and absorption (43.9%) columns are still populated as if
  expenditure equaled exchequer (`411.84`) — the missing ~411.8 fully
  reconciles the gap. `clean_numeric()` correctly returns NaN for the
  blank cell; this is the source's own omission, not ours.

None of these four are added to `KNOWN_SOURCE_ISSUES.csv` (not confirmed
via page-image rendering, per that file's stricter bar), but all four are
confirmed via direct raw-table inspection rather than left as unexplained
warnings. Trans Nzoia again triggers the plain-Kshs. (not Kshs. Million)
unit-scale detection from 4b, confirming that fix still generalizes.
Found 2026-09-24; nothing to fix — this PDF needed no code changes to hit
47/47.

2021_22/03 and 2021_22/04 (twenty-fifth and twenty-sixth PDFs surveyed)
complete the 2021_22 era — see the top-of-file summary paragraph and the
Bug Tracker's Open list for their full findings (two brand new silent-drop
failure classes plus a third spurious-extra-column recurrence on /03; the
third and fourth spurious-extra-column recurrences plus a new
`clean_numeric()` double-comma parsing gap on /04). No dedicated body
entry was written for /04 at the time (a process gap, not a finding gap —
everything it found is already captured above and in the Bug Tracker).

**2022_23/02 (twenty-seventh PDF surveyed, opening the 2022_23 era beyond
the already-pinned Q1 baseline) — 47/47 counties, zero misattribution,
zero duplicate county entries, but finds a brand new merge-architecture
gap plus a second confirmed instance of the double-comma `clean_numeric()`
typo:**

`extract_departments.py --year 2022_23 --quarter 02` ran cleanly (598
pages, no crash). `Counties: 47`, 678 records, 442 departments. Step 1
found 79 raw tables; 31 continuation pairs merged (30 with `Table2
complete: True`, 1 — tharaka nithi's 512+513 pair — with `Table2 complete:
False`, since its own Total row lives on the next page instead), giving 48
final tables for 47 counties. That extra table is the first sign of the
new bug below, not a duplicate-county artifact: both of tharaka nithi's
entries carry the correct county label, and the county-level record count
(15) reflects only the successfully-merged fragment.

Full detail on both new findings is in the Bug Tracker's Open list above
(search "2022_23/02"): a genuine 3-page department-table continuation
(tharaka nithi, pages 512-514) exposes both `_merge_consecutive_continuations()`'s
pairwise-only merge design and a third confirmed occurrence of 2018_19/03's
`find_data_start_row()` "dev"-substring bug, this time erasing an entire
department ("Livestock, Veterinary and Fisheries Development") with zero
validation warning rather than just misaligning a start row; and migori's
own TOTAL row carries a second confirmed instance of 2021_22/04's
double-comma `clean_numeric()` typo (`'7,027,54'` for `'7,027.54'`), this
time in a TOTAL row instead of a department row, producing a ~100x-inflated
reported total.

The remaining 12 new (unexplained) validation issues — meru's single
exchequer_rec mismatch and narok's three chained budget/exchequer
mismatches (~776, ~80, and ~365 short respectively, each field undercounted
by a different amount with no shift-like signature connecting them, ruling
out an obvious pipeline explanation) plus 8 more not individually inspected
— fit the already-established genuine-source-arithmetic-error pattern per
the survey's lightweight bar. Found 2026-09-24; neither new finding fixed
— see Bug Tracker above.

**2022_23/03 (twenty-eighth PDF surveyed):** `extract_departments.py
--year 2022_23 --quarter 03` ran cleanly, 46/47 counties, 681 records,
zero misattribution. The one loss, Turkana, is a fourth cross-era
recurrence of the 13-column-exclusion bug (first seen 2014_15/03, then
2015_16/03 and 2017_18/04) — full detail in the Bug Tracker's Open list
above (search "2022_23/03").

The run logged 42 new (unexplained) validation issues, all individually
inspected this pass since the volume was high enough to warrant it (3
absorption mismatches, 22 ratio mismatches, 17 total-row mismatches). Two
are pipeline bugs, both already-tracked bug classes recurring rather than
new ones — see the Bug Tracker above for full detail: homa bay's table
hits the worst instance yet of 2018_19/03's `find_data_start_row()`
"dev"-substring bug, dropping two consecutive "Development"-named
departments in a row for the first time (accounting for 5 of homa bay's
6 total-row mismatches; the 6th is a compound case also involving a
genuine source transcription error).

The rest are genuine source-document data-quality issues, not pipeline
defects. Taita taveta's 19 expenditure-ratio mismatches are a third
confirmed instance of the Exchequer-Issues-duplicated-as-Expenditure
column bug (first seen nairobi city, 2021_22/02) — every department's
own printed "Expenditure to Exchequer Issues (%)" column is computed
against a duplicate of the Exchequer Issues column rather than actual
Expenditure. Lamu's 3 Rec-column total-row mismatches are a newly-observed
source defect: the PDF's own printed Total row is missing leading digit
groups relative to its own department rows, confirmed by hand-summing
the department rows (which match the pipeline's own computed sums almost
exactly) while the Dev-column totals print correctly. Uasin gishu's 6
total-row mismatches trace to a page-specific pdfplumber cell-merging
glitch on the TOTAL row itself (page 563) — its department-name cell
fuses with the prior department's name and every numeric cell is garbled
with doubled periods and stray digits, confirmed via direct raw-table
inspection. The remaining 2 issues (kiambu's `expenditure_rec` total-row
mismatch, siaya's `exchequer_rec` total-row mismatch) were not
individually inspected, per the survey's lightweight bar. Found
2026-09-25; the two pipeline-bug findings not fixed — see Bug Tracker
above.

**2023_24/02 (thirty-first PDF surveyed):** 46/47 counties, 684 records,
463 departments. The one missing county (Nairobi) and one badly corrupted
county (isiolo) are both brand-new/recurring pipeline bugs, not source
issues — full detail in the Bug Tracker above. Nairobi's own table (page
421) is a new escalation of the spurious-extra-column family: two
independent phantom columns plus a trailing empty one push it to 14
columns, past even the already-known 13-column-exclusion window, so the
table is rejected outright before any header check runs and the county is
lost with zero validation warning. Isiolo is a second confirmed instance
of 2023_24/01's blocked-merge sub-variant (both continuation fragments
carry the identical spurious column, so `is_continuation_table()` refuses
to merge them), now confirmed recurring across consecutive quarters of the
same report era (nairobi city in Q1, isiolo in Q2); the resulting
fixed-index shift accounts for 28 of this run's 81 new issues by itself
(5 total-row + 23 department-level ratio/absorption mismatches), confirmed
by hand-summing the shifted fields on isiolo's own rows. The rest fit the
already-established genuine-source-arithmetic-error pattern and weren't
individually inspected, per the survey's lightweight bar: bungoma's
6-field total-row mismatch is a plausible continuation of its own
recurring per-county source-issue history (2018_19/04, 2019_20/03,
2019_20/04 all showed bungoma total-row mismatches on similar fields),
plus single-to-few-field total-row mismatches on homa bay, kakamega,
kisumu, and machakos, and single-to-few-department ratio/absorption
mismatches on baringo, homa bay, kajiado, kwale, machakos, nyeri, tana
river, turkana, and wajir. Found 2026-09-25; neither pipeline-bug finding
fixed — see Bug Tracker above.

**2023_24/03 (thirty-second PDF surveyed):** 46/47 counties, 703 records,
501 departments. The one missing county (taita taveta) is a brand-new
escalation of the page-specific pdfplumber cell-merging glitch family —
full detail in the Bug Tracker above. A rendered image of the source page
confirms the table itself is clean and well-formed (13 departments, correct
Total row, no source-document defects), but `extract_tables()` glues 5 of
11 columns' worth of numeric data onto the department-name cell as a single
space-joined string on 12 of 13 rows, leaving those fields `None` and
producing zero valid department records for the county — worse than either
prior instance of this bug class (kilifi 2015_16/04 lost one field on all
departments but kept the county; uasin gishu 2022_23/03 confined the glitch
to its own TOTAL row), and silent, with no validation warning at all since
no rows survive to check against anything. The run's only other new
findings are 5 bungoma total-row mismatches (budget_rec/dev, exchequer_rec/
dev, expenditure_rec) — plausibly a continuation of bungoma's own recurring
per-county source-issue history already flagged in 2018_19/04, 2019_20/03,
2019_20/04, and 2023_24/02 — not individually inspected, per the survey's
lightweight bar. Found 2026-09-25; the pipeline-bug finding not fixed — see
Bug Tracker above.

**2023_24/04 (thirty-third PDF surveyed):** 46/47 counties, 701 records,
484 departments. The one missing county (nyandarua) is a second
cross-quarter recurrence of 2023_24/01's kakamega "9-column, missing
Expenditure-to-Exchequer ratio pair" `len(row) < 11` sub-variant —
nyandarua's own table (page 475) is confirmed genuinely 9 columns
(`Absorption rate (%)` follows `Expenditure` directly, with the whole
ratio pair absent from the source), so every row is silently dropped by
the hard-coded column-count floor, with the county's own heading detected
correctly (no misattribution). Two counties (kilifi, kajiado) reproduce
2022_23/04's already-established "orphaned-continuation-page-checked-
against-the-real-grand-total" shape of the merge-architecture gap:
kilifi's table genuinely spans three pages (204-206), with only 204+205
merging (30 rows) and page 206 left standalone; its single department
(County Division for the County Secretary) is then checked, via
`validate_totals()`, against page 206's own Total row — which is actually
the TRUE 29-department grand total — producing a spurious near-total-zero
false alarm across most fields even though all 29 of kilifi's departments
extract correctly and are present in the output (confirmed via direct CSV
inspection). Kajiado's two-page table (160-161) never merges at all —
page 160 carries a spurious 12th column (a new confirmed instance of the
spurious-extra-column bug family, splitting the Absorption Rec/Dev pair
and leaving `absorption_rate_dev` blank on its own 7 departments) that
breaks the continuation-merge trigger — so `validate_totals()` compares
page 161's own 9 departments (10 minus one, "Lands, Physical Planning and
Urban Development," genuinely dropped near the page transition) against
page 161's Total row, which is likewise the true grand total for both
pages, again producing spurious high-severity mismatches on top of the
one real, narrow data loss. The remaining new findings are all confirmed
genuine source-document defects, independently verified via raw-table
inspection to rule out a pipeline cause: machakos's Office of the
Governor row has a literal, undecimaled `'732,271'` typo in its own
`expenditure_dev` cell (vs. every sibling cell's two-decimal formatting),
single-handedly explaining both the county's `expenditure_dev` total-row
mismatch and its two absurd (~3.7-3.9 million %) ratio mismatches;
busia's own printed ratio columns repeat the identical value in both
`Expenditure to Exchequer Issues (%)` and `Absorption Rate (%)` for most
departments (e.g. Agriculture: both '35.4', despite a true expenditure/
exchequer ratio of ~74.6%), a newly-observed but confirmed source-side
duplication distinct from the existing Exchequer-Issues-duplicated-as-
Expenditure bug; and turkana, nairobi city, and makueni each show a
clean, fully-verified one-row-ahead misalignment in their own printed
ratio columns (department N's raw "reported" ratio cell is byte-for-byte
department N+1's true, independently-calculated ratio, chained down 8-14
consecutive rows per county) — confirmed via direct raw-table inspection
to be present in the source PDF's own cells (not a pdfplumber artifact),
recurring identically across three counties in this one PDF, plausibly a
shared spreadsheet-template error at the source rather than three
independent coincidences. Found 2026-09-25; no new Bug Tracker entries
needed — every finding is either a recurrence of an already-cataloged
pipeline-bug family or a confirmed genuine source-document defect.

**2024_25/02 (thirty-fourth PDF surveyed, opening the 2024_25 range beyond
the already-pinned Q1 baseline):** 46/47 counties, 706 records, 490
departments. The one missing county (west pokot) is a third cross-PDF
confirmed instance of the 9-column "missing Expenditure-to-Exchequer-Issues
ratio pair" `len(row) < 11` sub-variant (after kakamega 2023_24/01 and
nyandarua 2023_24/04) — west pokot's table spans two pages (729-730), both
independently genuine 9-column tables (`Budget`/`Exchequer`/`Expenditure`/
`Absorption` pairs only, no ratio pair printed anywhere in the source), so
every row on both pages is silently dropped by the hard-coded 11-column
floor, with the county's own heading detected correctly (no
misattribution). Marsabit's near-total-zero total-row mismatches (5 of 6
additive fields off by 100x or more) are a further confirmed instance of
the blocked-merge spurious-column shape first seen nairobi city 2023_24/01
and isiolo 2023_24/02: marsabit's table spans pages 402-403, both
independently 12 columns with a phantom `None` inside the Exchequer
Received Rec/Dev pair (subheader `[None, 'Rec', 'Dev', 'Rec', None, 'Dev',
'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev']`), blocking the merge outright;
page 403's lone orphaned department ("Office of the County Secretary",
budget_rec 10.50) is then checked via `validate_totals()` against page
403's own Total row, which is actually the true 21-department grand total
(5,962.71) — confirmed by hand, dept-sum-reported values match this single
department's own fields exactly. Nairobi city and nakuru both hit a new
column-position variant of the same spurious-extra-column family: their
first continuation page (486, 502 respectively) is 12 columns with the
phantom `None` inside the **Absorption rate** Rec/Dev pair instead
(subheader `[None, 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev', 'Rec', 'Dev',
'Rec', None, 'Dev']` — the same position first seen splitting kajiado's
Absorption pair in 2023_24/04, but this is the first time it's severe
enough to block a continuation merge rather than just blank one field), and
each county's second page (487, 503) is a clean 11-column table carrying
the rest of the departments plus the real grand Total — so both counties'
department sums (checked only against their own second-page fragment)
undercount the true whole-table total by the value of every department
left on the blocked-off first page, the same orphaned-continuation shape as
marsabit above, now confirmed hitting two counties simultaneously in one
PDF for the first time. Bungoma and kisumu both reproduce 2018_19/03's
`find_data_start_row()` "dev"-substring bug (bungoma's own first data row,
"Agriculture, Livestock, Fisheries and Co-operative **Development**", and
kisumu's own first data row, "Physical Planning, Lands, Housing and Urban
**Development**", are both silently skipped as false-positive header rows
because their names merely contain "dev") — confirmed by hand-summing:
bungoma's dept-sum shortfall across all 6 additive fields exactly equals
the dropped Agriculture row's own values, and kisumu's flagged budget_dev
shortfall (943.3 of the reported gap) matches the dropped Physical
Planning row's own budget_dev value. The rest (kajiado, kwale single-field
total-row mismatches; busia, elgeyo marakwet, kajiado, kakamega, kisumu,
kitui, makueni, nyeri, trans nzoia, wajir ratio/absorption mismatches) fit
the already-established genuine-source-arithmetic-error pattern and
weren't dug into further per the survey's lightweight bar. Found
2026-09-25; no new Bug Tracker entries needed — every finding is a
recurrence of an already-cataloged pipeline-bug family, including one new
column-position variant of the spurious-extra-column family (Absorption
pair, severe enough to block a merge) worth flagging as a distinct
sub-variant going forward.

**2024_25/03 (thirty-fifth and final PDF surveyed, completing the 2024_25
range and closing Phase 4e's scope survey):** 44/47 counties, 674 records,
461 departments. The three missing counties split into two distinct
causes. Kajiado and taita taveta are a new instance of the already-cataloged
header-substring-fragility bug (Bug Tracker, "Marsabit-style header text
with an inserted word"): both counties' own department-table headers
replace the standard "Exchequer Issues" wording with "Exchequer Received,"
(confirmed on kajiado's own page 181-182 table and taita taveta's own page
583 table) and either drop the word "to" from "Expenditure to Exchequer
Issues (%)" (taita taveta's cell reads "Expenditure\nExchequer\n(%)") or
drop "Exchequer Issues" from that cell entirely (kajiado's reads bare
"Expenditure\nto (%)") — together knocking `is_department_table_header()`'s
exact-pattern count down to 4/6, one short of the 5/6 threshold, so both
tables are silently skipped even though both are otherwise well-formed,
standard 11-column tables with clean, extractable data (confirmed via
direct `find_tables()` inspection). Nandi is a different, genuine
source-format variant: its own department table (pages 487-488) is printed
with only 7 columns — Department, Budget Allocation, Exchequer Issues, and
Expenditure-to-Exchequer-Issues ratio, with the Expenditure and
Absorption-rate column pairs entirely absent from the source — so it fails
the column-count floor (9-13) outright rather than the pattern check; this
looks like a genuine data-availability gap in the county's own submission
for the quarter, not an extraction defect. Also found: bomet's entire
county is silently scaled down by an incorrect ×1,000,000 factor — its own
header genuinely reads "Budget Allocation (Kshs.)" / "Expenditure (Kshs.)"
(plain shillings, confirmed on page 61), triggering the existing
plain-Kshs auto-scaling logic, but the actual printed cell values (e.g. the
Total row's own expenditure_rec, "3,863.52") are themselves already in
millions, not literal shillings — the inverse of the unit-labeling defect
Phase 4b fixed. Every field for the county comes out three orders of
magnitude too small (e.g. Administration and Public Service's
expenditure_rec reads 0.001403 instead of ~1.4), though the internal ratios
(absorption_rate, etc.) stay self-consistent since every field is scaled
uniformly, so the bug doesn't surface as an arithmetic mismatch within the
county — it's only visible because `validate_totals()`'s 2%-relative-
tolerance check independently caught a genuine ~6.4% total-row discrepancy
underneath the scaling (departments sum to 3,617.7 raw vs. the Total row's
own 3,863.52), which is what actually produced the "bomet: expenditure_rec
sum mismatch" warning; that warning's own message is misleadingly rendered
as "(departments sum: 0.0, reported total: 0.0)" since its `.1f` formatting
rounds both scaled-down quantities to zero, hiding that a real relative
mismatch exists underneath — a cosmetic logging gap, not a correctness bug
in the check itself. Bungoma's 4 new total-row mismatches (budget_rec/dev,
exchequer_rec/dev, each off by ~3.6-6.4%) are a further recurrence of the
already-open per-county bungoma issue, already flagged in 2018_19/04,
2019_20/03-04, 2023_24/02, and 2023_24/04. The rest of the run's 62 new
issues (30 absorption-rate, 12 expenditure-ratio, and the remaining ~15
total-row mismatches) weren't individually inspected, per the survey's
lightweight bar. Found 2026-09-25; three new Bug Tracker entries added
below (kajiado/taita-taveta header wording, nandi's reduced column set,
bomet's inverted unit-mislabel) — none fixed, per Phase 4e's scope-only
mandate.

**Phase 4e survey complete.** All 35 scoped-in PDFs have now been surveyed
— every quarter from 2014_15 through 2024_25/03, i.e. the full corpus back
to the earliest available report, plus 2017_18/02 confirmed to have no
county PDF at all (national-only). Next: triage the accumulated Bug
Tracker "Open" list into what actually gets fixed vs. documented as a known
per-county source issue, before starting Phase 5 (validation baseline &
documentation).

### Phase 5 — Validation baseline & documentation
- Document a validation baseline (expected record counts per year, known
  caveats, tolerance thresholds) similar to OSR's validation docs
- Fix README's incorrect setup/cwd instructions
- Keep this file (TODO.md) current as work progresses — the whole reason
  this rewrite happened is that the previous version had gone stale

### Phase 6 — Commit
Phase 1 landed in `ae945ca`, Phase 2 in `a333f17`, Phase 3 diagnosis in
`a329956`, and the 2014_15 scope fix + bug tracker in `2341e48`. Phase 4a
(whitespace/hyphen header-matching fix, regression tripwire) landed in
`9176ad8` — verified against the fast suite (45/45) and all 3 regression
baselines (47/677, 45/651, 47/728) immediately before committing.

---

## TDD Test Plan (Tests 2–6, implemented 2026-09-17)

All 5 tests now live in `test_department_data_structure.py` — 12/12 passing
(11 in the fast `not integration` run, 1 integration test against the real
PDF, 100s).

### ✅ Test 2: `test_department_data_structure()`
Validates the 14-column structure against `test_department_data.csv` as
ground truth: department names present and non-contaminated (no literal
"Department" header leaking through, no blank/whitespace-only names),
Rec/Dev pairing present for every metric, numeric dtypes on all data
columns.

### ✅ Test 3: `test_column_mapping()`
Verifies the exact expected column list, plus range checks. Deviated from
this section's original "0–200%" absorption-rate spec: Phase 1 root-caused
confirmed-genuine values as high as 5785.4% (see `KNOWN_SOURCE_ISSUES.csv`),
so a hard 200% cap would fail against data already confirmed correct.
Implemented as "positive, no upper cap" instead, plus a finite/non-negative
check on expenditure-to-exchequer ratios.
```python
expected_columns = [
    'county', 'year', 'quarter', 'department',
    'budget_rec', 'budget_dev', 'exchequer_rec', 'exchequer_dev',
    'expenditure_rec', 'expenditure_dev', 'expenditure_to_exchequer_rec',
    'expenditure_to_exchequer_dev', 'absorption_rate_rec', 'absorption_rate_dev'
]
```

### ✅ Test 4: `test_dual_validation()`
Two tests: `test_dual_validation_baringo_county_assembly_example` reproduces
this section's own literal worked example (budget_rec=687.93,
expenditure_rec=459.45 → absorption ≈ 66.8%; exchequer_rec=475.72 → ratio
≈ 96.6%) and confirms `validate_department_data()` reports zero mismatches
on it. `test_dual_validation_across_real_data` runs the same validation
across the full real 677-record dataset and asserts `new_issue_count == 0`
— every mismatch present is already accounted for in
`KNOWN_SOURCE_ISSUES.csv`.

### ✅ Test 5: `test_multi_row_department_merging()`
Parametrized regression test using 6 real hyphen-corrupted department names
pulled from this corpus (not invented), e.g. `"Lands, Housing & Urban
Devel- Opment"` → `"Lands, Housing & Urban Development"`, confirming
`clean_department_name()`'s dehyphenation fix (see Current Status above).
Plus a negative case confirming a genuine mid-word compound
("Co-Operative") survives unchanged.

### ✅ Test 6: `test_integration_47_counties()`
`@pytest.mark.integration`, real PDF: runs `extract_all_departments()`
end-to-end, asserts 47 unique counties, the exact 14-column structure, and
≥8 departments per county (empirically verified minimum on this PDF is 9,
at laikipia). Passes in ~100s.

---

## Resolved

- **TDD Tests 2–6 implemented (2026-09-17)**: see TDD Test Plan above and
  `test_department_data_structure.py`. 12/12 passing.
- **`KNOWN_SOURCE_ISSUES.csv` wired into validation output (2026-09-17)**:
  see Current Status above. `validate_department_data()` now classifies
  mismatches as known/new; confirmed `64 known / 0 new` on the 2020_21 Q3
  baseline.
- **Department-name hyphenation corruption (2026-09-17)**: see Current
  Status above. Affected 177/678 records (26%); fixed via one regex in
  `clean_department_name()`; `test_department_data.csv` and
  `KNOWN_SOURCE_ISSUES.csv` regenerated/corrected.
- **Test suite converted to real pytest tests, dead code removed
  (2026-09-17)**: see Current Status above. `test_county_identification.py`
  deleted (verified dead code); `return True/False` patterns replaced with
  real `assert`s across `test_department_extraction.py` and
  `test_process_department_debug.py`; fixtures decoupled from the real PDF
  via new `conftest.py`/`pytest.ini`.
- **taita_taveta county-heading detection bug (2026-09-17)**: see Current
  Status above and Phase 1 item 6. Source PDF's own heading for section
  3.40 genuinely omits the word "County" ("Government of Taita Taveta"
  instead of "County Government of Taita Taveta"), so `detect_county_heading()`
  never matched it and the pages silently inherited the prior `siaya`
  state. Fixed by making "County" optional in the regex. Regression test
  added to `test_sequential_county.py`.
- **Nandi phantom-total-row bug (2026-09-16)**: `process_department_table`'s
  total-row skip check used an exact match (`in ['total', 'sub-total', '']`),
  which didn't catch "Grand Total" — so nandi's own total row was counted as
  a 14th department record, exactly doubling all 6 additive-field sums.
  Fixed via substring match (`'total' in department_name.lower()`).
  Confirmed: nandi now returns 13 records summing to 5022.01 against a
  reported Grand Total of 5022.02.
- **Turkana comma-as-decimal-point bug (2026-09-16)**: `clean_numeric()`
  blindly stripped all commas as thousands separators, corrupting cells
  where the source used a comma as a decimal point (`'48,75'` parsed as
  `4875` instead of `48.75`). Fixed via a regex heuristic: a comma followed
  by only 1-2 digits (no existing period) can only be a decimal point, since
  a genuine thousands separator always groups in exactly 3 digits. Confirmed
  genuinely printed that way in the source via `turkana_page.png`.
- **Validation tolerance design flaw (2026-09-16)**: see Phase 1 item 3 and
  Current Status above.
- **Every mismatch on the 2020_21 Q3 PDF root-caused (2026-09-16)**: see
  Current Status above and `KNOWN_SOURCE_ISSUES.csv`. Verification method:
  render the actual PDF page as an image (`page.to_image()`) and inspect it
  directly, independent of pdfplumber's extraction — arithmetic-consistency
  checks against `table_data` alone can't rule out a table-grid/extraction
  bug as the cause, only a genuinely independent look at the source page
  can.
- **Stale `nairobi` vs `nairobi_city` test reference (2026-09-16)**: the
  test's hardcoded county list didn't match `program.py`'s canonical naming.
  Fixed. (Note: this is only a test fix. The actual county-detection bug —
  taita_taveta/siaya — is still open; see Current Status and Phase 1 item 6.)
- **Numeric parsing (`clean_numeric`) malformed values (2026-09-16)**: see
  Phase 1 item 1.
- **Missing total-row validation (2026-09-16)**: see Phase 1 item 2.
- **cwd/path inconsistency across scripts and README (2026-09-16)**: see
  Phase 1 item 5.
- **Department extraction failure (2026-03-06)**: Root cause was a broken
  `merge_multirow_department_names()` method with faulty `is_numeric_row()`
  filtering. Removed; extraction now processes data rows directly. Result:
  676 records from 46 unique counties on the 2020_21 Q3 PDF (the 46-not-47
  count was noted at the time but not root-caused — now understood to be the
  taita_taveta/siaya detection bug above, not a separate issue).
- **Directory cleanup (2026-03-06)**: Removed 26 `potential_dept_page_*.csv`
  files and other junk; down to core scripts + test files.
