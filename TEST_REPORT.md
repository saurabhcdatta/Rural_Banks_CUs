# Test report: the master build, Version 2.0 developer version (14 December 2026)

This report starts with Version 2.0. The report on the 8–9 December developer version (Version 1.0 of the study) follows it, unchanged, from "Version 1.0 developer version" on.

## Version 2.0: in short

- **Every script of the 2.0 chain ran from start to finish** on a synthetic study folder whose panel starts in 2000, each script in a fresh R session, exactly as you'll run them. The final code had 316 checks PASS, 0 FAIL, 12 WARN. The WARNs are the same synthetic-data ones as before (file size, the synthetic bank file, the v1 distances), plus two that are meant to be there: the outcome codes aren't confirmed yet (L5-EX-01), and neither are the review points (L2-FR-09).
- **Every number with a known right answer came out exactly right**, the 2000s included:
  - the ten year-end counts 2000–2009 (10,316 … 7,554)
  - the 26,370 March and September rows before 2003 dropped
  - the 100 panel quarters (semiannual 2000–2002, quarterly from 2003)
  - the two Alaska split cases mapped as the rule says
  - and everything of Version 1.0: 474 = 467 + 7, the 463 (the 7 Oct list), 4,250, the 2010–2025 year ends, 27 = 4 + 22 + 1, and so on
- **The 2.0 code rebuilds Version 1.0 exactly.** With Version 1.0's window (three settings), the 2.0 code reproduced the 9 December build: all 14 tables row for row and column for column, and all 49 anchors. It only added new columns, tables and anchors.
- **The new tables were recomputed in Python, independently of the R code, from the world's raw files: 40 comparisons, 40 agree.** That covers:
  - every exit and its ending, the conversion and renumbering rules re-implemented
  - every difficulty episode and its status 3 and 5 years on
  - every bank flow of 81,588 county-years
  - population, LAUS, QCEW, BEA (Virginia's combined areas parsed again), SAIPE and FHFA for about 78,000–84,000 county-years each
  - the constructed potential members (every tract–office pair by brute force)
  - penetration and its flags for 188,110 credit-union-years
- **32 planted mistakes, 32 caught** (section V5). 12 of them are new for 2.0.
- **A second round found seven things to fix, and they're fixed** (section V6). That includes a merged county's poverty rate being taken from the wrong row when a file isn't in code order, and a LAUS or QCEW year in two files being counted twice.

## V1. How it was tested

**Where and how.** As before: a Linux sandbox with R 4.5.3 and the VM's packages; each script in its own fresh R session from `01_setup.R`; the test hook `ROOT_FOR_TESTING`.

**The 2.0 test world** (`make_world2.py`) is the Version 1.0 world (same seed, same 2026 numbers) taken back to 2000:

- **the panel**: 706,539 rows, 10,899 credit unions, 2000Q1–2026Q1, plus the 2026Q2 update
  - before 2003 credit unions under $50 million skip March and September; the larger ones file them (the universe must drop them)
  - the year-end counts are NCUA's published ones for 2000–2009
  - outcome codes as letters with no labels, reason codes with labels
- **the county codes of the 2000s**: a credit union in Clifton Forge city (51560) until 2001; one in Skagway-Hoonah-Angoon (02232) until the 2007 split, then Skagway; one in Wrangell-Petersburg (02280) that left before the split; bank offices with the same codes
- **FOICU files** from 2000Q2 (June and December before 2003) with TOM codes; **SOD files** from 2000, most offices with no coordinates before 2008, new banks in 2004, branch sales in 2006
- **every local-economy file in its published layout**:
  - the Census intercensal file
  - LAUS workbooks with title rows, a spacer column and footnotes
  - QCEW API slices with rows that must be left out (private only, "unknown county", one undisclosed value)
  - BEA zips with the Virginia combinations, Maui + Kalawao, footnotes, "(D)" and "(NA)"
  - SAIPE
  - FHFA with title rows and "." for missing
  - the two tract files, with Census's −666666666 for a few missing values

**Added after the first 2.0 run.** That run passed everything. A look at every column then found three that never varied in the test world (`became_type3`, `penetration`, `banks_leaving_institution_gone`): untested. So the world gained:

- 8 credit unions that become privately insured (charter type 3) instead of leaving
- reported potential members that vary, some missing, zero, under 100 or below the members
- a bank merger in 2012 (100 banks absorbed by existing banks) and 20 bank failures in 2016
- a SAIPE file in reverse order (Clifton Forge city before Alleghany County)
- an FHFA file with Clifton Forge city's rows before Alleghany County's

Each addition draws from its own random generator, so the rest of the world stayed the same. Every result below is from this final world. Of the 2.0 columns, only two stay constant in it: `scope_last` (no territory credit union exits in the world) and `code_confirmed` (all FALSE until you confirm `exit_codes.csv`).

## V2. The full 2.0 build

Two 2.0 builds were made of the final world:

- **`master_v2026Q2_b3`**, by `run_three.sh`: the first 2.0 build, after the v4.1 one. `14_diff.R` saw the window change (2010Q1 → 2000Q2) and said so next to the 12 anchors and 11 tables outside tolerance. It was published with `PUBLISH_DESPITE_DRIFT <- TRUE`, as for any deliberate change.
- **`master_v2026Q2_b4`**, by `run_final.sh` with the final code (after the fixes of V6). `14_diff.R` found "nothing moved, nothing new" and published it by itself. All 24 tables are md5-identical to `_b3`'s.

The final chain (2000Q2–2026Q2):

| script | PASS | WARN | FAIL | saved | time |
|---|---|---|---|---|---|
| 01_setup | 26 | 1 | 0 | yes | 0 s |
| 02_counties | 20 | 0 | 0 | yes | 1 s |
| 03_callreport | 85 | 0 | 0 | yes | 58 s |
| 04_sites | 43 | 0 | 0 | yes | 122 s |
| 05_banks | 14 | 2 | 0 | yes | 61 s |
| 06_access | 10 | 5 | 0 | yes | 165 s |
| 07_coverage | 47 | 2 | 0 | yes | 12 s |
| 08_census | 8 | 0 | 0 | yes | 1 s |
| 09_exits | 8 | 1 | 0 | yes | 17 s |
| 10_local_economy | 18 | 0 | 0 | yes | 45 s |
| 11_membership | 7 | 0 | 0 | yes | 71 s |
| 12_reconcile | 19 | 0 | 0 | yes | 22 s |
| 13_freeze | 8 | 1 | 0 | yes | 73 s |
| 14_diff | 3 | 0 | 0 | yes | 0 s |
| **all** | **316** | **12** | **0** | | about 11 min |

- `15_load_master.R` then loaded `master_v2026Q2_b4`:
  - all 24 tables matched their fingerprints
  - every gate passed: universe, the three sites locks (offices, ATMs, FOICU), geography, coverage (31 identities), exits (6,313 exits, no conversion among them), and the biggest check (the 463)
  - it listed the 116 review points
- The README's example queries (sections 5, 7 and 8) ran as written on the loaded build.
- **The 2000s in the log of 03:**
  - the universe drops 26,370 March and September rows of 4,692 credit unions
  - L2-CR-03 finds exactly the 100 quarters expected; L2-CR-05 finds no quarter off its neighbours
  - L5-YE-2000 … 2009 match NCUA's counts exactly
  - R03-24 shows the two split cases: CU 102938 reported 02232 for 24 quarters and is credited to 02230, the code it reported itself later; CU 92001 left in 2004, so it gets the larger successor, 02195
- **The sandbox's values of the 16 new anchors** (synthetic, so only their sizes mean anything):
  - 562 rural credit unions stopped operating (83.8% merged, 58 closed)
  - 744 rural first difficulty episodes (65.7% recovered within three years)
  - 501 bank entries and 4,679 bank exits in rural counties; 7 rural county-years losing their last bank
  - median rural penetration 0.145

## V3. Version 1.0 rebuilt by the 2.0 code

The same world was built three times: the 9 December code (v4.1, Version 1.0), the 2.0 code with Version 1.0's window, and the 2.0 code. `v1mode_sync.sh` sets the window by changing three lines: `first_year = 2010`, `SOD_FIRST_YEAR <- 2010`, `FOICU_FIRST_QUARTER <- "2010Q3"`.

`compare_v1_columns.R` then compared the v4.1 build (`master_v2026Q2`) with the 2.0-code build in Version 1.0's window (`master_v2026Q2_b2`):

- the same 14 tables, row for row and column for column, values and types: `cr` 374,221 rows × 86 columns, `cu` 7,801, `sites` 1,483,723, `bank_branches` 888,862, `tract_access` 1,334,928, and the rest
- all 49 anchors identical
- what 2.0 adds: 10 tables, 16 anchors, and new columns on `county` / `county_series` (the six ACS fields), `cr` (`members_pot_valid`, `penetration`, `members_per_fte`) and `cu` (`became_type3`, `renumbered_from`, the TOM columns)

"RESULT: every Version 1.0 table, column and anchor reproduced exactly." The v4.1 chain had 268 PASS, 11 WARN, 0 FAIL; the 2.0 code in Version 1.0's window had 0 FAIL too.

## V4. The new tables recomputed in Python

`export_v2_tables.R` writes the final build's 2.0 tables to CSV. `check_v2.py` recomputes them from the world's raw files: the Stata panel, the SOD zips, the LAUS workbooks, the BEA zips and the rest. It reads the R tables only to compare with them, with one exception. For the reach it takes the tract centres, adults and Fed distances, and the office points, from the build, then measures every distance and share itself. All 40 comparisons agree.

| table | compared | result |
|---|---|---|
| `cu_exits` | the same 6,313 exits; the ending of every one (4,433 healthy mergers, 956 distressed, 612 closed, 304 other or not recorded, 8 left the universe); the distress flag (519) | all agree |
| `cu` | the 241 charter-conversion predecessors and the 9 renumberings, found again with 03's rule | all agree |
| `cu_difficulty` | the same 16,020 episodes, start and end; the status 3 and 5 years on of every one | all agree |
| `bank_flows` | 81,588 county-years; banks, offices, entering (2,220), de novo (952), leaving (19,972), institution gone (1,514), opened, closed, changed hands (1,931) | 0 county-years differ |
| `county_year` | population (78,555 county-years), LAUS (83,707), QCEW jobs (83,707), BEA's four columns and the combined flag (78,550; 24 combined areas, 53 pieces, every one matched), SAIPE's three columns (78,513), FHFA's two (78,350) | 0 differ |
| | Alleghany County, 2000: its own SAIPE row, not Clifton Forge city's (which comes first in the file) | agrees |
| `cu_reach` | adults within the Fed distance and the shared adults, for the 4,173 credit unions whose offices reach a tract in the last period, every tract–office pair measured by brute force | 0 differ |
| `cu_membership` | 188,110 credit-union-years: `members_pot_valid` (8,015 not reported), penetration (median 0.145), the two flags (3,942 above 1) | 0 differ |

## V5. Planted mistakes: 32 of 32 caught

`fault_tests.py` plants one mistake at a time in the 2026Q1 world, runs the scripts it affects in a fresh session, and requires the expected FAIL, WARN or refusal in that session's log. F01–F19 are version 4's 20 mistakes, run again on the 2.0 code. F20–F30 and F22b are new for 2.0. Each runs on the final code:

| | mistake planted | caught by |
|---|---|---|
| F01a | universe.R edited to let type 3 in: 01 FAILS the edit; the second lock still refuses type 3 in 03 | `[FAIL] L1-IN-08`, `charter type 3 (privately insured) N`, `[PASS] L3-CR-00`, `[PASS] L4-CR-05` |
| F01b | the gate written but not applied (the September bug): apply_universe() skipped in 03 | `UNIVERSE VIOLATION in 03_callreport.R: cr contains N credit union(s) outside charter types 1/2`, `Execution halted` |
| F02 | the county-code-0 fill removed | `[FAIL] L3-CR-19`, `[FAIL] L3-CR-16`, `[WARN] L3-CR-14`, `NOT SAVED` |
| F03 | quarter_year() divides the index by 4 (Q4 rolls into the next year) | `[FAIL] L1-IN-03`, `NOT SAVED` |
| F04 | 10 duplicated credit-union-quarters in a newer panel file named 20260515 | `OCE_CallReport_20260515.dta`, `[FAIL] L2-CR-00`, `[FAIL] L2-CR-01`, `[WARN] L2-CR-06`, `NOT SAVED` |
| F05 | Guam and two Virgin Islands districts missing from the ERS file | `[FAIL] L3-CTY-10`, `NOT SAVED`, `02_counties' has no finished outputs` |
| F06 | one rural county recoded as metro in the ERS file | `[FAIL] L3-CTY-01`, `[FAIL] L3-CTY-02`, `NOT SAVED` |
| F07 | first_q <- 8100 in memory while cr has a first_q column | `NAME CLASH ... cr : first_q`, `SAVED to the work folder` |
| F08 | the 7 Oct list of the 463 is not in data/reference | `[FAIL] L1-IN-18`, `[FAIL] L4-CR-00`, `NOT SAVED` |
| F09 | finish_script() after running one block of 03 | `blocks not run since start_script(): M2.2 M2.3`, `NOT SAVED` |
| F10 | FOICU 2026Q1 lists a counted credit union as charter type 3 | `[FAIL] L4-ST-04`, `NOT SAVED` |
| F11 | branch_2018Q2.txt cut in half | `[FAIL] L2-ST-01`, `NOT SAVED` |
| F13 | 07: 'both in or next to the county' computed with OR instead of AND | `[FAIL] L4-CV-C5`, `NOT SAVED` |
| F14 | 06: residents with no credit union within 10 miles counted as only those with no depository (06 saves; 07's second definition catches it) | `[FAIL] L4-CV-10mi-2`, `[FAIL] L4-CV-X1`, `NOT SAVED` |
| F15 | 04: atms_q counts the ATMs of credit unions outside the universe (in_cr filter dropped) | `[FAIL] L4-ST-07`, `NOT SAVED` |
| F16 | 04: offices matched to the ATM file by SiteId alone, ignoring the credit union | `[FAIL] L4-ST-07`, `NOT SAVED` |
| F19 | atm_2021Q3.txt cut in half (only the ATM columns suffer: warnings, the build still saves) | `[WARN] L4-ST-06`, `[WARN] L3-ST-06` |
| F18 | 05: every SOD office counted for access, limited-service offices too | `[FAIL] L4-BK-01`, `NOT SAVED` |
| F17 | 06: standalone ATMs added to the county office counts (12's cross-table check catches it) | `[FAIL] L4-XT-05`, `NOT SAVED` |
| **F20** | universe.R: March and September reports before 2003 kept (only the larger credit unions filed them) | `[FAIL] L1-IN-08`, `[FAIL] L2-CR-05`, `NOT SAVED` |
| **F21** | geography.R: the 2008 split of Wrangell-Petersburg (02280) mistyped as 02208 | `[FAIL] L1-IN-25` |
| **F22** | exit_codes.csv lost its MC row (80% of exits would have no ending) | `[FAIL] L2-EX-01`, `NOT SAVED` |
| **F22b** | exit_codes.csv emptied: 09 stops at once and says which file and what to do | `exit_codes.csv  ...  must have the columns code, meaning, group, confirmed`, `Execution halted` |
| **F23** | QCEW 2010 saved twice in data/raw/local_economy/qcew (its jobs would be added twice) | `[FAIL] L2-LE-04`, `NOT SAVED` |
| **F24** | LAUS 2010 in two files (laucnty10.xlsx and laucnty99.xlsx) | `[FAIL] L2-LE-03`, `NOT SAVED` |
| **F28** | BEA CAINC1: lines 2 and 3 swapped (population read as income per head) | `[FAIL] L1-LE-04`, `NOT SAVED` |
| **F25** | 05: banks entering a county counted only when they are new banks (mergers and expansions lost) | `[FAIL] L4-BK-03`, `NOT SAVED` |
| **F26** | 09: credit unions that went on under a new charter number counted as exits | `[FAIL] L4-EX-01`, `EXITS VIOLATION in 09_exits.R` |
| **F27** | exits.R: the well-capitalized line moved from 7% to 6% | `[FAIL] L1-IN-26`, `EXITS VIOLATION in 09_exits.R: the 7% line has been changed` |
| **F29** | 11: every tract reached within 10 miles, urban and suburban tracts too | `[FAIL] L4-MB-05`, `NOT SAVED` |
| **F30** | FOICU 2026Q1: a credit union with TOM code 88 (not in tom_codes.csv; a warning, the build saves) | `[WARN] L2-ST-10` |
| F12 | 02 re-run after 03-12 finished, then 13_freeze | `[WARN] L0-FLOW-03`, `[FAIL] L2-FR-02`, `NOT WRITTEN`, `NOT SAVED` |

32 of 32 caught (in bold: new for 2.0). Every mistake that could produce a wrong number either stopped the script or kept it from saving, with three exceptions. F21's FAIL is in 01's self-test: 03 still runs, but 01 stays unfinished, and 13_freeze refuses any build until 01 finishes (L2-FR-01). F19 and F30 are WARNs by design: they touch only the ATM columns, or one credit union's field type.

## V6. What the second round found, and what changed

1. **A rate, a median or an index at a merged county** (SAIPE, FHFA) took whichever row came first in the file. A county code that a merger retired (Clifton Forge city 51560 into Alleghany County 51005 in 2001; Bedford city into Bedford County in 2013) is mapped to the surviving county. In a year when both report, the counts were added correctly, but a poverty rate or median income can't be added: the code kept the first row. In the Census's own order that happens to be the county's; in the API's order it isn't promised. The surviving county's own row now wins, whatever the order (the reversed SAIPE file tests it).
2. **L2-CR-05** ("no quarter more than 5% off its neighbours") skipped the years before 2003. It now covers every quarter, so a March or September report before 2003 that slips through is caught even if `universe.R`'s constants were edited (F20).
3. **A LAUS or QCEW year in two files** (a year saved as both `.xlsx` and `.csv`, or as both the API slice and BLS's zip) was added twice without a word. L2-LE-03 and L2-LE-04 now FAIL it (F23, F24).
4. **An outcome code missing from `exit_codes.csv`** was a WARN, so 80% of exits could have become "other or not recorded" in a saved build. L2-EX-01 is now a FAIL (F22).
5. **The reach of offices** had no check of the distances themselves. L4-MB-05 measures 300 random tracts directly against every office and requires exactly the same credit unions as `st_is_within_distance` (F29).
6. **Rows dropped for an unknown county** were checked as a share of all rows (L3-CR-09, under 0.1%). With the panel from 2000 that share is diluted. In the first fault round, F02 (the county-code fill removed) still stopped the build through L3-CR-16, but L3-CR-09 passed at 0.06%: the 100 credit unions of 2020Q2 are 2% of that quarter. L3-CR-19 now checks quarter by quarter (under 0.5%).
7. **An emptied `exit_codes.csv`** stopped 09 with R's own error ("object 'code' not found"). 09 now reads the file safely and stops with a message naming the file and what to do (F22b).

**The first fault round** caught 27 of 31. Besides F02 (item 6), three misses were faults in the test itself:

- F22 emptied `exit_codes.csv` instead of removing one row: Python opened the file for writing before reading it. That led to item 7; F22 now removes the MC row as intended, and F22b empties the file on purpose.
- F29 and F12 found an earlier script unfinished, because the new 2.0 faults left 05, 09 and 10 unfinished without a restore run. The build refused correctly ("has no finished outputs"), but before the check under test. The test now restores each script after its faults.

The final round runs every fault on the final code.

None of these changed a number in the test world: the final build's 24 tables are md5-identical to the build before the fixes. Each fix matters on files laid out a little differently, or after a slip.

## V7. What the sandbox could not test (2.0)

- **What the codes mean.** The sandbox writes the outcome letters and TOM codes with the meanings `exit_codes.csv` and `tom_codes.csv` give them, so it tests that the build applies the files, not that the files are right. Both are `confirmed = FALSE` until you check them (README, section 4).
- **The real layouts.** Each local-economy file was written in the layout its publisher used when the code was written: BLS's LAUS workbook, the QCEW API slice, BEA's ALL_AREAS csv, the SAIPE API, FHFA's workbook. If a publisher changes a layout, the reader stops with a message naming what it found (LAUS and FHFA find their rows by shape and by the "FIPS" header; BEA's lines are checked against their descriptions).
- **The real 2000–2002 panel.** The sandbox's larger credit unions file March and September before 2003. Whether the real panel holds such rows, and how many, shows in the universe table that 03 prints.
- **API calls.** The sandbox has no Census key, so SAIPE and the tract counts were read from files laid out as 10 and 11 save the API's answers. The API code is the 9 December pattern (one call per state or year, saved once).

---

# Version 1.0 developer version (8 December 2026; version 4, 9 December): the earlier report

## In short

- **Version 4 (9 December) adds 89 PLEASE CHECK AND CONFIRM review points and changes no number.** Every 2026Q2 build made with them has the same md5 fingerprint as the version 3 build in all 14 tables, and the same 49 anchors. A confirmation holds for exactly the numbers confirmed: rebuilding the same numbers kept all of them, and every point whose numbers changed asked again (section 10). Everything below about versions 2 and 3 still holds.
- **Every script ran from start to finish** on a synthetic copy of the study folder, each in a fresh R session, exactly as you'll run them. The final run of the final code (version 3, with the ATM work) had 264 checks PASS and 0 FAIL. The 11 WARNs are where made-up data can't look like the real world (the file size, the synthetic bank file, the v1 distance numbers). None is a code problem.
- **Every number with a known right answer came out exactly right.** That includes 474 = 467 + 7, 463 (the same institutions as the 7 Oct list, in the same headquarters counties), 456, 11, the 4,250 credit unions, the 16 year-end counts, the county-code-0 fill, the 27 = 4 + 22 + 1 entrants, the 293 exits and the $4.29bn of farm loans.
- **The coverage definitions were rebuilt in Python, independently of the R code, and agreed on all 59 comparisons:**
  - the nearest office and branch of all 83,452 tracts in three quarters, found with a KD-tree instead of sf, to within 0.000000000002 miles
  - every tract flag and every county column
  - every line of the answer book
- **ATMs are kept apart and never counted.** A synthetic ATM layer, built the way NCUA's real files carry it, came out exactly right on all 71 comparisons with the answers worked out in Python. A build with no ATM files at all gave the same office counts, coverage columns and answer book as one with them. Bank offices that must not count (limited service and the like) didn't move `banks_q` by one office (section 5).
- **20 planted mistakes, 20 caught.** Each one was planted on its own: type 3 let in, the universe gate skipped, the county-code fill removed, the fourth-quarter bug, duplicate rows, two coverage mistakes, ATMs counted as offices, limited-service bank offices counted, ATM files linked by site id alone, a damaged ATM file, and more. Each one was flagged, and every one that could have produced a wrong number stopped the build or kept it from saving.
- **The same quarter built twice gave identical tables**, down to the last byte of every file (all 14 tables). Adding the coverage definitions left every anchor, and every table except the two that gained columns, unchanged.
- **A new quarter (2026Q2) went through with no change to the code.** It became `master_v2026Q2`, was compared with the 2026Q1 build under the new-quarter tolerances, and was published. The biggest check still ran on the 2026Q1 rows.

## 1. How it was tested

**Where.** A Linux sandbox running R 4.5.3 with the packages the VM has: dplyr 1.2.1, tidyr 1.3.2, haven 2.5.5, readxl 1.6.0, sf 1.1.3, data.table 1.18.6.1. The VM runs R 4.6.0.

**How.** Each script ran in its own fresh R session, starting with `01_setup.R`, exactly as written. The one test hook is `ROOT_FOR_TESTING` (and `AG_FILE_FOR_TESTING`), which points the code at the synthetic folder instead of the study folder on S:.

**The synthetic study folder.** It has the same layout and file formats as the VM:

- the OCE panel as a Stata file, 440,300 rows, 8,454 credit unions, 2010Q1 to 2026Q1
- the Stata FIPS crosswalk
- 63 branch files and 63 FOICU files (64 each with the 2026Q2 update)
- for version 3: the ATM layer, 55 ATM files (2012Q4–2026Q2) and the newer site flags on the branch files from 2019Q1 (section 5)
- the ERS 2024 and 2013 code files and the 2025 typology
- SOD zips for 2010–2025
- the Census population, gazetteer, ZIP, tract and adjacency files, and the ACS tables
- the AgLending file
- the 7 Oct list of the 463

The counties are real. The credit unions, offices and banks are invented, but **calibrated to the v1 results**. The folder also carries the traps the Part 2 work found:

- 86 type-3 credit unions, 5 of them rural
- county code 0 for about 100 credit unions in 2020Q2–2021Q1
- "Franklin" written for Franklin city
- Connecticut's planning regions written short from 2023
- retired county codes (Shannon, Wade Hampton, Bedford city)
- Latin-1 files
- site ids reused for another office
- renumbered, returning and insurance-converted credit unions
- offices in the island areas and Puerto Rico
- offices with no county ("Unknown Cnty")
- for version 3: standalone ATMs, ATMs abroad and of type-3 institutions, site ids that repeat across credit unions, and SOD offices that must not count

**The right answers.** The generator works out the right answers in Python from the files it wrote (`truth.json`), independently of the R code. For the runs below, `expected_values.csv` carried those answers. So every check compared the build with an answer the build didn't produce.

## 2. The full build (the final code)

The last run of the code as delivered (version 3), on the folder with 2026Q1, 2026Q2 and the ATM layer (it made `master_v2026Q2_b5`):

| script | PASS | WARN | FAIL | saved | sandbox time |
|---|---|---|---|---|---|
| 01_setup | 22 | 1 | 0 | yes | < 1 s |
| 02_counties | 20 | 0 | 0 | yes | 1 s |
| 03_callreport | 80 | 0 | 0 | yes | 22 s |
| 04_sites | 42 | 0 | 0 | yes | 101 s |
| 05_banks | 10 | 2 | 0 | yes | 29 s |
| 06_access | 10 | 5 | 0 | yes | 133 s |
| 07_coverage | 46 | 3 | 0 | yes | 10 s |
| 08_census | 7 | 0 | 0 | yes | 1 s |
| 09_reconcile | 18 | 0 | 0 | yes | 12 s |
| 10_freeze | 6 | 0 | 0 | yes | 34 s |
| 11_diff | 3 | 0 | 0 | yes (published) | < 1 s |
| **all** | **264** | **11** | **0** | | about 6 minutes |

The earlier runs:

- Before the coverage definitions were added: 200 PASS, 9 WARN and 0 FAIL each time. They ran on the 2026Q1 folder (`master_v2026Q1`, then `_b2`), on the 2026Q2 update (`master_v2026Q2`) and once more (`_b2`).
- With the coverage definitions (version 2): 242 PASS, 12 WARN, 0 FAIL.

Version 3's test folder was made again by the same generator, which now gives the same folder on every run. The made-up offices sit a little differently from version 2's, so one v1 distance number (L5-AC-2013Q1-2) now falls inside its tolerance by chance.

The 11 WARNs, each one expected:

- **L1-IN-16** (01): the panel file is 0.08 GB, not a full-size file. On the VM (4.8 GB) this passes.
- **L3-BK-01, L3-BK-04** (05): the synthetic SOD has fewer branches than the real one (49,200–60,000 a year against a plausible 55,000–110,000), and 80.5% of its rows carry coordinates (real: over 90%).
- **L5-AC-…** (06, five checks): the v1 distance numbers (46.4% → 44.7% beyond 10 miles; 12.0 miles; 11.68m; 4% non-rural). The synthetic offices and tracts aren't placed like the real ones, so these can't match. The distances themselves were checked separately, twice:
  - a brute-force great-circle search over every office, on 300 random tracts, agreed with sf to within 0.0006 miles (check L4-AC-05)
  - the Python KD-tree agreed on every tract (section 4)
- **L5-CV-01 to 03** (07): the v1 map numbers (885 counties; 459 counties with 3.9 million people), for the same reason.

## 3. The numbers

"v1" is what the Part 2 work found on the real data. "Sandbox truth" is the right answer for the synthetic data, worked out in Python. Where the synthetic world wasn't built to reproduce v1, the two differ, and the build must match the truth. The numbers are those of version 3's test folder and final build.

| what | v1 | sandbox truth | this build |
|---|---|---|---|
| credit unions at 2026Q1, types 1 and 2 (type 1 / type 2) | 4,250 (2,672 / 1,578) | same | **same** |
| … with $1m or more | 4,118 | 4,118 | **4,118** |
| type 3 in the raw panel at 2026Q1, removed by the gate (rural) | 86 (5) | 86 (5) | **86 (5)** |
| rural, every size = states + territories | 474 = 467 + 7 | same | **same** |
| … territories: Virgin Islands, Guam | 5, 2 | 5, 2 | **5, 2** |
| rural with $1m or more: the 7 Oct list | 463 | 463 | **463: the same institutions, the same HQ counties** |
| … of them in the states + DC | 456 | 456 | **456** |
| rural under $1m | 11 | 11 | **11** |
| county code 0: rows before / after the fill | about 400 / 0 | 400 / 0 | **400 / 0** |
| … credit unions (rural) | about 100 (30) | 100 (30) | **100 (30)** |
| rural with $1m or more at 2020Q1 / 2022Q1 (no dip) | 565 / 549 | same | **same** |
| credit unions at each year end, 2010–2025 | 7,339 … 4,287 | same | **16 of 16 the same** |
| rural entrants = start-ups + conversions + unexplained | 27 = 4 + 22 + 1 | same | **same** |
| conversion pairs nationally (same county) | 231 (217) | 248 (204) | **248 (204)** |
| rural exits, 2011–2025 | 293 | 293 | **293** |
| rural on the 2013 codes: every size / $1m+ / both vintages / 2013 only | 496 / 484 / 437 / 47 | 497 / 485 / 438 / 47 | **497 / 485 / 438 / 47** |
| rural counties holding the 456's headquarters | 316 | 388 | **388** |
| farm loans at 2026Q1 | $4.29bn | $4.29bn | **$4.29bn** |
| rural counties, 2024 codes; ERS's count for each code | 1,556; 9 of 9 | same | **same** |
| counties changing status 2013 → 2024 (lost / gained) | 169 (109 / 60) | same | **same** |
| offices of $1m+ credit unions, 2013Q1 → 2026Q1 | 20,801 → 22,233 | 19,552 → 23,516 | **19,552 → 23,516** |
| … in rural counties (headquarters / branches at 2026Q1) | 1,770 → 1,933 (454 / 1,479) | 2,253 → 2,970 (456 / 2,514) | **same as the truth** |
| rural counties with no office / an office next door / nothing nearby | 760 / 695 / 65 | 567 / 548 / 19 | **567 / 548 / 19** |

The 2013-code row is one above v1 in the sandbox on purpose. The synthetic world includes the renamed-county fix (CHANGES A5), and the real data may show the same.

Identities that must close did close:

- the charter flows, rural and non-rural: end − start = entrants still there − leavers that were there at the start + arrivals − departures
- the office flows
- 474 = 467 + 7 = 463 + 11
- the no-depository counties are a subset of the no-office and no-bank counties
- FOICU and `cr` agree on the number of type 1 and 2 credit unions in every quarter

## 4. The coverage definitions

**Checked in R**, in 07 (M8.5), all PASS:

- 31 identities. `coverage.R` rewrites every coverage column a second way, in base R, and counts the rows where the two disagree. 0 everywhere. The loader repeats them on every load.
- 7 checks of the answer book's arithmetic:
  - one line per quarter × group × definition × category
  - the four mix categories add up to the whole
  - missing at least one = no credit union + no bank − neither
  - the county counts equal 06's "mostly" flags
  - "in or next to" never has more gaps than "in the county"
  - definitions 3 and 4 agree in every rural county

**Checked again in Python** (`check_coverage.py`), starting from the frozen build's tract centres, office points, office counts and adjacency file:

| what | compared | differences |
|---|---|---|
| nearest credit union office and bank branch for every tract, 3 quarters (KD-tree vs sf), and the nearest $1m+ office | 7 × 83,452 | 0 (largest gap 0.000000000001 miles) |
| 10-mile flags the KD-tree's distances would flip | 500,712 | 0 |
| tract columns (the Fed distance and 6 flags) | 1,335,232 each | 0 |
| county columns (36: residents, "mostly" flags, office counts here and next door, definitions 1 and 2, mixes, reaches) | 50,272 each | 0 |
| the answer book (lines, counties, residents, bases) | 1,344 lines | 0 |
| the v1 map numbers | 3 | 0 |

The check ran on version 2's final build and again on version 3's (`master_v2026Q2_b5`, with the ATM layer and the bank offices that must not count): 59 comparisons, 0 differences both times.

**The column rename.** The first build with the new columns, `master_v2026Q2_b3`, was compared with the build before it:

- every anchor was unchanged
- every table except `access` and `tract_access` was byte-identical
- `11_diff.R` refused to publish because 18 columns had been renamed (L6-XT-03 FAILED); with `PUBLISH_DESPITE_DRIFT <- TRUE` it WARNed and published
- the next build, `master_v2026Q2_b4`, matched `_b3` to the byte in all 12 tables

**What the answer book looks like.** This is the sandbox's made-up data, rural counties at 2026Q2 (version 3's final build). For "within 10 miles", a county counts when more than half its residents are in the category, so those four mix rows needn't add up to 1,555.

| category | in the county | in or next to the county | within 10 miles | within the Fed distance |
|---|---|---|---|---|
| no credit union | 566 | 15 | 526 | 526 |
| no bank | 20 | 0 | 27 | 27 |
| no depository (neither) | 6 | 0 | 27 | 27 |
| missing at least one | 580 | 15 | 526 | 526 |
| credit union only | 14 | 0 | 0 | 0 |
| bank only | 560 | 15 | 492 | 492 |
| both | 975 | 1,540 | 1,029 | 1,029 |

## 5. ATMs kept apart, and the bank office kinds

**A new synthetic world with NCUA's ATM layer.** `make_atm_layer.py` added what the real files carry:

- the four yes/no site flags (ATM, member services, drive-through, shared branching) on the branch files from 2019Q1
- an `atm_YYYYQn.txt` for every quarter from 2012Q4 to 2026Q2, with the real NCUA header, holding:
  - every office with an ATM (about 70% of offices)
  - about 420 standalone ATMs (site type "Other"): in an office's county, in another county of the state, or in a rural county with no office at all
  - about 60 ATM sites typed "Branch Office" that aren't in the branch file
  - ATMs abroad and in Guam and the Virgin Islands
  - ATMs of type-3 institutions
  - 528 standalone ATMs carrying another credit union's site id (the real files repeat site ids across credit unions)
  - one row listed twice
- about 2% more SOD offices each year that must **not** count (service types 13, 21, 22, 23, 29 and 30), a third of them in counties with no counted branch

It worked out the right answers in Python from the rows it wrote.

**Compared with those answers** (`check_atms.py`, on the build loaded through `12_load_master.R`): **71 comparisons, 0 differences.**

| what | compared | differences |
|---|---|---|
| national totals for every quarter 2012Q4–2026Q2: ATM locations, at offices, not at an office, offices, offices with an ATM | 55 quarters × 5 | 0 |
| county by county, four quarters (2013Q1, 2019Q2, 2026Q1, 2026Q2); Connecticut aside | 2,304 to 2,347 counties each | 0 |
| the five ATM anchors (17,085 locations; 2,238 rural; 2,115 rural offices with one; 123 rural not at an office; 40 rural counties with an ATM but no office) | 5 | 0 |
| ATM-only offices (554), offices with no public function (282), `has_atm` against the branch file's own flag | 3 | 0 |
| standalone ATMs (422) and sites missing from the branch file (62), last quarter | 2 | 0 |
| `access`'s ATM columns against `atms_q`, every county-period | 50,144 | 0 |

**ATMs change nothing in the analysis.** The same world was built once with all 55 ATM files set aside. 01 and 04 WARNed about the missing files, every script saved, and `has_atm` came from the branch file's own flag from 2019Q1 (the same values as from the ATM files). Compared table by table with the build that had the ATM files:

- `offices_q` was identical, apart from `offices_with_atm`
- `access` was identical, apart from its two ATM columns
- `sites` was identical, apart from its ATM columns
- `tract_access`, `coverage_summary` and `adjacency` were identical

`11_diff.R` refused to publish the build without ATM files: five anchors lost, two tables empty. That's right.

**Bank offices that must not count don't.** With the 17,466 extra SOD offices (types 13–30) in the files, `banks_q` was identical to the build without them, and so were the coverage columns. `office_kind` labelled them: in 2025, 820 limited-service offices and 164 other full-service offices, none counted. L4-BK-01 confirmed that the counted offices are exactly the headquarters and the full-service branches.

**The real file layouts.** The readers were written against NCUA's public 2024Q2 and 2026Q1 branch and ATM files (public copies), and the 2023Q2 headers. The ATM file's header, its site types and its key (`CU_NUMBER` + `SiteId`) are the real ones. The branch file's ATM flag and the ATM file agree on every office in both quarters.

**The two tools.**

- `P1_profile_oce_panel.R` ran on both synthetic panels (444,596 and 440,300 rows; the second carries Stata value labels), in under 30 seconds each. It wrote all nine files. Its diagnostics found what the world was built with: the 400 rows with county code 0 in 2020Q2–2021Q1, the 5 type-3 → type-2 conversions, 3 credit unions with a gap, and the exits and their pointers. It wrote out the value labels of `cu_type` and `outcome`. The privacy check passed. A first run stopped on a column that has value labels but no variable label: R's `attr()` quietly took the value labels for the label. It now asks for the exact name.
- `P2_match_public_accounts.R` ran against two synthetic NCUA ZIPs (`make_public_zips.py`) holding eight planted recipes among 120 noise accounts. It found all eight exactly (share 1.0000): assets, shares, loans, members, potential members, business loans, net worth as 100 × 997 / 010, and ROA as 100 × 661A / average assets × 12/3. No other column got a recipe above 3%.

## 6. Planted mistakes: 20 of 20 caught

Each mistake was planted on its own, the affected scripts were run in a fresh session, and the mistake was then undone. The suite ran on version 3's code and test folder; F15 to F19 are new.

| | planted mistake | what caught it |
|---|---|---|
| F01a | `universe.R` edited to let charter type 3 in | 01 FAILS the edit (L1-IN-08). The second lock inside `apply_universe()` still refuses type 3, so `cr` stays clean and the biggest check passes |
| F01b | the gate written but never applied (the September mistake): `apply_universe()` skipped in 03 | `assert_universe()` stops 03: "UNIVERSE VIOLATION … cr contains 131 credit union(s) outside charter types 1/2" |
| F02 | the county-code-0 fill removed | L3-CR-09 FAILS (rows dropped for a missing county) and L3-CR-16 FAILS (the 2020–21 dip is back); not saved |
| F03 | the fourth-quarter bug: `quarter_year()` divides the index by 4 | 01's self-test FAILS (L1-IN-03: 2013Q4 must stay in 2013) |
| F04 | 10 duplicated rows in a newer panel file named `…20260515` | 01 uses the newer file and says so. 03 FAILS L2-CR-00 and L2-CR-01 (duplicates) and WARNs L2-CR-06 (the name says 2026Q2, the data end in 2026Q1); not saved |
| F05 | Guam and two Virgin Islands districts missing from the ERS file | 02 FAILS L3-CTY-10 (ERS's territory counts) and isn't saved; 03 then refuses to start |
| F06 | one rural county recoded as metro in the ERS file | 02 FAILS L3-CTY-01 and L3-CTY-02 (ERS's published counts; 1,556); not saved |
| F07 | an object `first_q` left in memory while `cr` has a `first_q` column (the masking trap) | a NAME CLASH warning names the tables and the column. dplyr used the column, so the results were right |
| F08 | the 7 Oct list missing from `data/reference` | 01 FAILS L1-IN-18; 03 FAILS L4-CR-00; not saved |
| F09 | `finish_script()` after running only the first block of 03 | refused: "blocks not run since start_script(): M2.2 M2.3 … M2.14"; not saved |
| F10 | FOICU 2026Q1 lists a counted credit union as type 3 | 04 FAILS the type-3 lock (L4-ST-04); not saved |
| F11 | `branch_2018Q2.txt` cut in half | 04 FAILS L2-ST-01 (that quarter's office count is far off its neighbours); not saved |
| F12 | 02 re-run after 03–09 had finished, then 10_freeze | `need()` WARNs, script by script, that an earlier one was re-run after it (L0-FLOW). 10 FAILS L2-FR-02, naming 03 to 09 as stale, and writes nothing |
| F13 | 07: "both, in or next to the county" written with OR instead of AND | L4-CV-C5 FAILS (1,117 county-quarters); not saved |
| F14 | 06: "no credit union within 10 miles" counted only the residents with no depository at all | 06's own checks pass and it saves. 07's second definitions catch it four ways (L4-CV-10mi-2, L4-CV-R1, L4-CV-X1, L4-CV-S4); not saved |
| F15 | 04: `atms_q` counts the ATMs of credit unions outside the universe (the `in_cr` filter dropped) | L4-ST-07 FAILS (7,003 county-quarters where offices with an ATM and ATMs at offices disagree); not saved |
| F16 | 04: offices matched to the ATM file by site id alone, ignoring the credit union (the real files repeat site ids) | L4-ST-07 FAILS (2,479 county-quarters); not saved |
| F17 | 06: standalone ATMs added to the county office counts | 06 and 07 pass (the coverage columns agree with the inflated counts). 09's cross-table check catches it: L4-XT-05 FAILS (362 counties where `access` and `offices_q` disagree); not saved |
| F18 | 05: every SOD office counted for access, limited-service offices too | L4-BK-01 and L4-BK-02 FAIL; not saved |
| F19 | `atm_2021Q3.txt` cut in half | only the ATM columns suffer, so these are WARNs and the build saves: L4-ST-06 (the flag and the file agree on 65% of offices in the worst quarter, want 99%) and L3-ST-06 (36.5% of offices with an ATM in one quarter, want 40–95%). The first version of L4-ST-06 pooled all quarters and showed 98.8%; it now looks at the worst quarter |

## 7. The same quarter built twice

Running 01 → 11 again on the same files made `master_v2026Q1_b2`. `11_diff.R` found all 41 anchors and all 11 table sizes unchanged and published it. Each of the 11 table files has the same md5 fingerprint as in `master_v2026Q1`, so the build is reproducible to the byte.

Version 3 did the same: the final run (`master_v2026Q2_b5`) matched the build before it (`_b4`) in all 14 tables, md5 for md5, and in every anchor. `11_diff.R` found nothing outside tolerance and published it directly.

Version 4 did too: every 2026Q2 build made with the review points matched the version 3 build (`_b5`) in all 14 tables, md5 for md5, and in all 49 anchors (section 10).

## 8. A new quarter: 2026Q2

`make_q2_update.py` did what NCUA's next release would do: a new panel file `OCE_CallReport_20260630.dta` (2026Q2 added; 40 credit unions gone, 5 of them rural; the rest 1% bigger), plus `branch_2026Q2.txt` and `foicu_2026Q2.txt`. Then 01 → 11 ran with no change to the code.

| script | PASS | WARN | FAIL | saved |
|---|---|---|---|---|
| 01 … 11 | 200 | 9 (the same 9) | 0 | all |

- 01 picked the new file. 03 read the last quarter from the data: **2026Q2** (L2-CR-06).
- **The biggest check still ran on the 2026Q1 rows**: 463, the same institutions; 474 = 467 + 7; 11.
- The access periods gained 2026Q2. The SOD layer for it is 2025, the latest available.
- 10 named the build **`master_v2026Q2`**. 11 compared it with `master_v2026Q1_b2` under the new-quarter tolerances and published it.
- `12_load_master.R`, in a fresh session, checked all 11 fingerprints, passed every gate and the biggest check, and loaded everything in 14 seconds.

What moved, all within tolerance:

| anchor or table | 2026Q1 build | 2026Q2 build | change |
|---|---|---|---|
| credit unions, last quarter | 4,250 | 4,210 | the 40 that left |
| rural, every size, last quarter | 474 | 469 | the 5 rural ones |
| rural with $1m or more, last quarter | 463 | 458 | −1.1% |
| rural assets / members | $51.49bn / 5.72m | $51.13bn / 5.62m | −0.7% / −1.7% |
| rural counties with no office | 587 | 591 | +0.7% |
| the 2026Q1 anchors (474, 463, 11, …) | | | **unchanged** |
| rows of `cr` / `sites` / `offices_q` | | | +1.1% / +1.7% / +1.6% |
| rows of `tract_access` / `access` | | | +6.7% (one more period) |

### The code run again after the review changes

Before the coverage work, every change made during testing went into one more full run (01 → 11, fresh sessions, on the 2026Q2 folder). Again: 200 PASS, 9 WARN, 0 FAIL.

- It rebuilt 2026Q2 as `master_v2026Q2_b2`. 11 found nothing had moved, and all 11 table files have the same md5 as `master_v2026Q2`. So those changes (notes, printed tables, the diff rules, the results register) changed no number.
- `12_load_master.R` loaded it in 13 seconds.
- `register_result()` wrote to `output/rq1` whether the question was given as `1` or `"rq1"`. Registering a key again replaced its earlier line.

Two more pieces were tried on their own:

- **`11_diff.R`'s new-quarter rules**, on hand-made differences in a scratch folder:
  - a count moving by 3 (19 → 22) passed
  - a count moving by 4 (5 → 9) was flagged
  - a non-count moving 11% (0.278 → 0.309 million) was flagged
  - L6-XT-01 WARNed and the build was not published
- **`00_get_raw_files.R`** on a complete folder:
  - all 64 quarters "already there"; SOD 2010–2025 "already there"; one line for 2026, which isn't published yet
  - with one quarter's branch file removed, 01's inventory WARNed (L1-IN-19), and 00 listed that quarter and its web address under "quarters to fix by hand". The sandbox can't reach ncua.gov.

## 9. With the real v1 numbers in `expected_values.csv`

The runs above used the sandbox's own right answers. To preview the real run, 02 and 03 were also run with the real `expected_values.csv` (the v1 numbers). Result: **0 FAIL**. Every hard number (4,250, 2,672, 1,578, 4,118, 474, 467, 7, 5, 2, 463, 456, 11, 1,556) passes, because the synthetic world was built to match them.

The 6 WARNs are the numbers the synthetic world wasn't built to reproduce:

| check | sandbox | v1 | on the real data |
|---|---|---|---|
| L5-CU-05 / 06: conversion pairs nationally (same county) | 248 (204) | 231 (217) | should match v1. If not, the pairs-by-year table above the check, and `View(conversion_pairs)`, show where they differ |
| L5-CR-23: rural counties holding the 456's headquarters | 388 | 316 | should match v1 |
| L5-CR-24 / 25 / 26: rural on the 2013 codes | 497 / 485 / 438 | 496 / 484 / 437 | may come out one above v1 because of the renamed-county fix (CHANGES A5); the table under the check names the credit unions |

The three v1 map numbers (L5-CV-01 to 03, in 07) and the v1 distances (L5-AC, in 06) can only be compared on the real offices and tracts. The maps were made before the 7 October type-3 fix, so they carry a looser tolerance.

On the real data, a WARN is a prompt to read the table printed above it. A FAIL on a hard number means something is wrong, and the build won't save until it's fixed.

## 10. Version 4 (9 December): the review points

Version 4 adds 89 PLEASE CHECK AND CONFIRM review points (README section 2, `REVIEW_POINTS.md`). It was tested on the version 3 sandbox folder (2026Q2 panel, ATM layer), every script in a fresh R session as before.

**The run.** Every script ran from start to finish in a fresh session (`rev1`):

| script | PASS | WARN | FAIL | review points |
|---|---|---|---|---|
| 01_setup | 22 | 1 | 0 | 4 |
| 02_counties | 20 | 0 | 0 | 7 |
| 03_callreport | 80 | 0 | 0 | 23 |
| 04_sites | 42 | 0 | 0 | 16 |
| 05_banks | 10 | 2 | 0 | 6 |
| 06_access | 10 | 5 | 0 | 6 |
| 07_coverage | 46 | 3 | 0 | 9 |
| 08_census | 8 | 0 | 0 | 7 |
| 09_reconcile | 18 | 0 | 0 | 6 |
| 10_freeze | 8 | 1 | 0 | 3 |
| 11_diff | 3 | 0 | 0 | 2 |
| **all** | **267** | **12** | **0** | **89** |

Against version 3 (264 PASS, 11 WARN): three new checks pass (L1-CE-04, L2-FR-07, L2-FR-08), and L2-FR-09 WARNs because no point had been confirmed yet. Once every point is confirmed, L2-FR-09 passes too.

**No number changed.** Every 2026Q2 build made with the review points (`master_v2026Q2_b6` to `_b10`, the last one the final code) has the same md5 fingerprint as the version 3 build (`_b5`) in all 14 tables, and the same value in all 49 anchors. `11_diff.R` found nothing that moved. The review points only read the tables.

**Confirming works, and holds for exactly the numbers confirmed.**

1. Every point the first run showed was confirmed in a fresh session (`confirm1`): 89 lines in `review_signoff.csv`.
2. The whole chain ran again (`rev2`), with code changes made in between that changed what four points show. 85 points said `confirmed by root on ... for these numbers` without anyone looking again: the same numbers in fresh sessions give the same fingerprints. The four whose tables the code had changed said `CHANGED since root confirmed it` and asked again: R09-01 and R09-02 (Connecticut taken out of the headquarters-county comparison), R09-05 (the anchors shown as quarters and plain numbers) and R10-03 (the source column added). 10_freeze WARNed "4 of 87 not confirmed" and named them, and `12_load_master.R` said "89 in all, 85 confirmed for these numbers; NOT confirmed (4): R09-01, R09-02, R09-05, R10-03".
3. Those four were confirmed (`confirm2`) and the chain ran a third time (`rev3`), with two more small changes to the code made in the meantime: 87 points stayed confirmed, and exactly the two whose tables had changed asked again, R09-05 (the anchors shown without padded decimals) and R11-02 (which now also lists new anchors, tables and columns). Both were confirmed (`confirm3`): 89 of 89.
4. A different quarter: with the 2026Q2 files set aside, the chain built 2026Q1 (`revq1`, scripts 01 to 10). 43 of the 87 points asked again, and each of them shows something that depends on the panel's last quarter or on the files read: the panel file, the quarterly files, the last quarter's offices, ATMs, distances and answer book, the anchors. The other 44 stayed confirmed because their numbers didn't move: the county table, the bank offices, the ACS fields, the 2020-21 county-code fill, the reference-quarter lists, the tracts and the adjacency file. 10_freeze WARNed "43 of 87 not confirmed" and listed them.
5. The 2026Q2 files went back and the chain ran with the final code (`final4`). 88 points stayed confirmed with nobody looking again, including all 43 that had asked again in the 2026Q1 build: the 2026Q2 numbers were back to the ones confirmed. One asked again, R01-03, because the planted-mistake suite (below) had rewritten the ERS 2024 code file and put it back, so the file's date had moved from 8 to 9 December. An input file touched since the confirmation is worth a second look, and that is what R01-03 is for. `12_load_master.R` said "89 in all, 88 confirmed for these numbers; NOT confirmed (1): R01-03".
6. In a session that had loaded the final build through `12_load_master.R`, `review_show("R01-03")` printed the point again and `confirm("R01-03")` signed it off. Loading the build again said "89 in all, 89 confirmed for these numbers -- every one".

So a confirmation is never carried over to numbers nobody looked at, and a rebuild that reproduces the numbers doesn't ask anyone to look again.

**Planted mistakes, again.** The 20 planted mistakes of section 6 ran again on version 4 (on the 2026Q1 folder, as before): 20 of 20 caught, each by the same check as in version 3.

**The new study folder (S: drive).** A sandbox folder was given the same name as the new one, `.../S/Projects/Rural Coverage/ROAD Act Rural Depository Study/Version2_CU&Banks/Analysis`, spaces and `&` included, and the old folder a name with spaces too. `00_copy_inputs.R` copied the 254 input files the old folder held (0.58 GB in the sandbox) and kept their dates; run again, it copied nothing and touched nothing. The whole chain, 01 to 11 and the loader, then ran in the new folder: 267 PASS, 12 WARN (the same as `rev1`), 0 FAIL. Its build has the same md5 fingerprint as the version 3 build in all 14 tables and the same 49 anchors, and `inputs.csv` holds a fingerprint for every one of its 224 inputs. With the folder missing, 01 stops at once with "The study folder is not there", not with an R error. A file over 200 MB was registered without being read, and fingerprinted at freeze.

**The Look-for lines.** Each was read against what the sandbox printed and against what is known of the real files. The sandbox's codes, populations, ACS values and distances are synthetic, so on those points the sandbox's tables don't look like the real world (for example, rural counties in New Jersey); the Look-for lines describe the real world. Where a real-world number wasn't certain, the line says what to compare with instead of giving a number. Facts checked on the way: the 2020 tract tally (84,414 in the 50 states + DC, 981 in Puerto Rico, Census Bureau), the panel's size (4.76 GB for the 2026Q1 file), the public 2026Q1 branch and ATM file counts (22,829 rows; 17,588 ATM rows, 16,606 at offices).

## 11. What the sandbox could not test

Watch these on the first real run:

- **The real file layouts.** The column names in the OCE panel (`year_opened_cu030`, `join_number_pointer`), the Stata crosswalk, the branch and FOICU files (the 2016 county-name variant), the 2025 typology, the SOD files and the Census files. Each reader prints the columns it found. A missing required column FAILS a check or stops the script with a plain message.
- **Downloads** from ncua.gov, census.gov, ers.usda.gov and api.fdic.gov, and the Census API. The sandbox can't reach them, so `00_get_raw_files.R` was tested only on files already there and on a failed download (section 6). Every download is checked for a block page, and the message names the file to save by hand.
- **Windows and the S: drive**: R 4.6.0, downloads with `method = "curl"`, and the speed of the network share (the first read of the 4.8 GB panel, each freeze). The folder's name itself, with its spaces and `&`, was tested in the sandbox (section 10).
- **Size.** The real panel is 4.8 GB, against 0.08 GB here. The first read in 03 takes several minutes. After that, 03 reads its saved copy in `data/master_work`.
- **The real distances.** The v1 access and map numbers can only be compared on the real offices and tracts (section 2).
- **Connecticut** is left out of coverage definitions 1, 2 and 4. Its 2020 tracts carry the old counties, while its offices and the ERS 2024 codes carry the planning regions. Its residents count in definition 3. Connecticut is never rural, so no rural number is affected.
- **Version 2.0** (the 2000 start, the bank layer in the RQs) was held, as agreed. `UNIVERSE$first_year` can be set to 2000 then; that path hasn't been run.
- **The older ATM files.** The ATM reader was checked against the real 2023Q2, 2024Q2 and 2026Q1 headers. If a file from 2012–2022 is laid out differently, 04 reports it as SKIPPED (a WARN), carries on, and leaves that quarter's ATM columns empty. 04's first table also shows which branch files carry the newer site flags. In the public files, 2017Q4 doesn't and 2023Q2 does.
- **P1 and P2 on the real panel.** They were run on the synthetic panel only. P2 searches the common forms: one account, or one account over a denominator. A column built from several accounts (net charge-offs, for example) will show up as "under 50%". For those, the do-file that builds the panel is the answer.

## 12. The test kit

`master_dev_test_kit_2026-12-09_v4.1.zip` holds the scripts that ran these tests (the synthetic-world generator, the runners, the planted-mistake suite, the 2026Q2 update, the Python coverage check and, new, `run_v4_tests.sh` and `make_review_points_doc.py`) and the logs of the version 4 runs and of every planted mistake, so you can see exactly what each script prints, review banners included. `results/review_book_example/` is the review book of the final sandbox build, with every point's table and the sandbox's sign-off file. Its `README.md` lists each file. You don't need it to run the build.
