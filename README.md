# Rural Credit Unions master dataset: developer version 2.0 (14 December 2026)

This folder builds the study's master dataset from the real inputs, for **Version 2.0 of the study: 2000 to the latest quarter**. There's no "run all": you open one script at a time, run it block by block, and read what each block prints before you go on. Every block shows what it made and checks it against the numbers the study already knows (the v1 results). The production version follows in June 2027.

What's new in 2.0 is in `CHANGES_2026-12-14.md`. In short:

- the panel goes back to 2000
- the RQ15 (banks entering and leaving) and RQ16 (how credit unions ended, difficulty and recovery) tables
- a local economy panel for every county and year
- tribal and veteran residents
- membership penetration, and constructed potential members

The 9 December version's changes are in `CHANGES_2026-12-08.md`.

## The run order

The file names sort in the order you run them.

**Once, when setting up**
1. `00a_dir_creation.R` creates the folders.
2. Unzip the scripts into `code\` and put the inputs in place (section 1).
3. `00b_copy_inputs.R` copies the inputs from the old folder, only when the study folder moves.

**Every R session**
4. `01_setup.R`, always first. It takes seconds, and its block M0.7 lists every input.
5. `01b_get_raw_files.R`, only when that list shows missing branch, FOICU, ATM or SOD files. Run it right after 01, in the same session.

**The build**, one script after another, each run to its last line:

6. `02_counties.R` → `03_callreport.R` → `04_sites.R` → `05_banks.R` → `06_access.R` → `07_coverage.R` → `08_census.R` → `09_exits.R` → `10_local_economy.R` → `11_membership.R` → `12_reconcile.R` → `13_freeze.R` → `14_diff.R`

You can stop after any script and carry on another day. Start the new session with `01_setup.R`, then open the next script.

**Analyses**, in a fresh session: `source(".../15_load_master.R")`. It needs no `01_setup.R`.

**Tools outside the chain**: `P1_profile_oce_panel.R` and `P2_match_public_accounts.R`, after `01_setup.R` (section 14).

## 1. Set-up (once)

1. Run `00a_dir_creation.R` once. It needs no other file of the build, so it can run before anything is unzipped. It creates the 14 folders the build uses (`code/master_dev`, the data folders in the table below, `output`) wherever they aren't there yet, and never touches one that is. It prints what goes in each folder, and lists three easy mistakes: scripts left under an old name, scripts unzipped one level too deep, and QCEW files outside `qcew/`.
2. Unzip so that the scripts sit in
   `S:/Projects/Rural Coverage/ROAD Act Rural Depository Study/Version2_CU&Banks/Analysis/code/master_dev/`
   This replaces the 9 December scripts in that folder. Some scripts were renumbered or renamed, so delete these old names if they're still there: `09_reconcile.R`, `10_freeze.R`, `11_diff.R` and `12_load_master.R` (now 12 to 15), and `00_dir_creation.R`, `00_copy_inputs.R` and `00_get_raw_files.R` (now `00a_`, `00b_` and `01b_`). `00a_dir_creation.R` lists any it finds. Your builds (`data/master_dev/`) and sign-offs stay as they are. If the study folder moves, change `ROOT` near the top of `01_setup.R` and `LOADER_ROOT` in `15_load_master.R` (and the two folders at the top of `00b_copy_inputs.R`, and `ROOT` in `00a_dir_creation.R`).
3. If you haven't yet, copy the inputs across once with `00b_copy_inputs.R`, run block by block **before** `01_setup.R`. It never overwrites or deletes anything.
4. Block M0.7 of `01_setup.R` lists every input, says whether it's there, and says what to do if it isn't:

   | input | where |
   |---|---|
   | OCE panel `OCE_CallReport_YYYYMMDD.dta` (from 2000) | `data/` |
   | Stata crosswalk `fips_national_final_withpostCensus2000updates.dta` (core: never substitute it) | `data/` |
   | the 7 October list of the 463, `legacy_rural_cus_2026Q1.csv` | `data/reference/` |
   | ERS County Typology 2025, `erscountytypology2025edition.csv` (save it by hand) | `data/raw/` |
   | branch files, 2010Q3 on; **FOICU files, 2000Q2 on** (June and December before 2003); ATM files, 2012Q4 on | `data/branch_files/` (`01b_get_raw_files.R` fetches them) |
   | **FDIC Summary of Deposits, `ALL_YYYY.zip`, 2000 on** | `data/raw/sod/` (by hand, or `01b_get_raw_files.R`) |
   | Census key `CENSUS_API_KEY=...` (ACS fields, SAIPE, tract counts) | `.Renviron` (never in code) |
   | **the local-economy files** (below) | `data/raw/local_economy/` |
   | AgLending `all_in.dta` (optional: farm loans) | set `AG_FILE` in `01_setup.R` (M0.6) |

   The ERS code files, Census population (`co-est00int-tot.csv` for 2000–2009 too), gazetteer, ZIP, tract and adjacency files are downloaded on first use if they're missing. If the proxy blocks one, the message names the file to save by hand.

### The Version 2.0 inputs

All go in `data/raw/local_economy/`. Every one except the population is optional: without it, its columns stay empty and 10 WARNs, saying what to save where.

| source | file | where to get it |
|---|---|---|
| BLS LAUS (labour force, unemployment) | `laucnty00.xlsx` … `laucnty25.xlsx`, one per year | bls.gov/lau, "County data", labor force data by county, annual averages |
| BLS QCEW (establishments, jobs, wages) | `qcew/qcew_YYYY.csv`, one per year | `https://data.bls.gov/cew/data/api/YYYY/a/industry/10.csv`, saved under that name; or BLS's `YYYY_annual_by_industry.zip` (one or the other per year, never both: L2-LE-04) |
| BEA county income | `CAINC1.zip`, `CAINC4.zip` | apps.bea.gov/regional/downloadzip.htm |
| Census SAIPE (poverty, median household income) | `saipe.csv` | 10 asks the Census API with your key and saves the file |
| FHFA house prices | `hpi_at_county.xlsx` | fhfa.gov/data/hpi/datasets: the annual county index (all transactions) |
| 2020 Census tract counts (adults, American Indian and Alaska Native) | `tracts_pl2020.csv` | 11 asks the Census API and saves it |
| ACS tract veterans | `tracts_acs_veterans.csv` | 11 asks the Census API and saves it |

The S: drive is a network share, so a few steps take longer than on OneDrive: the first read of the panel in `03_callreport.R`, and each freeze in `13_freeze.R`. It's a shared drive: whoever has access to that folder can open the credit-union-level files in it (the OCE panel, the work folder, the builds).

## 2. Every session

1. Open `01_setup.R`, select everything and run it. It takes seconds and doesn't read the panel. It sets the folders, loads the tools, self-tests them and lists the inputs.
2. Open the script you want next and run it **block by block**. Every block starts with a line like `block("M2.3", "THE UNIVERSE GATE ...")`. Select from that line to the next one, then press Ctrl+Enter.
3. Read what it prints:
   - `[PASS]`: the fact holds.
   - `[WARN]`: a finding to read. It's usually a documented v1 number that has moved a little, a plausibility range, or an optional input that's missing. It doesn't block anything.
   - `[FAIL]`: a loud banner. R does **not** stop, so you can look at the objects. But the script's last line, `finish_script()`, won't save anything while a FAIL stands. Fix the cause and re-run the block: the new result replaces the FAIL.
   - `-- title --` tables (the lines marked `## LOOK`): the numbers to look at.
4. The last line of each script, `finish_script(...)`, saves its tables to the **work folder** `data/master_work/`. The next script starts with `need(...)`, which loads them from there. So you can stop after any script, close R, and carry on tomorrow: run `01_setup.R`, then open the next script.

`finish_script()` refuses to save if any block of the script wasn't run, or if any check FAILED. `need()` refuses to load from a script that hasn't finished, and warns if an earlier script was re-run after it.

### PLEASE CHECK AND CONFIRM: the review points

A check tests a rule the code knows. Some things only a person can judge: does this distribution look right, does this list of exceptions make sense, does this count match what you know? At **116** places the scripts hand that judgment to you (27 of them new in 2.0). Each one prints a banner, a table and a status line:

```
  +------------------------------------------------------------------------------
  | PLEASE CHECK AND CONFIRM   R03-07   Rural credit unions by quarter, 2019Q4-2022Q2 (around the blank county codes)
  | Look for: a smooth decline with no dip of about 30 in 2020Q2-2021Q1;
  | rural_est (assets of $1m or more) 565 at 2020Q1 and 549 at 2022Q1, as in v1
  +------------------------------------------------------------------------------
 quarter rural_all rural_est change
  ...
  | -> not confirmed yet. If it is right, type:  confirm("R03-07")
```

1. Read the table against the **Look for** line.
2. If it's right, type `confirm("R03-07")`, or add a note: `confirm("R03-07", note = "same as RQ1 table 2")`. That adds one line to `data/master_dev/review_signoff.csv`: the id, a fingerprint of the numbers you saw, your user name, the time and the note.
3. If it isn't right, don't confirm. Find out why before going on.

The confirmation belongs to the **numbers**, not to the run. When the block runs again with the same numbers, the banner says `confirmed by sdatta on ...`. If a number changed, it says `CHANGED since sdatta confirmed it` and asks again.

- `review_status()` counts the review points by script and status, and lists the ones still to check.
- `review_show("R03-07")` prints a point again, without re-running anything.
- `13_freeze.R` writes the **review book** into the build folder (`review_book.csv`, `review_book.md`, and each point's table in `reviews/`). It WARNs (L2-FR-09) while any point is unconfirmed.
- `15_load_master.R` says how many of the loaded build's points are confirmed. After loading, `review_show(id)` and `confirm(id)` work on the loaded build too.
- **Renumbered scripts, reused ids.** R09, R10 and R11 now belong to the new scripts 09, 10 and 11. The points of 12_reconcile, 13_freeze and 14_diff are R12, R13 and R14 (they were R09, R10 and R11). A point you confirmed under an old id will say CHANGED once.

`REVIEW_POINTS.md` lists all 116: where each one is, what it shows and what to look for.

## 3. The scripts

| script | module | makes | sandbox time |
|---|---|---|---|
| `00a_dir_creation.R` | — | once, before everything: creates the study's folders and says what goes in each | seconds |
| `00b_copy_inputs.R` | — | once, before 01, when the study folder moves | minutes |
| `01_setup.R` | M0 | first in every session: folders, packages, rules, self-test of the tools, the input list | seconds |
| `01b_get_raw_files.R` | — | right after 01, only when 01 lists missing files: NCUA branch, FOICU (from 2000Q2) and ATM files; FDIC SOD | — |
| `02_counties.R` | M1 | `county`, `county_series`: rural flags on both vintages, population, area, ERS typology | seconds |
| `03_callreport.R` | M2 | `cr`, `cu` from 2000. **The universe gate** (type 3 out; June and December only before 2003), **the county-code fill** and the 2000s county codes, entry types, penetration, **the biggest check** | 1 min (+ several for the first read of the real panel) |
| `04_sites.R` | M3 | `sites`, `offices_q`, `atms`, `atms_q`; **`foicu`** from 2000 with the TOM codes | 2 min |
| `05_banks.R` | M6 | `bank_branches`, `banks_q` (SOD from 2000); **`bank_flows`**: banks entering and leaving every county (RQ15) | 1 min |
| `06_access.R` | M7 | `tract_access`, `access`: distances and coverage within 10 miles and within the Fed distance | 3 min |
| `07_coverage.R` | M8 | `adjacency`, `coverage_summary` (the answer book, section 7) | 15 s |
| `08_census.R` | M9 | ACS fields on `county`, one per row of `census_registry.csv` (tribal and veteran fields new) | seconds |
| **`09_exits.R`** | M12 | **`cu_exits`, `cu_difficulty`**: how credit unions ended; difficulty and recovery (RQ16, `exits.R`) | 20 s |
| **`10_local_economy.R`** | M11 | **`county_year`, `cu_year`**: population, LAUS, QCEW, BEA, SAIPE, FHFA | 1 min |
| **`11_membership.R`** | M13 | **`tracts`, `cu_membership`, `cu_reach`, `county_members`**: tribal and veteran residents, penetration, members per resident, constructed potential members (`membership.R`) | 1–2 min |
| `12_reconcile.R` | M4 | cross-table checks, **the anchors** (65: 49 + 16 new) | 25 s |
| `13_freeze.R` | M5 | the versioned build folder `data/master_dev/master_vYYYYQn` (24 tables) | 1–2 min |
| `14_diff.R` | M10 | comparison with the previous build; publishes (`CURRENT`) | seconds |
| `15_load_master.R` | — | what every analysis runs first, in a fresh session | 30 s |
| `P1_profile_oce_panel.R`, `P2_match_public_accounts.R` | tools | not in the chain: learning from the internal panel (section 14) | minutes |

The rule files are:

- `helpers.R`: the tools (check(), need(), look(), review(), ...)
- `universe.R`: which credit unions, and which quarters (from 2000; June and December only before 2003)
- `geography.R`: which counties are rural; retired and split county codes
- `coverage.R`: what "covered" means (section 7)
- **`exits.R`**: what an exit is, its ending, distress, difficulty and recovery (section 5)
- **`membership.R`**: penetration, members per office and per resident, constructed potential members (section 5)
- `exit_codes.csv` and `tom_codes.csv`: what NCUA's outcome codes and TOM codes mean. **Both to confirm** (section 4)
- `expected_values.csv`: 90 documented numbers, each with its tolerance and source
- `census_registry.csv`: 37 ACS fields; add a row to add a field

## 4. Before the 2.0 numbers are used

1. **`exit_codes.csv`.** The panel's outcome codes (MC, AC, EC, SC, LC, L, P, PC, CA, CC) have no labels in the Stata file, so their meanings are a reading. Check each against the OCE codebook or the Stata do-file that builds `outcome`, and set `confirmed` to TRUE. Until then 09 WARNs (L5-EX-01). An exit carrying a code the file doesn't have FAILS 09 (L2-EX-01): add a row for it.
2. **`tom_codes.csv`.** The TOM codes (community, associational, occupational, state charter) come from two industry guides, not from NCUA. Check them against NCUA's own description if you have it, and set `confirmed` (R04-17).
3. **The 116 review points**, the 27 new ones above all (`REVIEW_POINTS.md`).

## 5. Version 2.0: the window and the new tables

**The window.** The panel runs from 2000Q2 (2000Q1 is a March report) to the latest quarter:

- **Semiannual before 2003.** Until 2003 the smaller credit unions filed only in June and December, so `apply_universe()` drops every March and September report before 2003; the panel holds June and December only for 2000–2002. Two locks keep it that way: `assert_universe()`, and 03's check that no quarter falls more than 5% below its neighbours.
- **County codes that changed in the 2000s.** Clifton Forge city (51560) becomes Alleghany County (51005). The three Southeast Alaska areas split in 2007–2008 go to the successor the credit union (or bank office) reports itself after the split, or the larger successor (`geography.R`, G.6b; R03-24 and R05-07 list every case).

| table | one row per | what |
|---|---|---|
| `foicu` | credit union × quarter (2000Q2 on) | NCUA's FOICU: charter type, year opened, TOM code and group, `in_cr` |
| `bank_flows` | county × SOD year | banks and bank offices, entering (de novo apart), leaving (gone apart), opened, closed, changed hands (RQ15) |
| `cu_exits` | exit | outcome code and meaning, reason, successor, health in the last year, **the ending**, condition at exit and 1–5 years before, whether the county kept an office (RQ16) |
| `cu_difficulty` | difficulty episode | start, end, condition at the start, **where it stood 3 and 5 years later** (RQ16) |
| `county_year` | county × year (2000 on) | population, LAUS, QCEW, BEA, SAIPE, FHFA; growth rates |
| `cu_year` | credit union × year | its headquarters county's economy (`hq_*`), its offices' counties weighted by offices (`ow_*`, 2010 on), bank flows at its headquarters |
| `tracts` | 2020 census tract | residents, adults, American Indian and Alaska Native residents, veterans, Fed distance, miles to the nearest office |
| `cu_membership` | credit union × year | members, potential members, **penetration**, offices, members per office, TOM group, flags |
| `cu_reach` | credit union × reach period | the adults within the Fed distance of its offices, **shared by members** (constructed potential members), against reported potential members |
| `county_members` | county × year | members per resident: by headquarters, and office-weighted |

**The endings (RQ16, `exits.R`).** An exit is a credit union whose last report is before the panel's last quarter. Charter conversions and renumberings aren't exits: the credit union goes on under a new number. One that became privately insured left the universe ("left the universe: privately insured"). Each exit is then:

- a **healthy merger** (voluntary, not distressed in its last year)
- a **distressed merger** (voluntary but distressed, or assisted, emergency or supervisory)
- **closed** (liquidation, or purchase and assumption)
- **other or not recorded**

Distressed: average net worth under 7%, or average ROA under 0, over the last four quarters. **Difficulty** at a year end: net worth under 7%, or losses this year end and the one before.

**Potential members (`membership.R`).** Reported potential members under 100 count as not reported, and penetration = members / reported potential members. The constructed measure is the adults of the tracts within the Fed distance (2/5/10 miles) of a credit union's offices, each tract shared among the credit unions reaching it in proportion to their members. It measures the market an office network can serve, not a field of membership, so it means least for occupational charters (flagged by the TOM code).

```r
## RQ16: how rural credit unions ended, by period
cu_exits |> filter(rural_last == 1, scope_last == "state_or_dc") |> count(period, ending)
## RQ16: rural first difficulty episodes, where they stood 3 years on
cu_difficulty |> filter(rural_start == 1, episode_number == 1) |> count(status_3y)
## RQ15: rural counties that lost their last bank, by year
bank_flows |> filter(rural24 == 1, banks == 0, banks_before > 0) |> count(year)
## M11: rural credit unions' headquarters-county unemployment, 2024
cu_year |> filter(rural == 1, year == 2024) |> summarise(median(hq_unemployment_rate, na.rm = TRUE))
## Penetration of rural credit unions, latest year, by field type
cu_membership |> filter(rural == 1, year == max(year), !flag_potential_missing) |> group_by(tom_group) |> summarise(median(penetration))
```

**Rebuilding Version 1.0.** Set `first_year = 2010` in `universe.R`, `SOD_FIRST_YEAR <- 2010` and `FOICU_FIRST_QUARTER <- "2010Q3"` in `01_setup.R`. The sandbox did this and got every Version 1.0 table, column and anchor exactly as the 9 December code makes them.

## 6. The two headline numbers

At 2026Q1 there are **474 rural credit unions of every size**: 467 in the states and 7 in the US Virgin Islands and Guam. This is the institution count. **463 of them have $1 million or more**: this is the regression sample and the 7 October list. The 11 between are under $1 million. Both are anchors (`rural_cus_ref_all`, `rural_cus_ref_est`). The biggest check (03, M2.13) requires the 463 to be exactly the institutions on the 7 October list, and checks 474, 467, 7, 5, 2 and 11 as exact counts. Version 2.0 changes neither number: the window reaches back, and the reference quarter stays 2026Q1.

## 7. Coverage: the four definitions and the answer book

`coverage.R` defines coverage once, the same way for credit unions and for banks. Coverage starts in 2010Q3, with the branch files:

| | definition | describes | made in |
|---|---|---|---|
| 1 | **in the county**: an office in the county that quarter | counties | 07 |
| 2 | **in or next to the county**: an office in the county or in a county that borders it | counties | 07 |
| 3 | **within 10 miles**: the nearest office within 10 miles (straight line) of where people live (2020 tract population centres) | residents | 06 |
| 4 | **within the Fed distance**: 10 miles rural, 5 suburban, 2 urban (the Fed's banking-desert rule). In every rural county this is 10 miles, so 3 and 4 agree there | residents | 06 |

For each definition there are seven categories, so unions and intersections are already worked out:

- **no credit union**; **no bank**
- **no depository (neither)**: where the two gaps intersect
- **missing at least one**: the union of the two gaps
- **credit union only**; **bank only**; **both**

For definitions 3 and 4, a county counts in a category when more than half its residents are in it (v1's maps used the same rule).

Things to know:

- **Credit union offices are those of every size.** The v1 comparisons use the $1m-and-over offices, as v1 did.
- **Bank offices** are SOD main offices and full-service branches, from the latest 30 June at or before the quarter.
- **ATMs never count**, for either (section 8).
- **Connecticut** is left out of definitions 1, 2 and 4 (its tracts and its offices use different county geographies since 2022). Its residents count in definition 3. It's never rural.

**Where the answers are:**

- `coverage_summary`, the answer book: one line per quarter × group (rural / not rural / all) × definition × category, with the counties, the residents and the base of each share. It's also written as `coverage_summary.csv` in every build folder.
- `access`: the same definitions county by county.
  - definitions 1 and 2: `cu_in_county`, `bank_in_county`, `any_`, `both_`, `mix_in_county`, `cu_nearby`, …, `reach_cu` (in the county / next door only / none in or next to)
  - definitions 3 and 4: `residents_no_cu_10mi`, `residents_cu_only_fed`, …, `mostly_no_cu_10mi`
- `tract_access`: definitions 3 and 4 tract by tract (`cu_within_10mi`, `mix_fed`, …), for any other grouping. Version 2.0's `tracts` adds each tract's tribal and veteran residents.

```r
## How many rural counties have a credit union office but no bank branch?
coverage_summary |> filter(quarter == "2026Q1", group == "rural",
                           definition == "in the county", category == "credit union only")
## Which ones?
access |> filter(period == label_to_index("2026Q1"), rural24 == 1, mix_in_county == "credit union only")
## Rural residents with no depository within 10 miles, every quarter
coverage_summary |> filter(group == "rural", definition == "within 10 miles", category == "no depository (neither)")
```

07 checks every coverage column against its definition a second way (31 identities), and `15_load_master.R` repeats that check on every load.

## 8. ATMs: kept apart, never counted

Every count in the analysis counts **offices: headquarters and branches**. For credit unions those are the Corporate Office and Branch Office sites of NCUA's branch file (`MainOffice` marks the headquarters). For banks they're the SOD main offices and full-service branches. ATMs are kept apart, for questions:

| where | what |
|---|---|
| `sites$has_atm` | the office has an ATM on site (2012Q4 on) |
| `offices_q$offices_with_atm` | per county and quarter, the offices with an ATM |
| `atms` | one row per ATM **location** per quarter (2012Q4 on): at the headquarters / at a branch / a standalone ATM / a site missing from the branch file |
| `atms_q` | per county and quarter: `atm_locations`, `atms_at_offices`, `atms_not_at_office` |
| `access$cu_atm_locations`, `cu_atms_not_at_office` | the same next to the coverage columns. No coverage definition reads them |
| anchors | `atm_locations_latest`, `rural_atm_locations_latest`, `rural_offices_with_atm_latest`, `rural_atms_not_at_office_latest`, `rural_counties_atm_but_no_office` |

What the ATM numbers are, and aren't:

- A row is a **location, not a machine**. Credit unions don't have to report every ATM, and shared-network ATMs aren't there. Treat the counts as a floor.
- **Banks:** the FDIC Summary of Deposits lists no ATMs, so there's no bank ATM variable. `bank_branches$office_kind` labels every SOD office, and only headquarters and full-service branches count.
- Members per office (`membership.R`) divides by offices, never ATMs.

If a quarter's ATM file is missing, the build still runs: 01 and 04 WARN, `has_atm` falls back on the branch file's own flag where there is one, and that quarter's ATM columns are empty.

## 9. A new quarter (for example 2026Q2)

1. Put the new `OCE_CallReport_YYYYMMDD.dta` in `data/`. The newest file is used; the quarter comes from the data.
2. Run `01_setup.R`. If the inventory lists the new quarter's branch, FOICU or ATM files as missing, run `01b_get_raw_files.R`.
3. Run 02 to 14 as usual. The build is named `master_v2026Q2`. `14_diff.R` compares it with the published build using the new-quarter tolerances, then publishes it.

The first 2.0 build is the exception: its window changed (2010Q1 → 2000Q2), so many anchors and tables move. `14_diff.R` says so next to each one. Read `build_diff.csv`, then set `PUBLISH_DESPITE_DRIFT <- TRUE` and run its last two blocks (M10.3 and M10.4) again.

## 10. Where things go

- `data/master_work/`: the hand-over between scripts. It's safe to delete; the scripts rebuild it.
- `data/master_dev/master_vYYYYQn/`: a frozen build, never overwritten (a second build of the same quarter becomes `_b2`). It holds:
  - the 24 tables and `manifest.csv` (their md5)
  - `coverage_summary.csv`, `exit_codes_used.csv` and `local_sources.csv`
  - `inputs.csv`, `checkpoints.csv`, `anchors.csv`/`.md`, `codebook.csv`/`.md`, `build_notes.md`, `build_settings.rds` (the window, `VERSION = 2.0`), `build_diff.csv` (what 14 found moved)
  - the review book, the code that made it, and the 7 Oct list
- `data/master_dev/CURRENT`, `build_history.csv`, `review_signoff.csv`.
- Production (June 2027) will use `data/master/`. Nothing here writes there.

## 11. Analyses

In a fresh session, run `source("S:/Projects/Rural Coverage/ROAD Act Rural Depository Study/Version2_CU&Banks/Analysis/code/master_dev/15_load_master.R")`. **This is the new name**: the RQ scripts that sourced `12_load_master.R` need the new line. It:

- checks the fingerprints and loads the 24 tables (the 14 of Version 1.0 from older builds)
- re-runs the gates: universe, geography, coverage, exits, FOICU, and the biggest check
- says how many of the build's review points are confirmed
- warns about objects named like a column (the `first_q` trap)

`anchor("rural_stopped_operating")` reads an anchor; `register_result(rq, key, value, note)` records a quoted number. Set `CONVERT_TO_DATA_TABLE <- TRUE` first for the older data.table scripts.

## 12. If something stops

- "has no finished outputs in the work folder": run the named script to its last line.
- A `[FAIL]` with a number: the line shows what this build found and what it should be. The tables printed just above it show where the difference comes from.
- **L2-EX-01** (09): an exit carries an outcome code `exit_codes.csv` doesn't have. Add a row (meaning, group, `confirmed = FALSE`) and re-run 09.
- **L2-LE-03 / L2-LE-04** (10): a LAUS or QCEW year is in two files. Keep one and re-run 10.
- **L1-LE-04** (10): a BEA line no longer says what the code expects (BEA renumbered it). Send the description it printed.
- A download refused: save the file by hand under the exact name printed, and re-run the block.
- A column the code expects isn't in a real file: the script prints the columns it found. Send them over.
- `14_diff.R` says columns were lost or changed type, or the window changed: if it was on purpose, read `build_diff.csv`, set `PUBLISH_DESPITE_DRIFT <- TRUE` and run M10.3 and M10.4 again.

## 13. What the sandbox tested

Everything in this version ran end to end on a synthetic copy of the study folder: 706,539 panel rows from 2000, every new input in its published layout, and the traps of the 2000s. The final chain had 0 FAIL. The 2.0 code in Version 1.0's window reproduced the 9 December build exactly. The new tables were rebuilt independently in Python and agreed on all 40 comparisons. 32 planted mistakes were all caught. `TEST_REPORT.md` has the details.

## 14. Learning from the internal panel: P1 and P2

The public build (June 2027) has to reproduce the OCE panel from NCUA's public files. Two tools, run on the VM, collect what that needs without any credit-union-level data leaving it. Both start after `01_setup.R` and write to `output/`. Both are unchanged from 9 December.

- **`P1_profile_oce_panel.R`** writes `output/oce_profile_YYYY-MM-DD/`: every column's type, Stata label and value labels, how full it is each year, quarterly sums and medians (charter types 1–2, and 3 apart), the categories of the coded columns, and diagnostics of the identifiers, gaps, county code 0 and the exit fields. Its value labels of `outcome` and `reason` are what `exit_codes.csv` needs confirming against.
- **`P2_match_public_accounts.R`** needs the NCUA ZIPs that `01b_get_raw_files.R` keeps. For each numeric OCE column it looks for the public account, or ratio of accounts, that reproduces it credit union by credit union, in the quarters you choose (`QUARTERS_TO_MATCH`). It writes `output/oce_recipes_YYYY-MM-DD/recipes.csv`.

Both end with a privacy check. Zip the two folders and send them back.
