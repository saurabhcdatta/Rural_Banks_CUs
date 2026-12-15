## ============================================================================
## 01_setup.R  (module M0)  --  run this FIRST in every R session
## ============================================================================
## Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA Office of the Chief Economist
## VERSION 2.0 -- DEVELOPER VERSION, 14 December 2026 (Version 1.0: 8-9 December).
## Version 2.0 adds: data back to 2000, banks from 2000 with their entries and
## exits (RQ15), how each credit union ended and difficulty episodes (RQ16),
## tribal and veteran fields, membership penetration and constructed potential
## members, and the local-economy panel (M11). The production version follows
## in June 2027.
##
## HOW THIS BUILD IS RUN  (there is no "run all")
##   Open one script at a time, in number order. Run it block by block: put the
##   cursor in a block, select from its  block("...")  line to the next one,
##   press Ctrl+Enter, and READ what it prints before going on.
##     - Every block prints what it made and checks it: [PASS] / [WARN] / [FAIL]
##       lines, and tables under  -- titles --  (the lines marked ## LOOK).
##     - A FAIL prints a loud banner. The script does not stop, so you can look
##       at the objects; but finish_script() at the end will not save anything
##       while a FAIL stands. Fix, re-run the block, and the FAIL is replaced.
##     - finish_script() saves the script's tables to the WORK FOLDER
##       (data/master_work). The next script starts with need(...), which loads
##       them from there. So you can stop after any script, close R, and carry
##       on tomorrow: run this file, then open the next script.
##
## THE RUN ORDER  (the file names sort in this order; Version 2.0 added 09, 10 and 11)
##   ONCE, when setting up:
##   00a_dir_creation      creates the study's folders and says what goes in each
##   00b_copy_inputs       copies the inputs from the old folder (only when the study folder moves)
##   EVERY R SESSION, FIRST:
##   01_setup       (M0)  this file: folders, packages, the rules, the tools, the input list
##   ONLY WHEN 01's INPUT LIST SHOWS MISSING FILES, right after 01 in the same session:
##   01b_get_raw_files     NCUA branch, FOICU and ATM files; FDIC SOD
##   THE BUILD, one script after another (a new session starts again with 01_setup):
##   02_counties    (M1)  county: rural flags (2024 and 2013 codes), population, area, ERS typology
##   03_callreport  (M2)  cr (one row per credit union per quarter, 2000 on) and cu (one row per credit union)
##                        -- THE UNIVERSE GATE (type 3 out) and THE BIGGEST CHECK (474 / the 463)
##   04_sites       (M3)  sites (every office, every quarter) and offices_q (county office counts);
##                        atms and atms_q (ATM locations: kept for questions, NEVER counted as offices)
##   05_banks       (M6)  bank_branches, banks_q and bank_flows (FDIC Summary of Deposits, 2000 on;
##                        banks entering and leaving each county: RQ15)
##   06_access      (M7)  tract_access and access: miles from every census tract to the nearest office;
##                        coverage definitions 3 and 4 (within 10 miles; within the Fed distance)
##   07_coverage    (M8)  adjacency; coverage definitions 1 and 2 (in the county; in or next to it);
##                        coverage_summary, the answer book
##   08_census      (M9)  ACS fields on the county table, one per row of census_registry.csv
##   09_exits       (M12) cu_exits (how each credit union ended) and cu_difficulty (episodes): RQ16
##   10_local_economy (M11) county_year (population, jobs, income, poverty, house prices) and
##                        cu_year (each credit union's local economy, headquarters and office-weighted)
##   11_membership  (M13) tracts (adults, tribal and veteran residents), cu_reach (constructed
##                        potential members) and county_members (members per resident)
##   12_reconcile   (M4)  do the tables agree; entry types; the ANCHORS            (was 09)
##   13_freeze      (M5)  the versioned build folder, manifest, codebook            (was 10)
##   14_diff        (M10) compares with the previous build; publishes            (was 11)
##   ANALYSES, in a fresh session (no 01 needed):
##   15_load_master       what every analysis runs first: loads the published build (was 12)
##
## THE FILES THAT HOLD THE RULES  (nothing else may define these things)
##   universe.R           which credit unions: charter types 1 and 2, from 2000, June and
##                        December only before 2003, no asset floor
##   geography.R          which counties are rural: 2024 codes 3, 6, 7, 8, 9; Alaska fold; Connecticut;
##                        retired county codes and the Alaska splits of 2007-2008
##   coverage.R           what "covered" means: in the county, in or next to it, within 10 miles,
##                        within the Fed distance -- for credit unions, banks, either and both
##   exits.R              how a credit union ended; what "difficulty" and "recovered" mean (RQ16)
##   membership.R         penetration, members per office and per resident, constructed potential members
##   expected_values.csv  every documented number the build is held to (v1 results), with its source
##   census_registry.csv  the ACS fields (one row each)
##   exit_codes.csv       the meaning of each NCUA outcome code (a reading to confirm)
##   tom_codes.csv        the meaning of each FOICU TOM_CODE (field-of-membership type; to confirm)
## ============================================================================

## Before the first block: where the code is, and the tools ---------------------
## These lines run first (select from here to the first block and Ctrl+Enter).
## CHANGE ONLY ROOT if the study folder moves (and LOADER_ROOT in 15_load_master.R).
## Since 9 December 2026 the study folder is on the S: drive (File Explorer shows
## it as "ECONOMIST (\\HQWINFS1)"); until then it was C:/Users/sdatta/OneDrive - NCUA/Rural_CUs.
## Under ROOT:  code/master_dev (these scripts), data (inputs, work folder,
## builds), output. 01 creates the folders; 00b_copy_inputs.R copies the inputs
## across from the old folder, once.
ROOT <- "S:/Projects/Rural Coverage/ROAD Act Rural Depository Study/Version2_CU&Banks/Analysis"
if (exists("ROOT_FOR_TESTING")) ROOT <- ROOT_FOR_TESTING      # used only by the sandbox tests
CODE_DIR <- file.path(ROOT, "code", "master_dev")
DATA_DIR <- file.path(ROOT, "data")
if (!dir.exists(ROOT)) stop("The study folder is not there: ", ROOT,
                            "\n  If it is on S:, open S: in File Explorer once (that reconnects the drive), then run this line again.", call. = FALSE)
if (!file.exists(file.path(CODE_DIR, "helpers.R"))) stop("The scripts are not in ", CODE_DIR,
                                                        "\n  Unzip master_dev into ", file.path(ROOT, "code"), " so that ", file.path(CODE_DIR, "01_setup.R"), " exists.", call. = FALSE)
WORK_DIR <- file.path(DATA_DIR, "master_work")                 # hand-over between scripts (developer version)
STOP_ON_FAIL <- FALSE       # developer setting: a FAIL prints loudly, R does not stop; finish_script() refuses to save
source(file.path(CODE_DIR, "helpers.R"))                       # check(), block(), need(), look(), ... (the only functions)
source(file.path(CODE_DIR, "universe.R"))                      # which credit unions
source(file.path(CODE_DIR, "geography.R"))                     # which counties are rural
source(file.path(CODE_DIR, "coverage.R"))                      # what "covered" means
source(file.path(CODE_DIR, "exits.R"))                         # how a credit union ended; difficulty (Version 2.0)
source(file.path(CODE_DIR, "membership.R"))                    # penetration; constructed potential members (Version 2.0)
start_script("01_setup")

## M0.1  Packages ---------------------------------------------------------------
block("M0.1", "Packages: check they exist (nothing is ever installed)")
NEEDED_PACKAGES <- c("dplyr", "tidyr", "data.table", "haven", "readxl", "jsonlite", "sf")
package_versions <- data.frame(package = NEEDED_PACKAGES, version = NA_character_)
for (i in seq_along(NEEDED_PACKAGES)) {
  if (!requireNamespace(NEEDED_PACKAGES[i], quietly = TRUE)) stop("Package not available on this machine: ", NEEDED_PACKAGES[i])
  package_versions$version[i] <- as.character(packageVersion(NEEDED_PACKAGES[i]))
}
suppressPackageStartupMessages(library(dplyr))     # the verbs: filter, mutate, summarise, left_join, ...
look(package_versions, "packages")                                                              ## LOOK
cat(" ", R.version.string, "\n")

## M0.2  Where everything lives ---------------------------------------------------
## WHAT: the folders, set once here and used by every script.
##   WORK_DIR   what each script saves for the next one (safe to delete: the scripts rebuild it)
##   MASTER_DIR the frozen DEVELOPER builds (13_freeze). Production builds will
##              go to data/master in June 2027; this folder never touches it.
block("M0.2", "Folders")
CACHE_DIR     <- file.path(DATA_DIR, "raw")                   # downloaded or hand-saved public files
BRANCH_DIR    <- file.path(DATA_DIR, "branch_files")          # branch_YYYYQn.txt, foicu_YYYYQn.txt and atm_YYYYQn.txt
NCUA_ZIP_DIR  <- file.path(DATA_DIR, "raw", "ncua_zips")      # the quarterly NCUA ZIPs, kept for the public Call Report build
SOD_DIR       <- file.path(DATA_DIR, "raw", "sod")            # FDIC Summary of Deposits, one file per year
ACS_DIR       <- file.path(DATA_DIR, "raw", "acs")            # data.census.gov CSVs, only if the Census API is blocked
REFERENCE_DIR <- file.path(DATA_DIR, "reference")             # the 7 Oct list of the 463 (legacy_rural_cus_2026Q1.csv)
MASTER_DIR    <- file.path(DATA_DIR, "master_dev")            # frozen developer builds
OUT_DIR       <- file.path(ROOT, "output")
for (folder in c(CACHE_DIR, BRANCH_DIR, NCUA_ZIP_DIR, SOD_DIR, ACS_DIR, REFERENCE_DIR, WORK_DIR, MASTER_DIR, OUT_DIR)) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
}
look(data.frame(folder = c("ROOT", "CODE_DIR", "DATA_DIR", "WORK_DIR", "MASTER_DIR"),
                path   = c(ROOT, CODE_DIR, DATA_DIR, WORK_DIR, MASTER_DIR),
                exists = dir.exists(c(ROOT, CODE_DIR, DATA_DIR, WORK_DIR, MASTER_DIR))), "folders")   ## LOOK

## M0.3  The expected values -----------------------------------------------------------
## WHAT: every documented number the build is held to (the v1 results of the
## Part 2 work, the ERS tables, the 7 Oct list), with its tolerance, whether a
## miss FAILS (hard) or WARNS (soft), and its source.
block("M0.3", "The table of expected values")
EXPECTED <- read.csv(file.path(CODE_DIR, "expected_values.csv"), stringsAsFactors = FALSE)
EXPECTED$hard <- as.logical(EXPECTED$hard)
cat("  expected_values.csv:", nrow(EXPECTED), "documented numbers;", sum(EXPECTED$hard, na.rm = TRUE), "hard (a miss FAILS),",
    sum(!EXPECTED$hard, na.rm = TRUE), "soft (a miss WARNS)\n")                                       ## LOOK
check(!any(duplicated(EXPECTED$key)), "L1-IN-01", "every key in expected_values.csv is unique")
check(all(!is.na(EXPECTED$value) & !is.na(EXPECTED$tolerance) & !is.na(EXPECTED$hard)), "L1-IN-02",
      "every row of expected_values.csv has a value, a tolerance and hard TRUE/FALSE")

## M0.4  Self-test of the tools and the rules --------------------------------------
## WHAT: every tool the build relies on is tested on cases whose answer is
## known. These are the traps found in Part 2 and in October, written as tests.
## CHECK: all PASS. A FAIL here means a rule file or helpers.R was edited.
block("M0.4", "Self-test of the tools and the rules (known answers)")
check(quarter_label(quarter_index(2013, 4)) == "2013Q4" & quarter_label(quarter_index(2014, 1)) == "2014Q1",
      "L1-IN-03", "quarter labels: the fourth quarter stays in its own year", quarter_label(quarter_index(2013, 4)), "2013Q4")
check(quarter_index(2026, 1) == 8105 & label_to_index("2026Q1") == 8105, "L1-IN-04", "2026Q1 is quarter index 8105",
      quarter_index(2026, 1), 8105)
check(stata_quarter_to_index(264) == 8105 & stata_quarter_to_index(0) == quarter_index(1960, 1), "L1-IN-05",
      "Stata quarter 264 (= 2026q1) converts to 8105", stata_quarter_to_index(264), 8105)
check(county_name_key("Franklin city") != county_name_key("Franklin County"), "L1-IN-06",
      "county-name key keeps Virginia's independent cities distinct", county_name_key("Franklin city"))
check(county_name_key("St. Louis County") == county_name_key("SAINT LOUIS") & is.na(county_name_key(NA)), "L1-IN-07",
      "county-name key: 'St. Louis County' = 'SAINT LOUIS'; no name gives no key", county_name_key("St. Louis County"))
check(identical(UNIVERSE$charter_types, c(1, 2)) & UNIVERSE$asset_floor == 0 & UNIVERSE$est_floor == 1e6 &
        QUARTERLY_COMPLETE_FROM == 2003 & identical(SEMIANNUAL_QUARTERS, c(2, 4)), "L1-IN-08",
      "universe.R: charter types 1 and 2 only, no asset floor, est_sample at $1m, June and December only before 2003")
test_cr <- data.frame(cu_number = 1:6, cu_type = c(1, "2", 3, "3", NA, 2), year = c(2015, 2015, 2015, 2015, 2015, UNIVERSE$first_year - 1),
                      quarter = 1, assets_tot = c(5e5, 2e6, 9e6, 1e7, 3e6, 4e6))
test_kept <- apply_universe(test_cr)
check(identical(sort(test_kept$cu_number), c(1L, 2L)) & identical(test_kept$est_sample, c(FALSE, TRUE)), "L1-IN-09",
      paste0("apply_universe() on a test table: types 3 (number or text), missing type and rows before ", UNIVERSE$first_year, " go; est_sample right"),
      paste(test_kept$cu_number, collapse = ","), "1,2")
test_semi <- data.frame(cu_number = 1:5, cu_type = 1, year = c(2001, 2001, 2002, 2003, 2003), quarter = c(1, 2, 3, 1, 3), assets_tot = 5e6)
test_semi <- test_semi[test_semi$year >= UNIVERSE$first_year, ]                  # (with first_year 2010 nothing before 2003 is left to test)
semi_kept <- apply_universe(test_semi)$cu_number
semi_want <- test_semi$cu_number[test_semi$year >= QUARTERLY_COMPLETE_FROM | test_semi$quarter %in% SEMIANNUAL_QUARTERS]
check(identical(sort(semi_kept), sort(semi_want)), "L1-IN-24",
      "apply_universe(): a March or September report before 2003 goes; June before 2003 and every quarter of 2003 stay",
      paste(semi_kept, collapse = ","), paste(semi_want, collapse = ","))
check(fold_alaska("02063") == "02261" & fold_alaska("02066") == "02261" & fold_alaska("02020") == "02020", "L1-IN-10",
      "Alaska fold: 02063 and 02066 become 02261, nothing else changes")
check(identical(fix_old_fips(c("46113", "51515", "51560", "01001")), c("46102", "51019", "51005", "01001")), "L1-IN-11",
      "retired county codes are mapped (Shannon -> Oglala Lakota, Bedford city -> Bedford County, Clifton Forge -> Alleghany)")
check(identical(split_successor(c("02232", "02232", "02280", "02201", "01001"), c("02230", NA, "02105", "02130", NA)),
                c("02230", "02105", "02195", "02130", "01001")), "L1-IN-25",
      "Alaska splits: a successor the credit union itself reports later wins; otherwise the larger successor; other codes unchanged",
      paste(split_successor(c("02232", "02232", "02280", "02201", "01001"), c("02230", NA, "02105", "02130", NA)), collapse = ","))
check(identical(fed_class_from_uic24(c(1, 2, 3, 4, 5, 9)), c("urban", "rural", "rural", "suburban", "rural", "rural")),
      "L1-IN-12", "Fed class: code 1 urban, code 4 (small metro) suburban, every non-metro code rural",
      paste(fed_class_from_uic24(c(1, 2, 3, 4, 5, 9)), collapse = ","))
check(identical(is_rural_2024(1:9), as.integer(c(0, 0, 1, 0, 0, 1, 1, 1, 1))) &
        identical(is_rural_2013(1:12), as.integer(c(0, 0, 0, 1, 0, 1, 1, 1, 1, 1, 1, 1))), "L1-IN-13",
      "rural code sets: 2024 = 3,6,7,8,9 and 2013 = 4,6-12")
check(sum(ERS_PUBLISHED_COUNTS_2024$expected[RURAL_CODES_2024]) == ANCHOR_RURAL_COUNTIES, "L1-IN-14",
      "ERS published counts for the rural codes add up to 1,556", sum(ERS_PUBLISHED_COUNTS_2024$expected[RURAL_CODES_2024]), 1556)
nyc_to_la <- miles_between(-74.0060, 40.7128, -118.2437, 34.0522)
check(abs(nyc_to_la - 2445.6) < 3, "L1-IN-15", "miles_between: New York to Los Angeles is about 2,446 miles (checked against sf)",
      round(nyc_to_la, 1), 2445.6)
check(identical(coverage_mix(c(TRUE, TRUE, FALSE, FALSE, NA), c(TRUE, FALSE, TRUE, FALSE, TRUE)),
                c("both", "credit union only", "bank only", "neither", NA)) &
        identical(coverage_reach(c(TRUE, FALSE, FALSE), c(TRUE, TRUE, FALSE)), c("in the county", "next door only", "none in or next to")) &
        COVERAGE_MILES == 10 & MOSTLY_SHARE == 0.5, "L1-IN-21",
      "coverage.R: the four-way mix and the reach on known cases; 10 miles; 'more than half'")
check(identical(yes_no_flag(c("1", "0", "Y", "No", " yes ", "", "?", NA)), c(TRUE, FALSE, TRUE, FALSE, TRUE, NA, NA, NA)), "L1-IN-23",
      "yes_no_flag (NCUA site flags): 1/Y/Yes are TRUE, 0/N/No are FALSE, blank or anything else stays empty")
check(identical(exit_ending(c("voluntary merger", "voluntary merger", "assisted merger", "closed", "conversion or cancellation", NA),
                            c(FALSE, TRUE, FALSE, TRUE, FALSE, TRUE)),
                c("healthy merger", "distressed merger", "distressed merger", "closed", "other or not recorded", "other or not recorded")) &
        identical(in_difficulty(c(6.9, 7, 12, 12, NA), c(1, -0.1, -0.2, -0.2, -1), c(1, -0.3, 0.1, -0.1, -1)), c(TRUE, TRUE, FALSE, TRUE, TRUE)) &
        identical(status_after(c(8000L, 8000L, 8000L, 8000L, 8100L), 3, c(8005L, 8020L, 8020L, 8020L, 8120L), c(NA, 7.5, 6.9, NA, 8), c(NA, 0, 1, NA, 1), 8105L),
                  c("exited", "recovered", "still struggling", NA, NA)), "L1-IN-26",
      "exits.R on known cases: the four endings; difficulty = net worth under 7% or losses two year-ends running; recovered / exited / still struggling / not yet known")
check(identical(valid_potential(c(99, 100, NA, 5e4)), c(NA, 100, NA, 5e4)) &
        isTRUE(all.equal(share_by_members(c(1000, 1000, 900), c(30, 0, 0), c(100, 0, 0), c(2, 3, 3)), c(300, 1000 / 3, 300))), "L1-IN-27",
      "membership.R on known cases: potential members under 100 count as not reported; a tract's adults are shared by members (equally when nobody has members)")

## M0.5  The Call Report panel: which file ----------------------------------------
## WHAT: the credit-union panel comes from one of two sources, with the same
## column names, so nothing downstream changes:
##   "oce"     the internal OCE panel: OCE_CallReport_YYYYMMDD.dta in DATA_DIR, the date
##             being the quarter's last day: OCE_CallReport_20260331.dta is the 2026Q1 panel
##   "public"  a panel built from NCUA's public quarterly ZIPs: public_panel_YYYYQn.rds
## WHICH FILE: the one whose NAME carries the latest date (for "public", a quarter
## counts as its last day). A file whose name carries no date -- a copy or a backup,
## such as OCE_CallReport_backup.dta -- is listed and IGNORED. Two files with the
## same latest date stop the script: it will not guess between them. To use a
## different file, type its name in PANEL_FILE_NAME.
## The quarter the data END in is read from the data itself in 03_callreport.R;
## the quarter from the name is only for the readiness list below (and 03 compares
## the two: L2-CR-06).
## CHECK: the file marked USED is the one you intend, for the quarter you mean to build.
block("M0.5", "The Call Report panel file")
PANEL_SOURCE    <- "oce"
PANEL_FILE_NAME <- ""        # "" = the latest date; or type one name from the list, e.g. "OCE_CallReport_20260331.dta"
if (PANEL_SOURCE == "oce") {
  panel_files <- list.files(DATA_DIR, pattern = "^OCE_CallReport_.*\\.dta$", full.names = TRUE)
} else if (PANEL_SOURCE == "public") {
  panel_files <- list.files(DATA_DIR, pattern = "^public_panel_.*\\.rds$", full.names = TRUE)
} else {
  stop("PANEL_SOURCE must be 'oce' or 'public'")
}
if (length(panel_files) == 0) stop("No panel file for PANEL_SOURCE = '", PANEL_SOURCE, "' in ", DATA_DIR)

## The date each file's name carries, as text "YYYYMMDD" (NA when there is none)
panel_list <- data.frame(path = panel_files) |>
  mutate(file     = basename(path),
         size_GB  = round(file.size(path) / 1e9, 2),
         modified = format(file.mtime(path), "%Y-%m-%d %H:%M"))
if (PANEL_SOURCE == "oce") {
  panel_list <- panel_list |>                       # OCE_CallReport_20260331.dta -> "20260331"
    mutate(date_text = if_else(grepl("[0-9]{8}", file), sub("^.*?([0-9]{8}).*$", "\\1", file, perl = TRUE), NA_character_))
} else {
  panel_list <- panel_list |>                       # public_panel_2026Q1.rds -> "2026Q1" -> its last day "20260331"
    mutate(quarter_text = if_else(grepl("[0-9]{4}Q[1-4]", file), sub("^.*?([0-9]{4}Q[1-4]).*$", "\\1", file, perl = TRUE), NA_character_),
           date_text    = if_else(is.na(quarter_text), NA_character_,
                                  paste0(substr(quarter_text, 1, 4), c("0331", "0630", "0930", "1231")[as.integer(substr(quarter_text, 6, 6))]))) |>
    select(-quarter_text)
}

## The date, its quarter, and which file is used
panel_list <- panel_list |>
  mutate(date_in_name      = as.Date(date_text, format = "%Y%m%d"),          # NA: no date in the name, or not a real date
         quarter_from_name = if_else(is.na(date_in_name), NA_character_,
                                     paste0(format(date_in_name, "%Y"), "Q", (as.integer(format(date_in_name, "%m")) - 1) %/% 3 + 1)))
latest_date <- if (any(!is.na(panel_list$date_in_name))) max(panel_list$date_in_name, na.rm = TRUE) else as.Date(NA)
panel_list <- panel_list |>
  mutate(note = case_when(PANEL_FILE_NAME != "" & file == PANEL_FILE_NAME ~ "USED (typed in PANEL_FILE_NAME)",
                          PANEL_FILE_NAME != ""                            ~ "not used",
                          is.na(date_in_name)                              ~ "IGNORED: no date in the name",
                          date_in_name == latest_date                      ~ "USED (the latest date)",
                          TRUE                                             ~ "older"))
look(panel_list |> select(file, size_GB, modified, date_in_name, quarter_from_name, note),
     paste("panel files found in", DATA_DIR))                                                      ## LOOK
used_row <- which(startsWith(panel_list$note, "USED"))
if (PANEL_FILE_NAME != "" && length(used_row) == 0) {
  stop("PANEL_FILE_NAME = \"", PANEL_FILE_NAME, "\" is not in ", DATA_DIR,
       "\n  Type a name from the list above exactly (with its .dta or .rds), or set PANEL_FILE_NAME <- \"\".", call. = FALSE)
}
if (length(used_row) == 0) {
  stop("No panel file name in ", DATA_DIR, " carries a date (the list above).",
       if (PANEL_SOURCE == "oce") "\n  Rename the panel you mean to use OCE_CallReport_YYYYMMDD.dta with the quarter's last day,\n  e.g. OCE_CallReport_20260331.dta for the 2026Q1 panel; then run M0.5 again."
       else "\n  Rename it public_panel_YYYYQn.rds, e.g. public_panel_2026Q1.rds; then run M0.5 again.", call. = FALSE)
}
if (length(used_row) > 1) {
  stop("These panel files carry the same latest date, and the build will not guess between them:\n    ",
       paste(panel_list$file[used_row], collapse = "\n    "),
       "\n  Keep one: move the others out of ", DATA_DIR, ", or type the one to use in PANEL_FILE_NAME.", call. = FALSE)
}
if (is.na(panel_list$quarter_from_name[used_row])) {
  stop("The file typed in PANEL_FILE_NAME carries no date in its name, so the quarter it holds is not known here.",
       "\n  Rename it OCE_CallReport_YYYYMMDD.dta with the quarter's last day (e.g. OCE_CallReport_20260331.dta for 2026Q1).", call. = FALSE)
}
PANEL_FILE          <- panel_list$path[used_row]
PANEL_QUARTER_GUESS <- panel_list$quarter_from_name[used_row]
cat("  using:", basename(PANEL_FILE), "| quarter from the file name:", PANEL_QUARTER_GUESS,
    "(03_callreport.R reads the real last quarter from the data)\n")                              ## LOOK
review("R01-01", "The panel file this build reads",
       data.frame(file = basename(PANEL_FILE), source = PANEL_SOURCE, size_GB = round(file.size(PANEL_FILE) / 1e9, 3),
                  modified = format(file.mtime(PANEL_FILE), "%Y-%m-%d %H:%M"), quarter_from_name = PANEL_QUARTER_GUESS),
       "the OCE panel for the quarter you mean to build (the date in its name is that quarter's last day: 20260331 for 2026Q1); size about 4.8 GB (4.76 GB for the 2026Q1 file; a newer quarter a little larger)")
check(file.size(PANEL_FILE) > if (PANEL_SOURCE == "oce") 1e9 else 1e8, "L1-IN-16",
      "the panel looks like a full file (OCE panel over 1 GB; public over 100 MB) -- 03 checks the counts themselves",
      paste(round(file.size(PANEL_FILE) / 1e9, 2), "GB"), soft = TRUE)
register_input(PANEL_FILE, "internal", how = "internal file (md5 at freeze)")

## M0.6  Build-wide settings ----------------------------------------------------------
## WHAT: the few numbers every later script shares. Names in CAPITALS never
## clash with a column name (see warn_name_clashes in helpers.R).
##   REFERENCE_QUARTER  the quarter of the 7 Oct list of the 463 (the biggest check)
##   ACCESS_QUARTERS    the quarters at which 06_access.R measures distances
##                      (2013Q1 and the latest: the RQ9 comparison)
##   SOD_FIRST_YEAR     first FDIC Summary of Deposits year carried (Version 2.0: 2000)
##   FOICU_FIRST_QUARTER first quarter of NCUA's FOICU table wanted (charter type, year opened,
##                      TOM_CODE). FOICU is in every quarterly NCUA ZIP since 1994; the branch
##                      table only from 2010Q3. Before 2003: June and December only.
##   ATM_FIRST_QUARTER  first quarter of NCUA's "ATM Locations" table (December 2012)
##   REACH_PERIODS      the quarters at which 11_membership.R measures the constructed potential
##                      members (it takes a few minutes per quarter): 2013Q1, 2019Q4 (before
##                      COVID, the year before the 2020 Census whose adults it counts), the
##                      reference quarter and the panel's last quarter
##   LOCAL_DIR          the local-economy files of 10_local_economy.R (LAUS, QCEW, BEA, SAIPE, FHFA)
##   AG_FILE            OPTIONAL: the AgLending farm-loan file (join_number x Stata quarter).
##                      If it is not there, 03 skips the farm-loan block and says so.
block("M0.6", "Build-wide settings")
REFERENCE_QUARTER <- "2026Q1"
ACCESS_FIRST_QUARTER <- "2013Q1"
SOD_FIRST_YEAR    <- 2000                       # Version 1.0: 2010
FOICU_FIRST_QUARTER <- "2000Q2"                  # Version 1.0: 2010Q3 (with the branch files)
ATM_FIRST_QUARTER <- "2012Q4"
REACH_PERIODS     <- c("2013Q1", "2019Q4", REFERENCE_QUARTER)   # 11 adds the panel's last quarter
LOCAL_DIR         <- file.path(DATA_DIR, "raw", "local_economy")
dir.create(LOCAL_DIR, recursive = TRUE, showWarnings = FALSE)
AG_FILE           <- "S:/Projects/AgLending/2026Q2/all_in.dta"
if (exists("AG_FILE_FOR_TESTING")) AG_FILE <- AG_FILE_FOR_TESTING
XWALK_FILE        <- file.path(DATA_DIR, "fips_national_final_withpostCensus2000updates.dta")   # CORE: never substitute a public file
REFERENCE_FILE    <- file.path(REFERENCE_DIR, paste0("legacy_rural_cus_", REFERENCE_QUARTER, ".csv"))
review("R01-02", "The build-wide settings",
       data.frame(setting = c("UNIVERSE charter types", "UNIVERSE first year", "June and December only before", "UNIVERSE asset floor", "REFERENCE_QUARTER",
                              "ACCESS_FIRST_QUARTER", "SOD_FIRST_YEAR", "FOICU_FIRST_QUARTER", "ATM_FIRST_QUARTER", "REACH_PERIODS", "AG_FILE", "AG_FILE present",
                              "STOP_ON_FAIL"),
                  value   = c(paste(UNIVERSE$charter_types, collapse = " and "), UNIVERSE$first_year, QUARTERLY_COMPLETE_FROM, UNIVERSE$asset_floor, REFERENCE_QUARTER,
                              ACCESS_FIRST_QUARTER, SOD_FIRST_YEAR, FOICU_FIRST_QUARTER, ATM_FIRST_QUARTER, paste(REACH_PERIODS, collapse = " "), AG_FILE,
                              file.exists(AG_FILE), STOP_ON_FAIL)),
       "charter types 1 and 2; first year 2000 (Version 2.0); June and December only before 2003; asset floor 0; reference quarter 2026Q1; access from 2013Q1; SOD from 2000; FOICU from 2000Q2; ATMs from 2012Q4; reach periods 2013Q1 2019Q4 2026Q1; AG_FILE the latest all_in.dta and present; STOP_ON_FAIL FALSE in this developer version")

## M0.7  Every input, where it is, and whether it is there ----------------------------
## WHAT: one line per input the build reads, with its size and date, and what
## to do when it is missing. Nothing here stops the build; each script has its
## own hard checks. This is the quarterly-update checklist, run as code.
## CHECK: read every MISSING line before going on.
block("M0.7", "Input inventory: every file the build reads")
file_line <- function(item, path, script, what_to_do) {        # one line of the inventory
  present <- file.exists(path)
  data.frame(item = item, needed_by = script, present = present,
             size_MB = ifelse(present, round(file.size(path) / 1e6, 1), NA),
             modified = ifelse(present, format(file.mtime(path), "%Y-%m-%d"), ""),
             file = basename(path), what_to_do = ifelse(present, "", what_to_do))
}
inventory <- rbind(
  file_line("Call Report panel", PANEL_FILE, "03", "put the OCE panel in data/"),
  file_line("Stata FIPS crosswalk (CORE)", XWALK_FILE, "04", "copy fips_national_final_withpostCensus2000updates.dta into data/"),
  file_line("7 Oct list of the 463 (biggest check)", REFERENCE_FILE, "03", "save the corrected 7 Oct export (463 rows; cu_number column) under this name in data/reference/"),
  file_line("ERS Urban Influence Codes 2024", file.path(CACHE_DIR, "2024-urban-influence-codes.csv"), "02", "02 downloads it, or save it by hand from ers.usda.gov"),
  file_line("ERS Urban Influence Codes 2013", file.path(CACHE_DIR, "2013-urban-influence-codes.xls"), "02", "02 downloads it, or save it by hand from ers.usda.gov"),
  file_line("ERS County Typology 2025", file.path(CACHE_DIR, "erscountytypology2025edition.csv"), "02", "save by hand from ers.usda.gov/data-products/county-typology-codes"),
  file_line("Census population 2000-2010 (intercensal)", file.path(CACHE_DIR, "co-est00int-tot.csv"), "10", "10 downloads it"),
  file_line("Census population 2010-2019", file.path(CACHE_DIR, "co-est2019-alldata.csv"), "02", "02 downloads it"),
  file_line("Census population 2020-2024", file.path(CACHE_DIR, "co-est2024-alldata.csv"), "02", "02 downloads it"),
  file_line("Census county gazetteer 2023", file.path(CACHE_DIR, "2023_Gaz_counties_national.zip"), "02", "02 downloads it"),
  file_line("Census ZCTA-county file 2020", file.path(CACHE_DIR, "tab20_zcta520_county20_natl.txt"), "04", "04 downloads it"),
  file_line("Census ZCTA gazetteer 2023", file.path(CACHE_DIR, "2023_Gaz_zcta_national.zip"), "04", "04 downloads it"),
  file_line("Census tract population centres 2020", file.path(CACHE_DIR, "CenPop2020_Mean_TR.txt"), "06", "06 downloads it"),
  file_line("Census county adjacency 2024", file.path(CACHE_DIR, "county_adjacency2024.txt"), "07", "07 downloads it"),
  file_line("AgLending farm loans (optional)", AG_FILE, "03", "optional: point AG_FILE (M0.6) at the latest all_in.dta, or leave it -- 03 skips the block"),
  file_line("tract adults, AIAN (2020 Census PL) -- if no API key", file.path(LOCAL_DIR, "tracts_pl2020.csv"), "11", "11 asks the Census API; without a key, save this file (README, Version 2.0 inputs)"),
  file_line("tract veterans (ACS) -- if no API key", file.path(LOCAL_DIR, "tracts_acs_veterans.csv"), "11", "11 asks the Census API; without a key, save this file (README)"),
  file_line("BEA county income CAINC1 (optional)", file.path(LOCAL_DIR, "CAINC1.zip"), "10", "save CAINC1.zip from apps.bea.gov/regional/downloadzip.htm into data/raw/local_economy"),
  file_line("BEA county income CAINC4 (optional)", file.path(LOCAL_DIR, "CAINC4.zip"), "10", "save CAINC4.zip (farm proprietors' income) into data/raw/local_economy"),
  file_line("FHFA county house prices (optional)", file.path(LOCAL_DIR, "hpi_at_county.xlsx"), "10", "save hpi_at_county.xlsx from fhfa.gov/data/hpi/datasets into data/raw/local_economy")
)
review("R01-03", "Every single input file: present, size, date",
       inventory[, c("item", "needed_by", "present", "size_MB", "modified", "what_to_do")],
       paste("every line present, except the optional ones (AgLending, BEA, FHFA: their columns stay empty without them) and the two tract files",
             "when CENSUS_API_KEY is set (11 asks the API and saves them); the dates are the vintages you mean (ERS 2024 codes, Census 2020-2024, the 7 Oct list)"), n = 50)

## the quarterly files: which quarters are there, which are missing
branch_quarters <- sub("^branch_(.*)\\.txt$", "\\1", list.files(BRANCH_DIR, pattern = "^branch_[0-9]{4}Q[1-4]\\.txt$"))
foicu_quarters  <- sub("^foicu_(.*)\\.txt$",  "\\1", list.files(BRANCH_DIR, pattern = "^foicu_[0-9]{4}Q[1-4]\\.txt$"))
atm_quarters    <- sub("^atm_(.*)\\.txt$",    "\\1", list.files(BRANCH_DIR, pattern = "^atm_[0-9]{4}Q[1-4]\\.txt$"))
sod_files       <- list.files(SOD_DIR, pattern = "(sod_[0-9]{4}\\.rds|[0-9]{4}.*\\.(csv|zip))$", ignore.case = TRUE)
sod_years       <- sort(unique(as.integer(regmatches(sod_files, regexpr("(19|20)[0-9]{2}", sod_files)))))
wanted_quarters <- quarter_label(quarter_index(2010, 3):label_to_index(PANEL_QUARTER_GUESS))   # NCUA branch tables start 2010Q3
wanted_foicu_quarters <- quarter_label(label_to_index(FOICU_FIRST_QUARTER):label_to_index(PANEL_QUARTER_GUESS))   # FOICU from 2000Q2
wanted_foicu_quarters <- wanted_foicu_quarters[as.integer(substr(wanted_foicu_quarters, 1, 4)) >= QUARTERLY_COMPLETE_FROM |
                                                 as.integer(substr(wanted_foicu_quarters, 6, 6)) %in% SEMIANNUAL_QUARTERS]   # June and December before 2003
wanted_atm_quarters <- quarter_label(label_to_index(ATM_FIRST_QUARTER):label_to_index(PANEL_QUARTER_GUESS))   # ATM tables start 2012Q4
review("R01-04", "The quarterly and yearly files", data.frame(
  files     = c("branch_YYYYQn.txt", "foicu_YYYYQn.txt", "atm_YYYYQn.txt", "FDIC SOD years"),
  present   = c(length(branch_quarters), length(foicu_quarters), length(atm_quarters), length(sod_years)),
  first     = c(sort(branch_quarters)[1], sort(foicu_quarters)[1], sort(atm_quarters)[1], sort(sod_years)[1]),               # [1] of nothing is NA
  last      = c(rev(sort(branch_quarters))[1], rev(sort(foicu_quarters))[1], rev(sort(atm_quarters))[1], rev(sort(sod_years))[1]),
  missing   = c(paste(head(setdiff(wanted_quarters, branch_quarters), 8), collapse = " "),
                paste(head(setdiff(wanted_foicu_quarters, foicu_quarters), 8), collapse = " "),
                paste(head(setdiff(wanted_atm_quarters, atm_quarters), 8), collapse = " "),
                paste(setdiff(SOD_FIRST_YEAR:(as.integer(substr(PANEL_QUARTER_GUESS, 1, 4)) - 1), sod_years), collapse = " "))),
  "nothing missing (01b_get_raw_files.R fills gaps); branch from 2010Q3, FOICU from 2000Q2 (June and December before 2003), ATM from 2012Q4, all to the panel's quarter; SOD every year from 2000 to last year")
acs_ready <- Sys.getenv("CENSUS_API_KEY") != "" | length(list.files(ACS_DIR, pattern = "^ACSDT5Y.*-Data\\.csv$")) > 0
cat("  Census ACS (08):", if (acs_ready) "API key or saved CSVs present" else
      "MISSING -> put CENSUS_API_KEY=... in .Renviron (never in code), or save the tables into data/raw/acs", "\n")   ## LOOK
cat("  Previously published developer build (11):",
    if (file.exists(file.path(MASTER_DIR, "CURRENT"))) readLines(file.path(MASTER_DIR, "CURRENT"))[1] else "none yet (the first build publishes directly)", "\n")

check(file.exists(XWALK_FILE), "L1-IN-17", "Stata FIPS crosswalk present (core input)", basename(XWALK_FILE))
check(file.exists(REFERENCE_FILE), "L1-IN-18", "the 7 Oct list of the 463 is in data/reference (03 needs it for the biggest check)",
      basename(REFERENCE_FILE))
check(length(setdiff(wanted_quarters, branch_quarters)) == 0, "L1-IN-19",
      "a branch file for every quarter from 2010Q3 to the panel's quarter", length(setdiff(wanted_quarters, branch_quarters)), 0, soft = TRUE)
check(length(setdiff(wanted_foicu_quarters, foicu_quarters)) == 0, "L1-IN-20",
      paste("a FOICU file for every quarter from", FOICU_FIRST_QUARTER, "to the panel's quarter (June and December before 2003)"),
      length(setdiff(wanted_foicu_quarters, foicu_quarters)), 0, soft = TRUE)
check(length(setdiff(wanted_atm_quarters, atm_quarters)) == 0, "L1-IN-22",
      "an ATM Locations file for every quarter from 2012Q4 to the panel's quarter (only the ATM columns need them)",
      length(setdiff(wanted_atm_quarters, atm_quarters)), 0, soft = TRUE)

## M0.8  Finish ----------------------------------------------------------------------------
## WHAT: 01 saves no tables, only its check log. Every later script starts
## with start_script(), need() and ends with finish_script().
block("M0.8", "Finish")
finish_script()
cat("\nNext: 02_counties.R  (or 01b_get_raw_files.R first if the inventory shows missing branch, FOICU, ATM or SOD files)\n")
