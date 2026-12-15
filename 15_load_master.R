## ============================================================================
## 15_load_master.R  --  THE ONLY WAY AN ANALYSIS GETS DATA   (was 12_load_master.R)
## ============================================================================
## Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA Office of the Chief Economist
##
## Run this first in every research-question session (a FRESH session; it does
## not need 01_setup.R). It
##   1. finds the published build (data/master_dev/CURRENT), or the one you name
##   2. checks every table's fingerprint: a changed file stops everything
##   3. loads the tables, the anchors and the codebook, using the helpers and
##      the rule files FROZEN INSIDE the build (not the code folder's)
##   4. runs the gates: no charter type 3 anywhere, the sites lock, the
##      geography rules, the coverage definitions (coverage.R), the biggest
##      check (the 7 Oct list of the 463)
##   5. says how many of the build's PLEASE CHECK AND CONFIRM points are
##      confirmed for its numbers (review_show(id) and confirm(id) work here)
##   6. warns about objects in memory named like a column (the first_q trap)
##   7. gives register_result(), which writes every number you quote to a
##      results register stamped with the build version
##
## HOW TO USE IT
##   source("S:/Projects/Rural Coverage/ROAD Act Rural Depository Study/Version2_CU&Banks/Analysis/code/master_dev/15_load_master.R")
##   MASTER_VERSION <- "master_v2026Q1"; source(".../15_load_master.R")     # a named build
## NEVER read raw data in a research-question script.
## ============================================================================

suppressPackageStartupMessages(library(dplyr))
LOADER_ROOT <- "S:/Projects/Rural Coverage/ROAD Act Rural Depository Study/Version2_CU&Banks/Analysis"   # = ROOT in 01_setup.R
if (exists("ROOT_FOR_TESTING")) LOADER_ROOT <- ROOT_FOR_TESTING           # used only by the sandbox tests
if (!dir.exists(LOADER_ROOT)) stop("The study folder is not there: ", LOADER_ROOT,
                                   "\n  If it is on S:, open S: in File Explorer once (that reconnects the drive), then run this again.", call. = FALSE)
MASTER_DIR <- file.path(LOADER_ROOT, "data", "master_dev")                  # developer builds; production (June 2027) will use data/master
OUT_DIR    <- file.path(LOADER_ROOT, "output")

## ---- 1. Which build ------------------------------------------------------------
if (!exists("MASTER_VERSION")) MASTER_VERSION <- readLines(file.path(MASTER_DIR, "CURRENT"), warn = FALSE)[1]
BUILD_DIR <- file.path(MASTER_DIR, MASTER_VERSION)
if (!dir.exists(BUILD_DIR)) stop("No master build at ", BUILD_DIR)
source(file.path(BUILD_DIR, "code", "helpers.R"))                           # the tools and rules this build was MADE with
source(file.path(BUILD_DIR, "code", "universe.R"))
source(file.path(BUILD_DIR, "code", "geography.R"))
if (!file.exists(file.path(BUILD_DIR, "code", "coverage.R"))) {
  stop("Build ", MASTER_VERSION, " was made before the coverage definitions (coverage.R) existed. Rebuild, or name a newer build.")
}
source(file.path(BUILD_DIR, "code", "coverage.R"))
for (rule_file in c("exits.R", "membership.R")) {                          # Version 2.0 rule files (a Version 1.0 build has none)
  if (file.exists(file.path(BUILD_DIR, "code", rule_file))) source(file.path(BUILD_DIR, "code", rule_file))
}
cat("Master build:", MASTER_VERSION, "\n")

## ---- 2. Fingerprints first -------------------------------------------------------
MANIFEST <- read.csv(file.path(BUILD_DIR, "manifest.csv"), stringsAsFactors = FALSE)
EXPECTED_TABLES <- c("county", "county_series", "cr", "cu", "sites", "offices_q", "atms", "atms_q", "bank_branches", "banks_q", "tract_access",
                     "access", "adjacency", "coverage_summary")
if (!all(EXPECTED_TABLES %in% MANIFEST$table)) stop("Build ", MASTER_VERSION, " lacks tables: ", paste(setdiff(EXPECTED_TABLES, MANIFEST$table), collapse = ", "))
TABLES_2_0 <- c("foicu", "bank_flows", "cu_exits", "cu_difficulty", "county_year", "cu_year", "tracts", "cu_membership", "cu_reach", "county_members")
if (all(TABLES_2_0 %in% MANIFEST$table)) {
  EXPECTED_TABLES <- c(EXPECTED_TABLES, TABLES_2_0)
} else {
  cat("  this build has no Version 2.0 tables (", paste(setdiff(TABLES_2_0, MANIFEST$table), collapse = ", "), "): a Version 1.0 build\n", sep = "")
}
altered <- MANIFEST$table[!file.exists(file.path(BUILD_DIR, MANIFEST$file)) |
                          unname(tools::md5sum(file.path(BUILD_DIR, MANIFEST$file))) != MANIFEST$md5]
if (length(altered) > 0) stop("Build ", MASTER_VERSION, " was altered after it was frozen: ", paste(altered, collapse = ", "), ". Rebuild, or name another version.")
cat("  fingerprints: all", nrow(MANIFEST), "tables match the manifest\n")

## ---- 3. Load -----------------------------------------------------------------------
for (table_name in EXPECTED_TABLES) assign(table_name, readRDS(file.path(BUILD_DIR, paste0(table_name, ".rds"))))
ANCHORS  <- read.csv(file.path(BUILD_DIR, "anchors.csv"), stringsAsFactors = FALSE)
CODEBOOK <- read.csv(file.path(BUILD_DIR, "codebook.csv"), stringsAsFactors = FALSE)
BUILD_SETTINGS <- readRDS(file.path(BUILD_DIR, "build_settings.rds"))
FIRST_QUARTER  <- BUILD_SETTINGS$FIRST_QUARTER
LAST_QUARTER   <- BUILD_SETTINGS$LAST_QUARTER
ACCESS_PERIODS <- BUILD_SETTINGS$ACCESS_PERIODS
ATM_QUARTERS   <- BUILD_SETTINGS$ATM_QUARTERS          # quarters with an ATM file (ATMs: for questions only, never coverage)
cat("  loaded:", paste0(MANIFEST$table, " (", format(MANIFEST$rows, big.mark = ","), ")", collapse = ", "), "\n")

## ---- 4. The gates --------------------------------------------------------------------
assert_universe(cr, "15_load_master.R")
assert_sites_universe(sites, cr, "15_load_master.R")
assert_sites_universe(atms, cr, "15_load_master.R, ATM locations")
assert_geography(county, "15_load_master.R")
assert_coverage(access, tract_access, "15_load_master.R")
if (nrow(count(cr, cu_number, qidx) |> filter(n > 1)) > 0) stop("GATE: cr has duplicate credit-union-quarters")
if (nrow(cu) != n_distinct(cr$cu_number)) stop("GATE: cu does not have one row per credit union in cr")
if (exists("cu_exits") && exists("assert_exits")) assert_exits(cu_exits, cu, LAST_QUARTER, "15_load_master.R")
if (exists("foicu")) assert_sites_universe(foicu, cr, "15_load_master.R, FOICU")
reference_file <- list.files(BUILD_DIR, pattern = "^legacy_rural_cus_[0-9]{4}Q[1-4]\\.csv$", full.names = TRUE)[1]
if (!is.na(reference_file)) {
  reference_quarter <- regmatches(basename(reference_file), regexpr("[0-9]{4}Q[1-4]", basename(reference_file)))
  reference_cus <- unique(as.integer(read.csv(reference_file)$cu_number))
  build_cus <- cr$cu_number[cr$qidx == label_to_index(reference_quarter) & cr$rural == 1 & cr$est_sample]
  if (!setequal(build_cus, reference_cus)) stop("GATE: the rural credit unions ($1m+) at ", reference_quarter, " are not the ", length(reference_cus), " of the 7 Oct list")
  cat("  [ok] the biggest check: the", length(reference_cus), "rural credit unions ($1m or more) at", reference_quarter, "are the 7 Oct list\n")
}
cat("  the two headline counts at", BUILD_SETTINGS$REFERENCE_QUARTER, ": rural credit unions of every size =", anchor("rural_cus_ref_all"),
    "| with $1m or more (regressions) =", anchor("rural_cus_ref_est"), "\n")

## ---- 4b. The review points: has a person confirmed these numbers? --------------------------
## The build's review_book.csv lists every PLEASE CHECK AND CONFIRM point and the
## fingerprint of the numbers it showed. The status is worked out again here,
## against today's sign-off file (data/master_dev/review_signoff.csv), so a
## point confirmed after the build was frozen shows as confirmed.
if (file.exists(file.path(BUILD_DIR, "review_book.csv")) && exists("review_states")) {
  REVIEW_BOOK <- read.csv(file.path(BUILD_DIR, "review_book.csv"), stringsAsFactors = FALSE, colClasses = "character")
  REVIEW_BOOK <- review_states(REVIEW_BOOK[, c("script", "id", "title", "look_for", "fingerprint")])
  not_confirmed <- REVIEW_BOOK$id[REVIEW_BOOK$status != "confirmed"]
  cat("  review points (PLEASE CHECK AND CONFIRM):", nrow(REVIEW_BOOK), "in all,", sum(REVIEW_BOOK$status == "confirmed"), "confirmed for these numbers")
  if (length(not_confirmed) == 0) {
    cat(" -- every one\n")
  } else {
    cat("\n  NOT confirmed (", length(not_confirmed), "): ", paste(not_confirmed, collapse = ", "),
        "\n    review_show(\"id\") prints one (its table is in ", file.path(BUILD_DIR, "reviews"), "); confirm(\"id\") signs it off; REVIEW_BOOK lists them all\n", sep = "")
  }
} else {
  cat("  review points: this build has no review book (frozen before 9 December 2026)\n")
}

## ---- 5. The first_q trap ---------------------------------------------------------------
warn_name_clashes(EXPECTED_TABLES)

## ---- 6. Optional: data.table for the older scripts; the results register ------------------
if (!exists("CONVERT_TO_DATA_TABLE")) CONVERT_TO_DATA_TABLE <- FALSE
if (CONVERT_TO_DATA_TABLE) {
  suppressPackageStartupMessages(library(data.table))
  for (table_name in EXPECTED_TABLES) assign(table_name, data.table::as.data.table(get(table_name)))
  cat("  tables converted to data.table (CONVERT_TO_DATA_TABLE = TRUE)\n")
}
cat("Ready. anchor(key) reads an anchor; register_result(rq, key, value, note) records a quoted number.\n",
    "      Coverage questions: coverage_summary (the answer book) and access; the definitions are in coverage.R.\n",
    "      ATMs (for questions only, never counted as offices): atms, atms_q, sites$has_atm, access$cu_atm_locations.\n",
    if (exists("cu_exits")) paste0("      Version 2.0 (panel from ", quarter_label(FIRST_QUARTER), "): cu_exits and cu_difficulty (RQ16, exits.R); bank_flows (RQ15);\n",
                                   "      county_year and cu_year (local economy, M11); tracts, cu_membership, cu_reach, county_members (membership.R); foicu (TOM codes).\n") else "")
