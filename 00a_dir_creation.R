## ============================================================================
## 00a_dir_creation.R  --  ONCE: create the study's folders (Version 2.0)
## ============================================================================
## Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA Office of the Chief Economist
##
## WHY
##   The build reads its inputs from, and writes its results to, fixed folders
##   under the study folder. This script makes all of them in one go, so every
##   file has a place to go before you start.
##
## WHAT IT DOES
##   Creates any of these folders that are not there yet:
##     code/master_dev/                  the scripts
##     data/                             the OCE panel and the Stata FIPS crosswalk
##     data/reference/                   the 7 Oct list of the 463
##     data/branch_files/                branch_, foicu_ and atm_YYYYQn.txt
##     data/raw/                         the ERS and Census files
##     data/raw/sod/                     FDIC Summary of Deposits
##     data/raw/ncua_zips/               the NCUA quarterly ZIPs
##     data/raw/acs/                     ACS tables (only if the Census API is blocked)
##     data/raw/local_economy/           LAUS, BEA, FHFA, SAIPE, tract files (new in 2.0)
##     data/raw/local_economy/qcew/      QCEW, one file per year (new in 2.0)
##     data/master_work/                 the hand-over between scripts
##     data/master_dev/                  the frozen developer builds
##     output/                           P1, P2 and the RQ scripts' results
##   A folder that is already there is left exactly as it is. Nothing is ever
##   deleted, moved or overwritten, so it is safe to run again at any time.
##   It needs no other file of the build (base R only), so it can run before
##   the scripts are unzipped.
##   It also looks for three easy mistakes (D0.4) and lists them; it fixes none.
##
## RUN      once, before anything else: select everything and run it, or run it
##          block by block (D0.1 to D0.5). Then unzip the scripts into code/,
##          put the inputs where D0.5 says, and run 01_setup.R: its block M0.7
##          lists every input as present or MISSING.
## ============================================================================

## D0.1  The study folder ---------------------------------------------------------------
## The same folder as ROOT in 01_setup.R. If the study folder ever moves,
## change it here, in 01_setup.R and in 15_load_master.R (LOADER_ROOT).
## CHECK: the study folder exists (it is not created here: a wrong path would
## build the whole tree in the wrong place).
cat("\n== D0.1  The study folder\n")
ROOT <- "S:/Projects/Rural Coverage/ROAD Act Rural Depository Study/Version2_CU&Banks/Analysis"
if (exists("ROOT_FOR_TESTING")) ROOT <- ROOT_FOR_TESTING      # used only by the sandbox tests
if (!dir.exists(ROOT)) stop("The study folder is not there: ", ROOT,
                            "\n  If it is on S:, open S: in File Explorer once (that reconnects the drive), then run this line again.",
                            "\n  If the path has changed, correct ROOT above.", call. = FALSE)
cat("  study folder:", ROOT, "\n")                                                   ## LOOK

## D0.2  The folders, and what goes in each ----------------------------------------------
## One row per folder: where it is under the study folder, and what goes in it.
## The order matters: a folder comes after the folder it sits in.
cat("\n== D0.2  The folders\n")
FOLDERS <- data.frame(
  folder = c(
    "code",
    "code/master_dev",
    "data",
    "data/reference",
    "data/branch_files",
    "data/raw",
    "data/raw/sod",
    "data/raw/ncua_zips",
    "data/raw/acs",
    "data/raw/local_economy",
    "data/raw/local_economy/qcew",
    "data/master_work",
    "data/master_dev",
    "output"),
  what_goes_here = c(
    "nothing directly: master_dev/ goes inside it",
    "the scripts: unzip Rural_CUs_master_dev_..._v2.0.zip into code/, so that code/master_dev/01_setup.R exists",
    "OCE_CallReport_YYYYMMDD.dta (the newest is used); fips_national_final_withpostCensus2000updates.dta",
    "legacy_rural_cus_2026Q1.csv (the 7 Oct list of the 463)",
    "branch_, foicu_ and atm_YYYYQn.txt (01b_get_raw_files.R puts them here)",
    "erscountytypology2025edition.csv (save by hand); the other ERS and Census files download themselves",
    "FDIC Summary of Deposits ALL_YYYY.zip, 2000 on (by hand, or 01b_get_raw_files.R)",
    "the quarterly NCUA Call Report ZIPs (01b_get_raw_files.R keeps them here)",
    "ACS tables saved from data.census.gov, ONLY if the Census API is blocked",
    "laucntyYY.xlsx, CAINC1.zip, CAINC4.zip, hpi_at_county.xlsx; 10 and 11 write saipe.csv and the two tract files",
    "qcew_YYYY.csv, one per year (or YYYY_annual_by_industry.zip, but never both for the same year)",
    "nothing by hand: the scripts fill it (safe to delete; they rebuild it)",
    "nothing by hand: 13_freeze.R writes the builds; CURRENT and review_signoff.csv live here (keep them)",
    "nothing by hand: P1, P2 and the RQ scripts write here"),
  stringsAsFactors = FALSE)
FOLDERS$path <- file.path(ROOT, FOLDERS$folder)
cat(" ", nrow(FOLDERS), "folders\n")                                                 ## LOOK

## D0.3  Create the ones that are missing ---------------------------------------------------
## CHECK: every folder is there now; "CREATED now" for the new ones.
cat("\n== D0.3  Create the folders that are missing\n")
FOLDERS$already_there <- dir.exists(FOLDERS$path)
for (i in seq_len(nrow(FOLDERS))) {
  if (!FOLDERS$already_there[i]) dir.create(FOLDERS$path[i], recursive = TRUE, showWarnings = FALSE)
}
FOLDERS$there_now <- dir.exists(FOLDERS$path)
FOLDERS$status <- ifelse(FOLDERS$already_there, "already there",
                         ifelse(FOLDERS$there_now, "CREATED now", "COULD NOT CREATE"))
FOLDERS$files <- NA_integer_                                       # files in the folder itself (not counting subfolders)
for (i in seq_len(nrow(FOLDERS))) {
  entries <- list.files(FOLDERS$path[i], full.names = TRUE)
  FOLDERS$files[i] <- sum(!dir.exists(entries))
}
print(FOLDERS[, c("folder", "status", "files")], row.names = FALSE, right = FALSE)   ## LOOK
cat("  created now:", sum(FOLDERS$status == "CREATED now"), "| already there:", sum(FOLDERS$already_there), "\n")
if (any(!FOLDERS$there_now)) stop("Could not create: ", paste(FOLDERS$folder[!FOLDERS$there_now], collapse = ", "),
                                  "\n  Check that you can write to ", ROOT, " (File Explorer: try making a folder there by hand).", call. = FALSE)

## D0.4  Three easy mistakes ----------------------------------------------------------------
## Lists them; changes nothing.
##   (a) scripts under their OLD names are still in code/master_dev: the four
##       9 December scripts that Version 2.0 renumbered (now 12 to 15), and the
##       three helpers renamed on 15 December so that the file names sort in run
##       order (00_dir_creation, 00_copy_inputs, 00_get_raw_files: now 00a_,
##       00b_ and 01b_)
##   (b) the scripts were unzipped one level too deep (Windows "Extract All"
##       suggests a folder named after the zip): another 01_setup.R under code/
##   (c) QCEW files saved in local_economy/ instead of local_economy/qcew/
## CHECK: three "ok" lines.
cat("\n== D0.4  Three easy mistakes\n")
old_scripts <- c("09_reconcile.R", "10_freeze.R", "11_diff.R", "12_load_master.R",           # renumbered in 2.0 (now 12 to 15)
                 "00_dir_creation.R", "00_copy_inputs.R", "00_get_raw_files.R")             # renamed 15 Dec (now 00a_, 00b_, 01b_)
old_found <- old_scripts[file.exists(file.path(ROOT, "code", "master_dev", old_scripts))]
if (length(old_found) > 0) {
  cat("  (a) DELETE these old-name scripts from code/master_dev (renumbered or renamed; same code under the new names):",
      paste(old_found, collapse = ", "), "\n")                                                                                 ## LOOK
} else {
  cat("  (a) ok: no script left over under an old name\n")
}
setup_copies <- list.files(file.path(ROOT, "code"), pattern = "^01_setup\\.R$", recursive = TRUE, full.names = TRUE)
in_place <- file.path(ROOT, "code", "master_dev", "01_setup.R")
setup_elsewhere <- setup_copies[normalizePath(setup_copies, winslash = "/", mustWork = FALSE) !=
                                normalizePath(in_place, winslash = "/", mustWork = FALSE)]
if (length(setup_elsewhere) > 0) {
  cat("  (b) another 01_setup.R under code/ -- if it came from the zip, move its master_dev folder up into code/:\n")              ## LOOK
  cat(paste0("        ", setup_elsewhere, "\n"), sep = "")
} else if (file.exists(in_place)) {
  cat("  (b) ok: the scripts are in place (code/master_dev/01_setup.R)\n")
} else {
  cat("  (b) ok so far: the scripts are not unzipped yet -- unzip them into code/ so that code/master_dev/01_setup.R exists\n")
}
qcew_misplaced <- list.files(file.path(ROOT, "data", "raw", "local_economy"),
                             pattern = "^(qcew_[0-9]{4}\\.csv|[0-9]{4}_annual_by_industry\\.zip)$", ignore.case = TRUE)
if (length(qcew_misplaced) > 0) {
  cat("  (c) MOVE these into data/raw/local_economy/qcew/ (10 reads QCEW only from there):", paste(qcew_misplaced, collapse = ", "), "\n")   ## LOOK
} else {
  cat("  (c) ok: no QCEW file outside data/raw/local_economy/qcew/\n")
}

## D0.5  What goes where ---------------------------------------------------------------------
## The same list as README section 1. Keep the file names exactly as shown:
## the scripts find the files by name.
cat("\n== D0.5  What goes in each folder\n")
for (i in seq_len(nrow(FOLDERS))) {
  cat(sprintf("  %-30s %s\n", paste0(FOLDERS$folder[i], "/"), FOLDERS$what_goes_here[i]))                                       ## LOOK
}
cat("\n  Also: CENSUS_API_KEY stays in your .Renviron; the AgLending file stays where it is (AG_FILE in 01_setup.R points at it).\n")
cat("  Next: unzip the scripts into code/ if not yet done, put the inputs in place, then run 01_setup.R (block M0.7 lists every input).\n")
