## ============================================================================
## 00b_copy_inputs.R  --  ONCE, when the study folder moves: copy the inputs across
## ============================================================================
## Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA Office of the Chief Economist
##
## WHY
##   On 9 December 2026 the study folder moved from OneDrive
##     C:/Users/sdatta/OneDrive - NCUA/Rural_CUs
##   to the S: drive
##     S:/Projects/Rural Coverage/ROAD Act Rural Depository Study/Version2_CU&Banks/Analysis
##   The build reads its inputs from the study folder's data/ folders, so the
##   inputs the old folder already has are copied across once, here.
##
## WHAT IT DOES
##   Creates the new folder's data folders and COPIES:
##     data/                 the OCE panel whose name says the latest quarter
##                           (OCE_CallReport_2026q1.dta, about 4.9 GB)
##                           and the Stata FIPS crosswalk (CORE: never substitute it)
##     data/reference/       the 7 Oct list of the 463 (legacy_rural_cus_2026Q1.csv)
##     data/raw/             the ERS and Census files that 02-07 read
##     data/raw/sod/         the FDIC Summary of Deposits files
##     data/raw/acs/         ACS tables saved by hand, if any
##     data/branch_files/    branch_, foicu_ and atm_YYYYQn.txt
##     data/raw/ncua_zips/   the NCUA quarterly ZIPs, ONLY if COPY_NCUA_ZIPS is TRUE (several GB;
##                           only P2 and the public Call Report build use them)
##   It only copies. Nothing in the old folder is changed or deleted, and a
##   file already in the new folder is never overwritten. File dates are kept,
##   so 01's input list shows each file's real date. Safe to run again: a
##   second run copies only what is still missing.
##   It copies no build and no work folder: those start fresh in the new folder.
##   The AgLending file stays where it is (AG_FILE in 01_setup.R points at it).
##
## RUN      once, BEFORE 01_setup.R. First unzip the code so that this script
##          sits in <new folder>/code/master_dev; open it from there and run it
##          block by block (C0.1 to C0.4).
##          C0.3 copies the 4.8 GB panel across the network: allow several
##          minutes; R is busy until it finishes. (Or copy the panel yourself in
##          File Explorer first: this script then leaves it alone.)
##          Then run 01_setup.R: its input list (R01-03, R01-04) shows anything
##          still missing, and what to do about it.
## ============================================================================

## C0.1  The two folders -------------------------------------------------------------------
## CHECK: both folders exist (TRUE, TRUE).
OLD_ROOT <- "C:/Users/sdatta/OneDrive - NCUA/Rural_CUs"
NEW_ROOT <- "S:/Projects/Rural Coverage/ROAD Act Rural Depository Study/Version2_CU&Banks/Analysis"   # = ROOT in 01_setup.R
COPY_NCUA_ZIPS <- FALSE                                                   # TRUE also copies data/raw/ncua_zips (large)
if (exists("OLD_ROOT_FOR_TESTING")) OLD_ROOT <- OLD_ROOT_FOR_TESTING      # used only by the sandbox tests
if (exists("ROOT_FOR_TESTING"))     NEW_ROOT <- ROOT_FOR_TESTING
if (!dir.exists(OLD_ROOT)) stop("The old study folder is not there: ", OLD_ROOT, call. = FALSE)
if (!dir.exists(NEW_ROOT)) stop("The new study folder is not there: ", NEW_ROOT,
                                "\n  If it is on S:, open S: in File Explorer once (that reconnects the drive), then run this line again.", call. = FALSE)
OLD_DATA <- file.path(OLD_ROOT, "data")
NEW_DATA <- file.path(NEW_ROOT, "data")
for (folder in c("raw", "raw/sod", "raw/acs", "raw/ncua_zips", "branch_files", "reference", "master_work", "master_dev")) {
  dir.create(file.path(NEW_DATA, folder), recursive = TRUE, showWarnings = FALSE)     # the same folders 01_setup.R uses
}
dir.create(file.path(NEW_ROOT, "output"), showWarnings = FALSE)
print(data.frame(folder = c("old", "new"), path = c(OLD_ROOT, NEW_ROOT), exists = dir.exists(c(OLD_ROOT, NEW_ROOT))))   ## LOOK

## C0.2  What to copy ---------------------------------------------------------------------
## WHAT: one line per file: where it sits in the old folder (from) and where it
## goes (to). Of the OCE panels, only the one whose NAME says the latest quarter
## is copied (the one 01_setup.R will use). The quarter is read as 01 reads it:
## 2026q1 or 2026Q1 in the name, or else a date written as 8 digits (20260331).
## A name that says no quarter -- a copy or a backup -- is never copied. (Two
## panels for the same latest quarter are both copied; 01_setup.R then asks you
## to keep one.)
## A file the old folder lacks still gets a line, so C0.4 can name it.
## CHECK: the panel marked TO COPY is the one you mean (OCE_CallReport_2026q1.dta
## for 2026Q1); the number of lines of each kind looks right (about 64 branch,
## 64 FOICU and 55 ATM files; one SOD file a year).
old_panels <- data.frame(file = list.files(OLD_DATA, pattern = "^OCE_CallReport_.*\\.dta$"))
quarter_in_name <- ifelse(grepl("[0-9]{4}[Qq][1-4]", old_panels$file),
                          toupper(sub("^.*?([0-9]{4}[Qq][1-4]).*$", "\\1", old_panels$file, perl = TRUE)), NA_character_)
date_in_name    <- as.Date(ifelse(grepl("[0-9]{8}", old_panels$file),
                                  sub("^.*?([0-9]{8}).*$", "\\1", old_panels$file, perl = TRUE), NA_character_), format = "%Y%m%d")
old_panels$quarter_from_name <- ifelse(!is.na(quarter_in_name), quarter_in_name,
                                       ifelse(is.na(date_in_name), NA_character_,
                                              paste0(format(date_in_name, "%Y"), "Q", (as.integer(format(date_in_name, "%m")) - 1) %/% 3 + 1)))
quarter_number  <- as.integer(substr(old_panels$quarter_from_name, 1, 4)) * 4 + as.integer(substr(old_panels$quarter_from_name, 6, 6))
old_panels$note <- ifelse(is.na(quarter_number), "not copied: the name says no quarter", "not copied: older")
if (any(!is.na(quarter_number))) {
  old_panels$note[which(quarter_number == max(quarter_number, na.rm = TRUE))] <- "TO COPY (the latest quarter)"
}
cat("  OCE panels in", OLD_DATA, ":", nrow(old_panels), "\n")
if (nrow(old_panels) > 0) print(old_panels, row.names = FALSE)                                 ## LOOK
newest_panel <- old_panels$file[old_panels$note == "TO COPY (the latest quarter)"]
if (length(newest_panel) == 0) newest_panel <- "OCE_CallReport_YYYYqN.dta"            # none there: reported in C0.4
reference_files <- list.files(file.path(OLD_DATA, "reference"))
if (length(reference_files) == 0) reference_files <- "legacy_rural_cus_2026Q1.csv"
RAW_FILES <- c("2024-urban-influence-codes.csv", "2013-urban-influence-codes.xls", "erscountytypology2025edition.csv",
               "co-est00int-tot.csv",                                       # Version 2.0 (10_local_economy.R); saved for RQ14 in the old folder
               "co-est2019-alldata.csv", "co-est2024-alldata.csv", "2023_Gaz_counties_national.zip",
               "tab20_zcta520_county20_natl.txt", "2023_Gaz_zcta_national.zip", "CenPop2020_Mean_TR.txt",
               "county_adjacency2024.txt")                                   # the public files 02-07 read (01's input list)
sod_files       <- list.files(file.path(OLD_DATA, "raw", "sod"))
acs_files       <- list.files(file.path(OLD_DATA, "raw", "acs"))
quarterly_files <- list.files(file.path(OLD_DATA, "branch_files"), pattern = "^(branch|foicu|atm)_[0-9]{4}Q[1-4]\\.txt$")
zip_files       <- if (COPY_NCUA_ZIPS) list.files(file.path(OLD_DATA, "raw", "ncua_zips"), pattern = "\\.zip$", ignore.case = TRUE) else character(0)

to_copy <- data.frame(
  what   = c(rep("OCE panel (latest quarter in the name)", length(newest_panel)), "Stata FIPS crosswalk (CORE)", rep("reference file", length(reference_files)),
             rep("public file read by 02-07", length(RAW_FILES)), rep("FDIC Summary of Deposits", length(sod_files)),
             rep("ACS table", length(acs_files)), rep("branch / FOICU / ATM file", length(quarterly_files)),
             rep("NCUA quarterly ZIP", length(zip_files))),
  folder = c(rep("", length(newest_panel)), "", rep("reference", length(reference_files)), rep("raw", length(RAW_FILES)), rep("raw/sod", length(sod_files)),
             rep("raw/acs", length(acs_files)), rep("branch_files", length(quarterly_files)), rep("raw/ncua_zips", length(zip_files))),
  file   = c(newest_panel, "fips_national_final_withpostCensus2000updates.dta", reference_files, RAW_FILES, sod_files,
             acs_files, quarterly_files, zip_files))
to_copy$from <- ifelse(to_copy$folder == "", file.path(OLD_DATA, to_copy$file), file.path(OLD_DATA, to_copy$folder, to_copy$file))
to_copy$to   <- ifelse(to_copy$folder == "", file.path(NEW_DATA, to_copy$file), file.path(NEW_DATA, to_copy$folder, to_copy$file))
print(table(to_copy$what))                                                                     ## LOOK
cat("  in the old folder now:", sum(file.exists(to_copy$from)), "of", nrow(to_copy), "files,",
    round(sum(file.size(to_copy$from[file.exists(to_copy$from)])) / 1e9, 2), "GB\n")             ## LOOK

## C0.3  Copy: never overwrite, never delete in the old folder -------------------------------
## WHAT: line by line: already in the new folder -> left alone (its size is
## compared with the old one); not in the old folder -> reported; otherwise
## copied with its date kept, and the copy's size compared with the original.
## A copy that comes out the wrong size is removed again from the NEW folder,
## so a later run tries it afresh.
## The panel is about 4.8 GB: this block can take several minutes.
to_copy$status <- ""
for (i in seq_len(nrow(to_copy))) {
  if (file.exists(to_copy$to[i])) {
    to_copy$status[i] <- if (file.exists(to_copy$from[i]) && file.size(to_copy$to[i]) != file.size(to_copy$from[i]))
      "ALREADY IN THE NEW FOLDER, BUT A DIFFERENT SIZE: check which one is right" else "already in the new folder"
  } else if (!file.exists(to_copy$from[i])) {
    to_copy$status[i] <- "not in the old folder"
  } else {
    copied <- file.copy(to_copy$from[i], to_copy$to[i], overwrite = FALSE, copy.date = TRUE)
    if (copied && file.exists(to_copy$to[i]) && file.size(to_copy$to[i]) == file.size(to_copy$from[i])) {
      to_copy$status[i] <- "copied"
    } else {
      if (file.exists(to_copy$to[i])) file.remove(to_copy$to[i])          # a half copy in the NEW folder only
      to_copy$status[i] <- "COPY FAILED: run C0.3 again, or copy it in File Explorer"
    }
  }
  if (i %% 50 == 0) cat("  ", i, "of", nrow(to_copy), "files done\n")
}

## C0.4  What happened -----------------------------------------------------------------------
## CHECK: no COPY FAILED and no DIFFERENT SIZE line. The "not in the old folder"
## lines are fine when the build can fetch the file itself (02-07 download the
## public files; 01b_get_raw_files.R fetches branch, FOICU, ATM and SOD files);
## the OCE panel, the crosswalk, the 7 Oct list and the ERS typology must be
## placed by hand (01_setup.R says where).
print(table(to_copy$status))                                                                   ## LOOK
print(to_copy[!to_copy$status %in% c("copied", "already in the new folder"), c("what", "file", "status")], row.names = FALSE)   ## LOOK
cat("  copied now:", sum(to_copy$status == "copied"), "files,",
    round(sum(file.size(to_copy$to[to_copy$status == "copied"])) / 1e9, 2), "GB\n")              ## LOOK
write.csv(to_copy, file.path(NEW_DATA, "copied_from_old_folder.csv"), row.names = FALSE)      # a record of the move
cat("\nNext: 01_setup.R (from", file.path(NEW_ROOT, "code", "master_dev"), ")\n")
