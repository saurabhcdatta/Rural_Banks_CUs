## ============================================================================
## 01b_get_raw_files.R  --  fetch the quarterly NCUA files and the FDIC SOD (only when missing)
## ============================================================================
## Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA Office of the Chief Economist
##
## WHEN TO RUN IT
##   After 01_setup.R, in the same R session (it uses the folders, tools and
##   panel quarter that 01 sets), whenever the input inventory (01, M0.7) lists missing
##   branch, FOICU, ATM or SOD files -- for example when a new quarter arrives.
##   It is NOT part of the build chain: it only puts raw files in place, and it
##   never overwrites a file that is already there (a quarter whose branch file
##   is there but whose FOICU file is not gets only its FOICU file), so it is
##   safe to run again.
##   TIME: the first run on a new study folder fetches up to 99 ZIPs (several
##   GB) and asks the FDIC API one state and year at a time: allow an hour or
##   more. R is busy until each block finishes.
##
## R0.1  NCUA quarterly ZIPs -> branch_YYYYQn.txt (2010Q3 on), foicu_YYYYQn.txt
##       (FOICU_FIRST_QUARTER on: 2000Q2 in Version 2.0, June and December only
##       before 2003) and atm_YYYYQn.txt (2012Q4 on). NCUA names the ATM table
##       "ATM Locations.txt" in most quarters but "ATM.txt" in 21 of them
##       (2013Q2, 2013Q3, 2014Q2 to 2017Q4, 2018Q4 to 2019Q3): both are taken.
##   Every ZIP this block downloads is KEPT in data/raw/ncua_zips as
##   call_report_YYYYQn.zip (KEEP_NCUA_ZIPS): the public Call Report build reads
##   the FS220 tables from the same ZIPs, and a kept ZIP is never downloaded again.
##   NCUA changed its file names twice and left three one-offs, so the address
##   is built by rule and the exceptions are written out:
##     2016Q1 on        analysis/call-report-data-YYYY-MM.zip   (lower case)
##     2015Q2 to Q4     analysis/Call-Report-Data-YYYY-MM.zip   (capitals)
##     up to 2015Q1     data-apps/QCRYYYYMM.zip   (back to 1994: checked on NCUA's page, 14 Dec 2026)
##     2013Q2           data-apps/5300Data0613Final.zip
##     2010Q2, 2010Q4   data-apps/QCRYYYYMM.Zip                 (capital Z)
##   NCUA publishes a quarter's ZIP about two months after the quarter ends.
## R0.2  FDIC Summary of Deposits through the FDIC API -> sod_YYYY.rds
##   An ALTERNATIVE to saving ALL_YYYY.zip by hand from BankFind Suite. If the
##   proxy blocks api.fdic.gov, save the bulk files by hand; 05_banks.R reads both.
## ============================================================================

## R0.1  NCUA branch, FOICU and ATM files ---------------------------------------------------------
if (!exists("PANEL_QUARTER_GUESS")) stop("Run 01_setup.R first, in this same R session (select everything in it and run it),",
                                         "\n  then run this script: it uses the folders, the tools and the panel quarter that 01 sets.", call. = FALSE)
KEEP_NCUA_ZIPS      <- TRUE                           # FALSE deletes each ZIP once its three tables are out
LAST_QUARTER_TO_GET <- PANEL_QUARTER_GUESS            # from 01; type e.g. "2026Q2" here to fetch a quarter beyond the panel
quarters_wanted <- data.frame(qidx = label_to_index(FOICU_FIRST_QUARTER):label_to_index(LAST_QUARTER_TO_GET)) |>
  filter(quarter_year(qidx) >= QUARTERLY_COMPLETE_FROM | quarter_number(qidx) %in% SEMIANNUAL_QUARTERS) |>   # June and December before 2003 (universe.R)
  mutate(year = quarter_year(qidx), month = quarter_number(qidx) * 3, tag = quarter_label(qidx),
         ym = sprintf("%04d-%02d", year, month),
         url = case_when(
           ym == "2013-06"             ~ "https://ncua.gov/files/publications/data-apps/5300Data0613Final.zip",
           ym == "2010-06"             ~ "https://ncua.gov/files/publications/data-apps/QCR201006.Zip",
           ym == "2010-12"             ~ "https://ncua.gov/files/publications/data-apps/QCR201012.Zip",
           year >= 2016                ~ paste0("https://ncua.gov/files/publications/analysis/call-report-data-", ym, ".zip"),
           year == 2015 & month >= 6   ~ paste0("https://ncua.gov/files/publications/analysis/Call-Report-Data-", ym, ".zip"),
           TRUE                        ~ paste0("https://ncua.gov/files/publications/data-apps/QCR", year, sprintf("%02d", month), ".zip")),
         status = NA_character_)
look(quarters_wanted[c(1, 2, 12, 22, 23, 24, nrow(quarters_wanted)), c("tag", "url")], "spot-check the web addresses at the edges")   ## LOOK
for (i in seq_len(nrow(quarters_wanted))) {
  tag <- quarters_wanted$tag[i]
  branch_out   <- file.path(BRANCH_DIR, paste0("branch_", tag, ".txt"))
  foicu_out    <- file.path(BRANCH_DIR, paste0("foicu_",  tag, ".txt"))
  atm_out      <- file.path(BRANCH_DIR, paste0("atm_",    tag, ".txt"))
  kept_zip     <- file.path(NCUA_ZIP_DIR, paste0("call_report_", tag, ".zip"))
  atm_expected    <- quarters_wanted$qidx[i] >= label_to_index(ATM_FIRST_QUARTER)
  branch_expected <- quarters_wanted$qidx[i] >= quarter_index(2010, 3)              # NCUA's branch table starts in 2010Q3; before it, FOICU only
  if ((file.exists(branch_out) || !branch_expected) && file.exists(foicu_out) && (file.exists(atm_out) || !atm_expected)) {
    quarters_wanted$status[i] <- "already there"
    next
  }
  from_the_web <- !file.exists(kept_zip)                              # a kept ZIP is read where it is
  zip_file <- if (from_the_web && !KEEP_NCUA_ZIPS) tempfile(fileext = ".zip") else kept_zip
  if (from_the_web) {
    downloaded <- tryCatch({ download.file(quarters_wanted$url[i], zip_file, mode = "wb", quiet = TRUE); !looks_like_a_web_page(zip_file) },
                           error = function(e) FALSE, warning = function(w) FALSE)
    if (!downloaded) { quarters_wanted$status[i] <- "FAILED (not published yet, or blocked: save the ZIP by hand)"; unlink(zip_file); next }
  }
  files_inside  <- tryCatch(unzip(zip_file, list = TRUE)$Name, error = function(e) NULL)
  if (is.null(files_inside)) { quarters_wanted$status[i] <- paste("FAILED: the ZIP does not open (delete", basename(zip_file), "and run again)"); next }
  branch_inside <- files_inside[grepl("credit.?union.?branch.?information.*\\.txt$", files_inside, ignore.case = TRUE)][1]
  foicu_inside  <- files_inside[grepl("foicu\\.txt$", files_inside, ignore.case = TRUE)][1]
  atm_inside    <- files_inside[grepl("atm(.?locations.*)?\\.txt$", files_inside, ignore.case = TRUE)][1]   # "ATM Locations.txt" or "ATM.txt"
  had_branch <- file.exists(branch_out)                               # a file already there is never overwritten:
  had_foicu  <- file.exists(foicu_out)                                # only the missing tables come out of the ZIP
  had_atm    <- file.exists(atm_out)
  scratch <- tempfile()
  dir.create(scratch)
  if (!is.na(branch_inside) && !had_branch) { unzip(zip_file, files = branch_inside, exdir = scratch, junkpaths = TRUE); file.copy(file.path(scratch, basename(branch_inside)), branch_out) }
  if (!is.na(foicu_inside)  && !had_foicu)  { unzip(zip_file, files = foicu_inside,  exdir = scratch, junkpaths = TRUE); file.copy(file.path(scratch, basename(foicu_inside)),  foicu_out) }
  if (!is.na(atm_inside)    && !had_atm)    { unzip(zip_file, files = atm_inside,    exdir = scratch, junkpaths = TRUE); file.copy(file.path(scratch, basename(atm_inside)),    atm_out) }
  unlink(scratch, recursive = TRUE)
  if (from_the_web && !KEEP_NCUA_ZIPS) unlink(zip_file)               # a ZIP kept by an earlier run stays
  quarters_wanted$status[i] <- paste(
    if (had_branch) "branch already there" else if (!is.na(branch_inside)) "branch" else if (branch_expected) "NO branch table" else "no branch table (none before 2010Q3)",
    if (had_foicu)  "FOICU already there"  else if (!is.na(foicu_inside))  "FOICU"  else "NO FOICU",
    if (had_atm)    "ATM already there"    else if (!is.na(atm_inside))    "ATM"    else if (atm_expected) "NO ATM table" else "no ATM table (none before 2012Q4)",
    sep = " + ")
  if (from_the_web) Sys.sleep(1)
}
look(quarters_wanted |> count(status), "NCUA files: what happened")                             ## LOOK -- want no FAILED and no NO line: every table either "already there" or newly out of its ZIP (no branch before 2010Q3, no ATM before 2012Q4)
look(quarters_wanted |> filter(grepl("FAILED|NO ", status)) |> select(tag, status, url), "quarters to fix by hand")   ## LOOK
kept_zips <- list.files(NCUA_ZIP_DIR, pattern = "^call_report_[0-9]{4}Q[1-4]\\.zip$", full.names = TRUE)
cat("  NCUA ZIPs kept in", NCUA_ZIP_DIR, ":", length(kept_zips), "files,", round(sum(file.size(kept_zips)) / 1e9, 2), "GB\n")   ## LOOK

## R0.2  FDIC Summary of Deposits through the API (skip if you save ALL_YYYY.zip by hand) ------------
SOD_FIELDS <- c("YEAR", "CERT", "RSSDID", "UNINUMBR", "BRNUM", "NAMEFULL", "NAMEBR", "ADDRESBR", "CITYBR",
                "STALPBR", "ZIPBR", "STCNTYBR", "CNTYNAMB", "BRSERTYP", "BKMO", "DEPSUMBR", "BKCLASS", "INSAGNT1",
                "SIMS_LATITUDE", "SIMS_LONGITUDE", "SIMS_DESCRIPTION", "SIMS_PROJECTION")
ROWS_PER_CALL <- 10000
sod_report <- data.frame()
for (sod_year in SOD_FIRST_YEAR:as.integer(substr(LAST_QUARTER_TO_GET, 1, 4))) {
  saved_copy <- file.path(SOD_DIR, paste0("sod_", sod_year, ".rds"))
  by_hand    <- list.files(SOD_DIR, pattern = paste0("^ALL_", sod_year, ".*\\.(csv|zip)$"), ignore.case = TRUE)
  if (file.exists(saved_copy) || length(by_hand) > 0) { sod_report <- rbind(sod_report, data.frame(year = sod_year, status = "already there")); next }
  pages <- list()
  api_failed <- FALSE
  for (state_code in c(state.abb, "DC", "PR")) {                      # one state at a time keeps every reply under 10,000 rows
    from_row <- 0
    repeat {
      question <- paste0('YEAR:', sod_year, ' AND STALPBR:"', state_code, '"')
      url <- paste0("https://api.fdic.gov/banks/sod?filters=", URLencode(question, reserved = TRUE),
                    "&fields=", URLencode(paste(SOD_FIELDS, collapse = ","), reserved = TRUE),
                    "&limit=", ROWS_PER_CALL, "&offset=", from_row, "&format=json")
      reply <- tryCatch(suppressWarnings(jsonlite::fromJSON(url)), error = function(e) NULL)
      if (is.null(reply)) { api_failed <- TRUE; break }               # no answer at all: blocked, or no such year yet
      if (length(reply$data) == 0) break
      page <- as.data.frame(reply$data$data, stringsAsFactors = FALSE)
      if (nrow(page) == 0) break
      for (column in names(page)) page[[column]] <- as.character(page[[column]])
      if (!all(page$YEAR == as.character(sod_year)) || !all(page$STALPBR == state_code)) stop("The FDIC API ignored the filter for ", sod_year, " ", state_code)
      pages[[length(pages) + 1]] <- page
      if (nrow(page) < ROWS_PER_CALL) break
      from_row <- from_row + ROWS_PER_CALL
    }
    if (api_failed) break                                             # one failed call is enough: the other states are not tried
  }
  if (api_failed) {                                                   # nothing is saved for this year, not even the states that came back
    sod_report <- rbind(sod_report, data.frame(year = sod_year, status = "no answer from the FDIC API (blocked, or the year is not published yet): save ALL_YYYY.zip by hand if it exists"))
    next
  }
  if (length(pages) == 0) { sod_report <- rbind(sod_report, data.frame(year = sod_year, status = "nothing returned (not published yet)")); next }
  one_year <- bind_rows(pages)
  for (field in setdiff(SOD_FIELDS, names(one_year))) one_year[[field]] <- NA_character_
  saveRDS(one_year[, SOD_FIELDS], saved_copy)
  sod_report <- rbind(sod_report, data.frame(year = sod_year, status = paste(fmt(nrow(one_year)), "rows saved")))
}
look(sod_report, "FDIC SOD years", n = 50)                                                      ## LOOK
cat("\nDone. Run 01_setup.R again to see the inventory, then go on with 02_counties.R.\n")
