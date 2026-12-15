## ============================================================================
## 13_freeze.R  (module M5)  --  write the versioned build folder
## ============================================================================
## WHAT THIS SCRIPT DOES
##   Writes ONE folder, data/master_dev/master_vYYYYQn, holding every table, a
##   manifest with each file's fingerprint (md5), the input register, every
##   check of every script, the anchors, the codebook (written FROM the build),
##   a copy of the code that made it, two notes readable without R, and the
##   REVIEW BOOK: every "PLEASE CHECK AND CONFIRM" point of scripts 01-12, its
##   table, and whether a person has confirmed exactly these numbers.
##   It REFUSES to freeze unless every script 01-12 finished, in order, with no
##   FAIL, and every column of every table has a codebook line.
##   Version 2.0 (this script was 10_freeze.R) freezes 24 tables: the 14 of
##   Version 1.0 and foicu, bank_flows, cu_exits, cu_difficulty, county_year,
##   cu_year, tracts, cu_membership, cu_reach, county_members.
##   A finished folder is never overwritten: a second build of the same
##   quarter becomes master_vYYYYQn_b2. It does NOT publish: 14_diff.R does.
## RUN      after 12_reconcile.R, block by block.
## ============================================================================

start_script("13_freeze")

## M5.1  Every script finished, in order, with no FAIL ------------------------------------
## CHECK: the status table: every script finished, finish times in run order, 0 FAIL.
block("M5.1", "Every script finished, in order, with no FAIL")
BUILD_SCRIPTS <- SCRIPT_ORDER[SCRIPT_ORDER %in% c("01_setup", "02_counties", "03_callreport", "04_sites", "05_banks",
                                                    "06_access", "07_coverage", "08_census", "09_exits", "10_local_economy",
                                                    "11_membership", "12_reconcile")]
status <- data.frame()
for (script in BUILD_SCRIPTS) {
  status_file <- file.path(WORK_DIR, paste0("_status_", script, ".csv"))
  if (file.exists(status_file)) {
    status <- rbind(status, read.csv(status_file, stringsAsFactors = FALSE)[, c("script", "finished", "n_pass", "n_warn", "n_fail")])
  } else {
    status <- rbind(status, data.frame(script = script, finished = NA, n_pass = NA, n_warn = NA, n_fail = NA))
  }
}
look(status, "the scripts of this build")                                                      ## LOOK
finished_times <- as.POSIXct(status$finished[status$script != "01_setup"], format = "%Y-%m-%d %H:%M:%S")
check(all(!is.na(status$finished)), "L2-FR-01", "every script 01-12 has finished (saved its outputs)",
      paste(status$script[is.na(status$finished)], collapse = ", "))
later_scripts <- status$script[status$script != "01_setup"]
finished_number <- as.numeric(finished_times)
earlier_latest <- c(-Inf, head(cummax(ifelse(is.na(finished_number), -Inf, finished_number)), -1))   # the latest finish among the scripts before each one
stale_scripts <- later_scripts[!is.na(finished_number) & finished_number < earlier_latest]
check(length(stale_scripts) == 0, "L2-FR-02", "scripts 02-12 finished in run order (stale = finished before an earlier script was re-run: re-run them)",
      paste(stale_scripts, collapse = ", "))
ALL_CHECKS <- data.frame()
for (script in BUILD_SCRIPTS) {
  checks_file <- file.path(WORK_DIR, paste0("_checks_", script, ".csv"))
  if (file.exists(checks_file)) ALL_CHECKS <- rbind(ALL_CHECKS, read.csv(checks_file, stringsAsFactors = FALSE, colClasses = "character"))
}
check(sum(ALL_CHECKS$result == "FAIL") == 0, "L2-FR-03", "no FAIL anywhere in the build's check log", sum(ALL_CHECKS$result == "FAIL"), 0)
review("R13-01", "Checks of the build, script by script (PASS / WARN / FAIL)",
       ALL_CHECKS |> count(script, result) |> tidyr::pivot_wider(names_from = result, values_from = n, values_fill = 0),
       "every script 01-12 listed; FAIL 0 everywhere (or the column is absent); a script with far fewer checks than in the last build (TEST_REPORT.md has the counts) did not run in full")
review("R13-02", "Every WARN of the build (a finding to read, not an error)",
       if (any(ALL_CHECKS$result == "WARN")) ALL_CHECKS |> filter(result == "WARN") |> select(script, id, statement, value, expected) else data.frame(note = "no WARN"),
       "read every line: each WARN is either explained (a known difference from v1, an optional file not supplied, a finding for the report) or a problem to fix before this build is used; write the explanation in confirm(\"R13-02\", note = \"...\")", n = 100)

## M5.2  Load the final version of every table -------------------------------------------
block("M5.2", "Load the final tables")
need(c("county", "county_series", "ACS_PULLS"), from = "08_census")
need(c("cr", "CALLREPORT_LABELS", "FIRST_QUARTER", "LAST_QUARTER"), from = "03_callreport")
need(c("cu"), from = "12_reconcile")
need(c("sites", "offices_q", "atms", "atms_q", "ATM_QUARTERS", "foicu"), from = "04_sites")
need(c("bank_branches", "banks_q", "bank_flows"), from = "05_banks")
need(c("tract_access", "ACCESS_PERIODS"), from = "06_access")
need(c("access", "adjacency", "coverage_summary"), from = "07_coverage")
need(c("cu_exits", "cu_difficulty", "EXIT_CODES"), from = "09_exits")
need(c("county_year", "cu_year", "LOCAL_SOURCES"), from = "10_local_economy")
need(c("tracts", "cu_membership", "cu_reach", "county_members"), from = "11_membership")
need(c("PANEL_QUARTERS"), from = "03_callreport")
TABLES <- c("county", "county_series", "cr", "cu", "sites", "offices_q", "atms", "atms_q", "bank_branches", "banks_q", "tract_access", "access",
            "adjacency", "coverage_summary",
            "foicu", "bank_flows", "cu_exits", "cu_difficulty", "county_year", "cu_year", "tracts", "cu_membership", "cu_reach", "county_members")   # Version 2.0

## M5.3  Every column of every table described: the codebook -----------------------------------
## WHAT: the codebook is assembled from the describe_field() lines of every
## script (a later script's line for the same column wins). county_series
## shares county's lines. Each column also gets its type and % empty.
block("M5.3", "The codebook (every column described)")
FIELD_LINES <- data.frame()
for (script in BUILD_SCRIPTS) {
  fields_file <- file.path(WORK_DIR, paste0("_fields_", script, ".csv"))
  if (file.exists(fields_file) && length(readLines(fields_file, warn = FALSE)) > 1) {
    FIELD_LINES <- rbind(FIELD_LINES, read.csv(fields_file, stringsAsFactors = FALSE, colClasses = "character"))
  }
}
FIELD_LINES <- FIELD_LINES |> mutate(order = match(script, BUILD_SCRIPTS)) |> arrange(table, field, desc(order)) |>
  distinct(table, field, .keep_all = TRUE) |> select(-order)
FIELD_LINES <- bind_rows(FIELD_LINES, FIELD_LINES |> filter(table == "county") |> mutate(table = "county_series"))
CODEBOOK <- data.frame()
for (table_name in TABLES) {
  one_table <- get(table_name)
  CODEBOOK <- rbind(CODEBOOK, data.frame(
    table = table_name, field = names(one_table),
    type = vapply(one_table, function(column) class(column)[1], character(1)),
    pct_empty = vapply(one_table, function(column) round(100 * mean(is.na(column)), 2), numeric(1))))
}
CODEBOOK <- CODEBOOK |> left_join(FIELD_LINES |> select(table, field, meaning, source, module, script), by = c("table", "field"))
undescribed <- CODEBOOK |> filter(is.na(meaning))
look(undescribed |> select(table, field, type), "columns with NO codebook line (want none)")      ## LOOK
check(nrow(undescribed) == 0, "L2-FR-04", "every column of every table has a codebook line", nrow(undescribed), 0)
review("R13-03", "Columns that are entirely empty in the final tables",
       if (any(CODEBOOK$pct_empty == 100)) CODEBOOK |> filter(pct_empty == 100) |> select(table, field, meaning, source) else data.frame(note = "no column is entirely empty"),
       "only optional fields the source does not carry: the OCE panel's optional columns that are not in this panel (R03-01 shows which), the AgLending columns if that file was not supplied, fields a file version lacks; a core column here (assets, members, fips, rural24, a coverage column) means a read or a join failed", n = 60)

## M5.4  The review book: every PLEASE CHECK AND CONFIRM point of the build ------------------------
## WHAT: every review point of scripts 01-12 (their _reviews_ files) and of this
## script (R13-01 to R13-03 above), with its status against the sign-off file
## data/master_dev/review_signoff.csv:
##   confirmed               someone typed confirm("id") after seeing exactly these numbers
##   CHANGED since confirmed  confirmed once, but the numbers are different now: look again
##   not confirmed yet        nobody has confirmed it
## M5.6 writes it into the build folder (review_book.csv, review_book.md and
## every point's table in reviews/).
## CHECK: every point confirmed. This is SOFT: a build can be frozen with points
## unconfirmed (a WARN naming them), because confirming is a person's job and
## may come after a test build. A build whose numbers go into the report should
## have every point confirmed: confirm them, then run 13_freeze.R again.
block("M5.4", "The review book")
REVIEW_BOOK <- data.frame()
for (script in BUILD_SCRIPTS) {
  reviews_file <- file.path(WORK_DIR, paste0("_reviews_", script, ".csv"))
  if (file.exists(reviews_file) && length(readLines(reviews_file, warn = FALSE)) > 1) {
    REVIEW_BOOK <- rbind(REVIEW_BOOK, read.csv(reviews_file, stringsAsFactors = FALSE, colClasses = "character"))
  }
}
if (nrow(REVIEW_BOOK) == 0) REVIEW_BOOK <- REVIEWS[0, ]                    # no _reviews_ files: an empty book (L2-FR-07 fails below)
REVIEW_BOOK <- rbind(REVIEW_BOOK, REVIEWS[REVIEWS$script == "13_freeze", names(REVIEW_BOOK)])   # R13-01 to R13-03, shown above
REVIEW_BOOK <- review_states(REVIEW_BOOK)
REVIEW_BOOK$table_file <- file.path("reviews", paste0(REVIEW_BOOK$id, ".csv"))
review_tables_missing <- REVIEW_BOOK$id[!file.exists(file.path(WORK_DIR, REVIEW_BOOK$table_file))]
look(REVIEW_BOOK |> count(script, status) |> tidyr::pivot_wider(names_from = status, values_from = n, values_fill = 0),
     "review points by script and status")                                                              ## LOOK
look(REVIEW_BOOK |> filter(status != "confirmed") |> select(id, status, title), "review points NOT confirmed for these numbers", n = 200)   ## LOOK
check(nrow(REVIEW_BOOK) > 0, "L2-FR-07", "the scripts showed review points (their _reviews_ files are in the work folder)", nrow(REVIEW_BOOK), "> 0")
check(length(review_tables_missing) == 0, "L2-FR-08", "every review point's table is in the work folder's reviews/ folder",
      paste(review_tables_missing, collapse = ", "), soft = TRUE)
check(all(REVIEW_BOOK$status == "confirmed"), "L2-FR-09", "every review point is confirmed for these numbers (type confirm(\"id\") after looking; review_status() lists them)",
      paste0(sum(REVIEW_BOOK$status != "confirmed"), " of ", nrow(REVIEW_BOOK), " not confirmed"), "0 not confirmed", soft = TRUE)

## M5.5  The build folder ----------------------------------------------------------------------
## WHAT: named after the panel's last quarter. A folder holding a finished
## build (manifest.csv) is never reused: a serial is added.
block("M5.5", "The build folder")
BUILD_VERSION <- paste0("master_v", quarter_label(LAST_QUARTER))
serial <- 1
while (file.exists(file.path(MASTER_DIR, BUILD_VERSION, "manifest.csv"))) {
  serial <- serial + 1
  BUILD_VERSION <- paste0("master_v", quarter_label(LAST_QUARTER), "_b", serial)
}
BUILD_DIR <- file.path(MASTER_DIR, BUILD_VERSION)
cat("  build version:", BUILD_VERSION, "\n  folder:", BUILD_DIR, "(created in M5.6, only if nothing FAILED)\n")   ## LOOK

## M5.6  Write the tables, then everything else ---------------------------------------------------
## Nothing is written while a FAIL stands (M5.1, M5.3, M5.4).
block("M5.6", "Write the build")
FREEZE_ALLOWED <- sum(CHECK_LOG$result[CHECK_LOG$script == "13_freeze"] == "FAIL") == 0
if (!FREEZE_ALLOWED) {
  cat("  NOT WRITTEN: a check above FAILED. Fix it (usually: re-run the script named) and run 13_freeze.R again.\n")   ## LOOK
} else {
  dir.create(file.path(BUILD_DIR, "code"), recursive = TRUE, showWarnings = FALSE)
  MANIFEST <- data.frame()
  for (table_name in TABLES) {
    out_file <- file.path(BUILD_DIR, paste0(table_name, ".rds"))
    saveRDS(get(table_name), out_file)
    MANIFEST <- rbind(MANIFEST, data.frame(table = table_name, file = basename(out_file), rows = nrow(get(table_name)),
                                           columns = ncol(get(table_name)), md5 = file_fingerprint(out_file),
                                           panel_quarter = quarter_label(LAST_QUARTER), build = BUILD_VERSION))
  }
  ALL_INPUTS <- data.frame()
  for (script in BUILD_SCRIPTS) {
    inputs_file <- file.path(WORK_DIR, paste0("_inputs_", script, ".csv"))
    if (file.exists(inputs_file) && length(readLines(inputs_file, warn = FALSE)) > 1) {
      ALL_INPUTS <- rbind(ALL_INPUTS, read.csv(inputs_file, stringsAsFactors = FALSE, colClasses = "character"))
    }
  }
  ALL_INPUTS <- ALL_INPUTS |> distinct(path, .keep_all = TRUE)
  ALL_INPUTS$md5 <- ifelse(file.exists(ALL_INPUTS$path), unname(tools::md5sum(ALL_INPUTS$path)), "FILE GONE")   # every input fingerprinted now
  ALL_ANCHORS <- read.csv(file.path(WORK_DIR, "_anchors_12_reconcile.csv"), stringsAsFactors = FALSE)
  write.csv(MANIFEST,          file.path(BUILD_DIR, "manifest.csv"),        row.names = FALSE)
  write.csv(ALL_INPUTS,        file.path(BUILD_DIR, "inputs.csv"),          row.names = FALSE)
  write.csv(ALL_CHECKS,        file.path(BUILD_DIR, "checkpoints.csv"),     row.names = FALSE)
  write.csv(ALL_ANCHORS,       file.path(BUILD_DIR, "anchors.csv"),         row.names = FALSE)
  write.csv(CODEBOOK,          file.path(BUILD_DIR, "codebook.csv"),        row.names = FALSE)
  write.csv(CALLREPORT_LABELS, file.path(BUILD_DIR, "codebook_labels.csv"), row.names = FALSE)
  write.csv(ACS_PULLS,         file.path(BUILD_DIR, "acs_pulls.csv"),       row.names = FALSE)
  write.csv(coverage_summary,  file.path(BUILD_DIR, "coverage_summary.csv"), row.names = FALSE)   # the answer book, readable without R
  write.csv(status,            file.path(BUILD_DIR, "script_status.csv"),   row.names = FALSE)
  write.csv(EXIT_CODES,        file.path(BUILD_DIR, "exit_codes_used.csv"), row.names = FALSE)   # the meanings of the outcome codes this build used
  write.csv(LOCAL_SOURCES,     file.path(BUILD_DIR, "local_sources.csv"),   row.names = FALSE)   # what each local-economy source gave
  write_review_book(REVIEW_BOOK, BUILD_DIR, BUILD_VERSION)                                     # review_book.csv, review_book.md, reviews/
  saveRDS(list(FIRST_QUARTER = FIRST_QUARTER, LAST_QUARTER = LAST_QUARTER, ACCESS_PERIODS = ACCESS_PERIODS, ATM_QUARTERS = ATM_QUARTERS,
               REFERENCE_QUARTER = REFERENCE_QUARTER, PANEL_FILE = basename(PANEL_FILE), PANEL_QUARTERS = PANEL_QUARTERS,
               UNIVERSE_FIRST_YEAR = UNIVERSE$first_year, SOD_FIRST_YEAR = SOD_FIRST_YEAR, REACH_PERIODS = REACH_PERIODS,
               VERSION = "2.0"), file.path(BUILD_DIR, "build_settings.rds"))
  for (code_file in list.files(CODE_DIR, pattern = "\\.(R|csv|md)$", full.names = TRUE)) {
    file.copy(code_file, file.path(BUILD_DIR, "code", basename(code_file)), overwrite = TRUE)     # the code that made this build
  }
  file.copy(REFERENCE_FILE, file.path(BUILD_DIR, basename(REFERENCE_FILE)), overwrite = TRUE)     # the 7 Oct list, for the loader's check
  writeLines(capture.output(sessionInfo()), file.path(BUILD_DIR, "session_info.txt"))
  codebook_lines <- c(paste0("# Codebook -- ", BUILD_VERSION), "")
  for (table_name in TABLES) {
    one <- CODEBOOK |> filter(table == table_name)
    codebook_lines <- c(codebook_lines, paste0("## ", table_name, "  (", fmt(nrow(get(table_name))), " rows)"), "",
                        "| field | type | % empty | meaning | source |", "|---|---|---|---|---|",
                        paste0("| ", one$field, " | ", one$type, " | ", one$pct_empty, " | ", one$meaning, " | ", one$source, " |"), "")
  }
  writeLines(codebook_lines, file.path(BUILD_DIR, "codebook.md"))
  writeLines(c(paste0("# Anchors -- ", BUILD_VERSION), "", "| key | value | label | formula |", "|---|---|---|---|",
               paste0("| ", ALL_ANCHORS$key, " | ", fmt(ALL_ANCHORS$value), " | ", ALL_ANCHORS$label, " | ", ALL_ANCHORS$formula, " |")),
             file.path(BUILD_DIR, "anchors.md"))
  warn_lines <- ALL_CHECKS |> filter(result == "WARN")
  writeLines(c(paste0("# Build notes -- ", BUILD_VERSION), "",
               paste0("Frozen ", format(Sys.time(), "%Y-%m-%d %H:%M"), " by ", Sys.getenv("USERNAME", Sys.getenv("USER", Sys.info()[["user"]])), " (developer version)."),
               paste0("Panel: ", basename(PANEL_FILE), "; quarters ", quarter_label(FIRST_QUARTER), " to ", quarter_label(LAST_QUARTER), "."),
               paste0("Checks: ", sum(ALL_CHECKS$result == "PASS"), " PASS, ", nrow(warn_lines), " WARN, 0 FAIL."),
               paste0("Review points (PLEASE CHECK AND CONFIRM) of scripts 01-13: ", nrow(REVIEW_BOOK), "; ", sum(REVIEW_BOOK$status == "confirmed"),
                      " confirmed for these numbers when the build was frozen (14_diff.R adds its two to review_book.md); not confirmed: ",
                      if (all(REVIEW_BOOK$status == "confirmed")) "none" else paste(REVIEW_BOOK$id[REVIEW_BOOK$status != "confirmed"], collapse = ", "),
                      ". See review_book.md."), "",
               "## Every WARN (a finding to read, not an error)", "",
               paste0("- ", warn_lines$script, " ", warn_lines$id, ": ", warn_lines$statement, " = ", warn_lines$value, " (expected ", warn_lines$expected, ")")),
             file.path(BUILD_DIR, "build_notes.md"))
  cat("  written:", nrow(MANIFEST), "tables and", length(list.files(BUILD_DIR, recursive = TRUE)), "files in all\n")   ## LOOK
}

## M5.7  Read every table back and compare its fingerprint -------------------------------------
block("M5.7", "Verify what was written")
if (FREEZE_ALLOWED) {
  manifest_back <- read.csv(file.path(BUILD_DIR, "manifest.csv"), stringsAsFactors = FALSE)
  fingerprints_ok <- all(unname(tools::md5sum(file.path(BUILD_DIR, manifest_back$file))) == manifest_back$md5)
  check(fingerprints_ok, "L2-FR-05", "every table file matches its fingerprint in the manifest")
  cr_back <- readRDS(file.path(BUILD_DIR, "cr.rds"))
  check(identical(dim(cr_back), dim(cr)) && identical(names(cr_back), names(cr)), "L2-FR-06", "cr read back has the same shape and columns", paste(dim(cr_back), collapse = " x "))
  rm(cr_back)
}

finish_script(c("BUILD_VERSION"))
cat("\nNext: 14_diff.R (compares with the previously published developer build and publishes)\n")
