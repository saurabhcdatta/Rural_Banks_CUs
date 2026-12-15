## ============================================================================
## helpers.R  --  the small tools every build script uses   (DEVELOPER VERSION, 8 Dec 2026; review points 9 Dec; Version 2.0 14 Dec)
## ============================================================================
## Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA Office of the Chief Economist
##
## WHAT THIS FILE IS
##   A short list of tools (R calls them "functions") that the build scripts
##   use over and over. You do not need to read the inside of a tool to follow
##   the build: each has a box saying what it does, what you give it and what
##   you get back. This is the ONLY file in the build that defines functions.
##
## THE TOOLS, IN ONE LINE EACH
##   -- running a script piece by piece --
##   start_script(name)            first line of every script: starts its check log
##   block(id, title)              first line of every block: prints a heading, ticks the block off
##   need(objects, from)           loads what an earlier script saved, so any script can start in a fresh session
##   finish_script(objects)        last line of every script: saves its outputs IF every block ran and nothing FAILED
##   -- checking --
##   check(condition, id, statement, value, expected, soft)   tests one fact and prints PASS / WARN / FAIL
##   check_expected(key, value, id)                           the same, against a number in expected_values.csv
##   look(table, title)            prints a table (or anything) under a title, so it can be read
##   fmt(x)                        a number with commas: 4250 -> "4,250"
##   -- review points: what a PERSON must look at and confirm --
##   review(id, title, shown, look_for)   prints a table under "PLEASE CHECK AND CONFIRM" and records it
##   confirm(id, note)             after looking: signs the review point off, for exactly those numbers
##   review_status()               every review point of the work folder: confirmed, CHANGED, or not yet
##   review_show(id)               prints a review point again from the work folder, to look before confirming
##   write_review_book(book, build_dir, build_version)   the build's review_book.csv / .md and reviews/ (10, 11)
##   numbers_summary(table, columns, by)   rows, empty, zero, negative, min, percentiles, max, mean, total
##   shares(table, column, by)     rows and percent per value
##   -- recording --
##   describe_field(table, field, meaning, source, module)    one codebook line per column
##   register_input(path, source_url, how)                    one line per raw file, with its fingerprint
##   add_anchor(key, value, label, table, formula)            one line per number the report may quote
##   -- files --
##   need_file(path, what_to_do)   stops with instructions if an input file is missing
##   download_file(url, destination)  downloads once, refuses a "blocked" web page
##   read_text_file(path)          reads a .txt / .csv with EVERY column as text
##   clean_names(table)            column names to lower_case_with_underscores
##   file_fingerprint(path)        the md5 fingerprint of a file
##   -- quarters, places, distances --
##   quarter_index(year, quarter)  2013 and 1 -> 8053  (one number per quarter)
##   quarter_year(index), quarter_number(index), quarter_label(index)   8053 -> 2013, 1, "2013Q1"
##   label_to_index("2026Q1")      "2026Q1" -> 8105
##   stata_quarter_to_index(q)     a Stata %tq quarter (264 = 2026q1) -> 8105
##   county_name_key(name)         "St. Louis County" and "Saint Louis" -> the same key
##   miles_between(lon1, lat1, lon2, lat2)   straight-line miles between two points
##   warn_name_clashes(tables)     warns about objects in memory named like a column (the first_q trap)
## ============================================================================

## ---- the logs every script writes into ------------------------------------------
## Each log is an ordinary data frame. finish_script() saves the rows that
## belong to the script being finished; 13_freeze.R gathers them all.
## They are created only if they do not exist yet, so sourcing this file again
## in the middle of a session does not wipe them.
if (!exists("CHECK_LOG")) {
  CHECK_LOG <- data.frame(script = character(), id = character(), level = character(), table = character(),
                          result = character(), statement = character(), value = character(),
                          expected = character(), time = character())
}
if (!exists("FIELD_NOTES")) {
  FIELD_NOTES <- data.frame(script = character(), table = character(), field = character(),
                            meaning = character(), source = character(), module = character())
}
if (!exists("INPUTS")) {
  INPUTS <- data.frame(script = character(), file = character(), path = character(), bytes = numeric(),
                       modified = character(), md5 = character(), source_url = character(),
                       how = character(), recorded = character())
}
if (!exists("REVIEWS")) {
  REVIEWS <- data.frame(script = character(), id = character(), block = character(), title = character(),
                        look_for = character(), rows = integer(), fingerprint = character(), time = character())
}
if (!exists("ANCHORS")) {
  ANCHORS <- data.frame(script = character(), key = character(), value = numeric(), label = character(),
                        table = character(), formula = character())
}
if (!exists("STOP_ON_FAIL"))   STOP_ON_FAIL   <- FALSE      # 01_setup.R sets it; FALSE = developer version
if (!exists("CURRENT_SCRIPT")) CURRENT_SCRIPT <- "(no script started)"

## The build scripts in run order. need() uses it to warn when an earlier
## script was re-run AFTER a later one saved its outputs (the later outputs are
## then built on old inputs and the later script must be run again).
SCRIPT_ORDER <- c("01_setup", "02_counties", "03_callreport", "04_sites", "05_banks", "06_access",
                  "07_coverage", "08_census", "09_exits", "10_local_economy", "11_membership",
                  "12_reconcile", "13_freeze", "14_diff")

## ----------------------------------------------------------------------------
## fmt(x, digits = 2)
##   A number as text with commas: 4250 -> "4,250"; 12.345 -> "12.35".
##   Whole numbers get no decimals. NA stays "NA".
## ----------------------------------------------------------------------------
fmt <- function(x, digits = 2) {
  if (length(x) == 0) return("")
  out <- character(length(x))
  for (i in seq_along(x)) {
    value <- x[i]
    if (is.na(value)) {
      out[i] <- "NA"
    } else if (is.numeric(value) && value == round(value)) {
      out[i] <- format(round(value), big.mark = ",", scientific = FALSE, trim = TRUE)
    } else if (is.numeric(value)) {
      out[i] <- formatC(value, format = "f", digits = digits, big.mark = ",")
    } else {
      out[i] <- as.character(value)
    }
  }
  out
}

## the text shown for a value or an expected value in a check line
show_value <- function(value) {
  if (length(value) == 0) return("")
  if (all(is.na(value))) return("")
  text <- paste(fmt(value), collapse = " / ")
  if (nchar(text) > 90) text <- paste0(substr(text, 1, 87), "...")
  text
}

## ----------------------------------------------------------------------------
## look(x, title = NULL, n = 25)
##   Prints `x` under a title so it can be read. A table prints its first n
##   rows (every column, no row numbers) and says how many more there are.
##   Lines marked  ## LOOK  in the scripts use this: read what they print.
## ----------------------------------------------------------------------------
look <- function(x, title = NULL, n = 25) {
  if (!is.null(title)) cat("\n  --", title, "--\n")
  if (is.data.frame(x)) {
    shown <- as.data.frame(head(x, n))
    if (nrow(shown) == 0) {
      cat("  (no rows)\n")
    } else {
      print(shown, row.names = FALSE)
    }
    if (nrow(x) > n) cat(sprintf("  ... and %s more rows (type the table's name, or View(it), to see them all)\n", fmt(nrow(x) - n)))
  } else {
    print(x)
  }
  invisible(x)
}

## ----------------------------------------------------------------------------
## check(condition, id, statement, value = NA, expected = NA, soft = FALSE)
##
##   WHAT IT DOES   Tests that `condition` is TRUE and prints ONE line:
##                    [PASS] L3-CTY-02  rural counties, 50 states + DC  = 1,556  (expected 1,556)
##                  PASS: the fact holds.
##                  WARN: it does not hold, but the check is "soft" (a finding to
##                        read, e.g. a v1 result that may legitimately move).
##                  FAIL: it does not hold. A loud banner is printed. In this
##                        developer version the script does NOT stop, so you can
##                        keep looking at the objects; but finish_script() will
##                        refuse to save the outputs, so nothing built on a
##                        FAIL can reach the next script or the frozen build.
##                        (Set STOP_ON_FAIL <- TRUE in 01_setup.R to stop instead;
##                        the production version will.)
##   YOU GIVE IT    condition  something that is TRUE or FALSE
##                  id         "L3-CTY-02": level - table - number. Never changes between builds.
##                  statement  the fact in plain words
##                  value      (optional) what this build found
##                  expected   (optional) what it should be
##                  soft       (optional) TRUE = WARN instead of FAIL
##   Re-running a block re-runs its checks: the new result replaces the old one.
##
##   The levels:  L1 inputs exist and look right     L2 keys unique, nothing missing
##                L3 values in range, known counts    L4 tables agree with one another
##                L5 ours vs published / v1 numbers   L6 this build vs the previous build
## ----------------------------------------------------------------------------
check <- function(condition, id, statement, value = NA, expected = NA, soft = FALSE) {

  passed <- isTRUE(condition)                      # isTRUE turns NA, or an empty answer, into FALSE
  if (passed) {
    result <- "PASS"
  } else if (soft) {
    result <- "WARN"
  } else {
    result <- "FAIL"
  }

  id_parts      <- strsplit(id, "-")[[1]]          # "L3-CTY-02" -> "L3", "CTY", "02"
  value_text    <- show_value(value)
  expected_text <- show_value(expected)

  same_check <- CHECK_LOG$id == id & CHECK_LOG$script == CURRENT_SCRIPT
  CHECK_LOG <<- CHECK_LOG[!same_check, ]           # a re-run replaces the earlier result of the same check
  CHECK_LOG <<- rbind(CHECK_LOG, data.frame(script = CURRENT_SCRIPT, id = id, level = id_parts[1],
                                            table = id_parts[2], result = result, statement = statement,
                                            value = value_text, expected = expected_text,
                                            time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")))

  line <- sprintf("  [%s] %-11s %s", result, id, statement)
  if (value_text != "")    line <- paste0(line, "   = ", value_text)
  if (expected_text != "") line <- paste0(line, "   (expected ", expected_text, ")")
  cat(line, "\n")

  if (result == "FAIL") {
    cat("  !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!\n")
    cat("  !!  FAIL ", id, ": read the line above. This script will NOT save its outputs\n", sep = "")
    cat("  !!  until this check passes. Look at the objects, fix the cause, re-run the block.\n")
    cat("  !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!\n")
    if (STOP_ON_FAIL) stop("CHECK FAILED: ", id, " -- ", statement, call. = FALSE)
  }
  invisible(passed)
}

## ----------------------------------------------------------------------------
## check_expected(key, value, id, statement = NULL)
##   The same as check(), with the expected number, the tolerance and whether
##   a miss is a FAIL or a WARN taken from ONE row of expected_values.csv
##   (key = the row). Every documented number lives in that file, with its
##   source, so a reviewer can see in one place what the build is held to.
## ----------------------------------------------------------------------------
check_expected <- function(key, value, id, statement = NULL) {
  row <- EXPECTED[EXPECTED$key == key, ]
  if (nrow(row) != 1) stop("check_expected: '", key, "' is not a key in expected_values.csv (or is there twice).",
                           "\n  If expected_values.csv came with a newer script, put it in ", CODE_DIR,
                           " and run this script again from its start (start_script() reads it again).", call. = FALSE)
  value <- as.numeric(value)
  close_enough <- length(value) == 1 && !is.na(value) && abs(value - row$value) <= row$tolerance
  if (is.null(statement)) statement <- row$meaning
  expected_text <- fmt(row$value)
  if (row$tolerance > 0) expected_text <- paste0(expected_text, " +/- ", fmt(row$tolerance))
  expected_text <- paste0(expected_text, ", ", row$source)
  check(close_enough, id, statement, value = value, expected = expected_text, soft = !row$hard)
}

## a heading before a group of checks
check_section <- function(title) {
  cat("\n  == CHECKS:", title, "==\n")
}

## ----------------------------------------------------------------------------
## REVIEW POINTS -- what a PERSON must look at and confirm
##
## review(id, title, shown, look_for, n = 40)
##   Prints `shown` (a table, a number, or a named list of numbers) under a banner:
##     +----------------------------------------------------------------------------
##     | PLEASE CHECK AND CONFIRM   R03-10   The money and ratio columns at four quarters ...
##     | Look for: no negative assets, members, loans or deposits; ...
##     +----------------------------------------------------------------------------
##     (the table)
##     | -> not confirmed yet. If it is right, type:  confirm("R03-10")
##   check() tests a rule the code knows. A review point is for what only a
##   person can judge: does this distribution, this count, this list look right?
##   Nothing stops at a review point. What was shown is saved in the work folder
##   (reviews/R03-10.csv) with a fingerprint of its numbers (7 significant
##   digits); 13_freeze.R puts every review point in the build's review_book.csv.
##   Ids: R + script number + a running number. They never change meaning.
##
## confirm(id, note = "")
##   Type it after looking at review point `id` and finding it right. It adds a
##   line to data/master_dev/review_signoff.csv: the id, the fingerprint of the
##   numbers you saw, your user name, the time and your note. A later build
##   with the SAME numbers shows the point as confirmed; if the numbers change
##   it asks to be checked again ("CHANGED since confirmed"). It works in the
##   session that showed the point, in a later developer session (from the
##   work folder), and after 15_load_master.R (from the loaded build's review
##   book), so a reviewer can confirm a frozen build without re-running it.
##
## review_status()
##   Every review point of the work folder and its status, script by script.
##
## review_show(id)
##   Prints a review point again -- banner, Look for, table, status -- from what
##   the work folder saved when its block ran (or, after 15_load_master.R, from
##   the loaded build's reviews/ folder), so you can look at it again before
##   typing confirm(id). It does not re-run anything.
##
## write_review_book(book, build_dir, build_version)
##   Used by 13_freeze.R and 14_diff.R. Writes the review book into a build
##   folder: review_book.csv (one line per point, with its status), review_book.md
##   (the same, readable without R) and a copy of each point's table in reviews/.
##
## numbers_summary(table, columns, by = NULL)
##   One row per column (and per group of `by`): rows, empty (missing or
##   infinite), zero, negative, min, 5th / 25th / 50th / 75th / 95th percentile,
##   max, mean and total.
##
## shares(table, column, by = NULL)
##   Rows per value of `column` (within each group of `by`) and their percent.
## ----------------------------------------------------------------------------
review <- function(id, title, shown, look_for, n = 40) {
  table <- as_review_table(shown)
  fingerprint <- review_fingerprint(table)
  state <- review_states(data.frame(id = id, fingerprint = fingerprint))
  review_print(id, title, look_for, review_display(table), state, n)
  dir.create(file.path(WORK_DIR, "reviews"), showWarnings = FALSE)
  write.csv(table, file.path(WORK_DIR, "reviews", paste0(id, ".csv")), row.names = FALSE)
  REVIEWS <<- rbind(REVIEWS[REVIEWS$id != id, ],
                    data.frame(script = CURRENT_SCRIPT, id = id, block = if (length(BLOCKS_RUN) > 0) tail(BLOCKS_RUN, 1) else "",
                               title = title, look_for = look_for, rows = nrow(table), fingerprint = fingerprint,
                               time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
  invisible(table)
}
review_show <- function(id, n = 40) {
  found <- review_find(id)
  table <- if (file.exists(found$table_file)) read.csv(found$table_file, colClasses = "character", check.names = FALSE) else data.frame(note = "table file missing")
  review_print(id, found$point$title, found$point$look_for, table, review_states(found$point[, c("id", "fingerprint")]), n)
  cat("  | (shown again from ", found$table_file, "; made by ", found$point$script, ")\n", sep = "")
  invisible(table)
}
review_find <- function(id) {
  point <- REVIEWS[REVIEWS$id == id, ]                                     # shown in this session
  where <- if (exists("WORK_DIR")) file.path(WORK_DIR, "reviews") else ""
  if (nrow(point) == 0 && exists("WORK_DIR") && dir.exists(WORK_DIR)) {     # shown in an earlier session (the work folder)
    saved <- review_points_saved()
    point <- saved[saved$id == id, ]
  }
  if (nrow(point) == 0 && exists("REVIEW_BOOK") && exists("BUILD_DIR")) {   # a frozen build loaded by 15_load_master.R
    point <- REVIEW_BOOK[REVIEW_BOOK$id == id, ]
    where <- file.path(BUILD_DIR, "reviews")
  }
  if (nrow(point) == 0) stop("Review point ", id, " has not been shown yet: run its block, look at it, then confirm it.", call. = FALSE)
  list(point = point[nrow(point), ], table_file = file.path(where, paste0(id, ".csv")))
}
review_print <- function(id, title, look_for, table, state, n) {
  cat("\n  +", strrep("-", 78), "\n", sep = "")
  cat("  | PLEASE CHECK AND CONFIRM   ", id, "   ", title, "\n", sep = "")
  for (line in strwrap(paste("Look for:", look_for), width = 76)) cat("  | ", line, "\n", sep = "")
  cat("  +", strrep("-", 78), "\n", sep = "")
  look(table, NULL, n = n)
  if (state$status == "confirmed") {
    cat("  | -> confirmed by ", state$confirmed_by, " on ", state$confirmed_on, " for these numbers\n", sep = "")
  } else if (state$status == "CHANGED since confirmed") {
    cat("  | -> CHANGED since ", state$confirmed_by, " confirmed it on ", state$confirmed_on,
        ". Check again; if right, type:  confirm(\"", id, "\")\n", sep = "")
  } else {
    cat("  | -> not confirmed yet. If it is right, type:  confirm(\"", id, "\")\n", sep = "")
  }
}

confirm <- function(id, note = "") {
  point <- review_find(id)$point          # this session, the work folder, or a build loaded by 15_load_master.R
  user <- Sys.getenv("USERNAME", Sys.getenv("USER", Sys.info()[["user"]]))
  line <- data.frame(id = id, fingerprint = point$fingerprint, title = point$title, script = point$script,
                     confirmed_by = user, confirmed_on = format(Sys.time(), "%Y-%m-%d %H:%M"), note = note)
  signoff_file <- file.path(MASTER_DIR, "review_signoff.csv")
  earlier <- if (file.exists(signoff_file)) read.csv(signoff_file, stringsAsFactors = FALSE, colClasses = "character") else NULL
  write.csv(rbind(earlier, line), signoff_file, row.names = FALSE)
  cat("  confirmed ", id, " (", point$title, ") for these numbers [fingerprint ", point$fingerprint, "] by ", user, "\n", sep = "")
  invisible(line)
}

review_status <- function() {
  states <- review_states(review_points_saved())
  look(states |> count(script, status) |> tidyr::pivot_wider(names_from = status, values_from = n, values_fill = 0),
       "review points by script")
  look(states |> filter(status != "confirmed") |> select(id, status, title), "PLEASE CHECK AND CONFIRM", n = 200)
  invisible(states)
}

numbers_summary <- function(table, columns, by = NULL) {
  table <- as.data.frame(table)
  if (is.null(by)) {
    groups <- list(all = seq_len(nrow(table)))
  } else {
    groups <- split(seq_len(nrow(table)), table[by], drop = TRUE, sep = " | ")
  }
  pieces <- list()
  for (group in names(groups)) {
    for (column in columns) {
      x <- suppressWarnings(as.numeric(table[[column]][groups[[group]]]))
      known <- x[is.finite(x)]
      has <- length(known) > 0
      cuts <- if (has) quantile(known, c(0.05, 0.25, 0.5, 0.75, 0.95), names = FALSE) else rep(NA_real_, 5)
      pieces[[length(pieces) + 1]] <- data.frame(
        group = group, column = column, rows = length(x), empty = sum(!is.finite(x)), zero = sum(known == 0),
        negative = sum(known < 0), min = if (has) min(known) else NA_real_, p05 = cuts[1], p25 = cuts[2], median = cuts[3],
        p75 = cuts[4], p95 = cuts[5], max = if (has) max(known) else NA_real_, mean = if (has) mean(known) else NA_real_,
        total = if (has) sum(known) else NA_real_)
    }
  }
  result <- do.call(rbind, pieces)
  if (is.null(by)) result$group <- NULL else names(result)[1] <- paste(by, collapse = " | ")
  result
}

shares <- function(table, column, by = NULL) {
  counts <- as.data.frame(table) |> count(across(all_of(c(by, column))), name = "rows")
  if (is.null(by)) {
    counts$pct <- round(100 * counts$rows / sum(counts$rows), 2)
  } else {
    counts <- counts |> group_by(across(all_of(by))) |> mutate(pct = round(100 * rows / sum(rows), 2)) |> ungroup()
  }
  as.data.frame(counts)
}

## -- the inside of the review tools (you never call these yourself) --
## what is shown, as a table
write_review_book <- function(book, build_dir, build_version) {
  write.csv(book, file.path(build_dir, "review_book.csv"), row.names = FALSE)
  dir.create(file.path(build_dir, "reviews"), showWarnings = FALSE)
  for (table_file in book$table_file) {
    if (file.exists(file.path(WORK_DIR, table_file))) file.copy(file.path(WORK_DIR, table_file), file.path(build_dir, table_file), overwrite = TRUE)
  }
  writeLines(c(paste0("# Review book -- ", build_version), "",
               paste0("Every PLEASE CHECK AND CONFIRM point of this build: ", sum(book$status == "confirmed"), " confirmed, ",
                      sum(book$status == "CHANGED since confirmed"), " changed since confirmed, ",
                      sum(book$status == "not confirmed yet"), " not confirmed yet (the status when this file was written; ",
                      "15_load_master.R works it out again against the sign-offs of the day)."),
               "The table each point showed is in reviews/<id>.csv.", "",
               "| id | script | what it shows | look for | status | confirmed by | on |", "|---|---|---|---|---|---|---|",
               paste0("| ", book$id, " | ", book$script, " | ", gsub("|", "/", book$title, fixed = TRUE), " | ", gsub("|", "/", book$look_for, fixed = TRUE), " | ",
                      book$status, " | ", book$confirmed_by, " | ", book$confirmed_on, " |")),
             file.path(build_dir, "review_book.md"))
  invisible(book)
}
as_review_table <- function(shown) {
  if (is.data.frame(shown)) return(as.data.frame(shown))
  if (is.list(shown) || !is.null(names(shown))) return(data.frame(item = names(shown), value = unlist(unname(shown))))
  data.frame(value = shown)
}
## the fingerprint of a table's numbers (7 significant digits): the same numbers give the same fingerprint on any machine
review_fingerprint <- function(table) {
  for (column in names(table)) {
    if (is.numeric(table[[column]])) table[[column]] <- signif(table[[column]], 7)
    if (is.factor(table[[column]]))  table[[column]] <- as.character(table[[column]])
  }
  text <- paste(capture.output(write.csv(table, stdout(), row.names = FALSE)), collapse = "\n")
  temporary <- tempfile()
  writeBin(charToRaw(enc2utf8(text)), temporary)
  fingerprint <- substr(unname(tools::md5sum(temporary)), 1, 12)
  unlink(temporary)
  fingerprint
}
## a table as it is printed for a person: commas, no scientific notation, 4 significant digits below 1,000
## (years, quarter indexes, charter numbers, FIPS and other codes are printed without commas)
review_display <- function(table) {
  for (column in names(table)) {
    x <- table[[column]]
    if (is.numeric(x)) {
      code_like <- grepl("year|qidx|number|code|fips|^id$|_id$|period", column, ignore.case = TRUE)
      whole <- !is.na(x) & (x == round(x) | abs(x) >= 1000)
      shown <- rep("NA", length(x))
      shown[whole]  <- format(round(x[whole]), big.mark = if (code_like) "" else ",", scientific = FALSE, trim = TRUE)
      other <- !is.na(x) & !whole
      shown[other] <- formatC(signif(x[other], 4), format = "fg", digits = 4, big.mark = ",")
      table[[column]] <- shown
    }
  }
  table
}
## the sign-offs on file, and the status of review points against them
review_signoffs <- function() {
  signoff_file <- file.path(MASTER_DIR, "review_signoff.csv")
  if (!file.exists(signoff_file)) return(data.frame(id = character(), fingerprint = character(), confirmed_by = character(), confirmed_on = character()))
  read.csv(signoff_file, stringsAsFactors = FALSE, colClasses = "character")
}
review_states <- function(points) {
  signoffs <- review_signoffs()
  points$status <- rep("not confirmed yet", nrow(points)); points$confirmed_by <- rep("", nrow(points)); points$confirmed_on <- rep("", nrow(points))
  for (i in seq_len(nrow(points))) {
    mine <- signoffs[signoffs$id == points$id[i], ]
    if (nrow(mine) == 0) next
    same <- mine[mine$fingerprint == points$fingerprint[i], ]
    latest <- if (nrow(same) > 0) same[nrow(same), ] else mine[nrow(mine), ]
    points$status[i] <- if (nrow(same) > 0) "confirmed" else "CHANGED since confirmed"
    points$confirmed_by[i] <- latest$confirmed_by
    points$confirmed_on[i] <- latest$confirmed_on
  }
  points
}
## every review point saved in the work folder, with this session's newer ones in their place
review_points_saved <- function() {
  saved <- REVIEWS[0, ]
  for (path in list.files(WORK_DIR, pattern = "^_reviews_.*\\.csv$", full.names = TRUE)) {
    one <- read.csv(path, stringsAsFactors = FALSE, colClasses = "character")
    one$rows <- as.integer(one$rows)
    if (nrow(one) > 0) saved <- rbind(saved, one[, names(REVIEWS)])
  }
  saved <- saved[!saved$id %in% REVIEWS$id, ]
  rbind(saved, REVIEWS)
}

## ----------------------------------------------------------------------------
## start_script(name)     the first line of every build script
##   Starts the script's check log afresh (a re-run replaces the old results),
##   reads the list of blocks the script contains, and marks the script's
##   previously saved outputs as UNFINISHED until finish_script() runs again.
##   That way a later script can never load outputs of a half-run script.
## ----------------------------------------------------------------------------
start_script <- function(script_name) {
  if (!exists("WORK_DIR")) stop("Run 01_setup.R first: it sets the folders and loads the tools.", call. = FALSE)
  ## expected_values.csv is read again at the start of every script, so a copy just put in
  ## CODE_DIR counts at once (01_setup.R reads it first, and checks it: L1-IN-01, L1-IN-02)
  if (file.exists(file.path(CODE_DIR, "expected_values.csv"))) {
    expected <- read.csv(file.path(CODE_DIR, "expected_values.csv"), stringsAsFactors = FALSE)
    expected$hard <- as.logical(expected$hard)
    EXPECTED <<- expected
  }

  script_file <- file.path(CODE_DIR, paste0(script_name, ".R"))
  if (!file.exists(script_file)) stop("No such script: ", script_file, call. = FALSE)
  script_lines <- readLines(script_file, warn = FALSE)
  block_lines  <- grep('^block\\("', script_lines, value = TRUE)            # every line that starts a block
  BLOCKS_EXPECTED <<- sub('^block\\("([^"]+)".*$', "\\1", block_lines)    # their ids: "M2.1", "M2.2", ...
  BLOCKS_RUN      <<- character(0)
  CURRENT_SCRIPT  <<- script_name
  SCRIPT_STARTED  <<- Sys.time()

  CHECK_LOG   <<- CHECK_LOG[CHECK_LOG$script != script_name, ]
  FIELD_NOTES <<- FIELD_NOTES[FIELD_NOTES$script != script_name, ]
  INPUTS      <<- INPUTS[INPUTS$script != script_name, ]
  ANCHORS     <<- ANCHORS[ANCHORS$script != script_name, ]
  REVIEWS     <<- REVIEWS[REVIEWS$script != script_name, ]

  status_file <- file.path(WORK_DIR, paste0("_status_", script_name, ".csv"))
  had_outputs <- file.exists(status_file)
  if (had_outputs) file.remove(status_file)

  cat("\n##############################################################################\n")
  cat("##  ", script_name, "   started ", format(SCRIPT_STARTED, "%Y-%m-%d %H:%M"), "\n", sep = "")
  cat("##  blocks in this script: ", paste(BLOCKS_EXPECTED, collapse = " "), "\n", sep = "")
  if (had_outputs) cat("##  its previously saved outputs are now marked UNFINISHED until finish_script() runs\n")
  cat("##############################################################################\n")
  invisible(BLOCKS_EXPECTED)
}

## ----------------------------------------------------------------------------
## block(id, title)       the first line of every block
##   Prints the block's heading and ticks it off. finish_script() refuses to
##   save if a block of the script was never run since start_script().
## ----------------------------------------------------------------------------
block <- function(id, title) {
  if (!id %in% BLOCKS_EXPECTED) {
    cat("  (note: block", id, "is not in the list start_script() read -- was start_script() run for this script?)\n")
  }
  BLOCKS_RUN <<- c(BLOCKS_RUN, id)
  cat("\n==== ", id, "  ", title, " ", strrep("=", max(3, 70 - nchar(title))), "\n", sep = "")
  invisible(id)
}

## how an object is described in one line: "372,118 rows x 85 columns" or its value
describe_object <- function(value) {
  if (is.data.frame(value)) return(paste0(fmt(nrow(value)), " rows x ", ncol(value), " columns"))
  if (length(value) == 1)   return(paste0("value ", as.character(value)))
  paste0(class(value)[1], " of length ", length(value))
}

## reads the finished time of a script from its status file (NA if not finished)
script_finished_time <- function(script_name) {
  status_file <- file.path(WORK_DIR, paste0("_status_", script_name, ".csv"))
  if (!file.exists(status_file)) return(as.POSIXct(NA))
  status <- read.csv(status_file, stringsAsFactors = FALSE)
  as.POSIXct(status$finished[1], format = "%Y-%m-%d %H:%M:%S")
}

## ----------------------------------------------------------------------------
## need(objects, from)
##   Loads objects that an earlier script SAVED (finished, with no FAIL) from
##   the work folder into memory, and prints one line for each. It always
##   loads the saved copy, so every script starts from exactly what the
##   earlier script finished with -- in this session or a fresh one.
##   Example:   need(c("cr", "cu"), from = "03_callreport")
##   It stops if that script has not been run to the end, and warns if a
##   script before it was re-run after it finished (then re-run `from` first).
## ----------------------------------------------------------------------------
need <- function(objects, from) {
  finished_at <- script_finished_time(from)
  if (is.na(finished_at)) {
    stop(sprintf("'%s' has no finished outputs in the work folder.\n  Run %s.R from its first block to its last line (finish_script), then come back.", from, from),
         call. = FALSE)
  }

  position <- match(from, SCRIPT_ORDER)
  if (!is.na(position) && position > 1) {
    for (earlier in setdiff(SCRIPT_ORDER[1:(position - 1)], "01_setup")) {     # 01 runs in every session and saves no tables
      earlier_time <- script_finished_time(earlier)
      if (!is.na(earlier_time) && earlier_time > finished_at) {
        check(FALSE, paste0("L0-FLOW-", substr(from, 1, 2)),
              paste0(earlier, " was re-run AFTER ", from, " finished: re-run ", from, " (and what follows it) so it uses the new outputs"),
              soft = TRUE)
      }
    }
  }

  for (object_name in objects) {
    path <- file.path(WORK_DIR, paste0(from, "__", object_name, ".rds"))
    if (!file.exists(path)) stop("need(): ", from, " did not save '", object_name, "' (no file ", basename(path), ")", call. = FALSE)
    value <- readRDS(path)
    assign(object_name, value, envir = .GlobalEnv)
    cat(sprintf("  loaded %-18s from %-14s (finished %s): %s\n", object_name, from,
                format(finished_at, "%d %b %H:%M"), describe_object(value)))
  }
  invisible(objects)
}

## ----------------------------------------------------------------------------
## finish_script(objects)      the last line of every build script
##   Prints the script's check summary (every WARN and FAIL in full), then
##   SAVES the objects listed to the work folder -- but only if
##     every block of the script was run since start_script(), and
##     no check of the script FAILED.
##   Otherwise it saves nothing and says why. It also saves the script's check
##   log, codebook lines, input register and anchors as small CSV files, and a
##   status file that need() reads.
## ----------------------------------------------------------------------------
finish_script <- function(objects = character(0)) {
  script <- CURRENT_SCRIPT
  my_checks <- CHECK_LOG[CHECK_LOG$script == script, ]
  n_pass <- sum(my_checks$result == "PASS")
  n_warn <- sum(my_checks$result == "WARN")
  n_fail <- sum(my_checks$result == "FAIL")
  blocks_not_run  <- setdiff(BLOCKS_EXPECTED, BLOCKS_RUN)
  objects_missing <- objects[!vapply(objects, exists, logical(1), envir = .GlobalEnv)]

  cat("\n##############################################################################\n")
  cat(sprintf("##  %s: %d checks -- %d PASS, %d WARN, %d FAIL\n", script, nrow(my_checks), n_pass, n_warn, n_fail))
  not_passed <- my_checks[my_checks$result != "PASS", ]
  for (i in seq_len(nrow(not_passed))) {
    cat(sprintf("##    %s  %-11s %s  = %s  (expected %s)\n", not_passed$result[i], not_passed$id[i],
                not_passed$statement[i], not_passed$value[i], not_passed$expected[i]))
  }

  if (length(blocks_not_run) > 0 || n_fail > 0 || length(objects_missing) > 0) {
    cat("##\n##  NOT SAVED. The next script cannot use this script's outputs until this is fixed:\n")
    if (n_fail > 0)                  cat("##    - ", n_fail, " check(s) FAILED (listed above)\n", sep = "")
    if (length(blocks_not_run) > 0)  cat("##    - blocks not run since start_script(): ", paste(blocks_not_run, collapse = " "), "\n", sep = "")
    if (length(objects_missing) > 0) cat("##    - objects that do not exist: ", paste(objects_missing, collapse = " "), "\n", sep = "")
    cat("##############################################################################\n")
    return(invisible(FALSE))
  }

  object_lines <- character(0)
  for (object_name in objects) {
    value <- get(object_name, envir = .GlobalEnv)
    path  <- file.path(WORK_DIR, paste0(script, "__", object_name, ".rds"))
    saveRDS(value, path)
    object_lines <- c(object_lines, paste0(object_name, " (", describe_object(value), ")"))
  }
  write.csv(my_checks, file.path(WORK_DIR, paste0("_checks_", script, ".csv")), row.names = FALSE)
  write.csv(FIELD_NOTES[FIELD_NOTES$script == script, ], file.path(WORK_DIR, paste0("_fields_", script, ".csv")), row.names = FALSE)
  write.csv(INPUTS[INPUTS$script == script, ],           file.path(WORK_DIR, paste0("_inputs_", script, ".csv")), row.names = FALSE)
  write.csv(ANCHORS[ANCHORS$script == script, ],         file.path(WORK_DIR, paste0("_anchors_", script, ".csv")), row.names = FALSE)
  write.csv(REVIEWS[REVIEWS$script == script, ],         file.path(WORK_DIR, paste0("_reviews_", script, ".csv")), row.names = FALSE)
  status <- data.frame(script = script, started = format(SCRIPT_STARTED, "%Y-%m-%d %H:%M:%S"),
                       finished = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                       n_pass = n_pass, n_warn = n_warn, n_fail = n_fail,
                       objects = paste(objects, collapse = " "),
                       r_version = R.version.string, user = Sys.getenv("USERNAME", Sys.getenv("USER", Sys.info()[["user"]])))
  write.csv(status, file.path(WORK_DIR, paste0("_status_", script, ".csv")), row.names = FALSE)

  cat("##\n##  SAVED to the work folder (", WORK_DIR, "):\n", sep = "")
  for (line in object_lines) cat("##    ", line, "\n", sep = "")
  my_reviews <- REVIEWS[REVIEWS$script == script, ]
  if (nrow(my_reviews) > 0) {
    states <- review_states(my_reviews)
    cat(sprintf("##\n##  REVIEW POINTS: %d shown -- %d confirmed for these numbers, %d CHANGED since confirmed, %d not confirmed yet\n",
                nrow(my_reviews), sum(states$status == "confirmed"), sum(states$status == "CHANGED since confirmed"),
                sum(states$status == "not confirmed yet")))
    to_look_at <- states$id[states$status != "confirmed"]
    if (length(to_look_at) > 0) cat("##    PLEASE CHECK AND CONFIRM:", paste(to_look_at, collapse = " "), "\n")
  }
  cat("##############################################################################\n")
  tables <- objects[vapply(objects, function(o) is.data.frame(get(o, envir = .GlobalEnv)), logical(1))]
  warn_name_clashes(tables)
  invisible(TRUE)
}

## ----------------------------------------------------------------------------
## warn_name_clashes(tables)
##   THE first_q TRAP (Part 2, RQ7): inside dplyr verbs, a COLUMN beats an
##   object in memory with the same name. `filter(d, qidx == first_q)` used
##   each credit union's own first_q column, not the number in memory, and
##   undercounted silently. The build scripts name their own numbers in
##   CAPITALS (LATEST_Q, ...) so they can never clash with a lower-case column;
##   this tool warns when something in memory DOES share a column's name.
## ----------------------------------------------------------------------------
warn_name_clashes <- function(tables) {
  in_memory <- ls(envir = .GlobalEnv)
  in_memory <- in_memory[grepl("^[a-z]", in_memory)]                       # lower-case names only
  is_short_value <- vapply(in_memory, function(o) {                         # the trap is a NUMBER or a short vector, not a table
    value <- get(o, envir = .GlobalEnv)
    is.atomic(value) && length(value) <= 10
  }, logical(1))
  in_memory <- in_memory[is_short_value]
  for (table_name in tables) {
    columns <- names(get(table_name, envir = .GlobalEnv))
    clash <- intersect(setdiff(in_memory, tables), columns)
    if (length(clash) > 0) {
      cat("  ** NAME CLASH: these objects in memory have the same name as a column of", table_name, ":",
          paste(clash, collapse = ", "), "\n",
          "     Inside filter()/mutate() the COLUMN wins. Rename or remove the objects (rm(...)) before analysis.\n")
    }
  }
  invisible(NULL)
}

## ----------------------------------------------------------------------------
## describe_field(table, field, meaning, source = "", module = "")
##   Records one codebook line: what a column means and where it comes from.
##   13_freeze.R refuses to freeze a build with a column that has no line, so
##   the codebook is generated FROM the build and cannot be incomplete.
## ----------------------------------------------------------------------------
describe_field <- function(table, field, meaning, source = "", module = "") {
  already_there <- FIELD_NOTES$table == table & FIELD_NOTES$field == field & FIELD_NOTES$script == CURRENT_SCRIPT
  FIELD_NOTES <<- FIELD_NOTES[!already_there, ]
  FIELD_NOTES <<- rbind(FIELD_NOTES, data.frame(script = CURRENT_SCRIPT, table = table, field = field,
                                                meaning = meaning, source = source, module = module))
  invisible(NULL)
}

## ----------------------------------------------------------------------------
## add_anchor(key, value, label, table, formula)
##   Records one number the report may quote, with its formula in words.
##   A slide, a map or a paragraph quotes an anchor, never a number typed by hand.
## ----------------------------------------------------------------------------
add_anchor <- function(key, value, label, table, formula) {
  ANCHORS <<- ANCHORS[ANCHORS$key != key, ]
  ANCHORS <<- rbind(ANCHORS, data.frame(script = CURRENT_SCRIPT, key = key, value = as.numeric(value),
                                        label = label, table = table, formula = formula))
  shown <- if (grepl("year|quarter", key)) as.character(value) else fmt(as.numeric(value))
  cat(sprintf("  anchor %-34s = %s   (%s)\n", key, shown, label))
  invisible(value)
}

## ----------------------------------------------------------------------------
## anchor(key)                         (for analyses, after 15_load_master.R)
##   The value of one anchor of the loaded build: anchor("rural_cus_ref_all") -> 474.
## register_result(rq, key, value, note)        rq: the question's number, 7 or "rq7"
##   Writes a number an analysis will quote to output/rqN/rqN_results.csv,
##   stamped with the build it came from: the trail from a sentence in the
##   report back to a frozen build. Re-registering a key replaces its line.
## ----------------------------------------------------------------------------
anchor <- function(key) {
  if (!key %in% ANCHORS$key) stop("No anchor called '", key, "' in this build")
  ANCHORS$value[ANCHORS$key == key]
}
register_result <- function(rq, key, value, note = "") {
  rq <- sub("^rq", "", as.character(rq), ignore.case = TRUE)          # 7 and "rq7" both mean research question 7
  register_file <- file.path(OUT_DIR, paste0("rq", rq), paste0("rq", rq, "_results.csv"))
  dir.create(dirname(register_file), recursive = TRUE, showWarnings = FALSE)
  new_row <- data.frame(rq = rq, key = key, value = as.character(value), note = note, master = MASTER_VERSION,
                        when = format(Sys.time(), "%Y-%m-%d %H:%M"))
  if (file.exists(register_file)) {
    old_rows <- read.csv(register_file, stringsAsFactors = FALSE, colClasses = "character")
    new_row <- rbind(old_rows[old_rows$key != key, ], new_row)
  }
  write.csv(new_row, register_file, row.names = FALSE)
  invisible(new_row)
}

## ----------------------------------------------------------------------------
## file_fingerprint(path)  -- the md5 fingerprint: changes if one byte changes
## register_input(path, source_url, how) -- adds a raw file to the inputs register
##   A file over 200 MB (the OCE panel) is not fingerprinted here, because
##   reading 4.8 GB across the S: drive in every session would take minutes;
##   13_freeze.R fingerprints every input, big or small, once per build.
## ----------------------------------------------------------------------------
file_fingerprint <- function(path) {
  unname(tools::md5sum(path))
}

register_input <- function(path, source_url = "", how = "downloaded") {
  if (!file.exists(path)) stop("register_input: no such file: ", path)
  INPUTS <<- INPUTS[!(INPUTS$path == path & INPUTS$script == CURRENT_SCRIPT), ]
  INPUTS <<- rbind(INPUTS, data.frame(script = CURRENT_SCRIPT, file = basename(path), path = path,
                                      bytes = file.size(path),
                                      modified = format(file.mtime(path), "%Y-%m-%d %H:%M"),
                                      md5 = if (file.size(path) <= 200e6) file_fingerprint(path) else "at freeze",   # a big file (the panel) is fingerprinted once, by 13_freeze
                                      source_url = source_url, how = how,
                                      recorded = format(Sys.time(), "%Y-%m-%d %H:%M")))
  invisible(path)
}

## ----------------------------------------------------------------------------
## need_file(path, what_to_do)
##   Stops with a clear instruction if an input file is not where it should be.
## ----------------------------------------------------------------------------
need_file <- function(path, what_to_do) {
  if (!file.exists(path)) {
    stop("\n  MISSING INPUT: ", path, "\n  WHAT TO DO:    ", what_to_do, "\n", call. = FALSE)
  }
  invisible(path)
}

## ----------------------------------------------------------------------------
## download_file(url, destination)
##   Downloads a file ONCE. If the destination already exists it is used as is
##   (a re-run costs nothing; a file saved by hand under that name is picked
##   up). A download that is really a web page saying "blocked" (the proxy
##   returns those with a success code) is deleted and the next method tried.
##   IF IT FAILS: open the URL in a browser, save the file under exactly the
##   name printed, and run the block again.
## ----------------------------------------------------------------------------
if (.Platform$OS.type == "windows") options(download.file.method = "curl")   # "wininet" no longer exists in R 4.6

looks_like_a_web_page <- function(path) {
  first_bytes <- readBin(path, "raw", 400)
  is_zip <- length(first_bytes) >= 2 && first_bytes[1] == as.raw(0x50) && first_bytes[2] == as.raw(0x4b)   # ZIP files start with "PK"
  if (is_zip) return(FALSE)
  first_bytes[first_bytes == as.raw(0)] <- as.raw(32)
  text <- tolower(iconv(rawToChar(first_bytes), from = "", to = "ASCII", sub = ""))
  grepl("<html|<!doctype", text)
}

download_file <- function(url, destination) {
  if (file.exists(destination) && file.size(destination) > 0) {
    if (looks_like_a_web_page(destination)) {
      stop(destination, " is a web page (a proxy block page), not the data file. Delete it and save the real file by hand from ", url, call. = FALSE)
    }
    register_input(destination, url, how = "cached, or saved by hand")
    return(invisible(destination))
  }
  for (method in c("curl", "libcurl", "auto")) {
    worked <- tryCatch({ download.file(url, destination, mode = "wb", method = method, quiet = TRUE); TRUE },
                       error = function(e) FALSE, warning = function(w) FALSE)
    if (worked && file.exists(destination) && file.size(destination) > 0 && !looks_like_a_web_page(destination)) {
      register_input(destination, url, how = "downloaded")
      return(invisible(destination))
    }
    if (file.exists(destination)) unlink(destination)          # a failed or blocked download leaves nothing behind
  }
  stop("Could not download ", url, "\nOpen it in a browser, save it as ", destination, " and run this block again.", call. = FALSE)
}

## ----------------------------------------------------------------------------
## read_text_file(path, latin1 = FALSE, ...)
##   Reads a .txt or .csv file into an ordinary data frame with EVERY column as
##   text: a ZIP code keeps its leading zero, a county code stays "001".
##   Numbers are converted on purpose, later. The separator is detected.
##   latin1 = TRUE for NCUA branch/FOICU files and FDIC files, which contain
##   accented letters (e.g. "Dona Ana" and "Anasco" with an n-tilde) written in the Latin-1 code page.
##   A file that is not there stops with a plain message. (The path goes to
##   fread as file =, so it is only ever read as a file: given input = instead,
##   fread runs a missing path that contains a space -- every path on the S:
##   drive does -- as a Windows command, and fails with a puzzling message.)
## ----------------------------------------------------------------------------
if (!exists("READ_WARNINGS")) READ_WARNINGS <- data.frame(file = character(), warning = character())
read_text_file <- function(path, latin1 = FALSE, ...) {
  if (!file.exists(path)) stop("This file is not there: ", path, call. = FALSE)
  ## a warning from the reader (a ragged line, a stray quote) is kept in READ_WARNINGS
  ## (file + message) instead of scrolling past; scripts print it after reading
  withCallingHandlers(
    data.table::fread(file = path, colClasses = "character", data.table = FALSE, showProgress = FALSE,
                      encoding = if (latin1) "Latin-1" else "unknown", ...),
    warning = function(w) {
      READ_WARNINGS <<- rbind(READ_WARNINGS, data.frame(file = basename(path), warning = substr(conditionMessage(w), 1, 200)))
      invokeRestart("muffleWarning")
    })
}

## Column names made easy to type: "Physical Address County Name2" -> "physical_address_county_name2"
clean_names <- function(table) {
  names(table) <- tolower(gsub("[^A-Za-z0-9]+", "_", trimws(names(table))))
  names(table) <- gsub("^_|_$", "", names(table))
  table
}

## ----------------------------------------------------------------------------
## yes_no_flag(x)
##   A yes/no column as TRUE / FALSE. NCUA writes its site flags (ATM,
##   MemberServices, DriveThru, Shrd_Serv_Cntr_Net) as 1 / 0; other files use
##   Y / N or Yes / No. "1", "Y", "YES", "T", "TRUE" -> TRUE; "0", "N", "NO",
##   "F", "FALSE" -> FALSE; anything else (blank, "?") -> NA, never a guess.
## ----------------------------------------------------------------------------
yes_no_flag <- function(x) {
  x <- toupper(trimws(as.character(x)))
  ifelse(x %in% c("1", "Y", "YES", "T", "TRUE"), TRUE,
         ifelse(x %in% c("0", "N", "NO", "F", "FALSE"), FALSE, NA))
}

## ----------------------------------------------------------------------------
## Quarters as one number:  index = year * 4 + quarter
##   2013Q1 = 8053, 2013Q4 = 8056, 2014Q1 = 8057: the next quarter is always
##   index + 1 and "a year earlier" is always index - 4. To turn the index back
##   into a year, count from zero: (index - 1) %/% 4. Dividing the index itself
##   by 4 puts every fourth quarter into the NEXT year -- that bug cost two
##   quarters of office flows in September 2026. Use these tools, never arithmetic.
## ----------------------------------------------------------------------------
quarter_index  <- function(year, quarter) as.integer(year) * 4L + as.integer(quarter)
quarter_year   <- function(index) (as.integer(index) - 1L) %/% 4L
quarter_number <- function(index) ((as.integer(index) - 1L) %% 4L) + 1L        # %% is the remainder
quarter_label  <- function(index) paste0(quarter_year(index), "Q", quarter_number(index))
label_to_index <- function(label) quarter_index(substr(label, 1, 4), substr(label, 6, 6))   # "2026Q1" -> 8105

## Stata stores a quarter (%tq) as quarters since 1960Q1 (0 = 1960q1, 264 = 2026q1).
stata_quarter_to_index <- function(stata_quarter) {
  stata_quarter <- as.integer(stata_quarter)
  quarter_index(1960L + stata_quarter %/% 4L, stata_quarter %% 4L + 1L)
}

## ----------------------------------------------------------------------------
## county_name_key(name)
##   NCUA writes county names many ways: "St. Louis", "Saint Louis", "ST LOUIS
##   COUNTY". This turns each into one comparable key. The word "city" at the
##   END of a name is KEPT as a marker ("|city"), because in Virginia "Franklin
##   city" and "Franklin County" are two different counties.
## ----------------------------------------------------------------------------
county_name_key <- function(name) {
  key <- enc2utf8(as.character(name))
  if (isTRUE(l10n_info()[["UTF-8"]])) {                                        # accents off: a e i o u n u (written as codes so the file stays plain ASCII)
    key <- chartr("\u00e1\u00e9\u00ed\u00f3\u00fa\u00f1\u00fc\u00c1\u00c9\u00cd\u00d3\u00da\u00d1\u00dc", "aeiounuAEIOUNU", key)
  } else {
    key <- iconv(key, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")       # only in an R session that is not UTF-8
  }
  key <- tolower(key)
  key <- gsub("[-.'`,]", " ", key)                                             # punctuation becomes a space
  key <- gsub("\\s+", " ", trimws(key))
  is_city <- grepl("\\bcity\\b\\s*$", key) & !grepl("city and borough", key)   # ends with "city" (Alaska's "city and borough" does not count)
  key <- gsub("\\b(county|parish|borough|census area|municipality|municipio|planning region|city and borough)\\b", " ", key)
  key <- gsub("\\bcity\\b\\s*$", "", key)
  key <- gsub("\\bst\\b", "saint", key)
  key <- gsub("\\bste\\b", "sainte", key)
  key <- gsub("\\s+", " ", trimws(key))
  key <- paste0(key, ifelse(is_city, "|city", "|county"))
  key[is.na(name) | trimws(as.character(name)) %in% ""] <- NA_character_       # no name, no key
  key
}

## ----------------------------------------------------------------------------
## miles_between(lon1, lat1, lon2, lat2)
##   Straight-line miles between two points (the great-circle formula), so it
##   can be checked against any textbook. Road distance is longer.
## ----------------------------------------------------------------------------
miles_between <- function(lon1, lat1, lon2, lat2) {
  to_radians <- pi / 180
  delta_lat  <- (lat2 - lat1) * to_radians
  delta_lon  <- (lon2 - lon1) * to_radians
  a <- sin(delta_lat / 2)^2 + cos(lat1 * to_radians) * cos(lat2 * to_radians) * sin(delta_lon / 2)^2
  earth_radius_miles <- 3958.8
  earth_radius_miles * 2 * asin(pmin(1, sqrt(a)))
}
