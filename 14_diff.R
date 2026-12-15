## ============================================================================
## 14_diff.R  (module M10)  --  compare with the previous build, then publish
## ============================================================================
## WHAT THIS SCRIPT DOES
##   Compares the build just frozen with the one CURRENT points to (anchors,
##   table sizes, columns), writes build_diff.csv into the new build folder,
##   and publishes the new build -- writes CURRENT -- only if nothing moved
##   more than its tolerance. Every run adds one line to build_history.csv.
##
## TOLERANCES
##   The same quarter rebuilt: nothing should move (anchors within 0.5%,
##   row counts within 0.5%). A new quarter (2026Q1 -> 2026Q2): anchors within
##   5%, row counts -2% to +10%. The quarter markers always move.
##   Small counts: in a new quarter a count anchor (a whole number, such as the
##   22 rural counties with no office in or next to them) may also move by up
##   to 3, even when 3 is more than 5% of it. A count of 22 becoming 24 is a
##   normal quarter; 22 becoming 40 is not.
##   A CHANGED WINDOW: when the previous build's panel started in another
##   quarter (Version 1.0 started in 2010Q1, Version 2.0 in 2000Q2), every table
##   and anchor that counts over time moves on purpose. Those lines stay
##   outside tolerance -- a person must accept them -- and say so in their note.
##   To publish a build whose drift you have read and accept, set
##   PUBLISH_DESPITE_DRIFT <- TRUE and run M10.3 and M10.4 again. The same
##   switch accepts a deliberate change of columns (a column renamed or
##   dropped on purpose): L6-XT-03 then WARNs instead of FAILing. Read
##   build_diff.csv first: an analysis that used a lost column will stop.
## RUN      after 13_freeze.R, block by block.
## ============================================================================

start_script("14_diff")
need(c("BUILD_VERSION"), from = "13_freeze")
BUILD_DIR <- file.path(MASTER_DIR, BUILD_VERSION)
SAME_QUARTER_TOLERANCE_PCT <- 0.5
NEW_QUARTER_TOLERANCE_PCT  <- 5
NEW_QUARTER_COUNT_ALLOWANCE <- 3          # a whole-number anchor may move by this much in a new quarter
PERIOD_MARKERS <- c("first_quarter", "last_quarter", "sod_last_year")
if (!exists("PUBLISH_DESPITE_DRIFT")) PUBLISH_DESPITE_DRIFT <- FALSE

## M10.1  Find the previous build ----------------------------------------------------------
block("M10.1", "The previously published build")
current_file <- file.path(MASTER_DIR, "CURRENT")
PREVIOUS_VERSION <- if (file.exists(current_file)) readLines(current_file, warn = FALSE)[1] else NA
if (!is.na(PREVIOUS_VERSION) && (PREVIOUS_VERSION == BUILD_VERSION || !dir.exists(file.path(MASTER_DIR, PREVIOUS_VERSION)))) PREVIOUS_VERSION <- NA
new_manifest <- read.csv(file.path(BUILD_DIR, "manifest.csv"), stringsAsFactors = FALSE)
SAME_QUARTER <- FALSE
if (!is.na(PREVIOUS_VERSION)) {
  previous_manifest <- read.csv(file.path(MASTER_DIR, PREVIOUS_VERSION, "manifest.csv"), stringsAsFactors = FALSE)
  SAME_QUARTER <- previous_manifest$panel_quarter[1] == new_manifest$panel_quarter[1]
}
TOLERANCE_PCT <- if (SAME_QUARTER) SAME_QUARTER_TOLERANCE_PCT else NEW_QUARTER_TOLERANCE_PCT
WINDOW_CHANGED <- FALSE
WINDOW_NOTE <- ""
if (!is.na(PREVIOUS_VERSION)) {
  previous_settings <- readRDS(file.path(MASTER_DIR, PREVIOUS_VERSION, "build_settings.rds"))
  new_settings      <- readRDS(file.path(BUILD_DIR, "build_settings.rds"))
  WINDOW_CHANGED <- !identical(as.integer(previous_settings$FIRST_QUARTER), as.integer(new_settings$FIRST_QUARTER))
  if (WINDOW_CHANGED) {
    WINDOW_NOTE <- paste0("the panel's first quarter changed (", quarter_label(previous_settings$FIRST_QUARTER), " -> ", quarter_label(new_settings$FIRST_QUARTER),
                          "): a deliberate change of window")
    cat("  ", WINDOW_NOTE, " -- every count over time moves; read build_diff.csv, then accept with PUBLISH_DESPITE_DRIFT <- TRUE\n", sep = "")   ## LOOK
  }
}
cat("  new build:", BUILD_VERSION, "| previously published:", ifelse(is.na(PREVIOUS_VERSION), "none (a first build publishes directly)", PREVIOUS_VERSION),
    "|", if (SAME_QUARTER) "same quarter rebuilt: nothing should move" else "new quarter (or first build)", "\n")   ## LOOK

## M10.2  Compare ------------------------------------------------------------------------------
block("M10.2", "Compare anchors, row counts and columns")
if (is.na(PREVIOUS_VERSION)) {
  BUILD_DIFF <- data.frame(what = "build", item = "first build", previous = "", new = BUILD_VERSION,
                           change_pct = NA_real_, within_tolerance = TRUE, note = "no previous build to compare with")
} else {
  previous_dir <- file.path(MASTER_DIR, PREVIOUS_VERSION)
  anchor_diff <- full_join(read.csv(file.path(previous_dir, "anchors.csv"), stringsAsFactors = FALSE) |> select(key, previous = value),
                           read.csv(file.path(BUILD_DIR, "anchors.csv"), stringsAsFactors = FALSE) |> select(key, new = value), by = "key") |>
    mutate(change_pct = ifelse(!is.na(previous) & previous != 0, 100 * (new - previous) / previous, NA),
           is_count = !is.na(previous) & !is.na(new) & previous == round(previous) & new == round(new),
           allowed_change = abs(previous) * TOLERANCE_PCT / 100,                                  # the percentage rule, in units
           allowed_change = ifelse(!SAME_QUARTER & is_count, pmax(allowed_change, NEW_QUARTER_COUNT_ALLOWANCE), allowed_change),
           within_tolerance = case_when(is.na(previous) ~ TRUE, is.na(new) ~ FALSE, key %in% PERIOD_MARKERS ~ TRUE,
                                        TRUE ~ abs(new - previous) <= allowed_change + 1e-9),
           note = case_when(is.na(previous) ~ "new anchor", is.na(new) ~ "ANCHOR LOST", key %in% PERIOD_MARKERS ~ "quarter marker (moves)",
                            within_tolerance ~ "",
                            !SAME_QUARTER & is_count ~ paste0("outside +/-", TOLERANCE_PCT, "% and +/-", NEW_QUARTER_COUNT_ALLOWANCE),
                            TRUE ~ paste0("outside +/-", TOLERANCE_PCT, "%")),
           what = "anchor", item = key, previous = as.character(previous), new = as.character(new)) |>
    select(what, item, previous, new, change_pct, within_tolerance, note)
  row_diff <- full_join(previous_manifest |> select(table, previous = rows), new_manifest |> select(table, new = rows), by = "table") |>
    mutate(change_pct = ifelse(!is.na(previous), 100 * (new - previous) / previous, NA),
           within_tolerance = case_when(is.na(previous) ~ TRUE, is.na(new) ~ FALSE,
                                        SAME_QUARTER ~ abs(change_pct) <= SAME_QUARTER_TOLERANCE_PCT,
                                        TRUE ~ change_pct >= -2 & change_pct <= 10),
           note = case_when(is.na(previous) ~ "new table", is.na(new) ~ "TABLE LOST", within_tolerance ~ "", TRUE ~ "row count moved more than allowed"),
           what = "rows", item = table, previous = as.character(previous), new = as.character(new)) |>
    select(what, item, previous, new, change_pct, within_tolerance, note)
  field_diff <- full_join(read.csv(file.path(previous_dir, "codebook.csv"), stringsAsFactors = FALSE) |> select(table, field, previous = type),
                          read.csv(file.path(BUILD_DIR, "codebook.csv"), stringsAsFactors = FALSE) |> select(table, field, new = type),
                          by = c("table", "field")) |>
    mutate(within_tolerance = !is.na(new) & (is.na(previous) | previous == new),
           note = case_when(is.na(previous) ~ "new column", is.na(new) ~ "COLUMN LOST", previous != new ~ "COLUMN CHANGED TYPE", TRUE ~ "")) |>
    filter(note != "") |>
    mutate(what = "column", item = paste0(table, ".", field), change_pct = NA_real_, previous = coalesce(previous, ""), new = coalesce(new, "")) |>
    select(what, item, previous, new, change_pct, within_tolerance, note)
  BUILD_DIFF <- bind_rows(anchor_diff, row_diff, field_diff)
  if (WINDOW_CHANGED) BUILD_DIFF$note <- ifelse(!BUILD_DIFF$within_tolerance & BUILD_DIFF$what %in% c("anchor", "rows"),
                                                paste0(BUILD_DIFF$note, "; ", WINDOW_NOTE), BUILD_DIFF$note)
}
BUILD_DIFF$previous_build <- ifelse(is.na(PREVIOUS_VERSION), "", PREVIOUS_VERSION)
BUILD_DIFF$new_build <- BUILD_VERSION
write.csv(BUILD_DIFF, file.path(BUILD_DIR, "build_diff.csv"), row.names = FALSE)
outside_tolerance <- BUILD_DIFF |> filter(!within_tolerance) |> select(what, item, previous, new, change_pct, note)
review("R14-01", paste("Differences OUTSIDE tolerance:", BUILD_VERSION, "vs", ifelse(is.na(PREVIOUS_VERSION), "no previous build", PREVIOUS_VERSION)),
       if (nrow(outside_tolerance) > 0) outside_tolerance else data.frame(note = "none: every anchor, row count and column within tolerance"),
       paste0("none. Each line here stops publication until someone explains it: a column dropped, renamed or retyped on purpose, an anchor or a table lost, ",
              "or a number that moved beyond its tolerance for a known reason (a corrected input, a changed definition). Write the reason in confirm(\"R14-01\", note = \"...\") before setting PUBLISH_DESPITE_DRIFT <- TRUE",
              if (WINDOW_CHANGED) paste0(". THIS BUILD CHANGED THE WINDOW (", WINDOW_NOTE, "): cr, cu, bank_branches, banks_q and the anchors that count from the first quarter (first-quarter counts, entrants) move by design; ",
                                         "the anchors at the reference and last quarters should NOT be on this list") else ""), n = 60)
moved_within <- BUILD_DIFF |>
  filter(within_tolerance, (what %in% c("anchor", "rows") & !is.na(change_pct) & change_pct != 0) | note %in% c("new anchor", "new table", "new column")) |>
  select(what, item, previous, new, change_pct, note)
review("R14-02", "What moved WITHIN tolerance, and what is new (anchors, tables, columns)",
       if (nrow(moved_within) > 0) moved_within else data.frame(note = "nothing moved, nothing new"),
       if (is.na(PREVIOUS_VERSION)) "a first build: there is nothing to compare with, so this says 'nothing moved, nothing new'"
       else if (SAME_QUARTER) "the same quarter rebuilt: nothing should move, so this should say 'nothing moved, nothing new' -- unless this version of the code added an anchor, a table or a column on purpose; any other line is a change in the code or the inputs: find which"
       else "a new quarter: the quarter markers move; small moves in the expected direction (fewer credit unions, more rows in the quarterly tables, a few counties changing coverage); nothing that moves against the trend without a reason; new anchors, tables or columns only if this version of the code added them", n = 60)
if (file.exists(file.path(BUILD_DIR, "review_book.csv"))) {          # add R14-01 and R14-02 to the build's review book
  book <- read.csv(file.path(BUILD_DIR, "review_book.csv"), stringsAsFactors = FALSE, colClasses = "character")
  diff_points <- review_states(REVIEWS[REVIEWS$script == "14_diff", ])
  diff_points$table_file <- file.path("reviews", paste0(diff_points$id, ".csv"))
  book <- rbind(book[!book$id %in% diff_points$id, ], diff_points[, names(book)])
  write_review_book(book, BUILD_DIR, BUILD_VERSION)
  cat("  the build's review book now has", nrow(book), "points (R14-01 and R14-02 added)\n")      ## LOOK
}

## M10.3  The L6 checks ------------------------------------------------------------------------
block("M10.3", "Drift checks (L6)")
check(sum(BUILD_DIFF$what == "anchor" & !BUILD_DIFF$within_tolerance) == 0, "L6-XT-01", "every anchor within tolerance of the previous build",
      sum(BUILD_DIFF$what == "anchor" & !BUILD_DIFF$within_tolerance), 0, soft = TRUE)
check(sum(BUILD_DIFF$what == "rows" & !BUILD_DIFF$within_tolerance) == 0, "L6-XT-02", "every table's row count within tolerance",
      sum(BUILD_DIFF$what == "rows" & !BUILD_DIFF$within_tolerance), 0, soft = TRUE)
check(sum(BUILD_DIFF$what == "column" & !BUILD_DIFF$within_tolerance) == 0, "L6-XT-03",
      "no column lost or changed type (PUBLISH_DESPITE_DRIFT <- TRUE accepts a deliberate change)",
      sum(BUILD_DIFF$what == "column" & !BUILD_DIFF$within_tolerance), 0, soft = PUBLISH_DESPITE_DRIFT)

## M10.4  Publish, or not ----------------------------------------------------------------------
block("M10.4", "Publish (write CURRENT), or not")
drift_free <- all(BUILD_DIFF$within_tolerance)
no_fail    <- sum(CHECK_LOG$result[CHECK_LOG$script == "14_diff"] == "FAIL") == 0
PUBLISHED  <- no_fail && (drift_free || PUBLISH_DESPITE_DRIFT)
if (PUBLISHED) {
  writeLines(BUILD_VERSION, current_file)
  cat("  PUBLISHED:", BUILD_VERSION, "is now CURRENT. 15_load_master.R loads it.\n")            ## LOOK
} else {
  cat("  NOT PUBLISHED. CURRENT still points to", ifelse(is.na(PREVIOUS_VERSION), "nothing", PREVIOUS_VERSION), ".\n",
      "  Read build_diff.csv. If the drift is understood and right, set PUBLISH_DESPITE_DRIFT <- TRUE and run M10.3 and M10.4 again.\n")   ## LOOK
}
history_file <- file.path(MASTER_DIR, "build_history.csv")
history_line <- data.frame(build = BUILD_VERSION, when = format(Sys.time(), "%Y-%m-%d %H:%M"), panel_quarter = new_manifest$panel_quarter[1],
                           previous = ifelse(is.na(PREVIOUS_VERSION), "", PREVIOUS_VERSION), published = PUBLISHED,
                           outside_tolerance = sum(!BUILD_DIFF$within_tolerance), user = Sys.getenv("USERNAME", Sys.getenv("USER", Sys.info()[["user"]])))
history <- if (file.exists(history_file)) rbind(read.csv(history_file, stringsAsFactors = FALSE, colClasses = "character"),
                                               data.frame(lapply(history_line, as.character))) else history_line
write.csv(history, history_file, row.names = FALSE)
look(history, "build history (developer builds)")                                               ## LOOK

finish_script(c("PUBLISHED"))
cat("\nNext: in a FRESH R session, source 15_load_master.R to load the published build.\n")
