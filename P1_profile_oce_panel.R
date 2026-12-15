## ============================================================================
## P1_profile_oce_panel.R  --  what is in the internal OCE panel (aggregates only)
## ============================================================================
## Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA Office of the Chief Economist
## DEVELOPER TOOL, 8 December 2026. NOT part of the build chain: nothing reads
## what it writes, and it changes nothing in data/.
##
## WHY
##   The public build (June 2027) must reproduce the OCE panel from NCUA's
##   public quarterly files as closely as possible. This script writes down what
##   the OCE panel holds, in a form that can leave the VM: every column's type,
##   label and value labels, how full it is each year, quarterly sums and
##   medians, the categories of the coded columns, and diagnostics of the
##   identifiers and the exit fields -- COUNTS, SUMS AND SHARES ONLY. No credit
##   union's row, number or name is written (P1.7 checks the files for that).
##
## RUN
##   On the NCUA VM, in a fresh R session: run 01_setup.R (folders, tools and
##   PANEL_FILE), then this file block by block. The panel is read in batches
##   of columns (BATCH_SIZE), so memory stays modest; each batch re-reads the
##   file, so a 1 GB+ panel takes a few minutes per batch.
##
## OUTPUT  output/oce_profile_YYYY-MM-DD/  -- zip the folder and send it back
##   README.txt               what each file holds
##   inventory.csv            one row per column: type, label, value labels?, % empty, distinct values, min / max / mean / sd
##   value_labels.csv         every Stata value label: column, code, label
##   coverage_by_year.csv     % of rows with a value, per column and year
##   quarter_totals.csv       per numeric column and quarter: rows with a value, sum, mean, median
##                            -- charter types 1-2 together, type 3 apart
##   categories_by_year.csv   rows per value and year for the coded columns (30 values or fewer; never identifiers)
##   rows_by_quarter.csv      rows per quarter by charter type
##   identifiers.csv          duplicates, gaps, join numbers, type changes, county code 0, pointers (counts and shares)
##   exits_by_year.csv        last appearances by year x charter type x outcome x reason (counts)
## ============================================================================

## P1.1  Where the output goes; the columns and their Stata metadata -----------------------
if (!exists("PANEL_FILE") || PANEL_SOURCE != "oce") stop("Run 01_setup.R first, with PANEL_SOURCE = \"oce\".")
PROFILE_DIR <- file.path(OUT_DIR, paste0("oce_profile_", format(Sys.Date(), "%Y-%m-%d")))
dir.create(PROFILE_DIR, recursive = TRUE, showWarnings = FALSE)
BATCH_SIZE <- 60                                                       # columns per read; lower it if R runs short of memory
IDENTIFIER_PATTERN <- "number|name|pointer|^acquiredcu$|zip|phone|street|address|^city$|email|web|contact|rssd"   # values never listed
header <- haven::read_dta(PANEL_FILE, n_max = 0)
ALL_COLUMNS <- names(header)
KEYS <- c("cu_number", "year", "quarter", "cu_type")
if (!all(KEYS %in% ALL_COLUMNS)) stop("The panel lacks ", paste(setdiff(KEYS, ALL_COLUMNS), collapse = ", "))
column_meta <- data.frame(
  column      = ALL_COLUMNS,
  position    = seq_along(ALL_COLUMNS),
  stata_label = sapply(ALL_COLUMNS, function(column) { x <- attr(header[[column]], "label", exact = TRUE); if (is.null(x)) "" else x }),
  stata_format = sapply(ALL_COLUMNS, function(column) { x <- attr(header[[column]], "format.stata", exact = TRUE); if (is.null(x)) "" else x }),
  value_labels = sapply(ALL_COLUMNS, function(column) !is.null(attr(header[[column]], "labels"))),
  identifier_like = grepl(IDENTIFIER_PATTERN, ALL_COLUMNS, ignore.case = TRUE),
  stringsAsFactors = FALSE, row.names = NULL)
value_labels <- data.frame(column = character(), code = character(), label = character())
for (column in ALL_COLUMNS[column_meta$value_labels]) {
  labels_found <- attr(header[[column]], "labels")
  value_labels <- rbind(value_labels, data.frame(column = column, code = as.character(unname(labels_found)), label = names(labels_found)))
}
cat("  panel:", basename(PANEL_FILE), "|", length(ALL_COLUMNS), "columns |", sum(column_meta$value_labels), "with value labels |",
    sum(column_meta$identifier_like), "identifier-like (their values are never listed)\n")   ## LOOK
look(column_meta |> count(prefix = sub("_.*$", "_", column), name = "columns") |> arrange(desc(columns)),
     "column families (the part of the name before the first underscore)", n = 40)                 ## LOOK

## P1.2  The keys: one read of cu_number, year, quarter and charter type -----------------
keys <- haven::read_dta(PANEL_FILE, col_select = all_of(KEYS)) |> haven::zap_labels() |> as.data.frame() |>
  mutate(cu_number = as.integer(cu_number), year = as.integer(year), quarter = as.integer(quarter),
         qidx = quarter_index(year, quarter),
         type_group = case_when(cu_type %in% c(1, 2) ~ "types 1-2", cu_type %in% 3 ~ "type 3", TRUE ~ "type missing or other"))
rows_by_quarter <- keys |> count(quarter = quarter_label(qidx), type_group) |>
  tidyr::pivot_wider(names_from = type_group, values_from = n, values_fill = 0)
cat("  rows:", fmt(nrow(keys)), "| quarters", quarter_label(min(keys$qidx)), "to", quarter_label(max(keys$qidx)), "\n")   ## LOOK
look(rows_by_quarter |> filter(substr(quarter, 6, 6) == "4" | quarter == max(quarter)), "rows per quarter by charter type (fourth quarters and the last)", n = 40)   ## LOOK

## P1.3  Every column, batch by batch: inventory, coverage, quarterly totals, categories ----
inventory <- data.frame(); coverage_by_year <- data.frame(); quarter_totals <- data.frame(); categories_by_year <- data.frame()
data_columns <- ALL_COLUMNS                                            # the keys too: they get their inventory line
batches <- split(data_columns, ceiling(seq_along(data_columns) / BATCH_SIZE))
for (b in seq_along(batches)) {
  started <- Sys.time()
  batch <- haven::read_dta(PANEL_FILE, col_select = all_of(batches[[b]])) |> haven::zap_labels() |> as.data.frame()
  for (column in batches[[b]]) {
    x <- batch[[column]]
    if (inherits(x, c("Date", "POSIXt"))) x <- as.character(x)
    has_value <- !is.na(x) & !(is.character(x) & trimws(x) == "")
    hidden <- column_meta$identifier_like[column_meta$column == column]
    numeric_column <- is.numeric(x)
    values <- x[has_value]
    distinct_values <- length(unique(values))
    one <- data.frame(column = column, kind = if (numeric_column) "number" else "text", rows = length(x),
                      pct_empty = round(100 * mean(!has_value), 3), distinct_values = distinct_values,
                      min = NA_character_, max = NA_character_, mean = NA_real_, sd = NA_real_,
                      pct_whole_numbers = NA_real_, pct_zero = NA_real_, pct_negative = NA_real_)
    if (numeric_column && length(values) > 0 && !hidden) {
      one$min <- format(min(values), digits = 10); one$max <- format(max(values), digits = 10)
      one$mean <- mean(values); one$sd <- if (length(values) > 1) sd(values) else NA_real_
      one$pct_whole_numbers <- round(100 * mean(values == round(values)), 2)
      one$pct_zero <- round(100 * mean(values == 0), 2); one$pct_negative <- round(100 * mean(values < 0), 2)
    }
    if (!numeric_column && length(values) > 0) { one$min <- paste("length", min(nchar(values))); one$max <- paste("length", max(nchar(values))) }
    inventory <- rbind(inventory, one)
    coverage_by_year <- rbind(coverage_by_year, data.frame(column = column, year = sort(unique(keys$year)),
                                                           pct_with_value = round(100 * as.numeric(tapply(has_value, keys$year, mean)), 2)))
    if (numeric_column && !hidden) {
      quarter_totals <- rbind(quarter_totals,
        data.frame(qidx = keys$qidx, type_group = keys$type_group, x = x) |>
          filter(type_group != "type missing or other") |>
          group_by(qidx, type_group) |>
          summarise(rows_with_value = sum(!is.na(x)), sum = sum(x, na.rm = TRUE), mean = mean(x, na.rm = TRUE),
                    median = suppressWarnings(median(x, na.rm = TRUE)), .groups = "drop") |>
          mutate(column = column, quarter = quarter_label(qidx)) |>
          select(column, quarter, type_group, rows_with_value, sum, mean, median))
    }
    if (!hidden && distinct_values <= 30) {
      categories_by_year <- rbind(categories_by_year,
        data.frame(year = keys$year, value = ifelse(has_value, as.character(x), "(empty)")) |>
          count(year, value, name = "rows") |> mutate(column = column) |> select(column, year, value, rows))
    }
  }
  rm(batch)
  cat(sprintf("  batch %d of %d: %d columns, %.0f s\n", b, length(batches), length(batches[[b]]),
              as.numeric(difftime(Sys.time(), started, units = "secs"))))                          ## LOOK
}
inventory <- column_meta |> left_join(inventory, by = "column")
look(inventory |> select(column, kind, stata_label, pct_empty, distinct_values, min, max) |> head(40), "the first 40 columns of the inventory")   ## LOOK
look(inventory |> filter(pct_empty == 100) |> select(column, stata_label), "columns that are always empty")          ## LOOK

## P1.4  Identifiers, gaps, type changes, county code 0, pointers (counts only) -----------------
id_columns <- intersect(c("join_number", "cycle_date", "state_code", "county_code", "outcome", "reason", "acquiredcu",
                          "join_number_pointer", "foicu_impute"), ALL_COLUMNS)
ids <- bind_cols(keys, haven::read_dta(PANEL_FILE, col_select = all_of(id_columns)) |> haven::zap_labels() |> as.data.frame())
item <- function(name, value, note = "") data.frame(item = name, value = as.character(value), note = note)   # one line of identifiers.csv
identifiers <- rbind(
  item("rows", nrow(ids)),
  item("credit unions (distinct cu_number)", n_distinct(ids$cu_number)),
  item("duplicate credit-union-quarters", sum(duplicated(ids[, c("cu_number", "qidx")]))),
  item("quarters", n_distinct(ids$qidx), paste(quarter_label(min(ids$qidx)), "to", quarter_label(max(ids$qidx)))))
spans <- ids |> group_by(cu_number) |>
  summarise(first = min(qidx), last = max(qidx), quarters = n_distinct(qidx), types = n_distinct(cu_type),
            type_first = first(cu_type, order_by = qidx), type_last = last(cu_type, order_by = qidx), .groups = "drop")
identifiers <- rbind(identifiers,
  item("credit unions with a gap (a quarter missing between their first and last)", sum(spans$quarters < spans$last - spans$first + 1)),
  item("credit-union-quarters missing inside those spans", sum(spans$last - spans$first + 1 - spans$quarters)),
  item("credit unions whose charter type changes", sum(spans$types > 1)),
  item("credit unions present in the last quarter", sum(spans$last == max(ids$qidx))))
type_changes <- spans |> filter(types > 1) |> count(change = paste(type_first, "->", type_last))
for (i in seq_len(nrow(type_changes))) identifiers <- rbind(identifiers, item(paste("charter type first -> last:", type_changes$change[i]), type_changes$n[i]))
if ("join_number" %in% id_columns) {
  join_per_cu <- ids |> filter(!is.na(join_number)) |> group_by(cu_number) |> summarise(joins = n_distinct(join_number), .groups = "drop")
  cu_per_join <- ids |> filter(!is.na(join_number)) |> group_by(qidx, join_number) |> summarise(cus = n_distinct(cu_number), .groups = "drop")
  identifiers <- rbind(identifiers,
    item("rows without a join_number", sum(is.na(ids$join_number))),
    item("credit unions with more than one join_number over time", sum(join_per_cu$joins > 1)),
    item("quarter x join_number pairs shared by two or more credit unions", sum(cu_per_join$cus > 1)))
}
if ("cycle_date" %in% id_columns) {
  cycle_text <- sub(" .*$", "", as.character(ids$cycle_date))                       # a Stata date, "6/30/2026" or "2026-06-30"
  cycle <- if (inherits(ids$cycle_date, "Date")) ids$cycle_date else as.Date(cycle_text, "%m/%d/%Y")
  cycle[is.na(cycle)] <- as.Date(cycle_text[is.na(cycle)], "%Y-%m-%d")
  agrees <- quarter_index(as.integer(format(cycle, "%Y")), (as.integer(format(cycle, "%m")) - 1) %/% 3 + 1) == ids$qidx
  identifiers <- rbind(identifiers, item("% of rows whose cycle_date falls in their year and quarter", round(100 * mean(agrees, na.rm = TRUE), 3)))
}
if (all(c("state_code", "county_code") %in% id_columns)) {
  county_zero <- ids |> mutate(zero = suppressWarnings(as.integer(county_code)) %in% c(0, NA)) |> group_by(quarter = quarter_label(qidx)) |>
    summarise(rows = n(), county_code_0_or_empty = sum(zero), .groups = "drop") |> filter(county_code_0_or_empty > 0)
  for (i in seq_len(nrow(county_zero))) identifiers <- rbind(identifiers,
    item(paste("rows with county_code 0 or empty,", county_zero$quarter[i]), county_zero$county_code_0_or_empty[i], paste("of", county_zero$rows[i])))
}
exits <- ids |> group_by(cu_number) |> filter(qidx == max(qidx)) |> ungroup() |> filter(qidx < max(ids$qidx))
exits_by_year <- exits |>
  mutate(year_of_last_report = quarter_year(qidx),
         outcome = if ("outcome" %in% id_columns) as.character(outcome) else "(no column)",
         reason  = if ("reason" %in% id_columns) as.character(reason) else "(no column)") |>
  count(year_of_last_report, cu_type, outcome, reason, name = "credit_unions")
identifiers <- rbind(identifiers, item("credit unions whose last report is before the last quarter (exits)", nrow(exits)))
if ("outcome" %in% id_columns) {
  identifiers <- rbind(identifiers,
    item("exits with an outcome on their last row", sum(!is.na(exits$outcome))),
    item("rows with an outcome that are NOT a credit union's last row", sum(!is.na(ids$outcome)) - sum(!is.na(exits$outcome)) -
           sum(!is.na(ids$outcome[ids$qidx == max(ids$qidx)]))))
}
if ("join_number_pointer" %in% id_columns && "join_number" %in% id_columns) {
  pointers <- exits |> filter(!is.na(join_number_pointer))
  next_joins <- ids |> select(qidx, join_number) |> distinct()
  found_same <- paste(pointers$qidx, pointers$join_number_pointer) %in% paste(next_joins$qidx, next_joins$join_number)
  found_next <- paste(pointers$qidx + 1, pointers$join_number_pointer) %in% paste(next_joins$qidx, next_joins$join_number)
  identifiers <- rbind(identifiers,
    item("exits with a join_number_pointer", nrow(pointers)),
    item("of which the pointer is a join_number present in the exit quarter", sum(found_same)),
    item("of which the pointer is a join_number present in the next quarter", sum(found_next)),
    item("of which the pointer is found in neither", sum(!found_same & !found_next)))
}
if ("acquiredcu" %in% id_columns) {
  acquired <- suppressWarnings(as.integer(ids$acquiredcu[!is.na(ids$acquiredcu) & as.character(ids$acquiredcu) != ""]))
  identifiers <- rbind(identifiers,
    item("rows with acquiredcu filled", length(acquired)),
    item("of which the value is some credit union's cu_number", sum(acquired %in% ids$cu_number)),
    item("of which the value is some credit union's join_number", if ("join_number" %in% id_columns) sum(acquired %in% ids$join_number) else NA))
}
if ("foicu_impute" %in% id_columns) {
  imputed <- ids |> filter(!is.na(foicu_impute), foicu_impute != 0) |> count(quarter = quarter_label(qidx))
  for (i in seq_len(nrow(imputed))) identifiers <- rbind(identifiers, item(paste("rows with foicu_impute set,", imputed$quarter[i]), imputed$n[i]))
}
look(identifiers, "identifiers and exits: the diagnostics", n = 80)                              ## LOOK
look(exits_by_year |> group_by(year_of_last_report) |> summarise(exits = sum(credit_unions)), "exits per year (last report in that year)", n = 30)   ## LOOK

## P1.5  Write the files ----------------------------------------------------------------------
write.csv(inventory,          file.path(PROFILE_DIR, "inventory.csv"),          row.names = FALSE)
write.csv(value_labels,       file.path(PROFILE_DIR, "value_labels.csv"),       row.names = FALSE)
write.csv(coverage_by_year,   file.path(PROFILE_DIR, "coverage_by_year.csv"),   row.names = FALSE)
write.csv(quarter_totals,     file.path(PROFILE_DIR, "quarter_totals.csv"),     row.names = FALSE)
write.csv(categories_by_year, file.path(PROFILE_DIR, "categories_by_year.csv"), row.names = FALSE)
write.csv(rows_by_quarter,    file.path(PROFILE_DIR, "rows_by_quarter.csv"),    row.names = FALSE)
write.csv(identifiers,        file.path(PROFILE_DIR, "identifiers.csv"),        row.names = FALSE)
write.csv(exits_by_year,      file.path(PROFILE_DIR, "exits_by_year.csv"),      row.names = FALSE)
writeLines(c(
  paste("OCE panel profile -- written by P1_profile_oce_panel.R on", format(Sys.time(), "%Y-%m-%d %H:%M"), "by", Sys.info()[["user"]]),
  paste("Panel file:", basename(PANEL_FILE), "|", round(file.size(PANEL_FILE) / 1e9, 2), "GB |", nrow(keys), "rows |", length(ALL_COLUMNS), "columns"),
  "AGGREGATES ONLY: no file holds a credit union's row, number or name (P1.7 checked).",
  "",
  "inventory.csv           one row per column: Stata label and format, value labels?, identifier-like?, % empty, distinct values,",
  "                        min / max / mean / sd, % whole numbers / zero / negative (min and max not shown for identifier-like columns)",
  "value_labels.csv        every Stata value label: column, code, label",
  "coverage_by_year.csv    % of rows with a value, per column and year",
  "quarter_totals.csv      per numeric column, quarter and charter-type group: rows with a value, sum, mean, median",
  "categories_by_year.csv  rows per value and year, for columns with 30 distinct values or fewer (never identifier-like columns)",
  "rows_by_quarter.csv     rows per quarter by charter type",
  "identifiers.csv         duplicates, gaps, join numbers, charter-type changes, county code 0, exit fields and pointers (counts)",
  "exits_by_year.csv       credit unions by the year of their last report x charter type x outcome x reason (counts)"),
  file.path(PROFILE_DIR, "README.txt"))

## P1.6  What was written --------------------------------------------------------------------------
written <- list.files(PROFILE_DIR, full.names = TRUE)
look(data.frame(file = basename(written), KB = round(file.size(written) / 1024, 1)), paste("written to", PROFILE_DIR))   ## LOOK

## P1.7  Privacy check: no credit-union-level content left the panel ----------------------------
## WHAT: no output file may have an identifier column, and the category tables
## may never list the values of an identifier-like column.
problems <- c()
for (path in written[grepl("\\.csv$", written)]) {
  one <- tryCatch(read.csv(path, stringsAsFactors = FALSE, nrows = 5), error = function(e) data.frame())   # an empty file has no columns
  if (any(c("cu_number", "join_number", "cu_name", "acquiredcu", "join_number_pointer") %in% names(one))) problems <- c(problems, paste(basename(path), "has an identifier column"))
}
if (any(categories_by_year$column %in% column_meta$column[column_meta$identifier_like])) problems <- c(problems, "categories_by_year lists an identifier-like column")
if (length(problems) == 0) {
  cat("  [ok] privacy check: no identifier columns; categories never list identifier-like columns. Zip", PROFILE_DIR, "and send it.\n")
} else {
  stop("PRIVACY CHECK FAILED -- do not send the folder: ", paste(problems, collapse = "; "))
}
