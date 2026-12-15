## ============================================================================
## 03_callreport.R  (module M2)  --  the credit-union panel (cr) and one row per credit union (cu)
## ============================================================================
## WHAT THIS SCRIPT MAKES
##   cr   one row per credit union per quarter: the panel every regression uses
##   cu   one row per credit union: first and last quarter, how it entered
##        (start-up / conversion / ...), how it left, and its successor
##
## VERSION 2.0: the panel starts in 2000 (universe.R). Before 2003 only the June
## and December reports are kept (small credit unions filed only then), so cr
## is semiannual for 2000-2002 and quarterly from 2003. Every count over time
## (entries, exits, gaps) uses the quarters the panel HAS, never calendar
## quarters. The v1 numbers about entries count from 2010; with a 2000 start
## they are not comparable, so they are checked only when universe.R says 2010,
## and R03-26 compares like with like.
##
## THE BLOCKS THAT MATTER MOST
##   M2.3   THE UNIVERSE GATE. Charter type 3 (privately insured) leaves here and
##          never comes back (universe.R). assert_universe() stops the script if
##          one gets through.
##   M2.4   THE COUNTY-CODE FILL. The panel carries county code 0 for about 100
##          credit unions (30 rural) in 2020Q2-2021Q1 only (Part 2, v1). Each
##          blank is filled from the same credit union's nearest quarter; without
##          it those credit unions vanish from every rural count for a year.
##   M2.13  THE BIGGEST CHECK. At 2026Q1 this build must find exactly the 463
##          rural credit unions with assets of $1 million or more on the corrected
##          7 October list -- the same institutions, not just the same number --
##          and 474 rural credit unions of every size (467 in the states + 7 in
##          the Virgin Islands and Guam; the 11 under $1 million are printed).
##
## INPUTS   the Call Report panel (01 says which file); county_series (02);
##          data/reference/legacy_rural_cus_2026Q1.csv; optional AgLending file
## OUTPUTS  cr, cu, CALLREPORT_LABELS, FIRST_QUARTER, LAST_QUARTER
## RUN      after 02_counties.R, block by block. The first read of the panel
##          takes several minutes; a copy is kept in the work folder, so every
##          later run of M2.1 takes seconds.
## ============================================================================

start_script("03_callreport")
need(c("county", "county_series"), from = "02_counties")

## M2.1  Read the panel: only the columns the study uses -------------------------
## WHAT: the panel is read with a fixed list of columns, plus every loan (lns_*)
## and delinquency (dq_*) column it has (RQ6 and RQ7 use them). A wanted column
## the source does not have is created empty, so cr always has the same columns.
## CHECK: the required columns are all there; read the list of optional columns
## the panel lacks; the Stata labels of the exit codes print.
block("M2.1", "Read the panel")
REQUIRED_COLUMNS <- c("cu_number", "join_number", "year", "quarter", "cu_type",
                      "state_code", "county_code", "assets_tot", "members", "networth", "roa", "lns_tot")
OPTIONAL_COLUMNS <- c("cycle_date", "state", "city", "zip_code_char5", "year_opened_cu030",
                      "limited_inc", "ismdi", "shortform", "cecl", "members_pot", "fte", "dep_tot",
                      "networth_tot", "pcanetworth", "subdebt", "lns_mbl", "lns_mbl_part723",
                      "netmarg", "netintmrg", "costfds", "yldavgloans", "chg_tot_ratio", "netchgoffs",
                      "outcome", "reason", "acquiredcu", "acquiredcu_ct", "acquiredcu_ytd", "join_number_pointer")
raw_copy <- file.path(WORK_DIR, paste0("_cr_raw_", file.size(PANEL_FILE), "_",
                                       format(file.mtime(PANEL_FILE), "%Y%m%d%H%M%S"), ".rds"))
if (PANEL_SOURCE == "oce") {
  header <- haven::read_dta(PANEL_FILE, n_max = 0)
  columns_in_file <- names(header)
  pattern_columns <- grep("^(lns_|dq_)", columns_in_file, value = TRUE)         # every loan and delinquency column
  columns_to_read <- intersect(unique(c(REQUIRED_COLUMNS, OPTIONAL_COLUMNS, pattern_columns)), columns_in_file)
  CALLREPORT_LABELS <- data.frame(variable = character(), code = character(), label = character())
  for (labelled_column in intersect(c("cu_type", "limited_inc", "ismdi", "outcome", "reason"), columns_in_file)) {
    labels_found <- attr(header[[labelled_column]], "labels")
    if (!is.null(labels_found)) {
      CALLREPORT_LABELS <- rbind(CALLREPORT_LABELS,
                                 data.frame(variable = labelled_column, code = as.character(labels_found), label = names(labels_found)))
    }
  }
  if (file.exists(raw_copy)) {
    cr_raw <- readRDS(raw_copy)
    cat("  read the saved copy of the panel:", basename(raw_copy), "\n")
  } else {
    cr_raw <- haven::read_dta(PANEL_FILE, col_select = all_of(columns_to_read)) |>
      haven::zap_labels() |>
      haven::zap_formats() |>
      as.data.frame()
    saveRDS(cr_raw, raw_copy)
    cat("  read the panel and saved a copy for next time:", basename(raw_copy), "\n")
  }
  older_copies <- setdiff(basename(list.files(WORK_DIR, pattern = "^_cr_raw_.*\\.rds$")), basename(raw_copy))
  if (length(older_copies) > 0) {
    cat("  saved copies of EARLIER panel files are still in the work folder (safe to delete by hand):",
        paste(older_copies, collapse = ", "), "\n")                                          ## LOOK
  }
} else {
  cr_raw <- readRDS(PANEL_FILE) |> as.data.frame()
  columns_in_file <- names(cr_raw)
  pattern_columns <- grep("^(lns_|dq_)", columns_in_file, value = TRUE)
  cr_raw <- cr_raw[, intersect(unique(c(REQUIRED_COLUMNS, OPTIONAL_COLUMNS, pattern_columns)), columns_in_file)]
  CALLREPORT_LABELS <- data.frame(variable = character(), code = character(), label = character())
}
look(CALLREPORT_LABELS, "Stata value labels in the panel (charter types, exit codes)")          ## LOOK
missing_required <- setdiff(REQUIRED_COLUMNS, names(cr_raw))
check(length(missing_required) == 0, "L1-CR-01", "every required column is in the panel", paste(missing_required, collapse = ", "))
missing_optional <- setdiff(OPTIONAL_COLUMNS, names(cr_raw))
cat("  optional columns NOT in this panel (created empty):", paste(missing_optional, collapse = ", "), "\n")   ## LOOK
cat("  loan and delinquency columns carried:", paste(pattern_columns, collapse = ", "), "\n")   ## LOOK
for (column in missing_optional) cr_raw[[column]] <- NA
ROWS_RAW <- nrow(cr_raw)
raw_last_rows <- cr_raw$year * 4 + cr_raw$quarter == max(cr_raw$year * 4 + cr_raw$quarter, na.rm = TRUE)
columns_read <- data.frame(column = c(REQUIRED_COLUMNS, OPTIONAL_COLUMNS),
                           kind = c(rep("required", length(REQUIRED_COLUMNS)), rep("optional", length(OPTIONAL_COLUMNS))),
                           in_panel = c(REQUIRED_COLUMNS, OPTIONAL_COLUMNS) %in% columns_in_file, pct_filled_last_quarter = NA_real_)
for (i in seq_len(nrow(columns_read))) {
  values_last_quarter <- cr_raw[[columns_read$column[i]]][raw_last_rows]
  columns_read$pct_filled_last_quarter[i] <- round(100 * mean(!is.na(values_last_quarter) & as.character(values_last_quarter) != ""), 1)
}
review("R03-01", "The columns read from the panel, and how full each is in its last quarter", columns_read,
       "every required column in the panel and close to 100% full; the optional columns you rely on (dep_tot, lns_mbl_part723, outcome, reason, join_number_pointer) present; exit fields are mostly empty (only exits carry them)", n = 50)
cat("  raw panel rows:", fmt(ROWS_RAW), "| years", min(cr_raw$year), "to", max(cr_raw$year), "\n")   ## LOOK

## M2.2  Keys and the quarter index --------------------------------------------------
## WHAT: identifiers become whole numbers; qidx = year * 4 + quarter (helpers.R).
## CHECK: no duplicate credit-union-quarters in the raw panel; read the rows per year.
block("M2.2", "Keys and the quarter index")
cr_raw <- cr_raw |>
  mutate(cu_number   = as.integer(cu_number),
         join_number = as.integer(join_number),
         year        = as.integer(year),
         quarter     = as.integer(quarter),
         qidx        = quarter_index(year, quarter),
         state_code  = suppressWarnings(as.integer(state_code)),
         county_code = suppressWarnings(as.integer(county_code)),
         assets_tot  = as.numeric(assets_tot)) |>
  arrange(cu_number, qidx)
raw_duplicates <- cr_raw |> count(cu_number, qidx) |> filter(n > 1)
check(nrow(raw_duplicates) == 0, "L2-CR-00", "the raw panel has one row per credit union per quarter", nrow(raw_duplicates), 0)
review("R03-02", "The raw panel: rows, quarters and credit unions per year (every charter type)",
       cr_raw |> group_by(year) |> summarise(rows = n(), quarters = n_distinct(quarter), credit_unions = n_distinct(cu_number), .groups = "drop"),
       paste("2000 to the last year; 4 quarters in every year from 2003; in 2000-2002 either 2 (June and December: small credit unions filed only then)",
             "or 4 with far fewer rows in March and September (only the larger credit unions filed then) -- the universe gate keeps only June and December before 2003;",
             "credit_unions counts every credit union seen in the year, type 3 included: about 10,600-10,700 in 2000 (10,316 of types 1 and 2 at December 2000), about 7,500-7,700 in 2010,",
             "falling steadily to about 4,300-4,400 in 2026 (2026Q1 alone: 4,250 of types 1 and 2 + 86 of type 3 = 4,336); rows about 4 x credit_unions in a full year",
             "from 2003 (2 x before); no year with a sudden drop or jump"), n = 40)

## M2.3  THE UNIVERSE GATE (universe.R) ---------------------------------------------------
## WHAT: apply_universe() keeps charter types 1 and 2 from FIRST_YEAR on and
## prints every row it drops with the reason. A small copy of every raw row is
## kept as before_gate: M2.11 uses it to recognise credit unions that were
## privately insured before they entered, M2.13 to explain any difference.
## CHECK: after the gate only types 1 and 2 remain; the type-3 counts at 2026Q1
## match the 7 Oct finding (86 privately insured, 5 of them rural).
block("M2.3", "THE UNIVERSE GATE: charter types 1 and 2 only")
REF_Q <- label_to_index(REFERENCE_QUARTER)
before_gate <- cr_raw |>
  transmute(cu_number, qidx, year, charter_type_raw = suppressWarnings(as.integer(as.character(cu_type))),
            fips_raw = fold_alaska(fix_old_fips(sprintf("%02d%03d", state_code, county_code))), assets_raw = assets_tot)
look(before_gate |> filter(qidx == REF_Q) |> count(charter_type_raw, name = "credit_unions") |>
       mutate(meaning = CHARTER_TYPE_LABELS[as.character(charter_type_raw)]),
     paste("charter types at", REFERENCE_QUARTER, "BEFORE the gate"))                          ## LOOK
type3_at_ref <- before_gate |>
  filter(qidx == REF_Q, charter_type_raw == 3) |>
  left_join(county_series |> select(fips, rural24), by = c("fips_raw" = "fips"))
check_expected("type3_2026Q1",       nrow(type3_at_ref),                    "L3-CR-10")
check_expected("type3_rural_2026Q1", sum(type3_at_ref$rural24 == 1, na.rm = TRUE), "L3-CR-11")

cr <- apply_universe(cr_raw)
assert_universe(cr, "03_callreport.R")
review("R03-03", "Charter types before the gate (reference quarter) and after it (last quarter)",
       bind_rows(before_gate |> filter(qidx == REF_Q) |> count(charter_type = charter_type_raw, name = "credit_unions") |>
                   mutate(stage = paste("before the gate,", REFERENCE_QUARTER)),
                 cr |> filter(qidx == max(qidx)) |> count(charter_type = as.integer(as.character(cu_type)), name = "credit_unions") |>
                   mutate(stage = paste("after the gate,", quarter_label(max(cr$qidx))))) |>
         mutate(meaning = CHARTER_TYPE_LABELS[as.character(charter_type)]) |> select(stage, charter_type, meaning, credit_unions),
       "before the gate at 2026Q1: type 1 about 2,672, type 2 about 1,578, type 3 (privately insured) 86; after the gate: types 1 and 2 only")
rm(cr_raw)

## M2.4  THE COUNTY-CODE FILL ----------------------------------------------------------
## WHAT: a county (or state) code of 0 is a BLANK, not a county. Each blank is
## filled from the same credit union's nearest earlier quarter, or, if it has
## none, its nearest later quarter ("down" then "up"). A credit union whose
## code is blank in every quarter stays blank (and is listed in M2.5).
## CHECK: about 400 blank rows before (100 credit unions x 4 quarters,
## 2020Q2-2021Q1), none after; the fills where the quarters before and after the
## gap disagree are listed (the earlier county is used).
block("M2.4", "THE COUNTY-CODE FILL: county code 0 is a blank")
cr <- cr |>
  mutate(county_blank = is.na(county_code) | county_code == 0 | is.na(state_code) | state_code == 0,
         county_code  = ifelse(county_code %in% 0, NA, county_code),
         state_code   = ifelse(state_code %in% 0, NA, state_code))
blank_rows_before <- sum(cr$county_blank)
review("R03-04", "Rows with a blank county code, by quarter, BEFORE the fill",
       cr |> filter(county_blank) |> count(qidx) |> mutate(quarter = quarter_label(qidx)) |> select(quarter, rows = n),
       "about 100 rows in each of 2020Q2, 2020Q3, 2020Q4 and 2021Q1 (the known OCE gap) and none, or a handful, anywhere else", n = 40)
blank_cus_2020 <- cr |> filter(county_blank, qidx >= quarter_index(2020, 2), qidx <= quarter_index(2021, 1)) |> distinct(cu_number)
filled_down <- cr |> group_by(cu_number) |> tidyr::fill(state_code, county_code, .direction = "down") |> ungroup()
filled_up   <- cr |> group_by(cu_number) |> tidyr::fill(state_code, county_code, .direction = "up")   |> ungroup()
disagree <- cr |>
  mutate(county_before = filled_down$county_code, county_after = filled_up$county_code) |>
  filter(county_blank, !is.na(county_before), !is.na(county_after), county_before != county_after) |>
  distinct(cu_number, .keep_all = TRUE) |>
  select(cu_number, first_blank_quarter = qidx, state_code, county_before, county_after) |>
  mutate(first_blank_quarter = quarter_label(first_blank_quarter))
cr <- cr |>
  group_by(cu_number) |>
  tidyr::fill(state_code, county_code, .direction = "downup") |>
  ungroup() |>
  as.data.frame()
blank_rows_after <- sum(is.na(cr$county_code) | is.na(cr$state_code))
cat("  rows with a blank county code: before the fill", fmt(blank_rows_before), "| after", fmt(blank_rows_after), "\n")   ## LOOK
review("R03-05", "Fills where the county before and after the gap disagree (the earlier county is used)", disagree,
       "few rows; for two or three of them, NCUA's credit union locator or the call report confirms the earlier county was the headquarters during the gap")
check_expected("county0_rows_before_fill", blank_rows_before, "L3-CR-12")
check_expected("county0_cus_2020Q2_2021Q1", nrow(blank_cus_2020), "L3-CR-13")
check_expected("county0_rows_after_fill", blank_rows_after, "L3-CR-14")
rm(filled_down, filled_up)

## M2.5  Headquarters county ------------------------------------------------------------
## WHAT: fips = state code + county code (5 digits); retired codes become
## current ones, Alaska is folded (geography.R), and the Alaska areas split in
## 2007-2008 are given their successor. M2.5b then places the codes that are not
## a county, and M2.5c adds the rural flags.
## CHECK: R03-24 (the Alaska splits).
block("M2.5", "Headquarters county")
cr <- cr |>
  mutate(fips = ifelse(is.na(state_code) | is.na(county_code), NA_character_, sprintf("%02d%03d", state_code, county_code)),
         fips = fold_alaska(fix_old_fips(fips)))
## The Alaska areas split in 2007-2008 (geography.R, G.6b): a credit union that
## reports an old code takes the successor it reports itself later, else the
## larger successor. Every successor is rural, so no rural flag depends on it.
split_cus <- cr |> filter(fips %in% FIPS_SPLITS$old) |> distinct(cu_number, old_fips = fips)
later_codes <- cr |>
  filter(cu_number %in% split_cus$cu_number, !is.na(fips), !fips %in% FIPS_SPLITS$old) |>
  group_by(cu_number) |> slice_min(qidx, n = 1, with_ties = FALSE) |> ungroup() |>
  select(cu_number, later_fips = fips)
split_cus <- split_cus |> left_join(later_codes, by = "cu_number") |> mutate(new_fips = split_successor(old_fips, later_fips))
review("R03-24", "Credit unions reporting a county code of an Alaska area split in 2007-2008, and the county each is given",
       if (nrow(split_cus) > 0) split_cus |> left_join(cr |> filter(fips %in% FIPS_SPLITS$old) |> group_by(cu_number) |>
                                                         summarise(quarters_with_old_code = n(), last_quarter_old_code = quarter_label(max(qidx)), .groups = "drop"), by = "cu_number")
       else data.frame(note = "no credit union reports 02232, 02280 or 02201"),
       "a handful at most (Southeast Alaska), each with its old code only up to 2007 or 2008; new_fips is the code it reports itself afterwards (later_fips), or the larger successor (02105, 02195, 02198) if it left before the split")
cr <- cr |>
  left_join(split_cus |> select(cu_number, old_fips, new_fips), by = c("cu_number", "fips" = "old_fips")) |>
  mutate(fips = coalesce(new_fips, fips)) |>
  select(-new_fips)

## M2.5b  Headquarters codes that are not a county ------------------------------------------------
## WHAT: a few credit unions report a state code and a county code that together
## are not a county. Most had moved: the city, ZIP and two-letter state were
## updated, but the county code (or the state code) still belonged to the old
## place. Credit union 5641, for example, moved from DC to Suitland, MD in 2019;
## it is reported as 11033 (DC's state code with Prince George's 033), while
## Suitland is in Prince George's County, MD (24033).
## Version 1.0 counted these credit unions in the national totals but placed them
## in no county. Here each such row is placed by what it reports itself, in
## this order:
##   1. its ZIP code (Census ZCTA-county file, as in 04): the ZIP's county in
##      its reported two-letter state (any state if the ZIP has none there);
##      if the ZIP covers several, the one with most of the ZIP's land. Used
##      first only when the ZIP's counties all have the same rural flags
##      (2024 and 2013), so the choice cannot move a rural count;
##   2. its own two-letter state with its county code;
##   3. its ZIP, when the ZIP's counties differ in rural flags (marked "check");
##   4. its own two-letter state, if that state has one county (DC);
##   5. the same credit union's county in its nearest quarter with a real
##      county (marked "check" when that is in another state than reported).
## A row none of these places is dropped below and listed (R03-06).
## Connecticut is left alone: its old county codes are real (M2.5c).
## CHECK: R03-28 lists every credit union placed, with the code it reported, its
## city, state and ZIP, and the county it is given: the county must be where the
## city is. Look hardest at the rows marked "check".
block("M2.5b", "Headquarters codes that are not a county")
STATE_FIPS <- county |> distinct(state_letters = state, state_fips = substr(fips, 1, 2)) |>   # "MD" -> "24"
  distinct(state_letters, .keep_all = TRUE)                                                    # one row a state, so no row of cr can double
ONE_COUNTY_STATES <- county |> count(state_letters = state, name = "counties") |> filter(counties == 1) |>
  left_join(county |> select(state_letters = state, fips_only_county = fips), by = "state_letters") |>
  select(state_letters, fips_only_county)                                                      # DC -> 11001 (and any territory with one)
zcta_county_file <- download_file("https://www2.census.gov/geo/docs/maps-data/data/rel2020/zcta520/tab20_zcta520_county20_natl.txt",
                                  file.path(CACHE_DIR, "tab20_zcta520_county20_natl.txt"))
zip_counties <- read_text_file(zcta_county_file, sep = "|") |>
  filter(GEOID_ZCTA5_20 != "", GEOID_COUNTY_20 != "") |>
  transmute(zip5 = GEOID_ZCTA5_20, fips_zip = fold_alaska(fix_old_fips(GEOID_COUNTY_20)), land = as.numeric(AREALAND_PART)) |>
  inner_join(county_series |> select(fips_zip = fips, rural24, rural13), by = "fips_zip") |>
  left_join(county |> select(fips_zip = fips, zip_state = state), by = "fips_zip")
zip_in_state <- zip_counties |>                                        # the ZIP's county in a given state
  group_by(zip5, zip_state) |>
  mutate(mixed = n_distinct(rural24) > 1 | n_distinct(rural13) > 1) |>
  slice_max(land, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(zip5, state_letters = zip_state, fips_zip_in_state = fips_zip, mixed_in_state = mixed)
zip_any_state <- zip_counties |>                                       # the ZIP's county, any state
  group_by(zip5) |>
  mutate(mixed = n_distinct(rural24) > 1 | n_distinct(rural13) > 1) |>
  slice_max(land, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(zip5, fips_zip_any = fips_zip, mixed_any = mixed)
rows_before_placing <- nrow(cr)
cr <- cr |>
  arrange(cu_number, qidx) |>
  mutate(fips_reported = fips,
         not_a_county  = !is.na(fips) & !fips %in% county_series$fips & !substr(fips, 1, 2) %in% CONNECTICUT_FIPS,
         fips_nearest  = if_else(not_a_county, NA_character_, fips),
         state_letters = toupper(trimws(as.character(state))),
         zip5          = if_else(grepl("^[0-9]{5}$", trimws(as.character(zip_code_char5))), trimws(as.character(zip_code_char5)), NA_character_)) |>
  group_by(cu_number) |>
  tidyr::fill(fips_nearest, .direction = "downup") |>                 # the nearest quarter with a real county
  ungroup() |>
  left_join(STATE_FIPS, by = "state_letters") |>
  left_join(ONE_COUNTY_STATES, by = "state_letters") |>
  left_join(zip_in_state, by = c("zip5", "state_letters")) |>
  left_join(zip_any_state, by = "zip5") |>
  mutate(fips_zip  = coalesce(fips_zip_in_state, fips_zip_any),
         zip_mixed = if_else(!is.na(fips_zip_in_state), mixed_in_state, mixed_any),
         fips_own_state = if_else(is.na(state_fips) | is.na(fips), NA_character_, fold_alaska(fix_old_fips(paste0(state_fips, substr(fips, 3, 5))))),
         fips_own_state = if_else(fips_own_state %in% county_series$fips, fips_own_state, NA_character_),
         nearest_elsewhere = !is.na(fips_nearest) & !is.na(state_fips) & substr(fips_nearest, 1, 2) != state_fips,
         how_placed = case_when(!not_a_county                         ~ NA_character_,
                                !is.na(fips_zip) & !zip_mixed          ~ "1 ZIP code",
                                !is.na(fips_own_state)                 ~ "2 own two-letter state with its county code",
                                !is.na(fips_zip)                       ~ "3 ZIP code -- check: its counties differ in rural flags",
                                !is.na(fips_only_county)               ~ "4 own state, which has one county",
                                !is.na(fips_nearest) & !nearest_elsewhere ~ "5 nearest quarter with a real county",
                                !is.na(fips_nearest)                   ~ "5 nearest quarter with a real county -- check: another state than reported",
                                TRUE                                   ~ "NOT PLACED: dropped below"),
         fips = case_when(startsWith(how_placed, "1 ") | startsWith(how_placed, "3 ") ~ fips_zip,
                          startsWith(how_placed, "2 ")                               ~ fips_own_state,
                          startsWith(how_placed, "4 ")                               ~ fips_only_county,
                          startsWith(how_placed, "5 ")                               ~ fips_nearest,
                          TRUE                                                       ~ fips),
         ## a placed row's state code, county code and two-letter state are those of the county it is
         ## given, so every later use of the state (credit unions in the same state, the territory
         ## counts) agrees with its county
         placed      = !is.na(how_placed) & !startsWith(how_placed, "NOT PLACED"),
         state_code  = if_else(placed, as.integer(substr(fips, 1, 2)), state_code),
         county_code = if_else(placed, as.integer(substr(fips, 3, 5)), county_code),
         state       = if_else(placed, county$state[match(fips, county$fips)], as.character(state))) |>
  as.data.frame()
HQ_PLACED <- cr |>
  filter(!is.na(how_placed)) |>
  group_by(cu_number, fips_reported, how_placed, fips) |>
  summarise(quarters = n(), first_quarter = quarter_label(min(qidx)), last_quarter = quarter_label(max(qidx)),
            state = first(state_letters), city = first(city), zip = first(zip5), .groups = "drop") |>
  left_join(county |> select(fips, county_name), by = "fips") |>
  mutate(county_name = if_else(startsWith(how_placed, "NOT PLACED"), NA_character_, county_name)) |>
  select(cu_number, quarters, first_quarter, last_quarter, fips_reported, state, city, zip, how_placed, fips_given = fips, county_name) |>
  arrange(cu_number, first_quarter) |>
  as.data.frame()
review("R03-28", "Headquarters codes that are not a county: where each credit union is placed", HQ_PLACED,
       "about 20 credit unions (about 200 credit-union-quarters on the 2026Q1 panel), most of them placed by their ZIP; county_name is the county the city lies in (5641 SUITLAND, MD -> Prince George's County; 5321 Monroe Township, NJ -> Middlesex County; 67425 Corsicana -> Navarro County, TX); every row marked check looked at; no row NOT PLACED, or each one understood", n = 60)
look(HQ_PLACED |> group_by(how_placed) |> summarise(credit_unions = n_distinct(cu_number), quarters = sum(quarters), .groups = "drop"),
     "how the codes that are not a county were placed")                                                    ## LOOK
write.csv(HQ_PLACED, file.path(WORK_DIR, "03_hq_county_placed.csv"), row.names = FALSE)
check(!any(startsWith(HQ_PLACED$how_placed, "NOT PLACED")), "L3-CR-20",
      "every headquarters code that is not a county is placed (credit unions left NOT PLACED; they would be dropped)",
      n_distinct(HQ_PLACED$cu_number[startsWith(HQ_PLACED$how_placed, "NOT PLACED")]), 0)
check(nrow(cr) == rows_before_placing, "L2-CR-09", "placing the codes that are not a county changes no row count", nrow(cr), rows_before_placing)
cr <- cr |> select(-fips_reported, -not_a_county, -fips_nearest, -state_letters, -zip5, -state_fips, -fips_only_county,
                   -fips_zip_in_state, -mixed_in_state, -fips_zip_any, -mixed_any, -fips_zip, -zip_mixed, -fips_own_state,
                   -nearest_elsewhere, -how_placed, -placed)

## M2.5c  The rural flags, and the rows still without a county -------------------------------
## WHAT: the flags come from county_series: rural (= rural_2024), rural_2013,
## the adjacency class and the scope (state_or_dc / puerto_rico / island_area).
## Connecticut is never rural: its old county codes are not in the 2024 table,
## so they are set to 0 here. Rows whose county is still unknown (blank in every
## quarter, or a code M2.5b could not place) are listed by reason and dropped.
## CHECK: no dropped rows, or a handful each understood; the rural series has no
## dip in 2020-2021 (the blanks used to make about 30 rural credit unions vanish).
block("M2.5c", "The rural flags, and the rows still without a county")
cr <- cr |>
  left_join(county_series |> select(fips, rural_2024 = rural24, rural_2013 = rural13, adj_class, scope), by = "fips") |>
  mutate(is_connecticut = substr(fips, 1, 2) %in% CONNECTICUT_FIPS,
         rural_2024 = if_else(is_connecticut & is.na(rural_2024), 0L, rural_2024),
         rural_2013 = if_else(is_connecticut & is.na(rural_2013), 0L, rural_2013),
         scope      = if_else(is_connecticut & is.na(scope), "state_or_dc", scope),
         rural      = rural_2024) |>
  select(-is_connecticut)
DROPPED <- cr |>
  filter(is.na(rural)) |>
  mutate(why = case_when(is.na(fips) ~ "county code blank in every quarter",
                         TRUE        ~ paste("county code not in the county table:", fips))) |>
  select(cu_number, qidx, fips, state, city, assets_tot, why)
review("R03-06", "Rows dropped because the headquarters county is unknown, by reason",
       DROPPED |> count(why, name = "rows") |> left_join(DROPPED |> group_by(why) |> summarise(credit_unions = n_distinct(cu_number)), by = "why"),
       "none, or a handful (under 0.1% of rows, L3-CR-09; under 0.5% in every quarter, L3-CR-19); every reason understood. The rows are in the work folder: 03_cr_dropped_unclassified.csv")
write.csv(DROPPED, file.path(WORK_DIR, "03_cr_dropped_unclassified.csv"), row.names = FALSE)
dropped_share <- 100 * nrow(DROPPED) / nrow(cr)
check(dropped_share < 0.1, "L3-CR-09", "under 0.1% of rows dropped for an unknown county (%)", round(dropped_share, 3), "< 0.1")
## the same, quarter by quarter: over a window from 2000 the share of all rows
## hides a quarter that lost many (100 credit unions in one quarter are 2% of it
## but under 0.02% of the panel)
dropped_by_quarter <- cr |> count(qidx, name = "rows") |>
  left_join(DROPPED |> count(qidx, name = "dropped"), by = "qidx") |>
  mutate(dropped = coalesce(dropped, 0L), pct = 100 * dropped / rows)
look(dropped_by_quarter |> filter(dropped > 0) |> mutate(quarter = quarter_label(qidx)) |> select(quarter, rows, dropped, pct),
     "quarters with rows dropped for an unknown county (want none, or a handful each)")                 ## LOOK
check(max(dropped_by_quarter$pct) < 0.5, "L3-CR-19", "no quarter loses 0.5% or more of its rows to an unknown county (% in the worst quarter)",
      round(max(dropped_by_quarter$pct), 3), "< 0.5")
cr <- cr |> filter(!is.na(rural)) |> arrange(cu_number, qidx)
county0_rural <- cr |> filter(cu_number %in% blank_cus_2020$cu_number, qidx == quarter_index(2020, 2), rural == 1) |> nrow()
check_expected("county0_rural_cus_2020Q2_2021Q1", county0_rural, "L3-CR-15")
rural_series <- cr |>
  filter(qidx >= quarter_index(2019, 4), qidx <= quarter_index(2022, 2)) |>
  group_by(qidx) |>
  summarise(rural_all = sum(rural == 1), rural_est = sum(rural == 1 & est_sample), .groups = "drop") |>
  mutate(quarter = quarter_label(qidx), change = rural_all - lag(rural_all))
review("R03-07", "Rural credit unions by quarter, 2019Q4-2022Q2 (around the blank county codes)",
       rural_series |> select(quarter, rural_all, rural_est, change),
       "a smooth decline with no dip of about 30 in 2020Q2-2021Q1; rural_all (every size) 565 at 2020Q1 and 549 at 2022Q1, as in v1 (its fill check counted every size); rural_est, the $1m-and-over count, 537 and 531 on the 2026Q1 panel")
check(all(abs(rural_series$change[-1]) <= 15), "L3-CR-16", "no quarter-to-quarter jump of more than 15 rural credit unions in 2020-2022 (the dip is gone)",
      max(abs(rural_series$change[-1])), "<= 15")
check_expected("rural_all_2020Q1", rural_series$rural_all[rural_series$quarter == "2020Q1"], "L5-CR-20")   # v1 counted every size here
check_expected("rural_all_2022Q1", rural_series$rural_all[rural_series$quarter == "2022Q1"], "L5-CR-21")

## M2.6  Which quarters the panel covers ---------------------------------------------------
## WHAT: the first and last quarter; credit unions per quarter. From 2003 on
## every credit union files every quarter, so no quarter may fall well below
## its neighbours (a short quarter means a truncated or broken panel file).
## Before 2003 the panel holds June and December only (universe.R), so the
## quarters it SHOULD hold are listed by rule: PANEL_QUARTERS_EXPECTED. Every
## quarter cr keeps must be complete, before 2003 too (every credit union filed
## in June and December): a March or September that slipped through -- only
## the larger credit unions -- falls far below its neighbours (L2-CR-05, a
## second lock on the semiannual rule that does not read universe.R's constants).
## The LAST quarter is read from the data, not the file name.
## CHECK: every expected quarter present, no other; no quarter more than 5% off its neighbours.
block("M2.6", "Quarter coverage and the panel's last quarter")
FIRST_QUARTER <- min(cr$qidx)
LAST_QUARTER  <- max(cr$qidx)
PANEL_QUARTERS_EXPECTED <- FIRST_QUARTER:LAST_QUARTER
PANEL_QUARTERS_EXPECTED <- PANEL_QUARTERS_EXPECTED[quarter_year(PANEL_QUARTERS_EXPECTED) >= QUARTERLY_COMPLETE_FROM |
                                                     quarter_number(PANEL_QUARTERS_EXPECTED) %in% SEMIANNUAL_QUARTERS]
PANEL_QUARTERS <- sort(unique(cr$qidx))                     # the quarters the panel has (M2.10 counts spans in these)
coverage <- cr |>
  count(qidx, name = "credit_unions") |>
  mutate(quarter = quarter_label(qidx),
         neighbours = (lag(credit_unions) + lead(credit_unions)) / 2,
         ratio = round(credit_unions / neighbours, 3),
         must_be_complete = TRUE)                           # every quarter kept, before 2003 too (June and December: everyone filed)
cat("  panel runs from", quarter_label(FIRST_QUARTER), "to", quarter_label(LAST_QUARTER),
    "| quarter guessed from the file name in 01:", PANEL_QUARTER_GUESS, "\n")                    ## LOOK
review("R03-08", "Credit unions per quarter (types 1 and 2): fourth quarters, the first and the last",
       coverage |> filter(quarter_number(qidx) == 4 | qidx %in% c(FIRST_QUARTER, LAST_QUARTER)) |> select(quarter, credit_unions, ratio_to_neighbours = ratio),
       "the number of federally insured credit unions NCUA publishes for each December (10,316 at 2000Q4, 8,695 at 2005Q4, 7,339 at 2010Q4 ... 4,287 at 2025Q4; R03-20 checks every year); a decline of 3-4% a year; the first quarter 2000Q2; ratio to neighbours close to 1", n = 40)
odd_quarters <- coverage |> filter(must_be_complete, !is.na(ratio), ratio < 0.95 | ratio > 1.05)
look(odd_quarters, "quarters more than 5% off their neighbours (want none)")                   ## LOOK
check(identical(as.integer(coverage$qidx), as.integer(PANEL_QUARTERS_EXPECTED)), "L2-CR-03",
      "the panel holds every quarter it should between the first and the last (June and December only before 2003), and no other",
      nrow(coverage), length(PANEL_QUARTERS_EXPECTED))
check(nrow(odd_quarters) == 0, "L2-CR-05", "no quarter is more than 5% off its neighbours (before 2003 the neighbours are the June and December reports)", nrow(odd_quarters), 0)
check(quarter_label(LAST_QUARTER) == PANEL_QUARTER_GUESS, "L2-CR-06",
      "the data end in the quarter the file name suggests (if not: the data are right; rename nothing, just note it)",
      quarter_label(LAST_QUARTER), PANEL_QUARTER_GUESS, soft = TRUE)
check(REF_Q %in% cr$qidx, "L2-CR-07", "the panel covers the reference quarter of the biggest check", REFERENCE_QUARTER)

## M2.7  Units, annual growth, winsorising ---------------------------------------------------
## WHAT: net worth ratio and ROA are stored in percent (the median tells whether
## the panel holds fractions). Annual growth compares each quarter with the
## same credit union FOUR QUARTERS EARLIER, found by quarter index, so a
## missing quarter gives an empty value instead of a wrong one. The five
## outcome measures are winsorised at the 1st/99th percentile; an untouched
## *_raw copy of each is kept.
## CHECK: the units line; growth is empty exactly where the year-earlier row is missing.
block("M2.7", "Units, annual growth, winsorising")
RATIO_SCALE <- if (median(cr$networth, na.rm = TRUE) < 1) 100 else 1
cr <- cr |> mutate(networth_pct = networth * RATIO_SCALE, roa_pct = roa * RATIO_SCALE)
cat("  net worth and ROA scale:", RATIO_SCALE, "(1 = already percent, 100 = were fractions) | medians",
    round(median(cr$networth_pct, na.rm = TRUE), 2), "and", round(median(cr$roa_pct, na.rm = TRUE), 3), "\n")   ## LOOK
one_year_earlier <- cr |>
  select(cu_number, qidx, assets_lag4 = assets_tot, members_lag4 = members, lns_lag4 = lns_tot) |>
  mutate(qidx = qidx + 4L)
cr <- cr |>
  left_join(one_year_earlier, by = c("cu_number", "qidx")) |>
  mutate(g_assets  = 100 * (assets_tot / assets_lag4 - 1),
         g_members = 100 * (members / members_lag4 - 1),
         g_loans   = 100 * (lns_tot / lns_lag4 - 1))
OUTCOME_COLUMNS <- c("g_assets", "networth_pct", "roa_pct", "g_members", "g_loans")
winsor_bounds <- data.frame(column = OUTCOME_COLUMNS, p1 = NA_real_, p99 = NA_real_)
for (column in OUTCOME_COLUMNS) {
  values <- cr[[column]]
  values[!is.finite(values)] <- NA                                           # a zero denominator gives no growth, not infinity
  cr[[paste0(column, "_raw")]] <- values
  low  <- quantile(values, 0.01, na.rm = TRUE)
  high <- quantile(values, 0.99, na.rm = TRUE)
  cr[[column]] <- pmin(pmax(values, low), high)
  winsor_bounds$p1[winsor_bounds$column == column]  <- round(low, 3)
  winsor_bounds$p99[winsor_bounds$column == column] <- round(high, 3)
}
review("R03-09", "Winsorising bounds of the five outcome measures (1st and 99th percentile)", winsor_bounds,
       "plausible bounds in percent: asset, member and loan growth roughly -20 to +50; net worth ratio roughly 5 to 40 (small credit unions hold the most capital); ROA roughly -3 to +3; nothing absurd (a bound of +1,000% means a unit or a zero-denominator problem)")
SNAPSHOT_QUARTERS <- intersect(c(quarter_index(2000, 4), quarter_index(2005, 4), quarter_index(2010, 4), quarter_index(2015, 4), quarter_index(2020, 4), LAST_QUARTER),
                               unique(cr$qidx))
review("R03-10", "The money and ratio columns at the snapshot quarters (numbers_summary, before winsorising)",
       numbers_summary(cr |> filter(qidx %in% SNAPSHOT_QUARTERS) |> mutate(quarter = quarter_label(qidx)),
                       c("assets_tot", "members", "lns_tot", "dep_tot", "networth_pct", "roa_pct", "g_assets_raw", "g_members_raw", "g_loans_raw"),
                       by = "quarter"),
       paste("no negative assets, members, loans or deposits; few zeros; the max of assets_tot and of members is Navy Federal's, the largest credit union by far",
             "(on the order of $200 billion and 14 million members in 2025-26) -- a max several times that means a unit or a duplicate problem;",
             "net worth ratio median about 10-12%; ROA median between about 0 and 1%; growth rates (annual, on the same quarter a year earlier) empty through the first year of the panel (2000), in 2003Q1 and 2003Q3 (no March or September report a year before), and for credit unions in their first year; medians a few percent, min and max believable;",
             "in 2000 every amount smaller (about $440 billion of assets and 80 million members across the system)"), n = 60)
review("R03-11", "Totals and medians at every fourth quarter (types 1 and 2)",
       cr |> filter(quarter_number(qidx) == 4 | qidx == LAST_QUARTER) |> group_by(quarter = quarter_label(qidx)) |>
         summarise(credit_unions = n(), assets_bn = round(sum(assets_tot, na.rm = TRUE) / 1e9, 1), loans_bn = round(sum(lns_tot, na.rm = TRUE) / 1e9, 1),
                   shares_deposits_bn = round(sum(dep_tot, na.rm = TRUE) / 1e9, 1), members_m = round(sum(members, na.rm = TRUE) / 1e6, 2),
                   median_assets_m = round(median(assets_tot, na.rm = TRUE) / 1e6, 1), median_networth_pct = round(median(networth_pct, na.rm = TRUE), 2),
                   median_roa_pct = round(median(roa_pct, na.rm = TRUE), 3), .groups = "drop"),
       "each line matches NCUA's figures for that December (for example about $440 billion of assets and 80 million members in 2000, about $2.3 trillion and about 140 million in 2024); totals grow smoothly; no year where a median jumps tenfold (a unit change)", n = 40)
year_earlier_present <- paste(cr$cu_number, cr$qidx - 4L) %in% paste(cr$cu_number, cr$qidx)
check(all(is.na(cr$g_assets_raw[!year_earlier_present])), "L3-CR-17",
      "annual growth is empty wherever the same credit union has no row four quarters earlier (gap-safe)",
      sum(!is.na(cr$g_assets_raw[!year_earlier_present])), 0)

## M2.8  Other derived columns ---------------------------------------------------------------
## WHAT: the controls the regressions use, the size band, the age of the
## credit union in the panel (first_q, age_q), and local competition counts.
block("M2.8", "Other derived columns")
ASSET_BANDS  <- c(0, 10e6, 50e6, 100e6, 500e6, 1e9, Inf)
ASSET_LABELS <- c("<$10M", "$10-50M", "$50-100M", "$100-500M", "$500M-1B", ">$1B")
cr <- cr |>
  mutate(ln_assets      = log(pmax(assets_tot, 1)),
         lid            = as.integer(limited_inc %in% c(1, "1", "Y", "y", TRUE)),
         mdi            = as.integer(ismdi       %in% c(1, "1", "Y", "y", TRUE)),
         fed            = as.integer(cu_type     %in% c(1, "1")),
         cecl_flag      = as.integer(cecl        %in% c(1, "1", "Y", "y", TRUE)),
         is_state_or_dc = scope == "state_or_dc",
         band           = cut(assets_tot, ASSET_BANDS, labels = ASSET_LABELS, right = FALSE),
         members_pot_valid = valid_potential(members_pot),                             # membership.R, P.1: under 100 = not reported
         penetration    = ifelse(members_pot_valid > 0, members / members_pot_valid, NA_real_),   # P.2
         members_per_fte = ifelse(suppressWarnings(as.numeric(fte)) > 0, members / as.numeric(fte), NA_real_)) |>
  group_by(cu_number) |>
  mutate(first_q = min(qidx), age_q = qidx - first_q) |>
  ungroup() |>
  group_by(fips, qidx) |>
  mutate(n_cus_county = n() - 1L) |>
  ungroup() |>
  group_by(state_code, qidx) |>
  mutate(n_cus_state = n() - 1L) |>
  ungroup() |>
  arrange(cu_number, qidx) |>
  as.data.frame()
review("R03-27", "Penetration (members / potential members) and members per full-time employee, every fourth quarter (numbers_summary over credit unions)",
       numbers_summary(cr |> filter(qidx %in% SNAPSHOT_QUARTERS) |> mutate(quarter = quarter_label(qidx)),
                       c("members_pot_valid", "penetration", "members_per_fte"), by = "quarter"),
       paste("members_pot_valid empty where members_pot is missing or under 100 (membership.R); penetration mostly between 0.01 and 0.6, median around 0.1-0.2,",
             "with a long right tail -- above 1 is implausible (11_membership.R lists them); very small values for community charters with a field of millions;",
             "members per full-time employee median about 300-400, empty where fte is 0 or missing; nothing negative"), n = 40)
review("R03-12", paste("Size bands at", quarter_label(LAST_QUARTER), "by rural flag"),
       cr |> filter(qidx == LAST_QUARTER) |> count(band, rural) |> tidyr::pivot_wider(names_from = rural, values_from = n, values_fill = 0, names_prefix = "rural_"),
       "every band filled; most rural credit unions are under $100 million; the bands add up to the credit unions of the last quarter")

## M2.9  OPTIONAL: farm loans from the AgLending file --------------------------------------
## WHAT: farm loans are NOT in the OCE panel. The AgLending Stata job pulls them
## from the 5300 database into all_in.dta (join_number x Stata quarter):
##   042A5 member, farmland   042A6 member, production   042A7/A8 the same, bought
##   participations   042A9 total (= A5+A6+A7+A8)   463A5-A8 granted year to date
##   DL0090/DL0118 delinquent 60+ days   CH0025/CH0033 charged off year to date
## Balances begin 2017Q3; delinquency and charge-offs 2022Q1. Farm loans are
## COMMERCIAL loans: they sit inside business lending, never added to it.
## If AG_FILE (01, M0.6) is not there, the block says so and adds empty columns.
## CHECK: parts add up to the total; nearly every credit-union-quarter from
## 2017Q3 finds its AgLending row; total farm loans at 2026Q1 about $4.29bn (RQ6).
block("M2.9", "OPTIONAL: farm loans (AgLending)")
AG_START <- quarter_index(2017, 3)
DQ_START <- quarter_index(2022, 1)
AG_COLUMNS <- c("ag_total", "ag_farmland", "ag_production", "ag_bought", "ag_ytd", "ag_dq60", "ag_chgoff_ytd")
for (column in AG_COLUMNS) cr[[column]] <- NA_real_
if (file.exists(AG_FILE)) {
  register_input(AG_FILE, "AgLending Stata job (5300 FS220L/M/P)", how = "internal file")
  ag_raw <- haven::read_dta(AG_FILE) |> haven::zap_labels() |> as.data.frame()
  AG_ACCOUNTS <- c("acct_042a5", "acct_042a6", "acct_042a7", "acct_042a8", "acct_042a9", "acct_463a5", "acct_463a6",
                   "acct_463a7", "acct_463a8", "acct_dl0090", "acct_dl0118", "acct_ch0025", "acct_ch0033")
  check(all(c("join_number", "q_period", AG_ACCOUNTS) %in% names(ag_raw)), "L1-CR-02", "the AgLending file has join_number, q_period and the 13 accounts",
        paste(setdiff(c("join_number", "q_period", AG_ACCOUNTS), names(ag_raw)), collapse = ", "))
  ag <- ag_raw |>
    mutate(join_number = as.integer(join_number), qidx = stata_quarter_to_index(q_period),
           across(all_of(AG_ACCOUNTS), ~ coalesce(as.numeric(.x), 0))) |>
    transmute(join_number, qidx,
              ag_total      = acct_042a9,
              ag_parts      = acct_042a5 + acct_042a6 + acct_042a7 + acct_042a8,
              ag_farmland   = acct_042a5 + acct_042a7,
              ag_production = acct_042a6 + acct_042a8,
              ag_bought     = acct_042a7 + acct_042a8,
              ag_ytd        = acct_463a5 + acct_463a6 + acct_463a7 + acct_463a8,
              ag_dq60       = ifelse(qidx >= DQ_START, acct_dl0090 + acct_dl0118, NA),
              ag_chgoff_ytd = ifelse(qidx >= DQ_START, acct_ch0025 + acct_ch0033, NA))
  ag_duplicates <- ag |> count(join_number, qidx) |> filter(n > 1)
  parts_off <- ag |> filter(abs(ag_total - ag_parts) > 1)
  cat("  AgLending rows:", fmt(nrow(ag)), "| quarters", quarter_label(min(ag$qidx)), "to", quarter_label(max(ag$qidx)), "\n")   ## LOOK
  look(parts_off |> mutate(quarter = quarter_label(qidx)) |> select(join_number, quarter, ag_total, ag_parts),
       "rows where 042A9 differs from 042A5+A6+A7+A8 by more than $1")                       ## LOOK
  check(nrow(ag_duplicates) == 0, "L2-CR-08", "AgLending: one row per join number per quarter", nrow(ag_duplicates), 0)
  check(nrow(parts_off) <= 0.001 * nrow(ag), "L3-CR-18", "AgLending: the four parts add up to 042A9 (all but 0.1% of rows)",
        nrow(parts_off), "<= 0.1%", soft = TRUE)
  ag <- ag |> distinct(join_number, qidx, .keep_all = TRUE) |> select(-ag_parts)
  cr <- cr |> select(-all_of(AG_COLUMNS)) |> left_join(ag, by = c("join_number", "qidx"))
  in_window <- cr$qidx >= AG_START & cr$qidx <= max(ag$qidx)
  match_rate <- 100 * mean(!is.na(cr$ag_total[in_window]))
  ag_rows_matched <- 100 * mean(paste(ag$join_number, ag$qidx)[ag$qidx <= LAST_QUARTER] %in% paste(cr$join_number, cr$qidx))
  check(match_rate > 99, "L4-CR-10", "AgLending: share of credit-union-quarters from 2017Q3 that find their row (%)", round(match_rate, 2), "> 99")
  check(ag_rows_matched > 99, "L4-CR-11", "AgLending: share of its rows (up to the panel's last quarter) that find a credit union in cr (%)",
        round(ag_rows_matched, 2), "> 99", soft = TRUE)
  cr <- cr |> mutate(across(all_of(AG_COLUMNS[1:5]), ~ ifelse(qidx >= AG_START & qidx <= max(ag$qidx) & is.na(.x), 0, .x)))
  farm_at_ref <- sum(cr$ag_total[cr$qidx == REF_Q], na.rm = TRUE) / 1e9
  check_expected("farm_loans_2026Q1_billions", round(farm_at_ref, 2), "L5-CR-22")
  look(cr |> filter(qidx == REF_Q) |> group_by(rural) |>
         summarise(credit_unions = n(), with_farm_loans = sum(ag_total > 0, na.rm = TRUE),
                   farm_loans_bn = round(sum(ag_total, na.rm = TRUE) / 1e9, 3)),
       paste("farm loans at", REFERENCE_QUARTER, "by rural flag"))                               ## LOOK
  review("R03-13", "Farm loans every fourth quarter from 2017 (AgLending)",
         cr |> filter(qidx >= AG_START, quarter_number(qidx) == 4 | qidx == LAST_QUARTER) |> group_by(quarter = quarter_label(qidx)) |>
           summarise(with_farm_loans = sum(ag_total > 0, na.rm = TRUE), farm_loans_bn = round(sum(ag_total, na.rm = TRUE) / 1e9, 3),
                     rural_share_pct = round(100 * sum(ag_total[rural == 1], na.rm = TRUE) / sum(ag_total, na.rm = TRUE), 1),
                     granted_ytd_bn = round(sum(ag_ytd, na.rm = TRUE) / 1e9, 3), dq60_m = round(sum(ag_dq60, na.rm = TRUE) / 1e6, 1),
                     chargeoffs_ytd_m = round(sum(ag_chgoff_ytd, na.rm = TRUE) / 1e6, 2), .groups = "drop"),
         "farm loans growing smoothly to about $4.29 billion at 2026Q1 (RQ6); about the same number of lenders each year; delinquency and charge-offs zero before 2022 (not collected) and small after", n = 20)
  rm(ag_raw)
} else {
  cat("  AgLending file not found (", AG_FILE, "): the ag_* columns stay empty. Point AG_FILE in 01 (M0.6) at all_in.dta to add them.\n")   ## LOOK
}

## M2.10  One row per credit union, and its successor ------------------------------------------
## WHAT: the first row of each credit union gives its entry values, the last
## row its exit values. A credit union that left points to its successor by
## JOIN number (join_number_pointer; acquiredcu if the pointer is never filled).
## The successor is the credit union carrying that join number in the first
## quarter after the exit, so cu gets its charter number, state and rural flag.
## CHECK: the lifecycle table; most exits have a successor that is found.
block("M2.10", "The cu table and successors")
POINTER_COLUMN <- if (any(!is.na(cr$join_number_pointer))) "join_number_pointer" else "acquiredcu"
cat("  successor pointer taken from:", POINTER_COLUMN, "\n")                                  ## LOOK
first_rows <- cr |> group_by(cu_number) |> slice_head(n = 1) |> ungroup() |>
  transmute(cu_number, first_q = qidx, rural_first = rural, fips_first = fips, state_first = state_code,
            assets_first = assets_tot, members_first = members, join_number_first = join_number,
            year_opened = suppressWarnings(as.integer(year_opened_cu030)))
last_rows <- cr |> group_by(cu_number) |> slice_tail(n = 1) |> ungroup() |>
  transmute(cu_number, last_q = qidx, rural_last = rural, rural13_last = rural_2013, fips_last = fips, state_last = state_code,
            scope_last = scope, assets_last = assets_tot, members_last = members, join_number,
            cu_type_last = as.integer(as.character(cu_type)), outcome_last = as.character(outcome),
            reason_last = as.character(reason), successor_join_number = suppressWarnings(as.integer(.data[[POINTER_COLUMN]])))
quarter_counts <- cr |> count(cu_number, name = "quarters_observed")
cu <- first_rows |>
  left_join(last_rows, by = "cu_number") |>
  left_join(quarter_counts, by = "cu_number") |>
  mutate(entered   = first_q > FIRST_QUARTER,
         exited    = last_q  < LAST_QUARTER,
         spanned   = match(last_q, PANEL_QUARTERS) - match(first_q, PANEL_QUARTERS) + 1L,   # the PANEL's quarters from first to last (semiannual before 2003)
         has_gap   = quarters_observed < spanned,
         crossed   = rural_first != rural_last,
         lifecycle = case_when(!entered & !exited ~ "throughout",
                                entered & !exited ~ "entered, still present",
                               !entered &  exited ~ "present at start, exited",
                               TRUE               ~ "entered and exited inside the window"))
became_type3 <- before_gate |>                                    # left the universe by becoming privately insured (type 3 after its last report)
  inner_join(cu |> select(cu_number, last_q), by = "cu_number") |>
  filter(qidx > last_q, charter_type_raw %in% 3) |>
  distinct(cu_number) |>
  mutate(became_type3 = TRUE)
cu <- cu |> select(-any_of("became_type3")) |> left_join(became_type3, by = "cu_number") |>
  mutate(became_type3 = coalesce(became_type3, FALSE) & exited)
successor_rows <- cu |>
  filter(exited, !is.na(successor_join_number), successor_join_number != 0) |>
  select(cu_number, last_q, successor_join_number) |>
  inner_join(cr |> select(successor_cu_number = cu_number, join_number, successor_q = qidx,
                          successor_state = state_code, successor_rural = rural),
             by = c("successor_join_number" = "join_number"), relationship = "many-to-many") |>
  filter(successor_q > last_q, successor_cu_number != cu_number | successor_q > last_q) |>
  group_by(cu_number) |>
  slice_min(successor_q, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(cu_number, successor_cu_number, successor_state, successor_rural)
cu <- cu |> left_join(successor_rows, by = "cu_number") |> arrange(cu_number) |> as.data.frame()
exits_summary <- cu |> filter(exited) |>
  summarise(exits = n(), with_pointer = sum(!is.na(successor_join_number) & successor_join_number != 0),
            successor_found = sum(!is.na(successor_cu_number)))
review("R03-14", "cu: credit unions by lifecycle, and the exits' successors",
       bind_rows(cu |> count(item = lifecycle),
                 data.frame(item = c("exits", "exits with a successor pointer", "of which the successor is found in cr"),
                            n = c(exits_summary$exits, exits_summary$with_pointer, exits_summary$successor_found))),
       "the four lifecycles add up to every credit union; almost every exit is a merger with a pointer, and the successor is found for 90% or more of them")
review("R03-15", "Exits by outcome and reason code (with the Stata labels)",
       cu |> filter(exited) |> count(outcome_last, reason_last) |>
         left_join(CALLREPORT_LABELS |> filter(variable == "outcome") |> select(outcome_last = code, outcome_label = label), by = "outcome_last") |>
         left_join(CALLREPORT_LABELS |> filter(variable == "reason") |> select(reason_last = code, reason_label = label), by = "reason_last"),
       "mergers dominate; liquidations and purchase-and-assumptions are few; every code has a label; few exits with no outcome code")
check(nrow(cu) == n_distinct(cr$cu_number), "L2-CU-01", "cu has exactly one row per credit union in cr")
check(exits_summary$successor_found >= 0.9 * exits_summary$with_pointer, "L4-CU-03",
      "the successor is found in cr for at least 90% of the exits that point to one",
      exits_summary$successor_found, paste(">=", round(0.9 * exits_summary$with_pointer)), soft = TRUE)

## M2.11  How each credit union entered, and who left ---------------------------------------
## WHAT: every credit union that first appears AFTER the panel's first quarter
## is classified, in this order (the first test that applies wins):
##   start-up             opened (year_opened_cu030) no earlier than the year before its first report
##   insurance conversion the same charter number was in the raw panel as charter type 3 before
##   charter conversion   a credit union in the SAME STATE made its last report in the 3 quarters
##                        before, with assets within 25% (the closest match wins; one-to-one)
##   renumbered           its join number was already used by another charter number
##   returned             it reported before FIRST_YEAR, then was absent at the window's start
##   unexplained          none of the above -- to check by hand
## (v1, RQ7, every size: 27 rural entrants = 4 start-ups + 22 conversions + 1 unexplained.)
## Exits: credit unions whose last report is before the panel's last quarter.
## CHECK: the national and rural tables; the rural list (every rural entrant).
block("M2.11", "Entry types and exits")
entrants <- cu |> filter(entered) |> mutate(year_first = quarter_year(first_q))
type3_history <- before_gate |>
  inner_join(entrants |> select(cu_number, first_q), by = "cu_number") |>
  filter(qidx < first_q) |>
  group_by(cu_number) |>
  summarise(was_type3 = any(charter_type_raw %in% 3), reported_before_window = any(charter_type_raw %in% UNIVERSE$charter_types & year < UNIVERSE$first_year),
            .groups = "drop")
entrants <- entrants |>
  left_join(type3_history, by = "cu_number") |>
  mutate(was_type3 = coalesce(was_type3, FALSE), reported_before_window = coalesce(reported_before_window, FALSE),
         startup   = !is.na(year_opened) & year_opened >= year_first - 1,
         insurance = !startup & was_type3)
candidates <- entrants |>
  filter(!startup, !insurance) |>
  select(cu_number, first_q, state_first, assets_first, fips_first) |>
  inner_join(cu |> filter(exited) |> select(pred_cu = cu_number, last_q, state_last, assets_last, fips_last),
             by = c("state_first" = "state_last"), relationship = "many-to-many") |>
  filter(last_q >= first_q - 3, last_q <= first_q - 1, pred_cu != cu_number) |>
  mutate(ratio = assets_first / assets_last) |>
  filter(ratio >= 0.75, ratio <= 1.25) |>
  mutate(distance = abs(log(ratio))) |>
  arrange(distance, cu_number, pred_cu)
matched_entrants <- integer(0)
matched_predecessors <- integer(0)
for (i in seq_len(nrow(candidates))) {                       # closest pairs first; each credit union used once
  if (!(candidates$cu_number[i] %in% matched_entrants) && !(candidates$pred_cu[i] %in% matched_predecessors)) {
    matched_entrants     <- c(matched_entrants, candidates$cu_number[i])
    matched_predecessors <- c(matched_predecessors, candidates$pred_cu[i])
  }
}
conversion_pairs <- data.frame(cu_number = matched_entrants, predecessor_cu_number = matched_predecessors) |>
  left_join(candidates |> select(cu_number, pred_cu, fips_first, fips_last), by = c("cu_number", "predecessor_cu_number" = "pred_cu")) |>
  mutate(same_county = fips_first == fips_last)
review("R03-16", "Charter conversion pairs by the entrant's first year",
       conversion_pairs |> left_join(entrants |> select(cu_number, year_first), by = "cu_number") |>
         group_by(year_first) |> summarise(pairs = n(), same_county = sum(same_county %in% TRUE), .groups = "drop"),
       "about 15 pairs a year, nearly all in the same county (v1 RQ7: 231 pairs, 217 in the same county); every pair is in conversion_pairs: View() a few and check them against NCUA's charter conversions", n = 20)
join_seen_before <- entrants |>
  select(cu_number, join_number_first, first_q) |>
  inner_join(cr |> select(other_cu = cu_number, join_number, qidx), by = c("join_number_first" = "join_number"), relationship = "many-to-many") |>
  filter(qidx < first_q, other_cu != cu_number) |>
  distinct(cu_number)
renumbered_pairs <- entrants |>                                   # the charter number a renumbered credit union continues (Version 2.0: 09 needs it)
  select(cu_number, join_number_first, first_q) |>
  inner_join(cu |> filter(exited) |> select(renumbered_from = cu_number, join_number, last_q), by = c("join_number_first" = "join_number"),
             relationship = "many-to-many") |>
  filter(last_q < first_q, renumbered_from != cu_number) |>
  group_by(cu_number) |> slice_max(last_q, n = 1, with_ties = FALSE) |> ungroup() |>
  select(cu_number, renumbered_from)
entrants <- entrants |>
  mutate(conversion = !startup & !insurance & cu_number %in% conversion_pairs$cu_number,
         renumbered = !startup & !insurance & !conversion & cu_number %in% join_seen_before$cu_number,
         returned   = !startup & !insurance & !conversion & !renumbered & reported_before_window,
         entry_type = case_when(startup    ~ "start-up",
                                insurance  ~ "insurance conversion",
                                conversion ~ "charter conversion",
                                renumbered ~ "renumbered",
                                returned   ~ "returned",
                                TRUE       ~ "unexplained"))
cu <- cu |>
  left_join(entrants |> select(cu_number, entry_type), by = "cu_number") |>
  left_join(conversion_pairs |> select(cu_number, predecessor_cu_number), by = "cu_number") |>
  left_join(entrants |> filter(entry_type == "renumbered") |> select(cu_number) |> inner_join(renumbered_pairs, by = "cu_number"), by = "cu_number") |>
  mutate(entry_type = if_else(entered, entry_type, "present at the start"))
review("R03-17", "Entrants by type (rural_1 = rural headquarters at first report)",
       entrants |> count(entry_type, rural_first) |> tidyr::pivot_wider(names_from = rural_first, values_from = n, values_fill = 0,
                                                                        names_prefix = "rural_"),
       "v1, RQ7: 27 rural entrants = 4 start-ups + 22 conversions + 1 unexplained; nationally, conversions far outnumber start-ups; few unexplained")
review("R03-18", "EVERY rural entrant",
       entrants |> filter(rural_first == 1) |>
         transmute(cu_number, first_quarter = quarter_label(first_q), state_first, fips_first, year_opened,
                   assets_first_m = round(assets_first / 1e6, 1), entry_type),
       "each entry type is right for that credit union (a start-up opened the year of its first report or the year before; a conversion has a predecessor in conversion_pairs); look up the unexplained ones by hand", n = 60)
rural_entrants <- entrants |> filter(rural_first == 1, first_q <= REF_Q)
review("R03-25", "Entrants by year of first report and type (every size; rural_1 = rural headquarters at first report)",
       entrants |> mutate(rural = paste0("rural_", rural_first)) |> count(year_first, entry_type, rural) |>
         tidyr::pivot_wider(names_from = c(entry_type, rural), values_from = n, values_fill = 0) |> arrange(year_first),
       paste("from the panel's first year to the last; charter conversions the largest group every year; a handful of start-ups a year in the 2000s",
             "(RQ14: about 200-300 de novo charters from 2000 to 2016 in all), fewer after 2010 (v1, RQ7: 4 rural start-ups since 2010);",
             "'returned' only if a credit union reported before", UNIVERSE$first_year, "(none when the panel starts in 2000)"), n = 40)
V1_WINDOW_START <- quarter_index(2010, 1)                          # v1's first quarter: its entry numbers count from here
if (UNIVERSE$first_year == 2010) {
  check_expected("rural_entrants",    nrow(rural_entrants), "L5-CU-01")
  check_expected("rural_startups",    sum(rural_entrants$entry_type == "start-up"), "L5-CU-02")
  check_expected("rural_conversions", sum(rural_entrants$entry_type == "charter conversion"), "L5-CU-03")
  check_expected("rural_unexplained", sum(rural_entrants$entry_type == "unexplained"), "L5-CU-04")
  check_expected("national_conversion_pairs",       nrow(conversion_pairs), "L5-CU-05")
  check_expected("national_conversion_same_county", sum(conversion_pairs$same_county), "L5-CU-06")
} else {
  since_2010 <- entrants |> filter(first_q > V1_WINDOW_START, first_q <= REF_Q)
  pairs_since_2010 <- conversion_pairs |> filter(cu_number %in% since_2010$cu_number)
  v1_window <- data.frame(
    measure = c("rural entrants (every size)", "of them start-ups", "of them charter conversions", "of them unexplained",
                "conversion pairs (every entrant)", "of them in the same county"),
    v1_key = c("rural_entrants", "rural_startups", "rural_conversions", "rural_unexplained", "national_conversion_pairs", "national_conversion_same_county"),
    this_build = c(sum(since_2010$rural_first == 1), sum(since_2010$rural_first == 1 & since_2010$entry_type == "start-up"),
                   sum(since_2010$rural_first == 1 & since_2010$entry_type == "charter conversion"),
                   sum(since_2010$rural_first == 1 & since_2010$entry_type == "unexplained"), nrow(pairs_since_2010), sum(pairs_since_2010$same_county))) |>
    left_join(EXPECTED |> select(v1_key = key, v1 = value), by = "v1_key") |>
    mutate(difference = this_build - v1)
  cat("  the v1 entry numbers count entries from 2010Q2; this build starts in", UNIVERSE$first_year,
      "-- not comparable one for one, so they are not checked here (R03-26 compares the 2010 window)\n")   ## LOOK
  review("R03-26", "Entries from 2010Q2 to 2026Q1 in this build vs v1 (whose panel started in 2010)", v1_window,
         paste("close to v1 but not always equal: a credit union v1 counted as an entrant may, in a panel from 2000, have been present before 2010 (v1 called",
               "it 'returned'; here it entered earlier, or never left), and a 2010 entrant's predecessor may now be found in 2009; each difference should be",
               "one of those. Setting first_year to 2010 in universe.R gives exactly v1's numbers (the sandbox tests check it)"))
}
exits_by_year <- cu |> filter(exited) |>
  mutate(year_last = quarter_year(last_q)) |>
  count(year_last, rural_last) |>
  tidyr::pivot_wider(names_from = rural_last, values_from = n, values_fill = 0, names_prefix = "rural_")
review("R03-19", "Exits by year of last report (rural_1 = rural at last report)", exits_by_year,
       "about 300-350 exits a year nationally in the 2000s and 150-300 in the 2010s (the count falls from 10,316 in December 2000 to 7,339 in December 2010 and 4,287 in December 2025), mostly mergers; rural exits about 20-40 a year (293 over 2011-2025 in v1); the last year is partial; charter conversions are in these counts (09_exits.R takes them out)", n = 40)
rural_exits <- cu |> filter(exited, rural_last == 1, quarter_year(last_q) >= 2011, quarter_year(last_q) <= 2025)
check_expected("rural_exits_2011_2025", nrow(rural_exits), "L5-CU-07")

## M2.12  CHECKS on cr and cu ----------------------------------------------------------------
block("M2.12", "Checks on cr and cu")
charter_types_present <- sort(unique(as.integer(as.character(cr$cu_type))))
check(all(charter_types_present %in% UNIVERSE$charter_types), "L3-CR-00", "ONLY charter types 1 and 2 are in cr (type 3 excluded)",
      paste(charter_types_present, collapse = "/"), "1/2")
check(nrow(cr |> count(cu_number, qidx) |> filter(n > 1)) == 0, "L2-CR-01", "one row per credit union per quarter")
check(all(!is.na(cr$cu_number) & !is.na(cr$qidx) & !is.na(cr$rural) & !is.na(cr$fips)), "L2-CR-04", "no empty values in the keys, fips or the rural flag")
check(median(cr$networth_pct, na.rm = TRUE) > 5 & median(cr$networth_pct, na.rm = TRUE) < 20, "L3-CR-01",
      "net worth ratio is in percent (median 5-20)", round(median(cr$networth_pct, na.rm = TRUE), 2))
check(median(cr$roa_pct, na.rm = TRUE) > 0.1 & median(cr$roa_pct, na.rm = TRUE) < 2, "L3-CR-02",
      "ROA is in percent (median 0.1-2)", round(median(cr$roa_pct, na.rm = TRUE), 3))
## the MBL-cap field starts later than the panel (2004 in the OCE panel: empty in 2000-2003),
## so it is checked from the first year it is filled
mbl_by_year <- cr |> group_by(year) |> summarise(pct_filled = 100 * mean(!is.na(lns_mbl_part723)), .groups = "drop")
MBL_FIRST_YEAR <- if (any(mbl_by_year$pct_filled > 50)) min(mbl_by_year$year[mbl_by_year$pct_filled > 50]) else NA
mbl_lowest <- if (is.na(MBL_FIRST_YEAR)) NA else round(min(mbl_by_year$pct_filled[mbl_by_year$year >= MBL_FIRST_YEAR]), 1)
check(!is.na(mbl_lowest) && mbl_lowest > 95, "L3-CR-06",
      paste0("lns_mbl_part723 (the MBL-cap field) is filled in every year from its first, ", MBL_FIRST_YEAR, " (% in the emptiest of those years)"),
      mbl_lowest, "> 95", soft = TRUE)
check(median(cr$g_assets, na.rm = TRUE) > 0 & median(cr$g_assets, na.rm = TRUE) < 10, "L3-CR-07",
      "median annual asset growth is plausible (0-10%)", round(median(cr$g_assets, na.rm = TRUE), 2))
check(sum(cu$has_gap) / nrow(cu) < 0.05, "L3-CU-01", "fewer than 5% of credit unions have a missing quarter inside their span", sum(cu$has_gap))
at_ref <- cr |> filter(qidx == REF_Q)
check_expected("cus_2026Q1",            nrow(at_ref),                 "L5-CR-01")
check_expected("cus_2026Q1_type1",      sum(at_ref$cu_type == 1),     "L5-CR-02")
check_expected("cus_2026Q1_type2",      sum(at_ref$cu_type == 2),     "L5-CR-03")
check_expected("est_sample_cus_2026Q1", sum(at_ref$est_sample),       "L5-CR-04")
year_end <- cr |> filter(quarter_number(qidx) == 4) |> count(qidx, name = "credit_unions") |>
  mutate(key = paste0("cus_", quarter_label(qidx)))
year_end <- year_end |> left_join(EXPECTED |> select(key, v1 = value), by = "key") |> mutate(difference = credit_unions - v1)
review("R03-20", "Credit unions at each year end: this build vs v1 (RQ10)",
       year_end |> mutate(quarter = quarter_label(qidx)) |> select(quarter, credit_unions, v1, difference),
       "difference 0 in every year that has a v1 number", n = 40)
filled_by_year <- cr |>
  group_by(year) |>
  summarise(across(everything(), ~ round(100 * mean(!is.na(.x)), 1)), .groups = "drop") |>
  tidyr::pivot_longer(-year, names_to = "column", values_to = "pct_filled") |>
  tidyr::pivot_wider(names_from = year, values_from = pct_filled)
review("R03-21", "How full every column of cr is, year by year (% of rows with a value)", filled_by_year,
       "100 in every year for the keys, the county, the rural flags, assets, members, net worth, ROA and loans; each other column starts and stops where you know it does (growth empty in a credit union's first year; farm loans from 2017; delinquency of farm loans from 2022); no column that drops to 0 in one year and comes back", n = 200)
for (i in seq_len(nrow(year_end))) {
  if (!is.na(year_end$v1[i])) check_expected(year_end$key[i], year_end$credit_unions[i], paste0("L5-YE-", quarter_year(year_end$qidx[i])))
}
## The charter flow identity, per segment: end - start = entries - exits + arrivals - departures.
## Here "entries" are entrants STILL PRESENT at the end, and "exits" are credit unions
## PRESENT AT THE START that left. An entrant that also left is in neither (it adds
## nothing to the change). That is why the rural "entries" here can be a little
## below the number of rural entrants counted in M2.11.
for (r in c(0, 1)) {
  segment    <- if (r == 1) "rural" else "non-rural"
  at_start   <- cr |> filter(qidx == FIRST_QUARTER, rural == r) |> nrow()
  at_end     <- cr |> filter(qidx == LAST_QUARTER,  rural == r) |> nrow()
  entries    <- cu |> filter( entered, !exited, rural_last  == r) |> nrow()
  exits      <- cu |> filter(!entered,  exited, rural_first == r) |> nrow()
  arrivals   <- cu |> filter(!entered, !exited, crossed, rural_last  == r) |> nrow()
  departures <- cu |> filter(!entered, !exited, crossed, rural_first == r) |> nrow()
  check(at_end - at_start == entries - exits + arrivals - departures, paste0("L4-CU-0", r + 1),
        paste0("charter flow identity closes for ", segment, " (end - start = entries still here - exits of those here at the start + arrivals - departures)"),
        sprintf("%d = %d - %d + %d - %d", at_end - at_start, entries, exits, arrivals, departures))
}

## M2.13  THE BIGGEST CHECK ---------------------------------------------------------------------
## WHAT: the corrected list of 7 October 2026 (data/reference/legacy_rural_cus_2026Q1.csv,
## 463 rows) holds the rural credit unions with assets of $1 million or more at
## 2026Q1. This build must find EXACTLY those institutions: rural == 1 and
## est_sample at 2026Q1. Every difference is printed with its reason. A later
## build (2026Q2 on) runs the same check on its 2026Q1 rows: a permanent test.
## The same block checks the counts of EVERY size (474 = 467 + 7; 11 under $1m)
## and the 2013-code counts, with a table that shows where the two vintages differ.
## CHECK: both difference tables empty; every line PASS. A WARN on the 2013
## numbers is explained by the table under it (M1.2 now gives Oglala Lakota and
## Kusilvak their 2013 codes, which v1 left empty).
block("M2.13", "THE BIGGEST CHECK: the 463 (and 474) rural credit unions at 2026Q1")
check(file.exists(REFERENCE_FILE), "L4-CR-00", "the 7 Oct reference list is in data/reference", basename(REFERENCE_FILE))
if (file.exists(REFERENCE_FILE)) {
  register_input(REFERENCE_FILE, "earlier build: corrected export of 7 Oct 2026", how = "study reference file")
  reference <- read_text_file(REFERENCE_FILE) |> clean_names() |>
    mutate(cu_number = as.integer(cu_number)) |> distinct(cu_number, .keep_all = TRUE)
  cat("  reference list:", nrow(reference), "rows; columns:", paste(names(reference), collapse = ", "), "\n")   ## LOOK
  check(nrow(reference) == EXPECTED$value[EXPECTED$key == "rural_cus_2026Q1_est"], "L4-CR-01",
        "the reference list holds the documented number of rural credit unions ($1m or more)", nrow(reference),
        EXPECTED$value[EXPECTED$key == "rural_cus_2026Q1_est"])
  if ("charter_type" %in% names(reference)) {
    check(all(as.integer(reference$charter_type) %in% UNIVERSE$charter_types), "L4-CR-02",
          "the reference list has no charter type 3 (it is the corrected list, not the withdrawn 468)")
  }
  this_build <- at_ref |> filter(rural == 1, est_sample) |>
    select(cu_number, fips_now = fips, state_now = state, assets_now = assets_tot)
  missing_here <- reference |>
    anti_join(this_build, by = "cu_number") |>
    select(cu_number, any_of(c("charter_type", "hq_fips"))) |>
    left_join(before_gate |> filter(qidx == REF_Q) |> select(cu_number, charter_type_raw, fips_raw, assets_raw), by = "cu_number") |>
    left_join(at_ref |> select(cu_number, fips_now = fips, rural_now = rural, est_now = est_sample), by = "cu_number") |>
    mutate(why = case_when(
      is.na(charter_type_raw)                        ~ "not in the panel at 2026Q1",
      !charter_type_raw %in% UNIVERSE$charter_types  ~ paste("charter type", charter_type_raw, "is outside the universe"),
      is.na(rural_now)                               ~ "dropped: headquarters county unknown (03_cr_dropped_unclassified.csv)",
      rural_now == 0                                 ~ paste("headquarters county", fips_now, "is not rural in this build"),
      !est_now                                       ~ "assets under $1 million in this build",
      TRUE                                           ~ "unexplained"))
  extra_here <- this_build |>
    anti_join(reference, by = "cu_number") |>
    mutate(why = "rural with $1m or more in this build; not on the 7 Oct list")
  look(missing_here, "on the 7 Oct list but NOT rural with $1m+ in this build (want no rows)") ## LOOK
  look(extra_here,   "rural with $1m+ in this build but NOT on the 7 Oct list (want no rows)") ## LOOK
  write.csv(bind_rows(missing_here |> mutate(side = "7 Oct list only"), extra_here |> mutate(side = "this build only")),
            file.path(WORK_DIR, "03_biggest_check_differences.csv"), row.names = FALSE)
  check(nrow(missing_here) == 0 & nrow(extra_here) == 0, "L4-CR-05",
        "THE BIGGEST CHECK: exactly the same rural credit unions ($1m or more) at 2026Q1 as the 7 Oct list",
        sprintf("%d missing here, %d extra here", nrow(missing_here), nrow(extra_here)), "0 and 0")
  if ("hq_fips" %in% names(reference)) {
    county_differs <- reference |> mutate(hq_fips = sprintf("%05d", as.integer(hq_fips))) |>
      inner_join(this_build, by = "cu_number") |> filter(fold_alaska(fix_old_fips(hq_fips)) != fips_now)
    look(county_differs, "same credit union, different headquarters county than the 7 Oct list")   ## LOOK
    check(nrow(county_differs) == 0, "L4-CR-06", "the 463 sit in the same headquarters county as on the 7 Oct list", nrow(county_differs), 0, soft = TRUE)
  }
}
check_expected("rural_cus_2026Q1_est",        nrow(at_ref |> filter(rural == 1, est_sample)), "L4-CR-04")
check_expected("rural_cus_2026Q1_est_states", nrow(at_ref |> filter(rural == 1, est_sample, scope == "state_or_dc")), "L4-CR-07")
check_expected("rural_cus_2026Q1_all",        nrow(at_ref |> filter(rural == 1)), "L4-CR-08")
check_expected("rural_cus_2026Q1_states",     nrow(at_ref |> filter(rural == 1, scope == "state_or_dc")), "L4-CR-09")
check_expected("rural_cus_2026Q1_territories", nrow(at_ref |> filter(rural == 1, scope != "state_or_dc")), "L4-CR-12")
check_expected("rural_cus_2026Q1_vi",         nrow(at_ref |> filter(rural == 1, state_code == 78)), "L4-CR-13")
check_expected("rural_cus_2026Q1_guam",       nrow(at_ref |> filter(rural == 1, state_code == 66)), "L4-CR-14")
check_expected("rural_cus_2026Q1_small",      nrow(at_ref |> filter(rural == 1, !est_sample)), "L4-CR-15")
check_expected("rural_hq_counties_2026Q1_est", n_distinct(at_ref$fips[at_ref$rural == 1 & at_ref$est_sample & at_ref$scope == "state_or_dc"]), "L5-CR-23")
review("R03-22", "The rural credit unions under $1 million, and those in the territories, at 2026Q1",
       bind_rows(at_ref |> filter(rural == 1, !est_sample) |> transmute(list = "under $1 million (in the 474, not the 463)", cu_number, state_code, fips,
                                                                          cu_type = as.integer(as.character(cu_type)), assets_tot),
                 at_ref |> filter(rural == 1, scope != "state_or_dc") |> transmute(list = "in the territories", cu_number, state_code, fips,
                                                                                    cu_type = as.integer(as.character(cu_type)), assets_tot)),
       "11 under $1 million and 7 in the territories (5 in the Virgin Islands, 2 in Guam), as on 7 Oct; charter types 1 and 2 only; assets as you know them")
vintages <- at_ref |>
  mutate(rural13_text = ifelse(is.na(rural_2013), "no 2013 code", paste0("rural13 = ", rural_2013))) |>
  count(est_sample, rural_2024, rural13_text) |>
  arrange(desc(est_sample), desc(rural_2024))
review("R03-23", "Rural under the 2024 and the 2013 codes at 2026Q1 (est_sample TRUE = $1m or more)", vintages,
       paste("v1: 474 rural on the 2024 codes (463 with $1m or more); on the 2013 codes 496 every size and 484 with $1m or more; 437 rural on both, 47 on the 2013 codes only.",
             "A credit union in Kusilvak AK or Oglala Lakota SD now gets its 2013 code through the old county code (v1 left it empty), so 496, 484 and 437 can come out",
             "one or two higher: the table just below lists those credit unions; any other difference from v1 needs an explanation; 'no 2013 code' only where the 2013 file has no such county (the territories; a county created since 2013: Connecticut's planning regions, Alaska's Chugach and Copper River)"))
check_expected("rural13_cus_2026Q1_all",         sum(at_ref$rural_2013 == 1, na.rm = TRUE), "L5-CR-24")
check_expected("rural13_cus_2026Q1_est",         sum(at_ref$rural_2013 == 1 & at_ref$est_sample, na.rm = TRUE), "L5-CR-25")
check_expected("rural_both_vintages_2026Q1_est", sum(at_ref$rural_2013 == 1 & at_ref$rural == 1 & at_ref$est_sample, na.rm = TRUE), "L5-CR-26")
check_expected("rural13_only_2026Q1_est",        sum(at_ref$rural_2013 == 1 & at_ref$rural == 0 & at_ref$est_sample, na.rm = TRUE), "L5-CR-27")
look(at_ref |> filter(rural == 1, est_sample, fips %in% c("02158", "46102")) |> select(cu_number, fips, rural_2024, rural_2013),
     "rural credit unions in Kusilvak (02158) or Oglala Lakota (46102): 2013 code now found through the old county code")   ## LOOK

## M2.14  Describe every column ---------------------------------------------------------------
block("M2.14", "Codebook lines")
RAW_MEANINGS <- c(
  cu_number = "NCUA charter number (changes on charter conversions)", join_number = "NCUA join number (successor pointers refer to it)",
  year = "calendar year of the Call Report cycle", quarter = "quarter (1-4) of the cycle", cycle_date = "Call Report cycle date",
  state = "state of the headquarters (that of the county given in M2.5b where the reported codes were not a county)",
  state_code = "state FIPS of the headquarters (0 read as blank; filled from the nearest quarter, M2.4; where state and county code were not a county, that of the county given, M2.5b)",
  county_code = "county FIPS (3 digits) of the headquarters (0 read as blank; filled from the nearest quarter, M2.4; where state and county code were not a county, that of the county given, M2.5b)",
  city = "headquarters city", zip_code_char5 = "headquarters ZIP (5 digits)",
  year_opened_cu030 = "year the credit union opened (FOICU, via the OCE panel); used for start-ups",
  cu_type = "charter type: 1 federal, 2 federally insured state (3, privately insured, is excluded by universe.R)",
  limited_inc = "low-income designation flag as reported", ismdi = "minority depository institution flag as reported",
  shortform = "short-form filer flag", cecl = "CECL adopted flag", assets_tot = "total assets, dollars", members = "members",
  members_pot = "potential members (field of membership)", fte = "full-time equivalent employees", dep_tot = "total shares and deposits, dollars",
  networth = "net worth ratio as reported (see networth_pct)", networth_tot = "net worth, dollars", pcanetworth = "PCA net worth ratio",
  subdebt = "subordinated debt, dollars", lns_tot = "total loans, dollars",
  lns_mbl_part723 = "member business loans under Part 723: the field the statutory cap applies to (empty before 2004 in the OCE panel)",
  roa = "return on average assets as reported (see roa_pct)", netmarg = "net margin", netintmrg = "net interest margin",
  costfds = "cost of funds", yldavgloans = "yield on average loans", chg_tot_ratio = "net charge-off ratio", netchgoffs = "net charge-offs, dollars",
  outcome = "exit outcome code as reported (labels in CALLREPORT_LABELS)", reason = "exit reason code as reported",
  acquiredcu = "acquiring credit union identifier as reported", acquiredcu_ct = "count of acquisitions in the quarter",
  acquiredcu_ytd = "acquisitions year to date", join_number_pointer = "join number of the successor institution at exit")
for (column in names(RAW_MEANINGS)) describe_field("cr", column, RAW_MEANINGS[[column]], paste("Call Report panel,", PANEL_SOURCE), "M2")
for (column in setdiff(pattern_columns, names(RAW_MEANINGS))) {
  describe_field("cr", column, paste0(if (startsWith(column, "dq_")) "delinquency field " else "loan field ", column, " as reported"),
                 paste("Call Report panel,", PANEL_SOURCE), "M2")
}
DERIVED_MEANINGS <- c(
  qidx = "quarter index = year*4 + quarter; label with quarter_label(), never by dividing by 4",
  fips = "headquarters county FIPS (state + county code after the M2.4 fill), retired codes mapped, Alaska folded to 02261",
  est_sample = "TRUE when assets >= $1m: the estimation flag for regressions ONLY (the universe has no floor)",
  county_blank = "TRUE if the county or state code was 0 or blank as reported (and was filled in M2.4)",
  rural_2024 = "statutory rural flag of the headquarters county, 2024 ERS codes", rural_2013 = "statutory rural flag, 2013 ERS codes",
  rural = "the rural flag used by default = rural_2024", adj_class = "adjacency class of the headquarters county (rural counties only)",
  scope = "state_or_dc / puerto_rico / island_area", is_state_or_dc = "TRUE for the 50 states + DC",
  networth_pct = "net worth ratio in percent, winsorised 1/99", roa_pct = "return on assets in percent, winsorised 1/99",
  assets_lag4 = "assets four quarters earlier (same credit union)", members_lag4 = "members four quarters earlier", lns_lag4 = "loans four quarters earlier",
  g_assets = "annual asset growth, percent, winsorised 1/99", g_members = "annual membership growth, percent, winsorised",
  g_loans = "annual loan growth, percent, winsorised", ln_assets = "natural log of total assets", lid = "1 if low-income designated",
  mdi = "1 if minority depository institution", fed = "1 if federal charter (type 1)", cecl_flag = "1 if CECL adopted",
  band = "asset-size band", first_q = "first quarter the credit union appears in cr (qidx)", age_q = "quarters since first_q",
  n_cus_county = "OTHER universe credit unions headquartered in the same county that quarter",
  n_cus_state = "OTHER universe credit unions headquartered in the same state that quarter",
  ag_total = "farm loans, dollars (042A9); 2017Q3 on; empty if the AgLending file was not read",
  ag_farmland = "farm loans secured by farmland (042A5 + 042A7)", ag_production = "farm production loans (042A6 + 042A8)",
  ag_bought = "farm loan participations bought (042A7 + 042A8)", ag_ytd = "farm loans granted year to date (463A5-A8)",
  ag_dq60 = "farm loans delinquent 60+ days (DL0090 + DL0118); 2022Q1 on", ag_chgoff_ytd = "farm loans charged off year to date (CH0025 + CH0033); 2022Q1 on",
  members_pot_valid = "potential members as reported, empty if missing or under 100 (membership.R, P.1)",
  penetration = "members / members_pot_valid (membership.R, P.2; above 1 is implausible but kept)",
  members_per_fte = "members per full-time-equivalent employee (empty if fte is 0 or missing)")
for (column in names(DERIVED_MEANINGS)) describe_field("cr", column, DERIVED_MEANINGS[[column]], "derived", "M2")
for (column in OUTCOME_COLUMNS) describe_field("cr", paste0(column, "_raw"), paste("unwinsorised copy of", column), "derived", "M2")
CU_MEANINGS <- c(
  cu_number = "NCUA charter number", first_q = "first quarter in cr (qidx)", last_q = "last quarter in cr (qidx)",
  rural_first = "rural flag at first appearance", rural_last = "rural flag at last appearance", rural13_last = "2013-code rural flag at last appearance",
  fips_first = "headquarters county at first appearance", fips_last = "headquarters county at last appearance",
  state_first = "state FIPS at first appearance", state_last = "state FIPS at last appearance", scope_last = "scope at last appearance",
  assets_first = "assets at first appearance", assets_last = "assets at last appearance", members_first = "members at first appearance",
  members_last = "members at last appearance", join_number_first = "join number at first appearance", join_number = "join number at last appearance",
  year_opened = "year opened (year_opened_cu030 at first appearance)", cu_type_last = "charter type at last appearance",
  outcome_last = "exit outcome code at last appearance", reason_last = "exit reason code at last appearance",
  successor_join_number = "join number the credit union pointed to when it left", quarters_observed = "number of quarters with a row",
  entered = "TRUE if it first appears after the panel's first quarter", exited = "TRUE if it last appears before the panel's last quarter",
  spanned = "the panel's quarters from first_q to last_q inclusive (June and December only before 2003)", has_gap = "TRUE if a panel quarter between first_q and last_q has no row",
  became_type3 = "TRUE if, after its last report in cr, the raw panel shows it as charter type 3 (privately insured): it left the universe, it did not stop operating",
  crossed = "TRUE if rural_first differs from rural_last",
  lifecycle = "throughout / entered, still present / present at start, exited / entered and exited inside the window",
  successor_cu_number = "charter number of the successor (the credit union carrying successor_join_number in the first quarter after the exit)",
  successor_state = "state FIPS of the successor", successor_rural = "rural flag of the successor",
  entry_type = "how it entered: present at the start / start-up / insurance conversion / charter conversion / renumbered / returned / unexplained (M2.11)",
  predecessor_cu_number = "for charter conversions: the charter number it continues",
  renumbered_from = "for renumbered credit unions: the charter number that carried the same join number before (it continues that credit union)")
for (column in names(CU_MEANINGS)) describe_field("cu", column, CU_MEANINGS[[column]], "derived from cr", "M2")

finish_script(c("cr", "cu", "CALLREPORT_LABELS", "FIRST_QUARTER", "LAST_QUARTER", "PANEL_QUARTERS"))
cat("\nNext: 04_sites.R\n")
