## ============================================================================
## 04_sites.R  (module M3)  --  every office, every quarter
## ============================================================================
## WHAT THIS SCRIPT MAKES
##   sites      one row per office per quarter (NCUA branch files, 2010Q3 on),
##              with its county (matched by NAME through the Stata crosswalk),
##              the county's rural flags, a location (ZIP centre), in_cr, and
##              has_atm (an ATM on site) with NCUA's other site flags
##   offices_q  one row per county per quarter: offices, headquarters, branches,
##              credit unions -- of UNIVERSE credit unions only (in_cr) -- and
##              offices_with_atm
##   atms       one row per ATM LOCATION per quarter (NCUA "ATM Locations", 2012Q4
##              on): at an office, or not (standalone ATMs). For questions only.
##   atms_q     one row per county per quarter: ATM locations of universe credit unions
##   foicu      one row per credit union per quarter of NCUA's FOICU list (2000 on in
##              Version 2.0): charter type, year opened and TOM_CODE (the type of field
##              of membership: community, associational, occupational ...), with in_cr
##   cu         gains cu_name (the latest name in the branch files) and the TOM code
##              at the first and the last FOICU report (tom_code_first, tom_code_last)
##
## THE RULES THAT MATTER HERE
##   * An OFFICE is a headquarters or a branch: the Corporate Office and Branch
##     Office sites of the branch file. Every count the analysis uses counts
##     offices. An ATM is NEVER an office: ATMs live in their own tables (atms,
##     atms_q) and in has_atm, kept handy for questions.
##   * MainOffice == "Yes" is the headquarters flag. SiteTypeName is NOT.
##   * The branch file has no charter type. A site counts only if its credit
##     union is in cr THAT QUARTER (in_cr). Second lock: the FOICU file of the
##     same quarter gives the charter type; a counted site of a type-3
##     institution FAILS the build.
##   * County names are matched through the Stata crosswalk -- never a public
##     substitute. "City" is kept (Virginia's independent cities); a site whose
##     ZIP lies in the independent city, not in the county of the same name, is
##     moved to the city.
##   * Island-area offices (Guam, the Virgin Islands, ...) and offices abroad
##     stay out of offices_q (no census tracts, no ACS); Puerto Rico is in.
##   * Site ids are REUSED by NCUA: never count openings or closings by site id
##     alone (the RQ9 caveat). The flow identity below is a bookkeeping check only.
##
## INPUTS   branch_YYYYQn.txt, foicu_YYYYQn.txt and atm_YYYYQn.txt (01b_get_raw_files.R);
##          the Stata crosswalk; two Census ZIP files; cr and cu (03); county (02)
## RUN      after 03_callreport.R, block by block. Reading the 180-odd files takes a few minutes.
## ============================================================================

start_script("04_sites")
need(c("county", "county_series"), from = "02_counties")
need(c("cr", "cu", "LAST_QUARTER", "FIRST_QUARTER"), from = "03_callreport")
REF_Q <- label_to_index(REFERENCE_QUARTER)

## M3.1  Stack the quarterly branch files ----------------------------------------------
## WHAT: every branch_YYYYQn.txt is read as text (Latin-1: accented county
## names) and reduced to the same columns. The QUARTER comes from the file
## name; the file's own cycle date is checked against it. The county-name
## column is found by the start of its name: NCUA renamed it
## (PhysicalAddressCountyName, later PhysicalAddressCountyName2).
## Newer files also carry four yes/no site flags (ATM, MemberServices,
## DriveThru, Shrd_Serv_Cntr_Net): they are kept, empty where a file has none.
## A site type other than Corporate Office / Branch Office is not an office:
## it is set aside (NCUA files a standalone ATM as "Other"; none seen so far).
## CHECK: the per-file table (rows, county column, share of cycle dates that
## agree with the file name, which flags the file has); reader warnings
## (2013Q2 has a ragged line); the site types.
block("M3.1", "Stack the quarterly branch files")
branch_files <- sort(list.files(BRANCH_DIR, pattern = "^branch_[0-9]{4}Q[1-4]\\.txt$", full.names = TRUE))
check(length(branch_files) >= 60, "L1-ST-01", "at least 60 quarterly branch files (2010Q3 on)", length(branch_files), ">= 60")
check(file.exists(file.path(BRANCH_DIR, paste0("branch_", quarter_label(LAST_QUARTER), ".txt"))), "L1-ST-03",
      "the branch file for the panel's last quarter is present (NCUA publishes it about two months after quarter end)",
      quarter_label(LAST_QUARTER))
READ_WARNINGS <- READ_WARNINGS[0, ]
one_quarter_each <- list()
file_report <- data.frame()
for (branch_file in branch_files) {
  register_input(branch_file, "https://ncua.gov/analysis/credit-union-corporate-call-report-data", how = "01b_get_raw_files.R")
  file_quarter <- label_to_index(sub("^branch_(.*)\\.txt$", "\\1", basename(branch_file)))
  raw <- read_text_file(branch_file, latin1 = TRUE, fill = TRUE) |> clean_names()
  county_candidates <- names(raw)[startsWith(names(raw), "physicaladdresscountyname")]
  county_column <- county_candidates[order(nchar(county_candidates))][1]          # the shortest name wins if a file has two
  missing_columns <- setdiff(c("cu_number", "siteid", "cycle_date", "mainoffice", "physicaladdressstatecode",
                               "physicaladdresspostalcode"), names(raw))
  if (length(missing_columns) > 0) stop("File ", basename(branch_file), " lacks columns: ", paste(missing_columns, collapse = ", "))
  date_text  <- sub(" .*$", "", raw$cycle_date)                                    # "3/31/2013 12:00:00 AM" -> "3/31/2013"
  cycle_date <- as.Date(date_text, "%m/%d/%Y")
  cycle_date[is.na(cycle_date)] <- as.Date(date_text[is.na(cycle_date)], "%Y-%m-%d")   # newer files write 2026-03-31
  cycle_quarter <- quarter_index(format(cycle_date, "%Y"), (as.integer(format(cycle_date, "%m")) - 1L) %/% 3L + 1L)
  postal <- trimws(raw$physicaladdresspostalcode)
  one_quarter <- data.frame(
    cu_number   = as.integer(raw$cu_number),
    cu_name     = if ("cu_name" %in% names(raw)) raw$cu_name else NA_character_,
    join_number = if ("join_number" %in% names(raw)) as.integer(raw$join_number) else NA_integer_,
    site_id     = as.integer(raw$siteid),
    qidx        = file_quarter,
    site_type   = if ("sitetypename" %in% names(raw)) raw$sitetypename else NA_character_,
    main_office = toupper(substr(trimws(raw$mainoffice), 1, 1)) == "Y",
    city        = if ("physicaladdresscity" %in% names(raw)) raw$physicaladdresscity else NA_character_,
    state       = toupper(trimws(raw$physicaladdressstatecode)),
    zip5        = ifelse(grepl("^[0-9]{5}", postal), substr(postal, 1, 5), NA_character_),
    county_name = if (!is.na(county_column)) trimws(raw[[county_column]]) else NA_character_,
    country     = if ("physicaladdresscountry" %in% names(raw)) trimws(raw$physicaladdresscountry) else "United States",
    atm_flag        = if ("atm" %in% names(raw))                yes_no_flag(raw$atm)                else NA,   # helpers.R: 1/0 -> TRUE/FALSE
    member_services = if ("memberservices" %in% names(raw))     yes_no_flag(raw$memberservices)     else NA,
    drive_thru      = if ("drivethru" %in% names(raw))          yes_no_flag(raw$drivethru)          else NA,
    shared_branch   = if ("shrd_serv_cntr_net" %in% names(raw)) yes_no_flag(raw$shrd_serv_cntr_net) else NA)
  one_quarter_each[[basename(branch_file)]] <- one_quarter
  file_report <- rbind(file_report, data.frame(
    file = basename(branch_file), rows = nrow(raw), county_column = county_column,
    date_agrees_pct = round(100 * mean(cycle_quarter == file_quarter, na.rm = TRUE), 1),
    dates_unreadable = sum(is.na(cycle_date)),
    site_flags = paste(intersect(c("atm", "memberservices", "drivethru", "shrd_serv_cntr_net"), names(raw)), collapse = " ")))
}
review("R04-01", "The branch files: rows, the county column used, cycle dates agreeing with the file name (%), the site flags", file_report,
       "one file a quarter from 2010Q3 to the last; rows changing slowly, around 21,000 in the early 2010s (v1: 20,801 offices of $1m+ credit unions at 2013Q1) and 22,829 in the public 2026Q1 file; no quarter far from its neighbours; date_agrees_pct 100; the files from 2019Q1 carry the four site flags", n = 80)
look(READ_WARNINGS, "warnings from the file reader (expected: one ragged line in 2013Q2)")     ## LOOK
sites <- bind_rows(one_quarter_each)
rm(one_quarter_each, raw)
duplicate_sites <- sites |> count(cu_number, site_id, qidx) |> filter(n > 1)
look(duplicate_sites, "the same site listed twice in one quarter (dropped to one row)")        ## LOOK
sites <- sites |> distinct(cu_number, site_id, qidx, .keep_all = TRUE)
cat("  site-quarters stacked:", fmt(nrow(sites)), "from", n_distinct(sites$qidx), "quarters\n")   ## LOOK
check(all(file_report$date_agrees_pct >= 99), "L2-ST-05", "in every file, at least 99% of cycle dates fall in the quarter of the file name",
      min(file_report$date_agrees_pct), ">= 99")
per_quarter <- sites |> count(qidx, name = "n_sites") |> arrange(qidx) |>
  mutate(neighbours = (lag(n_sites) + lead(n_sites)) / 2, ratio = round(n_sites / neighbours, 3))
suspicious <- per_quarter |> filter(!is.na(ratio), ratio < 0.8 | ratio > 1.25)
look(suspicious |> mutate(quarter = quarter_label(qidx)), "quarters whose site count is far from their neighbours (want none)")   ## LOOK
check(nrow(suspicious) == 0, "L2-ST-01", "no quarter's site count deviates more than 20% from its neighbours (parse-failure guard)", nrow(suspicious), 0)
ref_branch_rows <- file_report$rows[file_report$file == paste0("branch_", REFERENCE_QUARTER, ".txt")]
check_expected("branch_file_rows_2026Q1", if (length(ref_branch_rows) == 1) ref_branch_rows else NA, "L5-ST-07")   # the same public file as checked on 8 Dec?
look(sites |> count(site_type, main_office), "site types (offices: Corporate Office and Branch Office; MainOffice marks the headquarters)")   ## LOOK
review("R04-02", "Sites per quarter: sites, headquarters, credit unions (fourth quarters and the last; every charter type)",
       sites |> filter(quarter_number(qidx) == 4 | qidx == max(qidx)) |> group_by(quarter = quarter_label(qidx)) |>
         summarise(sites = n(), headquarters = sum(main_office), credit_unions = n_distinct(cu_number),
                   sites_per_credit_union = round(n() / n_distinct(cu_number), 2), corporate_offices = sum(site_type %in% "Corporate Office"),
                   abroad = sum(country != "" & toupper(country) != "UNITED STATES"), .groups = "drop"),
       "headquarters equal to credit unions, one each, in every quarter; sites per credit union rising slowly (consolidation); corporate offices outnumber headquarters (5,394 vs 4,329 in the public 2026Q1 file: SiteTypeName is not the headquarters flag); abroad small (offices on overseas military bases: tens, not hundreds)", n = 30)
not_offices <- sites |> filter(!main_office, !is.na(site_type), !tolower(trimws(site_type)) %in% c("corporate office", "branch office"))
look(not_offices |> count(site_type, quarter = quarter_label(qidx)), "sites of another type, set aside (want none)")                ## LOOK
check(nrow(not_offices) == 0, "L2-ST-06",
      "the branch files hold only offices (Corporate / Branch Office); any other site type (a standalone ATM is 'Other') is set aside",
      nrow(not_offices), 0, soft = TRUE)
sites <- sites |> anti_join(not_offices |> select(cu_number, site_id, qidx), by = c("cu_number", "site_id", "qidx"))

## M3.2  The county-name lookup, from the Stata crosswalk ---------------------------------
## WHAT: the crosswalk carries several spellings of each county name
## (countyname1, countyname2, ...: most specific first). They are stacked into
## one lookup: (spelling level, state, name key) -> FIPS. A key that points to
## two different counties inside one state at the same level is ambiguous and
## is refused at that level (it may still match at a more specific level).
block("M3.2", "The Stata crosswalk lookup")
crosswalk_raw <- haven::read_dta(XWALK_FILE) |> haven::zap_labels() |> as.data.frame() |> clean_names()
register_input(XWALK_FILE, "internal: fips_national_final_withpostCensus2000updates.dta", how = "internal file (CORE)")
name_columns <- names(crosswalk_raw)[grepl("^countyname[0-9]*$", names(crosswalk_raw))]
name_columns <- name_columns[order(suppressWarnings(as.integer(sub("^countyname", "", name_columns))), na.last = FALSE)]
fips_column  <- names(crosswalk_raw)[startsWith(names(crosswalk_raw), "statecty")][1]
check(length(name_columns) >= 1 && !is.na(fips_column) && "state" %in% names(crosswalk_raw), "L1-ST-02",
      "the crosswalk has a statecty column, a state column and county-name spellings",
      paste(fips_column, "+ state +", length(name_columns), "name columns"))
crosswalk_raw$fips <- sprintf("%05d", as.integer(crosswalk_raw[[fips_column]]))
lookup <- data.frame()
for (level_number in seq_along(name_columns)) {
  lookup <- rbind(lookup, data.frame(level = level_number, state = toupper(trimws(crosswalk_raw$state)),
                                     name = crosswalk_raw[[name_columns[level_number]]], fips = crosswalk_raw$fips))
}
lookup <- lookup |>
  filter(!is.na(name), trimws(name) != "", !is.na(state), state != "") |>
  mutate(key = county_name_key(name))
ambiguous_keys <- lookup |> group_by(level, state, key) |> summarise(n_fips = n_distinct(fips), .groups = "drop") |> filter(n_fips > 1)
lookup <- lookup |> anti_join(ambiguous_keys, by = c("level", "state", "key")) |> distinct(level, state, key, .keep_all = TRUE)
look(lookup |> count(level, name = "usable_keys") |> mutate(column = name_columns[level]), "crosswalk spellings: usable keys per level")   ## LOOK
cat("  counties in the crosswalk:", n_distinct(crosswalk_raw$fips), "| ambiguous keys refused:", nrow(ambiguous_keys), "\n")   ## LOOK

## M3.3  Match each site to its county by name -------------------------------------------
## WHAT: each site's county name gets the same kind of key. The spelling
## levels are tried in turn: a site still unmatched after level 1 is tried
## at level 2, and so on. Offices abroad and in the island areas are not matched.
block("M3.3", "Match sites to counties by name")
sites <- sites |>
  mutate(foreign     = !is.na(country) & country != "" & toupper(country) != "UNITED STATES",
         island_area = state %in% ISLAND_AREAS_POSTAL,
         ckey        = county_name_key(county_name),
         fips        = NA_character_,
         fips_source = NA_character_,
         can_match   = !foreign & !island_area & !is.na(ckey))
match_report <- data.frame()
for (level_number in sort(unique(lookup$level))) {
  one_level <- lookup |> filter(level == level_number) |> select(state, ckey = key, fips_found = fips)
  sites <- sites |>
    left_join(one_level, by = c("state", "ckey")) |>
    mutate(newly_matched = is.na(fips) & can_match & !is.na(fips_found),
           fips_source   = if_else(newly_matched, paste("crosswalk spelling", level_number), fips_source),
           fips          = if_else(newly_matched, fips_found, fips))
  match_report <- rbind(match_report, data.frame(level = level_number, newly_matched = sum(sites$newly_matched)))
  sites <- sites |> select(-fips_found, -newly_matched)
}
review("R04-03", "Site-quarters matched to a county at each crosswalk spelling level", match_report,
       "most site-quarters match at level 1 (the crosswalk's main spelling); each later level adds fewer; the levels together place nearly every domestic site-quarter (what is left goes to the next steps)")

## M3.4  Connecticut planning regions (NCUA writes them short) ------------------------------
## WHAT: since 2023 NCUA writes Connecticut's planning regions in short form
## ("Naugatuck Vly"). Each short form is paired with a fragment of the ERS name.
block("M3.4", "Connecticut planning regions")
ct_pairs <- data.frame(
  ncua_name    = c("capitol", "greater bridgeport", "lower ct river vly", "naugatuck vly", "northeastern ct",
                   "nw hills", "south central ct", "southeastern ct", "western ct"),
  ers_fragment = c("capitol", "greater bridgeport", "lower connecticut river", "naugatuck", "northeastern",
                   "northwest hills", "south central", "southeastern", "western"))
ct_counties <- county |> filter(state == "CT")
ct_lookup <- data.frame(ckey = character(), fips_ct = character())
for (i in seq_len(nrow(ct_pairs))) {
  hits <- ct_counties |> filter(grepl(ct_pairs$ers_fragment[i], tolower(county_name), fixed = TRUE))
  if (nrow(hits) == 1) ct_lookup <- rbind(ct_lookup, data.frame(ckey = county_name_key(ct_pairs$ncua_name[i]), fips_ct = hits$fips))
}
check(nrow(ct_lookup) == 9, "L1-ST-04", "all nine Connecticut planning regions paired with their short NCUA names", nrow(ct_lookup), 9)
sites <- sites |>
  left_join(ct_lookup, by = "ckey") |>
  mutate(newly_matched = is.na(fips) & state %in% "CT" & !is.na(fips_ct),
         fips_source   = if_else(newly_matched, "Connecticut planning region", fips_source),
         fips          = if_else(newly_matched, fips_ct, fips))
cat("  Connecticut site-quarters matched by planning region:", fmt(sum(sites$newly_matched)), "\n")   ## LOOK
sites <- sites |> select(-fips_ct, -newly_matched)

## M3.5  Independent cities: trust the ZIP when the name is bare -------------------------
## WHAT: a site written "Franklin" matches Franklin County, but if its ZIP lies
## in Franklin city (and not in Franklin County) the office is in the city. The
## same holds for every county / independent city pair with one name in a state.
## CHECK: the list of moved sites (credit union, quarter, from, to).
block("M3.5", "Independent cities: county or city by ZIP")
zcta_county_file <- download_file("https://www2.census.gov/geo/docs/maps-data/data/rel2020/zcta520/tab20_zcta520_county20_natl.txt",
                                  file.path(CACHE_DIR, "tab20_zcta520_county20_natl.txt"))
zip_county <- read_text_file(zcta_county_file, sep = "|") |>
  filter(GEOID_ZCTA5_20 != "", GEOID_COUNTY_20 != "") |>
  transmute(zip5 = GEOID_ZCTA5_20, fips_zip = GEOID_COUNTY_20) |>
  distinct()
twins <- county |>
  filter(grepl(" city$", county_name)) |>
  transmute(state, fips_city = fips, key_county = sub("\\|city$", "|county", county_name_key(county_name))) |>
  inner_join(county |> filter(!grepl(" city$", county_name)) |> transmute(state, fips_county = fips, key_county = county_name_key(county_name)),
             by = c("state", "key_county"))
look(twins, "county / independent-city pairs sharing a name")                                   ## LOOK
twin_moves <- sites |>
  filter(fips %in% twins$fips_county, !is.na(zip5)) |>
  select(cu_number, site_id, qidx, fips, zip5) |>
  inner_join(twins |> select(fips = fips_county, fips_city), by = "fips") |>
  filter(paste(zip5, fips_city) %in% paste(zip_county$zip5, zip_county$fips_zip),
         !paste(zip5, fips) %in% paste(zip_county$zip5, zip_county$fips_zip))
sites <- sites |>
  left_join(twin_moves |> select(cu_number, site_id, qidx, fips_city), by = c("cu_number", "site_id", "qidx")) |>
  mutate(fips_source = if_else(!is.na(fips_city), "independent city by ZIP", fips_source),
         fips        = if_else(!is.na(fips_city), fips_city, fips)) |>
  select(-fips_city)
review("R04-04", "Site-quarters moved from a county to the independent city of the same name (by ZIP)",
       twin_moves |> count(fips, fips_city, name = "site_quarters"),
       "only county / independent-city pairs of the same name: Virginia's (Fairfax, Franklin, Richmond, Roanoke), Baltimore (MD) and St. Louis (MO); for one or two moves, the office's street address is indeed in the city")

## M3.6  Carry a county from the same site's nearest quarter --------------------------------
## WHAT: a site whose name failed to match in one quarter usually matched in
## the quarters around it. The county of its nearest earlier quarter is used
## (or of its nearest later quarter). Nearest, not "most often": NCUA reuses
## site ids, and a reused id may sit in another county.
block("M3.6", "Carry the county from the same site's nearest quarter")
sites <- sites |>
  arrange(cu_number, site_id, qidx) |>
  mutate(fips_before_carry = fips) |>
  group_by(cu_number, site_id) |>
  tidyr::fill(fips, .direction = "downup") |>
  ungroup() |>
  mutate(carried     = is.na(fips_before_carry) & !is.na(fips) & can_match,
         fips        = if_else(is.na(fips_before_carry) & !can_match, NA_character_, fips),
         fips_source = if_else(carried, "carried from the same site's nearest quarter", fips_source)) |>
  select(-fips_before_carry)
cat("  site-quarters given the county of the same site's nearest quarter:", fmt(sum(sites$carried)), "\n")   ## LOOK
sites <- sites |> select(-carried)

## M3.7  ZIP fallback, only where every county of the ZIP agrees on rural -------------------
## WHAT: for the few sites still unmatched, the ZIP is used -- but only when
## all counties sharing the ZIP have the same rural flag, so the choice of
## county cannot change a rural count.
block("M3.7", "ZIP fallback")
zip_unambiguous <- zip_county |>
  inner_join(county |> select(fips_zip = fips, rural24), by = "fips_zip") |>
  group_by(zip5) |>
  summarise(n_rural_values = n_distinct(rural24), fips_zip = first(fips_zip), .groups = "drop") |>
  filter(n_rural_values == 1) |>
  select(zip5, fips_zip)
sites <- sites |>
  left_join(zip_unambiguous, by = "zip5") |>
  mutate(newly_matched = is.na(fips) & can_match & !is.na(fips_zip),
         fips_source   = if_else(newly_matched, "ZIP (every county of the ZIP has the same rural flag)", fips_source),
         fips          = if_else(newly_matched, fips_zip, fips))
cat("  site-quarters matched through the ZIP:", fmt(sum(sites$newly_matched)), "\n")              ## LOOK
sites <- sites |> select(-fips_zip, -newly_matched)

## M3.8  Current codes, the Alaska fold, the rural flags, what is left unmatched -------------
block("M3.8", "Rural flags and the unmatched list")
sites <- sites |>
  mutate(fips = fold_alaska(fix_old_fips(fips))) |>
  left_join(county_series |> select(fips, rural_site = rural24, rural_site_13 = rural13, scope_site = scope), by = "fips") |>
  mutate(is_connecticut = state %in% "CT",
         rural_site     = if_else(is_connecticut & is.na(rural_site) & !is.na(fips), 0L, rural_site),
         rural_site_13  = if_else(is_connecticut & is.na(rural_site_13) & !is.na(fips), 0L, rural_site_13),
         scope_site     = if_else(is_connecticut & is.na(scope_site) & !is.na(fips), "state_or_dc", scope_site)) |>
  select(-is_connecticut, -ckey, -can_match)
UNMATCHED <- sites |> filter(!foreign, !island_area, is.na(rural_site)) |> count(state, county_name, zip5, sort = TRUE)
write.csv(UNMATCHED, file.path(WORK_DIR, "04_sites_unmatched.csv"), row.names = FALSE)
review("R04-05", "(state, county name, ZIP) that no step could place", UNMATCHED,
       "few lines; each one really cannot be placed (an unknown county, a county name and ZIP that disagree); none that a person can place by eye -- if one can, say so and the rule gets fixed")
review("R04-06", "Every site-quarter by where it ended up, and how its county was found",
       bind_rows(sites |> mutate(where = case_when(foreign ~ "abroad", island_area ~ "island area (out of offices_q)",
                                                   is.na(rural_site) ~ "unmatched", TRUE ~ paste("matched:", scope_site))) |>
                   count(item = where) |> mutate(table = "where it ended up"),
                 sites |> count(item = fips_source) |> mutate(table = "how the county was found")) |>
         mutate(pct = round(100 * n / nrow(sites), 3)) |> select(table, item, n, pct),
       "over 99.9% of domestic site-quarters matched; abroad and island areas small; nearly all counties found by the crosswalk spelling, then a few by Connecticut regions, independent cities, the nearest quarter and the ZIP")

## M3.9  The second lock against type 3, from FOICU (quarter by quarter) -------------------
## WHAT: FOICU (NCUA's list of credit unions in the same ZIP) gives each credit
## union's charter type THAT quarter. Every quarter's file is read. The type
## is attached to each site of the same quarter. FOICU's count of type 1 and 2
## credit unions is also compared with cr, quarter by quarter.
## VERSION 2.0: FOICU files from 2000 (01b_get_raw_files.R; the branch files
## start only in 2010Q3), and two more columns: YEAR_OPENED and TOM_CODE, the
## type of field of membership (tom_codes.csv says what each code means:
## community, associational, occupational = SEG, ...; a reading to confirm).
## A file without TOM_CODE gives an empty tom_code that quarter.
## CHECK: the type table; no counted site of a type-3 institution (M3.12); the
## TOM codes of the last quarter (R04-17).
block("M3.9", "FOICU: charter types and TOM codes, quarter by quarter")
foicu_files <- sort(list.files(BRANCH_DIR, pattern = "^foicu_[0-9]{4}Q[1-4]\\.txt$", full.names = TRUE))
foicu_each <- list()
for (foicu_file in foicu_files) {
  register_input(foicu_file, "NCUA Call Report ZIP (FOICU.txt)", how = "01b_get_raw_files.R")
  raw <- read_text_file(foicu_file, latin1 = TRUE, fill = TRUE) |> clean_names()
  if (!"cu_type" %in% names(raw)) stop("FOICU file ", basename(foicu_file), " has no CU_TYPE column. Columns: ", paste(names(raw), collapse = ", "))
  foicu_each[[basename(foicu_file)]] <- data.frame(
    qidx = label_to_index(sub("^foicu_(.*)\\.txt$", "\\1", basename(foicu_file))),
    cu_number = if ("cu_number" %in% names(raw)) as.integer(raw$cu_number) else NA_integer_,
    join_number = if ("join_number" %in% names(raw)) as.integer(raw$join_number) else NA_integer_,
    cu_type_foicu = suppressWarnings(as.integer(raw$cu_type)),
    year_opened_foicu = if ("year_opened" %in% names(raw)) suppressWarnings(as.integer(raw$year_opened)) else NA_integer_,
    tom_code = if ("tom_code" %in% names(raw)) suppressWarnings(as.integer(raw$tom_code)) else NA_integer_)
}
foicu <- bind_rows(foicu_each) |> filter(!is.na(cu_number)) |> distinct(cu_number, qidx, .keep_all = TRUE) |> arrange(cu_number, qidx)
rm(foicu_each)
foicu_vs_cr <- foicu |> filter(cu_type_foicu %in% UNIVERSE$charter_types) |> count(qidx, name = "foicu_types_1_2") |>
  left_join(foicu |> filter(cu_type_foicu == 3) |> count(qidx, name = "foicu_type_3"), by = "qidx") |>
  inner_join(cr |> count(qidx, name = "cr"), by = "qidx") |>
  mutate(quarter = quarter_label(qidx), difference = foicu_types_1_2 - cr)
review("R04-07", "FOICU vs cr: credit unions of type 1 and 2 (fourth quarters and the last)",
       foicu_vs_cr |> filter(quarter_number(qidx) == 4 | qidx == max(qidx)) |> select(quarter, foicu_types_1_2, cr, difference, foicu_type_3),
       "difference 0, or a handful, in every quarter; type 3 (privately insured, out of the universe) falling slowly, to 86 at 2026Q1 (v1)", n = 30)
check(all(abs(foicu_vs_cr$difference) <= 0.005 * foicu_vs_cr$cr), "L4-ST-05",
      "FOICU and cr agree on the number of type 1 and 2 credit unions in every quarter (within 0.5%)",
      max(abs(foicu_vs_cr$difference)), "<= 0.5%", soft = TRUE)
if ("cu_type_foicu" %in% names(sites)) sites <- sites |> select(-cu_type_foicu)
sites <- sites |> left_join(foicu |> select(cu_number, qidx, cu_type_foicu), by = c("cu_number", "qidx"))
TOM_CODES <- read_text_file(file.path(CODE_DIR, "tom_codes.csv")) |> mutate(code = as.integer(code), occupational = as.logical(occupational))
register_input(file.path(CODE_DIR, "tom_codes.csv"), "study file (meanings from two industry guides; to confirm)", how = "study file")
foicu <- foicu |>
  select(-any_of(c("tom_group", "in_cr"))) |>
  left_join(TOM_CODES |> select(tom_code = code, tom_group = group), by = "tom_code") |>
  left_join(cr |> select(cu_number, qidx) |> mutate(in_cr = TRUE), by = c("cu_number", "qidx")) |>
  mutate(in_cr = coalesce(in_cr, FALSE),
         tom_group = ifelse(is.na(tom_code), NA_character_, coalesce(tom_group, "code not in tom_codes.csv")))
LAST_FOICU_Q <- max(foicu$qidx[foicu$in_cr])                  # the last FOICU quarter that has universe credit unions
tom_last <- foicu |> filter(qidx == LAST_FOICU_Q, in_cr) |>
  left_join(cr |> filter(qidx == LAST_FOICU_Q) |> select(cu_number, rural), by = "cu_number") |>
  group_by(tom_code, tom_group) |>
  summarise(credit_unions = n(), rural = sum(rural == 1, na.rm = TRUE), .groups = "drop") |>
  left_join(TOM_CODES |> select(tom_code = code, label, confirmed), by = "tom_code") |>
  select(tom_code, label, tom_group, credit_unions, rural, confirmed) |> arrange(tom_code)
review("R04-17", paste("TOM codes (type of field of membership) of universe credit unions in the last FOICU quarter,", quarter_label(LAST_FOICU_Q)), tom_last,
       paste("most federal credit unions community (0, 66, 77) or occupational (single or multiple common bond); 99 = a state charter (its field is not coded by NCUA:",
             "most type 2 credit unions); rural credit unions mostly community charters; every code has a label from tom_codes.csv -- a line 'code not in tom_codes.csv'",
             "needs a row there. The labels come from two industry guides, not from NCUA: if they are right, set confirmed to TRUE in tom_codes.csv"), n = 50)
check(all(!foicu$tom_group[foicu$qidx == LAST_FOICU_Q & foicu$in_cr] %in% "code not in tom_codes.csv"), "L2-ST-10",
      "every TOM code in the last FOICU quarter has a row in tom_codes.csv",
      paste(unique(foicu$tom_code[foicu$qidx == LAST_FOICU_Q & foicu$tom_group %in% "code not in tom_codes.csv"]), collapse = ", "), soft = TRUE)
tom_by_cu <- foicu |> filter(in_cr, !is.na(tom_code)) |> group_by(cu_number) |>
  summarise(tom_code_first = first(tom_code), tom_code_last = last(tom_code), tom_group_last = last(tom_group),
            tom_changed = n_distinct(tom_code) > 1, .groups = "drop")
cu <- cu |> select(-any_of(c("tom_code_first", "tom_code_last", "tom_group_last", "tom_changed"))) |> left_join(tom_by_cu, by = "cu_number")
cat("  credit unions in cu with a TOM code:", fmt(sum(!is.na(cu$tom_code_last))), "of", fmt(nrow(cu)),
    "| FOICU quarters read:", n_distinct(foicu$qidx), "from", quarter_label(min(foicu$qidx)), "\n")   ## LOOK

## M3.10  Locate every site ------------------------------------------------------------------
## WHAT: each site is placed at the centre of its ZIP (Census ZCTA gazetteer);
## a site whose ZIP has no centre (PO-box ZIPs) at its county's internal point.
block("M3.10", "Locate every site")
zcta_gazetteer_zip <- download_file("https://www2.census.gov/geo/docs/maps-data/data/gazetteer/2023_Gazetteer/2023_Gaz_zcta_national.zip",
                                    file.path(CACHE_DIR, "2023_Gaz_zcta_national.zip"))
zcta_gazetteer_txt <- file.path(CACHE_DIR, "2023_Gaz_zcta_national.txt")
if (!file.exists(zcta_gazetteer_txt)) unzip(zcta_gazetteer_zip, exdir = CACHE_DIR)
zip_centroids <- read_text_file(zcta_gazetteer_txt) |> clean_names() |>
  transmute(zip5 = geoid, lon_zip = as.numeric(intptlong), lat_zip = as.numeric(intptlat))
cat("  ZIP centres available:", fmt(nrow(zip_centroids)), "\n")                                  ## LOOK -- about 33,800
sites <- sites |>
  left_join(zip_centroids, by = "zip5") |>
  left_join(county_series |> select(fips, lon_county = lon, lat_county = lat), by = "fips") |>
  mutate(lon = coalesce(lon_zip, lon_county), lat = coalesce(lat_zip, lat_county),
         loc_source = case_when(!is.na(lon_zip)    ~ "ZIP centre",
                                !is.na(lon_county) ~ "county internal point (ZIP has no centre)",
                                TRUE               ~ "not located")) |>
  select(-lon_zip, -lat_zip, -lon_county, -lat_county) |>
  arrange(cu_number, site_id, qidx)
review("R04-08", "How the domestic site-quarters were located",
       sites |> filter(!foreign, !island_area) |> count(loc_source) |> mutate(pct = round(100 * n / sum(n), 3)),
       "over 99% at a ZIP centre; the rest at the county's internal point; 'not located' only for the unmatched")

## M3.11  ATM Locations: which offices have an ATM ---------------------------------------
## WHAT: each quarterly NCUA ZIP has a second site table, "ATM Locations.txt"
## (atm_YYYYQn.txt here, 2012Q4 on). It lists every SITE with an ATM: offices
## with an ATM on the premises (the same CU_NUMBER and SiteId as in the branch
## file) and ATM sites that are not offices (SiteTypeName "Other": standalone
## ATMs). One row is one LOCATION, not one machine. NCUA does not require every
## ATM to be reported (Form 4501A instructions) and shared-network ATMs are not
## there, so ATM counts are a floor.
## has_atm (in sites): TRUE if the office is in the same quarter's ATM file.
## A quarter without an ATM file uses the branch file's own ATM flag (newer
## files carry one); before 2012Q4 has_atm is empty. In the public files
## checked on 8 Dec 2026 (2024Q2 and 2026Q1) the two agree on every office.
## atm_only marks an office whose ONLY public function is an ATM (no member
## services, no drive-through, no shared branching) and no_public_function an
## office with none of the four (a back office). Both stay offices here, as
## NCUA files them; both need the newer flags, so they are empty before.
## CHECK: the per-file table; what the files list; flag and file agree (M3.14).
block("M3.11", "ATM Locations: which offices have an ATM")
atm_files <- sort(list.files(BRANCH_DIR, pattern = "^atm_[0-9]{4}Q[1-4]\\.txt$", full.names = TRUE))
atm_rows <- data.frame(cu_number = integer(), site_id = integer(), qidx = integer(), site_type = character(), site_function = character(),
                       city = character(), state = character(), zip5 = character(), county_name = character(), country = character())
atm_file_report <- data.frame()
for (atm_file in atm_files) {
  register_input(atm_file, "https://ncua.gov/analysis/credit-union-corporate-call-report-data", how = "01b_get_raw_files.R")
  file_quarter <- label_to_index(sub("^atm_(.*)\\.txt$", "\\1", basename(atm_file)))
  raw <- read_text_file(atm_file, latin1 = TRUE, fill = TRUE) |> clean_names()
  missing_columns <- setdiff(c("cu_number", "siteid", "physicaladdressstatecode", "physicaladdresspostalcode"), names(raw))
  if (nrow(raw) == 0 || length(missing_columns) > 0) {                       # a file that cannot be used is reported, not fatal
    atm_file_report <- rbind(atm_file_report, data.frame(file = basename(atm_file), rows = nrow(raw), county_column = NA,
      date_agrees_pct = NA, status = paste("SKIPPED:", if (nrow(raw) == 0) "empty" else paste("no", paste(missing_columns, collapse = ", ")))))
    next
  }
  county_candidates <- names(raw)[startsWith(names(raw), "physicaladdresscountyname")]
  county_column <- county_candidates[order(nchar(county_candidates))][1]
  date_text  <- sub(" .*$", "", if ("cycle_date" %in% names(raw)) raw$cycle_date else NA_character_)
  cycle_date <- as.Date(date_text, "%m/%d/%Y")
  cycle_date[is.na(cycle_date)] <- as.Date(date_text[is.na(cycle_date)], "%Y-%m-%d")
  cycle_quarter <- quarter_index(format(cycle_date, "%Y"), (as.integer(format(cycle_date, "%m")) - 1L) %/% 3L + 1L)
  postal <- trimws(raw$physicaladdresspostalcode)
  atm_rows <- rbind(atm_rows, data.frame(
    cu_number     = as.integer(raw$cu_number),
    site_id       = as.integer(raw$siteid),
    qidx          = file_quarter,
    site_type     = if ("sitetypename" %in% names(raw)) trimws(raw$sitetypename) else NA_character_,
    site_function = if ("sitefunctionname" %in% names(raw)) trimws(raw$sitefunctionname) else NA_character_,
    city          = if ("physicaladdresscity" %in% names(raw)) raw$physicaladdresscity else NA_character_,
    state         = toupper(trimws(raw$physicaladdressstatecode)),
    zip5          = ifelse(grepl("^[0-9]{5}", postal), substr(postal, 1, 5), NA_character_),
    county_name   = if (!is.na(county_column)) trimws(raw[[county_column]]) else NA_character_,
    country       = if ("physicaladdresscountry" %in% names(raw)) trimws(raw$physicaladdresscountry) else "United States"))
  atm_file_report <- rbind(atm_file_report, data.frame(file = basename(atm_file), rows = nrow(raw), county_column = county_column,
    date_agrees_pct = round(100 * mean(cycle_quarter == file_quarter, na.rm = TRUE), 1), status = "read"))
}
review("R04-09", "The ATM files: rows, the county column, cycle dates agreeing with the file name (%), status", atm_file_report,
       "one file a quarter from 2012Q4 to the last, every one 'read' (none SKIPPED); rows changing slowly, no quarter far from its neighbours (17,588 in the public 2026Q1 file); date_agrees_pct 100", n = 80)
look(atm_rows |> count(site_function, site_type), "what the ATM files list (want every function 'ATM'; Other = a standalone ATM)")   ## LOOK
check(all(toupper(atm_rows$site_function) %in% c("ATM", NA)), "L2-ST-09", "every row of the ATM files is an ATM (SiteFunctionName)",
      paste(setdiff(unique(atm_rows$site_function), c("ATM", NA)), collapse = ", "), "only ATM", soft = TRUE)
atm_rows <- atm_rows |> select(-site_function)
duplicate_atms <- atm_rows |> count(cu_number, site_id, qidx) |> filter(n > 1)
look(duplicate_atms, "the same ATM site listed twice in one quarter (dropped to one row)")      ## LOOK
atm_rows <- atm_rows |> distinct(cu_number, site_id, qidx, .keep_all = TRUE)
ATM_QUARTERS <- sort(unique(atm_rows$qidx))
cat("  ATM files read for", length(ATM_QUARTERS), "quarters |", fmt(nrow(atm_rows)), "ATM site-quarters\n")   ## LOOK
atm_link <- atm_rows |> distinct(cu_number, site_id, qidx) |> mutate(in_atm_file = TRUE)
sites <- sites |>
  select(-any_of(c("has_atm", "atm_only", "no_public_function"))) |>          # a re-run of this block starts afresh
  left_join(atm_link, by = c("cu_number", "site_id", "qidx")) |>
  mutate(in_atm_file        = coalesce(in_atm_file, FALSE),
         has_atm            = case_when(qidx %in% ATM_QUARTERS ~ in_atm_file,   # the quarter's ATM file
                                        !is.na(atm_flag)       ~ atm_flag,      # else the branch file's own flag
                                        TRUE                   ~ NA),           # else unknown (before 2012Q4)
         atm_only           = has_atm & !member_services & !drive_thru & !shared_branch,
         no_public_function = !has_atm & !member_services & !drive_thru & !shared_branch)
flag_agreement <- sites |>                                                    # quarter by quarter, so one damaged file shows
  filter(qidx %in% ATM_QUARTERS, !is.na(atm_flag)) |>
  group_by(qidx) |>
  summarise(office_quarters = n(), agree_pct = 100 * mean(atm_flag == in_atm_file), .groups = "drop")
flag_agreement_pct <- if (nrow(flag_agreement) > 0) round(min(flag_agreement$agree_pct), 2) else NA
cat("  quarters with both an ATM file and the branch-file ATM flag:", nrow(flag_agreement), "| they agree on",
    if (is.na(flag_agreement_pct)) "-" else paste0(flag_agreement_pct, "% of offices in the worst quarter"), "(want 100)\n")   ## LOOK
sites <- sites |> select(-in_atm_file)
ref_atm_rows <- atm_rows |> filter(qidx == REF_Q)
check_expected("atm_file_rows_2026Q1", if (REF_Q %in% ATM_QUARTERS) nrow(ref_atm_rows) else NA, "L5-ST-08")
check_expected("atm_rows_at_offices_2026Q1", if (REF_Q %in% ATM_QUARTERS) sum(paste(ref_atm_rows$cu_number, ref_atm_rows$site_id) %in%
               paste(sites$cu_number, sites$site_id)[sites$qidx == REF_Q]) else NA, "L5-ST-09")
atm_by_quarter <- sites |>
  group_by(qidx) |>
  summarise(offices = n(), offices_with_atm = sum(has_atm), atm_only = sum(atm_only), no_public_function = sum(no_public_function), .groups = "drop") |>
  left_join(atm_rows |> count(qidx, name = "atm_file_rows"), by = "qidx") |>
  mutate(quarter = quarter_label(qidx),
         atm_rows_not_offices = atm_file_rows - offices_with_atm,
         has_atm_from = case_when(qidx %in% ATM_QUARTERS ~ "ATM file", !is.na(offices_with_atm) ~ "branch-file flag", TRUE ~ "nothing (empty)"))
review("R04-10", "Offices with an ATM by quarter, and the ATM sites that are not offices (every charter type)",
       atm_by_quarter |> filter(quarter_number(qidx) == 4 | qidx == max(qidx)) |>
         select(quarter, offices, offices_with_atm, atm_file_rows, atm_rows_not_offices, atm_only, no_public_function, has_atm_from),
       "about 70-75% of offices with an ATM (16,606 of 22,829 in the public 2026Q1 file); ATM sites that are not offices: 982 in the public 2026Q1 file, and no quarter far from its neighbours; atm_only and no_public_function only where the flags exist (182 and 1,866 in 2026Q1); empty before 2012Q4", n = 30)

## M3.12  in_cr, then count offices by county and quarter --------------------------------------
## WHAT: in_cr is decided QUARTER BY QUARTER: a site counts in a quarter only
## if its credit union has a row in cr that quarter. est_cu marks credit unions
## with $1m or more that quarter (used only to compare with v1, whose panel
## was $1m and over). offices_q counts in_cr offices in known counties;
## offices_with_atm is the part of them with an ATM on site (empty before 2012Q4).
block("M3.12", "in_cr and the county office counts")
if ("in_cr" %in% names(sites)) sites <- sites |> select(-in_cr, -est_cu)
sites <- sites |>
  left_join(cr |> select(cu_number, qidx, est_cu = est_sample) |> mutate(in_cr = TRUE), by = c("cu_number", "qidx")) |>
  mutate(in_cr = coalesce(in_cr, FALSE), est_cu = coalesce(est_cu, FALSE))
latest_names <- sites |> filter(!is.na(cu_name), cu_name != "") |> arrange(cu_number, qidx) |>
  group_by(cu_number) |> summarise(cu_name = last(cu_name), .groups = "drop")
if ("cu_name" %in% names(cu)) cu <- cu |> select(-cu_name)
cu <- cu |> left_join(latest_names, by = "cu_number")
cat("  credit unions in cu with a name from the branch files:", fmt(sum(!is.na(cu$cu_name))), "of", fmt(nrow(cu)), "\n")   ## LOOK
offices_q <- sites |>
  filter(in_cr, !foreign, !island_area, !is.na(fips), !is.na(rural_site)) |>
  group_by(fips, qidx) |>
  summarise(offices = n(), hqs = sum(main_office), branches = sum(!main_office), cus = n_distinct(cu_number),
            offices_with_atm = sum(has_atm), .groups = "drop") |>
  left_join(county_series |> select(fips, rural24, scope), by = "fips") |>
  mutate(rural24 = if_else(substr(fips, 1, 2) == CONNECTICUT_FIPS & is.na(rural24), 0L, rural24)) |>
  arrange(fips, qidx) |>
  as.data.frame()
cat("  offices_q:", fmt(nrow(offices_q)), "county-quarters\n")                                   ## LOOK
review("R04-11", "Offices of universe credit unions (every size) by rural flag, at the first access quarter and the last",
       offices_q |> filter(qidx %in% c(label_to_index(ACCESS_FIRST_QUARTER), LAST_QUARTER)) |>
         group_by(quarter = quarter_label(qidx), rural24) |>
         summarise(counties = n(), offices = sum(offices), hqs = sum(hqs), branches = sum(branches),
                   offices_with_atm = sum(offices_with_atm), .groups = "drop"),
       "v1 RQ9 (credit unions of $1m or more): 20,801 offices in 2013Q1 and 22,233 in 2026Q1, of which rural 1,770 and 1,933 (454 headquarters and 1,479 branches); every size is a little more; in v1, 796 of the 1,556 rural counties had an office of a $1m+ credit union at 2026Q1 (760 had none)")
review("R04-12", "Offices and credit unions per county at the last quarter (numbers_summary, counties with an office)",
       numbers_summary(offices_q |> filter(qidx == LAST_QUARTER), c("offices", "hqs", "branches", "cus", "offices_with_atm"), by = "rural24"),
       "rural counties with an office: median 1-2 offices and 1 credit union; urban: a long right tail (the largest metro counties have a few hundred offices); no negative counts; headquarters never more than credit unions")
review("R04-13", "Offices of universe credit unions per state at the last quarter",
       sites |> filter(qidx == LAST_QUARTER, in_cr, !foreign, !island_area, !is.na(rural_site)) |>
         group_by(state) |> summarise(offices = n(), rural_offices = sum(rural_site == 1), credit_unions = n_distinct(cu_number), .groups = "drop"),
       "every state, DC and Puerto Rico present; the big states (California, Texas, Michigan, Pennsylvania, New York, Ohio, ...) lead; no rural offices in Connecticut, DC, New Jersey or Rhode Island", n = 60)

## M3.13  Place every ATM location; ATM counts by county ------------------------------------
## WHAT: an ATM AT AN OFFICE takes the office's county, rural flag and point,
## so the office and ATM tables can never disagree about where it is. An ATM
## location that is NOT an office is placed from its own address with the
## office steps, in the same order: county name through the Stata crosswalk
## (as M3.3), the Connecticut short names (M3.4), the independent-city ZIP rule
## (M3.5), the same site's nearest quarter (M3.6), the ZIP when its counties
## agree on rural (M3.7); then the rural flags (M3.8) and the ZIP centre (M3.10).
## in_cr and the FOICU charter type are attached as for the offices. atms_q
## counts, by county and quarter, the ATM locations of universe credit unions
## (in_cr) in known counties -- the same filter as offices_q.
## CHECK: the kinds, how the others were placed, the counts; then M3.14.
block("M3.13", "Place every ATM location; ATM counts by county")
office_places <- sites |>
  transmute(cu_number, site_id, qidx, at_office = TRUE, main_office, foreign, island_area, fips, fips_source = "the office's county",
            rural_site, rural_site_13, scope_site, lon, lat, loc_source)
atms_at_offices <- atm_rows |> inner_join(office_places, by = c("cu_number", "site_id", "qidx"))
atms_elsewhere  <- atm_rows |>
  anti_join(office_places, by = c("cu_number", "site_id", "qidx")) |>
  mutate(at_office   = FALSE,
         main_office = FALSE,
         foreign     = !is.na(country) & country != "" & toupper(country) != "UNITED STATES",
         island_area = state %in% ISLAND_AREAS_POSTAL,
         ckey        = county_name_key(county_name),
         can_match   = !foreign & !island_area & !is.na(ckey),
         fips        = NA_character_,
         fips_source = NA_character_)
for (level_number in sort(unique(lookup$level))) {                           # as M3.3
  one_level <- lookup |> filter(level == level_number) |> select(state, ckey = key, fips_found = fips)
  atms_elsewhere <- atms_elsewhere |>
    left_join(one_level, by = c("state", "ckey")) |>
    mutate(newly_matched = is.na(fips) & can_match & !is.na(fips_found),
           fips_source   = if_else(newly_matched, paste("crosswalk spelling", level_number), fips_source),
           fips          = if_else(newly_matched, fips_found, fips)) |>
    select(-fips_found, -newly_matched)
}
atms_elsewhere <- atms_elsewhere |>                                          # as M3.4
  left_join(ct_lookup, by = "ckey") |>
  mutate(newly_matched = is.na(fips) & state %in% "CT" & !is.na(fips_ct),
         fips_source   = if_else(newly_matched, "Connecticut planning region", fips_source),
         fips          = if_else(newly_matched, fips_ct, fips)) |>
  select(-fips_ct, -newly_matched)
atm_twin_moves <- atms_elsewhere |>                                          # as M3.5
  filter(fips %in% twins$fips_county, !is.na(zip5)) |>
  select(cu_number, site_id, qidx, fips, zip5) |>
  inner_join(twins |> select(fips = fips_county, fips_city), by = "fips") |>
  filter(paste(zip5, fips_city) %in% paste(zip_county$zip5, zip_county$fips_zip),
         !paste(zip5, fips) %in% paste(zip_county$zip5, zip_county$fips_zip))
atms_elsewhere <- atms_elsewhere |>
  left_join(atm_twin_moves |> select(cu_number, site_id, qidx, fips_city), by = c("cu_number", "site_id", "qidx")) |>
  mutate(fips_source = if_else(!is.na(fips_city), "independent city by ZIP", fips_source),
         fips        = if_else(!is.na(fips_city), fips_city, fips)) |>
  select(-fips_city) |>
  arrange(cu_number, site_id, qidx) |>                                       # as M3.6
  mutate(fips_before_carry = fips) |>
  group_by(cu_number, site_id) |>
  tidyr::fill(fips, .direction = "downup") |>
  ungroup() |>
  mutate(carried     = is.na(fips_before_carry) & !is.na(fips) & can_match,
         fips        = if_else(is.na(fips_before_carry) & !can_match, NA_character_, fips),
         fips_source = if_else(carried, "carried from the same site's nearest quarter", fips_source)) |>
  select(-fips_before_carry, -carried) |>
  left_join(zip_unambiguous, by = "zip5") |>                                 # as M3.7
  mutate(newly_matched = is.na(fips) & can_match & !is.na(fips_zip),
         fips_source   = if_else(newly_matched, "ZIP (every county of the ZIP has the same rural flag)", fips_source),
         fips          = if_else(newly_matched, fips_zip, fips)) |>
  select(-fips_zip, -newly_matched) |>
  mutate(fips = fold_alaska(fix_old_fips(fips))) |>                          # as M3.8
  left_join(county_series |> select(fips, rural_site = rural24, rural_site_13 = rural13, scope_site = scope), by = "fips") |>
  mutate(is_connecticut = state %in% "CT",
         rural_site     = if_else(is_connecticut & is.na(rural_site) & !is.na(fips), 0L, rural_site),
         rural_site_13  = if_else(is_connecticut & is.na(rural_site_13) & !is.na(fips), 0L, rural_site_13),
         scope_site     = if_else(is_connecticut & is.na(scope_site) & !is.na(fips), "state_or_dc", scope_site)) |>
  left_join(zip_centroids, by = "zip5") |>                                   # as M3.10
  left_join(county_series |> select(fips, lon_county = lon, lat_county = lat), by = "fips") |>
  mutate(lon = coalesce(lon_zip, lon_county), lat = coalesce(lat_zip, lat_county),
         loc_source = case_when(!is.na(lon_zip)    ~ "ZIP centre",
                                !is.na(lon_county) ~ "county internal point (ZIP has no centre)",
                                TRUE               ~ "not located")) |>
  select(-lon_zip, -lat_zip, -lon_county, -lat_county, -is_connecticut, -ckey, -can_match)
atms <- bind_rows(atms_at_offices, atms_elsewhere) |>
  left_join(cr |> select(cu_number, qidx, est_cu = est_sample) |> mutate(in_cr = TRUE), by = c("cu_number", "qidx")) |>
  mutate(in_cr = coalesce(in_cr, FALSE), est_cu = coalesce(est_cu, FALSE)) |>
  left_join(foicu |> select(cu_number, qidx, cu_type_foicu), by = c("cu_number", "qidx")) |>
  mutate(atm_kind = case_when(at_office & main_office         ~ "at the headquarters",
                              at_office                       ~ "at a branch",
                              tolower(site_type) %in% "other" ~ "standalone ATM (site type Other)",
                              TRUE                            ~ "site not among the quarter's offices")) |>
  select(-main_office) |>
  arrange(cu_number, site_id, qidx) |>
  as.data.frame()
LAST_ATM_QUARTER <- if (length(ATM_QUARTERS) > 0) max(ATM_QUARTERS) else NA
review("R04-14", "ATM locations in the last ATM quarter, by kind (in_cr = counted)",
       atms |> filter(qidx %in% LAST_ATM_QUARTER) |> count(atm_kind, in_cr),
       "most at a branch, then at the headquarters; standalone ATMs and sites missing from the branch file together about 5-6% of the counted rows (982 of 17,588 in the public 2026Q1 file); the not-counted rows (in_cr FALSE) belong to type-3 credit unions (or, rarely, to a credit union missing from cr that quarter)")
look(atms |> filter(!at_office, !foreign, !island_area) |> count(fips_source), "how the ATM locations that are not offices were placed (every quarter)")   ## LOOK
atms_q <- atms |>
  filter(in_cr, !foreign, !island_area, !is.na(fips), !is.na(rural_site)) |>
  group_by(fips, qidx) |>
  summarise(atm_locations = n(), atms_at_offices = sum(at_office), atms_not_at_office = sum(!at_office),
            cus_with_atm = n_distinct(cu_number), .groups = "drop") |>
  left_join(county_series |> select(fips, rural24, scope), by = "fips") |>
  mutate(rural24 = if_else(substr(fips, 1, 2) == CONNECTICUT_FIPS & is.na(rural24), 0L, rural24)) |>
  arrange(fips, qidx) |>
  as.data.frame()
cat("  atms:", fmt(nrow(atms)), "ATM site-quarters | atms_q:", fmt(nrow(atms_q)), "county-quarters\n")   ## LOOK
review("R04-15", "ATM locations of universe credit unions (every size) by rural flag",
       atms_q |> filter(qidx %in% c(label_to_index(ACCESS_FIRST_QUARTER), LAST_QUARTER)) |>
         group_by(quarter = quarter_label(qidx), rural24) |>
         summarise(counties = n(), atm_locations = sum(atm_locations), at_offices = sum(atms_at_offices),
                   not_at_office = sum(atms_not_at_office), .groups = "drop"),
       "at_offices + not_at_office = atm_locations; at_offices about three quarters of the offices in the same group (R04-11); standalone ATMs a few percent")
atm_but_no_office <- atms_q |> filter(qidx == LAST_QUARTER) |> anti_join(offices_q |> filter(qidx == LAST_QUARTER), by = "fips")
cat("  counties with a credit union ATM but no credit union office at", quarter_label(LAST_QUARTER), ":", nrow(atm_but_no_office),
    "(rural:", sum(atm_but_no_office$rural24 %in% 1), ")\n")                                     ## LOOK
review("R04-16", "Offices of universe credit unions at the last quarter: with an ATM, only an ATM, no public function",
       sites |> filter(qidx == LAST_QUARTER, in_cr, !foreign, !island_area, !is.na(rural_site)) |>
         group_by(rural_site) |>
         summarise(offices = n(), with_an_atm = sum(has_atm), only_an_atm = sum(atm_only), no_public_function = sum(no_public_function), .groups = "drop"),
       "with_an_atm about 70-75% of offices; only_an_atm under 1% and no_public_function about 8% (they still count as offices: question 4 of 8 Dec); empty if the last branch file has no flags")

## M3.14  CHECKS -------------------------------------------------------------------------------
block("M3.14", "Checks on sites, offices_q, atms and atms_q")
check(nrow(sites |> count(cu_number, site_id, qidx) |> filter(n > 1)) == 0, "L2-ST-02", "one row per site per quarter")
check(n_distinct(sites$qidx) == length(branch_files), "L2-ST-03", "one distinct quarter per input file", n_distinct(sites$qidx), length(branch_files))
check(all(nchar(sites$fips[!is.na(sites$fips)]) == 5), "L2-ST-04", "every matched fips has five characters")
hq_count <- sites |> filter(in_cr) |> group_by(cu_number, qidx) |> summarise(hqs = sum(main_office), .groups = "drop")
check(mean(hq_count$hqs == 1) > 0.99, "L3-ST-01", "exactly one MainOffice per credit union per quarter (% of credit-union-quarters)",
      round(100 * mean(hq_count$hqs == 1), 2), "> 99", soft = TRUE)
domestic <- sites |> filter(!foreign, !island_area)
check(100 * mean(is.na(domestic$rural_site)) < 1, "L3-ST-02", "under 1% of domestic site-quarters are unmatched (%)",
      round(100 * mean(is.na(domestic$rural_site)), 3), "< 1")
check(mean(sites$in_cr) > 0.9, "L3-ST-03", "over 90% of site-quarters belong to a credit union in cr that quarter (%)", round(100 * mean(sites$in_cr), 1), "> 90")
check(100 * mean(domestic$loc_source == "ZIP centre") > 95, "L3-ST-04", "over 95% of domestic site-quarters located by ZIP centre (%)",
      round(100 * mean(domestic$loc_source == "ZIP centre"), 1), "> 95")
type3_counted <- sites |> filter(in_cr, !is.na(cu_type_foicu), !cu_type_foicu %in% UNIVERSE$charter_types)
look(type3_counted |> distinct(cu_number, qidx, cu_type_foicu) |> mutate(quarter = quarter_label(qidx)),
     "counted (in_cr) sites whose FOICU charter type that quarter is outside the universe (want none)")   ## LOOK
check(nrow(type3_counted) == 0, "L4-ST-04", "THE TYPE-3 LOCK: no counted site belongs to a type-3 institution per the same quarter's FOICU",
      n_distinct(type3_counted$cu_number), 0)
assert_sites_universe(sites, cr, "04_sites.R")
tracking <- sites |> filter(main_office, in_cr) |> group_by(qidx) |> summarise(hqs = n_distinct(cu_number), .groups = "drop") |>
  inner_join(cr |> count(qidx, name = "cus"), by = "qidx") |> mutate(ratio = hqs / cus)
check(all(tracking$ratio > 0.95 & tracking$ratio <= 1.0001), "L4-ST-01", "a headquarters site exists for at least 95% of the credit unions in cr, every quarter",
      round(min(tracking$ratio), 3), "> 0.95", soft = TRUE)
site_life <- sites |>
  filter(!foreign, !island_area, !is.na(rural_site)) |>
  arrange(cu_number, site_id, qidx) |>
  group_by(cu_number, site_id) |>
  summarise(first_seen = min(qidx), last_seen = max(qidx), rural_first = first(rural_site), rural_last = last(rural_site), .groups = "drop")
SITES_START <- min(site_life$first_seen)
SITES_END   <- max(site_life$last_seen)
site_life <- site_life |> mutate(opened = first_seen > SITES_START, closed = last_seen < SITES_END, crossed = rural_first != rural_last)
for (r in c(0, 1)) {          # bookkeeping identity per segment (NOT a count of real openings: site ids are reused)
  at_start   <- sites |> filter(!foreign, !island_area, rural_site == r, qidx == SITES_START) |> nrow()
  at_end     <- sites |> filter(!foreign, !island_area, rural_site == r, qidx == SITES_END) |> nrow()
  openings   <- site_life |> filter( opened, !closed, rural_last  == r) |> nrow()
  closings   <- site_life |> filter(!opened,  closed, rural_first == r) |> nrow()
  arrivals   <- site_life |> filter(!opened, !closed, crossed, rural_last  == r) |> nrow()
  departures <- site_life |> filter(!opened, !closed, crossed, rural_first == r) |> nrow()
  check(at_end - at_start == openings - closings + arrivals - departures, paste0("L4-ST-0", r + 2),
        paste0("site flow identity closes for ", if (r == 1) "rural" else "non-rural", " sites (bookkeeping only)"),
        sprintf("%d = %d - %d + %d - %d", at_end - at_start, openings, closings, arrivals, departures))
}
## v1 (RQ9) counted the offices of credit unions with $1m or more: the same here, for comparison
for (QUARTER_TAG in c(ACCESS_FIRST_QUARTER, REFERENCE_QUARTER)) {
  est_sites <- sites |> filter(qidx == label_to_index(QUARTER_TAG), in_cr, est_cu, !foreign, !island_area, !is.na(rural_site))
  rural_est <- est_sites |> filter(rural_site == 1)
  check_expected(paste0("offices_est_", QUARTER_TAG),          nrow(est_sites),                  paste0("L5-ST-", QUARTER_TAG, "-1"))
  check_expected(paste0("rural_offices_est_", QUARTER_TAG),    nrow(rural_est),                  paste0("L5-ST-", QUARTER_TAG, "-2"))
  check_expected(paste0("rural_hq_offices_est_", QUARTER_TAG), sum(rural_est$main_office),       paste0("L5-ST-", QUARTER_TAG, "-3"))
  check_expected(paste0("rural_branches_est_", QUARTER_TAG),   sum(!rural_est$main_office),      paste0("L5-ST-", QUARTER_TAG, "-4"))
  check_expected(paste0("rural_counties_with_office_est_", QUARTER_TAG), n_distinct(rural_est$fips), paste0("L5-ST-", QUARTER_TAG, "-5"))
}
unplaced_ref <- sites |> filter(qidx == REF_Q, in_cr, est_cu, !foreign, !island_area, is.na(rural_site)) |> nrow()
check_expected("offices_unplaced_2026Q1", unplaced_ref, "L5-ST-06")
check_section("ATMs (kept for questions; never counted as offices)")
atm_quarters_missing <- setdiff(label_to_index(ATM_FIRST_QUARTER):LAST_QUARTER, ATM_QUARTERS)
check(length(atm_quarters_missing) == 0, "L1-ST-05",
      "an ATM Locations file was read for every quarter from 2012Q4 to the panel's last quarter (only the ATM columns need them)",
      if (length(atm_quarters_missing) > 0) paste(quarter_label(head(atm_quarters_missing, 6)), collapse = " ") else 0, 0, soft = TRUE)
atm_dates <- atm_file_report$date_agrees_pct[atm_file_report$status == "read"]
check(length(atm_dates) == 0 || all(atm_dates >= 99), "L2-ST-07", "in every ATM file, at least 99% of cycle dates fall in the quarter of the file name",
      if (length(atm_dates) > 0) min(atm_dates) else "no ATM files", ">= 99")
check(nrow(atms |> count(cu_number, site_id, qidx) |> filter(n > 1)) == 0, "L2-ST-08", "one row per ATM site per quarter")
check(is.na(flag_agreement_pct) || flag_agreement_pct >= 99, "L4-ST-06",
      "where both exist, the branch file's ATM flag and the ATM Locations file agree on which offices have an ATM (% of offices, worst quarter)",
      if (is.na(flag_agreement_pct)) "nothing to compare" else flag_agreement_pct, ">= 99", soft = TRUE)
offices_vs_atms <- offices_q |> filter(qidx %in% ATM_QUARTERS) |> select(fips, qidx, offices_with_atm) |>
  full_join(atms_q |> select(fips, qidx, atms_at_offices), by = c("fips", "qidx")) |>
  mutate(offices_with_atm = coalesce(offices_with_atm, 0L), atms_at_offices = coalesce(atms_at_offices, 0L))
check(all(offices_vs_atms$offices_with_atm == offices_vs_atms$atms_at_offices), "L4-ST-07",
      "offices with an ATM (offices_q) equal ATM locations at offices (atms_q), county by county, every ATM quarter",
      sum(offices_vs_atms$offices_with_atm != offices_vs_atms$atms_at_offices), 0)
type3_atms <- atms |> filter(in_cr, !is.na(cu_type_foicu), !cu_type_foicu %in% UNIVERSE$charter_types)
check(nrow(type3_atms) == 0, "L4-ST-08", "THE TYPE-3 LOCK on ATMs: no counted ATM belongs to a type-3 institution per the same quarter's FOICU",
      n_distinct(type3_atms$cu_number), 0)
assert_sites_universe(atms, cr, "04_sites.R, ATM locations")
domestic_atms_elsewhere <- atms |> filter(!at_office, !foreign, !island_area)
placed_pct <- if (nrow(domestic_atms_elsewhere) > 0) round(100 * mean(!is.na(domestic_atms_elsewhere$rural_site)), 2) else NA
check(is.na(placed_pct) || placed_pct > 95, "L3-ST-05", "over 95% of the domestic ATM locations that are not offices are placed in a county (%)",
      if (is.na(placed_pct)) "none" else placed_pct, "> 95", soft = TRUE)
atm_share <- atm_by_quarter |> filter(qidx %in% ATM_QUARTERS) |> mutate(share = 100 * offices_with_atm / offices)
check(nrow(atm_share) == 0 || all(atm_share$share > 40 & atm_share$share < 95), "L3-ST-06",
      "in every ATM quarter, 40-95% of offices have an ATM (public files 2024-2026: about 73-75%) (parse-failure guard)",
      if (nrow(atm_share) > 0) paste(round(range(atm_share$share), 1), collapse = " to ") else "no ATM files", "40 to 95", soft = TRUE)

## M3.15  Describe every column ------------------------------------------------------------------
block("M3.15", "Codebook lines")
SITE_MEANINGS <- c(
  cu_number = "NCUA charter number of the credit union operating the site", cu_name = "credit union name as written in the branch file that quarter",
  join_number = "NCUA join number", site_id = "NCUA site id (NCUA reuses ids: never count openings by id alone)",
  qidx = "quarter index of the branch file (from its name)", site_type = "SiteTypeName as reported. NOT the headquarters flag",
  main_office = "TRUE if MainOffice is Yes: THE headquarters flag", city = "physical address city", state = "physical address state code",
  zip5 = "physical address ZIP, first five digits (empty if not five digits)", county_name = "physical address county name as NCUA writes it",
  country = "physical address country", foreign = "TRUE if the site is outside the United States",
  island_area = "TRUE if the site is in an island area (AS, GU, MP, VI, FM, MH, PW): kept out of offices_q",
  fips = "county FIPS of the site (crosswalk name match, then the steps in fips_source); retired codes mapped; Alaska folded",
  fips_source = "how the county was found: crosswalk spelling n / Connecticut planning region / independent city by ZIP / carried / ZIP",
  rural_site = "statutory rural flag of the site's county, 2024 codes", rural_site_13 = "statutory rural flag of the site's county, 2013 codes",
  scope_site = "state_or_dc / puerto_rico / island_area of the site's county",
  cu_type_foicu = "charter type of the credit union in the FOICU file of the same quarter (the second type-3 lock)",
  lon = "longitude: ZIP centre, else county internal point", lat = "latitude: ZIP centre, else county internal point",
  loc_source = "ZIP centre / county internal point / not located",
  in_cr = "TRUE if the credit union has a row in cr that quarter. ONLY these site-quarters are counted anywhere",
  est_cu = "TRUE if the credit union had assets of $1m or more that quarter (for comparisons with v1 only)",
  atm_flag = "the branch file's own ATM flag (newer files only; empty otherwise). has_atm is the column to use",
  member_services = "branch-file flag: members can open accounts or do transactions here (newer files only)",
  drive_thru = "branch-file flag: drive-through service (newer files only)",
  shared_branch = "branch-file flag Shrd_Serv_Cntr_Net: part of a shared service centre or network (newer files only)",
  has_atm = "TRUE if the office has an ATM on site: in the same quarter's ATM Locations file (2012Q4 on), else the branch-file flag; empty before",
  atm_only = "TRUE if the office's ONLY public function is an ATM (newer files only). Still counted as an office",
  no_public_function = "TRUE if the office has none of the four public functions: a back office (newer files only). Still counted as an office")
for (column in names(SITE_MEANINGS)) describe_field("sites", column, SITE_MEANINGS[[column]], "NCUA branch files and FOICU; Census ZIP files", "M3")
OFFICE_MEANINGS <- c(fips = "county FIPS (Alaska folded)", qidx = "quarter index",
  offices = "offices of universe credit unions in the county that quarter (headquarters + branches)",
  hqs = "headquarters (MainOffice = Yes)", branches = "branches (MainOffice = No)",
  cus = "distinct universe credit unions with an office in the county that quarter",
  rural24 = "rural flag of the county (2024 codes; Connecticut 0)", scope = "state_or_dc / puerto_rico",
  offices_with_atm = "of the offices, those with an ATM on site (has_atm); empty in quarters with no ATM information")
for (column in names(OFFICE_MEANINGS)) describe_field("offices_q", column, OFFICE_MEANINGS[[column]], "sites", "M3")
ATM_MEANINGS <- c(
  cu_number = "NCUA charter number of the credit union operating the ATM",
  site_id = "NCUA site id: the office's own id when the ATM is at an office", qidx = "quarter index of the ATM file (from its name)",
  site_type = "SiteTypeName in the ATM file: Corporate Office / Branch Office / Other (Other = a standalone ATM)",
  city = "physical address city", state = "physical address state code", zip5 = "physical address ZIP, first five digits",
  county_name = "physical address county name as NCUA writes it", country = "physical address country",
  at_office = "TRUE if the site is an office of the same quarter (same cu_number and site_id in sites)",
  foreign = "TRUE if outside the United States", island_area = "TRUE if in an island area: kept out of atms_q",
  fips = "county FIPS: the office's county for an ATM at an office; else from the ATM's own address (fips_source)",
  fips_source = "the office's county / crosswalk spelling n / Connecticut planning region / independent city by ZIP / carried / ZIP",
  rural_site = "statutory rural flag of the county, 2024 codes", rural_site_13 = "statutory rural flag of the county, 2013 codes",
  scope_site = "state_or_dc / puerto_rico / island_area of the county",
  lon = "longitude: the office's point, else the ZIP centre, else the county point", lat = "latitude (see lon)",
  loc_source = "ZIP centre / county internal point / not located",
  in_cr = "TRUE if the credit union has a row in cr that quarter: only these ATMs are counted in atms_q",
  est_cu = "TRUE if the credit union had assets of $1m or more that quarter",
  cu_type_foicu = "charter type in the FOICU file of the same quarter (the type-3 lock)",
  atm_kind = "at the headquarters / at a branch / standalone ATM (site type Other) / site not among the quarter's offices")
for (column in names(ATM_MEANINGS)) describe_field("atms", column, ATM_MEANINGS[[column]], "NCUA ATM Locations files; sites; FOICU", "M3")
ATMS_Q_MEANINGS <- c(fips = "county FIPS (Alaska folded)", qidx = "quarter index (ATM quarters only: 2012Q4 on)",
  atm_locations = "ATM locations of universe credit unions in the county (one per site, not per machine; reporting is not required, so a floor)",
  atms_at_offices = "of which at an office (equals offices_with_atm in offices_q)",
  atms_not_at_office = "of which not at an office: standalone ATMs and ATM sites missing from the branch file",
  cus_with_atm = "distinct universe credit unions with an ATM location in the county",
  rural24 = "rural flag of the county (2024 codes; Connecticut 0)", scope = "state_or_dc / puerto_rico")
for (column in names(ATMS_Q_MEANINGS)) describe_field("atms_q", column, ATMS_Q_MEANINGS[[column]], "atms", "M3")
describe_field("cu", "cu_name", "the latest name the branch files give the credit union (empty if it never had a site)", "NCUA branch files", "M3")
describe_field("cu", "tom_code_first", "TOM_CODE (type of field of membership) at the credit union's first FOICU report in the universe (tom_codes.csv)", "NCUA FOICU files", "M3")
describe_field("cu", "tom_code_last", "TOM_CODE at its last FOICU report in the universe", "NCUA FOICU files", "M3")
describe_field("cu", "tom_group_last", "group of tom_code_last: community / associational / single or multiple common bond (occupational) / state charter (not coded)", "tom_codes.csv", "M3")
describe_field("cu", "tom_changed", "TRUE if its TOM code changed over its FOICU reports (for example an occupational charter that became a community charter)", "NCUA FOICU files", "M3")
FOICU_MEANINGS <- c(qidx = "quarter index of the FOICU file (from its name)", cu_number = "NCUA charter number", join_number = "NCUA join number",
  cu_type_foicu = "charter type in FOICU that quarter (1 federal, 2 federally insured state, 3 privately insured)",
  year_opened_foicu = "YEAR_OPENED in FOICU", tom_code = "TOM_CODE: type of field of membership (tom_codes.csv; empty if the file has none)",
  tom_group = "group of tom_code (tom_codes.csv): community / associational / single or multiple common bond (occupational) / state charter (not coded)",
  in_cr = "TRUE if the credit union has a row in cr that quarter (only these are in the universe; FOICU lists type 3 too)")
for (column in names(FOICU_MEANINGS)) describe_field("foicu", column, FOICU_MEANINGS[[column]], "NCUA FOICU files (FOICU.txt in the quarterly Call Report ZIPs)", "M3")

finish_script(c("sites", "offices_q", "cu", "atms", "atms_q", "ATM_QUARTERS", "foicu"))
cat("\nNext: 05_banks.R\n")
