## ============================================================================
## 05_banks.R  (module M6)  --  FDIC bank branches
## ============================================================================
## WHAT THIS SCRIPT MAKES
##   bank_branches  one row per bank branch per year (FDIC Summary of Deposits,
##                  as of 30 June), with its county, rural flags and a location
##   banks_q        one row per county per year: bank branches that count for
##                  access (headquarters + full-service branches), of which
##                  headquarters and full-service branches; banks
##   bank_flows     (Version 2.0, RQ15) one row per county per year: banks that
##                  ENTERED the county (a counted office this year, none last
##                  year) and LEFT it, new banks among the entrants (de novo),
##                  banks that disappeared among the leavers, and offices
##                  opened, closed and changed hands
##
## VERSION 2.0: every SOD year from 2000 (SOD_FIRST_YEAR in 01). Older years
## carry fewer FDIC coordinates, so more branches sit at their ZIP centre.
##
## WHICH BRANCHES COUNT FOR ACCESS
##   The ones a walk-in customer can use: the main office (BKMO = 1) and
##   full-service offices (BRSERTYP 11 brick-and-mortar, 12 retail). Every other
##   type (administrative, loan production, drive-through only, trust, ...) is
##   kept in bank_branches but flagged out of the counts. Credit unions in SOD
##   (BKCLASS "CU") are removed: credit unions come from NCUA data only.
##   office_kind names the four kinds: headquarters / full-service branch /
##   other full service (online, phone, mobile, seasonal) / limited service.
##
## ATMs
##   The Summary of Deposits has NO ATMs: the FDIC's SOD instructions say ATMs
##   are not branches and are not reported. So every bank count here is
##   already headquarters + branches, as for credit unions -- and there is no
##   bank ATM variable to keep: the FDIC files used here carry none.
##
## INPUTS   SOD files in data/raw/sod: ALL_YYYY.zip / .csv saved from FDIC
##          BankFind, or sod_YYYY.rds from 01b_get_raw_files.R (the FDIC API)
## RUN      after 04_sites.R, block by block.
## ============================================================================

start_script("05_banks")
need(c("county_series"), from = "02_counties")
need(c("LAST_QUARTER"), from = "03_callreport")

## M6.1  Read one file per year -------------------------------------------------------
## WHAT: for each year from SOD_FIRST_YEAR to the panel's last year, in this order:
##   1. a saved copy sod_YYYY.rds in SOD_DIR (made by this block, or by the API downloader);
##   2. else the hand-saved ALL_YYYY.zip / ALL_YYYY.csv -- EVERY csv inside the
##      zip is read (some years come in parts) -- then saved as 1.
## A year with neither is reported and skipped. Delete sod_YYYY.rds to force a re-read.
## CHECK: the per-year table (60,000-100,000 rows a year is normal).
block("M6.1", "Read the Summary of Deposits, one year at a time")
SOD_FIELDS <- c("YEAR", "CERT", "RSSDID", "UNINUMBR", "BRNUM", "NAMEFULL", "NAMEBR", "ADDRESBR", "CITYBR",
                "STALPBR", "ZIPBR", "STCNTYBR", "CNTYNAMB", "BRSERTYP", "BKMO", "DEPSUMBR", "BKCLASS", "INSAGNT1",
                "SIMS_LATITUDE", "SIMS_LONGITUDE", "SIMS_DESCRIPTION", "SIMS_PROJECTION")
SOD_YEARS <- SOD_FIRST_YEAR:quarter_year(LAST_QUARTER)
READ_WARNINGS <- READ_WARNINGS[0, ]
one_year_each <- list()
sod_acquired  <- data.frame()
for (sod_year in SOD_YEARS) {
  saved_copy <- file.path(SOD_DIR, paste0("sod_", sod_year, ".rds"))
  hand_saved <- list.files(SOD_DIR, pattern = paste0("^ALL_", sod_year, ".*\\.(csv|zip)$|^", sod_year, ".*\\.(csv|zip)$"),
                           full.names = TRUE, ignore.case = TRUE)[1]
  if (file.exists(saved_copy)) {
    one_year <- readRDS(saved_copy)
    how <- "saved copy (sod_YYYY.rds)"
  } else if (!is.na(hand_saved)) {
    csv_files <- hand_saved
    if (grepl("\\.zip$", hand_saved, ignore.case = TRUE)) {
      files_inside <- unzip(hand_saved, list = TRUE)$Name
      csv_inside   <- files_inside[grepl("\\.csv$", files_inside, ignore.case = TRUE)]
      scratch <- file.path(tempdir(), paste0("sod_", sod_year))
      dir.create(scratch, showWarnings = FALSE)
      unzip(hand_saved, files = csv_inside, exdir = scratch, junkpaths = TRUE)
      csv_files <- file.path(scratch, basename(csv_inside))
    }
    parts <- list()
    for (csv_file in csv_files) {
      raw <- read_text_file(csv_file, latin1 = TRUE)
      names(raw) <- toupper(trimws(names(raw)))
      for (field in setdiff(SOD_FIELDS, names(raw))) raw[[field]] <- NA_character_
      parts[[basename(csv_file)]] <- raw[, SOD_FIELDS]
    }
    one_year <- bind_rows(parts)
    one_year$YEAR[is.na(one_year$YEAR) | one_year$YEAR == ""] <- as.character(sod_year)   # a file without YEAR takes the year of its name
    saveRDS(one_year, saved_copy)
    register_input(hand_saved, "https://banks.data.fdic.gov/bankfind-suite/bulkData/bulkDataDownload", how = "saved by hand")
    how <- paste0("bulk file (", length(csv_files), " csv)")
  } else {
    sod_acquired <- rbind(sod_acquired, data.frame(year = sod_year, rows = NA, how = "MISSING: save ALL_YYYY.zip in data/raw/sod"))
    next
  }
  one_year_each[[as.character(sod_year)]] <- one_year
  sod_acquired <- rbind(sod_acquired, data.frame(year = sod_year, rows = nrow(one_year), how = how))
}
review("R05-01", "The FDIC Summary of Deposits years read", sod_acquired,
       paste("every year from", SOD_FIRST_YEAR, "to the year before the panel's last year read (L1-BK-02 needs that one); the panel's own year may say MISSING until its survey",
             "(as of 30 June) is published and saved -- it matters only for quarters from the second quarter of that year (R06-03 shows the SOD year each access period used);",
             "rows rising from about 86,000 offices in 2000 to close to 100,000 around 2009, then falling to under 80,000 in recent years"), n = 40)
look(READ_WARNINGS, "warnings from the file reader")                                            ## LOOK
check(sum(!is.na(sod_acquired$rows)) >= 5, "L1-BK-01", "at least five SOD years read", sum(!is.na(sod_acquired$rows)), ">= 5")
check(all(SOD_YEARS[SOD_YEARS < quarter_year(LAST_QUARTER)] %in% sod_acquired$year[!is.na(sod_acquired$rows)]), "L1-BK-03",
      paste("every SOD year from", SOD_FIRST_YEAR, "to the year before the panel's last year is read (bank_flows needs consecutive years)"),
      paste(setdiff(SOD_YEARS[SOD_YEARS < quarter_year(LAST_QUARTER)], sod_acquired$year[!is.na(sod_acquired$rows)]), collapse = " "), "none missing", soft = TRUE)
check((quarter_year(LAST_QUARTER) - 1) %in% sod_acquired$year[!is.na(sod_acquired$rows)], "L1-BK-02",
      "the SOD for the year before the panel's last year is present", as.character(quarter_year(LAST_QUARTER) - 1))

## M6.2  One clean branch table -----------------------------------------------------------
## WHAT: the years are stacked; FDIC column names become plain ones; numbers
## are read with their thousands commas removed. Credit unions and anything
## outside the states, DC and Puerto Rico are removed and counted.
block("M6.2", "One clean branch table")
sod_all <- bind_rows(one_year_each)
rm(one_year_each)
bank_branches <- data.frame(
  year             = as.integer(sod_all$YEAR),
  cert             = as.integer(sod_all$CERT),
  rssdid           = as.integer(sod_all$RSSDID),
  uninumbr         = as.integer(sod_all$UNINUMBR),
  brnum            = as.integer(sod_all$BRNUM),
  bank_name        = sod_all$NAMEFULL,
  branch_name      = sod_all$NAMEBR,
  address          = sod_all$ADDRESBR,
  city             = sod_all$CITYBR,
  state            = toupper(trimws(sod_all$STALPBR)),
  zip              = ifelse(grepl("^[0-9]", sod_all$ZIPBR), sprintf("%05d", suppressWarnings(as.integer(substr(gsub("[^0-9]", "", sod_all$ZIPBR), 1, 5)))), NA),
  fips             = ifelse(grepl("^[0-9]+$", trimws(sod_all$STCNTYBR)), sprintf("%05d", suppressWarnings(as.integer(sod_all$STCNTYBR))), NA),
  county_name_sod  = sod_all$CNTYNAMB,
  brsertyp         = suppressWarnings(as.integer(sod_all$BRSERTYP)),
  is_main          = suppressWarnings(as.integer(sod_all$BKMO)) %in% 1,
  deposits_k       = suppressWarnings(as.numeric(gsub(",", "", sod_all$DEPSUMBR))),
  bkclass          = sod_all$BKCLASS,
  insagnt1         = sod_all$INSAGNT1,
  lat_sims         = suppressWarnings(as.numeric(sod_all$SIMS_LATITUDE)),
  lon_sims         = suppressWarnings(as.numeric(sod_all$SIMS_LONGITUDE)),
  sims_description = sod_all$SIMS_DESCRIPTION,
  sims_projection  = sod_all$SIMS_PROJECTION)
rm(sod_all)
check(mean(!is.na(bank_branches$deposits_k)) > 0.99, "L3-BK-06", "deposits read as numbers for over 99% of rows (thousands commas removed) (%)",
      round(100 * mean(!is.na(bank_branches$deposits_k)), 2), "> 99")
removed <- bank_branches |>
  mutate(why = case_when(bkclass %in% "CU" | insagnt1 %in% "NCUA" ~ "a credit union (comes from NCUA instead)",
                         !state %in% c(state.abb, "DC", "PR")    ~ "outside the states, DC and Puerto Rico",
                         TRUE                                    ~ "kept")) |>
  count(why)
look(removed, "SOD rows kept and removed")                                                      ## LOOK
STATE_CODES <- c(state.abb, "DC")                                                 # state.abb is built into R
bank_branches <- bank_branches |>
  filter(!bkclass %in% "CU", !insagnt1 %in% "NCUA", state %in% c(STATE_CODES, "PR")) |>
  mutate(is_state_or_dc    = state %in% STATE_CODES,
         full_service      = brsertyp %in% c(11, 12),
         counted_in_access = is_main | full_service,
         office_kind       = case_when(is_main                ~ "headquarters (main office)",
                                       full_service           ~ "full-service branch",
                                       brsertyp %in% 13:16    ~ "other full service (online, phone, mobile, seasonal)",
                                       brsertyp %in% 21:30    ~ "limited-service office",
                                       TRUE                   ~ "service type not given"))
look(bank_branches |> count(brsertyp), "branch service types, all years (11 and 12 count, plus every main office)")   ## LOOK
review("R05-02", "SOD rows removed, and the kinds of office kept (latest SOD year)",
       bind_rows(removed |> transmute(table = "rows of every year", item = why, n),
                 bank_branches |> filter(year == max(year)) |> count(item = paste(office_kind, if_else(counted_in_access, "(counted)", "(not counted)"))) |>
                   mutate(table = paste("kept,", max(bank_branches$year)))) |> select(table, item, n),
       "the removed rows (if any) are credit unions and offices outside the 50 states, DC and Puerto Rico; in the latest year about 4,400-4,500 headquarters (one per FDIC-insured institution) and most of the rest full-service branches, counted; other full service and limited-service offices a few percent, not counted; no ATMs anywhere (the SOD does not list them)")

## M6.3  Locate every branch ------------------------------------------------------------------
## WHAT: an FDIC coordinate is ACCEPTED only if it lies inside the US box and
## within 50 miles of the branch's ZIP centre; otherwise the ZIP centre is
## used, failing that the county's internal point.
block("M6.3", "Locate every branch")
zcta_gazetteer_txt <- file.path(CACHE_DIR, "2023_Gaz_zcta_national.txt")
if (!file.exists(zcta_gazetteer_txt)) unzip(file.path(CACHE_DIR, "2023_Gaz_zcta_national.zip"), exdir = CACHE_DIR)
zip_centroids <- read_text_file(zcta_gazetteer_txt) |> clean_names() |>
  transmute(zip = geoid, lon_zip = as.numeric(intptlong), lat_zip = as.numeric(intptlat))
bank_branches <- bank_branches |> mutate(fips = fold_alaska(fix_old_fips(fips)))
## The Alaska areas split in 2007-2008 (geography.R, G.6b): a branch reporting an
## old code takes the successor code it carries itself in a later year, else
## the larger successor.
split_branches <- bank_branches |> filter(fips %in% FIPS_SPLITS$old) |> distinct(uninumbr, old_fips = fips)
later_branch_codes <- bank_branches |>
  filter(uninumbr %in% split_branches$uninumbr, !is.na(fips), !fips %in% FIPS_SPLITS$old) |>
  group_by(uninumbr) |> slice_min(year, n = 1, with_ties = FALSE) |> ungroup() |>
  select(uninumbr, later_fips = fips)
split_branches <- split_branches |> left_join(later_branch_codes, by = "uninumbr") |> mutate(new_fips = split_successor(old_fips, later_fips))
review("R05-07", "Bank branches carrying the county code of an Alaska area split in 2007-2008, and the county each is given",
       if (nrow(split_branches) > 0) split_branches |> count(old_fips, later_fips, new_fips, name = "branches")
       else data.frame(note = "no branch carries 02232, 02280 or 02201"),
       "a few branches in Southeast Alaska before 2008 (none when the SOD starts in 2010); new_fips the code the branch itself carries later, else the larger successor")
bank_branches <- bank_branches |>
  left_join(split_branches |> select(uninumbr, old_fips, new_fips), by = c("uninumbr", "fips" = "old_fips")) |>
  mutate(fips = coalesce(new_fips, fips)) |>
  select(-new_fips) |>
  left_join(zip_centroids, by = "zip") |>
  left_join(county_series |> select(fips, lon_county = lon, lat_county = lat, rural_bank = rural24, rural_bank_13 = rural13), by = "fips") |>
  mutate(in_us_box = !is.na(lat_sims) & !is.na(lon_sims) & lat_sims >= 17 & lat_sims <= 72 & lon_sims >= -180 & lon_sims <= -64 &
                     !(lat_sims == 0 & lon_sims == 0),
         sims_miles_from_zip = miles_between(lon_sims, lat_sims, lon_zip, lat_zip),
         sims_ok    = in_us_box & (is.na(sims_miles_from_zip) | sims_miles_from_zip <= 50),
         loc_source = case_when(sims_ok                      ~ "SOD coordinates",
                                !is.na(lon_zip) & !in_us_box ~ "ZIP centre (SOD coordinates missing)",
                                !is.na(lon_zip)              ~ "ZIP centre (SOD coordinates rejected)",
                                !is.na(lon_county)           ~ "county internal point",
                                TRUE                         ~ "not located"),
         lon = case_when(sims_ok ~ lon_sims, !is.na(lon_zip) ~ lon_zip, TRUE ~ lon_county),
         lat = case_when(sims_ok ~ lat_sims, !is.na(lat_zip) ~ lat_zip, TRUE ~ lat_county),
         is_connecticut = state %in% "CT",
         rural_bank    = if_else(is_connecticut & is.na(rural_bank), 0L, rural_bank),
         rural_bank_13 = if_else(is_connecticut & is.na(rural_bank_13), 0L, rural_bank_13)) |>
  select(-in_us_box, -sims_ok, -lon_zip, -lat_zip, -lon_county, -lat_county, -is_connecticut) |>
  arrange(year, cert, brnum) |>
  as.data.frame()
review("R05-03", "How bank branches were located (50 states + DC, every year)",
       bank_branches |> filter(is_state_or_dc) |> count(loc_source) |> mutate(pct = round(100 * n / sum(n), 2)),
       "most at the FDIC's own coordinates (over 90% in the real files); the rest at a ZIP centre; almost none at a county point or not located")

## M6.4  County counts by year ----------------------------------------------------------------
## WHAT: branches that count for access, in the 50 states + DC, with a known
## county, enter banks_q. A county absent from banks_q in a year had none.
## bank_hqs counts the headquarters among them, as hqs does for credit unions.
block("M6.4", "banks_q: county counts by year")
banks_q <- bank_branches |>
  filter(counted_in_access, is_state_or_dc, !is.na(fips), !is.na(rural_bank)) |>
  group_by(fips, year) |>
  summarise(bank_branches = n(), bank_hqs = sum(is_main), full_service_branches = sum(full_service), banks = n_distinct(cert), .groups = "drop") |>
  left_join(county_series |> select(fips, rural24), by = "fips") |>
  mutate(rural24 = if_else(substr(fips, 1, 2) == CONNECTICUT_FIPS & is.na(rural24), 0L, rural24)) |>
  arrange(fips, year) |>
  as.data.frame()
cat("  banks_q:", fmt(nrow(banks_q)), "county-years\n")                                          ## LOOK
review("R05-04", "Counted bank offices per year, rural (1) and not (0)",
       banks_q |> group_by(year, rural24) |> summarise(counties = n(), branches = sum(bank_branches), .groups = "drop") |>
         tidyr::pivot_wider(names_from = rural24, values_from = c(counties, branches), names_prefix = "rural_"),
       "a steady fall in offices, rural and not; rural counties with a counted bank office: most of the 1,556 (how many have none is the anchor rural_counties_no_bank, R09-05); no year out of line", n = 30)
review("R05-05", "Banks, headquarters, offices and deposits per SOD year (50 states + DC, counted offices)",
       bank_branches |> filter(counted_in_access, is_state_or_dc) |> group_by(year) |>
         summarise(banks = n_distinct(cert), headquarters = sum(is_main), offices = n(), deposits_bn = round(sum(deposits_k, na.rm = TRUE) / 1e6, 1),
                   offices_rural = sum(rural_bank == 1, na.rm = TRUE), .groups = "drop"),
       "the FDIC's published SOD totals for each year (institutions, offices, deposits, for the 50 states + DC); headquarters equal to banks, or a handful fewer (a bank whose main office is in Puerto Rico); banks falling from about 9,900 (June 2000) and 7,800 (June 2010) to about 4,400-4,500 (June 2025); deposits growing over the years (about $3.8 trillion in 2000), with a dip around 2023", n = 40)
review("R05-06", "Counted bank offices and banks per county, latest SOD year (numbers_summary, counties with an office)",
       numbers_summary(banks_q |> filter(year == max(year)), c("bank_branches", "bank_hqs", "full_service_branches", "banks"), by = "rural24"),
       "rural counties: median a handful of offices and a few banks (2-5); urban: a long right tail; full_service_branches never more than bank_branches; banks never more than bank_branches")

## M6.4b  bank_flows: banks entering and leaving each county, year by year (RQ15) -------------
## WHAT: the counted offices of the 50 states + DC (as in banks_q), compared
## year with year (each SOD is as of 30 June):
##   banks_entering   institutions (cert) with a counted office in the county this
##                    year and none last year; de novo = the institution's FIRST
##                    SOD year anywhere is this year (a new bank)
##   banks_leaving    institutions with a counted office last year and none this
##                    year; institution_gone = its LAST SOD year anywhere was last
##                    year (it merged away or failed; the SOD does not say which)
##   offices_opened / offices_closed   counted offices (uninumbr) in the county this
##                    year and not last year / last year and not this year
##   offices_changed_hands   the same office both years under a different
##                    institution (a merger or a branch sale: the office stayed)
## The first SOD year has no year before it, so its flows are empty. A county
## that lost its last office has a row with 0 banks and 0 offices.
## IDENTITIES: banks this year - banks last year = entering - leaving; offices
## this year - offices last year = opened - closed (L4-BK-03, L4-BK-04).
block("M6.4b", "bank_flows: banks entering and leaving each county (RQ15)")
counted <- bank_branches |>
  filter(counted_in_access, is_state_or_dc, !is.na(fips), !is.na(rural_bank)) |>
  select(fips, year, cert, uninumbr)
cert_years <- bank_branches |> group_by(cert) |> summarise(cert_first_year = min(year), cert_last_year = max(year), .groups = "drop")
SOD_YEARS_READ <- sort(unique(bank_branches$year))
county_years <- tidyr::expand_grid(fips = sort(unique(counted$fips)), year = SOD_YEARS_READ)
banks_by_county <- counted |> distinct(fips, year, cert)
banks_last_year <- banks_by_county |> mutate(year = year + 1L) |> mutate(was_here = TRUE)
banks_next_year <- banks_by_county |> mutate(year = year - 1L) |> mutate(stays = TRUE)
entering <- banks_by_county |>
  left_join(banks_last_year, by = c("fips", "year", "cert")) |>
  filter(is.na(was_here), year > min(SOD_YEARS_READ)) |>
  left_join(cert_years, by = "cert") |>
  group_by(fips, year) |>
  summarise(banks_entering = n(), banks_entering_de_novo = sum(cert_first_year == year), .groups = "drop")
leaving <- banks_by_county |>
  left_join(banks_next_year, by = c("fips", "year", "cert")) |>
  filter(is.na(stays), year < max(SOD_YEARS_READ)) |>
  left_join(cert_years, by = "cert") |>
  mutate(year = year + 1L) |>                                     # counted in the year it is no longer there
  group_by(fips, year) |>
  summarise(banks_leaving = n(), banks_leaving_institution_gone = sum(cert_last_year == year - 1L), .groups = "drop")
offices_now  <- counted |> select(fips, year, uninumbr, cert)
offices_then <- counted |> mutate(year = year + 1L) |> select(fips, year, uninumbr, cert_before = cert)
opened <- offices_now |> left_join(offices_then, by = c("fips", "year", "uninumbr")) |>
  filter(year > min(SOD_YEARS_READ)) |>
  group_by(fips, year) |>
  summarise(offices_opened = sum(is.na(cert_before)), offices_changed_hands = sum(!is.na(cert_before) & cert_before != cert), .groups = "drop")
closed <- offices_then |> filter(year <= max(SOD_YEARS_READ)) |>
  left_join(offices_now |> select(fips, year, uninumbr) |> mutate(still = TRUE), by = c("fips", "year", "uninumbr")) |>
  group_by(fips, year) |>
  summarise(offices_closed = sum(is.na(still)), .groups = "drop")
bank_flows <- county_years |>
  left_join(counted |> group_by(fips, year) |> summarise(bank_offices = n(), banks = n_distinct(cert), .groups = "drop"), by = c("fips", "year")) |>
  left_join(entering, by = c("fips", "year")) |>
  left_join(leaving, by = c("fips", "year")) |>
  left_join(opened, by = c("fips", "year")) |>
  left_join(closed, by = c("fips", "year")) |>
  mutate(across(c(bank_offices, banks), ~ coalesce(.x, 0L)),
         first_year = year == min(SOD_YEARS_READ),
         across(c(banks_entering, banks_entering_de_novo, banks_leaving, banks_leaving_institution_gone, offices_opened, offices_changed_hands, offices_closed),
                ~ ifelse(first_year, NA_integer_, coalesce(as.integer(.x), 0L)))) |>
  select(-first_year) |>
  group_by(fips) |> arrange(year, .by_group = TRUE) |>
  mutate(banks_before = lag(banks), bank_offices_before = lag(bank_offices)) |>
  ungroup() |>
  left_join(county_series |> select(fips, rural24), by = "fips") |>
  mutate(rural24 = if_else(substr(fips, 1, 2) == CONNECTICUT_FIPS & is.na(rural24), 0L, rural24)) |>
  arrange(fips, year) |>
  as.data.frame()
cat("  bank_flows:", fmt(nrow(bank_flows)), "county-years from", min(SOD_YEARS_READ), "\n")                    ## LOOK
review("R05-08", "Banks entering and leaving counties, and offices opened and closed, by year: rural (1) and not (0)",
       bank_flows |> filter(!is.na(banks_entering)) |> group_by(year, rural24) |>
         summarise(banks_entering = sum(banks_entering), de_novo = sum(banks_entering_de_novo), banks_leaving = sum(banks_leaving),
                   institution_gone = sum(banks_leaving_institution_gone), offices_opened = sum(offices_opened), offices_closed = sum(offices_closed),
                   changed_hands = sum(offices_changed_hands), counties_losing_last_bank = sum(banks == 0 & banks_before > 0, na.rm = TRUE),
                   counties_gaining_first_bank = sum(banks > 0 & banks_before == 0, na.rm = TRUE), .groups = "drop"),
       paste("de novo entries frequent before 2009 (about 100-200 new banks a year nationally) and almost none from 2011 to about 2020; most leavers are",
             "institutions gone (mergers); offices opened outnumber closed before 2009, closed outnumber opened after; changed hands large in merger waves;",
             "counties losing their last bank: a handful a year, mostly rural"), n = 60)
review("R05-09", "bank_flows over counties, latest year (numbers_summary)",
       numbers_summary(bank_flows |> filter(year == max(year)), c("banks", "bank_offices", "banks_entering", "banks_leaving", "offices_opened", "offices_closed", "offices_changed_hands"),
                       by = "rural24"),
       "no negative numbers; entering and leaving 0 in most counties in a year; bank_offices equal to banks_q's bank_branches county by county (L4-BK-05)")

## M6.5  CHECKS --------------------------------------------------------------------------------
block("M6.5", "Checks on the bank tables")
check(nrow(bank_branches |> count(uninumbr, year) |> filter(n > 1)) == 0, "L2-BK-01", "one row per branch (uninumbr) per year")
check(all(!is.na(bank_branches$uninumbr)), "L2-BK-02", "no missing branch identifier")
check(sum(bank_branches$bkclass %in% "CU") == 0, "L3-BK-03", "no credit-union rows remain in the bank table")
check(all(bank_branches$counted_in_access == bank_branches$office_kind %in% c("headquarters (main office)", "full-service branch")), "L4-BK-01",
      "the offices counted for access are exactly the headquarters and the full-service branches (office_kind)")
check(all(banks_q$bank_hqs + banks_q$full_service_branches >= banks_q$bank_branches), "L4-BK-02",
      "every counted bank office is a headquarters or a full-service branch, county by county (a full-service headquarters counts once)")
per_year <- bank_branches |> filter(is_state_or_dc, counted_in_access) |> count(year)
check(all(per_year$n > 55000 & per_year$n < 110000), "L3-BK-01", "counted branches each year in the plausible range (55,000-110,000; FDIC: 76,000+ offices in 2025)",
      paste(fmt(min(per_year$n)), "to", fmt(max(per_year$n))), "55,000-110,000", soft = TRUE)
domestic_banks <- bank_branches |> filter(is_state_or_dc)
check(100 * mean(!domestic_banks$loc_source %in% c("not located", "county internal point")) > 95, "L3-BK-02",
      "over 95% of branches located by SOD coordinates or a ZIP centre (%)",
      round(100 * mean(!domestic_banks$loc_source %in% c("not located", "county internal point")), 1), "> 95")
check(100 * mean(domestic_banks$loc_source[domestic_banks$year == max(domestic_banks$year)] == "SOD coordinates") > 90, "L3-BK-04",
      "over 90% of branches in the latest SOD year carry usable SOD coordinates (%)",
      round(100 * mean(domestic_banks$loc_source[domestic_banks$year == max(domestic_banks$year)] == "SOD coordinates"), 1), "> 90", soft = TRUE)
check(100 * mean(!is.na(domestic_banks$rural_bank)) > 99, "L3-BK-05", "over 99% of branches in the 50 states + DC matched to a county (%)",
      round(100 * mean(!is.na(domestic_banks$rural_bank)), 2), "> 99")
unmatched_bank_counties <- domestic_banks |> filter(is.na(rural_bank)) |> count(state, fips, county_name_sod, sort = TRUE)
look(unmatched_bank_counties, "bank branches whose county code is not in the county table")    ## LOOK
flow_rows <- bank_flows |> filter(!is.na(banks_entering), !is.na(banks_before))
check(all(flow_rows$banks - flow_rows$banks_before == flow_rows$banks_entering - flow_rows$banks_leaving), "L4-BK-03",
      "bank_flows: banks this year - last year = entering - leaving, in every county and year",
      sum(flow_rows$banks - flow_rows$banks_before != flow_rows$banks_entering - flow_rows$banks_leaving), 0)
check(all(flow_rows$bank_offices - flow_rows$bank_offices_before == flow_rows$offices_opened - flow_rows$offices_closed), "L4-BK-04",
      "bank_flows: offices this year - last year = opened - closed, in every county and year",
      sum(flow_rows$bank_offices - flow_rows$bank_offices_before != flow_rows$offices_opened - flow_rows$offices_closed), 0)
flows_vs_banks_q <- bank_flows |> filter(bank_offices > 0) |> select(fips, year, bank_offices) |>
  full_join(banks_q |> select(fips, year, bank_branches), by = c("fips", "year"))
check(all(flows_vs_banks_q$bank_offices == flows_vs_banks_q$bank_branches, na.rm = FALSE), "L4-BK-05",
      "bank_flows and banks_q count the same offices in every county and year", sum(flows_vs_banks_q$bank_offices != flows_vs_banks_q$bank_branches | is.na(flows_vs_banks_q$bank_offices) | is.na(flows_vs_banks_q$bank_branches)), 0)

## M6.6  Describe every column ------------------------------------------------------------------
block("M6.6", "Codebook lines")
BANK_MEANINGS <- c(
  year = "SOD survey year (as of 30 June)", cert = "FDIC certificate number of the institution", rssdid = "Federal Reserve RSSD id",
  uninumbr = "FDIC unique branch number (stays with the location)", brnum = "branch number within the institution and year",
  bank_name = "institution name", branch_name = "branch name", address = "branch street address", city = "branch city",
  state = "branch state", zip = "branch ZIP, five digits", fips = "branch county FIPS (STCNTYBR), retired codes mapped, Alaska folded",
  county_name_sod = "county name as the FDIC writes it",
  brsertyp = "service type (11 full-service brick and mortar, 12 full-service retail, 13 home banking, 21-30 limited service)",
  is_main = "TRUE for the main office (BKMO = 1)", deposits_k = "branch deposits, $ thousands, as booked (not where customers live)",
  bkclass = "institution class; CU rows removed", insagnt1 = "primary insurer", lat_sims = "latitude supplied by the FDIC (before validation)",
  lon_sims = "longitude supplied by the FDIC (before validation)", sims_description = "FDIC geocode quality", sims_projection = "FDIC geocoding method",
  is_state_or_dc = "TRUE in the 50 states + DC (Puerto Rico FALSE)", full_service = "TRUE if brsertyp is 11 or 12",
  counted_in_access = "TRUE if the branch counts for access: main office or full service",
  office_kind = "headquarters (main office) / full-service branch (11, 12) / other full service (13-16) / limited-service office (21-30). The SOD lists no ATMs",
  sims_miles_from_zip = "miles between the FDIC coordinate and the ZIP centre (validation)",
  lon = "longitude used: validated SOD coordinate, else ZIP centre, else county point", lat = "latitude used (see lon)",
  loc_source = "SOD coordinates / ZIP centre (SOD coordinates missing or rejected) / county internal point / not located",
  rural_bank = "statutory rural flag of the branch's county, 2024 codes", rural_bank_13 = "statutory rural flag, 2013 codes")
for (column in names(BANK_MEANINGS)) describe_field("bank_branches", column, BANK_MEANINGS[[column]], "FDIC Summary of Deposits", "M6")
BANKS_Q_MEANINGS <- c(fips = "county FIPS (Alaska folded)", year = "SOD survey year",
  bank_branches = "counted bank offices in the county (headquarters + full-service branches), 50 states + DC. No ATMs: the SOD lists none",
  bank_hqs = "of which headquarters (main offices)",
  full_service_branches = "of which full service (a headquarters can also be full service)", banks = "distinct institutions with a counted branch",
  rural24 = "rural flag of the county (2024 codes; Connecticut 0)")
for (column in names(BANKS_Q_MEANINGS)) describe_field("banks_q", column, BANKS_Q_MEANINGS[[column]], "bank_branches", "M6")
FLOW_MEANINGS <- c(fips = "county FIPS (Alaska folded; the 2007-2008 Alaska splits resolved)", year = "SOD survey year (as of 30 June)",
  bank_offices = "counted bank offices in the county (headquarters + full-service branches; = banks_q$bank_branches; 0 if none)",
  banks = "distinct institutions with a counted office in the county (0 if none)",
  banks_entering = "institutions with a counted office this year and none last year (empty in the first SOD year)",
  banks_entering_de_novo = "of the entering: institutions whose first SOD year anywhere is this year (new banks)",
  banks_leaving = "institutions with a counted office last year and none this year",
  banks_leaving_institution_gone = "of the leaving: institutions whose last SOD year anywhere was last year (merged away or failed)",
  offices_opened = "counted offices (uninumbr) in the county this year that were not there last year",
  offices_changed_hands = "counted offices there both years whose institution changed (merger or branch sale)",
  offices_closed = "counted offices there last year that are gone this year",
  banks_before = "banks in the county the year before", bank_offices_before = "bank_offices the year before",
  rural24 = "rural flag of the county (2024 codes; Connecticut 0)")
for (column in names(FLOW_MEANINGS)) describe_field("bank_flows", column, FLOW_MEANINGS[[column]], "bank_branches (FDIC SOD), year with year", "M6")

finish_script(c("bank_branches", "banks_q", "bank_flows"))
cat("\nNext: 06_access.R\n")
