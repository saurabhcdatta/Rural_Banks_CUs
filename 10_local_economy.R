## ============================================================================
## 10_local_economy.R  (module M11)  --  the local economy, county by county, year by year
## ============================================================================
## Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA Office of the Chief Economist
## Version 2.0, 14 December 2026.
##
## WHAT THIS SCRIPT MAKES
##   county_year   one row per county per year, 2000 to the panel's last year:
##                   population and its growth   Census population estimates (PEP)
##                   labour force, unemployment  BLS Local Area Unemployment Statistics (LAUS)
##                   establishments, jobs, wage  BLS Quarterly Census of Employment and Wages (QCEW),
##                                               all industries, all ownerships
##                   personal income, per head,  BEA county income (CAINC1, CAINC4)
##                   farm proprietors' income
##                   poverty rate, median        Census Small Area Income and Poverty Estimates (SAIPE)
##                   household income
##                   house prices                FHFA house price index, counties (all transactions)
##   cu_year       one row per credit union per year (its December report, or its last
##                 report that year): the local economy of its HEADQUARTERS county
##                 (hq_*) and OFFICE-WEIGHTED over the counties of its offices (ow_*,
##                 2010Q3 on, when the branch files begin), and the banks entering and
##                 leaving its headquarters county that year (bank_flows, RQ15)
##   LOCAL_SOURCES what each source gave: file, years, counties
##
## EVERY SOURCE BUT POPULATION IS OPTIONAL. A source whose files are not in
## data/raw/local_economy gives empty columns, and its block says what to save
## where. A missing source is a WARN (L1-LE-0x), never a silent gap.
##
## PLACES. Every source's county code goes through geography.R: retired codes
## mapped (in a year when a merged unit and its county both report -- Clifton
## Forge city 51560 and Alleghany County 51005 in 2000, Bedford city 51515 and
## Bedford County 51019 to 2012 -- counts are added, and a rate, a median or an
## index takes the surviving county's own row, whatever the file's order),
## Alaska folded (02063 + 02066 -> 02261: counts are added, a rate is
## recomputed from the added counts, a median or an index takes the larger
## successor's, Chugach's). The three Alaska areas split in 2007-2008 keep
## their old codes in the years a source reports them (they match no county of
## today; R10-06 lists every county-year that matches nothing). BEA combines
## most of Virginia's independent cities with a neighbouring county (and Kalawao
## with Maui): those values per head go to each county of the combination, the
## totals stay empty there (R10-05). Connecticut: old counties until a source
## switched to the planning regions -- never comparable, never rural.
##
## INPUTS   co-est00int-tot.csv, co-est2019-alldata.csv, co-est2024-alldata.csv (data/raw);
##          in data/raw/local_economy: laucntyYY.xlsx (or .csv) one per year; qcew/qcew_YYYY.csv
##          (or YYYY_annual_by_industry.zip); CAINC1.zip and CAINC4.zip; saipe.csv (or the
##          Census API); hpi_at_county.xlsx
## RUN      after 09_exits.R, block by block.
## ============================================================================

start_script("10_local_economy")
need(c("county", "county_series"), from = "08_census")
need(c("cr", "FIRST_QUARTER", "LAST_QUARTER"), from = "03_callreport")
need(c("sites"), from = "04_sites")
need(c("bank_flows"), from = "05_banks")
assert_universe(cr, "10_local_economy.R")
YEARS <- quarter_year(FIRST_QUARTER):quarter_year(LAST_QUARTER)
LOCAL_SOURCES <- data.frame(source = character(), files = integer(), years = character(), counties = integer(), note = character())

## M11.1  Population: Census population estimates ---------------------------------------------
## WHAT: July 1 resident population of every county: 2000-2009 from the
## intercensal estimates (co-est00int-tot.csv), 2010-2019 from vintage 2019 (as
## county$pop2010 / pop2019), 2020 on from vintage 2024 (as county$pop2024).
## pop_source says which; growth across 2019-2020 compares two vintages (the
## 2020 Census reset the base): read it with care.
## CHECK: the national totals (R10-02); 2010, 2019 and 2024 equal the county table (L4-LE-01).
block("M11.1", "Population: Census population estimates")
pep_files <- data.frame(
  file    = c(download_file("https://www2.census.gov/programs-surveys/popest/datasets/2000-2010/intercensal/county/co-est00int-tot.csv",
                            file.path(CACHE_DIR, "co-est00int-tot.csv")),
              file.path(CACHE_DIR, "co-est2019-alldata.csv"), file.path(CACHE_DIR, "co-est2024-alldata.csv")),
  first   = c(2000, 2010, 2020),
  last    = c(2009, 2019, 2024),
  vintage = c("intercensal 2000-2010", "vintage 2019", "vintage 2024"))
population <- data.frame()
for (i in seq_len(nrow(pep_files))) {
  register_input(pep_files$file[i], "https://www2.census.gov/programs-surveys/popest/datasets/", how = "downloaded by 02 or 10")
  raw <- read_text_file(pep_files$file[i], latin1 = TRUE)
  raw <- raw[suppressWarnings(as.integer(raw$SUMLEV)) %in% 50, ]                  # county rows (040 = a state)
  for (y in pep_files$first[i]:pep_files$last[i]) {
    column <- paste0("POPESTIMATE", y)
    if (!column %in% names(raw)) next
    population <- rbind(population, data.frame(fips = sprintf("%02d%03d", as.integer(raw$STATE), as.integer(raw$COUNTY)), year = y,
                                               population = as.numeric(raw[[column]]), pop_source = pep_files$vintage[i]))
  }
}
population <- population |>
  mutate(fips = fold_alaska(fix_old_fips(fips))) |>
  group_by(fips, year, pop_source) |>
  summarise(population = sum(population), .groups = "drop")
LOCAL_SOURCES <- rbind(LOCAL_SOURCES, data.frame(source = "Census population estimates", files = nrow(pep_files),
                                                 years = paste(range(population$year), collapse = "-"), counties = n_distinct(population$fips),
                                                 note = "intercensal 2000-2009, vintage 2019 for 2010-2019, vintage 2024 from 2020"))

## M11.2  Labour force and unemployment: BLS LAUS ------------------------------------------------
## WHAT: one file per year, laucntyYY.xlsx as BLS publishes it (bls.gov/lau,
## "County data", annual averages), or the same sheet saved as .csv. The data
## rows are found by their shape (a state code, a county code, a year); the
## four numbers on each row are labour force, employed, unemployed, rate.
## CHECK: each year from one file (L2-LE-03); employed + unemployed = labour force (L3-LE-02); the rate (L3-LE-03).
block("M11.2", "Labour force and unemployment: BLS LAUS")
laus_files <- list.files(LOCAL_DIR, pattern = "^laucnty[0-9]{2}\\.(xlsx|csv)$", full.names = TRUE, ignore.case = TRUE)
laus <- data.frame()
for (laus_file in laus_files) {
  register_input(laus_file, "https://www.bls.gov/lau/", how = "saved by hand")
  cells <- if (grepl("xlsx$", laus_file, ignore.case = TRUE)) {
    as.data.frame(readxl::read_excel(laus_file, col_names = FALSE, col_types = "text", .name_repair = "minimal"))
  } else {
    read_text_file(laus_file, header = FALSE)
  }
  names(cells) <- paste0("c", seq_along(cells))
  data_rows <- cells[grepl("^[0-9]{1,2}$", trimws(cells$c2)) & grepl("^[0-9]{1,3}$", trimws(cells$c3)) & grepl("^[0-9]{4}$", trimws(cells$c5)), ]
  numbers <- data_rows[, -(1:5), drop = FALSE]
  for (column in names(numbers)) numbers[[column]] <- suppressWarnings(as.numeric(gsub(",", "", numbers[[column]])))
  numbers <- numbers[, colSums(!is.na(numbers)) > 0, drop = FALSE]               # drops BLS's empty spacer column
  if (ncol(numbers) != 4) stop("LAUS file ", basename(laus_file), ": expected 4 numbers per row (labour force, employed, unemployed, rate), found ", ncol(numbers))
  laus <- rbind(laus, data.frame(source_file = basename(laus_file),
                                 fips = sprintf("%02d%03d", as.integer(data_rows$c2), as.integer(data_rows$c3)), year = as.integer(data_rows$c5),
                                 labor_force = numbers[[1]], employed = numbers[[2]], unemployed = numbers[[3]], unemployment_rate_bls = numbers[[4]]))
}
check(length(laus_files) > 0, "L1-LE-01", "BLS LAUS county files are in data/raw/local_economy (laucntyYY.xlsx, one per year)", length(laus_files), "> 0", soft = TRUE)
if (nrow(laus) > 0) {
  laus_year_files <- laus |> distinct(year, source_file) |> count(year, name = "files")      # the same year saved twice (laucnty10.xlsx and laucnty10.csv) would be added twice
  check(all(laus_year_files$files == 1), "L2-LE-03", "LAUS: every year comes from one file (a year in two files would be counted twice)",
        paste(laus_year_files$year[laus_year_files$files > 1], collapse = ", "))
  laus_check <- laus |> filter(!is.na(labor_force), labor_force > 0)
  check(mean(abs(laus_check$employed + laus_check$unemployed - laus_check$labor_force) <= 1) > 0.99, "L3-LE-02",
        "LAUS: employed + unemployed = labour force on over 99% of county-years (%)",
        round(100 * mean(abs(laus_check$employed + laus_check$unemployed - laus_check$labor_force) <= 1), 2), "> 99")
  check(mean(abs(100 * laus_check$unemployed / laus_check$labor_force - laus_check$unemployment_rate_bls) <= 0.15, na.rm = TRUE) > 0.99, "L3-LE-03",
        "LAUS: the published rate equals 100 x unemployed / labour force (within 0.15) on over 99% of county-years (%)",
        round(100 * mean(abs(100 * laus_check$unemployed / laus_check$labor_force - laus_check$unemployment_rate_bls) <= 0.15, na.rm = TRUE), 2), "> 99")
  laus <- laus |>
    mutate(fips = fold_alaska(fix_old_fips(fips))) |>
    group_by(fips, year) |>
    summarise(labor_force = sum(labor_force), employed = sum(employed), unemployed = sum(unemployed), .groups = "drop") |>
    mutate(unemployment_rate = ifelse(labor_force > 0, 100 * unemployed / labor_force, NA_real_))
  LOCAL_SOURCES <- rbind(LOCAL_SOURCES, data.frame(source = "BLS LAUS", files = length(laus_files), years = paste(range(laus$year), collapse = "-"),
                                                   counties = n_distinct(laus$fips), note = "annual averages; rate recomputed from the counts"))
} else {
  laus <- data.frame(fips = character(), year = integer(), labor_force = numeric(), employed = numeric(), unemployed = numeric(), unemployment_rate = numeric())
  cat("  no LAUS files: save laucntyYY.xlsx for each year from bls.gov/lau ('County data', annual averages) into", LOCAL_DIR, "\n")   ## LOOK
}

## M11.3  Establishments, jobs and wages: BLS QCEW -------------------------------------------------
## WHAT: the annual averages for all industries (industry code 10), all
## ownerships together (own_code 0), county level (agglvl_code 70). One file
## per year in data/raw/local_economy/qcew: qcew_YYYY.csv saved from
## https://data.bls.gov/cew/data/api/YYYY/a/industry/10.csv, or BLS's
## YYYY_annual_by_industry.zip (the "10 Total, all industries" file is read
## inside it). A value BLS does not disclose (disclosure_code N) is empty.
## CHECK: each year from one file (L2-LE-04); national jobs per year (R10-02).
block("M11.3", "Establishments, jobs and wages: BLS QCEW")
qcew_files <- list.files(file.path(LOCAL_DIR, "qcew"), pattern = "\\.(csv|zip)$", full.names = TRUE, ignore.case = TRUE)
qcew <- data.frame()
for (qcew_file in qcew_files) {
  register_input(qcew_file, "https://www.bls.gov/cew/downloadable-data-files.htm", how = "saved by hand")
  csv_file <- qcew_file
  if (grepl("\\.zip$", qcew_file, ignore.case = TRUE)) {
    inside <- unzip(qcew_file, list = TRUE)$Name
    wanted <- inside[grepl("10 Total, all industries|industry_10\\.csv$|/10\\.csv$", inside)][1]
    if (is.na(wanted)) next
    scratch <- file.path(tempdir(), "qcew")
    dir.create(scratch, showWarnings = FALSE)
    unzip(qcew_file, files = wanted, exdir = scratch, junkpaths = TRUE)
    csv_file <- file.path(scratch, basename(wanted))
  }
  raw <- read_text_file(csv_file)
  estabs_column <- grep("^annual_avg_estabs", names(raw), value = TRUE)[1]          # annual_avg_estabs (API) or annual_avg_estabs_count (bulk files)
  raw <- raw |> filter(trimws(agglvl_code) == "70", trimws(own_code) == "0")
  hidden <- trimws(raw$disclosure_code) %in% "N"
  qcew <- rbind(qcew, data.frame(source_file = basename(qcew_file), fips = trimws(raw$area_fips), year = as.integer(raw$year),
                                 establishments = ifelse(hidden, NA, as.numeric(raw[[estabs_column]])),
                                 jobs = ifelse(hidden, NA, as.numeric(raw$annual_avg_emplvl)),
                                 wages_total = ifelse(hidden, NA, as.numeric(raw$total_annual_wages))))
}
check(length(qcew_files) > 0, "L1-LE-02", "BLS QCEW files are in data/raw/local_economy/qcew (qcew_YYYY.csv or YYYY_annual_by_industry.zip)", length(qcew_files), "> 0", soft = TRUE)
if (nrow(qcew) > 0) {
  qcew_year_files <- qcew |> distinct(year, source_file) |> count(year, name = "files")      # qcew_2010.csv AND 2010_annual_by_industry.zip would be added twice
  check(all(qcew_year_files$files == 1), "L2-LE-04", "QCEW: every year comes from one file (a year in two files would be counted twice)",
        paste(qcew_year_files$year[qcew_year_files$files > 1], collapse = ", "))
  qcew <- qcew |>
    filter(grepl("^[0-9]{5}$", fips), !grepl("999$", fips)) |>                      # xx999 = "unknown or undefined" county
    mutate(fips = fold_alaska(fix_old_fips(fips))) |>
    group_by(fips, year) |>
    summarise(establishments = sum(establishments), jobs = sum(jobs), wages_total = sum(wages_total), .groups = "drop") |>
    mutate(avg_weekly_wage = ifelse(jobs > 0, wages_total / jobs / 52, NA_real_))
  LOCAL_SOURCES <- rbind(LOCAL_SOURCES, data.frame(source = "BLS QCEW", files = length(qcew_files), years = paste(range(qcew$year), collapse = "-"),
                                                   counties = n_distinct(qcew$fips), note = "all industries, all ownerships; undisclosed values empty"))
} else {
  qcew <- data.frame(fips = character(), year = integer(), establishments = numeric(), jobs = numeric(), wages_total = numeric(), avg_weekly_wage = numeric())
  cat("  no QCEW files: save qcew_YYYY.csv for each year (data.bls.gov/cew/data/api/YYYY/a/industry/10.csv) into", file.path(LOCAL_DIR, "qcew"), "\n")   ## LOOK
}

## M11.4  Personal income: BEA county tables ---------------------------------------------------------
## WHAT: CAINC1.zip and CAINC4.zip from BEA's regional downloads; the
## ALL_AREAS file inside each is read. The lines used are in BEA_LINES; the
## build checks that each line's own description says what we think it does
## (L1-LE-04), so a renumbered line cannot slip through. BEA writes "(NA)",
## "(D)" (suppressed) and "(L)" (under $50,000) for missing values: empty here.
## COMBINED AREAS: BEA reports most of Virginia's independent cities together
## with a neighbouring county ("Albemarle + Charlottesville"), and Kalawao with
## Maui. The names are split and matched to the county table within the
## state: the first name is a county, the others are cities (or counties if no
## city has the name). The per-head value goes to each; totals stay empty.
## CHECK: the description check; the combined areas (R10-05); per head = income / population (L3-LE-04).
block("M11.4", "Personal income: BEA county tables")
BEA_LINES <- data.frame(table    = c("CAINC1", "CAINC1", "CAINC1", "CAINC4"),
                        line     = c("1", "2", "3", "71"),
                        name     = c("personal_income_k", "population_bea", "per_capita_income", "farm_proprietors_income_k"),
                        must_say = c("Personal income", "Population", "Per capita personal income", "Farm proprietors"))
bea_long <- data.frame()
bea_descriptions <- data.frame()
for (bea_table in unique(BEA_LINES$table)) {
  bea_zip <- list.files(LOCAL_DIR, pattern = paste0("^", bea_table, "\\.zip$"), full.names = TRUE, ignore.case = TRUE)[1]
  if (is.na(bea_zip)) next
  register_input(bea_zip, "https://apps.bea.gov/regional/downloadzip.htm", how = "saved by hand")
  inside <- unzip(bea_zip, list = TRUE)$Name
  all_areas <- inside[grepl("ALL_AREAS.*\\.csv$", inside, ignore.case = TRUE)][1]
  if (is.na(all_areas)) stop(basename(bea_zip), " has no ALL_AREAS csv inside. Files: ", paste(head(inside, 10), collapse = ", "))
  scratch <- file.path(tempdir(), bea_table)
  dir.create(scratch, showWarnings = FALSE)
  unzip(bea_zip, files = all_areas, exdir = scratch, junkpaths = TRUE)
  raw <- read_text_file(file.path(scratch, basename(all_areas)), latin1 = TRUE, fill = TRUE)
  raw <- raw[grepl("^[0-9]+$", trimws(raw$LineCode)), ]                              # the notes at the bottom have no line code
  raw$fips <- gsub("[^0-9]", "", raw$GeoFIPS)                                        # ' "01001"' -> "01001"
  wanted_lines <- BEA_LINES |> filter(table == bea_table)
  raw <- raw[trimws(raw$LineCode) %in% wanted_lines$line, ]
  bea_descriptions <- rbind(bea_descriptions, raw |> distinct(LineCode, Description) |> mutate(table = bea_table, LineCode = trimws(LineCode)))
  year_columns <- grep("^[0-9]{4}$", names(raw), value = TRUE)
  one_table <- raw |>
    select(fips, geo_name = GeoName, line = LineCode, all_of(year_columns)) |>
    mutate(line = trimws(line)) |>
    tidyr::pivot_longer(all_of(year_columns), names_to = "year", values_to = "value") |>
    mutate(year = as.integer(year), value = suppressWarnings(as.numeric(value))) |>
    left_join(wanted_lines |> select(line, name), by = "line")
  bea_long <- bind_rows(bea_long, one_table)
}
bea_ready <- nrow(bea_long) > 0 && all(c("personal_income_k", "population_bea", "per_capita_income") %in% unique(bea_long$name))
check(bea_ready, "L1-LE-03", "BEA CAINC1.zip (personal income, population, per head) is in data/raw/local_economy (CAINC4.zip adds farm income)",
      paste(unique(bea_long$name), collapse = ", "), "CAINC1 lines 1-3", soft = TRUE)
if (bea_ready) {
  description_ok <- BEA_LINES |> left_join(bea_descriptions |> transmute(table, line = LineCode, Description), by = c("table", "line"))
  description_ok$says_it <- FALSE
  for (i in seq_len(nrow(description_ok))) {                                       # grepl() takes one pattern at a time
    description_ok$says_it[i] <- !is.na(description_ok$Description[i]) && grepl(description_ok$must_say[i], description_ok$Description[i], fixed = TRUE)
  }
  look(description_ok, "BEA lines used, with BEA's own description (says_it must be TRUE)")      ## LOOK
  tables_read <- unique(BEA_LINES$table[BEA_LINES$name %in% unique(bea_long$name)])
  check(all(description_ok$says_it[description_ok$table %in% tables_read]), "L1-LE-04",
        "each BEA line read is the line we mean (its description contains the expected words)",
        paste(description_ok$name[!description_ok$says_it & description_ok$table %in% tables_read], collapse = ", "))
  bea_long <- bea_long |> filter(grepl("^[0-9]{5}$", fips), !grepl("000$", fips), year %in% YEARS)
  bea_wide <- bea_long |> select(fips, geo_name, year, name, value) |> tidyr::pivot_wider(names_from = name, values_from = value)
  ## the combined areas: split the names and find each county
  combined <- bea_wide |> distinct(fips, geo_name) |> filter(grepl("\\+|\\(includes", geo_name))
  combined_parts <- data.frame()
  for (i in seq_len(nrow(combined))) {
    state_postal <- regmatches(combined$geo_name[i], regexpr("[A-Z]{2}(?=\\*?$)", combined$geo_name[i], perl = TRUE))
    if (length(state_postal) == 0) next                                             # no state at the end of the name: cannot be matched
    name_part <- sub(",? *[A-Z]{2}\\*?$", "", combined$geo_name[i])
    name_part <- sub("\\(includes ([^)]*)\\)", "+ \\1", name_part)
    pieces <- trimws(strsplit(name_part, "[+,]")[[1]])
    pieces <- pieces[pieces != ""]
    state_counties <- county |> filter(state == state_postal) |> mutate(key = county_name_key(county_name))
    for (k in seq_along(pieces)) {
      as_city   <- county_name_key(ifelse(grepl("city$", pieces[k], ignore.case = TRUE), pieces[k], paste(pieces[k], "city")))
      as_county <- county_name_key(paste(pieces[k], "County"))                     # "James City" -> "James City County"
      found <- if (k > 1 && as_city %in% state_counties$key) state_counties$fips[state_counties$key == as_city][1] else state_counties$fips[state_counties$key == as_county][1]
      if (is.na(found) && as_city %in% state_counties$key) found <- state_counties$fips[state_counties$key == as_city][1]
      combined_parts <- rbind(combined_parts, data.frame(bea_fips = combined$fips[i], bea_name = combined$geo_name[i], piece = pieces[k], fips = found))
    }
  }
  review("R10-05", "BEA's combined areas, and the county each name was matched to",
         if (nrow(combined_parts) > 0) combined_parts else data.frame(note = "no combined area in the BEA files"),
         paste("about 23 Virginia combinations (an independent city with its county: 'Albemarle + Charlottesville', 'Augusta, Staunton + Waynesboro', ...)",
               "and Maui + Kalawao in Hawaii; every piece matched to a county (no empty fips); the first piece a county, the others cities"), n = 80)
  check(nrow(combined_parts) == 0 || all(!is.na(combined_parts$fips)), "L3-LE-05", "every piece of every BEA combined area is matched to a county",
        paste(combined_parts$piece[is.na(combined_parts$fips)], collapse = ", "), soft = TRUE)
  per_head_to_parts <- bea_wide |>
    inner_join(combined_parts |> filter(!is.na(fips)) |> select(bea_fips, part_fips = fips), by = c("fips" = "bea_fips"), relationship = "many-to-many") |>
    transmute(fips = part_fips, year, per_capita_income, bea_combined = TRUE)
  bea <- bea_wide |>
    filter(!fips %in% combined$fips) |>
    mutate(fips = fold_alaska(fix_old_fips(fips))) |>
    group_by(fips, year) |>
    summarise(personal_income_k = sum(personal_income_k), population_bea = sum(population_bea),
              farm_proprietors_income_k = if ("farm_proprietors_income_k" %in% names(bea_wide)) sum(farm_proprietors_income_k) else NA_real_,
              per_capita_income_published = if (n() == 1) first(per_capita_income) else NA_real_, .groups = "drop") |>
    mutate(per_capita_income = ifelse(population_bea > 0, 1000 * personal_income_k / population_bea, NA_real_), bea_combined = FALSE)
  per_capita_check <- bea |> filter(!is.na(per_capita_income_published), !is.na(per_capita_income))
  check(nrow(per_capita_check) == 0 || mean(abs(per_capita_check$per_capita_income - per_capita_check$per_capita_income_published) <= 1.5) > 0.99, "L3-LE-04",
        "BEA: per-capita income = 1,000 x personal income / population (within $1.50) on over 99% of county-years (%)",
        if (nrow(per_capita_check) > 0) round(100 * mean(abs(per_capita_check$per_capita_income - per_capita_check$per_capita_income_published) <= 1.5), 2) else "-", "> 99")
  bea <- bea |> select(-per_capita_income_published) |>
    bind_rows(per_head_to_parts |> filter(!fips %in% bea$fips)) |>
    mutate(farm_income_share_pct = ifelse(personal_income_k > 0, 100 * farm_proprietors_income_k / personal_income_k, NA_real_))
  LOCAL_SOURCES <- rbind(LOCAL_SOURCES, data.frame(source = "BEA county income", files = n_distinct(BEA_LINES$table[BEA_LINES$name %in% unique(bea_long$name)]),
                                                   years = paste(range(bea$year), collapse = "-"), counties = n_distinct(bea$fips),
                                                   note = "CAINC1 lines 1-3, CAINC4 line 71; combined areas: per head to each county"))
} else {
  bea <- data.frame(fips = character(), year = integer(), personal_income_k = numeric(), population_bea = numeric(), farm_proprietors_income_k = numeric(),
                    per_capita_income = numeric(), bea_combined = logical(), farm_income_share_pct = numeric())
  cat("  no BEA files: save CAINC1.zip and CAINC4.zip from apps.bea.gov/regional/downloadzip.htm into", LOCAL_DIR, "\n")   ## LOOK
}

## M11.5  Poverty and median household income: Census SAIPE --------------------------------------
## WHAT: the Census API (timeseries/poverty/saipe), one call per year, saved to
## data/raw/local_economy/saipe.csv so later runs need no API; or that file
## saved by hand with the columns state, county, year, SAEPOVRTALL_PT,
## SAEMHI_PT, SAEPOVALL_PT. Delete saipe.csv to ask the API again.
## CHECK: the poverty rate by year (R10-02).
block("M11.5", "Poverty and median household income: Census SAIPE")
saipe_file <- file.path(LOCAL_DIR, "saipe.csv")
if (!file.exists(saipe_file) && Sys.getenv("CENSUS_API_KEY") != "") {
  saipe_pulled <- data.frame()
  for (y in YEARS) {
    api_url <- paste0("https://api.census.gov/data/timeseries/poverty/saipe?get=SAEPOVRTALL_PT,SAEMHI_PT,SAEPOVALL_PT&for=county:*&time=", y,
                      "&key=", Sys.getenv("CENSUS_API_KEY"))
    api_matrix <- tryCatch(jsonlite::fromJSON(api_url), error = function(e) NULL)
    if (is.null(api_matrix) || !is.matrix(api_matrix) || nrow(api_matrix) < 2) next
    one_year <- as.data.frame(api_matrix[-1, , drop = FALSE], stringsAsFactors = FALSE)
    names(one_year) <- api_matrix[1, ]
    saipe_pulled <- rbind(saipe_pulled, data.frame(state = one_year$state, county = one_year$county, year = y, SAEPOVRTALL_PT = one_year$SAEPOVRTALL_PT,
                                                   SAEMHI_PT = one_year$SAEMHI_PT, SAEPOVALL_PT = one_year$SAEPOVALL_PT))
  }
  if (nrow(saipe_pulled) > 0) write.csv(saipe_pulled, saipe_file, row.names = FALSE)
}
if (file.exists(saipe_file)) {
  register_input(saipe_file, "https://api.census.gov/data/timeseries/poverty/saipe", how = "Census API, saved by 10 (or saved by hand)")
  saipe <- read_text_file(saipe_file) |>
    transmute(fips = sprintf("%02d%03d", as.integer(state), as.integer(county)), year = as.integer(year),
              poverty_rate = suppressWarnings(as.numeric(SAEPOVRTALL_PT)), median_hh_income = suppressWarnings(as.numeric(SAEMHI_PT)),
              poverty_count = suppressWarnings(as.numeric(SAEPOVALL_PT))) |>
    filter(!fips %in% "02066") |>                                                     # a median at the Alaska fold: the larger successor's (02063, Chugach)
    mutate(retired_code = fix_old_fips(fips) != fips,                                # Clifton Forge city 51560, Bedford city 51515, ...
           fips = fold_alaska(fix_old_fips(fips))) |>
    arrange(fips, year, retired_code) |>                                              # a rate or a median cannot be added: the surviving county's own row wins
    distinct(fips, year, .keep_all = TRUE) |>
    select(-retired_code)
  LOCAL_SOURCES <- rbind(LOCAL_SOURCES, data.frame(source = "Census SAIPE", files = 1, years = paste(range(saipe$year), collapse = "-"),
                                                   counties = n_distinct(saipe$fips), note = "poverty rate, all ages; median household income"))
} else {
  saipe <- data.frame(fips = character(), year = integer(), poverty_rate = numeric(), median_hh_income = numeric(), poverty_count = numeric())
  cat("  no SAIPE: put CENSUS_API_KEY in .Renviron, or save saipe.csv into", LOCAL_DIR, "\n")   ## LOOK
}
check(nrow(saipe) > 0, "L1-LE-05", "Census SAIPE read (from the API or saipe.csv)", nrow(saipe), "> 0", soft = TRUE)

## M11.6  House prices: FHFA ---------------------------------------------------------------------------
## WHAT: FHFA's annual all-transactions house price index for counties
## (hpi_at_county.xlsx; older name HPI_AT_BDL_county.xlsx; a .csv works too).
## The header row is found by its "FIPS" cell. hpi = the index; hpi_change_pct
## = FHFA's annual change. FHFA marks a missing value with ".": empty here.
## CHECK: the national median change by year (R10-02).
block("M11.6", "House prices: FHFA")
fhfa_file <- list.files(LOCAL_DIR, pattern = "hpi.*county.*\\.(xlsx|csv)$", full.names = TRUE, ignore.case = TRUE)[1]
if (!is.na(fhfa_file)) {
  register_input(fhfa_file, "https://www.fhfa.gov/data/hpi/datasets", how = "saved by hand")
  cells <- if (grepl("xlsx$", fhfa_file, ignore.case = TRUE)) as.data.frame(readxl::read_excel(fhfa_file, col_names = FALSE, col_types = "text", .name_repair = "minimal")) else
    read_text_file(fhfa_file, header = FALSE)
  header_row <- which(apply(cells, 1, function(row) any(grepl("^FIPS", trimws(row), ignore.case = TRUE))))[1]
  if (is.na(header_row)) stop(basename(fhfa_file), ": no header row with a FIPS column")
  names(cells) <- trimws(as.character(unlist(cells[header_row, ])))
  cells <- cells[-(1:header_row), ]
  fips_column   <- grep("^FIPS", names(cells), value = TRUE, ignore.case = TRUE)[1]
  year_column   <- grep("^Year$", names(cells), value = TRUE, ignore.case = TRUE)[1]
  hpi_column    <- grep("^HPI$", names(cells), value = TRUE, ignore.case = TRUE)[1]
  change_column <- grep("^Annual Change", names(cells), value = TRUE, ignore.case = TRUE)[1]
  fips_number <- suppressWarnings(as.integer(cells[[fips_column]]))
  fhfa <- data.frame(fips = sprintf("%05d", fips_number), year = suppressWarnings(as.integer(cells[[year_column]])),
                     hpi = suppressWarnings(as.numeric(cells[[hpi_column]])),
                     hpi_change_pct = if (!is.na(change_column)) suppressWarnings(as.numeric(cells[[change_column]])) else NA_real_)
  fhfa <- fhfa[!is.na(fips_number), ] |>
    filter(!is.na(year), !fips %in% "02066") |>
    mutate(retired_code = fix_old_fips(fips) != fips,
           fips = fold_alaska(fix_old_fips(fips))) |>
    arrange(fips, year, retired_code) |>                                              # an index cannot be added: the surviving county's own row wins
    distinct(fips, year, .keep_all = TRUE) |>
    select(-retired_code)
  LOCAL_SOURCES <- rbind(LOCAL_SOURCES, data.frame(source = "FHFA house price index", files = 1, years = paste(range(fhfa$year, na.rm = TRUE), collapse = "-"),
                                                   counties = n_distinct(fhfa$fips), note = "all transactions, counties (developmental index)"))
} else {
  fhfa <- data.frame(fips = character(), year = integer(), hpi = numeric(), hpi_change_pct = numeric())
  cat("  no FHFA file: save hpi_at_county.xlsx from fhfa.gov/data/hpi/datasets into", LOCAL_DIR, "\n")   ## LOOK
}
check(nrow(fhfa) > 0, "L1-LE-06", "the FHFA county house price index is in data/raw/local_economy", nrow(fhfa), "> 0", soft = TRUE)

## M11.7  county_year ------------------------------------------------------------------------------------
## WHAT: every county any source reports, every year from the panel's first
## to its last; each source joined by county and year; growth on the year
## before; the county's rural flags. A year a source does not cover is empty.
## CHECK: R10-01 (sources), R10-02 (national totals by year), R10-03 (rural vs
## other), R10-06 (county-years that match no county of today).
block("M11.7", "county_year")
all_places <- sort(unique(c(population$fips, laus$fips, qcew$fips, bea$fips, saipe$fips, fhfa$fips)))
county_year <- tidyr::expand_grid(fips = all_places, year = YEARS) |>
  left_join(population, by = c("fips", "year")) |>
  left_join(laus, by = c("fips", "year")) |>
  left_join(qcew, by = c("fips", "year")) |>
  left_join(bea, by = c("fips", "year")) |>
  left_join(saipe, by = c("fips", "year")) |>
  left_join(fhfa, by = c("fips", "year")) |>
  group_by(fips) |> arrange(year, .by_group = TRUE) |>
  mutate(pop_growth_pct  = 100 * (population / lag(population) - 1),
         jobs_growth_pct = 100 * (jobs / lag(jobs) - 1)) |>
  ungroup() |>
  left_join(county_series |> select(fips, county_name, state, rural24, rural13, is_state_or_dc), by = "fips") |>
  mutate(in_county_table = fips %in% county$fips,
         rural24 = if_else(substr(fips, 1, 2) == CONNECTICUT_FIPS & is.na(rural24), 0L, rural24)) |>
  filter(if_any(c(population, labor_force, jobs, personal_income_k, per_capita_income, poverty_rate, hpi), ~ !is.na(.x))) |>   # a place-year no source reports is dropped
  arrange(fips, year) |>
  as.data.frame()
LOCAL_RATES <- c("pop_growth_pct", "unemployment_rate", "jobs_growth_pct", "avg_weekly_wage", "per_capita_income",
                 "farm_income_share_pct", "poverty_rate", "median_hh_income", "hpi_change_pct")
cat("  county_year:", fmt(nrow(county_year)), "county-years,", n_distinct(county_year$fips), "places,", min(county_year$year), "to", max(county_year$year), "\n")   ## LOOK
review("R10-01", "The local-economy sources: what each gave", LOCAL_SOURCES,
       paste("Census population 2000 to the last estimate year (about 3,140 places); LAUS, QCEW, BEA, SAIPE and FHFA each from 2000 (or their first year) to their",
             "latest release -- a source missing here gave empty columns (its L1-LE line WARNs); about 3,140-3,220 counties each (Puerto Rico in LAUS and QCEW)"), n = 20)
national <- county_year |> filter(substr(fips, 1, 2) <= "56") |>
  group_by(year) |>
  summarise(population_m = round(sum(population, na.rm = TRUE) / 1e6, 2), labor_force_m = round(sum(labor_force, na.rm = TRUE) / 1e6, 2),
            unemployment_rate = round(100 * sum(unemployed, na.rm = TRUE) / sum(labor_force, na.rm = TRUE), 2),
            jobs_m = round(sum(jobs, na.rm = TRUE) / 1e6, 2), personal_income_bn = round(sum(personal_income_k, na.rm = TRUE) / 1e6, 0),
            median_poverty_rate = round(median(poverty_rate, na.rm = TRUE), 1), median_hpi_change = round(median(hpi_change_pct, na.rm = TRUE), 1),
            .groups = "drop")
review("R10-02", "National totals by year from county_year (50 states + DC)", national,
       paste("population 282.2m (2000), 309.3m (2010), 331.5m (2020), about 340m (2024); unemployment 4.0% (2000), 9.6% (2010), 3.7% (2019), 8.1% (2020),",
             "about 4.0% (2024); QCEW jobs about 130m (2000) and 157m (2024); personal income about $8,600bn (2000) and $24,000bn+ (2024);",
             "the county median poverty rate around 12-17%; house prices up most years, down 2008-2011; 0 where a source is missing"), n = 40)
## the latest year every source that was read covers (the sources publish at different times)
years_with_all <- county_year |> group_by(year) |>
  summarise(has_all = all(c(any(!is.na(population)), nrow(laus) == 0 | any(!is.na(unemployment_rate)), nrow(qcew) == 0 | any(!is.na(jobs)),
                            nrow(bea) == 0 | any(!is.na(per_capita_income)), nrow(saipe) == 0 | any(!is.na(poverty_rate)), nrow(fhfa) == 0 | any(!is.na(hpi)))),
            .groups = "drop")
REVIEW_YEAR <- if (any(years_with_all$has_all)) max(years_with_all$year[years_with_all$has_all]) else max(county_year$year[!is.na(county_year$population)])
cat("  the latest year every source read covers:", REVIEW_YEAR, "(R10-03 and R10-04 show it)\n")   ## LOOK
review("R10-03", paste("The local economy in", REVIEW_YEAR, "(the latest year every source covers): rural counties vs other (numbers_summary over counties, 50 states + DC)"),
       numbers_summary(county_year |> filter(year == REVIEW_YEAR, substr(fips, 1, 2) <= "56", !is.na(rural24)), LOCAL_RATES, by = "rural24"),
       paste("rural counties: higher unemployment and poverty, lower income per head, wage and median household income, population growth near zero",
             "or negative in many, a larger farm income share (negative in a few: farm losses), house prices rising less; no impossible value"), n = 40)
unmatched_places <- county_year |> filter(!in_county_table) |> group_by(fips) |>
  summarise(years = paste(range(year), collapse = "-"), sources = paste(unique(c(if (any(!is.na(population))) "population", if (any(!is.na(labor_force))) "LAUS",
                                                                                  if (any(!is.na(jobs))) "QCEW", if (any(!is.na(per_capita_income))) "BEA",
                                                                                  if (any(!is.na(poverty_rate))) "SAIPE", if (any(!is.na(hpi))) "FHFA")), collapse = " "),
            .groups = "drop")
review("R10-06", "Places in county_year that match no county of today's county table",
       if (nrow(unmatched_places) > 0) unmatched_places else data.frame(note = "every place matches a county"),
       paste("only: Connecticut's eight old counties (09001-09015) up to the year each source moved to the planning regions; the Alaska areas split in",
             "2007-2008 (02232, 02280, 02201) in the years a source still reports them; a source's statewide 'unknown county' if it has one -- nothing else"), n = 40)
check(!any(duplicated(county_year[, c("fips", "year")])), "L2-LE-01", "county_year: one row per county per year")
pop_check <- county |> filter(is_state_or_dc, !is_folded, !fips %in% names(ALASKA_FOLD), substr(fips, 1, 2) != CONNECTICUT_FIPS) |>
  select(fips, pop2010, pop2019, pop2024) |>
  left_join(county_year |> filter(year == 2010) |> select(fips, p10 = population), by = "fips") |>
  left_join(county_year |> filter(year == 2019) |> select(fips, p19 = population), by = "fips") |>
  left_join(county_year |> filter(year == 2024) |> select(fips, p24 = population), by = "fips")
pop_agrees <- with(pop_check, (is.na(pop2010) | pop2010 == p10) & (is.na(pop2019) | pop2019 == p19) & (is.na(pop2024) | pop2024 == p24))
check(mean(pop_agrees, na.rm = TRUE) == 1, "L4-LE-01", "county_year population for 2010, 2019 and 2024 equals the county table's (same Census files)",
      sum(!pop_agrees, na.rm = TRUE), 0)
check(mean(!is.na(county_year$population[county_year$year %in% 2000:2024 & substr(county_year$fips, 1, 2) <= "56" & county_year$in_county_table &
                                         substr(county_year$fips, 1, 2) != CONNECTICUT_FIPS])) > 0.99, "L3-LE-01",
      "population for over 99% of county-years 2000-2024 (50 states + DC, Connecticut aside) (%)",
      round(100 * mean(!is.na(county_year$population[county_year$year %in% 2000:2024 & substr(county_year$fips, 1, 2) <= "56" & county_year$in_county_table &
                                                       substr(county_year$fips, 1, 2) != CONNECTICUT_FIPS])), 2), "> 99")

## M11.8  cu_year: each credit union's local economy -------------------------------------------------
## WHAT: each credit union's last report of each year (December, or its last
## report that year). hq_* = the county_year values of its headquarters county.
## ow_* = OFFICE-WEIGHTED: the average over the counties of its offices that
## quarter, each county weighted by its share of the credit union's offices
## (in_cr offices placed in a county; weights re-scaled over the counties that
## have a value). Offices exist from 2010Q3, so ow_* is empty before. Then the
## bank entries and exits of the headquarters county that year (bank_flows).
## CHECK: one row per credit union and year (L2-LE-02); as many as cr's
## credit-union-years (L4-LE-02); the office-weighted vs headquarters numbers (R10-04).
block("M11.8", "cu_year: each credit union's local economy")
cu_year <- cr |>
  mutate(year = quarter_year(qidx)) |>
  arrange(cu_number, desc(qidx)) |>
  distinct(cu_number, year, .keep_all = TRUE) |>                                   # the last report of each year
  arrange(cu_number, year) |>
  select(cu_number, year, qidx, fips, rural, scope, assets_tot, members)
hq_values <- county_year |> select(fips, year, all_of(LOCAL_RATES))
names(hq_values)[-(1:2)] <- paste0("hq_", LOCAL_RATES)
cu_year <- cu_year |> left_join(hq_values, by = c("fips", "year"))
office_weights <- sites |>
  filter(in_cr, !foreign, !island_area, !is.na(fips)) |>
  inner_join(cu_year |> select(cu_number, qidx, year), by = c("cu_number", "qidx")) |>
  count(cu_number, year, fips, name = "offices") |>
  group_by(cu_number, year) |>
  mutate(weight = offices / sum(offices), offices_total = sum(offices), counties_with_offices = n()) |>
  ungroup()
weighted <- office_weights |> left_join(county_year |> select(fips, year, all_of(LOCAL_RATES)), by = c("fips", "year"))
ow_values <- weighted |> distinct(cu_number, year, offices_total, counties_with_offices)
for (rate in LOCAL_RATES) {
  one_rate <- weighted |>
    filter(!is.na(.data[[rate]])) |>
    group_by(cu_number, year) |>
    summarise(value = sum(weight * .data[[rate]]) / sum(weight), .groups = "drop")
  names(one_rate)[3] <- paste0("ow_", rate)
  ow_values <- ow_values |> left_join(one_rate, by = c("cu_number", "year"))
}
cu_year <- cu_year |>
  left_join(ow_values, by = c("cu_number", "year")) |>
  left_join(bank_flows |> select(fips, year, hq_banks = banks, hq_bank_offices = bank_offices, hq_banks_entering = banks_entering,
                                 hq_banks_entering_de_novo = banks_entering_de_novo, hq_banks_leaving = banks_leaving,
                                 hq_bank_offices_opened = offices_opened, hq_bank_offices_closed = offices_closed), by = c("fips", "year")) |>
  arrange(cu_number, year) |>
  as.data.frame()
cat("  cu_year:", fmt(nrow(cu_year)), "credit-union-years; with office weights:", fmt(sum(!is.na(cu_year$offices_total))), "\n")   ## LOOK
review("R10-04", paste("Headquarters county vs office-weighted local economy, rural credit unions,", REVIEW_YEAR, "(numbers_summary)"),
       numbers_summary(cu_year |> filter(year == REVIEW_YEAR, rural == 1), c("hq_unemployment_rate", "ow_unemployment_rate", "hq_per_capita_income", "ow_per_capita_income",
                                                                            "hq_poverty_rate", "ow_poverty_rate", "counties_with_offices")),
       paste("office-weighted values close to the headquarters values for most rural credit unions (most have all their offices in one or two counties:",
             "counties_with_offices median 1); the largest differences for credit unions with offices in a metro area; ow_* empty only where the credit union",
             "has no placed office that quarter"), n = 20)
check(!any(duplicated(cu_year[, c("cu_number", "year")])), "L2-LE-02", "cu_year: one row per credit union per year")
check(nrow(cu_year) == nrow(distinct(cr |> mutate(year = quarter_year(qidx)), cu_number, year)), "L4-LE-02",
      "cu_year has one row for every credit-union-year in cr", nrow(cu_year))
check(all(abs(office_weights |> group_by(cu_number, year) |> summarise(w = sum(weight), .groups = "drop") |> pull(w) - 1) < 1e-9), "L4-LE-03",
      "office weights add up to 1 for every credit union and year")

## M11.9  Describe every column ----------------------------------------------------------------------
block("M11.9", "Codebook lines")
COUNTY_YEAR_MEANINGS <- c(
  fips = "county FIPS (retired codes mapped, Alaska folded; Connecticut's old counties and the Alaska areas split in 2007-2008 kept where a source reports them)",
  year = "calendar year (population: 1 July; LAUS, QCEW, BEA, SAIPE, FHFA: annual)",
  population = "resident population, 1 July (Census population estimates)", pop_source = "intercensal 2000-2010 / vintage 2019 / vintage 2024",
  labor_force = "civilian labour force, annual average (BLS LAUS)", employed = "employed, annual average (BLS LAUS)", unemployed = "unemployed, annual average (BLS LAUS)",
  unemployment_rate = "100 x unemployed / labour force (BLS LAUS)",
  establishments = "establishments, annual average, all industries, all ownerships (BLS QCEW)", jobs = "employment, annual average (BLS QCEW)",
  wages_total = "total annual wages, dollars (BLS QCEW)", avg_weekly_wage = "wages_total / jobs / 52, dollars",
  personal_income_k = "personal income, $ thousands (BEA CAINC1 line 1; empty for the counties of a BEA combined area)",
  population_bea = "population as BEA counts it (CAINC1 line 2)", farm_proprietors_income_k = "farm proprietors' income, $ thousands (BEA CAINC4 line 71; can be negative)",
  per_capita_income = "per-capita personal income, dollars (1,000 x personal_income_k / population_bea; the combined area's value for its counties)",
  bea_combined = "TRUE if the BEA values come from a combined area (an independent city with its county; Maui + Kalawao)",
  farm_income_share_pct = "100 x farm_proprietors_income_k / personal_income_k",
  poverty_rate = "people in poverty, all ages, percent (Census SAIPE)", median_hh_income = "median household income, dollars (Census SAIPE)",
  poverty_count = "people in poverty, all ages (Census SAIPE)", hpi = "house price index, all transactions (FHFA)", hpi_change_pct = "annual change of the index, percent (FHFA)",
  pop_growth_pct = "population growth on the year before, percent (2020 compares vintage 2024 with vintage 2019: a break)",
  jobs_growth_pct = "QCEW job growth on the year before, percent", county_name = "county name (county table)", state = "state postal code",
  rural24 = "statutory rural flag, 2024 codes (Connecticut 0)", rural13 = "statutory rural flag, 2013 codes", is_state_or_dc = "TRUE for the 50 states + DC",
  in_county_table = "TRUE if fips is a county of today's county table")
for (column in names(COUNTY_YEAR_MEANINGS)) describe_field("county_year", column, COUNTY_YEAR_MEANINGS[[column]], "Census PEP, BLS LAUS and QCEW, BEA, Census SAIPE, FHFA", "M11")
CU_YEAR_MEANINGS <- c(cu_number = "NCUA charter number", year = "calendar year", qidx = "the report used: the credit union's last of the year (December, or its last report)",
  fips = "headquarters county at that report", rural = "rural flag at that report", scope = "state_or_dc / puerto_rico / island_area",
  assets_tot = "total assets at that report", members = "members at that report",
  offices_total = "the credit union's offices placed in a county that quarter (2010Q3 on)", counties_with_offices = "counties holding those offices",
  hq_banks = "banks with a counted office in the headquarters county (SOD of that year, 30 June)", hq_bank_offices = "counted bank offices there",
  hq_banks_entering = "banks entering the headquarters county that year (bank_flows)", hq_banks_entering_de_novo = "of them new banks",
  hq_banks_leaving = "banks leaving the headquarters county that year", hq_bank_offices_opened = "bank offices opened there that year",
  hq_bank_offices_closed = "bank offices closed there that year")
for (rate in LOCAL_RATES) {
  CU_YEAR_MEANINGS[paste0("hq_", rate)] <- paste0(rate, " of the headquarters county (county_year)")
  CU_YEAR_MEANINGS[paste0("ow_", rate)] <- paste0(rate, " averaged over the counties of the credit union's offices, weighted by their share of its offices (2010Q3 on)")
}
for (column in names(CU_YEAR_MEANINGS)) describe_field("cu_year", column, CU_YEAR_MEANINGS[[column]], "cr, sites, county_year, bank_flows", "M11")

finish_script(c("county_year", "cu_year", "LOCAL_SOURCES", "LOCAL_RATES", "REVIEW_YEAR"))
cat("\nNext: 11_membership.R\n")
