## ============================================================================
## 02_counties.R  (module M1)  --  the county table
## ============================================================================
## WHAT THIS SCRIPT MAKES
##   county          ONE ROW PER COUNTY (the 50 states + DC, Puerto Rico, and the
##                   island areas that ERS classifies) with
##                     - the rural flag under both ERS vintages (2024 and 2013)
##                     - the adjacency class inside the rural set
##                     - the Federal Reserve community class (desert thresholds)
##                     - population (2010, 2016, 2019, 2020, 2024), land area, a point
##                     - the USDA-ERS County Typology flags (farming-dependent, ...)
##                   plus ONE extra row, 02261, standing for the two Alaska
##                   successor counties in every time series (geography.R)
##   county_series   the same without the two Alaska successors: what every
##                   TIME-SERIES table (cr, sites, banks) joins to
##
## INPUTS  ERS Urban Influence Codes 2024 (csv) and 2013 (xls); ERS County
##         Typology 2025 (saved by hand); Census population files 2010-2019 and
##         2020-2024; Census county gazetteer 2023. download_file() fetches and
##         registers each one, or uses the copy already in data/raw.
## RUN     after 01_setup.R, block by block. Takes a minute.
## ============================================================================

start_script("02_counties")

## M1.1  ERS Urban Influence Codes, 2024 vintage ---------------------------------
## WHAT: the 2024 file is "long": one row per county per attribute (the code,
## the 2020 population, a description). The reader also accepts a "wide"
## file (one column per attribute), in case ERS changes the layout.
## CHECK: the attributes printed include UIC_2024 and Population_2020.
block("M1.1", "ERS Urban Influence Codes 2024")
uic_2024_file <- download_file("https://www.ers.usda.gov/media/6182/2024-urban-influence-codes.csv",
                               file.path(CACHE_DIR, "2024-urban-influence-codes.csv"))
uic_2024_raw <- read_text_file(uic_2024_file, latin1 = TRUE) |> clean_names()
cat("  columns:", paste(names(uic_2024_raw), collapse = ", "), "\n")                          ## LOOK
fips_column_2024 <- names(uic_2024_raw)[grepl("fips", names(uic_2024_raw))][1]

if ("attribute" %in% names(uic_2024_raw)) {
  cat("  layout: LONG. Attributes:", paste(unique(uic_2024_raw$attribute), collapse = ", "), "\n")   ## LOOK
  uic_2024_raw$attribute <- tolower(uic_2024_raw$attribute)
  codes_2024 <- uic_2024_raw |>
    filter(attribute == "uic_2024") |>
    transmute(fips = sprintf("%05d", as.integer(.data[[fips_column_2024]])),
              state, county_name, uic24 = suppressWarnings(as.integer(value)))
  population_2020 <- uic_2024_raw |>
    filter(attribute == "population_2020") |>
    transmute(fips = sprintf("%05d", as.integer(.data[[fips_column_2024]])), pop2020 = as.numeric(value))
  codes_2024 <- codes_2024 |> left_join(population_2020, by = "fips")
} else {
  cat("  layout: WIDE\n")                                                                       ## LOOK
  codes_2024 <- uic_2024_raw |>
    transmute(fips = sprintf("%05d", as.integer(.data[[fips_column_2024]])), state, county_name,
              uic24 = suppressWarnings(as.integer(uic_2024)), pop2020 = as.numeric(population_2020))
}
unclassified_2024 <- codes_2024 |> filter(is.na(uic24))
look(unclassified_2024, "rows of the 2024 file WITHOUT a code (ERS leaves two American Samoa units unclassified)")   ## LOOK
codes_2024 <- codes_2024 |>
  filter(!is.na(uic24)) |>
  mutate(rural24   = is_rural_2024(uic24),
         adj_class = if_else(rural24 == 1, unname(ADJACENCY_CLASS_2024[as.character(uic24)]), NA_character_),
         fed_class = fed_class_from_uic24(uic24))
review("R02-01", "2024 Urban Influence Codes: counties per code",
       codes_2024 |> mutate(scope = ifelse(is_state_or_dc_fips(fips), "50 states + DC", "territories")) |>
         count(scope, uic24) |> tidyr::pivot_wider(names_from = scope, values_from = n, values_fill = 0) |>
         mutate(label = UIC_2024_LABELS[as.character(uic24)], rural = is_rural_2024(uic24)),
       "nine codes; rural = 1 exactly for codes 3, 6, 7, 8 and 9; the 50 states + DC column matches ERS's published 2024 table (M1.7 also tests it)")

## M1.2  ERS Urban Influence Codes, 2013 vintage --------------------------------
## WHAT: the 2013 file is a spreadsheet, one row per county, on the 2013
## geography. Retired codes are moved to their current code (Shannon SD ->
## Oglala Lakota, Wade Hampton AK -> Kusilvak) so those counties keep their
## 2013 code. If the current code is ALSO in the file (Bedford city VA ->
## Bedford County, both listed), the current county keeps its own code and
## the retired row is dropped -- so no county is ever counted twice.
## CHECK: the lists of moved and dropped rows, and of 2024 counties left
## without a 2013 code (expect: Connecticut's nine planning regions and the
## two Alaska successors, which time series cover through the folded 02261).
block("M1.2", "ERS Urban Influence Codes 2013")
uic_2013_file <- download_file("https://www.ers.usda.gov/media/6183/2013-urban-influence-codes.xls",
                               file.path(CACHE_DIR, "2013-urban-influence-codes.xls"))
uic_2013_raw <- readxl::read_excel(uic_2013_file, col_types = "text") |> as.data.frame() |> clean_names()
cat("  columns:", paste(names(uic_2013_raw), collapse = ", "), "| rows:", nrow(uic_2013_raw), "\n")   ## LOOK
codes_2013_all <- uic_2013_raw |>
  transmute(fips_in_file = sprintf("%05d", as.integer(fips)),
            uic13 = as.integer(uic_2013)) |>
  filter(!is.na(uic13)) |>
  mutate(fips = fix_old_fips(fips_in_file),
         moved = fips != fips_in_file,
         target_also_in_file = moved & fips %in% fips_in_file)
look(codes_2013_all |> filter(moved), "2013 rows whose code was retired (moved to the current code unless the current code is also listed)")   ## LOOK
codes_2013 <- codes_2013_all |>
  filter(!target_also_in_file) |>
  mutate(rural13 = is_rural_2013(uic13)) |>
  select(fips, uic13, rural13)
check(!any(duplicated(codes_2013$fips)), "L2-CTY-07", "one 2013 code per county after moving retired codes (no county counted twice)",
      sum(duplicated(codes_2013$fips)), 0)
no_2013 <- codes_2024 |> filter(is_state_or_dc_fips(fips), !fips %in% codes_2013$fips) |> select(fips, state, county_name, uic24)
review("R02-02", "Counties of the 50 states + DC with no 2013 code", no_2013,
       "only Connecticut's nine planning regions (091x0) and Alaska's 02063 and 02066 (time series use the folded 02261, which has its 2013 code)")

## M1.3  ERS County Typology Codes, 2025 edition ----------------------------------
## WHAT: the typology file is long (county x attribute), with a year on each
## attribute name (High_Farming_2025, Persistent_Poverty_1721, ...). Each study
## flag is found by a pattern at the START of the name; every attribute ERS
## supplies is printed, and which one each flag was taken from. The farming
## flag is High_Farming_* (the farming-dependent designation the Part 2 maps used).
## CHECK: every flag found; farming-dependent counties a few hundred (444 in the 2015 edition).
block("M1.3", "ERS County Typology 2025")
typology_file <- file.path(CACHE_DIR, "erscountytypology2025edition.csv")
need_file(typology_file, "download the ERS County Typology Codes, 2025 edition (CSV) from ers.usda.gov/data-products/county-typology-codes and save it under this name")
if (looks_like_a_web_page(typology_file)) stop(typology_file, " is a web page (a proxy block page), not the CSV. Save it again.")
register_input(typology_file, "https://www.ers.usda.gov/data-products/county-typology-codes", how = "saved by hand")
typology_raw <- read_text_file(typology_file, latin1 = TRUE, fill = TRUE) |> clean_names()
fips_column_typology <- names(typology_raw)[grepl("fips", names(typology_raw))][1]
typology_raw <- typology_raw |>
  mutate(fips = sprintf("%05d", suppressWarnings(as.integer(.data[[fips_column_typology]]))),
         attribute_key = tolower(gsub("[^A-Za-z0-9]+", "_", attribute)),
         flag_value = suppressWarnings(as.integer(value))) |>
  filter(fips != "   NA")
cat("  attributes ERS supplies:", paste(unique(typology_raw$attribute_key), collapse = ", "), "\n")   ## LOOK

TYPOLOGY_FLAGS <- c(                       # study flag = pattern at the start of the ERS attribute name
  farming                = "^high_farming",
  mining                 = "^high_mining|^mining",
  manufacturing          = "^high_manufactur|^manufactur",
  government             = "^high_government|^government|^high_federal|^federal",
  recreation             = "^high_recreation|^recreation",
  nonspecialized         = "^nonspecial",
  persistent_poverty     = "^persistent_poverty",
  population_loss        = "^population_loss",
  retirement_destination = "^retirement",
  low_employment         = "^low_employment",
  low_education          = "^low_education",
  housing_stress         = "^housing_stress"
)
typology <- data.frame(fips = unique(typology_raw$fips))
typology_source <- data.frame(flag = names(TYPOLOGY_FLAGS), taken_from = NA_character_, counties_flagged = NA_integer_)
for (flag_name in names(TYPOLOGY_FLAGS)) {
  matching <- sort(unique(typology_raw$attribute_key[grepl(TYPOLOGY_FLAGS[[flag_name]], typology_raw$attribute_key)]))
  if (length(matching) == 0) {
    typology[[flag_name]] <- NA_integer_
    next
  }
  one_flag <- typology_raw |>
    filter(attribute_key == matching[1]) |>
    distinct(fips, .keep_all = TRUE) |>
    select(fips, flag_value)
  names(one_flag)[2] <- flag_name
  typology <- left_join(typology, one_flag, by = "fips")
  typology_source$taken_from[typology_source$flag == flag_name]       <- paste(matching, collapse = " | ")
  typology_source$counties_flagged[typology_source$flag == flag_name] <- sum(typology[[flag_name]] == 1, na.rm = TRUE)
}
review("R02-03", "ERS County Typology 2025: each flag, its source attribute, counties flagged", typology_source,
       paste("taken_from filled for every type the 2025 edition publishes, and each flag taken from the attribute you expect (farming from High_Farming_2025, and so on);",
             "an empty taken_from means the file has no such attribute: housing_stress was a 2015-edition type, so check the ERS documentation before relying on it;",
             "farming-dependent a few hundred counties (444 in the 2015 edition); the other types a few hundred each"))

## M1.4  Population (Census bulk files, 50 states + DC) --------------------------------
## WHAT: county rows have SUMLEV "050". The estimate columns become numbers.
## The estimates do not cover Puerto Rico or the island areas.
block("M1.4", "Census population estimates")
pep_2010s_file <- download_file("https://www2.census.gov/programs-surveys/popest/datasets/2010-2019/counties/totals/co-est2019-alldata.csv",
                                file.path(CACHE_DIR, "co-est2019-alldata.csv"))
pep_2020s_file <- download_file("https://www2.census.gov/programs-surveys/popest/datasets/2020-2024/counties/totals/co-est2024-alldata.csv",
                                file.path(CACHE_DIR, "co-est2024-alldata.csv"))
pep_2010s <- read_text_file(pep_2010s_file, latin1 = TRUE) |>
  filter(SUMLEV == "050") |>
  transmute(fips = paste0(STATE, COUNTY), pop2010 = as.numeric(POPESTIMATE2010),
            pop2016 = as.numeric(POPESTIMATE2016), pop2019 = as.numeric(POPESTIMATE2019))
pep_2020s <- read_text_file(pep_2020s_file, latin1 = TRUE) |>
  filter(SUMLEV == "050") |>
  transmute(fips = paste0(STATE, COUNTY), pop2024 = as.numeric(POPESTIMATE2024))
cat("  counties in the 2010-2019 file:", nrow(pep_2010s), "| in the 2020-2024 file:", nrow(pep_2020s), "\n")   ## LOOK -- about 3,140 each

## M1.5  Land area and a point inside each county (Census gazetteer) -------------------
block("M1.5", "Census county gazetteer")
gazetteer_zip <- download_file("https://www2.census.gov/geo/docs/maps-data/data/gazetteer/2023_Gazetteer/2023_Gaz_counties_national.zip",
                               file.path(CACHE_DIR, "2023_Gaz_counties_national.zip"))
gazetteer_txt <- file.path(CACHE_DIR, "2023_Gaz_counties_national.txt")
if (!file.exists(gazetteer_txt)) unzip(gazetteer_zip, exdir = CACHE_DIR)
area <- read_text_file(gazetteer_txt, latin1 = TRUE) |>
  clean_names() |>
  transmute(fips = geoid, sqmi = as.numeric(aland_sqmi), lon = as.numeric(intptlong), lat = as.numeric(intptlat))
cat("  gazetteer counties:", nrow(area), "(50 states + DC + Puerto Rico; no island areas)\n")     ## LOOK -- about 3,222

## M1.6  Put the county table together ------------------------------------------------
## WHAT: the 2024 codes are the base (one row per current county). The 2013
## codes, the population, the area and the typology are joined on. Then ONE
## extra row is added for Valdez-Cordova (02261): time series fold the two
## 2019 successors into 02261, so they always find a county to join to.
block("M1.6", "The county table and county_series")
county <- codes_2024 |>
  left_join(codes_2013, by = "fips") |>
  left_join(pep_2010s,  by = "fips") |>
  left_join(pep_2020s,  by = "fips") |>
  left_join(area,       by = "fips") |>
  left_join(typology,   by = "fips") |>
  mutate(is_folded = FALSE)

successors <- county |> filter(fips %in% names(ALASKA_FOLD))
look(successors |> select(fips, county_name, uic24, rural24, pop2020), "the two Alaska successors of Valdez-Cordova")   ## LOOK
check(nrow(successors) == 2, "L2-CTY-00", "the 2024 file has the two Alaska successors 02063 and 02066", nrow(successors), 2)
larger_successor <- successors |> slice_max(pop2020, n = 1, with_ties = FALSE)
old_2013_row     <- codes_2013 |> filter(fips == "02261")
old_pep_row      <- pep_2010s  |> filter(fips == "02261")
folded_row <- data.frame(
  fips = "02261", state = "AK", county_name = "Valdez-Cordova Census Area (folded: Chugach + Copper River)",
  uic24 = larger_successor$uic24, pop2020 = sum(successors$pop2020, na.rm = TRUE),
  rural24 = is_rural_2024(larger_successor$uic24), adj_class = larger_successor$adj_class,
  fed_class = larger_successor$fed_class,
  uic13   = if (nrow(old_2013_row) == 1) old_2013_row$uic13   else NA_integer_,
  rural13 = if (nrow(old_2013_row) == 1) old_2013_row$rural13 else NA_integer_,
  pop2010 = if (nrow(old_pep_row) == 1) old_pep_row$pop2010 else NA_real_,
  pop2016 = if (nrow(old_pep_row) == 1) old_pep_row$pop2016 else NA_real_,
  pop2019 = if (nrow(old_pep_row) == 1) old_pep_row$pop2019 else NA_real_,
  pop2024 = sum(successors$pop2024, na.rm = TRUE), sqmi = sum(successors$sqmi, na.rm = TRUE),
  lon = mean(successors$lon), lat = mean(successors$lat), is_folded = TRUE)
for (flag_name in names(TYPOLOGY_FLAGS)) {
  folded_row[[flag_name]] <- as.integer(any(successors[[flag_name]] == 1, na.rm = TRUE))
}
county <- county |>
  bind_rows(folded_row) |>
  mutate(fips_series    = fold_alaska(fips),
         density        = pop2024 / sqmi,
         is_state_or_dc = is_state_or_dc_fips(fips),
         scope          = case_when(is_state_or_dc_fips(fips)   ~ "state_or_dc",
                                    substr(fips, 1, 2) == "72"  ~ "puerto_rico",
                                    TRUE                         ~ "island_area"),
         ct             = substr(fips, 1, 2) == CONNECTICUT_FIPS) |>
  select(fips, fips_series, is_folded, state, county_name, scope, is_state_or_dc, ct,
         uic24, rural24, adj_class, fed_class, uic13, rural13,
         pop2010, pop2016, pop2019, pop2020, pop2024, sqmi, density, lon, lat, everything()) |>
  arrange(fips)
county_series <- county |> filter(fips == fips_series)
cat("  county:", nrow(county), "rows | county_series:", nrow(county_series), "rows\n")          ## LOOK
review("R02-04", "County rows by scope and rural flag", county |> count(scope, rural24),
       "state_or_dc: 1,557 rural = the 1,556 rural counties + the folded Alaska row 02261 (Chugach and Copper River are both rural), and 1,588 others: 3,145 rows = 3,144 county equivalents (Connecticut as its 9 planning regions) + 02261; puerto_rico: 78 municipios (7 rural on the 2024 codes); island_area: the rows ERS classifies")
review("R02-05", "Population and land area by scope (numbers_summary)",
       numbers_summary(county |> filter(!is_folded), c("pop2010", "pop2019", "pop2020", "pop2024", "sqmi", "density"), by = "scope"),
       paste("state_or_dc: pop2020 about 331.4 million (2020 Census) and pop2024 about 340.1 million (2024 estimate), no empty rows;",
             "pop2010 and pop2019 empty on 11 rows -- Connecticut's 9 planning regions (those estimates use its 8 old counties) and Chugach and Copper River (their older numbers sit on the folded row 02261, left out here) --",
             "so their totals lack Connecticut: about 305.7 and 324.7 million (US 309.3 and 328.2 million less about 3.6 million);",
             "no zero or negative land area; Puerto Rico and the island areas: no Census estimates (empty), only pop2020 where ERS carries it"), n = 30)
look(county |> filter(scope == "island_area") |> select(fips, state, county_name, uic24, rural24),
     "island-area county equivalents (the Virgin Islands and Guam hold rural credit unions)")   ## LOOK

## M1.7  CHECKS ----------------------------------------------------------------------------
block("M1.7", "Checks on the county table")
real_counties <- county |> filter(is_state_or_dc, !is_folded)            # 50 states + DC, current geography
territories   <- county |> filter(!is_state_or_dc)
check(!any(duplicated(county$fips)), "L2-CTY-01", "fips unique")
check(all(nchar(county$fips) == 5), "L2-CTY-02", "fips are five characters")
check(all(!is.na(county$uic24)), "L2-CTY-03", "every row has a 2024 code")
check(all(!is.na(county$adj_class[county$rural24 == 1])), "L2-CTY-04", "every rural county has an adjacency class")
check(all(!is.na(county$fed_class)), "L2-CTY-05", "every county has a Fed community class")
check(sum(county$is_folded) == 1 && county$fips[county$is_folded] == "02261", "L2-CTY-06", "exactly one folded Alaska row, 02261")

benchmark <- ERS_PUBLISHED_COUNTS_2024 |>
  left_join(real_counties |> count(uic24, name = "observed"), by = c("uic" = "uic24"))
look(benchmark, "50 states + DC: counties per 2024 code, this build vs ERS's published table")   ## LOOK
check(isTRUE(all(benchmark$observed == benchmark$expected)), "L3-CTY-01",
      "2024 code counts match ERS's published counts for every code (50 states + DC)",
      paste(benchmark$observed, collapse = "/"), paste(benchmark$expected, collapse = "/"))
check_expected("rural_counties_2024", sum(real_counties$rural24), "L3-CTY-02")
benchmark_territories <- ERS_PUBLISHED_COUNTS_2024_TERRITORIES |>
  left_join(territories |> count(uic24, name = "observed"), by = c("uic" = "uic24")) |>
  mutate(observed = coalesce(observed, 0L))
check(isTRUE(all(benchmark_territories$observed == benchmark_territories$expected)), "L3-CTY-10",
      "2024 code counts match ERS's published counts for Puerto Rico and the island areas",
      paste(benchmark_territories$observed, collapse = "/"), paste(benchmark_territories$expected, collapse = "/"))
check(sum(county$rural24[county$ct]) + sum(county$rural13[county$ct], na.rm = TRUE) == 0, "L3-CTY-04",
      "no Connecticut geography is rural under either vintage")
non_ct <- real_counties |> filter(!ct)
check(mean(!is.na(non_ct$rural13)) > 0.99, "L3-CTY-05", "2013 code found for essentially every non-CT county (%)",
      round(100 * mean(!is.na(non_ct$rural13)), 2))
check(mean(!is.na(non_ct$pop2024)) > 0.99, "L3-CTY-06", "2024 population found for essentially every non-CT county (%)",
      round(100 * mean(!is.na(non_ct$pop2024)), 2))
status <- real_counties |>
  filter(!is.na(rural13)) |>
  summarise(changed = sum(rural13 != rural24), lost = sum(rural13 == 1 & rural24 == 0), gained = sum(rural13 == 0 & rural24 == 1))
look(status, "rural status 2013 codes -> 2024 codes (50 states + DC)")                           ## LOOK
check_expected("rural_status_changes",     status$changed, "L3-CTY-07")
check_expected("rural_lost_2013_to_2024",   status$lost,   "L3-CTY-11")
check_expected("rural_gained_2013_to_2024", status$gained, "L3-CTY-12")
n_farming <- sum(real_counties$farming == 1, na.rm = TRUE)
check(n_farming > 300 & n_farming < 600, "L3-CTY-08", "farming-dependent counties a few hundred (444 in the 2015 edition)", n_farming, "300-600", soft = TRUE)
check(all(!is.na(real_counties$sqmi)) & all(real_counties$sqmi > 0, na.rm = TRUE), "L3-CTY-09", "every county has a positive land area")
check_expected("rural_pop2020_millions", round(sum(real_counties$pop2020[real_counties$rural24 == 1], na.rm = TRUE) / 1e6, 2), "L3-CTY-03")
assert_geography(county, "02_counties.R")
review("R02-06", "Rural counties by adjacency class, and every county by Fed community class",
       bind_rows(real_counties |> filter(rural24 == 1) |> count(class = adj_class) |> mutate(table = "rural counties: adjacency class"),
                 real_counties |> count(class = fed_class) |> mutate(table = "all counties: Fed community class")) |> select(table, class, n),
       "the adjacency classes add up to 1,556; the Fed classes add up to every county of the 50 states + DC and follow geography.R (UIC 1 urban, 2 miles; UIC 4 suburban, 5 miles; every other code rural, 10 miles)")
review("R02-07", "Counties and rural counties per state (50 states + DC, 2024 and 2013 codes)",
       real_counties |> group_by(state) |>
         summarise(counties = n(), rural_2024 = sum(rural24), rural_2013 = sum(rural13, na.rm = TRUE),
                   rural_pop2020_k = round(sum(pop2020[rural24 == 1], na.rm = TRUE) / 1000), .groups = "drop"),
       "no rural county in Connecticut, DC, New Jersey or Rhode Island; the large rural states (Texas, Georgia, Kansas, Kentucky, Missouri, Nebraska, ...) lead; no state's rural count jumps implausibly between the 2013 and 2024 codes", n = 60)

## M1.8  Describe every column (the codebook is generated from these lines) -------------
block("M1.8", "Codebook lines")
describe_field("county", "fips",           "5-digit county FIPS code, current (2023) vintage; plus one folded row 02261", "ERS 2024 UIC file", "M1")
describe_field("county", "fips_series",    "the code a time series uses: 02063 and 02066 (Alaska, 2019 split) become 02261; otherwise equal to fips", "derived (geography.R)", "M1")
describe_field("county", "is_folded",      "TRUE only for the 02261 row that stands for Chugach + Copper River in time series", "derived", "M1")
describe_field("county", "state",          "state postal abbreviation", "ERS 2024 UIC file", "M1")
describe_field("county", "county_name",    "county name as ERS writes it", "ERS 2024 UIC file", "M1")
describe_field("county", "scope",          "state_or_dc / puerto_rico / island_area", "derived (geography.R)", "M1")
describe_field("county", "is_state_or_dc", "TRUE for the 50 states + DC (state FIPS 56 or less)", "derived", "M1")
describe_field("county", "ct",             "TRUE for Connecticut, which is never rural under either vintage", "derived", "M1")
describe_field("county", "uic24",          "USDA-ERS Urban Influence Code, 2024 vintage (1-9)", "ERS 2024 UIC file", "M1")
describe_field("county", "rural24",        "1 if uic24 is 3, 6, 7, 8 or 9: the statutory rural definition, 2024 vintage (12 CFR 1026.35)", "derived (geography.R)", "M1")
describe_field("county", "adj_class",      "rural counties: adjacent to large metro / adjacent to small metro / remote micropolitan / remote", "derived (geography.R)", "M1")
describe_field("county", "fed_class",      "Fed community class for the desert thresholds: uic24 1 = urban (2 mi), 4 = suburban (5 mi), 2,3,5-9 = rural (10 mi). NOT the statutory flag", "derived (geography.R)", "M1")
describe_field("county", "uic13",          "USDA-ERS Urban Influence Code, 2013 vintage (1-12); retired codes moved to the current county; empty for Connecticut planning regions", "ERS 2013 UIC file", "M1")
describe_field("county", "rural13",        "1 if uic13 is 4, 6, 7, 8, 9, 10, 11 or 12: the statutory rural definition, 2013 vintage", "derived (geography.R)", "M1")
describe_field("county", "pop2010",        "resident population estimate, 2010", "Census co-est2019-alldata.csv", "M1")
describe_field("county", "pop2016",        "resident population estimate, 2016", "Census co-est2019-alldata.csv", "M1")
describe_field("county", "pop2019",        "resident population estimate, 2019", "Census co-est2019-alldata.csv", "M1")
describe_field("county", "pop2020",        "2020 Census population as carried in the ERS 2024 UIC file", "ERS 2024 UIC file", "M1")
describe_field("county", "pop2024",        "resident population estimate, 2024", "Census co-est2024-alldata.csv", "M1")
describe_field("county", "sqmi",           "land area, square miles", "Census 2023 county gazetteer", "M1")
describe_field("county", "density",        "pop2024 / sqmi", "derived", "M1")
describe_field("county", "lon",            "longitude of the county's Census internal point", "Census 2023 county gazetteer", "M1")
describe_field("county", "lat",            "latitude of the county's Census internal point", "Census 2023 county gazetteer", "M1")
for (flag_name in names(TYPOLOGY_FLAGS)) {
  describe_field("county", flag_name, paste0("1 if ERS gives the county this designation (", flag_name, "); attribute ",
                                             typology_source$taken_from[typology_source$flag == flag_name]), "ERS County Typology 2025", "M1")
}

finish_script(c("county", "county_series"))
cat("\nNext: 03_callreport.R\n")
