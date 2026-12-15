## ============================================================================
## 06_access.R  (module M7)  --  how far people live from an office
## ============================================================================
## WHAT THIS SCRIPT MAKES
##   tract_access   one row per census tract per period: straight-line miles from
##                  the tract's population-weighted centre to the nearest credit
##                  union office, bank branch, and either; and coverage
##                  definitions 3 and 4 of coverage.R for the tract: is a credit
##                  union / a bank within 10 miles, within the Fed distance, and
##                  the four-way mix (both / credit union only / bank only / neither)
##   access         one row per county per period: population-weighted mean
##                  miles; the county's residents in each coverage category of
##                  definitions 3 and 4, and the "mostly" flags (more than half
##                  of the residents); the offices and branches in the county;
##                  and, for questions only, the credit union ATM locations in
##                  the county (cu_atm_locations: never used for coverage --
##                  every distance and every coverage flag uses OFFICES).
##                  07_coverage.R adds definitions 1 and 2 to this table.
##   ACCESS_PERIODS the quarters measured
##
## THE PERIODS
##   ACCESS_FIRST_QUARTER (2013Q1: the RQ9 starting point), the second quarter
##   of every year from 2013 (a Q2 pairs with the SOD survey date, 30 June),
##   the reference quarter (2026Q1) and the latest quarter.
##
## TWO "RURALS" MEET HERE -- READ THIS
##   rural24 is the statute's rural (12 CFR 1026.35). The Fed's desert rule
##   calls every county outside a metro area "rural", which includes counties
##   the statute does not. "Rural residents beyond 10 miles" uses rural24; the
##   *_fed columns use the Fed's class (geography.R, G.4). In every statutory
##   rural county the Fed distance is 10 miles, so there the two agree.
##
## SCOPE   tracts of the 50 states + DC. Puerto Rico's tracts are counted and
##         left out (no population estimates; the 1,556 are states + DC).
## RUN     after 05_banks.R, block by block. M7.3 takes a few minutes.
## ============================================================================

start_script("06_access")
need(c("county_series"), from = "02_counties")
need(c("LAST_QUARTER"), from = "03_callreport")
need(c("sites", "offices_q", "atms_q", "ATM_QUARTERS"), from = "04_sites")
need(c("bank_branches", "banks_q"), from = "05_banks")
suppressPackageStartupMessages(library(sf))
METRES_PER_MILE <- 1609.344
REF_Q <- label_to_index(REFERENCE_QUARTER)

## M7.1  Where people live: tract population centres ---------------------------------
## WHAT: each 2020 tract's population and population-weighted centre. Empty
## tracts are dropped; Alaska is folded; each tract takes its county's flags.
## CHECK: about 84,000 populated tracts; the only tracts without a county
## match are Connecticut's (the 2020 file carries its old county codes).
block("M7.1", "Tract population centres")
tract_file <- download_file("https://www2.census.gov/geo/docs/reference/cenpop2020/tract/CenPop2020_Mean_TR.txt",
                            file.path(CACHE_DIR, "CenPop2020_Mean_TR.txt"))
tracts_all <- read_text_file(tract_file, latin1 = TRUE) |>
  transmute(tract = paste0(STATEFP, COUNTYFP, TRACTCE), fips = paste0(STATEFP, COUNTYFP),
            pop = as.numeric(POPULATION), lon = as.numeric(LONGITUDE), lat = as.numeric(LATITUDE))
review("R06-01", "Tracts in the Census population-centre file",
       tracts_all |> mutate(scope = ifelse(is_state_or_dc_fips(fips), "50 states + DC", "Puerto Rico / other")) |>
         group_by(scope) |> summarise(tracts = n(), populated = sum(pop > 0), population = sum(pop), .groups = "drop"),
       "50 states + DC: tracts 84,414 or a little fewer (the Census Bureau's 2020 tally is 84,414; tracts with no residents can be missing or have population 0) and 331.4 million people (the 2020 Census); Puerto Rico: 981 tracts or a little fewer and about 3.3 million people")
tracts <- tracts_all |>
  filter(pop > 0, is_state_or_dc_fips(fips)) |>
  mutate(fips = fold_alaska(fix_old_fips(fips))) |>
  left_join(county_series |> select(fips, uic24, rural24, fed_class), by = "fips") |>
  mutate(rural24 = if_else(substr(fips, 1, 2) == CONNECTICUT_FIPS & is.na(rural24), 0L, rural24),
         desert_miles = unname(FED_DESERT_MILES[fed_class])) |>
  arrange(tract)
unmatched_tract_states <- unique(substr(tracts$fips[is.na(tracts$fed_class)], 1, 2))
cat("  populated tracts (50 states + DC):", fmt(nrow(tracts)), "| without a county match:", sum(is.na(tracts$fed_class)),
    "in state(s)", paste(unmatched_tract_states, collapse = ","), "(expect 09 only)\n")           ## LOOK
review("R06-02", "Populated tracts by Fed class and statutory rural flag",
       tracts |> group_by(fed_class, rural24) |> summarise(tracts = n(), population_m = round(sum(pop) / 1e6, 2), .groups = "drop"),
       "every rural24 tract in the Fed 'rural' class (10 miles); Connecticut's tracts with no Fed class (empty); the rural population about the 2020 figure in 02 (rural_pop2020_millions)")
tract_points <- st_as_sf(tracts, coords = c("lon", "lat"), crs = 4326, remove = FALSE)

## M7.2  The periods -------------------------------------------------------------------------
block("M7.2", "The periods")
last_year_with_q2 <- quarter_year(LAST_QUARTER) - as.integer(quarter_number(LAST_QUARTER) < 2)
ACCESS_PERIODS <- sort(unique(c(label_to_index(ACCESS_FIRST_QUARTER),
                                quarter_index(quarter_year(label_to_index(ACCESS_FIRST_QUARTER)):last_year_with_q2, 2),
                                REF_Q, LAST_QUARTER)))
ACCESS_PERIODS <- ACCESS_PERIODS[ACCESS_PERIODS %in% unique(sites$qidx)]
cat("  access periods:", paste(quarter_label(ACCESS_PERIODS), collapse = " "), "\n")           ## LOOK

## M7.3  Nearest office and nearest branch, period by period ------------------------------------
## WHAT: for each period, the located offices of universe credit unions that
## quarter, and the counted bank branches of the matching SOD year, become sets
## of points. st_nearest_feature() finds each tract's closest point;
## st_distance() measures the distance on the globe. The nearer of the two is
## the distance to any depository. For the two v1 comparison quarters the
## distance to the offices of credit unions with $1m or more is measured too
## (v1's panel was $1m and over).
block("M7.3", "Nearest office and branch (a few minutes)")
sod_years_available <- sort(unique(bank_branches$year))
one_period_each <- list()
period_report <- data.frame()
for (PERIOD in ACCESS_PERIODS) {
  cu_offices <- sites |>
    filter(qidx == PERIOD, in_cr, !foreign, !island_area, !is.na(lon), !is.na(rural_site)) |>
    transmute(site_key = paste(cu_number, site_id, sep = "-"), est_cu, lon, lat)
  sod_year_wanted <- quarter_year(PERIOD) - as.integer(quarter_number(PERIOD) < 2)
  if (!any(sod_years_available <= sod_year_wanted)) stop("No SOD year at or before ", sod_year_wanted, " for ", quarter_label(PERIOD))
  sod_year_used <- max(sod_years_available[sod_years_available <= sod_year_wanted])
  banks <- bank_branches |>
    filter(year == sod_year_used, counted_in_access, is_state_or_dc, !is.na(lon)) |>
    select(branch_key = uninumbr, lon, lat)
  office_points  <- st_as_sf(cu_offices, coords = c("lon", "lat"), crs = 4326)
  bank_points    <- st_as_sf(banks, coords = c("lon", "lat"), crs = 4326)
  nearest_office <- st_nearest_feature(tract_points, office_points)
  miles_cu       <- as.numeric(st_distance(tract_points, office_points[nearest_office, ], by_element = TRUE)) / METRES_PER_MILE
  nearest_branch <- st_nearest_feature(tract_points, bank_points)
  miles_bank     <- as.numeric(st_distance(tract_points, bank_points[nearest_branch, ], by_element = TRUE)) / METRES_PER_MILE
  miles_cu_est   <- NA_real_
  if (PERIOD %in% c(label_to_index(ACCESS_FIRST_QUARTER), REF_Q)) {
    est_points   <- office_points[office_points$est_cu, ]
    nearest_est  <- st_nearest_feature(tract_points, est_points)
    miles_cu_est <- as.numeric(st_distance(tract_points, est_points[nearest_est, ], by_element = TRUE)) / METRES_PER_MILE
  }
  one_period <- data.frame(tract = tracts$tract, period = PERIOD, sod_year = sod_year_used,
                           miles_cu = miles_cu, miles_bank = miles_bank, miles_cu_est = miles_cu_est,
                           nearest_cu_site = cu_offices$site_key[nearest_office], nearest_bank = banks$branch_key[nearest_branch])
  one_period$miles_any <- pmin(one_period$miles_cu, one_period$miles_bank)
  one_period_each[[as.character(PERIOD)]] <- one_period
  period_report <- rbind(period_report, data.frame(
    quarter = quarter_label(PERIOD), cu_offices = nrow(cu_offices), sod_year = sod_year_used, bank_branches = nrow(banks),
    median_miles_cu = round(median(miles_cu), 2), median_miles_bank = round(median(miles_bank), 2),
    median_miles_any = round(median(one_period$miles_any), 2)))
}
review("R06-03", "Each access period: offices, bank offices, SOD year used, median miles", period_report,
       "offices close to the in_cr counts of R04-11 for the same quarter; the SOD year is the latest 30 June at or before the quarter; median miles a few miles for credit unions and about 1-2 for banks, stable from period to period", n = 30)

## M7.4  Check the distances by brute force on a sample of tracts -------------------------------
## WHAT: for 300 random tracts in the latest period, the distance to EVERY
## office is computed with the textbook great-circle formula (helpers.R) and
## the smallest is compared with what sf found. They must agree.
block("M7.4", "Brute-force check of the distances")
set.seed(909)
sample_rows <- sample(seq_len(nrow(tracts)), 300)
offices_latest <- sites |> filter(qidx == LAST_QUARTER, in_cr, !foreign, !island_area, !is.na(lon), !is.na(rural_site))
brute_force <- numeric(length(sample_rows))
for (i in seq_along(sample_rows)) {
  brute_force[i] <- min(miles_between(tracts$lon[sample_rows[i]], tracts$lat[sample_rows[i]], offices_latest$lon, offices_latest$lat))
}
sf_miles <- one_period_each[[as.character(LAST_QUARTER)]]$miles_cu[sample_rows]
max_gap <- max(abs(sf_miles - brute_force))
cat("  largest difference between sf and the brute-force minimum:", round(max_gap, 4), "miles\n")   ## LOOK
check(max_gap < 0.05, "L4-AC-05", "sf's nearest-office distance equals the brute-force minimum on 300 sample tracts (largest gap, miles)",
      round(max_gap, 4), "< 0.05")

## M7.5  The tract and county tables: coverage definitions 3 and 4 ------------------------
## WHAT: each tract gets the two distance definitions of coverage.R (C.1):
##   3. a credit union office within 10 miles?   (cu_within_10mi; the same for a bank)
##   4. within the tract's Fed distance?          (cu_within_fed: 10 / 5 / 2 miles)
## and the four-way mix of each (both / credit union only / bank only / neither).
## Then the tracts are rolled up to counties: the county's residents in each
## category, and the "mostly" flags: TRUE when MORE THAN HALF of the county's
## residents are in the category (coverage.R, MOSTLY_SHARE).
## NOTE ON THE ORDER OF THE LINES: summarise() computes its lines one after
## another, and a line may use the results of lines above it. So the county
## total pop = sum(pop) must come LAST: written first, every line below it
## would see the county total instead of the tract populations (the October
## sandbox caught exactly that).
## Connecticut's tracts have no Fed class (coverage.R, C.4), so its *_fed
## columns are empty (NA): sum() of a set that contains an NA is NA.
block("M7.5", "tract_access and access: coverage definitions 3 and 4")
tract_access <- bind_rows(one_period_each) |>
  left_join(tracts |> select(tract, fips, pop, lon, lat, rural24, fed_class, desert_miles), by = "tract") |>
  mutate(cu_within_10mi   = miles_cu   <= COVERAGE_MILES,
         bank_within_10mi = miles_bank <= COVERAGE_MILES,
         mix_10mi         = coverage_mix(cu_within_10mi, bank_within_10mi),
         cu_within_fed    = miles_cu   <= desert_miles,                  # empty where the tract has no Fed class
         bank_within_fed  = miles_bank <= desert_miles,
         mix_fed          = coverage_mix(cu_within_fed, bank_within_fed)) |>
  arrange(period, tract)
rm(one_period_each)
access <- tract_access |>
  group_by(fips, period, sod_year) |>
  summarise(miles_cu_wmean               = sum(miles_cu * pop) / sum(pop),
            miles_bank_wmean             = sum(miles_bank * pop) / sum(pop),
            miles_any_wmean              = sum(miles_any * pop) / sum(pop),
            residents_both_10mi          = sum(pop[mix_10mi == "both"]),
            residents_cu_only_10mi       = sum(pop[mix_10mi == "credit union only"]),
            residents_bank_only_10mi     = sum(pop[mix_10mi == "bank only"]),
            residents_no_depository_10mi = sum(pop[mix_10mi == "neither"]),
            residents_both_fed           = sum(pop[mix_fed == "both"]),
            residents_cu_only_fed        = sum(pop[mix_fed == "credit union only"]),
            residents_bank_only_fed      = sum(pop[mix_fed == "bank only"]),
            residents_no_depository_fed  = sum(pop[mix_fed == "neither"]),
            pop                          = sum(pop),                           # LAST on purpose (see the note above)
            .groups = "drop") |>
  mutate(residents_no_cu_10mi      = residents_bank_only_10mi + residents_no_depository_10mi,   # coverage.R, C.3
         residents_no_bank_10mi    = residents_cu_only_10mi + residents_no_depository_10mi,
         residents_no_cu_fed       = residents_bank_only_fed + residents_no_depository_fed,
         residents_no_bank_fed     = residents_cu_only_fed + residents_no_depository_fed,
         mostly_no_cu_10mi         = residents_no_cu_10mi > MOSTLY_SHARE * pop,
         mostly_no_bank_10mi       = residents_no_bank_10mi > MOSTLY_SHARE * pop,
         mostly_no_depository_10mi = residents_no_depository_10mi > MOSTLY_SHARE * pop,
         mostly_no_cu_fed          = residents_no_cu_fed > MOSTLY_SHARE * pop,
         mostly_no_bank_fed        = residents_no_bank_fed > MOSTLY_SHARE * pop,
         mostly_no_depository_fed  = residents_no_depository_fed > MOSTLY_SHARE * pop) |>
  left_join(offices_q |> select(fips, period = qidx, cu_offices = offices, cu_providers = cus), by = c("fips", "period")) |>
  left_join(banks_q |> select(fips, sod_year = year, bank_branches_own = bank_branches, banks_own = banks), by = c("fips", "sod_year")) |>
  left_join(atms_q |> select(fips, period = qidx, cu_atm_locations = atm_locations, cu_atms_not_at_office = atms_not_at_office),
            by = c("fips", "period")) |>
  mutate(cu_offices = coalesce(cu_offices, 0L), cu_providers = coalesce(cu_providers, 0L),
         bank_branches_own = coalesce(bank_branches_own, 0L), banks_own = coalesce(banks_own, 0L),
         cu_atm_locations      = if_else(period %in% ATM_QUARTERS, coalesce(cu_atm_locations, 0L), NA_integer_),      # empty: no ATM file that quarter
         cu_atms_not_at_office = if_else(period %in% ATM_QUARTERS, coalesce(cu_atms_not_at_office, 0L), NA_integer_)) |>
  left_join(county_series |> select(fips, rural24, rural13, fed_class, ct, is_state_or_dc), by = "fips") |>
  mutate(rural24 = if_else(substr(fips, 1, 2) == CONNECTICUT_FIPS & is.na(rural24), 0L, rural24),
         ct = substr(fips, 1, 2) == CONNECTICUT_FIPS, is_state_or_dc = TRUE) |>
  arrange(period, fips) |>
  as.data.frame()
cat("  tract_access:", fmt(nrow(tract_access)), "tract-periods | access:", fmt(nrow(access)), "county-periods\n")   ## LOOK
headline <- tract_access |>
  mutate(group = ifelse(rural24 %in% 1, "rural", "not rural")) |>
  group_by(quarter = quarter_label(period), group) |>
  summarise(residents_m           = round(sum(pop) / 1e6, 2),
            no_cu_10mi_pct        = round(100 * sum(pop[!cu_within_10mi]) / sum(pop), 1),
            no_bank_10mi_pct      = round(100 * sum(pop[!bank_within_10mi]) / sum(pop), 1),
            no_depository_10mi_pct = round(100 * sum(pop[mix_10mi == "neither"]) / sum(pop), 1),
            cu_only_10mi_pct      = round(100 * sum(pop[mix_10mi == "credit union only"]) / sum(pop), 1),
            mean_miles_cu         = round(sum(miles_cu * pop) / sum(pop), 2), .groups = "drop")
review("R06-04", "Residents with no credit union, no bank, no depository within 10 miles, and with only a credit union (% of residents)", headline,
       "rural: far more residents without a credit union within 10 miles than without a bank (v1, $1m+ credit unions: 44.7% of rural residents beyond 10 miles at 2026Q1); not rural: a few percent; no-depository always the smallest; the shares move slowly from period to period", n = 40)
review("R06-05", "Miles to the nearest credit union office and bank office, rural vs not, latest period (numbers_summary over tracts)",
       numbers_summary(tract_access |> filter(period == LAST_QUARTER) |> mutate(group = ifelse(rural24 %in% 1, "rural", "not rural")),
                       c("miles_cu", "miles_bank", "miles_any"), by = "group"),
       "no negative distances; rural medians several miles for credit unions and a few for banks; maxima under a few hundred miles (remote Alaska); not rural: medians about a mile or two")
review("R06-06", "County-level residents by 10-mile category, latest period (numbers_summary over counties)",
       numbers_summary(access |> filter(period == LAST_QUARTER) |> mutate(group = ifelse(rural24 %in% 1, "rural", "not rural")),
                       c("pop", "residents_no_cu_10mi", "residents_no_bank_10mi", "residents_no_depository_10mi", "miles_cu_wmean", "cu_offices", "bank_branches_own"),
                       by = "group"),
       "no negative numbers; residents_no_depository never above the other two; rural counties' mean miles to a credit union larger than to a bank; cu_offices and bank_branches_own in line with R04-12 and R05-06")

## M7.6  CHECKS ------------------------------------------------------------------------------------
block("M7.6", "Checks on access")
check(nrow(tracts) > 80000 & nrow(tracts) < 86000, "L3-AC-01", "populated 2020 tracts in the 50 states + DC (80,000-86,000)", nrow(tracts), "80,000-86,000")
check(all(unmatched_tract_states %in% CONNECTICUT_FIPS), "L3-AC-03", "the only tracts without a county match are Connecticut's",
      paste(unmatched_tract_states, collapse = ","), "09", soft = TRUE)
check(nrow(tract_access |> count(tract, period) |> filter(n > 1)) == 0, "L2-AC-01", "one row per tract per period")
check(all(tract_access$miles_any <= pmin(tract_access$miles_cu, tract_access$miles_bank) + 1e-9), "L4-AC-01",
      "distance to any depository never exceeds the smaller of the two distances")
check(all(access$residents_no_depository_10mi <= pmin(access$residents_no_cu_10mi, access$residents_no_bank_10mi) + 1e-9), "L4-AC-02",
      "residents with no depository within 10 miles never exceed those with no credit union, or with no bank (every county-period)")
check(all(abs(access$residents_both_10mi + access$residents_cu_only_10mi + access$residents_bank_only_10mi +
              access$residents_no_depository_10mi - access$pop) < 1e-6), "L4-AC-04",
      "the four 10-mile categories (both / credit union only / bank only / neither) add up to the county's residents, every county-period")
check(all(tracts$desert_miles[tracts$rural24 %in% 1] == COVERAGE_MILES), "L4-AC-06",
      "every tract of a statutory rural county has the Fed's 10-mile distance (so definitions 3 and 4 agree there)")
with_offices <- offices_q |> filter(qidx %in% ACCESS_PERIODS, substr(fips, 1, 2) != CONNECTICUT_FIPS, scope %in% "state_or_dc") |>
  select(fips, period = qidx) |> left_join(access |> select(fips, period, cu_offices), by = c("fips", "period"))
offices_missing_in_access <- sum(is.na(with_offices$cu_offices) | with_offices$cu_offices == 0)
check(offices_missing_in_access == 0, "L4-AC-03", "every county-period with an office in offices_q shows its offices in access (outside CT)",
      offices_missing_in_access, 0, soft = TRUE)
## v1 (RQ9) measured from the offices of credit unions with $1m or more: the same here
for (QUARTER_TAG in c(ACCESS_FIRST_QUARTER, REFERENCE_QUARTER)) {
  one <- tract_access |> filter(period == label_to_index(QUARTER_TAG))
  rural_one <- one |> filter(rural24 %in% 1)
  other_one <- one |> filter(rural24 %in% 0)
  check_expected(paste0("rural_far10_pct_", QUARTER_TAG), round(100 * sum(rural_one$pop[rural_one$miles_cu_est > 10]) / sum(rural_one$pop), 1),
                 paste0("L5-AC-", QUARTER_TAG, "-1"))
  check_expected(paste0("rural_mean_miles_", QUARTER_TAG), round(sum(rural_one$miles_cu_est * rural_one$pop) / sum(rural_one$pop), 2),
                 paste0("L5-AC-", QUARTER_TAG, "-2"))
  if (QUARTER_TAG == REFERENCE_QUARTER) {
    check_expected("rural_far10_millions_2026Q1", round(sum(rural_one$pop[rural_one$miles_cu_est > 10]) / 1e6, 2), "L5-AC-3")
    check_expected("nonrural_far10_pct_2026Q1", round(100 * sum(other_one$pop[other_one$miles_cu_est > 10]) / sum(other_one$pop), 1), "L5-AC-4")
  }
}

## M7.7  Describe every column ------------------------------------------------------------------
block("M7.7", "Codebook lines")
TRACT_MEANINGS <- c(
  tract = "11-digit 2020 census tract id", period = "quarter index of the credit union layer", sod_year = "SOD year of the bank layer (latest 30 June at or before the period)",
  fips = "county of the tract (2020 codes; Alaska folded; Connecticut carries its old county codes)", pop = "2020 Census population of the tract",
  lon = "longitude of the tract's population-weighted centre", lat = "latitude of the tract's population-weighted centre",
  rural24 = "statutory rural flag of the tract's county, 2024 codes (Connecticut 0)",
  fed_class = "Fed community class of the county: urban / suburban / rural (NOT the statutory rural; geography.R G.4)",
  desert_miles = "the Fed desert distance for the tract: 2 urban, 5 suburban, 10 rural (Fed sense); empty in Connecticut",
  miles_cu = "straight-line miles to the nearest office of a universe credit union (every size)",
  miles_cu_est = "the same, to credit unions with $1m or more -- only in the v1 comparison quarters (2013Q1, 2026Q1)",
  miles_bank = "straight-line miles to the nearest counted bank branch (main office or full service)",
  miles_any = "the smaller of miles_cu and miles_bank: distance to any depository",
  nearest_cu_site = "cu_number-site_id of the nearest credit union office (audit)", nearest_bank = "uninumbr of the nearest bank branch (audit)",
  cu_within_10mi = "coverage definition 3: TRUE if a credit union office is within 10 miles (coverage.R)",
  bank_within_10mi = "coverage definition 3: TRUE if a counted bank branch is within 10 miles",
  mix_10mi = "within 10 miles: both / credit union only / bank only / neither (neither = no depository within 10 miles)",
  cu_within_fed = "coverage definition 4: TRUE if a credit union office is within the tract's Fed distance (empty in Connecticut)",
  bank_within_fed = "coverage definition 4: TRUE if a counted bank branch is within the tract's Fed distance",
  mix_fed = "within the Fed distance: both / credit union only / bank only / neither (neither = the Fed's banking desert)")
for (column in names(TRACT_MEANINGS)) describe_field("tract_access", column, TRACT_MEANINGS[[column]], "Census CenPop2020; sites; bank_branches", "M7")
ACCESS_MEANINGS <- c(
  fips = "county FIPS (Alaska folded)", period = "quarter index of the credit union layer", sod_year = "SOD year of the bank layer",
  pop = "2020 population of the county's populated tracts",
  miles_cu_wmean = "population-weighted mean miles to the nearest credit union office", miles_bank_wmean = "population-weighted mean miles to the nearest bank branch",
  miles_any_wmean = "population-weighted mean miles to the nearest depository",
  residents_both_10mi = "residents with a credit union office AND a bank branch within 10 miles",
  residents_cu_only_10mi = "residents with a credit union office but no bank branch within 10 miles",
  residents_bank_only_10mi = "residents with a bank branch but no credit union office within 10 miles",
  residents_no_depository_10mi = "residents with neither within 10 miles (no depository)",
  residents_no_cu_10mi = "residents with no credit union office within 10 miles (= bank only + no depository)",
  residents_no_bank_10mi = "residents with no bank branch within 10 miles (= credit union only + no depository)",
  residents_both_fed = "as residents_both_10mi, with the Fed distance (10 / 5 / 2 miles); empty in Connecticut",
  residents_cu_only_fed = "as residents_cu_only_10mi, with the Fed distance", residents_bank_only_fed = "as residents_bank_only_10mi, with the Fed distance",
  residents_no_depository_fed = "residents in a Fed banking desert: no depository within the Fed distance",
  residents_no_cu_fed = "residents with no credit union office within the Fed distance", residents_no_bank_fed = "residents with no bank branch within the Fed distance",
  mostly_no_cu_10mi = "TRUE if more than half the residents have no credit union office within 10 miles",
  mostly_no_bank_10mi = "TRUE if more than half the residents have no bank branch within 10 miles",
  mostly_no_depository_10mi = "TRUE if more than half the residents have no depository within 10 miles",
  mostly_no_cu_fed = "the same with the Fed distance (empty in Connecticut)", mostly_no_bank_fed = "the same with the Fed distance",
  mostly_no_depository_fed = "TRUE if more than half the residents live in a Fed banking desert",
  cu_offices = "universe credit union offices in the county in the period", cu_providers = "distinct universe credit unions with an office in the county",
  bank_branches_own = "counted bank branches in the county in the SOD year", banks_own = "distinct banks with a counted branch in the county",
  cu_atm_locations = "FOR QUESTIONS ONLY, never used for coverage: ATM locations of universe credit unions in the county (atms_q); empty if no ATM file",
  cu_atms_not_at_office = "of which not at an office (standalone ATMs): a county can have these and no credit union office",
  rural24 = "statutory rural flag, 2024 codes (Connecticut 0)", rural13 = "statutory rural flag, 2013 codes", fed_class = "Fed community class (empty for Connecticut's old counties)",
  ct = "TRUE for Connecticut", is_state_or_dc = "TRUE (access covers the 50 states + DC)")
for (column in names(ACCESS_MEANINGS)) describe_field("access", column, ACCESS_MEANINGS[[column]], "tract_access; offices_q; banks_q", "M7")

finish_script(c("tract_access", "access", "ACCESS_PERIODS"))
cat("\nNext: 07_coverage.R\n")
