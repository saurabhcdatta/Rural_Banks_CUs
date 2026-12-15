## ============================================================================
## 11_membership.R  (module M13)  --  who credit unions reach: penetration, residents, potential members
## ============================================================================
## Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA Office of the Chief Economist
## Version 2.0, 14 December 2026.
##
## WHAT THIS SCRIPT MAKES
##   tracts          one row per populated 2020 census tract (50 states + DC):
##                   residents, adults 18 and over and American Indian and Alaska
##                   Native residents (2020 Census), veterans (ACS 5-year), the
##                   county, the Fed class and distance -- and, at the latest access
##                   period, the miles to the nearest credit union office and
##                   depository (from tract_access), so tribal and veteran
##                   residents far from an office can be counted
##   cu_membership   one row per credit union per year (its last report of the year):
##                   members, reported potential members, penetration, offices and
##                   members per office (2010 on), the field-of-membership type
##                   (TOM group) and the flags of the plausibility checks
##   cu_reach        one row per credit union per reach period: CONSTRUCTED potential
##                   members -- the adults within the Fed distance of its offices,
##                   shared among overlapping credit unions by their members
##                   (membership.R, P.5) -- next to its members and reported potential
##   county_members  one row per county per year: members of the credit unions
##                   headquartered there, members spread over offices, residents,
##                   and members per resident both ways (membership.R, P.4)
##
## THE DEFINITIONS ARE IN membership.R (and the distances in geography.R G.4).
## The constructed measure is about the MARKET an office network can serve, not
## anyone's field of membership. It means least for occupational (SEG) charters,
## which are flagged (tom_codes.csv).
##
## INPUTS   CenPop2020_Mean_TR.txt (06); the 2020 Census tract counts and the ACS tract
##          veterans (Census API, saved to data/raw/local_economy; or saved by hand);
##          cr (03); sites and foicu (04); tract_access (06); county_year (10)
## RUN      after 10_local_economy.R, block by block. M13.3 takes a few minutes a period.
## ============================================================================

start_script("11_membership")
need(c("county", "county_series"), from = "08_census")
need(c("cr", "LAST_QUARTER"), from = "03_callreport")
need(c("sites", "foicu"), from = "04_sites")
need(c("tract_access", "ACCESS_PERIODS"), from = "06_access")
need(c("county_year"), from = "10_local_economy")
assert_universe(cr, "11_membership.R")
assert_sites_universe(sites, cr, "11_membership.R")
suppressPackageStartupMessages(library(sf))
METRES_PER_MILE <- 1609.344
TOM_CODES <- read_text_file(file.path(CODE_DIR, "tom_codes.csv")) |> mutate(code = as.integer(code), occupational = as.logical(occupational))

## M13.1  Tracts: residents, adults, tribal and veteran residents -----------------------------------
## WHAT: the 2020 tract population centres (as 06), then, by tract:
##   adults (P3_001N) and American Indian and Alaska Native alone (P1_005N) from
##   the 2020 Census redistricting file -- the same census as the centres, so
##   the residents must equal the centres' population (L4-MB-01);
##   veterans (B21001_002E) and civilian adults (B21001_001E) from the ACS 5-year.
## Both come from the Census API (one call per state, with CENSUS_API_KEY) and
## are SAVED to data/raw/local_economy (tracts_pl2020.csv, tracts_acs_veterans.csv),
## so later runs need no API. Without a key, save those two files by hand
## (README, "Version 2.0 inputs"). Delete them to ask the API again.
## CHECK: R11-01 (national totals); L4-MB-01.
block("M13.1", "Tracts: residents, adults, tribal and veteran residents")
tract_file <- file.path(CACHE_DIR, "CenPop2020_Mean_TR.txt")
register_input(tract_file, "https://www2.census.gov/geo/docs/reference/cenpop2020/tract/", how = "downloaded by 06")
tracts <- read_text_file(tract_file, latin1 = TRUE) |>
  transmute(tract = paste0(STATEFP, COUNTYFP, TRACTCE), fips = fold_alaska(fix_old_fips(paste0(STATEFP, COUNTYFP))),
            pop = as.numeric(POPULATION), lon = as.numeric(LONGITUDE), lat = as.numeric(LATITUDE)) |>
  filter(pop > 0, is_state_or_dc_fips(fips)) |>
  left_join(county_series |> select(fips, rural24, fed_class), by = "fips") |>
  mutate(rural24 = if_else(substr(fips, 1, 2) == CONNECTICUT_FIPS & is.na(rural24), 0L, rural24),
         desert_miles = unname(FED_DESERT_MILES[fed_class]))
STATE_CODES_TRACTS <- sort(unique(substr(tracts$tract, 1, 2)))
pl_file  <- file.path(LOCAL_DIR, "tracts_pl2020.csv")
acs_file <- file.path(LOCAL_DIR, "tracts_acs_veterans.csv")
CENSUS_KEY <- Sys.getenv("CENSUS_API_KEY")
if (!file.exists(pl_file) && CENSUS_KEY != "") {
  pulled <- data.frame()
  for (state_code in STATE_CODES_TRACTS) {
    api_url <- paste0("https://api.census.gov/data/2020/dec/pl?get=P1_001N,P1_005N,P3_001N&for=tract:*&in=state:", state_code, "&key=", CENSUS_KEY)
    api_matrix <- tryCatch(jsonlite::fromJSON(api_url), error = function(e) NULL)
    if (is.null(api_matrix) || !is.matrix(api_matrix) || nrow(api_matrix) < 2) next
    one_state <- as.data.frame(api_matrix[-1, , drop = FALSE], stringsAsFactors = FALSE)
    names(one_state) <- api_matrix[1, ]
    pulled <- rbind(pulled, one_state)
  }
  if (nrow(pulled) > 0) write.csv(pulled, pl_file, row.names = FALSE)
}
if (!file.exists(acs_file) && CENSUS_KEY != "") {
  pulled <- data.frame()
  for (state_code in STATE_CODES_TRACTS) {
    api_url <- paste0("https://api.census.gov/data/2024/acs/acs5?get=B21001_001E,B21001_002E&for=tract:*&in=state:", state_code, "&key=", CENSUS_KEY)
    api_matrix <- tryCatch(jsonlite::fromJSON(api_url), error = function(e) NULL)
    if (is.null(api_matrix) || !is.matrix(api_matrix) || nrow(api_matrix) < 2) next
    one_state <- as.data.frame(api_matrix[-1, , drop = FALSE], stringsAsFactors = FALSE)
    names(one_state) <- api_matrix[1, ]
    pulled <- rbind(pulled, one_state)
  }
  if (nrow(pulled) > 0) write.csv(pulled, acs_file, row.names = FALSE)
}
need_file(pl_file, paste0("put CENSUS_API_KEY in .Renviron and run this block again, or save the 2020 Census tract counts (P1_001N, P1_005N, P3_001N, ",
                          "with state, county, tract) as ", pl_file))
register_input(pl_file, "https://api.census.gov/data/2020/dec/pl", how = "Census API, saved by 11 (or saved by hand)")
pl <- read_text_file(pl_file) |>
  transmute(tract = paste0(sprintf("%02d", as.integer(state)), sprintf("%03d", as.integer(county)), sprintf("%06d", as.integer(tract))),
            pop_pl = as.numeric(P1_001N), aian = as.numeric(P1_005N), adults = as.numeric(P3_001N))
veterans <- if (file.exists(acs_file)) {
  register_input(acs_file, "https://api.census.gov/data/2024/acs/acs5", how = "Census API, saved by 11 (or saved by hand)")
  read_text_file(acs_file) |>
    transmute(tract = paste0(sprintf("%02d", as.integer(state)), sprintf("%03d", as.integer(county)), sprintf("%06d", as.integer(tract))),
              civilian_adults_acs = suppressWarnings(as.numeric(B21001_001E)), veterans = suppressWarnings(as.numeric(B21001_002E))) |>
    mutate(civilian_adults_acs = ifelse(civilian_adults_acs < 0, NA, civilian_adults_acs), veterans = ifelse(veterans < 0, NA, veterans))
} else {
  data.frame(tract = character(), civilian_adults_acs = numeric(), veterans = numeric())
}
check(file.exists(acs_file), "L1-MB-01", "the ACS tract veterans are in data/raw/local_economy (or came from the API)", basename(acs_file), soft = TRUE)
LATEST_ACCESS_PERIOD <- max(ACCESS_PERIODS)
tracts <- tracts |>
  left_join(pl, by = "tract") |>
  left_join(veterans, by = "tract") |>
  left_join(tract_access |> filter(period == LATEST_ACCESS_PERIOD) |>
              select(tract, miles_cu_latest = miles_cu, miles_bank_latest = miles_bank, miles_any_latest = miles_any), by = "tract") |>
  arrange(tract) |>
  as.data.frame()
same_population <- mean(abs(tracts$pop_pl - tracts$pop) <= 0.5, na.rm = TRUE)
check(same_population > 0.99 & mean(!is.na(tracts$pop_pl)) > 0.99, "L4-MB-01",
      "2020 Census tract counts found for over 99% of tracts, with the same residents as the tract centres file (same census) (%)",
      round(100 * same_population, 2), "> 99")
check(all(tracts$adults <= tracts$pop_pl + 0.5, na.rm = TRUE) & all(tracts$aian <= tracts$pop_pl + 0.5, na.rm = TRUE), "L3-MB-01",
      "no tract has more adults, or more American Indian and Alaska Native residents, than residents")
review("R11-01", "Tract residents, adults, tribal (AIAN) and veteran residents: rural (1) and not (0), 50 states + DC",
       tracts |> group_by(rural24) |>
         summarise(tracts = n(), residents_m = round(sum(pop) / 1e6, 2), adults_m = round(sum(adults, na.rm = TRUE) / 1e6, 2),
                   aian_m = round(sum(aian, na.rm = TRUE) / 1e6, 3), veterans_m = round(sum(veterans, na.rm = TRUE) / 1e6, 2),
                   aian_pct = round(100 * sum(aian, na.rm = TRUE) / sum(pop), 2), veterans_pct_of_adults = round(100 * sum(veterans, na.rm = TRUE) / sum(civilian_adults_acs, na.rm = TRUE), 2),
                   .groups = "drop"),
       paste("2020 Census, all tracts: 331.4 million residents, 258.3 million adults, 3.73 million American Indian and Alaska Native alone (1.1%);",
             "ACS 2020-2024: about 17-18 million veterans (about 6.5-7% of civilian adults); rural tracts: a higher AIAN share (tribal lands are",
             "mostly rural) and a higher veteran share"))
far_counts <- tracts |>
  filter(!is.na(miles_cu_latest)) |>
  mutate(group = ifelse(rural24 %in% 1, "rural", "not rural")) |>
  group_by(group) |>
  summarise(aian_m = round(sum(aian, na.rm = TRUE) / 1e6, 3), aian_beyond_10mi_cu_pct = round(100 * sum(aian[miles_cu_latest > COVERAGE_MILES], na.rm = TRUE) / sum(aian, na.rm = TRUE), 1),
            aian_beyond_10mi_any_pct = round(100 * sum(aian[miles_any_latest > COVERAGE_MILES], na.rm = TRUE) / sum(aian, na.rm = TRUE), 1),
            veterans_m = round(sum(veterans, na.rm = TRUE) / 1e6, 2), veterans_beyond_10mi_cu_pct = round(100 * sum(veterans[miles_cu_latest > COVERAGE_MILES], na.rm = TRUE) / sum(veterans, na.rm = TRUE), 1),
            all_beyond_10mi_cu_pct = round(100 * sum(pop[miles_cu_latest > COVERAGE_MILES]) / sum(pop), 1), .groups = "drop")
review("R11-02", paste("Tribal (AIAN) and veteran residents more than 10 miles from a credit union office or any depository,", quarter_label(LATEST_ACCESS_PERIOD)),
       far_counts,
       paste("rural AIAN residents far more often beyond 10 miles from a credit union office than rural residents as a whole (tribal lands are remote);",
             "veterans about like all residents; beyond 10 miles from ANY depository always the smaller share; these are the numbers RQ8/RQ9 quote for tribal access"))

## M13.2  cu_membership: penetration, offices, members per office, field type ------------------------------
## WHAT: each credit union's last report of each year. offices = its in_cr
## offices that quarter (2010Q3 on; empty before); members_per_office =
## members / offices (membership.R, P.3); tom_group from the FOICU of that
## quarter (tom_codes.csv). Plausibility flags: penetration above 1;
## potential members missing or under 100; members per office above 20,000.
## CHECK: R11-03 (plausibility by year), R11-04 (penetration by charter type and field type).
block("M13.2", "cu_membership: penetration, offices, members per office, field type")
cu_membership <- cr |>
  mutate(year = quarter_year(qidx)) |>
  arrange(cu_number, desc(qidx)) |>
  distinct(cu_number, year, .keep_all = TRUE) |>                                   # the last report of each year
  arrange(cu_number, year) |>
  transmute(cu_number, year, qidx, cu_type = as.integer(as.character(cu_type)), rural, fips, scope, assets_tot, members, members_pot, members_pot_valid, penetration)
office_counts <- sites |>
  filter(in_cr) |>
  group_by(cu_number, qidx) |>
  summarise(offices = n(), counties_with_offices = n_distinct(fips[!is.na(fips)]), rural_offices = sum(rural_site %in% 1), .groups = "drop")
cu_membership <- cu_membership |>
  left_join(office_counts, by = c("cu_number", "qidx")) |>
  left_join(foicu |> select(cu_number, qidx, tom_code, tom_group), by = c("cu_number", "qidx")) |>
  left_join(TOM_CODES |> select(tom_code = code, occupational), by = "tom_code") |>
  mutate(branch_data = qidx >= min(sites$qidx),
         offices = ifelse(branch_data, coalesce(offices, 0L), NA_integer_),
         members_per_office = ifelse(offices > 0, members / offices, NA_real_),
         flag_penetration_above_1     = !is.na(penetration) & penetration > 1,
         flag_potential_missing       = is.na(members_pot_valid),
         flag_members_per_office_high = !is.na(members_per_office) & members_per_office > 20000) |>
  arrange(cu_number, year) |>
  as.data.frame()
review("R11-03", "Plausibility of members and potential members, by year (credit unions at their last report of the year)",
       cu_membership |> group_by(year) |>
         summarise(credit_unions = n(), potential_missing_pct = round(100 * mean(flag_potential_missing), 1),
                   penetration_median = round(median(penetration, na.rm = TRUE), 3), penetration_above_1 = sum(flag_penetration_above_1),
                   members_per_office_median = round(median(members_per_office, na.rm = TRUE)), members_per_office_above_20000 = sum(flag_members_per_office_high),
                   .groups = "drop"),
       paste("potential members missing for a few percent; median penetration about 0.1-0.25 and fairly steady; penetration above 1 for a small number",
             "of credit unions a year (a field drawn narrowly, or a typing slip -- look at the largest); members per office median a few thousand (from 2010;",
             "empty before); above 20,000 only for a handful of large credit unions with few offices (online-heavy)"), n = 40)
review("R11-04", paste("Penetration and members per office by charter type, field type and rural flag,", max(cu_membership$year), "(median; credit unions with a valid potential)"),
       cu_membership |> filter(year == max(year), !flag_potential_missing) |>
         group_by(cu_type, tom_group, rural) |>
         summarise(credit_unions = n(), penetration_median = round(median(penetration, na.rm = TRUE), 3), members_median = median(members, na.rm = TRUE),
                   members_pot_median = median(members_pot_valid, na.rm = TRUE), members_per_office_median = round(median(members_per_office, na.rm = TRUE)),
                   .groups = "drop"),
       paste("the within-charter-type comparison the study asked for: occupational (SEG) charters with the highest penetration (a small, defined field);",
             "community charters with fields of hundreds of thousands and low penetration; state charters (TOM 99, type 2) not coded by NCUA;",
             "rural credit unions with smaller fields and, within a field type, higher penetration"), n = 60)

## M13.3  cu_reach: constructed potential members ---------------------------------------------------------
## WHAT: for each reach period (REACH_PERIODS in 01, plus the last quarter),
## the located offices of universe credit unions (as in 06). Each tract
## class is searched at its own Fed distance (urban 2, suburban 5, rural 10
## miles): every (tract, office) pair within it. A tract reached by several
## credit unions is shared by members (membership.R, share_by_members).
## reach_adults = all adults of the tracts a credit union reaches (counted
## again for each credit union that reaches them); reach_adults_shared =
## its share: the CONSTRUCTED POTENTIAL MEMBERS.
## CHECK: assert_membership() -- the shares add up to the reached tracts'
## adults; L4-MB-05 measures 300 tracts directly; R11-05 compares with
## reported potential members by field type.
block("M13.3", "cu_reach: constructed potential members (a few minutes a period)")
sf_use_s2(TRUE)
REACH_QUARTERS <- sort(unique(c(label_to_index(REACH_PERIODS), LAST_QUARTER)))
REACH_QUARTERS <- REACH_QUARTERS[REACH_QUARTERS %in% unique(sites$qidx)]
tract_points <- st_as_sf(tracts |> filter(!is.na(desert_miles), !is.na(adults)), coords = c("lon", "lat"), crs = 4326, remove = FALSE)
reach_each <- list()
reached_totals <- data.frame()
for (PERIOD in REACH_QUARTERS) {
  offices <- sites |>
    filter(qidx == PERIOD, in_cr, !foreign, !island_area, !is.na(lon), !is.na(rural_site)) |>
    select(cu_number, lon, lat)
  office_points <- st_as_sf(offices, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
  pairs <- data.frame()
  for (class_name in names(FED_DESERT_MILES)) {
    class_rows <- which(tract_points$fed_class == class_name)
    if (length(class_rows) == 0) next
    within <- st_is_within_distance(tract_points[class_rows, ], office_points, dist = FED_DESERT_MILES[[class_name]] * METRES_PER_MILE)
    reached_rows <- rep(class_rows, lengths(within))
    pairs <- rbind(pairs, data.frame(tract = tract_points$tract[reached_rows], cu_number = offices$cu_number[unlist(within)]))
  }
  pairs <- pairs |> distinct(tract, cu_number)
  members_now <- cr |> filter(qidx == PERIOD) |> select(cu_number, members) |> mutate(members = coalesce(as.numeric(members), 0))
  shared <- pairs |>
    left_join(members_now, by = "cu_number") |>
    mutate(members = coalesce(members, 0)) |>
    left_join(tracts |> select(tract, adults), by = "tract") |>
    group_by(tract) |>
    mutate(members_reaching = sum(members), n_reaching = n()) |>
    ungroup() |>
    mutate(adults_share = share_by_members(adults, members, members_reaching, n_reaching))
  one_period <- shared |>
    group_by(cu_number) |>
    summarise(tracts_reached = n(), reach_adults = sum(adults), reach_adults_shared = sum(adults_share),
              tracts_shared_with_others = sum(n_reaching > 1), .groups = "drop") |>
    mutate(period = PERIOD)
  located <- offices |> count(cu_number, name = "offices_located")
  reach_each[[as.character(PERIOD)]] <- located |> mutate(period = PERIOD) |> left_join(one_period, by = c("cu_number", "period")) |>
    mutate(across(c(tracts_reached, reach_adults, reach_adults_shared, tracts_shared_with_others), ~ coalesce(.x, 0)))
  reached_totals <- rbind(reached_totals, data.frame(period = PERIOD, adults_reached = sum(tracts$adults[tracts$tract %in% pairs$tract], na.rm = TRUE),
                                                     offices = nrow(offices), tracts_reached = n_distinct(pairs$tract), pairs = nrow(pairs)))
}
cu_reach <- bind_rows(reach_each) |>
  left_join(cr |> select(cu_number, period = qidx, members, members_pot_valid, rural, fips, cu_type), by = c("cu_number", "period")) |>
  left_join(foicu |> select(cu_number, period = qidx, tom_group), by = c("cu_number", "period")) |>
  left_join(TOM_CODES |> select(tom_group = group, occupational) |> distinct(), by = "tom_group") |>
  mutate(cu_type = as.integer(as.character(cu_type)),
         members_per_reach = ifelse(reach_adults_shared > 0, members / reach_adults_shared, NA_real_),
         reported_to_constructed = ifelse(reach_adults_shared > 0, members_pot_valid / reach_adults_shared, NA_real_)) |>
  arrange(period, cu_number) |>
  as.data.frame()
assert_membership(cu_reach, reached_totals |> select(period, adults_reached), "11_membership.R")
## A DIRECT CHECK of the pairs of the last reach period: 300 tracts drawn at
## random; every office measured with miles_between() (helpers.R, the
## haversine formula); the credit unions within the tract's Fed distance must
## be exactly the ones st_is_within_distance() found. Offices within 0.5% of
## the distance are left out of the comparison (s2 and the formula can differ
## in the last digit). A wrong distance for any tract class shows up here.
set.seed(909)
probe_rows <- sample(nrow(tract_points), min(300, nrow(tract_points)))
probe_misses <- 0
for (i in probe_rows) {
  probe_miles <- miles_between(tract_points$lon[i], tract_points$lat[i], offices$lon, offices$lat)
  probe_limit <- tract_points$desert_miles[i]
  probe_want  <- unique(offices$cu_number[probe_miles <= probe_limit * 0.995])
  probe_edge  <- unique(offices$cu_number[abs(probe_miles - probe_limit) <= probe_limit * 0.005])
  probe_found <- pairs$cu_number[pairs$tract == tract_points$tract[i]]
  probe_misses <- probe_misses + length(setdiff(probe_want, probe_found)) + length(setdiff(setdiff(probe_found, probe_want), probe_edge))
}
check(probe_misses == 0, "L4-MB-05",
      paste("300 tracts at random,", quarter_label(PERIOD), ": the credit unions with an office within the tract's Fed distance, measured directly, are exactly the pairs found"),
      probe_misses, 0)
look(reached_totals |> mutate(quarter = quarter_label(period)), "reach periods: offices, tracts reached, adults reached")   ## LOOK
validation <- cu_reach |>
  filter(period == max(period), !is.na(members_pot_valid), reach_adults_shared > 0) |>
  mutate(field = case_when(tom_group == "community" ~ "community", occupational %in% TRUE ~ "occupational (SEG)",
                           tom_group == "associational" ~ "associational", TRUE ~ "state charter / not coded")) |>
  group_by(field, rural) |>
  summarise(credit_unions = n(), correlation_of_logs = if (n() > 2) round(cor(log(members_pot_valid), log(reach_adults_shared)), 2) else NA_real_,
            median_reported_to_constructed = round(median(reported_to_constructed), 2), median_members_per_reach = round(median(members_per_reach), 3),
            .groups = "drop")
review("R11-05", paste("Constructed vs reported potential members,", quarter_label(max(cu_reach$period)), "by field type and rural flag"),
       validation,
       paste("community charters: a clear positive correlation of the logs (reported fields are drawn around the same places the offices serve),",
             "reported over constructed often above 1 (a community field covers whole counties, beyond the Fed distance); occupational (SEG) charters:",
             "a weak correlation -- their field is a set of employers, not a place (the reason they are flagged); members per reach adult higher for rural credit unions"), n = 20)
check(all(cu_reach$reach_adults_shared <= cu_reach$reach_adults + 1e-6), "L4-MB-02", "no credit union's shared adults exceed the adults of the tracts it reaches")

## M13.4  county_members: members per resident ----------------------------------------------------------
## WHAT: by county and year (each credit union's last report of the year):
##   members_hq       the members of the credit unions headquartered in the county
##   members_offices  each credit union's members spread over its offices in
##                    equal shares, summed over the offices in the county (2010 on)
## then divided by the county's residents (county_year population). Every
## county of county_year is in the table: a county no credit union reaches has
## 0 members (that is a finding, not a gap).
## CHECK: both add up to the members of the credit unions counted (L4-MB-03, L4-MB-04).
block("M13.4", "county_members: members per resident")
members_hq <- cu_membership |>
  group_by(fips, year) |>
  summarise(cus_headquartered = n(), members_hq = sum(members, na.rm = TRUE), .groups = "drop")
spread <- sites |>
  filter(in_cr, !is.na(fips)) |>
  inner_join(cu_membership |> select(cu_number, qidx, year, members), by = c("cu_number", "qidx")) |>
  group_by(cu_number, year) |>
  mutate(member_share = coalesce(as.numeric(members), 0) / n()) |>
  ungroup()
members_offices <- spread |> group_by(fips, year) |> summarise(members_offices = sum(member_share), cus_with_offices = n_distinct(cu_number), .groups = "drop")
county_members <- county_year |>
  filter(year %in% unique(cu_membership$year)) |>
  select(fips, year, population) |>
  full_join(members_hq, by = c("fips", "year")) |>
  full_join(members_offices, by = c("fips", "year")) |>
  mutate(cus_headquartered = coalesce(cus_headquartered, 0L), members_hq = coalesce(members_hq, 0),
         branch_data = year >= quarter_year(min(sites$qidx)),
         members_offices = ifelse(branch_data, coalesce(members_offices, 0), NA_real_),
         cus_with_offices = ifelse(branch_data, coalesce(cus_with_offices, 0L), NA_integer_),
         members_per_resident_hq = ifelse(population > 0, members_hq / population, NA_real_),
         members_per_resident_offices = ifelse(population > 0, members_offices / population, NA_real_)) |>
  left_join(county_series |> select(fips, rural24), by = "fips") |>
  mutate(rural24 = if_else(substr(fips, 1, 2) == CONNECTICUT_FIPS & is.na(rural24), 0L, rural24)) |>
  arrange(fips, year) |>
  as.data.frame()
check(abs(sum(county_members$members_hq) - sum(cu_membership$members[!is.na(cu_membership$fips)], na.rm = TRUE)) < 1, "L4-MB-03",
      "members_hq over all counties and years = the members of the credit unions counted")
check(abs(sum(county_members$members_offices, na.rm = TRUE) - sum(spread |> distinct(cu_number, year, members) |> pull(members), na.rm = TRUE)) < 1, "L4-MB-04",
      "members spread over offices add up to the members of the credit unions with offices")
review("R11-06", paste0("Members per resident by county, ", max(county_members$year[!is.na(county_members$population) & county_members$branch_data]),
                         ": headquarters-based vs spread over offices (numbers_summary)"),
       numbers_summary(county_members |> filter(year == max(year[!is.na(population) & branch_data]), substr(fips, 1, 2) <= "56", !is.na(population)),
                       c("members_per_resident_hq", "members_per_resident_offices", "cus_headquartered"), by = "rural24"),
       paste("spread over offices: a median of about 0.2-0.4 members per resident (about 140 million members for 340 million people); headquarters-based:",
             "many counties at 0 and a few above 1 (a large credit union's members all counted at its headquarters) -- the reason the office-weighted",
             "measure exists; rural counties lower on both"), n = 20)

## M13.5  Describe every column -------------------------------------------------------------------
block("M13.5", "Codebook lines")
TRACT_MEANINGS <- c(tract = "2020 census tract (state + county + tract)", fips = "county FIPS (Alaska folded)", pop = "2020 Census residents (tract centres file)",
  lon = "population-weighted centre, longitude", lat = "population-weighted centre, latitude", rural24 = "rural flag of the county (2024 codes; Connecticut 0)",
  fed_class = "Fed class of the county: urban / suburban / rural (geography.R G.4)", desert_miles = "the Fed distance: 2 / 5 / 10 miles",
  pop_pl = "residents, 2020 Census redistricting file (P1_001N; equals pop)", aian = "American Indian and Alaska Native alone, 2020 Census (P1_005N)",
  adults = "residents 18 and over, 2020 Census (P3_001N): the adults of membership.R P.5",
  civilian_adults_acs = "civilian population 18 and over, ACS 5-year (B21001_001E)", veterans = "veterans, ACS 5-year (B21001_002E)",
  miles_cu_latest = "miles to the nearest credit union office at the latest access period (tract_access)",
  miles_bank_latest = "miles to the nearest counted bank office at the latest access period", miles_any_latest = "the nearer of the two")
for (column in names(TRACT_MEANINGS)) describe_field("tracts", column, TRACT_MEANINGS[[column]], "Census CenPop2020, 2020 Census PL, ACS 5-year; tract_access", "M13")
MEMBERSHIP_MEANINGS <- c(cu_number = "NCUA charter number", year = "calendar year", qidx = "the report used: the last of the year",
  cu_type = "charter type", rural = "rural flag", fips = "headquarters county", scope = "state_or_dc / puerto_rico / island_area",
  assets_tot = "total assets", members = "members", members_pot = "potential members as reported", members_pot_valid = "members_pot, empty if missing or under 100 (P.1)",
  penetration = "members / members_pot_valid (P.2)", offices = "in_cr offices that quarter (2010Q3 on; empty before)",
  counties_with_offices = "counties holding those offices", rural_offices = "of them in rural counties",
  tom_code = "TOM_CODE in FOICU that quarter", tom_group = "field type (tom_codes.csv)", occupational = "TRUE for an occupational (SEG) field (tom_codes.csv)",
  branch_data = "TRUE when the branch files cover the quarter (2010Q3 on)", members_per_office = "members / offices (P.3)",
  flag_penetration_above_1 = "TRUE if penetration > 1 (implausible, kept)", flag_potential_missing = "TRUE if members_pot_valid is empty",
  flag_members_per_office_high = "TRUE if members per office > 20,000")
for (column in names(MEMBERSHIP_MEANINGS)) describe_field("cu_membership", column, MEMBERSHIP_MEANINGS[[column]], "cr, sites, foicu (membership.R)", "M13")
REACH_MEANINGS <- c(cu_number = "NCUA charter number", period = "the reach period (qidx)", offices_located = "its located offices that quarter",
  tracts_reached = "tracts within the Fed distance of at least one of its offices", reach_adults = "adults of those tracts (not shared)",
  reach_adults_shared = "CONSTRUCTED POTENTIAL MEMBERS: its share of those adults, shared by members among the credit unions reaching each tract (P.5)",
  tracts_shared_with_others = "of its tracts, those reached by another credit union too", members = "members that quarter",
  members_pot_valid = "reported potential members (P.1)", rural = "rural flag", fips = "headquarters county", cu_type = "charter type",
  tom_group = "field type that quarter (tom_codes.csv)", occupational = "TRUE for an occupational (SEG) field: the constructed measure means least here",
  members_per_reach = "members / reach_adults_shared", reported_to_constructed = "members_pot_valid / reach_adults_shared")
for (column in names(REACH_MEANINGS)) describe_field("cu_reach", column, REACH_MEANINGS[[column]], "sites, tracts, cr, foicu (membership.R)", "M13")
COUNTY_MEMBERS_MEANINGS <- c(fips = "county FIPS", year = "calendar year", cus_headquartered = "universe credit unions headquartered in the county",
  members_hq = "their members", members_offices = "members spread over offices in equal shares, summed over the county's offices (2010 on)",
  cus_with_offices = "credit unions with an office in the county", population = "residents (county_year)",
  branch_data = "TRUE when the branch files cover the year", members_per_resident_hq = "members_hq / population (P.4)",
  members_per_resident_offices = "members_offices / population (P.4)", rural24 = "rural flag (2024 codes; Connecticut 0)")
for (column in names(COUNTY_MEMBERS_MEANINGS)) describe_field("county_members", column, COUNTY_MEMBERS_MEANINGS[[column]], "cu_membership, sites, county_year (membership.R)", "M13")

finish_script(c("tracts", "cu_membership", "cu_reach", "county_members"))
cat("\nNext: 12_reconcile.R\n")
