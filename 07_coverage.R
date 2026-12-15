## ============================================================================
## 07_coverage.R  (module M8)  --  a credit union or a bank here, next door, or within 10 miles?
## ============================================================================
## WHAT THIS SCRIPT MAKES
##   adjacency         one row per pair of neighbouring counties (both directions)
##   access            gains coverage definitions 1 and 2 (coverage.R) for every
##                     county and period: a credit union office / a bank branch
##                     IN THE COUNTY, and IN OR NEXT TO it; either ("any"), both,
##                     the four-way mix and the reach ("in the county" / "next
##                     door only" / "none in or next to"). 06 already put
##                     definitions 3 and 4 on it (within 10 miles; within the
##                     Fed distance).
##   coverage_summary  THE ANSWER BOOK. For every period, group (rural / not
##                     rural / all), definition and category (no credit union, no
##                     bank, no depository, missing at least one, credit union
##                     only, bank only, both): how many counties and how many
##                     residents, with the base each share is of.
##
## THE DEFINITIONS live in coverage.R (C.1 to C.4). Read it first. In short:
##   1 IN THE COUNTY   2 IN OR NEXT TO THE COUNTY   3 WITHIN 10 MILES   4 WITHIN THE FED DISTANCE
##   each for credit unions, for banks, for either and for both.
##
## HOW TO ANSWER A QUESTION (after 15_load_master.R)
##   How many rural counties have a credit union office but no bank branch?
##     coverage_summary |> filter(quarter == "2026Q1", group == "rural",
##                                definition == "in the county", category == "credit union only")
##   Which counties are they?
##     access |> filter(period == label_to_index("2026Q1"), rural24 == 1, mix_in_county == "credit union only")
##   How many rural residents have no depository within 10 miles?
##     coverage_summary |> filter(quarter == "2026Q1", group == "rural",
##                                definition == "within 10 miles", category == "no depository (neither)")
##
## v1 AT 2026Q1, offices of credit unions with $1m or more:
##   RQ9: 760 rural counties had no office of their own; 695 of them had one next
##        door; 65 had none in or next to them.
##   the distance maps (Sep 2026): 885 rural counties where more than half the
##        residents live over 10 miles from an office; 459 where the average
##        resident lives over 20 miles away (3.9 million people).
##   M8.6 recomputes all six.
##
## INPUTS   the Census county adjacency file (2024); access, tract_access (06);
##          offices_q, sites (04); banks_q (05)
## RUN      after 06_access.R, block by block.
## ============================================================================

start_script("07_coverage")
need(c("county_series"), from = "02_counties")
need(c("LAST_QUARTER"), from = "03_callreport")
need(c("sites", "offices_q"), from = "04_sites")
need(c("banks_q"), from = "05_banks")
need(c("access", "tract_access", "ACCESS_PERIODS"), from = "06_access")
REF_Q <- label_to_index(REFERENCE_QUARTER)

## M8.1  Read the Census county adjacency file ------------------------------------------
## WHAT: every county with each neighbour, one pair per row, both directions,
## plus each county as its own neighbour. Self-pairs are removed, retired
## codes mapped, Alaska folded.
## CHECK: about 3,100 counties with five or six neighbours each on average.
block("M8.1", "The county adjacency file")
adjacency_file <- download_file("https://www2.census.gov/geo/docs/reference/county_adjacency/county_adjacency2024.txt",
                                file.path(CACHE_DIR, "county_adjacency2024.txt"))
first_line  <- readLines(adjacency_file, n = 1, warn = FALSE)
DELIMITER   <- if (grepl("|", first_line, fixed = TRUE)) "|" else "\t"          # 2024: pipes; 2010: tabs
HAS_HEADER  <- !grepl("^[0-9]{5}$", trimws(strsplit(first_line, DELIMITER, fixed = TRUE)[[1]][2]))
cat("  separator:", if (DELIMITER == "|") "pipe" else "tab", "| first line is", if (HAS_HEADER) "a header" else "data", "\n")   ## LOOK
adjacency_raw <- read_text_file(adjacency_file, latin1 = TRUE, sep = DELIMITER, header = HAS_HEADER, quote = "", fill = TRUE)
names(adjacency_raw)[1:4] <- c("county_name", "fips", "neighbor_name", "neighbor_fips")
adjacency <- adjacency_raw |>
  mutate(fips = suppressWarnings(as.integer(fips)), neighbor_fips = suppressWarnings(as.integer(neighbor_fips))) |>
  filter(!is.na(fips), !is.na(neighbor_fips)) |>
  mutate(fips = fold_alaska(fix_old_fips(sprintf("%05d", fips))), neighbor_fips = fold_alaska(fix_old_fips(sprintf("%05d", neighbor_fips)))) |>
  filter(fips != neighbor_fips, is_state_or_dc_fips(fips), is_state_or_dc_fips(neighbor_fips)) |>
  distinct(fips, neighbor_fips) |>
  arrange(fips, neighbor_fips) |>
  as.data.frame()
neighbours_per_county <- adjacency |> count(fips, name = "n_neighbours")
cat("  adjacency:", fmt(nrow(adjacency)), "pairs;", fmt(nrow(neighbours_per_county)), "counties; mean neighbours",
    round(mean(neighbours_per_county$n_neighbours), 2), "\n")                                   ## LOOK
review("R07-01", "Neighbours per county (the Census adjacency file, 50 states + DC)",
       numbers_summary(neighbours_per_county |> left_join(county_series |> select(fips, rural24), by = "fips"), "n_neighbours", by = "rural24"),
       "rows: every county of the 50 states + DC as a time series has them (Alaska folded), less the counties of R07-09, split by rural24; median about 5-6 neighbours (L3-AD-02 keeps the mean between 4 and 8); minimum 1; the max believable for a real county (look the largest up on a map)")

## M8.2  What the neighbours hold, period by period -----------------------------------------
## WHAT: for every county and period, the credit union offices and the counted
## bank branches of all its neighbours together (the bank layer of the SOD year
## 06 matched to the period). A county whose neighbours hold nothing gets zero.
block("M8.2", "Offices and branches next door")
neighbour_sums <- data.frame()
for (PERIOD in ACCESS_PERIODS) {
  SOD_YEAR_OF_PERIOD <- unique(access$sod_year[access$period == PERIOD])[1]
  neighbour_sums <- rbind(neighbour_sums, adjacency |>
    left_join(offices_q |> filter(qidx == PERIOD) |> select(neighbor_fips = fips, offices), by = "neighbor_fips") |>
    left_join(banks_q |> filter(year == SOD_YEAR_OF_PERIOD) |> select(neighbor_fips = fips, bank_branches), by = "neighbor_fips") |>
    group_by(fips) |>
    summarise(cu_offices_adj = sum(offices, na.rm = TRUE), bank_branches_adj = sum(bank_branches, na.rm = TRUE), .groups = "drop") |>
    mutate(period = PERIOD))
}
access <- access |>
  select(-any_of(c("cu_offices_adj", "bank_branches_adj", "has_neighbours"))) |>
  left_join(neighbour_sums, by = c("fips", "period")) |>
  mutate(has_neighbours = fips %in% adjacency$fips,
         cu_offices_adj = coalesce(cu_offices_adj, 0L), bank_branches_adj = coalesce(bank_branches_adj, 0L))

## M8.3  Coverage definitions 1 and 2 ------------------------------------------------------------
## WHAT: for every county and period (coverage.R, C.1 and C.3):
##   1. IN THE COUNTY     cu_in_county  = a credit union office in the county
##                        bank_in_county = a counted bank branch in the county
##   2. IN OR NEXT TO IT  cu_nearby  = in the county, or an office next door
##                        bank_nearby = the same for bank branches
##   and for each: any_ (a credit union OR a bank), both_ (a credit union AND a
##   bank), the four-way mix_ (both / credit union only / bank only / neither),
##   and reach_ (in the county / next door only / none in or next to).
## Connecticut is left EMPTY (NA): its offices carry the 2022 planning regions,
## its tracts the old counties (coverage.R, C.4).
## CHECK: the tables below; M8.5 proves every column against its definition.
block("M8.3", "Coverage definitions 1 and 2: in the county, in or next to it")
access <- access |>
  mutate(cu_in_county   = if_else(ct, NA, cu_offices > 0),
         bank_in_county = if_else(ct, NA, bank_branches_own > 0),
         any_in_county  = cu_in_county | bank_in_county,
         both_in_county = cu_in_county & bank_in_county,
         mix_in_county  = coverage_mix(cu_in_county, bank_in_county),
         cu_nearby      = if_else(ct, NA, cu_in_county | cu_offices_adj > 0),
         bank_nearby    = if_else(ct, NA, bank_in_county | bank_branches_adj > 0),
         any_nearby     = cu_nearby | bank_nearby,
         both_nearby    = cu_nearby & bank_nearby,
         mix_nearby     = coverage_mix(cu_nearby, bank_nearby),
         reach_cu       = coverage_reach(cu_in_county, cu_nearby),
         reach_bank     = coverage_reach(bank_in_county, bank_nearby),
         reach_any      = coverage_reach(any_in_county, any_nearby)) |>
  arrange(period, fips) |>
  as.data.frame()
rural_latest <- access |> filter(period == LAST_QUARTER, rural24 == 1)
review("R07-02", paste0("Rural counties at ", quarter_label(LAST_QUARTER), ": in the county (mix_in_county) vs in or next to it (mix_nearby)"),
       rural_latest |> count(mix_in_county, mix_nearby),
       "moving from 'in the county' to 'in or next to it' only ever adds coverage: no county goes from 'both' to anything else; most 'bank only' counties become 'both' once neighbours count")
review("R07-03", paste0("Rural counties at ", quarter_label(LAST_QUARTER), ": how far you go for a credit union (reach_cu) and for a bank (reach_bank)"),
       rural_latest |> count(reach_cu, reach_bank),
       "far more rural counties reach a credit union only next door (or not at all) than a bank; 'none nearby' rare for banks; the counts add up to the 1,555 rural counties of the series (the 1,556 with Alaska's Chugach and Copper River counted once, as Valdez-Cordova; Connecticut has none)")
review("R07-04", paste0("Rural counties at ", quarter_label(LAST_QUARTER), ": an office in the county vs one within 10 miles of most residents"),
       rural_latest |> count(cu_in_county, mostly_no_cu_10mi),
       "the two definitions mostly agree, but not always: some counties with an office still leave most residents over 10 miles away (large counties), and some without one are covered from next door")

## M8.4  The answer book: coverage_summary -----------------------------------------------------------
## WHAT: one line per period x group x definition x category, with
##   counties      counties in the category. Definitions 1 and 2: the county
##                 itself is in it. Definitions 3 and 4: more than half of the
##                 county's residents are in it (coverage.R, C.1).
##   residents     residents in the category (2020 census)
##   base_counties, base_residents   what the shares are OF. Connecticut is out
##                 of definitions 1, 2 and 4, so their bases are a little smaller
##                 outside the rural group (coverage.R, C.4).
##   pct_counties, pct_residents     the shares, in percent
## HOW IT IS BUILT: for each definition, every county gets its residents in
## each of the four mix categories. (Definitions 1 and 2: all of them sit in
## the county's own category. Definitions 3 and 4: the tract counts from 06.)
## The seven categories are sums of the four (coverage.R, C.3).
## CHECK: the two printed tables; M8.5 checks the book's own arithmetic.
block("M8.4", "coverage_summary: the answer book")
by_definition <- bind_rows(
  access |> filter(!is.na(mix_in_county)) |>
    transmute(fips, period, rural24, pop, definition = "in the county",
              res_both = pop * (mix_in_county == "both"), res_cu_only = pop * (mix_in_county == "credit union only"),
              res_bank_only = pop * (mix_in_county == "bank only"), res_neither = pop * (mix_in_county == "neither")),
  access |> filter(!is.na(mix_nearby)) |>
    transmute(fips, period, rural24, pop, definition = "in or next to the county",
              res_both = pop * (mix_nearby == "both"), res_cu_only = pop * (mix_nearby == "credit union only"),
              res_bank_only = pop * (mix_nearby == "bank only"), res_neither = pop * (mix_nearby == "neither")),
  access |>
    transmute(fips, period, rural24, pop, definition = "within 10 miles",
              res_both = residents_both_10mi, res_cu_only = residents_cu_only_10mi,
              res_bank_only = residents_bank_only_10mi, res_neither = residents_no_depository_10mi),
  access |> filter(!is.na(residents_both_fed)) |>
    transmute(fips, period, rural24, pop, definition = "within the Fed distance",
              res_both = residents_both_fed, res_cu_only = residents_cu_only_fed,
              res_bank_only = residents_bank_only_fed, res_neither = residents_no_depository_fed))
by_category <- bind_rows(
  by_definition |> mutate(category = "no credit union",         residents = res_bank_only + res_neither),
  by_definition |> mutate(category = "no bank",                 residents = res_cu_only + res_neither),
  by_definition |> mutate(category = "no depository (neither)", residents = res_neither),
  by_definition |> mutate(category = "missing at least one",    residents = res_cu_only + res_bank_only + res_neither),
  by_definition |> mutate(category = "credit union only",       residents = res_cu_only),
  by_definition |> mutate(category = "bank only",               residents = res_bank_only),
  by_definition |> mutate(category = "both",                    residents = res_both)) |>
  mutate(county_in_category = residents > MOSTLY_SHARE * pop)
coverage_summary <- bind_rows(
  by_category |> mutate(group = if_else(rural24 == 1, "rural", "not rural")),
  by_category |> mutate(group = "all")) |>
  group_by(period, group, definition, category) |>
  summarise(counties = sum(county_in_category), residents = sum(residents),
            base_counties = n(), base_residents = sum(pop), .groups = "drop") |>
  mutate(quarter       = quarter_label(period),
         pct_counties  = round(100 * counties / base_counties, 2),
         pct_residents = round(100 * residents / base_residents, 2),
         group_order      = match(group, c("rural", "not rural", "all")),
         definition_order = match(definition, COVERAGE_DEFINITIONS$definition),
         category_order   = match(category, COVERAGE_CATEGORIES$category)) |>
  arrange(period, group_order, definition_order, category_order) |>
  select(quarter, period, group, definition, category, counties, base_counties, pct_counties,
         residents, base_residents, pct_residents) |>
  as.data.frame()
rm(by_definition, by_category)
book_latest <- coverage_summary |> filter(period == LAST_QUARTER, group == "rural")
review("R07-05", paste("THE ANSWER BOOK -- rural COUNTIES at", quarter_label(LAST_QUARTER), "(distance definitions: more than half the residents)"),
       book_latest |> select(definition, category, counties) |> tidyr::pivot_wider(names_from = definition, values_from = counties),
       "in each definition: 'missing at least one' = 'no credit union' + 'no bank' - 'no depository'; 'credit union only' + 'bank only' + 'both' + 'no depository' = every rural county with a value; 'in or next to' never shows more gaps than 'in the county'; definitions 3 and 4 equal for rural counties (all have the 10-mile Fed distance)")
review("R07-06", paste("THE ANSWER BOOK -- rural RESIDENTS (millions) at", quarter_label(LAST_QUARTER)),
       book_latest |> mutate(residents_m = round(residents / 1e6, 2)) |> select(definition, category, residents_m) |>
         tidyr::pivot_wider(names_from = definition, values_from = residents_m),
       "the categories of each definition add up the same way as the counties; residents with no credit union within 10 miles near the share of R06-04; rural residents in total about 26 million (2020 Census, v1: 26.1)")
review("R07-07", "Rural counties with NO credit union, by definition, every period",
       coverage_summary |> filter(group == "rural", category == "no credit union") |>
         select(quarter, definition, counties) |> tidyr::pivot_wider(names_from = definition, values_from = counties),
       "a slow rise over time as rural offices close; no period that jumps; 'in or next to the county' far below 'in the county'; this table counts offices of every size, so at 2026Q1 it is at or below v1's $1m+ numbers (760 rural counties with no office, 65 with none next door either; R07-08 compares like with like)", n = 30)
cat("  coverage_summary:", fmt(nrow(coverage_summary)), "lines =", length(ACCESS_PERIODS), "periods x 3 groups x",
    nrow(COVERAGE_DEFINITIONS), "definitions x", nrow(COVERAGE_CATEGORIES), "categories\n")   ## LOOK

## M8.5  CHECKS: every coverage column against its definition, and the book's arithmetic ------------------
## WHAT: coverage_identities() (coverage.R, C.6) rewrites every definition a
## second way, in base R, and counts the rows where the two disagree. Then the
## answer book is checked against the rules of sets: the four mix categories
## add up to the whole; a union is the sum of its parts less their overlap;
## "in the county" sits inside "in or next to"; definitions 3 and 4 agree in
## every rural county.
## CHECK: every line PASS.
block("M8.5", "Checks of the coverage definitions")
COVERAGE_CHECKS <- coverage_identities(access, tract_access)
for (i in seq_len(nrow(COVERAGE_CHECKS))) {
  check(COVERAGE_CHECKS$violations[i] == 0, paste0("L4-", COVERAGE_CHECKS$id[i]), COVERAGE_CHECKS$statement[i],
        COVERAGE_CHECKS$violations[i], 0)
}
book_wide <- coverage_summary |>
  select(period, group, definition, category, counties, residents, base_counties, base_residents) |>
  tidyr::pivot_wider(names_from = category, values_from = c(counties, residents))
check(nrow(coverage_summary) == length(ACCESS_PERIODS) * 3 * nrow(COVERAGE_DEFINITIONS) * nrow(COVERAGE_CATEGORIES) &
        nrow(distinct(coverage_summary, period, group, definition, category)) == nrow(coverage_summary), "L2-CV-S0",
      "the answer book has exactly one line per period x group x definition x category", nrow(coverage_summary))
check(all(abs(book_wide$`residents_both` + book_wide$`residents_credit union only` + book_wide$`residents_bank only` +
              book_wide$`residents_no depository (neither)` - book_wide$base_residents) < 1e-6), "L4-CV-S1",
      "residents: both + credit union only + bank only + neither = all residents, on every line of the book")
check(all(abs(book_wide$`residents_missing at least one` -
              (book_wide$`residents_no credit union` + book_wide$`residents_no bank` - book_wide$`residents_no depository (neither)`)) < 1e-6),
      "L4-CV-S2", "residents: missing at least one = no credit union + no bank - neither (the union of the two gaps)")
county_book <- book_wide |> filter(definition %in% c("in the county", "in or next to the county"))
check(all(county_book$`counties_both` + county_book$`counties_credit union only` + county_book$`counties_bank only` +
            county_book$`counties_no depository (neither)` == county_book$base_counties) &
        all(county_book$`counties_no credit union` == county_book$`counties_bank only` + county_book$`counties_no depository (neither)`),
      "L4-CV-S3", "counties (definitions 1 and 2): the four mix categories add up to all counties; no credit union = bank only + neither")
mostly_flags <- access |>
  mutate(group = if_else(rural24 == 1, "rural", "not rural")) |>
  group_by(period, group) |>
  summarise(no_cu_10mi = sum(mostly_no_cu_10mi), no_depository_10mi = sum(mostly_no_depository_10mi), .groups = "drop") |>
  left_join(book_wide |> filter(definition == "within 10 miles") |>
              select(period, group, book_no_cu = `counties_no credit union`, book_no_depository = `counties_no depository (neither)`),
            by = c("period", "group"))
check(all(mostly_flags$no_cu_10mi == mostly_flags$book_no_cu & mostly_flags$no_depository_10mi == mostly_flags$book_no_depository),
      "L4-CV-S4", "counties (within 10 miles): the book's counts equal the counties whose 'mostly' flags 06 set")
nesting <- book_wide |>
  filter(definition %in% c("in the county", "in or next to the county")) |>
  select(period, group, definition, no_cu = `counties_no credit union`, no_bank = `counties_no bank`,
         neither = `counties_no depository (neither)`) |>
  tidyr::pivot_wider(names_from = definition, values_from = c(no_cu, no_bank, neither))
check(all(nesting$`no_cu_in or next to the county` <= nesting$`no_cu_in the county` &
            nesting$`no_bank_in or next to the county` <= nesting$`no_bank_in the county` &
            nesting$`neither_in or next to the county` <= nesting$`neither_in the county`),
      "L4-CV-S5", "no office in or next to a county is never more common than no office in it (credit unions, banks, neither)")
rural_3_vs_4 <- coverage_summary |> filter(group == "rural", definition %in% c("within 10 miles", "within the Fed distance")) |>
  select(period, definition, category, counties, residents) |>
  tidyr::pivot_wider(names_from = definition, values_from = c(counties, residents))
check(all(rural_3_vs_4$`counties_within 10 miles` == rural_3_vs_4$`counties_within the Fed distance` &
            abs(rural_3_vs_4$`residents_within 10 miles` - rural_3_vs_4$`residents_within the Fed distance`) < 1e-6),
      "L4-CV-S6", "rural group: definitions 3 and 4 give the same counties and residents in every category and period")

## M8.6  The v1 comparisons ($1m-and-over credit unions at 2026Q1) ------------------------------------
## WHAT: v1 measured from the offices of credit unions with $1m or more, so these
## lines do too (the tables above use every size). RQ9: no office in the county
## / one next door / none in or next to. The maps: counties where more than half
## the residents are over 10 miles from an office; counties whose average
## resident is over 20 miles away, and their people.
block("M8.6", "v1 comparisons: RQ9 and the distance maps")
est_offices_ref <- sites |>
  filter(qidx == REF_Q, in_cr, est_cu, !foreign, !island_area, !is.na(rural_site)) |>
  distinct(fips)
rural_counties <- county_series |> filter(is_state_or_dc, rural24 == 1) |> select(fips)
no_office <- rural_counties |>
  filter(!fips %in% est_offices_ref$fips) |>
  mutate(office_next_door = fips %in% adjacency$fips[adjacency$neighbor_fips %in% est_offices_ref$fips])
review("R07-08", paste("Rural counties with no office of their own at", REFERENCE_QUARTER, "($1m+ credit unions), and whether one is next door"),
       no_office |> count(office_next_door),
       "v1 (RQ9): 760 rural counties with no office; 695 with one next door; 65 with none nearby")
check_expected("rural_counties_no_office_2026Q1",        nrow(no_office),                 "L5-AD-01")
check_expected("rural_counties_office_next_door_2026Q1", sum(no_office$office_next_door),  "L5-AD-02")
check_expected("rural_counties_none_nearby_2026Q1",      sum(!no_office$office_next_door), "L5-AD-03")
est_distance_ref <- tract_access |>
  filter(period == REF_Q, rural24 %in% 1) |>
  group_by(fips) |>
  summarise(share_over10 = sum(pop[miles_cu_est > COVERAGE_MILES]) / sum(pop),
            mean_miles   = sum(miles_cu_est * pop) / sum(pop),
            pop          = sum(pop),                                   # LAST on purpose (06, M7.5)
            .groups = "drop")
cat("  $1m+ offices at", REFERENCE_QUARTER, ": rural counties with more than half the residents over 10 miles:",
    sum(est_distance_ref$share_over10 > MOSTLY_SHARE), "| average resident over 20 miles:", sum(est_distance_ref$mean_miles > 20),
    "counties,", round(sum(est_distance_ref$pop[est_distance_ref$mean_miles > 20]) / 1e6, 2), "million people\n")   ## LOOK
check_expected("rural_counties_mostly_far10_2026Q1", sum(est_distance_ref$share_over10 > MOSTLY_SHARE), "L5-CV-01")
check_expected("rural_counties_mean_over20_2026Q1",  sum(est_distance_ref$mean_miles > 20), "L5-CV-02")
check_expected("rural_residents_mean_over20_2026Q1_millions", round(sum(est_distance_ref$pop[est_distance_ref$mean_miles > 20]) / 1e6, 2), "L5-CV-03")

## M8.7  CHECKS on the adjacency file ------------------------------------------------------------
block("M8.7", "Checks on adjacency")
reversed <- adjacency |> select(fips = neighbor_fips, neighbor_fips = fips) |> mutate(has_reverse = TRUE)   # select() renames both at once
symmetry <- adjacency |> left_join(reversed, by = c("fips", "neighbor_fips"))
check(all(symmetry$has_reverse %in% TRUE), "L4-AD-01", "adjacency is symmetric (if A lists B, B lists A)", sum(!symmetry$has_reverse %in% TRUE), 0)
check(nrow(neighbours_per_county) > 3000, "L3-AD-01", "over 3,000 counties have at least one neighbour", nrow(neighbours_per_county), "> 3,000")
check(mean(neighbours_per_county$n_neighbours) > 4 & mean(neighbours_per_county$n_neighbours) < 8, "L3-AD-02",
      "mean neighbours per county between 4 and 8", round(mean(neighbours_per_county$n_neighbours), 2), "4-8")
islands <- access |> filter(period == LAST_QUARTER, !has_neighbours, !ct)
review("R07-09", "Counties with no neighbour in the adjacency file", islands |> select(fips, rural24, pop),
       "only counties cut off by water, if any (Hawaii's islands; an Alaska borough reached only by sea, and the like): the Census file pairs some island counties across water, so the list can be short or empty; never a mainland county -- DC or a mainland county here means the adjacency file is wrong or cut short")
check(nrow(islands) < 25, "L3-AD-03", "fewer than 25 counties (outside Connecticut) without a neighbour", nrow(islands), "< 25", soft = TRUE)
check(all(access$reach_any[!access$ct] %in% COVERAGE_REACH_LABELS), "L2-AD-01", "every county-period outside Connecticut has a reach")

## M8.8  Describe every column ------------------------------------------------------------------
block("M8.8", "Codebook lines")
describe_field("adjacency", "fips",          "county FIPS (Alaska folded)", "Census county adjacency file 2024", "M8")
describe_field("adjacency", "neighbor_fips", "FIPS of a neighbouring county; pairs in both directions; no self-pairs", "Census county adjacency file 2024", "M8")
COVERAGE_MEANINGS <- c(
  cu_offices_adj    = "universe credit union offices in all neighbouring counties together, in the period",
  bank_branches_adj = "counted bank branches in all neighbouring counties together, in the SOD year",
  has_neighbours    = "FALSE for counties with no neighbour in the Census file (islands; Connecticut's old counties)",
  cu_in_county      = "coverage definition 1: TRUE if a credit union office is in the county (empty in Connecticut)",
  bank_in_county    = "coverage definition 1: TRUE if a counted bank branch is in the county",
  any_in_county     = "a credit union office OR a bank branch in the county",
  both_in_county    = "a credit union office AND a bank branch in the county",
  mix_in_county     = "in the county: both / credit union only / bank only / neither",
  cu_nearby         = "coverage definition 2: TRUE if a credit union office is in the county or a neighbouring county",
  bank_nearby       = "coverage definition 2: TRUE if a counted bank branch is in the county or a neighbouring county",
  any_nearby        = "a credit union office OR a bank branch in or next to the county",
  both_nearby       = "a credit union office AND a bank branch in or next to the county (not necessarily the same county)",
  mix_nearby        = "in or next to the county: both / credit union only / bank only / neither",
  reach_cu          = "credit unions: in the county / next door only / none in or next to",
  reach_bank        = "banks: in the county / next door only / none in or next to",
  reach_any         = "any depository: in the county / next door only / none in or next to")
for (column in names(COVERAGE_MEANINGS)) describe_field("access", column, COVERAGE_MEANINGS[[column]], "offices_q / banks_q + adjacency; coverage.R", "M8")
BOOK_MEANINGS <- c(
  quarter = "the quarter, as text (2026Q1)", period = "quarter index (as in access)",
  group = "rural (statutory, 2024 codes) / not rural / all -- 50 states + DC",
  definition = "in the county / in or next to the county / within 10 miles / within the Fed distance (coverage.R, C.1)",
  category = "no credit union / no bank / no depository (neither) / missing at least one / credit union only / bank only / both (coverage.R, C.3)",
  counties = "counties in the category; for the distance definitions, counties where more than half the residents are in it",
  base_counties = "counties the share is of (Connecticut is out of definitions 1, 2 and 4)",
  pct_counties = "counties / base_counties, percent",
  residents = "residents in the category (2020 census)", base_residents = "residents the share is of",
  pct_residents = "residents / base_residents, percent")
for (column in names(BOOK_MEANINGS)) describe_field("coverage_summary", column, BOOK_MEANINGS[[column]], "access; coverage.R", "M8")

finish_script(c("adjacency", "access", "coverage_summary"))
cat("\nNext: 08_census.R\n")
