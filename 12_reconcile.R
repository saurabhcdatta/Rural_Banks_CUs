## ============================================================================
## 12_reconcile.R  (module M4)  --  do the tables agree, and the ANCHORS
## ============================================================================
## WHAT THIS SCRIPT DOES
##   1. Re-runs the universe and geography gates on everything built so far.
##   2. Checks that the tables agree with one another (level L4).
##   3. Cross-checks the entry types of 03 with the branch files: an entrant
##      with offices BEFORE its first Call Report existed before it entered.
##   4. Computes the ANCHORS: every number the report quotes, in ONE place,
##      each with its formula in words. A slide, map or paragraph quotes an
##      anchor, never a number typed by hand. Both headline counts are anchors:
##      the institution count of every size (474 at 2026Q1) and the regression
##      sample of $1 million or more (463).
## VERSION 2.0 (this script was 09_reconcile.R): the gates also cover the exits
## (exits.R) and the FOICU table; the cross-table checks cover the Version 2.0
## tables; new anchors for RQ15, RQ16, tribal access and membership.
## RUN      after 11_membership.R, block by block.
## ============================================================================

start_script("12_reconcile")
need(c("county", "county_series"), from = "08_census")
need(c("cr", "FIRST_QUARTER", "LAST_QUARTER"), from = "03_callreport")
need(c("cu", "sites", "offices_q", "atms", "atms_q", "ATM_QUARTERS", "foicu"), from = "04_sites")
need(c("bank_branches", "banks_q", "bank_flows"), from = "05_banks")
need(c("tract_access", "ACCESS_PERIODS"), from = "06_access")
need(c("access", "adjacency", "coverage_summary"), from = "07_coverage")
need(c("cu_exits", "cu_difficulty"), from = "09_exits")
need(c("county_year", "cu_year"), from = "10_local_economy")
need(c("tracts", "cu_membership", "cu_reach", "county_members"), from = "11_membership")
REF_Q <- label_to_index(REFERENCE_QUARTER)

## M4.1  The gates, once more --------------------------------------------------------------
block("M4.1", "Universe and geography gates")
assert_universe(cr, "12_reconcile.R")
assert_geography(county, "12_reconcile.R")
assert_sites_universe(sites, cr, "12_reconcile.R")
assert_sites_universe(atms, cr, "12_reconcile.R, ATM locations")
assert_sites_universe(foicu, cr, "12_reconcile.R, FOICU")
assert_exits(cu_exits, cu, LAST_QUARTER, "12_reconcile.R")

## M4.2  Do the tables agree with one another ----------------------------------------------
## Connecticut is the one exception: the county table carries its 2022
## planning regions, while older Call Reports, branch files, SOD files and the
## 2020 tracts carry its eight old counties. Connecticut is never rural, so
## those codes are allowed through.
block("M4.2", "Cross-table checks")
KNOWN_FIPS <- county_series$fips
cr_unknown       <- cr        |> filter(!fips %in% KNOWN_FIPS, substr(fips, 1, 2) != CONNECTICUT_FIPS)
offices_unknown  <- offices_q |> filter(!fips %in% KNOWN_FIPS, substr(fips, 1, 2) != CONNECTICUT_FIPS)
banks_unknown    <- banks_q   |> filter(!fips %in% KNOWN_FIPS, substr(fips, 1, 2) != CONNECTICUT_FIPS)
check(nrow(cr_unknown) == 0,      "L4-XT-01", "every headquarters county in cr is in the county table (Connecticut's old counties allowed)", nrow(cr_unknown), 0)
check(nrow(offices_unknown) == 0, "L4-XT-02", "every county in offices_q is in the county table (Connecticut's old counties allowed)", nrow(offices_unknown), 0)
check(nrow(banks_unknown) == 0,   "L4-XT-03", "every county in banks_q is in the county table (Connecticut's old counties allowed)", nrow(banks_unknown), 0)
atms_unknown     <- atms_q    |> filter(!fips %in% KNOWN_FIPS, substr(fips, 1, 2) != CONNECTICUT_FIPS)
check(nrow(atms_unknown) == 0,   "L4-XT-16", "every county in atms_q is in the county table (Connecticut's old counties allowed)", nrow(atms_unknown), 0)
offices_vs_access <- full_join(offices_q |> filter(qidx == LAST_QUARTER, scope %in% "state_or_dc") |> select(fips, in_offices_q = offices),
                               access |> filter(period == LAST_QUARTER) |> select(fips, in_access = cu_offices), by = "fips") |>
  filter(substr(fips, 1, 2) != CONNECTICUT_FIPS) |>
  mutate(in_offices_q = coalesce(in_offices_q, 0L), in_access = coalesce(in_access, 0L))
check(all(offices_vs_access$in_offices_q == offices_vs_access$in_access), "L4-XT-05",
      "office counts at the last quarter agree between offices_q and access, county by county (outside CT)",
      sum(offices_vs_access$in_offices_q != offices_vs_access$in_access), 0)
atms_vs_access <- full_join(atms_q |> filter(qidx == LAST_QUARTER, scope %in% "state_or_dc") |> select(fips, in_atms_q = atm_locations),
                            access |> filter(period == LAST_QUARTER) |> select(fips, in_access = cu_atm_locations), by = "fips") |>
  filter(substr(fips, 1, 2) != CONNECTICUT_FIPS) |>
  mutate(in_atms_q = coalesce(in_atms_q, 0L), in_access = coalesce(in_access, 0L))
check(!LAST_QUARTER %in% ATM_QUARTERS || all(atms_vs_access$in_atms_q == atms_vs_access$in_access), "L4-XT-17",
      "ATM counts at the last quarter agree between atms_q and access, county by county (outside CT)",
      if (LAST_QUARTER %in% ATM_QUARTERS) sum(atms_vs_access$in_atms_q != atms_vs_access$in_access) else "no ATM file for the last quarter", 0)
hq_coverage <- 100 * mean(unique(cr$cu_number[cr$qidx == LAST_QUARTER]) %in% unique(sites$cu_number[sites$qidx == LAST_QUARTER & sites$main_office & sites$in_cr]))
check(hq_coverage > 95, "L4-XT-06", "over 95% of credit unions in cr at the last quarter have a headquarters site (%)", round(hq_coverage, 1), "> 95", soft = TRUE)
hq_county_agrees <- cr |> filter(qidx == LAST_QUARTER) |> select(cu_number, fips_cr = fips) |>
  inner_join(sites |> filter(qidx == LAST_QUARTER, main_office, in_cr, !is.na(fips)) |> select(cu_number, fips_site = fips), by = "cu_number") |>
  mutate(connecticut = substr(fips_cr, 1, 2) == CONNECTICUT_FIPS & substr(fips_site, 1, 2) == CONNECTICUT_FIPS)   # old counties vs planning regions: not comparable
hq_outside_ct <- hq_county_agrees |> filter(!connecticut)
check(mean(hq_outside_ct$fips_cr == hq_outside_ct$fips_site) > 0.97, "L4-XT-07",
      "the headquarters county in cr and in the branch file agree for over 97% of credit unions at the last quarter, outside Connecticut (%)",
      round(100 * mean(hq_outside_ct$fips_cr == hq_outside_ct$fips_site), 2), "> 97", soft = TRUE)
cross_table <- data.frame(
  what = c("headquarters counties in cr that are not in the county table",
           "office counties in offices_q that are not in the county table",
           "bank office counties in banks_q that are not in the county table",
           "ATM counties in atms_q that are not in the county table",
           "counties where offices_q and access count different offices (last quarter)",
           "counties where atms_q and access count different ATM locations (last quarter)",
           "credit unions in cr at the last quarter with a headquarters site (%)",
           "credit unions whose headquarters county is the same in cr and the branch file, outside Connecticut (%)"),
  value = c(nrow(cr_unknown), nrow(offices_unknown), nrow(banks_unknown), nrow(atms_unknown),
            sum(offices_vs_access$in_offices_q != offices_vs_access$in_access),
            if (LAST_QUARTER %in% ATM_QUARTERS) sum(atms_vs_access$in_atms_q != atms_vs_access$in_access) else NA,
            round(hq_coverage, 2), round(100 * mean(hq_outside_ct$fips_cr == hq_outside_ct$fips_site), 2)),
  want = c("0", "0", "0", "0", "0", "0 (empty when the last quarter has no ATM file)", "over 95", "over 97"))
v2_cross <- data.frame(
  what = c("cu_year rows that are not a credit-union-year of cr", "cu_membership rows that are not a credit-union-year of cr",
           "cu_exits credit unions not in cu", "cu_difficulty credit unions not in cr", "cu_reach credit unions with no cr row that quarter",
           "bank_flows county-years whose offices differ from banks_q", "tracts with no 2020 Census adults"),
  value = c(nrow(anti_join(cu_year, cr |> transmute(cu_number, qidx), by = c("cu_number", "qidx"))),
            nrow(anti_join(cu_membership, cr |> transmute(cu_number, qidx), by = c("cu_number", "qidx"))),
            sum(!cu_exits$cu_number %in% cu$cu_number), sum(!cu_difficulty$cu_number %in% cr$cu_number),
            nrow(anti_join(cu_reach |> transmute(cu_number, qidx = period), cr |> transmute(cu_number, qidx), by = c("cu_number", "qidx"))),
            nrow(bank_flows |> filter(bank_offices > 0) |> select(fips, year, bank_offices) |> full_join(banks_q |> select(fips, year, bank_branches), by = c("fips", "year")) |>
                   filter(is.na(bank_offices) | is.na(bank_branches) | bank_offices != bank_branches)),
            sum(is.na(tracts$adults))),
  want = c("0", "0", "0", "0", "0", "0", "0 (or a handful of tracts the 2020 file lacks)"))
check(all(v2_cross$value[1:6] == 0), "L4-XT-20", "the Version 2.0 tables agree with cr, cu and banks_q (cu_year, cu_membership, cu_exits, cu_difficulty, cu_reach, bank_flows)",
      paste(v2_cross$value[1:6], collapse = " / "), "0 / 0 / 0 / 0 / 0 / 0")
cross_table <- bind_rows(cross_table |> mutate(value = as.character(value)), v2_cross |> mutate(value = as.character(value)))
review("R12-01", paste("Do the tables agree with one another?", quarter_label(LAST_QUARTER), "(Connecticut's old counties allowed)"), cross_table,
       "every count 0; the two percentages above their 'want' (the checks L4-XT-01 to 07, 16-17 and 20 test the same lines)")
county_names <- county |> select(fips, county_name, state, rural24)
hq_county_differs <- hq_outside_ct |>
  filter(fips_cr != fips_site) |>
  left_join(county_names |> rename(fips_cr = fips, name_cr = county_name, state_cr = state, rural_cr = rural24), by = "fips_cr") |>
  left_join(county_names |> rename(fips_site = fips, name_site = county_name, state_site = state, rural_site = rural24), by = "fips_site") |>
  mutate(rural_flag_differs = coalesce(as.numeric(rural_cr), -1) != coalesce(as.numeric(rural_site), -1)) |>
  arrange(desc(rural_flag_differs), cu_number)
review("R12-02", paste("Credit unions whose headquarters county differs between the Call Report and the branch file,", quarter_label(LAST_QUARTER), "(outside Connecticut)"),
       hq_county_differs |> select(cu_number, fips_cr, name_cr, state_cr, rural_cr, fips_site, name_site, state_site, rural_site, rural_flag_differs),
       "a short list (L4-XT-07 wants agreement above 97%): a move between counties, an address on a county line, or a county coded differently. Lines with rural_flag_differs TRUE come first and matter most: the Call Report county decides 'rural' (03_callreport.R), so look up those credit unions' headquarters addresses by hand. Connecticut is left out: its Call Report county can be an old county while the branch file has the 2022 planning region, and Connecticut is never rural", n = 40)

## M4.3  Entry types against the branch files -------------------------------------------------
## WHAT: 03 classified every entrant from the Call Report alone. Here the
## branch files add one fact: did the credit union have offices BEFORE its
## first Call Report? (Such a credit union existed before it "entered".)
## CHECK: the cross-table. A start-up with earlier offices deserves a look.
block("M4.3", "Entry types against the branch files")
site_first_seen <- sites |> group_by(cu_number) |> summarise(site_first_q = min(qidx), .groups = "drop")
cu <- cu |> select(-any_of("site_first_q")) |> left_join(site_first_seen, by = "cu_number")
describe_field("cu", "site_first_q", "first quarter the credit union has any office in the branch files (empty if never)", "sites", "M4")
review("R12-03", "Entrants after the branch files begin: entry type vs offices BEFORE the first Call Report",
       cu |> filter(entered, first_q > min(sites$qidx)) |>
         mutate(offices_before_first_report = !is.na(site_first_q) & site_first_q < first_q) |>
         count(entry_type, offices_before_first_report),
       paste("FALSE for start-ups, charter conversions and renumbered credit unions (a new charter number has no earlier offices); TRUE is expected for insurance conversions",
             "(as privately insured credit unions, type 3, they were already in the branch files before they entered cr); R12-04 lists any start-up with earlier offices, which should be none"))
review("R12-04", "Start-ups that had offices before their first Call Report (want none)",
       cu |> filter(entered, entry_type == "start-up", !is.na(site_first_q), site_first_q < first_q) |>
         transmute(cu_number, first_report = quarter_label(first_q), first_office = quarter_label(site_first_q), year_opened),
       "no rows. A row is a 'start-up' that may really be a conversion or a renumbering: check its name and offices in the branch files and its first Call Report")

## M4.4  THE ANCHORS ----------------------------------------------------------------------------
## WHAT: one line per number the report may quote: key, value, label, table,
## formula in words. 13_freeze writes them to anchors.csv; 15_load_master
## prints them on every load. "ref" = the reference quarter (2026Q1); "latest"
## = the panel's last quarter (the same quarter until a newer panel arrives).
## CHECK: read the printed list. These are the report's numbers.
block("M4.4", "The anchors")
real_counties  <- county |> filter(is_state_or_dc, !is_folded)
rural_series   <- county_series |> filter(is_state_or_dc, !ct, rural24 == 1)
cr_ref         <- cr |> filter(qidx == REF_Q)
cr_latest      <- cr |> filter(qidx == LAST_QUARTER)
cr_first       <- cr |> filter(qidx == FIRST_QUARTER)
coverage_latest <- rural_series |> select(fips, farming) |>
  left_join(access |> filter(period == LAST_QUARTER), by = "fips")
check(all(!is.na(coverage_latest$cu_in_county)), "L4-XT-15", "every rural county has its coverage at the last quarter (a row in access, with definitions 1 and 2)",
      sum(is.na(coverage_latest$cu_in_county)), 0)
providers_latest <- rural_series |> select(fips) |> left_join(offices_q |> filter(qidx == LAST_QUARTER), by = "fips") |> mutate(cus = coalesce(cus, 0L))

add_anchor("first_quarter", FIRST_QUARTER, paste("panel first quarter:", quarter_label(FIRST_QUARTER)), "cr", "min(qidx)")
add_anchor("last_quarter",  LAST_QUARTER,  paste("panel last quarter:", quarter_label(LAST_QUARTER)), "cr", "max(qidx)")
add_anchor("sod_last_year", max(bank_branches$year), "latest FDIC SOD year carried", "bank_branches", "max(year)")
add_anchor("rural_counties", sum(real_counties$rural24), "rural counties, 50 states + DC", "county", "counties with rural24 = 1, 50 states + DC, not the folded Alaska row")
add_anchor("rural_counties_in_series", nrow(rural_series), "rural counties a time series can have (Alaska folded)", "county_series", "county_series rows with rural24 = 1, 50 states + DC, not Connecticut")
add_anchor("counties_changed_status", sum(real_counties$rural13 != real_counties$rural24, na.rm = TRUE), "counties whose rural status differs between the 2013 and 2024 codes", "county", "rural13 != rural24, 50 states + DC")
add_anchor("rural_pop_share_pct", 100 * sum(real_counties$pop2020[real_counties$rural24 == 1], na.rm = TRUE) / sum(real_counties$pop2020, na.rm = TRUE),
           "rural share of 2020 population, %", "county", "pop2020 in rural24 counties / all pop2020, 50 states + DC")
add_anchor("cus_ref",               nrow(cr_ref), paste("credit unions,", REFERENCE_QUARTER, "(types 1 and 2, every size)"), "cr", "rows at the reference quarter")
add_anchor("rural_cus_ref_all",     sum(cr_ref$rural == 1), paste("rural credit unions,", REFERENCE_QUARTER, "-- every size: THE INSTITUTION COUNT"), "cr", "rural = 1 at the reference quarter")
add_anchor("rural_cus_ref_states",  sum(cr_ref$rural == 1 & cr_ref$scope == "state_or_dc"), paste("of which in the 50 states + DC,", REFERENCE_QUARTER), "cr", "rural = 1 and scope state_or_dc")
add_anchor("rural_cus_ref_territories", sum(cr_ref$rural == 1 & cr_ref$scope != "state_or_dc"), paste("of which in the territories,", REFERENCE_QUARTER), "cr", "rural = 1 and scope not state_or_dc")
add_anchor("rural_cus_ref_est",     sum(cr_ref$rural == 1 & cr_ref$est_sample), paste("rural credit unions with $1m or more,", REFERENCE_QUARTER, "-- THE REGRESSION SAMPLE (7 Oct list)"), "cr", "rural = 1 and est_sample")
add_anchor("rural_cus_ref_small",   sum(cr_ref$rural == 1 & !cr_ref$est_sample), paste("rural credit unions under $1m,", REFERENCE_QUARTER), "cr", "rural = 1 and not est_sample")
add_anchor("cus_latest",            nrow(cr_latest), "credit unions, last quarter (every size)", "cr", "rows at the last quarter")
add_anchor("rural_cus_latest",      sum(cr_latest$rural == 1), "rural credit unions, last quarter (every size)", "cr", "rural = 1 at the last quarter")
add_anchor("rural_cus_latest_est",  sum(cr_latest$rural == 1 & cr_latest$est_sample), "rural credit unions with $1m or more, last quarter", "cr", "rural = 1 and est_sample at the last quarter")
add_anchor("rural_cu_share_pct",    100 * mean(cr_latest$rural == 1), "rural share of credit unions, %, last quarter", "cr", "mean of rural x 100")
add_anchor("cus_first",             nrow(cr_first), "credit unions, first quarter", "cr", "rows at the first quarter")
add_anchor("rural_cus_first",       sum(cr_first$rural == 1), "rural credit unions, first quarter (every size)", "cr", "rural = 1 at the first quarter")
add_anchor("rural_assets_bn",       sum(cr_latest$assets_tot[cr_latest$rural == 1]) / 1e9, "rural credit union assets, $bn, last quarter", "cr", "sum of assets_tot where rural = 1, / 1e9")
add_anchor("rural_asset_share_pct", 100 * sum(cr_latest$assets_tot[cr_latest$rural == 1]) / sum(cr_latest$assets_tot), "rural share of system assets, %", "cr", "rural assets / all assets x 100")
add_anchor("rural_members_m",       sum(cr_latest$members[cr_latest$rural == 1], na.rm = TRUE) / 1e6, "members of rural credit unions, millions", "cr", "sum of members where rural = 1, / 1e6")
add_anchor("median_assets_rural_m",    median(cr_latest$assets_tot[cr_latest$rural == 1]) / 1e6, "median assets, rural, $m", "cr", "median assets_tot where rural = 1, / 1e6")
add_anchor("median_assets_nonrural_m", median(cr_latest$assets_tot[cr_latest$rural == 0]) / 1e6, "median assets, non-rural, $m", "cr", "median assets_tot where rural = 0, / 1e6")
add_anchor("rural_entrants",        sum(cu$entered & cu$rural_first == 1 & cu$first_q <= REF_Q), paste("rural credit unions first reporting after", quarter_label(FIRST_QUARTER), "up to", REFERENCE_QUARTER), "cu", "entered and rural_first = 1")
add_anchor("rural_startups",        sum(cu$entry_type == "start-up" & cu$rural_first == 1 & cu$first_q <= REF_Q, na.rm = TRUE), "of which genuine start-ups", "cu", "entry_type start-up")
add_anchor("rural_exits_2011_2025", sum(cu$exited & cu$rural_last == 1 & quarter_year(cu$last_q) >= 2011 & quarter_year(cu$last_q) <= 2025), "rural credit unions whose last report falls in 2011-2025", "cu", "exited, rural_last = 1, year of last_q 2011-2025")
add_anchor("rural_counties_no_office",     sum(!coverage_latest$cu_in_county),   "rural counties with no credit union office, last quarter", "access", "rural series counties with cu_in_county FALSE (coverage definition 1)")
add_anchor("rural_counties_no_bank",       sum(!coverage_latest$bank_in_county), "rural counties with no counted bank branch", "access", "bank_in_county FALSE")
add_anchor("rural_counties_no_depository", sum(!coverage_latest$any_in_county),  "rural counties with neither", "access", "any_in_county FALSE (mix_in_county = neither)")
add_anchor("rural_counties_cu_only",       sum(coverage_latest$mix_in_county == "credit union only"), "rural counties where a credit union office is the only depository (no bank branch)", "access", "mix_in_county = credit union only")
add_anchor("rural_counties_no_office_nor_adjacent", sum(!coverage_latest$cu_nearby), "rural counties with no credit union office in or next to them", "access", "cu_nearby FALSE (coverage definition 2)")
add_anchor("rural_counties_no_depository_nor_adjacent", sum(!coverage_latest$any_nearby), "rural counties with no depository in or next to them", "access", "any_nearby FALSE")
add_anchor("rural_counties_mostly_no_cu_10mi", sum(coverage_latest$mostly_no_cu_10mi), "rural counties where more than half the residents have no credit union office within 10 miles", "access", "mostly_no_cu_10mi TRUE (coverage definition 3)")
add_anchor("rural_single_provider_counties", sum(providers_latest$cus == 1), "rural counties served by exactly one credit union", "offices_q", "rural series counties with cus = 1")
if (LAST_QUARTER %in% ATM_QUARTERS) {          # ATMs: for questions only (never in coverage); only when the last quarter has an ATM file
  atm_offices_latest <- rural_series |> select(fips) |> left_join(offices_q |> filter(qidx == LAST_QUARTER), by = "fips") |>
    mutate(offices_with_atm = coalesce(offices_with_atm, 0L))
  add_anchor("atm_locations_latest", sum(atms_q$atm_locations[atms_q$qidx == LAST_QUARTER]),
             "credit union ATM locations (sites, not machines; a floor), last quarter, 50 states + DC + Puerto Rico", "atms_q", "sum of atm_locations")
  add_anchor("rural_atm_locations_latest", sum(coverage_latest$cu_atm_locations), "credit union ATM locations in rural counties, last quarter", "access", "sum of cu_atm_locations over rural series counties")
  add_anchor("rural_offices_with_atm_latest", sum(atm_offices_latest$offices_with_atm), "credit union offices in rural counties with an ATM on site, last quarter", "offices_q", "sum of offices_with_atm over rural series counties")
  add_anchor("rural_atms_not_at_office_latest", sum(coverage_latest$cu_atms_not_at_office), "credit union ATM locations in rural counties that are not offices (standalone), last quarter", "access", "sum of cu_atms_not_at_office")
  add_anchor("rural_counties_atm_but_no_office", sum(!coverage_latest$cu_in_county & coverage_latest$cu_atm_locations > 0),
             "rural counties with a credit union ATM but no credit union office, last quarter", "access", "cu_in_county FALSE and cu_atm_locations > 0")
}
add_anchor("farming_rural_counties", sum(coverage_latest$farming == 1, na.rm = TRUE), "farming-dependent rural counties", "county", "rural series counties with farming = 1")
add_anchor("farming_rural_counties_no_office", sum(coverage_latest$farming == 1 & !coverage_latest$cu_in_county, na.rm = TRUE), "farming-dependent rural counties with no credit union office", "access", "farming = 1 and cu_in_county FALSE")
add_anchor("rural_residents_m", sum(coverage_latest$pop, na.rm = TRUE) / 1e6, "residents of rural counties (2020 tracts), millions", "access", "sum of pop over rural series counties, / 1e6")
add_anchor("rural_residents_beyond10_cu_m",  sum(coverage_latest$residents_no_cu_10mi) / 1e6, "rural residents more than 10 miles from a credit union office, millions", "access", "sum of residents_no_cu_10mi (coverage definition 3)")
add_anchor("rural_residents_beyond10_any_m", sum(coverage_latest$residents_no_depository_10mi) / 1e6, "rural residents more than 10 miles from any depository, millions", "access", "sum of residents_no_depository_10mi")
add_anchor("rural_residents_cu_only_10mi_m", sum(coverage_latest$residents_cu_only_10mi) / 1e6, "rural residents whose only depository within 10 miles is a credit union, millions", "access", "sum of residents_cu_only_10mi")
add_anchor("residents_desert_any_m", sum(access$residents_no_depository_fed[access$period == LAST_QUARTER], na.rm = TRUE) / 1e6, "residents in Fed banking deserts (any depository), 50 states + DC except Connecticut, millions", "access", "sum of residents_no_depository_fed (coverage definition 4)")
if (any(!is.na(cr$ag_total))) {
  add_anchor("farm_loans_ref_bn", sum(cr_ref$ag_total, na.rm = TRUE) / 1e9, paste("farm loans of all credit unions,", REFERENCE_QUARTER, "$bn"), "cr", "sum of ag_total (042A9)")
  add_anchor("rural_farm_lenders_ref", sum(cr_ref$rural == 1 & cr_ref$ag_total > 0, na.rm = TRUE), paste("rural credit unions with farm loans,", REFERENCE_QUARTER), "cr", "rural = 1 and ag_total > 0")
}
## Version 2.0 anchors: entries in the 2010 window, exits and difficulty (RQ16),
## banks entering and leaving (RQ15), tribal and veteran access, membership.
add_anchor("panel_first_year", quarter_year(FIRST_QUARTER), "first year of the panel (Version 2.0: 2000)", "cr", "year of min(qidx)")
add_anchor("rural_entrants_2010_on", sum(cu$entered & cu$rural_first == 1 & cu$first_q > quarter_index(2010, 1) & cu$first_q <= REF_Q),
           paste("rural credit unions first reporting after 2010Q1 up to", REFERENCE_QUARTER, "(the window of v1's 27; see R03-26)"), "cu", "entered, rural_first = 1, first_q after 2010Q1")
rural_exits_v2 <- cu_exits |> filter(rural_last == 1, scope_last == "state_or_dc", ending != "left the universe: privately insured")
add_anchor("rural_stopped_operating", nrow(rural_exits_v2), paste("rural credit unions (50 states + DC) that stopped operating,", quarter_label(FIRST_QUARTER), "to", quarter_label(LAST_QUARTER), "(conversions out)"),
           "cu_exits", "rural_last = 1, scope state_or_dc, ending not 'left the universe'")
add_anchor("rural_stopped_merged_pct", 100 * mean(rural_exits_v2$ending %in% c("healthy merger", "distressed merger")), "of them merged, %", "cu_exits", "ending healthy or distressed merger")
add_anchor("rural_stopped_healthy_merger_pct", 100 * mean(rural_exits_v2$ending == "healthy merger"), "of them healthy mergers, %", "cu_exits", "ending healthy merger (exits.R)")
add_anchor("rural_stopped_closed", sum(rural_exits_v2$ending == "closed"), "of them closed (liquidation or purchase and assumption)", "cu_exits", "ending closed")
rural_first_episodes <- cu_difficulty |> filter(episode_number == 1, rural_start == 1, scope_start == "state_or_dc", !continued_as_other_charter)
add_anchor("rural_difficulty_episodes", nrow(rural_first_episodes), "rural credit unions (50 states + DC) that hit difficulty: first episodes from 2001", "cu_difficulty",
           "episode_number 1, rural_start 1, states + DC, not continued as another charter")
add_anchor("rural_difficulty_recovered_3y_pct", 100 * mean(rural_first_episodes$status_3y[!is.na(rural_first_episodes$status_3y)] == "recovered"),
           "of them recovered three years after the start, % (of those whose third year is known)", "cu_difficulty", "status_3y = recovered")
add_anchor("rural_difficulty_exited_3y_pct", 100 * mean(rural_first_episodes$status_3y[!is.na(rural_first_episodes$status_3y)] == "exited"),
           "of them exited within three years, %", "cu_difficulty", "status_3y = exited")
last_flow_year <- max(bank_flows$year)
rural_flows <- bank_flows |> filter(rural24 == 1, year > min(year))
add_anchor("rural_bank_entries_since_start", sum(rural_flows$banks_entering, na.rm = TRUE), paste("banks entering a rural county,", min(rural_flows$year), "to", last_flow_year, "(county-entries)"),
           "bank_flows", "sum of banks_entering over rural counties and years")
add_anchor("rural_bank_exits_since_start", sum(rural_flows$banks_leaving, na.rm = TRUE), paste("banks leaving a rural county,", min(rural_flows$year), "to", last_flow_year, "(county-exits)"),
           "bank_flows", "sum of banks_leaving over rural counties and years")
add_anchor("rural_counties_lost_last_bank", sum(rural_flows$banks == 0 & rural_flows$banks_before > 0, na.rm = TRUE),
           paste("rural county-years in which a county lost its last counted bank office,", min(rural_flows$year), "to", last_flow_year), "bank_flows", "banks = 0 and banks_before > 0")
rural_tracts_far <- tracts |> filter(rural24 %in% 1, !is.na(miles_cu_latest))
add_anchor("rural_aian_beyond10_cu_pct", 100 * sum(rural_tracts_far$aian[rural_tracts_far$miles_cu_latest > COVERAGE_MILES], na.rm = TRUE) / sum(rural_tracts_far$aian, na.rm = TRUE),
           "rural American Indian and Alaska Native residents more than 10 miles from a credit union office, % (latest access period)", "tracts", "aian in rural tracts with miles_cu_latest > 10 / all")
add_anchor("rural_veterans_beyond10_cu_pct", 100 * sum(rural_tracts_far$veterans[rural_tracts_far$miles_cu_latest > COVERAGE_MILES], na.rm = TRUE) / sum(rural_tracts_far$veterans, na.rm = TRUE),
           "rural veterans more than 10 miles from a credit union office, % (latest access period)", "tracts", "veterans in rural tracts with miles_cu_latest > 10 / all")
latest_members_year <- max(county_members$year[!is.na(county_members$population) & county_members$branch_data])
members_rural <- county_members |> filter(year == latest_members_year, rural24 == 1, substr(fips, 1, 2) <= "56")
add_anchor("rural_members_per_resident_offices", sum(members_rural$members_offices, na.rm = TRUE) / sum(members_rural$population, na.rm = TRUE),
           paste("members per resident in rural counties, members spread over offices,", latest_members_year), "county_members", "sum of members_offices / sum of population, rural counties")
add_anchor("rural_median_penetration_latest", median(cu_membership$penetration[cu_membership$year == max(cu_membership$year) & cu_membership$rural == 1], na.rm = TRUE),
           "median penetration (members / potential members) of rural credit unions, latest year", "cu_membership", "median penetration where rural = 1")
ANCHORS$value <- round(ANCHORS$value, 4)

## REVIEW: every anchor, side by side with v1 where v1 measured the same thing.
## The v1 column is filled only for anchors defined exactly as v1 defined them,
## and only while the reference quarter is 2026Q1. The coverage anchors count
## offices of EVERY size, v1 counted $1m+ credit unions: R07-08 compares those.
V1_FOR_ANCHOR <- c(rural_counties = "rural_counties_2024", counties_changed_status = "rural_status_changes",
                   cus_ref = "cus_2026Q1", rural_cus_ref_all = "rural_cus_2026Q1_all", rural_cus_ref_states = "rural_cus_2026Q1_states",
                   rural_cus_ref_territories = "rural_cus_2026Q1_territories", rural_cus_ref_est = "rural_cus_2026Q1_est",
                   rural_cus_ref_small = "rural_cus_2026Q1_small", rural_entrants = "rural_entrants", rural_startups = "rural_startups",
                   rural_exits_2011_2025 = "rural_exits_2011_2025", farm_loans_ref_bn = "farm_loans_2026Q1_billions",
                   rural_residents_m = "rural_pop2020_millions")
anchor_book <- ANCHORS |> select(key, value, label)
if (UNIVERSE$first_year != 2010) V1_FOR_ANCHOR <- V1_FOR_ANCHOR[!names(V1_FOR_ANCHOR) %in% c("rural_entrants", "rural_startups")]   # v1 counted entries from 2010 (R03-26)
anchor_book$v1_key <- if (REFERENCE_QUARTER == "2026Q1") unname(V1_FOR_ANCHOR[anchor_book$key]) else NA_character_
anchor_book <- anchor_book |>
  left_join(EXPECTED |> select(v1_key = key, v1 = value, tolerance), by = "v1_key") |>
  mutate(agrees = ifelse(is.na(v1), "", ifelse(abs(value - v1) <= tolerance, "yes", "NO")),
         value  = ifelse(key %in% c("first_quarter", "last_quarter"), quarter_label(value),        # 8105 -> "2026Q1"
                         ifelse(grepl("year", key), as.character(value),
                                vapply(value, function(v) format(v, big.mark = ",", scientific = FALSE, drop0trailing = TRUE), character(1))))) |>
  select(key, value, v1, tolerance, agrees, label)
review("R12-05", "THE ANCHORS: every number the report may quote, with v1 where v1 measured the same thing", anchor_book,
       paste0("agrees = yes on every line with a v1 value (at 2026Q1: 4,250 credit unions; 474 rural = 467 states + 7 territories = 463 with $1m+ and 11 under; 1,556 rural counties; 169 changed status); ",
              "the first and last quarters right; the coverage lines (no office, mostly over 10 miles, residents beyond 10 miles) count offices of every size, so at or below v1's $1m+ numbers (760, 885, 11.68m; R07-08 compares like with like); ",
              "rural credit unions about 11% of all; every 'subset' line no bigger than the line it is a subset of (R12-06); ",
              "Version 2.0 lines: panel_first_year 2000; rural_stopped_operating near RQ16's 534 (since 2000, conversions out), about 90% merged; ",
              "rural difficulty episodes near RQ16's 506, about half recovered three years on; rural AIAN residents beyond 10 miles well above the rural average"), n = 90)

## M4.5  Identities among the anchors -----------------------------------------------------------
block("M4.5", "Identities among the anchors")
anchor_value <- ANCHORS$value
names(anchor_value) <- ANCHORS$key
check(anchor_value[["rural_cus_ref_all"]] == anchor_value[["rural_cus_ref_states"]] + anchor_value[["rural_cus_ref_territories"]], "L4-XT-08",
      "rural (every size) = states + territories", paste(anchor_value[["rural_cus_ref_all"]], "=", anchor_value[["rural_cus_ref_states"]], "+", anchor_value[["rural_cus_ref_territories"]]))
check(anchor_value[["rural_cus_ref_all"]] == anchor_value[["rural_cus_ref_est"]] + anchor_value[["rural_cus_ref_small"]], "L4-XT-09",
      "rural (every size) = $1m or more + under $1m", paste(anchor_value[["rural_cus_ref_all"]], "=", anchor_value[["rural_cus_ref_est"]], "+", anchor_value[["rural_cus_ref_small"]]))
check(anchor_value[["rural_counties_no_depository"]] <= min(anchor_value[["rural_counties_no_office"]], anchor_value[["rural_counties_no_bank"]]), "L4-XT-10",
      "counties with no depository are a subset of the no-office and the no-bank counties")
check(anchor_value[["rural_counties_no_office_nor_adjacent"]] <= anchor_value[["rural_counties_no_office"]], "L4-XT-11", "no-office-nor-adjacent is a subset of no-office")
if ("rural_counties_atm_but_no_office" %in% names(anchor_value)) {
  check(anchor_value[["rural_counties_atm_but_no_office"]] <= anchor_value[["rural_counties_no_office"]], "L4-XT-18",
        "rural counties with an ATM but no office are a subset of the no-office counties")
  check(abs(anchor_value[["rural_atm_locations_latest"]] - anchor_value[["rural_offices_with_atm_latest"]] - anchor_value[["rural_atms_not_at_office_latest"]]) < 1e-9, "L4-XT-19",
        "rural ATM locations = those at offices + those not at an office",
        paste(anchor_value[["rural_atm_locations_latest"]], "=", anchor_value[["rural_offices_with_atm_latest"]], "+", anchor_value[["rural_atms_not_at_office_latest"]]))
}
check(anchor_value[["rural_residents_beyond10_any_m"]] <= anchor_value[["rural_residents_beyond10_cu_m"]] + 1e-9, "L4-XT-12",
      "residents far from any depository never exceed residents far from a credit union office")
identities <- data.frame(
  identity = c("rural (every size) = states + territories", "rural (every size) = $1m or more + under $1m",
               "no depository <= the smaller of no office and no bank", "no office nor adjacent <= no office",
               "residents far from any depository <= far from a credit union office (millions)"),
  left  = c(anchor_value[["rural_cus_ref_all"]], anchor_value[["rural_cus_ref_all"]], anchor_value[["rural_counties_no_depository"]],
            anchor_value[["rural_counties_no_office_nor_adjacent"]], anchor_value[["rural_residents_beyond10_any_m"]]),
  right = c(anchor_value[["rural_cus_ref_states"]] + anchor_value[["rural_cus_ref_territories"]],
            anchor_value[["rural_cus_ref_est"]] + anchor_value[["rural_cus_ref_small"]],
            min(anchor_value[["rural_counties_no_office"]], anchor_value[["rural_counties_no_bank"]]),
            anchor_value[["rural_counties_no_office"]], anchor_value[["rural_residents_beyond10_cu_m"]]))
identities$holds <- c(identities$left[1:2] == identities$right[1:2], identities$left[3:5] <= identities$right[3:5] + 1e-9)
if ("rural_counties_atm_but_no_office" %in% names(anchor_value)) {
  identities <- rbind(identities, data.frame(
    identity = c("rural counties with an ATM but no office <= no office", "rural ATM locations = at offices + not at an office"),
    left  = c(anchor_value[["rural_counties_atm_but_no_office"]], anchor_value[["rural_atm_locations_latest"]]),
    right = c(anchor_value[["rural_counties_no_office"]], anchor_value[["rural_offices_with_atm_latest"]] + anchor_value[["rural_atms_not_at_office_latest"]]),
    holds = c(anchor_value[["rural_counties_atm_but_no_office"]] <= anchor_value[["rural_counties_no_office"]],
              abs(anchor_value[["rural_atm_locations_latest"]] - anchor_value[["rural_offices_with_atm_latest"]] - anchor_value[["rural_atms_not_at_office_latest"]]) < 1e-9)))
}
review("R12-06", "Identities among the anchors", identities,
       "holds = TRUE on every line (the checks L4-XT-08 to 12, 18 and 19 test the same lines: a FALSE is also a FAIL, and 09 will not save)")
check_expected("rural_cus_2026Q1_all", anchor_value[["rural_cus_ref_all"]], "L4-XT-13", "anchor: rural credit unions, every size, at the reference quarter")
check_expected("rural_cus_2026Q1_est", anchor_value[["rural_cus_ref_est"]], "L4-XT-14", "anchor: rural credit unions with $1m or more at the reference quarter")

finish_script(c("cu"))
cat("\nNext: 13_freeze.R\n")
