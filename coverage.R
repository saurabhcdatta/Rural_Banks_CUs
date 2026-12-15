## ============================================================================
## coverage.R  --  THE ONE PLACE THAT SAYS WHAT "COVERED" MEANS
## ============================================================================
## Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA Office of the Chief Economist
##
## Rule 6 of the specification (universe.R tells the story): a definition lives
## in exactly one file, with the tool that applies it and the check that it was
## applied. universe.R says which credit unions are in the study; geography.R
## says which counties are rural; THIS file says what it means for a place to
## have a credit union, a bank, either or both.
##
## WHAT IS DEFINED HERE
##   C.1 THE FOUR DEFINITIONS of coverage (the same four for credit unions and banks)
##   C.2 THE NUMBERS that set them (10 miles; "more than half")
##   C.3 THE COMBINATIONS: either, both, and the four-way mix; the seven categories
##   C.4 WHICH OFFICES COUNT, and WHERE
##   C.5 THE TOOLS: coverage_mix(), coverage_reach()
##   C.6 THE CHECKS: coverage_identities(), assert_coverage()
##
## WHERE THE DEFINITIONS ARE APPLIED
##   06_access.R    definitions 3 and 4 (distances), tract by tract, summed to counties
##   07_coverage.R  definitions 1 and 2 (in the county; in or next to it), and
##                  coverage_summary, the answer book built from all four
##
## HOW A REVIEWER CHECKS THIS FILE: read C.1 to C.4 in words. Then check that
## COVERAGE_MILES is 10, MOSTLY_SHARE is 0.5, and that coverage_mix() gives
## "neither" only when both of its inputs are FALSE. If yes, it is right.
## ============================================================================

## ---- C.1  The four definitions ---------------------------------------------------
## A place is COVERED by credit unions (or, separately, by banks) under:
##   1. IN THE COUNTY             at least one office in the county that quarter.
##   2. IN OR NEXT TO THE COUNTY  at least one office in the county or in a county
##                                that borders it (Census county adjacency file;
##                                neighbours across a state line count).
##   3. WITHIN 10 MILES           the nearest office is no more than 10 miles,
##                                in a straight line, from where people live
##                                (each 2020 census tract's population centre).
##   4. WITHIN THE FED DISTANCE   the same with the Federal Reserve's "banking
##                                desert" distances: 10 miles in a rural place,
##                                5 suburban, 2 urban (geography.R, G.4). In every
##                                statutory rural county the distance is 10 miles,
##                                so 3 and 4 agree there (07 checks it).
## Definitions 1 and 2 describe COUNTIES: a county is covered or not, and all
## its residents with it. Definitions 3 and 4 describe RESIDENTS, tract by
## tract. A COUNTY counts in a category of 3 or 4 when MORE THAN HALF of its
## residents are in it. (Applied to 1 and 2 that rule changes nothing, because
## all of a county's residents share the county's status.)
COVERAGE_DEFINITIONS <- data.frame(
  definition = c("in the county", "in or next to the county", "within 10 miles", "within the Fed distance"),
  short      = c("county", "nearby", "10mi", "fed"),
  describes  = c("counties", "counties", "residents (tracts)", "residents (tracts)"),
  made_in    = c("07_coverage.R", "07_coverage.R", "06_access.R", "06_access.R"),
  rule       = c("an office in the county that quarter",
                 "an office in the county or in a county that borders it",
                 "the nearest office within 10 miles (straight line) of the tract's population centre",
                 "the nearest office within 10 / 5 / 2 miles of the tract (Fed class rural / suburban / urban)"),
  stringsAsFactors = FALSE)

## ---- C.2  The numbers ---------------------------------------------------------------
COVERAGE_MILES <- 10      # definition 3
MOSTLY_SHARE   <- 0.5     # a county counts in a category of definition 3 or 4 when MORE than
                          # this share of its residents is in it. v1's distance maps used the
                          # same rule ("more than half of the residents beyond 10 miles").

## ---- C.3  The combinations ------------------------------------------------------------
## For credit unions (CU) and banks, under the same definition:
##   any depository   covered by a CU OR a bank
##   both             covered by a CU AND a bank
##   the four-way MIX: every place is in exactly one of
##     "both" | "credit union only" | "bank only" | "neither"
## The gaps then follow by the rules of sets:
##   no credit union        = bank only + neither
##   no bank                = credit union only + neither
##   no depository          = neither                             (where the two gaps INTERSECT)
##   missing at least one   = credit union only + bank only + neither
##                          = everything except "both"            (the UNION of the two gaps)
## The answer book (coverage_summary) reports these seven categories for every
## definition, in the order of COVERAGE_CATEGORIES.
COVERAGE_MIX_LABELS   <- c("both", "credit union only", "bank only", "neither")
COVERAGE_REACH_LABELS <- c("in the county", "next door only", "none in or next to")
COVERAGE_CATEGORIES <- data.frame(
  category = c("no credit union", "no bank", "no depository (neither)", "missing at least one",
               "credit union only", "bank only", "both"),
  made_of  = c("bank only + neither", "credit union only + neither", "neither",
               "credit union only + bank only + neither", "credit union only", "bank only", "both"),
  stringsAsFactors = FALSE)

## ---- C.4  Which offices count, and where ---------------------------------------------------
##   A CREDIT UNION OFFICE is any office (headquarters or branch) of a universe
##     credit union (universe.R: charter type 1 or 2, EVERY size) open that
##     quarter and placed in a county (sites with in_cr TRUE). Every size,
##     because coverage is about the institutions people can use. (The v1
##     comparisons in 06 and 07 use the offices of $1m-and-over credit unions,
##     as v1 did.)
##   A BANK OFFICE is an FDIC Summary of Deposits branch that is a main office or
##     a full-service office (05_banks.R), from the latest 30 June survey at or
##     before the quarter.
##   ATMs NEVER COUNT, for credit unions or banks: coverage is about offices
##     (headquarters and branches). Credit union ATM locations are kept for
##     questions (04_sites.R: atms, atms_q; access$cu_atm_locations), and no
##     definition here reads them. The FDIC Summary of Deposits lists no ATMs.
##   WHERE: the 50 states + DC (where the tracts are). Puerto Rico and the island
##     areas are out. CONNECTICUT replaced its counties with planning regions in
##     2022: the 2020 tracts carry the old counties while the offices carry the
##     regions. So definitions 1 and 2 are EMPTY (NA) for Connecticut,
##     definition 3 counts its residents (a distance needs no county), and
##     definition 4 is empty there (the old counties have no Fed class).
##     Connecticut is never rural, so no rural number is affected.
##   PEOPLE: the 2020 census, held fixed. A change over time is a change in
##     offices, never in population.

## ---- C.5  The tools ---------------------------------------------------------------------------
## coverage_mix(has_cu, has_bank)       the four-way mix, one label per place
## coverage_reach(in_county, next_door) "in the county" / "next door only" / "none in or next to"
## An empty (NA) input gives an empty label.
coverage_mix <- function(has_cu, has_bank) {
  mix <- rep(NA_character_, length(has_cu))
  mix[has_cu %in% TRUE  & has_bank %in% TRUE]  <- "both"
  mix[has_cu %in% TRUE  & has_bank %in% FALSE] <- "credit union only"
  mix[has_cu %in% FALSE & has_bank %in% TRUE]  <- "bank only"
  mix[has_cu %in% FALSE & has_bank %in% FALSE] <- "neither"
  mix
}

coverage_reach <- function(in_county, next_door) {
  reach <- rep(NA_character_, length(in_county))
  reach[in_county %in% TRUE]                         <- "in the county"
  reach[in_county %in% FALSE & next_door %in% TRUE]  <- "next door only"
  reach[in_county %in% FALSE & next_door %in% FALSE] <- "none in or next to"
  reach
}

## ---- C.6  The checks ----------------------------------------------------------------------------
## coverage_identities(access, tract_access)
##   Recomputes every coverage column of the two tables from the columns it is
##   made of, in plain base R (a second, independent way of writing each
##   definition), and returns one line per identity with the number of rows
##   that break it. Every line must show 0. 07_coverage.R prints them as checks.
## assert_coverage(access, tract_access, "where")
##   STOPS if any identity is broken. 15_load_master.R runs it on every load.
coverage_identities <- function(access, tract_access) {
  out <- data.frame()
  add <- function(out, id, statement, broken) {             # one line per identity; an empty (NA) result counts as broken
    rbind(out, data.frame(id = id, statement = statement, violations = sum(broken %in% TRUE) + sum(is.na(broken)),
                          stringsAsFactors = FALSE))
  }
  t <- tract_access
  a <- access
  not_ct <- !a$ct
  ## the tracts: definitions 3 and 4 and the four-way mix
  out <- add(out, "CV-T1", "tract: cu_within_10mi is exactly miles_cu <= 10", t$cu_within_10mi != (t$miles_cu <= COVERAGE_MILES))
  out <- add(out, "CV-T2", "tract: bank_within_10mi is exactly miles_bank <= 10", t$bank_within_10mi != (t$miles_bank <= COVERAGE_MILES))
  has_fed <- !is.na(t$desert_miles)
  out <- add(out, "CV-T3", "tract: cu_within_fed is exactly miles_cu <= the tract's Fed distance (empty where there is none)",
      c(t$cu_within_fed[has_fed] != (t$miles_cu[has_fed] <= t$desert_miles[has_fed]), !is.na(t$cu_within_fed[!has_fed])))
  out <- add(out, "CV-T4", "tract: bank_within_fed is exactly miles_bank <= the tract's Fed distance (empty where there is none)",
      c(t$bank_within_fed[has_fed] != (t$miles_bank[has_fed] <= t$desert_miles[has_fed]), !is.na(t$bank_within_fed[!has_fed])))
  expected_mix_10mi <- ifelse(t$cu_within_10mi, ifelse(t$bank_within_10mi, "both", "credit union only"),
                              ifelse(t$bank_within_10mi, "bank only", "neither"))
  out <- add(out, "CV-T5", "tract: mix_10mi agrees with the two 10-mile flags", t$mix_10mi != expected_mix_10mi)
  expected_mix_fed <- ifelse(t$cu_within_fed, ifelse(t$bank_within_fed, "both", "credit union only"),
                             ifelse(t$bank_within_fed, "bank only", "neither"))
  out <- add(out, "CV-T6", "tract: mix_fed agrees with the two Fed flags (both empty together)",
      c(t$mix_fed[has_fed] != expected_mix_fed[has_fed], !is.na(t$mix_fed[!has_fed])))
  ## the counties: definitions 3 and 4, residents
  for (d in c("10mi", "fed")) {
    both  <- a[[paste0("residents_both_", d)]];      cu_only <- a[[paste0("residents_cu_only_", d)]]
    bank_only <- a[[paste0("residents_bank_only_", d)]]; neither <- a[[paste0("residents_no_depository_", d)]]
    no_cu <- a[[paste0("residents_no_cu_", d)]];     no_bank <- a[[paste0("residents_no_bank_", d)]]
    rows <- if (d == "fed") !is.na(a$fed_class) else rep(TRUE, nrow(a))
    out <- add(out, paste0("CV-", d, "-1"), paste0("county (", d, "): both + credit union only + bank only + neither = all residents"),
        abs(both + cu_only + bank_only + neither - a$pop)[rows] > 1e-6)
    out <- add(out, paste0("CV-", d, "-2"), paste0("county (", d, "): no credit union = bank only + neither"), abs(no_cu - (bank_only + neither))[rows] > 1e-6)
    out <- add(out, paste0("CV-", d, "-3"), paste0("county (", d, "): no bank = credit union only + neither"), abs(no_bank - (cu_only + neither))[rows] > 1e-6)
    out <- add(out, paste0("CV-", d, "-4"), paste0("county (", d, "): no depository is never more than no credit union or no bank"),
        (neither > pmin(no_cu, no_bank) + 1e-6)[rows])
    out <- add(out, paste0("CV-", d, "-5"), paste0("county (", d, "): the 'mostly' flags are exactly 'more than half the residents'"),
        c((a[[paste0("mostly_no_cu_", d)]] != (no_cu > MOSTLY_SHARE * a$pop))[rows],
          (a[[paste0("mostly_no_bank_", d)]] != (no_bank > MOSTLY_SHARE * a$pop))[rows],
          (a[[paste0("mostly_no_depository_", d)]] != (neither > MOSTLY_SHARE * a$pop))[rows]))
  }
  out <- add(out, "CV-fed-6", "county: the Fed columns are empty exactly where the county has no Fed class (Connecticut)",
      c(!is.na(a$residents_no_cu_fed[is.na(a$fed_class)]), is.na(a$residents_no_cu_fed[!is.na(a$fed_class)])))
  rural <- a$rural24 %in% 1
  out <- add(out, "CV-R1", "rural counties: the Fed distance is 10 miles, so definitions 3 and 4 agree to the person",
      c(abs(a$residents_no_cu_fed[rural] - a$residents_no_cu_10mi[rural]) > 1e-6,
        abs(a$residents_no_bank_fed[rural] - a$residents_no_bank_10mi[rural]) > 1e-6,
        abs(a$residents_no_depository_fed[rural] - a$residents_no_depository_10mi[rural]) > 1e-6))
  ## tracts add up to counties
  tract_no_cu <- tapply(t$pop * !t$cu_within_10mi, t$period, sum)
  county_no_cu <- tapply(a$residents_no_cu_10mi, a$period, sum)
  out <- add(out, "CV-X1", "every period: residents with no credit union within 10 miles, summed over tracts = summed over counties",
      abs(tract_no_cu[names(county_no_cu)] - county_no_cu) > 1e-6)
  tract_neither <- tapply(t$pop * (t$mix_10mi == "neither"), t$period, sum)
  county_neither <- tapply(a$residents_no_depository_10mi, a$period, sum)
  out <- add(out, "CV-X2", "every period: residents with no depository within 10 miles, summed over tracts = summed over counties",
      abs(tract_neither[names(county_neither)] - county_neither) > 1e-6)
  ## the counties: definitions 1 and 2
  out <- add(out, "CV-C1", "county: definitions 1 and 2 are empty for Connecticut and filled everywhere else",
      c(!is.na(a$cu_in_county[!not_ct]), !is.na(a$cu_nearby[!not_ct]), !is.na(a$mix_in_county[!not_ct]),
        is.na(a$cu_in_county[not_ct]), is.na(a$bank_in_county[not_ct]), is.na(a$cu_nearby[not_ct]), is.na(a$bank_nearby[not_ct])))
  n <- a[not_ct, ]
  out <- add(out, "CV-C2", "county: cu_in_county is exactly 'an office in the county'; bank_in_county the same for branches",
      c(n$cu_in_county != (n$cu_offices > 0), n$bank_in_county != (n$bank_branches_own > 0)))
  out <- add(out, "CV-C3", "county: any = credit union OR bank, both = credit union AND bank (in the county)",
      c(n$any_in_county != (n$cu_in_county | n$bank_in_county), n$both_in_county != (n$cu_in_county & n$bank_in_county)))
  out <- add(out, "CV-C4", "county: cu_nearby is exactly 'in the county or an office next door'; the same for banks",
      c(n$cu_nearby != (n$cu_in_county | n$cu_offices_adj > 0), n$bank_nearby != (n$bank_in_county | n$bank_branches_adj > 0)))
  out <- add(out, "CV-C5", "county: any = credit union OR bank, both = credit union AND bank (in or next to)",
      c(n$any_nearby != (n$cu_nearby | n$bank_nearby), n$both_nearby != (n$cu_nearby & n$bank_nearby)))
  out <- add(out, "CV-C6", "county: in the county always means in or next to it (credit unions, banks, any)",
      c(n$cu_in_county & !n$cu_nearby, n$bank_in_county & !n$bank_nearby, n$any_in_county & !n$any_nearby))
  for (d in c("in_county", "nearby")) {
    cu_flag <- n[[paste0("cu_", d)]]; bank_flag <- n[[paste0("bank_", d)]]
    expected <- ifelse(cu_flag, ifelse(bank_flag, "both", "credit union only"), ifelse(bank_flag, "bank only", "neither"))
    out <- add(out, paste0("CV-C7-", d), paste0("county: mix_", d, " agrees with the credit union and bank flags"), n[[paste0("mix_", d)]] != expected)
  }
  for (p in c("cu", "bank", "any")) {
    in_c <- n[[paste0(p, "_in_county")]]; near <- n[[paste0(p, "_nearby")]]
    expected <- ifelse(in_c, "in the county", ifelse(near, "next door only", "none in or next to"))
    out <- add(out, paste0("CV-C8-", p), paste0("county: reach_", p, " agrees with the in-county and in-or-next-to flags"), n[[paste0("reach_", p)]] != expected)
  }
  out
}

assert_coverage <- function(access, tract_access, where) {
  identities <- coverage_identities(access, tract_access)
  broken <- identities[identities$violations > 0, ]
  if (nrow(broken) > 0) {
    stop("COVERAGE VIOLATION in ", where, ": ", paste0(broken$id, " (", broken$violations, " rows)", collapse = ", "),
         ". A coverage column disagrees with its definition in coverage.R.", call. = FALSE)
  }
  cat(sprintf("  [ok] coverage gate (%s): %d identities hold -- every coverage column agrees with its definition in coverage.R\n",
              where, nrow(identities)))
  invisible(TRUE)
}
