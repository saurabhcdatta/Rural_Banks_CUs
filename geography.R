## ============================================================================
## geography.R  --  THE ONE PLACE THAT SAYS WHICH COUNTIES ARE RURAL (and the other place rules)
## ============================================================================
## Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA Office of the Chief Economist
##
## Rule 6 of the specification (universe.R tells the story): a definition lives
## in exactly one file. universe.R holds the definitions about INSTITUTIONS;
## this file holds every definition about PLACES.
##
## WHAT IS DEFINED HERE
##   G.1 RURAL. 12 CFR 1026.35(b)(2)(iv)(A)(1): a county that is neither in a
##       metropolitan area nor in a micropolitan area next to one. In USDA-ERS
##       Urban Influence Codes (UIC):
##         2024 vintage (codes 1-9):   rural = 3, 6, 7, 8, 9
##         2013 vintage (codes 1-12):  rural = 4, 6, 7, 8, 9, 10, 11, 12
##       One vintage is held FIXED across any time series. Both are carried.
##   G.2 THE PUBLISHED COUNTS the county table must reproduce exactly.
##   G.3 ADJACENCY CLASS inside the rural set (2024 codes).
##   G.4 THE FEDERAL RESERVE "BANKING DESERT" THRESHOLDS (2 / 5 / 10 miles).
##   G.5 ALASKA: the 2019 Valdez-Cordova split is folded back for time series.
##   G.6 RETIRED COUNTY CODES that still appear in NCUA and FDIC records, and
##       (G.6b, Version 2.0) the three Alaska areas SPLIT in 2007-2008.
##   G.7 SCOPE: the states + DC, the territories, Connecticut.
##   G.8 assert_geography(): stops if the county table disagrees with the above.
## ============================================================================

## ---- G.1  Rural, both vintages ----------------------------------------------
## The 2024 codes, for reading printouts:
UIC_2024_LABELS <- c(
  "1" = "large metro (1 million+)",
  "2" = "micropolitan, next to a large metro",
  "3" = "noncore, next to a large metro",              # RURAL
  "4" = "small metro (under 1 million)",
  "5" = "micropolitan, next to a small metro",
  "6" = "noncore, next to a small metro",              # RURAL
  "7" = "micropolitan, not next to a metro",           # RURAL
  "8" = "noncore, next to a micropolitan area only",   # RURAL
  "9" = "noncore, not next to a metro or micro area"   # RURAL
)
METRO_2024       <- c(1, 4)                  # the two metropolitan codes (used by G.4)
RURAL_CODES_2024 <- c(3, 6, 7, 8, 9)
RURAL_CODES_2013 <- c(4, 6, 7, 8, 9, 10, 11, 12)

is_rural_2024 <- function(code) as.integer(code %in% RURAL_CODES_2024)     # 1 / 0
is_rural_2013 <- function(code) as.integer(code %in% RURAL_CODES_2013)

## ---- G.2  The published counts ----------------------------------------------
## ERS's own table of 2024 codes for the 50 states + DC. M1 must reproduce it
## code by code (a hard check), and therefore the 1,556 rural counties.
ANCHOR_RURAL_COUNTIES <- 1556
ERS_PUBLISHED_COUNTS_2024 <- data.frame(
  uic      = 1:9,
  expected = c(443, 130, 154, 743, 272, 490, 256, 125, 531)       # sums to 3,144 counties
)
## The same table for Puerto Rico and the island areas (ERS 2024 documentation):
## 89 classified county equivalents (+ 2 American Samoa units with no code);
## 18 of them rural. Territory credit unions (US Virgin Islands, Guam) are in
## the universe and are rural under the same codes: 7 at 2026Q1 (v1 result).
ERS_PUBLISHED_COUNTS_2024_TERRITORIES <- data.frame(
  uic      = 1:9,
  expected = c(40, 3, 2, 26, 2, 4, 0, 4, 8)
)

## ---- G.3  Adjacency class inside the rural set (2024 codes) -----------------
ADJACENCY_CLASS_2024 <- c(
  "3" = "adjacent to large metro",
  "6" = "adjacent to small metro",
  "7" = "remote micropolitan",
  "8" = "remote",
  "9" = "remote"
)

## ---- G.4  The Federal Reserve banking-desert thresholds ---------------------
## A census tract is a "banking desert" when no branch lies within 2 miles
## (urban), 5 miles (suburban) or 10 miles (rural). The study approximates
## the Fed's tract class from the county's 2024 code:
##   code 1 (large metro)               -> urban     (2 miles)
##   code 4 (small metro)               -> suburban  (5 miles)
##   codes 2, 3, 5, 6, 7, 8, 9 (not metro) -> rural  (10 miles: the Fed's sense of rural)
## CORRECTED 8 Dec 2026: the October code used "1 urban, 2 suburban, 3-9
## rural", which reads the 2013 numbering (where 2 = small metro). In the 2024
## numbering 2 is a micropolitan county and 4 is the small metro, so the small
## metros were getting the 10-mile rural threshold. See CHANGES (decision D1).
## This is NOT the statutory rural flag (rural24 / rural13 above).
FED_DESERT_MILES <- c(urban = 2, suburban = 5, rural = 10)

fed_class_from_uic24 <- function(code) {
  code  <- as.integer(code)
  class <- rep(NA_character_, length(code))
  class[code %in% 1]                        <- "urban"
  class[code %in% 4]                        <- "suburban"
  class[code %in% c(2, 3, 5, 6, 7, 8, 9)]   <- "rural"
  class
}

## ---- G.5  Alaska: fold the 2019 split for every time series ------------------
## Valdez-Cordova Census Area (02261) was split in 2019 into Chugach (02063)
## and Copper River (02066). Time-series tables fold the two successors back
## into 02261 so a county's series is comparable across the window.
ALASKA_FOLD <- c("02063" = "02261", "02066" = "02261")

fold_alaska <- function(fips) {
  fips <- as.character(fips)
  to_fold <- fips %in% names(ALASKA_FOLD)
  fips[to_fold] <- ALASKA_FOLD[fips[to_fold]]
  fips
}

## ---- G.6  Retired county codes that still appear in NCUA records -------------
## 02261 is deliberately NOT here: every series folds TOWARDS 02261.
## Version 2.0 adds Clifton Forge city VA (retired 2001): Version 2.0 reaches
## back to 2000, when it still existed. The source for 2000-2009 is the Census
## Bureau's "Substantial Changes to Counties and County Equivalent Entities".
## (Broomfield County CO, created in 2001 from parts of four counties, needs no
## rule: before 2001 an office there carries one of the four old codes, which
## are still valid counties.)
FIPS_FIX <- data.frame(
  old  = c("02270", "46113", "51515", "12025", "30113", "51780", "51560"),
  new  = c("02158", "46102", "51019", "12086", "30067", "51083", "51005"),
  note = c("Wade Hampton AK renamed 2015 -> Kusilvak",
           "Shannon SD renamed 2015 -> Oglala Lakota",
           "Bedford city VA reverted to town 2013 -> Bedford County",
           "Dade FL renamed 1997 -> Miami-Dade",
           "Yellowstone NP County MT abolished 1997 -> Park (JUDGMENT, documented)",
           "South Boston city VA reverted to town 1995 -> Halifax County",
           "Clifton Forge city VA became a town 2001 -> Alleghany County")
)

fix_old_fips <- function(fips) {
  fips <- as.character(fips)
  to_fix <- fips %in% FIPS_FIX$old
  fips[to_fix] <- FIPS_FIX$new[match(fips[to_fix], FIPS_FIX$old)]
  fips
}

## ---- G.6b  Alaska areas SPLIT in 2007-2008 (Version 2.0) -----------------------
## A split cannot be mapped one-to-one: the old area became two or three of
## today's. THE RULE: a credit union (or bank branch) that reports an old code
## takes the successor code IT ITSELF reports after the split; if it never
## reports one (it left before the split), it takes the DEFAULT successor --
## the one holding most of the old area's people (2010 Census). Every
## successor is rural on both vintages, so the rule never changes a rural
## flag; it only decides which of today's counties is credited. 03 and 05
## apply it and print every case (review points R03-24 and R05-07).
FIPS_SPLITS <- data.frame(
  old        = c("02232", "02280", "02201"),
  successors = c("02230 02105", "02275 02195", "02198 02130 02275"),
  default    = c("02105", "02195", "02198"),
  note       = c("Skagway-Hoonah-Angoon split 2007 -> Skagway (02230) and Hoonah-Angoon (02105, the larger)",
                 "Wrangell-Petersburg split 2008 -> Wrangell (02275) and Petersburg (02195, the larger)",
                 "Prince of Wales-Outer Ketchikan 2008 -> remainder Prince of Wales-Hyder (02198); parts to Ketchikan Gateway (02130) and Wrangell (02275)")
)

## split_successor(old_fips, later_fips)
##   For each old split code, the code to use: later_fips if it is one of the
##   old area's successors, otherwise the default successor. A code that is not
##   an old split code comes back unchanged.
split_successor <- function(old_fips, later_fips) {
  old_fips   <- as.character(old_fips)
  later_fips <- as.character(later_fips)
  out <- old_fips
  for (i in which(old_fips %in% FIPS_SPLITS$old)) {
    row <- FIPS_SPLITS[FIPS_SPLITS$old == old_fips[i], ]
    successors <- strsplit(row$successors, " ")[[1]]
    out[i] <- if (!is.na(later_fips[i]) && later_fips[i] %in% successors) later_fips[i] else row$default
  }
  out
}

## ---- G.7  Scope ---------------------------------------------------------------
## The 50 states + DC have state FIPS codes 01-56. Puerto Rico is 72; the island
## areas are 60 (American Samoa), 66 (Guam), 69 (Northern Mariana Islands),
## 78 (US Virgin Islands); 64/68/70 are the freely associated states.
## Territory credit unions ARE in the study universe; territories are out only
## where a Census source does not cover them (population estimates, ACS).
TERRITORY_STATE_FIPS <- c("60", "64", "66", "68", "69", "70", "72", "78")
TERRITORY_NAMES      <- c("60" = "American Samoa", "66" = "Guam", "69" = "Northern Mariana Islands",
                          "72" = "Puerto Rico", "78" = "US Virgin Islands")
CONNECTICUT_FIPS     <- "09"      # never rural, either vintage: its 2024 geography is planning regions
ISLAND_AREAS_POSTAL  <- c("AS", "GU", "MP", "VI", "FM", "MH", "PW")   # offices here stay out of the office tables (no tracts, no ACS)

is_state_or_dc_fips <- function(fips) {
  state_part <- suppressWarnings(as.integer(substr(as.character(fips), 1, 2)))
  !is.na(state_part) & state_part <= 56
}

## ---- G.8  Enforce it --------------------------------------------------------
## Call on the county table in any script that uses the rural flags. It stops
## if a flag disagrees with the code sets above, if Connecticut is rural, if
## the Fed class disagrees with G.4, or if the thresholds were altered.
assert_geography <- function(county, where = "this script") {

  if (!all(county$rural24 == is_rural_2024(county$uic24))) {
    stop("GEOGRAPHY VIOLATION in ", where, ": rural24 disagrees with the 2024 code set", call. = FALSE)
  }
  has_2013_code <- !is.na(county$uic13)
  if (!all(county$rural13[has_2013_code] == is_rural_2013(county$uic13[has_2013_code]))) {
    stop("GEOGRAPHY VIOLATION in ", where, ": rural13 disagrees with the 2013 code set", call. = FALSE)
  }
  connecticut_rows <- substr(county$fips, 1, 2) == CONNECTICUT_FIPS
  if (sum(county$rural24[connecticut_rows]) + sum(county$rural13[connecticut_rows], na.rm = TRUE) > 0) {
    stop("GEOGRAPHY VIOLATION in ", where, ": a Connecticut geography is marked rural", call. = FALSE)
  }
  if (!identical(county$fed_class, fed_class_from_uic24(county$uic24))) {
    stop("GEOGRAPHY VIOLATION in ", where, ": fed_class disagrees with fed_class_from_uic24()", call. = FALSE)
  }
  if (!identical(unname(FED_DESERT_MILES), c(2, 5, 10))) {
    stop("GEOGRAPHY VIOLATION in ", where, ": the Fed desert thresholds have been changed", call. = FALSE)
  }
  cat(sprintf("  [ok] geography gate (%s): rural flags match the code sets; Connecticut never rural; Fed classes and 2/5/10 miles as defined\n", where))
  invisible(TRUE)
}
