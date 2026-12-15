## ============================================================================
## universe.R  --  THE ONE PLACE THAT SAYS WHICH CREDIT UNIONS ARE IN THE STUDY
## ============================================================================
## Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA Office of the Chief Economist
##
## WHY THIS FILE EXISTS
##   On 7 October 2026 five privately insured credit unions (charter type 3)
##   were found inside a list of "468 rural credit unions" that had already been
##   sent outside the agency. The rule that excludes them had been written in
##   one script and never applied in the script that was actually run.
##   Rule 6 of the Master Dataset Specification follows from that:
##       A definition lives in exactly one file. That file has one tool to
##       apply the definition and one tool to enforce it, and every script that
##       produces a number, a map, a slide or a file calls the enforcing tool.
##   This is that file for the credit-union universe.
##
## THE DEFINITION, IN WORDS
##   Every credit union of charter type 1 (federal credit union) or type 2
##   (federally insured, state-chartered credit union), from FIRST_YEAR on,
##   with NO asset floor. Type 3 (privately insured) is OUT.
##   Before 2003 only the June and December reports are used (see U.1).
##   est_sample = assets of at least $1 million. It is a FLAG for regressions,
##   not a filter: counts, maps and anchors use the whole universe.
##
##   VERSION 2.0 (14 December 2026) starts in 2000. Version 1.0 started in
##   2010. Setting first_year back to 2010 below rebuilds Version 1.0's tables
##   exactly (the sandbox tests check that, column by column).
##
##   THE TWO HEADLINE NUMBERS AT 2026Q1 (v1 results, Part 2, 4-7 Oct 2026):
##     474 rural credit unions of every size (467 in the states + 7 in the
##         US Virgin Islands and Guam)  -> the number for COUNTING institutions
##     463 of them with assets of $1 million or more (est_sample)
##                                      -> the regression sample; the 7 Oct list
##     The 11 between them are credit unions under $1 million.
##
## THE TOOLS
##   apply_universe(cr)                       applies the definition, prints what was dropped and why
##   assert_universe(cr, "where")             STOPS if cr contains anything outside the universe
##   assert_sites_universe(sites, cr, "...")  the same lock on the office table
##
## HOW A REVIEWER CHECKS THIS FILE: four questions. Charter types 1 and 2
## only? First year 2000 (Version 2.0)? Only June and December before 2003?
## Asset floor on the universe zero? If yes, it is right.
## ============================================================================

## ---- U.1  The definition ----------------------------------------------------
## FIRST_YEAR: 2000 is Version 2.0 of the study (the OCE panel starts in 2000).
## Version 1.0 used 2010 (the window the branch files cover). It is set here
## and ONLY here.
## BEFORE 2003, ONLY JUNE AND DECEMBER. Until 2003 small credit unions filed
## only at mid-year and year-end (v1 result, RQ10): a March or September
## report before 2003 exists only for the larger filers. A quarter holding
## only some credit unions would make every count, share and median of that
## quarter wrong, so apply_universe() keeps only the June and December rows
## before QUARTERLY_COMPLETE_FROM (2003) -- whatever the panel file holds --
## and assert_universe() stops if a March or September row before 2003 is in
## cr. The panel is therefore semiannual for 2000-2002 and quarterly from 2003.
## Annual growth (03, M2.7) compares a quarter with the same quarter a year
## earlier, so it works in both; it is empty in 2003Q1 and 2003Q3 (no March or
## September a year before).
UNIVERSE <- list(
  charter_types = c(1, 2),    # 1 = federal CU.  2 = federally insured state CU.  3 = privately insured: OUT.
  first_year    = 2000,       # first calendar year in the study (Version 2.0). Version 1.0: 2010.
  asset_floor   = 0,          # NO floor on the universe
  est_floor     = 1e6         # $1,000,000 -- the est_sample flag, used by regressions ONLY
)
QUARTERLY_COMPLETE_FROM <- 2003   # from this year on, every credit union files every quarter; before it, June and December only
SEMIANNUAL_QUARTERS     <- c(2, 4) # the quarters kept before QUARTERLY_COMPLETE_FROM: June (2) and December (4)

CHARTER_TYPE_LABELS <- c(
  "1" = "federal credit union",
  "2" = "federally insured state-chartered credit union",
  "3" = "privately insured state-chartered credit union -- NOT federally insured -- OUT OF THE UNIVERSE"
)

## ---- U.2  Apply it ----------------------------------------------------------
## TWO LOCKS ON TYPE 3: a row of charter type 3 is refused here EVEN IF someone
## edits charter_types above to include 3 (and 01_setup.R FAILS its check
## L1-IN-08 on such an edit). The sandbox test F01 confirms both locks.
## cu_type can arrive as a number or as text (the Stata reader returns either),
## so it is turned into a plain whole number first. A row is dropped if its
## charter type is not 1 or 2 (or is missing: a credit union of unknown type
## cannot be shown to be in the universe), if it is before FIRST_YEAR, if it
## is a March or September report before 2003, or if its assets are missing.
## Each reason is counted and printed.
apply_universe <- function(cr) {

  charter_type <- suppressWarnings(as.integer(as.character(cr$cu_type)))
  assets       <- suppressWarnings(as.numeric(cr$assets_tot))
  quarter      <- suppressWarnings(as.integer(cr$quarter))

  reason <- rep("kept", nrow(cr))
  reason[is.na(assets)]                                  <- "assets missing"
  reason[which(cr$year < QUARTERLY_COMPLETE_FROM & !quarter %in% SEMIANNUAL_QUARTERS)] <-
    paste0("March or September before ", QUARTERLY_COMPLETE_FROM, " (only the larger credit unions filed)")
  reason[which(cr$year < UNIVERSE$first_year)]           <- paste0("before ", UNIVERSE$first_year)
  reason[!is.na(assets) & assets < UNIVERSE$asset_floor] <- "below the asset floor"
  reason[is.na(charter_type)]                            <- "charter type missing"
  reason[charter_type %in% 3]                            <- "charter type 3 (privately insured)"
  reason[!is.na(charter_type) & !charter_type %in% c(UNIVERSE$charter_types, 3)] <- "other charter type"

  summary_table <- data.frame(reason = reason, cu_number = cr$cu_number) |>
    dplyr::group_by(reason) |>
    dplyr::summarise(rows = dplyr::n(), credit_unions = dplyr::n_distinct(cu_number), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(reason == "kept"), reason)
  cat("  Universe applied: charter types", paste(UNIVERSE$charter_types, collapse = " and "),
      "| from", UNIVERSE$first_year, "| June and December only before", QUARTERLY_COMPLETE_FROM,
      "| no asset floor. Rows by what happened to them:\n")
  print(as.data.frame(summary_table), row.names = FALSE)                                  ## LOOK

  cr <- cr[reason == "kept", ]
  cr$est_sample <- as.numeric(cr$assets_tot) >= UNIVERSE$est_floor
  cat(sprintf("  est_sample (assets >= $%s, regressions only) is TRUE for %.1f%% of the rows kept.\n",
              format(UNIVERSE$est_floor, big.mark = ",", scientific = FALSE), 100 * mean(cr$est_sample)))
  cr
}

## ---- U.3  Enforce it --------------------------------------------------------
## Call this at the top of ANY script that produces a number, a map, a slide
## or a file. It refuses to continue if cr is not the universe. There is no
## soft mode and no switch that turns it off.
assert_universe <- function(cr, where = "this script") {

  charter_type <- suppressWarnings(as.integer(as.character(cr$cu_type)))

  outside <- unique(cr$cu_number[!charter_type %in% UNIVERSE$charter_types])
  if (length(outside) > 0) {
    stop(sprintf(paste0("UNIVERSE VIOLATION in %s: cr contains %d credit union(s) outside charter types %s ",
                        "(for example cu_number %s). Run  cr <- apply_universe(cr)  first."),
                 where, length(outside), paste(UNIVERSE$charter_types, collapse = "/"),
                 paste(head(outside, 5), collapse = ", ")), call. = FALSE)
  }
  if (any(cr$year < UNIVERSE$first_year, na.rm = TRUE)) {
    stop("UNIVERSE VIOLATION in ", where, ": cr has rows before ", UNIVERSE$first_year, call. = FALSE)
  }
  partial_quarters <- cr$year < QUARTERLY_COMPLETE_FROM & !cr$quarter %in% SEMIANNUAL_QUARTERS
  if (any(partial_quarters, na.rm = TRUE)) {
    stop("UNIVERSE VIOLATION in ", where, ": cr has ", sum(partial_quarters, na.rm = TRUE), " March or September rows before ",
         QUARTERLY_COMPLETE_FROM, " (only the larger credit unions filed then). Run  cr <- apply_universe(cr)  first.", call. = FALSE)
  }
  if (!"est_sample" %in% names(cr)) {
    stop("UNIVERSE VIOLATION in ", where, ": the est_sample flag is missing, so cr never passed through apply_universe()",
         call. = FALSE)
  }
  wrong_flag <- sum(cr$est_sample != (as.numeric(cr$assets_tot) >= UNIVERSE$est_floor), na.rm = TRUE)
  if (wrong_flag > 0) {
    stop("UNIVERSE VIOLATION in ", where, ": est_sample disagrees with assets >= $1m on ", wrong_flag, " rows", call. = FALSE)
  }
  cat(sprintf("  [ok] universe gate (%s): %s credit unions, charter types %s only, from %d (June and December only before %d), est_sample consistent\n",
              where, format(length(unique(cr$cu_number)), big.mark = ","),
              paste(sort(unique(charter_type)), collapse = "/"), UNIVERSE$first_year, QUARTERLY_COMPLETE_FROM))
  invisible(TRUE)
}

## ---- U.4  The same lock on the office table ---------------------------------
## Offices are counted only for credit unions that are in cr, quarter by
## quarter (the column in_cr). This stops if any site marked in_cr belongs to a
## credit union with no cr row in that same quarter (a credit union that was
## privately insured until 2018 has no cr row before 2018, so its 2015 offices
## must not be marked in_cr).
assert_sites_universe <- function(sites, cr, where = "this script") {

  if (!"in_cr" %in% names(sites)) {
    stop("UNIVERSE VIOLATION in ", where, ": the sites table has no in_cr column", call. = FALSE)
  }
  cr_keys   <- paste(cr$cu_number, cr$qidx)                 # "12345 8101": one key per credit union per quarter in cr
  site_keys <- paste(sites$cu_number, sites$qidx)
  stray     <- sites$in_cr & !(site_keys %in% cr_keys)
  n_stray   <- length(unique(sites$cu_number[stray]))
  if (n_stray > 0) {
    stop("UNIVERSE VIOLATION in ", where, ": ", n_stray,
         " credit union(s) have a site marked in_cr in a quarter where they have no row in cr", call. = FALSE)
  }
  cat(sprintf("  [ok] sites universe gate (%s): every in_cr site belongs to a credit union in cr in that quarter\n", where))
  invisible(TRUE)
}
