## ============================================================================
## exits.R  --  THE ONE PLACE THAT SAYS HOW A CREDIT UNION ENDED, AND WHAT "DIFFICULTY" IS
## ============================================================================
## Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA Office of the Chief Economist
## Version 2.0, 14 December 2026. Used by 09_exits.R (module M12, RQ16).
##
## Rule 6 of the specification (universe.R tells the story): a definition lives
## in exactly one file, with one tool to apply it and one to enforce it. This
## file holds the definitions RQ16 rests on. They are the definitions of the
## RQ16 work of 8 December 2026 (rq16.R), written down once, here.
##
## WHAT IS DEFINED HERE
##   E.1 AN EXIT. A credit union whose last report is before the panel's last
##       quarter -- except a charter conversion or a renumbering (the credit
##       union goes on under a new charter number: 03_callreport.R, M2.11),
##       which is not an exit at all.
##       A credit union that became privately insured (charter type 3) after its
##       last report did not stop operating either: it LEFT THE UNIVERSE, and is
##       kept apart (ending "left the universe: privately insured").
##   E.2 THE OFFICIAL ENDING: NCUA's outcome code on the exit's last report,
##       read through exit_codes.csv. The panel carries the letter codes WITHOUT
##       labels, so their meanings are a READING that a person must confirm
##       (confirmed = FALSE in the file until then; review point R09-02).
##   E.3 HEALTH IN THE LAST YEAR: distressed at exit = the average net worth
##       ratio of the reports in the last four quarters is under 7% (the PCA
##       "well capitalized" line, 12 CFR 702.102), OR their average return on
##       assets is negative.
##   E.4 THE STUDY'S FOUR ENDINGS:
##         healthy merger          a voluntary merger, not distressed at exit
##         distressed merger       a voluntary merger distressed at exit, or an
##                                 assisted / emergency / supervisory merger
##         closed                  a liquidation or a purchase and assumption
##         other or not recorded   a conversion or cancellation, an unknown code, no code
##   E.5 DIFFICULTY (the RQ16 recovery question), on year-end (December) reports:
##       a credit union is IN DIFFICULTY at a year end when its net worth ratio
##       is under 7%, OR it lost money (ROA under 0) at this year end AND at the
##       one before ("losses two years running"). An EPISODE is a run of
##       consecutive year ends in difficulty; it starts at the first of them.
##   E.6 WHERE IT STOOD k YEARS LATER (k = 3 and 5): on the report 4k quarters
##       after the episode began --
##         exited            its last report came before then
##         recovered         net worth 7% or more AND ROA 0 or more
##         still struggling  in the panel, but not recovered
##         (empty)           not yet known: that quarter is after the panel's
##                           last quarter, or the credit union has no report then
##
## THE TOOLS
##   exit_ending(group, distressed)          E.4: the study's ending from the code group and E.3
##   in_difficulty(networth, roa, roa_before) E.5: TRUE / FALSE for each year-end row
##   status_after(...)                       E.6: exited / recovered / still struggling / empty
##   assert_exits(cu_exits, cu, LAST_QUARTER, where)   stops if cu_exits breaks a rule above
## ============================================================================

## ---- E.2  The official endings (codes) -------------------------------------------
## exit_codes.csv holds one row per outcome code: code, meaning, group, confirmed,
## source. group is one of the four below. A code that is not in the file gets
## the group "not in exit_codes.csv" -- 09 lists it and FAILS (L2-EX-01) until
## the file has a row for it (confirmed = FALSE until a person checks it).
EXIT_CODE_FILE   <- "exit_codes.csv"                      # in the code folder, beside this file
EXIT_CODE_GROUPS <- c("voluntary merger", "assisted merger", "closed", "conversion or cancellation")

## ---- E.3 and E.5  The thresholds -------------------------------------------------
WELL_CAPITALIZED_PCT <- 7       # PCA: net worth ratio of 7% or more = well capitalized (12 CFR 702.102)
EXIT_HEALTH_QUARTERS <- 4       # "the last year": the reports in the last four quarters before and at the exit
DIFFICULTY_FIRST_YEAR <- 2001   # the losses test needs the year end before, and the panel starts in 2000 (09 uses the panel's second year if later)
STATUS_YEARS <- c(3, 5)         # E.6: where each episode stood three and five years after it began

## ---- E.4  The study's four endings -----------------------------------------------
EXIT_ENDINGS <- c("healthy merger", "distressed merger", "closed", "other or not recorded",
                  "left the universe: privately insured")

exit_ending <- function(group, distressed) {
  group      <- as.character(group)
  distressed <- distressed %in% TRUE                       # an unknown health counts as not distressed (as in rq16.R)
  ending <- rep("other or not recorded", length(group))
  ending[group %in% "voluntary merger" & !distressed] <- "healthy merger"
  ending[group %in% "voluntary merger" &  distressed] <- "distressed merger"
  ending[group %in% "assisted merger"]                <- "distressed merger"
  ending[group %in% "closed"]                         <- "closed"
  ending
}

## ---- E.5  Difficulty ---------------------------------------------------------------
## networth and roa in PERCENT (cr's networth_pct_raw and roa_pct_raw: NOT the
## winsorised columns, so a credit union at the extreme is judged on its own number).
in_difficulty <- function(networth, roa, roa_before) {
  low_capital    <- !is.na(networth) & networth < WELL_CAPITALIZED_PCT
  losses_running <- !is.na(roa) & roa < 0 & !is.na(roa_before) & roa_before < 0
  low_capital | losses_running
}

## ---- E.6  Where an episode stood k years later --------------------------------------
## start_q: the episode's first year-end quarter; last_q: the credit union's last
## report; networth_later, roa_later: its report 4k quarters after start_q
## (empty if it has none); panel_last_q: the panel's last quarter.
status_after <- function(start_q, years, last_q, networth_later, roa_later, panel_last_q) {
  target <- start_q + 4L * years
  status <- rep(NA_character_, length(start_q))
  known  <- target <= panel_last_q
  status[known & last_q < target] <- "exited"
  in_panel <- known & last_q >= target & !is.na(networth_later) & !is.na(roa_later)
  status[in_panel & networth_later >= WELL_CAPITALIZED_PCT & roa_later >= 0] <- "recovered"
  status[in_panel & !(networth_later >= WELL_CAPITALIZED_PCT & roa_later >= 0)] <- "still struggling"
  status
}

## ---- Enforce it ---------------------------------------------------------------------
## Stops if cu_exits holds a credit union that did not exit, a charter
## conversion, a duplicate, an ending outside the list, an ending that
## disagrees with exit_ending(), or a credit union that left in the panel's
## last quarter.
assert_exits <- function(cu_exits, cu, panel_last_q, where = "this script") {
  if (any(duplicated(cu_exits$cu_number))) stop("EXITS VIOLATION in ", where, ": a credit union appears twice in cu_exits", call. = FALSE)
  exited_cus <- cu$cu_number[cu$exited]
  if (!all(cu_exits$cu_number %in% exited_cus)) stop("EXITS VIOLATION in ", where, ": cu_exits holds a credit union that did not exit", call. = FALSE)
  if (any(cu_exits$last_q >= panel_last_q)) stop("EXITS VIOLATION in ", where, ": an exit in the panel's last quarter", call. = FALSE)
  converted <- c(cu$predecessor_cu_number[!is.na(cu$predecessor_cu_number)], cu$renumbered_from[!is.na(cu$renumbered_from)])
  if (any(cu_exits$cu_number %in% converted)) stop("EXITS VIOLATION in ", where, ": a charter conversion or renumbering is counted as an exit", call. = FALSE)
  if (!all(cu_exits$ending %in% EXIT_ENDINGS)) stop("EXITS VIOLATION in ", where, ": an ending outside EXIT_ENDINGS", call. = FALSE)
  recomputed <- ifelse(cu_exits$became_type3, "left the universe: privately insured", exit_ending(cu_exits$code_group, cu_exits$distressed_at_exit))
  if (!identical(recomputed, cu_exits$ending)) stop("EXITS VIOLATION in ", where, ": an ending disagrees with exit_ending()", call. = FALSE)
  if (WELL_CAPITALIZED_PCT != 7) stop("EXITS VIOLATION in ", where, ": the 7% line has been changed", call. = FALSE)
  cat(sprintf("  [ok] exits gate (%s): %s exits, no conversion, endings as defined in exits.R\n", where, format(nrow(cu_exits), big.mark = ",")))
  invisible(TRUE)
}
