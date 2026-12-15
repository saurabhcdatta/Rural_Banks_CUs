## ============================================================================
## membership.R  --  THE ONE PLACE THAT SAYS WHAT PENETRATION AND "POTENTIAL MEMBERS" MEAN
## ============================================================================
## Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA Office of the Chief Economist
## Version 2.0, 14 December 2026. Used by 03_callreport.R (penetration in cr)
## and 11_membership.R (module M13).
##
## Rule 6 of the specification (universe.R tells the story): a definition lives
## in exactly one file, with one tool to apply it and one to enforce it.
##
## WHAT IS DEFINED HERE
##   P.1 REPORTED POTENTIAL MEMBERS (members_pot, Call Report): a value under
##       100 is treated as NOT REPORTED (as in RQ14 and RQ16): a field of
##       membership that small is a typing slip, not a field.
##   P.2 PENETRATION = members / reported potential members. Above 1 is
##       implausible (more members than potential members) but kept and
##       flagged: a field of membership can be drawn narrowly, and members who
##       moved away stay members. 11 prints how many.
##   P.3 MEMBERS PER OFFICE = members / the credit union's offices that quarter
##       (headquarters + branches in the branch files; NEVER ATMs).
##   P.4 MEMBERS PER RESIDENT, county by county, two ways:
##         HQ-based        members of the credit unions headquartered in the
##                         county / the county's residents
##         office-weighted each credit union's members are spread over its
##                         offices in equal shares; a county gets the shares of
##                         the offices it holds, / its residents
##   P.5 CONSTRUCTED POTENTIAL MEMBERS ("reach"): the adults (18 and over,
##       2020 Census) of the census tracts that lie within the Federal Reserve
##       desert distance (2 / 5 / 10 miles by the tract's class, geography.R
##       G.4) of at least one office of the credit union. A tract reached by
##       several credit unions is SHARED among them in proportion to their
##       members. It is a measure of the market an office network can serve,
##       not of anyone's field of membership: it is compared with members_pot,
##       and it means least for occupational (SEG) charters, which are flagged
##       (P.6).
##   P.6 OCCUPATIONAL (SEG) CHARTERS: the TOM_CODE of NCUA's FOICU file, read
##       through tom_codes.csv (code -> group). The meanings come from two
##       industry guides, not from NCUA: confirmed = FALSE until a person checks
##       them (review point R04-17).
##
## THE TOOLS
##   valid_potential(members_pot)              P.1: members_pot, or empty under 100
##   share_by_members(adults, members, members_reaching)   P.5: one credit union's share of a tract
##   assert_membership(cu_reach, where)       stops if the shares do not add up (P.5) or a value is negative
## ============================================================================

POTENTIAL_FLOOR <- 100          # P.1: a reported field of membership under 100 people counts as not reported
REACH_ADULTS    <- "2020 Census, population 18 and over (P3_001N)"   # P.5: whose adults are counted

valid_potential <- function(members_pot) {
  members_pot <- suppressWarnings(as.numeric(members_pot))
  ifelse(!is.na(members_pot) & members_pot >= POTENTIAL_FLOOR, members_pot, NA_real_)
}

## P.5: a tract's adults split among the credit unions that reach it, in
## proportion to their members. members_reaching is the total of the members
## of every credit union that reaches the same tract. A tract reached by
## credit unions with no members at all is split equally.
share_by_members <- function(adults, members, members_reaching, n_reaching) {
  ifelse(members_reaching > 0, adults * members / members_reaching, adults / n_reaching)
}

## Enforce it: the shares of every tract add up to the tract's adults, so the
## constructed potential members of all credit unions together equal the adults
## of the tracts reached by at least one credit union -- nobody is counted
## twice and nobody reached is lost.
assert_membership <- function(cu_reach, tracts_reached_adults, where = "this script") {
  if (any(cu_reach$reach_adults_shared < 0, na.rm = TRUE)) stop("MEMBERSHIP VIOLATION in ", where, ": a negative share", call. = FALSE)
  by_period <- aggregate(reach_adults_shared ~ period, data = cu_reach, FUN = sum)
  together  <- merge(by_period, tracts_reached_adults, by = "period")
  if (nrow(together) != nrow(by_period) || any(abs(together$reach_adults_shared - together$adults_reached) > 1e-6 * pmax(1, together$adults_reached))) {
    stop("MEMBERSHIP VIOLATION in ", where, ": the shares of the reached tracts do not add up to their adults", call. = FALSE)
  }
  if (POTENTIAL_FLOOR != 100) stop("MEMBERSHIP VIOLATION in ", where, ": POTENTIAL_FLOOR has been changed", call. = FALSE)
  cat(sprintf("  [ok] membership gate (%s): the shared adults add up to the reached tracts' adults in every period\n", where))
  invisible(TRUE)
}
