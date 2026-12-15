## ============================================================================
## 09_exits.R  (module M12)  --  how each credit union ended, and difficulty (RQ16)
## ============================================================================
## Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA Office of the Chief Economist
## Version 2.0, 14 December 2026.
##
## WHAT THIS SCRIPT MAKES
##   cu_exits       one row per credit union that stopped operating since the
##                  panel began (exits.R, E.1): when and where, NCUA's outcome
##                  and reason codes with their meanings, the study's ending
##                  (healthy merger / distressed merger / closed / other), its
##                  health in the last year, its size and condition at the last
##                  report and 1, 2, 3 and 5 years before, the successor, and --
##                  from 2011 -- whether members kept an office in the county
##   cu_difficulty  one row per DIFFICULTY EPISODE (exits.R, E.5): a run of year
##                  ends with net worth under 7% or losses two years running;
##                  its start, length, condition at the start, and where it
##                  stood three and five years later (recovered / exited /
##                  still struggling)
##   EXIT_CODES     exit_codes.csv as read (the meanings of the outcome codes)
##
## THE DEFINITIONS ARE IN exits.R, not here. They are those of the RQ16 work of
## 8 December 2026, so RQ16 can be re-based on these two tables.
##
## THE ONE THING A PERSON MUST CONFIRM: the outcome letter codes (MC, AC, EC,
## ...) carry no labels in the panel. exit_codes.csv holds a READING of them
## (confirmed = FALSE). R09-01 lists every code; when the OCE codebook confirms
## a meaning, set confirmed to TRUE in exit_codes.csv.
##
## INPUTS   cr, cu (03 and 04), sites (04), exit_codes.csv
## RUN      after 08_census.R, block by block.
## ============================================================================

start_script("09_exits")
need(c("county_series"), from = "02_counties")
need(c("cr", "CALLREPORT_LABELS", "FIRST_QUARTER", "LAST_QUARTER", "PANEL_QUARTERS"), from = "03_callreport")
need(c("cu", "sites"), from = "04_sites")
assert_universe(cr, "09_exits.R")

## M12.1  The outcome and reason codes -----------------------------------------------------------
## WHAT: exit_codes.csv is read (exits.R, E.2). Every outcome code found on an
## exit's last report is listed with its label in the panel (if the panel has
## one), its meaning and group from exit_codes.csv, whether that meaning is
## confirmed, and how many exits carry it. The reason codes carry labels in
## the panel; they are listed the same way.
## CHECK: every code found has a row in exit_codes.csv (L2-EX-01); read the meanings.
block("M12.1", "The outcome and reason codes")
exit_code_file <- file.path(CODE_DIR, EXIT_CODE_FILE)
EXIT_CODES <- tryCatch(read_text_file(exit_code_file), error = function(e) data.frame())       # an empty or unreadable file: the stop below says so
if (nrow(EXIT_CODES) == 0 || !all(c("code", "meaning", "group", "confirmed") %in% names(EXIT_CODES))) {
  stop("exit_codes.csv (", exit_code_file, ") must have the columns code, meaning, group, confirmed and a row per code. It has ",
       nrow(EXIT_CODES), " rows and the columns: ", paste(names(EXIT_CODES), collapse = ", "), ". Put back the file from the code zip, ",
       "then re-run 09 from its first block.", call. = FALSE)
}
EXIT_CODES <- EXIT_CODES |> mutate(code = toupper(trimws(code)), confirmed = as.logical(confirmed))
register_input(exit_code_file, "study file: the meanings of NCUA's outcome codes (a reading to confirm)", how = "study file")
check(all(c("code", "meaning", "group", "confirmed") %in% names(EXIT_CODES)) & !any(duplicated(EXIT_CODES$code)), "L1-EX-01",
      "exit_codes.csv has the columns code, meaning, group, confirmed, and each code once")
check(all(EXIT_CODES$group %in% EXIT_CODE_GROUPS), "L1-EX-02", "every group in exit_codes.csv is one of the four of exits.R",
      paste(setdiff(EXIT_CODES$group, EXIT_CODE_GROUPS), collapse = ", "))
outcome_labels <- CALLREPORT_LABELS |> filter(variable == "outcome") |> transmute(code = toupper(trimws(code)), label_in_panel = label)
reason_labels  <- CALLREPORT_LABELS |> filter(variable == "reason")  |> transmute(reason_code = trimws(code), reason_label = label)
exits_all <- cu |> filter(exited) |>
  mutate(code = toupper(trimws(outcome_last)), code = ifelse(code %in% c("", "NA"), NA_character_, code),
         reason_code = trimws(reason_last), reason_code = ifelse(reason_code %in% c("", "NA"), NA_character_, reason_code))
codes_found <- exits_all |>
  group_by(code) |>
  summarise(exits = n(), rural_exits = sum(rural_last == 1, na.rm = TRUE), .groups = "drop") |>
  left_join(outcome_labels, by = "code") |>
  left_join(EXIT_CODES |> select(code, meaning, group, confirmed), by = "code") |>
  mutate(group = ifelse(is.na(code), "no code", coalesce(group, "not in exit_codes.csv"))) |>
  arrange(desc(exits)) |>
  select(code, label_in_panel, meaning, group, confirmed, exits, rural_exits)
review("R09-01", "Outcome codes on the last report of every exit: what exit_codes.csv says each means, and how many exits carry it",
       codes_found,
       paste("MC on about 80% of exits (RQ16, rural since 2000: MC 452, LC 20, EC 12, AC 6, SC 5 ...); every code with a meaning and a group;",
             "label_in_panel empty for the letter codes (the panel has no labels for them, which is why confirmed is FALSE);",
             "a line 'not in exit_codes.csv' needs a row there; 'no code' for exits whose last report carries none (few).",
             "CONFIRM the meanings against the OCE codebook or the Stata do-file that builds outcome, then set confirmed to TRUE in exit_codes.csv"), n = 40)
check(all(codes_found$group != "not in exit_codes.csv"), "L2-EX-01", "every outcome code found on an exit has a row in exit_codes.csv (a code with no row cannot be given an ending: add the row, confirmed = FALSE, then re-run)",
      paste(codes_found$code[codes_found$group == "not in exit_codes.csv"], collapse = ", "))
check(all(EXIT_CODES$confirmed %in% TRUE), "L5-EX-01", "every outcome code meaning in exit_codes.csv is confirmed (confirmed = TRUE)",
      paste(sum(!EXIT_CODES$confirmed %in% TRUE), "of", nrow(EXIT_CODES), "not confirmed"), "0 not confirmed", soft = TRUE)
reasons_found <- exits_all |>
  group_by(reason_code) |>
  summarise(exits = n(), rural_exits = sum(rural_last == 1, na.rm = TRUE), .groups = "drop") |>
  left_join(reason_labels, by = "reason_code") |>
  arrange(suppressWarnings(as.integer(reason_code))) |>
  select(reason_code, reason_label, exits, rural_exits)
review("R09-02", "Reason codes on the last report of every exit, with their labels from the panel",
       reasons_found,
       paste("labels from the panel's Stata value labels (RQ16: 1 lack of sponsor support, 2 loss or declining field of membership, 3 poor management,",
             "4 poor financial condition, 5 lack of growth, 6 inability to obtain officials, 7 expanded services, 8-16 conversion, merger or",
             "purchase and assumption with another institution, corporate restructuring); 7 (expanded services) the most common, then 4; a code with no label",
             "means the panel lacks it -- ask OCE"), n = 30)

## M12.2  Which credit unions stopped operating ------------------------------------------------------
## WHAT: every credit union whose last report is before the last quarter, minus
## the charter conversions and renumberings (they go on under a new number:
## 03, M2.11). A credit union that became privately insured (became_type3) is
## kept, with its own ending (E.1).
## CHECK: the table from cu's exits to cu_exits adds up (L4-EX-01).
block("M12.2", "Which credit unions stopped operating")
continued_as <- bind_rows(cu |> filter(!is.na(predecessor_cu_number)) |> transmute(cu_number = predecessor_cu_number, continued_as = cu_number, how = "charter conversion"),
                          cu |> filter(!is.na(renumbered_from)) |> transmute(cu_number = renumbered_from, continued_as = cu_number, how = "renumbered"))
cu_exits <- exits_all |>
  filter(!cu_number %in% continued_as$cu_number) |>
  transmute(cu_number, cu_name, join_number, last_q, year_last = quarter_year(last_q), first_q, fips_last, state_last, scope_last,
            rural_last, rural13_last, cu_type_last, outcome_code = code, reason_code, became_type3,
            successor_join_number, successor_cu_number, successor_state, successor_rural, tom_group_last)
exit_steps <- data.frame(
  step = c("credit unions whose last report is before the last quarter (cu$exited)", "minus charter conversions (they go on under a new number)",
           "minus renumberings (the same)", "= cu_exits: credit unions that stopped operating, or left the universe",
           "of which became privately insured (left the universe)", "of which rural at the last report"),
  credit_unions = c(nrow(exits_all), -sum(continued_as$how == "charter conversion" & continued_as$cu_number %in% exits_all$cu_number),
                    -sum(continued_as$how == "renumbered" & continued_as$cu_number %in% exits_all$cu_number), nrow(cu_exits),
                    sum(cu_exits$became_type3), sum(cu_exits$rural_last == 1, na.rm = TRUE)))
review("R09-03", paste("From cu's exits to cu_exits,", quarter_label(FIRST_QUARTER), "to", quarter_label(LAST_QUARTER)), exit_steps,
       paste("the first line minus the next two equals the fourth (L4-EX-01); conversions about 15 a year (R03-16); renumberings a handful;",
             "privately insured a few (mostly in the 2000s, in the states with private share insurance); RQ16 counted 534 rural credit unions that stopped",
             "operating since 2000, territories left out -- this table's rural line includes the territories"))
check(nrow(exits_all) - sum(continued_as$cu_number %in% exits_all$cu_number) == nrow(cu_exits), "L4-EX-01",
      "cu exits = charter conversions + renumberings + cu_exits", paste(nrow(exits_all), "=", sum(continued_as$cu_number %in% exits_all$cu_number), "+", nrow(cu_exits)))

## M12.3  Health in the last year, and condition before the exit ----------------------------------
## WHAT: E.3 of exits.R: the average net worth ratio and ROA of the reports in
## the last four quarters (to the last report). Then snapshots of the report
## exactly 0, 4, 8, 12 and 20 quarters before the last one (empty when there
## is no report that quarter -- before 2003 only June and December exist).
## The RAW (unwinsorised) ratios are used: a credit union is judged on its own number.
## CHECK: the distributions (R09-05 shows them by ending).
block("M12.3", "Health in the last year, and condition before the exit")
last_year_rows <- cr |>
  inner_join(cu_exits |> select(cu_number, last_q), by = "cu_number") |>
  filter(qidx > last_q - EXIT_HEALTH_QUARTERS, qidx <= last_q) |>
  group_by(cu_number) |>
  summarise(reports_last_year = n(), networth_last_year = mean(networth_pct_raw, na.rm = TRUE), roa_last_year = mean(roa_pct_raw, na.rm = TRUE),
            .groups = "drop") |>
  mutate(networth_last_year = ifelse(is.nan(networth_last_year), NA_real_, networth_last_year),
         roa_last_year      = ifelse(is.nan(roa_last_year), NA_real_, roa_last_year),
         distressed_at_exit = (!is.na(networth_last_year) & networth_last_year < WELL_CAPITALIZED_PCT) | (!is.na(roa_last_year) & roa_last_year < 0))
DQ_COLUMN <- intersect(c("dq_rate", "dq_tot_ratio", "dq_ratio"), names(cr))[1]           # the panel's total delinquency rate, if it has one
cat("  delinquency column used:", ifelse(is.na(DQ_COLUMN), "none (the panel has no total delinquency rate column)", DQ_COLUMN), "\n")   ## LOOK
snapshot_source <- cr |>
  transmute(cu_number, qidx, assets = assets_tot, members, networth = networth_pct_raw, roa = roa_pct_raw,
            loans_to_shares = ifelse(dep_tot > 0, 100 * lns_tot / dep_tot, NA_real_),
            delinquency = if (is.na(DQ_COLUMN)) NA_real_ else suppressWarnings(as.numeric(.data[[DQ_COLUMN]])))
cu_exits <- cu_exits |> select(-any_of(c("reports_last_year", "networth_last_year", "roa_last_year", "distressed_at_exit"))) |>
  left_join(last_year_rows, by = "cu_number")
for (k in c(0, 4, 8, 12, 20)) {
  tag <- if (k == 0) "at_exit" else paste0(k / 4, "y_before")
  one_snapshot <- cu_exits |> transmute(cu_number, qidx = last_q - k) |> inner_join(snapshot_source, by = c("cu_number", "qidx")) |> select(-qidx)
  names(one_snapshot)[-1] <- paste0(names(one_snapshot)[-1], "_", tag)
  cu_exits <- cu_exits |> select(-any_of(names(one_snapshot)[-1])) |> left_join(one_snapshot, by = "cu_number")
}

## M12.4  The successor, and whether the county kept an office ----------------------------------
## WHAT: the successor (03, M2.10: the credit union carrying the join number the
## exit pointed to) -- its size the quarter after, and whether it is
## headquartered in the same county. Then, for exits from the first branch
## quarter on whose year after is in the panel (2011 on): the offices of
## universe credit unions in the exit's county at its last report and four
## quarters later, and whether the successor itself had an office there four
## quarters later. "Members kept service" (RQ16's measure of success) is
## read from these columns.
## CHECK: R09-04 shows the shares.
block("M12.4", "The successor, and whether the county kept an office")
successor_rows <- cu_exits |>
  filter(!is.na(successor_cu_number)) |>
  transmute(cu_number, successor_cu_number, qidx = last_q + 1L) |>
  inner_join(cr |> select(successor_cu_number = cu_number, qidx, successor_assets_after = assets_tot, successor_fips = fips), by = c("successor_cu_number", "qidx")) |>
  select(cu_number, successor_assets_after, successor_fips)
cu_exits <- cu_exits |> select(-any_of(c("successor_assets_after", "successor_fips", "successor_same_county"))) |>
  left_join(successor_rows, by = "cu_number") |>
  mutate(successor_same_county = ifelse(is.na(successor_fips), NA, successor_fips == fips_last))
SITES_FIRST_Q <- min(sites$qidx)
county_offices <- sites |> filter(in_cr, !foreign, !island_area, !is.na(fips)) |> count(fips, qidx, name = "offices")
successor_offices <- sites |> filter(in_cr, !foreign, !island_area, !is.na(fips)) |> distinct(cu_number, fips, qidx) |> mutate(has_office = TRUE)
cu_exits <- cu_exits |>
  select(-any_of(c("service_measured", "county_offices_at_exit", "county_offices_1y_after", "successor_office_in_county_1y"))) |>
  mutate(service_measured = last_q >= SITES_FIRST_Q & last_q + 4L <= LAST_QUARTER) |>
  left_join(county_offices |> select(fips_last = fips, last_q = qidx, county_offices_at_exit = offices), by = c("fips_last", "last_q")) |>
  left_join(county_offices |> transmute(fips_last = fips, last_q = qidx - 4L, county_offices_1y_after = offices), by = c("fips_last", "last_q")) |>
  left_join(successor_offices |> transmute(successor_cu_number = cu_number, fips_last = fips, last_q = qidx - 4L, successor_office_in_county_1y = has_office),
            by = c("successor_cu_number", "fips_last", "last_q")) |>
  mutate(county_offices_at_exit        = ifelse(service_measured, coalesce(county_offices_at_exit, 0L), NA_integer_),
         county_offices_1y_after       = ifelse(service_measured, coalesce(county_offices_1y_after, 0L), NA_integer_),
         successor_office_in_county_1y = ifelse(service_measured & !is.na(successor_cu_number), coalesce(successor_office_in_county_1y, FALSE), NA))

## M12.5  The study's ending (exits.R, E.4) ---------------------------------------------------
## WHAT: each exit's code group (exit_codes.csv) and its health in the last
## year give the ending, through exit_ending() in exits.R. A credit union that
## became privately insured gets "left the universe: privately insured".
## CHECK: assert_exits(); the endings by period; who they were.
block("M12.5", "The study's ending")
cu_exits <- cu_exits |>
  select(-any_of(c("code_meaning", "code_group", "code_confirmed", "reason_label", "ending", "period"))) |>
  left_join(EXIT_CODES |> select(outcome_code = code, code_meaning = meaning, code_group = group, code_confirmed = confirmed), by = "outcome_code") |>
  left_join(reason_labels, by = "reason_code") |>
  mutate(code_group = ifelse(is.na(outcome_code), "no code", coalesce(code_group, "not in exit_codes.csv")),
         ending = ifelse(became_type3, "left the universe: privately insured", exit_ending(code_group, distressed_at_exit)),
         period = cut(year_last, c(1999, 2007, 2012, 2019, 2100), labels = c("2000-07", "2008-12", "2013-19", "2020 on"))) |>
  arrange(cu_number) |>
  as.data.frame()
assert_exits(cu_exits, cu, LAST_QUARTER, "09_exits.R")
review("R09-04", "Endings by period: rural (rural_last = 1) and not, with the share where members kept an office in the county",
       cu_exits |> group_by(period, rural_last, ending) |>
         summarise(exits = n(), service_measured = sum(service_measured), successor_office_in_county = sum(successor_office_in_county_1y %in% TRUE),
                   county_kept_an_office = sum(county_offices_1y_after > 0, na.rm = TRUE), .groups = "drop"),
       paste("mergers dominate in every period (RQ16, rural since 2000: 93% merged, 7% closed; with the codes read as in exit_codes.csv healthy 35%,",
             "distressed 57%, closed 7%); closed exits few and tiny; 'other or not recorded' few; service measured only from 2011 (the branch files);",
             "where measured, the county usually still has an office a year later"), n = 60)
review("R09-05", "Who they were: median size and condition in the last year, by ending (rural exits)",
       cu_exits |> filter(rural_last == 1) |> group_by(ending) |>
         summarise(exits = n(), median_assets_m = round(median(assets_at_exit, na.rm = TRUE) / 1e6, 1), median_members = median(members_at_exit, na.rm = TRUE),
                   median_networth_last_year = round(median(networth_last_year, na.rm = TRUE), 1), median_roa_last_year = round(median(roa_last_year, na.rm = TRUE), 2),
                   median_networth_3y_before = round(median(networth_3y_before, na.rm = TRUE), 1), median_roa_3y_before = round(median(roa_3y_before, na.rm = TRUE), 2),
                   .groups = "drop"),
       paste("RQ16 (rural, since 2000): healthy mergers about $3.0m of assets and 740 members, distressed $2.1m and 630, closed $0.7m and 340;",
             "distressed mergers with negative ROA in the last year (that is part of the definition); net worth of healthy mergers 7% or more"), n = 20)
check(all(cu_exits$code_group %in% c(EXIT_CODE_GROUPS, "no code", "not in exit_codes.csv")), "L3-EX-01", "every exit has a code group")
check(mean(cu_exits$reports_last_year > 0, na.rm = TRUE) > 0.99, "L3-EX-02", "over 99% of exits have a report in their last year (they all have their last report) (%)",
      round(100 * mean(cu_exits$reports_last_year > 0, na.rm = TRUE), 2), "> 99")

## M12.6  Difficulty episodes (exits.R, E.5 and E.6) ----------------------------------------------
## WHAT: on the year-end (December) reports: in_difficulty() of exits.R on the
## raw net worth ratio, ROA, and the ROA of the year end before. An episode is
## a run of year ends in difficulty; it starts at the first. Episodes start
## from 2001, or the panel's second year if later (the losses test needs the
## year before); already_running_at_start marks an episode that was already
## running at the year end before (2000). Where it stood 3 and 5 years after
## it began: status_after() in exits.R, on the report 12 and 20 quarters after.
## CHECK: R09-06 and R09-07 against the RQ16 numbers.
block("M12.6", "Difficulty episodes")
DIFFICULTY_START <- max(DIFFICULTY_FIRST_YEAR, quarter_year(FIRST_QUARTER) + 1)    # 2001 when the panel starts in 2000
year_ends <- cr |>
  filter(quarter_number(qidx) == 4) |>
  transmute(cu_number, qidx, year = quarter_year(qidx), networth = networth_pct_raw, roa = roa_pct_raw, assets_tot, members,
            g_members = g_members_raw, lid, mdi, members_pot_valid, rural, fips, scope, n_cus_county) |>
  arrange(cu_number, qidx)
year_ends <- year_ends |>
  left_join(year_ends |> transmute(cu_number, qidx = qidx + 4L, roa_before = roa), by = c("cu_number", "qidx")) |>
  mutate(difficulty = in_difficulty(networth, roa, roa_before))
year_ends <- year_ends |>
  left_join(year_ends |> transmute(cu_number, qidx = qidx + 4L, difficulty_before = difficulty), by = c("cu_number", "qidx")) |>
  filter(year >= DIFFICULTY_START) |>
  mutate(starts = difficulty & (!difficulty_before %in% TRUE | year == DIFFICULTY_START)) |>
  group_by(cu_number) |>
  mutate(episode_number = cumsum(starts)) |>
  ungroup()
cu_difficulty <- year_ends |>
  filter(difficulty) |>
  group_by(cu_number, episode_number) |>
  summarise(start_q = first(qidx), end_q = last(qidx), year_ends_in_difficulty = n(),
            already_running_at_start = first(year) == DIFFICULTY_START & first(difficulty_before) %in% TRUE,
            networth_start = first(networth), roa_start = first(roa), roa_year_before_start = first(roa_before),
            low_capital_at_start = first(networth) < WELL_CAPITALIZED_PCT, losses_at_start = first(roa) < 0,
            assets_start = first(assets_tot), members_start = first(members), member_growth_start = first(g_members),
            lid_start = first(lid), mdi_start = first(mdi), members_pot_start = first(members_pot_valid),
            rural_start = first(rural), fips_start = first(fips), scope_start = first(scope), other_cus_in_county_start = first(n_cus_county),
            .groups = "drop") |>
  left_join(cu |> select(cu_number, last_q, exited), by = "cu_number")
for (years in STATUS_YEARS) {
  later <- cu_difficulty |> transmute(cu_number, episode_number, qidx = start_q + 4L * years) |>
    left_join(cr |> select(cu_number, qidx, networth_later = networth_pct_raw, roa_later = roa_pct_raw), by = c("cu_number", "qidx"))
  cu_difficulty[[paste0("status_", years, "y")]] <- status_after(cu_difficulty$start_q, years, cu_difficulty$last_q,
                                                                  later$networth_later, later$roa_later, LAST_QUARTER)
}
cu_difficulty <- cu_difficulty |>
  left_join(cu_exits |> select(cu_number, exit_ending = ending), by = "cu_number") |>
  mutate(exit_ending = ifelse(exited %in% TRUE & last_q >= start_q, exit_ending, NA_character_),
         continued_as_other_charter = cu_number %in% continued_as$cu_number) |>
  arrange(cu_number, episode_number) |>
  as.data.frame()
cat("  cu_difficulty:", fmt(nrow(cu_difficulty)), "episodes of", fmt(n_distinct(cu_difficulty$cu_number)), "credit unions\n")   ## LOOK
rq16_like <- cu_difficulty |> filter(episode_number == 1, rural_start == 1, scope_start == "state_or_dc", !continued_as_other_charter)
status_table <- bind_rows(
  rq16_like |> filter(!is.na(status_3y)) |> count(status = status_3y) |> mutate(when = "three years after", pct = round(100 * n / sum(n), 1)),
  rq16_like |> filter(!is.na(status_5y)) |> count(status = status_5y) |> mutate(when = "five years after", pct = round(100 * n / sum(n), 1))) |>
  select(when, status, n, pct)
review("R09-06", "Difficulty episodes by the year they began: rural (1) and not (0), and how many began with losses or low capital",
       cu_difficulty |> mutate(start_year = quarter_year(start_q)) |> group_by(start_year, rural_start) |>
         summarise(episodes = n(), first_episodes = sum(episode_number == 1), began_with_losses = sum(losses_at_start, na.rm = TRUE),
                   began_with_low_capital = sum(low_capital_at_start, na.rm = TRUE), .groups = "drop"),
       paste("episodes every year from 2001, more around 2008-2011 and 2020; most begin with losses rather than low capital",
             "(RQ16: 88% of rural first episodes began with losses, 7% with net worth under 6%); 2001 inflated a little by episodes already running in 2000 (already_running_at_start)"), n = 60)
review("R09-07", paste("Where rural first episodes stood three and five years after they began (states + DC, conversions out:", nrow(rq16_like), "episodes)"),
       status_table,
       paste("RQ16 (8 Dec 2026, rural first episodes 2001 on, 506): three years after 48% recovered, 22% exited, 30% still struggling;",
             "five years after 42% / 31% / 27% -- close to those (the RQ16 script found conversions with its own rule; this build uses 03's);",
             "episodes too recent to judge are left out of each line"))
check(all(cu_difficulty$year_ends_in_difficulty >= 1) & !any(duplicated(cu_difficulty[, c("cu_number", "episode_number")])), "L2-EX-02",
      "cu_difficulty: one row per credit union and episode, each at least one year end long")
check(all(cu_difficulty$status_3y %in% c("recovered", "exited", "still struggling", NA)), "L3-EX-03", "every status is recovered / exited / still struggling / empty")

## M12.7  Describe every column -------------------------------------------------------------------
block("M12.7", "Codebook lines")
EXIT_MEANINGS <- c(
  cu_number = "NCUA charter number", cu_name = "latest name in the branch files (empty before 2010)", join_number = "join number at the last report",
  last_q = "quarter of the last report (qidx)", year_last = "year of the last report", first_q = "first quarter in cr",
  fips_last = "headquarters county at the last report", state_last = "state FIPS at the last report", scope_last = "state_or_dc / puerto_rico / island_area",
  rural_last = "rural flag (2024 codes) at the last report", rural13_last = "rural flag (2013 codes) at the last report",
  cu_type_last = "charter type at the last report", outcome_code = "NCUA outcome code on the last report (upper case)",
  reason_code = "NCUA reason code on the last report", became_type3 = "TRUE if it became privately insured after its last report (left the universe)",
  successor_join_number = "join number the exit pointed to", successor_cu_number = "charter number of the successor (03, M2.10)",
  successor_state = "state FIPS of the successor", successor_rural = "rural flag of the successor",
  tom_group_last = "type of field of membership at the last FOICU report (tom_codes.csv)",
  reports_last_year = "reports in the last four quarters (to the last report)",
  networth_last_year = "average net worth ratio (%, raw) of those reports", roa_last_year = "average ROA (%, raw) of those reports",
  distressed_at_exit = "TRUE if networth_last_year < 7 or roa_last_year < 0 (exits.R, E.3)",
  successor_assets_after = "successor's assets the quarter after the exit", successor_fips = "successor's headquarters county the quarter after the exit",
  successor_same_county = "TRUE if the successor is headquartered in the exit's county",
  service_measured = "TRUE if the exit falls where the branch files can tell (last report from the first branch quarter, and a year after it in the panel)",
  county_offices_at_exit = "offices of universe credit unions in the exit's county at its last report (empty if not measured)",
  county_offices_1y_after = "the same, four quarters later (empty if not measured)",
  successor_office_in_county_1y = "TRUE if the successor had an office in the exit's county four quarters later (empty if not measured or no successor)",
  code_meaning = "meaning of outcome_code in exit_codes.csv", code_group = "voluntary merger / assisted merger / closed / conversion or cancellation / no code / not in exit_codes.csv",
  code_confirmed = "TRUE if exit_codes.csv marks the meaning as confirmed", reason_label = "label of reason_code in the panel",
  ending = "healthy merger / distressed merger / closed / other or not recorded / left the universe: privately insured (exits.R, E.4)",
  period = "2000-07 / 2008-12 / 2013-19 / 2020 on (year of the last report)")
for (tag in c("at_exit", "1y_before", "2y_before", "3y_before", "5y_before")) {
  when <- if (tag == "at_exit") "at the last report" else paste(sub("y_before", "", tag), "year(s) (4 quarters each) before the last report (empty if no report that quarter)")
  EXIT_MEANINGS[paste0(c("assets_", "members_", "networth_", "roa_", "loans_to_shares_", "delinquency_"), tag)] <-
    paste(c("total assets", "members", "net worth ratio (%, raw)", "ROA (%, raw)", "loans / shares and deposits (%)", "total delinquency rate as in the panel (empty if none)"), when)
}
for (column in names(EXIT_MEANINGS)) describe_field("cu_exits", column, EXIT_MEANINGS[[column]], "cr, cu, sites, exit_codes.csv (exits.R)", "M12")
DIFFICULTY_MEANINGS <- c(
  cu_number = "NCUA charter number", episode_number = "1 for the credit union's first episode (from 2001), 2 for the next ...",
  start_q = "first year end of the episode (qidx; a Q4)", end_q = "last consecutive year end in difficulty",
  year_ends_in_difficulty = "number of consecutive year ends in difficulty",
  already_running_at_start = "TRUE if the credit union was already in difficulty at the year end before episodes can start (December 2000 in Version 2.0): the episode is cut there",
  networth_start = "net worth ratio (%, raw) at the start", roa_start = "ROA (%, raw) at the start", roa_year_before_start = "ROA a year before the start",
  low_capital_at_start = "TRUE if net worth < 7% at the start", losses_at_start = "TRUE if ROA < 0 at the start",
  assets_start = "assets at the start", members_start = "members at the start", member_growth_start = "annual member growth (%, raw) at the start",
  lid_start = "1 if low-income designated at the start", mdi_start = "1 if minority depository institution at the start",
  members_pot_start = "potential members at the start (membership.R, P.1)", rural_start = "rural flag at the start",
  fips_start = "headquarters county at the start", scope_start = "state_or_dc / puerto_rico / island_area at the start",
  other_cus_in_county_start = "other universe credit unions headquartered in the county at the start",
  last_q = "the credit union's last quarter in cr", exited = "TRUE if it left before the panel's last quarter",
  status_3y = "recovered / exited / still struggling three years (12 quarters) after the start; empty if not yet known (exits.R, E.6)",
  status_5y = "the same, five years (20 quarters) after",
  exit_ending = "its ending in cu_exits if it exited after the episode began",
  continued_as_other_charter = "TRUE if it later went on under another charter number (conversion or renumbering): RQ16 leaves these out")
for (column in names(DIFFICULTY_MEANINGS)) describe_field("cu_difficulty", column, DIFFICULTY_MEANINGS[[column]], "cr year-end rows (exits.R)", "M12")

finish_script(c("cu_exits", "cu_difficulty", "EXIT_CODES"))
cat("\nNext: 10_local_economy.R\n")
