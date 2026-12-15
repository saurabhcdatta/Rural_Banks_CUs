## ============================================================================
## P2_match_public_accounts.R  --  which public account makes each OCE column
## ============================================================================
## Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA Office of the Chief Economist
## DEVELOPER TOOL, 8 December 2026. NOT part of the build chain: nothing reads
## what it writes, and it changes nothing in data/.
##
## WHY
##   The public build must compute every study variable from NCUA's public
##   FS220 tables. For each numeric column of the OCE panel, this script looks
##   for the public account -- or ratio of accounts -- that reproduces it,
##   credit union by credit union, in a few quarters. It writes only the
##   RECIPES and how often they reproduce the OCE value (shares and totals),
##   never a credit union's values.
##
## NEEDS
##   01_setup.R run in this session; the NCUA quarterly ZIPs that
##   01b_get_raw_files.R keeps in data/raw/ncua_zips (call_report_YYYYQn.zip)
##   for the quarters in QUARTERS_TO_MATCH and, for the average-asset ratios,
##   the December before each. A quarter without its ZIP is skipped and said so.
##
## HOW A RECIPE IS FOUND (each OCE column v, quarter by quarter)
##   1. v = s x A           A any public account (every ACCT_ column of every
##                          FS220 table), s = 1, -1, 1000 or 1/1000
##   2. v = k x A / D x f   D a denominator: total assets (010), shares and
##                          deposits (018), loans and leases (025B), members (083)
##                          or AVERAGE assets (the mean of 010 now and last
##                          December); k = 1 or 100 (a percentage); f = 1 or
##                          12 / month (a year-to-date account made a full year)
##   Two shares are reported for every recipe, counted over the credit unions
##   whose OCE value is not zero (a column of zeros would otherwise "match"
##   every zero):
##     share_exact    the recipe gives the OCE value: to the dollar (step 1), or
##                    to the rounding of a 2-decimal ratio (step 2)
##     share_close    within 0.5% (step 1) or 2% (step 2)
##   Recipes are ranked by share_exact, then share_close; the best three per
##   column and quarter are kept. Step 2 runs only for the columns step 1 does
##   not settle (share_close under 99%). Coded columns (fewer than 10 distinct
##   non-zero values: flags, outcome codes) and codes (state, county, type)
##   are not searched. A recipe with share_exact of 99% or more is very likely
##   the OCE's own; a high share_close with a low share_exact points at the
##   right account with a difference to find (rounding, an adjustment).
##
## OUTPUT  output/oce_recipes_YYYY-MM-DD/  -- zip the folder and send it back
##   recipes.csv      per OCE column and quarter: rank, recipe, account and its NCUA name,
##                    share_exact and share_close, rows compared, OCE total and recipe total
##   join_report.csv  per quarter: OCE rows, public rows, rows matched by cu_number
##   README.txt
## RUN      block by block. Each quarter takes a few minutes.
## ============================================================================

## P2.1  Settings and the output folder ---------------------------------------------------------
if (!exists("PANEL_FILE") || PANEL_SOURCE != "oce") stop("Run 01_setup.R first, with PANEL_SOURCE = \"oce\".")
QUARTERS_TO_MATCH  <- c("2013Q4", "2019Q4", "2026Q1")      # any quarters whose ZIP is kept; Q4s avoid the year-to-date question
SCALES             <- c(1, -1, 1000, 1 / 1000)
RATIO_K            <- c(1, 100)
MIN_ROWS           <- 30                                    # fewer non-zero rows than this: the column is not judged
BATCH_SIZE         <- 60
IDENTIFIER_PATTERN <- "number|name|pointer|^acquiredcu$|zip|phone|street|address|^city$|email|web|contact|rssd"
NOT_ACCOUNTS       <- "code$|^outcome$|^reason$|type$|^year_opened"   # codes, not amounts: never searched
KEYS               <- c("cu_number", "year", "quarter", "cu_type")
RECIPE_DIR <- file.path(OUT_DIR, paste0("oce_recipes_", format(Sys.Date(), "%Y-%m-%d")))
dir.create(RECIPE_DIR, recursive = TRUE, showWarnings = FALSE)
zip_of <- function(tag) file.path(NCUA_ZIP_DIR, paste0("call_report_", tag, ".zip"))       # where 00 keeps a quarter's ZIP
quarters_ready <- QUARTERS_TO_MATCH[file.exists(zip_of(QUARTERS_TO_MATCH))]
look(data.frame(quarter = QUARTERS_TO_MATCH, zip_kept = file.exists(zip_of(QUARTERS_TO_MATCH)),
                december_before_kept = file.exists(zip_of(paste0(as.integer(substr(QUARTERS_TO_MATCH, 1, 4)) - 1, "Q4")))),
     "the quarters to match, and their ZIPs (run 01b_get_raw_files.R to fetch missing ones)")      ## LOOK
if (length(quarters_ready) == 0) stop("No kept ZIP for any of ", paste(QUARTERS_TO_MATCH, collapse = ", "), " in ", NCUA_ZIP_DIR)

## P2.2  The OCE rows of those quarters (read in batches of columns) -----------------------------
header <- haven::read_dta(PANEL_FILE, n_max = 0)
column_labels <- sapply(names(header), function(column) { x <- attr(header[[column]], "label", exact = TRUE); if (is.null(x)) "" else x })
candidates <- setdiff(names(header)[!grepl(IDENTIFIER_PATTERN, names(header), ignore.case = TRUE) &
                                    !grepl(NOT_ACCOUNTS, names(header), ignore.case = TRUE)], KEYS)
keys <- haven::read_dta(PANEL_FILE, col_select = all_of(KEYS)) |> haven::zap_labels() |> as.data.frame() |>
  mutate(qidx = quarter_index(year, quarter))
wanted_rows <- keys$qidx %in% label_to_index(quarters_ready)
oce <- keys[wanted_rows, ]
for (batch in split(candidates, ceiling(seq_along(candidates) / BATCH_SIZE))) {
  part <- haven::read_dta(PANEL_FILE, col_select = all_of(batch)) |> haven::zap_labels() |> as.data.frame()
  part <- part[wanted_rows, , drop = FALSE]
  numeric_columns <- names(part)[sapply(part, is.numeric)]
  oce <- cbind(oce, part[, numeric_columns, drop = FALSE])
}
candidates <- intersect(candidates, names(oce))
cat("  OCE rows read:", fmt(nrow(oce)), "in", length(quarters_ready), "quarters |", length(candidates), "numeric columns to match\n")   ## LOOK

## P2.3  Quarter by quarter: the public tables, the join, the two searches -----------------------
recipes <- data.frame(column = character(), oce_label = character(), quarter = character(), rank = integer(), recipe = character(),
                      account = character(), share_exact = numeric(), share_close = numeric(), rows_compared = numeric(),
                      oce_total = numeric(), recipe_total = numeric())
join_report <- data.frame(); account_names <- data.frame(account = character(), account_name = character())
for (tag in quarters_ready) {
  started <- Sys.time()
  ## the public tables of the quarter: every ACCT_ column of every FS220 table, one row per credit union
  scratch <- tempfile(); dir.create(scratch)
  inside <- unzip(zip_of(tag), list = TRUE)$Name
  tables <- inside[grepl("^fs220[a-z]?\\.txt$", basename(inside), ignore.case = TRUE)]
  dictionary <- inside[grepl("^acctdesc\\.txt$", basename(inside), ignore.case = TRUE)][1]
  unzip(zip_of(tag), files = c(tables, na.omit(dictionary)), exdir = scratch, junkpaths = TRUE)
  public <- NULL
  for (table_file in basename(tables)) {
    one <- read_text_file(file.path(scratch, table_file), latin1 = TRUE) |> clean_names()
    accounts <- setdiff(grep("^acct_", names(one), value = TRUE), names(public))     # an account in two tables: the first is kept
    one <- one[!duplicated(one$cu_number), c("cu_number", accounts)]
    one$cu_number <- as.integer(one$cu_number)
    for (account in accounts) one[[account]] <- suppressWarnings(as.numeric(gsub(",", "", one[[account]])))
    public <- if (is.null(public)) one else full_join(public, one, by = "cu_number")
  }
  if (!is.na(dictionary)) {
    acct_desc <- read_text_file(file.path(scratch, basename(dictionary)), latin1 = TRUE) |> clean_names()
    account_names <- rbind(account_names, data.frame(account = tolower(acct_desc$account), account_name = acct_desc$acctname)) |>
      distinct(account, .keep_all = TRUE)
  }
  unlink(scratch, recursive = TRUE)
  ## last December's total assets, for the average-asset denominator
  december <- paste0(as.integer(substr(tag, 1, 4)) - 1, "Q4")
  assets_december <- NULL
  if (file.exists(zip_of(december))) {
    scratch <- tempfile(); dir.create(scratch)
    main_table <- unzip(zip_of(december), list = TRUE)$Name
    main_table <- main_table[grepl("^fs220\\.txt$", basename(main_table), ignore.case = TRUE)][1]
    unzip(zip_of(december), files = main_table, exdir = scratch, junkpaths = TRUE)
    assets_december <- read_text_file(file.path(scratch, basename(main_table)), latin1 = TRUE) |> clean_names() |>
      transmute(cu_number = as.integer(cu_number), assets_december = suppressWarnings(as.numeric(gsub(",", "", acct_010))))
    unlink(scratch, recursive = TRUE)
  }
  ## the join
  oce_q <- oce |> filter(qidx == label_to_index(tag))
  at <- match(oce_q$cu_number, public$cu_number)
  join_report <- rbind(join_report, data.frame(quarter = tag, oce_rows = nrow(oce_q), public_rows = nrow(public),
                                               matched = sum(!is.na(at)), accounts = ncol(public) - 1,
                                               december_assets = !is.null(assets_december)))
  oce_q  <- oce_q[!is.na(at), ]
  P      <- as.matrix(public[at[!is.na(at)], setdiff(names(public), "cu_number")])
  month  <- quarter_number(label_to_index(tag)) * 3
  denominators <- list()
  for (d in intersect(c("acct_010", "acct_018", "acct_025b", "acct_083"), colnames(P))) denominators[[d]] <- P[, d]
  if (!is.null(assets_december) && "acct_010" %in% colnames(P)) {
    december_assets <- assets_december$assets_december[match(oce_q$cu_number, assets_december$cu_number)]
    denominators[["average assets (010 now and last December)"]] <- (P[, "acct_010"] + december_assets) / 2
  }
  for (column in candidates) {
    x <- as.numeric(oce_q[[column]])
    if (sum(!is.na(x) & x != 0) < MIN_ROWS || length(unique(x[!is.na(x) & x != 0])) < 10) next     # too few values, or a coded column
    found <- data.frame()
    floor_gap <- if (median(abs(x[!is.na(x) & x != 0])) >= 100) 0.5 else 0.00501      # dollars: half a dollar; a small ratio: its rounding
    ## step 1: v = s x A, compared in the account's own units
    for (s in SCALES) {
      target <- x / s                                                        # the account value the recipe implies
      usable <- (!is.na(target) & target != 0) & !is.na(P)                   # credit unions x accounts
      gap    <- abs(P - target)                                              # every account at once, column by column
      rows   <- colSums(usable)
      found  <- rbind(found, data.frame(
        recipe       = if (s == 1) colnames(P) else paste(format(s, scientific = FALSE, drop0trailing = TRUE), "x", colnames(P)),
        account      = colnames(P),
        share_exact  = colSums(gap <= pmax(floor_gap, 1e-6 * abs(x)) / abs(s) & usable, na.rm = TRUE) / pmax(1, rows),
        share_close  = colSums(gap <= pmax(floor_gap, 0.005 * abs(x)) / abs(s) & usable, na.rm = TRUE) / pmax(1, rows),
        rows         = rows,
        recipe_total = colSums(P * s * usable, na.rm = TRUE)))
    }
    ## step 2: v = k x A / D x f, compared as ratios, only if step 1 found nothing at 99%
    if (max(found$share_close[found$rows >= MIN_ROWS], 0) < 0.99) {
      for (d in names(denominators)) {
        D <- denominators[[d]]
        per_unit <- P / D                                                    # every account over the denominator
        for (k in RATIO_K) {
          for (f in unique(c(1, 12 / month))) {
            usable <- (!is.na(x) & x != 0 & !is.na(D) & D > 0) & !is.na(per_unit)
            gap    <- abs(k * f * per_unit - x)
            rows   <- colSums(usable)
            one    <- data.frame(
              recipe       = paste0(if (k == 100) "100 x " else "", colnames(P), " / ", d, if (f != 1) paste0(" x 12/", month) else ""),
              account      = colnames(P),
              share_exact  = colSums(gap <= 0.00501 + 0.0005 * abs(x) & usable, na.rm = TRUE) / pmax(1, rows),
              share_close  = colSums(gap <= pmax(0.0051, 0.02 * abs(x)) & usable, na.rm = TRUE) / pmax(1, rows),
              rows         = rows,
              recipe_total = NA_real_)
            found <- rbind(found, one[one$account != d, ])                   # an account over itself is no recipe
          }
        }
      }
    }
    best <- found |> filter(rows >= MIN_ROWS) |> arrange(desc(share_exact), desc(share_close), desc(rows)) |> head(3)
    if (nrow(best) == 0) next
    recipes <- rbind(recipes, data.frame(column = column, oce_label = column_labels[[column]], quarter = tag, rank = seq_len(nrow(best)),
                                         recipe = best$recipe, account = best$account, share_exact = round(best$share_exact, 4),
                                         share_close = round(best$share_close, 4), rows_compared = best$rows,
                                         oce_total = sum(x[!is.na(x)]), recipe_total = best$recipe_total))
  }
  cat(sprintf("  %s: %d OCE rows matched to the public tables, %d accounts, %.0f s\n", tag, nrow(oce_q), ncol(P),
              as.numeric(difftime(Sys.time(), started, units = "secs"))))                        ## LOOK
}
recipes <- recipes |> left_join(account_names, by = "account")
look(join_report, "the join: OCE rows and public rows by cu_number")                               ## LOOK
look(recipes |> filter(rank == 1) |> select(column, quarter, recipe, share_exact, share_close, account_name) |> arrange(desc(share_exact)),
     "the best recipe for each OCE column (share_exact 99% and over: very likely the OCE's own)", n = 60)   ## LOOK
look(recipes |> filter(rank == 1) |> group_by(column) |> summarise(best_share = max(share_exact), .groups = "drop") |>
       count(found = cut(best_share, c(-Inf, 0.5, 0.9, 0.99, Inf), labels = c("under 50%", "50-90%", "90-99%", "99% and over"))),
     "how many OCE columns each search settled")                                                  ## LOOK

## P2.4  Write the files, and the privacy check -------------------------------------------------
write.csv(recipes,     file.path(RECIPE_DIR, "recipes.csv"),     row.names = FALSE)
write.csv(join_report, file.path(RECIPE_DIR, "join_report.csv"), row.names = FALSE)
writeLines(c(
  paste("OCE recipes -- written by P2_match_public_accounts.R on", format(Sys.time(), "%Y-%m-%d %H:%M"), "by", Sys.info()[["user"]]),
  paste("Panel file:", basename(PANEL_FILE), "| quarters:", paste(quarters_ready, collapse = ", ")),
  "AGGREGATES ONLY: recipes, shares of credit unions reproduced, and totals over all credit unions compared.",
  "",
  "recipes.csv      per OCE column and quarter, the best three recipes: rank, recipe, account and NCUA's name for it,",
  "                 share_exact and share_close (of the credit unions whose OCE value is not zero), rows_compared,",
  "                 oce_total (the OCE column summed) and recipe_total (the recipe summed; single accounts only)",
  "join_report.csv  per quarter: OCE rows, public rows, rows matched by cu_number, accounts, December assets found"),
  file.path(RECIPE_DIR, "README.txt"))
if (any(c("cu_number", "join_number", "cu_name") %in% c(names(recipes), names(join_report)))) stop("PRIVACY CHECK FAILED -- do not send the folder")
cat("  [ok] privacy check: recipes and shares only. Zip", RECIPE_DIR, "and send it.\n")
