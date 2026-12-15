## ============================================================================
## 08_census.R  (module M9)  --  Census ACS fields on the county table
## ============================================================================
## WHAT THIS SCRIPT MAKES
##   county, county_series   gain one column per row of census_registry.csv
##   ACS_PULLS               where each field came from and how many counties got a value
##
## HOW TO ADD A FIELD
##   Add ONE row to census_registry.csv: name (acs_...), label, table, numerator
##   (cells joined by +), denominator (cells joined by +, or empty for a level or
##   a median), scale (100 for a percent, 1 otherwise), year, added, used_by.
##   Nothing else changes. The codebook line is written from the row.
##
## WHERE THE NUMBERS COME FROM
##   1. the Census API, if CENSUS_API_KEY is set in .Renviron (never in code);
##   2. else the tables saved by hand from data.census.gov into data/raw/acs as
##      ACSDT5Y<year>.<table>-Data.csv -- one file per ACS table. A row whose
##      cells come from two tables (Version 2.0: the AIAN share, B02010 over
##      B01003) reads both files.
##
## VERSION 2.0 adds six rows: American Indian and Alaska Native residents
## (alone, and alone or in combination: tribal population), veterans and the
## civilian adults they are a share of.
##   A row that cannot be filled FAILS on its own line; the other rows go on.
## RUN      after 07_coverage.R, block by block.
## ============================================================================

start_script("08_census")
need(c("county", "county_series"), from = "02_counties")

## M9.1  Read the registry ---------------------------------------------------------------
block("M9.1", "The registry of ACS fields")
registry_file <- file.path(CODE_DIR, "census_registry.csv")
registry <- read_text_file(registry_file)
register_input(registry_file, "study file", how = "study file")
check(all(c("name", "label", "table", "numerator", "denominator", "scale", "year", "added") %in% names(registry)), "L1-CE-01",
      "census_registry.csv has every required column")
check(all(startsWith(registry$name, "acs_")), "L1-CE-02", "every registry name starts with acs_")
check(!any(duplicated(registry$name)), "L1-CE-03", "registry names are unique")
check(all(grepl("_pct$", registry$name) == (registry$scale == "100")), "L1-CE-04",
      "a name ends in _pct exactly when its scale is 100 (a percentage), and the other way round",
      paste(registry$name[grepl("_pct$", registry$name) != (registry$scale == "100")], collapse = ", "))
registry_shown <- registry |>
  mutate(kind = ifelse(is.na(denominator) | trimws(denominator) == "", "level or median (no denominator)", "ratio (numerator / denominator)")) |>
  select(name, table, year, scale, kind)
review("R08-01", paste("The registry: the", nrow(registry), "ACS fields this build adds to the county table"), registry_shown,
       "one line per field you expect (37 on 14 December 2026: Version 2.0 added the tribal and veteran rows); every name starts acs_; scale 100 exactly for the names ending _pct, and those are ratios; scale 1 for counts, dollars, years and the Gini index; every line the same 5-year ACS year (2024 = the 2020-2024 survey)", n = 60)
CENSUS_KEY_PRESENT <- Sys.getenv("CENSUS_API_KEY") != ""
cat("  Census API key present:", CENSUS_KEY_PRESENT, "(read from .Renviron; never typed into code)\n")   ## LOOK

## M9.2  Fetch and compute, one registry row at a time --------------------------------------
## WHAT: for each row, the cells it needs are fetched for every county, the
## ACS "missing" codes (large negative numbers) become empty, the formula is
## applied, and the result is kept by county. The folded Alaska row 02261 gets
## the ratio of the two successors' sums (a median stays empty there).
## CHECK: one line per field: where it came from, how many counties have a value.
block("M9.2", "Fetch and compute every field")
ACS_PULLS  <- data.frame()
acs_values <- data.frame(fips = county$fips)
for (i in seq_len(nrow(registry))) {
  this <- registry[i, ]
  numerators   <- trimws(strsplit(this$numerator, "+", fixed = TRUE)[[1]])
  denominators <- trimws(strsplit(ifelse(is.na(this$denominator), "", this$denominator), "+", fixed = TRUE)[[1]])
  denominators <- denominators[denominators != ""]
  cells <- unique(c(numerators, denominators))
  SCALE <- as.numeric(this$scale)
  pulled <- NULL
  how <- ""
  if (CENSUS_KEY_PRESENT) {
    api_url <- paste0("https://api.census.gov/data/", this$year, "/acs/acs5?get=", paste(cells, collapse = ","),
                      "&for=county:*&key=", Sys.getenv("CENSUS_API_KEY"))
    api_matrix <- tryCatch(jsonlite::fromJSON(api_url), error = function(e) NULL)
    if (!is.null(api_matrix) && is.matrix(api_matrix) && nrow(api_matrix) > 1) {
      pulled <- as.data.frame(api_matrix[-1, , drop = FALSE], stringsAsFactors = FALSE)
      names(pulled) <- api_matrix[1, ]
      pulled$fips <- paste0(pulled$state, pulled$county)
      how <- "Census API"
    }
  }
  if (is.null(pulled)) {
    tables_needed <- unique(sub("_.*$", "", cells))                                # "B02010_001E" -> "B02010": one saved file per ACS table
    csv_files <- file.path(ACS_DIR, paste0("ACSDT5Y", this$year, ".", tables_needed, "-Data.csv"))
    if (all(file.exists(csv_files))) {
      for (csv_file in csv_files) {
        one_table <- tryCatch(read_text_file(csv_file), error = function(e) NULL)
        if (is.null(one_table)) next
        one_table <- one_table[-1, ]                                               # the second line of the file holds labels
        one_table$fips <- sub("^.*US", "", one_table$GEO_ID)                       # "0500000US01001" -> "01001"
        one_table <- one_table[, c("fips", intersect(cells, names(one_table)))]
        register_input(csv_file, "https://data.census.gov", how = "saved by hand")
        pulled <- if (is.null(pulled)) one_table else merge(pulled, one_table, by = "fips", all = TRUE)
      }
      if (!is.null(pulled)) how <- "data.census.gov CSV"
    }
  }
  missing_cells <- if (is.null(pulled)) cells else setdiff(cells, names(pulled))
  if (length(missing_cells) > 0) {
    check(FALSE, sprintf("L1-CE-R%02d", i), paste0(this$name, ": no data -- ",
          if (is.null(pulled)) paste0("no API key / API refused, and not every file ", paste0("ACSDT5Y", this$year, ".", unique(sub("_.*$", "", cells)), "-Data.csv", collapse = ", "), " is in data/raw/acs")
          else paste("the source lacks", paste(missing_cells, collapse = ", "))))
    next
  }
  for (cell in cells) {
    numbers <- suppressWarnings(as.numeric(pulled[[cell]]))
    numbers[!is.na(numbers) & numbers < 0] <- NA                                    # ACS missing codes (-666666666, ...) -> empty
    pulled[[cell]] <- numbers
  }
  pulled$numerator_sum <- 0
  for (cell in numerators) pulled$numerator_sum <- pulled$numerator_sum + pulled[[cell]]
  pulled$denominator_value <- if (length(denominators) == 0) 1 else 0
  for (cell in denominators) pulled$denominator_value <- pulled$denominator_value + pulled[[cell]]
  pulled$value <- SCALE * pulled$numerator_sum / pulled$denominator_value
  pulled$value[!is.finite(pulled$value)] <- NA                                     # a zero denominator gives no value
  one_field <- pulled |> filter(nchar(fips) == 5) |> distinct(fips, .keep_all = TRUE) |> select(fips, numerator_sum, denominator_value, value)
  successor_rows <- one_field |> filter(fips %in% names(ALASKA_FOLD))
  folded_value <- if (nrow(successor_rows) == 2 && length(denominators) > 0) SCALE * sum(successor_rows$numerator_sum) / sum(successor_rows$denominator_value) else NA_real_
  if (!"02261" %in% one_field$fips) one_field <- bind_rows(one_field, data.frame(fips = "02261", value = folded_value))
  one_field <- one_field |> select(fips, value)
  names(one_field)[2] <- this$name
  acs_values <- left_join(acs_values, one_field, by = "fips")
  ACS_PULLS <- rbind(ACS_PULLS, data.frame(name = this$name, year = this$year, table = this$table, how = how,
                                           counties_with_value = sum(!is.na(acs_values[[this$name]]))))
}
review("R08-02", "Where each ACS field came from, and how many counties got a value", ACS_PULLS,
       paste("every field from the same source (all 'Census API' or all 'data.census.gov CSV');",
             "counties_with_value: 3,145 for a ratio (the 3,144 counties of the 50 states + DC and the folded Alaska row 02261) and 3,144 for a count, a median or the Gini (02261 gets no median or count),",
             "plus Puerto Rico's 78 municipios when the source carries them (the API does; a CSV saved for the United States may not);",
             "a few lower where the Census suppresses a tiny county's median; a line far below the others means a wrong cell or table"), n = 60)

## M9.3  Attach to the county table -------------------------------------------------------------
block("M9.3", "Attach to county and county_series")
county <- county |> select(-any_of(registry$name)) |> left_join(acs_values, by = "fips") |> arrange(fips)
county_series <- county |> filter(fips == fips_series)
cat("  county now has", ncol(county), "columns;", sum(registry$name %in% names(county)), "of them from the ACS registry\n")   ## LOOK

## M9.4  CHECKS --------------------------------------------------------------------------------
block("M9.4", "Checks on the ACS fields")
check(all(registry$name %in% names(county)), "L2-CE-01", "every registry row became a column on county",
      paste(setdiff(registry$name, names(county)), collapse = ", "))
real_counties <- county |> filter(is_state_or_dc, !is_folded)
coverage <- data.frame(name = intersect(registry$name, names(county)))
coverage$pct_counties_with_value <- vapply(coverage$name, function(column) round(100 * mean(!is.na(real_counties[[column]])), 2), numeric(1))
review("R08-03", "Share of the 50 states + DC counties with a value, every ACS field (%)", coverage |> arrange(pct_counties_with_value),
       "100 on almost every line; a median a little below 100 is a suppressed tiny county (R08-07 lists them); anything under 99 WARNs (L3-CE-01)", n = 60)
check(all(coverage$pct_counties_with_value > 99), "L3-CE-01", "every ACS field covers over 99% of counties (medians can be suppressed in tiny counties)",
      min(coverage$pct_counties_with_value), "> 99", soft = TRUE)
out_of_range <- character()
for (column in intersect(registry$name[registry$scale == "100"], names(county))) {
  if (any(real_counties[[column]] < 0 | real_counties[[column]] > 100, na.rm = TRUE)) out_of_range <- c(out_of_range, column)
}
check(length(out_of_range) == 0, "L3-CE-02", "every percentage field lies between 0 and 100", paste(out_of_range, collapse = ","))
if ("acs_population" %in% names(county)) {
  close_to_pep <- with(real_counties, abs(acs_population / pop2024 - 1) < 0.10)
  check(mean(close_to_pep, na.rm = TRUE) > 0.95, "L4-CE-01", "ACS population within 10% of the 2024 population estimate for 95% of counties (%)",
        round(100 * mean(close_to_pep, na.rm = TRUE), 1), "> 95", soft = TRUE)
  population_gaps <- real_counties |>
    filter(!is.na(acs_population), !is.na(pop2024), abs(acs_population / pop2024 - 1) >= 0.10) |>
    transmute(fips, county_name, state, rural24, acs_population, pop2024, pct_apart = round(100 * (acs_population / pop2024 - 1), 1)) |>
    arrange(desc(abs(pct_apart)))
  review("R08-04", "Counties where the ACS population and the 2024 population estimate are 10% or more apart",
         population_gaps,
         paste0("a short list of small or fast-changing counties (an oil or gas boom, a disaster, a new prison or college); no large county; the national totals: ACS ",
                fmt(sum(real_counties$acs_population, na.rm = TRUE)), " vs the 2024 estimate ", fmt(sum(real_counties$pop2024, na.rm = TRUE)),
                " -- the ACS a little lower, because the 5-year survey is the average of 2020-2024"), n = 40)
}

## M9.5  REVIEW: the distribution of every field, and the rural / other contrast -------------------
## WHAT: the summary statistics of every ACS field over the counties of the 50
## states + DC, then the median of each field in rural and in other counties.
## CHECK: the numbers make sense for US counties. These are the facts the
## report's county comparisons rest on.
block("M9.5", "Review the ACS fields: distributions and rural vs other")
acs_fields <- intersect(registry$name, names(county))
review("R08-05", "Every ACS field over the counties of the 50 states + DC (numbers_summary)",
       numbers_summary(real_counties, acs_fields),
       "rows = the counties of the 50 states + DC on every line; negative = 0 everywhere (the ACS missing codes became empty); the _pct fields between 0 and 100; median age mostly in the 30s to 50s; acs_gini between about 0.3 and 0.7; the population total close to the 2024 estimate (R08-04); empty = the counts of R08-07", n = 40)
rural_contrast <- data.frame(field = acs_fields)
rural_contrast$rural_median <- vapply(acs_fields, function(column) median(real_counties[[column]][real_counties$rural24 == 1], na.rm = TRUE), numeric(1))
rural_contrast$other_median <- vapply(acs_fields, function(column) median(real_counties[[column]][real_counties$rural24 == 0], na.rm = TRUE), numeric(1))
rural_contrast$rural_higher <- ifelse(rural_contrast$rural_median > rural_contrast$other_median, "yes", "no")
review("R08-06", "Median of each ACS field: rural counties vs other counties (50 states + DC)", rural_contrast,
       "rural counties should show: smaller population and fewer housing units; OLDER (median age, 65+ higher; 18-34 lower); LOWER broadband, computers, income, home value, rent, bachelor's degrees, work from home; HIGHER no-internet, poverty, SNAP, disability, no high-school diploma, mobile homes, vacant units, owner-occupied, agriculture and mining jobs. A field that goes the other way deserves a look at its cells", n = 40)
fields_missing <- data.frame()
for (column in acs_fields) {
  lacking <- real_counties |> filter(is.na(.data[[column]]))
  if (nrow(lacking) > 0) fields_missing <- rbind(fields_missing, data.frame(field = column, fips = lacking$fips, county_name = lacking$county_name,
                                                                         state = lacking$state, pop2024 = lacking$pop2024))
}
review("R08-07", "Counties of the 50 states + DC with NO value, field by field",
       if (nrow(fields_missing) == 0) data.frame(note = "every county has a value in every field") else fields_missing,
       "only very small counties (for example Kalawao HI, Loving TX, a few Alaska boroughs), mostly in the medians; no county with more than a few thousand residents; if a large county is listed, the wrong file or a renamed cell was read", n = 40)

## M9.6  Describe every column (from the registry) ---------------------------------------------
block("M9.6", "Codebook lines")
for (i in seq_len(nrow(registry))) {
  this <- registry[i, ]
  formula_text <- if (!is.na(this$denominator) && trimws(this$denominator) != "") paste0(this$scale, " x (", this$numerator, ") / (", this$denominator, ")") else this$numerator
  describe_field("county", this$name, paste0(this$label, " = ", formula_text),
                 paste0("Census ACS 5-year ", this$year, ", table ", this$table, " (added ", this$added,
                        if ("used_by" %in% names(registry)) paste0("; used by ", this$used_by) else "", ")"), "M9")
}

finish_script(c("county", "county_series", "ACS_PULLS"))
cat("\nNext: 09_exits.R\n")
