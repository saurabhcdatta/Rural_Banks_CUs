## 1. rows 03 dropped because the headquarters county is unknown
look(DROPPED |> count(why, sort = TRUE), "why rows were dropped", n = 30)                          ## LOOK
look(DROPPED |> filter(qidx == max(qidx)) |> select(cu_number, fips, state, city, assets_tot, why),
     "dropped at 2026Q1 -- the 3 missing?")                                                         ## LOOK
## 2. do those rows account for every year-end gap?
look(year_end |> filter(!is.na(v1)) |> left_join(DROPPED |> count(qidx, name = "dropped"), by = "qidx") |>
       mutate(quarter = quarter_label(qidx), gap = v1 - credit_unions, dropped = coalesce(dropped, 0L)) |>
       select(quarter, credit_unions, v1, gap, dropped), "want gap = dropped in every row", n = 30)  ## LOOK
## 3. rural credit unions around 2020: every size and $1m or more
look(rural_series |> select(quarter, rural_all, rural_est), "rural around 2020")                   ## LOOK
## 4. the MBL-cap field, year by year
look(cr |> group_by(year) |> summarise(pct_filled = round(100 * mean(!is.na(lns_mbl_part723)), 1)), "MBL field", n = 30)   ## LOOK