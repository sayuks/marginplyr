# A summary that reads a grouping key outside an aggregate (#1930). The native
# adapter's one `GROUP BY GROUPING SETS` select list gives such a read the
# group's key where the set holds it and NULL where it omits it, and the
# portable `UNION ALL` adapter is brought to that.
# `.duplicates = "keep"` with `.id` selects the portable adapter on DuckDB, so
# the native rows are the reference and the portable rows are what is asserted.

key_read_input <- function() {
  data.frame(
    k = c("p", "q", "p", "q", "p"),
    d = c(10L, 9L, NA, 9L, 2L),
    g = c("a", "b", "a", NA, "b"),
    v = c(1L, 2L, 4L, 8L, 16L)
  )
}

# The native rows of a call and the portable rows of the same call. Dropping a
# duplicate set and keeping one differ only in the adapter, because the plan
# holds no duplicate set. The first formal is `.source` because a summary named
# `s` would otherwise partially match `source`.
key_read_rows <- function(.source,
                          ...,
                          .by = NULL,
                          .grouping) {
  summaries <- rlang::enquos(...)
  by <- rlang::enquo(.by)
  grouping <- rlang::enquo(.grouping)
  run <- function(...) {
    summarize_with_margins(
      .source, !!!summaries, .by = !!by, .grouping = !!grouping,
      .id = "sid", ...
    )
  }
  list(
    native = collected_row_bag(run()),
    portable = collected_row_bag(run(.duplicates = "keep"))
  )
}

expect_key_reads_agree <- function(.source,
                                   ...,
                                   .by = NULL,
                                   .grouping) {
  rows <- key_read_rows(
    .source, ...,
    .by = !!rlang::enquo(.by), .grouping = !!rlang::enquo(.grouping)
  )
  expect_identical(rows$portable, rows$native)
  invisible(rows)
}

test_that("a fixed key read outside an aggregate agrees on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  rows <- expect_key_reads_agree(
    source, s = sum(v, na.rm = TRUE), x = paste0(k, "!"),
    .by = k, .grouping = rollup(g)
  )
  expect_identical(rows$portable$x, paste0(rows$portable$k, "!"))
  # Beside a helper, which is what switches this call to the portable adapter
  # without any option.
  helper <- summarize_with_margins(
    source, s = sum(v, na.rm = TRUE), x = paste0(k, "!"),
    h = sum(grouping_bit(g) * v, na.rm = TRUE),
    .by = k, .grouping = rollup(g)
  )
  expect_identical(collected_row_bag(helper)$x, rows$portable$x)
})

test_that("an omitted dimension reads as NA outside an aggregate on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  rows <- expect_key_reads_agree(
    source, s = sum(v, na.rm = TRUE), x = d * 2L, .grouping = rollup(d, g)
  )
  expect_identical(rows$portable$x[rows$portable$d %in% "Total"], NA_integer_)
  by_g <- expect_key_reads_agree(
    source, s = sum(v, na.rm = TRUE), x = g, .grouping = rollup(d, g)
  )$portable
  expect_identical(unique(by_g$x[by_g$g %in% "Total"]), NA_character_)
  expect_key_reads_agree(
    source, s = sum(v, na.rm = TRUE), x = sum(v, na.rm = TRUE) + d,
    .grouping = rollup(d, g)
  )
})

test_that("a read in a translated aggregate keeps the source on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  rows <- expect_key_reads_agree(
    source, s = sum(v * d, na.rm = TRUE), .grouping = rollup(d, g)
  )
  # Every branch of the portable query sums the source column.
  sql <- as.character(dbplyr::sql_render(summarize_with_margins(
    source, s = sum(v * d, na.rm = TRUE), .grouping = rollup(d, g),
    .id = "sid", .duplicates = "keep"
  )))
  expect_false(grepl('SUM(v * "..marginplyr_key', sql, fixed = TRUE))
  expect_length(gregexpr("SUM(v * d) AS s", sql, fixed = TRUE)[[1]], 3L)
  # The Grand total sums the source rows, whichever set a row stands for.
  expect_equal(
    as.numeric(rows$portable$s[rows$portable$d %in% "Total"]),
    sum(key_read_input()$v * key_read_input()$d, na.rm = TRUE)
  )
})

test_that("a held key read in an untranslated call agrees on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  # Neither `gcd()` nor `bit_or()` is in DuckDB's translation, so each reaches
  # the database as written, over the private copy of `d`.
  rows <- expect_key_reads_agree(
    source, s = sum(v, na.rm = TRUE), x = gcd(d, 4L), y = bit_or(d),
    .by = d, .grouping = rollup(g)
  )
  d <- rows$portable$d
  expect_equal(
    as.integer(rows$portable$x),
    unname(c(`2` = 2L, `9` = 1L, `10` = 2L)[as.character(d)])
  )
  expect_equal(as.integer(rows$portable$y), d)
})

test_that("a single set reads its grouped columns on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  result <- collected_row_bag(summarize_with_margins(
    source, s = sum(v, na.rm = TRUE), x = d * 2L,
    .grouping = grouping_set(c(d, g)), .id = "sid", .duplicates = "keep"
  ))
  expect_identical(result$x, as.integer(result$d) * 2L)
})

# `case_when()` and `case_match()` are translated, so a read of a key in one of
# their arms or in `.x` follows the same two rules as any other translated call.
# The Grand total's `d` is omitted, so its read is NULL and every arm misses.
test_that("a key read in case_when() and case_match() agrees on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  when <- expect_key_reads_agree(
    source, s = sum(v, na.rm = TRUE),
    x = dplyr::case_when(d > 5L ~ "big", .default = "small"),
    .grouping = rollup(d, g)
  )$portable
  expect_identical(unique(when$x[when$d %in% "Total"]), "small")
  expect_identical(when$x[when$d %in% "10" & when$g %in% "a"], "big")
  match <- expect_key_reads_agree(
    source, s = sum(v, na.rm = TRUE),
    x = dplyr::case_match(d, 9L ~ "nine", .default = "other"),
    .grouping = rollup(d, g)
  )$portable
  expect_identical(unique(match$x[match$d %in% "Total"]), "other")
  expect_identical(match$x[match$d %in% "9" & match$g %in% "b"], "nine")
  named <- expect_key_reads_agree(
    source, s = sum(v, na.rm = TRUE),
    x = dplyr::case_match(.x = d, 9L ~ "nine", .default = "other"),
    .grouping = rollup(d, g)
  )$portable
  expect_identical(named, match)
})

# dbplyr's translation of `case_match()` refuses a constant subject, so a key
# read in an arm must not make the portable adapter accept what the native
# adapter refuses.
test_that("a constant case_match() subject is refused alike by both adapters", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  for (duplicates in c("drop", "keep")) {
    expect_error(
      collected_row_bag(summarize_with_margins(
        source, s = sum(v, na.rm = TRUE),
        x = dplyr::case_match(9L, d ~ "x", .default = "y"),
        .grouping = rollup(d, g), .id = "sid", .duplicates = duplicates
      )),
      "must be a variable or function call"
    )
  }
})

# dbplyr refuses a `case_match()` arm that is not a two-sided formula. The
# portable adapter rewrites the key read in such an arm whole, which must not
# make it accept the call.
test_that("a case_match() arm that is not a formula is refused alike", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  for (duplicates in c("drop", "keep")) {
    expect_error(
      collected_row_bag(summarize_with_margins(
        source, s = sum(v, na.rm = TRUE),
        x = dplyr::case_match(d, 9L, .default = "y"),
        .grouping = rollup(d, g), .id = "sid", .duplicates = duplicates
      )),
      "subscript out of bounds",
      info = duplicates
    )
  }
})

# A call with no name to look up, such as one whose head is itself a call, is
# a spelling the dialect does not translate. dbplyr evaluates a call such as
# `lst$f(d)` in R, so it never reaches a select list, and the rewrite is asked
# directly.
test_that("a call with no name reads an omitted key as the source column", {
  select <- tibble::tibble(name = "x", expr = list(quote(f()(d))))
  read <- function(grouping_set) {
    resolve_sql_key_reads(
      select, key_names = c(d = "key_d"), grouping_set = grouping_set,
      prototypes = list(), con = dbplyr::simulate_postgres()
    )$expr[[1L]]
  }
  expect_identical(read("d"), quote(f()(key_d)))
  expect_identical(read(character()), quote(f()(d)))
})

test_that("a constant case_match() subject is refused on SQLite", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  expect_error(
    collected_row_bag(summarize_with_margins(
      source, s = sum(v, na.rm = TRUE),
      x = dplyr::case_match("a", g ~ "x", .default = "y"),
      .grouping = rollup(d, g), .id = "sid"
    )),
    "must be a variable or function call"
  )
})

test_that("SQLite case_when() and case_match() read a key by the NULL rule", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  when <- collected_row_bag(summarize_with_margins(
    source, s = sum(v, na.rm = TRUE),
    x = dplyr::case_when(d > 5L ~ "big", .default = "small"),
    .grouping = rollup(d, g), .id = "sid"
  ))
  # SQLite would answer an arbitrary row's `d` for the omitted dimension, which
  # is "big" for the Grand total's first row.
  expect_identical(unique(when$x[when$d %in% "Total"]), "small")
  match <- collected_row_bag(summarize_with_margins(
    source, s = sum(v, na.rm = TRUE),
    x = dplyr::case_match(d, 9L ~ "nine", .default = "other"),
    .grouping = rollup(d, g), .id = "sid"
  ))
  expect_identical(unique(match$x[match$d %in% "Total"]), "other")
  expect_identical(match$x[match$d %in% "9" & match$g %in% "b"], "nine")
  # A call that evaluates at SQLite when the key is the only dimension.
  year <- dplyr::copy_to(con, data.frame(
    year = c(2020L, 2021L, 2020L, 2021L), revenue = c(1, 2, 3, 4)
  ), "years")
  late <- collected_row_bag(summarize_with_margins(
    year, s = sum(revenue),
    x = dplyr::case_match(year, 2021L ~ "late", .default = "early"),
    .grouping = rollup(year)
  ))
  expect_identical(
    late$x[order(late$year)], c("early", "late", "early")
  )
})

test_that("SQLite reads a key as the native adapters do", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  fixed <- collected_row_bag(summarize_with_margins(
    source, s = sum(v, na.rm = TRUE), x = paste0(k, "!"),
    h = sum(grouping_bit(g) * v, na.rm = TRUE),
    .by = k, .grouping = rollup(g), .id = "sid"
  ))
  expect_identical(fixed$x, paste0(fixed$k, "!"))

  omitted <- collected_row_bag(summarize_with_margins(
    source, s = sum(v, na.rm = TRUE), x = d * 2L, y = g,
    .grouping = rollup(d, g), .id = "sid"
  ))
  # SQLite returns an arbitrary row's value for an ungrouped column, so only
  # the set that omits `d` decides what the Grand total's `x` is.
  expect_identical(omitted$x[omitted$d %in% "Total"], NA_integer_)
  expect_identical(unique(omitted$y[omitted$g %in% "Total"]), NA_character_)
  expect_identical(
    omitted$x[omitted$g %in% "a" & omitted$d %in% "10"], 20L
  )
})

test_that("the portable adapter's key read renders the held key or NULL", {
  source <- dbplyr::lazy_frame(
    k = "p", d = 1L, g = "a", v = 1, con = dbplyr::simulate_postgres()
  )
  query <- summarize_with_margins(
    source, s = sum(v, na.rm = TRUE), x = d * 2L, y = sum(v * d, na.rm = TRUE),
    .grouping = rollup(d), .id = "sid", .duplicates = "keep"
  )
  sql <- as.character(dbplyr::sql_render(query))
  # The set holding `d` reads the grouped copy and the set omitting it a typed
  # NULL; the aggregate reads the source column in both.
  expect_match(sql, '"..marginplyr_key_1" * 2 AS "x"', fixed = TRUE)
  expect_match(sql, '"..marginplyr_type") * 2 AS "x"', fixed = TRUE)
  expect_length(gregexpr('SUM("v" * "d") AS "y"', sql, fixed = TRUE)[[1]], 2L)
  expect_false(grepl('SUM("v" * "..marginplyr_key', sql, fixed = TRUE))
  expect_false(grepl('"d" * 2', sql, fixed = TRUE))
})

# DuckDB cannot resolve a date-part function over an untyped NULL, so an
# omitted Date or timestamp dimension read inside one needs a typed missing
# value.
test_that("a date-part read of an omitted Date or POSIXct key agrees", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  input <- data.frame(
    dt = as.Date(c("2020-03-01", "2021-07-04", "2020-03-01")),
    ts = as.POSIXct(
      c("2020-03-01 10:00:00", "2021-07-04 11:00:00", "2020-03-01 12:00:00"),
      tz = "UTC"
    ),
    g = c("a", "b", "a"),
    v = c(1, 2, 4)
  )
  source <- dplyr::copy_to(con, input, "date_key_reads")

  year <- expect_key_reads_agree(
    source, s = sum(v), x = year(dt), .grouping = rollup(dt, g)
  )$portable
  expect_identical(
    as.integer(year$x[year$dt %in% "2021-07-04" & year$g %in% "b"]), 2021L
  )
  expect_true(all(is.na(year$x[year$dt %in% "Total"])))
  expect_key_reads_agree(
    source, s = sum(v), x = month(dt), .grouping = rollup(dt, g)
  )
  expect_key_reads_agree(
    source, s = sum(v), x = year(ts), .grouping = rollup(ts, g)
  )
  # A helper summary reaches the portable adapter without any option.
  helper <- summarize_with_margins(
    source, s = sum(v), x = year(dt), h = sum(grouping_bit(g) * v),
    .grouping = rollup(dt, g)
  )
  expect_s3_class(collected_row_bag(helper), "data.frame")
})

test_that("a scalar read of an omitted integer key keeps its type on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  rows <- expect_key_reads_agree(
    source, s = sum(v, na.rm = TRUE), x = abs(d), .grouping = rollup(d, g)
  )$portable
  expect_type(rows$x, "integer")
})

# An omitted dimension is read as the NULL of the key's own DuckDB type, so
# the type a scalar call sees is the source column's and not one an R class
# stands for. These keys sit in types the R class does not determine.
duckdb_typed_key_source <- function(con) {
  DBI::dbExecute(con, paste(
    "CREATE TABLE typed_key_reads (price DECIMAL(10,2), ts TIMESTAMP_S,",
    "tt TIMETZ, iv INTERVAL, g VARCHAR, v INTEGER)"
  ))
  DBI::dbExecute(con, paste(
    "INSERT INTO typed_key_reads VALUES",
    "(1.50, '2020-01-01 00:00:01', '10:30:00+00', INTERVAL 40 DAY, 'a', 1),",
    "(2.25, '2021-01-01 00:00:02', '11:45:00+00', INTERVAL 70 DAY, 'b', 2)"
  ))
  dplyr::tbl(con, "typed_key_reads")
}

test_that("a filled omitted DECIMAL key keeps its scale on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- duckdb_typed_key_source(con)

  rows <- expect_key_reads_agree(
    source, s = sum(v), x = paste0(coalesce(price, 0), " EUR"),
    .grouping = rollup(price, g)
  )$portable
  expect_identical(unique(rows$x[rows$price %in% "Total"]), "0.00 EUR")
})

test_that("a filled omitted TIMESTAMP_S key keeps its precision on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- duckdb_typed_key_source(con)

  rows <- expect_key_reads_agree(
    source, s = sum(v), x = coalesce(ts, "2000-01-01 00:00:00.123456"),
    .grouping = rollup(ts, g)
  )$portable
  # A TIMESTAMP_S value has no fraction, and the fill is truncated to it.
  expect_identical(
    format(unique(rows$x[rows$ts %in% "Total"]), "%OS6"), "00.000000"
  )
})

test_that("a date-part read of an omitted TIMETZ key binds on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- duckdb_typed_key_source(con)

  rows <- expect_key_reads_agree(
    source, s = sum(v), x = hour(tt), .grouping = rollup(tt, g)
  )$portable
  expect_true(all(is.na(rows$x[rows$tt %in% "Total"])))
})

# The duckdb package's translations of `add_days()`, `add_years()`,
# `get_year()`, `get_month()` and `get_day()` splice their argument into the SQL
# unquoted, so a read of the private copy `..marginplyr_key_N` has to arrive
# already quoted.
test_that("a held key read through an unquoting DuckDB translation agrees", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  input <- data.frame(
    dt = as.Date(c("2020-03-01", "2021-07-04", "2020-03-01")),
    g = c("a", "b", "a"),
    v = c(1, 2, 4)
  )
  source <- dplyr::copy_to(con, input, "unquoted_key_reads")

  days <- expect_key_reads_agree(
    source, s = sum(v), x = add_days(dt, 1L), .by = dt, .grouping = rollup(g)
  )$portable
  expect_identical(
    as.character(days$x[days$dt %in% as.Date("2021-07-04")][[1L]]),
    "2021-07-05"
  )
  expect_key_reads_agree(
    source, s = sum(v), x = get_year(dt), .grouping = rollup(dt, g)
  )
  helper <- summarize_with_margins(
    source, s = sum(v), x = add_years(dt, 1L), h = sum(grouping_bit(g) * v),
    .by = dt, .grouping = rollup(g)
  )
  expect_s3_class(collected_row_bag(helper), "data.frame")
})

# dbplyr renders `x %in% k` as `x IN k` only when `k` is an identifier and as a
# parenthesised value list otherwise. DuckDB reads `'p' IN k` as `contains(k,
# 'p')` for a VARCHAR, LIST or MAP column and `'p' IN ('...')` as an equality,
# so a key read that is not an identifier changes the answer.
test_that("a VARCHAR key on the right of %in% is read as a column on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  input <- data.frame(
    k = c("pq", "p", "pq"), g = c("a", "b", "b"), v = c(1L, 2L, 4L)
  )
  source <- dplyr::copy_to(con, input, "in_key_reads")

  held <- expect_key_reads_agree(
    source, s = sum(v), x = "p" %in% k, .by = k, .grouping = rollup(g)
  )$portable
  # `'p' IN 'pq'` is a substring test, so the key `pq` contains it.
  expect_true(all(held$x[held$k %in% "pq"]))
  expect_key_reads_agree(
    source, s = sum(v), x = "p" %notin% k, .by = k, .grouping = rollup(g)
  )
  omitted <- expect_key_reads_agree(
    source, s = sum(v), x = "p" %in% k, .grouping = rollup(g, k)
  )$portable
  expect_true(all(omitted$x[omitted$k %in% "pq"]))
  expect_true(all(is.na(omitted$x[omitted$k %in% "Total"])))
  expect_key_reads_agree(
    source, s = sum(v), x = !("p" %in% k), .grouping = rollup(g, k)
  )
})

test_that("a LIST or MAP key on the right of %in% is read as a column", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, paste(
    "CREATE TABLE nested_key_reads",
    "(l INTEGER[], m MAP(VARCHAR, INTEGER), g VARCHAR, v INTEGER)"
  ))
  DBI::dbExecute(con, paste(
    "INSERT INTO nested_key_reads VALUES",
    "([9, 1], MAP {'p': 1}, 'a', 1), ([2], MAP {'q': 2}, 'b', 2)"
  ))
  source <- dplyr::tbl(con, "nested_key_reads")

  # The grouping holds `l` in some sets and omits it in others.
  lists <- expect_key_reads_agree(
    source, s = sum(v), x = 9L %in% l, .grouping = rollup(g, l)
  )$portable
  expect_true(any(lists$x %in% TRUE))
  expect_key_reads_agree(
    source, s = sum(v), x = 9L %notin% l, .grouping = rollup(g, l)
  )
  maps <- expect_key_reads_agree(
    source, s = sum(v), x = "p" %in% m, .grouping = rollup(g, m)
  )$portable
  expect_true(any(maps$x %in% TRUE))
})

# dbplyr reads the name after `$` as a field, whatever columns share its
# spelling, so a STRUCT key's field called like a grouping column stays a field.
test_that("a STRUCT field named like a grouping column is not a key read", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, paste(
    "CREATE TABLE struct_key_reads",
    "(k STRUCT(g INTEGER, b VARCHAR), g VARCHAR, v INTEGER)"
  ))
  DBI::dbExecute(con, paste(
    "INSERT INTO struct_key_reads VALUES",
    "({'g': 1, 'b': 'x'}, 'a', 1), ({'g': 1, 'b': 'x'}, 'b', 2),",
    "({'g': 3, 'b': 'y'}, 'b', 4)"
  ))
  source <- dplyr::tbl(con, "struct_key_reads")

  # A STRUCT key collects as a data frame, which a row bag cannot order, so the
  # rows compared leave it out.
  rows <- function(duplicates, .by = NULL, .grouping) {
    result <- dplyr::collect(summarize_with_margins(
      source, s = sum(v), x = k$g, y = k$b, .by = {{ .by }},
      .grouping = {{ .grouping }}, .margin_label = NULL, .id = "sid",
      .duplicates = duplicates
    ))
    result <- as.data.frame(result[setdiff(names(result), "k")])
    result <- result[do.call(order, unname(as.list(result))), ]
    rownames(result) <- NULL
    result
  }
  held <- list(
    native = rows("drop", .by = k, .grouping = rollup(g)),
    portable = rows("keep", .by = k, .grouping = rollup(g))
  )
  expect_identical(held$portable, held$native)
  expect_true(any(held$portable$x %in% 3L))
  omitted <- list(
    native = rows("drop", .grouping = rollup(g, k)),
    portable = rows("keep", .grouping = rollup(g, k))
  )
  expect_identical(omitted$portable, omitted$native)
  expect_true(anyNA(omitted$portable$x))
  expect_true(any(omitted$portable$x %in% 3L))
})

# A grouping column under `c()` is no read of the column, whichever way
# `dbplyr_evaluates_c()` says dbplyr takes it: the caller's spelling, or a
# variable of the caller's that the test binds to the same text. Under
# `remote()` it is the caller's spelling on either release.
test_that("a grouping column under c() is the caller's text on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  input <- data.frame(
    k = c("pq", "p", "pq"), g = c("a", "b", "b"), v = c(1L, 2L, 4L)
  )
  source <- dplyr::copy_to(con, input, "c_key_reads")
  if (dbplyr_evaluates_c()) k <- "k"

  held <- expect_key_reads_agree(
    source, s = sum(v), x = c(k), y = "k" %in% c(k, "x"), r = remote(c(k)),
    .by = k, .grouping = rollup(g)
  )$portable
  expect_true(all(held$x == "k"))
  expect_true(all(held$y))
  expect_true(all(held$r == "k"))
  omitted <- expect_key_reads_agree(
    source, s = sum(v), x = c(k), y = "k" %in% c(k, "x"), r = remote(c(k)),
    .grouping = rollup(g, k)
  )$portable
  expect_true(all(omitted$x == "k"))
  expect_true(all(omitted$y))
  expect_true(all(omitted$r == "k"))
})

test_that("a grouping column under c() renders as text on PostgreSQL", {
  source <- dbplyr::lazy_frame(
    k = "p", g = "a", v = 1, con = dbplyr::simulate_postgres()
  )
  if (dbplyr_evaluates_c()) k <- "k"
  for (query in list(
    summarize_with_margins(
      source, s = sum(v), x = c(k), .by = k, .grouping = rollup(g),
      .id = "sid", .duplicates = "keep"
    ),
    summarize_with_margins(
      source, s = sum(v), x = c(k), .grouping = rollup(g, k),
      .id = "sid", .duplicates = "keep"
    )
  )) {
    sql <- as.character(dbplyr::sql_render(query))
    reads <- function(pattern) lengths(gregexpr(pattern, sql, fixed = TRUE))
    expect_gt(reads('AS "x"'), 1L)
    expect_identical(reads("'k' AS \"x\""), reads('AS "x"'))
  }
})

# An arm's right side is a value, and so is each argument of a `c()` on its
# left side where `dbplyr_evaluates_c()` is false or the `c()` is under
# `remote()`, so a grouping column in either is a read like any other.
# Otherwise such a `c()` reads a variable the test binds as `k`, and no column.
arm_key_input <- function() {
  data.frame(
    k = c("a", "p", "b", "q"), g = c("a", "b", "b", NA), v = c(1L, 2L, 4L, 8L)
  )
}

# What each arm shape gives for the group a row stands for: 1 where the held
# `g` is the held `k`, else the default. A row that omits either is not a
# match, whichever label it displays. `w` reads `k` on the right side of the
# arm for `g == "b"`: the held `k`, NA where `k` is omitted, else "z".
# `local_k`, when given, is the bound `k` that the `c()` arms `x` and `y` match
# instead; `u`, under `remote()`, matches the held `k` either way.
expect_arm_reads <- function(rows, held_k, local_k = NULL) {
  matched <- !is.na(rows$g) & rows$g != "Total" & rows$g == rows$k
  if (!held_k) matched <- matched & rows$k != "Total"
  for (column in intersect(c("x", "y", "z", "u"), names(rows))) {
    expected <- if (is.null(local_k) || column %in% c("z", "u")) {
      matched
    } else {
      rows$g %in% local_k
    }
    expect_identical(as.integer(rows[[column]]), as.integer(expected))
  }
  read <- if (held_k) rows$k else ifelse(rows$k == "Total", NA, rows$k)
  expect_identical(rows$w, ifelse(rows$g %in% "b", read, "z"))
}

test_that("a case_match() arm's column on either side is a read on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, arm_key_input(), "arm_key_reads")
  local_k <- if (dbplyr_evaluates_c()) "b"
  if (!is.null(local_k)) k <- local_k

  bare <- expect_key_reads_agree(
    source, s = sum(v), x = dplyr::case_match(g, k ~ 1L, .default = 0L),
    w = dplyr::case_match(g, "b" ~ k, .default = "z"),
    .by = k, .grouping = rollup(g)
  )$portable
  expect_arm_reads(bare, held_k = TRUE)
  held <- expect_key_reads_agree(
    source, s = sum(v), x = dplyr::case_match(g, c(k) ~ 1L, .default = 0L),
    y = dplyr::case_match(g, c("z", k) ~ 1L, .default = 0L),
    u = dplyr::case_match(g, remote(c(k)) ~ 1L, .default = 0L),
    w = dplyr::case_match(g, "b" ~ k, .default = "z"),
    .by = k, .grouping = rollup(g)
  )$portable
  expect_arm_reads(held, held_k = TRUE, local_k = local_k)
  omitted <- expect_key_reads_agree(
    source, s = sum(v), x = dplyr::case_match(g, c(k) ~ 1L, .default = 0L),
    y = dplyr::case_match(g, c("z", k) ~ 1L, .default = 0L),
    u = dplyr::case_match(g, remote(c(k)) ~ 1L, .default = 0L),
    w = dplyr::case_match(g, "b" ~ k, .default = "z"),
    .grouping = rollup(g, k)
  )$portable
  expect_arm_reads(omitted, held_k = FALSE, local_k = local_k)
})

test_that("a case_match() arm's column on either side is a read on SQLite", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(con, arm_key_input(), "arm_key_reads")
  local_k <- if (dbplyr_evaluates_c()) "b"
  if (!is.null(local_k)) k <- local_k

  rows <- function(..., .by = NULL, .grouping) {
    collected_row_bag(summarize_with_margins(
      source, s = sum(v), ..., .by = {{ .by }}, .grouping = {{ .grouping }},
      .id = "sid"
    ))
  }
  held <- rows(
    x = dplyr::case_match(g, c(k) ~ 1L, .default = 0L),
    y = dplyr::case_match(g, c("z", k) ~ 1L, .default = 0L),
    z = dplyr::case_match(g, k ~ 1L, .default = 0L),
    w = dplyr::case_match(g, "b" ~ k, .default = "z"),
    .by = k, .grouping = rollup(g)
  )
  expect_arm_reads(held, held_k = TRUE, local_k = local_k)
  # An omitted `k` is a NULL, which `g IN (NULL)` never matches, where
  # `g IS NULL` would match every row whose `g` is NULL or omitted.
  omitted <- rows(
    x = dplyr::case_match(g, c(k) ~ 1L, .default = 0L),
    y = dplyr::case_match(g, c("z", k) ~ 1L, .default = 0L),
    z = dplyr::case_match(g, k ~ 1L, .default = 0L),
    w = dplyr::case_match(g, "b" ~ k, .default = "z"),
    .grouping = rollup(g, k)
  )
  expect_arm_reads(omitted, held_k = FALSE, local_k = local_k)
})

test_that("a case_match() arm's left-side column is a read on PostgreSQL", {
  source <- dbplyr::lazy_frame(
    k = "p", g = "a", v = 1, con = dbplyr::simulate_postgres()
  )
  evaluates_c <- dbplyr_evaluates_c()
  if (evaluates_c) k <- "b"
  render <- function(...) {
    as.character(dbplyr::sql_render(summarize_with_margins(
      source, s = sum(v), x = dplyr::case_match(g, c(k) ~ 1L, .default = 0L),
      ..., .id = "sid", .duplicates = "keep"
    )))
  }
  held <- render(.by = k, .grouping = rollup(g))
  omitted <- render(.grouping = rollup(g, k))
  if (evaluates_c) {
    for (sql in list(held, omitted)) {
      expect_match(sql, "IN ('b')", fixed = TRUE)
      expect_false(grepl('IN ("..marginplyr_key', sql, fixed = TRUE))
    }
  } else {
    expect_match(held, 'IN ("..marginplyr_key_1")', fixed = TRUE)
    expect_false(grepl("IN ('k')", held, fixed = TRUE))
    expect_match(omitted, 'IN ("..marginplyr_key_2")', fixed = TRUE)
    expect_match(omitted, 'IN ((SELECT "k" FROM', fixed = TRUE)
  }
})

test_that("an omitted key's typed read is cast like a held one on PostgreSQL", {
  source <- dbplyr::lazy_frame(
    k = 1.5, g = "a", v = 1, con = dbplyr::simulate_postgres()
  )
  render <- function(...) {
    as.character(dbplyr::sql_render(summarize_with_margins(
      source, s = sum(v), x = days(k), ..., .id = "sid", .duplicates = "keep"
    )))
  }
  expect_match(
    render(.by = k, .grouping = rollup(g)),
    'CAST("..marginplyr_key_1" AS integer)', fixed = TRUE
  )
  expect_match(
    render(.grouping = rollup(g, k)),
    'CAST((SELECT "k" FROM', fixed = TRUE
  )
})
