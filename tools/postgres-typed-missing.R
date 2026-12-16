#!/usr/bin/env Rscript

# Public acceptance for #786 against a disposable PostgreSQL server selected
# through standard PG environment variables. Install the working tree first.
library(marginplyr)

# Compare unordered results by the carried value or scalar summary, then set.
canonical_rows <- function(data, value) {
  data <- as.data.frame(data)
  keys <- intersect(c("set", value, "g", "h"), names(data))
  data <- data[do.call(order, data[keys]), , drop = FALSE]
  row.names(data) <- NULL
  data
}

# No database command is allowed while constructing these opted-out shares or
# expansions. Collection happens after the driver boundary is restored.
build_without_queries <- function(expr) {
  testthat::with_mocked_bindings(
    force(expr),
    dbSendQuery = function(...) stop("Unexpected construction-time query"),
    dbExecute = function(...) stop("Unexpected construction-time command"),
    .package = "DBI"
  )
}

verify_typed_missing <- function(con) {
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  dimensions <- list(
    logical = c(FALSE, TRUE), integer = c(1L, 2L), double = c(1.25, 2.5),
    Date = as.Date(c("2026-01-01", "2026-02-01")),
    POSIXct = as.POSIXct(c("2026-01-01", "2026-02-01"), tz = "UTC"),
    character = c("x", "y")
  )
  # `amount` names the preceding summary in the contextual helper (NSE).
  # nolint start: object_usage_linter.
  share_requests <- list(
    none = list(),
    parent = rlang::exprs(share = share_of_parent(amount)),
    total = rlang::exprs(share = share_of_total(amount))
  )
  # nolint end
  for (type in names(dimensions)) {
    data <- data.frame(
      g = dimensions[[type]][c(1L, 1L, 2L, NA_integer_)],
      h = c("a", "b", "a", "b"), value = c(1, 3, 2, 6)
    )
    source <- dplyr::copy_to(
      con, data, "typed_missing", temporary = TRUE, overwrite = TRUE
    )
    for (label in list(NULL, NA_character_)) {
      for (id in list(NULL, "set")) {
        for (sort in c("none", "last")) {
          query <- build_without_queries(expand_with_margins(
            source, .grouping = rollup(dplyr::all_of(c("g", "h"))),
            .margin_label = label, .id = id, .sort = sort
          ))
          testthat::expect_identical(last_sent_queries()$purpose, "result")
          expected <- expand_with_margins(
            data, .grouping = rollup(dplyr::all_of(c("g", "h"))),
            .margin_label = label, .id = id, .sort = sort
          )
          actual <- dplyr::collect(query)
          testthat::expect_identical(class(actual$g), class(data$g))
          if (sort == "last") {
            keys <- intersect(c("g", "h", "set"), names(actual))
            testthat::expect_equal(as.data.frame(actual[keys]),
                                   as.data.frame(expected[keys]), info = type)
          }
          testthat::expect_equal(canonical_rows(actual, "value"),
                                 canonical_rows(expected, "value"), info = type)
        }
      }
      for (duplicates in c("keep", "drop")) {
        for (kind in names(share_requests)) {
          shares <- share_requests[[kind]]
          summarize <- function(input) {
            summarize_with_margins(
              input, amount = sum(.data$value, na.rm = TRUE), !!!shares,
              .grouping = rollup(dplyr::all_of("g"), dplyr::all_of("g"),
                                 dplyr::all_of("h")),
              .duplicates = duplicates, .margin_label = label,
              .id = "set", .sort = "last", .check_share_source = FALSE
            )
          }
          query <- build_without_queries(summarize(source))
          testthat::expect_identical(last_sent_queries()$purpose, "result")
          sql <- as.character(dbplyr::sql_render(query))
          testthat::expect_identical(grepl("UNION ALL", sql, fixed = TRUE),
                                     duplicates == "keep")
          actual <- dplyr::collect(query)
          testthat::expect_identical(class(actual$g), class(data$g))
          testthat::expect_equal(as.data.frame(actual),
                                 as.data.frame(summarize(data)), info = type)
        }
      }
    }
    # Default character display must leave Parent keys in their original type.
    for (kind in names(share_requests)) {
      shares <- share_requests[[kind]]
      query <- build_without_queries(summarize_with_margins(
        source, amount = sum(.data$value, na.rm = TRUE), !!!shares,
        .grouping = rollup(dplyr::all_of("g"), dplyr::all_of("g"),
                           dplyr::all_of("h")),
        .duplicates = "keep", .id = "set", .check_share_source = FALSE
      ))
      testthat::expect_identical(last_sent_queries()$purpose, "result")
      actual <- canonical_rows(dplyr::collect(query), "amount")
      testthat::expect_type(actual$g, "character")
      testthat::expect_equal(actual$amount,
                             c(1, 2, 3, 6, 2, 4, 6, 2, 4, 6, 12))
      if (kind != "none") {
        expected <- if (kind == "parent") {
          c(1 / 4, 1, 3 / 4, 1, 1 / 6, 1 / 3, 1 / 2,
            1 / 6, 1 / 3, 1 / 2, 1)
        } else {
          c(1 / 12, 1 / 6, 1 / 4, 1 / 2, 1 / 6, 1 / 3, 1 / 2,
            1 / 6, 1 / 3, 1 / 2, 1)
        }
        testthat::expect_equal(actual$share, expected, info = type)
        testthat::expect_type(actual$share, "double")
      }
    }
  }

  # Derived dimensions have the query's type, not the physical table's type.
  source <- dplyr::copy_to(
    con, data.frame(g = c(1L, 2L)), "derived_missing", temporary = TRUE
  )
  source <- dplyr::mutate(source, g = .data$g + 0.5)
  query <- build_without_queries(summarize_with_margins(
    source, n = dplyr::n(), .margin_label = NULL, .id = "set",
    .grouping = grouping_sets(grouping_set(), grouping_set(dplyr::all_of("g"))),
    .duplicates = "keep"
  ))
  actual <- canonical_rows(dplyr::collect(query), "n")
  testthat::expect_equal(actual, data.frame(
    g = c(NA_real_, 1.5, 2.5), set = c(1L, 2L, 2L), n = c(2L, 1L, 1L)
  ))

  renamed <- dplyr::rename(source, .env = dplyr::all_of("g"))
  query <- build_without_queries(summarize_with_margins(
    renamed, n = dplyr::n(),
    .grouping = rollup(dplyr::all_of(".env")),
    .margin_label = NULL, .duplicates = "keep", .id = "set", .sort = "last"
  ))
  testthat::expect_equal(as.data.frame(dplyr::collect(query)), data.frame(
    .env = c(1.5, 2.5, NA_real_), set = c(1L, 1L, 2L), n = c(1L, 1L, 2L)
  ))

  empty <- dplyr::filter(source, FALSE)
  query <- build_without_queries(summarize_with_margins(
    empty, n = dplyr::n(), .grouping = rollup(dplyr::all_of("g")),
    .margin_label = NULL, .duplicates = "keep", .id = "set"
  ))
  testthat::expect_equal(as.data.frame(dplyr::collect(query)),
                         data.frame(g = NA_real_, set = 2L, n = 0L))
  query <- build_without_queries(expand_with_margins(
    empty, .grouping = rollup(dplyr::all_of("g")),
    .margin_label = NULL, .id = "set", .sort = "last"
  ))
  testthat::expect_equal(as.data.frame(dplyr::collect(query)),
                         data.frame(g = double(), set = integer()))
}

# A row-typed dimension under a text label (#1923): `ROW(NULL, NULL) IS NULL`
# is true before the label's cast and false after it, so the native adapter's
# order must read the cast to match the portable adapter's.
verify_row_typed_order <- function(con) {
  DBI::dbExecute(con, "DROP TABLE IF EXISTS row_typed_order")
  DBI::dbExecute(con, "DROP TYPE IF EXISTS row_typed_order_comp")
  DBI::dbExecute(con, "CREATE TYPE row_typed_order_comp AS (a int, b text)")
  on.exit({
    DBI::dbExecute(con, "DROP TABLE IF EXISTS row_typed_order")
    DBI::dbExecute(con, "DROP TYPE IF EXISTS row_typed_order_comp")
  }, add = TRUE)
  DBI::dbExecute(con, paste(
    "CREATE TABLE row_typed_order (comp row_typed_order_comp, g int,",
    "k int, v int)"
  ))
  DBI::dbExecute(con, paste(
    "INSERT INTO row_typed_order VALUES",
    "(ROW(1,'x'),1,7,1),(ROW(NULL,NULL),1,7,2),(ROW(2,NULL),2,7,4),",
    "(NULL,2,7,8),(ROW(NULL,NULL),2,7,16)"
  ))
  source <- dplyr::tbl(con, "row_typed_order")
  # Column names `comp` and `g` are resolved by tidyselect NSE.
  # nolint start: object_usage_linter.
  groupings <- list(
    rollup_comp = rollup(comp), rollup_g_comp = rollup(g, comp),
    cube_comp_g = cube(comp, g)
  )
  # nolint end
  run <- function(grouping, sort, duplicates, ...) {
    as.data.frame(dplyr::collect(summarize_with_margins(
      source, s = sum(.data$v, na.rm = TRUE), .grouping = grouping,
      .sort = sort, .duplicates = duplicates, ...
    )))
  }
  for (name in names(groupings)) {
    for (sort in c("last", "first")) {
      for (by in list(NULL, "k")) {
        drop <- run(groupings[[name]], sort, "drop", .by = dplyr::all_of(by))
        keep <- run(groupings[[name]], sort, "keep", .by = dplyr::all_of(by))
        testthat::expect_equal(drop, keep, info = paste(name, sort, by))
        # `(,)` is a named value, so it precedes the source NA.
        first_comp <- drop$comp[!is.na(drop$comp) & drop$comp != "Total"]
        testthat::expect_true("(,)" %in% first_comp, info = name)
      }
    }
  }
  # An integer dimension and a missing label keep their order.
  # Column names `g` and `comp` are resolved by tidyselect NSE.
  # nolint start: object_usage_linter.
  integer_rows <- run(rollup(g), "last", "drop")
  testthat::expect_identical(integer_rows$g, c("1", "2", "Total"))
  unlabelled <- run(rollup(comp), "last", "drop", .margin_label = NULL)
  # nolint end
  testthat::expect_identical(
    is.na(unlabelled$comp), c(rep(FALSE, 3), TRUE, TRUE)
  )
}

# The portable adapter's rows against the native adapter's, in any order.
expect_adapters_agree <- function(portable, native, info) {
  testthat::expect_equal(
    portable[do.call(order, portable), ], native[do.call(order, native), ],
    ignore_attr = TRUE, info = info
  )
}

# A key read in a `case_when()` arm or as a `case_match()` subject (#1930): the
# portable adapter gives the Grand total the NULL rule's value, as the native
# adapter does, instead of the database refusing the ungrouped column.
verify_case_key_reads <- function(con) {
  DBI::dbExecute(con, "DROP TABLE IF EXISTS case_key_reads")
  on.exit(
    DBI::dbExecute(con, "DROP TABLE IF EXISTS case_key_reads"),
    add = TRUE
  )
  DBI::dbWriteTable(con, "case_key_reads", data.frame(
    d = c(10L, 9L, NA, 9L, 2L), g = c("a", "b", "a", NA, "b"),
    v = c(1L, 2L, 4L, 8L, 16L)
  ), temporary = TRUE)
  source <- dplyr::tbl(con, "case_key_reads")
  run <- function(duplicates, ...) {
    as.data.frame(dplyr::collect(summarize_with_margins(
      source, s = sum(.data$v, na.rm = TRUE), ...,
      # Column names `d` and `g` are resolved by tidyselect NSE.
      .grouping = rollup(d, g), # nolint: object_usage_linter.
      .id = "sid", .duplicates = duplicates
    )))
  }
  expected <- c(when = "small", match = "other")
  for (name in names(expected)) {
    run_case <- function(duplicates) {
      # Column name `d` is resolved by dplyr NSE.
      # nolint start: object_usage_linter.
      if (name == "when") {
        run(
          duplicates,
          x = dplyr::case_when(d > 5L ~ "big", .default = "small")
        )
      } else {
        run(
          duplicates,
          x = dplyr::case_match(d, 9L ~ "nine", .default = "other")
        )
      }
      # nolint end
    }
    portable <- run_case("keep")
    expect_adapters_agree(portable, run_case("drop"), name)
    testthat::expect_identical(
      unique(portable$x[portable$d %in% "Total"]), expected[[name]],
      info = name
    )
  }
}

# A grouping column under `c()` (#1930) is no read of the column, held or
# omitted: dbplyr 2.6.0 combines the arguments as the caller's own spelling,
# and dbplyr 2.6.1 evaluates them as R (dbplyr #1870), here against a `k` bound
# to that same text.
verify_c_key_reads <- function(con) {
  DBI::dbExecute(con, "DROP TABLE IF EXISTS c_key_reads")
  on.exit(DBI::dbExecute(con, "DROP TABLE IF EXISTS c_key_reads"), add = TRUE)
  DBI::dbWriteTable(con, "c_key_reads", data.frame(
    k = c(5L, 7L, 5L), g = c("a", "b", "b"), v = c(1L, 2L, 4L)
  ), temporary = TRUE)
  source <- dplyr::tbl(con, "c_key_reads")
  if (utils::packageVersion("dbplyr") >= "2.6.1") k <- "k"
  for (held in c(TRUE, FALSE)) {
    mode <- if (held) "held" else "omitted"
    run <- function(duplicates) {
      as.data.frame(dplyr::collect(
        # Column names `k` and `g` are resolved by dplyr and tidyselect NSE.
        # nolint start: object_usage_linter.
        if (held) {
          summarize_with_margins(
            source, s = sum(.data$v), x = c(k), y = "k" %in% c(k, "x"),
            .by = k, .grouping = rollup(g), .id = "sid",
            .duplicates = duplicates
          )
        } else {
          summarize_with_margins(
            source, s = sum(.data$v), x = c(k), y = "k" %in% c(k, "x"),
            .grouping = rollup(g, k), .id = "sid", .duplicates = duplicates
          )
        }
        # nolint end
      ))
    }
    portable <- run("keep")
    expect_adapters_agree(portable, run("drop"), mode)
    testthat::expect_true(all(portable$x == "k"), info = mode)
    testthat::expect_true(all(portable$y), info = mode)
  }
}

# A grouping column on a `case_match()` arm (#1930): dbplyr translates its
# right side, and on 2.6.0 each argument of a `c()` on its left side, as a
# value, so it is a read, held or omitted. An omitted one is a NULL that no
# left side matches and that a right side returns. dbplyr 2.6.1 evaluates that
# `c()` as R (dbplyr #1870), so there it reads a bound `k` and no column.
verify_arm_key_reads <- function(con) {
  DBI::dbExecute(con, "DROP TABLE IF EXISTS arm_key_reads")
  on.exit(DBI::dbExecute(con, "DROP TABLE IF EXISTS arm_key_reads"), add = TRUE)
  DBI::dbWriteTable(con, "arm_key_reads", data.frame(
    k = c("a", "p", "b", "q"), g = c("a", "b", "b", NA),
    v = c(1L, 2L, 4L, 8L)
  ), temporary = TRUE)
  source <- dplyr::tbl(con, "arm_key_reads")
  local_k <- if (utils::packageVersion("dbplyr") >= "2.6.1") "b"
  if (!is.null(local_k)) k <- local_k
  for (held in c(TRUE, FALSE)) {
    mode <- if (held) "held" else "omitted"
    run <- function(duplicates) {
      # Column names `g` and `k` are resolved by dplyr and tidyselect NSE.
      # nolint start: object_usage_linter.
      summaries <- rlang::exprs(
        x = dplyr::case_match(g, c(k) ~ 1L, .default = 0L),
        y = dplyr::case_match(g, c("z", k) ~ 1L, .default = 0L),
        z = dplyr::case_match(g, k ~ 1L, .default = 0L),
        w = dplyr::case_match(g, "b" ~ k, .default = "z")
      )
      as.data.frame(dplyr::collect(
        if (held) {
          summarize_with_margins(
            source, s = sum(.data$v), !!!summaries, .by = k,
            .grouping = rollup(g), .id = "sid", .duplicates = duplicates
          )
        } else {
          summarize_with_margins(
            source, s = sum(.data$v), !!!summaries,
            .grouping = rollup(g, k), .id = "sid", .duplicates = duplicates
          )
        }
      ))
      # nolint end
    }
    portable <- run("keep")
    expect_adapters_agree(portable, run("drop"), mode)
    matched <- !is.na(portable$g) & portable$g != "Total" &
      portable$g == portable$k
    if (!held) matched <- matched & portable$k != "Total"
    for (column in c("x", "y", "z")) {
      expected <- if (is.null(local_k) || column == "z") {
        matched
      } else {
        portable$g %in% local_k
      }
      testthat::expect_identical(
        as.integer(portable[[column]]), as.integer(expected),
        info = paste(mode, column)
      )
    }
    # `w` reads `k` on the right side of the arm for `g == "b"`.
    read <- portable$k
    if (!held) read[read == "Total"] <- NA
    testthat::expect_identical(
      portable$w, ifelse(portable$g %in% "b", read, "z"), info = mode
    )
  }
}

# A grouping column under an interval function (#1930): dbplyr casts the
# argument to integer only when it is an identifier, so an omitted boolean,
# double or numeric dimension's typed read (its prototype) has to be one
# (`dbplyr::ident_q()`) for the portable adapter to bind where the native
# adapter does.
verify_interval_reads <- function(con) {
  types <- c(
    boolean = "TRUE", `double precision` = "1.5", `numeric(10,2)` = "1.50"
  )
  as_text <- function(rows) {
    rows <- as.data.frame(rows)
    rows[] <- lapply(rows, as.character)
    rows
  }
  for (type in names(types)) {
    table <- "interval_key_reads"
    DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", table))
    DBI::dbExecute(con, sprintf(
      "CREATE TEMP TABLE %s (k %s, g text, v integer)", table, type
    ))
    DBI::dbExecute(con, sprintf(
      "INSERT INTO %s VALUES (%s, 'a', 1), (NULL, 'b', 2), (%s, 'b', 4)",
      table, types[[type]], types[[type]]
    ))
    source <- dplyr::tbl(con, table)
    for (held in c(TRUE, FALSE)) {
      mode <- paste(type, if (held) "held" else "omitted")
      run <- function(duplicates) {
        as_text(dplyr::collect(
          # `days()`, `years()`, `k`, and `g` are translated by dbplyr NSE.
          # nolint start: object_usage_linter.
          if (held) {
            summarize_with_margins(
              source, s = sum(.data$v), x = days(k), y = years(k), .by = k,
              .grouping = rollup(g), .id = "sid", .duplicates = duplicates
            )
          } else {
            summarize_with_margins(
              source, s = sum(.data$v), x = days(k), y = years(k),
              .grouping = rollup(g, k), .id = "sid", .duplicates = duplicates
            )
          }
          # nolint end
        ))
      }
      expect_adapters_agree(run("keep"), run("drop"), mode)
    }
  }
  DBI::dbExecute(con, "DROP TABLE IF EXISTS interval_key_reads")
}

con <- DBI::dbConnect(RPostgres::Postgres())
tryCatch(
  {
    verify_typed_missing(con)
    verify_row_typed_order(con)
    verify_case_key_reads(con)
    verify_c_key_reads(con)
    verify_arm_key_reads(con)
    verify_interval_reads(con)
  },
  finally = DBI::dbDisconnect(con)
)
cat(paste(
  "PostgreSQL typed-missing labels, Parent share keys, row-typed order and",
  "case, case_match() arm, c() and interval key reads passed.\n"
))
