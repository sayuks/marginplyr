# A duckplyr frame reaches DuckDB-native functions through the caller's own
# `duckplyr::as_tbl()` (ADR 0020's #1868 amendment). Every test here calls
# `local_duckplyr()` before its first frame, for the reasons that helper gives.

duckplyr_rows <- function() {
  data.frame(
    g = c("a", "a", "b", "b"),
    h = c("x", "y", "x", "x"),
    s = c("p", "q", "r", "t"),
    v = c(1, 2, 3, 4)
  )
}

sorted_rows <- function(x) {
  x <- as.data.frame(dplyr::collect(x))
  x <- x[do.call(order, unname(x)), , drop = FALSE]
  rownames(x) <- NULL
  x
}

test_that("duckplyr's connection stores its files under tempdir()", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  directories <- local({
    input <- duckplyr::as_tbl(duckplyr::as_duckdb_tibble(duckplyr_rows()))
    unlist(DBI::dbGetQuery(dbplyr::remote_con(input), paste(
      "SELECT current_setting('extension_directory') AS e,",
      "current_setting('secret_directory') AS s"
    )))
  })
  expect_duckplyr_views_released()
  root <- sub("/?$", "/", gsub("\\\\", "/", tempdir()))
  for (directory in directories) {
    expect_true(startsWith(gsub("\\\\", "/", directory), root))
  }
})

test_that("an as_tbl() view and duckplyr's macros are admitted", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  local({
    frame <- duckplyr::as_duckdb_tibble(duckplyr_rows(), prudence = "stingy")
    input <- duckplyr::as_tbl(frame)
    result <- summarize_with_margins(
      input,
      top = arg_max(s, v), sv = sum(v), sh = share_of_total(sv),
      .grouping = rollup(g, h)
    )
    expect_identical(
      last_sent_queries(details = TRUE)$purpose[1:2],
      c("relation_catalog", "selection_proxy")
    )
    expect_match(dbplyr::sql_render(result), "GROUPING SETS", fixed = TRUE)
    expected <- summarize_with_margins(
      duckplyr_rows(),
      top = s[which.max(v)], sv = sum(v), sh = share_of_total(sv),
      .grouping = rollup(g, h)
    )
    expect_equal(sorted_rows(result), sorted_rows(expected))
    expect_s3_class(duckplyr::as_duckdb_tibble(result), "duckplyr_df")
    expect_identical(
      sort(strsplit(dplyr::collect(summarize_with_margins(
        input, all = string_agg(s, ","), .grouping = rollup(g)
      ))$all[[3L]], ",")[[1L]]),
      c("p", "q", "r", "t")
    )
    expect_equal(
      sorted_rows(expand_with_margins(input, .grouping = rollup(g, h))),
      sorted_rows(
        expand_with_margins(duckplyr_rows(), .grouping = rollup(g, h))
      )
    )
    expect_identical(
      inspect_grouping(input, .grouping = rollup(where(is.character))),
      inspect_grouping(duckplyr_rows(), .grouping = rollup(where(is.character)))
    )

    # duckplyr translates `dd$` upstream of as_tbl(); the view it binds is
    # admitted as any other.
    derived <- duckplyr::as_tbl(dplyr::mutate(frame, w = dd$sqrt(v)))
    expect_equal(
      sorted_rows(summarize_with_margins(
        derived, w = sum(w), .grouping = rollup(g)
      )),
      sorted_rows(summarize_with_margins(
        duckplyr_rows(), w = sum(sqrt(v)), .grouping = rollup(g)
      ))
    )

    # A CSV-backed frame's view re-reads its file, which the caller's as_tbl()
    # already asked for.
    path <- tempfile(fileext = ".csv")
    withr::defer(unlink(path))
    utils::write.csv(duckplyr_rows(), path, row.names = FALSE)
    csv <- duckplyr::as_tbl(duckplyr::read_csv_duckdb(path))
    expect_equal(
      sorted_rows(summarize_with_margins(
        csv, sv = sum(v), .grouping = rollup(g)
      )),
      sorted_rows(summarize_with_margins(
        duckplyr_rows(), sv = sum(v), .grouping = rollup(g)
      ))
    )
  })
  expect_duckplyr_views_released()
})

test_that("duckplyr's macros are recognized by name and stored definition", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  # Pinned because marginplyr reads it from duckplyr's namespace.
  macros <- utils::getFromNamespace("duckplyr_macros", "duckplyr")
  expect_type(macros, "character")
  expect_true("if_else" %in% names(macros))
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(con, "rows", duckplyr_rows())
  # `fdiv()` is one of DuckDB's own macros, admitted only while no caller
  # macro exists.
  summary <- function() {
    summarize_with_margins(
      dplyr::mutate(dplyr::tbl(con, "rows"), w = fdiv(v, 1)), sw = sum(w),
      .grouping = rollup(g, h)
    )
  }
  DBI::dbExecute(con, paste0(
    "CREATE MACRO \"if_else\"", macros[["if_else"]]
  ))
  expect_equal(
    sorted_rows(summary()),
    sorted_rows(summarize_with_margins(
      duckplyr_rows(), sw = sum(v), .grouping = rollup(g, h)
    ))
  )
  local({
    # A failed normalization matches nothing.
    local_mocked_bindings(duckdb_stored_macros = function(macros) NULL)
    expect_error(
      summary(), "Can't safely determine column metadata for this DuckDB call",
      fixed = TRUE, class = "marginplyr_error"
    )
  })
  DBI::dbExecute(con, paste(
    "CREATE OR REPLACE MACRO \"if_else\"(test, yes, no) AS yes"
  ))
  expect_error(
    summary(), "Can't safely determine column metadata for this DuckDB call",
    fixed = TRUE, class = "marginplyr_error"
  )
  # A caller macro no duckplyr macro shares a name with is never rendered.
  DBI::dbExecute(con, "DROP MACRO \"if_else\"")
  DBI::dbExecute(con, "CREATE MACRO marginplyr_add_one(x) AS x + 1")
  local({
    local_mocked_bindings(duckdb_stored_macros = function(macros) {
      stop("duckplyr's macros were rendered for an unrelated caller macro")
    })
    expect_error(
      summary(), "Can't safely determine column metadata for this DuckDB call",
      fixed = TRUE, class = "marginplyr_error"
    )
  })
})

test_that("other views and macros on duckplyr's connection still refuse", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  local({
    input <- duckplyr::as_tbl(duckplyr::as_duckdb_tibble(duckplyr_rows()))
    con <- dbplyr::remote_con(input)
    path <- tempfile(fileext = ".csv")
    withr::defer(unlink(path))
    utils::write.csv(duckplyr_rows(), path, row.names = FALSE)
    # A stored view named as duckplyr names its own is followed, not admitted.
    name <- "as_tbl_duckplyr_stored"
    DBI::dbExecute(con, sprintf(
      "CREATE TEMP VIEW %s AS SELECT * FROM read_csv('%s')", name, path
    ))
    withr::defer(DBI::dbExecute(con, paste("DROP VIEW", name)))
    expect_error(
      inspect_grouping(
        dplyr::tbl(con, name), .grouping = rollup(where(is.numeric))
      ),
      "CSV auto-detection", fixed = TRUE, class = "marginplyr_error"
    )
    DBI::dbExecute(con, "CREATE MACRO marginplyr_add_one(x) AS x + 1")
    withr::defer(DBI::dbExecute(con, "DROP MACRO marginplyr_add_one"))
    expect_error(
      summarize_with_margins(
        dplyr::mutate(input, w = marginplyr_add_one(v)), sw = sum(w),
        .grouping = rollup(g)
      ),
      "Can't safely determine column metadata for this DuckDB call",
      fixed = TRUE, class = "marginplyr_error"
    )
  })
  expect_duckplyr_views_released()
})

test_that("each lazy Margin result keeps the as_tbl() view alive", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  local({
    frame <- duckplyr::as_duckdb_tibble(duckplyr_rows())
    # No binding holds the converted table, so only the result keeps its guard.
    summary <- summarize_with_margins(
      duckplyr::as_tbl(frame), sv = sum(v), .grouping = rollup(g, h)
    )
    expansion <- expand_with_margins(
      duckplyr::as_tbl(frame), .grouping = rollup(g, h), .sort = "last"
    )
    gc()
    expect_equal(
      sorted_rows(summary),
      sorted_rows(summarize_with_margins(
        duckplyr_rows(), sv = sum(v), .grouping = rollup(g, h)
      ))
    )
    expect_identical(nrow(dplyr::collect(expansion)), 12L)
  })
  expect_duckplyr_views_released()
})

test_that("a dd$ summary of a duckplyr frame points at as_tbl()", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  for (prudence in c("lavish", "stingy")) {
    frame <- duckplyr::as_duckdb_tibble(duckplyr_rows(), prudence = prudence)
    expect_snapshot(
      summarize_with_margins(
        frame, sv = sum(v), w = dplyr::across(v, ~ dd$max(.x)),
        .grouping = rollup(g)
      ),
      error = TRUE
    )
  }
  # A quosure injected into the expression is read where it was written, so
  # the `dd` bound there is the caller's.
  bound <- local({
    dd <- list(max = max)
    rlang::quo(dd$max(v))
  })
  expect_equal(
    sorted_rows(summarize_with_margins(
      duckplyr::as_duckdb_tibble(duckplyr_rows()),
      sv = sum(v) + !!bound, .grouping = rollup(g)
    )),
    sorted_rows(summarize_with_margins(
      duckplyr_rows(), sv = sum(v) + max(v), .grouping = rollup(g)
    ))
  )
  # A `dd` the caller bound is ordinary R, and R evaluates the summary, so the
  # caller's function answers where DuckDB's sum() would give 3, 7 and 10.
  dd <- list(sum = function(x) 10 * sum(x))
  frame <- duckplyr::as_duckdb_tibble(duckplyr_rows())
  expect_identical(
    as.data.frame(summarize_with_margins(
      frame, sv = dd$sum(v), .grouping = rollup(g), .sort = "last"
    ))$sv,
    c(30, 70, 100)
  )
  expect_identical(
    as.data.frame(summarize_with_margins(
      frame, sv = dd$sum(v), sh = share_of_total(sv), .grouping = rollup(g),
      .sort = "last"
    ))$sv,
    c(30, 70, 100)
  )
})

test_that("a dd the summary binds itself is ordinary R on a duckplyr frame", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  summaries <- rlang::exprs(
    (function(dd) dd$f(v))(list(f = max)),
    (\(dd) dd$f(v))(list(f = max)),
    vapply(list(list(f = max)), \(dd) dd$f(v), numeric(1)),
    (function(dd = list(f = max)) dd$f(v))(),
    local({
      dd <- list(f = max)
      dd$f(v)
    }),
    {
      dd <- list(f = max)
      dd$f(v)
    },
    {
      for (dd in list(list(f = max))) w <- dd$f(v)
      w
    }
  )
  for (prudence in list("lavish", c(cells = 1000))) {
    frame <- duckplyr::as_duckdb_tibble(duckplyr_rows(), prudence = prudence)
    for (summary in summaries) {
      expect_equal(
        as.data.frame(summarize_with_margins(
          frame, w = !!summary, .grouping = rollup(g), .sort = "last"
        ))$w,
        c(2, 4, 4)
      )
    }
  }
})

test_that("a dd the summary does not bind where it calls it is refused", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  frame <- duckplyr::as_duckdb_tibble(duckplyr_rows())
  summaries <- rlang::exprs(
    dd$max(v),
    (function(x) dd$max(x))(v),
    (function(dd) 1)(1) + dd$max(v),
    (function(x = dd$max(v)) x)(),
    {
      w <- dd$max(v)
      dd <- list(max = max)
      w
    },
    local({
      local({
        dd <- list(max = max)
      })
      dd$max(v)
    }),
    {
      for (dd in dd$list(1)) NULL
      dd
    }
  )
  for (summary in summaries) {
    expect_error(
      summarize_with_margins(frame, w = !!summary, .grouping = rollup(g)),
      "as_tbl",
      class = "marginplyr_error"
    )
  }
})

test_that("a summary of a duckplyr frame is evaluated in R", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  rows <- data.frame(
    g = c("a", "a", "b", "b"), l = c(TRUE, NA, FALSE, FALSE),
    x = c(1, 1, 2, NA), v = c(1, 2, 3, 4)
  )
  # DuckDB answers `NA` for any(c(TRUE, NA)) and a double for n_distinct(),
  # and so would every call here that names all of its summaries.
  calls <- list(
    function(input) {
      summarize_with_margins(
        input, a = any(l), nd = dplyr::n_distinct(x), sv = sum(v),
        .grouping = rollup(g)
      )
    },
    function(input) {
      summarize_with_margins(
        input, a = any(l), nd = dplyr::n_distinct(x), sv = sum(v),
        p = share_of_total(sv), .grouping = rollup(g)
      )
    },
    function(input) {
      summarize_with_margins(
        input, any(l), nd = dplyr::n_distinct(x), sv = sum(v),
        .grouping = rollup(g)
      )
    }
  )
  frames <- list(
    lavish = duckplyr::as_duckdb_tibble(rows),
    thrifty = duckplyr::as_duckdb_tibble(rows, prudence = c(cells = 1000))
  )
  # The result is a lavish frame whatever the input's prudence, as duckplyr's
  # own summarise() returns a summary it evaluated in R.
  for (frame in frames) {
    for (call in calls) {
      result <- call(frame)
      expect_identical(class(result), class(frames$lavish))
      expect_null(attr(result, "prudence"))
      expect_identical(sorted_rows(result), sorted_rows(call(rows)))
    }
  }
  # DuckDB's sum() and any() of no rows are `NA`.
  empty <- duckplyr::as_duckdb_tibble(rows[0L, ])
  for (call in calls[1:2]) {
    total <- as.data.frame(call(empty))
    expect_identical(total$sv, 0)
    expect_identical(total$a, FALSE)
  }
})

test_that("a Margin verb on a duckplyr frame returns the plain frame's rows", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  # `t` is classed hms by hand, since hms is a second optional backend this
  # test may not require, so it is no evidence about hms's own methods.
  # `tools/hunt/duckplyr-class-sweep.R` puts a real hms column in each role.
  as_hms <- function(x) {
    structure(x, units = "secs", class = c("hms", "difftime"))
  }
  columns <- list(
    f = factor(c("u", "v", "u", "u"), levels = c("v", "u", "z")),
    na = factor(c("p", NA, "p", NA), exclude = NULL),
    mins = as.difftime(c(1, 2, 1, 2), units = "mins"),
    hours = as.difftime(c(1, 2, 3, 4), units = "hours"),
    days = as.difftime(c(1, 2, 3, 4), units = "days"),
    weeks = as.difftime(c(1, 2, 3, 4), units = "weeks"),
    t = as_hms(c(60, 120, 180, 240)),
    s = iconv(c("\u00e9", "q", "\u00e9", "q"), "UTF-8", "latin1")
  )
  # A frame holds a class DuckDB has no type for only when duckplyr evaluates
  # it in R, so these columns are added by a mutate() that falls back.
  frame <- function(prudence) {
    base <- duckplyr::as_duckdb_tibble(
      data.frame(g = c("a", "a", "b", "b"), v = c(1, 2, 3, 4)),
      prudence = prudence
    )
    dplyr::mutate(base, !!!lapply(columns, function(x) call("identity", x)))
  }
  calls <- list(
    rollup_null_label = function(x) {
      summarize_with_margins(
        x, sv = sum(v), .grouping = rollup(f), .margin_label = NULL,
        .sort = "last"
      )
    },
    cube_na_label = function(x) {
      summarize_with_margins(
        x, sv = sum(v), .grouping = cube(f, g), .margin_label = NA_character_
      )
    },
    na_level = function(x) {
      summarize_with_margins(x, sv = sum(v), .grouping = rollup(na))
    },
    class_summaries = function(x) {
      summarize_with_margins(
        x, a = max(mins), b = max(hours), c = max(days), d = max(weeks),
        e = max(t), m = max(s), .grouping = rollup(g)
      )
    },
    share = function(x) {
      summarize_with_margins(
        x, d = max(days), sv = sum(v), p = share_of_total(sv),
        .grouping = rollup(g)
      )
    },
    difftime_dimension = function(x) {
      summarize_with_margins(
        x, sv = sum(v), .grouping = rollup(mins), .sort = "last"
      )
    },
    expand_null_label = function(x) {
      expand_with_margins(x, .grouping = rollup(f), .margin_label = NULL)
    },
    expand_na_label = function(x) {
      expand_with_margins(
        x, .grouping = rollup(f), .margin_label = NA_character_
      )
    },
    expand_na_level = function(x) {
      expand_with_margins(x, .grouping = rollup(na))
    },
    expand_carried = function(x) expand_with_margins(x, .grouping = rollup(g)),
    # Fixed `.by` keys, then a latin1 dimension.
    by_days = function(x) {
      summarize_with_margins(x, sv = sum(v), .by = days, .grouping = rollup(g))
    },
    by_na_level = function(x) {
      summarize_with_margins(x, sv = sum(v), .by = na, .grouping = rollup(g))
    },
    latin1_dimension = function(x) {
      summarize_with_margins(x, sv = sum(v), .grouping = rollup(s))
    }
  )
  # identical() compares strings after translation, so a column's marked
  # encodings are compared beside it.
  result_columns <- function(x) {
    x <- unclass(as.data.frame(x))
    c(x, lapply(Filter(is.character, x), Encoding))
  }
  frames <- list(lavish = frame("lavish"), thrifty = frame(c(cells = 1000)))
  # ADR 0044's reference is the same call on the plain data frame of the rows.
  for (input in frames) {
    rows <- dplyr::as_tibble(as.data.frame(input))
    for (call in calls) {
      expect_identical(result_columns(call(input)), result_columns(call(rows)))
    }
  }
  # An expansion keeps the input's duckplyr classes and prudence; a summary is
  # a lavish frame.
  for (input in frames) {
    expanded <- calls$expand_carried(input)
    expect_identical(class(expanded), class(input))
    expect_identical(attr(expanded, "prudence"), attr(input, "prudence"))
    summary <- calls$rollup_null_label(input)
    expect_identical(class(summary), class(frames$lavish))
    expect_null(attr(summary, "prudence"))
  }
})

test_that("duckplyr refusing a prudent frame points at as_tbl()", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  stingy <- duckplyr::as_duckdb_tibble(duckplyr_rows(), prudence = "stingy")
  for (verb in list(
    function(x) summarize_with_margins(x, sv = sum(v), .grouping = rollup(g)),
    function(x) expand_with_margins(x, .grouping = rollup(g)),
    function(x) inspect_grouping(x, .grouping = rollup(g))
  )) {
    error <- expect_error(
      verb(stingy), "duckplyr::as_tbl()", fixed = TRUE,
      class = "marginplyr_error"
    )
    expect_match(
      conditionMessage(error$parent), "cannot be carried out by DuckDB",
      fixed = TRUE
    )
  }
  # Under its limit a thrifty frame materializes; past it, the expansion's
  # result is refused.
  thrifty <- duckplyr::as_duckdb_tibble(
    duckplyr_rows(), prudence = c(cells = 16)
  )
  expect_equal(
    sorted_rows(summarize_with_margins(
      thrifty, sv = sum(v), .grouping = rollup(g)
    )),
    sorted_rows(summarize_with_margins(
      duckplyr_rows(), sv = sum(v), .grouping = rollup(g)
    ))
  )
  expect_error(
    expand_with_margins(thrifty, .grouping = rollup(g, h)),
    "duckplyr::as_tbl()", fixed = TRUE, class = "marginplyr_error"
  )
  # A summary's own error stays its own.
  error <- expect_error(
    summarize_with_margins(thrifty, x = stop("boom"), .grouping = rollup(g)),
    "boom", fixed = TRUE
  )
  expect_no_match(conditionMessage(error), "as_tbl", fixed = TRUE)
})

test_that("a share changes no other summary once duckplyr is attached", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  rows <- data.frame(
    g = factor(c("a", "a", "b")), b = c(TRUE, NA, NA), v = 1:3
  )
  inputs <- list(rows, duckplyr::as_duckdb_tibble(rows))
  local_duckplyr_methods()
  for (input in inputs) {
    results <- list(
      summarize_with_margins(
        input, a = any(b), n = dplyr::n_distinct(v),
        .grouping = rollup(g), .margin_label = NULL
      ),
      summarize_with_margins(
        input, a = any(b), n = dplyr::n_distinct(v), p = share_of_total(n),
        .grouping = rollup(g), .margin_label = NULL
      )
    )
    for (result in results) {
      # DuckDB's any() is `NA` in every row, and its count a double.
      expect_identical(result$a, c(TRUE, NA, TRUE))
      expect_identical(result$n, c(2L, 1L, 3L))
      expect_identical(result$g, factor(c("a", "b", NA)))
    }
  }
})

test_that("attaching duckplyr changes no Margin verb's local result", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  rows <- data.frame(g = c("a", "a", "b", "b"), v = c(1, 2, 3, 4))
  rows$f <- factor(c("q", "p", "q", "p"), levels = c("q", "p", "r"))
  rows$na <- factor(c("p", NA, "p", NA), exclude = NULL)
  rows$days <- as.difftime(c(2, 1, 2, 1), units = "days")
  inputs <- list(
    data_frame = rows,
    tibble = dplyr::as_tibble(rows),
    # A frame holds an `NA` level only when duckplyr evaluates it in R.
    duckplyr = dplyr::mutate(
      duckplyr::as_duckdb_tibble(rows[c("g", "v")]),
      f = identity(!!rows$f), na = identity(!!rows$na),
      days = identity(!!rows$days)
    )
  )
  calls <- list(
    summarize = function(x) {
      summarize_with_margins(
        x, sv = sum(v), .by = days, .grouping = rollup(f), .margin_label = NULL
      )
    },
    na_level_sorted = function(x) {
      summarize_with_margins(
        x, n = dplyr::n(), .grouping = cube(g, na), .sort = "last"
      )
    },
    expand = function(x) {
      expand_with_margins(x, .grouping = rollup(f), .margin_label = NULL)
    },
    nest = function(x) {
      nest_with_margins(x, .grouping = rollup(f), .margin_label = NULL)
    },
    nest_by = function(x) {
      nest_by_with_margins(x, .grouping = rollup(f), .margin_label = NULL)
    },
    inspect = function(x) {
      inspect_grouping(x, .grouping = rollup(where(is.factor)))
    }
  )
  results <- function() {
    lapply(inputs, function(input) lapply(calls, function(call) call(input)))
  }
  expected <- results()
  local_duckplyr_methods()
  actual <- results()
  for (input in names(inputs)) {
    for (call in names(calls)) {
      expect_identical(
        actual[[input]][[call]], expected[[input]][[call]],
        info = paste(input, call)
      )
    }
  }
})

test_that("a stingy frame inside a summary still filters in DuckDB", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  lookup <- duckplyr::as_duckdb_tibble(
    data.frame(k = 1:3, w = c("x", "y", "z")), prudence = "stingy"
  )
  local_duckplyr_methods()
  result <- summarize_with_margins(
    data.frame(g = c("a", "a", "b"), v = 1:3),
    n = nrow(dplyr::collect(dplyr::filter(lookup, k > 1L))),
    .grouping = rollup(g)
  )
  expect_identical(result$n, c(2L, 2L, 2L))
})

# A dplyr call written in a test finds the methods marginplyr binds, so the
# function that stands for the caller's own code gets the global environment.
test_that("a dplyr verb the caller writes keeps the session's methods", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  rows <- data.frame(g = c("a", "a", "b"), v = 1:3)
  any_true <- function() {
    dplyr::summarise(data.frame(l = c(TRUE, NA)), a = any(l))$a
  }
  environment(any_true) <- globalenv()
  results <- function() {
    list(
      pipeline = any_true(),
      alone = unique(summarize_with_margins(
        rows, a = any_true(), .grouping = rollup(g)
      )$a),
      share = unique(summarize_with_margins(
        rows, a = any_true(), n = dplyr::n(), p = share_of_total(n),
        .grouping = rollup(g)
      )$a)
    )
  }
  expect_identical(unlist(results(), use.names = FALSE), c(TRUE, TRUE, TRUE))
  local_duckplyr_methods()
  # DuckDB's any() of `TRUE` and `NA` is `NA`.
  expect_identical(unlist(results(), use.names = FALSE), c(NA, NA, NA))
})

registered_dplyr_methods <- function() {
  lapply(c("dplyr", "generics"), function(package) {
    table <- asNamespace(package)[[".__S3MethodsTable__."]]
    mget(ls(table, all.names = TRUE), envir = table)
  })
}

# What the package leaves alone is state outside its results, so this test
# reads the tables that hold registered methods.
test_that("a Margin verb changes no registered dplyr method", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  rows <- data.frame(g = c("a", "a", "b"), v = 1:3)
  local_duckplyr_methods()
  before <- registered_dplyr_methods()
  inside <- NULL
  summarize_with_margins(
    rows, n = {
      inside <<- registered_dplyr_methods()
      dplyr::n()
    },
    .grouping = NULL
  )
  expect_identical(inside, before)
  for (verb in list(
    expand_with_margins, nest_with_margins, nest_by_with_margins,
    inspect_grouping
  )) {
    verb(rows, .grouping = rollup(g))
  }
  expect_error(
    summarize_with_margins(rows, n = stop("boom"), .grouping = rollup(g)),
    "boom"
  )
  expect_identical(registered_dplyr_methods(), before)
})

# A method left unbound changes a result only where duckplyr's own differs, so
# this test and the next read the bindings.
test_that("each method duckplyr replaces is bound as dplyr's own", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  replaced <- function() {
    methods <- Filter(function(method) {
      identical(environment(method), asNamespace("duckplyr"))
    }, do.call(c, registered_dplyr_methods()))
    names(methods)[endsWith(names(methods), ".data.frame")]
  }
  expect_length(replaced(), 0L)
  local_duckplyr_methods()
  methods <- replaced()
  expect_true(all(
    c("summarise.data.frame", "union.data.frame") %in% methods
  ))
  for (method in methods) {
    expect_identical(
      get(method, envir = asNamespace("marginplyr"), inherits = FALSE),
      get(method, envir = asNamespace("dplyr"), inherits = FALSE)
    )
  }
})

# `library(duckplyr)` can run before this package loads. The loaded namespace is
# locked, so a copy of the hook binds into a new environment.
test_that("a load after duckplyr is attached binds dplyr's own methods", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  local_duckplyr_methods()
  dplyr <- asNamespace("dplyr")
  bound <- new.env(parent = asNamespace("marginplyr"))
  hook <- get(".onLoad", envir = asNamespace("marginplyr"), inherits = FALSE)
  environment(hook) <- bound
  before <- registered_dplyr_methods()
  hook(NULL, "marginplyr")
  expect_identical(registered_dplyr_methods(), before)
  names <- ls(dplyr, pattern = "[.]data[.]frame$")
  expect_true("summarise.data.frame" %in% names)
  expect_identical(
    mget(names, envir = bound), mget(names, envir = dplyr)
  )
})

# By value, since dplyr exports `summarise()` as `summarize()` too.
is_dplyr_generic <- function(value) {
  dplyr <- asNamespace("dplyr")
  generics <- mget(
    sub("[.]data[.]frame$", "", ls(dplyr, pattern = "[.]data[.]frame$")),
    envir = dplyr, inherits = TRUE
  )
  any(vapply(generics, identical, NA, value))
}

# Where a function of `ns` passes a dplyr generic holding a data-frame method as
# a value, as in `lapply(x, dplyr::ungroup)`: one entry per site, the function's
# name and the generic's. Called from another package's function, the generic
# finds the registered method and not the one marginplyr binds.
passes_dplyr_generic <- function(ns = asNamespace("marginplyr")) {
  is_generic <- function(expr) {
    is.call(expr) && identical(expr[[1L]], quote(`::`)) &&
      identical(expr[[2L]], quote(dplyr)) &&
      is_dplyr_generic(getExportedValue("dplyr", expr[[3L]]))
  }
  sites <- character()
  for (name in namespace_functions(ns)) {
    visit <- function(node) {
      for (index in seq_along(node)[-1L]) {
        if (is_generic(node[[index]])) {
          sites <<- c(sites, paste(name, node[[index]][[3L]]))
        }
      }
      # `visit_calls()` enters no formals, whose defaults pass a value too.
      if (identical(node[[1L]], quote(`function`))) {
        visit_calls(as.call(c(quote(formals), as.list(node[[2L]]))), visit)
      }
    }
    fn <- get(name, envir = ns)
    visit_calls(as.call(list(quote(`function`), formals(fn), body(fn))), visit)
  }
  sites
}

test_that("only Arrow's steps pass a dplyr generic as a value", {
  # Each reaches the generic with an Arrow input alone, which is no data frame.
  expect_identical(
    passes_dplyr_generic(),
    c(
      "check_observed_label_collision summarize",
      "mutate_margin_labels mutate",
      "reorder_margin_columns relocate",
      "summarize_margin_branch summarize"
    )
  )
  # A name bound to a generic would pass it unread by the walk.
  ns <- asNamespace("marginplyr")
  for (bindings in list(ns, parent.env(ns))) {
    expect_identical(
      names(Filter(is_dplyr_generic, mget(ls(bindings), envir = bindings))),
      character()
    )
  }
  witness <- list2env(list(
    alias = function(x) lapply(x, dplyr::summarize),
    default = function(x, step = dplyr::mutate) lapply(x, step),
    nested = function(x) (function(step = dplyr::arrange) lapply(x, step))(),
    passes = function(x) lapply(x, dplyr::ungroup),
    calls = function(x) dplyr::ungroup(x[1L, ]),
    other = function(x) lapply(x, dplyr::n_distinct)
  ))
  expect_identical(
    passes_dplyr_generic(witness),
    c("alias summarize", "default mutate", "nested arrange", "passes ungroup")
  )
})

test_that("the view-release check fails while a view is held", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  local({
    held <- duckplyr::as_tbl(duckplyr::as_duckdb_tibble(duckplyr_rows()))
    expect_failure(expect_duckplyr_views_released())
    expect_s3_class(held, "tbl_duckdb_connection")
  })
  expect_duckplyr_views_released()
})

# Runs last, once every earlier test's references are gone.
test_that("no as_tbl() view outlives the tests that made it", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  expect_duckplyr_views_released()
})
