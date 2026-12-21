# A Grouping helper inside an aggregate is the branch's literal on every
# backend, so a native summary holding one runs on the portable adapter
# (ADR 0009, #1587). Expected values are the local data frame's result, which
# substitutes the literal; `rollup(a, b)` fixes the bit of `b` at 0 in the
# `(a, b)` rows and at 1 in every margin row.
#
# A helper in an argument dbplyr's translation evaluates in R rather than
# renders as SQL takes the same route (ADR 0009, #2120). Expected values there
# are written out from the plan: the label sorts first, so `ordered_result()`
# gives the rows (), (x), (x, p), (x, q), (y), (y, p), where the bit of `b` is
# 1, 1, 0, 0, 1, 0 and `grouping_id(a, b)` is 3, 1, 0, 0, 1, 0.

aggregate_input <- function() {
  data.frame(a = c("x", "x", "y"), b = c("p", "q", "p"), v = c(1, 2, 4))
}

ordered_result <- function(query) {
  result <- as.data.frame(dplyr::collect(query))
  result <- result[do.call(order, unname(result[c("a", "b")])), ]
  rownames(result) <- NULL
  result
}

expect_duckdb_matches_local <- function(con, table, ...) {
  source <- dplyr::copy_to(con, aggregate_input(), table)
  local <- ordered_result(summarize_with_margins(aggregate_input(), ...))
  native <- ordered_result(summarize_with_margins(source, ...))
  expect_equal(native, local)
  invisible(local)
}

test_that("a helper inside an aggregate returns the literal value on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  local <- expect_duckdb_matches_local(
    con, "inside_aggregate",
    detail_only = sum(v * (1 - grouping_bit(b)), na.rm = TRUE),
    deepest = max(grouping_id(a, b), na.rm = TRUE),
    weighted = sum(v * grouping_id(), na.rm = TRUE),
    bit_max = max(grouping_bit(b), na.rm = TRUE),
    id_weighted = sum(v * grouping_id(a, b), na.rm = TRUE),
    .grouping = rollup(a, b)
  )
  # Written out from the plan rather than read from marginplyr: the label sorts
  # first, so the rows are (), (x), (x, p), (x, q), (y), (y, p) with masks
  # 3, 1, 0, 0, 1, 0.
  expect_equal(local$detail_only, c(0, 0, 1, 2, 0, 4))
  expect_equal(local$deepest, c(3, 1, 0, 0, 1, 0))
  expect_equal(local$weighted, c(21, 3, 0, 0, 4, 0))
  expect_equal(local$bit_max, c(1, 1, 0, 0, 1, 0))
  expect_equal(local$id_weighted, c(21, 3, 0, 0, 4, 0))
})

test_that("a helper outside an aggregate returns the same value on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  local <- expect_duckdb_matches_local(
    con, "outside_aggregate",
    scaled = sum(v) * grouping_bit(b),
    .grouping = rollup(a, b)
  )
  # Rows as above, with sums 7, 3, 1, 2, 4, 4 and bits of `b` 1, 1, 0, 0, 1, 0.
  expect_equal(local$scaled, c(7, 3, 0, 0, 4, 0))
})

test_that("an across() lambda holding a helper inside an aggregate", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  expect_duckdb_matches_local(
    con, "inside_across",
    dplyr::across(dplyr::all_of("v"), ~ sum(.x * grouping_bit(b))),
    .grouping = rollup(a, b)
  )
})

test_that("a duplicate set keeps or drops its rows with a helper inside", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  for (duplicates in c("keep", "drop")) {
    expect_duckdb_matches_local(
      con, paste0("inside_duplicates_", duplicates),
      detail_only = sum(v * (1 - grouping_bit(b)), na.rm = TRUE),
      .grouping = grouping_sets(rollup(a, b), grouping_set()),
      .duplicates = duplicates
    )
  }
})

test_that("rendered PostgreSQL SQL puts no GROUPING() inside an aggregate", {
  source <- dbplyr::tbl_lazy(
    aggregate_input(), con = dbplyr::simulate_postgres()
  )
  inside <- as.character(dbplyr::sql_render(summarize_with_margins(
    source, detail_only = sum(v * (1 - grouping_bit(b)), na.rm = TRUE),
    .grouping = rollup(a, b)
  )))
  expect_no_match(inside, "GROUPING", fixed = TRUE)
  expect_match(inside, "UNION ALL", fixed = TRUE)

  outside <- as.character(dbplyr::sql_render(summarize_with_margins(
    source, scaled = sum(v) * grouping_bit(b),
    bit = dplyr::if_else(grouping_bit(b) == 1L, "margin", "detail"),
    .grouping = rollup(a, b)
  )))
  expect_match(outside, "GROUPING SETS", fixed = TRUE)
  expect_match(outside, "SUM(\"v\") * GROUPING(\"b\")", fixed = TRUE)
  expect_no_match(outside, "UNION ALL", fixed = TRUE)
})

test_that("a call the dialect does not hold as scalar alone is portable", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, aggregate_input(), "inside_dialect")

  # `str_flatten()` is in DuckDB's scalar table and in its aggregate table;
  # `untranslated_fn()` is in neither.
  for (helper_call in list(
    quote(str_flatten(as.character(grouping_bit(b)), ",")),
    quote(untranslated_fn(grouping_bit(b)))
  )) {
    sql <- as.character(dbplyr::sql_render(summarize_with_margins(
      source, value = !!helper_call, .grouping = rollup(a, b)
    )))
    expect_no_match(sql, "GROUPING", fixed = TRUE)
    expect_match(sql, "UNION ALL", fixed = TRUE)
  }
})

# magrittr's pipe is the syntax under test.
# nolint start: pipe_consistency_linter.
test_that("a helper piped into an aggregate is the literal value on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, aggregate_input(), "piped_into_aggregate")

  piped <- list(
    named = rlang::expr((v * grouping_bit(b)) %>% sum(na.rm = TRUE)),
    qualified = rlang::expr(
      (v * grouping_bit(b)) %>% base::sum(na.rm = TRUE)
    ),
    qualified_pipe = rlang::expr(
      magrittr::`%>%`(v * grouping_bit(b), sum(na.rm = TRUE))
    ),
    before = rlang::expr(
      (v * grouping_bit(b)) %>% abs() %>% sum(na.rm = TRUE)
    ),
    after = rlang::expr(
      (v * grouping_bit(b)) %>% sum(na.rm = TRUE) %>% round(1L)
    ),
    right = rlang::expr(v %>% `*`(grouping_bit(b)) %>% sum(na.rm = TRUE)),
    quosure = rlang::expr(
      (v * grouping_bit(b)) %>% !!rlang::quo(sum(na.rm = TRUE))
    ),
    reversed = rlang::expr(
      magrittr::`%>%`(rhs = sum(na.rm = TRUE), lhs = v * grouping_bit(b))
    ),
    partial_names = rlang::expr(
      magrittr::`%>%`(r = sum(na.rm = TRUE), l = v * grouping_bit(b))
    ),
    lambda = rlang::expr(
      dplyr::across(v, ~ (.x * grouping_bit(b)) %>% sum(na.rm = TRUE))
    )
  )
  # The sums 7, 3, 1, 2, 4, 4 times the bits of `b`, 1, 1, 0, 0, 1, 0.
  for (spelling in names(piped)) {
    result <- ordered_result(summarize_with_margins(
      source, !!piped[[spelling]], .grouping = rollup(a, b)
    ))
    expect_equal(result[[3L]], c(7, 3, 0, 0, 4, 0), info = spelling)
  }
  # dbplyr reports the missing values SQL drops where `na.rm` is not written.
  bare <- suppressWarnings(ordered_result(summarize_with_margins(
    source, y = (v * grouping_bit(b)) %>% sum(), .grouping = rollup(a, b)
  )))
  expect_equal(bare$y, c(7, 3, 0, 0, 4, 0))
})

test_that("a helper piped into a call no dialect knows is portable", {
  source <- dbplyr::tbl_lazy(
    aggregate_input(), con = dbplyr::simulate_postgres()
  )
  sql <- as.character(dbplyr::sql_render(summarize_with_margins(
    source, y = grouping_bit(b) %>% untranslated_fn(), .grouping = rollup(a, b)
  )))
  expect_no_match(sql, "GROUPING", fixed = TRUE)
  expect_match(sql, "UNION ALL", fixed = TRUE)
})

test_that("a helper piped among plain scalars stays on grouping sets", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  sources <- list(
    duckdb = dplyr::copy_to(con, aggregate_input(), "piped_scalars"),
    postgres = dbplyr::tbl_lazy(
      aggregate_input(), con = dbplyr::simulate_postgres()
    )
  )
  piped <- list(
    character = rlang::expr(grouping_bit(b) %>% as.character()),
    chain = rlang::expr(grouping_bit(b) %>% abs() %>% as.character()),
    onto_sum = rlang::expr(grouping_bit(b) %>% `+`(sum(v, na.rm = TRUE))),
    from_sum = rlang::expr(sum(v, na.rm = TRUE) %>% `*`(grouping_bit(b))),
    quosure = rlang::expr(grouping_bit(b) %>% !!rlang::quo(abs())),
    reversed = rlang::expr(
      magrittr::`%>%`(rhs = abs(), lhs = grouping_bit(b))
    ),
    partial_names = rlang::expr(
      magrittr::`%>%`(r = abs(), l = grouping_bit(b))
    ),
    beside_pipe = rlang::expr((v %>% sum(na.rm = TRUE)) * grouping_bit(b))
  )
  for (backend in names(sources)) {
    for (spelling in names(piped)) {
      info <- paste(backend, spelling)
      sql <- as.character(dbplyr::sql_render(summarize_with_margins(
        sources[[backend]], y = !!piped[[spelling]], .grouping = rollup(a, b)
      )))
      expect_match(sql, "GROUPING SETS", fixed = TRUE, info = info)
      expect_no_match(sql, "UNION ALL", fixed = TRUE, info = info)
    }
  }
})
# nolint end

test_that("an aggregate over a helper alone follows its backend's sum(1)", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(con, aggregate_input(), "constant_aggregate")

  # A documented limit rather than an agreement (ADR 0009, #1595): the data
  # frame sums the branch's constant once per group, the portable adapter once
  # per row. Rows (), (x) hold 3 and 2 input rows with masks 3 and 1.
  margin_rows <- function(query) {
    result <- dplyr::collect(query)
    keys <- paste(result$a, result$b)
    result$s[match(c("Total Total", "x Total"), keys)]
  }
  local <- margin_rows(summarize_with_margins(
    aggregate_input(), s = sum(grouping_id(a, b)), .grouping = rollup(a, b)
  ))
  sql <- margin_rows(summarize_with_margins(
    source, s = sum(grouping_id(a, b)), .grouping = rollup(a, b)
  ))
  expect_equal(local, c(3, 1))
  expect_equal(sql, c(9, 2))
})

test_that("a helper under c() is the flag on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, aggregate_input(), "helper_under_c")

  result <- ordered_result(summarize_with_margins(
    source,
    bit = c(grouping_bit(b)),
    id = c(grouping_id(a, b)),
    member = 1L %in% c(grouping_bit(b), 5L),
    branch = dplyr::if_else(c(grouping_bit(b)) == 1L, "m", "d"),
    dplyr::across(v, ~ c(grouping_bit(b))),
    .grouping = rollup(a, b)
  ))
  expect_equal(result$bit, c(1, 1, 0, 0, 1, 0))
  expect_equal(result$id, c(3, 1, 0, 0, 1, 0))
  expect_identical(result$member, c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE))
  expect_identical(result$branch, c("m", "m", "d", "d", "m", "d"))
  expect_equal(result$v, c(1, 1, 0, 0, 1, 0))
})

test_that("a helper dbplyr evaluates as an argument is the flag on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, aggregate_input(), "helper_as_argument")

  padded <- ordered_result(summarize_with_margins(
    source,
    y = str_pad("", grouping_id(a, b), side = "right", pad = "*"),
    .grouping = rollup(a, b)
  ))
  expect_identical(padded$y, c("***", "*", "", "", "*", ""))
  # The pattern is the bit of `b`, so it is found in "1" where that is 1.
  found <- ordered_result(summarize_with_margins(
    source,
    y = grepl(grouping_bit(b), "1", ignore.case = TRUE),
    .grouping = rollup(a, b)
  ))
  expect_identical(found$y, c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE))
})

test_that("a helper as PostgreSQL round() digits is each set's constant", {
  source <- dbplyr::tbl_lazy(
    aggregate_input(), con = dbplyr::simulate_postgres()
  )
  digits <- function(helper) {
    sql <- as.character(dbplyr::sql_render(summarize_with_margins(
      source, y = round(sum(v, na.rm = TRUE), !!helper),
      .grouping = rollup(a, b)
    )))
    expect_no_match(sql, "GROUPING", fixed = TRUE)
    rounded <- regmatches(sql, gregexpr("numeric, [^)]*\\)", sql))[[1L]]
    gsub("numeric, |\\)", "", rounded)
  }
  # The sets of `rollup(a, b)` in plan order: (a, b), (a), ().
  expect_identical(digits(quote(grouping_bit(b))), c("0", "1", "1"))
  expect_identical(digits(quote(grouping_id(a, b))), c("0", "1", "3"))
})

test_that("one helper that does not reach the SQL sends the whole summary", {
  source <- dbplyr::tbl_lazy(
    aggregate_input(), con = dbplyr::simulate_postgres()
  )
  rendered <- function(..., .grouping = rollup(a, b)) {
    as.character(dbplyr::sql_render(summarize_with_margins(
      source, ..., .grouping = {{ .grouping }}
    )))
  }
  portable <- list(
    beside = rendered(kept = grouping_bit(a), lost = c(grouping_bit(b))),
    within = rendered(y = grouping_bit(a) + c(grouping_bit(b))),
    across = rendered(dplyr::across(
      v, list(kept = ~ grouping_bit(b), lost = ~ c(grouping_bit(b)))
    )),
    unnamed = rendered(c(grouping_bit(b))),
    aggregate = rendered(
      y = round(quantile(v, 0.5, na.rm = TRUE), grouping_bit(b))
    ),
    ten = rendered(
      lost = c(grouping_bit(b)),
      !!!rlang::set_names(
        rep(list(quote(grouping_bit(b))), 9L), paste0("kept", 1:9)
      )
    ),
    # A plan with one set has no union, and its helper is the constant.
    one_set = rendered(y = c(grouping_bit(b)), .grouping = grouping_set(a, b))
  )
  for (sql in portable) {
    expect_no_match(sql, "GROUPING", fixed = TRUE)
  }
})

test_that("a helper that reaches the SQL stays on one grouping-sets query", {
  source <- dbplyr::tbl_lazy(
    aggregate_input(), con = dbplyr::simulate_postgres()
  )
  rendered <- function(...) {
    as.character(dbplyr::sql_render(summarize_with_margins(
      source, ..., .grouping = rollup(a, b)
    )))
  }
  native <- list(
    flag = rendered(y = grouping_bit(b)),
    plus = rendered(y = grouping_bit(b) + 1L),
    subject = rendered(y = dplyr::case_match(
      grouping_bit(b), 1L ~ "m", .default = "d"
    )),
    across = rendered(dplyr::across(
      v, list(flag = ~ grouping_bit(b), twice = ~ grouping_bit(b) * 2L)
    )),
    literal = rendered(y = paste0("it's '", grouping_bit(b), "' /*")),
    # `c()` around constants alone holds no helper to lose.
    constant = rendered(y = grouping_bit(b) %in% c(0L, 5L)),
    rounded = rendered(y = round(grouping_bit(b) / 4, 1L)),
    quosure = rendered(y = grouping_bit(b), z = local(rlang::quo(v + 1)))
  )
  for (sql in native) {
    expect_length(gregexpr("GROUPING SETS", sql, fixed = TRUE)[[1L]], 1L)
    expect_match(sql, "GROUPING SETS", fixed = TRUE)
    expect_match(sql, "GROUPING(\"b\")", fixed = TRUE)
    expect_no_match(sql, "UNION ALL", fixed = TRUE)
    expect_no_match(sql, "marginplyr_helper", fixed = TRUE)
  }
})

test_that("a summary whose translation raises keeps the native diagnostic", {
  source <- dbplyr::tbl_lazy(
    aggregate_input(), con = dbplyr::simulate_postgres()
  )
  # A position of `substr()` is refused whether or not another helper in the
  # call fails to reach the SQL (#1978).
  for (dots in list(
    rlang::exprs(y = substr(max(a), 1L, grouping_bit(b))),
    rlang::exprs(y = substr(max(a), 1L, grouping_bit(b)),
                 z = c(grouping_bit(b)))
  )) {
    query <- summarize_with_margins(source, !!!dots, .grouping = rollup(a, b))
    error <- expect_error(
      dbplyr::sql_render(query), "`stop` must be a whole number", fixed = TRUE
    )
    expect_identical(
      conditionCall(error)[[4L]], dbplyr::sql("GROUPING(\"b\")")
    )
  }
})

test_that("choosing the adapter reports and evaluates nothing of its own", {
  source <- dbplyr::tbl_lazy(
    aggregate_input(), con = dbplyr::simulate_postgres()
  )
  # The translation coerces the digits to `NA` with a warning where the helper
  # is SQL; the query the caller gets holds constants and raises none.
  expect_silent(summarize_with_margins(
    source, y = round(sum(v, na.rm = TRUE), grouping_bit(b)),
    .grouping = rollup(a, b)
  ))

  evaluated <- 0L
  count <- function() {
    evaluated <<- evaluated + 1L
    2
  }
  summarize_with_margins(
    source, y = grouping_bit(b) * local(count()), .grouping = rollup(a, b)
  )
  expect_identical(evaluated, 1L)

  # dbplyr reports a dropped missing value once a session, as it renders, and
  # not at all where `TESTTHAT` is set.
  withr::local_envvar(TESTTHAT = "")
  rlang::reset_warning_verbosity("dbplyr_check_na_rm")
  expect_silent(query <- summarize_with_margins(
    source, y = sum(v) * grouping_bit(b), .grouping = rollup(a, b)
  ))
  expect_warning(dbplyr::sql_render(query), "Missing values are always removed")
  query <- expect_silent(summarize_with_margins(
    source,
    y = str_like(max(a, na.rm = TRUE), "x", ignore_case = TRUE),
    z = grouping_bit(b), .grouping = rollup(a, b)
  ))
  expect_warning(dbplyr::sql_render(query), "ignore_case")
})

test_that("a summary's warning is reported once when a helper picks portable", {
  source <- dbplyr::tbl_lazy(
    aggregate_input(), con = dbplyr::simulate_postgres()
  )
  evaluated <- 0L
  warn <- function() {
    evaluated <<- evaluated + 1L
    warning("raised by every evaluation", call. = FALSE)
    1
  }
  messages <- character()
  withCallingHandlers(
    summarize_with_margins(
      source, s = sum(v, na.rm = TRUE) * local(warn()), y = c(grouping_bit(b)),
      .grouping = rollup(a, b)
    ),
    warning = function(cnd) {
      messages <<- c(messages, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    }
  )
  # The translation that picks the adapter evaluates the summary once, and
  # each of the three sets once more (ADR 0021).
  expect_identical(messages, "raised by every evaluation")
  expect_identical(evaluated, 4L)
})
