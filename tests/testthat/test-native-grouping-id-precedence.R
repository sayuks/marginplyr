# A multi-column `grouping_id()` is the whole bit mask to the expression around
# it (ADR 0009), on native grouping sets as everywhere else (#1569). Expected
# values are R arithmetic over masks written out by hand from the plan, never
# a value marginplyr computes.

precedence_input <- function() {
  data.frame(
    g = "k", a = c("x", "x", "y", "y"), b = c("p", "q", "p", "q"), v = 1:4
  )
}

# `grouping_sets(a, b)` has the masks 1 (a kept, set 1) and 2 (b kept, set 2),
# so no case divides by zero. With `g` fixed by
# `.by`, `grouping_id(g, a, b)` carries a zero most-significant bit and the
# same values.
precedence_masks <- c(`1` = 1, `2` = 2)

# Each case is written over `m`, which stands for the mask. The caller's
# expression is the case with `grouping_id()` in place of `m`; the expected
# value is the case evaluated in R with `m` bound to the mask.
precedence_cases <- list(
  add_right = quote(m + 10L), add_left = quote(10L + m),
  sub_right = quote(m - 10L), sub_left = quote(3L - m),
  mul_right = quote(m * 10L), mul_left = quote(10L * m),
  div_right = quote(m / 2), div_left = quote(6 / m),
  idiv_right = quote(m %/% 2L), idiv_left = quote(7L %/% m),
  mod_right = quote(m %% 2L), mod_left = quote(7L %% m),
  pow_right = quote(m^2L), pow_left = quote(2L^m),
  negate = quote(-m), caller_parens = quote((m) * 10L)
)

precedence_dots <- function(helper) {
  lapply(precedence_cases, function(case) {
    do.call(substitute, list(case, list(m = helper)))
  })
}

test_that("native grouping_id() arithmetic evaluates the whole mask", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, precedence_input(), "precedence_input")

  for (helper in list(quote(grouping_id()), quote(grouping_id(g, a, b)))) {
    query <- summarize_with_margins(
      source, total = sum(v), scaled = sum(v) * !!helper,
      !!!precedence_dots(helper),
      .by = g, .grouping = grouping_sets(a, b), .id = "id"
    )
    result <- dplyr::arrange(dplyr::collect(query), id)
    mask <- precedence_masks[as.character(result$id)]
    expect_identical(unname(mask), c(1, 1, 2, 2))
    for (name in names(precedence_cases)) {
      expected <- eval(precedence_cases[[name]], list(m = unname(mask)))
      expect_equal(result[[name]], expected, info = name)
    }
    expect_equal(result$scaled, result$total * unname(mask))
  }
})

test_that("rendered PostgreSQL SQL groups the mask inside caller arithmetic", {
  source <- dbplyr::tbl_lazy(
    precedence_input(), con = dbplyr::simulate_postgres()
  )
  query <- summarize_with_margins(
    source, weight = grouping_id() * 10L, depth = 3L - grouping_id(),
    negate = -grouping_id(),
    .grouping = rollup(a, b)
  )
  sql <- as.character(dbplyr::sql_render(query))
  mask <- "(GROUPING(\"a\") * 2. + GROUPING(\"b\"))"
  expect_match(sql, paste0(mask, " * 10 AS \"weight\""), fixed = TRUE)
  expect_match(sql, paste0("3 - ", mask, " AS \"depth\""), fixed = TRUE)
  expect_match(sql, paste0("-", mask, " AS \"negate\""), fixed = TRUE)
})

test_that("bare masks and one-term helpers keep their native values and type", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, precedence_input(), "precedence_kept")

  # `rollup(a, b)` has the masks 0, 1 and 3 in set order.
  query <- summarize_with_margins(
    source,
    level = grouping_id(), fixed = grouping_id(g, a, b),
    bit = grouping_bit(b), bit_left = 3L - grouping_bit(b),
    one = grouping_id(b) * 10L, fixed_bit = grouping_bit(g) * 10L,
    .by = g, .grouping = rollup(a, b), .id = "id"
  )
  kept <- c("level", "fixed", "bit", "bit_left", "one", "fixed_bit")
  result <- dplyr::distinct(
    dplyr::collect(query), id, dplyr::across(dplyr::all_of(kept))
  )
  result <- dplyr::arrange(result, id)
  expect_equal(result$level, c(0, 1, 3))
  expect_equal(result$fixed, c(0, 1, 3))
  expect_equal(result$bit, c(0, 1, 1))
  expect_equal(result$bit_left, c(3, 2, 2))
  expect_equal(result$one, c(0, 10, 10))
  expect_equal(result$fixed_bit, c(0, 0, 0))
  for (name in kept) {
    expect_type(result[[name]], "double")
  }
})

# On native grouping sets a multi-column mask is numeric, which PostgreSQL's
# bit operators refuse (#1897); `as.integer()` around the helper is the
# documented remedy, so it is held to the local result.
test_that("a bit operator on an integer-cast mask matches the local result", {
  input <- data.frame(a = c("x", "x", "y"), b = c("p", "q", "p"), v = 1:3)
  summarize_low <- function(source) {
    summarize_with_margins(
      source, n = sum(v, na.rm = TRUE),
      low = bitwAnd(as.integer(grouping_id(a, b)), 1L),
      .grouping = rollup(a, b)
    )
  }
  local <- summarize_low(input)
  # `rollup(a, b)` has the masks 0 (three detail rows), 1 (two `a` rows) and
  # 3 (the grand total), so their low bits are 0, 1 and 1.
  expect_identical(local$low, c(0L, 0L, 0L, 1L, 1L, 1L))

  sql <- as.character(dbplyr::sql_render(summarize_low(
    dbplyr::tbl_lazy(input, con = dbplyr::simulate_postgres())
  )))
  expect_match(
    sql,
    paste(
      postgres_cast('(GROUPING("a") * 2. + GROUPING("b"))', "INTEGER"), "& 1"
    ),
    fixed = TRUE
  )

  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  remote <- dplyr::collect(summarize_low(
    dplyr::copy_to(con, input, "bit_mask_input")
  ))
  expect_equal(
    dplyr::arrange(remote, a, b), dplyr::arrange(local, a, b),
    ignore_attr = TRUE
  )
})

# A weight's decimal digits become the mask's, and show where a caller turns
# the mask into text (#2126).
test_that("the text of a native mask is the text of a local integer", {
  skip_if_suggest_absent("duckdb", "DBI")
  skip_if_suggest_absent("stringr")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  input <- data.frame(
    g = c("a", "a", "b"), k = c("x", "y", "x"), v = c(1, 2, 4)
  )
  source <- dplyr::copy_to(con, input, "mask_text_input")
  sorted <- function(result) {
    result <- as.data.frame(dplyr::collect(result))
    result[do.call(order, unname(as.list(result))), , drop = FALSE]
  }
  texts <- function(data) {
    summarize_with_margins(
      data,
      pasted = paste0(max(g), grouping_id(g, k)),
      joined = stringr::str_c(max(g), grouping_id(g, k)),
      cast = as.character(grouping_id(g, k)),
      .grouping = rollup(g, k)
    )
  }
  native <- texts(source)
  expect_match(
    as.character(dbplyr::sql_render(native)), "GROUPING SETS", fixed = TRUE
  )
  native <- sorted(native)
  expect_equal(native, sorted(texts(input)), ignore_attr = TRUE)
  # `rollup(g, k)` has the masks 0 (three detail rows), 1 (one row per `g`)
  # and 3 (the grand total).
  expect_identical(sort(native$cast), c("0", "0", "0", "1", "1", "3"))
  expect_identical(
    sort(native$pasted), c("a0", "a0", "a1", "b0", "b1", "b3")
  )

  scaled <- function(...) {
    summarize_with_margins(
      source, y = as.character(grouping_id(g, k) * 1.5),
      .grouping = rollup(g, k), ...
    )
  }
  portable <- scaled(.id = "id", .duplicates = "keep")
  expect_no_match(
    as.character(dbplyr::sql_render(portable)), "GROUPING SETS", fixed = TRUE
  )
  expect_identical(
    sort(dplyr::collect(scaled())$y), sort(dplyr::collect(portable)$y)
  )
})

test_that("a mask weight is a numeric literal with no decimal digit", {
  render <- function(con, columns, ...) {
    input <- as.data.frame(
      stats::setNames(rep(list("x"), length(columns)), columns)
    )
    as.character(dbplyr::sql_render(summarize_with_margins(
      dbplyr::tbl_lazy(input, con = con), ...
    )))
  }
  sql <- render(
    dbplyr::simulate_postgres(), c("a", "b"),
    level = grouping_id(a, b), half = grouping_id(a, b) / 2L,
    .grouping = rollup(a, b)
  )
  mask <- "(GROUPING(\"a\") * 2. + GROUPING(\"b\"))"
  expect_match(sql, paste0(mask, " AS \"level\""), fixed = TRUE)
  expect_match(sql, paste0(mask, " / 2 AS \"half\""), fixed = TRUE)

  # The widest mask, whose first weight is 2^30.
  columns <- paste0("c", 1:31)
  sql <- render(
    dbplyr::simulate_postgres(), columns, level = grouping_id(),
    .grouping = rollup(dplyr::all_of(columns))
  )
  expect_match(sql, "(GROUPING(\"c1\") * 1073741824. + ", fixed = TRUE)
})
