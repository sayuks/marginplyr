# Live type/value acceptance runs in tools/postgres-typed-missing.R.
# Simulators exercise construction without a server. Semantic SQL assertions
# pin typed empty scalar results rather than byte-for-byte query formatting.
test_that("PostgreSQL missing dimensions retain a lazy type witness", {
  source <- dbplyr::lazy_frame(
    g = 1L, h = "a", value = 1, con = dbplyr::simulate_postgres()
  )
  source <- dplyr::mutate(source, g = as.Date(.data$g))
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  for (label in list(NULL, NA_character_)) {
    queries <- list(
      expand_with_margins(
        source, .grouping = rollup(g, h), .margin_label = label,
        .id = "set", .sort = "last"
      ),
      summarize_with_margins(
        source, amount = sum(.data$value),
        .grouping = rollup(g, g, h), .duplicates = "keep",
        .margin_label = label, .id = "set"
      )
    )
    expect_identical(last_sent_queries()$purpose, "result")
    for (query in queries) {
      sql <- as.character(dbplyr::sql_render(query))
      expect_match(sql, "UNION ALL", fixed = TRUE)
      expect_match(sql, '(SELECT "g" FROM (', fixed = TRUE)
      expect_match(sql, "WHERE (FALSE)", fixed = TRUE)
      expect_match(sql, postgres_cast('"g"', "DATE"), fixed = TRUE)
      expect_s3_class(query, "tbl_lazy")
    }
  }
})

test_that("PostgreSQL Parent keys retain types behind character displays", {
  source <- dbplyr::lazy_frame(
    g = 1L, h = "a", value = 1, con = dbplyr::simulate_postgres()
  )
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  query <- summarize_with_margins(
    source, amount = sum(.data$value), parent = share_of_parent(amount),
    .grouping = rollup(g, g, h), .duplicates = "keep",
    .check_share_source = FALSE, .id = "set"
  )
  expect_identical(last_sent_queries()$purpose, "result")
  sql <- as.character(dbplyr::sql_render(query))
  expect_match(sql, "UNION ALL", fixed = TRUE)
  expect_match(sql, "'Total'", fixed = TRUE)
  expect_match(sql, '(SELECT "g" FROM (', fixed = TRUE)
  expect_match(sql, "WHERE (FALSE)", fixed = TRUE)
})

# A native sorted summary relabels each labelled dimension in the SELECT that
# carries the ORDER BY, where a name inside an expression resolves to the FROM
# column (#1923). Only a missingness term over the cast reads what the result
# column displays.
test_that("PostgreSQL native order reads a labelled cast missingness", {
  source <- dbplyr::lazy_frame(
    g = 1L, h = "a", k = 1L, value = 1, con = dbplyr::simulate_postgres()
  )
  order_by <- function(...) {
    sql <- as.character(dbplyr::sql_render(summarize_with_margins(
      source, amount = sum(.data$value), ...
    )))
    sub(".*ORDER BY", "", sql)
  }
  # dbplyr parenthesises the cast and the test, so the opening ones are free.
  missing_cast <- function(column) {
    cast <- postgres_cast(sprintf('"%s"', column), "TEXT")
    paste0(gsub("([().*])", "\\\\\\1", cast), "\\)* IS NULL")
  }
  cast_g <- missing_cast("g")
  for (sort in c("last", "first")) {
    clause <- order_by(.grouping = rollup(g, h), .sort = sort)
    expect_match(clause, cast_g)
    expect_match(clause, missing_cast("h"))
  }
  # A missing label projects no cast, so the term has nothing to follow.
  clause <- order_by(
    .grouping = rollup(g), .sort = "last", .margin_label = NULL
  )
  expect_false(grepl("TEXT", clause, fixed = TRUE))
  # A fixed key is in every grouping set and is never relabelled.
  clause <- order_by(.grouping = rollup(g), .sort = "last", .by = k)
  expect_false(grepl(postgres_cast('"k"', "TEXT"), clause, fixed = TRUE))
  expect_match(clause, cast_g)
  # The portable adapter orders over the union's own character column.
  clause <- order_by(
    .grouping = rollup(g), .sort = "last", .duplicates = "keep"
  )
  expect_false(grepl("TEXT", clause, fixed = TRUE))
})
