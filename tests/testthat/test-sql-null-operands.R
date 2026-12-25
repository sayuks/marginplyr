# Each call beside the values it gives `v` = 1, 2, 4.
sql_null_operand_calls <- function() {
  list(
    list(quote(coalesce(NULL, v)), c(1, 2, 4)),
    list(quote(coalesce(v, NULL)), c(1, 2, 4)),
    list(quote(dplyr::if_else(v > 1, NULL, v)), c(1, NA, NA)),
    list(quote(NULL - v), c(NA_real_, NA_real_, NA_real_))
  )
}

expect_null_operands_before <- function(con, name) {
  data <- stats::setNames(
    data.frame(key = c("a", "b", "c"), v = c(1, 2, 4)), c(name, "v")
  )
  source <- dplyr::copy_to(con, data, "null_operands", overwrite = TRUE)
  for (call in sql_null_operand_calls()) {
    query <- summarize_with_margins(
      dplyr::mutate(source, w = !!call[[1L]]),
      x = !!quote(max(w, na.rm = TRUE)),
      .grouping = rollup(tidyselect::all_of(name))
    )
    result <- dplyr::collect(query)
    position <- match(c("a", "b", "c"), result[[name]])
    expect_equal(as.double(result$x)[position], call[[2L]],
                 info = paste(name, deparse(call[[1L]])))
  }
}

test_that("SQLite keeps a NULL operand in a step before a Margin verb", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  for (name in c("true", "FALSE", ".env")) {
    expect_null_operands_before(con, name)
  }
})

test_that("DuckDB keeps a NULL operand in a step before a Margin verb", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  expect_null_operands_before(con, ".env")
})

test_that("SQLite keeps a NULL operand in and after a summary by a word", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  for (name in c("true", "FALSE")) {
    data <- stats::setNames(
      data.frame(key = c("a", "b", "c"), v = c(1, 2, 4)), c(name, "v")
    )
    source <- dplyr::copy_to(con, data, "null_operands", overwrite = TRUE)
    grouping <- quote(rollup(tidyselect::all_of(name)))
    for (call in sql_null_operand_calls()) {
      inside <- do.call(
        substitute, list(call[[1L]], list(v = quote(max(v, na.rm = TRUE))))
      )
      results <- list(
        inside = summarize_with_margins(
          source, x = !!inside, .grouping = !!grouping
        ),
        after = dplyr::mutate(
          summarize_with_margins(
            source, v = max(v, na.rm = TRUE), .grouping = !!grouping
          ),
          x = !!call[[1L]]
        )
      )
      # The Grand total's maximum is 4, as the last group's is.
      expected <- call[[2L]][c(1L, 2L, 3L, 3L)]
      for (at in names(results)) {
        result <- dplyr::collect(results[[at]])
        position <- order(match(result[[name]], c("a", "b", "c", "Total")))
        expect_equal(as.double(result$x)[position], expected,
                     info = paste(name, at, deparse(call[[1L]])))
      }
    }
  }
})
