# A lazy Margin result is one relation to whatever reads it next, so a set
# operation that reads it as an operand returns what the same operation
# returns over a stored copy of its rows, in either position (#1853).

# The rows of a set operation, sorted, or "error" when the engine refuses it:
# SQLite has no INTERSECT ALL or EXCEPT ALL, over a stored table either.
set_operation_rows <- function(query) {
  rows <- tryCatch(as.data.frame(dplyr::collect(query)),
                   error = function(error) NULL)
  if (is.null(rows)) {
    return("error")
  }
  # RSQLite types an empty derived column from no declaration, as logical;
  # ADR 0031 promises a type to the direct result only.
  if (nrow(rows) == 0L) {
    return(names(rows))
  }
  rows <- rows[do.call(order, c(unname(as.list(rows)), na.last = TRUE)), ,
               drop = FALSE]
  rownames(rows) <- NULL
  rows
}

# Every set verb and its `all = TRUE` form with `result` on the right, on the
# left and on both sides, each equal to the same call over `stored`.
expect_set_ops_match_stored <- function(result, stored, peer) {
  verbs <- list(union = dplyr::union, intersect = dplyr::intersect,
                setdiff = dplyr::setdiff)
  for (verb in names(verbs)) {
    for (all in c(FALSE, TRUE)) {
      apply_verb <- function(x, y) verbs[[verb]](x, y, all = all)
      cases <- list(
        right = list(apply_verb(peer, result), apply_verb(peer, stored)),
        left = list(apply_verb(result, peer), apply_verb(stored, peer)),
        both = list(apply_verb(result, result), apply_verb(stored, stored))
      )
      for (position in names(cases)) {
        expect_identical(
          set_operation_rows(cases[[position]][[1L]]),
          set_operation_rows(cases[[position]][[2L]]),
          info = paste0(verb, "(all = ", all, "), result ", position)
        )
      }
    }
  }
}

# Each call reads `source` from the test that evaluates it.
compound_result_calls <- rlang::exprs(
  rollup_g = summarize_with_margins(
    source, s = sum(x, na.rm = TRUE), .grouping = rollup(g)
  ),
  rollup_gk = summarize_with_margins(
    source, s = sum(x, na.rm = TRUE), .grouping = rollup(g, k)
  ),
  cube_gk = summarize_with_margins(
    source, s = sum(x, na.rm = TRUE), .grouping = cube(g, k)
  ),
  missing_label = summarize_with_margins(
    source, s = sum(x, na.rm = TRUE), .grouping = rollup(g, k),
    .margin_label = NULL
  ),
  by = summarize_with_margins(
    source, s = sum(x, na.rm = TRUE), .grouping = rollup(k), .by = g
  ),
  share = summarize_with_margins(
    source, s = sum(x, na.rm = TRUE), p = share_of_total(s),
    .grouping = rollup(g, k), .check_share_source = FALSE
  ),
  expansion = expand_with_margins(source, .grouping = rollup(g, k)),
  expansion_id = expand_with_margins(
    source, .grouping = rollup(g, k), .id = "set"
  ),
  expansion_one_set = expand_with_margins(
    source, .grouping = grouping_sets(c(g, k))
  )
)

test_that("a SQLite Margin result is one operand of a set operation", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  data <- data.frame(g = rep(c("a", "b"), each = 2L), k = rep(1:2, 2L),
                     x = c(1, 2, 3, 4))
  source <- dplyr::copy_to(con, data, "facts")
  shapes <- lapply(compound_result_calls, eval, envir = environment())

  # The issue's worked example: seven rows, each set verb by hand.
  rollup <- shapes$rollup_gk
  peer <- dplyr::copy_to(con, dplyr::collect(rollup), "rollup_peer")
  expect_identical(nrow(dplyr::collect(rollup)), 7L)
  expect_identical(nrow(dplyr::collect(dplyr::setdiff(peer, rollup))), 0L)
  expect_identical(nrow(dplyr::collect(dplyr::setdiff(rollup, rollup))), 0L)
  expect_identical(nrow(dplyr::collect(dplyr::union(peer, rollup))), 7L)
  expect_identical(nrow(dplyr::collect(dplyr::union(rollup, rollup))), 7L)
  expect_identical(nrow(dplyr::collect(dplyr::intersect(peer, rollup))), 7L)

  for (shape in names(shapes)) {
    result <- shapes[[shape]]
    rows <- dplyr::collect(result)
    stored <- dplyr::copy_to(con, rows, paste0("stored_", shape))
    # A peer holding some of the result's rows, two of them twice.
    peer <- dplyr::copy_to(
      con, rbind(rows[seq_len(2L), , drop = FALSE],
                 rows[seq_len(2L), , drop = FALSE],
                 rows[nrow(rows), , drop = FALSE]),
      paste0("peer_", shape)
    )
    expect_set_ops_match_stored(result, stored, peer)
    expect_set_ops_match_stored(
      dplyr::select(result, dplyr::all_of(names(rows))), stored, peer
    )
    expect_set_ops_match_stored(dplyr::collapse(result), stored, peer)
  }
})

test_that("a generic SQL Margin result is one operand of a set operation", {
  skip_if_suggest_absent("duckdb", "DBI")
  duck <- duckdb_test_connection(dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(duck, shutdown = TRUE), add = TRUE)
  data <- data.frame(g = rep(c("a", "b"), each = 2L), k = rep(1:2, 2L),
                     x = c(1, 2, 3, 4))
  DBI::dbWriteTable(duck, "facts", data)
  con <- generic_forwarding_connection(duck)
  source <- dplyr::tbl(con, "facts")
  shapes <- lapply(compound_result_calls, eval, envir = environment())

  rollup <- shapes$rollup_gk
  rows <- dplyr::collect(rollup)
  DBI::dbWriteTable(duck, "rollup_peer", as.data.frame(rows))
  peer <- dplyr::tbl(con, "rollup_peer")
  expect_identical(nrow(rows), 7L)
  expect_identical(nrow(dplyr::collect(dplyr::union(peer, rollup))), 7L)
  expect_identical(nrow(dplyr::collect(dplyr::union(rollup, rollup))), 7L)

  for (shape in names(shapes)) {
    result <- shapes[[shape]]
    rows <- as.data.frame(dplyr::collect(result))
    DBI::dbWriteTable(duck, paste0("stored_", shape), rows)
    DBI::dbWriteTable(
      duck, paste0("peer_", shape),
      rbind(rows[seq_len(2L), , drop = FALSE],
            rows[seq_len(2L), , drop = FALSE],
            rows[nrow(rows), , drop = FALSE])
    )
    stored <- dplyr::tbl(con, paste0("stored_", shape))
    peer <- dplyr::tbl(con, paste0("peer_", shape))
    expect_set_ops_match_stored(result, stored, peer)
  }
})

test_that("a DuckDB Margin result is one operand of a set operation", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection(dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  data <- data.frame(g = rep(c("a", "b"), each = 2L), k = rep(1:2, 2L),
                     x = c(1, 2, 3, 4))
  source <- dplyr::copy_to(con, data, "facts")
  shapes <- lapply(compound_result_calls, eval, envir = environment())

  for (shape in names(shapes)) {
    result <- shapes[[shape]]
    rows <- dplyr::collect(result)
    stored <- dplyr::copy_to(con, rows, paste0("stored_", shape))
    peer <- dplyr::copy_to(
      con, rbind(rows[seq_len(2L), , drop = FALSE],
                 rows[seq_len(2L), , drop = FALSE],
                 rows[nrow(rows), , drop = FALSE]),
      paste0("peer_", shape)
    )
    expect_set_ops_match_stored(result, stored, peer)
  }
})
