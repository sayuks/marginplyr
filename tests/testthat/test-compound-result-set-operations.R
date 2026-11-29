# A lazy Margin result is one relation to whatever reads it next, so a set
# operation that reads it as an operand returns what the same operation
# returns over a stored copy of its rows, in either position (#1853).

# The rows of a set operation, sorted, or where the engine refuses it, the
# error's class beside the message of the cause it ends in: SQLite has no
# INTERSECT ALL or EXCEPT ALL, over a stored table either, and refuses both as
# `near "ALL": syntax error` under dbplyr's collect error.
set_operation_rows <- function(query) {
  rows <- tryCatch(as.data.frame(dplyr::collect(query)),
                   error = identity)
  if (inherits(rows, "error")) {
    cause <- rows
    while (inherits(cause$parent, "condition")) {
      cause <- cause$parent
    }
    return(list(class = class(rows), cause = conditionMessage(cause)))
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
  duplicates_keep = summarize_with_margins(
    source, s = sum(x, na.rm = TRUE), .grouping = grouping_sets(g, g, c()),
    .duplicates = "keep"
  ),
  expansion = expand_with_margins(source, .grouping = rollup(g, k)),
  expansion_id = expand_with_margins(
    source, .grouping = rollup(g, k), .id = "set"
  ),
  expansion_one_set = expand_with_margins(
    source, .grouping = grouping_sets(c(g, k))
  )
)

# The rows every test below summarises.
compound_source_rows <- function() {
  data.frame(g = rep(c("a", "b"), each = 2L), k = rep(1:2, 2L),
             x = c(1, 2, 3, 4))
}

# Each of `compound_result_calls` over `source`, by name.
compound_shapes <- function(source) {
  lapply(compound_result_calls, eval, envir = environment())
}

# Each result in `shapes`, and each of `forms(result)`, held to
# `expect_set_ops_match_stored()` against its collected rows and a peer holding
# some of them, two of them twice. `store(rows, name)` writes each and answers
# the stored table.
expect_shapes_match_stored <- function(shapes, store,
                                       forms = function(result) list(result)) {
  for (shape in names(shapes)) {
    rows <- as.data.frame(dplyr::collect(shapes[[shape]]))
    stored <- store(rows, paste0("stored_", shape))
    peer <- store(
      rbind(rows[seq_len(2L), , drop = FALSE],
            rows[seq_len(2L), , drop = FALSE],
            rows[nrow(rows), , drop = FALSE]),
      paste0("peer_", shape)
    )
    for (form in forms(shapes[[shape]])) {
      expect_set_ops_match_stored(form, stored, peer)
    }
  }
}

test_that("a SQLite Margin result is one operand of a set operation", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  shapes <- compound_shapes(
    dplyr::copy_to(con, compound_source_rows(), "facts")
  )

  # The issue's worked example: seven rows, each set verb by hand.
  rollup <- shapes$rollup_gk
  peer <- dplyr::copy_to(con, dplyr::collect(rollup), "rollup_peer")
  expect_identical(nrow(dplyr::collect(rollup)), 7L)
  expect_identical(nrow(dplyr::collect(dplyr::setdiff(peer, rollup))), 0L)
  expect_identical(nrow(dplyr::collect(dplyr::setdiff(rollup, rollup))), 0L)
  expect_identical(nrow(dplyr::collect(dplyr::union(peer, rollup))), 7L)
  expect_identical(nrow(dplyr::collect(dplyr::union(rollup, rollup))), 7L)
  expect_identical(nrow(dplyr::collect(dplyr::intersect(peer, rollup))), 7L)

  expect_shapes_match_stored(
    shapes,
    store = function(rows, name) dplyr::copy_to(con, rows, name),
    forms = function(result) {
      list(result, dplyr::select(result, dplyr::all_of(colnames(result))),
           dplyr::collapse(result))
    }
  )
})

test_that("a generic SQL Margin result is one operand of a set operation", {
  skip_if_suggest_absent("duckdb", "DBI")
  duck <- duckdb_test_connection(dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(duck, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(duck, "facts", compound_source_rows())
  con <- generic_forwarding_connection(duck)
  shapes <- compound_shapes(dplyr::tbl(con, "facts"))
  store <- function(rows, name) {
    DBI::dbWriteTable(duck, name, rows)
    dplyr::tbl(con, name)
  }

  rollup <- shapes$rollup_gk
  rows <- dplyr::collect(rollup)
  peer <- store(as.data.frame(rows), "rollup_peer")
  expect_identical(nrow(rows), 7L)
  expect_identical(nrow(dplyr::collect(dplyr::union(peer, rollup))), 7L)
  expect_identical(nrow(dplyr::collect(dplyr::union(rollup, rollup))), 7L)

  # Five rows, three of them distinct.
  kept <- shapes$duplicates_keep
  rows <- dplyr::collect(kept)
  peer <- store(as.data.frame(rows), "kept_peer")
  expect_identical(nrow(rows), 5L)
  expect_identical(nrow(dplyr::collect(dplyr::union(peer, kept))), 3L)
  expect_identical(nrow(dplyr::collect(dplyr::union(kept, kept))), 3L)

  expect_shapes_match_stored(shapes, store)
})

test_that("a DuckDB Margin result is one operand of a set operation", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection(dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  shapes <- compound_shapes(
    dplyr::copy_to(con, compound_source_rows(), "facts")
  )
  expect_shapes_match_stored(
    shapes, store = function(rows, name) dplyr::copy_to(con, rows, name)
  )
})
