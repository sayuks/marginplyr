# Shared public acceptance for DuckDB and the live PostgreSQL runner. A share
# over a single-precision summary divides operands of one precision, so a value
# divided by itself is exactly 1 (#1887). `type` is the dialect's spelling of a
# four-byte float column. DuckDB sums FLOAT to DOUBLE, so only `max()` keeps
# the source type there.
expect_float4_share_exact <- function(con, type) {
  float4_source <- function(name, values) {
    DBI::dbExecute(con, paste0("DROP TABLE IF EXISTS ", name))
    DBI::dbExecute(con, paste0(
      "CREATE TEMPORARY TABLE ", name, " (g VARCHAR(1), h VARCHAR(1), r ",
      type, ")"
    ))
    DBI::dbExecute(con, paste0("INSERT INTO ", name, " VALUES ", values))
    dplyr::tbl(con, name)
  }
  # `s` names the preceding summary in each contextual helper, which codetools
  # reads as an unbound variable inside the quoted call.
  # nolint start: object_usage_linter.
  shares <- list(
    parent = rlang::exprs(p = share_of_parent(s)),
    total = rlang::exprs(p = share_of_total(s))
  )
  # nolint end
  collect_shares <- function(result) {
    result <- as.data.frame(dplyr::collect(result))
    stats::setNames(result$p, paste(result$g, result$h, sep = "/"))
  }
  parent_shares <- function(remote) {
    collect_shares(summarize_with_margins(
      remote, s = sum(.data$r, na.rm = TRUE), !!!shares$parent,
      .grouping = rollup(dplyr::all_of(c("g", "h"))), .margin_label = "Total"
    ))
  }

  remote <- float4_source(
    "float4_share_source",
    "('a', 'x', 1000001), ('a', 'y', 3), ('b', 'x', 1000001)"
  )
  parent <- parent_shares(remote)
  testthat::expect_identical(parent[["b/x"]], 1)
  testthat::expect_equal(
    parent[["a/x"]], 1000001 / 1000004, tolerance = 1e-12
  )
  total <- collect_shares(summarize_with_margins(
    remote, s = sum(.data$r, na.rm = TRUE), !!!shares$total,
    .by = dplyr::all_of("g"), .grouping = rollup(dplyr::all_of("h")),
    .margin_label = "Total"
  ))
  testthat::expect_identical(total[["b/x"]], 1)
  testthat::expect_identical(total[c("a/Total", "b/Total")],
                             c(`a/Total` = 1, `b/Total` = 1))

  maximum <- collect_shares(summarize_with_margins(
    remote, s = max(.data$r, na.rm = TRUE), !!!shares$parent,
    .grouping = rollup(dplyr::all_of(c("g", "h"))), .margin_label = "Total"
  ))
  testthat::expect_identical(
    maximum[c("a/x", "b/x", "a/Total")],
    c(`a/x` = 1, `b/x` = 1, `a/Total` = 1)
  )

  parent <- parent_shares(float4_source(
    "float4_share_fractional",
    "('a', 'x', 0.7), ('b', 'x', 9999995)"
  ))
  testthat::expect_identical(parent[c("a/x", "b/x")], c(`a/x` = 1, `b/x` = 1))
}
