# A summary's name is an output name on every input, so a name equal to a
# formal of the `summarise()` method the input dispatches to is never bound to
# that formal (#1892, #970). `.by` and `.groups` keep the Package conditions
# `?summarise_with_margins` documents for them.

# Every formal of `cls`'s `summarise()` method but `...`, read at test time so
# a formal a later release adds is walked too.
summarise_method_formals <- function(cls) {
  method <- utils::getS3method(
    "summarise", cls, envir = asNamespace("dplyr")
  )
  setdiff(names(formals(method)), "...")
}

# Each formal of `cls`'s method, written as a summary name on `source`, is
# either returned as that output or refused by its documented condition.
# `source` holds `g` with groups "a" (1, 2) and "b" (4) in `v`.
check_formal_summary_names <- function(source, cls, ...) {
  for (name in summarise_method_formals(cls)) {
    dots <- stats::setNames(rlang::quos(sum(.data$v)), name)
    call <- function() {
      summarize_with_margins(
        source, !!!dots, .grouping = rollup(tidyselect::all_of("g")), ...
      )
    }
    refusals <- c(
      .by = "reached `...` through a spliced or computed name",
      .groups = "has no `.groups` argument"
    )
    if (name %in% names(refusals)) {
      expect_error(
        call(), refusals[[name]], fixed = TRUE, class = "marginplyr_error"
      )
      next
    }
    result <- dplyr::collect(call())
    expect_identical(
      setdiff(names(result), c("k", "geometry")), c("g", name)
    )
    expect_equal(result[[name]][match(c("a", "b", "Total"), result$g)],
                 c(3, 4, 7))
  }
}

test_that("a data frame returns its method's formals as summaries", {
  source <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
  check_formal_summary_names(source, "data.frame")
  check_formal_summary_names(
    dplyr::group_by(cbind(k = "x", source), k), "grouped_df"
  )
})

test_that("sf returns its method's formals as summaries", {
  skip_if_suggest_absent("sf")
  source <- sf::st_sf(
    g = c("a", "a", "b"), v = c(1, 2, 4),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)), sf::st_point(c(1, 0)), sf::st_point(c(2, 0))
    )
  )
  expect_true(all(c(".dots", "do_union", "is_coverage") %in%
                    summarise_method_formals("sf")))
  check_formal_summary_names(source, "sf")
})

test_that("dtplyr returns its method's formals as summaries", {
  skip_if_suggest_absent("dtplyr")
  source <- dtplyr::lazy_dt(data.frame(g = c("a", "a", "b"), v = c(1, 2, 4)))
  check_formal_summary_names(source, "dtplyr_step")
})

test_that("SQLite returns its method's formals as summaries", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(
    con, data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
  )
  check_formal_summary_names(source, "tbl_lazy")
})

test_that("duckplyr returns its method's formals as summaries", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  source <- duckplyr::as_duckdb_tibble(
    data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
  )
  check_formal_summary_names(source, "duckplyr_df")
})

test_that("an sf summary named like sf's arguments is an output", {
  skip_if_suggest_absent("sf")
  geometry <- sf::st_sfc(
    sf::st_point(c(0, 0)), sf::st_point(c(1, 0)), sf::st_point(c(2, 0)),
    crs = 4326
  )
  frame <- data.frame(g = c("a", "a", "b"), value = c(1, 2, 4))
  sources <- list(
    data_frame = sf::st_sf(frame, geometry = geometry),
    tibble = sf::st_as_sf(dplyr::as_tibble(frame), geometry = geometry)
  )
  for (source in sources) {
    # sf consumes a literal `do_union` or `is_coverage` natively; here each is
    # a column.
    for (args in list(
      rlang::exprs(do_union = FALSE),
      rlang::exprs(is_coverage = TRUE),
      rlang::exprs(.dots = 1)
    )) {
      name <- names(args)
      result <- rlang::inject(
        summarise_with_margins(source, total = sum(value), !!!args)
      )
      expect_s3_class(result, "sf")
      expect_identical(result$total, 7)
      expect_identical(result[[name]], args[[1L]])

      result <- rlang::inject(summarise_with_margins(
        source, total = sum(value), !!!args, .grouping = rollup(g)
      ))
      expect_identical(result$g, c("a", "b", "Total"))
      expect_identical(result$total, c(3, 4, 7))
      expect_identical(result[[name]], rep(args[[1L]], 3L))
      expect_identical(
        as.integer(lengths(sf::st_geometry(result))), c(4L, 2L, 6L)
      )
      # A union of one point is a POINT, where a combination is a MULTIPOINT.
      expect_identical(
        as.character(sf::st_geometry_type(result)),
        c("MULTIPOINT", "POINT", "MULTIPOINT")
      )
    }

    result <- summarise_with_margins(
      source, total = sum(value), !!"do_union" := FALSE,
      .grouping = rollup(g)
    )
    expect_identical(result$do_union, rep(FALSE, 3L))

    result <- summarise_with_margins(
      source, total = sum(value), do_union = any(value > 2),
      .grouping = rollup(g)
    )
    expect_identical(result$do_union, c(FALSE, TRUE, TRUE))

    result <- summarise_with_margins(
      source, total = sum(value),
      dplyr::across(total, share_of_total, .names = "do_union"),
      .grouping = rollup(g)
    )
    expect_identical(result$total, c(3, 4, 7))
    expect_equal(result$do_union, c(3, 4, 7) / 7)
  }
})

# A share `across()` whose `.names` generates `.by` or `.groups` is an output
# on the lazy inputs whose method has those formals. `...` reaches each call.
check_share_names_like_formals <- function(source, ...) {
  keys_g <- rollup(tidyselect::all_of("g"))
  for (name in c(".by", ".groups")) {
    for (share in rlang::syms(c("share_of_total", "share_of_parent"))) {
      result <- dplyr::collect(summarize_with_margins(
        source, total = sum(.data$v, na.rm = TRUE),
        dplyr::across(tidyselect::all_of("total"), !!share, .names = name),
        .grouping = keys_g, ...
      ))
      expect_identical(names(result), c("g", "total", name))
      expect_equal(
        result[[name]][match(c("a", "b", "Total"), result$g)],
        c(0.65, 0.35, 1)
      )

      result <- dplyr::collect(summarize_with_margins(
        source, total = sum(.data$v, na.rm = TRUE),
        dplyr::across(tidyselect::all_of("total"), !!share, .names = name),
        .by = tidyselect::all_of("k"), .grouping = keys_g, ...
      ))
      expect_identical(names(result), c("k", "g", "total", name))
      keys <- paste(result$k, result$g)
      expect_equal(
        result[[name]][match(
          c("x a", "x b", "x Total", "y a", "y Total"), keys
        )],
        c(0.3, 0.7, 1, 1, 1)
      )
    }
  }
}

share_name_frame <- function() {
  data.frame(
    k = c("x", "x", "x", "y"), g = c("a", "a", "b", "a"), v = c(1, 2, 7, 10)
  )
}

test_that("dtplyr returns a share generated as `.by` or `.groups`", {
  skip_if_suggest_absent("dtplyr")
  check_share_names_like_formals(dtplyr::lazy_dt(share_name_frame()))
})

test_that("SQLite returns a share generated as `.by` or `.groups`", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # SQLite's dialect has every share source refused unless the caller
  # establishes it, whatever the output name.
  check_share_names_like_formals(
    dplyr::copy_to(con, share_name_frame()), .check_share_source = FALSE
  )
})
