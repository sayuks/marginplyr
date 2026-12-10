sf_relation_points <- function(...) {
  sf::st_sfc(lapply(list(...), sf::st_point), crs = 4326)
}

# `g`, `h`, `v`, `geometry` and a second geometry `pt`, each backing.
sf_relation_inputs <- function(geometries = c("geometry", "pt")) {
  source <- sf::st_sf(
    g = c("a", "a", "b"), h = c("x", "x", "x"), v = c(1, 2, 4),
    geometry = sf_relation_points(c(0, 0), c(1, 0), c(2, 1))
  )
  source$pt <- sf_relation_points(c(9, 9), c(9, 9), c(8, 8))
  source <- source[c("g", "h", "v", geometries)]
  list(df = source, tbl = sf::st_as_sf(dplyr::as_tibble(source)))
}

sf_relation_attributes <- function(x) {
  names(x)[!vapply(x, inherits, logical(1), "sfc")]
}

expect_relation_names <- function(result, expected, info = NULL) {
  expect_s3_class(result, "sf")
  expect_identical(sf_relation_attributes(result), expected, info = info)
  expect_identical(names(attr(result, "agr")), expected, info = info)
}

test_that("a single-set sf summary's relation names its columns", {
  skip_if_suggest_absent("sf")
  for (backing in c("df", "tbl")) {
    data <- sf_relation_inputs("geometry")[[backing]]
    result <- summarize_with_margins(
      data, a = sf::st_union(geometry),
      c = sf::st_centroid(sf::st_union(geometry)), n = sum(v), .by = g
    )
    expect_relation_names(result, c("g", "n"), info = backing)
    # sf's own `rename()` refuses a stale relation; what it then names is
    # sf's.
    expect_no_error(dplyr::rename(result, G = g, N = n))
  }
})

test_that("an sf summary's relation names its columns behind a geometry", {
  skip_if_suggest_absent("sf")
  for (backing in c("df", "tbl")) {
    two <- sf_relation_inputs()[[backing]]
    one <- sf_relation_inputs("geometry")[[backing]]
    expect_relation_names(
      summarize_with_margins(
        two, u = sf::st_union(geometry), n = sum(v), p = share_of_total(n),
        .by = pt, .grouping = rollup(g)
      ),
      c("g", "n", "p"), info = backing
    )
    expect_relation_names(
      summarize_with_margins(
        one, a = sf::st_union(geometry),
        c = sf::st_centroid(sf::st_union(geometry)), n = sum(v),
        p = share_of_total(n), .grouping = rollup(g)
      ),
      c("g", "n", "p"), info = backing
    )
    expect_relation_names(
      summarize_with_margins(
        two, u = sf::st_union(geometry), n = sum(v), .by = c(pt, g)
      ),
      c("g", "n"), info = backing
    )
  }
})

test_that("an sf expansion's relation names its columns behind a geometry", {
  skip_if_suggest_absent("sf")
  source <- tibble::tibble(
    g = c("a", "a", "b", "b"),
    geometry = sf_relation_points(c(0, 0), c(1, 0), c(2, 0), c(3, 1)),
    h = c("x", "y", "x", "y"),
    pt = sf_relation_points(c(9, 9), c(9, 9), c(8, 8), c(8, 8)),
    v = c(1, 2, 4, 8)
  )
  inputs <- list(
    df = sf::st_sf(as.data.frame(source), sfc_last = FALSE),
    tbl = sf::st_as_sf(source, sf_column_name = "geometry")
  )
  for (backing in names(inputs)) {
    for (grouping in list(rollup(g), rollup(g, h))) {
      expect_relation_names(
        expand_with_margins(inputs[[backing]], .grouping = grouping),
        c("g", "h", "v"), info = backing
      )
    }
  }
})

test_that("a single-set sf expansion keeps native mutate()'s relation values", {
  skip_if_suggest_absent("sf")
  for (backing in c("df", "tbl")) {
    data <- sf::st_set_agr(
      sf_relation_inputs("geometry")[[backing]],
      c(g = "identity", h = "constant", v = "aggregate")
    )
    for (sort in c("none", "first", "last")) {
      for (call in list(
        list(.grouping = grouping_sets(g)), list(.by = "g"), list()
      )) {
        native <- if (is.null(call$.by)) {
          dplyr::mutate(data)
        } else {
          dplyr::mutate(data, .by = g)
        }
        result <- do.call(
          expand_with_margins, c(list(data), call, list(.sort = sort))
        )
        info <- paste(backing, sort, names(call))
        expect_identical(sf::st_agr(result), sf::st_agr(native), info = info)
      }
    }
  }
})
