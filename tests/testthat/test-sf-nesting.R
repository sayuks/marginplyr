test_that("nesting folds sf source cells with and without fixed keys", {
  skip_if_suggest_absent("sf")
  source <- sf::st_as_sf(
    data.frame(g = c("b", "a"), x = 1:2, y = 3:4),
    coords = c("x", "y")
  )
  before <- serialize(source, NULL)

  for (verb in list(nest_with_margins, nest_by_with_margins)) {
    for (fixed in c(FALSE, TRUE)) {
      result <- if (fixed) verb(source, .by = g) else verb(source)
      expect_identical(names(result), if (fixed) c("g", "data") else "data")
      expect_identical(nrow(result), if (fixed) 2L else 1L)
      expect_identical(
        vapply(result$data, nrow, integer(1)),
        if (fixed) c(1L, 1L) else 2L
      )
      for (i in seq_along(result$data)) {
        cell <- result$data[[i]]
        rows <- if (fixed) which(source$g == result$g[[i]]) else 1:2
        expect_identical(cell$geometry, source$geometry[rows])
        if (!fixed) expect_identical(cell$g, source$g)
      }
      expect_identical(serialize(source, NULL), before)
    }
  }
})

test_that("sf rollup cells retain original keys and geometry in Margin order", {
  skip_if_suggest_absent("sf")
  source <- sf::st_as_sf(
    data.frame(g = c("b", "a"), x = 1:2, y = 3:4),
    coords = c("x", "y")
  )
  before <- serialize(source, NULL)

  for (verb in list(nest_with_margins, nest_by_with_margins)) {
    for (id in c("set", "..1")) {
      result <- verb(
        source, .grouping = rollup(g), .keep = TRUE,
        .id = id, .sort = "last"
      )
      cells <- result$data
      expect_identical(names(result), c("g", id, "data"))
      expect_identical(result$g, c("a", "b", "Total"))
      expect_identical(result[[id]], c(1L, 1L, 2L))
      expect_identical(vapply(cells, nrow, integer(1)), c(1L, 1L, 2L))
      for (i in seq_along(cells)) {
        cell <- cells[[i]]
        rows <- list(2L, 1L, 1:2)[[i]]
        expect_identical(names(cell), c("g", "geometry"))
        expect_identical(cell$g, source$g[rows])
        expect_identical(cell$geometry, source$geometry[rows])
      }
      expect_identical(serialize(source, NULL), before)
    }
  }
})

test_that("sf rollup cells retain both geometries and their CRS", {
  skip_if_suggest_absent("sf")
  source <- sf::st_sf(
    g = "a",
    geometry = sf::st_sfc(sf::st_point(c(0, 0)), crs = 4326),
    other = sf::st_sfc(sf::st_point(c(1, 1)), crs = 3857)
  )
  before <- serialize(source, NULL)

  for (verb in list(nest_with_margins, nest_by_with_margins)) {
    for (id in c("..1", "set")) {
      result <- verb(source, .grouping = rollup(g), .id = id, .sort = "last")

      expect_named(result, c("g", id, "data"))
      expect_identical(result$g, c("a", "Total"))
      expect_identical(result[[id]], c(1L, 2L))
      for (cell in result$data) {
        expect_identical(nrow(cell), 1L)
        expect_identical(cell$geometry, source$geometry)
        expect_identical(cell$other, source$other)
      }
      expect_identical(serialize(source, NULL), before)
    }
  }
})

test_that("Margin-column placement keeps retained sf metadata valid", {
  skip_if_suggest_absent("sf")
  source <- sf::st_as_sf(
    data.frame(g = c("b", "a"), x = 1:2, y = 3:4),
    coords = c("x", "y")
  )
  source <- dplyr::relocate(source, geometry)
  before <- serialize(source, NULL)
  for (id in c("set", "..1")) {
    result <- expand_with_margins(source, .by = g, .id = id)

    expect_identical(names(result), c("g", id, "geometry"))
    expect_identical(result$geometry, source$geometry)
    if (inherits(result, "sf")) {
      expect_identical(sf::st_geometry(result), source$geometry)
      expect_named(sf::st_agr(result), c("g", id))
    }
    expect_identical(serialize(source, NULL), before)
  }
})

test_that("empty sf nesting keeps each verb's source-cell row count", {
  skip_if_suggest_absent("sf")
  source <- sf::st_as_sf(
    data.frame(g = "a", x = 1, y = 3),
    coords = c("x", "y")
  )
  source <- source[0, ]
  result <- nest_with_margins(source, .id = "set")
  expect_identical(names(result), c("set", "data"))
  expect_identical(nrow(result), 0L)

  result <- nest_by_with_margins(source, .id = "set")
  expect_identical(names(result), c("set", "data"))
  expect_identical(result$set, 1L)
  expect_s3_class(result, "rowwise_df")
  expect_identical(dplyr::group_vars(result), "set")
  expect_identical(nrow(result$data[[1L]]), 0L)
  expect_identical(result$data[[1L]]$g, source$g)
  expect_identical(result$data[[1L]]$geometry, source$geometry)
})

test_that("empty sf rollups nest with the same cardinality as their columns", {
  skip_if_suggest_absent("sf")
  source <- sf::st_as_sf(
    data.frame(g = c("a", "b"), x = 1:2, y = 3:4),
    coords = c("x", "y")
  )[integer(), ]
  before <- serialize(source, NULL)
  columns <- dplyr::as_tibble(source)

  for (verb in list(nest_with_margins, nest_by_with_margins)) {
    for (keep in c(FALSE, TRUE)) {
      for (sort in c("none", "first", "last")) {
        control <- verb(
          columns, .grouping = rollup(g), .keep = keep, .sort = sort
        )
        result <- verb(
          source, .grouping = rollup(g), .keep = keep, .sort = sort
        )
        expect_identical(names(result), c("g", "data"))
        expect_identical(nrow(result), 0L)
        expect_identical(nrow(result), nrow(control))
        expect_identical(result$g, control$g)
        expect_length(result$data, 0L)
        expect_length(result$data, length(control$data))
        expect_identical(serialize(source, NULL), before)
      }
    }
  }
})

test_that("sf label checks reject observed collisions before aggregation", {
  skip_if_suggest_absent("sf")
  source <- sf::st_as_sf(
    data.frame(g = c("Total", "b"), x = 1:2, y = 3:4),
    coords = c("x", "y")
  )
  before <- serialize(source, NULL)

  for (verb in list(
    summarize_with_margins, expand_with_margins,
    nest_with_margins, nest_by_with_margins
  )) {
    expect_error(
      verb(source, .grouping = rollup(g)),
      "already present", class = "marginplyr_error"
    )
    expect_identical(serialize(source, NULL), before)
  }
})

test_that("data-frame-backed sf cells keep input order around geometry", {
  skip_if_suggest_absent("sf")
  geom <- sf::st_sfc(
    sf::st_point(c(0, 0)), sf::st_point(c(1, 0)), sf::st_point(c(0, 1)),
    crs = 3857
  )
  source <- sf::st_sf(
    geom = geom,
    data.frame(region = c("a", "a", "b"), sub = c("x", "y", "x"), v = 1:3)
  )[c("geom", "region", "sub", "v")]
  expect_identical(class(source), c("sf", "data.frame"))
  expect_named(source, c("geom", "region", "sub", "v"))

  for (verb in list(nest_with_margins, nest_by_with_margins)) {
    for (keep in c(FALSE, TRUE)) {
      result <- verb(source, .grouping = rollup(region), .keep = keep)
      for (cell in result$data) {
        expect_named(cell, if (keep) {
          c("region", "geom", "sub", "v")
        } else {
          c("geom", "sub", "v")
        })
      }
      expect_identical(result$data[[1L]]$geom, source$geom[1:2])
    }
    expect_named(verb(source)$data[[1L]], c("geom", "region", "sub", "v"))
  }
})

test_that("data-frame-backed sf cells keep two geometry columns in place", {
  skip_if_suggest_absent("sf")
  source <- sf::st_sf(
    g2 = sf::st_sfc(sf::st_point(c(1, 1)), crs = 4326),
    region = "a",
    geom = sf::st_sfc(sf::st_point(c(0, 0)), crs = 3857),
    v = 1,
    sf_column_name = "geom"
  )[c("g2", "region", "geom", "v")]
  expect_identical(class(source), c("sf", "data.frame"))

  for (verb in list(nest_with_margins, nest_by_with_margins)) {
    result <- verb(source, .grouping = rollup(region))
    for (cell in result$data) {
      expect_named(cell, c("g2", "geom", "v"))
      expect_identical(cell$g2, source$g2)
      expect_identical(cell$geom, source$geom)
    }
  }
})
