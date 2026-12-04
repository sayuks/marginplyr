test_that("expansion places active geometry among leading Margin columns", {
  skip_if_suggest_absent("sf")
  for (geometry in c("geometry", "shape")) {
    source <- sf::st_sf(stats::setNames(list(
      c("b", "a"), 1:2,
      sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 1)))
    ), c("g", "rid", geometry)))
    for (position in seq_len(3L)) {
      columns <- append(c("g", "rid"), geometry, after = position - 1L)
      positioned <- dplyr::relocate(source, dplyr::all_of(columns))
      for (empty in c(FALSE, TRUE)) {
        input <- if (empty) positioned[integer(), ] else positioned
        before <- serialize(input, NULL)
        for (fixed in c(FALSE, TRUE)) {
          by <- if (fixed) geometry else "g"
          spec <- if (fixed) {
            rollup(g)
          } else {
            grouping_set(dplyr::all_of(geometry))
          }
          leading <- if (fixed) c(geometry, "g") else c("g", geometry)
          for (id in list(NULL, "sid", "..1")) {
            for (sort in c("none", "first", "last")) {
              # sf selection can move active geometry; the column-frame control
              # observes the package's placement contract under ADR 0016.
              control <- expand_with_margins(
                dplyr::as_tibble(input), .by = dplyr::all_of(by),
                .grouping = spec, .id = id, .sort = sort, .margin_label = NULL
              )
              result <- expand_with_margins(
                input, .by = dplyr::all_of(by), .grouping = spec,
                .id = id, .sort = sort, .margin_label = NULL
              )
              expect_identical(names(result), c(leading, id, "rid"))
              expect_identical(
                nrow(result), if (empty) 0L else if (fixed) 4L else 2L
              )
              expect_identical(result$rid, control$rid)
              expect_identical(result$g, control$g)
              if (!is.null(id)) expect_identical(result[[id]], control[[id]])
              expect_identical(
                result[[geometry]], input[[geometry]][result$rid]
              )
              if (inherits(result, "sf")) {
                expect_identical(sf::st_geometry(result), result[[geometry]])
                expect_setequal(
                  names(sf::st_agr(result)), setdiff(names(result), geometry)
                )
              }
              expect_identical(serialize(input, NULL), before)
            }
          }
        }
      }
    }
  }
})

test_that("combined sf expansions carry the native combination's sf state", {
  skip_if_suggest_absent("sf")
  source <- sf::st_sf(
    g = c("a", "b"), rid = 1:2,
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)), sf::st_point(c(2, 3)), crs = 4326
    )
  )
  for (input in list(source, sf::st_as_sf(dplyr::as_tibble(source)))) {
    # The ADR 0044 reference: a `mutate()` per set, then native `union_all()`
    # in Grouping-plan order.
    expected <- dplyr::union_all(
      input, dplyr::mutate(input, g = NA_character_)
    )
    expect_identical(class(expected), class(input))
    for (by in list(NULL, "geometry")) {
      result <- expand_with_margins(
        input, .by = dplyr::all_of(by), .grouping = rollup(g),
        .margin_label = NULL
      )
      # Fixed keys lead, then the dimension (#993).
      expect_identical(
        names(result), c(by, "g", setdiff(c("rid", "geometry"), by))
      )
      expect_identical(class(result), class(input))
      expect_identical(attr(result, "sf_column"), "geometry")
      expect_identical(sf::st_crs(result), sf::st_crs(expected))
      expect_identical(sf::st_bbox(result), sf::st_bbox(expected))
    }
    expect_identical(
      expand_with_margins(input, .grouping = rollup(g), .margin_label = NULL),
      expected
    )
  }
})
