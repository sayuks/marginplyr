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

# ADR 0044's #1925 amendment: a combined two-geometry expansion has the column
# order of `dplyr::bind_rows()` over the native per-set `mutate()`.
test_that("two geometry expansions take native combination's column order", {
  skip_if_suggest_absent("sf")
  points <- function(...) sf::st_sfc(lapply(list(...), sf::st_point))
  frame <- dplyr::tibble(
    g = c("a", "b"), geometry = points(c(0, 0), c(2, 3)),
    c = sf::st_set_crs(points(c(9, 9), c(8, 8)), 3857), v = 1:2, w = 3:4
  )
  for (tibble_backed in c(TRUE, FALSE)) {
    input <- if (tibble_backed) {
      sf::st_as_sf(frame, sf_column_name = "geometry")
    } else {
      sf::st_sf(as.data.frame(frame), sf_column_name = "geometry",
                sfc_last = FALSE)
    }
    native <- dplyr::bind_rows(
      dplyr::mutate(input, .by = g), dplyr::mutate(input, g = NA_character_)
    )
    result <- expand_with_margins(
      input, .grouping = rollup(g), .margin_label = NULL
    )
    expect_identical(names(result), c("g", "v", "w", "geometry", "c"))
    expect_identical(names(result), names(native))
    expect_identical(class(result), class(input))
    expect_identical(attr(result, "sf_column"), "geometry")
    expect_identical(sf::st_crs(result$c), sf::st_crs(3857))
    expect_identical(
      lapply(names(native), function(name) result[[name]]),
      lapply(names(native), function(name) native[[name]])
    )
  }
})

# #1939: a dot-dot `.id` gives the result an ordinary one gives.
test_that("a dot-dot .id on an sf expansion gives the ordinary-name result", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    input <- sf_dot_dot_source(tibble_backed)
    for (grouping in list(
      quote(rollup(g)), quote(grouping_sets(c(), g)),
      quote(grouping_sets(g, c()))
    )) {
      expand <- function(name) {
        expand_with_margins(input, .grouping = !!grouping, .id = name)
      }
      result <- expand("..1")
      expect_s3_class(result, "sf")
      expect_identical(
        result, rename_sf_dot_dot_twin(expand("sid"), "sid", "..1")
      )
    }
  }
})

# #1952: a dot-dot grouping key gives the result an ordinary key gives,
# whatever the order of the grouping sets.
test_that("a dot-dot grouping key on an sf expansion gives the twin result", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    for (grouping in list(
      function(key) grouping_sets(c(), dplyr::all_of(key)),
      function(key) grouping_sets(dplyr::all_of(key), c())
    )) {
      expand <- function(key) {
        expand_with_margins(
          sf_dot_dot_keyed(tibble_backed, key), .grouping = grouping(key)
        )
      }
      result <- expand("..+1")
      expect_s3_class(result, "sf")
      expect_identical(
        result, rename_sf_dot_dot_twin(expand("k"), "k", "..+1")
      )
    }
  }
})

test_that("a single-set sf expansion keeps native mutate()'s column order", {
  skip_if_suggest_absent("sf")
  input <- geometry_inside_sf()
  expected <- names(dplyr::mutate(input, .by = g))
  expect_identical(expected, c("g", "geometry", "h", "v"))
  expect_identical(
    names(expand_with_margins(input, .grouping = grouping_sets(g))), expected
  )
  expect_identical(names(expand_with_margins(input, .by = g)), expected)
  expect_identical(
    names(expand_with_margins(input, .grouping = grouping_sets(c()))),
    names(dplyr::mutate(input))
  )
  for (sort in c("none", "first", "last")) {
    expect_identical(
      names(expand_with_margins(
        input, .grouping = grouping_sets(g), .id = "sid", .sort = sort
      )),
      c("g", "sid", setdiff(expected, "g"))
    )
  }
})

test_that("an sf expansion's .by selection reads the input's column order", {
  skip_if_suggest_absent("sf")
  input <- geometry_inside_sf()
  # Native `mutate(.by = 3)` groups by `h` and `.by = g:h` by `g, geometry, h`.
  expect_identical(
    names(expand_with_margins(input, .by = 3)), c("h", "g", "geometry", "v")
  )
  expect_identical(
    names(expand_with_margins(input, .by = g:h)), c("g", "geometry", "h", "v")
  )
  expect_identical(
    names(expand_with_margins(input, .grouping = grouping_sets(3))),
    c("h", "g", "geometry", "v")
  )
})
