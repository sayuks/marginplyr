# Beside a keyed set, a key-less set's injected sf geometry takes the input's
# precision in the cases ADR 0044 gives (#1953). The fixture is polygons on
# geographic coordinates (EPSG:4326), where s2 gives the ungrouped
# `summarise()` precision 0. With no CRS, a projected CRS or `sf_use_s2(FALSE)`
# the ungrouped summary keeps the input's precision and the refusal is never
# reached.
sf_precision_source <- function(tibble_backed) {
  polygons <- lapply(0:2, function(i) {
    sf::st_polygon(list(rbind(
      c(i, 0), c(i + 1, 0), c(i + 1, 1), c(i, 1), c(i, 0)
    )))
  })
  source <- sf::st_sf(
    g = c("a", "a", "b"), h = c("p", "q", "p"), v = 1:3,
    geometry = sf::st_sfc(polygons, crs = 4326)
  )
  source <- sf::st_set_precision(source, 1000)
  if (tibble_backed) sf::st_as_sf(dplyr::as_tibble(source)) else source
}

sf_precision_wkt <- function(x) sf::st_as_text(sf::st_geometry(x))

test_that("combined sf sets with a key-less set carry the input's precision", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    input <- sf_precision_source(tibble_backed)
    calls <- list(
      rollup = function() {
        summarize_with_margins(input, n = sum(v), .grouping = rollup(g))
      },
      id = function() {
        summarize_with_margins(
          input, n = sum(v), .grouping = rollup(g), .id = "set"
        )
      },
      cube = function() {
        summarize_with_margins(input, n = sum(v), .grouping = cube(g, h))
      },
      empty_first = function() {
        summarize_with_margins(
          input, n = sum(v), .grouping = grouping_sets(c(), g)
        )
      },
      share = function() {
        summarize_with_margins(
          input, n = sum(v), s = share_of_total(n), .grouping = rollup(g)
        )
      },
      # Unnamed outputs that cannot be the geometry.
      across = function() {
        summarize_with_margins(
          input, dplyr::across(v, sum), .grouping = rollup(g)
        )
      },
      frame = function() {
        summarize_with_margins(
          input, dplyr::tibble(a = sum(v)), .grouping = rollup(g)
        )
      },
      scalar = function() {
        summarize_with_margins(input, sum(v), .grouping = rollup(g))
      },
      none = function() {
        summarize_with_margins(input, .grouping = rollup(g))
      }
    )
    for (name in names(calls)) {
      result <- calls[[name]]()
      expect_s3_class(result, "sf")
      expect_identical(sf::st_precision(result), 1000, label = name)
      expect_identical(class(result), class(input), label = name)
    }
  }
})

test_that("a combined sf result's geometry is the native per-set results'", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    input <- sf_precision_source(tibble_backed)
    keyed <- sf_precision_wkt(dplyr::summarise(
      dplyr::group_by(input, g), n = sum(v), .groups = "drop"
    ))
    keyless <- sf_precision_wkt(dplyr::summarise(input, n = sum(v)))
    rolled <- summarize_with_margins(
      input, n = sum(v), .grouping = rollup(g), .sort = "none"
    )
    expect_identical(sf_precision_wkt(rolled), c(keyed, keyless))
    swapped <- summarize_with_margins(
      input, n = sum(v), .grouping = grouping_sets(c(), g), .sort = "none"
    )
    expect_identical(sf_precision_wkt(swapped), c(keyless, keyed))
  }
})

test_that("a lone key-less set and written geometry keep sf's precision", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    input <- sf_precision_source(tibble_backed)
    frame_of <- function(cols, geom) {
      dplyr::tibble(n = sum(cols$v), geometry = sf::st_union(geom))
    }
    alone <- summarize_with_margins(
      input, n = sum(v), .grouping = grouping_sets(c())
    )
    expect_identical(
      sf::st_precision(alone),
      sf::st_precision(dplyr::summarise(input, n = sum(v)))
    )
    written <- list(
      named = function() {
        summarize_with_margins(
          input, n = sum(v), geometry = sf::st_union(geometry),
          .grouping = rollup(g)
        )
      },
      combined = function() {
        summarize_with_margins(
          input, n = sum(v), geometry = sf::st_combine(geometry),
          .grouping = rollup(g)
        )
      },
      other_name = function() {
        summarize_with_margins(
          input, n = sum(v), a = sf::st_union(geometry), .grouping = rollup(g)
        )
      },
      # Unnamed outputs that still produce the input's geometry name.
      across = function() {
        summarize_with_margins(
          input, dplyr::across(geometry, sf::st_union), n = sum(v),
          .grouping = rollup(g)
        )
      },
      frame = function() {
        summarize_with_margins(
          input, dplyr::tibble(geometry = sf::st_union(geometry)),
          .grouping = rollup(g)
        )
      },
      # An unnamed call whose frame value expands despite its Assigned
      # summary name (ADR 0028).
      assigned_frame = function() {
        summarize_with_margins(
          input, frame_of(dplyr::pick(v), geometry), .grouping = rollup(g)
        )
      }
    )
    # The same summary's native ungrouped precision, which is sf's own.
    native <- list(
      named = function() {
        dplyr::summarise(input, n = sum(v), geometry = sf::st_union(geometry))
      },
      combined = function() {
        dplyr::summarise(
          input, n = sum(v), geometry = sf::st_combine(geometry)
        )
      },
      other_name = function() {
        dplyr::summarise(input, n = sum(v), a = sf::st_union(geometry))
      },
      across = function() {
        dplyr::summarise(
          input, dplyr::across(geometry, sf::st_union), n = sum(v)
        )
      },
      frame = function() {
        dplyr::summarise(
          input, dplyr::tibble(geometry = sf::st_union(geometry))
        )
      },
      assigned_frame = function() {
        dplyr::summarise(input, frame_of(dplyr::pick(v), geometry))
      }
    )
    for (name in names(written)) {
      result <- written[[name]]()
      expect_identical(
        sf::st_precision(result), sf::st_precision(native[[name]]()),
        label = name
      )
    }
  }
})

test_that("key-less sets keep sf's precision beside keyed sets' own", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    for (geometry_name in c("geometry", "shape")) {
      input <- sf_precision_source(tibble_backed)
      if (geometry_name == "shape") {
        input <- dplyr::rename(input, shape = geometry)
      }
      geometry <- rlang::sym(geometry_name)
      # Only the key-less set's frame omits the geometry.
      frame_of <- function(cols, geom) {
        if (nrow(cols) > 2) {
          dplyr::tibble(a = 1)
        } else {
          dplyr::tibble(a = 1, !!geometry_name := sf::st_union(geom))
        }
      }
      summaries <- list(
        inline = rlang::quos(
          if (dplyr::n() > 2) {
            dplyr::tibble(a = 1)
          } else {
            dplyr::tibble(a = 1, !!geometry_name := sf::st_union(!!geometry))
          }
        ),
        assigned = rlang::quos(frame_of(dplyr::pick(v), !!geometry))
      )
      for (name in names(summaries)) {
        dots <- summaries[[name]]
        keyed <- dplyr::summarise(
          dplyr::group_by(input, g), !!!dots, .groups = "drop"
        )
        keyless <- dplyr::summarise(input, !!!dots)
        rolled <- summarize_with_margins(input, !!!dots, .grouping = rollup(g))
        expect_identical(
          sf::st_precision(rolled),
          sf::st_precision(dplyr::bind_rows(keyed, keyless)),
          label = paste(name, geometry_name, "rollup")
        )
        swapped <- summarize_with_margins(
          input, !!!dots, .grouping = grouping_sets(c(), g)
        )
        expect_identical(
          sf::st_precision(swapped),
          sf::st_precision(dplyr::bind_rows(keyless, keyed)),
          label = paste(name, geometry_name, "grouping_sets")
        )
      }
    }
  }
})

test_that("key-less sets combined alone keep sf's precision", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    input <- sf_precision_source(tibble_backed)
    result <- summarize_with_margins(
      input, n = sum(v), .grouping = grouping_sets(c(), c()),
      .duplicates = "keep"
    )
    native <- dplyr::bind_rows(
      dplyr::summarise(input, n = sum(v)),
      dplyr::summarise(input, n = sum(v))
    )
    expect_identical(sf::st_precision(result), sf::st_precision(native))
  }
})

test_that("an unnamed across() with outputs not statically known is refused", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    input <- sf_precision_source(tibble_backed)
    fns <- list(s = sum)
    expect_error(
      summarize_with_margins(
        input, dplyr::across(v, fns), .grouping = rollup(g)
      ),
      "Precision mismatch"
    )
    expect_error(
      dplyr::bind_rows(
        dplyr::summarise(
          dplyr::group_by(input, g), dplyr::across(v, fns), .groups = "drop"
        ),
        dplyr::summarise(input, dplyr::across(v, fns))
      ),
      "Precision mismatch"
    )
  }
})

test_that("an unnamed NULL summary is refused as native combination is", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    input <- sf_precision_source(tibble_backed)
    expect_error(
      summarize_with_margins(input, NULL, .grouping = rollup(g)),
      "Precision mismatch"
    )
    expect_error(
      dplyr::bind_rows(
        dplyr::summarise(dplyr::group_by(input, g), NULL, .groups = "drop"),
        dplyr::summarise(input, NULL)
      ),
      "Precision mismatch"
    )
  }
})

test_that("keyed-only sf plans keep the input's precision", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    input <- sf_precision_source(tibble_backed)
    results <- list(
      summarize_with_margins(input, n = sum(v), .by = g),
      summarize_with_margins(input, n = sum(v), .grouping = grouping_sets(g)),
      summarize_with_margins(
        input, n = sum(v), .grouping = grouping_sets(g, h)
      ),
      summarize_with_margins(
        input, n = sum(v), .by = h, .grouping = rollup(g)
      )
    )
    for (result in results) {
      expect_identical(sf::st_precision(result), 1000)
    }
  }
})
