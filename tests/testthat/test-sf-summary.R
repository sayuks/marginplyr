test_that("summary restores active geometry fixed keys across Margin orders", {
  skip_if_suggest_absent("sf")
  for (geometry in c("geometry", "shape")) {
    source <- sf::st_sf(stats::setNames(list(
      c("b", "b", "a", "a"), c("z", "a", "z", "a"), c(1, 3, 5, 7),
      sf::st_sfc(
        sf::st_point(c(1, 1)), sf::st_point(c(0, 0)),
        sf::st_point(c(1, 1)), sf::st_point(c(0, 0))
      )
    ), c("g", "region", "value", geometry)))
    for (empty in c(FALSE, TRUE)) {
      rows <- if (empty) integer() else seq_len(nrow(source))
      for (multiple in c(FALSE, TRUE)) {
        fixed <- c(if (multiple) "region", geometry)
        for (implicit in c(FALSE, TRUE)) {
          input <- source[rows, ]
          if (implicit) {
            input <- dplyr::group_by(input, dplyr::across(dplyr::all_of(fixed)))
          }
          before <- serialize(input, NULL)
          # An active geometry key is admitted by sf's own `.by` summary,
          # including zero rows.
          ordinary <- dplyr::summarize(
            source[rows, ], total = sum(value), .by = dplyr::all_of(fixed)
          )
          expect_identical(
            sort(ordinary$total), if (empty) numeric() else c(6, 10)
          )
          for (sort in c("none", "first", "last")) {
            control <- summarize_with_margins(
              dplyr::as_tibble(source[rows, ]), total = sum(value),
              .by = dplyr::all_of(fixed), .grouping = rollup(g), .sort = sort,
              .margin_label = NULL, .id = "sid"
            )
            result <- if (implicit) {
              summarize_with_margins(
                input, total = sum(value), .grouping = rollup(g), .sort = sort,
                .margin_label = NULL, .id = "sid"
              )
            } else {
              summarize_with_margins(
                input, total = sum(value), .by = dplyr::all_of(fixed),
                .grouping = rollup(g), .sort = sort,
                .margin_label = NULL, .id = "sid"
              )
            }
            expect_identical(names(result), c(fixed, "g", "sid", "total"))
            expect_identical(dplyr::group_vars(result), character())
            expect_identical(result$total, control$total)
            expect_identical(result$g, control$g)
            expect_identical(result$sid, control$sid)
            for (key in fixed) expect_identical(result[[key]], control[[key]])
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
})

test_that("geometry-key summaries retain supported special output names", {
  skip_if_suggest_absent("sf")
  source <- sf::st_as_sf(
    data.frame(value = c(1, 3), x = 1:2, y = 3:4),
    coords = c("x", "y")
  )
  for (empty in c(FALSE, TRUE)) {
    input <- if (empty) source[integer(), ] else source
    before <- serialize(input, NULL)
    ordinary <- dplyr::summarize(input, total = sum(value), .by = geometry)
    for (name in c("total", "..1")) {
      result <- summarize_with_margins(
        input, !!name := sum(value), .by = geometry
      )
      expect_identical(names(result), c("geometry", name))
      expect_identical(result[[name]], if (empty) numeric() else c(1, 3))
      expect_identical(result$geometry, ordinary$geometry)
      if (inherits(result, "sf")) {
        expect_identical(sf::st_geometry(result), result$geometry)
        expect_setequal(names(sf::st_agr(result)), name)
      }
      expect_identical(serialize(input, NULL), before)
    }
  }
})

test_that("non-geometry sets union geometry as sf's grouped summary does", {
  skip_if_suggest_absent("sf")
  source <- sf::st_sf(
    g = c("a", "a", "b"), h = c("x", "y", "x"), value = c(1, 2, 4),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)), sf::st_point(c(1, 0)), sf::st_point(c(2, 0)),
      crs = 4326
    )
  )
  # sf's grouped method is the reference for each set.
  by_g <- dplyr::summarize(dplyr::group_by(source, g), total = sum(value))
  by_h <- dplyr::summarize(dplyr::group_by(source, h), total = sum(value))
  all <- dplyr::summarize(source, total = sum(value))
  geometry_of <- function(reference, rows) sf::st_geometry(reference)[rows]
  check <- function(result, total, geometry) {
    expect_s3_class(result, "sf")
    expect_identical(result$total, total)
    expect_true(all(sf::st_equals(
      sf::st_geometry(result), geometry, sparse = FALSE
    )[cbind(seq_along(geometry), seq_along(geometry))]))
    # st_equals() equates a POINT with a one-point MULTIPOINT.
    expect_identical(
      as.character(sf::st_geometry_type(result)),
      as.character(sf::st_geometry_type(geometry))
    )
  }
  rollup_geometry <- c(geometry_of(by_g, 1:2), geometry_of(all, 1))
  check(
    summarize_with_margins(source, total = sum(value), .grouping = rollup(g)),
    c(3, 4, 7), rollup_geometry
  )
  grouped <- summarize_with_margins(
    dplyr::group_by(source, g), total = sum(value)
  )
  check(grouped, c(3, 4), geometry_of(by_g, 1:2))
  expect_identical(grouped$g, c("a", "b"))
  shared <- summarize_with_margins(
    source, total = sum(value), p = share_of_total(total),
    .grouping = rollup(g)
  )
  check(shared, c(3, 4, 7), rollup_geometry)
  expect_identical(shared$p, c(3, 4, 7) / 7)
  sets <- summarize_with_margins(
    source, total = sum(value), .grouping = grouping_sets(g, h),
    .margin_label = NULL, .id = "sid"
  )
  check(
    sets, c(3, 4, 5, 2),
    c(geometry_of(by_g, 1:2), geometry_of(by_h, 1:2))
  )
  cubed <- summarize_with_margins(
    source, total = sum(value), .grouping = cube(g),
    .margin_label = NULL
  )
  check(cubed, c(3, 4, 7), rollup_geometry)
})

test_that("a zero-row sf summary returns its Grand total row", {
  skip_if_suggest_absent("sf")
  source <- sf::st_sf(
    g = character(), value = numeric(), geometry = sf::st_sfc(crs = 4326)
  )
  for (input in list(source, sf::st_as_sf(dplyr::as_tibble(source)))) {
    result <- summarize_with_margins(
      input, total = sum(value), .grouping = rollup(g)
    )
    expect_s3_class(result, "sf")
    expect_identical(result$g, "Total")
    expect_identical(result$total, 0)
    expect_true(sf::st_is_empty(sf::st_geometry(result)))
  }
})

test_that("an sf summary keeps its frame class and explicit geometry outputs", {
  skip_if_suggest_absent("sf")
  source <- sf::st_sf(
    g = c("a", "a", "b"), h = c("x", "y", "x"), value = c(1, 2, 4),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)), sf::st_point(c(1, 0)), sf::st_point(c(2, 0))
    )
  )
  # Several combined sets keep the input's backing as a single set does
  # (ADR 0044, #1905 amendment).
  tibble_source <- sf::st_as_sf(dplyr::as_tibble(source))
  for (input in list(source, tibble_source)) {
    for (grouping in list(NULL, grouping_sets(g), rollup(g), cube(g, h))) {
      result <- summarize_with_margins(
        input, total = sum(value), .grouping = grouping
      )
      expect_identical(class(result), class(input))
    }
    fixed_only <- summarize_with_margins(input, total = sum(value), .by = g)
    expect_identical(class(fixed_only), class(input))
    expect_identical(fixed_only$total, c(3, 4))
  }
  # A caller-written fixed key reaches sf's grouped method too.
  fixed <- summarize_with_margins(
    source, total = sum(value), .by = g, .grouping = rollup(h),
    .margin_label = NULL
  )
  expect_identical(fixed$total, c(1, 2, 4, 3, 4))
  explicit <- summarize_with_margins(
    source, total = sum(value), geometry = sf::st_union(geometry),
    .grouping = rollup(g), .sort = "last"
  )
  expect_identical(explicit$g, c("a", "b", "Total"))
  expect_identical(explicit$total, c(3, 4, 7))
})

test_that("combined sf summaries carry the native combination's sf state", {
  skip_if_suggest_absent("sf")
  source <- sf::st_sf(
    g = c("a", "a", "b"), value = c(1, 2, 4),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)), sf::st_point(c(1, 0)), sf::st_point(c(2, 3)),
      crs = 4326
    )
  )
  for (input in list(source, sf::st_as_sf(dplyr::as_tibble(source)))) {
    # The ADR 0044 reference: per-set `.by` summaries, combined natively in
    # Grouping-plan order.
    by_g <- dplyr::summarise(
      input, total = sum(value), geometry = sf::st_union(geometry), .by = g
    )
    grand <- dplyr::summarise(
      input, total = sum(value), geometry = sf::st_union(geometry)
    )
    grand <- dplyr::mutate(grand, g = NA_character_, .before = 1L)
    expected <- dplyr::bind_rows(by_g, grand)
    result <- summarize_with_margins(
      input, total = sum(value), geometry = sf::st_union(geometry),
      .grouping = rollup(g), .margin_label = NULL
    )
    expect_identical(class(expected), class(input))
    expect_identical(result, expected)
    shares <- summarize_with_margins(
      input, total = sum(value), geometry = sf::st_union(geometry),
      total_share = share_of_total(total),
      parent_share = share_of_parent(total), .grouping = rollup(g),
      .margin_label = NULL
    )
    expect_identical(class(shares), class(input))
    expect_identical(attr(shares, "sf_column"), "geometry")
    expect_identical(sf::st_crs(shares), sf::st_crs(expected))
    expect_identical(sf::st_bbox(shares), sf::st_bbox(expected))
  }
})

# Two geometry (`sfc`) columns: ADR 0044's amendment (#1924) keeps the
# package's own key rename off sf's `rename()` method.
two_geometry_source <- function(tibble_backed) {
  input <- sf::st_sf(
    g = c("a", "a", "b"), v = c(1, 2, 4),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)), sf::st_point(c(1, 0)), sf::st_point(c(2, 0)),
      crs = 4326
    )
  )
  input$pt <- sf::st_sfc(
    sf::st_point(c(9, 9)), sf::st_point(c(9, 9)), sf::st_point(c(8, 8)),
    crs = 4326
  )
  if (tibble_backed) sf::st_as_sf(dplyr::as_tibble(input)) else input
}

test_that("two geometry fixed keys match native columns as sets combine", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(TRUE, FALSE)) {
    input <- two_geometry_source(tibble_backed)
    for (keys in list(c("pt", "geometry"), c("geometry", "pt"))) {
      by_set <- dplyr::summarise(
        input, n = sum(v), .by = dplyr::all_of(c(keys, "g"))
      )
      grand <- dplyr::summarise(input, n = sum(v), .by = dplyr::all_of(keys))
      grand <- dplyr::mutate(grand, g = "Total")
      expected <- dplyr::bind_rows(by_set, grand)
      result <- summarize_with_margins(
        input, n = sum(v), .by = dplyr::all_of(keys), .grouping = rollup(g)
      )
      expect_s3_class(result, "sf")
      expect_identical(class(result), class(input))
      expect_identical(nrow(result), 6L)
      expect_identical(result$g, c("a", "a", "b", "Total", "Total", "Total"))
      expect_identical(result$n, c(1, 2, 4, 1, 2, 4))
      expect_identical(attr(result, "sf_column"), attr(expected, "sf_column"))
      expect_identical(sf::st_crs(result$pt), sf::st_crs(4326))
      expect_identical(sf::st_crs(result$geometry), sf::st_crs(4326))
      expect_identical(
        lapply(names(expected), function(name) result[[name]]),
        lapply(names(expected), function(name) expected[[name]])
      )
    }
    only_keys <- summarize_with_margins(
      input, n = sum(v), .by = c(pt, geometry, g)
    )
    native <- dplyr::summarise(input, n = sum(v), .by = c(pt, geometry, g))
    expect_identical(class(only_keys), class(input))
    expect_identical(
      lapply(names(native), function(name) only_keys[[name]]),
      lapply(names(native), function(name) native[[name]])
    )
    sorted <- summarize_with_margins(
      input, n = sum(v), .by = c(pt, geometry), .grouping = rollup(g),
      .sort = "first", .id = "sid"
    )
    expect_identical(class(sorted), class(input))
    expect_identical(nrow(sorted), 6L)
    empty <- summarize_with_margins(
      input[integer(), ], n = sum(v), .by = c(pt, geometry),
      .grouping = rollup(g)
    )
    expect_s3_class(empty, "sf")
    expect_identical(attr(empty, "sf_column"), attr(native, "sf_column"))
  }
})

# The two geometry columns carry different CRSs, so a swap between them
# changes the answer.
test_that("a grouped data-frame-backed sf with two geometries keeps each CRS", {
  skip_if_suggest_absent("sf")
  input <- two_geometry_source(FALSE)
  input$pt <- sf::st_set_crs(sf::st_set_crs(input$pt, NA), 3857)
  grouped <- dplyr::group_by(input, pt, geometry)
  result <- summarize_with_margins(grouped, n = sum(v), .grouping = rollup(g))
  by_set <- dplyr::summarise(input, n = sum(v), .by = c(pt, geometry, g))
  grand <- dplyr::mutate(
    dplyr::summarise(input, n = sum(v), .by = c(pt, geometry)), g = "Total"
  )
  expected <- dplyr::bind_rows(by_set, grand)
  expect_s3_class(result, "sf")
  expect_identical(nrow(result), 6L)
  expect_identical(attr(result, "sf_column"), attr(expected, "sf_column"))
  expect_identical(sf::st_crs(result$pt), sf::st_crs(3857))
  expect_identical(sf::st_crs(result$geometry), sf::st_crs(4326))
  expect_identical(
    lapply(names(expected), function(name) result[[name]]),
    lapply(names(expected), function(name) expected[[name]])
  )
})

test_that("two geometry summaries take native combination's column order", {
  skip_if_suggest_absent("sf")
  union <- quote(sf::st_union(geometry))
  centroid <- quote(sf::st_centroid(sf::st_union(geometry)))
  cases <- list(
    list(dots = rlang::exprs(a = !!union, c = !!centroid, n = sum(v)),
         grouping = quote(rollup(g)), sets = list("g", character()),
         names = c("g", "n", "a", "c")),
    list(dots = rlang::exprs(a = !!union, n = sum(v), c = !!centroid),
         grouping = quote(rollup(g)), sets = list("g", character()),
         names = c("g", "n", "a", "c")),
    list(dots = rlang::exprs(a = !!union, c = !!centroid, n = sum(v)),
         grouping = quote(cube(g, v)),
         sets = list(c("g", "v"), "g", "v", character()),
         names = c("g", "v", "n", "a", "c")),
    list(dots = rlang::exprs(a = !!union, c = !!centroid, n = sum(v)),
         grouping = quote(rollup(g)), sets = list("g", character()),
         id = "sid", names = c("g", "sid", "n", "a", "c")),
    list(dots = rlang::exprs(c = !!centroid, n = sum(v)), by = "pt",
         grouping = quote(rollup(g)), sets = list("g", character()),
         names = c("pt", "g", "n", "c"))
  )
  for (tibble_backed in c(TRUE, FALSE)) {
    input <- two_geometry_source(tibble_backed)
    for (case in cases) {
      native <- dplyr::bind_rows(lapply(case$sets, function(set) {
        dplyr::summarise(
          input, !!!case$dots, .by = dplyr::all_of(c(case$by, set))
        )
      }))
      by <- if (length(case$by)) rlang::sym(case$by)
      result <- rlang::inject(summarize_with_margins(
        input, !!!case$dots, .by = !!by, .grouping = !!case$grouping,
        .id = !!case$id, .margin_label = NULL
      ))
      leading <- c(case$by, unique(unlist(case$sets)), case$id)
      expect_identical(names(result), case$names)
      expect_identical(
        setdiff(names(result), leading), setdiff(names(native), leading)
      )
      expect_identical(class(result), class(input))
      expect_identical(attr(result, "sf_column"), attr(native, "sf_column"))
      expect_identical(
        lapply(names(native), function(name) result[[name]]),
        lapply(names(native), function(name) native[[name]])
      )
    }
  }
})

# #1939: a dot-dot name gives the result the same call gives with an ordinary
# name in its place.
test_that("a dot-dot summary name on sf gives the ordinary-name result", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    input <- sf_dot_dot_source(tibble_backed)
    for (grouping in list(
      list(.by = quote(g)), list(.grouping = quote(rollup(g))),
      list(.grouping = quote(grouping_sets(c(), g))),
      list(.grouping = quote(grouping_sets(g, c())))
    )) {
      call <- function(name) {
        rlang::inject(summarize_with_margins(
          input, !!name := sum(v), !!!grouping
        ))
      }
      result <- call("..1")
      expect_s3_class(result, "sf")
      expect_identical(result, rename_sf_dot_dot_twin(call("n"), "n", "..1"))
    }
  }
})

test_that("a dot-dot geometry summary on sf gives the ordinary-name result", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    input <- sf_dot_dot_source(tibble_backed)
    for (grouping in list(
      list(.by = quote(g)), list(.grouping = quote(rollup(g)))
    )) {
      call <- function(name) {
        rlang::inject(summarize_with_margins(
          input, n = sum(v), !!name := sf::st_union(geometry),
          p = share_of_total(n), !!!grouping
        ))
      }
      result <- call("..1")
      expect_s3_class(result, "sf")
      expect_identical(result, rename_sf_dot_dot_twin(call("u"), "u", "..1"))
      first <- function(name) {
        rlang::inject(summarize_with_margins(
          input, !!name := sf::st_union(geometry), n = sum(v), !!!grouping
        ))
      }
      expect_identical(
        first("..1"), rename_sf_dot_dot_twin(first("u"), "u", "..1")
      )
    }
  }
})

test_that("a dot-dot share measure or .id on sf gives the ordinary result", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    input <- sf_dot_dot_source(tibble_backed)
    share <- function(name) {
      summarize_with_margins(
        input, !!name := sum(v), p = share_of_total(!!rlang::sym(name)),
        .grouping = rollup(g)
      )
    }
    result <- share("..1")
    expect_s3_class(result, "sf")
    expect_identical(result, rename_sf_dot_dot_twin(share("n"), "n", "..1"))
    id <- function(name) {
      summarize_with_margins(
        input, n = sum(v), .grouping = rollup(g), .id = name
      )
    }
    result <- id("..1")
    expect_s3_class(result, "sf")
    expect_identical(result, rename_sf_dot_dot_twin(id("sid"), "sid", "..1"))
  }
})

# #1952: a dot-dot grouping key gives the result the same call gives with an
# ordinary key in its place, whatever the order of the grouping sets.
test_that("a dot-dot grouping key on sf gives the ordinary-key result", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    for (grouping in list(
      function(key) list(.grouping = grouping_sets(c(), dplyr::all_of(key))),
      function(key) list(.grouping = grouping_sets(dplyr::all_of(key), c())),
      function(key) list(.by = dplyr::all_of(key)),
      function(key) list(.grouping = rollup(dplyr::all_of(key))),
      function(key) list(.grouping = rollup(dplyr::all_of(key), g)),
      function(key) {
        list(.by = quote(pt), .grouping = rollup(dplyr::all_of(key)),
             .margin_label = NULL)
      }
    )) {
      call <- function(key) {
        rlang::inject(summarize_with_margins(
          sf_dot_dot_keyed(tibble_backed, key), n = sum(v), !!!grouping(key)
        ))
      }
      result <- call("..+1")
      expect_s3_class(result, "sf")
      expect_identical(result, rename_sf_dot_dot_twin(call("k"), "k", "..+1"))
    }
  }
})

test_that("a dot-dot grouping key on sf with a share gives the twin result", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    call <- function(key) {
      summarize_with_margins(
        sf_dot_dot_keyed(tibble_backed, key), n = sum(v),
        p = share_of_total(n), .grouping = rollup(dplyr::all_of(key))
      )
    }
    result <- call("..+1")
    expect_s3_class(result, "sf")
    expect_identical(result, rename_sf_dot_dot_twin(call("k"), "k", "..+1"))
  }
})

test_that("a dot-dot grouping key on sf with .id gives the ordinary result", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    call <- function(key) {
      summarize_with_margins(
        sf_dot_dot_keyed(tibble_backed, key), n = sum(v),
        .grouping = rollup(dplyr::all_of(key)), .id = "sid"
      )
    }
    result <- call("..+1")
    expect_s3_class(result, "sf")
    expect_identical(result, rename_sf_dot_dot_twin(call("k"), "k", "..+1"))
  }
})

# The geometry summaries stand where they stand in the ordinary-key result
# (ADR 0044's #1925 amendment).
test_that("a dot-dot grouping key on sf places geometry summaries alike", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    for (grouping in list(
      function(key) grouping_sets(c(), dplyr::all_of(key)),
      function(key) grouping_sets(dplyr::all_of(key), c())
    )) {
      first <- function(key) {
        summarize_with_margins(
          sf_dot_dot_keyed(tibble_backed, key), u = sf::st_union(geometry),
          n = sum(v), .grouping = grouping(key)
        )
      }
      result <- first("..+1")
      expect_s3_class(result, "sf")
      expect_identical(result, rename_sf_dot_dot_twin(first("k"), "k", "..+1"))
    }
    two <- function(key) {
      summarize_with_margins(
        sf_dot_dot_keyed(tibble_backed, key), a = sf::st_union(geometry),
        c = sf::st_centroid(sf::st_union(geometry)), n = sum(v),
        .grouping = rollup(dplyr::all_of(key))
      )
    }
    result <- two("..+1")
    expect_s3_class(result, "sf")
    expect_identical(result, rename_sf_dot_dot_twin(two("k"), "k", "..+1"))
  }
})

# Native `summarise(.by = )` refuses these names on every input.
test_that("a `..1` or `...` grouping key on sf stays refused", {
  skip_if_suggest_absent("sf")
  for (tibble_backed in c(FALSE, TRUE)) {
    for (key in c("..1", "...")) {
      expect_error(
        summarize_with_margins(
          sf_dot_dot_keyed(tibble_backed, key), n = sum(v),
          .grouping = rollup(dplyr::all_of(key))
        ),
        class = "vctrs_error_names_cannot_be_dot_dot"
      )
    }
  }
})

test_that("an sf summary's .by selection reads the input's column order", {
  skip_if_suggest_absent("sf")
  input <- geometry_inside_sf()
  # Native `summarise(.by = 3)` groups by `h` and `.by = g:h` by
  # `g, geometry, h`.
  by_position <- summarize_with_margins(input, n = dplyr::n(), .by = 3)
  expect_identical(names(by_position), c("h", "n", "geometry"))
  expect_identical(by_position$h, c("x", "y"))
  expect_identical(by_position$n, c(1L, 2L))
  by_range <- summarize_with_margins(input, n = dplyr::n(), .by = g:h)
  expect_identical(names(by_range), c("g", "geometry", "h", "n"))
  expect_identical(by_range$n, c(1L, 1L, 1L))
})

test_that("a single-set sf summary puts geometry summaries where .by does", {
  skip_if_suggest_absent("sf")
  input <- geometry_inside_sf()
  for (by in list(NULL, "h")) {
    # On a data-frame backing native `summarise(.by = )` puts every `sfc`
    # column last; nothing the caller wrote removes groups.
    native <- dplyr::summarise(
      input, a = sf::st_union(geometry), n = sum(v),
      c = sf::st_centroid(sf::st_union(geometry)),
      .by = dplyr::all_of(c(by, "g"))
    )
    result <- summarize_with_margins(
      input, a = sf::st_union(geometry), n = sum(v),
      c = sf::st_centroid(sf::st_union(geometry)),
      .by = dplyr::all_of(by), .grouping = grouping_sets(g)
    )
    expect_identical(names(result), c(by, "g", "n", "a", "c"))
    expect_identical(
      setdiff(names(result), c(by, "g")), setdiff(names(native), c(by, "g"))
    )
  }
})
