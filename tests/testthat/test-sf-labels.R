sf_label_source <- function() {
  source <- sf::st_sf(
    g = c("a", "a", "b"), v = c(1, 2, 4),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)), sf::st_point(c(1, 0)), sf::st_point(c(2, 0)),
      crs = 4326
    )
  )
  source$pt <- sf::st_sfc(
    sf::st_point(c(9, 9)), sf::st_point(c(9, 9)), sf::st_point(c(8, 8)),
    crs = 4326
  )
  source
}

# `...` reaches the verb, so each Margin verb takes the same grouping and
# label.
sf_label_verbs <- function(data) {
  list(
    summary = function(...) {
      summarize_with_margins(data, total = sum(.data$v), ...)
    },
    expansion = function(...) expand_with_margins(data, ...),
    nest = function(...) nest_with_margins(data, ...),
    nest_by = function(...) nest_by_with_margins(data, ...)
  )
}

expect_geometry_label_refusal <- function(object, columns, info = NULL) {
  error <- expect_error(object, class = "marginplyr_error", info = info)
  message <- conditionMessage(error)
  expect_match(message, "geometry Margin dimensions", info = info)
  for (column in columns) {
    expect_match(
      message, paste0("`", column, "`"), fixed = TRUE, info = info
    )
  }
}

test_that("a non-missing geometry label is refused on every local input", {
  skip_if_suggest_absent("sf")
  source <- sf_label_source()
  inputs <- list(
    sf = source,
    sf_tibble = sf::st_as_sf(tibble::as_tibble(source)),
    data_frame = as.data.frame(source),
    tibble = tibble::as_tibble(source)
  )
  calls <- list(
    held = list(
      grouping = grouping_sets(c(geometry, pt, g), c(geometry, pt)),
      columns = c("geometry", "pt")
    ),
    omitted = list(grouping = rollup(g, pt), columns = "pt"),
    single_set = list(
      grouping = grouping_sets(c(geometry, g)), columns = "geometry"
    ),
    active_omitted = list(
      grouping = rollup(g, geometry), columns = "geometry"
    )
  )
  for (input in names(inputs)) {
    verbs <- sf_label_verbs(inputs[[input]])
    for (verb in names(verbs)) {
      for (call in names(calls)) {
        info <- paste(input, verb, call)
        expect_geometry_label_refusal(
          verbs[[verb]](.grouping = calls[[call]]$grouping),
          calls[[call]]$columns,
          info = info
        )
        expect_geometry_label_refusal(
          verbs[[verb]](
            .grouping = calls[[call]]$grouping, .margin_label = "All"
          ),
          calls[[call]]$columns,
          info = info
        )
      }
    }
  }
})

test_that("a geometry every set holds is accepted by the named remedies", {
  skip_if_suggest_absent("sf")
  source <- sf_label_source()
  source$h <- "x"
  inputs <- list(
    sf = source, tbl = sf::st_as_sf(dplyr::as_tibble(source)),
    grouped = dplyr::group_by(source, h)
  )
  for (input in names(inputs)) {
    verbs <- sf_label_verbs(inputs[[input]])
    for (verb in names(verbs)) {
      info <- paste(input, verb)
      error <- expect_error(
        verbs[[verb]](.grouping = grouping_sets(c(pt, g), c(pt))),
        class = "marginplyr_error", info = info
      )
      message <- conditionMessage(error)
      for (fragment in c("`.by`", "`NULL`", "`NA_character_`")) {
        expect_match(message, fragment, fixed = TRUE, info = info)
      }
      expect_no_match(message, "st_as_text", info = info)

      for (label in list(NULL, NA_character_)) {
        expect_no_error(verbs[[verb]](
          .grouping = grouping_sets(c(pt, g), c(pt)), .margin_label = label
        ))
      }
      if (input != "grouped") {
        expect_no_error(
          verbs[[verb]](.by = pt, .grouping = grouping_sets(g, c()))
        )
      }
    }
  }
})

test_that("an omitted geometry is accepted by the named remedies", {
  skip_if_suggest_absent("sf")
  source <- sf_label_source()
  for (column in c("geometry", "pt")) {
    verbs <- sf_label_verbs(source)
    # A new column: sf refuses text in place of the active geometry.
    converted <- source
    converted$text <- sf::st_as_text(converted[[column]])
    converted_verbs <- sf_label_verbs(converted)
    for (verb in names(verbs)) {
      info <- paste(column, verb)
      error <- expect_error(
        verbs[[verb]](.grouping = rollup(g, dplyr::all_of(column))),
        class = "marginplyr_error", info = info
      )
      message <- conditionMessage(error)
      expect_match(message, "st_as_text", info = info)
      expect_match(message, "new column", info = info)
      expect_match(message, "`.grouping`", fixed = TRUE, info = info)
      expect_no_match(message, "`.by`", fixed = TRUE, info = info)

      expect_no_error(converted_verbs[[verb]](.grouping = rollup(g, text)))
      expect_no_error(verbs[[verb]](.grouping = rollup(g)))
    }
  }
})

test_that("an omitted geometry's typed-missing hint offers no label", {
  skip_if_suggest_absent("sf")
  verbs <- sf_label_verbs(sf_label_source())
  for (verb in names(verbs)) {
    for (label in list(NULL, NA_character_)) {
      error <- expect_error(
        verbs[[verb]](.grouping = rollup(g, pt), .margin_label = label),
        class = "marginplyr_error", info = verb
      )
      message <- conditionMessage(error)
      expect_match(message, "typed-missing", info = verb)
      expect_match(message, "`pt`", fixed = TRUE, info = verb)
      expect_match(message, "st_as_text", info = verb)
      expect_match(message, "`.grouping`", fixed = TRUE, info = verb)
      expect_no_match(message, "non-missing label", info = verb)
    }
  }
})

test_that("a held geometry keeps its typed-missing result", {
  skip_if_suggest_absent("sf")
  source <- sf::st_sf(
    g = c("a", "a", "b"), v = 1:3,
    pt = sf::st_sfc(
      sf::st_point(c(0, 0)), sf::st_point(c(0, 0)), sf::st_point(c(1, 1))
    ),
    geometry = sf::st_sfc(
      sf::st_point(c(5, 5)), sf::st_point(c(5, 5)), sf::st_point(c(6, 6))
    )
  )
  sf::st_geometry(source) <- "geometry"
  result <- summarize_with_margins(
    source, n = sum(v),
    .grouping = grouping_sets(c(pt, geometry, g), c(pt, geometry)),
    .margin_label = NULL
  )
  expect_s3_class(result, "sf")
  expect_identical(attr(result, "sf_column"), "pt")
  expect_identical(nrow(result), 4L)

  verbs <- sf_label_verbs(sf_label_source())
  for (verb in names(verbs)) {
    for (label in list(NULL, NA_character_)) {
      expect_no_error(
        verbs[[verb]](
          .grouping = grouping_sets(c(pt, g)), .margin_label = label
        )
      )
    }
  }
})

test_that("a grouped input takes a held geometry as one of its groups", {
  skip_if_suggest_absent("sf")
  source <- sf_label_source()
  source$h <- "x"
  verbs <- sf_label_verbs(dplyr::group_by(source, h))
  grouped_verbs <- sf_label_verbs(dplyr::group_by(source, h, pt))
  for (verb in names(verbs)) {
    error <- expect_error(
      verbs[[verb]](.grouping = grouping_sets(c(pt, g))),
      class = "marginplyr_error", info = verb
    )
    expect_match(
      conditionMessage(error), "groups of a grouped `.data`",
      fixed = TRUE, info = verb
    )
    expect_no_error(grouped_verbs[[verb]](.grouping = grouping_sets(g)))
  }
})

test_that("a refusal of held and omitted geometries gives each its remedy", {
  skip_if_suggest_absent("sf")
  source <- sf_label_source()
  source$pt_text <- sf::st_as_text(source$pt)
  verbs <- sf_label_verbs(source)
  for (verb in names(verbs)) {
    error <- expect_error(
      verbs[[verb]](.grouping = grouping_sets(c(geometry, pt), c(geometry))),
      class = "marginplyr_error", info = verb
    )
    message <- conditionMessage(error)
    for (fragment in c("`geometry`", "`pt`", "`.by`", "`.grouping`",
                       "`NULL`")) {
      expect_match(message, fragment, fixed = TRUE, info = verb)
    }

    expect_no_error(
      verbs[[verb]](.by = geometry, .grouping = grouping_sets(pt_text, c()))
    )
    # The held `geometry`'s typed-missing label, with `pt` as text.
    expect_no_error(verbs[[verb]](
      .grouping = grouping_sets(c(geometry, pt_text), c(geometry)),
      .margin_label = list(geometry = NULL, pt_text = NULL)
    ))
  }
})

test_that("a per-dimension label names each refused geometry with its remedy", {
  skip_if_suggest_absent("sf")
  source <- sf_label_source()
  source$pt_text <- sf::st_as_text(source$pt)
  source$geometry_text <- sf::st_as_text(source$geometry)
  verbs <- sf_label_verbs(source)
  for (verb in names(verbs)) {
    held <- expect_error(
      verbs[[verb]](
        .grouping = grouping_sets(c(geometry, pt), c(geometry)),
        .margin_label = list(geometry = "Total", pt = NULL)
      ),
      class = "marginplyr_error", info = verb
    )
    for (fragment in c("`geometry`", "`pt`", "`.by`", "`.grouping`")) {
      expect_match(
        conditionMessage(held), fragment, fixed = TRUE, info = verb
      )
    }
    expect_no_error(verbs[[verb]](
      .by = geometry, .grouping = grouping_sets(pt_text, c()),
      .margin_label = list(pt_text = NULL)
    ))
    omitted <- expect_error(
      verbs[[verb]](
        .grouping = rollup(g, geometry, pt),
        .margin_label = list(g = "Total", geometry = "Total", pt = NULL)
      ),
      class = "marginplyr_error", info = verb
    )
    for (fragment in c("`geometry`", "`pt`", "st_as_text")) {
      expect_match(
        conditionMessage(omitted), fragment, fixed = TRUE, info = verb
      )
    }
    expect_no_error(verbs[[verb]](
      .grouping = rollup(g, geometry_text, pt_text),
      .margin_label = list(
        g = "Total", geometry_text = "Total", pt_text = NULL
      )
    ))
  }
})

test_that("an omitted geometry's typed-missing refusal names every column", {
  skip_if_suggest_absent("sf")
  source <- as.data.frame(sf_label_source())
  source$r <- as.raw(c(1, 1, 2))
  source$pt_text <- sf::st_as_text(source$pt)
  verbs <- sf_label_verbs(source)
  for (verb in names(verbs)) {
    for (label in list(NULL, NA_character_)) {
      error <- expect_error(
        verbs[[verb]](.grouping = rollup(g, r, pt), .margin_label = label),
        class = "marginplyr_error", info = verb
      )
      message <- conditionMessage(error)
      for (fragment in c("`r`", "`pt`", "st_as_text")) {
        expect_match(message, fragment, fixed = TRUE, info = verb)
      }
      expect_match(
        message, "Give `r` a supported non-missing label",
        fixed = TRUE, info = verb
      )
    }
    # Each remedy applied: `pt` as text, and a non-missing label for `r`.
    expect_no_error(verbs[[verb]](
      .grouping = rollup(g, r, pt_text),
      .margin_label = list(g = NULL, r = "x", pt_text = NULL)
    ))
  }
})

test_that("a labelled geometry's refusal names each typed-missing column", {
  skip_if_suggest_absent("sf")
  source <- as.data.frame(sf_label_source())
  source$r <- as.raw(c(1, 1, 2))
  source$pt_text <- sf::st_as_text(source$pt)
  verbs <- sf_label_verbs(source)
  for (verb in names(verbs)) {
    error <- expect_error(
      verbs[[verb]](
        .grouping = grouping_sets(c(geometry, pt, r), c(geometry)),
        .margin_label = list(geometry = "Total", pt = NULL, r = NULL)
      ),
      class = "marginplyr_error", info = verb
    )
    message <- conditionMessage(error)
    for (fragment in c("`r`", "`pt`", "`geometry`", "st_as_text", "`.by`")) {
      expect_match(message, fragment, fixed = TRUE, info = verb)
    }
    # Each remedy applied: `geometry` to `.by`, `pt` as text, and a
    # non-missing label for `r`.
    expect_no_error(verbs[[verb]](
      .by = geometry, .grouping = grouping_sets(c(pt_text, r), c()),
      .margin_label = list(pt_text = NULL, r = "x")
    ))

    # Every geometry omitted, and every geometry held.
    calls <- list(
      omitted = list(
        grouping = quote(rollup(g, r, geometry, pt)),
        label = list(g = "T", r = NULL, geometry = "T", pt = NULL),
        fragments = c("`r`", "`geometry`", "`pt`", "st_as_text")
      ),
      held = list(
        grouping = quote(grouping_sets(c(pt, g, r), c(pt))),
        label = list(pt = "T", g = "T", r = NULL),
        fragments = c("`r`", "`pt`", "`.by`", "`NULL`")
      )
    )
    for (call in names(calls)) {
      info <- paste(verb, call)
      error <- expect_error(
        rlang::inject(verbs[[verb]](
          .grouping = !!calls[[call]]$grouping,
          .margin_label = calls[[call]]$label
        )),
        class = "marginplyr_error", info = info
      )
      message <- conditionMessage(error)
      for (fragment in calls[[call]]$fragments) {
        expect_match(message, fragment, fixed = TRUE, info = info)
      }
    }
    # The held `pt`'s typed-missing remedy, with a non-missing label for `r`.
    expect_no_error(verbs[[verb]](
      .grouping = grouping_sets(c(pt, g, r), c(pt)),
      .margin_label = list(pt = NULL, g = "T", r = "x")
    ))
  }
})

# The public call needs dtplyr and sf together, which no test may require
# (AGENTS.md, *Release matrix*), so the dtplyr backend is built from its kind
# and given a zero-row frame, as a dtplyr selection proxy is; the public calls
# are probes in `tools/hunt/sf-margin-label-probes.R`.
test_that("a dtplyr geometry dimension reaches the geometry refusal", {
  skip_if_suggest_absent("sf")
  data <- as.data.frame(sf_label_source())
  backend <- structure(
    c(
      list(kind = "dtplyr", dialect = NULL, is_sql = FALSE),
      backend_capabilities("dtplyr")
    ),
    class = "marginplyr_backend"
  )
  info <- margin_column_info(
    data[0L, ], c("g", "pt", "geometry"),
    backend = backend, carried = names(data)
  )
  expect_identical(info$geometries, c("pt", "geometry"))
  expect_geometry_label_refusal(
    validate_margin_label(
      data[0L, ], dimensions = c("g", "pt", "geometry"),
      omitted = c("g", "pt", "geometry"), backend = backend,
      fixed = fixed_keys(), .margin_label = "Total",
      margin_labels = list(g = "Total", pt = "Total", geometry = "Total"),
      .check_margin_label = FALSE, column_info = info,
      on_observed_collision = abort_observed_label_collision
    ),
    c("pt", "geometry")
  )
})

test_that("a collected dtplyr operation keeps its geometry dimensions", {
  skip_if_suggest_absent("sf")
  data <- as.data.frame(sf_label_source())
  operation <- list(
    data = data, plan = list(dimensions = c("g", "pt")),
    data_vars = names(data)
  )
  collected <- collect_dtplyr_operation(operation)
  expect_identical(collected$column_info$geometries, "pt")
})


# `x`'s columns in their order, as a plain data frame.
sf_label_columns <- function(x) {
  vctrs::new_data_frame(as.list(x))
}

test_that("a typed-missing label beside a held geometry returns on sf", {
  skip_if_suggest_absent("sf")
  source <- sf_label_source()
  source$h <- "x"
  source$pt_text <- sf::st_as_text(source$pt)
  inputs <- list(
    tbl = sf::st_as_sf(dplyr::as_tibble(source)),
    grouped_df = dplyr::group_by(source, h),
    grouped_tbl = dplyr::group_by(sf::st_as_sf(dplyr::as_tibble(source)), h)
  )
  run <- function(data, case, label) {
    args <- list(data, n = quote(sum(v)), .grouping = case$grouping)
    args$.by <- case$by
    args <- c(args, if (!identical(label, "default")) {
      list(.margin_label = label)
    })
    rlang::inject(summarize_with_margins(!!!args))
  }
  cases <- list(
    list(by = quote(pt), grouping = quote(rollup(g)), keys = "g"),
    list(grouping = quote(grouping_sets(c(pt, g), c(pt))),
         keys = c("pt", "g")),
    list(grouping = quote(grouping_sets(c(geometry, g), c(geometry))),
         keys = c("geometry", "g")),
    list(grouping = quote(grouping_sets(c(geometry, pt_text), c(geometry))),
         keys = c("geometry", "pt_text"))
  )
  for (case in cases) {
    labels <- list(NULL, NA_character_, stats::setNames(
      rep(list(NULL), length(case$keys)), case$keys
    ))
    for (input in names(inputs)) {
      grouped <- dplyr::is_grouped_df(inputs[[input]])
      if (grouped && !is.null(case$by)) next
      # The ungrouped data-frame-backed call, with a grouped input's group as
      # its `.by`.
      reference <- if (grouped) utils::modifyList(case, list(by = quote(h)))
      # Where the default label returns, it fixes the result's class and
      # column order; a held geometry refuses it.
      sibling <- tryCatch(
        run(inputs[[input]], case, "default"),
        marginplyr_error = function(cnd) NULL
      )
      for (label in labels) {
        info <- paste(input, deparse(case$grouping), deparse(label))
        result <- run(inputs[[input]], case, label)
        expect_s3_class(result, c("sf", "tbl_df"))
        if (!is.null(sibling)) {
          expect_identical(class(result), class(sibling), info = info)
          expect_identical(names(result), names(sibling), info = info)
        }
        expected <- run(source, reference %||% case, label)
        expect_identical(attr(result, "sf_column"), attr(expected, "sf_column"),
                         info = info)
        expect_identical(
          sf_label_columns(result), sf_label_columns(expected), info = info
        )
        expect_identical(
          names(attr(result, "agr")),
          names(result)[!vapply(result, inherits, logical(1), "sfc")],
          info = info
        )
      }
    }
  }
  # Only `g` typed-missing beside `.by = pt`, and `.by` and the groups.
  tbl <- inputs$tbl
  expect_identical(
    sf_label_columns(summarize_with_margins(
      tbl, n = sum(v), .by = pt, .grouping = rollup(g),
      .margin_label = list(g = NULL)
    )),
    sf_label_columns(summarize_with_margins(
      source, n = sum(v), .by = pt, .grouping = rollup(g),
      .margin_label = list(g = NULL)
    ))
  )
  for (data in list(source, tbl)) {
    result <- summarize_with_margins(
      dplyr::group_by(data, h, pt), n = sum(v), .grouping = rollup(g),
      .margin_label = list(g = NULL)
    )
    expect_s3_class(result, "sf")
    expect_identical(
      names(attr(result, "agr")),
      names(result)[!vapply(result, inherits, logical(1), "sfc")]
    )
  }
})
