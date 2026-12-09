# Extracted from test-sf-labels.R:474

# prequel ----------------------------------------------------------------------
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
sf_label_columns <- function(x) {
  vctrs::new_data_frame(as.list(dplyr::ungroup(x)))
}

# test -------------------------------------------------------------------------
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
