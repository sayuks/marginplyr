# Probes for `regression-sweep.R`: the attribute-geometry relation of a Margin
# verb's sf result, on shapes where a geometry column stands before a
# non-geometry one (#1950), and typed-missing Margin labels beside a geometry
# every set holds (#1954). Each case is three probes: the result, whether its
# relation names exactly its non-`sfc` columns in order, and the result of a
# caller's `dplyr::rename()` of its first two non-`sfc` columns.
suppressMessages(library(dplyr))

points <- function(...) {
  sf::st_sfc(lapply(list(...), sf::st_point), crs = 4326)
}
d <- sf::st_sf(
  g = c("a", "a", "b"), h = c("x", "x", "x"), v = c(1, 2, 4),
  geometry = points(c(0, 0), c(1, 0), c(2, 1))
)
d$pt <- points(c(9, 9), c(9, 9), c(8, 8))
d$pt_text <- sf::st_as_text(d$pt)
d1 <- d[c("g", "v", "geometry")]
# Each geometry column stands before a non-geometry one.
t0 <- tibble(
  g = c("a", "a", "b", "b"),
  geometry = points(c(0, 0), c(1, 0), c(2, 0), c(3, 1)),
  h = c("x", "y", "x", "y"),
  pt = points(c(9, 9), c(9, 9), c(8, 8), c(8, 8)),
  v = c(1, 2, 4, 8)
)
backed <- function(x) list(df = x, tbl = sf::st_as_sf(as_tibble(x)))
two <- backed(d)
one <- backed(d1)
ordered <- list(
  df = sf::st_sf(as.data.frame(t0), sf_column_name = "geometry",
                 sfc_last = FALSE),
  tbl = sf::st_as_sf(t0, sf_column_name = "geometry")
)

union <- quote(sf::st_union(geometry))
centroid <- quote(sf::st_centroid(sf::st_union(geometry)))
case_store <- new.env(parent = emptyenv())
case_store$cases <- list()
add <- function(name, call) {
  case_store$cases[[name]] <- call
}
for (backing in c("df", "tbl")) {
  x <- two[[backing]]
  x1 <- one[[backing]]
  xo <- ordered[[backing]]
  add(paste("share_two", backing, sep = "|"), rlang::expr(
    summarize_with_margins(!!x, u = !!union, n = sum(v),
                           p = share_of_total(n), .by = pt,
                           .grouping = rollup(g))
  ))
  add(paste("share_one", backing, sep = "|"), rlang::expr(
    summarize_with_margins(!!x1, a = !!union, c = !!centroid, n = sum(v),
                           p = share_of_total(n), .grouping = rollup(g))
  ))
  add(paste("single_by", backing, sep = "|"), rlang::expr(
    summarize_with_margins(!!x1, a = !!union, c = !!centroid, n = sum(v),
                           .by = g)
  ))
  add(paste("by_pt_g", backing, sep = "|"), rlang::expr(
    summarize_with_margins(!!x, u = !!union, n = sum(v), .by = c(pt, g))
  ))
  add(paste("share_free_by_pt", backing, sep = "|"), rlang::expr(
    summarize_with_margins(!!x, u = !!union, n = sum(v), .by = pt,
                           .grouping = rollup(g))
  ))
  for (grouping in list(quote(rollup(g)), quote(rollup(g, h)))) {
    add(paste("expand", backing, deparse(grouping), sep = "|"), rlang::expr(
      expand_with_margins(!!xo, .grouping = !!grouping)
    ))
  }

  labels <- list(
    default = NULL, null = list(.margin_label = NULL),
    na = list(.margin_label = NA_character_),
    g_null = list(.margin_label = list(g = NULL)),
    g_string = list(.margin_label = list(g = "T"))
  )
  inputs <- list(plain = x, grouped_h = group_by(x, h))
  for (label in names(labels)) {
    add(paste("label_by_pt", backing, label, sep = "|"), rlang::expr(
      summarize_with_margins(!!x, n = sum(v), .by = pt,
                             .grouping = rollup(g), !!!labels[[label]])
    ))
    add(paste("label_grouped_h_pt", backing, label, sep = "|"), rlang::expr(
      summarize_with_margins(!!group_by(x, h, pt), n = sum(v),
                             .grouping = rollup(g), !!!labels[[label]])
    ))
  }
  held_labels <- list(
    null = function(columns) list(.margin_label = NULL),
    na = function(columns) list(.margin_label = NA_character_),
    all_null = function(columns) {
      list(.margin_label = rlang::set_names(
        rep(list(NULL), length(columns)), columns
      ))
    }
  )
  held <- list(
    pt = list(quote(grouping_sets(c(pt, g), c(pt))), c("pt", "g")),
    geometry = list(quote(grouping_sets(c(geometry, g), c(geometry))),
                    c("geometry", "g")),
    pt_text = list(quote(grouping_sets(c(geometry, pt_text), c(geometry))),
                   c("geometry", "pt_text"))
  )
  for (input in names(inputs)) {
    for (set in names(held)) {
      for (label in names(held_labels)) {
        add(paste("held", backing, input, set, label, sep = "|"), rlang::expr(
          summarize_with_margins(
            !!inputs[[input]], n = sum(v), .grouping = !!held[[set]][[1L]],
            !!!held_labels[[label]](held[[set]][[2L]])
          )
        ))
      }
    }
  }
  add(paste("by_geometry_pt_text", backing, sep = "|"), rlang::expr(
    summarize_with_margins(!!x, n = sum(v), .by = geometry,
                           .grouping = grouping_sets(pt_text, c()),
                           .margin_label = list(pt_text = NULL))
  ))
}
cases <- case_store$cases

relation_valid <- function(x) {
  if (!inherits(x, "sf")) {
    return(NA)
  }
  attributes <- names(x)[!vapply(x, inherits, logical(1), "sfc")]
  identical(names(attr(x, "agr")), attributes)
}
caller_rename <- function(x) {
  attributes <- names(x)[!vapply(x, inherits, logical(1), "sfc")]
  pairs <- rlang::set_names(head(attributes, 2L),
                            toupper(head(attributes, 2L)))
  dplyr::rename(x, !!!pairs)
}
facets <- list(
  result = identity,
  relation_valid = relation_valid,
  caller_rename = caller_rename
)
probes <- list()
# A probe runs after the loops have moved on, so it holds forced copies.
probe <- function(call, facet) {
  force(call)
  force(facet)
  function() facet(eval(call, asNamespace("marginplyr")))
}
for (name in names(cases)) {
  for (facet in names(facets)) {
    probes[[paste(name, facet, sep = "|")]] <-
      probe(cases[[name]], facets[[facet]])
  }
}
