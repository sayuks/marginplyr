# Probes for `regression-sweep.R`, crossing a geometry Margin dimension's
# Margin label with the grouping, other columns a typed-missing label cannot
# represent (raw and list), the four Margin verbs and the input class.
suppressMessages(library(dplyr))

points <- function(...) {
  sf::st_sfc(lapply(list(...), sf::st_point), crs = 4326)
}
d0 <- sf::st_sf(
  g = c("a", "a", "b"), v = c(1, 2, 4),
  geometry = points(c(0, 0), c(1, 0), c(2, 0))
)
d0$pt <- points(c(9, 9), c(9, 9), c(8, 8))
d0$r <- as.raw(c(1, 1, 2))
d0$l <- list(1:2, 1:2, 3L)

inputs <- list(
  sf = d0, sf_tbl = sf::st_as_sf(as_tibble(d0)),
  df = as.data.frame(d0), tbl = as_tibble(d0)
)
# Each grouping's columns, which a per-dimension label names.
groupings <- list(
  held = list(quote(grouping_sets(c(pt, g), c(pt))), c("pt", "g")),
  omitted = list(quote(rollup(g, pt)), c("g", "pt")),
  active_omitted = list(quote(rollup(g, geometry)), c("g", "geometry")),
  single_set = list(quote(grouping_sets(c(geometry, g))), c("geometry", "g")),
  both_held = list(
    quote(grouping_sets(c(geometry, pt, g), c(geometry, pt))),
    c("geometry", "pt", "g")
  ),
  held_and_omitted = list(
    quote(grouping_sets(c(geometry, pt), c(geometry))), c("geometry", "pt")
  ),
  raw_omitted = list(quote(rollup(g, r, pt)), c("g", "r", "pt")),
  list_omitted = list(quote(rollup(g, l, pt)), c("g", "l", "pt")),
  raw_list_omitted = list(quote(rollup(g, r, l, pt)), c("g", "r", "l", "pt")),
  raw_only = list(quote(rollup(g, r)), c("g", "r")),
  held_raw_omitted = list(
    quote(grouping_sets(c(pt, g, r), c(pt))), c("pt", "g", "r")
  ),
  held_omitted_raw = list(
    quote(grouping_sets(c(geometry, pt, r), c(geometry))),
    c("geometry", "pt", "r")
  ),
  two_omitted_raw = list(
    quote(rollup(g, r, geometry, pt)), c("g", "r", "geometry", "pt")
  )
)
geometry_columns <- c("geometry", "pt")
# A per-dimension label gives geometry columns one label and the rest another.
per_dimension <- function(columns, geometry, other) {
  labels <- lapply(columns, function(column) {
    if (column %in% geometry_columns) geometry else other
  })
  names(labels) <- columns
  labels
}
labels <- list(
  default = function(columns) NULL,
  string = function(columns) list(.margin_label = "All"),
  null = function(columns) list(.margin_label = NULL),
  na = function(columns) list(.margin_label = NA_character_),
  list_all_null = function(columns) {
    list(.margin_label = per_dimension(columns, NULL, NULL))
  },
  list_geometry_string = function(columns) {
    list(.margin_label = per_dimension(columns, "Total", NULL))
  },
  list_geometry_null = function(columns) {
    list(.margin_label = per_dimension(columns, NULL, "Total"))
  },
  list_geometry_na = function(columns) {
    list(.margin_label = per_dimension(columns, NA_character_, "Total"))
  },
  # The first geometry, if any, takes a string and every other dimension
  # `NULL`.
  list_first_geometry_string = function(columns) {
    labels <- per_dimension(columns, NULL, NULL)
    labels[head(intersect(columns, geometry_columns), 1L)] <- list("Total")
    list(.margin_label = labels)
  }
)
verbs <- list(
  summary = function(...) summarize_with_margins(..., n = sum(v)),
  expand = expand_with_margins,
  nest = nest_with_margins,
  nest_by = nest_by_with_margins
)

probes <- list()
# A probe evaluates its arguments when it runs, after the loops have moved on,
# so it holds its own forced copy.
probe <- function(verb, args) {
  force(verb)
  force(args)
  function() rlang::inject(verb(!!!args))
}
for (input in names(inputs)) {
  for (grouping in names(groupings)) {
    for (label in names(labels)) {
      for (verb in names(verbs)) {
        args <- c(
          list(inputs[[input]], .grouping = groupings[[grouping]][[1L]]),
          labels[[label]](groupings[[grouping]][[2L]])
        )
        name <- paste(input, grouping, label, verb, sep = "|")
        probes[[name]] <- probe(verbs[[verb]], args)
      }
    }
  }
}
