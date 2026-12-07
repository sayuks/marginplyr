# Probes for `regression-sweep.R`, and the cases `sf-native-order-sweep.R`
# compares with native combination: share-free summaries and expansions of an
# sf input with two geometry columns, crossing the backing, the grouping, `.by`
# and `.id`, with a one-geometry result and a dot-dot output as controls.
# Each case is three probes, so a change of column order alone shows on its
# `names` probe: the column names, the columns sorted by name with the class
# and the active geometry column, and `sf::st_agr()`.
suppressMessages(library(dplyr))

points <- function(...) {
  sf::st_sfc(lapply(list(...), sf::st_point))
}
# Each geometry column stands before a non-geometry one, so an expansion
# shows where its payload's geometry columns go.
t0 <- tibble(
  g = c("a", "a", "b", "b"),
  geometry = sf::st_set_crs(
    points(c(0, 0), c(1, 0), c(2, 0), c(3, 1)), 4326
  ),
  h = c("x", "y", "x", "y"),
  pt = sf::st_set_crs(points(c(9, 9), c(9, 9), c(8, 8), c(8, 8)), 3857),
  v = c(1, 2, 4, 8)
)
tbl <- sf::st_as_sf(t0, sf_column_name = "geometry")
inputs <- list(
  df = sf::st_sf(as.data.frame(t0), sf_column_name = "geometry",
                 sfc_last = FALSE),
  tbl = tbl,
  agr = sf::st_set_agr(tbl, c(g = "identity", h = "constant",
                              v = "aggregate"))
)
union <- quote(sf::st_union(geometry))
centroid <- quote(sf::st_centroid(sf::st_union(geometry)))
summaries <- list(
  a_c_n = rlang::exprs(a = !!union, c = !!centroid, n = sum(v)),
  a_n_c = rlang::exprs(a = !!union, n = sum(v), c = !!centroid),
  n_a_c = rlang::exprs(n = sum(v), a = !!union, c = !!centroid),
  c_n = rlang::exprs(c = !!centroid, n = sum(v)),
  one_a_n = rlang::exprs(a = !!union, n = sum(v)),
  dot_dot = rlang::exprs(a = !!union, c = !!centroid, `..1` = sum(v))
)
# Each grouping and the grouping sets it expands to, in plan order.
groupings <- list(
  single = list(quote(grouping_sets(g)), list("g")),
  total = list(quote(grouping_sets(g, c())), list("g", character())),
  rollup = list(quote(rollup(g)), list("g", character())),
  cube = list(quote(cube(g, h)),
              list(c("g", "h"), "g", "h", character()))
)
bys <- list(none = character(), h = "h", pt = "pt")
ids <- list(none = list(), id = list(.sort = "first", .id = "sid"))
# An expansion keeps every input column; `one` drops `pt` so one geometry is
# left.
payloads <- list(two = character(), one = "pt")

cases <- list()
for (input in names(inputs)) {
  for (grouping in names(groupings)) {
    for (by in names(bys)) {
      # `h` cannot be both a `.by` key and a dimension.
      if (grouping == "cube" && by == "h") next
      for (id in names(ids)) {
        for (summary in names(summaries)) {
          verbs <- if (input == "tbl") {
            c("summarize_with_margins", "summarise_with_margins")
          } else {
            "summarize_with_margins"
          }
          for (verb in verbs) {
            cases[[paste(verb, input, grouping, summary, by, id, sep = "|")]] <-
              list(verb = verb, data = inputs[[input]],
                   dots = summaries[[summary]], by = bys[[by]],
                   grouping = groupings[[grouping]], id = ids[[id]],
                   dot_dot = summary == "dot_dot")
          }
        }
        for (payload in names(payloads)) {
          if (by == "pt" && payload == "one") next
          data <- inputs[[input]]
          if (length(payloads[[payload]])) {
            data <- data[setdiff(names(data), payloads[[payload]])]
          }
          cases[[paste("expand_with_margins", input, grouping, payload, by,
                       id, sep = "|")]] <-
            list(verb = "expand_with_margins", data = data, dots = list(),
                 by = bys[[by]], grouping = groupings[[grouping]],
                 id = ids[[id]], dot_dot = FALSE)
        }
      }
    }
  }
}

# The call a case makes.
run_case <- function(case) {
  by <- if (length(case$by)) rlang::sym(case$by)
  rlang::inject(get(case$verb, asNamespace("marginplyr"))(
    case$data, !!!case$dots, .by = !!by, .grouping = !!case$grouping[[1L]],
    !!!case$id
  ))
}

facets <- list(
  names = names,
  body = function(x) {
    list(columns = lapply(sort(names(x)), function(name) x[[name]]),
         class = class(x), active = attr(x, "sf_column"))
  },
  agr = function(x) if (inherits(x, "sf")) sf::st_agr(x)
)
probes <- list()
# A probe runs after the loops have moved on, so it holds forced copies.
probe <- function(case, facet) {
  force(case)
  force(facet)
  function() facet(run_case(case))
}
for (name in names(cases)) {
  for (facet in names(facets)) {
    probes[[paste(name, facet, sep = "|")]] <-
      probe(cases[[name]], facets[[facet]])
  }
}
