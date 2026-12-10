# Probes for `regression-sweep.R`: every Margin verb on an sf input whose
# active geometry stands between its other columns (#1955), crossing the
# backing, set relation values, a grouped input, the grouping, `.by`, `.sort`
# and `.id`. Each case is three probes: the result, its column names and its
# `sf::st_agr()`, so a change of order or relation alone shows on its own
# probe.
suppressMessages(library(dplyr))

points <- function(...) {
  sf::st_sfc(lapply(list(...), sf::st_point), crs = 4326)
}
d <- sf::st_sf(
  g = c("a", "a", "b", "b"),
  geometry = points(c(0, 0), c(1, 0), c(2, 0), c(3, 1)),
  h = c("x", "y", "x", "y"), v = c(1, 2, 4, 8)
)[c("g", "geometry", "h", "v")]
relations <- c(g = "identity", h = "constant", v = "aggregate")
inputs <- list(
  df = d,
  tbl = sf::st_as_sf(as_tibble(d)),
  agr_df = sf::st_set_agr(d, relations),
  agr_tbl = sf::st_set_agr(sf::st_as_sf(as_tibble(d)), relations),
  grouped = group_by(d, h)
)

union <- quote(sf::st_union(geometry))
groupings <- list(
  single = quote(grouping_sets(g)),
  empty = quote(grouping_sets(c())),
  rollup = quote(rollup(g))
)
verbs <- list(
  expand = function(x, grouping, by, extra) {
    rlang::expr(expand_with_margins(!!x, !!!by, .grouping = !!grouping,
                                    !!!extra))
  },
  summary = function(x, grouping, by, extra) {
    rlang::expr(summarize_with_margins(!!x, a = !!union, n = sum(v),
                                       !!!by, .grouping = !!grouping,
                                       !!!extra))
  },
  share = function(x, grouping, by, extra) {
    rlang::expr(summarize_with_margins(!!x, a = !!union, n = sum(v),
                                       p = share_of_total(n), !!!by,
                                       .grouping = !!grouping, !!!extra))
  },
  nest = function(x, grouping, by, extra) {
    rlang::expr(nest_with_margins(!!x, !!!by, .grouping = !!grouping,
                                  !!!extra))
  },
  nest_by = function(x, grouping, by, extra) {
    rlang::expr(nest_by_with_margins(!!x, !!!by, .grouping = !!grouping,
                                     !!!extra))
  }
)
bys <- list(none = list(), v = list(.by = quote(v)))
extras <- list(
  none = list(),
  first = list(.sort = "first"),
  last = list(.sort = "last"),
  id_first = list(.id = "sid", .sort = "first")
)

cases <- list()
for (input in names(inputs)) {
  for (verb in names(verbs)) {
    for (grouping in names(groupings)) {
      for (by in names(bys)) {
        # A grouped input refuses `.by`.
        if (input == "grouped" && by != "none") next
        for (extra in names(extras)) {
          cases[[paste(input, verb, grouping, by, extra, sep = "|")]] <-
            verbs[[verb]](inputs[[input]], groupings[[grouping]],
                          bys[[by]], extras[[extra]])
        }
      }
    }
  }
  # Positional and range selections resolve against the input's own order.
  if (input != "grouped") {
    for (selection in list(3L, quote(g:h))) {
      label <- paste(deparse(selection), collapse = "")
      cases[[paste(input, "expand_by", label, sep = "|")]] <- rlang::expr(
        expand_with_margins(!!inputs[[input]], .by = !!selection)
      )
      cases[[paste(input, "summary_by", label, sep = "|")]] <- rlang::expr(
        summarize_with_margins(!!inputs[[input]], n = sum(v),
                               .by = !!selection)
      )
    }
  }
}

relation <- function(x) if (inherits(x, "sf")) sf::st_agr(x) else NULL
facets <- list(result = identity, names = names, relation = relation)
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
