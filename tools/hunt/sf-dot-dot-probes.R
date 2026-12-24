# Probes for `regression-sweep.R`, and the cases `sf-dot-dot-sweep.R` compares:
# calls on an sf input with dot-dot names in some places (a summary, a share's
# measure, a geometry summary, `.id`, a grouping key) and the same call with
# ordinary names there, crossing the backing, `sf::st_agr()`, a grouped,
# zero-row or two-geometry input, the grouping and the order of its sets, a
# geometry `.by` and `.sort`. Each case is two probes, the dot-dot call and its
# twin.
suppressMessages(library(dplyr))

points <- function(...) {
  sf::st_sfc(lapply(list(...), sf::st_point))
}
d0 <- sf::st_sf(
  g = c("a", "a", "b", "b"), h = c("x", "y", "x", "y"), v = c(1, 2, 4, 8),
  geometry = sf::st_set_crs(
    points(c(0, 0), c(1, 0), c(2, 0), c(3, 1)), 4326
  )
)
tbl <- sf::st_as_sf(as_tibble(d0))
# Adds a second geometry, for a geometry `.by`.
with_pt <- function(data) {
  data$pt <- sf::st_set_crs(
    points(c(9, 9), c(9, 9), c(8, 8), c(8, 8)), 3857
  )
  data
}
relations <- c(g = "identity", h = "constant", v = "aggregate")
inputs <- list(
  df = d0, tbl = tbl,
  agr_df = sf::st_set_agr(d0, relations),
  agr_tbl = sf::st_set_agr(tbl, relations),
  grouped = group_by(tbl, h),
  zero_df = d0[0, ], zero_tbl = tbl[0, ],
  pt_df = with_pt(d0), pt_tbl = with_pt(tbl)
)

# Each shape builds its call's arguments from the names `x` it puts in its
# places; `twin` holds the ordinary names, and `dot_dot` the sets of names it
# is tried with, each as long as `twin`.
union <- quote(sf::st_union(geometry))
summary_of <- function(name, expr) rlang::set_names(list(expr), name)
shapes <- list(
  sum = list(
    twin = "n", dot_dot = list("..1", "...", "..+1", ".. 1"),
    args = function(x) summary_of(x, quote(sum(v)))
  ),
  total = list(
    twin = "n", dot_dot = list("..1", "..+1"),
    args = function(x) {
      c(summary_of(x, quote(sum(v))),
        list(p = rlang::call2("share_of_total", as.symbol(x))))
    }
  ),
  parent = list(
    twin = "n", dot_dot = list("..1"),
    args = function(x) {
      c(summary_of(x, quote(sum(v))),
        list(p = rlang::call2("share_of_parent", as.symbol(x))))
    }
  ),
  geometry_last = list(
    twin = "u", dot_dot = list("..1", "...", "..+1"),
    args = function(x) c(list(n = quote(sum(v))), summary_of(x, union))
  ),
  geometry_first = list(
    twin = "u", dot_dot = list("..1"),
    args = function(x) c(summary_of(x, union), list(n = quote(sum(v))))
  ),
  geometry_share = list(
    twin = "u", dot_dot = list("..1"),
    args = function(x) {
      c(summary_of(x, union),
        list(n = quote(sum(v)), p = quote(share_of_total(n))))
    }
  ),
  id = list(
    twin = "sid", dot_dot = list("..1", "...", "..+1"),
    args = function(x) list(n = quote(sum(v)), .id = x)
  ),
  sum_id = list(
    twin = c("n", "sid"), dot_dot = list(c("..1", "..2")),
    args = function(x) {
      c(summary_of(x[[1L]], quote(sum(v))), list(.id = x[[2L]]))
    }
  ),
  expand_id = list(
    twin = "sid", dot_dot = list("..1", "..."), verb = "expand_with_margins",
    args = function(x) list(.id = x)
  )
)
groupings <- list(
  by = list(.by = quote(g)),
  single = list(.grouping = quote(grouping_sets(g))),
  rollup = list(.grouping = quote(rollup(g))),
  total_first = list(.grouping = quote(grouping_sets(c(), g))),
  total_last = list(.grouping = quote(grouping_sets(g, c()))),
  cube = list(.grouping = quote(cube(g, h))),
  by_rollup = list(.by = quote(h), .grouping = quote(rollup(g))),
  by_geometry = list(.by = quote(geometry), .grouping = quote(rollup(g)))
)
sorts <- list(none = list(), first = list(.sort = "first"))

cases <- list()
for (shape in names(shapes)) {
  verb <- shapes[[shape]]$verb
  if (is.null(verb)) verb <- "summarize_with_margins"
  for (input in names(inputs)) {
    for (grouping in names(groupings)) {
      # An expansion has no `.by`-only form.
      if (verb == "expand_with_margins" && grouping == "by") next
      for (sort in names(sorts)) {
        for (dot_dot in shapes[[shape]]$dot_dot) {
          name <- paste(shape, input, grouping, sort,
                        paste(dot_dot, collapse = ","), sep = "|")
          cases[[name]] <- list(
            verb = verb, data = inputs[[input]],
            grouping = c(groupings[[grouping]], sorts[[sort]]),
            args = shapes[[shape]]$args, names = dot_dot,
            twin = shapes[[shape]]$twin
          )
        }
      }
    }
  }
}

key_inputs <- list(
  key_df = with_pt(d0), key_tbl = with_pt(tbl),
  key_agr_df = with_pt(d0), key_agr_tbl = with_pt(tbl),
  key_grouped = group_by(with_pt(tbl), h),
  key_zero_df = with_pt(d0)[0, ], key_zero_tbl = with_pt(tbl)[0, ]
)
# Adds a copy of `g` under the key's name; with `agr`, gives the key a relation
# of its own.
keyed <- function(data, agr = FALSE) {
  force(data)
  function(key) {
    data[[key]] <- data$g
    if (agr) {
      key_relation <- rlang::set_names("identity", key)
      data <- sf::st_set_agr(data, c(relations, key_relation))
    }
    data
  }
}
all_of_key <- function(key) rlang::expr(dplyr::all_of(!!key))
key_shapes <- list(
  key_sum = function(key) list(n = quote(sum(v))),
  key_total = function(key) {
    list(n = quote(sum(v)), p = quote(share_of_total(n)))
  },
  key_id = function(key) list(n = quote(sum(v)), .id = "sid"),
  key_geometry_first = function(key) list(u = union, n = quote(sum(v))),
  key_two_geometries = function(key) {
    list(a = union, c = quote(sf::st_centroid(sf::st_union(geometry))),
         n = quote(sum(v)))
  },
  key_dot_dot_output = function(key) {
    list(`..1` = quote(sum(v)), p = quote(share_of_total(`..1`)))
  },
  key_dot_dot_id = function(key) list(n = quote(sum(v)), .id = "..1"),
  key_expand = function(key) list()
)
key_groupings <- list(
  total_first = function(key) {
    list(.grouping = rlang::expr(grouping_sets(c(), !!all_of_key(key))))
  },
  total_last = function(key) {
    list(.grouping = rlang::expr(grouping_sets(!!all_of_key(key), c())))
  },
  by = function(key) list(.by = all_of_key(key)),
  rollup = function(key) {
    list(.grouping = rlang::expr(rollup(!!all_of_key(key))))
  },
  rollup_g = function(key) {
    list(.grouping = rlang::expr(rollup(!!all_of_key(key), g)))
  },
  cube = function(key) {
    list(.grouping = rlang::expr(cube(!!all_of_key(key), h)))
  },
  sort_id = function(key) {
    list(.grouping = rlang::expr(rollup(!!all_of_key(key))), .sort = "first",
         .id = "sid")
  },
  by_pt_geometry = function(key) {
    list(.by = quote(c(pt, geometry)),
         .grouping = rlang::expr(rollup(!!all_of_key(key))))
  },
  by_pt = function(key) {
    list(.by = quote(pt), .grouping = rlang::expr(rollup(!!all_of_key(key))),
         .margin_label = NULL)
  }
)
for (shape in names(key_shapes)) {
  verb <- "summarize_with_margins"
  if (shape == "key_expand") verb <- "expand_with_margins"
  for (input in names(key_inputs)) {
    for (grouping in names(key_groupings)) {
      if (verb == "expand_with_margins" && grouping %in% c("by", "by_pt")) next
      if (input == "key_grouped" && grepl("^by|^cube", grouping)) next
      # `sort_id` brings its own `.id`.
      if (grepl("_id$", shape) && grouping == "sort_id") next
      for (key in c("..+1", ".. 1")) {
        name <- paste(shape, input, grouping, "none", key, sep = "|")
        cases[[name]] <- list(
          verb = verb,
          data = keyed(key_inputs[[input]], agr = grepl("agr", input)),
          grouping = key_groupings[[grouping]], args = key_shapes[[shape]],
          names = key, twin = "k"
        )
      }
    }
  }
}

# The call a case makes with `names` in its places.
run_case <- function(case, names) {
  data <- case$data
  grouping <- case$grouping
  if (is.function(data)) data <- data(names)
  if (is.function(grouping)) grouping <- grouping(names)
  rlang::inject(get(case$verb, asNamespace("marginplyr"))(
    data, !!!case$args(names), !!!grouping
  ))
}

probes <- lapply(cases, function(case) {
  force(case)
  function() run_case(case, case$names)
})
names(probes) <- paste(names(cases), "dot_dot", sep = "|")
# Cases that differ only in their dot-dot names, a name's last field, have one
# twin.
probe_groups <- lapply(
  unname(split(names(cases), sub("[|][^|]*$", "", names(cases)))),
  function(sharing) {
    case <- cases[[sharing[[1L]]]]
    list(
      setup = function() run_case(case, case$twin),
      outputs = rlang::rep_named(paste(sharing, "twin", sep = "|"),
                                 list(identity))
    )
  }
)
