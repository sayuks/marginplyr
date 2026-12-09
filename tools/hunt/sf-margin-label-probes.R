# Probes for `regression-sweep.R`, crossing a geometry Margin dimension's
# Margin label with the grouping, raw and list Margin dimensions beside it,
# the four Margin verbs and the input class.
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

# dtplyr inputs (#1943). A probe collects what it returns, which
# `regression-sweep.R` requires. `expand_with_margins()` with
# `.grouping = rollup(g)` over a dtplyr input holding a raw column fails in
# data.table's set-operation check, so the dtplyr inputs hold none.
d1 <- d0
d1$r <- NULL
d1$h <- c("x", "y", "y")
dtplyr_inputs <- list(
  dt_sf = function() dtplyr::lazy_dt(d1),
  dt_df = function() dtplyr::lazy_dt(as.data.frame(d1)),
  dt_tbl = function() dtplyr::lazy_dt(as_tibble(d1)),
  dt_dt = function() dtplyr::lazy_dt(data.table::as.data.table(d1)),
  dt_filter = function() filter(dtplyr::lazy_dt(as.data.frame(d1)), v > 0)
)
without_raw <- vapply(groupings, function(x) !"r" %in% x[[2L]], logical(1))
dtplyr_groupings <- c(groupings[without_raw], list(
  cube = list(quote(cube(g, pt)), c("g", "pt")),
  cube_h = list(quote(cube(h, pt)), c("h", "pt")),
  g_only = list(quote(rollup(g)), "g")
))
dtplyr_verbs <- verbs
# `compare` lists no probe both sides fail, so a `class` probe returns the
# class of the failure instead.
condition_class <- function(expr) {
  tryCatch({
    expr
    "returned"
  }, error = function(cnd) {
    if (inherits(cnd, "marginplyr_error")) "marginplyr_error" else
      class(cnd)[[1L]]
  })
}
dtplyr_probe <- function(input, verb, args, classify = FALSE) {
  force(input)
  force(verb)
  force(args)
  if (classify) {
    function() condition_class(collect(rlang::inject(verb(input(), !!!args))))
  } else {
    function() collect(rlang::inject(verb(input(), !!!args)))
  }
}
for (input in names(dtplyr_inputs)) {
  for (grouping in names(dtplyr_groupings)) {
    for (label in names(labels)) {
      for (verb in names(dtplyr_verbs)) {
        args <- c(
          list(.grouping = dtplyr_groupings[[grouping]][[1L]]),
          labels[[label]](dtplyr_groupings[[grouping]][[2L]])
        )
        name <- paste(input, grouping, label, verb, sep = "|")
        probes[[name]] <- dtplyr_probe(
          dtplyr_inputs[[input]], dtplyr_verbs[[verb]], args
        )
        probes[[paste(name, "class", sep = "|")]] <- dtplyr_probe(
          dtplyr_inputs[[input]], dtplyr_verbs[[verb]], args, classify = TRUE
        )
      }
    }
  }
}

# The remedies a geometry refusal names, over dtplyr: a text column built
# before `lazy_dt()` in place of the geometry, and `.by` or a grouped input
# for a geometry every set holds.
d_text <- as.data.frame(d1)
d_text$pt_text <- sf::st_as_text(d_text$pt)
remedies <- list(
  text_summary = function() {
    collect(summarize_with_margins(
      dtplyr::lazy_dt(d_text), n = sum(v), .grouping = rollup(g, pt_text)
    ))
  },
  text_expand = function() {
    collect(expand_with_margins(
      dtplyr::lazy_dt(d_text), .grouping = rollup(g, pt_text)
    ))
  },
  text_nest_by = function() {
    collect(nest_by_with_margins(
      dtplyr::lazy_dt(d_text), .grouping = rollup(g, pt_text)
    ))
  },
  by_expand = function() {
    collect(expand_with_margins(
      dtplyr::lazy_dt(d_text), .by = pt, .grouping = rollup(g)
    ))
  },
  by_nest_by = function() {
    collect(nest_by_with_margins(
      dtplyr::lazy_dt(d_text), .by = pt, .grouping = rollup(g)
    ))
  },
  grouped_expand = function() {
    collect(expand_with_margins(
      group_by(dtplyr::lazy_dt(d_text), pt), .grouping = rollup(g)
    ))
  },
  grouped_nest_by = function() {
    collect(nest_by_with_margins(
      group_by(dtplyr::lazy_dt(d_text), pt), .grouping = rollup(g)
    ))
  },
  by_summary_class = function() {
    condition_class(collect(summarize_with_margins(
      dtplyr::lazy_dt(d_text), n = sum(v), .by = pt, .grouping = rollup(g)
    )))
  }
)
names(remedies) <- paste("remedy", names(remedies), sep = "|")
probes <- c(probes, remedies)

# How many times `nest_by_with_margins()` ran the dtplyr step, counted by the
# filter predicate. A geometry label refusal is raised before the step is
# collected (#1943); a held geometry under `NULL` is collected and returns.
step_runs <- function(grouping, label) {
  force(grouping)
  force(label)
  function() {
    count <- new.env()
    count$runs <- 0L
    keep <- function(x) {
      count$runs <- count$runs + 1L
      rep(TRUE, length(x))
    }
    step <- filter(dtplyr::lazy_dt(as.data.frame(d1)), keep(.data$v))
    try(
      collect(rlang::inject(nest_by_with_margins(
        step, .grouping = !!grouping, !!!label
      ))),
      silent = TRUE
    )
    count$runs
  }
}
step_run_probes <- list(
  omitted_default = step_runs(quote(rollup(g, pt)), list()),
  held_string = step_runs(
    quote(grouping_sets(c(pt, g), c(pt))), list(.margin_label = "All")
  ),
  held_null = step_runs(
    quote(grouping_sets(c(pt, g), c(pt))), list(.margin_label = NULL)
  )
)
names(step_run_probes) <- paste("step_runs", names(step_run_probes), sep = "|")
probes <- c(probes, step_run_probes)
