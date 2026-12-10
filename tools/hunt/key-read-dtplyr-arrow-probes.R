# Probes for `regression-sweep.R`: a summary that reads a grouping key, held
# by its grouping set or omitted from it, inside or outside an aggregate, on a
# dtplyr step and on each Arrow input (#1969). Each probe is
# `summarize_with_margins()` on one combination, collected and sorted.
suppressMessages(library(dplyr))

d <- data.frame(
  g = c("a", "a", "b"), h = c("x", "y", "x"), v = c(1, 2, 4),
  i = c(1L, 2L, 4L)
)
d_single <- data.frame(g = c("a", "b"), h = c("x", "x"), v = c(1, 2))
key_name <- "g"
value_name <- "v"

sorted <- function(x) {
  x <- as.data.frame(collect(x))
  # Arrow returns groups in no fixed order, so the row names are dropped too.
  x <- x[do.call(order, unname(as.list(x))), , drop = FALSE]
  rownames(x) <- NULL
  x
}

probes <- list()

# dtplyr ------------------------------------------------------------------

dt_inputs <- list(
  plain = function(data) dtplyr::lazy_dt(data),
  grouped = function(data) group_by(dtplyr::lazy_dt(data), g),
  derived = function(data) mutate(dtplyr::lazy_dt(data), w = v * 2)
)
dt_groupings <- list(
  by = list(.by = quote(g)),
  by_rollup = list(.by = quote(g), .grouping = quote(rollup(h))),
  rollup = list(.grouping = quote(rollup(g, h))),
  cube = list(.grouping = quote(cube(g, h))),
  sets = list(.grouping = quote(grouping_sets(c(g, h), g))),
  group = list(),
  group_rollup = list(.grouping = quote(rollup(h)))
)
dt_summaries <- list(
  paste = rlang::exprs(s = sum(v), x = paste0(g, "!")),
  nchar = rlang::exprs(s = sum(v), x = nchar(g)),
  toupper = rlang::exprs(s = sum(v), x = toupper(g)),
  pronoun = rlang::exprs(s = sum(v), x = paste0(.data$g, "!")),
  pronoun_index = rlang::exprs(s = sum(v), x = paste0(.data[["g"]], "!")),
  first = rlang::exprs(s = sum(v), x = paste0(first(g), "!")),
  max = rlang::exprs(s = sum(v), x = max(g)),
  unique = rlang::exprs(s = sum(v), x = unique(g)),
  index = rlang::exprs(s = sum(v), x = g[1]),
  inside = rlang::exprs(s = sum(v), x = sum(nchar(g))),
  length = rlang::exprs(s = sum(v), x = length(g)),
  expand = rlang::exprs(s = sum(v), extra = 1:2),
  ordinary = rlang::exprs(s = sum(v), x = v),
  median = rlang::exprs(m = median(i)),
  median_max = rlang::exprs(m = median(i), t = max(g)),
  median_paste = rlang::exprs(m = median(i), t = paste0(g, "!")),
  index_var = rlang::exprs(s = sum(v), x = paste0(.data[[key_name]], "!")),
  index_var_other = rlang::exprs(s = sum(v), x = .data[[value_name]]),
  across = rlang::exprs(s = sum(v), across(g, toupper)),
  across_first = rlang::exprs(s = sum(v), across(g, first)),
  across_read = rlang::exprs(across(v, ~ paste0(g, .x))),
  across_reduced = rlang::exprs(across(v, ~ paste0(first(g), sum(.x)))),
  across_dots = rlang::exprs(across(v, paste0, g)),
  across_dots_reduced = rlang::exprs(
    across(v, function(x, k) paste0(first(k), sum(x)), g)
  ),
  across_dots_string = rlang::exprs(across(v, "max", g)),
  across_dots_literal = rlang::exprs(across(v, 1L, g)),
  across_paren_reduced = rlang::exprs(
    across(v, (~ paste0(first(g), sum(.x))))
  ),
  across_paren_entry_max = rlang::exprs(across(v, list(p = (~ max(g))))),
  across_paren_entry_read = rlang::exprs(
    across(v, list(p = (~ paste0(g, .x))))
  ),
  across_paren_list_read = rlang::exprs(
    across(v, (list(p = ~ paste0(g, .x))))
  ),
  get = rlang::exprs(s = sum(v), x = paste0(get("g"), "!")),
  eval_name = rlang::exprs(s = sum(v), x = paste0(eval(as.name("g")), "!")),
  sd = rlang::exprs(s = sum(v), x = paste0(.SD$g, "!")),
  unnamed = rlang::exprs(s = sum(v), paste0(g, "!")),
  grouping_bit = rlang::exprs(s = sum(v), b = grouping_bit(g))
)
for (input in names(dt_inputs)) {
  for (grouping in names(dt_groupings)) {
    for (summary in names(dt_summaries)) {
      for (sort in c("none", "first")) {
        # A grouped input fixes `g`, which `.by` and `.grouping` cannot name.
        if ((input == "grouped") != startsWith(grouping, "group")) {
          next
        }
        local({
          make <- dt_inputs[[input]]
          args <- dt_groupings[[grouping]]
          dots <- dt_summaries[[summary]]
          sort_arg <- sort
          name <- paste("dtplyr", input, grouping, summary,
                        sort, sep = ":")
          probes[[name]] <<- function() {
            call <- rlang::call2(
              quote(marginplyr::summarize_with_margins),
              make(d), !!!dots, !!!args, .sort = sort_arg
            )
            sorted(eval(call))
          }
        })
      }
    }
  }
}
# Every `.fns` form dtplyr's `across()` tells apart, and a parenthesized name,
# alone, in `list()` and in `c()`, given a held key or a constant through `...`,
# for an expanding and a reducing function.
fns_forms <- function(fn) {
  name <- rlang::sym(fn)
  list(
    name = name,
    string = fn,
    lambda = rlang::expr(~ (!!name)(.x, ..1)),
    literal = rlang::expr(function(x, y) (!!name)(x, y)),
    namespaced = rlang::call2("::", quote(base), name),
    object = get(fn, envir = baseenv()),
    parenthesized = rlang::call2("(", name)
  )
}
for (fn in c("paste0", "max")) {
  forms <- fns_forms(fn)
  for (form in names(forms)) {
    for (container in c("bare", "list", "c")) {
      fns <- switch(container,
        bare = forms[[form]],
        list = rlang::call2("list", p = forms[[form]]),
        c = rlang::call2("c", p = forms[[form]])
      )
      for (extra in c("key", "constant")) {
        arg <- if (extra == "key") quote(g) else "!"
        dots <- list(rlang::call2("across", quote(v), fns, arg))
        for (input in c("plain", "grouped")) {
          for (grouping in names(dt_groupings)) {
            if ((input == "grouped") != startsWith(grouping, "group")) {
              next
            }
            local({
              make <- dt_inputs[[input]]
              args <- dt_groupings[[grouping]]
              call_dots <- dots
              name <- paste("dtplyr", input, grouping,
                            paste("fns", fn, form, container, extra, sep = "_"),
                            "none", sep = ":")
              probes[[name]] <<- function() {
                call <- rlang::call2(
                  quote(marginplyr::summarize_with_margins),
                  make(d), !!!call_dots, !!!args
                )
                sorted(eval(call))
              }
            })
          }
        }
      }
    }
  }
}
for (summary in c("paste", "nchar", "pronoun", "first")) {
  local({
    dots <- dt_summaries[[summary]]
    probes[[paste("dtplyr:single", summary, sep = ":")]] <<- function() {
      sorted(marginplyr::summarize_with_margins(
        dtplyr::lazy_dt(d_single), !!!dots, .by = g,
        .grouping = rollup(h)
      ))
    }
  })
}

# Arrow -------------------------------------------------------------------

a <- data.frame(
  k = c(1L, 2L, 1L, 2L, 3L), g = c("a", "b", "a", "b", "b"),
  v = c(1L, 2L, 4L, 8L, 16L)
)
dataset_dir <- tempfile("key-read-ds")
dir.create(dataset_dir)
arrow::write_parquet(a, file.path(dataset_dir, "part.parquet"))
arrow_inputs <- list(
  Table = function() arrow::arrow_table(a),
  RecordBatch = function() arrow::record_batch(a),
  query = function() filter(arrow::arrow_table(a), v > 0L),
  Dataset = function() arrow::open_dataset(dataset_dir)
)
arrow_groupings <- list(
  by = list(.by = quote(k)),
  by_rollup = list(.by = quote(k), .grouping = quote(rollup(g))),
  rollup = list(.grouping = quote(rollup(k, g)), .margin_label = NULL),
  cube = list(.grouping = quote(cube(k, g)), .margin_label = NULL)
)
nm <- "k"
other <- "v"
arrow_summaries <- list(
  bare = rlang::exprs(s = sum(v), x = k - 1L),
  dollar = rlang::exprs(s = sum(v), x = .data$k - 1L),
  index = rlang::exprs(s = sum(v), x = .data[["k"]]),
  index_minus = rlang::exprs(s = sum(v), x = .data[["k"]] - 1L),
  index_var = rlang::exprs(s = sum(v), x = .data[[nm]] - 1L),
  index_cast = rlang::exprs(s = sum(v), x = as.numeric(.data[["k"]])),
  index_ifelse = rlang::exprs(
    s = sum(v), x = ifelse(.data[["k"]] > 1L, 1L, 0L)
  ),
  index_plus_sum = rlang::exprs(s = sum(v) + .data[["k"]]),
  inside = rlang::exprs(s = sum(v), x = sum(.data[["k"]])),
  inside_var = rlang::exprs(s = sum(v), x = max(.data[[nm]])),
  inside_bare = rlang::exprs(s = sum(v), x = max(k)),
  other_index = rlang::exprs(s = sum(v), x = sum(.data[["v"]])),
  other_index_var = rlang::exprs(s = sum(v), x = .data[[other]]),
  dollar_string = rlang::exprs(s = sum(v), x = .data$"k" - 1L),
  index_exact = rlang::exprs(s = sum(v), x = .data[["k", exact = TRUE]] - 1L),
  paren_index = rlang::exprs(s = sum(v), x = (.data)[["k"]] - 1L),
  paren_dollar = rlang::exprs(s = sum(v), x = (.data)$"k" - 1L),
  exact_first = rlang::exprs(s = sum(v), x = .data[[exact = TRUE, "k"]] - 1L),
  get_element = rlang::exprs(s = sum(v), x = getElement(.data, "k") - 1L),
  called = rlang::exprs(s = sum(v), x = (function(d) d[["k"]])(.data) - 1L)
)
for (input in names(arrow_inputs)) {
  for (grouping in names(arrow_groupings)) {
    for (summary in names(arrow_summaries)) {
      local({
        make <- arrow_inputs[[input]]
        args <- arrow_groupings[[grouping]]
        dots <- arrow_summaries[[summary]]
        name <- paste("arrow", input, grouping, summary, sep = ":")
        probes[[name]] <<- function() {
          call <- rlang::call2(
            quote(marginplyr::summarize_with_margins),
            make(), !!!dots, !!!args
          )
          sorted(eval(call))
        }
      })
    }
  }
}
