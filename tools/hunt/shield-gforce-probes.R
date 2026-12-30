# Probes for `regression-sweep.R` (#2220): a nested operation that is a whole
# summary, beside what decides whether data.table's GForce check reads it.
suppressMessages(library(dplyr))
`%!>%` <- magrittr::`%!>%`

df <- data.frame(
  g = c("a", "a", "b", "b"), h = c("p", "q", "p", "p"), v = c(1, 2, 3, 4)
)
other <- data.frame(v = c(9, 8, 7), k = 1:3)
apart <- data.frame(q = c(9, 8, 7), r = 1:3)

shapes <- list(
  summarise_named = quote(pull(summarise(other, z = max(v)), z)),
  filter_named = quote(pull(filter(other, v > 8), v)),
  filter_qualified = quote(dplyr::pull(dplyr::filter(other, v > 8), v)),
  filter_position = quote(pull(filter(other, v > 8), 1)),
  filter_unnamed = quote(pull(filter(other, v > 8))),
  filter_name = quote(pull(filter(other, v > 8), v, name = k)),
  parenthesized = quote((pull(filter(other, v > 8), v))),
  # Probes intentionally exercise `%>%` and `%!>%` alongside `|>`.
  # nolint start: pipe_consistency_linter.
  magrittr = quote(other %>% filter(v > 8) %>% pull(v)),
  eager = quote(other %!>% filter(v > 8) %!>% pull(v)),
  # nolint end
  native_pipe = quote(other |> filter(v > 8) |> pull(v)),
  group_split = quote(group_split(other, v)[1]),
  group_split_whole = quote(group_split(filter(other, v > 8), v)),
  outer_column = quote(pull(filter(other, v > max(.env$limit)), v)),
  no_shared_name = quote(pull(filter(apart, q > 8), q)),
  inside_call = quote(sum(pull(filter(other, v > 8), v))),
  dollar = quote(filter(other, v > 8)$v),
  in_list = quote(list(pull(filter(other, v > 8), v))),
  from_sd = quote(pull(filter(.SD, v == max(v)), v)),
  from_dot = quote(pull(filter(., v == max(v)), v)),
  from_pick = quote(pull(filter(pick(v), v == max(v)), v)),
  # The caller's variable, which the shield carries where the call is written
  # in a function.
  caller_value = quote(pull(filter(other, v > limit), v)),
  caller_position = quote(pull(filter(other, v > limit), all_of(column))),
  lambda = quote(apply_limit(function(x) pull(filter(other, v > x), v)))
)
apply_limit <- function(f) f(limit)
# A summary is written in a layout, so these are variables of its environment.
limit <- 8
column <- "v"

# Each layout puts the shape at a place the check reaches or stops before.
layouts <- list(
  alone = function(data, e, ...) summarize_with_margins(data, w = !!e, ...),
  before_sum = function(data, e, ...) {
    summarize_with_margins(data, w = !!e, s = sum(v), ...)
  },
  after_sum = function(data, e, ...) {
    summarize_with_margins(data, s = sum(v), w = !!e, ...)
  },
  after_other = function(data, e, ...) {
    summarize_with_margins(data, s = sum(v + 1), w = !!e, ...)
  },
  quosure = function(data, e, ...) {
    q <- rlang::new_quosure(e, rlang::caller_env())
    summarize_with_margins(data, w = !!q, s = sum(v), ...)
  },
  share_source = function(data, e, ...) {
    summarize_with_margins(data, w = !!e, p = share_of_total(w), ...)
  },
  beside_share = function(data, e, ...) {
    summarize_with_margins(
      data, w = !!e, s = sum(v), p = share_of_total(s), ...
    )
  },
  across_lambda = function(data, e, ...) {
    f <- rlang::new_formula(NULL, e, env = rlang::caller_env())
    summarize_with_margins(data, across(v, !!f), ...)
  }
)
grids <- list(
  by = rlang::exprs(.by = g),
  rollup = rlang::exprs(.grouping = rollup(g, h)),
  union = rlang::exprs(.grouping = rollup(g, h), .margin_label = "All")
)
inputs <- list(
  dtplyr = function() dtplyr::lazy_dt(df),
  local = function() df
)
settled <- function(x) {
  x <- as.data.frame(collect(x))
  dims <- intersect(c("g", "h"), names(x))
  x <- x[do.call(order, lapply(x[dims], as.character)), , drop = FALSE]
  rownames(x) <- NULL
  x
}

probes <- list()
for (input in names(inputs)) for (grid in names(grids)) {
  for (layout in names(layouts)) for (shape in names(shapes)) {
    local({
      i <- inputs[[input]]
      a <- grids[[grid]]
      l <- layouts[[layout]]
      e <- shapes[[shape]]
      probes[[paste(input, grid, layout, shape, sep = ":")]] <<-
        function() settled(rlang::inject(l(i(), e, !!!a)))
    })
  }
}
