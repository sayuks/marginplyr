# Probes for `regression-sweep.R`: `tidyr::expand()`, `complete()` and their
# underscored forms nested in a Margin summary, over a nested frame that is
# grouped or not (#1967, #1987).
#
# A `native` probe is plain dplyr's `summarise(.by = )` of the same
# expression, the reference the marginplyr probe is read against; it is the
# same on both builds. `S` in a call is replaced by the shape.
suppressMessages({
  library(dplyr)
  library(tidyr)
  library(magrittr)
})

d <- tibble(g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4))
nested_g <- tibble(g = c("x", "y", "z"), aa = c(1L, 1L, 2L))
# Its column is named so that no name of the Margin summary collides with it.
nested_r <- tibble(gg = c("x", "y", "z"), aa = c(1L, 1L, 2L))

inputs <- list(
  ungrouped = quote(nested_g),
  grouped = quote(group_by(nested_g, aa)),
  ungrouped_renamed = quote(nested_r),
  grouped_renamed = quote(group_by(nested_r, aa))
)
groupings <- list(g = "g", gh = c("g", "h"))

shapes <- list(
  if_any = quote(if_any(where(is.character), ~ .x == "x")),
  if_all = quote(if_all(where(is.character), ~ .x == "x")),
  across = quote(ncol(across(everything()))),
  across_numeric = quote(ncol(across(where(is.numeric)))),
  qualified_if_any = quote(dplyr::if_any(where(is.character), ~ .x == "x")),
  pick = quote(ncol(pick(everything()))),
  c_across = quote(length(c_across(everything()))),
  c_across_numeric = quote(sum(c_across(where(is.numeric)))),
  c_across_paste = quote(nchar(paste(c_across(everything()), collapse = "+"))),
  cur_group_id = quote(cur_group_id()),
  outer_column = quote(h[[1L]]),
  n = quote(n()),
  outer_sum = quote(sum(v)),
  nested_filter = quote(
    nrow(filter(nested_g, if_any(where(is.character), ~ .x == "x")))
  ),
  quoted = quote(length(quote(if_any(everything()))))
)

calls <- list(
  expand = list(
    qualified = quote(tidyr::expand(I, k = S)),
    bare = quote(expand(I, k = S)),
    # Probes intentionally exercise `%>%` and `%!>%` alongside `|>`.
    # nolint start: pipe_consistency_linter.
    magrittr = quote(I %>% tidyr::expand(k = S)),
    eager = quote(I %!>% expand(k = S)),
    # nolint end
    native_pipe = quote(I |> tidyr::expand(k = S)),
    named_input = quote(tidyr::expand(k = S, data = I))
  ),
  complete = list(
    qualified = quote(tidyr::complete(I, k = S)),
    bare = quote(complete(I, k = S)),
    # Probes intentionally exercise `%>%` alongside `|>`.
    # nolint next: pipe_consistency_linter.
    magrittr = quote(I %>% tidyr::complete(k = S)),
    native_pipe = quote(I |> tidyr::complete(k = S))
  ),
  expand_ = list(
    formula = quote(tidyr::expand_(I, list(k = ~ S)))
  ),
  complete_ = list(
    formula = quote(tidyr::complete_(I, list(k = ~ S)))
  )
)

fill <- function(call, input, shape) {
  do.call(substitute, list(call, list(I = input, S = shape)))
}

# The value of one summary of `expr` over `data`, by marginplyr or by dplyr.
# `expr` is evaluated from the environment this file is sourced into, where
# the fixtures are.
fixtures <- environment()
margin_value <- function(expr, by, data = d) {
  eval(rlang::expr(
    marginplyr::summarize_with_margins(
      !!data, n = !!expr,
      .grouping = marginplyr::rollup(!!!rlang::syms(by)), .sort = "last"
    )
  ), fixtures) |>
    collect() |>
    pull(n)
}
native_value <- function(expr, by) {
  eval(rlang::expr(
    summarise(d, n = !!expr, .by = !!rlang::call2("c", !!!rlang::syms(by)))
  ), fixtures)$n
}

# A probe evaluates its arguments when it runs, after the loops have moved on,
# so it holds its own forced copies.
probe_of <- function(run, ...) {
  force(run)
  args <- list(...)
  function() suppressWarnings(do.call(run, args, quote = TRUE))
}

probe_store <- new.env(parent = emptyenv())
probe_store$probes <- list()
add <- function(name, expr, grouping_names = names(groupings)) {
  for (grouping in grouping_names) {
    by <- groupings[[grouping]]
    probe_store$probes[[paste(name, grouping, sep = ":")]] <-
      probe_of(margin_value, expr, by)
    probe_store$probes[[paste("native", name, grouping, sep = ":")]] <-
      probe_of(native_value, expr, by)
  }
}

for (verb in names(calls)) {
  for (input in names(inputs)) {
    for (spelling in names(calls[[verb]])) {
      for (shape in names(shapes)) {
        call <- fill(
          calls[[verb]][[spelling]], inputs[[input]], shapes[[shape]]
        )
        add(paste(verb, input, spelling, shape, sep = ":"),
            rlang::expr(nrow(!!call)))
        if (identical(verb, "expand") && identical(spelling, "qualified")) {
          add(paste(verb, input, spelling, shape, "sum", sep = ":"),
              rlang::expr(sum(as.numeric((!!call)$k))))
        }
      }
    }
  }
}

# The issue's `complete()` shape.
add("issue:complete", quote(nrow(tidyr::complete(
  group_by(nested_g, aa),
  g = if_else(if_any(where(is.character), ~ .x == "y"), "w", g)
))))

# A selection in the input argument, and the rewrites the refusal names.
add("input:mutate", quote(nrow(tidyr::expand(
  mutate(group_by(nested_g, aa),
         k = if_any(where(is.character), ~ .x == "x")),
  k
))))
add("input:mutate_paste", quote(nrow(tidyr::expand(
  mutate(group_by(nested_g, aa),
         k = paste(g, if_any(where(is.character), ~ .x == "x"))),
  k
))))
# Probes intentionally exercise `%>%` and `%!>%` alongside `|>`.
# nolint start: pipe_consistency_linter.
piped_named_inputs <- list(
  magrittr = quote(tibble(z = 1) %>% tidyr::expand(data = I, g)),
  eager = quote(tibble(z = 1) %!>% tidyr::expand(data = I, g)),
  partial = quote(tibble(z = 1) %>% tidyr::expand(d = I, g))
)
# nolint end
for (input in names(inputs)) {
  selected <- rlang::expr(
    (!!inputs[[input]])[seq_len(sum(if_any(where(is.numeric), ~ .x > 1))), ]
  )
  for (spelling in names(piped_named_inputs)) {
    call <- fill(piped_named_inputs[[spelling]], selected, NULL)
    add(paste("piped_input", input, spelling, sep = ":"),
        rlang::expr(nrow(!!call)))
  }
}
add("rewrite:local", quote({
  s <- if_any(where(is.character), ~ .x == "x")
  nrow(tidyr::expand(nested_g, k = s))
}))
add("rewrite:c_across_mutate", quote(sum(tidyr::expand(
  mutate(group_by(nested_g, aa), k = length(c_across(everything()))),
  k
)$k)))
add("rewrite:c_across_local", quote({
  s <- sum(c_across(where(is.numeric)))
  sum(tidyr::expand(nested_g, k = s)$k)
}))
add("rewrite:complete", quote(nrow(tidyr::complete(
  mutate(group_by(nested_g, aa), g = if_else(
    if_any(where(is.character), ~ .x == "y"), "w", g
  )),
  g
))))

# `v`, `x`, `aa`, and `g` are NSE column names evaluated by marginplyr/tidyr.
# nolint start: object_usage_linter.
probe_store$probes[["share:source"]] <- function() {
  as.data.frame(marginplyr::summarize_with_margins(
    d,
    t = sum(v),
    x = sum(v) + nrow(tidyr::expand(tibble(t = 1:2), t)),
    p = marginplyr::share_of_total(x),
    .grouping = marginplyr::rollup(g)
  ))
}
probe_store$probes[["share:expand_source"]] <- function() {
  as.data.frame(marginplyr::summarize_with_margins(
    d,
    t = nrow(tidyr::expand(nested_g, aa)),
    p = marginplyr::share_of_total(t),
    .grouping = marginplyr::rollup(g)
  ))
}
# nolint end

# A caller's own function of either name.
local({
  for (name in c("expand", "complete")) {
    add(paste("caller", name, sep = ":"), rlang::expr({
      !!rlang::sym(name) <- function(x, ...) x + sum(...)
      sum(!!rlang::call2(name, quote(v),
                         quote(if_any(where(is.numeric), ~ .x > 1))))
    }))
    add(paste("caller", name, "rewrite", sep = ":"), rlang::expr({
      !!rlang::sym(name) <- function(x, ...) x + sum(...)
      s <- if_any(where(is.numeric), ~ .x > 1)
      sum(!!rlang::call2(name, quote(v), quote(s)))
    }))
  }
})

lazy <- list(
  dtplyr = function() dtplyr::lazy_dt(d),
  duckdb = function() {
    con <- DBI::dbConnect(duckdb::duckdb())
    DBI::dbWriteTable(con, "d", d)
    tbl(con, "d")
  },
  arrow = function() arrow::arrow_table(d)
)
lazy_shapes <- list(
  grouped = quote(nrow(tidyr::expand(
    group_by(nested_g, aa), k = if_any(where(is.character), ~ .x == "x")
  ))),
  ungrouped = quote(nrow(tidyr::expand(
    nested_g, k = if_any(where(is.character), ~ .x == "x")
  ))),
  input_mutate = quote(nrow(tidyr::expand(
    mutate(group_by(nested_g, aa),
           k = if_any(where(is.character), ~ .x == "x")),
    k
  )))
)
for (backend in names(lazy)) {
  for (shape in names(lazy_shapes)) {
    local({
      make <- lazy[[backend]]
      expr <- lazy_shapes[[shape]]
      probe_store$probes[[paste("lazy", backend, shape, sep = ":")]] <-
        function() {
          margin_value(expr, "g", data = make())
        }
    })
  }
}
probes <- probe_store$probes
