# Probes for `regression-sweep.R`: the arguments `dplyr::with_groups()` and
# `dplyr::group_modify()` pass on to `.f`, nested in a Margin summary, beside
# the verbs and functions that forward dots otherwise (#1984).
#
# A `native` probe is plain dplyr's `summarise(.by = )` of the same
# expression, the reference the marginplyr probe is read against; it is the
# same on both builds. `S` in a call is replaced by the shape.
suppressMessages({
  library(dplyr)
  library(magrittr)
})

d <- tibble(g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4))
nested_g <- tibble(g = c("x", "y", "z"), aa = c(1L, 1L, 2L))
my_mutate <- function(df, ...) mutate(df, ...)

inputs <- list(tbl = d, df = as.data.frame(d))
groupings <- list(g = "g", gh = c("g", "h"))

shapes <- list(
  if_any = quote(if_any(where(is.character), ~ .x == "x")),
  if_all = quote(if_all(where(is.character), ~ .x == "x")),
  across = quote(ncol(across(everything()))),
  across_numeric = quote(ncol(across(where(is.numeric)))),
  c_across = quote(length(c_across(everything()))),
  qualified_if_any = quote(dplyr::if_any(where(is.character), ~ .x == "x")),
  pick = quote(ncol(pick(where(is.character)))),
  cur_group_id = quote(cur_group_id()),
  grouping_bit = quote(marginplyr::grouping_bit(g)),
  outer_column = quote(h[[1L]]),
  n = quote(n()),
  nested_filter = quote(
    nrow(filter(nested_g, if_any(where(is.character), ~ .x == "x")))
  ),
  quoted = quote(length(quote(if_any(everything()))))
)

calls <- list(
  with_qualified = quote(dplyr::with_groups(nested_g, aa, mutate, k = S)),
  with_bare = quote(with_groups(nested_g, aa, mutate, k = S)),
  with_named_f = quote(with_groups(.f = mutate, nested_g, aa, k = S)),
  with_null_groups = quote(with_groups(nested_g, NULL, mutate, k = S)),
  with_parens = quote((dplyr::with_groups)(nested_g, aa, mutate, k = S)),
  # Probes intentionally exercise magrittr pipes alongside `|>`.
  # nolint start: pipe_consistency_linter.
  with_magrittr = quote(nested_g %>% with_groups(aa, mutate, k = S)),
  with_eager = quote(nested_g %!>% with_groups(aa, mutate, k = S)),
  with_tee = quote(nested_g %T>% with_groups(aa, mutate, k = S)),
  with_assign = quote({
    ng <- nested_g
    ng %<>% with_groups(aa, mutate, k = S)
    ng
  }),
  # nolint end
  with_native = quote(nested_g |> with_groups(aa, mutate, k = S)),
  with_summarise = quote(with_groups(nested_g, aa, summarise, k = sum(S))),
  with_lambda = quote(
    with_groups(nested_g, aa, function(df) mutate(df, k = S))
  ),
  with_formula = quote(with_groups(nested_g, aa, ~ mutate(.x, k = S))),
  with_forwarding = quote(
    with_groups(nested_g, aa, function(df, ...) mutate(df, ...), k = S)
  ),
  with_wrapper = quote(with_groups(nested_g, aa, my_mutate, k = S)),
  modify_grouped = quote(group_modify(
    group_by(nested_g, aa), function(x, y, ...) mutate(x, ...), k = S
  )),
  modify_ungrouped = quote(group_modify(
    nested_g, function(x, y, ...) mutate(x, ...), k = S
  )),
  modify_piped = quote(
    # Probes intentionally exercise `%>%` alongside `|>`.
    # nolint next: pipe_consistency_linter.
    group_by(nested_g, aa) %>%
      group_modify(function(x, y, ...) mutate(x, ...), k = S)
  ),
  modify_keep = quote(group_modify(
    group_by(nested_g, aa), function(x, y, ...) mutate(x, ...), k = S,
    .keep = TRUE
  )),
  modify_formula = quote(group_modify(
    group_by(nested_g, aa), ~ mutate(.x, k = S)
  )),
  map = quote(bind_rows(group_map(
    group_by(nested_g, aa), function(x, y, ...) mutate(x, ...), k = S
  ))),
  walk = quote(group_walk(
    group_by(nested_g, aa), function(x, y, ...) mutate(x, ...), k = S
  )),
  lapply = quote(bind_rows(lapply(list(nested_g), mutate, k = S))),
  purrr = quote(bind_rows(purrr::map(list(nested_g), mutate, k = S))),
  do_call = quote(do.call(mutate, list(nested_g, k = quote(S))))
)

fill <- function(call, shape) {
  do.call(substitute, list(call, list(S = shape)))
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
native_value <- function(expr, by, data = d) {
  eval(rlang::expr(
    summarise(!!data, n = !!expr,
              .by = !!rlang::call2("c", !!!rlang::syms(by)))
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
add <- function(name, expr, grouping_names = names(groupings),
                input_names = names(inputs)) {
  for (grouping in grouping_names) {
    by <- groupings[[grouping]]
    for (input in input_names) {
      probe_store$probes[[paste(name, grouping, input, sep = ":")]] <-
        probe_of(margin_value, expr, by, inputs[[input]])
      probe_store$probes[[paste("native", name, grouping, input, sep = ":")]] <-
        probe_of(native_value, expr, by, inputs[[input]])
    }
  }
}

# The column `k` the call returns, summed over the nested rows.
for (form in names(calls)) {
  for (shape in names(shapes)) {
    call <- fill(calls[[form]], shapes[[shape]])
    add(paste(form, shape, sep = ":"),
        rlang::expr(sum(as.numeric((!!call)$k))), input_names = "tbl")
  }
}
# The same shapes on a data frame input, over the plain forms.
for (form in c("with_qualified", "modify_grouped")) {
  for (shape in names(shapes)) {
    call <- fill(calls[[form]], shapes[[shape]])
    add(paste(form, shape, sep = ":"),
        rlang::expr(sum(as.numeric((!!call)$k))), input_names = "df")
  }
}

add("with_filter", quote(nrow(with_groups(
  nested_g, aa, filter, if_any(where(is.character), ~ .x == "x")
))))
add("head:with", quote(sum(with_groups(
  nested_g, aa, head, n = sum(if_any(where(is.numeric), ~ .x > 1))
)$aa)))
add("head:modify", quote(nrow(group_modify(
  group_by(nested_g, aa), function(x, y, n) head(x, n),
  n = sum(if_any(where(is.numeric), ~ .x > 1))
))))
add("head:rows", quote(nrow(with_groups(
  nested_g, aa, head, n = sum(if_any(where(is.numeric), ~ .x > 1))
))))

# A selection in `.data`, in `.groups`, and in `.f`.
add("data:mutate", quote(sum(with_groups(
  mutate(nested_g, k = if_any(where(is.character), ~ .x == "x")),
  aa, mutate, j = k
)$j)))
add("data:selection", quote(sum(with_groups(
  tibble(k = if_any(where(is.numeric), ~ .x > 1)), NULL, mutate, j = 1
)$j)))
add("groups:where", quote(sum(with_groups(
  nested_g, where(is.numeric), mutate, k = n()
)$k)))
add("f:inline", quote(sum(with_groups(
  nested_g, aa,
  function(df) mutate(df, k = if_all(where(is.character), ~ .x == "x"))
)$k)))

# The rewrites the refusal names.
add("rewrite:lambda", quote(sum(with_groups(nested_g, aa, function(df) {
  mutate(df, k = if_any(where(is.character), ~ .x == "x"))
})$k)))
add("rewrite:modify", quote(sum(group_modify(
  group_by(nested_g, aa),
  ~ mutate(.x, k = if_any(where(is.character), ~ .x == "x"))
)$k)))
add("rewrite:local", quote({
  s <- sum(if_any(where(is.numeric), ~ .x > 1))
  nrow(with_groups(nested_g, aa, head, n = s))
}))

# `v`, `x`, `aa`, and `g` are NSE column names evaluated by marginplyr/dplyr.
# nolint start: object_usage_linter.
probe_store$probes[["share:source"]] <- function() {
  as.data.frame(marginplyr::summarize_with_margins(
    d,
    t = sum(v),
    x = sum(v) + nrow(with_groups(tibble(t = 1:2), t, head)),
    p = marginplyr::share_of_total(x),
    .grouping = marginplyr::rollup(g)
  ))
}
probe_store$probes[["share:call_source"]] <- function() {
  as.data.frame(marginplyr::summarize_with_margins(
    d,
    t = nrow(with_groups(nested_g, aa, head, n = 2L)),
    p = marginplyr::share_of_total(t),
    .grouping = marginplyr::rollup(g)
  ))
}
probe_store$probes[["share:alias"]] <- function() {
  as.data.frame(marginplyr::summarize_with_margins(
    d,
    aa = sum(v),
    x = sum(with_groups(nested_g, NULL, mutate, k = aa)$k),
    p = marginplyr::share_of_total(aa),
    .grouping = marginplyr::rollup(g)
  ))
}
# nolint end

# `call` with `value` as its last argument.
replace_last <- function(call, value) {
  call[[length(call)]] <- value
  call
}

# A caller's own function of either name, and its local-binding rewrite.
local({
  selection <- quote(if_any(where(is.numeric), ~ .x > 1))
  for (name in c("with_groups", "group_modify")) {
    symbol <- rlang::sym(name)
    dots <- if (name == "with_groups") {
      rlang::expr((!!symbol)(v, 1, 2, !!selection))
    } else {
      rlang::expr((!!symbol)(v, 1, !!selection))
    }
    define <- if (name == "with_groups") {
      quote(function(x, y, z, ...) x + y + z + sum(...))
    } else {
      quote(function(x, y, ...) x + y + sum(...))
    }
    add(paste("caller", name, "dots", sep = ":"), rlang::expr({
      !!symbol <- !!define
      sum(!!dots)
    }))
    add(paste("caller", name, "rewrite", sep = ":"), rlang::expr({
      !!symbol <- !!define
      s <- !!selection
      sum(!!replace_last(dots, quote(s)))
    }))
  }
  add("caller:with_groups:f_position", rlang::expr({
    with_groups <- function(x, y, z) x + y + sum(z)
    sum(with_groups(v, 1, !!selection))
  }))
  add("caller:group_modify:f_position", rlang::expr({
    group_modify <- function(x, y) x + sum(y)
    sum(group_modify(v, !!selection))
  }))
})

lazy_d <- d[c("g", "v")]
lazy <- list(
  dtplyr = function() dtplyr::lazy_dt(lazy_d),
  duckdb = function() {
    con <- DBI::dbConnect(duckdb::duckdb())
    DBI::dbWriteTable(con, "d", lazy_d)
    tbl(con, "d")
  },
  arrow = function() arrow::arrow_table(lazy_d)
)
lazy_shapes <- list(
  issue = quote(sum(with_groups(
    nested_g, aa, mutate, k = if_any(where(is.character), ~ .x == "x")
  )$k)),
  lambda = quote(sum(with_groups(nested_g, aa, function(df) {
    mutate(df, k = if_any(where(is.character), ~ .x == "x"))
  })$k)),
  local = quote({
    s <- sum(if_any(where(is.numeric), ~ .x > 1))
    nrow(with_groups(nested_g, aa, head, n = s))
  })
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
