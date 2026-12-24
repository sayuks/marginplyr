# Probes for `regression-sweep.R`: `group_by_prepare()`, `distinct_prepare()`,
# `tidyr::unnest()` and `tidyr::unnest_legacy()` written inside a summary, in
# bare, qualified, `%>%`, `%!>%` and `|>` spellings (#1965). DuckDB values are
# sorted, because row order is not guaranteed.
suppressMessages({
  library(dplyr)
  library(tidyr)
})
`%!>%` <- magrittr::`%!>%`

d <- tibble::tibble(g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4))
nested_g <- tibble::tibble(g = c("x", "y", "z"), aa = 1:3)
nl <- tibble::tibble(g = c("x", "y"), l = list(1:2, 3L))
nt <- tibble::tibble(k = c("x", "y"), total = list(1:2, 3L))

margins <- function(...) {
  # `g` and `h` are NSE column names evaluated by `summarize_with_margins()`.
  # nolint next: object_usage_linter.
  as.data.frame(summarize_with_margins(d, ..., .grouping = rollup(g, h)))
}

shapes <- list(
  unnest_legacy = quote(sum(tidyr::unnest_legacy(
    nested_g, k = as.integer(if_any(everything(), ~ .x == "x"))
  )$k)),
  unnest_legacy_bare = quote(sum(unnest_legacy(
    nested_g, k = as.integer(if_any(everything(), ~ .x == "x"))
  )$k)),
  # Probes intentionally exercise `%>%` and `%!>%` alongside `|>`.
  # nolint start: pipe_consistency_linter.
  unnest_legacy_magrittr = quote(sum((nested_g %>% tidyr::unnest_legacy(
    k = as.integer(if_any(everything(), ~ .x == "x"))
  ))$k)),
  unnest_legacy_eager = quote(sum((nested_g %!>% tidyr::unnest_legacy(
    k = as.integer(if_any(everything(), ~ .x == "x"))
  ))$k)),
  unnest_legacy_native = quote(sum((nested_g |> tidyr::unnest_legacy(
    k = as.integer(if_any(everything(), ~ .x == "x"))
  ))$k)),
  group_by_prepare = quote(sum(dplyr::group_by_prepare(
    nested_g, k = if_any(everything(), ~ .x == "x")
  )$data$k)),
  group_by_prepare_bare = quote(sum(group_by_prepare(
    nested_g, k = if_any(everything(), ~ .x == "x")
  )$data$k)),
  group_by_prepare_magrittr = quote(sum((nested_g %>% group_by_prepare(
    k = if_any(everything(), ~ .x == "x")
  ))$data$k)),
  unnest = quote(sum(tidyr::unnest(
    nl, l, k = as.integer(if_any(where(is.character), ~ .x == "x"))
  )$k)),
  unnest_bare = quote(sum(unnest(
    nl, l, k = as.integer(if_any(where(is.character), ~ .x == "x"))
  )$k)),
  unnest_magrittr = quote(sum((nl %>% tidyr::unnest(
    l, k = as.integer(if_any(where(is.character), ~ .x == "x"))
  ))$k)),
  unnest_eager = quote(sum((nl %!>% tidyr::unnest(
    l, k = as.integer(if_any(where(is.character), ~ .x == "x"))
  ))$k)),
  distinct_prepare = quote(sum(dplyr::distinct_prepare(
    nested_g, vars = rlang::quos(k = if_any(everything(), ~ .x == "x")),
    caller_env = globalenv()
  )$data$k)),
  distinct_prepare_bare = quote(sum(distinct_prepare(
    nested_g, vars = rlang::quos(k = if_any(everything(), ~ .x == "x")),
    caller_env = globalenv()
  )$data$k)),
  distinct_prepare_magrittr = quote(sum((nested_g %>% distinct_prepare(
    vars = rlang::quos(k = if_any(everything(), ~ .x == "x")),
    caller_env = globalenv()
  ))$data$k)),
  # nolint end
  unnest_legacy_group_id = quote(sum(tidyr::unnest_legacy(
    nested_g, k = cur_group_id()
  )$k)),
  group_by_prepare_group_id = quote(sum(group_by_prepare(
    nested_g, k = cur_group_id()
  )$data$k)),
  unnest_group_id = quote(sum(tidyr::unnest(nl, l, k = cur_group_id())$k)),
  distinct_prepare_group_id = quote(sum(distinct_prepare(
    nested_g, vars = rlang::quos(k = cur_group_id()), caller_env = globalenv()
  )$data$k)),
  unnest_legacy_pick = quote(sum(tidyr::unnest_legacy(
    nested_g, k = nrow(pick(everything()))
  )$k)),
  unnest_legacy_grouping_id = quote(sum(tidyr::unnest_legacy(
    nested_g, k = grouping_id()
  )$k)),
  group_by_prepare_grouping_id = quote(sum(group_by_prepare(
    nested_g, k = grouping_id()
  )$data$k)),
  distinct_prepare_grouping_id = quote(sum(distinct_prepare(
    nested_g, vars = rlang::quos(k = grouping_id()), caller_env = globalenv()
  )$data$k)),
  unnest_grouping_id = quote(sum(tidyr::unnest(nl, l, k = grouping_id())$k)),
  unnest_outer_column = quote(sum(tidyr::unnest(nl, l, k = max(v))$k)),
  unnest_legacy_outer_column = quote(sum(tidyr::unnest_legacy(
    nested_g, k = aa * max(v)
  )$k)),
  unnest_cols = quote(nrow(tidyr::unnest(nt, cols = total))),
  unnest_cols_across = quote(nrow(tidyr::unnest(
    nl, cols = across(where(is.list))
  ))),
  unnest_input_only = quote(nrow(tidyr::unnest_legacy(nested_g))),
  group_keys_dots = quote(nrow(group_keys(nested_g, g))),
  group_indices_dots = quote(sum(group_indices(nested_g, g)))
)

probes <- lapply(shapes, function(shape) {
  force(shape)
  function() margins(n = !!shape)
})

sources <- list(
  share_own_column = quote(nrow(tidyr::unnest(nt, cols = total))),
  share_alias_unnest_legacy = quote(sum(tidyr::unnest_legacy(
    nested_g, k = aa * total
  )$k)),
  share_alias_group_by_prepare = quote(sum(group_by_prepare(
    nested_g, k = aa * total
  )$data$k)),
  share_alias_distinct_prepare = quote(sum(distinct_prepare(
    nested_g, vars = rlang::quos(k = aa * total), caller_env = environment()
  )$data$k))
)
probes <- c(probes, lapply(sources, function(source) {
  force(source)
  function() margins(total = sum(v), x = !!source, p = share_of_total(x))
}))

# A caller's own function under a registered bare name.
caller_unnest <- function(source, with_share) {
  force(source)
  function() {
    # Looked up via `!!source` NSE inside `margins()`.
    # nolint next: object_usage_linter.
    unnest <- function(x, y) sum(x, y)
    if (!with_share) {
      return(margins(n = !!source))
    }
    # `v` is an NSE column name evaluated by `margins()`.
    # nolint next: object_usage_linter.
    margins(total = sum(v), n = !!source, p = share_of_total(n))
  }
}
probes$caller_unnest <- caller_unnest(quote(unnest(v, 1)), FALSE)
probes$caller_unnest_grouping_id <-
  caller_unnest(quote(unnest(v, grouping_id())), FALSE)
probes$caller_unnest_share_alias <-
  caller_unnest(quote(unnest(v, total)), TRUE)

# A summary that binds a value with an empty argument through rlang (#2158).
m <- matrix(1:4, 2)
bound <- rlang::env()
bindings <- list(
  env_bind = quote({
    rlang::env_bind(bound, y = m[, 1])
    sum(v)
  }),
  env_poke = quote({
    rlang::env_poke(bound, "y", m[, 1])
    sum(v)
  }),
  switch_arm = quote({
    rlang::env_bind(bound, y = switch("a", a = , b = 1))
    sum(v)
  }),
  trailing_comma = quote({
    # jarl-ignore missing_argument: The empty argument is the case.
    rlang::env_bind(bound, y = 1, )
    sum(v)
  }),
  with_bindings = quote(rlang::with_bindings(sum(v), y = m[, 1], .env = bound)),
  local_bindings = quote({
    rlang::local_bindings(y = m[, 1], .env = bound)
    sum(v)
  }),
  no_empty_argument = quote({
    rlang::env_bind(bound, y = m[1, 1])
    sum(v)
  }),
  base_assign = quote({
    assign("y", m[, 1], envir = bound)
    sum(v)
  })
)
for (name in names(bindings)) {
  probes[[paste0("binding_", name)]] <- local({
    binding <- bindings[[name]]
    function() margins(n = !!binding)
  })
  probes[[paste0("binding_", name, "_share")]] <- local({
    binding <- bindings[[name]]
    function() margins(n = !!binding, p = share_of_total(n))
  })
}

con <- DBI::dbConnect(duckdb::duckdb())
DBI::dbWriteTable(con, "d", as.data.frame(d))
lazy_d <- tbl(con, "d")
duck <- function(expr) {
  force(expr)
  function() {
    sort(collect(summarize_with_margins(
      # `g` is an NSE column name evaluated by `summarize_with_margins()`.
      # nolint next: object_usage_linter.
      lazy_d, n = !!expr, .grouping = rollup(g)
    ))$n)
  }
}
probes$duckdb_unnest_option <- duck(quote(
  sum(v) + unnest(list_value(list_value(10, 20)), sql("recursive := true"))
))
probes$duckdb_unnest_max_depth <- duck(quote(
  max(v) + unnest(list_value(10, 20), sql("max_depth := 1"))
))
probes$duckdb_unnest_whole_sql <- duck(quote(
  sum(v) + sql("unnest([[10, 20]], recursive := true)")
))
probes$duckdb_unnest_one_argument <- duck(quote(
  sum(v) + unnest(list_value(10, 20))
))
