# Probes for `regression-sweep.R`: a summary, a share or a grouping argument
# with a quosure injected at each of its parts (#2200). A `signal` probe runs
# under `lifecycle_verbosity = "error"`, its `quiet` twin under `"quiet"`, and
# its `native` twin is dplyr's own verb under `"error"`: the backend's
# translation reads some quosures in the same way.
suppressMessages(library(dplyr))
Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0")
`%$%` <- magrittr::`%$%` # nolint: object_name_linter.

home <- environment()
d <- data.frame(
  g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4), i = c(5L, 3L, 1L)
)
special <- stats::setNames(d, c("g", "h", "v", ".BY"))
other <- data.frame(v = 1:4)
nm <- "g"
second <- function(x, k) max(k)

connections <- new.env()
connected <- function(name, driver) {
  if (is.null(connections[[name]])) {
    con <- DBI::dbConnect(driver())
    DBI::dbWriteTable(con, "d", d)
    connections[[name]] <- con
  }
  tbl(connections[[name]], "d")
}
inputs <- list(
  dtplyr = function() dtplyr::lazy_dt(d),
  special = function() dtplyr::lazy_dt(special),
  local = function() d,
  arrow = function() arrow::arrow_table(d),
  duckdb = function() connected("duckdb", duckdb::duckdb),
  sqlite = function() connected("sqlite", RSQLite::SQLite),
  other = function() dbplyr::lazy_frame(!!!d, con = dbplyr::simulate_mssql()),
  postgres_sql = function() {
    dbplyr::lazy_frame(!!!d, con = dbplyr::simulate_postgres())
  }
)
connections$postgres <- tryCatch({
  con <- DBI::dbConnect(RPostgres::Postgres(), connect_timeout = 2)
  DBI::dbWriteTable(con, "marginplyr_quosure_probe", d, temporary = TRUE)
  con
}, error = function(cnd) NULL)
context <- c(postgres = !is.null(connections$postgres))
if (context[["postgres"]]) {
  inputs$postgres <- function() {
    tbl(connections$postgres, "marginplyr_quosure_probe")
  }
}

# `expr` as written, then every copy of it with one evaluated part of it
# replaced by a quosure.
injections <- function(expr) c(list(expr), inject_each(expr))
inject_each <- function(expr) {
  if (rlang::is_quosure(expr)) return(list())
  out <- list(rlang::new_quosure(expr, home))
  if (!is.call(expr)) return(out)
  head <- if (is.symbol(expr[[1L]])) as.character(expr[[1L]]) else ""
  if (head %in% c("$", "::", "quote")) return(out)
  skip <- if (head %in% c("function", "<-", "for")) 2L else integer()
  for (index in setdiff(seq_along(expr)[-1L], skip)) {
    if (is.pairlist(expr[[index]])) next
    for (injected in inject_each(expr[[index]])) {
      copy <- expr
      copy[[index]] <- injected
      out[[length(out) + 1L]] <- copy
    }
  }
  out
}

value <- function(x) {
  if (inherits(x, "tbl_lazy") && inherits(x$con, "TestConnection")) {
    return(as.character(dbplyr::sql_render(x)))
  }
  x <- as.data.frame(collect(x))
  # A list column can hold a data.table, a function or a formula, whose pointer
  # or environment differs between two calls.
  lists <- vapply(x, is.list, NA)
  x[lists] <- lapply(x[lists], function(y) {
    vapply(y, function(z) {
      if (is.data.frame(z)) z <- as.list(as.data.frame(z))
      paste(deparse(z), collapse = " ")
    }, "")
  })
  x <- x[do.call(order, unname(lapply(x, as.character))), , drop = FALSE]
  rownames(x) <- NULL
  x
}
verbosity <- function(level, expr) {
  rlang::with_options(lifecycle_verbosity = level, expr)
}

# magrittr fixes the pipes' names, and their infix spellings are under test.
# nolint start: pipe_consistency_linter.
summaries <- list(
  sum = quote(sum(v)),
  plus = quote(sum(v) + 1),
  mean_na = quote(mean(v, na.rm = TRUE)),
  wmean = quote(weighted.mean(v, i)),
  n = quote(n()),
  cond = quote(if (n() > 1) max(v) else min(v)),
  case = quote(max(case_when(v > 1 ~ v, TRUE ~ 0))),
  ifelse = quote(sum(if_else(v > 1, v, 0))),
  key = quote(max(g)),
  key_paste = quote(paste0(first(g), "!")),
  key_pronoun = quote(max(.data[["g"]])),
  key_index = quote(max(.data[[nm]])),
  key_dollar = quote(max(.data$g)),
  first = quote(first(v)),
  braces = quote({
    s <- max(v)
    s + 1
  }),
  assign_loop = quote({
    s <- 0
    for (k in v) s <- s + k
    s
  }),
  literal = quote(sum(vapply(v, function(z) z + max(v), 1))),
  lambda = quote(sum(purrr::map_dbl(v, ~ .x * 2))),
  pipe = quote(v %>% sum()),
  expose = quote(data.frame(v = v) %$% sum(v)),
  filter = quote(nrow(filter(other, v > 1))),
  filter_dot = quote(nrow(filter(., v > 1))),
  pick = quote(ncol(pick(v, i))),
  filter_pick = quote(nrow(filter(pick(v), v > 1))),
  if_any = quote(sum(if_any(c(v, i), ~ .x > 1))),
  across_in = quote(sum(unlist(across(v, ~ .x * 2)))),
  across_name = quote(across(v, max)),
  across_lambda = quote(across(v, ~ max(.x))),
  across_lambda_key = quote(across(v, ~ paste0(max(.x), first(g)))),
  across_list = quote(across(c(v, i), list(a = ~ max(.x), b = max))),
  across_list_key = quote(across(v, list(a = ~ paste0(max(.x), first(g))))),
  across_literal = quote(across(v, function(x) sum(x))),
  across_list_literal = quote(
    across(v, list(function(x, w = max(i)) sum(x) + max(i)), .names = "{.col}")
  ),
  across_fwd = quote(across(v, max, na.rm = TRUE)),
  across_fwd_key = quote(across(v, second, max(g))),
  across_fwd_bare = quote(across(v, second, g)),
  across_fwd_pipe = quote(across(v, second, g %>% max())),
  across_eval = quote(across(v, identity(max))),
  across_eval_key = quote(across(v, identity(second), g)),
  bit = quote(grouping_bit(g)),
  id = quote(grouping_id(g, h)),
  bit_in = quote(sum(v) + grouping_bit(g)),
  bit_case = quote(case_when(grouping_bit(g) == 1 ~ 0, TRUE ~ sum(v))),
  with = quote(with(list(z = 1), z + sum(v))),
  quoted = quote(eval(quote(sum(v)))),
  bquote = quote(eval(bquote(sum(.(v))))),
  base_bquote = quote(eval(base::bquote(sum(.(max(v)))))),
  n_distinct = quote(n_distinct(v)),
  rlang_expr = quote(eval(rlang::expr(sum(v)))),
  across_list_fwd = quote(
    across(v, list(a = function(x, k) max(k) + sum(x)), g)
  ),
  across_names = quote(
    across(v, list(function(x) sum(x) + max(i)), .names = "{.col}")
  ),
  list_col = quote(list(v)),
  frame = quote(tibble(z = max(v))),
  c_across = quote(sum(c_across(c(v, i)))),
  paren = quote((sum(v))), paren_key = quote((paste0(max(g), "!"))),
  across_paren = quote((across(v, ~ sum(.x)))),
  across_lambda_paren = quote(across(v, (~ paste0(max(.x), first(g))))),
  across_index = quote(across(v, ~ max(.data[[nm]]))),
  glue = quote(paste(glue::glue("{max(v)}"))),
  case_match = quote(max(case_match(v, 1 ~ 2, .default = v)))
)
# dtplyr takes a quosure for a lambda, and evaluates one in a function literal.
quosure <- function(expr) rlang::new_quosure(expr, rlang::env(home, k = 2))
summaries <- c(summaries, list(
  across_quosure = rlang::expr(across(v, !!quosure(quote(sum(.x))))),
  across_quosure_key = rlang::expr(
    across(v, !!quosure(quote(paste0(max(.x), max(g)))))
  ),
  across_quosure_rows = rlang::expr(across(v, !!quosure(quote(paste0(.x, g))))),
  across_quosure_list = rlang::expr(across(v, list(
    a = !!quosure(quote(sum(.x))), b = !!quosure(quote(paste0(max(.x), max(g))))
  ))),
  across_held = rlang::expr(
    across(v, function(x) sum(x) * !!quosure(quote(k)))
  ),
  across_held_list = rlang::expr(
    across(v, list(function(x) sum(x) * !!quosure(quote(k))))
  ),
  across_held_names = rlang::expr(across(
    v, list(function(x) sum(x) * !!quosure(quote(k)) + max(i)),
    .names = "{.col}"
  )),
  across_held_nested = rlang::expr(across(v, list(
    function(x) sum(vapply(x, function(y) y * !!quosure(quote(k)), 1))
  ))),
  across_held_key = rlang::expr(
    across(v, function(x, z) sum(x) * !!quosure(quote(k)), g)
  ),
  across_held_list_key = rlang::expr(
    across(v, list(function(x, z) sum(x) * !!quosure(quote(k))), g)
  )
))
shares <- list(
  held = list(
    rlang::expr(across(v, function(x) sum(x) * !!quosure(quote(k)))),
    p = quote(share_of_total(v))
  ),
  held_names = list(
    rlang::expr(across(
      v, list(function(x) sum(x) * !!quosure(quote(k)) + max(h == "p")),
      .names = "{.col}"
    )),
    p = quote(share_of_total(v))
  ),
  quosure = list(
    rlang::expr(across(v, !!quosure(quote(sum(.x))))),
    p = quote(share_of_total(v))
  ),
  total = list(
    s = quote(sum(v)),
    p = quote(share_of_total(s))
  ),
  parent = list(
    s = quote(sum(v)),
    p = quote(share_of_parent(s))
  ),
  total_across = list(
    quote(across(c(v, i), sum)),
    quote(across(c(v, i), share_of_total, .names = "{.col}_p"))
  ),
  total_lambda = list(
    quote(across(v, ~ sum(.x))),
    p = quote(share_of_total(v))
  ),
  total_list = list(
    quote(across(v, list(a = ~ sum(.x), b = function(x) sum(x)))),
    p = quote(share_of_total(v_a))
  ),
  total_fwd = list(
    quote(across(v, sum, na.rm = TRUE)),
    p = quote(share_of_total(v))
  ),
  total_beside = list(
    s = quote(sum(v)),
    k = quote(max(g)),
    b = quote(grouping_bit(g)),
    p = quote(share_of_total(s))
  ),
  total_beside_across = list(
    s = quote(sum(v)),
    quote(across(i, ~ paste0(max(.x), first(g)))),
    p = quote(share_of_total(s))
  ),
  total_literal = list(
    quote(across(v, list(a = function(x) sum(x) + max(i)))),
    p = quote(share_of_total(v_a))
  ),
  total_literal_bare = list(
    quote(across(v, function(x) sum(x))),
    p = quote(share_of_total(v))
  ),
  total_cond = list(
    s = quote(if (n() > 0) sum(v) else 0),
    p = quote(share_of_total(s))
  )
)
groupings <- list(
  rollup = quote(rollup(g, h)),
  cube = quote(cube(g, h)),
  rollup_all_of = quote(rollup(all_of("g"), h)),
  sets = quote(grouping_sets(c(g, h), g, c())),
  sets_nested = quote(grouping_sets(rollup(g, h), h)),
  composite = quote(rollup(c(g, h))),
  set = quote(grouping_set(g, h)),
  minus = quote(rollup(c(g, h, -h))),
  where = quote(rollup(where(is.character))),
  starts = quote(rollup(starts_with("g") | h)),
  all_of_var = quote(rollup(all_of(nm))),
  named = quote(rollup(k = g, h)),
  paren = quote((rollup((g), h)))
)
bys <- list(
  name = quote(g),
  c = quote(c(g, h)),
  all_of = quote(all_of("g")),
  all_of_var = quote(all_of(nm)),
  starts = quote(starts_with("g")),
  minus = quote(c(g, h, -h))
)
# nolint end

probes <- list()
calls <- list(
  summary = function(x, dots) {
    marginplyr::summarize_with_margins(
      x, !!!dots, .grouping = marginplyr::rollup(g, h)
    )
  },
  by = function(x, dots) {
    marginplyr::summarize_with_margins(x, !!!dots, .by = g)
  },
  native = function(x, dots) ungroup(summarise(group_by(x, g), !!!dots))
)
add <- function(kind, name, dots) {
  force(kind)
  # `{{ }}` and `!!` leave one quosure where the whole summary is injected.
  dots <- lapply(dots, rlang::as_quosure, env = home)
  run <- function(level, call) {
    force(level)
    force(call)
    function() verbosity(level, value(calls[[call]](inputs[[kind]](), dots)))
  }
  shared <- grepl("^share", name)
  for (call in if (shared) "summary" else "by") {
    at <- paste(kind, call, name, sep = ":")
    home$probes[[paste0("signal:", at)]] <- run("error", call)
    home$probes[[paste0("quiet:", at)]] <- run("quiet", call)
  }
  if (!shared) {
    home$probes[[paste("native", kind, "by", name, sep = ":")]] <-
      run("error", "native")
  }
}
# marginplyr's helpers are called by their bare names in the shapes.
for (name in c("share_of_total", "share_of_parent", "grouping_bit",
               "grouping_id", "rollup", "cube", "grouping_set",
               "grouping_sets")) {
  assign(name, getExportedValue("marginplyr", name))
}
some <- c(
  "sum", "key_index", "case", "across_list", "across_fwd", "bit_case",
  "if_any", "filter"
)
for (kind in names(inputs)) {
  shapes <- if (kind == "dtplyr") names(summaries) else some
  if (kind == "special") {
    shapes <- c("sum", "across_list", "across_fwd_key", "across_lambda_key")
  }
  for (shape in shapes) {
    written <- injections(summaries[[shape]])
    for (i in seq_along(written)) {
      dots <- written[i]
      if (!grepl("^across_(?!in)", shape, perl = TRUE)) names(dots) <- "w"
      add(kind, paste("summary", shape, i, sep = ":"), dots)
    }
  }
  wanted <- if (kind %in% c("dtplyr", "special")) {
    names(shares)
  } else {
    c("total", "total_lambda", "total_beside")
  }
  for (shape in wanted) for (k in seq_along(shares[[shape]])) {
    written <- injections(shares[[shape]][[k]])
    for (i in seq_along(written)) {
      dots <- shares[[shape]]
      dots[[k]] <- written[[i]]
      add(kind, paste("share", shape, k, i, sep = ":"), dots)
    }
  }
}

verbs <- list(
  summarize = quote(marginplyr::summarize_with_margins(
    X, w = sum(v), .grouping = G
  )),
  expand = quote(marginplyr::expand_with_margins(X, .grouping = G)),
  inspect = quote(marginplyr::inspect_grouping(X, .grouping = G)),
  nest = quote(marginplyr::nest_by_with_margins(X, .grouping = G)),
  by = quote(marginplyr::expand_with_margins(
    X, .grouping = marginplyr::rollup(i), .by = G
  ))
)
for (kind in setdiff(names(inputs), "special")) for (verb in names(verbs)) {
  if (verb == "nest" && !kind %in% c("dtplyr", "local")) next
  from <- if (verb == "by") bys else groupings
  if (kind != "dtplyr") from <- from[1:3]
  for (shape in names(from)) {
    written <- injections(from[[shape]])
    for (i in seq_along(written)) local({
      call <- do.call(substitute, list(
        verbs[[verb]], list(X = quote(input), G = written[[i]])
      ))
      kind <- kind
      for (level in c(signal = "error", quiet = "quiet")) local({
        level <- level
        at <- paste(if (level == "error") "signal" else "quiet", kind, verb,
                    shape, i, sep = ":")
        home$probes[[at]] <- function() {
          here <- rlang::env(home, input = inputs[[kind]]())
          verbosity(level, value(rlang::inject(!!call, here)))
        }
      })
    })
  }
}
