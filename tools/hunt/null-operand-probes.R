# Probes for `regression-sweep.R`: a call with a `NULL` operand, in a summary
# or in a step before or after the margin verb, on each input whose rewriting
# walks the call's parts (#2133). A SQL probe is run on an ordinary name and on
# the names the SQL rewriters act on.
suppressMessages(library(dplyr))

sorted <- function(x) {
  x <- as.data.frame(collect(x))
  x <- x[do.call(order, unname(lapply(x, as.character))), , drop = FALSE]
  rownames(x) <- NULL
  x
}
named <- function(key, other = "v") {
  out <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
  names(out) <- c(key, other)
  out
}

probes <- list()

# Key reads ---------------------------------------------------------------
call_text <- c(
  for_body = "{ for (z in max(`K`)) NULL; max(v) }",
  for_body_value = "{ for (z in v) NULL; max(`K`) }",
  for_both = "{ for (`K` in NULL) NULL; max(v) }",
  for_sequence = "{ for (`K` in NULL) 1; max(v) }",
  for_target = "{ for (`K` in 1) NULL; max(v) }",
  for_nested = "{ for (z in 1) for (y in max(`K`)) NULL; max(v) }",
  assign = "{ `K` <- NULL; max(v) }",
  assign_value = "{ `K` <- 1; max(v) }",
  assign_equals = "{ `K` = NULL; max(v) }",
  assign_super = "{ `K` <<- NULL; max(v) }",
  assign_after_read = "{ x <- max(`K`); x <- NULL; max(v) }",
  assign_local = "local({ `K` <- NULL; max(v) })",
  assign_function = "(function() { `K` <- NULL; max(v) })()",
  dollar = "{ is.null(NULL$`K`); max(v) }",
  dollar_length = "max(v) + length(NULL$`K`)",
  at = "{ if (FALSE) NULL@`K`; max(v) }",
  index = "{ is.null(NULL[`K`]); max(v) }",
  index2 = "{ is.null(NULL[[1]]); max(`K`); max(v) }",
  function_body = "{ f <- function(x = `K`) NULL; f(); max(v) }",
  while_body = "{ while (length(`K`) == 0L) NULL; max(v) }",
  if_parts = "{ if (length(`K`) > 0L) NULL else NULL; max(v) }",
  list_part = "{ list(NULL, `K`); max(v) }",
  with_data = "{ with(NULL, `K`); max(v) }",
  bracket_call = "{ is.null(.data$`K`); NULL; max(v) }",
  replace_null = "{ x <- list(1); x[[1]] <- NULL; `K`; max(v) }"
)
inputs <- list(
  local = identity,
  dtplyr = function(x) dtplyr::lazy_dt(x),
  arrow = function(x) arrow::arrow_table(!!!x)
)
groupings <- list(
  by = function(x, e, k) {
    marginplyr::summarize_with_margins(x, x = !!e, .by = all_of(k))
  },
  rollup = function(x, e, k) {
    marginplyr::summarize_with_margins(
      x, x = !!e, .grouping = marginplyr::rollup(all_of(k))
    )
  }
)
special <- c("g", ".N", ".SD", ".BY", ".I", ".GRP", ".NGRP", ".EACHI")
for (key in special) for (shape in names(call_text)) {
  for (input in names(inputs)) for (grouping in names(groupings)) {
    local({
      k <- key
      e <- str2lang(gsub("K", k, call_text[[shape]], fixed = TRUE))
      make <- inputs[[input]]
      run <- groupings[[grouping]]
      probes[[paste("key", input, grouping, k, shape, sep = ":")]] <<-
        function() sorted(run(make(named(k)), e, k))
    })
  }
}

# SQL ---------------------------------------------------------------------
sql_connect <- list(
  sqlite = function() DBI::dbConnect(RSQLite::SQLite(), ":memory:"),
  duckdb = function() {
    DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), ":memory:")
  }
)
sql_connections <- new.env(parent = emptyenv())
sql_input <- function(kind, data) {
  if (is.null(sql_connections[[kind]])) {
    assign(kind, sql_connect[[kind]](), envir = sql_connections)
  }
  con <- sql_connections[[kind]]
  DBI::dbWriteTable(con, "t2133", data, overwrite = TRUE)
  dplyr::tbl(con, "t2133")
}
sql_exprs <- list(
  coalesce_first = quote(coalesce(NULL, V)),
  coalesce_last = quote(coalesce(V, NULL)),
  minus = quote(V - NULL),
  plus = quote(V + NULL),
  minus_left = quote(NULL - V),
  if_else_true = quote(if_else(V > 1, NULL, V)),
  if_else_false = quote(if_else(V > 1, V, NULL)),
  ifelse_true = quote(ifelse(V > 1, NULL, V)),
  case_when = quote(case_when(V > 1 ~ V, .default = NULL)),
  # jarl-ignore equals_null: The `NULL` operand is the case.
  equals = quote(V == NULL),
  nested = quote(abs(coalesce(NULL, V)))
)
fill <- function(e, v) do.call(substitute, list(e, list(V = v)))
for (kind in names(sql_connect)) for (key in c("g", "true", "FALSE", ".env")) {
  for (role in c("key", "value")) for (shape in names(sql_exprs)) {
    local({
      kd <- kind
      nm <- key
      k <- if (role == "key") nm else "g"
      v <- if (role == "key") "v" else nm
      e <- sql_exprs[[shape]]
      if (identical(k, "g") && identical(v, "g")) v <- "v"
      data <- function() sql_input(kd, named(k, v))
      read <- if (identical(v, "v")) {
        quote(v)
      } else {
        call("[[", quote(.data), v)
      }
      agg <- fill(e, bquote(max(.(read), na.rm = TRUE)))
      row <- fill(e, read)
      id <- function(at) paste("sql", kd, role, nm, at, shape, sep = ":")
      margins <- function(x, value) {
        marginplyr::summarize_with_margins(
          x, x = !!value, .grouping = marginplyr::rollup(all_of(k))
        )
      }
      probes[[id("summary")]] <<- function() sorted(margins(data(), agg))
      probes[[id("before")]] <<- function() {
        sorted(margins(
          mutate(data(), w = !!row), quote(max(w, na.rm = TRUE))
        ))
      }
      probes[[id("after")]] <<- function() {
        sorted(mutate(
          margins(data(), bquote(max(.(read), na.rm = TRUE))),
          w = !!fill(e, quote(x))
        ))
      }
      probes[[id("filter_before")]] <<- function() {
        sorted(margins(
          filter(data(), is.na(!!row) | TRUE),
          bquote(max(.(read), na.rm = TRUE))
        ))
      }
      probes[[id("expand")]] <<- function() {
        sorted(marginplyr::expand_with_margins(
          mutate(data(), w = !!row),
          .grouping = marginplyr::rollup(all_of(k))
        ))
      }
    })
  }
}
