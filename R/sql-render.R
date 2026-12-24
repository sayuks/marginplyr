# Rendering of dbplyr queries (ADR 0048). The functions here build and write the
# SQL dbplyr would through the generics it exports, and leave to dbplyr any
# query they do not know. Like dbplyr, they translate every layer, innermost
# first, before writing any.

# `dbplyr::sql_render()` of the tbl or lazy query `query`.
sql_render_layers <- function(query, con = NULL, ..., sql_options = NULL,
                              subquery = FALSE, lvl = 0) {
  con <- con %||% dbplyr::remote_con(query)
  sql_options <- sql_options %||% dbplyr::sql_options()
  state <- sql_render_state(con, sql_options)
  if (is.null(state) || isTRUE(sql_options$cte) || ...length() > 0L ||
        (inherits(query, "tbl_lazy") &&
           !sql_plain_tbl(query, "sql_render", "dbplyr")) ||
        !sql_known_query(query)) {
    return(dbplyr::sql_render(
      sql_unmark_layer(query), con = con, ..., sql_options = sql_options,
      subquery = subquery, lvl = lvl
    ))
  }
  if (inherits(query, "tbl_lazy")) {
    query <- query$lazy_query
  }
  sql_refused_by_dbplyr(
    sql_write_layers(sql_build_layers(query, state, layer = list), state,
                     subquery = subquery, lvl = lvl),
    dbplyr::sql_render(
      sql_unmark_layer(query), con = con, sql_options = sql_options,
      subquery = subquery, lvl = lvl
    )
  )
}

# `attempt`, or where it fails what `own`, dbplyr's own reading of the same
# query, answers, so that a query dbplyr refuses is refused by its condition.
# `own` signals again what `attempt` has signalled before it failed, and that
# is muffled.
sql_refused_by_dbplyr <- function(attempt, own) {
  tryCatch(attempt, error = function(cnd) {
    unless_time_limit(cnd, withCallingHandlers(
      own,
      warning = function(cnd) tryInvokeRestart("muffleWarning"),
      message = function(cnd) tryInvokeRestart("muffleMessage")
    ))
  })
}

# What one render for `con` holds while it runs, or NULL where dbplyr is left
# the whole query. The options or the dialect may ask for a select list this
# file does not write, and dbplyr refuses a connection of its first edition,
# which a layer of plain columns here would not notice. `options(warn = 2)`
# raises as an error a warning that dbplyr gives once, and `warning.expression`
# can, which `sql_refused_by_dbplyr()` would lose by reading the query again.
sql_render_state <- function(con, sql_options) {
  # `with_dialect()` below sets an attribute, which reaches the caller's own
  # connection where that is a reference, as a `pool::Pool` is.
  if (typeof(con) %in% c("environment", "externalptr")) {
    return(NULL)
  }
  dialect <- dbplyr::sql_dialect(con)
  named <- inherits(dialect, "sql_dialect")
  if (!isTRUE(sql_options$use_star) || isTRUE(getOption("dbplyr_use_colour")) ||
        isTRUE(getOption("warn") >= 2) ||
        !is.null(getOption("warning.expression")) ||
        (!inherits(con, "sql_dialect") && dbplyr::dbplyr_edition(con) < 2) ||
        (named && isTRUE(dialect$has$star_table_prefix))) {
    return(NULL)
  }
  if (!named) {
    # The traits dbplyr reads in a connection that names no dialect. Its
    # methods are still found by the connection's own classes.
    dialect <- dbplyr::new_sql_dialect("connection",
                                       quote_identifier = identity)
    class(dialect) <- c(
      "marginplyr_render_connection",
      if (isS4(con)) methods::is(con) else class(con), "sql_dialect"
    )
  }
  state <- new.env(parent = emptyenv())
  state$source <- con
  # Expressions are translated for `translator`, whose dialect answers with
  # what this render already asked for.
  state$translator <- dbplyr::with_dialect(con, structure(
    dialect, class = c("marginplyr_render_dialect", class(dialect)),
    marginplyr_render = state
  ))
  # A connection that names its dialect spares dbplyr building one per call.
  state$con <- if (named) state$translator else con
  state$options <- sql_options
  own <- setdiff(class(dialect), c("DBIConnection", "sql_dialect"))
  state$reuses <- !sql_any_method("sql_query_wrap", own, "dbplyr")
  state$names <- state$quoted <- character()
  state$translated <- list()
  state$aliases <- list()
  state$tables <- list()
  state
}

# The translation table of the backend one render writes for.
#' @exportS3Method dbplyr::sql_translation
#' @noRd
sql_translation.marginplyr_render_dialect <- function(con) {
  state <- attr(dbplyr::sql_dialect(con), "marginplyr_render")
  if (is.null(state$translation)) {
    state$translation <- dbplyr::sql_translation(state$source)
  }
  state$translation
}

# The identifiers one render writes for a connection that names no dialect,
# which quotes through DBI's S4 generic.
#' @exportS3Method dbplyr::sql_escape_ident
#' @noRd
sql_escape_ident.marginplyr_render_connection <- function(con, x) {
  dbplyr::sql(sql_quoted_names(
    as.character(x), attr(dbplyr::sql_dialect(con), "marginplyr_render")
  ))
}

# `names` as the backend quotes them.
sql_quoted_names <- function(names, state) {
  new <- setdiff(names, state$names)
  if (length(new) > 0L) {
    state$quoted <- c(state$quoted, as.character(
      dbplyr::sql_escape_ident(state$source, new)
    ))
    state$names <- c(state$names, new)
  }
  state$quoted[match(names, state$names)]
}

sql_mark_layers <- function(data) {
  if (class(data$lazy_query)[[1L]] %in%
        c("lazy_select_query", "lazy_union_query")) {
    class(data$lazy_query) <- c("lazy_margin_layers_query",
                                class(data$lazy_query))
  }
  data
}

sql_unmark_layer <- function(query) {
  if (inherits(query, "lazy_margin_layers_query")) {
    class(query) <- setdiff(class(query), "lazy_margin_layers_query")
  }
  query
}

# `query` with the classes `NextMethod()` would dispatch on from the method of
# its class `own`.
sql_next_classes <- function(query, own) {
  class(query) <- class(query)[-seq_len(match(own, class(query)))]
  query
}

#' @exportS3Method dbplyr::sql_render
#' @noRd
sql_render.lazy_margin_layers_query <- function(query, ...) {
  sql_render_layers(query, ...)
}

#' @exportS3Method dbplyr::sql_build
#' @noRd
sql_build.lazy_margin_layers_query <- function(op, con, ...,
                                               sql_options = NULL) {
  own <- function() {
    dbplyr::sql_build(sql_unmark_layer(op), con, ..., sql_options = sql_options)
  }
  state <- sql_render_state(con, sql_options)
  if (is.null(state) || !sql_known_query(op)) {
    return(own())
  }
  sql_refused_by_dbplyr(sql_build_layers(op, state), own())
}

# `dbplyr::sql_build()` of `query`, which passed `sql_known_query()`, where
# `layer` makes one select layer of its clauses.
sql_build_layers <- function(query, state, layer = dbplyr::select_query) {
  query <- sql_unmark_layer(query)
  if (identical(class(query), c("lazy_union_query", "lazy_query"))) {
    # dbplyr builds the later operands first.
    tables <- lapply(query$unions$table, function(table) {
      if (!sql_plain_tbl(table, "sql_build", "dbplyr")) {
        return(dbplyr::sql_build(table, con = state$con,
                                 sql_options = state$options))
      }
      sql_build_layers(table$lazy_query, state, layer)
    })
    return(dbplyr::union_query(
      sql_build_layers(query$x, state, layer),
      list(table = tables, all = query$unions$all)
    ))
  }
  window <- sql_layer_windows(query, state)
  if (!is.null(window)) {
    from <- sql_build_layers(query$x, state, layer)
    clauses <- sql_layer_clauses(query, window, state)
    if (!is.null(clauses)) {
      # dbplyr numbers the subqueries it builds, and its `sql_build()` starts
      # over for each one.
      alias <- dbplyr::remote_name(query$x, null_if_local = FALSE) %||% "q01"
      return(do.call(layer, c(list(from = from, from_alias = alias), clauses)))
    }
  }
  dbplyr::sql_build(query, con = state$con, sql_options = state$options)
}

# The SQL of `built`, a query dbplyr or sql_build_layers() built, at nesting
# depth `lvl`, composed as dbplyr's `sql_render()` methods compose it.
sql_write_layers <- function(built, state, subquery = FALSE, lvl = 0) {
  if (inherits(built, "union_query")) {
    first <- sql_write_layers(built$x, state, lvl = lvl)
    tables <- lapply(built$unions$table, sql_write_layers, state = state,
                     lvl = lvl)
    return(dbplyr::sql_query_union(
      state$con, first, list(table = tables, all = built$unions$all), lvl = lvl
    ))
  }
  if (is.object(built) && !inherits(built, "select_query")) {
    return(dbplyr::sql_render(
      built, con = state$con, sql_options = state$options, subquery = subquery,
      lvl = lvl
    ))
  }
  from <- sql_write_source(
    sql_write_layers(built$from, state, subquery = TRUE, lvl = lvl + 1),
    built$from_alias, state, lvl
  )
  do.call(dbplyr::sql_query_select, c(
    list(state$con, from = from),
    unclass(built)[!names(built) %in% c("from", "from_alias")],
    list(subquery = subquery, lvl = lvl)
  ))
}

# `dbplyr::sql_query_wrap()` of `from`, and whether it signalled nothing.
sql_wrapped <- function(from, alias, state, lvl) {
  quiet <- TRUE
  # jarl-ignore implicit_assignment: The handler records in its frame.
  sql <- withCallingHandlers(
    dbplyr::sql_query_wrap(state$con, from, name = alias, lvl = lvl),
    condition = function(cnd) quiet <<- FALSE
  )
  list(sql = sql, quiet = quiet)
}

# `dbplyr::sql_query_wrap()` of the rendered source `from`. What dbplyr's own
# method writes after a subquery depends on its alias alone, and a table's
# reference on nothing but its path and alias, so `state` holds both where
# dbplyr signalled nothing.
sql_write_source <- function(from, alias, state, lvl) {
  if (!state$reuses) {
    return(dbplyr::sql_query_wrap(state$con, from, name = alias, lvl = lvl))
  }
  if (!inherits(from, "sql")) {
    key <- paste(c(alias, class(from), as.character(from)), collapse = "\n")
    held <- state$tables[[key]]
    if (!is.null(held)) {
      return(held)
    }
    wrap <- sql_wrapped(from, alias, state, lvl)
    if (wrap$quiet) {
      state$tables[[key]] <- wrap$sql
    }
    return(wrap$sql)
  }
  body <- as.character(dbplyr::sql_indent_subquery(from, state$con, lvl))
  after <- state$aliases[[alias]]
  if (!is.null(after)) {
    return(dbplyr::sql(paste0(body, after)))
  }
  wrap <- sql_wrapped(from, alias, state, lvl)
  wrapped <- wrap$sql
  if (wrap$quiet && inherits(wrapped, "sql") &&
        startsWith(as.character(wrapped), body)) {
    state$aliases[[alias]] <- substring(as.character(wrapped),
                                        nchar(body) + 1L)
  }
  wrapped
}

# Which columns of `query` call window functions. dbplyr translates a layer's
# window order and groups even where no column reads them, so an order has to
# pass sql_order_term() and a group has to be a column. Window columns are
# translated apart from the others, so no other column of their layer can
# signal.
sql_layer_windows <- function(query, state) {
  exprs <- query$select$expr
  if (!identical(class(query), c("lazy_select_query", "lazy_query")) ||
        length(exprs) == 0L || !all(vapply(exprs, sql_single_expr, NA))) {
    return(NULL)
  }
  if (identical(query$select_operation, "summarise")) {
    return(integer())
  }
  order <- unlist(unique(query$select$order_vars), use.names = FALSE)
  groups <- unique(unlist(query$select$group_vars, use.names = FALSE))
  if (length(dbplyr::op_vars(query$x)) == 0L ||
        !all(vapply(order, sql_order_term, NA)) ||
        !all(vapply(lapply(groups, as.name), sql_plain_column, NA))) {
    return(NULL)
  }
  window <- vapply(exprs, sql_window_expr, NA, state = state)
  if (!any(window) || all(vapply(exprs[!window], function(expr) {
    sql_plain_column(expr) || sql_quiet_literal(expr, state)
  }, NA))) {
    which(window)
  }
}

# Whether `expr` is a literal the backend writes without a condition.
sql_quiet_literal <- function(expr, state) {
  is.atomic(expr) &&
    is.null(rlang::catch_cnd(dbplyr::escape(expr, con = state$con)))
}

# Whether `expr` is one expression rather than none or a vector of SQL text.
sql_single_expr <- function(expr) {
  !is.null(expr) &&
    (!inherits(expr, "sql") || (length(expr) == 1L && !anyNA(expr)))
}

# Whether `expr` is a column or `desc()` of one.
sql_order_term <- function(expr) {
  sql_plain_column(expr) || (rlang::is_call(expr, "desc", n = 1L) &&
                               sql_plain_column(expr[[2L]]))
}

# Whether every layer of `query` passes `sql_known_layer()`.
sql_known_query <- function(query) {
  if (inherits(query, "tbl_lazy")) {
    query <- query$lazy_query
  }
  !inherits(query, "lazy_query") || (
    sql_known_layer(query) && sql_known_query(query$x) &&
      sql_known_query(query$y) &&
      all(vapply(c(query$unions$table, query$joins$table), sql_known_query,
                 NA))
  )
}

# The clauses of one select layer as `dbplyr::sql_build()` builds them, or NULL
# where a column does not translate to one expression. The caller holds the
# layer's sql_layer_windows() as `window`.
sql_layer_clauses <- function(query, window, state) {
  names <- query$select$name
  exprs <- unname(query$select$expr)
  summary <- identical(query$select_operation, "summarise")
  star <- if (!summary) {
    sql_star_rows(names, exprs, dbplyr::op_vars(query$x))
  }
  columns <- character(length(names))
  shared <- dbplyr::sql()
  if (length(window) > 0L) {
    built <- sql_window_columns(query, window, state)
    columns[window] <- as.character(built$select)
    shared <- built$window
  }
  rows <- setdiff(seq_along(names), c(star, window))
  sql <- sql_translate_exprs(exprs[rows], state, "SELECT", window = !summary)
  if (is.null(sql)) {
    return(NULL)
  }
  quoted <- sql_quoted_names(names[rows], state)
  bare <- quoted == sql
  sql[!bare] <- paste0(sql[!bare], " AS ", quoted[!bare])
  columns[rows] <- sql
  if (length(star) > 0L) {
    columns[star[[1L]]] <- "*"
    columns <- columns[!seq_along(columns) %in% star[-1L]]
  }
  list(
    select = dbplyr::sql(columns),
    where = sql_translate_clause(query$where, state, "WHERE"),
    group_by = sql_translate_clause(query$group_by, state),
    having = sql_translate_clause(query$having, state, window = FALSE),
    window = shared,
    order_by = sql_translate_clause(query$order_by, state),
    limit = query$limit, distinct = query$distinct
  )
}

# The rows of a select list that dbplyr writes as its input's star: a run of
# every input column, under its own name and in order.
sql_star_rows <- function(names, exprs, vars) {
  first <- match(vars[[1L]], names)
  rows <- first + seq_along(vars) - 1L
  if (is.na(first) || length(names) < rows[[length(rows)]] ||
        !identical(names[rows], vars) ||
        !identical(exprs[rows], lapply(vars, as.name))) {
    return(integer())
  }
  rows
}

# The `select` and `window` clauses of the columns `rows` of `query`, which call
# window functions. dbplyr names a window that several of a layer's columns
# share, so it builds them together, over the table the query starts from.
sql_window_columns <- function(query, rows, state) {
  source <- query$x
  while (!inherits(source, "lazy_base_query")) {
    source <- source$x
  }
  query$x <- source
  query$select <- vctrs::vec_slice(query$select, rows)
  query[c("where", "group_by", "having", "order_by", "limit")] <- list(NULL)
  query$distinct <- FALSE
  dbplyr::sql_build(query, con = state$translator,
                    sql_options = dbplyr::sql_options(use_star = FALSE))
}

sql_scalar_calls <- c(
  "as.character", "as.double", "if_else", "::", "dplyr", "is.na", "-", "+",
  "*", "/", "(", "!", "&", "|", "==", ">=", "%in%", "c"
)

# Whether `expr` calls a function the backend translates as a window function,
# or one whose name it does not spell.
sql_window_expr <- function(expr, state) {
  heads <- setdiff(sql_call_heads(expr), sql_scalar_calls)
  if (length(heads) == 0L) {
    return(FALSE)
  }
  if (is.null(state$window)) {
    state$window <- names(dbplyr::sql_translation(state$translator)$window)
  }
  any(heads %in% c(state$window, NA))
}

sql_call_heads <- function(expr) {
  if (!is.call(expr)) {
    return(NULL)
  }
  head <- expr[[1L]]
  c(if (is.symbol(head) || rlang::is_call(head, "::")) {
    as.character(head)
  } else {
    NA_character_
  }, unlist(lapply(as.list(expr)[-1L], sql_call_heads), use.names = FALSE))
}

# `dbplyr::translate_sql_()` of the expressions of a clause other than the
# select list.
sql_translate_clause <- function(exprs, state, clause = NULL, window = TRUE) {
  sql <- if (length(exprs) == 0L) {
    character()
  } else if (is.null(names(exprs)) &&
               all(vapply(exprs, sql_single_expr, NA))) {
    # A vector of SQL text is dbplyr's from the start: translating its
    # neighbours here first would raise their warnings twice.
    sql_translate_exprs(exprs, state, clause, window)
  }
  if (is.null(sql)) {
    return(dbplyr::translate_sql_(exprs, state$translator, window = window,
                                  context = as.list(c(clause = clause))))
  }
  dbplyr::sql(sql)
}

# The SQL of each expression in `exprs` as `clause` translates it, or NULL
# where one translates to other than one expression.
sql_translate_exprs <- function(exprs, state, clause, window) {
  sql <- character(length(exprs))
  column <- vapply(exprs, sql_plain_column, NA)
  if (any(column)) {
    sql[column] <- sql_quoted_names(
      vapply(exprs[column], as.character, ""), state
    )
  }
  rest <- which(!column)
  hashed <- vapply(exprs[rest], sql_hashed_expr, NA)
  keys <- character(length(rest))
  keys[hashed] <- vapply(exprs[rest][hashed], function(expr) {
    paste(c(clause, window, rlang::hash(expr)), collapse = " ")
  }, "")
  held <- hashed & keys %in% names(state$translated)
  new <- rest[!held]
  if (length(new) > 0L) {
    quiet <- TRUE
    # jarl-ignore implicit_assignment: The handler records in its frame.
    translated <- withCallingHandlers(
      dbplyr::translate_sql_(exprs[new], state$translator, window = window,
                             context = as.list(c(clause = clause))),
      condition = function(cnd) quiet <<- FALSE
    )
    if (length(translated) != length(new) || !is.null(names(translated)) ||
          anyNA(translated)) {
      return(NULL)
    }
    sql[new] <- as.character(translated)
    if (quiet) {
      known <- hashed & !held
      state$translated[keys[known]] <- as.list(sql[rest[known]])
    }
  }
  sql[rest[held]] <- vapply(keys[held], function(key) {
    state$translated[[key]]
  }, "")
  sql
}

# Whether dbplyr translates `expr` as the column it names: every symbol but
# the names its data mask binds itself and those R reads as dot arguments.
sql_plain_column <- function(expr) {
  if (!is.symbol(expr)) {
    return(FALSE)
  }
  name <- as.character(expr)
  !name %in% c("", "~", ".data", ".env", ".top_env",
               ".__tidyeval_data_mask__.") && !has_dot_dot_name(name)
}

# Whether `expr` is built of calls, names and vectors alone, so that its hash
# identifies it.
sql_hashed_expr <- function(expr) {
  if (is.call(expr)) {
    is.null(attributes(expr)) && all(vapply(as.list(expr), sql_hashed_expr, NA))
  } else {
    is.symbol(expr) || is.atomic(expr)
  }
}
