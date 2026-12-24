# The projection and constant-filter layers marginplyr generates on dbplyr
# queries, written directly rather than through `dplyr::mutate()`, `select()`
# and `filter()`. A dbplyr verb runs a tidy evaluation and one trial layer per
# expression to learn what the caller wrote (#1997); a generated layer already
# holds its column names and its expressions. A function here returns the query
# the dplyr verb its header names would, and calls that verb for any input it
# does not know how to write, except where its header says otherwise.

# `dplyr::mutate(data, !!!exprs)` for package-written `exprs`: a named list of
# literals, column pronouns, and calls on them that dbplyr translates.
sql_mutate_columns <- function(data, exprs) {
  query <- sql_direct_query(data, "mutate")
  resolved <- lapply(exprs, sql_resolve_pronouns)
  if (is.null(query) || !sql_layer_independent(resolved)) {
    return(dplyr::mutate(data, !!!exprs))
  }
  vars <- dbplyr::op_vars(query)
  layer <- stats::setNames(lapply(vars, as.name), vars)
  layer[names(resolved)] <- resolved
  if (!margin_names_unique(names(layer))) {
    return(dplyr::mutate(data, !!!exprs))
  }
  query$group_vars <- character()
  if (all(vapply(layer, is.symbol, logical(1)))) {
    query <- sql_projection(query, vapply(layer, as.character, character(1)))
    if (is.null(query)) {
      return(dplyr::mutate(data, !!!exprs))
    }
  } else if (sql_projection_layer(query)) {
    query$select <- sql_layer_select(
      names(layer), unname(layer), dbplyr::op_sort(query),
      dbplyr::op_frame(query)
    )
  } else {
    query <- sql_layer(query, names(layer), unname(layer), "mutate")
  }
  query$group_vars <- character()
  data$lazy_query <- query
  data
}

# `dplyr::select(data, dplyr::all_of(columns))` for names the package holds;
# `columns` may be named, each name renaming its column.
sql_select_columns <- function(data, columns) {
  query <- sql_direct_query(data, "select")
  if (!is.null(query)) {
    names(columns) <- names(columns) %||% columns
    query <- sql_projection(query, columns)
  }
  if (is.null(query)) {
    return(dplyr::select(data, dplyr::all_of(columns)))
  }
  data$lazy_query <- query
  data
}

# `dplyr::rename(data, dplyr::all_of(columns))` for a named vector `columns`
# of names the package holds.
sql_rename_columns <- function(data, columns) {
  query <- sql_direct_query(data, "rename")
  renamed <- if (!is.null(query)) {
    vars <- dbplyr::op_vars(query)
    names(vars) <- vars
    at <- match(columns, vars)
    if (!anyNA(at)) {
      names(vars)[at] <- names(columns)
      sql_projection(query, vars)
    }
  }
  if (is.null(renamed)) {
    return(dplyr::rename(data, dplyr::all_of(columns)))
  }
  data$lazy_query <- renamed
  data
}

# `data` with the known columns `leading` first and its other columns after
# them: `reorder_margin_columns()` for an ungrouped SQL result.
sql_lead_columns <- function(data, leading) {
  sql_select_columns(data, unique(c(leading, margin_col_names(data))))
}

# `dplyr::filter(data, value)` for a logical constant `value`.
sql_filter_constant <- function(data, value) {
  query <- sql_direct_query(data, "filter")
  if (is.null(query)) {
    return(dplyr::filter(data, !!value))
  }
  query$group_vars <- character()
  if (inherits(query, "lazy_multi_join_query")) {
    query$where <- c(query$where, list(value))
  } else if (inherits(query, "lazy_select_query")) {
    if (identical(query$select_operation, "summarise") ||
          !all(vapply(query$select$expr, sql_scalar_expr, logical(1)))) {
      return(dplyr::filter(data, !!value))
    }
    query$where <- c(query$where, list(value))
  } else {
    vars <- dbplyr::op_vars(query)
    if (!margin_names_unique(vars)) {
      return(dplyr::filter(data, !!value))
    }
    query <- sql_layer(query, vars, lapply(vars, as.name), "select",
                       where = list(value))
  }
  query$group_vars <- character()
  data$lazy_query <- query
  data
}

# `dplyr::arrange(data, !!!terms)` for a list of package-written `terms` that
# is not empty.
sql_arrange_columns <- function(data, terms) {
  query <- sql_direct_query(data, "arrange")
  vars <- if (!is.null(query)) dbplyr::op_vars(query)
  if (is.null(query) || !margin_names_unique(vars)) {
    return(dplyr::arrange(data, !!!terms))
  }
  order <- c(lapply(unname(terms), sql_resolve_pronouns),
             dbplyr::op_sort(query))
  if (!inherits(query, "lazy_select_query") || !is.null(query$limit)) {
    query <- sql_layer(query, vars, lapply(vars, as.name), "select")
  }
  query$order_vars <- order
  query$order_by <- order
  data$lazy_query <- query
  data
}

# `data` without groups: `dplyr::ungroup(data)`.
sql_ungroup <- function(data) {
  query <- sql_own_query(data, c("ungroup", "group_by"))
  if (is.null(query)) {
    return(margin_ungroup(data))
  }
  if (length(query$group_vars) > 0L) {
    data$lazy_query$group_vars <- character()
  }
  data
}

# `data`, which holds no groups, grouped by the names `columns` of its own
# columns, or NULL where dbplyr's own `group_by()` and `summarise()` would not
# handle it.
sql_group_columns <- function(data, columns) {
  query <- sql_own_query(data, c("group_by", "summarise"))
  vars <- if (!is.null(query)) dbplyr::op_vars(query)
  if (is.null(query) || length(query$group_vars) > 0L ||
        !margin_names_unique(vars) || anyDuplicated(columns) ||
        !all(columns %in% vars)) {
    return(NULL)
  }
  data$lazy_query$group_vars <- as.character(columns)
  data
}

# The lazy query of `data` when dbplyr's own method for `verb` would handle it
# and it holds no groups; NULL otherwise.
sql_direct_query <- function(data, verb) {
  query <- sql_own_query(data, verb)
  if (length(query$group_vars) == 0L) query
}

# The lazy query of `data` when dbplyr's own method answers for it to each of
# the dplyr generics `verbs`; NULL otherwise.
sql_own_query <- function(data, verbs) {
  if (!inherits(data, "tbl_lazy") || inherits(data, "dtplyr_step")) {
    return(NULL)
  }
  # `$` on a lazy table is a dbplyr method that checks the name it is given.
  query <- .subset2(data, "lazy_query")
  if (sql_known_layer(query) && sql_plain_tbl(data, verbs, "dplyr")) {
    query
  }
}

# Whether `query` is of a class dbplyr is known to give a query, or the one
# `attach_grouping_sets_query()` gives, and holds only fields those are known to
# hold. This file and `R/sql-render.R` would drop a clause they do not know, and
# would nest a join they do not recognize.
sql_known_layer <- function(query) {
  inherits(query, paste0("lazy_", c(
    "base", "select", "multi_join", "rf_join", "semi_join", "set_op", "union",
    "grouping_sets"
  ), "_query")) && all(names(query) %in% c(
    "x", "y", "vars", "name", "group_vars", "order_vars", "frame",
    "select", "where", "group_by", "having", "order_by", "distinct", "limit",
    "select_operation", "unions", "joins", "table_names", "type", "by", "anti",
    "grouping_sets"
  ))
}

# Whether the lazy table `data` reaches dbplyr's own method for each of
# `generics` from `package`: no class ahead of `tbl_lazy` has one.
sql_plain_tbl <- function(data, generics, package) {
  classes <- class(data)
  classes <- classes[seq_len(match("tbl_lazy", classes) - 1L)]
  registry <- asNamespace(package)[[".__S3MethodsTable__."]]
  for (class in classes) {
    for (method in paste0(generics, ".", class)) {
      if (!is.null(registry[[method]]) ||
            exists(method, envir = globalenv(), mode = "function")) {
        return(FALSE)
      }
    }
  }
  TRUE
}

# Whether vctrs accepts `names` as unique, which dbplyr asks of the columns of
# a layer and tidyselect of the columns it returns. Of the names R reads as dot
# arguments, vctrs refuses only some. The three dots and the plain numbered ones
# are refused here, because the error vctrs raises for one is slow to build.
margin_names_unique <- function(names) {
  if (anyNA(names) || !all(nzchar(names)) || anyDuplicated(names)) {
    return(FALSE)
  }
  if (!has_dot_dot_name(names)) {
    return(TRUE)
  }
  dotted <- names[margin_dot_dot_names(names)]
  !any(grepl("^[.]{2}([.]$|[1-9])", dotted)) && tryCatch({
    vctrs::vec_as_names(dotted, repair = "check_unique")
    TRUE
  }, vctrs_error_names = function(cnd) FALSE)
}

# Whether `margin_dot_dot_names()` recognizes any of `names`. The test of their
# prefix spares other names its pattern.
has_dot_dot_name <- function(names) {
  any(startsWith(names, "..")) && any(margin_dot_dot_names(names))
}

# Column pronouns in package-written `expr` as the symbols dbplyr's partial
# evaluation leaves in their place.
sql_resolve_pronouns <- function(expr) {
  if (!is.call(expr)) {
    return(expr)
  }
  if (identical(expr[[1L]], quote(`[[`)) &&
        identical(expr[[2L]], quote(.data))) {
    return(as.name(expr[[3L]]))
  }
  for (i in seq_along(expr)[-1L]) {
    expr[[i]] <- sql_resolve_pronouns(expr[[i]])
  }
  expr
}

# Whether no expression in the named list `exprs` reads the output of an
# earlier one, so that they share one layer, and none drops a column.
sql_layer_independent <- function(exprs) {
  written <- character()
  for (i in seq_along(exprs)) {
    expr <- exprs[[i]]
    if (is.null(expr) ||
          (is.language(expr) && any(all.vars(expr) %in% written))) {
      return(FALSE)
    }
    written <- c(written, names(exprs)[[i]])
  }
  TRUE
}

# Whether `query` only passes columns through under their own names, so that a
# computed layer replaces its select list instead of nesting.
sql_projection_layer <- function(query) {
  inherits(query, "lazy_select_query") &&
    query$select_operation %in% c("select", "mutate") &&
    !isTRUE(query$distinct) &&
    all(vapply(query$select$expr, is.symbol, logical(1))) &&
    identical(vapply(query$select$expr, as.character, character(1)),
              query$select$name)
}

# Whether `query` is a select layer whose clauses hold column names alone.
sql_names_layer <- function(query) {
  inherits(query, "lazy_select_query") &&
    !identical(query$select_operation, "summarise") &&
    length(query$where) == 0L && length(query$group_by) == 0L &&
    length(query$having) == 0L && length(query$order_by) == 0L &&
    all(vapply(query$select$expr, is.symbol, logical(1)))
}

# `query` with its outputs selected, renamed and ordered as the named vector
# `columns` says; NULL where dbplyr's own `select()` has to decide.
sql_projection <- function(query, columns) {
  vars <- dbplyr::op_vars(query)
  outputs <- names(columns)
  columns <- unname(columns)
  at <- match(columns, vars)
  if (anyNA(at) || !margin_names_unique(vars) ||
        !margin_names_unique(outputs) || isTRUE(query$distinct)) {
    return(NULL)
  }
  if (identical(columns, vars) && identical(outputs, vars)) {
    return(query)
  }
  order <- sql_projected_order(dbplyr::op_sort(query), columns, outputs)
  if (is.null(order)) {
    return(NULL)
  }
  query$order_vars <- order[["terms"]]
  if (inherits(query, c("lazy_multi_join_query", "lazy_rf_join_query",
                        "lazy_semi_join_query"))) {
    if (inherits(query, "lazy_multi_join_query") && length(query$where) > 0L) {
      return(NULL)
    }
    query$vars <- vctrs::vec_slice(query$vars, at)
    query$vars$name <- outputs
    return(query)
  }
  if (!inherits(query, "lazy_select_query")) {
    return(sql_layer(query, outputs, lapply(columns, as.name), "select"))
  }
  if (length(query$order_by) > 0L) {
    computed <- query$select$name[!vapply(query$select$expr, is.symbol, NA)]
    ordered <- vapply(query$order_by, rlang::as_label, character(1))
    if (!all(intersect(computed, ordered) %in% columns)) {
      return(NULL)
    }
  }
  select <- lapply(unclass(query$select), `[`, at)
  query$select <- sql_select_rows(
    outputs, select$expr, select$group_vars, select$order_vars, select$frame
  )
  query
}

# The window order `order` of a query whose `columns` become `outputs`, as
# `list(terms = )`; NULL where dbplyr has to rewrite a term. dbplyr keeps the
# terms whose first column is selected.
sql_projected_order <- function(order, columns, outputs) {
  read <- lapply(order, all.vars)
  if (any(lengths(read) == 0L)) {
    return(NULL)
  }
  order <- order[vapply(read, `[[`, character(1), 1L) %in% columns]
  # dbplyr renames a function that shares a column's name with the column.
  names <- unlist(lapply(order, all.names))
  renamed <- outputs[match(names, columns)]
  if (all(is.na(renamed) | renamed == names)) list(terms = order)
}

# Whether `expr` is a column, a literal, or a call of the functions
# `sql_scalar_calls` names alone, holding no `sql()` text.
sql_scalar_expr <- function(expr) {
  if (!is.call(expr)) {
    return(!inherits(expr, "sql"))
  }
  all(as.character(expr[[1L]]) %in% sql_scalar_calls) &&
    all(vapply(as.list(expr)[-1L], sql_scalar_expr, logical(1)))
}

# `dbplyr::lazy_select_query(query)`: every column of `query` in a layer of its
# own.
sql_outer_layer <- function(query) {
  vars <- dbplyr::op_vars(query)
  if (!margin_names_unique(vars)) {
    return(dbplyr::lazy_select_query(query))
  }
  sql_layer(query, vars, lapply(vars, as.name), "select")
}

# A select layer over `query`, as `dbplyr::lazy_select_query()` builds one.
sql_layer <- function(query, names, exprs, operation, where = NULL) {
  order <- dbplyr::op_sort(query)
  frame <- dbplyr::op_frame(query)
  select <- if (identical(operation, "mutate")) {
    sql_layer_select(names, exprs, order, frame)
  } else {
    sql_layer_select(names, exprs)
  }
  dbplyr::lazy_query(
    "select", x = query, select = select, where = where, group_by = NULL,
    order_by = NULL, distinct = FALSE, limit = NULL,
    select_operation = operation, group_vars = dbplyr::op_grps(query),
    order_vars = order, frame = frame
  )
}

# The select list of one ungrouped layer, whose columns share an order and a
# frame.
sql_layer_select <- function(names, exprs, order = NULL, frame = NULL) {
  n <- length(names)
  sql_select_rows(names, exprs, rep(list(character()), n), rep(list(order), n),
                  rep(list(frame), n))
}

# A select list as dbplyr holds one: a row per output column.
sql_select_rows <- function(names, exprs, groups, orders, frames) {
  vctrs::new_data_frame(list(
    name = names, expr = exprs, group_vars = groups, order_vars = orders,
    frame = frames
  ), n = length(names), class = c("tbl_df", "tbl"))
}
