# Boolean-word aliases are not retained in SQLite subqueries or CREATE TABLE AS.
# The caller supplies public names from a prepared live SQLite result.
sqlite_boolean_columns <- function(names) {
  names[sqlite_boolean_word(names)]
}

# Whether each of `names` is `TRUE` or `FALSE` in any ASCII case.
sqlite_boolean_word <- function(names) {
  sql_ascii_lower(names) %in% c("true", "false")
}

# Bind an executable input's known outputs by position before SQLite can
# normalize Boolean-word names in a subquery. The caller supplies fresh aliases;
# the CTE column list preserves source declarations without a schema read.
sqlite_boolean_input_relation <- function(data, aliases) {
  con <- dbplyr::remote_con(data)
  columns <- sqlite_boolean_names(margin_col_names(data), aliases)
  input <- dbplyr::sql_render(sql_quote_generated_columns(data))
  dplyr::tbl(con, sqlite_positional_relation(con, input, columns),
             vars = columns)
}

# Name the outputs of rendered SQLite `input` by position as `columns`, through
# a CTE whose name occurs nowhere in `input`. The caller supplies one name per
# output of `input`, and `where`, when given, as package-written SQL.
sqlite_positional_relation <- function(con, input, columns, where = NULL) {
  key <- sql_ascii_lower(as.character(input))
  suffix <- 1L
  name <- "marginplyr_boolean_source_1"
  while (grepl(name, key, fixed = TRUE)) {
    suffix <- suffix + 1L
    name <- paste0("marginplyr_boolean_source_", suffix)
  }
  quoted <- dbplyr::escape(dbplyr::ident(columns), con = con)
  relation <- dbplyr::escape(dbplyr::ident(name), con = con)
  dbplyr::sql(paste0(
    "WITH ", relation, " (", paste(quoted, collapse = ", "), ") AS (\n",
    input, "\n)\nSELECT ", paste(quoted, collapse = ", "), " FROM ", relation,
    if (!is.null(where)) paste0(" WHERE ", where)
  ))
}

# Expose public names through one inlinable projection over private outputs.
# Binary dbplyr verbs can consume either input without the result's S3 class.
# The caller holds a completed live SQLite Margin query with Boolean names.
sqlite_boolean_public_query <- function(result) {
  aliases <- sqlite_boolean_query_aliases(result)
  result <- sqlite_boolean_query(result, NULL, aliases, public = FALSE)
  # Direct execution uses the companion query; this graph delegates ordering.
  if (inherits(result$lazy_query, "lazy_select_query")) {
    result$lazy_query$order_by <- NULL
  }
  sqlite_boolean_projection(result, aliases)
}

# Restore public Boolean aliases over a privately named query or collapsed SQL.
# The alias map was allocated before the input acquired its private names.
sqlite_boolean_projection <- function(result, aliases) {
  public <- names(aliases)[aliases %in% dbplyr::op_vars(result$lazy_query)]
  result$lazy_query <- dbplyr::lazy_select_query(result$lazy_query)
  result <- dplyr::rename(result, dplyr::all_of(aliases[public]))
  class(result$lazy_query) <- c("lazy_margin_public_query",
                                class(result$lazy_query))
  result
}

# Keep the public projection symbolic until joins can inline it. Once built,
# keep it opaque so CTE flattening cannot lift its public Boolean aliases.
# The caller supplies a public projection over a privately named SQLite query.
#' @exportS3Method dbplyr::sql_build
#' @noRd
sql_build.lazy_margin_public_query <- function(op, con, ...,
                                               sql_options = NULL) {
  op <- sql_quote_generated_query(op)
  query <- NextMethod()
  sql <- dbplyr::sql_render(query, con = con, sql_options = sql_options)
  relation <- dplyr::tbl(con, sql, vars = dbplyr::op_vars(op))
  dbplyr::sql_build(relation, con = con, sql_options = sql_options)
}

# Render a root public projection without lifting its aliases into a CTE.
# Its built query is already opaque SQL, including any derived predicates.
#' @exportS3Method dbplyr::sql_render
#' @noRd
sql_render.lazy_margin_public_query <- function(query, con = NULL, ...,
                                                sql_options = NULL,
                                                subquery = FALSE, lvl = 0) {
  built <- dbplyr::sql_build(query, con = con, sql_options = sql_options)
  dbplyr::sql_render(built, con = con, ..., sql_options = sql_options,
                     subquery = subquery, lvl = lvl)
}

# Repair aliases at final rendering after ordinary verbs add query layers.
# The caller holds a derived live SQLite result; types and order stay delegated.
sqlite_boolean_derived_query <- function(result) {
  aliases <- sqlite_boolean_query_aliases(result)
  if (length(aliases) == 0L) {
    return(result)
  }
  result <- sqlite_boolean_query(result, source = NULL, aliases = aliases)
  sql_quote_generated_columns(result)
}

# Allocate Boolean-word aliases against every output in the traversable graph.
# The caller supplies a live SQLite result before any output has been renamed.
sqlite_boolean_query_aliases <- function(result) {
  columns <- sqlite_boolean_query_columns(result$lazy_query)
  boolean <- sqlite_boolean_columns(columns)
  stats::setNames(new_margin_internal_names(
    length(boolean), columns, prefix = "..marginplyr_boolean_",
    backend = grouping_backend(result)
  ), boolean)
}

# All output names in the select/union graph the alias rewrite can traverse.
# Include hidden intermediate outputs when allocating fresh private aliases.
sqlite_boolean_query_columns <- function(query) {
  columns <- dbplyr::op_vars(query)
  if (inherits(query, c("lazy_select_query", "lazy_union_query"))) {
    columns <- c(columns, sqlite_boolean_query_columns(query$x))
  }
  if (inherits(query, "lazy_union_query")) {
    columns <- c(columns, unlist(lapply(query$unions$table, function(table) {
      sqlite_boolean_query_columns(table$lazy_query)
    }), use.names = FALSE))
  }
  unique(columns)
}

# Keep Boolean-word outputs private below the outermost result projection.
# The source query remains untouched; aliases are allocated against all known
# source and result names. `public` leaves only the outermost aliases public.
sqlite_boolean_query <- function(result, source, aliases, public = TRUE) {
  rewrite <- function(query, public) {
    unchanged <- list(query = query, aliases = character())
    if (identical(query, source) ||
          !inherits(query, c("lazy_select_query", "lazy_union_query"))) {
      return(unchanged)
    }
    input <- rewrite(query$x, public && inherits(query, "lazy_union_query"))
    query$x <- input$query
    if (inherits(query, "lazy_union_query")) {
      query$unions$table <- lapply(query$unions$table, function(table) {
        table$lazy_query <- rewrite(table$lazy_query, public)$query
        table
      })
      return(sqlite_boolean_query_state(query, input$aliases))
    }
    query$select$expr <- lapply(query$select$expr, sqlite_boolean_reference,
                                aliases = input$aliases)
    for (field in c("where", "group_by", "order_by")) {
      query[[field]] <- lapply(query[[field]], sqlite_boolean_reference,
                               aliases = input$aliases)
    }
    query$select$group_vars <- lapply(
      query$select$group_vars, sqlite_boolean_names, aliases = input$aliases
    )
    query$select$order_vars <- lapply(query$select$order_vars, function(terms) {
      lapply(terms, sqlite_boolean_reference, aliases = input$aliases)
    })
    output_aliases <- aliases[intersect(names(aliases), query$select$name)]
    if (!public) {
      positions <- match(names(output_aliases), query$select$name)
      query$select$name[positions] <- unname(output_aliases)
    }
    sqlite_boolean_query_state(
      query, if (public) character() else output_aliases
    )
  }
  result$lazy_query <- rewrite(result$lazy_query, public)$query
  result
}

# Rewrite column references after their input acquired private aliases.
# The caller supplies dbplyr expressions after pronoun and lexical evaluation.
sqlite_boolean_reference <- function(expr, aliases) {
  if (is.symbol(expr) && as.character(expr) %in% names(aliases)) {
    return(rlang::sym(aliases[[as.character(expr)]]))
  }
  if (!is.call(expr) || length(expr) < 2L) {
    return(expr)
  }
  for (i in seq.int(2L, length(expr))) {
    expr[[i]] <- sqlite_boolean_reference(expr[[i]], aliases)
  }
  expr
}

# Rename known column names, leaving names absent from the alias map intact.
sqlite_boolean_names <- function(names, aliases) {
  positions <- match(names, names(aliases))
  names[!is.na(positions)] <- unname(aliases[positions[!is.na(positions)]])
  names
}

# Keep renamed query outputs aligned with dbplyr's grouping and window metadata.
# The caller supplies the alias map that the parent query must use.
sqlite_boolean_query_state <- function(query, aliases) {
  query$group_vars <- sqlite_boolean_names(query$group_vars, aliases)
  query$order_vars <- lapply(query$order_vars, sqlite_boolean_reference,
                             aliases = aliases)
  list(query = query, aliases = aliases)
}

sqlite_select_chain_names_word <- function(query, over_select = FALSE) {
  while (inherits(query, "lazy_select_query")) {
    counts <- if (over_select) {
      inherits(query$x, "lazy_select_query")
    } else {
      !sqlite_bare_table(query$x)
    }
    if (counts && sqlite_select_names_word(query)) {
      return(TRUE)
    }
    query <- query$x
  }
  FALSE
}

# Whether select layer `query` passes a Boolean-word input column through by
# name. dbplyr 2.6.0 writes a contiguous run of all its input's columns,
# unrenamed and in order, as the input's star instead (its unexported
# `select_use_star()`), except in a summary.
sqlite_select_names_word <- function(query) {
  select <- query$select
  reads <- vapply(select$expr, function(expr) {
    is.symbol(expr) && sqlite_boolean_word(as.character(expr))
  }, NA)
  input_vars <- dbplyr::op_vars(query$x)
  if (any(reads) && length(input_vars) > 0L &&
        !identical(query$select_operation, "summarise")) {
    at <- match(input_vars[[1L]], select$name) + seq_along(input_vars) - 1L
    if (!anyNA(at) && max(at) <= nrow(select) &&
          identical(select$name[at], input_vars) &&
          identical(select$expr[at], lapply(input_vars, as.name))) {
      reads[at] <- FALSE
    }
  }
  any(reads)
}

# Bind the source under `data`'s select layers by position where it sits, so
# the layers read its Boolean-word columns under private names (#1958). The
# caller holds a live SQLite input whose select layers name such a column, and
# supplies `aliases` for its Boolean-word outputs, which leave under them.
sqlite_boolean_source_in_place <- function(data, aliases, backend) {
  layers <- list()
  query <- data$lazy_query
  while (inherits(query, "lazy_select_query")) {
    layers <- c(layers, list(query))
    query <- query$x
  }
  # A word the layers rename or drop still needs a private name below them.
  used <- unique(c(unlist(lapply(layers, dbplyr::op_vars)),
                   dbplyr::op_vars(query), aliases))
  hidden <- setdiff(sqlite_boolean_columns(dbplyr::op_vars(query)),
                    names(aliases))
  aliases <- c(aliases, stats::setNames(new_margin_internal_names(
    length(hidden), used, prefix = "..marginplyr_input_", backend = backend
  ), hidden))
  bound <- aliases[intersect(names(aliases), dbplyr::op_vars(query))]
  source <- data
  source$lazy_query <- query
  source <- dplyr::rename(sqlite_boolean_input_relation(source, bound),
                          dplyr::all_of(bound))
  query <- source$lazy_query
  for (layer in rev(layers)) {
    layer$x <- query
    query <- layer
  }
  data$lazy_query <- query
  sqlite_boolean_query(data, NULL, aliases, public = FALSE)
}

# Whether lazy query `query` is a bare named table rather than a subquery.
sqlite_bare_table <- function(query) {
  inherits(query, "lazy_base_remote_query") && !inherits(query$x, "sql")
}

# Refuse a summary whose `sql()` text names one of `words` (ADR 0031, #1971).
# The caller holds one live SQLite branch's summary select list, before the
# adapter adds SQL of its own; `words` are the input's Boolean-word columns no
# grouping set holds, and `skip` names the rows the adapter owns.
check_sqlite_boolean_fragments <- function(select, words, skip = character()) {
  fragments <- character()
  find_sql <- function(expr) {
    if (inherits(expr, "sql")) {
      fragments <<- c(fragments, as.character(expr))
    } else if (is.call(expr)) {
      for (part in as.list(expr)) find_sql(part)
    }
  }
  for (index in which(!select$name %in% skip)) {
    find_sql(select$expr[[index]])
  }
  tokens <- unlist(lapply(fragments, sql_identifier_tokens), use.names = FALSE)
  named <- words[sql_ascii_lower(words) %in% sql_ascii_lower(tokens)]
  if (length(named) == 0L) {
    return(invisible(NULL))
  }
  abort_marginplyr(c(
    paste0(
      "A {.fn sql} fragment in a summary names {.var {(named)}}, a SQLite ",
      "column the summary reads through a derived table."
    ),
    i = paste0(
      "There SQLite reads the name as a Boolean literal or a string, not as ",
      "the column."
    ),
    i = paste0(
      "Read the column outside {.fn sql}, as in ",
      "{.code .data[[\"{named[[1L]]}\"]]}, or rename it before the Margin ",
      "verb."
    )
  ), class = "marginplyr_sqlite_boolean_fragment")
}

# The identifiers in SQL text `sql`: each bare word, and each double-quoted,
# backquoted or bracketed identifier without its quotes. Single-quoted
# literals and comments name nothing. An unterminated quote leaves the words
# after it bare, so they still count.
sql_identifier_tokens <- function(sql) {
  pattern <- paste0(
    "'(?:[^']|'')*'|--[^\\n]*|/\\*[\\s\\S]*?\\*/|",
    "\"(?:[^\"]|\"\")*\"|`(?:[^`]|``)*`|\\[[^\\]]*\\]|",
    "[[:alpha:]_][[:alnum:]_$]*"
  )
  tokens <- regmatches(sql, gregexpr(pattern, sql, perl = TRUE))[[1L]]
  tokens <- tokens[!grepl("^('|--|/\\*)", tokens)]
  quoted <- grepl("^[\"`[]", tokens)
  tokens[quoted] <- substr(tokens[quoted], 2L, nchar(tokens[quoted]) - 1L)
  tokens
}
