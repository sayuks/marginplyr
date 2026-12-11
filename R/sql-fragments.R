# The text of every `sql()` fragment in the rows of a lazy query's select list
# `select`, other than the rows `skip` names. A fragment held in a variable is
# a symbol in the caller's code and an `sql` leaf here, so this reads what
# dbplyr translated rather than the dots.
select_sql_fragments <- function(select, skip = character()) {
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
  fragments
}

# Whether any of the SQL texts `sql` holds a window clause: the keyword `OVER`
# as a bare word, in any ASCII case (ADR 0009, #1976). Single-quoted literals,
# comments and double-quoted identifiers hide it; brackets and backquotes do
# not, since DuckDB and PostgreSQL read brackets as list literals and
# subscripts.
sql_has_window <- function(sql) {
  pattern <- paste0(
    "'(?:[^']|'')*'|--[^\\n]*|/\\*[\\s\\S]*?\\*/|\"(?:[^\"]|\"\")*\"|",
    "[[:alpha:]_][[:alnum:]_$]*"
  )
  tokens <- unlist(regmatches(sql, gregexpr(pattern, sql, perl = TRUE)),
                   use.names = FALSE)
  "over" %in% sql_ascii_lower(tokens)
}
