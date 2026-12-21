# The text of every `sql()` fragment in the rows of a lazy query's select list
# `select`, other than the rows `skip` names.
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
# as a bare word, in any ASCII case (ADR 0009, #1976).
sql_has_window <- function(sql) {
  sql <- sql_outside_quotes(sql)
  word <- "[[:alpha:]_][[:alnum:]_$]*"
  words <- unlist(regmatches(sql, gregexpr(word, sql, perl = TRUE)),
                  use.names = FALSE)
  "over" %in% sql_ascii_lower(words)
}

# The SQL texts `sql` with each single-quoted literal, comment and double-quoted
# identifier replaced by a space. Brackets and backquotes hide nothing.
sql_outside_quotes <- function(sql) {
  quoted <- "'(?:[^']|'')*'|--[^\\n]*|/\\*[\\s\\S]*?\\*/|\"(?:[^\"]|\"\")*\""
  gsub(quoted, " ", sql, perl = TRUE)
}
