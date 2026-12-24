# Code points beyond ASCII that DuckDB 1.5 and 2.0 read as whitespace between
# tokens, as measured there; every other character from U+0080 up is an
# identifier character in both.
duckdb_unicode_spaces <- c(
  0xa0, 0x2000:0x200b, 0x202f, 0x205f, 0x2060, 0x3000, 0xfeff
)

# PCRE fragments for those spaces and for the identifier characters DuckDB
# reads unquoted. A pattern using them starts with `(*UTF)`.
duckdb_unicode_space_class <- function() {
  paste0(sprintf("\\x{%x}", duckdb_unicode_spaces), collapse = "")
}
duckdb_identifier_pattern <- function() {
  wide <- paste0(
    "(?![", duckdb_unicode_space_class(), "])[\\x{80}-\\x{10ffff}]"
  )
  paste0("(?:[A-Za-z_]|", wide, ")(?:[A-Za-z0-9_$]|", wide, ")*")
}

# Whether each unquoted token is an identifier DuckDB reads unquoted.
duckdb_identifier_token <- function(tokens) {
  grepl(paste0("(*UTF)^", duckdb_identifier_pattern(), "$"), tokens,
        perl = TRUE)
}

# SQL lexical tokens for reader metadata guards, using ASCII identifier keys.
# Quoted values stay opaque and nested comments are discarded. A string
# continued across a line break, which DuckDB concatenates, is one token. A
# backtick span is a quoted identifier where duckdb_backtick_identifiers() says
# DuckDB reads it as one. SQL that is not valid UTF-8 after conversion is
# refused rather than read.
duckdb_metadata_tokens <- function(sql) {
  sql <- enc2utf8(sql)
  if (!all(validUTF8(sql))) abort_duckdb_unreadable_sql()
  # Whitespace holding a line break, optionally after a line comment.
  continue <- "(?:[ \\t\\f]*(?:--[^\\r\\n]*)?[\\r\\n])+[[:space:]]*"
  escaped <- "'(?:[^'\\\\]|\\\\.|'')*'"
  plain <- "'(?:[^']|'')*'"
  backtick <- duckdb_backtick_identifiers()
  pattern <- paste0(
    "(*UTF)(?s)",
    "(?<comment>/\\*(?:[^*/]|/(?!\\*)|\\*(?!/)|(?&comment))*\\*/)",
    "|--[^\\r\\n]*",
    "|[eE]", escaped, "(?:", continue, escaped, ")*",
    "|", plain, "(?:", continue, plain, ")*",
    "|(?<tag>\\$[A-Za-z_0-9]*\\$).*?\\k<tag>",
    '|"(?:[^"]|"")*"',
    if (backtick) "|`(?:[^`]|``)*`",
    "|", duckdb_identifier_pattern(),
    "|:=|[^[:space:]", duckdb_unicode_space_class(), "]"
  )
  tokens <- regmatches(sql, gregexpr(pattern, sql, perl = TRUE))[[1L]]
  tokens <- tokens[!startsWith(tokens, "/*") & !startsWith(tokens, "--")]
  continued <- grepl("^[eE]?'", tokens) & grepl("[\\r\\n]", tokens, perl = TRUE)
  tokens[continued] <- vapply(tokens[continued], function(token) {
    prefix <- if (grepl("^[eE]", token)) "e" else ""
    piece <- paste0("(?s)^", if (nzchar(prefix)) escaped else plain)
    rest <- substring(token, nchar(prefix) + 1L)
    contents <- character()
    while (nzchar(rest)) {
      end <- attr(regexpr(piece, rest, perl = TRUE), "match.length")
      contents <- c(contents, substring(rest, 2L, end - 1L))
      rest <- sub(paste0("^", continue), "", substring(rest, end + 1L),
                  perl = TRUE)
    }
    paste0(prefix, "'", paste(contents, collapse = ""), "'")
  }, character(1), USE.NAMES = FALSE)
  # An unterminated backtick is a one-character token, not an identifier.
  quoted <- startsWith(tokens, '"') |
    (backtick & startsWith(tokens, "`") & nchar(tokens) > 1L)
  tokens[quoted] <- vapply(tokens[quoted], function(token) {
    delimiter <- substring(token, 1L, 1L)
    gsub(strrep(delimiter, 2L), delimiter,
         substring(token, 2L, nchar(token) - 1L), fixed = TRUE)
  }, character(1), USE.NAMES = FALSE)
  structure(sql_ascii_lower(tokens), quoted = quoted)
}

# Whether the loaded DuckDB reads a backtick span as a quoted identifier. 2.0's
# tokenizer does; 1.5's lexes a backtick as an operator character, so the
# span's contents are SQL there. A session links the one engine its duckdb
# package carries, under that package's version.
duckdb_backtick_identifiers <- function() {
  # The namespace names its version without a read of its DESCRIPTION.
  numeric_version(getNamespaceVersion("duckdb")) >= "2.0.0"
}

# Remove only parentheses enclosing a complete token expression.
duckdb_metadata_unwrap <- function(tokens) {
  while (length(tokens) > 2L && tokens[[1L]] == "(" &&
           utils::tail(tokens, 1L) == ")") {
    depth <- cumsum((tokens == "(") - (tokens == ")"))
    if (any(depth[-length(depth)] == 0L) || utils::tail(depth, 1L) != 0L) break
    tokens <- tokens[-c(1L, length(tokens))]
  }
  tokens
}

# The case-folded tokens a reader option counts as false or true, whether a
# stored view holds it as a cast of a quoted string or a query spells it
# directly (#1668).
duckdb_false_literals <- c("false", "'false'", "'f'")
duckdb_true_literals <- c("true", "'true'", "'t'")

# Recognize stored-view literal reader arguments without evaluating them.
# The caller has already ruled out macros in this view's function heads.
duckdb_stored_reader_arg <- function(arg) {
  arg <- duckdb_metadata_unwrap(arg)
  if (length(arg) < 3L || !arg[[2L]] %in% c("=", ":=")) return(arg)
  value <- duckdb_metadata_unwrap(arg[-c(1L, 2L)])
  if (length(value) == 6L &&
        identical(value[c(1L, 2L, 4L, 5L, 6L)],
                  c("cast", "(", "as", "boolean", ")"))) {
    literal <- value[[3L]]
    if (literal %in% duckdb_false_literals) value <- "false"
    if (literal %in% duckdb_true_literals) value <- "true"
  }
  duckdb_reader_schema_arg(c(arg[1:2], value))
}

# Rewrite a `columns` argument spelled as a struct_pack() call into the struct
# literal it builds; leave any other argument unchanged. The caller's scan
# refuses a macro that replaces struct_pack().
duckdb_reader_schema_arg <- function(arg) {
  if (length(arg) < 3L || arg[[1L]] != "columns" ||
        !arg[[2L]] %in% c("=", ":=")) {
    return(arg)
  }
  value <- arg[-c(1L, 2L)]
  open <- match("(", value)
  heads <- list("struct_pack", c("main", ".", "struct_pack"),
                c("system", ".", "main", ".", "struct_pack"))
  if (!is.na(open) && utils::tail(value, 1L) == ")" &&
        any(vapply(heads, identical, logical(1),
                   value[seq_len(open - 1L)]))) {
    entries <- value[seq.int(open + 1L, length(value) - 1L)]
    entries[entries == ":="] <- ":"
    value <- c("{", entries, "}")
  }
  c(arg[1:2], value)
}

# Count columns in a literal CSV or JSON schema; expressions leave the count
# unknown. DuckDB's JSON BindReader disables type inference for these columns
# and also resolves automatic record inference when more than one column is
# supplied.
duckdb_reader_schema_size <- function(arg) {
  if (length(arg) < 7L || arg[[1L]] != "columns" ||
        !arg[[2L]] %in% c("=", ":=") || arg[[3L]] != "{" ||
        utils::tail(arg, 1L) != "}") {
    return(0L)
  }
  entries <- arg[seq.int(4L, length(arg) - 1L)]
  if ((length(entries) + 1L) %% 4L != 0L) {
    return(0L)
  }
  starts <- seq.int(1L, length(entries), by = 4L)
  valid <- vapply(starts, function(i) {
    entries[[i + 1L]] == ":" &&
      grepl("^'([^']|'')*'$", entries[[i + 2L]]) &&
      (i == 1L || entries[[i - 1L]] == ",")
  }, logical(1))
  if (all(valid)) length(starts) else 0L
}

# Return multipart relation names outside locally bound CTE references.
# Scalar function arguments have their own scope and do not name relations.
# The positions attribute retains source starts before CTE filtering.
duckdb_metadata_relations <- function(tokens, functions = FALSE) {
  bindings <- duckdb_metadata_ctes(tokens)
  query_starts <- attr(bindings, "query_starts")
  frames <- list(list(
    query = TRUE, table = FALSE, expect = FALSE, start = TRUE
  ))
  relations <- integer()
  quoted <- attr(tokens, "quoted")
  # PIVOT_WIDER and PIVOT_LONGER are DuckDB's synonyms for PIVOT and UNPIVOT.
  sources <- c("from", "pivot", "pivot_wider", "unpivot", "pivot_longer")
  # SUMMARIZE, DESCRIBE and SHOW bind their source to report its columns.
  statements <- c("table", "summarize", "describe", "show")
  identifier <- duckdb_identifier_token(tokens)
  for (i in seq_along(tokens)) {
    token <- tokens[[i]]
    n <- length(frames)
    frame <- frames[[n]]
    # WITH's final definition precedes the main query's TABLE/SELECT position.
    if (i %in% query_starts) frame$start <- TRUE
    qualified <- identifier[[i]] &&
      ((i > 1L && tokens[[i - 1L]] == "." && !quoted[[i - 1L]]) ||
         (frame$expect && i < length(tokens) &&
            tokens[[i + 1L]] == "." && !quoted[[i + 1L]]))
    # Consume quoted and qualified names before SQL scope handling.
    if (quoted[[i]] || qualified) {
      if (frame$expect) relations <- c(relations, i)
      frame$expect <- frame$start <- FALSE
      frames[[n]] <- frame
      next
    }
    # ONLY/LATERAL prefix a source without supplying the relation itself.
    if (frame$expect && token %in% c("only", "lateral")) next
    # TABLE after SUMMARIZE, DESCRIBE or SHOW names the same source as
    # without it.
    if (frame$expect && token == "table" && i > 1L &&
          tokens[[i - 1L]] %in% c("summarize", "describe", "show") &&
          !quoted[[i - 1L]]) next
    if (token == "(") {
      frames[[n]]$expect <- FALSE
      frames[[n + 1L]] <- list(
        query = FALSE, table = frame$expect, expect = frame$expect, start = TRUE
      )
      next
    }
    if (token == ")" && n > 1L) {
      frames[[n]] <- NULL
      next
    }
    if (token == "select" || (token %in% c("with", "values") && frame$start)) {
      frame$query <- TRUE
      frame$table <- frame$expect <- FALSE
    } else if ((token %in% sources && (frame$query || frame$start)) ||
                 (token %in% statements && frame$start) ||
                 (token == "join" && frame$table)) {
      frame$table <- frame$expect <- TRUE
    } else if (token %in% c(
      "where", "group", "having", "qualify", "order", "limit", "offset",
      "union", "intersect", "except", "on", "using"
    )) {
      frame$expect <- FALSE
      # ON ends a join condition's source position, not its enclosing FROM.
      if (!token %in% c("on", "using")) frame$table <- FALSE
    } else if (token == "," && frame$table) {
      frame$expect <- TRUE
    } else if (frame$expect) {
      relations <- c(relations, i)
      frame$expect <- FALSE
    }
    # A set operation's quantifier and BY NAME precede its next operand.
    frame$start <- token %in% c("union", "intersect", "except") ||
      (frame$start && token %in% c("all", "distinct", "by", "name"))
    frames[[n]] <- frame
  }
  positions <- relations
  relations <- relations[!vapply(relations, function(position) {
    parts <- duckdb_relation_parts(tokens, position, functions)
    length(parts) == 1L && !isTRUE(attr(parts, "function")) &&
      any(vapply(bindings, function(binding) {
        parts[[1L]] == binding$name && position >= binding$start &&
          position <= binding$end
      }, logical(1)))
  }, logical(1))]
  paths <- lapply(relations, function(position) {
    duckdb_relation_parts(tokens, position, functions)
  })
  structure(paths[lengths(paths) > 0L], positions = positions)
}

# Find each CTE's visible interval within its enclosing SQL scope. A normal
# CTE becomes visible after its definition; under RECURSIVE it is also
# visible in its recursive term, after the body's top-level UNION.
# Retain token positions of main-query starts and CTE column declarations.
duckdb_metadata_ctes <- function(tokens) {
  quoted <- attr(tokens, "quoted")
  opens <- which(tokens == "(" & !quoted)
  closes <- which(tokens == ")" & !quoted)
  depth <- cumsum((tokens == "(" & !quoted) - (tokens == ")" & !quoted))
  end_of <- function(start) {
    ends <- closes[closes > start & depth[closes] == depth[[start]] - 1L]
    if (length(ends)) ends[[1L]] else length(tokens) + 1L
  }
  bindings <- list()
  query_starts <- integer()
  column_declarations <- integer()
  for (start in which(tokens == "with" & !quoted)) {
    parents <- opens[opens < start & vapply(opens, end_of, integer(1)) > start]
    scope_end <- if (length(parents)) end_of(utils::tail(parents, 1L)) else
      length(tokens) + 1L
    position <- start + 1L
    recursive <- position <= length(tokens) && tokens[[position]] == "recursive"
    if (recursive) position <- position + 1L
    while (position < scope_end) {
      name <- if (quoted[[position]]) tokens[[position]] else
        duckdb_reader_relation_path(tokens[[position]])
      position <- position + 1L
      if (position < scope_end && tokens[[position]] == "(" &&
            !quoted[[position]]) {
        column_declarations <- c(column_declarations, position - 1L)
        position <- end_of(position) + 1L
      }
      # A recursive CTE's USING KEY column list precedes AS.
      if (position + 2L < scope_end && !any(quoted[position + 0:2]) &&
            identical(tokens[position + 0:2], c("using", "key", "("))) {
        position <- end_of(position + 2L) + 1L
      }
      if (position >= scope_end || tokens[[position]] != "as" ||
            quoted[[position]]) break
      position <- position + 1L
      if (position < scope_end && tokens[[position]] == "not") {
        position <- position + 1L
      }
      if (position < scope_end && tokens[[position]] == "materialized") {
        position <- position + 1L
      }
      if (position >= scope_end || tokens[[position]] != "(" ||
            quoted[[position]]) break
      end <- end_of(position)
      unions <- which(tokens == "union" & !quoted & depth == depth[[position]])
      unions <- unions[unions > position & unions < end]
      start_at <- if (recursive && length(unions)) unions[[1L]] else end + 1L
      bindings[[length(bindings) + 1L]] <- list(
        name = name, start = start_at, end = scope_end - 1L
      )
      position <- end + 1L
      if (position >= scope_end || tokens[[position]] != "," ||
            quoted[[position]]) break
      position <- position + 1L
    }
    query_starts <- c(query_starts, position)
  }
  structure(bindings, query_starts = query_starts,
            column_declarations = column_declarations)
}

# Decode a captured reader relation spelling without asking DuckDB to bind it.
# Escape strings permit hexadecimal and octal bytes within a filename suffix.
duckdb_reader_relation_path <- function(token) {
  if (grepl("^\\$[a-z_0-9]*\\$", token)) {
    return(sub(
      "(?s)^\\$([a-z_0-9]*)\\$(.*)\\$\\1\\$$", "\\2", token, perl = TRUE
    ))
  }
  if (!startsWith(token, "e'")) {
    return(if (startsWith(token, "'")) {
      gsub("''", "'", substring(token, 2L, nchar(token) - 1L), fixed = TRUE)
    } else {
      token
    })
  }
  path <- substring(token, 3L, nchar(token) - 1L)
  path <- gsub("''", "'", path, fixed = TRUE)
  positions <- gregexpr(
    "\\\\(?:[0-7]{1,3}|x[0-9a-f]{1,2}|.)", path, perl = TRUE
  )
  escapes <- regmatches(path, positions)[[1L]]
  regmatches(path, positions) <- list(vapply(escapes, function(escape) {
    value <- substring(escape, 2L)
    if (grepl("^x[0-9a-f]+$", value)) {
      intToUtf8(strtoi(substring(value, 2L), base = 16L))
    } else if (grepl("^[0-7]", value)) {
      intToUtf8(strtoi(value, base = 8L))
    } else {
      switch(value, n = "\n", r = "\r", t = "\t", b = "\b", f = "\f", value)
    }
  }, character(1)))
  sql_ascii_lower(path)
}

# Decode the qualified name beginning at a captured relation position.
# Function heads are optionally marked for view admission rather than excluded.
duckdb_relation_parts <- function(tokens, position, functions = FALSE) {
  quoted <- attr(tokens, "quoted")
  last <- position
  while (last + 2L <= length(tokens) && tokens[[last + 1L]] == "." &&
           !quoted[[last + 1L]]) {
    part <- tokens[[last + 2L]]
    if (!quoted[[last + 2L]] && !duckdb_identifier_token(part) &&
          !grepl("^e?'|^\\$[a-z_0-9]*\\$", part)) break
    last <- last + 2L
  }
  function_head <- last < length(tokens) && tokens[[last + 1L]] == "(" &&
    !quoted[[last + 1L]]
  if (function_head && !functions) {
    return(character())
  }
  parts <- vapply(seq.int(position, last, by = 2L), function(i) {
    if (quoted[[i]]) tokens[[i]] else duckdb_reader_relation_path(tokens[[i]])
  }, character(1))
  if (functions) attr(parts, "function") <- function_head
  parts
}

# Capture catalog names and the configured search path without binding any
# caller relation. This resolves filename fallback, not a second typed snapshot.
duckdb_metadata_catalog <- function(con) {
  # System qualification keeps caller macros outside this metadata query.
  sql <- dbplyr::sql(paste(
    "SELECT database_name, schema_name, table_name AS relation_name,",
    "'table' AS kind, NULL::VARCHAR AS definition,",
    "system.main.current_database() AS default_database,",
    "system.main.current_setting('search_path') AS search_path",
    "FROM system.main.duckdb_tables() UNION ALL",
    "SELECT database_name, schema_name, view_name, 'view', sql,",
    "system.main.current_database(),",
    "system.main.current_setting('search_path')",
    "FROM system.main.duckdb_views() UNION ALL",
    "SELECT database_name, schema_name, function_name, function_type,",
    "macro_definition,",
    "system.main.current_database(),",
    "system.main.current_setting('search_path')",
    "FROM system.main.duckdb_functions()",
    "WHERE function_type IN ('macro', 'table_macro') UNION ALL",
    "SELECT NULL, NULL, keyword_name, 'keyword', keyword_category,",
    "system.main.current_database(),",
    "system.main.current_setting('search_path')",
    "FROM system.main.duckdb_keywords()"
  ))
  catalog <- with_sent_query(
    "relation_catalog", sql, DBI::dbGetQuery(con, sql)
  )
  # duckdb_register() keeps each frame alive as a `_registered_df_<name>`
  # attribute of the connection pointer; its temp.main view has no SQL.
  registered <- sub("^_registered_df_", "", grep(
    "^_registered_df_", names(attributes(con@conn_ref)), value = TRUE
  ))
  unstored <- catalog$kind %in% "view" &
    catalog$database_name %in% "temp" & catalog$schema_name %in% "main" &
    (is.na(catalog$definition) | !nzchar(catalog$definition))
  catalog$registered <- unstored & catalog$relation_name %in% registered
  # duckplyr's as_tbl() names the view it binds `as_tbl_duckplyr_<id>`; the
  # prefix is duckplyr's own, so a view it does not name stays refused.
  catalog$duckplyr_view <- unstored &
    grepl("^as_tbl_duckplyr_", catalog$relation_name)
  catalog$duckplyr_macro <- duckdb_duckplyr_macros(catalog)
  if (nrow(catalog) > 0L) {
    attr(catalog, "marginplyr_keys") <- duckdb_catalog_keys(catalog)
  }
  catalog
}

# Which rows of a catalog snapshot are the scalar macros duckplyr defines on
# its connection: a name and stored definition matching one of
# `duckplyr:::duckplyr_macros` as DuckDB stores it (ADR 0020). That object is
# not exported, so a missing or reshaped one matches nothing. A session that
# has not loaded duckplyr holds no connection duckplyr defined them on.
duckdb_duckplyr_macros <- function(catalog) {
  candidates <- catalog$kind %in% "macro" &
    !catalog$database_name %in% "system"
  if (!any(candidates) || !isNamespaceLoaded("duckplyr")) {
    return(logical(nrow(catalog)))
  }
  # A time limit is accepted as the fallback: only a read of a loaded
  # namespace runs here (`design/architecture.md`, *Exit actions and
  # interrupt suspension*).
  macros <- tryCatch(
    utils::getFromNamespace("duckplyr_macros", "duckplyr"),
    error = function(cnd) NULL
  )
  if (!is.character(macros) || is.null(names(macros)) || anyNA(macros) ||
        !any(catalog$relation_name[candidates] %in% names(macros))) {
    return(logical(nrow(catalog)))
  }
  stored <- duckdb_stored_macros(macros)
  if (is.null(stored)) {
    return(logical(nrow(catalog)))
  }
  candidates & vctrs::vec_in(
    catalog[c("relation_name", "definition")], stored
  )
}

# `macros`, named bodies as duckplyr writes them, in the normalized text
# DuckDB stores as a macro's definition. They are defined as duckplyr defines
# them, in a private in-memory database rather than on the caller's
# connection; NULL when that fails, except by R's time limit, which is
# re-signalled.
duckdb_stored_macros <- function(macros) {
  tryCatch({
    con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE, config = list(
      autoinstall_known_extensions = "false"
    )))
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    for (i in seq_along(macros)) {
      DBI::dbExecute(con, paste0(
        "CREATE MACRO \"", names(macros)[[i]], "\"", macros[[i]]
      ))
    }
    DBI::dbGetQuery(con, paste(
      "SELECT function_name AS relation_name, macro_definition AS definition",
      "FROM duckdb_functions() WHERE function_type = 'macro'",
      "AND database_name = current_database()"
    ))
  }, error = function(cnd) unless_time_limit(cnd, NULL))
}

# Resolve one captured multipart name against catalog-only metadata. DuckDB's
# search path includes temp.main, its configured entries, then default main.
# The caller supplies this operation's duckdb_metadata_catalog() result.
duckdb_metadata_catalog_match <- function(parts, catalog, namespace = NULL,
                                          kinds = c("table", "view")) {
  if (!nrow(catalog) || length(parts) > 3L) return(integer())
  keys <- duckdb_catalog_keys(catalog)
  rows <- which(keys$relation_name == parts[[length(parts)]] &
                  catalog$kind %in% kinds)
  if (length(rows) == 0L) return(integer())
  default <- keys$default
  view_paths <- if (!is.null(namespace) &&
                      !namespace[[1L]] %in% c("temp", "system")) {
    view_db <- sql_ascii_lower(namespace[[1L]])
    # Binding a stored view, DuckDB 1.5 and 2.0 resolve a function or table
    # macro in the view's catalog's main schema after the view's own schema;
    # a table or view is not resolved there.
    c(list(sql_ascii_lower(namespace)),
      if (any(kinds %in% c("macro", "table_macro"))) list(c(view_db, "main")),
      list(c(view_db, "")))
  } else {
    list()
  }
  paths <- c(list(c("temp", "main")), view_paths, keys$configured,
             list(c(default, "main"), c("system", "main"),
                  c("system", "pg_catalog")))
  if (length(parts) == 3L) {
    paths <- list(parts[1:2])
  } else if (length(parts) == 2L) {
    prefix <- parts[[1L]]
    # Two-part names can qualify a schema or an attached database.
    if (prefix %in% keys$database_name) {
      paths <- Filter(function(path) {
        path[[1L]] == prefix && nzchar(path[[2L]])
      }, paths)
      if (!length(paths)) paths <- list(c(prefix, "main"))
    } else {
      paths <- Filter(function(path) path[[2L]] %in% c(prefix, ""), paths)
      paths <- lapply(paths, function(path) c(path[[1L]], prefix))
      if (!length(paths)) paths <- list(c(default, prefix))
      # DuckDB's own catalog answers last, for a schema only it holds:
      # `information_schema`.
      paths <- c(paths, list(c("system", prefix)))
    }
  }
  for (path in paths) {
    matched <- rows[which(keys$database_name[rows] == path[[1L]] &
                            keys$schema_name[rows] == path[[2L]])]
    if (length(matched)) return(matched[[1L]])
  }
  integer()
}

# The names of a duckdb_metadata_catalog() snapshot as DuckDB compares them,
# and its configured search path as database and schema pairs. The snapshot
# carries them; one with rows added or removed since has them derived again.
duckdb_catalog_keys <- function(catalog) {
  keys <- attr(catalog, "marginplyr_keys", exact = TRUE)
  if (!is.null(keys) && length(keys$relation_name) == nrow(catalog)) {
    return(keys)
  }
  default <- sql_ascii_lower(catalog$default_database[[1L]])
  tokens <- duckdb_metadata_tokens(sql_ascii_lower(catalog$search_path[[1L]]))
  separators <- which(tokens == "," & !attr(tokens, "quoted"))
  starts <- c(1L, separators + 1L)
  ends <- c(separators - 1L, length(tokens))
  configured <- if (length(tokens)) lapply(seq_along(starts), function(i) {
    path <- tokens[seq.int(starts[[i]], ends[[i]])]
    path <- path[seq.int(1L, length(path), by = 2L)]
    if (length(path) == 1L) c(default, path) else path
  }) else list()
  c(
    lapply(catalog[c("database_name", "schema_name", "relation_name")],
           sql_ascii_lower),
    list(default = default, configured = configured)
  )
}

# Which rows of a duckdb_metadata_catalog() snapshot are macros or table macros
# a caller defined, rather than DuckDB's own in database `system` or
# duckplyr's.
duckdb_caller_macros <- function(catalog) {
  catalog$kind %in% c("macro", "table_macro") &
    !catalog$database_name %in% "system" & !catalog$duckplyr_macro
}

# Whether catalog row `index`, a call's first macro match, expands without
# reaching source work: one of DuckDB's or duckplyr's scalar macros while the
# snapshot holds no caller macro its body could resolve to (ADR 0020). Its
# arguments are authored text the caller's scan still checks.
duckdb_inert_macro <- function(index, catalog) {
  catalog$kind[[index]] == "macro" &&
    (catalog$database_name[[index]] %in% "system" ||
       catalog$duckplyr_macro[[index]]) &&
    !any(duckdb_caller_macros(catalog))
}

# DuckDB binds an unresolved bare column reference with one of these names
# as a call to the mapped function, which a caller macro can replace.
duckdb_value_functions <- c(
  current_catalog = "current_catalog", current_date = "current_date",
  current_role = "current_role", current_schema = "current_schema",
  current_user = "current_user", session_user = "session_user",
  user = "user", current_time = "get_current_time",
  current_timestamp = "get_current_timestamp",
  localtime = "current_localtime", localtimestamp = "current_localtimestamp"
)

# The name parts that the call head at token `head`, whose `(` follows it, or
# a bare value-function name there can resolve to as a function.
duckdb_head_candidates <- function(tokens, head) {
  quoted <- attr(tokens, "quoted")
  name <- if (quoted[[head]]) tokens[[head]] else
    duckdb_reader_relation_path(tokens[[head]])
  if (duckdb_call_head(tokens, head)) {
    first <- head
    while (first > 2L && tokens[[first - 1L]] == "." &&
             !quoted[[first - 1L]]) first <- first - 2L
    # DuckDB binds `x.m()` as `m(x)` when `x` names no catalog or schema, so
    # the bare name is resolved as well as the qualified one.
    list(duckdb_relation_parts(tokens, first, functions = TRUE), name)
  } else if (name %in% names(duckdb_value_functions)) {
    list(duckdb_value_functions[[name]])
  }
}

# Whether token `head` is followed by an unquoted `(`.
duckdb_call_head <- function(tokens, head) {
  head < length(tokens) && tokens[[head + 1L]] == "(" &&
    !attr(tokens, "quoted")[[head + 1L]]
}

# Whether the macro at catalog row `index` may reach source work: TRUE for a
# caller's macro or any table macro, whose body this does not read, and for one
# of DuckDB's own scalar macros whose stored definition calls or names a
# function that reaches one of those. A system macro's free names resolve in
# the caller's search path and, inside a stored view, the view's `namespace`;
# every overload sharing the row's name is checked.
duckdb_macro_reaches_caller <- function(index, catalog, namespace = NULL,
                                        seen = integer()) {
  if (duckdb_caller_macros(catalog)[[index]] ||
        catalog$kind[[index]] != "macro") {
    return(TRUE)
  }
  overloads <- which(
    catalog$database_name %in% catalog$database_name[[index]] &
      catalog$schema_name %in% catalog$schema_name[[index]] &
      catalog$relation_name %in% catalog$relation_name[[index]] &
      catalog$kind %in% "macro"
  )
  seen <- c(seen, overloads)
  for (overload in overloads) {
    body <- duckdb_metadata_tokens(catalog$definition[[overload]])
    calls <- Filter(function(i) duckdb_call_head(body, i), seq_along(body))
    for (head in c(calls, duckdb_value_function_heads(body))) {
      for (parts in duckdb_head_candidates(body, head)) {
        macro <- duckdb_metadata_catalog_match(
          parts, catalog, namespace, kinds = c("macro", "table_macro")
        )
        if (length(macro) && !macro %in% seen &&
              duckdb_macro_reaches_caller(macro, catalog, namespace, seen)) {
          return(TRUE)
        }
      }
    }
  }
  FALSE
}

# Whether the call head at token `head` can bind a macro that is not inert,
# or a bare value-function name there can reach a caller macro, given this
# operation's catalog snapshot and the stored view `namespace` if any. A
# column of that name in scope binds instead, which this scan cannot see.
duckdb_head_reaches_macro <- function(tokens, head, catalog, namespace = NULL) {
  call <- duckdb_call_head(tokens, head)
  any(vapply(duckdb_head_candidates(tokens, head), function(parts) {
    macro <- duckdb_metadata_catalog_match(
      parts, catalog, namespace, kinds = c("macro", "table_macro")
    )
    length(macro) > 0L && if (call) {
      !duckdb_inert_macro(macro, catalog)
    } else {
      duckdb_macro_reaches_caller(macro, catalog, namespace)
    }
  }, logical(1)))
}

# Positions of bare value-function names that DuckDB can bind as calls: not
# followed by `(`, not qualifying or qualified by `.`, and not an AS alias.
duckdb_value_function_heads <- function(tokens) {
  quoted <- attr(tokens, "quoted")
  unquoted <- function(offset, token) {
    at <- seq_along(tokens) + offset
    inside <- at >= 1L & at <= length(tokens)
    hit <- logical(length(tokens))
    hit[inside] <- tokens[at[inside]] == token & !quoted[at[inside]]
    hit
  }
  which(tokens %in% names(duckdb_value_functions) &
          !unquoted(1L, "(") & !unquoted(1L, ".") & !unquoted(-1L, ".") &
          !unquoted(-1L, "as"))
}

# Functions and table functions DuckDB binds from syntax with no call head:
# literal constructors, keyword forms, UNPIVOT, a Parquet file named as a
# relation, and `duckdb_log_contexts` and `row_number`, which DuckDB's
# `duckdb_logs()` binds by name. A caller macro of such a name replaces the
# function wherever that syntax stands, which a head scan cannot see.
# `test-duckdb-implicit-reach.R` holds the names against what DuckDB 1.5 and
# 2.0 reach, and names the ones it cannot measure. Operators are decided by
# duckdb_operator_name() instead, and the statements of
# `duckdb_rewritten_statements` by their keyword.
duckdb_implicit_functions <- c(
  "count_star", "list_value", "struct_pack", "row", "map", "date_part",
  "timezone", "ltrim", "rtrim", "regexp_full_match", "like_escape",
  "ilike_escape", "not_like_escape", "not_ilike_escape", "list_apply",
  "list_filter", "struct_extract", "contains", "array_agg", "to_millennia",
  "to_centuries", "to_decades", "to_years", "to_quarters", "to_months",
  "to_weeks", "to_days", "to_hours", "to_minutes", "to_seconds",
  "to_milliseconds", "to_microseconds", "trunc", "factorial", "!__postfix",
  "regexp_matches", "unpivot_list", "parquet_scan", "duckdb_log_contexts",
  "row_number"
)

# Keywords of the statements DuckDB rewrites into a query over functions of
# its own choosing (ADR 0020). `desc` is DuckDB's spelling of `describe`.
duckdb_rewritten_statements <- c("show", "describe", "desc", "summarize")

# Whether `tokens` hold a rewritten statement while a caller macro exists for
# its query to reach. The three reserved words stand for something else only
# as an alias after `as` or as a qualified name; `desc` is also a sort
# direction, so it counts where a statement can start: first, after `(`, or
# after a set operator. Reads this operation's catalog snapshot only where a
# statement is found.
duckdb_rewrite_reaches_macro <- function(tokens, catalog) {
  quoted <- attr(tokens, "quoted")
  # The unquoted token `back` places before each of `at`, or "" before the
  # first.
  previous <- function(at, back = 1L) {
    from <- at - back
    ifelse(from >= 1L & !quoted[pmax(1L, from)], tokens[pmax(1L, from)], "")
  }
  reserved <- which(tokens %in% setdiff(duckdb_rewritten_statements, "desc") &
                      !quoted)
  described <- which(tokens == "desc" & !quoted)
  # Whether a set operator stands `back` tokens before each `desc`. The word
  # is an ordinary name after `as` or `.`, as the reserved three are.
  operator <- function(back) {
    previous(described, back) %in% c("union", "except", "intersect") &
      !previous(described, back + 1L) %in% c("as", ".")
  }
  # UNION, UNION ALL, UNION BY NAME and UNION ALL BY NAME.
  after_operator <- operator(1L) |
    (previous(described) %in% c("all", "distinct") & operator(2L)) |
    (previous(described) == "name" & previous(described, 2L) == "by" &
       (operator(3L) | operator(4L)))
  statement <- !all(previous(reserved) %in% c("as", ".")) ||
    any(described == 1L | previous(described) == "(" | after_operator)
  statement && any(duckdb_caller_macros(catalog()))
}

# Whether each of `names` consists only of operator characters. DuckDB binds
# an operator token it has no rule of its own for as the function of that
# name, so a caller can name a macro any such token reaches (ADR 0020).
duckdb_operator_name <- function(names) {
  grepl("^[-+*/<>=~!@#%^&|`?]+$", names)
}

# Table functions that bind a statement passed as a value, as SQL text or in
# the json extension's serialized form, refused by name in authored SQL and in
# stored views alike (ADR 0020). Other table functions are admitted; macros and
# inferring readers are refused by their own checks.
duckdb_opaque_table_functions <- c(
  "query", "query_table", "json_execute_serialized_sql"
)

# Refuse view work whose safety cannot be established from captured definitions.
abort_duckdb_view_metadata <- function() {
  abort_marginplyr(c(
    "Can't safely determine column metadata for this DuckDB view.",
    i = "Its definition could hide source work while binding a zero-row query.",
    i = paste0(
      "Call {.code dplyr::compute()} on the input first, so the Margin verb ",
      "reads the stored table, or call {.code dplyr::collect()} and pass the ",
      "resulting data frame."
    )
  ))
}

# Refuse a client-created view whose definition DuckDB does not store, other
# than a registered data frame, since only binding it would reveal its source.
abort_duckdb_unstored_view <- function() {
  abort_marginplyr(c(
    "Can't safely determine column metadata for this DuckDB view.",
    i = paste0(
      "It has no stored SQL definition, so its source can't be checked ",
      "without binding it."
    ),
    i = paste0(
      "Create the view with SQL {.code CREATE VIEW ... AS}, register an R ",
      "data frame with {.code duckdb::duckdb_register()}, or collect the ",
      "input explicitly with {.code dplyr::collect()} ",
      "and pass the resulting data frame."
    )
  ))
}

# Refuse SQL the metadata scan cannot read as DuckDB does, before binding it.
abort_duckdb_unreadable_sql <- function() {
  abort_marginplyr(c(
    "Can't safely determine column metadata for this DuckDB query.",
    i = paste0(
      "Its SQL is not valid UTF-8, so it can't be checked for source work ",
      "without binding it."
    ),
    i = paste0(
      "Convert the SQL to UTF-8, or collect the input explicitly with ",
      "{.code dplyr::collect()} and pass the resulting data frame."
    )
  ))
}

# Refuse authored calls whose source dependencies are opaque before binding.
abort_duckdb_call_metadata <- function() {
  abort_marginplyr(c(
    "Can't safely determine column metadata for this DuckDB call.",
    i = paste0(
      "A macro, or a table function such as query() that binds a statement ",
      "given as a value, could hide source work during binding."
    ),
    i = paste0(
      "Call {.code dplyr::compute()} on the input first, so the Margin verb ",
      "reads the stored table, or call {.code dplyr::collect()} and pass the ",
      "resulting data frame."
    )
  ))
}

# Keywords an unquoted, unqualified head before `(` spells as syntax, which no
# caller macro of that name replaces there on DuckDB 1.5 or 2.0. `by` is not
# one: 2.0 binds `by(v)` as a call.
duckdb_call_syntax <- c(
  "select", "from", "where", "on", "having", "qualify", "in", "exists", "as",
  "with", "values", "using", "group", "order", "distinct", "not", "and", "or"
)

# Identify authored function calls without treating SQL declarations as calls.
# The caller supplies this operation's catalog-only snapshot, never a binding.
validate_duckdb_authored_calls <- function(tokens, catalog) {
  quoted <- attr(tokens, "quoted")
  heads <- which(c(tokens[-1L], "") == "(" & !c(quoted[-1L], FALSE))
  identifier <- duckdb_identifier_token(tokens[heads])
  qualified <- heads > 1L & tokens[pmax(1L, heads - 1L)] == "."
  heads <- heads[quoted[heads] | (identifier &
                                    (!tokens[heads] %in% duckdb_call_syntax |
                                       qualified))]
  declarations <- attr(duckdb_metadata_ctes(tokens), "column_declarations")
  relations <- duckdb_metadata_relations(tokens, functions = TRUE)
  for (position in attr(relations, "positions")) {
    parts <- duckdb_relation_parts(tokens, position, functions = TRUE)
    if (!isTRUE(attr(parts, "function"))) {
      declarations <- c(declarations, position + 2L * length(parts) - 1L)
    }
  }
  previous <- pmax(1L, heads - 1L)
  alias <- heads > 1L & tokens[previous] == "as" & !quoted[previous]
  materialized <- tokens[heads] == "materialized" & !quoted[heads] &
    tokens[previous] == "not" & heads > 2L &
    tokens[pmax(1L, heads - 2L)] == "as"
  # A star stands where a select item starts, qualified or not; elsewhere `*`
  # multiplies, and its right operand is a call. A numeric literal is lexed in
  # pieces -- `1_0.` as `1`, `_0`, `.` -- so a name before the dot is a
  # qualifier only where the item starts before it.
  item_start <- function(position) {
    position >= 1L && !quoted[[position]] &&
      tokens[[position]] %in% c("select", "distinct", "all", ",", "(")
  }
  before <- pmax(1L, heads - 2L)
  qualifier <- heads - 3L
  qualified_star <- tokens[before] == "." & heads > 4L &
    vapply(qualifier, function(position) {
      position >= 1L &&
        (quoted[[position]] || duckdb_identifier_token(tokens[[position]])) &&
        item_start(position - 1L)
    }, logical(1))
  modifier <- tokens[heads] %in% c("exclude", "replace", "rename") &
    !quoted[heads] & tokens[previous] == "*" & !quoted[previous] &
    heads > 2L & !quoted[before] &
    (vapply(before, item_start, logical(1)) | qualified_star)
  # Alias column lists and OVER/FILTER clauses follow closing expressions.
  implicit_alias <- heads > 1L & tokens[previous] == ")" & !quoted[previous]
  heads <- heads[!alias & !materialized & !modifier &
                   !implicit_alias & !heads %in% declarations]
  for (head in c(heads, duckdb_value_function_heads(tokens))) {
    if (duckdb_head_reaches_macro(tokens, head, catalog()) ||
          tokens[[head]] %in% duckdb_opaque_table_functions) {
      abort_duckdb_call_metadata()
    }
  }
  if (duckdb_rewrite_reaches_macro(tokens, catalog)) {
    abort_duckdb_call_metadata()
  }
  # Any statement may hold the syntax that reaches an implicitly bound name,
  # so a caller macro of one refuses the operation. The check reads only a
  # snapshot this operation already took (ADR 0020).
  snapshot <- catalog(read = FALSE)
  if (!is.null(snapshot) && any(
    duckdb_caller_macros(snapshot) &
      (sql_ascii_lower(snapshot$relation_name) %in% duckdb_implicit_functions |
         duckdb_operator_name(snapshot$relation_name))
  )) {
    abort_duckdb_call_metadata()
  }
  invisible(NULL)
}

# Inspect a stored view without binding it. Strip CREATE VIEW's header, keep
# its own catalog/schema search context, and stop cycles or hidden macro work.
# `seen` holds catalog row positions on the current view path.
validate_duckdb_view_metadata <- function(index, catalog, seen) {
  if (index %in% seen) abort_duckdb_view_metadata()
  view <- catalog()[index, , drop = FALSE]
  # A registered R data frame binds from the frame alone, reading no source,
  # and a duckplyr as_tbl() view is admitted as the caller's request
  # (ADR 0020).
  if (isTRUE(view$registered[1L]) || isTRUE(view$duckplyr_view[1L])) {
    return(invisible(NULL))
  }
  sql <- view$definition[[1L]]
  if (is.na(sql) || !nzchar(sql)) abort_duckdb_unstored_view()
  tokens <- duckdb_metadata_tokens(sql)
  quoted <- attr(tokens, "quoted")
  depth <- cumsum((tokens == "(" & !quoted) - (tokens == ")" & !quoted))
  # A stored definition is DuckDB's own CREATE VIEW statement, whose header
  # always ends at an unquoted top-level AS.
  start <- which(tokens == "as" & !quoted & depth == 0L)
  range <- seq.int(start[[1L]] + 1L, length(tokens))
  body <- structure(tokens[range], quoted = quoted[range])
  namespace <- c(view$database_name[[1L]], view$schema_name[[1L]])
  heads <- which(c(body[-1L], "") == "(" &
                   !c(attr(body, "quoted")[-1L], FALSE))
  grammar <- catalog()
  noncall <- grammar$relation_name[grammar$kind == "keyword"]
  identifier <- duckdb_identifier_token(body[heads])
  # Stored FunctionExpression names quote every keyword (ADR 0020).
  heads <- heads[attr(body, "quoted")[heads] |
                   (identifier & !body[heads] %in% noncall)]
  declarations <- attr(duckdb_metadata_ctes(body), "column_declarations")
  previous <- pmax(1L, heads - 1L)
  # Stored aliases follow AS; CTE column lists have their own declaration heads.
  syntax <- heads > 1L & body[previous] == "as" &
    !attr(body, "quoted")[previous]
  heads <- heads[!syntax & !heads %in% declarations]
  for (head in c(heads, duckdb_value_function_heads(body))) {
    if (duckdb_head_reaches_macro(body, head, catalog(), namespace)) {
      abort_duckdb_view_metadata()
    }
  }
  if (duckdb_rewrite_reaches_macro(body, catalog)) {
    abort_duckdb_view_metadata()
  }
  validate_duckdb_csv_metadata(
    body, catalog, namespace = namespace, seen = c(seen, index)
  )
}

# Refuse reader inference before DuckDB can bind the captured input (ADR 0020).
# The caller supplies the CSV or JSON family established from captured SQL.
abort_duckdb_reader_metadata <- function(family) {
  if (family == "JSON") {
    abort_marginplyr(c(
      "Can't safely determine column metadata for this DuckDB JSON input.",
      i = paste0(
        "JSON auto-detection could sample source rows ",
        "even with a zero-row query."
      ),
      i = paste0(
        "Supply a JSON source with an explicit schema and ",
        "{.code auto_detect = false} and explicit ",
        "{.code records = true} or {.code records = false}, ",
        "or collect the input explicitly with {.code dplyr::collect()} ",
        "and pass the resulting data frame."
      )
    ))
  }
  abort_marginplyr(c(
    "Can't safely determine column metadata for this DuckDB CSV input.",
    i = paste0(
      "CSV auto-detection could sample source rows ",
      "even with a zero-row query."
    ),
    i = paste0(
      "Supply a CSV source with an explicit schema and ",
      "{.code auto_detect = false}, or collect the input explicitly with ",
      "{.code dplyr::collect()} and pass the resulting data frame."
    )
  ))
}

# CSV and JSON binders can sample values even under LIMIT 0. Admit readers
# whose literal arguments establish inference is disabled at their own depth.
# The caller supplies captured SQL, without binding the input (ADR 0020).
# `catalog` lazily returns this operation's catalog-only name snapshot, and
# `catalog(read = FALSE)` returns it only once it has been read.
# Resolve every relation name before following stored reader dependencies.
validate_duckdb_csv_metadata <- function(
  sql, catalog, namespace = NULL, seen = integer()) {
  tokens <- if (is.null(namespace)) {
    duckdb_metadata_tokens(as.character(sql))
  } else {
    sql
  }
  relations <- duckdb_metadata_relations(
    tokens, functions = !is.null(namespace)
  )
  relation_paths <- vapply(relations, paste, character(1), collapse = ".")
  for (i in seq_along(relations)) {
    if (isTRUE(attr(relations[[i]], "function"))) {
      if (utils::tail(relations[[i]], 1L) %in% duckdb_opaque_table_functions) {
        abort_duckdb_view_metadata()
      }
      relation_paths[[i]] <- ""
      next
    }
    index <- duckdb_metadata_catalog_match(relations[[i]], catalog(), namespace)
    if (length(index)) {
      if (catalog()$kind[[index]] == "view") {
        validate_duckdb_view_metadata(index, catalog, seen)
      }
      relation_paths[[i]] <- ""
    }
  }
  if (any(grepl(
    "[.](csv|tsv)([.](gz|zst))?$|[.](csv|tsv)[?]", relation_paths
  ))) {
    abort_duckdb_reader_metadata("CSV")
  }
  # The suffixes naming a JSON replacement scan (ADR 0020).
  json_suffix <- "[.](json|jsonl|ndjson|geojson|geojsonl)"
  if (any(grepl(
    paste0(json_suffix, "([.](gz|zst))?$|", json_suffix, "[?]"),
    relation_paths
  ))) {
    abort_duckdb_reader_metadata("JSON")
  }
  # DuckDB 2.0's multi-file readers bind one file through the read_single_*
  # functions, which infer as their multi-file readers do.
  json <- c("read_json", "read_json_auto", "read_ndjson", "read_ndjson_auto",
            "read_single_json_file")
  csv <- c("read_csv", "read_csv_auto", "read_single_csv_file")
  readers <- which(tokens %in% c(csv, json) &
                     c(tokens[-1L], "") == "(")
  for (reader in readers) {
    family <- if (tokens[[reader]] %in% json) "JSON" else "CSV"
    rest <- tokens[seq.int(reader + 1L, length(tokens))]
    depth <- cumsum((rest %in% c("(", "[", "{")) -
                      (rest %in% c(")", "]", "}")))
    end <- which(depth == 0L)
    if (length(end) > 0L) {
      rest <- rest[seq_len(end[[1L]])]
      depth <- depth[seq_along(rest)]
      separators <- which(depth == 1L & rest == ",")
      starts <- c(2L, separators + 1L)
      ends <- c(separators - 1L, length(rest) - 1L)
      arguments <- lapply(seq_along(starts), function(i) {
        rest[seq.int(starts[[i]], ends[[i]])]
      })
      arguments <- lapply(arguments, if (is.null(namespace)) {
        duckdb_reader_schema_arg
      } else {
        duckdb_stored_reader_arg
      })
      # A repeated named option is refused: DuckDB before 2.0 applies its last
      # occurrence and 2.0 rejects it at bind.
      option_names <- vapply(arguments, function(arg) {
        if (length(arg) >= 3L && arg[[2L]] %in% c("=", ":=")) arg[[1L]] else ""
      }, character(1))
      repeated <- anyDuplicated(option_names[nzchar(option_names)]) > 0L
      disabled <- vapply(arguments, function(arg) {
        length(arg) == 3L && identical(arg[[1L]], "auto_detect") &&
          arg[[2L]] %in% c("=", ":=") && arg[[3L]] %in% duckdb_false_literals
      }, logical(1))
      records <- vapply(arguments, function(arg) {
        length(arg) == 3L && identical(arg[[1L]], "records") &&
          arg[[2L]] %in% c("=", ":=") &&
          arg[[3L]] %in% c("true", "false", "'true'", "'false'")
      }, logical(1))
      schema_size <- max(vapply(
        arguments, duckdb_reader_schema_size, integer(1)
      ))
      unified <- vapply(arguments, function(arg) {
        length(arg) >= 3L && identical(arg[[1L]], "union_by_name") &&
          arg[[2L]] %in% c("=", ":=") &&
          !(length(arg) == 3L && arg[[3L]] %in% c("false", "'false'"))
      }, logical(1))
      # Without a schema, union_by_name infers types from rows even when
      # auto_detect is false. JSON record inference samples objects even with
      # one established type.
      safe <- if (family == "JSON") {
        (schema_size > 0L || (any(disabled) && !any(unified))) &&
          (any(records) || schema_size > 1L)
      } else {
        schema_size > 0L && any(disabled)
      }
      if (safe && !repeated) {
        next
      }
    }
    abort_duckdb_reader_metadata(family)
  }
  if (is.null(namespace)) validate_duckdb_authored_calls(tokens, catalog)
  invisible(NULL)
}

# Check SQL fragments and table paths throughout a captured lazy query,
# including both join inputs. Leave translation to the owned audit/collect
# paths so preflight cannot duplicate translation conditions or change their
# Sent-query outcomes; sql_render.marginplyr_duckdb_selection() checks the
# rendered statement there. The caller passes a dbplyr lazy query or a part of
# one, which never holds a missing argument or a quosure.
validate_duckdb_csv_query <- function(query, catalog) {
  if (inherits(query, "dbplyr_table_path")) {
    # dbplyr captures table paths as already quoted multipart SQL identifiers.
    validate_duckdb_csv_metadata(paste("TABLE", query), catalog)
  } else if (inherits(query, "sql")) {
    for (sql in as.character(query)) {
      validate_duckdb_csv_metadata(sql, catalog)
    }
  } else if (is.list(query) || is.call(query)) {
    parts <- unclass(query)
    if (is.call(parts)) {
      parts <- as.list(parts)
    }
    for (part in parts) {
      validate_duckdb_csv_query(part, catalog)
    }
  }
  invisible(NULL)
}
