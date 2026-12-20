#!/usr/bin/env Rscript
# Does the portable `UNION ALL` adapter return what the native `GROUPING SETS`
# adapter returns when a summary reads a grouping key outside an aggregate?
# `design/agents/implement-spec.md` says when to run it.
#
#   Rscript tools/hunt/adapter-parity-sweep.R LIBRARY BACKEND [OPTION ...]
#
# LIBRARY is the private library holding the build under test. BACKEND is
# `duckdb`, or `postgres`, which connects through the libpq environment
# variables (`PGHOST`, `PGPORT`, `PGUSER`, `PGDATABASE`). A probe reads a key
# `k` of one column type, held (`.by = k, .grouping = rollup(g)`) or omitted
# (`.grouping = rollup(g, k)`).
# The same call with `.id` and `.duplicates = "keep"` takes the portable
# adapter. A probe counts where the native call returns. A miss is a counted
# probe whose portable call fails, or whose rows after `canonical()` are not
# `identical()` to native's; a probe native refuses and portable returns is
# listed apart, not a miss.
#
# `--shard=I/N` runs every N-th probe from the I-th, so N shards can run in
# parallel. Run the whole set as shards: a process prints its counts in its
# last line, which a time limit that ends it never reaches.
# `--probes=REGEX` keeps the probes whose text matches, such as `%in%` for a
# focused rerun, and `--types=REGEX` the key types whose name matches.
#
# `--probe-file=FILE` replaces the probes with those of an R file, which leaves
# `parity_shapes`, put under every head as `shapes` is, and `parity_probes`,
# the texts written out. Its helper calls are read as the constant `1L` where a
# shape is tried against the dialect. Numbers compare as doubles then, since a
# Grouping helper may be an integer on one adapter and a double on the other
# (`?grouping_bit`).
args <- commandArgs(trailingOnly = TRUE)
.libPaths(c(args[[1L]], .libPaths()))
backend <- args[[2L]]
option <- function(name, default) {
  given <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(given)) sub("^[^=]*=", "", given[[1L]]) else default
}
shard <- as.integer(strsplit(option("shard", "1/1"), "/", fixed = TRUE)[[1L]])
pattern <- option("probes", "")
type_pattern <- option("types", "")
probe_file <- option("probe-file", "")
options(duckdb.home = file.path(tempdir(), "duckdb"), warn = -1)
Sys.setenv(LANGUAGE = "en")
suppressMessages(library(marginplyr))

con <- switch(
  backend,
  duckdb = DBI::dbConnect(duckdb::duckdb(
    config = list(autoinstall_known_extensions = "false")
  )),
  postgres = DBI::dbConnect(RPostgres::Postgres()),
  stop("BACKEND is `duckdb` or `postgres`.", call. = FALSE)
)

# Each key type and a literal of it, per backend.
types <- if (backend == "duckdb") {
  DBI::dbExecute(con, "CREATE TYPE e AS ENUM ('a', 'b')")
  list(
    DATE = "DATE '2020-03-01'",
    TIMESTAMP = "TIMESTAMP '2020-03-01 10:00:01.5'",
    TIMESTAMP_S = "CAST('2020-03-01 10:00:01' AS TIMESTAMP_S)",
    TIMESTAMP_MS = "CAST('2020-03-01 10:00:01.5' AS TIMESTAMP_MS)",
    TIMESTAMP_NS = "CAST('2020-03-01 10:00:01.5' AS TIMESTAMP_NS)",
    TIMESTAMPTZ = "CAST('2020-03-01 10:00:01+00' AS TIMESTAMPTZ)",
    TIME = "TIME '10:30:00'", TIMETZ = "TIMETZ '10:30:00+00'",
    INTERVAL = "INTERVAL 40 DAY",
    TINYINT = "CAST(5 AS TINYINT)", SMALLINT = "CAST(5 AS SMALLINT)",
    INTEGER = "CAST(5 AS INTEGER)", BIGINT = "CAST(5 AS BIGINT)",
    HUGEINT = "CAST(5 AS HUGEINT)", UTINYINT = "CAST(5 AS UTINYINT)",
    USMALLINT = "CAST(5 AS USMALLINT)", UINTEGER = "CAST(5 AS UINTEGER)",
    UBIGINT = "CAST(5 AS UBIGINT)", FLOAT = "CAST(1.5 AS FLOAT)",
    DOUBLE = "CAST(1.5 AS DOUBLE)",
    "DECIMAL(18,3)" = "CAST(1.5 AS DECIMAL(18,3))",
    VARCHAR = "'pq'", BOOLEAN = "TRUE", e = "CAST('a' AS e)",
    UUID = "CAST('00000000-0000-0000-0000-000000000001' AS UUID)",
    BLOB = "'ab'::BLOB", "VARCHAR[]" = "['p', 'q']", "INTEGER[]" = "[9, 1]",
    "MAP(VARCHAR, INTEGER)" = "MAP {'p': 1}",
    "STRUCT(a INTEGER)" = "{'a': 1}",
    "STRUCT(g INTEGER, b VARCHAR)" = "{'g': 1, 'b': 'x'}"
  )
} else {
  DBI::dbExecute(con, "SET client_min_messages = warning")
  list(
    text = "'p'", integer = "5", "double precision" = "1.5",
    "numeric(10,2)" = "1.50", boolean = "TRUE", date = "DATE '2020-03-01'",
    timestamp = "TIMESTAMP '2020-03-01 10:00:01.5'",
    timestamptz = "TIMESTAMPTZ '2020-03-01 10:00:01+00'",
    "text[]" = "ARRAY['p','q']", bytea = "'ab'::bytea"
  )
}
types <- types[grep(type_pattern, names(types))]
tables <- list()
for (i in seq_along(types)) {
  name <- paste0("parity_", i)
  DBI::dbExecute(con, sprintf(
    "CREATE TEMPORARY TABLE %s (k %s, g VARCHAR, v INTEGER)",
    name, names(types)[[i]]
  ))
  DBI::dbExecute(con, sprintf(
    "INSERT INTO %s VALUES (%s, 'a', 1), (NULL, 'b', 2), (%s, 'b', 4)",
    name, types[[i]], types[[i]]
  ))
  tables[[names(types)[[i]]]] <- dplyr::tbl(con, name)
}

# The probes: the translation's scalars outside `not_scalar`, and `operators`,
# in each of `shapes` that `translate_sql()` accepts, then a hand-written list.
# `k` is the key throughout.
not_scalar <- c(
  "if", "switch", "case_when", "case_match", "desc", "runif", "random",
  "now", "today", "str_glue", "str_glue_data", "str_interp", "fixed", "as",
  "sql", "pg_sleep"
)
operators <- c(
  "$", "c", "[[", "[", "(", "{", ":", "-", "!", "!=", "*", "/", "&", "&&",
  "%/%", "%%", "^", "+", "<", "<=", "==", ">", ">=", "|", "||", "%in%",
  "%notin%"
)
heads <- union(
  setdiff(ls(dbplyr::sql_translation(con)$scalar), c(not_scalar, operators)),
  operators
)
shapes <- c(
  "f(k)", "f(k, 1L)", "f(k, 'a')", "f(k, 'month')", "f(k, 1L, 2L)",
  "f(k, 'a', 'b')", "f(k, k)", "f(1L, k)", "f('a', k)", "f('a', 'b', k)"
)
if (nzchar(probe_file)) {
  given <- new.env()
  sys.source(probe_file, envir = given)
  shapes <- given$parity_shapes
}
probes <- list()
for (head in heads) {
  for (shape in shapes) {
    text <- sub("^f", paste0("`", head, "`"), shape)
    constant <- gsub("grouping_(bit|id)\\([^()]*\\)", "1L", text)
    translates <- tryCatch({
      dbplyr::translate_sql(!!rlang::parse_expr(constant), con = con)
      TRUE
    }, error = function(cnd) FALSE)
    if (translates) probes[[text]] <- text
  }
}
written <- list(
  "k", "k$g", "k$b", "k$g %in% c(1L, 2L)", "paste0(k$b, 'x')", "c(k)",
  "'k' %in% c(k, 'x')", "g %in% c(k, 'a')", "c(k + 1L)",
  "c(coalesce(k, 0L), 'a')", "c(g, k)", "paste0(c(k), 'x')", "c(is.na(k))",
  "k * 2.5", "k / 2L", "k == 'a'", "k %in% c('a', 'b')", "'p' %in% k",
  "'p' %notin% k", "9L %in% k", "k %in% k", "k == k", "paste0(k, k)",
  "'a' == k", "coalesce(k, 0)", "coalesce(k, 'x')",
  "coalesce(k, '2000-01-01 00:00:00.123456')", "as.character(k)",
  "coalesce(as.character(k), 'a')", "('p' %in% k) & TRUE",
  "case_match(k, 'pq' ~ 1, 'a' ~ 2, .default = 0)",
  "case_match('p', 'p' ~ k)", "case_when(k == 'a' ~ 1, .default = 0)",
  "case_when(is.na(k) ~ 'n', .default = 'y')",
  "case_when('p' %in% k ~ 1, .default = 0)", "case_when(TRUE ~ k)",
  "case_match(g, k ~ 1L, .default = 0L)",
  "case_match(g, c(k) ~ 1L, .default = 0L)",
  "case_match(g, c('z', k) ~ 1L, .default = 0L)",
  "case_match(g, c(k, 'z') ~ 1L, .default = 0L)",
  "case_match(g, c(k) ~ 1L)",
  "case_match(g, c(k, 'a') ~ 'y', 'q' ~ 'w', .default = 'n')",
  "case_match(g, c(k) ~ 'a', k ~ 'b', .default = 'n')",
  "case_match(g, c(paste0(k, 'x')) ~ 1L, .default = 0L)",
  "case_match(g, c(c(k)) ~ 1L, .default = 0L)",
  "case_match(g, c(k) ~ k, .default = 'n')",
  "case_match(g, 'b' ~ k, .default = 'z')",
  "case_match(k, c(g, 'a') ~ 1L, .default = 0L)",
  "case_match(k, c(k) ~ 1L, .default = 0L)",
  "case_match(k, NA ~ 1L, .default = 0L)",
  "case_when(g == 'a' ~ 'a', .default = case_match(g, c(k) ~ 'k'))",
  "case_match(g, c(k$g) ~ 1L, .default = 0L)"
)
if (nzchar(probe_file)) written <- given$parity_probes
probes <- c(probes, written)
probes <- unname(unlist(probes))
probes <- probes[seq_along(probes) %% shard[[2L]] == shard[[1L]] %% shard[[2L]]]
probes <- grep(pattern, probes, value = TRUE)

# Rows by value, with list and struct columns as text so rows can be ordered;
# every other column keeps its class, so a changed type is a difference.
as_text <- function(column) {
  if (is.data.frame(column)) {
    return(do.call(paste, c(lapply(column, as_text), sep = "|")))
  }
  if (is.list(column)) {
    return(vapply(column, function(cell) paste(format(cell), collapse = ","),
                  ""))
  }
  column
}
canonical <- function(result) {
  value <- as.data.frame(dplyr::collect(result))
  value$sid <- NULL
  value[] <- lapply(value, as_text)
  if (nzchar(probe_file)) {
    numbers <- vapply(value, is.numeric, NA)
    value[numbers] <- lapply(value[numbers], as.numeric)
  }
  key <- lapply(value, function(column) {
    text <- as.character(column)
    text[is.na(text)] <- "\001"
    text
  })
  value <- value[do.call(order, c(unname(key), list(method = "radix"))), ,
                 drop = FALSE]
  rownames(value) <- NULL
  value
}
first_line <- function(cnd) {
  if (!is.null(cnd$parent)) cnd <- cnd$parent
  substr(gsub("\\s+", " ", sub("\n.*", "", conditionMessage(cnd))), 1L, 90L)
}

counted <- 0L
misses <- 0L
for (type in names(types)) {
  input <- tables[[type]]
  label <- if (startsWith(type, "STRUCT")) NULL else "Total"
  for (text in probes) {
    x <- rlang::parse_expr(text)
    for (mode in c("held", "omitted")) {
      run <- function(...) {
        if (mode == "held") {
          summarize_with_margins(input, s = sum(v), x = !!x, .by = k,
                                 .grouping = rollup(g), .margin_label = label,
                                 ...)
        } else {
          summarize_with_margins(input, s = sum(v), x = !!x,
                                 .grouping = rollup(g, k),
                                 .margin_label = label, ...)
        }
      }
      native <- tryCatch(canonical(run()), error = function(cnd) cnd)
      portable <- tryCatch(canonical(run(.id = "sid", .duplicates = "keep")),
                           error = function(cnd) cnd)
      if (inherits(native, "error")) {
        if (!inherits(portable, "error")) {
          cat(sprintf("%-28s %-7s %-55s | native refuses, portable returns\n",
                      type, mode, text))
        }
        next
      }
      counted <- counted + 1L
      problem <- if (inherits(portable, "error")) {
        paste("portable fails:", first_line(portable))
      } else if (!identical(native, portable)) {
        "rows differ"
      }
      if (!is.null(problem)) {
        misses <- misses + 1L
        cat(sprintf("%-28s %-7s %-55s | %s | MISS\n", type, mode, text,
                    problem))
      }
    }
  }
}
cat(counted, "probes native returns,", misses, "misses\n")
DBI::dbDisconnect(con)
