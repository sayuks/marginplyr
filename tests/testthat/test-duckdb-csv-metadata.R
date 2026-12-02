test_that("non-ASCII catalog and CTE names cannot admit a distinct CSV file", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  directory <- tempfile()
  dir.create(directory)
  previous <- setwd(directory)
  on.exit({
    setwd(previous)
    unlink(directory, recursive = TRUE)
  }, add = TRUE)
  path <- "\u00e4.csv"
  table <- "\u00c4.csv"
  DBI::dbWriteTable(con, table, data.frame(k = 999L))
  identifier <- DBI::dbQuoteIdentifier(con, path)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  for (sql in c(
    paste("SELECT * FROM", identifier),
    paste0("WITH ", DBI::dbQuoteIdentifier(con, table),
           " AS (SELECT 999 AS k) SELECT * FROM ", identifier)
  )) {
    source <- dplyr::tbl(con, dbplyr::sql(sql), vars = "k")
    before <- serialize(source$lazy_query, NULL)
    expect_identical(inspect_grouping(
      source, .grouping = grouping_set(k)
    )$included, "(k)")
    expect_equal(nrow(last_sent_queries()), 0L)
    for (value in c("101", "source_tail")) {
      writeLines(c("k", value), path)
      expect_identical(is.numeric(dplyr::collect(utils::head(source, 0L))$k),
                       identical(value, "101"))
      expect_error(inspect_grouping(
        source, .grouping = grouping_set(where(is.numeric))
      ), "source rows", fixed = TRUE, class = "marginplyr_error")
      expect_duckdb_catalog_only()
    }
    expect_identical(serialize(source$lazy_query, NULL), before)
    unlink(path)
  }
})

test_that("unquoted non-ASCII relation names are read as DuckDB does (#1834)", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("k", "101"), path)
  quoted <- DBI::dbQuoteString(con, path)
  DBI::dbWriteTable(con, "t", data.frame(g = c("a", "b"), v = 1:2))
  sources <- paste0("SELECT g, k AS y FROM t, read_csv_auto(", quoted, ")")
  # A letter, a Japanese name, and a non-letter identifier character.
  for (name in c("vüe", "売上", "v×e")) {
    DBI::dbExecute(con, enc2utf8(paste0(
      "CREATE VIEW ", DBI::dbQuoteIdentifier(con, name), " AS ", sources
    )))
  }
  DBI::dbExecute(con, enc2utf8('CREATE SCHEMA "sché"'))
  DBI::dbExecute(con, enc2utf8(paste0(
    'CREATE VIEW "sché".plainv AS ', sources
  )))
  authored <- function(sql) {
    dplyr::tbl(con, dbplyr::sql(enc2utf8(sql)), vars = c("g", "y"))
  }
  file <- function(relation) {
    authored(paste0("SELECT 'a' AS g, k AS y FROM", relation))
  }
  inputs <- list(
    authored("SELECT g, y FROM vüe"),
    authored("SELECT g, y FROM 売上"),
    authored("SELECT g, y FROM main.vüe"),
    authored("SELECT g, y FROM memory.main.vüe"),
    authored("SELECT g, y FROM main.v×e"),
    authored("SELECT g, y FROM sché.plainv"),
    authored("SELECT t.g, s.y FROM t JOIN vüe AS s ON true"),
    # Code points DuckDB strips as whitespace separate tokens.
    file(paste0(" read_csv_auto\u3000(", quoted, ")")),
    file(paste0(" read_csv_auto\u00a0(", quoted, ")")),
    file(paste0("\u3000", quoted)),
    file(paste0("\ufeff", quoted))
  )
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  refused <- function(input) {
    expect_error(inspect_grouping(
      input, .grouping = grouping_set(where(is.numeric))
    ), "source rows", fixed = TRUE, class = "marginplyr_error")
    # A reader call is refused before the catalog query, any other after it.
    sent <- last_sent_queries(details = TRUE)
    expect_true(all(sent$purpose == "relation_catalog"))
  }
  for (value in c("101", "source_tail")) {
    writeLines(c("k", value), path)
    for (input in inputs) {
      # The native zero-row statement infers its type from the data row.
      expect_identical(is.numeric(dplyr::collect(utils::head(input, 0L))$y),
                       identical(value, "101"))
      refused(input)
    }
  }
  # Refused before binding: an absent file would otherwise reach an IO error.
  unlink(path)
  for (input in inputs) refused(input)
  writeLines(c("k", "101"), path)
  # A search path naming a non-ASCII schema is searched for a plain name.
  DBI::dbExecute(con, enc2utf8("SET search_path = 'sché'"))
  for (input in list(authored("SELECT g, y FROM plainv"),
                     dplyr::tbl(con, "plainv"))) {
    refused(input)
  }
})

test_that("non-ASCII names DuckDB reads unquoted keep typed metadata (#1834)", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(g = c("a", "b"), v = 1:2))
  DBI::dbWriteTable(con, enc2utf8("tä"), stats::setNames(
    data.frame(g = "a", v = 1L), c("g", enc2utf8("wé"))
  ))
  DBI::dbExecute(con, enc2utf8(
    'CREATE VIEW "vé" AS SELECT g, v AS y FROM t'
  ))
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  for (sql in c(
    "SELECT g, wé AS y FROM tä",
    "SELECT g, y FROM vé",
    "SELECT g, yé AS y FROM (SELECT g, v AS yé FROM t)",
    "WITH cé AS (SELECT g, v AS y FROM t) SELECT g, y FROM cé",
    "SELECT 'é\u3000.csv' AS g, v AS y FROM t"
  )) {
    input <- dplyr::tbl(con, dbplyr::sql(enc2utf8(sql)), vars = c("g", "y"))
    expect_identical(inspect_grouping(
      input, .grouping = grouping_set(where(is.numeric))
    )$included, "(y)", label = sql)
    expect_identical(last_sent_queries(details = TRUE)$purpose,
                     c("relation_catalog", "selection_proxy"))
  }
  # An unquoted non-ASCII schema key is one column, as DuckDB reads it.
  key <- enc2utf8("名前")
  input <- dplyr::tbl(con, dbplyr::sql(enc2utf8(paste0(
    "SELECT * FROM read_csv(", DBI::dbQuoteString(con, path), ", columns = {",
    key, ": 'BIGINT'}, auto_detect = false, header = true)"
  ))), vars = key)
  for (value in c("101", "202")) {
    writeLines(enc2utf8(c(key, value)), path, useBytes = TRUE)
    expect_identical(inspect_grouping(
      input, .grouping = grouping_set(where(is.numeric))
    )$included, paste0("(", key, ")"))
    expect_identical(last_sent_queries(details = TRUE)$purpose,
                     c("relation_catalog", "selection_proxy"))
  }
})

test_that("SQL that is not valid UTF-8 is refused before it is read (#1834)", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(g = c("a", "b"), v = 1:2))
  sql <- "SELECT g, v AS y FROM t WHERE g <> '\xff'"
  Encoding(sql) <- "bytes"
  input <- dplyr::tbl(con, dbplyr::sql(sql), vars = c("g", "y"))
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  expect_error(inspect_grouping(
    input, .grouping = grouping_set(where(is.numeric))
  ), "UTF-8", fixed = TRUE, class = "marginplyr_error")
  expect_equal(nrow(last_sent_queries()), 0L)
  # A string in another declared encoding is read after conversion.
  latin1 <- "SELECT g, v AS y FROM t WHERE g <> '\xe9'"
  Encoding(latin1) <- "latin1"
  input <- dplyr::tbl(con, dbplyr::sql(latin1), vars = c("g", "y"))
  expect_identical(inspect_grouping(
    input, .grouping = grouping_set(where(is.numeric))
  )$included, "(y)")
})

test_that("the code points read as whitespace are DuckDB's own (#1834)", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  alias <- function(sql) {
    tryCatch(names(DBI::dbGetQuery(con, enc2utf8(sql))),
             error = function(cnd) "error")
  }
  for (cp in duckdb_unicode_spaces) {
    space <- intToUtf8(cp)
    label <- sprintf("U+%04X", cp)
    spaced <- paste0("SELECT", space, "1", space, "AS", space, "a")
    expect_identical(alias(spaced), "a", label = label)
    # Whitespace ends the alias `a`, leaving `b` a syntax error.
    expect_identical(alias(paste0("SELECT 1 AS a", space, "b")), "error",
                     label = label)
  }
  # Unicode spaces and neighbours DuckDB does not strip are identifier
  # characters there.
  for (cp in c(0x85, 0x9f, 0xa1, 0x1680, 0x1fff, 0x200c, 0x2028, 0x2029,
               0x202e, 0x2030, 0x205e, 0x2061, 0x2fff, 0x3001, 0xfefe, 0xff00,
               0x1f600)) {
    name <- paste0("a", intToUtf8(cp), "b")
    expect_identical(alias(paste("SELECT 1 AS", name)), enc2utf8(name),
                     label = sprintf("U+%04X", cp))
  }
})


test_that("view admission cannot hide source-value CSV inference", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("k", "101"), path)
  quoted <- DBI::dbQuoteString(con, path)
  DBI::dbExecute(con, paste(
    'CREATE VIEW "ordinary.csv" AS SELECT * FROM', quoted
  ))
  DBI::dbExecute(con, 'CREATE VIEW "nested.csv" AS TABLE "ordinary.csv"')
  DBI::dbExecute(con, paste0(
    'CREATE VIEW "reader.csv" AS SELECT * FROM read_csv_auto(', quoted, ")"
  ))
  DBI::dbExecute(con, paste(
    "CREATE MACRO hidden_reader() AS TABLE SELECT * FROM", quoted
  ))
  DBI::dbExecute(con, paste(
    'CREATE VIEW "macro.csv" AS SELECT * FROM hidden_reader()'
  ))
  DBI::dbExecute(con, paste0(
    "CREATE MACRO hidden_scalar() AS (SELECT k FROM ", quoted, ")"
  ))
  DBI::dbExecute(con, 'CREATE VIEW "scalar.csv" AS SELECT hidden_scalar() AS k')
  DBI::dbExecute(con, paste0(
    'CREATE VIEW "query.csv" AS WITH query AS (SELECT 999 AS k) ',
    "SELECT * FROM query(",
    DBI::dbQuoteString(con, paste("SELECT * FROM", quoted)), ")"
  ))
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  unlink(path)
  for (name in c("ordinary.csv", "nested.csv", "reader.csv", "macro.csv",
                 "scalar.csv", "query.csv")) {
    source <- dplyr::tbl(con, dbplyr::sql(paste(
      "SELECT * FROM", DBI::dbQuoteIdentifier(con, name)
    )), vars = "k")
    before <- serialize(source$lazy_query, NULL)
    expect_identical(inspect_grouping(
      source, .grouping = grouping_set(k)
    )$included, "(k)")
    expect_equal(nrow(last_sent_queries()), 0L)
    for (value in c("101", "source_tail")) {
      writeLines(c("k", value), path)
      expect_identical(is.numeric(dplyr::collect(utils::head(source, 0L))$k),
                       identical(value, "101"))
      expect_error(inspect_grouping(
        source, .grouping = grouping_set(where(is.numeric))
      ), class = "marginplyr_error")
      expect_duckdb_catalog_only()
      expect_error(inspect_grouping(
        source, .by = where(is.numeric)
      ), "dplyr::collect()", fixed = TRUE, class = "marginplyr_error")
      expect_duckdb_catalog_only()
    }
    expect_identical(serialize(source$lazy_query, NULL), before)
    unlink(path)
  }
})

test_that("views over admitted table functions keep typed metadata (#1651)", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".parquet")
  on.exit(unlink(path), add = TRUE)
  quoted <- DBI::dbQuoteString(con, path)
  DBI::dbExecute(con, paste(
    "COPY (SELECT * FROM (VALUES ('a', 1), ('b', 2), ('a', 3)) t(g, v)) TO",
    quoted, "(FORMAT PARQUET)"
  ))
  DBI::dbExecute(con, paste0(
    "CREATE VIEW v_read_parquet AS SELECT * FROM read_parquet(", quoted, ")"
  ))
  DBI::dbExecute(con, paste0(
    "CREATE VIEW v_parquet_scan AS SELECT * FROM parquet_scan(", quoted, ")"
  ))
  DBI::dbExecute(con, paste(
    "CREATE VIEW v_range AS SELECT CASE WHEN range < 2 THEN 'a' ELSE 'b' END",
    "AS g, range AS v FROM range(4)"
  ))
  DBI::dbExecute(con, paste(
    "CREATE VIEW v_series AS SELECT CASE WHEN generate_series = 2 THEN 'b'",
    "ELSE 'a' END AS g, generate_series AS v FROM generate_series(1, 3)"
  ))
  DBI::dbExecute(con, paste(
    "CREATE VIEW v_unnest AS SELECT CASE WHEN v = 2 THEN 'b' ELSE 'a' END",
    "AS g, v FROM unnest([1, 2, 3]) AS u(v)"
  ))
  DBI::dbExecute(con, "CREATE VIEW v_nested AS SELECT * FROM v_read_parquet")
  # Each source holds 1 and 3 under "a" and 2 under "b"; range(4) is 0 to 3.
  expected <- list(
    v_read_parquet = c(4, 2, 6), v_parquet_scan = c(4, 2, 6),
    v_range = c(1, 5, 6), v_series = c(4, 2, 6), v_unnest = c(4, 2, 6),
    v_nested = c(4, 2, 6), authored = c(4, 2, 6)
  )
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  for (name in names(expected)) {
    input <- if (name == "authored") {
      dplyr::tbl(con, dbplyr::sql("SELECT * FROM v_read_parquet"))
    } else {
      dplyr::tbl(con, name)
    }
    expect_identical(inspect_grouping(
      input, .grouping = grouping_set(where(is.character))
    )$included, "(g)")
    result <- dplyr::collect(summarize_with_margins(
      input, s = sum(v, na.rm = TRUE), .grouping = rollup(g), .sort = "last"
    ))
    expect_identical(result$g, c("a", "b", "Total"))
    expect_equal(as.numeric(result$s), expected[[name]])
    expanded <- dplyr::collect(expand_with_margins(
      input, .grouping = rollup(g), .margin_label = NULL
    ))
    # Rollup over one dimension repeats each source row once for its margin.
    expect_identical(nrow(expanded), 2L * nrow(dplyr::collect(input)))
  }
})

test_that("table functions are judged alike when authored and in a view", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  parquet <- tempfile(fileext = ".parquet")
  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(c(parquet, csv)), add = TRUE)
  writeLines(c("k", "1"), csv)
  DBI::dbExecute(con, paste(
    "COPY (SELECT 1 AS k) TO", DBI::dbQuoteString(con, parquet),
    "(FORMAT PARQUET)"
  ))
  DBI::dbWriteTable(con, "src", data.frame(k = 1L))
  DBI::dbExecute(con, "CREATE MACRO hidden_table() AS TABLE SELECT 1 AS k")
  single <- duckdb_test_table_functions(con, "read_single_csv_file")
  csv_reader <- paste0("read_csv(", DBI::dbQuoteString(con, csv))
  parquet_path <- paste0("(", DBI::dbQuoteString(con, parquet), ")")
  admitted <- c(
    "SELECT * FROM range(2) t(k)",
    "SELECT * FROM generate_series(1, 2) t(k)",
    "SELECT * FROM unnest([1, 2]) u(k)",
    paste0("SELECT * FROM read_parquet", parquet_path),
    paste0("SELECT * FROM parquet_scan", parquet_path),
    paste0("SELECT * FROM ", csv_reader,
           ", columns={'k':'INTEGER'}, auto_detect=false, header=true)")
  )
  admitted <- c(admitted, if (length(single)) paste0(
    "SELECT * FROM ", single, "(", DBI::dbQuoteString(con, csv),
    ", columns={'k':'INTEGER'}, auto_detect=false, header=true)"
  ))
  refused <- c(
    "SELECT * FROM query('SELECT 1 AS k')",
    "SELECT * FROM query_table('src')",
    "SELECT * FROM hidden_table()",
    paste0("SELECT * FROM ", csv_reader, ")"),
    paste("SELECT * FROM", DBI::dbQuoteString(con, csv))
  )
  refused <- c(refused, if (length(single)) paste0(
    "SELECT * FROM ", single, "(", DBI::dbQuoteString(con, csv), ")"
  ))
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  statements <- c(admitted, refused)
  for (i in seq_along(statements)) {
    DBI::dbExecute(con, paste0("CREATE VIEW v", i, " AS ", statements[[i]]))
    DBI::dbExecute(con, paste0("CREATE VIEW w", i, " AS SELECT * FROM v", i))
    for (input in list(
      dplyr::tbl(con, dbplyr::sql(statements[[i]])),
      dplyr::tbl(con, paste0("v", i)),
      dplyr::tbl(con, paste0("w", i))
    )) {
      typed <- function() {
        inspect_grouping(input, .grouping = grouping_set(where(is.numeric)))
      }
      if (statements[[i]] %in% admitted) {
        expect_identical(typed()$included, "(k)")
      } else {
        expect_error(typed(), class = "marginplyr_error")
        sent <- last_sent_queries(details = TRUE)
        expect_false("selection_proxy" %in% sent$purpose)
      }
    }
  }
})

test_that("view dependencies resolve within their own schema before callers", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("k", "101"), path)
  DBI::dbExecute(con, "CREATE SCHEMA metadata")
  DBI::dbWriteTable(con, "local_source", data.frame(k = 999L))
  DBI::dbWriteTable(con, DBI::Id(schema = "metadata", table = "safe_source"),
                    data.frame(k = 101L))
  for (name in c("metadata.local_source", "main.safe_source")) {
    DBI::dbExecute(con, paste(
      "CREATE VIEW", name, "AS SELECT * FROM", DBI::dbQuoteString(con, path)
    ))
  }
  DBI::dbExecute(con, paste(
    'CREATE VIEW metadata."unsafe.csv" AS TABLE local_source'
  ))
  DBI::dbExecute(con, paste(
    'CREATE VIEW metadata."safe.csv" AS SELECT abs(k) AS k FROM safe_source'
  ))
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  for (value in c("101", "source_tail")) {
    writeLines(c("k", value), path)
    unsafe <- dplyr::tbl(con, dbplyr::sql(paste(
      'WITH local_source AS (SELECT 999 AS k) TABLE metadata."unsafe.csv"'
    )), vars = "k")
    expect_identical(is.numeric(dplyr::collect(utils::head(unsafe, 0L))$k),
                     identical(value, "101"))
    expect_error(inspect_grouping(
      unsafe, .grouping = grouping_set(where(is.numeric))
    ), "source rows", fixed = TRUE, class = "marginplyr_error")
    expect_duckdb_catalog_only()
    safe <- dplyr::tbl(
      con, dbplyr::sql('TABLE metadata."safe.csv"'), vars = "k"
    )
    expect_identical(inspect_grouping(
      safe, .grouping = grouping_set(where(is.numeric))
    )$included, "(k)")
    expect_identical(last_sent_queries(details = TRUE)$purpose,
                     c("relation_catalog", "selection_proxy"))
  }
})

test_that("view alias and CTE declarations do not call same-named macros", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(con, "src", data.frame(k = 101L))
  DBI::dbExecute(con, "CREATE MACRO f(x) AS x")
  DBI::dbExecute(con, 'CREATE MACRO "as"(x) AS x')
  DBI::dbExecute(con, 'CREATE MACRO "in"(x) AS x')
  DBI::dbExecute(con, "CREATE MACRO over(x) AS x")
  DBI::dbExecute(con, "CREATE MACRO filter(x) AS x")
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  for (sql in c(
    "SELECT * FROM src AS f(k)",
    "SELECT * FROM src f(k)",
    'SELECT * FROM src AS "F"(k)',
    "WITH f(k) AS (SELECT k FROM src) SELECT * FROM f",
    "WITH c AS (SELECT k FROM src) SELECT * FROM c",
    "SELECT k FROM src WHERE k IN (101)",
    "SELECT sum(k) OVER () AS k FROM src",
    "SELECT sum(k) FILTER (WHERE k > 0) AS k FROM src"
  )) {
    DBI::dbExecute(con, paste('CREATE OR REPLACE VIEW "alias.csv" AS', sql))
    source <- dplyr::tbl(con, dbplyr::sql('TABLE "alias.csv"'), vars = "k")
    before <- serialize(source$lazy_query, NULL)
    expect_true(is.numeric(dplyr::collect(utils::head(source, 0L))$k))
    expect_identical(inspect_grouping(
      source, .grouping = grouping_set(where(is.numeric))
    )$included, "(k)")
    audit <- last_sent_queries(details = TRUE)
    expect_identical(audit$purpose, c("relation_catalog", "selection_proxy"))
    expect_identical(audit$status, c("returned", "returned"))
    expect_identical(serialize(source$lazy_query, NULL), before)
  }
  for (sql in c(
    "SELECT f(k) AS k FROM src AS f(k)",
    "WITH f(k) AS (SELECT k FROM src) SELECT f(k) AS k FROM f",
    'SELECT "as"(k) AS k FROM src',
    'SELECT "in"(k) AS k FROM src',
    "SELECT main.as(k) AS k FROM src",
    "SELECT main.in(k) AS k FROM src",
    "SELECT over(k) AS k FROM src",
    "SELECT filter(k) AS k FROM src"
  )) {
    DBI::dbExecute(con, paste('CREATE OR REPLACE VIEW "alias.csv" AS', sql))
    source <- dplyr::tbl(con, dbplyr::sql('TABLE "alias.csv"'), vars = "k")
    expect_true(is.numeric(dplyr::collect(utils::head(source, 0L))$k))
    expect_error(inspect_grouping(
      source, .grouping = grouping_set(where(is.numeric))
    ), "dplyr::collect()", fixed = TRUE, class = "marginplyr_error")
    expect_duckdb_catalog_only()
  }
})

test_that("view star modifiers do not call unrelated same-named macros", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(con, "src", data.frame(k = 101L, other = 2L))
  for (name in c("exclude", "replace", "rename", "columns", "rollup", "cube",
                 "sets", "grouping")) {
    DBI::dbExecute(con, paste(
      "CREATE MACRO", DBI::dbQuoteIdentifier(con, name), "(x) AS x"
    ))
  }
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  for (sql in c(
    "SELECT * EXCLUDE (other) FROM src",
    "SELECT src.* EXCLUDE (other) FROM src",
    "SELECT k FROM (SELECT * REPLACE (k+1 AS k) FROM src)",
    "SELECT renamed AS k FROM (SELECT * RENAME (other AS renamed) FROM src)",
    "SELECT k FROM (SELECT COLUMNS(*) FROM src)",
    "SELECT COLUMNS(* EXCLUDE (other)) FROM src",
    "SELECT COLUMNS('k') FROM src",
    "SELECT k FROM src GROUP BY ROLLUP(k)",
    "SELECT k FROM src GROUP BY CUBE(k)",
    "SELECT k FROM src GROUP BY GROUPING SETS ((k), ())",
    "SELECT k FROM src GROUP BY GROUPING SETS (ROLLUP(k), CUBE(other))",
    "SELECT grouping(k) AS k FROM src GROUP BY ROLLUP(k)"
  )) {
    DBI::dbExecute(con, paste('CREATE OR REPLACE VIEW "star.csv" AS', sql))
    source <- dplyr::tbl(con, dbplyr::sql('TABLE "star.csv"'), vars = "k")
    before <- serialize(source$lazy_query, NULL)
    expect_true(is.numeric(dplyr::collect(utils::head(source, 0L))$k))
    expect_identical(inspect_grouping(
      source, .grouping = grouping_set(where(is.numeric))
    )$included, "(k)")
    audit <- last_sent_queries(details = TRUE)
    expect_identical(audit$purpose, c("relation_catalog", "selection_proxy"))
    expect_identical(audit$status, c("returned", "returned"))
    expect_identical(serialize(source$lazy_query, NULL), before)
  }
  for (sql in c(
    "SELECT k * exclude(k) AS k FROM src",
    "SELECT k * replace(k) AS k FROM src",
    "SELECT k * rename(k) AS k FROM src",
    'SELECT "columns"(k) AS k FROM src',
    "SELECT main.columns(k) AS k FROM src",
    "SELECT rollup(k) AS k FROM src",
    "SELECT cube(k) AS k FROM src",
    'SELECT "sets"(k) AS k FROM src',
    "SELECT main.grouping(k) AS k FROM src",
    "SELECT k FROM src GROUP BY k + rollup(k), k"
  )) {
    DBI::dbExecute(con, paste('CREATE OR REPLACE VIEW "star.csv" AS', sql))
    source <- dplyr::tbl(con, dbplyr::sql('TABLE "star.csv"'), vars = "k")
    expect_true(is.numeric(dplyr::collect(utils::head(source, 0L))$k))
    expect_error(inspect_grouping(
      source, .grouping = grouping_set(where(is.numeric))
    ), "dplyr::collect()", fixed = TRUE, class = "marginplyr_error")
    expect_duckdb_catalog_only()
  }
})

test_that("stored explicit CSV reader metadata survives view normalization", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("k", "not_an_integer"), path)
  statement <- paste0(
    'CREATE OR REPLACE VIEW "safe.csv" AS SELECT * FROM read_csv(',
    DBI::dbQuoteString(con, path),
    ", columns={'k':'BIGINT'}, auto_detect=false, header=true)"
  )
  DBI::dbExecute(con, statement)
  source <- dplyr::tbl(con, dbplyr::sql('TABLE "safe.csv"'), vars = "k")
  before <- serialize(source$lazy_query, NULL)
  expect_true(is.numeric(dplyr::collect(utils::head(source, 0L))$k))
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  expect_identical(inspect_grouping(
    source, .grouping = grouping_set(where(is.numeric))
  )$included, "(k)")
  expect_identical(last_sent_queries(details = TRUE)$purpose,
                   c("relation_catalog", "selection_proxy"))
  expect_identical(last_sent_queries(details = TRUE)$status,
                   c("returned", "returned"))
  expect_error(dplyr::collect(source), "Conversion Error", fixed = TRUE)
  expect_identical(serialize(source$lazy_query, NULL), before)
  DBI::dbExecute(con, paste0(
    'CREATE OR REPLACE VIEW "safe.csv" AS SELECT * FROM read_csv(',
    DBI::dbQuoteString(con, path),
    ", columns={'k':'BIGINT'}, auto_detect=(false OR true), header=true)"
  ))
  expect_error(inspect_grouping(
    source, .grouping = grouping_set(where(is.numeric))
  ), "source rows", fixed = TRUE, class = "marginplyr_error")
  expect_duckdb_catalog_only()
  DBI::dbExecute(con, statement)
  DBI::dbExecute(con, "CREATE MACRO struct_pack(k) AS k")
  expect_error(inspect_grouping(
    source, .grouping = grouping_set(where(is.numeric))
  ), "dplyr::collect()", fixed = TRUE, class = "marginplyr_error")
  expect_duckdb_catalog_only()
})

test_that("stored reader options cast from boolean strings stay literal", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("k", "101"), path)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  # DuckDB 1.5 stores every boolean option in this form; 2.0 keeps the
  # caller's spelling, so the cast is written here.
  for (spelling in c("f", "false")) {
    DBI::dbExecute(con, paste0(
      "CREATE OR REPLACE VIEW stored_reader AS SELECT * FROM read_csv(",
      DBI::dbQuoteString(con, path), ", columns = {'k': 'BIGINT'},",
      " auto_detect = CAST('", spelling, "' AS BOOLEAN),",
      " header = CAST('t' AS BOOLEAN))"
    ))
    input <- dplyr::tbl(con, dbplyr::sql("TABLE stored_reader"), vars = "k")
    expect_identical(inspect_grouping(
      input, .grouping = grouping_set(where(is.numeric))
    )$included, "(k)")
  }
  # A cast to true leaves auto-detection on.
  DBI::dbExecute(con, paste0(
    "CREATE OR REPLACE VIEW stored_reader AS SELECT * FROM read_csv(",
    DBI::dbQuoteString(con, path), ", columns = {'k': 'BIGINT'},",
    " auto_detect = CAST('true' AS BOOLEAN), header = true)"
  ))
  input <- dplyr::tbl(con, dbplyr::sql("TABLE stored_reader"), vars = "k")
  expect_error(inspect_grouping(
    input, .grouping = grouping_set(where(is.numeric))
  ), "DuckDB CSV input", fixed = TRUE, class = "marginplyr_error")
  expect_duckdb_catalog_only()
})

test_that("a quoted false auto_detect disables CSV detection (#1668)", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("g,k", "a,101", "b,7"), path)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  reader <- function(auto_detect) {
    paste0(
      "SELECT * FROM read_csv(", DBI::dbQuoteString(con, path),
      ", columns = {'g': 'VARCHAR', 'k': 'BIGINT'}, auto_detect = ",
      auto_detect, ", header = true)"
    )
  }
  # A stored view keeps the quoted spelling in its definition.
  for (auto_detect in c("'false'", "'f'", "'FALSE'")) {
    DBI::dbExecute(con, paste(
      "CREATE OR REPLACE VIEW stored_reader AS", reader(auto_detect)
    ))
    for (input in list(dplyr::tbl(con, dbplyr::sql(reader(auto_detect))),
                       dplyr::tbl(con, "stored_reader"))) {
      result <- summarize_with_margins(
        input, k = sum(k, na.rm = TRUE), .grouping = rollup(g), .sort = "last"
      )
      expect_identical(last_sent_queries(details = TRUE)$purpose,
                       c("relation_catalog", "selection_proxy", "result"))
      result <- dplyr::collect(result)
      expect_identical(result$g, c("a", "b", "Total"))
      expect_equal(as.numeric(result$k), c(101, 7, 108))
    }
  }
  # A non-boolean string fails at bind, so these inputs name their columns.
  repeated <- sub("header = true", "auto_detect = 'true', header = true",
                  reader("'false'"), fixed = TRUE)
  for (sql in c(reader("'true'"), reader("'t'"), reader("'nope'"), repeated)) {
    input <- dplyr::tbl(con, dbplyr::sql(sql), vars = c("g", "k"))
    expect_error(
      summarize_with_margins(input, n = dplyr::n(), .grouping = rollup(g)),
      "DuckDB CSV input", fixed = TRUE, class = "marginplyr_error"
    )
    expect_equal(nrow(last_sent_queries()), 0L)
  }
})

test_that("reader-like catalog relations and CTEs retain typed inspection", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  DBI::dbExecute(con, "CREATE SCHEMA metadata")
  for (name in c("ordinary.csv", "ordinary.tsv", "ordinary.json",
                 "ordinary.jsonl", "ordinary.ndjson")) {
    identifier <- DBI::dbQuoteIdentifier(con, name)
    DBI::dbWriteTable(con, name, data.frame(k = 101L, label = "east"))
    DBI::dbWriteTable(con, DBI::Id(schema = "metadata", table = name),
                      data.frame(k = 101L, label = "east"))
    for (sql in c(
      paste("SELECT * FROM", identifier),
      paste0("SELECT * FROM metadata.", identifier),
      paste0("SELECT * FROM memory.metadata.", identifier),
      paste0("SELECT * FROM memory.", identifier),
      paste0("WITH ", identifier,
             " AS (SELECT 101 AS k, 'east' AS label) SELECT * FROM ",
             identifier)
    )) {
      source <- dplyr::tbl(con, dbplyr::sql(sql), vars = c("k", "label"))
      before <- serialize(source$lazy_query, NULL)
      plan <- inspect_grouping(
        source, .by = where(is.character),
        .grouping = grouping_set(where(is.numeric))
      )
      expect_identical(plan$fixed, "(label)")
      expect_identical(plan$included, "(k)")
      audit <- last_sent_queries(details = TRUE)
      expect_identical(sum(audit$purpose == "selection_proxy"), 1L)
      expect_identical(audit$purpose, if (startsWith(sql, "WITH")) {
        "selection_proxy"
      } else {
        c("relation_catalog", "selection_proxy")
      })
      expect_true(all(audit$status == "returned"))
      expect_identical(serialize(source$lazy_query, NULL), before)
      joined <- dplyr::left_join(source, dplyr::select(source, k), by = "k")
      expect_identical(inspect_grouping(
        joined, .by = where(is.character),
        .grouping = grouping_set(where(is.numeric))
      )$included, "(k)")
      # The rendered join's call-shaped heads are looked up in the catalog.
      expect_identical(last_sent_queries(details = TRUE)$purpose,
                       c("relation_catalog", "selection_proxy"))
    }
  }
})

test_that("reader-like relations follow search paths and temporary catalogs", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, "CREATE SCHEMA metadata")
  DBI::dbExecute(con, "SET search_path = 'metadata,main'")
  DBI::dbExecute(con, 'CREATE TABLE metadata."schema.csv" AS SELECT 101 AS k')
  DBI::dbExecute(con, 'CREATE TEMP TABLE "temporary.json" AS SELECT 101 AS k')
  DBI::dbExecute(con, 'CREATE VIEW metadata."view.json" AS SELECT 101 AS k')
  DBI::dbExecute(con, "CREATE MACRO current_database() AS 'unrelated'")
  DBI::dbExecute(con, "CREATE MACRO current_setting(setting) AS 'unrelated'")
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  for (name in c("schema.csv", "temporary.json", "view.json")) {
    source <- dplyr::tbl(con, dbplyr::sql(paste(
      "SELECT * FROM", DBI::dbQuoteIdentifier(con, name)
    )), vars = "k")
    expect_identical(inspect_grouping(
      source, .grouping = grouping_set(where(is.numeric))
    )$included, "(k)")
    audit <- last_sent_queries(details = TRUE)
    expect_identical(audit$purpose, c("relation_catalog", "selection_proxy"))
    expect_identical(audit$status, c("returned", "returned"))
  }
})

test_that("reader-like CTE names retain their SQL scope", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  for (name in c("local.csv", "local.json")) {
    identifier <- DBI::dbQuoteIdentifier(con, name)
    for (sql in c(
      paste0("WITH ", identifier, " AS (SELECT 101 AS k) TABLE ", identifier),
      paste0("WITH ", identifier, "(k) AS MATERIALIZED (SELECT 101) ",
             "SELECT * FROM ", identifier),
      paste0("SELECT * FROM (WITH ", identifier,
             " AS NOT MATERIALIZED (SELECT 101 AS k) TABLE ", identifier,
             ") AS nested"),
      paste0("WITH RECURSIVE ", identifier,
             "(k) AS (SELECT 101 UNION ALL SELECT k + 1 FROM ", identifier,
             " WHERE k < 102) SELECT * FROM ", identifier),
      paste0("WITH ", identifier, " AS (SELECT 101 AS k), derived AS (TABLE ",
             identifier, ") TABLE derived")
    )) {
      source <- dplyr::tbl(con, dbplyr::sql(sql), vars = "k")
      expect_identical(inspect_grouping(
        source, .grouping = grouping_set(where(is.numeric))
      )$included, "(k)")
      audit <- last_sent_queries(details = TRUE)
      expect_identical(audit$purpose, "selection_proxy")
      expect_identical(audit$status, "returned")
    }
  }
})

test_that("unresolved files stay refused outside CTE and catalog visibility", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  identifier <- DBI::dbQuoteIdentifier(con, path)
  DBI::dbExecute(con, "CREATE SCHEMA hidden")
  DBI::dbWriteTable(con, DBI::Id(schema = "hidden", table = path),
                    data.frame(k = 999L))
  DBI::dbExecute(con, "ATTACH ':memory:' AS other")
  DBI::dbWriteTable(
    con, DBI::Id(catalog = "other", schema = "main", table = path),
    data.frame(k = 999L)
  )
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  for (sql in c(
    paste("SELECT * FROM", identifier),
    paste0("WITH ", identifier, " AS (SELECT * FROM ", identifier,
           ") SELECT * FROM ", identifier),
    paste0("SELECT file.k FROM (WITH ", identifier,
           " AS (SELECT 1 AS k) TABLE ", identifier,
           ") AS bounded CROSS JOIN ", identifier, " AS file")
  )) {
    source <- dplyr::tbl(con, dbplyr::sql(sql), vars = "k")
    before <- serialize(source$lazy_query, NULL)
    expect_identical(inspect_grouping(
      source, .grouping = grouping_set(k)
    )$included, "(k)")
    expect_equal(nrow(last_sent_queries()), 0L)
    for (value in c("101", "source_tail")) {
      writeLines(c("k", value), path)
      native <- dplyr::collect(utils::head(source, 0L))
      expect_identical(is.numeric(native$k), identical(value, "101"))
      expect_error(inspect_grouping(
        source, .grouping = grouping_set(where(is.numeric))
      ), "source rows", fixed = TRUE, class = "marginplyr_error")
      expect_duckdb_catalog_only()
    }
    expect_identical(serialize(source$lazy_query, NULL), before)
    unlink(path)
  }
})

test_that("CSV replacement inspection refuses source-value inference", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  source <- dplyr::tbl(con, dbplyr::sql(paste0(
    "SELECT * FROM ", DBI::dbQuoteString(con, path)
  )), vars = "k")
  before <- serialize(source$lazy_query, NULL)
  established <- dplyr::tbl(con, dbplyr::sql("SELECT 101 AS k"), vars = "k")
  inputs <- list(
    source, dplyr::filter(source, k == k),
    dplyr::left_join(established, source, by = "k"),
    dplyr::left_join(source, established, by = "k")
  )
  expect_identical(
    inspect_grouping(source, .grouping = grouping_set(k))$included, "(k)"
  )
  expect_equal(nrow(last_sent_queries(details = TRUE)), 0L)

  for (value in c("101", "source_tail")) {
    writeLines(c("k", value), path)
    # Only the data row changes, exposing inference hidden by LIMIT 0.
    native <- dplyr::collect(utils::head(source, 0L))
    expect_identical(is.numeric(native$k), identical(value, "101"))
    for (input in inputs) {
      input_before <- serialize(input$lazy_query, NULL)
      expect_error(
        inspect_grouping(input, .by = where(is.numeric)),
        "source rows", fixed = TRUE, class = "marginplyr_error"
      )
      expect_duckdb_catalog_only()
      expect_error(
        inspect_grouping(input, .grouping = grouping_set(where(is.numeric))),
        "dplyr::collect()", fixed = TRUE, class = "marginplyr_error"
      )
      expect_duckdb_catalog_only()
      expect_identical(serialize(input$lazy_query, NULL), input_before)
    }
    expect_identical(as.character(dplyr::collect(source)$k), value)
  }
  unlink(path)
  expect_error(
    inspect_grouping(source, .by = where(is.numeric)),
    "source rows", fixed = TRUE, class = "marginplyr_error"
  )
  expect_identical(serialize(source$lazy_query, NULL), before)
})

test_that("CSV replacement guards follow SQL relation positions", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("k", "101"), path)
  quoted <- DBI::dbQuoteString(con, path)
  identifier <- DBI::dbQuoteIdentifier(con, path)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  for (sql in c(
    paste0("TABLE ", identifier),
    paste0("SELECT * FROM (TABLE ", identifier, ") AS t"),
    paste0("TABLE ", identifier, " UNION ALL TABLE ", identifier),
    paste0("FROM ", quoted),
    paste0("SELECT t.k FROM (SELECT 1 AS v) AS t0 JOIN ", quoted,
           " AS t ON true"),
    paste0("SELECT t.k FROM (SELECT 1 AS v) AS t0, ", quoted, " AS t"),
    paste0("SELECT k FROM (", identifier,
           " CROSS JOIN (SELECT 1 AS v) AS u)"),
    paste0("PIVOT ", quoted, " ON k IN (101) USING count(*)")
  )) {
    vars <- if (startsWith(sql, "PIVOT")) "101" else "k"
    source <- dplyr::tbl(con, dbplyr::sql(sql), vars = vars)
    expect_true(is.numeric(dplyr::collect(utils::head(source, 0L))[[1L]]))
    expect_identical(
      inspect_grouping(source, .grouping = grouping_set(everything()))$included,
      paste0("(", vars, ")")
    )
    expect_error(
      inspect_grouping(source, .grouping = grouping_set(where(is.numeric))),
      "source rows", fixed = TRUE, class = "marginplyr_error"
    )
    expect_duckdb_catalog_only()
  }
})

test_that("neighbouring relation and CTE spellings refuse CSV before binding", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  quoted <- DBI::dbQuoteString(con, path)
  identifier <- DBI::dbQuoteIdentifier(con, path)
  split <- DBI::dbQuoteString(con, sub("sv$", "", path))
  DBI::dbWriteTable(con, "by_name_source", data.frame(k = 101L))
  writeLines(c("k", "101"), path)
  # The stored definition keeps RECURSIVE and the anchor-term file reference.
  DBI::dbExecute(con, paste0(
    "CREATE VIEW anchored AS WITH RECURSIVE ", identifier, "(k) AS ",
    "(SELECT * FROM ", identifier, " UNION SELECT k FROM ", identifier,
    " WHERE false) SELECT * FROM ", identifier
  ))
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  refused <- list(
    list("SELECT * FROM anchored", "k"),
    list(paste0("SELECT 'x' AS g WHERE false UNION ALL BY NAME TABLE ",
                identifier), c("g", "k")),
    list(paste0("SELECT 'x' AS g WHERE false UNION BY NAME TABLE ",
                identifier), c("g", "k")),
    list(paste0("SELECT * FROM (FROM by_name_source UNION ALL BY NAME FROM ",
                quoted, ")"), "k"),
    list(paste0("SELECT * FROM (TABLE by_name_source UNION ALL BY NAME FROM ",
                quoted, ")"), "k"),
    # DuckDB concatenates string literals separated by a line break.
    list(paste0("SELECT * FROM ", split, "\n'sv'"), "k"),
    list(paste0("SELECT * FROM ", split, " -- continued\n  'sv'"), "k"),
    # A recursive CTE's own name is visible only in its recursive term.
    list(paste0("WITH RECURSIVE ", identifier, " AS (SELECT * FROM ",
                identifier, ") SELECT * FROM ", identifier), "k"),
    list(paste0("WITH RECURSIVE ", identifier, "(k) AS (SELECT * FROM ",
                identifier, " UNION SELECT k FROM ", identifier,
                " WHERE false) SELECT * FROM ", identifier), "k"),
    # USING KEY precedes AS without ending the CTE header.
    list(paste0("WITH RECURSIVE r(z) USING KEY (z) AS (SELECT 1 AS z UNION ",
                "SELECT z + 1 FROM r WHERE z < 1) TABLE ", identifier), "k")
  )
  for (value in c("101", "source_tail")) {
    writeLines(c("k", value), path)
    for (case in refused) {
      source <- dplyr::tbl(con, dbplyr::sql(case[[1L]]), vars = case[[2L]])
      expect_error(
        inspect_grouping(source, .grouping = grouping_set(where(is.numeric))),
        "source rows", fixed = TRUE, class = "marginplyr_error"
      )
      expect_duckdb_catalog_only()
      expect_error(
        summarize_with_margins(source, n = dplyr::n(), .grouping = rollup(k)),
        "DuckDB CSV input", fixed = TRUE, class = "marginplyr_error"
      )
      expect_duckdb_catalog_only()
    }
  }

  # Tables and explicit-schema readers keep one typed plan by name.
  explicit <- paste0(
    "read_csv(", quoted, ", columns = {'k': 'VARCHAR'}, auto_detect = false,",
    " header = true)"
  )
  for (value in c("101", "source_tail")) {
    writeLines(c("k", value), path)
    for (operand in c("TABLE by_name_source", paste("FROM", explicit))) {
      source <- dplyr::tbl(con, dbplyr::sql(paste0(
        "SELECT * FROM (FROM by_name_source UNION ALL BY NAME ", operand, ")"
      )), vars = "k")
      expect_identical(inspect_grouping(
        source, .grouping = grouping_set(where(is.character))
      )$included, if (startsWith(operand, "FROM")) "(k)" else "()")
      expect_identical(last_sent_queries(details = TRUE)$purpose,
                       c("relation_catalog", "selection_proxy"))
    }
  }
  # A continued literal outside a relation position stays a scalar string,
  # and a keyed recursion's self-reference in its recursive term is the CTE.
  for (case in list(
    list(paste0("SELECT ", split, "\n'sv' AS s, k FROM by_name_source"),
         c("s", "k")),
    list(paste0("WITH RECURSIVE ", identifier, "(k) USING KEY (k) AS ",
                "(SELECT 101 UNION SELECT k + 1 FROM ", identifier,
                " WHERE k < 102) TABLE ", identifier), "k")
  )) {
    source <- dplyr::tbl(con, dbplyr::sql(case[[1L]]), vars = case[[2L]])
    expect_identical(inspect_grouping(
      source, .grouping = grouping_set(where(is.numeric))
    )$included, "(k)")
    expect_identical(last_sent_queries(details = TRUE)$purpose,
                     c("relation_catalog", "selection_proxy"))
  }
})

test_that("PIVOT synonyms and file statements refuse CSV before binding", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  wide <- function(keyword, source) {
    dplyr::tbl(con, dbplyr::sql(paste(
      keyword, source, "ON g IN ('a', 'b') USING first(v) GROUP BY k"
    )), vars = c("k", "a", "b"))
  }
  long <- function(keyword, source) {
    dplyr::tbl(con, dbplyr::sql(paste(
      keyword, source, "ON v INTO NAME name VALUE value"
    )), vars = c("k", "g", "name", "value"))
  }
  stem <- sub("[.]csv$", "", path)
  spellings <- c(
    DBI::dbQuoteString(con, path), DBI::dbQuoteIdentifier(con, path),
    DBI::dbQuoteString(con, paste0(stem, ".tsv.gz")),
    DBI::dbQuoteString(con, paste0(stem, ".csv.zst")),
    DBI::dbQuoteString(con, file.path(dirname(path), "*.csv")),
    paste0("$path$", path, "$path$")
  )
  writeLines(c("k,g,v", "x,a,1", "x,b,2"), path)
  for (spelling in spellings) {
    for (input in list(wide("PIVOT_WIDER", spelling),
                       long("pivot_longer", spelling))) {
      expect_error(
        inspect_grouping(input, .grouping = grouping_set(where(is.numeric))),
        "DuckDB CSV input", fixed = TRUE, class = "marginplyr_error"
      )
      expect_duckdb_catalog_only()
      expect_error(
        inspect_grouping(input, .by = where(is.numeric)),
        "DuckDB CSV input", fixed = TRUE, class = "marginplyr_error"
      )
      expect_duckdb_catalog_only()
      expect_error(
        summarize_with_margins(input, n = dplyr::n(), .grouping = rollup(k)),
        "DuckDB CSV input", fixed = TRUE, class = "marginplyr_error"
      )
      expect_duckdb_catalog_only()
      expect_error(
        expand_with_margins(input, .grouping = rollup(k)),
        "DuckDB CSV input", fixed = TRUE, class = "marginplyr_error"
      )
      expect_duckdb_catalog_only()
    }
  }
  # The JSON family is decided by suffix, as it is for PIVOT.
  json <- DBI::dbQuoteString(con, paste0(stem, ".json"))
  for (keyword in c("PIVOT", "PIVOT_WIDER")) {
    expect_error(
      inspect_grouping(wide(keyword, json), .by = where(is.numeric)),
      "DuckDB JSON input", fixed = TRUE, class = "marginplyr_error"
    )
    expect_duckdb_catalog_only()
  }
  # SUMMARIZE, DESCRIBE and SHOW sniff a CSV file to report its columns,
  # with or without TABLE before it.
  for (keyword in c("SUMMARIZE", "DESCRIBE", "SHOW", "SUMMARIZE TABLE",
                    "DESCRIBE TABLE", "SHOW TABLE")) {
    for (sql in c(
      paste0("SELECT column_name, column_type FROM (", keyword, " ",
             DBI::dbQuoteString(con, path), ")"),
      paste(keyword, DBI::dbQuoteString(con, path))
    )) {
      statement <- dplyr::tbl(con, dbplyr::sql(sql),
                              vars = c("column_name", "column_type"))
      expect_error(
        inspect_grouping(statement, .by = where(is.character)),
        "DuckDB CSV input", fixed = TRUE, class = "marginplyr_error"
      )
      expect_duckdb_catalog_only()
    }
  }

  # Established schemas keep one typed plan whatever the file holds.
  DBI::dbWriteTable(con, "pivot_source", data.frame(
    k = "x", g = c("a", "b"), v = c("1", "2")
  ))
  explicit <- paste0(
    "read_csv(", DBI::dbQuoteString(con, path),
    ", columns = {'k': 'VARCHAR', 'g': 'VARCHAR', 'v': 'VARCHAR'},",
    " auto_detect = false, header = true)"
  )
  for (value in c("2", "source_tail")) {
    writeLines(c("k,g,v", "x,a,1", paste0("x,b,", value)), path)
    for (source in c("pivot_source", explicit)) {
      for (keyword in c("PIVOT_WIDER", "PIVOT_LONGER")) {
        input <- if (keyword == "PIVOT_WIDER") wide(keyword, source) else
          long(keyword, source)
        expect_identical(inspect_grouping(
          input, .grouping = grouping_set(where(is.character))
        )$included, if (keyword == "PIVOT_WIDER") "(k, a, b)" else
          "(k, g, name, value)")
        # A statement holding PIVOT is first asked, on a private database,
        # whether it is dynamic.
        expect_identical(
          last_sent_queries(details = TRUE)$purpose,
          c("relation_catalog", "dynamic_pivot_setup", "dynamic_pivot",
            "selection_proxy")
        )
      }
    }
  }
  for (keyword in c("SUMMARIZE", "DESCRIBE", "SHOW", "SUMMARIZE TABLE",
                    "DESCRIBE TABLE", "SHOW TABLE")) {
    statement <- dplyr::tbl(con, dbplyr::sql(paste0(
      "SELECT column_name, column_type FROM (", keyword, " pivot_source)"
    )), vars = c("column_name", "column_type"))
    expect_identical(inspect_grouping(
      statement, .grouping = grouping_set(where(is.character))
    )$included, "(column_name, column_type)")
  }
})

test_that("CSV replacement guards preserve ordinary values and non-CSV files", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".parquet")
  on.exit(unlink(path), add = TRUE)
  DBI::dbExecute(con, paste0(
    "COPY (SELECT 101 AS k, 'east.csv' AS label) TO ",
    DBI::dbQuoteString(con, path), " (FORMAT PARQUET)"
  ))
  parquet <- dplyr::tbl(con, dbplyr::sql(paste0(
    "SELECT * FROM ", DBI::dbQuoteString(con, path)
  )), vars = c("k", "label"))
  literal <- dplyr::tbl(con, dbplyr::sql(paste(
    'SELECT substring(coalesce("table", \'absent.csv\') FROM 1) AS label,',
    "101 AS k FROM (VALUES ('east', $$absent.tsv$$, E'absent.csv.gz'))",
    'AS t("table", a, b)',
    "WHERE 'absent.csv' = 'absent.csv' /* FROM 'absent.csv' */"
  )), vars = c("label", "k"))
  ordinary <- lapply(c("report.csv.zstd", "report.csv'"), function(name) {
    dplyr::copy_to(con, tibble::tibble(k = 101L, label = "east.csv"), name)
    dplyr::tbl(con, dbplyr::sql(paste(
      "SELECT * FROM", DBI::dbQuoteIdentifier(con, name)
    )), vars = c("k", "label"))
  })
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  inputs <- c(list(literal = literal, parquet = parquet), ordinary)
  for (i in seq_along(inputs)) {
    input <- inputs[[i]]
    plan <- inspect_grouping(
      input, .by = where(is.character),
      .grouping = grouping_set(where(is.numeric))
    )
    expect_identical(plan$fixed, "(label)")
    expect_identical(plan$included, "(k)")
    audit <- last_sent_queries(details = TRUE)
    expect_identical(audit$purpose, c("relation_catalog", "selection_proxy"))
    expect_true(all(audit$status == "returned"))
    expect_match(audit$sql[audit$purpose == "selection_proxy"],
                 "LIMIT 0", fixed = TRUE)
  }
})

test_that("CSV relation parsing keeps quoted identifiers out of SQL grammar", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  for (name in c(
    "select", "from", "join", "pivot", "unpivot", "table", "where",
    "order", "union", "all", "(", ")", ","
  )) {
    identifier <- DBI::dbQuoteIdentifier(con, name)
    literal <- dplyr::tbl(con, dbplyr::sql(paste0(
      "SELECT coalesce(", identifier, ", 'absent.csv') AS label,101 AS k ",
      "FROM (VALUES ('east')) AS control(", identifier, ")"
    )), vars = c("label", "k"))
    expect_true(is.numeric(dplyr::collect(utils::head(literal, 0L))$k))
    plan <- inspect_grouping(
      literal, .by = where(is.character),
      .grouping = grouping_set(where(is.numeric))
    )
    expect_identical(plan$fixed, "(label)")
    expect_identical(plan$included, "(k)")
    # The word alone, quoted or not, first asks a private database.
    expect_identical(last_sent_queries(details = TRUE)$purpose, c(
      "relation_catalog",
      if (grepl("pivot", name)) c("dynamic_pivot_setup", "dynamic_pivot"),
      "selection_proxy"
    ))
  }
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  for (name in c("select", "where", "(", ")", ",")) {
    DBI::dbWriteTable(con, name, data.frame(z = 1L))
    source <- dplyr::tbl(con, dbplyr::sql(paste0(
      "SELECT file.k FROM ", DBI::dbQuoteIdentifier(con, name),
      " AS ordinary JOIN ", DBI::dbQuoteString(con, path),
      " AS file ON true"
    )), vars = "k")
    before <- serialize(source$lazy_query, NULL)
    for (value in c("101", "source_tail")) {
      writeLines(c("k", value), path)
      native <- dplyr::collect(utils::head(source, 0L))
      expect_identical(is.numeric(native$k), identical(value, "101"))
      expect_error(
        inspect_grouping(source, .by = where(is.numeric)),
        "source rows", fixed = TRUE, class = "marginplyr_error"
      )
      expect_duckdb_catalog_only()
      expect_error(
        inspect_grouping(source, .grouping = grouping_set(where(is.numeric))),
        "source rows", fixed = TRUE, class = "marginplyr_error"
      )
      expect_duckdb_catalog_only()
    }
    expect_identical(serialize(source$lazy_query, NULL), before)
  }
})

test_that("qualified keywords preserve column and joined-relation scopes", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, "CREATE SCHEMA metadata")
  DBI::dbWriteTable(con, DBI::Id(schema = "metadata", table = "select"),
                    data.frame(z = 1L))
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  source <- dplyr::tbl(con, dbplyr::sql(paste0(
    "SELECT file.k FROM metadata.select AS ordinary JOIN ",
    DBI::dbQuoteString(con, path), " AS file ON true"
  )), vars = "k")
  for (value in c("101", "source_tail")) {
    writeLines(c("k", value), path)
    native <- dplyr::collect(utils::head(source, 0L))
    expect_identical(is.numeric(native$k), identical(value, "101"))
    expect_error(
      inspect_grouping(source, .grouping = grouping_set(where(is.numeric))),
      "source rows", fixed = TRUE, class = "marginplyr_error"
    )
  }
  literal <- dplyr::tbl(con, dbplyr::sql(paste(
    "SELECT row_value.from AS label, 'absent.csv' AS text,101 AS k",
    "FROM (SELECT {'from':'east'} AS row_value) AS control"
  )), vars = c("label", "text", "k"))
  expect_true(is.numeric(dplyr::collect(utils::head(literal, 0L))$k))
  plan <- inspect_grouping(
    literal, .grouping = grouping_set(where(is.numeric))
  )
  expect_identical(plan$included, "(k)")
})

test_that("qualified CSV names cannot hide replacement inference", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  directory <- tempfile()
  dir.create(directory)
  previous <- setwd(directory)
  on.exit({
    setwd(previous)
    unlink(directory, recursive = TRUE)
  }, add = TRUE)
  forms <- c(
    "replacement.csv", '"replacement".csv', 'replacement."csv"',
    '"replacement"."csv"', "ONLY replacement.csv",
    "ONLY (replacement.csv)", "replacement.more.csv",
    '"replacement.more".csv', '"replacement"."more"."csv"'
  )
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  for (form in forms) {
    source <- dplyr::tbl(con, dbplyr::sql(paste(
      "SELECT * FROM", form
    )), vars = "k")
    before <- serialize(source$lazy_query, NULL)
    expect_identical(
      inspect_grouping(source, .grouping = grouping_set(k))$included, "(k)"
    )
    expect_equal(nrow(last_sent_queries(details = TRUE)), 0L)
    expect_error(
      inspect_grouping(source, .by = where(is.numeric)),
      "source rows", fixed = TRUE, class = "marginplyr_error"
    )
    expect_duckdb_catalog_only()
    expect_error(
      inspect_grouping(source, .grouping = grouping_set(where(is.numeric))),
      "source rows", fixed = TRUE, class = "marginplyr_error"
    )
    expect_duckdb_catalog_only()
    expect_identical(serialize(source$lazy_query, NULL), before)
  }
  # ONLY is guarded syntactically; DuckDB 2 rejects it as a filename relation.
  native_forms <- forms[!startsWith(forms, "ONLY")]
  paths <- c(rep("replacement.csv", 4L), rep("replacement.more.csv", 3L))
  for (i in seq_along(native_forms)) {
    for (value in c("101", "source_tail")) {
      writeLines(c("k", value), paths[[i]])
      native <- DBI::dbGetQuery(con, paste(
        "SELECT * FROM", native_forms[[i]], "LIMIT 0"
      ))
      expect_identical(is.numeric(native$k), identical(value, "101"))
    }
    unlink(paths[[i]])
  }
  DBI::dbExecute(con, "CREATE SCHEMA metadata")
  DBI::dbExecute(con, "CREATE MACRO metadata.csv() AS TABLE SELECT 101 AS k")
  DBI::dbExecute(con, 'CREATE MACRO "reader.csv"() AS TABLE SELECT 101 AS k')
  for (form in c("metadata.csv()", '"reader.csv"()')) {
    source <- dplyr::tbl(con, dbplyr::sql(paste(
      "SELECT * FROM", form
    )), vars = "k")
    # A macro's body is opaque even when its name resembles a filename.
    expect_error(inspect_grouping(
      source, .grouping = grouping_set(where(is.numeric))
    ), "dplyr::collect()", fixed = TRUE, class = "marginplyr_error")
    expect_duckdb_catalog_only()
  }
})

test_that("equivalent CSV replacement spellings keep inference disabled", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  directory <- tempfile()
  dir.create(directory)
  directory <- normalizePath(directory, winslash = "/", mustWork = TRUE)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  stem <- if (.Platform$OS.type == "windows") "source'" else "source'\""
  for (extension in c(".csv", ".tsv", ".csv.gz", ".csv.zst", ".csv?part")) {
    path <- file.path(directory, paste0(stem, extension))
    actual <- sub("?", "1", path, fixed = TRUE)
    spellings <- c(
      DBI::dbQuoteString(con, path), DBI::dbQuoteIdentifier(con, path),
      paste0("E", DBI::dbQuoteString(con, path)),
      paste0("E", gsub("''", "\\'", DBI::dbQuoteString(con, path),
                       fixed = TRUE)),
      paste0("$path$", path, "$path$")
    )
    if (extension == ".csv") {
      spellings <- c(spellings, vapply(c("\\x2e", "\\056"), function(dot) {
        paste0("E", sub(".csv", paste0(dot, "csv"),
                        DBI::dbQuoteString(con, path), fixed = TRUE))
      }, character(1)))
    }
    for (spelling in spellings) {
      source <- dplyr::tbl(con, dbplyr::sql(paste0(
        "SELECT * FROM ", spelling
      )), vars = "k")
      before <- serialize(source$lazy_query, NULL)
      expect_identical(
        inspect_grouping(source, .grouping = grouping_set(k))$included, "(k)"
      )
      expect_equal(nrow(last_sent_queries(details = TRUE)), 0L)
      expect_error(
        inspect_grouping(source, .by = where(is.numeric)),
        "source rows", fixed = TRUE, class = "marginplyr_error"
      )
      expect_duckdb_catalog_only()
      expect_identical(serialize(source$lazy_query, NULL), before)
    }
    # E and dollar strings remain reader arguments on both DuckDB 1.5 and 2;
    # DuckDB 2 rejects them as filename relations.
    controls <- ifelse(
      startsWith(spellings, "E") | startsWith(spellings, "$"),
      paste0("read_csv_auto(", spellings, ")"), spellings
    )
    # COPY writes valid compressed controls without an extra dependency.
    DBI::dbExecute(con, paste0(
      "COPY (SELECT 101 AS k) TO ", DBI::dbQuoteString(con, actual),
      " (FORMAT CSV, HEADER, COMPRESSION ",
      if (extension == ".csv.gz") "GZIP" else
        if (extension == ".csv.zst") "ZSTD" else "NONE", ")"
    ))
    for (control in controls) {
      native <- DBI::dbGetQuery(con, paste(
        "SELECT * FROM", control, "LIMIT 0"
      ))
      expect_true(is.numeric(native$k))
    }
    unlink(actual)
  }
})

test_that("escaped uppercase CSV names retain their native filename", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- file.path(
    normalizePath(tempdir(), winslash = "/", mustWork = TRUE),
    basename(tempfile(fileext = ".CSV"))
  )
  on.exit(unlink(path), add = TRUE)
  spelling <- paste0("E", sub(
    ".CSV", "\\x2e\\x43\\x53\\x56", DBI::dbQuoteString(con, path),
    fixed = TRUE
  ))
  source <- dplyr::tbl(con, dbplyr::sql(paste(
    "SELECT * FROM", spelling
  )), vars = "k")
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  before <- serialize(source$lazy_query, NULL)
  expect_identical(
    inspect_grouping(source, .grouping = grouping_set(k))$included, "(k)"
  )
  expect_equal(nrow(last_sent_queries(details = TRUE)), 0L)
  expect_error(
    inspect_grouping(source, .grouping = grouping_set(where(is.numeric))),
    "source rows", fixed = TRUE, class = "marginplyr_error"
  )
  expect_duckdb_catalog_only()
  expect_identical(serialize(source$lazy_query, NULL), before)
  writeLines(c("k", "101"), path)
  native <- DBI::dbGetQuery(con, paste0(
    "SELECT k, filename FROM read_csv_auto(", spelling, ", filename=true)"
  ))
  expect_true(is.numeric(native$k))
  expect_identical(native$filename, path)
})

test_that("typed CSV inspection refuses before DuckDB can infer source types", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)

  for (reader in duckdb_test_table_functions(
    con, c("read_csv", "read_csv_auto", "read_single_csv_file")
  )) {
    for (sampling in c("", ", sample_size = -1")) {
      source <- dplyr::tbl(con, dbplyr::sql(paste0(
        "SELECT * FROM ", reader, "(", DBI::dbQuoteString(con, path),
        ", header = true", sampling, ")"
      )), vars = "k")
      before <- serialize(source$lazy_query, NULL)
      expect_identical(
        inspect_grouping(source, .grouping = grouping_set(k))$included, "(k)"
      )
      expect_equal(nrow(last_sent_queries(details = TRUE)), 0L)

      for (value in c("101", "source_tail")) {
        writeLines(c("k", value), path)
        # Only the value changes: native zero-row metadata infers different
        # types, so returning zero rows cannot establish absence of source work.
        native <- dplyr::collect(utils::head(source, 0L))
        expect_identical(is.numeric(native$k), identical(value, "101"))
        for (input in list(source, dplyr::filter(source, k == k))) {
          expect_error(
            inspect_grouping(input, .by = where(is.numeric)),
            "dplyr::collect()", fixed = TRUE, class = "marginplyr_error"
          )
          expect_equal(nrow(last_sent_queries(details = TRUE)), 0L)
          expect_error(
            inspect_grouping(input, .grouping = grouping_set(
              where(is.character)
            )),
            "source rows", fixed = TRUE, class = "marginplyr_error"
          )
          expect_equal(nrow(last_sent_queries(details = TRUE)), 0L)
        }
        # Explicit collection remains the caller's choice.
        expect_identical(as.character(dplyr::collect(source)$k), value)
      }
      unlink(path)
      # A file error would prove the binder was reached before the refusal.
      expect_error(
        inspect_grouping(source, .by = where(is.numeric)),
        "source rows", fixed = TRUE, class = "marginplyr_error"
      )
      expect_identical(serialize(source$lazy_query, NULL), before)
    }
  }
})

test_that("CSV refusal precedes even the reader's source-path evaluation", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("k", "101"), path)
  DBI::dbExecute(con, "CREATE SEQUENCE csv_source_work START 1")
  first <- DBI::dbGetQuery(con, "SELECT nextval('csv_source_work')")[[1L]]
  # DuckDB's binder evaluates nextval() while preparing the reader. Give that
  # write an explicit transaction rather than its read-only prepare transaction.
  DBI::dbBegin(con)
  source <- dplyr::tbl(con, dbplyr::sql(paste0(
    "SELECT * FROM read_csv(CASE WHEN nextval('csv_source_work') > 0 THEN ",
    DBI::dbQuoteString(con, path), " END, header = true, sample_size = -1)"
  )), vars = "k")
  # One restore, registered before the loop: on.exit(add = TRUE) runs in
  # registration order, so a per-pass restore leaves an earlier pass's value.
  old <- options("marginplyr.audit_sql")
  on.exit(options(old), add = TRUE)
  for (audit in c(FALSE, TRUE)) {
    options(marginplyr.audit_sql = audit)
    expect_error(
      inspect_grouping(source, .grouping = grouping_set(where(is.numeric))),
      "source rows", fixed = TRUE, class = "marginplyr_error"
    )
    expect_identical(
      DBI::dbGetQuery(con, "SELECT currval('csv_source_work')")[[1L]], first
    )
  }
  # The same source expression runs when its caller explicitly collects it.
  expect_identical(as.character(dplyr::collect(source)$k), "101")
  expect_gt(
    DBI::dbGetQuery(con, "SELECT currval('csv_source_work')")[[1L]], first
  )
  DBI::dbCommit(con)
})

test_that("explicit CSV schemas retain typed inspection without source work", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("k,label", "101,east", "source_tail,west"), path)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  ordinary <- dplyr::copy_to(
    con, tibble::tibble(k = 101L, label = "east"), "csv_control"
  )
  for (reader in c("read_csv", "read_csv_auto", '"read_csv"')) {
    source <- dplyr::tbl(con, dbplyr::sql(paste0(
      "SELECT * FROM ", reader, " /* outer /* nested */ comment */ (",
      DBI::dbQuoteString(con, path), ", header = true, auto_detect = false, ",
      "columns = {'k': 'INTEGER', 'label': 'VARCHAR'})"
    )), vars = c("k", "label"))
    before <- serialize(source$lazy_query, NULL)
    for (kind in c("reader", "table")) {
      input <- switch(kind, reader = source, table = ordinary)
      plan <- inspect_grouping(
        input, .by = where(is.character),
        .grouping = grouping_set(where(is.numeric))
      )
      expect_identical(plan$fixed, "(label)")
      expect_identical(plan$included, "(k)")
      audit <- last_sent_queries(details = TRUE)
      expected <- c("relation_catalog", "selection_proxy")
      expect_identical(audit$purpose, expected)
      expect_true(all(audit$status == "returned"))
      snapshot <- audit[audit$purpose == "selection_proxy", , drop = FALSE]
      expect_match(snapshot$sql, "system.main.query(", fixed = TRUE)
      expect_match(snapshot$sql, "LIMIT 0", fixed = TRUE)
    }
    # A zero-row result would still fail here if metadata converted source rows.
    expect_error(dplyr::collect(source), "Conversion Error", fixed = TRUE)
    expect_identical(serialize(source$lazy_query, NULL), before)
  }
})

test_that("SQL comments and values cannot opt a CSV reader out of the guard", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  missing_path <- DBI::dbQuoteString(con, tempfile(fileext = ".csv"))
  for (arguments in c(
    ", header = true /* auto_detect = false */",
    ", header = true -- auto_detect = false\n",
    ", nullstr = 'auto_detect = false'",
    ", columns = {'auto_detect': 'INTEGER'}, auto_detect = true",
    ", auto_detect = true, nullstr = $$auto_detect = false$$"
  )) {
    source <- dplyr::tbl(con, dbplyr::sql(paste0(
      'SELECT * FROM "read_csv"(', missing_path, arguments, ")"
    )), vars = "k")
    expect_error(
      inspect_grouping(source, .by = where(is.numeric)),
      "source rows", fixed = TRUE, class = "marginplyr_error"
    )
  }
  established <- dplyr::tbl(con, dbplyr::sql("SELECT 1 AS k"), vars = "k")
  unsafe <- dplyr::tbl(con, dbplyr::sql(paste0(
    "SELECT * FROM read_csv(", missing_path, ")"
  )), vars = "k")
  for (input in list(
    dplyr::left_join(established, unsafe, by = "k"),
    dplyr::left_join(unsafe, established, by = "k")
  )) {
    expect_error(
      inspect_grouping(input, .grouping = grouping_set(where(is.numeric))),
      "source rows", fixed = TRUE, class = "marginplyr_error"
    )
  }
  literal <- dplyr::tbl(con, dbplyr::sql(paste(
    "SELECT 'read_csv(' AS k, $$read_csv_auto($$ AS label, 1 AS value",
    "/* read_csv('absent.csv') */"
  )), vars = c("k", "label", "value"))
  expect_identical(
    inspect_grouping(literal, .grouping = grouping_set(
      where(is.character)
    ))$included,
    "(k, label)"
  )
})

test_that("CSV preflight preserves a metadata translation failure's record", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  source <- dplyr::tbl(con, dbplyr::sql("SELECT 1 AS k"), vars = "k")
  source <- dplyr::mutate(source, value = mean(k, trim = 0.1))
  error <- expect_error(
    inspect_grouping(source, .by = where(is.numeric)), "trim"
  )
  expect_false(inherits(error, "marginplyr_error"))
  audit <- last_sent_queries(details = TRUE)
  expect_identical(audit$purpose, "selection_proxy")
  expect_identical(audit$sql, NA_character_)
  expect_identical(audit$status, "errored")
})

test_that("CSV readers need an applied literal schema under auto_detect", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  quoted <- DBI::dbQuoteString(con, path)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  writeLines(c("k", "101"), path)
  # DuckDB infers types from rows under union_by_name without a schema. A
  # repeated option is refused whichever occurrence would apply; DuckDB 2.0
  # rejects the repetition at bind, so only an earlier version stores the view.
  stores_repeated <- utils::packageVersion("duckdb") < "2.0.0"
  for (case in list(
    list(arguments = paste0("[", quoted, "], auto_detect = false,",
                            " union_by_name = true"), repeated = FALSE),
    list(arguments = paste0("[", quoted, "], auto_detect := false,",
                            " union_by_name := true"), repeated = FALSE),
    list(arguments = paste0(quoted, ", auto_detect = false,",
                            " auto_detect = true"), repeated = TRUE),
    list(arguments = paste0(quoted, ", columns = {'k': 'BIGINT'},",
                            " auto_detect = false, auto_detect = true"),
         repeated = TRUE),
    list(arguments = paste0(quoted, ", auto_detect = true,",
                            " auto_detect = false, header = true,",
                            " columns = {'k': 'BIGINT'}"), repeated = TRUE)
  )) {
    for (reader in c("read_csv", "read_csv_auto")) {
      direct <- paste0("SELECT * FROM ", reader, "(", case$arguments, ")")
      view <- paste("CREATE OR REPLACE VIEW stored_reader AS", direct)
      spellings <- direct
      if (case$repeated && !stores_repeated) {
        expect_error(DBI::dbExecute(con, view), "Duplicate named argument",
                     fixed = TRUE)
      } else {
        DBI::dbExecute(con, view)
        spellings <- c(direct, "TABLE stored_reader")
      }
      for (sql in spellings) {
        input <- dplyr::tbl(con, dbplyr::sql(sql), vars = "k")
        for (operation in list(
          function() {
            inspect_grouping(input, .grouping = grouping_set(where(is.numeric)))
          },
          function() inspect_grouping(input, .by = where(is.numeric)),
          function() {
            summarize_with_margins(input, n = dplyr::n(), .grouping = rollup(k))
          },
          function() expand_with_margins(input, .grouping = rollup(k))
        )) {
          expect_error(
            operation(), "DuckDB CSV input", fixed = TRUE,
            class = "marginplyr_error"
          )
          # Only a stored view needs the catalog to reach its reader.
          if (startsWith(sql, "TABLE")) {
            expect_duckdb_catalog_only()
          } else {
            expect_equal(nrow(last_sent_queries()), 0L)
          }
        }
      }
    }
  }

  # An applied literal schema keeps one plan whatever the file holds.
  for (arguments in c(
    paste0("[", quoted, "], auto_detect = false, union_by_name = true,",
           " header = true, columns = {'k': 'BIGINT'}"),
    paste0(quoted, ", auto_detect = false, header = true,",
           " columns = struct_pack(k := 'BIGINT')"),
    paste0(quoted, ", auto_detect = false, header = true,",
           " columns = main.struct_pack(k := 'BIGINT')")
  )) {
    for (value in c("101", "source_tail")) {
      writeLines(c("k", value), path)
      input <- dplyr::tbl(con, dbplyr::sql(paste0(
        "SELECT * FROM read_csv(", arguments, ")"
      )), vars = "k")
      expect_identical(inspect_grouping(
        input, .grouping = grouping_set(where(is.numeric))
      )$included, "(k)")
      expect_identical(last_sent_queries(details = TRUE)$purpose,
                       c("relation_catalog", "selection_proxy"))
    }
  }
  DBI::dbExecute(con, "CREATE MACRO struct_pack(k) AS k")
  input <- dplyr::tbl(con, dbplyr::sql(paste0(
    "SELECT * FROM read_csv(", quoted, ", auto_detect = false, header = true,",
    " columns = struct_pack(k := 'BIGINT'))"
  )), vars = "k")
  expect_error(inspect_grouping(
    input, .grouping = grouping_set(where(is.numeric))
  ), "dplyr::collect()", fixed = TRUE, class = "marginplyr_error")
  expect_duckdb_catalog_only()
})

test_that("CSV schemas that are not string-typed struct literals refuse", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("k", "101"), path)
  quoted <- DBI::dbQuoteString(con, path)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  # An expression type and a non-string type leave the schema unknown.
  for (columns in c("{'k': 'BIG' || 'INT'}", "{'k': 'BIGINT', 'j': 1}")) {
    input <- dplyr::tbl(con, dbplyr::sql(paste0(
      "SELECT * FROM read_csv(", quoted, ", auto_detect = false,",
      " header = true, columns = ", columns, ")"
    )), vars = "k")
    expect_error(inspect_grouping(
      input, .grouping = grouping_set(where(is.numeric))
    ), "DuckDB CSV input", fixed = TRUE, class = "marginplyr_error")
    expect_equal(nrow(last_sent_queries()), 0L)
  }
})

test_that("a stored reader path over parenthesized operands stays typed", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("k", "101"), path)
  # DuckDB stores this path as `((struct).a || COALESCE(''))`, whose inner
  # parentheses do not enclose the whole argument.
  DBI::dbExecute(con, paste0(
    "CREATE VIEW stored_reader AS SELECT * FROM read_csv(",
    "({'a': ", DBI::dbQuoteString(con, path), "}).a || coalesce(''),",
    " auto_detect = false, header = true, columns = {'k': 'BIGINT'})"
  ))
  input <- dplyr::tbl(con, dbplyr::sql("TABLE stored_reader"), vars = "k")
  expect_identical(inspect_grouping(
    input, .grouping = grouping_set(where(is.numeric))
  )$included, "(k)")
})

test_that("WITH ORDINALITY declares no common table expression", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  for (sql in c(
    "SELECT * FROM range(2) WITH ORDINALITY",
    "SELECT * FROM range(2) WITH ORDINALITY AS t(k, n)"
  )) {
    native <- names(DBI::dbGetQuery(con, paste(sql, "LIMIT 0")))
    input <- dplyr::tbl(con, dbplyr::sql(sql), vars = native)
    expect_identical(inspect_grouping(
      input, .grouping = grouping_set(where(is.numeric))
    )$included, paste0("(", paste(native, collapse = ", "), ")"))
  }
})

test_that("escaped relation names match the catalog relation they spell", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  escapes <- c(n = "\n", r = "\r", t = "\t", b = "\b", f = "\f")
  # DuckDB 2.0 no longer accepts an escape string as a relation.
  relation_strings <- utils::packageVersion("duckdb") < "2.0.0"
  for (escape in names(escapes)) {
    # A CSV-like table name resolves to the table, not to a file, so the
    # spelling is no CSV input and the guard leaves it to DuckDB.
    name <- paste0("a", escapes[[escape]], "b.csv")
    DBI::dbWriteTable(con, name, data.frame(k = 1L))
    sql <- paste0("SELECT * FROM E'a\\", escape, "b.csv'")
    input <- dplyr::tbl(con, dbplyr::sql(sql), vars = "k")
    outcome <- tryCatch(inspect_grouping(
      input, .grouping = grouping_set(where(is.numeric))
    ), error = identity)
    if (relation_strings) {
      expect_identical(DBI::dbGetQuery(con, sql)$k, 1L)
      expect_identical(outcome$included, "(k)")
    } else {
      expect_false(inherits(outcome, "marginplyr_error"))
      expect_match(conditionMessage(outcome), "Parser Error", fixed = TRUE)
    }
  }
})

test_that("CSV-like names resolve through search paths and attachments", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, "CREATE SCHEMA s")
  DBI::dbExecute(con, 'CREATE TABLE s."x.csv" AS SELECT 1 AS k')
  # A qualified search-path entry names its own catalog.
  DBI::dbExecute(con, "SET search_path = 'memory.s'")
  input <- dplyr::tbl(con, dbplyr::sql('SELECT * FROM "x.csv"'), vars = "k")
  expect_identical(inspect_grouping(
    input, .grouping = grouping_set(where(is.numeric))
  )$included, "(k)")
  DBI::dbExecute(con, "RESET search_path")
  # An attached catalog outside the search path still qualifies a name.
  DBI::dbExecute(con, "ATTACH ':memory:' AS other")
  DBI::dbExecute(con, 'CREATE TABLE other.main."t.csv" AS SELECT 1 AS k')
  input <- dplyr::tbl(
    con, dbplyr::sql('SELECT * FROM other."t.csv"'), vars = "k"
  )
  expect_identical(inspect_grouping(
    input, .grouping = grouping_set(where(is.numeric))
  )$included, "(k)")
  # A four-part name matches no catalog relation and keeps the CSV refusal.
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  input <- dplyr::tbl(
    con, dbplyr::sql('SELECT * FROM a.b.c."d.csv"'), vars = "k"
  )
  expect_error(inspect_grouping(
    input, .grouping = grouping_set(where(is.numeric))
  ), "DuckDB CSV input", fixed = TRUE, class = "marginplyr_error")
  expect_duckdb_catalog_only()
})

test_that("cyclic stored views refuse before binding", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, "CREATE VIEW b AS SELECT 1 AS k")
  DBI::dbExecute(con, "CREATE VIEW a AS SELECT * FROM b")
  DBI::dbExecute(con, "CREATE OR REPLACE VIEW b AS SELECT * FROM a")
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  input <- dplyr::tbl(con, dbplyr::sql("TABLE a"), vars = "k")
  expect_error(inspect_grouping(
    input, .grouping = grouping_set(where(is.numeric))
  ), "DuckDB view", fixed = TRUE, class = "marginplyr_error")
  expect_duckdb_catalog_only()
})

test_that("malformed relation SQL is left to DuckDB's parser", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(con, "facts", data.frame(k = 1L))
  # An unclosed CTE body and a non-identifier name part.
  for (sql in c("WITH t AS (SELECT 1 AS k", "SELECT * FROM facts.1")) {
    input <- dplyr::tbl(con, dbplyr::sql(sql), vars = "k")
    error <- tryCatch(inspect_grouping(
      input, .grouping = grouping_set(where(is.numeric))
    ), error = identity)
    expect_false(inherits(error, "marginplyr_error"))
    expect_match(conditionMessage(error), "Parser Error", fixed = TRUE)
  }
})

test_that("a continued escape string spelling a CSV path is refused", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  # The quote in the name is spelled `\'`, which only an escape string reads.
  path <- tempfile(pattern = "it's", fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("k", "101"), path)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  head <- gsub("(['\\\\])", "\\\\\\1", sub("sv$", "", path))
  sql <- paste0("SELECT * FROM E'", head, "'\n'sv'")
  source <- dplyr::tbl(con, dbplyr::sql(sql), vars = "k")
  expect_error(
    inspect_grouping(source, .grouping = grouping_set(where(is.numeric))),
    "source rows", fixed = TRUE, class = "marginplyr_error"
  )
  expect_duckdb_catalog_only()
  expect_error(
    summarize_with_margins(source, n = dplyr::n(), .grouping = rollup(k)),
    "DuckDB CSV input", fixed = TRUE, class = "marginplyr_error"
  )
  expect_duckdb_catalog_only()
})

test_that("backtick-quoted relations refuse CSV as double quotes do (#1779)", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  if (utils::packageVersion("duckdb") < "2.0.0") {
    # DuckDB 1.5 has no backtick identifier; the operator reading below is
    # what its preflight follows.
    expect_error(DBI::dbGetQuery(con, "SELECT 1 AS `k`"), "syntax error",
                 fixed = TRUE)
  } else {
    # A backtick in the filename is spelled doubled inside a backtick span.
    path <- tempfile(pattern = "tick`name", fileext = ".csv")
    on.exit(unlink(path), add = TRUE)
    tick <- paste0("`", gsub("`", "``", path, fixed = TRUE), "`")
    reader <- paste0("read_csv_auto(", DBI::dbQuoteString(con, path), ")")
    writeLines(c("k", "101"), path)
    DBI::dbWriteTable(con, "src", data.frame(k = 101L))
    DBI::dbExecute(con, paste("CREATE VIEW v_csv AS SELECT * FROM", reader))
    old <- options(marginplyr.audit_sql = TRUE)
    on.exit(options(old), add = TRUE)
    refused <- list(
      list(paste("SELECT * FROM", tick), "k"),
      list(paste("TABLE", tick), "k"),
      list(paste("SELECT f.k FROM src AS s JOIN", tick, "AS f ON true"), "k"),
      list("SELECT * FROM `v_csv`", "k"),
      # A double quote inside a backtick span opens no identifier.
      list(paste("SELECT 1 AS `a\"b`, k FROM",
                 DBI::dbQuoteIdentifier(con, path)), c("a\"b", "k"))
    )
    for (value in c("101", "source_tail")) {
      writeLines(c("k", value), path)
      for (case in refused) {
        source <- dplyr::tbl(con, dbplyr::sql(case[[1L]]), vars = case[[2L]])
        expect_error(
          inspect_grouping(source, .grouping = grouping_set(where(is.numeric))),
          "source rows", fixed = TRUE, class = "marginplyr_error"
        )
        expect_duckdb_catalog_only()
        expect_error(
          summarize_with_margins(source, n = dplyr::n(), .grouping = rollup(k)),
          "DuckDB CSV input", fixed = TRUE, class = "marginplyr_error"
        )
        expect_duckdb_catalog_only()
      }
      # A quoted reader head is refused before any catalog read.
      source <- dplyr::tbl(con, dbplyr::sql(paste0(
        "SELECT * FROM `read_csv_auto`(", DBI::dbQuoteString(con, path), ")"
      )), vars = "k")
      expect_error(
        inspect_grouping(source, .grouping = grouping_set(where(is.numeric))),
        "source rows", fixed = TRUE, class = "marginplyr_error"
      )
      expect_equal(nrow(last_sent_queries(details = TRUE)), 0L)
    }
    # Refused before binding: an absent file would otherwise reach an IO error.
    unlink(path)
    source <- dplyr::tbl(con, dbplyr::sql(paste("SELECT * FROM", tick)),
                         vars = "k")
    expect_error(
      inspect_grouping(source, .grouping = grouping_set(where(is.numeric))),
      "source rows", fixed = TRUE, class = "marginplyr_error"
    )

    # A backtick CTE shadows the file it spells, and a backtick catalog name,
    # column name or source-free CTE keeps its typed plan.
    for (sql in c(
      paste0("WITH ", tick, " AS (SELECT 101 AS k) SELECT * FROM ",
             DBI::dbQuoteIdentifier(con, path)),
      "SELECT * FROM `src`",
      "SELECT `k` FROM src",
      "WITH `c` AS (SELECT 101 AS k) SELECT * FROM `c`"
    )) {
      source <- dplyr::tbl(con, dbplyr::sql(sql), vars = "k")
      expect_identical(inspect_grouping(
        source, .grouping = grouping_set(where(is.numeric))
      )$included, "(k)")
      expect_identical(
        setdiff(last_sent_queries(details = TRUE)$purpose, "relation_catalog"),
        "selection_proxy"
      )
    }
  }
})

test_that("a backtick span is SQL where DuckDB lexes an operator (#1779)", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("k", "101"), path)
  reader <- paste0("read_csv_auto(", DBI::dbQuoteString(con, path), ")")
  DBI::dbWriteTable(con, "src", data.frame(k = 101L))
  # A caller macro named after the operator lets DuckDB 1.5 bind the span.
  DBI::dbExecute(con, 'CREATE MACRO "`"(a, b) AS a')
  source <- dplyr::tbl(con, dbplyr::sql(paste0(
    "SELECT k `(SELECT first(k) FROM ", reader, ")` 1 AS y FROM src"
  )), vars = "y")
  if (utils::packageVersion("duckdb") < "2.0.0") {
    expect_true(is.numeric(dplyr::collect(utils::head(source, 0L))$y))
    expect_error(
      inspect_grouping(source, .grouping = grouping_set(where(is.numeric))),
      "source rows", fixed = TRUE, class = "marginplyr_error"
    )
  } else {
    # DuckDB 2.0 reads the span as one identifier, so nothing binds.
    expect_error(dplyr::collect(utils::head(source, 0L)), "Parser Error",
                 fixed = TRUE)
  }
})

test_that("read_single_csv_file() is held to the CSV reader rule (#1776)", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  if (!length(duckdb_test_table_functions(con, "read_single_csv_file"))) {
    # DuckDB 2.0's multi-file reader introduced the function.
    expect_true(utils::packageVersion("duckdb") < "2.0.0")
    return(invisible())
  }
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("k", "101"), path)
  quoted <- DBI::dbQuoteString(con, path)
  call <- function(head) paste0(head, "(", quoted, ")")
  reader <- call("read_single_csv_file")
  DBI::dbWriteTable(con, "src", data.frame(g = "a", v = 1L))
  DBI::dbExecute(con, paste("CREATE VIEW v_single AS SELECT * FROM", reader))
  authored <- function(sql, vars = "k") {
    dplyr::tbl(con, dbplyr::sql(sql), vars = vars)
  }
  fragment <- paste0("(SELECT max(k) FROM ", reader, ")")
  t <- dplyr::tbl(con, "src")
  inputs <- list(
    authored(paste("SELECT * FROM", reader)),
    authored(paste("SELECT * FROM", call("READ_SINGLE_CSV_FILE"))),
    authored(paste("SELECT * FROM", call('"read_single_csv_file"'))),
    authored(paste("SELECT * FROM", call("system.main.read_single_csv_file"))),
    authored(paste("WITH c AS (SELECT * FROM", reader, ") SELECT * FROM c")),
    authored(paste("SELECT", fragment, "AS k")),
    authored(paste("SELECT f.k FROM src AS s JOIN", reader, "AS f ON true")),
    authored("TABLE v_single"),
    dplyr::mutate(t, k = dplyr::sql(fragment)),
    dplyr::mutate(t, k = !!DBI::SQL(fragment))
  )
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  for (value in c("101", "source_tail")) {
    writeLines(c("k", value), path)
    # The native zero-row statement infers its type from the data row.
    native <- dplyr::collect(utils::head(inputs[[1L]], 0L))
    expect_identical(is.numeric(native$k), identical(value, "101"))
    for (input in inputs) {
      for (operation in list(
        function() {
          inspect_grouping(input, .grouping = grouping_set(where(is.numeric)))
        },
        function() {
          summarize_with_margins(input, n = dplyr::n(), .grouping = rollup(k))
        },
        function() expand_with_margins(input, .grouping = rollup(k))
      )) {
        expect_error(operation(), "DuckDB CSV input", fixed = TRUE,
                     class = "marginplyr_error")
        sent <- last_sent_queries(details = TRUE)
        expect_false("selection_proxy" %in% sent$purpose)
      }
    }
  }
  # Refused before binding: an absent file would otherwise reach an IO error.
  unlink(path)
  expect_error(
    inspect_grouping(inputs[[1L]], .grouping = grouping_set(where(is.numeric))),
    "source rows", fixed = TRUE, class = "marginplyr_error"
  )
  # An applied literal schema with detection disabled keeps one plan.
  explicit <- authored(paste0(
    "SELECT * FROM read_single_csv_file(", quoted,
    ", auto_detect = false, header = true, columns = {'k': 'VARCHAR'})"
  ))
  for (value in c("101", "source_tail")) {
    writeLines(c("k", value), path)
    expect_identical(inspect_grouping(
      explicit, .grouping = grouping_set(where(is.character))
    )$included, "(k)")
    expect_identical(
      setdiff(last_sent_queries(details = TRUE)$purpose, "relation_catalog"),
      "selection_proxy"
    )
  }
})
