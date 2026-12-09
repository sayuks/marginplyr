test_that("SQLite Boolean-word names survive Margin summary composition", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  input <- data.frame(p = c("north", "north", "south"),
                      g = c("a", "b", "a"), v = c(2L, 3L, 7L))
  case <- 0L
  for (word in c("TRUE", "FALSE", "true", "false", "TrUe", "FaLsE")) {
    for (role in c("dimension", "fixed", "summary", "identifier")) {
      data <- input
      dimension <- if (identical(role, "dimension")) word else "g"
      fixed <- if (identical(role, "fixed")) word else "p"
      output <- if (identical(role, "summary")) word else "amount"
      id <- if (identical(role, "identifier")) word else "set"
      names(data)[1:2] <- c(fixed, dimension)
      source <- dplyr::copy_to(con, data, paste0("source_", case))
      control <- dplyr::summarise(
        source, !!output := sum(v, na.rm = TRUE),
        .by = dplyr::all_of(c(fixed, dimension))
      )
      expect_identical(names(dplyr::collect(control)),
                       c(fixed, dimension, output))
      expect_equal(dplyr::collect(control)[[output]], c(2L, 3L, 7L))
      for (rollup_plan in c(FALSE, TRUE)) {
        for (label in list(NULL, NA_character_, "Total")) {
          for (sort in c("none", "first", "last")) {
            case <- case + 1L
            spec <- if (rollup_plan) rollup(!!rlang::sym(dimension)) else
              grouping_set(!!rlang::sym(dimension))
            query <- summarize_with_margins(
              source, !!output := sum(v, na.rm = TRUE),
              .by = dplyr::all_of(fixed), .grouping = spec,
              .id = id, .margin_label = label, .sort = sort
            )
            margin <- if (is.null(label) || is.na(label)) {
              NA_character_
            } else {
              label
            }
            expected <- data.frame(
              p = c("north", "north", "south"),
              g = c("a", "b", "a"), set = c(1L, 1L, 1L),
              amount = c(2L, 3L, 7L)
            )
            if (rollup_plan) {
              expected <- rbind(expected, data.frame(
                p = c("north", "south"), g = rep(margin, 2L),
                set = c(2L, 2L), amount = c(5L, 7L)
              ))
              if (!identical(sort, "none")) {
                order <- if (identical(sort, "first")) {
                  c(4L, 1L, 2L, 5L, 3L)
                } else {
                  c(1L, 2L, 4L, 3L, 5L)
                }
                expected <- expected[order, , drop = FALSE]
              }
            }
            names(expected) <- c(fixed, dimension, id, output)
            rownames(expected) <- NULL
            destination <- paste0("result_", case)
            computed <- dplyr::compute(query, name = destination)
            for (result in list(dplyr::collect(query),
                                dplyr::collect(computed))) {
              actual <- as.data.frame(result)
              if (identical(sort, "none")) {
                actual <- actual[vctrs::vec_order(actual), , drop = FALSE]
                expected <- expected[vctrs::vec_order(expected), , drop = FALSE]
                rownames(actual) <- rownames(expected) <- NULL
              }
              expect_identical(actual, expected,
                               info = paste(word, role, rollup_plan,
                                            sort, case))
            }
            expect_identical(DBI::dbListFields(con, destination),
                             names(expected))
          }
        }
      }
    }
  }
})

test_that("SQLite Boolean-word summaries keep values and compute options", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(
    con, data.frame(g = "a", v = 2L, ..MARGINPLYR_BOOLEAN_1 = 4L),
    "boolean_options_source"
  )
  offset <- 3L
  query <- summarize_with_margins(
    source, `TRUE` = sum(.data$v, na.rm = TRUE) + .env$offset,
    `FALSE` = "TRUE", .env = dplyr::n(), .grouping = grouping_set(g)
  )
  expected <- data.frame(g = "a", `TRUE` = 5L, `FALSE` = "TRUE", .env = 1L,
                         check.names = FALSE)
  expect_equal(as.data.frame(dplyr::collect(query)), expected)
  computed <- dplyr::compute(
    query, name = "boolean_options_result", temporary = FALSE,
    indexes = list("true"), unique_indexes = list(c("g", "FALSE")),
    sql_options = dbplyr::sql_options(cte = TRUE)
  )
  expect_equal(as.data.frame(dplyr::collect(computed)), expected)
  index <- DBI::dbGetQuery(con, "PRAGMA index_list(boolean_options_result)")
  expect_identical(nrow(index), 2L)
  indexed <- lapply(index$name, function(name) {
    DBI::dbGetQuery(con, paste0(
      "PRAGMA index_info(", DBI::dbQuoteIdentifier(con, name), ")"
    ))$name
  })
  expect_true(any(vapply(indexed, identical, logical(1), "TRUE")))
  expect_true(any(vapply(indexed, identical, logical(1), c("g", "FALSE"))))
  # An index is named from the table and its columns' private aliases.
  expect_identical(
    sort(index$name, method = "radix"),
    c("boolean_options_result_..marginplyr_boolean_1_",
      "boolean_options_result_g_..marginplyr_boolean_2")
  )
})

test_that("SQLite Boolean-word names retain empty declared types", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  for (value in list(NA_integer_, NA_real_, NA_character_)) {
    source <- dplyr::copy_to(con, data.frame(`TRUE` = value, v = 2L,
                                             check.names = FALSE),
                             paste0("boolean_type_", typeof(value)))
    for (empty in c(FALSE, TRUE)) {
      input <- if (empty) dplyr::filter(source, v < 0L) else source
      for (sort in c("none", "first", "last")) {
        query <- summarize_with_margins(
          input, amount = sum(v, na.rm = TRUE), bit = grouping_bit(`TRUE`),
          .grouping = grouping_set(`TRUE`), .id = "FALSE",
          .margin_label = NULL, .sort = sort
        )
        destination <- paste("boolean_declared", typeof(value), empty, sort,
                             sep = "_")
        computed <- dplyr::compute(query, name = destination)
        for (result in list(dplyr::collect(query), dplyr::collect(computed),
                            dplyr::collect(query, n = 0L))) {
          expect_identical(names(result), c("TRUE", "FALSE", "amount", "bit"))
          expect_identical(typeof(result[["TRUE"]]), typeof(value))
          expect_identical(typeof(result[["FALSE"]]), "integer")
          expect_true(is.numeric(result$bit))
        }
        schema <- DBI::dbGetQuery(con, paste0(
          "PRAGMA table_info(",
          DBI::dbQuoteIdentifier(con, destination), ")"
        ))
        expected_type <- switch(typeof(value), integer = "INT", double = "REAL",
                                character = "TEXT")
        expect_identical(schema$type[1:2], c(expected_type, "INT"))
      }
    }
  }
})

test_that("SQLite Boolean-word names work without a requested identifier", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(
    con, data.frame(`TRUE` = c("a", "b"), v = c(2L, 3L), check.names = FALSE),
    "boolean_no_id"
  )
  for (sort in c("none", "first", "last")) {
    query <- summarize_with_margins(
      source, `FALSE` = sum(v, na.rm = TRUE),
      .grouping = rollup(`TRUE`), .margin_label = NULL, .sort = sort
    )
    expected <- data.frame(`TRUE` = c("a", "b", NA_character_),
                           `FALSE` = c(2L, 3L, 5L), check.names = FALSE)
    if (identical(sort, "first")) expected <- expected[c(3L, 1L, 2L), ]
    rownames(expected) <- NULL
    for (result in list(dplyr::collect(query),
                        dplyr::collect(dplyr::compute(query)))) {
      expect_identical(as.data.frame(result), expected)
    }
    prefix <- dplyr::collect(query, n = 1L)
    expect_identical(as.data.frame(prefix), expected[1L, , drop = FALSE])
  }
})

test_that("SQLite Boolean-word construction leaves the source unread", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(con, data.frame(`TRUE` = "a", v = 2L,
                                           check.names = FALSE), "boolean_lazy")
  build <- function() {
    testthat::local_mocked_bindings(
      dbSendQuery = function(...) stop("unexpected source read"),
      .package = "DBI"
    )
    summarize_with_margins(
      dplyr::arrange(source, `TRUE`), `FALSE` = sum(v, na.rm = TRUE),
      .grouping = rollup(`TRUE`), .margin_label = NULL, .sort = "last"
    )
  }
  query <- build()
  expect_s3_class(query, "tbl_lazy")
  DBI::dbExecute(con, "INSERT INTO boolean_lazy VALUES ('a', 3)")
  expect_identical(dplyr::collect(query)[["FALSE"]], c(5L, 5L))
})

test_that("SQLite Boolean-word summary sources survive share joins", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(con, data.frame(g = c("a", "b"), v = c(2L, 3L)),
                           "boolean_shares")
  query <- summarize_with_margins(
    source, `TRUE` = sum(v, na.rm = TRUE), `FALSE` = share_of_total(`TRUE`),
    .grouping = rollup(g), .sort = "last", .check_share_source = FALSE
  )
  for (result in list(dplyr::collect(query),
                      dplyr::collect(dplyr::compute(query)))) {
    expect_identical(names(result), c("g", "TRUE", "FALSE"))
    expect_identical(result[["TRUE"]], c(2L, 3L, 5L))
    expect_equal(result[["FALSE"]], c(0.4, 0.6, 1))
  }
})

test_that("failed Boolean-word materialization restores an overwritten table", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(con, data.frame(g = c("a", "b"), v = c(2L, 2L)),
                           "boolean_rollback_source")
  dplyr::copy_to(con, data.frame(saved = 9L), "boolean_rollback_result")
  query <- summarize_with_margins(
    source, `TRUE` = sum(v, na.rm = TRUE), .grouping = grouping_set(g)
  )
  expect_error(dplyr::compute(
    query, name = "boolean_rollback_result", overwrite = TRUE,
    unique_indexes = list("TRUE")
  ), "UNIQUE constraint failed")
  expect_identical(DBI::dbReadTable(con, "boolean_rollback_result"),
                   data.frame(saved = 9L))
})

test_that("SQLite Boolean-word compute leaves index checks to dbplyr", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(con, data.frame(g = c("a", "b"), v = c(2L, 2L)),
                           "boolean_index_source")
  query <- summarize_with_margins(
    source, `TRUE` = sum(v, na.rm = TRUE), .grouping = grouping_set(g)
  )
  before <- DBI::dbListTables(con)
  # The ordinary route, temporary and persistent, raises dbplyr's diagnostic.
  for (temporary in c(TRUE, FALSE)) {
    expect_error(
      dplyr::compute(query, name = paste0("boolean_index_", temporary),
                     temporary = temporary, indexes = list(c("TRUE", "nope"))),
      "The following columns are missing from `indexes`", fixed = TRUE
    )
    expect_error(
      dplyr::compute(query, name = paste0("boolean_unique_", temporary),
                     temporary = temporary, unique_indexes = list("nope")),
      "The following columns are missing from `unique_indexes`", fixed = TRUE
    )
  }
  expect_identical(DBI::dbListTables(con), before)
})

test_that("SQLite Boolean-word compute ignores unresolved views, triggers", {
  skip_if_suggest_absent("RSQLite", "DBI")
  # Each shape on a fresh connection under one obstacle: what collect()
  # returns beside the computed table's rows, declared types and indexes.
  materialize <- function(obstacle) {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    DBI::dbWriteTable(con, "facts", data.frame(g = c("a", "b", "a"),
                                               v = c(1, 2, 3)))
    DBI::dbWriteTable(con, "payload", data.frame(
      g = c("a", "b", "a"), true = c(4L, 5L, 6L)
    ))
    DBI::dbExecute(con, "CREATE TABLE gone (z INTEGER)")
    DBI::dbExecute(con, "CREATE TEMP TABLE temp_gone (z INTEGER)")
    switch(obstacle,
      none = NULL,
      temp_view = DBI::dbExecute(
        con, "CREATE TEMP VIEW stale AS SELECT z FROM temp_gone"
      ),
      main_view = DBI::dbExecute(
        con, "CREATE VIEW main.stale AS SELECT z FROM gone"
      ),
      trigger = DBI::dbExecute(con, paste(
        "CREATE TRIGGER stale AFTER INSERT ON facts",
        "BEGIN INSERT INTO gone VALUES (1); END"
      )),
      legacy = {
        DBI::dbExecute(
          con, "CREATE TEMP VIEW stale AS SELECT z FROM temp_gone"
        )
        DBI::dbExecute(con, "PRAGMA legacy_alter_table = ON")
      }
    )
    DBI::dbExecute(con, "DROP TABLE gone")
    DBI::dbExecute(con, "DROP TABLE temp.temp_gone")
    rename_mode <- DBI::dbGetQuery(con, "PRAGMA legacy_alter_table")
    source <- dplyr::tbl(con, "facts")
    summary <- summarize_with_margins(
      source, true = sum(v, na.rm = TRUE), .grouping = rollup(g),
      .sort = "last"
    )
    shapes <- rlang::exprs(
      default = dplyr::compute(summary),
      persistent = dplyr::compute(
        summary, name = "o", temporary = FALSE, indexes = list("true"),
        unique_indexes = list(c("g", "TRUE"))
      ),
      derived = dplyr::compute(
        dplyr::mutate(summary, w = true + 1), name = "d", temporary = FALSE
      ),
      expansion = dplyr::compute(
        expand_with_margins(
          dplyr::tbl(con, "payload"), .grouping = rollup(g),
          .sort = "last"
        ),
        name = "e", temporary = FALSE, indexes = list("true")
      ),
      # Last: the published temp.facts shadows the source of the others.
      rename_last = dplyr::compute(
        summary, name = "facts", indexes = list("true")
      )
    )
    out <- lapply(names(shapes), function(shape) {
      computed <- eval(shapes[[shape]])
      query <- computed$lazy_query
      while (!inherits(query, "lazy_base_remote_query")) query <- query$x
      table <- query$x
      parts <- dbplyr::table_path_components(table, con)[[1L]]
      schema <- if (length(parts) == 2L) parts[[1L]] else "main"
      pragma <- function(what, name) {
        DBI::dbGetQuery(con, paste0(
          "PRAGMA ", DBI::dbQuoteIdentifier(con, schema), ".", what, "(",
          DBI::dbQuoteIdentifier(con, name), ")"
        ))
      }
      indexes <- pragma("index_list", parts[[length(parts)]])
      out <- list(
        rows = as.data.frame(dplyr::collect(computed)),
        table_rows = DBI::dbGetQuery(con, paste(
          "SELECT * FROM", table, "ORDER BY rowid"
        )),
        types = pragma("table_xinfo", parts[[length(parts)]])[
          c("name", "type")
        ],
        indexes = lapply(indexes$name, function(name) {
          list(unique = indexes$unique[indexes$name == name],
               columns = pragma("index_info", name)$name)
        })
      )
      key <- vapply(out$indexes, function(index) {
        paste(index$columns, collapse = ",")
      }, character(1))
      out$indexes <- out$indexes[order(key)]
      out
    })
    names(out) <- names(shapes)
    expect_identical(DBI::dbGetQuery(con, "PRAGMA legacy_alter_table"),
                     rename_mode)
    out
  }
  reference <- materialize("none")
  expect_identical(reference$default$rows$true, c(4, 2, 6))
  expect_identical(reference$persistent$types,
                   data.frame(name = c("g", "true"), type = c("TEXT", "")))
  expect_identical(
    reference$persistent$indexes,
    list(list(unique = 1L, columns = c("g", "true")),
         list(unique = 0L, columns = "true"))
  )
  expect_identical(reference$expansion$rows$true, c(4L, 6L, 5L, 4L, 5L, 6L))
  for (obstacle in c("temp_view", "main_view", "trigger", "legacy")) {
    expect_identical(materialize(obstacle), reference, label = obstacle)
  }
})

test_that("SQLite Boolean-word compute adds only its destination", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "facts", data.frame(g = c("a", "b", "a"), v = 1:3))
  # Valid before the call; it would read the published temp.facts by name.
  DBI::dbExecute(con, "CREATE TEMP VIEW reader AS SELECT v FROM facts")
  DBI::dbExecute(con, "CREATE TEMP TABLE gone (z INTEGER)")
  DBI::dbExecute(con, "CREATE TEMP VIEW stale AS SELECT z FROM gone")
  DBI::dbExecute(con, "DROP TABLE temp.gone")
  relations <- function() {
    DBI::dbGetQuery(con, paste(
      "SELECT 'main' AS db, name FROM main.sqlite_master",
      "UNION ALL SELECT 'temp', name FROM temp.sqlite_master ORDER BY 1, 2"
    ))
  }
  before <- relations()
  summary <- summarize_with_margins(
    dplyr::tbl(con, "facts"), true = sum(v, na.rm = TRUE),
    .grouping = rollup(g), .sort = "last"
  )
  expansion <- expand_with_margins(
    dplyr::rename(dplyr::tbl(con, "facts"), true = v),
    .grouping = rollup(g), .sort = "last"
  )
  # A unique index on the expansion's repeated key fails the fill, before
  # the insert on the ordinary route and after it on the rename-last route.
  expect_error(dplyr::compute(
    expansion, name = "o", temporary = FALSE, unique_indexes = list("g")
  ), "Can't create index|UNIQUE constraint")
  expect_error(dplyr::compute(
    expansion, name = "facts", unique_indexes = list("g")
  ), "Can't create index")
  expect_identical(relations(), before)

  out <- dplyr::compute(summary, name = "facts", indexes = list("TRUE"))
  expect_identical(dplyr::collect(out)$true, c(4L, 2L, 6L))
  # ANALYZE adds the statistics tables beside the destination and its index.
  added <- dplyr::anti_join(relations(), before, by = c("db", "name"))
  expect_identical(
    added,
    data.frame(db = "temp",
               name = c("facts", "facts_..marginplyr_boolean_1", "sqlite_stat1",
                        "sqlite_stat4"))
  )
  expect_identical(
    DBI::dbGetQuery(
      con, "PRAGMA temp.index_info(`facts_..marginplyr_boolean_1`)"
    )$name,
    "true"
  )
})

# SQLite accepts `NA` as a declared type, so a column missing from the created
# table would otherwise be declared with it rather than refused.
test_that("recreating an empty SQLite table refuses an unreported column", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE main.created (a INTEGER)")
  destination <- dbplyr::as_table_path(
    DBI::Id(schema = "main", table = "created"), con
  )
  expect_error(
    sqlite_recreate_empty_table(con, destination, c("a", "b"), c("a", "TRUE")),
    "did not report a declared type for every column", fixed = TRUE
  )
  expect_identical(DBI::dbListFields(con, "created"), "a")
})

test_that("an output named like a Boolean alias leaves the anchor's source", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(
    con, 'CREATE TABLE alias_named ("TRUE" TEXT COLLATE NOCASE, g TEXT, v INT)'
  )
  DBI::dbExecute(
    con, "INSERT INTO alias_named VALUES ('p', 'a', 1), ('q', 'b', 2)"
  )
  result <- summarize_with_margins(
    dplyr::tbl(con, "alias_named"), `..marginplyr_boolean_1` = dplyr::n(),
    .grouping = rollup(`TRUE`, g), .margin_label = NA_character_
  )
  # The anchor is the compound's first SELECT, so it is what gives `TRUE` the
  # source's NOCASE collation; one reading NULL there compares by case.
  matched <- dplyr::collect(dplyr::filter(result, `TRUE` == "P"))
  expect_identical(sort(matched$g, na.last = TRUE), c("a", NA))
  expect_identical(matched[["..marginplyr_boolean_1"]], c(1L, 1L))
})
