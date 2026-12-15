test_that("SQLite Boolean-word expansions support limiting and filtering", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(
    con, data.frame(g = "a", `TRUE` = 7L, check.names = FALSE), "facts"
  )
  query <- expand_with_margins(source, .grouping = rollup(g))
  expected <- data.frame(g = c("a", "Total"), `TRUE` = c(7L, 7L),
                         check.names = FALSE)
  expect_identical(as.data.frame(dplyr::collect(head(query, 1L))),
                   expected[1L, , drop = FALSE])
  expect_identical(as.data.frame(dplyr::collect(dplyr::filter(query, TRUE))),
                   expected)
  computed <- dplyr::compute(query, name = "saved", analyze = FALSE)
  for (control in list(source, computed)) {
    expect_identical(as.data.frame(dplyr::collect(head(control, 1L))),
                     expected[1L, , drop = FALSE])
  }
  # Ordinary SQLite unions can normalize TRUE to column2. This control checks
  # execution and values; the expansion above also promises the public name.
  ordinary <- dplyr::union_all(source, dplyr::mutate(source, g = "Total"))
  for (derived in list(head(ordinary, 1L), dplyr::filter(ordinary, TRUE))) {
    actual <- dplyr::collect(derived)
    expect_identical(actual[[2L]], rep(7L, nrow(actual)))
  }
})

test_that("SQLite Boolean-word expansion schemas compose across shapes", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  input <- data.frame(p = c("north", "north", "south"),
                      g = c("b", "a", "a"), v = c(7L, 19L, 29L),
                      ..MARGINPLYR_BOOLEAN_1 = c(3L, 5L, 11L))
  sort_rows <- function(data) {
    dplyr::arrange(data, dplyr::across(dplyr::everything()))
  }
  for (word in c("TRUE", "FALSE", "true", "false", "TrUe", "FaLsE")) {
    for (role in c("dimension", "fixed", "payload", "identifier")) {
      fixed <- if (identical(role, "fixed")) word else "p"
      dimension <- if (identical(role, "dimension")) word else "g"
      payload <- if (identical(role, "payload")) word else "v"
      identifier <- if (identical(role, "identifier")) word else "set"
      data <- input
      names(data)[1:3] <- c(fixed, dimension, payload)
      source <- dplyr::copy_to(con, data, "schema_source", overwrite = TRUE)
      for (empty in c(FALSE, TRUE)) {
        selected <- if (empty) head(source, 0L) else source
        for (label in list(NULL, "Total")) {
          for (sort in c("none", "first", "last")) {
            ids <- if (identical(role, "identifier")) {
              list(identifier)
            } else {
              list(NULL, identifier)
            }
            for (id in ids) {
              info <- paste(word, role, empty, label, sort, id)
              query <- expand_with_margins(
                selected, .by = dplyr::all_of(fixed),
                .grouping = rollup(dplyr::all_of(dimension)),
                .margin_label = label, .id = id, .sort = sort
              )
              margin <- if (is.null(label)) NA_character_ else label
              expected <- data.frame(
                p = rep(input$p, 2L), g = c(input$g, rep(margin, 3L)),
                set = rep(1:2, each = 3L), v = rep(input$v, 2L),
                ..MARGINPLYR_BOOLEAN_1 = rep(input$..MARGINPLYR_BOOLEAN_1, 2L)
              )
              names(expected)[1:4] <- c(fixed, dimension, identifier, payload)
              if (identical(sort, "first")) {
                expected <- expected[c(4L, 5L, 2L, 1L, 6L, 3L), ]
              } else if (identical(sort, "last")) {
                expected <- expected[c(2L, 1L, 4L, 5L, 3L, 6L), ]
              }
              if (is.null(id)) expected[[identifier]] <- NULL
              if (empty) expected <- expected[FALSE, , drop = FALSE]
              rownames(expected) <- NULL
              computed <- dplyr::compute(
                query, name = "schema_result", overwrite = TRUE,
                analyze = FALSE
              )
              for (direct in list(query, computed)) {
                actual <- as.data.frame(dplyr::collect(direct))
                if (!identical(sort, "none")) {
                  keys <- c(fixed, dimension, id)
                  expect_identical(actual[keys], expected[keys], info = info)
                }
                expect_identical(sort_rows(actual), sort_rows(expected),
                                 info = info)
              }
              for (derived in list(query, computed)) {
                filtered <- as.data.frame(dplyr::collect(
                  dplyr::filter(derived, TRUE)
                ))
                expect_identical(names(filtered), names(expected), info = info)
                expect_identical(nrow(filtered), nrow(expected), info = info)
                if (!empty) {
                  expect_equal(sort_rows(filtered), sort_rows(expected),
                               info = info)
                }
                limited <- as.data.frame(dplyr::collect(head(derived, 1L)))
                expect_identical(names(limited), names(expected), info = info)
                expect_identical(nrow(limited), if (empty) 0L else 1L,
                                 info = info)
                if (!empty) {
                  expect_identical(nrow(dplyr::anti_join(
                    limited, expected, by = names(expected)
                  )), 0L, info = info)
                }
              }
            }
          }
        }
      }
    }
  }
})

test_that("SQLite Boolean-word composition beside .env stays lazy", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(
    con, data.frame(`TRUE` = "a", `FALSE` = 7L, .env = "x",
                    check.names = FALSE), "lazy_source"
  )
  tables <- DBI::dbListTables(con)
  build <- function() {
    unexpected <- function(...) stop("unexpected database execution")
    testthat::local_mocked_bindings(
      dbSendQuery = unexpected, dbSendStatement = unexpected,
      dbExecute = unexpected, dbGetQuery = unexpected,
      dbExistsTable = unexpected, .package = "DBI"
    )
    query <- expand_with_margins(
      source, .grouping = rollup(dplyr::all_of("TRUE")),
      .id = "set", .sort = "last"
    )
    derived <- dplyr::filter(query, TRUE)
    expect_s3_class(dbplyr::sql_render(head(derived, 1L)), "sql")
    derived
  }
  query <- build()
  expect_identical(DBI::dbListTables(con), tables)
  DBI::dbExecute(con, "INSERT INTO lazy_source VALUES ('b', 19, 'y')")
  actual <- as.data.frame(dplyr::collect(query))
  expected <- data.frame(
    `TRUE` = c("a", "b", "Total", "Total"), set = c(1L, 1L, 2L, 2L),
    `FALSE` = c(7L, 19L, 7L, 19L), .env = c("x", "y", "x", "y"),
    check.names = FALSE
  )
  expect_identical(names(actual), names(expected))
  expect_identical(
    dplyr::arrange(actual, .data$set, .data[["FALSE"]]), expected
  )
})

test_that("SQLite Boolean-word aliases survive repeated query layers", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(
    con, data.frame(`TRUE` = c("b", "a"), `FALSE` = c(7L, 19L),
                    .env = c("x", "y"), check.names = FALSE), "layer_source"
  )
  query <- expand_with_margins(
    source, .grouping = rollup(dplyr::all_of("TRUE")), .id = "set"
  )
  derived <- query |>
    dplyr::mutate(..MARGINPLYR_BOOLEAN_1 = 99L) |>
    dplyr::mutate(changed = .data[["FALSE"]] + .data$..MARGINPLYR_BOOLEAN_1) |>
    dplyr::select(-dplyr::all_of("..MARGINPLYR_BOOLEAN_1")) |>
    dplyr::filter(.data$changed > 110L)
  expected <- data.frame(
    `TRUE` = c("a", "Total"), set = c(1L, 2L), `FALSE` = c(19L, 19L),
    .env = c("y", "y"), changed = c(118L, 118L), check.names = FALSE
  )
  for (cte in c(FALSE, TRUE)) {
    actual <- as.data.frame(dplyr::collect(
      derived, sql_options = dbplyr::sql_options(cte = cte)
    ))
    expect_identical(dplyr::arrange(actual, .data$set), expected)
    limited <- as.data.frame(dplyr::collect(derived, n = 1L))
    expect_identical(names(limited), names(expected))
    expect_identical(nrow(limited), 1L)
    expect_identical(limited[["FALSE"]], 19L)
    expect_identical(limited$changed, 118L)
  }
  expect_identical(dplyr::collect(query)[["FALSE"]], c(7L, 19L, 7L, 19L))
})

# The collected value and the number of statements sent while collecting it.
count_statements <- function(code) {
  count <- 0L
  send <- DBI::dbSendQuery
  value <- testthat::with_mocked_bindings(
    code, .package = "DBI",
    dbSendQuery = function(...) {
      count <<- count + 1L
      send(...)
    }
  )
  list(value = value, count = count)
}

test_that("SQLite set-operation inputs keep an unreferenced Boolean word", {
  skip_if_suggest_absent("RSQLite", "DBI")
  # The caller never names the column; SQLite renames it to `columnN` below a
  # compound or collapsed subquery, so the summary must not reference it there.
  facts <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "x"), v = 1:3,
                      word = 4:6)
  inputs <- list(
    union_all = function(t) dplyr::union_all(t, t),
    union = function(t) dplyr::union(t, t),
    intersect = function(t) dplyr::intersect(t, t),
    setdiff = function(t) dplyr::setdiff(t, dplyr::filter(t, v > 100L)),
    collapse = function(t) dplyr::collapse(t),
    filtered = function(t) dplyr::filter(dplyr::union_all(t, t), v > 0L)
  )
  # Each places the input where the walk reaches it: bare, or through select
  # layers and the left input of joins.
  joins <- list(
    none = function(x, con) x,
    left = function(x, con) dplyr::left_join(x, dplyr::tbl(con, "o"), by = "g"),
    inner = function(x, con) {
      dplyr::inner_join(x, dplyr::tbl(con, "o"), by = "g")
    },
    semi = function(x, con) dplyr::semi_join(x, dplyr::tbl(con, "o"), by = "g"),
    anti = function(x, con) dplyr::anti_join(x, dplyr::tbl(con, "o"), by = "g"),
    chained = function(x, con) {
      dplyr::left_join(joins$left(x, con), dplyr::tbl(con, "o2"), by = "h")
    },
    filtered = function(x, con) dplyr::filter(joins$left(x, con), v > 0L),
    mutated = function(x, con) dplyr::mutate(joins$left(x, con), u = v * 2L)
  )
  for (word in c("TRUE", "fAlSe")) {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    data <- facts
    names(data)[4L] <- word
    DBI::dbWriteTable(con, "boolean_facts", data)
    DBI::dbWriteTable(con, "plain_facts", facts)
    DBI::dbWriteTable(con, "o", data.frame(g = "a", w = 10L))
    DBI::dbWriteTable(con, "o2", data.frame(h = c("x", "y"), z = 1:2))
    for (input in names(inputs)) {
      for (join in names(joins)) {
        # Every input meets a left join; the other join shapes take one
        # compound and one collapsed input.
        if (!join %in% c("none", "left") &&
              !input %in% c("union_all", "collapse")) next
        for (plan in list(rollup(g, h), grouping_set(g, h))) {
          for (sort in c("none", "last")) {
            info <- paste(word, input, join, sort)
            summarise <- function(table) {
              summarize_with_margins(
                joins[[join]](inputs[[input]](dplyr::tbl(con, table)), con),
                s = sum(v, na.rm = TRUE), .grouping = plan, .sort = sort
              )
            }
            plain <- summarise("plain_facts")
            boolean <- summarise("boolean_facts")
            expected <- dplyr::collect(plain)
            sent <- count_statements(dplyr::collect(boolean))
            collected <- sent$value
            expect_identical(sent$count,
                             count_statements(dplyr::collect(plain))$count,
                             info = info)
            expect_identical(names(collected), names(expected), info = info)
            expect_equal(dplyr::arrange(collected, g, h),
                         dplyr::arrange(expected, g, h), info = info)
            computed <- dplyr::collect(dplyr::compute(boolean))
            expect_equal(dplyr::arrange(computed, g, h),
                         dplyr::arrange(expected, g, h), info = info)
          }
        }
      }
    }
    DBI::dbDisconnect(con)
  }
})

# An expansion over these inputs renders the positional binding; its rows are
# what has to stay.
test_that("SQLite set-operation expansions keep rows beside a Boolean word", {
  skip_if_suggest_absent("RSQLite", "DBI")
  facts <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "x"), v = 1:3,
                      word = 4:6)
  inputs <- list(
    union_all = function(t) dplyr::union_all(t, t),
    union = function(t) dplyr::union(t, t),
    intersect = function(t) dplyr::intersect(t, t),
    collapse = function(t) dplyr::collapse(t),
    filtered = function(t) dplyr::filter(dplyr::union_all(t, t), v > 0L)
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  o <- dplyr::copy_to(con, data.frame(g = "a", w = 10L), "o")
  o2 <- dplyr::copy_to(con, data.frame(h = c("x", "y"), z = 1:2), "o2")
  joins <- list(
    none = function(x) x,
    left = function(x) dplyr::left_join(x, o, by = "g"),
    semi = function(x) dplyr::semi_join(x, o, by = "g"),
    chained = function(x) {
      dplyr::left_join(dplyr::left_join(x, o, by = "g"), o2, by = "h")
    }
  )
  boolean <- facts
  names(boolean)[4L] <- "TRUE"
  DBI::dbWriteTable(con, "boolean_facts", boolean)
  DBI::dbWriteTable(con, "plain_facts", facts)
  for (input in names(inputs)) {
    for (join in names(joins)) {
      for (sort in c("none", "last")) {
        expand <- function(table) {
          dplyr::collect(expand_with_margins(
            joins[[join]](inputs[[input]](dplyr::tbl(con, table))),
            .grouping = rollup(g, h), .sort = sort
          ))
        }
        plain <- expand("plain_facts")
        boolean <- expand("boolean_facts")
        names(boolean)[names(boolean) == "TRUE"] <- "word"
        info <- paste(input, join, sort)
        expect_gt(nrow(plain), nrow(facts))
        expect_equal(boolean[names(plain)], plain, info = info)
      }
    }
  }
})

# Over raw `sql()` the name reaches the walk through any layer that produces an
# output with it, so each of these is bound by position and keeps its rows.
test_that("SQLite raw sql() keeps rows beneath a layer naming a Boolean word", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "facts", data.frame(
    g = c("a", "a", "b"), h = c("x", "y", "x"), v = c(1, 2, 3),
    flag = c(1L, 0L, 1L)
  ))
  raw <- dplyr::tbl(con, dplyr::sql("SELECT * FROM facts"))
  layers <- list(
    summarise = function(name) {
      dplyr::summarise(
        dplyr::group_by(raw, g, h),
        v = sum(v, na.rm = TRUE), !!name := dplyr::n(), .groups = "drop"
      )
    },
    select = function(name) dplyr::select(raw, g, h, v, !!name := flag),
    mutate = function(name) dplyr::mutate(raw, !!name := flag),
    rename = function(name) dplyr::rename(raw, !!name := flag)
  )
  verbs <- list(
    expand = function(input) {
      expand_with_margins(input, .grouping = rollup(g, h), .sort = "last")
    },
    summary = function(input) {
      summarize_with_margins(
        input, s = sum(v, na.rm = TRUE), .grouping = rollup(g, h),
        .sort = "last"
      )
    }
  )
  for (layer in names(layers)) {
    for (verb in names(verbs)) {
      info <- paste(layer, verb)
      boolean <- verbs[[verb]](layers[[layer]]("TRUE"))
      plain <- dplyr::collect(verbs[[verb]](layers[[layer]]("word")))
      collected <- dplyr::collect(boolean)
      names(collected)[names(collected) == "TRUE"] <- "word"
      expect_gt(nrow(plain), 3L)
      expect_equal(collected[names(plain)], plain, info = info)
      expect_match(
        paste(dbplyr::sql_render(boolean), collapse = " "),
        "marginplyr_boolean_source_2", info = info
      )
    }
  }
})

# A layer between two joins can create the word over a Boolean-free union; the
# outer join's left input then carries it and the inner join's does not.
test_that("SQLite Boolean word made between joins over a union keeps rows", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  t <- dplyr::copy_to(con, data.frame(g = c("a", "a", "b"),
                                      h = c("x", "y", "x"), v = 1:3,
                                      word = 4:6), "facts")
  o <- dplyr::copy_to(con, data.frame(g = "a", w = 10L), "o")
  o2 <- dplyr::copy_to(con, data.frame(h = c("x", "y"), z = 1:2), "o2")
  summarise <- function(name) {
    joined <- dplyr::left_join(dplyr::union_all(t, t), o, by = "g")
    input <- dplyr::left_join(dplyr::mutate(joined, !!name := word * 2L), o2,
                              by = "h")
    summarize_with_margins(input, s = sum(v, na.rm = TRUE),
                           .grouping = rollup(g, h))
  }
  expected <- dplyr::arrange(dplyr::collect(summarise("word2")), g, h)
  expect_gt(nrow(expected), 3L)
  for (word in c("TRUE", "fAlSe")) {
    expect_equal(dplyr::arrange(dplyr::collect(summarise(word)), g, h),
                 expected, info = word)
  }
})

# A word a set operation on a join's right input supplies, and the join's
# select list names, leaves the input unbound, alone or beside a word from the
# left, directly below the summary or beneath a further join; the left-word
# control shows the marker names a bound input, which a right or full join over
# that input does not bind, alone or beneath a further join.
test_that("SQLite Boolean word from a join's right input stays unbound", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  facts <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "x"), v = 1:3,
                      word = 4:6)
  plain <- dplyr::copy_to(con, facts, "plain_facts")
  names(facts)[4L] <- "TRUE"
  boolean <- dplyr::copy_to(con, facts, "boolean_facts")
  right <- dplyr::copy_to(con, data.frame(g = "a", `TRUE` = 10L,
                                          check.names = FALSE), "right")
  o <- dplyr::copy_to(con, data.frame(g = "a", w = 10L), "o")
  o2 <- dplyr::copy_to(con, data.frame(h = c("x", "y"), z = 1:2), "o2")
  rendered <- function(input) {
    paste(dbplyr::sql_render(summarize_with_margins(
      input, s = sum(v, na.rm = TRUE), .grouping = rollup(g, h)
    )), collapse = " ")
  }
  right_word <- dplyr::left_join(dplyr::union_all(plain, plain),
                                 dplyr::union_all(right, right), by = "g")
  nested <- dplyr::left_join(dplyr::mutate(right_word, u = v * 2L), o2,
                             by = "h")
  right_false <- dplyr::copy_to(con, data.frame(g = "a", fAlSe = 10L),
                                "right_false")
  both_words <- dplyr::left_join(
    dplyr::union_all(boolean, boolean),
    dplyr::union_all(right_false, right_false), by = "g"
  )
  folded_beside <- dplyr::mutate(dplyr::rename(right_word, fAlSe = word),
                                 u = v * 2L)
  word_alone <- dplyr::select(right_false, fAlSe)
  cross_named <- dplyr::cross_join(dplyr::union_all(boolean, boolean),
                                   dplyr::union_all(word_alone, word_alone))
  # Every column of the right input, in its order but not adjacent in the
  # select list, which dbplyr names one by one.
  pair <- dplyr::copy_to(con, data.frame(k = 1L, fAlSe = 10L), "pair")
  apart <- dplyr::select(
    dplyr::cross_join(dplyr::union_all(boolean, boolean),
                      dplyr::union_all(pair, pair)),
    g, k, h, v, `TRUE`, fAlSe
  )
  for (input in list(right_word, nested, both_words, folded_beside,
                     cross_named, apart)) {
    expect_no_match(rendered(input), "marginplyr_boolean_source_2",
                    fixed = TRUE)
  }
  left_word <- dplyr::left_join(dplyr::union_all(boolean, boolean), o,
                                by = "g")
  expect_match(rendered(left_word), "marginplyr_boolean_source_2",
               fixed = TRUE)
  # The same input under a right or full join stays unbound (#1948).
  for (join in list(dplyr::right_join, dplyr::full_join)) {
    outer <- join(dplyr::union_all(boolean, boolean), o, by = "g")
    for (input in list(outer, dplyr::left_join(outer, o2, by = "h"))) {
      expect_no_match(rendered(input), "marginplyr_boolean_source_2",
                      fixed = TRUE)
    }
  }
})

# A word from a right input dbplyr writes as its star, beside a left word,
# reads no name SQLite renamed there.
test_that("SQLite Boolean word beside a right input's star keeps rows", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  facts <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "x"), v = 1:3,
                      word = 4:6)
  plain <- dplyr::copy_to(con, facts, "plain_facts")
  names(facts)[4L] <- "TRUE"
  boolean <- dplyr::copy_to(con, facts, "boolean_facts")
  pair <- dplyr::copy_to(con, data.frame(k = 1L, fAlSe = 10L), "pair")
  pair_twin <- dplyr::copy_to(con, data.frame(k = 1L, word2 = 10L),
                              "pair_twin")
  keyed <- dplyr::copy_to(con, data.frame(g2 = "a", fAlSe = 10L), "keyed")
  keyed_twin <- dplyr::copy_to(con, data.frame(g2 = "a", word2 = 10L),
                               "keyed_twin")
  joins <- list(
    cross = function(left, right) {
      dplyr::cross_join(dplyr::union_all(left, left),
                        dplyr::union_all(right, right))
    },
    keep = function(left, right) {
      dplyr::left_join(dplyr::union_all(left, left),
                       dplyr::union_all(right, right),
                       by = dplyr::join_by(g == g2), keep = TRUE)
    }
  )
  summarise <- function(input) {
    dplyr::arrange(dplyr::collect(summarize_with_margins(
      input, s = sum(v, na.rm = TRUE), .grouping = rollup(g, h)
    )), g, h)
  }
  expect_equal(summarise(joins$cross(boolean, pair)),
               summarise(joins$cross(plain, pair_twin)))
  expect_equal(summarise(joins$keep(boolean, keyed)),
               summarise(joins$keep(plain, keyed_twin)))
})

# A `rename()` or bare `mutate()` that dbplyr folds into a join's own select
# list makes the word from a left or a right column; a layer or a further join
# above that join makes the join a subquery.
test_that("SQLite Boolean word a join's select list makes keeps rows", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  t <- dplyr::copy_to(con, data.frame(g = c("a", "a", "b"),
                                      h = c("x", "y", "x"), v = 1:3,
                                      word = 4:6), "facts")
  o <- dplyr::copy_to(con, data.frame(g = "a", w = 10L), "o")
  o2 <- dplyr::copy_to(con, data.frame(h = c("x", "y"), z = 1:2), "o2")
  inputs <- list(
    above = function(name) {
      joined <- dplyr::left_join(dplyr::union_all(t, t), o, by = "g")
      dplyr::mutate(dplyr::rename(joined, !!name := word), u = v * 2L)
    },
    right = function(name) {
      joined <- dplyr::left_join(dplyr::union_all(t, t), o, by = "g")
      dplyr::mutate(dplyr::rename(joined, !!name := w), u = v * 2L)
    },
    semi = function(name) {
      renamed <- dplyr::rename(dplyr::union_all(t, t), !!name := word)
      dplyr::left_join(dplyr::semi_join(renamed, o, by = "g"), o2, by = "h")
    }
  )
  for (input in names(inputs)) {
    summarise <- function(name) {
      dplyr::arrange(dplyr::collect(summarize_with_margins(
        inputs[[input]](name), s = sum(v, na.rm = TRUE),
        .grouping = rollup(g, h)
      )), g, h)
    }
    expected <- summarise("word2")
    for (word in c("TRUE", "fAlSe")) {
      expect_equal(summarise(word), expected, info = paste(input, word))
    }
  }
})

# A Boolean word renamed from a bare right table's column that is itself a
# different Boolean word, with a layer above the join.
test_that("SQLite Boolean word renamed from another right word keeps rows", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  t <- dplyr::copy_to(con, data.frame(g = c("a", "a", "b"),
                                      h = c("x", "y", "x"), v = 1:3,
                                      word = 4:6), "facts")
  for (from in c("TRUE", "fAlSe", "word3")) {
    right <- data.frame(g = "a", x = 10L)
    names(right)[2L] <- from
    DBI::dbWriteTable(con, paste0("right_", from), right)
  }
  inputs <- list(
    left = function(from, to) {
      joined <- dplyr::left_join(dplyr::union_all(t, t),
                                 dplyr::tbl(con, paste0("right_", from)),
                                 by = "g")
      dplyr::mutate(dplyr::rename(joined, !!to := !!rlang::sym(from)),
                    u = v * 2L)
    },
    inner = function(from, to) {
      joined <- dplyr::inner_join(dplyr::union_all(t, t),
                                  dplyr::tbl(con, paste0("right_", from)),
                                  by = "g")
      dplyr::mutate(dplyr::rename(joined, !!to := !!rlang::sym(from)),
                    u = v * 2L)
    },
    bare_mutate = function(from, to) {
      joined <- dplyr::left_join(dplyr::union_all(t, t),
                                 dplyr::tbl(con, paste0("right_", from)),
                                 by = "g")
      dplyr::mutate(dplyr::mutate(joined, !!to := !!rlang::sym(from)),
                    u = v * 2L)
    }
  )
  for (input in names(inputs)) {
    summarise <- function(from, to) {
      dplyr::arrange(dplyr::collect(summarize_with_margins(
        inputs[[input]](from, to), s = sum(v, na.rm = TRUE),
        .grouping = rollup(g, h)
      )), g, h)
    }
    expected <- summarise("word3", "word2")
    expect_gt(nrow(expected), 3L)
    expect_equal(summarise("TRUE", "fAlSe"), expected, info = input)
    expect_equal(summarise("fAlSe", "TRUE"), expected, info = input)
  }
})

# Expect `summarize_with_margins()` over `input(word)` to return the rows, and
# send the statements, of the same call over `input(twin)`, for each word,
# plan and sort. `input` takes the column's name and returns the input
# carrying it.
expect_boolean_twin_summary <- function(input, info, twin = "word2",
                                        words = c("TRUE", "fAlSe")) {
  sorted <- function(rows) {
    rows <- as.data.frame(rows)
    rows <- rows[order(rows[[1L]], rows[[2L]]), , drop = FALSE]
    rownames(rows) <- NULL
    rows
  }
  # Quoted, since the columns they name exist only in the input.
  plans <- list(quote(rollup(g, h)), quote(grouping_set(g, h)))
  sum_v <- quote(sum(v, na.rm = TRUE))
  for (plan in plans) {
    for (sort in c("none", "last")) {
      summarise <- function(data) {
        rlang::inject(summarize_with_margins(
          data, s = !!sum_v, .grouping = !!plan, .sort = sort
        ))
      }
      # `tbl()` reads its columns, so each input is built before counting.
      twin_input <- input(twin)
      twin_built <- count_statements(summarise(twin_input))
      expected <- count_statements(dplyr::collect(twin_built$value))
      expect_gt(nrow(expected$value), 0L)
      for (word in words) {
        label <- paste(info, word, deparse(plan), sort)
        word_input <- input(word)
        built <- count_statements(summarise(word_input))
        expect_identical(built$count, twin_built$count, info = label)
        sent <- count_statements(dplyr::collect(built$value))
        expect_identical(sent$count, expected$count, info = label)
        expect_equal(sorted(sent$value), sorted(expected$value), info = label)
        computed <- dplyr::collect(dplyr::compute(built$value))
        expect_equal(sorted(computed), sorted(expected$value), info = label)
      }
    }
  }
}

# Each `facts_<word>` table carries an unreferenced fourth column named `word`.
boolean_twin_tables <- function(con, words = c("TRUE", "fAlSe", "word2")) {
  facts <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "x"), v = 1:3,
                      word = 4:6)
  for (word in words) {
    names(facts)[4L] <- word
    DBI::dbWriteTable(con, paste0("facts_", word), facts)
  }
  DBI::dbWriteTable(con, "o", data.frame(g = "a", w = 10L))
  DBI::dbWriteTable(con, "o2", data.frame(h = c("x", "y"), z = 1:2))
}

# A plain table carrying the word passes a join before the summary reads it,
# so the join or a layer above it reads the word from a subquery (#1948).
test_that("SQLite plain table with a Boolean word under a join keeps rows", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  boolean_twin_tables(con)
  o <- dplyr::tbl(con, "o")
  o2 <- dplyr::tbl(con, "o2")
  inputs <- list(
    filter_left = function(t) {
      dplyr::left_join(dplyr::filter(t, v > 0L), o, by = "g")
    },
    filter_inner = function(t) {
      dplyr::inner_join(dplyr::filter(t, v > 0L), o, by = "g")
    },
    filter_semi = function(t) {
      dplyr::semi_join(dplyr::filter(t, v > 0L), o, by = "g")
    },
    left_mutate = function(t) {
      dplyr::mutate(dplyr::left_join(t, o, by = "g"), u = v * 2L)
    },
    left_mutate_left = function(t) {
      dplyr::left_join(inputs$left_mutate(t), o2, by = "h")
    },
    filter_left_left = function(t) {
      dplyr::left_join(inputs$filter_left(t), o2, by = "h")
    },
    left_mutate_mutate = function(t) {
      dplyr::mutate(inputs$left_mutate(t), u2 = u + 1L)
    },
    expanded_left = function(t) {
      expanded <- dplyr::compute(
        expand_with_margins(t, .grouping = rollup(g, h)),
        name = paste0("expanded_", dbplyr::op_vars(t)[[4L]]),
        overwrite = TRUE, temporary = TRUE
      )
      dplyr::left_join(dplyr::filter(expanded, !is.na(v)), o, by = "g")
    }
  )
  for (input in names(inputs)) {
    expect_boolean_twin_summary(
      function(word) inputs[[input]](dplyr::tbl(con, paste0("facts_", word))),
      info = input
    )
  }
})

# The word comes from a bare table beside a join over a Boolean-free source:
# the right table's own column, or the left table's column a `rename()` folded
# into the join's select list renames. Neither is a stop, so the join binds the
# input (#1948).
test_that("SQLite Boolean word beside a join's bare table is bound", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  boolean_twin_tables(con, words = "word")
  for (word in c("TRUE", "fAlSe", "word2")) {
    right <- data.frame(g = "a", x = 10L)
    names(right)[2L] <- word
    DBI::dbWriteTable(con, paste0("right_", word), right)
  }
  t <- dplyr::tbl(con, "facts_word")
  o <- dplyr::tbl(con, "o")
  o2 <- dplyr::tbl(con, "o2")
  inputs <- list(
    bare_right = function(w) {
      dplyr::left_join(dplyr::union_all(t, t),
                       dplyr::tbl(con, paste0("right_", w)), by = "g")
    },
    right_table_word_nested = function(w) {
      dplyr::left_join(dplyr::mutate(inputs$bare_right(w), u = v * 2L), o2,
                       by = "h")
    },
    above_mutate = function(w) {
      joined <- dplyr::left_join(t, o, by = "g")
      dplyr::mutate(dplyr::rename(joined, !!w := word), u = v * 2L)
    }
  )
  for (input in names(inputs)) {
    rendered <- dbplyr::sql_render(summarize_with_margins(
      inputs[[input]]("TRUE"), s = sum(v, na.rm = TRUE),
      .grouping = rollup(g, h)
    ))
    expect_match(paste(rendered, collapse = " "),
                 "marginplyr_boolean_source_2", fixed = TRUE, info = input)
    expect_boolean_twin_summary(inputs[[input]], info = input)
  }
})

# dbplyr writes a cross join's right input with more than one column as its
# star, so the native summary never names the word there (#1951).
test_that("SQLite Boolean word in a starred cross-join input keeps rows", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  boolean_twin_tables(con)
  pk <- dplyr::copy_to(con, data.frame(k = 1:2), "pk")
  o2 <- dplyr::tbl(con, "o2")
  rights <- list(
    table = function(t) t,
    union_all = function(t) dplyr::union_all(t, t),
    union = function(t) dplyr::union(t, t),
    collapse = function(t) dplyr::collapse(t),
    filter = function(t) dplyr::filter(t, v > 0L)
  )
  above <- list(
    none = function(x) x,
    mutate = function(x) dplyr::mutate(x, u = v * 2L),
    left = function(x) dplyr::left_join(x, o2, by = "h")
  )
  for (right in names(rights)) {
    for (layer in names(above)) {
      expect_boolean_twin_summary(function(word) {
        t <- dplyr::tbl(con, paste0("facts_", word))
        above[[layer]](dplyr::cross_join(pk, rights[[right]](t)))
      }, info = paste(right, layer))
    }
  }
})

# `distinct(.keep_all = TRUE)`, `slice_*()` and a grouped window `filter()`
# name every column they keep over the window subquery they add, so the word
# is read by name above a subquery; native `collect()` fails there, but the
# native summary prunes the word (#1958).
test_that("SQLite Boolean word under a select layer naming it keeps rows", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  boolean_twin_tables(con)
  o <- dplyr::tbl(con, "o")
  windows <- list(
    distinct = function(x) dplyr::distinct(x, g, .keep_all = TRUE),
    slice_max = function(x) dplyr::slice_max(x, v, n = 2),
    window_filter = function(x) {
      dplyr::ungroup(dplyr::filter(dplyr::group_by(x, g),
                                   v == max(v, na.rm = TRUE)))
    }
  )
  sources <- list(
    table = function(t) t,
    filter = function(t) dplyr::filter(t, v > 0L),
    union_all = function(t) dplyr::union_all(t, t),
    collapse = function(t) dplyr::collapse(t),
    left = function(t) dplyr::left_join(t, o, by = "g")
  )
  for (window in names(windows)) {
    for (source in names(sources)) {
      expect_boolean_twin_summary(function(word) {
        t <- dplyr::tbl(con, paste0("facts_", word))
        windows[[window]](sources[[source]](t))
      }, info = paste(window, source))
    }
  }
  # A second word the source carries and the layer drops or renames.
  second <- c(`TRUE` = "fAlSe", fAlSe = "TRUE", word2 = "word3")
  for (word in names(second)) {
    facts <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "x"), v = 1:3,
                        a = 4:6, b = 7:9)
    names(facts)[4:5] <- c(word, second[[word]])
    DBI::dbWriteTable(con, paste0("facts2_", word), facts)
  }
  layers <- list(
    drop = function(x, word) {
      dplyr::select(windows$distinct(x), -dplyr::all_of(word))
    },
    rename = function(x, word) {
      dplyr::rename(windows$distinct(x), other = dplyr::all_of(word))
    }
  )
  for (layer in names(layers)) {
    expect_boolean_twin_summary(function(word) {
      t <- dplyr::tbl(con, paste0("facts2_", word))
      layers[[layer]](dplyr::union_all(t, t), second[[word]])
    }, info = paste("second word", layer))
  }
})

# A right or full join whose left input is a bare named table, with a layer or
# further join above it, is bound by position (#2011).
test_that("SQLite bare-table right or full join beneath a layer keeps rows", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  boolean_twin_tables(con, words = c("TRUE", "fAlSe", "word", "word2"))
  for (word in c("TRUE", "fAlSe", "word2", "word3")) {
    right <- data.frame(g = "a", x = 10L)
    names(right)[2L] <- word
    DBI::dbWriteTable(con, paste0("right_", word), right)
  }
  o <- dplyr::tbl(con, "o")
  o2 <- dplyr::tbl(con, "o2")
  other_word <- c(`TRUE` = "fAlSe", fAlSe = "TRUE", word2 = "word3")
  rf_joins <- list(right = dplyr::right_join, full = dplyr::full_join)
  above_all <- list(
    mutate = function(x) dplyr::mutate(x, u = v * 2L),
    filter = function(x) dplyr::filter(x, v > 0L),
    left = function(x) dplyr::left_join(x, o2, by = "h"),
    semi = function(x) dplyr::semi_join(x, o2, by = "h"),
    mutate_left = function(x) {
      dplyr::left_join(dplyr::mutate(x, u = v * 2L), o2, by = "h")
    }
  )
  above_subset <- above_all[c("mutate", "left")]
  for (join_name in names(rf_joins)) {
    join <- rf_joins[[join_name]]
    for (layer in names(above_all)) {
      expect_boolean_twin_summary(function(word) {
        t <- dplyr::tbl(con, paste0("facts_", word))
        above_all[[layer]](join(t, o, by = "g"))
      }, info = paste(join_name, "left", layer))
    }
    for (layer in names(above_subset)) {
      expect_boolean_twin_summary(function(word) {
        t <- dplyr::tbl(con, paste0("facts_", word))
        above_subset[[layer]](join(t, dplyr::filter(o, w > 0L), by = "g"))
      }, info = paste(join_name, "filtered_right", layer))
      expect_boolean_twin_summary(function(word) {
        t <- dplyr::tbl(con, "facts_word")
        r <- dplyr::tbl(con, paste0("right_", word))
        above_subset[[layer]](join(t, r, by = "g"))
      }, info = paste(join_name, "right_word", layer))
      expect_boolean_twin_summary(function(word) {
        t <- dplyr::tbl(con, paste0("facts_", word))
        r <- dplyr::tbl(con, paste0("right_", other_word[[word]]))
        above_subset[[layer]](join(t, r, by = "g"))
      }, info = paste(join_name, "both_words", layer))
    }
  }
  sorted <- function(rows) {
    rows <- as.data.frame(rows)
    rows <- rows[order(rows[[1L]], rows[[2L]]), , drop = FALSE]
    rownames(rows) <- NULL
    rows
  }
  share_inputs <- list(
    left_mutate = function(join, word) {
      dplyr::mutate(join(dplyr::tbl(con, paste0("facts_", word)), o, by = "g"),
                    u = v * 2L)
    },
    left_left = function(join, word) {
      dplyr::left_join(
        join(dplyr::tbl(con, paste0("facts_", word)), o, by = "g"),
        o2, by = "h"
      )
    },
    right_word_mutate = function(join, word) {
      dplyr::mutate(
        join(dplyr::tbl(con, "facts_word"),
             dplyr::tbl(con, paste0("right_", word)), by = "g"),
        u = v * 2L
      )
    },
    both_words_left = function(join, word) {
      dplyr::left_join(
        join(dplyr::tbl(con, paste0("facts_", word)),
             dplyr::tbl(con, paste0("right_", other_word[[word]])), by = "g"),
        o2, by = "h"
      )
    }
  )
  for (join_name in names(rf_joins)) {
    join <- rf_joins[[join_name]]
    for (shape in names(share_inputs)) {
      summarise_share <- function(data) {
        summarize_with_margins(
          data, s = sum(v, na.rm = TRUE), p = share_of_total(s),
          .grouping = rollup(g, h), .check_share_source = FALSE
        )
      }
      twin_input <- share_inputs[[shape]](join, "word2")
      twin_built <- count_statements(summarise_share(twin_input))
      expected <- count_statements(dplyr::collect(twin_built$value))
      expect_gt(nrow(expected$value), 0L)
      for (word in c("TRUE", "fAlSe")) {
        label <- paste("share", join_name, shape, word)
        word_input <- share_inputs[[shape]](join, word)
        built <- count_statements(summarise_share(word_input))
        expect_identical(built$count, twin_built$count, info = label)
        sent <- count_statements(dplyr::collect(built$value))
        expect_identical(sent$count, expected$count, info = label)
        expect_equal(sorted(sent$value), sorted(expected$value), info = label)
        computed <- dplyr::collect(dplyr::compute(built$value))
        expect_equal(sorted(computed), sorted(expected$value), info = label)
      }
    }
  }
})
