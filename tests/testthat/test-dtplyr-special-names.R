locked_names <- c(
  ".N", ".I", ".SD", ".SDall", ".GRP", ".NGRP", ".BY", ".xSD", ".iSD"
)

test_that("dtplyr expansion reads a .N dimension without losing its name", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(.N = c("b", "a"), value = 1:2)
  source <- dtplyr::lazy_dt(input)
  query <- expand_with_margins(source, .grouping = rollup(.N))
  expect_s3_class(query, "dtplyr_step")
  actual <- dplyr::collect(query)
  expected <- expand_with_margins(input, .grouping = rollup(.N))
  expect_equal(actual, tibble::as_tibble(expected))
  expect_identical(input$.N, c("b", "a"))
  expect_identical(dplyr::collect(source), input)
})

test_that("dtplyr Total share reads a .I source summary", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(value = 2)
  source <- dtplyr::lazy_dt(input)
  query <- summarize_with_margins(
    source, .I = sum(value), p = share_of_total(.I)
  )
  expect_s3_class(query, "dtplyr_step")
  expect_identical(dplyr::collect(query), tibble::tibble(.I = 2, p = 1))
  expect_identical(dplyr::collect(source), input)
})

test_that("dtplyr special dimensions support labels and orders", {
  skip_if_suggest_absent("dtplyr")
  for (column in c(".N", ".I", ".SD", ".GRP", ".NGRP")) {
    input <- tibble::tibble(key = c("b", "a"), value = 1:2)
    names(input)[1L] <- column
    grouping <- rollup(dplyr::all_of(column))
    for (label in list("Total", NULL)) {
      for (sort in c("first", "last")) {
        info <- paste(column, if (is.null(label)) "missing" else "text", sort)
        source <- dtplyr::lazy_dt(input)
        expected_summary <- summarize_with_margins(
          input, n = dplyr::n(), .grouping = grouping,
          .margin_label = label, .sort = sort
        )
        summary <- summarize_with_margins(
          source, n = dplyr::n(), .grouping = grouping,
          .margin_label = label, .sort = sort
        )
        expect_s3_class(summary, "dtplyr_step")
        expect_equal(
          dplyr::collect(summary), tibble::as_tibble(expected_summary),
          info = info
        )
        expected_expansion <- expand_with_margins(
          input, .grouping = grouping, .margin_label = label, .sort = sort
        )
        expansion <- expand_with_margins(
          source, .grouping = grouping, .margin_label = label, .sort = sort
        )
        expect_equal(
          dplyr::collect(expansion), tibble::as_tibble(expected_expansion),
          info = info
        )
        expect_identical(dplyr::collect(source), input, info = info)
      }
    }
  }
})

test_that("dtplyr summaries accept special fixed keys", {
  skip_if_suggest_absent("dtplyr")
  for (column in c(".N", ".I", ".SD", ".GRP", ".NGRP")) {
    input <- tibble::tibble(key = c("b", "a"), value = 1:2)
    names(input)[1L] <- column
    source <- dtplyr::lazy_dt(input)
    for (grouped in c(FALSE, TRUE)) {
      if (grouped) {
        local <- dplyr::group_by(input, dplyr::across(dplyr::all_of(column)))
        lazy <- dplyr::group_by(source, dplyr::across(dplyr::all_of(column)))
        if (!identical(column, ".I")) {
          ordinary <- dplyr::collect(dplyr::summarise(lazy, n = dplyr::n()))
          expect_identical(names(ordinary), c(column, "n"))
          expect_identical(ordinary[[column]], c("a", "b"))
        }
        actual <- dplyr::collect(summarize_with_margins(
          lazy, n = dplyr::n(), .grouping = grouping_set(), .sort = "last"
        ))
        expected <- summarize_with_margins(
          local, n = dplyr::n(), .grouping = grouping_set(), .sort = "last"
        )
      } else {
        actual <- dplyr::collect(summarize_with_margins(
          source, n = dplyr::n(), .by = dplyr::all_of(column),
          .grouping = grouping_set(), .sort = "last"
        ))
        expected <- summarize_with_margins(
          input, n = dplyr::n(), .by = dplyr::all_of(column),
          .grouping = grouping_set(), .sort = "last"
        )
      }
      expect_equal(actual, tibble::as_tibble(expected),
                   info = paste(column, grouped))
    }
  }
})

test_that("dtplyr labelled rollups preserve special fixed keys", {
  skip_if_suggest_absent("dtplyr")
  for (column in c(".N", ".I", ".SD", ".GRP", ".NGRP")) {
    for (size in 0:2) {
      input <- data.table::data.table(
        fixed = c("u", "v")[seq_len(size)],
        g = c("a", "b")[seq_len(size)],
        value = c(1, 3)[seq_len(size)]
      )
      data.table::setnames(input, "fixed", column)
      before <- data.table::copy(input)
      local <- tibble::as_tibble(input)
      source <- dtplyr::lazy_dt(input)
      source_before <- dplyr::collect(source)
      for (grouped in c(FALSE, TRUE)) {
        local_input <- if (grouped) {
          dplyr::group_by(local, dplyr::across(dplyr::all_of(column)))
        } else {
          local
        }
        lazy_input <- if (grouped) {
          dplyr::group_by(source, dplyr::across(dplyr::all_of(column)))
        } else {
          source
        }
        for (id in list(NULL, "set")) {
          for (sort in c("none", "first", "last")) {
            for (label in list("Total", NULL)) {
              run <- function(data) {
                if (grouped) {
                  summarize_with_margins(
                    data, total = sum(value), .grouping = rollup(g),
                    .id = id, .sort = sort, .margin_label = label
                  )
                } else {
                  summarize_with_margins(
                    data, total = sum(value), .by = dplyr::all_of(column),
                    .grouping = rollup(g), .id = id, .sort = sort,
                    .margin_label = label
                  )
                }
              }
              query <- run(lazy_input)
              expect_s3_class(query, "dtplyr_step")
              actual <- dplyr::collect(query)
              expected <- tibble::as_tibble(run(local_input))
              if (identical(sort, "none")) {
                actual <- dplyr::arrange(
                  actual, dplyr::across(dplyr::all_of(c(column, "g")))
                )
                expected <- dplyr::arrange(
                  expected, dplyr::across(dplyr::all_of(c(column, "g")))
                )
              }
              expect_equal(actual, expected,
                           info = paste(column, size, grouped, id, sort, label))
              expect_identical(input, before)
              expect_identical(dplyr::collect(source), source_before)
            }
          }
        }
      }
    }
  }
})

test_that("dtplyr special source summaries support Parent and Total shares", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(g = c("a", "b"), value = c(2, 3))
  for (column in c(".I", ".GRP", ".NGRP")) {
    for (sort in c("none", "first", "last")) {
      for (label in list("Total", NULL)) {
        source <- dtplyr::lazy_dt(input)
        run <- function(data, kind) {
          if (identical(kind, "total")) {
            summarize_with_margins(
              data, !!column := sum(value),
              p = share_of_total(!!rlang::sym(column)),
              .grouping = rollup(g), .sort = sort, .margin_label = label
            )
          } else {
            summarize_with_margins(
              data, !!column := sum(value),
              p = share_of_parent(!!rlang::sym(column)),
              .grouping = rollup(g), .sort = sort, .margin_label = label
            )
          }
        }
        for (kind in c("total", "parent")) {
          expected <- run(input, kind)
          query <- run(source, kind)
          actual <- dplyr::collect(query)
          if (identical(sort, "none")) {
            actual <- dplyr::arrange(actual, g)
            expected <- dplyr::arrange(expected, g)
          }
          info <- paste(column, sort, if (is.null(label)) "NA" else label)
          expect_equal(actual, tibble::as_tibble(expected), info = info)
          expect_identical(dplyr::collect(source), input)
        }
      }
    }
  }
})

test_that("dtplyr special share sources support empty input", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(g = character(), value = numeric())
  source <- dtplyr::lazy_dt(input)
  for (column in c(".I", ".GRP", ".NGRP")) {
    total <- function(data) {
      summarize_with_margins(
        data, !!column := sum(value),
        p = share_of_total(!!rlang::sym(column))
      )
    }
    parent <- function(data) {
      summarize_with_margins(
        data, !!column := sum(value),
        p = share_of_parent(!!rlang::sym(column)),
        .grouping = rollup(g), .margin_label = NULL
      )
    }
    for (run in list(total, parent)) {
      query <- run(source)
      expect_s3_class(query, "dtplyr_step")
      expect_equal(dplyr::collect(query), tibble::as_tibble(run(input)),
                   info = column)
    }
  }
  expect_identical(dplyr::collect(source), input)
})

test_that("dtplyr special dimensions cover empty inputs and one-set plans", {
  skip_if_suggest_absent("dtplyr")
  for (column in c(".N", ".I", ".SD", ".GRP", ".NGRP")) {
    for (size in c(0L, 1L)) {
      input <- tibble::tibble(key = rep("a", size), value = rep(2L, size))
      names(input)[1L] <- column
      source <- dtplyr::lazy_dt(input)
      grouping <- grouping_set(dplyr::all_of(column))
      expected <- summarize_with_margins(
        input, n = dplyr::n(), .grouping = grouping,
        .margin_label = NULL
      )
      query <- summarize_with_margins(
        source, n = dplyr::n(), .grouping = grouping,
        .margin_label = NULL
      )
      expect_equal(dplyr::collect(query), tibble::as_tibble(expected),
                   info = paste(column, size))
      expected_expansion <- expand_with_margins(
        input, .grouping = grouping, .margin_label = NULL
      )
      expansion <- expand_with_margins(
        source, .grouping = grouping, .margin_label = NULL
      )
      expect_equal(
        dplyr::collect(expansion), tibble::as_tibble(expected_expansion),
        info = paste(column, size)
      )
    }
  }
})

test_that("dtplyr contextual across shares read special source names", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(g = c("a", "b"), value = c(2, 3))
  for (column in c(".I", ".GRP", ".NGRP")) {
    run <- function(data) {
      summarize_with_margins(
        data, !!column := sum(value),
        dplyr::across(dplyr::all_of(column), share_of_total,
                      .names = "{.col}_share"),
        .grouping = rollup(g)
      )
    }
    expected <- run(input)
    source <- dtplyr::lazy_dt(input)
    query <- run(source)
    actual <- dplyr::collect(query)
    expect_equal(
      dplyr::arrange(actual, g),
      tibble::as_tibble(dplyr::arrange(expected, g)),
      info = column
    )
    expect_identical(dplyr::collect(source), input)
  }
})

test_that("dtplyr factor labels retain a special dimension name", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(
    .N = factor(c("b", "a"), levels = c("a", "b")),
    value = 1:2
  )
  source <- dtplyr::lazy_dt(input)
  expected <- summarize_with_margins(
    input, n = dplyr::n(), .grouping = rollup(.N), .sort = "last"
  )
  query <- summarize_with_margins(
    source, n = dplyr::n(), .grouping = rollup(.N), .sort = "last"
  )
  expect_equal(dplyr::collect(query), tibble::as_tibble(expected))
})

test_that("dtplyr shares retain original special dimension values", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(.N = c("a", "b"), value = c(2, 3))
  source <- dtplyr::lazy_dt(input)
  run <- function(data) {
    summarize_with_margins(
      data, total = sum(value),
      parent = share_of_parent(total), of_total = share_of_total(total),
      .grouping = rollup(.N), .sort = "last"
    )
  }
  query <- run(source)
  expect_s3_class(query, "dtplyr_step")
  actual <- dplyr::collect(query)
  expect_equal(actual, tibble::as_tibble(run(input)))
  expect_identical(actual$.N, c("a", "b", "Total"))
  expect_equal(actual$total, c(2, 3, 5))
  expect_identical(actual$of_total, c(0.4, 0.6, 1))
  expect_identical(dplyr::collect(source), input)
})

test_that("dtplyr expansion reorders a special payload with missing labels", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(.N = 1:2, g = c("a", "b"))
  source <- dtplyr::lazy_dt(input)
  run <- function(data) {
    expand_with_margins(data, .grouping = rollup(g), .margin_label = NULL)
  }
  query <- run(source)
  expect_s3_class(query, "dtplyr_step")
  expect_equal(dplyr::collect(query), tibble::as_tibble(run(input)))
  expect_identical(dplyr::collect(source), input)
})

# The public result has an order only when a Margin order was requested.
expect_dtplyr_margin_result <- function(query, expected, sort, info) {
  actual <- dplyr::collect(query)
  expected <- tibble::as_tibble(expected)
  if (identical(sort, "none")) {
    order_rows <- function(data) {
      indices <- do.call(order, c(unname(as.list(data)), list(na.last = TRUE)))
      tibble::as_tibble(data[indices, , drop = FALSE])
    }
    actual <- order_rows(actual)
    expected <- order_rows(expected)
  }
  expect_equal(actual, expected, info = info)
}

test_that("dtplyr special dimensions retain typed share keys", {
  skip_if_suggest_absent("dtplyr")
  specials <- c(".N", ".I", ".SD", ".GRP", ".NGRP")
  sorts <- c("none", "first", "last")
  for (column in specials) {
    for (factor_dimension in c(FALSE, TRUE)) {
      for (label in list("Total", NULL, NA_character_)) {
        for (sort in sorts) {
          size <- match(sort, sorts) - 1L
          values <- rep(c("a", "b", "a"), length.out = size)
          if (factor_dimension) {
            values <- factor(values, levels = c("a", "b"))
          }
          input <- tibble::tibble(
            key = values, value = rep(c(2, 3), length.out = size)
          )
          names(input)[1L] <- column
          source <- dtplyr::lazy_dt(input)
          grouping <- rollup(dplyr::all_of(column))
          run <- function(data) {
            summarize_with_margins(
              data, total = sum(value),
              parent = share_of_parent(total),
              of_total = share_of_total(total),
              .grouping = grouping, .margin_label = label,
              .sort = sort, .id = "set"
            )
          }
          query <- run(source)
          expect_s3_class(query, "dtplyr_step")
          info <- paste(column, factor_dimension, if (is.null(label)) {
            "NULL"
          } else if (is.na(label)) {
            "NA"
          } else {
            label
          }, sort)
          expect_dtplyr_margin_result(query, run(input), sort, info)
          expect_identical(dplyr::collect(source), input, info = info)
        }
      }
    }
  }
})

test_that("dtplyr special share dimensions partition composite rollups", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(
    fixed = c("east", "east", "west"),
    .N = c("a", "b", "a"), g = c("x", "y", "x"),
    value = c(2, 3, 4)
  )
  source <- dtplyr::lazy_dt(input)
  run <- function(data) {
    summarize_with_margins(
      data, total = sum(value),
      parent = share_of_parent(total), of_total = share_of_total(total),
      .by = fixed, .grouping = rollup(.N, g),
      .margin_label = NULL, .sort = "last", .id = "set"
    )
  }
  expect_dtplyr_margin_result(run(source), run(input), "last", "composite")
  expect_identical(dplyr::collect(source), input)

  duplicate <- function(data) {
    summarize_with_margins(
      data, total = sum(value),
      parent = share_of_parent(total), of_total = share_of_total(total),
      .by = fixed, .grouping = rollup(.N, .N),
      .duplicates = "keep", .margin_label = NA_character_, .id = "set",
      .sort = "first"
    )
  }
  expect_dtplyr_margin_result(duplicate(source), duplicate(input),
                              "first", "duplicate")
  expect_identical(dplyr::collect(source), input)
})

test_that("dtplyr expansion preserves special names in every column role", {
  skip_if_suggest_absent("dtplyr")
  specials <- c(".N", ".I", ".SD", ".GRP", ".NGRP", ".BY", ".EACHI")
  sorts <- c("none", "first", "last")
  for (column in specials) {
    for (role in c("dimension", "fixed", "payload")) {
      for (label in list("Total", NULL, NA_character_)) {
        for (sort in sorts) {
          size <- match(sort, sorts) - 1L
          input <- tibble::tibble(
            g = rep(c("a", "b"), length.out = size),
            special = seq_len(size), value = seq_len(size)
          )
          if (identical(role, "payload")) {
            input <- input[c("special", "g", "value")]
          }
          names(input)[names(input) == "special"] <- column
          source <- dtplyr::lazy_dt(input)
          grouping <- if (identical(role, "dimension")) {
            rollup(dplyr::all_of(column))
          } else {
            rollup(g)
          }
          run <- function(data) {
            expand_with_margins(
              data,
              .by = if (identical(role, "fixed")) dplyr::all_of(column),
              .grouping = grouping, .margin_label = label,
              .sort = sort, .id = "set"
            )
          }
          info <- paste(column, role, if (is.null(label)) {
            "NULL"
          } else if (is.na(label)) {
            "NA"
          } else {
            label
          }, sort)
          query <- run(source)
          expect_s3_class(query, "dtplyr_step")
          expect_dtplyr_margin_result(query, run(input), sort, info)
          expect_identical(dplyr::collect(source), input, info = info)
        }
      }
    }
  }
})

test_that("dtplyr one-set expansion reorders special payloads without an id", {
  skip_if_suggest_absent("dtplyr")
  for (column in c(".N", ".I", ".SD", ".GRP", ".NGRP", ".BY")) {
    for (size in c(0L, 3L)) {
      input <- tibble::tibble(special = seq_len(size),
                              g = rep(c("a", "b"), length.out = size))
      names(input)[1L] <- column
      source <- dtplyr::lazy_dt(input)
      for (sort in c("none", "first", "last")) {
        run <- function(data) {
          expand_with_margins(
            data, .grouping = grouping_set(g),
            .margin_label = NA_character_, .sort = sort
          )
        }
        query <- run(source)
        expect_s3_class(query, "dtplyr_step")
        expect_dtplyr_margin_result(query, run(input), sort,
                                    paste(column, size, sort))
        expect_identical(dplyr::collect(source), input)
      }
    }
  }
})

test_that("dtplyr special share failures leave the source unchanged", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(.N = c("a", "b"), value = c(2, 3))
  source <- dtplyr::lazy_dt(input)
  query <- summarize_with_margins(
    source, total = as.Date("2026-01-01"),
    p = share_of_total(total), .grouping = rollup(.N)
  )
  expect_s3_class(query, "dtplyr_step")
  expect_error(dplyr::collect(query), class = "marginplyr_error")
  expect_identical(dplyr::collect(source), input)
})

test_that("dtplyr ordinary summaries read the .N dimension and count rows", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(.N = c(10L, 10L, 20L))
  source <- dtplyr::lazy_dt(input)
  run <- function(data) {
    summarize_with_margins(
      data, total = sum(.data[[".N"]]), count = dplyr::n(),
      .grouping = rollup(.N), .id = "set", .sort = "last",
      .margin_label = NULL
    )
  }
  query <- run(source)
  expect_s3_class(query, "dtplyr_step")
  expect_identical(dplyr::collect(query), tibble::tibble(
    .N = c(10L, 20L, NA_integer_), set = c(1L, 1L, 2L),
    total = c(20L, 20L, 40L), count = c(2L, 1L, 3L)
  ))
  expect_identical(dplyr::collect(query), run(input))
  expect_identical(dplyr::collect(source), input)
})

test_that("dtplyr ordinary reads keep every special key role", {
  skip_if_suggest_absent("dtplyr")
  fixture <- tibble::tibble(key = c(10L, 10L, 20L), x = c(2L, 3L, 5L))
  run <- function(data, name, role) {
    key <- rlang::sym(name)
    dollar <- rlang::call2("$", rlang::sym(".data"), key)
    if (identical(role, "inherited")) {
      data <- dplyr::group_by(data, !!key)
    }
    summarize_with_margins(
      data, bare = sum(!!key), dollar = sum(!!dollar),
      bracket = sum(.data[[name]]), size = length(!!key), count = dplyr::n(),
      .by = !!if (identical(role, "fixed")) key else NULL,
      .grouping = if (identical(role, "dimension")) rollup(dplyr::all_of(name)),
      .margin_label = NULL, .id = "set", .sort = "last"
    )
  }
  roles <- c("dimension", "fixed", "inherited")
  safe <- lapply(stats::setNames(roles, roles), function(role) {
    dplyr::collect(run(dtplyr::lazy_dt(fixture), "key", role))
  })
  for (name in locked_names) {
    input <- data.table::as.data.table(fixture)
    data.table::setnames(input, "key", name)
    before <- data.table::copy(input)
    source <- dtplyr::lazy_dt(input, immutable = TRUE)
    local <- tibble::as_tibble(input)
    for (role in roles) {
      info <- paste(name, role)
      query <- run(source, name, role)
      expect_s3_class(query, "dtplyr_step")
      actual <- dplyr::collect(query)
      expected <- run(local, name, role)
      renamed <- safe[[role]]
      names(renamed)[[1L]] <- name
      expect_identical(actual, expected, info = info)
      expect_identical(actual, renamed, info = info)
      expect_identical(input, before, info = info)
    }
    expect_identical(dplyr::collect(source), local)
  }
})

test_that("dtplyr key reads preserve lexical names and unnamed outputs", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(.N = c(10L, 10L, 20L), x = c(2L, 3L, 5L))
  # Match the special variable spelling in a caller function lookup.
  .N <- function() 5L # nolint: object_name_linter.
  # The formal deliberately shadows the data.table special name.
  lexical <- rlang::expr((function(.N) .N)(2L)) # nolint: object_name_linter.
  local_summary <- rlang::quo(base::local({
    outer_total <- sum(.N)
    # The assignment introduces the same spelling in the child scope.
    .N <- c(7L, 8L) # nolint: object_name_linter.
    outer_total + sum(.N)
  }))
  field <- list(.N = 4L)
  name <- "x"
  run <- function(data) {
    # Use the candidate alias spelling to exercise a caller binding collision.
    ..marginplyr_read_key_1 <- 1L # nolint: object_name_linter.
    summarize_with_margins(
      data, sum(.N),
      total = sum((.N)) + !!lexical + .N() + field$.N +
        ..marginplyr_read_key_1,
      other = sum(.data[[name]]), literal = deparse(base::quote(.N)),
      nested = base::with(list(.N = c(7L, 8L)), sum(.N)),
      nested_bare = with(list(.N = c(7L, 8L)), sum(.N)),
      eval_value = base::eval(quote(sum(.N)), list(.N = c(7L, 8L))),
      evalq_value = base::evalq(sum(.N), envir = list(.N = c(7L, 8L))),
      local_value = 0L + !!local_summary,
      .grouping = rollup(.N), .margin_label = NULL, .sort = "last"
    )
  }
  query <- run(dtplyr::lazy_dt(input))
  expect_s3_class(query, "dtplyr_step")
  expect_identical(dplyr::collect(query), run(input))
})

test_that("dtplyr special key reads respect a local loop index", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(.N = c(10L, 10L, 20L))
  expressions <- alist(
    base::local({
      for (.N in 1:2) i <- 7L + .N
      i + .N
    }),
    (function() {
      for (.N in 1:2) i <- 7L + .N
      i + .N
    })()
  )
  # Chains that end at base, so dtplyr finds no `i` of the global environment.
  env <- rlang::env(baseenv())
  lazy <- function(data) eval(rlang::expr(dtplyr::lazy_dt(!!data)), env)
  run <- function(data, column, expression) {
    summarize_with_margins(
      data, observed = !!rlang::new_quosure(expression, env),
      .grouping = rollup(dplyr::all_of(column)),
      .margin_label = NULL, .sort = "last"
    )
  }
  for (expression in expressions) {
    query <- run(lazy(input), ".N", expression)
    expect_s3_class(query, "dtplyr_step")
    expected <- run(input, ".N", expression)
    expect_identical(expected$observed, rep(11L, 3L))
    safe <- dplyr::rename(input, key = .N)
    renamed <- dplyr::collect(run(lazy(safe), "key", expression))
    expect_identical(renamed$observed, expected$observed)
    expect_identical(dplyr::collect(query), expected)
  }
})

test_that("dtplyr defers a malformed evaluation call to collection", {
  skip_if_suggest_absent("dtplyr")
  source <- dtplyr::lazy_dt(tibble::tibble(.N = c(10L, 10L, 20L)))
  query <- summarize_with_margins(
    source,
    value = base::evalq(sum(.N), envir = list(.N = c(7L, 8L)), unused = 0L),
    .grouping = rollup(.N), .margin_label = NULL
  )
  expect_s3_class(query, "dtplyr_step")
  expect_error(dplyr::collect(query), "unused argument")
})

test_that("dtplyr reads a special key before binding a local loop index", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(.N = c(10L, 10L, 20L))
  # Chains that end at base, so dtplyr finds no `i` of the global environment.
  env <- rlang::env(baseenv())
  lazy <- function(data) eval(rlang::expr(dtplyr::lazy_dt(!!data)), env)
  run <- function(data, key) {
    expr <- substitute(base::local({
      for (.N in seq_len(sum(KEY) %/% 20L + 1L)) i <- 7L + .N
      i + .N
    }), list(KEY = key))
    summarize_with_margins(
      data, observed = !!rlang::new_quosure(expr, env),
      .grouping = rollup(dplyr::all_of(as.character(key))),
      .margin_label = NULL, .sort = "last"
    )
  }
  query <- run(lazy(input), quote(.N))
  expect_s3_class(query, "dtplyr_step")
  expected <- run(input, quote(.N))
  expect_identical(expected$observed, c(11L, 11L, 13L))
  safe <- lazy(dplyr::rename(input, key = .N))
  renamed <- dplyr::collect(run(safe, quote(key)))
  expect_identical(renamed$observed, expected$observed)
  expect_identical(dplyr::collect(query), expected)
})

test_that("dtplyr key reads retain lexical effects of base control calls", {
  skip_if_suggest_absent("dtplyr")
  source <- dtplyr::lazy_dt(tibble::tibble(.N = c(10L, 10L, 20L)))
  holder <- new.env()
  query <- summarize_with_margins(
    source,
    selected = base::local({
      switch(1L, {
        # The selected arm shadows the special column in this child scope.
        .N <- 7L # nolint: object_name_linter.
      }, 0L)
      .N
    }),
    forced = base::local({
      force({
        # The forced expression shadows the special column.
        .N <- 8L # nolint: object_name_linter.
      })
      .N
    }),
    retained = base::local({
      # The short-circuited removal leaves this local binding in place.
      .N <- 9L # nolint: object_name_linter.
      FALSE && is.null(rm(.N))
      .N
    }),
    removed = base::local({
      # Removing the local binding exposes the special column again.
      .N <- 9L # nolint: object_name_linter.
      rm(.N)
      sum(.N)
    }),
    listed = base::local({
      # A literal list removal of this binding exposes the special column.
      .N <- 9L # nolint: object_name_linter.
      rm(list = c(".N"))
      sum(.N)
    }),
    external = base::local({
      # A removal from another known environment keeps this binding.
      .N <- 5L # nolint: object_name_linter.
      rm(list = character(), envir = holder)
      .N
    }),
    child = base::local({
      # The shadowing binding survives a removal in a child scope.
      .N <- 6L # nolint: object_name_linter.
      local({
        # The child's own binding of the spelling is what its removal drops.
        .N <- 1L # nolint: object_name_linter.
        rm(.N)
      })
      .N
    }),
    .grouping = rollup(.N), .margin_label = NULL, .sort = "last"
  )
  expect_identical(dplyr::collect(query), tibble::tibble(
    .N = c(10L, 20L, NA_integer_), selected = rep(7L, 3L),
    forced = rep(8L, 3L), retained = rep(9L, 3L),
    removed = c(20L, 20L, 40L), listed = c(20L, 20L, 40L),
    external = rep(5L, 3L), child = rep(6L, 3L)
  ))
})

test_that("dtplyr key reads leave qualified and caller lookups alone", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(.N = c(10L, 10L, 20L), x = c(2L, 3L, 5L))
  # The caller binding shares the special column's spelling.
  .N <- 3L # nolint: object_name_linter.
  # Injected, the subscripts reach dtplyr as written; inline, rlang would
  # replace each with its value when the summary is captured.
  read <- quote(.data[[paste0(".", "N")]])
  other <- quote(.data[[paste0("x")]])
  run <- function(data) {
    summarize_with_margins(
      data,
      total = sum(!!read),
      other = sum(!!other),
      caller = .env$.N + sum(.N),
      exported = is.null(data.table::.N),
      .grouping = rollup(.N), .margin_label = NULL, .sort = "last"
    )
  }
  expected <- tibble::tibble(
    .N = c(10L, 20L, NA_integer_), total = c(20L, 20L, 40L),
    other = c(5L, 5L, 10L), caller = c(23L, 23L, 43L), exported = rep(TRUE, 3L)
  )
  expect_identical(run(input), expected)
  query <- run(dtplyr::lazy_dt(input))
  expect_s3_class(query, "dtplyr_step")
  expect_identical(dplyr::collect(query), expected)
})

test_that("dtplyr key reads resolve a nested quosure in its own scope", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(.N = c(10L, 10L, 20L))
  run <- function(data, key) {
    # The removal is written where `rm` is base R's.
    removal <- rlang::new_quosure(rlang::expr(rm(!!key)), environment())
    caller <- function() {
      # The summary's own scope holds an inert `rm`.
      rm <- function(...) NULL
      expr <- rlang::expr(base::local({
        !!key <- 9L
        !!removal
        sum(!!key)
      }))
      summarize_with_margins(
        data, kept = !!expr,
        .grouping = rollup(dplyr::all_of(as.character(key))),
        .margin_label = NULL, .sort = "last"
      )
    }
    caller()
  }
  query <- run(dtplyr::lazy_dt(input), quote(.N))
  expect_s3_class(query, "dtplyr_step")
  safe <- dtplyr::lazy_dt(dplyr::rename(input, key = .N))
  renamed <- dplyr::collect(run(safe, quote(key)))
  expect_identical(renamed$kept, c(20L, 20L, 40L))
  expect_identical(dplyr::collect(query)$kept, renamed$kept)
})

test_that("dtplyr key reads follow an unreadable removal to the column", {
  skip_if_suggest_absent("dtplyr")
  source <- dtplyr::lazy_dt(tibble::tibble(.N = c(10L, 10L, 20L)))
  query <- summarize_with_margins(
    source,
    removed = base::local({
      # A removal whose names are computed may drop the local binding. The
      # binding deliberately shadows the data.table special name.
      .N <- 9L # nolint: object_name_linter.
      name <- ".N"
      rm(list = name)
      sum(.N)
    }),
    .grouping = rollup(.N), .margin_label = NULL, .sort = "last"
  )
  expect_identical(dplyr::collect(query), tibble::tibble(
    .N = c(10L, 20L, NA_integer_), removed = c(20L, 20L, 40L)
  ))
})

test_that("dtplyr summaries named .N reach the Grand total set", {
  skip_if_suggest_absent("dtplyr")
  input <- tibble::tibble(
    g = c("a", "a", "b", "b"), h = c("x", "y", "x", "y"), v = c(1, 2, 3, 4)
  )
  calls <- rlang::exprs(
    rollup = summarize_with_margins(x, .N = sum(v), .grouping = rollup(g)),
    count = summarize_with_margins(
      x, .N = dplyr::n(), .grouping = rollup(g)
    ),
    ungrouped = summarize_with_margins(x, .N = sum(v), .grouping = NULL),
    share = summarize_with_margins(
      x, .N = sum(v), p = share_of_total(.N), .grouping = rollup(g)
    ),
    across = summarize_with_margins(
      x, dplyr::across(v, sum, .names = ".N"), .grouping = rollup(g)
    ),
    unlabelled = summarize_with_margins(
      x, .N = sum(v), .grouping = cube(g), .margin_label = NULL
    ),
    parent = summarize_with_margins(
      x, .N = sum(v), p = share_of_parent(.N), .grouping = rollup(g, h)
    )
  )
  for (name in names(calls)) {
    for (rows in list(seq_len(nrow(input)), integer())) {
      info <- paste(name, length(rows))
      local <- input[rows, ]
      expected <- eval(calls[[name]], list(x = local))
      actual <- eval(calls[[name]], list(x = dtplyr::lazy_dt(local)))
      expect_equal(
        dplyr::collect(actual), tibble::as_tibble(expected), info = info
      )
    }
  }
})

test_that("dtplyr keeps a NULL part of a call that spells its key", {
  skip_if_suggest_absent("dtplyr")
  calls <- list(
    loop_body = quote({
      for (z in max(key)) NULL
      max(v)
    }),
    subset_object = quote({
      is.null(NULL$key)
      max(v)
    }),
    assigned = quote(local({
      key <- NULL
      max(v)
    }))
  )
  # data.table locks its own names in the frame it evaluates `j` in.
  locked <- list(
    assigned = quote({
      key <- NULL
      max(v)
    }),
    loop_variable = quote({
      for (key in 1) NULL
      max(v)
    })
  )
  for (name in c(".N", ".SD", ".I", ".GRP", ".NGRP")) {
    data <- stats::setNames(
      tibble::tibble(key = c("a", "a", "b"), v = c(1, 2, 4)), c(name, "v")
    )
    run <- function(expr) {
      expr <- do.call(substitute, list(expr, list(key = as.name(name))))
      summarize_with_margins(
        dtplyr::lazy_dt(data), x = !!expr,
        .grouping = rollup(tidyselect::all_of(name))
      )
    }
    expected <- stats::setNames(
      tibble::tibble(key = c("a", "b", "Total"), x = c(2, 4, 4)), c(name, "x")
    )
    for (call in names(calls)) {
      expect_identical(dplyr::collect(run(calls[[call]])), expected,
                       info = paste(name, call))
    }
    for (call in names(locked)) {
      expect_error(dplyr::collect(run(locked[[call]])),
                   paste0("locked binding for '", name, "'"), fixed = TRUE,
                   info = paste(name, call))
    }
  }
})

test_that("dtplyr refuses a row-wise read of a key data.table locks", {
  skip_if_suggest_absent("dtplyr")
  for (name in c(".BY", ".SDall", ".xSD", ".iSD")) {
    data <- stats::setNames(tibble::tibble(key = c("a", "a", "b")), name)
    query <- summarize_with_margins(
      dtplyr::lazy_dt(data), x = paste0(!!as.name(name), "!"),
      .by = dplyr::all_of(name)
    )
    expect_error(dplyr::collect(query),
                 class = "marginplyr_key_read_cardinality_error", info = name)
  }
})

test_that("a refusal names an across() as written for a locked key", {
  skip_if_suggest_absent("dtplyr")
  data <- tibble::tibble(key = c("a", "a", "b"), h = c("x", "y", "x"),
                         v = c(1, 2, 4))
  named_input <- function(name) {
    dtplyr::lazy_dt(dplyr::rename(data, !!name := key))
  }
  refused_summary <- function(input, ...) {
    query <- summarize_with_margins(input, ...)
    expect_error(dplyr::collect(query),
                 class = "marginplyr_key_read_cardinality_error")$summary
  }
  for (name in locked_names) {
    expect_identical(
      refused_summary(named_input(name),
                      across(v, ~ paste0(.data[[!!name]], "!")),
                      .by = dplyr::all_of(name)),
      paste0("across(v, ~paste0(.data[[\"", name, "\"]], \"!\"))")
    )
  }
  cases <- list(
    list(dot = quote(across(v, ~ paste0(.SD, "!"))),
         summary = "across(v, ~paste0(.SD, \"!\"))"),
    list(dot = quote(across(v, list(m = max, k = ~ paste0(.SD, "!")))),
         summary = "across(v, list(m = max, k = ~paste0(.SD, \"!\")))"),
    list(dot = quote(across(v, paste0, .SD)),
         summary = "across(v, paste0, .SD)")
  )
  input <- named_input(".SD")
  for (case in cases) {
    observed <- list(
      by = refused_summary(input, !!case$dot, .by = .SD),
      rollup = refused_summary(input, !!case$dot, .grouping = rollup(.SD, h)),
      share = refused_summary(
        input, !!case$dot, s = dplyr::n(), p = share_of_total(s),
        .grouping = rollup(.SD, h)
      )
    )
    expect_identical(
      observed,
      list(by = case$summary, rollup = case$summary, share = case$summary)
    )
  }
})

test_that("an unnamed summary of a locked key keeps its output names", {
  skip_if_suggest_absent("dtplyr")
  query <- summarize_with_margins(
    dtplyr::lazy_dt(tibble::tibble(.SD = c("a", "a", "b"), v = c(1, 2, 4))),
    paste0(max(.SD), "!"), across(v, ~ paste0(max(.SD), max(.x))), .by = .SD
  )
  expect_identical(
    dplyr::collect(query),
    tibble::tibble(.SD = c("a", "b"), `paste0(max(.SD), "!")` = c("a!", "b!"),
                   v = c("a2", "b4"))
  )
})

test_that("dtplyr Grouping helpers take a key data.table locks", {
  skip_if_suggest_absent("dtplyr")
  calls <- list(
    alone = quote(run(bit = grouping_bit(key))),
    id = quote(run(id = grouping_id(key, g))),
    unnamed = quote(run(grouping_bit(key))),
    nested = quote(run(
      x = if (grouping_bit(key) == 1L) "all" else dplyr::first(key)
    )),
    lambda = quote(run(dplyr::across(v, ~ sum(.x) + grouping_bit(key)))),
    share = quote(run(
      total = sum(v), share = share_of_total(total), bit = grouping_bit(key)
    ))
  )
  data <- tibble::tibble(
    key = c("a", "a", "b"), g = c("p", "q", "q"), v = c(1, 2, 4)
  )
  for (name in locked_names) {
    local <- dplyr::rename(data, !!name := key)
    lazy <- dtplyr::lazy_dt(local)
    for (call in names(calls)) {
      expr <- do.call(
        substitute, list(calls[[call]], list(key = as.name(name)))
      )
      collected <- lapply(list(lazy, local), function(input) {
        run <- function(...) {
          summarize_with_margins(
            input, ..., .grouping = rollup(dplyr::all_of(name), g),
            .sort = "last"
          )
        }
        tibble::as_tibble(eval(expr))
      })
      expect_equal(collected[[1L]], collected[[2L]],
                   info = paste(name, call))
    }
  }
})

# Returns a function that summarizes a step whose grouping column has the locked
# name `name`, which `key` stands for in `dot`. The caller's variable of that
# name is "mine".
locked_key_summarizer <- function(name) {
  data <- data.frame(key = c("a", "a", "b"), v = c(1, 2, 4))
  names(data)[[1L]] <- name
  step <- dtplyr::lazy_dt(data)
  env <- rlang::env(
    column = name,
    times = function(k) {
      force(k)
      function(x) sum(x) * nchar(k)
    },
    over = function(k) {
      force(k)
      function(x) x > nchar(k)
    },
    make_lambda = function(own = name) {
      ~ paste(sum(.data$.x), max(.data[[own]]))
    }
  )
  env$reads_key <- env$make_lambda()
  env[[name]] <- "mine"
  function(dot, ...) {
    dot <- do.call(substitute, list(dot, list(key = as.name(name))))
    dplyr::collect(summarize_with_margins(
      step, !!rlang::new_quosure(dot, env), ...
    ))
  }
}

test_that("a function across() takes reads its caller's locked name", {
  skip_if_suggest_absent("dtplyr")
  # The rows for "a", for "b" and for the Grand total.
  cases <- list(
    list(quote(across(v, function(x) paste(sum(x), key))),
         c("3 mine", "4 mine", "7 mine")),
    list(quote(across(v, times(key))), c(12, 16, 28)),
    list(quote(across(v, list(a = times(key)), .names = "{.col}_a")),
         c(12, 16, 28)),
    list(quote(across(v, function(x, k) paste(sum(x), k, key), max(key))),
         c("3 a mine", "4 b mine", "7 b mine")),
    list(quote(paste(unlist(across(v, times(key))), max(key))),
         c("12 a", "16 b", "28 b")),
    list(quote(across(v, times(paste0(key, grouping_bit(key))))),
         c(15, 20, 35))
  )
  for (name in c(".BY", ".N")) {
    summarized <- locked_key_summarizer(name)
    for (case in cases) {
      info <- paste(name, deparse1(case[[1L]]))
      fixed <- summarized(case[[1L]], .by = dplyr::all_of(name))
      expect_identical(fixed[[2L]], case[[2L]][1:2], info = info)
      rolled <- summarized(
        case[[1L]], .grouping = rollup(dplyr::all_of(name))
      )
      expect_identical(rolled[[2L]], case[[2L]], info = info)
    }
  }
})

test_that("a lambda a call returns to across() reads the locked key", {
  skip_if_suggest_absent("dtplyr")
  dots <- alist(
    across(v, identity(~ paste(sum(.data$.x), max(.data$key)))),
    across(v, identity(~ paste(sum(.data$.x), max(.data[[column]])))),
    across(v, identity(y ~ paste(sum(.data$.x), max(.data$key)))),
    across(v, {
      return(~ paste(sum(.data$.x), max(.data$key)))
    }),
    across(v, (~ paste(sum(.data$.x), max(.data$key)))),
    across(v, (reads_key)),
    across(v, make_lambda()),
    across(v, quote(list(a = ~ paste(sum(.data$.x), max(.data$key)))))
  )
  for (name in c(".BY", ".N")) {
    summarized <- locked_key_summarizer(name)
    for (dot in dots) {
      info <- paste(name, deparse1(dot))
      fixed <- summarized(dot, .by = dplyr::all_of(name))
      expect_identical(fixed[[2L]], c("3 a", "4 b"), info = info)
      rolled <- summarized(dot, .grouping = rollup(dplyr::all_of(name)))
      expect_identical(rolled[[2L]], c("3 a", "4 b", "7 b"), info = info)
    }
  }
})

test_that("data.table finds first() of a locked key in a returned lambda", {
  skip_if_suggest_absent("dtplyr")
  # GForce computes it without a `first` on the search path.
  for (name in c(".BY", ".N")) {
    fixed <- locked_key_summarizer(name)(
      quote(across(v, (~ first(.data$key)))), .by = dplyr::all_of(name)
    )
    expect_identical(fixed$v, c("a", "b"), info = name)
  }
})

test_that("a returned lambda reads a locked key where dtplyr leaves it be", {
  skip_if_suggest_absent("dtplyr")
  # dtplyr looks an inlined function up in the attached dplyr.
  withr::local_package("dplyr")
  widest <- function(x, n) nchar(max(x)) * n
  # Each has a part that dtplyr leaves as written, or an inlined `max()`, whose
  # arguments it translates.
  dots <- list(
    quote(across(v, (~ dplyr::n_distinct(.data$key) + 1L))),
    quote(across(v, (~ dplyr::n_distinct(paste(.data[[column]])) + 1L))),
    quote(across(v, (~ c(a = 2L, b = 2L)[[max(.data$key)]]))),
    quote(across(v, (~ list(n = 2L * nchar(max(.data$key)))$n))),
    quote(across(v, (~ (function(z) nchar(max(.data$key)) * z)(2L)))),
    rlang::expr(across(v, (~ (!!widest)(.data$key, 2L)))),
    rlang::expr(across(v, (~ (!!max)(nchar(.data$key), 2L)))),
    rlang::expr(across(v, (
      ~ (!!max)(0 * .data$.x, 2L * dplyr::n_distinct(.data$key))
    ))),
    rlang::expr(across(v, (~ (!!max)(dplyr::n(), 2L) * nchar(max(.data$key)))))
  )
  for (name in c(".BY", ".N")) {
    summarized <- locked_key_summarizer(name)
    for (dot in dots) {
      info <- paste(name, deparse1(dot))
      fixed <- summarized(dot, .by = dplyr::all_of(name))
      expect_equal(fixed$v, c(2, 2), info = info)
    }
  }
})

test_that("a returned lambda reads a column other than the locked key", {
  skip_if_suggest_absent("dtplyr")
  dots <- alist(
    across(v, (~ max(.data[[letters[[22L]]]]))),
    across(v, (~ list(a = max(.data[[letters[[22L]]]]))$a))
  )
  for (name in c(".BY", ".N")) {
    for (dot in dots) {
      fixed <- locked_key_summarizer(name)(dot, .by = dplyr::all_of(name))
      expect_identical(fixed$v, c(2, 4), info = paste(name, deparse1(dot)))
    }
  }
})

test_that("a quosure in a returned lambda reads what data.table reads there", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(data.frame(.BY = c("a", "a", "b"), v = c(1, 2, 4)))
  env <- rlang::env(.BY = c("p", "q", "r"), name = ".BY")
  read <- function(...) {
    dplyr::collect(summarize_with_margins(step, ..., .by = .BY))$v
  }
  bare <- rlang::new_quosure(quote(.BY), env)
  index <- rlang::new_quosure(quote(.data[[name]]), env)
  # Read outside the expectation, which would expand `!!` first.
  value <- read(across(v, (~ max(!!bare))))
  expect_identical(value, c("a", "b"))
  value <- read(across(v, (~ max(!!index))))
  expect_identical(value, c("a", "b"))
  # The caller's three values, not the column.
  value <- read(across(v, (~ dplyr::n_distinct(!!bare))))
  expect_equal(value, c(3, 3))
})

test_that("dtplyr refuses a nested across() with a value per row", {
  skip_if_suggest_absent("dtplyr")
  dots <- list(
    quote(unlist(across(v, function(x) paste(x, key)))),
    quote(unlist(across(v, over(key))))
  )
  for (name in c(".BY", ".N")) {
    alone <- locked_key_summarizer(name)
    beside <- function(...) alone(..., y = max(.data[[!!name]]))
    for (dot in dots) {
      for (summarized in list(alone, beside)) {
        expect_error(
          summarized(dot, .by = dplyr::all_of(name)),
          class = "marginplyr_key_read_cardinality_error",
          info = paste(name, deparse1(dot))
        )
      }
    }
  }
})

test_that("a function across() takes finds no locked key", {
  skip_if_suggest_absent("dtplyr")
  dot <- quote(across(v, function(x) paste(sum(x), .BY)))
  expect_error(
    dplyr::collect(summarize_with_margins(
      dtplyr::lazy_dt(data.frame(.BY = "a", v = 1)), !!dot, .by = .BY
    )),
    "object '.BY' not found", fixed = TRUE
  )
})

test_that("across() reads a locked key elsewhere than in its function", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(data.frame(.BY = c("a", "a", "b"), v = c(1, 2, 4)))
  # The name under test.
  .BY <- "mine" # nolint: object_name_linter.
  times <- function(k) {
    force(k)
    function(x) sum(x) * nchar(k)
  }
  read <- function(...) {
    dplyr::collect(summarize_with_margins(step, ..., .by = .BY))[[2L]]
  }
  expect_identical(read(across(v, ~ max(.BY))), c("a", "b"))
  expect_identical(read(across(v, list(function(x) max(.BY)))), c("a", "b"))
  expect_identical(read(across(v, !!rlang::quo(max(.BY)))), c("a", "b"))
  for (dot in rlang::exprs(across(v), across(v, NULL))) {
    expect_identical(read(paste(ncol(!!dot), max(.BY))), c("1 a", "1 b"),
                     info = deparse1(dot))
  }
  # Beside a quosure that holds one name.
  expect_equal(
    read(across(v, weighted.mean, !!rlang::quo(v))), c(5 / 3, 4)
  )
  expect_identical(
    read(paste(unlist(across(v, times(.BY))), max(!!rlang::quo(.BY)))),
    c("12 a", "16 b")
  )
  # In a quosure of its own, and beside another function of the caller's.
  expect_identical(
    read(paste(!!rlang::quo(unlist(across(v, times(.BY)))), max(.BY))),
    c("12 a", "16 b")
  )
  expect_identical(
    read(paste(
      unlist(across(v, times(.BY))),
      if_any(v, function(x) sum(x) > nchar(.BY) - 1),
      if_all(v, function(x) sum(x) < nchar(.BY)), max(.BY)
    )),
    c("12 FALSE TRUE a", "16 TRUE FALSE b")
  )
})

test_that("a `.fns` call is evaluated once, as written, for a locked key", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(data.frame(.BY = c("a", "a", "b"), v = c(1, 2, 4)))
  evaluate <- function(summarize) {
    count <- 0L
    warned <- expect_warning(
      query <- summarize(step, across(v, {
        count <- count + 1L
        warning("from `.fns`")
        ~ sum(.data$.x) + c(5, 6, 7)[[pi]]
      }), .by = .BY),
      "from `.fns`"
    )
    expect_identical(dplyr::collect(query)$v, c(10, 11))
    list(count = count, call = conditionCall(warned))
  }
  native <- evaluate(dplyr::summarise)
  expect_identical(native$count, 1L)
  expect_identical(evaluate(summarize_with_margins), native)
  # dtplyr calls a name, and a lambda is no function.
  lambda <- ~ max(.data$.BY)
  expect_error(
    dplyr::collect(summarize_with_margins(step, across(v, lambda), .by = .BY)),
    "could not find function \"lambda\"", fixed = TRUE
  )
  # The name under test.
  .BY <- function(x) sum(x) * 100 # nolint: object_name_linter.
  observed <- summarize_with_margins(step, across(v, .BY), .by = .BY)
  expect_identical(dplyr::collect(observed)$v, c(300, 400))
})

test_that("a literal that reads no locked key adds no copy of it", {
  skip_if_suggest_absent("dtplyr")
  # Read from the query, because the copy changes no value.
  step <- dtplyr::lazy_dt(data.frame(.BY = c("a", "a", "b"), v = c(1, 2, 4)))
  query <- function(...) {
    deparse1(dplyr::show_query(summarize_with_margins(step, ..., .by = .BY)))
  }
  copied <- "..marginplyr_read_key_"
  expect_match(query(x = max(.BY)), copied, fixed = TRUE)
  expect_no_match(query(across(v, function(x) sum(x))), copied, fixed = TRUE)
  expect_no_match(
    query(z = nrow(filter(., if_any(v, (function(x) x > 1))))), copied,
    fixed = TRUE
  )
})
