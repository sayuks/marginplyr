# A summary that is a bare `NA` in some grouping sets takes, on dtplyr, the
# common type a local data frame gives it; the other value is integer, double
# or character in turn.
test_that("dtplyr combines a bare NA with a typed summary across sets", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(g = c("a", "b", "c"), v = 1:3)
  cases <- list(
    integer = list(value = quote(sum(v)), expected = c(1L, 2L, 3L, NA)),
    double = list(value = quote(mean(v)), expected = c(1, 2, 3, NA)),
    character = list(
      value = quote(as.character(sum(v))), expected = c("1", "2", "3", NA)
    )
  )
  for (case in cases) {
    results <- lapply(list(dtplyr::lazy_dt(data), data), function(input) {
      as.data.frame(dplyr::collect(summarize_with_margins(
        input,
        s = if (grouping_bit(g) == 1L) NA else !!case$value,
        .grouping = rollup(g)
      )))
    })
    expect_identical(results[[1L]]$g, c("a", "b", "c", "Total"))
    expect_identical(results[[1L]]$s, case$expected)
    expect_identical(results[[1L]], results[[2L]])
  }
})

test_that("dtplyr combines a bare NA across sets under .by and .sort", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(
    k = c("p", "p", "q"), g = c("a", "b", "a"), v = c(1L, 2L, 4L)
  )
  result <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data),
    s = if (grouping_bit(g) == 1L) NA else sum(v),
    .by = k, .grouping = rollup(g), .sort = "last"
  ))
  expect_identical(result$k, c("p", "p", "p", "q", "q"))
  expect_identical(result$g, c("a", "b", "Total", "a", "Total"))
  expect_identical(result$s, c(1L, 2L, NA, 4L, NA))
})

test_that("dtplyr refuses summaries with no common type across sets", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(g = c("a", "b"), v = 1:2)
  query <- summarize_with_margins(
    dtplyr::lazy_dt(data),
    s = if (grouping_bit(g) == 1L) "none" else sum(v),
    .grouping = rollup(g)
  )
  expect_error(
    dplyr::collect(query),
    "Summary `s` has no common type across grouping sets",
    class = "marginplyr_error"
  )
})

# A summary that is only a Grouping helper is assigned after the grouped
# summary, so the call's other summaries keep data.table's GForce path (#1920).
helper_gforce_data <- function() {
  data.frame(
    g = c("a", "a", "b", "b", "b"),
    k = c("x", "y", "x", "x", "y"),
    i = c(1L, 2L, 3L, 4L, 6L)
  )
}

test_that("a direct helper beside an integer median matches a local frame", {
  skip_if_suggest_absent("dtplyr")
  data <- helper_gforce_data()
  calls <- list(
    rollup = quote(summarize_with_margins(
      input, m = median(i), b = grouping_bit(g), .grouping = rollup(g)
    )),
    id = quote(summarize_with_margins(
      input, m = median(i), b = grouping_id(g, k), .grouping = rollup(g, k)
    )),
    first = quote(summarize_with_margins(
      input, b = grouping_bit(g), m = median(i), .grouping = rollup(g)
    )),
    cube = quote(summarize_with_margins(
      input, m = median(i), b = grouping_bit(g), .grouping = cube(g, k)
    )),
    set_id = quote(summarize_with_margins(
      input, m = median(i), b = grouping_bit(g), .grouping = rollup(g),
      .id = "set"
    )),
    by = quote(summarize_with_margins(
      input, m = median(i), b = grouping_bit(k), .by = g,
      .grouping = rollup(k)
    )),
    keep = quote(summarize_with_margins(
      input, m = median(i), b = grouping_bit(g), .grouping = rollup(g),
      .duplicates = "keep"
    )),
    sort_first = quote(summarize_with_margins(
      input, m = median(i), b = grouping_bit(g), .grouping = rollup(g),
      .sort = "first"
    )),
    no_label = quote(summarize_with_margins(
      input, m = median(i), b = grouping_bit(g), .grouping = rollup(g),
      .margin_label = NULL
    )),
    share_total = quote(summarize_with_margins(
      input, m = median(i), b = grouping_bit(g), p = share_of_total(m),
      .grouping = rollup(g)
    )),
    share_parent = quote(summarize_with_margins(
      input, m = median(i), b = grouping_bit(g), p = share_of_parent(m),
      .grouping = rollup(g)
    ))
  )
  for (name in names(calls)) {
    local_frame <- eval(calls[[name]], list(input = data))
    result <- dplyr::collect(
      eval(calls[[name]], list(input = dtplyr::lazy_dt(data)))
    )
    expect_identical(
      dplyr::as_tibble(result), dplyr::as_tibble(local_frame), info = name
    )
  }
})

test_that("a direct helper beside an overflowing integer sum is accepted", {
  skip_if_suggest_absent("dtplyr")
  data <- helper_gforce_data()
  data$big <- c(.Machine$integer.max, 1L, 1L, 1L, 1L)
  # data.table coerces the overflowing group with a warning of its own.
  result <- suppressWarnings(dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data), s = sum(big), b = grouping_bit(g),
    .grouping = rollup(g)
  )))
  expect_identical(result$s, c(2147483648, 3, 2147483651))
  expect_identical(result$b, c(0L, 0L, 1L))
})

test_that("only a direct helper beside another summary leaves the grouped j", {
  skip_if_suggest_absent("dtplyr")
  input <- dtplyr::lazy_dt(helper_gforce_data())
  assigned_after <- function(result, name) {
    query <- paste(utils::capture.output(dplyr::show_query(result)),
                   collapse = "")
    grepl(sprintf("`:=`(%s = ", name), query, fixed = TRUE)
  }
  expect_true(assigned_after(summarize_with_margins(
    input, m = median(i), b = grouping_bit(g), .grouping = rollup(g)
  ), "b"))
  expect_false(assigned_after(summarize_with_margins(
    input, m = median(i), b = n() * grouping_bit(g), .grouping = rollup(g)
  ), "b"))
  expect_false(assigned_after(summarize_with_margins(
    input, b = grouping_bit(g), .grouping = rollup(g)
  ), "b"))
  expect_false(assigned_after(summarize_with_margins(
    input, m = mean(i), b = 0L, .grouping = rollup(g)
  ), "b"))
})

# A summary that expands to no column leaves the helper as the only entry of
# `j`. Assigning the helper after the grouped summary would leave data.table an
# empty `j`, which returns no rows for a keyed set (#1920).
test_that("a helper beside an empty across() keeps every grouping set's rows", {
  skip_if_suggest_absent("dtplyr")
  data <- helper_gforce_data()
  calls <- list(
    across_first = quote(summarize_with_margins(
      input, dplyr::across(dplyr::starts_with("zzz"), sum),
      b = grouping_bit(g), .grouping = rollup(g)
    )),
    across_last_by = quote(summarize_with_margins(
      input, b = grouping_bit(g),
      dplyr::across(dplyr::starts_with("zzz"), sum),
      .by = k, .grouping = rollup(g)
    ))
  )
  for (name in names(calls)) {
    local_frame <- eval(calls[[name]], list(input = data))
    result <- dplyr::collect(
      eval(calls[[name]], list(input = dtplyr::lazy_dt(data)))
    )
    # dtplyr's keyed `j` sorts the rows within a set; the rows are compared.
    by_key <- function(x) {
      dplyr::arrange(dplyr::as_tibble(x), dplyr::across(dplyr::everything()))
    }
    expect_identical(by_key(result), by_key(local_frame), info = name)
  }
})

# The step dtplyr builds from a branch's summaries reads the caller's bindings,
# so a limit raised by one is the caller's, and a handler that read it as its
# own answer would return a result instead (#1920).
test_that("a limit reading a binding in a helper's step reaches the caller", {
  skip_if_suggest_absent("dtplyr")
  caller <- rlang::env()
  makeActiveBinding("offset", function() {
    expire_time_limit()
    10
  }, caller)
  caller$source <- dtplyr::lazy_dt(
    data.frame(k = c(1L, 1L), g = c("a", "b"), x = c(1, 2))
  )

  expect_true(is_time_limit_error(catch_time_limited(
    rlang::eval_bare(quote(dplyr::collect(summarize_with_margins(
      source, s = sum(x) + offset, b = grouping_bit(g), .by = k,
      .grouping = rollup(g)
    ))), caller)
  )))
})

# What a helper's name can reach beyond a bare symbol: a string subscript, and
# an `across()` that names its output after it. Leaving the helper in `j` keeps
# whatever dtplyr does with such a call, which is to refuse it. `renamed_onto`
# carries a third summary so that its `j` is not left empty by the helper
# leaving, which keeps the duplicated name the only reason to leave it in.
test_that("a helper another summary reads or renames onto stays in j", {
  skip_if_suggest_absent("dtplyr")
  data <- helper_gforce_data()
  data$b <- c(10L, 20L, 40L, 50L, 30L)
  calls <- list(
    string_read = quote(summarize_with_margins(
      input, m = median(i), b = grouping_bit(g), c = max(.data[["b"]]),
      .grouping = grouping_sets(g, k)
    )),
    variable_read = quote(summarize_with_margins(
      input, b = grouping_bit(g), c = max(.data[[column]]),
      .grouping = grouping_sets(g, k)
    )),
    bare_read = quote(summarize_with_margins(
      input, m = median(i), b = grouping_bit(g), c = max(b),
      .grouping = grouping_sets(g, k)
    )),
    renamed_onto = quote(summarize_with_margins(
      input, m = sum(i), b = grouping_bit(g),
      dplyr::across(i, sum, .names = "b"),
      .by = k, .grouping = rollup(g)
    ))
  )
  refusals <- c(
    string_read = "refers to a variable created earlier",
    variable_read = "refers to a variable created earlier",
    bare_read = "refers to a variable created earlier",
    renamed_onto = "duplicated column name"
  )
  column <- "b"
  for (name in names(calls)) {
    local_frame <- eval(calls[[name]], list(input = data, column = column))
    result <- tryCatch(
      dplyr::collect(eval(
        calls[[name]], list(input = dtplyr::lazy_dt(data), column = column)
      )),
      error = function(cnd) cnd
    )
    if (inherits(result, "error")) {
      expect_match(conditionMessage(result), refusals[[name]], info = name)
    } else {
      expect_identical(
        dplyr::as_tibble(result), dplyr::as_tibble(local_frame), info = name
      )
    }
  }
})

# A step that is not a grouped summary has no `j` for a helper to leave.
test_that("a step without a grouped j keeps every helper in j", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(helper_gforce_data())
  expect_false(helpers_stay_distinct_in_j(step, "b"))
})

test_that("a direct helper among unnamed summaries keeps column order", {
  skip_if_suggest_absent("dtplyr")
  data <- helper_gforce_data()
  data$j <- c(2L, 1L, 5L, 3L, 8L)
  calls <- list(
    helper_first = quote(summarize_with_margins(
      input, b = grouping_bit(g), dplyr::across(c(i, j), sum),
      .grouping = rollup(g)
    )),
    between_across = quote(summarize_with_margins(
      input, dplyr::across(c(i, j), sum, .names = "s_{.col}"),
      b = grouping_bit(g),
      dplyr::across(c(i, j), max, .names = "x_{.col}"),
      .grouping = rollup(g)
    )),
    adjacent = quote(summarize_with_margins(
      input, b = grouping_bit(g), a = grouping_id(g),
      dplyr::across(c(i, j), sum), .grouping = rollup(g)
    )),
    after_named = quote(summarize_with_margins(
      input, m = median(i), dplyr::across(j, sum), b = grouping_bit(g),
      n_rows = dplyr::n(), .grouping = rollup(g)
    )),
    id_and_by = quote(summarize_with_margins(
      input, b = grouping_id(k), dplyr::across(c(i, j), sum),
      .by = g, .grouping = rollup(k), .id = "set"
    )),
    share = quote(summarize_with_margins(
      input, b = grouping_bit(g), dplyr::across(c(i, j), sum),
      dplyr::across(c(i, j), share_of_total, .names = "{.col}_share"),
      .grouping = rollup(g)
    ))
  )
  for (name in names(calls)) {
    local_frame <- eval(calls[[name]], list(input = data))
    result <- dplyr::collect(
      eval(calls[[name]], list(input = dtplyr::lazy_dt(data)))
    )
    expect_identical(names(result), names(local_frame), info = name)
    expect_identical(
      dplyr::as_tibble(result), dplyr::as_tibble(local_frame), info = name
    )
  }
})

# dtplyr evaluates an environment symbol and an `across(.fns =)` argument when
# it builds a step, so every step built from the caller's summaries reads the
# caller's bindings once more. A grouping set builds one.
test_that("a direct helper reads the caller's bindings once per grouping set", {
  skip_if_suggest_absent("dtplyr")
  caller <- new.env(parent = environment())
  caller$input <- dtplyr::lazy_dt(helper_gforce_data())
  reads <- 0L
  makeActiveBinding("offset", function() {
    reads <<- reads + 1L
    reads * 10
  }, caller)
  factory_calls <- 0L
  caller$make_fn <- function() {
    factory_calls <<- factory_calls + 1L
    function(value) sum(value)
  }
  rollup_sets <- 2L
  summaries <- list(
    helper_last = quote(summarize_with_margins(
      input, s = sum(i) + offset, b = grouping_bit(g),
      .by = k, .grouping = rollup(g)
    )),
    helper_first = quote(summarize_with_margins(
      input, b = grouping_bit(g), s = sum(i) + offset,
      .by = k, .grouping = rollup(g)
    )),
    among_unnamed = quote(summarize_with_margins(
      input, dplyr::across(i, sum, .names = "t_{.col}"), b = grouping_bit(g),
      s = sum(i) + offset, .by = k, .grouping = rollup(g)
    )),
    without_helper = quote(summarize_with_margins(
      input, s = sum(i) + offset, .by = k, .grouping = rollup(g)
    ))
  )
  for (name in names(summaries)) {
    reads <- 0L
    dplyr::collect(eval(summaries[[name]], caller))
    expect_identical(reads, rollup_sets, info = name)
  }
  for (call in list(
    quote(summarize_with_margins(
      input, dplyr::across(i, make_fn()), b = grouping_bit(g),
      .by = k, .grouping = rollup(g)
    )),
    quote(summarize_with_margins(
      input, b = grouping_bit(g), dplyr::across(i, make_fn()),
      .by = k, .grouping = rollup(g)
    ))
  )) {
    factory_calls <- 0L
    dplyr::collect(eval(call, caller))
    expect_identical(factory_calls, rollup_sets)
  }
})
