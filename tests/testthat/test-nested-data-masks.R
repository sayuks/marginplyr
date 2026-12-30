test_that("nested Margin summaries keep their own Grouping plan", {
  outer <- tibble::tibble(g = "a")
  inner <- tibble::tibble(g = "b", h = "c", value = 2)
  independent <- function() {
    summarize_with_margins(
      inner,
      bit = grouping_bit(g),
      id = marginplyr::grouping_id(g, h),
      .grouping = cube(g, h)
    )
  }
  expected <- independent()
  expect_identical(expected$bit, c(0L, 0L, 1L, 1L))
  expect_identical(expected$id, c(0L, 1L, 2L, 3L))

  actual <- summarize_with_margins(
    outer,
    nested = list(marginplyr::summarize_with_margins(
      inner,
      bit = grouping_bit(g),
      id = marginplyr::grouping_id(g, h),
      .grouping = cube(g, h)
    )),
    control = list(independent()),
    .grouping = rollup(g)
  )
  expect_length(actual$nested, 2L)
  for (i in seq_len(nrow(actual))) {
    expect_identical(actual$nested[[i]], expected)
    expect_identical(actual$nested[[i]], actual$control[[i]])
  }
})

test_that("nested Grouping bits do not become outer branch constants", {
  data <- tibble::tibble(g = "a")
  actual <- summarize_with_margins(
    data,
    nested = list(summarise_with_margins(
      data,
      bit = marginplyr::grouping_bit(g),
      id = grouping_id(),
      .grouping = rollup(g)
    )),
    .grouping = rollup(g)
  )
  for (nested in actual$nested) {
    expect_identical(nested$bit, c(0L, 1L))
    expect_identical(nested$id, c(0L, 1L))
  }
})

test_that("nested Margin summaries own Parent and Total share validation", {
  outer <- tibble::tibble(g = "a", value = 5)
  inner <- tibble::tibble(h = c("a", "b"), value = c(2, 6))
  independent <- function() {
    summarize_with_margins(
      inner, total = sum(value),
      parent = share_of_parent(total),
      overall = marginplyr::share_of_total(total),
      .grouping = rollup(h)
    )
  }
  expected <- independent()
  expect_identical(expected$parent, c(0.25, 0.75, 1))
  expect_identical(expected$overall, c(0.25, 0.75, 1))

  actual <- summarize_with_margins(
    outer,
    nested = list(summarize_with_margins(
      inner, total = sum(value),
      parent = share_of_parent(total),
      overall = marginplyr::share_of_total(total),
      .grouping = rollup(h)
    )),
    control = list(independent()),
    .grouping = grouping_set(g)
  )
  expect_identical(actual$nested[[1L]], expected)
  expect_identical(actual$nested, actual$control)

  with_outer_share <- summarize_with_margins(
    outer,
    total = sum(value), parent = share_of_total(total),
    nested = list(summarize_with_margins(
      inner, parent = sum(value), overall = share_of_total(parent),
      .grouping = rollup(h)
    )),
    selected = list(dplyr::mutate(
      tibble::tibble(parent = 2), dplyr::across(parent, ~ .x * 2)
    )),
    .grouping = rollup(g)
  )
  for (nested in with_outer_share$nested) {
    expect_identical(nested$parent, c(2, 6, 8))
    expect_identical(nested$overall, c(0.25, 0.75, 1))
  }
  for (selected in with_outer_share$selected) {
    expect_identical(selected, tibble::tibble(parent = 4))
  }
  expect_error(
    summarize_with_margins(
      outer, total = sum(value), parent = share_of_total(total),
      nested = list(dplyr::mutate(tibble::tibble(x = parent), x = x * 2)),
      .grouping = rollup(g)
    ),
    "Ordinary summaries cannot use an earlier Total share",
    class = "marginplyr_error"
  )
})

test_that("operation inputs still evaluate in the enclosing Margin summary", {
  data <- tibble::tibble(g = "a")
  actual <- summarize_with_margins(
    data,
    nested = list((dplyr::mutate)(
      .data = tibble::tibble(g = grouping_bit(g)),
      dplyr::across(dplyr::everything(), ~ .x * 2)
    )),
    partial = list(dplyr::mutate(
      .d = tibble::tibble(g = grouping_bit(g)),
      dplyr::across(dplyr::everything(), ~ .x * 2)
    )),
    computed = list((function(bit = grouping_bit(g)) {
      list(bit = bit, data = dplyr::mutate(
        tibble::tibble(g = 1), dplyr::across(dplyr::everything(), ~ .x * 2)
      ))
    })()),
    captured = list(quote(dplyr::mutate(data, bit = grouping_bit(g)))),
    evaluated = eval(quote(grouping_bit(g))),
    .grouping = rollup(g)
  )
  expect_identical(actual$nested, list(
    tibble::tibble(g = 0), tibble::tibble(g = 2)
  ))
  expect_identical(actual$partial, actual$nested)
  expect_identical(lapply(actual$computed, `[[`, "bit"), list(0L, 1L))
  for (computed in actual$computed) {
    expect_identical(computed$data, tibble::tibble(g = 2))
  }
  expect_identical(actual$captured, rep(list(
    quote(dplyr::mutate(data, bit = grouping_bit(g)))
  ), 2))
  expect_identical(actual$evaluated, c(0L, 1L))
  expect_error(
    summarize_with_margins(
      data, nested = list(dplyr::mutate(dplyr::cur_group())),
      .grouping = rollup(g)
    ),
    "does not support",
    class = "marginplyr_error"
  )
})

test_that("nested lazy summaries do not execute their input", {
  outer <- tibble::tibble(g = "a")
  inner <- dbplyr::lazy_frame(h = "b", value = 2)
  expected <- summarize_with_margins(
    inner, total = sum(value), bit = grouping_bit(h),
    .grouping = rollup(h)
  )
  actual <- summarize_with_margins(
    outer,
    nested = list(summarize_with_margins(
      inner, total = sum(value), bit = grouping_bit(h),
      .grouping = rollup(h)
    )),
    .grouping = rollup(g)
  )
  for (nested in actual$nested) {
    expect_s3_class(nested, "tbl_lazy")
    expect_identical(dbplyr::sql_render(nested), dbplyr::sql_render(expected))
  }
})

test_that("nested pick selections are expanded in their own data mask", {
  inner <- tibble::tibble(g = 1, x = 2)
  independent <- function() {
    dplyr::mutate(inner, y = rowSums(dplyr::pick(dplyr::everything())))
  }
  expected <- tibble::tibble(g = 1, x = 2, y = 3)
  expect_identical(independent(), expected)
  for (key in list(10, "a")) {
    outer <- tibble::tibble(g = key, x = 20)
    actual <- summarize_with_margins(
      outer,
      nested = list(dplyr::mutate(
        inner, y = rowSums(dplyr::pick(dplyr::everything()))
      )),
      picked = list(dplyr::summarise(
        inner, columns = list(dplyr::pick(g, x))
      )),
      control = list(independent()),
      .grouping = rollup(g)
    )
    for (i in seq_len(nrow(actual))) {
      expect_identical(actual$nested[[i]], expected)
      expect_identical(actual$nested[[i]], actual$control[[i]])
      expect_identical(actual$picked[[i]]$columns[[1L]], inner)
    }
  }
})

test_that("nested data-mask wrappers ignore the caller's function binding", {
  input <- data.frame(x = 1:3)
  reads <- 0L
  replacement <- function() data.frame(z = 99L)
  factory <- function(...) replacement
  masked_function <- function(...) {
    reads <<- reads + 1L
    factory
  }
  rlang::env_bind(environment(), `function` = masked_function)

  ordinary <- dplyr::summarize(
    input, answer = sum(dplyr::mutate(input, z = x)$z)
  )
  actual <- summarize_with_margins(
    input, answer = sum(dplyr::mutate(input, z = x)$z)
  )
  expect_identical(ordinary$answer, 6L)
  expect_identical(actual$answer, 6L)
  expect_identical(reads, 0L)
})

test_that("function expressions in a nested verb keep caller lookup", {
  input <- data.frame(x = 1:3)
  increment <- function(value) value + 10L
  rlang::env_bind(environment(), `function` = function(...) increment)

  ordinary <- dplyr::summarize(
    input, answer = sum(dplyr::mutate(input, z = (function(value) value)(x))$z)
  )
  actual <- summarize_with_margins(
    input, answer = sum(dplyr::mutate(input, z = (function(value) value)(x))$z)
  )
  expect_identical(ordinary$answer, 36L)
  expect_identical(actual$answer, ordinary$answer)
})

test_that("nested dplyr selections use their own data mask", {
  outer <- tibble::tibble(g = "a", value = 1)
  inner <- tibble::tibble(g = 1, x = 2)
  independent <- function() {
    dplyr::mutate(inner, dplyr::across(dplyr::everything(), ~ .x * 2))
  }
  expected <- tibble::tibble(g = 2, x = 4)
  expect_identical(independent(), expected)

  actual <- summarize_with_margins(
    outer,
    nested = list(dplyr::mutate(
      inner, dplyr::across(dplyr::everything(), ~ .x * 2)
    )),
    from_outer = list(dplyr::mutate(dplyr::pick(value), value = value * 2)),
    piped = list(dplyr::`%>%`(inner, dplyr::mutate(
      dplyr::across(dplyr::everything(), ~ .x * 2)
    ))),
    selected = list(dplyr::select(inner, dplyr::where(is.numeric))),
    counted = list(dplyr::count(
      inner, wt = rowSums(dplyr::across(dplyr::everything()))
    )),
    grouped = list(dplyr::summarise(
      dplyr::group_by(inner, g), group = dplyr::cur_group_id()
    )),
    control = list(independent()),
    .grouping = rollup(g)
  )
  for (i in seq_len(nrow(actual))) {
    expect_identical(actual$nested[[i]], expected)
    expect_identical(actual$from_outer[[i]], tibble::tibble(value = 2))
    expect_identical(actual$piped[[i]], expected)
    expect_identical(actual$nested[[i]], actual$control[[i]])
    expect_identical(actual$selected[[i]], inner)
    expect_identical(actual$counted[[i]], tibble::tibble(n = 3))
    expect_identical(actual$grouped[[i]]$group, 1L)
  }
  expect_error(
    summarize_with_margins(
      outer, nested = list(dplyr::mutate()), .grouping = rollup(g)
    ),
    "no applicable method"
  )
})

# The direct dplyr calls establish the reference value at each grain.
expect_nested_input_evaluation <- function(input, expr, total, detail) {
  ordinary <- dplyr::summarize(input, answer = !!expr)
  grouped <- dplyr::summarize(input, answer = !!expr, .by = dplyr::all_of("g"))
  expect_identical(ordinary$answer, total)
  expect_identical(grouped$answer, detail)
  expect_identical(
    summarize_with_margins(input, answer = !!expr)$answer,
    ordinary$answer
  )
  expect_identical(
    summarize_with_margins(input, answer = !!expr, .by = dplyr::all_of("g"),
                           .sort = "last")$answer,
    grouped$answer
  )
  expect_identical(
    summarize_with_margins(
      input, answer = !!expr, .grouping = rollup(dplyr::all_of("g")),
      .sort = "last"
    )$answer,
    c(grouped$answer, ordinary$answer)
  )
}

# The local input classes exercise the same expressions at all three grains.
nested_scope_inputs <- function() {
  data <- data.frame(g = c("a", "b"), x = c(1L, 2L))
  inputs <- list(data, tibble::as_tibble(data))
  if (suggest_available("data.table")) {
    inputs <- c(inputs, list(data.table::as.data.table(data)))
  }
  inputs
}

test_that("return from a nested verb input exits the caller function", {
  expr <- rlang::expr((function() {
    dplyr::mutate(return(sum(x)), z = 1L)
    99L
  })())
  for (input in nested_scope_inputs()) {
    expect_nested_input_evaluation(input, expr, 3L, 1:2)
  }
})

test_that("assignment in a nested verb input updates the caller variable", {
  expr <- rlang::expr((function() {
    value <- 99L
    dplyr::mutate(
      {
        value <- sum(x)
        data.frame(z = value)
      },
      z = z + 1L
    )
    value
  })())
  for (input in nested_scope_inputs()) {
    expect_nested_input_evaluation(input, expr, 3L, 1:2)
  }
})

test_that("nested pick uses the inner mask after a caller input assignment", {
  expr <- rlang::expr((function() {
    value <- 99L
    nested <- dplyr::mutate(
      {
        value <- sum(x)
        data.frame(z = value)
      },
      extra = rowSums(dplyr::pick(z))
    )
    value + nested$extra
  })())
  for (input in nested_scope_inputs()) {
    expect_nested_input_evaluation(input, expr, 6, c(2, 4))
  }
})

test_that("explicit input evaluation retains ordinary scope and control flow", {
  direct_return <- rlang::expr((function() {
    return(sum(x))
    99L
  })())
  explicit_input <- rlang::expr((function() {
    value <- 99L
    input <- {
      value <- sum(x)
      data.frame(z = value)
    }
    nested <- dplyr::mutate(input, extra = rowSums(dplyr::pick(z)))
    value + nested$extra
  })())
  for (input in nested_scope_inputs()) {
    expect_nested_input_evaluation(input, direct_return, 3L, 1:2)
    expect_nested_input_evaluation(input, explicit_input, 6, c(2, 4))
  }
})

test_that("Arrow Table refuses an unsupported nested summary before reading", {
  skip_if_suggest_absent("arrow")
  input <- arrow::Table$create(data.frame(x = c(1L, 2L)))
  expr <- rlang::expr(dplyr::group_by(tibble::tibble(z = sum(x)), z))

  ordinary <- observe_arrow_collection({
    expect_warning(
      result <- dplyr::summarize(input, !!expr),
      "Pulling data into R"
    )
    result
  })
  expect_true(ordinary$entries > 0L)
  expect_identical(ordinary$result$z, 3L)

  actual <- observe_arrow_collection(summarize_with_margins(input, !!expr))
  expect_identical(actual$entries, 0L)
  expect_s3_class(actual$result, "marginplyr_error")
  message <- conditionMessage(actual$result)
  expect_match(message, rlang::expr_text(expr), fixed = TRUE)
  expect_match(message, "Collect the Arrow input first", fixed = TRUE)
  expect_match(message, "Select the columns you need before collecting",
               fixed = TRUE)
})

test_that("Arrow Dataset keeps its refusal of an unsupported nested summary", {
  skip_if_suggest_absent("arrow")
  input <- arrow::InMemoryDataset$create(arrow::Table$create(x = c(1L, 2L)))
  expr <- rlang::expr(dplyr::group_by(tibble::tibble(z = sum(x)), z))

  ordinary <- observe_arrow_collection(dplyr::summarize(input, !!expr))
  expect_identical(ordinary$entries, 0L)
  expect_s3_class(ordinary$result, "arrow_not_supported")

  actual <- observe_arrow_collection(summarize_with_margins(input, !!expr))
  expect_identical(actual$entries, 0L)
  expect_identical(class(actual$result), class(ordinary$result))
  expect_identical(conditionMessage(actual$result),
                   conditionMessage(ordinary$result))
})

test_that("supported Arrow summaries stay lazy until collection", {
  skip_if_suggest_absent("arrow")
  table <- arrow::Table$create(x = c(1L, 2L))
  for (input in list(table, arrow::InMemoryDataset$create(table))) {
    actual <- observe_arrow_collection(
      summarize_with_margins(input, answer = sum(x))
    )
    expect_identical(actual$entries, 0L)
    expect_s3_class(actual$result, "arrow_dplyr_query")
    expect_identical(dplyr::collect(actual$result)$answer, 3L)
  }
})

# A Margin summary of `expr`, a quosure, at `rollup(g)` and a plain summary at
# each grain both return the value the nested call gives evaluated alone.
expect_nested_verb_value <- function(input, expr, alone) {
  outer <- dplyr::collect(summarize_with_margins(
    input, n = !!expr, .grouping = rollup(dplyr::all_of("g")), .sort = "last"
  ))
  native <- dplyr::summarise(
    dplyr::collect(input), n = !!expr, .by = dplyr::all_of("g")
  )
  expect_identical(native$n, rep(alone, nrow(native)))
  expect_identical(outer$n, rep(alone, nrow(outer)))
}

nested_verb_frame <- function() {
  tibble::tibble(g = c("x", "y", "z"), aa = 1:3)
}

test_that("filter_out() and nest_by() own their selections (#1819)", {
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- nested_verb_frame()
  expect_nested_verb_value(input, rlang::quo(nrow(dplyr::filter_out(
    nested_g, dplyr::if_any(dplyr::everything(), ~ .x == "x")
  ))), 2L)
  expect_nested_verb_value(input, rlang::quo(ncol(dplyr::nest_by(
    nested_g, dplyr::across(dplyr::everything())
  ))), 3L)
})

# dplyr expands `pick()` syntactically in any call argument, so a plain summary
# reads this nested-only column from the outer data and fails; the registered
# `filter()` already returns its own mask's value, the control here.
test_that("pick() inside filter_out() and nest_by() reads its own frame", {
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- nested_verb_frame()
  picked <- function(expr) {
    summarize_with_margins(input, n = !!expr, .grouping = rollup(g))$n
  }
  expect_identical(
    picked(quote(nrow(dplyr::filter(nested_g, dplyr::pick(aa)[[1L]] > 1L)))),
    rep(2L, 3L)
  )
  expect_identical(
    picked(quote(nrow(dplyr::filter_out(
      nested_g, dplyr::pick(aa)[[1L]] > 1L
    )))),
    rep(1L, 3L)
  )
  expect_identical(
    picked(quote(nrow(dplyr::nest_by(nested_g, dplyr::pick(aa)[[1L]] > 1L)))),
    rep(2L, 3L)
  )
})

test_that("filter_out() and nest_by() own them on a dtplyr input (#1819)", {
  skip_if_suggest_absent("dtplyr")
  input <- dtplyr::lazy_dt(data.frame(g = c("a", "a", "b"), v = c(1, 2, 4)))
  nested_g <- nested_verb_frame()
  expect_nested_verb_value(input, rlang::quo(nrow(dplyr::filter_out(
    nested_g, dplyr::if_any(dplyr::everything(), ~ .x == "x")
  ))), 2L)
  expect_nested_verb_value(input, rlang::quo(ncol(dplyr::nest_by(
    nested_g, dplyr::across(dplyr::everything())
  ))), 3L)
})

# dtplyr translates a `pick()` it can see, so a nested verb whose input is the
# enclosing summary's own `pick()` needs no shield there (#1974). The control is
# dtplyr's own `summarise()` at each grain, not a literal.
test_that("a nested verb over the enclosing pick() matches dtplyr (#1974)", {
  skip_if_suggest_absent("dtplyr")
  input <- dtplyr::lazy_dt(data.frame(g = c("a", "a", "b"), v = c(1, 2, 4)))
  piped <- rlang::quo(
    # magrittr's pipe is the syntax under test.
    nrow(pick(v) %>% dplyr::filter(v > 1)) # nolint: pipe_consistency_linter.
  )
  exprs <- list(
    filter = rlang::quo(nrow(dplyr::filter(pick(v), v > 1))),
    pipe = piped,
    mutate = rlang::quo(nrow(dplyr::mutate(pick(v), w = v + 1))),
    arrange = rlang::quo(nrow(dplyr::arrange(pick(v), v)))
  )
  for (name in names(exprs)) {
    expr <- exprs[[name]]
    by_g <- dplyr::collect(dplyr::summarise(input, s = !!expr, .by = g))
    total <- dplyr::collect(dplyr::summarise(input, s = !!expr))$s
    for (grouping in list(rollup(g), cube(g))) {
      actual <- dplyr::collect(summarize_with_margins(
        input, s = !!expr, .grouping = grouping, .sort = "last"
      ))
      grain <- actual[actual$g != "Total", ]
      expect_identical(
        grain$s[order(grain$g)], by_g$s[order(by_g$g)],
        label = paste(name, "per group")
      )
      expect_identical(
        actual$s[actual$g == "Total"], total,
        label = paste(name, "total")
      )
    }
    one_set <- dplyr::collect(summarize_with_margins(
      input, s = !!expr, .grouping = grouping_set(g)
    ))
    expect_identical(
      one_set$s[order(one_set$g)], by_g$s[order(by_g$g)],
      label = paste(name, "one set")
    )
  }
})

test_that("a nested verb over another input stays shielded (#1974)", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- nested_verb_frame()
  for (expr in list(
    rlang::quo(nrow(dplyr::filter(nested_g, dplyr::pick(aa)[[1L]] > 1L))),
    rlang::quo(nrow(dplyr::filter(data.frame(x = v), x > 1)))
  )) {
    expect_identical(
      dplyr::collect(summarize_with_margins(
        dtplyr::lazy_dt(data), s = !!expr, .grouping = rollup(g)
      )),
      tibble::as_tibble(
        summarize_with_margins(data, s = !!expr, .grouping = rollup(g))
      )
    )
  }
})

# dtplyr evaluates its translation where `lazy_dt()` was called.
group_dot_env <- function(...) {
  env <- rlang::env(
    parent.env(globalenv()), ...,
    `%>%` = magrittr::`%>%`, `%$%` = magrittr::`%$%`,
    `%<>%` = magrittr::`%<>%`,
    other = data.frame(v = c(0, 3, 5, 7), aa = 1:4)
  )
  env$input <- eval(quote(dtplyr::lazy_dt(
    data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
  )), env)
  env
}

group_dot_value <- function(expr, env, summarise = summarize_with_margins) {
  out <- dplyr::collect(summarise(
    env$input, w = !!rlang::new_quosure(expr, env), .by = "g"
  ))
  out$w[order(out$g)]
}

group_dot_native <- function(expr, env) {
  group_dot_value(expr, env, dplyr::summarise)
}

# magrittr fixes the pipes' names, and their infix spellings are what is under
# test.
# nolint start: pipe_consistency_linter.
test_that("a nested verb that reads the group's data matches dtplyr (#2157)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  # The check for held keys subsets an injected quosure.
  withr::local_options(lifecycle_verbosity = "quiet")
  # A `.` of the caller's is not the group's data either.
  envs <- list(
    unbound = group_dot_env(),
    caller = group_dot_env(. = data.frame(v = c(9, 9, 9, 9)))
  )
  exprs <- rlang::exprs(
    filter = nrow(filter(., v > 1)),
    slice = nrow(slice(., 1)),
    plain = nrow(subset(., v > 1)),
    wrapped = nrow(filter(as.data.frame(.), v > 1)),
    named = nrow(filter(v > 1, .data = .)),
    copied = nrow(filter({
      z <- .
      z
    }, v > 1)),
    copied_by_name = nrow(filter(local({
      assign("z", .)
      z
    }), v > 1)),
    injected = nrow(filter(!!rlang::quo(.), v > 1)),
    injected_verb = nrow(!!rlang::quo(filter(., v > 1))),
    piped = as.data.frame(.) %>% filter(v > 1) %>% nrow(),
    exposed = nrow(filter(as.data.frame(.) %$% data.frame(v = v), v > 1)),
    swapped = nrow(filter(`%>%`(rhs = head(9), lhs = as.data.frame(.)), v > 1)),
    formula = nrow(filter(model.frame(v ~ 1, data = .), v > 1)),
    literal = sum(vapply(1:2, function(i) nrow(filter(., v > i)), 1L)),
    case = case_when(n() > 0 ~ nrow(filter(., v > 1)), TRUE ~ 0L),
    owned = nrow(filter(., v > nrow(filter(., v > 1)))),
    arm = nrow(filter(head(other, case_when(n() > 0 ~ nrow(.))), v < 9)),
    arm_parens = nrow(filter(
      head(other, (case_when(n() > 0 ~ nrow(.)))), v < 9
    )),
    arm_head = nrow(filter(head(other, (case_when)(n() > 0 ~ nrow(.))), v < 9)),
    match = nrow(filter(head(other, case_match(1, 1 ~ nrow(.))), v < 9)),
    replace = nrow(filter(head(other, replace_when(9, TRUE ~ nrow(.))), v < 9)),
    recode = nrow(filter(head(other, recode_values(1, 1 ~ nrow(.))), v < 9)),
    value = nrow(filter(head(other, replace_values(1, 1 ~ nrow(.))), v < 9)),
    replace_parens = nrow(filter(
      head(other, replace_when(9, (TRUE ~ nrow(.)))), v < 9
    )),
    recode_parens = nrow(filter(
      head(other, recode_values(1, (1 ~ nrow(.)))), v < 9
    )),
    value_parens = nrow(filter(
      head(other, replace_values(1, (1 ~ nrow(.)))), v < 9
    )),
    any = nrow(filter(., if_any(everything(), ~ .x > 1))),
    any_body = nrow(filter(mutate(., q = 1), if_any(
      v, ~ if_any(v, ~ .x > ncol(pick(everything())))
    ))),
    any_body_literal = nrow(filter(mutate(., q = 1), if_any(
      v, ~ if_any(v, function(z) z > ncol(pick(everything())))
    ))),
    any_head_literal = nrow(filter(mutate(., q = 1), (if_any)(
      v, function(z) z > ncol(pick(everything()))
    ))),
    any_pick = nrow(filter(pick(v), if_any(everything(), ~ .x > 1))),
    any_piped = pick(v) %>% filter(if_any(everything(), ~ .x > 1)) %>% nrow(),
    across_names = sum(pull(mutate(
      pick(v), q = 1, across(v, list(a = function(x) x + q), .names = "z")
    ), z)),
    across_names_bare = ncol(mutate(
      pick(v), across(v, function(x) x + 1, .names = "z")
    )),
    across_names_shared = ncol(mutate(
      pick(v), across(v, list(a = ~ .x + 1, b = abs), .names = "z")
    ))
  )
  for (name in names(exprs)) {
    expected <- group_dot_native(exprs[[name]], envs$unbound)
    for (env in names(envs)) {
      expect_identical(
        group_dot_value(exprs[[name]], envs[[env]]), expected,
        label = paste(name, env)
      )
    }
  }
})

test_that("a nested verb in a forwarded argument matches dtplyr (#2157)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  env <- group_dot_env()
  forwarded <- rlang::new_quosure(quote(across(
    v, function(x, k, n) n, k = g, n = nrow(filter(as.data.frame(.), v > 1))
  )), env)
  out <- dplyr::collect(
    summarize_with_margins(env$input, !!forwarded, .by = g)
  )
  native <- dplyr::collect(dplyr::summarise(env$input, !!forwarded, .by = g))
  expect_identical(out$v[order(out$g)], native$v[order(native$g)])
})

test_that("a nested verb over `.` reads the caller's variables (#2157)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  env <- group_dot_env()
  count_above <- function(step, k) {
    summarize_with_margins(step, w = nrow(dplyr::filter(., v > k)), .by = g)
  }
  native <- function(step, k) {
    dplyr::summarise(step, w = nrow(dplyr::filter(., v > k)), .by = g)
  }
  for (k in 1:3) {
    expect_identical(
      dplyr::collect(count_above(env$input, k)),
      dplyr::collect(native(env$input, k)),
      label = k
    )
  }
})

test_that("a verb a translated verb owns is translated too (#2157)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  step <- group_dot_env(limit = 9)$input
  env <- rlang::env(
    parent.env(globalenv()), `%>%` = magrittr::`%>%`, input = step, limit = 1,
    frame = data.frame(v = c(0, 1, 5), aa = c(0, 9, 0))
  )
  exprs <- rlang::exprs(
    pick = nrow(filter(pick(v), v > nrow(filter(frame, v > limit)))),
    dot = nrow(filter(., v > nrow(filter(frame, v > limit)))),
    piped = pick(v) %>% filter(v > nrow(filter(frame, v > limit))) %>% nrow(),
    any = nrow(filter(pick(v), v > nrow(filter(
      frame, if_any(everything(), ~ .x > limit)
    ))))
  )
  for (name in names(exprs)) {
    expected <- group_dot_native(exprs[[name]], env)
    expect_identical(expected, c(1L, 1L))
    expect_identical(group_dot_value(exprs[[name]], env), expected,
                     label = name)
  }
})

test_that("a selection dtplyr leaves as written is not resolved (#2157)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  # The verb and its selection stay the caller's in each: two rows of `frame`
  # hold a value above 2, and no column of it is the step's.
  env <- group_dot_env(
    frame = data.frame(aa = c(3, 0, 0), bb = c(0, 0, 5)),
    glue = function(n, ...) n, str_glue = function(n, ...) n
  )
  exprs <- rlang::exprs(
    dollar = length(filter(frame, if_any(everything(), ~ .x > 2))$aa),
    dollar_parens = length(
      (filter(frame, if_any(everything(), ~ .x > 2))$aa)
    ),
    index = length(filter(frame, if_any(everything(), ~ .x > 2))[["aa"]]),
    distinct = n_distinct(pull(
      filter(frame, if_any(everything(), ~ .x > 2)), aa
    )),
    glue = glue(n = nrow(filter(frame, if_any(everything(), ~ .x > 2)))),
    str_glue = str_glue(
      n = nrow(filter(frame, if_any(everything(), ~ .x > 2)))
    ),
    head = (function(x) {
      nrow(filter(frame, if_any(everything(), ~ .x > 2)))
    })(1),
    head_object = (!!nrow)(filter(frame, if_any(everything(), ~ .x > 2))),
    default = sapply(
      1, function(x, m = nrow(filter(frame, if_any(everything(), ~ .x > 2)))) m
    ),
    cols = 1L + ncol(across(
      any_of(c("v", names(filter(frame, if_any(everything(), ~ .x > 2))))), abs
    )),
    names = 1L + ncol(across(
      v, abs, .names = names(filter(frame, if_any(everything(), ~ .x > 2)))[1]
    )),
    pick = 1L + ncol(pick(
      any_of(c("v", names(filter(frame, if_any(everything(), ~ .x > 2)))))
    ))
  )
  for (name in names(exprs)) {
    expr <- rlang::expr(
      sum(pull(mutate(pick(v), z = as.integer(!!exprs[[name]])), z))
    )
    expected <- group_dot_native(expr, env)
    expect_identical(expected, c(4L, 2L), label = name)
    expect_identical(group_dot_value(expr, env), expected, label = name)
  }
  literal <- quote(function(x) {
    nrow(filter(frame, if_any(everything(), ~ .x > 2)))
  })
  for (fns in list(literal, rlang::expr(list(!!literal)))) {
    expr <- rlang::expr(sum(unlist(summarise(pick(v), across(v, !!fns)))))
    expected <- group_dot_native(expr, env)
    expect_identical(expected, c(2L, 2L))
    expect_identical(group_dot_value(expr, env), expected)
  }
  # `bb` is no column of the step.
  env$both <- data.frame(v = c(3, 0, 0), bb = c(0, 0, 5))
  bodies <- rlang::exprs(
    any = nrow(filter(
      both, if_any(v, ~ if_any(everything(), function(z) z > 2))
    )),
    all = 1L + nrow(filter(
      both, if_all(v, ~ if_all(everything(), function(z) z < 3))
    )),
    listed = nrow(filter(both, if_any(
      v, list(~ if_any(everything(), function(z) z > 2))
    ))),
    across = ncol(transmute(both, across(v, ~ across(everything(), abs)))),
    head_helper = nrow(filter(
      both, (if_any)(everything(), function(z) z > 2)
    )),
    # dtplyr resolves these two on the step.
    parens = 1L + nrow(filter(
      both, if_any(v, ~ (if_any(everything(), function(z) z > 2)))
    )),
    elsewhere = 1L + nrow(filter(both, do.call(
      rlang::as_function(~ if_any(everything(), function(z) z > 2)), list(1)
    )))
  )
  for (name in names(bodies)) {
    expr <- rlang::expr(
      sum(pull(mutate(pick(v), z = as.integer(!!bodies[[name]])), z))
    )
    expected <- group_dot_native(expr, env)
    expect_identical(expected, c(4L, 2L), label = name)
    expect_identical(group_dot_value(expr, env), expected, label = name)
  }
  # `q` is no column of the step.
  selections <- rlang::exprs(
    head = (function(x) ncol(pick(everything())))(1),
    dollar = length(list(z = pick(everything()))$z),
    lambda = ncol(transmute(pick(v), across(v, ~ pick(everything())))),
    head_helper = ncol((pick)(everything()))
  )
  for (name in names(selections)) {
    expr <- rlang::expr(
      sum(pull(mutate(pick(v), q = 1L, z = !!selections[[name]]), z))
    )
    expected <- group_dot_native(expr, env)
    expect_identical(expected, c(4L, 2L), label = name)
    expect_identical(group_dot_value(expr, env), expected, label = name)
  }
  # dtplyr translates a lambda, any other `list()` and a function it knows.
  translated <- rlang::exprs(
    lambda = sum(unlist(summarise(
      pick(v), across(v, ~ ncol(pick(everything())))
    ))),
    listed = sum(unlist(summarise(
      pick(v), across(v, list(z = ~ ncol(pick(everything()))))
    ))),
    list = pull(summarise(
      pick(v), z = unlist(list(ncol(pick(everything()))))
    ), z)
  )
  for (name in names(translated)) {
    expected <- group_dot_native(translated[[name]], env)
    expect_identical(expected, c(1L, 1L), label = name)
    expect_identical(group_dot_value(translated[[name]], env), expected,
                     label = name)
  }
  for (known in list(min, max, mean, sum, prod)) {
    expr <- rlang::expr(pull(summarise(
      pick(v), z = (!!known)(ncol(pick(everything())))
    ), z))
    expected <- group_dot_native(expr, env)
    expect_equal(expected, c(1, 1))
    expect_identical(group_dot_value(expr, env), expected)
  }
})

test_that("a helper spelled with `:::` is resolved in the summary itself", {
  skip_if_suggest_absent("dtplyr")
  # Native dtplyr fails here.
  expr <- str2lang("sum(dplyr:::if_any(v, ~ .x > 1))")
  expect_identical(group_dot_value(expr, group_dot_env()), c(1L, 1L))
})

test_that("a verb over `pick()` left as written keeps its selections (#2157)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  env <- group_dot_env()
  # `pick()` fails in these positions, so the verb reads `other`, whose `aa` is
  # no column of the step and holds the second value below 3.
  verb <- quote(filter(
    tryCatch(pick(v), error = function(e) other),
    if_any(everything(), ~ .x < 3)
  ))
  literal <- rlang::expr(function(z) nrow(!!verb))
  exprs <- rlang::exprs(
    head = (!!literal)(1),
    dollar = length((!!verb)$aa),
    distinct = n_distinct(pull(!!verb, aa))
  )
  for (name in names(exprs)) {
    expected <- group_dot_native(exprs[[name]], env)
    expect_identical(expected, c(2L, 2L), label = name)
    expect_identical(group_dot_value(exprs[[name]], env), expected,
                     label = name)
  }
  for (fns in list(literal, rlang::expr(list(v = !!literal)))) {
    dots <- rlang::new_quosure(rlang::expr(across(v, !!fns)), env)
    native <- dplyr::collect(dplyr::summarise(env$input, !!dots, .by = g))
    expect_identical(native[[2L]], c(2L, 2L))
    out <- dplyr::collect(
      summarize_with_margins(env$input, !!dots, .by = g)
    )
    expect_identical(out[[2L]], native[[2L]])
  }
})

test_that("a `.` that something in the summary binds keeps its value (#2157)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  # dtplyr writes the caller's `z` over the column of a verb it translates.
  env <- group_dot_env(z = 0)
  above <- nrow(dplyr::filter(env$other, v > 1))
  exprs <- rlang::exprs(
    formal = sum(vapply(list(other), function(.) nrow(filter(., v > 1)), 1L)),
    formal_parens = sum(vapply(
      list(other), (function(.) nrow(filter(., v > 1))), 1L
    )),
    lambda = sum(vapply(
      list(other), rlang::as_function(~ nrow(filter(., v > 1))), 1L
    )),
    right = other %>% {
      nrow(filter(., v > 1))
    },
    right_named = `%>%`(rhs = {
      nrow(filter(., v > 1))
    }, lhs = other),
    exposed = other %$% nrow(filter(., v > 1)),
    qualified = magrittr::`%$%`(other, nrow(filter(., v > 1))),
    in_input = nrow(filter(other %>% data.frame(z = .$v), v > 1)),
    led = nrow((. %>% filter(v > 1))(other)),
    led_later = nrow((. %>% head(9) %>% filter(v > 1))(other)),
    led_exposed = nrow((. %$% data.frame(v = v) %>% filter(v > 1))(other)),
    model = nrow(filter(model.frame(v ~ ., data = other), v > 1)),
    model_parens = nrow(filter(model.frame((v ~ .), data = other), v > 1)),
    model_left = nrow(filter(aggregate(. ~ v, data = other, FUN = sum), v > 1)),
    assigned = nrow(filter({
      . <- other
      .
    }, v > 1)),
    assigned_equals = nrow(filter({
      . = other
      head(., 9)
    }, v > 1)),
    assigned_locally = nrow(filter(local({
      . <- other
      .[.$v > 1, ]
    }), v > 1)),
    assigned_in_function = nrow(filter(do.call(function() {
      . <- other
      .[.$v > 1, ]
    }, list()), v > 1)),
    assigned_by_name = nrow(filter(local({
      assign(".", other)
      .[.$v > 1, ]
    }), v > 1)),
    assigned_by_formal = nrow(filter(local({
      assign(value = other, x = ".")
      .[.$v > 1, ]
    }), v > 1)),
    assigned_parens = nrow(filter(local({
      (. <- other)
      .[.$v > 1, ]
    }), v > 1)),
    assigned_by_string = nrow(filter(local({
      "." <- other
      .[.$v > 1, ]
    }), v > 1)),
    assigned_by_head = nrow(filter(local({
      (assign)(("."), other)
      .[.$v > 1, ]
    }), v > 1)),
    assigned_late = nrow(filter(local({
      delayedAssign(".", other)
      .[.$v > 1, ]
    }), v > 1)),
    looped = nrow(filter({
      for (. in list(other)) z <- .
      z
    }, v > 1)),
    written = pick(v) %>% filter(., v > 1) %>% nrow()
  )
  for (name in names(exprs)) {
    expect_identical(
      group_dot_value(exprs[[name]], env),
      if (name == "written") c(1L, 1L) else c(above, above),
      label = name
    )
  }
  # Below the seam: a call would need a package that exports another `%$%`.
  expect_false(is_magrittr_pipe(str2lang("pkg::`%$%`(other, v)")))
  # The column, in a lambda.
  lambda <- rlang::new_quosure(
    quote(across(v, ~ nrow(filter(data.frame(z = .), z > 1)))), env
  )
  out <- dplyr::collect(
    summarize_with_margins(env$input, !!lambda, .by = g)
  )
  expect_identical(out$v[order(out$g)], c(1L, 1L))
  literals <- rlang::exprs(
    across = sum(unlist(across(v, function(x) {
      nrow(filter(., if_any(everything(), ~ .x > 1)))
    }))),
    any = sum(if_any(v, function(x) {
      nrow(filter(., if_any(everything(), ~ .x > 1)))
    })),
    all = sum(if_all(v, function(x) {
      nrow(filter(., if_any(everything(), ~ .x > 1)))
    })),
    dollar = length(filter(., if_any(everything(), ~ .x > 1))$z),
    index = length(filter(., if_any(everything(), ~ .x > 1))[["z"]]),
    distinct = n_distinct(pull(filter(., if_any(everything(), ~ .x > 1)), z)),
    head = (function(x) {
      nrow(filter(., if_any(everything(), ~ .x > 1)))
    })(1),
    head_object = (!!nrow)(filter(., if_any(everything(), ~ .x > 1))),
    default = sapply(
      1, function(x, m = nrow(filter(., if_any(everything(), ~ .x > 1)))) m
    ),
    names = 1L + length(across(
      v, sum, .names = names(filter(., if_any(everything(), ~ .x > 1)))[2]
    )),
    cols = 1L + length(across(
      all_of(names(filter(., if_any(everything(), ~ .x > 1)))[1]), sum
    )),
    renamed = nrow(filter({
      names(.) <- c("a", "b")
      .
    }, a > 1 | b > 1)),
    renamed_by_pipe = nrow(filter({
      names(.) %<>% rev()
      .
    }, v > 1 | z > 1)),
    assigned_above = nrow(filter({
      f <- function() . <<- data.frame(a = c(2, 2))
      f()
      .
    }, a > 1)),
    indexed = 1L + nrow(filter({
      .[1, "v"] <- 0
      .
    }, v > 1 | z > 1))
  )
  for (name in names(literals)) {
    # Fresh for each, since one of them assigns to it.
    env <- group_dot_env(. = data.frame(v = c(9, 0, 0), z = c(0, 9, 0)))
    expect_identical(
      group_dot_value(literals[[name]], env), c(2L, 2L), label = name
    )
  }
})
# nolint end

test_that("a `.` that dtplyr leaves as written keeps the shield (#2157)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  # dtplyr writes no `.SD` for an operand of `$` or `[[`.
  env <- group_dot_env(. = list(d = data.frame(aa = 1:3)), aa = 0)
  for (expr in expression(
    nrow(filter(.$d, aa > 1)), nrow(filter(.[["d"]], aa > 1))
  )) {
    expect_identical(group_dot_value(expr, env), c(2L, 2L))
  }
  expect_identical(
    group_dot_value(
      quote(nrow(filter(data.frame(z = n_distinct(.$d)), z == 3))), env
    ),
    c(1L, 1L)
  )
  expect_identical(
    group_dot_value(quote(nrow(filter({
      .$d <- 1
      .
    }, v > 1))), env),
    c(1L, 1L)
  )
  # An argument the verb owns is not its input.
  expect_identical(
    group_dot_value(quote(nrow(filter(data.frame(. = 1:3), . > 1))), env),
    c(2L, 2L)
  )
})

test_that("a Grouping helper in a verb over `.` follows its owner (#2157)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  input <- dtplyr::lazy_dt(data.frame(g = c("a", "a", "b"), v = c(1, 2, 4)))
  out <- dplyr::collect(summarize_with_margins(
    input, w = nrow(dplyr::filter(head(., 1 + grouping_bit(g)), v > 0)),
    .grouping = rollup(g), .sort = "last"
  ))
  expect_identical(out$w, c(1L, 1L, 2L))
  expect_error(
    dplyr::collect(summarize_with_margins(
      input, w = nrow(dplyr::filter(., v > grouping_bit(g))),
      .grouping = rollup(g)
    )),
    "can only be used inside `summarize_with_margins()`", fixed = TRUE
  )
})

test_that("Grouping helpers inside filter_out() are refused as in filter()", {
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- nested_verb_frame()
  for (helper in list(quote(grouping_bit(g)), quote(grouping_id(g)))) {
    for (verb in c("filter", "filter_out")) {
      expr <- rlang::call2(
        "nrow",
        rlang::call2(rlang::call2("::", quote(dplyr), rlang::sym(verb)),
                     quote(nested_g), rlang::call2("==", helper, 0L))
      )
      expect_error(
        summarize_with_margins(input, n = !!expr, .grouping = rollup(g)),
        "can only be used inside `summarize_with_margins()`",
        fixed = TRUE
      )
    }
  }
})

test_that("superseded and tidyr verbs own their selections (#1819)", {
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- nested_verb_frame()
  expect_nested_verb_value(input, rlang::quo(nrow(dplyr::top_n(
    nested_g, 1, dplyr::if_any(dplyr::everything(), ~ .x == "x")
  ))), 1L)
  expect_nested_verb_value(input, rlang::quo(nrow(dplyr::top_frac(
    nested_g, 0.34, dplyr::if_any(dplyr::everything(), ~ .x == "x")
  ))), 1L)
  expect_nested_verb_value(input, rlang::quo(ncol(dplyr::group_nest(
    nested_g, dplyr::across(dplyr::everything())
  ))), 3L)
  expect_nested_verb_value(input, rlang::quo(nrow(tidyr::uncount(
    nested_g,
    as.integer(dplyr::if_any(dplyr::everything(), ~ .x == "x"))
  ))), 1L)
  expect_nested_verb_value(input, rlang::quo(dplyr::sample_n(
    nested_g, 1,
    weight = as.numeric(dplyr::if_any(dplyr::everything(), ~ .x == "x"))
  )$aa), 1L)
  expect_nested_verb_value(input, rlang::quo(dplyr::sample_frac(
    nested_g, 0.34,
    weight = as.numeric(dplyr::if_any(dplyr::everything(), ~ .x == "x"))
  )$aa), 1L)
})

# Each verb opens a mask of its own, so its `cur_group_id()` describes that
# mask's one group rather than the Margin summary's branches.
test_that("cur_group_id() inside a verb's own mask is dplyr's (#1819)", {
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- nested_verb_frame()
  expect_nested_verb_value(input, rlang::quo(nrow(dplyr::top_n(
    nested_g, 1, -dplyr::cur_group_id()
  ))), 3L)
  expect_nested_verb_value(input, rlang::quo(nrow(tidyr::uncount(
    nested_g, dplyr::cur_group_id() * 2L
  ))), 6L)
  expect_nested_verb_value(input, rlang::quo(ncol(dplyr::group_nest(
    nested_g, k = dplyr::cur_group_id()
  ))), 2L)
  expect_nested_verb_value(input, rlang::quo(dplyr::mutate_at(
    nested_g, "aa", ~ . + dplyr::cur_group_id()
  )$aa[[1L]]), 2L)
  expect_nested_verb_value(input, rlang::quo(dplyr::summarise_all(
    nested_g, ~ dplyr::cur_group_id()
  )$aa), 1L)
  expect_nested_verb_value(input, rlang::quo(nrow(dplyr::filter_at(
    nested_g, "aa", dplyr::all_vars(. > dplyr::cur_group_id())
  ))), 2L)
})

test_that("cur_group_id() inside prepare helpers and unnest is dplyr's", {
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- nested_verb_frame()
  nl <- tibble::tibble(g = c("x", "y"), l = list(1:2, 3L))
  expect_nested_verb_value(input, rlang::quo(sum(dplyr::group_by_prepare(
    nested_g, k = dplyr::cur_group_id()
  )$data$k)), 3L)
  expect_nested_verb_value(input, rlang::quo(sum(dplyr::distinct_prepare(
    nested_g, vars = rlang::quos(k = dplyr::cur_group_id()),
    caller_env = globalenv()
  )$data$k)), 3L)
  expect_nested_verb_value(input, rlang::quo(sum(tidyr::unnest_legacy(
    nested_g, k = dplyr::cur_group_id()
  )$k)), 3L)
  # `unnest()` warns that its dots belong to the old interface.
  suppressWarnings(expect_nested_verb_value(input, rlang::quo(sum(
    tidyr::unnest(nl, l, k = dplyr::cur_group_id())$k
  )), 3L))
})

# Each of these passes its caller's arguments to a dplyr verb of its own
# input, so a selection there reads the nested frame. The magrittr spelling is
# what the registry is asked to recognise.
# nolint start: pipe_consistency_linter.
test_that("prepare helpers and unnest verbs own their selections (#1965)", {
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- nested_verb_frame()
  nl <- tibble::tibble(g = c("x", "y"), l = list(1:2, 3L))
  group_by_prepare <- dplyr::group_by_prepare
  expect_nested_verb_value(input, rlang::quo(sum(group_by_prepare(
    nested_g, k = dplyr::if_any(dplyr::everything(), ~ .x == "x")
  )$data$k)), 1L)
  expect_nested_verb_value(input, rlang::quo(sum((
    nested_g %>% dplyr::group_by_prepare(
      k = dplyr::if_any(dplyr::everything(), ~ .x == "x")
    )
  )$data$k)), 1L)
  expect_nested_verb_value(input, rlang::quo(sum(dplyr::distinct_prepare(
    nested_g,
    vars = rlang::quos(k = dplyr::if_any(dplyr::everything(), ~ .x == "x")),
    caller_env = globalenv()
  )$data$k)), 1L)
  expect_nested_verb_value(input, rlang::quo(sum((
    nested_g %>% dplyr::distinct_prepare(
      vars = rlang::quos(
        k = dplyr::if_any(dplyr::everything(), ~ .x == "x")
      ),
      caller_env = globalenv()
    )
  )$data$k)), 1L)
  expect_nested_verb_value(input, rlang::quo(sum(tidyr::unnest_legacy(
    nested_g,
    k = as.integer(dplyr::if_any(dplyr::everything(), ~ .x == "x"))
  )$k)), 1L)
  expect_nested_verb_value(input, rlang::quo(sum((
    nested_g %>% tidyr::unnest_legacy(
      k = as.integer(dplyr::if_any(dplyr::everything(), ~ .x == "x"))
    )
  )$k)), 1L)
  # `unnest()` warns that its dots belong to the old interface.
  suppressWarnings({
    expect_nested_verb_value(input, rlang::quo(sum(tidyr::unnest(
      nl, l,
      k = as.integer(dplyr::if_any(
        tidyselect::where(is.character), ~ .x == "x"
      ))
    )$k)), 2L)
    expect_nested_verb_value(input, rlang::quo(sum((nl %>% tidyr::unnest(
      l,
      k = as.integer(dplyr::if_any(
        tidyselect::where(is.character), ~ .x == "x"
      ))
    ))$k)), 2L)
  })
})
# nolint end

# dplyr expands this `pick()` against the outer group, so there is no native
# value to agree with; the registered verbs read their own frame.
test_that("a nested unnest_legacy() owns pick() and grouping_id()", {
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- nested_verb_frame()
  actual <- summarize_with_margins(
    input,
    n = sum(tidyr::unnest_legacy(
      nested_g, k = nrow(dplyr::pick(dplyr::everything()))
    )$k),
    .grouping = rollup(g)
  )
  expect_identical(actual$n, c(9L, 9L, 9L))
  expect_error(
    summarize_with_margins(
      input,
      n = sum(tidyr::unnest_legacy(nested_g, k = grouping_id())$k),
      .grouping = rollup(g)
    ),
    "can only be used inside `summarize_with_margins()`",
    fixed = TRUE
  )
})

test_that("a share source may read a nested frame's own column (#1819)", {
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_t <- tibble::tibble(total = c(1, 5, 3))
  for (source in list(
    rlang::quo(sum(dplyr::filter(nested_t, total > 2)$total)),
    rlang::quo(sum(dplyr::top_n(nested_t, 2, total)$total))
  )) {
    actual <- summarize_with_margins(
      input, total = sum(v), x = !!source, p = share_of_total(x),
      .grouping = rollup(g)
    )
    expect_identical(actual$x, c(8, 8, 8))
    expect_identical(actual$p, c(1, 1, 1))
  }
})

test_that("a share source may unnest a nested column named as an alias", {
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nt <- tibble::tibble(k = c("x", "y"), total = list(1:2, 3L))
  actual <- summarize_with_margins(
    input, total = sum(v), x = nrow(tidyr::unnest(nt, cols = total)),
    p = share_of_total(x), .grouping = rollup(g)
  )
  expect_identical(actual$x, c(3L, 3L, 3L))
  expect_identical(actual$p, c(1, 1, 1))
})

# A registered bare name with an argument beyond its input is read as that verb,
# so the argument is R code; writing the whole call in `sql()` keeps it SQL.
test_that("a bare DuckDB unnest() with an option is read as tidyr's", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(
    con, data.frame(g = c("a", "a", "b"), v = c(1, 2, 4)), "facts"
  )
  expect_error(summarize_with_margins(
    source,
    n = sum(v) + unnest(
      list_value(list_value(10, 20)), dbplyr::sql("recursive := true")
    ),
    .grouping = rollup(g)
  ))
  actual <- dplyr::collect(summarize_with_margins(
    source,
    n = sum(v) + dbplyr::sql("unnest([[10, 20]], recursive := true)"),
    .grouping = rollup(g)
  ))
  expect_equal(sort(actual$n), c(13, 14, 17, 23, 24, 27))
})

# `with_groups()` takes the verb as a value, so which mask owns its arguments
# depends on that value (#1652); its lambda form is the supported spelling.
test_that("with_groups() keeps ordinary traversal (#1819)", {
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- nested_verb_frame()
  expect_null(independent_mask_input(quote(dplyr::with_groups(
    nested_g, g, dplyr::mutate, k = 1
  ))))
  expect_nested_verb_value(input, rlang::quo(dplyr::with_groups(
    nested_g, g, function(data) dplyr::mutate(data, k = dplyr::cur_group_id())
  )$k[[3L]]), 3L)
})

# The written set of verbs that evaluate caller arguments against their own
# input at the required dplyr version; see `mask_exclusions()` for what is left
# out and why.
test_that("the nested-verb registry names every data-mask verb (#1819)", {
  scoped <- c(
    "mutate", "transmute", "summarise", "summarize", "filter", "arrange",
    "group_by", "distinct", "select", "rename"
  )
  dplyr_verbs <- c(
    "add_count", "add_tally", "arrange", "count", "distinct", "do", "filter",
    "filter_out", "group_by", "group_nest", "group_split", "mutate",
    "nest_by", "pull", "reframe", "relocate", "rename", "rename_with",
    "distinct_prepare", "group_by_prepare", "rowwise", "sample_frac",
    "sample_n", "select", "slice", "slice_head",
    "slice_max", "slice_min", "slice_sample", "slice_tail", "summarise",
    "summarize", "tally", "top_frac", "top_n", "transmute", "ungroup",
    paste0(rep(scoped, each = 3L), c("_all", "_at", "_if"))
  )
  expect_setequal(static_spelling_names("dplyr_mask"), dplyr_verbs)
  tidyr_verbs <- c("uncount", "unnest", "unnest_legacy")
  expect_setequal(static_spelling_names("tidyr_mask"), tidyr_verbs)
  expect_true(all(dplyr_verbs %in% getNamespaceExports("dplyr")))
  expect_true(all(tidyr_verbs %in% getNamespaceExports("tidyr")))
  inputs <- c(
    static_spelling_rule("dplyr_mask")$inputs,
    static_spelling_rule("tidyr_mask")$inputs
  )
  owners <- c(
    rlang::set_names(rep("dplyr", length(dplyr_verbs)), dplyr_verbs),
    rlang::set_names(rep("tidyr", length(tidyr_verbs)), tidyr_verbs)
  )
  for (verb in names(inputs)) {
    formals <- names(formals(getExportedValue(owners[[verb]], verb)))
    expect_identical(formals[[1L]], inputs[[verb]], label = verb)
  }
})

# The text of each part of a help topic carrying `tag`.
rd_section <- function(rd, tag) {
  parts <- Filter(function(part) identical(attr(part, "Rd_tag"), tag), rd)
  vapply(parts, function(part) paste(unlist(part), collapse = ""),
         character(1))
}

# The written set above is this package's reading. dplyr's help pages mark an
# argument evaluated against the verb's own input as `<data-masking>` or
# `<tidy-select>`, so a verb the installed dplyr adds shows there first.
test_that("each export dplyr documents as masking is registered (#1819)", {
  exports <- getNamespaceExports("dplyr")
  documented <- unlist(lapply(tools::Rd_db("dplyr"), function(rd) {
    arguments <- paste(rd_section(rd, "\\arguments"), collapse = "")
    if (!grepl("<data-masking>|<tidy-select>", arguments)) return(NULL)
    usage <- paste(rd_section(rd, "\\usage"), collapse = "")
    Filter(function(alias) {
      grepl(paste0("(^|[^A-Za-z0-9_.])", alias, "[(]"), usage)
    }, intersect(rd_section(rd, "\\alias"), exports))
  }), use.names = FALSE)
  # The Contextual selections and the scoped verbs' helpers capture an
  # expression for a verb and own no input; `with_groups()` takes its verb as
  # a value (#1652).
  helpers <- c(
    static_spelling_names("selection"),
    "all_vars", "any_vars", "funs", "vars", "with_groups"
  )
  expect_true(all(helpers %in% documented))
  expect_setequal(
    setdiff(documented, helpers),
    intersect(static_spelling_names("dplyr_mask"), documented)
  )
})

# `tidyr_mask` holds the tidyr verbs that hand a dplyr data-mask verb a
# data-masking argument their caller wrote (ADR 0019). A tidyr function calling
# one is such a verb's or is listed here with why not.
test_that("each tidyr function calling a dplyr mask is classified (#1965)", {
  ns <- asNamespace("tidyr")
  masks <- static_spelling_names("dplyr_mask")
  calls_a_mask <- function(binding) {
    found <- FALSE
    visit_calls(body(get(binding, envir = ns)), function(expr) {
      head <- expr[[1L]]
      if (is.call(head) && identical(head[[1L]], quote(`::`)) &&
            identical(head[[2L]], quote(dplyr)) &&
            as.character(head[[3L]]) %in% masks) {
        found <<- TRUE
      }
    })
    found
  }
  callers <- Filter(calls_a_mask, namespace_functions(ns))
  verb_of <- function(binding) {
    for (verb in static_spelling_names("tidyr_mask")) {
      if (binding == verb || startsWith(binding, paste0(verb, "."))) {
        return(verb)
      }
    }
    NA_character_
  }
  verbs <- vapply(callers, verb_of, character(1))
  excluded <- c(
    nest_legacy.tbl_df = "passes only expressions tidyr builds",
    fill.data.frame = "its one caller argument, `.by`, is tidy-select",
    expand.grouped_df = "grouped input only; refused (ADR 0019, #1967)",
    complete.grouped_df = "grouped input only; refused (ADR 0019, #1967)"
  )
  expect_setequal(callers[is.na(verbs)], names(excluded))
  # A walk that stopped seeing calls would pass with nothing to classify, and
  # a `dplyr::` head is all it reads.
  expect_setequal(verbs[!is.na(verbs)], static_spelling_names("tidyr_mask"))
  imported <- getNamespaceImports(ns)
  imported <- unlist(imported[names(imported) == "dplyr"], use.names = FALSE)
  # A whole-namespace `import(dplyr)` is recorded as `TRUE`, not as names.
  expect_type(imported, "character")
  expect_gt(length(imported), 0L)
  expect_length(intersect(imported, masks), 0L)
})

# Fails naming `names`, where there are any.
expect_no_names <- function(names, problem) {
  expect(length(names) == 0L, paste0(problem, ": ", toString(names)))
}

# The functions `package` defines and exports whose first formal is a table
# argument's name. A re-export's environment is another namespace.
table_functions <- function(package) {
  ns <- asNamespace(package)
  Filter(function(name) {
    fn <- getExportedValue(package, name)
    identical(environment(fn), ns) &&
      any(names(formals(fn))[1L] %in% c(".data", ".tbl", "data", "x", "tbl"))
  }, getNamespaceExports(package))
}

# Why each of those is in no mask registry: each class states the reason for
# the names under it. A name no longer exported may stay.
mask_exclusions <- function() {
  list(
    dplyr = list(
      "owns no mask: vector function" = c(
        "between", "cumall", "cumany", "cume_dist", "cummean", "dense_rank",
        "desc", "first", "lag", "last", "lead", "min_rank", "na_if", "near",
        "nth", "ntile", "percent_rank", "recode_values", "replace_values",
        "replace_when", "row_number"
      ),
      "owns no mask: two-table verb" = c(
        "anti_join", "auto_copy", "cross_join", "full_join", "inner_join",
        "left_join", "nest_join", "right_join", "rows_append", "rows_delete",
        "rows_insert", "rows_patch", "rows_update", "rows_upsert",
        "same_src", "semi_join", "symdiff", "union_all"
      ),
      # The dots of `group_indices()` and `group_keys()` are defunct.
      "owns no mask: table verb with no caller-written masked argument" = c(
        "collapse", "collect", "compute", "explain", "group_indices",
        "group_keys", "group_trim", "show_query"
      ),
      "owns no mask: accessor, constructor, validator or extension generic" = c(
        "db_desc", "dim_desc", "dplyr_col_modify", "dplyr_reconstruct",
        "dplyr_row_slice", "group_by_drop_default", "group_data",
        "group_rows", "group_size", "group_vars", "grouped_df", "groups",
        "is.grouped_df", "is.src", "is.tbl", "is_grouped_df", "n_groups",
        "new_grouped_df", "new_rowwise_df", "src_tbls", "tbl_nongroup_vars",
        "tbl_ptype", "tbl_vars", "validate_grouped_df", "validate_rowwise_df"
      ),
      "owns no mask: defunct" = c(
        "add_count_", "add_tally_", "arrange_", "as.tbl", "count_",
        "distinct_", "do_", "filter_", "group_by_", "group_indices_",
        "mutate_", "mutate_each", "mutate_each_", "rename_", "select_",
        "slice_", "src_local", "summarise_", "summarise_each",
        "summarise_each_", "summarize_", "summarize_each", "summarize_each_",
        "tally_", "tbl_df", "transmute_"
      ),
      "decided out: takes a function (#1652)" = c("group_map", "group_walk"),
      "decided out: takes a function (#1652); dots refused (#1984)" = c(
        "group_modify", "with_groups"
      )
    ),
    tidyr = list(
      "owns no mask: vector function" = c("extract_numeric", "full_seq"),
      "owns no mask: table verb with no caller-written masked argument" = c(
        "pivot_longer_spec", "replace_na"
      ),
      "owns no mask: deprecated variant taking strings or formulas" = c(
        "crossing_", "drop_na_", "extract_", "fill_", "gather_", "nesting_",
        "separate_", "separate_rows_", "spread_", "unite_"
      ),
      "decided out: masks nothing in dplyr (ADR 0019, #1844, #1965)" = c(
        "build_longer_spec", "build_wider_spec", "chop", "drop_na", "extract",
        "fill", "gather", "hoist", "nest", "nest_legacy", "pack",
        "pivot_longer", "pivot_wider", "pivot_wider_spec", "separate",
        "separate_longer_delim", "separate_longer_position", "separate_rows",
        "separate_wider_delim", "separate_wider_position",
        "separate_wider_regex", "spread", "unchop", "unite", "unnest_auto",
        "unnest_longer", "unnest_wider", "unpack"
      ),
      "decided out: class-dependent mask, refused (ADR 0019, #1967)" = c(
        "complete", "complete_", "expand", "expand_"
      )
    )
  )
}

test_that("each table function dplyr and tidyr export is classified (#1964)", {
  exclusions <- mask_exclusions()
  for (package in names(exclusions)) {
    registry <- paste0(package, "_mask")
    registered <- static_spelling_names(registry)
    excluded <- unlist(exclusions[[package]], use.names = FALSE)
    found <- table_functions(package)
    expect_no_names(
      setdiff(found, c(registered, excluded)),
      paste0("Neither in `", registry, "` nor excluded from it by class")
    )
    expect_no_names(
      c(intersect(registered, excluded), excluded[duplicated(excluded)]),
      paste0("Classified twice for `", registry, "`")
    )
    expect_no_names(
      setdiff(registered, found),
      paste0("In `", registry, "` but not enumerated")
    )
  }
})

# The families `selection` and `refused` are held against two readings of
# dplyr: the help topics documenting them, and the exports whose body calls
# one. `group_indices`, which only the second returns, is refused only with no
# written argument (#1968).
test_that("each dplyr selection and context function is classified (#1964)", {
  exports <- getNamespaceExports("dplyr")
  topics <- c("context", "across", "pick", "c_across", "deprec-context")
  by_topic <- unlist(lapply(tools::Rd_db("dplyr"), function(rd) {
    if (any(trimws(rd_section(rd, "\\name")) %in% topics)) {
      intersect(rd_section(rd, "\\alias"), exports)
    }
  }), use.names = FALSE)
  held <- c(
    static_spelling_names("selection"), static_spelling_names("refused")
  )
  by_body <- Filter(function(name) {
    fn <- getExportedValue("dplyr", name)
    found <- FALSE
    if (is.function(fn)) {
      visit_calls(body(fn), function(expr) {
        if (any(static_call_name(expr) %in% held)) found <<- TRUE
      })
    }
    found
  }, exports)
  expect_no_names(
    setdiff(c(
      "across", "if_any", "if_all", "pick", "c_across", "cur_group",
      "cur_group_id", "cur_group_rows", "cur_data", "cur_data_all"
    ), by_topic),
    "The help topics no longer return"
  )
  expect_no_names(
    setdiff(c("if_any", "if_all"), by_body),
    "The body walk no longer returns"
  )
  # What a summary may call freely, and why.
  free <- c(
    n = "counts the rows of the group a Grouping set forms",
    cur_column = "names the column `across()` is on, whatever the Grouping set"
  )
  classified <- c(held, names(free))
  found <- union(by_topic, by_body)
  expect_no_names(
    setdiff(found, classified),
    "Neither `selection`, `refused` nor free for a summary to call"
  )
  expect_no_names(classified[duplicated(classified)], "Classified twice")
  expect_no_names(setdiff(held, found), "Held but not enumerated")
  expect_true(
    "group_indices" %in% static_spelling_rule("refused")$argless_only
  )
})

# Both lists prove that a selection depends on column names alone, so a helper
# listed in either without that property gives a wrong proof.
test_that("each tidyselect helper is classified for name-only lists (#1964)", {
  helpers <- names(tidyselect::vars_select_helpers)
  lists <- list(
    selection_leaf_helpers = list(
      listed = selection_leaf_helpers(),
      own_branch = character(0),
      not_name_only = "where"
    ),
    static_name_selection_helpers = list(
      listed = static_name_selection_helpers(),
      # `is_static_name_selection()` reads it by a branch of its own.
      own_branch = "one_of",
      not_name_only = "where"
    )
  )
  for (list_name in names(lists)) {
    classes <- lists[[list_name]]
    classified <- unlist(classes, use.names = FALSE)
    expect_no_names(
      setdiff(helpers, classified),
      paste0(
        "Decide whether the result depends on column names alone before ",
        "classifying it for `", list_name, "()`"
      )
    )
    expect_no_names(
      classified[duplicated(classified)],
      paste0("Classified twice for `", list_name, "()`")
    )
    expect_no_names(
      setdiff(classes$listed, helpers),
      paste0("`", list_name, "()` lists no tidyselect helper called")
    )
  }
})

# The eager pipe's infix spelling is what the registry is asked to recognise.
# nolint start: pipe_consistency_linter.
test_that("a verb on the right of %!>% owns its arguments (#1827)", {
  `%!>%` <- magrittr::`%!>%`
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- nested_verb_frame()
  expect_nested_verb_value(input, rlang::quo(nrow(nested_g %!>% dplyr::filter(
    !dplyr::if_any(dplyr::everything(), ~ .x == "x")
  ))), 2L)
  expect_nested_verb_value(input, rlang::quo(ncol(magrittr::`%!>%`(
    nested_g,
    dplyr::mutate(dplyr::across(
      dplyr::everything(), ~ .x, .names = "{.col}_c"
    ))
  ))), 4L)
  expect_nested_verb_value(input, rlang::quo(nrow(
    nested_g %!>% summarize_with_margins(k = dplyr::n(), .grouping = NULL)
  )), 1L)
  for (pipe in c("%>%", "%!>%")) {
    expr <- rlang::call2(
      "nrow",
      rlang::call2(
        pipe, quote(nested_g), quote(dplyr::filter(grouping_bit(g) == 0L))
      )
    )
    expect_error(
      summarize_with_margins(input, n = !!expr, .grouping = rollup(g)),
      "can only be used inside `summarize_with_margins()`",
      fixed = TRUE
    )
  }
})
# nolint end

# `%$%` exposes its left side as an environment rather than inserting it as
# the first argument, so it supplies no input and is not a data pipe. Its
# infix spelling is what the registry is asked to leave unrecognised.
# nolint start: pipe_consistency_linter.
test_that("%$% keeps ordinary traversal (#1827)", {
  `%$%` <- magrittr::`%$%`
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- nested_verb_frame()
  expect_nested_verb_value(input, rlang::quo(nested_g %$% sum(aa)), 6L)
  expect_identical(
    independent_mask_call_parts(quote(nested_g %$% dplyr::filter(aa > 1L))),
    c(FALSE, FALSE)
  )
})
# nolint end

# magrittr fixes the tee pipe's name, and its infix spelling is what the
# registry is asked to recognise.
# nolint start: object_name_linter, pipe_consistency_linter.
test_that("a verb on the right of %T>% owns its arguments (#1826)", {
  `%T>%` <- magrittr::`%T>%`
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- nested_verb_frame()
  expect_nested_verb_value(input, rlang::quo(nrow(
    nested_g %T>% summarize_with_margins(k = dplyr::n(), .grouping = NULL)
  )), 3L)
  expect_error(
    summarize_with_margins(
      input,
      n = nrow(nested_g %T>% dplyr::filter(grouping_bit(g) == 0L)),
      .grouping = rollup(g)
    ),
    "can only be used inside `summarize_with_margins()`",
    fixed = TRUE
  )
})
# nolint end

# The assignment pipe's infix spelling, which assigns back to its left side, is
# what the registry is asked to recognise.
# nolint start: pipe_consistency_linter.
test_that("a verb on the right of %<>% owns its arguments (#1966)", {
  `%<>%` <- magrittr::`%<>%`
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- nested_verb_frame()
  filtered <- rlang::quo({
    ng <- nested_g
    ng %<>% dplyr::filter(
      !dplyr::if_any(dplyr::everything(), ~ .x == "x")
    )
    nrow(ng)
  })
  expect_nested_verb_value(input, filtered, 2L)
  expect_nested_verb_value(as.data.frame(input), filtered, 2L)
  prefix <- rlang::quo({
    ng <- nested_g
    magrittr::`%<>%`(ng, dplyr::filter(
      !dplyr::if_any(dplyr::everything(), ~ .x == "x")
    ))
    nrow(ng)
  })
  expect_nested_verb_value(input, prefix, 2L)
  expect_nested_verb_value(as.data.frame(input), prefix, 2L)
  replaced <- rlang::quo({
    ng <- nested_g
    ng %<>% dplyr::mutate(dplyr::across(dplyr::everything(), ~ 1))
    sum(ng == 1)
  })
  expect_nested_verb_value(input, replaced, 6L)
  expect_nested_verb_value(as.data.frame(input), replaced, 6L)
  expect_nested_verb_value(input, rlang::quo({
    ng <- nested_g
    ng %<>% summarize_with_margins(k = dplyr::n(), .grouping = NULL)
    sum(ng$k)
  }), 3L)
  expect_identical(
    summarize_with_margins(
      input,
      n = {
        p <- dplyr::pick(v)
        p %<>% dplyr::mutate(w = v * 2)
        sum(p$w)
      },
      .grouping = rollup(g),
      .sort = "last"
    )$n,
    c(6, 8, 14)
  )
  shared <- summarize_with_margins(
    input,
    s = sum(v),
    k = {
      ng <- nested_g
      ng %<>% dplyr::mutate(s = aa)
      sum(ng$s)
    },
    p = share_of_parent(s),
    .grouping = rollup(g),
    .sort = "last"
  )
  expect_identical(shared$k, c(6L, 6L, 6L))
  expect_identical(shared$p, c(3 / 7, 4 / 7, 1))
  expect_error(
    summarize_with_margins(
      input,
      n = {
        ng <- nested_g
        ng %<>% dplyr::filter(grouping_bit(g) == 0L)
        nrow(ng)
      },
      .grouping = rollup(g)
    ),
    "can only be used inside `summarize_with_margins()`",
    fixed = TRUE
  )
  expect_identical(
    independent_mask_call_parts(quote(ng %<>% dplyr::filter(x))),
    c(FALSE, TRUE)
  )
})
# nolint end

# A verb on a data pipe's right that writes `.` as an argument of its own gets
# no inserted input, so the argument R matches to its input formal is the
# summary's (#1989). `.preserve = .` is that `.`; the input's row count follows
# the Grouping set, so the summary has to rewrite `grouping_bit()` there.
dot_pipe_input <- function() {
  quote(nested_g[seq_len(1L + grouping_bit(g)), ])
}

# Where `nested_g` and magrittr's four data pipes are bound. The parent is the
# search path below the global environment, so dtplyr finds no global binding.
dot_pipe_env <- function() {
  rlang::env(
    parent.env(globalenv()),
    nested_g = tibble::tibble(g = c("x", "y", "z"), aa = c(1L, 1L, 2L)),
    `%>%` = magrittr::`%>%`,
    `%!>%` = magrittr::`%!>%`,
    `%T>%` = magrittr::`%T>%`,
    `%<>%` = magrittr::`%<>%`
  )
}

# The summary's `n` for `expr`, evaluated in `dot_pipe_env()`, under
# `.grouping`, `rollup(g)` by default, over a data frame or, with `lazy`, the
# same rows on dtplyr. dtplyr evaluates its translation in the environment
# `lazy_dt()` was called from rather than the quosure's.
dot_pipe_value <- function(expr, .grouping = NULL, lazy = FALSE) {
  input <- tibble::tibble(
    g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4)
  )
  env <- dot_pipe_env()
  if (lazy) input <- eval(rlang::expr(dtplyr::lazy_dt(!!input)), env)
  if (is.null(.grouping)) .grouping <- rollup(dplyr::all_of("g"))
  out <- summarize_with_margins(
    input, n = !!rlang::new_quosure(expr, env), .grouping = .grouping
  )
  as.data.frame(out)$n
}

# magrittr's own value of `shape(input, picked)` at each row of the summary
# `dot_pipe_value()` makes under `rollup(g)`: `input` the rows
# `dot_pipe_input()` selects there and `picked` the row count
# `nrow(dplyr::pick(v))` reads there.
dot_pipe_oracle <- function(shape) {
  unlist(Map(
    function(k, picked) {
      input <- do.call(substitute, list(
        quote(nested_g[seq_len(k), ]), list(k = k)
      ))
      eval(shape(input, picked), dot_pipe_env())
    },
    c(1L, 1L, 2L), c(2L, 1L, 3L)
  ))
}

dot_piped <- function(pipe, rhs) {
  rlang::call2("nrow", rlang::call2(pipe, quote(nested_g), rhs))
}

# magrittr fixes the pipes' names, and their infix spellings are what is under
# test.
# nolint start: pipe_consistency_linter.
test_that("a dot-pipe verb's written input belongs to the summary (#1989)", {
  input <- dot_pipe_input()
  rhs <- list(
    first = rlang::expr(dplyr::filter(!!input, .preserve = .)),
    named = rlang::expr(dplyr::filter(.preserve = ., .data = !!input)),
    partial = rlang::expr(dplyr::filter(.d = !!input, .preserve = .)),
    dot = quote(
      dplyr::filter(.[seq_len(1L + grouping_bit(g)), ], .preserve = .)
    )
  )
  for (pipe in c("%>%", "%!>%")) {
    for (case in names(rhs)) {
      expect_identical(
        dot_pipe_value(dot_piped(pipe, rhs[[case]])), c(1L, 1L, 2L),
        label = paste(pipe, case)
      )
    }
  }
  expect_identical(
    dot_pipe_value(dot_piped("%T>%", rhs$first)), c(3L, 3L, 3L)
  )
  expect_identical(
    dot_pipe_value(rlang::expr({
      x <- nested_g
      x %<>% dplyr::filter(!!input, .preserve = .)
      nrow(x)
    })),
    c(1L, 1L, 2L)
  )
})

test_that("a dot-pipe verb's input reads as the unpiped call's (#1989)", {
  input <- dot_pipe_input()
  unpiped <- dot_pipe_value(rlang::expr(
    nrow(dplyr::slice(!!input, dplyr::n(), .preserve = FALSE))
  ))
  id_input <- quote(nested_g[seq_len(1L + grouping_id(g, h)), ])
  id_unpiped <- dot_pipe_value(
    rlang::expr(nrow(dplyr::filter(!!id_input, .preserve = FALSE))),
    .grouping = rollup(g, h)
  )
  for (pipe in c("%>%", "%!>%")) {
    expect_identical(
      dot_pipe_value(dot_piped(
        pipe, rlang::expr(dplyr::slice(!!input, dplyr::n(), .preserve = .))
      )),
      unpiped
    )
    expect_identical(
      dot_pipe_value(
        dot_piped(pipe, rlang::expr(dplyr::filter(!!id_input, .preserve = .))),
        .grouping = rollup(g, h)
      ),
      id_unpiped
    )
  }
  chained <- list(
    rlang::expr(nested_g %>% dplyr::filter(!!input, .preserve = .) %>% nrow()),
    rlang::expr(
      nested_g %>%
        dplyr::mutate(k = 1L) %>%
        dplyr::filter(!!input, .preserve = .) %>%
        nrow()
    )
  )
  for (expr in chained) {
    expect_identical(dot_pipe_value(expr), c(1L, 1L, 2L))
  }
})

test_that("a dot-pipe verb's input refuses reserved spellings (#1989)", {
  reserved <- quote(nested_g[seq_len(dplyr::cur_group_id()), ])
  unpiped <- expect_error(
    dot_pipe_value(rlang::expr(
      nrow(dplyr::filter(!!reserved, .preserve = FALSE))
    )),
    class = "marginplyr_error"
  )
  rhs <- rlang::expr(dplyr::filter(!!reserved, .preserve = .))
  for (pipe in c("%>%", "%!>%", "%T>%")) {
    piped <- expect_error(
      dot_pipe_value(dot_piped(pipe, rhs)), class = "marginplyr_error"
    )
    expect_identical(conditionMessage(piped), conditionMessage(unpiped))
  }
  assigned <- expect_error(
    dot_pipe_value(rlang::expr({
      x <- nested_g
      x %<>% !!rhs
      nrow(x)
    })),
    class = "marginplyr_error"
  )
  expect_identical(conditionMessage(assigned), conditionMessage(unpiped))
})

# Where magrittr inserts the left side, or the verb's input is `.` itself, the
# verb keeps owning its other arguments.
test_that("a dot-pipe verb still owns its other arguments (#1989)", {
  for (pipe in c("%>%", "%!>%", "%T>%")) {
    expect_identical(
      dot_pipe_value(dot_piped(
        pipe, quote(dplyr::filter(nested_g, .preserve = .))
      )),
      c(3L, 3L, 3L)
    )
    expect_identical(
      dot_pipe_value(dot_piped(
        pipe, quote(dplyr::filter(aa == 1L, .preserve = identical(., nested_g)))
      )),
      if (identical(pipe, "%T>%")) c(3L, 3L, 3L) else c(2L, 2L, 2L)
    )
  }
  owned <- list(
    quote(dplyr::filter(., aa > grouping_bit(g))),
    quote(dplyr::filter(.data = ., aa > grouping_bit(g)))
  )
  for (rhs in owned) {
    for (pipe in c("%>%", "%!>%", "%T>%")) {
      expect_error(
        dot_pipe_value(dot_piped(pipe, rhs)),
        "can only be used inside `summarize_with_margins()`",
        fixed = TRUE
      )
    }
    expect_error(
      dot_pipe_value(rlang::expr({
        x <- nested_g
        x %<>% !!rhs
        nrow(x)
      })),
      "can only be used inside `summarize_with_margins()`",
      fixed = TRUE
    )
  }
  expect_identical(
    independent_mask_call_parts(
      quote(x %>% dplyr::filter(y, .preserve = .))
    ),
    c(FALSE, FALSE)
  )
  expect_identical(
    independent_mask_call_parts(
      quote(x %>% dplyr::filter(y, .preserve = identical(., x)))
    ),
    c(FALSE, TRUE)
  )
})

test_that("a dot-pipe verb reads on dtplyr as on a data frame (#1989)", {
  skip_if_suggest_absent("dtplyr")
  input <- dot_pipe_input()
  id_input <- quote(nested_g[seq_len(1L + grouping_id(g, h)), ])
  values <- list(
    first = list(
      rlang::expr(dplyr::filter(!!input, .preserve = .)), c(1L, 1L, 2L)
    ),
    named = list(
      rlang::expr(dplyr::filter(.preserve = ., .data = !!input)), c(1L, 1L, 2L)
    ),
    partial = list(
      rlang::expr(dplyr::filter(.d = !!input, .preserve = .)), c(1L, 1L, 2L)
    ),
    dot = list(
      quote(dplyr::filter(.[seq_len(1L + grouping_bit(g)), ], .preserve = .)),
      c(1L, 1L, 2L)
    ),
    slice = list(
      rlang::expr(dplyr::slice(!!input, dplyr::n(), .preserve = .)),
      dot_pipe_value(
        rlang::expr(nrow(dplyr::slice(!!input, dplyr::n(), .preserve = FALSE))),
        lazy = TRUE
      )
    ),
    whole = list(quote(dplyr::filter(nested_g, .preserve = .)), rep(3L, 3L)),
    nested_dot = list(
      quote(dplyr::filter(aa == 1L, .preserve = identical(., nested_g))),
      rep(2L, 3L)
    )
  )
  for (pipe in c("%>%", "%!>%")) {
    for (case in names(values)) {
      expect_identical(
        dot_pipe_value(dot_piped(pipe, values[[case]][[1L]]), lazy = TRUE),
        values[[case]][[2L]],
        label = paste(pipe, case)
      )
    }
    expect_identical(
      dot_pipe_value(
        dot_piped(pipe, rlang::expr(dplyr::filter(!!id_input, .preserve = .))),
        .grouping = rollup(g, h),
        lazy = TRUE
      ),
      dot_pipe_value(
        rlang::expr(nrow(dplyr::filter(!!id_input, .preserve = FALSE))),
        .grouping = rollup(g, h),
        lazy = TRUE
      )
    )
    for (rhs in list(
      quote(dplyr::filter(., aa > grouping_bit(g))),
      quote(dplyr::filter(.data = ., aa > grouping_bit(g)))
    )) {
      expect_error(
        dot_pipe_value(dot_piped(pipe, rhs), lazy = TRUE),
        "can only be used inside `summarize_with_margins()`",
        fixed = TRUE
      )
    }
  }
  expect_identical(
    dot_pipe_value(dot_piped("%T>%", values$first[[1L]]), lazy = TRUE),
    rep(3L, 3L)
  )
  chained <- list(
    assigned = rlang::expr({
      x <- nested_g
      x %<>% dplyr::filter(!!input, .preserve = .)
      nrow(x)
    }),
    led = rlang::expr(
      nested_g %>% dplyr::filter(!!input, .preserve = .) %>% nrow()
    ),
    after_verb = rlang::expr(
      nested_g %>%
        dplyr::mutate(k = 1L) %>%
        dplyr::filter(!!input, .preserve = .) %>%
        nrow()
    )
  )
  for (case in names(chained)) {
    expect_identical(
      dot_pipe_value(chained[[case]], lazy = TRUE), c(1L, 1L, 2L), label = case
    )
  }
  reserved <- quote(nested_g[seq_len(dplyr::cur_group_id()), ])
  unpiped <- expect_error(
    dot_pipe_value(
      rlang::expr(nrow(dplyr::filter(!!reserved, .preserve = FALSE))),
      lazy = TRUE
    ),
    class = "marginplyr_error"
  )
  piped <- expect_error(
    dot_pipe_value(
      dot_piped("%>%", rlang::expr(dplyr::filter(!!reserved, .preserve = .))),
      lazy = TRUE
    ),
    class = "marginplyr_error"
  )
  expect_identical(conditionMessage(piped), conditionMessage(unpiped))
})

test_that("a dot-pipe verb's own pick() reads as the unpiped call's (#1989)", {
  rhs <- quote(
    dplyr::filter(nested_g, aa < max(dplyr::pick(aa)$aa), .preserve = .)
  )
  unpiped <- dot_pipe_value(quote(nrow(
    dplyr::filter(nested_g, aa < max(dplyr::pick(aa)$aa), .preserve = FALSE)
  )))
  for (pipe in c("%>%", "%!>%")) {
    expect_identical(
      dot_pipe_value(dot_piped(pipe, rhs)), unpiped, label = pipe
    )
  }
  expect_identical(
    dot_pipe_value(dot_piped("%T>%", rhs)), c(3L, 3L, 3L)
  )
  expect_identical(
    dot_pipe_value(rlang::expr({
      x <- nested_g
      x %<>% !!rhs
      nrow(x)
    })),
    unpiped
  )
})

test_that("a `%<>%` chain holding a dot-pipe verb assigns its value (#1989)", {
  steps <- list(
    alone = function(rhs, pipe) rlang::expr(x %<>% !!rhs),
    after_verb = function(rhs, pipe) {
      rlang::call2(pipe, quote(x %<>% dplyr::mutate(k = 1L)), rhs)
    },
    after_two_verbs = function(rhs, pipe) {
      rlang::call2(
        pipe, quote(x %<>% dplyr::mutate(k = 1L) %>% head(3)), rhs
      )
    },
    before_verb = function(rhs, pipe) {
      rlang::call2(
        pipe, rlang::expr(x %<>% !!rhs), quote(dplyr::mutate(z = 1L))
      )
    },
    between = function(rhs, pipe) {
      rlang::call2(
        "%>%",
        rlang::call2(pipe, quote(x %<>% rev()), rhs),
        quote(dplyr::filter(g == "y"))
      )
    }
  )
  for (pipe in c("%>%", "%!>%", "%T>%")) {
    for (case in names(steps)) {
      shape <- function(input, picked) {
        rlang::expr({
          x <- nested_g
          !!steps[[case]](
            rlang::expr(dplyr::filter(!!input, .preserve = .)), pipe
          )
          nrow(x)
        })
      }
      expect_identical(
        dot_pipe_value(shape(dot_pipe_input())),
        dot_pipe_oracle(shape),
        label = paste(case, pipe)
      )
    }
  }
})

test_that("a `%<>%` chain assigns its whole value (#2035)", {
  expect_identical(
    dot_pipe_value(quote({
      x <- nested_g
      x %<>% dplyr::mutate(k = 1L) %>% dplyr::filter(aa == 1L)
      nrow(x)
    })),
    c(2L, 2L, 2L)
  )
})

test_that("a dot-pipe chain's later step reads the summary's pick() (#1989)", {
  skip_if_suggest_absent("dtplyr")
  chain_of <- function(lead, lhs, input, picked) {
    rlang::call2(
      "%>%",
      rlang::call2(
        "%>%",
        rlang::call2(
          lead, lhs, rlang::expr(dplyr::filter(!!input, .preserve = .))
        ),
        quote(nrow())
      ),
      rlang::call2(quote(magrittr::add), picked)
    )
  }
  shapes <- list(
    assigned = function(input, picked) {
      rlang::expr({
        x <- nested_g
        !!chain_of("%<>%", quote(x), input, picked)
        x
      })
    },
    led = function(input, picked) {
      chain_of("%>%", quote(nested_g), input, picked)
    }
  )
  for (lazy in c(FALSE, TRUE)) {
    for (case in names(shapes)) {
      if (lazy && identical(case, "assigned")) next
      expect_equal(
        dot_pipe_value(
          shapes[[case]](dot_pipe_input(), quote(nrow(dplyr::pick(v)))),
          lazy = lazy
        ),
        dot_pipe_oracle(shapes[[case]]),
        label = paste(case, if (lazy) "dtplyr" else "data frame")
      )
    }
  }
})

test_that("a shielded pipe's left side on dtplyr reads as magrittr's (#1989)", {
  skip_if_suggest_absent("dtplyr")
  shapes <- list(
    subset = list(
      quote(nrow(nested_g[1:2, ] %>% dplyr::filter(aa == 1L))), 2L
    ),
    tee = list(
      quote(nrow(nested_g[1:2, ] %T>% dplyr::filter(aa == 1L))), 2L
    ),
    written = list(
      quote(nrow(nested_g[1:2, ] %>% dplyr::filter(nested_g, .preserve = .))),
      3L
    ),
    dot_step = list(
      quote(nrow(nested_g %>% head(nrow(.) - 1L) %>% dplyr::filter(aa == 1L))),
      2L
    ),
    dot_step_assigned = list(
      quote({
        x <- nested_g
        x %<>% head(nrow(.) - 1L) %>% dplyr::filter(aa == 1L)
        nrow(x)
      }),
      2L
    ),
    subset_assigned = list(
      quote({
        x <- nested_g
        x[1:2, ] %<>% dplyr::mutate(aa = 5L)
        sum(x$aa)
      }),
      12L
    )
  )
  for (case in names(shapes)) {
    expect_identical(
      dot_pipe_value(shapes[[case]][[1L]], lazy = TRUE),
      rep(shapes[[case]][[2L]], 3L),
      label = case
    )
  }
})

test_that("a functional sequence bound to a name reads as magrittr's (#1989)", {
  skip_if_suggest_absent("dtplyr")
  rhs <- list(
    inserted = quote(dplyr::filter(aa == 1L)),
    written = quote(dplyr::filter(nested_g, .preserve = .))
  )
  for (lazy in c(FALSE, TRUE)) {
    for (pipe in c("%>%", "%!>%", "%T>%")) {
      for (case in names(rhs)) {
        shape <- function(input, picked) {
          rlang::expr({
            f <- !!rlang::call2(pipe, quote(.), rhs[[case]])
            nrow(f(nested_g))
          })
        }
        label <- paste(case, pipe, if (lazy) "dtplyr" else "data frame")
        if (lazy && pipe != "%>%") {
          # dtplyr reads the `.` as the summary's columns, which hold no `aa`,
          # so the verb runs at once rather than making `f` (#2221).
          expect_error(
            dot_pipe_value(shape(), lazy = lazy),
            c(
              inserted = "object 'aa' not found",
              written = 'could not find function "f"'
            )[[case]],
            label = label
          )
          next
        }
        expect_identical(
          dot_pipe_value(shape(), lazy = lazy),
          dot_pipe_oracle(shape),
          label = label
        )
      }
    }
  }
})

test_that("a `%<>%` chain's later step reads the summary's pick() (#1989)", {
  skip_if_suggest_absent("dtplyr")
  shapes <- list(
    subset = function(input, picked) {
      rlang::expr({
        x <- nested_g
        x[1:2, ] %<>% dplyr::filter(aa == 1L) %>% head(!!picked)
        paste(x$g, collapse = "")
      })
    },
    dot_step = function(input, picked) {
      rlang::expr({
        x <- nested_g
        x %<>%
          head(nrow(.) - 1L) %>%
          dplyr::filter(aa == 1L) %>%
          head(!!picked)
        nrow(x)
      })
    },
    dot_step_eager = function(input, picked) {
      rlang::expr({
        x <- nested_g
        x %<>%
          head(nrow(.) - 1L) %!>%
          dplyr::filter(aa == 1L) %>%
          head(!!picked)
        nrow(x)
      })
    }
  )
  for (lazy in c(FALSE, TRUE)) {
    for (case in names(shapes)) {
      if (lazy && case %in% c("subset", "dot_step")) next
      expect_identical(
        dot_pipe_value(
          shapes[[case]](NULL, quote(nrow(dplyr::pick(v)))), lazy = lazy
        ),
        dot_pipe_oracle(shapes[[case]]),
        label = paste(case, if (lazy) "dtplyr" else "data frame")
      )
    }
  }
})

test_that("a `%T>%` or `%<>%` under `%!>%` stays in the `%<>%` chain (#1989)", {
  skip_if_suggest_absent("dtplyr")
  shapes <- list(
    tee = function(input, picked) {
      rlang::expr({
        x <- nested_g
        x %<>% head(!!picked) %T>% nrow() %!>% dplyr::mutate(z = 1L)
        paste(dim(x), collapse = "x")
      })
    },
    assigned = function(input, picked) {
      rlang::expr({
        x <- nested_g
        x %<>%
          head(!!picked) %<>%
          dplyr::filter(aa == 1L) %!>%
          dplyr::mutate(z = 1L)
        paste(dim(x), collapse = "x")
      })
    },
    assigned_eager = function(input, picked) {
      rlang::expr({
        x <- nested_g
        x %<>%
          head(!!picked) %!>%
          dplyr::filter(aa == 1L) %<>%
          dplyr::mutate(y = 2L) %!>%
          dplyr::mutate(z = 1L)
        paste(dim(x), collapse = "x")
      })
    }
  )
  for (lazy in c(FALSE, TRUE)) {
    for (case in names(shapes)) {
      expect_identical(
        dot_pipe_value(
          shapes[[case]](NULL, quote(nrow(dplyr::pick(v)))), lazy = lazy
        ),
        dot_pipe_oracle(shapes[[case]]),
        label = paste(case, if (lazy) "dtplyr" else "data frame")
      )
    }
  }
})

test_that("a `%<>%` whose chain ends below it is refused (#1989)", {
  skip_if_suggest_absent("dtplyr")
  refused <- list(
    outermost = quote(
      x %<>%
        head(nrow(dplyr::pick(v))) %!>%
        dplyr::filter(aa == 1L) %<>%
        dplyr::mutate(y = 2L)
    ),
    under_lazy = quote(
      x %<>%
        head(nrow(dplyr::pick(v))) %!>%
        dplyr::filter(aa == 1L) %<>%
        dplyr::mutate(y = 2L) %>%
        dplyr::mutate(z = 1L)
    ),
    over_lazy = quote(
      x %<>%
        head(nrow(dplyr::pick(v))) %>%
        dplyr::filter(aa == 1L) %<>%
        dplyr::mutate(y = 2L) %!>%
        dplyr::mutate(z = 1L)
    )
  )
  for (lazy in c(FALSE, TRUE)) {
    for (case in names(refused)) {
      expect_error(
        dot_pipe_value(
          rlang::expr({
            x <- nested_g
            !!refused[[case]]
            nrow(x)
          }),
          lazy = lazy
        ),
        label = paste(case, if (lazy) "dtplyr" else "data frame")
      )
    }
  }
})

test_that("a namespaced pipe heads its own magrittr chain (#1989)", {
  skip_if_suggest_absent("dtplyr")
  shapes <- list(
    inner_assign = function(input, picked) {
      rlang::expr({
        x <- nested_g
        magrittr::`%<>%`(x, head(!!picked)) %>% dplyr::filter(aa == 1L)
        paste(dim(x), collapse = "x")
      })
    },
    inner_lazy = function(input, picked) {
      rlang::expr({
        x <- nested_g
        magrittr::`%>%`(
          x %<>% head(!!picked),
          dplyr::filter(aa == 1L)
        ) %>%
          dplyr::mutate(z = 1L)
        paste(dim(x), collapse = "x")
      })
    },
    outer_eager = function(input, picked) {
      rlang::expr({
        x <- nested_g
        magrittr::`%!>%`(
          x %<>% head(!!picked) %!>% dplyr::filter(aa == 1L),
          dplyr::mutate(z = 1L)
        )
        paste(dim(x), collapse = "x")
      })
    },
    outer_lazy = function(input, picked) {
      rlang::expr({
        x <- nested_g
        dplyr::`%>%`(
          x %<>% head(!!picked) %>% dplyr::filter(aa == 1L),
          dplyr::mutate(z = 1L)
        )
        paste(dim(x), collapse = "x")
      })
    }
  )
  for (lazy in c(FALSE, TRUE)) {
    for (case in names(shapes)) {
      expect_identical(
        dot_pipe_value(
          shapes[[case]](NULL, quote(nrow(dplyr::pick(v)))), lazy = lazy
        ),
        dot_pipe_oracle(shapes[[case]]),
        label = paste(case, if (lazy) "dtplyr" else "data frame")
      )
    }
  }
})

test_that("a `%<>%` chain's later step reads the summary's mask (#1989)", {
  skip_if_suggest_absent("dtplyr")
  readers <- list(
    pick = quote(nrow(dplyr::pick(v))),
    across = quote(nrow(dplyr::across(v))),
    if_any = quote(sum(dplyr::if_any(v, ~ .x > 0))),
    if_all = quote(sum(dplyr::if_all(v, ~ .x > 0))),
    n = quote(dplyr::n()),
    row_number = quote(max(dplyr::row_number())),
    data = quote(length(.data$v)),
    data_index = quote(length(.data[["v"]])),
    column = quote(length(v)),
    row_number_arg = quote(max(dplyr::row_number(v)))
  )
  shapes <- list(
    assigned = function(input, picked) {
      rlang::expr({
        x <- nested_g
        x %<>% dplyr::filter(aa >= 1L) %>% head(!!picked)
        nrow(x)
      })
    },
    value = function(input, picked) {
      rlang::expr({
        x <- nested_g
        y <- x %<>% dplyr::filter(aa >= 1L) %>% head(!!picked)
        nrow(y)
      })
    }
  )
  for (lazy in c(FALSE, TRUE)) {
    for (case in names(shapes)) {
      if (lazy && identical(case, "assigned")) next
      for (reader in names(readers)) {
        expect_identical(
          dot_pipe_value(shapes[[case]](NULL, readers[[reader]]), lazy = lazy),
          dot_pipe_oracle(shapes[[case]]),
          label = paste(case, reader, if (lazy) "dtplyr" else "data frame")
        )
      }
      expect_identical(
        dot_pipe_value(
          shapes[[case]](NULL, quote(nrow(.env$nested_g))), lazy = lazy
        ),
        rep(3L, 3L),
        label = paste(case, ".env", if (lazy) "dtplyr" else "data frame")
      )
    }
  }
})

test_that("a `.`-led sequence's tee reads the summary's mask (#1989)", {
  skip_if_suggest_absent("dtplyr")
  readers <- list(
    pick = quote(nrow(dplyr::pick(v))),
    n = quote(dplyr::n()),
    data = quote(length(.data$v))
  )
  shapes <- list(
    bound = function(input, picked) {
      rlang::expr({
        f <- . %>% dplyr::filter(aa == 1L) %T>% head(!!picked)
        nrow(f(nested_g))
      })
    },
    after_tee = function(input, picked) {
      rlang::expr({
        f <- . %>% dplyr::filter(aa == 1L) %T>% head(3L) %T>% head(!!picked)
        nrow(f(nested_g))
      })
    }
  )
  for (lazy in c(FALSE, TRUE)) {
    for (case in names(shapes)) {
      for (reader in names(readers)) {
        expect_identical(
          dot_pipe_value(shapes[[case]](NULL, readers[[reader]]), lazy = lazy),
          dot_pipe_oracle(shapes[[case]]),
          label = paste(case, reader, if (lazy) "dtplyr" else "data frame")
        )
      }
    }
  }
})

test_that("a `%<>%` below a chain's lead is refused as magrittr does (#1989)", {
  refused <- list(
    lazy_lead = quote(
      nested_g %>%
        dplyr::filter(aa >= 1L) %<>%
        head(3L) %>%
        dplyr::filter(nested_g, .preserve = .)
    ),
    eager_lead = quote(
      nested_g %!>%
        dplyr::filter(aa >= 1L) %<>%
        head(3L) %>%
        dplyr::filter(nested_g, .preserve = .)
    )
  )
  for (case in names(refused)) {
    expect_error(
      dot_pipe_value(rlang::call2("list", refused[[case]])),
      ">%<-",
      fixed = TRUE,
      label = case
    )
  }
})

test_that("a `.`-led sequence with pick() is no function on dtplyr (#1989)", {
  skip_if_suggest_absent("dtplyr")
  sequence <- quote(
    . %>% dplyr::filter(aa == 1L) %>% head(nrow(dplyr::pick(v)))
  )
  expect_identical(
    dot_pipe_value(
      rlang::expr({
        f <- !!sequence
        is.function(f)
      }),
      lazy = TRUE
    ),
    rep(FALSE, 3L)
  )
  expect_error(
    dot_pipe_value(
      rlang::expr({
        f <- !!sequence
        nrow(f(nested_g))
      }),
      lazy = TRUE
    ),
    "could not find function \"f\"",
    fixed = TRUE
  )
})

test_that("a data pipe on dtplyr gives its merge-base outcome (#1989)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  picked <- quote(nrow(dplyr::pick(v)))
  values <- list(
    subset = list(
      rlang::expr({
        x <- nested_g
        x[1:2, ] %<>% dplyr::filter(aa == 1L) %>% head(!!picked)
        paste(x$g, collapse = "")
      }),
      "xyz"
    ),
    dot_step = list(
      rlang::expr({
        x <- nested_g
        x %<>%
          head(nrow(.) - 1L) %>%
          dplyr::filter(aa == 1L) %>%
          head(!!picked)
        nrow(x)
      }),
      2L
    )
  )
  readers <- list(
    pick = picked,
    across = quote(nrow(dplyr::across(v))),
    n = quote(dplyr::n()),
    data = quote(length(.data$v)),
    column = quote(length(v)),
    body = quote(vapply(1L, function(i) dplyr::n(), 1L))
  )
  for (reader in names(readers)) {
    values[[paste("assigned", reader)]] <- list(
      rlang::expr({
        x <- nested_g
        x %<>% dplyr::filter(aa >= 1L) %>% head(!!readers[[reader]])
        nrow(x)
      }),
      3L
    )
  }
  for (case in names(values)) {
    expect_identical(
      dot_pipe_value(values[[case]][[1L]], lazy = TRUE),
      rep(values[[case]][[2L]], 3L),
      label = case
    )
  }
  errors <- list(
    written_assigned = list(
      rlang::expr({
        x <- nested_g
        x %<>%
          dplyr::filter(!!dot_pipe_input(), .preserve = .) %>%
          nrow() %>%
          magrittr::add(!!picked)
        x
      }),
      "should be atomic vector or list"
    ),
    sequence = list(
      quote(nrow(
        (. %>% dplyr::mutate(k = 1L) %>% dplyr::filter(aa == 1L))(nested_g)
      )),
      "no applicable method for 'filter'"
    ),
    assigned_below_lead = list(
      quote(list(
        nested_g %>%
          dplyr::filter(aa >= 1L) %<>%
          head(3L) %>%
          dplyr::filter(nested_g, .preserve = .)
      )),
      "invalid (NULL) left side of assignment"
    )
  )
  for (case in names(errors)) {
    expect_error(
      dot_pipe_value(errors[[case]][[1L]], lazy = TRUE),
      errors[[case]][[2L]],
      fixed = TRUE,
      label = case
    )
  }
})

test_that("a dot-pipe input's pick() on dtplyr is dplyr's refusal (#1989)", {
  skip_if_suggest_absent("dtplyr")
  rhs <- quote(dplyr::filter(
    nested_g[seq_len(nrow(dplyr::pick(v))), ], .preserve = .
  ))
  for (pipe in c("%>%", "%!>%", "%T>%")) {
    expect_error(
      dot_pipe_value(dot_piped(pipe, rhs), lazy = TRUE),
      "Must only be used inside data-masking verbs",
      label = pipe
    )
  }
})

test_that("a `%$%` stays in the magrittr chain it is written in (#1989)", {
  skip_if_suggest_absent("dtplyr")
  sequences <- list(
    lead = quote(. %$% data.frame(g, aa) %>% dplyr::filter(aa == 1L)),
    eager = quote(. %$% data.frame(g, aa) %!>% dplyr::filter(aa == 1L)),
    tee = quote(. %$% data.frame(g, aa) %T>% dplyr::filter(aa == 1L)),
    mid = quote(
      . %>% head(3L) %$% data.frame(g, aa) %>% dplyr::filter(aa == 1L)
    )
  )
  for (lazy in c(FALSE, TRUE)) {
    for (case in names(sequences)) {
      shape <- function(input, picked) {
        rlang::expr({
          `%$%` <- magrittr::`%$%`
          f <- !!sequences[[case]]
          nrow(f(nested_g))
        })
      }
      label <- paste(case, if (lazy) "dtplyr" else "data frame")
      if (lazy && case %in% c("eager", "tee")) {
        # dtplyr reads the `.` as the summary's columns, which hold no `aa`
        # (#2221).
        expect_error(
          dot_pipe_value(shape(), lazy = lazy),
          "object 'aa' not found",
          label = label
        )
        next
      }
      expect_identical(
        dot_pipe_value(shape(), lazy = lazy),
        dot_pipe_oracle(shape),
        label = label
      )
    }
    qualified <- function(input, picked) {
      quote({
        x <- nested_g
        magrittr::`%$%`(
          x %<>% dplyr::filter(aa >= 1L) %>% dplyr::mutate(y = 2L),
          data.frame(g, aa)
        )
        ncol(x)
      })
    }
    expect_identical(
      dot_pipe_value(qualified(), lazy = lazy),
      dot_pipe_oracle(qualified),
      label = paste("qualified", if (lazy) "dtplyr" else "data frame")
    )
  }
})

test_that("a later step's function body reads the summary's mask (#1989)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  readers <- list(
    pick = quote(nrow(dplyr::pick(v))),
    n = quote(dplyr::n()),
    row_number = quote(max(dplyr::row_number())),
    data = quote(length(.data$v))
  )
  shapes <- list(
    assigned = function(input, picked) {
      rlang::expr({
        x <- nested_g
        x %<>%
          dplyr::filter(aa >= 1L) %>%
          head(vapply(1L, function(i) !!picked, 1L))
        nrow(x)
      })
    },
    tee = function(input, picked) {
      rlang::expr({
        f <- . %>%
          dplyr::filter(aa >= 1L) %T>%
          head(vapply(1L, function(i) !!picked, 1L))
        nrow(f(nested_g))
      })
    }
  )
  for (lazy in c(FALSE, TRUE)) {
    for (case in names(shapes)) {
      if (lazy && identical(case, "assigned")) next
      for (reader in names(readers)) {
        expect_identical(
          dot_pipe_value(shapes[[case]](NULL, readers[[reader]]), lazy = lazy),
          dot_pipe_oracle(shapes[[case]]),
          label = paste(case, reader, if (lazy) "dtplyr" else "data frame")
        )
      }
    }
  }
})

test_that("a `%<>%` target reading the mask keeps its refusal (#1989)", {
  skip_if_suggest_absent("dtplyr")
  readers <- list(
    n = list(quote(dplyr::n()), "Must only be used inside data-masking verbs"),
    data = list(quote(length(.data$v)), "'.data'")
  )
  for (reader in names(readers)) {
    expect_error(
      dot_pipe_value(
        rlang::expr({
          x <- nested_g
          x[seq_len(!!readers[[reader]][[1L]]), ] %<>%
            dplyr::filter(aa >= 1L) %>%
            head(3L)
          nrow(x)
        }),
        lazy = TRUE
      ),
      readers[[reader]][[2L]],
      fixed = TRUE,
      label = reader
    )
  }
})

test_that("a `%<>%` assigning to a pipe keeps a reader's refusal (#1989)", {
  skip_if_suggest_absent("dtplyr")
  expect_error(
    dot_pipe_value(
      quote(list(
        nested_g %<>%
          head(dplyr::n()) %!>%
          dplyr::mutate(y = 2L) %<>%
          head(3L)
      )),
      lazy = TRUE
    ),
    "Must only be used inside data-masking verbs",
    fixed = TRUE
  )
})

sql_pipe_value <- function(source, expr) {
  out <- summarize_with_margins(
    source, n = !!rlang::new_quosure(expr, dot_pipe_env()),
    .grouping = rollup(dplyr::all_of("g"))
  )
  out <- dplyr::collect(out)
  out$n[order(out$g)]
}

expect_sql_pipe_readings <- function(source) {
  expect_error(
    sql_pipe_value(
      source, quote(nrow(nested_g %>% dplyr::filter(., aa > grouping_bit(g))))
    ),
    "`grouping_bit()` can only be used inside",
    fixed = TRUE
  )
  expect_error(
    sql_pipe_value(source, quote(nrow(nested_g %>% dplyr::filter(aa == 1L)))),
    "local(df$x)",
    fixed = TRUE
  )
  expect_equal(
    sql_pipe_value(
      source, quote(local(nrow(nested_g %>% dplyr::filter(aa == 1L))))
    ),
    rep(2L, 3L)
  )
}

test_that("a data pipe on a DuckDB input reads as dbplyr's (#1989)", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  expect_sql_pipe_readings(dplyr::copy_to(
    con, data.frame(g = c("a", "a", "b"), v = c(1, 2, 4)), "facts"
  ))
})

test_that("a data pipe on a SQLite input reads as dbplyr's (#1989)", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_sql_pipe_readings(dplyr::copy_to(
    con, data.frame(g = c("a", "a", "b"), v = c(1, 2, 4)), "facts"
  ))
})

# `summarize_with_margins()` of `...` by `g` over four rows on a dtplyr step,
# with `other`, seven rows, and `fwd()` bound where `lazy_dt()` is called.
leading_dot_summary <- function(...) {
  env <- dot_pipe_env()
  env$`%$%` <- magrittr::`%$%`
  env$other <- data.frame(v = 1:7)
  env$fwd <- function(x, k, n) n
  step <- eval(quote(dtplyr::lazy_dt(
    data.frame(g = c("a", "a", "b", "b"), v = c(1, 2, 3, 4))
  )), env)
  dots <- lapply(list(...), rlang::new_quosure, env = env)
  # `g` is an NSE column name evaluated by `summarize_with_margins()`.
  # nolint next: object_usage_linter.
  as.data.frame(summarize_with_margins(step, !!!dots, .by = g))
}

leading_dot_w <- function(w) leading_dot_summary(w = w)$w

test_that("a sequence whose verb follows `%>%` stays a function (#2221)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  expect_identical(
    leading_dot_w(quote({
      h <- . %>% filter(v > 1)
      nrow(h(other))
    })),
    c(6L, 6L)
  )
  expect_identical(
    leading_dot_w(quote({
      h <- . %T>% head(1) %>% filter(v > 1)
      nrow(h(other))
    })),
    c(6L, 6L)
  )
})

test_that("a `.` before a verb after `%!>%` or `%T>%` is the data (#2221)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  expect_identical(
    leading_dot_w(quote(. %!>% filter(v > 1) %!>% nrow())), 1:2
  )
  expect_identical(
    leading_dot_w(quote(nrow(. %T>% filter(v > 1)))), c(2L, 2L)
  )
  expect_identical(leading_dot_w(quote(sum(. %!>% pull(v)))), c(3, 7))
  expect_identical(
    leading_dot_w(quote({
      h <- . %!>% filter(v > 1)
      nrow(h)
    })),
    1:2
  )
  expect_identical(
    leading_dot_w(quote(nrow(. %>% head(2) %!>% filter(v > 1)))), 1:2
  )
  expect_identical(
    leading_dot_w(
      quote(nrow(. %$% data.frame(v = v) %!>% filter(v > 1)))
    ),
    1:2
  )
})

test_that("a forwarded argument reads a leading `.` of `%!>%` (#2221)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  forwarded <- function(n) {
    call <- rlang::expr(across(v, fwd, k = g, n = !!n))
    leading_dot_summary(call)$v
  }
  expect_identical(forwarded(quote(nrow(. %!>% filter(v > 1)))), 1:2)
  expect_identical(
    forwarded(quote(nrow(. %>% head(2) %!>% filter(v > 1)))), 1:2
  )
  # With no nested verb.
  expect_identical(forwarded(quote(nrow(. %!>% head(1)))), c(1L, 1L))
  expect_identical(forwarded(quote(nrow(. %T>% head(1)))), c(2L, 2L))
  # The pipe inside parentheses and inside an injected quosure.
  expect_identical(
    forwarded(quote(nrow((. %>% head(2)) %!>% head(5)))), c(2L, 2L)
  )
  injected <- rlang::expr(nrow(!!rlang::quo(. %>% head(2)) %!>% head(5)))
  expect_identical(forwarded(injected), c(2L, 2L))
})

test_that("a leading `.` of `%!>%` is the data beside a share (#2221)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  out <- leading_dot_summary(
    w = quote(nrow(. %!>% filter(v > 1))), p = quote(share_of_total(w))
  )
  expect_identical(out$w, 1:2)
  # Under `.by`, a total is that of its own group.
  expect_equal(out$p, c(1, 1))
})

test_that("a `%!>%` pipe dtplyr leaves as written is a function (#2221)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  expect_identical(
    leading_dot_w(quote(nrow((. %!>% filter(v > 1))(other)))), c(6L, 6L)
  )
  expect_identical(
    leading_dot_w(
      quote(nrow(lapply(list(other), . %!>% filter(v > 1))[[1]]))
    ),
    c(6L, 6L)
  )
})
# nolint end

# Two groups under `aa`, so a grouped nested frame answers differently from
# the Margin summary's own data.
expand_frame <- function() {
  tibble::tibble(g = c("x", "y", "z"), aa = c(1L, 1L, 2L))
}

expect_selection_refused <- function(input, expr, helper) {
  condition <- expect_error(
    summarize_with_margins(
      input, n = !!expr, .grouping = rollup(dplyr::all_of("g"))
    ),
    "does not support",
    class = "marginplyr_error"
  )
  expect_match(
    conditionMessage(condition), paste0("`", helper, "()`"), fixed = TRUE
  )
}

# magrittr fixes the pipes' names, and their infix spellings are what the
# refusal is asked to read.
# nolint start: object_name_linter, pipe_consistency_linter.
test_that("expand() and complete() refuse a selection argument (#1967)", {
  withr::local_package("dplyr")
  withr::local_package("tidyr")
  `%>%` <- magrittr::`%>%`
  `%!>%` <- magrittr::`%!>%`
  `%T>%` <- magrittr::`%T>%`
  `%<>%` <- magrittr::`%<>%`
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- expand_frame()
  for (expr in list(
    quote(tidyr::expand(
      dplyr::group_by(nested_g, aa),
      k = if_any(where(is.character), ~ .x == "x")
    )),
    quote(expand(
      dplyr::group_by(nested_g, aa),
      k = dplyr::if_any(dplyr::everything(), ~ .x == "x")
    )),
    quote(dplyr::group_by(nested_g, aa) %>%
            tidyr::expand(k = if_any(where(is.character), ~ .x == "x"))),
    quote(dplyr::group_by(nested_g, aa) |>
            tidyr::expand(k = if_any(where(is.character), ~ .x == "x"))),
    quote(nested_g %>% expand(., k = if_any(where(is.character), ~ .x == "x"))),
    # The pipe supplies the input, so the first written argument is searched.
    quote(nested_g %>% expand(if_any(where(is.character), ~ .x == "x"))),
    quote(nested_g %!>% expand(k = if_any(where(is.character), ~ .x == "x"))),
    quote(nested_g %T>% expand(k = if_any(where(is.character), ~ .x == "x"))),
    quote(tidyr::complete(
      dplyr::group_by(nested_g, aa),
      g = dplyr::if_else(
        if_any(where(is.character), ~ .x == "y"), "w", g
      )
    )),
    quote(tidyr::expand(
      k = if_any(where(is.character), ~ .x == "x"), data = nested_g
    )),
    quote(tidyr::expand(
      nested_g, k = if_any(where(is.character), ~ .x == "x")
    )),
    # A call that writes no input searches every argument.
    quote(tidyr::expand(k = if_any(where(is.character), ~ .x == "x"))),
    quote(complete(nested_g, k = if_any(where(is.character), ~ .x == "x")))
  )) {
    expect_selection_refused(input, call("nrow", expr), "if_any")
  }
  expect_selection_refused(input, quote({
    ng <- nested_g
    ng %<>% expand(k = if_any(where(is.character), ~ .x == "x"))
    nrow(ng)
  }), "if_any")
  expect_selection_refused(
    input,
    quote(sum(tidyr::expand(nested_g, k = ncol(across(everything())))$k)),
    "across"
  )
  expect_selection_refused(
    input,
    quote(nrow(tidyr::expand(
      nested_g, k = if_all(where(is.character), ~ .x == "x")
    ))),
    "if_all"
  )
  for (verb in c("expand_", "complete_")) {
    underscored <- rlang::call2(
      verb, quote(nested_g),
      quote(list(k = ~ if_any(where(is.character), ~ .x == "x"))),
      .ns = "tidyr"
    )
    expect_selection_refused(input, call("nrow", underscored), "if_any")
  }
})
# nolint end

test_that("expand() accepts a selection it does not evaluate (#1967)", {
  withr::local_package("dplyr")
  input <- tibble::tibble(
    g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4)
  )
  nested_g <- expand_frame()
  value <- function(expr) {
    summarize_with_margins(input, n = !!expr, .grouping = rollup(g))$n
  }
  # dplyr expands `pick()` against the Margin summary's data, whether or not
  # the nested frame is grouped.
  expect_identical(
    value(quote(sum(tidyr::expand(
      dplyr::group_by(nested_g, aa), k = ncol(pick(everything()))
    )$k))),
    rep(4L, 3L)
  )
  # The input belongs to the enclosing scope, and a registered verb owns its
  # own arguments wherever it is written.
  expect_identical(
    value(quote(nrow(tidyr::expand(
      dplyr::mutate(
        dplyr::group_by(nested_g, aa),
        k = if_any(where(is.character), ~ .x == "x")
      ),
      k
    )))),
    rep(3L, 3L)
  )
  expect_identical(
    value(quote(nrow(tidyr::expand(
      dplyr::group_by(nested_g, aa),
      k = nrow(dplyr::filter(
        nested_g, if_any(where(is.character), ~ .x == "x")
      ))
    )))),
    rep(2L, 3L)
  )
  # A selection written directly in the input reads the summary's data.
  expect_identical(
    sort(value(quote(nrow(tidyr::expand(
      nested_g[seq_len(sum(if_any(where(is.numeric), ~ .x > 1))), ], g
    ))))),
    c(1L, 1L, 2L)
  )
  # magrittr passes no input where the call writes `.` itself, so the first
  # written argument is the input.
  expect_identical(
    value(quote(nrow(
      # magrittr's pipe is the syntax under test.
      nested_g %>% # nolint: pipe_consistency_linter.
        tidyr::expand(
          nested_g[seq_len(sum(if_any(where(is.numeric), ~ .x > 1))), ], .
        )
    ))),
    rep(3L, 3L)
  )
  # magrittr inserts its left side as a positional argument and R matches the
  # written `data` to the input, so the left side goes to `...`.
  expect_identical(
    sort(value(quote(nrow(
      # magrittr's pipe is the syntax under test.
      tibble::tibble(z = 1) %>% # nolint: pipe_consistency_linter.
        tidyr::expand(
          data = nested_g[
            seq_len(sum(if_any(where(is.numeric), ~ .x > 1))),
          ],
          g
        )
    )))),
    c(1L, 1L, 2L)
  )
  # The refusal's rewrite for selecting from the summary's own data.
  expect_identical(
    value(quote({
      s <- if_any(where(is.character), ~ .x == "x")
      nrow(tidyr::expand(nested_g, k = s))
    })),
    rep(1L, 3L)
  )
  # An empty argument is one the search has nothing to read.
  trailing <- rlang::call2(
    "expand", quote(nested_g), quote(aa), rlang::missing_arg(), .ns = "tidyr"
  )
  expect_identical(value(call("nrow", trailing)), rep(2L, 3L))
})

# The refusal is asked to read the infix spelling of the magrittr pipe, so the
# test writes it where the linter prefers the native one.
# nolint start: pipe_consistency_linter.
test_that("expand() and complete() refuse c_across() (#1987)", {
  withr::local_package("dplyr")
  withr::local_package("tidyr")
  `%>%` <- magrittr::`%>%`
  input <- tibble::tibble(
    g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4)
  )
  nested_g <- expand_frame()
  for (expr in list(
    quote(sum(tidyr::expand(
      dplyr::group_by(nested_g, aa), k = length(c_across(everything()))
    )$k)),
    quote(sum(tidyr::expand(
      dplyr::group_by(nested_g, aa), k = length(dplyr::c_across(everything()))
    )$k)),
    quote(paste(tidyr::expand(
      dplyr::group_by(nested_g, aa),
      k = paste(c_across(everything()), collapse = "+")
    )$k, collapse = "|")),
    # An ungrouped input is refused as well.
    quote(sum(tidyr::expand(
      nested_g, k = sum(c_across(where(is.numeric)))
    )$k)),
    quote(sum(tidyr::expand(
      dplyr::group_by(nested_g, aa), k = sum(c_across(where(is.numeric)))
    )$k)),
    quote(nrow(dplyr::group_by(nested_g, aa) %>%
                 tidyr::expand(k = length(c_across(everything()))))),
    quote(nrow(dplyr::group_by(nested_g, aa) |>
                 tidyr::expand(k = length(c_across(everything()))))),
    quote(paste(tidyr::complete(
      dplyr::group_by(nested_g, aa),
      g = paste(c_across(everything()), collapse = "+")
    )$g, collapse = ","))
  )) {
    expect_selection_refused(input, expr, "c_across")
  }
  for (verb in c("expand_", "complete_")) {
    underscored <- rlang::call2(
      verb, quote(nested_g),
      quote(list(k = ~ length(c_across(everything())))),
      .ns = "tidyr"
    )
    expect_selection_refused(input, call("nrow", underscored), "c_across")
  }
  # The refusal names every helper found, `c_across()` beside the others.
  condition <- expect_error(
    summarize_with_margins(
      input,
      n = !!quote(nrow(tidyr::expand(
        nested_g,
        k = length(c_across(everything())),
        j = if_any(where(is.character), ~ .x == "x")
      ))),
      .grouping = rollup(dplyr::all_of("g"))
    ),
    class = "marginplyr_error"
  )
  expect_match(conditionMessage(condition), "`c_across()`", fixed = TRUE)
  expect_match(conditionMessage(condition), "`if_any()`", fixed = TRUE)
})
# nolint end

test_that("expand() accepts c_across() its rewrites place elsewhere (#1987)", {
  withr::local_package("dplyr")
  input <- tibble::tibble(
    g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4)
  )
  nested_g <- expand_frame()
  value <- function(expr) {
    summarize_with_margins(input, n = !!expr, .grouping = rollup(g))$n
  }
  # The input belongs to the enclosing scope, so the selection in it reads the
  # nested frame, as native dplyr does.
  expect_identical(
    value(quote(sum(tidyr::expand(
      dplyr::mutate(
        dplyr::group_by(nested_g, aa), k = length(c_across(everything()))
      ),
      k
    )$k))),
    rep(3L, 3L)
  )
  # A registered verb owns its own arguments wherever it is written.
  expect_identical(
    value(quote(sum(tidyr::expand(
      nested_g,
      k = nrow(dplyr::mutate(
        nested_g, s = sum(c_across(where(is.numeric)))
      ))
    )$k))),
    rep(3L, 3L)
  )
  # The refusal's rewrite for selecting from the summary's own data.
  expect_identical(
    value(quote({
      s <- sum(c_across(where(is.numeric)))
      sum(tidyr::expand(nested_g, k = s)$k)
    })),
    c(3, 4, 7)
  )
})

test_that("expand() refuses c_across() on a dtplyr input (#1987)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  input <- dtplyr::lazy_dt(data.frame(g = c("a", "a", "b"), v = c(1, 2, 4)))
  nested_g <- expand_frame()
  expect_selection_refused(
    input,
    quote(sum(tidyr::expand(
      dplyr::group_by(nested_g, aa), k = length(c_across(everything()))
    )$k)),
    "c_across"
  )
})

test_that("expand() refuses a selection on a dtplyr input (#1967)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  input <- dtplyr::lazy_dt(data.frame(g = c("a", "a", "b"), v = c(1, 2, 4)))
  nested_g <- expand_frame()
  expect_selection_refused(
    input,
    quote(nrow(tidyr::expand(
      dplyr::group_by(nested_g, aa),
      k = if_any(where(is.character), ~ .x == "x")
    ))),
    "if_any"
  )
})

# The refusal owns no argument, so these stay out of the masking families and
# the share dependency walk reads them as it reads any call.
test_that("expand() and complete() are not registered verbs (#1967)", {
  verbs <- c("expand", "complete", "expand_", "complete_")
  expect_setequal(static_spelling_names("tidyr_class_mask"), verbs)
  for (verb in verbs) {
    expect_null(independent_mask_input(rlang::call2(verb, quote(x))))
    formals <- names(formals(getExportedValue("tidyr", verb)))
    expect_identical(
      formals[[1L]], static_spelling_rule("tidyr_class_mask")$inputs[[verb]],
      label = verb
    )
  }
})

# magrittr fixes the pipes' names, and their infix spellings are what the
# refusal is asked to read.
# nolint start: object_name_linter, pipe_consistency_linter.
test_that("with_groups() refuses a selection passed on to .f (#1984)", {
  withr::local_package("dplyr")
  `%>%` <- magrittr::`%>%`
  `%!>%` <- magrittr::`%!>%`
  `%T>%` <- magrittr::`%T>%`
  `%<>%` <- magrittr::`%<>%`
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- expand_frame()
  for (expr in list(
    quote(dplyr::with_groups(
      nested_g, aa, mutate, k = if_any(where(is.character), ~ .x == "x")
    )),
    quote(with_groups(
      nested_g, aa, mutate,
      k = dplyr::if_any(dplyr::everything(), ~ .x == "x")
    )),
    quote(with_groups(
      .f = mutate, nested_g, aa,
      k = if_any(where(is.character), ~ .x == "x")
    )),
    quote(nested_g %>% with_groups(
      aa, mutate, k = if_any(where(is.character), ~ .x == "x")
    )),
    quote(nested_g %!>% with_groups(
      aa, mutate, k = if_any(where(is.character), ~ .x == "x")
    )),
    quote(nested_g %T>% with_groups(
      aa, mutate, k = if_any(where(is.character), ~ .x == "x")
    )),
    quote(nested_g |> with_groups(
      aa, mutate, k = if_any(where(is.character), ~ .x == "x")
    )),
    # The pipe supplies `.data`, so the third position written is in `...`.
    quote(nested_g %>% with_groups(
      aa, filter, if_any(where(is.character), ~ .x == "x")
    )),
    # A `.` the caller wrote takes the input's place in the pipe.
    quote(nested_g %>% with_groups(
      ., aa, mutate, k = if_any(where(is.character), ~ .x == "x")
    )),
    quote(with_groups(
      nested_g, aa, function(df, ...) mutate(df, ...),
      k = if_any(where(is.character), ~ .x == "x")
    )),
    quote(with_groups(
      nested_g, aa, filter, if_any(where(is.character), ~ .x == "x")
    )),
    # Formals named in part take no position, so the selection reaches `...`.
    quote(with_groups(
      .d = nested_g, .g = aa, filter,
      if_any(where(is.character), ~ .x == "x")
    ))
  )) {
    expect_selection_refused(input, call("nrow", expr), "if_any")
  }
  expect_selection_refused(input, quote({
    ng <- nested_g
    ng %<>% with_groups(
      aa, mutate, k = if_any(where(is.character), ~ .x == "x")
    )
    nrow(ng)
  }), "if_any")
  expect_selection_refused(
    input,
    quote(nrow(with_groups(
      nested_g, aa, mutate, k = if_all(where(is.character), ~ .x == "x")
    ))),
    "if_all"
  )
  expect_selection_refused(
    input,
    quote(nrow(with_groups(
      nested_g, aa, mutate, k = ncol(across(everything()))
    ))),
    "across"
  )
  expect_selection_refused(
    input,
    quote(nrow(with_groups(
      nested_g, aa, mutate, k = length(c_across(everything()))
    ))),
    "c_across"
  )
  expect_error(
    summarize_with_margins(
      input,
      n = nrow(with_groups(
        nested_g, aa, mutate, k = if_any(where(is.character), ~ .x == "x")
      )),
      .grouping = rollup(g)
    ),
    "depends on the function given as `.f`",
    fixed = TRUE
  )
})

test_that("group_modify() refuses a selection passed on to .f (#1984)", {
  withr::local_package("dplyr")
  `%>%` <- magrittr::`%>%`
  input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  nested_g <- expand_frame()
  for (expr in list(
    quote(group_modify(
      group_by(nested_g, aa), function(x, y, ...) mutate(x, ...),
      k = if_any(where(is.character), ~ .x == "x")
    )),
    quote(dplyr::group_modify(
      nested_g, function(x, y, ...) mutate(x, ...),
      k = if_any(where(is.character), ~ .x == "x")
    )),
    quote(group_by(nested_g, aa) %>% group_modify(
      function(x, y, ...) mutate(x, ...),
      k = if_any(where(is.character), ~ .x == "x")
    ))
  )) {
    expect_selection_refused(input, call("nrow", expr), "if_any")
  }
})

test_that("a selection .f is not passed is accepted (#1984)", {
  withr::local_package("dplyr")
  `%>%` <- magrittr::`%>%`
  input <- tibble::tibble(
    g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4)
  )
  nested_g <- expand_frame()
  value <- function(expr, grouping = quote(rollup(g))) {
    summarize_with_margins(
      input, n = !!expr, .grouping = !!grouping, .sort = "last"
    )$n
  }
  # dplyr expands `pick()` against the Margin summary's data.
  expect_identical(
    value(
      quote(sum(with_groups(
        nested_g, aa, mutate, k = ncol(pick(where(is.character)))
      )$k)),
      quote(rollup(g, h))
    ),
    rep(0L, 6L)
  )
  # `group_map()` and `group_walk()` evaluate their dots before `.f` runs.
  expect_identical(
    value(quote(sum(dplyr::bind_rows(group_map(
      group_by(nested_g, aa), function(x, y, ...) mutate(x, ...),
      k = sum(if_any(where(is.numeric), ~ .x > 1))
    ))$k))),
    c(3L, 3L, 6L)
  )
  expect_identical(
    value(quote(nrow(group_walk(
      group_by(nested_g, aa), function(x, y, ...) NULL,
      k = sum(if_any(where(is.numeric), ~ .x > 1))
    )))),
    rep(3L, 3L)
  )
  # `.data` belongs to the enclosing scope, `.f` is not passed on, and a
  # registered verb owns its own arguments wherever it is written.
  expect_identical(
    value(quote(nrow(with_groups(
      tibble::tibble(k = if_any(where(is.numeric), ~ .x > 1)), NULL, identity
    )))),
    c(2L, 1L, 3L)
  )
  expect_identical(
    value(quote(sum(with_groups(
      nested_g, aa, mutate,
      k = nrow(filter(nested_g, if_any(where(is.character), ~ .x == "x")))
    )$k))),
    rep(3L, 3L)
  )
  lambda <- quote(sum(with_groups(nested_g, aa, function(df) {
    mutate(df, k = if_any(where(is.character), ~ .x == "x"))
  })$k))
  expect_identical(value(lambda), rep(1L, 3L))
  # A `.` the caller wrote leaves the lambda matched to `.f`.
  expect_identical(
    value(quote(sum((nested_g %>% with_groups(., aa, function(df) {
      mutate(df, k = if_any(where(is.character), ~ .x == "x"))
    }))$k))),
    rep(1L, 3L)
  )
  expect_identical(
    value(quote(nrow(nested_g %>% with_groups(
      ., aa,
      if (sum(if_any(where(is.numeric), ~ .x > 1)) > 1) {
        function(df, n) head(df, n)
      } else {
        function(df, n) df
      },
      1L
    )))),
    c(3L, 3L, 1L)
  )
  # A formal named in full leaves the positions before it to the others.
  expect_identical(
    value(quote(sum(with_groups(
      nested_g, aa, .f = function(df) {
        mutate(df, k = if_any(where(is.character), ~ .x == "x"))
      }
    )$k))),
    rep(1L, 3L)
  )
  # An empty argument is one the search has nothing to read.
  trailing <- rlang::call2(
    "with_groups", quote(nested_g), quote(aa), quote(mutate), k = 1L,
    rlang::missing_arg(), .ns = "dplyr"
  )
  expect_identical(
    value(call("sum", call("$", trailing, quote(k)))), rep(3L, 3L)
  )
  # The refusal's rewrite for selecting from the summary's own data.
  expect_identical(
    value(quote({
      s <- sum(if_any(where(is.numeric), ~ .x > 1))
      nrow(with_groups(nested_g, aa, head, n = s))
    })),
    c(1L, 1L, 2L)
  )
  # A pipe whose right-hand side is empty keeps magrittr's own error.
  for (pipe in list(quote(magrittr::`%>%`), quote(magrittr::`%<>%`))) {
    empty_rhs <- call(
      "nrow", rlang::call2(pipe, quote(nested_g), rlang::missing_arg())
    )
    failed <- expect_error(value(empty_rhs))
    expect_false(inherits(failed, "missingArgError"))
  }
})
# nolint end

test_that("with_groups() refuses a selection on a dtplyr input (#1984)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  input <- dtplyr::lazy_dt(data.frame(g = c("a", "a", "b"), v = c(1, 2, 4)))
  nested_g <- expand_frame()
  expect_selection_refused(
    input,
    quote(sum(with_groups(
      nested_g, aa, mutate, k = if_any(where(is.character), ~ .x == "x")
    )$k)),
    "if_any"
  )
})

# The refusal owns no argument, and its argument matching reads these formals.
test_that("with_groups() and group_modify() are not registered (#1984)", {
  verbs <- c("with_groups", "group_modify")
  expect_setequal(static_spelling_names("dplyr_function_dots"), verbs)
  for (verb in verbs) {
    expect_null(independent_mask_input(rlang::call2(verb, quote(x))))
    recorded <- static_spelling_rule("dplyr_function_dots")$formals[[verb]]
    expect_identical(
      names(formals(getExportedValue("dplyr", verb))),
      c(recorded$before, "...", recorded$after),
      label = verb
    )
  }
})
