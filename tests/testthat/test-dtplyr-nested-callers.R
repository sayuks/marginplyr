nested_caller_step <- function(...) {
  data <- data.frame(g = c("a", "a", "a", "b", "b"), v = c(1, 2, 4, 8, 3))
  eval(rlang::expr(dtplyr::lazy_dt(!!data)), rlang::env(globalenv(), ...))
}

# `summaries` is a list of quosures.
nested_caller_values <- function(step, summaries,
                                 verb = summarize_with_margins) {
  out <- dplyr::collect(verb(step, !!!summaries, .by = "g"))
  as.list(out[order(out$g), names(out) != "g"])
}

nested_lookup_reader <- function() {
  caller <- rlang::env(globalenv(), k = 3, lookup = data.frame(aa = 1:4))
  step <- nested_caller_step(k = 1, lookup = data.frame(aa = 1:9))
  function(source, ...) {
    nested_caller_values(step, list(rlang::new_quosure(source, caller), ...))
  }
}

times_by <- function(by) {
  function(k) {
    force(k)
    function(x) x * k * by
  }
}

test_that("a nested verb reads the variables of the summary's caller (#2196)", {
  skip_if_suggest_absent("dtplyr")
  k <- 3
  only_here <- 3
  lookup <- data.frame(aa = 1:4)
  step <- nested_caller_step(k = 1, lookup = data.frame(aa = 9))
  summaries <- rlang::quos(
    shared = nrow(dplyr::filter(.SD, v > k)),
    unshared = nrow(dplyr::filter(.SD, v > only_here)),
    frame = nrow(dplyr::filter(lookup, aa > 1)),
    frame_and_value = nrow(dplyr::filter(lookup, aa >= k)),
    base = nrow(subset(lookup, aa > 1))
  )
  expected <- list(
    shared = c(1L, 1L), unshared = c(1L, 1L), frame = c(3L, 3L),
    frame_and_value = c(2L, 2L), base = c(3L, 3L)
  )
  expect_identical(nested_caller_values(step, summaries), expected)
  expect_identical(
    nested_caller_values(step, summaries, dplyr::summarise), expected
  )
})

# magrittr fixes the pipes' names, and their infix spellings are what the
# rewrite reads.
# nolint start: object_name_linter, pipe_consistency_linter.
test_that("a nested verb in a pipe reads the caller's variables (#2196)", {
  skip_if_suggest_absent("dtplyr")
  `%>%` <- magrittr::`%>%`
  `%!>%` <- magrittr::`%!>%`
  `%T>%` <- magrittr::`%T>%`
  `%<>%` <- magrittr::`%<>%`
  `%$%` <- magrittr::`%$%`
  k <- 3
  lookup <- data.frame(aa = 1:4)
  # dtplyr leaves a pipe's name to data.table.
  step <- nested_caller_step(
    k = 1, lookup = data.frame(aa = c(9, 9)), `%>%` = `%>%`, `%!>%` = `%!>%`,
    `%T>%` = `%T>%`, `%<>%` = `%<>%`, `%$%` = `%$%`
  )
  summaries <- rlang::quos(
    pipe = lookup %>% dplyr::filter(aa > k) %>% nrow(),
    eager = lookup %!>% dplyr::filter(aa > k) %!>% nrow(),
    tee = nrow(lookup %T>% dplyr::filter(aa > k)),
    exposed = lookup %$% nrow(dplyr::filter(data.frame(x = aa), x > k)),
    written = lookup %>% dplyr::filter(., aa > nrow(.) - k) %>% nrow(),
    native = lookup |> dplyr::filter(aa > k) |> nrow(),
    assigned = {
      x <- lookup
      x %<>% dplyr::filter(aa > k)
      nrow(x)
    }
  )
  expect_identical(nested_caller_values(step, summaries), list(
    pipe = c(1L, 1L), eager = c(1L, 1L), tee = c(4L, 4L),
    exposed = c(1L, 1L), written = c(3L, 3L), native = c(1L, 1L),
    assigned = c(1L, 1L)
  ))
})
# nolint end

test_that("a nested verb's arguments read the caller's variables (#2196)", {
  skip_if_suggest_absent("dtplyr")
  k <- 3
  cols <- "aa"
  nm <- "v"
  shift <- 3
  rlang::local_bindings("odd name" = 3)
  lookup <- data.frame(aa = 1:4, bb = 1)
  step <- nested_caller_step(k = 1, nm = "g", `odd name` = 1)
  # rlang writes the index's value into a call it captures itself.
  index <- rlang::new_quosure(
    quote(nrow(dplyr::filter(.SD, .data[[nm]] > k))), environment()
  )
  inner <- function(k) rlang::quo(nrow(dplyr::filter(lookup, aa > k)))
  summaries <- rlang::quos(
    across = sum(dplyr::pull(dplyr::mutate(
      lookup, dplyr::across(dplyr::all_of(cols), ~ .x * k)
    ), aa)),
    if_any = nrow(dplyr::filter(
      lookup, dplyr::if_any(dplyr::all_of(cols), ~ .x > k)
    )),
    index = !!index,
    enclosing = !!inner(2),
    backticks = nrow(dplyr::filter(.SD, v > `odd name`)),
    omitted = nrow(dplyr::filter(lookup[1:3, ], aa >= k)),
    # data.table has a function of this name.
    wrapped = nrow(dplyr::filter(lookup, aa > shift)),
    input = nrow(dplyr::filter(dplyr::filter(lookup, aa > 1), aa < k))
  )
  expect_identical(nested_caller_values(step, summaries), list(
    across = c(30, 30), if_any = c(1L, 1L), index = c(1L, 1L),
    enclosing = c(2L, 2L), backticks = c(1L, 1L), omitted = c(1L, 1L),
    wrapped = c(1L, 1L), input = c(1L, 1L)
  ))
})

test_that("a nested tidyr verb reads the caller's variables (#2196)", {
  skip_if_suggest_absent("dtplyr")
  skip_if_suggest_absent("tidyr")
  k <- 3
  lookup <- data.frame(aa = 1:4)
  expect_identical(
    nested_caller_values(nested_caller_step(k = 1), rlang::quos(
      rows = nrow(tidyr::uncount(lookup, aa + k))
    )),
    list(rows = c(22L, 22L))
  )
})

test_that("a nested verb in a function reads the caller's variables (#2196)", {
  skip_if_suggest_absent("dtplyr")
  # dtplyr reads a function literal only with dplyr attached.
  withr::local_package("dplyr")
  k <- 3
  lookup <- data.frame(aa = 1:4)
  step <- nested_caller_step(k = 1, lookup = data.frame(aa = c(9, 9, 9)))
  summaries <- rlang::quos(
    literal = sum(vapply(
      1:2, function(i) nrow(dplyr::filter(lookup, aa > k)), 1L
    )),
    dplyr::across(
      v, ~ nrow(dplyr::filter(lookup, aa > k)), .names = "lambda"
    ),
    dplyr::across(
      v, function(x, n) n, n = nrow(dplyr::filter(lookup, aa > k)),
      .names = "forwarded"
    )
  )
  expect_identical(nested_caller_values(step, summaries), list(
    literal = c(2L, 2L), lambda = c(1L, 1L), forwarded = c(1L, 1L)
  ))
})

test_that("a nested verb in a share's source reads the caller's (#2196)", {
  skip_if_suggest_absent("dtplyr")
  k <- 3
  out <- dplyr::collect(summarize_with_margins(
    nested_caller_step(k = 1), n = nrow(dplyr::filter(.SD, v >= k)),
    share = share_of_total(n), .grouping = rollup(g), .sort = "last"
  ))
  expect_identical(out$n, c(1L, 2L, 3L))
  expect_equal(out$share, c(1 / 3, 2 / 3, 1))
})

test_that("a nested verb in a `(~ )` lambda reads the caller's (#2197)", {
  skip_if_suggest_absent("dtplyr")
  nested_lookup_values <- nested_lookup_reader()
  share <- rlang::quo(share_of_total(v))
  # jarl-ignore unnecessary_parentheses: Redundant pairs are the input.
  for (source in rlang::exprs(
    across(v, (~ sum(.data$.x) * nrow(dplyr::filter(lookup, aa > k)))),
    across(v, ((~ sum(.data$.x) * nrow(dplyr::filter(lookup, aa > k)))))
  )) {
    expect_identical(nested_lookup_values(source)$v, c(7, 11))
    expect_identical(
      nested_lookup_values(source, p = share)$v, c(7, 11)
    )
  }
})

test_that("a nested verb in a computed lambda reads the caller's (#2196)", {
  skip_if_suggest_absent("dtplyr")
  nested_lookup_values <- nested_lookup_reader()
  lambda <- quote(~ sum(.data$.x) * nrow(dplyr::filter(lookup, aa > k)))
  for (source in rlang::exprs(
    across(v, identity(!!lambda)), across(v, {
      !!lambda
    }), across(v, if (k > 0) !!lambda)
  )) {
    expect_identical(
      nested_lookup_values(source)$v, c(7, 11), info = deparse1(source)
    )
  }
})

test_that("a nested verb in an across() list() reads the caller's (#2197)", {
  skip_if_suggest_absent("dtplyr")
  nested_lookup_values <- nested_lookup_reader()
  share <- rlang::quo(share_of_total(v_a))
  lambda <- quote(~ sum(.x) * nrow(dplyr::filter(lookup, aa > k)))
  literal <- quote(\(x) sum(x) * nrow(dplyr::filter(lookup, aa > k)))
  # jarl-ignore unnecessary_parentheses: Redundant pairs are the input.
  unshared <- rlang::exprs(
    across(v, (list(a = !!lambda))),
    across(v, ((list(a = !!lambda)))),
    across(v, list(a = !!call("(", literal))),
    across(v, (list(a = !!call("(", literal))))
  )
  shared <- rlang::exprs(
    across(v, list(a = !!call("(", lambda))),
    across(v, (list(a = !!call("(", lambda)))),
    across(v, list(a = identity(!!lambda))),
    across(v, list(a = identity(!!literal))),
    across(v, list(b = max, a = identity(!!lambda)))
  )
  for (source in unshared) {
    expect_identical(
      nested_lookup_values(source)$v_a, c(7, 11), info = deparse1(source)
    )
  }
  for (source in c(unshared, shared)) {
    observed <- nested_lookup_values(source, p = share)
    expect_identical(observed$v_a, c(7, 11), info = deparse1(source))
  }
  for (source in rlang::exprs(
    across(v, list(a = !!literal)), across(v, (list(a = !!literal))),
    across(v, list(b = max, a = !!literal))
  )) {
    observed <- nested_lookup_values(source, p = share)
    expect_identical(observed$v_a, c(56, 88), info = deparse1(source))
  }
})

test_that("a nested verb's across() refuses what dtplyr's does (#2196)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  k <- 3
  step <- nested_caller_step(k = 1)
  refused <- rlang::exprs(
    list(a = (\(x) x + k)), list(b = max, a = (\(x) x + k)),
    (list(a = \(x) x + k)), (list(a = ~ .x + k))
  )
  for (input in rlang::exprs(pick(v), .)) {
    for (verb in list(summarize_with_margins, dplyr::summarise)) {
      values <- function(fns) {
        nested_caller_values(step, rlang::quos(
          x = sum(unlist(mutate(!!input, across(v, !!fns))))
        ), verb)
      }
      for (fns in refused) {
        expect_error(
          values(fns), "argument to dtplyr::across() must", fixed = TRUE,
          info = deparse1(fns)
        )
      }
      expect_identical(values(quote(list(a = ~ .x + k)))$x, c(23, 28))
    }
  }
})

test_that("a nested verb's across() functions read the caller's (#2196)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  k <- 3
  f <- function(x) x * 3
  lookup <- data.frame(aa = 1:4)
  step <- nested_caller_step(
    k = 1, f = function(x) x * 100, lookup = data.frame(aa = 1:9)
  )
  expect_identical(
    nested_caller_values(step, rlang::quos(
      literal = sum(pull(mutate(.SD, across(v, list(a = \(x) x * k))), v_a)),
      beside = sum(pull(
        mutate(.SD, across(v, list(a = \(x) x * k)), z = k), v_a
      )),
      any = nrow(filter(.SD, if_any(v, list(\(x) x > k)))),
      all = nrow(filter(.SD, if_all(v, list(\(x) x > k)))),
      name = sum(pull(mutate(.SD, across(v, f)), v)),
      name_entry = sum(pull(mutate(.SD, across(v, list(a = f))), v_a)),
      frame = sum(pull(
        mutate(lookup, across(aa, list(a = \(x) x * k))), aa_a
      )),
      frame_beside = sum(pull(
        mutate(lookup, across(aa, list(a = \(x) x * k)), z = k), aa_a
      )),
      frame_any = nrow(filter(lookup, if_any(aa, list(\(x) x > k)))),
      frame_name = sum(pull(mutate(lookup, across(aa, f)), aa))
    )),
    list(
      literal = c(21, 33), beside = c(21, 33), any = c(1L, 1L),
      all = c(1L, 1L), name = c(21, 33), name_entry = c(21, 33),
      frame = c(30, 30), frame_beside = c(30, 30), frame_any = c(1L, 1L),
      frame_name = c(30, 30)
    )
  )
})

test_that("a nested verb's across() computes from the caller's (#2196)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  k <- 3
  times <- times_by(1)
  up <- function(x, k) x * k
  kit <- list(f = \(x) x * 3, k = 3, cols = "v", names = "{.col}_caller")
  column <- function() "v"
  lookup <- data.frame(aa = 1:4)
  own <- rlang::new_quosure(quote(times(k)), rlang::env(
    globalenv(), k = 2, times = times
  ))
  step <- nested_caller_step(
    k = 1, times = times_by(100),
    up = function(x, k) x * k * 100,
    kit = list(f = \(x) x * 100, k = 1, cols = "g", names = "{.col}_step"),
    column = function() "g", lookup = data.frame(aa = 1:9)
  )
  expect_identical(
    nested_caller_values(step, rlang::quos(
      call = sum(pull(mutate(.SD, across(v, times(k))), v)),
      entry = sum(pull(mutate(.SD, across(v, list(a = times(k)))), v_a)),
      field = sum(pull(mutate(.SD, across(v, kit$f)), v)),
      lambda = sum(pull(mutate(.SD, across(v, ~ up(.x, kit$k))), v)),
      literal = sum(pull(
        mutate(.SD, across(v, list(a = \(x) up(x, kit[["k"]])))), v_a
      )),
      default = sum(pull(mutate(lookup, across(aa, \(x, y = k) x * y)), aa)),
      quosure = sum(pull(mutate(.SD, across(v, !!own)), v)),
      cols = nrow(filter(.SD, if_any(all_of(column()), \(x) x > 3))),
      cols_field = nrow(filter(.SD, if_all(all_of(kit$cols), \(x) x > 3))),
      names = toString(names(
        mutate(.SD, across(v, sum, .names = kit$names))
      ))
    )),
    list(
      call = c(21, 33), entry = c(21, 33), field = c(21, 33),
      lambda = c(21, 33), literal = c(21, 33), default = c(30, 30),
      quosure = c(14, 22), cols = c(1L, 1L), cols_field = c(1L, 1L),
      names = c("v, v_caller", "v, v_caller")
    )
  )
})

test_that("an across() in a nested verb's `$` reads the step's (#2196)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  k <- 3
  f <- function(x) x * 3
  step <- nested_caller_step(k = 1, f = function(x) x * 100)
  expect_identical(
    nested_caller_values(step, rlang::quos(
      dollar = sum(pull(mutate(.SD, z = across(v, f)$v), z)),
      bracket = sum(pull(mutate(.SD, z = across(v, f)[["v"]]), z)),
      distinct = sum(pull(
        mutate(.SD, z = n_distinct(across(v, function(x) x > k * 2))), z
      ))
    )),
    list(dollar = c(700, 1100), bracket = c(700, 1100), distinct = c(6L, 2L))
  )
})

test_that("a nested `(across)()` leaves a call's head to the step (#2196)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  k <- 3
  times <- times_by(1)
  step <- nested_caller_step(k = 1, times = times_by(100))
  expect_identical(
    nested_caller_values(step, rlang::quos(
      w = sum(pull(mutate(.SD, (across)(v, times(k))), v))
    )),
    list(w = c(2100, 3300))
  )
})

test_that("a quosure in a nested across() keeps its own names (#2196)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  cfg <- list(min = 3)
  own <- rlang::new_quosure(quote(times(cfg$min)), rlang::env(
    globalenv(), cfg = list(min = 2), times = times_by(1)
  ))
  step <- nested_caller_step(cfg = list(min = 1))
  expect_identical(
    nested_caller_values(step, rlang::quos(
      w = sum(pull(mutate(.SD, across(v, !!own), z = cfg$min), z))
    )),
    list(w = c(3, 2))
  )
})

test_that("a nested verb's own names come before the caller's (#2196)", {
  skip_if_suggest_absent("dtplyr")
  # dtplyr reads a function literal only with dplyr attached.
  withr::local_package("dplyr")
  k <- 3
  v <- 100
  g <- "caller"
  lookup <- data.frame(aa = 1:4)
  expect_identical(
    nested_caller_values(nested_caller_step(k = 1), rlang::quos(
      column = nrow(dplyr::filter(data.frame(k = 1:5), k > 4)),
      formal = sum(vapply(
        1:2, function(k) nrow(dplyr::filter(lookup, aa > k)), 1L
      )),
      assigned = nrow(dplyr::filter({
        k <- 2
        lookup
      }, aa > k)),
      step_column = nrow(dplyr::filter(lookup, aa > min(v))),
      step_key = nrow(dplyr::filter(lookup, g[1] == "a"))
    )),
    list(
      column = c(1L, 1L), formal = c(5L, 5L), assigned = c(2L, 2L),
      step_column = c(3L, 1L), step_key = c(4L, 0L)
    )
  )
  expect_identical(c(k, v), c(3, 100))
  expect_identical(g, "caller")
})

test_that("a nested verb in a data.table's `[` reads the step first (#2196)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  k <- 3
  v <- 100
  lookup <- data.table::data.table(aa = 1:4)
  data <- data.frame(g = c("a", "b"), v = c(1, 3), fcoalesce = 1)
  summaries <- rlang::quos(
    step_column = lookup[TRUE, nrow(dplyr::filter(.SD, aa > min(v)))],
    formal = sum(vapply(
      1:2, function(k) lookup[TRUE, nrow(dplyr::filter(.SD, aa > k))], 1L
    )),
    caller = lookup[TRUE, nrow(dplyr::filter(.SD, aa > k))],
    named = nrow(dplyr::filter(lookup, aa > k, max(fcoalesce) == 1)),
    named_formal = vapply(
      1, function(fcoalesce) nrow(dplyr::filter(lookup, aa > k)), 1L
    )
  )
  expected <- list(
    step_column = c(3L, 1L), formal = c(5L, 5L), caller = c(1L, 1L),
    named = c(1L, 1L), named_formal = c(1L, 1L)
  )
  step <- local({
    k <- 1
    dtplyr::lazy_dt(data)
  })
  expect_identical(nested_caller_values(step, summaries), expected)
  inside <- data.table::data.table(one = 1)[, {
    step <- local({
      k <- 1
      dtplyr::lazy_dt(data)
    })
    list(list(nested_caller_values(step, summaries)))
  }]
  expect_identical(inside[[1L]][[1L]], expected)
})

test_that("a nested verb leaves a name dtplyr does not write (#2196)", {
  skip_if_suggest_absent("dtplyr")
  # dtplyr reads a function literal only with dplyr attached.
  withr::local_package("dplyr")
  k <- 3
  many <- 1:3
  above <- function(x) x > 3
  cfg <- list(min = 3)
  lookup <- data.frame(aa = 1:4)
  nm <- "other"
  # dtplyr writes `TRUE` and `FALSE` for them.
  rlang::local_bindings(T = FALSE, F = 9)
  # dtplyr writes `.SD` for one it translates (#2157).
  . <- data.frame(x = 1:3)
  step <- nested_caller_step(
    k = 1, many = 1, cfg = list(min = 1), nm = "min", . = 1,
    above = function(x) x > 1, str_glue = glue::glue
  )
  summaries <- rlang::quos(
    pronoun = nrow(dplyr::filter(.SD, v > .env$k)),
    dollar = nrow(dplyr::filter(.SD, v > cfg$min)),
    bracket = nrow(dplyr::filter(.SD, v > cfg[["min"]])),
    bracket_name = nrow(dplyr::filter(.SD, v > cfg[[nm]])),
    distinct = nrow(dplyr::filter(.SD, v > dplyr::n_distinct(many))),
    glue = nrow(dplyr::filter(
      .SD, v > as.numeric(glue::glue("{x}", x = k))
    )),
    str_glue = nrow(dplyr::filter(
      .SD, v > as.numeric(str_glue("{x}", x = k))
    )),
    head = nrow(dplyr::filter(.SD, above(v))),
    object = nrow(dplyr::filter(.SD, (!!function(x, y) x > y)(v, k))),
    default = nrow(dplyr::filter(.SD, vapply(
      v, function(x, y = k) x > y, NA
    ))),
    true = nrow(dplyr::filter(lookup, aa > 1 & !!rlang::sym("T"))),
    false = nrow(dplyr::filter(lookup, aa > !!rlang::sym("F"))),
    dot = nrow(dplyr::filter(lookup, aa > NROW(.))),
    dplyr::across(
      v, list(as_written = function(x) {
        nrow(dplyr::filter(data.frame(aa = 1:4), aa > k))
      })
    )
  )
  expect_identical(nested_caller_values(step, summaries), list(
    pronoun = c(2L, 2L), dollar = c(2L, 2L), bracket = c(2L, 2L),
    bracket_name = c(2L, 2L),
    distinct = c(2L, 2L), glue = c(2L, 2L), str_glue = c(2L, 2L),
    head = c(2L, 2L), object = c(2L, 2L), default = c(2L, 2L),
    true = c(3L, 3L), false = c(4L, 4L), dot = c(3L, 3L),
    v_as_written = c(3L, 3L)
  ))
})

test_that("a nested verb takes `...` from where the step was made (#2196)", {
  skip_if_suggest_absent("dtplyr")
  above <- function(data, ...) {
    step <- dtplyr::lazy_dt(data)
    nested_caller_values(step, rlang::quos(w = nrow(dplyr::filter(.SD, ...))))
  }
  data <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
  expect_identical(above(data, v > 1), list(w = c(1L, 1L)))
})

test_that("a nested verb leaves data.table's own names to it (#2196)", {
  skip_if_suggest_absent("dtplyr")
  .BY <- 3 # nolint: object_name_linter. data.table fixes the name.
  expect_error(
    dplyr::collect(summarize_with_margins(
      nested_caller_step(), w = nrow(dplyr::filter(.SD, v > .BY))
    )),
    "object '.BY' not found", fixed = TRUE
  )
})

test_that("a nested verb in an injected quosure reads its variables (#2196)", {
  skip_if_suggest_absent("dtplyr")
  k <- 3
  verb <- rlang::new_quosure(
    quote(nrow(dplyr::filter(lookup, aa > k))),
    rlang::env(globalenv(), k = 1, lookup = data.frame(aa = 1:9))
  )
  expect_identical(
    nested_caller_values(
      nested_caller_step(k = 5), rlang::quos(w = !!verb + k)
    ),
    list(w = c(11, 11))
  )
})

test_that("a nested filter() leaves a global variable to data.table (#2196)", {
  skip_if_suggest_absent("dtplyr")
  rlang::local_bindings(marginplyr_test_k = 3, .env = globalenv())
  step <- nested_caller_step(marginplyr_test_k = 1)
  expr <- quote(nrow(dplyr::filter(.SD, v > marginplyr_test_k)))
  envs <- list(globalenv(), rlang::env(globalenv(), . = 1))
  for (env in envs) {
    summary <- list(w = rlang::new_quosure(expr, env))
    expect_identical(
      nested_caller_values(step, summary), list(w = c(2L, 2L))
    )
  }
})

test_that("a nested verb reads a variable when the verb is called (#2196)", {
  skip_if_suggest_absent("dtplyr")
  step <- nested_caller_step()
  queries <- list()
  for (k in 1:3) {
    queries[[k]] <- summarize_with_margins(
      step, w = nrow(dplyr::filter(.SD, v > k)), .by = g, .sort = "last"
    )
  }
  expect_identical(
    lapply(queries, function(query) dplyr::collect(query)$w),
    list(c(2L, 2L), c(1L, 2L), c(1L, 1L))
  )
})

test_that("a nested verb that assigns your variable is given none (#2196)", {
  skip_if_suggest_absent("dtplyr")
  rlang::local_options(lifecycle_verbosity = "error")
  step <- dtplyr::lazy_dt(
    data.frame(g = c("a", "a", "a", "b", "b"), v = c(1, 2, 4, 8, 3))
  )
  n <- 0
  body <- nested_caller_values(step, rlang::quos(
    w = nrow(dplyr::filter(.SD, vapply(v, function(z) {
      n <<- n + 1
      z > n
    }, NA)))
  ))
  expect_identical(list(body$w, n), list(c(1L, 1L), 5))
  n <- 0
  default <- nested_caller_values(step, rlang::quos(
    w = nrow(dplyr::filter(.SD, vapply(v, function(z, m = {
      n <<- n + 1
      n
    }) {
      z > m && z > n
    }, NA)))
  ))
  expect_identical(list(default$w, n), list(c(1L, 1L), 5))
  n <- 0
  counted <- rlang::quo({
    n <<- n + 1
    TRUE
  })
  injected <- nested_caller_values(step, rlang::quos(
    w = nrow(dplyr::filter(.SD, !!counted, v > n))
  ))
  expect_identical(list(injected$w, n), list(c(2L, 2L), 2))
  k <- 3
  n <- 0
  apart <- nested_caller_values(nested_caller_step(k = 1, n = 0), rlang::quos(
    w = nrow(dplyr::filter(.SD, {
      n <<- n + 1
      v > k
    }))
  ))
  expect_identical(list(apart$w, n), list(c(2L, 2L), 0))
  inner <- nested_caller_values(nested_caller_step(k = 1, n = 0), rlang::quos(
    w = nrow(dplyr::filter(dplyr::filter(.SD, {
      n <<- n + 1
      TRUE
    }), v > k))
  ))
  expect_identical(list(inner$w, n), list(c(2L, 2L), 0))
})

test_that("a nested verb that assigns its own variable reads `k` (#2196)", {
  skip_if_suggest_absent("dtplyr")
  k <- 3
  step <- nested_caller_step(k = 1)
  summaries <- rlang::quos(
    w = nrow(dplyr::filter(.SD, {
      total <- 0
      lapply(1:2, function(j) {
        total <<- total + j
      })
      v > total - 3 + k
    }))
  )
  expect_identical(nested_caller_values(step, summaries), list(w = c(1L, 1L)))
})

test_that("a nested verb's `<<-` is read by what it assigns (#2196)", {
  skip_if_suggest_absent("dtplyr")
  bound <- rlang::env(rlang::env(globalenv(), k = 3, n = 0, `odd name` = 0))
  unreached <- function(assignment) {
    rlang::new_quosure(rlang::expr(nrow(dplyr::filter(.SD, {
      if (FALSE) !!assignment
      v > k
    }))), bound)
  }
  step <- nested_caller_step(k = 1)
  own <- lapply(c(
    call = "f() <<- 1", empty = "f(, 1) <<- 1", none = "`<<-`()",
    empty_target = "`<<-`(, 1)"
  ), str2lang)
  own$object <- rlang::call2("<<-", rlang::expr((!!new.env())$a), 1)
  caller <- lapply(c(
    part = "names(n)$a <<- 1", string = "'n' <<- 1",
    quoted = "`odd name` <<- 1", within = "own <<- n <<- 1"
  ), str2lang)
  expect_identical(
    nested_caller_values(step, lapply(c(own, caller), unreached)),
    c(
      lapply(own, function(assignment) c(1L, 1L)),
      lapply(caller, function(assignment) c(2L, 2L))
    )
  )
  query <- summarize_with_margins(
    step, w = nrow(dplyr::filter(.SD, !!own$call)), .by = "g"
  )
  cnd <- expect_error(dplyr::collect(query))
  expect_match(conditionMessage(cnd$parent), "assignment", fixed = TRUE)
})

test_that("a nested verb's `<<-` does not assign a locked binding (#2196)", {
  skip_if_suggest_absent("dtplyr")
  unlocked <- rlang::env(globalenv(), k = 3, count = 1)
  locked <- rlang::env(unlocked, count = 1)
  lockBinding("count", locked)
  step <- nested_caller_step(k = 1)
  own <- rlang::expr(nrow(dplyr::filter(.SD, {
    count <- 0
    n <- 0
    lapply(1:2, function(j) {
      count <<- count + j
      n <<- j
    })
    v > count - 3 + k
  })))
  expect_identical(
    nested_caller_values(step, list(
      nearest = rlang::new_quosure(own, locked),
      parent = rlang::new_quosure(own, rlang::env(locked)),
      behind = rlang::new_quosure(own, rlang::env(locked, count = 1)),
      other = rlang::new_quosure(own, rlang::env(locked, n = 1)),
      unseen = rlang::new_quosure(rlang::expr(nrow(dplyr::filter(.SD, {
        assign("count", 3, inherits = TRUE)
        v > count
      }))), unlocked)
    )),
    list(
      nearest = c(1L, 1L), parent = c(1L, 1L), behind = c(2L, 2L),
      other = c(2L, 2L), unseen = c(1L, 1L)
    )
  )
  beside <- eval(
    quote(dtplyr::lazy_dt(data.frame(g = c("a", "b"), v = c(4, 1)))), locked
  )
  query <- summarize_with_margins(beside, w = !!rlang::new_quosure(
    rlang::expr(nrow(dplyr::filter(.SD, {
      count <<- 5
      v > k
    }))), rlang::env(locked)
  ), .by = "g")
  cnd <- expect_error(dplyr::collect(query))
  expect_match(conditionMessage(cnd$parent), "locked", fixed = TRUE)
})

test_that("a nested verb needs only the variables it reads (#2196)", {
  skip_if_suggest_absent("dtplyr")
  unread <- function(step, k) {
    nested_caller_values(step, rlang::quos(
      w = nrow(dplyr::filter(data.frame(k = 1:5), k > 3))
    ))
  }
  read <- function(step, k) {
    nested_caller_values(step, rlang::quos(
      w = nrow(dplyr::filter(.SD, v > k))
    ))
  }
  step <- nested_caller_step(k = 1)
  expect_identical(unread(step), list(w = c(2L, 2L)))
  expect_identical(unread(step, stop("no value")), list(w = c(2L, 2L)))
  cnd <- expect_error(read(step))
  expect_match(conditionMessage(cnd$parent), "missing", fixed = TRUE)
  cnd <- expect_error(suppressWarnings(read(step, stop("no value"))))
  expect_match(conditionMessage(cnd$parent), "no value", fixed = TRUE)
})

test_that("a nested verb reads no variable for a quosure in it (#2196)", {
  skip_if_suggest_absent("dtplyr")
  read <- FALSE
  own <- rlang::new_quosure(quote(v > k), rlang::env(globalenv(), k = 2))
  summarize <- function(step, k) {
    nested_caller_values(step, rlang::quos(
      w = nrow(dplyr::filter(.SD, !!own))
    ))
  }
  expect_identical(
    summarize(nested_caller_step(), {
      read <- TRUE
      3
    }),
    list(w = c(1L, 2L))
  )
  expect_false(read)
})

test_that("a nested verb leaves no variable behind (#2196)", {
  skip_if_suggest_absent("dtplyr")
  # dtplyr reads a function literal only with dplyr attached.
  withr::local_package("dplyr")
  only_here <- 3
  one <- 1
  lookup <- data.frame(aa = 1:4)
  expect_identical(
    nested_caller_values(nested_caller_step(), rlang::quos(
      returned = {
        rows <- nrow(dplyr::filter(.SD, v > only_here))
        c(rows, exists("only_here"))[2L]
      },
      failed = tryCatch(
        nrow(dplyr::filter(.SD, stop(only_here))),
        error = function(cnd) exists("only_here")
      ),
      nested = nrow(dplyr::filter(
        dplyr::filter(lookup, aa > one), aa < only_here
      )),
      recursive = {
        above <- function(depth) {
          if (depth == 0) return(0L)
          nrow(dplyr::filter(lookup, aa > above(depth - 1)))
        }
        above(3)
      }
    )),
    list(
      returned = c(0L, 0L), failed = c(FALSE, FALSE), nested = c(1L, 1L),
      recursive = c(4L, 4L)
    )
  )
})

test_that("a time limit ends the read of a caller's variable (#2196)", {
  skip_if_suggest_absent("dtplyr")
  summarize <- function(step, k) {
    summarize_with_margins(
      step, w = nrow(dplyr::filter(.SD, v > k)), .by = g
    )
  }
  step <- nested_caller_step(k = 1)
  cnd <- catch_time_limited(summarize(step, expire_time_limit()))
  expect_true(is_time_limit_error(cnd))
})

# data.table's GForce check reads a call that is a whole summary, or the whole
# body of a lambda, where the summaries name a column of the step, as `v` does.
test_that("a nested operation can be the whole of a summary (#2220)", {
  skip_if_suggest_absent("dtplyr")
  other <- data.frame(v = c(9, 8, 7))
  step <- nested_caller_step()
  pulled <- rlang::quo(dplyr::pull(dplyr::summarise(other, z = max(v)), z))
  expect_identical(
    nested_caller_values(step, list(w = pulled)), list(w = c(9, 9))
  )
  expect_identical(
    nested_caller_values(step, list(s = rlang::quo(sum(v)), w = pulled)),
    list(s = c(7, 11), w = c(9, 9))
  )
  split <- rlang::quo(dplyr::group_split(dplyr::filter(other, v > 8), v))
  expect_identical(
    lapply(nested_caller_values(step, list(w = split))$w, as.list),
    list(list(v = 9), list(v = 9))
  )
  lambda <- rlang::quo(dplyr::across(
    v, ~ dplyr::pull(dplyr::filter(other, v > 8), v)
  ))
  expect_identical(
    nested_caller_values(step, list(lambda)), list(v = c(9, 9))
  )
})

test_that("a whole summary reads the variables of a function (#2220)", {
  skip_if_suggest_absent("dtplyr")
  step <- nested_caller_step(limit = 7)
  summarize_above <- function(limit) {
    other <- data.frame(v = c(9, 8, 7))
    nested_caller_values(step, rlang::quos(
      w = dplyr::pull(dplyr::filter(other, v > limit), v), s = sum(v)
    ))
  }
  expect_identical(summarize_above(8), list(w = c(9, 9), s = c(7, 11)))
})

# magrittr fixes the pipe's name, and its infix spelling is what the rewrite
# reads.
# nolint start: object_name_linter, pipe_consistency_linter.
test_that("a summary with an injected quosure signals no deprecation (#2220)", {
  rlang::local_options(lifecycle_verbosity = "error")
  `%>%` <- magrittr::`%>%`
  # A quosure can also be the head of the call on the pipe's right.
  size <- rlang::quo(function(x, ...) length(x))
  expect_identical(
    summarize_with_margins(
      data.frame(g = c("a", "a", "b"), v = 1:3), n = v %>% (!!size)(NULL),
      .by = g
    )$n,
    c(2L, 1L)
  )
  skip_if_suggest_absent("dtplyr")
  other <- data.frame(v = c(9, 8, 7))
  right <- rlang::quo(nrow())
  expect_identical(
    nested_caller_values(
      nested_caller_step(`%>%` = `%>%`),
      list(w = rlang::quo(other %>% !!right))
    ),
    list(w = c(3L, 3L))
  )
})
# nolint end
