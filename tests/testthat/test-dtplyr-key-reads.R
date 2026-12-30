dtplyr_key_read_data <- function() {
  data.frame(
    g = c("a", "a", "b"), h = c("x", "y", "x"), v = c(1, 2, 4),
    i = c(1L, 2L, 4L)
  )
}

test_that("dtplyr refuses a held key read that is not one value per group", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr_key_read_data()
  inputs <- list(
    plain = list(data = function() dtplyr::lazy_dt(data), by = list(
      list(.by = quote(g)),
      list(.by = quote(g), .grouping = quote(rollup(h))),
      list(.grouping = quote(cube(g, h)))
    )),
    grouped = list(
      data = function() dplyr::group_by(dtplyr::lazy_dt(data), g),
      by = list(list(), list(.grouping = quote(rollup(h))))
    ),
    derived = list(
      data = function() dplyr::mutate(dtplyr::lazy_dt(data), w = v * 2),
      by = list(list(.by = quote(g), .grouping = quote(rollup(h))))
    )
  )
  reads <- list(
    quote(paste0(g, "!")), quote(nchar(g)), quote(toupper(g)),
    quote(paste0(.data$g, "!"))
  )
  for (input in names(inputs)) {
    for (grouping in inputs[[input]]$by) {
      for (read in reads) {
        for (sort in c("none", "first")) {
          info <- paste(input, deparse(read), sort)
          query <- rlang::inject(summarize_with_margins(
            inputs[[input]]$data(), s = sum(v), x = !!read, !!!grouping,
            .sort = sort
          ))
          cnd <- expect_error(
            dplyr::collect(query),
            class = "marginplyr_key_read_cardinality_error", info = info
          )
          expect_identical(cnd$summary, "x", info = info)
        }
      }
    }
  }
})

test_that("dtplyr refuses a held key read in a top-level across() lambda", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr_key_read_data()
  # The summary is named as the caller wrote it: by its name where it has one.
  cases <- list(
    list(
      call = rlang::exprs(across(v, ~ paste0(g, .x)), .by = g),
      summary = "across(v, ~paste0(g, .x))"
    ),
    list(
      call = rlang::exprs(
        s = sum(v), across(v, ~ paste0(g, .x)), .by = g, .grouping = rollup(h)
      ),
      summary = "across(v, ~paste0(g, .x))"
    ),
    list(
      call = rlang::exprs(
        across(v, list(sum = sum, key = ~ paste0(g, .x))), .by = g
      ),
      summary = "across(v, list(sum = sum, key = ~paste0(g, .x)))"
    ),
    list(
      call = rlang::exprs(x = across(v, ~ paste0(g, .x)), .by = g),
      summary = "x"
    )
  )
  for (case in cases) {
    query <- rlang::inject(
      summarize_with_margins(dtplyr::lazy_dt(data), !!!case$call)
    )
    cnd <- expect_error(
      dplyr::collect(query),
      class = "marginplyr_key_read_cardinality_error",
      info = deparse(case$call)
    )
    expect_identical(cnd$summary, case$summary, info = deparse(case$call))
  }
})

# Expects each summary, written as `summarize_with_margins()` takes it, to be
# refused by `name` under `.by` alone and beside a `rollup()`.
expect_key_read_refusals <- function(cases) {
  data <- dtplyr_key_read_data()
  for (case in cases) {
    for (grouping in list(
      list(.by = quote(g)), list(.by = quote(g), .grouping = quote(rollup(h)))
    )) {
      query <- rlang::inject(summarize_with_margins(
        dtplyr::lazy_dt(data), s = sum(.data$v), !!!case$dots, !!!grouping
      ))
      cnd <- expect_error(
        dplyr::collect(query),
        class = "marginplyr_key_read_cardinality_error",
        info = deparse(case$dots)
      )
      expect_identical(cnd$summary, case$name, info = deparse(case$dots))
      expect_true(
        rlang::is_call(conditionCall(cnd), "summarize_with_margins"),
        info = deparse(case$dots)
      )
    }
  }
}

test_that("a `~` lambda's column is no read of a dtplyr key of its name", {
  skip_if_suggest_absent("dtplyr")
  # dtplyr errors for a nested `function` in a lambda unless dplyr is attached.
  if (!"package:dplyr" %in% search()) {
    suppressPackageStartupMessages(library("dplyr", character.only = TRUE))
    withr::defer(detach("package:dplyr", unload = FALSE))
  }
  data <- data.frame(
    k = c("a", "a", "b"), v = c(1, 2, 4), i = c(1L, 2L, 4L)
  )
  # `%p` is the key's name, which the lambda gives the column too. `total` is
  # what `rollup()` adds to the rows of `.by`.
  cases <- list(
    list(
      dot = "across(v, ~ paste0(%p, '!'))",
      by = c("1!", "2!", "4!"), total = c("1!", "2!", "4!")
    ),
    list(
      dot = "across(v, list(a = max, b = ~ paste0(.data$%p, '!')))",
      by = c("1!", "2!", "4!"), total = c("1!", "2!", "4!")
    ),
    list(
      dot = "across(v, ~ sapply(1:2, function(y) sum(%p)))",
      by = c(3, 3, 4, 4), total = c(7, 7)
    ),
    list(
      dot = "x = if_any(c(v, i), ~ %p > 1)",
      by = c(FALSE, TRUE, TRUE), total = c(FALSE, TRUE, TRUE)
    ),
    list(
      dot = "x = if_all(c(v, i), list(~ %p > 1))",
      by = c(FALSE, TRUE, TRUE), total = c(FALSE, TRUE, TRUE)
    ),
    list(
      dot = "x = unlist(dplyr::across(v, ~ %p * 2))",
      by = c(2, 4, 8), total = c(2, 4, 8)
    ),
    list(
      dot = "x = unlist(across(v, list(sum, ~ %p * 2)))",
      # The sum is recycled to the rows of the group.
      by = c(3, 3, 2, 4, 4, 8), total = c(7, 7, 7, 2, 4, 8)
    ),
    list(
      dot = "x = unlist(!!rlang::quo(across(.fns = ~ %p * 2, v)))",
      by = c(2, 4, 8), total = c(2, 4, 8)
    ),
    # dtplyr errors for a bare `.x` of a lambda in parentheses.
    list(
      dot = "x = unlist(across(v, (~ .data$%p * 2)))",
      by = c(2, 4, 8), total = c(2, 4, 8)
    ),
    # A check would take `median()` out of GForce, and data.table would then
    # refuse the integer beside the double.
    list(dot = "across(i, ~ median(%p))", by = c(1.5, 4), total = 2),
    # data.table names the columns of the Grand total's one row otherwise.
    list(dot = "across(v, ~ matrix(%p, nrow = 1))", by = c(1, 2, 4))
  )
  for (key in c(".x", ".")) {
    lazy <- dtplyr::lazy_dt(stats::setNames(data, c(key, "v", "i")))
    for (case in cases) {
      dot <- gsub("%p", key, case$dot, fixed = TRUE)
      values <- function(grouping) {
        result <- dplyr::collect(eval(parse(text = sprintf(
          "summarize_with_margins(lazy, %s, %s)", dot, grouping
        ))))
        sort(as.vector(result[[ncol(result)]]))
      }
      expect_equal(values(sprintf(".by = %s", key)), sort(case$by), info = dot)
      if (!is.null(case$total)) {
        expect_equal(
          values(sprintf(".grouping = rollup(%s)", key)),
          sort(c(case$by, case$total)), info = dot
        )
      }
    }
  }
})

test_that("dtplyr checks other reads of a key named `.x`", {
  skip_if_suggest_absent("dtplyr")
  lazy <- dtplyr::lazy_dt(data.frame(.x = c("a", "a", "b"), v = c(1, 2, 4)))
  dots <- rlang::exprs(
    across(v, ~ paste0(.data[[".x"]], .x)),
    unlist(across(v, ~ paste0(.data[[".x"]], .x))),
    across(v, list(function(z) paste0(.x, "!"))),
    unlist(across(v, list(function(z) paste0(.x, "!")))),
    across(v, paste0, .x),
    unlist(across(v, paste0, .x)),
    paste0(.x, "!"),
    vapply(v, rlang::as_function(~ .x * 2), 0)
  )
  for (dot in dots) {
    expect_error(
      dplyr::collect(summarize_with_margins(lazy, !!dot, .by = .x)),
      class = "marginplyr_key_read_cardinality_error",
      info = rlang::as_label(dot)
    )
  }
  observed <- dplyr::collect(summarize_with_margins(
    lazy, x = sum(vapply(v, rlang::as_function(~ .x * 2), 0)), .by = .x
  ))
  expect_equal(observed$x, c(6, 8))
})

test_that("dtplyr refuses a held key read whose first extent alone is one", {
  skip_if_suggest_absent("dtplyr")
  expect_key_read_refusals(list(
    list(dots = rlang::exprs(x = t(g)), name = "x"),
    list(dots = rlang::exprs(x = rbind(g)), name = "x"),
    list(dots = rlang::exprs(x = matrix(g, nrow = 1)), name = "x"),
    list(
      dots = rlang::exprs(x = matrix(paste0(g, "!"), nrow = 1)), name = "x"
    ),
    list(
      dots = rlang::exprs(across(v, ~ t(paste0(.x, g)))),
      name = "across(v, ~t(paste0(.x, g)))"
    ),
    list(
      dots = rlang::exprs(across(v, ~ matrix(g, nrow = 1))),
      name = "across(v, ~matrix(g, nrow = 1))"
    )
  ))
  # A data frame of one column has a length of one.
  expect_error(
    dplyr::collect(summarize_with_margins(
      dtplyr::lazy_dt(dtplyr_key_read_data()), x = data.frame(a = g), .by = g
    )),
    class = "marginplyr_key_read_cardinality_error"
  )
  # A matrix of one element is one value.
  observed <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(dtplyr_key_read_data()), x = matrix(max(g), 1, 1), .by = g
  ))
  expect_identical(as.vector(observed$x), c("a", "b"))
})

test_that("dtplyr refuses first() or last() of more than a held column", {
  skip_if_suggest_absent("dtplyr")
  # dplyr is not attached here, and data.table evaluates these calls as written.
  expect_key_read_refusals(list(
    list(dots = rlang::exprs(x = dplyr::first(list(g))), name = "x"),
    list(dots = rlang::exprs(x = dplyr::last(list(g))), name = "x"),
    list(dots = rlang::exprs(x = dplyr::first(list(.data$g))), name = "x"),
    list(dots = rlang::exprs(x = dplyr::first(t(g))), name = "x"),
    list(
      dots = rlang::exprs(x = dplyr::first(list(v = list(g))$v)), name = "x"
    ),
    list(
      dots = rlang::exprs(x = dplyr::first(!!rlang::quo(list(g)))), name = "x"
    ),
    list(
      dots = rlang::exprs(x = dplyr::first(lapply(v, paste, g))), name = "x"
    ),
    list(
      dots = rlang::exprs(across(v, ~ dplyr::first(list(g)))),
      name = "across(v, ~dplyr::first(list(g)))"
    )
  ))
})

test_that("dtplyr refuses a held key read in a literal in across()'s list()", {
  skip_if_suggest_absent("dtplyr")
  case <- function(dot) {
    list(dots = list(dot), name = rlang::as_label(dot))
  }
  expect_key_read_refusals(lapply(rlang::exprs(
    across(v, list(a = function(x) paste0(max(x), g))),
    across(v, list(m = max, function(x) paste0(max(x), g))),
    across(v, list(a = function(x) {
      # The explicit return() is what the case tests.
      return(paste0(max(x), g)) # nolint: return_linter.
    })),
    across(v, list(a = function(x) {
      if (max(x) > 0) return(g)
      "none"
    })),
    across(v, list(a = function(x, y) paste0(max(x), g, y), m = max), 2),
    across(
      c(v, i), list(m = max, a = function(x) paste0(max(x), g)),
      .names = "{.fn}_{.col}"
    )
  ), case))
  # dtplyr reads `list()` by its name, so a caller's `list` hides no entry.
  caller <- rlang::env(list = function(...) base::list(...))
  expect_key_read_refusals(lapply(rlang::exprs(
    across(v, list(a = function(x) paste0(max(x), g))),
    across(v, list(a = ~ paste0(max(.x), g)))
  ), function(dot) case(rlang::new_quosure(dot, caller))))
})

test_that("a checked literal in across()'s list() computes as written", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr_key_read_data()
  # dtplyr rewrites `.x` and `.` throughout a `~` lambda, so each literal has
  # to reach data.table outside one.
  .x <- "caller"
  for (dot in rlang::exprs(
    across(v, list(a = function(x) paste0(max(x), max(g)), m = max)),
    across(v, list(a = function(x) {
      paste0(max(g), sum(vapply(x, function(.x) .x * 2, 1)))
    })),
    across(v, list(a = function(.) paste0(g[[1]], sum(.)))),
    across(v, list(a = function(x) {
      max((g))
    })),
    across(v, list(a = function(x) {
      paste0(unique(g), deparse(substitute(x)))
    })),
    across(v, list(a = function(x) paste(deparse(match.call()$x), max(g)))),
    across(v, list(a = function(x) paste(deparse(sys.call()[[2]]), max(g)))),
    across(v, list(a = function(x) paste("v" %in% ls(parent.frame()), max(g)))),
    across(v, list(a = function(x, y) paste0(max(g), sum(x), y), m = max), 2),
    across(v, list(a = function(x, ...) paste0(max(g), sum(x), ...)), .x),
    across(v, list(a = function(x, g = "k") paste0(x, g))),
    across(v, list(a = function(x) {
      for (g in NULL) 1
      max(x)
    })),
    across(
      c(v, i), list(m = max, a = function(x) paste0(max(x), max(g))),
      .names = "{.fn}_{.col}"
    )
  )) {
    native <- dplyr::collect(rlang::inject(
      dplyr::summarise(dtplyr::lazy_dt(data), !!dot, .by = g)
    ))
    observed <- dplyr::collect(rlang::inject(
      summarize_with_margins(dtplyr::lazy_dt(data), !!dot, .by = g)
    ))
    expect_equal(
      as.data.frame(observed), as.data.frame(native), info = deparse(dot)
    )
  }
})

test_that("a literal outside list() reads its caller's name on dtplyr", {
  skip_if_suggest_absent("dtplyr")
  g <- "caller"
  # `t` has data.table supply `g` to the summaries beside it.
  observed <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(dtplyr_key_read_data()),
    t = max(g), across(v, function(x) paste0(length(x), max(g))), .by = g
  ))
  expect_identical(observed$v, c("2caller", "1caller"))
})

test_that("a function given a key through `...` keeps its own `.x` and `.`", {
  skip_if_suggest_absent("dtplyr")
  # dtplyr translates a forwarded `function` literal only where dplyr is
  # attached.
  withr::local_package("dplyr")
  data <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 3))
  # What `n_distinct()` reads below.
  . <- c(5, 5, 5)
  nothing <- NULL
  sep <- "-"
  one <- 1
  dots <- rlang::quos(
    across(v, \(x, k) paste0(max(k), sum(sapply(1:3, \(.x) .x))), k = g),
    across(v, \(x, k) paste0(max(k), sum(sapply(1:3, \(.) .))), k = g),
    across(v, \(x, k) paste0(max(k), rlang::as_function(~ .x)(4)), k = g),
    across(v, list(a = \(x, k) paste0(max(k), sapply(1, \(.x) .x))), k = g),
    across(v, \(.x, k) paste0(max(k), sum(.x)), k = g),
    across(v, \(., k) paste0(max(k), sum(.)), k = g),
    across(v, \(x, .x) paste0(max(.x)), .x = g),
    across(v, \(x, .) paste0(max(.)), g),
    across(v, \(x, k) max(as.matrix(k)[1, ]), k = g),
    across(v, \(x, k) max(k), k = !!rlang::quo(toupper(g))),
    across(v, \(x, k, n) paste0(max(k), n), k = g, n = !!rlang::quo("z")),
    across(v, \(x, k) max(k), k = sapply(g, \(.x) .x)),
    across(v, \(x, k) max(k), k = sapply(!!rlang::quo(g), \(.x) .x)),
    across(
      # The magrittr pipe reads the `.` this tests.
      v, \(x, k) max(k) %>% paste0(., "!"), # nolint: pipe_consistency_linter.
      k = g
    ),
    across(v, \(x, k, n) paste0(max(k), n), k = g, n = nrow(.)),
    across(
      v, \(x, k, n) paste0(max(k), n), k = g, n = !!rlang::quo(nrow(.))
    ),
    across(
      v, \(x, k, n) paste0(max(k), n), k = g, n = sapply(1, \(z) nrow(.))
    ),
    across(
      v, \(x, k, n) paste0(max(k), n), k = g,
      # The magrittr pipe reads the `.` this tests.
      n = nrow(.) %>% sum(1) # nolint: pipe_consistency_linter.
    ),
    across(
      v, \(x, k, n) paste0(max(k), sum(n)), k = g,
      n = case_when(v > 1 ~ nrow(.), TRUE ~ 0L)
    ),
    across(
      v, \(x, k, n) paste0(max(k), sum(n)), k = g,
      n = case_match(v, 1 ~ nrow(.), .default = 0L)
    ),
    # dtplyr leaves the arguments of `n_distinct()` as written.
    across(v, \(x, k, n) paste0(max(k), n), k = g, n = n_distinct(c(., 9))),
    # The caller's variable or quosure in an argument of a call whose arguments
    # dtplyr leaves as written (#2156).
    across(v, n_distinct, paste0(max(g), sep)),
    across(v, `[[`, nchar(max(g)) * one),
    across(v, n_distinct, !!rlang::quo(max(g))),
    # A caller's variable that holds `NULL`.
    across(v, \(x, k, n) paste0(max(k), is.null(n)), k = g, n = nothing),
    # A nested selection leaves the grouping column out.
    across(
      v, \(x, k, n) paste0(max(k), n), k = g,
      n = sum(across(everything(), \(z) z))
    ),
    # The `.x` and `.` a nested selection binds.
    across(
      v, \(x, k, n) paste0(max(k), n), k = g, n = sum(if_any(v, ~ .x > 1))
    ),
    across(
      v, \(x, k, n) paste0(max(k), n), k = g,
      n = sum(across(v, \(.x) .x + 1))
    ),
    across(
      v, \(x, k, n) paste0(max(k), n), k = g, n = sum(if_all(v, ~ . > 1))
    ),
    across(
      v, \(x, k, n) paste0(max(k), n), k = g,
      n = sum(across(v, \(.) . + 1))
    ),
    # A name the lambda would take for the caller's `.x`.
    across(
      v, list(a = \(x, k, .marginplyr_lambda_1 = "z") {
        paste0(max(k), .marginplyr_lambda_1)
      }),
      k = g
    )
  )
  for (dot in dots) {
    native <- dplyr::collect(
      dplyr::summarise(dtplyr::lazy_dt(data), !!dot, .by = g)
    )
    observed <- dplyr::collect(
      summarize_with_margins(dtplyr::lazy_dt(data), !!dot, .by = g)
    )
    expect_equal(
      as.data.frame(observed), as.data.frame(native),
      info = rlang::quo_text(dot)
    )
  }
  # Native dtplyr writes `.SD` for these, over the binding each reads.
  for (dot in rlang::quos(
    across(v, \(x, k) k, k = max(sapply(g, \(.) .))),
    across(
      v, \(x, k) k,
      # The magrittr pipe binds the `.` this tests.
      k = g %>% max(., "") # nolint: pipe_consistency_linter.
    ),
    across(v, \(x, k) k, k = max(sapply(g, rlang::as_function(~ .)))),
    across(v, \(x, k) k, k = max(!!rlang::quo(sapply(g, \(.) .)))),
    across(v, \(x, k) k, k = max(sapply(g, \(.) sapply(1, \(z) .)))),
    across(
      v, \(x, k) k,
      k = max(sapply(g, \(.) {
        # The left side of the magrittr pipe reads the formal.
        paste0(.) %>% paste0("") # nolint: pipe_consistency_linter.
      }))
    ),
    across(
      v, \(x, k) k,
      # A magrittr pipe that starts at `.` is a function of it.
      k = max(sapply(g, . %>% paste0(""))) # nolint: pipe_consistency_linter.
    )
  )) {
    observed <- dplyr::collect(
      summarize_with_margins(dtplyr::lazy_dt(data), !!dot, .by = g)
    )
    expect_identical(observed$v, c("a", "b"), info = rlang::quo_text(dot))
  }
})

test_that("a forwarded `.` that a magrittr pipe binds stays bound on dtplyr", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  `%$%` <- magrittr::`%$%`
  input <- dtplyr::lazy_dt(data.frame(g = c("a", "a", "b"), v = c(1, 2, 4)))
  other <- data.frame(v = 1:4)
  f <- function(z, k, n) n
  value <- function(dot, ...) {
    dplyr::collect(summarize_with_margins(input, !!dot, ...))$v
  }
  # The magrittr pipes bind the `.` this tests.
  # nolint start: pipe_consistency_linter.
  braces <- rlang::quo(
    across(v, f, k = g, n = other %>% {
      nrow(data.frame(.))
    })
  )
  exposed <- rlang::quo(
    across(v, f, k = g, n = other %$% nrow(data.frame(.)))
  )
  dots <- rlang::quos(
    !!braces,
    !!exposed,
    across(v, f, k = g, n = (other %$% nrow(data.frame(.)))),
    across(v, f, k = g, n = `%$%`(other, nrow(data.frame(.)))),
    across(v, f, k = g, n = `%>%`(rhs = nrow(.), lhs = other)),
    across(v, f, k = g, n = `%$%`(rhs = nrow(data.frame(.)), lhs = other)),
    # A pipe that starts at a bare `.` is a function.
    across(
      v, f, k = g, n = sapply(list(other), . %$% nrow(data.frame(.)))
    )
  )
  for (dot in dots) {
    expect_identical(
      value(dot, .by = g), c(4L, 4L), info = rlang::quo_text(dot)
    )
  }
  chain <- rlang::quo(
    across(v, f, k = g, n = other %>% head(3) %$% nrow(data.frame(.)))
  )
  expect_identical(value(chain, .by = g), c(3L, 3L))
  # The `.` on the left is the group's data, of two rows and of one.
  for (dot in rlang::quos(
    across(
      v, f, k = g,
      n = data.frame(z = seq_len(nrow(.) + 4)) %$% nrow(data.frame(.))
    ),
    across(
      v, f, k = g,
      n = (`%>%`(rhs = nrow(.), lhs = data.frame(z = seq_len(nrow(.) + 4))))
    )
  )) {
    expect_identical(
      value(dot, .by = g), c(6L, 5L), info = rlang::quo_text(dot)
    )
  }
  for (dot in list(braces, exposed)) {
    expect_identical(
      value(dot, .grouping = rollup(g)), c(4L, 4L, 3L),
      info = rlang::quo_text(dot)
    )
  }
  # The source of a share is computed in a lambda in every grouping set.
  for (key in rlang::exprs(g, first(g), 1)) {
    dot <- rlang::quo(
      across(v, f, k = !!key, n = other %$% nrow(data.frame(.)))
    )
    expect_identical(
      value(dot, p = share_of_total(v), .grouping = rollup(g)), rep(4L, 3L),
      info = rlang::quo_text(dot)
    )
  }
  # nolint end
})

test_that("a forwarded `.` holds no grouping column on dtplyr", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  data <- data.frame(g = c("a", "a", "b"), h = 1, v = c(1, 2, 4), .w = 1)
  for (dot in rlang::quos(
    across(v, \(x, k, n) toString(names(n)), k = g, n = .),
    across(v, \(x, k, n, m) max(n), k = g, n = max(.), m = v),
    across(v, \(x, k, n) rlang::expr_text(n), k = g, n = quote(.)),
    across(v, \(x, k, n) rlang::expr_text(n), k = g, n = bquote(.)),
    across(v, \(x, k, n) rlang::expr_text(substitute(n)), k = g, n = nrow(.)),
    across(v, \(x, k, n) n, k = g, n = max(sapply(
      # data.table fixes the name `.SD`, which the caller binds here.
      1, \(.SD) .SD # nolint: object_name_linter.
    ))),
    across(v, \(x, k, n) n, k = g, n = list(.SD = 5)$.SD),
    # The columns stay in the frame these look in.
    across(
      v, \(x, k, n) n, k = g, n = ncol(.) + sum(get("v", inherits = FALSE))
    ),
    across(v, \(x, k, n) n, k = g, n = ncol(.) + lengths(mget("v"))[[1]]),
    across(v, \(x, k, n) n, k = g, n = ncol(.) + exists("v", inherits = FALSE)),
    across(v, \(x, k, n) n, k = g, n = ncol(.) + exists(".w", inherits = FALSE))
  )) {
    native <- dplyr::collect(
      dplyr::summarise(dtplyr::lazy_dt(data), !!dot, .by = g)
    )
    observed <- dplyr::collect(
      summarize_with_margins(dtplyr::lazy_dt(data), !!dot, .by = g)
    )
    expect_identical(observed$v, native$v, info = rlang::quo_text(dot))
  }
  # Nor a private column, beside a rolled-up key, a share or a special name.
  dot <- rlang::quo(
    across(v, \(x, k, n) nchar(max(k)) * 10 + length(n), k = g, n = .)
  )
  observed <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data), !!dot, p = share_of_parent(v),
    .by = g, .grouping = rollup(h)
  ))
  expect_identical(sort(observed$v), c(12, 12, 13, 13))
  names(data)[[1L]] <- ".N"
  observed <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data),
    across(v, \(x, k, n) nchar(max(k)) * 10 + length(n), k = .N, n = .),
    .by = .N
  ))
  expect_identical(observed$v, c(13, 13))
})

test_that("a generated dtplyr lambda changes only the call it stands for", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  data <- dtplyr::lazy_dt(data.frame(
    g = c(1.5, 2.5), v = c(1L, NA), i = c(7, 8), .marginplyr_argument_1 = 8:9,
    .marginplyr_lambda_1 = 3:4
  ))
  # `fcoalesce()`, which dtplyr writes for a call by this name, takes one type.
  observed <- dplyr::collect(
    summarize_with_margins(data, across(v, coalesce, first(rev(g))), .by = g)
  )
  expect_identical(observed$v, c(1, 2.5))
  # Also beside an argument that reads no key.
  observed <- dplyr::collect(summarize_with_margins(
    data, across(v, coalesce, first(rev(g)), 1), .by = g
  ))
  expect_identical(observed$v, c(1, 2.5))
  # dtplyr's own translation of `case_match()` reads its arms as formulas.
  for (dot in rlang::quos(
    across(v, case_match, 1 ~ g, .default = i + g),
    across(v, dplyr::case_match, 1 ~ g, .default = i + g)
  )) {
    observed <- dplyr::collect(summarize_with_margins(data, !!dot, .by = g))
    expect_identical(observed$v, c(1.5, 10.5), info = rlang::quo_text(dot))
  }
  # No `~` with two sides binds the `.` in it.
  observed <- dplyr::collect(summarize_with_margins(
    data, across(v, case_match, 1 ~ g * nrow(.), .default = 7), .by = g
  ))
  expect_identical(observed$v, c(1.5, 7))
  observed <- dplyr::collect(summarize_with_margins(
    data, w = rlang::expr_text(list(~ .data$v)[[1]]),
    across(v, \(x, k) max(k), k = g), .by = g
  ))
  expect_identical(observed$w, rep("~.data$v", 2))
  # A private name is no column's, also of one no summary names, and no name
  # the caller writes.
  observed <- dplyr::collect(summarize_with_margins(
    data, across(ends_with("_1"), max), across(v, \(x, k) max(k), k = g),
    .by = g
  ))
  expect_identical(observed$.marginplyr_argument_1, 8:9)
  expect_identical(observed$.marginplyr_lambda_1, 3:4)
  observed <- dplyr::collect(summarize_with_margins(
    data, one = sapply(1, \(.marginplyr_argument_1_) .marginplyr_argument_1_),
    across(v, \(x, k) max(k), k = g), .by = g
  ))
  expect_identical(observed$one, c(1, 1))
  # dtplyr refuses a read of an earlier summary, also in a forwarded argument.
  for (call in rlang::exprs(
    summarize_with_margins(
      data, i = 1, across(v, \(x, k, n) max(k, n), k = g, n = i), .by = g
    ),
    summarize_with_margins(
      data, across(c(v, i), \(x, k, n) max(k, n), k = g, n = v), .by = g
    )
  )) {
    expect_error(eval(call), "refers to a variable created earlier")
  }
  # A function of an earlier summary's name is no such read.
  observed <- dplyr::collect(summarize_with_margins(
    data, max = 1, across(v, \(x, k, n) sum(k, n), k = g, n = max(g)),
    .by = g
  ))
  expect_identical(observed$v, c(3, 5))
})

test_that("dtplyr checks a forwarded first() or rebound list() as any read", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr::lazy_dt(data.frame(g = c("a", "a", "b"), v = c(1, 2, 4)))
  doubled <- quote(function(x, k) {
    sum(sapply(x, function(.x) .x * 2)) + nchar(k[[1]])
  })
  # dtplyr reads `list()` by its name, whatever the caller binds to it.
  caller <- rlang::env(list = function(...) base::list(...))
  returned <- list(
    rlang::quo(across(v, !!doubled, dplyr::first(rev(g)))),
    rlang::new_quosure(rlang::expr(across(v, list(a = !!doubled), g)), caller)
  )
  for (dot in returned) {
    observed <- dplyr::collect(summarize_with_margins(data, !!dot, .by = g))
    expect_identical(observed[[2L]], c(7, 9), info = rlang::quo_text(dot))
  }
  # A name in parentheses is the caller's, not the one the step's frame binds.
  size <- function(...) "step"
  dot <- rlang::new_quosure(
    quote(across(v, (size), dplyr::first(rev(g)))),
    rlang::env(size = function(x, k) paste0("caller", max(k)))
  )
  observed <- dplyr::collect(summarize_with_margins(data, !!dot, .by = g))
  expect_identical(observed$v, c("callera", "callerb"))
  # `.x` and `.` are names as any other here, also in the source of a share.
  frame <- rlang::env(
    size = function(x, k = "") sum(x) + nchar(max(k)),
    .x = function(x, k = "") sum(x) + nchar(max(k)),
    . = function(x, k = "") sum(x) + nchar(max(k))
  )
  for (call in rlang::exprs(
    across(v, (size), g), across(v, (.x), g),
    across(v, !!call("(", quote((.x))), max(g)),
    across(v, (.), g), across(v, (.x)), across(v, (.))
  )) {
    share <- if (length(call) == 3L) rlang::quos(p = share_of_total(v))
    observed <- dplyr::collect(summarize_with_margins(
      data, !!rlang::new_quosure(call, frame), !!!share, .by = g
    ))
    expect_identical(
      observed$v, if (is.null(share)) c(4, 5) else c(3, 4),
      info = deparse(call)
    )
  }
  observed <- dplyr::collect(summarize_with_margins(
    data, !!rlang::new_quosure(quote(across(v, list(a = (size)))), frame),
    p = share_of_total(v_a), .by = g
  ))
  expect_identical(observed$v_a, c(3, 4))
  # A bare name is the step's, and so is one the caller binds to no function.
  observed <- dplyr::collect(summarize_with_margins(
    data, !!rlang::new_quosure(quote(across(v, size, g)), frame), .by = g
  ))
  expect_identical(observed$v, c("step", "step"))
  observed <- dplyr::collect(summarize_with_margins(
    data, !!rlang::new_quosure(quote(across(v, (max), g)), rlang::env(max = 5)),
    .by = g
  ))
  expect_identical(observed$v, c("a", "b"))
  # dtplyr translates one nothing binds by its name.
  observed <- dplyr::collect(summarize_with_margins(
    data, !!rlang::new_quosure(
      quote(across(v, (n_distinct), max(g))),
      rlang::new_environment(parent = baseenv())
    ), .by = g
  ))
  expect_identical(observed$v, c(2L, 1L))
  # A literal in parentheses reads the caller's variables.
  observed <- dplyr::collect(summarize_with_margins(
    data, !!rlang::new_quosure(
      quote(across(v, (function(x, k) paste0(max(k), sep)), g)),
      rlang::env(sep = "-")
    ), .by = g
  ))
  expect_identical(observed$v, c("a-", "b-"))
  # An error raised in a literal given the caller's `.x` keeps its message.
  observed <- dplyr::collect(summarize_with_margins(
    data, !!rlang::new_quosure(quote(across(v, list(a = function(x) {
      tryCatch(rlang::abort("mine"), error = function(e) {
        if (conditionMessage(e) == "mine") .x else 0
      })
    }))), rlang::env(.x = 5)),
    p = share_of_total(v_a), .by = g
  ))
  expect_identical(observed$v_a, c(5, 5))
  # A formal of the literal is bound in a function nested in it.
  dot <- rlang::new_quosure(
    quote(across(v, function(x, k, f) {
      paste0(max(k), (function(z) f(z))(x), sep)
    }, k = g, f = sum)),
    rlang::env(sep = "-")
  )
  observed <- dplyr::collect(summarize_with_margins(data, !!dot, .by = g))
  expect_identical(observed$v, c("a3-", "b4-"))
  # `first()` of the column alone sends nothing to be checked.
  observed <- dplyr::collect(summarize_with_margins(
    data, across(v, paste0, dplyr::first(g)), .by = g
  ))
  expect_identical(observed$v, c("1a", "2a", "4b"))
  refused <- list(
    rlang::quo(across(v, paste0, dplyr::first(list(g)))),
    rlang::quo(across(v, function(x, k) k, dplyr::first(list(g)))),
    rlang::quo(across(
      v, function(x, k) paste0(max(x), k), dplyr::first(list(g), NULL)
    )),
    rlang::quo(across(
      v, list(a = function(value, key) paste0(value, "!")),
      dplyr::first(rev(g))
    )),
    rlang::new_quosure(quote(across(v, list(a = paste0), g)), caller)
  )
  for (dot in refused) {
    expect_error(
      dplyr::collect(summarize_with_margins(data, !!dot, .by = g)),
      class = "marginplyr_key_read_cardinality_error",
      info = rlang::quo_text(dot)
    )
  }
})

test_that("a caller's `.x` is not the column a dtplyr lambda reads", {
  skip_if_suggest_absent("dtplyr")
  # dtplyr translates a forwarded `function` literal only where dplyr is
  # attached.
  withr::local_package("dplyr")
  data <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
  # A step made where no `.x` is bound: data.table looks up what dtplyr leaves
  # there.
  lazy <- function(data) {
    rlang::inject(dtplyr::lazy_dt(!!data), rlang::base_env())
  }
  data$h <- c("p", "q", "p")
  .x <- 100
  sep <- "-"
  h <- "caller"
  for (dot in rlang::quos(
    across(v, function(x, k) paste0(sum(x), max(k)), k = g),
    across(v, function(x, k) paste0(max(k), .x), k = g),
    across(
      v, function(x, k) paste0(max(unlist(k)), sep), k = dplyr::first(list(g))
    ),
    across(v, function(x, k) paste0(max(k), h), k = dplyr::first(rev(g))),
    across(v, function(x, k, n) paste0(sum(x), max(k), n), k = g, n = .x),
    across(v, function(x, k) paste0(sum(x), k), k = !!rlang::quo(
      paste0(max(g), .x)
    )),
    across(v, function(x, k, n) paste0(max(k), sum(n)), k = g, n = !!quote(
      .data[[c("g", "v")[[.x / 50]]]]
    )),
    across(
      v, function(x, k, n) paste0(max(k), n), k = g, n = sapply(1, \(z) .x)
    ),
    across(v, function(x, k, n) paste0(max(k), n), k = g, n = .x + nrow(.)),
    # The caller binds none of the names these call: a formal, a field and a
    # function of a namespace.
    across(v, function(x, k, f) paste0(max(k), f(x), h[1]), k = g, f = sum),
    across(v, function(x, k, f = sum) paste0(max(k), f(x), .x), k = g),
    across(v, function(x, k) paste0(max(k), list(z = \() 1)$z(), .x), k = g),
    across(v, function(x, k) paste0(max(k), rlang::is_true(x), h[1]), k = g),
    across(
      # The magrittr pipe reads the `.` this tests.
      v, \(x, k) max(k) %>% paste0(., h[1]), # nolint: pipe_consistency_linter.
      k = g
    ),
    # dtplyr leaves the arguments of `[[` as written, and those of
    # `n_distinct()` below.
    across(v, `[[`, nchar(max(g)) * .x / 100),
    # A quosure in a literal reads the caller's `.x`.
    across(
      v, list(a = \(x, k) {
        paste0(max(k), sum(x), rlang::eval_tidy(!!rlang::quo(.x)))
      }),
      k = g
    ),
    # What the caller quotes, or a function reads unevaluated, stays as written.
    across(
      v, function(x, k, n) paste0(max(k), rlang::expr_text(n)), k = g,
      n = quote((mean)(v))
    ),
    across(
      v, function(x, k, n) paste0(max(k), rlang::expr_text(substitute(n))),
      k = g, n = (mean)(v)
    ),
    across(
      v, function(x, k, n) paste0(max(k), rlang::expr_text(n)), k = g,
      n = list(quote(.data$v))[[1]]
    ),
    # The literal makes the function it calls.
    across(v, function(x, k) {
      f <- function(y) sum(y)
      paste0(max(k), h[1], f(x))
    }, k = g),
    # A formal of the literal's own is named `.data`.
    across(v, list(a = function(x, k) {
      paste0(max(k), (function(.data) .data$q)(list(q = 5)))
    }), k = g),
    # In a `list()` the column comes first, and outside it the caller's name.
    across(
      v, list(a = function(x, k) paste0(max(k), h[1])),
      k = dplyr::first(rev(g))
    ),
    across(
      v, function(x, k) paste0(max(k), sep, h[1], eval(quote(1))),
      k = dplyr::first(rev(g))
    ),
    across(v, function(x, k) {
      for (j in 1:2) w <- j
      paste0(max(unlist(k)), h[1], w)
    }, k = dplyr::last(list(g))),
    across(v, function(x, k) paste0(max(k), get("sep")), dplyr::first(rev(g))),
    across(v, function(x, k) paste0(max(k), .x, eval(quote(1))), k = g),
    across(v, function(x, k, q = .x) paste0(max(k), q, eval(quote(1))), k = g),
    across(v, function(x, k) {
      for (j in 1:2) w <- j
      paste0(max(k), .x, w)
    }, k = g)
  )) {
    native <- dplyr::collect(dplyr::summarise(lazy(data), !!dot, .by = g))
    observed <- dplyr::collect(
      summarize_with_margins(lazy(data), !!dot, .by = g)
    )
    expect_equal(
      as.data.frame(observed), as.data.frame(native),
      info = rlang::quo_text(dot)
    )
  }
  step <- rlang::inject(
    dtplyr::lazy_dt(!!data),
    rlang::new_environment(list(n_distinct = dplyr::n_distinct), globalenv())
  )
  for (dot in rlang::quos(
    across(v, n_distinct, paste0(max(g), .x)),
    across(v, dplyr::n_distinct, paste0(max(g), .x)),
    across(v, list(a = n_distinct), paste0(max(g), .x)),
    # dtplyr translates no function by its name where it is given `...`.
    across(v, n_distinct, first(rev(paste0(g, sep)))),
    across(v, dplyr::n_distinct, last(rev(paste0(g, sep)))),
    across(v, list(a = "n_distinct"), first(rev(paste0(g, sep))))
  )) {
    observed <- dplyr::collect(summarize_with_margins(step, !!dot, .by = g))
    expect_identical(observed[[2L]], c(2L, 1L), info = rlang::quo_text(dot))
  }
  local({
    . <- 10
    dot <- rlang::quo(
      across(v, function(x, k) paste0(max(k), ., eval(quote(1))), k = g)
    )
    observed <- dplyr::collect(
      summarize_with_margins(lazy(data), !!dot, .by = g)
    )
    expect_identical(observed$v, c("a101", "b101"))
  })
  # A column or a variable that has a function's name does not stand in for it.
  named <- cbind(data, i = c(1, 2, 4), sum = 7, n_distinct = 8)
  step <- local({
    mean <- 5
    dtplyr::lazy_dt(named)
  })
  for (dot in rlang::quos(
    across(v, sum, first(rev(i))),
    across(v, list(a = "sum"), last(rev(i))),
    across(v, mean, first(rev(i))),
    across(v, n_distinct, first(rev(i))),
    across(v, n_distinct, paste0(max(i), .x))
  )) {
    observed <- dplyr::collect(summarize_with_margins(step, !!dot, .by = i))
    native <- dplyr::collect(dplyr::summarise(step, !!dot, .by = i))
    expect_equal(
      as.data.frame(observed), as.data.frame(native),
      info = rlang::quo_text(dot)
    )
  }
  # Given another key read, it is translated by name, and found without dplyr.
  observed <- dplyr::collect(summarize_with_margins(
    lazy(data), across(v, n_distinct, max(g)), .by = g
  ))
  expect_identical(observed$v, c(2L, 1L))
  # `.env$.x` is looked up where the step was made.
  observed <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data),
    across(v, function(x, k, n) paste0(max(k), n), k = g, n = .env$.x), .by = g
  ))
  expect_identical(observed$v, c("a100", "b100"))
  data$.x <- c(5, 6, 7)
  # A literal reads the caller's value before a column, as it does natively.
  for (dot in rlang::quos(
    across(v, function(x, k) paste0(max(k), sum(.x)), k = g),
    across(v, function(x, k) paste0(max(k), sum(.x), eval(quote(1))), k = g)
  )) {
    observed <- dplyr::collect(
      summarize_with_margins(lazy(data), !!dot, .by = g)
    )
    native <- dplyr::collect(dplyr::summarise(lazy(data), !!dot, .by = g))
    expect_identical(observed$v, native$v, info = rlang::quo_text(dot))
  }
  # A forwarded argument reads the column first, as it does natively.
  observed <- dplyr::collect(summarize_with_margins(
    lazy(data),
    across(v, function(x, k, n) paste0(max(k), sum(n)), k = g, n = .x), .by = g
  ))
  expect_identical(observed$v, c("a11", "b7"))
  # dtplyr translates no `.` under `$` or `[[`.
  for (dot in rlang::quos(
    across(v, function(x, k, n) paste0(max(k), max(n)), k = g, n = .$v),
    across(v, function(x, k, n) paste0(max(k), max(n)), k = g, n = .[["v"]])
  )) {
    for (summarize in list(dplyr::summarise, summarize_with_margins)) {
      expect_error(
        dplyr::collect(summarize(lazy(data), !!dot, .by = g)),
        "object '.' not found", fixed = TRUE
      )
    }
  }
  # Native dtplyr looks a name in a `list()` literal up where the step was made.
  dot <- rlang::quo(
    across(v, list(a = function(x, k) paste0(max(k), .x)), k = g)
  )
  for (summarize in list(dplyr::summarise, summarize_with_margins)) {
    expect_error(
      dplyr::collect(summarize(lazy(data[c("g", "v")]), !!dot, .by = g)),
      "object '.x' not found", fixed = TRUE
    )
  }
  # A pronoun's subscript is evaluated where the call is made.
  data$.x <- NULL
  data$i <- c(1, 2, 4)
  indexed <- quote(across(
    v, function(x, k, n) paste0(max(k), sum(n)), k = g, n = .data[[.x]]
  ))
  # At the global environment dtplyr writes a bound name, not its value.
  written <- rlang::exprs(
    !!indexed,
    across(v, function(x, k) max(k), k = sapply(g, function(.x) .x)),
    across(v, list(a = function(x, k) max(k)), k = sapply(g, function(.x) .x)),
    across(v, function(x, k, n) paste0(max(k), n), k = g, n = sapply(
      1, rlang::as_function(~ .x)
    )),
    across(v, function(x, k, n) paste0(max(k), n), k = g, n = !!rlang::quo(
      sapply(1, function(.x) .x)
    )),
    # dtplyr translates nothing under `[[` or `$`.
    across(v, function(x, k, n) paste0(max(k), n), k = g, n = sapply(
      1:2, function(.x) .x
    )[[1]]),
    across(v, n_distinct, !!rlang::new_quosure(
      quote(paste0(max(g), .x)), globalenv()
    )),
    across(v, `[[`, !!rlang::new_quosure(
      quote(nchar(max(g)) * .x / 100), globalenv()
    )),
    # A quosure's subscript is evaluated in the quosure's own environment.
    across(v, function(x, k, n) paste0(max(k), sum(n)), k = g, n = !!(
      rlang::new_quosure(quote(.data[[.x]]), rlang::env(.x = "i"))
    )),
    across(v, function(x, k, m) paste0(max(k), m), k = g, m = local({
      .x <- 9
      .x
    })),
    across(v, function(x, k, m) paste0(max(k), m), k = g, m = local({
      marginplyr_global <- 9
      paste0(marginplyr_global, .x)
    })),
    # data.table binds a global name only where `all.vars()` finds it in `j`.
    across(v, function(x, k, n) paste(max(k), n), k = g, n = paste(
      sum(.SD$i), marginplyr_global
    )),
    across(v, function(x, k, n) paste(max(k), n), k = g, n = sum(
      sapply(., is.numeric)
    ))
  )
  for (value in list("i", 100)) {
    rlang::local_bindings(
      .x = value, marginplyr_global = 1, .env = globalenv()
    )
    for (expr in if (value == "i") written[1L] else written[-1L]) {
      dot <- rlang::new_quosure(expr, globalenv())
      step <- rlang::inject(dtplyr::lazy_dt(!!data), globalenv())
      native <- dplyr::collect(dplyr::summarise(step, !!dot, .by = g))
      observed <- dplyr::collect(
        summarize_with_margins(step, !!dot, .by = g)
      )
      expect_equal(
        as.data.frame(observed), as.data.frame(native),
        info = rlang::quo_text(dot)
      )
    }
  }
  # An earlier summary read beside a `.SD` is refused as native dtplyr does.
  dots <- rlang::new_quosures(lapply(rlang::exprs(
    w = 1,
    across(
      v, function(x, k, n, m) paste(max(k), nrow(n), m), k = g, n = .SD, m = w
    )
  ), rlang::new_quosure, env = globalenv()))
  expect_error(
    summarize_with_margins(step, !!!dots, .by = g),
    "refers to a variable created earlier in this summarise()", fixed = TRUE
  )
  rlang::local_bindings(.x = "i", i = 7, .env = globalenv())
  dot <- rlang::new_quosure(quote(across(
    v, function(x, k, n) paste0(max(k), n), k = g, n = .env[[.x]]
  )), globalenv())
  observed <- dplyr::collect(summarize_with_margins(step, !!dot, .by = g))
  expect_identical(observed$v, c("a7", "b7"))
  # A `.x` nothing binds stays as written.
  rlang::env_unbind(globalenv(), ".x")
  dot <- rlang::new_quosure(quote(across(
    v, function(x, k) max(k), k = sapply(g, function(.x) .x)
  )), globalenv())
  observed <- dplyr::collect(summarize_with_margins(step, !!dot, .by = g))
  expect_identical(observed$v, c("a", "b"))
  # With a column of that name too.
  rlang::local_bindings(.x = 100, .env = globalenv())
  data$.x <- c(5, 6, 7)
  dot <- rlang::new_quosure(indexed, rlang::env(.x = "i"))
  observed <- dplyr::collect(
    summarize_with_margins(lazy(data), !!dot, .by = g)
  )
  expect_identical(observed$v, c("a3", "b4"))
  dot <- rlang::new_quosure(quote(across(
    v, function(x, k, n) paste0(max(k), sum(n)), k = g, n = .x
  )), globalenv())
  observed <- dplyr::collect(
    summarize_with_margins(lazy(data), !!dot, .by = g)
  )
  expect_identical(observed$v, c("a11", "b7"))
})

test_that("a literal outside list() reads no column and no step name", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(
    g = c("a", "a", "b"), h = c("x", "y", "x"), v = c(1, 2, 4), w = 1:3,
    n = 1:3
  )
  step <- local({
    step_only <- 10
    step_function <- function(x) sum(x) * 10
    h <- "the step's"
    dtplyr::lazy_dt(data)
  })
  h <- "caller"
  n <- 1000
  # Each literal, and the error of one that reads a name the caller lacks.
  cases <- list(
    list(quote(\(x, k) sum(x) + nchar(h[1]))),
    list(quote((\(x, k) sum(x) + nchar(h[1])))),
    list(quote(\(x, k) sum(x) + nchar(get("h")[1]))),
    list(quote(\(x, k) sum(x) + eval(quote(n))[1])),
    list(quote(\(x, k) sum(x) + with(list(), n)[1])),
    list(quote(\(x, k, q = n[1]) sum(x) + q)),
    list(quote(\(x, k) weighted.mean(x, w)), "object 'w' not found"),
    list(quote((\(x, k) weighted.mean(x, w))), "object 'w' not found"),
    list(quote(\(x, k, q = w) sum(x, q)), "object 'w' not found"),
    list(quote(\(x, k) sum(x) * step_only), "object 'step_only' not found"),
    list(
      quote(\(x, k) step_function(x)), "could not find function \"step_function"
    ),
    list(quote(\(x, k) sum(x) + length(get("v"))), "object 'v' not found")
  )
  for (case in cases) {
    literal <- case[[1L]]
    keyed <- rlang::quo(across(v, !!literal, k = g))
    dots <- list(
      plain = list(rlang::quo(across(v, !!literal))),
      key = list(keyed),
      first = list(rlang::quo(across(v, !!literal, k = dplyr::first(rev(g))))),
      share = rlang::quos(across(v, !!literal), p = share_of_total(v)),
      both = rlang::quos(!!keyed, p = share_of_total(v))
    )
    for (form in names(dots)) {
      info <- paste(form, deparse1(literal))
      native <- quote(dplyr::collect(
        dplyr::summarise(step, !!dots[[form]][[1L]], .by = g)
      ))
      margins <- quote(dplyr::collect(
        summarize_with_margins(step, !!!dots[[form]], .by = g)
      ))
      if (length(case) > 1L) {
        for (call in list(native, margins)) {
          expect_error(eval(call), case[[2L]], fixed = TRUE, info = info)
        }
      } else {
        expect_identical(eval(margins)$v, eval(native)$v, info = info)
      }
    }
  }
  # A literal in a `list()`, or a `~` lambda, reads the column in a share too.
  for (fns in rlang::exprs(
    list(\(x) weighted.mean(x, w)), list(~ weighted.mean(.x, w))
  )) {
    observed <- dplyr::collect(summarize_with_margins(
      step, across(v, !!fns), p = share_of_total(v_1), .by = g
    ))
    expect_equal(observed$v_1, c(5 / 3, 4), info = deparse1(fns))
  }
  # The Grand total row and a Grouping helper.
  observed <- dplyr::collect(summarize_with_margins(
    step, across(v, \(x) sum(x) + nchar(h[1]) + 100 * grouping_bit(g)),
    p = share_of_total(v), .grouping = rollup(g)
  ))
  expect_identical(observed$v, c(9, 10, 113))
})

test_that("a dtplyr literal taken out of a list() can read the columns", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
  both <- 1000
  step <- local({
    both <- 5
    step_only <- 10
    step_function <- function(x) sum(x) * 10
    dtplyr::lazy_dt(data)
  })
  observed <- dplyr::collect(summarize_with_margins(
    step,
    across(
      v, list(m = \(x) sum(x) + nchar(max(g))), .names = "{.fn}_{.col}"
    ),
    p = share_of_total(m_v), .grouping = rollup(g)
  ))
  expect_identical(observed$m_v, c(4, 5, 8))
  expect_identical(observed$p, c(4, 5, 8) / 8)
  # A name only the step's frame binds is found there.
  for (dots in list(
    rlang::exprs(list(a = function(x) sum(x) * step_only)),
    rlang::exprs(list(a = (function(x) sum(x) * step_only))),
    rlang::exprs(list(a = function(x) step_function(x))),
    rlang::exprs(list(a = function(x, k) sum(x) * step_only), k = g),
    rlang::exprs(list(a = (function(x, k) sum(x) * step_only)), k = g),
    rlang::exprs(list(a = function(x, k) step_function(x)), k = g),
    rlang::exprs(
      list(a = function(x, k) (function() step_function(x))()), k = g
    ),
    # A formal's default is as much a part of the literal as its body is.
    rlang::exprs(list(a = function(x, k, q = step_only) sum(x) * q), k = g),
    rlang::exprs(list(a = function(x, k, q = step_function(x)) q), k = g),
    rlang::exprs(
      list(a = function(x, k) (function(q = sum(v)) q * 10)()), k = g
    )
  )) {
    share <- if (length(dots) == 1L) rlang::exprs(p = share_of_total(v_a))
    observed <- dplyr::collect(summarize_with_margins(
      step, across(v, !!!dots, .names = "{.col}_a"), !!!share, .by = g
    ))
    expect_identical(observed$v_a, c(30, 40), info = deparse1(dots))
  }
  # One looked up as the function runs is found there before the caller's.
  for (literal in rlang::exprs(
    function(x, k) sum(x) + get("both"),
    function(x, k, q = get("both")) sum(x) + q,
    function(x, k) sum(x) + get0("both"),
    function(x, k) sum(x) + mget("both", inherits = TRUE)[[1]],
    function(x, k) sum(x) + 5 * exists("step_only"),
    function(x, k) sum(x) + eval(quote(both)),
    function(x, k) sum(x) + evalq(both),
    function(x, k) sum(x) + with(list(), both)
  )) {
    observed <- dplyr::collect(summarize_with_margins(
      step, across(v, list(a = !!literal), k = g, .names = "{.col}_a"), .by = g
    ))
    expect_identical(observed$v_a, c(8, 9), info = deparse1(literal))
  }
  # So is any name in the source of a share.
  observed <- dplyr::collect(summarize_with_margins(
    step, across(v, list(a = \(x) sum(x) + both), .names = "{.col}_a"),
    p = share_of_total(v_a), .by = g
  ))
  expect_identical(observed$v_a, c(8, 9))
  # Any other reads the caller's. The caller has no name the literal binds.
  `%>%` <- dplyr::`%>%`
  for (literal in rlang::exprs(
    function(x, k) sum(x) + both,
    function(x, k, f = sum) (function(z) f(z))(x) + both,
    function(x, k) {
      own <- function(y) sum(y)
      own(x) + both
    },
    # The magrittr pipe reads the `.` this tests.
    function(x, k) x %>% sum(., both) # nolint: pipe_consistency_linter.
  )) {
    observed <- dplyr::collect(summarize_with_margins(
      step, across(v, list(a = !!literal), k = g, .names = "{.col}_a"), .by = g
    ))
    expect_identical(observed$v_a, c(1003, 1004), info = deparse1(literal))
  }
  # One that stays beside the columns keeps the caller's `.x`, which a default
  # reads before the column.
  .x <- 100
  for (literal in rlang::exprs(
    function(x, k) sum(x, .x, eval(quote(1))),
    function(x, k, q = .x) sum(x, q, eval(quote(1)))
  )) {
    step <- rlang::inject(dtplyr::lazy_dt(!!data), rlang::base_env())
    observed <- dplyr::collect(summarize_with_margins(
      step, across(v, list(a = !!literal), k = g, .names = "{.col}_a"), .by = g
    ))
    expect_identical(observed$v_a, c(104, 105), info = deparse1(literal))
    data$.x <- 1
  }
})

test_that("a share's across() source keeps the caller's `.x` and `.`", {
  skip_if_suggest_absent("dtplyr")
  # dtplyr translates a call to a function object only where dplyr is attached.
  withr::local_package("dplyr")
  # dplyr deprecates forwarding through `...` on a local data frame.
  rlang::local_options(lifecycle_verbosity = "quiet")
  data <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
  share_as_local <- function(...) {
    summarize <- function(input) {
      as.data.frame(dplyr::collect(summarize_with_margins(
        input, ..., .grouping = rollup(g), .margin_label = NULL
      )))
    }
    # Made where no `.x` is bound: data.table looks up what dtplyr leaves there.
    lazy <- rlang::inject(dtplyr::lazy_dt(!!data), globalenv())
    expect_equal(summarize(lazy), summarize(data))
  }
  share_as_local(
    # The magrittr pipe reads the `.` this tests.
    across(v, \(x) x %>% sum(., 1)), # nolint: pipe_consistency_linter.
    p = share_of_parent(v)
  )
  share_as_local(
    across(v, \(x) sum(sapply(x, \(.x) .x * 2))), p = share_of_total(v)
  )
  share_as_local(
    across(v, list(a = \(.x, k) sum(.x) + k), k = 1), p = share_of_total(v_a)
  )
  share_as_local(across(v, ~ sum(.)), p = share_of_total(v))
  # dtplyr translates no argument of a function object it has no name for.
  total <- function(x, k = 0) sum(x) + k
  share_as_local(across(v, !!total), p = share_of_total(v))
  share_as_local(across(v, n_distinct), p = share_of_total(v))
  share_as_local(across(v, `[[`, 1), p = share_of_total(v))
  share_as_local(
    across(v, list(a = !!total, b = !!total), 1), p = share_of_total(v_a)
  )
  share_as_local(across(v, !!sum), p = share_of_total(v))
  # The caller's `weight` does not stand in for the column in a `list()`.
  data$weight <- 2
  weight <- 5
  share_as_local(
    across(v, list(a = \(x) sum(x) * weight[[1]])), p = share_of_total(v_a)
  )
  .x <- 100
  share_as_local(across(v, sum), p = share_of_total(v))
  share_as_local(across(v, !!total), p = share_of_total(v))
  share_as_local(across(v, !!sum), p = share_of_total(v))
  share_as_local(across(v, !!total, k = .x), p = share_of_total(v))
  share_as_local(across(v, n_distinct, .x), p = share_of_total(v))
  share_as_local(across(v, `[[`, .x / 100), p = share_of_total(v))
  share_as_local(across(v, \(x) sum(x) * (.x / 100)), p = share_of_total(v))
  share_as_local(across(v, !!`[[`, .x / 100), p = share_of_total(v))
  # A formal's default, and a function that has the name.
  share_as_local(across(v, \(x, q = .x) sum(x) + q), p = share_of_total(v))
  share_as_local(
    across(v, list(a = \(x, q = .x * 2) sum(x) + q)), p = share_of_total(v_a)
  )
  share_as_local(
    across(v, list(a = \(x) sum(x) + (\(q = .x) q)())),
    p = share_of_total(v_a)
  )
  local({
    .x <- function(z) z + 99
    share_as_local(
      across(v, list(a = \(x) sum(x) + .x(1))), p = share_of_total(v_a)
    )
  })
  # A symbol or a call is the caller's value, and nothing evaluates it.
  for (value in list(quote(v), quote(abc), quote(sum(v)), rlang::quo(v))) {
    local({
      .x <- value
      share_as_local(
        across(v, list(a = \(x) sum(x) + nchar(rlang::as_label(.x)))),
        p = share_of_total(v_a)
      )
    })
  }
  # A `.x` the literal does not read stays unevaluated.
  local({
    delayedAssign(".x", stop("not read"))
    share_as_local(
      across(v, list(a = \(x) sum(x) * 2)), p = share_of_total(v_a)
    )
  })
  # The caller's `.` is carried as its `.x` is.
  local({
    . <- 10
    share_as_local(across(v, \(x) sum(x) * .), p = share_of_total(v))
    share_as_local(
      across(v, list(a = \(x, q = .) sum(x) * q * .x)),
      p = share_of_total(v_a)
    )
  })
  share_as_local(across(v, \(x, f) f(x) * .x, f = sum), p = share_of_total(v))
  share_as_local(
    across(v, list(a = \(x) sum(x, .x, g == ""))), p = share_of_total(v_a)
  )
  share_as_local(
    # The magrittr pipe reads the `.` this tests.
    across(v, \(x) x %>% sum(., .x)), # nolint: pipe_consistency_linter.
    p = share_of_total(v)
  )
  share_as_local(
    across(v, list(a = \(x) sum(x, .x))), p = share_of_total(v_a)
  )
  share_as_local(
    across(v, !!stats::weighted.mean, w = rep(.x, length(v))),
    p = share_of_total(v)
  )
  share_as_local(
    across(v, \(x, k) sum(x) + k, k = .x), p = share_of_total(v)
  )
  # In a `list()` a column of that name comes before the caller's, as it does
  # locally.
  for (name in c(".x", ".")) {
    . <- 10
    named <- rlang::set_names(c(data, list(c(5, 6, 7))), c(names(data), name))
    literal <- rlang::inject(quote(\(x) sum(x, !!rlang::sym(name))))
    observed <- dplyr::collect(summarize_with_margins(
      rlang::inject(dtplyr::lazy_dt(!!as.data.frame(named)), globalenv()),
      across(v, list(a = !!literal)), p = share_of_total(v_a), .by = g
    ))
    expect_identical(observed$v_a, c(14, 11), info = name)
  }
  # A `~` lambda the caller writes reads a bound `.x` as native dtplyr does.
  observed <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data), across(v, list(a = sum, b = ~ sum(.x))),
    p = share_of_total(v_a), .by = g
  ))
  expect_identical(observed$v_a, c(3, 4))
  expect_identical(observed$v_b, c(100, 100))
})

test_that("dtplyr leaves a key read in a formal's default unchecked", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr_key_read_data()
  # data.table supplies a column named only in a default because `t` reads it.
  for (dots in list(
    rlang::exprs(across(v, list(a = function(x, k = g) paste0(x, "!")))),
    rlang::exprs(x = (function(y, k = g) y * 2)(v)),
    rlang::exprs(across(v, list(a = function(x = g) paste0(x, "!")))),
    rlang::exprs(across(v, list(a = function(x, k = g) {
      own <- function(g) g
      own(x)
    }))),
    rlang::exprs(across(v, list(a = function(x) {
      (function(y, k = g) {
        g <- y * 2
        g
      })(x)
    }))),
    rlang::exprs(across(v, list(a = function(x, k = g) paste0(x, k)), 2)),
    rlang::exprs(x = (function(y, k = g) paste0(y, k, max(g)))(v[[1]], 2)),
    rlang::exprs(across(v, list(a = function(x, k = g) paste0(max(x), max(k)))))
  )) {
    native <- dplyr::collect(
      dplyr::summarise(dtplyr::lazy_dt(data), t = max(g), !!!dots, .by = g)
    )
    observed <- dplyr::collect(
      summarize_with_margins(
        dtplyr::lazy_dt(data), t = max(g), !!!dots, .by = g
      )
    )
    expect_equal(
      as.data.frame(observed), as.data.frame(native), info = deparse(dots)
    )
  }
  # A default that does reach the value gives one row per input row.
  for (dots in list(
    rlang::exprs(x = (function(k = g) k)()),
    rlang::exprs(x = (function(k = g) {
      own <- function(g) g
      own(k)
    })()),
    rlang::exprs(across(v, list(a = function(x, k = g) k)))
  )) {
    observed <- dplyr::collect(
      summarize_with_margins(
        dtplyr::lazy_dt(data), t = max(g), !!!dots, .by = g
      )
    )
    expect_identical(
      observed[[ncol(observed)]], c("a", "a", "b"), info = deparse(dots)
    )
  }
})

test_that("dtplyr refuses a held key across() forwards through `...`", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr_key_read_data()
  calls <- list(
    rlang::exprs(across(v, paste0, g), .by = g),
    rlang::exprs(
      s = sum(v), across(v, paste0, g), .by = g, .grouping = rollup(h)
    ),
    rlang::exprs(across(v, paste0, .data$g), .by = g),
    rlang::exprs(across(v, paste0, g, .names = "p_{.col}"), .by = g),
    rlang::exprs(across(v, list(m = max, p = paste0), g), .by = g),
    rlang::exprs(across(v, list(p = "paste0"), g), .by = g),
    rlang::exprs(across(v, !!paste0, g), .by = g),
    rlang::exprs(across(v, list(p = !!paste0), g), .by = g),
    rlang::exprs(across(v, function(x, k) paste0(k, x), g), .by = g),
    rlang::exprs(across(v, base::paste0, g), .by = g)
  )
  for (call in calls) {
    query <- rlang::inject(
      summarize_with_margins(dtplyr::lazy_dt(data), !!!call)
    )
    expect_error(
      dplyr::collect(query),
      class = "marginplyr_key_read_cardinality_error",
      info = deparse(call)
    )
  }
})

test_that("dtplyr's own `.fns` error stands with a held key in `...`", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr_key_read_data()
  for (call in list(
    rlang::exprs(across(v, 1L, g), .by = g),
    rlang::exprs(across(v, list(p = 1L), g), .by = g),
    rlang::exprs(across(v, "max", g), .by = g),
    rlang::exprs(across(v, c(p = paste0), g), .by = g),
    rlang::exprs(across(v, c(p = max), g), .by = g),
    rlang::exprs(across(v, list(p = base::max), g), .by = g),
    rlang::exprs(across(v, list(p = (max)), g), .by = g),
    rlang::exprs(across(v, list(p = (paste0)), g), .by = g)
  )) {
    expect_error(
      dplyr::collect(rlang::inject(
        summarize_with_margins(dtplyr::lazy_dt(data), !!!call)
      )),
      "argument to dtplyr::across()", fixed = TRUE, info = deparse(call)
    )
  }
  observed <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data), across(v, list(m = "max"), g), .by = g
  ))
  expect_identical(nrow(observed), 2L)
})

test_that("dtplyr refuses a held key read in the value of a `.fns` call", {
  skip_if_suggest_absent("dtplyr")
  f <- ~ paste0(.data$g, .data$.x)
  cases <- list(
    list(
      dots = rlang::quos(across(v, (~ paste0(.data$g, .data$.x)))),
      name = "across(v, (~paste0(.data$g, .data$.x)))"
    ),
    list(
      dots = rlang::quos(x = across(v, (~ paste0(.data$g, .data$.x)))),
      name = "x"
    ),
    list(
      dots = rlang::quos(across(v, identity(~ paste0(.data$g, .data$.x)))),
      name = "across(v, identity(~paste0(.data$g, .data$.x)))"
    ),
    list(
      dots = rlang::quos(across(v, local(~ paste0(.data$g, .data$.x)))),
      name = "across(v, local(~paste0(.data$g, .data$.x)))"
    ),
    list(
      dots = rlang::quos(x = across(v, {
        return(~ paste0(.data$g, .data$.x))
      })),
      name = "x"
    ),
    list(
      dots = rlang::quos(across(v, (~ .data$g))), name = "across(v, (~.data$g))"
    ),
    list(dots = rlang::quos(across(v, (~ g))), name = "across(v, (~g))"),
    list(dots = rlang::quos(across(v, (f))), name = "across(v, (f))"),
    list(
      dots = rlang::quos(x = across(v, identity(rlang::quo(g)))), name = "x"
    ),
    list(
      dots = rlang::quos(across(v, quote(~ .data$g))),
      name = "across(v, quote(~.data$g))"
    ),
    list(
      dots = rlang::quos(across(v, identity(paste0), g)),
      name = "across(v, identity(paste0), g)"
    ),
    list(
      dots = rlang::quos(across(v, match.fun("paste0"), g)),
      name = "across(v, match.fun(\"paste0\"), g)"
    ),
    list(
      dots = rlang::quos(x = across(v, {
        return(paste0)
      }, g)),
      name = "x"
    )
  )
  expect_key_read_refusals(cases)
})

test_that("the value of a `.fns` call reads as native dtplyr's does", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(dtplyr_key_read_data())
  for (dots in list(
    rlang::exprs(across(v, (~ paste0(max(.data$g), sum(.data$.x))))),
    rlang::exprs(across(v, identity(~ dplyr::first(.data$g)))),
    rlang::exprs(across(v, (~ paste0(max(.data$g), ncol(.SD))))),
    rlang::exprs(across(
      v, identity(function(x, k, n) paste0(max(k), sum(x), n)), g, ncol(.SD)
    )),
    rlang::exprs(across(
      v, identity(function(x, k) deparse(sys.call()[[3L]])), max(g)
    )),
    rlang::exprs(across(v, identity(function(x) paste0(x, "!")))),
    rlang::exprs(across(v, (y ~ paste0(.data$g, .data$.x)))),
    rlang::exprs(across(v, quote(paste0), g))
  )) {
    expect_equal(
      as.data.frame(summarize_with_margins(step, !!!dots, .by = g)),
      as.data.frame(dplyr::summarise(step, !!!dots, .by = g)),
      info = deparse(dots)
    )
  }
  # rlang deprecates `[[` on a quosure.
  rlang::local_options(lifecycle_verbosity = "error")
  observed <- dplyr::collect(summarize_with_margins(
    step, across(v, identity(rlang::quo(max(.data$g)))), .by = g
  ))
  expect_identical(observed$v, c("a", "b"))
})

test_that("a lambda a `.fns` call returns reads its `.x` and `.` as columns", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr_key_read_data()
  for (name in c(".x", ".")) {
    names(data)[[1L]] <- name
    observed <- dplyr::collect(summarize_with_margins(
      dtplyr::lazy_dt(data),
      across(v, (~ paste0(!!call("$", quote(.data), rlang::sym(name)), "!"))),
      .by = dplyr::all_of(name)
    ))
    expect_identical(observed$v, c("1!", "2!", "4!"), info = name)
  }
})

test_that("a `.fns` call is evaluated once, where and as dtplyr does", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(dtplyr_key_read_data())
  evaluate <- function(summarize) {
    count <- 0L
    warned <- expect_warning(
      query <- summarize(step, across(v, {
        count <- count + 1L
        warning("from `.fns`")
        ~ max(.data$g)
      }), .by = g),
      "from `.fns`"
    )
    expect_identical(dplyr::collect(query)$v, c("a", "b"))
    list(count = count, call = conditionCall(warned))
  }
  native <- evaluate(dplyr::summarise)
  expect_identical(native$count, 1L)
  expect_identical(evaluate(summarize_with_margins), native)
})

test_that("dtplyr's own error stands for a parenthesized `~` lambda", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr_key_read_data()
  caught <- function(summarize, dot) {
    tryCatch(
      dplyr::collect(rlang::inject(
        summarize(dtplyr::lazy_dt(data), !!dot, .by = g)
      )),
      error = identity
    )
  }
  for (dot in rlang::exprs(
    across(v, (~ paste0(first(g), sum(.x)))),
    across(v, list(p = (~ max(g)))),
    across(v, list(p = (~ paste0(g, .x))))
  )) {
    native <- caught(dplyr::summarise, dot)
    observed <- caught(summarize_with_margins, dot)
    expect_s3_class(native, "error")
    expect_identical(class(observed), class(native), info = deparse(dot))
    expect_identical(
      conditionMessage(observed), conditionMessage(native),
      info = deparse(dot)
    )
  }
})

test_that("dtplyr keeps a key read that is one value per group", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr_key_read_data()
  reads <- list(
    quote(dplyr::first(g)), quote(max(g)), quote(unique(g)), quote(g[1]),
    quote(sum(nchar(g)))
  )
  for (read in reads) {
    for (grouping in list(
      list(.by = quote(g)), list(.by = quote(g), .grouping = quote(rollup(h)))
    )) {
      call <- rlang::inject(rlang::exprs(s = sum(v), x = !!read, !!!grouping))
      expected <- rlang::inject(summarize_with_margins(data, !!!call))
      observed <- dplyr::collect(rlang::inject(
        summarize_with_margins(dtplyr::lazy_dt(data), !!!call)
      ))
      expect_equal(
        as.data.frame(observed), as.data.frame(expected),
        info = deparse(read)
      )
    }
  }
  user_env <- new.env(
    parent = as.environment(match("package:marginplyr", search()) + 1L)
  )
  for (pair in list(
    list(quote(first(g)), quote(dplyr::first(g))),
    list(quote(last(g)), quote(dplyr::last(g))),
    list(quote(first(.data$g)), quote(dplyr::first(.data$g))),
    list(quote(last(.data[["g"]])), quote(dplyr::last(.data[["g"]]))),
    list(quote(first(!!rlang::quo(g))), quote(dplyr::first(g))),
    list(quote(across(v, ~ first(g))), quote(across(v, ~ dplyr::first(g)))),
    list(
      quote(across(v, list(a = ~ last(g)))),
      quote(across(v, list(a = ~ dplyr::last(g))))
    )
  )) {
    for (grouping in list(
      list(.by = quote(g)),
      list(.by = quote(g), .grouping = quote(marginplyr::rollup(h)))
    )) {
      summarise_dt <- function(x) {
        dot <- if (rlang::is_call(x, "across")) list(x) else list(x = x)
        call <- rlang::call2(
          quote(marginplyr::summarize_with_margins),
          quote(dtplyr::lazy_dt(data)), s = quote(sum(v)), !!!dot, !!!grouping
        )
        as.data.frame(dplyr::collect(eval(call, list(data = data), user_env)))
      }
      expect_equal(
        summarise_dt(pair[[1L]]), summarise_dt(pair[[2L]]),
        info = deparse(pair[[1L]])
      )
    }
  }
  # A reducing function keeps its rows and output names when a held key is
  # forwarded to it through `across()`'s `...`, which dplyr deprecates.
  rlang::local_options(lifecycle_verbosity = "quiet")
  for (call in list(
    rlang::exprs(across(v, function(x, k) max(paste0(k, x)), g), .by = g),
    rlang::exprs(
      across(c(v, i), function(x, k) max(paste0(k, x)), g, .names = "m_{.col}"),
      .by = g, .grouping = rollup(h)
    ),
    rlang::exprs(
      across(v, list(m = function(x, k) max(paste0(k, x))), g), .by = g
    ),
    rlang::exprs(
      across(v, !!function(x, k) max(paste0(k, x)), g), .by = g
    )
  )) {
    expected <- rlang::inject(summarize_with_margins(data, !!!call))
    observed <- dplyr::collect(rlang::inject(
      summarize_with_margins(dtplyr::lazy_dt(data), !!!call)
    ))
    expect_equal(
      as.data.frame(observed), as.data.frame(expected), info = deparse(call)
    )
  }
})

test_that("dtplyr keeps a key read of single-row groups", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(g = c("a", "b"), h = c("x", "x"), v = c(1, 2))
  expected <- summarize_with_margins(
    data, s = sum(v), x = paste0(g, "!"), .by = g, .grouping = rollup(h)
  )
  observed <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data), s = sum(v), x = paste0(g, "!"), .by = g,
    .grouping = rollup(h)
  ))
  expect_equal(as.data.frame(observed), as.data.frame(expected))
})

test_that("dtplyr reads a key as an ordinary column in a set that omits it", {
  skip_if_suggest_absent("dtplyr")
  # Every group of the set holding `g` is one row, so that set's check passes;
  # the Grand total set omits `g`, and its read is not checked (#2023).
  data <- data.frame(g = c("a", "b"), v = c(1, 2))
  # `expect_no_condition()` would also catch an internal tidyselect condition.
  expect_no_warning(expect_no_message(
    observed <- dplyr::collect(summarize_with_margins(
      dtplyr::lazy_dt(data), x = paste0(g, "!"), .grouping = rollup(g)
    ))
  ))
  expect_identical(nrow(observed), 4L)
  # The native summary of the ungrouped Grand total set returns the same rows.
  native <- dplyr::collect(
    dplyr::summarise(dtplyr::lazy_dt(data), x = paste0(g, "!"))
  )
  expect_identical(nrow(native), 2L)
})

test_that("dtplyr checks no summary that reads no held key", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr_key_read_data()
  expanded <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data), s = sum(v), extra = 1:2, .by = g
  ))
  expect_identical(nrow(expanded), 4L)
  value_name <- "v"
  read <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data), x = .data[[value_name]], .by = g
  ))
  expect_identical(nrow(read), 3L)
  # An index spliced with `!!` reaches the check unresolved; one written in the
  # call, or spliced by rlang::inject(), is resolved first. Here it names no
  # held key, by name, through a call, through a promise or through an active
  # binding, and each summary returns what native summarise() returns.
  index_of <- function(x) x
  delayedAssign("lazy_value", "v")
  makeActiveBinding("active_value", function() "v", environment())
  matches_native <- function(dots, nm = value_name) {
    observed <- dplyr::collect(
      summarize_with_margins(dtplyr::lazy_dt(data), !!!dots, .by = g)
    )
    expected <- dplyr::collect(
      dplyr::summarise(dtplyr::lazy_dt(data), !!!dots, .by = g)
    )
    expect_equal(
      as.data.frame(observed), as.data.frame(expected), info = deparse(dots)
    )
  }
  for (read in list(
    quote(.data[[value_name]]), quote(.data[[index_of(value_name)]]),
    quote(.data[[value_name[[1L]]]]), quote(.data[[lazy_value]]),
    quote(.data[[active_value]]), quote(.data[[nm]])
  )) {
    matches_native(rlang::exprs(x = paste0(!!read, "!")))
    matches_native(rlang::exprs(t = max(!!read)))
    matches_native(rlang::exprs(m = median(i), t = max(!!read)))
  }
  key_name <- "g"
  delayedAssign("lazy_key", "g")
  makeActiveBinding("active_key", function() "g", environment())
  for (spliced in list(
    quote(paste0(.data[[key_name]], "!")),
    quote(paste0(.data[[lazy_key]], "!")),
    quote(paste0(.data[[key_name[[1L]]]], "!")),
    quote(paste0(.data[[active_key]], "!"))
  )) {
    read <- dplyr::collect(summarize_with_margins(
      dtplyr::lazy_dt(data), x = !!spliced, .by = g
    ))
    expect_identical(nrow(read), 3L, info = deparse(spliced))
  }
  # An integer median() over groups of odd and even size stays in GForce
  # beside no key read (#1920).
  median <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data), m = median(i), .by = g,
    .grouping = rollup(h)
  ))
  expect_identical(nrow(median), 5L)
  # first() of a held key is not checked, so it keeps the same GForce call.
  beside_first <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data), m = median(i), t = first(g), .by = g,
    .grouping = rollup(h)
  ))
  expect_identical(sort(beside_first$t), c("a", "a", "a", "b", "b"))
  # The exemption is by name, so it holds where `first` is dplyr's too.
  if (!"package:dplyr" %in% search()) {
    suppressPackageStartupMessages(library("dplyr", character.only = TRUE))
    withr::defer(detach("package:dplyr", unload = FALSE))
  }
  beside_first <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data), m = median(i), t = first(g), .by = g,
    .grouping = rollup(h)
  ))
  expect_identical(sort(beside_first$t), c("a", "a", "a", "b", "b"))
  across_median <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data), across(i, ~ median(.x)), .by = g,
    .grouping = rollup(h)
  ))
  expect_identical(nrow(across_median), 5L)
  # Nothing forwarded through `across()`'s `...` reads a held key here.
  forwarded <- list(
    list(call = rlang::exprs(across(v, sum, na.rm = TRUE), .by = g), rows = 2L),
    list(call = rlang::exprs(across(v, paste0, "!"), .by = g), rows = 3L)
  )
  for (case in forwarded) {
    observed <- dplyr::collect(rlang::inject(
      summarize_with_margins(dtplyr::lazy_dt(data), !!!case$call)
    ))
    expect_identical(nrow(observed), case$rows, info = deparse(case$call))
    expect_identical(names(observed), c("g", "v"), info = deparse(case$call))
  }
  # An across() with no function reads each column as it is.
  for (dot in rlang::exprs(across(v), across(v, NULL), across(v, NULL, g))) {
    expected <- dplyr::collect(rlang::inject(
      dplyr::summarise(dtplyr::lazy_dt(data), !!dot, .by = g)
    ))
    observed <- dplyr::collect(rlang::inject(
      summarize_with_margins(dtplyr::lazy_dt(data), !!dot, .by = g)
    ))
    expect_equal(
      as.data.frame(observed), as.data.frame(expected),
      info = deparse(dot)
    )
  }
})

test_that("an unnamed dtplyr key read is named as dtplyr names it", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr_key_read_data()
  native <- function(dot) {
    dplyr::collect(rlang::inject(
      dplyr::summarise(dtplyr::lazy_dt(data), !!dot, .by = g)
    ))
  }
  margins <- function(dot) {
    rlang::inject(summarize_with_margins(dtplyr::lazy_dt(data), !!dot, .by = g))
  }
  cnd <- expect_error(
    dplyr::collect(margins(quote(paste0(g, "!")))),
    class = "marginplyr_key_read_cardinality_error"
  )
  expect_identical(cnd$summary, names(native(quote(paste0(g, "!"))))[[2L]])
  observed <- dplyr::collect(margins(quote(max(g))))
  expect_identical(names(observed), names(native(quote(max(g)))))
})

test_that("dtplyr keeps a function that reads a key in its own mask", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr_key_read_data()
  data$l <- list(list(a = 1), list(a = 2), list(a = 4))
  # reads_dtplyr_key() does not count a read inside with()'s expression, so
  # the function is inlined with no check around it.
  expected <- dplyr::collect(dplyr::summarise(
    dtplyr::lazy_dt(data), across(l, with, is.character(g)), .by = g
  ))
  observed <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data), across(l, with, is.character(g)), .by = g
  ))
  expect_equal(as.data.frame(observed), as.data.frame(expected))
})

test_that("dtplyr reads a caller's `.data` as native dtplyr does", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr_key_read_data()
  .data <- list(g = c("G1", "G2", "G3"), v = c("V1", "V2", "V3"))
  for (nm in c("g", "v")) {
    for (read in list(
      quote((.data)[[nm]]), quote(.data[[exact = TRUE, nm]])
    )) {
      expected <- dplyr::collect(
        dplyr::summarise(dtplyr::lazy_dt(data), x = !!read, .by = g)
      )
      observed <- dplyr::collect(
        summarize_with_margins(dtplyr::lazy_dt(data), x = !!read, .by = g)
      )
      expect_equal(
        as.data.frame(observed), as.data.frame(expected),
        info = paste(nm, deparse(read))
      )
    }
  }
})

test_that("a dtplyr key read refusal names the summary and the call", {
  skip_if_suggest_absent("dtplyr")
  query <- summarize_with_margins(
    dtplyr::lazy_dt(dtplyr_key_read_data()), s = sum(v), x = paste0(g, "!"),
    .by = g
  )
  expect_snapshot(dplyr::collect(query), error = TRUE)
})

test_that("`.SD` holds in each grouping set what native dtplyr's holds", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(key = c(5, 5, 7), v = c(1, 2, 4), i = c(10, 20, 30))
  step <- dtplyr::lazy_dt(data)
  written <- rlang::exprs(
    total = sum(.SD), n = ncol(.SD), names = toString(names(.SD)),
    dot = sum(.), dot_n = length(.)
  )
  held <- data.frame(
    total = c(33, 34), n = 2L, names = "v, i", dot = c(33, 34), dot_n = 2L
  )
  omitted <- data.frame(
    total = 84, n = 3L, names = "key, v, i", dot = 84, dot_n = 3L
  )
  summaries <- function(query) as.data.frame(dplyr::collect(query))[-1L]
  expect_equal(
    summaries(summarize_with_margins(step, !!!written, .by = key)), held
  )
  expect_equal(
    summaries(summarize_with_margins(dplyr::group_by(step, key), !!!written)),
    held
  )
  expect_equal(
    summaries(summarize_with_margins(
      step, !!!written, .grouping = rollup(key)
    )),
    rbind(held, omitted)
  )
  # A set that omits one of two keys keeps that key alone.
  observed <- dplyr::collect(summarize_with_margins(
    step, names = toString(names(.SD)), .grouping = cube(key, v), .id = "set"
  ))
  expect_identical(
    unique(as.data.frame(observed)[c("set", "names")])$names,
    c("i", "v, i", "key, i", "key, v, i")
  )
  data$key <- c("a", "a", "b")
  observed <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data), total = sum(.SD), .by = key
  ))
  expect_equal(observed$total, c(33, 34))
})

test_that("a read that hides its name finds `.SD`, and a key beside it", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(
    data.frame(key = c(5, 5, 7), v = c(1, 2, 4), i = c(10, 20, 30))
  )
  # One call each: data.table looks for these names in all summaries at once.
  summaries <- function(...) {
    query <- summarize_with_margins(step, ..., .grouping = rollup(key))
    unname(as.list(dplyr::collect(query))[-1L])
  }
  columns <- c(2L, 2L, 3L)
  expect_identical(summaries(ncol(get(".SD"))), list(columns))
  expect_identical(summaries(ncol(mget(".SD")[[1L]])), list(columns))
  expect_identical(summaries(ncol(eval(quote(.SD)))), list(columns))
  expect_identical(summaries(ncol(eval(str2lang(".SD")))), list(columns))
  keys <- c(10, 7, 17)
  expect_equal(summaries(sum(get("key")), ncol(.SD)), list(keys, columns))
  expect_equal(
    summaries(sum(eval(str2lang("key"))), ncol(.SD)), list(keys, columns)
  )
  expect_equal(
    summaries(ncol(.SD), sum(eval(str2lang("key")))), list(columns, keys)
  )
})

test_that("`.SD` holds the caller's columns beside a share or a helper", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(key = c(5, 5, 7), v = c(1, 2, 4), i = c(10, 20, 30))
  summaries <- function(data, ...) {
    query <- expect_no_warning(summarize_with_margins(
      dtplyr::lazy_dt(data), ..., .grouping = rollup(key)
    ))
    as.list(expect_no_warning(dplyr::collect(query)))[-1L]
  }
  expect_equal(
    summaries(
      data, s = sum(eval(str2lang("v"))), p = share_of_total(s),
      total = sum(.SD), names = toString(names(.SD))
    ),
    list(
      s = c(3, 4, 7), p = c(3, 4, 7) / 7, total = c(33, 34, 84),
      names = c("v, i", "v, i", "key, v, i")
    )
  )
  expect_equal(
    summaries(data, bit = grouping_bit(key), n = ncol(.SD)),
    list(bit = c(0L, 0L, 1L), n = c(2L, 2L, 3L))
  )
  # A column data.table shadows is renamed beside a share.
  data$.xSD <- 100
  expect_equal(
    summaries(data, s = sum(v), p = share_of_total(s), total = sum(.SD)),
    list(s = c(3, 4, 7), p = c(3, 4, 7) / 7, total = c(233, 134, 384))
  )
  # A column of that name is read in place of the pronoun, so `.SDcols` has
  # nothing to apply to.
  names(data)[[4L]] <- ".SD"
  expect_equal(
    summaries(data, s = sum(v), p = share_of_total(s), total = sum(.SD)),
    list(s = c(3, 4, 7), p = c(3, 4, 7) / 7, total = c(200, 100, 300))
  )
})

test_that("`.SD` holds an omitted key whose name data.table locks", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(
    data.frame(.BY = c(5, 5, 7), v = c(1, 2, 4), i = c(10, 20, 30))
  )
  observed <- dplyr::collect(summarize_with_margins(
    step, total = sum(.SD), n = ncol(.SD), first = sum(.SD[[1L]]),
    .grouping = rollup(.BY)
  ))
  expect_equal(
    as.list(observed)[-1L],
    list(total = c(33, 34, 84), n = c(2L, 2L, 3L), first = c(3, 4, 17))
  )
})

test_that("a read of a column beside `.SD` keeps its value and its form", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(key = c(5, 5, 7), v = c(1, 2, 4), i = c(1L, 2L, 4L))
  data$l <- structure(data$v, label = "L")
  summaries <- function(data, ...) {
    query <- summarize_with_margins(
      dtplyr::lazy_dt(data), ..., .grouping = rollup(key)
    )
    as.list(dplyr::collect(query))[-1L]
  }
  # Neither `get()`, `mget()` nor `eval()` names the key here.
  expect_equal(
    summaries(
      data, n = ncol(.SD), s = sum(get0("key")), p = share_of_total(s)
    ),
    list(n = c(3L, 3L, 4L), s = c(10, 7, 17), p = c(10, 7, 17) / 17)
  )
  labelled <- structure(c(1.5, 4, 7 / 3), label = "L")
  expect_equal(
    summaries(data, x = mean(l), y = sum(eval(str2lang("v")))),
    list(x = labelled, y = c(3, 4, 7))
  )
  expect_equal(
    summaries(data, x = mean(.SD$l), y = mean(l)),
    list(x = labelled, y = labelled)
  )
  expect_equal(
    summaries(
      data, s = mean(eval(str2lang("l"))), p = share_of_total(s)
    ),
    list(s = labelled, p = c(1.5, 4, 7 / 3) / (7 / 3))
  )
  setting <- list(x = c(1.5, 4, 2))
  expect_equal(summaries(data, x = median(i, na.rm = eval(TRUE))), setting)
  for (name in c("max", "min", "prod", "sd", "sum", "var", "weighted.mean")) {
    call <- rlang::call2(name, quote(v), na.rm = quote(eval(TRUE)))
    expect_equal(summaries(data, y = !!call, x = median(i))["x"], setting)
  }
  # data.table's own versions of these refuse them, in native dtplyr too.
  for (call in expression(
    first(v, na.rm = eval(TRUE)), last(v, na.rm = eval(TRUE)),
    mean(v, na.rm = eval(TRUE), trim = 0)
  )) {
    argument <- if (rlang::is_call(call, "mean")) "trim = 0" else "na.rm = "
    expect_error(summaries(data, x = !!call), argument, fixed = TRUE)
  }
  expect_error(
    summaries(data, y = shift(v, eval(1L)), x = median(i)), "recycle"
  )
  expect_equal(
    summaries(
      data, s = sum(v, na.rm = eval(TRUE)), p = share_of_total(s),
      n = ncol(eval(str2lang(".SD")))
    ),
    list(s = c(3, 4, 7), p = c(3, 4, 7) / 7, n = c(3L, 3L, 4L))
  )
  expect_equal(
    summaries(data, x = max(i, ncol(.SD) + 4L)), list(x = c(7L, 7L, 8L))
  )
  expect_equal(
    summaries(data, x = sum(.SD, na.rm = eval(TRUE))), list(x = c(9, 12, 38))
  )
  # The key would be a fourth column where it is held.
  data$v[[2L]] <- NA
  expect_equal(
    summaries(
      data, x = sum(v, na.rm = ncol(eval(str2lang(".SD"))) > 3L),
      y = toString(i)
    ),
    list(x = c(NA, 4, 5), y = c("1, 2", "4", "1, 2, 4"))
  )
  data$v[[2L]] <- 2
  expect_equal(
    summaries(data, x = prod(v, ncol(eval(str2lang(".SD"))))),
    list(x = c(6, 12, 32))
  )
  expect_equal(
    summaries(data, x = sum(ncol(eval(str2lang(".SD"))), 0L)),
    list(x = c(3L, 3L, 4L))
  )
  data$eval <- 1:3
  expect_equal(
    summaries(data, x = median(i), y = sum(eval)),
    list(x = c(1.5, 4, 2), y = c(3L, 3L, 6L))
  )
  expect_equal(
    summaries(data, x = sum(eval) + ncol(eval(str2lang(".SD")))),
    list(x = c(3L, 3L, 6L) + c(4L, 4L, 5L))
  )
  names(data)[[5L]] <- ".SD"
  observed <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data), x = median(i), y = sum(.SD), .by = key
  ))
  expect_equal(as.list(observed)[-1L], list(x = c(1.5, 4), y = c(3L, 3L)))
  # The argument of a `mean()` can be `.SD` itself, which R's own returns `NA`
  # for. A key named `.` puts the call out of data.table's, which fails.
  names(data)[[1L]] <- "."
  observed <- suppressWarnings(dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data[1:3]), x = mean(.), .by = .
  )))
  expect_identical(observed$x, c(NA_real_, NA_real_))
})

test_that("a `quote()` or `{` of the caller's leaves `.SD` readable", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(key = c(5, 5, 7), v = c(1, 2, 4))
  count <- function(step) {
    dplyr::collect(summarize_with_margins(step, n = ncol(.SD), .by = key))$n
  }
  quoting <- function() {
    quote <- function(...) stop("The caller's `quote()` ran.")
    dtplyr::lazy_dt(data)
  }
  expect_identical(count(quoting()), c(1L, 1L))
  bracing <- function() {
    `{` <- function(...) stop("The caller's `{` ran.")
    dtplyr::lazy_dt(data)
  }
  expect_identical(count(bracing()), c(1L, 1L))
})

test_that("a caller's function reads its argument on `.SD` as written", {
  skip_if_suggest_absent("dtplyr")
  # data.table computes a call of these names on a column, but not these.
  first <- sum <- mean <- function(...) {
    toString(as.character(substitute(list(...)))[-1L])
  }
  step <- dtplyr::lazy_dt(data.frame(key = c(5, 5, 7), v = c(1, 2, 4)))
  text <- function(...) {
    dplyr::collect(summarize_with_margins(step, ..., .by = key))$x
  }
  expect_identical(text(x = first(.SD$v)), rep(".SD$v", 2L))
  expect_identical(text(x = sum(.SD, na.rm = TRUE)), rep(".SD, TRUE", 2L))
  expect_identical(text(x = sum(v, eval(1))), rep("v, eval(1)", 2L))
  expect_identical(text(x = mean(.SD, "a")), rep(".SD, a", 2L))
  expect_identical(
    text(x = mean(.SD, na.rm = TRUE, trim = 0)), rep(".SD, TRUE, 0", 2L)
  )
})

dtplyr_by_name_data <- function() {
  data.frame(
    key = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4),
    i = c(1L, 2L, 4L)
  )
}

test_that("`.BY` holds the grouping keys under their own names", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(dtplyr_by_name_data())
  written <- rlang::exprs(
    paste = paste0(.BY$key, "!"), null = is.null(.BY$key),
    max = max(.BY$key), names = toString(names(.BY)), field = .BY$key,
    index = .BY[["key"]], position = .BY[[1L]], length = length(.BY)
  )
  # One call each, so that no summary finds the names another needed.
  summaries <- function(data, ...) {
    lapply(written, function(summary) {
      dplyr::collect(summarize_with_margins(data, x = !!summary, ...))$x
    })
  }
  held <- list(
    paste = c("a!", "b!"), null = c(FALSE, FALSE), max = c("a", "b"),
    names = c("key", "key"), field = c("a", "b"), index = c("a", "b"),
    position = c("a", "b"), length = c(1L, 1L)
  )
  expect_identical(summaries(step, .by = key), held)
  expect_identical(summaries(dplyr::group_by(step, key)), held)
  expect_identical(
    summaries(step, .by = key, .grouping = rollup(h)),
    list(
      paste = c("a!", "a!", "b!", "a!", "b!"), null = rep(FALSE, 5L),
      max = c("a", "a", "b", "a", "b"),
      names = rep(c("key, h", "key"), 3:2), field = c("a", "a", "b", "a", "b"),
      index = c("a", "a", "b", "a", "b"),
      position = c("a", "a", "b", "a", "b"), length = rep(2:1, 3:2)
    )
  )
})

test_that("the names of `.BY` are each grouping set's keys, `.by` first", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(dtplyr_by_name_data())
  names_of <- function(...) {
    query <- summarize_with_margins(step, x = toString(names(.BY)), ...)
    dplyr::collect(query)$x
  }
  expect_identical(
    names_of(.by = h, .grouping = rollup(key)), rep(c("h, key", "h"), 3:2)
  )
  expect_identical(
    names_of(.grouping = grouping_sets(key, c(h, key))),
    rep(c("key", "key, h"), 2:3)
  )
  expect_identical(names_of(.by = c(key, key)), c("key", "key"))
  expect_error(names_of(.grouping = rollup(key)), "'.BY'", fixed = TRUE)
  .BY <- list(mine = 1) # nolint: object_name_linter. data.table's name.
  expect_identical(names_of(.grouping = rollup(key)), c("key", "key", "mine"))
})

test_that("a read that hides its name finds the names of `.BY`", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(dtplyr_by_name_data())
  name <- ".BY"
  code <- quote(names(.BY))
  # One call each, so that no summary finds the names another needed.
  reads <- rlang::exprs(
    get(".BY")$key, base::get(".BY")$key, get(name)$key,
    get(paste0(".", "BY"))$key, (get)(paste0(".", "BY"))$key,
    do.call(get, list(paste0(".", "BY")))$key,
    get0(".BY")$key, get0(paste0(".", "BY"))$key, mget(".BY")[[1L]]$key,
    mget(c("v", ".BY"))[[2L]]$key, mget(!!c("v", ".BY"))[[2L]]$key,
    mget(paste0(".", "BY"))[[1L]]$key,
    mget(c("v", paste0(".", "BY")))[[2L]]$key,
    eval(quote(.BY$key)), eval(quote(get(paste0(".", "BY"))))$key,
    eval(str2lang(".BY$key")), eval(expression(.BY$key)),
    evalq(.BY$key), !!rlang::quo(.BY$key),
    local({
      held <- .BY
      held$key
    }), (function() .BY$key)(), (function(held = .BY) held$key)(),
    (function() data.frame(a = .BY$key)[, "a"])(),
    dplyr::summarise(.SD, z = .BY$key)$z
  )
  for (read in reads) {
    query <- summarize_with_margins(step, x = !!read, .by = key)
    expect_identical(
      dplyr::collect(query)$x, c("a", "b"), info = rlang::expr_text(read)
    )
  }
  query <- summarize_with_margins(step, x = eval(code), .by = key)
  expect_identical(dplyr::collect(query)$x, c("key", "key"))
  across_reads <- rlang::exprs(
    across(v, ~ paste0(.BY$key, sum(.x))),
    across(v, function(x, held) paste0(held$key, sum(x)), held = .BY),
    across(v, function(x, held) paste0(held, sum(x)), .BY$key),
    across(v, list(function(x) paste0(.BY$key, sum(x))))
  )
  for (read in across_reads) {
    query <- summarize_with_margins(step, !!read, .by = key)
    expect_identical(
      dplyr::collect(query)[[2L]], c("a3", "b4"), info = rlang::expr_text(read)
    )
  }
})

test_that("a summary beside a read of `.BY` keeps its value", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr_by_name_data()
  data$eval <- 1:3
  data$get <- 4:6
  step <- dtplyr::lazy_dt(data)
  summaries <- function(...) {
    query <- summarize_with_margins(step, ..., .by = key)
    as.list(dplyr::collect(query))[-1L]
  }
  # data.table computes an integer `median()` of groups of odd and even size
  # itself, or fails.
  expect_equal(
    summaries(x = median(i), y = sum(eval), z = sum(get)),
    list(x = c(1.5, 4), y = c(3L, 3L), z = c(9L, 6L))
  )
  # It evaluates the setting where there is no `.BY` of its own.
  .BY <- list(mine = 1) # nolint: object_name_linter. data.table's name.
  expect_equal(
    summaries(x = median(i, na.rm = eval(str2lang("TRUE")))),
    list(x = c(1.5, 4))
  )
  expect_identical(.BY, list(mine = 1))
  get0 <- function() 5
  expect_equal(summaries(x = get0()), list(x = c(5, 5)))
  # rlang signals on `[` of a quosure, which stays one in a literal.
  rlang::local_options(lifecycle_verbosity = "error")
  held <- 7
  expect_identical(
    summaries(across(v, list(a = function(x) {
      paste(sum(x), rlang::eval_tidy(!!rlang::quo(held)))
    }))),
    list(v_a = c("3 7", "4 7"))
  )
})

test_that("a summary that reads no `.BY` keeps its query", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr_by_name_data()
  step <- dtplyr::lazy_dt(data)
  names_by <- function(input, ...) {
    query <- summarize_with_margins(input, ..., .grouping = rollup(key))
    text <- paste(deparse(dplyr::show_query(query)), collapse = "")
    grepl("name_dtplyr_by", text, fixed = TRUE)
  }
  expect_true(names_by(step, x = length(.BY[[1L]])))
  columns <- c("v", "i")
  name <- "v"
  unread <- rlang::exprs(
    sum(v), median(i), sum(get("v")), sum(get0("v")), sum(get(name)),
    sum(eval(quote(v))), sum(unlist(mget(columns))),
    sum(unlist(mget(c("v", "i")))), median(i, na.rm = eval(TRUE)), ncol(.SD)
  )
  for (summary in unread) {
    expect_false(names_by(step, x = !!summary), info = deparse(summary))
  }
  expect_false(names_by(step, `.BY` = sum(v), p = share_of_total(`.BY`)))
  # A column of that name is read in place of data.table's list.
  data$.BY <- c(1, 2, 4)
  step <- dtplyr::lazy_dt(data)
  expect_false(names_by(step, s = sum(.BY), p = share_of_total(s)))
})

test_that("`.BY` holds the keys' names beside a share", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(dtplyr_by_name_data())
  summaries <- function(...) {
    query <- expect_no_warning(summarize_with_margins(
      step, ..., .by = h, .grouping = rollup(key)
    ))
    as.list(expect_no_warning(dplyr::collect(query)))[-(1:2)]
  }
  v <- c(1, 4, 2, 5, 2)
  names <- rep(c("h, key", "h"), 3:2)
  parent <- c(0.2, 0.8, 1, 1, 1)
  expect_equal(
    summaries(s = sum(v) * nchar(.BY$h), p = share_of_parent(s)),
    list(s = v, p = parent)
  )
  expect_identical(
    summaries(s = sum(v), p = share_of_parent(s), x = .BY$h)$x,
    c("p", "p", "q", "p", "q")
  )
  expect_equal(
    summaries(
      `.BY` = sum(v), x = toString(names(get(".BY"))),
      p = share_of_parent(`.BY`)
    ),
    list(`.BY` = v, x = names, p = parent)
  )
  expect_equal(
    summaries(
      s = sum(v), p = share_of_parent(s),
      across(v, function(x, f) f(x), f = list(function(x, held = .BY) {
        toString(names(held))
      })[[1L]])
    ),
    list(s = v, p = parent, v = names)
  )
})

test_that("a share takes its source from the right side of a `~`", {
  skip_if_suggest_absent("dtplyr")
  input <- dtplyr::lazy_dt(dtplyr_key_read_data())
  summarize <- function(...) {
    as.data.frame(dplyr::collect(
      summarize_with_margins(input, ..., .grouping = rollup(g))
    ))
  }
  cases <- list(
    list(fns = quote(sum(.x) ~ max(.x)), column = "v"),
    list(fns = quote(list(a = sum(.x) ~ max(.x))), column = "v_a"),
    list(fns = quote(5 ~ sum(.x)), column = "v"),
    list(fns = quote(n() ~ sum(.x)), column = "v"),
    list(fns = quote(y ~ sum(.x)), column = "v"),
    list(fns = quote(y ~ sum(.data$.x)), column = "v"),
    list(fns = quote(. ~ sum(.x)), column = "v")
  )
  for (case in cases) {
    info <- deparse1(case$fns)
    source <- rlang::expr(across(v, !!case$fns))
    plain <- summarize(!!source)
    observed <- summarize(
      !!source, p = share_of_total(!!rlang::sym(case$column))
    )
    expect_identical(observed[names(plain)], plain, info = info)
    # The Grand total holds the largest value in each case.
    value <- observed[[case$column]]
    expect_equal(observed$p, value / max(value), info = info)
  }
})

test_that("a share reads a `~` lambda in parentheses as written without them", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr_key_read_data()
  step <- rlang::inject(dtplyr::lazy_dt(!!data), globalenv())
  summarize <- function(source, share) {
    observed <- dplyr::collect(summarize_with_margins(
      step, !!source, p = share_of_total(!!share), .grouping = rollup(g)
    ))
    as.data.frame(observed)[-1L]
  }
  v <- c(3, 4, 7)
  expected <- data.frame(v = v, p = v / 7)
  # jarl-ignore unnecessary_parentheses: Redundant pairs are the input.
  for (fns in rlang::exprs(
    (~ sum(.data$.x)), ((~ sum(.data$.x))), (~ sum(.x)), (y ~ sum(.x))
  )) {
    expect_equal(
      summarize(rlang::expr(across(v, !!fns)), quote(v)),
      expected, info = deparse1(fns)
    )
  }
  expect_equal(
    summarize(quote(across(v, list(a = (~ sum(.x))))), quote(v_a)),
    data.frame(v_a = v, p = v / 7)
  )
  v <- c(13, 14, 17)
  expect_equal(
    summarize(
      quote(across(v, (~ sum(.data$.x) + 10 * nchar(max(.data$g))))), quote(v)
    ),
    data.frame(v = v, p = v / 17)
  )
  v <- c(3, 4, 107)
  expect_equal(
    summarize(
      quote(across(v, (~ sum(.data$.x) + 100 * grouping_bit(g)))), quote(v)
    ),
    data.frame(v = v, p = v / 107)
  )
  expect_error(
    summarize(quote(across(v, (~ sum(.x)), na.rm = TRUE)), quote(v)),
    "does not support `...` when a purrr-style lambda is used", fixed = TRUE
  )
})

test_that("a call in a share's across() list() is made where its caller is", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(
    g = c("a", "a", "b"), k = c(10, 20, 30), w = c(1, 3, 1), v = c(1, 2, 4)
  )
  k <- 2
  w <- 5
  times <- function(k) {
    force(k)
    function(x, n = 0) sum(x) * k[1] + n
  }
  total <- function(x) sum(x) * w
  compose <- function(outer, inner) function(x) outer(inner(x))
  weighted <- function() function(x) sum(x * w)
  scaled <- function(k, f) {
    force(k)
    f <- rlang::as_function(f)
    function(x) f(x) * k[1]
  }
  steps <- list(
    here = dtplyr::lazy_dt(data),
    elsewhere = rlang::inject(dtplyr::lazy_dt(!!data), globalenv())
  )
  summarize <- function(step, source, share) {
    observed <- dplyr::collect(summarize_with_margins(
      step, !!source, p = share_of_total(!!share), .grouping = rollup(g)
    ))
    as.data.frame(observed)[-1L]
  }
  cases <- list(
    list(quote(across(v, list(a = times(k)))), c(6, 8, 14)),
    list(quote(across(v, list(a = times(k)), .names = "{.col}_a")),
         c(6, 8, 14)),
    list(quote(across(v, list(a = times(k)), n = 1)), c(7, 9, 15)),
    list(quote(across(v, list(a = times(k)), n = nchar(max(g)))), c(7, 9, 15)),
    list(quote(across(v, list(a = times(grouping_bit(g) + 1)))), c(3, 4, 14)),
    list(quote(across(v, list(a = identity(\(x) sum(x * w))))), c(7, 4, 11)),
    list(quote(across(v, list(a = identity(~ sum(.x * w))))), c(7, 4, 11)),
    list(
      quote(across(
        v, list(a = identity(\(x) sum(x * w))), .names = "{.col}_a"
      )),
      c(7, 4, 11)
    ),
    list(quote(across(v, list(a = rlang::as_function(~ sum(.x))))), c(3, 4, 7)),
    list(quote(across(v, list(a = base::sum))), c(3, 4, 7)),
    list(quote(across(v, list(a = compose(\(x) sum(x * w), abs)))),
         c(15, 20, 35)),
    list(quote(across(v, list(a = (\(n) {
      force(n)
      \(x) sum(x * w) * n
    })(k)))), c(30, 40, 70)),
    list(quote(across(v, list(a = weighted()))), c(15, 20, 35)),
    list(quote(across(v, list(a = scaled(k, \(x) sum(x))))), c(6, 8, 14)),
    list(
      quote(across(v, list(
        a = scaled(k, \(x) sum(subset(data.frame(v = x), v > 1)$v))
      ))),
      c(4, 8, 12)
    )
  )
  for (case in cases) {
    expected <- data.frame(v_a = case[[2L]], p = case[[2L]] / case[[2L]][[3L]])
    for (made in names(steps)) {
      expect_equal(
        summarize(steps[[made]], case[[1L]], quote(v_a)), expected,
        info = paste(made, deparse1(case[[1L]]))
      )
    }
  }
  expect_error(
    summarize(
      steps$here, quote(across(v, list(a = identity(\(x) x)))), quote(v_a)
    ),
    class = "marginplyr_share_cardinality_error"
  )
  observed <- dplyr::collect(summarize_with_margins(
    steps$here, across(v, list(a = identity(total))), p = share_of_total(v_a),
    .grouping = rollup(g)
  ))
  expect_equal(observed$v_a, c(15, 20, 35))
  step <- local({
    step_total <- function(x) sum(x) * 10
    dtplyr::lazy_dt(data)
  })
  expect_equal(
    summarize(step, quote(across(v, list(a = (step_total)))), quote(v_a))$v_a,
    c(30, 40, 70)
  )
  expect_error(
    summarize(steps$here, quote(across(v, list(a = times(v)))), quote(v_a)),
    "object 'v' not found", fixed = TRUE
  )
  expect_error(
    summarize(steps$here, quote(across(v, list(a = quote(sum)))), quote(v_a)),
    "attempt to apply non-function", fixed = TRUE
  )
  rm(w)
  for (step in steps) {
    expect_error(
      summarize(
        step, quote(across(v, list(a = compose(\(x) sum(x * w), abs)))),
        quote(v_a)
      ),
      "object 'w' not found", fixed = TRUE
    )
  }
})

test_that("a share reads an across() function over a column named `.BY`", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(
    data.frame(g = c("a", "a", "b"), w = c(1, 3, 1), .BY = c(1, 2, 4))
  )
  for (case in list(
    list(quote(list(a = identity(\(x) sum(x * w)))), c(7, 4, 11)),
    list(quote(list(a = (~ sum(.x)))), c(3, 4, 7)),
    list(quote(list(a = base::sum)), c(3, 4, 7)),
    list(str2lang("list(a = base:::sum)"), c(3, 4, 7))
  )) {
    observed <- dplyr::collect(summarize_with_margins(
      step, across(.BY, !!case[[1L]]), p = share_of_total(.BY_a),
      .grouping = rollup(g)
    ))
    expect_equal(observed$.BY_a, case[[2L]], info = deparse1(case[[1L]]))
    expect_equal(observed$p, case[[2L]] / case[[2L]][[3L]])
  }
})

test_that("a share of an across() given a quosure deprecates nothing", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(dtplyr_key_read_data())
  rlang::local_options(lifecycle_verbosity = "error")
  fn <- rlang::quo(~ sum(.data$.x))
  for (source in rlang::exprs(
    across(v, !!fn), across(v, (!!fn)),
    across(v, list(a = !!fn)), across(v, list(a = (!!fn)))
  )) {
    share <- if (grepl("list(", deparse1(source), fixed = TRUE)) "v_a" else "v"
    error <- expect_error(dplyr::collect(summarize_with_margins(
      step, !!source, p = share_of_total(!!rlang::sym(share)),
      .grouping = rollup(g)
    )))
    expect_no_match(conditionMessage(error), "deprecated")
  }
})

expect_quosure_values <- function(expected, ...) {
  data <- dtplyr_key_read_data()
  rlang::local_options(lifecycle_verbosity = "error")
  observed <- dplyr::collect(
    summarize_with_margins(dtplyr::lazy_dt(data), ..., .by = "g")
  )
  expect_equal(as.data.frame(observed)[-1L], expected)
}

test_that("dtplyr deprecates nothing in a summary with an injected quosure", {
  skip_if_suggest_absent("dtplyr")
  total <- function(x) {
    expect_quosure_values(data.frame(w = c(3, 4)), w = sum({{ x }}))
  }
  total(v)
})

test_that("dtplyr deprecates nothing in an across() given a quosure", {
  skip_if_suggest_absent("dtplyr")
  expect_quosure_values(
    data.frame(v = c(3, 4)), across(v, !!rlang::quo(sum(.x)))
  )
  expect_quosure_values(
    data.frame(v = c(3, 4), p = c(1, 1)),
    across(v, !!rlang::quo(sum(.x))), p = share_of_total(v)
  )
  # One that reads a held key is rewritten around its check.
  expect_quosure_values(
    data.frame(v = c("2a", "4b")),
    across(v, !!rlang::quo(paste0(max(.x), max(g))))
  )
})

# `summaries` is a list of quosures, each one value per group.
nested_key_values <- function(summaries, ..., data = NULL,
                              verb = summarize_with_margins) {
  data <- data %||% dtplyr::lazy_dt(data.frame(
    g = c("a", "a", "b", "b"), v = c(1, 2, 3, 4)
  ))
  out <- as.data.frame(dplyr::collect(verb(data, !!!summaries, ...)))
  as.list(out[order(out$g), names(summaries), drop = FALSE])
}

test_that("a nested call reads a held key as the group's value (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  summaries <- rlang::quos(
    value = sum(with(filter(.SD, v > 1), v * nchar(g))),
    grouped = sum(summarise(.SD, z = sum(v[g == "a"]), .by = v)$z),
    shorter = nrow(filter(filter(.SD, v > 1), g == "a")),
    pronoun = nrow(filter(.SD, .data$g == "a")),
    by = nrow(filter(.SD, g == "a", .by = v)),
    bracket = nrow(.SD[v > 1][g == "a"])
  )
  expected <- list(
    value = c(2, 7), grouped = c(3, 0), shorter = 1:0, pronoun = c(2L, 0L),
    by = c(2L, 0L), bracket = 1:0
  )
  expect_identical(nested_key_values(summaries, .by = "g"), expected)
  expect_identical(
    nested_key_values(summaries, .by = "g", verb = dplyr::summarise), expected
  )
})

test_that("a nested call finds a held key by every spelling (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  nm <- "g"
  # rlang writes the index's value into a call it captures itself.
  computed <- quote(.data[[nm]] == "a")
  own <- rlang::new_quosure(computed, rlang::env(rlang::base_env(), nm = "g"))
  summaries <- c(
    rlang::quos(
      quosure = nrow(filter(filter(.SD, v > 1), !!rlang::quo(g == "a"))),
      quosure_pronoun = nrow(filter(
        filter(.SD, v > 1), !!rlang::quo(.data$g == "a")
      )),
      quosure_index = nrow(filter(filter(.SD, v > 1), !!own)),
      quosure_verb = nrow(filter(
        filter(.SD, v > 1),
        !!rlang::quo(nrow(filter(data.frame(q = 1), g == "a")) == 1)
      )),
      index = nrow(filter(filter(.SD, v > 1), .data[["g"]] == "a")),
      get = nrow(filter(filter(.SD, v > 1), get("g") == "a")),
      get_computed = nrow(filter(filter(.SD, v > 1), get(letters[7]) == "a")),
      dot = nrow(filter(filter(., v > 1), .data$g == "a")),
      get_data = nrow(filter(filter(get(".SD"), v > 1), g == "a")),
      assigned = {
        kept <- filter(.SD, v > 1)
        nrow(filter(kept, g == "a"))
      },
      literal = (function(d) nrow(filter(d, g == "a")))(filter(.SD, v > 1)),
      dots = (function(...) sum(filter(..., g == "a")$v > 1))(.SD, v > 0),
      parenthesized = nrow((filter(filter(.SD, v > 1), g == "a")))
    ),
    list(
      computed = rlang::new_quosure(rlang::expr(
        nrow(filter(filter(.SD, v > 1), !!computed))
      ), environment()),
      within_verb = rlang::new_quosure(rlang::expr(
        nrow(filter(.SD[1L], with(filter(.SD, v > 1), any(!!computed))))
      ), environment()),
      scoped = rlang::new_quosure(rlang::expr(
        nrow(filter_at(filter(.SD, v > 1), "v", any_vars(!!computed)))
      ), environment())
    )
  )
  expected <- rlang::rep_named(names(summaries), list(1:0))
  query <- summarize_with_margins(
    dtplyr::lazy_dt(data.frame(g = c("a", "a", "b", "b"), v = 1:4)),
    !!!summaries, .by = g
  )
  # A query can be collected again.
  for (i in 1:2) {
    out <- as.data.frame(dplyr::collect(query))
    expect_identical(as.list(out[-1L]), expected)
  }
  # data.table finds the key's name in no other summary here.
  expect_identical(
    nested_key_values(summaries["computed"], .by = "g"), expected["computed"]
  )
  # The index names a column of the nested data.
  nm <- "v"
  other <- list(w = rlang::new_quosure(
    quote(nrow(filter(filter(.SD, v > 1), .data[[nm]] == 3))), environment()
  ))
  expect_identical(nested_key_values(other, .by = "g"), list(w = 0:1))
  absent <- rlang::new_quosure(quote(.data[[absent]] == "a"), rlang::base_env())
  query <- summarize_with_margins(
    dtplyr::lazy_dt(data.frame(g = "a", v = 1)),
    w = nrow(filter(.SD, !!absent)), .by = g
  )
  expect_error(dplyr::collect(query), "absent", fixed = TRUE)
})

# magrittr fixes the pipes' names, and their infix spellings are what the
# rewrite reads.
# nolint start: object_name_linter, pipe_consistency_linter.
test_that("each call beside nested data reads a held key's value (#2219)", {
  skip_if_suggest_absent("dtplyr")
  skip_if_suggest_absent("tidyr")
  withr::local_package("dplyr")
  `%>%` <- magrittr::`%>%`
  `%<>%` <- magrittr::`%<>%`
  `%$%` <- magrittr::`%$%`
  step <- eval(
    quote(dtplyr::lazy_dt(data.frame(g = c("a", "a", "b", "b"), v = 1:4))),
    rlang::env(
      rlang::global_env(), `%>%` = `%>%`, `%<>%` = `%<>%`, `%$%` = `%$%`
    )
  )
  summaries <- rlang::quos(
    within = sum(within(filter(.SD, v > 1), {
      z <- g == "a"
    })$z),
    subset = nrow(subset(filter(.SD, v > 1), g == "a")),
    transform = sum(transform(filter(.SD, v > 1), z = g == "a")$z),
    uncount = nrow(tidyr::uncount(filter(.SD, v > 1), as.integer(g == "a"))),
    piped = .SD %>% filter(v > 1) %>% filter(g == "a") %>% nrow(),
    piped_with = .SD %>% filter(v > 1) %>% with(sum(rep(g == "a", length(v)))),
    piped_dot = .SD %>% filter(v > 1) %>% filter(., g == "a") %>% nrow(),
    # Outside a function, dtplyr writes `.SD` for this `.`.
    piped_other = (function(n) {
      .SD %>% with(filter(.SD, v > n), sum(rep(g == "a", length(v))), .)
    })(1),
    piped_braces = .SD %>% {
      nrow(filter(filter(., v > 1), g == "a"))
    },
    indexed = c(0L, 1L)[nrow(filter(filter(.SD, v > 1), g == "a")) + 1L],
    exposed = filter(.SD, v > 1) %$% sum(rep(g == "a", length(v))),
    exposed_other = (filter(.SD, v > 1) %$% sum(v == 2)) * length(g) %/% 2L,
    replaced = {
      kept <- filter(.SD, v > 1)
      kept %<>% filter(g == "a")
      nrow(kept)
    },
    applied = .SD %>%
      (with(list(k = nchar(g)), function(d) length(d) - (.GRP - 1L) * k[1L])),
    assigned = {
      kept <- as.data.frame(.SD)
      kept[g == "a", "v"] %<>% `*`(0L)
      sum(kept$v == 0L) %/% 2L
    },
    native_pipe = .SD |> filter(v > 1) |> filter(g == "a") |> nrow()
  )
  expected <- rlang::rep_named(names(summaries), list(1:0))
  expect_identical(
    nested_key_values(summaries, .by = "g", data = step), expected
  )
})

test_that("a pipe that starts at a group's `.` reads a held key (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  `%!>%` <- magrittr::`%!>%`
  `%T>%` <- magrittr::`%T>%`
  step <- dtplyr::lazy_dt(data.frame(g = c("a", "a", "b", "b"), v = 1:4))
  summaries <- rlang::quos(
    eager = nrow(. %!>% slice(which(g == "a"))),
    eager_chain = . %!>% filter(v > 1) %!>% filter(g == "a") %!>% nrow(),
    tee = . %T>% nrow() %!>% slice(which(g == "a")) %!>% nrow(),
    exposed = nrow(subset(. %!>% filter(v > 1), g == "a"))
  )
  expect_identical(
    nested_key_values(summaries, .by = "g", data = step),
    rlang::rep_named(names(summaries), list(1:0))
  )
})
# nolint end

test_that("a nearer binding of a held key's name comes first (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  summaries <- rlang::quos(
    column = nrow(filter(mutate(.SD, g = "own"), .data$g == "own")),
    formal = (function(g) nrow(filter(.SD, g == "own")))("own"),
    # data.table's names do not reach the global environment.
    outside = nrow(.SD) - 1L + local(
      nrow(dplyr::filter(data.frame(g = "own"), g == "own")), globalenv()
    ),
    local = local({
      g <- "own"
      nrow(filter(filter(.SD, v > 0), g == "own"))
    }),
    assigned = {
      g <- "own"
      nrow(filter(filter(.SD, v > 0), g == "own"))
    }
  )
  values <- lapply(names(summaries), function(name) {
    nested_key_values(summaries[name], .by = "g")[[1L]]
  })
  expect_identical(values, rep(list(c(2L, 2L)), length(summaries)))
})

test_that("a held key is the group's rows outside a nested call (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  summaries <- rlang::quos(
    beside = nrow(filter(filter(.SD, v > 1), g == "a")) + length(g),
    input = nrow(filter(filter(.SD, length(g) == 2), g == "a")) + 0L,
    subscript = nrow(filter(head(.SD, length(g)), g == "a")),
    vector = nrow(.SD) + length(v[seq_along(g)]),
    failed = tryCatch(filter(.SD, stop(g)), error = function(e) length(g)) +
      nrow(.SD),
    quoted = nrow(filter(.SD, length(quote(.data$g)) == 3L)),
    pulled = sum(pull(filter(.SD, g == "a"), !!rlang::quo(v)))
  )
  expect_identical(nested_key_values(summaries, .by = "g"), list(
    beside = c(3L, 2L), input = c(0L, 0L), subscript = c(2L, 0L),
    vector = c(4L, 4L), failed = c(4L, 4L), quoted = c(2L, 2L),
    pulled = c(3, 0)
  ))
  # A summary that does not read `.SD`.
  expect_identical(
    nested_key_values(rlang::quos(
      w = filter(data.frame(q = 1:2), q == length(g))$q
    ), .by = "g"),
    list(w = c(2L, 2L))
  )
  # A set that omits the key reads the column of `.SD`.
  out <- as.data.frame(dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data.frame(g = c("a", "a", "b", "b"), v = c(1, 2, 3, 4))),
    s = sum(v), p = share_of_total(s),
    w = nrow(filter(filter(.SD, v > 1), g == "a")),
    l = nrow(filter(.SD, length(g) == 4)), .grouping = rollup(g),
    .sort = "last"
  )))
  expect_identical(out$w, c(1L, 0L, 1L))
  expect_identical(out$l, c(0L, 0L, 4L))
})

test_that("a nested call keeps what its arguments assign (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  summaries <- rlang::quos(
    input = nrow(filter(filter({
      found <- 1
      .SD
    }, v > found), g == "a")) + found,
    vector = {
      kept <- v[{
        found <- 1
        g == "a"
      }]
      length(kept) + found + nrow(.SD)
    },
    within = ncol(within(as.data.frame(.SD), {
      kept <- nrow(filter(filter(.SD, v > 1), g == "a"))
    })),
    key = {
      kept <- as.data.frame(.SD)
      kept[{
        g <- "v"
      }]
      g
    }
  )
  values <- lapply(names(summaries), function(name) {
    nested_key_values(summaries[name], .by = "g")[[1L]]
  })
  expect_identical(values, list(
    c(2, 1), c(5, 3), c(2L, 2L), c("v", "v")
  ))
})

test_that("an unnamed nested argument keeps the name of its text (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  `%$%` <- magrittr::`%$%`
  step <- dtplyr::lazy_dt(data.frame(
    g = c("a", "a", "b", "b"), v = c(1, 2, 3, 4)
  ))
  summaries <- rlang::quos(
    verb = names(mutate(.SD, nrow(filter(filter(.SD, v > 1), g == "a"))))[[2L]],
    with = names(summarise(.SD, with(filter(.SD, v > 1), sum(nchar(g))))),
    piped = names(summarise(
      # magrittr's pipe is what is tested.
      .SD, .SD %>% with(sum(nchar(g))) # nolint: pipe_consistency_linter.
    )),
    exposed = names(summarise(
      # magrittr's pipe is what is tested.
      .SD, .SD %$% sum(v * nchar(g)) # nolint: pipe_consistency_linter.
    )),
    value = summarise(.SD, nrow(filter(filter(.SD, v > 1), g == "a")))[[1L]],
    quosure = pull(summarise(.SD, z = !!rlang::quo(
      nrow(filter(data.frame(q = 1), g == "a"))
    )), z)
  )
  expect_identical(nested_key_values(summaries, .by = "g", data = step), list(
    verb = rep('nrow(filter(filter(.SD, v > 1), g == "a"))', 2L),
    with = rep("with(filter(.SD, v > 1), sum(nchar(g)))", 2L),
    piped = rep(".SD %>% with(sum(nchar(g)))", 2L),
    exposed = rep(".SD %$% sum(v * nchar(g))", 2L),
    value = c(1L, 0L), quosure = c(1L, 0L)
  ))
  out <- dplyr::collect(summarize_with_margins(
    step, w = names(data.frame(with(.SD, sum(get("v"))))),
    .grouping = rollup(g), .sort = "last"
  ))
  expect_identical(out$w[[3L]], "with..SD..sum.get..v....")
})

test_that("a call with an empty argument that does not run is kept (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  unreached <- lapply(c(
    assignment = "`<<-`()", bracket = "`[`()", bracket_data = "`[`(, g)",
    pipe = "`%>%`(filter(.SD, g), )", with = "with(, g)"
  ), function(text) {
    rlang::quo(nrow(filter(.SD, {
      if (FALSE) !!str2lang(text)
      g == "a"
    })))
  })
  expect_identical(
    nested_key_values(unreached, .by = "g"),
    lapply(unreached, function(summary) c(2L, 0L))
  )
  expect_identical(
    nested_key_values(rlang::quos(w = {
      if (FALSE) !!str2lang("filter(, g)")
      nrow(filter(.SD, g == "a"))
    }), .by = "g"),
    list(w = c(2L, 0L))
  )
})

test_that("a value taken from a held key stays its group's (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  out <- nested_key_values(rlang::quos(w = list(with(.SD, g))), .by = "g")
  expect_identical(out$w, list("a", "b"))
})

test_that("a nested call in an across() literal reads a held key (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  out <- dplyr::collect(summarize_with_margins(
    dtplyr::lazy_dt(data.frame(g = c("a", "a", "b", "b"), v = 1:4)),
    across(v, list(a = function(x) {
      paste0(max(g), nrow(filter(filter(.SD, v > 1), g == "a")))
    })), .by = g
  ))
  expect_identical(out$v_a, c("a1", "b0"))
})

test_that("a nested call leaves a key data.table locks unbound (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  data <- dtplyr::lazy_dt(data.frame(.BY = c("a", "a", "b", "b"), v = 1:4))
  out <- dplyr::collect(summarize_with_margins(
    data, w = nrow(filter(.SD, .BY$.BY == "a")), .by = .BY
  ))
  expect_identical(out$w, c(2L, 0L))
  # `.data` is left as written, and `.SD` has no such column.
  locked <- dtplyr::lazy_dt(data.frame(.N = c("a", "a", "b", "b"), v = 1:4))
  expect_error(
    dplyr::collect(summarize_with_margins(
      locked, w = nrow(filter(.SD, .data$.N == "a")), .by = .N
    )),
    "Column `.N` not found", fixed = TRUE
  )
  # Beside one, another key is bound.
  data <- dtplyr::lazy_dt(data.frame(
    .BY = c("a", "a", "b", "b"), g = c("p", "p", "q", "q"), v = 1:4
  ))
  out <- dplyr::collect(summarize_with_margins(
    data, w = nrow(filter(filter(.SD, v > 1), .BY$.BY == "a", g == "p")),
    .by = c(.BY, g)
  ))
  expect_identical(out$w, 1:0)
  summary <- rlang::quo(
    nrow(filter(filter(.SD, v > 1), !!rlang::quo(g == "p")))
  )
  out <- dplyr::collect(summarize_with_margins(
    data, w = !!summary, .by = c(.BY, g)
  ))
  expect_identical(out$w, 1:0)
})

test_that("a nested read of a held key's length is one (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  summaries <- rlang::quos(
    length = sum(mutate(.SD, z = length(g))$z),
    slice = nrow(slice(.SD, which(g == "a"))),
    reframe = nrow(reframe(.SD, z = g)),
    order = nrow(.SD[order(g)]),
    repeated = sum(mutate(.SD, z = order(v, rep_len(g, length(v))))$z)
  )
  expect_identical(nested_key_values(summaries, .by = "g"), list(
    length = c(2L, 2L), slice = 1:0, reframe = c(1L, 1L), order = c(1L, 1L),
    repeated = c(3L, 3L)
  ))
  for (summary in rlang::quos(
    mutate(.SD, z = order(v, g))$z[[1L]], nrow(.SD[order(v, g)]),
    with(.SD, tapply(v, g, sum))[[1L]]
  )) {
    for (verb in list(summarize_with_margins, dplyr::summarise)) {
      expect_error(
        nested_key_values(list(w = summary), .by = "g", verb = verb),
        "length"
      )
    }
  }
})

test_that("a quosure in a rewritten nested call deprecates nothing (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  withr::local_options(lifecycle_verbosity = "error")
  expect_identical(
    nested_key_values(rlang::quos(
      w = nrow(filter(filter(.SD, v > 1), !!rlang::quo(.data$g == "a")))
    ), .by = "g"),
    list(w = 1:0)
  )
})

expect_native_key_values <- function(step, summaries, expected) {
  for (verb in list(summarize_with_margins, dplyr::summarise)) {
    expect_identical(
      nested_key_values(summaries, .by = "g", data = step, verb = verb),
      expected
    )
  }
}

test_that("`.env` in a nested call reads no held key (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  g <- "a"
  limit <- 1
  nm <- "g"
  other <- "limit"
  step <- dtplyr::lazy_dt(data.frame(
    g = c("a", "a", "b", "b"), v = c(1, 2, 3, 4)
  ))
  summaries <- rlang::quos(
    both = nrow(filter(.SD, .data$g == .env$g)),
    shorter = nrow(filter(filter(.SD, v > 1), .env[["g"]] == "a")),
    computed = nrow(filter(.SD, .data$g == .env[[nm]])),
    computed_other = nrow(filter(.SD, g == "a", v > .env[[other]])),
    quosure = nrow(filter(.SD, !!rlang::quo(.data$g == .env$g))),
    quosure_computed = nrow(filter(.SD, !!rlang::quo(.data$g == .env[[nm]]))),
    quosure_own = (function(g) {
      nrow(filter(.SD, !!rlang::quo(.env$g == "a" & nchar(g) == 1)))
    })("b"),
    quosure_alone = nrow(filter(.SD, !!rlang::quo(.env$g == "a"))),
    quosure_function = nrow(filter(.SD, !!rlang::quo(
      g == "a" &
        (function(g) nrow(filter(data.frame(q = 1), .env$g == "b")))("b") == 1
    ))),
    quosure_argument = nrow(filter(.SD, !!rlang::quo(
      g == "a" & sapply("b", function(g) {
        nrow(filter(data.frame(q = 1), .env$g == "b"))
      }) == 0
    ))),
    assigned = local({
      g <- "b"
      nrow(filter(.SD, .env$g == "a"))
    }),
    argument = nrow(filter(.SD, sapply(v, function(g) .env$g) == .data$g)),
    names = names(mutate(.SD, .env$g == "a"))[2L]
  )
  expect_native_key_values(step, summaries, list(
    both = c(2L, 0L), shorter = 1:2, computed = c(2L, 0L),
    computed_other = 1:0, quosure = c(2L, 0L), quosure_computed = c(2L, 0L),
    quosure_own = c(2L, 2L), quosure_alone = c(2L, 2L),
    quosure_function = c(2L, 0L), quosure_argument = c(2L, 0L),
    assigned = c(2L, 2L), argument = c(2L, 0L),
    names = rep('..g == "a"', 2L)
  ))
  out <- as.data.frame(dplyr::collect(summarize_with_margins(
    step, !!!summaries[c("both", "computed")], .grouping = rollup(g),
    .sort = "last"
  )))
  expect_identical(out$both, c(2L, 0L, 2L))
  expect_identical(out$computed, c(2L, 0L, 2L))

  .BY <- "p" # nolint: object_name_linter. A name data.table locks.
  locked <- dtplyr::lazy_dt(data.frame(.BY = c("p", "q", "q"), v = 1:3))
  for (verb in list(summarize_with_margins, dplyr::summarise)) {
    out <- dplyr::collect(verb(
      locked, w = nrow(filter(.SD, .env$.BY == "p")), .by = .BY
    ))
    expect_identical(out$w, 1:2)
  }
})

test_that("a quosure inside a nested argument reads a held key (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  `%$%` <- magrittr::`%$%`
  # The value a read of the caller's variable would give.
  g <- "a"
  step <- dtplyr::lazy_dt(data.frame(
    g = c("a", "a", "b", "b"), v = c(1, 2, 3, 4)
  ))
  key <- rlang::quo(.data$g == "a")
  # The outer `filter()` hides these quosures from dtplyr.
  expect_native_key_values(step, rlang::quos(
    with = nrow(filter(
      with(filter(.SD, v > 1), data.frame(v = v[!!key])), v > 0
    )),
    exposed = nrow(filter(
      # magrittr's pipe is what is tested.
      # nolint next: pipe_consistency_linter.
      filter(.SD, v > 1) %$% data.frame(v = v, own = !!key), own
    )),
    list = nrow(filter(
      with(as.list(filter(.SD, v > 1)), data.frame(v = v[!!key][1L])), v > 0
    )),
    verb = sum(pull(summarise(.SD, z = sum(v[!!rlang::quo(g == "a")])), z))
  ), list(
    with = 1:0, exposed = 1:0, list = 1:0, verb = c(3, 0)
  ))
  expect_native_key_values(step, rlang::quos(locked = local({
    g <- "b"
    lockBinding("g", environment())
    nrow(filter(.SD, !!rlang::quo(g == "b")))
  })), list(locked = c(2L, 2L)))
})

test_that("a nested pronoun dtplyr leaves is read as it reads it (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  uniqueN <- data.table::uniqueN # nolint: object_name_linter. Its name.
  g <- "a"
  nm <- "g"
  step <- dtplyr::lazy_dt(data.frame(
    g = c("a", "a", "b", "b"), v = c(1, 2, 3, 4)
  ))
  expect_native_key_values(step, rlang::quos(
    element = sum(filter(.SD, .env$g == "a")$v),
    literal = (function(x) nrow(filter(.SD, .env$g == x)))("a"),
    distinct = n_distinct(pull(filter(.SD, .env$g == "a"), v)),
    quosure_element = sum(filter(.SD, !!rlang::quo(g == "a"))$v),
    quosure_bracket = sum(.SD[!!rlang::quo(rep(g == "a", 2L))]$v),
    quosure_literal = (function(g) {
      nrow(filter(.SD, !!rlang::quo(g == "a")))
    })("b"),
    quosure_distinct = n_distinct(filter(.SD, !!rlang::quo(g == "a"))$v),
    quosure_with = n_distinct(
      with(.SD, v[rep_len(!!rlang::quo(g == "a"), length(v))])
    ),
    # dtplyr translates the argument of the caller's own `uniqueN()`.
    unique = uniqueN(
      pull(filter(.SD, !!rlang::quo(g == "a"), .data$g == "a"), v)
    ),
    unique_env = uniqueN(pull(filter(.SD, .env$g == "a"), v)),
    unique_inside = nrow(filter(
      .SD, uniqueN(v[rep_len(.env$g == "a", length(v))]) > 0
    )),
    distinct_inside = nrow(filter(
      .SD, n_distinct(v[rep_len(.env$g == "a", length(v))]) > 0
    )),
    index = c(5, 6, 7)[[nrow(filter(.SD, .env$g == "a")) + 1]],
    quosure = names(mutate(.SD, !!rlang::quo(.env$g == "a")))[[2L]],
    listed = max(unlist(
      transmute(.SD, across(v, list(a = function(x) x * (.env$g == "a"))))
    )),
    formal = sum(sapply("a", function(g) nrow(filter(.SD, .data$g == "b"))))
  ), list(
    element = c(3, 0), literal = c(2L, 0L), distinct = c(2L, 0L),
    quosure_element = c(3, 7), quosure_bracket = c(3, 7),
    quosure_literal = c(2L, 2L), quosure_distinct = c(2L, 2L),
    quosure_with = c(2L, 2L),
    unique = c(2L, 0L), unique_env = c(2L, 2L), unique_inside = c(2L, 2L),
    distinct_inside = c(2L, 0L), index = c(7, 5),
    quosure = rep('.env$g == "a"', 2L), listed = c(2, 0), formal = c(0L, 0L)
  ))
  summary <- rlang::quos(across(v, list(a = function(x) {
    paste0(max(g), nrow(filter(.SD, .env$g == "a")))
  })))
  for (verb in list(summarize_with_margins, dplyr::summarise)) {
    out <- dplyr::collect(verb(step, !!!summary, .by = g))
    expect_identical(out$v_a, c("a2", "b0"))
  }
  out <- nested_key_values(rlang::quos(w = max(unlist(
    mutate(.SD, across(v, function(x) x * (.env$g == "a")))
  ))), .by = "g", data = step)
  expect_identical(out$w, c(2, 0))
  for (summary in rlang::quos(
    (function(g) nrow(filter(.SD, .data$g == "b")))("a"),
    (function(g) nrow(filter(.SD, .data[[nm]] == "b")))("a"),
    (function(g) nrow(filter(.SD, !!rlang::quo(.data$g == "b"))))("a"),
    (function(x) {
      g <- "b"
      nrow(filter(.SD, .data$g == "b"))
    })(1),
    (function(x) {
      assign("g", "b")
      sum(filter(.SD, .data$g == "b")$v)
    })(1),
    (function(x) nrow(filter(.SD, .data$g == x)))("a"),
    sum(filter(.SD, .data$g == "a")$v),
    sum(filter(.SD, !!rlang::quo(.data$g == "a"))$v),
    sum(filter(.SD, .data$g == .env$g)$v),
    sum(filter(.SD, .data$g == .env[[nm]])$v)
  )) {
    for (verb in list(summarize_with_margins, dplyr::summarise)) {
      expect_error(
        nested_key_values(
          list(w = summary), .by = "g", data = step, verb = verb
        ),
        "not found in `.data`", fixed = TRUE
      )
    }
  }
})

# magrittr fixes the pipes' names, and their infix spellings are what the
# rewrite reads.
# nolint start: pipe_consistency_linter.
test_that("an assignment to `[` reads a held key's value (#2219)", {
  skip_if_suggest_absent("dtplyr")
  withr::local_package("dplyr")
  `%>%` <- magrittr::`%>%`
  `%<>%` <- magrittr::`%<>%`
  step <- dtplyr::lazy_dt(data.frame(
    g = c("a", "a", "b", "b"), v = c(1, 2, 3, 4)
  ))
  summaries <- rlang::quos(
    whole = {
      kept <- filter(.SD, v > 1)
      kept[g == "a", "v"] <- 0
      sum(kept$v)
    },
    outer = {
      kept <- filter(.SD, v > 1)
      lapply(1, function(i) {
        kept[g == "a", "v"] <<- 0
      })
      sum(kept$v)
    },
    element = {
      kept <- list(d = filter(.SD, v > 1))
      kept$d[g == "a", "v"] <- 0
      sum(kept$d$v)
    },
    pipe = {
      kept <- filter(.SD, v > 1)
      kept[g == "a", "v"] %<>% `+`(1) %>% `*`(0)
      sum(kept$v)
    },
    call = sum(`[<-`(filter(.SD, v > 1), g == "a", "v", value = 0)$v),
    value = {
      kept <- filter(.SD, v > 1)
      kept[kept$v > 0, "v"] <- kept$v * (g == "b")
      sum(kept$v)
    },
    rows = {
      kept <- filter(.SD, v > 1)
      kept[g == "a", ]$v <- 0
      sum(kept$v)
    },
    rows_element = {
      kept <- list(d = filter(.SD, v > 1))
      kept$d[g == "a", ]$v <- 0
      sum(kept$d$v)
    },
    rows_pipe = {
      kept <- filter(.SD, v > 1)
      kept[g == "a", ]$v %<>% `*`(0)
      sum(kept$v)
    },
    subscript = {
      kept <- filter(.SD, v > 1)
      kept[nrow(filter(kept, .data$g == "a")) > 0, "v"] <- 0
      sum(kept$v)
    },
    nested = max(pull(mutate(.SD, z = {
      kept <- filter(.SD, v > 1)
      kept[nrow(filter(kept, .data$g == "a")) > 0, "v"] <- 0
      sum(kept$v)
    }), z))
  )
  expect_native_key_values(
    step, summaries, rlang::rep_named(names(summaries), list(c(0, 7)))
  )
  expect_native_key_values(step, rlang::quos(indexed = {
    calls <- 0
    at <- function() {
      calls <<- calls + 1
      1
    }
    kept <- list(.SD)
    kept[[at()]][g == "a", "v"] <- 0
    calls * 100 + sum(kept[[1]]$v)
  }), list(indexed = c(200, 207)))
  # dtplyr leaves the index of `[[` as written, and not that of `[`.
  g <- "a"
  expect_native_key_values(step, rlang::quos(
    at_env = {
      x <- c(1, 2, 3)
      x[[nrow(filter(.SD, .env$g == "a")) + 1]] <- 9
      sum(x * c(1, 10, 100))
    },
    at_quosure = {
      x <- c(1, 2, 3)
      x[[nrow(filter(.SD, !!rlang::quo(g == "a"))) + 1]] <- 9
      sum(x * c(1, 10, 100))
    },
    at_pipe = {
      x <- c(1, 2, 3)
      x[[nrow(filter(.SD, .env$g == "a")) + 1]] %<>% `*`(3)
      sum(x * c(1, 10, 100))
    },
    at_nested = max(pull(mutate(.SD, z = {
      x <- c(1, 2, 3)
      x[[nrow(filter(.SD, .env$g == "a")) + 1]] <- 9
      sum(x * c(1, 10, 100))
    }), z)),
    at_bracket = {
      x <- c(1, 2, 3)
      x[nrow(filter(.SD, .env$g == "a")) + 1] <- 9
      sum(x * c(1, 10, 100))
    }
  ), list(
    at_env = c(921, 329), at_quosure = c(921, 921), at_pipe = c(921, 323),
    at_nested = c(921, 329), at_bracket = c(921, 921)
  ))
  summary <- rlang::quos(w = {
    kept <- as.data.frame(.SD)
    kept[order(v, g), "v"] <- 0
    sum(kept$v)
  })
  for (verb in list(summarize_with_margins, dplyr::summarise)) {
    expect_error(
      nested_key_values(summary, .by = "g", data = step, verb = verb),
      class = "simpleError"
    )
  }
})
# nolint end

test_that("expand() and complete() read a held key's value (#2219)", {
  skip_if_suggest_absent("dtplyr")
  skip_if_suggest_absent("tidyr")
  withr::local_package("dplyr")
  step <- dtplyr::lazy_dt(data.frame(
    g = c("a", "a", "a", "b", "b"), v = c(1, 2, 4, 8, 3)
  ))
  summaries <- rlang::quos(
    expand = nrow(tidyr::expand(filter(.SD, v > 1), z = v[g == "a"])),
    nesting = nrow(tidyr::expand(filter(.SD, v > 1), tidyr::nesting(v, g))),
    complete = nrow(tidyr::complete(filter(.SD, v > 1), v = v[g == "a"]))
  )
  expect_native_key_values(step, summaries, list(
    expand = c(2L, 0L), nesting = c(2L, 2L), complete = c(2L, 2L)
  ))
  other <- dtplyr::lazy_dt(data.frame(k = 1:2))
  expect_identical(
    nested_key_values(rlang::quos(
      w = nrow(collect(tidyr::expand(other, k))) + nrow(.SD) * length(g)
    ), .by = "g", data = step),
    list(w = c(11L, 6L))
  )
})
