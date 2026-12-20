test_that("ordinary across names use the complete naming context", {
  data <- data.frame(x = 1:3, y = 5:7)
  templates <- c(
    "{.col}_{seq_along(.col)}", "{.col}_{.fn}_{length(.col)}",
    "{c('first', 'second')}", "{.col}_{.fn}_{seq_along(.fn)}"
  )
  for (template in templates) {
    for (fns in rlang::exprs(sum, list(total = sum, average = mean))) {
      if (template == "{c('first', 'second')}" && length(fns) > 1L) next
      expression <- rlang::expr(dplyr::across(
        c(x, y), !!fns, .names = !!template
      ))
      expected <- dplyr::summarise(data, !!expression)
      actual <- summarize_with_margins(data, !!expression)
      expect_identical(actual, expected)
    }
  }
})

test_that("dtplyr across names use the complete column and function context", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr::lazy_dt(data.frame(x = 1:3, y = 5:7))
  for (template in c("{.col}_{seq_along(.col)}", "{c('first', 'second')}")) {
    expected <- dplyr::collect(dplyr::summarise(
      data, dplyr::across(c(x, y), sum, .names = template)
    ))
    actual <- dplyr::collect(summarize_with_margins(
      data, dplyr::across(c(x, y), sum, .names = template)
    ))
    expect_identical(actual, expected)
  }
})

test_that("planned across names are shared with source and output naming", {
  data <- data.frame(x = 1:3, y = 5:7)
  run <- function(input, shares = FALSE) {
    calls <- 0L
    mark <- function(value) {
      calls <<- calls + 1L
      value
    }
    outputs <- if (shares) rlang::exprs(
      p = share_of_total(y_2),
      dplyr::across(c(x_1, y_2), share_of_total,
                    .names = "{.col}_p_{mark(seq_along(.col))}")
    ) else list()
    result <- summarize_with_margins(
      input, dplyr::across(
        c(x, y), sum, .names = "{.col}_{mark(seq_along(.col))}"
      ),
      !!!outputs
    )
    list(result = result, calls = calls)
  }
  ordinary_calls <- 0L
  ordinary_mark <- function(value) {
    ordinary_calls <<- ordinary_calls + 1L
    value
  }
  expected <- dplyr::summarise(data, dplyr::across(
    c(x, y), sum, .names = "{.col}_{ordinary_mark(seq_along(.col))}"
  ))
  expect_identical(ordinary_calls, 1L)
  actual <- run(data, shares = TRUE)
  expect_identical(actual$calls, 2L)
  expect_identical(actual$result[names(expected)], expected)
  expect_identical(actual$result$p, 1)
  expect_identical(actual$result$x_1_p_1, 1)
  expect_identical(actual$result$y_2_p_2, 1)
})

test_that("lazy planning evaluates naming braces once and keeps share names", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr::lazy_dt(data.frame(x = 1:3, y = 5:7))
  for (shares in c(FALSE, TRUE)) {
    calls <- 0L
    mark <- function(value) {
      calls <<- calls + 1L
      value
    }
    outputs <- if (shares) rlang::exprs(
      p = share_of_total(y_2),
      dplyr::across(c(x_1, y_2), share_of_total,
                    .names = "{c('first', 'second')}")
    ) else list()
    result <- summarize_with_margins(
      data, dplyr::across(c(x, y), sum,
                          .names = "{col}_{mark(seq_along(fn))}"),
      !!!outputs
    )
    expect_identical(calls, 1L)
    actual <- dplyr::collect(result)
    expect_identical(actual$x_1, 6L)
    expect_identical(actual$y_2, 18L)
    if (shares) {
      expect_identical(actual$p, 1)
      expect_identical(actual$first, 1)
      expect_identical(actual$second, 1)
    }
  }
})

test_that("vector templates keep lazy SQL output order", {
  data <- dbplyr::lazy_frame(x = 1:3, y = 5:7)
  for (template in c("{.col}_{seq_along(.col)}",
                     "{.col}_{.fn}_{length(.col)}")) {
    calls <- 0L
    names_spec <- function() {
      calls <<- calls + 1L
      template
    }
    expected <- dplyr::summarise(data, dplyr::across(
      c(x, y), list(total = sum, average = mean), .names = names_spec()
    ))
    expect_identical(calls, 1L)
    calls <- 0L
    actual <- summarize_with_margins(data, dplyr::across(
      c(x, y), list(total = sum, average = mean), .names = names_spec()
    ))
    expect_identical(calls, 1L)
    expect_identical(colnames(actual), colnames(expected))
  }
})

test_that("vector share names retain size, uniqueness and collision checks", {
  data <- data.frame(g = c("a", "a", "b"), x = 1:3, y = 5:7)
  templates <- c("{c('only')}", "{c('a', 'b', 'c')}",
                 "{c('same', 'same')}", "{c('', 'valid')}",
                 "{c('g', 'valid')}", "{c('set', 'valid')}")
  for (template in templates) {
    expect_error(summarize_with_margins(
      data, dplyr::across(c(x, y), sum),
      dplyr::across(c(x, y), share_of_total, .names = template),
      .grouping = rollup(g), .id = "set"
    ), class = "marginplyr_error", info = template)
  }
})

test_that("an empty lazy selection does not require a naming output", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr::lazy_dt(data.frame(x = 1:3))
  expected <- dplyr::collect(dplyr::summarise(
    data, dplyr::across(dplyr::any_of("absent"), sum, .names = "total")
  ))
  actual <- dplyr::collect(summarize_with_margins(
    data, dplyr::across(dplyr::any_of("absent"), sum, .names = "total")
  ))
  expect_identical(actual, expected)
})

# Compare the ordinary backend's complete output with the public Margin result.
expect_vector_across_backend <- function(data, shares = TRUE) {
  for (template in c("{.col}_{seq_along(.col)}",
                     "{.col}_{.fn}_{length(.col)}")) {
    expression <- rlang::expr(dplyr::across(
      c("x", "y"), list(total = sum, average = mean), .names = !!template
    ))
    expected <- dplyr::collect(dplyr::summarise(data, !!expression))
    outputs <- if (shares) rlang::exprs(
      dplyr::across(dplyr::everything(), share_of_total,
                    .names = "p_{seq_along(.col)}")
    ) else list()
    actual <- dplyr::collect(summarize_with_margins(
      data, !!expression, !!!outputs
    ))
    expect_equal(actual[names(expected)], expected)
    if (shares) {
      expect_identical(names(actual), c(names(expected), paste0("p_", 1:4)))
      expect_equal(unname(unlist(actual[paste0("p_", 1:4)])), rep(1, 4))
    }
  }
}

test_that("dtplyr shares retain vectorized multi-function names", {
  skip_if_suggest_absent("dtplyr")
  expect_vector_across_backend(dtplyr::lazy_dt(data.frame(x = 1:3, y = 5:7)))
})

test_that("DuckDB shares retain vectorized multi-function names", {
  skip_if_suggest_absent("duckdb")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  data <- dplyr::copy_to(con, data.frame(x = 1:3, y = 5:7), "vector_names")
  expect_vector_across_backend(data)
})

test_that("Arrow retains ordinary vectorized multi-function names", {
  skip_if_suggest_absent("arrow")
  expect_vector_across_backend(
    arrow::arrow_table(data.frame(x = 1:3, y = 5:7)), shares = FALSE
  )
})

test_that("preceded local across exposes context-only vector names to shares", {
  data <- data.frame(x = 1:3, y = 5:7)
  for (fns in rlang::exprs(sum, list(total = sum, average = mean))) {
    templates <- c(
      "{.col}_{seq_along(.col)}", "{.col}_{.fn}_{length(.col)}",
      "{.col}_{rev(.col)}_{.fn}", "{.col}_{match(.col, .col)}_{.fn}"
    )
    templates <- c(templates, if (rlang::is_symbol(fns)) {
      "{c('first', 'second')}"
    } else {
      "{c('first', 'second', 'third', 'fourth')}"
    })
    for (template in templates) {
      expression <- rlang::expr(dplyr::across(
        c(x, y), !!fns, .names = !!template
      ))
      ordinary <- dplyr::summarise(data, prior = sum(x), !!expression)
      source <- tail(names(ordinary), 1L)
      actual <- summarize_with_margins(
        data, prior = sum(x), !!expression,
        p = share_of_total(!!rlang::sym(source))
      )
      expect_identical(actual[names(ordinary)], ordinary)
      expect_identical(actual$p, 1)
    }
  }
})

test_that("preceded name prediction does not invoke active function bindings", {
  data <- data.frame(x = 1:3, y = 5:7)
  observations <- list()
  for (mode in c("ordinary", "margin")) {
    reads <- 0L
    env <- rlang::env(environment())
    makeActiveBinding("seq_along", function() {
      reads <<- reads + 1L
      base::seq_along
    }, env)
    expression <- rlang::new_quosure(quote(dplyr::across(
      c(x, y), sum, .names = "{.col}_{seq_along(.col)}"
    )), env)
    result <- if (mode == "ordinary") {
      dplyr::summarise(data, prior = sum(x), !!expression)
    } else {
      summarize_with_margins(
        data, prior = sum(x), !!expression, p = share_of_total(prior)
      )
    }
    observations[[mode]] <- list(result = result[c("prior", "x_1", "y_2")],
                                 reads = reads)
  }
  expect_identical(observations$margin, observations$ordinary)
  expect_identical(observations$ordinary$reads, 1L)
})

test_that("preceded naming callbacks stay in the ordinary local context", {
  data <- data.frame(g = c("a", "a", "b"), x = 1:3, y = 5:7)
  observations <- list()
  for (mode in c("ordinary", "margin")) {
    sizes <- integer()
    mark <- function(value) {
      sizes <<- c(sizes, dplyr::n())
      value
    }
    dots <- rlang::exprs(
      prior = sum(x),
      dplyr::across(c(x, y), sum, .names = "{.col}_{mark(seq_along(.col))}")
    )
    result <- if (mode == "ordinary") {
      dplyr::summarise(data, !!!dots, .by = g)
    } else {
      summarize_with_margins(data, !!!dots, p = share_of_total(prior), .by = g)
    }
    observations[[mode]] <- list(result = result[setdiff(names(result), "p")],
                                 sizes = sizes)
  }
  expect_identical(observations$margin, observations$ordinary)
  expect_length(observations$ordinary$sizes, 1L)
})

test_that("preceded name-only selections expose vector names to shares", {
  data <- data.frame(x = 1:3, y = 5:7)
  template <- "{.col}_{seq_along(.col)}"
  columns <- c("x", "y")
  for (cols in rlang::exprs(x:y, dplyr::everything(),
                            dplyr::all_of(c("x", "y")),
                            dplyr::all_of(columns))) {
    ordinary <- dplyr::summarise(
      data, prior = sum(x), dplyr::across(!!cols, sum, .names = template)
    )
    actual <- summarize_with_margins(
      data, prior = sum(x),
      dplyr::across(!!cols, sum, .names = template),
      p = share_of_total(y_2)
    )
    expect_identical(actual[names(ordinary)], ordinary)
    expect_identical(actual$p, 1)
  }
})

test_that("preceded helper arguments retain their local data-mask context", {
  data <- data.frame(x = 1:3, y = 5:7)
  observations <- list()
  for (mode in c("ordinary", "margin")) {
    sizes <- integer()
    combine <- function(...) {
      sizes <<- base::c(sizes, dplyr::n())
      base::c(...)
    }
    env <- rlang::env(environment(), c = combine)
    expression <- rlang::new_quosure(quote(dplyr::across(
      dplyr::all_of(c("x", "y")), sum,
      .names = "{.col}_{seq_along(.col)}"
    )), env)
    result <- if (mode == "ordinary") {
      dplyr::summarise(data, prior = sum(x), !!expression)
    } else {
      summarize_with_margins(
        data, prior = sum(x), !!expression, p = share_of_total(prior)
      )
    }
    observations[[mode]] <- list(result = result[c("prior", "x_1")],
                                 sizes = sizes)
  }
  expect_identical(observations$margin, observations$ordinary)
  expect_identical(observations$ordinary$sizes, 0L)
})

test_that("bare selection helpers retain tidyselect's own bindings", {
  data <- data.frame(x = 1:3)
  all_of <- function(x) stop(paste("caller all_of", x))
  ordinary <- dplyr::summarise(
    data, prior = sum(x),
    dplyr::across(all_of("x"), sum, .names = "{.col}_{seq_along(.col)}")
  )
  actual <- summarize_with_margins(
    data, prior = sum(x),
    dplyr::across(all_of("x"), sum, .names = "{.col}_{seq_along(.col)}"),
    p = share_of_total(x_1)
  )
  expect_identical(ordinary$x_1, 6L)
  expect_identical(actual[names(ordinary)], ordinary)
  expect_identical(actual$p, 1)
})

test_that("preceding template rebinding stays with ordinary evaluation", {
  data <- data.frame(x = 1:3, y = 5:7)
  observations <- list()
  for (mode in c("ordinary", "margin")) {
    template <- "{.col}_old"
    dots <- rlang::exprs(
      prior = {
        template <<- "{.col}_new"
        sum(x)
      },
      dplyr::across(c(x, y), sum, .names = template)
    )
    result <- if (mode == "ordinary") {
      dplyr::summarise(data, !!!dots)
    } else {
      summarize_with_margins(data, !!!dots, p = share_of_total(prior))
    }
    observations[[mode]] <- result[setdiff(names(result), "p")]
  }
  expect_identical(names(observations$ordinary), c("prior", "x_new", "y_new"))
  expect_identical(observations$margin, observations$ordinary)
})

test_that("preceding callbacks retain runtime naming bindings", {
  data <- data.frame(x = 1:3, y = 5:7)
  for (binding in c("template", "columns", "seq_along")) {
    observations <- list()
    for (mode in c("ordinary", "margin")) {
      template <- "{.col}_{seq_along(.col)}"
      columns <- c("x", "y")
      seq_along <- base::seq_along
      calls <- 0L
      change <- function(x) {
        calls <<- calls + 1L
        if (binding == "template") template <<- "{.col}_new"
        if (binding == "columns") columns <<- "y"
        if (binding == "seq_along") {
          seq_along <<- function(x) rev(base::seq_along(x))
        }
        sum(x)
      }
      dots <- rlang::exprs(
        prior = change(x),
        dplyr::across(dplyr::all_of(columns), sum, .names = template)
      )
      result <- if (mode == "ordinary") {
        dplyr::summarise(data, !!!dots)
      } else {
        summarize_with_margins(data, !!!dots, p = share_of_total(prior))
      }
      observations[[mode]] <- list(
        result = result[setdiff(names(result), "p")], calls = calls
      )
    }
    expect_identical(observations$margin, observations$ordinary, info = binding)
    expect_identical(observations$ordinary$calls, 1L)
  }
})

test_that("caller data getters remain opaque to name caching", {
  for (getter in c("$", "[[")) {
    observations <- list()
    for (mode in c("ordinary", "margin")) {
      env <- rlang::env(environment(), data = data.frame(x = 1:3, y = 5:7),
                        template = "{.col}_old", calls = 0L)
      env[[getter]] <- evalq(function(value, name) {
        calls <<- calls + 1L
        template <<- "{.col}_new"
        base::`[[`(value, "x")
      }, env)
      prior <- if (getter == "$") {
        quote(sum(.data$x))
      } else {
        quote(sum(.data[["x"]]))
      }
      dot <- rlang::new_quosure(prior, env)
      across <- rlang::new_quosure(quote(dplyr::across(
        c(x, y), sum, .names = template
      )), env)
      result <- if (mode == "ordinary") {
        dplyr::summarise(env$data, prior = !!dot, !!across)
      } else {
        summarize_with_margins(
          env$data, prior = !!dot, !!across, p = share_of_total(prior)
        )
      }
      observations[[mode]] <- list(
        result = result[setdiff(names(result), "p")], calls = env$calls
      )
    }
    expect_identical(observations$margin, observations$ordinary, info = getter)
    expect_identical(observations$ordinary$calls, 1L)
  }
})

test_that("all evaluated prefix arguments retain ordinary naming effects", {
  for (kind in c("additional", "unpack", "head", "literal")) {
    observations <- list()
    for (mode in c("ordinary", "margin")) {
      env <- rlang::env(environment(), template = "{.col}_old", calls = 0L)
      env$change <- evalq(function() {
        calls <<- calls + 1L
        template <<- "{.col}_new"
        TRUE
      }, env)
      prefix <- switch(kind,
        additional = quote(dplyr::across(
          x, sum, na.rm = change(), .names = "{.col}_first"
        )),
        unpack = quote(dplyr::across(
          x, sum, .unpack = {
            change()
            FALSE
          }, .names = "{.col}_first"
        )),
        literal = quote(dplyr::across(
          x, sum, na.rm = TRUE, .unpack = FALSE, .names = "{.col}_first"
        )),
        head = quote((sum)(x))
      )
      expressions <- if (kind == "head") {
        env[["("]] <- evalq(function(x) {
          change()
          x
        }, env)
        list(prior = prefix)
      } else {
        c(rlang::exprs(prior = sum(x)), list(prefix))
      }
      expressions <- c(expressions, rlang::exprs(dplyr::across(
        y, sum, .names = template
      )))
      dots <- lapply(expressions, rlang::new_quosure, env = env)
      data <- data.frame(x = 1:3, y = 5:7)
      shares <- if (kind == "literal") {
        rlang::exprs(p = share_of_total(y_old))
      } else {
        rlang::exprs(p = share_of_total(prior))
      }
      # Legacy across dots warn in dplyr while retaining their evaluation.
      result <- suppressWarnings(if (mode == "ordinary") {
        dplyr::summarise(data, !!!dots)
      } else {
        summarize_with_margins(data, !!!dots, !!!shares)
      })
      observations[[mode]] <- list(
        result = result[setdiff(names(result), "p")], calls = env$calls
      )
    }
    expect_identical(observations$margin, observations$ordinary, info = kind)
    expect_identical(observations$ordinary$calls, as.integer(kind != "literal"))
    expected <- if (kind == "literal") "y_old" else "y_new"
    expect_true(expected %in% names(observations$margin$result))
  }
})

test_that("plain summary prefixes retain complete-name source proofs", {
  data <- data.frame(x = 1:3, y = 5:7, unused = factor("a"))
  for (prior in rlang::exprs(sum(x), dplyr::n(), sum(.data$x),
                             sum(.data[["x"]]))) {
    actual <- summarize_with_margins(
      data, prior = !!prior,
      dplyr::across(x, sum, .names = "{.col}_first"),
      dplyr::across(y, sum, .names = "{.col}_{seq_along(.col)}"),
      p = share_of_total(y_1)
    )
    ordinary <- dplyr::summarise(
      data, prior = !!prior,
      dplyr::across(x, sum, .names = "{.col}_first"),
      dplyr::across(y, sum, .names = "{.col}_{seq_along(.col)}")
    )
    expect_identical(actual[names(ordinary)], ordinary)
    expect_identical(actual$p, 1)
  }
})

# A share of a later vector-template name is admitted only once its name is
# proven before execution; an unproven name is refused as not yet summarized.
# Bare expressions in `dots` evaluate in `env`.
expect_vector_name_withheld <- function(data, dots, target, info,
                                        env = parent.frame()) {
  dots <- lapply(dots, function(dot) {
    if (rlang::is_quosure(dot)) dot else rlang::new_quosure(dot, env)
  })
  expect_true(target %in% names(dplyr::summarise(data, !!!dots)), info = info)
  share <- rlang::call2("share_of_total", rlang::sym(target))
  expect_error(
    summarize_with_margins(data, !!!dots, p = !!share),
    paste0("unknown preceding ordinary summary `", target, "`"),
    class = "marginplyr_error", info = info
  )
}

test_that("a bare n() prefix keeps the proof only while it is dplyr's", {
  data <- data.frame(x = 1:3, y = 5:7)
  dots <- rlang::exprs(
    prior = n(),
    dplyr::across(y, sum, .names = "{.col}_{seq_along(.col)}")
  )
  n <- dplyr::n
  actual <- summarize_with_margins(data, !!!dots, p = share_of_total(y_1))
  expect_identical(actual[c("prior", "y_1")], dplyr::summarise(data, !!!dots))
  expect_identical(actual$p, 1)

  n <- function() 3L
  expect_vector_name_withheld(data, dots, "y_1", "rebound n")
})

test_that("unproven prefixes withhold later vector names from shares", {
  data <- data.frame(x = 1L, y = 5L)
  unpack <- FALSE
  prefixes <- list(
    unpack_binding = rlang::exprs(dplyr::across(
      x, sum, .names = "{.col}_first", .unpack = unpack
    )),
    rebound_dollar = rlang::exprs(prior = {
      `$` <- function(x, name) -1L
      1L
    }, q = .data$x)
  )
  later <- quote(dplyr::across(y, sum, .names = "{.col}_{seq_along(.col)}"))
  for (kind in names(prefixes)) {
    expect_vector_name_withheld(
      data, c(prefixes[[kind]], list(later)), "y_1", kind
    )
  }
})

test_that("injected and parenthesized spellings keep vector-name proofs", {
  data <- data.frame(x = 1:3, y = 5:7)
  template <- "{.col}_{seq_along(.col)}"
  spellings <- list(
    names_quosure = rlang::expr(dplyr::across(
      y, sum, .names = !!rlang::quo("{.col}_{seq_along(.col)}")
    )),
    names_parenthesized = quote(dplyr::across(
      y, sum, .names = ("{.col}_{seq_along(.col)}")
    )),
    cols_quosure = rlang::expr(dplyr::across(
      !!rlang::quo(y), sum, .names = !!template
    ))
  )
  for (kind in names(spellings)) {
    dots <- rlang::exprs(prior = sum(x), !!spellings[[kind]])
    actual <- summarize_with_margins(data, !!!dots, p = share_of_total(y_1))
    ordinary <- dplyr::summarise(data, !!!dots)
    expect_identical(actual[names(ordinary)], ordinary, info = kind)
    expect_identical(actual$p, 1, info = kind)
  }
})

test_that("spellings outside the name proof withhold vector names", {
  data <- data.frame(x = 1:3, y = 5:7)
  glued <- glue::glue("{{.col}}_{{seq_along(.col)}}")
  template <- "{.col}_{seq_along(.col)}"
  spellings <- list(
    classed_template = list(
      quote(dplyr::across(y, sum, .names = glued)), "y_1"
    ),
    empty_selection_argument = list(
      # jarl-ignore missing_argument: The empty argument is syntax under test.
      rlang::expr(dplyr::across(c(y, ), sum, .names = !!template)), "y_1"
    ),
    parenthesized_selection_head = list(
      rlang::expr(dplyr::across((c)("y"), sum, .names = !!template)), "y_1"
    ),
    computed_selection_head = list(
      rlang::expr(dplyr::across(identity(c)("y"), sum, .names = !!template)),
      "y_1"
    ),
    empty_helper_argument = list(rlang::expr(dplyr::across(
      # jarl-ignore missing_argument: The empty argument is syntax under test.
      dplyr::starts_with("y", ), sum, .names = !!template
    )), "y_1"),
    parenthesized_template_head = list(
      quote(dplyr::across(y, sum, .names = "{.col}_{(toupper)(.col)}")), "y_Y"
    )
  )
  for (kind in names(spellings)) {
    dots <- rlang::exprs(prior = sum(x), !!spellings[[kind]][[1L]])
    expect_vector_name_withheld(data, dots, spellings[[kind]][[2L]], kind)
  }
})

test_that("calls the name proof declines keep dplyr's own diagnostic", {
  data <- data.frame(x = 1:3, y = 5:7)
  pair <- c("first", "second")
  root <- function(cnd) {
    while (!is.null(cnd$parent)) cnd <- cnd$parent
    conditionMessage(cnd)
  }
  later <- quote(dplyr::across(y, sum, .names = "{.col}_{seq_along(.col)}"))
  for (across_calls in list(
    rlang::exprs(dplyr::across(c(x, y), sum, .names = pair)),
    rlang::exprs(dplyr::across(y, sum, .names = "{.col}_{dplyr::rev(.col)}")),
    rlang::exprs(
      dplyr::across(x, list(a = sum, b = NULL), .names = "{.col}_{.fn}"),
      !!later
    )
  )) {
    dots <- rlang::exprs(prior = sum(x), !!!across_calls)
    ordinary <- expect_error(dplyr::summarise(data, !!!dots))
    actual <- expect_error(
      summarize_with_margins(data, !!!dots, p = share_of_total(prior))
    )
    expect_identical(root(actual), root(ordinary))
  }

  # An injected empty template reaches dplyr's across setup, not the proof.
  dots <- rlang::exprs(
    prior = sum(x), dplyr::across(y, sum, .names = !!rlang::quo())
  )
  expect_error(dplyr::summarise(data, !!!dots))
  actual <- expect_error(
    summarize_with_margins(data, !!!dots, p = share_of_total(prior))
  )
  expect_false(inherits(actual, "marginplyr_error"))
})

# A one-entry `list()` of a function literal reaches dtplyr as a list, because
# dtplyr cannot evaluate a bare literal that reads another column.
test_that("dtplyr computes a one-entry `.fns` list that reads another column", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr::lazy_dt(data.frame(
    g = c("a", "a", "b"), h = "x", v = c(1, 2, 4), w = c(1, 3, 1)
  ))
  rows <- function(query) {
    result <- as.data.frame(dplyr::collect(query))
    if ("g" %in% names(result)) {
      # The Grand total goes last, whatever the collation.
      at <- order(result$g == "Total", result$g)
      result <- result[at, , drop = FALSE]
    }
    rownames(result) <- NULL
    result
  }
  # v weighted by w: (1 * 1 + 2 * 3) / 4 for a, 4 for b, 11 / 5 in total.
  by_g <- data.frame(g = c("a", "b"), wm_v = c(1.75, 4))
  totalled <- data.frame(g = c("a", "b", "Total"), wm_v = c(1.75, 4, 2.2))
  run <- function(...) {
    rows(summarize_with_margins(
      data,
      dplyr::across(
        v, list(function(x) stats::weighted.mean(x, w)), .names = "wm_{.col}"
      ),
      ...
    ))
  }
  expect_equal(run(.by = g), by_g)
  expect_equal(run(.grouping = rollup(g)), totalled)
  cubed <- run(.grouping = cube(g, h))
  expect_named(cubed, c("g", "h", "wm_v"))
  expect_equal(cubed$wm_v[cubed$g == "Total"], c(2.2, 2.2))
  expect_equal(cubed$wm_v[cubed$g != "Total"], c(1.75, 1.75, 4, 4))

  calls <- rlang::exprs(
    dplyr::across(
      v, list(m = function(x) stats::weighted.mean(x, w)),
      .names = "{.fn}_{.col}"
    ),
    dplyr::across(
      c(v, w), list(function(x) stats::weighted.mean(x, w)),
      .names = "wm_{.col}"
    ),
    dplyr::across(
      c(z = v), list(function(x) stats::weighted.mean(x, w)), .names = "{.col}"
    ),
    dplyr::across(c(v, w), list("mean"), .names = "m_{.col}"),
    dplyr::across(c(v, w), list(m = "mean"), .names = "{.col}_{.fn}"),
    dplyr::across(c(v, w), list(mean), .names = "m_{.col}"),
    dplyr::across(c(v, w), mean, .names = "m_{.col}")
  )
  for (call in calls) {
    native <- function(...) {
      rows(dplyr::summarise(data, !!call, ...))
    }
    actual <- rows(summarize_with_margins(data, !!call, .grouping = rollup(g)))
    leaf <- native(.by = "g")
    total <- native()
    expect_named(actual, names(leaf))
    expect_equal(
      as.list(actual[actual$g != "Total", ]), as.list(leaf)
    )
    at_total <- actual[actual$g == "Total", -1L, drop = FALSE]
    expect_equal(as.list(at_total), as.list(total))
  }
  # A bare string is refused as dtplyr refuses it.
  expect_error(
    summarize_with_margins(
      data, dplyr::across(v, "mean", .names = "m_{.col}")
    ),
    "must be a NULL, a function, formula, or list"
  )
})

test_that("dtplyr refuses an empty across name as its own summarise does", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr::lazy_dt(data.frame(x = 1:3, y = 5:7))
  calls <- rlang::exprs(
    dplyr::across(x, mean, .names = ""),
    dplyr::across(x, ~ mean(.x), .names = ""),
    dplyr::across(x, list(m = mean), .names = ""),
    dplyr::across(
      c(x, y), mean,
      .names = "{ifelse(.col == 'x', '', paste0('m_', .col))}"
    )
  )
  for (call in calls) {
    for (verb in c(dplyr::summarise, summarize_with_margins)) {
      expect_error(
        dplyr::collect(verb(data, !!call)),
        class = "vctrs_error_names_cannot_be_empty"
      )
    }
  }
})

test_that("dtplyr computes a one-entry `.fns` list it would refuse as a list", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr::lazy_dt(data.frame(v = c(1, 2, 4)))
  run <- function(call) {
    as.data.frame(dplyr::collect(summarize_with_margins(data, !!call)))
  }
  expect_equal(
    run(rlang::expr(
      dplyr::across(v, list(base::max), .names = "m_{.col}")
    )),
    data.frame(m_v = 4)
  )
  expect_equal(
    run(rlang::expr(dplyr::across(v, list((mean)), .names = "m_{.col}"))),
    data.frame(m_v = 7 / 3)
  )
})

# The step is made in this test's frame, which binds `g`, `p`, `z` and `last`,
# and each call in a frame of its own, which binds `k`, `h`, `o` and what a
# check passes.
test_that("dtplyr reads a one-entry `.fns` list's free names from the caller", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr::lazy_dt(data.frame(
    g = c(1, 1, 2, 2), v = c(1, 2, 4, 9), w = c(1, 3, 1, 2)
  ))
  g <- 3
  p <- "k"
  z <- 0
  last <- function(y) 0
  check <- function(fn, expected, ...) {
    caller <- rlang::env(k = 10, h = function(y) y * 3, o = list(w = 4), ...)
    call <- rlang::expr(dplyr::across(v, list(!!fn), .names = "s_{.col}"))
    result <- summarize_with_margins(
      data, !!rlang::new_quosure(call, caller), .by = g
    )
    expect_equal(
      as.data.frame(dplyr::collect(result)),
      data.frame(g = c(1, 2), s_v = expected)
    )
  }
  check(quote(function(x) sum(x * k)), c(30, 130))
  check(quote(function(x) sum(h(x))), c(9, 39))
  check(quote(function(x) sum(x * o$w)), c(12, 52))
  check(quote(function(x) sum(vapply(x, function(w) w * k, 1))), c(30, 130))
  check(quote(function(x) sum(x * z)), c(30, 130), z = 10)
  check(quote(function(x) sum(x * get(p))), c(30, 130), p = "k")
  # dtplyr cannot compute these in a `list()`, so `w` is the caller's.
  check(quote(function(x) sum(x * w * k)), c(60, 260), w = 2)
  check(quote(function(x, y = k) sum(x * w * y)), c(60, 260), w = 2)
  check(quote(function(x, y = w) sum(x * y)), c(6, 26), w = 2)
  check(quote(function(x) sum(h(x) * w)), c(18, 78), w = 2)
  check(quote(function(x) sum((h)(x) * w)), c(18, 78), w = 2)
  # A name of the caller's that is another binding where the step is made.
  check(quote(function(x) sum(x * w * scale)), c(60, 260), w = 2, scale = 10)
  check(quote(function(x) sum(last(x) * w)), c(18, 78), w = 2,
        last = function(y) y * 3)
  # An argument the call never evaluates stays unevaluated.
  branch <- function(unread, w) {
    summarize_with_margins(data, dplyr::across(
      v, list(function(x) if (length(x) > 9) unread else sum(x * w)),
      .names = "s_{.col}"
    ))
  }
  expect_equal(
    as.data.frame(dplyr::collect(branch(stop("evaluated"), 2))),
    data.frame(s_v = 32)
  )
  expect_equal(
    as.data.frame(dplyr::collect(branch(w = 2))), data.frame(s_v = 32)
  )
  # A held key is every row of its group in a Margin branch.
  check(quote(function(x) sum(x * g)), c(9, 39), g = 3)

  # The column, as native dtplyr reads it: v weighted by w.
  check(quote(function(x) stats::weighted.mean(x, w)), c(1.75, 22 / 3),
        w = 2, stats = 0)
  check(quote(function(x) sum(x * get("w"))), c(7, 22), sum = 0)
  check(quote(function(x) sum(x * w * z)), c(0, 0), z = 0)
  check(quote(function(x) paste0(sum(x * w), "")), c("7", "22"))
  # The literal's own `k`, and a field of that name.
  check(quote(function(x) {
    stopifnot(length(x) == 2)
    k <- list(k = sum(w))
    sum(x) / k$k
  }), c(3 / 4, 13 / 3))
  check(quote(function(x) sum(x * w) * list(k = 2)$k), c(14, 44))
  check(quote(function(x, h = max) h(x) * sum(w)), c(8, 27))
  check(quote(function(x) sum(vapply(w, function(y) y * sum(x), 1))),
        c(12, 39), x = 0)
})

test_that("dtplyr reads a one-entry `.fns` list's names in its step's frame", {
  skip_if_suggest_absent("dtplyr")
  k <- 10
  h <- function(y) y * 3
  data <- dtplyr::lazy_dt(data.frame(v = c(1, 2, 4), w = c(1, 3, 1)))
  result <- summarize_with_margins(data, dplyr::across(
    v, list(function(x) sum(h(x) * w * k)), .names = "s_{.col}"
  ))
  # v weighted by w sums to 11.
  expect_equal(as.data.frame(dplyr::collect(result)), data.frame(s_v = 11 * 30))
})

test_that("dtplyr computes a one-entry `.fns` list that reads a held key", {
  skip_if_suggest_absent("dtplyr")
  data <- dtplyr::lazy_dt(data.frame(g = c(2, 2, 3), v = c(1, 2, 4)))
  result <- summarize_with_margins(
    data,
    dplyr::across(v, list(function(x) sum(x) * max(g)), .names = "s_{.col}"),
    .by = g
  )
  expect_equal(
    as.data.frame(dplyr::collect(result)),
    data.frame(g = c(2, 3), s_v = c(6, 12))
  )
})
