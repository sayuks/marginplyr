# What a caller hands a Margin summary may be as deep as `dplyr::summarise()`
# takes on the same local input (ADR 0044's *Reference operations*, #1860).

# 2,001 columns of `c(1, 2, 4)` by `g`, and `sum(c1 + c2 + ... + c2001)`, a
# call nested 2,000 levels deep, which plain dplyr evaluates.
deep_sum_input <- function(columns = 2001L) {
  tibble::as_tibble(c(
    list(g = c("a", "a", "b")),
    stats::setNames(
      rep(list(c(1, 2, 4)), columns), paste0("c", seq_len(columns))
    )
  ))
}
deep_sum <- function(data) {
  Reduce(function(left, right) call("+", left, right),
         rlang::syms(setdiff(names(data), "g")))
}

test_that("a summary nested 2,000 calls deep returns dplyr's values", {
  wide <- deep_sum_input()
  total <- deep_sum(wide)
  rolled <- caught(summarize_with_margins(
    wide, t = sum(!!total), .grouping = rollup(g)
  ))
  expect_s3_class(rolled, "data.frame")
  expect_identical(rolled$g, c("a", "b", "Total"))
  expect_identical(rolled$t, c(6003, 8004, 14007))

  ungrouped <- caught(summarize_with_margins(wide, t = sum(!!total)))
  expect_s3_class(ungrouped, "data.frame")
  expect_identical(ungrouped$t, 14007)
})

# Before R 4.4.0 the stack error R raises carries no `stackOverflowError`
# class, so the label is asked for under an `rlang::as_label()` that raises
# what it raised as a plain error.
test_that("a summary nested 2,000 calls deep is labelled without R's class", {
  as_label <- rlang::as_label
  local_mocked_bindings(
    as_label = function(x) {
      tryCatch(as_label(x), stackOverflowError = function(cnd) {
        stop(conditionMessage(cnd), call. = FALSE)
      })
    },
    .package = "rlang"
  )
  wide <- deep_sum_input()
  total <- deep_sum(wide)
  rolled <- caught(summarize_with_margins(
    wide, t = sum(!!total), .grouping = rollup(g)
  ))
  expect_s3_class(rolled, "data.frame")
  expect_identical(rolled$t, c(6003, 8004, 14007))
})

test_that("a deep summary beside a share and read by a later one is kept", {
  wide <- deep_sum_input()
  total <- deep_sum(wide)
  shared <- caught(summarize_with_margins(
    wide, t = sum(!!total), sh = share_of_total(t), .grouping = rollup(g)
  ))
  expect_s3_class(shared, "data.frame")
  expect_identical(shared$t, c(6003, 8004, 14007))
  expect_equal(shared$sh, c(3, 4, 7) / 7)

  later <- caught(summarize_with_margins(
    wide, t = sum(!!total), u = t + sum(!!total), .grouping = rollup(g)
  ))
  expect_s3_class(later, "data.frame")
  expect_identical(later$u, 2 * c(6003, 8004, 14007))
})

# A caller's error of class `deep_caller_error` under `depth` parents. The
# outermost layer carries `token`, by which the chain is found again.
deep_caller_error <- function(depth, token) {
  cnd <- rlang::error_cnd("deep_caller_error", message = "the caller's own")
  for (i in seq_len(depth)) {
    cnd <- rlang::error_cnd(message = "a layer", parent = cnd)
  }
  cnd$token <- token
  cnd
}

# How many parents separate the caller's outermost layer from its own error
# in `cnd`'s chain, or `NA` when the chain does not hold the caller's layers.
caller_chain_depth <- function(cnd, token) {
  while (inherits(cnd, "condition") && !identical(cnd$token, token)) {
    cnd <- cnd$parent
  }
  depth <- 0L
  while (inherits(cnd, "condition") && !inherits(cnd, "deep_caller_error")) {
    cnd <- cnd$parent
    depth <- depth + 1L
  }
  if (inherits(cnd, "deep_caller_error")) depth else NA_integer_
}

# 6,000 parents is past where a walk making one R call per parent ended the
# call, about 3,600 in a summary and 4,700 in a computed `.by`, and short of
# `tools/hunt/depth-sweep.R`'s 20,000, at which formatting the chain's message
# takes rlang and dplyr themselves a minute.
test_that("a caller's error under 6,000 parents reaches the caller whole", {
  data <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  token <- new.env(parent = emptyenv())
  failure <- deep_caller_error(6000L, token)
  raise <- function(x) stop(failure)
  calls <- list(
    summary = quote(summarize_with_margins(
      data, t = raise(v), .grouping = rollup(g)
    )),
    across = quote(summarize_with_margins(
      data, across(v, raise), .grouping = rollup(g)
    )),
    by = quote(summarize_with_margins(data, t = sum(v), .by = raise(g))),
    constructor = quote(summarize_with_margins(
      data, t = sum(v), .grouping = rollup(raise(g))
    ))
  )
  for (site in names(calls)) {
    actual <- caught(eval(calls[[site]]))
    expect_s3_class(actual, "error")
    expect_false(inherits(actual, "marginplyr_error"), label = site)
    expect_identical(caller_chain_depth(actual, token), 6000L, label = site)
  }
})

test_that("a summary nested 2,000 calls deep is kept on a duckplyr frame", {
  skip_if_suggest_absent("duckplyr")
  local_duckplyr()
  wide <- deep_sum_input()
  total <- deep_sum(wide)
  rolled <- caught(summarize_with_margins(
    duckplyr::as_duckdb_tibble(wide), t = sum(!!total), .grouping = rollup(g)
  ))
  expect_s3_class(rolled, "data.frame")
  expect_identical(rolled$t, c(6003, 8004, 14007))
})

test_that("a dd$name() call under 50,000 nested calls is found (#1860)", {
  expr <- quote(dd$sum(x))
  for (i in seq_len(50000L)) expr <- call("f", expr)
  withr::local_options(expressions = 5000L)
  expect_identical(
    duckplyr_dd_call(expr, rlang::new_environment(parent = emptyenv())), "sum"
  )
})
