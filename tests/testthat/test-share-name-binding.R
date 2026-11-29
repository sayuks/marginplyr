# On a local frame a share's own name is bound from its dot position on, so a
# later summary that reads it through a callee the dependency walk does not
# know gets the share's marker and not an input column of the same name
# (#1845, ADR 0010).

# `z` and any warning text of the later summary `text`, over an input whose
# `sh` column is `column`, or "error" when the call ends in a condition.
later_share_read <- function(text, column) {
  # tibble_() and its tidyr twins are deprecated; their warning is not the
  # read under test.
  rlang::local_options(lifecycle_verbosity = "quiet")
  data <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4), sh = column)
  call <- str2lang(paste0(
    "summarize_with_margins(data, s = sum(v), sh = share_of_total(s), ",
    "z = ", text, ", .grouping = rollup(g))"
  ))
  warnings <- character()
  tryCatch(
    withCallingHandlers(
      list(z = eval(call, list(data = data))$z, warnings = warnings),
      warning = function(cnd) {
        warnings <<- c(warnings, conditionMessage(cnd))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(cnd) "error"
  )
}

# Each read ends in a condition or in a value the input column does not move.
expect_unmoved_by_input_column <- function(texts) {
  for (text in texts) {
    first <- later_share_read(text, c(100, 200, 300))
    second <- later_share_read(text, c(5, 6, 7))
    expect_identical(first, second, label = text)
  }
}

test_that("an evaluator the walk does not know cannot read the input column", {
  expect_unmoved_by_input_column(c(
    "glue::identity_transformer('sum(sh)')",
    "tibble::tibble_('sum(sh)')[[1]]",
    "cli::format_error('{sh}')",
    "cli::format_warning('{sh}')",
    "cli::cli_warn('{sh}')"
  ))
})

test_that("tidyr's evaluators cannot read the input column", {
  skip_if_suggest_absent("tidyr")
  expect_unmoved_by_input_column(c(
    "tidyr::crossing_('sum(sh)')[[1]]",
    "tidyr::nesting_('sum(sh)')[[1]]"
  ))
})

test_that("a later summary whose value holds a share's marker is refused", {
  rlang::local_options(lifecycle_verbosity = "quiet")
  data <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4),
                         sh = c(100, 200, 300))
  error <- expect_error(summarize_with_margins(
    data, s = sum(v), sh = share_of_total(s),
    z = tibble::tibble_("sh")[[1L]], .grouping = rollup(g)
  ), "cannot use an earlier Total share (`sh`)", fixed = TRUE)
  expect_s3_class(error, "marginplyr_error")

  nested <- expect_error(summarize_with_margins(
    data, s = sum(v), sh = share_of_total(s),
    tibble::tibble(z = list(list(tibble::tibble_("sh")[[1L]]))),
    .grouping = rollup(g)
  ), "cannot use an earlier Total share (`sh`)", fixed = TRUE)
  expect_s3_class(nested, "marginplyr_error")
})

test_that("a later summary holding another environment is kept", {
  data <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  result <- summarize_with_margins(
    data, s = sum(v), sh = share_of_total(s), z = list(globalenv()),
    .grouping = rollup(g)
  )
  expect_identical(result$z, rep(list(globalenv()), 3L))
  expect_equal(result$sh, c(3, 4, 7) / 7)
})

test_that("a later frame re-emitting a share under its name is refused", {
  data <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4),
                         sh = c(100, 200, 300))
  error <- expect_error(summarize_with_margins(
    data, s = sum(v), sh = share_of_total(s),
    tibble::tibble(sh = glue::identity_transformer("sh", environment())),
    w = 2, .grouping = rollup(g)
  ), "cannot use an earlier Total share (`sh`)", fixed = TRUE)
  expect_s3_class(error, "marginplyr_error")

  # A top-level across() is not wrapped, so the name it builds is what refuses.
  across <- expect_error(summarize_with_margins(
    data, s = sum(v), sh = share_of_total(s),
    dplyr::across(v, ~ glue::identity_transformer("sh", environment()),
                  .names = "{substr('shx', 1, 2)}"),
    .grouping = rollup(g)
  ), "Total-share output name `sh` conflicts with an ordinary summary",
  fixed = TRUE)
  expect_s3_class(across, "marginplyr_error")
})

test_that("every earlier-share refusal blames summarize_with_margins()", {
  data <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4),
                         sh = c(100, 200, 300))
  # The walk, the result check, and the check of an evaluated value.
  for (text in c(
    "z = sh + 1",
    "dplyr::across(v, ~ glue::identity_transformer('sh', environment()))",
    "z = glue::identity_transformer('sh', environment())"
  )) {
    call <- str2lang(paste0(
      "summarize_with_margins(data, s = sum(v), sh = share_of_total(s), ",
      text, ", .grouping = rollup(g))"
    ))
    error <- expect_error(
      eval(call), "cannot use an earlier Total share", fixed = TRUE
    )
    expect_identical(error$call[[1L]], quote(summarize_with_margins),
                     label = text)
  }
})

test_that("a frame creating a share's name is still a name conflict", {
  plain <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  shadowed <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4),
                             sh = c(100, 200, 300))
  for (data in list(plain, shadowed, plain[0L, ], shadowed[0L, ])) {
    later <- expect_error(summarize_with_margins(
      data, s = sum(v), sh = share_of_total(s), tibble::tibble(sh = 99),
      .grouping = rollup(g)
    ), "Total-share output name `sh` conflicts with an ordinary summary",
    fixed = TRUE)
    expect_s3_class(later, "marginplyr_error")
    earlier <- expect_error(summarize_with_margins(
      data, s = sum(v), tibble::tibble(sh = 99), sh = share_of_total(s),
      .grouping = rollup(g)
    ), "Total-share output name `sh` conflicts with an ordinary summary",
    fixed = TRUE)
    expect_s3_class(earlier, "marginplyr_error")
  }
})

test_that("summaries reading no share keep their values and order", {
  data <- tibble::tibble(k = "x", g = c("a", "a", "b"), v = c(1, 2, 4),
                         sh = c(100, 200, 300))
  result <- summarize_with_margins(
    data[-1L], s = sum(v), q = sum(sh), sh = share_of_total(s),
    m = mean(v), .grouping = rollup(g)
  )
  expect_identical(names(result), c("g", "s", "q", "sh", "m"))
  expect_identical(result$q, c(300, 300, 600))
  expect_equal(result$sh, c(3, 4, 7) / 7)
  expect_equal(result$m, c(1.5, 4, 7 / 3))

  grouped <- summarize_with_margins(
    dplyr::group_by(data, k), s = sum(v), q = sum(sh),
    sh = share_of_total(s), m = mean(v), .grouping = rollup(g)
  )
  expect_identical(names(grouped), c("k", "g", "s", "q", "sh", "m"))
  expect_identical(grouped$q, c(300, 300, 600))
})

test_that("a later summary of the wrong size is blamed as without a share", {
  data <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  for (text in c("z = v", "z = dplyr::pick(v)")) {
    for (rest in c("", ", w = 1")) {
      call <- str2lang(paste0(
        "summarize_with_margins(data, s = sum(v), sh = share_of_total(s), ",
        text, rest, ", .grouping = rollup(g))"
      ))
      expect_error(eval(call), "`z` must be size 1, not 2.", fixed = TRUE,
                   label = paste0(text, rest))
    }
  }
})

# A list nested `depth` levels around `leaf`.
nested_list <- function(depth, leaf) {
  Reduce(function(acc, i) list(acc), seq_len(depth), leaf)
}

# Each deep call runs under `tryCatch()`, as `caught()` in
# `test-deep-caller-structures.R` does and for its reason, so a walk making one
# R call per level fails here promptly rather than hanging testthat.
caught <- function(code) {
  tryCatch(code, error = identity)
}

test_that("a deeply nested summary value beside a share is kept", {
  data <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  for (depth in c(5000L, 100000L)) {
    deep <- nested_list(depth, 1)
    for (share in c("share_of_total(s)", "share_of_parent(s)")) {
      for (dots in c(
        paste0("s = sum(v), sh = ", share, ", k = list(deep)"),
        paste0("k = list(deep), s = sum(v), sh = ", share)
      )) {
        call <- str2lang(paste0(
          "summarize_with_margins(data, ", dots, ", .grouping = rollup(g))"
        ))
        result <- caught(eval(call))
        label <- paste(depth, dots)
        expect_true(is.data.frame(result), label = label)
        expect_identical(result$g, c("a", "b", "Total"), label = label)
        expect_equal(result$sh, c(3, 4, 7) / 7, label = label)
        expect_identical(result$k, rep(list(deep), 3L), label = label)
      }
    }
  }
})

test_that("a share's marker held deep in a later summary is refused", {
  rlang::local_options(lifecycle_verbosity = "quiet")
  data <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4),
                         sh = c(100, 200, 300))
  error <- caught(summarize_with_margins(
    data, s = sum(v), sh = share_of_total(s),
    z = list(nested_list(5000L, tibble::tibble_("sh")[[1L]])),
    .grouping = rollup(g)
  ))
  expect_s3_class(error, "marginplyr_error")
  expect_match(conditionMessage(error),
               "cannot use an earlier Total share (`sh`)", fixed = TRUE)
})
