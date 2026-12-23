# A refusal raised again answers with the lines cli wrote for it before. These
# tests hold those lines to what `cli::format_inline()` writes at that moment.

# The message of the Package condition `refusal` raises, evaluated where the
# test wrote it, which is where its template reads its values.
refused_with <- function(refusal) {
  unname(tryCatch(refusal, marginplyr_error = function(cnd) cnd$message))
}

local_no_lines <- function(env = parent.frame()) {
  kept <- as.list(diagnostic_lines)
  forget <- function() {
    rm(list = names(diagnostic_lines), envir = diagnostic_lines)
  }
  forget()
  withr::defer({
    forget()
    list2env(kept, diagnostic_lines)
  }, envir = env)
}

test_that("a line is written once for the same template and values", {
  local_no_lines()
  refuse <- function(x) {
    refused_with(abort_marginplyr(c(
      "{cli::qty(length(x))}Column{?s} {.var {x}} {?is/are} unknown.",
      i = "Use {.fun rollup}."
    )))
  }
  expect_identical(
    refuse(c("a", "b")),
    "Columns `a` and `b` are unknown.\ni Use `rollup()`."
  )
  expect_identical(refuse("a"), "Column `a` is unknown.\ni Use `rollup()`.")
  expect_length(diagnostic_lines, 3L)

  local_mocked_bindings(
    format_inline = function(...) stop("written again"), .package = "cli"
  )
  expect_identical(
    refuse(c("a", "b")),
    "Columns `a` and `b` are unknown.\ni Use `rollup()`."
  )
  expect_error(refuse("b"), "written again", fixed = TRUE)
})

test_that("a kept line does not answer for another state of cli", {
  local_no_lines()
  column <- "a"
  refuse <- function() {
    refused_with(abort_marginplyr("{.val {column}} fails {.fun rollup}."))
  }
  plain <- refuse()
  expect_true(cli_writes_plainly())
  expect_other_line <- function() {
    now <- cli::format_inline("{.val {column}} fails {.fun rollup}.")
    expect_identical(refuse(), now)
    expect_false(identical(now, plain))
  }

  withr::with_options(list(cli.num_colors = 256L), expect_other_line())
  local({
    cli::start_app(theme = list(span.val = list(before = "<<")))
    expect_other_line()
  })
  local({
    cli::cli_div(theme = list(span.fun = list(after = ">>")))
    expect_other_line()
  })
  expect_identical(refuse(), plain)
})

test_that("a kept line does not answer for another character encoding", {
  local_no_lines()
  column <- paste0("col_", seq_len(30L))
  refuse <- function() {
    refused_with(abort_marginplyr("{.var {column}} are unknown."))
  }
  for (unicode in c(TRUE, FALSE, TRUE)) {
    withr::with_options(list(cli.unicode = unicode), {
      expect_identical(
        refuse(), cli::format_inline("{.var {column}} are unknown.")
      )
    })
  }
  expect_length(diagnostic_lines, 2L)
})

test_that("cli is asked again wherever it does not write plainly", {
  expect_true(cli_writes_plainly())
  states <- list(
    list(cli.hyperlink = TRUE),
    list(cli.theme = list(span.val = list(before = "<"))),
    list(cli.user_theme = list(span.val = list(before = "<"))),
    list(cli.warn_inline_newlines = TRUE)
  )
  for (state in states) {
    expect_false(withr::with_options(state, cli_writes_plainly()))
  }
  expect_false(withr::with_envvar(
    c(CLI_NO_BUILTIN_THEME = "true"), cli_writes_plainly()
  ))
  local({
    cli::cli_ul()
    expect_false(cli_writes_plainly())
  })
  expect_true(cli_writes_plainly())
})

test_that("a line whose text its values do not decide is left to cli", {
  values <- function(template, x = "a") {
    diagnostic_values(template, environment())
  }
  expect_identical(values("No value."), list())
  expect_identical(values("{.or {.val {x}}} at {x}"), list("a", "a"))
  expect_identical(values("{x}", 2L), list(2L))
  expect_null(values("{x}", 2.5))
  expect_null(values("{x}", factor("a")))
  expect_null(values("Write {{x}}."))
  expect_null(values("{if (TRUE) {x}}"))
  expect_identical(
    refused_with(abort_marginplyr("Write {.code {{.col}}_share}.")),
    cli::format_inline("Write {.code {{.col}}_share}.")
  )
})

test_that("a session keeps a bounded number of lines", {
  local_no_lines()
  for (n in seq_len(300L)) {
    refused_with(abort_marginplyr("Column {n} is unknown."))
  }
  expect_lte(length(diagnostic_lines), 256L)
})
