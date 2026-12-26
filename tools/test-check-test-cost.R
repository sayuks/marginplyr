# Exercise tools/check-test-cost.R on a stand-in package in a scratch directory:
# it lists the `test_that()` calls whose own and child processes' CPU seconds
# pass its limit.
script <- normalizePath("tools/check-test-cost.R")
rscript <- file.path(R.home("bin"), "Rscript")
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)

package <- tempfile("test-cost-")
tests <- file.path(package, "tests", "testthat")
dir.create(tests, recursive = TRUE)
writeLines(
  c("Package: costfixture", "Version: 0.0.1", "Title: Stand-in",
    "Description: Stand-in for the test-cost fixture.", "License: MIT",
    "Author: A", "Maintainer: A <a@b.c>", "Encoding: UTF-8",
    "Config/testthat/edition: 3"),
  file.path(package, "DESCRIPTION")
)
writeLines("", file.path(package, "NAMESPACE"))

run <- function(...) {
  previous <- setwd(package)
  on.exit(setwd(previous), add = TRUE)
  output <- suppressWarnings(
    system2(rscript, c(shQuote(script), ...), stdout = TRUE, stderr = TRUE)
  )
  status <- attr(output, "status")
  list(
    status = if (is.null(status)) 0L else status,
    output = output,
    text = paste(output, collapse = "\n")
  )
}
has <- function(result, fragment) {
  expect(
    grepl(fragment, result$text, fixed = TRUE),
    paste0("Missing `", fragment, "` in:\n", result$text)
  )
}
lacks <- function(result, fragment) {
  expect(
    !grepl(fragment, result$text, fixed = TRUE),
    paste0("Unexpected `", fragment, "` in:\n", result$text)
  )
}

# Spins for `seconds` of the process's own CPU, however loaded the machine is.
spin <- c(
  "spin <- function(seconds) {",
  "  until <- sum(proc.time()[1:2]) + seconds",
  "  while (sum(proc.time()[1:2]) < until) NULL",
  "}"
)
writeLines(spin, file.path(tests, "helper-spin.R"))

# Nothing above the limit, seconds asleep included: one line says so.
writeLines(c(
  "expect_true(TRUE)",
  "test_that(\"quick\", expect_true(TRUE))",
  "test_that(\"asleep\", {",
  "  Sys.sleep(2.5)",
  "  expect_true(TRUE)",
  "})"
), file.path(tests, "test-quick.R"))
# No other file whose name holds `quick` is run.
for (name in c("test-quick-other.R", "test-other-quick.R")) {
  writeLines("test_that(\"other\", fail(\"another file ran\"))",
             file.path(tests, name))
}
quick <- run("test-quick.R")
expect(quick$status == 0L, quick$text)
expect(
  sum(grepl("CPU seconds", quick$output, fixed = TRUE)) == 1L,
  quick$text
)
has(quick, "No test_that() in test-quick.R took more than 2 CPU seconds.")
lacks(quick, "another file ran")
lacks(quick, "loop's variable")

# Each call above the limit is listed with its expectations and the questions,
# whether the CPU is the test process's or a child's, and the run succeeds.
writeLines(c(
  "test_that(\"quick\", expect_true(TRUE))",
  "test_that(\"skipped\", skip(\"not here\"))",
  "test_that(\"spins here\", {",
  "  warning(\"noted\")",
  "  spin(2.5)",
  "  expect_true(TRUE)",
  "  expect_equal(1, 1)",
  "})",
  "test_that(\"spins in a child\", {",
  "  code <- tempfile()",
  "  writeLines(c(\"spin <-\", deparse(spin), \"spin(2.5)\"), code)",
  "  status <- system2(file.path(R.home(\"bin\"), \"Rscript\"), shQuote(code))",
  "  expect_identical(status, 0L)",
  "})",
  "test_that(\"outer\", {",
  "  spin(2.5)",
  "  test_that(\"inner\", expect_true(TRUE))",
  "  expect_true(TRUE)",
  "})"
), file.path(tests, "test-slow.R"))
slow <- run("tests/testthat/test-slow.R")
expect(slow$status == 0L, slow$text)
expect(
  any(grepl("CPU seconds, 2 expectations: spins here$", slow$output)) &&
    any(grepl("CPU seconds, 1 expectation: spins in a child$", slow$output)) &&
    any(grepl("CPU seconds, 1 expectation: outer$", slow$output)) &&
    !any(grepl("expectations?: (quick|inner)$", slow$output)),
  slow$text
)
has(slow, "Does a reference or a result computed inside a loop depend on")
has(slow, "Is a cell an exact duplicate of another?")
has(slow, "Is anything computed that no expectation reads?")
has(slow, "*Test seams* in design/architecture.md")

# A failing test fails the script, whose output keeps every failure and the
# listing.
writeLines(c(
  "test_that(\"spins and fails\", {",
  "  spin(2.5)",
  "  for (index in 1:12) {",
  "    expect_identical(\"got\", \"wanted\", label = paste(\"value\", index))",
  "  }",
  "})",
  "test_that(\"passes\", expect_true(TRUE))"
), file.path(tests, "test-failing.R"))
failing <- run("test-failing.R")
expect(failing$status != 0L, failing$text)
for (index in 1:12) has(failing, paste("Expected value", index, "to be"))
has(failing, "12 expectations: spins and fails")

# An error outside `test_that()` fails the script too.
writeLines("stop(\"file boom\")", file.path(tests, "test-broken.R"))
broken <- run("test-broken.R")
expect(broken$status != 0L, broken$text)
has(broken, "file boom")

# The argument names one existing test file.
for (argument in list(character(), "test-absent.R", "helper-spin.R",
                      "nowhere/test-quick.R", file.path(tests, "test-quick.R"),
                      c("test-quick.R", "test-slow.R"))) {
  refused <- run(argument)
  expect(refused$status != 0L, refused$text)
  has(refused, "Name one test file")
}

cat("Test cost command fixtures passed.\n")
