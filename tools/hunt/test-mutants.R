# Exercise tools/hunt/mutants.R on a stand-in package: which of its verdicts
# each edit gets, and which controls and edits it refuses.
script <- normalizePath("tools/hunt/mutants.R")
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)

workspace <- tempfile("mutants-fixture-")
package <- file.path(workspace, "standin")
tests <- file.path(package, "tests", "testthat")
dir.create(tests, recursive = TRUE)
dir.create(file.path(package, "R"))
writeLines(
  c("Package: standin", "Version: 0.0.1", "Title: Stand-in",
    "Description: Stand-in for the mutants fixture.", "License: MIT",
    "Author: A", "Maintainer: A <a@b.c>", "Encoding: UTF-8"),
  file.path(package, "DESCRIPTION")
)
writeLines("export(f)", file.path(package, "NAMESPACE"))
writeLines(c("f <- function() 1", "g <- function() 1", "# NNN"),
           file.path(package, "R", "f.R"))
write_test <- function(name, ...) {
  writeLines(c(...), file.path(tests, paste0("test-", name, ".R")))
}
write_test(
  "value",
  "test_that(\"the value holds\", expect_equal(f(), 1))",
  "test_that(\"nothing is left by another run\", {",
  "  expect_false(file.exists(\"left\"))",
  "  file.create(\"left\")",
  "})"
)
write_test(
  "warned",
  "test_that(\"it ends\", {",
  "  on.exit(warning(\"late\"))",
  "  expect_true(TRUE)",
  "  if (f() != 1) stop(\"broken\")",
  "})"
)
write_test(
  "skipped",
  "test_that(\"it is skipped\", { skip_if(f() == 1); expect_equal(f(), 1) })"
)
write_test("outside", "expect_equal(f(), 1)",
           "test_that(\"one follows\", expect_true(TRUE))")
write_test("failing-outside", "expect_equal(f(), 2)",
           "test_that(\"one follows\", expect_true(TRUE))")
write_test("failing", "test_that(\"it fails\", expect_equal(f(), 2))")

run <- function(filter, ...) {
  mutants <- lapply(list(...), function(edit) {
    c(file = "R/f.R", from = edit[[1L]], to = edit[[2L]])
  })
  file <- file.path(workspace, "mutants.R")
  writeLines(c("mutants <-", deparse(mutants)), file)
  output <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    shQuote(c(script, file, filter, package)), stdout = TRUE, stderr = TRUE
  ))
  status <- attr(output, "status")
  list(status = if (is.null(status)) 0L else status, output = output)
}
reports <- function(result, status, ...) {
  expect(
    identical(result$status, status) && all(c(...) %in% result$output),
    paste(result$output, collapse = "\n")
  )
}
refuses <- function(result, message) {
  expect(
    result$status != 0L && any(grepl(message, result$output, fixed = TRUE)) &&
      !any(grepl("killed", result$output, fixed = TRUE)),
    paste(result$output, collapse = "\n")
  )
}
value <- c("f <- function() 1", "f <- function() 2")
unread <- c("g <- function() 1", "g <- function() 2")

files <- list.files(package, recursive = TRUE, full.names = TRUE)
before <- tools::md5sum(files)
reports(
  run("^value$", value = value, unparsed = c("f <- function() 1", "f <- ("),
      unread = unread),
  1L, "unedited: 2 expectations pass",
  "value: killed by \"the value holds\"", "unparsed: NO RESULT",
  "unread: SURVIVES", "3 mutants, 1 killed"
)
expect(
  identical(
    tools::md5sum(list.files(package, recursive = TRUE, full.names = TRUE)),
    before
  ),
  "A run changed SOURCE"
)
reports(run("^value$", value = value), 0L, "1 mutants, 1 killed")

# An error counts though the test's last condition is a warning.
reports(run("^warned$", value = value), 0L, "value: killed by \"it ends\"")

# So does a failure outside `test_that()` that a `test_that()` follows.
reports(run("^outside$", value = value), 0L, "1 mutants, 1 killed")
refuses(run("^failing-outside$", value = value), "The unedited copy fails")

refuses(run("^no-such-file$", value = value), "gave no test results")
refuses(run("^skipped$", value = value), "ran no expectation")
refuses(run("^failing$", value = value), "The unedited copy fails: it fails.")
refuses(run("^value$", absent = c("h", "i")), "occurs 0 times")
refuses(run("^value$", twice = c("function() 1", "2")), "occurs 2 times")
refuses(run("^value$", overlapping = c("NN", "N")), "occurs 2 times")
refuses(run("^value$", same = c(value[[1L]], value[[1L]])), "changes nothing")

unlink(workspace, recursive = TRUE)
cat("Mutant command fixtures passed.\n")
