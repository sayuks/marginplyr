# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A dtplyr summary's local name resolves to a same-named global, natively and
# under the Margin verb alike, which is what four tests depend on (#2117).
if (!all(nzchar(vapply(c("dtplyr"), function(p) system.file(package = p), "")))) { cat("dtplyr not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# A test-isolation defect, not a package defect.
#
# Four dtplyr tests in tests/testthat/test-nested-data-masks.R (#1989) bind a
# local `f` inside a summary, `f <- <sequence>; nrow(f(nested_g))`. dtplyr
# resolves every symbol of a summary against the quosure's environment chain,
# which reaches the global environment, so a global binding named `f` turns the
# summary's own assignment into `..f <- ...` (or the inlined value) and the call
# `f(...)` then finds no function: "could not find function "f"". A driver that
# runs test files with `for (f in files) testthat::test_file(f, ...)` binds
# exactly that global `f`, which is why the four tests failed after another test
# file ran in the same process and passed alone.
#
# This script runs each arm in a fresh process: "clean" (no global `f`) and
# "global" (a global `f` holding a string). In each arm it runs the summary on a
# dtplyr step through summarize_with_margins() and, as the native control, the
# same assignment-then-call shape through dtplyr's own summarise(). Both fail
# alike in the "global" arm, so the behaviour is dtplyr's; what is defective is
# only the tests' dependence on the global environment.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
args <- commandArgs(TRUE)
if (length(args) == 0L) {
  self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  for (arm in c("clean", "global")) {
    cat("==== arm:", arm, "\n")
    out <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(self), arm),
                   stdout = TRUE, stderr = TRUE)
    writeLines(grep("^OMP", out, value = TRUE, invert = TRUE))
  }
  quit(status = 0L)
}
suppressMessages(library(dplyr))
library(magrittr)
if (identical(args[[1L]], "global")) f <- "test-nested-data-masks.R"
nested_g <- tibble::tibble(g = c("x", "y", "z"), aa = c(1L, 1L, 2L))
input <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
lz <- dtplyr::lazy_dt(input)
value <- function(x) {
  tryCatch(paste(as.data.frame(x)$n, collapse = " "),
           error = function(e) paste("ERROR:", conditionMessage(e)))
}
cat("expected (clean arm): n = 2 2 2 for the Margin calls, 2 2 for native\n")
cat("marginplyr, test shape `f <- . %>% filter(aa == 1L); nrow(f(nested_g))`:",
    value(summarize_with_margins(lz, n = {
      f <- . %>% dplyr::filter(aa == 1L)
      nrow(f(nested_g))
    }, .grouping = rollup(g))), "\n")
cat("marginplyr, `f <- head; nrow(f(nested_g, 2L))`:",
    value(summarize_with_margins(lz, n = {
      f <- head
      nrow(f(nested_g, 2L))
    }, .grouping = rollup(g))), "\n")
native <- summarise(group_by(lz, g), n = {
  f <- head
  nrow(f(nested_g, 2L))
})
cat("native dtplyr control, `f <- head; nrow(f(nested_g, 2L))`:",
    value(native), "\n")
cat("native dtplyr translation:\n")
print(show_query(native))
cat("plain data frame (unaffected by a global `f`):",
    value(summarize_with_margins(input, n = {
      f <- head
      nrow(f(nested_g, 2L))
    }, .grouping = rollup(g))), "\n")
