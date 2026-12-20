# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On dtplyr across() over list("mean") with .names fails where native dtplyr
# returns (#2116).
if (!all(nzchar(vapply(c("dtplyr"), function(p) system.file(package = p), "")))) { cat("dtplyr not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# On a dtplyr step, across(cols, list("mean"), .names = ...) -- a one-entry
# list whose entry is a function name written as a string -- fails when the
# Margin verb is called, with dtplyr's "`.fns` argument to dtplyr::across()
# must be a NULL, a function, formula, or list". Native dtplyr's summarise()
# evaluates the same across() per grain. Without `.names`, or with two entries,
# the Margin verb returns. dplyr itself refuses a string `.fns` entry.
# The dtplyr branch of rewrite_across_selection() unwraps the one-entry list to
# its bare entry and drops `.names`; dtplyr accepts a string only inside list().
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({
  library(dplyr)
  library(dtplyr)
})

df <- data.frame(
  g = c("a", "a", "b", "b", "b"),
  v = c(1, 2, 3, 4, 10),
  w = c(2, 1, 1, 3, 1)
)

show <- function(label, f) {
  cat("--", label, "\n")
  out <- tryCatch(f(), error = identity)
  if (inherits(out, "error")) {
    cat("   ERROR:", conditionMessage(out), "\n")
  } else {
    print(as.data.frame(out))
  }
}

# Native per-grain oracle bound in Grouping-plan order: (g), then ().
oracle <- function(e) {
  a <- lazy_dt(df) |> summarise(!!e, .by = g) |> collect()
  b <- lazy_dt(df) |> summarise(!!e) |> collect()
  bind_rows(a, mutate(b, g = "Total", .before = 1))
}

cases <- list(
  quote(across(c(v, w), list(m = "mean"), .names = "{.col}_{.fn}")),
  quote(across(c(v, w), list("mean"), .names = "m_{.col}")),
  # Controls the branch does not rewrite:
  quote(across(c(v, w), list(m = "mean"))),
  quote(across(c(v, w), list(m = "mean", s = "sum"), .names = "{.col}_{.fn}"))
)
cat("Expected: marginplyr on lazy_dt() equals native dtplyr per grain.\n\n")
for (e in cases) {
  cat("====", deparse1(e), "\n")
  show("marginplyr, lazy_dt()", function() {
    summarise_with_margins(lazy_dt(df), !!e, .grouping = rollup(g)) |> collect()
  })
  show("native dtplyr, per grain", function() oracle(e))
  show("native dplyr on the data frame, .by = g", function() {
    summarise(df, !!e, .by = g)
  })
}
