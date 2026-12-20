# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On dtplyr across() over a one-entry list literal with .names fails where
# native dtplyr returns (#2116).
if (!all(nzchar(vapply(c("dtplyr"), function(p) system.file(package = p), "")))) { cat("dtplyr not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Lane unionpath, candidate 2.
# On a dtplyr step, across() with `.names` and a one-entry list() of a function
# literal that reads another input column, such as
# `across(v, list(\(x) weighted.mean(x, w)), .names = "wm_{.col}")`, fails with
# "object 'w' not found", while native dtplyr computes it per grain. The
# Margin verb rewrites the call for dtplyr: it moves `.names` into the
# selection and unwraps the one-entry list() to the bare function literal, the
# form dtplyr cannot evaluate (native dtplyr fails on that bare form too, but
# the caller did not write it).
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))
Sys.setenv(LANGUAGE = "en")
d <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "x"),
                v = c(1, 2, 4), w = c(1, 3, 1))
dt <- function() dtplyr::lazy_dt(d)
show <- function(label, x) {
  cat("--", label, "\n")
  print(tryCatch(as.data.frame(collect(x)),
                 error = function(e) paste0("ERROR <", class(e)[1], ">: ",
                                            conditionMessage(e))))
}
cat("Expected: per-grain native dtplyr values, wm_v = 1.75 (a), 4 (b),",
    "and 2.2 for the Grand total under rollup(g).\n\n")

show("margins, .by = g",
     summarize_with_margins(dt(), across(v, list(\(x) weighted.mean(x, w)),
                                         .names = "wm_{.col}"), .by = g))
show("margins, .grouping = rollup(g)",
     summarize_with_margins(dt(), across(v, list(\(x) weighted.mean(x, w)),
                                         .names = "wm_{.col}"),
                            .grouping = rollup(g)))
show("margins, named entry and function() literal",
     summarize_with_margins(dt(), across(v, list(m = function(x) weighted.mean(x, w)),
                                         .names = "{.fn}_{.col}"), .by = g))
# Without `.names` the same list() form computes.
show("margins, same call without .names",
     summarize_with_margins(dt(), across(v, list(\(x) weighted.mean(x, w))),
                            .by = g))

# Native control on the same backend: native dtplyr per grain, bound in
# Grouping-plan order (rollup(g): {g} then {}).
show("native dtplyr, .by = g",
     summarise(dt(), across(v, list(\(x) weighted.mean(x, w)),
                            .names = "wm_{.col}"), .by = g))
show("native dtplyr per grain, {g} then {}",
     bind_rows(
       collect(summarise(dt(), across(v, list(\(x) weighted.mean(x, w)),
                                      .names = "wm_{.col}"), .by = g)),
       collect(summarise(dt(), across(v, list(\(x) weighted.mean(x, w)),
                                      .names = "wm_{.col}")))
     ))
# The form the package rewrites the call into fails natively as well.
show("native dtplyr, bare function literal (the rewritten form)",
     summarise(dt(), across(v, \(x) weighted.mean(x, w), .names = "wm_{.col}"),
               .by = g))
# The local data frame computes the call.
show("margins, local data frame, rollup(g)",
     summarize_with_margins(d, across(v, list(\(x) weighted.mean(x, w)),
                                      .names = "wm_{.col}"),
                            .grouping = rollup(g)))
