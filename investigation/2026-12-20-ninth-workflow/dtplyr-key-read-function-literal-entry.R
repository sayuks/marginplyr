# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On dtplyr a function literal entry of across()'s list() reading a held key
# returns one row per input row (#2118).
if (!all(nzchar(vapply(c("dtplyr"), function(p) system.file(package = p), "")))) { cat("dtplyr not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Lane unionpath, candidate 1.
# On a dtplyr step, a held grouping key read inside a function literal
# (`function(x)` or `\(x)`) that is an entry of a `list()` given to across()'s
# `.fns` is not checked: the Margin verb returns one row per input row of each
# multi-row group, where the same lambda written with `~` is refused
# (marginplyr_key_read_cardinality_error) and native per-grain dtplyr returns
# one row per group.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))
Sys.setenv(LANGUAGE = "en")
d <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "x"), v = c(1, 2, 4))
dt <- function() dtplyr::lazy_dt(d)
show <- function(label, x) {
  cat("--", label, "\n")
  out <- tryCatch(as.data.frame(collect(x)),
                  error = function(e) paste0("ERROR <", class(e)[1], ">: ",
                                             conditionMessage(e)))
  print(out)
}

cat("Expected (ADR 0044 #1969 amendment): a refusal with",
    "marginplyr_key_read_cardinality_error, or one row per group (2 rows",
    "under .by = g, 5 under rollup(h)); never extra rows.\n\n")

# Observed: backslash lambda in list(), .by = g
show("margins, list(a = \\(x) paste0(max(x), g)), .by = g",
     summarize_with_margins(dt(), across(v, list(a = \(x) paste0(max(x), g))),
                            .by = g))
# Observed: function() literal in list()
show("margins, list(a = function(x) paste0(max(x), g)), .by = g",
     summarize_with_margins(dt(), across(v, list(a = function(x) paste0(max(x), g))),
                            .by = g))
# Observed: two grouping sets
show("margins, same with .grouping = rollup(h)",
     summarize_with_margins(dt(), across(v, list(a = \(x) paste0(max(x), g))),
                            .by = g, .grouping = rollup(h)))

# The same read written as a `~` lambda is refused (the package's own check).
show("margins, list(a = ~ paste0(max(.x), g)) (checked spelling)",
     summarize_with_margins(dt(), across(v, list(a = ~ paste0(max(.x), g))),
                            .by = g))

# Native control on the same backend: native dtplyr per grain, bound in
# Grouping-plan order (rollup(h) under .by = g: {g, h} then {g}).
show("native dtplyr, .by = g",
     summarise(dt(), across(v, list(a = \(x) paste0(max(x), g))), .by = g))
show("native dtplyr per grain, {g, h} then {g}",
     bind_rows(
       collect(summarise(dt(), across(v, list(a = \(x) paste0(max(x), g))),
                         .by = c(g, h))),
       collect(summarise(dt(), across(v, list(a = \(x) paste0(max(x), g))),
                         .by = g))
     ))
# The local data frame refuses the call (dplyr's size check).
show("margins, local data frame",
     summarize_with_margins(d, across(v, list(a = \(x) paste0(max(x), g))),
                            .by = g))
# The composition the package builds: each set's branch groups by a private
# copy of the key, so the caller's `g` is an ungrouped column there. Natively
# that composition also yields 3 rows; the caller wrote none of these steps,
# and #1969 decided the package refuses rather than returns them.
show("native dtplyr composition: mutate(k = g) |> summarise(.by = k) |> rename()",
     rename(summarise(mutate(dt(), k = g),
                      across(v, list(a = \(x) paste0(max(x), g))), .by = k),
            g_key = k))
