# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On dtplyr a one-argument first() or last() over something other than a
# column passes the #1969 check (#2118).
if (!all(nzchar(vapply(c("dtplyr"), function(p) system.file(package = p), "")))) { cat("dtplyr not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Lane r2dtkey, candidate 2.
#
# On a dtplyr step, reads_dtplyr_key() answers FALSE for any one-argument call
# named `first` or `last`, so such a summary is never wrapped in the
# one-value-per-group check. dplyr's first() and last() of a list return the
# list's first or last *element*, and of a matrix its first or last *row*, so
# `first(list(g))`, `last(list(g))` or `first(t(g))` return the group's key
# rows when the key is group-length, as it is in marginplyr's branch. The
# result has one row per input row of each multi-row group, with no condition.
# No caller binding of `first` is involved: it is dplyr's own.
#
# Native control on the same backend: dtplyr's own summarise() of the same
# call, `.by = g`, which returns one row per group. The caller wrote neither the
# key copy nor the regrouping that makes `g` group-length in marginplyr's branch.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))

d <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "x"), v = c(1, 2, 4))

outcome <- function(expr) {
  tryCatch(
    {
      r <- as.data.frame(collect(expr))
      sprintf("%d rows; g = %s; s = %s; sum(s) = %s", nrow(r),
              paste(r$g, collapse = ","), paste(r$s, collapse = ","), sum(r$s))
    },
    error = function(e) paste0("error <", class(e)[[1L]], ">: ",
                               conditionMessage(e))
  )
}

cat("Expected (#1969, ADR 0044 amendment): one row per group per grouping set,",
    "or marginplyr_key_read_cardinality_error. Never extra rows.\n")
cat("`first` here is dplyr's:", identical(first, dplyr::first), "\n\n")

reads <- rlang::exprs(
  `first(list(g))` = first(list(g)),
  `last(list(g))` = last(list(g)),
  `dplyr::first(list(g))` = dplyr::first(list(g)),
  `first(t(g))` = first(t(g))
)
for (label in names(reads)) {
  read <- reads[[label]]
  cat("== x =", label, "\n")
  cat("native dtplyr summarise(.by = g):          ",
      outcome(summarise(dtplyr::lazy_dt(d), s = sum(v), x = !!read, .by = g)),
      "\n")
  cat("summarize_with_margins(.by = g):           ",
      outcome(summarize_with_margins(dtplyr::lazy_dt(d), s = sum(v),
                                     x = !!read, .by = g)), "\n")
  cat("summarize_with_margins(.by = g, rollup(h)):",
      outcome(summarize_with_margins(dtplyr::lazy_dt(d), s = sum(v),
                                     x = !!read, .by = g,
                                     .grouping = rollup(h))), "\n")
  cat("native composition (copy key, .by copy):   ",
      outcome(dtplyr::lazy_dt(d) |> mutate(k = g) |>
                summarise(s = sum(v), x = !!read, .by = k) |>
                rename(g = k)), "\n\n")
}

cat("== the twin the check does see: list(g)[[1]]\n")
cat("summarize_with_margins:  ",
    outcome(summarize_with_margins(dtplyr::lazy_dt(d), s = sum(v),
                                   x = list(g)[[1]], .by = g)), "\n\n")

cat("== a top-level across() ~ lambda whose body is first(...)\n")
cat("native dtplyr:           ",
    outcome(summarise(dtplyr::lazy_dt(d), s = sum(v),
                      across(v, ~ first(list(paste0(g, max(.x)))),
                             .names = "x"), .by = g)), "\n")
cat("summarize_with_margins:  ",
    outcome(summarize_with_margins(dtplyr::lazy_dt(d), s = sum(v),
                                   across(v, ~ first(list(paste0(g, max(.x)))),
                                          .names = "x"), .by = g)), "\n\n")

cat("== the local data frame: dplyr refuses the same call (size 2, not 1)\n")
cat(tryCatch(
  {
    nrow(summarize_with_margins(d, s = sum(v), x = first(list(g)), .by = g))
  },
  error = function(e) paste0("error <", class(e)[[1L]], ">: ",
                             conditionMessage(e))
), "\n")
