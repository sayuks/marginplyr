# Investigated SHA: 5df8ac66194af4274c83b4f4a96e9d769bd792d1
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On dtplyr the nesting verbs refuse a raw or complex column once there are two
# grouping sets (#1879). The finder's key and dimension arms are kept; #1879
# files the payload column.
if (!all(nzchar(vapply(c("dtplyr", "tidyr"), function(p) system.file(package = p), "")))) { cat("dtplyr, tidyr not installed; nothing run.\n"); quit(status = 0L) }
# A complex or raw payload column makes both nesting verbs fail
# on a dtplyr step, although native tidyr::nest() on the same step (and
# collect() + dplyr::nest_by(), the nest_by reference) nests it.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(dplyr); library(tidyr)})
cat("marginplyr", format(utils::packageVersion("marginplyr")), "dtplyr", format(packageVersion("dtplyr")),
    "data.table", format(packageVersion("data.table")), "tidyr", format(packageVersion("tidyr")), "\n")
show_err <- function(expr) tryCatch({ force(expr); "no error" }, error = function(e)
  paste0("ERROR <", paste(class(e), collapse = "/"), ">: ", conditionMessage(e)))

for (kind in c("complex", "raw")) {
  df <- tibble::tibble(
    g = c("a", "b", "a"),
    z = if (kind == "complex") complex(real = 1:3, imaginary = 3:1) else as.raw(1:3)
  )
  cat("\n=====", kind, "payload column `z`\n")
  cat("Expected (row-copy oracle, set g / grand total): cell z for g == 'a' =",
      format(df$z[df$g == "a"]), "; grand-total cell z =", format(df$z), "\n")

  cat("\n-- local tibble, nest_with_margins(rollup(g)):\n")
  loc <- nest_with_margins(df, .grouping = rollup(g), .sort = "last")
  print(lapply(loc$data, function(d) d$z))

  cat("-- dtplyr, nest_with_margins(rollup(g)) then collect():\n")
  cat("  ", show_err(collect(nest_with_margins(dtplyr::lazy_dt(df), .grouping = rollup(g)))), "\n")
  cat("-- dtplyr, nest_by_with_margins(rollup(g)):\n")
  cat("  ", show_err(nest_by_with_margins(dtplyr::lazy_dt(df), .grouping = rollup(g))), "\n")
  cat("-- dtplyr, nest_with_margins(.by = g) (one grouping set, no margin):\n")
  cat("  ", show_err(collect(nest_with_margins(dtplyr::lazy_dt(df), .by = g))), "\n")

  cat("\nNative controls on the same dtplyr backend:\n")
  n1 <- collect(tidyr::nest(dtplyr::lazy_dt(df), data = -g))
  cat("  tidyr::nest(lazy_dt(df), data = -g):  cells z =",
      paste(vapply(n1$data, function(d) paste(format(d$z), collapse = ","), ""), collapse = " | "), "\n")
  n0 <- collect(tidyr::nest(dtplyr::lazy_dt(df), data = everything()))
  cat("  tidyr::nest(lazy_dt(df), data = everything()) (grand-total grain): cell z =",
      paste(format(n0$data[[1]]$z), collapse = ","), "\n")
  n2 <- dplyr::nest_by(collect(dtplyr::lazy_dt(df)), g)
  cat("  nest_by(collect(lazy_dt(df)), g) (ADR 0044's nest_by reference): cells z =",
      paste(vapply(n2$data, function(d) paste(format(d$z), collapse = ","), ""), collapse = " | "), "\n")
  cat("  native union_all(lazy_dt, lazy_dt) (a step the caller did not write):",
      show_err(collect(union_all(dtplyr::lazy_dt(df), dtplyr::lazy_dt(df)))), "\n")
  # The full reference composition (ADR 0042/0044): native nest per grouping
  # set on the same dtplyr step, the margin label assigned to the outer key,
  # partial results combined with native union_all().
  ldt <- dtplyr::lazy_dt(df)
  s1 <- tidyr::nest(ldt, data = -g)
  s2 <- select(mutate(tidyr::nest(ldt, data = everything()), g = "Total"), g, data)
  ref <- tryCatch({
    out <- collect(union_all(s1, s2))
    paste("OK: g =", paste(out$g, collapse = ","), "; cells z =",
          paste(vapply(out$data, function(d) paste(format(d$z), collapse = ","), ""), collapse = " | "))
  }, error = function(e) paste("ERROR:", conditionMessage(e)))
  cat("  native per-set nest + label + union_all on dtplyr:", ref, "\n")
}
