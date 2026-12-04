# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On Arrow a dimension named .data ahead of another fails in the package's
# own label fill (#1916).
if (!all(nzchar(vapply(c("arrow"), function(p) system.file(package = p), "")))) { cat("arrow not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Candidate 4: on an Arrow input, a Margin dimension named `.data` ahead of another
# dimension under a typed-missing label (NULL or NA_character_) fails with Arrow's
# bare "cannot add bindings to a locked environment" from marginplyr's own fill mutate.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(dplyr); library(arrow, warn.conflicts = FALSE)})
Sys.setenv(LANGUAGE = "en")
show <- function(label, expr) {
  r <- tryCatch(suppressWarnings(collect(expr)), error = identity)
  cat(sprintf("%-58s -> %s\n", label, if (inherits(r, "error"))
    paste0("ERROR <", paste(class(r), collapse = ","), ">: ", strsplit(conditionMessage(r), "\n")[[1]][1])
    else paste("rows", nrow(r))))
  invisible(r)
}
df <- data.frame(.data = c("x", "y"), b = c("y", "z"), v = 1:2)
tab <- arrow_table(df)
first <- rollup(all_of(c(".data", "b"))); second <- rollup(all_of(c("b", ".data")))

cat("Expected: a lazy result equal to the collected-first call (or, at worst, the package-facing refusal of #783)\n\n")
for (lab in list(NULL, NA_character_)) {
  ln <- if (is.null(lab)) "NULL" else "NA_character_"
  show(paste("Arrow summary, .data first, label", ln), summarize_with_margins(tab, n = n(), .grouping = first, .margin_label = lab))
  show(paste("Arrow expand,  .data first, label", ln), expand_with_margins(tab, .grouping = first, .margin_label = lab))
  show(paste("Arrow summary, b first (control), label", ln), summarize_with_margins(tab, n = n(), .grouping = second, .margin_label = lab))
  show(paste("local data.frame, .data first (oracle), label", ln), summarize_with_margins(df, n = n(), .grouping = first, .margin_label = lab))
}
ok <- summarize_with_margins(df, n = n(), .grouping = first, .margin_label = NULL)
print(as.data.frame(ok))

cat("\nNative control on the same Table: the fill a Grand total branch needs, `.data` then `b`\n")
show("mutate(tab, !!!list(.data = NA_character_, b = NA_character_))", mutate(tab, !!!list(.data = NA_character_, b = NA_character_)))
show("mutate(tab, !!!list(b = NA_character_, .data = NA_character_))", mutate(tab, !!!list(b = NA_character_, .data = NA_character_)))
show("per-grain native: summarise(tab, n = n()) (Grand total)", summarise(tab, n = n()))
