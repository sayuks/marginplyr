# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On SQLite a summary over a set-operation or collapsed input with an
# unreferenced Boolean-word column fails (#1927).
if (!all(nzchar(vapply(c("RSQLite", "dbplyr"), function(p) system.file(package = p), "")))) { cat("RSQLite, dbplyr not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))
options(width = 160, dplyr.summarise.inform = FALSE)
con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
cat("SQLite", DBI::dbGetQuery(con, "SELECT sqlite_version() v")$v, "\n")
DBI::dbWriteTable(con, "t", data.frame(g = c("a", "a", "b"), h = c("x", "y", "x"), v = 1:3, `TRUE` = 4:6, check.names = FALSE))
tb <- tbl(con, "t")
try_ <- function(expr) tryCatch(expr, error = function(e) paste("ERROR:", gsub("\n", " | ", conditionMessage(e))))
inputs <- list(union_all = union_all(tb, tb), intersect = intersect(tb, tb), collapse = collapse(tb))
for (nm in names(inputs)) {
  inp <- inputs[[nm]]
  cat("\n=== input:", nm, "(unreferenced Boolean-word payload column `TRUE`) ===\n")
  cat("input collects:", nrow(collect(inp)), "rows\n")
  # native control, same input, same backend: the per-grain summarise the caller could write
  nat <- try_(collect(inp |> group_by(g, h) |> summarise(s = sum(v))))
  cat("native per-grain summarise (g,h):", if (is.character(nat)) nat else paste(nrow(nat), "rows, s =", paste(nat$s, collapse = ",")), "\n")
  # same input through the sibling verb
  ex <- try_(collect(expand_with_margins(inp, .grouping = rollup(g, h))))
  cat("expand_with_margins:", if (is.character(ex)) ex else paste(nrow(ex), "rows"), "\n")
  # the call that fails
  for (srt in c("none", "first")) {
    r <- try_(collect(summarise_with_margins(inp, s = sum(v), .grouping = rollup(g, h), .sort = srt)))
    cat("summarise_with_margins(.sort =", srt, "):", if (is.character(r)) r else paste(nrow(r), "rows"), "\n")
  }
  # dependency behaviour when the caller itself references the column over the same input
  cat("native, caller references TRUE:", try_(collect(inp |> group_by(g) |> summarise(s = sum(`TRUE`)))) |> (\(x) if (is.character(x)) x else "ok")(), "\n")
}
