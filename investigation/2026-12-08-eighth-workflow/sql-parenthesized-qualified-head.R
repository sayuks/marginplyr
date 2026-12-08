# Investigated SHA: f974495f5994b7154f42fca77bcd09ae75c16850
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On SQL the pair around a parenthesized qualified call head is dropped, so
# dbplyr translates a call it would evaluate in R (#1970).
if (!all(nzchar(vapply(c("duckdb", "RSQLite"), function(p) system.file(package = p), "")))) { cat("duckdb, RSQLite not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# A parenthesized qualified-name head on a lazy SQL input: native dbplyr
# evaluates `(base::as.integer)(2.7)` in R (a computed head), marginplyr drops
# the pair (ADR 0019 exception: qualified name) and dbplyr translates the call
# to SQL instead, so the database's own semantics give a different value.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))
args <- commandArgs(TRUE)
if (length(args) == 0L) {
  self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  for (mode in c("duckdb", "sqlite")) {
    cat("\n######## ", mode, "\n")
    out <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(self), mode), stdout = TRUE, stderr = TRUE)
    cat(grep("cpu_info|Missing values|na.rm = TRUE. to silence|displayed once", out, value = TRUE, invert = TRUE), sep = "\n")
  }
  quit(status = 0)
}
d0 <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
con <- switch(args[1],
  duckdb = DBI::dbConnect(duckdb::duckdb(shared_home = FALSE)),
  sqlite = DBI::dbConnect(RSQLite::SQLite(), ":memory:"))
DBI::dbWriteTable(con, "d", d0)
d <- tbl(con, "d")
cases <- list(
  as_integer = rlang::quo(sum(v, na.rm = TRUE) + (base::as.integer)(2.7)),
  round = rlang::quo(sum(v, na.rm = TRUE) + (base::round)(2.5)),
  max = rlang::quo(sum(v, na.rm = TRUE) + (base::max)(1, 2)),
  trunc = rlang::quo(sum(v, na.rm = TRUE) * (base::trunc)(-2.5)),
  # Controls: a parenthesized bare symbol head keeps its pair and matches native;
  # the unparenthesized qualified call is what marginplyr evaluates instead.
  control_bare_head = rlang::quo(sum(v, na.rm = TRUE) + (round)(2.5)),
  control_unparenthesized = rlang::quo(sum(v, na.rm = TRUE) + base::as.integer(2.7)),
  control_unparenthesized_round = rlang::quo(sum(v, na.rm = TRUE) + base::round(2.5))
)
for (nm in names(cases)) {
  q <- cases[[nm]]
  cat("\n== ", rlang::as_label(q), "\n")
  # Native control: dplyr::summarise() on the same table at each grain of rollup(g).
  native <- tryCatch({
    by_g <- collect(summarise(d, s = !!q, .by = g)) |> arrange(g)
    grand <- collect(summarise(d, s = !!q))
    c(by_g$s, grand$s)
  }, error = function(e) paste("ERROR:", conditionMessage(e)))
  cat("expected (native summarise at (g) then ()):", native, "\n")
  cat("hand (R arithmetic, local data):", local({
    f <- rlang::eval_tidy
    c(f(q, d0[d0$g == "a", ]), f(q, d0[d0$g == "b", ]), f(q, d0))
  }), "\n")
  for (adapter in c("default", "portable")) {
    extra <- if (adapter == "portable") list(.duplicates = "keep") else list()
    got <- tryCatch(
      collect(do.call(summarise_with_margins, c(list(d, s = q, .grouping = rollup(g), .sort = "last"), extra)))$s,
      error = function(e) paste("ERROR:", gsub("\n", " ", conditionMessage(e))))
    cat("observed summarise_with_margins [", adapter, "]:", got, "\n")
  }
  got_by <- tryCatch(collect(summarise_with_margins(d, s = !!q, .by = g)) |> arrange(g) |> pull(s),
                     error = function(e) paste("ERROR:", gsub("\n", " ", conditionMessage(e))))
  cat("observed summarise_with_margins [.by = g only]:", got_by, "\n")
}
DBI::dbDisconnect(con)
