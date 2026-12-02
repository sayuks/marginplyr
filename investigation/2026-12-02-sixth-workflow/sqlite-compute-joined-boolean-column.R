# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# SQLite compute() of a joined result with a true or false column fails
# although collect() returns the rows (#1893).
if (!all(nzchar(vapply(c("RSQLite", "dbplyr"), function(p) system.file(package = p), "")))) { cat("RSQLite, dbplyr not installed; nothing run.\n"); quit(status = 0L) }
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages({library(dplyr); library(dbplyr); library(DBI)})
cat("RSQLite", as.character(packageVersion("RSQLite")), "\n")
msg <- function(e) substr(gsub("\\s+", " ", conditionMessage(e)), 1, 150)
for (bool in c(TRUE, FALSE)) {
  vn <- if (bool) "true" else "tot"
  cat("\n== Margin column named", vn, "\n")
  for (verb in c("left_join", "inner_join", "right_join", "full_join", "semi_join", "anti_join")) {
    con <- dbConnect(RSQLite::SQLite(), ":memory:")
    dbWriteTable(con, "t", data.frame(g = c("a","a","b"), v = c(1.5, 2.5, 3.5)))
    dbWriteTable(con, "lk", data.frame(g = c("a","b"), w = c(10, 20)))
    res <- summarise_with_margins(tbl(con, "t"), !!vn := sum(v), .grouping = rollup(g))
    j <- get(verb)(res, tbl(con, "lk"), by = "g")
    rows <- nrow(collect(j))
    out <- tryCatch(compute(j, name = "o", temporary = FALSE), error = function(e) e)
    # native control: the composition a Margin summary is defined as, joined the same way, same connection
    nat <- union_all(summarise(group_by(tbl(con, "t"), g), !!vn := sum(v)),
                     summarise(tbl(con, "t"), g = "Total", !!vn := sum(v)))
    nj <- get(verb)(nat, tbl(con, "lk"), by = "g")
    nout <- tryCatch(compute(nj, name = "n", temporary = FALSE), error = function(e) e)
    cat(sprintf("%-10s collect=%d rows | marginplyr compute: %s | native compute: %s\n", verb, rows,
      if (inherits(out, "error")) paste("ERROR:", msg(out)) else paste("ok", nrow(collect(out)), "rows cols", paste(names(collect(out)), collapse = ",")),
      if (inherits(nout, "error")) paste("ERROR:", msg(nout)) else paste("ok cols", paste(names(collect(nout)), collapse = ","))))
    dbDisconnect(con)
  }
}

cat("\n== variant: Margin result has no Boolean-word column; the joined plain table does\n")
con <- dbConnect(RSQLite::SQLite(), ":memory:")
dbWriteTable(con, "t", data.frame(g = c("a","a","b"), v = c(1.5, 2.5, 3.5)))
dbWriteTable(con, "lkb", data.frame(g = c("a","b"), `TRUE` = c(10, 20), check.names = FALSE))
res <- summarise_with_margins(tbl(con, "t"), tot = sum(v), .grouping = rollup(g))
j <- left_join(res, tbl(con, "lkb"), by = "g")
cat("collect:", nrow(collect(j)), "rows, names", paste(names(collect(j)), collapse = ","), "\n")
out <- tryCatch(compute(j, name = "o", temporary = FALSE), error = function(e) e)
cat("marginplyr compute:", if (inherits(out, "error")) paste("ERROR:", msg(out)) else "ok", "\n")
nat <- left_join(union_all(summarise(group_by(tbl(con, "t"), g), tot = sum(v)), summarise(tbl(con, "t"), g = "Total", tot = sum(v))), tbl(con, "lkb"), by = "g")
nout <- tryCatch(compute(nat, name = "n", temporary = FALSE), error = function(e) e)
cat("native compute:", if (inherits(nout, "error")) paste("ERROR:", msg(nout)) else paste("ok, names", paste(names(collect(nout)), collapse = ",")), "\n")
