# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On the native adapter a Grouping helper as PostgreSQL round() digits,
# DuckDB str_pad() width or DuckDB grepl() pattern becomes NULL or text
# (#2120).
if (!all(nzchar(vapply(c("duckdb", "DBI"), function(p) system.file(package = p), "")))) { cat("duckdb, DBI not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))
# A Grouping helper written as an argument that
# dbplyr's translation evaluates in R rather than renders as SQL -- `round()`'s
# `digits` on PostgreSQL, `str_pad()`'s `width` and `grepl()`'s pattern (with
# ignore.case) on DuckDB -- becomes NA / NULL / text on the native GROUPING SETS
# adapter, with no refusal. The portable adapter (`.duplicates = "keep"` on
# PostgreSQL; `.duplicates = "keep"` with `.id` on DuckDB) and native dbplyr with
# the grain's constant return the flag-based value.
#
# Oracle: native dbplyr on the same connection, one summarise() per grain of
# rollup(g, h) -- {g,h}, {g}, {} -- with the helper replaced by that grain's
# constant (grouping_bit(h): 0, 1, 1; grouping_id(g, h): 0, 1, 3).
df <- data.frame(g = c("a", "a", "b", "b"), h = c("x", "y", "x", "y"),
                 v = c(1.26, 2.5, 4.75, 8.125), e = c("", "", "r", "r"))
grains <- list(list(by = c("g", "h"), bit = 0L, id = 0L),
               list(by = "g",         bit = 1L, id = 1L),
               list(by = character(), bit = 1L, id = 3L))
oracle <- function(tb, make, key) {
  out <- lapply(grains, function(gr) {
    r <- collect(summarise(tb, y = !!make(gr[[key]]), .by = all_of(gr$by))) |> distinct()
    for (c in setdiff(c("g", "h"), gr$by)) r[[c]] <- "Total"
    r[c("g", "h", "y")]
  })
  out <- bind_rows(out); out[order(out$g, out$h), ]
}
fmt <- function(y) paste(ifelse(is.na(y), "NA", if (is.character(y)) paste0("\"", y, "\"") else format(y, trim = TRUE)), collapse = ", ")
run <- function(label, tb, helper, key, make, portable) {
  cat("\n=====", label, "\n")
  exp <- oracle(tb, make, key)
  cat("  rows (g/h):", paste(paste(exp$g, exp$h, sep = "/"), collapse = ", "), "\n")
  cat("  expected (native dbplyr per grain, constant): y =", fmt(exp$y), "\n")
  for (arm in c("native", "portable")) {
    r <- withCallingHandlers(
      collect(if (arm == "native") summarize_with_margins(tb, n = sum(v), y = !!make(helper), .grouping = rollup(g, h))
              else if (!is.null(portable$.id)) summarize_with_margins(tb, n = sum(v), y = !!make(helper), .grouping = rollup(g, h), .id = portable$.id, .duplicates = "keep")
              else summarize_with_margins(tb, n = sum(v), y = !!make(helper), .grouping = rollup(g, h), .duplicates = portable$.duplicates)),
      warning = function(w) { if (!grepl("Missing values are always removed", conditionMessage(w))) cat("  [R warning]", conditionMessage(w), "\n"); invokeRestart("muffleWarning") })
    r <- as.data.frame(r)[c("g", "h", "y")]; r <- r[order(r$g, r$h), ]
    cat(sprintf("  observed, marginplyr %-8s adapter:           y = %s\n", arm, fmt(r$y)))
  }
}
con_duck <- DBI::dbConnect(duckdb::duckdb())
tb <- copy_to(con_duck, df, "t_c1", overwrite = TRUE)
cat("### DuckDB", as.character(utils::packageVersion("duckdb")), "\n")
run("DuckDB str_pad(max(e), grouping_id(g, h), side = 'right', pad = '*')", tb, quote(grouping_id(g, h)), "id",
    function(H) rlang::expr(str_pad(max(e), !!H, side = "right", pad = "*")), list(.id = "sid"))
run("DuckDB str_pad(max(e), grouping_bit(h)): width 1 pads the empty maximum to one space", tb, quote(grouping_bit(h)), "bit",
    function(H) rlang::expr(str_pad(max(e), !!H)), list(.id = "sid"))
df$e <- c("0", "0", "1", "1")
tb <- copy_to(con_duck, df, "t_c1b", overwrite = TRUE)
run("DuckDB grepl(grouping_bit(h), max(e), ignore.case = TRUE): the pattern becomes the text GROUPING(h)", tb, quote(grouping_bit(h)), "bit",
    function(H) rlang::expr(grepl(!!H, max(e), ignore.case = TRUE)), list(.id = "sid"))
DBI::dbDisconnect(con_duck)
if (nzchar(Sys.getenv("PGHOST"))) {
  con <- DBI::dbConnect(RPostgres::Postgres())
  tb <- copy_to(con, df, "t_c1", overwrite = TRUE)
  cat("\n### PostgreSQL", DBI::dbGetQuery(con, "SHOW server_version")[[1]], "\n")
  run("PostgreSQL round(sum(v), grouping_bit(h))", tb, quote(grouping_bit(h)), "bit",
      function(H) rlang::expr(round(sum(v), !!H)), list(.duplicates = "keep"))
  run("PostgreSQL round(sum(v), grouping_id(g, h))", tb, quote(grouping_id(g, h)), "id",
      function(H) rlang::expr(round(sum(v), !!H)), list(.duplicates = "keep"))
  DBI::dbDisconnect(con)
} else cat("\nPostgreSQL arm did not run (PGHOST unset)\n")
