# Investigated SHA: 5df8ac66194af4274c83b4f4a96e9d769bd792d1
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# SQLite compute() into a new persistent table whose creation rebinds a bare
# source name returns one or zero rows (#1876).
if (!all(nzchar(vapply(c("RSQLite", "DBI"), function(p) system.file(package = p), "")))) { cat("RSQLite, DBI not installed; nothing run.\n"); quit(status = 0L) }
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages({library(DBI); library(dplyr); library(dbplyr); library(RSQLite)})
# SQLite: the source table lives in an ATTACHed database and is named without a schema (it resolves to aux.t);
# the caller computes into a persistent table named `t`, which lands in `main` (bare name, or explicit main.t).
setup <- function() {
  con <- dbConnect(SQLite(), ":memory:")
  dbExecute(con, sprintf("ATTACH '%s' AS aux", tempfile(fileext = ".sqlite")))
  dbExecute(con, "CREATE TABLE aux.t (g TEXT, h TEXT, v REAL)")
  dbExecute(con, "INSERT INTO aux.t VALUES ('a','x',1.5),('a','y',2.5),('b','x',3.5),('b','y',4.5)")
  con
}
try_compute <- function(label, build, ...) {
  con <- setup(); on.exit(dbDisconnect(con), add = TRUE)
  res <- build(con)
  n_direct <- nrow(collect(res))
  out <- tryCatch(compute(res, ...), error = function(e) e)
  got <- if (inherits(out, "error")) paste("ERROR:", sub("\n.*", "", conditionMessage(out))) else paste(nrow(collect(out)), "rows")
  cat(sprintf("%-62s expected %d rows; compute() gives: %s\n", label, n_direct, got))
}
suppressWarnings({
  unq <- function(con) tbl(con, "t")                       # bare name, resolves to aux.t
  qual <- function(con) tbl(con, in_schema("aux", "t"))    # qualified: the one-variable control
  summ <- function(src) summarise_with_margins(src, v = sum(v), .grouping = rollup(g, h))
  expn <- function(src) expand_with_margins(src, .grouping = rollup(g), .id = "i")
  cat("== native control: lazy union_all of the three per-grain summaries (what the summary is defined as)\n")
  try_compute("native union_all, bare source, name = 't', persistent", function(con) {
    s <- unq(con)
    a <- s |> group_by(g, h) |> summarise(v = sum(v), .groups = "drop")
    b <- s |> group_by(g) |> summarise(v = sum(v)) |> mutate(h = "Total") |> select(g, h, v)
    c0 <- s |> summarise(v = sum(v)) |> mutate(g = "Total", h = "Total") |> select(g, h, v)
    union_all(union_all(a, b), c0) }, name = "t", temporary = FALSE)
  cat("== marginplyr\n")
  try_compute("summary, bare source,      name = 't',           persistent", function(con) summ(unq(con)), name = "t", temporary = FALSE)
  try_compute("summary, bare source,      name = Id(main, t),   persistent", function(con) summ(unq(con)), name = DBI::Id(schema = "main", table = "t"), temporary = FALSE)
  try_compute("summary, QUALIFIED source, name = 't',           persistent", function(con) summ(qual(con)), name = "t", temporary = FALSE)
  try_compute("summary, bare source,      name = 'r' (other name)", function(con) summ(unq(con)), name = "r", temporary = FALSE)
  try_compute("summary sorted, bare source, name = 't',         persistent", function(con) summarise_with_margins(unq(con), v = sum(v), .grouping = rollup(g, h), .sort = "last"), name = "t", temporary = FALSE)
  try_compute("expansion, bare source,    name = 't',           persistent", function(con) expn(unq(con)), name = "t", temporary = FALSE)
  try_compute("expansion, QUALIFIED source, name = 't',         persistent", function(con) expn(qual(con)), name = "t", temporary = FALSE)
  try_compute("summary, bare source,      name = 't',           TEMPORARY", function(con) summ(unq(con)), name = "t", temporary = TRUE)
})
