# Investigated SHA: f974495f5994b7154f42fca77bcd09ae75c16850
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A Grouping helper in an argument dbplyr requires to be a constant, such as
# the start of substr(), is refused on native grouping sets and computed on
# the portable adapter (#1978).
if (!all(nzchar(vapply(c("duckdb", "RSQLite"), function(p) system.file(package = p), "")))) { cat("duckdb, RSQLite not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
options(warn=-1); Sys.setenv(LANGUAGE="en"); suppressMessages(library(dplyr))
dat <- data.frame(a = c("x","x","y","y"), b = c("p","q","p","q"), v = c(1,2,3,4), s = c("hello","world","foo","bar"))
con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE)); td <- copy_to(con, dat, "d")
csq <- DBI::dbConnect(RSQLite::SQLite(), ":memory:"); ts <- copy_to(csq, dat, "d")
show <- function(label, f) { cat("---", label, "\n"); print(tryCatch(as.data.frame(f())$r, error = function(e) paste("ERR:", gsub("\\s+", " ", sub("\n.*", "", conditionMessage(if (!is.null(e$parent)) e$parent else e)))))) }
run <- function(.data, ...) function() summarize_with_margins(.data, tot = sum(v), r = substr(max(s), grouping_bit(a), 2L), .grouping = rollup(a, b), .margin_label = NULL, ...) |> collect()
show("local", run(dat)); show("duckdb native", run(td)); show("duckdb portable", run(td, .id = "sid", .duplicates = "keep")); show("sqlite", run(ts))
cat("--- control: native dbplyr, caller-written sql() fragment in the same position\n")
print(tryCatch(td |> summarise(r = substr(max(s), !!dbplyr::sql("1"), 2L)) |> collect() |> as.data.frame(), error = function(e) conditionMessage(e)))
cat("--- neighbours on DuckDB native vs portable\n")
for (e in list(quote(stringr::str_sub(max(s), grouping_bit(a), 2L)), quote(substring(max(s), grouping_bit(a), 2L)), quote(substr(max(s), 1L, grouping_id(a, b) + 1L)), quote(substr(max(s), grouping_bit(a) + 1L, 2L)))) {
  f <- function(...) function() summarize_with_margins(td, tot = sum(v), r = !!e, .grouping = rollup(a, b), .margin_label = NULL, ...) |> collect()
  show(paste("native  ", deparse(e)), f()); show(paste("portable", deparse(e)), f(.id = "sid", .duplicates = "keep"))
}
