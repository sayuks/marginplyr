# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# An Arrow input arranged on a key Arrow cannot sort fails in the Margin verb
# where native summarise() drops the order (#2109).
if (!all(nzchar(vapply(c("arrow"), function(p) system.file(package = p), "")))) { cat("arrow not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# A summary of an Arrow query that already holds
# arrange() on a column Arrow cannot sort (a factor, held as a dictionary) is
# refused at collect() with Arrow's raw error. A native summarise() of the same
# query ignores the arrange and returns.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages({library(dplyr); library(arrow)})
d <- data.frame(f = factor(c("b", "a", "b", "c")), g = c("p", "q", "p", "q"), v = 1:4)
dir <- tempfile("ds"); dir.create(dir); write_parquet(d, file.path(dir, "a.parquet"))
try_rows <- function(expr) tryCatch(paste("returned", nrow(expr), "rows"),
  error = function(e) paste("ERROR:", substr(gsub("\n", " ", conditionMessage(e)), 1, 90)))
cat("expected, plain dplyr on the collected data: per g sums =",
    paste(with(d, tapply(v, g, sum)), collapse = ","), "; total =", sum(d$v), "\n")
for (src in c("Table", "Dataset")) {
  q <- (if (src == "Table") arrow_table(d) else open_dataset(dir)) |> arrange(f)
  cat("\n--", src, "query holding arrange(f)\n")
  cat("native  q |> group_by(g) |> summarise():          ", try_rows(collect(q |> group_by(g) |> summarise(s = sum(v)))), "\n")
  cat("native  q |> summarise():                         ", try_rows(collect(q |> summarise(s = sum(v)))), "\n")
  cat("native  q |> collapse() |> group_by(g) |> summarise():", try_rows(collect(q |> collapse() |> group_by(g) |> summarise(s = sum(v)))), "\n")
  cat("marginplyr summarize_with_margins(q, rollup(g)):  ", try_rows(collect(summarize_with_margins(q, s = sum(v), .grouping = rollup(g)))), "\n")
  cat("marginplyr summarize_with_margins(q, .by = g):    ", try_rows(collect(summarize_with_margins(q, s = sum(v), .by = g))), "\n")
}
