# Investigated SHA: f974495f5994b7154f42fca77bcd09ae75c16850
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On Arrow a held grouping key read through .data[[ ]] outside an aggregate
# is NA, and the bare name is refused (#1969).
if (!all(nzchar(vapply(c("arrow"), function(p) system.file(package = p), "")))) { cat("arrow not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
# Arrow: a summary reading a held grouping key outside an aggregate.
# `.data[["k"]]` returns NA silently; a bare `k` is refused as "Arrow cannot
# evaluate this summary". Native Arrow summarise() with the same `.by`
# computes both. marginplyr groups each Arrow branch by a private copy of the
# key (`..marginplyr_key_1`), so the caller's read names an ungrouped column.
suppressMessages(library(dplyr))
options(warn = 1)
df <- data.frame(k = c(1L, 2L, 1L, 2L, 3L), g = c("a", "b", "a", "b", "b"),
                 v = c(1L, 2L, 4L, 8L, 16L))
dir <- tempfile("ds"); dir.create(dir)
arrow::write_parquet(df, file.path(dir, "part.parquet"))
inputs <- list(
  Table = function() arrow::arrow_table(df),
  RecordBatch = function() arrow::record_batch(df),
  query = function() filter(arrow::arrow_table(df), v > 0L),
  Dataset = function() arrow::open_dataset(dir)
)
show <- function(x) {
  out <- tryCatch(as.data.frame(arrange(collect(x), k)),
                  error = function(e) paste("ERROR:", gsub("\\s+", " ", conditionMessage(e))))
  if (is.data.frame(out)) print(out, row.names = FALSE) else cat(substr(out, 1, 220), "\n")
}
cat("Expected (independent): per k, s = sum(v) and x = k - 1L, i.e.\n")
print(data.frame(k = 1:3, s = c(5L, 10L, 16L), x = 0:2), row.names = FALSE)
for (shape in names(inputs)) {
  cat("\n======", shape, "======\n")
  cat("-- native control: summarise(.by = k, s = sum(v), x = .data[['k']] - 1L)\n")
  show(summarise(inputs[[shape]](), .by = k, s = sum(v), x = .data[["k"]] - 1L))
  cat("-- marginplyr: summarize_with_margins(.by = k, s = sum(v), x = .data[['k']] - 1L)\n")
  show(summarize_with_margins(inputs[[shape]](), s = sum(v), x = .data[["k"]] - 1L, .by = k))
  cat("-- native control: summarise(.by = k, s = sum(v), x = k - 1L)\n")
  show(summarise(inputs[[shape]](), .by = k, s = sum(v), x = k - 1L))
  cat("-- marginplyr: summarize_with_margins(.by = k, s = sum(v), x = k - 1L)\n")
  show(summarize_with_margins(inputs[[shape]](), s = sum(v), x = k - 1L, .by = k))
}
cat("\n====== Table, fixed key beside a rollup(g) ======\n")
cat("-- native control at grain (k, g) and (k):\n")
show(summarise(arrow::arrow_table(df), .by = c(k, g), s = sum(v), x = .data[["k"]] - 1L))
show(summarise(arrow::arrow_table(df), .by = k, s = sum(v), x = .data[["k"]] - 1L))
cat("-- marginplyr:\n")
show(summarize_with_margins(arrow::arrow_table(df), s = sum(v), x = .data[["k"]] - 1L,
                            .by = k, .grouping = rollup(g)))
cat("\n====== Table, k as a Margin dimension: rollup(k, g), .margin_label = NULL ======\n")
cat("-- native control at grain (k, g) and (k): x = k - 1L as above; marginplyr:\n")
show(summarize_with_margins(arrow::arrow_table(df), s = sum(v), x = .data[["k"]] - 1L,
                            .grouping = rollup(k, g), .margin_label = NULL, .id = "sid"))
cat("\n====== composition marginplyr writes (caller wrote none of it) ======\n")
cat("-- mutate(kc = k) |> summarise(.by = kc, x = .data[['k']] - 1L)  (kc stands for ..marginplyr_key_1)\n")
show(rename(summarise(mutate(arrow::arrow_table(df), kc = k), .by = kc, s = sum(v),
                      x = .data[["k"]] - 1L), k = kc))
cat("-- Arrow's own .data[[<non-grouping column>]] in summarise():\n")
show(summarise(arrow::arrow_table(df), .by = k, x = .data[["v"]]))
cat("\n-- on the local frame (dplyr hands the group's rows; refuses), for reference:\n")
show(summarize_with_margins(df, s = sum(v), x = .data[["k"]] - 1L, .by = k))
