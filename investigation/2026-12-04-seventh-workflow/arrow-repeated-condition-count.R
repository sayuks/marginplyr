# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On Arrow the Repeated-condition line counts occurrences, not grouping
# sets (#1919).
if (!all(nzchar(vapply(c("arrow"), function(p) system.file(package = p), "")))) { cat("arrow not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Candidate 3: on an Arrow input, a Repeated condition's count line says more
# "further grouping sets raised this warning" than the plan has grouping sets,
# because every occurrence is counted, including several within one branch.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(dplyr); library(arrow, warn.conflicts = FALSE)})

capture <- function(expr) {
  ws <- character()
  r <- withCallingHandlers(tryCatch(expr, error = identity),
    warning = function(w) { ws <<- c(ws, conditionMessage(w)); invokeRestart("muffleWarning") })
  list(result = r, warnings = ws)
}
count_lines <- function(ws) {
  m <- regmatches(ws, regexpr("[0-9]+ further grouping sets? raised this warning", ws))
  if (length(m)) paste(m, collapse = " / ") else "(no count line)"
}
report <- function(label, data, spec, ...) {
  n_sets <- nrow(suppressWarnings(inspect_grouping(data, .grouping = !!spec)))
  out <- capture(summarize_with_margins(data, ..., .grouping = !!spec))
  cat(sprintf("%-34s sets=%d  expected count line <= '%d further' | observed %d warning(s), count: %s\n",
              label, n_sets, n_sets - 1L, length(out$warnings), count_lines(out$warnings)))
}

df <- data.frame(k = c("a", "a", "b"), h = c("p", "q", "q"), v = c(1, 2, 3), w = c(4, 5, 6))
tab <- arrow_table(df)
f <- function() { warning("caller warning"); 2 }   # a caller function; Arrow evaluates f() while building the query

cat("Shape A: two summaries calling a caller function that warns\n")
report("Arrow Table, rollup(k)", tab, quote(rollup(k)), a = sum(v) * f(), b = sum(w) * f())
report("Arrow Table, cube(k, h)", tab, quote(cube(k, h)), a = sum(v) * f(), b = sum(w) * f())
report("local data.frame, rollup(k) [ctrl]", df, quote(rollup(k)), a = sum(v) * f(), b = sum(w) * f())
cat("native control: Arrow's own summarise per grain of rollup(k) raises",
    length(capture(summarise(tab, a = sum(v) * f(), b = sum(w) * f(), .by = k))$warnings), "+",
    length(capture(summarise(tab, a = sum(v) * f(), b = sum(w) * f()))$warnings),
    "warnings over 2 grouping sets\n\n")

cat("Shape B: Arrow's own warning for a dictionary column whose values are integers\n")
g <- DictionaryArray$create(c(0L, 0L, 1L), Array$create(c(10L, 20L)))
dtab <- Table$create(g = g, h = Array$create(c("x", "y", "y")), v = Array$create(c(1, 2, 3)))
report("dictionary<int32>, rollup(g)", dtab, quote(rollup(g)), tot = sum(v), .margin_label = NULL)
report("dictionary<int32>, cube(g, h)", dtab, quote(cube(g, h)), tot = sum(v), .margin_label = NULL)
