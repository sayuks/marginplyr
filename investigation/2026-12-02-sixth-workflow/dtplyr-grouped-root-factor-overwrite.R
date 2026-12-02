# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On a grouped lazy_dt() root a column copied over an existing factor passes
# the metadata gate with stale levels (#1895).
if (!all(nzchar(vapply(c("dtplyr", "data.table", "tidyr"), function(p) system.file(package = p), "")))) { cat("dtplyr, data.table, tidyr not installed; nothing run.\n"); quit(status = 0L) }
# Grouped lazy_dt() root (a grouped data frame passed to lazy_dt()), then a
# mutate() that copies a character column over an existing factor column.
# data.table's grouped `:=` keeps the target's factor class and appends the new
# values as levels; the zero-row proxy has no rows, so it keeps the old levels.
# The Margin call is built without refusal and fails at collect() with the
# ADR 0012 "captured factor definition has changed" condition.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages({library(dplyr); library(dtplyr)})
cat("marginplyr", format(packageVersion("marginplyr")), "dtplyr", format(packageVersion("dtplyr")),
    "data.table", format(packageVersion("data.table")), "dplyr", format(packageVersion("dplyr")), "\n")
df <- data.frame(g = c("a", "b", "a"), x = c(1.5, 2.5, 3.5), s = c("u", "v", "u"),
  f = factor(c("p", "q", "p"), levels = c("q", "p")), stringsAsFactors = FALSE)
st <- ungroup(mutate(lazy_dt(group_by(df, g), "L"), f = s))
show_query(st)

cat("\n== native control: collect() of the step (works) ==\n")
loc <- collect(st)
print(loc); cat("levels(f):", levels(loc$f), "\n")
cat("trace only: zero-row proxy levels(f):",
    levels(marginplyr:::dtplyr_selection_proxy(st)$f), "\n")

show <- function(label, call_on) {
  cat("\n==", label, "==\n")
  lc <- tryCatch(call_on(loc), error = function(e) paste("ERROR:", conditionMessage(e)))
  built <- tryCatch(call_on(st), error = function(e) e)
  cat("expected (same call on the collected frame):\n"); print(lc)
  if (inherits(built, "error")) {
    cat("observed: refused at construction:", conditionMessage(built), "\n")
  } else {
    cat("observed: built without refusal; collect():\n")
    print(tryCatch(collect(built), error = function(e) paste0("ERROR [", paste(class(e), collapse = "/"), "]: ", conditionMessage(e))))
  }
}
show("expand_with_margins rollup(f)", function(d) expand_with_margins(d, .grouping = rollup(f)))
show("summarize_with_margins rollup(f)", function(d) summarize_with_margins(d, n = n(), .grouping = rollup(f)))
show("share_of_total", function(d) summarize_with_margins(d, s = sum(x), p = share_of_total(s), .grouping = rollup(f)))
show("nest_with_margins rollup(f)", function(d) nest_with_margins(d, .grouping = rollup(f)))
show("nest_by_with_margins rollup(f)", function(d) nest_by_with_margins(d, .grouping = rollup(f)))
show("expand rollup(g), f only carried", function(d) expand_with_margins(d, .grouping = rollup(g)))
show("summarize .by = f, rollup(g)", function(d) summarize_with_margins(d, n = n(), .by = f, .grouping = rollup(g)))
cat("\n== plain dplyr per grain on the collected frame ==\n")
print(count(loc, f)); print(count(loc))
cat("\n== a mutate() refused by the gate, for contrast ==\n")
print(tryCatch(summarize_with_margins(ungroup(mutate(lazy_dt(group_by(df, g)), f = factor(s))), n = n(), .grouping = rollup(f)),
  error = function(e) conditionMessage(e)))
cat("\n== the same grouped mutate spelled with group_by() or .by is refused at construction ==\n")
try_build <- function(step) tryCatch({ summarize_with_margins(step, n = n(), .grouping = rollup(f)); "built without refusal" },
  error = function(e) conditionMessage(e))
cat("group_by(lazy_dt(df), g) |> mutate(f = s):", try_build(ungroup(mutate(group_by(lazy_dt(df), g), f = s))), "\n")
cat("mutate(lazy_dt(df), f = s, .by = g):", try_build(mutate(lazy_dt(df), f = s, .by = g)), "\n")
cat("lazy_dt(group_by(df, g)) |> mutate(f = s):", try_build(st), "\n")
cat("ungrouped lazy_dt(df) |> mutate(f = s) (data.table plonks; f becomes character): ",
    class(collect(mutate(lazy_dt(df), f = s))$f), "\n")

cat("\n== same cause, other spellings (each: levels after collect() of the step; Margin call collected) ==\n")
df2 <- df
df2$f2 <- factor(c("m", "n", "m"), levels = c("n", "m"))
df2$o <- factor(c("p", "q", "p"), levels = c("q", "p"), ordered = TRUE)
variants <- list(
  "mutate(f = f2) factor over factor" = list(quote(mutate(lazy_dt(group_by(df2, g)), f = f2)), "f"),
  "mutate(o = s) character over ordered" = list(quote(mutate(lazy_dt(group_by(df2, g)), o = s)), "o"),
  "mutate(o = f) factor over ordered" = list(quote(mutate(lazy_dt(group_by(df2, g)), o = f)), "o"),
  "transmute(f = s, x)" = list(quote(transmute(lazy_dt(group_by(df2, g)), f = s, x)), "f")
)
for (nm in names(variants)) {
  v <- ungroup(eval(variants[[nm]][[1]])); col <- variants[[nm]][[2]]
  lv <- levels(collect(v)[[col]])
  res <- tryCatch({ collect(summarize_with_margins(v, n = n(), .grouping = rollup(!!rlang::sym(col)))); "collected" },
    error = function(e) conditionMessage(e))
  cat(sprintf("%s: native levels %s -> %s\n", nm, paste(lv, collapse = ","), gsub("\n", " ", res)))
}
cat("\n== explicit .margin_label = \"u\" (a level of the real f) ==\n")
cat("collected frame: ", tryCatch({summarize_with_margins(loc, n = n(), .grouping = rollup(f), .margin_label = "u"); "built"},
  error = function(e) gsub("\n", " ", conditionMessage(e))), "\n")
lab <- tryCatch(summarize_with_margins(st, n = n(), .grouping = rollup(f), .margin_label = "u"), error = function(e) e)
cat("dtplyr step at construction: ", if (inherits(lab, "error")) conditionMessage(lab) else "built without refusal", "\n")
if (!inherits(lab, "error")) cat("dtplyr step at collect(): ", tryCatch({collect(lab); "ok"}, error = function(e) gsub("\n", " ", conditionMessage(e))), "\n")
