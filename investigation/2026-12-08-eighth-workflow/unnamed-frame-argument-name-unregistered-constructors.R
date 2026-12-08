# Investigated SHA: f974495f5994b7154f42fca77bcd09ae75c16850
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# An unnamed rewritten argument of dplyr::tibble(), tibble::tibble_row(),
# tibble::lst() or cbind() is named after the staged expression (folded into
# #1972 for dplyr::tibble() and dplyr::data_frame(); the others rejected).
Sys.setenv(LANGUAGE = "en")
# an unnamed argument of a frame or list
# constructor the spelling registry does not recognize -- dplyr::tibble()
# (the same function as tibble::tibble()), tibble::tibble_row(),
# tibble::lst(), cbind() -- is named after marginplyr's rewrite of
# c_across()/if_any()/nested across()/grouping_bit(), not after the caller's
# spelling. #1972's decided repair names unnamed arguments of *recognized*
# constructors only (tibble_frame = tibble::{tibble, data_frame}, base
# data.frame), so these spellings stay wrong after it.
Sys.setenv(LANGUAGE = "en", DUCKPLYR_FALLBACK_COLLECT = "0")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))
df <- data.frame(g = c(1, 1, 1, 2, 2, 2), h = c("a", "a", "b", "b", "b", "a"),
                 v = c(1, 2, 3, 4, 5, 6), w = c(2, 1, 4, 3, 6, 7))
cat("identical(dplyr::tibble, tibble::tibble):", identical(dplyr::tibble, tibble::tibble), "\n\n")
try_names <- function(x) tryCatch(x, error = function(e) paste("ERROR:", conditionMessage(e)))
inner <- function(r, col) if (is.character(r)) r else names(r[[col]])

# Expected: native dplyr::summarise() at each grain, bound in plan order.
native <- function(data, ...) bind_rows(summarise(data, ..., .by = c(g, h)), summarise(data, ..., .by = g))

cases <- list(
  "dplyr::tibble(sum(c_across(c(v, w))))" = quote(dplyr::tibble(sum(c_across(c(v, w))))),
  "tibble::tibble_row(sum(c_across(c(v, w))))" = quote(tibble::tibble_row(sum(c_across(c(v, w))))),
  "tibble::tibble_row(any(if_any(c(v, w), ~ .x > 3)))" = quote(tibble::tibble_row(any(if_any(c(v, w), ~ .x > 3)))),
  "dplyr::tibble(ncol(across(v, sum)))" = quote(dplyr::tibble(ncol(across(v, sum)))),
  "cbind(data.frame(a = 1), sum(c_across(c(v, w))))" = quote(cbind(data.frame(a = 1), sum(c_across(c(v, w)))))
)
inputs <- list(data.frame = df, tibble = tibble::as_tibble(df),
               data.table = data.table::as.data.table(df),
               duckplyr = suppressMessages(duckplyr::as_duckdb_tibble(df)))
for (lbl in names(cases)) {
  e <- cases[[lbl]]
  cat("==", lbl, "\n")
  for (k in names(inputs)) {
    d <- inputs[[k]]
    n <- try_names(rlang::inject(native(d, !!e)))
    m <- try_names(rlang::inject(summarize_with_margins(d, !!e, .by = g, .grouping = rollup(h), .margin_label = NULL)))
    cat(sprintf("  %-10s expected names: %s\n", k, paste0("'", setdiff(names(n), c("g", "h")), "'", collapse = " ")))
    cat(sprintf("  %-10s observed names: %s\n", k, if (is.character(m)) m else paste0("'", setdiff(names(m), c("g", "h")), "'", collapse = " ")))
    if (!is.character(m) && !is.character(n)) {
      cat(sprintf("  %-10s values equal by position: %s\n", k,
                  isTRUE(all.equal(unname(as.list(as.data.frame(m)[-(1:2)])), unname(as.list(as.data.frame(n)[-(1:2)]))))))
    }
  }
}

cat("\n== Named outer summary (packed): inner names\n")
cat("  expected:", names(native(df, x = dplyr::tibble(sum(c_across(c(v, w)))))$x), "\n")
cat("  observed:", names(summarize_with_margins(df, x = dplyr::tibble(sum(c_across(c(v, w)))), .by = g, .grouping = rollup(h))$x), "\n")

cat("\n== tibble::lst(): list element names (list-valued summary, not a frame)\n")
nl <- native(df, x = tibble::lst(sum(c_across(c(v, w)))))
ml <- summarize_with_margins(df, x = tibble::lst(sum(c_across(c(v, w)))), .by = g, .grouping = rollup(h))
cat("  expected:", unique(names(nl$x)), "\n")
cat("  observed:", unique(names(ml$x)), "\n")

cat("\n== A later summary reading the column by dplyr's name\n")
cat("  expected:\n"); print(try_names(as.data.frame(native(df, dplyr::tibble(sum(c_across(c(v, w)))), twice = `sum(c_across(c(v, w)))` * 2))))
cat("  observed:\n"); print(try_names(as.data.frame(summarize_with_margins(df, dplyr::tibble(sum(c_across(c(v, w)))), twice = `sum(c_across(c(v, w)))` * 2, .by = g, .grouping = rollup(h)))))

cat("\n== Two such arguments: native gives two columns\n")
cat("  expected:", names(native(df, tibble::tibble_row(sum(c_across(v)), sum(c_across(w))))), "\n")
cat("  observed:", try_names(paste(names(summarize_with_margins(df, tibble::tibble_row(sum(c_across(v)), sum(c_across(w))), .by = g, .grouping = rollup(h))), collapse = " ")), "\n")

cat("\n== Grouping helper (native control: the helper replaced by the branch constant it stands for)\n")
  cat("  expected (native at one grain with grouping_bit shadowed by a constant), names:", local({ grouping_bit <- function(...) 0L; names(summarise(df, dplyr::tibble(grouping_bit(h)), .by = c(g, h))) }), "\n")
cat("  observed:", try_names(paste(names(summarize_with_margins(df, dplyr::tibble(grouping_bit(h)), .by = g, .grouping = rollup(h))), collapse = " | ")), "\n")
cat("  observed, one grouping set:", try_names(paste(names(summarize_with_margins(df, dplyr::tibble(grouping_bit(h)), .by = g, .grouping = grouping_set(h))), collapse = " | ")), "\n")

cat("\n== Controls: the same spelled tibble::tibble() (#1972, recognized) and an unrewritten argument\n")
cat("  tibble::tibble observed:", names(summarize_with_margins(df, tibble::tibble(sum(c_across(c(v, w)))), .by = g, .grouping = rollup(h))), "\n")
cat("  dplyr::tibble(sum(v)) observed:", names(summarize_with_margins(df, dplyr::tibble(sum(v)), .by = g, .grouping = rollup(h))), "\n")
cat("  registry (trace only): kind of dplyr::tibble():", format(marginplyr:::data_frame_valued_summary_kind(quote(dplyr::tibble(x)))),
    "| tibble::tibble():", format(marginplyr:::data_frame_valued_summary_kind(quote(tibble::tibble(x)))), "\n")
