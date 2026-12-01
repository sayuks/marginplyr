# Investigated SHA: 5df8ac66194af4274c83b4f4a96e9d769bd792d1
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# Reported and not counted for nest_with_margins(): a list-column dimension
# under `.margin_label = NULL` on a dtplyr step fails where native tidyr::nest()
# and group_by() on the step refuse the list column too. For
# nest_by_with_margins(), whose reference collects first, it is #1883.
if (!all(nzchar(vapply(c("dtplyr", "tidyr"), function(p) system.file(package = p), "")))) { cat("dtplyr, tidyr not installed; nothing run.\n"); quit(status = 0L) }
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages({library(dplyr); library(dtplyr)})
df <- data.frame(g = c("a", "b", "a"), v = 1:3)
df$L <- list(1, 2, 1)
try_rows <- function(label, expr) {
  cat(sprintf("%-46s", label), tryCatch(paste("ok,", nrow(as.data.frame(expr)), "rows"), error = function(cnd) {
    paste0("ERROR <", class(cnd)[[1L]], "> ", substr(gsub("\\s+", " ", conditionMessage(cnd)), 1L, 90L))
  }), "\n")
}
try_rows("local nest_with_margins()", nest_with_margins(df, .grouping = rollup(L), .margin_label = NULL))
try_rows("local nest_by_with_margins()", nest_by_with_margins(df, .grouping = rollup(L), .margin_label = NULL))
try_rows("dtplyr nest_with_margins()", collect(nest_with_margins(lazy_dt(df), .grouping = rollup(L), .margin_label = NULL)))
try_rows("dtplyr nest_by_with_margins()", nest_by_with_margins(lazy_dt(df), .grouping = rollup(L), .margin_label = NULL))
try_rows("dtplyr expand_with_margins()", collect(expand_with_margins(lazy_dt(df), .grouping = rollup(L), .margin_label = NULL)))
try_rows("native tidyr::nest() on the step, key L", collect(tidyr::nest(lazy_dt(df), data = -L)))
try_rows("native group_by(L) |> summarise() on the step", collect(summarise(group_by(lazy_dt(df), L), n = n())))
