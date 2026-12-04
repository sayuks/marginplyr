# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On Arrow the observed Margin-label check fails with a FieldRef error when
# a dimension named .data comes before another (#1915).
if (!all(nzchar(vapply(c("arrow"), function(p) system.file(package = p), "")))) { cat("arrow not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Candidate 5: on an Arrow input, `.check_margin_label = TRUE` with a Margin dimension
# named `.data` ahead of another fails with Arrow's FieldRef error from marginplyr's
# own collision-check summary.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(dplyr); library(arrow, warn.conflicts = FALSE)})
show <- function(label, expr) {
  r <- tryCatch(suppressWarnings(expr), error = identity)
  cat(sprintf("%-62s -> %s\n", label, if (inherits(r, "error"))
    paste0("ERROR <", paste(class(r), collapse = ","), ">: ", gsub("\n", " ", substr(conditionMessage(r), 1, 170)))
    else class(r)[1]))
  invisible(r)
}
df <- data.frame(.data = c("x", "y"), b = c("y", "z"), v = 1:2)
tab <- arrow_table(df)
first <- rollup(all_of(c(".data", "b"))); second <- rollup(all_of(c("b", ".data")))

cat("Expected: the check runs (no value equals \"Total\") and the call proceeds as with .check_margin_label = FALSE\n",
    "(for this order that is #783's Margin-label refusal); a colliding value gives the collision refusal.\n\n")
show("Arrow, .data first, check = TRUE", summarize_with_margins(tab, n = n(), .grouping = first, .check_margin_label = TRUE))
show("Arrow, .data first, check = FALSE (control)", summarize_with_margins(tab, n = n(), .grouping = first))
show("Arrow, b first, check = TRUE (control)", summarize_with_margins(tab, n = n(), .grouping = second, .check_margin_label = TRUE))
show("Arrow, grouping_sets(.data, b), check = TRUE", summarize_with_margins(tab, n = n(), .grouping = grouping_sets(all_of(".data"), b), .check_margin_label = TRUE))
show("Arrow expand, .data first, check = TRUE", expand_with_margins(tab, .grouping = first, .check_margin_label = TRUE))
tab2 <- arrow_table(data.frame(.data = c("x", "y"), b = c("Total", "z"), v = 1:2))
show("Arrow, b holds \"Total\", check = TRUE (expect collision refusal)", summarize_with_margins(tab2, n = n(), .grouping = first, .check_margin_label = TRUE))
show("local data.frame, b holds \"Total\" (oracle)", summarize_with_margins(collect(tab2), n = n(), .grouping = first))

cat("\nNative control on the same Table, the check-shaped summary in each order:\n")
chk <- list(.data = quote(sum(dplyr::if_else(as.character(.data[[".data"]]) == "Total", 1L, 0L, missing = 0L), na.rm = TRUE)),
            b = quote(sum(dplyr::if_else(as.character(.data[["b"]]) == "Total", 1L, 0L, missing = 0L), na.rm = TRUE)))
s <- select(tab, all_of(c(".data", "b")))
show("summarise(s, !!!chk)  [.data first]", collect(summarise(s, !!!chk)))
show("summarise(s, !!!rev(chk))  [b first]", collect(summarise(s, !!!rev(chk))))
