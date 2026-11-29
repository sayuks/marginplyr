# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# An exact option name that reaches the dots is answered with the near-miss
# wording (#1852).
suppressMessages(pkgload::load_all(".", quiet = TRUE))
d <- tibble::tibble(a = c("x", "x", "y"), v = c(1, 2, 3))
say <- function(expr) tryCatch({ expr; "returned" }, error = function(e) paste(class(e)[[1L]], "|", gsub("\\s+", " ", conditionMessage(e))))
cat("In formals(summarize_with_margins):", ".sort" %in% names(formals(summarize_with_margins)), "\n\n")
cat("!!!list(.sort = \"last\"):\n ", say(summarize_with_margins(d, t = sum(v), .grouping = rollup(a), !!!list(.sort = "last"))), "\n")
cat("!!!list(.grouping = rollup(a)):\n ", say(summarize_with_margins(d, t = sum(v), !!!list(.grouping = rollup(a)))), "\n")
nm <- ".id"
cat("\"{nm}\" := with nm = \".id\":\n ", say(summarize_with_margins(d, t = sum(v), "{nm}" := "id", .grouping = rollup(a))), "\n")
cat("\nControls. A near miss:\n ", say(summarize_with_margins(d, t = sum(v), .sorts = "last", .grouping = rollup(a))), "\n")
cat("A removed option, exact:\n ", say(summarize_with_margins(d, t = sum(v), .groups = "drop", .grouping = rollup(a))), "\n")
cat("The options through rlang::inject(), which reaches the formals:\n ",
    say(rlang::inject(summarize_with_margins(d, t = sum(v), .grouping = rollup(a), !!!list(.sort = "last")))), "\n")
