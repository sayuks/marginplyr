# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# compute() of a sorted SQLite Margin result folds column names with tolower()
# where SQLite equates ASCII case only (#1856).
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
if (!requireNamespace("RSQLite", quietly = TRUE)) { cat("RSQLite is not installed; nothing run.\n"); quit(status = 0L) }
dotted <- function(x) gsub("I", intToUtf8(0x130), x, fixed = TRUE)  # LATIN CAPITAL LETTER I WITH DOT ABOVE
names3 <- dotted(c("ROWID", "OID", "_ROWID_"))
cat("tolower() of the three names:", paste(tolower(names3), collapse = ", "), "\n")
con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
d <- data.frame(g = c("a", "a", "b"), v = 1:3)
t <- copy_to(con, d, "d")
call <- rlang::expr(summarize_with_margins(t, !!names3[[1]] := sum(v, na.rm = TRUE), !!names3[[2]] := n(), !!names3[[3]] := max(v, na.rm = TRUE),
                                           .grouping = rollup(g), .sort = "last"))
r <- suppressWarnings(eval(call))
cat("collect():", nrow(collect(r)), "rows\n")
cat("compute():", tryCatch(paste(nrow(collect(compute(r))), "rows"), error = function(e) paste("ERROR", gsub("\\s+", " ", conditionMessage(e)))), "\n")
native <- copy_to(con, stats::setNames(data.frame(1, 2, 3), names3), "n3")
cat("Native control. A table with those three columns still has its rowid:",
    tryCatch(paste(DBI::dbGetQuery(con, "SELECT rowid FROM n3")[[1L]], collapse = ","), error = function(e) "no"), "\n")
DBI::dbDisconnect(con)
