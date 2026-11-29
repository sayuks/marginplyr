# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# .duplicates = "drop" over grouping_sets() fails for a non-ASCII column name that
# carries no encoding mark (#1859). The names below are written as identifiers, so
# this file needs a UTF-8 session.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
cat(Sys.getlocale("LC_CTYPE"), "\n")
say <- function(label, expr) cat(sprintf("%-58s %s\n", label, tryCatch({ r <- expr; paste0(nrow(r), " rows, t = ", paste(r$t, collapse = ",")) }, error = function(e) paste0("ERROR <", class(e)[1], "> ", gsub("\\s+", " ", conditionMessage(e))))))
d <- data.frame(地域 = c("x", "x", "y"), 売上 = c(1, 2, 4))
cat("Encoding(names(d)):", Encoding(names(d)), "\n")
say("native group_by |> summarise", summarise(group_by(d, 地域), t = sum(売上)))
say("grouping_sets(地域, 地域), .duplicates = 'drop'", summarize_with_margins(d, t = sum(売上), .grouping = grouping_sets(地域, 地域), .duplicates = "drop"))
say("grouping_sets(地域, c()), 'drop' (no duplicate)", summarize_with_margins(d, t = sum(売上), .grouping = grouping_sets(地域, c()), .duplicates = "drop"))
say("grouping_sets(地域, 地域), 'keep'", summarize_with_margins(d, t = sum(売上), .grouping = grouping_sets(地域, 地域), .duplicates = "keep"))
say("rollup(地域), 'drop'", summarize_with_margins(d, t = sum(売上), .grouping = rollup(地域), .duplicates = "drop"))
say("tibble(地域 = ), grouping_sets(地域, 地域), 'drop'", summarize_with_margins(tibble(地域 = c("x", "x", "y"), 売上 = c(1, 2, 4)), t = sum(売上), .grouping = grouping_sets(地域, 地域), .duplicates = "drop"))
cat("Encoding(names(tibble)):", Encoding(names(tibble(地域 = 1))), "\n")
csv <- tempfile(fileext = ".csv"); writeLines(c("地域,売上", "x,1", "x,2", "y,4"), csv, useBytes = TRUE)
r <- read.csv(csv); cat("read.csv Encoding(names):", Encoding(names(r)), "\n")
say("read.csv(), grouping_sets(地域, 地域), 'drop'", summarize_with_margins(r, t = sum(売上), .grouping = grouping_sets(地域, 地域), .duplicates = "drop"))
say("inspect_grouping 'drop'", { inspect_grouping(d, .grouping = grouping_sets(地域, 地域), .duplicates = "drop"); data.frame(t = NA) })
cat("base sort(names(d), method = 'radix'):", tryCatch(paste(sort(names(d), method = "radix"), collapse = ","), error = function(e) paste("ERROR", conditionMessage(e))), "\n")
