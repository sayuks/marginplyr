# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# Rejected candidate: #1832's Decision names the unnamed top-level across() string
# form as not repaired.
# An unnamed top-level across() selecting an earlier share by a string gets
# tidyselect's raw error; the named form and pick() get the Package refusal (#1832).
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
run <- function(d, text) {
  call <- parse(text = sprintf("summarize_with_margins(d, s = sum(v), sh = share_of_total(s), %s, .grouping = rollup(g))", text))[[1]]
  tryCatch({ eval(call); "returned" }, marginplyr_error = function(e) paste("Package condition:", substr(gsub("\\s+", " ", conditionMessage(e)), 1, 72)),
           error = function(e) paste0("<", class(e)[1], "> ", substr(gsub("\\s+", " ", conditionMessage(e)), 1, 120)))
}
cat("Expected for every row (#1832): the earlier-share Package condition.\n")
for (with_col in c(FALSE, TRUE)) {
  d <- tibble(g = c("a", "a", "b"), v = c(1, 2, 4)); if (with_col) d$sh <- c(100, 200, 300)
  cat("input holds a column sh:", with_col, "\n")
  for (t in c('across("sh", sum)', 'across(all_of("sh"), sum)', 'across(c("sh"), sum, .names = "z_{.col}")', 'z = sum(across("sh", sum))', 'pick("sh")', 'pick(all_of("sh"))', 'across(sh, sum, .names = "z_{.col}")'))
    cat(sprintf("  %-44s %s\n", t, run(d, t)))
}
d <- tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
cat("Native control, the share an ordinary earlier summary: columns",
    paste(names(summarise(group_by(d, g), s = sum(v), sh = s / 7, across("sh", sum, .names = "z_{.col}"))), collapse = ","), "\n")
