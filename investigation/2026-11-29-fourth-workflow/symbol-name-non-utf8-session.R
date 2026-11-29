# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# In a session that cannot represent a column's name, a symbol's text is an
# escape and is compared with the UTF-8 column names (#1855). The script runs
# itself again under LC_ALL=C and under en_US.UTF-8.
if (!length(commandArgs(TRUE))) {
  self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  for (locale in c("en_US.UTF-8", "C")) {
    cat("=====", locale, "=====\n")
    writeLines(system2(file.path(R.home("bin"), "Rscript"), c(shQuote(self), "child"),
                       env = c(paste0("LC_ALL=", locale), "LANGUAGE=en"), stdout = TRUE, stderr = FALSE))
  }
  quit(status = 0L)
}
suppressMessages(pkgload::load_all(".", quiet = TRUE))
nm <- intToUtf8(c(0x5730, 0x57df))  # marked UTF-8, as a name read from a file is
d <- tibble::tibble(x = c("a", "a", "b"), v = 1:3)
names(d)[1] <- nm
ascii <- function(x) iconv(enc2utf8(x), "UTF-8", "ASCII", sub = "Unicode")
show <- function(label, expr) {
  cat(sprintf("%-38s %s\n", label, suppressWarnings(tryCatch(paste(expr, collapse = " "), error = function(e) {
    paste0("ERROR <", class(e)[[1L]], "> ", substr(ascii(gsub("\\s+", " ", conditionMessage(e))), 1, 100))
  }))))
}
symbol <- suppressWarnings(as.symbol(nm))
cat("as.character(symbol) is the name:", identical(as.character(symbol), nm),
    "| rlang::as_string(symbol) is:", identical(rlang::as_string(symbol), nm), "\n")
show("native summarise(.by = all_of(nm))", dplyr::summarise(d, n = sum(v), .by = dplyr::all_of(nm))$n)
show("native summarise(.by = !!sym(nm))", dplyr::summarise(d, n = sum(v), .by = !!rlang::sym(nm))$n)
show("Margin summary, no helper", summarize_with_margins(d, n = sum(v), .grouping = rollup(dplyr::all_of(nm)))$n)
show("bare grouping_id()", summarize_with_margins(d, n = sum(v), gi = grouping_id(), .grouping = rollup(dplyr::all_of(nm)))$gi)
show("grouping_bit(!!sym(nm))", summarize_with_margins(d, n = sum(v), gb = grouping_bit(!!rlang::sym(nm)), .grouping = rollup(dplyr::all_of(nm)))$gb)
show(".by = toupper(!!sym(nm))", summarize_with_margins(d, n = sum(v), .by = toupper(!!rlang::sym(nm)), .grouping = rollup(v)))
show("rollup(format(!!sym(nm)))", inspect_grouping(d, .grouping = rollup(format(!!rlang::sym(nm)))))
