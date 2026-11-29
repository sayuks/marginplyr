# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A named summary reading a column with an accented Latin name fails at planning
# under ja_JP.eucJP on macOS (#1861, closed as not planned).
suppressMessages(pkgload::load_all(".", quiet = TRUE))
# Candidate 1: in a ja_JP.eucJP session (macOS), a *named* summary whose
# expression reads a column named with an accented Latin letter (eucJP spells
# it with a 3-byte JIS X 0212 sequence) fails with base R's
# "input string 1 is invalid", because marginplyr labels every dot with
# rlang::as_label() whether or not it is named. Native dplyr never labels a
# named argument and returns the summary. Re-invokes itself per locale.
me <- normalizePath(sub("--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
if (!length(commandArgs(TRUE))) {
  for (loc in c("en_US.UTF-8", "ja_JP.eucJP", "ja_JP.SJIS", "en_US.ISO8859-1", "C")) {
    system2(file.path(R.home("bin"), "Rscript"), c(shQuote(me), "child"),
            env = c(paste0("LC_ALL=", loc), "LANGUAGE=en"))
  }
  quit(save = "no")
}
suppressMessages(library(dplyr))
out <- function(label, f) {
  r <- tryCatch(suppressWarnings(f()), error = function(e) e)
  if (inherits(r, "error")) {
    cat(sprintf("  %-52s ERROR <%s> %s\n", label, class(r)[1], conditionMessage(r)))
  } else {
    r <- as.data.frame(r)
    cat(sprintf("  %-52s %s | t = %s\n", label, paste(r[[1]], collapse = ","), paste(r$t, collapse = ",")))
  }
}
cat("== LC_CTYPE =", Sys.getlocale("LC_CTYPE"), "\n")
val <- intToUtf8(c(0x76, 0xe2, 0x6c))          # "val" with a-circumflex
d <- data.frame(g = c("x", "x", "y"), v = c(1, 2, 4)); names(d)[2] <- val
v <- suppressWarnings(as.symbol(val))
cat("  bytes of as.character(symbol):", as.character(charToRaw(as.character(v))), "\n")
out("expected (hand): x=3, y=4, Total=7", function() data.frame(g = c("x", "y", "Total"), t = c(3, 4, 7)))
out("native summarise(.by = g, t = sum(val))", function() summarise(d, t = sum(!!v), .by = g))
out("native group_by(g) |> summarise(t = sum(val))", function() d |> group_by(g) |> summarise(t = sum(!!v)))
out("native unnamed summarise(sum(val)) [dplyr labels]", function() { r <- summarise(d, sum(!!v), .by = g); names(r)[2] <- "t"; r })
out("summarize_with_margins(t = sum(val), rollup(g))", function() summarize_with_margins(d, t = sum(!!v), .grouping = rollup(g), .sort = "last"))
out("summarize_with_margins(t = sum(.data[[val]]))", function() summarize_with_margins(d, t = sum(.data[[val]]), .grouping = rollup(g), .sort = "last"))
out("control: ASCII column, same session", function() { d2 <- d; names(d2)[2] <- "w"; summarize_with_margins(d2, t = sum(w), .grouping = rollup(g), .sort = "last") })
out("control: dimension named val, ASCII summary", function() { d3 <- data.frame(a = c("x", "x", "y"), w = c(1, 2, 4)); names(d3)[1] <- val; summarize_with_margins(d3, t = sum(w), .grouping = rollup(!!v), .sort = "last") })
lab <- tryCatch(rlang::as_label(rlang::expr(sum(!!v))), error = function(e) paste("ERROR", conditionMessage(e)))
cat("  rlang::as_label(sum(val)):", lab, "\n")
