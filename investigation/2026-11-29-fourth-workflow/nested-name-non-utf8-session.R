# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A bare name that is a column and a caller binding skips ADR 0026's check in a
# session that cannot represent the name (#1855, the third site).
suppressMessages(pkgload::load_all(".", quiet = TRUE))
# Candidate 3: ADR 0026's two-readings refusal is missed, and the bound
# specification silently replaces the column, when the column's name cannot be
# represented in the session's native encoding (LC_ALL=C, or a Latin-1 locale
# with a CJK name). Cause: is_name_only_expr() reads the symbol with
# as.character() and compares it with the UTF-8 column names.
# Re-invokes itself per locale.
me <- normalizePath(sub("--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
if (!length(commandArgs(TRUE))) {
  for (loc in c("en_US.UTF-8", "C", "en_US.ISO8859-1")) {
    system2(file.path(R.home("bin"), "Rscript"), c(shQuote(me), "child"),
            env = c(paste0("LC_ALL=", loc), "LANGUAGE=en"))
  }
  quit(save = "no")
}
suppressMessages(library(dplyr))
out <- function(label, f) {
  r <- tryCatch(suppressWarnings(f()), error = function(e) e)
  if (inherits(r, "error")) {
    msg <- gsub("\n", " ", conditionMessage(r))
    cat(sprintf("  %-44s ERROR <%s> %s\n", label, class(r)[1], substr(msg, 1, 120)))
  } else {
    r <- as.data.frame(r)
    cat(sprintf("  %-44s cols=%s | %s | t=%s\n", label, paste(enc2utf8(names(r)), collapse = ","),
                paste(r[[1]], collapse = ","), paste(r$t, collapse = ",")))
  }
}
cat("== LC_CTYPE =", Sys.getlocale("LC_CTYPE"), "\n")
for (nm in c(intToUtf8(c(0x5730, 0x57df)), "region")) {   # a name read from a file arrives marked UTF-8
  d <- data.frame(a = c("x", "x", "y"), b = c("p", "q", "p"), v = c(1, 2, 4))
  names(d)[1] <- nm
  sym <- suppressWarnings(rlang::sym(nm))
  e <- new.env(parent = globalenv())
  assign(nm, rollup(b), envir = e)                         # caller binding of the same name: a specification
  in_e <- function(x) rlang::new_quosure(x, e)
  cat(" column name", if (nm == "region") "region (ASCII control)" else "<CJK, marked UTF-8>", "\n")
  out("native: group_by(name) in that env (column)", function() rlang::eval_tidy(rlang::expr(summarise(group_by(d, !!sym), t = sum(v))), env = e))
  out("grouping_sets(name)  [ADR 0026: refuse]", function() summarize_with_margins(d, t = sum(v), .grouping = !!in_e(rlang::expr(grouping_sets(!!sym)))))
  out("grouping_spec(name)  [ADR 0026: refuse]", function() summarize_with_margins(d, t = sum(v), .grouping = !!in_e(rlang::expr(grouping_spec(!!sym)))))
  out("rollup(name), bound to a rollup [column]", function() summarize_with_margins(d, t = sum(v), .grouping = !!in_e(rlang::expr(rollup(!!sym))), .sort = "last"))
  out("grouping_sets(all_of(name)) [column]", function() summarize_with_margins(d, t = sum(v), .grouping = !!in_e(rlang::expr(grouping_sets(all_of(!!nm)))), .sort = "last"))
  delayedAssign(nm, stop("the caller's promise was forced"), assign.env = e)
  out("rollup(name, b), name a caller promise", function() summarize_with_margins(d, t = sum(v), .grouping = !!in_e(rlang::expr(rollup(!!sym, b))), .sort = "last"))
}
