# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On a duckplyr frame a factor dimension under a typed-missing Margin label
# comes back character (#1888).
if (!all(nzchar(vapply(c("duckplyr", "duckdb"), function(p) system.file(package = p), "")))) { cat("duckplyr, duckdb not installed; nothing run.\n"); quit(status = 0L) }
# Candidate 1: typed-missing Margin label over a factor dimension on a duckplyr frame
# returns a character column (levels lost, sort order changed); plain data frame keeps the factor.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0", DUCKPLYR_FALLBACK_AUTOUPLOAD = "0", LANGUAGE = "en")
options(duckdb.home = file.path(tempdir(), "duckdb"))
cat("duckdb", format(packageVersion("duckdb")), "duckplyr", format(packageVersion("duckplyr")), "\n")
df <- data.frame(f = factor(c("u", "v", "u"), levels = c("v", "u", "z")), v = c(1, 2, 3))
fr <- duckplyr::as_duckdb_tibble(df)
cls <- function(x) paste(class(x), collapse = "/")
show <- function(label, r) {
  cat(sprintf("%-34s class(f)=%-10s levels=%-6s f=%s\n", label, cls(r$f),
              paste(levels(r$f), collapse = ","), paste(as.character(r$f), collapse = ",")))
}
cat("-- EXPECTED: the same call on the plain data frame (factor, levels v,u,z, sorted by level)\n")
show("summarize, plain data.frame", summarize_with_margins(df, sv = sum(v), .grouping = rollup(f), .margin_label = NULL, .sort = "last"))
show("expand,    plain data.frame", expand_with_margins(df, .grouping = rollup(f), .margin_label = NULL, .sort = "last"))
cat("-- OBSERVED: duckplyr frame\n")
show("summarize, duckplyr frame", summarize_with_margins(fr, sv = sum(v), .grouping = rollup(f), .margin_label = NULL, .sort = "last"))
show("expand,    duckplyr frame", expand_with_margins(fr, .grouping = rollup(f), .margin_label = NULL, .sort = "last"))
cat("-- default label on the duckplyr frame is fine\n")
show("summarize, duckplyr, 'Total'", summarize_with_margins(fr, sv = sum(v), .grouping = rollup(f), .sort = "last"))
cat("-- NATIVE CONTROL on the same backend (what marginplyr composes: mutate with a typed-missing scalar, then union_all)\n")
na_f <- factor(NA, levels = levels(df$f))
nat_fr <- dplyr::union_all(fr, dplyr::mutate(fr, f = !!na_f))
nat_pl <- dplyr::union_all(tibble::as_tibble(df), dplyr::mutate(tibble::as_tibble(df), f = !!na_f))
show("native duckplyr union_all", nat_fr)
show("native tibble   union_all", nat_pl)
