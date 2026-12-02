# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On a duckplyr frame a difftime summary comes back in seconds and an hms
# summary loses its class (#1888).
if (!all(nzchar(vapply(c("duckplyr", "duckdb", "hms"), function(p) system.file(package = p), "")))) { cat("duckplyr, duckdb, hms not installed; nothing run.\n"); quit(status = 0L) }
# Candidate 2: a difftime (or hms) summary on a duckplyr frame comes back converted to seconds
# (hms loses its class). marginplyr's own label/select/arrange steps run duckplyr's translated verbs on the
# R-evaluated summary, and DuckDB round-trips the column.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0", DUCKPLYR_FALLBACK_AUTOUPLOAD = "0", LANGUAGE = "en")
options(duckdb.home = file.path(tempdir(), "duckdb"))
cat("duckdb", format(packageVersion("duckdb")), "duckplyr", format(packageVersion("duckplyr")), "\n")
df <- data.frame(
  g = c("a", "a", "b"),
  start = as.Date("2024-01-01") + c(0, 1, 2),
  end = as.Date("2024-01-11") + c(0, 3, 5)
)
fr <- duckplyr::as_duckdb_tibble(df)
fmt <- function(x) paste0(paste(class(x), collapse = "/"), " units=", attr(x, "units"), " values=", paste(format(unclass(x)), collapse = ","))
cat("-- EXPECTED: the same call on the plain data frame (and plain dplyr::summarise per grain)\n")
pl <- summarize_with_margins(df, span = mean(end - start), .grouping = rollup(g), .sort = "last")
cat("marginplyr, plain data.frame :", fmt(pl$span), "\n")
nat <- dplyr::bind_rows(dplyr::summarise(df, span = mean(end - start), .by = g), dplyr::summarise(df, span = mean(end - start)))
cat("plain dplyr::summarise()     :", fmt(nat$span), "\n")
cat("-- OBSERVED: duckplyr frame\n")
r <- summarize_with_margins(fr, span = mean(end - start), .grouping = rollup(g), .sort = "last")
cat("marginplyr, duckplyr frame   :", fmt(r$span), "\n")
cat("-- NATIVE CONTROL on the duckplyr frame (summary forced to R evaluation with identity(); the verbs are the ones marginplyr runs)\n")
n1 <- dplyr::summarise(fr, span = identity(mean(end - start)), .by = g)
cat("native duckplyr summarise()  :", fmt(n1$span), "\n")
cat("  then mutate(g = 'Total')   :", fmt(dplyr::mutate(n1, g = "Total")$span), "\n")
cat("  then union_all()           :", fmt(dplyr::union_all(n1, n1)$span), "\n")
cat("  then arrange(g)            :", fmt(dplyr::arrange(n1, g)$span), "\n")
cat("-- hms\n")
h <- summarize_with_margins(fr, t = hms::hms(3600), .grouping = rollup(g))
cat("duckplyr:", fmt(h$t), "| plain:", fmt(summarize_with_margins(df, t = hms::hms(3600), .grouping = rollup(g))$t), "\n")
