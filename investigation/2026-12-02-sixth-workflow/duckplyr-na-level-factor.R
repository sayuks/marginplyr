# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On a duckplyr frame a factor dimension with an NA level stops on an
# internal invariant (#1888).
if (!all(nzchar(vapply(c("duckplyr", "duckdb"), function(p) system.file(package = p), "")))) { cat("duckplyr, duckdb not installed; nothing run.\n"); quit(status = 0L) }
# Candidate 4: a duckplyr frame holding an R factor with an NA level: summarize_with_margins() is refused with
# an internal mutate error, and expand_with_margins() turns the NA level into the string "NA".
suppressMessages(pkgload::load_all(".", quiet = TRUE))
Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0", DUCKPLYR_FALLBACK_AUTOUPLOAD = "0", LANGUAGE = "en")
options(duckdb.home = file.path(tempdir(), "duckdb"))
cat("duckdb", format(packageVersion("duckdb")), "duckplyr", format(packageVersion("duckplyr")), "\n")
base <- duckplyr::as_duckdb_tibble(data.frame(g = c("a", "a", "b", "b"), v = c(1, 2, 3, 4)))
fr <- dplyr::mutate(base, k = identity(factor(c("a", NA, "a", NA), exclude = NULL)))
pl <- tibble::as_tibble(as.data.frame(fr))
cat("frame column levels:", paste(levels(fr$k), collapse = ","), "| anyNA(levels):", anyNA(levels(fr$k)), "\n")
show <- function(label, f) {
  r <- tryCatch(f(), error = function(e) e)
  if (inherits(r, "error")) cat(sprintf("%-26s ERROR %s: %s\n", label, class(r)[1], substr(gsub("\n", " ", conditionMessage(r)), 1, 170)))
  else cat(sprintf("%-26s k=%s | anyNA(levels)=%s | is.na(k)=%s\n", label, paste(as.character(r$k), collapse = ","), anyNA(levels(r$k)), paste(is.na(r$k), collapse = ",")))
}
cat("-- EXPECTED: the same call on the plain tibble of those rows\n")
show("summarize, plain", function() summarize_with_margins(pl, sv = sum(v), .grouping = rollup(k)))
show("expand,    plain", function() expand_with_margins(pl, .grouping = rollup(k)))
cat("-- OBSERVED: duckplyr frame\n")
show("summarize, duckplyr", function() summarize_with_margins(fr, sv = sum(v), .grouping = rollup(k)))
show("expand,    duckplyr", function() expand_with_margins(fr, .grouping = rollup(k)))
cat("-- NATIVE CONTROL: the union_all marginplyr composes, on the duckplyr frame and on the plain tibble\n")
nat <- dplyr::union_all(fr, dplyr::mutate(fr, k = NA))
cat("duckplyr union_all(fr, mutate(fr, k = NA)): levels =", paste(levels(nat$k), collapse = ","), "| anyNA(levels) =", anyNA(levels(nat$k)), "| class =", class(nat$k), "\n")
nat2 <- dplyr::union_all(pl, dplyr::mutate(pl, k = NA))
cat("tibble    union_all(pl, mutate(pl, k = NA)): levels =", paste(levels(nat2$k), collapse = ","), "| anyNA(levels) =", anyNA(levels(nat2$k)), "| class =", class(nat2$k), "\n")
