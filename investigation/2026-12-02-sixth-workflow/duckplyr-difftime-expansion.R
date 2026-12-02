# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On a duckplyr frame an expansion returns a carried difftime in seconds, and
# a difftime dimension is labelled in seconds (#1888).
if (!all(nzchar(vapply(c("duckplyr", "duckdb", "hms"), function(p) system.file(package = p), "")))) { cat("duckplyr, duckdb, hms not installed; nothing run.\n"); quit(status = 0L) }
# Candidate 3: expand_with_margins() on a duckplyr frame whose column holds an R-evaluated difftime (or hms)
# returns it converted to seconds / without the hms class, and a difftime dimension is labelled in seconds.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0", DUCKPLYR_FALLBACK_AUTOUPLOAD = "0", LANGUAGE = "en")
options(duckdb.home = file.path(tempdir(), "duckdb"))
cat("duckdb", format(packageVersion("duckdb")), "duckplyr", format(packageVersion("duckplyr")), "\n")
base <- duckplyr::as_duckdb_tibble(data.frame(g = c("a", "a", "b", "b"), v = c(1, 2, 3, 4)))
# a frame after a duckplyr verb whose expression R evaluates (identity() is not translatable)
fr <- dplyr::mutate(base, k = identity(as.difftime(c(1, 2, 1, 2), units = "mins")))
pl <- tibble::as_tibble(as.data.frame(fr))     # the same rows as a plain tibble
fmt <- function(x) paste0(paste(class(x), collapse = "/"), " units=", attr(x, "units"), " values=", paste(format(unclass(x)), collapse = ","))
cat("frame column                    :", fmt(fr$k), "\n")
cat("-- EXPECTED: same call on the plain tibble of those rows\n")
cat("expand (carried k), plain       :", fmt(expand_with_margins(pl, .grouping = rollup(g))$k), "\n")
cat("-- OBSERVED: duckplyr frame\n")
cat("expand (carried k), duckplyr    :", fmt(expand_with_margins(fr, .grouping = rollup(g))$k), "\n")
cat("-- difftime as a Margin dimension (labels come from as.character of the key)\n")
cat("plain    labels:", paste(summarize_with_margins(pl, sv = sum(v), .grouping = rollup(k), .sort = "last")$k, collapse = ","), "\n")
cat("duckplyr labels:", paste(summarize_with_margins(fr, sv = sum(v), .grouping = rollup(k), .sort = "last")$k, collapse = ","), "\n")
cat("-- NATIVE CONTROL on the duckplyr frame (verbs marginplyr composes: mutate per grouping set then union_all)\n")
nat <- dplyr::union_all(fr, dplyr::mutate(fr, g = "Total"))
cat("native duckplyr union_all(fr, mutate(fr, g='Total')) k:", fmt(nat$k), "\n")
cat("native tibble   union_all(pl, mutate(pl, g='Total')) k:", fmt(dplyr::union_all(pl, dplyr::mutate(pl, g = "Total"))$k), "\n")
cat("-- hms carried\n")
frh <- dplyr::mutate(base, k = identity(hms::hms(c(1, 2, 1, 2))))
cat("duckplyr:", fmt(expand_with_margins(frh, .grouping = rollup(g))$k), "| plain:", fmt(expand_with_margins(tibble::as_tibble(as.data.frame(frh)), .grouping = rollup(g))$k), "\n")
