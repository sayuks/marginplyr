# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A tibble-backed sf with two geometry fixed keys fails in the package's
# key rename (#1924).
if (!all(nzchar(vapply(c("sf"), function(p) system.file(package = p), "")))) { cat("sf not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Candidate 3: a tibble-backed sf with two geometry columns used as fixed keys
# fails in summarize_with_margins() once the plan has a set with a dimension
# (sf's rename.sf() on the package's own key rename), while the data.frame-backed
# input, the single-set call, and the native per-set composition all succeed.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(sf); library(dplyr)})
Sys.setenv(LANGUAGE = "en")
pts <- st_sfc(st_point(c(0, 0)), st_point(c(1, 0)), st_point(c(2, 0)), crs = 4326)
d0 <- st_sf(g = c("a", "a", "b"), v = c(1, 2, 4), geometry = pts)
d0$pt <- st_sfc(st_point(c(9, 9)), st_point(c(9, 9)), st_point(c(8, 8)), crs = 4326)
show <- function(tag, expr) tryCatch({
  m <- expr
  cat(sprintf("%-50s OK   nrow=%d names=%s g=%s n=%s class=%s\n", tag, nrow(m), paste(names(m), collapse = ","),
              paste(m[["g"]], collapse = "/"), paste(m[["n"]], collapse = "/"), paste(class(m), collapse = ",")))
}, error = function(e) cat(sprintf("%-50s FAIL [%s] %s\n", tag, class(e)[1], conditionMessage(e))))
for (backing in c("tibble", "data.frame")) {
  d <- if (backing == "tibble") st_as_sf(as_tibble(d0)) else d0
  cat("==== sf backed by", backing, "\n")
  cat("expected: 6 rows; per (pt, geometry): g = a, a, b with n = 1, 2, 4, then Total rows n = 1, 2, 4\n")
  show("margin .by = c(pt, geometry), rollup(g)",
       summarize_with_margins(d, n = sum(v), .by = c(pt, geometry), .grouping = rollup(g)))
  show("margin .by = c(pt, geometry), no grouping",
       summarize_with_margins(d, n = sum(v), .by = c(pt, geometry)))
  show("margin expand .by = c(pt, geometry), rollup(g)",
       expand_with_margins(d, .by = c(pt, geometry), .grouping = rollup(g)))
  show("native .by = c(pt, geometry, g)", summarise(d, n = sum(v), .by = c(pt, geometry, g)))
  show("native composition (per set, bind_rows)",
       bind_rows(summarise(d, n = sum(v), .by = c(pt, geometry, g)),
                 mutate(summarise(d, n = sum(v), .by = c(pt, geometry)), g = "Total")))
  show("native grouped composition",
       bind_rows(summarise(group_by(d, pt, geometry, g), n = sum(v), .groups = "drop"),
                 mutate(summarise(group_by(d, pt, geometry), n = sum(v), .groups = "drop"), g = "Total")))
  x <- summarise(d, n = sum(v), .by = c(pt, geometry, g))
  cat("  cause probe: native rename() of a key on that per-set result (a step the caller does not write): ",
      tryCatch(paste(names(rename(x, G = g)), collapse = ","), error = function(e) paste("FAIL:", conditionMessage(e))), "\n")
}
