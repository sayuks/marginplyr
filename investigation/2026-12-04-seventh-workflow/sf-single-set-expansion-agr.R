# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A single-set expansion of an sf input resets the attribute-geometry
# relation (#1926, closed as not planned).
if (!all(nzchar(vapply(c("sf"), function(p) system.file(package = p), "")))) { cat("sf not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Candidate 4: a single-set expand_with_margins() of an sf input resets the
# caller's attribute-geometry relation (agr) to NA, where the reference, a
# native mutate() of that one set, keeps it; a later sf operation then warns.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(sf); library(dplyr)})
pts <- st_sfc(st_point(c(0, 0)), st_point(c(1, 0)), st_point(c(1, 0)), crs = 4326)
d0 <- st_sf(region = c("a", "a", "b"), v = c(1, 2, 4), geometry = pts)
agr <- function(x) paste(names(st_agr(x)), as.character(st_agr(x)), sep = ":", collapse = ";")
warns <- function(x) {
  box <- st_as_sfc(st_bbox(c(xmin = -1, ymin = -1, xmax = 0.5, ymax = 0.5), crs = 4326))
  out <- character()
  withCallingHandlers(invisible(suppressMessages(st_intersection(x, box))),
                      warning = function(w) { out <<- c(out, conditionMessage(w)); invokeRestart("muffleWarning") })
  if (length(out)) paste(out, collapse = " / ") else "(none)"
}
old <- sf_use_s2(FALSE)
for (backing in c("data.frame", "tibble")) {
  d <- if (backing == "tibble") st_as_sf(as_tibble(d0)) else d0
  d <- st_set_agr(d, c(region = "constant", v = "constant"))
  cat("==== sf backed by", backing, "; input agr:", agr(d), "\n")
  ref <- mutate(d)
  cat("expected (native mutate() of the one set):", agr(ref), "\n")
  m1 <- expand_with_margins(d, .grouping = grouping_set(region))
  cat("observed grouping_set(region)            :", agr(m1), "\n")
  m2 <- expand_with_margins(d, .by = region)
  cat("observed .by = region                    :", agr(m2), "\n")
  m3 <- expand_with_margins(d)
  cat("observed no grouping                     :", agr(m3), "\n")
  cat("native ungroup() of the ungrouped input  :", agr(ungroup(d)), " <- the package's own step (normalize_grouping_input)\n")
  cat("multi-set control: margin rollup =", agr(expand_with_margins(d, .grouping = rollup(region))),
      "; native union_all =", agr(union_all(d, mutate(d, region = "Total"))), " (agree: not part of this candidate)\n")
  cat("later st_intersection() warnings  native:", warns(ref), "\n")
  cat("                                   margin:", warns(m1), "\n")
}
invisible(sf_use_s2(old))
