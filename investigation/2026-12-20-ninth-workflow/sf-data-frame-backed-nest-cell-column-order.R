# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On a data-frame-backed sf input a nest cell's columns are ordered
# differently from sf's own nest per grouping set (#2111).
if (!all(nzchar(vapply(c("sf"), function(p) system.file(package = p), "")))) { cat("sf not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
# A data-frame-backed sf input whose active geometry is not its last column:
# nest_with_margins() and nest_by_with_margins() put the geometry column last
# inside every nested cell. The native references (tidyr::nest(),
# dplyr::nest_by()) keep the input order, and ?nest_with_margins says that with
# `.keep = TRUE` the kept keys come first "followed by the other columns in
# input order". A tibble-backed sf and a plain data frame with the same
# columns keep the input order.
suppressPackageStartupMessages({
  library(dplyr)
  library(sf)
})
cells <- function(x) {
  unique(vapply(x$data, function(cell) paste(names(cell), collapse = ","), ""))
}
pts <- st_sfc(st_point(c(0, 0)), st_point(c(1, 0)), st_point(c(0, 1)),
              crs = 3857)
# Geometry first: data-frame-backed sf.
d <- st_sf(geom = pts, data.frame(region = c("a", "a", "b"),
                                  sub = c("x", "y", "x"), v = 1:3))
d <- d[, c("geom", "region", "sub", "v")]
cat("input class:", class(d), "| columns:", names(d), "\n\n")

cat("== .keep = FALSE\n")
cat("expected (input order less the key): geom,sub,v\n")
cat("observed nest_with_margins(rollup(region))   :",
    cells(nest_with_margins(d, .grouping = rollup(region))), "\n")
cat("observed nest_by_with_margins(rollup(region)):",
    cells(nest_by_with_margins(d, .grouping = rollup(region))), "\n")
cat("native tidyr::nest(d, .by = region)          :",
    cells(tidyr::nest(d, .by = region)), "\n")
cat("native dplyr::nest_by(d, region)             :",
    cells(dplyr::nest_by(d, region)), "\n\n")

cat("== .keep = TRUE (documented: kept keys first, then the other columns in input order)\n")
cat("expected: region,geom,sub,v\n")
cat("observed nest_with_margins   :",
    cells(nest_with_margins(d, .grouping = rollup(region), .keep = TRUE)), "\n")
cat("observed nest_by_with_margins:",
    cells(nest_by_with_margins(d, .grouping = rollup(region), .keep = TRUE)), "\n")
cat("native tidyr::nest(d, data = everything(), .by = region):",
    cells(tidyr::nest(d, data = everything(), .by = region)), "\n\n")

cat("== no grouping (one cell holding every column)\n")
cat("expected: geom,region,sub,v\n")
cat("observed nest_with_margins(d):", cells(nest_with_margins(d)), "\n")
cat("native tidyr::nest(d, data = everything()):",
    cells(tidyr::nest(d, data = everything())), "\n\n")

cat("== two geometry columns, the active one not last\n")
d2 <- st_sf(
  g2 = st_sfc(st_point(c(9, 9)), st_point(c(8, 8)), st_point(c(7, 7)),
              crs = 3857),
  geom = pts, data.frame(region = c("a", "a", "b"), v = 1:3),
  sf_column_name = "geom"
)[, c("g2", "region", "geom", "v")]
cat("input columns:", names(d2), "\n")
cat("expected: g2,geom,v\n")
cat("observed nest_with_margins(rollup(region)):",
    cells(nest_with_margins(d2, .grouping = rollup(region))), "\n")
cat("native tidyr::nest(d2, .by = region)       :",
    cells(tidyr::nest(d2, .by = region)), "\n\n")

cat("== controls with the same columns\n")
tb <- st_as_sf(as_tibble(d))
cat("tibble-backed sf, nest_with_margins rollup:",
    cells(nest_with_margins(tb, .grouping = rollup(region))), "\n")
plain <- as.data.frame(d)
class(plain) <- "data.frame"
cat("plain data.frame,  nest_with_margins rollup:",
    cells(nest_with_margins(plain, .grouping = rollup(region))), "\n")
cat("dplyr::select(d, everything()) on the df-backed sf:",
    names(dplyr::select(d, everything())), "\n")
