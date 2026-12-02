# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# An sf summary with no geometry output is refused with sf's .by message once
# a grouping set has two or more groups (#1891).
if (!all(nzchar(vapply(c("sf"), function(p) system.file(package = p), "")))) { cat("sf not installed; nothing run.\n"); quit(status = 0L) }
# Candidate 1: a summary of an sf input that writes no `.by` and no geometry
# summary is refused with sf's ".by" message once a grouping set has two or
# more groups; native group_by() |> summarise() on the same object succeeds.
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(sf)); library(dplyr, warn.conflicts = FALSE)
cat("marginplyr", format(packageVersion("marginplyr")), "sf", format(packageVersion("sf")),
    "dplyr", format(packageVersion("dplyr")), "\n")
src <- st_sf(
  g = c("a", "a", "b"), value = c(1, 2, 4),
  geometry = st_sfc(st_point(c(0, 0)), st_point(c(1, 0)), st_point(c(2, 0)), crs = 4326)
)
show <- function(label, expr) {
  cat("\n==", label, "\n")
  r <- tryCatch(expr, error = function(e) e)
  if (inherits(r, "error")) {
    cat("ERROR <", paste(class(r), collapse = "/"), ">:", conditionMessage(r), "\n")
  } else {
    cat("class:", class(r), "\n"); print(as.data.frame(r)[setdiff(names(r), attr(r, "sf_column"))])
    if (inherits(r, "sf")) print(st_as_text(st_geometry(r)))
  }
  invisible(r)
}
cat("Expected (per-grain oracle, Grouping-plan order: set (g), then Grand total):\n")
cat("  g = a, b, Total; total = 3, 4, 7 -- not a refusal\n")
show("NATIVE control 1: summarise(group_by(src, g), total = sum(value))",
     summarise(group_by(src, g), total = sum(value)))
show("NATIVE control 2: summarise(src, total = sum(value))  [Grand total]",
     summarise(src, total = sum(value)))
show("MARGIN A: summarise_with_margins(group_by(src, g), total = sum(value))",
     summarise_with_margins(group_by(src, g), total = sum(value)))
show("MARGIN B: summarise_with_margins(src, total = sum(value), .grouping = rollup(g))",
     summarise_with_margins(src, total = sum(value), .grouping = rollup(g)))
show("MARGIN B on one distinct g (same call, data-dependent): succeeds",
     summarise_with_margins(src[src$g == "a", ], total = sum(value), .grouping = rollup(g)))
show("MARGIN B on as_tibble(src) (identical columns, no sf class): succeeds",
     summarise_with_margins(as_tibble(src), total = sum(value), .grouping = rollup(g)))
show("MARGIN C: zero rows, .grouping = rollup(g)  (expected: one Grand total row)",
     summarise_with_margins(src[0, ], total = sum(value), .grouping = rollup(g)))
show("NATIVE zero rows Grand total: summarise(src[0, ], total = sum(value))",
     summarise(src[0, ], total = sum(value)))
show("MARGIN D: share_of_total, .grouping = rollup(g)",
     summarise_with_margins(src, total = sum(value), p = share_of_total(total), .grouping = rollup(g)))
cat("\nCause trace: the per-set step the package writes is summarise(.by = <set>),\n")
cat("which sf refuses when it yields more than one row and no sfc output:\n")
show("NATIVE .by (the package's own step; the caller wrote no .by)",
     summarise(src, total = sum(value), .by = g))
show("Workaround: explicit across(geometry, st_union)",
     summarise_with_margins(src, total = sum(value), across(geometry, st_union), .grouping = rollup(g)))
