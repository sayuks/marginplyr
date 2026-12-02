# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A summary named like a formal of sf's summarise() method fails with a
# quasiquotation error (#1892).
if (!all(nzchar(vapply(c("sf"), function(p) system.file(package = p), "")))) { cat("sf not installed; nothing run.\n"); quit(status = 0L) }
# Candidate 2: sf's own summarise() arguments `do_union` / `is_coverage`
# written in `...` reach summarise.sf() wrapped in the package's `!!`, and the
# call fails with rlang's "Quosures can only be unquoted within a
# quasiquotation context" -- a step the caller never wrote.
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(sf)); library(dplyr, warn.conflicts = FALSE)
cat("marginplyr", format(packageVersion("marginplyr")), "sf", format(packageVersion("sf")),
    "dplyr", format(packageVersion("dplyr")), "rlang", format(packageVersion("rlang")), "\n")
src <- st_sf(
  g = c("a", "a", "b"), value = c(1, 2, 4),
  geometry = st_sfc(st_point(c(0, 0)), st_point(c(1, 0)), st_point(c(2, 0)), crs = 4326)
)
show <- function(label, expr) {
  cat("\n==", label, "\n")
  r <- tryCatch(expr, error = function(e) e)
  if (inherits(r, "error")) {
    cat("ERROR <", paste(class(r), collapse = "/"), ">\n"); cat(conditionMessage(r), "\n")
  } else {
    cat("class:", class(r), "| names:", names(r), "\n")
    if (inherits(r, "sf")) print(st_as_text(st_geometry(r))) else print(r)
  }
  invisible(r)
}
cat("Expected: as native sf -- total = 7 with the geometry combined (do_union = FALSE)\n")
cat("or unioned (is_coverage = TRUE), no do_union/is_coverage column; at minimum not an\n")
cat("rlang quasiquotation error about `!!` the caller did not write.\n")
show("NATIVE: summarise(src, total = sum(value), do_union = FALSE)",
     summarise(src, total = sum(value), do_union = FALSE))
show("NATIVE with injection, as the package composes: rlang::inject(summarise(src, !!quo(sum(value)), do_union = FALSE))",
     rlang::inject(summarise(src, total = !!rlang::quo(sum(value)), do_union = FALSE)))
show("MARGIN: summarise_with_margins(src, total = sum(value), do_union = FALSE)",
     summarise_with_margins(src, total = sum(value), do_union = FALSE))
show("MARGIN: summarise_with_margins(src, total = sum(value), do_union = TRUE)",
     summarise_with_margins(src, total = sum(value), do_union = TRUE))
show("NATIVE: summarise(src, total = sum(value), is_coverage = TRUE)",
     summarise(src, total = sum(value), is_coverage = TRUE))
show("MARGIN: summarise_with_margins(src, total = sum(value), is_coverage = TRUE)",
     summarise_with_margins(src, total = sum(value), is_coverage = TRUE))
show("NATIVE grouped + explicit union: summarise(group_by(src, g), total = sum(value), geometry = st_union(geometry), do_union = FALSE)",
     summarise(group_by(src, g), total = sum(value), geometry = st_union(geometry), do_union = FALSE))
show("MARGIN rollup(g) + explicit union, do_union = FALSE",
     summarise_with_margins(src, total = sum(value), geometry = st_union(geometry), do_union = FALSE, .grouping = rollup(g)))
show("CONTROL same Margin call on as_tibble(src): do_union becomes a column",
     summarise_with_margins(as_tibble(src), total = sum(value), do_union = FALSE))
show("CONTROL another name on sf (flag = FALSE): works",
     summarise_with_margins(src, total = sum(value), flag = FALSE))
