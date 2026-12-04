# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A combined sf summary moves an explicit geometry summary behind later
# summaries (#1925).
if (!all(nzchar(vapply(c("sf"), function(p) system.file(package = p), "")))) { cat("sf not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Candidate 1: an explicit geometry summary on an sf input leaves its written
# position (moves behind later summaries) when two or more grouping sets are
# combined without a share; the same call with a share keeps written order.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(sf); library(dplyr)})
pts <- st_sfc(st_point(c(0, 0)), st_point(c(1, 0)), st_point(c(2, 0)), crs = 4326)
d0 <- st_sf(region = c("a", "a", "b"), v = c(1, 2, 4), geometry = pts)
nm <- function(x) paste(names(x), collapse = ",")
for (backing in c("tibble", "data.frame")) {
  d <- if (backing == "tibble") st_as_sf(as_tibble(d0)) else d0
  cat("==== sf backed by", backing, "\n")
  cat("expected (Value: keys, then summaries in the order written): region,n,shape,m\n")
  m <- summarize_with_margins(d, n = sum(v), shape = st_union(geometry), m = mean(v),
                              .grouping = rollup(region))
  cat("observed  rollup(region), no share      :", nm(m), "\n")
  s <- summarize_with_margins(d, n = sum(v), shape = st_union(geometry), m = mean(v),
                              p = share_of_total(n), .grouping = rollup(region))
  cat("same call + trailing share_of_total()   :", nm(s), "\n")
  one <- summarize_with_margins(d, n = sum(v), shape = st_union(geometry), m = mean(v),
                                .grouping = grouping_set(region))
  cat("single set grouping_set(region)         :", nm(one), "\n")
  tb <- summarize_with_margins(as_tibble(d), n = sum(v), shape = st_union(geometry), m = mean(v),
                               .grouping = rollup(region))
  cat("as_tibble() input, rollup(region)       :", nm(tb), "\n")
  cat("-- native controls on the same object --\n")
  g <- summarise(group_by(d, region), n = sum(v), shape = st_union(geometry), m = mean(v), .groups = "drop")
  cat("native grouped summarise (per set)      :", nm(g), "\n")
  t <- summarise(d, n = sum(v), shape = st_union(geometry), m = mean(v))
  cat("native ungrouped summarise (Grand total):", nm(t), "\n")
  by <- summarise(d, n = sum(v), shape = st_union(geometry), m = mean(v), .by = region)
  cat("native summarise(.by = region)          :", nm(by), "\n")
  cat("native bind_rows(per-set .by, total)    :", nm(bind_rows(by, t)), "  <- counterevidence: sf's reconstruct moves it\n")
  ref <- bind_rows(g, mutate(t, region = "Total"))
  cat("identical(margin rollup, bind_rows(native grouped set, labelled total)):",
      identical(m, ref), "| all.equal:", isTRUE(all.equal(m, ref)), "\n")
}
