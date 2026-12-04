# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A share beside a second geometry column fails in the package's alias
# subset (#1924).
if (!all(nzchar(vapply(c("sf"), function(p) system.file(package = p), "")))) { cat("sf not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Candidate 2: on an sf input, a share beside a second sfc column (two geometry
# summaries, or a geometry fixed key plus one geometry summary on a tibble-backed
# sf) fails with sf's "internal error: can't find `agr` columns"; the same call
# without the share, the same call on as_tibble(), and the native composition
# (per-set summarise + hand-computed share + bind_rows) all succeed.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(sf); library(dplyr)})
Sys.setenv(LANGUAGE = "en")
pts <- st_sfc(st_point(c(0, 0)), st_point(c(1, 0)), st_point(c(2, 0)), crs = 4326)
d0 <- st_sf(g = c("a", "a", "b"), v = c(1, 2, 4), geometry = pts)
show <- function(tag, expr) tryCatch({
  m <- expr
  cat(sprintf("%-44s OK   names=%s p=%s sf_column=%s\n", tag, paste(names(m), collapse = ","),
              if ("p" %in% names(m)) paste(round(m$p, 4), collapse = "/") else "-", format(attr(m, "sf_column"))))
}, error = function(e) cat(sprintf("%-44s FAIL [%s] %s\n", tag, class(e)[1], conditionMessage(e))))
for (backing in c("data.frame", "tibble")) {
  d <- if (backing == "tibble") st_as_sf(as_tibble(d0)) else d0
  cat("==== sf backed by", backing, "\n")
  cat("expected: a result with g = a, b, Total; n = 3, 4, 7; p = n / 7 = 0.4286/0.5714/1\n")
  show("margin: 2 sfc + share_of_total, rollup(g)",
       summarize_with_margins(d, a = st_union(geometry), c = st_centroid(st_union(geometry)),
                              n = sum(v), p = share_of_total(n), .grouping = rollup(g)))
  show("margin: same, share_of_parent",
       summarize_with_margins(d, a = st_union(geometry), c = st_centroid(st_union(geometry)),
                              n = sum(v), p = share_of_parent(n), .grouping = rollup(g)))
  show("margin: same, .by = g only (one set)",
       summarize_with_margins(d, a = st_union(geometry), c = st_centroid(st_union(geometry)),
                              n = sum(v), p = share_of_total(n), .by = g))
  show("margin: .by = geometry + 1 sfc + share",
       summarize_with_margins(d, n = sum(v), c = st_centroid(st_union(geometry)),
                              p = share_of_total(n), .by = geometry, .grouping = rollup(g)))
  show("margin: 2 sfc, no share, rollup(g)",
       summarize_with_margins(d, a = st_union(geometry), c = st_centroid(st_union(geometry)),
                              n = sum(v), .grouping = rollup(g)))
  show("margin: 1 sfc + share, rollup(g)",
       summarize_with_margins(d, a = st_union(geometry), n = sum(v), p = share_of_total(n), .grouping = rollup(g)))
  show("control: as_tibble() input, 2 sfc + share",
       summarize_with_margins(as_tibble(d), a = st_union(geometry), c = st_centroid(st_union(geometry)),
                              n = sum(v), p = share_of_total(n), .grouping = rollup(g)))
  show("native composition on the same sf", {
    s1 <- summarise(group_by(d, g), a = st_union(geometry), c = st_centroid(st_union(geometry)), n = sum(v), .groups = "drop")
    s0 <- summarise(d, a = st_union(geometry), c = st_centroid(st_union(geometry)), n = sum(v))
    bind_rows(mutate(s1, p = n / s0$n), mutate(s0, g = "Total", p = n / s0$n))
  })
  show("native per-set .by + mutate share", mutate(summarise(d, a = st_union(geometry), c = st_centroid(st_union(geometry)), n = sum(v), .by = g), p = n / sum(n)))
  # No grouping (Grand total only): the call returns, but its sf state is stale.
  m <- summarize_with_margins(d, a = st_union(geometry), c = st_centroid(st_union(geometry)),
                              n = sum(v), p = share_of_total(n))
  o <- mutate(summarise(d, a = st_union(geometry), c = st_centroid(st_union(geometry)), n = sum(v)), p = n / n)
  cat(sprintf("  no-grouping share  : agr names = %s ; caller's rename(N = n) -> %s\n",
              paste(names(attr(m, "agr")), collapse = ","),
              tryCatch(paste(names(rename(m, N = n)), collapse = ","), error = function(e) paste("FAIL:", conditionMessage(e)))))
  cat(sprintf("  native counterpart : agr names = %s ; caller's rename(N = n) -> %s\n",
              paste(names(attr(o, "agr")), collapse = ","),
              tryCatch(paste(names(rename(o, N = n)), collapse = ","), error = function(e) paste("FAIL:", conditionMessage(e)))))
}
