# Probes for `regression-sweep.R`: a summary on an sf input with two geometry
# columns, crossing geometry summaries, shares, dot-dot output and key names,
# `.by`, the grouping, the backing and `.sort`. Each probe is
# `summarize_with_margins()` on one combination.
suppressMessages(library(dplyr))

points <- function(...) {
  sf::st_sfc(lapply(list(...), sf::st_point))
}
d0 <- sf::st_sf(
  g = c("a", "a", "b", "b"), h = c("x", "y", "x", "y"), v = c(1, 2, 4, 8),
  geometry = sf::st_set_crs(
    points(c(0, 0), c(1, 0), c(2, 0), c(3, 1)), 4326
  )
)
d0$pt <- sf::st_set_crs(points(c(9, 9), c(9, 9), c(8, 8), c(8, 8)), 3857)
union <- quote(sf::st_union(geometry))
centroid <- quote(sf::st_centroid(sf::st_union(geometry)))

summaries <- list(
  d1 = rlang::exprs(`..1` = sum(v)),
  d1_p = rlang::exprs(`..1` = sum(v), p = share_of_total(`..1`)),
  a_c_n_p = rlang::exprs(a = !!union, c = !!centroid, n = sum(v),
                         p = share_of_total(n)),
  a_c_n_pp = rlang::exprs(a = !!union, c = !!centroid, n = sum(v),
                          p = share_of_parent(n)),
  a_c_n_p_q = rlang::exprs(a = !!union, c = !!centroid, n = sum(v),
                           p = share_of_total(n), q = share_of_parent(n)),
  a_c_d1_p = rlang::exprs(a = !!union, c = !!centroid, `..1` = sum(v),
                          p = share_of_total(`..1`)),
  a_c_d1_pp = rlang::exprs(a = !!union, c = !!centroid, `..1` = sum(v),
                           p = share_of_parent(`..1`)),
  a_c_d1_p_q = rlang::exprs(a = !!union, c = !!centroid, `..1` = sum(v),
                            p = share_of_total(`..1`),
                            q = share_of_parent(`..1`)),
  d1_p_a_c_m = rlang::exprs(`..1` = sum(v), p = share_of_total(`..1`),
                            a = !!union, c = !!centroid, m = !!union),
  a_d1_pp = rlang::exprs(a = !!union, `..1` = sum(v),
                         p = share_of_parent(`..1`)),
  a_c_n_d2 = rlang::exprs(a = !!union, c = !!centroid, n = sum(v),
                          `..2` = share_of_total(n)),
  a_c_n_d2_q = rlang::exprs(a = !!union, c = !!centroid, n = sum(v),
                            `..2` = share_of_total(n),
                            q = share_of_parent(n)),
  a_c_n_p_d1 = rlang::exprs(a = !!union, c = !!centroid, n = sum(v),
                            p = share_of_total(n), `..1` = mean(v)),
  a_c_n_dots_p = rlang::exprs(a = !!union, c = !!centroid, n = sum(v),
                              `...` = mean(v), p = share_of_total(n)),
  a_c_n_dots_share = rlang::exprs(a = !!union, c = !!centroid, n = sum(v),
                                  `...` = share_of_total(n)),
  a_c_sp1_p = rlang::exprs(a = !!union, c = !!centroid, `.. 1` = sum(v),
                           p = share_of_total(`.. 1`)),
  a_c_plus1_p = rlang::exprs(a = !!union, c = !!centroid, `..+1` = sum(v),
                             p = share_of_total(`..+1`)),
  a_c_minus1_p = rlang::exprs(a = !!union, c = !!centroid, `..-1` = sum(v),
                              p = share_of_total(`..-1`)),
  a_c_n_minus1_share = rlang::exprs(a = !!union, c = !!centroid, n = sum(v),
                                    `..-1` = share_of_total(n)),
  g2_c_n_p = rlang::exprs(`..2` = !!union, c = !!centroid, n = sum(v),
                          p = share_of_total(n)),
  a_g2_n_p = rlang::exprs(a = !!union, `..2` = !!centroid, n = sum(v),
                          p = share_of_total(n)),
  g2_n_p = rlang::exprs(`..2` = !!union, n = sum(v), p = share_of_total(n)),
  n_p_a_g2 = rlang::exprs(n = sum(v), p = share_of_total(n), a = !!union,
                          `..2` = !!centroid)
)
groupings <- list(
  none = NULL, single = quote(grouping_sets(g)),
  total = quote(grouping_sets(g, c())), rollup = quote(rollup(g)),
  cube = quote(cube(g, h))
)
bys <- list(
  none = NULL, h = quote(h), pt = quote(pt),
  pt_geometry = quote(c(pt, geometry)), geometry_pt = quote(c(geometry, pt))
)
inputs <- list(
  df = d0, tbl = sf::st_as_sf(as_tibble(d0)), grouped = group_by(d0, h),
  zero_tbl = sf::st_as_sf(as_tibble(d0))[0, ], zero_df = d0[0, ]
)
sorts <- list(
  none = list(.sort = "none"), first = list(.sort = "first", .id = "sid"),
  first_dot_dot_id = list(.sort = "first", .id = "..1")
)

probes <- list()
# A probe evaluates its arguments when it runs, after the loops have moved on,
# so it holds its own forced copy.
probe <- function(args) {
  force(args)
  function() rlang::inject(summarize_with_margins(!!!args))
}
for (input in names(inputs)) {
  for (grouping in names(groupings)) {
    for (summary in names(summaries)) {
      for (by in names(bys)) {
        for (sort in names(sorts)) {
          if (input == "grouped" && by != "none") next
          if (input == "zero_df" && !by %in% c("none", "pt_geometry")) next
          args <- c(list(inputs[[input]]), summaries[[summary]])
          args$.by <- bys[[by]]
          args$.grouping <- groupings[[grouping]]
          name <- paste(input, grouping, summary, by, sort, sep = "|")
          probes[[name]] <- probe(c(args, sorts[[sort]]))
        }
      }
    }
  }
}

# A grouping column named `..1`, `..+1` or `...`, as a dimension or in `.by`.
for (key in c("..1", "..+1", "...")) {
  keyed <- d0
  names(keyed)[names(keyed) == "g"] <- key
  keyed <- sf::st_sf(as.data.frame(keyed), sf_column_name = "geometry")
  key_symbol <- as.symbol(key)
  key_inputs <- list(
    df = keyed,
    tbl = sf::st_as_sf(as_tibble(keyed, .name_repair = "minimal")),
    plain = as.data.frame(sf::st_drop_geometry(keyed))
  )
  key_groupings <- list(
    rollup = rlang::expr(rollup(!!key_symbol)),
    cube = rlang::expr(cube(!!key_symbol, h)),
    total = rlang::expr(grouping_sets(!!key_symbol, c())),
    rollup_all_of = rlang::expr(rollup(dplyr::all_of(!!key))), none = NULL
  )
  key_bys <- list(
    none = NULL, key = key_symbol,
    key_all_of = rlang::expr(dplyr::all_of(!!key)),
    pt_geometry = quote(c(pt, geometry))
  )
  key_summaries <- list(
    n = rlang::exprs(n = sum(v)),
    n_p = rlang::exprs(n = sum(v), p = share_of_total(n)),
    a_c_n_p = rlang::exprs(a = !!union, c = !!centroid, n = sum(v),
                           p = share_of_total(n))
  )
  for (input in names(key_inputs)) {
    for (grouping in names(key_groupings)) {
      for (by in names(key_bys)) {
        for (summary in names(key_summaries)) {
          if (input == "plain" && (summary == "a_c_n_p" ||
                                     by == "pt_geometry")) next
          if (is.null(key_groupings[[grouping]]) &&
                !by %in% c("key", "key_all_of")) next
          args <- c(list(key_inputs[[input]]), key_summaries[[summary]])
          args$.by <- key_bys[[by]]
          args$.grouping <- key_groupings[[grouping]]
          name <- paste("key", key, input, grouping, summary, by, sep = "|")
          probes[[name]] <- probe(args)
        }
      }
    }
  }
}
