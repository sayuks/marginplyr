# A data-frame-backed sf whose active geometry is not its last column. sf's
# `ungroup()` and `arrange()` methods move that column last; the caller of a
# Margin verb wrote neither (#1955).
geometry_inside_sf <- function() {
  sf::st_sf(
    g = c("a", "a", "b"),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)), sf::st_point(c(1, 0)), sf::st_point(c(1, 0))
    ),
    h = c("x", "y", "y"), v = c(1, 2, 4)
  )[c("g", "geometry", "h", "v")]
}
