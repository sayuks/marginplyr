# The input #1939's sf dot-dot cases are written against, on either backing.
sf_dot_dot_source <- function(tibble_backed) {
  input <- sf::st_sf(
    g = c("a", "a", "b"), v = c(1, 2, 4),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)), sf::st_point(c(1, 0)), sf::st_point(c(2, 1)),
      crs = 4326
    )
  )
  if (tibble_backed) sf::st_as_sf(dplyr::as_tibble(input)) else input
}

# `x` with its column `from` named `to` wherever an sf frame names a column:
# the column names, the active geometry column and the `sf::st_agr()` names.
# Written on the attributes, so the expectation does not run the sf rebuild
# the package's result is compared against.
rename_sf_dot_dot_twin <- function(x, from, to) {
  swap <- function(names) replace(names, names == from, to)
  names(x) <- swap(names(x))
  attr(x, "sf_column") <- swap(attr(x, "sf_column"))
  names(attr(x, "agr")) <- swap(names(attr(x, "agr")))
  x
}

# `sf_dot_dot_source()` with a copy of `g` under `key`, the grouping key #1952's
# cases name, and a second geometry `pt` for a geometry `.by`.
sf_dot_dot_keyed <- function(tibble_backed, key) {
  input <- sf_dot_dot_source(tibble_backed)
  input$pt <- sf::st_sfc(
    sf::st_point(c(9, 9)), sf::st_point(c(9, 9)), sf::st_point(c(8, 8)),
    crs = 3857
  )
  input[[key]] <- input$g
  input
}
